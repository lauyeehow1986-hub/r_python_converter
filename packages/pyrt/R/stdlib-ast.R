# `keyword`, and `ast.literal_eval()`. The rest of `ast` is converted, except
# `ast.parse()`, which needs a Python parser.

python_keywords <- c(
  "False", "None", "True", "and", "as", "assert", "async", "await", "break", "class", "continue", "def", "del",
  "elif", "else", "except", "finally", "for", "from", "global", "if", "import", "in", "is", "lambda", "nonlocal",
  "not", "or", "pass", "raise", "return", "try", "while", "with", "yield"
)
python_soft_keywords <- c("_", "case", "match", "type")

build_keyword_module <- function() {
  is_one_of <- function(words) function(s) is.character(data_of(s)) && data_of(s) %in% words
  make_mod_env(
    kwlist = py_list(as.list(python_keywords)),
    softkwlist = py_list(as.list(python_soft_keywords)),
    iskeyword = is_one_of(python_keywords),
    issoftkeyword = is_one_of(python_soft_keywords)
  )
}

literal_syntax_error <- function(message = "invalid syntax") py_raise("SyntaxError", message)

literal_patterns <- c(
  space = "^(?:[ \\t\\f]|\\\\\\n)+",
  comment = "^#[^\\n]*",
  newline = "^\\r?\\n",
  string = "^(?i:[rbuft]|br|rb|fr|rf|tr|rt)?(?s:'''(?:[^\\\\]|\\\\.)*?'''|\"\"\"(?:[^\\\\]|\\\\.)*?\"\"\"|'(?:[^'\\\\\\n]|\\\\.)*'|\"(?:[^\"\\\\\\n]|\\\\.)*\")",
  number = paste0(
    "^(?:0[xX](?:_?[0-9a-fA-F])+|0[oO](?:_?[0-7])+|0[bB](?:_?[01])+|",
    "(?:[0-9](?:_?[0-9])*\\.?(?:[0-9](?:_?[0-9])*)?|\\.[0-9](?:_?[0-9])*)(?:[eE][+-]?[0-9](?:_?[0-9])*)?[jJ]?)(?![\\w.])"
  ),
  name = "^[\\p{L}_][\\p{L}\\p{N}\\p{M}_]*",
  op = "^(?:\\.\\.\\.|\\*\\*|//|<<|>>|[<>=!]=|:=|[-+*/%@&|^~<>()\\[\\]{},:.])"
)

literal_tokens <- function(text) {
  tokens <- list()
  depth <- 0L
  while (nzchar(text)) {
    for (kind in names(literal_patterns)) {
      size <- attr(regexpr(literal_patterns[[kind]], text, perl = TRUE), "match.length")
      if (size > 0L) break
    }
    if (size <= 0L) literal_syntax_error()
    found <- substr(text, 1L, size)
    text <- substring(text, size + 1L)
    if (kind == "op") {
      if (found %in% c("(", "[", "{")) depth <- depth + 1L
      if (found %in% c(")", "]", "}")) depth <- depth - 1L
    }
    if (kind == "newline") {
      # Only blank lines may follow a line that is complete.
      if (depth == 0L && grepl("[^\\s]", gsub("(?m)#.*$", "", text, perl = TRUE), perl = TRUE)) literal_syntax_error()
    } else if (!kind %in% c("space", "comment")) {
      tokens[[length(tokens) + 1L]] <- list(kind = kind, text = found)
    }
  }
  tokens
}

literal_escapes <- c(
  "\\" = "\\", "'" = "'", "\"" = "\"", a = "\a", b = "\b", f = "\f", n = "\n", r = "\r", t = "\t", v = "\v", "\n" = ""
)

# The text of a string literal without its quotes, or its bytes.
literal_unescape <- function(body, as_bytes) {
  pattern <- "\\\\(?:[0-7]{1,3}|x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|N\\{[^}]*\\}|(?s:.))"
  hits <- gregexpr(pattern, body, perl = TRUE)
  found <- regmatches(body, hits)[[1L]]
  plain <- regmatches(body, hits, invert = TRUE)[[1L]]
  char <- function(code) {
    if (as_bytes) return(as.raw(code %% 256))
    if (code == 0) refuse_unsupported("the character U+0000 in a str")
    if (code > 0x10ffff) literal_syntax_error("(unicode error) 'unicodeescape' codec can't decode bytes: illegal Unicode character")
    points_text(code)
  }
  same <- function(text) if (as_bytes) charToRaw(text) else text
  decoded <- lapply(found, function(escape) {
    code <- substr(escape, 2L, 2L)
    rest <- substring(escape, 3L)
    if (code %in% names(literal_escapes)) return(same(literal_escapes[[code]]))
    if (grepl("^[0-7]", code)) return(char(strtoi(substring(escape, 2L), 8L)))
    if (code == "x" || (!as_bytes && code %in% c("u", "U", "N"))) {
      if (!nzchar(rest)) literal_syntax_error("(unicode error) 'unicodeescape' codec can't decode bytes: truncated escape")
      if (code != "N") return(char(as.numeric(paste0("0x", rest))))
      name <- gsub("[{}]", "", rest)
      return(py_try(
        py_stdlib("unicodedata")$lookup(name),
        handlers = list(KeyError = function(e) literal_syntax_error("(unicode error) unknown Unicode character name"))
      ))
    }
    same(escape)
  })
  if (!as_bytes) return(paste(c(rbind(plain, c(as.character(unlist(decoded)), ""))), collapse = ""))
  joined_bytes(c(rbind(lapply(plain, charToRaw), c(decoded, list(raw())))))
}

literal_string <- function(token) {
  prefix <- tolower(sub("['\"].*$", "", sub("(?s)['\"].*$", "", token, perl = TRUE)))
  body <- substring(token, nchar(prefix) + 1L)
  quotes <- if (grepl("^('''|\"\"\")", body)) 3L else 1L
  body <- gsub("\r\n?", "\n", substr(body, quotes + 1L, nchar(body) - quotes))
  as_bytes <- grepl("b", prefix)
  if (as_bytes && !text_is_ascii(body)) {
    literal_syntax_error("bytes can only contain ASCII literal characters")
  }
  if (!grepl("r", prefix)) return(literal_unescape(body, as_bytes))
  if (as_bytes) charToRaw(body) else body
}

literal_number <- function(token) {
  if (grepl("[jJ]$", token) && !grepl("^0[xX]", token)) refuse_unsupported("complex numbers")
  if (grepl("^0[xXoObB]", token)) return(py_builtin("int")(token, 0L))
  if (grepl("[.eE]", token)) return(text_to_double(gsub("_", "", token, fixed = TRUE)))
  if (grepl("^0[0_]*[1-9]", token)) {
    literal_syntax_error("leading zeros in decimal integer literals are not permitted; use an 0o prefix for octal integers")
  }
  py_int(token)
}

# Is this sequence of tokens an expression, as far as operands, operators and
# brackets show? It separates a `SyntaxError` from a `ValueError`.
literal_is_expression <- function(tokens) {
  binary <- c("+", "-", "*", "/", "//", "%", "@", "&", "|", "^", "<<", ">>", "**", "<", ">", "==", "!=", "<=", ">=")
  want_operand <- TRUE
  open <- character()
  previous <- ""
  for (token in tokens) {
    text <- token$text
    is_operand <- token$kind %in% c("string", "number") || text == "..." ||
      (token$kind == "name" && (!text %in% python_keywords || text %in% c("True", "False", "None")))
    if (is_operand) {
      if (!want_operand && !(token$kind == "string" && previous == "string")) return(FALSE)
      want_operand <- FALSE
    } else if (text %in% c("(", "[", "{")) {
      if (!want_operand && text == "{") return(FALSE)
      open <- c(open, text)
      want_operand <- TRUE
    } else if (text %in% c(")", "]", "}")) {
      pair <- c(")" = "(", "]" = "[", "}" = "{")[[text]]
      if (length(open) == 0L || open[[length(open)]] != pair) return(FALSE)
      if (want_operand && !previous %in% c(pair, ",")) return(FALSE)
      open <- open[-length(open)]
      want_operand <- FALSE
    } else if (want_operand) {
      if (!text %in% c("+", "-", "~", "not", "await", "lambda")) return(FALSE)
    } else {
      if (!text %in% c(binary, ",", ":", ".", "and", "or", "is", "in", "not", "if", "else", "for")) return(FALSE)
      want_operand <- text != "not"
    }
    previous <- if (token$kind == "string") "string" else text
  }
  length(open) == 0L && (!want_operand || previous == ",") && length(tokens) > 0L
}

literal_parse <- function(tokens) {
  at <- 1L
  malformed <- function() {
    if (!literal_is_expression(tokens)) literal_syntax_error()
    py_raise("ValueError", "malformed node or string")
  }
  peek <- function() if (at <= length(tokens)) tokens[[at]]$text else ""
  take <- function() {
    token <- tokens[[at]]
    at <<- at + 1L
    token
  }
  # Items up to `close`, with whether a comma ended or separated them.
  items <- function(close, item) {
    found <- list()
    comma <- FALSE
    while (peek() != close) {
      found[length(found) + 1L] <- list(item())
      if (peek() == ",") {
        take()
        comma <- TRUE
      } else if (peek() != close) {
        malformed()
      }
    }
    if (nzchar(close)) take()
    list(values = found, comma = comma)
  }
  braces <- function() {
    is_dict <- NULL
    entries <- items("}", function() {
      key <- value()
      has_value <- peek() == ":"
      if (!is.null(is_dict) && is_dict != has_value) literal_syntax_error()
      is_dict <<- has_value
      if (!has_value) return(key)
      take()
      list(key, value())
    })$values
    if (isFALSE(is_dict)) return(py_set(entries))
    out <- py_dict()
    for (entry in entries) out$set(entry[[1L]], entry[[2L]])
    out
  }
  value <- function() {
    if (at > length(tokens)) malformed()
    token <- take()
    if (token$kind == "number") return(literal_number(token$text))
    if (token$kind == "string") {
      parts <- list(token$text)
      while (at <= length(tokens) && tokens[[at]]$kind == "string") parts[[length(parts) + 1L]] <- take()$text
      if (any(grepl("^[a-zA-Z]*[fFtT]", parts))) malformed()
      parts <- lapply(parts, literal_string)
      bytes <- vapply(parts, is_bytes, logical(1))
      if (all(bytes)) return(joined_bytes(parts))
      if (any(bytes)) literal_syntax_error("cannot mix bytes and nonbytes literals")
      return(paste(unlist(parts), collapse = ""))
    }
    switch(token$text,
      "True" = TRUE,
      "False" = FALSE,
      "None" = NULL,
      "..." = {
        if (!literal_is_expression(tokens)) literal_syntax_error()
        refuse_unsupported("Ellipsis in ast.literal_eval()")
      },
      "[" = py_list(items("]", value)$values),
      "{" = braces(),
      "(" = {
        found <- items(")", value)
        if (length(found$values) == 1L && !found$comma) found$values[[1L]] else py_tuple(found$values)
      },
      "+" = , "-" = {
        if (at > length(tokens)) malformed()
        if (!tokens[[at]]$kind == "number" && !peek() %in% c("+", "-")) malformed()
        number <- value()
        if (token$text == "-") py_neg(number) else number
      },
      set = {
        if (peek() != "(") malformed()
        take()
        if (peek() != ")") malformed()
        take()
        py_set(list())
      },
      malformed()
    )
  }
  found <- items("", value)
  if (length(found$values) == 0L) literal_syntax_error()
  if (length(found$values) == 1L && !found$comma) found$values[[1L]] else py_tuple(found$values)
}

literal_eval <- function(node_or_string) {
  text <- data_of(node_or_string)
  if (!is.character(text)) py_raise("ValueError", paste0("malformed node or string: ", py_repr(node_or_string)))
  tokens <- literal_tokens(sub("^[ \t]+", "", text))
  py_try(
    literal_parse(tokens),
    handlers = list(ValueError = function(e) {
      py_raise("ValueError", paste0("malformed node or string: ", py_repr(node_or_string)))
    })
  )
}

# Classes of the nodes of a syntax tree.
ast_nodes <- c(
  "AST", "Add", "And", "AnnAssign", "Assert", "Assign", "AsyncFor", "AsyncFunctionDef", "AsyncWith", "Attribute",
  "AugAssign", "Await", "BinOp", "BitAnd", "BitOr", "BitXor", "BoolOp", "Break", "Call", "ClassDef", "Compare",
  "Constant", "Continue", "Del", "Delete", "Dict", "DictComp", "Div", "Eq", "ExceptHandler", "Expr", "Expression",
  "FloorDiv", "For", "FormattedValue", "FunctionDef", "FunctionType", "GeneratorExp", "Global", "Gt", "GtE", "If",
  "IfExp", "Import", "ImportFrom", "In", "Interactive", "Interpolation", "Invert", "Is", "IsNot", "JoinedStr",
  "LShift", "Lambda", "List", "ListComp", "Load", "Lt", "LtE", "MatMult", "Match", "MatchAs", "MatchClass",
  "MatchMapping", "MatchOr", "MatchSequence", "MatchSingleton", "MatchStar", "MatchValue", "Mod", "Module", "Mult",
  "Name", "NamedExpr", "Nonlocal", "Not", "NotEq", "NotIn", "Or", "ParamSpec", "Pass", "Pow", "RShift", "Raise",
  "Return", "Set", "SetComp", "Slice", "Starred", "Store", "Sub", "Subscript", "TemplateStr", "Try", "TryStar",
  "Tuple", "TypeAlias", "TypeIgnore", "TypeVar", "TypeVarTuple", "UAdd", "USub", "UnaryOp", "While", "With",
  "Yield", "YieldFrom", "alias", "arg", "arguments", "boolop", "cmpop", "comprehension", "excepthandler", "expr",
  "expr_context", "keyword", "match_case", "mod", "operator", "pattern", "stmt", "type_ignore", "type_param",
  "unaryop", "withitem"
)

build_ast_module <- function() {
  module <- add_converted_part(make_mod_env(literal_eval = literal_eval), "_ast", ast_nodes)
  add_converted_part(module, "_pyrt_ast", c(
    "dump", "copy_location", "fix_missing_locations", "increment_lineno", "iter_fields", "iter_child_nodes",
    "get_docstring", "get_source_segment", "walk", "compare", "NodeVisitor", "NodeTransformer", "unparse"
  ))
}

# `compile()` for a check of the syntax: names and constants joined by `and`,
# `or`, `not` and brackets. The code object cannot run.
py_builtin_compile <- function(source, filename, mode, ...) {
  text <- data_of(source)
  if (!is.character(text) || !identical(data_of(mode), "eval")) refuse_unsupported("compile() of anything but one expression")
  tokens <- literal_tokens(trimws(text, "left", "[ \t]"))
  words <- vapply(tokens, `[[`, "", "text")
  is_name <- vapply(tokens, function(token) token$kind == "name", logical(1))
  handled <- (is_name & !words %in% setdiff(python_keywords, c("False", "None", "True", "and", "not", "or"))) | words %in% c("(", ")")
  if (!all(handled)) refuse_unsupported("compile() of this expression")
  # `not` never follows an operand here, because `not in` is not handled.
  after_operand <- c(FALSE, !words[-length(words)] %in% c("(", "and", "or", "not"))[seq_along(words)]
  if (any(words == "not" & after_operand) || !literal_is_expression(tokens)) literal_syntax_error()
  unsupported_name("a code object")
}
