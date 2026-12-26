# AST-to-R transpiler for the pure-Python subset.
#
# Lowers normalized `py_ast_node` trees (from `parse_python()`) into standalone,
# human-readable R code that executes against `pyrt` without Python.

r_reserved_words <- c(
  "if", "else", "repeat", "while", "function", "for", "in", "next", "break",
  "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "NA_integer_", "NA_real_",
  "NA_complex_", "NA_character_"
)

r_ident <- function(name) {
  if (name %in% r_reserved_words || !grepl("^[A-Za-z.][A-Za-z0-9._]*$", name)) {
    paste0("`", gsub("`", "\\\\`", name), "`")
  } else {
    name
  }
}

# String literal for generated code, with only ASCII characters: CRAN rejects
# packages whose R code contains others.
deparse_ascii_str <- function(s) {
  s <- enc2utf8(as.character(s))
  if (!grepl("[^\t\n\r -~]", s, perl = TRUE)) return(deparse_r_str(s))
  out <- vapply(utf8ToInt(s), function(cp) {
    if (cp > 0xffff) {
      sprintf("\\U{%x}", cp)
    } else if (cp > 126L || (cp < 32L && !(cp %in% c(9L, 10L, 13L)))) {
      sprintf("\\u%04x", cp)
    } else {
      quoted <- deparse_r_str(intToUtf8(cp))
      substr(quoted, 2L, nchar(quoted) - 1L)
    }
  }, character(1))
  paste0('"', paste(out, collapse = ""), '"')
}

# R code for a finite float. R's parser works in `long double` and rounds twice,
# or in `double` where that has 64 bits (macOS on ARM), so it misreads some
# numbers. Those go through `float()`, which converts them exactly.
r_float <- function(x) {
  text <- py_repr_float(x)
  if (r_reads_exactly(text)) text else sprintf("pyrt::py_builtin(\"float\")(%s)", deparse_r_str(text))
}

# Whether R reads the digits as a whole number that a double holds, and scales it
# by an exact power of ten, with a result that rounds the same once or twice.
r_reads_exactly <- function(text) {
  parts <- strsplit(sub("^-", "", text), "e", fixed = TRUE)[[1L]]
  digits <- strsplit(parts[[1L]], ".", fixed = TRUE)[[1L]]
  power <- (if (length(parts) > 1L) as.integer(parts[[2L]]) else 0L) - (if (length(digits) > 1L) nchar(digits[[2L]]) else 0L)
  whole <- gmp::as.bigz(sub("^0+(?=.)", "", paste(digits, collapse = ""), perl = TRUE))
  if (whole == 0L) return(TRUE)
  if (whole > gmp::as.bigz("9007199254740992") || abs(power) > 22L) return(FALSE)
  ten <- function(n) gmp::pow.bigz(gmp::as.bigz(10L), n)
  bits <- function(n) gmp::sizeinbase(n, 2L)
  two <- function(n) gmp::pow.bigz(gmp::as.bigz(2L), n)
  over <- whole * ten(max(power, 0L))
  under <- ten(max(-power, 0L))
  shift <- 80L - bits(over) + bits(under)
  quotient <- gmp::divq.bigz(over * two(max(shift, 0L)), under * two(max(-shift, 0L)))
  # Rounding to 64 bits first only matters next to the middle of two doubles.
  unit <- two(bits(quotient) - 53L)
  rest <- quotient - gmp::divq.bigz(quotient, unit) * unit
  abs(rest * 2L - unit) > gmp::divq.bigz(unit, 2048L) + 2L
}

deparse_r_str <- function(s) {
  if (is.null(s) || length(s) == 0L) return('""')
  s <- enc2utf8(s)
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub('"', '\\"', s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  paste0('"', s, '"')
}

ast_has_yield <- function(node) {
  if (is.null(node)) return(FALSE)
  if (is.list(node) && !is_py_ast(node)) {
    return(any(vapply(node, ast_has_yield, logical(1))))
  }
  if (!is_py_ast(node)) return(FALSE)
  if (node$kind %in% c("Yield", "YieldFrom")) return(TRUE)
  if (node$kind %in% c("FunctionDef", "AsyncFunctionDef", "ClassDef", "Lambda")) {
    return(FALSE)
  }
  for (fn in setdiff(names(node), "kind")) {
    if (ast_has_yield(node[[fn]])) return(TRUE)
  }
  FALSE
}

#' Transpile Python source code or an AST into R code
#'
#' Converts Python 3 source code (or a `py_ast_node` returned by
#' [parse_python()]) into idiomatic R source code backed by `pyrt`.
#'
#' @param source Either a character string of Python source code or a
#'   `py_ast_node` returned by [parse_python()].
#' @param module_name Optional module name string included in comments/metadata.
#' @returns A character string of class `"pyport_r_code"` with attributes
#'   `"analysis"` (from [analyze_python()]) and `"diagnostics"`.
#' @export
#' @examples
#' r_src <- transpile_python("
#' def fib(n):
#'     a, b = 0, 1
#'     for _ in range(n):
#'         a, b = b, a + b
#'     return a
#' ")
#' cat(r_src, "\n")
transpile_python <- function(source, module_name = NULL) {
  transpile_module(source, module_name)
}

# Names that Python code stores to other than by an undecorated `def`, a `class`
# or an `import`. Such a name may hold any object, not only an R function.
data_names <- function(node) {
  found <- character()
  add_target <- function(tgt) {
    if (!is_py_ast(tgt)) return()
    switch(tgt$kind,
      Name = found <<- c(found, tgt$id),
      Tuple = ,
      List = for (el in tgt$elts) add_target(el),
      Starred = add_target(tgt$value)
    )
  }
  walk <- function(n) {
    if (is.list(n) && !is_py_ast(n)) {
      for (item in n) walk(item)
      return()
    }
    if (!is_py_ast(n)) return()
    switch(n$kind,
      Assign = for (t in n$targets) add_target(t),
      AnnAssign = ,
      AugAssign = ,
      NamedExpr = ,
      For = ,
      AsyncFor = ,
      comprehension = add_target(n$target),
      withitem = add_target(n$optional_vars),
      ExceptHandler = ,
      MatchAs = ,
      MatchStar = found <<- c(found, n$name),
      MatchMapping = found <<- c(found, n$rest),
      arg = found <<- c(found, n$arg),
      FunctionDef = ,
      AsyncFunctionDef = if (length(n$decorator_list) > 0L) found <<- c(found, n$name)
    )
    for (field in setdiff(names(n), "kind")) walk(n[[field]])
  }
  walk(node)
  # The parser may represent parameters without an `arg` node of their own.
  add_params <- function(scope) {
    found <<- c(found, scope$params)
    for (child in scope$children) add_params(child)
  }
  add_params(analyze_python(node)$scope)
  unique(found)
}

# Names that an assignment target binds.
collect_target_ids <- function(tgt) {
  if (is.null(tgt) || !is_py_ast(tgt)) return(character())
  switch(tgt$kind,
    Name = tgt$id,
    Tuple = ,
    List = unlist(lapply(tgt$elts, collect_target_ids)),
    Starred = collect_target_ids(tgt$value),
    character()
  )
}

# All names that a module binds in any scope.
all_globals <- function(scope) c(scope$globals, unlist(lapply(scope$children, all_globals)))

bound_names <- function(scope) {
  unique(c(scope$locals, scope$globals, unlist(lapply(scope$children, bound_names))))
}

# Python names that R looks up as functions to run its own syntax. A function
# stored under such a name would replace `function(x) ...` or `next`. A loop is
# emitted as `while (TRUE)`, because `repeat` is a possible Python name as well.
syntax_names <- c("function", "next")

private_name <- function(name) paste0(".py_var_", name)

# Local variables called `function` or `next` get a private name. Parameters and
# keywords keep theirs, because callers use them.
rename_syntax_names <- function(code, renamed) {
  if (length(renamed) == 0L) return(code)
  tokens <- utils::getParseData(parse(text = code, keep.source = TRUE))
  tokens <- tokens[tokens$terminal, ]
  before <- function(n) c(rep("", n), utils::head(tokens$text, -n))
  is_variable <- tokens$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL") &
    tokens$text %in% paste0("`", renamed, "`") & !(before(1L) %in% c("$", "@"))
  is_assigned <- tokens$token == "STR_CONST" & tokens$text %in% paste0("\"", renamed, "\"") &
    before(1L) == "(" & before(2L) %in% c("assign", "py_local")
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  # `py_check_args()` inspects the parameters before they are renamed.
  is_variable <- is_variable & !grepl("^ *pyrt::py_check_args\\(", lines[tokens$line1])
  for (i in rev(which(is_variable | is_assigned))) {
    row <- tokens$line1[[i]]
    name <- private_name(gsub("[`\"]", "", tokens$text[[i]]))
    lines[[row]] <- paste0(
      substr(lines[[row]], 1L, tokens$col1[[i]] - 1L),
      if (is_assigned[[i]]) paste0("\"", name, "\"") else name,
      substring(lines[[row]], tokens$col2[[i]] + 1L)
    )
  }
  paste(lines, collapse = "\n")
}

# Names that `from mod_name import *` binds for a module of the standard library.
stdlib_public_names <- function(mod_name) {
  target <- new.env()
  module <- pyrt::py_stdlib(mod_name)
  if (!inherits(module, "pyrt_package_module")) return(grep("^[^_.]", ls(module), value = TRUE))
  pyrt::py_import_star(module, target)
  ls(target, all.names = TRUE)
}

# The docstring of a module, class or function, or `NULL`.
docstring_of <- function(body) {
  if (length(body) == 0L || !is_py_ast(body[[1L]], "Expr")) return(NULL)
  value <- body[[1L]]$value
  if (is_py_ast(value, "Constant") && identical(value$ctype, "str")) clean_docstring(value$value)
}

# The modules of a package share one namespace in R, so that `__doc__` cannot be
# a variable: each use becomes the text itself.
insert_module_doc <- function(tree) {
  doc <- docstring_of(tree$body)
  value <- if (is.null(doc)) ast_node("Constant", value = NULL, ctype = "None") else ast_node("Constant", value = doc, ctype = "str")
  insert_module_value(tree, "__doc__", value, body = if (is.null(doc)) tree$body else tree$body[-1L])
}

# Puts `value` in place of the module variable `name`. A module that assigns the
# variable gets an assignment in front of `body` instead.
insert_module_value <- function(tree, name, value, body = tree$body) {
  names <- Filter(function(node) node$id == name, find_nodes(tree, "Name"))
  if (length(names) == 0L) return(tree)
  is_set <- any(vapply(names, function(node) !is_py_ast(node$ctx, "Load"), logical(1)))
  if (is_set) {
    target <- ast_node("Name", id = name, ctx = ast_op("Store"))
    tree$body <- c(list(ast_node("Assign", targets = list(target), value = value)), body)
    return(tree)
  }
  insert <- function(node) {
    if (is_py_ast(node, "Name") && node$id == name) return(value)
    for (i in seq_along(node)) if (is.list(node[[i]]) && length(node[[i]]) > 0L) node[[i]] <- insert(node[[i]])
    node
  }
  insert(tree)
}

# Whether code reads the name or docstring of a function or the docstring of a
# class. `type(x).__name__` and the like read the name of a class.
reads_function_names <- function(tree) {
  function_names <- c("__name__", "__qualname__", "__doc__")
  readers <- c("wraps", "update_wrapper", "getdoc")
  # These read the docstrings of the methods that a subclass defines.
  reader_modules <- c("cmd", "unittest")
  imports_reader <- function(modules) any(sub("[.].*$", "", modules) %in% reader_modules)
  is_class <- function(node) {
    (is_py_ast(node, "Attribute") && node$attr == "__class__") ||
      (is_py_ast(node, "Call") && is_py_ast(node$func, "Name") && node$func$id == "type")
  }
  nodes <- find_nodes(tree, c("Attribute", "Constant", "Name", "Import", "ImportFrom"))
  for (node in nodes) {
    found <- switch(node$kind,
      Attribute = (node$attr %in% function_names && (node$attr == "__doc__" || !is_class(node$value))) || node$attr %in% readers,
      Constant = is.character(node$value) && length(node$value) == 1L && node$value %in% function_names,
      Import = imports_reader(vapply(node$names, function(al) al$name, character(1))),
      ImportFrom = imports_reader(as.character(node$module)) ||
        any(vapply(node$names, function(al) al$name %in% readers, logical(1))),
      FALSE
    )
    if (found) return(TRUE)
  }
  FALSE
}

reads_function_lines <- function(tree) {
  any(vapply(find_nodes(tree, c("Attribute", "Constant")), function(node) {
    identical(if (node$kind == "Attribute") node$attr else node$value, "co_firstlineno")
  }, logical(1)))
}

# As CPython 3.13 and later: without the indentation that all lines share.
clean_docstring <- function(text) {
  lines <- strsplit(gsub("\t", "        ", text, fixed = TRUE), "\n", fixed = TRUE)[[1L]]
  if (endsWith(text, "\n")) lines <- c(lines, "")
  if (length(lines) < 2L) return(sub("^ +", "", text))
  rest <- lines[-1L]
  margin <- nchar(sub("[^ ].*$", "", rest[grepl("[^ ]", rest)]))
  if (length(margin) > 0L) rest <- substring(rest, min(margin) + 1L)
  paste(c(sub("^ +", "", lines[[1L]]), rest), collapse = "\n")
}

# Inside a class body `__x` means `_Class__x`.
mangled_name <- function(name, class) {
  if (is.null(class) || !startsWith(name, "__") || endsWith(name, "__")) return(name)
  paste0("_", sub("^_+", "", class), name)
}

# Renames the private variables, parameters and arguments in class bodies.
# Methods keep their name here, because `__name__` gives it unchanged.
mangle_private_names <- function(node, class = NULL, in_class_body = FALSE) {
  if (!is.list(node)) return(node)
  kind <- if (is_py_ast(node)) node$kind else ""
  if (kind == "Global" || kind == "Nonlocal") {
    if (!is.null(class)) node$names <- lapply(node$names, mangled_name, class = class)
    return(node)
  }
  renamed <- if (is.null(class)) {
    NULL
  } else {
    switch(kind,
      Name = "id",
      arg = ,
      keyword = "arg",
      ExceptHandler = ,
      MatchAs = ,
      MatchStar = "name",
      MatchMapping = "rest",
      FunctionDef = ,
      AsyncFunctionDef = if (!in_class_body) "name"
    )
  }
  if (!is.null(renamed) && is.character(node[[renamed]])) node[[renamed]] <- mangled_name(node[[renamed]], class)
  for (i in seq_along(node)) {
    child <- node[[i]]
    if (!is.list(child) || length(child) == 0L) next
    is_body <- kind == "ClassDef" && identical(names(node)[[i]], "body")
    # Statements in `if`, `with` and similar still belong to the class body.
    still_body <- in_class_body && !(kind %in% c("FunctionDef", "AsyncFunctionDef", "Lambda", "ClassDef"))
    node[[i]] <- mangle_private_names(child, if (is_body) node$name else class, is_body || still_body)
  }
  node
}

# Names that a module defines itself with `def`, `class` or `from ... import`.
module_definitions <- function(tree) {
  unlist(lapply(tree$body, function(stmt) {
    switch(stmt$kind,
      FunctionDef = ,
      AsyncFunctionDef = ,
      ClassDef = stmt$name,
      ImportFrom = vapply(stmt$names, function(al) if (is.null(al$asname)) al$name else al$asname, character(1))
    )
  }))
}

# Python names in `shadowed` hide base R functions, so generated code must call
# those as `base::fun()`. Python names were emitted in backticks, which tells
# them apart from the helper calls that need the prefix.
qualify_base_calls <- function(code, shadowed) {
  code <- rename_syntax_names(code, intersect(shadowed, syntax_names))
  if (length(shadowed) == 0L) return(code)
  tokens <- utils::getParseData(parse(text = code, keep.source = TRUE))
  tokens <- tokens[tokens$terminal, ]
  hits <- which(tokens$token == "SYMBOL_FUNCTION_CALL" & tokens$text %in% shadowed)
  hits <- hits[tokens$token[pmax(hits - 1L, 1L)] != "NS_GET"]
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  for (i in rev(hits)) {
    row <- tokens$line1[[i]]
    col <- tokens$col1[[i]]
    lines[[row]] <- paste0(
      substr(lines[[row]], 1L, col - 1L), "base::", substring(lines[[row]], col)
    )
  }
  paste(lines, collapse = "\n")
}

# Worker behind `transpile_python()`. `package_modules` are the modules of the
# same package. `package_names` are the objects that the package exports: R finds
# those outside the module. `imported_names` are names that this module binds in
# ways that its code does not show, such as `from .utils import *`.
# `named_functions` records the names and docstrings of functions, for code that
# reads them. They are left out otherwise. `annotated_functions` does the same for
# annotations, also those of classes, and `numbered_functions` for the lines of
# functions in the Python file.
transpile_module <- function(source, module_name = NULL, package_names = character(),
                             imported_names = character(), package_modules = character(),
                             named_functions = NULL, annotated_functions = NULL, numbered_functions = NULL) {
  tree <- if (is_py_ast(source)) {
    source
  } else if (is.character(source)) {
    parse_python(paste(source, collapse = "\n"))
  } else {
    stop("`source` must be a Python source string or a `py_ast_node`.")
  }
  tree <- inline_constant_exec(tree)
  tree <- insert_module_doc(lower_async(mangle_private_names(tree)))
  analysis <- analyze_python(tree)
  diagnostics <- analysis$diagnostics
  any_object_names <- data_names(tree)
  if (is.null(annotated_functions)) annotated_functions <- reads_annotations(tree)
  if (is.null(numbered_functions)) numbered_functions <- reads_function_lines(tree)
  if (is.null(named_functions)) named_functions <- annotated_functions || reads_function_names(tree)
  text_annotations <- has_text_annotations(tree)

  module_names <- unique(c(bound_names(analysis$scope), package_names, imported_names))
  shadowed <- module_names[vapply(module_names, exists, logical(1), envir = baseenv(),
                                  mode = "function", inherits = FALSE)]
  plain_ident <- r_ident
  r_ident <- function(name) if (name %in% shadowed) paste0("`", name, "`") else plain_ident(name)

  # Names that only functions assign, with `global`.
  global_names <- all_globals(analysis$scope)
  has_star_import <- FALSE
  report_once <- function(code, message) {
    seen <- vapply(diagnostics, function(d) paste(d$code, d$message), character(1))
    if (paste(code, message) %in% seen) return()
    diagnostics[[length(diagnostics) + 1L]] <<- list(
      code = code, level = "warning", message = message,
      lineno = NA_integer_, col_offset = NA_integer_
    )
  }
  report_unknown_name <- function(id) {
    if (has_star_import || startsWith(id, "__") || id %in% global_names) return()
    report_once("PYPORT_UNKNOWN_NAME", sprintf(
      "Name '%s' is neither defined in this module nor a supported built-in.", id
    ))
  }
  report_unsupported_import <- function(module) {
    report_once("PYPORT_UNSUPPORTED_IMPORT", sprintf(
      "Module '%s' is neither part of this package nor supported by pyrt. Code that uses it raises an error.", module
    ))
  }

  report_unsupported_name <- function(module, name) {
    report_once("PYPORT_UNSUPPORTED_IMPORT", sprintf(
      "'%s' of module '%s' is not supported by pyrt. Code that uses it raises an error.", name, module
    ))
  }

  counter <- 0L
  gensym <- function(prefix = "tmp") {
    counter <<- counter + 1L
    paste0(".py_", prefix, "_", counter)
  }

  make_ctx <- function(scope, parent_ctx = NULL,
                       in_loop = FALSE, loop_flag = NULL,
                       in_cps = FALSE,
                       current_class = NULL, self_param = NULL) {
    # Functions do not see the names of a class body that encloses them.
    outer_known <- if (is.null(parent_ctx)) {
      character()
    } else if (parent_ctx$scope$kind == "class") {
      parent_ctx$outer_known
    } else {
      parent_ctx$known_vars
    }
    known <- unique(c(scope$locals, outer_known))
    list(
      scope = scope,
      parent = parent_ctx,
      known_vars = known,
      outer_known = outer_known,
      comp_vars = character(),
      walrus_env = NULL,
      exc_var = NULL,
      class_dict = NULL,
      # Code for the environment that has the variables.
      frame = "environment()",
      class_ref = parent_ctx$class_ref,
      qualname = parent_ctx$qualname,
      globals = scope$globals,
      nonlocals = scope$nonlocals,
      in_loop = in_loop,
      loop_flag = loop_flag,
      in_cps = in_cps,
      current_class = current_class,
      self_param = self_param
    )
  }

  indent_lines <- function(code, spaces = 2L) {
    if (!nzchar(code)) return("")
    pad <- strrep(" ", spaces)
    lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
    paste(paste0(pad, lines), collapse = "\n")
  }

  # ---- Expression lowering --------------------------------------------------

  emit_expr <- function(node, ctx) {
    if (is.null(node)) return("pyrt::py_none()")
    if (!is_py_ast(node)) stop("Expected AST node in emit_expr().")

    switch(node$kind,
      Constant = emit_constant(node),
      Name = if (node$id == "__debug__") "TRUE" else emit_name_load(node$id, ctx, isTRUE(node$maybe_unbound)),
      BinOp = emit_binop(node, ctx),
      UnaryOp = emit_unaryop(node, ctx),
      BoolOp = emit_boolop(node, ctx),
      Compare = emit_compare(node, ctx),
      IfExp = sprintf(
        "(if (pyrt::py_bool(%s)) %s else %s)",
        emit_expr(node$test, ctx),
        emit_expr(node$body, ctx),
        emit_expr(node$orelse, ctx)
      ),
      NamedExpr = emit_named_expr(node, ctx),
      JoinedStr = emit_joined_str(node, ctx),
      FormattedValue = emit_formatted_value(node, ctx),
      List = emit_seq_literal("pyrt::py_list", node$elts, ctx),
      Tuple = emit_seq_literal("pyrt::py_tuple", node$elts, ctx),
      Set = emit_set_literal(node$elts, ctx),
      Dict = emit_dict_literal(node, ctx),
      Attribute = sprintf(
        "pyrt::py_getattr(%s, %s)",
        emit_expr(node$value, ctx),
        deparse_r_str(mangle(node$attr, ctx))
      ),
      Subscript = emit_subscript_load(node, ctx),
      Slice = emit_slice(node, ctx),
      Call = emit_call(node, ctx),
      Lambda = emit_lambda(node, ctx),
      ListComp = emit_comp(node, "list", ctx),
      SetComp = emit_comp(node, "set", ctx),
      DictComp = emit_comp(node, "dict", ctx),
      GeneratorExp = emit_genexp(node, ctx),
      RuntimeCall = sprintf(
        "pyrt::%s(%s)", node$fn, paste(vapply(node$args, emit_expr, character(1), ctx = ctx), collapse = ", ")
      ),
      Starred = emit_expr(node$value, ctx),
      stop(sprintf("Unsupported expression node kind: '%s'", node$kind))
    )
  }

  mangle <- function(name, ctx) mangled_name(name, ctx$current_class)

  # `:=` inside a comprehension binds the name in the enclosing function.
  emit_named_expr <- function(node, ctx) {
    id <- node$target$id
    value <- emit_expr(node$value, ctx)
    if (!is.null(ctx$walrus_env) && !(id %in% c(ctx$globals, ctx$nonlocals))) {
      return(sprintf("assign(%s, %s, envir = %s)", deparse_r_str(id), value, ctx$walrus_env))
    }
    sprintf("(%s)", emit_name_store(id, value, ctx))
  }

  emit_constant <- function(node) {
    val <- node$value
    switch(node$ctype,
      None = "pyrt::py_none()",
      ellipsis = "pyrt::py_ellipsis()",
      bool = if (isTRUE(val)) "TRUE" else "FALSE",
      int = {
        if (gmp::is.bigz(val)) {
          sprintf("gmp::as.bigz(%s)", deparse_r_str(as.character(val)))
        } else {
          paste0(as.character(val), "L")
        }
      },
      float = {
        if (is.nan(val)) "NaN"
        else if (is.infinite(val)) (if (val > 0) "Inf" else "-Inf")
        else r_float(val)
      },
      complex = sprintf("complex(real = %s, imaginary = %s)", r_float(Re(val)), r_float(Im(val))),
      str = deparse_ascii_str(val),
      bytes = {
        if (length(val) == 0L) "raw(0L)"
        else sprintf("as.raw(c(%s))", paste0("0x", as.character(val), "L", collapse = ", "))
      },
      deparse_r_str(as.character(val))
    )
  }

  emit_name_load <- function(id, ctx, maybe_unbound = FALSE) {
    id <- mangle(id, ctx)
    if (id %in% ctx$comp_vars) return(r_ident(id))
    if (maybe_unbound) return(sprintf("pyrt::py_local(%s, %s)", deparse_r_str(id), ctx$local_env))
    if (ctx$scope$kind != "module" && id %in% ctx$globals) {
      return(sprintf("pyrt::py_global(%s, .py_mod_env)", deparse_r_str(id)))
    }
    if (ctx$scope$kind == "class" && id %in% ctx$scope$locals) {
      field <- sprintf("%s[[%s]]", ctx$class_dict, deparse_r_str(id))
      if (!(id %in% c(ctx$outer_known, pyrt::py_builtin_names()))) return(field)
      return(sprintf("(if (%s %%in%% names(%s)) %s else %s)", deparse_r_str(id), ctx$class_dict,
                     field, emit_free_name(id, id %in% ctx$outer_known)))
    }
    # A module may define the name of a builtin on one path only, or from the
    # builtin itself, as in `str = str`.
    if (id %in% pyrt::py_builtin_names() && is_module_name(id, ctx)) {
      return(sprintf("pyrt::py_global(%s, .py_mod_env)", deparse_r_str(id)))
    }
    emit_free_name(id, id %in% ctx$known_vars)
  }

  # Whether `id` is a variable of the module, not one of a function.
  is_module_name <- function(id, ctx) {
    while (!is.null(ctx$parent)) {
      if (id %in% ctx$globals) return(TRUE)
      own <- c(ctx$comp_vars, if (ctx$scope$kind != "class") c(ctx$scope$locals, ctx$scope$params))
      if (id %in% own) return(FALSE)
      ctx <- ctx$parent
    }
    id %in% ctx$known_vars
  }

  emit_free_name <- function(id, known) {
    # Generated names begin with a dot, which Python names cannot.
    if (known || startsWith(id, ".py_")) return(r_ident(id))
    if (id %in% pyrt::py_builtin_names()) {
      return(sprintf("pyrt::py_builtin(%s)", deparse_r_str(id)))
    }
    report_unknown_name(id)
    sprintf("pyrt::py_global(%s, .py_mod_env)", deparse_r_str(id))
  }

  emit_binop <- function(node, ctx) {
    l <- emit_expr(node$left, ctx)
    r <- emit_expr(node$right, ctx)
    fn <- switch(node$op$kind,
      Add = "pyrt::py_add",
      Sub = "pyrt::py_sub",
      Mult = "pyrt::py_mul",
      Div = "pyrt::py_truediv",
      FloorDiv = "pyrt::py_floordiv",
      Mod = "pyrt::py_mod",
      Pow = "pyrt::py_pow",
      BitAnd = "pyrt::py_bitand",
      BitOr = "pyrt::py_bitor",
      BitXor = "pyrt::py_bitxor",
      LShift = "pyrt::py_lshift",
      RShift = "pyrt::py_rshift",
      MatMult = "pyrt::py_matmul"
    )
    sprintf("%s(%s, %s)", fn, l, r)
  }

  emit_unaryop <- function(node, ctx) {
    x <- emit_expr(node$operand, ctx)
    switch(node$op$kind,
      UAdd = sprintf("pyrt::py_pos(%s)", x),
      USub = sprintf("pyrt::py_neg(%s)", x),
      Not = sprintf("(!pyrt::py_bool(%s))", x),
      Invert = sprintf("pyrt::py_invert(%s)", x)
    )
  }

  emit_boolop <- function(node, ctx) {
    vals <- node$values
    n <- length(vals)
    is_and <- identical(node$op$kind, "And")
    expr <- emit_expr(vals[[n]], ctx)
    for (i in seq(n - 1L, 1L, by = -1L)) {
      tmp <- gensym("bool")
      lhs <- emit_expr(vals[[i]], ctx)
      cond <- if (is_and) sprintf("!pyrt::py_bool(%s)", tmp) else sprintf("pyrt::py_bool(%s)", tmp)
      expr <- sprintf("{ %s <- %s; if (%s) %s else %s }", tmp, lhs, cond, tmp, expr)
    }
    sprintf("(%s)", expr)
  }

  emit_compare_single <- function(op_kind, l, r) {
    switch(op_kind,
      Eq = sprintf("pyrt::py_eq(%s, %s)", l, r),
      NotEq = sprintf("pyrt::py_ne(%s, %s)", l, r),
      Lt = sprintf("pyrt::py_lt(%s, %s)", l, r),
      LtE = sprintf("pyrt::py_le(%s, %s)", l, r),
      Gt = sprintf("pyrt::py_gt(%s, %s)", l, r),
      GtE = sprintf("pyrt::py_ge(%s, %s)", l, r),
      Is = sprintf("pyrt::py_is(%s, %s)", l, r),
      IsNot = sprintf("(!pyrt::py_is(%s, %s))", l, r),
      In = sprintf("pyrt::py_in(%s, %s)", l, r),
      NotIn = sprintf("(!pyrt::py_in(%s, %s))", l, r)
    )
  }

  emit_compare <- function(node, ctx) {
    n <- length(node$ops)
    if (n == 1L) {
      return(emit_compare_single(
        node$ops[[1L]]$kind,
        emit_expr(node$left, ctx),
        emit_expr(node$comparators[[1L]], ctx)
      ))
    }
    # Chained comparison `a < b < c`: evaluate interior operands once.
    prev_var <- gensym("cmp")
    stmts <- sprintf("%s <- %s", prev_var, emit_expr(node$left, ctx))
    checks <- list()
    for (i in seq_len(n)) {
      cur_var <- gensym("cmp")
      stmts <- c(stmts, sprintf("%s <- %s", cur_var, emit_expr(node$comparators[[i]], ctx)))
      checks[[i]] <- list(prev = prev_var, cur = cur_var, op = node$ops[[i]]$kind)
      prev_var <- cur_var
    }
    chain <- emit_compare_single(checks[[n]]$op, checks[[n]]$prev, checks[[n]]$cur)
    for (i in seq(n - 1L, 1L, by = -1L)) {
      step_cmp <- emit_compare_single(checks[[i]]$op, checks[[i]]$prev, checks[[i]]$cur)
      chain <- sprintf("if (%s) { %s; %s } else FALSE", step_cmp, stmts[[i + 2L]], chain)
    }
    sprintf("({ %s; %s; %s })", stmts[[1L]], stmts[[2L]], chain)
  }

  emit_joined_str <- function(node, ctx) {
    if (length(node$values) == 0L) return('""')
    parts <- vapply(node$values, function(v) {
      if (is_py_ast(v, "Constant")) emit_constant(v)
      else emit_formatted_value(v, ctx)
    }, character(1))
    sprintf("pyrt::py_fstring(%s)", paste(parts, collapse = ", "))
  }

  emit_formatted_value <- function(node, ctx) {
    val_code <- emit_expr(node$value, ctx)
    spec_code <- if (is.null(node$format_spec)) {
      '""'
    } else if (is_py_ast(node$format_spec, "JoinedStr") &&
               length(node$format_spec$values) == 1L &&
               is_py_ast(node$format_spec$values[[1L]], "Constant")) {
      emit_constant(node$format_spec$values[[1L]])
    } else {
      emit_expr(node$format_spec, ctx)
    }
    conv_code <- if (is.null(node$conversion) || node$conversion < 0L) {
      "-1L"
    } else {
      paste0(as.integer(node$conversion), "L")
    }
    sprintf("pyrt::py_format(%s, %s, %s)", val_code, spec_code, conv_code)
  }

  emit_seq_literal <- function(ctor, elts, ctx) {
    if (length(elts) == 0L) return(sprintf("%s()", ctor))
    has_star <- any(vapply(elts, function(e) is_py_ast(e, "Starred"), logical(1)))
    if (!has_star) {
      items <- vapply(elts, emit_expr, character(1), ctx = ctx)
      return(sprintf("%s(list(%s))", ctor, paste(items, collapse = ", ")))
    }
    chunks <- vapply(elts, function(e) {
      if (is_py_ast(e, "Starred")) {
        sprintf("pyrt::py_collect(%s)", emit_expr(e$value, ctx))
      } else {
        sprintf("list(%s)", emit_expr(e, ctx))
      }
    }, character(1))
    sprintf("%s(c(%s))", ctor, paste(chunks, collapse = ", "))
  }

  # CPython makes a set of three to thirty constants by copying a frozenset, and
  # the copy can have another order than a set to which the elements are added.
  emit_set_literal <- function(elts, ctx) {
    set <- emit_seq_literal("pyrt::py_set", elts, ctx)
    copied <- length(elts) >= 3L && length(elts) <= 30L && all(vapply(elts, is_folded_constant, logical(1)))
    if (copied && !has_text_constant(elts)) sprintf("pyrt::py_set(%s)", set) else set
  }

  # A loop over such a set uses the frozenset itself.
  emit_iterated <- function(node, ctx) {
    if (is_py_ast(node, "Set")) emit_seq_literal("pyrt::py_set", node$elts, ctx) else emit_expr(node, ctx)
  }

  emit_dict_literal <- function(node, ctx) {
    n <- length(node$keys)
    if (n == 0L) return("pyrt::py_dict()")
    has_unpack <- any(vapply(node$keys, is.null, logical(1)))
    if (!has_unpack) {
      pairs <- vapply(seq_len(n), function(i) {
        sprintf("list(%s, %s)",
                emit_expr(node$keys[[i]], ctx),
                emit_expr(node$values[[i]], ctx))
      }, character(1))
      return(sprintf("pyrt::py_dict(list(%s))", paste(pairs, collapse = ", ")))
    }
    dvar <- gensym("dict")
    ops <- sprintf("%s <- pyrt::py_dict()", dvar)
    for (i in seq_len(n)) {
      if (is.null(node$keys[[i]])) {
        ops <- c(ops, sprintf("%s$update(%s)", dvar, emit_expr(node$values[[i]], ctx)))
      } else {
        ops <- c(ops, sprintf("%s$set(%s, %s)",
                              dvar,
                              emit_expr(node$keys[[i]], ctx),
                              emit_expr(node$values[[i]], ctx)))
      }
    }
    ops <- c(ops, dvar)
    sprintf("({ %s })", paste(ops, collapse = "; "))
  }

  emit_slice <- function(node, ctx) {
    lo <- if (is.null(node$lower)) "NULL" else emit_expr(node$lower, ctx)
    hi <- if (is.null(node$upper)) "NULL" else emit_expr(node$upper, ctx)
    st <- if (is.null(node$step)) "NULL" else emit_expr(node$step, ctx)
    sprintf("pyrt::py_slice(%s, %s, %s)", lo, hi, st)
  }

  emit_subscript_load <- function(node, ctx) {
    val <- emit_expr(node$value, ctx)
    sl <- emit_expr(node$slice, ctx)
    sprintf(if (isTRUE(ctx$in_annotation)) "pyrt::py_type_hint(%s, %s)" else "pyrt::py_getitem(%s, %s)", val, sl)
  }

  # Function that gives the annotations, whose names may be defined after it.
  # Its argument asks for the types that annotations in quotes stand for.
  emit_annotate <- function(names, annotations, ctx) {
    if (length(names) == 0L) return(NULL)
    ctx$in_annotation <- TRUE
    keys <- lapply(names, function(name) ast_node("Constant", value = name, ctype = "str"))
    as_dict <- function(values) emit_expr(ast_node("Dict", keys = keys, values = values), ctx)
    shown <- as_dict(if (text_annotations) lapply(annotations, annotation_as_text) else annotations)
    meant <- as_dict(lapply(annotations, annotation_as_type))
    if (shown == meant) return(sprintf("function(.py_hints) %s", shown))
    sprintf("function(.py_hints) if (.py_hints) %s else %s", meant, shown)
  }

  emit_function_annotate <- function(node, ctx) {
    # In the order of CPython.
    params <- c(
      node$args$args, node$args$posonlyargs, list(node$args$vararg), node$args$kwonlyargs, list(node$args$kwarg)
    )
    params <- Filter(function(p) !is.null(p$annotation), params)
    emit_annotate(
      c(vapply(params, function(p) p$arg, character(1)), if (!is.null(node$returns)) "return"),
      c(lapply(params, function(p) p$annotation), if (!is.null(node$returns)) list(node$returns)),
      ctx
    )
  }

  # Expression to put before `(`. R ignores non-functions when it looks up the
  # name of a call, so a variable that may hold any object is checked first.
  emit_callee <- function(func, ctx) {
    code <- emit_expr(func, ctx)
    is_function <- switch(func$kind,
      Name = !(func$id %in% ctx$known_vars) || !(func$id %in% any_object_names),
      Attribute = return(sub("^pyrt::py_getattr\\(", "pyrt::py_method(", code)),
      FALSE
    )
    if (is_function) code else sprintf("pyrt::py_callable(%s)", code)
  }

  emit_locals <- function(ctx) {
    if (ctx$scope$kind == "module") return("pyrt::py_globals(.py_mod_env)")
    # It would also have the variables of the comprehension.
    if (length(ctx$comp_vars) > 0L) stop("Unsupported: `locals()` inside a comprehension.")
    if (ctx$scope$kind == "class") {
      return(sprintf("pyrt::py_locals(%s, %s, class_body = TRUE)", ctx$frame, deparse_r_str(ctx$class_dict)))
    }
    variables <- function_variables(ctx)
    sprintf(
      "pyrt::py_locals(%s, %s%s)", if (isTRUE(ctx$in_cps)) ".py_gen_env" else ctx$frame, deparse_names(variables$own),
      if (length(variables$free) > 0L) sprintf(", free = %s", deparse_names(variables$free)) else ""
    )
  }

  deparse_names <- function(names) {
    if (length(names) == 0L) return("character()")
    sprintf("c(%s)", paste(vapply(names, deparse_r_str, character(1)), collapse = ", "))
  }

  # Variables of the function in the order of Python: those that inner functions use come after the others, and those of
  # the functions around it are last.
  function_variables <- function(ctx) {
    around <- character()
    outer <- ctx$parent
    while (!is.null(outer)) {
      if (outer$scope$kind == "function") around <- c(around, outer$scope$locals)
      outer <- outer$parent
    }
    scope <- ctx$scope
    own <- unique(c(scope$params, setdiff(scope$locals, scope$cells), scope$locals))
    list(own = own, free = sort(intersect(scope$free, around), method = "radix"))
  }

  emit_call <- function(node, ctx) {
    # 0-argument `super()` inside a class method -> `pyrt::py_super(Cls, self)`.
    if (is_py_ast(node$func, "Name") && identical(node$func$id, "super") &&
        length(node$args) == 0L && length(node$keywords) == 0L &&
        !is.null(ctx$class_ref) && !is.null(ctx$self_param)) {
      return(sprintf("pyrt::py_super(%s, %s)", ctx$class_ref, r_ident(ctx$self_param)))
    }
    if (is_py_ast(node$func, "Name") && identical(node$func$id, "super") &&
        length(node$args) == 2L && !("super" %in% ctx$known_vars)) {
      return(sprintf("pyrt::py_super(%s, %s)", emit_expr(node$args[[1L]], ctx), emit_expr(node$args[[2L]], ctx)))
    }

    if (is_py_ast(node$func, "Name") && identical(node$func$id, "globals") &&
        length(node$args) == 0L && length(node$keywords) == 0L && !("globals" %in% ctx$known_vars)) {
      return("pyrt::py_globals(.py_mod_env)")
    }
    # `locals()`; without an argument, `vars()` is the same and `dir()` gives its names.
    if (is_py_ast(node$func, "Name") && node$func$id %in% c("locals", "vars", "dir") &&
        length(node$args) == 0L && length(node$keywords) == 0L && !(node$func$id %in% ctx$known_vars)) {
      variables <- emit_locals(ctx)
      return(if (node$func$id == "dir") sprintf('pyrt::py_builtin("sorted")(%s)', variables) else variables)
    }

    fn_code <- emit_callee(node$func, ctx)
    has_star <- any(vapply(node$args, function(a) is_py_ast(a, "Starred"), logical(1)))
    has_kwstar <- any(vapply(node$keywords, function(k) is.null(k$arg), logical(1)))

    if (!has_star && !has_kwstar) {
      pos_str <- vapply(node$args, emit_expr, character(1), ctx = ctx)
      kw_str <- vapply(node$keywords, function(kw) {
        paste0(r_ident(kw$arg), " = ", emit_expr(kw$value, ctx))
      }, character(1))
      all_str <- c(pos_str, kw_str)
      return(sprintf("%s(%s)", fn_code, paste(all_str, collapse = ", ")))
    }

    pos_chunks <- vapply(node$args, function(a) {
      if (is_py_ast(a, "Starred")) {
        sprintf("pyrt::py_collect(%s)", emit_expr(a$value, ctx))
      } else {
        sprintf("list(%s)", emit_expr(a, ctx))
      }
    }, character(1))
    pos_code <- if (length(pos_chunks) == 0L) "list()" else sprintf("c(%s)", paste(pos_chunks, collapse = ", "))

    kw_chunks <- vapply(node$keywords, function(kw) {
      if (is.null(kw$arg)) {
        d_expr <- emit_expr(kw$value, ctx)
        sprintf("pyrt::py_unpack_kwargs(%s)", d_expr)
      } else {
        sprintf("list(%s = %s)", r_ident(kw$arg), emit_expr(kw$value, ctx))
      }
    }, character(1))
    kw_code <- if (length(kw_chunks) == 0L) "list()" else sprintf("c(%s)", paste(kw_chunks, collapse = ", "))

    sprintf("pyrt::py_call(%s, %s, %s)", fn_code, pos_code, kw_code)
  }

  # ---- Function signature & Lambda lowering ---------------------------------

  build_signature <- function(args_node, ctx) {
    pos_args <- c(args_node$posonlyargs, args_node$args)
    n_pos <- length(pos_args)
    n_def <- length(args_node$defaults)
    def_offset <- n_pos - n_def

    # Python evaluates defaults once, when it runs the `def`.
    hoisted <- character()
    default_code <- function(node) {
      code <- emit_expr(node, ctx)
      is_literal <- is_py_ast(node, "Constant") ||
        (is_py_ast(node, "UnaryOp") && is_py_ast(node$operand, "Constant"))
      if (is_literal) return(code)
      var <- gensym("def")
      hoisted <<- c(hoisted, sprintf("%s <- %s", var, code))
      var
    }
    # Callers cannot use the name of a positional-only parameter as a keyword.
    is_pos_only <- seq_len(n_pos) <= length(args_node$posonlyargs)
    pos_names <- vapply(pos_args, function(p) r_ident(p$arg), character(1))
    pos_only <- vapply(args_node$posonlyargs, function(p) paste0(".pos_", p$arg), character(1))
    pos_formals <- c(pos_only, pos_names[!is_pos_only])
    param_names <- c(pos_formals, vapply(args_node$kwonlyargs, function(p) r_ident(p$arg), character(1)))

    sig_parts <- character()
    for (i in seq_len(n_pos)) {
      p_name <- pos_formals[[i]]
      if (i > def_offset) {
        d_expr <- default_code(args_node$defaults[[i - def_offset]])
        sig_parts <- c(sig_parts, paste0(p_name, " = ", d_expr))
      } else {
        sig_parts <- c(sig_parts, p_name)
      }
    }

    has_vararg <- !is.null(args_node$vararg)
    has_kwarg <- !is.null(args_node$kwarg)

    # Without `...`, R would match positional arguments to keyword-only parameters.
    has_kwonly <- length(args_node$kwonlyargs) > 0L
    if (has_vararg || has_kwonly) {
      sig_parts <- c(sig_parts, "...")
    }

    for (j in seq_along(args_node$kwonlyargs)) {
      kw_name <- r_ident(args_node$kwonlyargs[[j]]$arg)
      kw_def <- args_node$kw_defaults[[j]]
      if (!is.null(kw_def)) {
        sig_parts <- c(sig_parts, paste0(kw_name, " = ", default_code(kw_def)))
      } else {
        sig_parts <- c(sig_parts, kw_name)
      }
    }

    if (!has_vararg && !has_kwonly && has_kwarg) {
      sig_parts <- c(sig_parts, "...")
    }

    prologue <- if (length(param_names) > 0L) {
      sprintf("pyrt::py_check_args(%s)", paste(param_names, collapse = ", "))
    } else {
      character()
    }
    for (name in intersect(syntax_names, gsub("`", "", param_names, fixed = TRUE))) {
      prologue <- c(
        prologue,
        sprintf("%s <- base::get(\"%s\", inherits = FALSE)", private_name(name), name),
        sprintf("base::rm(list = \"%s\")", name)
      )
    }
    if (any(is_pos_only)) prologue <- c(prologue, sprintf("%s <- %s", pos_names[is_pos_only], pos_only))
    if (has_kwonly && !has_vararg && !has_kwarg) {
      prologue <- c(
        prologue, "if (...length() > 0L) pyrt::py_split_varargs(list(...), vararg = FALSE, kwarg = FALSE)"
      )
    }
    if (has_vararg || has_kwarg) {
      va_sym <- gensym("va")
      prologue <- c(
        prologue,
        sprintf(
          "%s <- pyrt::py_split_varargs(list(...), vararg = %s, kwarg = %s)",
          va_sym,
          if (has_vararg) "TRUE" else "FALSE",
          if (has_kwarg) "TRUE" else "FALSE"
        )
      )
      if (has_vararg) {
        prologue <- c(prologue, sprintf("%s <- %s$args", r_ident(args_node$vararg$arg), va_sym))
      }
      if (has_kwarg) {
        prologue <- c(prologue, sprintf("%s <- %s$kwargs", r_ident(args_node$kwarg$arg), va_sym))
      }
    }

    list(
      sig = paste(sig_parts, collapse = ", "),
      params = param_names,
      prologue = prologue,
      hoisted = hoisted
    )
  }

  wrap_hoisted <- function(fn_code, hoisted) {
    if (length(hoisted) == 0L) return(fn_code)
    paste("(function() {", indent_lines(paste(c(hoisted, fn_code), collapse = "\n"), 2L), "})()", sep = "\n")
  }

  emit_lambda <- function(node, ctx) {
    fn_scope <- analyze_python(node)$scope
    sig_info <- build_signature(node$args, ctx)
    fn_ctx <- make_ctx(fn_scope, parent_ctx = ctx,
                       current_class = ctx$current_class, self_param = ctx$self_param)
    # As in functions, error messages take the name from the first line.
    qualname <- paste0(ctx$qualname, "<lambda>")
    fn_ctx$qualname <- paste0(qualname, ".<locals>.")
    sig_info$prologue <- c(deparse_ascii_str(qualname), sig_info$prologue)
    if (isTRUE(fn_scope$is_generator)) {
      fn_ctx$in_cps <- TRUE
      fn_ctx$local_env <- ".py_gen_env"
      result <- ast_node("Return", value = node$body, .loc = attr(node, "loc"))
      lines <- c(
        sig_info$prologue,
        ".py_gen_env <- environment()",
        "pyrt::py_generator(function(.py_sent = NULL) {",
        indent_lines(emit_cps_stmts(list(result), "function() pyrt::py_stop_iteration()", NULL, NULL, fn_ctx), 2L),
        "})"
      )
      fn_code <- sprintf("function(%s) {\n%s\n}", sig_info$sig, indent_lines(paste(lines, collapse = "\n"), 2L))
      return(numbered(wrap_hoisted(fn_code, sig_info$hoisted), node))
    }
    body_code <- emit_expr(node$body, fn_ctx)
    fn_code <- sprintf("function(%s) { %s; %s }", sig_info$sig, paste(sig_info$prologue, collapse = "; "), body_code)
    numbered(wrap_hoisted(fn_code, sig_info$hoisted), node)
  }

  # Code of a function that knows its line in the Python file.
  numbered <- function(fn_code, node) {
    line <- attr(node, "loc")$lineno
    if (!numbered_functions || is.null(line)) return(fn_code)
    sprintf("structure(%s, .py_line = %dL)", fn_code, as.integer(line))
  }

  # ---- Comprehensions & Generator Expressions -------------------------------

  # Comprehension targets are local to the comprehension, whatever the
  # enclosing scope declares.
  comp_ctx <- function(node, ctx) {
    targets <- unlist(lapply(node$generators, function(g) collect_target_ids(g$target)))
    ctx$outer_walrus <- if (!is.null(ctx$walrus_env)) {
      ctx$walrus_env
    } else if (isTRUE(ctx$in_cps)) {
      ".py_gen_env"
    } else {
      "environment()"
    }
    ctx$walrus_env <- ".py_outer"
    ctx$known_vars <- unique(c(ctx$known_vars, targets))
    ctx$comp_vars <- unique(c(ctx$comp_vars, targets))
    ctx$in_cps <- FALSE
    ctx
  }

  has_walrus <- function(node) {
    if (is_py_ast(node, "NamedExpr")) return(TRUE)
    if (!is.list(node)) return(FALSE)
    any(vapply(node, has_walrus, logical(1)))
  }

  emit_comp <- function(node, kind, ctx) {
    # Python evaluates the first iterable outside the comprehension.
    outer_ctx <- ctx
    outer_ctx$frame <- sprintf("parent.env(%s)", ctx$frame)
    ctx <- comp_ctx(node, ctx)
    out_var <- gensym("comp")
    init_code <- if (kind == "dict") {
      sprintf("%s <- pyrt::py_dict()", out_var)
    } else {
      sprintf("%s <- list()", out_var)
    }
    inner <- if (kind == "dict") {
      sprintf("%s$set(%s, %s)", out_var,
              emit_expr(node$key, ctx),
              emit_expr(node$value, ctx))
    } else {
      sprintf("%s[length(%s) + 1L] <- list(%s)", out_var, out_var,
              emit_expr(node$elt, ctx))
    }

    body <- inner
    for (g_idx in rev(seq_along(node$generators))) {
      gen <- node$generators[[g_idx]]
      for (if_node in rev(gen$ifs)) {
        body <- sprintf("if (pyrt::py_bool(%s)) {\n%s\n}",
                        emit_expr(if_node, ctx),
                        indent_lines(body, 2L))
      }
      it_var <- gensym("it")
      step_var <- gensym("step")
      if (is_native_range(gen$target, gen$iter, ctx)) {
        body <- paste(
          sprintf("for (%s in pyrt::py_range_seq(%s)) {", step_var, emit_args(gen$iter$args, ctx)),
          indent_lines(emit_assign_target(gen$target, step_var, ctx), 2L),
          indent_lines(body, 2L),
          "}",
          sep = "\n"
        )
        next
      }
      bind_code <- emit_assign_target(gen$target, paste0(step_var, "$value"), ctx)
      body <- paste(
        sprintf("%s <- pyrt::py_iter(%s)", it_var, emit_iterated(gen$iter, if (g_idx == 1L) outer_ctx else ctx)),
        "while (TRUE) {",
        sprintf("  %s <- pyrt::py_iter_step(%s)", step_var, it_var),
        sprintf("  if (%s$stopped) break", step_var),
        indent_lines(bind_code, 2L),
        indent_lines(body, 2L),
        "}",
        sep = "\n"
      )
    }

    wrap_ret <- switch(kind,
      list = sprintf("pyrt::py_list(%s)", out_var),
      set = sprintf("pyrt::py_set(%s)", out_var),
      dict = out_var
    )
    walrus <- has_walrus(node)
    sprintf("(function(%s) {\n%s\n%s\n%s\n})(%s)",
            if (walrus) ".py_outer" else "",
            indent_lines(paste(c(if (walrus) "force(.py_outer)", init_code), collapse = "\n"), 2L),
            indent_lines(body, 2L),
            indent_lines(wrap_ret, 2L),
            if (walrus) ctx$outer_walrus else "")
  }

  emit_genexp <- function(node, ctx) {
    # Python evaluates the first iterable at once, and the rest on demand.
    source_code <- sprintf("pyrt::py_iter(%s)", emit_iterated(node$generators[[1L]]$iter, ctx))
    ctx <- comp_ctx(node, ctx)
    ctx$comp_vars <- c(ctx$comp_vars, ".py_source")
    inner_stmt <- ast_node("Expr", value = ast_node("Yield", value = node$elt))
    for (g_idx in rev(seq_along(node$generators))) {
      gen <- node$generators[[g_idx]]
      for (if_node in rev(gen$ifs)) {
        inner_stmt <- ast_node("If", test = if_node, body = list(inner_stmt), orelse = list())
      }
      iter <- if (g_idx == 1L) ast_node("Name", id = ".py_source") else gen$iter
      inner_stmt <- ast_node("For", target = gen$target, iter = iter,
                             body = list(inner_stmt), orelse = list())
    }
    ctx$in_cps <- TRUE
    cps_body <- emit_cps_stmts(list(inner_stmt), "function() pyrt::py_stop_iteration()",
                               NULL, NULL, ctx)
    walrus <- has_walrus(node)
    paste(
      sprintf("(function(.py_source%s) {", if (walrus) ", .py_outer" else ""),
      sprintf("  force(.py_source)%s", if (walrus) "\n  force(.py_outer)" else ""),
      "  .py_gen_env <- environment()",
      "  pyrt::py_generator(function(.py_sent = NULL) {",
      indent_lines(cps_body, 4L),
      "  })",
      sprintf("})(%s%s)", source_code, if (walrus) paste0(", ", ctx$outer_walrus) else ""),
      sep = "\n"
    )
  }

  # ---- Assignment & Target Lowering -----------------------------------------

  emit_name_store <- function(id, rhs_code, ctx) {
    id <- mangle(id, ctx)
    if (id %in% ctx$comp_vars) {
      if (isTRUE(ctx$in_cps)) {
        return(sprintf("assign(%s, %s, envir = .py_gen_env)", deparse_r_str(id), rhs_code))
      }
      return(sprintf("%s <- %s", r_ident(id), rhs_code))
    }
    if (ctx$scope$kind != "module" && id %in% ctx$globals) {
      return(sprintf("assign(%s, %s, envir = .py_mod_env)", deparse_r_str(id), rhs_code))
    }
    if (ctx$scope$kind != "module" && id %in% ctx$nonlocals) {
      return(sprintf("%s <<- %s", r_ident(id), rhs_code))
    }
    if (isTRUE(ctx$in_cps)) {
      return(sprintf("assign(%s, %s, envir = .py_gen_env)", deparse_r_str(id), rhs_code))
    }
    if (ctx$scope$kind == "class") {
      return(sprintf("%s[%s] <- list(%s)", ctx$class_dict, deparse_r_str(id), rhs_code))
    }
    sprintf("%s <- %s", r_ident(id), rhs_code)
  }

  emit_assign_target <- function(target, rhs_code, ctx) {
    switch(target$kind,
      Name = emit_name_store(target$id, rhs_code, ctx),
      Attribute = sprintf(
        "pyrt::py_setattr(%s, %s, %s)",
        emit_expr(target$value, ctx),
        deparse_r_str(mangle(target$attr, ctx)),
        rhs_code
      ),
      Subscript = sprintf(
        "pyrt::py_setitem(%s, %s, %s)",
        emit_expr(target$value, ctx),
        emit_expr(target$slice, ctx),
        rhs_code
      ),
      Tuple = ,
      List = {
        elts <- target$elts
        star_idx <- which(vapply(elts, function(e) is_py_ast(e, "Starred"), logical(1)))
        uvar <- gensym("unp")
        if (length(star_idx) == 0L) {
          lines <- sprintf("%s <- pyrt::py_unpack(%s, %dL)", uvar, rhs_code, length(elts))
          for (i in seq_along(elts)) {
            lines <- c(lines, emit_assign_target(elts[[i]], sprintf("%s[[%dL]]", uvar, i), ctx))
          }
          paste(lines, collapse = "\n")
        } else {
          si <- star_idx[[1L]]
          n_before <- si - 1L
          n_after <- length(elts) - si
          lines <- sprintf("%s <- pyrt::py_unpack(%s, %dL, %dL, TRUE)", uvar, rhs_code, n_before, n_after)
          for (i in seq_along(elts)) {
            tgt_i <- if (i == si) elts[[i]]$value else elts[[i]]
            lines <- c(lines, emit_assign_target(tgt_i, sprintf("%s[[%dL]]", uvar, i), ctx))
          }
          paste(lines, collapse = "\n")
        }
      },
      stop(sprintf("Unsupported assignment target kind: '%s'", target$kind))
    )
  }

  # ---- CPS Generator Compiler (`yield` / `yield from`) ----------------------

  # Each statement is a continuation of the one before. They stand side by side, the last one first: R's parser
  # does not accept functions that are nested more than about 25 levels deep.
  emit_cps_stmts <- function(stmts, k_code, break_k, cont_k, ctx) {
    if (length(stmts) == 0L) {
      return(sprintf("pyrt::py_bounce(%s)", k_code))
    }
    steps <- character()
    next_k <- k_code
    for (i in rev(seq_along(stmts)[-1L])) {
      k_sym <- gensym("k")
      steps <- c(
        steps,
        sprintf("%s <- function(.py_sent = NULL) {", k_sym),
        indent_lines(emit_cps_stmt(stmts[[i]], next_k, break_k, cont_k, ctx), 2L),
        "}"
      )
      next_k <- k_sym
    }
    paste(c(steps, emit_cps_stmt(stmts[[1L]], next_k, break_k, cont_k, ctx)), collapse = "\n")
  }

  emit_cps_stmt <- function(stmt, k_code, break_k, cont_k, ctx) {
    if (!ast_has_yield(stmt) && !ast_has_control_jump(stmt)) {
      normal <- emit_stmt(stmt, ctx)
      return(paste(normal, sprintf("pyrt::py_bounce(%s)", k_code), sep = "\n"))
    }
    if (stmt$kind == "While" && ast_has_yield(stmt$test)) {
      # The statements before the test belong to the loop.
      test <- hoist_yields(stmt$test, function() gensym("yield"))
      loop_fn <- gensym("wloop")
      choice <- gensym("wtest")
      return(paste(
        sprintf("%s <- function(.py_sent = NULL) {", loop_fn),
        sprintf("  %s <- function(.py_sent = NULL) {", choice),
        sprintf("    if (pyrt::py_bool(%s)) {", emit_expr(test$expr, ctx)),
        indent_lines(emit_cps_stmts(stmt$body, loop_fn, k_code, loop_fn, ctx), 6L),
        "    } else {",
        indent_lines(emit_cps_stmts(stmt$orelse, k_code, break_k, cont_k, ctx), 6L),
        "    }",
        "  }",
        indent_lines(emit_cps_stmts(test$pre, choice, NULL, NULL, ctx), 2L),
        "}",
        sprintf("pyrt::py_bounce(%s)", loop_fn),
        sep = "\n"
      ))
    }
    hoisted <- hoist_statement(stmt, function() gensym("yield"))
    if (length(hoisted$pre) > 0L) {
      return(emit_cps_stmts(c(hoisted$pre, list(hoisted$stmt)), k_code, break_k, cont_k, ctx))
    }
    stmt <- hoisted$stmt

    switch(stmt$kind,
      Expr = {
        v <- stmt$value
        if (is_py_ast(v, "Yield")) {
          val_code <- if (is.null(v$value)) "pyrt::py_none()" else emit_expr(v$value, ctx)
          return(sprintf("pyrt::py_yield(%s, cont = %s)", val_code, k_code))
        }
        if (is_py_ast(v, "YieldFrom")) {
          return(sprintf("pyrt::py_yield_from(%s, function(.py_sent) pyrt::py_bounce(%s))",
                         emit_expr(v$value, ctx), k_code))
        }
        paste(emit_expr(v, ctx), sprintf("pyrt::py_bounce(%s)", k_code), sep = "\n")
      },
      Assign = {
        if (is_py_ast(stmt$value, "YieldFrom") || (length(stmt$targets) > 1L && is_py_ast(stmt$value, "Yield"))) {
          bind_code <- vapply(stmt$targets, emit_assign_target, character(1), rhs_code = ".py_sent", ctx = ctx)
          recv <- paste(
            "function(.py_sent = pyrt::py_none()) {",
            indent_lines(paste(bind_code, collapse = "\n"), 2L),
            sprintf("  pyrt::py_bounce(%s)", k_code),
            "}",
            sep = "\n"
          )
          value <- emit_expr(stmt$value$value, ctx)
          return(if (is_py_ast(stmt$value, "Yield")) {
            sprintf("pyrt::py_yield(%s, cont = %s)", value, recv)
          } else {
            sprintf("pyrt::py_yield_from(%s, %s)", value, recv)
          })
        }
        if (length(stmt$targets) == 1L && is_py_ast(stmt$value, "Yield")) {
          val_code <- if (is.null(stmt$value$value)) "pyrt::py_none()" else emit_expr(stmt$value$value, ctx)
          recv_fn <- gensym("krecv")
          bind_code <- emit_assign_target(stmt$targets[[1L]], ".py_sent", ctx)
          return(paste(
            sprintf("%s <- function(.py_sent = pyrt::py_none()) {", recv_fn),
            indent_lines(bind_code, 2L),
            sprintf("  pyrt::py_bounce(%s)", k_code),
            "}",
            sprintf("pyrt::py_yield(%s, cont = %s)", val_code, recv_fn),
            sep = "\n"
          ))
        }
        paste(emit_stmt(stmt, ctx), sprintf("pyrt::py_bounce(%s)", k_code), sep = "\n")
      },
      Return = {
        if (is_py_ast(stmt$value, c("Yield", "YieldFrom"))) {
          helper <- if (is_py_ast(stmt$value, "Yield")) "pyrt::py_yield" else "pyrt::py_yield_from"
          return(sprintf("%s(%s, function(.py_sent = pyrt::py_none()) pyrt::py_stop_iteration(.py_sent))",
                         helper, emit_expr(stmt$value$value, ctx)))
        }
        val_code <- if (is.null(stmt$value)) "pyrt::py_none()" else emit_expr(stmt$value, ctx)
        sprintf("pyrt::py_stop_iteration(%s)", val_code)
      },
      Break = {
        sprintf("pyrt::py_bounce(%s)", break_k)
      },
      Continue = {
        sprintf("pyrt::py_bounce(%s)", cont_k)
      },
      If = {
        cond_code <- emit_expr(stmt$test, ctx)
        then_code <- emit_cps_stmts(stmt$body, k_code, break_k, cont_k, ctx)
        else_code <- emit_cps_stmts(stmt$orelse, k_code, break_k, cont_k, ctx)
        paste(
          sprintf("if (pyrt::py_bool(%s)) {", cond_code),
          indent_lines(then_code, 2L),
          "} else {",
          indent_lines(else_code, 2L),
          "}",
          sep = "\n"
        )
      },
      While = {
        loop_fn <- gensym("wloop")
        after_orelse <- if (length(stmt$orelse) == 0L) {
          k_code
        } else {
          or_body <- emit_cps_stmts(stmt$orelse, k_code, break_k, cont_k, ctx)
          paste0("function() {\n", indent_lines(or_body, 2L), "\n}")
        }
        body_cps <- emit_cps_stmts(stmt$body, loop_fn, k_code, loop_fn, ctx)
        paste(
          sprintf("%s <- function(.py_sent = NULL) {", loop_fn),
          sprintf("  if (pyrt::py_bool(%s)) {", emit_expr(stmt$test, ctx)),
          indent_lines(body_cps, 4L),
          "  } else {",
          sprintf("    pyrt::py_bounce(%s)", after_orelse),
          "  }",
          "}",
          sprintf("pyrt::py_bounce(%s)", loop_fn),
          sep = "\n"
        )
      },
      For = ,
      AsyncFor = {
        it_var <- gensym("forit")
        loop_fn <- gensym("forloop")
        step_var <- gensym("forstep")
        after_orelse <- if (length(stmt$orelse) == 0L) {
          k_code
        } else {
          or_body <- emit_cps_stmts(stmt$orelse, k_code, break_k, cont_k, ctx)
          paste0("function() {\n", indent_lines(or_body, 2L), "\n}")
        }
        bind_code <- emit_assign_target(stmt$target, paste0(step_var, "$value"), ctx)
        body_cps <- emit_cps_stmts(stmt$body, loop_fn, k_code, loop_fn, ctx)
        paste(
          sprintf("assign(%s, pyrt::py_iter(%s), envir = .py_gen_env)", deparse_r_str(it_var), emit_iterated(stmt$iter, ctx)),
          sprintf("%s <- function(.py_sent = NULL) {", loop_fn),
          sprintf("  %s <- pyrt::py_iter_step(%s)", step_var, it_var),
          sprintf("  if (%s$stopped) return(pyrt::py_bounce(%s))", step_var, after_orelse),
          indent_lines(bind_code, 2L),
          indent_lines(body_cps, 2L),
          "}",
          sprintf("pyrt::py_bounce(%s)", loop_fn),
          sep = "\n"
        )
      },
      Try = ,
      TryStar = emit_cps_try(stmt, k_code, break_k, cont_k, ctx),
      With = ,
      AsyncWith = emit_cps_with(stmt, k_code, break_k, cont_k, ctx),
      Match = emit_match(stmt, ctx, emit_body = function(stmts) {
        emit_cps_stmts(stmts, k_code, break_k, cont_k, ctx)
      }),
      stop(sprintf("Unsupported use of `yield` in a statement of kind '%s'.", stmt$kind))
    )
  }

  leave <- function(k) if (is.null(k)) NULL else sprintf("pyrt::py_leave(%s)", k)

  emit_cps_try <- function(stmt, k_code, break_k, cont_k, ctx) {
    if (length(stmt$finalbody) > 0L) {
      protected <- stmt
      protected$finalbody <- list()
      fin <- gensym("fin")
      body_code <- if (length(stmt$handlers) == 0L) {
        emit_cps_stmts(c(stmt$body, stmt$orelse), leave(k_code), leave(break_k), leave(cont_k), ctx)
      } else {
        emit_cps_try(protected, leave(k_code), leave(break_k), leave(cont_k), ctx)
      }
      return(paste(
        sprintf("%s <- function(.py_next) {", fin),
        "  force(.py_next)",
        indent_lines(emit_cps_stmts(stmt$finalbody, ".py_next", break_k, cont_k, ctx), 2L),
        "}",
        "pyrt::py_gen_block(",
        "  function() {",
        indent_lines(body_code, 4L),
        "  },",
        sprintf("  on_exc = function(.py_exc) %s(function(...) pyrt::py_reraise(.py_exc)),", fin),
        sprintf("  on_exit = function(.py_step) %s(function(...) .py_step)", fin),
        ")",
        sep = "\n"
      ))
    }
    after_body <- k_code
    orelse_def <- NULL
    if (length(stmt$orelse) > 0L) {
      after_body <- gensym("else")
      orelse_def <- paste(
        sprintf("%s <- function(.py_sent = NULL) {", after_body),
        indent_lines(emit_cps_stmts(stmt$orelse, k_code, break_k, cont_k, ctx), 2L),
        "}",
        sep = "\n"
      )
    }
    body_code <- emit_cps_stmts(stmt$body, leave(after_body), leave(break_k), leave(cont_k), ctx)
    exc_var <- gensym("exc")
    handlers <- if (stmt$kind == "TryStar") {
      emit_cps_star_handlers(stmt$handlers, exc_var, k_code, ctx)
    } else {
      emit_handlers(stmt$handlers, exc_var, ctx, function(stmts, h_ctx) {
        emit_cps_stmts(stmts, k_code, break_k, cont_k, h_ctx)
      })
    }
    paste(c(
      orelse_def,
      "pyrt::py_gen_block(",
      "  function() {",
      indent_lines(body_code, 4L),
      "  },",
      sprintf("  on_exc = function(%s) {", exc_var),
      indent_lines(handlers, 4L),
      "  }",
      ")"
    ), collapse = "\n")
  }

  emit_cps_with <- function(stmt, k_code, break_k, cont_k, ctx) {
    item <- stmt$items[[1L]]
    rest <- stmt
    rest$items <- stmt$items[-1L]
    body <- if (length(rest$items) == 0L) stmt$body else list(rest)
    mgr <- gensym("mgr")
    exit <- sprintf('pyrt::py_getattr(%s, "__exit__")', mgr)
    enter <- sprintf("pyrt::py_enter(%s)", mgr)
    paste(
      sprintf("%s <- %s", mgr, emit_expr(item$context_expr, ctx)),
      if (is.null(item$optional_vars)) enter else emit_assign_target(item$optional_vars, enter, ctx),
      "pyrt::py_gen_block(",
      "  function() {",
      indent_lines(emit_cps_stmts(body, leave(k_code), leave(break_k), leave(cont_k), ctx), 4L),
      "  },",
      "  on_exc = function(.py_exc) {",
      "    .py_val <- pyrt::py_exc_value(.py_exc)",
      sprintf('    if (pyrt::py_bool(%s(pyrt::py_builtin("type")(.py_val), .py_val, NULL))) {', exit),
      sprintf("      pyrt::py_bounce(%s)", k_code),
      "    } else {",
      "      pyrt::py_reraise(.py_exc)",
      "    }",
      "  },",
      "  on_exit = function(.py_step) {",
      sprintf("    %s(NULL, NULL, NULL)", exit),
      "    .py_step",
      "  }",
      ")",
      sep = "\n"
    )
  }

  ast_has_control_jump <- function(node) {
    if (is.null(node)) return(FALSE)
    if (is.list(node) && !is_py_ast(node)) {
      return(any(vapply(node, ast_has_control_jump, logical(1))))
    }
    if (!is_py_ast(node)) return(FALSE)
    if (node$kind %in% c("Return", "Break", "Continue")) return(TRUE)
    if (node$kind %in% c("For", "AsyncFor", "While")) {
      # `break` and `continue` in the body of a loop belong to that loop.
      return(contains_return(node$body) || ast_has_control_jump(node$orelse))
    }
    if (node$kind %in% c("FunctionDef", "AsyncFunctionDef", "ClassDef", "Lambda")) return(FALSE)
    for (fn in setdiff(names(node), "kind")) {
      if (ast_has_control_jump(node[[fn]])) return(TRUE)
    }
    FALSE
  }

  contains_return <- function(node) {
    if (is_py_ast(node, "Return")) return(TRUE)
    if (is_py_ast(node, c("FunctionDef", "AsyncFunctionDef", "ClassDef", "Lambda"))) return(FALSE)
    is.list(node) && any(vapply(node, contains_return, logical(1)))
  }

  # ---- Statement Lowering ---------------------------------------------------

  emit_stmts <- function(stmts, ctx) {
    if (length(stmts) == 0L) return("invisible(NULL)")
    lines <- vapply(stmts, emit_stmt, character(1), ctx = ctx)
    lines <- lines[nzchar(lines)]
    if (length(lines) == 0L) "invisible(NULL)" else paste(lines, collapse = "\n")
  }

  emit_stmt <- function(node, ctx) {
    switch(node$kind,
      Expr = {
        emit_expr(node$value, ctx)
      },
      Assign = {
        rhs <- emit_expr(node$value, ctx)
        if (length(node$targets) == 1L) {
          emit_assign_target(node$targets[[1L]], rhs, ctx)
        } else {
          tmp <- gensym("rhs")
          assigns <- vapply(node$targets, function(t) {
            emit_assign_target(t, tmp, ctx)
          }, character(1))
          paste(c(sprintf("%s <- %s", tmp, rhs), assigns), collapse = "\n")
        }
      },
      AnnAssign = {
        if (is.null(node$value)) {
          ""
        } else {
          emit_assign_target(node$target, emit_expr(node$value, ctx), ctx)
        }
      },
      AugAssign = emit_aug_assign(node, ctx),
      Delete = {
        ops <- vapply(node$targets, function(t) {
          switch(t$kind,
            Subscript = sprintf("pyrt::py_delitem(%s, %s)",
                                emit_expr(t$value, ctx),
                                emit_expr(t$slice, ctx)),
            Attribute = sprintf("pyrt::py_delattr(%s, %s)",
                                emit_expr(t$value, ctx),
                                deparse_r_str(mangle(t$attr, ctx))),
            Name = emit_name_delete(t$id, ctx),
            Tuple = ,
            List = emit_stmt(ast_node("Delete", targets = t$elts), ctx),
            stop(sprintf("Unsupported `del` target: '%s'", t$kind))
          )
        }, character(1))
        paste(ops, collapse = "\n")
      },
      Pass = "invisible(NULL)",
      Global = "",
      Nonlocal = "",
      TypeAlias = emit_type_alias(node, ctx),
      Return = {
        val <- if (is.null(node$value)) "pyrt::py_none()" else emit_expr(node$value, ctx)
        sprintf("return(%s)", val)
      },
      Break = {
        if (!is.null(ctx$loop_flag)) {
          sprintf("{ %s <- TRUE; break }", ctx$loop_flag)
        } else {
          "break"
        }
      },
      Continue = "next",
      If = emit_if(node, ctx),
      While = emit_while(node, ctx),
      For = ,
      AsyncFor = emit_for(node, ctx),
      FunctionDef = ,
      AsyncFunctionDef = emit_function_def(node, ctx),
      ClassDef = emit_class_def(node, ctx),
      Raise = emit_raise(node, ctx),
      Assert = {
        test_code <- emit_expr(node$test, ctx)
        msg_code <- if (is.null(node$msg)) "NULL" else emit_expr(node$msg, ctx)
        sprintf("pyrt::py_assert(%s, %s)", test_code, msg_code)
      },
      Try = ,
      TryStar = emit_try(node, ctx),
      With = ,
      AsyncWith = emit_with(node, ctx),
      Match = emit_match(node, ctx),
      Import = emit_import(node, ctx),
      ImportFrom = emit_import_from(node, ctx),
      stop(sprintf("Unsupported statement node kind: '%s'", node$kind))
    )
  }

  emit_name_delete <- function(id, ctx) {
    if (ctx$scope$kind == "class") return(sprintf("%s[%s] <- NULL", ctx$class_dict, deparse_r_str(id)))
    if (id %in% ctx$nonlocals) stop(sprintf("Unsupported: `del` of the nonlocal name '%s'.", id))
    env <- if (ctx$scope$kind != "module" && id %in% ctx$globals) {
      ".py_mod_env"
    } else if (isTRUE(ctx$in_cps)) {
      ".py_gen_env"
    } else {
      "environment()"
    }
    sprintf("rm(%s, envir = %s)", r_ident(id), env)
  }

  # `target op= value` evaluates the parts of the target once and, for mutable
  # objects, changes the object itself.
  emit_aug_assign <- function(node, ctx) {
    op <- switch(node$op$kind,
      Add = "add", Sub = "sub", Mult = "mul", Div = "truediv", FloorDiv = "floordiv",
      Mod = "mod", Pow = "pow", BitAnd = "and", BitOr = "or", BitXor = "xor",
      LShift = "lshift", RShift = "rshift", MatMult = "matmul"
    )
    setup <- character()
    once <- function(part) {
      code <- emit_expr(part, ctx)
      if (is_py_ast(part, c("Name", "Constant"))) return(code)
      var <- gensym("aug")
      setup <<- c(setup, sprintf("%s <- %s", var, code))
      var
    }
    update <- function(current) {
      sprintf('pyrt::py_inplace("%s", %s, %s)', op, current, emit_expr(node$value, ctx))
    }
    tgt <- node$target
    store <- switch(tgt$kind,
      Name = emit_name_store(tgt$id, update(emit_expr(tgt, ctx)), ctx),
      Attribute = {
        obj <- once(tgt$value)
        attr <- deparse_r_str(mangle(tgt$attr, ctx))
        sprintf("pyrt::py_setattr(%s, %s, %s)", obj, attr,
                update(sprintf("pyrt::py_getattr(%s, %s)", obj, attr)))
      },
      Subscript = {
        obj <- once(tgt$value)
        key <- once(tgt$slice)
        sprintf("pyrt::py_setitem(%s, %s, %s)", obj, key,
                update(sprintf("pyrt::py_getitem(%s, %s)", obj, key)))
      },
      stop(sprintf("Unsupported augmented assignment target: '%s'", tgt$kind))
    )
    paste(c(setup, store), collapse = "\n")
  }

  emit_if <- function(node, ctx) {
    cond <- emit_expr(node$test, ctx)
    body <- emit_stmts(node$body, ctx)
    if (length(node$orelse) == 0L) {
      paste(
        sprintf("if (pyrt::py_bool(%s)) {", cond),
        indent_lines(body, 2L),
        "}",
        sep = "\n"
      )
    } else if (length(node$orelse) == 1L && is_py_ast(node$orelse[[1L]], "If")) {
      paste(
        sprintf("if (pyrt::py_bool(%s)) {", cond),
        indent_lines(body, 2L),
        paste0("} else ", emit_if(node$orelse[[1L]], ctx)),
        sep = "\n"
      )
    } else {
      orelse <- emit_stmts(node$orelse, ctx)
      paste(
        sprintf("if (pyrt::py_bool(%s)) {", cond),
        indent_lines(body, 2L),
        "} else {",
        indent_lines(orelse, 2L),
        "}",
        sep = "\n"
      )
    }
  }

  emit_while <- function(node, ctx) {
    has_orelse <- length(node$orelse) > 0L
    flag <- if (has_orelse) gensym("broke") else NULL
    loop_ctx <- ctx
    loop_ctx$in_loop <- TRUE
    loop_ctx$loop_flag <- flag
    body <- emit_stmts(node$body, loop_ctx)
    loop_code <- paste(
      sprintf("while (pyrt::py_bool(%s)) {", emit_expr(node$test, ctx)),
      indent_lines(body, 2L),
      "}",
      sep = "\n"
    )
    if (!has_orelse) return(loop_code)
    orelse_code <- emit_stmts(node$orelse, ctx)
    paste(
      sprintf("%s <- FALSE", flag),
      loop_code,
      sprintf("if (!%s) {", flag),
      indent_lines(orelse_code, 2L),
      "}",
      sep = "\n"
    )
  }

  # Can R's own `for` loop run over this `range(...)`?
  is_native_range <- function(target, iter, ctx) {
    is_py_ast(target, "Name") &&
      is_py_ast(iter, "Call") &&
      is_py_ast(iter$func, "Name") &&
      identical(iter$func$id, "range") &&
      !("range" %in% ctx$known_vars) &&
      length(iter$keywords) == 0L &&
      length(iter$args) %in% 1:3 &&
      !any(vapply(iter$args, is_py_ast, logical(1), "Starred"))
  }

  emit_args <- function(args, ctx) {
    paste(vapply(args, emit_expr, character(1), ctx = ctx), collapse = ", ")
  }

  emit_for <- function(node, ctx) {
    has_orelse <- length(node$orelse) > 0L
    flag <- if (has_orelse) gensym("broke") else NULL
    loop_ctx <- ctx
    loop_ctx$in_loop <- TRUE
    loop_ctx$loop_flag <- flag

    # Fast-path optimization (Phase 8): lower `for <id> in range(...)` without
    # `else` clause directly to a native R `for` loop over `pyrt::py_range_seq(...)`
    # when `<id>` is a local variable.
    if (!has_orelse &&
        is_native_range(node$target, node$iter, ctx) &&
        !(node$target$id %in% ctx$globals) &&
        !(node$target$id %in% ctx$nonlocals)) {
      r_args <- emit_args(node$iter$args, ctx)
      body_code <- emit_stmts(node$body, loop_ctx)
      # A loop of R over nothing would set its variable to `NULL`.
      loop_var <- gensym("i")
      body_code <- paste(emit_name_store(node$target$id, loop_var, ctx), body_code, sep = "\n")
      return(paste(
        sprintf("for (%s in pyrt::py_range_seq(%s)) {", loop_var, r_args),
        indent_lines(body_code, 2L),
        "}",
        sep = "\n"
      ))
    }

    it_var <- gensym("it")
    step_var <- gensym("step")
    bind_code <- emit_assign_target(node$target, paste0(step_var, "$value"), loop_ctx)
    body_code <- emit_stmts(node$body, loop_ctx)
    loop_code <- paste(
      sprintf("%s <- pyrt::py_iter(%s)", it_var, emit_iterated(node$iter, ctx)),
      "while (TRUE) {",
      sprintf("  %s <- pyrt::py_iter_step(%s)", step_var, it_var),
      sprintf("  if (%s$stopped) break", step_var),
      indent_lines(bind_code, 2L),
      indent_lines(body_code, 2L),
      "}",
      sep = "\n"
    )
    if (!has_orelse) return(loop_code)
    orelse_code <- emit_stmts(node$orelse, ctx)
    paste(
      sprintf("%s <- FALSE", flag),
      loop_code,
      sprintf("if (!%s) {", flag),
      indent_lines(orelse_code, 2L),
      "}",
      sep = "\n"
    )
  }

  emit_function_value <- function(node, ctx, is_method = FALSE) {
    fn_scope <- analyze_python(node)$scope
    # A coroutine is a generator, also without `await` in it.
    is_generator <- isTRUE(fn_scope$is_generator) || !is.null(node$async)
    esc_info <- analyze_escape(node)
    sig_info <- build_signature(node$args, ctx)
    all_pos <- c(node$args$posonlyargs, node$args$args)
    self_p <- if (is_method && length(all_pos) >= 1L) all_pos[[1L]]$arg else ctx$self_param
    fn_ctx <- make_ctx(
      fn_scope,
      parent_ctx = ctx,
      in_cps = is_generator,
      current_class = ctx$current_class,
      self_param = self_p
    )
    fn_ctx$escape_info <- esc_info
    qualname <- paste0(ctx$qualname, node$name)
    fn_ctx$qualname <- paste0(qualname, ".<locals>.")
    fn_ctx$local_env <- if (is_generator) ".py_gen_env" else ".py_env"
    node <- mark_unbound_names(
      node, setdiff(fn_scope$locals, c(fn_scope$globals, fn_scope$nonlocals)), fn_scope$params
    )

    body_stmts <- node$body
    docstring <- docstring_of(body_stmts)
    if (!is.null(docstring)) body_stmts <- body_stmts[-1L]

    if (is_generator) {
      cps_code <- emit_cps_stmts(
        body_stmts,
        "function() pyrt::py_stop_iteration()",
        NULL, NULL, fn_ctx
      )
      lines <- c(
        sig_info$prologue,
        ".py_gen_env <- environment()",
        sprintf(
          "pyrt::%s(function(.py_sent = NULL) {\n%s\n}%s)", if (is.null(node$async)) "py_generator" else node$async,
          indent_lines(cps_code, 2L), if (is.null(node$async)) "" else paste0(", ", deparse_r_str(qualname))
        )
      )
    } else {
      body_code <- emit_stmts(body_stmts, fn_ctx)
      last_is_return <- length(body_stmts) > 0L &&
        body_stmts[[length(body_stmts)]]$kind %in% c("Return", "Raise")
      lines <- c(
        sig_info$prologue,
        if (grepl("pyrt::py_local(", body_code, fixed = TRUE)) ".py_env <- environment()",
        body_code,
        if (!last_is_return) "pyrt::py_none()" else character()
      )
    }

    # With a parameter called `next`, R's byte compiler takes `next` in a loop
    # for a call to that parameter. It does not look into evaluated code. Neither
    # does `R CMD check`, which fails on a parameter called `function` when there
    # is a function inside.
    quote_body <- "`next`" %in% sig_info$params ||
      ("`function`" %in% sig_info$params && any(grepl("function(", lines, fixed = TRUE)))
    if (quote_body && !is_generator) {
      body_lines <- lines[-seq_along(sig_info$prologue)]
      lines <- c(
        sig_info$prologue, "eval(quote({", indent_lines(paste(body_lines, collapse = "\n"), 2L), "}))"
      )
    }

    # Error messages about the arguments take the name of the function from here.
    lines <- c(deparse_ascii_str(qualname), lines)
    fn_code <- paste(
      sprintf("function(%s) {", sig_info$sig),
      indent_lines(paste(lines[nzchar(lines)], collapse = "\n"), 2L),
      "}",
      sep = "\n"
    )
    fn_code <- wrap_hoisted(fn_code, sig_info$hoisted)
    # The first decorator counts as the start of the function.
    first <- if (length(node$decorator_list) > 0L) node$decorator_list[[1L]] else node
    fn_code <- numbered(fn_code, first)
    if (!named_functions) return(fn_code)
    annotate <- if (annotated_functions) emit_function_annotate(node, ctx)
    sprintf("pyrt::py_function(%s, %s%s%s%s)", fn_code, deparse_r_str(node$name),
            if (qualname != node$name) paste0(", ", deparse_r_str(qualname)) else "",
            if (is.null(docstring)) "" else paste0(", doc = ", deparse_ascii_str(docstring)),
            if (is.null(annotate)) "" else paste0(", annotate = ", annotate))
  }

  # Code of a function, a class or an alias with type parameters, as in
  # `def f[T](x)`. `emit()` gives it in a scope that has the parameters.
  with_type_params <- function(node, ctx, emit) {
    params <- node$type_params
    if (length(params) == 0L) return(emit(ctx, NULL))
    names <- vapply(params, function(param) param$name, character(1))
    ctx$known_vars <- unique(c(ctx$known_vars, names))
    ctx$outer_known <- unique(c(ctx$outer_known, names))
    # Read as plain R variables, also in a class body and in a generator.
    ctx$comp_vars <- unique(c(ctx$comp_vars, names))
    definitions <- vapply(params, function(param) {
      bound <- if (!is.null(param$bound)) sprintf(", function() %s", emit_expr(param$bound, ctx)) else ""
      sprintf(
        "%s <- pyrt::py_type_param(%s, %s%s)", r_ident(param$name), deparse_r_str(param$kind),
        deparse_r_str(param$name), bound
      )
    }, character(1))
    tuple <- sprintf("pyrt::py_tuple(list(%s))", paste(vapply(names, r_ident, character(1)), collapse = ", "))
    lines <- paste(c(definitions, emit(ctx, tuple)), collapse = "\n")
    paste("(function() {", indent_lines(lines, 2L), "})()", sep = "\n")
  }

  emit_generic_function <- function(node, ctx, is_method) {
    with_type_params(node, ctx, function(ctx, params) {
      code <- emit_function_value(node, ctx, is_method = is_method)
      if (is.null(params)) code else sprintf("structure(%s, `__type_params__` = %s)", code, params)
    })
  }

  emit_type_alias <- function(node, ctx) {
    name <- node$name$id
    code <- with_type_params(node, ctx, function(ctx, params) {
      sprintf(
        "pyrt::py_type_alias(%s, function() %s%s)", deparse_r_str(name), emit_expr(node$value, ctx),
        if (is.null(params)) "" else paste0(", ", params)
      )
    })
    emit_name_store(name, code, ctx)
  }

  emit_function_def <- function(node, ctx) {
    # A method that is defined under an `if` or a `try` of the class body.
    if (!is.null(ctx$class_dict)) return(emit_class_stmt(node, ctx))
    fn_code <- emit_generic_function(node, ctx, is_method = FALSE)
    for (dec in rev(node$decorator_list)) {
      fn_code <- sprintf("%s(%s)", emit_callee(dec, ctx), fn_code)
    }
    emit_name_store(node$name, fn_code, ctx)
  }

  emit_class_def <- function(node, ctx) {
    cls_expr <- with_type_params(node, ctx, function(ctx, params) emit_class_value(node, ctx, params))
    for (dec in rev(node$decorator_list)) {
      cls_expr <- sprintf("%s(%s)", emit_callee(dec, ctx), cls_expr)
    }
    emit_name_store(node$name, cls_expr, ctx)
  }

  emit_class_value <- function(node, ctx, type_params) {
    cls_ctx <- make_ctx(analyze_python(node)$scope, parent_ctx = ctx, current_class = node$name)
    dict_var <- gensym("cdict")
    cls_ctx$class_dict <- dict_var
    cls_ctx$class_ref <- gensym("cls")
    cls_ctx$qualname <- paste0(ctx$qualname, node$name, ".")

    bases_code <- vapply(node$bases, emit_expr, character(1), ctx = ctx)
    if (!is.null(type_params)) bases_code <- c(bases_code, 'pyrt::py_stdlib("typing")$Generic')
    keywords <- node$keywords
    kwds_code <- vapply(keywords, function(kw) {
      if (is.null(kw$arg)) stop("Unsupported: `**` in the argument list of a class.")
      sprintf("%s = %s", r_ident(kw$arg), emit_expr(kw$value, ctx))
    }, character(1))

    # Dataclasses use annotated names, with or without a value, as fields.
    annotated <- Filter(function(st) is_py_ast(st, "AnnAssign") && is_py_ast(st$target, "Name"), node$body)
    is_field <- vapply(annotated, function(st) {
      ann <- st$annotation
      if (is_py_ast(ann, "Subscript")) ann <- ann$value
      !(is_py_ast(ann, "Name") && ann$id == "ClassVar") &&
        !(is_py_ast(ann, "Attribute") && ann$attr == "ClassVar")
    }, logical(1))
    # Fields after the pseudo-field `_: KW_ONLY` are keyword-only.
    is_marker <- vapply(annotated, function(st) {
      ann <- st$annotation
      (is_py_ast(ann, "Name") && ann$id == "KW_ONLY") || (is_py_ast(ann, "Attribute") && ann$attr == "KW_ONLY")
    }, logical(1))
    field_name <- function(st) deparse_r_str(st$target$id)
    fields <- vapply(annotated[is_field & !is_marker], field_name, character(1))
    is_init_var <- vapply(annotated, function(st) {
      ann <- st$annotation
      if (is_py_ast(ann, "Subscript")) ann <- ann$value
      (is_py_ast(ann, "Name") && ann$id == "InitVar") || (is_py_ast(ann, "Attribute") && ann$attr == "InitVar")
    }, logical(1))
    init_vars <- vapply(annotated[is_init_var], field_name, character(1))
    kw_only <- vapply(annotated[is_field & cumsum(is_marker) > 0L & !is_marker], field_name, character(1))

    body_lines <- c(
      sprintf("%s <- list()", dict_var),
      if (!is.null(ctx$qualname)) {
        sprintf('%s[["__qualname__"]] <- %s', dict_var, deparse_r_str(paste0(ctx$qualname, node$name)))
      },
      if (named_functions && !is.null(docstring <- docstring_of(node$body))) {
        sprintf('%s[["__doc__"]] <- %s', dict_var, deparse_ascii_str(docstring))
      },
      if (!is.null(type_params)) sprintf('%s[["__type_params__"]] <- %s', dict_var, type_params),
      if (length(fields) > 0L) {
        sprintf('%s[[".py_fields"]] <- c(%s)', dict_var, paste(fields, collapse = ", "))
      },
      if (length(kw_only) > 0L) {
        sprintf('%s[[".py_kw_only"]] <- c(%s)', dict_var, paste(kw_only, collapse = ", "))
      },
      if (length(init_vars) > 0L) {
        sprintf('%s[[".py_init_vars"]] <- c(%s)', dict_var, paste(init_vars, collapse = ", "))
      },
      if (annotated_functions && length(annotated) > 0L) {
        sprintf('%s[[".py_annotate"]] <- %s', dict_var, emit_annotate(
          vapply(annotated, function(st) st$target$id, character(1)), lapply(annotated, function(st) st$annotation), cls_ctx
        ))
      },
      vapply(node$body, emit_class_stmt, character(1), ctx = cls_ctx),
      sprintf("%s <- pyrt::py_class(%s, bases = list(%s), dict = %s%s)",
              cls_ctx$class_ref, deparse_r_str(node$name), paste(bases_code, collapse = ", "), dict_var,
              if (length(kwds_code) == 0L) "" else sprintf(", kwds = list(%s)", paste(kwds_code, collapse = ", "))),
      cls_ctx$class_ref
    )
    paste(
      "(function() {",
      indent_lines(paste(body_lines[nzchar(body_lines)], collapse = "\n"), 2L),
      "})()",
      sep = "\n"
    )
  }

  emit_class_stmt <- function(stmt, ctx) {
    is_docstring <- stmt$kind == "Expr" && is_py_ast(stmt$value, "Constant")
    if (stmt$kind == "Pass" || is_docstring) return("")
    if (!(stmt$kind %in% c("FunctionDef", "AsyncFunctionDef"))) return(emit_stmt(stmt, ctx))

    fn_val <- emit_generic_function(stmt, ctx, is_method = TRUE)
    for (dec in rev(stmt$decorator_list)) {
      is_known <- is_py_ast(dec, "Name") && dec$id %in% c("property", "staticmethod", "classmethod") &&
        !(dec$id %in% ctx$known_vars)
      is_accessor <- is_py_ast(dec, "Attribute") && is_py_ast(dec$value, "Name") &&
        dec$attr %in% c("getter", "setter", "deleter")
      fn_val <- if (is_known) {
        sprintf("pyrt::py_%s(%s)", dec$id, fn_val)
      } else if (is_accessor) {
        sprintf("%s$%s(%s)", emit_expr(dec$value, ctx), dec$attr, fn_val)
      } else {
        sprintf("%s(%s)", emit_callee(dec, ctx), fn_val)
      }
    }
    sprintf("%s[[%s]] <- %s", ctx$class_dict, deparse_r_str(mangle(stmt$name, ctx)), fn_val)
  }

  # ---- Exceptions (`raise`, `try / except / else / finally`, `with`) --------

  emit_raise <- function(node, ctx) {
    if (is.null(node$exc)) {
      if (!is.null(ctx$exc_var)) return(sprintf("pyrt::py_reraise(%s)", ctx$exc_var))
      return("pyrt::py_raise()")
    }
    exc <- node$exc
    # `from None` is not the same as no `from`: it hides the exception before.
    cause_code <- if (is.null(node$cause)) "" else paste(", cause =", emit_expr(node$cause, ctx))
    is_builtin <- function(n) {
      is_py_ast(n, "Name") && !(n$id %in% ctx$known_vars) && n$id %in% pyrt::py_builtin_names()
    }
    if (is_builtin(exc)) {
      return(sprintf("pyrt::py_raise(%s%s)", deparse_r_str(exc$id), cause_code))
    }
    if (is_py_ast(exc, "Call") && is_builtin(exc$func) && length(exc$keywords) == 0L &&
        length(exc$args) == 1L && !is_py_ast(exc$args[[1L]], "Starred")) {
      return(sprintf("pyrt::py_raise(%s, %s%s)",
                     deparse_r_str(exc$func$id), emit_expr(exc$args[[1L]], ctx), cause_code))
    }
    sprintf("pyrt::py_raise(%s%s)", emit_expr(exc, ctx), cause_code)
  }

  # The bodies of `try` and `with` are passed as promises. They run in the
  # frame of the enclosing function, so assignments, `return`, `break` and
  # `next` in them mean what they mean elsewhere in that function.
  in_guarded_import <- FALSE

  emit_try <- function(node, ctx) {
    outer_guard <- in_guarded_import
    in_guarded_import <<- length(node$handlers) > 0L
    code <- emit_stmts(node$body, ctx)
    in_guarded_import <<- outer_guard
    if (length(node$handlers) > 0L) {
      exc_var <- gensym("exc")
      handlers <- if (node$kind == "TryStar") {
        emit_star_handlers(node$handlers, exc_var, ctx)
      } else {
        emit_handlers(node$handlers, exc_var, ctx, function(stmts, h_ctx) {
          paste(sprintf("pyrt::py_handle(%s, {", exc_var), indent_lines(emit_stmts(stmts, h_ctx), 2L), "})", sep = "\n")
        })
      }
      code <- paste(c(
        sprintf("%s <- pyrt::py_catch({", exc_var),
        indent_lines(code, 2L),
        "})",
        sprintf("if (!is.null(%s)) {", exc_var),
        indent_lines(handlers, 2L),
        if (length(node$orelse) > 0L) c("} else {", indent_lines(emit_stmts(node$orelse, ctx), 2L)),
        "}"
      ), collapse = "\n")
    } else if (length(node$orelse) > 0L) {
      code <- paste(code, emit_stmts(node$orelse, ctx), sep = "\n")
    }
    if (length(node$finalbody) == 0L) return(code)
    paste(
      "pyrt::py_finally({",
      indent_lines(code, 2L),
      "}, {",
      indent_lines(emit_stmts(node$finalbody, ctx), 2L),
      "})",
      sep = "\n"
    )
  }

  # `if`/`else` chain that picks the handler for the exception in `exc_var`.
  emit_handlers <- function(handlers, exc_var, ctx, emit_body) {
    chain <- sprintf("pyrt::py_reraise(%s)", exc_var)
    for (h in rev(handlers)) {
      h_ctx <- ctx
      h_ctx$exc_var <- exc_var
      body <- paste(c(
        if (!is.null(h$name)) emit_name_store(h$name, sprintf("pyrt::py_exc_value(%s)", exc_var), ctx),
        emit_body(h$body, h_ctx)
      ), collapse = "\n")
      chain <- if (is.null(h$type)) {
        body
      } else {
        paste(
          sprintf("if (pyrt::py_exc_matches(%s, %s)) {", exc_var, emit_handler_types(h$type, ctx)),
          indent_lines(body, 2L),
          "} else {",
          indent_lines(chain, 2L),
          "}",
          sep = "\n"
        )
      }
    }
    chain
  }

  # `except*`: each clause handles its part of the exception group in `exc_var`.
  emit_star_handlers <- function(handlers, exc_var, ctx) {
    state <- gensym("star")
    clauses <- vapply(handlers, function(h) {
      part <- gensym("part")
      h_ctx <- ctx
      h_ctx$exc_var <- part
      paste(c(
        sprintf("%s <- pyrt::py_star_match(%s, %s)", part, state, emit_handler_types(h$type, ctx)),
        sprintf("if (!is.null(%s)) pyrt::py_star_handle(%s, %s, {", part, state, part),
        if (!is.null(h$name)) {
          indent_lines(emit_name_store(h$name, sprintf("pyrt::py_exc_value(%s)", part), ctx), 2L)
        },
        indent_lines(emit_stmts(h$body, h_ctx), 2L),
        "})"
      ), collapse = "\n")
    }, character(1))
    paste(c(
      sprintf("%s <- pyrt::py_star_begin(%s)", state, exc_var), clauses, sprintf("pyrt::py_star_end(%s)", state)
    ), collapse = "\n")
  }

  # The same for generators, where each clause goes on to the next one.
  emit_cps_star_handlers <- function(handlers, exc_var, k_code, ctx) {
    state <- gensym("star")
    chain <- sprintf("pyrt::py_star_end(%s)\npyrt::py_bounce(%s)", state, k_code)
    for (h in rev(handlers)) {
      part <- gensym("part")
      following <- gensym("next")
      h_ctx <- ctx
      h_ctx$exc_var <- part
      chain <- paste(c(
        sprintf("%s <- function(.py_sent = NULL) {", following),
        indent_lines(chain, 2L),
        "}",
        sprintf("%s <- pyrt::py_star_match(%s, %s)", part, state, emit_handler_types(h$type, ctx)),
        sprintf("if (is.null(%s)) {", part),
        sprintf("  pyrt::py_bounce(%s)", following),
        "} else {",
        if (!is.null(h$name)) {
          indent_lines(emit_name_store(h$name, sprintf("pyrt::py_exc_value(%s)", part), ctx), 2L)
        },
        "  pyrt::py_gen_block(",
        "    function() {",
        indent_lines(emit_cps_stmts(h$body, leave(following), NULL, NULL, h_ctx), 6L),
        "    },",
        "    on_exc = function(.py_exc) {",
        sprintf("      pyrt::py_star_raised(%s, .py_exc)", state),
        sprintf("      pyrt::py_bounce(%s)", following),
        "    }",
        "  )",
        "}"
      ), collapse = "\n")
    }
    paste(sprintf("%s <- pyrt::py_star_begin(%s)", state, exc_var), chain, sep = "\n")
  }

  # An exception class from a module that has no R counterpart cannot be
  # evaluated. Match it by name then.
  emit_handler_types <- function(type_node, ctx) {
    code <- emit_expr(type_node, ctx)
    elts <- if (is_py_ast(type_node, "Tuple")) type_node$elts else list(type_node)
    names <- vapply(elts, function(e) {
      if (is_py_ast(e, "Name")) e$id else if (is_py_ast(e, "Attribute")) e$attr else ""
    }, character(1))
    may_fail <- vapply(elts, is_py_ast, logical(1), kind = "Attribute")
    if (!any(may_fail) || any(names == "")) return(code)
    sprintf("%s, fallback = c(%s)", code, paste(vapply(names, deparse_r_str, character(1)), collapse = ", "))
  }

  emit_with <- function(node, ctx) {
    code <- emit_stmts(node$body, ctx)
    for (item in rev(node$items)) {
      mgr <- gensym("mgr")
      enter <- sprintf("pyrt::py_enter(%s)", mgr)
      code <- paste(
        sprintf("%s <- %s", mgr, emit_expr(item$context_expr, ctx)),
        if (is.null(item$optional_vars)) enter else emit_assign_target(item$optional_vars, enter, ctx),
        sprintf("pyrt::py_with_block(%s, {", mgr),
        indent_lines(code, 2L),
        "})",
        sep = "\n"
      )
    }
    code
  }

  # ---- Structural Pattern Matching (`match / case`) -------------------------

  emit_match <- function(node, ctx, emit_body = NULL) {
    in_cps <- !is.null(emit_body)
    if (!in_cps) emit_body <- function(stmts) emit_stmts(stmts, ctx)
    subj <- gensym("subj")
    chain <- if (in_cps) emit_body(list()) else NULL
    for (mc in rev(node$cases)) {
      cond <- emit_pattern(mc$pattern, subj, ctx)
      if (!is.null(mc$guard)) {
        cond <- paste(c(setdiff(cond, "TRUE"), sprintf("pyrt::py_bool(%s)", emit_expr(mc$guard, ctx))),
                      collapse = " && ")
      }
      chain <- paste(c(
        sprintf("if (%s) {", cond),
        indent_lines(emit_body(mc$body), 2L),
        if (!is.null(chain)) c("} else {", indent_lines(chain, 2L)),
        "}"
      ), collapse = "\n")
    }
    paste(sprintf("%s <- %s", subj, emit_expr(node$subject, ctx)), chain, sep = "\n")
  }

  # R condition that tests `val` against a pattern and binds its names.
  emit_pattern <- function(pat, val, ctx) {
    bind <- function(name, code) sprintf("{ %s; TRUE }", emit_name_store(name, code, ctx))
    all_of <- function(conds) {
      conds <- conds[conds != "TRUE"]
      if (length(conds) == 0L) "TRUE" else paste(conds, collapse = " && ")
    }
    switch(pat$kind,
      MatchValue = sprintf("pyrt::py_eq(%s, %s)", val, emit_expr(pat$value, ctx)),
      MatchSingleton = if (is.null(pat$value)) {
        sprintf("pyrt::is_py_none(%s)", val)
      } else {
        sprintf("pyrt::py_is(%s, %s)", val, if (isTRUE(pat$value)) "TRUE" else "FALSE")
      },
      MatchAs = all_of(c(
        if (!is.null(pat$pattern)) emit_pattern(pat$pattern, val, ctx),
        if (!is.null(pat$name)) bind(pat$name, val)
      )),
      MatchOr = {
        subs <- vapply(pat$patterns, emit_pattern, character(1), val = val, ctx = ctx)
        sprintf("(%s)", paste(sprintf("(%s)", subs), collapse = " || "))
      },
      MatchSequence = {
        pats <- pat$patterns
        n <- length(pats)
        star <- which(vapply(pats, is_py_ast, logical(1), kind = "MatchStar"))
        n_fixed <- n - length(star)
        conds <- sprintf('inherits(%s, c("pyrt_list", "pyrt_tuple", "pyrt_range")) && pyrt::py_len(%s) %s %dL',
                         val, val, if (length(star) > 0L) ">=" else "==", n_fixed)
        for (i in seq_len(n)) {
          after_star <- length(star) > 0L && i > star
          sub <- if (i %in% star) {
            stop_at <- if (i == n) "NULL" else sprintf("-%dL", n - i)
            slice <- sprintf("pyrt::py_getitem(%s, pyrt::py_slice(%dL, %s, NULL))", val, i - 1L, stop_at)
            if (is.null(pats[[i]]$name)) "TRUE" else bind(pats[[i]]$name, sprintf('pyrt::py_builtin("list")(%s)', slice))
          } else {
            index <- if (after_star) i - n - 1L else i - 1L
            emit_pattern(pats[[i]], sprintf("pyrt::py_getitem(%s, %dL)", val, index), ctx)
          }
          conds <- c(conds, sub)
        }
        all_of(conds)
      },
      MatchMapping = {
        keys <- vapply(pat$keys, emit_expr, character(1), ctx = ctx)
        conds <- sprintf('inherits(%s, "pyrt_dict")', val)
        for (i in seq_along(keys)) {
          conds <- c(
            conds,
            sprintf("pyrt::py_in(%s, %s)", keys[[i]], val),
            emit_pattern(pat$patterns[[i]], sprintf("pyrt::py_getitem(%s, %s)", val, keys[[i]]), ctx)
          )
        }
        if (!is.null(pat$rest)) {
          rest_var <- gensym("rest")
          drop <- sprintf("pyrt::py_delitem(%s, %s)", rest_var, keys)
          conds <- c(conds, sprintf("{ %s; TRUE }", paste(c(
            sprintf('%s <- pyrt::py_builtin("dict")(%s)', rest_var, val),
            drop,
            emit_name_store(pat$rest, rest_var, ctx)
          ), collapse = "; ")))
        }
        all_of(conds)
      },
      MatchClass = {
        cls <- emit_expr(pat$cls, ctx)
        self_matching <- c("bool", "bytearray", "bytes", "dict", "float", "frozenset", "int", "list",
                           "set", "str", "tuple")
        conds <- sprintf("pyrt::py_isinstance(%s, %s)", val, cls)
        for (i in seq_along(pat$patterns)) {
          item <- if (is_py_ast(pat$cls, "Name") && pat$cls$id %in% self_matching) {
            val
          } else {
            sprintf('pyrt::py_getattr(%s, pyrt::py_getitem(pyrt::py_getattr(%s, "__match_args__"), %dL))',
                    val, cls, i - 1L)
          }
          conds <- c(conds, emit_pattern(pat$patterns[[i]], item, ctx))
        }
        for (i in seq_along(pat$kwd_attrs)) {
          attr_name <- deparse_r_str(pat$kwd_attrs[[i]])
          conds <- c(
            conds,
            sprintf("pyrt::py_hasattr(%s, %s)", val, attr_name),
            emit_pattern(pat$kwd_patterns[[i]], sprintf("pyrt::py_getattr(%s, %s)", val, attr_name), ctx)
          )
        }
        all_of(conds)
      },
      stop(sprintf("Unsupported `match` pattern: '%s'", pat$kind))
    )
  }

  # ---- Imports (`import`, `from ... import ...`) ----------------------------

  emit_import <- function(node, ctx) {
    lines <- character()
    for (al in node$names) {
      mod_name <- al$name
      bind_name <- if (!is.null(al$asname)) al$asname else strsplit(mod_name, ".", fixed = TRUE)[[1L]][[1L]]
      if (mod_name %in% package_modules) {
        module <- package_module_expr(mod_name, top = is.null(al$asname))
        lines <- c(lines, emit_name_store(bind_name, module, ctx))
        next
      }
      # `import a.b` binds `a`; `import a.b as c` binds `a.b`.
      if (is.null(al$asname) && bind_name %in% pyrt::py_stdlib_names()) mod_name <- bind_name
      rhs <- resolve_module_expr(mod_name)
      lines <- c(lines, emit_name_store(bind_name, rhs, ctx))
    }
    paste(lines, collapse = "\n")
  }

  emit_import_from <- function(node, ctx) {
    mod_name <- if (is.null(node$module)) "" else node$module
    if (identical(mod_name, "__future__")) return("invisible(NULL)")
    if (mod_name %in% c("", package_modules)) return(emit_package_import(mod_name, node$names, ctx))
    mod_expr <- resolve_module_expr(mod_name)
    is_supported <- strsplit(mod_name, ".", fixed = TRUE)[[1L]][[1L]] %in% pyrt::py_stdlib_names()
    # An unsupported name fails when it is used. Inside `try` it fails at once,
    # so that the fallback runs.
    lazy <- if (in_guarded_import) "" else ", lazy = TRUE"
    lines <- character()
    for (al in node$names) {
      if (identical(al$name, "*")) {
        has_star_import <<- TRUE
        if (is_supported) {
          # These modules have other names on other platforms.
          if (sub("[.].*$", "", mod_name) %in% c("_socket", "socket", "_ssl", "ssl", "errno", "os", "stat") ||
              # These have many names, and `pyrt` itself is converted before it has them.
              mod_name %in% c("_ast", "re._constants")) {
            lines <- c(lines, sprintf("pyrt::py_import_star(%s, .py_mod_env)", mod_expr))
            next
          }
          public <- stdlib_public_names(mod_name)
          if (length(public) == 0L) report_unsupported_import(mod_name)
          for (nm in public) {
            rhs <- sprintf("pyrt::py_import_from(%s, %s)", mod_expr, deparse_r_str(nm))
            lines <- c(lines, emit_name_store(nm, rhs, ctx))
          }
        }
        next
      }
      bind_name <- if (!is.null(al$asname)) al$asname else al$name
      missing_name <- is_supported &&
        !tryCatch({
          pyrt::py_import_from(pyrt::py_stdlib(mod_name), al$name)
          TRUE
        }, error = function(e) FALSE)
      if (missing_name) report_unsupported_name(mod_name, al$name)
      # Only names that `pyrt` lacks need the placeholder.
      rhs <- sprintf(
        "pyrt::py_import_from(%s, %s%s)", mod_expr, deparse_r_str(al$name),
        if (missing_name || !is_supported) lazy else ""
      )
      lines <- c(lines, emit_name_store(bind_name, rhs, ctx))
    }
    paste(lines, collapse = "\n")
  }

  emit_package_import <- function(mod_name, names, ctx) {
    lines <- character()
    for (al in names) {
      if (identical(al$name, "*")) {
        lines <- c(lines, sprintf("pyrt::py_import_star(%s, .py_mod_env)", package_module_expr(mod_name)))
        next
      }
      rhs <- if (nzchar(mod_name)) {
        sprintf("pyrt::py_import_from(%s, %s)", package_module_expr(mod_name), deparse_r_str(al$name))
      } else {
        package_module_expr(al$name)
      }
      lines <- c(lines, emit_name_store(if (is.null(al$asname)) al$name else al$asname, rhs, ctx))
    }
    paste(lines, collapse = "\n")
  }

  package_module_expr <- function(mod_name, top = FALSE) {
    sprintf(
      "pyrt::py_import_module(.py_modules, %s%s)", deparse_r_str(mod_name),
      if (top && grepl(".", mod_name, fixed = TRUE)) ", top = TRUE" else ""
    )
  }

  resolve_module_expr <- function(mod_name) {
    if (identical(mod_name, "random")) {
      return("pyrt::py_random")
    }
    top_mod <- strsplit(mod_name, ".", fixed = TRUE)[[1L]][[1L]]
    if (top_mod %in% pyrt::py_stdlib_names()) {
      return(sprintf("pyrt::py_stdlib(%s)", deparse_r_str(mod_name)))
    }
    if (!any(c(mod_name, top_mod) %in% package_modules)) report_unsupported_import(mod_name)
    # Inside `try`, the import has to fail for the fallback to run.
    sprintf("get0(%s, envir = .py_mod_env, inherits = FALSE, ifnotfound = pyrt::py_stdlib(%s%s))",
            deparse_r_str(mod_name), deparse_r_str(mod_name), if (in_guarded_import) ", strict = TRUE" else "")
  }

  # ---- Top-level Module Lowering --------------------------------------------

  root_ctx <- make_ctx(analysis$scope)
  root_ctx$known_vars <- unique(c(root_ctx$known_vars, imported_names))

  header <- c(
    if (!is.null(module_name)) sprintf("# Transpiled from Python module: %s", module_name) else "# Transpiled by pyport",
    "if (!exists(\".py_mod_env\", inherits = FALSE)) .py_mod_env <- environment()"
  )
  for (name in intersect(module_definitions(tree), syntax_names)) {
    message <- sprintf("A module cannot define '%s', because R uses that name for its own syntax. Rename it.", name)
    report_once("PYPORT_RESERVED_NAME", message)
    header <- c(header, sprintf("pyrt::py_raise(\"NotImplementedError\", %s)", deparse_r_str(message)))
  }
  body_r <- emit_stmts(tree$body, root_ctx)
  out_code <- qualify_base_calls(paste(c(header, body_r), collapse = "\n"), shadowed)

  structure(
    out_code,
    analysis = analysis,
    diagnostics = diagnostics,
    class = c("pyport_r_code", "character")
  )
}

#' Transpile and evaluate Python code in an R environment
#'
#' Convenience function that transpiles Python 3 source code via
#' [transpile_python()] and evaluates the generated R code inside an environment
#' `envir`, returning `envir` so defined functions, classes, and variables can
#' be accessed directly with `$` (`mod$func(...)`, `mod$MyClass(...)`).
#'
#' The code runs in your R session with your permissions, so only evaluate
#' Python source you trust.
#'
#' @param source Python source code string or `py_ast_node`.
#' @param envir Optional environment in which to evaluate the transpiled R code.
#'   Defaults to a new environment inheriting from `globalenv()`.
#' @returns The environment `envir` populated with the module's bindings.
#' @export
#' @examples
#' mod <- eval_python("
#' def greet(name='world'):
#'     return f'hello, {name}!'
#' ")
#' mod$greet("R")
eval_python <- function(source, envir = NULL) {
  if (is.null(envir)) {
    envir <- new.env(parent = globalenv())
  }
  r_code <- transpile_python(source)
  envir$.py_mod_env <- envir
  if (!exists("__name__", envir = envir, inherits = FALSE)) envir$`__name__` <- ""
  exprs <- parse(text = as.character(r_code), keep.source = FALSE)
  eval(exprs, envir = envir)
  envir
}
