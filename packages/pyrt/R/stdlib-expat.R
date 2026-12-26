# `pyexpat`: a non-validating XML parser with the interface and the errors of the
# Expat library that CPython uses. `xml.etree`, `xml.dom`, `xml.sax`, `plistlib`
# and `xmlrpc` build on it.
#
# `xml_token` matches one complete token, and `gregexpr()` finds all of them in a
# buffer at once. Text between two matches is a token that is not complete yet, a
# DOCTYPE, or an error, and `xml_token_so_far` finds how far it is valid.

xml_errors <- c(
  NO_MEMORY = "out of memory",
  SYNTAX = "syntax error",
  NO_ELEMENTS = "no element found",
  INVALID_TOKEN = "not well-formed (invalid token)",
  UNCLOSED_TOKEN = "unclosed token",
  PARTIAL_CHAR = "partial character",
  TAG_MISMATCH = "mismatched tag",
  DUPLICATE_ATTRIBUTE = "duplicate attribute",
  JUNK_AFTER_DOC_ELEMENT = "junk after document element",
  PARAM_ENTITY_REF = "illegal parameter entity reference",
  UNDEFINED_ENTITY = "undefined entity",
  RECURSIVE_ENTITY_REF = "recursive entity reference",
  ASYNC_ENTITY = "asynchronous entity",
  BAD_CHAR_REF = "reference to invalid character number",
  BINARY_ENTITY_REF = "reference to binary entity",
  ATTRIBUTE_EXTERNAL_ENTITY_REF = "reference to external entity in attribute",
  MISPLACED_XML_PI = "XML or text declaration not at start of entity",
  UNKNOWN_ENCODING = "unknown encoding",
  INCORRECT_ENCODING = "encoding specified in XML declaration is incorrect",
  UNCLOSED_CDATA_SECTION = "unclosed CDATA section",
  EXTERNAL_ENTITY_HANDLING = "error in processing external entity reference",
  NOT_STANDALONE = "document is not standalone",
  UNEXPECTED_STATE = "unexpected parser state - please send a bug report",
  ENTITY_DECLARED_IN_PE = "entity declared in parameter entity",
  FEATURE_REQUIRES_XML_DTD = "requested feature requires XML_DTD support in Expat",
  CANT_CHANGE_FEATURE_ONCE_PARSING = "cannot change setting once parsing has begun",
  UNBOUND_PREFIX = "unbound prefix",
  UNDECLARING_PREFIX = "must not undeclare prefix",
  INCOMPLETE_PE = "incomplete markup in parameter entity",
  XML_DECL = "XML declaration not well-formed",
  TEXT_DECL = "text declaration not well-formed",
  PUBLICID = "illegal character(s) in public id",
  SUSPENDED = "parser suspended",
  NOT_SUSPENDED = "parser not suspended",
  ABORTED = "parsing aborted",
  FINISHED = "parsing finished",
  SUSPEND_PE = "cannot suspend in external parameter entity",
  RESERVED_PREFIX_XML = "reserved prefix (xml) must not be undeclared or bound to another namespace name",
  RESERVED_PREFIX_XMLNS = "reserved prefix (xmlns) must not be declared or undeclared",
  RESERVED_NAMESPACE_URI = "prefix must not be bound to one of the reserved namespace names",
  INVALID_ARGUMENT = "invalid argument",
  NO_BUFFER = "a successful prior call to function XML_GetBuffer is required",
  AMPLIFICATION_LIMIT_BREACH = "limit on input amplification factor (from DTD and entities) breached",
  NOT_STARTED = "parser not started"
)

xml_name <- "[A-Za-z_:\\x80-\\xff][-A-Za-z0-9_:.\\x80-\\xff]*+"

xml_grammar <- local({
  name <- xml_name
  ref <- sprintf("&(?:#[0-9]++|#x[0-9A-Fa-f]++|%s);", name)
  value <- sprintf("(?:\"(?:[^\"<&]++|%s)*+\"|'(?:[^'<&]++|%s)*+')", ref, ref)
  attribute <- sprintf("\\s++%s\\s*+=\\s*+%s", name, value)
  part_ref <- sprintf("&(?:#(?:x[0-9A-Fa-f]*+|[0-9]*+)|%s)?+", name)
  part_value <- sprintf(
    "(?:\"(?:[^\"<&]++|%s)*+(?:%s)?+|'(?:[^'<&]++|%s)*+(?:%s)?+)", ref, part_ref, ref, part_ref
  )
  quoted <- "(?:\"[^\"]*+\"|'[^']*+')"
  comment <- "<!--[^-]*+(?:-[^-]++)*+-->"
  instruction <- sprintf("<\\?%s(?:\\s(?s:.*?))?\\?>", name)
  declaration <- sprintf("<!(?:ENTITY|ELEMENT|ATTLIST|NOTATION)\\s(?:[^\"'>]++|%s)*+>", quoted)
  subset <- sprintf("(?:\\s++|%s|%s|%s|%%%s;)", comment, instruction, declaration, name)
  external <- sprintf("(?:SYSTEM\\s++%s|PUBLIC\\s++%s(?:\\s++%s)?+)", quoted, quoted, quoted)
  list(
    token = paste0(
      "(?:[^<&\\]]++|\\](?!\\]>))++|", ref, "|<", name, "(?:", attribute, ")*+\\s*+/?+>|</", name, "\\s*+>|",
      comment, "|<!\\[CDATA\\[(?s:.*?)\\]\\]>|", instruction
    ),
    so_far = paste0(
      "^(?:\\]\\]?+$|\\]\\]|", part_ref, "|</(?:", name, "\\s*+)?+|<!(?:-(?:-[^-]*+(?:-[^-]++)*+(?:--?+)?+)?+|\\[C?+D?+A?+T?+A?+\\[?+)?+|",
      "<\\?(?:", name, "(?:\\s(?s:.*))?+\\??+)?+|<(?:", name, "(?:", attribute, ")*+(?:\\s++(?:", name, "\\s*+(?:=\\s*+(?:",
      part_value, ")?+)?+)?+)?+/?+)?+)"
    ),
    attribute = sprintf("(%s)\\s*+=\\s*+(\"[^\"]*+\"|'[^']*+')", name),
    ref = ref,
    doctype = sprintf(
      "^<!DOCTYPE\\s++(%s)(?:\\s++(%s))?+\\s*+(?:\\[((?:%s)*+)\\]\\s*+)?+>", name, external, subset
    ),
    doctype_so_far = sprintf(
      paste0(
        "^<!(?:D(?:O(?:C(?:T(?:Y(?:P(?:E(?:\\s++(?:%s(?:\\s++(?:(?:SYSTEM|PUBLIC\\s*+(?:%s)?+)\\s*+",
        "(?:%s|\"[^\"]*+|'[^']*+)?+|[A-Z]*+)?+)?+\\s*+(?:\\[(?:%s)*+(?:\\]\\s*+|%%[^;\\s]*+|<!--(?s:.*)|",
        "<\\?(?s:.*)|<!(?:(?:ENTITY|ELEMENT|ATTLIST|NOTATION)\\s(?:[^\"'>]++|%s)*+(?:\"[^\"]*+|'[^']*+)?+|[A-Z]*+)|<)?+)?+)?+)?+)?+)?+)?+)?+)?+)?+)?+"
      ),
      name, quoted, quoted, subset, quoted
    ),
    subset = subset,
    word = sprintf("%s|#[A-Z]++|%s|[(),|?*+%%]", name, quoted)
  )
})

# The matches of `pattern` in `text`, whose bytes are UTF-8.
xml_matches <- function(pattern, text) {
  found <- gregexpr(pattern, text, perl = TRUE, useBytes = TRUE)[[1L]]
  if (found[[1L]] == -1L) return(list(start = integer(), size = integer(), text = character()))
  size <- attr(found, "match.length")
  start <- as.integer(found)
  list(start = start, size = size, text = xml_pieces(text, start, start + size - 1L))
}

# Bytes `from` to `to` of `text`, as UTF-8 strings.
xml_pieces <- function(text, from, to) {
  Encoding(text) <- "bytes"
  pieces <- substring(text, from, to)
  Encoding(pieces) <- "UTF-8"
  pieces
}

xml_prefix_size <- function(pattern, text) {
  attr(regexpr(pattern, text, perl = TRUE, useBytes = TRUE), "match.length")[[1L]]
}

xml_unquote <- function(x) substr(x, 2L, nchar(x) - 1L)

# The position of the first byte that no XML document can have, or `NULL`.
xml_first_bad_byte <- function(bytes) {
  code <- as.integer(bytes)
  bad <- which(code < 32L & code != 9L & code != 10L & code != 13L)
  if (any(code > 127L)) {
    invalid <- utf8_first_error(bytes, 1L)
    if (!is.null(invalid)) bad <- c(bad, invalid$start)
    lead <- which(code == 0xefL)
    lead <- lead[lead + 2L <= length(code)]
    bad <- c(bad, lead[code[lead + 1L] == 0xbfL & code[lead + 2L] >= 0xbeL])
  }
  if (length(bad) > 0L) min(bad)
}

# The bytes that Python's `str` or bytes-like `data` holds.
xml_input <- function(data) {
  data <- data_of(data)
  if (is.character(data)) charToRaw(enc2utf8(data)) else need_bytes_like(data)
}

xml_state <- function(encoding, separator, class) {
  st <- new.env(parent = emptyenv())
  st$encoding <- encoding
  st$separator <- separator
  st$error_class <- class
  st$undecoded <- raw()
  st$text <- ""
  st$bad_byte <- FALSE
  # The position of the start of `text`, and of the current token in it.
  st$line <- 1L
  st$column <- 0L
  st$byte <- 0
  st$at <- 1L
  st$phase <- "start"
  st$open <- character()
  st$bindings <- list()
  st$namespaces <- c(`xml:` = "http://www.w3.org/XML/1998/namespace")
  st$entities <- new.env(parent = emptyenv())
  st$parameter_entities <- new.env(parent = emptyenv())
  st$expanding <- character()
  st$defaults <- new.env(parent = emptyenv())
  st$incomplete_dtd <- FALSE
  st$standalone <- FALSE
  st$input_size <- 0
  st$expanded_size <- 0
  st$held <- NULL
  st$finished <- FALSE
  st$error_code <- 0L
  st$base <- NULL
  st$defer <- TRUE
  st
}

# The line, column and byte of position `at` of the text.
xml_position <- function(st, at = st$at) {
  if (at <= 1L) return(list(line = st$line, column = st$column, byte = st$byte))
  before <- xml_pieces(st$text, 1L, at - 1L)
  breaks <- xml_matches("\n", before)$start
  rest <- if (length(breaks) > 0L) xml_pieces(before, max(breaks) + 1L, at - 1L) else before
  list(
    line = st$line + length(breaks), column = (if (length(breaks) > 0L) 0L else st$column) + nchar(rest),
    byte = st$byte + at - 1
  )
}

xml_fail <- function(st, error, at = st$at) {
  # The position of what an entity holds is that of the reference to it.
  if (length(st$expanding) > 0L) at <- st$at
  code <- if (is.character(error)) match(error, names(xml_errors)) else error
  where <- xml_position(st, at)
  st$at <- at
  st$error_code <- code
  st$finished <- TRUE
  exc <- st$error_class(sprintf("%s: line %d, column %d", xml_errors[[code]], where$line, where$column))
  py_setattr(exc, "code", code)
  py_setattr(exc, "offset", where$column)
  py_setattr(exc, "lineno", where$line)
  py_raise(exc)
}

xml_handler <- function(st, name) get0(name, envir = st$fields, inherits = FALSE)

xml_flag <- function(st, name) isTRUE(py_bool(xml_handler(st, name)))

xml_run <- function(fn, ...) if (is.function(fn)) fn(...) else py_call(fn, list(...))

xml_flush <- function(st) {
  held <- st$held
  if (is.null(held)) return(invisible())
  st$held <- NULL
  xml_run(held$fn, paste(held$text, collapse = ""))
}

# Calls the handler `name`, and returns whether there is one.
xml_emit <- function(st, name, ...) {
  fn <- xml_handler(st, name)
  if (is.null(fn)) return(FALSE)
  if (!is.null(st$held)) xml_flush(st)
  xml_run(fn, ...)
  TRUE
}

# Passes `raw`, the source text of something without a handler, to the default one.
xml_emit_default <- function(st, raw) {
  if (nzchar(raw) && !xml_emit(st, "DefaultHandlerExpand", raw)) xml_emit(st, "DefaultHandler", raw)
}

xml_emit_text <- function(st, text, raw = text) {
  fn <- xml_handler(st, "CharacterDataHandler")
  if (is.null(fn)) return(xml_emit_default(st, raw))
  if (xml_flag(st, "buffer_text")) {
    if (is.null(st$held)) {
      st$held <- new.env(parent = emptyenv())
      st$held$fn <- fn
      st$held$text <- character()
    }
    st$held$text[[length(st$held$text) + 1L]] <- text
    return(invisible())
  }
  if (!grepl("\n", text, fixed = TRUE)) return(xml_run(fn, text))
  # Expat passes each line, and each line break, on its own.
  for (piece in regmatches(text, gregexpr("\n|[^\n]+", text, perl = TRUE))[[1L]]) xml_run(fn, piece)
}

# ---- Input ------------------------------------------------------------------

# Adds `bytes` to the text to parse. Returns `FALSE` when the encoding is not known yet.
xml_add_input <- function(st, bytes, final) {
  st$input_size <- st$input_size + length(bytes)
  bytes <- c(st$undecoded, bytes)
  if (is.null(st$codec)) {
    st$codec <- xml_find_codec(st, bytes, final)
    if (is.null(st$codec)) {
      st$undecoded <- bytes
      return(FALSE)
    }
    bom <- c("utf-8" = 3L, "utf-16-le" = 2L, "utf-16-be" = 2L)[st$codec]
    mark <- switch(st$codec, "utf-8" = codec_boms[["utf-8"]], "utf-16-le" = codec_boms$le, "utf-16-be" = codec_boms$be)
    if (!is.null(mark) && starts_with_bytes(bytes, mark)) bytes <- bytes[-seq_len(bom)]
  }
  whole <- length(bytes)
  if (st$codec == "utf-8") {
    if (!final) whole <- whole_bytes(bytes, "utf-8", "strict")
  } else if (startsWith(st$codec, "utf-16")) {
    whole <- whole - whole %% 2L
    high <- if (whole > 0L) as.integer(bytes[[if (st$codec == "utf-16-le") whole else whole - 1L]]) else 0L
    if (high >= 0xd8L && high <= 0xdbL) whole <- whole - 2L
  }
  st$undecoded <- bytes[seq_along(bytes) > whole]
  bytes <- bytes[seq_len(whole)]
  if (st$codec != "utf-8") bytes <- charToRaw(enc2utf8(bytes_decode(bytes, st$codec)))
  if (st$bad_byte) return(TRUE)
  bytes <- c(st$line_end, bytes)
  st$line_end <- raw()
  bad <- xml_first_bad_byte(bytes)
  if (!is.null(bad)) {
    st$bad_byte <- TRUE
    bytes <- bytes[seq_len(bad - 1L)]
  } else if (!final && length(bytes) > 0L && bytes[[length(bytes)]] == as.raw(13L)) {
    st$line_end <- as.raw(13L)
    bytes <- bytes[-length(bytes)]
  }
  if (any(bytes == as.raw(13L))) {
    after <- c(bytes[-1L], as.raw(0L))
    bytes <- bytes[!(bytes == as.raw(13L) & after == as.raw(10L))]
    bytes[bytes == as.raw(13L)] <- as.raw(10L)
  }
  text <- paste0(xml_as_bytes(st$text), xml_as_bytes(rawToChar(bytes)))
  Encoding(text) <- "UTF-8"
  st$text <- text
  TRUE
}

xml_as_bytes <- function(text) {
  Encoding(text) <- "bytes"
  text
}

# The codec of a document that starts with `bytes`, or `NULL` when it takes more to know.
xml_find_codec <- function(st, bytes, final) {
  if (!is.null(st$encoding)) return(xml_check_codec(st$encoding, bytes))
  if (length(bytes) < 4L && !final) return(NULL)
  start <- as.integer(utils::head(bytes, 2L))
  if (starts_with_bytes(bytes, codec_boms$le) || (length(start) == 2L && start[[1L]] > 0L && start[[2L]] == 0L)) {
    return("utf-16-le")
  }
  if (starts_with_bytes(bytes, codec_boms$be) || (length(start) == 2L && start[[1L]] == 0L)) return("utf-16-be")
  if (!starts_with_bytes(bytes, charToRaw("<?xml"))) return("utf-8")
  end <- match(as.raw(62L), bytes)
  if (is.na(end)) return(if (final) "utf-8")
  head <- bytes[seq_len(end)]
  if (any(head > as.raw(127L)) || any(head == as.raw(0L))) return("utf-8")
  found <- regmatches(rawToChar(head), regexec("\\sencoding\\s*=\\s*[\"']([^\"']+)[\"']", rawToChar(head)))[[1L]]
  if (length(found) < 2L) return("utf-8")
  if (grepl("^utf-?16", tolower(found[[2L]]))) {
    st$text <- rawToChar(head)
    xml_fail(st, "INCORRECT_ENCODING", regexpr(found[[2L]], st$text, fixed = TRUE)[[1L]])
  }
  xml_check_codec(found[[2L]], bytes)
}

xml_check_codec <- function(encoding, bytes) {
  codec <- known_codec(encoding)
  if (is.null(codec)) {
    if (grepl("^(big5|gb|euc|shift|s_?jis|iso-?2022|cp9[345]|hz$|johab)", tolower(encoding))) {
      py_raise("ValueError", "multi-byte encodings are not supported")
    }
    if (is.null(registered_codec(encoding))) unknown_codec(encoding)
    return(encoding)
  }
  if (codec == "ascii" || codec == "utf-8-sig") return("utf-8")
  if (codec == "utf-16") return(if (starts_with_bytes(bytes, codec_boms$be)) "utf-16-be" else "utf-16-le")
  codec
}

# ---- Tokens -----------------------------------------------------------------

xml_parse <- function(st, data, final) {
  if (st$finished) {
    if (st$error_code != 0L) xml_fail(st, st$error_code)
    xml_fail(st, "FINISHED")
  }
  st$fields <- .subset2(st$parser, "__dict__")
  if (!xml_add_input(st, data, final)) return(1L)
  # A handler that fails leaves the rest of the text unread.
  completed <- FALSE
  on.exit(if (!completed) st$finished <- TRUE)
  repeat {
    before <- st$at
    more <- xml_parse_tokens(st, final)
    if (!more) break
    if (st$at == before) break
  }
  where <- xml_position(st)
  if (final) {
    if (st$phase != "epilog") xml_fail(st, "NO_ELEMENTS")
    st$finished <- TRUE
  }
  st$text <- xml_pieces(st$text, st$at, .Machine$integer.max)
  st$at <- 1L
  st$line <- where$line
  st$column <- where$column
  st$byte <- where$byte
  xml_flush(st)
  completed <- TRUE
  1L
}

# Handles the tokens from `st$at`, up to one that `xml_token` does not match. Returns
# whether there may be more tokens after it.
xml_parse_tokens <- function(st, final) {
  size <- nchar(st$text, "bytes")
  offset <- st$at - 1L
  text <- if (offset > 0L) xml_pieces(st$text, st$at, size) else st$text
  found <- xml_matches(xml_grammar$token, text)
  n <- length(found$start)
  ends <- found$start + found$size
  whole <- if (n == 0L) 0L else sum(cumprod(found$start == c(1L, ends[-n])))
  # Text at the end may go on in the next piece of the document.
  if (whole > 0L && !final && ends[[whole]] > nchar(text, "bytes") && grepl("\\]$", found$text[[whole]])) {
    kept <- sub("\\]+$", "", found$text[[whole]])
    if (!nzchar(kept)) {
      whole <- whole - 1L
    } else {
      found$text[[whole]] <- kept
      ends[[whole]] <- found$start[[whole]] + nchar(kept, "bytes")
    }
  }
  for (i in seq_len(whole)) {
    st$at <- offset + found$start[[i]]
    xml_token(st, found$text[[i]])
  }
  if (whole > 0L) st$at <- offset + ends[[whole]]
  if (st$at > size) {
    if (st$bad_byte) xml_fail(st, "INVALID_TOKEN")
    return(FALSE)
  }
  xml_other_token(st, xml_pieces(st$text, st$at, size), final)
}

xml_other_token <- function(st, rest, final) {
  in_prolog <- st$phase %in% c("start", "prolog")
  if (in_prolog && startsWith(rest, "<!D")) {
    parts <- regmatches(rest, regexec(xml_grammar$doctype, rest, perl = TRUE))[[1L]]
    if (length(parts) > 0L) {
      if (st$phase == "prolog" && isTRUE(st$has_doctype)) xml_fail(st, "SYNTAX")
      xml_doctype(st, parts)
      st$at <- st$at + nchar(parts[[1L]], "bytes")
      return(TRUE)
    }
    valid <- xml_prefix_size(xml_grammar$doctype_so_far, rest)
    if (valid < nchar(rest, "bytes")) {
      known <- valid > nchar("<!DOCTYPE ") || grepl("^<!DOCTYPE\\s+[-.0-9]", rest)
      xml_fail(st, if (known && !grepl("\\[", substr(rest, 1L, valid))) "SYNTAX" else "INVALID_TOKEN", st$at + valid)
    }
    if (final) xml_fail(st, "NO_ELEMENTS", st$at + valid)
    return(FALSE)
  }
  if (startsWith(rest, "<![CDATA[") && st$phase == "content") {
    if (st$bad_byte) xml_fail(st, "INVALID_TOKEN", st$at + nchar(rest, "bytes"))
    if (!final) return(FALSE)
    if (!xml_emit(st, "StartCdataSectionHandler")) xml_emit_default(st, "<![CDATA[")
    xml_emit_text(st, substring(rest, 10L))
    xml_flush(st)
    xml_fail(st, "UNCLOSED_CDATA_SECTION", st$at + nchar(rest, "bytes"))
  }
  valid <- max(0L, xml_prefix_size(xml_grammar$so_far, rest))
  if (valid < nchar(rest, "bytes") || st$bad_byte) {
    xml_fail(st, "INVALID_TOKEN", st$at + valid)
  }
  if (in_prolog && !startsWith(rest, "<")) xml_fail(st, "INVALID_TOKEN")
  if (final) xml_fail(st, "UNCLOSED_TOKEN")
  FALSE
}

xml_token <- function(st, token) {
  first <- substr(token, 1L, 1L)
  if (first == "<") {
    switch(substr(token, 2L, 2L),
      `/` = xml_end_tag(st, token),
      `!` = if (startsWith(token, "<!--")) xml_comment(st, token) else xml_cdata(st, token),
      `?` = xml_instruction(st, token),
      xml_start_tag(st, token)
    )
  } else if (st$phase != "content") {
    xml_outside_text(st, token)
  } else if (first == "&") {
    xml_reference(st, token)
  } else {
    xml_emit_text(st, token)
  }
  if (st$phase == "start") st$phase <- "prolog"
}

xml_outside_text <- function(st, token) {
  blank <- attr(regexpr("^\\s*", token), "match.length")
  if (blank < nchar(token)) {
    at <- st$at + blank
    if (startsWith(token, "&")) xml_fail(st, "INVALID_TOKEN", at)
    xml_fail(st, if (st$phase == "epilog") "JUNK_AFTER_DOC_ELEMENT" else "SYNTAX", at)
  }
  xml_emit_default(st, token)
}

xml_comment <- function(st, token) {
  text <- substr(token, 5L, nchar(token) - 3L)
  if (!xml_emit(st, "CommentHandler", text)) xml_emit_default(st, token)
}

xml_cdata <- function(st, token) {
  if (st$phase != "content") {
    xml_fail(st, if (st$phase == "epilog") "JUNK_AFTER_DOC_ELEMENT" else "SYNTAX")
  }
  if (!xml_emit(st, "StartCdataSectionHandler")) xml_emit_default(st, "<![CDATA[")
  text <- substr(token, 10L, nchar(token) - 3L)
  if (nzchar(text)) xml_emit_text(st, text)
  if (!xml_emit(st, "EndCdataSectionHandler")) xml_emit_default(st, "]]>")
}

xml_instruction <- function(st, token) {
  body <- substr(token, 3L, nchar(token) - 2L)
  target <- sub("\\s(?s:.*)$", "", body, perl = TRUE)
  if (target == "xml") {
    if (st$phase != "start") xml_fail(st, "MISPLACED_XML_PI")
    return(xml_declaration(st, token, body))
  }
  if (tolower(target) == "xml") xml_fail(st, "INVALID_TOKEN", st$at + 5L)
  data <- sub("^\\s+", "", substring(body, nchar(target) + 1L))
  if (!xml_emit(st, "ProcessingInstructionHandler", target, data)) xml_emit_default(st, token)
}

xml_declaration <- function(st, token, body) {
  quoted <- "(\"[^\"]*\"|'[^']*')"
  pattern <- sprintf(
    "^xml\\s+version\\s*=\\s*%s(?:\\s+encoding\\s*=\\s*%s)?(?:\\s+standalone\\s*=\\s*(\"yes\"|'yes'|\"no\"|'no'))?\\s*$",
    quoted, quoted
  )
  parts <- regmatches(body, regexec(pattern, body, perl = TRUE))[[1L]]
  if (length(parts) == 0L) {
    valid <- xml_prefix_size(
      sprintf("^xml\\s+(?:version\\s*=\\s*%s\\s*(?:encoding\\s*=\\s*%s\\s*)?)?", quoted, quoted), body
    )
    xml_fail(st, "XML_DECL", st$at + 2L + max(valid, 0L))
  }
  parts <- xml_unquote(parts)
  st$standalone <- parts[[4L]] == "yes"
  emitted <- xml_emit(
    st, "XmlDeclHandler", parts[[2L]], if (nzchar(parts[[3L]])) parts[[3L]],
    if (nzchar(parts[[4L]])) as.integer(st$standalone) else -1L
  )
  if (!emitted) xml_emit_default(st, token)
}

# ---- Elements ---------------------------------------------------------------

xml_start_tag <- function(st, token) {
  if (st$phase == "epilog") xml_fail(st, "JUNK_AFTER_DOC_ELEMENT")
  closed <- endsWith(token, "/>")
  name <- sub("[\\s/>](?s:.*)$", "", substring(token, 2L), perl = TRUE)
  attributes <- if (grepl("=", token, fixed = TRUE)) xml_attributes(st, token) else list(names = character(), values = list())
  extra <- get0(name, envir = st$defaults, inherits = FALSE)
  if (!is.null(extra)) attributes <- xml_default_attributes(st, attributes, extra)
  bound <- NULL
  shown <- name
  if (!is.null(st$separator)) {
    bound <- st$namespaces
    attributes <- xml_bind_namespaces(st, attributes)
    shown <- xml_expand_name(st, name, TRUE)
    long <- vapply(attributes$names, function(nm) xml_expand_name(st, nm, FALSE), character(1), USE.NAMES = FALSE)
    if (anyDuplicated(long) > 0L) {
      for (prefix in rev(attributes$prefixes)) xml_end_binding(st, prefix)
      xml_flush(st)
      xml_fail(st, "DUPLICATE_ATTRIBUTE")
    }
    attributes$names <- long
  }
  st$phase <- "content"
  handler <- xml_handler(st, "StartElementHandler")
  if (is.null(handler)) {
    xml_emit_default(st, token)
  } else {
    given <- if (xml_flag(st, "specified_attributes")) seq_along(attributes$names) <= attributes$specified
    xml_emit(st, "StartElementHandler", shown, xml_attribute_object(st, attributes, given))
  }
  depth <- length(st$open) + 1L
  st$open[[depth]] <- name
  st$bindings[[depth]] <- list(shown = shown, before = bound, prefixes = attributes$prefixes)
  if (closed) xml_close_element(st)
}

xml_attribute_object <- function(st, attributes, given) {
  names <- attributes$names
  values <- attributes$values
  if (!is.null(given)) {
    names <- names[given]
    values <- values[given]
  }
  if (xml_flag(st, "ordered_attributes")) {
    flat <- vector("list", 2L * length(names))
    flat[c(TRUE, FALSE)] <- as.list(names)
    flat[c(FALSE, TRUE)] <- values
    return(py_list(flat))
  }
  out <- py_dict()
  for (i in seq_along(names)) out$set(names[[i]], values[[i]])
  out
}

xml_attributes <- function(st, token) {
  found <- xml_matches(xml_grammar$attribute, token)
  names <- sub("\\s*=(?s:.*)$", "", found$text, perl = TRUE)
  values <- sub("^[^=]*=\\s*(?s:(.*))$", "\\1", found$text, perl = TRUE)
  Encoding(names) <- "UTF-8"
  Encoding(values) <- "UTF-8"
  values <- as.list(xml_unquote(values))
  again <- anyDuplicated(names)
  if (again > 0L) xml_fail(st, "DUPLICATE_ATTRIBUTE", st$at + found$start[[again]] - 1L)
  for (i in which(grepl("[&\n\t]", values))) {
    starts <- st$at + found$start[[i]] + found$size[[i]] - 2L - nchar(values[[i]], "bytes")
    values[[i]] <- xml_attribute_value(st, values[[i]], starts)
  }
  list(names = names, values = values, specified = length(names))
}

# The value of an attribute, with its references replaced. `at` is where it starts.
xml_attribute_value <- function(st, text, at) {
  if (grepl("<", text, fixed = TRUE)) xml_fail(st, "INVALID_TOKEN")
  text <- gsub("[\n\t\r]", " ", text)
  if (!grepl("&", text, fixed = TRUE)) return(text)
  refs <- xml_matches(xml_grammar$ref, text)
  if (length(refs$start) != lengths(regmatches(text, gregexpr("&", text, fixed = TRUE)))) xml_fail(st, "INVALID_TOKEN")
  new <- vapply(seq_along(refs$text), function(i) {
    name <- xml_ref_name(refs$text[[i]])
    known <- xml_known_reference(st, name, at + refs$start[[i]] - 1L)
    if (!is.null(known)) return(known)
    entity <- get0(name, envir = st$entities, inherits = FALSE)
    if (is.null(entity)) {
      if (st$incomplete_dtd && !st$standalone) return("")
      xml_fail(st, "UNDEFINED_ENTITY")
    }
    if (is.null(entity$value)) {
      xml_fail(st, if (is.null(entity$notation)) "ATTRIBUTE_EXTERNAL_ENTITY_REF" else "BINARY_ENTITY_REF", at + refs$start[[i]] - 1L)
    }
    xml_enter_entity(st, name, entity$value)
    value <- xml_attribute_value(st, entity$value, at)
    st$expanding <- st$expanding[-length(st$expanding)]
    value
  }, character(1))
  pieces <- xml_pieces(text, c(1L, refs$start + refs$size), c(refs$start - 1L, nchar(text, "bytes")))
  paste(c(rbind(pieces, c(new, ""))), collapse = "")
}

xml_ref_name <- function(ref) substr(ref, 2L, nchar(ref) - 1L)

# The text of a character reference or of one of the five entities of XML itself.
xml_known_reference <- function(st, name, at = st$at) {
  if (startsWith(name, "#")) {
    code <- if (startsWith(name, "#x")) {
      sum(strtoi(strsplit(substring(name, 3L), "")[[1L]], 16L) * 16^(rev(seq_len(nchar(name) - 2L)) - 1L))
    } else {
      as.numeric(substring(name, 2L))
    }
    valid <- code %in% c(9, 10, 13) || (code >= 32 && code < 0xd800) || (code > 0xdfff && code < 0xfffe) ||
      (code > 0xffff && code <= 0x10ffff)
    if (!valid) xml_fail(st, "BAD_CHAR_REF", at)
    return(intToUtf8(code))
  }
  switch(name, lt = "<", gt = ">", amp = "&", quot = "\"", apos = "'")
}

xml_default_attributes <- function(st, attributes, extra) {
  for (i in which(attributes$names %in% extra$tokens)) {
    attributes$values[[i]] <- gsub("^ | $", "", gsub(" +", " ", attributes$values[[i]]))
  }
  missing <- !(names(extra$values) %in% attributes$names)
  attributes$names <- c(attributes$names, names(extra$values)[missing])
  attributes$values <- c(attributes$values, unname(extra$values[missing]))
  if (is.null(attributes$specified)) attributes$specified <- 0L
  attributes
}

xml_bind_namespaces <- function(st, attributes) {
  is_binding <- attributes$names == "xmlns" | startsWith(attributes$names, "xmlns:")
  prefixes <- character()
  for (i in which(is_binding)) {
    name <- attributes$names[[i]]
    prefix <- if (name == "xmlns") "" else substring(name, 7L)
    uri <- attributes$values[[i]]
    is_xml <- uri == "http://www.w3.org/XML/1998/namespace"
    if (prefix == "xmlns") xml_fail(st, "RESERVED_PREFIX_XMLNS")
    if (prefix == "xml" && !is_xml) xml_fail(st, "RESERVED_PREFIX_XML")
    if (nzchar(prefix) && !nzchar(uri)) xml_fail(st, "UNDECLARING_PREFIX")
    if ((is_xml && prefix != "xml") || uri == "http://www.w3.org/2000/xmlns/") xml_fail(st, "RESERVED_NAMESPACE_URI")
    st$namespaces[[paste0(prefix, ":")]] <- uri
    prefixes <- c(prefixes, prefix)
    xml_emit(st, "StartNamespaceDeclHandler", if (nzchar(prefix)) prefix, if (nzchar(uri)) uri)
  }
  specified <- if (is.null(attributes$specified)) 0L else attributes$specified
  list(
    names = attributes$names[!is_binding], values = attributes$values[!is_binding], prefixes = prefixes,
    specified = specified - sum(which(is_binding) <= specified)
  )
}

xml_end_binding <- function(st, prefix) {
  xml_emit(st, "EndNamespaceDeclHandler", if (nzchar(prefix)) prefix)
}

# `name` with the namespace that its prefix stands for.
xml_expand_name <- function(st, name, is_element) {
  colon <- regexpr(":", name, fixed = TRUE)[[1L]]
  if (colon == -1L) {
    uri <- if (is_element) st$namespaces[":"] else NA
    if (is.na(uri) || !nzchar(uri)) return(name)
    return(paste0(uri, st$separator, name))
  }
  local <- substring(name, colon + 1L)
  if (colon == 1L || !nzchar(local) || grepl(":", local, fixed = TRUE)) {
    xml_fail(st, "INVALID_TOKEN", st$at + if (colon == 1L) 1L else nchar(name, "bytes") - nchar(sub("^[^:]*:", "", local), "bytes"))
  }
  prefix <- substr(name, 1L, colon - 1L)
  uri <- st$namespaces[paste0(prefix, ":")]
  if (is.na(uri)) xml_fail(st, "UNBOUND_PREFIX")
  paste0(uri, st$separator, local, if (xml_flag(st, "namespace_prefixes")) paste0(st$separator, prefix))
}

xml_end_tag <- function(st, token) {
  if (st$phase != "content") xml_fail(st, "INVALID_TOKEN", st$at + 1L)
  name <- sub("\\s*>$", "", substring(token, 3L))
  depth <- length(st$open)
  if (depth <= st$floor) xml_fail(st, "ASYNC_ENTITY")
  if (name != st$open[[depth]]) xml_fail(st, "TAG_MISMATCH", st$at + 2L)
  xml_close_element(st, token)
}

xml_close_element <- function(st, token = NULL) {
  depth <- length(st$open)
  top <- st$bindings[[depth]]
  if (!xml_emit(st, "EndElementHandler", top$shown) && !is.null(token)) xml_emit_default(st, token)
  for (prefix in rev(top$prefixes)) xml_end_binding(st, prefix)
  if (!is.null(st$separator)) st$namespaces <- top$before
  st$open <- st$open[-depth]
  st$bindings <- st$bindings[-depth]
  if (depth == 1L) st$phase <- "epilog"
}

# ---- Entities ---------------------------------------------------------------

xml_reference <- function(st, token) {
  name <- xml_ref_name(token)
  known <- xml_known_reference(st, name)
  if (!is.null(known)) return(xml_emit_text(st, known, token))
  entity <- get0(name, envir = st$entities, inherits = FALSE)
  if (is.null(entity)) {
    if (!st$incomplete_dtd || st$standalone) xml_fail(st, "UNDEFINED_ENTITY")
    if (!xml_emit(st, "SkippedEntityHandler", name, 0L)) xml_emit_default(st, token)
    return(invisible())
  }
  if (!is.null(entity$notation)) xml_fail(st, "BINARY_ENTITY_REF")
  if (is.null(entity$value)) {
    fn <- xml_handler(st, "ExternalEntityRefHandler")
    if (is.null(fn)) return(xml_emit_default(st, token))
    xml_flush(st)
    if (!py_bool(xml_run(fn, name, st$base, entity$system, entity$public))) xml_fail(st, "EXTERNAL_ENTITY_HANDLING")
    return(invisible())
  }
  # With a plain default handler Expat does not expand entities.
  if (is.null(xml_handler(st, "DefaultHandlerExpand")) && !is.null(xml_handler(st, "DefaultHandler"))) {
    if (!xml_emit(st, "SkippedEntityHandler", name, 0L)) xml_emit_default(st, token)
    return(invisible())
  }
  xml_enter_entity(st, name, entity$value)
  floor <- st$floor
  depth <- length(st$open)
  st$floor <- depth
  found <- xml_matches(xml_grammar$token, entity$value)
  if (sum(found$size) != nchar(entity$value, "bytes")) xml_fail(st, "INVALID_TOKEN")
  for (part in found$text) xml_token(st, part)
  if (length(st$open) != depth) xml_fail(st, "ASYNC_ENTITY")
  st$floor <- floor
  st$expanding <- st$expanding[-length(st$expanding)]
}

# Notes that the entity `name` is being replaced. Entities that contain each other
# many times could make a small document huge; the limits are Expat's.
xml_enter_entity <- function(st, name, value) {
  if (name %in% st$expanding) xml_fail(st, "RECURSIVE_ENTITY_REF")
  st$expanded_size <- st$expanded_size + nchar(value, "bytes")
  total <- st$input_size + st$expanded_size
  if (total > 8388608 && total / st$input_size > 100) xml_fail(st, "AMPLIFICATION_LIMIT_BREACH")
  st$expanding <- c(st$expanding, name)
}

# ---- Document type ----------------------------------------------------------

xml_doctype <- function(st, parts) {
  st$has_doctype <- TRUE
  st$phase <- "prolog"
  external <- xml_external_id(parts[[3L]])
  has_subset <- grepl("\\]\\s*>$", parts[[1L]])
  if (nzchar(parts[[3L]])) st$incomplete_dtd <- TRUE
  shown <- xml_emit(st, "StartDoctypeDeclHandler", parts[[2L]], external$system, external$public, as.integer(has_subset))
  if (!shown) {
    head <- if (has_subset) substr(parts[[1L]], 1L, regexpr("[", parts[[1L]], fixed = TRUE)[[1L]]) else sub(">$", "", parts[[1L]])
    for (piece in xml_matches(paste0("<!DOCTYPE|\\s++|\\[|", xml_grammar$word), head)$text) xml_emit_default(st, piece)
  }
  xml_subset(st, parts[[4L]])
  if (!xml_emit(st, "EndDoctypeDeclHandler")) {
    if (has_subset) xml_emit_default(st, "]")
    xml_emit_default(st, ">")
  }
}

xml_external_id <- function(text) {
  if (!nzchar(text)) return(list(system = NULL, public = NULL))
  ids <- xml_unquote(regmatches(text, gregexpr("\"[^\"]*\"|'[^']*'", text, perl = TRUE))[[1L]])
  if (startsWith(text, "SYSTEM")) return(list(system = ids[[1L]], public = NULL))
  public <- gsub("^ | $", "", gsub("[ \n]+", " ", ids[[1L]]))
  list(system = if (length(ids) > 1L) ids[[2L]], public = public)
}

xml_subset <- function(st, text) {
  for (part in xml_matches(xml_grammar$subset, text)$text) {
    if (startsWith(part, "<!--")) {
      xml_comment(st, part)
    } else if (startsWith(part, "<?")) {
      xml_instruction(st, part)
    } else if (startsWith(part, "%")) {
      xml_parameter_reference(st, substr(part, 2L, nchar(part) - 1L), part)
    } else if (startsWith(part, "<!")) {
      if (!xml_dtd_declaration(st, part)) xml_emit_default(st, part)
    } else {
      xml_emit_default(st, part)
    }
  }
}

xml_parameter_reference <- function(st, name, token) {
  entity <- get0(name, envir = st$parameter_entities, inherits = FALSE)
  if (is.null(entity$value)) {
    if (is.null(entity) && !st$incomplete_dtd) xml_fail(st, "UNDEFINED_ENTITY")
    st$incomplete_dtd <- TRUE
    st$ignore_declarations <- !st$standalone
    if (!xml_emit(st, "SkippedEntityHandler", name, 1L)) xml_emit_default(st, token)
    return(invisible())
  }
  key <- paste0("%", name)
  xml_enter_entity(st, key, entity$value)
  found <- xml_matches(xml_grammar$subset, entity$value)
  if (sum(found$size) != nchar(entity$value, "bytes")) xml_fail(st, "SYNTAX")
  xml_subset(st, entity$value)
  st$expanding <- st$expanding[-length(st$expanding)]
}

# Handles one declaration, and returns whether a handler took it.
xml_dtd_declaration <- function(st, part) {
  body <- substr(part, 3L, nchar(part) - 1L)
  kind <- sub("\\s(?s:.*)$", "", body, perl = TRUE)
  words <- xml_matches(xml_grammar$word, substring(body, nchar(kind) + 1L))$text
  bad <- function() xml_fail(st, "SYNTAX")
  if (length(words) < 2L) bad()
  switch(kind,
    ENTITY = xml_entity_declaration(st, words, bad),
    ELEMENT = xml_emit(st, "ElementDeclHandler", words[[1L]], xml_content_model(words[-1L], bad)),
    ATTLIST = xml_attribute_list(st, words, bad),
    NOTATION = {
      id <- xml_external_id(paste(words[-1L], collapse = " "))
      xml_emit(st, "NotationDeclHandler", words[[1L]], st$base, id$system, id$public)
    }
  )
}

xml_entity_declaration <- function(st, words, bad) {
  is_parameter <- words[[1L]] == "%"
  if (is_parameter) words <- words[-1L]
  if (length(words) < 2L) bad()
  name <- words[[1L]]
  store <- if (is_parameter) st$parameter_entities else st$entities
  if (isTRUE(st$ignore_declarations) || exists(name, envir = store, inherits = FALSE)) return(FALSE)
  if (grepl("^[\"']", words[[2L]])) {
    value <- xml_entity_value(st, xml_unquote(words[[2L]]))
    assign(name, list(value = value), envir = store)
    return(xml_emit(st, "EntityDeclHandler", name, as.integer(is_parameter), value, st$base, NULL, NULL, NULL))
  }
  at <- match("NDATA", words)
  id <- xml_external_id(paste(if (is.na(at)) words[-1L] else words[2L:(at - 1L)], collapse = " "))
  notation <- if (!is.na(at)) words[[at + 1L]]
  entity <- list(system = id$system, public = id$public, notation = notation)
  assign(name, entity, envir = store)
  if (!is.null(notation) && xml_emit(st, "UnparsedEntityDeclHandler", name, st$base, id$system, id$public, notation)) {
    return(TRUE)
  }
  xml_emit(st, "EntityDeclHandler", name, as.integer(is_parameter), NULL, st$base, id$system, id$public, notation)
}

# The replacement text of an entity: only character references are replaced here.
xml_entity_value <- function(st, text) {
  if (grepl("%", text, fixed = TRUE)) {
    xml_fail(st, "PARAM_ENTITY_REF", st$at + regexpr(text, xml_pieces(st$text, st$at, nchar(st$text, "bytes")), fixed = TRUE, useBytes = TRUE)[[1L]] + regexpr("%", text, fixed = TRUE, useBytes = TRUE)[[1L]] - 2L)
  }
  if (!grepl("&#", text, fixed = TRUE)) return(text)
  found <- gregexpr("&#[^;]*;", text, perl = TRUE)
  regmatches(text, found)[[1L]] <- vapply(
    regmatches(text, found)[[1L]], function(ref) xml_known_reference(st, xml_ref_name(ref)), character(1)
  )
  text
}

xml_attribute_list <- function(st, words, bad) {
  element <- words[[1L]]
  known <- get0(element, envir = st$defaults, inherits = FALSE)
  if (is.null(known)) known <- list(values = list(), tokens = character(), names = character())
  i <- 2L
  taken <- FALSE
  while (i <= length(words)) {
    name <- words[[i]]
    i <- i + 1L
    if (i > length(words)) bad()
    type <- ""
    if (words[[i]] != "(") {
      type <- words[[i]]
      i <- i + 1L
    }
    if (type %in% c("", "NOTATION")) {
      close <- match(")", words[i:length(words)])
      if (is.na(close)) bad()
      type <- paste0(type, paste(words[i:(i + close - 1L)], collapse = ""))
      i <- i + close
    }
    if (i > length(words)) bad()
    rule <- words[[i]]
    i <- i + 1L
    default <- NULL
    if (rule == "#FIXED") {
      if (i > length(words)) bad()
      default <- words[[i]]
      i <- i + 1L
    } else if (grepl("^[\"']", rule)) {
      default <- rule
    }
    if (isTRUE(st$ignore_declarations) || name %in% known$names) next
    if (!is.null(default)) {
      default <- xml_attribute_value(st, xml_unquote(default), st$at)
      known$values[[name]] <- default
    }
    known$names <- c(known$names, name)
    if (type != "CDATA") known$tokens <- c(known$tokens, name)
    assign(element, known, envir = st$defaults)
    emitted <- xml_emit(
      st, "AttlistDeclHandler", element, name, type, default, as.integer(rule %in% c("#FIXED", "#REQUIRED"))
    )
    taken <- taken || emitted
  }
  taken
}

# The model that an ELEMENT declaration gives: `(type, quantifier, name, children)`.
xml_content_model <- function(words, bad) {
  node <- function(type, quant = 0L, name = NULL, children = list()) {
    py_tuple(list(type, quant, name, py_tuple(children)))
  }
  if (identical(words, "EMPTY")) return(node(1L))
  if (identical(words, "ANY")) return(node(2L))
  i <- 1L
  quantifier <- function() {
    quant <- if (i <= length(words)) match(words[[i]], c("?", "*", "+")) else NA
    if (is.na(quant)) return(0L)
    i <<- i + 1L
    quant
  }
  group <- function() {
    i <<- i + 1L
    children <- list()
    type <- 6L
    repeat {
      if (i > length(words)) bad()
      word <- words[[i]]
      if (word == "(") {
        children <- c(children, list(group()))
      } else {
        i <<- i + 1L
        if (word == "#PCDATA") {
          type <- 3L
        } else {
          children <- c(children, list(node(4L, quantifier(), word)))
        }
      }
      if (i > length(words)) bad()
      mark <- words[[i]]
      if (mark == ")") break
      if (mark == "|" && type != 3L) type <- 5L
      i <<- i + 1L
    }
    i <<- i + 1L
    node(type, quantifier(), NULL, children)
  }
  if (words[[1L]] != "(") bad()
  group()
}

# ---- The module -------------------------------------------------------------

build_pyexpat_module <- function() {
  error_class <- py_class("ExpatError", list(make_builtin_exc_class("Exception")))
  assign("module", "xml.parsers.expat", envir = unwrap_cls(error_class))
  state <- function(self) .subset2(self, ".xml")
  handlers <- paste0(c(
    "StartElement", "EndElement", "CharacterData", "Comment", "ProcessingInstruction", "StartCdataSection",
    "EndCdataSection", "XmlDecl", "StartNamespaceDecl", "EndNamespaceDecl", "StartDoctypeDecl", "EndDoctypeDecl",
    "EntityDecl", "SkippedEntity", "ElementDecl", "AttlistDecl", "NotationDecl", "UnparsedEntityDecl",
    "ExternalEntityRef", "NotStandalone"
  ), "Handler")
  position <- function(field) py_property(function(self) xml_position(state(self))[[field]])
  methods <- list(
    Parse = function(self, data, isfinal = FALSE) {
      st <- state(self)
      # `str` is always UTF-8 here, whatever the document says about itself.
      if (is.character(data_of(data)) && is.null(st$codec)) st$encoding <- "utf-8"
      xml_parse(st, xml_input(data), isTRUE(py_bool(isfinal)))
    },
    ParseFile = function(self, file) {
      repeat {
        data <- py_getattr(file, "read")(2048L)
        if (py_len(data) == 0L) return(xml_parse(state(self), raw(), TRUE))
        xml_parse(state(self), xml_input(data), FALSE)
      }
    },
    SetBase = function(self, base) {
      assign("base", base, envir = state(self))
      NULL
    },
    GetBase = function(self) state(self)$base,
    GetInputContext = function(self) NULL,
    SetParamEntityParsing = function(self, flag) as.integer(identical(as.integer(flag), 0L)),
    UseForeignDTD = function(self, flag = TRUE) NULL,
    GetReparseDeferralEnabled = function(self) state(self)$defer,
    SetReparseDeferralEnabled = function(self, enabled) {
      assign("defer", isTRUE(py_bool(enabled)), envir = state(self))
      NULL
    },
    ExternalEntityParserCreate = function(self, context, encoding = NULL) {
      refuse_unsupported("external entities of XML documents")
    },
    ErrorCode = py_property(function(self) state(self)$error_code),
    ErrorLineNumber = position("line"), ErrorColumnNumber = position("column"), ErrorByteIndex = position("byte"),
    CurrentLineNumber = position("line"), CurrentColumnNumber = position("column"), CurrentByteIndex = position("byte"),
    DefaultHandler = NULL, DefaultHandlerExpand = NULL, buffer_text = FALSE, ordered_attributes = FALSE,
    specified_attributes = FALSE, namespace_prefixes = FALSE, buffer_size = 8192L, buffer_used = 0L
  )
  methods[handlers] <- list(NULL)
  parser_class <- py_class("xmlparser", list(), methods)
  assign("module", "pyexpat", envir = unwrap_cls(parser_class))

  create <- function(encoding = NULL, namespace_separator = NULL, intern = NULL) {
    if (!is.null(namespace_separator) && nchar(namespace_separator) > 1L) {
      py_raise("ValueError", "namespace_separator must be at most one character, omitted, or None")
    }
    self <- new_instance(unwrap_cls(parser_class))
    st <- xml_state(encoding, namespace_separator, error_class)
    st$parser <- self
    st$floor <- 0L
    st$line_end <- raw()
    assign(".xml", st, envir = self)
    py_setattr(self, "intern", if (is.null(intern)) py_dict() else intern)
    self
  }

  codes <- py_dict()
  messages <- py_dict()
  for (i in seq_along(xml_errors)) {
    codes$set(xml_errors[[i]], i)
    messages$set(i, xml_errors[[i]])
  }
  constants <- stats::setNames(as.list(unname(xml_errors)), paste0("XML_ERROR_", names(xml_errors)))
  model <- c(EMPTY = 1L, ANY = 2L, MIXED = 3L, NAME = 4L, CHOICE = 5L, SEQ = 6L)
  quant <- c(NONE = 0L, OPT = 1L, REP = 2L, PLUS = 3L)
  make_mod_env(
    `__name__` = "pyexpat", ParserCreate = create, XMLParserType = parser_class, ExpatError = error_class,
    error = error_class,
    ErrorString = function(code) if (code >= 1L && code <= length(xml_errors)) xml_errors[[code]],
    errors = module_from_list(c(
      list(`__name__` = "pyexpat.errors", `__doc__` = "Constants used to describe error conditions."), constants,
      list(codes = codes, messages = messages)
    )),
    model = module_from_list(c(
      list(`__name__` = "pyexpat.model", `__doc__` = "Constants used to interpret content model information."),
      stats::setNames(as.list(model), paste0("XML_CTYPE_", names(model))),
      stats::setNames(as.list(quant), paste0("XML_CQUANT_", names(quant)))
    )),
    EXPAT_VERSION = "expat_2.8.2", version_info = py_tuple(list(2L, 8L, 2L)), native_encoding = "UTF-8",
    features = py_list(), XML_PARAM_ENTITY_PARSING_NEVER = 0L, XML_PARAM_ENTITY_PARSING_UNLESS_STANDALONE = 1L,
    XML_PARAM_ENTITY_PARSING_ALWAYS = 2L
  )
}
