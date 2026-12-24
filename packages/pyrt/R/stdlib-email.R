# `email`: messages with one plain body, as package metadata uses them.
# Multipart messages, addresses, dates and encoded output are refused.
#
# Python keeps bytes outside ASCII in a `str` as surrogates, which R cannot
# store. Here such a header value or body stays a raw vector until it is read.

email_newline <- "\r\n|\r|\n"

email_is_ascii <- function(bytes) all(bytes < as.raw(128L))

# Bytes of a message as text if they are ASCII, else unchanged.
email_text <- function(bytes) {
  if (any(bytes == as.raw(0L))) refuse_unsupported("the character U+0000 in a message")
  if (email_is_ascii(bytes)) rawToChar(bytes) else bytes
}

email_bytes <- function(x) if (is.raw(x)) x else charToRaw(enc2utf8(x))

text_is_ascii <- function(text) !grepl("[^\\x01-\\x7f]", text, perl = TRUE)

# ---- Encoded words and `Header` ----------------------------------------------

quoted_printable_decode <- function(bytes, header = FALSE) {
  text <- rawToChar(bytes, multiple = TRUE)
  if (header) text[text == "_"] <- " "
  joined <- paste(text, collapse = "")
  # Soft line breaks, and blanks before the end of a line, are not data.
  if (!header) joined <- gsub("=[ \t]*(\r\n|\n|$)", "", gsub("[ \t]+(?=\r?\n|$)", "", joined, perl = TRUE, useBytes = TRUE), useBytes = TRUE)
  bytes <- charToRaw(joined)
  hex <- match(tolower(rawToChar(bytes, multiple = TRUE)), c(0:9, letters[1:6])) - 1L
  start <- which(bytes == charToRaw("="))
  start <- start[start + 2L <= length(bytes)]
  start <- start[!is.na(hex[start + 1L]) & !is.na(hex[start + 2L])]
  if (length(start) == 0L) return(bytes)
  bytes[start] <- as.raw(16L * hex[start + 1L] + hex[start + 2L])
  bytes[-c(start + 1L, start + 2L)]
}

encoded_word <- "=\\?([^?]*?)\\?([qQbB])\\?(.*?)\\?="

# Pieces of a header value as `list(bytes, charset)`, with `NULL` for plain text.
decode_words <- function(text, parse_error) {
  words <- list()
  for (line in py_collect(py_str_method(text, "splitlines")())) {
    hits <- gregexpr(encoded_word, line, perl = TRUE)
    found <- regmatches(line, hits)[[1L]]
    plain <- regmatches(line, hits, invert = TRUE)[[1L]]
    plain[[1L]] <- sub("^\\s+", "", plain[[1L]])
    for (i in seq_along(plain)) {
      if (nzchar(plain[[i]])) words[[length(words) + 1L]] <- list(raw_unicode_escape(plain[[i]]), NULL)
      if (i > length(found)) next
      charset <- tolower(sub(encoded_word, "\\1", found[[i]], perl = TRUE))
      data <- charToRaw(sub(encoded_word, "\\3", found[[i]], perl = TRUE))
      if (tolower(sub(encoded_word, "\\2", found[[i]], perl = TRUE)) == "q") {
        data <- quoted_printable_decode(data, header = TRUE)
      } else {
        data <- c(data, rep(charToRaw("="), -length(data) %% 4L))
        data <- base64_decode(data, function(...) parse_error("Base64 decoding error"))
      }
      words[[length(words) + 1L]] <- list(data, charset)
    }
  }
  is_encoded <- !vapply(words, function(word) is.null(word[[2L]]), logical(1))
  is_blank <- vapply(words, function(word) !any(!word[[1L]] %in% charToRaw(" \t\n\r\v\f")), logical(1))
  n <- length(words)
  between <- c(FALSE, is_encoded[-n]) & c(is_encoded[-1L], FALSE) & !is_encoded & is_blank
  out <- list()
  for (word in words[!between]) {
    last <- length(out)
    if (last > 0L && identical(out[[last]][[2L]], word[[2L]])) {
      out[[last]][[1L]] <- c(out[[last]][[1L]], if (is.null(word[[2L]])) charToRaw(" "), word[[1L]])
    } else {
      out[[last + 1L]] <- word
    }
  }
  out
}

raw_unicode_escape <- function(text) {
  codes <- utf8ToInt(enc2utf8(text))
  joined_bytes(lapply(codes, function(code) {
    if (code < 256L) as.raw(code) else charToRaw(sprintf(if (code > 0xffff) "\\U%08x" else "\\u%04x", code))
  }))
}

email_charset <- function(charset) {
  if (is.null(charset)) return("us-ascii")
  charset <- tolower(py_str(charset))
  aliases <- c(ascii = "us-ascii", latin_1 = "iso-8859-1", "latin-1" = "iso-8859-1")
  if (charset %in% names(aliases)) aliases[[charset]] else charset
}

build_header_module <- function(errors) {
  parse_error <- function(message) py_raise(errors$HeaderParseError(message))
  slots <- function(self) .subset2(self, "__dict__")
  # Neighbours with the same character set become one piece.
  normalize <- function(self) {
    out <- list()
    for (chunk in slots(self)$.chunks) {
      last <- length(out)
      if (last == 0L || out[[last]][[2L]] != chunk[[2L]]) {
        out[[last + 1L]] <- chunk
      } else if (is.raw(chunk[[1L]]) || is.raw(out[[last]][[1L]])) {
        out[[last]][[1L]] <- c(email_bytes(out[[last]][[1L]]), charToRaw(" "), email_bytes(chunk[[1L]]))
      } else {
        out[[last]][[1L]] <- paste(out[[last]][[1L]], chunk[[1L]])
      }
    }
    assign(".chunks", out, envir = slots(self))
    out
  }
  is_break <- function(char) grepl("^[\\s()\\\\]$", char, perl = TRUE)
  header_text <- function(self) {
    out <- character()
    last_charset <- "us-ascii"
    last_break <- FALSE
    for (chunk in normalize(self)) {
      text <- chunk[[1L]]
      charset <- chunk[[2L]]
      if (is.raw(text)) text <- bytes_decode(text, "ascii", "replace")
      size <- nchar(text)
      if (length(out) > 0L) {
        if (last_charset != "us-ascii") {
          if (charset == "us-ascii" && !(size > 0L && is_break(substr(text, 1L, 1L)))) out <- c(out, " ")
        } else if (charset != "us-ascii" && !last_break) {
          out <- c(out, " ")
        }
      }
      last_break <- size > 0L && is_break(substr(text, size, size))
      last_charset <- charset
      out <- c(out, text)
    }
    paste(out, collapse = "")
  }
  Header <- py_class("Header", list(), list(
    `__init__` = function(self, s = NULL, charset = NULL, maxlinelen = NULL, header_name = NULL,
                          continuation_ws = " ", errors = "strict") {
      own <- slots(self)
      assign(".charset", email_charset(charset), envir = own)
      assign(".chunks", list(), envir = own)
      assign(".maxlinelen", if (is.null(maxlinelen)) 76L else maxlinelen, envir = own)
      assign(".headerlen", if (is.null(header_name)) 0L else nchar(header_name) + 2L, envir = own)
      if (!is.null(s)) py_getattr(self, "append")(s, charset, errors)
      py_none()
    },
    append = function(self, s, charset = NULL, errors = "strict") {
      charset <- if (is.null(charset)) slots(self)$.charset else email_charset(charset)
      bytes <- bytes_of(s)
      if (charset == "unknown-8bit") {
        s <- if (is.null(bytes)) data_of(s) else email_text(bytes)
      } else {
        s <- if (is.null(bytes)) data_of(s) else bytes_decode(bytes, charset, errors)
        if (charset != "us-ascii") str_encode(s, charset, errors) else if (!text_is_ascii(s)) charset <- "utf-8"
      }
      assign(".chunks", c(slots(self)$.chunks, list(list(s, charset))), envir = slots(self))
      py_none()
    },
    encode = function(self, splitchars = ";, \t", maxlinelen = NULL, linesep = "\n") {
      chunks <- normalize(self)
      if (is.null(maxlinelen)) maxlinelen <- slots(self)$.maxlinelen
      if (length(chunks) > 1L || (length(chunks) == 1L && chunks[[1L]][[2L]] != "us-ascii")) {
        refuse_unsupported("the encoding of a header that is not ASCII")
      }
      lines <- unlist(py_collect(py_str_method(if (length(chunks) == 0L) "" else chunks[[1L]][[1L]], "splitlines")()))
      if (length(lines) == 0L) lines <- ""
      if (length(lines) > 1L) lines <- sub("(^|[^ \t]) $", "\\1", lines)
      kept <- lines[[1L]]
      for (line in lines[-1L]) {
        if (!nzchar(line)) next
        if (grepl("^\\s+$", line)) kept[[length(kept)]] <- paste0(kept[[length(kept)]], line) else kept <- c(kept, line)
      }
      if (maxlinelen > 0L && any(nchar(kept) + c(slots(self)$.headerlen, integer(length(kept) - 1L)) > maxlinelen)) {
        refuse_unsupported("the folding of a long message header")
      }
      value <- paste(kept, collapse = linesep)
      if (grepl("\n[^ \t]+:", value)) {
        parse_error(paste0("header value appears to contain an embedded header: ", py_repr(value)))
      }
      value
    },
    `__str__` = header_text,
    `__eq__` = function(self, other) py_eq(other, header_text(self))
  ))
  make_mod_env(
    Header = Header,
    decode_header = function(header) {
      as_pairs <- function(pairs) py_list(lapply(pairs, py_tuple))
      if (py_isinstance(header, Header)) {
        return(as_pairs(lapply(slots(header)$.chunks, function(chunk) {
          bytes <- if (is.raw(chunk[[1L]])) chunk[[1L]] else str_encode(
            chunk[[1L]], if (chunk[[2L]] == "unknown-8bit") "ascii" else chunk[[2L]]
          )
          list(bytes, chunk[[2L]])
        })))
      }
      text <- data_of(header)
      if (!grepl(encoded_word, text, perl = TRUE)) return(as_pairs(list(list(header, NULL))))
      as_pairs(decode_words(text, parse_error))
    },
    make_header = function(decoded_seq, maxlinelen = NULL, header_name = NULL, continuation_ws = " ") {
      out <- Header(maxlinelen = maxlinelen, header_name = header_name, continuation_ws = continuation_ws)
      for (pair in py_collect(decoded_seq)) {
        pair <- py_collect(pair)
        out$append(pair[[1L]], pair[[2L]])
      }
      out
    }
  )
}

# ---- Errors ------------------------------------------------------------------

build_email_errors <- function() {
  out <- list()
  add <- function(names, parents) {
    for (name in names) out[[name]] <<- py_class(name, parents, list())
  }
  builtin <- make_builtin_exc_class
  add("MessageError", list(builtin("Exception")))
  add(c("MessageParseError", "CharsetError", "HeaderWriteError"), list(out$MessageError))
  add(c("HeaderParseError", "BoundaryError"), list(out$MessageParseError))
  add("MultipartConversionError", list(out$MessageError, builtin("TypeError")))
  out$MessageDefect <- py_class("MessageDefect", list(builtin("ValueError")), list(
    `__init__` = function(self, line = NULL) {
      assign("line", line, envir = .subset2(self, "__dict__"))
      py_none()
    }
  ))
  add(c(
    "NoBoundaryInMultipartDefect", "StartBoundaryNotFoundDefect", "CloseBoundaryNotFoundDefect",
    "FirstHeaderLineIsContinuationDefect", "MisplacedEnvelopeHeaderDefect", "MissingHeaderBodySeparatorDefect",
    "MultipartInvariantViolationDefect", "InvalidMultipartContentTransferEncodingDefect", "UndecodableBytesDefect",
    "InvalidBase64PaddingDefect", "InvalidBase64CharactersDefect", "InvalidBase64LengthDefect", "HeaderDefect"
  ), list(out$MessageDefect))
  add(c(
    "InvalidHeaderDefect", "HeaderMissingRequiredValue", "NonPrintableDefect", "ObsoleteHeaderDefect",
    "NonASCIILocalPartDefect", "InvalidDateDefect"
  ), list(out$HeaderDefect))
  do.call(make_mod_env, out)
}

# ---- Header values of `EmailPolicy` ------------------------------------------

email_single_headers <- c(
  "subject", "date", "sender", "to", "cc", "bcc", "from", "reply-to", "mime-version", "content-type",
  "content-disposition", "content-transfer-encoding", "message-id", "orig-date"
)
email_refused_headers <- c(
  "date", "orig-date", "resent-date", "sender", "resent-sender", "to", "resent-to", "cc", "resent-cc", "bcc",
  "resent-bcc", "from", "resent-from", "reply-to", "message-id", "content-disposition"
)

# A structured header: `type/subtype; name=value; ...`, or text without a slash.
parse_content_type <- function(value) {
  refuse <- function() refuse_unsupported(paste0("the Content-Type ", py_repr(value)))
  if (!text_is_ascii(value)) refuse()
  token <- "[^]\\x01-\\x20()<>@,:;\\\\\"/\\[?=]+"
  plain <- list(shown = value, type = "text/plain", params = list(), defects = "InvalidHeaderDefect")
  if (!nzchar(value)) {
    plain$defects <- "HeaderMissingRequiredValue"
    return(plain)
  }
  if (grepl(sprintf("^%s( %s)*$", token, token), value, perl = TRUE)) return(plain)
  head <- regmatches(value, regexpr(sprintf("^%s/%s", token, token), value, perl = TRUE))
  if (length(head) == 0L) refuse()
  rest <- substring(value, nchar(head) + 1L)
  shown <- head
  params <- list()
  name <- "[^]\\x01-\\x20()<>@,:;\\\\\"/\\[?=*'%]+"
  pattern <- sprintf("^;([ \\t]*)(%s)[ \\t]*=[ \\t]*(?:(%s)|\"((?:[^\"\\\\\\r\\n]|\\\\[\"\\\\])*)\")[ \\t]*", name, token)
  while (nzchar(rest) && rest != ";") {
    hit <- regexpr(pattern, rest, perl = TRUE)
    if (hit < 0L) refuse()
    starts <- attr(hit, "capture.start")
    parts <- substring(rest, starts, starts + attr(hit, "capture.length") - 1L)
    rest <- substring(rest, attr(hit, "match.length") + 1L)
    if (tolower(parts[[2L]]) %in% names(params)) refuse()
    params[[tolower(parts[[2L]])]] <- if (nzchar(parts[[3L]])) parts[[3L]] else gsub("\\\\([\"\\\\])", "\\1", parts[[4L]])
    shown <- paste0(shown, ";", parts[[1L]], parts[[2L]], "=\"", parts[[3L]], parts[[4L]], "\"")
  }
  list(shown = paste0(shown, rest), type = tolower(head), params = params, defects = character())
}

build_header_factory <- function(errors) {
  Base <- py_class("BaseHeader", list(py_builtin("str")), list(
    max_count = NULL,
    fold = function(self, ..., policy) {
      name <- py_getattr(self, "name")
      text <- data_of(self)
      limit <- py_getattr(policy, "max_line_length")
      line <- if (nzchar(text)) paste0(name, ": ", text) else paste0(name, ":")
      if (!is.null(limit) && limit > 0L && nchar(line) > limit) {
        refuse_unsupported("the folding of a long message header")
      }
      if (!text_is_ascii(line) && !py_bool(py_getattr(policy, "utf8"))) {
        refuse_unsupported("the encoding of a header that is not ASCII")
      }
      paste0(line, py_getattr(policy, "linesep"))
    }
  ))
  make <- function(name, dict = list()) py_class(name, list(Base), dict)
  classes <- list(
    plain = make("_UnstructuredHeader"),
    subject = make("_UniqueUnstructuredHeader", list(max_count = 1L)),
    `content-type` = make("_ContentTypeHeader", list(max_count = 1L)),
    `mime-version` = make("_MIMEVersionHeader", list(max_count = 1L)),
    `content-transfer-encoding` = make("_ContentTransferEncodingHeader", list(max_count = 1L))
  )
  function(name, value) {
    key <- tolower(data_of(name))
    text <- data_of(value)
    if (!is.character(text)) py_raise("TypeError", paste("a header value must be a str, not", type_label(value)))
    if (key %in% email_refused_headers) refuse_unsupported(sprintf("the structured header '%s'", data_of(name)))
    if (grepl("=?", text, fixed = TRUE)) refuse_unsupported("encoded words in a header of an EmailPolicy")
    fields <- list(name = name, defects = py_list())
    if (key == "content-type") {
      parsed <- parse_content_type(text)
      text <- parsed$shown
      params <- py_dict()
      for (param in names(parsed$params)) params$set(param, parsed$params[[param]])
      kinds <- strsplit(parsed$type, "/", fixed = TRUE)[[1L]]
      fields$defects <- py_list(lapply(parsed$defects, function(kind) errors[[kind]]()))
      fields <- c(fields, list(params = params, content_type = parsed$type, maintype = kinds[[1L]], subtype = kinds[[2L]]))
    } else if (key == "content-transfer-encoding") {
      if (!grepl("^[A-Za-z0-9-]+$", text)) refuse_unsupported(paste0("the Content-Transfer-Encoding ", py_repr(text)))
      fields$cte <- tolower(text)
    } else if (key == "mime-version") {
      if (!grepl("^[0-9]\\.[0-9]$", text)) refuse_unsupported(paste0("the MIME-Version ", py_repr(text)))
      numbers <- as.integer(strsplit(text, ".", fixed = TRUE)[[1L]])
      fields <- c(fields, list(version = text, major = numbers[[1L]], minor = numbers[[2L]]))
    }
    out <- wrap_data(classes[[if (key %in% names(classes)) key else "plain"]], text)
    for (field in names(fields)) assign(field, fields[[field]], envir = .subset2(out, "__dict__"))
    out
  }
}

# ---- Policies ----------------------------------------------------------------

build_policy_module <- function(errors, Header, message_class) {
  own <- function(self) .subset2(self, "__dict__")
  own_items <- function(self) {
    pairs <- py_collect(py_getattr(self, "__dict__")$items())
    stats::setNames(lapply(pairs, function(pair) pair[[2L]]), vapply(pairs, function(pair) pair[[1L]], ""))
  }
  missing_mark <- new.env()
  assign_all <- function(self, values, target) {
    for (name in names(values)) {
      if (identical(py_getattr_default(self, name, missing_mark), missing_mark)) {
        py_raise("TypeError", sprintf("%s is an invalid keyword argument for %s", py_repr(name), type_label(self)))
      }
      assign(name, values[[name]], envir = own(target))
    }
  }
  clone <- function(self, ...) {
    out <- new_instance(unwrap_cls(self$`__class__`))
    old <- own_items(self)
    for (name in names(old)) assign(name, old[[name]], envir = own(out))
    assign_all(self, list(...), out)
    out
  }
  source_parse <- function(self, sourcelines) {
    lines <- paste(unlist(py_collect(sourcelines)), collapse = "")
    cut <- url_cut(lines, ":")
    py_tuple(list(cut[[1L]], sub("[\r\n]+$", "", sub("^[ \t\r\n]+", "", cut[[2L]]))))
  }
  check_name <- function(name) {
    if (!grepl("^[!-9;-~]+$", data_of(name))) {
      py_raise("ValueError", paste0("Header field name contains invalid characters: ", py_repr(name)))
    }
  }
  abstract <- function(self, ...) py_raise("NotImplementedError", "")
  Policy <- py_class("Policy", list(), list(
    raise_on_defect = FALSE, linesep = "\n", cte_type = "8bit", max_line_length = 78L, mangle_from_ = FALSE,
    message_factory = NULL, verify_generated_headers = TRUE,
    `__init__` = function(self, ...) {
      assign_all(self, list(...), self)
      py_none()
    },
    `__repr__` = function(self) {
      values <- own_items(self)
      sprintf("%s(%s)", type_label(self), paste0(names(values), rep("=", length(values)), vapply(values, py_repr, ""), collapse = ", "))
    },
    `__setattr__` = function(self, name, value) {
      known <- !identical(py_getattr_default(self, name, missing_mark), missing_mark)
      py_raise("AttributeError", sprintf(
        if (known) "%s object attribute %s is read-only" else "%s object has no attribute %s",
        py_repr(type_label(self)), py_repr(name)
      ))
    },
    `__add__` = function(self, other) do.call(clone, c(list(self), own_items(other)), quote = TRUE),
    clone = clone,
    handle_defect = function(self, obj, defect) {
      if (py_bool(py_getattr(self, "raise_on_defect"))) py_raise(defect)
      py_getattr(self, "register_defect")(obj, defect)
    },
    register_defect = function(self, obj, defect) py_getattr(obj, "defects")$append(defect),
    header_max_count = function(self, name) py_none(),
    header_source_parse = abstract, header_store_parse = abstract, header_fetch_parse = abstract,
    fold = abstract, fold_binary = abstract
  ))
  limit_of <- function(self) {
    limit <- py_getattr(self, "max_line_length")
    if (is.null(limit)) 0L else limit
  }
  Compat32 <- py_class("Compat32", list(Policy), list(
    mangle_from_ = TRUE,
    header_source_parse = source_parse,
    header_store_parse = function(self, name, value) {
      check_name(name)
      py_tuple(list(name, value))
    },
    header_fetch_parse = function(self, name, value) {
      if (is.raw(value)) Header(value, charset = "unknown-8bit", header_name = name) else value
    },
    fold = function(self, name, value) {
      if (is.raw(value)) refuse_unsupported("the encoding of a header that is not ASCII")
      if (is.character(data_of(value))) value <- Header(data_of(value), header_name = name)
      linesep <- py_getattr(self, "linesep")
      paste0(name, ": ", value$encode(linesep = linesep, maxlinelen = limit_of(self)), linesep)
    },
    fold_binary = function(self, name, value) {
      if (is.raw(value) && py_getattr(self, "cte_type") != "7bit") {
        return(c(charToRaw(paste0(name, ": ")), value, charToRaw(py_getattr(self, "linesep"))))
      }
      str_encode(py_getattr(self, "fold")(name, value), "ascii")
    }
  ))
  factory <- build_header_factory(errors)
  has_name <- function(value) !is.raw(value) && !identical(py_getattr_default(value, "name", missing_mark), missing_mark)
  EmailPolicy <- py_class("EmailPolicy", list(Policy), list(
    message_factory = message_class("EmailMessage"), utf8 = FALSE, refold_source = "long",
    header_factory = py_staticmethod(factory),
    header_max_count = function(self, name) if (tolower(data_of(name)) %in% email_single_headers) 1L else py_none(),
    header_source_parse = source_parse,
    header_store_parse = function(self, name, value) {
      check_name(name)
      if (has_name(value) && tolower(py_getattr(value, "name")) == tolower(name)) return(py_tuple(list(name, value)))
      if (is.character(data_of(value)) && py_len(py_str_method(data_of(value), "splitlines")()) > 1L) {
        py_raise("ValueError", "Header values may not contain linefeed or carriage return characters")
      }
      py_tuple(list(name, py_getattr(self, "header_factory")(name, value)))
    },
    header_fetch_parse = function(self, name, value) {
      if (is.raw(value)) refuse_unsupported("a header that is not ASCII with an EmailPolicy")
      if (has_name(value)) return(value)
      py_getattr(self, "header_factory")(name, gsub(email_newline, "", data_of(value)))
    },
    fold = function(self, name, value) {
      if (is.raw(value)) refuse_unsupported("a header that is not ASCII with an EmailPolicy")
      if (has_name(value)) return(py_getattr(value, "fold")(policy = self))
      linesep <- py_getattr(self, "linesep")
      limit <- limit_of(self)
      lines <- strsplit(paste0(data_of(value), "\n"), email_newline)[[1L]]
      source <- py_getattr(self, "refold_source")
      too_long <- limit > 0L && any(nchar(lines) + c(nchar(name) + 2L, integer(length(lines) - 1L)) > limit)
      if (source == "all" || (source == "long" && too_long) || (!py_bool(py_getattr(self, "utf8")) && !text_is_ascii(value))) {
        return(py_getattr(self, "header_factory")(name, paste(lines, collapse = ""))$fold(policy = self))
      }
      paste0(name, ": ", paste(lines, collapse = linesep), linesep)
    },
    fold_binary = function(self, name, value) {
      str_encode(py_getattr(self, "fold")(name, value), if (py_bool(py_getattr(self, "utf8"))) "utf-8" else "ascii")
    }
  ))
  default <- EmailPolicy()
  make_mod_env(
    Policy = Policy, Compat32 = Compat32, EmailPolicy = EmailPolicy, compat32 = Compat32(), default = default,
    strict = default$clone(raise_on_defect = TRUE), SMTP = default$clone(linesep = "\r\n"),
    SMTPUTF8 = default$clone(linesep = "\r\n", utf8 = TRUE),
    HTTP = default$clone(linesep = "\r\n", max_line_length = NULL)
  )
}

# ---- Messages ----------------------------------------------------------------

email_quote <- function(text) gsub("([\\\\\"])", "\\\\\\1", text)
email_unquote <- function(text) {
  if (grepl("^\".*\"$", text) && nchar(text) > 1L) {
    return(gsub("\\\"", "\"", gsub("\\\\", "\\", substr(text, 2L, nchar(text) - 1L), fixed = TRUE), fixed = TRUE))
  }
  if (grepl("^<.*>$", text)) substr(text, 2L, nchar(text) - 1L) else text
}

# `value; name=value; ...` as a list of names and values.
email_params <- function(text) {
  pieces <- regmatches(text, gregexpr("(?:\"(?:[^\"\\\\]|\\\\.)*\"|[^;])+", text, perl = TRUE))[[1L]]
  lapply(trimws(pieces), function(piece) {
    cut <- trimws(url_cut(piece, "="))
    if (length(cut) == 1L) return(c(cut, ""))
    if (grepl("*", cut[[1L]], fixed = TRUE)) refuse_unsupported("extended parameters (RFC 2231) in a message header")
    c(tolower(cut[[1L]]), email_unquote(cut[[2L]]))
  })
}

build_message_module <- function(errors, get_policies) {
  own <- function(self) .subset2(self, "__dict__")
  headers <- function(self) own(self)$.headers
  set_headers <- function(self, value) assign(".headers", value, envir = own(self))
  policy_of <- function(self) py_getattr(self, "policy")
  names_of <- function(self) vapply(headers(self), function(header) data_of(header[[1L]]), "")
  which_header <- function(self, name) which(tolower(names_of(self)) == tolower(data_of(name)))
  fetch <- function(self, header) py_getattr(policy_of(self), "header_fetch_parse")(header[[1L]], header[[2L]])
  fetch_all <- function(self) lapply(headers(self), function(header) fetch(self, header))
  store <- function(self, name, value) py_collect(py_getattr(policy_of(self), "header_store_parse")(name, value))
  get_header <- function(self, name) py_getattr(self, "get")(name)
  content_type <- function(self) py_getattr(self, "get_content_type")()
  body <- function(self) own(self)$.payload
  need_single <- function(self) {
    if (grepl("^(multipart|message)/", content_type(self))) refuse_unsupported("messages with several parts")
  }
  params_of <- function(self, header) {
    value <- get_header(self, header)
    if (is.null(value)) NULL else email_params(py_str(value))
  }
  find_param <- function(self, param, header) {
    for (pair in params_of(self, header)) if (tolower(pair[[1L]]) == tolower(param)) return(pair[[2L]])
    NULL
  }
  first_value <- function(value) tolower(trimws(sub(";.*$", "", py_str(value))))

  # The message as text, or as bytes. `limit` replaces the policy's line length.
  flatten <- function(self, unixfrom, limit, policy, as_bytes) {
    old <- policy_of(self)
    if (is.null(policy)) policy <- old
    if (!is.null(limit)) policy <- py_getattr(policy, "clone")(max_line_length = limit)
    on.exit(py_setattr(self, "policy", old))
    py_setattr(self, "policy", policy)
    need_single(self)
    linesep <- py_getattr(policy, "linesep")
    verify <- py_bool(py_getattr(policy, "verify_generated_headers"))
    fold <- py_getattr(policy, if (as_bytes) "fold_binary" else "fold")
    folded <- lapply(headers(self), function(header) {
      line <- fold(header[[1L]], header[[2L]])
      text <- if (is.raw(line)) bytes_decode(line, "latin-1") else line
      if (verify) {
        fail <- function(what) py_raise(errors$HeaderWriteError(paste0("folded header ", what, ": ", py_repr(line))))
        if (!endsWith(text, linesep)) fail(paste("does not end with", py_repr(if (as_bytes) charToRaw(linesep) else linesep)))
        inside <- substr(text, 1L, nchar(text) - nchar(linesep))
        if (grepl("\r\n[^ \t]|\r[^ \n\t]|\n[^ \t]", inside)) fail("contains newline")
      }
      line
    })
    first <- NULL
    if (py_bool(unixfrom)) {
      from <- py_getattr(self, "get_unixfrom")()
      if (is.null(from)) refuse_unsupported("a message with an envelope line of the current time")
      first <- paste0(from, linesep)
    }
    payload <- body(self)
    if (!is.null(payload) && !is.raw(payload) && !is.character(payload)) {
      py_raise("TypeError", paste0("string payload expected: ", py_str(py_type(payload))))
    }
    if (as_bytes) {
      if (is.raw(payload)) {
        if (linesep != "\n" || any(payload == charToRaw("\r"))) refuse_unsupported("line ends in a body that is not ASCII")
      } else if (!is.null(payload)) {
        payload <- str_encode(gsub(email_newline, linesep, payload), "ascii")
      }
      return(joined_bytes(c(list(charToRaw(paste0(first, ""))), folded, list(charToRaw(linesep), payload))))
    }
    if (is.raw(payload)) {
      if (!is.null(find_param(self, "charset", "content-type"))) refuse_unsupported("the encoding of a body that is not ASCII")
      payload <- py_getattr(self, "get_payload")()
    }
    paste(c(first, unlist(folded), linesep, if (!is.null(payload)) gsub(email_newline, linesep, payload)), collapse = "")
  }

  refused <- function(names) {
    stats::setNames(lapply(names, function(name) {
      force(name)
      function(self, ...) refuse_unsupported(paste0("email.message.Message.", name, "()"))
    }), names)
  }

  Message <- py_class("Message", list(), c(list(
    `__init__` = function(self, policy = NULL) {
      py_setattr(self, "policy", if (is.null(policy)) get_policies()$compat32 else policy)
      set_headers(self, list())
      for (name in c("preamble", "epilogue")) py_setattr(self, name, NULL)
      py_setattr(self, "defects", py_list())
      assign(".default_type", "text/plain", envir = own(self))
      py_none()
    },
    `__str__` = function(self) py_getattr(self, "as_string")(),
    `__bytes__` = function(self) py_getattr(self, "as_bytes")(),
    as_string = function(self, unixfrom = FALSE, maxheaderlen = 0L, policy = NULL) {
      flatten(self, unixfrom, maxheaderlen, policy, as_bytes = FALSE)
    },
    as_bytes = function(self, unixfrom = FALSE, policy = NULL) flatten(self, unixfrom, NULL, policy, as_bytes = TRUE),
    is_multipart = function(self) FALSE,
    set_unixfrom = function(self, unixfrom) {
      assign(".unixfrom", unixfrom, envir = own(self))
      py_none()
    },
    get_unixfrom = function(self) own(self)$.unixfrom,
    get_payload = function(self, i = NULL, decode = FALSE) {
      payload <- body(self)
      if (!is.null(i)) py_raise("TypeError", paste0("Expected list, got ", py_str(py_type(payload))))
      if (is.null(payload)) return(py_none())
      if (!py_bool(decode)) {
        if (!is.raw(payload)) return(payload)
        return(bytes_decode(payload, py_getattr(self, "get_content_charset")("ascii"), "replace"))
      }
      bytes <- if (is.raw(payload)) payload else if (is.character(payload)) raw_unicode_escape(payload) else return(payload)
      cte <- get_header(self, "content-transfer-encoding")
      cte <- if (is.null(cte)) "" else tolower(trimws(py_str(cte)))
      if (cte == "quoted-printable") return(quoted_printable_decode(bytes))
      if (cte == "base64") {
        return(base64_decode(bytes, function(...) refuse_unsupported("a message body with invalid base64 data")))
      }
      if (cte %in% c("x-uuencode", "uuencode", "uue", "x-uue")) refuse_unsupported("uuencoded message bodies")
      bytes
    },
    set_payload = function(self, payload, charset = NULL) {
      if (!is.null(charset)) refuse_unsupported("a character set in Message.set_payload()")
      if (inherits(data_of(payload), "pyrt_list")) refuse_unsupported("messages with several parts")
      bytes <- bytes_of(payload)
      assign(".payload", if (is.null(bytes)) data_of(payload) else email_text(bytes), envir = own(self))
      py_none()
    },
    get_charset = function(self) py_none(),
    `__len__` = function(self) length(headers(self)),
    `__getitem__` = function(self, name) get_header(self, name),
    `__setitem__` = function(self, name, val) {
      limit <- py_getattr(policy_of(self), "header_max_count")(name)
      if (!is.null(limit) && limit > 0L && length(which_header(self, name)) >= limit) {
        py_raise("ValueError", sprintf("There may be at most %d %s headers in a message", limit, name))
      }
      set_headers(self, c(headers(self), list(store(self, name, val))))
      py_none()
    },
    `__delitem__` = function(self, name) {
      drop <- which_header(self, name)
      if (length(drop) > 0L) set_headers(self, headers(self)[-drop])
      py_none()
    },
    `__contains__` = function(self, name) length(which_header(self, name)) > 0L,
    `__iter__` = function(self) py_iter(py_list(as.list(names_of(self)))),
    keys = function(self) py_list(as.list(names_of(self))),
    values = function(self) py_list(fetch_all(self)),
    items = function(self) py_list(Map(function(name, value) py_tuple(list(name, value)), names_of(self), fetch_all(self), USE.NAMES = FALSE)),
    get = function(self, name, failobj = NULL) {
      at <- which_header(self, name)
      if (length(at) == 0L) failobj else fetch(self, headers(self)[[at[[1L]]]])
    },
    get_all = function(self, name, failobj = NULL) {
      at <- which_header(self, name)
      if (length(at) == 0L) failobj else py_list(fetch_all(self)[at])
    },
    set_raw = function(self, name, value) {
      set_headers(self, c(headers(self), list(list(name, value))))
      py_none()
    },
    add_header = function(self, .name, .value, ...) {
      params <- list(...)
      parts <- vapply(names(params), function(name) {
        value <- data_of(params[[name]])
        shown <- gsub("_", "-", name, fixed = TRUE)
        if (is.null(value) || identical(value, "")) return(shown)
        if (!is.character(value) || !text_is_ascii(value)) refuse_unsupported("a header parameter that is not ASCII text")
        sprintf("%s=\"%s\"", shown, email_quote(value))
      }, "")
      py_setitem(self, .name, paste(c(.value, parts), collapse = "; "))
      py_none()
    },
    replace_header = function(self, .name, .value) {
      at <- which_header(self, .name)
      if (length(at) == 0L) py_raise("KeyError", tolower(.name))
      kept <- headers(self)
      kept[[at[[1L]]]] <- store(self, kept[[at[[1L]]]][[1L]], .value)
      set_headers(self, kept)
      py_none()
    },
    get_content_type = function(self) {
      value <- get_header(self, "content-type")
      if (is.null(value)) return(py_getattr(self, "get_default_type")())
      kind <- first_value(value)
      if (grepl("^[^/]*/[^/]*$", kind)) kind else "text/plain"
    },
    get_content_maintype = function(self) sub("/.*$", "", content_type(self)),
    get_content_subtype = function(self) sub("^.*/", "", content_type(self)),
    get_default_type = function(self) own(self)$.default_type,
    set_default_type = function(self, ctype) {
      assign(".default_type", ctype, envir = own(self))
      py_none()
    },
    get_params = function(self, failobj = NULL, header = "content-type", unquote = TRUE) {
      params <- params_of(self, header)
      if (is.null(params)) return(failobj)
      if (!py_bool(unquote)) refuse_unsupported("quoted values from Message.get_params()")
      py_list(lapply(params, function(pair) py_tuple(as.list(pair))))
    },
    get_param = function(self, param, failobj = NULL, header = "content-type", unquote = TRUE) {
      if (!py_bool(unquote)) refuse_unsupported("quoted values from Message.get_param()")
      value <- find_param(self, param, header)
      if (is.null(value)) failobj else value
    },
    get_content_charset = function(self, failobj = NULL) {
      charset <- find_param(self, "charset", "content-type")
      if (is.null(charset) || !text_is_ascii(charset)) failobj else tolower(charset)
    },
    get_content_disposition = function(self) {
      value <- get_header(self, "content-disposition")
      if (is.null(value)) py_none() else first_value(value)
    },
    get_filename = function(self, failobj = NULL) {
      name <- find_param(self, "filename", "content-disposition")
      if (is.null(name)) name <- find_param(self, "name", "content-type")
      if (is.null(name)) failobj else trimws(name)
    },
    walk = function(self) py_iter(py_list(list(self)))
  ), refused(c(
    "attach", "raw_items", "set_charset", "get_charsets", "set_param", "del_param", "set_type", "get_boundary",
    "set_boundary"
  ))))

  MIMEPart <- py_class("MIMEPart", list(Message), c(list(
    `__init__` = function(self, policy = NULL) {
      py_super(MIMEPart, self)$`__init__`(if (is.null(policy)) get_policies()$default else policy)
      py_none()
    },
    as_string = function(self, unixfrom = FALSE, maxheaderlen = NULL, policy = NULL) {
      flatten(self, unixfrom, maxheaderlen, policy, as_bytes = FALSE)
    },
    `__str__` = function(self) {
      py_getattr(self, "as_string")(policy = py_getattr(policy_of(self), "clone")(utf8 = TRUE))
    }
  ), refused(c(
    "is_attachment", "get_body", "iter_attachments", "iter_parts", "get_content", "set_content", "make_related",
    "make_alternative", "make_mixed", "add_related", "add_alternative", "add_attachment", "clear", "clear_content"
  ))))
  make_mod_env(Message = Message, MIMEPart = MIMEPart, EmailMessage = py_class("EmailMessage", list(MIMEPart), list()))
}

# ---- Parsing -----------------------------------------------------------------

build_email_module <- function() {
  errors <- build_email_errors()
  header <- build_header_module(errors)
  parts <- new.env(parent = emptyenv())
  message <- build_message_module(errors, function() parts$policy)
  parts$policy <- build_policy_module(errors, header$Header, function(name) message[[name]])

  # `data` is text or bytes. Lines keep their ends, and are bytes if not ASCII.
  parse_message <- function(data, make, policy, headers_only = FALSE) {
    bytes <- is.raw(data)
    text <- if (bytes) bytes_decode(data, "latin-1") else enc2utf8(data)
    piece <- function(part) if (bytes) email_text(str_encode(part, "latin-1")) else part
    lines <- regmatches(text, gregexpr("[^\r\n]*(\r\n|\r|\n)|[^\r\n]+$", text))[[1L]]
    is_header <- grepl("^(From |[\\x21-\\x39\\x3b-\\x7e]*:|[\\t ])", lines, perl = TRUE)
    count <- match(FALSE, is_header, nomatch = length(lines) + 1L) - 1L
    if (is.null(make)) make <- py_getattr(policy, "message_factory")
    if (is.null(make)) make <- message$Message
    out <- make(policy = policy)
    defect <- function(kind, ...) py_getattr(policy, "handle_defect")(out, errors[[kind]](...))
    rest <- lines[seq_along(lines) > count]
    if (length(rest) > 0L) {
      if (grepl("^[\r\n]", rest[[1L]])) rest <- rest[-1L] else defect("MissingHeaderBodySeparatorDefect")
    }
    current <- character()
    finish <- function() {
      if (length(current) == 0L) return()
      value <- piece(paste(current, collapse = ""))
      if (is.raw(value)) {
        if (!py_isinstance(policy, parts$policy$Compat32)) refuse_unsupported("a header that is not ASCII with an EmailPolicy")
        whole <- paste(current, collapse = "")
        cut <- url_cut(whole, ":")
        value <- list(cut[[1L]], piece(sub("[\r\n]+$", "", sub("^[ \t\r\n]+", "", cut[[2L]]))))
      } else {
        value <- py_collect(py_getattr(policy, "header_source_parse")(py_list(as.list(current))))
      }
      py_getattr(out, "set_raw")(value[[1L]], value[[2L]])
      current <<- character()
    }
    for (i in seq_len(count)) {
      line <- lines[[i]]
      if (grepl("^[ \t]", line)) {
        if (length(current) == 0L) defect("FirstHeaderLineIsContinuationDefect", line) else current <- c(current, line)
        next
      }
      finish()
      if (startsWith(line, "From ")) {
        if (i == 1L) {
          out$set_unixfrom(sub("(\r\n|\r|\n)$", "", line))
        } else if (i == count) {
          rest <- c(line, rest)
        } else {
          defect("MisplacedEnvelopeHeaderDefect", line)
        }
      } else if (startsWith(line, ":")) {
        defect("InvalidHeaderDefect", "Missing header name.")
      } else {
        current <- line
      }
    }
    finish()
    if (!headers_only && grepl("^(multipart|message)/", out$get_content_type())) {
      refuse_unsupported("messages with several parts")
    }
    out$set_payload(piece(paste(rest, collapse = "")))
    out
  }

  own <- function(self) .subset2(self, "__dict__")
  init <- function(self, .class = NULL, ..., policy = NULL) {
    assign(".class", .class, envir = own(self))
    py_setattr(self, "policy", if (is.null(policy)) parts$policy$compat32 else policy)
    py_none()
  }
  run <- function(self, data, headersonly) {
    parse_message(data, own(self)$.class, py_getattr(self, "policy"), py_bool(headersonly))
  }
  need_text <- function(x) {
    if (!is.character(data_of(x))) {
      py_raise("TypeError", sprintf("initial_value must be str or None, not %s", type_label(x)))
    }
    data_of(x)
  }
  Parser <- py_class("Parser", list(), list(
    `__init__` = init,
    parse = function(self, fp, headersonly = FALSE) run(self, need_text(py_getattr(fp, "read")()), headersonly),
    parsestr = function(self, text, headersonly = FALSE) run(self, need_text(text), headersonly)
  ))
  BytesParser <- py_class("BytesParser", list(), list(
    `__init__` = init,
    parse = function(self, fp, headersonly = FALSE) run(self, need_bytes_like(py_getattr(fp, "read")()), headersonly),
    parsebytes = function(self, text, headersonly = FALSE) run(self, need_bytes_like(text), headersonly)
  ))
  HeaderParser <- py_class("HeaderParser", list(Parser), list(
    parse = function(self, fp, headersonly = TRUE) run(self, need_text(py_getattr(fp, "read")()), TRUE),
    parsestr = function(self, text, headersonly = TRUE) run(self, need_text(text), TRUE)
  ))
  BytesHeaderParser <- py_class("BytesHeaderParser", list(BytesParser), list(
    parse = function(self, fp, headersonly = TRUE) run(self, need_bytes_like(py_getattr(fp, "read")()), TRUE),
    parsebytes = function(self, text, headersonly = TRUE) run(self, need_bytes_like(text), TRUE)
  ))
  module <- function(name, env) {
    assign("__name__", paste0("email.", name), envir = env)
    env
  }
  make_mod_env(
    errors = module("errors", errors),
    header = module("header", header),
    message = module("message", message),
    policy = module("policy", parts$policy),
    parser = module("parser", make_mod_env(
      Parser = Parser, BytesParser = BytesParser, HeaderParser = HeaderParser, BytesHeaderParser = BytesHeaderParser
    )),
    message_from_string = function(s, ...) Parser(...)$parsestr(s),
    message_from_bytes = function(s, ...) BytesParser(...)$parsebytes(s),
    message_from_file = function(fp, ...) Parser(...)$parse(fp),
    message_from_binary_file = function(fp, ...) BytesParser(...)$parse(fp)
  )
}
