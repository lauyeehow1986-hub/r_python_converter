# `urllib.parse`. URLs are `str`; the variants for `bytes` are refused.

url_relative_schemes <- c(
  "", "ftp", "http", "gopher", "nntp", "imap", "wais", "file", "https", "shttp", "mms", "prospero", "rtsp", "rtsps",
  "rtspu", "sftp", "svn", "svn+ssh", "ws", "wss"
)
url_netloc_schemes <- c(
  "", "ftp", "http", "gopher", "nntp", "telnet", "imap", "wais", "file", "mms", "https", "shttp", "snews",
  "prospero", "rtsp", "rtsps", "rtspu", "rsync", "svn", "svn+ssh", "sftp", "nfs", "git", "git+ssh", "ws", "wss",
  "itms-services"
)
url_params_schemes <- c(
  "", "ftp", "hdl", "prospero", "http", "imap", "https", "shttp", "rtsp", "rtsps", "rtspu", "sip", "sips", "mms",
  "sftp", "tel"
)

url_text <- function(x, what = "a URL") {
  if (is.null(x)) return("")
  if (!is.null(bytes_of(x))) refuse_unsupported(paste("bytes as", what))
  x <- data_of(x)
  if (!is.character(x)) py_raise("AttributeError", sprintf("'%s' object has no attribute 'find'", type_label(x)))
  x
}

# `text` before and after the first or last `mark`. The mark is absent if the
# result has one element.
url_cut <- function(text, mark, last = FALSE) {
  hits <- gregexpr(mark, text, fixed = TRUE)[[1L]]
  if (hits[[1L]] < 0L) return(text)
  hit <- if (last) hits[[length(hits)]] else hits[[1L]]
  c(substr(text, 1L, hit - 1L), substring(text, hit + nchar(mark)))
}

url_check_netloc <- function(netloc) {
  has <- vapply(c("[", "]"), grepl, logical(1), x = netloc, fixed = TRUE)
  invalid <- function() py_raise("ValueError", "Invalid IPv6 URL")
  if (has[[1L]] != has[[2L]]) invalid()
  if (has[[1L]]) {
    host <- sub("^.*@", "", netloc)
    if (!grepl("^\\[[^]]*\\](:.*)?$", host)) invalid()
    address <- sub("^\\[([^]]*)\\].*$", "\\1", host)
    if (grepl("^[vV]", address)) {
      if (!grepl("^[vV][a-fA-F0-9]+\\..+$", address)) py_raise("ValueError", "IPvFuture address is invalid")
    } else if (grepl("^[0-9]{1,3}(\\.[0-9]{1,3}){3}$", address)) {
      py_raise("ValueError", "An IPv4 address cannot be in brackets")
    } else if (!is_ipv6(address)) {
      py_raise("ValueError", sprintf("%s does not appear to be an IPv4 or IPv6 address", py_repr(address)))
    }
  }
  if (grepl("[^\\x01-\\x7f]", netloc, perl = TRUE)) {
    plain <- gsub("[@:#?]", "", netloc)
    folded <- py_stdlib("unicodedata")$normalize("NFKC", plain)
    if (folded != plain && grepl("[/?#@:]", folded)) {
      py_raise("ValueError", sprintf("netloc '%s' contains invalid characters under NFKC normalization", netloc))
    }
  }
}

is_ipv6 <- function(address) {
  address <- sub("%[^%]+$", "", address)
  if (grepl("^.*:[0-9]{1,3}(\\.[0-9]{1,3}){3}$", address)) {
    octets <- as.integer(strsplit(sub("^.*:", "", address), ".", fixed = TRUE)[[1L]])
    if (any(octets > 255L)) return(FALSE)
    address <- sub("[^:]*$", "0:0", address)
  }
  if (!grepl("^[0-9a-fA-F:]+$", address)) return(FALSE)
  halves <- strsplit(paste0(address, " "), "::", fixed = TRUE)[[1L]]
  if (length(halves) > 2L) return(FALSE)
  groups <- lapply(trimws(halves), function(half) if (nzchar(half)) strsplit(paste0(half, " "), ":", fixed = TRUE)[[1L]])
  size <- length(unlist(groups))
  all(grepl("^[0-9a-fA-F]{1,4} ?$", unlist(groups))) && if (length(halves) == 2L) size <= 7L else size == 8L
}

# The five parts of a URL. `NULL` marks a part whose delimiter is absent.
url_split <- function(url, scheme = NULL, allow_fragments = TRUE) {
  clean <- function(x) gsub("[\t\r\n]", "", x)
  url <- clean(sub("^[\\x01-\\x20]+", "", url, perl = TRUE))
  if (!is.null(scheme)) scheme <- clean(gsub("^[\\x01-\\x20]+|[\\x01-\\x20]+$", "", scheme, perl = TRUE))
  parts <- list(scheme = scheme, netloc = NULL, path = NULL, query = NULL, fragment = NULL)
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*:", url)) {
    cut <- url_cut(url, ":")
    parts["scheme"] <- tolower(cut[[1L]])
    url <- cut[[2L]]
  }
  if (startsWith(url, "//")) {
    netloc <- sub("[/?#].*$", "", substring(url, 3L))
    url <- substring(url, nchar(netloc) + 3L)
    url_check_netloc(netloc)
    parts["netloc"] <- netloc
  }
  if (py_bool(allow_fragments)) {
    cut <- url_cut(url, "#")
    if (length(cut) == 2L) parts["fragment"] <- cut[[2L]]
    url <- cut[[1L]]
  }
  cut <- url_cut(url, "?")
  if (length(cut) == 2L) parts["query"] <- cut[[2L]]
  parts["path"] <- cut[[1L]]
  parts
}

url_unsplit <- function(scheme, netloc, url, query, fragment) {
  if (!is.null(netloc)) {
    if (nzchar(url) && !startsWith(url, "/")) url <- paste0("/", url)
    url <- paste0("//", netloc, url)
  } else if (startsWith(url, "//")) {
    url <- paste0("//", url)
  }
  if (!is.null(scheme) && nzchar(scheme)) url <- paste0(scheme, ":", url)
  if (!is.null(query)) url <- paste0(url, "?", query)
  if (!is.null(fragment)) url <- paste0(url, "#", fragment)
  url
}

# As `url_unsplit()`, from text in which an absent part is empty.
url_unsplit_text <- function(scheme, netloc, url, query, fragment) {
  given <- function(x) if (nzchar(x)) x
  if (!nzchar(netloc)) {
    rooted <- !nzchar(url) || startsWith(url, "/")
    netloc <- if (nzchar(scheme) && scheme %in% url_netloc_schemes && rooted) ""
  }
  url_unsplit(given(scheme), netloc, url, given(query), given(fragment))
}

url_join <- function(base, url, allow_fragments = TRUE) {
  if (!py_bool(base)) return(url)
  if (!py_bool(url)) return(base)
  url <- url_text(url)
  from <- url_split(url_text(base), NULL, allow_fragments)
  to <- url_split(url, from$scheme, allow_fragments)
  scheme <- to$scheme
  has_scheme <- !is.null(scheme) && nzchar(scheme)
  if (!identical(scheme, from$scheme) || (has_scheme && !scheme %in% url_relative_schemes)) return(url)
  netloc <- to$netloc
  if (!has_scheme || scheme %in% url_netloc_schemes) {
    if (!is.null(netloc) && nzchar(netloc)) return(url_unsplit(scheme, netloc, to$path, to$query, to$fragment))
    netloc <- from$netloc
  }
  if (!nzchar(to$path)) {
    query <- to$query
    fragment <- to$fragment
    if (is.null(query)) {
      query <- from$query
      if (is.null(fragment)) fragment <- from$fragment
    }
    return(url_unsplit(scheme, netloc, from$path, query, fragment))
  }
  segments_of <- function(path) str_pieces(path, "/")
  if (startsWith(to$path, "/")) {
    segments <- segments_of(to$path)
  } else {
    base_segments <- segments_of(from$path)
    if (nzchar(base_segments[[length(base_segments)]])) base_segments <- base_segments[-length(base_segments)]
    segments <- c(base_segments, segments_of(to$path))
    ends <- seq_along(segments) %in% c(1L, length(segments))
    segments <- segments[ends | nzchar(segments)]
  }
  resolved <- character()
  for (segment in segments) {
    if (segment == "..") resolved <- resolved[-length(resolved)] else if (segment != ".") resolved <- c(resolved, segment)
  }
  if (segments[[length(segments)]] %in% c(".", "..")) resolved <- c(resolved, "")
  path <- paste(resolved, collapse = "/")
  url_unsplit(scheme, netloc, if (nzchar(path)) path else "/", to$query, to$fragment)
}

# All pieces of `text`, also the empty ones at the end.
str_pieces <- function(text, mark) {
  pieces <- strsplit(paste0(text, mark), mark, fixed = TRUE)[[1L]]
  if (length(pieces) == 0L) "" else pieces
}

url_quote_bytes <- function(bytes, safe = "/") {
  if (!is.null(raw_safe <- bytes_of(safe))) safe <- rawToChar(raw_safe[raw_safe < as.raw(128L) & raw_safe > as.raw(0L)])
  keep <- c(charToRaw(paste0(c(letters, LETTERS, 0:9, "_.-~"), collapse = "")), charToRaw(data_of(safe)))
  keep <- keep[keep < as.raw(128L)]
  shown <- sprintf("%%%02X", as.integer(bytes))
  plain <- bytes %in% keep
  shown[plain] <- rawToChar(bytes[plain], multiple = TRUE)
  paste(shown, collapse = "")
}

url_quote <- function(string, safe = "/", encoding = NULL, errors = NULL) {
  bytes <- bytes_of(string)
  if (!is.null(bytes)) {
    if (!is.null(encoding)) py_raise("TypeError", "quote() doesn't support 'encoding' for bytes")
    if (!is.null(errors)) py_raise("TypeError", "quote() doesn't support 'errors' for bytes")
    return(url_quote_bytes(bytes, safe))
  }
  if (!is.character(data_of(string))) py_raise("TypeError", "quote_from_bytes() expected bytes")
  if (!nzchar(data_of(string))) return(string)
  bytes <- str_encode(
    data_of(string), if (is.null(encoding)) "utf-8" else encoding, if (is.null(errors)) "strict" else errors
  )
  url_quote_bytes(bytes, safe)
}

url_quote_plus <- function(string, safe = "", encoding = NULL, errors = NULL) {
  plain <- if (is.null(bytes_of(safe))) paste0(data_of(safe), " ") else c(bytes_of(safe), charToRaw(" "))
  gsub(" ", "+", url_quote(string, plain, encoding, errors), fixed = TRUE)
}

url_unquote_bytes <- function(string) {
  bytes <- bytes_of(string)
  if (is.null(bytes)) bytes <- charToRaw(enc2utf8(data_of(string)))
  hex <- match(tolower(rawToChar(bytes, multiple = TRUE)), c(0:9, letters[1:6])) - 1L
  start <- which(bytes == charToRaw("%"))
  start <- start[start + 2L <= length(bytes)]
  start <- start[!is.na(hex[start + 1L]) & !is.na(hex[start + 2L])]
  if (length(start) == 0L) return(bytes)
  bytes[start] <- as.raw(16L * hex[start + 1L] + hex[start + 2L])
  bytes[-c(start + 1L, start + 2L)]
}

url_unquote <- function(string, encoding = "utf-8", errors = "replace") {
  if (is.null(encoding)) encoding <- "utf-8"
  if (is.null(errors)) errors <- "replace"
  if (!is.null(bytes_of(string))) return(bytes_decode(url_unquote_bytes(string), encoding, errors))
  text <- url_text(string)
  if (!grepl("%", text, fixed = TRUE)) return(text)
  # Characters outside ASCII are not part of the encoded text.
  hits <- gregexpr("[\\x01-\\x7f]+", text, perl = TRUE)
  regmatches(text, hits) <- lapply(regmatches(text, hits), vapply, function(part) {
    bytes_decode(url_unquote_bytes(part), encoding, errors)
  }, "", USE.NAMES = FALSE)
  text
}

url_unquote_plus <- function(string, encoding = "utf-8", errors = "replace") {
  url_unquote(gsub("+", " ", url_text(string), fixed = TRUE), encoding, errors)
}

url_parse_qsl <- function(qs, keep_blank_values = FALSE, strict_parsing = FALSE, encoding = "utf-8",
                          errors = "replace", max_num_fields = NULL, separator = "&") {
  separator <- url_text(separator, "a separator")
  if (!nzchar(separator)) py_raise("ValueError", "Separator must be of type string or bytes.")
  qs <- url_text(qs, "a query string")
  if (!nzchar(qs)) return(list())
  fields <- str_pieces(qs, separator)
  if (!is.null(max_num_fields) && max_num_fields < length(fields)) {
    py_raise("ValueError", "Max number of fields exceeded")
  }
  strict <- py_bool(strict_parsing)
  pairs <- lapply(fields, function(field) {
    if (!nzchar(field) && !strict) return(NULL)
    cut <- url_cut(field, "=")
    if (length(cut) == 1L) {
      if (strict) py_raise("ValueError", paste0("bad query field: ", py_repr(field)))
      cut <- c(cut, "")
    }
    if (nzchar(cut[[2L]]) || py_bool(keep_blank_values)) lapply(cut, url_unquote_plus, encoding, errors)
  })
  Filter(Negate(is.null), pairs)
}

url_encode <- function(query, doseq = FALSE, safe = "", encoding = NULL, errors = NULL, quote_via = url_quote_plus) {
  not_pairs <- function(...) py_raise("TypeError", "not a valid non-string sequence or mapping object")
  items <- py_getattr_default(query, "items", NULL)
  pairs <- if (!is.null(items)) py_collect(items()) else py_try(py_collect(query), list(TypeError = not_pairs))
  if (is.null(items) && length(pairs) > 0L && !inherits(data_of(pairs[[1L]]), "pyrt_tuple")) not_pairs()
  quoted <- function(x) {
    if (!is.null(bytes_of(x))) return(quote_via(x, safe))
    quote_via(if (is.character(data_of(x))) x else py_str(x), safe, encoding, errors)
  }
  is_sequence <- function(x) {
    if (is.character(data_of(x)) || !is.null(bytes_of(x))) return(FALSE)
    py_try({
      py_len(x)
      TRUE
    }, handlers = list(TypeError = function(e) FALSE))
  }
  out <- lapply(pairs, function(pair) {
    pair <- py_collect(pair)
    if (length(pair) != 2L) py_raise("ValueError", "not enough values to unpack (expected 2)")
    values <- if (py_bool(doseq) && is_sequence(pair[[2L]])) py_collect(pair[[2L]]) else pair[2L]
    key <- quoted(pair[[1L]])
    vapply(values, function(value) paste0(key, "=", quoted(value)), "")
  })
  paste(unlist(out), collapse = "&")
}

url_result_classes <- function() {
  user <- function(self) {
    cut <- url_cut(py_getattr(self, "netloc"), "@", last = TRUE)
    if (length(cut) == 1L) return(NULL)
    url_cut(cut[[1L]], ":")
  }
  host <- function(self) {
    info <- sub("^.*@", "", py_getattr(self, "netloc"))
    if (!grepl("[", info, fixed = TRUE)) return(url_cut(info, ":"))
    cut <- url_cut(url_cut(info, "[")[[2L]], "]")
    port <- url_cut(cut[[length(cut)]], ":")
    c(cut[[1L]], if (length(port) == 2L) port[[2L]])
  }
  members <- list(
    username = py_property(function(self) {
      info <- user(self)
      if (is.null(info)) py_none() else info[[1L]]
    }),
    password = py_property(function(self) {
      info <- user(self)
      if (length(info) < 2L) py_none() else info[[2L]]
    }),
    hostname = py_property(function(self) {
      name <- host(self)[[1L]]
      if (!nzchar(name)) return(py_none())
      zone <- url_cut(name, "%")
      if (length(zone) == 1L) tolower(name) else paste0(tolower(zone[[1L]]), "%", zone[[2L]])
    }),
    port = py_property(function(self) {
      info <- host(self)
      if (length(info) < 2L || !nzchar(info[[2L]])) return(py_none())
      if (!grepl("^[0-9]+$", info[[2L]])) {
        py_raise("ValueError", paste0("Port could not be cast to integer value as ", py_repr(info[[2L]])))
      }
      port <- as.numeric(info[[2L]])
      if (port > 65535) py_raise("ValueError", "Port out of range 0-65535")
      as.integer(port)
    }),
    encode = function(self, encoding = "ascii", errors = "strict") refuse_unsupported("bytes as a URL")
  )
  define <- function(name, fields, geturl, members = list()) {
    py_class(name, list(make_namedtuple(name, fields)), c(list(geturl = geturl), members))
  }
  list(
    DefragResult = define("DefragResult", c("url", "fragment"), function(self) {
      parts <- py_collect(self)
      if (nzchar(parts[[2L]])) paste0(parts[[1L]], "#", parts[[2L]]) else parts[[1L]]
    }),
    SplitResult = define(
      "SplitResult", c("scheme", "netloc", "path", "query", "fragment"), function(self) url_from_parts(self), members
    ),
    ParseResult = define(
      "ParseResult", c("scheme", "netloc", "path", "params", "query", "fragment"),
      function(self) url_from_parts(self), members
    )
  )
}

# The URL of five or six parts, the latter with `params`.
url_from_parts <- function(components, size = NULL) {
  parts <- lapply(py_collect(components), url_text)
  if (!is.null(size) && length(parts) != size) {
    py_raise("ValueError", sprintf(
      "%s values to unpack (expected %d, got %d)", if (length(parts) < size) "not enough" else "too many", size, length(parts)
    ))
  }
  if (length(parts) == 6L) {
    if (nzchar(parts[[4L]])) parts[[3L]] <- paste0(parts[[3L]], ";", parts[[4L]])
    parts <- parts[-4L]
  }
  do.call(url_unsplit_text, parts)
}

build_urllib_module <- function() {
  classes <- url_result_classes()
  text_or_empty <- function(x) if (is.null(x)) "" else x
  urlsplit <- function(url, scheme = "", allow_fragments = TRUE) {
    parts <- url_split(url_text(url), url_text(scheme), allow_fragments)
    do.call(classes$SplitResult, unname(lapply(parts, text_or_empty)))
  }
  urlparse <- function(url, scheme = "", allow_fragments = TRUE) {
    parts <- lapply(url_split(url_text(url), url_text(scheme), allow_fragments), text_or_empty)
    path <- parts$path
    params <- ""
    if (parts$scheme %in% url_params_schemes) {
      cut <- regexpr(if (grepl("/", path, fixed = TRUE)) "^.*/[^;]*\\K;" else ";", path, perl = TRUE)[[1L]]
      if (cut > 0L) {
        params <- substring(path, cut + 1L)
        path <- substr(path, 1L, cut - 1L)
      }
    }
    classes$ParseResult(parts$scheme, parts$netloc, path, params, parts$query, parts$fragment)
  }
  parse <- do.call(make_mod_env, c(classes, list(
    urlsplit = urlsplit,
    urlparse = urlparse,
    urlunsplit = function(components) url_from_parts(components, 5L),
    urlunparse = function(components) url_from_parts(components, 6L),
    urljoin = url_join,
    urldefrag = function(url) {
      url <- url_text(url)
      if (!grepl("#", url, fixed = TRUE)) return(classes$DefragResult(url, ""))
      parts <- url_split(url)
      classes$DefragResult(
        url_unsplit(parts$scheme, parts$netloc, parts$path, parts$query, NULL), text_or_empty(parts$fragment)
      )
    },
    quote = url_quote,
    quote_plus = url_quote_plus,
    quote_from_bytes = function(bs, safe = "/") {
      if (is.null(bytes_of(bs))) py_raise("TypeError", "quote_from_bytes() expected bytes")
      url_quote_bytes(bytes_of(bs), safe)
    },
    unquote = url_unquote,
    unquote_plus = url_unquote_plus,
    unquote_to_bytes = url_unquote_bytes,
    urlencode = url_encode,
    parse_qsl = function(...) py_list(lapply(url_parse_qsl(...), py_tuple)),
    parse_qs = function(...) {
      out <- py_dict()
      for (pair in url_parse_qsl(...)) out$setdefault(pair[[1L]], py_list())$append(pair[[2L]])
      out
    },
    uses_relative = py_list(as.list(url_relative_schemes)),
    uses_netloc = py_list(as.list(url_netloc_schemes)),
    uses_params = py_list(as.list(url_params_schemes))
  )))
  assign("__name__", "urllib.parse", envir = parse)
  add_converted_part(parse, "_pyrt_urlsplit", c(
    "to_bytes", "_to_bytes", "unwrap", "splittype", "_splittype", "splithost", "_splithost",
    "splituser", "_splituser", "splitpasswd", "_splitpasswd", "splitport", "_splitport", "splitnport",
    "_splitnport", "splitquery", "_splitquery", "splittag", "_splittag", "splitattr", "_splitattr",
    "splitvalue", "_splitvalue"
  ))
  make_mod_env(parse = parse)
}
