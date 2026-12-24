# Text encodings: `str.encode()`, `bytes.decode()` and the text files of
# `open()`. An R string cannot hold a NUL character, so bytes that decode to one
# are refused.

codec_names <- c(
  utf8 = "utf-8", u8 = "utf-8", cp65001 = "utf-8", utf8sig = "utf-8-sig",
  ascii = "ascii", usascii = "ascii", "646" = "ascii",
  latin1 = "latin-1", iso88591 = "latin-1", latin = "latin-1", l1 = "latin-1", "88591" = "latin-1",
  utf16 = "utf-16", utf16le = "utf-16-le", utf16be = "utf-16-be"
)

# Codecs of CPython that `pyrt` does not have.
other_codecs <- paste0(
  "^(utf_?(7|32)|cp?[0-9]+|iso|latin|koi8|mac|big5|gb|hz|euc|shift|johab|kz|ptcp|tis|hp|",
  "windows|mbcs|oem|idna|punycode|rot|base64|hex|bz2|zip|zlib|uu|quopri|raw_unicode|unicode|undefined)"
)

norm_codec <- function(encoding) {
  key <- gsub("[^a-z0-9]", "", tolower(encoding))
  if (key %in% names(codec_names)) return(codec_names[[key]])
  if (grepl(other_codecs, gsub("[^a-z0-9]+", "_", tolower(encoding)))) {
    refuse_unsupported(sprintf("the encoding %s", py_repr(encoding)))
  }
  py_raise("LookupError", sprintf("unknown encoding: %s", encoding))
}

codec_boms <- list("utf-8" = as.raw(c(0xef, 0xbb, 0xbf)), "le" = as.raw(c(0xff, 0xfe)), "be" = as.raw(c(0xfe, 0xff)))

starts_with_bytes <- function(x, prefix) {
  length(x) >= length(prefix) && identical(x[seq_along(prefix)], prefix)
}

# The codec that reads the bytes after a byte order mark, and the mark's size.
codec_without_bom <- function(x, codec) {
  if (codec == "utf-8-sig") {
    return(list(codec = "utf-8", skip = if (starts_with_bytes(x, codec_boms[["utf-8"]])) 3L else 0L))
  }
  if (codec == "utf-16") {
    if (starts_with_bytes(x, codec_boms$le)) return(list(codec = "utf-16-le", skip = 2L))
    if (starts_with_bytes(x, codec_boms$be)) return(list(codec = "utf-16-be", skip = 2L))
    return(list(codec = "utf-16-le", skip = 0L))
  }
  list(codec = codec, skip = 0L)
}

bytes_decode <- function(x, encoding = "utf-8", errors = "strict") {
  codec <- norm_codec(encoding)
  start <- codec_without_bom(x, codec)
  if (start$skip > 0L) x <- x[-seq_len(start$skip)]
  if (length(x) == 0L) return("")
  switch(start$codec,
    "utf-8" = utf8_decode(x, errors),
    "ascii" = ascii_decode(x, errors),
    "latin-1" = {
      refuse_nul(x)
      intToUtf8(as.integer(x))
    },
    utf16_decode(x, start$codec, errors)
  )
}

refuse_nul <- function(x) {
  if (any(x == as.raw(0L))) refuse_unsupported("a NUL character in a str")
}

utf8_string <- function(x) {
  refuse_nul(x)
  out <- rawToChar(x)
  Encoding(out) <- "UTF-8"
  out
}

decode_failure <- function(codec, x, bad) {
  where <- if (bad$size == 1L) {
    sprintf("byte 0x%s in position %d", format(x[[bad$start]]), bad$start - 1L)
  } else {
    sprintf("bytes in position %d-%d", bad$start - 1L, bad$start + bad$size - 2L)
  }
  py_raise("UnicodeDecodeError", sprintf("'%s' codec can't decode %s: %s", codec, where, bad$reason))
}

# What an error handler puts in place of undecodable bytes.
decode_replacement <- function(errors, bytes) {
  switch(errors,
    ignore = "",
    replace = "\ufffd",
    backslashreplace = paste0("\\x", format(bytes), collapse = ""),
    surrogateescape = , surrogatepass = refuse_unsupported(sprintf("the error handler '%s' for these bytes", errors)),
    py_raise("LookupError", sprintf("unknown error handler name '%s'", errors))
  )
}

ascii_decode <- function(x, errors) {
  bad <- which(x > as.raw(127L))
  if (length(bad) == 0L) return(utf8_string(x))
  if (errors == "strict") {
    decode_failure("ascii", x, list(start = bad[[1L]], size = 1L, reason = "ordinal not in range(128)"))
  }
  refuse_nul(x)
  chars <- rep("", length(x))
  chars[-bad] <- rawToChar(x[-bad], multiple = TRUE)
  chars[bad] <- vapply(bad, function(i) decode_replacement(errors, x[[i]]), character(1))
  paste(chars, collapse = "")
}

utf8_decode <- function(x, errors) {
  refuse_nul(x)
  text <- utf8_string(x)
  if (validUTF8(text)) return(text)
  pieces <- list()
  from <- 1L
  while (!is.null(bad <- utf8_first_error(x, from))) {
    if (errors == "strict") decode_failure("utf-8", x, bad)
    bytes <- x[bad$start + seq_len(bad$size) - 1L]
    pieces <- c(pieces, list(x[seq_len(bad$start - from) + from - 1L], charToRaw(decode_replacement(errors, bytes))))
    from <- bad$start + bad$size
  }
  utf8_string(joined_bytes(c(pieces, list(x[seq_len(length(x) - from + 1L) + from - 1L]))))
}

# First run of bytes from position `from` that is not UTF-8, as CPython reports
# it, or `NULL`.
utf8_first_error <- function(x, from) {
  n <- length(x)
  leads <- which(x > as.raw(127L))
  leads <- leads[leads >= from]
  i <- from
  for (lead in leads) {
    if (lead < i) next
    byte <- as.integer(x[[lead]])
    size <- if (byte < 0xc2L || byte > 0xf4L) 0L else if (byte < 0xe0L) 2L else if (byte < 0xf0L) 3L else 4L
    if (size == 0L) return(list(start = lead, size = 1L, reason = "invalid start byte"))
    for (k in seq_len(size - 1L)) {
      if (lead + k > n) return(list(start = lead, size = k, reason = "unexpected end of data"))
      next_byte <- as.integer(x[[lead + k]])
      low <- if (k == 1L && byte == 0xe0L) 0xa0L else if (k == 1L && byte == 0xf0L) 0x90L else 0x80L
      high <- if (k == 1L && byte == 0xedL) 0x9fL else if (k == 1L && byte == 0xf4L) 0x8fL else 0xbfL
      if (next_byte < low || next_byte > high) {
        return(list(start = lead, size = k, reason = "invalid continuation byte"))
      }
    }
    i <- lead + size
  }
  NULL
}

utf16_decode <- function(x, codec, errors) {
  n <- length(x)
  whole <- n - n %% 2L
  high <- as.integer(x[seq_len(whole %/% 2L) * 2L - (codec == "utf-16-be")])
  low <- as.integer(x[seq_len(whole %/% 2L) * 2L - (codec == "utf-16-le")])
  units <- high * 256L + low
  if (any(units == 0L)) refuse_unsupported("a NUL character in a str")
  is_lead <- units >= 0xd800L & units < 0xdc00L
  is_trail <- units >= 0xdc00L & units < 0xe000L
  bad <- n != whole || any(c(is_lead, FALSE) != c(FALSE, is_trail))
  if (bad) {
    if (errors != "strict") refuse_unsupported(sprintf("the error handler '%s' for %s", errors, codec))
    py_raise("UnicodeDecodeError", sprintf("'%s' codec can't decode the given bytes", codec))
  }
  points <- units
  leads <- which(is_lead)
  points[leads] <- 0x10000L + (units[leads] - 0xd800L) * 1024L + units[leads + 1L] - 0xdc00L
  intToUtf8(points[!is_trail])
}

str_encode <- function(s, encoding = "utf-8", errors = "strict") {
  s <- enc2utf8(s)
  codec <- norm_codec(encoding)
  switch(codec,
    "utf-8" = charToRaw(s),
    "utf-8-sig" = c(codec_boms[["utf-8"]], charToRaw(s)),
    "utf-16" = c(codec_boms$le, utf16_encode(s, "utf-16-le")),
    "utf-16-le" = , "utf-16-be" = utf16_encode(s, codec),
    ascii = narrow_encode(s, codec, 127L, errors),
    "latin-1" = narrow_encode(s, codec, 255L, errors)
  )
}

utf16_encode <- function(s, codec) {
  points <- utf8ToInt(s)
  units <- unlist(lapply(points, function(p) {
    if (p < 0x10000L) p else c(0xd800L + (p - 0x10000L) %/% 1024L, 0xdc00L + (p - 0x10000L) %% 1024L)
  }))
  if (is.null(units)) return(raw())
  bytes <- rbind(units %% 256L, units %/% 256L)
  as.raw(if (codec == "utf-16-be") bytes[2:1, ] else bytes)
}

# One byte for each character up to `limit`.
narrow_encode <- function(s, codec, limit, errors) {
  points <- utf8ToInt(s)
  bad <- which(points > limit)
  if (length(bad) == 0L) return(as.raw(points))
  if (errors %in% c("strict", "surrogateescape", "surrogatepass")) {
    first <- bad[[1L]]
    last <- first + sum(cumprod(points[seq.int(first, length(points))] > limit)) - 1L
    where <- if (last > first) {
      sprintf("characters in position %d-%d", first - 1L, last - 1L)
    } else {
      sprintf("character '%s' in position %d", escape_code_point(points[[first]]), first - 1L)
    }
    py_raise("UnicodeEncodeError", sprintf(
      "'%s' codec can't encode %s: ordinal not in range(%d)", codec, where, limit + 1L
    ))
  }
  replace <- switch(errors,
    ignore = function(p) "",
    replace = function(p) "?",
    backslashreplace = escape_code_point,
    xmlcharrefreplace = function(p) sprintf("&#%d;", p),
    py_raise("LookupError", sprintf("unknown error handler name '%s'", errors))
  )
  joined_bytes(lapply(points, function(p) if (p > limit) charToRaw(replace(p)) else as.raw(p)))
}

escape_code_point <- function(point) {
  if (point < 256L) return(sprintf("\\x%02x", point))
  sprintf(if (point < 65536L) "\\u%04x" else "\\U%08x", point)
}
