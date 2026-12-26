# Text encodings: `str.encode()`, `bytes.decode()` and the text files of
# `open()`.

codec_names <- c(
  utf8 = "utf-8", u8 = "utf-8", cp65001 = "utf-8", utf8sig = "utf-8-sig",
  ascii = "ascii", usascii = "ascii", "646" = "ascii",
  latin1 = "latin-1", iso88591 = "latin-1", latin = "latin-1", l1 = "latin-1", "88591" = "latin-1",
  utf16 = "utf-16", utf16le = "utf-16-le", utf16be = "utf-16-be",
  cp437 = "cp437", "437" = "cp437", ibm437 = "cp437", cp1252 = "cp1252", "1252" = "cp1252", windows1252 = "cp1252",
  punycode = "punycode", idna = "idna", unicodeescape = "unicode-escape", rawunicodeescape = "raw-unicode-escape"
)

# Codecs of CPython that `pyrt` does not have.
other_codecs <- paste0(
  "^(utf_?(7|32)|cp?[0-9]+|iso|latin|koi8|mac|big5|gb|hz|euc|shift|johab|kz|ptcp|tis|hp|",
  "windows|mbcs|oem|rot|base64|hex|bz2|zip|zlib|uu|quopri|undefined)"
)

norm_codec <- function(encoding) {
  codec <- known_codec(encoding)
  if (identical(codec, "idna")) refuse_unsupported("the encoding 'idna' for a file")
  if (!is.null(codec)) return(codec)
  if (!is.null(registered_codec(encoding))) refuse_unsupported(sprintf("the encoding %s for a file", py_repr(encoding)))
  unknown_codec(encoding)
}

known_codec <- function(encoding) {
  key <- gsub("[^a-z0-9]", "", tolower(encoding))
  if (key %in% names(codec_names)) codec_names[[key]]
}

unknown_codec <- function(encoding) {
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
  codec <- known_codec(encoding)
  if (is.null(codec)) return(registered_convert(encoding, "decode", x, errors))
  if (codec == "punycode") return(punycode_decode(x, errors))
  if (codec == "idna") return(rawToChar(idna_ascii(rawToChar(x), "decode")))
  start <- codec_without_bom(x, codec)
  if (start$skip > 0L) x <- x[-seq_len(start$skip)]
  if (length(x) == 0L) return("")
  switch(start$codec,
    "utf-8" = utf8_decode(x, errors),
    "ascii" = ascii_decode(x, errors),
    "latin-1" = points_text(as.integer(x)),
    cp437 = , cp1252 = code_page_decode(x, start$codec, errors),
    "unicode-escape" = , "raw-unicode-escape" = escape_decode(x, start$codec, errors),
    utf16_decode(x, start$codec, errors)
  )
}

utf8_string <- function(x) {
  out <- rawToChar(x[x != as.raw(0L)])
  Encoding(out) <- "UTF-8"
  if (has_held(out)) refuse_held()
  if (length(x) == nchar(out, "bytes")) return(out)
  out <- rawToChar(hold_nuls(x))
  Encoding(out) <- "UTF-8"
  out
}

decode_failure <- function(codec, x, bad) {
  where <- if (bad$size == 1L && bad$start <= length(x)) {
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
    surrogateescape = points_text(0xdc00L + as.integer(bytes)),
    py_raise("LookupError", sprintf("unknown error handler name '%s'", errors))
  )
}

ascii_decode <- function(x, errors) {
  bad <- which(x > as.raw(127L))
  if (length(bad) == 0L) return(utf8_string(x))
  if (errors %in% c("strict", "surrogatepass")) {
    decode_failure("ascii", x, list(start = bad[[1L]], size = 1L, reason = "ordinal not in range(128)"))
  }
  chars <- rep("", length(x))
  chars[-bad] <- points_text(as.integer(x[-bad]), multiple = TRUE)
  chars[bad] <- vapply(bad, function(i) decode_replacement(errors, x[[i]]), character(1))
  paste(chars, collapse = "")
}

utf8_decode <- function(x, errors) {
  text <- utf8_string(x)
  if (validUTF8(text)) return(text)
  pieces <- list()
  from <- 1L
  while (!is.null(bad <- utf8_first_error(x, from))) {
    lone <- if (errors == "surrogatepass") encoded_surrogate(x, bad$start)
    if (!is.null(lone)) bad$size <- 3L else if (errors %in% c("strict", "surrogatepass")) decode_failure("utf-8", x, bad)
    text <- if (is.null(lone)) decode_replacement(errors, x[bad$start + seq_len(bad$size) - 1L]) else lone
    pieces <- c(pieces, list(utf8_string(x[seq_len(bad$start - from) + from - 1L]), text))
    from <- bad$start + bad$size
  }
  paste(unlist(c(pieces, utf8_string(x[seq_len(length(x) - from + 1L) + from - 1L]))), collapse = "")
}

# The surrogate that the three bytes from position `at` stand for, or `NULL`.
encoded_surrogate <- function(x, at) {
  bytes <- as.integer(x[at + 0:2])
  if (anyNA(bytes) || bytes[[1L]] != 0xedL || bytes[[2L]] < 0xa0L || any(bytes[2:3] %/% 64L != 2L)) return(NULL)
  points_text(0xd000L + (bytes[[2L]] - 0x80L) * 64L + bytes[[3L]] - 0x80L)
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
  is_lead <- units >= 0xd800L & units < 0xdc00L
  is_trail <- units >= 0xdc00L & units < 0xe000L
  bad <- n != whole || any(c(FALSE, is_lead) != c(is_trail, FALSE))
  if (bad) {
    if (errors == "surrogatepass" && n == whole) return(points_text(utf16_points(units, is_lead, is_trail)))
    if (!errors %in% c("strict", "surrogatepass")) refuse_unsupported(sprintf("the error handler '%s' for %s", errors, codec))
    py_raise("UnicodeDecodeError", sprintf("'%s' codec can't decode the given bytes", codec))
  }
  points_text(utf16_points(units, is_lead, is_trail))
}

utf16_points <- function(units, is_lead, is_trail) {
  leads <- which(is_lead & c(is_trail[-1L], FALSE))
  units[leads] <- 0x10000L + (units[leads] - 0xd800L) * 1024L + units[leads + 1L] - 0xdc00L
  if (length(leads) > 0L) units[-(leads + 1L)] else units
}

str_encode <- function(s, encoding = "utf-8", errors = "strict") {
  s <- enc2utf8(s)
  codec <- known_codec(encoding)
  if (is.null(codec)) return(registered_convert(encoding, "encode", s, errors))
  switch(codec,
    punycode = punycode_encode(s),
    idna = idna_ascii(s, "encode"),
    "utf-8" = utf8_encode(s, errors),
    "utf-8-sig" = c(codec_boms[["utf-8"]], utf8_encode(s, errors)),
    "utf-16" = c(codec_boms$le, utf16_encode(s, "utf-16-le", errors, codec)),
    "utf-16-le" = , "utf-16-be" = utf16_encode(s, codec, errors),
    ascii = narrow_encode(s, codec, 0:127, errors),
    "latin-1" = narrow_encode(s, codec, 0:255, errors),
    "unicode-escape" = , "raw-unicode-escape" = escape_encode(s, codec),
    cp437 = , cp1252 = narrow_encode(s, codec, c(0:127, code_pages[[codec]]), errors)
  )
}

# The IDNA codec for the names that need no conversion: letters, digits and other
# ASCII characters. The rest needs tables that only the package `idna` has.
idna_ascii <- function(s, action) {
  if (!text_is_ascii(s) || (action == "decode" && grepl("(^|[.])xn--", s, ignore.case = TRUE))) {
    refuse_unsupported("the encoding 'idna' for characters outside ASCII; the package 'idna' can convert them")
  }
  if (action == "encode" && nzchar(s)) {
    labels <- strsplit(sub("[.]$", "", s), ".", fixed = TRUE)[[1L]]
    if (length(labels) == 0L) labels <- ""
    wrong <- which(nchar(labels) == 0L | nchar(labels) >= 64L)
    if (length(wrong) > 0L) {
      py_raise("UnicodeEncodeError", sprintf(
        "'idna' codec can't encode the name '%s': label %s", s, if (nzchar(labels[[wrong[[1L]]]])) "too long" else "empty"
      ))
    }
  }
  charToRaw(s)
}

# The codecs that write characters the way Python source code does.
escape_encode <- function(s, codec) {
  points <- text_points(s)
  if (length(points) == 0L) return(raw())
  raw_form <- codec == "raw-unicode-escape"
  joined_bytes(lapply(points, function(p) {
    if (p > 0xffffL) return(charToRaw(sprintf("\\U%08x", p)))
    if (p > 0xffL) return(charToRaw(sprintf("\\u%04x", p)))
    if (raw_form) return(as.raw(p))
    short <- match(p, c(92L, 9L, 10L, 13L))
    if (!is.na(short)) return(charToRaw(c("\\\\", "\\t", "\\n", "\\r")[[short]]))
    if (p < 32L || p > 126L) charToRaw(sprintf("\\x%02x", p)) else as.raw(p)
  }))
}

short_escapes <- c("\n" = "", "\\" = "\\", "'" = "'", "\"" = "\"", b = "\b", f = "\f", t = "\t", n = "\n", r = "\r", v = "\v", a = "\a")

escape_decode <- function(x, codec, errors) {
  raw_form <- codec == "raw-unicode-escape"
  slashes <- which(x == as.raw(92L))
  size <- length(x)
  latin <- function(from, to) if (to < from) "" else bytes_decode(x[from:to], "latin-1")
  out <- character()
  from <- 1L
  while (length(slashes <- slashes[slashes >= from]) > 0L) {
    at <- slashes[[1L]]
    out <- c(out, latin(from, at - 1L))
    found <- if (at == size) {
      if (raw_form) list(text = "\\", to = at) else list(reason = "\\ at end of string", to = at)
    } else {
      read_escape(x, at, raw_form)
    }
    if (is.null(found$text)) {
      length <- found$to - at + 1L
      if (errors == "strict") {
        decode_failure(gsub("-", "", codec, fixed = TRUE), x, list(start = at, size = length, reason = found$reason))
      }
      found$text <- decode_replacement(errors, x[at:found$to])
    }
    out <- c(out, found$text)
    from <- found$to + 1L
  }
  paste(enc2utf8(c(out, latin(from, size))), collapse = "")
}

# The escape sequence at position `at`: its text and last position, or why it is
# wrong.
read_escape <- function(x, at, raw_form) {
  kind <- bytes_decode(x[at + 1L], "latin-1")
  width <- switch(kind, u = 4L, U = 8L, x = if (raw_form) 0L else 2L, 0L)
  if (width > 0L) {
    digits <- x[seq_len(min(width, length(x) - at - 1L)) + at + 1L]
    valid <- cumprod(grepl("^[0-9a-fA-F]$", rawToChar(digits, multiple = TRUE), useBytes = TRUE))
    to <- at + 1L + as.integer(sum(valid))
    if (sum(valid) < width) return(list(reason = sprintf("truncated \\%s%s escape", kind, strrep("X", width)), to = to))
    point <- sum(strtoi(rawToChar(digits, multiple = TRUE), 16L) * 16^((width - 1L):0))
    if (point > 0x10ffff) {
      return(list(reason = if (raw_form) "\\Uxxxxxxxx out of range" else "illegal Unicode character", to = to))
    }
  } else if (!raw_form && grepl("^[0-7]$", kind)) {
    digits <- regmatches(kind <- rawToChar(x[seq(at + 1L, min(at + 3L, length(x)))]), regexpr("^[0-7]+", kind, useBytes = TRUE))
    point <- strtoi(digits, 8L)
    to <- at + nchar(digits)
  } else if (!raw_form && kind == "N") {
    refuse_unsupported("names of characters in 'unicode_escape'")
  } else {
    short <- if (!raw_form && kind %in% names(short_escapes)) short_escapes[[kind]]
    return(list(text = if (is.null(short)) paste0("\\", kind) else short, to = at + 1L))
  }
  list(text = points_text(point), to = to)
}

utf8_encode <- function(s, errors) {
  if (!has_held(s)) return(charToRaw(s))
  points <- text_points(s)
  bad <- is_surrogate(points)
  if (!any(bad)) return(release_nuls(charToRaw(s)))
  if (errors == "surrogatepass") {
    encoded <- function(p) as.raw(c(0xedL, 0x80L + (p %/% 64L) %% 64L, 0x80L + p %% 64L))
  } else {
    encoded <- encode_replacement(errors, points, bad, "utf-8", "surrogates not allowed")
  }
  joined_bytes(Map(function(p, bad) if (bad) encoded(p) else release_nuls(charToRaw(points_text(p))), points, bad))
}

# The function that gives the bytes for a character that cannot be encoded. The
# error is about the first run of `bad` characters that `errors` cannot handle.
encode_replacement <- function(errors, points, bad, codec, reason) {
  escaped <- if (errors == "surrogateescape") points >= 0xdc80L & points <= 0xdcffL else FALSE
  if (errors %in% c("strict", "surrogateescape", "surrogatepass") && any(bad & !escaped)) {
    first <- which(bad & !escaped)[[1L]]
    last <- first + sum(cumprod(bad[seq.int(first, length(bad))])) - 1L
    where <- if (last > first) {
      sprintf("characters in position %d-%d", first - 1L, last - 1L)
    } else {
      sprintf("character '%s' in position %d", escaped_code_point(points[[first]]), first - 1L)
    }
    py_raise("UnicodeEncodeError", sprintf("'%s' codec can't encode %s: %s", codec, where, reason))
  }
  switch(errors,
    surrogateescape = function(p) as.raw(p - 0xdc00L),
    ignore = function(p) raw(),
    replace = function(p) charToRaw("?"),
    backslashreplace = function(p) charToRaw(escaped_code_point(p)),
    xmlcharrefreplace = function(p) charToRaw(sprintf("&#%d;", p)),
    py_raise("LookupError", sprintf("unknown error handler name '%s'", errors))
  )
}

utf16_encode <- function(s, codec, errors = "strict", shown = codec) {
  points <- text_points(s)
  if (errors != "surrogatepass" && any(bad <- is_surrogate(points))) {
    if (!errors %in% c("strict", "surrogateescape")) refuse_unsupported(sprintf("the error handler '%s' for %s", errors, shown))
    encode_replacement("strict", points, bad, shown, "surrogates not allowed")
  }
  units <- unlist(lapply(points, function(p) {
    if (p < 0x10000L) p else c(0xd800L + (p - 0x10000L) %/% 1024L, 0xdc00L + (p - 0x10000L) %% 1024L)
  }))
  if (is.null(units)) return(raw())
  bytes <- rbind(units %% 256L, units %/% 256L)
  as.raw(if (codec == "utf-16-be") bytes[2:1, ] else bytes)
}

# What the bytes from 128 stand for in encodings with one byte for each character.
code_pages <- list(
  cp437 = c(
    199L, 252L, 233L, 226L, 228L, 224L, 229L, 231L, 234L, 235L, 232L, 239L, 238L, 236L, 196L, 197L, 201L,
    230L, 198L, 244L, 246L, 242L, 251L, 249L, 255L, 214L, 220L, 162L, 163L, 165L, 8359L, 402L, 225L, 237L,
    243L, 250L, 241L, 209L, 170L, 186L, 191L, 8976L, 172L, 189L, 188L, 161L, 171L, 187L, 9617L, 9618L, 9619L,
    9474L, 9508L, 9569L, 9570L, 9558L, 9557L, 9571L, 9553L, 9559L, 9565L, 9564L, 9563L, 9488L, 9492L, 9524L,
    9516L, 9500L, 9472L, 9532L, 9566L, 9567L, 9562L, 9556L, 9577L, 9574L, 9568L, 9552L, 9580L, 9575L, 9576L,
    9572L, 9573L, 9561L, 9560L, 9554L, 9555L, 9579L, 9578L, 9496L, 9484L, 9608L, 9604L, 9612L, 9616L, 9600L,
    945L, 223L, 915L, 960L, 931L, 963L, 181L, 964L, 934L, 920L, 937L, 948L, 8734L, 966L, 949L, 8745L, 8801L,
    177L, 8805L, 8804L, 8992L, 8993L, 247L, 8776L, 176L, 8729L, 183L, 8730L, 8319L, 178L, 9632L, 160L
  ),
  cp1252 = c(
    8364L, NA, 8218L, 402L, 8222L, 8230L, 8224L, 8225L, 710L, 8240L, 352L, 8249L, 338L, NA, 381L, NA, NA,
    8216L, 8217L, 8220L, 8221L, 8226L, 8211L, 8212L, 732L, 8482L, 353L, 8250L, 339L, NA, 382L, 376L, 160L,
    161L, 162L, 163L, 164L, 165L, 166L, 167L, 168L, 169L, 170L, 171L, 172L, 173L, 174L, 175L, 176L, 177L,
    178L, 179L, 180L, 181L, 182L, 183L, 184L, 185L, 186L, 187L, 188L, 189L, 190L, 191L, 192L, 193L, 194L,
    195L, 196L, 197L, 198L, 199L, 200L, 201L, 202L, 203L, 204L, 205L, 206L, 207L, 208L, 209L, 210L, 211L,
    212L, 213L, 214L, 215L, 216L, 217L, 218L, 219L, 220L, 221L, 222L, 223L, 224L, 225L, 226L, 227L, 228L,
    229L, 230L, 231L, 232L, 233L, 234L, 235L, 236L, 237L, 238L, 239L, 240L, 241L, 242L, 243L, 244L, 245L,
    246L, 247L, 248L, 249L, 250L, 251L, 252L, 253L, 254L, 255L
  )
)

code_page_decode <- function(x, codec, errors) {
  points <- c(0:127, code_pages[[codec]])[as.integer(x) + 1L]
  bad <- which(is.na(points))
  if (length(bad) == 0L) return(points_text(points))
  if (errors == "strict") {
    decode_failure("charmap", x, list(start = bad[[1L]], size = 1L, reason = "character maps to <undefined>"))
  }
  chars <- rep("", length(points))
  chars[-bad] <- points_text(points[-bad], multiple = TRUE)
  chars[bad] <- vapply(bad, function(i) decode_replacement(errors, x[[i]]), character(1))
  paste(chars, collapse = "")
}

# One byte for each character. `page` has the code points of the bytes from 0.
narrow_encode <- function(s, codec, page, errors) {
  points <- text_points(s)
  bytes <- match(points, page) - 1L
  bad <- is.na(bytes)
  if (!any(bad)) return(as.raw(bytes))
  is_page <- codec %in% names(code_pages)
  encoded <- encode_replacement(
    errors, points, bad, if (is_page) "charmap" else codec,
    if (is_page) "character maps to <undefined>" else sprintf("ordinal not in range(%d)", length(page))
  )
  joined_bytes(Map(function(byte, p) if (is.na(byte)) encoded(p) else as.raw(byte), bytes, points))
}
