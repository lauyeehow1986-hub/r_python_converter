# Text encodings: `str.encode()`, `bytes.decode()` and the text files of
# `open()`. An R string cannot hold a NUL character, so bytes that decode to one
# are refused.

codec_names <- c(
  utf8 = "utf-8", u8 = "utf-8", cp65001 = "utf-8", utf8sig = "utf-8-sig",
  ascii = "ascii", usascii = "ascii", "646" = "ascii",
  latin1 = "latin-1", iso88591 = "latin-1", latin = "latin-1", l1 = "latin-1", "88591" = "latin-1",
  utf16 = "utf-16", utf16le = "utf-16-le", utf16be = "utf-16-be",
  cp437 = "cp437", "437" = "cp437", ibm437 = "cp437", cp1252 = "cp1252", "1252" = "cp1252", windows1252 = "cp1252",
  punycode = "punycode", idna = "idna"
)

# Codecs of CPython that `pyrt` does not have.
other_codecs <- paste0(
  "^(utf_?(7|32)|cp?[0-9]+|iso|latin|koi8|mac|big5|gb|hz|euc|shift|johab|kz|ptcp|tis|hp|",
  "windows|mbcs|oem|rot|base64|hex|bz2|zip|zlib|uu|quopri|raw_unicode|unicode|undefined)"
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
    "latin-1" = {
      refuse_nul(x)
      intToUtf8(as.integer(x))
    },
    cp437 = , cp1252 = code_page_decode(x, start$codec, errors),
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
  codec <- known_codec(encoding)
  if (is.null(codec)) return(registered_convert(encoding, "encode", s, errors))
  switch(codec,
    punycode = punycode_encode(s),
    idna = idna_ascii(s, "encode"),
    "utf-8" = charToRaw(s),
    "utf-8-sig" = c(codec_boms[["utf-8"]], charToRaw(s)),
    "utf-16" = c(codec_boms$le, utf16_encode(s, "utf-16-le")),
    "utf-16-le" = , "utf-16-be" = utf16_encode(s, codec),
    ascii = narrow_encode(s, codec, 0:127, errors),
    "latin-1" = narrow_encode(s, codec, 0:255, errors),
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

utf16_encode <- function(s, codec) {
  points <- utf8ToInt(s)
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
  refuse_nul(x)
  points <- c(0:127, code_pages[[codec]])[as.integer(x) + 1L]
  bad <- which(is.na(points))
  if (length(bad) == 0L) return(intToUtf8(points))
  if (errors == "strict") {
    decode_failure("charmap", x, list(start = bad[[1L]], size = 1L, reason = "character maps to <undefined>"))
  }
  chars <- intToUtf8(points, multiple = TRUE)
  chars[bad] <- vapply(bad, function(i) decode_replacement(errors, x[[i]]), character(1))
  paste(chars, collapse = "")
}

# One byte for each character. `page` has the code points of the bytes from 0.
narrow_encode <- function(s, codec, page, errors) {
  points <- utf8ToInt(s)
  bytes <- match(points, page) - 1L
  bad <- which(is.na(bytes))
  if (length(bad) == 0L) return(as.raw(bytes))
  if (errors %in% c("strict", "surrogateescape", "surrogatepass")) {
    first <- bad[[1L]]
    last <- first + sum(cumprod(is.na(bytes[seq.int(first, length(bytes))]))) - 1L
    where <- if (last > first) {
      sprintf("characters in position %d-%d", first - 1L, last - 1L)
    } else {
      sprintf("character '%s' in position %d", escape_code_point(points[[first]]), first - 1L)
    }
    is_page <- codec %in% names(code_pages)
    py_raise("UnicodeEncodeError", sprintf(
      "'%s' codec can't encode %s: %s", if (is_page) "charmap" else codec, where,
      if (is_page) "character maps to <undefined>" else sprintf("ordinal not in range(%d)", length(page))
    ))
  }
  replace <- switch(errors,
    ignore = function(p) "",
    replace = function(p) "?",
    backslashreplace = escape_code_point,
    xmlcharrefreplace = function(p) sprintf("&#%d;", p),
    py_raise("LookupError", sprintf("unknown error handler name '%s'", errors))
  )
  joined_bytes(Map(function(byte, p) if (is.na(byte)) charToRaw(replace(p)) else as.raw(byte), bytes, points))
}

escape_code_point <- function(point) {
  if (point < 256L) return(sprintf("\\x%02x", point))
  sprintf(if (point < 65536L) "\\u%04x" else "\\U%08x", point)
}
