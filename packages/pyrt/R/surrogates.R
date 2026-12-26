# An R string cannot hold two kinds of characters that a Python `str` can: the
# NUL character, and surrogates, the code points from 0xD800 to 0xDFFF, which
# Python uses for example for bytes that are not text in a file name. `pyrt`
# keeps each as a private character: U+10D7FF for the NUL, and for a surrogate
# the character that is 0x100000 higher. It refuses text that has these private
# characters itself.

held_nul <- "\U{10d7ff}"
held_range <- c(0x10d7ffL, 0x10dfffL)
held_nul_bytes <- as.raw(c(0xf4, 0x8d, 0x9f, 0xbf))

is_surrogate <- function(points) points >= 0xd800L & points <= 0xdfffL

has_held <- function(s) .Call(ffi_has_held, as.character(s))

has_nul <- function(s) grepl(held_nul, s, fixed = TRUE)

# The code points of a string, as Python sees them.
text_points <- function(s) {
  points <- utf8ToInt(enc2utf8(s))
  held <- points >= held_range[[1L]] & points <= held_range[[2L]]
  if (any(held)) points[held] <- held_point(points[held])
  points
}

held_point <- function(points) ifelse(points == held_range[[1L]], 0L, points - 0x100000L)

# The string with the given code points, or a string for each of them.
points_text <- function(points, multiple = FALSE) {
  if (any(points >= held_range[[1L]] & points <= held_range[[2L]])) refuse_held()
  lone <- is_surrogate(points)
  if (any(lone)) points[lone] <- points[lone] + 0x100000L
  points[points == 0L] <- held_range[[1L]]
  intToUtf8(points, multiple = multiple)
}

refuse_held <- function() {
  refuse_unsupported("the private characters U+10D7FF to U+10DFFF, which stand for NUL and surrogates")
}

# The UTF-8 bytes `x` with the private character for each NUL, and the reverse.
hold_nuls <- function(x) {
  nuls <- x == as.raw(0L)
  if (!any(nuls)) return(x)
  times <- ifelse(nuls, 4L, 1L)
  out <- rep.int(x, times)
  out[rep.int(nuls, times)] <- held_nul_bytes
  out
}

release_nuls <- function(x) {
  starts <- grepRaw(held_nul_bytes, x, fixed = TRUE, all = TRUE)
  if (length(starts) == 0L) return(x)
  x[starts] <- as.raw(0L)
  x[-c(outer(1:3, starts, `+`))]
}

# Text that sorts by its bytes as Python sorts it: the text itself, or its bytes
# in hexadecimal digits.
sort_key <- function(texts) {
  texts <- enc2utf8(texts)
  if (!any(has_held(texts))) return(texts)
  texts <- gsub("\\xf4\\x8d([\\xa0-\\xbf])", "\xed\\1", texts, useBytes = TRUE, perl = TRUE)
  vapply(texts, function(text) paste(release_nuls(charToRaw(text)), collapse = ""), "", USE.NAMES = FALSE)
}
