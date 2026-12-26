# Translates the syntax of Python's `re` to that of PCRE. Characters outside
# ASCII are written as themselves, since R only reads `\x{2028}` in a pattern
# with such a character. NUL and surrogates become their private characters.

re_needs_translation <- "\\\\[0xuUZ]|[^\\x01-\\x7f]|\\[\\[[:.=]"
re_tokens <- paste0(
  "(?s)\\\\(?:x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|0[0-7]{0,2}|[1-3][0-7]{2}|.)",
  "|\\(\\?#[^)]*\\)|."
)
re_letter_escapes <- c(n = 10L, t = 9L, r = 13L, f = 12L, v = 11L, a = 7L, b = 8L)

to_pcre <- function(pattern, verbose = FALSE) {
  if (!grepl(re_needs_translation, pattern, perl = TRUE)) return(pattern)
  tokens <- regmatches(pattern, gregexpr(re_tokens, pattern, perl = TRUE))[[1L]]
  n <- length(tokens)
  out <- tokens
  i <- 1L
  while (i <= n) {
    token <- tokens[[i]]
    if (token == "[") {
      end <- re_class_end(tokens, i)
      if (end > n) return(pattern)
      out[[i]] <- re_class(tokens[i:end])
      out[seq_len(end - i) + i] <- ""
      i <- end
    } else if (verbose && token == "#") {
      while (i < n && tokens[[i]] != "\n") i <- i + 1L
    } else if (token == "\\Z") {
      out[[i]] <- "\\z"
    } else if (grepl("^\\\\(?:[xuU0]|[1-3][0-7]{2})", token, perl = TRUE)) {
      out[[i]] <- re_character(re_token_point(token))
    }
    i <- i + 1L
  }
  paste(out, collapse = "")
}

# The position of the `]` that ends the class that starts at position `start`.
re_class_end <- function(tokens, start) {
  i <- start + 1L
  if (i <= length(tokens) && tokens[[i]] == "^") i <- i + 1L
  i <- i + 1L
  while (i <= length(tokens) && tokens[[i]] != "]") i <- i + 1L
  i
}

# The code point that a token of a class stands for, or `NA` for one such as `\d`.
re_token_point <- function(token) {
  if (!startsWith(token, "\\")) return(text_points(token))
  body <- substring(token, 2L)
  if (grepl("^[xuU].", body)) return(strtoi(substring(body, 2L), 16L))
  if (grepl("^[0-7]", body)) return(strtoi(body, 8L))
  if (body %in% names(re_letter_escapes)) return(re_letter_escapes[[body]])
  if (grepl("^[a-zA-Z]", body)) NA_integer_ else text_points(body)
}

re_character <- function(point) {
  if (is.na(point) || point > 0x10ffffL) return("(?!)")
  if (point > 0L && point < 128L) sprintf("\\x%02x", point) else paste0("\\", points_text(point))
}

re_class <- function(tokens) {
  negated <- tokens[[2L]] == "^"
  items <- tokens[-c(seq_len(1L + negated), length(tokens))]
  points <- vapply(items, re_token_point, 1L, USE.NAMES = FALSE)
  out <- character()
  i <- 1L
  while (i <= length(items)) {
    to <- i + 2L
    if (to <= length(items) && items[[i + 1L]] == "-" && !is.na(points[[i]]) && !is.na(points[[to]])) {
      out <- c(out, re_range(points[[i]], points[[to]]))
      i <- to
    } else {
      out <- c(out, if (is.na(points[[i]]) || items[[i]] == "-") items[[i]] else re_character(points[[i]]))
    }
    i <- i + 1L
  }
  paste0(if (negated) "[^" else "[", paste(out, collapse = ""), "]")
}

# A range of a class without the private characters, but with those that stand
# for a NUL or surrogate of the range.
re_range <- function(from, to) {
  if (from > to) return(paste0(re_character(from), "-", re_character(to)))
  private <- function(point) intToUtf8(point)
  part <- function(low, high, text = re_character) {
    low <- max(from, low)
    high <- min(to, high)
    if (low < high) paste0(text(low), "-", text(high)) else if (low == high) text(low)
  }
  paste(c(
    if (from == 0L) held_nul,
    part(1L, 0xd7ffL),
    part(0xd800L, 0xdfffL, function(point) private(point + 0x100000L)),
    part(0xe000L, held_range[[1L]] - 1L),
    part(held_range[[2L]] + 1L, 0x10ffffL)
  ), collapse = "")
}
