# Parsing of Python numeric, string, bytes, and f-string literals.
#
# Numeric literals:
# - Underscore separators (`1_000_000`, `0xdead_beef`) are stripped first.
# - Imaginary literals (`1j`, `3.5J`) become R `complex(real = 0, imaginary = b)`
#   wrapped in a Constant node with `ctype = "complex"`.
# - Floating-point literals go through C's `strtod()` (`ffi_strtod`) so rounding
#   matches CPython bit-for-bit.
# - Integer literals in bases 2, 8, 10, 16 stay as R `integer` when they fit in
#   signed 32-bit (`[-2^31 + 1, 2^31 - 1]`, avoiding R's `NA_integer_` at
#   `-2^31`), and otherwise become `gmp::bigz` (exact arbitrary-precision). Both
#   carry `ctype = "int"` and format identically via `as.character()`.

parse_int_literal <- function(node) {
  raw <- gsub("_", "", treesitter::node_text(node), fixed = TRUE)
  if (grepl("[jJ]$", raw)) {
    num <- sub("[jJ]$", "", raw)
    im <- .Call(ffi_strtod, num)
    return(ast_node("Constant", value = complex(real = 0, imaginary = im),
                    ctype = "complex", s_kind = NULL, .ts_node = node))
  }
  prefix <- tolower(substr(raw, 1L, 2L))
  val <- if (prefix %in% c("0x", "0b")) {
    gmp::as.bigz(raw)
  } else if (prefix == "0o") {
    # `gmp::as.bigz()` reads a leading `0` (without `o`) as octal.
    gmp::as.bigz(paste0("0", substring(raw, 3L)))
  } else {
    # Strip any redundant leading zeros (`00_0` is legal for zero in Python) so
    # `gmp::as.bigz()` does not treat a decimal zero as octal.
    cleaned <- sub("^0+([0-9])", "\\1", raw)
    gmp::as.bigz(cleaned)
  }
  # Keep small integers as R integer for fast downstream handling; fall back to
  # bigz outside 32-bit range.
  if (val >= -2147483647L && val <= 2147483647L) {
    val <- as.integer(val)
  }
  ast_node("Constant", value = val, ctype = "int", s_kind = NULL, .ts_node = node)
}

parse_float_literal <- function(node) {
  raw <- gsub("_", "", treesitter::node_text(node), fixed = TRUE)
  if (grepl("[jJ]$", raw)) {
    num <- sub("[jJ]$", "", raw)
    im <- .Call(ffi_strtod, num)
    return(ast_node("Constant", value = complex(real = 0, imaginary = im),
                    ctype = "complex", s_kind = NULL, .ts_node = node))
  }
  val <- .Call(ffi_strtod, raw)
  ast_node("Constant", value = val, ctype = "float", s_kind = NULL, .ts_node = node)
}

# Parse a single `string` CST node into either a Constant(str/bytes) or a
# JoinedStr (for f-strings).
parse_string_node <- function(node, env) {
  n <- treesitter::node_child_count(node)
  start_tok <- treesitter::node_text(treesitter::node_child(node, 1L))
  prefix <- tolower(sub("['\"]+$", "", start_tok))
  raw_prefix <- sub("['\"]+$", "", start_tok)
  is_raw <- grepl("r", prefix, fixed = TRUE)
  is_bytes <- grepl("b", prefix, fixed = TRUE)
  is_f <- grepl("f", prefix, fixed = TRUE)
  # Python's ast sets kind='u' only when an explicit lowercase/uppercase u
  # prefix was written.
  s_kind <- if (grepl("u", raw_prefix, ignore.case = TRUE)) raw_prefix else NULL

  if (is_f) {
    return(parse_fstring_parts(node, is_raw = is_raw, env = env))
  }

  # Plain or raw string/bytes literal: children between string_start and
  # string_end are a single `string_content` (or none, for the empty string).
  content <- ""
  if (n >= 3L) {
    parts <- character(n - 2L)
    for (i in 2:(n - 1L)) {
      ch <- treesitter::node_child(node, i)
      parts[[i - 1L]] <- treesitter::node_text(ch)
    }
    content <- paste0(parts, collapse = "")
  }

  if (is_bytes) {
    bytes_val <- if (is_raw) charToRaw(content) else unescape_py_bytes(content)
    return(ast_node("Constant", value = bytes_val, ctype = "bytes",
                    s_kind = NULL, .ts_node = node))
  }

  str_constant(function(nul) if (is_raw) content else unescape_py_string(content, nul), s_kind, node)
}

# An R string cannot hold a NUL character. A literal with one keeps its text in
# `nul_text`, where `nul_mark` stands for it, and `value` is the text without it.
nul_mark <- "\U10FFFF"

# `read_text(nul)` returns the text of the literal with `nul` for every NUL.
str_constant <- function(read_text, s_kind, node) {
  constant <- ast_node("Constant", value = read_text(""), ctype = "str", s_kind = s_kind, .ts_node = node)
  marked <- read_text(nul_mark)
  if (!identical(marked, constant$value)) constant$nul_text <- marked
  constant
}

# The constant `constant` with the text of the constants `parts` in order.
join_str_constants <- function(constant, parts) {
  joined <- function(texts) paste(texts, collapse = "")
  constant$value <- joined(vapply(parts, `[[`, "", "value"))
  if (any(vapply(parts, has_nul, logical(1)))) {
    constant$nul_text <- joined(vapply(parts, function(p) if (has_nul(p)) p$nul_text else p$value, ""))
  }
  constant
}

has_nul <- function(node) !is.null(node[["nul_text"]])

# The UTF-8 bytes of a literal that has a NUL.
nul_text_bytes <- function(node) {
  pieces <- strsplit(paste0(node$nul_text, nul_mark), nul_mark, fixed = TRUE)[[1L]]
  bytes <- unlist(lapply(pieces, function(piece) c(charToRaw(enc2utf8(piece)), as.raw(0L))))
  bytes[-length(bytes)]
}

# Implicit string concatenation (`"a" "b"` or `f"a{x}" "b"`).
parse_concatenated_string <- function(node, env) {
  parts <- lapply(named_non_extra(node), parse_string_node, env = env)
  has_f <- any(vapply(parts, function(p) identical(p$kind, "JoinedStr"), logical(1)))
  if (has_f) {
    values <- list()
    for (p in parts) {
      if (identical(p$kind, "JoinedStr")) {
        values <- c(values, p$values)
      } else {
        values <- c(values, list(p))
      }
    }
    return(ast_node("JoinedStr", values = merge_adjacent_str_constants(values),
                    .ts_node = node))
  }
  first <- parts[[1L]]
  if (identical(first$ctype, "bytes")) {
    raw_all <- unlist(lapply(parts, `[[`, "value"))
    return(ast_node("Constant", value = as.raw(raw_all), ctype = "bytes",
                    s_kind = NULL, .ts_node = node))
  }
  join_str_constants(ast_node("Constant", value = "", ctype = "str", s_kind = first$s_kind, .ts_node = node), parts)
}

parse_fstring_parts <- function(node, is_raw, env) {
  n <- treesitter::node_child_count(node)
  values <- list()
  if (n >= 3L) {
    for (i in 2:(n - 1L)) {
      ch <- treesitter::node_child(node, i)
      tp <- treesitter::node_type(ch)
      if (tp == "string_content") {
        text <- str_constant(function(nul) extract_fstring_text(ch, is_raw = is_raw, nul = nul), NULL, ch)
        if (nzchar(text$value) || has_nul(text)) values[[length(values) + 1L]] <- text
      } else if (tp %in% c("interpolation", "format_expression")) {
        values <- c(values, parse_interpolation(ch, is_raw = is_raw, env = env))
      }
    }
  }
  ast_node("JoinedStr", values = merge_adjacent_str_constants(values), .ts_node = node)
}

extract_fstring_text <- function(content_node, is_raw, nul = "") {
  raw_txt <- treesitter::node_text(content_node)
  # Replace `{{` and `}}` after escape processing so `\\{{` works correctly.
  # Use sentinel bytes \x01 / \x02 temporarily if not raw.
  txt <- gsub("{{", "\x01", raw_txt, fixed = TRUE)
  txt <- gsub("}}", "\x02", txt, fixed = TRUE)
  if (!is_raw) {
    txt <- unescape_py_string(txt, nul)
  }
  txt <- gsub("\x01", "{", txt, fixed = TRUE)
  gsub("\x02", "}", txt, fixed = TRUE)
}

parse_interpolation <- function(node, is_raw, env) {
  expr_node <- treesitter::node_child_by_field_name(node, "expression")
  conv_node <- treesitter::node_child_by_field_name(node, "type_conversion")
  spec_node <- treesitter::node_child_by_field_name(node, "format_specifier")

  # Self-documenting debug expression `f"{x=}"`: an unnamed `=` child appears
  # before the conversion/format_specifier. Python expands this to a Constant
  # containing the source text up to and including `=` followed by the
  # FormattedValue (defaulting to !r when neither conversion nor spec is given).
  eq_node <- find_unnamed_child(node, "=")
  prefix_const <- NULL
  if (!is.null(eq_node)) {
    # Extract verbatim text between `{` and the end of `=`.
    open_brace <- treesitter::node_child(node, 1L)
    start_b <- treesitter::node_end_byte(open_brace) + 1L
    end_b <- treesitter::node_end_byte(eq_node)
    dbg_txt <- substr(env$source_bytes_str, start_b, end_b)
    prefix_const <- ast_node("Constant", value = dbg_txt, ctype = "str",
                             s_kind = NULL, .ts_node = eq_node)
  }

  conv <- -1L
  if (!is.null(conv_node)) {
    ct <- treesitter::node_text(conv_node)
    ch <- substr(ct, 2L, 2L)
    conv <- utf8ToInt(ch)
  } else if (!is.null(eq_node) && is.null(spec_node)) {
    conv <- utf8ToInt("r")
  }

  fmt_spec <- NULL
  if (!is.null(spec_node)) {
    fmt_spec <- parse_format_specifier(spec_node, is_raw = is_raw, env = env)
  }

  fv <- ast_node(
    "FormattedValue",
    value = cst_to_ast(expr_node, env),
    conversion = conv,
    format_spec = fmt_spec,
    .ts_node = node
  )
  if (is.null(prefix_const)) list(fv) else list(prefix_const, fv)
}

parse_format_specifier <- function(spec_node, is_raw, env) {
  # A `format_specifier` begins with `:` and may contain literal text and
  # nested `format_expression` nodes (`f"{x:{w}.{p}f}"`). tree-sitter does not
  # wrap the literal text slices in child nodes, so we walk byte offsets between
  # `{` ... `}` children.
  start_b <- treesitter::node_start_byte(spec_node) + 2L  # skip `:` (1-based)
  end_b <- treesitter::node_end_byte(spec_node)
  named <- treesitter::node_named_children(spec_node)
  spec_text <- function(lit) {
    str_constant(function(nul) if (is_raw) lit else unescape_py_string(lit, nul), NULL, spec_node)
  }
  values <- list()
  cursor <- start_b
  for (ch in named) {
    ch_start <- treesitter::node_start_byte(ch) + 1L
    if (ch_start > cursor) {
      lit <- substr(env$source_bytes_str, cursor, ch_start - 1L)
      values[[length(values) + 1L]] <- spec_text(lit)
    }
    values <- c(values, parse_interpolation(ch, is_raw = is_raw, env = env))
    cursor <- treesitter::node_end_byte(ch) + 1L
  }
  if (end_b >= cursor) {
    lit <- substr(env$source_bytes_str, cursor, end_b)
    values[[length(values) + 1L]] <- spec_text(lit)
  }
  ast_node("JoinedStr", values = merge_adjacent_str_constants(values),
           .ts_node = spec_node)
}

merge_adjacent_str_constants <- function(values) {
  if (length(values) <= 1L) return(values)
  out <- list()
  for (v in values) {
    n <- length(out)
    if (n > 0L && identical(out[[n]]$kind, "Constant") &&
        identical(v$kind, "Constant") &&
        identical(out[[n]]$ctype, "str") && identical(v$ctype, "str")) {
      out[[n]] <- join_str_constants(out[[n]], list(out[[n]], v))
    } else {
      out[[n + 1L]] <- v
    }
  }
  out
}

# Unescape Python string escape sequences into a UTF-8 R string. `nul` is the
# text for a NUL character.
unescape_py_string <- function(s, nul = "") {
  character_at <- function(point) if (identical(point, 0L)) nul else intToUtf8(point)
  if (!grepl("\\", s, fixed = TRUE)) return(s)
  # Line continuations: `\` followed by `\r\n` or `\n`, unless another `\`
  # escapes that `\`.
  s <- gsub("(?s)(?<!\\\\)((?:\\\\\\\\)*)\\\\\r?\n", "\\1", s, perl = TRUE)
  chars <- strsplit(s, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  out <- character()
  i <- 1L
  while (i <= n) {
    c1 <- chars[[i]]
    if (c1 != "\\" || i == n) {
      out[[length(out) + 1L]] <- c1
      i <- i + 1L
      next
    }
    c2 <- chars[[i + 1L]]
    i <- i + 2L
    val <- switch(c2,
      "\\" = "\\",
      "'" = "'",
      "\"" = "\"",
      "a" = "\a",
      "b" = "\b",
      "f" = "\f",
      "n" = "\n",
      "r" = "\r",
      "t" = "\t",
      "v" = "\v",
      "x" = {
        hex <- paste0(chars[seq.int(i, min(n, i + 1L))], collapse = "")
        i <- i + 2L
        character_at(strtoi(hex, 16L))
      },
      "u" = {
        hex <- paste0(chars[seq.int(i, min(n, i + 3L))], collapse = "")
        i <- i + 4L
        character_at(strtoi(hex, 16L))
      },
      "U" = {
        hex <- paste0(chars[seq.int(i, min(n, i + 7L))], collapse = "")
        i <- i + 8L
        character_at(strtoi(hex, 16L))
      },
      "N" = {
        close <- match("}", chars[seq.int(min(n, i), n)])
        if (i > n || chars[[i]] != "{" || is.na(close)) stop("malformed \\N character escape in a string literal", call. = FALSE)
        name <- paste(chars[seq_len(close - 2L) + i], collapse = "")
        i <- i + close
        named_character(name)
      },
      {
        if (grepl("^[0-7]$", c2)) {
          oct <- c2
          for (k in 1:2) {
            if (i <= n && grepl("^[0-7]$", chars[[i]])) {
              oct <- paste0(oct, chars[[i]])
              i <- i + 1L
            } else {
              break
            }
          }
          character_at(strtoi(oct, 8L))
        } else {
          paste0("\\", c2)
        }
      }
    )
    out[[length(out) + 1L]] <- val
  }
  paste0(out, collapse = "")
}

# The character of the escape `\N{name}`.
named_character <- function(name) {
  lookup <- pyrt::py_getattr(pyrt::py_stdlib("unicodedata"), "lookup")
  tryCatch(lookup(name), KeyError = function(e) {
    stop(sprintf("unknown Unicode character name '%s' in a string literal", name), call. = FALSE)
  })
}

unescape_py_bytes <- function(s) {
  s <- gsub("\\\\\r?\n", "", s, perl = TRUE)
  raw_in <- charToRaw(s)
  n <- length(raw_in)
  out <- integer()
  i <- 1L
  while (i <= n) {
    b1 <- as.integer(raw_in[[i]])
    if (b1 != 0x5cL || i == n) {
      out[[length(out) + 1L]] <- b1
      i <- i + 1L
      next
    }
    b2 <- rawToChar(raw_in[[i + 1L]])
    i <- i + 2L
    byte <- switch(b2,
      "\\" = 0x5cL,
      "'" = 0x27L,
      "\"" = 0x22L,
      "a" = 0x07L,
      "b" = 0x08L,
      "f" = 0x0cL,
      "n" = 0x0aL,
      "r" = 0x0dL,
      "t" = 0x09L,
      "v" = 0x0bL,
      "x" = {
        hex <- rawToChar(raw_in[seq.int(i, min(n, i + 1L))])
        i <- i + 2L
        strtoi(hex, 16L)
      },
      {
        if (grepl("^[0-7]$", b2)) {
          oct <- b2
          for (k in 1:2) {
            if (i <= n) {
              ch <- rawToChar(raw_in[[i]])
              if (grepl("^[0-7]$", ch)) {
                oct <- paste0(oct, ch)
                i <- i + 1L
                next
              }
            }
            break
          }
          strtoi(oct, 8L) %% 256L
        } else {
          c(0x5cL, utf8ToInt(b2))
        }
      }
    )
    out <- c(out, byte)
  }
  as.raw(out)
}
