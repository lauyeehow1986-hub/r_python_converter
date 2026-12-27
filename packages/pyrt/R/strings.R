# Python `str()`, `repr()`, `ascii()`, `format()` (Format Specification
# Mini-Language), `%` formatting, and `str` methods.

# Containers whose text is being made, to stop at one that contains itself.
shown_now <- new.env(parent = emptyenv())

repeated_container <- function(x) {
  if (inherits(x, "pyrt_OrderedDict")) return("...")
  if (inherits(x, "pyrt_defaultdict")) return(sprintf("defaultdict(%s, {...})", py_repr(x$default_factory)))
  if (inherits(x, "pyrt_dict")) return("{...}")
  if (inherits(x, "pyrt_set")) return(if (inherits(x, "pyrt_frozenset")) "frozenset(...)" else "set(...)")
  if (inherits(x, "pyrt_tuple")) "(...)" else "[...]"
}

#' Python `str()`, `repr()`, `ascii()`, `format()`, and `str` methods
#'
#' `py_str()`, `py_repr()`, and `py_ascii()` format values using Python's
#' string and representation rules (dispatching to `__str__` / `__repr__` on
#' custom instances). `py_format(value, spec)` implements Python's Format
#' Specification Mini-Language (`[[fill]align][sign][#][0][width][grouping_option][.precision][type]`,
#' used by f-strings and `format()`). `py_fstring(...)` evaluates an f-string's
#' parts. `py_str_method(s, method)` dispatches Python `str` methods (`split`,
#' `rsplit`, `splitlines`, `join`, `strip`, `lstrip`, `rstrip`, `replace`,
#' `find`, `rfind`, `index`, `rindex`, `count`, `startswith`, `endswith`,
#' `upper`, `lower`, `capitalize`, `title`, `swapcase`, `zfill`, `center`,
#' `ljust`, `rjust`, `partition`, `rpartition`, `removeprefix`, `removesuffix`,
#' `isdigit`, `isalpha`, `isalnum`, `isspace`, `isupper`, `islower`, `format`).
#'
#' @param x,value Value to convert or format.
#' @param spec Format specification string (e.g. `">10.2f"`, `"08x"`, `",d"`,
#'   `"+.3e"`, `"^12s"`).
#' @param conversion Integer conversion code for f-string `FormattedValue`
#'   (`-1L` = none, `115L` = `!s`, `114L` = `!r`, `97L` = `!a`).
#' @param encoding,errors Used by `str(value, encoding, errors)` to decode a
#'   bytes-like `x`.
#' @param ... Parts passed to `py_fstring()`.
#' @param s A single character string for `py_str_method()`.
#' @param method Name of the Python `str` method.
#' @returns A character string (or container / logical / integer for `str`
#'   methods that return lists, tuples, booleans, or indices).
#' @export
#' @examples
#' py_format(3.14159, ">+10.2f")
#' py_format(255L, "#06x")
#' py_format(1234567L, ",d")
#' py_str_method("  hello, world  ", "strip")()
py_str <- function(x = "", encoding = NULL, errors = NULL) {
  if (!is.null(encoding) || !is.null(errors)) return(decoded_str(x, encoding, errors))
  if (is.null(x)) return("None")
  if (!is.null(method <- metaclass_method(x, "__str__"))) return(as.character(method()))
  if (inherits(x, "pyrt_class")) return(py_repr(x))
  if (inherits(x, "pyrt_ellipsis")) return("Ellipsis")
  if (is_not_implemented(x)) return("NotImplemented")
  if (inherits(x, "pyrt_exception")) {
    if (!is.null(x$instance)) return(py_str(x$instance))
    return(exc_args_str(x$type, x$args, class(x)))
  }
  if (inherits(x, "pyrt_instance")) {
    fn <- special_method(x, "__str__")
    if (!is.null(fn)) return(as.character(data_of(fn())))
    return(py_repr(x))
  }
  if (inherits(x, "pyrt_range")) return(format(x))
  if (inherits(x, "pyrt_container")) {
    if (!is.environment(x)) return(format(x))
    if (is_pandas(x)) pandas_missing(sprintf("the text of a pandas %s", pandas_class(x)))
    for (outer in shown_now$containers) if (identical(outer, x)) return(repeated_container(x))
    before <- shown_now$containers
    on.exit(shown_now$containers <- before)
    shown_now$containers <- c(before, list(x))
    return(format(x))
  }
  if (is.logical(x) && length(x) == 1L) {
    return(if (is.na(x)) "None" else if (x) "True" else "False")
  }
  if (is_int_like(x)) {
    return(as.character(x))
  }
  if (is.double(x) && length(x) == 1L) {
    return(fmt_py_float(x))
  }
  if (is.complex(x) && length(x) == 1L) {
    return(format_complex(x, function(part, sign) {
      text <- sub("\\.0$", "", fmt_py_float(part))
      if (sign && !startsWith(text, "-")) paste0("+", text) else text
    }))
  }
  if (is_bytes(x)) {
    return(fmt_py_bytes(x))
  }
  if (is.character(x) && length(x) == 1L) {
    return(x)
  }
  if (!is.null(type_name <- builtin_type_name(x))) return(sprintf("<class '%s'>", qualified_type_name(type_name)))
  if (is.function(x) || inherits(x, c("pyrt_generator", "pyrt_iterator", "pyrt_coroutine", "pyrt_async_generator"))) {
    return(described_object(x))
  }
  paste(format(x), collapse = " ")
}

#' @rdname py_str
#' @export
py_repr <- function(x) {
  if (is.null(x)) return("None")
  if (is_not_implemented(x)) return("NotImplemented")
  if (inherits(x, "pyrt_ellipsis")) return("Ellipsis")
  if (inherits(x, "pyrt_class")) {
    method <- metaclass_method(x, "__repr__")
    return(if (is.null(method)) format(x) else as.character(method()))
  }
  if (inherits(x, "pyrt_instance")) {
    fn <- special_method(x, "__repr__")
    if (!is.null(fn)) return(as.character(data_of(fn())))
  }
  if (inherits(x, "pyrt_exception")) {
    return(if (is.null(x$instance)) exc_repr(x$type, x$args) else py_repr(x$instance))
  }
  if (is.character(x) && length(x) == 1L) {
    return(quote_py_str(x, ascii_only = FALSE))
  }
  py_str(x)
}

#' @rdname py_str
#' @export
py_ascii <- function(x) {
  s <- py_repr(x)
  cps <- text_points(s)
  if (all(cps <= 127L)) return(s)
  chars <- vapply(cps, function(cp) if (cp <= 127L) intToUtf8(cp) else escaped_code_point(cp), character(1))
  paste0(chars, collapse = "")
}

fmt_py_float <- function(x) {
  if (is.nan(x)) return("nan")
  if (is.infinite(x)) return(if (x > 0) "inf" else "-inf")
  if (x == 0) return(if (1 / x < 0) "-0.0" else "0.0")
  # Shortest decimal that reads back as `x`, as in CPython.
  # Subnormal numbers hold fewer digits.
  for (digits in if (abs(x) < .Machine$double.xmin) 1:17 else 15:17) {
    s <- sprintf(paste0("%.", digits - 1L, "e"), x)
    if (text_to_double(s) == x) break
  }
  parts <- strsplit(s, "e", fixed = TRUE)[[1L]]
  sign_ch <- if (x < 0) "-" else ""
  digs <- sub("0+$", "", gsub("[-.]", "", parts[[1L]]))
  expo <- as.integer(parts[[2L]])
  n <- nchar(digs)
  if (expo < -4L || expo >= 16L) {
    frac <- if (n > 1L) paste0(".", substring(digs, 2L)) else ""
    return(sprintf("%s%s%se%s%02d", sign_ch, substr(digs, 1L, 1L), frac, if (expo < 0L) "-" else "+", abs(expo)))
  }
  body <- if (expo < 0L) {
    paste0("0.", strrep("0", -expo - 1L), digs)
  } else if (n <= expo + 1L) {
    paste0(digs, strrep("0", expo + 1L - n), ".0")
  } else {
    paste0(substr(digs, 1L, expo + 1L), ".", substring(digs, expo + 2L))
  }
  paste0(sign_ch, body)
}

# `<function f at 0x000001F2B3C4D5E0>`
described_object <- function(x) {
  if (is_bound_method(x)) {
    name <- function_getattr(method_func(x), "__qualname__")$value
    return(sprintf("<bound method %s of %s>", if (is.null(name)) "?" else name, py_repr(method_self(x))))
  }
  kind <- if (!is.function(x)) paste(type_label(x), "object") else if (is_builtin_function(x)) "built-in function" else "function"
  name <- if (is.function(x)) function_getattr(x, "__qualname__")$value else get0("__qualname__", envir = x, inherits = FALSE)
  if (is.function(x) && is.null(name)) return("<function>")
  if (kind == "built-in function") return(sprintf("<%s %s>", kind, name))
  sprintf("<%s at %s>", paste(c(kind, name), collapse = " "), object_address(x))
}

object_address <- function(x) {
  digits <- toupper(as.character(gmp::mod.bigz(gmp::as.bigz(py_builtin_id(x)), gmp::as.bigz(2)^47), b = 16))
  paste0("0x", strrep("0", 16L - nchar(digits)), digits)
}

# Characters of a string. `strsplit(x, "")` splits non-ASCII text into bytes in
# some Windows locales unless the string is marked as UTF-8.
str_chars <- function(s) {
  if (!nzchar(s)) return(character())
  strsplit(enc2utf8(s), "", perl = TRUE)[[1L]]
}

# The result of `toupper()` and `tolower()` depends on the platform and locale,
# so text outside ASCII uses the tables of CPython.
ascii_upper <- function(s) chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", s)
ascii_lower <- function(s) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", s)

str_case <- function(s, to) {
  if (text_is_ascii(s)) return(if (to %in% c("upper", "title")) ascii_upper(s) else ascii_lower(s))
  paste(case_chars(str_chars(s), to), collapse = "")
}

# The characters `chars` of a text in another case: "upper", "lower", "title" or
# "casefold". `within` are the characters of the whole text, `at` their places.
case_chars <- function(chars, to, within = chars, at = seq_along(chars)) {
  if (length(chars) == 0L) return(chars)
  points <- code_points(chars)
  table <- unicode_data$case[[to]]
  i <- match(points, table$from)
  changed <- !is.na(i)
  chars[changed] <- vapply(strsplit(table$to[i[changed]], " ", fixed = TRUE), function(to) {
    intToUtf8(as.integer(to))
  }, character(1))
  if (to == "lower") {
    for (j in which(points == 0x3a3L)) if (is_final_sigma(within, at[[j]])) chars[[j]] <- "\u03c2"
  }
  chars
}

code_points <- function(chars) vapply(chars, utf8ToInt, integer(1), USE.NAMES = FALSE)

# A sigma that ends a word has a lower case letter of its own.
is_final_sigma <- function(chars, at) {
  cased <- function(chars) {
    points <- code_points(chars)
    points <- points[!has_flag(points, "x")]
    length(points) > 0L && has_flag(points[[1L]], "k")
  }
  cased(rev(chars[seq_len(at - 1L)])) && !cased(chars[-seq_len(at)])
}

# Whether the characters with the code points `points` have a property that
# tools/unicode_data.py gives the letter `flag`.
has_flag <- function(points, flag) {
  runs <- unicode_data$runs$flags
  grepl(flag, runs$levels, fixed = TRUE)[runs$level[findInterval(points, runs$start)]]
}

# Whether `test(points)` holds for all characters of a text that is not empty.
all_chars <- function(s, test) nzchar(s) && all(test(text_points(s)))

is_letter <- function(points) startsWith(unicode_property("category", points), "L")

# Characters that `str.strip()` and `str.split()` remove, for use in `[...]`.
py_spaces <- paste0(
  "\t-\r\u001c-\u0020\u0085\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000"
)

str_trim <- function(s, which = "both") {
  if (which != "right") s <- sub(paste0("^[", py_spaces, "]+"), "", s, perl = TRUE)
  if (which != "left") s <- sub(paste0("[", py_spaces, "]+$"), "", s, perl = TRUE)
  s
}

# `str.title()` and `str.istitle()` begin a word after each uncased character.
follows_cased <- function(points) {
  cased <- has_flag(points, "u") | has_flag(points, "l") | unicode_property("category", points) == "Lt"
  c(FALSE, cased[-length(cased)])
}

# `str(x, encoding, errors)`.
decoded_str <- function(x, encoding, errors) {
  if (is.character(data_of(x))) py_raise("TypeError", "decoding str is not supported")
  bytes <- need_bytes_like(x, "decoding to str: need a bytes-like object, %s found")
  bytes_decode(
    bytes, if (is.null(encoding)) "utf-8" else data_of(encoding), if (is.null(errors)) "strict" else data_of(errors)
  )
}

quote_py_str <- function(s, ascii_only = FALSE) {
  s <- enc2utf8(s)
  use_double <- grepl("'", s, fixed = TRUE) && !grepl('"', s, fixed = TRUE)
  q <- if (use_double) '"' else "'"
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  if (!use_double) {
    s <- gsub("'", "\\'", s, fixed = TRUE)
  } else {
    s <- gsub('"', '\\"', s, fixed = TRUE)
  }
  paste0(q, escape_nonprintable(s), q)
}

# Escapes what `repr()` escapes: controls, formatting characters, spaces other
# than " ", and code points that are private or have no character.
escape_nonprintable <- function(s) {
  if (!grepl("[^ -~]", s, perl = TRUE)) return(s)
  cps <- text_points(s)
  hidden <- grepl("^[CZ]", unicode_property("category", cps)) & cps != 0x20L
  if (!any(hidden)) return(s)
  chars <- strsplit(s, "")[[1L]]
  chars[hidden] <- vapply(cps[hidden], escaped_code_point, character(1))
  paste(chars, collapse = "")
}

escaped_code_point <- function(cp) {
  sprintf(if (cp <= 0xffL) "\\x%02x" else if (cp <= 0xffffL) "\\u%04x" else "\\U%08x", cp)
}

# ---- `%` formatting and f-strings -------------------------------------------

#' @rdname py_str
#' @export
py_fstring <- function(...) {
  parts <- list(...)
  if (length(parts) == 0L) return("")
  paste0(vapply(parts, py_str, character(1)), collapse = "")
}

percent_re <- "%(?:\\(([^)]*)\\))?([-+ #0]*)(\\*|[0-9]+)?(?:\\.(\\*|[0-9]*))?[hlL]?(.?)"

# `b"fmt %s %d" % args`: the bytes are formatted as text of the same length.
bytes_percent_format <- function(fmt, args) {
  out <- py_percent_format(bytes_decode(fmt, "latin-1"), args, bytes_percent_field, "bytes")
  str_encode(out, "latin-1")
}

bytes_percent_field <- function(value, flags, width, prec, type) {
  if (type %in% c("s", "b")) {
    bytes <- bytes_of(value)
    if (is.null(bytes) && !is.null(method <- user_method(value, "__bytes__"))) bytes <- method(value)
    if (is.null(bytes)) {
      py_raise("TypeError", sprintf(
        "%%b requires a bytes-like object, or an object that implements __bytes__, not '%s'", type_label(value)
      ))
    }
    value <- bytes_decode(bytes, "latin-1")
    type <- "s"
  } else if (type == "r") {
    type <- "a"
  } else if (type == "c") {
    bytes <- bytes_of(value)
    if (is.null(bytes) && is_int_like(data_of(value))) {
      code <- data_of(value)
      if (code < 0L || code > 255L) py_raise("OverflowError", "%c arg not in range(256)")
      bytes <- as.raw(as.integer(code))
    }
    if (length(bytes) != 1L) {
      py_raise("TypeError", paste0(
        "%c requires an integer in range(256) or a single byte, not ",
        if (is.null(bytes)) type_label(value) else sprintf("a %s object of length %d", type_label(value), length(bytes))
      ))
    }
    value <- bytes_decode(bytes, "latin-1")
  }
  percent_field(value, flags, width, prec, type)
}

# Classic `"fmt %s %d" % args` formatting.
py_percent_format <- function(fmt, args, field = percent_field, kind = "string") {
  hits <- gregexpr(percent_re, fmt, perl = TRUE)[[1L]]
  is_positional <- inherits(data_of(args), "pyrt_tuple")
  vals <- if (is_positional) data_of(args)$items else list(args)
  if (is_positional && length(vals) == 0L && hits[[1L]] < 0L) return(fmt)
  used <- 0L
  next_value <- function() {
    if (used >= length(vals)) py_raise("TypeError", "not enough arguments for format string")
    used <<- used + 1L
    vals[[used]]
  }
  out <- character()
  at <- 1L
  if (hits[[1L]] > 0L) {
    starts <- attr(hits, "capture.start")
    lens <- attr(hits, "capture.length")
    for (i in seq_along(hits)) {
      part <- substring(fmt, starts[i, ], starts[i, ] + lens[i, ] - 1L)
      out <- c(out, substr(fmt, at, hits[[i]] - 1L))
      at <- hits[[i]] + attr(hits, "match.length")[[i]]
      if (!nzchar(part[[5L]])) py_raise("ValueError", "incomplete format")
      if (part[[5L]] == "%") {
        out <- c(out, "%")
        next
      }
      star <- function(text) if (identical(text, "*")) as.integer(next_value()) else suppressWarnings(as.integer(text))
      width <- star(part[[3L]])
      # `%.f` means a precision of 0.
      prec <- if (starts[i, 4L] > 0L && !nzchar(part[[4L]])) 0L else star(part[[4L]])
      value <- if (starts[i, 1L] > 0L) {
        if (!is_mapping(args)) py_raise("TypeError", "format requires a mapping")
        used <- length(vals)
        py_getitem(args, if (kind == "bytes") str_encode(part[[1L]], "latin-1") else part[[1L]])
      } else {
        next_value()
      }
      out <- c(out, field(value, part[[2L]], width, prec, part[[5L]]))
    }
  }
  if (used < length(vals) && (is_positional || !is_mapping(args))) {
    py_raise("TypeError", sprintf("not all arguments converted during %s formatting", kind))
  }
  paste0(c(out, substring(fmt, at)), collapse = "")
}

percent_field <- function(value, flags, width, prec, type) {
  has <- function(flag) grepl(flag, flags, fixed = TRUE)
  sign <- ""
  prefix <- ""
  is_number <- FALSE
  if (type %in% c("s", "r", "a")) {
    body <- switch(type, s = py_str(value), r = py_repr(value), a = py_ascii(value))
    if (!is.na(prec)) body <- substr(body, 1L, prec)
  } else if (type == "c") {
    value <- data_of(value)
    body <- if (is.character(value) && nchar(value) == 1L) {
      value
    } else if (is_int_like(value)) {
      points_text(as.integer(value))
    } else {
      py_raise("TypeError", "%c requires an int or a unicode character")
    }
  } else if (type %in% c("d", "i", "u", "x", "X", "o", "e", "E", "f", "F", "g", "G")) {
    is_number <- TRUE
    value <- data_of(value)
    whole <- !(type %in% c("e", "E", "f", "F", "g", "G"))
    needs_int <- type %in% c("x", "X", "o")
    convert <- if (!needs_int) number_method(value, if (whole) "__int__" else "__float__")
    if (!is.null(convert)) value <- convert()
    if (!is_num_scalar(value) || (needs_int && is.double(value))) {
      py_raise("TypeError", if (whole) {
        sprintf(
          "%%%s format: %s is required, not %s", type, if (needs_int) "an integer" else "a real number",
          type_label(value)
        )
      } else {
        sprintf("must be real number, not %s", type_label(value))
      })
    }
    if (whole) {
      value <- py_int(value)
      sign <- if (value < 0L) "-" else ""
      body <- py_format(py_abs(value), if (type %in% c("i", "u")) "d" else type)
      if (!is.na(prec) && nchar(body) < prec) body <- paste0(strrep("0", prec - nchar(body)), body)
      if (has("#")) prefix <- switch(type, x = "0x", X = "0X", o = "0o", "")
    } else {
      body <- py_format(as.double(value), paste0(if (has("#")) "#", ".", if (is.na(prec)) 6L else prec, type))
      if (startsWith(body, "-")) {
        sign <- "-"
        body <- substring(body, 2L)
      }
    }
    if (!nzchar(sign)) sign <- if (has("+")) "+" else if (has(" ")) " " else ""
  } else {
    py_raise("ValueError", sprintf("unsupported format character '%s' (0x%x)", type, utf8ToInt(type)))
  }
  if (is.na(width)) return(paste0(sign, prefix, body))
  if (width < 0L) {
    flags <- paste0(flags, "-")
    width <- -width
  }
  align <- if (has("-")) "<" else if (has("0") && is_number) "=" else ">"
  apply_padding(body, paste0(sign, prefix), width, align, if (align == "=") "0" else " ")
}

str_maketrans <- function(x, y = NULL, z = NULL) {
  out <- py_dict()
  if (inherits(x, "pyrt_dict")) {
    for (i in seq_along(x$.keys)) {
      key <- x$.keys[[i]]
      out$set(if (is.character(key)) text_points(key) else key, x$.vals[[i]])
    }
    return(out)
  }
  from <- text_points(x)
  to <- text_points(y)
  if (length(from) != length(to)) {
    py_raise("ValueError", "the first two maketrans arguments must have equal length")
  }
  for (i in seq_along(from)) out$set(from[[i]], to[[i]])
  if (!is.null(z)) for (cp in text_points(z)) out$set(cp, NULL)
  out
}

str_method_names <- c(
  "upper", "lower", "casefold", "capitalize", "title", "swapcase", "strip", "lstrip",
  "rstrip", "startswith", "endswith", "removeprefix", "removesuffix", "replace",
  "split", "rsplit", "splitlines", "join", "find", "rfind", "index", "rindex",
  "count", "partition", "rpartition", "zfill", "ljust", "rjust", "center",
  "isdigit", "isdecimal", "isnumeric", "isalpha", "isalnum", "isspace", "isupper",
  "islower", "istitle", "isidentifier", "isprintable", "isascii", "format", "format_map", "encode", "translate", "expandtabs"
)

# ---- Python `str` methods ---------------------------------------------------

#' @rdname py_str
#' @export
py_str_method <- function(s, method) {
  fn <- str_method(s, method)
  if (method %in% c("format", "format_map", "translate")) return(fn)
  # Arguments may be instances of a class that derives from `str` or `int`.
  function(...) {
    args <- list(...)
    for (arg in args) {
      if (inherits(arg, "pyrt_instance")) return(do.call(fn, lapply(args, data_of), quote = TRUE))
    }
    fn(...)
  }
}

# What `str.translate()` puts for a character: `table` may be any object that
# raises `LookupError` for the characters to keep.
translated <- function(table, code) {
  if (inherits(table, "pyrt_dict")) {
    return(if (py_in(code, table)) py_getitem(table, code) else code)
  }
  result <- NULL
  exc <- py_catch(result <- py_getitem(table, code))
  if (is.null(exc)) return(result)
  if (inherits(exc, "LookupError")) code else py_reraise(exc)
}

str_method <- function(s, method) {
  if (!is.character(s) || length(s) != 1L) {
    py_raise("TypeError", "py_str_method expects a single character string")
  }
  switch(method,
    upper = function() str_case(s, "upper"),
    lower = function() str_case(s, "lower"),
    casefold = function() str_case(s, "casefold"),
    encode = function(encoding = "utf-8", errors = "strict") str_encode(s, encoding, errors),
    translate = function(table) {
      mapped <- vapply(str_chars(s), function(ch) {
        cp <- text_points(ch)
        to <- translated(table, cp)
        if (is.null(to)) "" else if (is.numeric(to)) points_text(to) else to
      }, character(1))
      paste(mapped, collapse = "")
    },
    expandtabs = function(tabsize = 8L) {
      col <- 0L
      out <- vapply(str_chars(s), function(ch) {
        if (ch == "\t") ch <- strrep(" ", tabsize - col %% tabsize)
        col <<- if (ch %in% c("\n", "\r")) 0L else col + nchar(ch)
        ch
      }, character(1))
      paste(out, collapse = "")
    },
    capitalize = function() {
      if (!nzchar(s)) return("")
      chars <- str_chars(s)
      rest <- seq_along(chars)[-1L]
      paste(c(case_chars(chars[[1L]], "title"), case_chars(chars[rest], "lower", chars, rest)), collapse = "")
    },
    title = function() {
      if (!nzchar(s)) return("")
      chars <- str_chars(s)
      inside <- which(follows_cased(code_points(chars)))
      lowered <- case_chars(chars[inside], "lower", chars, inside)
      chars <- case_chars(chars, "title")
      chars[inside] <- lowered
      paste(chars, collapse = "")
    },
    swapcase = function() {
      chars <- str_chars(s)
      points <- code_points(chars)
      upper <- which(has_flag(points, "u"))
      lower <- which(has_flag(points, "l"))
      swapped <- chars
      swapped[upper] <- case_chars(chars[upper], "lower", chars, upper)
      swapped[lower] <- case_chars(chars[lower], "upper")
      paste(swapped, collapse = "")
    },
    strip = function(chars = NULL) str_strip_impl(s, chars, "both"),
    lstrip = function(chars = NULL) str_strip_impl(s, chars, "left"),
    rstrip = function(chars = NULL) str_strip_impl(s, chars, "right"),
    startswith = function(prefix, start = 0L, end = NULL) {
      sub_s <- if (is.null(end) && identical(start, 0L)) s else py_getitem(s, py_slice(start, end))
      if (inherits(prefix, "pyrt_tuple")) {
        any(vapply(prefix$items, function(p) startsWith(sub_s, p), logical(1)))
      } else {
        startsWith(sub_s, prefix)
      }
    },
    endswith = function(suffix, start = 0L, end = NULL) {
      sub_s <- if (is.null(end) && identical(start, 0L)) s else py_getitem(s, py_slice(start, end))
      if (inherits(suffix, "pyrt_tuple")) {
        any(vapply(suffix$items, function(p) endsWith(sub_s, p), logical(1)))
      } else {
        endsWith(sub_s, suffix)
      }
    },
    removeprefix = function(prefix) {
      if (startsWith(s, prefix)) substring(s, nchar(prefix) + 1L) else s
    },
    removesuffix = function(suffix) {
      if (nzchar(suffix) && endsWith(s, suffix)) substr(s, 1L, nchar(s) - nchar(suffix)) else s
    },
    replace = function(old, new, count = -1L) {
      count <- as.integer(count)
      if (count == 0L) return(s)
      if (count < 0L) {
        if (nzchar(old)) return(paste(str_split_impl(s, old, -1L, FALSE)$as_r_list(), collapse = new))
        return(paste0(new, paste0(str_chars(s), new, collapse = "")))
      }
      if (!nzchar(old)) {
        chars <- str_chars(s)
        lead <- rep(c(new, ""), c(min(count, length(chars) + 1L), max(0L, length(chars) + 1L - count)))
        return(paste0(lead, c(chars, ""), collapse = ""))
      }
      paste(str_split_impl(s, old, count, FALSE)$as_r_list(), collapse = new)
    },
    split = function(sep = NULL, maxsplit = -1L) {
      str_split_impl(s, sep, as.integer(maxsplit), from_right = FALSE)
    },
    rsplit = function(sep = NULL, maxsplit = -1L) {
      str_split_impl(s, sep, as.integer(maxsplit), from_right = TRUE)
    },
    splitlines = function(keepends = FALSE) {
      if (!nzchar(s)) return(py_list())
      ends <- "\n\v\f\r\u001c-\u001e\u0085\u2028\u2029"
      m <- gregexpr(sprintf("[^%s]*(\r\n|[%s])?", ends, ends), s, perl = TRUE)[[1L]]
      parts <- regmatches(s, list(m))[[1L]]
      if (length(parts) > 0L && !nzchar(parts[[length(parts)]])) {
        parts <- parts[-length(parts)]
      }
      if (!isTRUE(keepends)) {
        parts <- sub(sprintf("(\r\n|[%s])$", ends), "", parts, perl = TRUE)
      }
      py_list(as.list(parts))
    },
    join = function(iterable) {
      is_plain <- is.null(iterable) || is_num_scalar(iterable) ||
        is.function(iterable) && is.null(enum_members(iterable)) && is.null(metaclass_method(iterable, "__iter__"))
      if (is_plain) py_raise("TypeError", "can only join an iterable")
      items <- lapply(coerce_items(iterable), data_of)
      is_text <- vapply(items, function(el) is.character(el) && length(el) == 1L, logical(1))
      if (!all(is_text)) {
        at <- which(!is_text)[[1L]]
        py_raise("TypeError", sprintf(
          "sequence item %d: expected str instance, %s found", at - 1L, type_label(items[[at]])
        ))
      }
      paste0(unlist(items), collapse = s)
    },
    find = function(sub, start = 0L, end = NULL) {
      str_find_impl(s, sub, start, end, from_right = FALSE, raise = FALSE)
    },
    rfind = function(sub, start = 0L, end = NULL) {
      str_find_impl(s, sub, start, end, from_right = TRUE, raise = FALSE)
    },
    index = function(sub, start = 0L, end = NULL) {
      str_find_impl(s, sub, start, end, from_right = FALSE, raise = TRUE)
    },
    rindex = function(sub, start = 0L, end = NULL) {
      str_find_impl(s, sub, start, end, from_right = TRUE, raise = TRUE)
    },
    count = function(sub, start = 0L, end = NULL) {
      sub_s <- if (is.null(end) && identical(start, 0L)) s else py_getitem(s, py_slice(start, end))
      if (!nzchar(sub)) return(nchar(sub_s) + 1L)
      m <- literal_matches(sub, sub_s)
      if (m[[1L]] < 0L) 0L else length(m)
    },
    partition = function(sep) {
      if (!nzchar(sep)) py_raise("ValueError", "empty separator")
      pos <- regexpr(sep, s, fixed = TRUE)
      if (pos < 0L) return(py_tuple(list(s, "", "")))
      py_tuple(list(
        substr(s, 1L, pos - 1L),
        sep,
        substring(s, pos + nchar(sep))
      ))
    },
    rpartition = function(sep) {
      if (!nzchar(sep)) py_raise("ValueError", "empty separator")
      pos <- str_find_impl(s, sep, 0L, NULL, from_right = TRUE, raise = FALSE)
      if (pos < 0L) return(py_tuple(list("", "", s)))
      py_tuple(list(
        substr(s, 1L, pos),
        sep,
        substring(s, pos + 1L + nchar(sep))
      ))
    },
    zfill = function(width) {
      w <- as.integer(width)
      if (nchar(s) >= w) return(s)
      if (startsWith(s, "-") || startsWith(s, "+")) {
        paste0(substr(s, 1L, 1L), strrep("0", w - nchar(s)), substring(s, 2L))
      } else {
        paste0(strrep("0", w - nchar(s)), s)
      }
    },
    ljust = function(width, fillchar = " ") {
      apply_padding(s, "", as.integer(width), "<", fillchar)
    },
    rjust = function(width, fillchar = " ") {
      apply_padding(s, "", as.integer(width), ">", fillchar)
    },
    center = function(width, fillchar = " ") {
      apply_padding(s, "", as.integer(width), "^", fillchar)
    },
    isdigit = function() all_chars(s, function(points) nzchar(unicode_property("digit", points))),
    isdecimal = function() all_chars(s, function(points) nzchar(unicode_property("decimal", points))),
    isnumeric = function() all_chars(s, function(points) nzchar(unicode_property("numeric", points))),
    isascii = function() text_is_ascii(s),
    isidentifier = function() {
      all_chars(s, function(points) c(has_flag(points[[1L]], "i"), has_flag(points[-1L], "c")))
    },
    isprintable = function() !nzchar(s) || escape_nonprintable(s) == s,
    isalpha = function() all_chars(s, is_letter),
    isalnum = function() {
      all_chars(s, function(points) is_letter(points) | nzchar(unicode_property("numeric", points)))
    },
    isspace = function() all_chars(s, function(points) has_flag(points, "s")),
    isupper = function() {
      if (!nzchar(s)) return(FALSE)
      points <- text_points(s)
      any(has_flag(points, "u")) && !any(has_flag(points, "l") | unicode_property("category", points) == "Lt")
    },
    islower = function() {
      if (!nzchar(s)) return(FALSE)
      points <- text_points(s)
      any(has_flag(points, "l")) && !any(has_flag(points, "u") | unicode_property("category", points) == "Lt")
    },
    istitle = function() {
      if (!nzchar(s)) return(FALSE)
      points <- text_points(s)
      starts <- has_flag(points, "u") | unicode_property("category", points) == "Lt"
      inside <- follows_cased(points)
      any(starts) && !any(starts & inside) && !any(has_flag(points, "l") & !inside)
    },
    format = function(...) {
      str_brace_format(s, list(...))
    },
    format_map = function(mapping) str_brace_format(s, mapping = mapping),
    py_raise("AttributeError", sprintf("'str' object has no attribute '%s'", method))
  )
}

str_strip_impl <- function(s, chars, which) {
  if (is.null(chars)) {
    return(str_trim(s, which))
  }
  esc <- gsub("([\\^\\-\\]\\\\])", "\\\\\\1", chars, perl = TRUE)
  cls <- paste0("[", esc, "]+")
  if (which %in% c("left", "both")) s <- sub(paste0("^", cls), "", s, perl = TRUE)
  if (which %in% c("right", "both")) s <- sub(paste0(cls, "$"), "", s, perl = TRUE)
  s
}

str_split_impl <- function(s, sep, maxsplit, from_right) {
  if (is.null(sep)) {
    s_trim <- str_trim(s)
    if (!nzchar(s_trim)) return(py_list())
    pieces <- strsplit(s_trim, paste0("[", py_spaces, "]+"), perl = TRUE)[[1L]]
    if (maxsplit < 0L || length(pieces) <= maxsplit + 1L) {
      return(py_list(as.list(pieces)))
    }
    # Re-join excess splits using original whitespace runs.
    m <- gregexpr(paste0("[^", py_spaces, "]+"), s, perl = TRUE)[[1L]]
    lens <- attr(m, "match.length")
    n <- length(m)
    if (!from_right) {
      head_p <- pieces[seq_len(maxsplit)]
      rest <- substring(s, m[[maxsplit + 1L]])
      return(py_list(as.list(c(head_p, rest))))
    } else {
      tail_p <- pieces[seq.int(n - maxsplit + 1L, n)]
      rest <- substr(s, 1L, m[[n - maxsplit]] + lens[[n - maxsplit]] - 1L)
      return(py_list(as.list(c(rest, tail_p))))
    }
  }
  if (!nzchar(sep)) py_raise("ValueError", "empty separator")
  m <- literal_matches(sep, s)
  if (m[[1L]] < 0L || maxsplit == 0L) return(py_list(list(s)))
  sep_len <- nchar(sep)
  if (maxsplit > 0L && length(m) > maxsplit) {
    m <- if (!from_right) m[seq_len(maxsplit)] else m[seq.int(length(m) - maxsplit + 1L, length(m))]
  }
  starts <- c(1L, m + sep_len)
  ends <- c(m - 1L, nchar(s))
  py_list(as.list(substring(s, starts, ends)))
}

str_find_impl <- function(s, sub, start, end, from_right, raise) {
  n <- nchar(s)
  st <- clamp_slice_bound(as.integer(start), n)
  en <- if (is.null(end)) n else clamp_slice_bound(as.integer(end), n)
  if (en < st) {
    if (raise) py_raise("ValueError", "substring not found")
    return(-1L)
  }
  sub_s <- substr(s, st + 1L, en)
  if (!nzchar(sub)) {
    return(if (from_right) en else st)
  }
  m <- literal_matches(sub, sub_s)
  if (m[[1L]] < 0L) {
    if (raise) py_raise("ValueError", "substring not found")
    return(-1L)
  }
  hit <- if (from_right) m[[length(m)]] else m[[1L]]
  st + hit - 1L
}

# `str.format()`. Replacement fields may contain attributes, items and, in the
# format specification, further fields.
# Names come from `mapping` (`str.format_map()`) when it is given.
str_brace_format <- function(tmpl, args = list(), mapping = NULL) {
  keys <- names(args)
  if (is.null(keys)) keys <- rep("", length(args))
  positional <- args[!nzchar(keys)]
  named <- args[nzchar(keys)]
  next_index <- 0L
  numbering <- ""

  by_position <- function(index) {
    if (index >= length(positional)) {
      py_raise("IndexError", sprintf("Replacement index %d out of range for positional args tuple", index))
    }
    positional[[index + 1L]]
  }
  use_numbering <- function(kind) {
    if (nzchar(numbering) && numbering != kind) {
      other <- c(automatic = "automatic field numbering", manual = "manual field specification")
      py_raise("ValueError", sprintf("cannot switch from %s to %s", other[[numbering]], other[[kind]]))
    }
    numbering <<- kind
  }
  lookup <- function(field) {
    first <- sub("[.[].*$", "", field)
    value <- if (!is.null(mapping)) {
      if (grepl("^[0-9]*$", first)) py_raise("ValueError", "Format string contains positional fields")
      py_getitem(mapping, first)
    } else if (!nzchar(first)) {
      use_numbering("automatic")
      next_index <<- next_index + 1L
      by_position(next_index - 1L)
    } else if (grepl("^[0-9]+$", first)) {
      use_numbering("manual")
      by_position(as.integer(first))
    } else if (first %in% names(named)) {
      named[[first]]
    } else {
      py_raise("KeyError", first)
    }
    rest <- substring(field, nchar(first) + 1L)
    while (nzchar(rest)) {
      step <- regmatches(rest, regexpr("^(\\.[^.[]+|\\[[^]]+\\])", rest, perl = TRUE))
      if (length(step) == 0L) py_raise("ValueError", "Empty attribute in format string")
      value <- if (startsWith(step, ".")) {
        py_getattr(value, substring(step, 2L))
      } else {
        key <- substr(step, 2L, nchar(step) - 1L)
        py_getitem(value, if (grepl("^[0-9]+$", key)) as.integer(key) else key)
      }
      rest <- substring(rest, nchar(step) + 1L)
    }
    value
  }
  # Position of the `}` that closes the field whose content starts at `start`.
  field_end <- function(chars, start) {
    depth <- 1L
    i <- start
    while (i <= length(chars)) {
      depth <- depth + (chars[[i]] == "{") - (chars[[i]] == "}")
      if (depth == 0L) return(i)
      i <- i + 1L
    }
    py_raise("ValueError", if (start > length(chars)) {
      "Single '{' encountered in format string"
    } else {
      "expected '}' before end of string"
    })
  }
  fill_field <- function(text, depth) {
    parts <- regmatches(text, regexec("(?s)^((?:[^:!\\[]|\\[[^]]*\\])*)(?:!([^:]*))?(?::(.*))?$", text, perl = TRUE))[[1L]]
    if (length(parts) == 0L) py_raise("ValueError", "expected ':' after conversion specifier")
    conversion <- parts[[3L]]
    if (nzchar(conversion) && !(conversion %in% c("r", "s", "a"))) {
      py_raise("ValueError", sprintf("Unknown conversion specifier %s", conversion))
    }
    value <- lookup(parts[[2L]])
    py_format(
      value,
      spec = fill(parts[[4L]], depth + 1L),
      conversion = if (nzchar(conversion)) utf8ToInt(conversion) else -1L
    )
  }
  fill <- function(text, depth) {
    if (!grepl("[{}]", text)) return(text)
    if (depth > 2L) py_raise("ValueError", "Max string recursion exceeded")
    chars <- str_chars(text)
    out <- character()
    i <- 1L
    while (i <= length(chars)) {
      char <- chars[[i]]
      following <- if (i < length(chars)) chars[[i + 1L]] else ""
      if (char %in% c("{", "}") && following == char) {
        out <- c(out, char)
        i <- i + 2L
      } else if (char == "}") {
        py_raise("ValueError", "Single '}' encountered in format string")
      } else if (char == "{") {
        end <- field_end(chars, i + 1L)
        out <- c(out, fill_field(paste(chars[seq_len(end - i - 1L) + i], collapse = ""), depth))
        i <- end + 1L
      } else {
        out <- c(out, char)
        i <- i + 1L
      }
    }
    paste(out, collapse = "")
  }
  fill(tmpl, 1L)
}

# Where the text `sub` is in `s`, as `gregexpr()` gives it. With `fixed = TRUE`
# that miscounts the characters after one outside the Basic Multilingual Plane.
literal_matches <- function(sub, s) {
  if (Encoding(s) == "unknown") return(gregexpr(sub, s, fixed = TRUE)[[1L]])
  quoted <- paste0("\\Q", gsub("\\E", "\\E\\\\E\\Q", sub, fixed = TRUE), "\\E")
  gregexpr(quoted, s, perl = TRUE)[[1L]]
}

text_is_ascii <- function(text) .Call(ffi_text_is_plain, text) || !grepl("[^\\x01-\\x7f]", gsub(held_nul, "", text, fixed = TRUE), perl = TRUE)
