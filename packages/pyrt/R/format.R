# `format(value, spec)` with the format specification of Python: the rules and
# the error messages of CPython's Python/formatter_unicode.c.

# Groups: fill and align, align alone, sign, z, #, 0, width, separators,
# point, precision, separators of the fraction, type.
spec_re <- paste0(
  "(?s)^(?:(.)([<>=^])|([<>=^]))?([+\\- ])?(z)?(#)?(0)?([0-9]+)?([,_]*)",
  "(?:([.])([0-9]*)([,_]*))?(.*)$"
)

parsed_specs <- new.env(parent = emptyenv())

parse_spec <- function(spec, value) {
  parsed <- if (nchar(spec, "bytes") < 1000L) parsed_specs[[spec]]
  if (!is.null(parsed)) return(parsed)
  m <- regmatches(spec, regexec(spec_re, spec, perl = TRUE))[[1L]][-1L]
  has <- nzchar(m)
  invalid <- function() {
    py_raise("ValueError", sprintf("Invalid format specifier '%s' for object of type '%s'", spec, type_label(value)))
  }
  if (nchar(m[[13L]]) > 1L) invalid()
  for (separators in m[c(9L, 12L)]) {
    if (nchar(separators) > 1L) {
      if (grepl(",_|_,", separators)) py_raise("ValueError", "Cannot specify both ',' and '_'.")
      py_raise("ValueError", sprintf("Cannot specify '%s' with '%s'.", substr(separators, 1L, 1L), substr(separators, 2L, 2L)))
    }
  }
  if (has[[10L]] && !has[[11L]] && !has[[12L]]) py_raise("ValueError", "Format specifier missing precision")
  number <- function(digits) {
    if (nchar(sub("^0+", "", digits)) > 9L) py_raise("ValueError", "Too many decimal digits in format string")
    as.integer(digits)
  }
  parsed <- list(
    fill = if (has[[1L]]) m[[1L]] else if (has[[7L]]) "0" else " ",
    align = if (has[[2L]]) m[[2L]] else m[[3L]],
    sign = m[[4L]], z = has[[5L]], alternate = has[[6L]],
    # In `x<012` the zero belongs to the width.
    zero = has[[7L]] && !has[[1L]],
    width = if (has[[8L]]) number(m[[8L]]) else 0L,
    group = m[[9L]],
    precision = if (has[[11L]]) number(m[[11L]]) else NA_integer_,
    fraction_group = m[[12L]],
    type = m[[13L]]
  )
  if (nchar(spec, "bytes") < 1000L) parsed_specs[[spec]] <- parsed
  parsed
}

unsupported_format <- function(value) {
  py_raise("TypeError", sprintf("unsupported format string passed to %s.__format__", type_label(value)))
}

#' @rdname py_str
#' @export
py_format <- function(value, spec = "", conversion = -1L) {
  if (!is.null(conversion) && length(conversion) == 1L) {
    if (identical(conversion, 115L) || identical(conversion, "s")) value <- py_str(value)
    else if (identical(conversion, 114L) || identical(conversion, "r")) value <- py_repr(value)
    else if (identical(conversion, 97L) || identical(conversion, "a")) value <- py_ascii(value)
  }

  spec <- data_of(spec)
  if (inherits(value, "pyrt_instance")) {
    ffn <- user_method(value, "__format__")
    if (!is.null(ffn)) return(as.character(ffn(value, spec)))
    if (nzchar(spec) && has_data(value)) value <- data_of(value)
  }
  if (!nzchar(spec)) return(py_str(value))

  single <- length(value) == 1L && !(is.object(value) && !gmp::is.bigz(value))
  kind <- if (!single) {
    ""
  } else if (is.character(value)) {
    "str"
  } else if (is_int_like(value) || (is.logical(value) && !is.na(value))) {
    "int"
  } else if (is.double(value)) {
    "float"
  } else if (is.complex(value)) {
    "complex"
  } else {
    ""
  }
  if (!nzchar(kind)) {
    unsupported_format(value)
  }

  how <- parse_spec(spec, value)
  if (!nzchar(how$align)) how$align <- if (kind == "str") "<" else if (how$zero) "=" else ">"
  if (!nzchar(how$type)) how$type <- switch(kind, str = "s", int = "d", "")
  check_separators(how)
  known <- switch(kind,
    str = "s", int = c("b", "c", "d", "o", "x", "X", "n", "e", "E", "f", "F", "g", "G", "%"),
    float = c("", "e", "E", "f", "F", "g", "G", "n", "%"), complex = c("", "e", "E", "f", "F", "g", "G", "n")
  )
  if (!(how$type %in% known)) {
    py_raise("ValueError", sprintf("Unknown format code '%s' for object of type '%s'", how$type, type_label(value)))
  }
  if (kind == "str") return(format_text(value, how))
  if (kind == "complex") return(format_complex_spec(value, how))
  if (kind == "int" && how$type %in% c("b", "c", "d", "o", "x", "X", "n")) return(format_whole(value, how))
  number <- as.double(value)
  if (kind == "int" && !is.finite(number)) py_raise("OverflowError", "int too large to convert to float")
  format_float(number, how)
}

check_separators <- function(how) {
  refuse <- function(separator) {
    py_raise("ValueError", sprintf("Cannot specify '%s' with '%s'.", separator, how$type))
  }
  if (nzchar(how$group) && !(how$type %in% c("", "d", "e", "f", "g", "E", "G", "%", "F")) &&
      !(how$group == "_" && how$type %in% c("b", "o", "x", "X"))) {
    refuse(how$group)
  }
  if (nzchar(how$fraction_group) && !(how$type %in% c("", "e", "f", "g", "E", "G", "%", "F"))) refuse(how$fraction_group)
}

refuse_option <- function(what, kind) {
  py_raise("ValueError", sprintf("%s not allowed %s", what, kind))
}

format_text <- function(value, how) {
  where <- "in string format specifier"
  if (nzchar(how$sign)) refuse_option(if (how$sign == " ") "Space" else "Sign", where)
  if (how$z) refuse_option("Negative zero coercion (z)", where)
  if (how$alternate) refuse_option("Alternate form (#)", where)
  if (how$align == "=") refuse_option("'=' alignment", where)
  if (!is.na(how$precision) && nchar(value) > how$precision) value <- substr(value, 1L, how$precision)
  apply_padding(value, "", how$width, how$align, how$fill)
}

format_whole <- function(value, how) {
  where <- "in integer format specifier"
  if (!is.na(how$precision)) refuse_option("Precision", where)
  if (how$z) refuse_option("Negative zero coercion (z)", where)
  number <- as_bigz_exact(value)
  if (how$type == "c") {
    if (nzchar(how$sign)) refuse_option("Sign", "with integer format specifier 'c'")
    if (how$alternate) refuse_option("Alternate form (#)", "with integer format specifier 'c'")
    if (abs(number) > gmp::as.bigz("9223372036854775807")) {
      py_raise("OverflowError", "Python int too large to convert to C long")
    }
    if (number < 0L || number > 0x10ffffL) py_raise("OverflowError", "%c arg not in range(0x110000)")
    return(apply_padding(points_text(as.integer(number)), "", how$width, how$align, how$fill))
  }
  size <- abs(number)
  digits <- switch(how$type,
    b = gmp_to_base2(size),
    o = as.character(size, b = 8L),
    x = tolower(as.character(size, b = 16L)),
    X = toupper(as.character(size, b = 16L)),
    as.character(size)
  )
  prefix <- if (how$alternate && how$type %in% c("b", "o", "x", "X")) paste0("0", how$type) else ""
  number_layout(number < 0L, prefix, digits, "", how, if (how$type %in% c("b", "o", "x", "X")) 4L else 3L)
}

format_float <- function(number, how) {
  parts <- float_parts(number, how)
  number_layout(parts$negative, "", parts$whole, parts$rest, how)
}

# The text of a float without its sign: the digits before the point and the rest.
float_parts <- function(number, how) {
  negative <- !is.nan(number) && (number < 0 || (number == 0 && 1 / number < 0))
  size <- abs(number)
  text <- float_digits(size, how)
  if (negative && how$z && !grepl("[1-9in]", sub("[eE].*$", "", text), ignore.case = TRUE)) negative <- FALSE
  whole <- sub("[^0-9].*$", "", text)
  rest <- substring(text, nchar(whole) + 1L)
  if (nzchar(how$fraction_group) && startsWith(rest, ".")) {
    digits <- sub("^[.]([0-9]*).*$", "\\1", rest)
    grouped <- gsub("([0-9]{3})(?=[0-9])", paste0("\\1", how$fraction_group), digits, perl = TRUE)
    rest <- paste0(".", grouped, substring(rest, nchar(digits) + 2L))
  }
  list(negative = negative, whole = whole, rest = rest)
}

float_digits <- function(size, how) {
  type <- how$type
  percent <- if (type == "%") "%" else ""
  if (!is.finite(size)) {
    text <- if (is.nan(size)) "nan" else "inf"
    return(paste0(if (type %in% c("E", "F", "G")) toupper(text) else text, percent))
  }
  alternate <- if (how$alternate) "#" else ""
  if (nzchar(type)) {
    if (type == "%") {
      size <- size * 100
      type <- "f"
      if (is.infinite(size)) return("inf%")
    }
    if (type == "n") type <- "g"
    # R has no `%F`; it only differs for `inf` and `nan`.
    if (type == "F") type <- "f"
    if (how$alternate && type %in% c("g", "G")) return(general_with_zeros(size, how$precision, type))
    return(paste0(format_double(size, alternate, if (is.na(how$precision)) 6L else how$precision, type), percent))
  }
  if (is.na(how$precision)) {
    text <- fmt_py_float(size)
    return(if (how$alternate && !grepl(".", text, fixed = TRUE)) sub("(e|$)", ".\\1", text) else text)
  }
  # Like "g", but with a digit after the point.
  precision <- max(how$precision, 1L)
  text <- format_double(size, "", precision - 1L, "e")
  exponent <- as.integer(sub("^.*e", "", text))
  if (exponent < -4L || exponent >= precision - 1L) {
    if (how$alternate) return(if (grepl(".", text, fixed = TRUE)) text else sub("e", ".e", text, fixed = TRUE))
    return(sub("[.]?0*e", "e", if (grepl(".", text, fixed = TRUE)) text else sub("e", ".e", text, fixed = TRUE)))
  }
  text <- format_double(size, "", precision - 1L - exponent, "f")
  if (how$alternate) text else sub("([.][0-9]+?)0*$", "\\1", text, perl = TRUE)
}

# `%#g`, which the C library of MinGW does not always round correctly.
general_with_zeros <- function(size, precision, type) {
  precision <- if (is.na(precision)) 6L else max(precision, 1L)
  text <- format_double(size, "#", precision - 1L, if (type == "G") "E" else "e")
  exponent <- as.integer(sub("^.*[eE]", "", text))
  if (exponent < -4L || exponent >= precision) return(text)
  format_double(size, "#", precision - 1L - exponent, "f")
}

format_complex_spec <- function(value, how) {
  if (how$fill == "0") py_raise("ValueError", "Zero padding is not allowed in complex format specifier")
  if (how$align == "=") {
    py_raise("ValueError", "'=' alignment flag is not allowed in complex format specifier")
  }
  part <- function(number, sign) {
    own <- how
    own$width <- 0L
    if (sign) own$sign <- "+"
    if (!nzchar(own$type) && !is.na(own$precision)) own$type <- "g"
    parts <- float_parts(number, own)
    # The shortest form has no ".0" here.
    if (!nzchar(own$type)) parts$rest <- sub("^[.]0(?=e|$)", if (own$alternate) "." else "", parts$rest, perl = TRUE)
    number_layout(parts$negative, "", parts$whole, parts$rest, own)
  }
  body <- if (nzchar(how$type)) {
    paste0(part(Re(value), FALSE), part(Im(value), TRUE), "j")
  } else {
    format_complex(value, part)
  }
  apply_padding(body, "", how$width, how$align, how$fill)
}

# `part(number, sign)` gives the text of a part, with a sign if `sign` is true.
format_complex <- function(x, part) {
  re <- Re(x)
  if (!is.nan(re) && re == 0 && 1 / re > 0) return(paste0(part(Im(x), FALSE), "j"))
  paste0("(", part(re, FALSE), part(Im(x), TRUE), "j)")
}

# Puts together sign, prefix, digits and the rest of a number. Zeros that fill
# the width are digits: they get separators too.
number_layout <- function(negative, prefix, digits, rest, how, group_size = 3L) {
  sign <- if (negative) "-" else if (how$sign %in% c("+", " ")) how$sign else ""
  prefix <- paste0(sign, prefix)
  # `inf` and `nan` have no digits.
  if (nzchar(how$group) && nzchar(digits)) {
    room <- if (how$fill == "0" && how$align == "=") how$width - nchar(prefix) - nchar(rest) else 0L
    digits <- separate_digits(digits, how$group, group_size, room)
  }
  apply_padding(paste0(digits, rest), prefix, how$width, how$align, how$fill)
}

# Separators between the digits, after filling with zeros up to `room` characters.
# A number never starts with a separator.
separate_digits <- function(digits, separator, size, room = 0L) {
  n <- nchar(digits)
  if (room > n + (n - 1L) %/% size) {
    groups <- (room + 1L) %/% (size + 1L)
    left <- (room + 1L) %% (size + 1L)
    n_all <- groups * size + if (left > 0L) max(left - 1L, 1L) else 0L
    digits <- paste0(strrep("0", max(0L, n_all - n)), digits)
    n <- nchar(digits)
  }
  if (n <= size) return(digits)
  first <- (n - 1L) %% size + 1L
  starts <- c(1L, seq.int(first + 1L, n, by = size))
  paste(substring(digits, starts, c(starts[-1L] - 1L, n)), collapse = separator)
}

format_double <- function(x, alternate, precision, type) {
  whole_digits <- if (type %in% c("f", "F") && is.finite(x) && x >= 1) ceiling(log10(x)) + 1 else 1
  if (is.finite(x) && precision + whole_digits > 16) {
    return(format_ratio(float_ratio(x), paste0(alternate, ".", precision, type), "float"))
  }
  text <- sprintf(paste0("%", alternate, ".", precision, type), x)
  # Normalize Windows/MinGW 3-digit exponent `e+005` -> `e+05` to match Python.
  sub("([eE][+-])0([0-9]{2})$", "\\1\\2", text)
}

gmp_to_base2 <- function(az) {
  if (all(az == 0L)) return("0")
  as.character(az, b = 2L)
}

apply_padding <- function(body, prefix, width, align, fill) {
  total_len <- nchar(prefix) + nchar(body)
  if (width <= total_len) return(paste0(prefix, body))
  pad_n <- width - total_len
  pad <- strrep(fill, pad_n)
  switch(align,
    "<" = paste0(prefix, body, pad),
    ">" = paste0(pad, prefix, body),
    "=" = paste0(prefix, pad, body),
    "^" = {
      left_n <- pad_n %/% 2L
      right_n <- pad_n - left_n
      paste0(strrep(fill, left_n), prefix, body, strrep(fill, right_n))
    }
  )
}
