# `fractions.Fraction`: exact rational numbers over `gmp` integers.

# The value of a rational number as `list(n =, d =)`, or `NULL`.
ratio_of <- function(x) {
  if (inherits(x, "pyrt_instance")) {
    held <- get0(".ratio", envir = .subset2(x, "__dict__"), inherits = FALSE)
    if (!is.null(held)) return(held)
    if (!has_data(x)) {
      if (!py_isinstance(x, py_stdlib("numbers")$Rational)) return(NULL)
      return(new_ratio(as_bigz_exact(py_getattr(x, "numerator")), as_bigz_exact(py_getattr(x, "denominator"))))
    }
    x <- data_of(x)
  }
  if (is.logical(x) || is_int_like(x)) list(n = as_bigz_exact(x), d = gmp::as.bigz(1L)) else NULL
}

# In lowest terms, with a positive denominator.
new_ratio <- function(n, d, shown = n) {
  if (d == 0L) py_raise("ZeroDivisionError", sprintf("Fraction(%s, 0)", as.character(shown)))
  common <- gmp::gcd.bigz(n, d)
  if (d < 0L) common <- -common
  list(n = gmp::divq.bigz(n, common), d = gmp::divq.bigz(d, common))
}

float_ratio <- function(x) {
  if (is.nan(x)) py_raise("ValueError", "cannot convert NaN to integer ratio")
  if (is.infinite(x)) py_raise("OverflowError", "cannot convert Infinity to integer ratio")
  den <- gmp::as.bigz(1L)
  while (x != trunc(x)) {
    x <- x * 2
    den <- den * 2L
  }
  new_ratio(gmp::as.bigz(x), den)
}

fraction_pattern <- paste0(
  "^\\s*([-+]?)(?=\\d|\\.\\d)(\\d*|\\d+(?:_\\d+)*)",
  "(?:(?:\\s*/\\s*(\\d+(?:_\\d+)*))?|(?:\\.(\\d*|\\d+(?:_\\d+)*))?(?:[eE]([-+]?\\d+(?:_\\d+)*))?)\\s*$"
)

string_ratio <- function(text) {
  parts <- regmatches(text, regexec(fraction_pattern, text, perl = TRUE))[[1L]]
  if (length(parts) == 0L) py_raise("ValueError", sprintf("Invalid literal for Fraction: %s", py_repr(text)))
  parts <- gsub("_", "", parts, fixed = TRUE)
  whole <- function(digits) gmp::as.bigz(if (nzchar(digits)) sub("^0+(?=.)", "", digits, perl = TRUE) else "0")
  n <- whole(paste0(parts[[3L]], parts[[5L]]))
  d <- if (nzchar(parts[[4L]])) whole(parts[[4L]]) else ten_to(nchar(parts[[5L]]))
  if (nzchar(parts[[6L]])) {
    exponent <- as.integer(parts[[6L]])
    if (exponent >= 0L) n <- n * ten_to(exponent) else d <- d * ten_to(-exponent)
  }
  new_ratio(if (parts[[2L]] == "-") -n else n, d)
}

ten_to <- function(power) gmp::pow.bigz(gmp::as.bigz(10L), power)

fraction_ratio <- function(numerator, denominator) {
  if (!is.null(denominator)) {
    a <- ratio_of(numerator)
    b <- ratio_of(denominator)
    if (is.null(a) || is.null(b)) py_raise("TypeError", "both arguments should be Rational instances")
    return(new_ratio(a$n * b$d, b$n * a$d))
  }
  ratio <- ratio_of(numerator)
  if (!is.null(ratio)) return(ratio)
  value <- data_of(numerator)
  if (is.character(value)) return(string_ratio(value))
  if (is.double(value)) return(float_ratio(value))
  method <- if (inherits(value, "pyrt_instance")) py_getattr_default(value, "as_integer_ratio", NULL)
  if (is.null(method)) {
    py_raise("TypeError", paste(
      "argument should be a string or a Rational instance or have the as_integer_ratio() method"
    ))
  }
  parts <- coerce_items(method())
  new_ratio(as_bigz_exact(parts[[1L]]), as_bigz_exact(parts[[2L]]))
}

ratio_float <- function(ratio) as.double(py_truediv(normalize_py_int(ratio$n), normalize_py_int(ratio$d)))

ratio_floor <- function(ratio) gmp::divq.bigz(ratio$n - (ratio$n %% ratio$d), ratio$d)

# `ratio` rounded to a whole number, ties to even.
ratio_round <- function(ratio) {
  low <- ratio_floor(ratio)
  twice <- (ratio$n - low * ratio$d) * 2L
  if (twice < ratio$d || (twice == ratio$d && low %% 2L == 0L)) low else low + 1L
}

# ---- Formatting --------------------------------------------------------------

# `ratio / 10^exponent`, rounded: the digits as a string.
ratio_digits <- function(ratio, exponent) {
  n <- abs(ratio$n)
  d <- ratio$d
  if (exponent >= 0L) d <- d * ten_to(exponent) else n <- n * ten_to(-exponent)
  as.character(ratio_round(list(n = n, d = d)))
}

ratio_figures <- function(ratio, figures) {
  if (ratio$n == 0L) return(list(digits = "0", exponent = 1L - figures))
  n <- as.character(abs(ratio$n))
  d <- as.character(ratio$d)
  # The size of the number, as the power of ten above it.
  above <- nchar(n) - nchar(d)
  width <- max(nchar(n), nchar(d))
  pad <- function(x) paste0(x, strrep("0", width - nchar(x)))
  if (gmp::as.bigz(paste0("1", pad(n))) >= gmp::as.bigz(paste0("1", pad(d)))) above <- above + 1L
  exponent <- above - figures
  digits <- ratio_digits(ratio, exponent)
  if (nchar(digits) == figures + 1L) {
    digits <- substr(digits, 1L, figures)
    exponent <- exponent + 1L
  }
  list(digits = digits, exponent = exponent)
}

group_digits <- function(digits, separator) {
  if (!nzchar(separator)) return(digits)
  gsub("(?<=\\d)(?=(?:\\d{3})+$)", separator, digits, perl = TRUE)
}

pad_number <- function(sign, body, fill, align, width) {
  missing_width <- max(0L, width - nchar(sign) - nchar(body))
  padding <- strrep(fill, missing_width)
  switch(align,
    ">" = paste0(padding, sign, body),
    "<" = paste0(sign, body, padding),
    "=" = paste0(sign, padding, body),
    "^" = paste0(strrep(fill, missing_width %/% 2L), sign, body, strrep(fill, missing_width - missing_width %/% 2L))
  )
}

general_spec <- "^(?:(.)?([<>=^]))?([-+ ]?)(#?)(0(?![0-9])|[1-9][0-9]*)?([,_]?)$"
float_spec <- "^(?:(.)?([<>=^]))?([-+ ]?)(z?)(#?)(0(?=[0-9]))?([0-9]+)?([,_]?)(?:\\.([0-9]+))?([eEfFgG%])$"

format_ratio <- function(ratio, spec, type_name) {
  number <- function(text, default) if (nzchar(text)) as.integer(text) else default
  or <- function(text, default) if (nzchar(text)) text else default
  match_spec <- function(pattern) regmatches(spec, regexec(pattern, spec, perl = TRUE))[[1L]]

  parts <- match_spec(general_spec)
  if (length(parts) > 0L) {
    body <- group_digits(as.character(abs(ratio$n)), parts[[7L]])
    if (ratio$d != 1L || nzchar(parts[[5L]])) {
      body <- paste0(body, "/", group_digits(as.character(ratio$d), parts[[7L]]))
    }
    sign <- if (ratio$n < 0L) "-" else sub("-", "", parts[[4L]], fixed = TRUE)
    return(pad_number(sign, body, or(parts[[2L]], " "), or(parts[[3L]], ">"), number(parts[[6L]], 0L)))
  }

  parts <- match_spec(float_spec)
  if (length(parts) == 0L || (nzchar(parts[[3L]]) && nzchar(parts[[7L]]))) {
    py_raise("ValueError", sprintf(
      "Invalid format specifier %s for object of type %s", py_repr(spec), py_repr(type_name)
    ))
  }
  fill <- or(parts[[2L]], " ")
  align <- or(parts[[3L]], ">")
  zero_pad <- nzchar(parts[[7L]]) || (align == "=" && fill == "0")
  width <- number(parts[[8L]], 0L)
  separator <- parts[[9L]]
  precision <- number(parts[[10L]], 6L)
  type <- parts[[11L]]
  alternate <- nzchar(parts[[6L]])

  scientific <- FALSE
  if (type %in% c("f", "F", "%")) {
    digits <- ratio_digits(ratio, -precision - if (type == "%") 2L else 0L)
    decimals <- precision
  } else {
    figures <- if (type %in% c("g", "G")) max(precision, 1L) else precision + 1L
    rounded <- ratio_figures(ratio, figures)
    digits <- rounded$digits
    exponent <- rounded$exponent
    scientific <- type %in% c("e", "E") || exponent > 0L || exponent + figures <= -4L
    decimals <- if (scientific) figures - 1L else -exponent
  }
  negative <- ratio$n < 0L && !(nzchar(parts[[5L]]) && digits == "0")
  sign <- if (negative) "-" else sub("-", "", parts[[4L]], fixed = TRUE)
  suffix <- if (type == "%") {
    "%"
  } else if (scientific) {
    sprintf("%s%+03d", if (type %in% c("E", "G")) "E" else "e", exponent + decimals)
  } else {
    ""
  }

  digits <- paste0(strrep("0", max(0L, decimals + 1L - nchar(digits))), digits)
  leading <- substr(digits, 1L, nchar(digits) - decimals)
  decimal_part <- substring(digits, nchar(digits) - decimals + 1L)
  if (type %in% c("g", "G") && !alternate) decimal_part <- sub("0+$", "", decimal_part)
  trailing <- paste0(if (alternate || nzchar(decimal_part)) ".", decimal_part, suffix)
  if (zero_pad) {
    room <- width - nchar(sign) - nchar(trailing)
    if (nzchar(separator)) room <- 3L * room %/% 4L + 1L
    leading <- paste0(strrep("0", max(0L, room - nchar(leading))), leading)
  }
  pad_number(sign, paste0(group_digits(leading, separator), trailing), fill, align, width)
}

# ---- The class ---------------------------------------------------------------

fraction_class <- function() {
  numbers <- py_stdlib("numbers")
  of <- function(self) get(".ratio", envir = .subset2(self, "__dict__"), inherits = FALSE)
  hold <- function(self, ratio) {
    assign(".ratio", ratio, envir = .subset2(self, "__dict__"))
    self
  }
  make <- function(ratio) hold(new_instance(env), ratio)
  int <- normalize_py_int

  # `exact` works on two ratios. With a float or complex number the operation is
  # done on floats by `inexact`.
  operator <- function(exact, inexact) {
    list(
      forward = function(self, other) {
        b <- ratio_of(other)
        if (!is.null(b)) return(exact(of(self), b))
        value <- data_of(other)
        if (is.double(value) || is.complex(value)) return(inexact(ratio_float(of(self)), value))
        not_implemented
      },
      reflected = function(self, other) {
        a <- ratio_of(other)
        if (!is.null(a)) return(exact(a, of(self)))
        value <- data_of(other)
        if (is.double(value) || is.complex(value)) return(inexact(value, ratio_float(of(self))))
        not_implemented
      }
    )
  }
  floor_divide <- function(a, b) {
    if (b$n == 0L) py_raise("ZeroDivisionError", "division by zero")
    ratio_floor(new_ratio(a$n * b$d, a$d * b$n))
  }
  remainder <- function(a, b) {
    quotient <- floor_divide(a, b)
    new_ratio(a$n * b$d - quotient * b$n * a$d, a$d * b$d)
  }
  divide <- function(a, b) {
    first <- new_ratio(a$n, if (b$n == 0L) gmp::as.bigz(1L) else b$n)
    if (b$n == 0L) new_ratio(gmp::divq.bigz(a$n, gmp::gcd.bigz(a$n, b$n)) * b$d, b$n)
    second <- new_ratio(b$d, a$d)
    new_ratio(first$n * second$n, first$d * second$d)
  }
  power <- function(a, b) {
    if (b$d != 1L) return(py_pow(ratio_float(a), ratio_float(b)))
    k <- as.integer(b$n)
    if (is.na(k)) py_raise("MemoryError")
    if (k >= 0L) return(make(list(n = gmp::pow.bigz(a$n, k), d = gmp::pow.bigz(a$d, k))))
    if (a$n == 0L) py_raise("ZeroDivisionError", sprintf("Fraction(%s, 0)", as.character(gmp::pow.bigz(a$d, -k))))
    make(new_ratio(gmp::pow.bigz(a$d, -k), gmp::pow.bigz(a$n, -k)))
  }
  operators <- list(
    add = operator(function(a, b) make(new_ratio(a$n * b$d + b$n * a$d, a$d * b$d)), py_add),
    sub = operator(function(a, b) make(new_ratio(a$n * b$d - b$n * a$d, a$d * b$d)), py_sub),
    mul = operator(function(a, b) make(new_ratio(a$n * b$n, a$d * b$d)), py_mul),
    truediv = operator(function(a, b) make(divide(a, b)), py_truediv),
    floordiv = operator(function(a, b) int(floor_divide(a, b)), py_floordiv),
    mod = operator(function(a, b) make(remainder(a, b)), py_mod),
    divmod = operator(function(a, b) py_tuple(list(int(floor_divide(a, b)), make(remainder(a, b)))), py_divmod)
  )
  methods <- list()
  for (name in names(operators)) {
    methods[[sprintf("__%s__", name)]] <- operators[[name]]$forward
    methods[[sprintf("__r%s__", name)]] <- operators[[name]]$reflected
  }

  compare <- function(on_ratios, on_floats) {
    function(self, other) {
      a <- of(self)
      b <- ratio_of(other)
      value <- data_of(other)
      if (is.null(b)) {
        if (!is.double(value)) return(not_implemented)
        if (!is.finite(value)) return(on_floats(0, value))
        b <- float_ratio(value)
      }
      on_ratios(a$n * b$d, b$n * a$d)
    }
  }
  to_int <- function(self) {
    ratio <- of(self)
    int(if (ratio$n < 0L) -ratio_floor(list(n = -ratio$n, d = ratio$d)) else ratio_floor(ratio))
  }
  part <- function(name) py_property(function(self) int(of(self)[[name]]))

  cls <- py_class("Fraction", list(numbers$Rational), c(methods, list(
    `__init__` = function(self, numerator = 0L, denominator = NULL) {
      hold(self, fraction_ratio(numerator, denominator))
      py_none()
    },
    numerator = part("n"),
    denominator = part("d"),
    real = py_property(function(self) self),
    imag = 0L,
    conjugate = function(self) self,
    `__reduce__` = function(self) {
      ratio <- of(self)
      py_tuple(list(py_type(self), py_tuple(list(int(ratio$n), int(ratio$d)))))
    },
    from_float = py_classmethod(function(cls, f) {
      value <- data_of(f)
      if (!is.double(value) && !is_int_like(value) && !is.logical(value)) {
        py_raise("TypeError", sprintf(
          "%s.from_float() only takes floats, not %s (%s)", cls_field(cls, "name"), py_repr(f), type_label(f)
        ))
      }
      cls(f)
    }),
    from_decimal = py_classmethod(function(cls, dec) {
      if (!is_int_like(data_of(dec)) && is.null(dec_of(dec))) {
        py_raise("TypeError", sprintf(
          "%s.from_decimal() only takes Decimals, not %s (%s)", cls_field(cls, "name"), py_repr(dec), type_label(dec)
        ))
      }
      cls(dec)
    }),
    is_integer = function(self) of(self)$d == 1L,
    as_integer_ratio = function(self) py_tuple(list(int(of(self)$n), int(of(self)$d))),
    limit_denominator = function(self, max_denominator = 1000000L) {
      limit <- as_bigz_exact(index_value(max_denominator))
      if (limit < 1L) py_raise("ValueError", "max_denominator should be at least 1")
      ratio <- of(self)
      if (ratio$d <= limit) return(make(ratio))
      one <- gmp::as.bigz(1L)
      zero <- gmp::as.bigz(0L)
      # Convergents p1/q1 of the continued fraction, and the one before, p0/q0.
      p0 <- zero
      q0 <- one
      p1 <- one
      q1 <- zero
      rest <- ratio
      repeat {
        whole <- ratio_floor(rest)
        q2 <- q0 + whole * q1
        if (q2 > limit) break
        p2 <- p0 + whole * p1
        p0 <- p1
        q0 <- q1
        p1 <- p2
        q1 <- q2
        rest <- list(n = rest$d, d = rest$n - whole * rest$d)
      }
      steps <- gmp::divq.bigz(limit - q0, q1)
      if (rest$d * (q0 + steps * q1) * 2L <= ratio$d) return(make(list(n = p1, d = q1)))
      make(list(n = p0 + steps * p1, d = q0 + steps * q1))
    },
    `__pow__` = function(self, other) {
      b <- ratio_of(other)
      if (!is.null(b)) return(power(of(self), b))
      value <- data_of(other)
      if (is.double(value) || is.complex(value)) py_pow(ratio_float(of(self)), value) else not_implemented
    },
    `__rpow__` = function(self, other) {
      b <- of(self)
      if (b$d == 1L && b$n >= 0L) return(py_pow(other, int(b$n)))
      a <- ratio_of(other)
      if (!is.null(a)) return(power(a, b))
      py_pow(other, if (b$d == 1L) int(b$n) else ratio_float(b))
    },
    `__pos__` = function(self) make(of(self)),
    `__neg__` = function(self) make(list(n = -of(self)$n, d = of(self)$d)),
    `__abs__` = function(self) make(list(n = abs(of(self)$n), d = of(self)$d)),
    `__int__` = to_int,
    `__trunc__` = to_int,
    `__floor__` = function(self) int(ratio_floor(of(self))),
    `__ceil__` = function(self) int(-ratio_floor(list(n = -of(self)$n, d = of(self)$d))),
    `__round__` = function(self, ndigits = NULL) {
      ratio <- of(self)
      if (is.null(ndigits)) return(int(ratio_round(ratio)))
      digits <- as.integer(index_value(ndigits))
      shift <- ten_to(abs(digits))
      if (digits > 0L) make(new_ratio(ratio_round(list(n = ratio$n * shift, d = ratio$d)), shift))
      else make(new_ratio(ratio_round(list(n = ratio$n, d = ratio$d * shift)) * shift, gmp::as.bigz(1L)))
    },
    `__float__` = function(self) ratio_float(of(self)),
    `__complex__` = function(self) complex(real = ratio_float(of(self)), imaginary = 0),
    `__bool__` = function(self) of(self)$n != 0L,
    `__hash__` = function(self) rational_hash(of(self)),
    `__eq__` = function(self, other) {
      b <- ratio_of(other)
      value <- data_of(other)
      if (is.null(b)) {
        if (is.complex(value) && Im(value) == 0) value <- Re(value)
        if (!is.double(value)) return(not_implemented)
        if (!is.finite(value)) return(FALSE)
        b <- float_ratio(value)
      }
      of(self)$n == b$n && of(self)$d == b$d
    },
    `__lt__` = compare(function(a, b) a < b, function(a, b) !is.nan(b) && a < b),
    `__gt__` = compare(function(a, b) a > b, function(a, b) !is.nan(b) && a > b),
    `__le__` = compare(function(a, b) a <= b, function(a, b) !is.nan(b) && a <= b),
    `__ge__` = compare(function(a, b) a >= b, function(a, b) !is.nan(b) && a >= b),
    `__copy__` = function(self) self,
    `__deepcopy__` = function(self, memo = NULL) self,
    `__repr__` = function(self) {
      sprintf("%s(%s, %s)", cls_field(self$`__class__`, "name"), as.character(of(self)$n), as.character(of(self)$d))
    },
    `__str__` = function(self) format_ratio(of(self), "", "Fraction"),
    `__format__` = function(self, format_spec) {
      format_ratio(of(self), data_of(format_spec), cls_field(self$`__class__`, "name"))
    }
  )))
  env <- unwrap_cls(cls)
  # Equal numbers must find each other in a `dict`, whatever their type.
  env$hash_key <- function(self) ratio_key(of(self))
  cls
}

ratio_key <- function(ratio) {
  if (ratio$d == 1L) return(hash_key(normalize_py_int(ratio$n)))
  value <- ratio_float(ratio)
  exact <- float_ratio(value)
  if (exact$n == ratio$n && exact$d == ratio$d) return(hash_key(value))
  paste0("ratio:", as.character(ratio$n), "/", as.character(ratio$d))
}

# The hash that CPython gives to a rational number, whatever its type.
rational_hash <- function(ratio) {
  modulus <- gmp::as.bigz("2305843009213693951")
  h <- if (ratio$d %% modulus == 0L) {
    gmp::as.bigz(314159L)
  } else {
    (abs(ratio$n) * gmp::inv.bigz(ratio$d, modulus)) %% modulus
  }
  if (ratio$n < 0L) h <- -h
  if (h == -1L) -2L else normalize_py_int(gmp::as.bigz(as.character(h)))
}

build_fractions_module <- function() make_mod_env(Fraction = fraction_class())
