# Python numerics, exact floor division / modulo, arbitrary-precision ints
# (`gmp::bigz`), two's-complement bitwise operations on negative integers, and
# operator / comparison dispatch with dunder hooks.

is_int_like <- function(x) {
  if (inherits(x, "pyrt_ndarray")) {
    v <- as.vector(x$.arr)
    if (length(v) == 1L) x <- v[[1L]] else return(FALSE)
  }
  (is.integer(x) && length(x) == 1L && !is.na(x)) || gmp::is.bigz(x)
}

# Python `bytes` are raw vectors. So is the inside of a big integer.
is_bytes <- function(x) is.raw(x) && !inherits(x, "bigz")

is_num_scalar <- function(x) {
  if (inherits(x, "pyrt_ndarray")) {
    v <- as.vector(x$.arr)
    if (length(v) == 1L) x <- v[[1L]] else return(FALSE)
  }
  is_int_like(x) || (is.double(x) && length(x) == 1L) || (is.logical(x) && length(x) == 1L)
}

# Promote small exact `bigz` back to R `integer` when it fits in signed 32-bit,
# and promote R integers to `bigz` when an operation could overflow 32 bits.
normalize_py_int <- function(z) {
  if (gmp::is.bigz(z) && length(z) == 1L && !is.na(z) &&
      z >= -2147483647L && z <= 2147483647L) {
    return(as.integer(z))
  }
  z
}

as_bigz_exact <- function(x) {
  if (inherits(x, "pyrt_ndarray")) {
    v <- as.vector(x$.arr)
    if (length(v) == 1L) x <- v[[1L]]
  }
  if (is.list(x) && length(x) == 1L) x <- x[[1L]]
  if (gmp::is.bigz(x)) return(x)
  if (is.logical(x)) return(gmp::as.bigz(as.integer(x)))
  if (is.integer(x)) return(gmp::as.bigz(x))
  if (is.double(x)) return(gmp::as.bigz(trunc(x)))
  if (is.character(x)) return(gmp::as.bigz(x))
  gmp::as.bigz(x)
}

#' Python `int()` constructor and exact integer / operator semantics
#'
#' `py_int()` converts numbers, booleans, or strings (in base 0 or 2..36, with
#' optional `_` separators) to a Python integer (`integer` when in 32-bit
#' signed range, `gmp::bigz` when larger). `py_floordiv()`, `py_mod()`,
#' `py_divmod()`, `py_pow()`, `py_bitand()`, `py_bitor()`, `py_bitxor()`,
#' `py_invert()`, `py_lshift()`, and `py_rshift()` implement Python's exact
#' numeric and two's-complement bitwise semantics (including floor division and
#' modulo toward `-Inf`, and raises `ZeroDivisionError` on division by zero).
#'
#' @param x,y Operands (integers, `gmp::bigz`, doubles, booleans, containers, or
#'   `pyrt_instance` objects implementing dunder methods such as `__add__`).
#' @param base Integer base for string conversion in `py_int()` (`0L` or `2..36`).
#' @param mod Optional modulus for 3-argument `pow(x, y, mod)`.
#' @returns An R `integer`, `gmp::bigz`, `double`, `complex`, or dunder result.
#' @export
#' @examples
#' py_floordiv(-7L, 2L)
#' py_mod(-7L, 2L)
#' py_bitand(-5L, 3L)
#' py_rshift(-8L, 2L)
py_int <- function(x = 0L, base = NULL) {
  if ((is.raw(x) && !inherits(x, "bigz")) || is_bytearray(x)) {
    bytes <- bytes_of(x)
    text <- if (any(bytes == as.raw(0L))) "" else rawToChar(bytes)
    base <- if (is.null(base)) 10L else as.integer(base)
    return(tryCatch(parse_str_int(text, base), pyrt_exception = function(e) {
      py_raise("ValueError", sprintf("invalid literal for int() with base %d: %s", base, py_repr(x)))
    }))
  }
  if (!is.null(base)) {
    if (!is.character(x) || length(x) != 1L) {
      py_raise("TypeError", "int() can't convert non-string with explicit base")
    }
    return(parse_str_int(x, as.integer(base)))
  }
  if (inherits(x, "pyrt_ndarray")) {
    v <- as.vector(x$.arr)
    if (length(v) == 1L) return(py_int(v[[1L]]))
  }
  if (is.list(x) && length(x) == 1L) return(py_int(x[[1L]]))
  if (inherits(x, "pyrt_instance")) {
    m <- special_method(x, "__int__")
    if (is.null(m)) m <- special_method(x, "__index__")
    if (!is.null(m)) return(data_of(m()))
    x <- data_of(x)
  }
  if (gmp::is.bigz(x)) return(normalize_py_int(x))
  if (is.logical(x) && length(x) == 1L) return(if (isTRUE(x)) 1L else 0L)
  if (is.integer(x) && length(x) == 1L) return(x)
  if (is.double(x) && length(x) == 1L) {
    if (is.infinite(x)) py_raise("OverflowError", "cannot convert float infinity to integer")
    if (is.nan(x)) py_raise("ValueError", "cannot convert float NaN to integer")
    t <- trunc(x)
    if (t >= -2147483647 && t <= 2147483647) return(as.integer(t))
    return(normalize_py_int(gmp::as.bigz(t)))
  }
  if (is.character(x) && length(x) == 1L) {
    return(parse_str_int(x, 10L))
  }
  py_raise("TypeError", sprintf(
    "int() argument must be a string, a bytes-like object or a real number, not '%s'", type_label(x)
  ))
}

parse_str_int <- function(s, base) {
  raw <- str_trim(s)
  if (!nzchar(raw)) py_raise("ValueError", sprintf("invalid literal for int() with base %d: %s", base, py_repr(s)))
  sign <- 1L
  if ( startsWith(raw, "-") ) {
    sign <- -1L
    raw <- substring(raw, 2L)
  } else if ( startsWith(raw, "+") ) {
    raw <- substring(raw, 2L)
  }
  raw <- gsub("_", "", raw, fixed = TRUE)
  pfx <- tolower(substr(raw, 1L, 2L))
  if (base == 0L) {
    base <- if (pfx == "0x") 16L else if (pfx == "0o") 8L else if (pfx == "0b") 2L else 10L
  }
  if (base == 16L && pfx == "0x") raw <- substring(raw, 3L)
  if (base == 8L && pfx == "0o") raw <- substring(raw, 3L)
  if (base == 2L && pfx == "0b") raw <- substring(raw, 3L)
  if (!nzchar(raw)) py_raise("ValueError", sprintf("invalid literal for int() with base %d: %s", base, py_repr(s)))

  val <- if (base == 10L) {
    if (!grepl("^[0-9]+$", raw)) py_raise("ValueError", sprintf("invalid literal for int() with base 10: %s", py_repr(s)))
    gmp::as.bigz(sub("^0+([0-9])", "\\1", raw))
  } else if (base == 16L) {
    if (!grepl("^[0-9a-fA-F]+$", raw)) py_raise("ValueError", sprintf("invalid literal for int() with base 16: %s", py_repr(s)))
    gmp::as.bigz(paste0("0x", raw))
  } else if (base == 8L) {
    if (!grepl("^[0-7]+$", raw)) py_raise("ValueError", sprintf("invalid literal for int() with base 8: %s", py_repr(s)))
    gmp::as.bigz(paste0("0", raw))
  } else if (base == 2L) {
    if (!grepl("^[01]+$", raw)) py_raise("ValueError", sprintf("invalid literal for int() with base 2: %s", py_repr(s)))
    gmp::as.bigz(paste0("0b", raw))
  } else if (base >= 2L && base <= 36L) {
    digits <- utf8ToInt(tolower(raw))
    acc <- gmp::as.bigz(0L)
    b_big <- gmp::as.bigz(base)
    for (ch in digits) {
      d <- if (ch >= 48L && ch <= 57L) ch - 48L else if (ch >= 97L && ch <= 122L) ch - 87L else base
      if (d >= base) py_raise("ValueError", sprintf("invalid literal for int() with base %d: %s", base, py_repr(s)))
      acc <- acc * b_big + d
    }
    acc
  } else {
    py_raise("ValueError", "int() base must be >= 2 and <= 36, or 0")
  }
  if (sign < 0L) val <- -val
  normalize_py_int(val)
}

# ---- Dunder dispatch helper -------------------------------------------------

# Operators evaluate both operands first, for `ffi_scalar_op()`, which handles plain
# scalars. That is Python's order of evaluation, and
# it keeps `1 + f(n - 1)` from running `f` several calls deep in R, whose limit on
# nested calls is low.
try_dunder_binop <- function(x, y, dunder, rdunder = NULL) {
  if (is.atomic(x) && is.atomic(y) && !is.object(x) && !is.object(y)) return(unhandled)
  has_dunders <- function(z) inherits(z, c("pyrt_instance", "pyrt_ndarray", "pyrt_Series", "pyrt_DataFrame"))
  attempt <- function(obj, other, name) {
    if (!is.null(name) && !is.null(method <- metaclass_method(obj, name))) return(method(other))
    if (inherits(obj, "pyrt_enum_auto")) return(enum_expression(name, x, y))
    if (is.null(name) || !has_dunders(obj)) return(not_implemented)
    fn <- py_getattr_default(obj, name, NULL)
    if (is.null(fn)) not_implemented else fn(other)
  }
  # A subclass gets to answer before its base class.
  reflected_first <- inherits(x, "pyrt_instance") && inherits(y, "pyrt_instance") &&
    !same_class(unwrap_cls(x$`__class__`), unwrap_cls(y$`__class__`)) &&
    py_isinstance(y, unwrap_cls(x$`__class__`))
  if (reflected_first) {
    value <- attempt(y, x, rdunder)
    if (is_not_implemented(value)) value <- attempt(x, y, dunder)
  } else {
    value <- attempt(x, y, dunder)
    if (is_not_implemented(value)) value <- attempt(y, x, rdunder)
  }
  if (is_not_implemented(value)) return(unhandled)
  list(handled = TRUE, value = value)
}

unhandled <- list(handled = FALSE, value = NULL)

# R arithmetic on the wrong types can succeed silently: `NULL + 1` is
# `numeric(0)`. Python raises `TypeError`.
# Arithmetic with complex numbers as in CPython: a real operand has no imaginary
# part, not even `0`, which matters for signed zeros, infinities and `nan`.
complex_op <- function(x, y, op) {
  a <- Re(x)
  b <- Im(x)
  c <- Re(y)
  d <- Im(y)
  parts <- if (!is.complex(y)) {
    switch(op, "+" = c(a + c, b), "-" = c(a - c, b), "*" = c(a * c, b * c), "/" = c(a / c, b / c))
  } else if (!is.complex(x)) {
    switch(op, "+" = c(a + c, d), "-" = c(a - c, -d), "*" = c(a * c, a * d), "/" = complex_quotient(a, NULL, c, d))
  } else {
    switch(op,
      "+" = c(a + c, b + d), "-" = c(a - c, b - d), "*" = c(a * c - b * d, a * d + b * c),
      "/" = complex_quotient(a, b, c, d)
    )
  }
  complex(real = parts[[1L]], imaginary = parts[[2L]])
}

# (a + bi) / (c + di) with Smith's method, as in Objects/complexobject.c. `b` is
# `NULL` for a real number.
complex_quotient <- function(a, b, c, d) {
  if (is.nan(c) || is.nan(d)) return(c(NaN, NaN))
  if (abs(c) >= abs(d)) {
    ratio <- d / c
    scale <- c + d * ratio
    if (is.null(b)) c(a / scale, -a * ratio / scale) else c((a + b * ratio) / scale, (b - a * ratio) / scale)
  } else {
    ratio <- c / d
    scale <- c * ratio + d
    if (is.null(b)) c(a * ratio / scale, -a / scale) else c((a * ratio + b) / scale, (b * ratio - a) / scale)
  }
}

check_operands <- function(x, y, op) {
  ok <- function(z) is.numeric(z) || is.logical(z) || is.complex(z) || gmp::is.bigz(z)
  if (!ok(x) || !ok(y)) {
    if (op == "+" && type_label(x) %in% c("str", "list", "tuple")) {
      py_raise("TypeError", sprintf(
        'can only concatenate %s (not "%s") to %s', type_label(x), type_label(y), type_label(x)
      ))
    }
    py_raise("TypeError", sprintf(
      "unsupported operand type(s) for %s: '%s' and '%s'", op, type_label(x), type_label(y)
    ))
  }
}

#' Python in-place operators
#'
#' `x += y` changes `x` itself when it is a list, a set, a dict or an array, so
#' that every other name for the object sees the change. Other values are
#' replaced: `py_inplace()` returns the new value for the caller to assign.
#'
#' @param op Operator name as in the Python method: `"add"` for `+=`, and
#'   likewise `"sub"`, `"mul"`, `"truediv"`, `"floordiv"`, `"mod"`, `"pow"`,
#'   `"and"`, `"or"`, `"xor"`, `"lshift"`, `"rshift"` or `"matmul"`.
#' @param x,y Operands.
#' @returns The object to assign back: `x` itself if it was changed in place.
#' @examples
#' xs <- py_list(list(1L))
#' alias <- xs
#' xs <- py_inplace("add", xs, py_list(list(2L)))
#' alias
#' @export
py_inplace <- function(op, x, y) {
  symbol <- switch(op,
    add = "+", sub = "-", mul = "*", truediv = "/", floordiv = "//", mod = "%", pow = "**",
    and = "&", or = "|", xor = "^", lshift = "<<", rshift = ">>", matmul = "@"
  )
  if (!is.null(symbol) && !is.null(value <- .Call(ffi_scalar_op, symbol, x, y))) return(value)
  if (inherits(x, "pyrt_instance")) {
    fn <- py_getattr_default(x, paste0("__i", op, "__"), NULL)
    if (!is.null(fn)) {
      value <- fn(y)
      if (!is_not_implemented(value)) return(value)
    }
  } else if (inherits(x, "pyrt_list")) {
    if (op == "add") {
      x$extend(y)
      return(x)
    }
    if (op == "mul" && (is_int_like(y) || is.logical(y))) {
      x$.items <- rep(x$.items, times = max(0L, as.integer(y)))
      return(x)
    }
  } else if (inherits(x, "pyrt_dict") && op == "or") {
    x$update(y)
    return(x)
  } else if (inherits(x, "pyrt_set") && !inherits(x, "pyrt_frozenset") && inherits(y, "pyrt_set")) {
    change <- switch(op, or = x$update, and = x$intersection_update, sub = x$difference_update,
                     xor = x$symmetric_difference_update)
    if (!is.null(change)) {
      change(y)
      return(x)
    }
  }
  if (inherits(x, "pyrt_buffer") && !is.null(changed <- buffer_inplace(op, x, y))) return(changed)
  result <- switch(op,
    add = py_add(x, y),
    sub = py_sub(x, y),
    mul = py_mul(x, y),
    truediv = py_truediv(x, y),
    floordiv = py_floordiv(x, y),
    mod = py_mod(x, y),
    pow = py_pow(x, y),
    and = py_bitand(x, y),
    or = py_bitor(x, y),
    xor = py_bitxor(x, y),
    lshift = py_lshift(x, y),
    rshift = py_rshift(x, y),
    matmul = py_matmul(x, y),
    stop(sprintf("unknown in-place operator '%s'", op))
  )
  if (inherits(x, "pyrt_ndarray") && inherits(result, "pyrt_ndarray")) {
    return(update_ndarray(x, result))
  }
  result
}

# Store `result` in array `x` itself, so other names for the array see it.
update_ndarray <- function(x, result) {
  kind <- function(a) if (is.logical(a$.arr)) 1L else if (is.integer(a$.arr)) 2L else if (is.complex(a$.arr)) 4L else 3L
  if (!identical(as.integer(x$.shape), as.integer(result$.shape))) {
    py_raise("ValueError", "non-broadcastable output operand in an in-place array operation")
  }
  if (kind(result) > kind(x)) {
    py_raise("TypeError", sprintf(
      "Cannot cast in-place result from dtype('%s') to dtype('%s')", result$.dtype, x$.dtype
    ))
  }
  vals <- result$.arr
  storage.mode(vals) <- storage.mode(x$.arr)
  x$.arr <- vals
  x
}

#' @rdname py_int
#' @export
py_add <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "+", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__add__", "__radd__")
  if (d$handled) return(d$value)
  if (inherits(x, "pyrt_Counter") && inherits(y, "pyrt_Counter")) return(combine_counters(x, y, py_add))
  if (is.character(x) && is.character(y) && length(x) == 1L && length(y) == 1L) {
    return(paste0(x, y))
  }
  if (inherits(x, "pyrt_list") && inherits(y, "pyrt_list")) {
    return(py_list(c(x$as_r_list(), y$as_r_list())))
  }
  if (inherits(x, "pyrt_tuple") && inherits(y, "pyrt_tuple")) {
    return(py_tuple(c(x$items, y$items)))
  }
  if (!is.null(joined <- bytes_concat(x, y))) return(joined)
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    if (!gmp::is.bigz(x) && !gmp::is.bigz(y)) {
      res_d <- as.double(x) + as.double(y)
      if (res_d >= -2147483647 && res_d <= 2147483647) return(as.integer(res_d))
    }
    return(normalize_py_int(as_bigz_exact(x) + as_bigz_exact(y)))
  }
  check_operands(x, y, "+")
  if (gmp::is.bigz(x)) x <- big_to_double(x)
  if (gmp::is.bigz(y)) y <- big_to_double(y)
  if (is.complex(x) || is.complex(y)) return(complex_op(x, y, "+"))
  x + y
}

#' @rdname py_int
#' @export
py_sub <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "-", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__sub__", "__rsub__")
  if (d$handled) return(d$value)
  if (!is.null(value <- view_operation("-", x, y))) return(value)
  if (inherits(x, "pyrt_Counter") && inherits(y, "pyrt_Counter")) return(combine_counters(x, y, py_sub))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) {
    return(x$difference(y))
  }
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    if (!gmp::is.bigz(x) && !gmp::is.bigz(y)) {
      res_d <- as.double(x) - as.double(y)
      if (res_d >= -2147483647 && res_d <= 2147483647) return(as.integer(res_d))
    }
    return(normalize_py_int(as_bigz_exact(x) - as_bigz_exact(y)))
  }
  check_operands(x, y, "-")
  if (gmp::is.bigz(x)) x <- big_to_double(x)
  if (gmp::is.bigz(y)) y <- big_to_double(y)
  if (is.complex(x) || is.complex(y)) return(complex_op(x, y, "-"))
  x - y
}

#' @rdname py_int
#' @export
py_mul <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "*", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__mul__", "__rmul__")
  if (d$handled) return(d$value)
  # String / list / tuple repetition `s * n` or `n * s`.
  if (is.character(x) && length(x) == 1L && (is_int_like(y) || is.logical(y))) {
    n <- max(0L, as.integer(y))
    return(strrep(x, n))
  }
  if (is.character(y) && length(y) == 1L && (is_int_like(x) || is.logical(x))) {
    n <- max(0L, as.integer(x))
    return(strrep(y, n))
  }
  if (inherits(x, "pyrt_list") && (is_int_like(y) || is.logical(y))) {
    n <- max(0L, as.integer(y))
    return(py_list(rep(x$as_r_list(), times = n)))
  }
  if (inherits(x, "pyrt_tuple") && (is_int_like(y) || is.logical(y))) {
    n <- max(0L, as.integer(y))
    return(py_tuple(rep(x$items, times = n)))
  }
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    if (!gmp::is.bigz(x) && !gmp::is.bigz(y)) {
      res_d <- as.double(x) * as.double(y)
      if (abs(res_d) <= 2147483647) return(as.integer(res_d))
    }
    return(normalize_py_int(as_bigz_exact(x) * as_bigz_exact(y)))
  }
  if (!is.null(repeated <- bytes_repeat(x, y))) return(repeated)
  check_operands(x, y, "*")
  if (gmp::is.bigz(x)) x <- big_to_double(x)
  if (gmp::is.bigz(y)) y <- big_to_double(y)
  if (is.complex(x) || is.complex(y)) return(complex_op(x, y, "*"))
  x * y
}

#' @rdname py_int
#' @export
py_truediv <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "/", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__truediv__", "__rtruediv__")
  if (d$handled) return(d$value)
  check_operands(x, y, "/")
  if (gmp::is.bigz(y)) {
    if (all(y == 0L)) py_raise("ZeroDivisionError", "division by zero")
  } else if (is.numeric(y) || is.logical(y) || is.complex(y)) {
    if (length(y) == 1L && isTRUE(y == 0)) py_raise("ZeroDivisionError", "division by zero")
  }
  if (gmp::is.bigz(x) || gmp::is.bigz(y)) {
    if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
      return(int_ratio(as_bigz_exact(x), as_bigz_exact(y)))
    }
    if (gmp::is.bigz(x)) x <- big_to_double(x)
    if (gmp::is.bigz(y)) y <- big_to_double(y)
  }
  if (is.complex(x) || is.complex(y)) return(complex_op(x, y, "/"))
  as.double(x) / as.double(y)
}

# The `float` nearest to `x / y`. Rounding `x` and `y` first would round three times.
int_ratio <- function(x, y) {
  # `0 / -3` is `-0.0`.
  if (x == 0L) return(0 * as.double(sign(y)))
  negative <- (x < 0L) != (y < 0L)
  x <- abs(x)
  y <- abs(y)
  # Scale the quotient to at least 55 bits, but not below the smallest float.
  shift <- min(56 - (gmp::sizeinbase(x, 2L) - gmp::sizeinbase(y, 2L)), 1076)
  two <- gmp::as.bigz(2L)
  if (shift >= 0) x <- x * two^shift else y <- y * two^-shift
  quotient <- gmp::divq.bigz(x, y)
  # A last bit for the part that is cut off, so that a tie is not mistaken for one.
  if (quotient * y != x && gmp::mod.bigz(quotient, two) == 0L) quotient <- quotient + 1L
  if (gmp::sizeinbase(quotient, 2L) - shift > 1025) {
    py_raise("OverflowError", "integer division result too large for a float")
  }
  value <- big_to_double(quotient)
  # `2^shift` itself can be too large for a float.
  half <- shift %/% 2
  value <- value * 2^-half * 2^-(shift - half)
  if (is.infinite(value)) py_raise("OverflowError", "integer division result too large for a float")
  if (negative) -value else value
}

#' @rdname py_int
#' @export
py_floordiv <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "//", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__floordiv__", "__rfloordiv__")
  if (d$handled) return(d$value)
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    zb <- as_bigz_exact(y)
    if (all(zb == 0L)) py_raise("ZeroDivisionError", "division by zero")
    za <- as_bigz_exact(x)
    # Compute exact floor division toward -Inf from truncated division on |za| and |zb|:
    q_abs <- gmp::divq.bigz(abs(za), abs(zb))
    r_abs <- abs(za) - q_abs * abs(zb)
    same_sign <- (za >= 0L && zb > 0L) || (za <= 0L && zb < 0L)
    q <- if (same_sign) {
      q_abs
    } else if (all(r_abs == 0L)) {
      -q_abs
    } else {
      -q_abs - 1L
    }
    return(normalize_py_int(q))
  }
  check_operands(x, y, "//")
  if (length(y) == 1L && isTRUE(y == 0)) py_raise("ZeroDivisionError", "division by zero")
  float_divmod(as.double(x), as.double(y))[[1L]]
}

# Floor quotient and remainder of two doubles, as CPython computes them: the
# remainder is exact, and the quotient follows from it.
float_divmod <- function(x, y) {
  if (is.nan(x)) return(c(NaN, NaN))
  remainder <- if (is.infinite(x) || is.nan(y)) {
    NaN
  } else if (is.infinite(y) || abs(x) < abs(y)) {
    x
  } else if (x == trunc(x) && y == trunc(y) && abs(x) < 2^53) {
    sign(x) * (abs(x) %% abs(y))
  } else {
    exact_remainder(x, y)
  }
  if (is.nan(remainder)) return(c(NaN, NaN))
  quotient <- (x - remainder) / y
  if (remainder == 0) {
    # Zero with the sign of `y`. (The byte compiler merges the constants 0 and -0.)
    remainder <- 0 * sign(y)
  } else if ((y < 0) != (remainder < 0)) {
    remainder <- remainder + y
    quotient <- quotient - 1
  }
  if (quotient == 0) {
    # `sign()` drops the sign of a zero.
    ratio <- x / y
    return(c(if (ratio == 0) ratio else 0 * sign(ratio), remainder))
  }
  if (is.infinite(quotient)) return(c(quotient, remainder))
  whole <- floor(quotient)
  c(if (quotient - whole > 0.5) whole + 1 else whole, remainder)
}

# C's `fmod()`. The result is always representable, so nothing is rounded.
exact_remainder <- function(x, y) {
  a <- float_ratio(abs(x))
  b <- float_ratio(abs(y))
  n <- (a$n * b$d) %% (b$n * a$d)
  sign(x) * as.double(gmp::as.bigq(n, a$d * b$d))
}

# An `int` and a `double` as numbers that compare exactly. A double of this size
# is whole, while a large `int` would be rounded.
comparable <- function(number, other) {
  if (is.double(number) && is.finite(number) && abs(number) >= 2^53 && !is.double(other)) {
    return(gmp::as.bigz(number))
  }
  if (gmp::is.bigz(number) && is.double(other) && is.infinite(other)) return(0)
  if (gmp::is.bigz(number) && !(is.double(other) && is.finite(other) && abs(other) >= 2^53)) {
    return(big_to_double(number))
  }
  number
}

#' @rdname py_int
#' @export
py_mod <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "%", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__mod__", "__rmod__")
  if (d$handled) return(d$value)
  if (is.character(x) && length(x) == 1L) {
    return(py_percent_format(x, y))
  }
  if (is_bytes(x) || is_bytearray(x)) {
    out <- bytes_percent_format(bytes_of(x), y)
    return(if (is_bytearray(x)) new_bytearray(out) else out)
  }
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    zb <- as_bigz_exact(y)
    if (all(zb == 0L)) py_raise("ZeroDivisionError", "division by zero")
    za <- as_bigz_exact(x)
    q <- as_bigz_exact(py_floordiv(za, zb))
    return(normalize_py_int(za - q * zb))
  }
  check_operands(x, y, "%")
  if (length(y) == 1L && isTRUE(y == 0)) py_raise("ZeroDivisionError", "division by zero")
  float_divmod(as.double(x), as.double(y))[[2L]]
}

#' @rdname py_int
#' @export
py_divmod <- function(x, y) {
  force(x)
  force(y)
  py_tuple(list(py_floordiv(x, y), py_mod(x, y)))
}

#' @rdname py_int
#' @export
py_pow <- function(x, y, mod = NULL) {
  if (is.null(mod)) {
    if (!is.null(value <- .Call(ffi_scalar_op, "**", x, y))) return(value)
    d <- try_dunder_binop(x, y, "__pow__", "__rpow__")
    if (d$handled) return(d$value)
  }
  if (!is.null(mod)) {
    za <- as_bigz_exact(x)
    zb <- as_bigz_exact(y)
    zm <- as_bigz_exact(mod)
    if (all(zm == 0L)) py_raise("ValueError", "pow() 3rd argument cannot be 0")
    return(normalize_py_int(gmp::powm(za, zb, zm)))
  }
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    zb <- as_bigz_exact(y)
    if (zb < 0L) {
      if (x == 0L) py_raise("ZeroDivisionError", "zero to a negative power")
      return(py_truediv(1.0, as.double(py_pow(x, -zb))))
    }
    za <- as_bigz_exact(x)
    return(normalize_py_int(gmp::pow.bigz(za, zb)))
  }
  check_operands(x, y, "** or pow()")
  if (gmp::is.bigz(x)) x <- big_to_double(x)
  if (gmp::is.bigz(y)) y <- big_to_double(y)
  if (is_num_scalar(x) && is_num_scalar(y)) {
    if (x == 0 && y < 0) py_raise("ZeroDivisionError", "zero to a negative power")
    if (x < 0 && is.finite(y) && y != trunc(y)) return(as.complex(x)^y)
  }
  x ^ y
}

# ---- Two's-complement bitwise operations on arbitrary-precision integers ----
#
# Python integers behave as if represented in infinite-width two's complement:
# for `w` bits slightly wider than both operands (`max(bit_length(a), bit_length(b)) + 2`),
# mapping a negative integer `x` to `x + 2^w`, applying unsigned bitwise AND /
# OR / XOR on `[0, 2^w - 1]`, and mapping results with top sign bit `>= 2^(w-1)`
# back by subtracting `2^w` reproduces Python's exact result for all signs.

check_int_operands <- function(x, y, op) {
  ok <- function(z) is_int_like(z) || (is.logical(z) && length(z) == 1L)
  if (!ok(x) || !ok(y)) {
    py_raise("TypeError", sprintf(
      "unsupported operand type(s) for %s: '%s' and '%s'", op, type_label(x), type_label(y)
    ))
  }
}

twos_comp_bitop <- function(x, y, op) {
  za <- as_bigz_exact(x)
  zb <- as_bigz_exact(y)
  wa <- if (all(za == 0L)) 1L else gmp::sizeinbase(abs(za), 2L)
  wb <- if (all(zb == 0L)) 1L else gmp::sizeinbase(abs(zb), 2L)
  w <- max(wa, wb) + 2L
  mod2w <- gmp::pow.bigz(gmp::as.bigz(2L), w)
  ua <- if (za < 0L) za + mod2w else za
  ub <- if (zb < 0L) zb + mod2w else zb

  # Decompose into bits in base 2 (exact for arbitrary width).
  res <- gmp::as.bigz(0L)
  bit_val <- gmp::as.bigz(1L)
  two <- gmp::as.bigz(2L)
  for (i in seq_len(w)) {
    ba <- as.integer(ua %% two)
    bb <- as.integer(ub %% two)
    ua <- gmp::divq.bigz(ua, two)
    ub <- gmp::divq.bigz(ub, two)
    br <- switch(op,
      and = bitwAnd(ba, bb),
      or  = bitwOr(ba, bb),
      xor = bitwXor(ba, bb)
    )
    if (br != 0L) res <- res + bit_val
    bit_val <- bit_val * two
  }
  sign_thresh <- gmp::pow.bigz(two, w - 1L)
  if (res >= sign_thresh) res <- res - mod2w
  normalize_py_int(res)
}

#' @rdname py_int
#' @export
py_bitand <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "&", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__and__", "__rand__")
  if (d$handled) return(d$value)
  if (is_counter(x) && is_counter(y)) return(combine_counters(x, y, smaller_count))
  if (!is.null(value <- view_operation("&", x, y))) return(value)
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) return(x$intersection(y))
  if (is.logical(x) && is.logical(y) && length(x) == 1L && length(y) == 1L) return(x && y)
  check_int_operands(x, y, "&")
  twos_comp_bitop(x, y, "and")
}

#' @rdname py_int
#' @export
py_bitor <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "|", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__or__", "__ror__")
  if (d$handled) return(d$value)
  if (is_counter(x) && is_counter(y)) return(combine_counters(x, y, larger_count))
  if (!is.null(value <- view_operation("|", x, y))) return(value)
  if ((!is.null(x) || !is.null(y)) && is_type_like(x) && is_type_like(y)) return(make_union(x, y))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) return(x$union(y))
  if (inherits(x, "pyrt_dict") && inherits(y, "pyrt_dict")) {
    out <- x$copy()
    out$update(y)
    return(out)
  }
  if (is.logical(x) && is.logical(y) && length(x) == 1L && length(y) == 1L) return(x || y)
  check_int_operands(x, y, "|")
  twos_comp_bitop(x, y, "or")
}

#' @rdname py_int
#' @export
py_bitxor <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "^", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__xor__", "__rxor__")
  if (d$handled) return(d$value)
  if (!is.null(value <- view_operation("^", x, y))) return(value)
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) return(x$symmetric_difference(y))
  if (is.logical(x) && is.logical(y) && length(x) == 1L && length(y) == 1L) return(xor(x, y))
  check_int_operands(x, y, "^")
  twos_comp_bitop(x, y, "xor")
}

#' @rdname py_int
#' @export
py_invert <- function(x) {
  # `~x` is `-1 - x`.
  if ((is.integer(x) || is.logical(x)) && !is.null(value <- .Call(ffi_scalar_op, "-", -1L, x))) return(value)
  if (inherits(x, "pyrt_enum_auto")) return(enum_expression("__invert__", x))
  if (inherits(x, "pyrt_ndarray")) {
    if (identical(x$.dtype, "bool") || is.logical(x$.arr)) {
      res <- !x$.arr
      if (!is.null(dim(x$.arr))) dim(res) <- dim(x$.arr)
      return(py_ndarray_raw(res, x$.shape, "bool"))
    }
    res <- -as.integer(x$.arr) - 1L
    if (!is.null(dim(x$.arr))) dim(res) <- dim(x$.arr)
    return(py_ndarray_raw(res, x$.shape, x$.dtype))
  }
  if (inherits(x, "pyrt_instance")) {
    fn <- special_method(x, "__invert__")
    if (!is.null(fn)) return(fn())
  }
  value <- data_of(x)
  if (!is_int_like(value) && !is.logical(value)) {
    py_raise("TypeError", sprintf("bad operand type for unary ~: '%s'", type_label(x)))
  }
  # In Python, `~x == -(x + 1)` for all integers and booleans.
  normalize_py_int(-(as_bigz_exact(x) + 1L))
}

#' @rdname py_int
#' @export
py_lshift <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "<<", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__lshift__", "__rlshift__")
  if (d$handled) return(d$value)
  check_int_operands(x, y, "<<")
  n <- as.integer(y)
  if (n < 0L) py_raise("ValueError", "negative shift count")
  normalize_py_int(as_bigz_exact(x) * gmp::pow.bigz(gmp::as.bigz(2L), n))
}

#' @rdname py_int
#' @export
py_rshift <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, ">>", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__rshift__", "__rrshift__")
  if (d$handled) return(d$value)
  check_int_operands(x, y, ">>")
  n <- as.integer(y)
  if (n < 0L) py_raise("ValueError", "negative shift count")
  # Arithmetic right shift is exact floor division by `2^n`.
  py_floordiv(as_bigz_exact(x), gmp::pow.bigz(gmp::as.bigz(2L), n))
}

#' @rdname py_int
#' @export
py_neg <- function(x) {
  if (!is.null(value <- .Call(ffi_scalar_neg, x))) return(value)
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray")) {
    fn <- special_method(x, "__neg__")
    if (!is.null(fn)) return(fn())
  }
  if (inherits(x, "pyrt_Counter")) return(combine_counters(py_dict(), x, py_sub))
  if (is_int_like(x) || is.logical(x)) {
    return(normalize_py_int(-as_bigz_exact(x)))
  }
  if (!is.numeric(x) && !is.complex(x)) {
    py_raise("TypeError", sprintf("bad operand type for unary -: '%s'", type_label(x)))
  }
  -x
}

#' @rdname py_int
#' @export
py_pos <- function(x) {
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray")) {
    fn <- special_method(x, "__pos__")
    if (!is.null(fn)) return(fn())
  }
  if (inherits(x, "pyrt_Counter")) return(combine_counters(x, py_dict(), py_add))
  if (is.logical(x) && length(x) == 1L) return(as.integer(x))
  if (!is_int_like(x) && !is.numeric(x) && !is.complex(x) && !inherits(x, "pyrt_ndarray")) {
    py_raise("TypeError", sprintf("bad operand type for unary +: '%s'", type_label(x)))
  }
  x
}

#' @rdname py_int
#' @export
py_abs <- function(x) {
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray")) {
    fn <- special_method(x, "__abs__")
    if (!is.null(fn)) return(fn())
  }
  if (gmp::is.bigz(x)) return(normalize_py_int(abs(x)))
  if (is.integer(x) && length(x) == 1L && x == -2147483647L) return(2147483647L)
  abs(x)
}

#' @rdname py_int
#' @export
py_matmul <- function(x, y) {
  force(x)
  force(y)
  d <- try_dunder_binop(x, y, "__matmul__", "__rmatmul__")
  if (d$handled) return(d$value)
  np_dot(x, y)
}

# ---- Python equality, ordering, identity (`is`), and membership (`in`) ------

#' Python comparison, identity, and membership operators
#'
#' `py_eq()`, `py_ne()`, `py_lt()`, `py_le()`, `py_gt()`, `py_ge()` implement
#' Python's value equality and ordering rules (including `1 == 1.0 == True`,
#' `gmp::bigz` comparisons, structural equality on `py_list` / `py_tuple` /
#' `py_dict` / `py_set`, and dunder hooks `__eq__`, `__lt__`, etc.). `py_is()`
#' tests object identity (for reference-semantics objects, whether two bindings
#' point to the same underlying environment). `py_in()` tests membership (`x in
#' container`), dispatching to `__contains__` when present.
#'
#' @param x,y Operands.
#' @returns A single `logical` (`TRUE` or `FALSE`), or a `pyrt_ndarray` for
#'   array comparisons.
#' @export
#' @examples
#' py_eq(1L, TRUE)
#' py_eq(py_list(list(1L, 2L)), py_list(list(1.0, 2.0)))
py_eq <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "==", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__eq__", "__eq__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  if (is.null(x) || is.null(y)) return(is.null(x) && is.null(y))
  if (inherits(x, "pyrt_class") && inherits(y, "pyrt_class")) {
    return(same_class(unwrap_cls(x), unwrap_cls(y)))
  }
  if (is_unsupported(x) || is_unsupported(y)) {
    refuse_unsupported(if (is_unsupported(x)) x else y)
  }
  # A generated package stores its own copy of each built-in type it uses.
  if (!is.null(type_name <- builtin_type_name(x))) return(identical(type_name, builtin_type_name(y)))
  if (is_bound_method(x) && is_bound_method(y)) return(same_method(x, y))
  if (inherits(x, "pyrt_union")) return(same_union(x, y))
  if (inherits(x, "pyrt_slice")) return(inherits(y, "pyrt_slice") && py_eq(slice_parts(x), slice_parts(y)))
  if (inherits(x, "pyrt_ellipsis") || inherits(y, "pyrt_ellipsis")) {
    return(inherits(x, "pyrt_ellipsis") && inherits(y, "pyrt_ellipsis"))
  }
  if (is_num_scalar(x) && is_num_scalar(y)) {
    if (is.double(x) && is.na(x)) return(FALSE)
    if (is.double(y) && is.na(y)) return(FALSE)
    if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
      return(all(as_bigz_exact(x) == as_bigz_exact(y)))
    }
    return(all(comparable(x, y) == comparable(y, x)))
  }
  if (is.character(x) && is.character(y) && length(x) == 1L && length(y) == 1L) {
    return(x == y)
  }
  if (inherits(x, "pyrt_buffer") || inherits(y, "pyrt_buffer")) {
    bytes <- bytes_of(x)
    return(!is.null(bytes) && identical(bytes, bytes_of(y)))
  }
  if (inherits(x, "pyrt_list") && inherits(y, "pyrt_list")) {
    if (inherits(x, "pyrt_deque") != inherits(y, "pyrt_deque")) return(FALSE)
    lx <- x$as_r_list()
    ly <- y$as_r_list()
    if (length(lx) != length(ly)) return(FALSE)
    for (i in seq_along(lx)) if (!py_eq(lx[[i]], ly[[i]])) return(FALSE)
    return(TRUE)
  }
  if (inherits(x, "pyrt_tuple") && inherits(y, "pyrt_tuple")) {
    lx <- x$items
    ly <- y$items
    if (length(lx) != length(ly)) return(FALSE)
    for (i in seq_along(lx)) if (!py_eq(lx[[i]], ly[[i]])) return(FALSE)
    return(TRUE)
  }
  if (inherits(x, "pyrt_range")) {
    return(inherits(y, "pyrt_range") && identical(range_parts(x), range_parts(y)))
  }
  if (inherits(x, "pyrt_dict") && inherits(y, "pyrt_dict")) {
    if (is_counter(x) && is_counter(y)) return(counters_all(x, y, py_eq))
    return(x$equals(y))
  }
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) {
    return(x$equals(y))
  }
  if (is_set_like(x) && is_set_like(y)) {
    return(length(py_collect(x)) == length(py_collect(y)) && all(vapply(py_collect(x), py_in, logical(1), y = y)))
  }
  if (inherits(x, "pyrt_re_Pattern") && inherits(y, "pyrt_re_Pattern")) {
    return(identical(x$flags, y$flags) && identical(x$pattern, y$pattern))
  }
  if (is.environment(x) && is.environment(y)) {
    return(identical(x, y))
  }
  identical(x, y)
}

#' @rdname py_eq
#' @export
py_ne <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "!=", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__ne__", "__ne__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  !py_eq(x, y)
}

#' @rdname py_eq
#' @export
py_lt <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "<", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__lt__", "__gt__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  if (is_set_like(x) && is_set_like(y) && !is.null(sets <- view_operands(x, y))) return(py_lt(sets[[1L]], sets[[2L]]))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) {
    return(x$issubset(y) && !x$equals(y))
  }
  if (is_counter(x) && is_counter(y)) return(counters_all(x, y, py_le) && !counters_all(x, y, py_eq))
  ordered_lt(x, y, "<")
}

# `x < y` for built-in values. `op` is the operator that Python code used; it
# matters for the error message, and for which dunder nested instances see.
ordered_lt <- function(x, y, op) {
  if (inherits(x, "pyrt_instance") || inherits(y, "pyrt_instance")) {
    d <- try_dunder_binop(x, y, "__lt__", "__gt__")
    if (d$handled) return(py_bool(d$value))
  }
  if ((inherits(x, "pyrt_list") && inherits(y, "pyrt_list")) ||
      (inherits(x, "pyrt_tuple") && inherits(y, "pyrt_tuple"))) {
    lx <- if (inherits(x, "pyrt_list")) x$as_r_list() else x$items
    ly <- if (inherits(y, "pyrt_list")) y$as_r_list() else y$items
    n <- min(length(lx), length(ly))
    for (i in seq_len(n)) {
      if (!py_eq(lx[[i]], ly[[i]])) return(ordered_lt(lx[[i]], ly[[i]], op))
    }
    return(length(lx) < length(ly))
  }
  if ((is_int_like(x) || is.logical(x)) && (is_int_like(y) || is.logical(y))) {
    return(all(as_bigz_exact(x) < as_bigz_exact(y)))
  }
  if (is.character(x) && is.character(y) && length(x) == 1L && length(y) == 1L) {
    # Radix ordering compares code points; `<` would use the locale's collation.
    return(x != y && order(sort_key(c(x, y)), method = "radix")[[1L]] == 1L)
  }
  is_sortable_bytes <- function(z) is_bytes(z) || is_bytearray(z)
  if (is_sortable_bytes(x) && is_sortable_bytes(y)) {
    return(ordered_lt(py_list(coerce_items(x)), py_list(coerce_items(y)), op))
  }
  number <- function(z) is.numeric(z) || is.logical(z) || gmp::is.bigz(z)
  if (!number(x) || !number(y)) {
    swapped <- op %in% c(">", ">=")
    py_raise("TypeError", sprintf(
      "'%s' not supported between instances of '%s' and '%s'",
      op, type_label(if (swapped) y else x), type_label(if (swapped) x else y)
    ))
  }
  if (is.double(x) != is.double(y)) {
    small <- comparable(x, y)
    y <- comparable(y, x)
    x <- small
  }
  isTRUE(all(x < y))
}

#' @rdname py_eq
#' @export
py_le <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, "<=", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__le__", "__ge__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  if (is_set_like(x) && is_set_like(y) && !is.null(sets <- view_operands(x, y))) return(py_le(sets[[1L]], sets[[2L]]))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) return(x$issubset(y))
  if (is_counter(x) && is_counter(y)) return(counters_all(x, y, py_le))
  ordered_lt(x, y, "<=") || py_eq(x, y)
}

#' @rdname py_eq
#' @export
py_gt <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, ">", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__gt__", "__lt__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  if (is_set_like(x) && is_set_like(y) && !is.null(sets <- view_operands(x, y))) return(py_gt(sets[[1L]], sets[[2L]]))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) {
    return(x$issuperset(y) && !x$equals(y))
  }
  if (is_counter(x) && is_counter(y)) return(counters_all(x, y, py_ge) && !counters_all(x, y, py_eq))
  ordered_lt(y, x, ">")
}

#' @rdname py_eq
#' @export
py_ge <- function(x, y) {
  if (!is.null(value <- .Call(ffi_scalar_op, ">=", x, y))) return(value)
  d <- try_dunder_binop(x, y, "__ge__", "__le__")
  if (d$handled) return(if (inherits(d$value, "pyrt_ndarray")) d$value else py_bool(d$value))
  if (is_set_like(x) && is_set_like(y) && !is.null(sets <- view_operands(x, y))) return(py_ge(sets[[1L]], sets[[2L]]))
  if (inherits(x, "pyrt_set") && inherits(y, "pyrt_set")) return(x$issuperset(y))
  if (is_counter(x) && is_counter(y)) return(counters_all(x, y, py_ge))
  ordered_lt(y, x, ">=") || py_eq(x, y)
}

#' @rdname py_eq
#' @export
py_is <- function(x, y) {
  force(x)
  force(y)
  if (is.null(x) || is.null(y)) return(is.null(x) && is.null(y))
  if (is.logical(x) && is.logical(y) && length(x) == 1L && length(y) == 1L) {
    return(identical(x, y))
  }
  if (inherits(x, "pyrt_class") && inherits(y, "pyrt_class")) {
    return(same_class(unwrap_cls(x), unwrap_cls(y)))
  }
  # A generated package stores its own copy of each built-in type it uses.
  if (!is.null(type_name <- builtin_type_name(x))) return(identical(type_name, builtin_type_name(y)))
  if (is.environment(x) || is.environment(y)) {
    return(identical(x, y))
  }
  # Modules label the functions they share with `builtins`.
  if (is.function(x) && is.function(y)) attr(x, "__name__") <- attr(y, "__name__") <- NULL
  identical(x, y)
}

#' @rdname py_eq
#' @export
py_in <- function(x, y) {
  force(x)
  force(y)
  if (!is.null(method <- metaclass_method(y, "__contains__"))) return(py_bool(method(x)))
  if (inherits(y, "pyrt_instance")) {
    fn <- special_method(y, "__contains__")
    if (!is.null(fn)) return(py_bool(fn(x)))
  }
  if (inherits(y, c("pyrt_dict", "pyrt_set", "pyrt_dict_view"))) {
    return(y$contains(x))
  }
  if (inherits(y, "pyrt_list")) {
    for (el in y$as_r_list()) if (py_eq(x, el)) return(TRUE)
    return(FALSE)
  }
  if (inherits(y, "pyrt_tuple")) {
    for (el in y$items) if (py_eq(x, el)) return(TRUE)
    return(FALSE)
  }
  if (is.character(y) && length(y) == 1L) {
    x <- data_of(x)
    if (!is.character(x) || length(x) != 1L) {
      py_raise("TypeError", "'in <string>' requires string as left operand")
    }
    return(!nzchar(x) || grepl(x, y, fixed = TRUE))
  }
  if (inherits(y, "pyrt_range")) return(range_contains(y, x))
  if (is_bytes(y) || is_bytearray(y)) return(bytes_contain(y, x))
  if (is_pandas(y)) return(y$`__contains__`(x))
  if (is.null(y) || is_num_scalar(y)) {
    py_raise("TypeError", sprintf("argument of type '%s' is not iterable", type_label(y)))
  }
  it <- py_iter(y)
  repeat {
    nxt <- py_next_cell(it)
    if (nxt$stopped) break
    if (py_eq(x, nxt$value)) return(TRUE)
  }
  FALSE
}
