# `decimal`: decimal floating-point numbers over `gmp` integers, following the
# General Decimal Arithmetic Specification as CPython does.
#
# A value is `list(s =, n =, e =, k =)`: the sign (0 or 1), the coefficient, the
# exponent, and the kind: "" for a number, "F" for an infinity, "n" for a quiet
# and "N" for a signaling NaN, whose payload is in `n`.

dec_value <- function(s, n, e = 0, k = "") list(s = s, n = gmp::as.bigz(n), e = e, k = k)
dec_inf <- function(s = 0) dec_value(s, 0L, 0, "F")
dec_nan <- function() dec_value(0, 0L, 0, "n")
dec_is_zero <- function(a) a$k == "" && a$n == 0L
dec_length <- function(n) nchar(as.character(n))
dec_adjusted <- function(a) a$e + dec_length(a$n) - 1
dec_negate <- function(a) {
  a$s <- 1 - a$s
  a
}
dec_from_int <- function(n) {
  n <- as_bigz_exact(n)
  dec_value(if (n < 0L) 1 else 0, abs(n))
}

decimal_rounding_modes <- paste0(
  "ROUND_", c("CEILING", "FLOOR", "UP", "DOWN", "HALF_UP", "HALF_DOWN", "HALF_EVEN", "05UP")
)

# In the order in which CPython reports them.
decimal_signals <- c(
  "InvalidOperation", "FloatOperation", "DivisionByZero", "Overflow", "Underflow", "Subnormal", "Inexact",
  "Rounded", "Clamped"
)
decimal_shown_signals <- c(
  "Clamped", "InvalidOperation", "DivisionByZero", "Inexact", "FloatOperation", "Overflow", "Rounded",
  "Subnormal", "Underflow"
)
decimal_invalid <- c("ConversionSyntax", "DivisionImpossible", "DivisionUndefined", "InvalidContext")

# ---- Rounding ----------------------------------------------------------------

# `n / 10^drop` as a whole number, and whether anything was lost.
dec_shorten <- function(n, drop, rounding, s) {
  if (drop <= 0) return(list(n = n, exact = TRUE))
  if (drop > dec_length(n)) {
    whole <- gmp::as.bigz(0L)
    rest <- n
    half <- -1L
  } else {
    unit <- ten_to(drop)
    whole <- gmp::divq.bigz(n, unit)
    rest <- n - whole * unit
    twice <- rest * 2L
    half <- if (twice < unit) -1L else if (twice == unit) 0L else 1L
  }
  if (rest == 0L) return(list(n = whole, exact = TRUE))
  up <- switch(sub("ROUND_", "", rounding, fixed = TRUE),
    CEILING = s == 0,
    FLOOR = s == 1,
    UP = TRUE,
    DOWN = FALSE,
    HALF_UP = half >= 0L,
    HALF_DOWN = half > 0L,
    HALF_EVEN = half > 0L || (half == 0L && whole %% 2L == 1L),
    `05UP` = whole %% 5L == 0L
  )
  list(n = if (up) whole + 1L else whole, exact = FALSE)
}

dec_rescale <- function(a, e, rounding) {
  if (a$k != "") return(a)
  if (a$n != 0L) a$n <- if (a$e >= e) a$n * ten_to(a$e - e) else dec_shorten(a$n, e - a$e, rounding, a$s)$n
  a$e <- e
  a
}

dec_signal <- function(ctx, ...) {
  ctx$signals <- union(ctx$signals, c(...))
  invisible(NULL)
}

dec_fail <- function(ctx, condition = "InvalidOperation") {
  dec_signal(ctx, condition)
  dec_nan()
}

dec_etiny <- function(ctx) ctx$Emin - ctx$prec + 1
dec_etop <- function(ctx) ctx$Emax - ctx$prec + 1

# `a` rounded to the precision and exponent range of the context.
dec_fix <- function(a, ctx) {
  if (a$k != "") return(a)
  etiny <- dec_etiny(ctx)
  etop <- dec_etop(ctx)
  if (a$n == 0L) {
    e <- min(max(a$e, etiny), if (ctx$clamp == 0L) ctx$Emax else etop)
    if (e != a$e) dec_signal(ctx, "Clamped")
    a$e <- e
    return(a)
  }
  overflow <- function() {
    dec_signal(ctx, "Overflow", "Inexact", "Rounded")
    to_infinity <- ctx$rounding %in% c("ROUND_HALF_UP", "ROUND_HALF_EVEN", "ROUND_HALF_DOWN", "ROUND_UP") ||
      ctx$rounding == (if (a$s == 0) "ROUND_CEILING" else "ROUND_FLOOR")
    if (to_infinity) dec_inf(a$s) else dec_value(a$s, ten_to(ctx$prec) - 1L, etop)
  }
  size <- dec_length(a$n)
  lowest <- size + a$e - ctx$prec
  if (lowest > etop) return(overflow())
  subnormal <- lowest < etiny
  if (subnormal) lowest <- etiny
  if (a$e < lowest) {
    short <- dec_shorten(a$n, lowest - a$e, ctx$rounding, a$s)
    n <- short$n
    if (dec_length(n) > ctx$prec) {
      n <- gmp::divq.bigz(n, 10L)
      lowest <- lowest + 1
    }
    if (lowest > etop) return(overflow())
    if (subnormal && !short$exact) dec_signal(ctx, "Underflow")
    if (subnormal) dec_signal(ctx, "Subnormal")
    if (!short$exact) dec_signal(ctx, "Inexact")
    dec_signal(ctx, "Rounded")
    if (n == 0L) dec_signal(ctx, "Clamped")
    return(dec_value(a$s, n, lowest))
  }
  if (subnormal) dec_signal(ctx, "Subnormal")
  if (ctx$clamp == 1L && a$e > etop) {
    dec_signal(ctx, "Clamped")
    return(dec_value(a$s, a$n * ten_to(a$e - etop), etop))
  }
  a
}

# ---- Arithmetic --------------------------------------------------------------

# The NaN that an operation on these values gives, or `NULL`.
dec_nan_result <- function(ctx, ...) {
  values <- list(...)
  kinds <- vapply(values, `[[`, "", "k")
  signaling <- which(kinds == "N")
  if (length(signaling) > 0L) dec_signal(ctx, "InvalidOperation")
  at <- c(signaling, which(kinds == "n"))
  if (length(at) == 0L) return(NULL)
  found <- values[[at[[1L]]]]
  found$k <- "n"
  # A payload keeps the digits that fit.
  room <- ctx$prec - ctx$clamp
  if (dec_length(found$n) > room) found$n <- found$n %% ten_to(room)
  found
}

dec_add <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  if (a$k == "F") return(if (b$k == "F" && a$s != b$s) dec_fail(ctx) else a)
  if (b$k == "F") return(b)
  e <- min(a$e, b$e)
  # The sign of a zero sum of numbers whose signs differ.
  zero_sign <- if (ctx$rounding == "ROUND_FLOOR") 1 else 0
  if (a$n == 0L && b$n == 0L) {
    return(dec_fix(dec_value(if (a$s == b$s) a$s else zero_sign, 0L, e), ctx))
  }
  if (a$n == 0L) return(dec_fix(dec_rescale(b, max(e, b$e - ctx$prec - 1), ctx$rounding), ctx))
  if (b$n == 0L) return(dec_fix(dec_rescale(a, max(e, a$e - ctx$prec - 1), ctx$rounding), ctx))
  # A number far too small to matter only decides the direction of rounding.
  if (a$e < b$e) {
    small <- a
    big <- b
  } else {
    small <- b
    big <- a
  }
  size <- dec_length(big$n)
  e <- big$e + min(-1, size - ctx$prec - 2)
  if (dec_length(small$n) + small$e - 1 < e) {
    small$n <- gmp::as.bigz(1L)
    small$e <- e
  }
  big$n <- big$n * ten_to(big$e - small$e)
  signed <- function(x) if (x$s == 1) -x$n else x$n
  sum <- signed(small) + signed(big)
  s <- if (sum == 0L) zero_sign else if (sum < 0L) 1 else 0
  dec_fix(dec_value(s, abs(sum), small$e), ctx)
}

dec_mul_exact <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  s <- if (a$s == b$s) 0 else 1
  if (a$k == "F" || b$k == "F") return(if (dec_is_zero(a) || dec_is_zero(b)) dec_fail(ctx) else dec_inf(s))
  dec_value(s, a$n * b$n, a$e + b$e)
}

dec_div <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  s <- if (a$s == b$s) 0 else 1
  if (a$k == "F") return(if (b$k == "F") dec_fail(ctx) else dec_inf(s))
  if (b$k == "F") {
    dec_signal(ctx, "Clamped")
    return(dec_value(s, 0L, dec_etiny(ctx)))
  }
  if (b$n == 0L) {
    if (a$n == 0L) return(dec_fail(ctx, "DivisionUndefined"))
    dec_signal(ctx, "DivisionByZero")
    return(dec_inf(s))
  }
  ideal <- a$e - b$e
  if (a$n == 0L) return(dec_fix(dec_value(s, 0L, ideal), ctx))
  shift <- dec_length(b$n) - dec_length(a$n) + ctx$prec + 1
  e <- ideal - shift
  over <- if (shift >= 0) a$n * ten_to(shift) else a$n
  under <- if (shift >= 0) b$n else b$n * ten_to(-shift)
  n <- gmp::divq.bigz(over, under)
  if (n * under != over) {
    # An inexact quotient must not look like a tie.
    if (n %% 5L == 0L) n <- n + 1L
  } else if (e < ideal) {
    zeros <- min(ideal - e, dec_trailing_zeros(n))
    n <- gmp::divq.bigz(n, ten_to(zeros))
    e <- e + zeros
  }
  dec_fix(dec_value(s, n, e), ctx)
}

dec_trailing_zeros <- function(n) {
  digits <- as.character(n)
  nchar(digits) - nchar(sub("0+$", "", digits))
}

# The whole quotient and the remainder of two finite numbers.
dec_divide <- function(a, b, ctx) {
  s <- if (a$s == b$s) 0 else 1
  ideal <- if (b$k == "F") a$e else min(a$e, b$e)
  gap <- dec_adjusted(a) - dec_adjusted(b)
  if (a$n == 0L || b$k == "F" || gap <= -2) {
    return(list(dec_value(s, 0L), dec_rescale(a, ideal, ctx$rounding)))
  }
  if (gap <= ctx$prec) {
    over <- a$n * ten_to(a$e - ideal)
    under <- b$n * ten_to(b$e - ideal)
    q <- gmp::divq.bigz(over, under)
    if (q < ten_to(ctx$prec)) return(list(dec_value(s, q), dec_value(a$s, over - q * under, ideal)))
  }
  failed <- dec_fail(ctx, "DivisionImpossible")
  list(failed, failed)
}

dec_floordiv <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  s <- if (a$s == b$s) 0 else 1
  if (a$k == "F") return(if (b$k == "F") dec_fail(ctx) else dec_inf(s))
  if (dec_is_zero(b)) {
    if (a$n == 0L) return(dec_fail(ctx, "DivisionUndefined"))
    dec_signal(ctx, "DivisionByZero")
    return(dec_inf(s))
  }
  dec_fix(dec_divide(a, b, ctx)[[1L]], ctx)
}

dec_mod <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  if (a$k == "F") return(dec_fail(ctx))
  if (dec_is_zero(b)) return(dec_fail(ctx, if (a$n == 0L) "DivisionUndefined" else "InvalidOperation"))
  dec_fix(dec_divide(a, b, ctx)[[2L]], ctx)
}

dec_remainder_near <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  if (a$k == "F") return(dec_fail(ctx))
  if (dec_is_zero(b)) return(dec_fail(ctx, if (a$n == 0L) "DivisionUndefined" else "InvalidOperation"))
  if (b$k == "F") return(dec_fix(a, ctx))
  ideal <- min(a$e, b$e)
  if (a$n == 0L) return(dec_fix(dec_value(a$s, 0L, ideal), ctx))
  gap <- dec_adjusted(a) - dec_adjusted(b)
  if (gap >= ctx$prec + 1) return(dec_fail(ctx, "DivisionImpossible"))
  if (gap <= -2) return(dec_fix(dec_rescale(a, ideal, ctx$rounding), ctx))
  over <- a$n * ten_to(a$e - ideal)
  under <- b$n * ten_to(b$e - ideal)
  q <- gmp::divq.bigz(over, under)
  rest <- over - q * under
  if (rest * 2L + q %% 2L > under) {
    rest <- rest - under
    q <- q + 1L
  }
  if (q >= ten_to(ctx$prec)) return(dec_fail(ctx, "DivisionImpossible"))
  dec_fix(dec_value(if (rest < 0L) 1 - a$s else a$s, abs(rest), ideal), ctx)
}

dec_sqrt <- function(a, ctx) {
  nan <- dec_nan_result(ctx, a)
  if (!is.null(nan)) return(nan)
  if (a$k == "F" && a$s == 0) return(a)
  if (dec_is_zero(a)) return(dec_fix(dec_value(a$s, 0L, a$e %/% 2), ctx))
  if (a$s == 1) return(dec_fail(ctx))
  size <- dec_length(a$n)
  e <- a$e %/% 2
  if (a$e %% 2 == 1) {
    n <- a$n * 10L
    half <- size %/% 2L + 1L
  } else {
    n <- a$n
    half <- (size + 1L) %/% 2L
  }
  shift <- ctx$prec + 1 - half
  exact <- TRUE
  if (shift >= 0) {
    n <- n * ten_to(2 * shift)
  } else {
    whole <- gmp::divq.bigz(n, ten_to(-2 * shift))
    exact <- whole * ten_to(-2 * shift) == n
    n <- whole
  }
  root <- as_bigz_exact(py_stdlib("math")$isqrt(n))
  e <- e - shift
  if (exact && root * root == n) {
    root <- if (shift >= 0) gmp::divq.bigz(root, ten_to(shift)) else root * ten_to(-shift)
    e <- e + shift
  } else if (root %% 5L == 0L) {
    root <- root + 1L
  }
  half_even <- list2env(as.list(ctx), parent = emptyenv())
  half_even$rounding <- "ROUND_HALF_EVEN"
  result <- dec_fix(dec_value(0, root, e), half_even)
  dec_signal(ctx, half_even$signals)
  result
}

dec_is_integer <- function(a) a$k == "" && (a$e >= 0 || a$n == 0L || dec_trailing_zeros(a$n) >= -a$e)

dec_pow <- function(a, b, ctx) {
  nan <- dec_nan_result(ctx, a, b)
  if (!is.null(nan)) return(nan)
  one <- dec_value(0, 1L)
  if (dec_is_zero(b)) return(if (dec_is_zero(a)) dec_fail(ctx) else one)
  if (!dec_is_integer(b)) refuse_unsupported("powers of 'decimal.Decimal' numbers with an exponent that is not whole")
  power <- dec_whole(b)
  s <- if (a$s == 1 && power %% 2L == 1L) 1 else 0
  if (a$k == "F" || a$n == 0L) {
    return(if ((a$k == "F") == (b$s == 0)) dec_inf(s) else dec_value(s, 0L))
  }
  # CPython rounds half to even with a few more digits first, then as asked.
  wide <- list2env(as.list(ctx), parent = emptyenv())
  wide$prec <- ctx$prec + dec_length(power) + 2 + b$s
  wide$rounding <- "ROUND_HALF_EVEN"
  wide$clamp <- 0L
  wide$Emax <- Inf
  if (as.double(power) * dec_length(a$n) <= 20000) {
    raised <- dec_value(s, gmp::pow.bigz(a$n, as.integer(power)), a$e * as.double(power))
  } else {
    # Too many digits to keep them all.
    raised <- one
    square <- a
    while (power > 0L) {
      if (power %% 2L == 1L) raised <- dec_fix(dec_mul_exact(raised, square, wide), wide)
      power <- gmp::divq.bigz(power, 2L)
      if (power > 0L) square <- dec_fix(dec_mul_exact(square, square, wide), wide)
    }
  }
  raised <- if (b$s == 1) dec_div(one, raised, wide) else dec_fix(raised, wide)
  dec_signal(ctx, wide$signals)
  dec_fix(raised, ctx)
}

# ---- Comparison and other operations -----------------------------------------

# -1, 0 or 1 for two values that are not NaN.
dec_cmp <- function(a, b) {
  direction <- function(x) if (dec_is_zero(x)) 0 else if (x$s == 1) -1 else 1
  sa <- direction(a)
  sb <- direction(b)
  if (sa != sb) return(sign(sa - sb))
  if (sa == 0) return(0)
  if (a$k == "F" || b$k == "F") return(sa * ((a$k == "F") - (b$k == "F")))
  above <- sign(dec_adjusted(a) - dec_adjusted(b))
  if (above != 0) return(sa * above)
  e <- min(a$e, b$e)
  x <- a$n * ten_to(a$e - e)
  y <- b$n * ten_to(b$e - e)
  sa * (if (x == y) 0 else if (x < y) -1 else 1)
}

dec_compare_total <- function(a, b) {
  if (a$s != b$s) return(if (a$s == 1) -1 else 1)
  flip <- if (a$s == 1) -1 else 1
  class_of <- function(x) switch(x$k, N = 1, n = 2, 0)
  above <- sign(class_of(a) - class_of(b))
  if (above != 0) return(flip * above)
  if (class_of(a) > 0) return(flip * (if (a$n == b$n) 0 else if (a$n < b$n) -1 else 1))
  order <- dec_cmp(a, b)
  if (order != 0) order else flip * sign(a$e - b$e)
}

dec_quantize <- function(a, unit, rounding, ctx) {
  nan <- dec_nan_result(ctx, a, unit)
  if (!is.null(nan)) return(nan)
  if (a$k == "F" || unit$k == "F") return(if (a$k == unit$k) a else dec_fail(ctx))
  if (unit$e < dec_etiny(ctx) || unit$e > ctx$Emax) return(dec_fail(ctx))
  if (a$n == 0L) return(dec_fix(dec_value(a$s, 0L, unit$e), ctx))
  fits <- function(x) dec_adjusted(x) <= ctx$Emax && dec_adjusted(x) - unit$e + 1 <= ctx$prec
  if (!fits(a)) return(dec_fail(ctx))
  out <- dec_rescale(a, unit$e, rounding)
  if (!fits(out)) return(dec_fail(ctx))
  if (out$n != 0L && dec_adjusted(out) < ctx$Emin) dec_signal(ctx, "Subnormal")
  if (out$e > a$e) {
    if (dec_cmp(out, a) != 0) dec_signal(ctx, "Inexact")
    dec_signal(ctx, "Rounded")
  }
  dec_fix(out, ctx)
}

dec_normalize <- function(a, ctx) {
  nan <- dec_nan_result(ctx, a)
  if (!is.null(nan)) return(nan)
  a <- dec_fix(a, ctx)
  if (a$k == "F") return(a)
  if (a$n == 0L) return(dec_value(a$s, 0L))
  highest <- if (ctx$clamp == 0L) ctx$Emax else dec_etop(ctx)
  zeros <- max(0, min(dec_trailing_zeros(a$n), highest - a$e))
  dec_value(a$s, gmp::divq.bigz(a$n, ten_to(zeros)), a$e + zeros)
}

dec_to_integral <- function(a, rounding, ctx) {
  nan <- dec_nan_result(ctx, a)
  if (!is.null(nan)) return(nan)
  if (a$k == "F" || a$e >= 0) a else dec_rescale(a, 0, rounding)
}

# The nearest number above (`up`) or below that the context can hold.
dec_next <- function(a, up, ctx) {
  nan <- dec_nan_result(ctx, a)
  if (!is.null(nan)) return(nan)
  if (a$k == "F") {
    if ((a$s == 0) == up) return(a)
    return(dec_value(a$s, ten_to(ctx$prec) - 1L, dec_etop(ctx)))
  }
  quiet <- list2env(as.list(ctx), parent = emptyenv())
  quiet$rounding <- if (up) "ROUND_CEILING" else "ROUND_FLOOR"
  rounded <- dec_fix(a, quiet)
  if (dec_cmp(rounded, a) != 0) return(rounded)
  dec_add(a, dec_value(if (up) 0 else 1, 1L, dec_etiny(ctx) - 1), quiet)
}

dec_extreme <- function(a, b, largest, ctx) {
  if (a$k %in% c("n", "N") || b$k %in% c("n", "N")) {
    if (a$k == "n" && !b$k %in% c("n", "N")) return(dec_fix(b, ctx))
    if (b$k == "n" && !a$k %in% c("n", "N")) return(dec_fix(a, ctx))
    return(dec_nan_result(ctx, a, b))
  }
  order <- dec_cmp(a, b)
  if (order == 0) order <- dec_compare_total(a, b)
  dec_fix(if ((order < 0) == largest) b else a, ctx)
}

# The whole part of a finite number, without its sign.
dec_whole <- function(a) if (a$e >= 0) a$n * ten_to(a$e) else dec_shorten(a$n, -a$e, "ROUND_DOWN", 0)$n

dec_to_int <- function(a) {
  if (a$k == "F") py_raise("OverflowError", "cannot convert Infinity to integer")
  if (a$k != "") py_raise("ValueError", "cannot convert NaN to integer")
  whole <- dec_whole(a)
  normalize_py_int(if (a$s == 1) -whole else whole)
}

dec_round_to_int <- function(a, rounding) dec_to_int(if (a$k == "") dec_rescale(a, max(0, a$e), rounding) else a)

dec_ratio <- function(a) {
  if (a$k == "F") py_raise("OverflowError", "cannot convert Infinity to integer ratio")
  if (a$k != "") py_raise("ValueError", "cannot convert NaN to integer ratio")
  n <- if (a$s == 1) -a$n else a$n
  if (a$e >= 0) list(n = n * ten_to(a$e), d = gmp::as.bigz(1L)) else new_ratio(n, ten_to(-a$e))
}

dec_to_float <- function(a) {
  switch(a$k,
    "F" = if (a$s == 1) -Inf else Inf,
    "n" = NaN,
    "N" = py_raise("ValueError", "cannot convert signaling NaN to float"),
    py_builtin("float")(dec_text(a))
  )
}

# ---- Text --------------------------------------------------------------------

dec_digits <- function(a) as.character(a$n)

dec_text <- function(a, capitals = 1L, eng = FALSE) {
  sign <- if (a$s == 1) "-" else ""
  if (a$k == "F") return(paste0(sign, "Infinity"))
  digits <- dec_digits(a)
  if (a$k != "") return(paste0(sign, if (a$k == "N") "s", "NaN", if (a$n != 0L) digits))
  left <- a$e + nchar(digits)
  point <- if (a$e <= 0 && left > -6) {
    left
  } else if (!eng) {
    1
  } else if (a$n == 0L) {
    (left + 1) %% 3 - 1
  } else {
    (left - 1) %% 3 + 1
  }
  parts <- dec_split(digits, point)
  paste0(
    sign, parts[[1L]], if (nzchar(parts[[2L]])) ".", parts[[2L]],
    if (left != point) sprintf("%s%+.0f", if (capitals == 1L) "E" else "e", left - point)
  )
}

# The digits before and after a decimal point at `point`.
dec_split <- function(digits, point) {
  size <- nchar(digits)
  if (point <= 0) return(c("0", paste0(strrep("0", -point), digits)))
  if (point >= size) return(c(paste0(digits, strrep("0", point - size)), ""))
  c(substr(digits, 1L, point), substring(digits, point + 1))
}

decimal_spec <- "^(?s)(?:(.)?([<>=^]))?([-+ ]?)(z?)(#?)(0?)([0-9]+)?([,_]?)(?:\\.([0-9]+))?([eEfFgGn%]?)$"

dec_format <- function(a, spec, ctx) {
  parts <- regmatches(spec, regexec(decimal_spec, spec, perl = TRUE))[[1L]]
  if (length(parts) == 0L || (nzchar(parts[[3L]]) && nzchar(parts[[7L]]))) {
    py_raise("ValueError", "invalid format string")
  }
  if (!nzchar(parts[[1L]])) return(dec_text(a, ctx$capitals))
  zero_pad <- nzchar(parts[[7L]])
  fill <- if (nzchar(parts[[2L]])) parts[[2L]] else if (zero_pad) "0" else " "
  align <- if (nzchar(parts[[3L]])) parts[[3L]] else if (zero_pad) "=" else ">"
  width <- if (nzchar(parts[[8L]])) as.integer(parts[[8L]]) else 0L
  precision <- if (nzchar(parts[[10L]])) as.integer(parts[[10L]])
  type <- parts[[11L]]
  if (type == "n") type <- "g"
  if (!nzchar(type)) type <- if (ctx$capitals == 1L) "G" else "g"
  percent <- if (type == "%") "%" else ""
  shown_sign <- function() if (a$s == 1) "-" else sub("-", "", parts[[4L]], fixed = TRUE)
  if (a$k != "") {
    body <- dec_text(utils::modifyList(a, list(s = 0)))
    if (zero_pad) {
      fill <- " "
      align <- ">"
    }
    return(pad_number(shown_sign(), paste0(body, percent), fill, align, width))
  }
  if (type == "%") a$e <- a$e + 2
  fixed <- type %in% c("f", "F", "%")
  scientific <- type %in% c("e", "E")
  to_figures <- function(a, figures) {
    if (a$n == 0L || dec_length(a$n) <= figures) {
      if (scientific && a$n != 0L) a <- dec_rescale(a, a$e + dec_length(a$n) - figures, ctx$rounding)
      return(a)
    }
    out <- dec_rescale(a, dec_adjusted(a) + 1 - figures, ctx$rounding)
    if (dec_adjusted(out) != dec_adjusted(a)) out <- dec_rescale(out, dec_adjusted(out) + 1 - figures, ctx$rounding)
    out
  }
  if (!is.null(precision)) {
    a <- if (scientific) {
      to_figures(a, precision + 1L)
    } else if (fixed) {
      dec_rescale(a, -precision, ctx$rounding)
    } else {
      to_figures(a, max(precision, 1L))
    }
  }
  if (a$n == 0L && a$e > 0 && fixed) a$e <- 0
  if (nzchar(parts[[5L]]) && a$n == 0L) a$s <- 0
  digits <- dec_digits(a)
  left <- a$e + nchar(digits)
  point <- if (fixed) {
    left
  } else if (scientific) {
    if (a$n == 0L && !is.null(precision)) 1 - precision else 1
  } else if (a$e <= 0 && left > -6) {
    left
  } else {
    1
  }
  pieces <- dec_split(digits, point)
  separator <- parts[[9L]]
  trailing <- paste0(
    if (nzchar(pieces[[2L]]) || nzchar(parts[[6L]])) ".", pieces[[2L]],
    if (left != point || scientific) sprintf("%s%+.0f", if (type %in% c("E", "G")) "E" else "e", left - point),
    percent
  )
  sign <- shown_sign()
  leading <- pieces[[1L]]
  if (align == "=" && fill == "0") {
    room <- width - nchar(sign) - nchar(trailing)
    if (nzchar(separator)) room <- 3L * room %/% 4L + 1L
    leading <- paste0(strrep("0", max(0L, room - nchar(leading))), leading)
  }
  pad_number(sign, paste0(group_digits(leading, separator), trailing), fill, align, width)
}

decimal_literal <- paste0(
  "^(?i)([-+]?)(?:(?=\\d|\\.\\d)(\\d*)(?:\\.(\\d*))?(?:e([-+]?\\d+))?|(inf(?:inity)?)|(s?)(nan)(\\d*))$"
)

# The value that `text` spells, or `NULL`.
dec_parse <- function(text) {
  text <- gsub("_", "", py_str_method(text, "strip")(), fixed = TRUE)
  parts <- regmatches(text, regexec(decimal_literal, text, perl = TRUE))[[1L]]
  if (length(parts) == 0L) return(NULL)
  s <- if (parts[[2L]] == "-") 1 else 0
  if (nzchar(parts[[6L]])) return(dec_inf(s))
  whole <- function(digits) gmp::as.bigz(if (grepl("[1-9]", digits)) sub("^0+", "", digits) else "0")
  if (nzchar(parts[[8L]])) return(dec_value(s, whole(parts[[9L]]), 0, if (nzchar(parts[[7L]])) "N" else "n"))
  exponent <- if (nzchar(parts[[5L]])) as.double(parts[[5L]]) else 0
  dec_value(s, whole(paste0(parts[[3L]], parts[[4L]])), exponent - nchar(parts[[4L]]))
}

dec_from_float <- function(x) {
  if (is.nan(x)) return(dec_nan())
  s <- if (x < 0 || (x == 0 && 1 / x < 0)) 1 else 0
  if (is.infinite(x)) return(dec_inf(s))
  ratio <- float_ratio(abs(x))
  halvings <- gmp::sizeinbase(ratio$d, 2L) - 1
  dec_value(s, ratio$n * gmp::pow.bigz(gmp::as.bigz(5L), halvings), -halvings)
}

dec_from_parts <- function(x) {
  parts <- coerce_items(x)
  if (length(parts) != 3L) py_raise("ValueError", "argument must be a sequence of length 3")
  s <- data_of(parts[[1L]])
  if (!is_int_like(s) || !s %in% 0:1) py_raise("ValueError", "sign must be an integer with the value 0 or 1")
  digits <- if (inherits(parts[[2L]], c("pyrt_tuple", "pyrt_list"))) py_collect(parts[[2L]])
  valid <- vapply(digits, function(digit) is_int_like(digit) && digit %in% 0:9, logical(1))
  if (is.null(digits) || !all(valid)) py_raise("ValueError", "coefficient must be a tuple of digits")
  exponent <- data_of(parts[[3L]])
  is_special <- is.character(exponent) && exponent %in% c("F", "n", "N")
  if (!is_special && !is_int_like(exponent)) {
    py_raise("ValueError", if (is.character(exponent)) {
      "string argument in the third position must be 'F', 'n' or 'N'"
    } else {
      "exponent must be an integer"
    })
  }
  if (identical(exponent, "F")) return(dec_inf(s))
  text <- sub("^0+(?=.)", "", paste0(c("0", unlist(digits)), collapse = ""), perl = TRUE)
  if (is_special) dec_value(s, text, 0, exponent) else dec_value(s, text, as.double(as.character(exponent)))
}

# The value held by a `Decimal`, or `NULL`.
dec_of <- function(x) {
  if (inherits(x, "pyrt_instance")) get0(".decimal", envir = .subset2(x, "__dict__"), inherits = FALSE)
}

# ---- The module --------------------------------------------------------------

build_decimal_module <- function() {
  decimal_type <- function(name, bases, members = list()) {
    cls <- py_class(name, bases, c(list(`__module__` = "decimal"), members))
    assign("shown_name", paste0("decimal.", name), envir = unwrap_cls(cls))
    cls
  }
  exception <- function(name, ...) decimal_type(name, list(...))
  arithmetic_error <- make_builtin_exc_class("ArithmeticError")
  base <- exception("DecimalException", arithmetic_error)
  conditions <- list(
    DecimalException = base,
    Clamped = exception("Clamped", base),
    InvalidOperation = exception("InvalidOperation", base),
    DivisionByZero = exception("DivisionByZero", base, make_builtin_exc_class("ZeroDivisionError")),
    Inexact = exception("Inexact", base),
    Rounded = exception("Rounded", base),
    Subnormal = exception("Subnormal", base),
    FloatOperation = exception("FloatOperation", base, make_builtin_exc_class("TypeError"))
  )
  conditions$Overflow <- exception("Overflow", conditions$Inexact, conditions$Rounded)
  conditions$Underflow <- exception("Underflow", conditions$Inexact, conditions$Rounded, conditions$Subnormal)
  invalid <- lapply(stats::setNames(nm = decimal_invalid), exception, conditions$InvalidOperation)
  tuple_type <- make_namedtuple("DecimalTuple", c("sign", "digits", "exponent"))

  state <- new.env(parent = emptyenv())
  current <- function() {
    if (is.null(state$context)) state$context <- py_getattr(module$DefaultContext, "copy")()
    state$context
  }
  setting <- function(context, name) get(name, envir = .subset2(context, "__dict__"), inherits = FALSE)

  # Runs `operation` under the limits of `context`, then sets the flags of the
  # signals it gave and raises those that are trapped.
  with_context <- function(context, operation) {
    if (is.null(context)) {
      context <- current()
    } else if (!inherits(context, "pyrt_instance") || !py_isinstance(context, context_class)) {
      py_raise("TypeError", "optional argument must be a context")
    }
    ctx <- new.env(parent = emptyenv())
    for (name in c("prec", "rounding", "Emin", "Emax", "capitals", "clamp")) {
      assign(name, setting(context, name), envir = ctx)
    }
    ctx$signals <- character()
    result <- operation(ctx)
    if (length(ctx$signals) > 0L) report(context, ctx$signals)
    result
  }
  report <- function(context, given) {
    signals <- ifelse(given %in% decimal_invalid, "InvalidOperation", given)
    flags <- setting(context, "flags")
    traps <- setting(context, "traps")
    trapped <- character()
    for (name in intersect(decimal_signals, signals)) {
      flags$set(conditions[[name]], TRUE)
      if (py_bool(py_getitem(traps, conditions[[name]]))) trapped <- c(trapped, name)
    }
    if (length(trapped) == 0L) return(invisible(NULL))
    shown <- lapply(trapped, function(name) {
      special <- intersect(decimal_invalid, given)
      if (name == "InvalidOperation" && length(special) > 0L) invalid[[special[[1L]]]] else conditions[[name]]
    })
    py_raise(conditions[[trapped[[1L]]]](py_list(shown)))
  }

  of <- function(self) get(".decimal", envir = .subset2(self, "__dict__"), inherits = FALSE)
  make <- function(value, cls = env) {
    out <- new_instance(cls)
    assign(".decimal", value, envir = .subset2(out, "__dict__"))
    out
  }
  # A `Decimal` or `int` operand, or `NULL`.
  operand <- function(x) {
    held <- dec_of(x)
    if (!is.null(held)) return(held)
    x <- data_of(x)
    if (is.logical(x) || is_int_like(x)) dec_from_int(x)
  }
  needed <- function(x) {
    value <- operand(x)
    if (is.null(value)) py_raise("TypeError", sprintf("conversion from %s to Decimal is not supported", type_label(x)))
    value
  }
  convert <- function(x, context) {
    held <- operand(x)
    if (!is.null(held)) return(held)
    x <- data_of(x)
    if (is.character(x)) {
      value <- dec_parse(x)
      return(if (is.null(value)) with_context(context, function(ctx) dec_fail(ctx, "ConversionSyntax")) else value)
    }
    if (is.double(x)) {
      with_context(context, function(ctx) dec_signal(ctx, "FloatOperation"))
      return(dec_from_float(x))
    }
    if (inherits(x, c("pyrt_tuple", "pyrt_list"))) return(dec_from_parts(x))
    needed(x)
  }

  # Operators give `NotImplemented` for other types; the methods with a name
  # raise, and take a context.
  binary <- function(operation) {
    run <- function(a, b, context = NULL) make(with_context(context, function(ctx) operation(a, b, ctx)))
    list(
      forward = function(self, other) {
        b <- operand(other)
        if (is.null(b)) not_implemented else run(of(self), b)
      },
      reflected = function(self, other) {
        a <- operand(other)
        if (is.null(a)) not_implemented else run(a, of(self))
      },
      method = function(self, other, context = NULL) run(of(self), needed(other), context)
    )
  }
  unary <- function(operation) {
    function(self, context = NULL) make(with_context(context, function(ctx) operation(of(self), ctx)))
  }
  sub <- function(a, b, ctx) dec_add(a, if (b$k %in% c("n", "N")) b else dec_negate(b), ctx)
  mul <- function(a, b, ctx) dec_fix(dec_mul_exact(a, b, ctx), ctx)
  finite_plus <- function(a, ctx) {
    nan <- dec_nan_result(ctx, a)
    if (!is.null(nan)) return(nan)
    if (dec_is_zero(a) && ctx$rounding != "ROUND_FLOOR") a$s <- 0
    dec_fix(a, ctx)
  }
  minus <- function(a, ctx) finite_plus(if (a$k %in% c("n", "N")) a else dec_negate(a), ctx)
  absolute <- function(a, ctx) if (a$s == 1) minus(a, ctx) else finite_plus(a, ctx)
  compare <- function(a, b, ctx) {
    nan <- dec_nan_result(ctx, a, b)
    if (is.null(nan)) dec_from_int(as.integer(dec_cmp(a, b))) else nan
  }
  operators <- list(
    add = binary(dec_add), sub = binary(sub), mul = binary(mul), truediv = binary(dec_div),
    floordiv = binary(dec_floordiv), mod = binary(dec_mod)
  )
  methods <- list()
  for (name in names(operators)) {
    methods[[sprintf("__%s__", name)]] <- operators[[name]]$forward
    methods[[sprintf("__r%s__", name)]] <- operators[[name]]$reflected
  }
  both <- function(a, b, context = NULL) {
    parts <- with_context(context, function(ctx) list(dec_floordiv(a, b, ctx), dec_mod(a, b, ctx)))
    py_tuple(lapply(parts, make))
  }
  power <- binary(dec_pow)
  rich <- function(test, ordered = TRUE) {
    function(self, other) {
      a <- of(self)
      b <- operand(other)
      if (is.null(b)) {
        value <- data_of(other)
        if (is.double(value)) {
          with_context(NULL, function(ctx) dec_signal(ctx, "FloatOperation"))
          b <- dec_from_float(value)
        } else if (!is.null(ratio <- ratio_of(other))) {
          b <- dec_value(if (ratio$n < 0L) 1 else 0, abs(ratio$n))
          a$n <- a$n * ratio$d
        } else {
          return(not_implemented)
        }
      }
      if (any(c(a$k, b$k) %in% c("n", "N"))) {
        if (ordered || "N" %in% c(a$k, b$k)) with_context(NULL, dec_fail)
        return(FALSE)
      }
      test(dec_cmp(a, b))
    }
  }
  rounding_or <- function(rounding, ctx) {
    if (is.null(rounding)) return(ctx$rounding)
    check_rounding(rounding)
  }
  check_rounding <- function(rounding) {
    if (!is.character(rounding) || !rounding %in% decimal_rounding_modes) {
      py_raise("TypeError", paste0(
        "valid values for rounding are:\n  [ROUND_CEILING, ROUND_FLOOR, ROUND_UP, ROUND_DOWN,\n",
        "   ROUND_HALF_UP, ROUND_HALF_DOWN, ROUND_HALF_EVEN,\n   ROUND_05UP]"
      ))
    }
    rounding
  }
  to_integral <- function(self, rounding = NULL, context = NULL) {
    make(with_context(context, function(ctx) dec_to_integral(of(self), rounding_or(rounding, ctx), ctx)))
  }
  number_class <- function(self, context = NULL) {
    a <- of(self)
    if (a$k %in% c("n", "N")) return(if (a$k == "n") "NaN" else "sNaN")
    kind <- if (a$k == "F") {
      "Infinity"
    } else if (a$n == 0L) {
      "Zero"
    } else {
      with_context(context, function(ctx) if (dec_adjusted(a) < ctx$Emin) "Subnormal" else "Normal")
    }
    paste0(if (a$s == 1) "-" else "+", kind)
  }
  is_kind <- function(...) {
    kinds <- c(...)
    function(self) of(self)$k %in% kinds
  }
  same <- function(self, ...) make(of(self))

  methods <- c(methods, list(
    `__new__` = function(cls, value = "0", context = NULL) make(convert(value, context), unwrap_cls(cls)),
    `__reduce__` = function(self) py_tuple(list(py_type(self), py_tuple(list(py_str(self))))),
    from_float = py_classmethod(function(cls, f) {
      value <- data_of(f)
      if (!is.double(value) && !is_int_like(value) && !is.logical(value)) {
        py_raise("TypeError", "argument must be int or float")
      }
      cls(make(if (is.double(value)) dec_from_float(value) else dec_from_int(value)))
    }),
    from_number = py_classmethod(function(cls, number) {
      if (is.character(data_of(number)) || inherits(number, c("pyrt_tuple", "pyrt_list"))) {
        py_raise("TypeError", sprintf("Cannot convert %s to Decimal", py_repr(number)))
      }
      cls(number)
    }),
    real = py_property(function(self) self),
    imag = py_property(function(self) make(dec_value(0, 0L))),
    conjugate = function(self) self,
    canonical = function(self) self,
    `__divmod__` = function(self, other) {
      b <- operand(other)
      if (is.null(b)) not_implemented else both(of(self), b)
    },
    `__rdivmod__` = function(self, other) {
      a <- operand(other)
      if (is.null(a)) not_implemented else both(a, of(self))
    },
    `__pow__` = function(self, other, modulo = NULL) {
      if (!is.null(modulo)) refuse_unsupported("pow() of 'decimal.Decimal' with a modulus")
      power$forward(self, other)
    },
    `__rpow__` = power$reflected,
    `__neg__` = unary(minus),
    `__pos__` = unary(finite_plus),
    `__abs__` = unary(absolute),
    `__eq__` = rich(function(order) order == 0, ordered = FALSE),
    `__lt__` = rich(function(order) order < 0),
    `__le__` = rich(function(order) order <= 0),
    `__gt__` = rich(function(order) order > 0),
    `__ge__` = rich(function(order) order >= 0),
    `__bool__` = function(self) !dec_is_zero(of(self)),
    `__int__` = function(self) dec_to_int(of(self)),
    `__trunc__` = function(self) dec_to_int(of(self)),
    `__floor__` = function(self) dec_round_to_int(of(self), "ROUND_FLOOR"),
    `__ceil__` = function(self) dec_round_to_int(of(self), "ROUND_CEILING"),
    `__round__` = function(self, ndigits = NULL) {
      if (is.null(ndigits)) return(dec_round_to_int(of(self), "ROUND_HALF_EVEN"))
      unit <- dec_value(0, 1L, -as.double(index_value(ndigits)))
      make(with_context(NULL, function(ctx) dec_quantize(of(self), unit, "ROUND_HALF_EVEN", ctx)))
    },
    `__float__` = function(self) dec_to_float(of(self)),
    `__complex__` = function(self) complex(real = dec_to_float(of(self)), imaginary = 0),
    `__hash__` = function(self) {
      a <- of(self)
      switch(a$k,
        "F" = if (a$s == 1) -314159L else 314159L,
        "n" = py_builtin("id")(self),
        "N" = py_raise("TypeError", "Cannot hash a signaling NaN value"),
        rational_hash(dec_ratio(a))
      )
    },
    `__copy__` = function(self) self,
    `__deepcopy__` = function(self, memo = NULL) self,
    `__repr__` = function(self) sprintf("Decimal('%s')", dec_text(of(self), setting(current(), "capitals"))),
    `__str__` = function(self) dec_text(of(self), setting(current(), "capitals")),
    `__format__` = function(self, format_spec, override = NULL) {
      if (!is.null(override)) refuse_unsupported("the 'override' argument of 'decimal.Decimal.__format__'")
      with_context(NULL, function(ctx) dec_format(of(self), data_of(format_spec), ctx))
    },
    adjusted = function(self) if (of(self)$k == "") normalize_py_int(gmp::as.bigz(dec_adjusted(of(self)))) else 0L,
    as_integer_ratio = function(self) {
      ratio <- dec_ratio(of(self))
      py_tuple(list(normalize_py_int(ratio$n), normalize_py_int(ratio$d)))
    },
    as_tuple = function(self) {
      a <- of(self)
      no_payload <- a$k %in% c("n", "N") && a$n == 0L
      digits <- if (no_payload) list() else as.list(as.integer(strsplit(dec_digits(a), "")[[1L]]))
      tuple_type(as.integer(a$s), py_tuple(digits), if (a$k == "") normalize_py_int(gmp::as.bigz(a$e)) else a$k)
    },
    compare = binary(compare)$method,
    compare_total = function(self, other, context = NULL) {
      make(dec_from_int(as.integer(dec_compare_total(of(self), needed(other)))))
    },
    copy_abs = function(self) make(utils::modifyList(of(self), list(s = 0))),
    copy_negate = function(self) make(dec_negate(of(self))),
    copy_sign = function(self, other, context = NULL) make(utils::modifyList(of(self), list(s = needed(other)$s))),
    fma = function(self, other, third, context = NULL) {
      make(with_context(context, function(ctx) {
        dec_add(dec_mul_exact(of(self), needed(other), ctx), needed(third), ctx)
      }))
    },
    is_canonical = function(self) TRUE,
    is_finite = is_kind(""),
    is_infinite = is_kind("F"),
    is_nan = is_kind("n", "N"),
    is_qnan = is_kind("n"),
    is_snan = is_kind("N"),
    is_signed = function(self) of(self)$s == 1,
    is_zero = function(self) dec_is_zero(of(self)),
    is_normal = function(self, context = NULL) grepl("Normal$", number_class(self, context)),
    is_subnormal = function(self, context = NULL) grepl("Subnormal$", number_class(self, context)),
    logb = unary(function(a, ctx) {
      nan <- dec_nan_result(ctx, a)
      if (!is.null(nan)) return(nan)
      if (a$k == "F") return(dec_inf())
      if (a$n == 0L) {
        dec_signal(ctx, "DivisionByZero")
        return(dec_inf(1))
      }
      dec_fix(dec_from_int(gmp::as.bigz(dec_adjusted(a))), ctx)
    }),
    max = binary(function(a, b, ctx) dec_extreme(a, b, TRUE, ctx))$method,
    min = binary(function(a, b, ctx) dec_extreme(a, b, FALSE, ctx))$method,
    next_minus = unary(function(a, ctx) dec_next(a, FALSE, ctx)),
    next_plus = unary(function(a, ctx) dec_next(a, TRUE, ctx)),
    normalize = unary(dec_normalize),
    number_class = number_class,
    quantize = function(self, exp, rounding = NULL, context = NULL) {
      unit <- needed(exp)
      make(with_context(context, function(ctx) dec_quantize(of(self), unit, rounding_or(rounding, ctx), ctx)))
    },
    radix = function(self) make(dec_from_int(10L)),
    remainder_near = binary(dec_remainder_near)$method,
    same_quantum = function(self, other, context = NULL) {
      a <- of(self)
      b <- needed(other)
      if (a$k == "" && b$k == "") return(a$e == b$e)
      tolower(a$k) == tolower(b$k)
    },
    scaleb = binary(function(a, b, ctx) {
      nan <- dec_nan_result(ctx, a, b)
      if (!is.null(nan)) return(nan)
      if (b$k != "" || b$e != 0 || b$n > 2 * (ctx$Emax + ctx$prec)) return(dec_fail(ctx))
      a$e <- a$e + as.double(b$n) * (if (b$s == 1) -1 else 1)
      dec_fix(a, ctx)
    })$method,
    sqrt = unary(dec_sqrt),
    to_eng_string = function(self, context = NULL) dec_text(of(self), setting(current(), "capitals"), eng = TRUE),
    to_integral = to_integral,
    to_integral_value = to_integral,
    to_integral_exact = function(self, rounding = NULL, context = NULL) {
      make(with_context(context, function(ctx) {
        a <- of(self)
        out <- dec_to_integral(a, rounding_or(rounding, ctx), ctx)
        if (a$k == "" && a$n != 0L && a$e < 0) dec_signal(ctx, "Rounded", if (dec_cmp(a, out) != 0) "Inexact")
        out
      }))
    }
  ))
  not_available <- function(class, name) {
    label <- sprintf("'decimal.%s.%s'", class, name)
    function(self, ...) refuse_unsupported(label)
  }
  unavailable <- c(
    "exp", "ln", "log10", "logical_and", "logical_or", "logical_xor", "logical_invert", "rotate", "shift",
    "next_toward", "max_mag", "min_mag", "compare_signal", "compare_total_mag"
  )
  for (name in unavailable) methods[[name]] <- not_available("Decimal", name)

  decimal_class <- decimal_type("Decimal", list(), methods)
  env <- unwrap_cls(decimal_class)
  # Equal numbers must find each other in a `dict`, whatever their type.
  env$hash_key <- function(self) {
    a <- of(self)
    if (a$k == "F") return(hash_key(dec_to_float(a)))
    if (a$k == "n") return(paste0("decimal-nan:", py_builtin("id")(self)))
    if (a$k == "N") py_raise("TypeError", "Cannot hash a signaling NaN value")
    ratio_key(dec_ratio(a))
  }

  # ---- Contexts ----

  settings <- c("prec", "rounding", "Emin", "Emax", "capitals", "clamp", "flags", "traps")
  set <- function(self, name, value) assign(name, value, envir = .subset2(self, "__dict__"))
  signal_dict <- function(on) {
    out <- py_dict()
    is_dict <- inherits(on, "pyrt_dict")
    chosen <- if (is_dict) NULL else py_collect(on)
    for (name in decimal_shown_signals) {
      condition <- conditions[[name]]
      out$set(condition, if (is_dict) {
        py_bool(py_getitem(on, condition))
      } else {
        any(vapply(chosen, function(x) same_class(unwrap_cls(x), unwrap_cls(condition)), logical(1)))
      })
    }
    out
  }
  limits <- list(
    prec = c(1, 999999999999999999), Emin = c(-999999999999999999, 0), Emax = c(0, 999999999999999999),
    capitals = c(0, 1), clamp = c(0, 1)
  )
  limit_text <- c(
    prec = "[1, MAX_PREC]", Emin = "[MIN_EMIN, 0]", Emax = "[0, MAX_EMAX]", capitals = "[0, 1]", clamp = "[0, 1]"
  )
  set_checked <- function(self, name, value) {
    value <- data_of(value)
    if (name %in% names(limits)) {
      if (!is_int_like(value)) py_raise("TypeError", "an integer is required")
      number <- as.double(as.character(value))
      if (number < limits[[name]][[1L]] || number > limits[[name]][[2L]]) {
        py_raise("ValueError", sprintf(
          "valid %s for %s %s %s", if (name %in% c("capitals", "clamp")) "values" else "range", name,
          if (name %in% c("capitals", "clamp")) "are" else "is", limit_text[[name]]
        ))
      }
      value <- number
    } else if (name == "rounding") {
      check_rounding(value)
    } else if (name %in% c("flags", "traps")) {
      value <- signal_dict(value)
    } else {
      py_raise("AttributeError", sprintf("'decimal.Context' object has no attribute '%s'", name))
    }
    set(self, name, value)
    py_none()
  }
  raised <- function(self, name) {
    held <- setting(self, name)
    decimal_shown_signals[vapply(decimal_shown_signals, function(signal) {
      py_bool(py_getitem(held, conditions[[signal]]))
    }, logical(1))]
  }
  # A context's own methods work on any `Decimal` or `int`.
  through <- function(name) {
    method <- methods[[name]]
    function(self, a, ...) method(make(needed(a)), ..., context = self)
  }
  through_binary <- function(operation) {
    method <- binary(operation)$method
    function(self, a, b) method(make(needed(a)), b, context = self)
  }
  through_unary <- function(operation) function(self, a) unary(operation)(make(needed(a)), context = self)
  clear <- function(name) {
    function(self) {
      set(self, name, signal_dict(py_list()))
      py_none()
    }
  }
  copy_context <- function(self) {
    do.call(context_class, stats::setNames(lapply(settings, function(name) as_setting(self, name)), settings))
  }
  as_setting <- function(self, name) {
    value <- setting(self, name)
    if (is.double(value)) normalize_py_int(gmp::as.bigz(sprintf("%.0f", value))) else value
  }
  context_methods <- list(
    `__init__` = function(self, prec = NULL, rounding = NULL, Emin = NULL, Emax = NULL, capitals = NULL,
                          clamp = NULL, flags = NULL, traps = NULL) {
      given <- list(
        prec = prec, rounding = rounding, Emin = Emin, Emax = Emax, capitals = capitals, clamp = clamp,
        flags = flags, traps = traps
      )
      defaults <- list(
        prec = 28L, rounding = "ROUND_HALF_EVEN", Emin = -999999L, Emax = 999999L, capitals = 1L, clamp = 0L,
        flags = py_list(), traps = py_list(conditions[c("InvalidOperation", "DivisionByZero", "Overflow")])
      )
      base <- get0("DefaultContext", envir = module, inherits = FALSE)
      if (!is.null(base)) {
        for (name in setdiff(settings, "flags")) defaults[[name]] <- as_setting(base, name)
      }
      for (name in settings) set_checked(self, name, if (is.null(given[[name]])) defaults[[name]] else given[[name]])
      py_none()
    },
    `__setattr__` = set_checked,
    `__repr__` = function(self) {
      listed <- function(name) paste(raised(self, name), collapse = ", ")
      number <- function(name) sprintf("%s=%.0f", name, setting(self, name))
      sprintf(
        "Context(%s, rounding=%s, %s, %s, %s, %s, flags=[%s], traps=[%s])", number("prec"), setting(self, "rounding"),
        number("Emin"), number("Emax"), number("capitals"), number("clamp"), listed("flags"), listed("traps")
      )
    },
    copy = copy_context,
    `__copy__` = copy_context,
    clear_flags = clear("flags"),
    clear_traps = clear("traps"),
    Etiny = function(self) as.integer(setting(self, "Emin") - setting(self, "prec") + 1),
    Etop = function(self) as.integer(setting(self, "Emax") - setting(self, "prec") + 1),
    radix = function(self) make(dec_from_int(10L)),
    create_decimal = function(self, num = "0") {
      value <- convert(num, self)
      make(with_context(self, function(ctx) {
        too_long <- value$k %in% c("n", "N") && dec_length(value$n) > ctx$prec - ctx$clamp
        if (too_long) dec_fail(ctx, "ConversionSyntax") else dec_fix(value, ctx)
      }))
    },
    create_decimal_from_float = function(self, f) {
      make(with_context(self, function(ctx) dec_fix(dec_from_float(as.double(data_of(f))), ctx)))
    },
    add = through_binary(dec_add),
    subtract = through_binary(sub),
    multiply = through_binary(mul),
    divide = through_binary(dec_div),
    divide_int = through_binary(dec_floordiv),
    remainder = through_binary(dec_mod),
    power = function(self, a, b, modulo = NULL) {
      if (!is.null(modulo)) refuse_unsupported("pow() of 'decimal.Decimal' with a modulus")
      power$method(make(needed(a)), b, context = self)
    },
    divmod = function(self, x, y) both(needed(x), needed(y), self),
    abs = through_unary(absolute),
    minus = through_unary(minus),
    plus = through_unary(finite_plus),
    to_sci_string = function(self, x) dec_text(needed(x), setting(self, "capitals")),
    to_eng_string = function(self, x) dec_text(needed(x), setting(self, "capitals"), eng = TRUE),
    number_class = through("number_class"),
    fma = function(self, a, b, c) methods$fma(make(needed(a)), b, c, context = self),
    quantize = function(self, a, b) methods$quantize(make(needed(a)), b, context = self)
  )
  shared <- c(
    "sqrt", "normalize", "compare", "compare_total", "max", "min", "next_plus", "next_minus", "logb",
    "remainder_near", "scaleb", "same_quantum", "to_integral_value", "to_integral_exact", "is_normal", "is_subnormal"
  )
  for (name in shared) context_methods[[name]] <- through(name)
  for (name in unavailable) context_methods[[name]] <- not_available("Context", name)
  # The settings are whole numbers to Python.
  for (name in names(limits)) {
    context_methods[[name]] <- local({
      own <- name
      py_property(function(self) as_setting(self, own), function(self, value) set_checked(self, own, value))
    })
  }
  context_class <- decimal_type("Context", list(), context_methods)

  module <- make_mod_env(
    Decimal = decimal_class,
    DecimalTuple = tuple_type,
    Context = context_class,
    getcontext = current,
    setcontext = function(context) {
      if (!py_isinstance(context, context_class)) py_raise("TypeError", "argument must be a context")
      constant <- list(module$DefaultContext, module$BasicContext, module$ExtendedContext)
      state$context <- if (any(vapply(constant, identical, logical(1), context))) copy_context(context) else context
      py_none()
    },
    HAVE_THREADS = TRUE,
    HAVE_CONTEXTVAR = TRUE,
    MAX_PREC = normalize_py_int(gmp::as.bigz("999999999999999999")),
    MAX_EMAX = normalize_py_int(gmp::as.bigz("999999999999999999")),
    MIN_EMIN = normalize_py_int(gmp::as.bigz("-999999999999999999")),
    MIN_ETINY = normalize_py_int(gmp::as.bigz("-1999999999999999997"))
  )
  for (name in names(conditions)) assign(name, conditions[[name]], envir = module)
  for (name in decimal_rounding_modes) assign(name, name, envir = module)
  module$DefaultContext <- context_class()
  strict <- py_list(conditions[c("Clamped", "InvalidOperation", "DivisionByZero", "Overflow", "Underflow")])
  module$BasicContext <- context_class(prec = 9L, rounding = "ROUND_HALF_UP", traps = strict)
  module$ExtendedContext <- context_class(prec = 9L, traps = py_list())
  manager <- decimal_type("ContextManager", list(), list(
    `__init__` = function(self, context) {
      assign(".new", context, envir = .subset2(self, "__dict__"))
      py_none()
    },
    `__enter__` = function(self) {
      held <- .subset2(self, "__dict__")
      assign(".old", current(), envir = held)
      state$context <- held$.new
      held$.new
    },
    `__exit__` = function(self, ...) {
      state$context <- .subset2(self, "__dict__")$.old
      FALSE
    }
  ))
  module$localcontext <- function(ctx = NULL, ...) {
    context <- copy_context(if (is.null(ctx)) current() else ctx)
    changes <- list(...)
    for (name in names(changes)) set_checked(context, name, changes[[name]])
    manager(context)
  }
  module
}
