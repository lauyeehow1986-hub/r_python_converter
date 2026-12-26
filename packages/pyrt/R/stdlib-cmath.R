# `cmath`, after the algorithms of CPython's `cmathmodule.c`.

# Results for arguments that are not finite, two letters for each: rows for the
# real part -Inf, negative, -0, 0, positive, Inf and NaN, and the same columns for
# the imaginary part. `E` is a domain error and `.` a finite argument.
cmath_special <- c(
  acos = "tipipipjpjtjnihi........hjnnhi........hjhnhi........hjhnhi........hjnnfi0i0i0j0jfjnininnnnnnnnnjnn",
  acosh = "isiqiqipipitinig........ihnnig........ihnhig........ihnhig........ihnnieizizi0i0ifininnnnnnnnninnn",
  asinh = "jejzjzj0j0jfjnjg........jhnnjg........jhnnig........ihnnig........ihnnieizizi0i0ifininnnnzn0nninnn",
  atanh = "zgzgzgzhzhzhznzg........zhnnzg........zhzn0g........0h0n0g........0hnn0g0g0g0h0h0h0n0gnnnnnnnn0hnn",
  cosh = "EEiii0izijEEinEE........EEnnEE........EEn0EE........EEn0EE........EEnnEEijizi0iiEEinnnnnn0n0nnnnnn",
  exp = "000z0z00000000EE........EEnnEE........EEnnEE........EEnnEE........EEnnEEijizi0iiEEinnnnnnzn0nnnnnn",
  log = "isiqiqipipitinig........ihnnig........ihnnig........ihnnig........ihnnieizizi0i0ifininnnnnnnnninnn",
  sinh = "EEjjjzj0jiEEinEE........EEnnEE........EE0nEE........EE0nEE........EEnnEEijizi0iiEEinnnnnnzn0nnnnnn",
  sqrt = "ij0j0j0i0iiiniij........iinnij........iinnij........iinnij........iinnijizizi0i0iiinijnnnnnnnniinn",
  tanh = "m0mzmzm0m0m0m0EE........EEnnEE........EEznEE........EE0nEE........EEnn101z1z10101010nnnnnzn0nnnnnn",
  rect = "EEjij0jzjjEEinEE........EEnn00........000000........0000EE........EEnnEEijizi0iiEEinnnnnn0n0nnnnnn"
)

cmath_letters <- c(
  `0` = 0, z = -0, `1` = 1, m = -1, i = Inf, j = -Inf, n = NaN, p = pi, q = -pi, h = pi / 2, g = -pi / 2,
  f = pi / 4, e = -pi / 4, t = 0.75 * pi, s = -0.75 * pi
)

complex_norm <- function(x, y) .Call(ffi_math_norm, c(x, y))

copy_sign <- function(x, y) if (y < 0 || (y == 0 && 1 / y < 0)) -abs(x) else abs(x)

cmath_class <- function(x) {
  if (is.nan(x)) return(7L)
  if (is.infinite(x)) return(if (x < 0) 1L else 6L)
  if (x == 0) return(if (1 / x < 0) 3L else 4L)
  if (x < 0) 2L else 5L
}

cmath_special_value <- function(name, re, im) {
  # With an infinite real part, the angle gives the signs.
  if (is.infinite(re) && is.finite(im) && im != 0) {
    turned <- function(size, up = 1, side = 1) c(copy_sign(size, cos(im) * up), copy_sign(size, sin(im) * side))
    out <- switch(name,
      exp = turned(if (re > 0) Inf else 0),
      cosh = turned(Inf, 1, sign(re)),
      sinh = turned(Inf, sign(re), 1),
      rect = turned(Inf, sign(re), sign(re)),
      tanh = c(sign(re), copy_sign(0, sin(im) * cos(im)))
    )
    if (!is.null(out)) return(out)
  }
  at <- 14L * (cmath_class(re) - 1L) + 2L * (cmath_class(im) - 1L) + 1L
  letters <- strsplit(substr(cmath_special[[name]], at, at + 1L), "")[[1L]]
  if (letters[[1L]] == "E") math_domain_error()
  unname(cmath_letters[letters])
}

# The functions below take and return the real and imaginary parts.
cmath_parts <- function() {
  large <- .Machine$double.xmax / 4
  log_large <- log(large)
  small <- .Machine$double.xmin
  checked <- function(out) {
    if (any(is.infinite(out))) math_range_error()
    out
  }
  finite <- function(name, fn) {
    function(re, im) if (is.finite(re) && is.finite(im)) fn(re, im) else cmath_special_value(name, re, im)
  }
  # f(z) of an odd function from its hyperbolic counterpart: -i * g(i * z).
  turned <- function(fn) {
    function(re, im) {
      out <- fn(-im, re)
      c(out[[2L]], -out[[1L]])
    }
  }
  root <- finite("sqrt", function(re, im) {
    if (re == 0 && im == 0) return(c(0, im))
    ax <- abs(re)
    ay <- abs(im)
    if (ax < small && ay < small) {
      s <- sqrt(ax * 2^53 + complex_norm(ax * 2^53, ay * 2^53)) * 2^-27
    } else {
      s <- 2 * sqrt(ax / 8 + complex_norm(ax / 8, ay / 8))
    }
    d <- ay / (2 * s)
    if (re >= 0) c(s, copy_sign(d, im)) else c(d, copy_sign(s, im))
  })
  is_large <- function(re, im) abs(re) > large || abs(im) > large
  large_log <- function(re, im) log(complex_norm(re / 2, im / 2)) + 2 * log(2)
  acos <- finite("acos", function(re, im) {
    if (is_large(re, im)) {
      size <- large_log(re, im)
      return(c(atan2(abs(im), re), if (re < 0) -copy_sign(size, im) else copy_sign(size, -im)))
    }
    s1 <- root(1 - re, -im)
    s2 <- root(1 + re, im)
    c(2 * atan2(s1[[1L]], s2[[1L]]), asinh(s2[[1L]] * s1[[2L]] - s2[[2L]] * s1[[1L]]))
  })
  acosh <- finite("acosh", function(re, im) {
    if (is_large(re, im)) return(c(large_log(re, im), atan2(im, re)))
    s1 <- root(re - 1, im)
    s2 <- root(re + 1, im)
    c(base::asinh(s1[[1L]] * s2[[1L]] + s1[[2L]] * s2[[2L]]), 2 * atan2(s1[[2L]], s2[[1L]]))
  })
  arsinh <- finite("asinh", function(re, im) {
    if (is_large(re, im)) return(c(copy_sign(large_log(re, im), re), atan2(im, abs(re))))
    s1 <- root(1 + im, -re)
    s2 <- root(1 - im, re)
    c(base::asinh(s1[[1L]] * s2[[2L]] - s2[[1L]] * s1[[2L]]), atan2(im, s1[[1L]] * s2[[1L]] - s1[[2L]] * s2[[2L]]))
  })
  artanh <- finite("atanh", function(re, im) {
    if (re < 0 || (re == 0 && 1 / re < 0)) return(-artanh(-re, -im))
    ay <- abs(im)
    if (re > sqrt(large) || ay > sqrt(large)) {
      h <- complex_norm(re / 2, ay / 2)
      return(c(re / 4 / h / h, -copy_sign(pi / 2, -im)))
    }
    if (re == 1 && ay < sqrt(small)) {
      if (ay == 0) math_domain_error()
      return(c(-log(sqrt(ay) / sqrt(complex_norm(ay, 2))), copy_sign(atan2(2, -ay) / 2, im)))
    }
    c(log1p(4 * re / ((1 - re)^2 + ay * ay)) / 4, -atan2(-2 * im, (1 - re) * (1 + re) - ay * ay) / 2)
  })
  exp <- finite("exp", function(re, im) {
    if (re > log_large) {
      size <- base::exp(re - 1)
      return(checked(c(size * cos(im) * base::exp(1), size * sin(im) * base::exp(1))))
    }
    size <- base::exp(re)
    checked(c(size * cos(im), size * sin(im)))
  })
  cosh <- finite("cosh", function(re, im) {
    if (abs(re) > log_large) {
      near <- re - copy_sign(1, re)
      return(checked(c(cos(im) * base::cosh(near) * base::exp(1), sin(im) * base::sinh(near) * base::exp(1))))
    }
    checked(c(cos(im) * base::cosh(re), sin(im) * base::sinh(re)))
  })
  sinh <- finite("sinh", function(re, im) {
    if (abs(re) > log_large) {
      near <- re - copy_sign(1, re)
      return(checked(c(cos(im) * base::sinh(near) * base::exp(1), sin(im) * base::cosh(near) * base::exp(1))))
    }
    checked(c(cos(im) * base::sinh(re), sin(im) * base::cosh(re)))
  })
  tanh <- finite("tanh", function(re, im) {
    if (abs(re) > log_large) return(c(copy_sign(1, re), 4 * sin(im) * cos(im) * base::exp(-2 * abs(re))))
    tx <- base::tanh(re)
    ty <- tan(im)
    cx <- 1 / base::cosh(re)
    both <- tx * ty
    under <- 1 + both * both
    c(tx * (1 + ty * ty) / under, ty / under * cx * cx)
  })
  log <- finite("log", function(re, im) {
    ax <- abs(re)
    ay <- abs(im)
    if (is_large(re, im)) {
      size <- base::log(complex_norm(ax / 2, ay / 2)) + base::log(2)
    } else if (ax < small && ay < small) {
      if (ax == 0 && ay == 0) math_domain_error()
      size <- base::log(complex_norm(ax * 2^53, ay * 2^53)) - 53 * base::log(2)
    } else {
      h <- complex_norm(ax, ay)
      am <- max(ax, ay)
      an <- min(ax, ay)
      size <- if (h >= 0.71 && h <= 1.73) log1p((am - 1) * (am + 1) + an * an) / 2 else base::log(h)
    }
    c(size, atan2(im, re))
  })
  cosine <- function(re, im) cosh(-im, re)
  list(
    sqrt = root, acos = acos, acosh = acosh, asinh = arsinh, asin = turned(arsinh), atanh = artanh, atan = turned(artanh),
    exp = exp, cosh = cosh, cos = cosine, sinh = sinh, sin = turned(sinh), tanh = tanh, tan = turned(tanh), log = log,
    rect = finite("rect", function(re, im) if (im == 0) c(re, re * im) else c(re * cos(im), re * sin(im)))
  )
}

build_cmath_module <- function() {
  parts <- cmath_parts()
  number <- function(z) {
    if (is.complex(z)) return(z)
    if (inherits(z, "pyrt_instance") && py_hasattr(z, "__complex__")) return(py_builtin("complex")(z))
    complex(real = real_number(z), imaginary = 0)
  }
  joined <- function(out) complex(real = out[[1L]], imaginary = out[[2L]])
  function_of <- function(fn) {
    force(fn)
    function(z) {
      z <- number(z)
      joined(fn(Re(z), Im(z)))
    }
  }
  names <- setdiff(names(parts), c("log", "rect"))
  functions <- stats::setNames(lapply(parts[names], function_of), names)
  log <- function_of(parts$log)
  angle <- function(z) atan2(Im(z), Re(z))
  size <- function(z) {
    out <- complex_norm(Re(z), Im(z))
    if (is.infinite(out) && is.finite(Re(z)) && is.finite(Im(z))) math_range_error()
    out
  }
  module <- make_mod_env(
    pi = pi, e = base::exp(1), tau = 2 * pi, inf = Inf, nan = NaN,
    infj = complex(real = 0, imaginary = Inf), nanj = complex(real = 0, imaginary = NaN),
    log = function(z, base = NULL) {
      if (missing(base)) return(log(z))
      value <- log(z)
      py_truediv(value, log(base))
    },
    log10 = function(z) {
      value <- log(z)
      complex(real = Re(value) / base::log(10), imaginary = Im(value) / base::log(10))
    },
    phase = function(z) angle(number(z)),
    polar = function(z) {
      z <- number(z)
      py_tuple(list(size(z), angle(z)))
    },
    rect = function(r, phi) joined(parts$rect(real_number(r), real_number(phi))),
    isfinite = function(z) {
      z <- number(z)
      is.finite(Re(z)) && is.finite(Im(z))
    },
    isinf = function(z) {
      z <- number(z)
      is.infinite(Re(z)) || is.infinite(Im(z))
    },
    isnan = function(z) {
      z <- number(z)
      is.nan(Re(z)) || is.nan(Im(z))
    },
    isclose = function(a, b, rel_tol = 1e-9, abs_tol = 0) {
      a <- number(a)
      b <- number(b)
      rel_tol <- real_number(rel_tol)
      abs_tol <- real_number(abs_tol)
      if (rel_tol < 0 || abs_tol < 0) py_raise("ValueError", "tolerances must be non-negative")
      if (identical(Re(a) == Re(b) && Im(a) == Im(b), TRUE)) return(TRUE)
      if (any(is.infinite(c(Re(a), Im(a), Re(b), Im(b))))) return(FALSE)
      far <- complex_norm(Re(a) - Re(b), Im(a) - Im(b))
      isTRUE(far <= rel_tol * size(b)) || isTRUE(far <= rel_tol * size(a)) || isTRUE(far <= abs_tol)
    }
  )
  list2env(functions, envir = module)
}
