# Python standard-library module implementations exposed via `py_stdlib(name)`:
# `math`, `itertools`, `functools`, `operator`, `collections`, `re`, `json`,
# `datetime`, `copy`, `heapq`, `bisect`, `string`, `sys`, `os`, `pathlib`,
# `io`, `warnings`, `typing`, `types`, `abc`, `dataclasses`, `enum`, `numbers`,
# and `random`.

names2 <- function(x) if (is.null(names(x))) rep("", length(x)) else names(x)

# Values for `fields` from the arguments of a call, as Python binds them.
# Fields without a value or default are an error.
# Fields in `kw_only` cannot be given by position.
bind_fields <- function(fn_name, fields, args, defaults, kw_only = character()) {
  nms <- names(args)
  if (is.null(nms)) nms <- rep("", length(args))
  positional <- args[nms == ""]
  named <- args[nms != ""]
  by_position <- setdiff(fields, kw_only)
  if (length(positional) > length(by_position)) {
    # Python counts `self` too.
    most <- length(by_position) + 1L
    least <- most - length(intersect(by_position, names(defaults)))
    py_raise("TypeError", sprintf(
      "%s() takes %s positional argument%s but %d were given", fn_name,
      if (least < most) sprintf("from %d to %d", least, most) else most,
      if (most == 1L) "" else "s", length(positional) + 1L
    ))
  }
  taken <- by_position[seq_along(positional)]
  unknown <- setdiff(names(named), fields)
  if (length(unknown) > 0L) {
    py_raise("TypeError", sprintf("%s() got an unexpected keyword argument '%s'", fn_name, unknown[[1L]]))
  }
  twice <- intersect(names(named), taken)
  if (length(twice) > 0L) {
    py_raise("TypeError", sprintf("%s() got multiple values for argument '%s'", fn_name, twice[[1L]]))
  }
  vals <- c(stats::setNames(positional, taken), named)
  lacking <- setdiff(fields, names(vals))
  absent <- setdiff(lacking, names(defaults))
  for (kind in c("positional", "keyword-only")) {
    nms <- if (kind == "positional") setdiff(absent, kw_only) else intersect(absent, kw_only)
    if (length(nms) == 0L) next
    quoted <- paste0("'", nms, "'")
    n <- length(quoted)
    if (n > 1L) quoted <- c(utils::head(quoted, -2L), paste(quoted[[n - 1L]], "and", quoted[[n]]))
    # Python writes `'a', 'b', and 'c'` but `'a' and 'b'`.
    if (n > 2L) quoted <- c(utils::head(paste0("'", nms, "'"), -1L), paste0("and '", nms[[n]], "'"))
    py_raise("TypeError", sprintf(
      "%s() missing %d required %s argument%s: %s", fn_name, n, kind,
      if (n == 1L) "" else "s", paste(quoted, collapse = ", ")
    ))
  }
  for (nm in lacking) vals[nm] <- list(defaults[[nm]]())
  vals[fields]
}

#' @export
`$.pyrt_module` <- function(x, name) {
  if (exists(name, envir = x, inherits = FALSE)) {
    return(get(name, envir = x, inherits = FALSE))
  }
  submodule <- converted_submodule(x, name)
  if (!is.null(submodule)) return(submodule)
  py_raise("AttributeError", sprintf("module has no attribute '%s'", name))
}

# ---- 1. `math` --------------------------------------------------------------

# Sum without rounding errors (Shewchuk's partial sums). The exact sum of the
# partials is rounded once, by way of rational numbers.
sum_of_products <- function(p, q) {
  p <- py_collect(p)
  q <- py_collect(q)
  if (length(p) != length(q)) py_raise("ValueError", "Inputs are not the same length")
  is_plain <- function(x) !is.object(x) && length(x) == 1L && (is.double(x) || is.integer(x))
  values <- c(p, q)
  if (all(vapply(values, is_plain, logical(1))) && any(vapply(values, is.double, logical(1)))) {
    total <- .Call(ffi_sumprod, as.double(unlist(p)), as.double(unlist(q)))
    if (is.finite(total)) return(total)
  }
  total <- 0L
  for (i in seq_along(p)) total <- py_add(total, py_mul(p[[i]], q[[i]]))
  total
}

exact_fsum <- function(seq) {
  values <- vapply(py_collect(seq), real_number, numeric(1))
  if (!all(is.finite(values))) {
    if (all(c(-Inf, Inf) %in% values)) py_raise("ValueError", "-inf + inf in fsum")
    return(sum(values))
  }
  partials <- numeric()
  for (x in values) {
    kept <- numeric()
    for (y in partials) {
      if (abs(x) < abs(y)) {
        swap <- x
        x <- y
        y <- swap
      }
      high <- x + y
      low <- y - (high - x)
      if (low != 0) kept <- c(kept, low)
      x <- high
    }
    partials <- c(kept, x)
  }
  if (!all(is.finite(partials))) py_raise("OverflowError", "intermediate overflow in fsum")
  if (length(partials) <= 1L) return(sum(partials))
  round_partials(partials)
}

# Partials do not overlap and increase in size. Adding from the top stops at the
# first rounding error, which can only matter when it is exactly half a unit.
round_partials <- function(partials) {
  n <- length(partials)
  high <- partials[[n]]
  low <- 0
  while (n > 1L) {
    x <- high
    n <- n - 1L
    y <- partials[[n]]
    high <- x + y
    low <- y - (high - x)
    if (low != 0) break
  }
  if (n > 1L && low != 0 && sign(low) == sign(partials[[n - 1L]])) {
    y <- low * 2
    x <- high + y
    if (y == x - high) high <- x
  }
  high
}

# Without a message catalogue, `gettext` returns every message unchanged.
build_gettext_module <- function() {
  plural <- function(singular, plural, n) if (py_eq(n, 1L)) singular else plural
  make_mod_env(
    gettext = function(message) message,
    ngettext = plural,
    pgettext = function(context, message) message,
    npgettext = function(context, singular, plural, n) if (py_eq(n, 1L)) singular else plural
  )
}

# The argument of a `math` function as a double.
real_number <- function(x) {
  if (is.double(x) || is.integer(x)) return(as.double(x))
  x <- data_of(x)
  if (!is_num_scalar(x) && !(inherits(x, "pyrt_instance") && py_hasattr(x, "__float__")) && !inherits(x, "pyrt_ndarray")) {
    py_raise("TypeError", sprintf("must be real number, not %s", type_label(x)))
  }
  out <- as.double(if (inherits(x, "pyrt_ndarray")) as.vector(x$.arr) else py_builtin_float(x))
  if (inherits(x, "bigz") && is.infinite(out)) py_raise("OverflowError", "int too large to convert to float")
  out
}

# Functions of `math` in C code, with the errors of CPython.
c_math <- function(name, ...) .Call(ffi_math, name, vapply(list(...), real_number, numeric(1)))

math_domain_error <- function() py_raise("ValueError", "math domain error")
math_range_error <- function() py_raise("OverflowError", "math range error")

more_math_functions <- function() {
  # A result that is not finite is an error if the arguments were finite.
  checked <- function(value, ...) {
    if (is.finite(value) || !all(is.finite(c(...)))) return(value)
    if (is.nan(value)) math_domain_error() else math_range_error()
  }
  no_gamma <- function(x) {
    py_raise("ValueError", paste0("expected a noninteger or positive integer, got ", py_repr(x)))
  }
  gamma_function <- function(name) {
    force(name)
    function(x) {
      x <- real_number(x)
      if (is.nan(x)) return(x)
      if (is.infinite(x)) {
        if (x < 0 && name == "gamma") no_gamma(x)
        return(Inf)
      }
      if (x <= 0 && x == trunc(x)) no_gamma(x)
      checked(c_math(name, x), x)
    }
  }
  nextafter <- function(x, y, steps = NULL) {
    if (!is.null(steps)) {
      steps <- as_bigz_exact(index_value(steps))
      if (steps < 0L) py_raise("ValueError", "steps must be a non-negative integer")
    }
    c_math("nextafter", x, y, if (is.null(steps)) 1 else as.double(steps))
  }
  norm <- function(values) .Call(ffi_math_norm, as.double(values))
  # A function that is defined only where `allowed` is true.
  limited <- function(fn, allowed, expected) {
    force(fn)
    function(x) {
      x <- real_number(x)
      if (!is.nan(x) && !allowed(x)) py_raise("ValueError", paste0("expected ", expected, ", got ", py_repr(x)))
      fn(x)
    }
  }
  overflowing <- function(fn) {
    force(fn)
    function(x) {
      x <- real_number(x)
      checked(fn(x), x)
    }
  }
  up_to_one <- function(x) abs(x) <= 1
  natural_log <- log_function(base::log)
  list(
    sqrt = limited(base::sqrt, function(x) x >= 0, "a nonnegative input"),
    exp = overflowing(base::exp),
    expm1 = overflowing(base::expm1),
    sinh = overflowing(base::sinh),
    cosh = overflowing(base::cosh),
    log = function(x, base = NULL) {
      if (missing(base)) return(natural_log(x))
      value <- natural_log(x)
      divisor <- natural_log(base)
      if (divisor %in% 0) py_raise("ZeroDivisionError", "division by zero")
      value / divisor
    },
    log2 = log_function(base::log2),
    log10 = log_function(base::log10),
    log1p = limited(base::log1p, function(x) x > -1, "argument value > -1"),
    sin = limited(base::sin, is.finite, "a finite input"),
    cos = limited(base::cos, is.finite, "a finite input"),
    tan = limited(base::tan, is.finite, "a finite input"),
    asin = limited(base::asin, up_to_one, "a number in range from -1 up to 1"),
    acos = limited(base::acos, up_to_one, "a number in range from -1 up to 1"),
    acosh = limited(base::acosh, function(x) x >= 1, "argument value not less than 1"),
    atanh = limited(base::atanh, function(x) abs(x) < 1, "a number between -1 and 1"),
    cbrt = function(x) c_math("cbrt", x),
    exp2 = function(x) checked(c_math("exp2", x), real_number(x)),
    gamma = gamma_function("gamma"),
    lgamma = gamma_function("lgamma"),
    hypot = function(...) norm(vapply(list(...), real_number, numeric(1))),
    dist = function(p, q) {
      p <- vapply(py_collect(p), real_number, numeric(1))
      q <- vapply(py_collect(q), real_number, numeric(1))
      if (length(p) != length(q)) py_raise("ValueError", "both points must have the same number of dimensions")
      norm(p - q)
    },
    fma = function(x, y, z) {
      value <- c_math("fma", x, y, z)
      given <- c(real_number(x), real_number(y), real_number(z))
      if (is.finite(value) || anyNA(given)) return(value)
      if (is.nan(value)) py_raise("ValueError", "invalid operation in fma")
      if (all(is.finite(given))) py_raise("OverflowError", "overflow in fma")
      value
    },
    fmod = function(x, y) {
      x <- real_number(x)
      y <- real_number(y)
      if (!is.nan(x) && !is.nan(y) && (is.infinite(x) || y == 0)) math_domain_error()
      c_math("fmod", x, y)
    },
    frexp = function(x) {
      x <- real_number(x)
      if (!is.finite(x)) return(py_tuple(list(x, 0L)))
      parts <- c_math("frexp", x)
      py_tuple(list(parts[[1L]], as.integer(parts[[2L]])))
    },
    ldexp = function(x, i) {
      x <- real_number(x)
      if (!is_int_like(i) && !is.logical(i)) py_raise("TypeError", "Expected an int as second argument to ldexp.")
      # Beyond these limits every result is zero or too large.
      i <- as.double(max(min(as_bigz_exact(i), gmp::as.bigz(5000L)), gmp::as.bigz(-5000L)))
      checked(c_math("ldexp", x, i), x)
    },
    modf = function(x) {
      x <- real_number(x)
      if (is.nan(x)) return(py_tuple(list(x, x)))
      whole <- trunc(x)
      part <- if (is.infinite(x)) 0 else abs(x - whole)
      py_tuple(list(if (x < 0 || 1 / x < 0) -part else part, whole))
    },
    nextafter = nextafter,
    pow = function(x, y) {
      x <- real_number(x)
      y <- real_number(y)
      if (x %in% 0 && is.finite(y) && y < 0) math_domain_error()
      checked(c_math("pow", x, y), x, y)
    },
    remainder = function(x, y) {
      x <- real_number(x)
      y <- real_number(y)
      if (!is.nan(x) && !is.nan(y) && (is.infinite(x) || y == 0)) math_domain_error()
      c_math("remainder", x, y)
    },
    ulp = function(x) {
      x <- abs(real_number(x))
      if (!is.finite(x)) return(x)
      above <- nextafter(x, Inf)
      if (is.infinite(above)) x - nextafter(x, 0) else above - x
    }
  )
}

# An argument that must be an integer, as a big integer.
integer_argument <- function(x) as_bigz_exact(if (inherits(x, "pyrt_ndarray")) x else index_value(x))

# The integer of a float without a fractional part.
whole_number <- function(x) {
  if (is.infinite(x)) py_raise("OverflowError", "cannot convert float infinity to integer")
  if (is.nan(x)) py_raise("ValueError", "cannot convert float NaN to integer")
  normalize_py_int(gmp::as.bigz(x))
}

# A logarithm, also of integers that are too large for a float.
log_function <- function(log) {
  force(log)
  function(x) {
    if (is_int_like(x) || is.logical(x)) {
      n <- as_bigz_exact(x)
      if (n <= 0L) py_raise("ValueError", "expected a positive input")
      size <- gmp::sizeinbase(n, 2L)
      if (size > 1023L) return(log(as.double(gmp::as.bigq(n, gmp::as.bigz(2L)^size))) + log(2) * size)
      return(log(as.double(n)))
    }
    x <- real_number(x)
    if (x %in% 0 || (!is.nan(x) && x < 0)) py_raise("ValueError", paste0("expected a positive input, got ", py_repr(x)))
    log(x)
  }
}

number_method <- function(x, name) if (inherits(x, "pyrt_instance")) py_getattr_default(x, name, NULL)

build_math_module <- function() {
  gcd2 <- function(a, b) {
    za <- abs(as_bigz_exact(a))
    zb <- abs(as_bigz_exact(b))
    while (zb > 0L) {
      r <- za %% zb
      za <- zb
      zb <- r
    }
    za
  }

  module <- make_mod_env(
    pi = base::pi,
    e = base::exp(1),
    tau = 2 * base::pi,
    inf = Inf,
    nan = NaN,
    fsum = exact_fsum,
    sumprod = sum_of_products,
    erf = function(x) c_math("erf", x),
    erfc = function(x) c_math("erfc", x),
    atan = function(x) base::atan(real_number(x)),
    atan2 = function(y, x) base::atan2(real_number(y), real_number(x)),
    tanh = function(x) base::tanh(real_number(x)),
    asinh = function(x) base::asinh(real_number(x)),
    ceil = function(x) {
      own <- number_method(x, "__ceil__")
      if (!is.null(own)) return(own())
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      whole_number(base::ceiling(real_number(x)))
    },
    floor = function(x) {
      own <- number_method(x, "__floor__")
      if (!is.null(own)) return(own())
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      whole_number(base::floor(real_number(x)))
    },
    trunc = function(x) {
      own <- number_method(x, "__trunc__")
      if (!is.null(own)) return(own())
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      whole_number(base::trunc(real_number(x)))
    },
    fabs = function(x) base::abs(real_number(x)),
    factorial = function(n) {
      zn <- integer_argument(n)
      if (zn < 0L) py_raise("ValueError", "factorial() not defined for negative values")
      normalize_py_int(gmp::factorialZ(as.integer(zn)))
    },
    gcd = function(...) {
      args <- list(...)
      if (length(args) == 0L) return(0L)
      acc <- abs(integer_argument(args[[1L]]))
      if (length(args) > 1L) {
        for (i in 2:length(args)) acc <- gcd2(acc, integer_argument(args[[i]]))
      }
      normalize_py_int(acc)
    },
    lcm = function(...) {
      args <- list(...)
      if (length(args) == 0L) return(1L)
      acc <- abs(integer_argument(args[[1L]]))
      if (length(args) > 1L) {
        for (i in 2:length(args)) {
          b <- abs(integer_argument(args[[i]]))
          if (all(acc == 0L) || all(b == 0L)) {
            acc <- gmp::as.bigz(0L)
          } else {
            acc <- gmp::divq.bigz(acc, gcd2(acc, b)) * b
          }
        }
      }
      normalize_py_int(acc)
    },
    isclose = function(a, b, rel_tol = 1e-9, abs_tol = 0.0) {
      da <- real_number(a)
      db <- real_number(b)
      if (da == db) return(TRUE)
      if (is.infinite(da) || is.infinite(db) || is.nan(da) || is.nan(db)) return(FALSE)
      abs(da - db) <= max(rel_tol * max(abs(da), abs(db)), abs_tol)
    },
    isfinite = function(x) is.finite(real_number(x)),
    isinf = function(x) is.infinite(real_number(x)),
    isnan = function(x) is.nan(real_number(x)),
    degrees = function(x) real_number(x) * (180 / base::pi),
    radians = function(x) real_number(x) * (base::pi / 180),
    copysign = function(x, y) c_math("copysign", x, y),
    comb = function(n, k) {
      zn <- integer_argument(n)
      zk <- integer_argument(k)
      if (zn < 0L) py_raise("ValueError", "n must be a non-negative integer")
      if (zk < 0L) py_raise("ValueError", "k must be a non-negative integer")
      if (zk > zn) return(0L)
      normalize_py_int(gmp::chooseZ(zn, as.integer(zk)))
    },
    perm = function(n, k = NULL) {
      zn <- integer_argument(n)
      zk <- if (is.null(k)) zn else integer_argument(k)
      if (zn < 0L) py_raise("ValueError", "n must be a non-negative integer")
      if (zk < 0L) py_raise("ValueError", "k must be a non-negative integer")
      if (zk > zn) return(0L)
      normalize_py_int(gmp::chooseZ(zn, as.integer(zk)) * gmp::factorialZ(as.integer(zk)))
    },
    isqrt = function(n) {
      zn <- integer_argument(n)
      if (zn < 0L) py_raise("ValueError", "isqrt() argument must be nonnegative")
      if (all(zn == 0L)) return(0L)
      # Newton integer square root on `gmp::bigz`:
      x <- gmp::pow.bigz(gmp::as.bigz(2L), (gmp::sizeinbase(zn, 2L) + 1L) %/% 2L)
      repeat {
        y <- gmp::divq.bigz(x + gmp::divq.bigz(zn, x), 2L)
        if (y >= x) break
        x <- y
      }
      normalize_py_int(x)
    },
    prod = function(iterable, start = 1L) {
      acc <- start
      for (item in py_collect(iterable)) {
        acc <- py_mul(acc, item)
      }
      acc
    }
  )
  list2env(more_math_functions(), envir = module)
}

# ---- 2. `itertools` ---------------------------------------------------------

build_itertools_module <- function() {
  chain_fn <- function(...) {
    iters <- list(...)
    idx <- 1L
    cur_it <- NULL
    py_generator(function() {
      repeat {
        if (is.null(cur_it)) {
          if (idx > length(iters)) return(py_stop_iteration())
          cur_it <<- py_iter(iters[[idx]])
          idx <<- idx + 1L
        }
        cell <- py_next_cell(cur_it)
        if (!cell$stopped) return(py_yield(cell$value))
        cur_it <<- NULL
      }
    })
  }
  # Attach `from_iterable` to `chain`:
  chain_obj <- structure(
    function(...) chain_fn(...),
    from_iterable = function(iterables) {
      outer_it <- py_iter(iterables)
      cur_it <- NULL
      py_generator(function() {
        repeat {
          if (is.null(cur_it)) {
            oc <- py_next_cell(outer_it)
            if (oc$stopped) return(py_stop_iteration())
            cur_it <<- py_iter(oc$value)
          }
          ic <- py_next_cell(cur_it)
          if (!ic$stopped) return(py_yield(ic$value))
          cur_it <<- NULL
        }
      })
    },
    class = c("pyrt_chain_callable", "function")
  )

  make_mod_env(
    count = function(start = 0L, step = 1L) {
      cur <- start
      py_generator(function() {
        val <- cur
        cur <<- py_add(cur, step)
        py_yield(val)
      })
    },
    cycle = function(iterable) {
      saved <- list()
      it <- py_iter(iterable)
      exhausted_initial <- FALSE
      pos <- 1L
      py_generator(function() {
        if (!exhausted_initial) {
          cell <- py_next_cell(it)
          if (!cell$stopped) {
            saved[length(saved) + 1L] <<- list(cell$value)
            return(py_yield(cell$value))
          }
          exhausted_initial <<- TRUE
        }
        if (length(saved) == 0L) return(py_stop_iteration())
        val <- saved[[pos]]
        pos <<- if (pos >= length(saved)) 1L else pos + 1L
        py_yield(val)
      })
    },
    `repeat` = function(object, times = NULL) {
      remaining <- if (is.null(times)) NULL else as.integer(times)
      py_generator(function() {
        if (!is.null(remaining)) {
          if (remaining <= 0L) return(py_stop_iteration())
          remaining <<- remaining - 1L
        }
        py_yield(object)
      })
    },
    chain = chain_obj,
    islice = function(iterable, ...) {
      args <- list(...)
      if (length(args) == 1L) {
        start <- 0L
        stop_idx <- if (is_py_none(args[[1L]])) NULL else as.integer(args[[1L]])
        step <- 1L
      } else {
        start <- if (is_py_none(args[[1L]])) 0L else as.integer(args[[1L]])
        stop_idx <- if (is_py_none(args[[2L]])) NULL else as.integer(args[[2L]])
        step <- if (length(args) >= 3L && !is_py_none(args[[3L]])) as.integer(args[[3L]]) else 1L
      }
      if (start < 0L || (!is.null(stop_idx) && stop_idx < 0L) || step <= 0L) {
        py_raise("ValueError", "Indices for islice() must be None or an integer: 0 <= x <= sys.maxsize.")
      }
      it <- py_iter(iterable)
      cur <- 0L
      next_i <- start
      py_generator(function() {
        if (!is.null(stop_idx) && next_i >= stop_idx) return(py_stop_iteration())
        while (cur < next_i) {
          c0 <- py_next_cell(it)
          cur <<- cur + 1L
          if (c0$stopped) return(py_stop_iteration())
        }
        c1 <- py_next_cell(it)
        cur <<- cur + 1L
        if (c1$stopped) return(py_stop_iteration())
        next_i <<- next_i + step
        py_yield(c1$value)
      })
    },
    compress = function(data, selectors) {
      d_it <- py_iter(data)
      s_it <- py_iter(selectors)
      py_generator(function() {
        repeat {
          dc <- py_next_cell(d_it)
          sc <- py_next_cell(s_it)
          if (dc$stopped || sc$stopped) return(py_stop_iteration())
          if (py_bool(sc$value)) return(py_yield(dc$value))
        }
      })
    },
    dropwhile = function(predicate, iterable) {
      it <- py_iter(iterable)
      dropping <- TRUE
      py_generator(function() {
        repeat {
          cell <- py_next_cell(it)
          if (cell$stopped) return(py_stop_iteration())
          if (dropping) {
            if (!py_bool(py_call(predicate, list(cell$value)))) {
              dropping <<- FALSE
              return(py_yield(cell$value))
            }
          } else {
            return(py_yield(cell$value))
          }
        }
      })
    },
    takewhile = function(predicate, iterable) {
      it <- py_iter(iterable)
      done <- FALSE
      py_generator(function() {
        if (done) return(py_stop_iteration())
        cell <- py_next_cell(it)
        if (cell$stopped) return(py_stop_iteration())
        if (py_bool(py_call(predicate, list(cell$value)))) {
          return(py_yield(cell$value))
        }
        done <<- TRUE
        py_stop_iteration()
      })
    },
    filterfalse = function(predicate, iterable) {
      it <- py_iter(iterable)
      py_generator(function() {
        repeat {
          cell <- py_next_cell(it)
          if (cell$stopped) return(py_stop_iteration())
          keep <- if (is_py_none(predicate) || is.null(predicate)) {
            !py_bool(cell$value)
          } else {
            !py_bool(py_call(predicate, list(cell$value)))
          }
          if (keep) return(py_yield(cell$value))
        }
      })
    },
    accumulate = function(iterable, func = py_add, initial = NULL) {
      it <- py_iter(iterable)
      started <- FALSE
      has_initial <- !is.null(initial) && !is_py_none(initial)
      total <- initial
      py_generator(function() {
        if (!started) {
          started <<- TRUE
          if (has_initial) return(py_yield(total))
          c0 <- py_next_cell(it)
          if (c0$stopped) return(py_stop_iteration())
          total <<- c0$value
          return(py_yield(total))
        }
        c1 <- py_next_cell(it)
        if (c1$stopped) return(py_stop_iteration())
        total <<- py_call(func, list(total, c1$value))
        py_yield(total)
      })
    },
    starmap = function(func, iterable) {
      it <- py_iter(iterable)
      py_generator(function() {
        cell <- py_next_cell(it)
        if (cell$stopped) return(py_stop_iteration())
        py_yield(py_call(func, coerce_items(cell$value)))
      })
    },
    zip_longest = function(..., fillvalue = py_none()) {
      iters <- lapply(list(...), py_iter)
      if (length(iters) == 0L) {
        return(py_generator(function() py_stop_iteration()))
      }
      py_generator(function() {
        vals <- vector("list", length(iters))
        any_alive <- FALSE
        for (i in seq_along(iters)) {
          cell <- py_next_cell(iters[[i]])
          if (!cell$stopped) {
            any_alive <- TRUE
            vals[i] <- list(cell$value)
          } else {
            vals[i] <- list(fillvalue)
          }
        }
        if (!any_alive) return(py_stop_iteration())
        py_yield(py_tuple(vals))
      })
    },
    product = function(..., `repeat` = 1L) {
      pools <- lapply(list(...), py_collect)
      rep_n <- as.integer(`repeat`)
      pools <- rep(pools, times = rep_n)
      if (length(pools) == 0L) return(py_iter(list(py_tuple())))
      if (any(vapply(pools, length, integer(1)) == 0L)) return(py_iter(list()))
      res <- list(list())
      for (pool in pools) {
        nxt <- list()
        for (prefix in res) {
          for (y in pool) {
            nxt[[length(nxt) + 1L]] <- c(prefix, list(y))
          }
        }
        res <- nxt
      }
      py_iter(lapply(res, py_tuple))
    },
    permutations = function(iterable, r = NULL) {
      pool <- py_collect(iterable)
      n <- length(pool)
      r_int <- if (is.null(r) || is_py_none(r)) n else as.integer(r)
      if (r_int > n || r_int < 0L) return(py_iter(list()))
      if (r_int == 0L) return(py_iter(list(py_tuple())))
      gen_perms <- function(idxs, depth) {
        if (depth == r_int) return(list(py_tuple(pool[idxs])))
        out <- list()
        for (i in setdiff(seq_len(n), idxs)) {
          out <- c(out, gen_perms(c(idxs, i), depth + 1L))
        }
        out
      }
      py_iter(gen_perms(integer(), 0L))
    },
    combinations = function(iterable, r) {
      pool <- py_collect(iterable)
      n <- length(pool)
      r_int <- as.integer(r)
      if (r_int > n || r_int < 0L) return(py_iter(list()))
      if (r_int == 0L) return(py_iter(list(py_tuple())))
      idx_mat <- utils::combn(n, r_int, simplify = FALSE)
      py_iter(lapply(idx_mat, function(ix) py_tuple(pool[ix])))
    },
    combinations_with_replacement = function(iterable, r) {
      pool <- py_collect(iterable)
      n <- length(pool)
      r_int <- as.integer(r)
      if (r_int < 0L || (n == 0L && r_int > 0L)) return(py_iter(list()))
      if (r_int == 0L) return(py_iter(list(py_tuple())))
      gen_cwr <- function(start_i, depth, acc) {
        if (depth == r_int) return(list(py_tuple(pool[acc])))
        out <- list()
        for (i in start_i:n) {
          out <- c(out, gen_cwr(i, depth + 1L, c(acc, i)))
        }
        out
      }
      py_iter(gen_cwr(1L, 0L, integer()))
    },
    groupby = function(iterable, key = NULL) {
      items <- py_collect(iterable)
      if (length(items) == 0L) return(py_iter(list()))
      groups <- list()
      cur_key <- if (is.null(key) || is_py_none(key)) items[[1L]] else py_call(key, list(items[[1L]]))
      cur_vals <- list(items[[1L]])
      if (length(items) > 1L) {
        for (i in 2:length(items)) {
          k_i <- if (is.null(key) || is_py_none(key)) items[[i]] else py_call(key, list(items[[i]]))
          if (py_eq(k_i, cur_key)) {
            cur_vals[length(cur_vals) + 1L] <- list(items[[i]])
          } else {
            groups[[length(groups) + 1L]] <- py_tuple(list(cur_key, py_iter(cur_vals)))
            cur_key <- k_i
            cur_vals <- list(items[[i]])
          }
        }
      }
      groups[[length(groups) + 1L]] <- py_tuple(list(cur_key, py_iter(cur_vals)))
      py_iter(groups)
    },
    tee = function(iterable, n = 2L) {
      n_int <- as.integer(n)
      it <- py_iter(iterable)
      buffer <- list()
      make_branch <- function() {
        pos <- 1L
        py_generator(function() {
          if (pos > length(buffer)) {
            cell <- py_next_cell(it)
            if (cell$stopped) return(py_stop_iteration())
            buffer[length(buffer) + 1L] <<- list(cell$value)
          }
          val <- buffer[[pos]]
          pos <<- pos + 1L
          py_yield(val)
        })
      }
      py_tuple(lapply(seq_len(n_int), function(i) make_branch()))
    },
    batched = function(iterable, n) {
      n_int <- as.integer(n)
      if (n_int < 1L) py_raise("ValueError", "n must be at least one")
      it <- py_iter(iterable)
      py_generator(function() {
        batch <- list()
        for (i in seq_len(n_int)) {
          cell <- py_next_cell(it)
          if (cell$stopped) break
          batch[length(batch) + 1L] <- list(cell$value)
        }
        if (length(batch) == 0L) return(py_stop_iteration())
        py_yield(py_tuple(batch))
      })
    },
    pairwise = function(iterable) {
      it <- py_iter(iterable)
      started <- FALSE
      prev <- NULL
      py_generator(function() {
        if (!started) {
          started <<- TRUE
          c0 <- py_next_cell(it)
          if (c0$stopped) return(py_stop_iteration())
          prev <<- c0$value
        }
        c1 <- py_next_cell(it)
        if (c1$stopped) return(py_stop_iteration())
        pair <- py_tuple(list(prev, c1$value))
        prev <<- c1$value
        py_yield(pair)
      })
    }
  )
}

#' @export
`$.pyrt_chain_callable` <- function(x, name) {
  attr(x, name, exact = TRUE)
}

# ---- 3. `functools` ---------------------------------------------------------

cache_info_type <- function() {
  if (is.null(stdlib_cache$.cache_info)) {
    stdlib_cache$.cache_info <- make_namedtuple("CacheInfo", c("hits", "misses", "maxsize", "currsize"))
  }
  stdlib_cache$.cache_info
}

build_functools_module <- function() {
  lru_cache_impl <- function(maxsize = 128L, typed = FALSE) {
    # Support both `@lru_cache` (direct function argument) and `@lru_cache(maxsize=...)`
    if (is.function(maxsize)) {
      user_fn <- maxsize
      return(lru_cache_impl(128L, FALSE)(user_fn))
    }
    function(user_fn) {
      store <- new.env(hash = TRUE, parent = emptyenv())
      # When each value was last used, if there is a limit.
      used <- if (!is.null(maxsize)) new.env(hash = TRUE, parent = emptyenv())
      calls <- 0
      hits <- 0L
      misses <- 0L
      wrapper <- function(...) {
        args <- list(...)
        # A variable cannot have an empty name.
        key <- paste(c(".", names(args), vapply(args, hash_key, character(1)), if (py_bool(typed)) {
          vapply(args, type_label, character(1))
        }), collapse = "\x1f")
        if (exists(key, envir = store, inherits = FALSE)) {
          hits <<- hits + 1L
          if (!is.null(used)) assign(key, calls <<- calls + 1, envir = used)
          return(get(key, envir = store, inherits = FALSE))
        }
        misses <<- misses + 1L
        val <- user_fn(...)
        if (!is.null(used)) {
          if (maxsize < 1L) return(val)
          if (length(store) >= maxsize && !exists(key, envir = store, inherits = FALSE)) {
            oldest <- names(which.min(unlist(as.list.environment(used, all.names = TRUE))))
            rm(list = oldest, envir = store)
            rm(list = oldest, envir = used)
          }
          assign(key, calls <<- calls + 1, envir = used)
        }
        assign(key, val, envir = store)
        val
      }
      attr(wrapper, "cache_clear") <- function() {
        rm(list = ls(store, all.names = TRUE), envir = store)
        if (!is.null(used)) rm(list = ls(used, all.names = TRUE), envir = used)
        hits <<- 0L
        misses <<- 0L
        invisible(NULL)
      }
      attr(wrapper, "cache_info") <- function() {
        cache_info_type()(hits, misses, maxsize, length(store))
      }
      class(wrapper) <- c("pyrt_lru_wrapped", "function")
      wrapper
    }
  }

  add_converted_part(make_mod_env(
    reduce = function(func, iterable, initializer = missing_sentinel) {
      items <- py_collect(iterable)
      if (inherits(initializer, "pyrt_missing")) {
        if (length(items) == 0L) {
          py_raise("TypeError", "reduce() of empty iterable with no initial value")
        }
        acc <- items[[1L]]
        start_i <- 2L
      } else {
        acc <- initializer
        start_i <- 1L
      }
      if (start_i <= length(items)) {
        for (i in start_i:length(items)) {
          acc <- py_call(func, list(acc, items[[i]]))
        }
      }
      acc
    },
    partial = function(func, ...) {
      bound_args <- list(...)
      by_name <- nzchar(names2(bound_args))
      structure(
        function(...) {
          extra <- list(...)
          call_args <- c(bound_args[!(names2(bound_args) %in% setdiff(names2(extra), ""))], extra)
          do.call(func, call_args, quote = TRUE)
        },
        func = func, args = py_tuple(unname(bound_args[!by_name])), keywords = named_list_dict(bound_args[by_name])
      )
    },
    lru_cache = lru_cache_impl,
    cache = function(user_fn) lru_cache_impl(NULL, FALSE)(user_fn),
    wraps = function(wrapped, assigned = NULL, updated = NULL) {
      function(fn) update_wrapper(fn, wrapped, assigned, updated)
    },
    update_wrapper = function(wrapper, wrapped, assigned = NULL, updated = NULL) {
      update_wrapper(wrapper, wrapped, assigned, updated, substitute(wrapper), parent.frame())
    },
    WRAPPER_ASSIGNMENTS = py_tuple(as.list(wrapper_assignments)),
    WRAPPER_UPDATES = py_tuple(list("__dict__")),
    cached_property = py_class("cached_property", dict = list(
      `__init__` = function(self, func) {
        py_setattr(self, "func", func)
        py_none()
      },
      `__set_name__` = function(self, owner, name) {
        py_setattr(self, "attrname", name)
        py_none()
      },
      `__get__` = function(self, instance, owner = NULL) {
        if (is.null(instance)) return(self)
        value <- py_getattr(self, "func")(instance)
        assign(py_getattr(self, "attrname"), value, envir = instance$`__dict__`)
        value
      }
    )),
    total_ordering = function(cls) {
      env <- unwrap_cls(cls)
      if (!("__le__" %in% names(env$dict)) && ("__lt__" %in% names(env$dict))) {
        env$dict$`__le__` <- function(self, other) py_lt(self, other) || py_eq(self, other)
      }
      if (!("__gt__" %in% names(env$dict)) && ("__lt__" %in% names(env$dict))) {
        env$dict$`__gt__` <- function(self, other) (!py_lt(self, other)) && (!py_eq(self, other))
      }
      if (!("__ge__" %in% names(env$dict)) && ("__lt__" %in% names(env$dict))) {
        env$dict$`__ge__` <- function(self, other) !py_lt(self, other)
      }
      cls
    },
    cmp_to_key = function(mycmp) {
      KeyCls <- py_class("K", dict = list(
        `__init__` = function(self, obj) py_setattr(self, "obj", obj),
        `__lt__` = function(self, other) py_lt(py_call(mycmp, list(py_getattr(self, "obj"), py_getattr(other, "obj"))), 0L),
        `__eq__` = function(self, other) py_eq(py_call(mycmp, list(py_getattr(self, "obj"), py_getattr(other, "obj"))), 0L)
      ))
      KeyCls
    }
  ), "_pyrt_dispatch", c("singledispatch", "singledispatchmethod", "partialmethod"))
}

#' @export
`$.pyrt_lru_wrapped` <- function(x, name) {
  attr(x, name, exact = TRUE)
}

# ---- 4. `operator` ----------------------------------------------------------

check_sequence <- function(x, message) {
  if (!py_hasattr(x, "__getitem__") || inherits(x, "pyrt_dict")) py_raise("TypeError", sprintf(message, type_label(x)))
}

build_operator_module <- function() {
  module <- make_mod_env(
    add = py_add,
    sub = py_sub,
    mul = py_mul,
    truediv = py_truediv,
    floordiv = py_floordiv,
    mod = py_mod,
    pow = py_pow,
    neg = py_neg,
    pos = py_pos,
    abs = py_abs,
    invert = py_invert,
    inv = py_invert,
    and_ = py_bitand,
    or_ = py_bitor,
    xor = py_bitxor,
    lshift = py_lshift,
    rshift = py_rshift,
    eq = py_eq,
    ne = py_ne,
    lt = py_lt,
    le = py_le,
    gt = py_gt,
    ge = py_ge,
    not_ = function(a) !py_bool(a),
    truth = py_bool,
    is_ = py_is,
    is_not = function(a, b) !py_is(a, b),
    contains = function(a, b) py_in(b, a),
    getitem = py_getitem,
    setitem = py_setitem,
    delitem = py_delitem,
    index = index_value,
    call = function(obj, ...) py_callable(obj)(...),
    concat = function(a, b) {
      check_sequence(a, "'%s' object can't be concatenated")
      py_add(a, b)
    },
    countOf = function(a, b) sum(vapply(py_collect(a), function(item) py_is(item, b) || py_eq(item, b), logical(1))),
    indexOf = function(a, b) {
      items <- py_collect(a)
      for (i in seq_along(items)) if (py_is(items[[i]], b) || py_eq(items[[i]], b)) return(i - 1L)
      py_raise("ValueError", "sequence.index(x): x not in sequence")
    },
    length_hint = function(obj, default = 0L) {
      if (!is_int_like(default)) {
        py_raise("TypeError", sprintf("'%s' object cannot be interpreted as an integer", type_label(default)))
      }
      if (py_hasattr(obj, "__len__")) return(py_len(obj))
      hint <- number_method(obj, "__length_hint__")
      value <- if (!is.null(hint)) hint()
      if (is.null(value) || is_not_implemented(value)) default else value
    },
    is_none = function(a) is.null(a),
    is_not_none = function(a) !is.null(a),
    matmul = py_matmul,
    iconcat = function(a, b) {
      check_sequence(a, "'%s' object can't be concatenated")
      py_inplace("add", a, b)
    },
    itemgetter = function(...) {
      keys <- list(...)
      if (length(keys) == 1L) {
        k <- keys[[1L]]
        c_callable(function(obj) py_getitem(obj, k))
      } else {
        c_callable(function(obj) py_tuple(lapply(keys, function(k) py_getitem(obj, k))))
      }
    },
    attrgetter = function(...) {
      attrs <- as.character(list(...))
      resolve_one <- function(obj, path) {
        cur <- obj
        for (part in strsplit(path, ".", fixed = TRUE)[[1L]]) {
          cur <- py_getattr(cur, part)
        }
        cur
      }
      if (length(attrs) == 1L) {
        p <- attrs[[1L]]
        c_callable(function(obj) resolve_one(obj, p))
      } else {
        c_callable(function(obj) py_tuple(lapply(attrs, function(p) resolve_one(obj, p))))
      }
    },
    methodcaller = function(name, ...) {
      bound <- list(...)
      c_callable(function(obj) {
        m <- py_getattr(obj, name)
        do.call(m, bound)
      })
    }
  )
  assign("_compare_digest", function(a, b) {
    is_text <- is.character(data_of(a)) && is.character(data_of(b))
    if (is_text) {
      if (!text_is_ascii(data_of(a)) || !text_is_ascii(data_of(b))) {
        py_raise("TypeError", "comparing strings with non-ASCII characters is not supported")
      }
      return(identical(data_of(a), data_of(b)))
    }
    if (is.null(bytes_of(a)) || is.null(bytes_of(b))) {
      py_raise("TypeError", sprintf(
        "unsupported operand types(s) or combination of types: '%s' and '%s'", type_label(a), type_label(b)
      ))
    }
    identical(bytes_of(a), bytes_of(b))
  }, envir = module)
  for (op in c("add", "and", "floordiv", "lshift", "matmul", "mod", "mul", "or", "pow", "rshift", "sub", "truediv", "xor")) {
    local({
      own_op <- op
      assign(paste0("i", op), function(a, b) py_inplace(own_op, a, b), envir = module)
    })
  }
  for (name in names(module)) {
    fn <- get(name, envir = module, inherits = FALSE)
    if (is.primitive(fn)) next
    attr(fn, "__name__") <- name
    assign(name, fn, envir = module)
  }
  # `operator.__add__` is `operator.add`.
  for (name in operator_methods) {
    assign(sprintf("__%s__", sub("_$", "", name)), get(name, envir = module, inherits = FALSE), envir = module)
  }
  module
}

operator_methods <- c(
  "lt", "le", "eq", "ne", "ge", "gt", "not_", "abs", "add", "and_", "call", "floordiv", "index", "inv", "invert", "lshift", "mod",
  "mul", "matmul", "neg", "or_", "pos", "pow", "rshift", "sub", "truediv", "xor", "concat", "contains", "delitem", "getitem",
  "setitem", "iadd", "iand", "iconcat", "ifloordiv", "ilshift", "imod", "imul", "imatmul", "ior", "ipow", "irshift", "isub",
  "itruediv", "ixor"
)

# ---- 5. `collections` -------------------------------------------------------

build_collections_module <- function() {
  if (is.null(exc_class_cache[["module:collections"]])) {
    exc_class_cache[["module:collections"]] <- make_collections_module()
  }
  exc_class_cache[["module:collections"]]
}

make_collections_module <- function() {
  deque_fn <- function(iterable = NULL, maxlen = NULL) {
    self <- new.env(parent = emptyenv())
    items <- if (is.null(iterable)) list() else py_collect(iterable)
    ml <- if (is.null(maxlen) || is_py_none(maxlen)) NULL else as.integer(maxlen)
    if (!is.null(ml) && ml >= 0L && length(items) > ml) {
      items <- if (ml == 0L) list() else items[seq.int(length(items) - ml + 1L, length(items))]
    }
    self$.items <- items
    self$maxlen <- if (is.null(ml)) py_none() else ml

    trim_maxlen <- function(from_left = TRUE) {
      if (!is.null(ml) && length(self$.items) > ml) {
        if (ml == 0L) {
          self$.items <- list()
        } else if (from_left) {
          self$.items <- self$.items[seq.int(length(self$.items) - ml + 1L, length(self$.items))]
        } else {
          self$.items <- self$.items[seq_len(ml)]
        }
      }
    }

    self$append <- function(x) {
      self$.items[length(self$.items) + 1L] <- list(x)
      trim_maxlen(from_left = TRUE)
      invisible(py_none())
    }
    self$appendleft <- function(x) {
      self$.items <- c(list(x), self$.items)
      trim_maxlen(from_left = FALSE)
      invisible(py_none())
    }
    self$pop <- function() {
      n <- length(self$.items)
      if (n == 0L) py_raise("IndexError", "pop from an empty deque")
      val <- self$.items[[n]]
      self$.items <- self$.items[-n]
      val
    }
    self$popleft <- function() {
      n <- length(self$.items)
      if (n == 0L) py_raise("IndexError", "pop from an empty deque")
      val <- self$.items[[1L]]
      self$.items <- self$.items[-1L]
      val
    }
    self$extend <- function(it) {
      for (v in py_collect(it)) self$append(v)
      invisible(py_none())
    }
    self$extendleft <- function(it) {
      for (v in py_collect(it)) self$appendleft(v)
      invisible(py_none())
    }
    self$rotate <- function(n = 1L) {
      len <- length(self$.items)
      if (len <= 1L) return(invisible(py_none()))
      k <- py_mod(as.integer(n), len)
      if (k > 0L) {
        self$.items <- c(
          self$.items[seq.int(len - k + 1L, len)],
          self$.items[seq_len(len - k)]
        )
      }
      invisible(py_none())
    }
    self$clear <- function() {
      self$.items <- list()
      invisible(py_none())
    }
    self$copy <- function() deque_fn(self$.items, maxlen = ml)
    self$len <- function() length(self$.items)
    self$count <- function(value) as.integer(sum(vapply(self$.items, py_eq, logical(1), y = value)))
    as_deque_error <- function(e) py_raise("ValueError", gsub("list", "deque", py_str(e), fixed = TRUE))
    self$index <- function(value, ...) {
      py_try(py_list(self$.items)$index(value, ...), handlers = list(ValueError = as_deque_error))
    }
    self$remove <- function(value) {
      kept <- py_list(self$.items)
      py_try(kept$remove(value), handlers = list(ValueError = as_deque_error))
      self$.items <- kept$.items
      invisible(py_none())
    }
    self$reverse <- function() {
      self$.items <- rev(self$.items)
      invisible(py_none())
    }
    self$insert <- function(index, item) {
      if (!is.null(ml) && length(self$.items) >= ml) py_raise("IndexError", "deque already at its maximum size")
      grown <- py_list(self$.items)
      grown$insert(index, item)
      self$.items <- grown$.items
      invisible(py_none())
    }
    self$as_r_list <- function() self$.items
    class(self) <- c("pyrt_deque", "pyrt_list", "pyrt_container")
    self
  }

  defaultdict_fn <- function(default_factory = NULL, ...) {
    d <- py_builtin_dict(...)
    orig_get <- d$getitem
    d$default_factory <- default_factory
    d$getitem <- function(key) {
      if (d$contains(key)) return(orig_get(key))
      if (is.null(d$default_factory) || is_py_none(d$default_factory)) {
        py_raise("KeyError", key)
      }
      val <- py_call(d$default_factory, list())
      d$set(key, val)
      val
    }
    d$copy <- function() defaultdict_fn(d$default_factory, d)
    class(d) <- c("pyrt_defaultdict", class(d))
    d
  }

  counter_fn <- function(iterable = NULL, ...) {
    d <- py_dict()
    if (!is.null(iterable)) {
      if (inherits(iterable, "pyrt_dict")) {
        for (k in iterable$.keys) d$set(k, iterable$getitem(k))
      } else {
        for (item in py_collect(iterable)) {
          cur <- if (d$contains(item)) d$getitem(item) else 0L
          d$set(item, py_add(cur, 1L))
        }
      }
    }
    kw <- list(...)
    if (length(kw) > 0L) {
      nms <- names(kw)
      for (i in seq_along(kw)) d$set(nms[[i]], kw[[i]])
    }
    orig_get <- d$getitem
    d$getitem <- function(key) {
      if (d$contains(key)) orig_get(key) else 0L
    }
    d$most_common <- function(n = NULL) {
      ord <- order(as.numeric(d$.vals), decreasing = TRUE)
      if (!is.null(n) && !is_py_none(n)) {
        ord <- ord[seq_len(min(as.integer(n), length(ord)))]
      }
      py_list(lapply(ord, function(i) py_tuple(list(d$.keys[[i]], d$.vals[[i]]))))
    }
    d$total <- function() py_builtin_sum(py_list(d$.vals))
    d$elements <- function() {
      py_iter(py_list(unlist(lapply(seq_along(d$.keys), function(i) {
        rep(d$.keys[i], max(0L, as.integer(d$.vals[[i]])))
      }), recursive = FALSE)))
    }
    add_counts <- function(iterable, kw, sign) {
      other <- do.call(counter_fn, c(list(iterable), kw), quote = TRUE)
      for (i in seq_along(other$.keys)) {
        key <- other$.keys[[i]]
        d$set(key, py_add(d$getitem(key), py_mul(sign, other$.vals[[i]])))
      }
      py_none()
    }
    d$update <- function(iterable = NULL, ...) add_counts(iterable, list(...), 1L)
    d$subtract <- function(iterable = NULL, ...) add_counts(iterable, list(...), -1L)
    d$copy <- function() counter_fn(d)
    class(d) <- c("pyrt_Counter", class(d))
    d
  }

  namedtuple_fn <- function(typename, field_names, defaults = NULL, ...) {
    fields <- if (is.character(field_names) && length(field_names) == 1L) {
      Filter(nzchar, unlist(strsplit(field_names, "[,[:space:]]+")))
    } else {
      as.character(coerce_items(field_names))
    }
    vals <- if (is.null(defaults)) list() else py_collect(defaults)
    names(vals) <- utils::tail(fields, length(vals))
    make_namedtuple(typename, fields, vals, module = calling_module_name())
  }

  ordered_dict_fn <- function(x = NULL, ...) {
    d <- py_builtin_dict(x, ...)
    reorder <- function(idx) {
      d$.index <- NULL
      for (slot in c(".hashes", ".keys", ".vals")) assign(slot, get(slot, envir = d)[idx], envir = d)
    }
    d$move_to_end <- function(key, last = TRUE) {
      if (!d$contains(key)) py_raise("KeyError", key)
      at <- which(d$.hashes == hash_key(key))[[1L]]
      others <- setdiff(seq_along(d$.keys), at)
      reorder(if (py_bool(last)) c(others, at) else c(at, others))
      py_none()
    }
    d$popitem <- function(last = TRUE) {
      n <- length(d$.keys)
      if (n == 0L) py_raise("KeyError", "dictionary is empty")
      at <- if (py_bool(last)) n else 1L
      pair <- py_tuple(list(d$.keys[[at]], d$.vals[[at]]))
      reorder(setdiff(seq_len(n), at))
      pair
    }
    d$copy <- function() ordered_dict_fn(d)
    same_items <- d$equals
    d$equals <- function(other) {
      other <- data_of(other)
      if (!same_items(other)) return(FALSE)
      # Order matters between two `OrderedDict` objects only.
      !inherits(other, "pyrt_OrderedDict") || all(as.logical(Map(py_eq, d$.keys, other$.keys)))
    }
    class(d) <- c("pyrt_OrderedDict", class(d))
    d
  }

  type_marked <- function(fn, name) structure(fn, pyrt_type = name)
  make_mod_env(
    abc = module_from_list(shared_abc_types()),
    deque = type_marked(deque_fn, "deque"),
    defaultdict = type_marked(defaultdict_fn, "defaultdict"),
    Counter = type_marked(counter_fn, "Counter"),
    OrderedDict = type_marked(ordered_dict_fn, "OrderedDict"),
    namedtuple = namedtuple_fn,
    UserDict = user_dict_class(shared_abc_types()$MutableMapping),
    UserList = user_list_class(shared_abc_types()$MutableSequence),
    UserString = user_string_class(shared_abc_types()$Sequence),
    ChainMap = chain_map_class(shared_abc_types()$MutableMapping)
  )
}

#' @export
format.pyrt_OrderedDict <- function(x, ...) {
  if (length(x$.keys) == 0L) "OrderedDict()" else sprintf("OrderedDict(%s)", NextMethod())
}

# Constructor of a namedtuple type. `members` are the methods, properties and
# constants of a class that extends it, and `parent` the type it extends.
make_namedtuple <- function(typename, fields, defaults = list(), members = list(), parent = NULL, module = NULL) {
  type <- new.env(parent = emptyenv())
  default_fns <- lapply(defaults, function(val) function() val)
  make <- function(vals) {
    tup <- py_tuple(unname(vals))
    attr(tup, "nt_typename") <- typename
    attr(tup, "nt_fields") <- fields
    attr(tup, "nt_make") <- make
    attr(tup, "nt_type") <- type
    class(tup) <- c("pyrt_namedtuple", class(tup))
    tup
  }
  ctor <- function(...) make(bind_fields(typename, fields, list(...), default_fns))
  for (nm in names(members)) attr(ctor, nm) <- bind_descriptor(members[[nm]], NULL, function(...) type$ctor(...))
  attr(ctor, "__name__") <- typename
  attr(ctor, "__module__") <- module
  attr(ctor, "_fields") <- py_tuple(as.list(fields))
  attr(ctor, "_make") <- function(iterable) do.call(ctor, py_collect(iterable), quote = TRUE)
  attr(ctor, "nt_type") <- type
  type$ctor <- ctor
  type$fields <- fields
  type$defaults <- defaults
  type$members <- members
  type$parent <- parent
  ctor
}

# `Point.x`, which code uses to document the field.
namedtuple_field <- function(type, field) {
  if (is.null(type$getters[[field]])) {
    getter <- new.env(parent = emptyenv())
    getter$`__doc__` <- sprintf("Alias for field number %d", match(field, type$fields) - 1L)
    getter$`__get__` <- function(instance, owner = NULL) {
      if (is.null(instance)) getter else py_getattr(instance, field)
    }
    type$getters[[field]] <- structure(getter, class = "pyrt_tuplegetter")
  }
  type$getters[[field]]
}

is_namedtuple_type <- function(x) is.function(x) && !is.null(attr(x, "nt_type", exact = TRUE))

# The type of a namedtuple, or `NULL` for any other object.
namedtuple_type <- function(x) {
  if (!inherits(x, "pyrt_namedtuple")) return(NULL)
  attr(x, "nt_type", exact = TRUE)$ctor
}

is_namedtuple_of <- function(x, ctor) {
  type <- if (inherits(x, "pyrt_namedtuple")) attr(x, "nt_type", exact = TRUE)
  while (!is.null(type)) {
    if (identical(type, attr(ctor, "nt_type", exact = TRUE))) return(TRUE)
    type <- type$parent
  }
  FALSE
}

# `class P(NamedTuple)` and `class P(namedtuple("P", "x y"))`.
subclass_namedtuple <- function(name, bases, dict) {
  unsupported <- setdiff(
    grep("^__.*__$", names(dict), value = TRUE),
    c("__slots__", "__doc__", "__module__", "__annotations__", "__repr__")
  )
  if (length(bases) > 1L || length(unsupported) > 0L) {
    py_raise("NotImplementedError", sprintf(
      "pyrt does not support %s in the namedtuple class '%s'",
      if (length(unsupported) > 0L) paste(unsupported, collapse = ", ") else "several bases", name
    ))
  }
  parent <- attr(bases[[1L]], "nt_type", exact = TRUE)
  declared <- dict[[".py_fields"]]
  annotate <- dict[[".py_annotate"]]
  dict[c(".py_fields", ".py_annotate")] <- NULL
  with_annotations <- function(type) {
    attr(type, ".py_annotate") <- remember_annotations(annotate)
    type
  }
  # Only a direct subclass of `typing.NamedTuple` declares fields.
  if (isTRUE(parent$is_root)) {
    return(with_annotations(
      make_namedtuple(
        name, declared, dict[intersect(declared, names(dict))], dict[setdiff(names(dict), declared)],
        module = calling_module_name()
      )
    ))
  }
  members <- parent$members
  members[names(dict)] <- dict
  with_annotations(make_namedtuple(name, parent$fields, parent$defaults, members, parent, calling_module_name()))
}

#' @export
format.pyrt_namedtuple <- function(x, ...) {
  own_repr <- attr(x, "nt_type", exact = TRUE)$members$`__repr__`
  if (!is.null(own_repr)) return(own_repr(x))
  typename <- attr(x, "nt_typename", exact = TRUE)
  if (is.null(typename)) return(NextMethod())
  fields <- attr(x, "nt_fields", exact = TRUE)
  sprintf("%s(%s)", typename, paste0(fields, "=", vapply(x$items, py_repr, character(1)), collapse = ", "))
}

#' @export
format.pyrt_Counter <- function(x, ...) {
  if (length(x$.keys) == 0L) return("Counter()")
  sorted <- py_dict()
  for (pair in x$most_common()$as_r_list()) sorted$set(pair$items[[1L]], pair$items[[2L]])
  sprintf("Counter(%s)", format(sorted))
}

#' @export
format.pyrt_defaultdict <- function(x, ...) {
  sprintf("defaultdict(%s, %s)", py_repr(x$default_factory), NextMethod())
}

#' @export
format.pyrt_deque <- function(x, ...) {
  items <- format(py_list(x$as_r_list()))
  if (is.null(x$maxlen)) sprintf("deque(%s)", items) else sprintf("deque(%s, maxlen=%d)", items, x$maxlen)
}

# `Counter + Counter` and `Counter - Counter` keep only positive counts.
combine_counters <- function(x, y, combine) {
  out <- build_collections_module()$Counter()
  for (key in c(x$.keys, y$.keys)) {
    count <- combine(x$get(key, 0L), y$get(key, 0L))
    if (py_gt(count, 0L)) out$set(key, count)
  }
  out
}

is_counter <- function(x) inherits(x, "pyrt_Counter")
smaller_count <- function(a, b) if (py_lt(a, b)) a else b
larger_count <- function(a, b) if (py_lt(a, b)) b else a

# Whether `compare` holds for every count; a missing key counts as 0.
counters_all <- function(x, y, compare) {
  for (key in c(x$.keys, y$.keys)) {
    if (!compare(x$get(key, 0L), y$get(key, 0L))) return(FALSE)
  }
  TRUE
}

#' @export
`$.pyrt_namedtuple` <- function(x, name) {
  fields <- attr(x, "nt_fields", exact = TRUE)
  if (name == "_fields") return(py_tuple(as.list(fields)))
  if (name == "_asdict") {
    return(function() {
      items <- get("items", envir = x, inherits = FALSE)
      d <- py_dict()
      for (i in seq_along(fields)) d$set(fields[[i]], items[[i]])
      d
    })
  }
  if (name == "_replace") {
    return(function(...) {
      vals <- stats::setNames(get("items", envir = x, inherits = FALSE), fields)
      changes <- list(...)
      unknown <- setdiff(names(changes), fields)
      if (length(unknown) > 0L) {
        py_raise("ValueError", sprintf("Got unexpected field names: ['%s']", paste(unknown, collapse = "', '")))
      }
      vals[names(changes)] <- changes
      attr(x, "nt_make", exact = TRUE)(vals)
    })
  }
  members <- attr(x, "nt_type", exact = TRUE)$members
  if (name %in% names(members)) {
    return(bind_descriptor(members[[name]], x, namedtuple_type(x)))
  }
  if (name %in% c("count", "index") && !(name %in% fields)) return(NextMethod("$"))
  idx <- match(name, fields)
  if (!is.na(idx)) {
    items <- get("items", envir = x, inherits = FALSE)
    return(items[[idx]])
  }
  NextMethod("$")
}

# ---- 6. `re` ----------------------------------------------------------------

# PCRE pattern that skips `n` characters, which is what a start position means.
# A repeat count may not exceed 65535.
re_skip <- function(n, lazy = FALSE) {
  whole <- n %/% 65535L
  paste0(
    "\\A(?s:", if (whole > 0L) sprintf("(?:.{65535}){%d}", whole), sprintf(".{%d}", n %% 65535L),
    if (lazy) ".*?", ")\\K"
  )
}

re_flag_letters <- c(i = 2L, m = 8L, s = 16L, x = 64L)

# The flags that a pattern sets itself, as `(?im)` at its start does.
re_inline_flags <- function(pattern) {
  found <- regmatches(pattern, regexpr("^\\(\\?[aiLmsux]+\\)", pattern, perl = TRUE))
  if (length(found) == 0L) return(list(flags = 0L, pattern = pattern))
  known <- c(re_flag_letters, a = 256L, u = 32L, L = 4L)
  letters <- strsplit(substr(found, 3L, nchar(found) - 1L), "", fixed = TRUE)[[1L]]
  list(flags = Reduce(bitwOr, known[letters]), pattern = substring(pattern, nchar(found) + 1L))
}

build_re_module <- function() {
  re_error <- py_class("PatternError", bases = list("Exception"), dict = list(
    `__module__` = "re",
    `__init__` = function(self, msg, pattern = NULL, pos = NULL) {
      fields <- list(msg = msg, pattern = pattern, pos = pos, lineno = NULL, colno = NULL)
      if (!is.null(pattern) && !is.null(pos)) {
        bytes <- bytes_of(pattern)
        before <- if (is.null(bytes)) substr(data_of(pattern), 1L, pos) else rawToChar(utils::head(bytes, pos))
        lines <- strsplit(paste0(before, "."), "\n", fixed = TRUE)[[1L]]
        fields$lineno <- length(lines)
        fields$colno <- nchar(lines[[length(lines)]])
        msg <- sprintf("%s at position %d", msg, as.integer(pos))
        if (grepl("\n", if (is.null(bytes)) data_of(pattern) else rawToChar(bytes), fixed = TRUE)) {
          msg <- sprintf("%s (line %d, column %d)", msg, fields$lineno, fields$colno)
        }
      }
      for (name in names(fields)) py_setattr(self, name, fields[[name]])
      py_super(re_error, self)$`__init__`(msg)
    }
  ))

  unescape <- c(n = "\n", t = "\t", r = "\r", f = "\f", v = "\v", a = "\a", "\\" = "\\")

  # Replacement template such as `\1-\g<name>` with the groups of `m` filled in.
  expand_template <- function(template, m) {
    hits <- gregexpr("(?s)\\\\(g<[^>]+>|0[0-7]{0,2}|[1-3][0-7]{2}|[0-9]{1,2}|.)", template, perl = TRUE)
    parts <- regmatches(template, hits)[[1L]]
    if (length(parts) == 0L) return(template)
    filled <- vapply(parts, function(part) {
      body <- substring(part, 2L)
      if (startsWith(body, "g<")) {
        body <- substr(body, 3L, nchar(body) - 1L)
      } else if (body %in% names(unescape)) {
        return(unescape[[body]])
      } else if (grepl("^(0|[0-7]{3})", body)) {
        return(points_text(strtoi(body, 8L)))
      } else if (!grepl("^[0-9]", body)) {
        if (grepl("^[A-Za-z]", body)) py_raise(re_error(paste("bad escape", part)))
        return(part)
      }
      val <- m$group(if (grepl("^[0-9]+$", body)) as.integer(body) else body)
      if (is.null(val)) "" else val
    }, character(1), USE.NAMES = FALSE)
    regmatches(template, hits) <- list(filled)
    template
  }

  make_match_obj <- function(text, m_start, m_len, cap_start, cap_len, cap_names, pattern) {
    starts <- c(m_start, cap_start)
    ends <- starts + c(m_len, cap_len)
    unset <- starts <= 0L
    index_of <- function(idx) {
      pos <- if (is.character(idx)) match(idx, cap_names) else as.integer(idx)
      if (is.na(pos) || pos < 0L || pos >= length(starts)) py_raise("IndexError", "no such group")
      pos + 1L
    }
    group_text <- function(i, default = NULL) {
      if (unset[[i]]) default else substr(text, starts[[i]], ends[[i]] - 1L)
    }
    self <- new.env(parent = emptyenv())
    self$group <- function(...) {
      idx <- list(...)
      if (length(idx) == 0L) idx <- list(0L)
      vals <- lapply(idx, function(i) group_text(index_of(i)))
      if (length(vals) == 1L) vals[[1L]] else py_tuple(vals)
    }
    self$groups <- function(default = NULL) {
      py_tuple(lapply(seq_along(cap_start) + 1L, group_text, default = default))
    }
    self$groupdict <- function(default = NULL) {
      d <- py_dict()
      for (i in which(nzchar(cap_names))) d$set(cap_names[[i]], group_text(i + 1L, default))
      d
    }
    self$start <- function(idx = 0L) if (unset[[index_of(idx)]]) -1L else starts[[index_of(idx)]] - 1L
    self$end <- function(idx = 0L) if (unset[[index_of(idx)]]) -1L else ends[[index_of(idx)]] - 1L
    self$span <- function(idx = 0L) py_tuple(list(self$start(idx), self$end(idx)))
    self$expand <- function(template) expand_template(template, self)
    self$string <- text
    self$re <- pattern
    last <- which(!unset[-1L])
    self$lastindex <- if (length(last) > 0L) last[[which.max(ends[last + 1L])]] else NULL
    self$lastgroup <- if (!is.null(self$lastindex) && nzchar(cap_names[[self$lastindex]])) {
      cap_names[[self$lastindex]]
    }
    class(self) <- "pyrt_re_Match"
    self
  }

  # A bytes pattern is matched as text with one character for each byte.
  as_text <- function(bytes) if (length(bytes) == 0L) "" else points_text(as.integer(bytes))
  as_bytes <- function(text) {
    if (is.character(text)) return(as.raw(text_points(text)))
    if (inherits(text, "pyrt_tuple")) return(py_tuple(lapply(text$items, as_bytes)))
    text
  }
  bytes_match <- function(m, string, pattern) {
    text_match <- list2env(as.list.environment(m, all.names = TRUE), parent = emptyenv())
    m$group <- function(...) as_bytes(text_match$group(...))
    m$groups <- function(default = NULL) {
      found <- text_match$groups(missing_sentinel)$items
      py_tuple(lapply(found, function(x) if (inherits(x, "pyrt_missing")) default else as_bytes(x)))
    }
    m$groupdict <- function(default = NULL) {
      found <- text_match$groupdict(missing_sentinel)
      for (key in found$.keys) {
        value <- found$getitem(key)
        found$set(key, if (inherits(value, "pyrt_missing")) default else as_bytes(value))
      }
      found
    }
    m$expand <- function(template) as_bytes(expand_template(as_text(template), text_match))
    m$string <- string
    m$re <- pattern
    m
  }
  compile_bytes <- function(source, flags) {
    inner <- compile_fn(as_text(source), bitwOr(as.integer(flags), 256L))
    self <- new.env(parent = emptyenv())
    subject <- function(string) {
      bytes <- bytes_of(data_of(string))
      if (is.null(bytes)) py_raise("TypeError", "cannot use a bytes pattern on a string-like object")
      as_text(bytes)
    }
    wrap <- function(m, string) if (!is.null(m)) bytes_match(m, string, self)
    for (name in c("search", "match", "fullmatch")) local({
      find <- inner[[name]]
      self[[name]] <- function(string, pos = 0L, endpos = NULL) wrap(find(subject(string), pos, endpos), string)
    })
    self$finditer <- function(string, ...) {
      py_iter(py_list(lapply(py_collect(inner$finditer(subject(string), ...)), wrap, string)))
    }
    self$findall <- function(string, ...) {
      py_list(lapply(inner$findall(subject(string), ...)$as_r_list(), as_bytes))
    }
    self$subn <- function(repl, string, count = 0L) {
      new <- if (is.function(repl)) {
        function(m) as_text(bytes_of(repl(wrap(m, string))))
      } else {
        as_text(bytes_of(repl))
      }
      out <- inner$subn(new, subject(string), count)$items
      py_tuple(list(as_bytes(out[[1L]]), out[[2L]]))
    }
    self$sub <- function(repl, string, count = 0L) self$subn(repl, string, count)$items[[1L]]
    self$split <- function(string, maxsplit = 0L) {
      py_list(lapply(inner$split(subject(string), maxsplit)$as_r_list(), as_bytes))
    }
    self$pattern <- source
    self$flags <- bitwAnd(inner$flags, bitwNot(if (bitwAnd(as.integer(flags), 256L) == 0L) 256L else 0L))
    self$groups <- inner$groups
    self$groupindex <- inner$groupindex
    class(self) <- "pyrt_re_Pattern"
    self
  }

  compile_fn <- function(pattern, flags = 0L) {
    if (inherits(pattern, "pyrt_re_Pattern")) return(pattern)
    pattern <- data_of(pattern)
    if (!is.null(bytes_of(pattern))) return(compile_bytes(bytes_of(pattern), flags))
    if (!is.character(pattern)) py_raise("TypeError", "first argument must be string or compiled pattern")
    inline <- re_inline_flags(pattern)
    flags <- bitwOr(as.integer(flags), inline$flags)
    letters <- names(re_flag_letters)[bitwAnd(flags, re_flag_letters) != 0L]
    verbose <- bitwAnd(flags, 64L) != 0L
    core <- paste0(
      "(?", if (length(letters) > 0L) paste(letters, collapse = ""), ":",
      to_pcre(inline$pattern, verbose), if (verbose) "\n", ")"
    )
    # Match by Unicode character class unless `re.ASCII` is given.
    ascii_only <- bitwAnd(flags, 256L) != 0L
    prepare <- function(string, before, after) {
      ucp <- !ascii_only && !is.na(string) && !identical(Encoding(enc2utf8(string)), "unknown")
      paste0(if (ucp) "(*UCP)", before, core, after)
    }
    run_regex <- function(fn, string, before = "", after = "") {
      string <- data_of(string)
      if (!is.null(bytes_of(string))) py_raise("TypeError", "cannot use a string pattern on a bytes-like object")
      if (!is.character(string)) {
        py_raise("TypeError", sprintf("expected string or bytes-like object, got '%s'", type_label(string)))
      }
      tryCatch(
        fn(prepare(string, before, after), enc2utf8(string), perl = TRUE),
        warning = function(w) py_raise(re_error(conditionMessage(w))),
        error = function(e) if (inherits(e, "pyrt_exception")) stop(e) else py_raise(re_error(conditionMessage(e)))
      )
    }

    self <- new.env(parent = emptyenv())
    as_match <- function(string, m, i) {
      caps <- attr(m, "capture.start")
      has_caps <- !is.null(caps)
      make_match_obj(
        string, m[[i]], attr(m, "match.length")[[i]],
        if (has_caps) as.integer(caps[i, ]) else integer(),
        if (has_caps) as.integer(attr(m, "capture.length")[i, ]) else integer(),
        if (has_caps) attr(m, "capture.names") else character(), self
      )
    }
    match_once <- function(string, before, after = "", endpos = NULL) {
      string <- data_of(string)
      if (!is.null(endpos)) string <- substr(string, 1L, endpos)
      m <- run_regex(regexpr, string, before, after)
      if (m[[1L]] < 0L) NULL else as_match(string, m, 1L)
    }
    all_matches <- function(string, limit = Inf) {
      string <- data_of(string)
      m <- run_regex(gregexpr, string)[[1L]]
      found <- if (m[[1L]] < 0L) list() else lapply(seq_len(min(length(m), limit)), as_match, string = string, m = m)
      # `gregexpr()` never reports an empty match at the end of the string.
      n <- nchar(string)
      last <- if (length(found) > 0L) found[[length(found)]]
      if (length(found) < limit && (is.null(last) || !identical(last$start(), n))) {
        at_end <- match_once(string, re_skip(n))
        if (!is.null(at_end)) found <- c(found, list(at_end))
      }
      found
    }
    match_value <- function(m) {
      groups <- m$groups("")$items
      if (length(groups) == 0L) m$group() else if (length(groups) == 1L) groups[[1L]] else py_tuple(groups)
    }

    self$pattern <- pattern
    self$flags <- if (ascii_only) flags else bitwOr(flags, 32L)
    self$search <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos), lazy = TRUE) else "", endpos = endpos)
    }
    self$match <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos)) else "\\A", endpos = endpos)
    }
    self$fullmatch <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos)) else "\\A", "\\z", endpos)
    }
    matches_from <- function(string, pos, endpos) {
      string <- data_of(string)
      if (pos <= 0L && is.null(endpos)) return(all_matches(string))
      found <- list()
      repeat {
        m <- self$search(string, pos, endpos)
        if (is.null(m)) return(found)
        found[[length(found) + 1L]] <- m
        pos <- max(m$end(), m$start() + 1L)
        if (pos > min(nchar(string), endpos)) return(found)
      }
    }
    self$finditer <- function(string, pos = 0L, endpos = NULL) py_iter(py_list(matches_from(string, pos, endpos)))
    self$findall <- function(string, pos = 0L, endpos = NULL) {
      py_list(lapply(matches_from(string, pos, endpos), match_value))
    }
    self$subn <- function(repl, string, count = 0L) {
      string <- data_of(string)
      found <- all_matches(string, if (count > 0L) as.integer(count) else Inf)
      out <- character()
      from <- 1L
      for (m in found) {
        new <- if (is.function(repl)) repl(m) else expand_template(repl, m)
        out <- c(out, substr(string, from, m$start()), new)
        from <- m$end() + 1L
      }
      py_tuple(list(paste(c(out, substring(string, from)), collapse = ""), length(found)))
    }
    self$sub <- function(repl, string, count = 0L) self$subn(repl, string, count)$items[[1L]]
    self$split <- function(string, maxsplit = 0L) {
      string <- data_of(string)
      out <- list()
      from <- 1L
      for (m in all_matches(string, if (maxsplit > 0L) as.integer(maxsplit) else Inf)) {
        out <- c(out, list(substr(string, from, m$start())), m$groups()$items)
        from <- m$end() + 1L
      }
      py_list(c(out, list(substring(string, from))))
    }
    class(self) <- "pyrt_re_Pattern"
    # Report a malformed pattern when it is compiled.
    group_names <- attr(run_regex(regexpr, ""), "capture.names")
    self$groups <- length(group_names)
    self$groupindex <- py_dict()
    for (i in which(nzchar(group_names))) self$groupindex$set(group_names[[i]], i)
    self$groupindex <- py_stdlib("types")$MappingProxyType(self$groupindex)
    self
  }

  special <- strsplit("()[]{}?*+-|^$\\.&~# \t\n\r\v\f", "")[[1L]]
  make_mod_env(
    IGNORECASE = 2L, I = 2L, MULTILINE = 8L, M = 8L, DOTALL = 16L, S = 16L,
    VERBOSE = 64L, X = 64L, ASCII = 256L, A = 256L, UNICODE = 32L, U = 32L,
    error = re_error,
    compile = compile_fn,
    `_compile` = function(pattern, flags) compile_fn(pattern, flags),
    search = function(pattern, string, flags = 0L) compile_fn(pattern, flags)$search(string),
    match = function(pattern, string, flags = 0L) compile_fn(pattern, flags)$match(string),
    fullmatch = function(pattern, string, flags = 0L) compile_fn(pattern, flags)$fullmatch(string),
    findall = function(pattern, string, flags = 0L) compile_fn(pattern, flags)$findall(string),
    finditer = function(pattern, string, flags = 0L) compile_fn(pattern, flags)$finditer(string),
    sub = function(pattern, repl, string, count = 0L, flags = 0L) compile_fn(pattern, flags)$sub(repl, string, count),
    subn = function(pattern, repl, string, count = 0L, flags = 0L) {
      compile_fn(pattern, flags)$subn(repl, string, count)
    },
    split = function(pattern, string, maxsplit = 0L, flags = 0L) compile_fn(pattern, flags)$split(string, maxsplit),
    Pattern = structure(function(...) py_raise("TypeError", "cannot create 're.Pattern' instances"), pyrt_type = "re.Pattern"),
    Match = structure(function(...) py_raise("TypeError", "cannot create 're.Match' instances"), pyrt_type = "re.Match"),
    NOFLAG = 0L,
    LOCALE = 4L, L = 4L,
    PatternError = re_error,
    purge = function() py_none(),
    escape = function(pattern) {
      if (!is.null(bytes <- bytes_of(pattern))) {
        special_bytes <- bytes %in% charToRaw(paste(special, collapse = ""))
        return(as.raw(unlist(Map(function(b, s) if (s) c(charToRaw("\\"), b) else b, as.list(bytes), special_bytes))))
      }
      chars <- str_chars(pattern)
      paste0(ifelse(chars %in% special, "\\", ""), chars, collapse = "")
    }
  )
}

# ---- 7. `json` --------------------------------------------------------------

build_json_module <- function() {
  decode_error <- py_class("JSONDecodeError", bases = list("ValueError"), dict = list(
    `__init__` = function(self, msg, doc, pos) {
      before <- str_chars(doc)[seq_len(pos)]
      newlines <- which(before == "\n")
      column <- if (length(newlines) > 0L) pos - max(newlines) + 1L else pos + 1L
      line <- length(newlines) + 1L
      fields <- .subset2(self, "__dict__")
      text <- sprintf("%s: line %d column %d (char %d)", msg, line, column, pos)
      assign("args", py_tuple(list(text)), envir = fields)
      list2env(list(msg = msg, doc = doc, pos = pos, lineno = line, colno = column), envir = fields)
      py_none()
    }
  ))

  escapes <- c("\"" = "\\\"", "\\" = "\\\\", "\n" = "\\n", "\r" = "\\r", "\t" = "\\t", "\b" = "\\b", "\f" = "\\f")
  json_string <- function(s, ensure_ascii) {
    if (!has_nul(s) && !grepl(if (ensure_ascii) "[^ !#-\\[\\]-~]" else "[\"\\\\[:cntrl:]]", s, perl = TRUE)) {
      return(paste0("\"", s, "\""))
    }
    chars <- str_chars(s)
    codes <- text_points(s)
    out <- chars
    known <- chars %in% names(escapes)
    out[known] <- escapes[chars[known]]
    as_hex <- !known & (codes < 32L | (ensure_ascii & codes > 126L))
    out[as_hex] <- vapply(codes[as_hex], function(cp) {
      if (cp <= 0xffff) return(sprintf("\\u%04x", cp))
      cp <- cp - 0x10000L
      sprintf("\\u%04x\\u%04x", 0xd800L + cp %/% 0x400L, 0xdc00L + cp %% 0x400L)
    }, character(1))
    paste0("\"", paste(out, collapse = ""), "\"")
  }

  # The encoder that `cls` gives, and the options of `json.dumps()` as its arguments.
  encoder <- function(cls, skipkeys = FALSE, ensure_ascii = TRUE, check_circular = TRUE, allow_nan = TRUE,
                      indent = NULL, separators = NULL, default = NULL, sort_keys = FALSE, ...) {
    py_call(cls, list(), c(
      list(
        skipkeys = skipkeys, ensure_ascii = ensure_ascii, check_circular = check_circular, allow_nan = allow_nan,
        indent = indent, separators = separators, default = default, sort_keys = sort_keys
      ),
      list(...)
    ))
  }

  dumps <- function(obj, ..., cls = NULL, skipkeys = FALSE, ensure_ascii = TRUE, check_circular = TRUE,
                    allow_nan = TRUE, indent = NULL, separators = NULL, default = NULL, sort_keys = FALSE) {
    if (!is.null(cls)) {
      return(py_getattr(encoder(
        cls, skipkeys, ensure_ascii, check_circular, allow_nan, indent, separators, default, sort_keys, ...
      ), "encode")(obj))
    }
    if (...length() > 0L) refuse_extra("dumps", "JSONEncoder", ...)
    if (!is.null(indent) && !is.character(indent)) indent <- strrep(" ", as.integer(indent))
    seps <- if (is.null(separators)) {
      c(if (is.null(indent)) ", " else ",", ": ")
    } else {
      as.character(py_collect(separators))
    }
    number <- function(x) {
      if (is_int_like(x)) return(as.character(x))
      if (is.finite(x)) return(fmt_py_float(x))
      if (!allow_nan) py_raise("ValueError", paste("Out of range float values are not JSON compliant:", fmt_py_float(x)))
      if (is.nan(x)) "NaN" else if (x > 0) "Infinity" else "-Infinity"
    }
    key_text <- function(key) {
      key <- data_of(key)
      if (is.character(key)) return(key)
      if (is.null(key)) return("null")
      if (is.logical(key)) return(if (key) "true" else "false")
      if (is_num_scalar(key)) return(number(key))
      if (py_bool(skipkeys)) return(NULL)
      py_raise("TypeError", sprintf(
        "keys must be str, int, float, bool or None, not %s", type_label(key)
      ))
    }
    block <- function(open, items, close, level) {
      if (length(items) == 0L) return(paste0(open, close))
      if (is.null(indent)) return(paste0(open, paste(items, collapse = seps[[1L]]), close))
      pad <- paste0("\n", strrep(indent, level + 1L))
      paste0(open, pad, paste(items, collapse = paste0(seps[[1L]], pad)), "\n", strrep(indent, level), close)
    }
    write <- function(x, level, parents) {
      # An object that derives from `dict`, `list`, `str`, ... is written as one.
      x <- data_of(x)
      if (is.null(x)) return("null")
      if (is.logical(x) && length(x) == 1L) return(if (x) "true" else "false")
      if (is_num_scalar(x)) return(number(x))
      if (is.character(x) && length(x) == 1L) return(json_string(x, ensure_ascii))
      is_dict <- inherits(x, "pyrt_dict")
      if (!is_dict && !inherits(x, "pyrt_list") && !inherits(x, "pyrt_tuple")) {
        if (!is.null(default)) return(write(default(x), level, parents))
        py_raise("TypeError", sprintf("Object of type %s is not JSON serializable", type_label(x)))
      }
      if (is.environment(x)) {
        if (any(vapply(parents, identical, logical(1), y = x))) py_raise("ValueError", "Circular reference detected")
        parents <- c(parents, list(x))
      }
      if (!is_dict) {
        items <- vapply(coerce_items(x), write, character(1), level = level + 1L, parents = parents)
        return(block("[", items, "]", level))
      }
      entries <- seq_along(x$.keys)
      if (sort_keys) {
        ordered <- py_builtin_sorted(py_list(as.list(x$.keys)))$as_r_list()
        entries <- vapply(ordered, function(key) {
          which(vapply(x$.keys, py_eq, logical(1), y = key))[[1L]]
        }, integer(1))
      }
      items <- lapply(entries, function(i) {
        key <- key_text(x$.keys[[i]])
        if (!is.null(key)) {
          paste0(json_string(key, ensure_ascii), seps[[2L]], write(x$.vals[[i]], level + 1L, parents))
        }
      })
      block("{", unlist(items), "}", level)
    }
    write(obj, 0L, list())
  }

  refuse_extra <- function(fn, class, ...) {
    extra <- ...names()[1L]
    if (is.null(extra) || !nzchar(extra)) {
      py_raise("TypeError", sprintf("%s() takes 1 positional argument but %d were given", fn, ...length() + 1L))
    }
    py_raise("TypeError", sprintf("%s.__init__() got an unexpected keyword argument '%s'", class, extra))
  }

  loads <- function(s, ..., cls = NULL, object_hook = NULL, parse_float = NULL, parse_int = NULL,
                    parse_constant = NULL, object_pairs_hook = NULL, strict = TRUE) {
    if (is.null(cls)) {
      if (...length() > 0L) refuse_extra("loads", "JSONDecoder", ...)
      return(scan(s, NULL, object_hook, parse_float, parse_int, parse_constant, object_pairs_hook, strict))
    }
    if (!is.null(bytes <- bytes_of(s))) s <- rawToChar(bytes)
    hooks <- list(
      object_hook = object_hook, object_pairs_hook = object_pairs_hook, parse_float = parse_float,
      parse_int = parse_int, parse_constant = parse_constant
    )
    options <- c(hooks[!vapply(hooks, is.null, logical(1))], if (!missing(strict)) list(strict = strict), list(...))
    py_getattr(py_call(cls, list(), options), "decode")(s)
  }

  # Reads the value at the 0-based position `start` and gives it with its end, or
  # the only value in the text if `start` is `NULL`.
  scan <- function(s, start, object_hook, parse_float, parse_int, parse_constant, object_pairs_hook, strict) {
    convert <- function(hook, text, default) if (is.null(hook)) default(text) else hook(text)
    if (!is.null(bytes <- bytes_of(s))) s <- rawToChar(bytes)
    if (!is.character(s)) {
      py_raise("TypeError", sprintf("the JSON object must be str, bytes or bytearray, not %s", type_label(s)))
    }
    Encoding(s) <- "UTF-8"
    chars <- str_chars(s)
    n <- length(chars)
    pos <- if (is.null(start)) 1L else as.integer(start) + 1L
    controls <- if (py_bool(strict)) points_text(0:31, multiple = TRUE)
    fail <- function(message, at = pos) py_raise(decode_error(message, s, as.integer(at) - 1L))
    peek <- function() if (pos <= n) chars[[pos]] else ""
    skip_ws <- function() {
      while (pos <= n && chars[[pos]] %in% c(" ", "\t", "\r", "\n")) pos <<- pos + 1L
    }
    parse_hex4 <- function() {
      digits <- paste(chars[seq.int(pos + 1L, length.out = 4L)], collapse = "")
      if (!grepl("^[0-9a-fA-F]{4}$", digits)) fail("Invalid \\uXXXX escape")
      pos <<- pos + 5L
      strtoi(digits, 16L)
    }
    parse_string <- function() {
      begin <- pos
      pos <<- pos + 1L
      out <- list()
      repeat {
        run <- pos
        while (pos <= n && chars[[pos]] != "\"" && chars[[pos]] != "\\" && !(chars[[pos]] %in% controls)) pos <<- pos + 1L
        if (pos > run) out[[length(out) + 1L]] <- chars[seq.int(run, pos - 1L)]
        if (pos > n) fail("Unterminated string starting at", begin)
        if (chars[[pos]] == "\"") {
          pos <<- pos + 1L
          return(paste(unlist(out), collapse = ""))
        }
        if (chars[[pos]] != "\\") fail("Invalid control character at")
        pos <<- pos + 1L
        esc <- peek()
        if (esc == "u") {
          cp <- parse_hex4()
          if (cp >= 0xd800L && cp <= 0xdbffL && peek() == "\\" && pos < n && chars[[pos + 1L]] == "u") {
            before <- pos
            pos <<- pos + 1L
            trail <- parse_hex4()
            if (trail >= 0xdc00L && trail <= 0xdfffL) {
              cp <- 0x10000L + (cp - 0xd800L) * 0x400L + (trail - 0xdc00L)
            } else {
              pos <<- before
            }
          }
          out[[length(out) + 1L]] <- points_text(cp)
        } else {
          plain <- switch(esc, "\"" = "\"", "\\" = "\\", "/" = "/", b = "\b", f = "\f", n = "\n", r = "\r", t = "\t")
          if (is.null(plain)) fail("Invalid \\escape", pos - 1L)
          out[[length(out) + 1L]] <- plain
          pos <<- pos + 1L
        }
      }
    }
    literals <- list("true" = TRUE, "false" = FALSE, "null" = NULL)
    constants <- list("NaN" = NaN, "Infinity" = Inf, "-Infinity" = -Inf)
    parse_scalar <- function() {
      end <- pos
      while (end <= n && grepl("[-+.0-9A-Za-z]", chars[[end]])) end <- end + 1L
      word <- paste(chars[seq.int(pos, length.out = end - pos)], collapse = "")
      literal <- Filter(function(name) startsWith(word, name), c(names(literals), names(constants)))
      if (length(literal) == 1L) {
        pos <<- pos + nchar(literal)
        if (literal %in% names(literals)) return(literals[[literal]])
        return(convert(parse_constant, literal, function(name) constants[[name]]))
      }
      number <- regmatches(word, regexpr("^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?", word, perl = TRUE))
      if (length(number) == 0L) fail("Expecting value")
      pos <<- pos + nchar(number)
      if (grepl("[.eE]", number)) convert(parse_float, number, text_to_double) else convert(parse_int, number, py_int)
    }
    parse_val <- function() {
      skip_ws()
      ch <- peek()
      if (ch == "\"") return(parse_string())
      if (ch != "{" && ch != "[") return(parse_scalar())
      is_dict <- ch == "{"
      close <- if (is_dict) "}" else "]"
      items <- list()
      pos <<- pos + 1L
      skip_ws()
      if (peek() == close) {
        pos <<- pos + 1L
      } else {
        repeat {
          if (is_dict) {
            skip_ws()
            if (peek() == "}") fail("Illegal trailing comma before end of object", comma)
            if (peek() != "\"") fail("Expecting property name enclosed in double quotes")
            key <- parse_string()
            skip_ws()
            if (peek() != ":") fail("Expecting ':' delimiter")
            pos <<- pos + 1L
            items[[length(items) + 1L]] <- py_tuple(list(key, parse_val()))
          } else {
            skip_ws()
            if (length(items) > 0L && peek() == "]") fail("Illegal trailing comma before end of array", comma)
            items[length(items) + 1L] <- list(parse_val())
          }
          skip_ws()
          sep <- peek()
          if (sep != close && sep != ",") fail("Expecting ',' delimiter")
          comma <- pos
          pos <<- pos + 1L
          if (sep == close) break
        }
      }
      if (!is_dict) return(py_list(items))
      if (!is.null(object_pairs_hook)) return(object_pairs_hook(py_list(items)))
      d <- py_dict(items)
      if (is.null(object_hook)) d else object_hook(d)
    }
    if (!is.null(start) && (pos > n || chars[[pos]] %in% c(" ", "\t", "\r", "\n"))) fail("Expecting value")
    out <- parse_val()
    if (!is.null(start)) return(py_tuple(list(out, pos - 1L)))
    skip_ws()
    if (pos <= n) fail("Extra data")
    out
  }

  add_converted_part(make_mod_env(
    dumps = dumps,
    loads = loads,
    dump = function(obj, fp, ..., cls = NULL) {
      write <- py_getattr(fp, "write")
      if (is.null(cls)) {
        write(dumps(obj, ...))
      } else {
        for (chunk in py_collect(py_getattr(encoder(cls, ...), "iterencode")(obj))) write(chunk)
      }
      py_none()
    },
    load = function(fp, ...) loads(py_getattr(fp, "read")(), ...),
    JSONDecodeError = decode_error,
    `_scan` = function(s, start, decoder) {
      # The functions in R are faster than calls of `float()` and `int()`.
      hook <- function(name, default = NULL) {
        value <- py_getattr(decoder, name)
        if (!is.null(default) && identical(value, py_builtin(default))) NULL else value
      }
      scan(
        s, start, hook("object_hook"), hook("parse_float", "float"), hook("parse_int", "int"),
        hook("parse_constant"), hook("object_pairs_hook"), hook("strict")
      )
    }
  ), "_pyrt_json", c("JSONEncoder", "JSONDecoder"))
}

# ---- 8. `copy`, `heapq`, `bisect`, `string`, and misc stdlib stubs ----------


build_bisect_module <- function() {
  # Number of items before the place of `x`, which is `key()` of an item already.
  place <- function(a, x, lo, hi, key, right) {
    lo <- as.integer(index_value(lo))
    if (lo < 0L) py_raise("ValueError", "lo must be non-negative")
    hi <- if (is.null(hi)) py_len(a) else as.integer(index_value(hi))
    items <- if (inherits(a, "pyrt_list")) a$.items
    while (lo < hi) {
      mid <- (lo + hi) %/% 2L
      item <- if (mid < length(items)) items[[mid + 1L]] else py_getitem(a, mid)
      if (!is.null(key)) item <- py_call(key, list(item))
      before <- if (right) !py_bool(py_lt(x, item)) else py_bool(py_lt(item, x))
      if (before) lo <- mid + 1L else hi <- mid
    }
    lo
  }
  find <- function(right) {
    function(a, x, lo = 0L, hi = NULL, key = NULL) place(a, x, lo, hi, key, right)
  }
  insert <- function(right) {
    function(a, x, lo = 0L, hi = NULL, key = NULL) {
      at <- place(a, if (is.null(key)) x else py_call(key, list(x)), lo, hi, key, right)
      py_getattr(a, "insert")(at, x)
      py_none()
    }
  }
  make_mod_env(
    bisect_left = find(FALSE), bisect_right = find(TRUE), bisect = find(TRUE),
    insort_left = insert(FALSE), insort_right = insert(TRUE), insort = insert(TRUE)
  )
}

# Heaps have the layout that CPython gives them. `before(a, b)` is true if `a`
# belongs above `b`.
heap_down <- function(items, first, at, before) {
  item <- items[at]
  while (at > first) {
    parent <- at %/% 2L
    if (!before(item[[1L]], items[[parent]])) break
    items[at] <- items[parent]
    at <- parent
  }
  items[at] <- item
  items
}

heap_up <- function(items, at, before) {
  n <- length(items)
  first <- at
  item <- items[at]
  child <- 2L * at
  while (child <= n) {
    if (child < n && !before(items[[child]], items[[child + 1L]])) child <- child + 1L
    items[at] <- items[child]
    at <- child
    child <- 2L * at
  }
  items[at] <- item
  heap_down(items, first, at, before)
}

heap_functions <- function(before, suffix = "") {
  check <- function(heap, name, argument = "argument 1") {
    if (!inherits(heap, "pyrt_list")) {
      py_raise("TypeError", sprintf("%s%s() %s must be list, not %s", name, suffix, argument, type_label(heap)))
    }
  }
  top <- function(heap) {
    if (length(heap$.items) == 0L) py_raise("IndexError", "index out of range")
    heap$.items[[1L]]
  }
  replace_top <- function(heap, item) {
    out <- top(heap)
    items <- heap$.items
    items[1L] <- list(item)
    heap$.items <- items
    heap$.items <- heap_up(items, 1L, before)
    out
  }
  list(
    heapify = function(x) {
      check(x, "heapify", "argument")
      items <- x$.items
      for (at in rev(seq_len(length(items) %/% 2L))) items <- heap_up(items, at, before)
      x$.items <- items
      py_none()
    },
    heappush = function(heap, item) {
      check(heap, "heappush")
      heap$append(item)
      heap$.items <- heap_down(heap$.items, 1L, length(heap$.items), before)
      py_none()
    },
    heappop = function(heap) {
      check(heap, "heappop", "argument")
      n <- length(heap$.items)
      if (n < 2L) {
        out <- top(heap)
        heap$.items <- list()
        return(out)
      }
      last <- heap$.items[n]
      heap$.items <- heap$.items[-n]
      replace_top(heap, last[[1L]])
    },
    heapreplace = function(heap, item) {
      check(heap, "heapreplace")
      replace_top(heap, item)
    },
    heappushpop = function(heap, item) {
      check(heap, "heappushpop")
      if (length(heap$.items) > 0L && before(heap$.items[[1L]], item)) replace_top(heap, item) else item
    }
  )
}

build_heapq_module <- function() {
  largest <- heap_functions(function(a, b) py_lt(b, a), "_max")
  names(largest) <- paste0(names(largest), "_max")
  best <- function(n, iterable, key, reverse) {
    items <- py_builtin_sorted(iterable, key = key, reverse = reverse)$as_r_list()
    py_list(items[seq_len(max(0L, min(as.integer(index_value(n)), length(items))))])
  }
  module <- make_mod_env(
    nlargest = function(n, iterable, key = NULL) best(n, iterable, key, TRUE),
    nsmallest = function(n, iterable, key = NULL) best(n, iterable, key, FALSE)
  )
  list2env(c(heap_functions(function(a, b) py_lt(a, b)), largest), envir = module)
  add_converted_part(module, "_pyrt_heapq", "merge")
}

build_string_module <- function() {
  add_converted_part(make_mod_env(
    ascii_lowercase = "abcdefghijklmnopqrstuvwxyz",
    ascii_uppercase = "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
    ascii_letters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
    digits = "0123456789",
    hexdigits = "0123456789abcdefABCDEF",
    octdigits = "01234567",
    punctuation = "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~",
    whitespace = " \t\n\r\x0b\x0c",
    printable = paste0(
      "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
      "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~ \t\n\r\x0b\x0c"
    )
  ), "_pyrt_string", c("Formatter", "Template", "capwords"))
}

build_dataclasses_module <- function() {
  missing_default <- wrap_callable_class(py_class("_MISSING_TYPE"))()
  frozen_error <- py_class("FrozenInstanceError", bases = list("AttributeError"))

  field_fn <- function(default = missing_sentinel, default_factory = NULL, init = TRUE, repr = TRUE,
                       hash = NULL, compare = TRUE, metadata = NULL, kw_only = missing_sentinel) {
    structure(
      list(
        default = if (!is.null(default_factory)) {
          function() py_call(default_factory, list())
        } else if (!inherits(default, "pyrt_missing")) {
          function() default
        },
        init = init, repr = repr, compare = compare,
        kw_only = if (!inherits(kw_only, "pyrt_missing")) py_bool(kw_only),
        shown = list(
          default = if (inherits(default, "pyrt_missing")) missing_default else default,
          default_factory = if (is.null(default_factory)) missing_default else default_factory,
          hash = hash, metadata = if (is.null(metadata)) py_dict() else metadata
        )
      ),
      class = "pyrt_dataclass_field"
    )
  }

  class_fields <- function(cls) get0("dataclass_fields", envir = unwrap_cls(cls), inherits = FALSE)

  fields_of <- function(obj, init_vars = FALSE) {
    cls <- if (inherits(obj, "pyrt_instance")) obj$`__class__` else obj
    found <- if (inherits(cls, "pyrt_class")) {
      Filter(Negate(is.null), lapply(.subset2(unwrap_cls(cls), "mro"), class_fields))
    }
    if (length(found) > 0L) (if (init_vars) identity else stored)(found[[1L]])
  }

  # Without the pseudo-fields of type `InitVar`, which only `__init__()` takes.
  stored <- function(fields) Filter(function(fld) !isTRUE(fld$init_var), fields)

  # Fields declared in the class body, in order.
  own_fields <- function(env, kw_only) {
    declared <- env$dict[[".py_fields"]]
    if (is.null(declared)) {
      # Packages converted before pyport 0.2.0 do not list the annotated names.
      is_data <- function(nm) !is.function(env$dict[[nm]]) && !startsWith(nm, "__")
      declared <- Filter(is_data, names(env$dict))
    }
    fields <- lapply(declared, function(nm) {
      if (!(nm %in% names(env$dict))) return(field_fn())
      val <- env$dict[[nm]]
      if (inherits(val, "pyrt_dataclass_field")) return(val)
      if (inherits(val, c("pyrt_list", "pyrt_dict", "pyrt_set")) && !inherits(val, "pyrt_frozenset")) {
        py_raise("ValueError", sprintf(
          "mutable default <class '%s'> for field %s is not allowed: use default_factory", type_label(val), nm
        ))
      }
      field_fn(default = val)
    })
    names(fields) <- declared
    # `field(kw_only=)` wins over the position after `_: KW_ONLY` and the class.
    for (nm in declared) {
      fields[[nm]]$init_var <- nm %in% env$dict[[".py_init_vars"]]
      if (is.null(fields[[nm]]$kw_only)) {
        fields[[nm]]$kw_only <- py_bool(kw_only) || nm %in% env$dict[[".py_kw_only"]]
      }
    }
    fields
  }

  field_cls <- py_class("Field", dict = list(`__repr__` = function(self) {
    nms <- unlist(instance_dict(self)$.keys)
    vals <- vapply(nms, function(nm) py_repr(py_getattr(self, nm)), character(1))
    sprintf("Field(%s)", paste0(nms, "=", vals, collapse = ","))
  }))

  # What `dataclasses.fields()` returns for one field.
  field_object <- function(nm, fld) {
    out <- wrap_callable_class(field_cls)()
    attrs <- c(list(name = nm), fld$shown, fld[c("init", "repr", "compare", "kw_only")])
    for (attr in names(attrs)) set_instance_attr(out, attr, attrs[[attr]])
    out
  }

  field_table <- function(fields) {
    py_dict(lapply(names(fields), function(nm) list(nm, field_object(nm, fields[[nm]]))))
  }

  decorate <- function(cls, init, repr, eq, order, frozen, unsafe_hash, kw_only, match_args, slots) {
    env <- unwrap_cls(cls)
    cls_name <- .subset2(env, "name")
    fields <- list()
    for (base in rev(.subset2(env, "mro")[-1L])) {
      inherited <- class_fields(base)
      fields[names(inherited)] <- inherited
    }
    own <- own_fields(env, kw_only)
    fields[names(own)] <- own
    env$dataclass_fields <- fields
    dict <- env$dict
    dict[["__dataclass_fields__"]] <- field_table(fields)
    for (nm in names(own)) {
      if (inherits(dict[[nm]], "pyrt_dataclass_field")) {
        # The class has the value of `default`, but none for a `default_factory`.
        value <- own[[nm]]$shown$default
        dict[nm] <- if (identical(value, missing_default)) NULL else list(value)
      }
    }
    # A class that defines `__eq__` holds `__hash__` as `None`.
    if (is.null(dict[["__hash__"]])) dict[["__hash__"]] <- NULL
    define <- function(nm, fn) if (!(nm %in% names(dict))) dict[[nm]] <<- fn

    in_init <- names(Filter(function(fld) fld$init, fields))
    keyword_only <- names(Filter(function(fld) fld$init && isTRUE(fld$kw_only), fields))
    positional <- setdiff(in_init, keyword_only)
    has_default <- vapply(positional, function(nm) !is.null(fields[[nm]]$default), logical(1))
    misplaced <- which(!has_default & cumsum(has_default) > 0L)
    if (init && length(misplaced) > 0L) {
      after <- max(which(has_default)[which(has_default) < misplaced[[1L]]])
      py_raise("TypeError", sprintf(
        "non-default argument '%s' follows default argument '%s'", positional[[misplaced[[1L]]]], positional[[after]]
      ))
    }
    defaults <- Filter(Negate(is.null), lapply(fields, function(fld) fld$default))
    init_vars <- intersect(setdiff(names(fields), names(stored(fields))), in_init)
    compared <- names(Filter(function(fld) fld$compare, stored(fields)))
    values <- function(obj) py_tuple(lapply(compared, function(nm) py_getattr(obj, nm)))
    comparison <- function(compare) {
      function(self, other) {
        if (!same_class(unwrap_cls(self$`__class__`), unwrap_cls(py_type(other)))) return(not_implemented)
        compare(values(self), values(other))
      }
    }
    if (init) {
      define("__init__", function(.self, ...) {
        self <- .self
        vals <- bind_fields(paste0(cls_name, ".__init__"), in_init, list(...), defaults, keyword_only)
        for (nm in setdiff(names(defaults), in_init)) vals[nm] <- list(defaults[[nm]]())
        for (nm in setdiff(names(vals), init_vars)) set_instance_attr(self, nm, vals[[nm]])
        post_init <- py_getattr_default(self, "__post_init__", NULL)
        if (!is.null(post_init)) do.call(post_init, unname(vals[init_vars]), quote = TRUE)
        py_none()
      })
    }
    if (repr) {
      define("__repr__", function(self) {
        shown <- names(Filter(function(fld) fld$repr, stored(fields)))
        vals <- vapply(shown, function(nm) py_repr(py_getattr(self, nm)), character(1))
        sprintf("%s(%s)", cls_name, paste0(shown, "=", vals, collapse = ", "))
      })
    }
    if (eq) define("__eq__", comparison(py_eq))
    if (order) {
      define("__lt__", comparison(py_lt))
      define("__le__", comparison(py_le))
      define("__gt__", comparison(py_gt))
      define("__ge__", comparison(py_ge))
    }
    if (unsafe_hash || (eq && frozen)) {
      define("__hash__", function(self) values(self))
    } else if ("__eq__" %in% names(dict) && !("__hash__" %in% names(dict))) {
      dict["__hash__"] <- list(NULL)
    }
    if (frozen) {
      define("__setattr__", function(self, name, value) {
        py_raise(frozen_error(sprintf("cannot assign to field '%s'", name)))
      })
    }
    if (match_args) define("__match_args__", py_tuple(as.list(positional)))
    if (slots) {
      if ("__slots__" %in% names(dict)) {
        py_raise("TypeError", sprintf("%s already specifies __slots__", cls_name))
      }
      dict[["__slots__"]] <- py_tuple(as.list(names(own)))
      declare_slots(env, dict[["__slots__"]])
    }
    env$dict <- dict
    cls
  }

  dataclass_fn <- function(cls = NULL, init = TRUE, repr = TRUE, eq = TRUE, order = FALSE, unsafe_hash = FALSE,
                           frozen = FALSE, match_args = TRUE, kw_only = FALSE, slots = FALSE) {
    wrap <- function(target) decorate(target, init, repr, eq, order, frozen, unsafe_hash, kw_only, match_args, slots)
    if (is.null(cls)) wrap else wrap(cls)
  }

  # `convert` applied to every dataclass instance inside `x`.
  map_instances <- function(x, convert) {
    recurse <- function(val) map_instances(val, convert)
    if (inherits(x, "pyrt_instance") && !is.null(fields_of(x))) {
      nms <- names(fields_of(x))
      return(convert(nms, lapply(nms, function(nm) recurse(py_getattr(x, nm)))))
    }
    if (inherits(x, "pyrt_dict")) {
      return(py_builtin_dict(py_list(lapply(seq_along(x$.keys), function(i) {
        py_tuple(list(x$.keys[[i]], recurse(x$.vals[[i]])))
      }))))
    }
    if (inherits(x, "pyrt_namedtuple")) return(x)
    if (inherits(x, "pyrt_tuple")) return(py_tuple(lapply(x$items, recurse)))
    if (inherits(x, "pyrt_list")) return(py_list(lapply(x$as_r_list(), recurse)))
    x
  }

  make_mod_env(
    dataclass = dataclass_fn,
    field = field_fn,
    fields = function(class_or_instance) {
      found <- fields_of(class_or_instance)
      if (is.null(found)) py_raise("TypeError", "must be called with a dataclass type or instance")
      table <- py_getattr(class_or_instance, "__dataclass_fields__")
      py_tuple(lapply(names(found), function(nm) py_getitem(table, nm)))
    },
    Field = field_cls,
    MISSING = missing_default,
    KW_ONLY = typing_form("KW_ONLY", "dataclasses.KW_ONLY"),
    InitVar = typing_form("InitVar", "dataclasses.InitVar"),
    FrozenInstanceError = frozen_error,
    is_dataclass = function(obj) !is.null(fields_of(obj)),
    asdict = function(obj, dict_factory = py_builtin("dict")) {
      map_instances(obj, function(nms, vals) {
        dict_factory(py_list(Map(function(name, value) py_tuple(list(name, value)), nms, vals, USE.NAMES = FALSE)))
      })
    },
    astuple = function(obj, tuple_factory = py_builtin("tuple")) {
      map_instances(obj, function(nms, vals) tuple_factory(py_list(vals)))
    },
    replace = function(obj, ...) {
      fields <- if (inherits(obj, "pyrt_instance")) fields_of(obj, init_vars = TRUE)
      if (is.null(fields)) py_raise("TypeError", "replace() should be called on dataclass instances")
      vals <- list(...)
      for (nm in names(fields)) {
        fld <- fields[[nm]]
        if (!fld$init) {
          if (nm %in% names(vals)) {
            py_raise("TypeError", sprintf("field %s is declared with init=False, it cannot be specified with replace()", nm))
          }
        } else if (!(nm %in% names(vals))) {
          if (isTRUE(fld$init_var) && is.null(fld$default)) {
            py_raise("TypeError", sprintf("InitVar '%s' must be specified with replace()", nm))
          }
          vals[nm] <- list(py_getattr(obj, nm))
        }
      }
      do.call(wrap_callable_class(obj$`__class__`), vals, quote = TRUE)
    }
  )
}

# `auto()`, or an expression such as `READ | WRITE` that uses one, in the body of
# an enum. The value is known only once the class is created.
enum_expression <- function(op, ...) {
  expr <- new.env(parent = emptyenv())
  expr$op <- op
  expr$args <- list(...)
  class(expr) <- "pyrt_enum_auto"
  expr
}

# Value of `x`, where `next_value()` supplies the value of a plain `auto()`.
enum_value <- function(x, next_value) {
  if (inherits(x, "pyrt_tuple") && !inherits(x, "pyrt_namedtuple")) {
    return(py_tuple(lapply(x$items, enum_value, next_value = next_value)))
  }
  if (!inherits(x, "pyrt_enum_auto")) return(x)
  if (!exists("value", envir = x, inherits = FALSE)) {
    value <- if (is.null(x$op)) {
      next_value()
    } else {
      args <- lapply(x$args, enum_value, next_value = next_value)
      fn <- switch(sub("^__r?", "__", x$op),
        `__or__` = py_bitor, `__and__` = py_bitand, `__xor__` = py_bitxor, `__invert__` = py_invert,
        `__add__` = py_add, `__sub__` = py_sub, `__mul__` = py_mul, `__lshift__` = py_lshift,
        py_raise("TypeError", sprintf("unsupported operation %s on auto()", x$op))
      )
      do.call(fn, args, quote = TRUE)
    }
    assign("value", value, envir = x)
  }
  get("value", envir = x, inherits = FALSE)
}

enum_ops <- c("__or__", "__and__", "__xor__", "__ror__", "__rand__", "__rxor__", "__invert__")

# Bits that are set in `value`, lowest first.
flag_bits <- function(value) {
  bits <- list()
  bit <- 1L
  while (py_le(bit, value)) {
    if (py_bool(py_bitand(value, bit))) bits <- c(bits, list(bit))
    bit <- py_mul(bit, 2L)
  }
  bits
}

bit_length <- function(value) as.integer(py_getattr(value, "bit_length")())

build_enum_module <- function() {
  raw_value <- function(self) get0("_value_", envir = self$`__dict__`, inherits = FALSE)
  raw_name <- function(self) get0("_name_", envir = self$`__dict__`, inherits = FALSE)
  is_flag <- function(env) any(.subset2(env, "mro_names") == "Flag")
  # `IntFlag` keeps bits that no member names; `Flag` refuses them.
  keeps_bits <- function(env) any(.subset2(env, "mro_names") == "IntFlag")
  class_env <- function(self) unwrap_cls(self$`__class__`)

  # The built-in type that the members derive from, or `NULL`.
  data_type <- function(env) {
    found <- intersect(builtin_ancestors(env), c(immutable_types, "list", "dict", "set", collections_types))
    if (length(found) > 0L) found[[1L]]
  }

  is_member <- function(nm, val) {
    !(nm %in% hidden_members) && !grepl("^(__.*__|_[^_].*_)$", nm) && !is.function(val) &&
      !inherits(val, c("pyrt_property", "pyrt_staticmethod", "pyrt_classmethod"))
  }

  make_member <- function(env, nm, val) {
    mro <- .subset2(env, "mro")
    type_name <- data_type(env)
    args <- if (inherits(val, "pyrt_tuple") && !identical(type_name, "tuple")) val$items else list(val)
    creator <- find_in_mro(mro, "__new__")
    inst <- if (same_class(creator$owner, py_object_class)) {
      new_instance(env)
    } else {
      fn <- if (is.function(creator$attr)) creator$attr else creator$attr$fn
      do.call(fn, c(list(wrap_callable_class(env)), args), quote = TRUE)
    }
    if (!exists("_value_", envir = inst$`__dict__`, inherits = FALSE)) {
      set_instance_attr(inst, "_value_", if (has_data(inst)) data_of(inst) else val)
    }
    set_instance_attr(inst, "_name_", nm)
    init <- find_in_mro(mro, "__init__")
    if (!same_class(init$owner, py_object_class)) do.call(init$attr, c(list(inst), args), quote = TRUE)
    inst
  }

  # Methods of the built-in type come before those of `Enum` in the MRO, but
  # members still print as members and combine as flags.
  prefer_enum_methods <- function(env) {
    if (is.null(data_type(env))) return(invisible(NULL))
    mro <- .subset2(env, "mro")
    is_enum <- vapply(mro, function(k) exists("enum_kind", envir = k, inherits = FALSE), logical(1))
    dict <- .subset2(env, "dict")
    for (nm in c("__repr__", "__str__", "__format__", if (is_flag(env)) enum_ops)) {
      hit <- find_in_mro(mro, nm)
      from_data <- isTRUE(.subset2(hit$owner, "builtin")) && !exists("enum_kind", envir = hit$owner, inherits = FALSE)
      if (from_data) dict[[nm]] <- find_in_mro(mro[is_enum], nm)$attr
    }
    env$dict <- dict
  }

  # Turns the plain values in the body of a new `Enum` subclass into members.
  init_members <- function(.cls, ...) {
    cls <- .cls
    env <- unwrap_cls(cls)
    for (base in .subset2(env, "mro")[-1L]) {
      if (length(get0("enum_members", envir = base, inherits = FALSE)) > 0L) {
        py_raise("TypeError", sprintf("%s cannot extend %s", format(cls_for_print(env)), format(cls_for_print(base))))
      }
    }
    env$enum_kind <- if (is_flag(env)) "flag" else "enum"
    prefer_enum_methods(env)
    set_call(env, function(...) enum_from_names(env, ...))
    nms <- names(.subset2(env, "dict"))
    nms <- nms[vapply(nms, function(nm) is_member(nm, .subset2(env, "dict")[[nm]]), logical(1))]
    if (length(nms) == 0L) return(py_none())
    generate <- find_in_mro(.subset2(env, "mro"), "_generate_next_value_")$attr
    if (!is.function(generate)) generate <- generate$fn
    members <- list()
    values <- list()
    dict <- .subset2(env, "dict")
    for (nm in nms) {
      val <- enum_value(dict[[nm]], function() generate(nm, 1L, length(values), py_list(unname(values))))
      member <- make_member(env, nm, val)
      val <- raw_value(member)
      values <- c(values, list(val))
      same <- Filter(function(m) py_eq(raw_value(m), val), members)
      if (length(same) > 0L) {
        member <- same[[1L]]
      } else if (is_flag(env) && is_int_like(val) && length(flag_bits(val)) != 1L) {
        assign(".multi", TRUE, envir = member)
      }
      members[[nm]] <- member
      dict[[nm]] <- member
      # `__new__` of the next member may look at the members so far.
      env$enum_members <- members
    }
    env$dict <- dict
    if (is_flag(env)) {
      env$flag_cache <- new.env(parent = emptyenv())
      env$flag_mask <- Reduce(py_bitor, Filter(is_int_like, values), 0L)
    }
    set_call(env, function(value, ...) {
      if (...length() > 0L) value <- py_tuple(list(value, ...))
      member_of(env, value)
    })
    py_none()
  }

  cls_for_print <- function(env) wrap_callable_class(env)

  # What calling the class does, unless a metaclass defines `__call__`.
  set_call <- function(env, fn) {
    env$instantiate <- fn
    if (is.null(metaclass_method(env, "__call__"))) env$new <- fn
  }

  # `Color(value)`.
  member_of <- function(env, value) {
    if (inherits(value, "pyrt_instance") && derives_from(unwrap_cls(value$`__class__`), env)) return(value)
    for (m in .subset2(env, "enum_members")) if (py_eq(raw_value(m), value)) return(m)
    missing_hook <- class_getattr(env, "_missing_", NULL)
    hit <- if (!is.null(missing_hook)) missing_hook(value)
    if (!is.null(hit)) return(hit)
    if (is_flag(env) && is_int_like(data_of(value))) return(combined_flag(env, data_of(value)))
    py_raise("ValueError", sprintf("%s is not a valid %s", py_repr(value), .subset2(env, "name")))
  }

  # Flag that no name stands for, such as `READ | EXECUTE`. Made once per value.
  combined_flag <- function(env, value) {
    mask <- .subset2(env, "flag_mask")
    all_bits <- py_sub(py_pow(2L, bit_length(mask)), 1L)
    if (!keeps_bits(env)) {
      in_range <- py_ge(value, py_invert(all_bits)) && py_le(value, all_bits)
      if (!in_range || py_bool(py_bitand(value, py_bitxor(all_bits, mask)))) {
        width <- max(bit_length(value), bit_length(mask))
        digits <- function(x) {
          sign <- if (py_lt(x, 0L)) "1" else "0"
          if (sign == "1") x <- py_add(py_pow(2L, width), x)
          paste0("0b", sign, " ", py_format(x, sprintf("0%db", width)))
        }
        py_raise("ValueError", sprintf(
          "%s invalid value %s\n    given %s\n  allowed %s",
          format(cls_for_print(env)), py_repr(value), digits(value), digits(mask)
        ))
      }
    }
    if (py_lt(value, 0L)) {
      value <- py_add(py_builtin_max(py_add(all_bits, 1L), py_pow(2L, bit_length(value))), value)
      for (m in .subset2(env, "enum_members")) if (py_eq(raw_value(m), value)) return(m)
    }
    key <- as.character(value)
    if (exists(key, envir = .subset2(env, "flag_cache"), inherits = FALSE)) return(get(key, envir = .subset2(env, "flag_cache")))
    singles <- canonical_members(.subset2(env, "enum_members"))
    contained <- Filter(function(m) py_bool(py_bitand(raw_value(m), value)), singles)
    unknown <- py_bitand(value, py_invert(mask))
    label <- paste(vapply(contained, raw_name, character(1)), collapse = "|")
    if (nzchar(label) && py_bool(unknown)) label <- paste0(label, "|", py_str(unknown))
    flag <- new_instance(env)
    type_name <- data_type(env)
    if (!is.null(type_name)) set_data(flag, value)
    set_instance_attr(flag, "_value_", value)
    set_instance_attr(flag, "_name_", if (nzchar(label)) label)
    assign(key, flag, envir = .subset2(env, "flag_cache"))
    flag
  }

  # `Enum("Color", "RED GREEN")`.
  enum_from_names <- function(env, value, names = NULL, ..., module = NULL, qualname = NULL, type = NULL,
                              start = 1L, boundary = NULL) {
    if (is.null(names)) {
      if (length(.subset2(env, "enum_members")) == 0L && !isTRUE(.subset2(env, "builtin"))) {
        py_raise("TypeError", sprintf("%s has no members defined", format(cls_for_print(env))))
      }
      py_raise("ValueError", sprintf("%s is not a valid %s", py_repr(value), .subset2(env, "name")))
    }
    if (is.character(names) && length(names) == 1L) {
      names <- py_list(as.list(strsplit(trimws(gsub(",", " ", names, fixed = TRUE)), "\\s+")[[1L]]))
    }
    generate <- find_in_mro(.subset2(env, "mro"), "_generate_next_value_")$attr
    if (!is.function(generate)) generate <- generate$fn
    body <- list()
    if (inherits(names, "pyrt_dict")) names <- names$items()
    for (item in py_collect(names)) {
      if (is.character(item)) {
        item <- list(item, generate(item, start, length(body), py_list(unname(body))))
      } else {
        item <- coerce_items(item)
      }
      body[item[[1L]]] <- list(item[[2L]])
    }
    wrap_callable_class(py_class(value, bases = c(if (!is.null(type)) list(type), list(env)), dict = body))
  }

  # `IntEnum._convert_()`: replaces constants of a module by members of an enum.
  convert_constants <- function(.cls, name, module, filter, source = NULL, boundary = NULL, as_global = FALSE) {
    globals <- py_getitem(sys_modules(), module)
    if (inherits(globals, "pyrt_package_module")) globals <- .subset2(globals, ".target")
    from <- if (is.null(source)) globals else source
    if (inherits(from, "pyrt_package_module")) from <- .subset2(from, ".target")
    chosen <- sort(Filter(function(n) py_bool(filter(n)), ls(from, all.names = TRUE)), method = "radix")
    values <- mget(chosen, envir = from)
    values <- values[order(vapply(values, function(v) as.double(data_of(v)), double(1)))]
    made <- py_class(name, bases = list(.cls), dict = values)
    assign("module_name", module, envir = unwrap_cls(made))
    if (py_bool(as_global)) {
      make_global(made, FALSE, globals)
    } else {
      members <- .subset2(unwrap_cls(made), "enum_members")
      for (nm in names(members)) assign(nm, members[[nm]], envir = globals)
    }
    assign(name, made, envir = globals)
    made
  }

  text_of <- function(self) {
    label <- cls_field(self$`__class__`, "name")
    if (is.null(raw_name(self))) sprintf("%s(%s)", label, py_repr(raw_value(self)))
    else sprintf("%s.%s", label, raw_name(self))
  }
  repr_of <- function(self) {
    label <- cls_field(self$`__class__`, "name")
    if (!is.null(raw_name(self))) label <- paste0(label, ".", raw_name(self))
    sprintf("<%s: %s>", label, py_repr(raw_value(self)))
  }
  data_text <- function(self) py_str(data_of(self))
  data_format <- function(self, spec = "") py_format(data_of(self), spec)
  same_object <- function(self, ...) self

  meta <- make_builtin_class("EnumType", list(), builtin_base("type"))
  assign("new", .subset2(builtin_base("type"), "new"), envir = meta)

  # Classes of this module match by name, as built-in classes do: a generated
  # package stores its own copy of the ones it uses.
  define <- function(name, bases, dict, kind) {
    env <- py_class(name, bases = bases, dict = dict, kwds = list(metaclass = meta))
    inner <- unwrap_cls(env)
    inner$builtin <- TRUE
    inner$enum_kind <- kind
    set_call(inner, function(...) enum_from_names(inner, ...))
    env
  }

  enum_cls <- define("Enum", list(), list(
    `__reduce_ex__` = function(self, proto) {
      py_tuple(list(py_type(self), py_tuple(list(py_getattr(self, "_value_")))))
    },
    `__str__` = text_of,
    `__repr__` = repr_of,
    `__format__` = function(self, spec = "") py_format(py_str(self), spec),
    `__copy__` = same_object,
    `__deepcopy__` = same_object,
    name = py_property(raw_name),
    value = py_property(raw_value),
    `_generate_next_value_` = py_staticmethod(function(name, start, count, last_values) {
      last <- coerce_items(last_values)
      if (length(last) == 0L) return(start)
      if (!all(vapply(last, is_num_scalar, logical(1)))) {
        py_raise("TypeError", "unable to sort non-numeric values")
      }
      py_add(py_builtin_max(last_values), 1L)
    })
  ), "enum")
  # Added afterwards: `Enum` itself has no members to set up.
  enum_env <- unwrap_cls(enum_cls)
  enum_env$dict[["__init_subclass__"]] <- py_classmethod(init_members)

  # The value that `other` stands for in an operation with the flag `self`.
  operand <- function(self, other) {
    if (inherits(other, "pyrt_instance") && derives_from(class_env(other), class_env(self))) return(raw_value(other))
    if (has_data(self) && is_int_like(data_of(other))) data_of(other)
  }
  flag_op <- function(fn) {
    function(self, other) {
      val <- operand(self, other)
      if (is.null(val)) return(not_implemented)
      member_of(class_env(self), fn(raw_value(self), val))
    }
  }
  flag_members <- function(self) {
    singles <- canonical_members(.subset2(class_env(self), "enum_members"))
    found <- Filter(function(m) py_bool(py_bitand(raw_value(m), raw_value(self))), singles)
    found[order(vapply(found, function(m) as.double(raw_value(m)), double(1)))]
  }
  operations <- list(
    `__or__` = flag_op(py_bitor), `__and__` = flag_op(py_bitand), `__xor__` = flag_op(py_bitxor),
    `__ror__` = flag_op(py_bitor), `__rand__` = flag_op(py_bitand), `__rxor__` = flag_op(py_bitxor),
    `__invert__` = function(self) {
      env <- class_env(self)
      inverted <- py_invert(raw_value(self))
      member_of(env, if (keeps_bits(env)) inverted else py_bitand(.subset2(env, "flag_mask"), inverted))
    }
  )
  flag_cls <- define("Flag", list(enum_cls), c(operations, list(
    `__contains__` = function(self, other) {
      val <- operand(self, other)
      if (is.null(val)) {
        py_raise("TypeError", sprintf(
          "unsupported operand type(s) for 'in': '%s' and '%s'", type_label(other), type_label(self)
        ))
      }
      py_eq(py_bitand(val, raw_value(self)), val)
    },
    `__iter__` = function(self) py_iter(py_list(unname(flag_members(self)))),
    `__len__` = function(self) length(flag_bits(raw_value(self))),
    `__bool__` = function(self) py_bool(raw_value(self)),
    `__hash__` = function(self) raw_value(self),
    `_generate_next_value_` = py_staticmethod(function(name, start, count, last_values) {
      if (py_len(last_values) == 0L) return(if (is.null(start)) 1L else start)
      py_pow(2L, bit_length(py_builtin_max(last_values)))
    })
  )), "flag")

  # `global_enum()`: members are also globals of their module, and print so.
  global_repr <- function(self) {
    cls <- self$`__class__`
    module <- sub("^.*[.]", "", py_getattr(cls, "__module__"))
    if (is.null(raw_name(self))) return(sprintf("%s.%s(%s)", module, cls_field(cls, "name"), py_repr(raw_value(self))))
    parts <- strsplit(raw_name(self), "|", fixed = TRUE)[[1L]]
    is_number <- grepl("^[0-9]", parts)
    paste0(ifelse(is_number, "", paste0(module, ".")), parts, collapse = "|")
  }
  global_str <- function(self) {
    if (is.null(raw_name(self))) sprintf("%s(%s)", cls_field(self$`__class__`, "name"), py_repr(raw_value(self)))
    else raw_name(self)
  }
  make_global <- function(cls, update_str, globals) {
    env <- unwrap_cls(cls)
    env$dict[["__repr__"]] <- global_repr
    prints_value <- any(c("IntEnum", "StrEnum", "IntFlag") %in% .subset2(env, "mro_names"))
    if (!prints_value || update_str) env$dict[["__str__"]] <- global_str
    members <- .subset2(env, "enum_members")
    for (nm in names(members)) assign(nm, members[[nm]], envir = globals)
    cls
  }
  global_enum <- function(cls, update_str = FALSE) {
    globals <- get0(".py_mod_env", envir = parent.frame())
    if (is.null(globals)) refuse_unsupported("enum.global_enum() outside a converted module")
    make_global(cls, update_str, globals)
  }

  # Members of these classes print and format as their value.
  as_value <- list(`_convert_` = py_classmethod(convert_constants), `__str__` = data_text, `__format__` = data_format, `__repr__` = repr_of)
  int_type <- py_builtin("int")
  make_mod_env(
    Enum = enum_cls,
    IntEnum = define("IntEnum", list(int_type, enum_cls), as_value, "enum"),
    StrEnum = define("StrEnum", list(py_builtin("str"), enum_cls), c(as_value, list(
      `__new__` = py_staticmethod(function(.cls, ...) {
        value <- list(...)[[1L]]
        if (!is.character(data_of(value))) py_raise("TypeError", sprintf("%s is not a string", py_repr(value)))
        wrap_data(.cls, data_of(value))
      }),
      `_generate_next_value_` = py_staticmethod(function(name, start, count, last_values) {
        py_str_method(name, "lower")()
      })
    )), "enum"),
    Flag = flag_cls,
    IntFlag = define("IntFlag", list(int_type, flag_cls), c(as_value, operations), "flag"),
    EnumType = wrap_callable_class(meta),
    EnumMeta = wrap_callable_class(meta),
    auto = function() enum_expression(NULL),
    `_simple_enum` = function(etype, boundary = NULL, use_args = NULL) {
      function(cls) {
        env <- unwrap_cls(cls)
        made <- py_class(.subset2(env, "name"), bases = list(etype), dict = .subset2(env, "dict"))
        assign("module_name", get0("module_name", envir = env, inherits = FALSE), envir = unwrap_cls(made))
        made
      }
    },
    global_enum = global_enum,
    global_enum_repr = global_repr,
    global_flag_repr = global_repr,
    global_str = global_str,
    unique = function(cls) {
      members <- enum_members(cls)
      is_alias <- vapply(names(members), function(nm) !identical(raw_name(members[[nm]]), nm), logical(1))
      if (any(is_alias)) {
        shown <- vapply(names(members)[is_alias], function(nm) paste(nm, "->", raw_name(members[[nm]])), character(1))
        py_raise("ValueError", sprintf("duplicate values found in %s: %s", format(cls), paste(shown, collapse = ", ")))
      }
      cls
    }
  )
}

# ---- Abstract base classes and type hints ------------------------------------

# Class that `isinstance()` answers for with `check` instead of by inheritance.
abstract_type <- function(name, builtins = character(), methods = character(), also = function(obj) FALSE,
                          bases = list(), dict = list()) {
  cls <- py_class(name, bases, dict)
  env <- unwrap_cls(cls)
  env$generic <- TRUE
  env$checks_abstract <- TRUE
  env$builtin_subtypes <- builtins
  env$instance_check <- function(obj) {
    if (has_data(obj) && any(builtins %in% builtin_ancestors(unwrap_cls(obj$`__class__`)))) return(TRUE)
    if (inherits(obj, "pyrt_instance")) {
      has <- function(nm) !is.null(py_getattr_default(obj, nm, NULL))
      return(length(methods) > 0L && all(vapply(methods, has, logical(1))))
    }
    any(vapply(builtins, function(type) py_isinstance(obj, type), logical(1))) || also(obj)
  }
  cls
}

abc_types <- function() {
  sequences <- c("str", "bytes", "bytearray", "memoryview", "list", "tuple", "range")
  sets <- c("set", "frozenset")
  collections <- c(sequences, sets, "dict")
  is_iterator <- function(obj) inherits(obj, c("pyrt_iterator", "pyrt_generator"))
  is_iterable <- function(obj) is_iterator(obj) || is_dict_view(obj)
  hashable <- abstract_type(
    "Hashable", c("str", "bytes", "int", "float", "complex", "bool", "tuple", "frozenset", "range", "type", "memoryview"),
    dict = required_methods("__hash__")
  )
  is_builtin_hashable <- .subset2(unwrap_cls(hashable), "instance_check")
  assign("instance_check", function(obj) {
    if (!inherits(obj, "pyrt_instance")) return(is_builtin_hashable(obj) || is.null(obj) || is.function(obj))
    # A class that defines `__eq__` without `__hash__` is not hashable.
    mro <- cls_field(obj$`__class__`, "mro")
    hash_hit <- find_in_mro(mro, "__hash__")
    if (hash_hit$found) !is.null(hash_hit$attr) else !find_in_mro(mro, "__eq__")$found
  }, envir = unwrap_cls(hashable))
  iterable <- abstract_type("Iterable", collections, "__iter__", is_iterable, dict = required_methods("__iter__"))
  iterator <- abstract_type(
    "Iterator", character(), c("__iter__", "__next__"), is_iterator, list(iterable),
    c(required_methods("__next__"), list(`__iter__` = function(self) self))
  )
  container <- abstract_type("Container", collections, "__contains__", is_dict_view, dict = required_methods("__contains__"))
  sized <- abstract_type("Sized", collections, "__len__", is_dict_view, dict = required_methods("__len__"))
  collection <- abstract_type(
    "Collection", collections, c("__len__", "__iter__", "__contains__"), is_dict_view, bases = list(sized, iterable, container)
  )
  reversible <- abstract_type(
    "Reversible", c(sequences, "dict"), c("__reversed__", "__iter__"), is_dict_view, bases = list(iterable),
    dict = required_methods("__reversed__")
  )
  sequence <- abstract_type("Sequence", sequences, bases = list(reversible, collection), dict = sequence_mixin())
  mapping <- abstract_type("Mapping", "dict", bases = list(collection), dict = mapping_mixin())
  set <- abstract_type("Set", sets, also = is_set_view, bases = list(collection), dict = set_mixin())
  is_coroutine <- function(obj) inherits(obj, "pyrt_coroutine")
  is_async_generator <- function(obj) inherits(obj, "pyrt_async_generator")
  awaitable <- abstract_type(
    "Awaitable", character(), "__await__", is_coroutine, dict = required_methods("__await__")
  )
  async_iterable <- abstract_type(
    "AsyncIterable", character(), "__aiter__", is_async_generator, dict = required_methods("__aiter__")
  )
  async_iterator <- abstract_type(
    "AsyncIterator", character(), c("__aiter__", "__anext__"), is_async_generator, list(async_iterable),
    c(required_methods("__anext__"), list(`__aiter__` = function(self) self))
  )
  view_kinds <- function(kind) paste0(c("dict_", "odict_"), kind)
  mapping_view_type <- abstract_type(
    "MappingView", also = is_dict_view, bases = list(sized), dict = required_methods("__len__")
  )
  list(
    MappingView = mapping_view_type,
    KeysView = view_abc("KeysView", view_kinds("keys"), list(mapping_view_type, set)),
    ItemsView = view_abc("ItemsView", view_kinds("items"), list(mapping_view_type, set)),
    ValuesView = view_abc("ValuesView", view_kinds("values"), list(mapping_view_type, collection)),
    Iterable = iterable,
    Iterator = iterator,
    Awaitable = awaitable,
    Coroutine = abstract_type(
      "Coroutine", character(), c("__await__", "send", "throw", "close"), is_coroutine, list(awaitable),
      required_methods("send", "throw")
    ),
    AsyncIterable = async_iterable,
    AsyncIterator = async_iterator,
    AsyncGenerator = abstract_type(
      "AsyncGenerator", character(), c("__aiter__", "__anext__", "asend", "athrow", "aclose"), is_async_generator,
      list(async_iterator), required_methods("asend", "athrow")
    ),
    Generator = abstract_type(
      "Generator", also = function(obj) inherits(obj, "pyrt_generator"), bases = list(iterator)
    ),
    Container = container,
    Collection = collection,
    Reversible = reversible,
    Sized = sized,
    Sequence = sequence,
    MutableSequence = abstract_type(
      "MutableSequence", c("list", "bytearray"), bases = list(sequence), dict = mutable_sequence_mixin()
    ),
    Mapping = mapping,
    MutableMapping = abstract_type("MutableMapping", "dict", bases = list(mapping), dict = mutable_mapping_mixin()),
    Set = set,
    MutableSet = abstract_type("MutableSet", "set", bases = list(set), dict = mutable_set_mixin()),
    Callable = abstract_type(
      "Callable", "type", "__call__", function(obj) is.function(obj), dict = required_methods("__call__")
    ),
    Hashable = hashable
  )
}

# `typing` and `collections.abc` offer the same classes.
shared_abc_types <- function() {
  if (is.null(stdlib_cache$.abc_types)) {
    types <- abc_types()
    for (type in types) assign("module_name", "collections.abc", envir = unwrap_cls(type))
    stdlib_cache$.abc_types <- types
  }
  stdlib_cache$.abc_types
}

re_flag_names <- c(
  IGNORECASE = 2L, LOCALE = 4L, MULTILINE = 8L, DOTALL = 16L, VERBOSE = 64L, DEBUG = 128L, ASCII = 256L
)

#' @export
format.pyrt_re_Pattern <- function(x, ...) {
  flags <- names(re_flag_names)[bitwAnd(x$flags, re_flag_names) != 0L]
  sprintf(
    "re.compile(%s%s)", substr(py_repr(x$pattern), 1L, 200L),
    if (length(flags) > 0L) paste0(", ", paste0("re.", flags, collapse = "|")) else ""
  )
}

#' @export
format.pyrt_re_Match <- function(x, ...) {
  sprintf("<re.Match object; span=%s, match=%s>", py_repr(x$span()), substr(py_repr(x$group()), 1L, 50L))
}

#' @export
print.pyrt_re_Pattern <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @export
print.pyrt_re_Match <- print.pyrt_re_Pattern

module_from_list <- function(members) do.call(make_mod_env, members, quote = TRUE)

build_typing_module <- function() {
  form <- typing_form
  variable <- function(kind) {
    force(kind)
    function(name, ..., bound = NULL, covariant = FALSE, contravariant = FALSE, infer_variance = FALSE, default = NULL) {
      force(bound)
      limits <- list(...)
      if (length(limits) == 1L) py_raise("TypeError", "A single constraint is not allowed")
      sign <- if (py_bool(covariant)) "+" else if (py_bool(contravariant)) "-" else if (py_bool(infer_variance)) "" else "~"
      type_variable(kind, name, paste0(sign, name), function() if (length(limits) > 0L) py_tuple(limits) else bound)
    }
  }
  forms <- c(
    "Any", "Optional", "List", "Dict", "Tuple", "FrozenSet", "Type", "Literal", "ClassVar", "Final",
    "Annotated", "DefaultDict", "OrderedDict", "Counter", "Deque", "NoReturn", "Never", "Self", "TypeAlias",
    "TypeGuard", "Concatenate", "Text", "AnyStr", "IO", "TextIO", "BinaryIO", "Pattern", "Match",
    "SupportsInt", "SupportsFloat", "SupportsIndex", "SupportsAbs", "ContextManager", "Required", "NotRequired",
    "ReadOnly", "LiteralString", "Unpack", "TypeIs", "SupportsBytes", "SupportsComplex", "SupportsRound",
    "AsyncContextManager"
  )
  hints <- stats::setNames(lapply(forms, form), forms)
  abcs <- shared_abc_types()
  names(abcs)[names(abcs) == "Set"] <- "AbstractSet"
  for (name in names(abcs)) attr(abcs[[name]], "typing_name") <- name
  abcs$Set <- form("Set")
  identity <- function(x) x
  named_tuple <- function(typename, fields = list()) {
    make_namedtuple(typename, vapply(py_collect(fields), function(pair) py_collect(pair)[[1L]], character(1)), module = calling_module_name())
  }
  root <- new.env(parent = emptyenv())
  root$is_root <- TRUE
  attr(named_tuple, "nt_type") <- root
  module_from_list(c(hints, abcs, list(
    Generic = generic_type("Generic"),
    Protocol = generic_type("Protocol"),
    NamedTuple = named_tuple,
    TypedDict = structure(function(...) {
      py_raise("NotImplementedError", "pyrt supports TypedDict only as a base class")
    }, class = c("pyrt_typeddict", "function")),
    Union = union_type(),
    TypeVar = variable("TypeVar"),
    ParamSpec = variable("ParamSpec"),
    TypeVarTuple = function(name, ..., default = NULL) type_variable("TypeVarTuple", name, name),
    TypeAliasType = type_alias_class(),
    ForwardRef = forward_ref_class(),
    get_type_hints = get_type_hints,
    get_origin = function(tp) if (inherits(tp, "pyrt_union")) union_type() else if (is_generic_alias(tp)) own_value(tp, "__origin__"),
    get_args = function(tp) {
      if (inherits(tp, "pyrt_union")) return(py_tuple(lapply(unclass(tp), wrap_type)))
      if (is_generic_alias(tp)) own_value(tp, "__args__") else py_tuple(list())
    },
    NewType = function(name, tp) identity,
    TYPE_CHECKING = FALSE,
    cast = function(typ, val) val,
    overload = identity,
    final = identity,
    override = identity,
    assert_never = function(arg) {
      py_raise("AssertionError", sprintf("Expected code to be unreachable, but got: %s", py_repr(arg)))
    },
    no_type_check = identity,
    runtime_checkable = runtime_checkable
  )))
}

#' @export
format.pyrt_typing_form <- function(x, ...) x$text

#' @export
print.pyrt_typing_form <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

build_numbers_module <- function() {
  number <- abstract_type("Number", c("int", "float", "complex"))
  number_env <- unwrap_cls(number)
  is_number <- .subset2(number_env, "instance_check")
  # `Decimal` is a number, but not a `Real` one.
  number_env$instance_check <- function(obj) !is.null(dec_of(obj)) || is_number(obj)
  complex <- abstract_type("Complex", c("int", "float", "complex"), bases = list(number))
  real <- abstract_type("Real", c("int", "float"), bases = list(complex))
  rational <- abstract_type("Rational", "int", bases = list(real))
  integral <- abstract_type("Integral", "int", bases = list(rational))
  make_mod_env(Number = number, Complex = complex, Real = real, Rational = rational, Integral = integral)
}

# `warnings.warn()` signals an R warning that carries the Python category.

# ---- 9. `contextlib`, `io`, `os`, `sys` -------------------------------------

# What functions with `@contextmanager` give. `start()` makes the generator.
generator_manager_class <- function() {
  py_class("_GeneratorContextManager", dict = list(
    `__init__` = function(self, start) {
      py_setattr(self, "gen", start())
      py_setattr(self, "_start", start)
    },
    # As a decorator, it runs the generator anew for each call.
    `__call__` = function(self, func) {
      force(func)
      start <- py_getattr(self, "_start")
      manager <- py_type(self)
      update_wrapper(function(...) {
        value <- NULL
        context <- manager(start)
        py_getattr(context, "__enter__")()
        py_with_block(context, value <- func(...))
        value
      }, func)
    },
    `__enter__` = function(self) {
      cell <- py_next_cell(py_getattr(self, "gen"))
      if (cell$stopped) py_raise("RuntimeError", "generator didn't yield")
      cell$value
    },
    `__exit__` = function(self, exc_type, exc, tb) {
      gen <- py_getattr(self, "gen")
      if (is.null(exc)) {
        if (!py_next_cell(gen)$stopped) py_raise("RuntimeError", "generator didn't stop")
        return(FALSE)
      }
      raised <- py_catch({
        gen$throw(exc)
        py_raise("RuntimeError", "generator didn't stop after throw()")
      })
      if (py_exc_matches(raised, py_builtin("StopIteration"))) return(TRUE)
      if (identical(py_exc_value(raised), exc) || identical(conditionMessage(raised), py_str(exc)) &&
            py_eq(py_type(py_exc_value(raised)), py_type(exc))) {
        return(FALSE)
      }
      py_reraise(raised)
    }
  ))
}

build_contextlib_module <- function() {
  no_exit <- function(self, exc_type, exc, tb) FALSE
  add_converted_part(make_mod_env(
    suppress = py_class("suppress", dict = list(
      `__init__` = function(self, ...) py_setattr(self, "_exceptions", py_tuple(list(...))),
      `__enter__` = function(self) py_none(),
      `__exit__` = function(self, exc_type, exc, tb) {
        !is.null(exc) && py_isinstance(exc, py_getattr(self, "_exceptions"))
      }
    )),
    nullcontext = py_class("nullcontext", dict = list(
      `__init__` = function(self, enter_result = NULL) py_setattr(self, "enter_result", enter_result),
      `__enter__` = function(self) py_getattr(self, "enter_result"),
      `__exit__` = no_exit,
      `__aenter__` = function(self) finished_coroutine(py_getattr(self, "enter_result"), "nullcontext.__aenter__"),
      `__aexit__` = function(self, exc_type, exc, tb) finished_coroutine(NULL, "nullcontext.__aexit__")
    )),
    closing = py_class("closing", dict = list(
      `__init__` = function(self, thing) py_setattr(self, "thing", thing),
      `__enter__` = function(self) py_getattr(self, "thing"),
      `__exit__` = function(self, exc_type, exc, tb) {
        py_getattr(py_getattr(self, "thing"), "close")()
        FALSE
      }
    )),
    contextmanager = local({
      manager <- generator_manager_class()
      function(func) {
        force(func)
        update_wrapper(function(...) manager(function() func(...)), func)
      }
    })
  ), "_pyrt_exit_stack", c(
    "ExitStack", "AbstractContextManager", "ContextDecorator", "redirect_stdout", "redirect_stderr", "chdir",
    "AsyncExitStack", "AbstractAsyncContextManager", "AsyncContextDecorator", "asynccontextmanager", "aclosing"
  ))
}

# Paths use "/" on every platform, as R does.
build_os_module <- function() {
  path <- py_stdlib(if (on_windows()) "ntpath" else "posixpath")
  module_from_list(c(os_file_functions(), list(
    path = path,
    sep = path$sep,
    altsep = path$altsep,
    linesep = if (.Platform$OS.type == "windows") "\r\n" else "\n",
    name = if (.Platform$OS.type == "windows") "nt" else "posix",
    getcwd = function() native_path(getwd()),
    getenv = function(key, default = NULL) {
      val <- Sys.getenv(key, unset = NA_character_)
      if (is.na(val)) default else val
    },
    # Where `tempfile` puts its files.
    `_get_exports_list` = function(module) {
      public <- py_getattr(module, "__all__", missing_sentinel_import)
      if (!identical(public, missing_sentinel_import)) return(py_list(py_collect(public)))
      py_list(as.list(sort(grep("^[^_.]", ls(module), value = TRUE), method = "radix")))
    },
    `_session_tempdir` = function() native_path(tempdir())
  ), descriptor_functions(), file_system_functions()))
}

build_sys_module <- function() {
  tracking_depth <- 0L
  stream <- function(emit, descriptor) {
    self <- new.env(parent = emptyenv())
    self$write <- function(s) {
      emit(s)
      nchar(s)
    }
    self$flush <- function() py_none()
    self$isatty <- function() FALSE
    self$fileno <- function() descriptor
    self$writable <- function() TRUE
    self$encoding <- "utf-8"
    self$errors <- "strict"
    self$closed <- FALSE
    self$buffer <- new.env(parent = emptyenv())
    self$buffer$write <- function(data) {
      data <- need_bytes_like(data)
      emit(bytes_decode(data, "utf-8", "strict"))
      length(data)
    }
    self$buffer$flush <- self$flush
    self
  }
  module <- module_from_list(c(sys_constants(), list(
    maxsize = gmp::as.bigz("9223372036854775807"),
    warnoptions = py_list(),
    byteorder = .Platform$endian,
    platform = if (.Platform$OS.type == "windows") {
      "win32"
    } else if (Sys.info()[["sysname"]] == "Darwin") {
      "darwin"
    } else {
      "linux"
    },
    argv = py_list(list("")),
    stdin = stdin_stream(),
    stdout = stream(function(s) cat(console_text(s)), 1L),
    stderr = stream(function(s) message(console_text(s), appendLF = FALSE), 2L),
    set_asyncgen_hooks = set_asyncgen_hooks,
    # R does not record where a coroutine was made, so the depth has no effect.
    get_coroutine_origin_tracking_depth = function() tracking_depth,
    set_coroutine_origin_tracking_depth = function(depth) {
      depth <- index_value(depth)
      if (depth < 0L) py_raise("ValueError", "depth must be >= 0")
      tracking_depth <<- depth
      py_none()
    },
    get_asyncgen_hooks = get_asyncgen_hooks,
    exit = function(status = NULL) py_raise("SystemExit", if (is.null(status)) "" else status)
  )))
  for (name in c("stdin", "stdout", "stderr")) assign(paste0("__", name, "__"), get(name, envir = module), envir = module)
  module
}

# Modules that code imports and mostly does not use: importing modules from zip
# files, and running other programs.
build_zipimport_module <- function() {
  make_mod_env(
    zipimporter = unsupported_type("zipimport.zipimporter"),
    ZipImportError = py_class("ZipImportError", list(py_builtin("ImportError"))),
    `_zip_directory_cache` = py_dict()
  )
}

# Code can declare the functions of a system library, but calling them is refused.
# The module counts as unsupported, so that a guarded import takes the fallback.
pdb_names <- c("Pdb", "pm", "post_mortem", "run", "runcall", "set_trace")

ctypes_names <- c(
  "CDLL", "cdll", "pythonapi", "POINTER", "Structure", "Union", "Array", "CFUNCTYPE", "PYFUNCTYPE", "LibraryLoader",
  "byref", "py_object",
  if (.Platform$OS.type == "windows") c("WinDLL", "OleDLL", "windll", "oledll", "WINFUNCTYPE"),
  paste0("c_", c(
    "bool", "char", "wchar", "byte", "ubyte", "short", "ushort", "int", "uint", "long", "ulong", "longlong",
    "ulonglong", "float", "double", "char_p", "wchar_p", "void_p", "int8", "uint8", "int16", "uint16", "int32",
    "uint32", "int64", "uint64", "size_t", "ssize_t"
  )),
  "BYTE", "WORD", "DWORD", "ULONG", "BOOL", "LONG", "INT", "UINT", "HANDLE", "HWND", "HMODULE", "HINSTANCE", "HKEY",
  "LPVOID", "LPCVOID", "LPSTR", "LPCSTR", "LPWSTR", "LPCWSTR", "FILETIME", "LPFILETIME", "PFILETIME", "LPDWORD", "PDWORD"
)

unsupported_module <- function() {
  structure(make_mod_env(), unsupported = TRUE)
}

stdlib_cache <- new.env(hash = TRUE, parent = emptyenv())

#' Retrieve a Python standard-library module implemented in `pyrt`
#'
#' Returns an environment implementing the requested Python standard-library
#' module, such as `math`, `collections`, `re`, `json`, `datetime`, `io`, `os`,
#' `csv`, `zipfile`, `argparse`, `socket` or `urllib`. `py_stdlib_names()` lists
#' all of them. `os.path` follows the platform: paths use `\\` on Windows and
#' `/` elsewhere.
#'
#' Each module implements the commonly used part of its Python original. A module
#' that `pyrt` does not support is returned empty, so that code which never uses
#' it still runs; using one of its attributes raises an error that says so.
#'
#' Limits that come from R or from the way `pyrt` is built:
#'
#' * `ssl` needs OpenSSL 1.1.1 or later when `pyrt` is built. Without it,
#'   importing `ssl` raises `ModuleNotFoundError`. TLS features that `pyrt` lacks,
#'   such as session reuse and pre-shared keys, raise an error.
#' * `SSLContext.wrap_bio()` without `server_hostname` raises `ValueError` at the
#'   handshake instead of at once if the context checks host names.
#' * `socket` has TCP over IPv4 and IPv6 only.
#' * Threads of `threading` do not run at the same time. A thread runs when
#'   another one waits, and up to the point where it waits itself or ends.
#' * `subprocess` has no `preexec_fn`, `pass_fds`, `user` and `group`, and
#'   `asyncio` cannot run programs.
#' * `ctypes` cannot call system libraries, and `pdb` cannot debug.
#' * Callbacks of `weakref` run when R collects garbage, not at the last use.
#' * The `idna` text encoding accepts ASCII names only.
#'
#' `py_import_from()` implements `from module import attr`. With `lazy = TRUE`, a
#' name that `pyrt` does not support is imported as a placeholder. Calling the
#' placeholder, or using it in most other ways, raises an error that names it.
#'
#' @param name Module name string (e.g. `"math"`, `"itertools"`, `"collections"`).
#' @param strict If `TRUE`, raise `ModuleNotFoundError` for an unsupported module.
#' @param module A module.
#' @param attr Name of the attribute to import from `module`.
#' @param lazy If `TRUE`, return a placeholder instead of raising `ImportError`
#'   when a standard-library or unsupported module does not have `attr`.
#' @returns `py_stdlib()` returns a `pyrt_module` environment and
#'   `py_import_from()` the attribute, or raises `ImportError` if there is none.
#'   `py_stdlib_names()` returns the names of the supported modules.
#' @export
#' @examples
#' m <- py_stdlib("math")
#' m$gcd(48L, 18L)
#' it <- py_stdlib("itertools")
#' py_collect(it$islice(it$count(10L, 2L), 4L))
py_stdlib <- function(name, strict = FALSE) {
  parts <- strsplit(name, ".", fixed = TRUE)[[1L]]
  top <- parts[[1L]]
  if (identical(top, "random")) return(py_random)
  if (is_converted_stdlib(name)) return(load_module(converted_stdlib, name)$module)
  if (!exists(top, envir = stdlib_cache, inherits = FALSE)) {
    mod <- switch(top,
      math = build_math_module(),
      cmath = build_cmath_module(),
      itertools = build_itertools_module(),
      functools = build_functools_module(),
      operator = ,
      `_operator` = build_operator_module(),
      collections = build_collections_module(),
      re = build_re_module(),
      json = build_json_module(),
      copy = build_copy_module(),
      gettext = build_gettext_module(),
      builtins = build_builtins_module(),
      struct = build_struct_module(),
      ntpath = build_path_module(windows = TRUE),
      posixpath = build_path_module(windows = FALSE),
      bisect = build_bisect_module(),
      heapq = build_heapq_module(),
      string = build_string_module(),
      datetime = build_datetime_module(),
      dataclasses = build_dataclasses_module(),
      enum = build_enum_module(),
      numpy = build_numpy_module(),
      scipy = build_scipy_module(),
      pandas = build_pandas_module(),
      sys = build_sys_module(),
      contextlib = build_contextlib_module(),
      io = build_io_module(),
      shlex = build_shlex_module(),
      os = build_os_module(),
      typing = ,
      typing_extensions = build_typing_module(),
      abc = build_abc_module(),
      numbers = build_numbers_module(),
      fractions = build_fractions_module(),
      types = build_types_module(),
      `_types` = build_internal_types_module(),
      `_csv` = build_internal_csv_module(),
      `_abc` = build_internal_abc_module(),
      warnings = build_warnings_module(),
      logging = build_logging_module(),
      `_thread` = build_thread_module(),
      time = build_time_module(),
      locale = build_locale_module(),
      errno = build_errno_module(),
      binascii = build_binascii_module(),
      textwrap = build_textwrap_module(),
      `_colorize` = build_colorize_module(),
      unicodedata = build_unicodedata_module(),
      codecs = build_codecs_module(),
      `_codecs` = py_stdlib("codecs"),
      array = build_array_module(),
      keyword = build_keyword_module(),
      ast = build_ast_module(),
      `_sre` = make_mod_env(MAGIC = 20230612L, MAXREPEAT = as_bigz_exact(4294967295), MAXGROUPS = 1073741823L),
      urllib = build_urllib_module(),
      pathlib = build_pathlib_module(),
      platform = build_platform_module(),
      sysconfig = build_sysconfig_module(),
      importlib = build_importlib_module(),
      decimal = build_decimal_module(),
      `_weakref` = build_internal_weakref_module(),
      `_collections_abc` = build_collections_abc_module(),
      atexit = build_atexit_module(),
      gc = build_gc_module(),
      hashlib = build_hashlib_module(),
      zlib = build_zlib_module(),
      traceback = build_traceback_module(),
      `_socket` = build_internal_socket_module(),
      select = build_select_module(),
      pyexpat = build_pyexpat_module(),
      `_ssl` = build_internal_ssl_module(),
      zipimport = build_zipimport_module(),
      `_pyrt_process` = build_process_module(),
      `_bisect` = c_functions_module("bisect"),
      `_heapq` = c_functions_module("heapq"),
      `_struct` = c_functions_module("struct"),
      nt = if (.Platform$OS.type == "windows") c_functions_module("os") else unsupported_module(),
      posix = if (.Platform$OS.type == "windows") unsupported_module() else c_functions_module("os"),
      ctypes = add_converted_part(unsupported_module(), "_pyrt_ctypes", ctypes_names),
      pdb = add_converted_part(unsupported_module(), "_pyrt_pdb", pdb_names),
      unsupported_module()
    )
    assign("__name__", top, envir = mod)
    mark_c_functions(mod, top)
    if (!isTRUE(attr(mod, "unsupported", exact = TRUE))) name_class_modules(mod, top)
    assign(top, mod, envir = stdlib_cache)
    if (!isTRUE(attr(mod, "unsupported", exact = TRUE))) sys_modules()$set(top, mod)
    if (top == "os") sys_modules()$set("os.path", get("path", envir = mod))
  }
  cur <- get(top, envir = stdlib_cache, inherits = FALSE)
  if (isTRUE(attr(cur, "unsupported", exact = TRUE)) && !is.null(found <- find_imported(name))) return(found)
  if (strict && isTRUE(attr(cur, "unsupported", exact = TRUE))) {
    py_raise("ModuleNotFoundError", sprintf("No module named '%s' (pyrt does not support it)", name))
  }
  if (length(parts) > 1L) {
    for (p in parts[-1L]) {
      sub <- get0(p, envir = cur, inherits = FALSE)
      if (!is.null(sub)) cur <- sub
    }
  }
  cur
}

# The module that has the C functions of a public module in CPython, such as
# `_heapq` for `heapq`.
c_functions_module <- function(name) {
  source <- py_stdlib(name)
  module <- make_mod_env()
  for (item in ls(source, all.names = TRUE)) {
    fn <- get(item, envir = source)
    if (is.function(fn) && is.character(attr(fn, "py_c_function", exact = TRUE))) assign(item, fn, envir = module)
  }
  module
}

# Modules of CPython that differ from the module that exports the class.
class_homes <- c(
  StringIO = "_io", BytesIO = "_io", TextIOWrapper = "_io", BufferedReader = "_io", BufferedWriter = "_io",
  FileIO = "_io", JSONDecodeError = "json.decoder", JSONDecoder = "json.decoder", JSONEncoder = "json.encoder"
)

# Modules that a converted part belongs to.
part_homes <- c(
  `_ast` = "ast", `_pyrt_ctypes` = "ctypes", `_pyrt_pdb` = "pdb", `_pyrt_dispatch` = "functools", `_pyrt_exit_stack` = "contextlib", `_pyrt_heapq` = "heapq",
  `_pyrt_pathlib` = "pathlib", `_pyrt_random` = "random", `_pyrt_resources` = "importlib.resources",
  `_pyrt_string` = "string", `_pyrt_urlsplit` = "urllib.parse"
)

class_home <- function(name, module) {
  if (startsWith(module, "_pyrt_") || module == "_ast") {
    home <- if (name %in% names(class_homes)) class_homes[[name]] else unname(part_homes[module])
    if (!is.na(home)) return(home)
  }
  module
}

# The classes that pyrt defines belong to the module that is built first.
name_class_modules <- function(mod, module) {
  # Reading a name from a converted part would load that part, which may need `mod`.
  for (name in setdiff(ls(mod, all.names = TRUE), attr(mod, "converted_names", exact = TRUE))) {
    value <- get(name, envir = mod)
    if (!inherits(value, "pyrt_class")) next
    env <- unwrap_cls(value)
    known <- get0("module_name", envir = env, inherits = FALSE)
    if (isTRUE(get0("builtin", envir = env, inherits = FALSE)) || !is.null(known)) next
    assign("module_name", if (name %in% names(class_homes)) class_homes[[name]] else module, envir = env)
  }
}

#' @rdname py_stdlib
#' @export
py_import_from <- function(module, attr, lazy = FALSE) {
  val <- py_getattr(module, attr, missing_sentinel_import)
  if (!identical(val, missing_sentinel_import)) return(val)
  if (inherits(module, "pyrt_package_module")) {
    submodule <- import_submodule(module, attr)
    if (!is.null(submodule)) return(submodule)
  }
  unsupported <- isTRUE(base::attr(module, "unsupported", exact = TRUE))
  mod_name <- if (is.environment(module)) get0("__name__", envir = module, inherits = FALSE)
  if (lazy && inherits(module, "pyrt_module")) return(unsupported_name(sprintf("'%s.%s'", mod_name, attr)))
  py_raise("ImportError", sprintf(
    "cannot import name '%s' from '%s'%s", attr, if (is.character(mod_name)) mod_name else "?",
    if (unsupported) " (pyrt does not support this module)" else ""
  ))
}

missing_sentinel_import <- structure(list(), class = "pyrt_no_import")

top_level <- function(names) unique(sub("[.].*$", "", names))

#' @rdname py_stdlib
#' @export
py_stdlib_names <- function() {
  c(
    "math", "cmath", "itertools", "functools", "operator", "collections", "re", "json", "copy", "bisect", "heapq",
    "string", "datetime", "dataclasses", "enum", "random", "sys", "numpy", "scipy", "pandas", "typing",
    "typing_extensions", "types", "abc", "warnings", "numbers", "fractions", "contextlib", "io", "os",
    "gettext", "builtins", "errno", "locale", "_operator", "shlex", "struct", "ntpath", "posixpath", "logging",
    "_thread", "time", "binascii", "textwrap", "_colorize", "unicodedata", "codecs", "_codecs", "array",
    "keyword", "ast", "urllib", "pathlib", "email", "platform", "sysconfig", "importlib", "decimal",
    "_types", "_abc", "_csv", "_weakref", "_collections_abc", "atexit", "gc", "hashlib", "zlib",
    "traceback", "_socket", "_ssl", "select", "zipimport", "pyexpat", "_bisect", "_heapq", "_struct", "_sre", "nt", "posix",
    grep("^_pyrt_", top_level(ls(converted_stdlib$registered, all.names = TRUE)), value = TRUE, invert = TRUE)
  )
}

