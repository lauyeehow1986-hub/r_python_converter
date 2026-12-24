# Python standard-library module implementations exposed via `py_stdlib(name)`:
# `math`, `itertools`, `functools`, `operator`, `collections`, `re`, `json`,
# `datetime`, `copy`, `heapq`, `bisect`, `string`, `sys`, `os`, `pathlib`,
# `io`, `warnings`, `typing`, `types`, `abc`, `dataclasses`, `enum`, `numbers`,
# and `random`.

names2 <- function(x) if (is.null(names(x))) rep("", length(x)) else names(x)

make_mod_env <- function(...) {
  items <- list(...)
  env <- list2env(items, parent = emptyenv())
  class(env) <- "pyrt_module"
  env
}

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
  py_raise("AttributeError", sprintf("module has no attribute '%s'", name))
}

# ---- 1. `math` --------------------------------------------------------------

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

  make_mod_env(
    pi = base::pi,
    e = base::exp(1),
    tau = 2 * base::pi,
    inf = Inf,
    nan = NaN,
    sqrt = function(x) {
      d <- as.double(x)
      if (d < 0) py_raise("ValueError", "math domain error")
      base::sqrt(d)
    },
    exp = function(x) base::exp(as.double(x)),
    expm1 = function(x) base::expm1(as.double(x)),
    log = function(x, base = NULL) {
      d <- as.double(x)
      if (d <= 0) py_raise("ValueError", "math domain error")
      if (is.null(base)) base::log(d) else base::log(d, base = as.double(base))
    },
    log2 = function(x) {
      d <- as.double(x)
      if (d <= 0) py_raise("ValueError", "math domain error")
      base::log2(d)
    },
    log10 = function(x) {
      d <- as.double(x)
      if (d <= 0) py_raise("ValueError", "math domain error")
      base::log10(d)
    },
    log1p = function(x) {
      d <- as.double(x)
      if (d <= -1) py_raise("ValueError", "math domain error")
      base::log1p(d)
    },
    sin = function(x) base::sin(as.double(x)),
    cos = function(x) base::cos(as.double(x)),
    tan = function(x) base::tan(as.double(x)),
    asin = function(x) base::asin(as.double(x)),
    acos = function(x) base::acos(as.double(x)),
    atan = function(x) base::atan(as.double(x)),
    atan2 = function(y, x) base::atan2(as.double(y), as.double(x)),
    sinh = function(x) base::sinh(as.double(x)),
    cosh = function(x) base::cosh(as.double(x)),
    tanh = function(x) base::tanh(as.double(x)),
    asinh = function(x) base::asinh(as.double(x)),
    acosh = function(x) base::acosh(as.double(x)),
    atanh = function(x) base::atanh(as.double(x)),
    ceil = function(x) {
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      normalize_py_int(gmp::as.bigz(sprintf("%.0f", base::ceiling(as.double(x)))))
    },
    floor = function(x) {
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      normalize_py_int(gmp::as.bigz(sprintf("%.0f", base::floor(as.double(x)))))
    },
    trunc = function(x) {
      if (is_int_like(x)) return(normalize_py_int(as_bigz_exact(x)))
      normalize_py_int(gmp::as.bigz(sprintf("%.0f", base::trunc(as.double(x)))))
    },
    fabs = function(x) base::abs(as.double(x)),
    factorial = function(n) {
      zn <- as_bigz_exact(n)
      if (zn < 0L) py_raise("ValueError", "factorial() not defined for negative values")
      normalize_py_int(gmp::factorialZ(as.integer(zn)))
    },
    gcd = function(...) {
      args <- list(...)
      if (length(args) == 0L) return(0L)
      acc <- abs(as_bigz_exact(args[[1L]]))
      if (length(args) > 1L) {
        for (i in 2:length(args)) acc <- gcd2(acc, args[[i]])
      }
      normalize_py_int(acc)
    },
    lcm = function(...) {
      args <- list(...)
      if (length(args) == 0L) return(1L)
      acc <- abs(as_bigz_exact(args[[1L]]))
      if (length(args) > 1L) {
        for (i in 2:length(args)) {
          b <- abs(as_bigz_exact(args[[i]]))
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
      da <- as.double(a)
      db <- as.double(b)
      if (da == db) return(TRUE)
      if (is.infinite(da) || is.infinite(db) || is.nan(da) || is.nan(db)) return(FALSE)
      abs(da - db) <= max(rel_tol * max(abs(da), abs(db)), abs_tol)
    },
    isfinite = function(x) is.finite(as.double(x)),
    isinf = function(x) is.infinite(as.double(x)),
    isnan = function(x) is.nan(as.double(x)),
    degrees = function(x) as.double(x) * 180.0 / base::pi,
    radians = function(x) as.double(x) * base::pi / 180.0,
    hypot = function(...) base::sqrt(base::sum(as.numeric(list(...)) ^ 2)),
    copysign = function(x, y) {
      ax <- abs(as.double(x))
      dy <- as.double(y)
      if (dy < 0 || (dy == 0 && (1 / dy < 0))) -ax else ax
    },
    fmod = function(x, y) {
      dx <- as.double(x)
      dy <- as.double(y)
      if (dy == 0) py_raise("ValueError", "math domain error")
      dx - base::trunc(dx / dy) * dy
    },
    comb = function(n, k) {
      zn <- as_bigz_exact(n)
      zk <- as_bigz_exact(k)
      if (zn < 0L || zk < 0L) py_raise("ValueError", "n and k must be non-negative")
      if (zk > zn) return(0L)
      normalize_py_int(gmp::chooseZ(zn, as.integer(zk)))
    },
    perm = function(n, k = NULL) {
      zn <- as_bigz_exact(n)
      zk <- if (is.null(k)) zn else as_bigz_exact(k)
      if (zn < 0L || zk < 0L) py_raise("ValueError", "n and k must be non-negative")
      if (zk > zn) return(0L)
      normalize_py_int(gmp::chooseZ(zn, as.integer(zk)) * gmp::factorialZ(as.integer(zk)))
    },
    isqrt = function(n) {
      zn <- as_bigz_exact(n)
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

build_functools_module <- function() {
  lru_cache_impl <- function(maxsize = 128L, typed = FALSE) {
    # Support both `@lru_cache` (direct function argument) and `@lru_cache(maxsize=...)`
    if (is.function(maxsize)) {
      user_fn <- maxsize
      return(lru_cache_impl(128L, FALSE)(user_fn))
    }
    function(user_fn) {
      store <- new.env(hash = TRUE, parent = emptyenv())
      hits <- 0L
      misses <- 0L
      wrapper <- function(...) {
        args <- list(...)
        key <- paste(c(names(args), vapply(args, hash_key, character(1))), collapse = "\x1f")
        if (exists(key, envir = store, inherits = FALSE)) {
          hits <<- hits + 1L
          return(get(key, envir = store, inherits = FALSE))
        }
        misses <<- misses + 1L
        val <- user_fn(...)
        assign(key, val, envir = store)
        val
      }
      attr(wrapper, "cache_clear") <- function() {
        rm(list = ls(store, all.names = TRUE), envir = store)
        hits <<- 0L
        misses <<- 0L
        invisible(NULL)
      }
      attr(wrapper, "cache_info") <- function() {
        py_tuple(list(hits, misses, maxsize, length(ls(store, all.names = TRUE))))
      }
      class(wrapper) <- c("pyrt_lru_wrapped", "function")
      wrapper
    }
  }

  make_mod_env(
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
      function(...) {
        extra <- list(...)
        call_args <- c(bound_args[!(names2(bound_args) %in% setdiff(names2(extra), ""))], extra)
        do.call(func, call_args, quote = TRUE)
      }
    },
    lru_cache = lru_cache_impl,
    cache = function(user_fn) lru_cache_impl(NULL, FALSE)(user_fn),
    wraps = function(wrapped) function(fn) fn,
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
  )
}

#' @export
`$.pyrt_lru_wrapped` <- function(x, name) {
  attr(x, name, exact = TRUE)
}

# ---- 4. `operator` ----------------------------------------------------------

build_operator_module <- function() {
  make_mod_env(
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
    index = py_int,
    itemgetter = function(...) {
      keys <- list(...)
      if (length(keys) == 1L) {
        k <- keys[[1L]]
        function(obj) py_getitem(obj, k)
      } else {
        function(obj) py_tuple(lapply(keys, function(k) py_getitem(obj, k)))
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
        function(obj) resolve_one(obj, p)
      } else {
        function(obj) py_tuple(lapply(attrs, function(p) resolve_one(obj, p)))
      }
    },
    methodcaller = function(name, ...) {
      bound <- list(...)
      function(obj) {
        m <- py_getattr(obj, name)
        do.call(m, bound)
      }
    }
  )
}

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
    self$index <- function(value, ...) py_list(self$.items)$index(value, ...)
    self$remove <- function(value) {
      kept <- py_list(self$.items)
      kept$remove(value)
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
    make_namedtuple(typename, fields, vals)
  }

  ordered_dict_fn <- function(x = NULL, ...) {
    d <- py_builtin_dict(x, ...)
    reorder <- function(idx) {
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
    abc = module_from_list(abc_types()),
    deque = type_marked(deque_fn, "deque"),
    defaultdict = type_marked(defaultdict_fn, "defaultdict"),
    Counter = type_marked(counter_fn, "Counter"),
    OrderedDict = type_marked(ordered_dict_fn, "OrderedDict"),
    namedtuple = namedtuple_fn
  )
}

#' @export
format.pyrt_OrderedDict <- function(x, ...) {
  if (length(x$.keys) == 0L) "OrderedDict()" else sprintf("OrderedDict(%s)", NextMethod())
}

# Constructor of a namedtuple type. `members` are the methods, properties and
# constants of a class that extends it, and `parent` the type it extends.
make_namedtuple <- function(typename, fields, defaults = list(), members = list(), parent = NULL) {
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
  dict[[".py_fields"]] <- NULL
  # Only a direct subclass of `typing.NamedTuple` declares fields.
  if (isTRUE(parent$is_root)) {
    return(make_namedtuple(name, declared, dict[intersect(declared, names(dict))], dict[setdiff(names(dict), declared)]))
  }
  members <- parent$members
  members[names(dict)] <- dict
  make_namedtuple(name, parent$fields, parent$defaults, members, parent)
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
combine_counters <- function(x, y, sign) {
  out <- build_collections_module()$Counter()
  for (key in c(x$.keys, y$.keys)) {
    count <- py_add(x$getitem(key), py_mul(sign, y$getitem(key)))
    if (py_gt(count, 0L)) out$set(key, count)
  }
  out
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

build_re_module <- function() {
  re_error <- py_class("error", bases = list("Exception"))

  # Python syntax that PCRE spells differently.
  to_pcre <- function(pattern) {
    pattern <- gsub("(?<!\\\\)((?:\\\\\\\\)*)\\\\Z", "\\1\\\\z", pattern, perl = TRUE)
    gsub("(?<!\\\\)((?:\\\\\\\\)*)\\\\u([0-9a-fA-F]{4})", "\\1\\\\x{\\2}", pattern, perl = TRUE)
  }

  unescape <- c(n = "\n", t = "\t", r = "\r", f = "\f", v = "\v", a = "\a", "\\" = "\\")

  # Replacement template such as `\1-\g<name>` with the groups of `m` filled in.
  expand_template <- function(template, m) {
    hits <- gregexpr("\\\\(g<[^>]+>|[0-9]{1,2}|.)", template, perl = TRUE)
    parts <- regmatches(template, hits)[[1L]]
    if (length(parts) == 0L) return(template)
    filled <- vapply(parts, function(part) {
      body <- substring(part, 2L)
      if (startsWith(body, "g<")) {
        body <- substr(body, 3L, nchar(body) - 1L)
      } else if (body %in% names(unescape)) {
        return(unescape[[body]])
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

  compile_fn <- function(pattern, flags = 0L) {
    if (inherits(pattern, "pyrt_re_Pattern")) return(pattern)
    if (!is.character(pattern)) py_raise("TypeError", "pyrt supports only str patterns in `re`")
    flags <- as.integer(flags)
    letters <- names(re_flag_letters)[bitwAnd(flags, re_flag_letters) != 0L]
    verbose <- bitwAnd(flags, 64L) != 0L
    core <- paste0(
      "(?", if (length(letters) > 0L) paste(letters, collapse = ""), ":",
      to_pcre(pattern), if (verbose) "\n", ")"
    )
    # Match by Unicode character class unless `re.ASCII` is given.
    ascii_only <- bitwAnd(flags, 256L) != 0L
    prepare <- function(string, before, after) {
      ucp <- !ascii_only && !is.na(string) && !identical(Encoding(enc2utf8(string)), "unknown")
      paste0(if (ucp) "(*UCP)", before, core, after)
    }
    run_regex <- function(fn, string, before = "", after = "") {
      string <- data_of(string)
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
      if (!is.null(endpos)) string <- substr(string, 1L, endpos)
      m <- run_regex(regexpr, string, before, after)
      if (m[[1L]] < 0L) NULL else as_match(string, m, 1L)
    }
    all_matches <- function(string, limit = Inf) {
      m <- run_regex(gregexpr, string)[[1L]]
      found <- if (m[[1L]] < 0L) list() else lapply(seq_len(min(length(m), limit)), as_match, string = string, m = m)
      # `gregexpr()` never reports an empty match at the end of the string.
      n <- nchar(string)
      last <- if (length(found) > 0L) found[[length(found)]]
      if (length(found) < limit && !(identical(last$start(), n))) {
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
    self$flags <- flags
    self$search <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos), lazy = TRUE) else "", endpos = endpos)
    }
    self$match <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos)) else "\\A", endpos = endpos)
    }
    self$fullmatch <- function(string, pos = 0L, endpos = NULL) {
      match_once(string, if (pos > 0L) re_skip(as.integer(pos)) else "\\A", "\\z", endpos)
    }
    self$finditer <- function(string) py_iter(py_list(all_matches(string)))
    self$findall <- function(string) py_list(lapply(all_matches(string), match_value))
    self$subn <- function(repl, string, count = 0L) {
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
    invisible(run_regex(regexpr, ""))
    self
  }

  special <- strsplit("()[]{}?*+-|^$\\.&~# \t\n\r\v\f", "")[[1L]]
  make_mod_env(
    IGNORECASE = 2L, I = 2L, MULTILINE = 8L, M = 8L, DOTALL = 16L, S = 16L,
    VERBOSE = 64L, X = 64L, ASCII = 256L, A = 256L, UNICODE = 32L, U = 32L,
    error = re_error,
    compile = compile_fn,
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
    escape = function(pattern) {
      chars <- str_chars(pattern)
      paste0(ifelse(chars %in% special, "\\", ""), chars, collapse = "")
    }
  )
}

# ---- 7. `json` --------------------------------------------------------------

build_json_module <- function() {
  decode_error <- py_class("JSONDecodeError", bases = list("ValueError"))

  escapes <- c("\"" = "\\\"", "\\" = "\\\\", "\n" = "\\n", "\r" = "\\r", "\t" = "\\t", "\b" = "\\b", "\f" = "\\f")
  json_string <- function(s, ensure_ascii) {
    if (!grepl(if (ensure_ascii) "[^ !#-\\[\\]-~]" else "[\"\\\\[:cntrl:]]", s, perl = TRUE)) {
      return(paste0("\"", s, "\""))
    }
    chars <- str_chars(s)
    codes <- vapply(chars, utf8ToInt, integer(1))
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

  dumps <- function(obj, skipkeys = FALSE, ensure_ascii = TRUE, check_circular = TRUE, allow_nan = TRUE,
                    cls = NULL, indent = NULL, separators = NULL, default = NULL, sort_keys = FALSE) {
    if (!is.null(cls)) py_raise("NotImplementedError", "pyrt does not support the `cls` argument of json.dumps()")
    if (!is.null(indent) && !is.character(indent)) indent <- strrep(" ", as.integer(indent))
    seps <- if (is.null(separators)) {
      c(if (is.null(indent)) ", " else ",", ": ")
    } else {
      as.character(py_collect(separators))
    }
    number <- function(x) {
      if (is_int_like(x)) return(as.character(x))
      if (is.finite(x)) return(fmt_py_float(x))
      if (!allow_nan) py_raise("ValueError", "Out of range float values are not JSON compliant")
      if (is.nan(x)) "NaN" else if (x > 0) "Infinity" else "-Infinity"
    }
    key_text <- function(key) {
      key <- data_of(key)
      if (is.character(key)) return(key)
      if (is.null(key)) return("null")
      if (is.logical(key)) return(if (key) "true" else "false")
      if (is_num_scalar(key)) return(number(key))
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
      items <- vapply(entries, function(i) {
        paste0(
          json_string(key_text(x$.keys[[i]]), ensure_ascii), seps[[2L]],
          write(x$.vals[[i]], level + 1L, parents)
        )
      }, character(1))
      block("{", items, "}", level)
    }
    write(obj, 0L, list())
  }

  loads <- function(s, object_hook = NULL) {
    if (is_bytes(s)) s <- rawToChar(s)
    if (!is.character(s)) {
      py_raise("TypeError", sprintf("the JSON object must be str, bytes or bytearray, not %s", type_label(s)))
    }
    Encoding(s) <- "UTF-8"
    chars <- str_chars(s)
    n <- length(chars)
    pos <- 1L
    fail <- function(message, at = pos) {
      before <- chars[seq_len(at - 1L)]
      newlines <- which(before == "\n")
      column <- if (length(newlines) > 0L) at - max(newlines) else at
      py_raise(decode_error(sprintf(
        "%s: line %d column %d (char %d)", message, length(newlines) + 1L, column, at - 1L
      )))
    }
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
        while (pos <= n && chars[[pos]] != "\"" && chars[[pos]] != "\\" && chars[[pos]] >= " ") pos <<- pos + 1L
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
            pos <<- pos + 1L
            cp <- 0x10000L + (cp - 0xd800L) * 0x400L + (parse_hex4() - 0xdc00L)
          }
          out[[length(out) + 1L]] <- intToUtf8(cp)
        } else {
          plain <- switch(esc, "\"" = "\"", "\\" = "\\", "/" = "/", b = "\b", f = "\f", n = "\n", r = "\r", t = "\t")
          if (is.null(plain)) fail("Invalid \\escape", pos - 1L)
          out[[length(out) + 1L]] <- plain
          pos <<- pos + 1L
        }
      }
    }
    literals <- list("true" = TRUE, "false" = FALSE, "null" = NULL, "NaN" = NaN, "Infinity" = Inf, "-Infinity" = -Inf)
    parse_scalar <- function() {
      end <- pos
      while (end <= n && grepl("[-+.0-9A-Za-z]", chars[[end]])) end <- end + 1L
      word <- paste(chars[seq.int(pos, length.out = end - pos)], collapse = "")
      if (word %in% names(literals)) {
        pos <<- end
        return(literals[[word]])
      }
      number <- regmatches(word, regexpr("^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][-+]?[0-9]+)?", word, perl = TRUE))
      if (length(number) == 0L) fail("Expecting value")
      pos <<- pos + nchar(number)
      if (grepl("[.eE]", number)) as.double(number) else py_int(number)
    }
    parse_val <- function() {
      skip_ws()
      ch <- peek()
      if (ch == "\"") return(parse_string())
      if (ch != "{" && ch != "[") return(parse_scalar())
      is_dict <- ch == "{"
      close <- if (is_dict) "}" else "]"
      d <- if (is_dict) py_dict()
      items <- list()
      pos <<- pos + 1L
      skip_ws()
      if (peek() == close) {
        pos <<- pos + 1L
      } else {
        repeat {
          if (is_dict) {
            skip_ws()
            if (peek() != "\"") fail("Expecting property name enclosed in double quotes")
            key <- parse_string()
            skip_ws()
            if (peek() != ":") fail("Expecting ':' delimiter")
            pos <<- pos + 1L
            d$set(key, parse_val())
          } else {
            items[length(items) + 1L] <- list(parse_val())
          }
          skip_ws()
          sep <- peek()
          if (sep != close && sep != ",") fail("Expecting ',' delimiter")
          pos <<- pos + 1L
          if (sep == close) break
        }
      }
      if (!is_dict) return(py_list(items))
      if (is.null(object_hook)) d else object_hook(d)
    }
    out <- parse_val()
    skip_ws()
    if (pos <= n) fail("Extra data")
    out
  }

  make_mod_env(
    dumps = dumps,
    loads = loads,
    dump = function(obj, fp, ...) {
      py_getattr(fp, "write")(dumps(obj, ...))
      py_none()
    },
    load = function(fp, ...) loads(py_getattr(fp, "read")(), ...),
    JSONDecodeError = decode_error
  )
}

# ---- 8. `copy`, `heapq`, `bisect`, `string`, and misc stdlib stubs ----------

build_copy_module <- function() {
  # Copy of an object of a Python class: same class, own `__dict__`.
  copy_instance <- function(x, convert) {
    out <- new_instance(unwrap_cls(x$`__class__`))
    if (has_data(x)) set_data(out, convert(.subset2(x, ".data")))
    out
  }
  copy_attrs <- function(from, to, convert) {
    attrs <- instance_dict(from)
    for (i in seq_along(attrs$.keys)) {
      assign(attrs$.keys[[i]], convert(attrs$.vals[[i]]), envir = to$`__dict__`)
    }
    to
  }
  # Functions, classes and modules are never copied.
  is_mutable <- function(x) {
    inherits(x, "pyrt_container") && !inherits(x, c("pyrt_tuple", "pyrt_frozenset"))
  }

  copy_fn <- function(x) {
    if (inherits(x, "pyrt_exception") && !is.null(x$instance)) x <- x$instance
    if (inherits(x, "pyrt_instance")) {
      own <- py_getattr_default(x, "__copy__", NULL)
      if (!is.null(own)) return(own())
      return(copy_attrs(x, copy_instance(x, copy_fn), identity))
    }
    if (is_mutable(x) && !is.null(x$copy)) x$copy() else x
  }

  deepcopy_fn <- function(x, memo = NULL) {
    if (is.null(memo)) memo <- py_dict()
    done <- new.env(parent = emptyenv())
    copy_items <- function(items) lapply(items, recurse)
    remember <- function(x, value) {
      assign(as.character(py_builtin_id(x)), value, envir = done)
      value
    }
    recurse <- function(x) {
      if (inherits(x, "pyrt_exception") && !is.null(x$instance)) x <- x$instance
      is_instance <- inherits(x, "pyrt_instance")
      if (!is_instance && !inherits(x, "pyrt_container")) return(x)
      if (is.environment(x)) {
        id <- as.character(py_builtin_id(x))
        if (exists(id, envir = done, inherits = FALSE)) return(get(id, envir = done, inherits = FALSE))
      }
      if (is_instance) {
        own <- py_getattr_default(x, "__deepcopy__", NULL)
        if (!is.null(own)) return(remember(x, own(memo)))
        return(copy_attrs(x, remember(x, copy_instance(x, recurse)), recurse))
      }
      if (inherits(x, "pyrt_tuple")) {
        out <- x
        out$items <- copy_items(x$items)
        if (inherits(x, "pyrt_namedtuple")) return(out)
        return(py_tuple(out$items))
      }
      if (inherits(x, "pyrt_frozenset")) return(py_frozenset(py_list(copy_items(x$.items))))
      # Register the empty copy first, so an object that contains itself ends.
      out <- remember(x, x$copy())
      if (inherits(x, "pyrt_dict")) {
        out$clear()
        for (i in seq_along(x$.keys)) out$set(recurse(x$.keys[[i]]), recurse(x$.vals[[i]]))
      } else if (inherits(x, "pyrt_set")) {
        out$clear()
        for (item in x$.items) out$add(recurse(item))
      } else {
        items <- copy_items(x$.items)
        out$.items <- items
      }
      out
    }
    recurse(x)
  }
  make_mod_env(copy = copy_fn, deepcopy = deepcopy_fn)
}

build_bisect_module <- function() {
  bisect_left_fn <- function(a, x, lo = 0L, hi = NULL) {
    items <- coerce_items(a)
    lo <- as.integer(lo)
    hi <- if (is.null(hi) || is_py_none(hi)) length(items) else as.integer(hi)
    while (lo < hi) {
      mid <- (lo + hi) %/% 2L
      if (py_lt(items[[mid + 1L]], x)) lo <- mid + 1L else hi <- mid
    }
    lo
  }
  bisect_right_fn <- function(a, x, lo = 0L, hi = NULL) {
    items <- coerce_items(a)
    lo <- as.integer(lo)
    hi <- if (is.null(hi) || is_py_none(hi)) length(items) else as.integer(hi)
    while (lo < hi) {
      mid <- (lo + hi) %/% 2L
      if (py_lt(x, items[[mid + 1L]])) hi <- mid else lo <- mid + 1L
    }
    lo
  }
  make_mod_env(
    bisect_left = bisect_left_fn,
    bisect_right = bisect_right_fn,
    bisect = bisect_right_fn,
    insort_left = function(a, x, lo = 0L, hi = NULL) {
      idx <- bisect_left_fn(a, x, lo, hi)
      a$insert(idx, x)
      invisible(py_none())
    },
    insort_right = function(a, x, lo = 0L, hi = NULL) {
      idx <- bisect_right_fn(a, x, lo, hi)
      a$insert(idx, x)
      invisible(py_none())
    },
    insort = function(a, x, lo = 0L, hi = NULL) {
      idx <- bisect_right_fn(a, x, lo, hi)
      a$insert(idx, x)
      invisible(py_none())
    }
  )
}

build_heapq_module <- function() {
  make_mod_env(
    heapify = function(x) {
      x$sort()
      invisible(py_none())
    },
    heappush = function(heap, item) {
      heap$append(item)
      heap$sort()
      invisible(py_none())
    },
    heappop = function(heap) {
      heap$pop(0L)
    },
    nlargest = function(n, iterable, key = NULL) {
      s <- py_builtin_sorted(iterable, key = key, reverse = TRUE)
      items <- s$as_r_list()
      py_list(items[seq_len(min(as.integer(n), length(items)))])
    },
    nsmallest = function(n, iterable, key = NULL) {
      s <- py_builtin_sorted(iterable, key = key, reverse = FALSE)
      items <- s$as_r_list()
      py_list(items[seq_len(min(as.integer(n), length(items)))])
    }
  )
}

build_string_module <- function() {
  make_mod_env(
    ascii_lowercase = "abcdefghijklmnopqrstuvwxyz",
    ascii_uppercase = "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
    ascii_letters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ",
    digits = "0123456789",
    hexdigits = "0123456789abcdefABCDEF",
    octdigits = "01234567",
    punctuation = "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~",
    whitespace = " \t\n\r\x0b\x0c"
  )
}

build_datetime_module <- function() {
  is_leap_year <- function(y) {
    (y %% 4L == 0L && y %% 100L != 0L) || (y %% 400L == 0L)
  }

  days_in_month <- function(y, m) {
    dim_tbl <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
    if (m == 2L && is_leap_year(y)) 29L else dim_tbl[[m]]
  }

  # Proleptic Gregorian ordinal (0001-01-01 -> 1L), matching Python's date.toordinal()
  ymd_to_ordinal <- function(y, m, d) {
    y1 <- y - 1L
    days_before_year <- y1 * 365L + (y1 %/% 4L) - (y1 %/% 100L) + (y1 %/% 400L)
    days_before_month <- 0L
    if (m > 1L) {
      for (mm in seq_len(m - 1L)) days_before_month <- days_before_month + days_in_month(y, mm)
    }
    as.integer(days_before_year + days_before_month + d)
  }

  ordinal_to_ymd <- function(n) {
    # Inverse of ymd_to_ordinal via R Date offset from 1970-01-01 (ordinal 719163)
    r_date <- as.Date(as.integer(n) - 719163L, origin = "1970-01-01")
    parts <- as.integer(strsplit(format(r_date, "%Y-%m-%d"), "-", fixed = TRUE)[[1L]])
    list(year = parts[[1L]], month = parts[[2L]], day = parts[[3L]])
  }

  weekdays <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

  # Always in English, like CPython in its default locale.
  strftime <- function(self, format) {
    part <- function(name) {
      val <- py_getattr_default(self, name, NULL)
      if (is.null(val)) if (name %in% c("month", "day")) 1L else if (name == "year") 1900L else 0L else as.integer(val)
    }
    ordinal <- ymd_to_ordinal(part("year"), part("month"), part("day"))
    weekday <- (ordinal + 6L) %% 7L
    yday <- ordinal - ymd_to_ordinal(part("year"), 1L, 1L) + 1L
    hour12 <- (part("hour") + 11L) %% 12L + 1L
    codes <- gregexpr("%.", format, perl = TRUE)
    regmatches(format, codes) <- list(vapply(regmatches(format, codes)[[1L]], function(code) {
      switch(substring(code, 2L),
        Y = sprintf("%04d", part("year")), y = sprintf("%02d", part("year") %% 100L),
        m = sprintf("%02d", part("month")), d = sprintf("%02d", part("day")),
        H = sprintf("%02d", part("hour")), I = sprintf("%02d", hour12),
        M = sprintf("%02d", part("minute")), S = sprintf("%02d", part("second")),
        f = sprintf("%06d", part("microsecond")), j = sprintf("%03d", yday),
        p = if (part("hour") < 12L) "AM" else "PM",
        A = weekdays[[weekday + 1L]], a = substr(weekdays[[weekday + 1L]], 1L, 3L),
        B = month.name[[part("month")]], b = , h = month.abb[[part("month")]],
        w = as.character((weekday + 1L) %% 7L), u = as.character(weekday + 1L),
        F = strftime(self, "%Y-%m-%d"), T = strftime(self, "%H:%M:%S"), D = strftime(self, "%m/%d/%y"),
        R = strftime(self, "%H:%M"),
        U = sprintf("%02d", (yday + 6L - (weekday + 1L) %% 7L) %/% 7L),
        W = sprintf("%02d", (yday + 6L - weekday) %/% 7L),
        z = , Z = "", "%" = "%",
        py_raise("ValueError", sprintf("pyrt does not support the strftime directive '%s'", code))
      )
    }, character(1), USE.NAMES = FALSE))
    format
  }

  strptime <- function(cls, date_string, format) {
    fields <- character()
    groups <- c(
      Y = "([0-9]{4})", y = "([0-9]{2})", m = "(1[0-2]|0?[1-9])", d = "(3[01]|[12][0-9]|0?[1-9])",
      H = "(2[0-3]|[01]?[0-9])", I = "(1[0-2]|0?[1-9])", M = "([0-5]?[0-9])", S = "(6[01]|[0-5]?[0-9])",
      f = "([0-9]{1,6})", p = "([AaPp][Mm])",
      B = paste0("(", paste(month.name, collapse = "|"), ")"),
      b = paste0("(", paste(month.abb, collapse = "|"), ")")
    )
    pieces <- regmatches(format, gregexpr("%.|[^%]+", format, perl = TRUE))[[1L]]
    regex <- vapply(pieces, function(piece) {
      code <- substring(piece, 2L)
      if (!startsWith(piece, "%")) return(gsub("\\s+", "\\\\s+", gsub("([^\\w\\s])", "\\\\\\1", piece, perl = TRUE), perl = TRUE))
      if (code == "%") return("%")
      if (!(code %in% names(groups))) {
        py_raise("ValueError", sprintf("pyrt does not support the strptime directive '%s'", piece))
      }
      fields <<- c(fields, code)
      groups[[code]]
    }, character(1))
    m <- regmatches(date_string, regexec(paste0("^", paste(regex, collapse = ""), "$"), date_string,
                                         ignore.case = TRUE, perl = TRUE))[[1L]]
    if (length(m) == 0L) {
      py_raise("ValueError", sprintf("time data %s does not match format %s", py_repr(date_string), py_repr(format)))
    }
    got <- stats::setNames(as.list(m[-1L]), fields)
    int <- function(code, default) if (is.null(got[[code]])) default else as.integer(got[[code]])
    year <- int("Y", 1900L)
    if (!is.null(got$y)) year <- int("y") + if (int("y") < 69L) 2000L else 1900L
    month <- int("m", 1L)
    if (!is.null(got$B)) month <- match(tolower(got$B), tolower(month.name))
    if (!is.null(got$b)) month <- match(tolower(got$b), tolower(month.abb))
    hour <- int("H", 0L)
    if (!is.null(got$I)) hour <- int("I") %% 12L + if (identical(toupper(got$p), "PM")) 12L else 0L
    micro <- if (is.null(got$f)) 0L else as.integer(paste0(got$f, strrep("0", 6L - nchar(got$f))))
    cls(year, month, int("d", 1L), hour, int("M", 0L), int("S", 0L), micro)
  }

  timedelta_cls <- py_class(
    "timedelta",
    dict = list(
      `__init__` = function(self, days = 0, seconds = 0, microseconds = 0,
                            milliseconds = 0, minutes = 0, hours = 0, weeks = 0) {
        total_us <- round(
          ((as.numeric(weeks) * 7 + as.numeric(days)) * 86400 +
             as.numeric(hours) * 3600 + as.numeric(minutes) * 60 +
             as.numeric(seconds)) * 1e6 +
            as.numeric(milliseconds) * 1e3 + as.numeric(microseconds)
        )
        us_rem <- total_us %% 1e6
        if (us_rem < 0) us_rem <- us_rem + 1e6
        total_sec <- floor((total_us - us_rem) / 1e6)
        sec_rem <- total_sec %% 86400
        if (sec_rem < 0) sec_rem <- sec_rem + 86400
        d_int <- as.integer(round((total_sec - sec_rem) / 86400))
        py_setattr(self, "days", d_int)
        py_setattr(self, "seconds", as.integer(round(sec_rem)))
        py_setattr(self, "microseconds", as.integer(round(us_rem)))
        py_setattr(self, ".total_us", total_us)
        py_none()
      },
      total_seconds = function(self) {
        py_getattr(self, ".total_us") / 1e6
      },
      `__add__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          return(py_call(timedelta_cls, list(microseconds = py_getattr(self, ".total_us") + py_getattr(other, ".total_us"))))
        }
        py_raise("TypeError", "unsupported operand type for timedelta +")
      },
      `__sub__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          return(py_call(timedelta_cls, list(microseconds = py_getattr(self, ".total_us") - py_getattr(other, ".total_us"))))
        }
        py_raise("TypeError", "unsupported operand type for timedelta -")
      },
      `__neg__` = function(self) {
        py_call(timedelta_cls, list(microseconds = -py_getattr(self, ".total_us")))
      },
      `__eq__` = function(self, other) {
        py_isinstance(other, timedelta_cls) && py_getattr(self, ".total_us") == py_getattr(other, ".total_us")
      },
      `__lt__` = function(self, other) {
        py_getattr(self, ".total_us") < py_getattr(other, ".total_us")
      },
      `__repr__` = function(self) {
        sprintf("datetime.timedelta(days=%d, seconds=%d)", py_getattr(self, "days"), py_getattr(self, "seconds"))
      }
    )
  )

  date_cls <- py_class(
    "date",
    dict = list(
      `__init__` = function(self, year, month, day) {
        y <- as.integer(year)
        m <- as.integer(month)
        d <- as.integer(day)
        if (m < 1L || m > 12L) py_raise("ValueError", "month must be in 1..12")
        if (d < 1L || d > days_in_month(y, m)) py_raise("ValueError", "day is out of range for month")
        py_setattr(self, "year", y)
        py_setattr(self, "month", m)
        py_setattr(self, "day", d)
        py_setattr(self, ".ordinal", ymd_to_ordinal(y, m, d))
        py_none()
      },
      isoformat = function(self) {
        sprintf("%04d-%02d-%02d", py_getattr(self, "year"), py_getattr(self, "month"), py_getattr(self, "day"))
      },
      strftime = strftime,
      `__format__` = function(self, spec) if (nzchar(spec)) strftime(self, spec) else py_str(self),
      toordinal = function(self) py_getattr(self, ".ordinal"),
      weekday = function(self) (py_getattr(self, ".ordinal") + 6L) %% 7L,
      isoweekday = function(self) ((py_getattr(self, ".ordinal") + 6L) %% 7L) + 1L,
      replace = function(self, year = NULL, month = NULL, day = NULL) {
        py_call(date_cls, list(
          if (is.null(year) || is_py_none(year)) py_getattr(self, "year") else year,
          if (is.null(month) || is_py_none(month)) py_getattr(self, "month") else month,
          if (is.null(day) || is_py_none(day)) py_getattr(self, "day") else day
        ))
      },
      `__add__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          ymd <- ordinal_to_ymd(py_getattr(self, ".ordinal") + py_getattr(other, "days"))
          return(py_call(date_cls, list(ymd$year, ymd$month, ymd$day)))
        }
        py_raise("TypeError", "unsupported operand for date +")
      },
      `__sub__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          ymd <- ordinal_to_ymd(py_getattr(self, ".ordinal") - py_getattr(other, "days"))
          return(py_call(date_cls, list(ymd$year, ymd$month, ymd$day)))
        }
        if (py_isinstance(other, date_cls)) {
          return(py_call(timedelta_cls, list(days = py_getattr(self, ".ordinal") - py_getattr(other, ".ordinal"))))
        }
        py_raise("TypeError", "unsupported operand for date -")
      },
      `__eq__` = function(self, other) {
        py_isinstance(other, date_cls) && !py_isinstance(other, datetime_cls) &&
          py_getattr(self, ".ordinal") == py_getattr(other, ".ordinal")
      },
      `__lt__` = function(self, other) {
        py_getattr(self, ".ordinal") < py_getattr(other, ".ordinal")
      },
      `__str__` = function(self) py_getattr(self, "isoformat")(),
      `__repr__` = function(self) {
        sprintf("datetime.date(%d, %d, %d)", py_getattr(self, "year"), py_getattr(self, "month"), py_getattr(self, "day"))
      },
      fromisoformat = py_staticmethod(function(s) {
        parts <- as.integer(strsplit(as.character(s), "-", fixed = TRUE)[[1L]])
        py_call(date_cls, list(parts[[1L]], parts[[2L]], parts[[3L]]))
      }),
      fromordinal = py_staticmethod(function(n) {
        ymd <- ordinal_to_ymd(n)
        py_call(date_cls, list(ymd$year, ymd$month, ymd$day))
      })
    )
  )

  time_cls <- py_class(
    "time",
    dict = list(
      `__init__` = function(self, hour = 0L, minute = 0L, second = 0L, microsecond = 0L) {
        py_setattr(self, "hour", as.integer(hour))
        py_setattr(self, "minute", as.integer(minute))
        py_setattr(self, "second", as.integer(second))
        py_setattr(self, "microsecond", as.integer(microsecond))
        py_none()
      },
      isoformat = function(self) {
        us <- py_getattr(self, "microsecond")
        base <- sprintf("%02d:%02d:%02d", py_getattr(self, "hour"), py_getattr(self, "minute"), py_getattr(self, "second"))
        if (us > 0L) sprintf("%s.%06d", base, us) else base
      },
      strftime = strftime,
      `__str__` = function(self) py_getattr(self, "isoformat")(),
      `__eq__` = function(self, other) {
        py_isinstance(other, time_cls) &&
          py_getattr(self, "hour") == py_getattr(other, "hour") &&
          py_getattr(self, "minute") == py_getattr(other, "minute") &&
          py_getattr(self, "second") == py_getattr(other, "second") &&
          py_getattr(self, "microsecond") == py_getattr(other, "microsecond")
      }
    )
  )

  datetime_cls <- py_class(
    "datetime",
    bases = list(date_cls),
    dict = list(
      `__init__` = function(self, year, month, day, hour = 0L, minute = 0L, second = 0L, microsecond = 0L) {
        y <- as.integer(year)
        m <- as.integer(month)
        d <- as.integer(day)
        if (m < 1L || m > 12L) py_raise("ValueError", "month must be in 1..12")
        if (d < 1L || d > days_in_month(y, m)) py_raise("ValueError", "day is out of range for month")
        ord <- ymd_to_ordinal(y, m, d)
        py_setattr(self, "year", y)
        py_setattr(self, "month", m)
        py_setattr(self, "day", d)
        py_setattr(self, "hour", as.integer(hour))
        py_setattr(self, "minute", as.integer(minute))
        py_setattr(self, "second", as.integer(second))
        py_setattr(self, "microsecond", as.integer(microsecond))
        py_setattr(self, ".ordinal", ord)
        total_us <- (as.numeric(ord) * 86400 + as.numeric(hour) * 3600 +
                       as.numeric(minute) * 60 + as.numeric(second)) * 1e6 + as.numeric(microsecond)
        py_setattr(self, ".epoch_us", total_us)
        py_none()
      },
      strptime = py_classmethod(strptime),
      date = function(self) {
        py_call(date_cls, list(py_getattr(self, "year"), py_getattr(self, "month"), py_getattr(self, "day")))
      },
      time = function(self) {
        py_call(time_cls, list(py_getattr(self, "hour"), py_getattr(self, "minute"),
                               py_getattr(self, "second"), py_getattr(self, "microsecond")))
      },
      isoformat = function(self, sep = "T") {
        us <- py_getattr(self, "microsecond")
        base <- sprintf(
          "%04d-%02d-%02d%s%02d:%02d:%02d",
          py_getattr(self, "year"), py_getattr(self, "month"), py_getattr(self, "day"),
          sep, py_getattr(self, "hour"), py_getattr(self, "minute"), py_getattr(self, "second")
        )
        if (us > 0L) sprintf("%s.%06d", base, us) else base
      },
      `__add__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          new_us <- py_getattr(self, ".epoch_us") + py_getattr(other, ".total_us")
          us_rem <- new_us %% 1e6
          sec_total <- floor((new_us - us_rem) / 1e6)
          sec_day <- sec_total %% 86400
          ord <- as.integer(round((sec_total - sec_day) / 86400))
          ymd <- ordinal_to_ymd(ord)
          hh <- as.integer(sec_day) %/% 3600L
          mm <- (as.integer(sec_day) %% 3600L) %/% 60L
          ss <- as.integer(sec_day) %% 60L
          return(py_call(datetime_cls, list(ymd$year, ymd$month, ymd$day, hh, mm, ss, as.integer(us_rem))))
        }
        py_raise("TypeError", "unsupported operand for datetime +")
      },
      `__sub__` = function(self, other) {
        if (py_isinstance(other, timedelta_cls)) {
          return(py_add(self, py_neg(other)))
        }
        if (py_isinstance(other, datetime_cls)) {
          return(py_call(timedelta_cls, list(microseconds = py_getattr(self, ".epoch_us") - py_getattr(other, ".epoch_us"))))
        }
        py_raise("TypeError", "unsupported operand for datetime -")
      },
      `__eq__` = function(self, other) {
        py_isinstance(other, datetime_cls) && py_getattr(self, ".epoch_us") == py_getattr(other, ".epoch_us")
      },
      `__lt__` = function(self, other) {
        py_getattr(self, ".epoch_us") < py_getattr(other, ".epoch_us")
      },
      `__str__` = function(self) py_getattr(self, "isoformat")(" ")
    )
  )

  make_mod_env(
    date = date_cls,
    time = time_cls,
    datetime = datetime_cls,
    timedelta = timedelta_cls
  )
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

  fields_of <- function(obj) {
    cls <- if (inherits(obj, "pyrt_instance")) obj$`__class__` else obj
    found <- if (inherits(cls, "pyrt_class")) {
      Filter(Negate(is.null), lapply(.subset2(unwrap_cls(cls), "mro"), class_fields))
    }
    if (length(found) > 0L) found[[1L]]
  }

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

  decorate <- function(cls, init, repr, eq, order, frozen, unsafe_hash, kw_only) {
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
    for (nm in names(own)) {
      if (inherits(dict[[nm]], "pyrt_dataclass_field")) {
        dict[nm] <- if (is.null(own[[nm]]$default)) NULL else list(own[[nm]]$default())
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
    compared <- names(Filter(function(fld) fld$compare, fields))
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
        for (nm in names(vals)) set_instance_attr(self, nm, vals[[nm]])
        post_init <- py_getattr_default(self, "__post_init__", NULL)
        if (!is.null(post_init)) post_init()
        py_none()
      })
    }
    if (repr) {
      define("__repr__", function(self) {
        shown <- names(Filter(function(fld) fld$repr, fields))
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
    env$dict <- dict
    cls
  }

  dataclass_fn <- function(cls = NULL, init = TRUE, repr = TRUE, eq = TRUE, order = FALSE, unsafe_hash = FALSE,
                           frozen = FALSE, match_args = TRUE, kw_only = FALSE, slots = FALSE) {
    wrap <- function(target) decorate(target, init, repr, eq, order, frozen, unsafe_hash, kw_only)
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
      py_tuple(unname(Map(field_object, names(found), found)))
    },
    Field = field_cls,
    MISSING = missing_default,
    KW_ONLY = structure(list(), class = "pyrt_typing_form"),
    FrozenInstanceError = frozen_error,
    is_dataclass = function(obj) !is.null(fields_of(obj)),
    asdict = function(obj) {
      map_instances(obj, function(nms, vals) {
        d <- py_dict()
        for (i in seq_along(nms)) d$set(nms[[i]], vals[[i]])
        d
      })
    },
    astuple = function(obj) map_instances(obj, function(nms, vals) py_tuple(vals)),
    replace = function(obj, ...) {
      fields <- fields_of(obj)
      nms <- names(Filter(function(fld) fld$init, fields))
      vals <- stats::setNames(lapply(nms, function(nm) py_getattr(obj, nm)), nms)
      changes <- list(...)
      vals[names(changes)] <- changes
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
    }
    env$dict <- dict
    env$enum_members <- members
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

  # Members of these classes print and format as their value.
  as_value <- list(`__str__` = data_text, `__format__` = data_format, `__repr__` = repr_of)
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
abstract_type <- function(name, builtins = character(), methods = character(), also = function(obj) FALSE) {
  cls <- py_class(name)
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
  sequences <- c("str", "bytes", "list", "tuple", "range")
  sets <- c("set", "frozenset")
  collections <- c(sequences, sets, "dict")
  is_iterator <- function(obj) inherits(obj, c("pyrt_iterator", "pyrt_generator"))
  hashable <- abstract_type(
    "Hashable", c("str", "bytes", "int", "float", "complex", "bool", "tuple", "frozenset", "range", "type")
  )
  is_builtin_hashable <- .subset2(unwrap_cls(hashable), "instance_check")
  assign("instance_check", function(obj) {
    if (!inherits(obj, "pyrt_instance")) return(is_builtin_hashable(obj) || is.null(obj) || is.function(obj))
    # A class that defines `__eq__` without `__hash__` is not hashable.
    mro <- cls_field(obj$`__class__`, "mro")
    hash_hit <- find_in_mro(mro, "__hash__")
    if (hash_hit$found) !is.null(hash_hit$attr) else !find_in_mro(mro, "__eq__")$found
  }, envir = unwrap_cls(hashable))
  list(
    Iterable = abstract_type("Iterable", collections, "__iter__", is_iterator),
    Iterator = abstract_type("Iterator", character(), c("__iter__", "__next__"), is_iterator),
    Generator = abstract_type("Generator", also = function(obj) inherits(obj, "pyrt_generator")),
    Container = abstract_type("Container", collections, "__contains__"),
    Collection = abstract_type("Collection", collections, c("__len__", "__iter__", "__contains__")),
    Sized = abstract_type("Sized", collections, "__len__"),
    Sequence = abstract_type("Sequence", sequences),
    MutableSequence = abstract_type("MutableSequence", "list"),
    Mapping = abstract_type("Mapping", "dict"),
    MutableMapping = abstract_type("MutableMapping", "dict"),
    Set = abstract_type("Set", sets),
    MutableSet = abstract_type("MutableSet", "set"),
    Callable = abstract_type("Callable", "type", "__call__", function(obj) is.function(obj)),
    Hashable = hashable
  )
}

module_from_list <- function(members) do.call(make_mod_env, members, quote = TRUE)

build_abc_module <- function() {
  meta <- wrap_callable_class(abc_meta_class())
  make_mod_env(
    ABC = py_class("ABC", kwds = list(metaclass = meta)),
    ABCMeta = meta,
    abstractmethod = function(funcobj) {
      attr(funcobj, "__isabstractmethod__") <- TRUE
      funcobj
    }
  )
}

build_typing_module <- function() {
  form <- function(name) structure(list(name = name), class = "pyrt_typing_form")
  forms <- c(
    "Any", "Union", "Optional", "List", "Dict", "Tuple", "FrozenSet", "Type", "Literal", "ClassVar", "Final",
    "Annotated", "DefaultDict", "OrderedDict", "Counter", "Deque", "NoReturn", "Never", "Self", "TypeAlias",
    "TypeGuard", "Concatenate", "Text", "AnyStr", "IO", "TextIO", "BinaryIO", "Pattern", "Match",
    "SupportsInt", "SupportsFloat", "SupportsIndex", "SupportsAbs", "Awaitable", "Coroutine",
    "AsyncIterator", "AsyncIterable", "AsyncGenerator", "ContextManager", "Required", "NotRequired"
  )
  hints <- stats::setNames(lapply(forms, form), forms)
  abcs <- abc_types()
  abcs$MutableSet <- NULL
  abcs$Set <- form("Set")
  identity <- function(x) x
  named_tuple <- function(typename, fields = list()) {
    make_namedtuple(typename, vapply(py_collect(fields), function(pair) py_collect(pair)[[1L]], character(1)))
  }
  root <- new.env(parent = emptyenv())
  root$is_root <- TRUE
  attr(named_tuple, "nt_type") <- root
  generic <- function(name) {
    cls <- py_class(name)
    assign("generic", TRUE, envir = unwrap_cls(cls))
    cls
  }
  module_from_list(c(hints, abcs, list(
    Generic = generic("Generic"),
    Protocol = generic("Protocol"),
    NamedTuple = named_tuple,
    TypedDict = structure(function(...) {
      py_raise("NotImplementedError", "pyrt supports TypedDict only as a base class")
    }, class = c("pyrt_typeddict", "function")),
    TypeVar = function(name, ...) form(name),
    ParamSpec = function(name, ...) form(name),
    NewType = function(name, tp) identity,
    TYPE_CHECKING = FALSE,
    cast = function(typ, val) val,
    overload = identity,
    final = identity,
    no_type_check = identity,
    runtime_checkable = identity
  )))
}

#' @export
format.pyrt_typing_form <- function(x, ...) paste0("typing.", x$name)

#' @export
print.pyrt_typing_form <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

build_numbers_module <- function() {
  make_mod_env(
    Number = abstract_type("Number", c("int", "float", "complex")),
    Complex = abstract_type("Complex", c("int", "float", "complex")),
    Real = abstract_type("Real", c("int", "float")),
    Rational = abstract_type("Rational", "int"),
    Integral = abstract_type("Integral", "int")
  )
}

build_types_module <- function() {
  own <- function(self) py_getattr(self, "__dict__")
  make_mod_env(
    SimpleNamespace = py_class("SimpleNamespace", dict = list(
      `__init__` = function(.self, ...) {
        self <- .self
        vals <- list(...)
        for (nm in names(vals)) set_instance_attr(self, nm, vals[[nm]])
        py_none()
      },
      `__repr__` = function(self) {
        d <- own(self)
        sprintf("namespace(%s)", paste0(
          unlist(d$.keys), rep("=", length(d$.keys)), vapply(d$.vals, py_repr, character(1)), collapse = ", "
        ))
      },
      `__eq__` = function(self, other) {
        if (!same_class(unwrap_cls(self$`__class__`), unwrap_cls(py_type(other)))) return(not_implemented)
        py_eq(own(self), own(other))
      }
    ))
  )
}

# `warnings.warn()` signals an R warning that carries the Python category.
build_warnings_module <- function() {
  ignored <- FALSE
  set_filter <- function(action, ...) {
    if (identical(action, "error")) {
      py_raise("NotImplementedError", "pyrt does not support the warnings filter 'error'")
    }
    ignored <<- identical(action, "ignore")
    py_none()
  }
  make_mod_env(
    warn = function(message, category = NULL, stacklevel = 1L, source = NULL) {
      if (ignored) return(py_none())
      if (inherits(message, "pyrt_instance") || inherits(message, "pyrt_exception")) category <- py_type(message)
      name <- if (is.null(category)) "UserWarning" else cls_field(category, "name")
      warning(structure(
        class = unique(c(name, "Warning", "pyrt_warning", "warning", "condition")),
        list(message = paste0(name, ": ", py_str(message)), call = NULL)
      ))
      py_none()
    },
    simplefilter = set_filter,
    filterwarnings = set_filter,
    resetwarnings = function() set_filter("default"),
    catch_warnings = function(record = FALSE, ...) {
      if (record) py_raise("NotImplementedError", "pyrt does not support warnings.catch_warnings(record=True)")
      saved <- ignored
      py_class("catch_warnings", dict = list(
        `__enter__` = function(self) {
          saved <<- ignored
          py_none()
        },
        `__exit__` = function(self, exc_type, exc, tb) {
          ignored <<- saved
          FALSE
        }
      ))()
    }
  )
}

# ---- 9. `contextlib`, `io`, `os`, `sys` -------------------------------------

build_contextlib_module <- function() {
  simple_manager <- function(name, enter, exit) {
    py_class(name, dict = list(
      `__enter__` = function(self) enter(),
      `__exit__` = function(self, exc_type, exc, tb) exit(exc)
    ))()
  }
  make_mod_env(
    suppress = function(...) {
      types <- list(...)
      simple_manager("suppress", py_none, function(exc) {
        !is.null(exc) && any(vapply(types, function(type) py_isinstance(exc, type), logical(1)))
      })
    },
    nullcontext = function(enter_result = NULL) {
      simple_manager("nullcontext", function() enter_result, function(exc) FALSE)
    },
    closing = function(thing) {
      force(thing)
      simple_manager("closing", function() thing, function(exc) {
        py_getattr(thing, "close")()
        FALSE
      })
    },
    contextmanager = function(func) {
      force(func)
      function(...) {
        gen <- func(...)
        simple_manager(
          "_GeneratorContextManager",
          enter = function() {
            cell <- py_next_cell(gen)
            if (cell$stopped) py_raise("RuntimeError", "generator didn't yield")
            cell$value
          },
          exit = function(exc) {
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
        )
      }
    }
  )
}

# In-memory text file.
string_io <- function(initial_value = "", newline = "\n") {
  self <- new.env(parent = emptyenv())
  text <- if (is.null(initial_value)) "" else initial_value
  pos <- 0L
  closed <- FALSE
  check_open <- function() if (closed) py_raise("ValueError", "I/O operation on closed file")
  self$write <- function(s) {
    check_open()
    if (!is.character(s)) py_raise("TypeError", sprintf("string argument expected, got '%s'", type_label(s)))
    size <- nchar(text)
    before <- paste0(substr(text, 1L, pos), strrep("\1", max(0L, pos - size)))
    before <- gsub("\1", " ", before, fixed = TRUE)
    text <<- paste0(before, s, substring(text, pos + nchar(s) + 1L))
    pos <<- pos + nchar(s)
    nchar(s)
  }
  self$writelines <- function(lines) {
    for (line in py_collect(lines)) self$write(line)
    py_none()
  }
  self$getvalue <- function() {
    check_open()
    text
  }
  self$read <- function(size = -1L) {
    check_open()
    end <- if (is.null(size) || size < 0L) nchar(text) else min(nchar(text), pos + as.integer(size))
    out <- substr(text, pos + 1L, end)
    pos <<- max(pos, end)
    out
  }
  self$readline <- function() {
    check_open()
    newline_at <- regexpr("\n", substring(text, pos + 1L), fixed = TRUE)[[1L]]
    self$read(if (newline_at > 0L) newline_at else -1L)
  }
  self$readlines <- function() py_list(py_collect(self$`__iter__`()))
  self$seek <- function(offset, whence = 0L) {
    pos <<- as.integer(offset) + switch(as.integer(whence) + 1L, 0L, pos, nchar(text))
    pos
  }
  self$tell <- function() pos
  self$truncate <- function(size = pos) {
    text <<- substr(text, 1L, size)
    as.integer(size)
  }
  self$flush <- function() py_none()
  self$close <- function() {
    closed <<- TRUE
    py_none()
  }
  self$`__iter__` <- function() {
    make_iterator(function() {
      line <- self$readline()
      if (nzchar(line)) list(stopped = FALSE, value = line) else list(stopped = TRUE, value = NULL)
    })
  }
  self$`__enter__` <- function() self
  self$`__exit__` <- function(...) self$close()
  class(self) <- "pyrt_StringIO"
  self
}

# Paths use "/" on every platform, as R does.
build_os_module <- function() {
  slash <- function(p) if (.Platform$OS.type == "windows") gsub("\\", "/", p, fixed = TRUE) else p
  split_path <- function(p) {
    p <- slash(p)
    cut <- max(gregexpr("/", p, fixed = TRUE)[[1L]], 0L)
    head <- substr(p, 1L, cut)
    if (!grepl("^/*$", head)) head <- sub("/+$", "", head)
    c(head, substring(p, cut + 1L))
  }
  is_absolute <- function(p) {
    startsWith(slash(p), "/") || (.Platform$OS.type == "windows" && grepl("^[A-Za-z]:/", slash(p)))
  }
  normalize <- function(p) {
    p <- slash(p)
    root <- regmatches(p, regexpr("^([A-Za-z]:)?/*", p))
    out <- character()
    for (part in strsplit(substring(p, nchar(root) + 1L), "/+")[[1L]]) {
      if (part %in% c("", ".")) next
      if (part == ".." && length(out) > 0L && out[[length(out)]] != "..") {
        out <- out[-length(out)]
      } else if (part != ".." || !nzchar(root)) {
        out <- c(out, part)
      }
    }
    res <- paste0(sub("/+$", "/", root), paste(out, collapse = "/"))
    if (nzchar(res)) res else "."
  }
  join <- function(...) {
    Reduce(function(a, b) {
      if (is_absolute(b) || !nzchar(a)) b else if (endsWith(a, "/")) paste0(a, b) else paste0(a, "/", b)
    }, lapply(list(...), slash))
  }
  need <- function(ok, path) {
    if (!ok) py_raise("FileNotFoundError", sprintf("[Errno 2] No such file or directory: %s", py_repr(path)))
  }
  path <- make_mod_env(
    sep = "/",
    join = join,
    split = function(p) py_tuple(as.list(split_path(p))),
    basename = function(p) split_path(p)[[2L]],
    dirname = function(p) split_path(p)[[1L]],
    splitext = function(p) {
      ext <- regmatches(p, regexpr("(?<=[^./\\\\])\\.[^./\\\\]*$", p, perl = TRUE))
      if (length(ext) == 0L) ext <- ""
      py_tuple(list(substr(p, 1L, nchar(p) - nchar(ext)), ext))
    },
    exists = function(path) file.exists(path),
    isfile = function(path) file.exists(path) && !dir.exists(path),
    isdir = function(s) dir.exists(s),
    isabs = is_absolute,
    normpath = normalize,
    abspath = function(p) normalize(if (is_absolute(p)) p else join(getwd(), p)),
    expanduser = function(p) path.expand(p),
    getsize = function(p) {
      need(file.exists(p), p)
      py_int(file.size(p))
    }
  )
  make_mod_env(
    path = path,
    sep = "/",
    linesep = if (.Platform$OS.type == "windows") "\r\n" else "\n",
    name = if (.Platform$OS.type == "windows") "nt" else "posix",
    getcwd = function() getwd(),
    getenv = function(key, default = NULL) {
      val <- Sys.getenv(key, unset = NA_character_)
      if (is.na(val)) default else val
    },
    listdir = function(path = ".") {
      need(dir.exists(path), path)
      py_list(as.list(list.files(path, all.files = TRUE, no.. = TRUE)))
    }
  )
}

build_sys_module <- function() {
  stream <- function(emit) {
    self <- new.env(parent = emptyenv())
    self$write <- function(s) {
      emit(s)
      nchar(s)
    }
    self$flush <- function() py_none()
    self
  }
  make_mod_env(
    maxsize = gmp::as.bigz("9223372036854775807"),
    version_info = py_tuple(list(3L, 12L, 0L, "final", 0L)),
    byteorder = .Platform$endian,
    platform = if (.Platform$OS.type == "windows") {
      "win32"
    } else if (Sys.info()[["sysname"]] == "Darwin") {
      "darwin"
    } else {
      "linux"
    },
    argv = py_list(list("")),
    stdout = stream(function(s) cat(s)),
    stderr = stream(function(s) message(s, appendLF = FALSE)),
    exit = function(status = NULL) py_raise("SystemExit", if (is.null(status)) "" else status)
  )
}

unsupported_module <- function() {
  structure(make_mod_env(), unsupported = TRUE)
}

stdlib_cache <- new.env(hash = TRUE, parent = emptyenv())

#' Retrieve a Python standard-library module implemented in `pyrt`
#'
#' Returns an environment implementing the requested Python standard-library
#' module (`math`, `itertools`, `functools`, `operator`, `collections`, `re`,
#' `json`, `copy`, `bisect`, `heapq`, `string`, `datetime`, `dataclasses`,
#' `enum`, `random`, `sys`, `contextlib`, `io`, `os`, `typing`, `abc`,
#' `numbers`, `types`, `warnings`). Paths handled by
#' `os.path` use `/` on every platform.
#'
#' Each module implements the commonly used part of its Python original. A module
#' that `pyrt` does not support is returned empty, so that code which never uses
#' it still runs; using one of its attributes raises an error that says so.
#'
#' `py_import_from()` implements `from module import attr`.
#'
#' @param name Module name string (e.g. `"math"`, `"itertools"`, `"collections"`).
#' @param strict If `TRUE`, raise `ModuleNotFoundError` for an unsupported module.
#' @param module A module.
#' @param attr Name of the attribute to import from `module`.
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
  if (!exists(top, envir = stdlib_cache, inherits = FALSE)) {
    mod <- switch(top,
      math = build_math_module(),
      itertools = build_itertools_module(),
      functools = build_functools_module(),
      operator = build_operator_module(),
      collections = build_collections_module(),
      re = build_re_module(),
      json = build_json_module(),
      copy = build_copy_module(),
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
      io = make_mod_env(StringIO = string_io),
      os = build_os_module(),
      typing = ,
      typing_extensions = build_typing_module(),
      abc = build_abc_module(),
      numbers = build_numbers_module(),
      types = build_types_module(),
      warnings = build_warnings_module(),
      unsupported_module()
    )
    assign("__name__", top, envir = mod)
    assign(top, mod, envir = stdlib_cache)
  }
  cur <- get(top, envir = stdlib_cache, inherits = FALSE)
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

#' @rdname py_stdlib
#' @export
py_import_from <- function(module, attr) {
  val <- py_getattr(module, attr, missing_sentinel_import)
  if (!identical(val, missing_sentinel_import)) return(val)
  if (inherits(module, "pyrt_package_module")) {
    submodule <- import_submodule(module, attr)
    if (!is.null(submodule)) return(submodule)
  }
  unsupported <- isTRUE(base::attr(module, "unsupported", exact = TRUE))
  mod_name <- if (is.environment(module)) get0("__name__", envir = module, inherits = FALSE)
  py_raise("ImportError", sprintf(
    "cannot import name '%s' from '%s'%s", attr, if (is.character(mod_name)) mod_name else "?",
    if (unsupported) " (pyrt does not support this module)" else ""
  ))
}

missing_sentinel_import <- structure(list(), class = "pyrt_no_import")

#' @rdname py_stdlib
#' @export
py_stdlib_names <- function() {
  c(
    "math", "itertools", "functools", "operator", "collections", "re",
    "json", "copy", "bisect", "heapq", "string", "datetime", "dataclasses",
    "enum", "random", "sys", "numpy", "scipy", "pandas",
    "typing", "typing_extensions", "types", "abc", "warnings", "numbers",
    "contextlib", "io", "os"
  )
}

