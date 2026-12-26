# Python built-in functions (`builtins` module) exposed through `py_builtin()`
# so transpiled code can reference built-ins both in call position (`len(x)`,
# `sorted(xs, key=...)`) and as first-class values (`map(str, xs)`).

# `as.double()` is not exact for every text, least of all where `long double` has 64 bits.
text_to_double <- function(text) .Call(ffi_text_to_double, text)

# `as.double()` cuts off the digits of a large `int` that do not fit.
big_to_double <- function(n) text_to_double(as.character(n))

float_text <- local({
  digits <- "[0-9](?:_?[0-9])*"
  sprintf("^[-+]?(?:%1$s(?:\\.(?:%1$s)?)?|\\.%1$s)(?:[eE][-+]?%1$s)?$", digits)
})

# The number that Python reads from a text without spaces around it, or NA.
read_float <- function(text) {
  low <- sub("^[-+]", "", tolower(text))
  if (low == "nan") return(NaN)
  if (low %in% c("inf", "infinity")) return(if (startsWith(text, "-")) -Inf else Inf)
  if (!grepl(float_text, text, perl = TRUE)) return(NA_real_)
  text_to_double(gsub("_", "", text, fixed = TRUE))
}

# `float.hex()`.
float_to_hex <- function(x) {
  if (is.nan(x)) return("nan")
  sign <- if (x < 0 || (x == 0 && 1 / x < 0)) "-" else ""
  if (is.infinite(x)) return(paste0(sign, "inf"))
  x <- abs(x)
  if (x == 0) return(paste0(sign, "0x0.0p+0"))
  power <- 0L
  while (x >= 2) {
    x <- x / 2
    power <- power + 1L
  }
  while (x < 1 && power > -1022L) {
    x <- x * 2
    power <- power - 1L
  }
  # 52 bits after the point, as 20 bits and 32 bits.
  high <- (x - trunc(x)) * 2^20
  low <- (high - trunc(high)) * 2^16
  digits <- sprintf("%05x%04x%04x", as.integer(high), as.integer(low), as.integer((low - trunc(low)) * 2^16))
  sprintf("%s0x%d.%sp%+d", sign, as.integer(x), digits, power)
}

# `float.fromhex()`.
hex_to_float <- function(text) {
  low <- str_trim(tolower(text))
  if (sub("^[-+]", "", low) %in% c("inf", "infinity", "nan")) return(read_float(low))
  parts <- regmatches(low, regexec("^([-+]?)(?:0x)?([0-9a-f]*)(?:[.]([0-9a-f]*))?(?:p([-+]?[0-9]+))?$", low, perl = TRUE))[[1L]]
  if (length(parts) == 0L || !nzchar(digits <- paste0(parts[[3L]], parts[[4L]]))) {
    py_raise("ValueError", "invalid hexadecimal floating-point string")
  }
  sign <- if (parts[[2L]] == "-") -1 else 1
  mantissa <- gmp::as.bigz(paste0("0x", digits))
  if (mantissa == 0L) return(sign * 0)
  power <- (if (nzchar(parts[[5L]])) as.numeric(parts[[5L]]) else 0) - 4 * nchar(parts[[4L]])
  bits <- as.numeric(gmp::sizeinbase(mantissa, 2L))
  # Round to the bits that a double has at this size, half to even.
  extra <- bits - min(53, bits + power + 1074)
  if (extra > bits + 1) return(sign * 0)
  if (extra > 0) {
    unit <- gmp::pow.bigz(gmp::as.bigz(2L), extra)
    rest <- mantissa %% unit
    mantissa <- mantissa %/% unit
    if (rest * 2L > unit || (rest * 2L == unit && mantissa %% 2L == 1L)) mantissa <- mantissa + 1L
    power <- power + extra
  }
  if (mantissa != 0L && as.numeric(gmp::sizeinbase(mantissa, 2L)) + power > 1024) {
    py_raise("OverflowError", "hexadecimal value too large to represent as a float")
  }
  sign * as.double(mantissa) * 2^power
}

py_builtin_float <- function(x = 0.0) {
  if (inherits(x, "pyrt_instance")) {
    m <- special_method(x, "__float__")
    if (!is.null(m)) return(as.double(data_of(m())))
    x <- data_of(x)
  }
  if (is.logical(x) && length(x) == 1L) return(if (isTRUE(x)) 1.0 else 0.0)
  if (is.numeric(x) && length(x) == 1L) return(as.double(x))
  if (gmp::is.bigz(x)) return(big_to_double(x))
  given <- x
  if (!is.null(bytes_of(x))) x <- bytes_decode(bytes_of(x), "latin-1")
  if (is.character(x) && length(x) == 1L) {
    value <- read_float(str_trim(x))
    if (is.na(value) && !is.nan(value)) {
      py_raise("ValueError", sprintf("could not convert string to float: %s", py_repr(given)))
    }
    return(value)
  }
  py_raise("TypeError", sprintf("float() argument must be a string or a real number, not '%s'", type_label(given)))
}

py_builtin_list <- function(x = NULL) {
  if (is.null(x)) return(py_list())
  py_list(py_collect(x))
}

py_builtin_tuple <- function(x = NULL) {
  if (is.null(x)) return(py_tuple())
  py_tuple(py_collect(x))
}

py_builtin_set <- function(x = NULL) {
  if (is.null(x)) return(py_set())
  # The order can depend on the kind of `x`.
  py_set(if (inherits(x, c("pyrt_dict", "pyrt_set"))) x else py_collect(x))
}

py_builtin_dict <- function(x = NULL, ...) {
  d <- py_dict()
  x <- as_mapping(x)
  if (!is.null(x)) {
    if (inherits(x, "pyrt_dict")) {
      d$update(x)
    } else {
      for (pair in py_collect(x)) {
        items <- coerce_items(pair)
        if (length(items) != 2L) {
          py_raise("ValueError", "dictionary update sequence element has length != 2")
        }
        d$set(items[[1L]], items[[2L]])
      }
    }
  }
  kw <- list(...)
  if (length(kw) > 0L) {
    nms <- names(kw)
    for (i in seq_along(kw)) {
      d$set(nms[[i]], kw[[i]])
    }
  }
  d
}

# Float totals use Neumaier's compensated summation, as CPython 3.12+ does:
# `sum([0.1] * 10)` is exactly `1.0`.
py_builtin_sum <- function(iterable, start = 0L) {
  is_float <- function(x) is.double(x) && length(x) == 1L
  acc <- start
  comp <- 0
  for (item in py_collect(iterable)) {
    if (is_float(acc) && (is_float(item) || is.integer(item))) {
      total <- acc + item
      if (is.finite(total)) {
        comp <- comp + if (abs(acc) >= abs(item)) (acc - total) + item else (item - total) + acc
      }
      acc <- total
    } else {
      acc <- py_add(acc, item)
    }
  }
  if (is_float(acc) && comp != 0) acc + comp else acc
}

# Stops reading `iterable` at the first item whose truth value is `value`.
any_item_is <- function(iterable, value) {
  it <- py_iter(iterable)
  repeat {
    cell <- py_next_cell(it)
    if (cell$stopped) return(FALSE)
    if (py_bool(cell$value) == value) return(TRUE)
  }
}

py_builtin_all <- function(iterable) !any_item_is(iterable, FALSE)

py_builtin_any <- function(iterable) any_item_is(iterable, TRUE)

py_builtin_min <- function(..., key = NULL, default = NULL) {
  args <- list(...)
  items <- if (length(args) == 1L) py_collect(args[[1L]]) else args
  if (length(items) == 0L) {
    if (!missing(default)) return(default)
    py_raise("ValueError", "min() iterable argument is empty")
  }
  best <- items[[1L]]
  best_k <- if (is.null(key)) best else py_call(key, list(best))
  if (length(items) > 1L) {
    for (i in 2:length(items)) {
      cur <- items[[i]]
      cur_k <- if (is.null(key)) cur else py_call(key, list(cur))
      if (py_lt(cur_k, best_k)) {
        best <- cur
        best_k <- cur_k
      }
    }
  }
  best
}

py_builtin_max <- function(..., key = NULL, default = NULL) {
  args <- list(...)
  items <- if (length(args) == 1L) py_collect(args[[1L]]) else args
  if (length(items) == 0L) {
    if (!missing(default)) return(default)
    py_raise("ValueError", "max() iterable argument is empty")
  }
  best <- items[[1L]]
  best_k <- if (is.null(key)) best else py_call(key, list(best))
  if (length(items) > 1L) {
    for (i in 2:length(items)) {
      cur <- items[[i]]
      cur_k <- if (is.null(key)) cur else py_call(key, list(cur))
      if (py_gt(cur_k, best_k)) {
        best <- cur
        best_k <- cur_k
      }
    }
  }
  best
}

py_builtin_sorted <- function(iterable, key = NULL, reverse = FALSE) {
  items <- py_collect(iterable)
  out <- py_list(items)
  out$sort(key = key, reverse = reverse)
  out
}

py_builtin_map <- function(fn, ...) {
  force(fn)
  iters <- lapply(list(...), py_iter)
  if (length(iters) == 0L) py_raise("TypeError", "map() must have at least two arguments.")
  make_iterator(function() {
    args <- vector("list", length(iters))
    for (i in seq_along(iters)) {
      cell <- py_next_cell(iters[[i]])
      if (cell$stopped) return(list(stopped = TRUE, value = NULL))
      args[i] <- list(cell$value)
    }
    list(stopped = FALSE, value = py_call(fn, args))
  }, "map")
}

py_builtin_filter <- function(fn, iterable) {
  force(fn)
  it <- py_iter(iterable)
  make_iterator(function() {
    repeat {
      cell <- py_next_cell(it)
      if (cell$stopped) return(list(stopped = TRUE, value = NULL))
      if (py_bool(if (is.null(fn)) cell$value else py_call(fn, list(cell$value)))) return(cell)
    }
  }, "filter")
}

py_builtin_ord <- function(c) {
  bytes <- bytes_of(c)
  if (length(bytes) == 1L) return(as.integer(bytes))
  if (!is.character(c) || length(c) != 1L || nchar(c) != 1L) {
    py_raise("TypeError", "ord() expected a character of length 1")
  }
  text_points(c)[[1L]]
}

py_builtin_chr <- function(i) {
  code <- as_bigz_exact(i)
  if (code < 0L || code > 0x10FFFFL) py_raise("ValueError", "chr() arg not in range(0x110000)")
  points_text(as.integer(code))
}

py_builtin_hex <- function(x) {
  z <- as_bigz_exact(x)
  if (z < 0L) paste0("-0x", as.character(-z, b = 16L)) else paste0("0x", as.character(z, b = 16L))
}

py_builtin_oct <- function(x) {
  z <- as_bigz_exact(x)
  if (z < 0L) paste0("-0o", as.character(-z, b = 8L)) else paste0("0o", as.character(z, b = 8L))
}

py_builtin_bin <- function(x) {
  z <- as_bigz_exact(x)
  if (z < 0L) paste0("-0b", as.character(-z, b = 2L)) else paste0("0b", as.character(z, b = 2L))
}

py_builtin_round <- function(number, ndigits = NULL) {
  if (inherits(number, "pyrt_instance")) {
    fn <- special_method(number, "__round__")
    if (!is.null(fn)) return(if (is.null(ndigits)) fn() else fn(ndigits))
  }
  if (!is_num_scalar(number)) {
    py_raise("TypeError", sprintf("type %s doesn't define __round__ method", type_label(number)))
  }
  if (is_int_like(number) || is.logical(number)) {
    n <- py_int(number)
    if (is.null(ndigits) || ndigits >= 0L) return(n)
    return(round_int_half_even(n, -as.integer(ndigits)))
  }
  x <- as.double(number)
  if (is.null(ndigits)) return(py_int(round(x)))
  ndigits <- as.integer(ndigits)
  if (!is.finite(x) || ndigits > 22L) return(x)
  # `sprintf()` rounds the exact binary value; `round()` uses its decimal form.
  if (ndigits >= 0L) return(text_to_double(sprintf(paste0("%.", ndigits, "f"), x)))
  if (x != trunc(x)) {
    # A fraction breaks any tie, so nudge ties away from the even neighbour.
    half <- 5 * 10^(-ndigits - 1)
    if (trunc(abs(x)) %% (2 * half) == half) x <- sign(x) * (trunc(abs(x)) + 1)
  }
  py_builtin_float(round_int_half_even(py_int(x), -ndigits))
}

round_int_half_even <- function(n, places) {
  unit <- gmp::pow.bigz(gmp::as.bigz(10L), places)
  quot <- as_bigz_exact(py_floordiv(n, unit))
  twice_rem <- (as_bigz_exact(n) - quot * unit) * 2L
  round_up <- twice_rem > unit || (twice_rem == unit && quot %% 2L == 1L)
  normalize_py_int((if (round_up) quot + 1L else quot) * unit)
}

py_builtin_print <- function(..., sep = " ", end = "\n", file = NULL, flush = FALSE) {
  strs <- vapply(list(...), py_str, character(1))
  text <- paste0(paste(strs, collapse = if (is.null(sep)) " " else sep), if (is.null(end)) "\n" else end)
  if (is.null(file)) {
    write_stdout(text)
  } else {
    py_getattr(file, "write")(text)
  }
  invisible(py_none())
}

# R cannot write a NUL to its console, and Python writes no surrogates.
console_text <- function(text) {
  if (has_nul(text)) refuse_unsupported("a NUL character in text for the console")
  if (has_held(text)) str_encode(text)
  text
}

# `sys.stdout` can be another object, for example in `redirect_stdout()`.
write_stdout <- function(text) {
  sys <- stdlib_cache$sys
  if (is.null(sys) || identical(sys$stdout, sys$`__stdout__`)) {
    cat(console_text(text))
  } else if (!is.null(sys$stdout)) {
    py_getattr(sys$stdout, "write")(text)
  }
}

not_implemented <- structure(list(), class = "pyrt_not_implemented")

is_not_implemented <- function(x) inherits(x, "pyrt_not_implemented")

py_builtin_type <- function(x, bases, dict) {
  if (missing(bases)) return(py_type(x))
  py_class(x, coerce_items(bases), r_named_list(dict))
}

# Equal values hash equally. Hashes of numbers match CPython; others do not
# (CPython itself randomises the hashes of strings).
py_builtin_hash <- function(x) {
  if (inherits(x, "pyrt_instance")) {
    own_hash <- find_in_mro(cls_field(x$`__class__`, "mro"), "__hash__")
    if (own_hash$found && exists("hash_key", envir = own_hash$owner, inherits = FALSE)) return(own_hash$attr(x))
  }
  hash <- python_hash(x)
  if (!is.null(hash)) return(normalize_py_int(gmp::as.bigz(.Call(ffi_hash_text, hash))))
  key <- hash_key(x)
  h <- 7
  for (cp in utf8ToInt(enc2utf8(key))) h <- (h * 31 + cp) %% 2147483629
  as.integer(h)
}

# Two functions are the same object if their code and their surroundings are.
function_id <- function(fn) {
  env <- environment(fn)
  place <- environmentName(env)
  if (!nzchar(place)) {
    place <- attr(env, "py_id", exact = TRUE)
    if (is.null(place)) attr(env, "py_id") <- place <- next_object_id()
  }
  code <- c(place, attr(fn, "__qualname__", exact = TRUE), deparse(args(fn)), deparse(body(fn)))
  py_builtin_hash(paste(code, collapse = "\n"))
}

py_builtin_id <- function(x) {
  x <- unwrap_cls(x)
  if (is.function(x) && !is.primitive(x)) return(function_id(x))
  if (!is.environment(x)) return(py_builtin_hash(py_repr(x)))
  if (!exists(".id", envir = x, inherits = FALSE)) assign(".id", next_object_id(), envir = x)
  normalize_py_int(gmp::as.bigz(gsub("[^0-9]", "", .subset2(x, ".id"))))
}

py_builtin_vars <- function(x) {
  if (inherits(x, "pyrt_class")) return(py_getattr(x, "__dict__"))
  if (inherits(x, "pyrt_exception")) return(py_getattr(x, "__dict__"))
  if (!inherits(x, "pyrt_instance")) py_raise("TypeError", "vars() argument must have __dict__ attribute")
  if (isTRUE(.subset2(unwrap_cls(.subset2(x, "__class__")), "fixed_attrs"))) {
    py_raise("TypeError", "vars() argument must have __dict__ attribute")
  }
  visible_dict(x)
}

# Attributes that CPython lists for every instance of a class.
object_attributes <- c(
  "__class__", "__delattr__", "__dict__", "__dir__", "__doc__", "__eq__", "__format__", "__ge__",
  "__getattribute__", "__getstate__", "__gt__", "__hash__", "__init__", "__init_subclass__", "__le__",
  "__lt__", "__module__", "__ne__", "__new__", "__reduce__", "__reduce_ex__", "__repr__", "__setattr__",
  "__sizeof__", "__str__", "__subclasshook__", "__weakref__"
)

py_builtin_dir <- function(object) {
  if (inherits(object, "pyrt_package_module")) {
    compute <- get0("__dir__", envir = .subset2(object, ".target"), mode = "function", inherits = FALSE)
    if (!is.null(compute)) return(py_builtin_sorted(compute()))
  }
  if (inherits(object, "pyrt_module")) return(py_builtin_sorted(py_list(as.list(names(object)))))
  is_class <- inherits(object, "pyrt_class")
  if (!is_class && !inherits(object, "pyrt_instance")) {
    refuse_unsupported(sprintf("dir() for '%s' objects", type_label(object)))
  }
  if (!is_class && !is.null(method <- user_method(object, "__dir__"))) return(py_builtin_sorted(method(object)))
  py_builtin_sorted(object_dir(object))
}

# `object.__dir__()`
object_dir <- function(object) {
  is_class <- inherits(object, "pyrt_class")
  if (!is_class && inherits(object, "pyrt_module")) return(py_list(as.list(names(object))))
  env <- unwrap_cls(if (is_class) object else .subset2(object, "__class__"))
  found <- unlist(lapply(.subset2(env, "mro"), function(cls) names(cls_field(cls, "dict"))))
  if (!is_class) found <- c(found, names(.subset2(object, "__dict__")))
  py_list(as.list(unique(c(found[!startsWith(found, ".")], object_attributes))))
}

py_builtin_slice <- function(...) {
  args <- list(...)
  if (length(args) == 1L) py_slice(NULL, args[[1L]]) else do.call(py_slice, args)
}

text_to_complex <- function(text) {
  text <- sub("^\\(\\s*(.*?)\\s*\\)$", "\\1", trimws(text), perl = TRUE)
  real <- text
  imaginary <- "0"
  if (grepl("[jJ]$", text)) {
    text <- substr(text, 1L, nchar(text) - 1L)
    # The sign between the parts is the last one that does not belong to an exponent.
    split <- max(gregexpr("(?<=[^eE])[-+]", text, perl = TRUE)[[1L]], 1L)
    real <- if (split > 1L) substr(text, 1L, split - 1L) else "0"
    imaginary <- substring(text, split)
    if (imaginary %in% c("", "+", "-")) imaginary <- paste0(imaginary, "1")
  }
  parts <- c(read_float(real), read_float(imaginary))
  if (any(is.na(parts) & !is.nan(parts))) py_raise("ValueError", "complex() arg is a malformed string")
  complex(real = parts[[1L]], imaginary = parts[[2L]])
}

py_builtin_complex <- function(real = 0, imag = 0) {
  if (is.character(real)) {
    return(text_to_complex(real))
  }
  part <- function(x) {
    method <- number_method(x, "__complex__")
    if (!is.null(method)) return(method())
    as.complex(if (inherits(x, "pyrt_instance")) py_builtin_float(x) else x)
  }
  a <- part(real)
  if (missing(imag)) return(a)
  b <- part(imag)
  # Not `a + b * 1i`, which would lose the signs of zeros.
  complex(
    real = if (is.complex(imag)) Re(a) - Im(b) else Re(a), imaginary = if (is.complex(real)) Im(a) + Re(b) else Re(b)
  )
}

py_builtin_callable <- function(x) {
  is.function(x) || inherits(x, "pyrt_class") ||
    (inherits(x, "pyrt_instance") && !is.null(call_method_of(x)))
}

#' Retrieve a Python built-in function or exception constructor by name
#'
#' Looks up a Python built-in function (`len`, `range`, `enumerate`, `zip`,
#' `reversed`, `iter`, `next`, `int`, `float`, `bool`, `str`, `repr`, `ascii`,
#' `abs`, `divmod`, `pow`, `min`, `max`, `sum`, `all`, `any`, `sorted`, `list`,
#' `tuple`, `dict`, `set`, `map`, `filter`, `isinstance`, `issubclass`,
#' `getattr`, `setattr`, `hasattr`, `delattr`, `super`, `property`,
#' `staticmethod`, `classmethod`, `ord`, `chr`, `hex`, `oct`, `bin`, `round`,
#' `print`, `callable`) or built-in exception constructor (`ValueError`,
#' `TypeError`, `KeyError`, `IndexError`, `StopIteration`, `RuntimeError`,
#' `ZeroDivisionError`, `AttributeError`, `LookupError`, `AssertionError`,
#' `NotImplementedError`, `OSError`, `Exception`, `BaseException`).
#'
#' @param name Character string naming the Python built-in.
#' @returns A callable R function or `pyrt_class` representing the built-in.
#' @export
#' @examples
#' py_builtin("len")(py_list(list(1L, 2L, 3L)))
#' py_builtin("sum")(py_range(5L))
py_builtin <- function(name) {
  fn <- builtin_value(name)
  # Mark type objects, so `isinstance(x, int)` and `type(x) is int` work.
  if (name %in% builtin_types) attr(fn, "pyrt_type") <- name
  fn
}

builtin_types <- c(
  "int", "float", "bool", "str", "list", "tuple", "dict", "set", "frozenset",
  "bytes", "bytearray", "memoryview", "complex", "range", "slice", "type",
  "property", "staticmethod", "classmethod", "map", "filter", "zip", "enumerate", "reversed"
)

builtin_value <- function(name) {
  switch(name,
    open = py_builtin_open,
    `__import__` = py_builtin_import,
    input = py_builtin_input,
    len = py_len,
    range = py_range,
    enumerate = py_enumerate,
    zip = py_zip,
    reversed = py_reversed,
    iter = py_iter,
    aiter = builtin_aiter,
    anext = builtin_anext,
    `next` = py_next,
    int = py_int,
    float = py_builtin_float,
    bool = py_bool,
    str = py_str,
    repr = py_repr,
    ascii = py_ascii,
    abs = py_abs,
    divmod = py_divmod,
    pow = py_pow,
    min = py_builtin_min,
    max = py_builtin_max,
    sum = py_builtin_sum,
    all = py_builtin_all,
    any = py_builtin_any,
    sorted = py_builtin_sorted,
    list = py_builtin_list,
    tuple = py_builtin_tuple,
    dict = py_builtin_dict,
    set = py_builtin_set,
    map = py_builtin_map,
    filter = py_builtin_filter,
    isinstance = py_isinstance,
    issubclass = py_issubclass,
    getattr = builtin_getattr,
    setattr = builtin_setattr,
    hasattr = builtin_hasattr,
    delattr = builtin_delattr,
    super = py_super,
    property = py_property,
    staticmethod = py_staticmethod,
    classmethod = py_classmethod,
    ord = py_builtin_ord,
    chr = py_builtin_chr,
    hex = py_builtin_hex,
    oct = py_builtin_oct,
    bin = py_builtin_bin,
    round = py_builtin_round,
    print = py_builtin_print,
    callable = py_builtin_callable,
    type = py_builtin_type,
    object = wrap_callable_class(py_object_class),
    hash = py_builtin_hash,
    id = py_builtin_id,
    vars = py_builtin_vars,
    dir = py_builtin_dir,
    format = builtin_format,
    frozenset = py_frozenset,
    bytes = py_builtin_bytes,
    slice = py_builtin_slice,
    complex = py_builtin_complex,
    NotImplemented = not_implemented,
    Ellipsis = py_ellipsis(),
    bytearray = py_builtin_bytearray,
    memoryview = py_builtin_memoryview,
    compile = py_builtin_compile,
    BaseExceptionGroup = ,
    ExceptionGroup = exception_group_class(name),
    IOError = ,
    EnvironmentError = make_builtin_exc_class("OSError"),
    {
      if (name %in% c("BaseException", "Exception", names(py_exc_parents))) {
        return(make_builtin_exc_class(name))
      }
      if (name %in% unsupported_builtins) return(unsupported_name(paste0(name, "()")))
      py_raise("NameError", sprintf("name '%s' is not defined", name))
    }
  )
}

# `globals()` and `locals()` without arguments work at the top level of a module,
# where `pyport` translates them.
unsupported_builtins <- c("eval", "exec", "globals", "locals", "breakpoint", "help")

#' @rdname py_builtin
#' @export
py_builtin_names <- function() {
  c(
    "len", "range", "enumerate", "zip", "reversed", "iter", "next", "aiter", "anext",
    "bytearray", "memoryview", "open", "input", "compile", "__import__", "BaseExceptionGroup", "ExceptionGroup",
    "int", "float", "bool", "str", "repr", "ascii", "abs", "divmod", "pow",
    "min", "max", "sum", "all", "any", "sorted", "list", "tuple", "dict", "set",
    "map", "filter", "isinstance", "issubclass", "getattr", "setattr",
    "hasattr", "delattr", "super", "property", "staticmethod", "classmethod",
    "ord", "chr", "hex", "oct", "bin", "round", "print", "callable",
    "type", "object", "hash", "id", "vars", "format", "frozenset", "bytes",
    "slice", "complex", "NotImplemented", "Ellipsis", "dir",
    "BaseException", "Exception", "IOError", "EnvironmentError", names(py_exc_parents)
  )
}

#' Runtime helpers for transpiled `*args`/`**kwargs`, `assert`, and signals
#'
#' `py_split_varargs()` partitions an R `list(...)` into a `py_tuple` of extra
#' positional arguments (`$args`) and a `py_dict` of extra keyword arguments
#' (`$kwargs`), raising `TypeError` when unexpected positional or keyword
#' arguments are passed. `py_return_signal()`, `py_continue_signal()`,
#' `is_py_return()`, `is_py_continue()`, and `is_py_break()` propagate
#' `return`/`break`/`continue` out of `py_try()` and `py_with()` closures.
#' `py_assert()` raises `AssertionError` when `test` is falsy under `py_bool()`.
#'
#' @param dots R `list(...)` collected from a function's `...` parameter.
#' @param vararg Logical; whether the Python function accepts `*args`.
#' @param kwarg Logical; whether the Python function accepts `**kwargs`.
#' @param value Return value wrapped in `py_return_signal()`.
#' @param x Object tested by `is_py_return()`, `is_py_continue()`, or
#'   `is_py_break()`.
#' @param test Condition tested by `py_assert()`.
#' @param msg Optional message evaluated and passed to `AssertionError` if
#'   `test` is falsy.
#' @returns `py_split_varargs()` returns `list(args = py_tuple, kwargs = py_dict)`.
#' @export
py_split_varargs <- function(dots, vararg = TRUE, kwarg = TRUE) {
  nms <- names(dots)
  if (!is.null(nms)) names(dots) <- nms <- sub(paste0("^", exact_name_prefix), "", nms)
  if (is.null(nms)) {
    is_kw <- rep(FALSE, length(dots))
  } else {
    is_kw <- nzchar(nms)
  }
  pos_items <- unname(dots[!is_kw])
  kw_items <- dots[is_kw]
  if ((!vararg && length(pos_items) > 0L) || (!kwarg && length(kw_items) > 0L)) {
    raise_call_error(sys.function(sys.parent()), supplied_names(sys.call(-1L), parent.frame(2L)))
  }
  if (!vararg && length(pos_items) > 0L) {
    py_raise("TypeError", "function received unexpected positional arguments")
  }
  if (!kwarg && length(kw_items) > 0L) {
    bad <- names(kw_items)[[1L]]
    py_raise("TypeError", sprintf("got an unexpected keyword argument '%s'", bad))
  }
  kw_dict <- py_dict()
  if (length(kw_items) > 0L) {
    kw_names <- names(kw_items)
    for (i in seq_along(kw_items)) {
      kw_dict$set(kw_names[[i]], kw_items[[i]])
    }
  }
  list(
    args = py_tuple(pos_items),
    kwargs = kw_dict
  )
}

#' @rdname py_split_varargs
#' @export
py_return_signal <- function(value = py_none()) {
  structure(list(value = value), class = "pyrt_return")
}

#' @rdname py_split_varargs
#' @export
is_py_return <- function(x) {
  inherits(x, "pyrt_return")
}

cont_tok <- structure(list(), class = "pyrt_continue")

#' @rdname py_split_varargs
#' @export
py_continue_signal <- function() cont_tok

#' @rdname py_split_varargs
#' @export
is_py_continue <- function(x) {
  inherits(x, "pyrt_continue")
}

#' @rdname py_split_varargs
#' @export
is_py_break <- function(x) {
  inherits(x, "pyrt_break")
}

#' @rdname py_split_varargs
#' @export
py_assert <- function(test, msg = NULL) {
  if (!py_bool(test)) {
    py_raise("AssertionError", if (is.null(msg)) "" else py_str(msg))
  }
  invisible(py_none())
}

# Names of attributes can be objects of classes derived from `str`.
attribute_name <- function(name) {
  if (is.character(name)) return(name)
  if (!py_isinstance(name, py_builtin("str"))) {
    py_raise("TypeError", sprintf("attribute name must be string, not '%s'", type_label(name)))
  }
  data_of(name)
}

# Named functions, so that `f is getattr` holds.
builtin_getattr <- function(obj, name, default = missing_sentinel) py_getattr(obj, attribute_name(name), default)

builtin_setattr <- function(obj, name, value) {
  py_setattr(obj, attribute_name(name), value)
  NULL
}

builtin_hasattr <- function(obj, name) py_hasattr(obj, attribute_name(name))

builtin_delattr <- function(obj, name) {
  py_delattr(obj, attribute_name(name))
  NULL
}

builtin_format <- function(value, format_spec = "") py_format(value, format_spec)
