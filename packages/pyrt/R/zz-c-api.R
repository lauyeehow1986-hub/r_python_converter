# Support for converted C extensions.
#
# A generated package has a copy of the file `pyport_python.c`, which implements
# the C API of Python. It calls the functions in `c_api`. An error in them
# comes back as a value, because the C code can catch it.

c_error <- function(e) structure(list(as_py_exception(e)), class = "pyrt_c_error")

#' Load a module written in C
#'
#' Generated packages call `py_c_module()` in the code of a module that was a C
#' extension. It runs the function that initialises the module, which adds
#' functions and constants to the module.
#'
#' @param env Environment of the module.
#' @param init Function that initialises the module. Its arguments are the module
#'   and the functions of `pyrt` that the C code uses.
#' @param call Function that calls a C function. Its arguments are a pointer to the
#'   function, the module, a list of arguments and their names.
#' @returns `NULL`, invisibly.
#' @examples
#' modules <- py_modules(environment())
#' py_module(modules, "_answer", {
#'   py_c_module(
#'     environment(),
#'     init = function(module, api) api$func(module, "answer", function() 42L, "The answer."),
#'     call = function(fn, module, args, names) fn()
#'   )
#' })
#' py_import_module(modules, "_answer")$answer()
#' @export
py_c_module <- function(env, init, call) {
  name <- get("__name__", envir = env, inherits = FALSE)
  module <- sys_modules()$getitem(name)
  assign(".py_c_call", call, envir = env)
  raise_c_error(init(module, c_api))
  invisible(NULL)
}

raise_c_error <- function(value) {
  if (inherits(value, "pyrt_c_error")) py_raise(value[[1L]])
  value
}

# The R function for a function of a C module.
c_function <- function(module, name, pointer, doc) {
  env <- .subset2(module, ".target")
  call <- get(".py_c_call", envir = env, inherits = FALSE)
  force(pointer)
  fn <- function(...) raise_c_error(call(pointer, module, list(...), ...names()))
  attr(fn, "__name__") <- name
  attr(fn, "__qualname__") <- name
  attr(fn, "__doc__") <- doc
  attr(fn, "__module__") <- get("__name__", envir = env, inherits = FALSE)
  attr(fn, "py_c_function") <- c(attr(fn, "__module__", exact = TRUE), name)
  assign(name, fn, envir = env)
  invisible(NULL)
}

two_32 <- 4294967296

# An integer as `c(negative, over 64 bits, two halves of the size, two halves of
# the last 64 bits)`.
c_int_parts <- function(x, strict = FALSE) {
  value <- data_of(x)
  if (strict && !py_isinstance(value, "int")) py_raise("TypeError", "an integer is required")
  value <- gmp::as.bigz(index_value(value))
  size <- abs(value)
  word <- gmp::as.bigz(2L)^64L
  last <- value %% word
  over <- size >= word
  if (over) size <- gmp::as.bigz(0L)
  half <- gmp::as.bigz(two_32)
  as.double(c(
    value < 0L, over, as.double(size %/% half), as.double(size %% half), as.double(last %/% half), as.double(last %% half)
  ))
}

c_int <- function(negative, high, low) {
  value <- gmp::as.bigz(high) * gmp::as.bigz(two_32) + gmp::as.bigz(low)
  normalize_py_int(if (negative) -value else value)
}

c_binary <- list(
  add = py_add, subtract = py_sub, multiply = py_mul, matmul = py_matmul, divide = py_truediv, floordiv = py_floordiv,
  remainder = py_mod, divmod = py_divmod, and = py_bitand, or = py_bitor, xor = py_bitxor, lshift = py_lshift,
  rshift = py_rshift, lt = py_lt, le = py_le, eq = py_eq, ne = py_ne, gt = py_gt, ge = py_ge
)

c_method <- function(x, name, ...) py_call(py_getattr(x, name), list(...))

c_api <- list(
  func = c_function,
  type = py_type,
  builtin = function(name) py_builtin(name),
  is = function(x, name) isTRUE(py_isinstance(x, py_builtin(name))),
  data = data_of,
  type_name = function(x) type_label(x),
  class_name = function(x) py_getattr(x, "__name__"),
  full_name = function(x, colon) {
    module <- py_getattr(x, "__module__")
    name <- py_getattr(x, "__qualname__")
    if (module %in% c("builtins", "__main__")) name else paste0(module, if (colon) ":" else ".", name)
  },
  int_parts = c_int_parts,
  int = c_int,
  int_value = function(x, base = 10L) py_builtin("int")(x, base),
  as_int = function(x) py_builtin("int")(x),
  as_float = function(x) py_builtin("float")(x),
  index = function(x) index_value(data_of(x)),
  float = function(x) {
    if (is.character(data_of(x)) || !is.null(bytes_of(x))) {
      py_raise("TypeError", sprintf("must be real number, not %s", type_label(x)))
    }
    as.double(real_number(x))
  },
  complex = function(x) as.complex(data_of(py_builtin("complex")(x))),
  binary = function(name, x, y) c_binary[[name]](x, y),
  negative = py_neg,
  positive = py_pos,
  absolute = py_abs,
  invert = py_invert,
  power = function(x, y, modulo) if (is.null(modulo)) py_pow(x, y) else py_builtin("pow")(x, y, modulo),
  truth = function(x) isTRUE(py_bool(x)),
  is_index = function(x) py_isinstance(x, "int") || py_hasattr(x, "__index__"),
  is_number = function(x) {
    py_isinstance(x, "int") || py_isinstance(x, "float") || py_isinstance(x, "complex") ||
      py_hasattr(x, "__index__") || py_hasattr(x, "__float__")
  },
  list = function(items) py_list(items),
  tuple = function(items) py_tuple(items),
  dict = function() py_dict(),
  set = function(x) if (is.null(x)) py_set() else py_builtin("set")(x),
  frozenset = function(x) if (is.null(x)) py_builtin("frozenset")() else py_builtin("frozenset")(x),
  collect = function(x) py_collect(x),
  method = c_method,
  dict_get = function(dict, key) {
    value <- data_of(dict)$get(key, missing_sentinel)
    if (!inherits(value, "pyrt_missing")) list(value)
  },
  dict_set = function(dict, key, value) {
    py_setitem(data_of(dict), key, value)
    NULL
  },
  dict_del = function(dict, key) {
    data_of(dict)$delitem(key)
    NULL
  },
  dict_part = function(dict, name) {
    py_list(switch(name, keys = , values = py_collect(c_method(dict, name)), items = py_collect(c_method(dict, name))))
  },
  contains = function(x, item) isTRUE(py_in(item, x)),
  len = function(x) py_len(x),
  is_sequence = function(x) {
    if (inherits(data_of(x), c("pyrt_dict", "pyrt_set", "pyrt_frozenset"))) return(FALSE)
    is.character(x) || !is.null(bytes_of(x)) || py_hasattr(x, "__getitem__")
  },
  is_mapping = function(x) is.character(x) || !is.null(bytes_of(x)) || py_hasattr(x, "__getitem__"),
  getitem = function(x, key) py_getitem(x, key),
  setitem = function(x, key, value) {
    py_setitem(x, key, value)
    NULL
  },
  delitem = function(x, key) {
    py_delitem(x, key)
    NULL
  },
  slice = function(x, start, stop) py_getitem(x, py_slice(start, stop)),
  getattr = function(x, name) py_getattr(x, name),
  setattr = function(x, name, value) {
    py_setattr(x, name, value)
    NULL
  },
  delattr = function(x, name) {
    py_delattr(x, name)
    NULL
  },
  isinstance = function(x, type) isTRUE(py_isinstance(x, type)),
  issubclass = function(x, type) isTRUE(py_issubclass(x, type)),
  callable = function(x) isTRUE(py_builtin_callable(x)),
  call = function(fn, args, kwargs) {
    named <- if (is.null(kwargs)) list() else {
      kwargs <- data_of(kwargs)
      stats::setNames(kwargs$.vals, vapply(kwargs$.keys, as.character, character(1)))
    }
    with_call_errors(py_call(fn, args, named))
  },
  kwargs = function(names, values) {
    out <- py_dict()
    for (i in seq_along(names)) out$set(names[[i]], values[[i]])
    out
  },
  iter = function(x) py_iter(x),
  is_iter = function(x) py_hasattr(x, "__next__"),
  `next` = function(x) {
    cell <- py_next_cell(x)
    if (!isTRUE(cell$stopped)) list(cell$value)
  },
  import = function(name) dynamic_import(name),
  repr = function(x) py_repr(x),
  str = function(x) py_str(x),
  ascii = function(x) py_ascii(x),
  format = function(x, spec) py_builtin("format")(x, if (is.null(spec)) "" else spec),
  dir = function(x) py_builtin("dir")(x),
  hash = function(x) c_int_parts(py_builtin("hash")(x)),
  bytes = function(x) need_bytes_like(py_builtin("bytes")(x)),
  buffer = function(x) need_bytes_like(x),
  is_buffer = function(x) !is.null(bytes_of(x)),
  is_readonly = function(x) {
    need_bytes_like(x)
    x <- data_of(x)
    if (inherits(x, "pyrt_memoryview")) isTRUE(py_getattr(x, "readonly")) else is.raw(x)
  },
  set_bytes = function(x, bytes) {
    x <- data_of(x)
    if (inherits(x, "pyrt_bytearray")) x$.bytes <- bytes else py_setitem(x, py_slice(NULL, NULL), bytes)
    NULL
  },
  decode = function(x, encoding, errors) bytes_decode(x, encoding, errors),
  encode = function(x, encoding, errors) str_encode(data_of(x), encoding, errors),
  character = function(point) points_text(point),
  # The exception that `PyErr_SetObject()` sets.
  error = function(type, value) {
    if (inherits(py_exc_value(value), "pyrt_instance") || inherits(value, "condition")) {
      if (isTRUE(py_isinstance(value, type))) return(as_raisable(value))
    }
    args <- if (is.null(value)) list() else if (inherits(value, "pyrt_tuple")) value$items else list(value)
    do.call(as_raisable, c(list(type), args), quote = TRUE)
  },
  error_value = py_exc_value,
  raisable = function(x) as_raisable(x),
  error_type = function(x) py_type(py_exc_value(x)),
  error_matches = function(x, type) isTRUE(py_isinstance_exc(x, type)),
  exception_class = function(name, base, dict, doc) {
    parts <- regmatches(name, regexec("^(.*)[.]([^.]*)$", name))[[1L]]
    if (length(parts) == 0L) py_raise("SystemError", "PyErr_NewException: name must be module.class")
    body <- if (is.null(dict)) list() else stats::setNames(dict$.vals, vapply(dict$.keys, as.character, character(1)))
    if (is.null(body[["__module__"]])) body[["__module__"]] <- parts[[2L]]
    if (!is.null(doc)) body[["__doc__"]] <- doc
    bases <- if (inherits(base, "pyrt_tuple")) base$items else list(if (is.null(base)) py_builtin("Exception") else base)
    py_class(parts[[3L]], bases, body)
  },
  warn = function(category, message, level) {
    py_stdlib("warnings")$warn(message, category, level)
    NULL
  }
)

# The functions return errors as values, and run in this environment.
c_api <- list2env(lapply(c_api, function(fn) {
  force(fn)
  function(...) tryCatch(fn(...), error = c_error)
}), parent = topenv())
