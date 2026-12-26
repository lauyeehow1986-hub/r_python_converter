# `copy`, and the methods of `object` that take an object apart to copy it.

# `object.__getstate__()`
object_state <- function(self) {
  if (!inherits(self, "pyrt_instance")) return(NULL)
  cls <- unwrap_cls(.subset2(self, "__class__"))
  slots <- intersect(.subset2(cls, "slots"), instance_attr_names(self))
  state <- if (!isTRUE(.subset2(cls, "fixed_attrs"))) visible_dict(self)
  if (length(state$.keys) == 0L) state <- NULL
  if (length(slots) == 0L) return(state)
  py_tuple(list(state, named_list_dict(mget(slots, envir = .subset2(self, "__dict__")))))
}

# `object.__reduce_ex__()` for protocol 2 and later, which gives the parts that
# `copy` and `pickle` build an object from.
object_reduce <- function(self) {
  parts <- builtin_reduce(self)
  if (!is.null(parts)) return(py_tuple(parts))
  own <- py_getattr_default(self, "__getnewargs__", NULL)
  args <- if (!is.null(own)) {
    py_collect(own())
  } else if (instance_of_any(self, immutable_types)) {
    list(data_of(self))
  }
  is_list <- py_builtin("isinstance")(self, py_builtin("list")) || inherits(self, "pyrt_deque")
  is_dict <- py_builtin("isinstance")(self, py_builtin("dict"))
  py_tuple(list(
    py_getattr(py_stdlib("copyreg"), "__newobj__"),
    py_tuple(c(list(py_type(self)), args)),
    py_getattr(self, "__getstate__")(),
    if (is_list) py_iter(self),
    if (is_dict) py_iter(py_getattr(self, "items")())
  ))
}

# The parts of the types that have a `__reduce__()` of their own, or `NULL`.
builtin_reduce <- function(self) {
  is_a <- function(...) instance_of_any(self, c(...))
  type <- py_type(self)
  data <- data_of(self)
  state <- function() {
    if (inherits(self, "pyrt_instance")) return(py_getattr(self, "__getstate__")())
    attrs <- if (inherits(self, "pyrt_exception")) self$attrs
    if (length(attrs) > 0L && length(names <- exception_attr_names(attrs)) > 0L) {
      named_list_dict(mget(names, envir = attrs))
    }
  }
  given <- function(value) if (!is_py_none(value)) list(value)
  if (is_a("set", "frozenset")) return(list(type, py_tuple(list(py_list(py_collect(data)))), state()))
  if (is_a("bytearray")) return(list(type, py_tuple(list(bytes_of(data))), state()))
  if (is_a("BaseException")) return(list(type, py_getattr(self, "args"), state()))
  if (inherits(data, "pyrt_deque")) {
    limit <- given(data$maxlen)
    return(list(type, py_tuple(if (!is.null(limit)) c(list(py_tuple(list())), limit)), state(), py_iter(self)))
  }
  if (inherits(data, "pyrt_defaultdict")) {
    return(list(type, py_tuple(given(data$default_factory)), NULL, NULL, py_iter(py_getattr(self, "items")())))
  }
  if (inherits(self, "pyrt_namedtuple")) return(list(type, py_tuple(unname(self$items))))
  if (inherits(self, "pyrt_slice")) {
    return(list(type, py_tuple(lapply(c("start", "stop", "step"), function(name) py_getattr(self, name)))))
  }
  NULL
}

unpicklable_types <- c("pyrt_generator", "pyrt_coroutine", "pyrt_async_generator", "pyrt_module")

# What `__reduce__()` gives for a value that is no instance of a Python class:
# its parts, the name of a global, or `NULL`.
plain_reduce <- function(x) {
  if (is_py_ellipsis(x)) return("Ellipsis")
  if (is_not_implemented(x)) return("NotImplemented")
  if (inherits(x, "pyrt_slice")) return(object_reduce(x))
  if (inherits(x, "pyrt_range")) return(py_tuple(list(type_object("range"), py_tuple(list(x$start, x$stop, x$step)))))
  if (inherits(x, "pyrt_re_Pattern")) {
    return(py_tuple(list(
      py_getattr(py_stdlib("re"), "_compile"), py_tuple(list(py_getattr(x, "pattern"), py_getattr(x, "flags")))
    )))
  }
  if (inherits(x, c("pyrt_deque", "pyrt_defaultdict", "pyrt_exception"))) return(object_reduce(x))
  if (inherits(x, "pyrt_Counter")) {
    return(py_tuple(list(py_type(x), py_tuple(list(py_builtin("dict")(x))))))
  }
  if (inherits(x, "pyrt_OrderedDict")) {
    return(py_tuple(list(py_type(x), py_tuple(list()), NULL, NULL, py_iter(x$items()))))
  }
  if (is.function(x) && is.null(builtin_type_name(x)) && is_builtin_function(x)) return(builtin_function_name(x))
  NULL
}

instance_of_any <- function(x, types) {
  any(vapply(types, function(type) py_builtin("isinstance")(x, py_builtin(type)), logical(1)))
}

copy_hooks <- c("__reduce_ex__", "__reduce__", "__getstate__", "__setstate__", "__getnewargs__", "__getnewargs_ex__")

# Whether the class of `x` says itself how its objects are copied.
has_copy_hooks <- function(x) {
  mro <- cls_field(x$`__class__`, "mro")
  any(vapply(mro, function(cls) {
    !isTRUE(get0("builtin", envir = cls, inherits = FALSE)) && any(copy_hooks %in% names(.subset2(cls, "dict")))
  }, logical(1)))
}

build_copy_module <- function() {
  error_class <- py_class("Error", list(make_builtin_exc_class("Exception")))
  assign("module", "copy", envir = unwrap_cls(error_class))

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
  # The parts of `x` if its class describes them, or `NULL`.
  reduced <- function(x) {
    registered <- if (is_converted_stdlib("copyreg")) py_getattr(py_stdlib("copyreg"), "dispatch_table")
    reducer <- if (length(registered$.keys) > 0L) registered$get(py_type(x), NULL)
    if (!is.null(reducer)) return(py_callable(reducer)(x))
    if (has_copy_hooks(x) || instance_of_any(x, "BaseException")) py_getattr(x, "__reduce_ex__")(4L)
  }
  # Builds an object from its parts. `convert` copies what the parts contain.
  rebuild <- function(x, parts, convert, remember = function(value) value) {
    if (is.character(parts)) return(x)
    parts <- py_collect(parts)
    length(parts) <- 5L
    args <- if (length(py_collect(parts[[2L]])) > 0L) lapply(py_collect(parts[[2L]]), convert) else list()
    out <- remember(do.call(py_callable(parts[[1L]]), args, quote = TRUE))
    if (!is.null(parts[[3L]])) {
      state <- convert(parts[[3L]])
      set_state <- py_getattr_default(out, "__setstate__", NULL)
      if (!is.null(set_state)) {
        set_state(state)
      } else {
        states <- if (inherits(state, "pyrt_tuple") && length(state$items) == 2L) state$items else list(state)
        for (state in states) {
          if (is.null(state)) next
          for (i in seq_along(state$.keys)) py_setattr(out, state$.keys[[i]], state$.vals[[i]])
        }
      }
    }
    if (!is.null(parts[[4L]])) for (item in py_collect(parts[[4L]])) py_getattr(out, "append")(convert(item))
    if (!is.null(parts[[5L]])) {
      for (pair in py_collect(parts[[5L]])) {
        pair <- py_collect(pair)
        py_setitem(out, convert(pair[[1L]]), convert(pair[[2L]]))
      }
    }
    out
  }

  copy_fn <- function(x) {
    if (inherits(x, "pyrt_exception") && !is.null(x$instance)) x <- x$instance
    if (inherits(x, "pyrt_instance")) {
      own <- special_method(x, "__copy__")
      if (!is.null(own)) return(own())
      parts <- reduced(x)
      if (!is.null(parts)) return(rebuild(x, parts, identity))
      return(copy_attrs(x, copy_instance(x, copy_fn), identity))
    }
    if (is_mutable(x) && !is.null(x$copy)) x$copy() else x
  }

  deepcopy_fn <- function(x, memo = NULL) {
    if (is.null(memo)) memo <- py_dict()
    copy_items <- function(items) lapply(items, recurse)
    remember <- function(x, value) {
      memo$set(py_builtin_id(x), value)
      value
    }
    recurse <- function(x) {
      if (inherits(x, "pyrt_exception") && !is.null(x$instance)) x <- x$instance
      is_instance <- inherits(x, "pyrt_instance")
      if (!is_instance && !inherits(x, "pyrt_container")) return(x)
      if (is.environment(x)) {
        done <- memo$get(py_builtin_id(x), missing_sentinel_import)
        if (!identical(done, missing_sentinel_import)) return(done)
      }
      if (is_instance) {
        own <- py_getattr_default(x, "__deepcopy__", NULL)
        if (!is.null(own)) return(remember(x, own(memo)))
        parts <- reduced(x)
        if (!is.null(parts)) return(rebuild(x, parts, recurse, function(value) remember(x, value)))
        return(copy_attrs(x, remember(x, copy_instance(x, recurse)), recurse))
      }
      if (inherits(x, "pyrt_tuple")) {
        items <- copy_items(x$items)
        # CPython returns the tuple itself when nothing in it had to be copied.
        if (all(as.logical(Map(identical, items, x$items)))) return(x)
        if (inherits(x, "pyrt_namedtuple")) return(attr(x, "nt_make", exact = TRUE)(items))
        return(py_tuple(items))
      }
      if (inherits(x, "pyrt_frozenset")) return(py_frozenset(py_list(copy_items(set_elements(x)))))
      if (is_memoryview(x)) py_raise("TypeError", "cannot pickle 'memoryview' object")
      if (is_bytearray(x)) return(remember(x, x$copy()))
      # Register the empty copy first, so an object that contains itself ends.
      out <- remember(x, x$copy())
      if (inherits(x, "pyrt_dict")) {
        out$clear()
        for (i in seq_along(x$.keys)) out$set(recurse(x$.keys[[i]]), recurse(x$.vals[[i]]))
      } else if (inherits(x, "pyrt_set")) {
        items <- set_elements(x)
        out$clear()
        for (item in items) out$add(recurse(item))
      } else {
        items <- copy_items(x$.items)
        out$.items <- items
      }
      out
    }
    recurse(x)
  }

  replace_fn <- function(.obj, ...) {
    own <- py_getattr_default(.obj, "__replace__", NULL)
    if (!is.null(own)) return(own(...))
    if (inherits(.obj, "pyrt_namedtuple")) return(py_getattr(.obj, "_replace")(...))
    dataclasses <- py_stdlib("dataclasses")
    if (dataclasses$is_dataclass(.obj)) return(dataclasses$replace(.obj, ...))
    datetime <- py_stdlib("datetime")
    kinds <- list(datetime$date, datetime$time)
    if (py_builtin("isinstance")(.obj, py_tuple(kinds))) return(py_getattr(.obj, "replace")(...))
    py_raise("TypeError", sprintf("replace() does not support %s objects", type_label(.obj)))
  }

  make_mod_env(
    copy = copy_fn, deepcopy = deepcopy_fn, replace = replace_fn, Error = error_class, error = error_class,
    `_reconstruct` = function(x, memo, func, args, ...) {
      rest <- list(...)
      copies <- if (is.null(memo)) identity else function(part) deepcopy_fn(part, memo)
      rebuild(x, py_tuple(c(list(func, args), rest[names(rest) == "" | is.null(names(rest))])), copies)
    }
  )
}
