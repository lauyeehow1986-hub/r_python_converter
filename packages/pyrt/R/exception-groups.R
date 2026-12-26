# `BaseExceptionGroup` and `ExceptionGroup`, made on first use.

exception_group_class <- function(name) {
  if (is.null(exc_class_cache[[name]])) {
    base <- py_class("BaseExceptionGroup", list(make_builtin_exc_class("BaseException")), exception_group_dict())
    exc_class_cache$BaseExceptionGroup <- unwrap_cls(base)
    exc_class_cache$ExceptionGroup <- unwrap_cls(
      py_class("ExceptionGroup", list(base, make_builtin_exc_class("Exception")), list())
    )
  }
  wrap_callable_class(exc_class_cache[[name]])
}

is_exception_group <- function(x) py_isinstance(x, exception_group_class("BaseExceptionGroup"))

# The group's exceptions for which `keep` is true and those for which it is not,
# each as a group of the same shape or `None`.
split_group <- function(group, keep) {
  if (keep(group)) return(list(group, NULL))
  sides <- list(list(), list())
  for (member in py_collect(py_getattr(group, "exceptions"))) {
    halves <- if (is_exception_group(member)) {
      split_group(member, keep)
    } else if (keep(member)) {
      list(member, NULL)
    } else {
      list(NULL, member)
    }
    for (i in 1:2) if (!is.null(halves[[i]])) sides[[i]] <- c(sides[[i]], list(halves[[i]]))
  }
  lapply(sides, function(members) {
    if (length(members) == 0L) return(NULL)
    out <- py_getattr(group, "derive")(py_list(members))
    for (name in c("__cause__", "__context__")) {
      assign(name, py_getattr_default(group, name, NULL), envir = .subset2(out, "__dict__"))
    }
    out
  })
}

# The exceptions in a group and in the groups inside of it, as a list.
group_leaves <- function(x) {
  if (!is_exception_group(x)) return(list(x))
  unlist(lapply(py_collect(py_getattr(x, "exceptions")), group_leaves), recursive = FALSE)
}

exception_group_dict <- function() {
  is_a <- function(x, type) py_isinstance(x, make_builtin_exc_class(type))
  make <- function(cls, ...) {
    parts <- list(...)
    fail <- function(kind, message, ...) py_raise(kind, sprintf(message, ...))
    if (length(parts) != 2L) fail("TypeError", "BaseExceptionGroup.__new__() takes exactly 2 arguments (%d given)", length(parts))
    if (!is.character(data_of(parts[[1L]]))) {
      fail("TypeError", "BaseExceptionGroup.__new__() argument 1 must be str, not %s", type_label(parts[[1L]]))
    }
    if (!inherits(data_of(parts[[2L]]), c("pyrt_list", "pyrt_tuple"))) {
      fail("TypeError", "second argument (exceptions) must be a sequence")
    }
    members <- py_collect(parts[[2L]])
    if (length(members) == 0L) fail("ValueError", "second argument (exceptions) must be a non-empty sequence")
    valid <- vapply(members, function(x) !inherits(x, "pyrt_class") && is_a(x, "BaseException"), logical(1))
    if (!all(valid)) fail("ValueError", "Item %d of second argument (exceptions) is not an exception", which(!valid)[[1L]] - 1L)
    all_plain <- all(vapply(members, is_a, logical(1), type = "Exception"))
    env <- unwrap_cls(cls)
    if (same_class(env, exc_class_cache$BaseExceptionGroup)) {
      if (all_plain) env <- exc_class_cache$ExceptionGroup
    } else if (!all_plain && "Exception" %in% .subset2(env, "mro_names")) {
      is_own <- !same_class(env, exc_class_cache$ExceptionGroup)
      fail("TypeError", "Cannot nest BaseExceptions in %s", if (is_own) py_repr(cls) else "an ExceptionGroup")
    }
    out <- new_instance(env)
    assign("message", parts[[1L]], envir = .subset2(out, "__dict__"))
    assign("exceptions", py_tuple(members), envir = .subset2(out, "__dict__"))
    out
  }
  matcher <- function(condition) {
    is_type <- inherits(condition, c("pyrt_class", "pyrt_tuple"))
    function(x) if (is_type) py_isinstance(x, condition) else py_bool(condition(x))
  }
  list(
    `__new__` = make,
    `__str__` = function(self) {
      n <- py_len(py_getattr(self, "exceptions"))
      sprintf("%s (%d sub-exception%s)", py_getattr(self, "message"), n, if (n == 1L) "" else "s")
    },
    derive = function(self, excs) exception_group_class("BaseExceptionGroup")(py_getattr(self, "message"), excs),
    split = function(self, condition) py_tuple(split_group(self, matcher(condition))),
    subgroup = function(self, condition) split_group(self, matcher(condition))[[1L]]
  )
}
