# `_weakref`, `atexit`, `gc` and `_collections_abc`.
#
# R finds out that an object is no longer in use only when it collects garbage,
# so weak references die at the next `gc.collect()` and not at once.

# The environment that identifies an object of a class, or `NULL`.
weak_target <- function(x) {
  x <- unwrap_cls(x)
  if (is_bound_method(x)) {
    # The environment lives as long as the function, which it can lead back to.
    key <- environment(x)
    assign(".method", x, envir = key)
    return(key)
  }
  if (!is.environment(x)) return(NULL)
  if (inherits(x, c("pyrt_instance", "pyrt_class", "pyrt_set", "pyrt_deque", "pyrt_generator", "pyrt_coroutine", "pyrt_async_generator", "pyrt_module"))) x
}

weak_key <- function(weak) .Call(ffi_weakref_key, weak)

# The references to `target` that are still in use themselves.
live_refs <- function(target) {
  held <- get0(".weakrefs", envir = target, inherits = FALSE)
  Filter(Negate(is.null), lapply(held, weak_key))
}

weak_ref_class <- function() {
  strong_kinds <- function(ob) is.function(ob) && !inherits(ob, "pyrt_class") && !is_bound_method(ob)
  referent <- function(self) {
    st <- .subset2(self, ".weak")
    if (!is.null(st$strong)) return(st$strong)
    target <- weak_key(st$key)
    if (inherits(target, "pyrt_class")) return(wrap_callable_class(target))
    if (is.environment(target) && !is.object(target)) target$.method else target
  }
  callback_runner <- function(self) {
    # The callback must not run, and must not keep `self`, once `self` is gone.
    own <- .Call(ffi_weakref_new, self, NULL)
    function(target) {
      self <- weak_key(own)
      if (is.null(self)) return()
      st <- .subset2(self, ".weak")
      callback <- st$callback
      st$callback <- NULL
      if (is.null(callback)) return()
      tryCatch(py_callable(callback)(self), error = function(e) {
        message("Exception ignored while calling weakref callback: ", conditionMessage(e))
      })
    }
  }
  cls <- NULL
  make <- function(.cls, ob, callback = NULL, ...) {
    is_strong <- strong_kinds(ob)
    target <- if (!is_strong) weak_target(ob)
    if (!is_strong && is.null(target)) {
      py_raise("TypeError", sprintf("cannot create weak reference to '%s' object", type_label(ob)))
    }
    exact <- identical(unwrap_cls(.cls), unwrap_cls(cls))
    if (!is_strong && exact && is.null(callback)) {
      for (known in live_refs(target)) {
        if (is.null(.subset2(known, ".weak")$callback) && identical(known$`__class__`, unwrap_cls(cls))) return(known)
      }
    }
    self <- new_instance(unwrap_cls(.cls))
    st <- new.env(parent = emptyenv())
    st$callback <- callback
    assign(".weak", st, envir = self)
    if (is_strong) {
      st$strong <- ob
      return(self)
    }
    # Finalizers run in no set order, so the key goes with the first of them.
    st$key <- .Call(ffi_weakref_new, target, if (!is.null(callback)) callback_runner(self))
    own <- list(.Call(ffi_weakref_new, self, NULL))
    held <- Filter(function(weak) !is.null(weak_key(weak)), get0(".weakrefs", envir = target, inherits = FALSE))
    if (!environmentIsLocked(target)) assign(".weakrefs", c(held, own), envir = target)
    self
  }
  cls <- py_class("ReferenceType", list(), list(
    `__new__` = make,
    `__init__` = function(self, ...) py_none(),
    `__call__` = referent,
    `__eq__` = function(self, other) {
      if (!inherits(other, "pyrt_instance") || is.null(get0(".weak", envir = other, inherits = FALSE))) return(not_implemented)
      a <- referent(self)
      b <- referent(other)
      if (is.null(a) || is.null(b)) identical(self, other) else py_eq(a, b)
    },
    `__hash__` = function(self) {
      st <- .subset2(self, ".weak")
      if (is.null(st$hash)) {
        ob <- referent(self)
        if (is.null(ob)) py_raise("TypeError", "weak object has gone away")
        st$hash <- py_builtin_hash(ob)
      }
      st$hash
    },
    `__repr__` = function(self) {
      ob <- referent(self)
      if (is.null(ob)) return("<weakref; dead>")
      sprintf("<weakref; to '%s'>", type_label(ob))
    },
    `__callback__` = py_property(function(self) if (!is.null(referent(self))) .subset2(self, ".weak")$callback)
  ))
  assign("module", "weakref", envir = unwrap_cls(cls))
  cls
}

build_internal_weakref_module <- function() {
  refs_of <- function(object) {
    target <- weak_target(object)
    if (is.null(target)) list() else live_refs(target)
  }
  proxy_type <- function(name) named_type(name)
  ref <- weak_ref_class()
  make_mod_env(
    ref = ref,
    ReferenceType = ref,
    getweakrefcount = function(object) length(refs_of(object)),
    getweakrefs = function(object) py_list(refs_of(object)),
    proxy = unsupported_name("'weakref.proxy'"),
    ProxyType = proxy_type("weakref.ProxyType"),
    CallableProxyType = proxy_type("weakref.CallableProxyType"),
    `_remove_dead_weakref` = function(dct, key) {
      held <- dct$get(key, NULL)
      if (!is.null(held) && is.null(py_callable(held)())) dct$pop(key, NULL)
      py_none()
    }
  )
}

# ---- atexit and gc -----------------------------------------------------------

exit_calls <- new.env(parent = emptyenv())
exit_calls$items <- list()

run_exit_calls <- function(...) {
  while (length(exit_calls$items) > 0L) {
    last <- exit_calls$items[[length(exit_calls$items)]]
    exit_calls$items[[length(exit_calls$items)]] <- NULL
    tryCatch(do.call(last$fn, last$args, quote = TRUE), error = function(e) {
      message("Exception ignored in atexit callback: ", conditionMessage(e))
    })
  }
  py_none()
}

build_atexit_module <- function() {
  # The environment lives as long as the session does.
  reg.finalizer(exit_calls, run_exit_calls, onexit = TRUE)
  make_mod_env(
    register = function(func, ...) {
      exit_calls$items[[length(exit_calls$items) + 1L]] <- list(key = func, fn = py_callable(func), args = list(...))
      func
    },
    unregister = function(func) {
      exit_calls$items <- Filter(function(item) !identical(item$key, func), exit_calls$items)
      py_none()
    },
    `_run_exitfuncs` = run_exit_calls,
    `_ncallbacks` = function() length(exit_calls$items)
  )
}

build_gc_module <- function() {
  state <- new.env(parent = emptyenv())
  state$enabled <- TRUE
  switch_to <- function(value) {
    function() {
      state$enabled <- value
      py_none()
    }
  }
  # R decides itself when to collect, so `disable()` only changes what
  # `isenabled()` says.
  make_mod_env(
    collect = function(generation = 2L) {
      gc()
      0L
    },
    enable = switch_to(TRUE),
    disable = switch_to(FALSE),
    isenabled = function() state$enabled,
    freeze = py_none,
    unfreeze = py_none
  )
}

build_collections_abc_module <- function() module_from_list(shared_abc_types())
