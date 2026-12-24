# Python class system: C3 linearization (`mro()`), `super()`, descriptors
# (`py_property`, `py_staticmethod`, `py_classmethod`), attribute access
# (`py_getattr`, `py_setattr`, `py_delattr`, `py_hasattr`), `isinstance` /
# `issubclass`, and context-manager protocol (`py_with`).

# Base `object` class at the root of every Python MRO.
make_base_object_class <- function() {
  cls <- new.env(parent = emptyenv())
  cls$name <- "object"
  cls$bases <- list()
  cls$dict <- list(
    `__new__` = structure(
      list(fn = function(.cls, ...) new_instance(unwrap_cls(.cls))),
      class = "pyrt_staticmethod"
    ),
    `__init__` = function(.self, ...) invisible(NULL),
    `__repr__` = function(self) sprintf("<%s object>", cls_field(self$`__class__`, "name")),
    `__str__` = function(self) {
      find_in_mro(cls_field(self$`__class__`, "mro"), "__repr__")$attr(self)
    },
    `__setattr__` = function(self, name, value) {
      set_instance_attr(self, name, value)
      invisible(NULL)
    }
  )
  cls$mro <- list(cls)
  cls$mro_names <- "object"
  cls$builtin <- TRUE
  cls$new <- function(...) {
    if (...length() > 0L) py_raise("TypeError", "object() takes no arguments")
    new_instance(py_object_class)
  }
  class(cls) <- "pyrt_class"
  cls
}

py_object_class <- make_base_object_class()

# Read class metadata without dispatching to `$.pyrt_class`, which looks up
# Python attributes: a class may define its own attribute called `name`.
cls_field <- function(cls, field) {
  .subset2(unwrap_cls(cls), field)
}

# Class identity. Built-in classes also match by name, because a generated
# package stores its own copy of any built-in base class when it is installed.
same_class <- function(a, b) {
  identical(a, b) ||
    (isTRUE(.subset2(a, "builtin")) && isTRUE(.subset2(b, "builtin")) &&
       identical(.subset2(a, "name"), .subset2(b, "name")))
}

# New instance of class environment `cls`, without running `__init__`.
new_instance <- function(cls) {
  inst <- new.env(parent = emptyenv())
  inst$`__class__` <- cls
  inst$`__dict__` <- new.env(hash = TRUE, parent = emptyenv())
  inst$.id <- next_object_id()
  class(inst) <- c(paste0("pyrt_inst_", .subset2(cls, "name")), "pyrt_instance")
  inst
}

# Object identifiers. The tag keeps identifiers created while a generated
# package is being installed apart from those created when it is used.
object_ids <- new.env(parent = emptyenv())
object_ids$n <- 0

next_object_id <- function() {
  if (is.null(object_ids$tag)) {
    object_ids$tag <- sprintf("%.0f_%d", as.double(Sys.time()) * 1000, Sys.getpid())
  }
  object_ids$n <- object_ids$n + 1
  sprintf("%s_%.0f", object_ids$tag, object_ids$n)
}

# C3 superclass linearization algorithm (matches Python's `type.mro()`).
c3_merge <- function(seqs) {
  out <- list()
  repeat {
    seqs <- Filter(function(s) length(s) > 0L, seqs)
    if (length(seqs) == 0L) return(out)

    candidate <- NULL
    for (s in seqs) {
      head_cls <- s[[1L]]
      in_tail <- any(vapply(seqs, function(other) {
        if (length(other) <= 1L) return(FALSE)
        any(vapply(other[-1L], same_class, logical(1), b = head_cls))
      }, logical(1)))
      if (!in_tail) {
        candidate <- head_cls
        break
      }
    }
    if (is.null(candidate)) {
      py_raise("TypeError", "Cannot create a consistent method resolution order (MRO)")
    }
    out[[length(out) + 1L]] <- candidate
    seqs <- lapply(seqs, function(s) {
      Filter(function(c) !same_class(c, candidate), s)
    })
  }
}

compute_c3_mro <- function(cls, bases) {
  if (length(bases) == 0L) {
    bases <- list(py_object_class)
  }
  seqs <- c(lapply(bases, `[[`, "mro"), list(bases))
  c(list(cls), c3_merge(seqs))
}

find_in_mro <- function(mro, name, start_after = NULL) {
  started <- is.null(start_after)
  for (cls in mro) {
    if (!started) {
      if (same_class(cls, start_after)) started <- TRUE
      next
    }
    dict <- .subset2(cls, "dict")
    if (name %in% names(dict)) {
      return(list(found = TRUE, attr = dict[[name]], owner = cls))
    }
  }
  list(found = FALSE, attr = NULL, owner = NULL)
}

bind_descriptor <- function(attr, instance, owner_cls) {
  if (inherits(attr, "pyrt_property")) {
    if (is.null(instance)) return(attr)
    if (is.null(attr$fget)) py_raise("AttributeError", "unreadable attribute")
    return(attr$fget(instance))
  }
  if (inherits(attr, "pyrt_staticmethod")) {
    return(attr$fn)
  }
  if (inherits(attr, "pyrt_classmethod")) {
    callable_cls <- if (is.function(owner_cls)) owner_cls else wrap_callable_class(owner_cls)
    return(function(...) attr$fn(callable_cls, ...))
  }
  is_method <- is.function(attr) && !inherits(attr, "pyrt_class") && is.null(builtin_type_name(attr))
  if (is_method && !is.null(instance)) {
    return(function(...) attr(instance, ...))
  }
  if (inherits(attr, "pyrt_instance")) {
    getter <- find_in_mro(cls_field(attr$`__class__`, "mro"), "__get__")
    if (getter$found) return(getter$attr(attr, instance, wrap_callable_class(owner_cls)))
  }
  attr
}

# Does the class attribute take priority over the instance's own attributes?
is_data_descriptor <- function(attr) {
  inherits(attr, "pyrt_property") ||
    (inherits(attr, "pyrt_instance") &&
       find_in_mro(cls_field(attr$`__class__`, "mro"), "__set__")$found)
}

#' Python class system: C3 MRO, `super()`, descriptors, and `with` context managers
#'
#' `py_class()` defines a Python class with C3 method-resolution order (matching
#' Python's multiple-inheritance rules), dunder hooks (`__init__`, `__call__`,
#' `__repr__`, `__str__`, `__eq__`, `__lt__`, `__len__`, `__getitem__`,
#' `__iter__`, `__enter__`, `__exit__`, etc.), and descriptors (`py_property()`,
#' `py_staticmethod()`, `py_classmethod()`). Calling a `pyrt_class` (or via `$new(...)`)
#' constructs an instance (`pyrt_instance`) with reference semantics.
#' `py_super(cls, self)` returns a proxy that resolves attributes starting after
#' `cls` in `self`'s MRO. `py_with(mgr, body)` implements Python's `with`
#' statement (`__enter__` / `__exit__`, including exception suppression when
#' `__exit__` returns a truthy value).
#'
#' @param name Class name string.
#' @param bases List of base classes (defaults to `object`): `pyrt_class`
#'   objects, namedtuple types, or built-in types such as `py_builtin("list")`.
#' @param dict Named list of methods, properties, and class attributes.
#' @param kwds Named list of class keyword arguments, such as `metaclass`.
#'   Python passes the others to `__init_subclass__()` or to the metaclass.
#' @param fget,fset,fdel Getter, setter, and deleter functions for `py_property()`.
#' @param fn Function wrapped by `py_staticmethod()` or `py_classmethod()`.
#' @param cls,self Current `pyrt_class` and `pyrt_instance` passed to `py_super()`,
#'   or tested by `py_isinstance()` / `py_issubclass()`.
#' @param obj Object whose attribute is accessed/mutated by `py_getattr()`,
#'   `py_setattr()`, `py_delattr()`, or `py_hasattr()`.
#' @param attr Attribute name string.
#' @param default Optional fallback returned by `py_getattr()` when the
#'   attribute does not exist.
#' @param value Value assigned by `py_setattr()`.
#' @param classinfo A `pyrt_class`, class name string, or list / `py_tuple` of
#'   classes for `py_isinstance()` and `py_issubclass()`.
#' @param mgr Context manager object implementing `__enter__` and `__exit__`.
#' @param body Function `function(entered_val) ...` executed inside `py_with()`.
#' @param args,kwargs Positional argument list and keyword argument list/dict
#'   passed to `py_call()`.
#' @returns `py_class()` returns a callable `pyrt_class`; instantiating it
#'   returns a `pyrt_instance`.
#' @export
#' @examples
#' Counter <- py_class("Counter", dict = list(
#'   `__init__` = function(self, start = 0L) {
#'     py_setattr(self, "n", start)
#'   },
#'   inc = function(self, step = 1L) {
#'     py_setattr(self, "n", py_getattr(self, "n") + step)
#'     py_getattr(self, "n")
#'   }
#' ))
#' c1 <- Counter(10L)
#' c1$inc(5L)
py_class <- function(name, bases = list(), dict = list(), kwds = list(), metaclass = NULL) {
  norm_bases <- lapply(bases, as_base, name = name)
  if (is.null(metaclass)) metaclass <- derived_metaclass(NULL, norm_bases)
  # A class with its own `__eq__` is unhashable unless it also defines `__hash__`.
  if ("__eq__" %in% names(dict) && !("__hash__" %in% names(dict))) dict["__hash__"] <- list(NULL)
  # `__new__`, `__init_subclass__` and `__class_getitem__` need no decorator.
  implicit <- intersect(c("__init_subclass__", "__class_getitem__"), names(dict))
  for (nm in implicit) if (is.function(dict[[nm]])) dict[[nm]] <- py_classmethod(dict[[nm]])

  cls <- new.env(parent = emptyenv())
  cls$name <- name
  cls$bases <- norm_bases
  cls$.id <- next_object_id()
  cls$dict <- dict
  cls$mro <- compute_c3_mro(cls, norm_bases)
  cls$mro_names <- vapply(cls$mro, .subset2, character(1), "name")
  is_exc <- "BaseException" %in% cls$mro_names
  class(cls) <- "pyrt_class"

  if (!same_class(metaclass, builtin_base("type"))) cls$metaclass <- metaclass
  cls$checks_abstract <- "ABCMeta" %in% .subset2(metaclass, "mro_names") || any(vapply(
    .subset2(cls, "mro")[-1L], function(base) isTRUE(get0("checks_abstract", envir = base, inherits = FALSE)), logical(1)
  ))
  for (base in norm_bases) {
    if (!isTRUE(.subset2(base, "builtin"))) assign("subclasses", c(.subset2(base, "subclasses"), list(cls)), envir = base)
  }

  cls$instantiate <- function(...) {
    mro <- .subset2(cls, "mro")
    if (.subset2(cls, "checks_abstract")) refuse_abstract(cls)
    init <- find_in_mro(mro, "__init__")
    new_hit <- find_in_mro(mro, "__new__")
    if (same_class(new_hit$owner, py_object_class)) {
      if (...length() > 0L && same_class(init$owner, py_object_class)) {
        py_raise("TypeError", sprintf("%s() takes no arguments", name))
      }
      inst <- new_instance(cls)
    } else {
      new_fn <- if (is.function(new_hit$attr)) new_hit$attr else new_hit$attr$fn
      inst <- new_fn(wrap_callable_class(cls), ...)
      if (!instance_of(inst, cls, hooks = FALSE)) return(inst)
    }
    if (is_exc) {
      args <- list(...)
      if (!is.null(names(args))) args <- args[!nzchar(names(args))]
      assign("args", py_tuple(args), envir = inst$`__dict__`)
    }
    init$attr(inst, ...)
    inst
  }
  has_own_call <- !is.null(metaclass_method(cls, "__call__"))
  cls$new <- if (has_own_call) function(...) metaclass_method(cls, "__call__")(...) else .subset2(cls, "instantiate")

  for (nm in names(dict)) {
    val <- dict[[nm]]
    if (inherits(val, "pyrt_instance")) {
      set_name <- py_getattr_default(val, "__set_name__", NULL)
      if (!is.null(set_name)) set_name(wrap_callable_class(cls), nm)
    }
  }
  hook <- find_in_mro(.subset2(cls, "mro"), "__init_subclass__", start_after = cls)
  if (hook$found) {
    hook_fn <- if (is.function(hook$attr)) hook$attr else hook$attr$fn
    do.call(hook_fn, c(list(wrap_callable_class(cls)), kwds), quote = TRUE)
  }
  cls
}

# Raises if `cls` still has a method that is marked with `@abstractmethod`.
refuse_abstract <- function(cls) {
  mro <- .subset2(cls, "mro")
  nms <- unique(unlist(lapply(mro, function(k) names(.subset2(k, "dict")))))
  is_abstract <- function(nm) {
    val <- find_in_mro(mro, nm)$attr
    fn <- if (inherits(val, "pyrt_property")) {
      val$fget
    } else if (inherits(val, c("pyrt_staticmethod", "pyrt_classmethod"))) {
      val$fn
    } else {
      val
    }
    is.function(fn) && isTRUE(attr(fn, "__isabstractmethod__", exact = TRUE))
  }
  abstract <- sort(Filter(is_abstract, nms), method = "radix")
  if (length(abstract) == 0L) return(invisible(NULL))
  py_raise("TypeError", sprintf(
    "Can't instantiate abstract class %s without an implementation for abstract method%s %s",
    .subset2(cls, "name"), if (length(abstract) == 1L) "" else "s", paste0("'", abstract, "'", collapse = ", ")
  ))
}

# Built-in exception classes, created on first use and then shared.
exc_class_cache <- new.env(parent = emptyenv())

builtin_exc_env <- function(name) {
  if (!is.null(exc_class_cache[[name]])) return(exc_class_cache[[name]])
  parent <- if (name %in% names(py_exc_parents)) py_exc_parents[[name]] else "Exception"
  bases <- if (length(parent) == 0L) {
    list(py_object_class)
  } else {
    list(builtin_exc_env(parent))
  }
  cls <- new.env(parent = emptyenv())
  cls$name <- name
  cls$bases <- bases
  cls$dict <- if (length(parent) == 0L) base_exception_dict() else list()
  cls$mro <- compute_c3_mro(cls, bases)
  cls$mro_names <- vapply(cls$mro, .subset2, character(1), "name")
  cls$builtin <- TRUE
  cls$new <- function(...) py_exception(name, ...)
  class(cls) <- "pyrt_class"
  exc_class_cache[[name]] <- cls
  cls
}

# Methods that user-defined exception classes inherit from `BaseException`.
base_exception_dict <- function() {
  own_args <- function(self) coerce_items(self$`__dict__`$args)
  list(
    `__init__` = function(.self, ...) {
      self <- .self
      assign("args", py_tuple(list(...)), envir = self$`__dict__`)
      invisible(NULL)
    },
    `__str__` = function(self) {
      cls <- unwrap_cls(self$`__class__`)
      exc_args_str(.subset2(cls, "name"), own_args(self), .subset2(cls, "mro_names"))
    },
    `__repr__` = function(self) {
      exc_repr(cls_field(self$`__class__`, "name"), own_args(self))
    },
    with_traceback = function(self, tb) self,
    `__cause__` = NULL,
    `__context__` = NULL
  )
}

make_builtin_exc_class <- function(name) {
  wrap_callable_class(builtin_exc_env(name))
}

# Allow calling `MyClass(arg1, arg2)` directly in R via a function wrapper or
# `$new()`. To let `Cls(...)` work with both `$` attribute access and call
# syntax, `py_class()` returns a closure whose environment holds the class
# metadata, and `$` / `[[` dispatch to the class environment.
wrap_callable_class <- function(cls_env) {
  cls_env <- unwrap_cls(cls_env)
  fn <- function(...) .subset2(cls_env, "new")(...)
  attr(fn, "cls_env") <- cls_env
  class(fn) <- c("pyrt_class", "function")
  fn
}

unwrap_cls <- function(cls) {
  if (is.function(cls) && !is.null(attr(cls, "cls_env"))) attr(cls, "cls_env") else cls
}

# Re-bind `py_class` to return the callable class object while preserving
# environment access on `$`.
py_class_env <- py_class
#' @rdname py_class
#' @export
py_class <- function(name, bases = list(), dict = list(), kwds = list()) {
  for (base in bases) {
    if (is_unsupported(base)) {
      return(unsupported_name(sprintf("class '%s', which derives from %s", name, unsupported_label(base))))
    }
  }
  if (is_plain_namedtuple_class(bases, dict)) return(subclass_namedtuple(name, bases, dict))
  if (any(vapply(bases, inherits, logical(1), what = "pyrt_typeddict"))) {
    return(structure(function(...) py_builtin("dict")(...), class = c("pyrt_typeddict", "function")))
  }
  # `class P(NamedTuple)` with operators: the fields make the type to extend.
  is_root <- vapply(bases, function(b) {
    is_namedtuple_type(b) && isTRUE(attr(b, "nt_type", exact = TRUE)$is_root)
  }, logical(1))
  if (any(is_root)) {
    fields <- dict[[".py_fields"]]
    is_field <- names(dict) %in% c(fields, ".py_fields")
    bases[[which(is_root)]] <- subclass_namedtuple(name, bases[is_root], dict[is_field])
    dict <- dict[!is_field]
  }
  metaclass <- kwds$metaclass
  kwds$metaclass <- NULL
  if (is.function(metaclass) && !inherits(metaclass, "pyrt_class") && is.null(builtin_type_name(metaclass))) {
    made <- do.call(metaclass, c(list(name, py_tuple(bases), named_list_dict(dict)), kwds), quote = TRUE)
    return(made)
  }
  base_envs <- lapply(bases, as_base, name = name)
  meta <- derived_metaclass(metaclass, base_envs)
  if (has_custom_creation(meta)) return(class_from_metaclass(name, bases, dict, kwds, meta))
  wrap_callable_class(py_class_env(name, bases = base_envs, dict = dict, kwds = kwds, metaclass = meta))
}

#' @export
`$.pyrt_class` <- function(x, name) {
  class_getattr(x, name)
}

named_list_dict <- function(x) {
  out <- py_dict()
  for (nm in setdiff(names(x), hidden_members)) out$set(nm, x[[nm]])
  out
}

# Members of an `Enum` class by name, or `NULL` for any other object.
enum_members <- function(x) {
  if (!inherits(x, "pyrt_class")) return(NULL)
  get0("enum_members", envir = unwrap_cls(x), inherits = FALSE)
}

# Without aliases: second names for a member, and flags that combine others.
canonical_members <- function(members) {
  members[vapply(names(members), function(nm) {
    member <- members[[nm]]
    identical(py_getattr(member, "name"), nm) && !exists(".multi", envir = member, inherits = FALSE)
  }, logical(1))]
}

# Direct subclasses, in the order of their definition.
class_subclasses <- function(env) {
  if (isTRUE(.subset2(env, "builtin"))) {
    py_raise("NotImplementedError", "pyrt does not record the subclasses of built-in classes")
  }
  py_list(lapply(.subset2(env, "subclasses"), wrap_callable_class))
}

class_metadata <- c("name", "bases", "dict", "mro", "mro_names", "new")

# Attributes defined in Python come first; `cls$name`, `cls$mro`, ... remain
# available from R when the class does not define an attribute of that name.
class_getattr <- function(cls, attr, default = missing_sentinel) {
  env <- unwrap_cls(cls)
  special <- switch(attr,
    `__name__` = ,
    `__qualname__` = .subset2(env, "name"),
    `__mro__` = py_tuple(lapply(.subset2(env, "mro"), wrap_callable_class)),
    `__bases__` = py_tuple(lapply(.subset2(env, "bases"), wrap_callable_class)),
    `__dict__` = named_list_dict(.subset2(env, "dict")),
    `__class__` = py_type(cls),
    `__subclasses__` = function() class_subclasses(env),
    `__module__` = if (!("__module__" %in% names(.subset2(env, "dict")))) "__main__",
    NULL
  )
  if (!is.null(special)) return(special)
  # The class of a class is its metaclass, so attributes come from there too.
  meta <- get0("metaclass", envir = env, inherits = FALSE)
  meta_hit <- if (is.null(meta)) list(found = FALSE) else find_in_mro(.subset2(meta, "mro"), attr)
  if (meta_hit$found && is_data_descriptor(meta_hit$attr)) return(bind_descriptor(meta_hit$attr, cls, meta))
  hit <- find_in_mro(.subset2(env, "mro"), attr)
  # `Meta.__call__` and the like are not attributes that instances share.
  from_object <- hit$found && same_class(hit$owner, py_object_class)
  if (hit$found && !(from_object && meta_hit$found && !isTRUE(.subset2(meta_hit$owner, "builtin")))) {
    return(bind_descriptor(hit$attr, NULL, env))
  }
  if (meta_hit$found) return(bind_descriptor(meta_hit$attr, wrap_callable_class(env), meta))
  fallback <- metaclass_method(cls, "__getattr__")
  if (!is.null(fallback) && !(attr %in% class_metadata)) {
    if (inherits(default, "pyrt_missing")) return(fallback(attr))
    return(py_try(fallback(attr), handlers = list(AttributeError = function(e) default)))
  }
  if (attr %in% class_metadata) return(.subset2(env, attr))
  if (!inherits(default, "pyrt_missing")) return(default)
  py_raise("AttributeError", sprintf(
    "type object '%s' has no attribute '%s'", .subset2(env, "name"), attr
  ))
}

#' @export
format.pyrt_class <- function(x, ...) {
  kind <- get0("enum_kind", envir = unwrap_cls(x), inherits = FALSE)
  if (!is.null(kind) && !isTRUE(cls_field(x, "builtin"))) return(sprintf("<%s '%s'>", kind, cls_field(x, "name")))
  sprintf("<class '%s'>", cls_field(x, "name"))
}

#' @export
print.pyrt_class <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

# ---- Descriptors: property, staticmethod, classmethod -----------------------

#' @rdname py_class
#' @export
py_property <- function(fget = NULL, fset = NULL, fdel = NULL) {
  prop <- list(fget = fget, fset = fset, fdel = fdel)
  prop$setter <- function(new_fset) py_property(fget = fget, fset = new_fset, fdel = fdel)
  prop$deleter <- function(new_fdel) py_property(fget = fget, fset = fset, fdel = new_fdel)
  class(prop) <- "pyrt_property"
  prop
}

#' @rdname py_class
#' @export
py_staticmethod <- function(fn) {
  structure(list(fn = fn), class = "pyrt_staticmethod")
}

#' @rdname py_class
#' @export
py_classmethod <- function(fn) {
  structure(list(fn = fn), class = "pyrt_classmethod")
}

# ---- Attribute access (`getattr`, `setattr`, `delattr`, `hasattr`, `$`) -----

py_getattr_default <- function(obj, attr, default = NULL) {
  if (inherits(obj, "pyrt_instance")) {
    cls <- unwrap_cls(obj$`__class__`)
    # Data descriptors (`property`) in the class MRO take priority over instance `__dict__`.
    hit <- find_in_mro(.subset2(cls, "mro"), attr)
    if (hit$found && is_data_descriptor(hit$attr)) {
      return(bind_descriptor(hit$attr, obj, cls))
    }
    if (exists(attr, envir = obj$`__dict__`, inherits = FALSE)) {
      return(get(attr, envir = obj$`__dict__`, inherits = FALSE))
    }
    if (hit$found) {
      return(bind_descriptor(hit$attr, obj, cls))
    }
    ga <- find_in_mro(.subset2(cls, "mro"), "__getattr__")
    if (ga$found) return(ga$attr(obj, attr))
    return(default)
  }
  if (inherits(obj, "pyrt_class")) {
    return(class_getattr(obj, attr, default))
  }
  if (inherits(obj, "pyrt_ndarray")) {
    val <- `$.pyrt_ndarray`(obj, attr)
    if (!is.null(val)) return(val)
    return(default)
  }
  if (is.environment(obj) && exists(attr, envir = obj, inherits = FALSE)) {
    return(get(attr, envir = obj, inherits = FALSE))
  }
  default
}

#' @rdname py_class
#' @export
py_getattr <- function(obj, attr, default = missing_sentinel) {
  if (inherits(obj, "pyrt_instance")) {
    cls <- unwrap_cls(obj$`__class__`)
    if (identical(attr, "__class__")) return(wrap_callable_class(cls))
    if (identical(attr, "__dict__")) return(instance_dict(obj))
    hit <- find_in_mro(.subset2(cls, "mro"), attr)
    if (hit$found && is_data_descriptor(hit$attr)) {
      return(bind_descriptor(hit$attr, obj, cls))
    }
    if (exists(attr, envir = obj$`__dict__`, inherits = FALSE)) {
      return(get(attr, envir = obj$`__dict__`, inherits = FALSE))
    }
    if (hit$found) {
      return(bind_descriptor(hit$attr, obj, cls))
    }
    ga <- find_in_mro(.subset2(cls, "mro"), "__getattr__")
    if (ga$found) return(ga$attr(obj, attr))
    if (!inherits(default, "pyrt_missing")) return(default)
    raise_no_attribute(cls, attr)
  }
  if (inherits(obj, "pyrt_class")) {
    return(class_getattr(obj, attr, default))
  }
  if (inherits(obj, "pyrt_exception")) {
    hit <- exc_getattr(obj, attr)
    if (hit$found) return(hit$value)
    if (!inherits(default, "pyrt_missing")) return(default)
    py_raise("AttributeError", sprintf("'%s' object has no attribute '%s'", obj$type, attr))
  }
  if (inherits(obj, "pyrt_package_module")) return(package_module_getattr(obj, attr, default))
  if (is.function(obj) && is_unsupported(obj)) refuse_unsupported(obj)
  if (identical(attr, "__class__")) return(py_type(obj))
  if (identical(attr, "__name__") && !is.null(type_name <- builtin_type_name(obj))) {
    return(type_name)
  }
  if (identical(attr, "__module__") && !is.null(builtin_type_name(obj))) return("builtins")
  if (inherits(obj, "pyrt_iterator") && attr %in% c("__next__", "__iter__")) {
    method <- if (attr == "__next__") function() py_next(obj) else function() obj
    return(structure(method, `__self__` = obj, `__name__` = attr))
  }
  if (inherits(obj, "pyrt_super")) {
    return(`$.pyrt_super`(obj, attr))
  }
  if (inherits(obj, "pyrt_ndarray")) {
    val <- `$.pyrt_ndarray`(obj, attr)
    if (!is.null(val)) return(val)
    if (!inherits(default, "pyrt_missing")) return(default)
    py_raise("AttributeError", sprintf("'numpy.ndarray' object has no attribute '%s'", attr))
  }
  if (startsWith(attr, "__")) {
    dunder <- plain_dunder(obj, attr)
    if (!is.null(dunder)) return(dunder)
  }
  if (is.character(obj) && length(obj) == 1L) {
    if (!inherits(default, "pyrt_missing") && !(attr %in% str_method_names)) return(default)
    return(py_str_method(obj, attr))
  }
  builtin_attr <- if (is_bytes(obj)) {
    bytes_attr(obj, attr)
  } else if (inherits(obj, "pyrt_buffer")) {
    buffer_attr(obj, attr)
  } else if (is_num_scalar(obj)) {
    number_attr(obj, attr)
  } else if (!is.null(type_name <- builtin_type_name(obj))) {
    type_attr(type_name, attr)
  }
  if (!is.null(builtin_attr)) return(builtin_attr)
  if (inherits(obj, "pyrt_namedtuple")) {
    val <- `$.pyrt_namedtuple`(obj, attr)
    # The value of a field may be `None`.
    if (!is.null(val) || attr %in% attr(obj, "nt_fields", exact = TRUE)) return(val)
  }
  if (is.environment(obj)) {
    if (exists(attr, envir = obj, inherits = FALSE)) {
      return(get(attr, envir = obj, inherits = FALSE))
    }
  } else if (is.list(obj) && attr %in% names(obj)) {
    return(obj[[attr]])
  } else if (is.function(obj) || inherits(obj, "pyrt_callable_obj")) {
    a_val <- base::attr(obj, attr, exact = TRUE)
    if (!is.null(a_val)) return(a_val)
    if (attr == "__call__") return(obj)
  }
  if (!inherits(default, "pyrt_missing")) return(default)
  if (inherits(obj, "pyrt_module")) {
    unsupported <- isTRUE(attr(obj, "unsupported", exact = TRUE))
    py_raise("AttributeError", sprintf(
      "module '%s' has no attribute '%s'%s", get0("__name__", envir = obj, inherits = FALSE, ifnotfound = "?"), attr,
      if (unsupported) " (pyrt does not support this module)" else ""
    ))
  }
  py_raise("AttributeError", sprintf("'%s' object has no attribute '%s'", type_label(obj), attr))
}

# Attributes of `int`, `bool`, `float` and `complex` values, or `NULL`.
number_attr <- function(x, attr) {
  is_int <- is_int_like(x) || is.logical(x)
  switch(attr,
    real = x,
    imag = if (is_int) 0L else 0,
    conjugate = function() x,
    numerator = if (is_int) py_int(x),
    denominator = if (is_int) 1L,
    is_integer = function() is_int || (is.finite(x) && x == trunc(x)),
    bit_length = if (is_int) function() {
      z <- abs(as_bigz_exact(x))
      if (z == 0L) 0L else as.integer(gmp::sizeinbase(z, 2L))
    },
    bit_count = if (is_int) function() {
      nchar(gsub("0", "", gmp_to_base2(abs(as_bigz_exact(x))), fixed = TRUE))
    },
    to_bytes = if (is_int) function(length = 1L, byteorder = "big", signed = FALSE) {
      int_to_bytes(as_bigz_exact(x), as.integer(length), byteorder, py_bool(signed))
    },
    as_integer_ratio = function() {
      ratio <- if (is_int) list(n = py_int(x), d = 1L) else float_ratio(x)
      py_tuple(lapply(unname(ratio), normalize_py_int))
    },
    NULL
  )
}

int_to_bytes <- function(z, length, byteorder, signed) {
  limit <- gmp::pow.bigz(gmp::as.bigz(256L), length)
  if (z < 0L && !signed) py_raise("OverflowError", "can't convert negative int to unsigned")
  too_big <- if (signed) z * 2L >= limit || z * 2L < -limit else z >= limit
  if (too_big) py_raise("OverflowError", "int too big to convert")
  if (z < 0L) z <- z + limit
  out <- raw(length)
  for (i in rev(seq_len(length))) {
    out[[i]] <- as.raw(as.integer(z %% 256L))
    z <- z %/% 256L
  }
  if (identical(byteorder, "little")) rev(out) else out
}

# Class environment that holds the special methods of a built-in type, or `NULL`.
plain_base <- function(type_name) {
  if (identical(type_name, "bool")) type_name <- "int"
  if (type_name %in% c(immutable_types, "bytearray", "list", "dict", "set", collections_types)) builtin_base(type_name)
}

# Special method `attr` of a built-in value, such as `(5).__add__`, or `NULL`.
plain_dunder <- function(x, attr) {
  if (is.null(x) || !endsWith(attr, "__") || inherits(x, c("pyrt_ndarray", "pyrt_class", "pyrt_module"))) return(NULL)
  type_name <- if (inherits(x, "pyrt_tuple")) "tuple" else builtin_type_name(py_type(x))
  if (is.null(type_name) || is.null(base <- plain_base(type_name))) return(NULL)
  switch(attr,
    `__str__` = return(function() py_str(x)),
    `__hash__` = if (type_name %in% immutable_types) return(function() py_builtin_hash(x))
  )
  hit <- find_in_mro(.subset2(base, "mro"), attr)
  if (hit$found && !is.null(hit$attr)) bind_descriptor(hit$attr, x, base)
}

# Attributes of built-in types themselves, such as `dict.fromkeys`, or `NULL`.
type_attr <- function(type_name, attr) {
  special <- switch(paste(type_name, attr, sep = "."),
    dict.fromkeys = function(iterable, value = NULL) {
      out <- py_dict()
      for (key in py_collect(iterable)) out$set(key, value)
      out
    },
    int.from_bytes = function(bytes, byteorder = "big", signed = FALSE) {
      vals <- as.integer(unlist(coerce_items(bytes)))
      if (identical(byteorder, "little")) vals <- rev(vals)
      z <- gmp::as.bigz(0L)
      for (v in vals) z <- z * 256L + v
      if (py_bool(signed) && length(vals) > 0L && vals[[1L]] >= 128L) {
        z <- z - gmp::pow.bigz(gmp::as.bigz(256L), length(vals))
      }
      normalize_py_int(z)
    },
    bytes.fromhex = function(string) hex_to_raw(string),
    bytearray.fromhex = function(string) new_bytearray(hex_to_raw(string)),
    bytes.maketrans = , bytearray.maketrans = bytes_maketrans,
    str.maketrans = function(x, y = NULL, z = NULL) str_maketrans(x, y, z),
    NULL
  )
  if (!is.null(special)) return(special)
  if (startsWith(attr, "__")) {
    base <- plain_base(type_name)
    if (attr %in% c("__mro__", "__bases__") && !is.null(base)) {
      types <- .subset2(base, if (attr == "__mro__") "mro" else "bases")
      return(py_tuple(lapply(types, function(k) {
        if (same_class(k, py_object_class)) wrap_callable_class(k) else type_object(.subset2(k, "name"))
      })))
    }
    hit <- if (!is.null(base)) find_in_mro(.subset2(base, "mro"), attr)
    return(if (isTRUE(hit$found)) bind_descriptor(hit$attr, NULL, base))
  }
  # Unbound method: `str.upper(s)`, `list.append(xs, x)`.
  known <- switch(type_name,
    str = attr %in% str_method_names,
    bytes = attr %in% bytes_method_names,
    bytearray = attr %in% c(bytes_method_names, bytearray_mutators),
    list = exists(attr, envir = py_list(), inherits = FALSE),
    dict = exists(attr, envir = py_dict(), inherits = FALSE),
    set = exists(attr, envir = py_set(), inherits = FALSE),
    tuple = exists(attr, envir = py_tuple(), inherits = FALSE),
    FALSE
  )
  if (known) function(.self, ...) py_getattr(.self, attr)(...) else NULL
}

#' @rdname py_class
#' @export
py_setattr <- function(obj, attr, value) {
  force(value)
  if (inherits(obj, "pyrt_instance")) {
    setter <- find_in_mro(cls_field(obj$`__class__`, "mro"), "__setattr__")
    if (same_class(setter$owner, py_object_class)) {
      set_instance_attr(obj, attr, value)
    } else {
      setter$attr(obj, attr, value)
    }
    return(invisible(obj))
  }
  if (inherits(obj, "pyrt_class")) {
    setter <- metaclass_method(obj, "__setattr__")
    if (is.null(setter)) set_class_attr(obj, attr, value) else setter(attr, value)
    return(invisible(obj))
  }
  if (inherits(obj, "pyrt_package_module")) {
    package_module_setattr(obj, attr, value)
    return(invisible(obj))
  }
  if (is.environment(obj)) {
    assign(attr, value, envir = obj)
    return(invisible(obj))
  }
  py_raise("AttributeError", sprintf("cannot set attribute '%s' on this object", attr))
}

# `type.__setattr__`: honour properties of the metaclass, else store the value.
set_class_attr <- function(cls, attr, value) {
  env <- unwrap_cls(cls)
  meta <- get0("metaclass", envir = env, inherits = FALSE)
  hit <- if (!is.null(meta)) find_in_mro(.subset2(meta, "mro"), attr)
  if (isTRUE(hit$found) && inherits(hit$attr, "pyrt_property")) {
    if (is.null(hit$attr$fset)) {
      py_raise("AttributeError", sprintf(
        "property '%s' of '%s' object has no setter", attr, .subset2(meta, "name")
      ))
    }
    return(invisible(hit$attr$fset(cls, value)))
  }
  if (isTRUE(.subset2(env, "builtin"))) {
    py_raise("TypeError", sprintf(
      "cannot set '%s' attribute of immutable type '%s'", attr, .subset2(env, "name")
    ))
  }
  dict <- .subset2(env, "dict")
  dict[attr] <- list(value)
  assign("dict", dict, envir = env)
  invisible(NULL)
}

# `object.__setattr__`: honour properties and descriptors, else store the value.
set_instance_attr <- function(obj, attr, value) {
  cls <- unwrap_cls(obj$`__class__`)
  hit <- find_in_mro(.subset2(cls, "mro"), attr)
  if (hit$found && inherits(hit$attr, "pyrt_property")) {
    if (is.null(hit$attr$fset)) {
      py_raise("AttributeError", sprintf(
        "property '%s' of '%s' object has no setter", attr, .subset2(cls, "name")
      ))
    }
    hit$attr$fset(obj, value)
  } else if (hit$found && is_data_descriptor(hit$attr)) {
    find_in_mro(cls_field(hit$attr$`__class__`, "mro"), "__set__")$attr(hit$attr, obj, value)
  } else {
    assign(attr, value, envir = obj$`__dict__`)
  }
  invisible(NULL)
}

# Copy of an instance's attributes as a `dict`. Later changes to the copy do
# not reach the instance.
instance_dict <- function(obj) {
  env <- obj$`__dict__`
  out <- py_dict()
  for (nm in ls(env, all.names = TRUE, sorted = FALSE)) out$set(nm, env[[nm]])
  out
}

#' @rdname py_class
#' @export
py_delattr <- function(obj, attr) {
  if (inherits(obj, "pyrt_instance")) {
    cls <- unwrap_cls(obj$`__class__`)
    hit <- find_in_mro(.subset2(cls, "mro"), attr)
    if (hit$found && inherits(hit$attr, "pyrt_property")) {
      if (is.null(hit$attr$fdel)) {
        py_raise("AttributeError", sprintf(
          "property '%s' of '%s' object has no deleter", attr, .subset2(cls, "name")
        ))
      }
      hit$attr$fdel(obj)
      return(invisible(obj))
    }
    if (exists(attr, envir = obj$`__dict__`, inherits = FALSE)) {
      rm(list = attr, envir = obj$`__dict__`)
      return(invisible(obj))
    }
    raise_no_attribute(cls, attr)
  }
  if (inherits(obj, "pyrt_class")) {
    env <- unwrap_cls(obj)
    dict <- .subset2(env, "dict")
    if (attr %in% names(dict)) {
      assign("dict", dict[names(dict) != attr], envir = env)
      return(invisible(obj))
    }
  }
  py_raise("AttributeError", "cannot delete attribute")
}

#' @rdname py_class
#' @export
py_hasattr <- function(obj, attr) {
  py_try(
    {
      py_getattr(obj, attr)
      TRUE
    },
    handlers = list(AttributeError = function(e) FALSE)
  )
}

#' @export
`$.pyrt_instance` <- function(x, name) {
  if (name %in% c("__class__", "__dict__")) {
    return(get(name, envir = x, inherits = FALSE))
  }
  py_getattr(x, name)
}

#' @export
`$<-.pyrt_instance` <- function(x, name, value) {
  py_setattr(x, name, value)
  x
}

#' @export
format.pyrt_instance <- function(x, ...) {
  py_str(x)
}

#' @export
print.pyrt_instance <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

# ---- `super(cls, self)` proxy -----------------------------------------------

#' @rdname py_class
#' @export
py_super <- function(cls, self) {
  cls_env <- unwrap_cls(cls)
  # `self` is the class itself inside `__new__` and class methods.
  inst_cls <- if (inherits(self, "pyrt_class")) unwrap_cls(self) else unwrap_cls(self$`__class__`)
  sup <- new.env(parent = emptyenv())
  sup$.cls <- cls_env
  sup$.self <- self
  sup$.mro <- .subset2(inst_cls, "mro")
  # Inside a method of a metaclass, `self` is a class but acts as an instance.
  if (inherits(self, "pyrt_class") && !derives_from(inst_cls, cls_env)) {
    meta <- metaclass_of(inst_cls)
    if (derives_from(meta, cls_env)) {
      sup$.mro <- .subset2(meta, "mro")
      sup$.meta <- meta
    }
  }
  class(sup) <- "pyrt_super"
  sup
}

#' @export
`$.pyrt_super` <- function(x, name) {
  mro <- get(".mro", envir = x, inherits = FALSE)
  cls <- get(".cls", envir = x, inherits = FALSE)
  self_obj <- get(".self", envir = x, inherits = FALSE)
  hit <- find_in_mro(mro, name, start_after = cls)
  meta <- get0(".meta", envir = x, inherits = FALSE)
  if (hit$found && !is.null(meta)) return(bind_descriptor(hit$attr, self_obj, meta))
  if (!hit$found || (is.null(hit$attr) && name == "__hash__")) {
    method <- object_method(name, self_obj)
    if (!is.null(method)) return(method)
    py_raise("AttributeError", sprintf("'super' object has no attribute '%s'", name))
  }
  if (inherits(self_obj, "pyrt_class")) {
    return(bind_descriptor(hit$attr, NULL, unwrap_cls(self_obj)))
  }
  if (inherits(hit$attr, "pyrt_classmethod")) {
    return(bind_descriptor(hit$attr, NULL, unwrap_cls(self_obj$`__class__`)))
  }
  bind_descriptor(hit$attr, self_obj, hit$owner)
}

# Methods of `object` that its class environment leaves out, because their
# presence there would look like a user-defined override. `NULL` if unknown.
object_method <- function(name, self) {
  switch(name,
    `__eq__` = function(other) if (py_is(self, other)) TRUE else not_implemented,
    `__ne__` = function(other) {
      equal <- py_getattr(self, "__eq__")(other)
      if (is_not_implemented(equal)) equal else !py_bool(equal)
    },
    `__hash__` = function() paste0("inst:", .subset2(unwrap_cls(self), ".id")),
    `__init_subclass__` = function(...) {
      if (...length() > 0L) {
        py_raise("TypeError", sprintf("%s.__init_subclass__() takes no keyword arguments", cls_field(self, "name")))
      }
      py_none()
    },
    `__getattribute__` = function(name) py_getattr(self, name),
    `__delattr__` = function(name) {
      py_delattr(self, name)
      py_none()
    },
    `__format__` = function(spec = "") py_format(py_str(self), spec),
    NULL
  )
}

# ---- `isinstance`, `issubclass`, and `py_call` ------------------------------

#' @rdname py_class
#' @export
py_isinstance <- function(obj, classinfo) instance_of(obj, classinfo)

# `hooks = FALSE` skips a user-defined `__instancecheck__`.
instance_of <- function(obj, classinfo, hooks = TRUE) {
  if (inherits(classinfo, "pyrt_tuple")) classinfo <- classinfo$items
  if (is.list(classinfo)) {
    return(any(vapply(classinfo, function(ci) instance_of(obj, ci, hooks), logical(1))))
  }
  if (inherits(classinfo, "pyrt_class")) {
    target <- unwrap_cls(classinfo)
    hook <- if (hooks) metaclass_method(classinfo, "__instancecheck__")
    if (!is.null(hook)) return(py_bool(hook(obj)))
    if (!is.null(.subset2(target, "registered")) && is_registered(py_type(obj), target)) return(TRUE)
    is_builtin <- isTRUE(.subset2(target, "builtin"))
    target_name <- .subset2(target, "name")
    if (is_builtin && identical(target_name, "object")) return(TRUE)
    if (inherits(obj, "pyrt_exception") && !is.null(obj$instance)) obj <- obj$instance
    instance_check <- get0("instance_check", envir = target, inherits = FALSE)
    if (!is.null(instance_check) && instance_check(obj)) return(TRUE)
    if (inherits(obj, "pyrt_instance")) {
      mro <- cls_field(obj$`__class__`, "mro")
      return(any(vapply(mro, same_class, logical(1), b = target)))
    }
    if (inherits(obj, "pyrt_exception")) {
      return(is_builtin && target_name %in% class(obj))
    }
    if (inherits(obj, "pyrt_class")) return(derives_from(metaclass_of(obj), target))
    obj_type <- py_type(obj)
    return(is_builtin && inherits(obj_type, "pyrt_class") && same_class(unwrap_cls(obj_type), target))
  }
  if (is_namedtuple_type(classinfo)) {
    base <- attr(classinfo, "nt_type", exact = TRUE)$base_class
    if (inherits(obj, "pyrt_instance")) return(!is.null(base) && derives_from(unwrap_cls(obj$`__class__`), base))
    return(is_namedtuple_of(obj, classinfo))
  }
  if (is_unsupported(classinfo)) {
    if (has_no_instances(classinfo)) return(FALSE)
    refuse_unsupported(classinfo)
  }
  type_name <- builtin_type_name(classinfo)
  if (!is.null(type_name)) classinfo <- type_name
  if (is.character(classinfo) && length(classinfo) == 1L) {
    if (has_data(obj)) {
      return(classinfo == "object" || classinfo %in% builtin_ancestors(unwrap_cls(obj$`__class__`)))
    }
    return(switch(classinfo,
      bool = is.logical(obj) && length(obj) == 1L,
      int = is_int_like(obj) || (is.logical(obj) && length(obj) == 1L),
      float = is.double(obj) && length(obj) == 1L,
      complex = is.complex(obj) && length(obj) == 1L,
      str = is.character(obj) && length(obj) == 1L,
      bytes = is_bytes(obj),
      bytearray = is_bytearray(obj),
      memoryview = is_memoryview(obj),
      list = inherits(obj, "pyrt_list") && !inherits(obj, "pyrt_deque"),
      deque = , defaultdict = , Counter = , OrderedDict = inherits(obj, paste0("pyrt_", classinfo)),
      tuple = inherits(obj, "pyrt_tuple"),
      dict = inherits(obj, "pyrt_dict"),
      set = inherits(obj, "pyrt_set") && !inherits(obj, "pyrt_frozenset"),
      frozenset = inherits(obj, "pyrt_frozenset"),
      range = inherits(obj, "pyrt_range"),
      slice = inherits(obj, "pyrt_slice"),
      type = inherits(obj, "pyrt_class") || !is.null(builtin_type_name(obj)),
      object = TRUE,
      {
        if (inherits(obj, "pyrt_instance")) {
          classinfo %in% cls_field(obj$`__class__`, "mro_names")
        } else if (inherits(obj, "pyrt_exception")) {
          classinfo %in% class(obj)
        } else {
          inherits(obj, classinfo)
        }
      }
    ))
  }
  FALSE
}

# Names of the built-in types that a class derives from.
builtin_ancestors <- function(cls) {
  unlist(lapply(.subset2(cls, "mro"), function(k) if (isTRUE(.subset2(k, "builtin"))) .subset2(k, "name")))
}

#' @rdname py_class
#' @export
py_issubclass <- function(cls, classinfo) subclass_of(cls, classinfo)

# `hooks = FALSE` skips a user-defined `__subclasscheck__`.
subclass_of <- function(cls, classinfo, hooks = TRUE) {
  if (inherits(classinfo, "pyrt_tuple")) classinfo <- classinfo$items
  if (is.list(classinfo)) {
    return(any(vapply(classinfo, function(ci) subclass_of(cls, ci, hooks), logical(1))))
  }
  hook <- if (hooks) metaclass_method(classinfo, "__subclasscheck__")
  if (!is.null(hook)) return(py_bool(hook(cls)))
  if (inherits(classinfo, "pyrt_class") && is_registered(cls, classinfo)) return(TRUE)
  for (type in list(cls, classinfo)) if (is_unsupported(type)) refuse_unsupported(type)
  if (is_namedtuple_type(cls)) cls <- namedtuple_base(cls)
  if (is_namedtuple_type(classinfo)) classinfo <- namedtuple_base(classinfo)
  target_name <- builtin_type_name(classinfo)
  sub_name <- builtin_type_name(cls)
  if (!is.null(sub_name)) {
    if (inherits(classinfo, "pyrt_class")) {
      subtypes <- get0("builtin_subtypes", envir = unwrap_cls(classinfo), inherits = FALSE)
      return(identical(cls_field(classinfo, "name"), "object") || sub_name %in% subtypes)
    }
    if (is.character(classinfo) && length(classinfo) == 1L) target_name <- classinfo
    if (identical(target_name, "dict") && sub_name %in% c("defaultdict", "Counter", "OrderedDict")) return(TRUE)
    return(identical(sub_name, target_name) || (sub_name == "bool" && identical(target_name, "int")))
  }
  if (!inherits(cls, "pyrt_class")) {
    py_raise("TypeError", "issubclass() arg 1 must be a class")
  }
  if (inherits(classinfo, "pyrt_class")) {
    subtypes <- get0("builtin_subtypes", envir = unwrap_cls(classinfo), inherits = FALSE)
    return(derives_from(unwrap_cls(cls), unwrap_cls(classinfo)) || any(subtypes %in% builtin_ancestors(unwrap_cls(cls))))
  }
  if (!is.null(target_name)) return(target_name %in% builtin_ancestors(unwrap_cls(cls)))
  if (is.character(classinfo) && length(classinfo) == 1L) {
    return(classinfo %in% cls_field(cls, "mro_names"))
  }
  FALSE
}

# ---- `type(obj)` ------------------------------------------------------------

# Name of a built-in type such as `int`, given the callable from `py_builtin()`.
builtin_type_name <- function(x) {
  if (is.function(x)) attr(x, "pyrt_type", exact = TRUE) else NULL
}

# Types that Python code can see but not name directly (`NoneType`, ...).
named_type <- function(name) {
  key <- paste0("type:", name)
  if (is.null(exc_class_cache[[key]])) {
    cls <- new.env(parent = emptyenv())
    cls$name <- name
    cls$bases <- list(py_object_class)
    cls$dict <- list()
    cls$mro <- list(cls, py_object_class)
    cls$mro_names <- c(name, "object")
    cls$builtin <- TRUE
    cls$new <- function(...) py_raise("TypeError", sprintf("cannot create '%s' instances", name))
    class(cls) <- "pyrt_class"
    exc_class_cache[[key]] <- cls
  }
  wrap_callable_class(exc_class_cache[[key]])
}

py_type <- function(x) {
  if (inherits(x, "pyrt_instance")) return(wrap_callable_class(unwrap_cls(x$`__class__`)))
  if (inherits(x, "pyrt_exception")) {
    if (!is.null(x$instance)) return(py_type(x$instance))
    return(make_builtin_exc_class(x$type))
  }
  if (inherits(x, "pyrt_class")) {
    meta <- get0("metaclass", envir = unwrap_cls(x), inherits = FALSE)
    return(if (is.null(meta)) py_builtin("type") else wrap_callable_class(meta))
  }
  if (!is.null(builtin_type_name(x))) return(py_builtin("type"))
  if (is.null(x)) return(named_type("NoneType"))
  if (!is.null(ctor <- namedtuple_type(x))) return(ctor)
  for (nm in collections_types) if (inherits(x, paste0("pyrt_", nm))) return(type_object(nm))
  for (nm in c("bool", "int", "float", "complex", "str", "bytes", "bytearray", "memoryview", "list", "tuple", "dict",
               "frozenset", "set", "range", "slice")) {
    if (py_isinstance(x, nm)) return(py_builtin(nm))
  }
  if (inherits(x, "pyrt_ellipsis")) return(named_type("ellipsis"))
  if (inherits(x, "pyrt_generator")) return(named_type("generator"))
  if (inherits(x, "pyrt_iterator")) return(named_type("iterator"))
  if (inherits(x, "pyrt_ndarray")) return(named_type("ndarray"))
  if (is.function(x)) return(named_type("function"))
  named_type(sub("^pyrt_", "", class(x)[[1L]]))
}

# A built-in type without any values in `pyrt`. `isinstance()` is always `False`.
unsupported_type <- function(name) {
  cls <- named_type(name)
  assign("new", function(...) refuse_unsupported(sprintf("'%s'", name)), envir = unwrap_cls(cls))
  wrap_callable_class(unwrap_cls(cls))
}

# Name of an object's type for error messages.
type_label <- function(x) {
  ty <- py_type(x)
  if (is_namedtuple_type(ty)) return(attr(ty, "__name__"))
  nm <- builtin_type_name(ty)
  if (is.null(nm)) cls_field(ty, "name") else nm
}

# Attributes of an exception held as an R condition.
raise_no_attribute <- function(cls, attr) {
  module <- get0("module", envir = cls, inherits = FALSE)
  py_raise("AttributeError", sprintf(
    "'%s%s' object has no attribute '%s'", if (identical(module, "_io")) "_io." else "", .subset2(cls, "name"), attr
  ))
}

exc_getattr <- function(exc, attr) {
  if (!is.null(exc$instance)) {
    return(list(found = TRUE, value = py_getattr(exc$instance, attr)))
  }
  args <- exc$args
  nth <- function(i) if (length(args) >= i) args[[i]] else NULL
  found <- function(value) list(found = TRUE, value = value)
  link <- function(e) found(if (is.null(e)) NULL else py_exc_value(e))
  is_a <- function(type) type %in% class(exc)
  switch(attr,
    args = return(found(py_tuple(shown_exc_args(args, is_a("OSError"))))),
    `__class__` = return(found(py_type(exc))),
    `__cause__` = return(link(exc$`__cause__`)),
    `__context__` = return(link(exc$`__context__`)),
    `__traceback__` = return(found(NULL)),
    with_traceback = return(found(function(tb) exc)),
    value = if (is_a("StopIteration")) return(found(exc$value)),
    code = if (is_a("SystemExit")) return(found(nth(1L))),
    errno = if (is_a("OSError")) return(found(if (length(args) >= 2L) nth(1L))),
    strerror = if (is_a("OSError")) return(found(nth(2L))),
    filename = if (is_a("OSError")) return(found(nth(3L)))
  )
  list(found = FALSE, value = NULL)
}

#' @rdname py_class
#' @export
py_unpack_kwargs <- function(kwargs) {
  mapping <- as_mapping(kwargs)
  if (is.list(mapping)) return(mapping)
  if (!inherits(mapping, "pyrt_dict")) {
    py_raise("TypeError", sprintf("argument after ** must be a mapping, not %s", type_label(kwargs)))
  }
  keys <- lapply(mapping$.keys, data_of)
  if (!all(vapply(keys, is.character, logical(1)))) py_raise("TypeError", "keywords must be strings")
  stats::setNames(mapping$.vals, as.character(keys))
}

#' @rdname py_class
#' @export
py_call <- function(obj, args = list(), kwargs = list()) {
  pos <- if (inherits(args, c("pyrt_list", "pyrt_tuple", "pyrt_instance"))) coerce_items(args) else as.list(args)
  kwargs <- as_mapping(kwargs)
  kw <- if (inherits(kwargs, "pyrt_dict")) {
    stats::setNames(kwargs$.vals, vapply(kwargs$.keys, as.character, character(1)))
  } else {
    as.list(kwargs)
  }
  all_args <- c(pos, kw)
  if (inherits(obj, "pyrt_instance")) {
    cfn <- py_getattr_default(obj, "__call__", NULL)
    if (is.null(cfn)) py_raise("TypeError", sprintf("'%s' object is not callable", type_label(obj)))
    return(do.call(cfn, all_args, quote = TRUE))
  }
  if (!is.function(obj)) {
    py_raise("TypeError", sprintf("'%s' object is not callable", type_label(obj)))
  }
  do.call(obj, all_args, quote = TRUE)
}

# ---- Context manager (`with mgr as v:`) -------------------------------------

#' @rdname py_class
#' @export
py_with <- function(mgr, body) {
  enter_fn <- py_getattr(mgr, "__enter__")
  exit_fn <- py_getattr(mgr, "__exit__")
  val <- enter_fn()
  exited <- FALSE
  on.exit({
    if (!exited) exit_fn(NULL, NULL, NULL)
  }, add = TRUE)

  raised <- NULL
  res <- tryCatch(
    if (length(formals(body)) == 0L) body() else body(val),
    error = function(e) {
      raised <<- e
      NULL
    }
  )
  exited <- TRUE
  if (!is.null(raised)) {
    exc_type <- if (!is.null(raised$type)) raised$type else class(raised)[[1L]]
    suppressed <- py_bool(exit_fn(exc_type, raised, NULL))
    if (!suppressed) stop(raised)
    return(invisible(NULL))
  }
  exit_fn(NULL, NULL, NULL)
  res
}
