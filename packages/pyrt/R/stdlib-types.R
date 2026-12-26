# `types`: names for the types of built-in objects, and tools to make classes.

# Built-in class whose instances are R objects that `make` creates.
constructible_type <- function(name, make) {
  env <- unwrap_cls(named_type(name))
  assign("new", make, envir = env)
  env
}

module_class <- function() {
  env <- constructible_type("module", function(name, doc = NULL) {
    mod <- make_mod_env(`__name__` = name)
    for (field in c("__loader__", "__package__", "__spec__")) assign(field, NULL, envir = mod)
    assign("__doc__", doc, envir = mod)
    mod
  })
  # Instances of subclasses keep the variables of the module in `__dict__`.
  env$dict$`__init__` <- function(self, name, doc = NULL) {
    set_instance_attr(self, "__name__", name)
    set_instance_attr(self, "__doc__", doc)
    for (field in c("__package__", "__loader__", "__spec__")) set_instance_attr(self, field, NULL)
    py_none()
  }
  env$dict$`__repr__` <- function(self) sprintf("<module %s>", py_repr(py_getattr(self, "__name__", "?")))
  env$dict$`__dir__` <- function(self) py_list(as.list(names(.subset2(self, "__dict__"))))
  env
}

method_class <- function() {
  constructible_type("method", function(func, instance) {
    if (!py_builtin_callable(func)) py_raise("TypeError", "first argument must be callable")
    if (is.null(instance)) py_raise("TypeError", "instance must not be None")
    bound_method(func, instance)
  })
}

# ---- `int | str` -------------------------------------------------------------

is_type_like <- function(x) {
  is.null(x) || inherits(x, c("pyrt_class", "pyrt_union", "pyrt_typing_form")) || is_generic_alias(x) ||
    inherits(x, "pyrt_inst_TypeAliasType") || is_namedtuple_type(x) || !is.null(builtin_type_name(x))
}

make_union <- function(x, y) {
  parts <- function(z) if (inherits(z, "pyrt_union")) unclass(z) else list(if (is.null(z)) named_type("NoneType") else z)
  out <- list()
  for (type in c(parts(x), parts(y))) {
    if (!any(vapply(out, py_eq, logical(1), type))) out <- c(out, list(type))
  }
  if (length(out) == 1L) out[[1L]] else structure(out, class = "pyrt_union")
}

same_union <- function(x, y) {
  if (!inherits(x, "pyrt_union") || !inherits(y, "pyrt_union") || length(x) != length(y)) return(FALSE)
  all(vapply(unclass(x), function(type) any(vapply(unclass(y), py_eq, logical(1), type)), logical(1)))
}

#' @export
format.pyrt_union <- function(x, ...) {
  label <- function(type) {
    name <- builtin_type_name(type)
    if (!is.null(name)) return(name)
    if (!inherits(type, "pyrt_class")) return(py_repr(type))
    name <- cls_field(type, "name")
    if (name == "NoneType") return("None")
    if (isTRUE(cls_field(type, "builtin"))) name else paste0(py_getattr(type, "__module__"), ".", name)
  }
  paste(vapply(unclass(x), label, character(1)), collapse = " | ")
}

#' @export
print.pyrt_union <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

# ---- Making classes ----------------------------------------------------------

resolve_bases <- function(bases) {
  updated <- FALSE
  out <- list()
  for (base in py_collect(bases)) {
    entries <- if (!is_type_like(base)) py_getattr_default(base, "__mro_entries__", NULL)
    if (is.null(entries)) {
      out <- c(out, list(base))
    } else {
      updated <- TRUE
      found <- entries(bases)
      if (!inherits(found, "pyrt_tuple")) py_raise("TypeError", "__mro_entries__ must return a tuple")
      out <- c(out, py_collect(found))
    }
  }
  if (updated) py_tuple(out) else bases
}

prepare_class <- function(name, bases = py_tuple(), kwds = NULL) {
  kwds <- if (is.null(kwds)) py_dict() else as_mapping(kwds)$copy()
  meta <- if (py_in("metaclass", kwds)) {
    kwds$pop("metaclass")
  } else if (py_len(bases) > 0L) {
    py_type(py_collect(bases)[[1L]])
  } else {
    py_builtin("type")
  }
  if (py_isinstance(meta, py_builtin("type"))) {
    envs <- lapply(py_collect(bases), as_base, name = name)
    meta <- derived_metaclass(meta, envs)
    meta <- if (same_class(meta, builtin_base("type"))) py_builtin("type") else wrap_callable_class(meta)
  }
  prepare <- if (inherits(meta, "pyrt_class")) py_getattr_default(meta, "__prepare__", NULL)
  ns <- if (is.null(prepare)) py_dict() else do.call(prepare, c(list(name, bases), keyword_args(kwds)), quote = TRUE)
  py_tuple(list(meta, ns, kwds))
}

keyword_args <- function(mapping) stats::setNames(mapping$.vals, vapply(mapping$.keys, py_str, character(1)))

new_class <- function(name, bases = py_tuple(), kwds = NULL, exec_body = NULL) {
  resolved <- resolve_bases(bases)
  prepared <- prepare_class(name, resolved, kwds)$items
  ns <- prepared[[2L]]
  if (!is.null(exec_body)) exec_body(ns)
  if (!identical(resolved, bases)) py_setitem(ns, "__orig_bases__", bases)
  do.call(prepared[[1L]], c(list(name, resolved, ns), keyword_args(prepared[[3L]])), quote = TRUE)
}

get_original_bases <- function(cls) {
  if (!is_type_like(cls) || is.null(cls)) {
    py_raise("TypeError", sprintf("Expected an instance of type, not %s", py_repr(type_label(cls))))
  }
  own <- if (inherits(cls, "pyrt_class")) .subset2(unwrap_cls(cls), "dict")[["__orig_bases__"]]
  if (is.null(own)) py_getattr(cls, "__bases__") else own
}

# Like `property`, but an attribute of the class itself is looked up elsewhere.
dynamic_class_attribute <- function() {
  part <- function(self, name) own_value(self, name)
  changed <- function(field) {
    force(field)
    function(self, fn) {
      parts <- lapply(c("fget", "fset", "fdel", "__doc__"), part, self = self)
      parts[field] <- list(fn)
      do.call(py_type(self), parts, quote = TRUE)
    }
  }
  py_class("DynamicClassAttribute", dict = list(
    `__init__` = function(self, fget = NULL, fset = NULL, fdel = NULL, doc = NULL) {
      py_setattr(self, "fget", fget)
      py_setattr(self, "fset", fset)
      py_setattr(self, "fdel", fdel)
      py_setattr(self, "__doc__", if (is.null(doc)) py_getattr(fget, "__doc__", NULL) else doc)
      py_setattr(self, "overwrite_doc", is.null(doc))
      py_setattr(self, "__isabstractmethod__", is_abstract_member(fget))
      py_none()
    },
    `__get__` = function(self, instance, ownerclass = NULL) {
      if (is.null(instance)) {
        if (part(self, "__isabstractmethod__")) return(self)
        py_raise("AttributeError")
      }
      if (is.null(part(self, "fget"))) py_raise("AttributeError", "unreadable attribute")
      part(self, "fget")(instance)
    },
    `__set__` = function(self, instance, value) {
      if (is.null(part(self, "fset"))) py_raise("AttributeError", "can't set attribute")
      part(self, "fset")(instance, value)
      py_none()
    },
    `__delete__` = function(self, instance) {
      if (is.null(part(self, "fdel"))) py_raise("AttributeError", "can't delete attribute")
      part(self, "fdel")(instance)
      py_none()
    },
    getter = changed(1L), setter = changed(2L), deleter = changed(3L)
  ))
}

simple_namespace_class <- function() {
  own <- function(self) py_getattr(self, "__dict__")
  py_class("SimpleNamespace", dict = list(
    `__init__` = function(.self, ...) {
      self <- .self
      vals <- list(...)
      given <- if (is.null(names(vals))) rep("", length(vals)) else names(vals)
      if (sum(!nzchar(given)) > 1L) {
        py_raise("TypeError", sprintf("SimpleNamespace expected at most 1 argument, got %d", sum(!nzchar(given))))
      }
      for (mapping in vals[!nzchar(given)]) {
        for (pair in py_collect(py_builtin("dict")(mapping)$items())) {
          pair <- py_collect(pair)
          set_instance_attr(self, pair[[1L]], pair[[2L]])
        }
      }
      for (nm in given[nzchar(given)]) set_instance_attr(self, nm, vals[[nm]])
      py_none()
    },
    `__repr__` = function(self) {
      d <- own(self)
      name <- cls_field(py_type(self), "name")
      sprintf("%s(%s)", if (name == "SimpleNamespace") "namespace" else name, paste0(
        unlist(d$.keys), rep("=", length(d$.keys)), vapply(d$.vals, py_repr, character(1)), collapse = ", "
      ))
    },
    `__eq__` = function(self, other) {
      if (!same_class(unwrap_cls(self$`__class__`), unwrap_cls(py_type(other)))) return(not_implemented)
      py_eq(own(self), own(other))
    },
    `__replace__` = function(.self, ...) {
      out <- py_type(.self)()
      for (values in list(own(.self), named_list_dict(list(...)))) {
        for (key in values$.keys) set_instance_attr(out, key, values$get(key))
      }
      out
    }
  ))
}

type_module_members <- function() {
  builtin_function <- named_type("builtin_function_or_method")
  plain <- c(
    FunctionType = "function", LambdaType = "function", CodeType = "code", CellType = "cell",
    GeneratorType = "generator", CoroutineType = "coroutine", AsyncGeneratorType = "async_generator",
    WrapperDescriptorType = "wrapper_descriptor", MethodWrapperType = "method-wrapper",
    MethodDescriptorType = "method_descriptor", ClassMethodDescriptorType = "classmethod_descriptor",
    TracebackType = "traceback", FrameType = "frame", FrameLocalsProxyType = "FrameLocalsProxy",
    GetSetDescriptorType = "getset_descriptor", MemberDescriptorType = "member_descriptor",
    EllipsisType = "ellipsis", NoneType = "NoneType", NotImplementedType = "NotImplementedType",
    CapsuleType = "PyCapsule", UnionType = "Union"
  )
  c(lapply(plain, named_type), list(
    BuiltinFunctionType = builtin_function,
    BuiltinMethodType = builtin_function,
    MethodType = wrap_callable_class(method_class()),
    ModuleType = wrap_callable_class(module_class()),
    MappingProxyType = mapping_proxy_class(shared_abc_types()$Mapping),
    GenericAlias = generic_alias_class(),
    SimpleNamespace = simple_namespace_class()
  ))
}

build_internal_types_module <- function() module_from_list(type_module_members())

build_types_module <- function() {
  internal <- as.list.environment(py_stdlib("_types"))
  module_from_list(c(internal, list(
    new_class = new_class,
    resolve_bases = resolve_bases,
    prepare_class = prepare_class,
    get_original_bases = get_original_bases,
    DynamicClassAttribute = dynamic_class_attribute(),
    coroutine = function(func) {
      update_wrapper(function(...) {
        res <- func(...)
        # Such a generator can be awaited.
        if (inherits(res, "pyrt_generator")) res$.awaitable <- TRUE
        res
      }, func)
    }
  )))
}

# ---- `abc` -------------------------------------------------------------------

abc_state <- new.env(parent = emptyenv())
abc_state$token <- 0L

register_virtual <- function(cls, subclass) {
  env <- unwrap_cls(cls)
  if (!is_type_like(subclass) || is.null(subclass)) py_raise("TypeError", "Can only register classes")
  if (py_issubclass(subclass, cls)) return(subclass)
  if (inherits(subclass, "pyrt_class") && derives_from(env, unwrap_cls(subclass))) {
    py_raise("RuntimeError", "Refusing to create an inheritance cycle")
  }
  known <- get0("registered", envir = env, inherits = FALSE)
  assign("registered", c(known, list(unwrap_cls(subclass))), envir = env)
  abc_state$token <- abc_state$token + 1L
  subclass
}

build_abc_module <- function() {
  meta <- wrap_callable_class(abc_meta_class())
  # Abstract, whatever they wrap.
  deprecated <- function(name, base) {
    py_class(name, bases = list(py_builtin(base)), dict = list(`__isabstractmethod__` = TRUE))
  }
  make_mod_env(
    ABC = py_class("ABC", dict = list(`__slots__` = py_tuple(list())), kwds = list(metaclass = meta)),
    ABCMeta = meta,
    abstractmethod = function(funcobj) {
      attr(funcobj, "__isabstractmethod__") <- TRUE
      funcobj
    },
    abstractproperty = deprecated("abstractproperty", "property"),
    abstractclassmethod = deprecated("abstractclassmethod", "classmethod"),
    abstractstaticmethod = deprecated("abstractstaticmethod", "staticmethod"),
    get_cache_token = function() abc_state$token,
    # The abstract methods of a class are always worked out when asked for.
    update_abstractmethods = function(cls) cls
  )
}

# What CPython implements in C for `ABCMeta`.
build_internal_abc_module <- function() {
  make_mod_env(
    get_cache_token = function() abc_state$token,
    `_abc_init` = function(cls) {
      assign("checks_abstract", TRUE, envir = unwrap_cls(cls))
      py_none()
    },
    `_abc_register` = register_virtual,
    `_abc_instancecheck` = function(cls, instance) instance_of(instance, cls, hooks = FALSE),
    `_abc_subclasscheck` = function(cls, subclass) subclass_of(subclass, cls, hooks = FALSE),
    `_get_dump` = unsupported_name("'_abc._get_dump'"),
    `_reset_registry` = function(cls) {
      assign("registered", NULL, envir = unwrap_cls(cls))
      py_none()
    },
    `_reset_caches` = function(cls) py_none()
  )
}

# ---- `globals()` -------------------------------------------------------------

#' The global variables of a Python module
#'
#' Generated code calls `py_globals()` for `globals()`.
#'
#' @param env Environment that holds the variables of the module.
#' @returns A `dict` that reads and changes the variables. Its keys are sorted:
#'   R does not record the order in which variables were created.
#' @examples
#' env <- new.env()
#' env$x <- 1L
#' py_getitem(py_globals(env), "x")
#' @export
py_globals <- function(env) {
  environment_dict(env, function() {
    names <- ls(env, all.names = TRUE)
    names[!startsWith(names, ".")]
  })
}

#' The local variables of a Python function or class
#'
#' Generated code calls `py_locals()` for `locals()`.
#'
#' @param env Frame of the function, or the frame that builds the class.
#' @param names For a function, the names of its variables. For a class, the
#'   name of the R list that holds its attributes.
#' @param free Names of the variables that the function uses from the functions
#'   around it.
#' @param class_body Whether `names` is the name of such a list.
#' @returns A `dict`. In a function it is a copy of the variables that have a
#'   value. In the body of a class it reads and changes the attributes.
#' @examples
#' f <- function(x) {
#'   y <- 2L
#'   py_locals(environment(), c("x", "y", "z"))
#' }
#' f(1L)
#' @export
py_locals <- function(env, names, free = character(), class_body = FALSE) {
  if (!class_body) {
    values <- list()
    for (name in names) {
      # Parameters that have the name of a keyword of R, such as `function`, get another one.
      variable <- if (exists(name, envir = env, inherits = FALSE)) name else paste0(".py_var_", name)
      if (exists(variable, envir = env, inherits = FALSE)) values[name] <- list(get(variable, envir = env))
    }
    for (name in free) {
      frame <- parent.env(env)
      # The variables of the module are not among them.
      while (!identical(frame, emptyenv()) && !exists(".py_mod_env", envir = frame, inherits = FALSE) &&
             !exists(name, envir = frame, inherits = FALSE)) {
        frame <- parent.env(frame)
      }
      if (exists(name, envir = frame, inherits = FALSE)) values[name] <- list(get(name, envir = frame))
    }
    return(named_list_dict(values))
  }
  read <- function() {
    attrs <- get(names, envir = env, inherits = FALSE)
    attrs[!startsWith(names2(attrs), ".")]
  }
  change <- function(attrs) assign(names, attrs, envir = env)
  live_dict(
    keys = function() names2(read()),
    get_all = function() unname(read()),
    set = function(key, value) {
      attrs <- get(names, envir = env, inherits = FALSE)
      attrs[key] <- list(value)
      change(attrs)
    },
    remove = function(key) {
      attrs <- get(names, envir = env, inherits = FALSE)
      change(attrs[!(names2(attrs) %in% key)])
    }
  )
}
