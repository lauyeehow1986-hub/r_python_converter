# Annotations of functions and classes, and the types in them.
#
# Generated code has them only if the package reads annotations somewhere.

# `annotate`, whose dictionary Python code may change.
remember_annotations <- function(annotate) {
  if (is.null(annotate) || !is.null(attr(annotate, "remembers", exact = TRUE))) return(annotate)
  shown <- NULL
  structure(function(hints = FALSE) {
    if (hints) return(annotate(TRUE))
    if (is.null(shown)) shown <<- annotate(FALSE)
    shown
  }, remembers = TRUE)
}

# The function that gives the annotations of a function or class, or `NULL`.
annotate_of <- function(x) {
  if (inherits(x, "pyrt_class")) {
    env <- unwrap_cls(x)
    if (!is.null(annotate <- get0("annotate", envir = env, inherits = FALSE))) return(annotate)
    annotate <- remember_annotations(.subset2(env, "dict")[[".py_annotate"]])
    if (!is.null(annotate)) env$annotate <- annotate
    return(annotate)
  }
  if (is_bound_method(x)) x <- method_func(x)
  attr(x, ".py_annotate", exact = TRUE)
}

annotations_of <- function(x) {
  annotate <- annotate_of(x)
  if (is.null(annotate)) py_dict() else annotate()
}

# `typing.get_type_hints()`
get_type_hints <- function(obj, globalns = NULL, localns = NULL, include_extras = FALSE) {
  if (!is.function(obj) && !inherits(obj, "pyrt_class") && !py_builtin_callable(obj)) {
    py_raise("TypeError", sprintf("%s is not a module, class, method, or function.", py_repr(obj)))
  }
  hints_of <- function(x) {
    # Annotations that Python code replaced.
    own <- if (inherits(x, "pyrt_class")) {
      .subset2(unwrap_cls(x), "dict")[["__annotations__"]]
    } else if (is.function(x) && !is.null(store <- function_store(x))) {
      get0("__annotations__", envir = store, inherits = FALSE)
    }
    if (!is.null(own)) return(own)
    annotate <- annotate_of(x)
    if (is.null(annotate)) py_dict() else annotate(TRUE)
  }
  sources <- if (inherits(obj, "pyrt_class")) rev(.subset2(unwrap_cls(obj), "mro")) else list(obj)
  out <- py_dict()
  for (source in sources) {
    hints <- hints_of(source)
    for (key in hints$.keys) {
      type <- hints$get(key)
      if (is.null(type)) type <- named_type("NoneType")
      out$set(key, if (py_bool(include_extras)) type else without_extras(type))
    }
  }
  out
}

# `Annotated[int, "x"]` as `int`, also inside other types.
without_extras <- function(type) {
  if (!is_generic_alias(type)) return(type)
  form <- instance_value(type, "_form")
  if (!is.null(form) && form$name %in% c("Annotated", "Required", "NotRequired", "ReadOnly")) {
    return(without_extras(py_collect(own_value(type, "__args__"))[[1L]]))
  }
  args <- py_collect(own_value(type, "__args__"))
  changed <- lapply(args, without_extras)
  if (identical(args, changed)) return(type)
  out <- new_instance(unwrap_cls(py_type(type)))
  for (name in ls(type$`__dict__`, all.names = TRUE)) assign(name, get(name, envir = type$`__dict__`), envir = out$`__dict__`)
  assign("__args__", py_tuple(changed), envir = out$`__dict__`)
  out
}

instance_value <- function(x, name) get0(name, envir = x$`__dict__`, inherits = FALSE)

# ---- Types with parameters ----------------------------------------------------

# A name of `typing` that is not a class.
typing_form <- function(name, text = paste0("typing.", name)) {
  structure(list(name = name, text = text, `__name__` = name, `__module__` = "typing"), class = "pyrt_typing_form")
}

#' Type parameters and type aliases
#'
#' Generated code calls `py_type_param()` for the parameters of definitions
#' such as `def first[T](xs)` and `class Stack[T]`, and `py_type_alias()` for
#' `type Pair = tuple[int, int]`.
#'
#' @param kind `"TypeVar"`, `"ParamSpec"` or `"TypeVarTuple"`.
#' @param name The name.
#' @param bound A function without arguments that gives the bound, or a tuple of
#'   constraints. Python evaluates it when `__bound__` is first read.
#' @param value A function without arguments that gives the type.
#' @param type_params A tuple of the parameters of the alias.
#' @returns An object for the type parameter or the alias.
#' @examples
#' py_type_param("TypeVar", "T")
#' pair <- py_type_alias("Pair", function() py_builtin("tuple"))
#' py_getattr(pair, "__value__")
#' @export
py_type_param <- function(kind, name, bound = NULL) type_variable(kind, name, name, bound)

type_variable <- function(kind, name, text, bound = NULL) {
  out <- typing_form(name, text)
  out$kind <- kind
  out$bound <- bound
  out
}

# `__bound__` or `__constraints__`.
type_param_limit <- function(param, attr) {
  limit <- if (!is.null(param$bound)) param$bound()
  if (inherits(limit, "pyrt_tuple") == (attr == "__constraints__")) return(limit)
  if (attr == "__constraints__") py_tuple(list())
}

#' @rdname py_type_param
#' @export
py_type_alias <- function(name, value, type_params = py_tuple(list())) {
  out <- new_instance(unwrap_cls(py_stdlib("typing")$TypeAliasType))
  assign(".value", value, envir = out)
  set_instance_attr(out, "__name__", name)
  set_instance_attr(out, "__type_params__", type_params)
  set_instance_attr(out, "__module__", calling_module_name())
  out
}

type_alias_class <- function() {
  py_class("TypeAliasType", list(), list(
    `__new__` = function(cls, name, value, type_params = py_tuple(list())) {
      force(value)
      py_type_alias(name, function() value, type_params)
    },
    `__value__` = py_property(function(self) .subset2(self, ".value")()),
    `__repr__` = function(self) own_value(self, "__name__"),
    `__getitem__` = function(self, key) {
      if (length(own_value(self, "__type_params__")$items) == 0L) {
        py_raise("TypeError", "Only generic type aliases are subscriptable")
      }
      get("GenericAlias", envir = py_stdlib("_types"))(self, key)
    },
    `__or__` = function(self, other) if (is_type_like(other)) make_union(self, other) else not_implemented,
    `__ror__` = function(self, other) if (is_type_like(other)) make_union(other, self) else not_implemented
  ))
}

# `types.UnionType`, which is also `typing.Union`.
union_type <- function() {
  type <- named_type("Union")
  assign("shown_name", "typing.Union", envir = unwrap_cls(type))
  type
}

is_union_form <- function(x) {
  if (inherits(x, "pyrt_typing_form")) return(x$name == "Optional")
  inherits(x, "pyrt_class") && isTRUE(cls_field(x, "builtin")) && cls_field(x, "name") == "Union"
}

is_generic_alias <- function(x) inherits(x, "pyrt_inst_GenericAlias")

wrap_type <- function(type) if (inherits(type, "pyrt_class")) wrap_callable_class(unwrap_cls(type)) else type

# How the text of a type with parameters shows a type.
type_text <- function(x) {
  if (is.null(x)) return("None")
  if (inherits(x, "pyrt_ellipsis")) return("...")
  name <- builtin_type_name(x)
  if (!is.null(name)) return(if (name %in% collections_types) paste0("collections.", name) else name)
  if (inherits(x, "pyrt_list")) {
    return(sprintf("[%s]", paste(vapply(py_collect(x), type_text, character(1)), collapse = ", ")))
  }
  if (inherits(x, "pyrt_class")) {
    if (cls_field(x, "name") == "NoneType") return("None")
    return(paste0(py_getattr(x, "__module__"), ".", py_getattr(x, "__qualname__")))
  }
  py_repr(x)
}

# Built-in types that forms of `typing` stand for.
form_origin <- function(form) {
  type <- switch(form$name,
    List = "list", Dict = "dict", Tuple = "tuple", Set = "set", FrozenSet = "frozenset", Type = "type",
    DefaultDict = "defaultdict", OrderedDict = "OrderedDict", Counter = "Counter", Deque = "deque"
  )
  if (is.null(type)) form else type_object(type)
}

#' A type with parameters in an annotation
#'
#' Generated code calls `py_type_hint()` for annotations such as `list[int]`
#' in packages that read annotations.
#'
#' @param x A type, such as `list` or `typing.Optional`.
#' @param key The part in brackets.
#' @returns A union for `Optional` and `Union`. Otherwise an object with the
#'   attributes `__origin__` and `__args__`.
#' @examples
#' py_type_hint(py_builtin("list"), py_builtin("int"))
#' @export
py_type_hint <- function(x, key) {
  if (is_union_form(x)) {
    types <- if (inherits(x, "pyrt_typing_form")) list(key, NULL) else if (inherits(key, "pyrt_tuple")) py_collect(key) else list(key)
    if (length(types) == 0L) py_raise("TypeError", "Cannot take a Union of no types.")
    return(Reduce(make_union, types, accumulate = FALSE))
  }
  if (inherits(x, "pyrt_class") && !is.null(own <- class_getattr(x, "__class_getitem__", NULL))) return(own(key))
  if (!is_generic(x) && !inherits(x, "pyrt_class")) {
    return(py_getitem(x, key))
  }
  alias <- get("GenericAlias", envir = py_stdlib("_types"))
  # `typing.Iterable` is `collections.abc.Iterable` with another name.
  typing_name <- attr(x, "typing_name", exact = TRUE)
  if (!is.null(typing_name)) {
    out <- alias(wrap_type(x), key)
    assign("_form", typing_form(typing_name), envir = out$`__dict__`)
    return(out)
  }
  if (!inherits(x, "pyrt_typing_form")) return(alias(x, key))
  # A name in quotes is a type that is defined later.
  if (!(x$name %in% c("Literal", "Annotated"))) {
    key <- if (inherits(key, "pyrt_tuple")) py_tuple(lapply(py_collect(key), forward_ref)) else forward_ref(key)
  }
  out <- alias(form_origin(x), key)
  assign("_form", x, envir = out$`__dict__`)
  if (x$name == "Annotated") {
    parts <- py_collect(key)
    assign("__origin__", parts[[1L]], envir = out$`__dict__`)
    assign("__metadata__", py_tuple(parts[-1L]), envir = out$`__dict__`)
  }
  assign("__module__", "typing", envir = out$`__dict__`)
  out
}

forward_ref <- function(type) if (is.character(type)) get("ForwardRef", envir = py_stdlib("typing"))(type) else type

forward_ref_class <- function() {
  cls <- py_class("ForwardRef", dict = list(
    `__module__` = "typing",
    `__init__` = function(self, arg, module = NULL, owner = NULL, is_argument = TRUE, is_class = FALSE) {
      if (!is.character(arg)) {
        py_raise("TypeError", paste("Forward reference must be a string -- got", py_repr(arg)))
      }
      values <- list(
        `__forward_arg__` = arg, `__forward_module__` = module, `__owner__` = owner,
        `__forward_is_argument__` = is_argument, `__forward_is_class__` = is_class
      )
      for (name in names(values)) set_instance_attr(self, name, values[[name]])
      py_none()
    },
    `__eq__` = function(self, other) {
      if (!py_isinstance(other, cls)) return(py_builtin("NotImplemented"))
      all(vapply(c("__forward_arg__", "__forward_module__", "__owner__", "__forward_is_class__"), function(name) {
        isTRUE(py_eq(instance_value(self, name), instance_value(other, name)))
      }, logical(1)))
    },
    `__hash__` = function(self) py_builtin_hash(instance_value(self, "__forward_arg__")),
    `__repr__` = function(self) {
      module <- instance_value(self, "__forward_module__")
      sprintf(
        "ForwardRef(%s%s)", py_repr(instance_value(self, "__forward_arg__")),
        if (is.null(module)) "" else paste0(", module=", py_repr(module))
      )
    }
  ))
  set_class_attr(cls, "__slots__", py_tuple(list(
    "__forward_is_argument__", "__forward_is_class__", "__forward_module__", "__weakref__", "__arg__", "__globals__",
    "__extra_names__", "__code__", "__ast_node__", "__cell__", "__owner__", "__stringifier_dict__",
    "__resolved_str_cache__"
  )))
  cls
}

# ---- `f.__code__` --------------------------------------------------------------

code_object <- function(fn, sig) {
  code <- body(fn)
  last <- if (is.call(code)) code[[length(code)]]
  maker <- if (is.call(last)) sub("^pyrt::", "", paste(deparse(last[[1L]]), collapse = "")) else ""
  generator_flag <- switch(maker, py_generator = 32L, py_coroutine = 128L, py_async_generator = 512L, 0L)
  file <- get0("__file__", envir = environment(fn), mode = "character")
  out <- new_code_object(
    sig$qualname, 3L + 4L * sig$vararg + 8L * sig$kwarg + generator_flag,
    co_argcount = length(sig$names),
    co_posonlyargcount = sum(sig$only_positional),
    co_kwonlyargcount = length(sig$keyword_only),
    # Only the parameters, not the other local variables.
    co_varnames = py_tuple(as.list(c(
      sig$names, sig$keyword_only, if (sig$vararg) sig$variable("args"), if (sig$kwarg) sig$variable("kwargs")
    ))),
    co_filename = if (is.null(file)) "<string>" else file
  )
  # Only recorded in packages whose own code reads it.
  line <- attr(fn, ".py_line", exact = TRUE)
  if (!is.null(line)) assign("co_firstlineno", line, envir = out$`__dict__`)
  out
}

new_code_object <- function(qualname, flags, ...) {
  out <- new_instance(unwrap_cls(named_type("code")))
  fields <- list(co_name = sub("^.*[.]", "", qualname), co_qualname = qualname, co_flags = flags, ...)
  for (name in names(fields)) assign(name, fields[[name]], envir = out$`__dict__`)
  out
}
