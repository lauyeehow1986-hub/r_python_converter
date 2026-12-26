# Protocols: classes for which `isinstance()` compares members, not ancestors.

# The classes `typing.Generic` and `typing.Protocol`.
generic_type <- function(name) {
  cls <- py_class(name)
  env <- unwrap_cls(cls)
  env$generic <- TRUE
  env$fixed_attrs <- TRUE
  if (name == "Protocol") {
    env$checks_abstract <- TRUE
    env$protocol_root <- TRUE
  }
  cls
}

is_protocol <- function(cls) {
  isTRUE(get0("is_protocol", envir = unwrap_cls(cls), inherits = FALSE))
}

# A class is a protocol if it lists `Protocol` itself as a base class.
lists_protocol <- function(bases) {
  any(vapply(bases, function(base) isTRUE(get0("protocol_root", envir = base, inherits = FALSE)), logical(1)))
}

runtime_checkable <- function(cls) {
  if (!inherits(cls, "pyrt_class") || !is_protocol(cls)) {
    py_raise("TypeError", sprintf(
      "@runtime_checkable can be only applied to protocol classes, got %s", py_repr(cls)
    ))
  }
  assign("runtime_checkable", TRUE, envir = unwrap_cls(cls))
  cls
}

# Names in a class body that are not members of a protocol.
not_protocol_members <- c(
  "__abstractmethods__", "__annotations__", "__dict__", "__doc__", "__init__", "__module__", "__new__", "__slots__",
  "__subclasshook__", "__weakref__", "__class_getitem__", "__match_args__", "__static_attributes__",
  "__firstlineno__", "__qualname__", ".py_fields", ".py_kw_only", ".py_annotate"
)

protocol_members <- function(cls) {
  mro <- .subset2(unwrap_cls(cls), "mro")
  mro <- Filter(function(k) {
    !same_class(k, py_object_class) && !(.subset2(k, "name") %in% c("Protocol", "Generic"))
  }, mro)
  names <- unlist(lapply(mro, function(k) {
    dict <- .subset2(k, "dict")
    c(names(dict), dict[[".py_fields"]])
  }))
  sort(setdiff(unique(names), not_protocol_members), method = "radix")
}

# Members that are not methods, such as `name: str`.
protocol_data_members <- function(cls) {
  mro <- .subset2(unwrap_cls(cls), "mro")
  Filter(function(name) !is.function(find_in_mro(mro, name)$attr), protocol_members(cls))
}

need_runtime_checkable <- function(cls) {
  if (isTRUE(get0("runtime_checkable", envir = unwrap_cls(cls), inherits = FALSE))) return(invisible(NULL))
  py_raise("TypeError", "Instance and class checks can only be used with @runtime_checkable protocols")
}

# Looks for `name` without calling `__getattr__` or properties.
static_member <- function(obj, name) {
  if (inherits(obj, "pyrt_exception") && !is.null(obj$instance)) obj <- obj$instance
  if (!inherits(obj, "pyrt_instance")) {
    value <- py_getattr(obj, name, missing_sentinel_import)
    return(list(found = !identical(value, missing_sentinel_import), attr = value))
  }
  dict <- .subset2(obj, "__dict__")
  if (exists(name, envir = dict, inherits = FALSE)) return(list(found = TRUE, attr = get(name, envir = dict)))
  hit <- find_in_mro(cls_field(obj$`__class__`, "mro"), name)
  if (hit$found || !has_data(obj)) return(hit)
  static_member(data_of(obj), name)
}

follows_protocol <- function(obj, cls) {
  need_runtime_checkable(cls)
  data_members <- protocol_data_members(cls)
  for (name in protocol_members(cls)) {
    hit <- static_member(obj, name)
    # `name = None` says that a class does not support a method.
    if (!hit$found || (is_py_none(hit$attr) && !(name %in% data_members))) return(FALSE)
  }
  TRUE
}

class_follows_protocol <- function(cls, protocol) {
  need_runtime_checkable(protocol)
  data_members <- protocol_data_members(protocol)
  if (length(data_members) > 0L) {
    py_raise("TypeError", sprintf(
      "Protocols with non-method members don't support issubclass(). Non-method members: %s.",
      paste0("'", data_members, "'", collapse = ", ")
    ))
  }
  for (name in protocol_members(protocol)) {
    if (inherits(cls, "pyrt_class")) {
      hit <- find_in_mro(.subset2(unwrap_cls(cls), "mro"), name)
      if (!hit$found || is_py_none(hit$attr)) return(FALSE)
    } else if (is_py_none(py_getattr(cls, name, NULL))) {
      return(FALSE)
    }
  }
  TRUE
}
