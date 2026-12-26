# Methods that Python's abstract collections give to classes derived from them,
# and the collections built on top: `UserDict`, `UserList`, `ChainMap` and
# `MappingProxyType`.

abstract_method <- function(...) py_raise("NotImplementedError")
attr(abstract_method, "__isabstractmethod__") <- TRUE

required_methods <- function(...) {
  nms <- c(...)
  stats::setNames(rep(list(abstract_method), length(nms)), nms)
}

mapping_items <- function(x) {
  lapply(py_collect(x), function(key) py_tuple(list(key, py_getitem(x, key))))
}

as_plain_dict <- function(x) {
  if (inherits(data_of(x), "pyrt_dict")) return(data_of(x))
  out <- py_dict()
  for (key in py_collect(x)) out$set(key, py_getitem(x, key))
  out
}

is_mapping <- function(x) py_isinstance(x, shared_abc_types()$Mapping)
is_abstract_set <- function(x) py_isinstance(x, shared_abc_types()$Set)

mapping_mixin <- function() {
  c(required_methods("__getitem__", "__iter__", "__len__"), list(
    get = function(self, key, default = NULL) {
      tryCatch(py_getitem(self, key), KeyError = function(e) default)
    },
    `__contains__` = function(self, key) {
      tryCatch({
        py_getitem(self, key)
        TRUE
      }, KeyError = function(e) FALSE)
    },
    keys = function(self) mapping_view("KeysView", self),
    items = function(self) mapping_view("ItemsView", self),
    values = function(self) mapping_view("ValuesView", self),
    `__eq__` = function(self, other) {
      if (!is_mapping(other)) return(not_implemented)
      py_eq(as_plain_dict(self), as_plain_dict(other))
    }
  ))
}

# `update()` of a mapping: `other` is a mapping or an iterable of pairs.
update_mapping <- function(self, other, extra) {
  if (is_mapping(other)) {
    for (key in py_collect(other)) py_setitem(self, key, py_getitem(other, key))
  } else if (!is.null(other)) {
    for (pair in py_collect(other)) {
      pair <- py_collect(pair)
      py_setitem(self, pair[[1L]], pair[[2L]])
    }
  }
  for (nm in names(extra)) py_setitem(self, nm, extra[[nm]])
  py_none()
}

mutable_mapping_mixin <- function() {
  c(required_methods("__setitem__", "__delitem__"), list(
    pop = function(self, key, default = missing_sentinel) {
      if (!py_in(key, self)) {
        if (inherits(default, "pyrt_missing")) py_raise("KeyError", key)
        return(default)
      }
      value <- py_getitem(self, key)
      py_delitem(self, key)
      value
    },
    popitem = function(self) {
      keys <- py_collect(self)
      if (length(keys) == 0L) py_raise("KeyError")
      value <- py_getitem(self, keys[[1L]])
      py_delitem(self, keys[[1L]])
      py_tuple(list(keys[[1L]], value))
    },
    clear = function(self) {
      for (key in py_collect(self)) py_delitem(self, key)
      py_none()
    },
    update = function(.self, .other = NULL, ...) update_mapping(.self, .other, list(...)),
    setdefault = function(self, key, default = NULL) {
      if (py_in(key, self)) return(py_getitem(self, key))
      py_setitem(self, key, default)
      default
    }
  ))
}

sequence_mixin <- function() {
  c(required_methods("__getitem__", "__len__"), list(
    `__iter__` = function(self) {
      i <- -1L
      make_iterator(function() {
        i <<- i + 1L
        tryCatch(
          list(stopped = FALSE, value = py_getitem(self, i)),
          IndexError = function(e) list(stopped = TRUE, value = NULL)
        )
      })
    },
    `__contains__` = function(self, value) {
      for (item in py_collect(self)) if (py_eq(item, value)) return(TRUE)
      FALSE
    },
    `__reversed__` = function(self) {
      py_iter(py_list(lapply(rev(seq_len(py_len(self))) - 1L, function(i) py_getitem(self, i))))
    },
    index = function(self, value, start = 0L, stop = NULL) {
      n <- py_len(self)
      if (start < 0L) start <- max(n + start, 0L)
      if (is.null(stop)) stop <- n else if (stop < 0L) stop <- stop + n
      for (i in seq_len(max(min(stop, n) - start, 0L)) - 1L + start) {
        if (py_eq(py_getitem(self, as.integer(i)), value)) return(as.integer(i))
      }
      py_raise("ValueError")
    },
    count = function(self, value) {
      sum(vapply(py_collect(self), function(item) py_eq(item, value), logical(1)))
    }
  ))
}

mutable_sequence_mixin <- function() {
  extend <- function(self, values) {
    append <- py_getattr(self, "append")
    for (item in py_collect(values)) append(item)
    py_none()
  }
  pop <- function(self, index = -1L) {
    value <- py_getitem(self, index)
    py_delitem(self, index)
    value
  }
  c(required_methods("__setitem__", "__delitem__", "insert"), list(
    append = function(self, value) py_getattr(self, "insert")(py_len(self), value),
    extend = extend,
    pop = pop,
    remove = function(self, value) {
      py_delitem(self, py_getattr(self, "index")(value))
      py_none()
    },
    clear = function(self) {
      while (py_len(self) > 0L) pop(self)
      py_none()
    },
    reverse = function(self) {
      items <- rev(py_collect(self))
      for (i in seq_along(items)) py_setitem(self, i - 1L, items[[i]])
      py_none()
    },
    `__iadd__` = function(self, values) {
      extend(self, values)
      self
    }
  ))
}

set_mixin <- function() {
  from_items <- function(self, items) py_getattr(self, "_from_iterable")(py_list(items))
  has <- function(x, item) py_in(item, x)
  inside <- function(x, y) all(vapply(py_collect(x), has, logical(1), x = y))
  compare <- function(test) {
    function(self, other) if (is_abstract_set(other)) test(self, other) else not_implemented
  }
  combine <- function(items) {
    function(self, other) {
      if (!is_iterable(other)) return(not_implemented)
      other <- py_list(py_collect(other))
      from_items(self, items(self, other))
    }
  }
  both <- function(self, other) Filter(function(item) py_in(item, self), py_collect(other))
  only <- function(x, y) Filter(function(item) !py_in(item, y), py_collect(x))
  either <- function(self, other) c(py_collect(self), py_collect(other))
  exclusive <- function(self, other) c(only(self, other), only(other, self))
  c(required_methods("__contains__", "__iter__", "__len__"), list(
    `_from_iterable` = py_classmethod(function(cls, it) cls(it)),
    `__le__` = compare(function(x, y) py_len(x) <= py_len(y) && inside(x, y)),
    `__lt__` = compare(function(x, y) py_len(x) < py_len(y) && inside(x, y)),
    `__ge__` = compare(function(x, y) py_len(x) >= py_len(y) && inside(y, x)),
    `__gt__` = compare(function(x, y) py_len(x) > py_len(y) && inside(y, x)),
    `__eq__` = compare(function(x, y) py_len(x) == py_len(y) && inside(x, y)),
    `__and__` = combine(both), `__rand__` = combine(both),
    `__or__` = combine(either), `__ror__` = combine(either),
    `__sub__` = combine(only), `__rsub__` = combine(function(self, other) only(other, self)),
    `__xor__` = combine(exclusive), `__rxor__` = combine(exclusive),
    isdisjoint = function(self, other) !any(vapply(py_collect(other), has, logical(1), x = self))
  ))
}

mutable_set_mixin <- function() {
  add_all <- function(self, items) for (item in items) py_getattr(self, "add")(item)
  drop_all <- function(self, items) for (item in items) py_getattr(self, "discard")(item)
  c(required_methods("add", "discard"), list(
    remove = function(self, value) {
      if (!py_in(value, self)) py_raise("KeyError", value)
      py_getattr(self, "discard")(value)
      py_none()
    },
    pop = function(self) {
      items <- py_collect(self)
      if (length(items) == 0L) py_raise("KeyError")
      py_getattr(self, "discard")(items[[1L]])
      items[[1L]]
    },
    clear = function(self) {
      drop_all(self, py_collect(self))
      py_none()
    },
    `__ior__` = function(self, other) {
      add_all(self, py_collect(other))
      self
    },
    `__iand__` = function(self, other) {
      drop_all(self, Filter(function(item) !py_in(item, other), py_collect(self)))
      self
    },
    `__isub__` = function(self, other) {
      drop_all(self, py_collect(other))
      self
    },
    `__ixor__` = function(self, other) {
      other <- py_collect(other)
      shared <- vapply(other, function(item) py_in(item, self), logical(1))
      drop_all(self, other[shared])
      add_all(self, other[!shared])
      self
    }
  ))
}

is_iterable <- function(x) py_isinstance(x, shared_abc_types()$Iterable)

# ---- Collections built on the abstract ones ----------------------------------

own_value <- function(self, name) get(name, envir = self$`__dict__`, inherits = FALSE)

user_dict_class <- function(MutableMapping) {
  contents <- function(self) own_value(self, "data")
  py_class("UserDict", list(MutableMapping), list(
    `__init__` = function(.self, .dict = NULL, ...) {
      py_setattr(.self, "data", py_dict())
      py_getattr(.self, "update")(.dict, ...)
      py_none()
    },
    `__len__` = function(self) py_len(contents(self)),
    `__getitem__` = function(self, key) {
      if (!py_in(key, contents(self))) {
        missing_key <- special_method(self, "__missing__")
        if (!is.null(missing_key)) return(missing_key(key))
      }
      py_getitem(contents(self), key)
    },
    `__setitem__` = function(self, key, item) {
      py_setitem(contents(self), key, item)
      py_none()
    },
    `__delitem__` = function(self, key) {
      py_delitem(contents(self), key)
      py_none()
    },
    `__iter__` = function(self) py_iter(contents(self)),
    `__contains__` = function(self, key) py_in(key, contents(self)),
    `__repr__` = function(self) py_repr(contents(self)),
    get = function(self, key, default = NULL) if (py_in(key, self)) py_getitem(self, key) else default,
    copy = function(self) {
      out <- py_type(self)()
      py_getattr(out, "update")(self)
      out
    }
  ))
}

user_list_class <- function(MutableSequence) {
  contents <- function(self) own_value(self, "data")
  plain <- function(x) if (inherits(x, "pyrt_instance") && !has_data(x)) own_value(x, "data") else x
  remake <- function(self, value) py_type(self)(value)
  compare <- function(op) function(self, other) op(contents(self), plain(other))
  delegate <- function(name) function(.self, ...) py_getattr(contents(.self), name)(...)
  delegated <- c("append", "insert", "pop", "remove", "clear", "count", "index", "reverse", "sort")
  py_class("UserList", list(MutableSequence), c(
    list(
      `__init__` = function(self, initlist = NULL) {
        py_setattr(self, "data", py_list(if (is.null(initlist)) list() else py_collect(initlist)))
        py_none()
      },
      `__repr__` = function(self) py_repr(contents(self)),
      `__len__` = function(self) py_len(contents(self)),
      `__iter__` = function(self) py_iter(contents(self)),
      `__contains__` = function(self, item) py_in(item, contents(self)),
      `__getitem__` = function(self, i) {
        value <- py_getitem(contents(self), i)
        if (inherits(i, "pyrt_slice")) remake(self, value) else value
      },
      `__setitem__` = function(self, i, item) {
        py_setitem(contents(self), i, item)
        py_none()
      },
      `__delitem__` = function(self, i) {
        py_delitem(contents(self), i)
        py_none()
      },
      `__add__` = function(self, other) remake(self, py_add(contents(self), py_list(py_collect(other)))),
      `__radd__` = function(self, other) remake(self, py_add(py_list(py_collect(other)), contents(self))),
      `__mul__` = function(self, n) remake(self, py_mul(contents(self), n)),
      `__rmul__` = function(self, n) remake(self, py_mul(contents(self), n)),
      `__eq__` = compare(py_eq), `__lt__` = compare(py_lt), `__le__` = compare(py_le),
      `__gt__` = compare(py_gt), `__ge__` = compare(py_ge),
      extend = function(self, other) {
        contents(self)$extend(py_list(py_collect(other)))
        py_none()
      },
      copy = function(self) remake(self, contents(self))
    ),
    stats::setNames(lapply(delegated, delegate), delegated)
  ))
}

user_string_class <- function(Sequence) {
  contents <- function(self) own_value(self, "data")
  is_user_string <- function(x) inherits(x, "pyrt_instance") && "UserString" %in% cls_field(x$`__class__`, "mro_names")
  plain <- function(x) if (is_user_string(x)) contents(x) else x
  remake <- function(self, value) py_type(self)(value)
  compare <- function(op) function(self, other) op(contents(self), plain(other))
  call_method <- function(self, name, ...) do.call(py_getattr(contents(self), name), lapply(list(...), plain), quote = TRUE)
  same_type <- c(
    "capitalize", "casefold", "center", "expandtabs", "ljust", "lower", "lstrip", "removeprefix", "removesuffix",
    "replace", "rjust", "rstrip", "strip", "swapcase", "title", "translate", "upper", "zfill"
  )
  other_type <- c(
    "count", "encode", "endswith", "find", "format", "format_map", "index", "isalpha", "isalnum", "isascii",
    "isdecimal", "isdigit", "isidentifier", "islower", "isnumeric", "isprintable", "isspace", "istitle", "isupper",
    "join", "partition", "rfind", "rindex", "rpartition", "rsplit", "split", "splitlines", "startswith"
  )
  remade <- function(name) {
    force(name)
    function(.self, ...) remake(.self, call_method(.self, name, ...))
  }
  passed_on <- function(name) {
    force(name)
    function(.self, ...) call_method(.self, name, ...)
  }
  py_class("UserString", list(Sequence), c(
    list(
      `__init__` = function(self, seq) {
        py_setattr(self, "data", if (is_user_string(seq)) contents(seq) else py_str(seq))
        py_none()
      },
      `__str__` = function(self) py_str(contents(self)),
      `__repr__` = function(self) py_repr(contents(self)),
      `__int__` = function(self) py_int(contents(self)),
      `__float__` = function(self) py_builtin("float")(contents(self)),
      `__complex__` = function(self) py_builtin("complex")(contents(self)),
      `__hash__` = function(self) contents(self),
      `__len__` = function(self) py_len(contents(self)),
      `__contains__` = function(self, char) py_in(plain(char), contents(self)),
      `__getitem__` = function(self, index) remake(self, py_getitem(contents(self), index)),
      `__add__` = function(self, other) {
        other <- plain(other)
        remake(self, py_add(contents(self), if (is.character(data_of(other))) other else py_str(other)))
      },
      `__radd__` = function(self, other) {
        remake(self, py_add(if (is.character(data_of(other))) other else py_str(other), contents(self)))
      },
      `__mul__` = function(self, n) remake(self, py_mul(contents(self), n)),
      `__rmul__` = function(self, n) remake(self, py_mul(contents(self), n)),
      `__mod__` = function(self, args) remake(self, py_mod(contents(self), args)),
      `__rmod__` = function(self, template) remake(self, py_mod(py_str(template), self)),
      `__eq__` = compare(py_eq), `__lt__` = compare(py_lt), `__le__` = compare(py_le),
      `__gt__` = compare(py_gt), `__ge__` = compare(py_ge)
    ),
    stats::setNames(lapply(same_type, remade), same_type),
    stats::setNames(lapply(other_type, passed_on), other_type)
  ))
}

chain_map_class <- function(MutableMapping) {
  maps <- function(self) py_collect(own_value(self, "maps"))
  first <- function(self) maps(self)[[1L]]
  merged_keys <- function(self) {
    out <- py_dict()
    for (mapping in rev(maps(self))) for (key in py_collect(mapping)) out$set(key, NULL)
    out
  }
  py_class("ChainMap", list(MutableMapping), list(
    `__init__` = function(self, ...) {
      given <- list(...)
      py_setattr(self, "maps", py_list(if (length(given) > 0L) given else list(py_dict())))
      py_none()
    },
    `__missing__` = function(self, key) py_raise("KeyError", key),
    `__getitem__` = function(self, key) {
      for (mapping in maps(self)) if (py_in(key, mapping)) return(py_getitem(mapping, key))
      py_getattr(self, "__missing__")(key)
    },
    `__setitem__` = function(self, key, value) {
      py_setitem(first(self), key, value)
      py_none()
    },
    `__delitem__` = function(self, key) {
      if (!py_in(key, first(self))) {
        py_raise("KeyError", sprintf("Key not found in the first mapping: %s", py_repr(key)))
      }
      py_delitem(first(self), key)
      py_none()
    },
    `__len__` = function(self) py_len(merged_keys(self)),
    `__iter__` = function(self) py_iter(merged_keys(self)),
    `__contains__` = function(self, key) any(vapply(maps(self), function(m) py_in(key, m), logical(1))),
    `__bool__` = function(self) any(vapply(maps(self), py_bool, logical(1))),
    `__repr__` = function(self) {
      sprintf("%s(%s)", py_getattr(py_type(self), "__name__"),
              paste(vapply(maps(self), py_repr, character(1)), collapse = ", "))
    },
    get = function(self, key, default = NULL) if (py_in(key, self)) py_getitem(self, key) else default,
    pop = function(self, key, ...) {
      if (...length() == 0L && !py_in(key, first(self))) {
        py_raise("KeyError", sprintf("Key not found in the first mapping: %s", py_repr(key)))
      }
      py_getattr(first(self), "pop")(key, ...)
    },
    copy = function(self) {
      do.call(py_type(self), c(list(py_getattr(first(self), "copy")()), maps(self)[-1L]), quote = TRUE)
    },
    new_child = function(.self, .m = NULL, ...) {
      child <- if (is.null(.m)) py_dict() else .m
      update_mapping(child, NULL, list(...))
      do.call(py_type(.self), c(list(child), maps(.self)), quote = TRUE)
    },
    parents = py_property(function(self) do.call(py_type(self), maps(self)[-1L], quote = TRUE))
  ))
}

mapping_proxy_class <- function(Mapping) {
  wrapped <- function(self) get(".mapping", envir = self, inherits = FALSE)
  delegate <- function(name) function(.self, ...) py_getattr(wrapped(.self), name)(...)
  delegated <- c("get", "keys", "values", "items", "copy")
  py_class("mappingproxy", list(Mapping), c(
    list(
      `__init__` = function(self, mapping) {
        assign(".mapping", mapping, envir = self)
        py_none()
      },
      `__getitem__` = function(self, key) py_getitem(wrapped(self), key),
      `__contains__` = function(self, key) py_in(key, wrapped(self)),
      `__iter__` = function(self) py_iter(wrapped(self)),
      `__len__` = function(self) py_len(wrapped(self)),
      `__eq__` = function(self, other) py_eq(wrapped(self), other),
      `__or__` = function(self, other) py_bitor(wrapped(self), other),
      `__repr__` = function(self) sprintf("mappingproxy(%s)", py_repr(wrapped(self)))
    ),
    stats::setNames(lapply(delegated, delegate), delegated)
  ))
}

# `list[int]` and the like, for `__class_getitem__ = classmethod(GenericAlias)`.
is_literal <- function(x) identical(instance_value(x, "_form")$name, "Literal")

# `Literal[1, 2] == Literal[2, 1]`, but `Literal[1] != Literal[True]`.
same_literals <- function(x, y) {
  values <- function(alias) {
    unique(vapply(py_collect(own_value(alias, "__args__")), function(v) paste(type_label(v), py_repr(v)), character(1)))
  }
  setequal(values(x), values(y))
}

generic_alias_class <- function() {
  py_class("GenericAlias", dict = list(
    `__init__` = function(self, origin, args) {
      if (!inherits(args, "pyrt_tuple")) args <- py_tuple(list(args))
      py_setattr(self, "__origin__", origin)
      py_setattr(self, "__args__", args)
      py_none()
    },
    `__call__` = function(.self, ...) own_value(.self, "__origin__")(...),
    `__or__` = function(self, other) if (is_type_like(other)) make_union(self, other) else not_implemented,
    `__ror__` = function(self, other) if (is_type_like(other)) make_union(other, self) else not_implemented,
    `__getattr__` = function(self, name) py_getattr(own_value(self, "__origin__"), name),
    `__eq__` = function(self, other) {
      if (!inherits(other, "pyrt_instance") || !same_class(unwrap_cls(py_type(self)), unwrap_cls(py_type(other)))) {
        return(not_implemented)
      }
      if (is_literal(self) && is_literal(other)) return(same_literals(self, other))
      is.null(instance_value(self, "_form")) == is.null(instance_value(other, "_form")) &&
        py_eq(own_value(self, "__origin__"), own_value(other, "__origin__")) &&
        py_eq(own_value(self, "__args__"), own_value(other, "__args__"))
    },
    `__hash__` = function(self) {
      args <- own_value(self, "__args__")
      py_builtin_hash(if (is_literal(self)) py_builtin("frozenset")(args) else args)
    },
    `__repr__` = function(self) {
      args <- vapply(py_collect(own_value(self, "__args__")), if (is_literal(self)) py_repr else type_text, character(1))
      form <- instance_value(self, "_form")
      if (is.null(form)) form <- own_value(self, "__origin__")
      sprintf("%s[%s]", type_text(form), if (length(args) == 0L) "()" else paste(args, collapse = ", "))
    }
  ))
}
