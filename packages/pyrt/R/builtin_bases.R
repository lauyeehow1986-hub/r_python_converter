# Built-in types as base classes (`class Stack(list)`), and metaclasses.
#
# An instance of a class that derives from a built-in type keeps the built-in
# value in its hidden `.data` slot. The methods of the built-in type unwrap that
# slot, so they work both on such instances and on plain values.

# The built-in value inside `x`, or `x` itself.
data_of <- function(x) {
  if (!inherits(x, "pyrt_instance")) return(x)
  val <- get0(".data", envir = x, inherits = FALSE, ifnotfound = missing_sentinel)
  if (inherits(val, "pyrt_missing")) x else val
}

has_data <- function(x) inherits(x, "pyrt_instance") && exists(".data", envir = x, inherits = FALSE)

set_data <- function(x, value) {
  assign(".data", value, envir = x)
  invisible(x)
}

# New instance of `cls` that holds `value`, without running `__init__`.
wrap_data <- function(cls, value) set_data(new_instance(unwrap_cls(cls)), value)

collections_types <- c("deque", "defaultdict", "Counter", "OrderedDict")

# Type object for a built-in type name.
type_object <- function(name) {
  if (name %in% collections_types) build_collections_module()[[name]] else py_builtin(name)
}

# Name of a built-in type as Python prints it.
qualified_type_name <- function(name) if (name %in% collections_types) paste0("collections.", name) else name

# ---- Methods of the built-in types ------------------------------------------

binary_dunders <- function(ops) {
  fns <- list(
    add = py_add, sub = py_sub, mul = py_mul, truediv = py_truediv, floordiv = py_floordiv, mod = py_mod,
    pow = py_pow, and = py_bitand, or = py_bitor, xor = py_bitxor, lshift = py_lshift, rshift = py_rshift,
    divmod = function(x, y) py_tuple(list(py_floordiv(x, y), py_mod(x, y)))
  )[ops]
  forward <- lapply(fns, function(op) function(self, other) op(data_of(self), other))
  reflected <- lapply(fns, function(op) function(self, other) op(other, data_of(self)))
  c(stats::setNames(forward, sprintf("__%s__", ops)), stats::setNames(reflected, sprintf("__r%s__", ops)))
}

inplace_dunders <- function(ops) {
  fns <- lapply(ops, function(op) {
    function(self, other) {
      data <- py_inplace(op, data_of(self), data_of(other))
      if (!has_data(self)) return(data)
      set_data(self, data)
      self
    }
  })
  stats::setNames(fns, sprintf("__i%s__", ops))
}

comparison_dunders <- function(ops) {
  fns <- list(eq = py_eq, lt = py_lt, le = py_le, gt = py_gt, ge = py_ge)[ops]
  out <- lapply(fns, function(op) {
    function(self, other) if (inherits(other, "pyrt_not_implemented")) not_implemented else op(data_of(self), other)
  })
  stats::setNames(out, sprintf("__%s__", ops))
}

data_methods <- function(names) {
  out <- lapply(names, function(nm) {
    force(nm)
    function(.self, ...) py_getattr(data_of(.self), nm)(...)
  })
  stats::setNames(out, names)
}

ordering <- c("eq", "lt", "le", "gt", "ge")

number_methods <- c("conjugate", "is_integer", "as_integer_ratio")
int_methods <- c(number_methods, "bit_length", "bit_count", "to_bytes")

# Public methods of a container, found on an empty one.
container_methods <- function(empty, extra = character()) {
  internal <- c("len", "as_r_list", "equals", "contains", "set", "getitem", "delitem", "items", "maxlen",
                "default_factory")
  nms <- ls(empty)
  nms <- nms[vapply(nms, function(nm) is.function(get(nm, envir = empty, inherits = FALSE)), logical(1))]
  if (inherits(empty, "pyrt_dict")) internal <- setdiff(internal, "items")
  union(setdiff(nms, internal), extra)
}

size_dunders <- function() {
  list(
    `__len__` = function(self) py_len(data_of(self)),
    `__iter__` = function(self) py_iter(data_of(self)),
    `__contains__` = function(self, item) py_in(item, data_of(self))
  )
}

item_dunders <- function(mutable) {
  c(
    list(`__getitem__` = function(self, key) py_getitem(data_of(self), key)),
    if (mutable) list(
      `__setitem__` = function(self, key, value) {
        py_setitem(data_of(self), key, value)
        py_none()
      },
      `__delitem__` = function(self, key) {
        py_delitem(data_of(self), key)
        py_none()
      }
    )
  )
}

hash_of_data <- list(`__hash__` = function(self) data_of(self))
no_hash <- list(`__hash__` = NULL)
reversed_of_data <- list(`__reversed__` = function(self) py_reversed(data_of(self)))

number_dunders <- function() {
  list(
    `__neg__` = function(self) py_neg(data_of(self)),
    `__pos__` = function(self) py_pos(data_of(self)),
    `__abs__` = function(self) py_abs(data_of(self)),
    `__bool__` = function(self) py_bool(data_of(self)),
    `__int__` = function(self) py_int(data_of(self)),
    `__trunc__` = function(self) py_int(data_of(self)),
    `__float__` = function(self) py_builtin_float(data_of(self)),
    `__round__` = function(self, ndigits = NULL) py_builtin_round(data_of(self), ndigits),
    `__floor__` = function(self) py_int(py_floordiv(data_of(self), 1L)),
    `__ceil__` = function(self) py_neg(py_int(py_floordiv(py_neg(data_of(self)), 1L))),
    real = py_property(function(self) data_of(self)),
    imag = py_property(function(self) py_getattr(data_of(self), "imag"))
  )
}

# Method `name` if user code defined it, or `NULL`. It is not bound to `self`.
user_method <- function(self, name) {
  if (!inherits(self, "pyrt_instance")) return(NULL)
  hit <- find_in_mro(cls_field(self$`__class__`, "mro"), name)
  if (hit$found && !isTRUE(.subset2(hit$owner, "builtin"))) hit$attr
}

same_kind <- function(self, value) if (inherits(self, "pyrt_instance")) wrap_data(self$`__class__`, value) else value

# Result of `method` in the class of `self`, as the `collections` types return.
rebuilt <- function(method) {
  function(.self, ...) same_kind(.self, method(data_of(.self), ...))
}

mapping_dict <- function(empty) {
  c(
    comparison_dunders("eq"), binary_dunders("or"), inplace_dunders("or"), size_dunders(), item_dunders(TRUE),
    reversed_of_data, no_hash, data_methods(container_methods(empty)),
    list(
      `__getitem__` = function(self, key) {
        d <- data_of(self)
        missing_hook <- user_method(self, "__missing__")
        if (!is.null(missing_hook) && !d$contains(key)) return(missing_hook(self, key))
        py_getitem(d, key)
      },
      fromkeys = py_classmethod(function(cls, iterable, value = NULL) {
        out <- cls()
        for (key in py_collect(iterable)) py_setitem(out, key, value)
        out
      })
    )
  )
}

builtin_methods <- function(name) {
  sets <- c("and", "or", "sub", "xor")
  arithmetic <- c("add", "sub", "mul", "truediv", "floordiv", "mod", "pow", "divmod")
  dict <- switch(name,
    list = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul")), inplace_dunders(c("add", "mul")),
      size_dunders(), item_dunders(TRUE), reversed_of_data, no_hash, data_methods(container_methods(py_list()))
    ),
    deque = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul")), inplace_dunders(c("add", "mul")),
      size_dunders(), item_dunders(TRUE), reversed_of_data, no_hash,
      data_methods(container_methods(type_object("deque")())),
      list(
        copy = rebuilt(function(d) d$copy()),
        `__add__` = rebuilt(function(d, other) py_add(d, data_of(other))),
        maxlen = py_property(function(self) data_of(self)$maxlen)
      )
    ),
    dict = mapping_dict(py_dict()),
    OrderedDict = c(mapping_dict(type_object("OrderedDict")()), list(
      copy = rebuilt(function(d) d$copy()),
      `__or__` = rebuilt(function(d, other) py_bitor(d, data_of(other)))
    )),
    defaultdict = c(mapping_dict(type_object("defaultdict")()), list(
      copy = rebuilt(function(d) d$copy()),
      default_factory = py_property(
        function(self) data_of(self)$default_factory,
        function(self, value) assign("default_factory", value, envir = data_of(self))
      )
    )),
    Counter = c(mapping_dict(type_object("Counter")()), binary_dunders(c("add", "sub", "and")), list(
      copy = rebuilt(function(d) d$copy())
    )),
    set = c(
      comparison_dunders(ordering), binary_dunders(sets), inplace_dunders(sets), size_dunders(), no_hash,
      data_methods(container_methods(py_set()))
    ),
    frozenset = c(
      comparison_dunders(ordering), binary_dunders(sets), size_dunders(), hash_of_data,
      data_methods(setdiff(container_methods(py_set()), set_changing_methods))
    ),
    tuple = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul")), size_dunders(), item_dunders(FALSE),
      hash_of_data, data_methods(c("count", "index"))
    ),
    str = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul", "mod")), size_dunders(), item_dunders(FALSE),
      hash_of_data, data_methods(str_method_names),
      list(`__format__` = function(self, spec = "") py_format(data_of(self), spec))
    ),
    bytes = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul", "mod")), size_dunders(), item_dunders(FALSE),
      hash_of_data, data_methods(bytes_method_names),
      list(fromhex = py_classmethod(function(cls, string) cls(hex_to_raw(string))))
    ),
    bytearray = c(
      comparison_dunders(ordering), binary_dunders(c("add", "mul")), inplace_dunders(c("add", "mul")),
      size_dunders(), item_dunders(TRUE), reversed_of_data, no_hash,
      data_methods(c(bytes_method_names, bytearray_mutators)),
      list(fromhex = py_classmethod(function(cls, string) cls(hex_to_raw(string))))
    ),
    int = c(
      comparison_dunders(ordering), binary_dunders(c(arithmetic, sets, "lshift", "rshift")), number_dunders(),
      hash_of_data, data_methods(int_methods),
      list(
        `__invert__` = function(self) py_invert(data_of(self)),
        `__index__` = function(self) data_of(self),
        `__format__` = function(self, spec = "") py_format(data_of(self), spec),
        numerator = py_property(function(self) data_of(self)),
        denominator = py_property(function(self) 1L),
        from_bytes = py_classmethod(function(.cls, ...) .cls(type_attr("int", "from_bytes")(...)))
      )
    ),
    float = c(
      comparison_dunders(ordering), binary_dunders(arithmetic), number_dunders(), hash_of_data,
      data_methods(number_methods),
      list(`__format__` = function(self, spec = "") py_format(data_of(self), spec))
    ),
    property = ,
    staticmethod = ,
    classmethod = descriptor_methods(name),
    list()
  )
  # A later entry replaces an earlier one of the same name.
  dict[!duplicated(names(dict), fromLast = TRUE)]
}

immutable_types <- c("tuple", "frozenset", "str", "bytes", "int", "float")
descriptor_types <- c("property", "staticmethod", "classmethod")
subclassable_types <- c(immutable_types, "bytearray", "list", "dict", "set", descriptor_types)

# `repr()` of an instance whose class derives from the built-in type `name`.
data_repr <- function(self, name) {
  data <- data_of(self)
  text <- py_repr(data)
  if (!inherits(self, "pyrt_instance")) return(text)
  label <- cls_field(self$`__class__`, "name")
  if (name == "set") {
    if (py_len(data) == 0L) return(sprintf("%s()", label))
    return(sprintf("%s(%s)", label, text))
  }
  if (name %in% c("frozenset", collections_types)) return(paste0(label, substring(text, nchar(name) + 1L)))
  text
}

# In methods that take `...`, the first parameter is `.self` or `.cls`: R would
# match a Python keyword argument such as `s=1` to a parameter named `self`.

# Class environment that stands for the built-in type `name` in an MRO.
builtin_base <- function(name) {
  key <- paste0("base:", name)
  if (!is.null(exc_class_cache[[key]])) return(exc_class_cache[[key]])
  if (name == "type") return(exc_class_cache[[key]] <- make_type_class())
  parent <- if (name %in% c("OrderedDict", "defaultdict", "Counter")) builtin_base("dict") else py_object_class
  construct <- type_object(name)
  # `__init__()` of a subclass may pass the function on, or leave that out.
  empty_value <- if (name %in% descriptor_types) function() construct(NULL) else function() construct()
  immutable <- name %in% immutable_types
  create <- function(.cls, ...) {
    cls <- .cls
    value <- if (immutable) data_of(do.call(construct, lapply(list(...), data_of), quote = TRUE)) else empty_value()
    # `int.__new__(int, 3)` makes a plain `int`.
    if (inherits(unwrap_cls(cls), "pyrt_class")) wrap_data(cls, value) else value
  }
  initialise <- if (immutable) {
    function(.self, ...) py_none()
  } else if (name == "dict") {
    function(.self, ...) {
      self <- .self
      if (...length() > 0L) data_of(self)$update(...)
      py_none()
    }
  } else {
    function(.self, ...) {
      self <- .self
      set_data(self, construct(...))
      py_none()
    }
  }
  dict <- builtin_methods(name)
  dict[["__new__"]] <- py_staticmethod(create)
  dict[["__init__"]] <- initialise
  dict[["__repr__"]] <- function(self) data_repr(self, name)
  if (name == "str") dict[["__str__"]] <- function(self) data_of(self)
  exc_class_cache[[key]] <- make_builtin_class(name, dict, parent)
}

make_builtin_class <- function(name, dict = list(), parent = py_object_class) {
  cls <- new.env(parent = emptyenv())
  cls$name <- name
  cls$bases <- list(parent)
  cls$dict <- dict
  cls$mro <- compute_c3_mro(cls, list(parent))
  cls$mro_names <- vapply(cls$mro, .subset2, character(1), "name")
  cls$builtin <- TRUE
  cls$new <- function(...) type_object(name)(...)
  class(cls) <- "pyrt_class"
  cls
}

# Class environment for one entry in the list of bases of a new class.
as_base <- function(base, name = "") {
  base <- unwrap_cls(base)
  if (is_generic_alias(base)) return(as_base(own_value(base, "__origin__"), name))
  if (inherits(base, "pyrt_typing_form")) {
    if (base$name == "Any") return(py_object_class)
    origin <- form_origin(base)
    if (!inherits(origin, "pyrt_typing_form")) return(as_base(origin, name))
  }
  if (inherits(base, "pyrt_class")) return(base)
  if (is_namedtuple_type(base)) return(namedtuple_base(base))
  if (is.character(base) && length(base) == 1L) return(builtin_exc_env(base))
  type_name <- builtin_type_name(base)
  if (is.null(type_name)) {
    py_raise("TypeError", sprintf("class '%s' has a base that pyrt cannot subclass", name))
  }
  if (type_name %in% c("bool", "range", "slice", "memoryview")) {
    py_raise("TypeError", sprintf("type '%s' is not an acceptable base type", type_name))
  }
  if (type_name == "object") return(py_object_class)
  if (!(type_name %in% c(subclassable_types, "type", collections_types))) {
    py_raise("NotImplementedError", sprintf(
      "pyrt does not support subclassing '%s' (class '%s')", type_name, name
    ))
  }
  builtin_base(type_name)
}

# Class that stands for a namedtuple type in an MRO. It is made once per type.
namedtuple_base <- function(ctor) {
  type <- attr(ctor, "nt_type", exact = TRUE)
  if (!is.null(type$base_class)) return(type$base_class)
  if (isTRUE(type$is_root)) return(py_object_class)
  typename <- attr(ctor, "__name__", exact = TRUE)
  fields <- type$fields
  defaults <- lapply(type$defaults, function(val) function() val)
  positions <- stats::setNames(seq_along(fields), fields)
  field_props <- lapply(positions, function(i) {
    force(i)
    py_property(function(self) data_of(self)$items[[i]])
  })
  values <- function(self) stats::setNames(data_of(self)$items, fields)
  from_values <- function(cls, vals) do.call(cls, unname(vals), quote = TRUE)
  own <- list(
    `__new__` = py_staticmethod(function(.cls, ...) {
      cls <- .cls
      wrap_data(cls, py_tuple(unname(bind_fields(paste0(typename, ".__new__"), fields, list(...), defaults))))
    }),
    `__init__` = function(.self, ...) py_none(),
    `__repr__` = function(self) {
      shown <- vapply(data_of(self)$items, py_repr, character(1))
      sprintf("%s(%s)", cls_field(self$`__class__`, "name"), paste0(fields, "=", shown, collapse = ", "))
    },
    `_fields` = py_tuple(as.list(fields)),
    `_make` = py_classmethod(function(cls, iterable) wrap_data(cls, py_tuple(py_collect(iterable)))),
    `_asdict` = function(self) {
      out <- py_dict()
      vals <- values(self)
      for (nm in fields) out$set(nm, vals[[nm]])
      out
    },
    `_replace` = function(.self, ...) {
      self <- .self
      changes <- list(...)
      unknown <- setdiff(names(changes), fields)
      if (length(unknown) > 0L) {
        py_raise("ValueError", sprintf("Got unexpected field names: ['%s']", paste(unknown, collapse = "', '")))
      }
      vals <- values(self)
      vals[names(changes)] <- changes
      wrap_data(self$`__class__`, py_tuple(unname(vals)))
    }
  )
  dict <- c(field_props, own)
  dict[names(type$members)] <- type$members
  cls <- make_builtin_class(typename, dict, builtin_base("tuple"))
  # Two namedtuple types may share a name, so only identity compares them.
  cls$builtin <- NULL
  cls$fixed_attrs <- TRUE
  cls$new <- ctor
  type$base_class <- cls
  cls
}

# Can the class body be handled by the namedtuple type itself?
is_plain_namedtuple_class <- function(bases, dict) {
  length(bases) == 1L && is_namedtuple_type(bases[[1L]]) &&
    length(setdiff(
      grep("^__.*__$", names(dict), value = TRUE),
      c("__slots__", "__doc__", "__module__", "__annotations__", "__repr__")
    )) == 0L
}

# ---- Metaclasses ------------------------------------------------------------

# Class bodies whose metaclass is running. They carry what `type.__new__()`
# needs but the namespace that Python code sees does not contain.
class_bodies <- new.env(parent = emptyenv())
class_bodies$open <- list()

hidden_members <- c(".py_fields", ".py_kw_only", ".py_annotate")

make_type_class <- function() {
  dict <- list(
    `__new__` = py_staticmethod(function(.mcs, .name, .bases = NULL, .ns = NULL, ...) {
      # Dots keep R from matching a class keyword to a parameter by its first letters.
      if (missing(.bases)) return(py_type(.name))
      name <- .name
      dict <- r_named_list(.ns)
      open <- class_bodies$open
      if (length(open) > 0L && identical(open[[length(open)]]$name, name)) {
        dict <- c(dict, open[[length(open)]]$hidden)
        class_bodies$open[[length(open)]] <- list(name = NULL)
      }
      base_envs <- lapply(coerce_items(.bases), as_base, name = name)
      meta <- derived_metaclass(.mcs, base_envs)
      wrap_callable_class(py_class_env(name, bases = base_envs, dict = dict, kwds = list(...), metaclass = meta))
    }),
    `__init__` = function(.self, ...) py_none(),
    `__prepare__` = py_classmethod(function(.mcs, .name = NULL, .bases = NULL, ...) py_dict()),
    `__call__` = function(.self, ...) .subset2(unwrap_cls(.self), "instantiate")(...),
    `__instancecheck__` = function(self, instance) instance_of(instance, self, hooks = FALSE),
    `__subclasscheck__` = function(self, subclass) subclass_of(subclass, self, hooks = FALSE),
    `__setattr__` = function(self, name, value) {
      set_class_attr(self, name, value)
      py_none()
    },
    `__repr__` = function(self) format.pyrt_class(self),
    `__str__` = function(self) format.pyrt_class(self),
    `__eq__` = function(self, other) py_is(self, other),
    `__hash__` = function(self) paste0("class:", cls_field(self, "name")),
    mro = function(self) py_list(lapply(cls_field(self, "mro"), wrap_callable_class))
  )
  make_builtin_class("type", dict)
}

# `dict` contents as a named R list, `NULL` values included.
r_named_list <- function(d) {
  d <- data_of(d)
  if (is.null(d)) return(list())
  if (!inherits(d, "pyrt_dict")) return(as.list(d))
  stats::setNames(d$.vals, vapply(d$.keys, as.character, character(1)))
}

metaclass_env <- function(x) {
  if (is.null(x) || identical(builtin_type_name(x), "type")) return(builtin_base("type"))
  # Packages converted before pyrt 0.2.0 hold `ABCMeta` as a plain marker.
  if (inherits(x, "pyrt_abcmeta")) return(abc_meta_class())
  if (inherits(x, "pyrt_class")) return(unwrap_cls(x))
  py_raise("TypeError", "a metaclass must be a class")
}

metaclass_of <- function(cls) {
  meta <- get0("metaclass", envir = unwrap_cls(cls), inherits = FALSE)
  if (is.null(meta)) builtin_base("type") else meta
}

derives_from <- function(cls, target) {
  any(vapply(.subset2(cls, "mro"), same_class, logical(1), b = target))
}

# The most derived of `explicit` and the metaclasses of the bases.
derived_metaclass <- function(explicit, base_envs) {
  winner <- metaclass_env(explicit)
  for (base in base_envs) {
    candidate <- metaclass_of(base)
    if (derives_from(winner, candidate)) next
    if (!derives_from(candidate, winner)) {
      py_raise("TypeError", paste(
        "metaclass conflict: the metaclass of a derived class must be a (non-strict) subclass of the",
        "metaclasses of all its bases"
      ))
    }
    winner <- candidate
  }
  winner
}

# Attribute that user code defined on the metaclass, bound to class `x`.
metaclass_method <- function(x, name) {
  if (!inherits(x, "pyrt_class")) return(NULL)
  meta <- get0("metaclass", envir = unwrap_cls(x), inherits = FALSE)
  if (is.null(meta)) return(NULL)
  hit <- find_in_mro(.subset2(meta, "mro"), name)
  if (!hit$found || isTRUE(.subset2(hit$owner, "builtin"))) return(NULL)
  bind_descriptor(hit$attr, x, meta)
}

# Class statement whose metaclass has its own `__new__` or `__init__`.
class_from_metaclass <- function(name, bases, dict, kwds, meta) {
  shown_bases <- py_tuple(lapply(bases, function(b) if (is.environment(b)) wrap_callable_class(b) else b))
  if (!isTRUE(.subset2(find_in_mro(.subset2(meta, "mro"), "__prepare__")$owner, "builtin"))) {
    # The class body has run by now, so it cannot have used a namespace with contents or rules of its own.
    namespace <- do.call(class_getattr(wrap_callable_class(meta), "__prepare__"), c(list(name, shown_bases), kwds), quote = TRUE)
    if (!inherits(namespace, "pyrt_dict") || !identical(type_label(namespace), "dict") || length(namespace$.keys) > 0L) {
      py_raise("NotImplementedError", sprintf(
        "pyrt does not support a `__prepare__` that returns anything but an empty dict (class '%s')", name
      ))
    }
  }
  is_hidden <- names(dict) %in% hidden_members
  depth <- length(class_bodies$open)
  class_bodies$open[[depth + 1L]] <- list(name = name, hidden = dict[is_hidden])
  on.exit(class_bodies$open <- class_bodies$open[seq_len(depth)])
  args <- list(name, shown_bases, named_list_dict(dict))
  do.call(.subset2(meta, "new"), c(args, kwds), quote = TRUE)
}

has_custom_creation <- function(meta) {
  any(vapply(c("__new__", "__init__", "__prepare__"), function(nm) {
    hit <- find_in_mro(.subset2(meta, "mro"), nm)
    hit$found && !isTRUE(.subset2(hit$owner, "builtin"))
  }, logical(1)))
}

# `abc.ABCMeta`.
abc_meta_class <- function() {
  if (is.null(exc_class_cache[["base:ABCMeta"]])) {
    exc_class_cache[["base:ABCMeta"]] <- make_builtin_class("ABCMeta", list(
      register = function(self, subclass) register_virtual(self, subclass)
    ), builtin_base("type"))
    assign("new", .subset2(builtin_base("type"), "new"), envir = exc_class_cache[["base:ABCMeta"]])
  }
  exc_class_cache[["base:ABCMeta"]]
}

# Was `sub` registered as a virtual subclass of `cls` with `ABCMeta.register()`?
is_registered <- function(sub, cls) {
  if (inherits(cls, "pyrt_class")) cls <- unwrap_cls(cls)
  registered <- get0("registered", envir = cls, inherits = FALSE)
  for (virtual in registered) {
    if (inherits(virtual, "pyrt_class")) {
      if (inherits(sub, "pyrt_class") && derives_from(unwrap_cls(sub), virtual)) return(TRUE)
    } else if (identical(builtin_type_name(virtual), builtin_type_name(sub)) ||
               (identical(builtin_type_name(virtual), "int") && identical(builtin_type_name(sub), "bool"))) {
      return(TRUE)
    }
  }
  FALSE
}

# A mapping argument as a `dict`: a `dict`, a subclass, or an object with `keys()`.
as_mapping <- function(x) {
  x <- data_of(x)
  if (!inherits(x, "pyrt_instance")) return(x)
  keys <- py_getattr_default(x, "keys", NULL)
  if (is.null(keys)) return(x)
  out <- py_dict()
  for (key in py_collect(keys())) out$set(key, py_getitem(x, key))
  out
}
