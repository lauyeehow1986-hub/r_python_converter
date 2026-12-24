# The `array` module. The items are a `list` in the hidden attribute `.items`.

array_ints <- list(
  b = "signed char", B = "unsigned byte integer", h = "signed short integer", H = "unsigned short",
  i = "signed integer", I = "unsigned int", l = "signed integer", L = "unsigned long", q = "signed integer", Q = "int"
)

array_limits <- function(code) {
  bits <- 8L * struct_native_sizes()[[code]]
  if (struct_is_signed(code)) return(c(-2^(bits - 1L), 2^(bits - 1L) - 1))
  c(0, 2^bits - 1)
}

# `items` as the values that an array of type `code` holds.
array_values <- function(code, items) {
  if (code %in% c("f", "d")) {
    values <- lapply(items, function(x) {
      x <- data_of(x)
      if (!is.numeric(x) && !is.logical(x) && !inherits(x, "bigz")) {
        py_raise("TypeError", sprintf("must be real number, not %s", type_label(x)))
      }
      as.double(x)
    })
    if (code == "f") {
      values <- lapply(values, function(x) readBin(writeBin(x, raw(), size = 4L), "double", size = 4L))
    }
    return(values)
  }
  # The limits of the short types are exact as doubles.
  if (!code %in% c("q", "Q", "l", "L") && all(vapply(items, function(x) is.integer(x) && !is.object(x), logical(1)))) {
    values <- as.integer(unlist(items))
    limits <- array_limits(code)
    if (all(values >= limits[[1L]] & values <= limits[[2L]])) return(as.list(values))
  }
  lapply(items, array_int, code = code)
}

array_int <- function(x, code) {
  value <- as_bigz_exact(index_value(x))
  bits <- 8L * struct_native_sizes()[[code]]
  signed <- struct_is_signed(code)
  low <- if (signed) -gmp::pow.bigz(2L, bits - 1L) else gmp::as.bigz(0L)
  high <- gmp::pow.bigz(2L, if (signed) bits - 1L else bits) - 1L
  if (value >= low && value <= high) return(normalize_py_int(value))
  py_raise("OverflowError", if (code %in% c("I", "L") && value < 0L) {
    "can't convert negative value to unsigned int"
  } else if (code == "Q" && value < 0L) {
    "can't convert negative int to unsigned"
  } else if (code %in% c("q", "Q")) {
    "int too big to convert"
  } else {
    sprintf("%s is %s", array_ints[[code]], if (value > high) "greater than maximum" else "less than minimum")
  })
}

array_from_bytes <- function(code, bytes) {
  size <- struct_native_sizes()[[code]]
  if (length(bytes) %% size != 0L) py_raise("ValueError", "bytes length not a multiple of item size")
  lapply(seq_len(length(bytes) %/% size), function(i) {
    struct_unpack_field(bytes[seq_len(size) + (i - 1L) * size], code, .Platform$endian)
  })
}

build_array_module <- function() {
  codes <- c(names(array_ints), "f", "d")
  slot <- function(self, name) get(name, envir = .subset2(self, "__dict__"), inherits = FALSE)
  items <- function(self) slot(self, ".items")
  code_of <- function(self) slot(self, ".code")
  hold <- function(self, code, values) {
    assign(".code", code, envir = .subset2(self, "__dict__"))
    assign(".items", py_list(values), envir = .subset2(self, "__dict__"))
  }
  one <- function(self, x) array_values(code_of(self), list(x))[[1L]]
  is_array <- function(x) inherits(x, "pyrt_instance") && exists(".code", envir = .subset2(x, "__dict__"), inherits = FALSE)
  remake <- function(self, values) {
    out <- new_instance(unwrap_cls(self$`__class__`))
    hold(out, code_of(self), values)
    out
  }
  need_array <- function(self, other, message) {
    if (!is_array(other)) py_raise("TypeError", sprintf(message, type_label(other)))
    if (code_of(self) != code_of(other)) py_raise("TypeError", "bad argument type for built-in operation")
    items(other)
  }
  add_bytes <- function(self, bytes) {
    items(self)$extend(py_list(array_from_bytes(code_of(self), bytes)))
    py_none()
  }
  extend <- function(self, iterable) {
    if (is_array(iterable)) {
      if (code_of(self) != code_of(iterable)) py_raise("TypeError", "can only extend with array of same kind")
      items(self)$extend(py_list(py_collect(items(iterable))))
    } else {
      items(self)$extend(py_list(array_values(code_of(self), py_collect(iterable))))
    }
    py_none()
  }
  compare <- function(op) function(self, other) if (is_array(other)) op(items(self), items(other)) else not_implemented
  reworded <- function(expr, type, message) {
    py_try(expr, handlers = stats::setNames(list(function(e) py_raise(type, message)), type))
  }

  cls <- py_class("array", list(shared_abc_types()$MutableSequence), list(
    `__init__` = function(self, typecode, initializer = NULL) {
      code <- data_of(typecode)
      if (!is.character(code) || nchar(code) != 1L) {
        py_raise("TypeError", "array() argument 1 must be a unicode character, not a string of length 0")
      }
      if (code %in% c("u", "w")) refuse_unsupported(sprintf("the array type code '%s'", code))
      if (!code %in% codes) {
        py_raise("ValueError", "bad typecode (must be b, B, u, w, h, H, i, I, l, L, q, Q, f or d)")
      }
      hold(self, code, list())
      if (is.null(initializer)) return(py_none())
      if (is.character(data_of(initializer))) {
        py_raise("TypeError", sprintf("cannot use a str to initialize an array with typecode '%s'", code))
      }
      if (!is.null(bytes <- bytes_of(initializer))) return(add_bytes(self, bytes))
      if (is_array(initializer)) initializer <- items(initializer)
      extend(self, initializer)
    },
    typecode = py_property(code_of),
    itemsize = py_property(function(self) struct_native_sizes()[[code_of(self)]]),
    `__repr__` = function(self) {
      if (py_len(items(self)) == 0L) return(sprintf("array('%s')", code_of(self)))
      sprintf("array('%s', %s)", code_of(self), py_repr(items(self)))
    },
    `__len__` = function(self) py_len(items(self)),
    `__iter__` = function(self) py_iter(items(self)),
    `__contains__` = function(self, item) py_in(item, items(self)),
    `__getitem__` = function(self, i) {
      value <- reworded(py_getitem(items(self), i), "IndexError", "array index out of range")
      if (inherits(i, "pyrt_slice")) remake(self, py_collect(value)) else value
    },
    `__setitem__` = function(self, i, value) {
      if (inherits(i, "pyrt_slice")) {
        value <- py_list(py_collect(need_array(self, value, "can only assign array (not \"%s\") to array slice")))
      } else {
        value <- one(self, value)
      }
      reworded(py_setitem(items(self), i, value), "IndexError", "array assignment index out of range")
      py_none()
    },
    `__delitem__` = function(self, i) {
      reworded(py_delitem(items(self), i), "IndexError", "array assignment index out of range")
      py_none()
    },
    `__add__` = function(self, other) {
      other <- need_array(self, other, "can only append array (not \"%s\") to array")
      remake(self, c(py_collect(items(self)), py_collect(other)))
    },
    `__iadd__` = function(self, other) {
      if (!is_array(other)) {
        py_raise("TypeError", sprintf("can only extend with array (not \"%s\")", type_label(other)))
      }
      extend(self, other)
      self
    },
    `__mul__` = function(self, n) remake(self, py_collect(py_mul(items(self), n))),
    `__rmul__` = function(self, n) remake(self, py_collect(py_mul(items(self), n))),
    `__imul__` = function(self, n) {
      hold(self, code_of(self), py_collect(py_mul(items(self), n)))
      self
    },
    `__copy__` = function(self) remake(self, py_collect(items(self))),
    `__deepcopy__` = function(self, memo) remake(self, py_collect(items(self))),
    `__hash__` = NULL,
    `__eq__` = compare(py_eq), `__lt__` = compare(py_lt), `__le__` = compare(py_le),
    `__gt__` = compare(py_gt), `__ge__` = compare(py_ge),
    append = function(self, x) {
      items(self)$append(one(self, x))
      py_none()
    },
    insert = function(self, i, x) {
      items(self)$insert(i, one(self, x))
      py_none()
    },
    extend = extend,
    fromlist = function(self, list) extend(self, list),
    frombytes = function(self, buffer) {
      add_bytes(self, need_bytes_like(buffer, "a bytes-like object is required, not '%s'"))
    },
    tolist = function(self) items(self)$copy(),
    tobytes = function(self) {
      code <- code_of(self)
      field <- list(code = code, size = struct_native_sizes()[[code]])
      joined_bytes(lapply(py_collect(items(self)), struct_pack_field, field = field, endian = .Platform$endian, fail = stop))
    },
    pop = function(self, i = -1L) {
      if (py_len(items(self)) == 0L) py_raise("IndexError", "pop from empty array")
      items(self)$pop(i)
    },
    remove = function(self, x) {
      reworded(items(self)$remove(x), "ValueError", "array.remove(x): x not in array")
      py_none()
    },
    index = function(self, x, ...) {
      reworded(items(self)$index(x, ...), "ValueError", "array.index(x): x not in array")
    },
    count = function(self, x) items(self)$count(x),
    reverse = function(self) {
      items(self)$reverse()
      py_none()
    }
  ))
  make_mod_env(array = cls, ArrayType = cls, typecodes = "bBuwhHiIlLqQfd")
}
