# Reference-semantics containers (`py_list`, `py_dict`, `py_set`, `py_tuple`)
# and `py_len()` / `py_hash()`.
#
# R lists copy on modify, which breaks Python code that mutates a list/dict/set
# through an alias or passes it into a function that calls `.append()`. Each
# `pyrt` container wraps an environment (or R6 object) so mutations are visible
# through all references without copying.

# Canonical hash-bucket key so `1L`, `1.0`, `TRUE`, and `as.bigz(1)` map to the
# same bucket in `py_dict` and `py_set` (just as `hash(1) == hash(1.0) ==
# hash(True)` in Python), while unhashable mutable containers raise `TypeError`.
#
# `use` says what the key is for, such as "a dict key", and `outer` is the whole
# key when `k` is a part of it.
hash_key <- function(k, use = NULL, outer = k) {
  if (!is.null(key <- .Call(ffi_scalar_hash_key, k))) return(key)
  if (inherits(k, "pyrt_frozenset")) {
    return(paste0("fset:(", paste(sort(k$.hashes, method = "radix"), collapse = ","), ")"))
  }
  if (inherits(k, "pyrt_list") || inherits(k, "pyrt_dict") || inherits(k, "pyrt_set")) {
    refuse_hash(type_label(k), use, outer)
  }
  if (inherits(k, "pyrt_instance")) {
    mro <- cls_field(k$`__class__`, "mro")
    hash_hit <- find_in_mro(mro, "__hash__")
    if (hash_hit$found && is.function(hash_hit$attr)) {
      # The hash of a value that derives from a built-in type.
      if (isTRUE(.subset2(hash_hit$owner, "builtin")) && has_data(k)) return(hash_key(data_of(k)))
      own_key <- get0("hash_key", envir = hash_hit$owner, inherits = FALSE)
      if (!is.null(own_key)) return(own_key(k))
      # `hash(int)` is the int itself, so an instance can share a bucket with it.
      return(hash_key(hash_hit$attr(k)))
    }
    if (hash_hit$found || find_in_mro(mro, "__eq__")$found) {
      refuse_hash(type_label(k), use, outer)
    }
    return(paste0("inst:", .subset2(k, ".id")))
  }
  if (inherits(k, "pyrt_class")) {
    own_hash <- metaclass_method(k, "__hash__")
    if (!is.null(own_hash)) return(hash_key(own_hash()))
    id <- if (!isTRUE(cls_field(k, "builtin"))) get0(".id", envir = unwrap_cls(k), inherits = FALSE)
    return(paste0("class:", if (is.null(id)) cls_field(k, "name") else id))
  }
  if (!is.null(type_name <- builtin_type_name(k))) return(paste0("type:", type_name))
  if (inherits(k, "pyrt_buffer")) {
    if (is_bytearray(k)) refuse_hash("bytearray", use, outer)
    if (!.subset2(k, ".readonly")) py_raise("ValueError", "cannot hash writable memoryview object")
    k <- bytes_of(k)
  }
  if (is_bytes(k)) return(paste0("bytes:", paste(k, collapse = "")))
  if (is.null(k)) return("none:")
  if (is_unsupported(k)) return(paste0("unsupported:", unsupported_label(k)))
  if (is_num_scalar(k)) {
    if (is.double(k) && is.nan(k)) return("nan:")
    if ((is_int_like(k) || is.logical(k))) {
      return(paste0("num:", as.character(as_bigz_exact(k))))
    }
    if (is.finite(k) && k == trunc(k)) {
      return(paste0("num:", as.character(gmp::as.bigz(k))))
    }
    return(paste0("num:", format(k, digits = 17, trim = TRUE)))
  }
  if (is.character(k) && length(k) == 1L) {
    return(paste0("str:", k))
  }
  if (inherits(k, "pyrt_tuple")) {
    sub_keys <- vapply(k$items, hash_key, character(1), use = use, outer = outer)
    return(paste0("tup:(", paste(nchar(sub_keys), sub_keys, sep = ":", collapse = ","), ")"))
  }
  paste0("obj:", paste(format(k), collapse = ";"))
}

refuse_hash <- function(type_name, use, outer) {
  reason <- sprintf("unhashable type: '%s'", type_name)
  if (!is.null(use)) reason <- sprintf("cannot use '%s' as %s (%s)", type_label(outer), use, reason)
  py_raise("TypeError", reason)
}

# Position of the first of `items` that equals `x`, or 0, and the hash key of `x`.
# `items` is `self$.keys` or `self$.items`, and `self$.hashes` holds their hash keys.
#
# `self$.index` finds the positions of a hash key. Code that does more to `.hashes`
# than adding elements at the end has to set it to `NULL`.
hash_position <- function(self, items, x) {
  hk <- .Call(ffi_scalar_hash_key, x)
  if (is.null(hk)) hk <- hash_key(x, if (is.null(.subset2(self, ".keys"))) "a set element" else "a dict key")
  hashes <- .subset2(self, ".hashes")
  n <- length(hashes)
  index <- NULL
  if (n > 8L) {
    index <- .subset2(self, ".index")
    if (is.null(index) || index[[1L]] != n) {
      index <- .Call(ffi_index_sync, index, hashes)
      self$.index <- index
    }
  }
  for (idx in .Call(ffi_index_find, index, hashes, hk)) {
    if (py_eq(items[[idx]], x)) return(list(idx = idx, hk = hk))
  }
  list(idx = 0L, hk = hk)
}

#' Python `len()` and container constructors (`list`, `tuple`, `dict`, `set`)
#'
#' Reference-semantics containers that mirror Python's built-in `list`,
#' `tuple`, `dict`, and `set` types (with 0-based indexing, negative indices,
#' slices, and Python methods such as `$append()`, `$extend()`, `$pop()`,
#' `$sort()`, `$get()`, `$setdefault()`, `$update()`, `$items()`, `$union()`,
#' `$intersection()`, etc.). Mutating a `py_list`, `py_dict`, or `py_set`
#' updates it in place across all variables referencing it.
#'
#' @param x An object passed to `py_len()`, or initial elements / iterable for
#'   `py_list()`, `py_tuple()`, `py_set()`, or `py_dict()`.
#' @param ... Additional named or unnamed arguments (for `py_dict(...)`,
#'   keyword pairs to insert).
#' @returns A container object (`pyrt_list`, `pyrt_tuple`, `pyrt_dict`, or
#'   `pyrt_set`), or an integer length from `py_len()`.
#' @export
#' @examples
#' xs <- py_list(list(10L, 20L, 30L))
#' alias <- xs
#' xs$append(40L)
#' py_len(alias)
#' py_getitem(alias, -1L)
py_len <- function(x) {
  if (inherits(x, "pyrt_list")) return(length(.subset2(x, ".items")))
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray") ||
      inherits(x, "pyrt_Series") || inherits(x, "pyrt_DataFrame")) {
    fn <- py_getattr_default(x, "__len__", NULL)
    if (!is.null(fn)) return(as.integer(fn()))
  }
  if (inherits(x, c("pyrt_list", "pyrt_dict", "pyrt_set", "pyrt_dict_view"))) {
    return(x$len())
  }
  if (inherits(x, "pyrt_tuple") || inherits(x, "pyrt_range")) {
    return(length(x$items))
  }
  if (inherits(x, "pyrt_buffer")) return(buffer_length(x))
  if (!is.null(method <- metaclass_method(x, "__len__"))) return(as.integer(method()))
  if (!is.null(members <- enum_members(x))) return(length(canonical_members(members)))
  if (is.null(x) || is_num_scalar(x) || is.function(x)) {
    py_raise("TypeError", sprintf("object of type '%s' has no len()", type_label(x)))
  }
  if (is.character(x) && length(x) == 1L) {
    return(nchar(enc2utf8(x), type = "chars"))
  }
  length(x)
}

coerce_items <- function(x) {
  if (is.null(x)) return(list())
  if (inherits(x, "pyrt_ndarray")) {
    n <- x$.shape[[1L]]
    return(lapply(seq(0L, n - 1L), function(i) ndarray_getitem(x, i)))
  }
  if (inherits(x, "pyrt_Series")) return(as.list(x$.vals))
  if (inherits(x, "pyrt_list")) return(x$as_r_list())
  if (inherits(x, "pyrt_tuple")) return(x$items)
  if (inherits(x, c("pyrt_set", "pyrt_dict_view"))) return(x$as_r_list())
  if (inherits(x, "pyrt_dict")) return(x$.keys)
  if (inherits(x, "pyrt_iterator") || inherits(x, "pyrt_generator") ||
      inherits(x, "pyrt_instance") || inherits(x, "pyrt_class")) {
    return(py_collect(x))
  }
  if (is.character(x) && length(x) == 1L) return(as.list(str_chars(x)))
  if (inherits(x, "pyrt_range")) return(x$items)
  if (is_bytes(x) || inherits(x, "pyrt_buffer")) return(as.list(as.integer(bytes_of(x))))
  as.list(x)
}

# Order `keys` as Python's `list.sort()` does: stable, using only `<`.
stable_order <- function(keys, reverse = FALSE) {
  is_plain <- function(test) all(vapply(keys, test, logical(1)))
  if (is_plain(function(k) is.integer(k) && length(k) == 1L && !is.na(k)) ||
      is_plain(function(k) is.double(k) && length(k) == 1L && !is.na(k))) {
    vals <- unlist(keys)
    return(order(if (reverse) -as.double(vals) else vals, method = "radix"))
  }
  if (is_plain(function(k) is.character(k) && length(k) == 1L)) {
    ranks <- match(unlist(keys), sort(unique(enc2utf8(unlist(keys))), method = "radix"))
    return(order(if (reverse) -ranks else ranks, method = "radix"))
  }
  before <- if (reverse) function(a, b) py_lt(keys[[b]], keys[[a]]) else function(a, b) py_lt(keys[[a]], keys[[b]])
  merge_sort <- function(idx) {
    n <- length(idx)
    if (n <= 1L) return(idx)
    half <- n %/% 2L
    left <- merge_sort(idx[seq_len(half)])
    right <- merge_sort(idx[seq.int(half + 1L, n)])
    out <- integer(n)
    i <- 1L
    j <- 1L
    for (pos in seq_len(n)) {
      take_right <- i > length(left) || (j <= length(right) && before(right[[j]], left[[i]]))
      if (take_right) {
        out[[pos]] <- right[[j]]
        j <- j + 1L
      } else {
        out[[pos]] <- left[[i]]
        i <- i + 1L
      }
    }
    out
  }
  merge_sort(seq_along(keys))
}

# ---- py_tuple (immutable) ---------------------------------------------------

#' @rdname py_len
#' @export
py_tuple <- function(x = NULL) {
  items <- unname(coerce_items(x))
  self <- new.env(parent = emptyenv())
  self$items <- items
  self$len <- function() length(self$items)
  self$as_r_list <- function() self$items
  self$count <- function(value) {
    sum(vapply(self$items, function(el) py_eq(el, value), logical(1)))
  }
  self$index <- function(value, start = 0L, stop = NULL) {
    n <- length(self$items)
    s <- clamp_slice_bound(as.integer(start), n)
    e <- if (is.null(stop)) n else clamp_slice_bound(as.integer(stop), n)
    if (e > s) {
      for (i in seq.int(s + 1L, e)) {
        if (py_eq(self$items[[i]], value)) return(i - 1L)
      }
    }
    py_raise("ValueError", "tuple.index(x): x not in tuple")
  }
  class(self) <- c("pyrt_tuple", "pyrt_container")
  self
}

#' @export
format.pyrt_tuple <- function(x, ...) {
  n <- length(x$items)
  if (n == 0L) return("()")
  strs <- vapply(x$items, py_repr, character(1))
  if (n == 1L) return(paste0("(", strs[[1L]], ",)"))
  paste0("(", paste(strs, collapse = ", "), ")")
}

#' @export
print.pyrt_tuple <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @export
as.list.pyrt_tuple <- function(x, ...) {
  x$items
}

#' @export
`[[.pyrt_tuple` <- function(x, i, ...) {
  x$items[[i]]
}

# ---- py_list (mutable reference semantics) ----------------------------------

#' @rdname py_len
#' @export
py_list <- function(x = NULL) {
  self <- new.env(parent = emptyenv())
  self$.items <- unname(coerce_items(x))

  self$len <- function() length(self$.items)
  self$as_r_list <- function() self$.items

  self$append <- function(item) {
    force(item)
    # With a second reference to the items, R would copy them all.
    items <- .subset2(self, ".items")
    on.exit(self$.items <- items)
    self$.items <- NULL
    items[length(items) + 1L] <- list(item)
    invisible(NULL)
  }
  self$extend <- function(iterable) {
    more <- coerce_items(iterable)
    if (length(more) > 0L) {
      self$.items <- c(self$.items, unname(more))
    }
    invisible(NULL)
  }
  self$insert <- function(index, item) {
    n <- length(self$.items)
    idx <- clamp_slice_bound(as.integer(index), n)
    if (idx <= 0L) {
      self$.items <- c(list(item), self$.items)
    } else if (idx >= n) {
      self$.items[n + 1L] <- list(item)
    } else {
      self$.items <- c(self$.items[seq_len(idx)], list(item), self$.items[seq.int(idx + 1L, n)])
    }
    invisible(NULL)
  }
  self$pop <- function(index = -1L) {
    n <- length(self$.items)
    if (n == 0L) py_raise("IndexError", "pop from empty list")
    r_idx <- norm_index(as.integer(index), n, "pop index out of range")
    val <- self$.items[[r_idx]]
    self$.items <- self$.items[-r_idx]
    val
  }
  self$remove <- function(value) {
    for (i in seq_along(self$.items)) {
      if (py_eq(self$.items[[i]], value)) {
        self$.items <- self$.items[-i]
        return(invisible(NULL))
      }
    }
    py_raise("ValueError", "list.remove(x): x not in list")
  }
  self$clear <- function() {
    self$.items <- list()
    invisible(NULL)
  }
  self$copy <- function() {
    py_list(self$.items)
  }
  self$reverse <- function() {
    self$.items <- rev(self$.items)
    invisible(NULL)
  }
  self$count <- function(value) {
    sum(vapply(self$.items, function(el) py_eq(el, value), logical(1)))
  }
  self$index <- function(value, start = 0L, stop = NULL) {
    n <- length(self$.items)
    s <- clamp_slice_bound(as.integer(start), n)
    e <- if (is.null(stop)) n else clamp_slice_bound(as.integer(stop), n)
    if (e > s) {
      for (i in seq.int(s + 1L, e)) {
        if (py_eq(self$.items[[i]], value)) return(i - 1L)
      }
    }
    py_raise("ValueError", "list.index(x): x not in list")
  }
  self$sort <- function(key = NULL, reverse = FALSE) {
    n <- length(self$.items)
    if (n <= 1L) return(invisible(NULL))
    keys <- if (is.null(key)) self$.items else lapply(self$.items, function(el) py_call(key, list(el)))
    self$.items <- self$.items[stable_order(keys, py_bool(reverse))]
    invisible(NULL)
  }

  class(self) <- c("pyrt_list", "pyrt_container")
  self
}

#' @export
format.pyrt_list <- function(x, ...) {
  strs <- vapply(x$.items, py_repr, character(1))
  paste0("[", paste(strs, collapse = ", "), "]")
}

#' @export
print.pyrt_list <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @export
as.list.pyrt_list <- function(x, ...) {
  x$as_r_list()
}

#' @export
`[[.pyrt_list` <- function(x, i, ...) {
  x$.items[[i]]
}

# ---- py_dict (insertion-ordered, arbitrary hashable keys) -------------------

missing_sentinel <- structure(list(), class = "pyrt_missing")

#' @rdname py_len
#' @export
py_dict <- function(x = NULL, ...) {
  self <- new.env(parent = emptyenv())
  self$.hashes <- character()
  self$.keys <- list()
  self$.vals <- list()

  find_pos <- function(k) hash_position(self, self$.keys, k)

  self$len <- function() length(self$.keys)

  self$set <- function(key, value) {
    force(value)
    loc <- find_pos(key)
    position <- loc$idx
    # As in `append()` of a list: one reference, so that R does not copy.
    vals <- .subset2(self, ".vals")
    if (position == 0L) {
      keys <- .subset2(self, ".keys")
      hashes <- .subset2(self, ".hashes")
      position <- length(keys) + 1L
      on.exit({
        self$.hashes <- hashes
        self$.keys <- keys
      })
      self$.keys <- NULL
      self$.hashes <- NULL
      hashes[[position]] <- loc$hk
      keys[position] <- list(key)
    }
    on.exit(self$.vals <- vals, add = TRUE)
    self$.vals <- NULL
    vals[position] <- list(value)
    invisible(value)
  }

  self$getitem <- function(key) {
    loc <- find_pos(key)
    if (loc$idx == 0L) py_raise("KeyError", key)
    self$.vals[[loc$idx]]
  }

  self$get <- function(key, default = NULL) {
    loc <- find_pos(key)
    if (loc$idx == 0L) default else self$.vals[[loc$idx]]
  }

  self$contains <- function(key) {
    find_pos(key)$idx > 0L
  }

  self$delitem <- function(key) {
    loc <- find_pos(key)
    if (loc$idx == 0L) py_raise("KeyError", key)
    i <- loc$idx
    self$.index <- NULL
    self$.hashes <- self$.hashes[-i]
    self$.keys <- self$.keys[-i]
    self$.vals <- self$.vals[-i]
    invisible(NULL)
  }

  self$pop <- function(key, default = missing_sentinel) {
    # CPython does not hash the key when there is nothing to find.
    loc <- if (length(self$.keys) == 0L) list(idx = 0L) else find_pos(key)
    if (loc$idx == 0L) {
      if (inherits(default, "pyrt_missing")) py_raise("KeyError", key)
      return(default)
    }
    val <- self$.vals[[loc$idx]]
    self$delitem(key)
    val
  }

  self$popitem <- function() {
    n <- length(self$.keys)
    if (n == 0L) py_raise("KeyError", "popitem(): dictionary is empty")
    k <- self$.keys[[n]]
    v <- self$.vals[[n]]
    self$.index <- NULL
    self$.hashes <- self$.hashes[-n]
    self$.keys <- self$.keys[-n]
    self$.vals <- self$.vals[-n]
    py_tuple(list(k, v))
  }

  self$setdefault <- function(key, default = NULL) {
    loc <- find_pos(key)
    if (loc$idx > 0L) return(self$.vals[[loc$idx]])
    self$set(key, default)
    default
  }

  self$clear <- function() {
    self$.index <- NULL
    self$.hashes <- character()
    self$.keys <- list()
    self$.vals <- list()
    invisible(NULL)
  }

  self$copy <- function() {
    out <- py_dict()
    out$.hashes <- self$.hashes
    out$.keys <- self$.keys
    out$.vals <- self$.vals
    out
  }

  add_dict_views(self)

  self$update <- function(other = NULL, ...) {
    other <- as_mapping(other)
    if (!is.null(other)) {
      if (inherits(other, "pyrt_dict")) {
        for (i in seq_along(other$.keys)) {
          self$set(other$.keys[[i]], other$.vals[[i]])
        }
      } else if (is.list(other) && !is.null(names(other))) {
        nms <- names(other)
        for (i in seq_along(other)) self$set(nms[[i]], other[[i]])
      } else {
        for (pair in coerce_items(other)) {
          els <- coerce_items(pair)
          if (length(els) != 2L) py_raise("ValueError", "dictionary update sequence element has length != 2")
          self$set(els[[1L]], els[[2L]])
        }
      }
    }
    dots <- list(...)
    if (length(dots) > 0L) {
      nms <- names(dots)
      for (i in seq_along(dots)) self$set(nms[[i]], dots[[i]])
    }
    invisible(NULL)
  }

  self$equals <- function(other) {
    other <- data_of(other)
    if (!inherits(other, "pyrt_dict")) return(FALSE)
    if (length(self$.keys) != length(other$.keys)) return(FALSE)
    for (i in seq_along(self$.keys)) {
      k <- self$.keys[[i]]
      if (!other$contains(k)) return(FALSE)
      if (!py_eq(self$.vals[[i]], other$getitem(k))) return(FALSE)
    }
    TRUE
  }

  if (!is.null(x) || ...length() > 0L) {
    self$update(x, ...)
  }
  class(self) <- c("pyrt_dict", "pyrt_container")
  self
}

#' @export
format.pyrt_dict <- function(x, ...) {
  n <- length(x$.keys)
  if (n == 0L) return("{}")
  parts <- character(n)
  for (i in seq_len(n)) {
    parts[[i]] <- paste0(py_repr(x$.keys[[i]]), ": ", py_repr(x$.vals[[i]]))
  }
  paste0("{", paste(parts, collapse = ", "), "}")
}

#' @export
print.pyrt_dict <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

# ---- py_set (mutable reference semantics) -----------------------------------

#' @rdname py_len
#' @export
py_set <- function(x = NULL) {
  self <- new.env(parent = emptyenv())
  self$.hashes <- character()
  self$.items <- list()

  find_pos <- function(v) hash_position(self, self$.items, v)

  self$len <- function() length(self$.items)
  self$as_r_list <- function() self$.items
  self$contains <- function(v) find_pos(v)$idx > 0L

  self$add <- function(v) {
    force(v)
    loc <- find_pos(v)
    if (loc$idx == 0L) {
      items <- .subset2(self, ".items")
      hashes <- .subset2(self, ".hashes")
      on.exit({
        self$.items <- items
        self$.hashes <- hashes
      })
      self$.items <- NULL
      self$.hashes <- NULL
      n <- length(items) + 1L
      hashes[[n]] <- loc$hk
      items[n] <- list(v)
    }
    invisible(NULL)
  }
  self$discard <- function(v) {
    loc <- find_pos(v)
    if (loc$idx > 0L) {
      i <- loc$idx
      self$.index <- NULL
      self$.hashes <- self$.hashes[-i]
      self$.items <- self$.items[-i]
    }
    invisible(NULL)
  }
  self$remove <- function(v) {
    loc <- find_pos(v)
    if (loc$idx == 0L) py_raise("KeyError", v)
    i <- loc$idx
    self$.index <- NULL
    self$.hashes <- self$.hashes[-i]
    self$.items <- self$.items[-i]
    invisible(NULL)
  }
  self$pop <- function() {
    if (length(self$.items) == 0L) py_raise("KeyError", "pop from an empty set")
    v <- self$.items[[1L]]
    self$.index <- NULL
    self$.hashes <- self$.hashes[-1L]
    self$.items <- self$.items[-1L]
    v
  }
  self$clear <- function() {
    self$.index <- NULL
    self$.hashes <- character()
    self$.items <- list()
    invisible(NULL)
  }
  self$copy <- function() {
    out <- py_set()
    out$.hashes <- self$.hashes
    out$.items <- self$.items
    out
  }
  self$update <- function(...) {
    for (it in list(...)) {
      for (el in coerce_items(it)) self$add(el)
    }
    invisible(NULL)
  }
  self$union <- function(...) {
    out <- self$copy()
    out$update(...)
    out
  }
  self$intersection <- function(other) {
    other_s <- if (inherits(other, "pyrt_set")) other else py_set(other)
    out <- py_set()
    for (el in self$.items) if (other_s$contains(el)) out$add(el)
    out
  }
  self$difference <- function(other) {
    other_s <- if (inherits(other, "pyrt_set")) other else py_set(other)
    out <- py_set()
    for (el in self$.items) if (!other_s$contains(el)) out$add(el)
    out
  }
  self$symmetric_difference <- function(other) {
    other_s <- if (inherits(other, "pyrt_set")) other else py_set(other)
    out <- self$difference(other_s)
    for (el in other_s$.items) if (!self$contains(el)) out$add(el)
    out
  }
  self$issubset <- function(other) {
    other_s <- if (inherits(other, "pyrt_set")) other else py_set(other)
    for (el in self$.items) if (!other_s$contains(el)) return(FALSE)
    TRUE
  }
  self$issuperset <- function(other) {
    other_s <- if (inherits(other, "pyrt_set")) other else py_set(other)
    other_s$issubset(self)
  }
  self$isdisjoint <- function(other) length(self$intersection(other)$.items) == 0L
  self$equals <- function(other) {
    if (!inherits(other, "pyrt_set")) return(FALSE)
    length(self$.items) == length(other$.items) && self$issubset(other)
  }

  if (!is.null(x)) {
    for (el in coerce_items(x)) self$add(el)
  }
  class(self) <- c("pyrt_set", "pyrt_container")
  self
}

#' @export
format.pyrt_set <- function(x, ...) {
  frozen <- inherits(x, "pyrt_frozenset")
  if (length(x$.items) == 0L) return(if (frozen) "frozenset()" else "set()")
  strs <- vapply(x$.items, py_repr, character(1))
  body <- paste0("{", paste(strs, collapse = ", "), "}")
  if (frozen) paste0("frozenset(", body, ")") else body
}

py_frozenset <- function(x = NULL) {
  self <- py_set(x)
  rm(list = c("add", "discard", "remove", "pop", "clear", "update"), envir = self)
  for (op in c("union", "intersection", "difference", "symmetric_difference")) {
    self[[op]] <- local({
      mutable_op <- op
      function(...) py_frozenset(py_set(x$.items)[[mutable_op]](...))
    }, envir = list2env(list(op = op, x = self), parent = environment(py_frozenset)))
  }
  self$copy <- function() self
  class(self) <- c("pyrt_frozenset", class(self))
  self
}

#' @export
print.pyrt_set <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}
