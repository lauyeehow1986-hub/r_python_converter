# 0-based indexing, negative indices, `slice(start, stop, step)`, subscript
# reading/writing/deletion (`py_getitem`, `py_setitem`, `py_delitem`), and
# sequence unpacking (`a, *b, c = rhs`).

norm_index <- function(i, n, err_msg = "index out of range") {
  idx <- if (i < 0L) n + i else i
  if (idx < 0L || idx >= n) py_raise("IndexError", err_msg)
  idx + 1L
}

# An index must be an integer: `x[1.5]` and `x["a"]` are errors, not `x[1]`.
as_index <- function(key, what) {
  if (is.integer(key) && !is.object(key) && length(key) == 1L && !is.na(key)) return(key)
  if (is_int_like(key) || (is.logical(key) && length(key) == 1L)) return(as.integer(key))
  if (inherits(key, "pyrt_instance")) {
    fn <- special_method(key, "__index__")
    if (!is.null(fn)) return(as.integer(fn()))
  }
  # R users index with doubles such as `x[1]`.
  if (is.double(key) && length(key) == 1L && is.finite(key) && key == trunc(key)) {
    return(as.integer(key))
  }
  py_raise("TypeError", sprintf("%s must be integers or slices, not %s", what, type_label(key)))
}

clamp_slice_bound <- function(i, n) {
  idx <- if (i < 0L) n + i else i
  max(0L, min(n, idx))
}

#' Python `slice()` and 0-based subscript helpers
#'
#' `py_slice(start, stop, step)` constructs a Python slice object (including its
#' `$indices(length)` method). `py_getitem()`, `py_setitem()`, and `py_delitem()`
#' implement 0-based indexing, negative indices, slices with arbitrary positive
#' or negative steps (including extended slice assignment and deletion on
#' `py_list`), dictionary key lookup, string slicing, and `__getitem__` /
#' `__setitem__` / `__delitem__` dunder dispatch on custom classes.
#' `py_unpack()` implements Python's sequence and starred unpacking (`a, *b, c =
#' seq`), raising `ValueError` when the item count does not match.
#'
#' @param start,stop,step Slice bounds (`NULL` for omitted bounds; `step` cannot
#'   be `0L`).
#' @param x Target object (container, string, vector, or `pyrt_instance`).
#' @param key 0-based integer index, `pyrt_slice`, dictionary key, or `py_tuple`
#'   of indices.
#' @param value Replacement value for `py_setitem()`.
#' @param n_before Number of mandatory targets before a starred target (or the
#'   exact target count when `has_star = FALSE`).
#' @param n_after Number of mandatory targets after the starred target.
#' @param has_star Logical; `TRUE` when the target list contains `*rest`.
#' @returns `py_slice()` returns a `pyrt_slice` object; `py_getitem()` returns
#'   the indexed element or sliced sub-container; `py_setitem()` and
#'   `py_delitem()` mutate reference containers in place and return the modified
#'   object invisibly; `py_unpack()` returns a flat R `list` of unpacked values.
#' @export
#' @examples
#' xs <- py_list(list("a", "b", "c", "d", "e"))
#' py_getitem(xs, -1L)
#' py_getitem(xs, py_slice(1L, 4L, 2L))
#' py_setitem(xs, py_slice(1L, 3L), list("B", "C", "CC"))
#' xs
py_slice <- function(start = NULL, stop = NULL, step = NULL) {
  s <- list(
    start = start,
    stop = stop,
    step = step,
    indices = function(length) {
      ind <- slice_indices_tuple(start, stop, step, as.integer(length))
      py_tuple(list(ind$start, ind$stop, if (is.null(step)) 1L else index_value(step)))
    }
  )
  class(s) <- "pyrt_slice"
  s
}

#' @export
format.pyrt_slice <- function(x, ...) {
  sprintf("slice(%s, %s, %s)", py_repr(x$start), py_repr(x$stop), py_repr(x$step))
}

slice_parts <- function(x) py_tuple(list(x$start, x$stop, x$step))

# A part of a slice as an R integer. Larger numbers mean the end of any sequence.
slice_bound <- function(x) {
  if (is.integer(x) && !is.object(x) && length(x) == 1L && !is.na(x)) return(x)
  if (inherits(x, "pyrt_instance")) {
    x <- if (has_data(x) || !is.null(special_method(x, "__index__"))) index_value(x)
  }
  whole <- is_int_like(x) || (length(x) == 1L && (is.logical(x) || (is.double(x) && isTRUE(x == trunc(x)))))
  if (!whole) py_raise("TypeError", "slice indices must be integers or None or have an __index__ method")
  if (is.integer(x) || is.logical(x)) return(as.integer(x))
  limit <- .Machine$integer.max
  if (x > limit) limit else if (x < -limit) -limit else as.integer(x)
}

# Reproduces Python's `slice(start, stop, step).indices(n)` -> (start, stop, step).
slice_indices_tuple <- function(start, stop, step, n) {
  st <- if (is.null(step)) 1L else slice_bound(step)
  if (st == 0L) py_raise("ValueError", "slice step cannot be zero")
  if (st > 0L) {
    s <- if (is.null(start)) 0L else slice_bound(start)
    if (s < 0L) s <- max(0L, n + s) else s <- min(n, s)
    e <- if (is.null(stop)) n else slice_bound(stop)
    if (e < 0L) e <- max(0L, n + e) else e <- min(n, e)
  } else {
    s <- if (is.null(start)) n - 1L else slice_bound(start)
    if (s < 0L) s <- max(-1L, n + s) else s <- min(n - 1L, s)
    if (is.null(stop)) {
      e <- -1L
    } else {
      e <- slice_bound(stop)
      e <- if (e < 0L) max(-1L, n + e) else min(n - 1L, e)
    }
  }
  list(start = s, stop = e, step = st)
}

# Compute 1-based R positions selected by a `pyrt_slice` on a sequence of length `n`.
slice_r_positions <- function(sl, n) {
  ind <- slice_indices_tuple(sl$start, sl$stop, sl$step, n)
  s <- ind$start
  e <- ind$stop
  st <- ind$step
  if ((st > 0L && s >= e) || (st < 0L && s <= e)) {
    return(integer())
  }
  if (st > 0L) {
    seq.int(s, e - 1L, by = st) + 1L
  } else {
    seq.int(s, e + 1L, by = st) + 1L
  }
}

str_slice <- function(s, sl) {
  if (is.null(sl$step)) {
    start <- if (is.null(sl$start)) 0L else slice_bound(sl$start)
    stop <- if (is.null(sl$stop)) .Machine$integer.max else slice_bound(sl$stop)
    return(.Call(ffi_text_part, s, start, stop, FALSE))
  }
  chars <- str_chars(s)
  paste0(chars[slice_r_positions(sl, length(chars))], collapse = "")
}

#' @rdname py_slice
#' @export
py_getitem <- function(x, key) {
  if (inherits(x, "pyrt_dict")) return(.subset2(x, "getitem")(key))
  if (!is.object(x) && is.character(x) && length(x) == 1L) {
    if (inherits(key, "pyrt_slice")) return(str_slice(x, key))
    char <- .Call(ffi_text_part, x, as_index(key, "string indices"), 0L, TRUE)
    if (is.null(char)) py_raise("IndexError", "string index out of range")
    return(char)
  }
  if (is.integer(key) && !is.object(key) && length(key) == 1L) {
    # The usual case of a list or tuple and a valid position.
    items <- if (inherits(x, "pyrt_list")) .subset2(x, ".items") else if (inherits(x, "pyrt_tuple")) .subset2(x, "items")
    n <- length(items)
    position <- if (key < 0L) key + n + 1L else key + 1L
    if (position > 0L && position <= n) return(items[[position]])
  }
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray") ||
      inherits(x, "pyrt_Series") || inherits(x, "pyrt_DataFrame")) {
    fn <- special_method(x, "__getitem__")
    if (!is.null(fn)) return(fn(key))
    py_raise("TypeError", paste0("'", type_label(x), "' object is not subscriptable"))
  }
  if (inherits(x, "pyrt_re_Match")) {
    return(x$group(key))
  }
  if (inherits(x, "pyrt_class")) {
    method <- metaclass_method(x, "__getitem__")
    if (is.null(method)) method <- class_getattr(x, "__class_getitem__", NULL)
    if (!is.null(method)) return(method(key))
  }
  if (!is.null(members <- enum_members(x))) {
    if (!(key %in% names(members))) py_raise("KeyError", key)
    return(members[[key]])
  }
  if (is_union_form(x) || is_generic(x)) return(py_type_hint(x, key))
  if (inherits(x, "pyrt_list")) {
    items <- x$.items
    if (inherits(key, "pyrt_slice")) {
      pos <- slice_r_positions(key, length(items))
      return(py_list(items[pos]))
    }
    r_idx <- norm_index(as_index(key, "list indices"), length(items), "list index out of range")
    return(items[[r_idx]])
  }
  if (inherits(x, "pyrt_range")) {
    if (inherits(key, "pyrt_slice")) {
      ind <- slice_indices_tuple(key$start, key$stop, key$step, range_length(x))
      return(py_range(
        x$start + ind$start * x$step, x$start + ind$stop * x$step, x$step * ind$step
      ))
    }
    return(range_item(x, norm_index(as_index(key, "range indices"), range_length(x), "range object index out of range") - 1L))
  }
  if (inherits(x, "pyrt_tuple")) {
    items <- x$items
    if (inherits(key, "pyrt_slice")) {
      pos <- slice_r_positions(key, length(items))
      return(py_tuple(items[pos]))
    }
    r_idx <- norm_index(as_index(key, "tuple indices"), length(items), "tuple index out of range")
    return(items[[r_idx]])
  }
  if (is_bytes(x)) {
    if (inherits(key, "pyrt_slice")) return(x[slice_r_positions(key, length(x))])
    r_idx <- norm_index(as_index(key, "byte indices"), length(x), "index out of range")
    return(as.integer(x[[r_idx]]))
  }
  if (inherits(x, "pyrt_buffer")) return(buffer_getitem(x, key))
  if (is.null(x) || is_num_scalar(x) || is.function(x)) {
    py_raise("TypeError", sprintf("'%s' object is not subscriptable", type_label(x)))
  }
  if (is.vector(x) || is.list(x)) {
    if (inherits(key, "pyrt_slice")) {
      pos <- slice_r_positions(key, length(x))
      return(x[pos])
    }
    r_idx <- norm_index(as.integer(key), length(x), "index out of range")
    return(x[[r_idx]])
  }
  py_raise("TypeError", sprintf("'%s' object is not subscriptable", type_label(x)))
}

#' @rdname py_slice
#' @export
py_setitem <- function(x, key, value) {
  if (inherits(x, "pyrt_instance") || inherits(x, "pyrt_ndarray") || inherits(x, "pyrt_DataFrame")) {
    fn <- special_method(x, "__setitem__")
    if (!is.null(fn)) {
      fn(key, value)
      return(invisible(x))
    }
    py_raise("TypeError", paste0("'", type_label(x), "' object does not support item assignment"))
  }
  if (inherits(x, "pyrt_dict")) {
    x$set(key, value)
    return(invisible(x))
  }
  if (inherits(x, "pyrt_list")) {
    n <- length(x$.items)
    if (inherits(key, "pyrt_slice")) {
      repl <- unname(coerce_items(value))
      st <- if (is.null(key$step)) 1L else key$step
      if (st == 1L) {
        ind <- slice_indices_tuple(key$start, key$stop, 1L, n)
        s <- ind$start
        e <- max(s, ind$stop)
        before <- if (s > 0L) x$.items[seq_len(s)] else list()
        after <- if (e < n) x$.items[seq.int(e + 1L, n)] else list()
        x$.items <- c(before, repl, after)
      } else {
        pos <- slice_r_positions(key, n)
        if (length(pos) != length(repl)) {
          py_raise(
            "ValueError",
            sprintf("attempt to assign sequence of size %d to extended slice of size %d",
                    length(repl), length(pos))
          )
        }
        for (i in seq_along(pos)) {
          x$.items[pos[[i]]] <- list(repl[[i]])
        }
      }
      return(invisible(x))
    }
    r_idx <- norm_index(as_index(key, "list indices"), n, "list assignment index out of range")
    force(value)
    # With a second reference to the items, R would copy them all.
    items <- .subset2(x, ".items")
    on.exit(assign(".items", items, envir = x))
    assign(".items", NULL, envir = x)
    items[r_idx] <- list(value)
    return(invisible(x))
  }
  if (inherits(x, "pyrt_buffer")) {
    buffer_setitem(x, key, value)
    return(invisible(x))
  }
  if (!is.null(method <- metaclass_method(x, "__setitem__"))) {
    method(key, value)
    return(invisible(x))
  }
  py_raise("TypeError", sprintf("'%s' object does not support item assignment", type_label(x)))
}

#' @rdname py_slice
#' @export
py_delitem <- function(x, key) {
  if (inherits(x, "pyrt_instance")) {
    fn <- special_method(x, "__delitem__")
    if (!is.null(fn)) {
      fn(key)
      return(invisible(x))
    }
    py_raise("TypeError", paste0("'", type_label(x), "' object does not support item deletion"))
  }
  if (inherits(x, "pyrt_dict")) {
    x$delitem(key)
    return(invisible(x))
  }
  if (inherits(x, "pyrt_list")) {
    n <- length(x$.items)
    if (inherits(key, "pyrt_slice")) {
      pos <- slice_r_positions(key, n)
      if (length(pos) > 0L) {
        x$.items <- x$.items[-pos]
      }
      return(invisible(x))
    }
    r_idx <- norm_index(as_index(key, "list indices"), n, "list assignment index out of range")
    x$.items <- x$.items[-r_idx]
    return(invisible(x))
  }
  if (inherits(x, "pyrt_buffer")) {
    buffer_delitem(x, key)
    return(invisible(x))
  }
  if (!is.null(method <- metaclass_method(x, "__delitem__"))) {
    method(key)
    return(invisible(x))
  }
  py_raise("TypeError", sprintf("'%s' object doesn't support item deletion", type_label(x)))
}

#' @rdname py_slice
#' @export
py_unpack <- function(x, n_before, n_after = 0L, has_star = FALSE) {
  items <- coerce_items(x)
  n <- length(items)
  n_before <- as.integer(n_before)
  n_after <- as.integer(n_after)

  if (!isTRUE(has_star)) {
    if (n < n_before) {
      py_raise("ValueError", sprintf("not enough values to unpack (expected %d, got %d)", n_before, n))
    }
    if (n > n_before) {
      # Python knows the length of these types only.
      sized <- py_isinstance(x, "list") || py_isinstance(x, "tuple") || py_isinstance(x, "dict")
      py_raise("ValueError", sprintf(
        "too many values to unpack (expected %d%s)", n_before, if (sized) sprintf(", got %d", n) else ""
      ))
    }
    return(items)
  }

  min_req <- n_before + n_after
  if (n < min_req) {
    py_raise("ValueError", sprintf("not enough values to unpack (expected at least %d, got %d)", min_req, n))
  }
  head_part <- if (n_before > 0L) items[seq_len(n_before)] else list()
  tail_part <- if (n_after > 0L) items[seq.int(n - n_after + 1L, n)] else list()
  mid_len <- n - min_req
  mid_items <- if (mid_len > 0L) items[seq.int(n_before + 1L, n_before + mid_len)] else list()
  c(head_part, list(py_list(mid_items)), tail_part)
}

# Whether `x[...]` is a type hint such as `list[int]` or `Stack[T]`. Type
# parameters have no effect when the code runs, so the result is `x` itself.
is_generic <- function(x) {
  if (inherits(x, "pyrt_typing_form")) return(TRUE)
  type_name <- builtin_type_name(x)
  if (!is.null(type_name)) return(type_name %in% c("list", "dict", "tuple", "set", "frozenset", "type", collections_types))
  inherits(x, "pyrt_class") && any(vapply(cls_field(x, "mro"), function(k) {
    isTRUE(get0("generic", envir = k, inherits = FALSE))
  }, logical(1)))
}
