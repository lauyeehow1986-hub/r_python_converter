# `py_set` and `py_frozenset`.
#
# `.items` holds the elements, `.hashes` their hash keys, and `.table` where
# CPython would keep them (see `src/setorder.c`): `NULL` for an empty set and
# `FALSE` if the order in CPython is not fixed. Elements are added at the end of
# `.items`. `settle_set()` brings them into the order of the table, so code that
# shows or visits the elements calls `set_elements()`.

# The hash that CPython gives to `x`, as the 64 bits of a double. `NULL` if it
# differs between two runs of a program, such as for text.
python_hash <- function(x) {
  if (!is.null(hash <- .Call(ffi_hash, x, "number"))) return(hash)
  if (is.null(x)) return(.Call(ffi_hash, "4238894112", "digits"))
  if (inherits(x, "bigz")) return(.Call(ffi_hash, as.character(x), "digits"))
  if (inherits(x, "pyrt_tuple")) return(hash_of_parts(x$items, "tuple"))
  if (inherits(x, "pyrt_frozenset")) return(hash_of_parts(x$.items, "frozenset"))
  if (inherits(x, "pyrt_range")) return(hash_of_parts(range_parts(x), "tuple"))
  if (inherits(x, "pyrt_instance")) {
    key <- hash_key(x)
    if (grepl("^num:-?[0-9]+$", key)) return(.Call(ffi_hash, substring(key, 5L), "digits"))
  }
  NULL
}

hash_of_parts <- function(items, kind) {
  hashes <- numeric(length(items))
  for (i in seq_along(items)) {
    hash <- python_hash(items[[i]])
    if (is.null(hash)) return(NULL)
    hashes[[i]] <- hash
  }
  .Call(ffi_hash, hashes, kind)
}

settle_set <- function(self) {
  table <- .subset2(self, ".table")
  if (is.raw(table) && !is.null(order <- .Call(ffi_set_order, table))) {
    self$.index <- NULL
    self$.items <- self$.items[order]
    self$.hashes <- self$.hashes[order]
  }
  self
}

set_elements <- function(self) .subset2(settle_set(self), ".items")

as_set <- function(x) if (inherits(x, "pyrt_set")) x else py_set(x)

# Add an element that the set does not have. `hash_key` is its hash key.
insert_element <- function(self, v, hash_key) {
  items <- .subset2(self, ".items")
  hashes <- .subset2(self, ".hashes")
  on.exit({
    self$.items <- items
    self$.hashes <- hashes
  })
  self$.items <- NULL
  self$.hashes <- NULL
  n <- length(items) + 1L
  hashes[[n]] <- hash_key
  items[n] <- list(v)
  table <- .subset2(self, ".table")
  if (isFALSE(table)) return(invisible(NULL))
  added <- .Call(ffi_set_add, table, v, n, NULL)
  if (is.null(added)) {
    hash <- python_hash(v)
    added <- if (is.null(hash)) FALSE else .Call(ffi_set_add, table, v, n, hash)
  }
  self$.table <- added
  invisible(NULL)
}

# Take the element at `position` out of `.items`.
drop_element <- function(self, position) {
  self$.index <- NULL
  self$.hashes <- self$.hashes[-position]
  self$.items <- self$.items[-position]
  invisible(NULL)
}

remove_element <- function(self, v) {
  position <- hash_position(self, self$.items, v)$idx
  if (position == 0L) return(FALSE)
  if (is.raw(self$.table)) self$.table <- .Call(ffi_set_discard, self$.table, position)
  drop_element(self, position)
  TRUE
}

reserve_elements <- function(self, more) {
  if (!isFALSE(self$.table) && more > 0L) self$.table <- .Call(ffi_set_reserve, self$.table, more)
}

# Make `self` hold what `other` holds.
replace_elements <- function(self, other) {
  self$.index <- NULL
  for (part in c(".items", ".hashes", ".table")) assign(part, .subset2(other, part), envir = self)
  invisible(NULL)
}

merge_set <- function(self, other) {
  if (identical(self, other) || length(other$.items) == 0L) return(invisible(NULL))
  elements <- set_elements(other)
  if (length(self$.items) == 0L) {
    copied <- if (is.raw(other$.table) && !isFALSE(self$.table)) {
      .Call(ffi_set_copy, .Call(ffi_set_reserve, self$.table, length(elements)), other$.table)
    } else {
      FALSE
    }
    if (!is.null(copied)) {
      return(replace_elements(self, list(.items = elements, .hashes = other$.hashes, .table = copied)))
    }
  }
  if (is.raw(other$.table)) reserve_elements(self, length(elements))
  for (el in elements) self$add(el)
}

update_set <- function(self, other) {
  if (inherits(other, "pyrt_set")) return(merge_set(self, other))
  if (inherits(other, "pyrt_dict")) reserve_elements(self, length(other$.keys))
  for (el in coerce_items(other)) self$add(el)
}

copy_set <- function(self) {
  out <- py_set()
  merge_set(out, self)
  out
}

intersect_set <- function(self, other) {
  if (identical(self, other)) return(copy_set(self))
  out <- py_set()
  if (!inherits(other, "pyrt_set")) {
    visited <- coerce_items(other)
  } else {
    if (length(other$.items) > length(self$.items)) {
      larger <- other
      other <- self
      self <- larger
    }
    visited <- set_elements(other)
  }
  for (el in visited) if (self$contains(el)) out$add(el)
  out
}

subtract_from_set <- function(self, other) {
  if (identical(self, other)) return(self$clear())
  for (el in if (inherits(other, "pyrt_set")) set_elements(other) else coerce_items(other)) remove_element(self, el)
  if (is.raw(self$.table)) self$.table <- .Call(ffi_set_compact, self$.table)
  invisible(NULL)
}

subtract_set <- function(self, other) {
  sized <- inherits(other, c("pyrt_set", "pyrt_dict"))
  if (!sized || length(self$.items) %/% 4L > py_len(other)) {
    out <- copy_set(self)
    subtract_from_set(out, other)
    return(out)
  }
  out <- py_set()
  for (el in set_elements(self)) if (!other$contains(el)) out$add(el)
  out
}

toggle_elements <- function(self, other) {
  if (identical(self, other)) return(self$clear())
  for (el in set_elements(as_set(other))) if (!remove_element(self, el)) self$add(el)
  invisible(NULL)
}

symmetric_difference_set <- function(self, other) {
  out <- py_set(other)
  toggle_elements(out, self)
  out
}

#' @rdname py_len
#' @export
py_set <- function(x = NULL) {
  self <- new.env(parent = emptyenv())
  self$.hashes <- character()
  self$.items <- list()
  self$.table <- NULL

  self$len <- function() length(self$.items)
  self$as_r_list <- function() set_elements(self)
  self$contains <- function(v) hash_position(self, self$.items, v)$idx > 0L

  self$add <- function(v) {
    force(v)
    loc <- hash_position(self, self$.items, v)
    if (loc$idx == 0L) insert_element(self, v, loc$hk)
    invisible(NULL)
  }
  self$discard <- function(v) {
    remove_element(self, v)
    invisible(NULL)
  }
  self$remove <- function(v) {
    if (!remove_element(self, v)) py_raise("KeyError", v)
    invisible(NULL)
  }
  self$pop <- function() {
    if (length(self$.items) == 0L) py_raise("KeyError", "pop from an empty set")
    position <- if (is.raw(self$.table)) .Call(ffi_set_pop, self$.table) else 1L
    v <- self$.items[[position]]
    drop_element(self, position)
    v
  }
  self$clear <- function() replace_elements(self, list(.items = list(), .hashes = character(), .table = NULL))
  self$copy <- function() copy_set(self)
  self$update <- function(...) {
    for (it in list(...)) update_set(self, it)
    invisible(NULL)
  }
  self$intersection_update <- function(...) replace_elements(self, self$intersection(...))
  self$difference_update <- function(...) {
    for (it in list(...)) subtract_from_set(self, it)
    invisible(NULL)
  }
  self$symmetric_difference_update <- function(other) toggle_elements(self, other)
  self$union <- function(...) {
    out <- copy_set(self)
    for (it in list(...)) update_set(out, it)
    out
  }
  self$intersection <- function(...) {
    others <- list(...)
    if (length(others) == 0L) return(copy_set(self))
    Reduce(intersect_set, others, self)
  }
  self$difference <- function(...) {
    others <- list(...)
    if (length(others) == 0L) return(copy_set(self))
    out <- subtract_set(self, others[[1L]])
    for (it in others[-1L]) subtract_from_set(out, it)
    out
  }
  self$symmetric_difference <- function(other) symmetric_difference_set(self, other)
  self$issubset <- function(other) {
    other_s <- as_set(other)
    for (el in self$.items) if (!other_s$contains(el)) return(FALSE)
    TRUE
  }
  self$issuperset <- function(other) as_set(other)$issubset(self)
  self$isdisjoint <- function(other) length(intersect_set(self, other)$.items) == 0L
  self$equals <- function(other) {
    if (!inherits(other, "pyrt_set")) return(FALSE)
    length(self$.items) == length(other$.items) && self$issubset(other)
  }
  class(self) <- c("pyrt_set", "pyrt_container")

  if (!is.null(x)) update_set(self, x)
  self
}

set_changing_methods <- c(
  "add", "discard", "remove", "pop", "clear", "update",
  "intersection_update", "difference_update", "symmetric_difference_update"
)

py_frozenset <- function(x = NULL) {
  if (inherits(x, "pyrt_frozenset")) return(x)
  freeze_set(py_set(x))
}

freeze_set <- function(self) {
  rm(list = set_changing_methods, envir = self)
  for (op in c("union", "intersection", "difference", "symmetric_difference")) {
    self[[op]] <- frozen_result(self[[op]])
  }
  self$copy <- function() self
  class(self) <- c("pyrt_frozenset", class(self))
  self
}

frozen_result <- function(op) {
  force(op)
  function(...) freeze_set(op(...))
}

#' @export
format.pyrt_set <- function(x, ...) {
  frozen <- inherits(x, "pyrt_frozenset")
  if (length(x$.items) == 0L) return(if (frozen) "frozenset()" else "set()")
  strs <- vapply(set_elements(x), py_repr, character(1))
  body <- paste0("{", paste(strs, collapse = ", "), "}")
  if (frozen) paste0("frozenset(", body, ")") else body
}

#' @export
print.pyrt_set <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}
