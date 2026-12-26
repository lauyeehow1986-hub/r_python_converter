# The values of `keys()`, `values()` and `items()`. A view follows the changes of
# its mapping, and views of keys and items work as sets.

# `read()` gives the current items as an R list, and `contains()` is optional.
dict_view <- function(name, read, contains = NULL, shown = NULL, of = NULL) {
  self <- new.env(parent = emptyenv())
  self$len <- function() length(read())
  self$as_r_list <- read
  if (is.null(contains)) {
    contains <- function(value) {
      for (item in read()) if (py_eq(value, item)) return(TRUE)
      FALSE
    }
  }
  self$contains <- contains
  self$.shown <- shown
  self$.of <- of
  if (!grepl("alues", name)) self$isdisjoint <- function(other) !any(vapply(py_collect(other), contains, logical(1)))
  class(self) <- c(paste0("pyrt_", name), "pyrt_dict_view", "pyrt_container")
  self
}

is_dict_view <- function(x) inherits(x, "pyrt_dict_view")
is_set_view <- function(x) is_dict_view(x) && !is.null(get0("isdisjoint", envir = x, inherits = FALSE))
is_set_like <- function(x) inherits(x, "pyrt_set") || is_set_view(x)

item_in <- function(contains, getitem) {
  function(value) {
    value <- data_of(value)
    if (!inherits(value, "pyrt_tuple") || length(value$items) != 2L) return(FALSE)
    contains(value$items[[1L]]) && py_eq(getitem(value$items[[1L]]), value$items[[2L]])
  }
}

add_dict_views <- function(self) {
  view_name <- function(kind) paste0(if (inherits(self, "pyrt_OrderedDict")) "odict_" else "dict_", kind)
  self$keys <- function() dict_view(view_name("keys"), function() self$.keys, function(key) self$contains(key), of = self)
  self$values <- function() dict_view(view_name("values"), function() self$.vals, of = self)
  self$items <- function() {
    read <- function() {
      keys <- self$.keys
      values <- self$.vals
      lapply(seq_along(keys), function(i) py_tuple(list(keys[[i]], values[[i]])))
    }
    dict_view(view_name("items"), read, item_in(function(key) self$contains(key), function(key) self$getitem(key)), of = self)
  }
}

# The views of a mapping that is defined in Python.
mapping_view <- function(name, mapping) {
  shown <- function() sprintf("%s(%s)", name, py_repr(mapping))
  contains <- function(key) py_in(key, mapping)
  getitem <- function(key) py_getitem(mapping, key)
  switch(name,
    KeysView = dict_view(name, function() py_collect(mapping), contains, shown),
    ValuesView = dict_view(name, function() lapply(py_collect(mapping), getitem), shown = shown),
    ItemsView = dict_view(name, function() mapping_items(mapping), item_in(contains, getitem), shown)
  )
}

view_abc <- function(name, builtins, bases) {
  cls <- abstract_type(name, also = function(obj) inherits(obj, paste0("pyrt_", c(builtins, name))), bases = bases, dict = list(
    `__new__` = function(cls, mapping) {
      if (!same_class(unwrap_cls(cls), unwrap_cls(shared_abc_types()[[name]]))) {
        refuse_unsupported(sprintf("a subclass of '%s'", name))
      }
      mapping_view(name, mapping)
    }
  ))
  assign("checks_abstract", FALSE, envir = unwrap_cls(cls))
  cls
}

# The operators of sets. `NULL` when neither value is a view.
view_operands <- function(x, y) if (takes_view_operator(x, y)) list(view_to_set(x), view_to_set(y))

takes_view_operator <- function(x, y) {
  (is_set_view(x) || is_set_view(y)) &&
    all(vapply(list(x, y), function(z) is_set_like(z) || is_iterable(z), logical(1)))
}

is_items_view <- function(x) inherits(x, c("pyrt_dict_items", "pyrt_odict_items"))

view_to_set <- function(x) {
  if (inherits(x, "pyrt_set")) return(py_set(x))
  out <- py_set()
  # CPython makes room for the keys of a dict in advance.
  if (inherits(x, "pyrt_dict_keys")) reserve_elements(out, x$len())
  update_set(out, py_list(py_collect(x)))
  out
}

# `x <op> y` as a set, or `NULL` when neither value is a view. The steps are
# those of CPython, as the order of the result depends on them.
view_operation <- function(op, x, y) {
  if (!takes_view_operator(x, y)) return(NULL)
  as_operand <- function(z) if (inherits(z, "pyrt_set")) z else py_list(py_collect(z))
  if (op == "&") return(intersect_views(x, y))
  if (op == "^" && is_items_view(x) && is_items_view(y)) return(differing_items(x, y))
  out <- view_to_set(x)
  switch(op,
    `|` = update_set(out, as_operand(y)),
    `-` = subtract_from_set(out, as_operand(y)),
    `^` = toggle_elements(out, as_operand(y))
  )
  out
}

intersect_views <- function(x, y) {
  if (!is_set_view(x)) {
    view <- y
    y <- x
  } else {
    view <- x
  }
  if (inherits(y, "pyrt_set") && view$len() <= length(y$.items)) {
    return(py_set(intersect_set(y, py_list(view$as_r_list()))))
  }
  if (is_set_view(y) && y$len() > view$len()) {
    larger <- y
    y <- view
    view <- larger
  }
  out <- py_set()
  for (el in py_collect(y)) if (view$contains(el)) out$add(el)
  out
}

differing_items <- function(x, y) {
  out <- py_set()
  for (item in y$as_r_list()) if (!x$contains(item)) out$add(item)
  for (item in x$as_r_list()) if (!y$contains(item)) out$add(item)
  out
}

#' @export
format.pyrt_dict_view <- function(x, ...) {
  if (!is.null(x$.shown)) return(x$.shown())
  items <- vapply(x$as_r_list(), py_repr, character(1))
  sprintf("%s([%s])", sub("^pyrt_", "", class(x)[[1L]]), paste(items, collapse = ", "))
}

#' @export
print.pyrt_dict_view <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @export
as.list.pyrt_dict_view <- function(x, ...) x$as_r_list()
