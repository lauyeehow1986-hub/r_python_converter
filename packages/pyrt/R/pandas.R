# pandas: a small part of `Series` and `DataFrame`. What is not supported stops
# with an error, because a wrong result would go unnoticed.

pandas_missing <- function(what) {
  py_raise("NotImplementedError", sprintf("%s is not available in pyrt", what))
}

is_pandas <- function(x) inherits(x, c("pyrt_Series", "pyrt_DataFrame"))

# "Series", "DataFrame" or "Index".
pandas_class <- function(x) sub("^pyrt_", "", class(x)[[1L]])

is_plain_scalar <- function(x) is.atomic(x) && !is.object(x) && !is.raw(x) && length(x) == 1L

# The values of a column, given as a Python or R sequence, as an R vector.
column_values <- function(data) {
  if (inherits(data, "pyrt_ndarray")) {
    if (length(data$.shape) != 1L) {
      py_raise("ValueError", sprintf(
        "Data must be 1-dimensional, got ndarray of shape %s instead", py_str(py_tuple(as.list(data$.shape)))
      ))
    }
    return(as.vector(data$.arr))
  }
  if (is.factor(data)) return(as.character(data))
  if (is.atomic(data) && !is.null(data) && !is.object(data) && !is.raw(data)) return(as.vector(data))
  if (is.null(data) || is_pandas(data) || is.atomic(data) || is.data.frame(data) ||
      inherits(data, c("pyrt_dict", "pyrt_set", "pyrt_dict_view", "pyrt_buffer"))) {
    pandas_missing(sprintf("a pandas column made from '%s'", type_label(data)))
  }
  items <- unname(coerce_items(data))
  if (length(items) == 0L) return(numeric(0))
  is_scalar <- vapply(items, function(item) is_plain_scalar(item) && !(is.logical(item) && is.na(item)), logical(1))
  types <- if (all(is_scalar)) unique(vapply(items, typeof, character(1)))
  if (!(length(types) == 1L || setequal(types, c("integer", "double")))) {
    pandas_missing("a pandas column with None, nested values, large integers or values of different types")
  }
  unlist(items)
}

# Row labels, or column names, as an R vector.
pandas_labels <- function(labels) {
  labels <- column_values(labels)
  if (anyDuplicated(labels)) pandas_missing("a pandas index with repeated labels")
  labels
}

is_default_index <- function(labels) identical(labels, seq_along(labels) - 1L)

# Where `key` is in `labels`, or `NA`. R's `match()` finds "1" in the number 1.
label_position <- function(key, labels) {
  if (!is_plain_scalar(key) || is.character(key) != is.character(labels)) return(NA_integer_)
  match(key, labels)
}

item_position <- function(key, size) {
  position <- if (key < 0) key + size + 1 else key + 1
  if (position < 1 || position > size) {
    py_raise("IndexError", sprintf("index %s is out of bounds for axis 0 with size %d", py_str(key), size))
  }
  position
}

check_column_length <- function(size, rows) {
  if (size != rows) {
    py_raise("ValueError", sprintf("Length of values (%d) does not match length of index (%d)", size, rows))
  }
}

# Methods that Series, DataFrame and Index have in common.
add_pandas_basics <- function(self, labels) {
  refuse_comparison <- function(other) pandas_missing(sprintf("comparing a pandas %s", pandas_class(self)))
  self$`__eq__` <- refuse_comparison
  self$`__ne__` <- refuse_comparison
  self$`__contains__` <- function(key) !is.na(label_position(key, labels()))
}

# The names of the columns.
pandas_index <- function(labels) {
  self <- new.env(parent = emptyenv())
  self$.type <- named_type("Index")
  self$.vals <- labels
  self$name <- py_none()
  self$shape <- py_tuple(list(length(labels)))
  self$size <- length(labels)
  self$tolist <- function() py_list(as.list(self$.vals))
  self$`__len__` <- function() length(self$.vals)
  self$`__getitem__` <- function(key) {
    if (!is_plain_scalar(key) || !is_int_like(key)) pandas_missing("selecting more than one label of a pandas Index")
    self$.vals[[item_position(key, length(self$.vals))]]
  }
  add_pandas_basics(self, function() self$.vals)
  class(self) <- c("pyrt_Index", "pyrt_Series", "pyrt_container")
  self
}

build_pandas_module <- function() {
  series_fn <- function(data = NULL, index = NULL, name = NULL) {
    labels <- if (!is.null(index) && !is_py_none(index)) pandas_labels(index)
    has_data <- !is.null(data) && !is_py_none(data)
    if (!has_data && !is.null(labels)) pandas_missing("pandas.Series() with an index but without data")
    vals <- if (has_data) column_values(data) else numeric(0)
    if (is.null(labels)) {
      labels <- seq_along(vals) - 1L
    } else if (is_plain_scalar(data)) {
      vals <- rep(vals, length(labels))
    }
    check_column_length(length(vals), length(labels))
    self <- new.env(parent = emptyenv())
    self$.type <- series_type
    self$.index <- labels
    self$name <- if (is.null(name)) py_none() else name
    if (inherits(data, "pyrt_ndarray")) {
      self$values <- data
    } else {
      self$values <- py_ndarray(vals)
      self$values$.shape <- length(vals)
    }
    # As in pandas, a change of the array shows in the Series.
    makeActiveBinding(".vals", function() as.vector(self$values$.arr), self)
    self$shape <- py_tuple(list(length(vals)))
    self$size <- length(vals)
    numbers <- function(method) {
      vals <- self$.vals
      if (!is.numeric(vals) && !is.logical(vals)) {
        pandas_missing(sprintf("pandas.Series.%s() of values that are not numbers", method))
      }
      vals[!is.na(vals)]
    }
    # `min()` and `max()`. Text is ordered by code point, whatever the locale.
    extreme <- function(last) {
      vals <- self$.vals
      vals <- vals[!is.na(vals)]
      if (length(vals) == 0L) return(NaN)
      sort(vals, method = "radix", decreasing = last)[[1L]]
    }
    self$mean <- function() {
      vals <- numbers("mean")
      if (length(vals) == 0L) NaN else mean(vals)
    }
    self$sum <- function() {
      vals <- numbers("sum")
      total <- sum(as.double(vals))
      if (!is.double(vals) && abs(total) <= .Machine$integer.max) as.integer(total) else total
    }
    self$std <- function(ddof = 1) {
      v <- numbers("std")
      if (length(v) <= as.numeric(ddof)) return(NaN)
      sqrt(sum((v - mean(v))^2) / (length(v) - as.numeric(ddof)))
    }
    self$min <- function() extreme(FALSE)
    self$max <- function() extreme(TRUE)
    self$tolist <- function() py_list(as.list(self$.vals))
    self$to_numpy <- function() self$values
    self$copy <- function(deep = TRUE) {
      if (!isTRUE(deep)) pandas_missing("pandas.Series.copy(deep=False)")
      series_fn(self$.vals, index = self$.index, name = self$name)
    }
    self$`__len__` <- function() length(self$.vals)
    self$`__getitem__` <- function(k) {
      if (!is_plain_scalar(k)) pandas_missing("selecting more than one value of a pandas Series")
      pos <- label_position(k, self$.index)
      if (is.na(pos)) {
        if (!is.character(self$.index) || !is_int_like(k)) py_raise("KeyError", k)
        pos <- item_position(k, self$size)
      }
      self$.vals[[pos]]
    }
    arithmetic <- function(op) {
      function(other) {
        name <- self$name
        x <- self$.vals
        if (inherits(other, "pyrt_Series")) {
          if (!identical(other$.index, self$.index)) {
            pandas_missing("arithmetic with pandas objects that have different labels")
          }
          if (!identical(other$name, name)) name <- py_none()
          y <- other$.vals
        } else {
          y <- other
        }
        is_number <- function(v) (is.numeric(v) || is.logical(v)) && !is.object(v)
        if (!is_number(x) || !is_number(y) || (is.logical(x) && is.logical(y)) ||
            !(inherits(other, "pyrt_Series") || is_plain_scalar(other))) {
          pandas_missing(sprintf("this arithmetic of a pandas Series with '%s'", type_label(other)))
        }
        out <- op(as.double(x), as.double(y))
        if (!is.double(x) && !is.double(y)) {
          if (any(abs(out) > .Machine$integer.max, na.rm = TRUE)) {
            pandas_missing("arithmetic of a pandas Series with a result of more than 32 bits")
          }
          out <- as.integer(out)
        }
        series_fn(out, index = self$.index, name = name)
      }
    }
    self$`__add__` <- arithmetic(`+`)
    self$`__sub__` <- arithmetic(`-`)
    self$`__mul__` <- arithmetic(`*`)
    add_pandas_basics(self, function() self$.index)
    class(self) <- c("pyrt_Series", "pyrt_container")
    self
  }

  column_from <- function(value, rows) {
    if (inherits(value, "pyrt_Series")) {
      if (!is_default_index(value$.index) || (!is.null(rows) && value$size != rows)) {
        pandas_missing("a pandas DataFrame column from a Series with other labels")
      }
      return(value$.vals)
    }
    column_values(value)
  }

  frame_from_dict <- function(data) {
    if (!all(vapply(data$.keys, function(key) is.character(key) && length(key) == 1L, logical(1)))) {
      pandas_missing("a pandas DataFrame with column names that are not text")
    }
    is_scalar <- vapply(data$.vals, is_plain_scalar, logical(1))
    if (length(is_scalar) > 0L && all(is_scalar)) {
      py_raise("ValueError", "If using all scalar values, you must pass an index")
    }
    columns <- lapply(data$.vals, column_from, rows = NULL)
    sizes <- unique(lengths(columns[!is_scalar]))
    if (length(sizes) > 1L) py_raise("ValueError", "All arrays must be of the same length")
    columns[is_scalar] <- lapply(columns[is_scalar], rep, sizes)
    names(columns) <- unlist(data$.keys)
    as.data.frame(columns, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
  }

  frame_from_array <- function(data, columns) {
    if (length(data$.shape) != 2L || is.null(columns)) {
      pandas_missing("a pandas DataFrame from an array without column names, or with other than 2 dimensions")
    }
    if (length(columns) != data$.shape[[2L]]) {
      py_raise("ValueError", sprintf(
        "Shape of passed values is (%d, %d), indices imply (%d, %d)",
        data$.shape[[1L]], data$.shape[[2L]], data$.shape[[1L]], length(columns)
      ))
    }
    frame <- as.data.frame(data$.arr, stringsAsFactors = FALSE)
    names(frame) <- columns
    frame
  }

  dataframe_fn <- function(data = NULL, columns = NULL) {
    columns <- if (!is.null(columns) && !is_py_none(columns)) pandas_labels(columns)
    if (!is.null(columns) && !is.character(columns)) {
      pandas_missing("a pandas DataFrame with column names that are not text")
    }
    df <- if (inherits(data, "pyrt_ndarray")) {
      frame_from_array(data, columns)
    } else if (!is.null(columns)) {
      pandas_missing("pandas.DataFrame(columns=...) for data that is not an array")
    } else if (is.data.frame(data)) {
      data
    } else if (inherits(data, "pyrt_dict")) {
      frame_from_dict(data)
    } else if (is.list(data) && !is.object(data) && !is.null(names(data))) {
      as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
    } else if (is.null(data) || is_py_none(data)) {
      data.frame()
    } else {
      pandas_missing(sprintf("a pandas DataFrame from '%s'", type_label(data)))
    }

    self <- new.env(parent = emptyenv())
    self$.type <- dataframe_type
    set_frame <- function(df) {
      self$.df <- df
      self$columns <- pandas_index(as.character(names(df)))
      self$shape <- py_tuple(list(nrow(df), ncol(df)))
    }
    set_frame(df)
    self$head <- function(n = 5L) dataframe_fn(utils::head(self$.df, as.integer(n)))
    self$tail <- function(n = 5L) {
      rows <- utils::tail(self$.df, as.integer(n))
      if (nrow(rows) > 0L && nrow(rows) < nrow(self$.df)) {
        pandas_missing("pandas.DataFrame.tail() of fewer rows than the DataFrame has")
      }
      dataframe_fn(rows)
    }
    self$copy <- function(deep = TRUE) {
      if (!isTRUE(deep)) pandas_missing("pandas.DataFrame.copy(deep=False)")
      dataframe_fn(self$.df)
    }
    self$to_numpy <- function() {
      types <- unique(vapply(self$.df, typeof, character(1)))
      if (length(types) > 1L && !setequal(types, c("integer", "double"))) {
        pandas_missing("pandas.DataFrame.to_numpy() of columns of different types")
      }
      py_ndarray(unname(as.matrix(self$.df)))
    }
    self$as_r_data_frame <- function() self$.df
    self$`__len__` <- function() nrow(self$.df)
    self$`__getitem__` <- function(col) {
      if (!is_plain_scalar(col)) pandas_missing("selecting rows or more than one column of a pandas DataFrame")
      if (is.na(label_position(col, names(self$.df)))) py_raise("KeyError", col)
      series_fn(self$.df[[col]], name = col)
    }
    self$`__setitem__` <- function(col, val) {
      if (!is.character(col) || length(col) != 1L) {
        pandas_missing("setting anything but one column of a pandas DataFrame, named by text,")
      }
      df <- self$.df
      if (ncol(df) == 0L && !is_plain_scalar(val)) {
        vals <- column_from(val, NULL)
        df <- data.frame(row.names = seq_along(vals))
      } else if (is_plain_scalar(val)) {
        vals <- rep(val, nrow(df))
      } else {
        vals <- column_from(val, nrow(df))
        check_column_length(length(vals), nrow(df))
      }
      df[[col]] <- vals
      set_frame(df)
      invisible(self)
    }
    add_pandas_basics(self, function() as.character(names(self$.df)))
    class(self) <- c("pyrt_DataFrame", "pyrt_container")
    self
  }

  is_missing <- function(x) {
    if (is.null(x)) return(TRUE)
    if (inherits(x, "pyrt_container")) pandas_missing(sprintf("pandas.isna() of '%s'", type_label(x)))
    is_plain_scalar(x) && is.na(x)
  }

  series_type <- structure(series_fn, `__name__` = "Series", pandas_type = "pyrt_Series")
  dataframe_type <- structure(dataframe_fn, `__name__` = "DataFrame", pandas_type = "pyrt_DataFrame")
  make_mod_env(
    Series = series_type,
    DataFrame = dataframe_type,
    isna = is_missing,
    notna = function(x) !is_missing(x)
  )
}
