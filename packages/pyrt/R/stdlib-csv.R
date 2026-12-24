# `_csv`: the part of `csv` that CPython writes in C. `csv` itself is converted
# from its Python source.

csv_quoting <- c(
  QUOTE_MINIMAL = 0L, QUOTE_ALL = 1L, QUOTE_NONNUMERIC = 2L, QUOTE_NONE = 3L, QUOTE_STRINGS = 4L, QUOTE_NOTNULL = 5L
)

csv_defaults <- list(
  delimiter = ",", doublequote = TRUE, escapechar = NULL, lineterminator = "\r\n", quotechar = "\"",
  quoting = 0L, skipinitialspace = FALSE, strict = FALSE
)

build_internal_csv_module <- function() {
  state <- new.env(parent = emptyenv())
  state$dialects <- py_dict()
  state$limit <- 131072L
  error_class <- py_class("Error", list(make_builtin_exc_class("Exception")))
  fail <- function(msg) py_raise(error_class(msg))
  get_dialect <- function(name) {
    if (!py_in(name, state$dialects)) fail("unknown dialect")
    state$dialects$get(name)
  }
  dialect_type <- csv_dialect_class()
  as_dialect <- function(dialect = NULL, ...) {
    if (is.character(data_of(dialect))) dialect <- get_dialect(data_of(dialect))
    if (py_isinstance(dialect, dialect_type) && ...length() == 0L) return(dialect)
    dialect_type(dialect, ...)
  }
  dialect_type_call <- function(dialect = NULL, ...) as_dialect(dialect, ...)
  options_of <- function(dialect) {
    stats::setNames(lapply(names(csv_defaults), function(nm) own_value(dialect, nm)), names(csv_defaults))
  }

  reader_type <- csv_reader_class(state, fail, options_of)
  writer_type <- csv_writer_class(fail, options_of)
  do.call(make_mod_env, c(list(
    Error = error_class,
    Dialect = dialect_type,
    Reader = reader_type,
    Writer = writer_type,
    `__version__` = "1.0",
    reader = function(iterable, dialect = NULL, ...) reader_type(py_iter(iterable), as_dialect(dialect, ...)),
    writer = function(fileobj, dialect = NULL, ...) {
      write <- py_getattr_default(fileobj, "write", NULL)
      if (is.null(write)) py_raise("TypeError", 'argument 1 must have a "write" method')
      writer_type(write, as_dialect(dialect, ...))
    },
    register_dialect = function(name, dialect = NULL, ...) {
      if (!is.character(data_of(name))) py_raise("TypeError", "dialect name must be a string")
      state$dialects$set(name, as_dialect(dialect, ...))
      py_none()
    },
    unregister_dialect = function(name) {
      get_dialect(name)
      state$dialects$delitem(name)
      py_none()
    },
    get_dialect = get_dialect,
    list_dialects = function() py_list(state$dialects$.keys),
    field_size_limit = function(new_limit = NULL) {
      old <- state$limit
      if (!is.null(new_limit)) {
        if (!is_int_like(new_limit)) py_raise("TypeError", "limit must be an integer")
        state$limit <- new_limit
      }
      old
    }
  ), as.list(csv_quoting)))
}

csv_dialect_class <- function() {
  character_option <- function(value, name, optional = TRUE) {
    value <- data_of(value)
    if (is.null(value) && optional) return(value)
    wanted <- if (optional) "a unicode character or None" else "a unicode character"
    if (!is.character(value)) {
      py_raise("TypeError", sprintf('"%s" must be %s, not %s', name, wanted, type_label(value)))
    }
    if (nchar(value) != 1L) {
      py_raise("TypeError", sprintf('"%s" must be %s, not a string of length %d', name, wanted, nchar(value)))
    }
    value
  }
  check_characters <- function(opts) {
    chars <- c("delimiter", "escapechar", "quotechar")
    for (nm in chars) {
      ch <- opts[[nm]]
      if (is.null(ch)) next
      if (ch %in% c("\r", "\n") || (ch == " " && opts$skipinitialspace && nm != "delimiter")) {
        py_raise("ValueError", sprintf("bad %s value", nm))
      }
    }
    same <- function(x, y) !is.null(opts[[x]]) && !is.null(opts[[y]]) && opts[[x]] == opts[[y]]
    pairs <- list(c("delimiter", "escapechar"), c("delimiter", "quotechar"), c("escapechar", "quotechar"))
    for (pair in pairs) {
      if (same(pair[[1L]], pair[[2L]])) py_raise("ValueError", sprintf("bad %s or %s value", pair[[1L]], pair[[2L]]))
    }
    for (nm in chars) {
      if (!is.null(opts[[nm]]) && grepl(opts[[nm]], opts$lineterminator, fixed = TRUE)) {
        py_raise("ValueError", sprintf("bad %s or lineterminator value", nm))
      }
    }
  }
  read_only <- function(self, name, value) {
    py_raise("AttributeError", sprintf("attribute '%s' of '_csv.Dialect' objects is not writable", name))
  }
  py_class("Dialect", dict = list(
    `__init__` = function(self, dialect = NULL, ...) {
      given <- list(...)
      unknown <- setdiff(names(given), names(csv_defaults))
      if (length(unknown) > 0L) {
        py_raise("TypeError", sprintf("this function got an unexpected keyword argument '%s'", unknown[[1L]]))
      }
      opts <- csv_defaults
      for (nm in setdiff(names(csv_defaults), names(given))) {
        value <- if (!is.null(dialect)) py_getattr(dialect, nm, missing_sentinel_import)
        if (!is.null(dialect) && !identical(value, missing_sentinel_import)) given[nm] <- list(value)
      }
      opts[names(given)] <- given
      opts$delimiter <- character_option(opts$delimiter, "delimiter", optional = FALSE)
      for (nm in c("escapechar", "quotechar")) opts[nm] <- list(character_option(opts[[nm]], nm))
      for (nm in c("doublequote", "skipinitialspace", "strict")) opts[[nm]] <- py_bool(opts[[nm]])
      if (!is.character(data_of(opts$lineterminator))) {
        py_raise("TypeError", sprintf('"lineterminator" must be a string, not %s', type_label(opts$lineterminator)))
      }
      if (is.null(opts$quotechar) && !("quoting" %in% names(given))) opts$quoting <- csv_quoting[["QUOTE_NONE"]]
      if (!is_int_like(opts$quoting)) {
        py_raise("TypeError", sprintf('"quoting" must be an integer, not %s', type_label(opts$quoting)))
      }
      if (!(as.numeric(opts$quoting) %in% csv_quoting)) py_raise("TypeError", 'bad "quoting" value')
      if (is.null(opts$quotechar) && opts$quoting != csv_quoting[["QUOTE_NONE"]]) {
        py_raise("TypeError", "quotechar must be set if quoting enabled")
      }
      check_characters(opts)
      for (nm in names(csv_defaults)) set_instance_attr(self, nm, opts[[nm]])
      py_none()
    },
    `__setattr__` = read_only,
    `__delattr__` = function(self, name) read_only(self, name, NULL)
  ))
}

# Splits text into fields, with the states of CPython's parser.
csv_reader_class <- function(state, fail, options_of) {
  parse_record <- function(reader) {
    opts <- reader$opts
    quoting <- names(csv_quoting)[[match(opts$quoting, csv_quoting)]]
    is_quote <- function(ch) quoting != "QUOTE_NONE" && identical(ch, opts$quotechar)
    is_escape <- function(ch) identical(ch, opts$escapechar)
    special <- c(opts$delimiter, opts$quotechar, opts$escapechar, "\r", "\n", if (opts$skipinitialspace) " ")
    fields <- list()
    field <- character()
    size <- 0L
    unquoted <- TRUE
    at <- "START_RECORD"

    add <- function(chars) {
      size <<- size + length(chars)
      if (size > state$limit) fail(sprintf("field larger than field limit (%s)", format(state$limit)))
      field <<- c(field, chars)
    }
    save <- function() {
      text <- paste(field, collapse = "")
      value <- if (unquoted && size == 0L && quoting %in% c("QUOTE_NOTNULL", "QUOTE_STRINGS")) {
        NULL
      } else if (unquoted && size > 0L && quoting %in% c("QUOTE_NONNUMERIC", "QUOTE_STRINGS")) {
        py_builtin_float(text)
      } else {
        text
      }
      fields[length(fields) + 1L] <<- list(value)
      field <<- character()
      size <<- 0L
    }
    # `NULL` stands for the end of the line.
    end_field <- function(ch) {
      save()
      at <<- if (is.null(ch)) "START_RECORD" else "EAT_CRNL"
    }
    is_end <- function(ch) is.null(ch) || ch == "\n" || ch == "\r"
    step <- function(ch) {
      if (at == "START_RECORD") {
        if (is.null(ch)) return()
        if (is_end(ch)) {
          at <<- "EAT_CRNL"
          return()
        }
        at <<- "START_FIELD"
      } else if (at == "AFTER_ESCAPED_CRNL") {
        if (is.null(ch)) return()
        at <<- "IN_FIELD"
      }
      switch(at,
        START_FIELD = {
          unquoted <<- TRUE
          if (is_end(ch)) {
            end_field(ch)
          } else if (is_quote(ch)) {
            unquoted <<- FALSE
            at <<- "IN_QUOTED_FIELD"
          } else if (is_escape(ch)) {
            at <<- "ESCAPED_CHAR"
          } else if (ch == " " && opts$skipinitialspace) {
            NULL
          } else if (ch == opts$delimiter) {
            save()
          } else {
            add(ch)
            at <<- "IN_FIELD"
          }
        },
        ESCAPED_CHAR = {
          add(if (is.null(ch)) "\n" else ch)
          at <<- if (!is.null(ch) && is_end(ch)) "AFTER_ESCAPED_CRNL" else "IN_FIELD"
        },
        IN_FIELD = {
          if (is_end(ch)) {
            end_field(ch)
          } else if (is_escape(ch)) {
            at <<- "ESCAPED_CHAR"
          } else if (ch == opts$delimiter) {
            save()
            at <<- "START_FIELD"
          } else {
            add(ch)
          }
        },
        IN_QUOTED_FIELD = {
          if (is.null(ch)) {
            NULL
          } else if (is_escape(ch)) {
            at <<- "ESCAPE_IN_QUOTED_FIELD"
          } else if (is_quote(ch)) {
            at <<- if (opts$doublequote) "QUOTE_IN_QUOTED_FIELD" else "IN_FIELD"
          } else {
            add(ch)
          }
        },
        ESCAPE_IN_QUOTED_FIELD = {
          add(if (is.null(ch)) "\n" else ch)
          at <<- "IN_QUOTED_FIELD"
        },
        QUOTE_IN_QUOTED_FIELD = {
          if (is_end(ch)) {
            end_field(ch)
          } else if (is_quote(ch)) {
            add(ch)
            at <<- "IN_QUOTED_FIELD"
          } else if (ch == opts$delimiter) {
            save()
            at <<- "START_FIELD"
          } else if (!opts$strict) {
            add(ch)
            at <<- "IN_FIELD"
          } else {
            fail(sprintf("'%s' expected after '%s'", opts$delimiter, opts$quotechar))
          }
        },
        EAT_CRNL = {
          if (is.null(ch)) {
            at <<- "START_RECORD"
          } else if (!is_end(ch)) {
            fail("new-line character seen in unquoted field - do you need to open the file with newline=''?")
          }
        }
      )
    }

    repeat {
      line <- py_next(reader$input, missing_sentinel_import)
      if (inherits(line, "pyrt_no_import")) {
        if (size == 0L && at != "IN_QUOTED_FIELD") return(NULL)
        if (opts$strict) fail("unexpected end of data")
        save()
        break
      }
      line <- data_of(line)
      if (!is.character(line)) {
        fail(sprintf(
          "iterator should return strings, not %s (the file should be opened in text mode)", type_label(line)
        ))
      }
      reader$line_num <- reader$line_num + 1L
      chars <- strsplit(line, "", fixed = TRUE)[[1L]]
      is_special <- chars %in% special
      # Runs of ordinary characters are added at once.
      run_end <- cumsum(rle(is_special)$lengths)
      i <- 1L
      while (i <= length(chars)) {
        if (!is_special[[i]] && at %in% c("IN_FIELD", "IN_QUOTED_FIELD")) {
          to <- run_end[[findInterval(i - 1L, run_end) + 1L]]
          add(chars[i:to])
          i <- to
        } else {
          step(chars[[i]])
        }
        i <- i + 1L
      }
      step(NULL)
      if (at == "START_RECORD") break
    }
    fields
  }

  py_class("reader", dict = list(
    `__init__` = function(self, input, dialect) {
      reader <- new.env(parent = emptyenv())
      reader$input <- input
      reader$opts <- options_of(dialect)
      reader$line_num <- 0L
      set_instance_attr(self, "dialect", dialect)
      assign(".reader", reader, envir = self$`__dict__`)
      py_none()
    },
    `__iter__` = function(self) self,
    `__next__` = function(self) {
      fields <- parse_record(own_value(self, ".reader"))
      if (is.null(fields)) py_raise("StopIteration")
      py_list(fields)
    },
    line_num = py_property(function(self) own_value(self, ".reader")$line_num)
  ))
}

csv_writer_class <- function(fail, options_of) {
  format_record <- function(row, opts) {
    quoting <- names(csv_quoting)[[match(opts$quoting, csv_quoting)]]
    terminator <- strsplit(opts$lineterminator, "", fixed = TRUE)[[1L]]
    special <- c(opts$delimiter, opts$escapechar, opts$quotechar, "\n", "\r", terminator)
    skips_space <- opts$delimiter == " " && opts$skipinitialspace

    format_field <- function(value) {
      value <- data_of(value)
      is_null <- is.null(value)
      quoted <- switch(quoting,
        QUOTE_NONNUMERIC = !is_num_scalar(value) && !is.logical(value) && !has_number_method(value),
        QUOTE_ALL = TRUE,
        QUOTE_STRINGS = is.character(value),
        QUOTE_NOTNULL = !is_null,
        FALSE
      )
      text <- if (is_null) "" else if (is.character(value)) value else py_str(value)
      if (!nzchar(text) && skips_space) {
        if (quoting == "QUOTE_NONE" || (is_null && quoting %in% c("QUOTE_STRINGS", "QUOTE_NOTNULL"))) {
          fail("empty field must be quoted if delimiter is a space and skipinitialspace is true")
        }
        quoted <- TRUE
      }
      chars <- strsplit(text, "", fixed = TRUE)[[1L]]
      found <- chars %in% special
      if (any(found)) {
        escape <- if (quoting == "QUOTE_NONE") {
          found
        } else {
          chars %in% c(opts$escapechar, if (!opts$doublequote) opts$quotechar)
        }
        if (any(escape) && is.null(opts$escapechar)) fail("need to escape, but no escapechar set")
        if (any(found & !escape)) quoted <- TRUE
        prefix <- rep("", length(chars))
        prefix[escape] <- opts$escapechar
        if (quoting != "QUOTE_NONE" && opts$doublequote) prefix[chars %in% opts$quotechar] <- opts$quotechar
        text <- paste0(prefix, chars, collapse = "")
      }
      if (quoted) paste0(opts$quotechar, text, opts$quotechar) else text
    }

    fields <- vapply(row, format_field, character(1))
    if (length(fields) == 1L && !nzchar(fields)) {
      if (quoting == "QUOTE_NONE" || (is.null(row[[1L]]) && quoting %in% c("QUOTE_STRINGS", "QUOTE_NOTNULL"))) {
        fail("single empty field record must be quoted")
      }
      fields <- paste0(opts$quotechar, opts$quotechar)
    }
    paste0(paste(fields, collapse = opts$delimiter), opts$lineterminator)
  }
  write_row <- function(self, row) {
    if (is.null(py_getattr_default(row, "__iter__", NULL)) && !is_iterable(row)) {
      fail(sprintf("iterable expected, not %s", type_label(row)))
    }
    own_value(self, ".write")(format_record(py_collect(row), own_value(self, ".opts")))
  }

  py_class("writer", dict = list(
    `__init__` = function(self, write, dialect) {
      set_instance_attr(self, "dialect", dialect)
      assign(".write", write, envir = self$`__dict__`)
      assign(".opts", options_of(dialect), envir = self$`__dict__`)
      py_none()
    },
    writerow = write_row,
    writerows = function(self, rows) {
      it <- py_iter(rows)
      repeat {
        row <- py_next(it, missing_sentinel_import)
        if (inherits(row, "pyrt_no_import")) return(py_none())
        write_row(self, row)
      }
    }
  ))
}

# As `PyNumber_Check()`: such values are written without quotes.
has_number_method <- function(x) {
  is.complex(x) || (inherits(x, "pyrt_instance") && any(vapply(
    c("__index__", "__int__", "__float__"), function(nm) !is.null(py_getattr_default(x, nm, NULL)), logical(1)
  )))
}
