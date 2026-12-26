# Python's `warnings` and `traceback`, and which Python module is running.

# ---- The running modules -----------------------------------------------------

# The environments of the Python modules whose functions are running, from the
# function that was called last.
running_modules <- function() {
  found <- list()
  for (n in rev(seq_len(sys.nframe()))) {
    env <- environment(sys.function(n))
    while (!is.null(env) && !identical(env, emptyenv()) && !identical(env, globalenv())) {
      if (exists(".py_mod_env", envir = env, inherits = FALSE)) {
        found[[length(found) + 1L]] <- get(".py_mod_env", envir = env, inherits = FALSE)
        break
      }
      env <- parent.env(env)
    }
  }
  found
}

# The name of the module whose code runs now, or `NULL`. The code outside of
# functions runs in the environment of the module itself.
calling_module_name <- function() {
  for (n in rev(seq_len(sys.nframe()))) {
    for (env in list(sys.frame(n), environment(sys.function(n)))) {
      module <- if (!is.null(env)) get0(".py_mod_env", envir = env)
      if (!is.null(module)) return(get0("__name__", envir = module, inherits = FALSE))
    }
  }
  NULL
}

# ---- warnings ----------------------------------------------------------------

warning_actions <- c("error", "ignore", "always", "all", "default", "module", "once")

# What decides about a warning, first match first, as in Python.
new_warning_filter <- function(action, category, message = "", module = "", lineno = 0L) {
  list(action = action, category = category, message = message, module = module, lineno = lineno)
}

default_warning_filters <- function() {
  ignored <- lapply(
    c("DeprecationWarning", "PendingDeprecationWarning", "ImportWarning", "ResourceWarning"),
    function(name) new_warning_filter("ignore", py_builtin(name))
  )
  c(list(new_warning_filter("default", py_builtin("DeprecationWarning"), module = "__main__$")), ignored)
}

deprecated_message <- "{name!r} is deprecated and slated for removal in Python {remove}"

build_warnings_module <- function() {
  state <- new.env(parent = emptyenv())
  state$filters <- default_warning_filters()
  state$seen <- character()
  state$log <- NULL

  same_filter <- function(a, b) {
    identical(a[-2L], b[-2L]) && same_class(unwrap_cls(a$category), unwrap_cls(b$category))
  }
  add_filter <- function(filter, append) {
    others <- Filter(function(f) !same_filter(f, filter), state$filters)
    if (!append) {
      state$filters <- c(list(filter), others)
    } else if (length(others) == length(state$filters)) {
      state$filters <- c(others, list(filter))
    }
    py_none()
  }
  is_warning_class <- function(x) inherits(x, "pyrt_class") && py_issubclass(x, py_builtin("Warning"))
  need_action <- function(action) {
    if (!action %in% warning_actions) {
      py_raise("ValueError", sprintf("invalid action: %s", py_repr(action)))
    }
  }
  simplefilter <- function(action, category = py_builtin("Warning"), lineno = 0L, append = FALSE) {
    need_action(action)
    add_filter(new_warning_filter(action, category, lineno = lineno), py_bool(append))
  }
  filterwarnings <- function(action, message = "", category = py_builtin("Warning"), module = "", lineno = 0L,
                             append = FALSE) {
    need_action(action)
    if (!is_warning_class(category)) py_raise("TypeError", "category must be a Warning subclass")
    add_filter(new_warning_filter(action, category, data_of(message), data_of(module), lineno), py_bool(append))
  }

  matches <- function(filter, text, category, module) {
    pattern_fits <- function(pattern, x, flags) {
      !nzchar(pattern) || !is.null(py_getattr(py_stdlib("re"), "match")(pattern, x, flags))
    }
    # The line number of a warning is not known.
    filter$lineno == 0L && py_issubclass(category, filter$category) &&
      pattern_fits(filter$message, text, 2L) && pattern_fits(filter$module, module, 0L)
  }
  show <- function(instance, category, source) {
    text <- py_str(instance)
    if (!is.null(state$log)) {
      state$log$append(warning_message(instance, category, "", 0L, source = source))
      return(py_none())
    }
    own <- get0("showwarning", envir = module, inherits = FALSE)
    if (!identical(own, showwarning)) {
      own(instance, category, "", 0L)
      return(py_none())
    }
    signal_warning(category, text)
  }
  emit <- function(message, category, module_name, source) {
    if (py_isinstance(message, py_builtin("Warning"))) {
      category <- py_type(message)
    } else {
      message <- category(message)
    }
    text <- py_str(message)
    action <- "default"
    for (filter in state$filters) {
      if (matches(filter, text, category, module_name)) {
        action <- filter$action
        break
      }
    }
    if (action == "ignore") return(py_none())
    if (action == "error") py_raise(message)
    if (action %in% c("once", "module")) {
      key <- paste(c(cls_field(category, "name"), text, if (action == "module") module_name), collapse = "\x1f")
      if (key %in% state$seen) return(py_none())
      state$seen <- c(state$seen, key)
    }
    show(message, category, source)
  }
  need_category <- function(message, category) {
    if (py_isinstance(message, py_builtin("Warning"))) return(py_type(message))
    if (is.null(category)) return(py_builtin("UserWarning"))
    if (!is_warning_class(category)) {
      py_raise("TypeError", sprintf(
        "category must be a Warning subclass, not '%s'",
        if (inherits(category, "pyrt_class")) "type" else type_label(category)
      ))
    }
    category
  }
  warn <- function(message, category = NULL, stacklevel = 1L, source = NULL, skip_file_prefixes = NULL) {
    category <- need_category(message, category)
    callers <- running_modules()
    level <- max(1L, as.integer(stacklevel))
    name <- if (level <= length(callers)) get0("__name__", envir = callers[[level]], inherits = FALSE)
    emit(message, category, if (is.null(name) || !nzchar(name)) "__main__" else name, source)
  }

  record_fields <- c("message", "category", "filename", "lineno", "file", "line", "source")
  WarningMessage <- py_class("WarningMessage", dict = list(
    `__init__` = function(self, message, category, filename, lineno, file = NULL, line = NULL, source = NULL) {
      values <- list(message, category, filename, lineno, file, line, source)
      for (n in seq_along(record_fields)) py_setattr(self, record_fields[[n]], values[[n]])
      py_none()
    },
    `__str__` = function(self) {
      sprintf(
        "{message : %s, category : %s, filename : %s, lineno : %s, line : %s}",
        py_repr(self$message), py_repr(cls_field(self$category, "name")), py_repr(self$filename),
        py_str(self$lineno), py_repr(self$line)
      )
    }
  ))
  warning_message <- function(...) WarningMessage(...)
  showwarning <- function(message, category, filename, lineno, file = NULL, line = NULL) {
    if (is.null(file)) return(signal_warning(category, py_str(message)))
    py_getattr(file, "write")(formatwarning(message, category, filename, lineno, line))
    py_none()
  }
  formatwarning <- function(message, category, filename, lineno, line = NULL) {
    out <- sprintf("%s:%s: %s: %s\n", filename, py_str(lineno), cls_field(category, "name"), py_str(message))
    if (is.null(line) || !nzchar(line)) out else paste0(out, "  ", trimws(line), "\n")
  }

  catch_warnings <- py_class("catch_warnings", dict = list(
    `__init__` = function(self, record = FALSE, module = NULL, action = NULL, category = py_builtin("Warning"),
                          lineno = 0L, append = FALSE) {
      st <- list(record = py_bool(record))
      if (!is.null(action)) st$start <- list(action, category, lineno, append)
      assign(".state", st, envir = self)
      py_none()
    },
    `__enter__` = function(self) {
      st <- get(".state", envir = self, inherits = FALSE)
      if (!is.null(st$saved)) py_raise("RuntimeError", "Cannot enter catch_warnings() twice")
      st$saved <- list(
        filters = state$filters, seen = state$seen, log = state$log,
        showwarning = get("showwarning", envir = module, inherits = FALSE)
      )
      assign(".state", st, envir = self)
      if (!is.null(st$start)) do.call(simplefilter, st$start, quote = TRUE)
      if (!st$record) return(py_none())
      state$log <- py_list()
      state$log
    },
    `__exit__` = function(self, ...) {
      st <- get(".state", envir = self, inherits = FALSE)
      if (is.null(st$saved)) py_raise("RuntimeError", "Cannot exit catch_warnings() without entering first")
      state$filters <- st$saved$filters
      state$seen <- st$saved$seen
      state$log <- st$saved$log
      assign("showwarning", st$saved$showwarning, envir = module)
      py_none()
    }
  ))

  module <- make_mod_env(
    warn = warn,
    warn_explicit = function(message, category, filename, lineno, module = NULL, ..., source = NULL) {
      emit(message, need_category(message, category), if (is.null(module)) filename else module, source)
    },
    simplefilter = simplefilter,
    filterwarnings = filterwarnings,
    resetwarnings = function() {
      state$filters <- list()
      py_none()
    },
    catch_warnings = catch_warnings,
    WarningMessage = WarningMessage,
    showwarning = showwarning,
    formatwarning = formatwarning,
    `_DEPRECATED_MSG` = deprecated_message,
    `_deprecated` = function(name, message = deprecated_message, remove, `_version` = NULL) {
      remove <- vapply(py_collect(remove), as.integer, integer(1))
      gone <- paste(remove, collapse = ".")
      now <- vapply(py_collect(py_getattr(py_stdlib("sys"), "version_info"))[1:2], as.integer, integer(1))
      if (now[[1L]] > remove[[1L]] || now[[1L]] == remove[[1L]] && now[[2L]] >= remove[[2L]]) {
        py_raise("RuntimeError", sprintf("%s was slated for removal after Python %s alpha", py_repr(name), gone))
      }
      warn(py_method(message, "format")(name = name, remove = gone), py_builtin("DeprecationWarning"), stacklevel = 3L)
    }
  )
  showwarning <- get("showwarning", envir = module, inherits = FALSE)
  module
}

# An R warning, which has the classes of the Python one.
signal_warning <- function(category, text) {
  classes <- vapply(cls_field(category, "mro"), function(cls) cls_field(cls, "name"), character(1))
  warning(structure(
    class = unique(c(setdiff(classes, c("Exception", "BaseException", "object")), "pyrt_warning", "warning", "condition")),
    list(message = paste0(cls_field(category, "name"), ": ", text), call = NULL)
  ))
  py_none()
}

# ---- traceback ---------------------------------------------------------------

# The lines that Python ends a traceback with.
exception_only_lines <- function(exc) {
  cls <- py_type(exc)
  name <- cls_field(cls, "qualname")
  if (is.null(name)) name <- cls_field(cls, "name")
  module <- get0("module", envir = unwrap_cls(cls), inherits = FALSE)
  if (is.character(module) && nzchar(module) && !module %in% c("builtins", "__main__")) name <- paste0(module, ".", name)
  text <- py_str(exc)
  notes <- py_getattr(exc, "__notes__", NULL)
  c(
    if (nzchar(text)) paste0(name, ": ", text, "\n") else paste0(name, "\n"),
    if (!is.null(notes)) paste0(vapply(py_collect(notes), py_str, character(1)), "\n")
  )
}

exception_lines <- function(exc, chain = TRUE, seen = list()) {
  if (is_exception_group(exc)) {
    traceback <- py_getattr(py_stdlib("traceback"), "TracebackException")
    lines <- py_getattr(py_getattr(traceback, "from_exception")(exc), "format")(chain = chain)
    return(vapply(py_collect(lines), identity, character(1)))
  }
  before <- NULL
  if (chain) {
    cause <- py_getattr(exc, "__cause__", NULL)
    context <- if (!py_bool(py_getattr(exc, "__suppress_context__"))) py_getattr(exc, "__context__", NULL)
    earlier <- if (is.null(cause)) context else cause
    if (!is.null(earlier) && !any(vapply(seen, identical, logical(1), earlier))) {
      before <- c(
        exception_lines(earlier, TRUE, c(seen, list(exc))),
        if (is.null(cause)) {
          "\nDuring handling of the above exception, another exception occurred:\n\n"
        } else {
          "\nThe above exception was the direct cause of the following exception:\n\n"
        }
      )
    }
  }
  c(
    before, if (py_getattr(exc, ".raised", FALSE)) "Traceback (most recent call last):\n",
    exception_only_lines(exc)
  )
}

# R does not keep the lines of Python code, so a traceback has none.
build_traceback_module <- function() {
  current <- function() if (!is.null(active_exc$current)) py_exc_value(active_exc$current)
  shown <- function(lines) py_list(as.list(lines))
  pick <- function(exc, value) if (is_missing_value(value)) exc else value
  none <- structure(list(), class = "pyrt_missing")
  is_missing_value <- function(x) inherits(x, "pyrt_missing")
  write_lines <- function(lines, file) {
    if (is.null(file)) file <- py_getattr(py_stdlib("sys"), "stderr")
    py_getattr(file, "write")(paste(lines, collapse = ""))
    py_none()
  }
  format_exc <- function(limit = NULL, chain = TRUE) {
    exc <- current()
    if (is.null(exc)) "NoneType: None\n" else paste(exception_lines(exc, py_bool(chain)), collapse = "")
  }
  no_frames <- function(...) py_list()
  add_converted_part(make_mod_env(
    format_exc = format_exc,
    print_exc = function(limit = NULL, file = NULL, chain = TRUE) write_lines(format_exc(limit, chain), file),
    format_exception = function(exc, value = none, tb = NULL, limit = NULL, chain = TRUE) {
      shown(exception_lines(pick(exc, value), py_bool(chain)))
    },
    print_exception = function(exc, value = none, tb = NULL, limit = NULL, file = NULL, chain = TRUE) {
      write_lines(exception_lines(pick(exc, value), py_bool(chain)), file)
    },
    format_exception_only = function(exc, value = none, ...) shown(exception_only_lines(pick(exc, value))),
    extract_tb = no_frames, extract_stack = no_frames, format_tb = no_frames, format_stack = no_frames,
    clear_frames = function(tb) py_none(),
    print_tb = function(...) py_none(), print_stack = function(...) py_none()
  ), "_pyrt_traceback", c("TracebackException", "StackSummary", "walk_stack", "walk_tb"))
}
