# Python exception hierarchy and `try / except / else / finally` helpers.
#
# Every Python exception is an R condition whose class vector begins with its
# Python exception MRO (e.g. `c("KeyError", "LookupError", "Exception",
# "BaseException", "pyrt_exception", "error", "condition")`), so standard
# `tryCatch()` handlers or [py_try()] can match any ancestor class in the
# Python exception hierarchy.

py_exc_parents <- list(
  BaseException = character(),
  GeneratorExit = "BaseException",
  KeyboardInterrupt = "BaseException",
  SystemExit = "BaseException",
  Exception = "BaseException",
  StopIteration = "Exception",
  StopAsyncIteration = "Exception",
  ArithmeticError = "Exception",
  FloatingPointError = "ArithmeticError",
  OverflowError = "ArithmeticError",
  ZeroDivisionError = "ArithmeticError",
  AssertionError = "Exception",
  AttributeError = "Exception",
  BufferError = "Exception",
  EOFError = "Exception",
  ImportError = "Exception",
  ModuleNotFoundError = "ImportError",
  LookupError = "Exception",
  IndexError = "LookupError",
  KeyError = "LookupError",
  MemoryError = "Exception",
  NameError = "Exception",
  UnboundLocalError = "NameError",
  OSError = "Exception",
  FileExistsError = "OSError",
  FileNotFoundError = "OSError",
  IsADirectoryError = "OSError",
  NotADirectoryError = "OSError",
  PermissionError = "OSError",
  BlockingIOError = "OSError",
  ChildProcessError = "OSError",
  ConnectionError = "OSError",
  BrokenPipeError = "ConnectionError",
  ConnectionAbortedError = "ConnectionError",
  ConnectionRefusedError = "ConnectionError",
  ConnectionResetError = "ConnectionError",
  InterruptedError = "OSError",
  ProcessLookupError = "OSError",
  TimeoutError = "OSError",
  ReferenceError = "Exception",
  RuntimeError = "Exception",
  NotImplementedError = "RuntimeError",
  RecursionError = "RuntimeError",
  SyntaxError = "Exception",
  IndentationError = "SyntaxError",
  TabError = "IndentationError",
  SystemError = "Exception",
  TypeError = "Exception",
  ValueError = "Exception",
  UnicodeError = "ValueError",
  UnicodeDecodeError = "UnicodeError",
  UnicodeEncodeError = "UnicodeError",
  UnicodeTranslateError = "UnicodeError",
  Warning = "Exception",
  BytesWarning = "Warning",
  EncodingWarning = "Warning",
  ImportWarning = "Warning",
  ResourceWarning = "Warning",
  UnicodeWarning = "Warning",
  DeprecationWarning = "Warning",
  FutureWarning = "Warning",
  PendingDeprecationWarning = "Warning",
  RuntimeWarning = "Warning",
  SyntaxWarning = "Warning",
  UserWarning = "Warning"
)

exc_mro <- function(type, extra_mro = NULL) {
  if (!is.null(extra_mro)) {
    return(unique(c(type, extra_mro, "Exception", "BaseException")))
  }
  out <- character()
  cur <- type
  while (length(cur) == 1L && nzchar(cur)) {
    out <- c(out, cur)
    cur <- py_exc_parents[[cur]]
    if (is.null(cur) && !(out[length(out)] %in% c("BaseException", "Exception"))) {
      out <- c(out, "Exception", "BaseException")
      break
    }
  }
  unique(out)
}

#' Construct, raise, and catch Python exceptions
#'
#' `py_exception()` creates an R condition object whose S3 classes follow
#' Python's built-in exception hierarchy (`KeyError` inherits from
#' `LookupError`, `Exception`, `BaseException`, etc.). `py_raise()` signals the
#' exception (optionally chaining `__cause__` via `from =`). `py_isinstance_exc()`
#' tests whether an exception matches a class name (or list/tuple of class
#' names). `py_try()` implements Python's full `try / except / else / finally`
#' semantics (where `else` runs only when `expr` finishes without raising, and
#' `finally` always runs).
#'
#' @param type Exception class name (such as `"ValueError"`, `"KeyError"`,
#'   `"ZeroDivisionError"`, `"StopIteration"`) or a `pyrt_class` exception
#'   subclass.
#' @param ... Positional arguments stored in `exc$args` and formatted into the
#'   condition message.
#' @param value Optional single payload ( notably `StopIteration(value)`).
#' @param exc An exception condition or class name passed to `py_raise()`, or a
#'   condition tested by `py_isinstance_exc()`. If `NULL`, `py_raise()` re-raises
#'   the currently active Python exception.
#' @param cause Optional chained cause (`raise exc from cause`).
#' @param classes Character vector, list, or `py_tuple` of exception class names
#'   or `pyrt_class` objects.
#' @param expr Expression evaluated inside the `try` block.
#' @param handlers Named list of handler functions (`function(e) ...`). A
#'   handler named `"*"` acts as a bare `except:`. Multiple exception types can
#'   be separated with `"|"` (e.g. `"KeyError|IndexError"`).
#' @param orelse Optional function `function() ...` executed if and only if
#'   `expr` did not raise an exception.
#' @param finalbody Optional function `function() ...` always executed on exit.
#' @returns `py_exception()` returns a condition of class `"pyrt_exception"`;
#'   `py_isinstance_exc()` returns a single logical; `py_try()` returns the
#'   value of `expr`, the matched handler, or `orelse()`.
#' @export
#' @examples
#' e <- py_exception("KeyError", "missing")
#' py_isinstance_exc(e, "LookupError")
#' py_try(
#'   py_raise("IndexError", "out of range"),
#'   handlers = list(LookupError = function(err) err$type)
#' )
py_exception <- function(type = "Exception", ..., value = NULL) {
  extra <- NULL
  if (inherits(type, "pyrt_class")) {
    extra <- cls_field(type, "mro_names")
    type <- cls_field(type, "name")
  }
  args <- list(...)
  if (identical(type, "OSError") && length(args) >= 2L) type <- os_error_type(args[[1L]])
  if (length(args) == 0L && !is.null(value)) {
    args <- list(value)
  }
  msg_body <- exc_args_str(type, args, extra)
  full_msg <- if (nzchar(msg_body)) paste0(type, ": ", msg_body) else type
  mro <- exc_mro(type, extra)
  val <- if (!is.null(value)) value else if (length(args) >= 1L) args[[1L]] else NULL
  structure(
    list(
      message = full_msg,
      call = NULL,
      type = type,
      args = args,
      value = val,
      `__cause__` = NULL,
      # Attributes that the code sets, shared by all copies of the condition.
      attrs = new.env(hash = FALSE, parent = emptyenv())
    ),
    class = unique(c(mro, "pyrt_exception", "error", "condition"))
  )
}

active_exc <- new.env(parent = emptyenv())

# Python shows a traceback only for an exception that was raised.
mark_raised <- function(exc) {
  attrs <- if (!is.null(exc$instance)) exc$instance$`__dict__` else exc$attrs
  if (is.environment(attrs)) assign(".raised", TRUE, envir = attrs)
}

#' @rdname py_exception
#' @export
py_raise <- function(exc = NULL, ..., cause = NULL) {
  if (is.null(exc)) {
    if (is.null(active_exc$current)) {
      exc <- py_exception("RuntimeError", "No active exception to reraise")
    } else {
      exc <- active_exc$current
    }
  } else if (is.character(exc) && length(exc) == 1L) {
    exc <- py_exception(exc, ...)
  } else {
    exc <- as_raisable(exc, ...)
  }
  if (!missing(cause)) {
    if (is.character(cause) && length(cause) == 1L) {
      cause <- py_exception(cause)
    }
    exc$`__cause__` <- cause
    if (inherits(cause, c("pyrt_instance", "pyrt_class"))) {
      cause <- as_raisable(cause)
      exc$`__cause__` <- cause
    }
    # That a cause was set hides the exception that was handled before, even if
    # the cause is `None`.
    value <- if (!is.null(cause)) py_exc_value(cause)
    if (!is.null(exc$instance)) {
      assign("__cause__", value, envir = exc$instance$`__dict__`)
    } else if (is.environment(exc$attrs)) {
      assign("__cause__", value, envir = exc$attrs)
    }
  }
  mark_raised(exc)
  context <- active_exc$current
  if (!is.null(context) && !identical(context, exc) && is.null(exc$`__context__`)) {
    exc$`__context__` <- context
    if (!is.null(exc$instance)) {
      assign("__context__", py_exc_value(context), envir = exc$instance$`__dict__`)
    }
  }
  stop(exc)
}

#' @rdname py_exception
#' @export
py_isinstance_exc <- function(exc, classes) {
  if (!inherits(exc, "condition")) return(FALSE)
  if (inherits(classes, "pyrt_tuple")) {
    classes <- classes$items
  }
  if (is.list(classes) && !inherits(classes, "pyrt_class")) {
    return(any(vapply(classes, function(cl) py_isinstance_exc(exc, cl), logical(1))))
  }
  if (inherits(classes, "pyrt_class")) {
    if (!is.null(exc$instance)) return(py_isinstance(exc$instance, classes))
    classes <- .subset2(unwrap_cls(classes), "name")
  }
  if (is.character(classes)) {
    parts <- unlist(strsplit(classes, "|", fixed = TRUE))
    return(any(parts %in% class(exc)) || ("*" %in% parts))
  }
  FALSE
}

#' @rdname py_exception
#' @export
py_try <- function(expr, handlers = list(), orelse = NULL, finalbody = NULL) {
  if (!is.null(finalbody)) {
    on.exit(finalbody(), add = TRUE)
  }
  raised <- NULL
  val <- tryCatch(
    expr,
    error = function(e) {
      raised <<- e
      NULL
    }
  )
  if (!is.null(raised)) {
    prev <- active_exc$current
    active_exc$current <- raised
    on.exit(active_exc$current <- prev, add = TRUE)
    nms <- names(handlers)
    for (i in seq_along(handlers)) {
      pat <- if (is.null(nms) || !nzchar(nms[[i]])) "*" else nms[[i]]
      if (py_isinstance_exc(raised, pat)) {
        h <- handlers[[i]]
        return(if (length(formals(h)) == 0L) h() else h(raised))
      }
    }
    stop(raised)
  }
  if (!is.null(orelse) && !is_py_return(val) && !is_py_break(val) && !is_py_continue(val)) {
    return(orelse())
  }
  val
}

# `str(exc)` for an exception holding `args`, following CPython: one argument
# prints as itself (`KeyError` prints its repr), several print as a tuple.
exc_args_str <- function(type, args, mro = NULL) {
  n <- length(args)
  if (n == 0L) return("")
  lineage <- if (is.null(mro)) exc_mro(type) else mro
  if (n == 1L) {
    return(if ("KeyError" %in% lineage) py_repr(args[[1L]]) else py_str(args[[1L]]))
  }
  if ("OSError" %in% lineage && n <= 3L) {
    out <- sprintf("[Errno %s] %s", py_str(args[[1L]]), py_str(args[[2L]]))
    if (n == 3L) out <- paste0(out, ": ", py_repr(args[[3L]]))
    return(out)
  }
  format(py_tuple(args))
}

# The file name that is the third argument of an `OSError` is not in `args`.
shown_exc_args <- function(args, is_os_error) if (is_os_error && length(args) == 3L) args[1:2] else args

# `repr(exc)`: `Name(arg1, arg2)`.
exc_repr <- function(type, args) {
  args <- shown_exc_args(args, "OSError" %in% exc_mro(type))
  sprintf("%s(%s)", type, paste(vapply(args, py_repr, character(1)), collapse = ", "))
}

# Turn whatever follows `raise` into an R condition.
as_raisable <- function(exc, ...) {
  if (inherits(exc, "condition")) return(exc)
  if (inherits(exc, "pyrt_class") && "BaseException" %in% .subset2(unwrap_cls(exc), "mro_names")) {
    exc <- .subset2(unwrap_cls(exc), "new")(...)
    if (inherits(exc, "condition")) return(exc)
  }
  if (inherits(exc, "pyrt_instance")) {
    cls <- unwrap_cls(exc$`__class__`)
    mro <- .subset2(cls, "mro_names")
    if ("BaseException" %in% mro) {
      dict <- exc$`__dict__`
      args <- if (exists("args", envir = dict, inherits = FALSE)) coerce_items(dict$args) else list()
      type <- .subset2(cls, "name")
      msg <- py_str(exc)
      return(structure(
        list(
          message = if (nzchar(msg)) paste0(type, ": ", msg) else type,
          call = NULL,
          type = type,
          args = args,
          value = if (length(args) >= 1L) args[[1L]] else NULL,
          `__cause__` = NULL,
          instance = exc
        ),
        class = unique(c(setdiff(mro, "object"), "pyrt_exception", "error", "condition"))
      ))
    }
  }
  py_exception("TypeError", "exceptions must derive from BaseException")
}

# Regular expression matching one of R's own (possibly translated) messages.
r_msg_pattern <- function(fmt) {
  msg <- gettext(fmt, domain = "R")
  msg <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", msg)
  gsub("%s", "(.*)", msg, fixed = TRUE)
}

# Convert an R error (raised by generated code or base R) to the Python
# exception that the same mistake raises in CPython. Unrecognised errors become
# `RuntimeError`. The original condition is kept so it can be re-signalled.
as_py_exception <- function(e) {
  if (inherits(e, "pyrt_exception")) return(e)
  msg <- conditionMessage(e)
  grab <- function(fmt) {
    m <- regmatches(msg, regexec(paste0("(?s)", r_msg_pattern(fmt)), msg, perl = TRUE))[[1L]]
    if (length(m) >= 2L) m[[2L]] else NULL
  }
  type_msgs <- c(
    "attempt to apply non-function",
    "non-numeric argument to binary operator",
    "invalid argument to unary operator",
    "non-numeric argument to mathematical function"
  )
  is_type_msg <- msg %in% vapply(type_msgs, gettext, character(1), domain = "R")
  out <- if (inherits(e, "stackOverflowError") || grepl("infinite recursion", msg, fixed = TRUE)) {
    py_exception("RecursionError", "maximum recursion depth exceeded")
  } else if (!is.null(nm <- grab("object '%s' not found"))) {
    py_exception("NameError", sprintf("name '%s' is not defined", nm))
  } else if (!is.null(nm <- grab("could not find function \"%s\""))) {
    py_exception("NameError", sprintf("name '%s' is not defined", nm))
  } else if (!is.null(nm <- grab("argument \"%s\" is missing, with no default"))) {
    py_exception("TypeError", sprintf("missing required argument: '%s'", nm))
  } else if (!is.null(nm <- grab("unused argument %s"))) {
    py_exception("TypeError", sprintf("got an unexpected argument %s", nm))
  } else if (is_type_msg) {
    py_exception("TypeError", msg)
  } else {
    py_exception("RuntimeError", msg)
  }
  out$r_condition <- e
  mark_raised(out)
  out
}

#' Support functions for generated `try`, `with` and generator code
#'
#' Code generated by the 'pyport' package calls these helpers; they are exported
#' for that purpose and are rarely useful on their own. Their code arguments are
#' lazily evaluated in the calling function, so assignments, `return()`,
#' `break` and `next` inside a `try` or `with` block act on that function, as
#' they do in Python.
#'
#' * `py_catch()` evaluates `body` and returns `NULL`, or the Python exception it
#'   raised. R errors are converted to the matching Python exception.
#' * `py_exc_matches()` tests a caught exception against an `except` clause.
#' * `py_exc_value()` returns the object bound by `except ... as name`.
#' * `py_handle()` evaluates an `except` body while `exc` is the active exception.
#' * `py_reraise()` signals a caught exception again.
#' * `py_finally()` evaluates `final` after `body`, however `body` finishes.
#' * `py_star_begin()` starts the `except*` clauses for a caught exception and
#'   returns their shared state. `py_star_match()` takes the exceptions of one
#'   clause out of the group, or returns `NULL` if there are none.
#'   `py_star_handle()` evaluates the body of the clause. `py_star_raised()`
#'   records an exception that a body raised. `py_star_end()` raises what is left.
#' * `py_enter()` and `py_with_block()` run the two halves of a `with` statement.
#'
#' @param body,final Code to evaluate.
#' @param exc A caught exception, as returned by `py_catch()`.
#' @param types Exception class, tuple of classes, or class name to test for.
#' @param fallback Class name to use when `types` cannot be evaluated.
#' @param state Value of `py_star_begin()`.
#' @param mgr A Python context manager.
#' @returns `py_catch()` returns `NULL` or a condition, `py_exc_matches()` a
#'   logical, `py_exc_value()` the exception object, `py_star_begin()` an
#'   environment, `py_star_match()` `NULL` or a condition, and `py_enter()` the value
#'   bound by `as`. The others are called for their side effects.
#' @name pyrt-blocks
#' @examples
#' f <- function() {
#'   x <- 1L
#'   exc <- py_catch({
#'     x <- 2L
#'     py_raise("ValueError", "bad")
#'   })
#'   if (py_exc_matches(exc, "ValueError")) x <- x + 1L
#'   x
#' }
#' f()
NULL

#' @rdname pyrt-blocks
#' @export
py_catch <- function(body) {
  res <- tryCatch(
    {
      with_call_errors(body)
      NULL
    },
    error = function(e) e
  )
  if (is.null(res)) NULL else as_py_exception(res)
}

#' @rdname pyrt-blocks
#' @export
py_exc_matches <- function(exc, types, fallback = NULL) {
  if (!is.null(fallback)) {
    types <- tryCatch(types, error = function(e) fallback)
  }
  py_isinstance_exc(exc, types)
}

#' @rdname pyrt-blocks
#' @export
py_exc_value <- function(exc) {
  if (inherits(exc, "condition") && !is.null(exc$instance)) exc$instance else exc
}

#' @rdname pyrt-blocks
#' @export
py_handle <- function(exc, body) {
  prev <- active_exc$current
  active_exc$current <- exc
  on.exit(active_exc$current <- prev, add = TRUE)
  body
  invisible(NULL)
}

#' @rdname pyrt-blocks
#' @export
py_reraise <- function(exc) {
  stop(if (is.null(exc$r_condition)) exc else exc$r_condition)
}

#' @rdname pyrt-blocks
#' @export
py_star_begin <- function(exc) {
  state <- new.env(parent = emptyenv())
  value <- py_exc_value(exc)
  state$exc <- exc
  state$raised <- list()
  state$is_group <- is_exception_group(value)
  state$rest <- if (state$is_group) value else exception_group_class("BaseExceptionGroup")("", py_tuple(list(value)))
  state$group <- state$rest
  state
}

#' @rdname pyrt-blocks
#' @export
py_star_match <- function(state, types, fallback = NULL) {
  if (!is.null(fallback)) types <- tryCatch(types, error = function(e) fallback)
  given <- if (inherits(types, "pyrt_tuple")) py_collect(types) else list(types)
  is_group_type <- function(type) {
    inherits(type, "pyrt_class") && "BaseExceptionGroup" %in% .subset2(unwrap_cls(type), "mro_names")
  }
  if (any(vapply(given, is_group_type, logical(1)))) {
    py_raise("TypeError", "catching ExceptionGroup with except* is not allowed. Use except instead.")
  }
  if (is.null(state$rest)) return(NULL)
  halves <- if (state$is_group) {
    split_group(state$rest, function(x) py_isinstance_exc(as_raisable(x), types))
  } else if (py_isinstance_exc(state$exc, types)) {
    list(state$rest, NULL)
  } else {
    list(NULL, state$rest)
  }
  state$rest <- halves[[2L]]
  if (is.null(halves[[1L]])) return(NULL)
  out <- as_raisable(halves[[1L]])
  out$star_state <- state
  out
}

#' @rdname pyrt-blocks
#' @export
py_star_handle <- function(state, exc, body) {
  raised <- py_catch(py_handle(exc, body))
  if (!is.null(raised)) py_star_raised(state, raised)
  invisible(NULL)
}

#' @rdname pyrt-blocks
#' @export
py_star_raised <- function(state, exc) {
  state$raised <- c(state$raised, list(exc))
  invisible(NULL)
}

#' @rdname pyrt-blocks
#' @export
py_star_end <- function(state) {
  raised <- state$raised
  if (!state$is_group) {
    if (!is.null(state$rest)) py_reraise(state$exc)
    if (length(raised) > 0L) py_reraise(raised[[1L]])
    return(invisible(NULL))
  }
  # Clauses that ended with a bare `raise` give their part of the group back.
  given_back <- vapply(raised, function(exc) identical(exc$star_state, state), logical(1))
  left <- c(lapply(raised[given_back], py_exc_value), if (!is.null(state$rest)) list(state$rest))
  raised <- raised[!given_back]
  if (length(left) > 0L) {
    leaves <- unlist(lapply(left, group_leaves), recursive = FALSE)
    is_left <- function(x) any(vapply(leaves, py_is, logical(1), x))
    left <- as_raisable(split_group(state$group, is_left)[[1L]])
    if (length(raised) == 0L) stop(left)
    raised <- c(raised, list(left))
  }
  if (length(raised) == 0L) return(invisible(NULL))
  if (length(raised) == 1L) py_reraise(raised[[1L]])
  stop(as_raisable(exception_group_class("BaseExceptionGroup")("", py_list(lapply(raised, py_exc_value)))))
}

#' @rdname pyrt-blocks
#' @export
py_finally <- function(body, final) {
  done <- FALSE
  on.exit(if (!done) final, add = TRUE)
  exc <- py_catch(body)
  done <- TRUE
  if (is.null(exc)) {
    final
  } else {
    py_handle(exc, final)
    py_reraise(exc)
  }
  invisible(NULL)
}

exit_manager <- function(mgr, exc = NULL) {
  exit_fn <- py_getattr(mgr, "__exit__")
  if (is.null(exc)) return(exit_fn(NULL, NULL, NULL))
  prev <- active_exc$current
  active_exc$current <- exc
  on.exit(active_exc$current <- prev, add = TRUE)
  exit_fn(py_type(py_exc_value(exc)), py_exc_value(exc), NULL)
}

#' @rdname pyrt-blocks
#' @export
py_enter <- function(mgr) {
  manager_method(mgr, "__exit__")
  manager_method(mgr, "__enter__")()
}

manager_method <- function(mgr, name) {
  is_instance <- inherits(mgr, "pyrt_instance")
  method <- if (is_instance) special_method(mgr, name) else py_getattr(mgr, name, missing_sentinel_import)
  if (!is.null(method) && !identical(method, missing_sentinel_import)) return(method)
  py_raise("TypeError", sprintf(
    "'%s' object does not support the context manager protocol (missed %s method)",
    if (is_instance) qualified_class_name(unwrap_cls(.subset2(mgr, "__class__"))) else type_label(mgr), name
  ))
}

#' @rdname pyrt-blocks
#' @export
py_with_block <- function(mgr, body) {
  done <- FALSE
  on.exit(if (!done) exit_manager(mgr), add = TRUE)
  exc <- py_catch(body)
  done <- TRUE
  if (is.null(exc)) {
    exit_manager(mgr)
  } else if (!py_bool(exit_manager(mgr, exc))) {
    py_reraise(exc)
  }
  invisible(NULL)
}
