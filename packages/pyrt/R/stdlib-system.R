# Parts of `os`, `sys`, `io`, `logging`, `threading`, `time`, `base64`,
# `binascii` and `textwrap`.

# ---- os ----------------------------------------------------------------------

# `os.environ`: reads and writes the environment variables of the R process.
environ_mapping <- function() {
  # Windows does not distinguish case in names; Python shows them in upper case.
  key_of <- function(key) {
    if (!is.character(data_of(key))) {
      py_raise("TypeError", sprintf("str expected, not %s", type_label(key)))
    }
    if (.Platform$OS.type == "windows") toupper(data_of(key)) else data_of(key)
  }
  value_of <- function(key) Sys.getenv(key_of(key), unset = NA_character_)
  # Windows keeps hidden variables whose names start with "=".
  all_names <- function() unique(vapply(grep("^[^=]", names(Sys.getenv()), value = TRUE), key_of, character(1)))
  cls <- py_class("_Environ", list(shared_abc_types()$MutableMapping), list(
    `__getitem__` = function(self, key) {
      value <- value_of(key)
      if (is.na(value)) py_raise("KeyError", key)
      value
    },
    `__setitem__` = function(self, key, value) {
      if (!is.character(data_of(value))) py_raise("TypeError", sprintf("str expected, not %s", type_label(value)))
      do.call(Sys.setenv, stats::setNames(list(data_of(value)), key_of(key)))
      py_none()
    },
    `__delitem__` = function(self, key) {
      if (is.na(value_of(key))) py_raise("KeyError", key)
      Sys.unsetenv(key_of(key))
      py_none()
    },
    `__contains__` = function(self, key) !is.na(value_of(key)),
    `__iter__` = function(self) py_iter(py_list(as.list(unname(all_names())))),
    `__len__` = function(self) length(all_names()),
    copy = function(self) as_plain_dict(self)
  ))
  cls()
}

os_error_exists <- function(path) {
  py_raise("FileExistsError", sprintf("[Errno 17] File exists: %s", py_repr(path)))
}

need_path <- function(ok, path) {
  if (!ok) py_raise("FileNotFoundError", sprintf("[Errno 2] No such file or directory: %s", py_repr(path)))
}

fs_path <- function(path) {
  if (is.character(data_of(path)) || is_bytes(data_of(path))) return(path)
  method <- py_getattr_default(path, "__fspath__", NULL)
  if (is.null(method)) {
    py_raise("TypeError", sprintf("expected str, bytes or os.PathLike object, not %s", type_label(path)))
  }
  method()
}

os_file_functions <- function() {
  file_path <- function(path) data_of(fs_path(path))
  done <- function(ok, what, path) {
    if (!ok) py_raise("OSError", sprintf("cannot %s: %s", what, py_repr(path)))
    py_none()
  }
  remove <- function(path) {
    path <- file_path(path)
    need_path(file.exists(path), path)
    if (dir.exists(path)) py_raise("PermissionError", sprintf("[Errno 13] Permission denied: %s", py_repr(path)))
    done(file.remove(path), "remove file", path)
  }
  list(
    environ = environ_mapping(),
    fspath = fs_path,
    fsencode = function(filename) {
      filename <- file_path(filename)
      if (is.raw(filename)) filename else charToRaw(enc2utf8(filename))
    },
    fsdecode = function(filename) {
      filename <- file_path(filename)
      if (is.raw(filename)) bytes_decode(filename, "utf-8", "strict") else filename
    },
    PathLike = abstract_type("PathLike", methods = "__fspath__", dict = required_methods("__fspath__")),
    remove = remove,
    unlink = remove,
    mkdir = function(path, mode = 511L) {
      path <- file_path(path)
      if (file.exists(path)) os_error_exists(path)
      need_path(dir.exists(dirname(path)), path)
      done(dir.create(path, showWarnings = FALSE), "create directory", path)
    },
    makedirs = function(name, mode = 511L, exist_ok = FALSE) {
      name <- file_path(name)
      if (dir.exists(name) && py_bool(exist_ok)) return(py_none())
      if (file.exists(name)) os_error_exists(name)
      done(dir.create(name, showWarnings = FALSE, recursive = TRUE), "create directory", name)
    },
    rmdir = function(path) {
      path <- file_path(path)
      need_path(file.exists(path), path)
      if (!dir.exists(path)) py_raise("NotADirectoryError", sprintf("[Errno 20] Not a directory: %s", py_repr(path)))
      if (length(list.files(path, all.files = TRUE, no.. = TRUE)) > 0L) {
        py_raise("OSError", sprintf("Directory not empty: %s", py_repr(path)))
      }
      done(unlink(path, recursive = TRUE) == 0L, "remove directory", path)
    },
    access = function(path, mode) file.access(file_path(path), as.integer(mode))[[1L]] == 0L,
    F_OK = 0L, X_OK = 1L, W_OK = 2L, R_OK = 4L,
    getpid = function() Sys.getpid(),
    pathsep = .Platform$path.sep,
    curdir = ".",
    pardir = "..",
    extsep = ".",
    devnull = if (on_windows()) "nul" else "/dev/null",
    error = make_builtin_exc_class("OSError")
  )
}

# ---- sys ---------------------------------------------------------------------

# `pyrt` follows Python 3.12. It names itself as the implementation, so that
# code does not expect CPython's compiled modules.
sys_constants <- function() {
  record <- function(name, ...) {
    values <- list(...)
    make_namedtuple(name, names(values))(...)
  }
  version_info <- record("sys.version_info", major = 3L, minor = 12L, micro = 0L, releaselevel = "final", serial = 0L)
  implementation <- build_types_module()$SimpleNamespace(
    name = "pyrt", version = version_info, cache_tag = NULL, hexversion = 51118320L
  )
  list(
    version_info = version_info,
    version = "3.12.0 (pyrt)",
    hexversion = 51118320L,
    implementation = implementation,
    executable = "",
    prefix = "",
    modules = py_dict(),
    path = py_list(),
    maxunicode = 1114111L,
    float_info = record(
      "sys.float_info",
      max = .Machine$double.xmax, max_exp = 1024L, max_10_exp = 308L, min = .Machine$double.xmin,
      min_exp = -1021L, min_10_exp = -307L, dig = 15L, mant_dig = 53L, epsilon = .Machine$double.eps,
      radix = 2L, rounds = 1L
    ),
    hash_info = record(
      "sys.hash_info",
      width = 64L, modulus = gmp::as.bigz("2305843009213693951"), inf = 314159L, nan = 0L, imag = 1000003L
    ),
    getdefaultencoding = function() "utf-8",
    getfilesystemencoding = function() "utf-8",
    getrecursionlimit = function() 1000L,
    intern = function(string) string,
    exc_info = function() {
      exc <- active_exc$current
      if (is.null(exc)) return(py_tuple(list(NULL, NULL, NULL)))
      py_tuple(list(py_type(exc), py_exc_value(exc), NULL))
    }
  )
}

# ---- io ----------------------------------------------------------------------

# In-memory binary file.
bytes_io <- function(initial_bytes = raw()) {
  self <- new.env(parent = emptyenv())
  content <- if (is.null(initial_bytes)) raw() else data_of(initial_bytes)
  pos <- 0L
  closed <- FALSE
  check_open <- function() if (closed) py_raise("ValueError", "I/O operation on closed file.")
  self$write <- function(b) {
    check_open()
    b <- data_of(b)
    if (!is_bytes(b)) py_raise("TypeError", sprintf("a bytes-like object is required, not '%s'", type_label(b)))
    if (length(b) == 0L) return(0L)
    if (pos > length(content)) content <<- c(content, raw(pos - length(content)))
    content[pos + seq_along(b)] <<- b
    pos <<- pos + length(b)
    length(b)
  }
  self$writelines <- function(lines) {
    for (line in py_collect(lines)) self$write(line)
    py_none()
  }
  self$getvalue <- function() {
    check_open()
    content
  }
  self$read <- function(size = -1L) {
    check_open()
    left <- max(length(content) - pos, 0L)
    n <- if (is.null(size) || size < 0L) left else min(left, as.integer(size))
    out <- content[pos + seq_len(n)]
    pos <<- pos + n
    out
  }
  self$readline <- function(size = -1L) {
    check_open()
    rest <- if (pos < length(content)) content[(pos + 1L):length(content)] else raw()
    line_end <- match(as.raw(10L), rest, nomatch = length(rest))
    self$read(if (is.null(size) || size < 0L) line_end else min(line_end, size))
  }
  self$readlines <- function() py_list(py_collect(self$`__iter__`()))
  self$seek <- function(offset, whence = 0L) {
    check_open()
    origin <- switch(as.integer(whence) + 1L, 0L, pos, length(content))
    if (whence == 0L && offset < 0L) py_raise("ValueError", sprintf("negative seek value %s", py_str(offset)))
    pos <<- max(origin + as.integer(offset), 0L)
    pos
  }
  self$tell <- function() {
    check_open()
    pos
  }
  self$truncate <- function(size = NULL) {
    check_open()
    size <- if (is.null(size)) pos else as.integer(size)
    content <<- content[seq_len(min(size, length(content)))]
    size
  }
  self$readable <- self$writable <- self$seekable <- function() {
    check_open()
    TRUE
  }
  self$flush <- function() py_none()
  self$close <- function() {
    closed <<- TRUE
    py_none()
  }
  makeActiveBinding("closed", function() closed, self)
  self$`__iter__` <- function() {
    make_iterator(function() {
      line <- self$readline()
      if (length(line) > 0L) list(stopped = FALSE, value = line) else list(stopped = TRUE, value = NULL)
    })
  }
  self$`__enter__` <- function() self
  self$`__exit__` <- function(...) self$close()
  class(self) <- "pyrt_BytesIO"
  self
}

# ---- logging -----------------------------------------------------------------

build_logging_module <- function() {
  level_names <- c(CRITICAL = 50L, ERROR = 40L, WARNING = 30L, INFO = 20L, DEBUG = 10L, NOTSET = 0L)
  level_number <- function(level) {
    level <- data_of(level)
    if (is.character(level)) {
      if (!level %in% names(level_names)) py_raise("ValueError", sprintf("Unknown level: %s", py_repr(level)))
      return(level_names[[level]])
    }
    level
  }
  level_name <- function(level) {
    if (level %in% level_names) names(level_names)[[match(level, level_names)]] else sprintf("Level %s", level)
  }
  get_own <- function(self, name) get(name, envir = self$`__dict__`, inherits = FALSE)
  set_all <- function(self, ...) {
    values <- list(...)
    for (nm in names(values)) py_setattr(self, nm, values[[nm]])
    py_none()
  }
  sys_module <- py_stdlib("sys")

  record_class <- py_class("LogRecord", dict = list(
    `__init__` = function(self, name, level, msg, args, exc_info = NULL) {
      now <- as.numeric(Sys.time())
      # A single mapping is used for `%(name)s` fields of the message.
      if (py_len(args) == 1L && is_mapping(py_getitem(args, 0L)) && py_len(py_getitem(args, 0L)) > 0L) {
        args <- py_getitem(args, 0L)
      }
      set_all(
        self, name = name, msg = msg, args = args, levelname = level_name(level), levelno = level,
        exc_info = exc_info, created = now, msecs = (now * 1000) %% 1000, process = Sys.getpid()
      )
    },
    getMessage = function(self) {
      text <- py_str(get_own(self, "msg"))
      args <- get_own(self, "args")
      if (py_bool(args)) py_mod(text, args) else text
    }
  ))

  formatter_class <- py_class("Formatter", dict = list(
    `__init__` = function(self, fmt = NULL, datefmt = NULL, style = "%") {
      if (!identical(style, "%")) {
        py_raise("NotImplementedError", "pyrt supports only style='%' in logging.Formatter")
      }
      set_all(self, `_fmt` = if (is.null(fmt)) "%(message)s" else fmt, datefmt = datefmt)
    },
    formatTime = function(self, record, datefmt = NULL) {
      created <- as.POSIXct(get_own(record, "created"), origin = "1970-01-01")
      if (!is.null(datefmt)) return(format(created, datefmt))
      sprintf("%s,%03d", format(created, "%Y-%m-%d %H:%M:%S"), as.integer(get_own(record, "msecs")))
    },
    format = function(self, record) {
      fmt <- get_own(self, "_fmt")
      py_setattr(record, "message", py_getattr(record, "getMessage")())
      if (grepl("%(asctime)", fmt, fixed = TRUE)) {
        py_setattr(record, "asctime", py_getattr(self, "formatTime")(record, get_own(self, "datefmt")))
      }
      text <- py_mod(fmt, py_getattr(record, "__dict__"))
      exc <- get_own(record, "exc_info")
      if (is.null(exc)) return(text)
      paste0(text, "\n", type_label(exc), ": ", py_str(exc))
    }
  ))

  handler_class <- py_class("Handler", dict = list(
    `__init__` = function(self, level = 0L) set_all(self, level = level_number(level), formatter = NULL),
    setLevel = function(self, level) set_all(self, level = level_number(level)),
    setFormatter = function(self, fmt) {
      py_setattr(self, "formatter", fmt)
      py_none()
    },
    format = function(self, record) {
      fmt <- get_own(self, "formatter")
      if (is.null(fmt)) fmt <- formatter_class()
      py_getattr(fmt, "format")(record)
    },
    handle = function(self, record) py_getattr(self, "emit")(record),
    emit = function(self, record) {
      py_raise("NotImplementedError", "emit must be implemented by Handler subclasses")
    },
    flush = function(self) py_none(),
    close = function(self) py_none()
  ))
  null_handler_class <- py_class("NullHandler", list(handler_class), list(
    handle = function(self, record) py_none(),
    emit = function(self, record) py_none()
  ))
  stream_handler_class <- py_class("StreamHandler", list(handler_class), list(
    terminator = "\n",
    `__init__` = function(self, stream = NULL) {
      py_getattr(handler_class, "__init__")(self)
      py_setattr(self, "stream", if (is.null(stream)) sys_module$stderr else stream)
      py_none()
    },
    emit = function(self, record) {
      text <- paste0(py_getattr(self, "format")(record), py_getattr(self, "terminator"))
      py_getattr(get_own(self, "stream"), "write")(text)
      py_none()
    }
  ))
  # Used when no handler is set up, as in Python.
  last_resort <- stream_handler_class()
  py_getattr(last_resort, "setLevel")("WARNING")

  log_method <- function(level) {
    force(level)
    function(.self, .msg, ..., exc_info = NULL, extra = NULL, stack_info = FALSE, stacklevel = 1L) {
      emit_log(.self, level, .msg, list(...), exc_info, extra)
    }
  }
  emit_log <- function(self, level, msg, args, exc_info = NULL, extra = NULL) {
    if (!py_getattr(self, "isEnabledFor")(level)) return(py_none())
    exc <- if (is.logical(exc_info)) {
      if (py_bool(exc_info)) active_exc$current
    } else {
      exc_info
    }
    record <- record_class(get_own(self, "name"), level, msg, py_tuple(args), exc)
    if (!is.null(extra)) for (key in py_collect(extra)) py_setattr(record, key, py_getitem(extra, key))
    py_getattr(self, "handle")(record)
  }
  logger_class <- py_class("Logger", dict = list(
    `__init__` = function(self, name, level = 0L) {
      set_all(
        self, name = name, level = level_number(level), parent = NULL, propagate = TRUE,
        handlers = py_list(), disabled = FALSE
      )
    },
    `__repr__` = function(self) {
      sprintf("<Logger %s (%s)>", get_own(self, "name"), level_name(py_getattr(self, "getEffectiveLevel")()))
    },
    setLevel = function(self, level) set_all(self, level = level_number(level)),
    getEffectiveLevel = function(self) {
      logger <- self
      while (!is.null(logger)) {
        if (get_own(logger, "level") != 0L) return(get_own(logger, "level"))
        logger <- get_own(logger, "parent")
      }
      0L
    },
    isEnabledFor = function(self, level) {
      !get_own(self, "disabled") && level >= py_getattr(self, "getEffectiveLevel")()
    },
    debug = log_method(10L), info = log_method(20L), warning = log_method(30L), warn = log_method(30L),
    error = log_method(40L), critical = log_method(50L), fatal = log_method(50L),
    exception = function(.self, .msg, ..., exc_info = TRUE) emit_log(.self, 40L, .msg, list(...), exc_info),
    log = function(.self, .level, .msg, ..., exc_info = NULL, extra = NULL) {
      emit_log(.self, .level, .msg, list(...), exc_info, extra)
    },
    addHandler = function(self, hdlr) {
      handlers <- get_own(self, "handlers")
      if (!py_in(hdlr, handlers)) handlers$append(hdlr)
      py_none()
    },
    removeHandler = function(self, hdlr) {
      handlers <- get_own(self, "handlers")
      if (py_in(hdlr, handlers)) handlers$remove(hdlr)
      py_none()
    },
    hasHandlers = function(self) {
      logger <- self
      while (!is.null(logger)) {
        if (py_len(get_own(logger, "handlers")) > 0L) return(TRUE)
        logger <- if (py_bool(get_own(logger, "propagate"))) get_own(logger, "parent")
      }
      FALSE
    },
    handle = function(self, record) {
      level <- get_own(record, "levelno")
      found <- FALSE
      logger <- self
      while (!is.null(logger)) {
        for (handler in py_collect(get_own(logger, "handlers"))) {
          found <- TRUE
          if (level >= get_own(handler, "level")) py_getattr(handler, "handle")(record)
        }
        logger <- if (py_bool(get_own(logger, "propagate"))) get_own(logger, "parent")
      }
      if (!found && level >= get_own(last_resort, "level")) py_getattr(last_resort, "handle")(record)
      py_none()
    },
    getChild = function(self, suffix) {
      name <- get_own(self, "name")
      get_logger(if (identical(name, "root")) suffix else paste0(name, ".", suffix))
    }
  ))

  root <- logger_class("root", 30L)
  loggers <- new.env(parent = emptyenv())
  # The parent of "a.b.c" is the nearest existing logger among "a.b" and "a".
  closest_parent <- function(name) {
    while (grepl(".", name, fixed = TRUE)) {
      name <- sub("\\.[^.]*$", "", name)
      if (exists(name, envir = loggers, inherits = FALSE)) return(get(name, envir = loggers))
    }
    root
  }
  get_logger <- function(name = NULL) {
    if (is.null(name) || name %in% c("", "root")) return(root)
    if (!exists(name, envir = loggers, inherits = FALSE)) {
      assign(name, logger_class(name), envir = loggers)
      for (known in ls(loggers, all.names = TRUE)) {
        py_setattr(get(known, envir = loggers), "parent", closest_parent(known))
      }
    }
    get(name, envir = loggers, inherits = FALSE)
  }
  basic_config <- function(level = NULL, format = "%(levelname)s:%(name)s:%(message)s", datefmt = NULL,
                           stream = NULL, handlers = NULL, force = FALSE) {
    current <- get_own(root, "handlers")
    if (py_bool(force)) current$clear()
    if (py_len(current) == 0L) {
      new_handlers <- if (is.null(handlers)) list(stream_handler_class(stream)) else py_collect(handlers)
      for (handler in new_handlers) {
        if (is.null(get_own(handler, "formatter"))) {
          py_getattr(handler, "setFormatter")(formatter_class(format, datefmt))
        }
        current$append(handler)
      }
      if (!is.null(level)) py_getattr(root, "setLevel")(level)
    }
    py_none()
  }
  # Module-level functions set up a default handler on first use.
  root_method <- function(name) {
    force(name)
    function(...) {
      if (py_len(get_own(root, "handlers")) == 0L) basic_config()
      py_getattr(root, name)(...)
    }
  }
  methods <- c("debug", "info", "warning", "warn", "error", "critical", "fatal", "exception", "log")
  module_from_list(c(
    as.list(level_names),
    stats::setNames(lapply(methods, root_method), methods),
    list(
      WARN = 30L, FATAL = 50L, root = root, lastResort = last_resort,
      getLogger = get_logger, basicConfig = basic_config, getLevelName = function(level) {
        if (is.character(level)) level_number(level) else level_name(level)
      },
      Logger = logger_class, LogRecord = record_class, Formatter = formatter_class, Handler = handler_class,
      NullHandler = null_handler_class, StreamHandler = stream_handler_class
    )
  ))
}

# ---- threading ---------------------------------------------------------------

# R code runs in one thread, so a lock only has to keep count.
lock_class <- function(name, reentrant) {
  held <- function(self) get(".held", envir = self, inherits = FALSE)
  acquire <- function(self, blocking = TRUE, timeout = -1) {
    if (held(self) > 0L && !reentrant) {
      if (!py_bool(blocking) || timeout >= 0) return(FALSE)
      py_raise("RuntimeError", "waiting for a lock that is already held would never end in R")
    }
    assign(".held", held(self) + 1L, envir = self)
    TRUE
  }
  release <- function(self) {
    if (held(self) == 0L) {
      py_raise("RuntimeError", if (reentrant) "cannot release un-acquired lock" else "release unlocked lock")
    }
    assign(".held", held(self) - 1L, envir = self)
    py_none()
  }
  py_class(name, dict = list(
    `__init__` = function(self) {
      assign(".held", 0L, envir = self)
      py_none()
    },
    acquire = acquire,
    release = release,
    locked = function(self) held(self) > 0L,
    `__enter__` = acquire,
    `__exit__` = function(self, exc_type, exc, tb) {
      release(self)
      py_none()
    }
  ))
}

build_threading_module <- function() {
  make_mod_env(
    Lock = lock_class("lock", FALSE),
    RLock = lock_class("RLock", TRUE),
    local = py_class("local"),
    get_ident = function() Sys.getpid()
  )
}

build_thread_module <- function() {
  threading <- py_stdlib("threading")
  make_mod_env(allocate_lock = threading$Lock, RLock = threading$RLock, get_ident = threading$get_ident)
}

# ---- time --------------------------------------------------------------------

build_time_module <- function() {
  elapsed <- function() as.double(proc.time()[["elapsed"]])
  cpu <- function() sum(proc.time()[c("user.self", "sys.self")])
  nanoseconds <- function(seconds) py_int(gmp::as.bigz(sprintf("%.0f", seconds * 1e9)))
  make_mod_env(
    time = function() as.numeric(Sys.time()),
    time_ns = function() nanoseconds(as.numeric(Sys.time())),
    monotonic = elapsed,
    perf_counter = elapsed,
    perf_counter_ns = function() nanoseconds(elapsed()),
    process_time = cpu,
    sleep = function(secs) {
      if (secs < 0) py_raise("ValueError", "sleep length must be non-negative")
      Sys.sleep(secs)
      py_none()
    }
  )
}

# ---- base64 and binascii -----------------------------------------------------

base64_chars <- charToRaw("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

need_bytes <- function(x) {
  x <- data_of(x)
  if (!is_bytes(x)) py_raise("TypeError", sprintf("a bytes-like object is required, not '%s'", type_label(x)))
  x
}

ascii_bytes <- function(x) {
  x <- data_of(x)
  if (!is.character(x)) return(need_bytes(x))
  out <- charToRaw(x)
  if (any(out > as.raw(127L))) py_raise("ValueError", "string argument should contain only ASCII characters")
  out
}

base64_encode <- function(x) {
  n <- length(x)
  if (n == 0L) return(raw())
  pad <- (3L - n %% 3L) %% 3L
  bytes <- matrix(as.integer(c(x, raw(pad))), nrow = 3L)
  sextets <- rbind(
    bytes[1L, ] %/% 4L,
    (bytes[1L, ] %% 4L) * 16L + bytes[2L, ] %/% 16L,
    (bytes[2L, ] %% 16L) * 4L + bytes[3L, ] %/% 64L,
    bytes[3L, ] %% 64L
  )
  out <- base64_chars[as.vector(sextets) + 1L]
  if (pad > 0L) out[length(out) - seq_len(pad) + 1L] <- charToRaw("=")
  out
}

# Characters outside the alphabet are skipped, as `binascii.a2b_base64()` does.
base64_decode <- function(x, error) {
  equals <- charToRaw("=")
  x <- x[x %in% c(base64_chars, equals)]
  # Data ends at the first padding that completes a group of four.
  is_pad <- x == equals
  if (any(is_pad)) {
    data_before <- cumsum(!is_pad)
    pads <- cumsum(is_pad)
    complete <- which(is_pad & data_before %% 4L >= 2L & data_before %% 4L + pads >= 4L)
    if (length(complete) > 0L) x <- x[seq_len(complete[[1L]])]
  }
  found_pads <- sum(x == equals)
  values <- match(x[x != equals], base64_chars) - 1L
  n <- length(values)
  left <- n %% 4L
  if (left == 1L) {
    error(sprintf(
      "Invalid base64-encoded string: number of data characters (%d) cannot be 1 more than a multiple of 4", n
    ))
  }
  if (left > 0L && left + found_pads < 4L) error("Incorrect padding")
  if (n == 0L) return(raw())
  groups <- matrix(c(values, integer((4L - left) %% 4L)), nrow = 4L)
  bytes <- rbind(
    groups[1L, ] * 4L + groups[2L, ] %/% 16L,
    (groups[2L, ] %% 16L) * 16L + groups[3L, ] %/% 4L,
    (groups[3L, ] %% 4L) * 64L + groups[4L, ]
  )
  as.raw(as.vector(bytes))[seq_len((n * 3L) %/% 4L)]
}

build_binascii_module <- function() {
  error_class <- py_class("Error", list(make_builtin_exc_class("ValueError")))
  fail <- function(msg) py_raise(error_class(msg))
  unhexlify <- function(hexstr) {
    digits <- strtoi(rawToChar(ascii_bytes(hexstr), multiple = TRUE), 16L)
    if (length(digits) %% 2L == 1L) fail("Odd-length string")
    if (anyNA(digits)) fail("Non-hexadecimal digit found")
    if (length(digits) == 0L) return(raw())
    pairs <- matrix(digits, nrow = 2L)
    as.raw(pairs[1L, ] * 16L + pairs[2L, ])
  }
  hexlify <- function(data) charToRaw(paste(format(need_bytes(data)), collapse = ""))
  make_mod_env(
    Error = error_class,
    hexlify = hexlify,
    b2a_hex = hexlify,
    unhexlify = unhexlify,
    a2b_hex = unhexlify,
    b2a_base64 = function(data, newline = TRUE) {
      c(base64_encode(need_bytes(data)), if (py_bool(newline)) charToRaw("\n"))
    },
    a2b_base64 = function(data) base64_decode(ascii_bytes(data), fail)
  )
}

build_base64_module <- function() {
  binascii <- py_stdlib("binascii")
  swap <- function(x, from, to) {
    at <- match(x, from)
    x[!is.na(at)] <- to[at[!is.na(at)]]
    x
  }
  standard <- charToRaw("+/")
  url_safe <- charToRaw("-_")
  encode <- function(s, altchars = NULL) {
    out <- base64_encode(need_bytes(s))
    if (is.null(altchars)) out else swap(out, standard, need_bytes(altchars))
  }
  decode <- function(s, altchars = NULL, validate = FALSE) {
    s <- ascii_bytes(s)
    if (!is.null(altchars)) s <- swap(s, ascii_bytes(altchars), standard)
    if (py_bool(validate) && !all(s %in% c(base64_chars, charToRaw("=")))) {
      py_raise(binascii$Error("Only base64 data is allowed"))
    }
    binascii$a2b_base64(s)
  }
  make_mod_env(
    b64encode = encode,
    b64decode = decode,
    standard_b64encode = function(s) encode(s),
    standard_b64decode = function(s) decode(s),
    urlsafe_b64encode = function(s) encode(s, url_safe),
    urlsafe_b64decode = function(s) decode(s, url_safe),
    b16encode = function(s) charToRaw(toupper(rawToChar(binascii$hexlify(s)))),
    b16decode = function(s, casefold = FALSE) {
      s <- ascii_bytes(s)
      if (!py_bool(casefold) && any(s %in% charToRaw("abcdef"))) py_raise(binascii$Error("Non-base16 digit found"))
      binascii$unhexlify(s)
    }
  )
}

# ---- textwrap ----------------------------------------------------------------

build_textwrap_module <- function() {
  split_lines <- function(text) py_collect(py_str_method(text, "splitlines")(TRUE))
  make_mod_env(
    dedent = function(text) {
      text <- data_of(text)
      if (!nzchar(text)) return("")
      lines <- strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1L]]
      blank <- grepl("^[ \t\r\f\v]*$", lines)
      lines[blank] <- ""
      margins <- regmatches(lines[!blank], regexpr("^[ \t]*", lines[!blank]))
      if (length(margins) == 0L) return(paste(lines, collapse = "\n"))
      margin <- margins[[1L]]
      while (!all(startsWith(margins, margin))) margin <- substr(margin, 1L, nchar(margin) - 1L)
      lines[!blank] <- substring(lines[!blank], nchar(margin) + 1L)
      paste(lines, collapse = "\n")
    },
    indent = function(text, prefix, predicate = NULL) {
      if (is.null(predicate)) predicate <- function(line) grepl("[^[:space:]]", line)
      lines <- vapply(split_lines(text), function(line) {
        if (py_bool(predicate(line))) paste0(prefix, line) else line
      }, character(1))
      paste(lines, collapse = "")
    }
  )
}

build_builtins_module <- function() {
  known <- py_builtin_names()
  do.call(make_mod_env, stats::setNames(lapply(known, py_builtin), known))
}

# Of `shutil`, only the terminal size, which help texts are wrapped to.
build_shutil_module <- function() {
  terminal_size <- make_namedtuple("terminal_size", c("columns", "lines"))
  from_environment <- function(name) {
    value <- suppressWarnings(as.integer(Sys.getenv(name)))
    if (!is.na(value) && value > 0L) value
  }
  make_mod_env(
    get_terminal_size = function(fallback = py_tuple(list(80L, 24L))) {
      columns <- from_environment("COLUMNS")
      lines <- from_environment("LINES")
      terminal_size(
        if (is.null(columns)) fallback$items[[1L]] else columns,
        if (is.null(lines)) fallback$items[[2L]] else lines
      )
    }
  )
}
