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
  py_raise("FileExistsError", 17L, "File exists", path)
}

need_path <- function(ok, path) {
  if (!ok) py_raise("FileNotFoundError", 2L, "No such file or directory", path)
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
    if (dir.exists(path)) py_raise("PermissionError", 13L, "Permission denied", path)
    removed <- suppressWarnings(file.remove(path))
    if (!removed) {
      # Windows keeps a file that is still open. It may no longer be in use.
      gc()
      removed <- suppressWarnings(file.remove(path))
    }
    done(removed, "remove file", path)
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
      if (!dir.exists(path)) py_raise("NotADirectoryError", 20L, "Not a directory", path)
      if (length(list.files(path, all.files = TRUE, no.. = TRUE)) > 0L) {
        raise_errno("ENOTEMPTY", "Directory not empty", path)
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
    modules = sys_modules(),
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
    getfilesystemencodeerrors = function() if (on_windows()) "surrogatepass" else "surrogateescape",
    get_int_max_str_digits = function() 0L,
    audit = function(event, ...) py_none(),
    path_importer_cache = py_dict(),
    path_hooks = py_list(),
    meta_path = py_list(),
    flags = record(
      "sys.flags",
      debug = 0L, inspect = 0L, interactive = 0L, optimize = 0L, dont_write_bytecode = 1L, no_user_site = 0L,
      no_site = 0L, ignore_environment = 0L, verbose = 0L, bytes_warning = 0L, quiet = 0L, hash_randomization = 0L,
      isolated = 0L, dev_mode = FALSE, utf8_mode = 1L, warn_default_encoding = 0L, safe_path = FALSE,
      int_max_str_digits = 0L
    ),
    dont_write_bytecode = TRUE,
    excepthook = function(exctype, value, traceback) {
      message(paste0(py_getattr(exctype, "__name__"), ": ", py_str(value)))
      py_none()
    },
    getrecursionlimit = function() 1000L,
    intern = function(string) string,
    exc_info = function() {
      exc <- active_exc$current
      if (is.null(exc)) return(py_tuple(list(NULL, NULL, NULL)))
      py_tuple(list(py_type(exc), py_exc_value(exc), NULL))
    },
    exception = function() if (is.null(active_exc$current)) py_none() else py_exc_value(active_exc$current)
  )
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

# R has one thread, so nobody can wake a waiting one. A wait with a time limit
# ends when that is over, and another wait is an error.
wait_for_nobody <- function(timeout) {
  if (is.null(timeout)) py_raise("RuntimeError", "waiting for another thread would never end in R")
  if (timeout > 0) Sys.sleep(timeout)
  FALSE
}

condition_class <- function() {
  lock_of <- function(self) get(".lock", envir = self, inherits = FALSE)
  pass_on <- function(name) {
    force(name)
    function(self, ...) py_getattr(lock_of(self), name)(...)
  }
  py_class("Condition", dict = list(
    `__init__` = function(self, lock = NULL) {
      assign(".lock", if (is.null(lock)) py_stdlib("threading")$RLock() else lock, envir = self)
      py_none()
    },
    acquire = pass_on("acquire"),
    release = pass_on("release"),
    `__enter__` = pass_on("__enter__"),
    `__exit__` = pass_on("__exit__"),
    wait = function(self, timeout = NULL) {
      if (!py_getattr(lock_of(self), "locked")()) py_raise("RuntimeError", "cannot wait on un-acquired lock")
      wait_for_nobody(timeout)
    },
    wait_for = function(self, predicate, timeout = NULL) {
      result <- predicate()
      if (!py_bool(result)) {
        wait_for_nobody(timeout)
        result <- predicate()
      }
      result
    },
    notify = function(self, n = 1L) {
      if (!py_getattr(lock_of(self), "locked")()) py_raise("RuntimeError", "cannot notify on un-acquired lock")
      py_none()
    },
    notify_all = function(self) py_getattr(self, "notify")()
  ))
}

event_class <- function() {
  py_class("Event", dict = list(
    `__init__` = function(self) {
      assign(".flag", FALSE, envir = self)
      py_none()
    },
    is_set = function(self) get(".flag", envir = self),
    set = function(self) {
      assign(".flag", TRUE, envir = self)
      py_none()
    },
    clear = function(self) {
      assign(".flag", FALSE, envir = self)
      py_none()
    },
    wait = function(self, timeout = NULL) get(".flag", envir = self) || wait_for_nobody(timeout)
  ))
}

semaphore_class <- function(name, bounded) {
  count <- function(self) get(".count", envir = self)
  acquire <- function(self, blocking = TRUE, timeout = NULL) {
    if (count(self) == 0L) {
      if (!py_bool(blocking)) return(FALSE)
      return(wait_for_nobody(timeout))
    }
    assign(".count", count(self) - 1L, envir = self)
    TRUE
  }
  release <- function(self, n = 1L) {
    if (bounded && count(self) + n > get(".limit", envir = self)) {
      py_raise("ValueError", "Semaphore released too many times")
    }
    assign(".count", count(self) + n, envir = self)
    py_none()
  }
  py_class(name, dict = list(
    `__init__` = function(self, value = 1L) {
      if (value < 0L) py_raise("ValueError", "semaphore initial value must be >= 0")
      assign(".count", value, envir = self)
      assign(".limit", value, envir = self)
      py_none()
    },
    acquire = acquire,
    release = release,
    `__enter__` = acquire,
    `__exit__` = function(self, ...) release(self)
  ))
}

build_threading_module <- function() {
  # Threads can be made and described, but not started.
  thread_class <- py_class("Thread", dict = list(
    `__init__` = function(self, group = NULL, target = NULL, name = NULL, args = py_tuple(), kwargs = NULL, daemon = NULL) {
      py_setattr(self, "name", if (is.null(name)) "Thread-1" else name)
      py_setattr(self, "daemon", !is.null(daemon) && py_bool(daemon))
      py_setattr(self, "ident", NULL)
      for (part in c("target", "args", "kwargs")) assign(paste0("_", part), get(part), envir = .subset2(self, "__dict__"))
      py_none()
    },
    run = function(self) {
      attrs <- .subset2(self, "__dict__")
      target <- get0("_target", envir = attrs)
      if (!is.null(target)) py_call(target, py_collect(get0("_args", envir = attrs)))
      py_none()
    },
    start = function(self) refuse_unsupported("Thread.start(), as R runs one thread,"),
    join = function(self, timeout = NULL) py_raise("RuntimeError", "cannot join thread before it is started"),
    is_alive = function(self) !is.null(py_getattr(self, "ident")),
    getName = function(self) py_getattr(self, "name")
  ))
  main <- thread_class(name = "MainThread")
  py_setattr(main, "ident", Sys.getpid())
  make_mod_env(
    Lock = lock_class("lock", FALSE),
    RLock = lock_class("RLock", TRUE),
    local = py_class("local"),
    get_ident = function() Sys.getpid(),
    Condition = condition_class(),
    Event = event_class(),
    Semaphore = semaphore_class("Semaphore", FALSE),
    BoundedSemaphore = semaphore_class("BoundedSemaphore", TRUE),
    Thread = thread_class,
    Timer = unsupported_name("'threading.Timer'"),
    current_thread = function() main,
    main_thread = function() main,
    active_count = function() 1L,
    enumerate = function() py_list(list(main)),
    TIMEOUT_MAX = 4294967
  )
}

build_thread_module <- function() {
  threading <- py_stdlib("threading")
  make_mod_env(allocate_lock = threading$Lock, RLock = threading$RLock, get_ident = threading$get_ident)
}

# ---- base64 and binascii -----------------------------------------------------

base64_chars <- charToRaw("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

need_bytes <- function(x) {
  need_bytes_like(x)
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
    a2b_base64 = function(data, strict_mode = FALSE) base64_decode(ascii_bytes(data), fail),
    crc32 = function(data, value = 0L) checksum(data, value, FALSE)
  )
}

build_builtins_module <- function() {
  known <- py_builtin_names()
  do.call(make_mod_env, stats::setNames(lapply(known, py_builtin), known))
}
