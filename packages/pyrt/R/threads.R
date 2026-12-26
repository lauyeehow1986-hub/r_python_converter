# `_thread`: threads that take turns.
#
# R code runs in one thread. A thread that has been started waits until the code
# that runs has to wait itself, such as in `join()`, `Event.wait()`, `Queue.get()`
# or the result of a future, and then it runs to its end. Python allows this order.
# A thread that has to wait lets the next one run on top of it.

threads <- new.env(parent = emptyenv())
threads$pending <- list()
threads$current <- NULL
threads$started <- 0L
threads$held <- 0L
threads$locals <- list()
threads$callback <- FALSE
# What the code below the running thread waits for, and since when that is there.
threads$waits <- list()
threads$ready_since <- NULL

thread_ident <- function() if (is.null(threads$current)) Sys.getpid() else threads$current

# The thread to run next: daemons have to wait, since many of them never end.
next_thread <- function(needed = NULL, daemons = TRUE) {
  for (i in seq_along(threads$pending)) {
    thread <- threads$pending[[i]]
    if (!thread$daemon || identical(thread$ident, needed)) return(i)
  }
  if (daemons && length(threads$pending) > 0L) 1L
}

run_thread <- function(i) {
  thread <- threads$pending[[i]]
  threads$pending[[i]] <- NULL
  outer <- threads$current
  threads$current <- thread$ident
  data <- swap_thread_data()
  on.exit({
    threads$current <- outer
    restore_thread_data(data)
    thread$done()
  })
  active <- active_exc$current
  on.exit(active_exc$current <- active, add = TRUE)
  py_callable(thread$run)()
  invisible()
}

# Runs other threads until `ready()` is true or none is left.
run_threads_until <- function(ready, needed = NULL) {
  outer <- threads$waits
  threads$waits <- c(outer, list(ready))
  on.exit({
    threads$waits <- outer
    threads$ready_since <- NULL
  })
  while (!is.null(i <- next_thread(needed))) {
    run_thread(i)
    if (ready()) return(TRUE)
  }
  FALSE
}

# A thread that waits for the network while the code below it could go on may wait
# for that code, which cannot run before this thread ends.
check_thread_turn <- function(limit = getOption("pyrt.thread_limit", 30)) {
  if (!any(vapply(threads$waits, function(ready) isTRUE(ready()), logical(1)))) {
    threads$ready_since <- NULL
    return(invisible())
  }
  now <- proc.time()[["elapsed"]]
  if (is.null(threads$ready_since)) threads$ready_since <- now
  if (now - threads$ready_since >= limit) {
    threads$ready_since <- NULL
    py_raise("RuntimeError", paste(
      "this thread waits for code that cannot run before the thread ends",
      "(pyrt runs one thread at a time, each to its end)"
    ))
  }
}

# Waits until `poll(seconds)` is true, for at most `timeout` seconds (negative: no
# limit), and lets other threads run.
wait_for_network <- function(poll, timeout) {
  if (timeout == 0 || (length(threads$pending) == 0L && length(threads$waits) == 0L)) return(invisible())
  start <- proc.time()[["elapsed"]]
  ready <- function() poll(0)
  if (ready() || run_threads_until(ready)) {
    threads$ready_since <- NULL
    return(invisible())
  }
  while (length(threads$waits) > 0L) {
    check_thread_turn()
    left <- if (timeout < 0) 0.1 else min(0.1, timeout - (proc.time()[["elapsed"]] - start))
    if (left <= 0) return(invisible())
    if (poll(left)) {
      threads$ready_since <- NULL
      return(invisible())
    }
  }
}

# Runs other threads until `ready()` is true or `timeout` seconds are over.
wait_for_threads <- function(ready, timeout = NULL, needed = NULL) {
  if (ready()) return(TRUE)
  start <- proc.time()[["elapsed"]]
  if (run_threads_until(ready, needed)) return(TRUE)
  if (is.null(timeout)) {
    py_raise("RuntimeError", "this wait would never end, as no other thread can run (pyrt runs one thread at a time)")
  }
  left <- timeout - (proc.time()[["elapsed"]] - start)
  if (left > 0) Sys.sleep(left)
  ready()
}

# Runs the threads that Python would not end without.
finish_threads <- function() {
  while (!is.null(i <- next_thread(daemons = FALSE))) run_thread(i)
  py_none()
}

# `time.sleep()` lets others run, unless one of them may need what this one holds.
sleep_with_threads <- function(secs) {
  start <- proc.time()[["elapsed"]]
  if (is.null(threads$current) && threads$held == 0L && length(threads$pending) > 0L) finish_threads()
  left <- secs - (proc.time()[["elapsed"]] - start)
  if (left > 0) Sys.sleep(left)
}

# A thread that nobody waits for runs when the R expression that started it is done.
finish_threads_later <- function() {
  if (threads$callback) return()
  threads$callback <- TRUE
  addTaskCallback(function(...) {
    threads$callback <- FALSE
    finish_threads()
    FALSE
  }, name = "pyrt_threads")
}

start_thread <- function(run, ident, daemon, done) {
  threads$pending[[length(threads$pending) + 1L]] <- list(run = run, ident = ident, daemon = daemon, done = done)
  if (!daemon) finish_threads_later()
}

new_thread_ident <- function() {
  threads$started <- threads$started + 1L
  Sys.getpid() + threads$started
}

# ---- Thread-local data ---------------------------------------------------------

# Every thread has its own attributes of a `threading.local` object. The object
# has those of the thread that runs.
thread_attributes <- function(self) {
  attrs <- .subset2(self, "__dict__")
  mget(rev(ls(attrs, all.names = TRUE, sorted = FALSE)), envir = attrs)
}

set_thread_attributes <- function(self, values) {
  attrs <- .subset2(self, "__dict__")
  rm(list = ls(attrs, all.names = TRUE), envir = attrs)
  for (name in names(values)) assign(name, values[[name]], envir = attrs)
}

swap_thread_data <- function() {
  alive <- Filter(function(weak) !is.null(weak_key(weak)), threads$locals)
  threads$locals <- alive
  lapply(alive, function(weak) {
    self <- weak_key(weak)
    values <- thread_attributes(self)
    set_thread_attributes(self, list())
    init <- .subset2(self, ".local_init")
    if (!is.null(init)) init(self)
    list(self = self, values = values)
  })
}

restore_thread_data <- function(data) {
  known <- lapply(data, `[[`, "self")
  for (item in data) set_thread_attributes(item$self, item$values)
  # The code before this thread has not used the objects that the thread made.
  for (weak in threads$locals) {
    self <- weak_key(weak)
    if (is.null(self) || any(vapply(known, identical, logical(1), self))) next
    set_thread_attributes(self, list())
    init <- .subset2(self, ".local_init")
    if (!is.null(init)) init(self)
  }
}

thread_local_class <- function() {
  cls <- NULL
  cls <- py_class("_local", list(), list(
    `__new__` = function(.cls, ...) {
      self <- new_instance(unwrap_cls(.cls))
      own <- py_getattr(.cls, "__init__")
      init <- NULL
      if (identical(own, py_getattr(cls, "__init__"))) {
        if (...length() > 0L) py_raise("TypeError", "Initialization arguments are not supported")
      } else {
        args <- list(...)
        init <- function(self) do.call(own, c(list(self), args), quote = TRUE)
      }
      assign(".local_init", init, envir = self)
      threads$locals[[length(threads$locals) + 1L]] <- .Call(ffi_weakref_new, self, NULL)
      self
    },
    `__init__` = function(self, ...) py_none()
  ))
  cls
}

# ---- Locks ---------------------------------------------------------------------

lock_timeout <- function(blocking, timeout) {
  if (!py_bool(blocking)) {
    if (timeout != -1) py_raise("ValueError", "can't specify a timeout for a non-blocking call")
    return(0)
  }
  if (timeout < 0 && timeout != -1) py_raise("ValueError", "timeout value must be a non-negative number")
  if (timeout == -1) NULL else timeout
}

lock_class <- function(name, reentrant) {
  held <- function(self) get(".held", envir = self, inherits = FALSE)
  is_owned <- function(self) held(self) > 0L && identical(get(".owner", envir = self), thread_ident())
  hold <- function(self, count) {
    threads$held <- threads$held + (count > 0L) - (held(self) > 0L)
    assign(".held", count, envir = self)
    assign(".owner", thread_ident(), envir = self)
  }
  acquire <- function(self, blocking = TRUE, timeout = -1) {
    timeout <- lock_timeout(blocking, timeout)
    if (reentrant && is_owned(self)) {
      hold(self, held(self) + 1L)
      return(TRUE)
    }
    if (held(self) > 0L) {
      if (identical(timeout, 0)) return(FALSE)
      if (!wait_for_threads(function() held(self) == 0L, timeout)) return(FALSE)
    }
    hold(self, 1L)
    TRUE
  }
  release <- function(self) {
    if (if (reentrant) !is_owned(self) else held(self) == 0L) {
      py_raise("RuntimeError", if (reentrant) "cannot release un-acquired lock" else "release unlocked lock")
    }
    hold(self, held(self) - 1L)
    py_none()
  }
  describe <- function(self) {
    state <- if (held(self) > 0L) "locked" else "unlocked"
    if (!reentrant) return(sprintf("<%s _thread.lock object at %s>", state, object_address(self)))
    owner <- if (held(self) > 0L) get(".owner", envir = self) else 0L
    sprintf("<%s _thread.RLock object owner=%d count=%d at %s>", state, owner, held(self), object_address(self))
  }
  methods <- list(
    `__init__` = function(self) {
      assign(".held", 0L, envir = self)
      assign(".owner", NULL, envir = self)
      py_none()
    },
    acquire = acquire,
    release = release,
    locked = function(self) held(self) > 0L,
    `__enter__` = function(self) acquire(self),
    `__exit__` = function(self, ...) release(self),
    `__repr__` = describe
  )
  if (reentrant) {
    methods <- c(methods, list(
      `_is_owned` = is_owned,
      `_recursion_count` = function(self) if (is_owned(self)) held(self) else 0L,
      `_release_save` = function(self) {
        if (held(self) == 0L) py_raise("RuntimeError", "cannot release un-acquired lock")
        saved <- py_tuple(list(held(self), get(".owner", envir = self)))
        hold(self, 0L)
        saved
      },
      `_acquire_restore` = function(self, state) {
        if (held(self) > 0L) wait_for_threads(function() held(self) == 0L)
        hold(self, py_getitem(state, 0L))
        assign(".owner", py_getitem(state, 1L), envir = self)
        py_none()
      }
    ))
  }
  py_class(name, dict = methods)
}

# ---- The module ----------------------------------------------------------------

thread_handle_class <- function() {
  py_class("_ThreadHandle", dict = list(
    `__init__` = function(self) {
      assign(".done", FALSE, envir = self)
      py_setattr(self, "ident", 0L)
      py_none()
    },
    is_done = function(self) get(".done", envir = self),
    `_set_done` = function(self) {
      assign(".done", TRUE, envir = self)
      py_none()
    },
    join = function(self, timeout = NULL) {
      wait_for_threads(function() get(".done", envir = self), timeout, py_getattr(self, "ident"))
      py_none()
    }
  ))
}

build_thread_module <- function() {
  lock <- lock_class("lock", FALSE)
  handle_class <- thread_handle_class()
  start <- function(fn, handle = NULL, daemon = TRUE) {
    if (is.null(handle)) handle <- handle_class()
    ident <- new_thread_ident()
    py_setattr(handle, "ident", ident)
    start_thread(fn, ident, py_bool(daemon), function() py_method(handle, "_set_done")())
    handle
  }
  make_mod_env(
    LockType = lock,
    lock = lock,
    allocate_lock = lock,
    allocate = lock,
    RLock = lock_class("RLock", TRUE),
    error = py_builtin("RuntimeError"),
    TIMEOUT_MAX = 4294967,
    get_ident = thread_ident,
    get_native_id = thread_ident,
    start_joinable_thread = start,
    start_new_thread = function(fn, args, kwargs = NULL) {
      handle <- start(function() {
        tryCatch(
          py_call(fn, py_collect(args), kwargs),
          pyrt_SystemExit = function(e) NULL,
          error = function(e) message("Exception ignored in thread started by: ", conditionMessage(e))
        )
      })
      py_getattr(handle, "ident")
    },
    `_ThreadHandle` = handle_class,
    `_make_thread_handle` = function(ident) {
      handle <- handle_class()
      py_setattr(handle, "ident", ident)
      handle
    },
    `_local` = thread_local_class(),
    `_get_main_thread_ident` = function() Sys.getpid(),
    `_is_main_interpreter` = function() TRUE,
    `_count` = function() length(threads$pending),
    daemon_threads_allowed = function() TRUE,
    `_shutdown` = finish_threads,
    interrupt_main = function(signum = 2L) py_raise("KeyboardInterrupt"),
    stack_size = function(size = 0L) 0L,
    # Waits for `ready()`, for the event loop of `asyncio`.
    `_wait_for` = function(ready, timeout = NULL) wait_for_threads(function() py_bool(ready()), timeout)
  )
}
