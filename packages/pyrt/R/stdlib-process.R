# Pipes and programs: `os.pipe()`, and what `subprocess` is built on.
#
# The C functions never wait. The functions here do, in short steps, so that the
# user can interrupt R and other threads of Python code get their turn.

# Stops for an error code of a C function.
check_errno <- function(result, path = NULL) {
  code <- if (is.double(result) && length(result) == 1L && result < 0) -as.integer(result)
  if (is.null(code)) return(result)
  raise_os_error(os_error_type(code), code, py_str(errno_text(code)), path)
}

errno_text <- function(code) {
  known <- c(
    ENOENT = "No such file or directory", EACCES = "Permission denied", EPERM = "Operation not permitted",
    ENOTDIR = "Not a directory", ENOEXEC = "Exec format error", EPIPE = "Broken pipe", EBADF = "Bad file descriptor",
    ENOMEM = "Cannot allocate memory", EINVAL = "Invalid argument", E2BIG = "Argument list too long",
    EMFILE = "Too many open files", ESRCH = "No such process", ESPIPE = "Illegal seek", ELOOP = "Too many levels of symbolic links"
  )
  hit <- match(code, errno_table()[names(known)])
  if (is.na(hit)) sprintf("error %d", code) else known[[hit]]
}

# Waits a short time, or lets another thread run, for whose work this one may
# wait. Not while a lock is held, as that thread may need it.
let_others_run <- function(milliseconds) {
  if (threads$held == 0L && !is.null(i <- next_thread())) run_thread(i) else .Call(ffi_pause, milliseconds)
}

# Repeats `step()` until it has a result. The pauses grow to 10 ms.
wait_until_done <- function(step) {
  pause <- 1L
  while (is.null(result <- step())) {
    let_others_run(pause)
    pause <- min(pause * 2L, 10L)
  }
  result
}

# ---- Pipes -------------------------------------------------------------------

pipe_read_once <- function(pipe, count) {
  check_errno(wait_until_done(function() .Call(ffi_pipe_read, pipe, count)))
}

pipe_write_all <- function(pipe, bytes) {
  sent <- 0
  while (sent < length(bytes)) {
    sent <- sent + check_errno(wait_until_done(function() .Call(ffi_pipe_write, pipe, bytes, sent)))
  }
  length(bytes)
}

# One end of a pipe as a stream, see `raw_stream()`.
pipe_state <- function(pipe, mode, closes = TRUE) {
  no_position <- function(...) raise_errno("ESPIPE", "Illegal seek")
  yes <- function(value) function() value
  st <- raw_stream(list2env(list(
    seek = no_position, tell = no_position, truncate = no_position, flush = py_none,
    readable = yes(mode == "rb"), writable = yes(mode == "wb"), seekable = yes(FALSE),
    fileno = function() new_descriptor(st),
    close = function() if (closes) .Call(ffi_pipe_close, pipe)
  ), parent = emptyenv()))
  st$pipe <- pipe
  st$mode <- mode
  st
}

os_pipe <- function() {
  ends <- check_errno(.Call(ffi_pipe_open))
  py_tuple(list(new_descriptor(pipe_state(ends[[1L]], "rb")), new_descriptor(pipe_state(ends[[2L]], "wb"))))
}

# ---- Programs ----------------------------------------------------------------

# What a program gets as standard stream `which`. `fd` is a descriptor, -1 for
# the stream of R and -3 for the null device.
program_stream <- function(fd, which) {
  if (fd == -1L) return(NULL)
  if (fd == -3L || fd %in% 0:2) return(fd)
  st <- descriptor_state(fd)
  if (!is.null(st$pipe)) return(st$pipe)
  if (is.null(st$path)) raise_errno("EBADF", "Bad file descriptor")
  list(path = normalizePath(st$path, mustWork = FALSE), writes = which > 1L, appends = grepl("a", st$mode), at = as.double(st$pos))
}

program_start <- function(program, command, folder, env, streams, show, flags, session, group, umask) {
  as_items <- function(x) {
    items <- lapply(py_collect(x), data_of)
    if (on_windows()) vapply(items, identity, character(1)) else items
  }
  text_or_null <- function(x) if (!is.null(x)) enc2utf8(data_of(x))
  fds <- as.integer(vapply(py_collect(streams), index_value, integer(1)))
  given <- lapply(1:3, function(i) program_stream(fds[[i]], i))
  # Two streams with one position in the file.
  if (is.list(given[[3L]]) && fds[[3L]] == fds[[2L]]) given[[3L]] <- -2L
  result <- .Call(ffi_program_start, list(
    program = if (on_windows()) text_or_null(program) else as_items(program),
    command = if (on_windows()) text_or_null(command) else as_items(command),
    folder = if (on_windows() || is.null(folder)) text_or_null(folder) else list(data_of(folder)),
    env = if (!is.null(env)) as_items(env),
    streams = if (any(fds != -1L)) given,
    show = show, flags = as.double(index_value(flags)), session = py_bool(session), group = as.integer(index_value(group)),
    umask = as.integer(index_value(umask))
  ))
  if (is.double(result[[1L]])) {
    code <- -as.integer(result[[1L]])
    if (on_windows()) raise_os_error(os_error_type(code), code, result[[2L]])
    return(py_tuple(list(NULL, code, errno_text(code), result[[2L]])))
  }
  files <- lapply(1:3, function(i) if (is.list(given[[i]])) descriptor_state(fds[[i]]))
  handle <- list2env(list(pointer = result[[1L]], files = files, starts = lapply(files, function(st) st$pos)), parent = emptyenv())
  py_tuple(list(handle, as_py_int(result[[2L]])))
}

# The exit code, or `None` while the program runs.
program_poll <- function(handle, milliseconds = 0L) {
  code <- .Call(ffi_program_poll, handle$pointer, milliseconds)
  if (is.null(code)) return(NULL)
  if (!is.null(handle$files)) follow_program(handle)
  as_py_int(code)
}

# A program that reads or writes a file of the caller moves its position.
follow_program <- function(handle) {
  ends <- .Call(ffi_program_positions, handle$pointer)
  for (i in 1:3) {
    st <- handle$files[[i]]
    if (is.null(st) || st$closed || ends[[i]] < 0 || !identical(st$pos, handle$starts[[i]])) next
    drop_buffer(st)
    st$pos <- if (grepl("a", st$mode)) st$store$size() else ends[[i]]
  }
  handle$files <- NULL
}

build_process_module <- function() {
  module_from_list(list(
    start = program_start,
    poll = program_poll,
    signal = function(handle, number) {
      check_errno(.Call(ffi_program_signal, handle$pointer, as.integer(index_value(number))))
      py_none()
    },
    # Like `os.read()` and `os.write()`, but `None` instead of waiting.
    read = function(fd) {
      st <- descriptor_state(fd)
      if (buffered(st) > 0) return(take_bytes(st, buffered(st)))
      check_errno(.Call(ffi_pipe_read, st$pipe, io_chunk))
    },
    write = function(fd, data, offset) {
      done <- check_errno(.Call(ffi_pipe_write, descriptor_state(fd)$pipe, need_bytes_like(data), as.double(offset)))
      if (is.null(done)) NULL else as.integer(done)
    },
    pause = function(milliseconds) {
      let_others_run(milliseconds)
      py_none()
    }
  ))
}
