# The parts of `os` that work on open files and on the file system, and `errno`.

# ---- Error codes -------------------------------------------------------------

errno_table <- function() {
  if (is.null(stdlib_cache$.errno)) stdlib_cache$.errno <- .Call(ffi_errno_constants)
  stdlib_cache$.errno
}

errno_code <- function(name) errno_table()[[name]]

# Classes that `OSError(code, text)` stands for.
os_error_types <- c(
  ENOENT = "FileNotFoundError", EACCES = "PermissionError", EPERM = "PermissionError", EEXIST = "FileExistsError",
  ENOTDIR = "NotADirectoryError", EISDIR = "IsADirectoryError", EPIPE = "BrokenPipeError",
  ECONNREFUSED = "ConnectionRefusedError", ECONNRESET = "ConnectionResetError",
  ECONNABORTED = "ConnectionAbortedError", EAGAIN = "BlockingIOError", EWOULDBLOCK = "BlockingIOError",
  EALREADY = "BlockingIOError", EINPROGRESS = "BlockingIOError", ESRCH = "ProcessLookupError",
  ECHILD = "ChildProcessError", EINTR = "InterruptedError", ETIMEDOUT = "TimeoutError"
)

os_error_type <- function(code) {
  if (!is.numeric(code) || length(code) != 1L) return("OSError")
  table <- errno_table()
  hit <- match(as.integer(code), table[names(os_error_types)])
  if (is.na(hit)) "OSError" else os_error_types[[hit]]
}

raise_errno <- function(name, text, path = NULL) {
  code <- errno_code(name)
  raise_os_error(os_error_type(code), code, text, path)
}

build_errno_module <- function() {
  table <- errno_table()
  names_of <- py_dict()
  # Windows has two codes for some errors. Python knows the other ones as `WSA...`.
  for (name in names(table)) {
    if (!py_in(table[[name]], names_of)) names_of$set(table[[name]], name)
  }
  module_from_list(c(as.list(table), list(errorcode = names_of)))
}

# ---- File descriptors --------------------------------------------------------

# R has no file descriptors. These numbers stand for files that pyrt has open.
open_descriptors <- new.env(parent = emptyenv())

new_descriptor <- function(st) {
  if (!is.null(st$fd)) return(st$fd)
  fd <- 3L
  while (exists(as.character(fd), envir = open_descriptors, inherits = FALSE)) fd <- fd + 1L
  assign(as.character(fd), st, envir = open_descriptors)
  st$fd <- fd
  fd
}

forget_descriptor <- function(st) {
  if (is.null(st$fd)) return(invisible())
  key <- as.character(st$fd)
  if (exists(key, envir = open_descriptors, inherits = FALSE)) rm(list = key, envir = open_descriptors)
  st$fd <- NULL
}

descriptor_state <- function(fd) {
  st <- get0(as.character(index_value(fd)), envir = open_descriptors, inherits = FALSE)
  if (is.null(st)) raise_errno("EBADF", "Bad file descriptor")
  st
}

open_flags <- function() {
  flags <- if (on_windows()) {
    list(
      O_RDONLY = 0L, O_WRONLY = 1L, O_RDWR = 2L, O_APPEND = 8L, O_CREAT = 256L, O_TRUNC = 512L, O_EXCL = 1024L,
      O_TEXT = 16384L, O_BINARY = 32768L, O_NOINHERIT = 128L, O_TEMPORARY = 64L, O_SHORT_LIVED = 4096L
    )
  } else if (Sys.info()[["sysname"]] == "Darwin") {
    list(
      O_RDONLY = 0L, O_WRONLY = 1L, O_RDWR = 2L, O_APPEND = 8L, O_CREAT = 512L, O_TRUNC = 1024L, O_EXCL = 2048L,
      O_NONBLOCK = 4L, O_NOFOLLOW = 256L, O_CLOEXEC = 16777216L
    )
  } else {
    list(
      O_RDONLY = 0L, O_WRONLY = 1L, O_RDWR = 2L, O_CREAT = 64L, O_EXCL = 128L, O_TRUNC = 512L, O_APPEND = 1024L,
      O_NONBLOCK = 2048L, O_NOFOLLOW = 131072L, O_CLOEXEC = 524288L
    )
  }
  flags
}

os_open <- function(path, flags, mode = 511L, dir_fd = NULL) {
  if (!is.null(dir_fd)) refuse_unsupported("os.open() with 'dir_fd'")
  name <- fs_path(path)
  path <- native_text(name)
  flags <- as.integer(index_value(flags))
  known <- open_flags()
  has <- function(flag) !is.null(known[[flag]]) && bitwAnd(flags, known[[flag]]) != 0L
  exists <- file.exists(path)
  if (exists && has("O_CREAT") && has("O_EXCL")) os_error_exists(name)
  if (!exists && !has("O_CREAT")) need_path(FALSE, name)
  if (has("O_NOFOLLOW") && exists_as_link(path)) raise_errno("ELOOP", "Too many levels of symbolic links", name)
  access <- bitwAnd(flags, 3L)
  if (!exists && access == 0L) close(open_connection(path, "w"))
  kind <- if (has("O_APPEND")) {
    "a+"
  } else if (has("O_TRUNC") || (!exists && access != 0L)) {
    "w+"
  } else if (access == 0L) {
    "r"
  } else {
    "r+"
  }
  store <- file_store(path, kind)
  if (!exists && !on_windows()) Sys.chmod(path, as.octmode(as.integer(index_value(mode))))
  st <- binary_state(store, name, c("rb", "wb", "rb+")[[access + 1L]])
  st$path <- path
  st$temporary <- has("O_TEMPORARY")
  new_descriptor(st)
}

# The state of `open(fd)`, which goes on where the descriptor is.
state_of_descriptor <- function(fd, mode, closefd) {
  st <- descriptor_state(fd)
  if (py_bool(closefd)) {
    st$mode <- mode
    return(st)
  }
  if (!is.null(st$pipe)) return(pipe_state(st$pipe, mode, closes = FALSE))
  store <- st$store
  store["close"] <- list(function() NULL)
  out <- binary_state(store, st$name, mode, pos = st$pos)
  out$path <- st$path
  out
}

descriptor_functions <- function() {
  c(open_flags(), list(
    SEEK_SET = 0L, SEEK_CUR = 1L, SEEK_END = 2L,
    open = os_open,
    pipe = os_pipe,
    close = function(fd) {
      st <- descriptor_state(fd)
      forget_descriptor(st)
      close_state(st)
    },
    read = function(fd, n) {
      st <- descriptor_state(fd)
      if (!can_read(st)) raise_errno("EBADF", "Bad file descriptor")
      n <- as.double(index_value(n))
      # A pipe gives what is there, instead of waiting for all of it.
      if (!is.null(st$pipe) && n > 0) {
        fill_buffer(st, 1)
        n <- min(n, buffered(st))
      }
      binary_read(st, n)
    },
    write = function(fd, data) {
      st <- descriptor_state(fd)
      if (!can_write(st)) raise_errno("EBADF", "Bad file descriptor")
      binary_write(st, need_bytes_like(data))
    },
    lseek = function(fd, position, whence) {
      binary_seek(descriptor_state(fd), as.double(index_value(position)), as.integer(index_value(whence)))
    },
    fsync = function(fd) {
      descriptor_state(fd)
      py_none()
    },
    ftruncate = function(fd, length) {
      binary_truncate(descriptor_state(fd), length)
      py_none()
    },
    fdopen = function(fd, mode = "r", buffering = -1L, encoding = NULL, ...) {
      if (!is_int_like(data_of(fd))) py_raise("TypeError", sprintf("invalid fd type (%s, expected integer)", type_label(fd)))
      py_builtin_open(fd, mode, buffering, encoding, ...)
    },
    fstat = function(fd) stat_result(descriptor_state(fd)$path),
    isatty = function(fd) FALSE
  ))
}

# ---- Attributes of files -----------------------------------------------------

# A path as R text.
native_text <- function(path) {
  path <- data_of(fs_path(path))
  if (is.raw(path)) path <- bytes_decode(path, "utf-8", "strict")
  if (has_nul(path)) py_raise("ValueError", "embedded null character")
  path
}

exists_as_link <- function(path) {
  link <- suppressWarnings(Sys.readlink(path))
  !is.na(link) && nzchar(link)
}

# A tuple whose entries have names, and which has more attributes than entries.
record_class <- function(name, module, fields, extra = character()) {
  tuple <- py_builtin("tuple")
  short <- sub("^.*\\.", "", name)
  cls <- py_class(name, list(tuple), list(
    `__new__` = function(cls, sequence, dict = NULL) {
      values <- py_collect(sequence)
      n <- length(values)
      least <- length(fields)
      if (n < least) {
        py_raise("TypeError", sprintf("%s.%s() takes an at least %d-sequence (%d-sequence given)", module, short, least, n))
      }
      most <- least + length(extra)
      if (n > most) {
        py_raise("TypeError", sprintf("%s.%s() takes an at most %d-sequence (%d-sequence given)", module, short, most, n))
      }
      self <- py_getattr(tuple, "__new__")(cls, py_tuple(values[seq_len(least)]))
      attrs <- .subset2(self, "__dict__")
      for (i in seq_len(n)) assign(paste0(".", c(fields, extra)[[i]]), list(values[[i]]), envir = attrs)
      self
    },
    `__repr__` = function(self) {
      shown <- vapply(data_of(self)$items, py_repr, character(1))
      sprintf("%s.%s(%s)", module, short, paste0(fields, "=", shown, collapse = ", "))
    }
  ))
  env <- unwrap_cls(cls)
  assign("module", module, envir = env)
  for (field in c(fields, extra)) {
    local({
      key <- paste0(".", field)
      py_setattr(cls, field, py_property(function(self) get0(key, envir = .subset2(self, "__dict__"), ifnotfound = list(NULL))[[1L]]))
    })
  }
  cls
}

stat_class <- function() {
  if (is.null(stdlib_cache$.stat_class)) {
    stdlib_cache$.stat_class <- record_class(
      "stat_result", "os",
      c("st_mode", "st_ino", "st_dev", "st_nlink", "st_uid", "st_gid", "st_size", "st_atime", "st_mtime", "st_ctime"),
      c("st_atime_ns", "st_mtime_ns", "st_ctime_ns")
    )
  }
  stdlib_cache$.stat_class
}

stat_result <- function(path, follow = TRUE, name = path) {
  # Windows has no name with a separator at the end.
  plain <- if (nchar(path) > 3L) sub("[/\\\\]+$", "", path) else path
  if (!nzchar(plain) && nzchar(path)) plain <- "/"
  found <- .Call(ffi_stat, enc2utf8(plain), follow)
  if (is.integer(found)) {
    if (found == errno_code("EACCES")) raise_errno("EACCES", "Permission denied", name)
    if (found == errno_code("ENOTDIR")) raise_errno("ENOTDIR", "Not a directory", name)
    if (found == errno_code("ELOOP")) raise_errno("ELOOP", "Too many levels of symbolic links", name)
    need_path(FALSE, name)
  }
  numbers <- lapply(found[[1L]], py_int)
  ids <- lapply(found[[2L]], function(x) py_int(gmp::as.bigz(x)))
  seconds <- found[[3L]][1:3]
  fractions <- found[[3L]][4:6]
  self <- stat_class()(py_list(c(
    numbers[1L], ids, numbers[2:5], lapply(seconds, py_int),
    lapply(1:3, function(i) py_int(gmp::as.bigz(seconds[[i]]) * 1000000000L + gmp::as.bigz(fractions[[i]])))
  )))
  # The attributes have fractions, the entries of the tuple do not.
  attrs <- .subset2(self, "__dict__")
  for (i in 1:3) assign(c(".st_atime", ".st_mtime", ".st_ctime")[[i]], list(seconds[[i]] + 1e-9 * fractions[[i]]), envir = attrs)
  self
}

stat_path <- function(path, follow = TRUE) {
  if (is_int_like(data_of(path))) return(stat_result(descriptor_state(path)$path))
  stat_result(native_text(path), follow, fs_path(path))
}

dir_entry_class <- function() {
  if (!is.null(stdlib_cache$.dir_entry)) return(stdlib_cache$.dir_entry)
  field <- function(self, name) get(name, envir = .subset2(self, "__dict__"), inherits = FALSE)
  path_of <- function(self) native_text(field(self, "path"))
  is_kind <- function(kind) {
    force(kind)
    function(self, follow_symlinks = TRUE) {
      path <- path_of(self)
      if (!py_bool(follow_symlinks) && exists_as_link(path)) return(FALSE)
      dir.exists(path) == (kind == "dir") && file.exists(path)
    }
  }
  cls <- py_class("DirEntry", list(), list(
    is_dir = is_kind("dir"),
    is_file = is_kind("file"),
    is_symlink = function(self) exists_as_link(path_of(self)),
    is_junction = function(self) FALSE,
    stat = function(self, follow_symlinks = TRUE) stat_result(path_of(self), py_bool(follow_symlinks), field(self, "path")),
    inode = function(self) py_getattr(stat_result(path_of(self), FALSE), "st_ino"),
    `__fspath__` = function(self) field(self, "path"),
    `__repr__` = function(self) sprintf("<DirEntry %s>", py_repr(field(self, "name")))
  ))
  assign("module", "posix", envir = unwrap_cls(cls))
  stdlib_cache$.dir_entry <- cls
}

list_directory <- function(path) {
  name <- fs_path(path)
  text <- native_text(name)
  need_path(file.exists(text), name)
  if (!dir.exists(text)) raise_errno("ENOTDIR", "Not a directory", name)
  list.files(text, all.files = TRUE, no.. = TRUE)
}

scan_directory <- function(path = ".") {
  if (is.null(path)) path <- "."
  given <- fs_path(path)
  as_given <- if (is.raw(data_of(given))) function(x) charToRaw(enc2utf8(x)) else function(x) x
  base <- native_text(given)
  names <- list_directory(given)
  join <- py_getattr(py_getattr(py_stdlib("os"), "path"), "join")
  entries <- lapply(names, function(name) {
    self <- new_instance(unwrap_cls(dir_entry_class()))
    attrs <- .subset2(self, "__dict__")
    assign("name", as_given(name), envir = attrs)
    assign("path", as_given(join(base, name)), envir = attrs)
    self
  })
  cls <- stdlib_cache$.scandir
  if (is.null(cls)) {
    cls <- stdlib_cache$.scandir <- py_class("ScandirIterator", list(), list(
      `__iter__` = function(self) self,
      `__next__` = function(self) py_next(.subset2(self, "__dict__")$.entries),
      close = function(self) {
        assign(".entries", py_iter(py_list()), envir = .subset2(self, "__dict__"))
        py_none()
      },
      `__enter__` = function(self) self,
      `__exit__` = function(self, ...) py_getattr(self, "close")()
    ))
  }
  self <- new_instance(unwrap_cls(cls))
  assign(".entries", py_iter(py_list(entries)), envir = .subset2(self, "__dict__"))
  self
}

file_system_functions <- function() {
  join <- function(...) py_getattr(py_getattr(py_stdlib("os"), "path"), "join")(...)
  move <- function(src, dst, overwrite) {
    from <- native_text(src)
    to <- native_text(dst)
    if (!file.exists(from) && !exists_as_link(from)) need_path(FALSE, fs_path(src))
    if (file.exists(to)) {
      if (!overwrite) raise_os_error("FileExistsError", errno_code("EEXIST"), "File exists", fs_path(src))
      if (dir.exists(to) && !dir.exists(from)) raise_errno(if (on_windows()) "EACCES" else "EISDIR", if (on_windows()) "Permission denied" else "Is a directory", fs_path(src))
    }
    ok <- suppressWarnings(file.rename(from, to))
    if (!ok) {
      gc()
      ok <- suppressWarnings(file.rename(from, to))
    }
    if (!ok) {
      if (!dir.exists(dirname(to))) need_path(FALSE, fs_path(src))
      raise_errno(if (on_windows()) "EACCES" else "EXDEV", if (on_windows()) "Permission denied" else "Invalid cross-device link", fs_path(src))
    }
    py_none()
  }
  # Goes through the directories with a stack, so that the caller can change
  # `dirs` before the walk goes on.
  links_as_files <- py_object_class$new()
  walk <- function(top, topdown = TRUE, onerror = NULL, followlinks = FALSE) {
    # `shutil.rmtree()` must see links to folders as files.
    count_links <- identical(followlinks, links_as_files)
    if (count_links) followlinks <- FALSE
    topdown <- py_bool(topdown)
    stack <- list(list(path = fs_path(top)))
    pending <- NULL
    visit <- function(path) {
      entries <- tryCatch(py_collect(scan_directory(path)), pyrt_exception = function(e) e)
      if (inherits(entries, "pyrt_exception")) {
        if (!py_isinstance_exc(entries, "OSError")) stop(entries)
        if (!is.null(onerror)) onerror(py_exc_value(entries))
        return(NULL)
      }
      is_dir <- vapply(entries, function(e) {
        py_getattr(e, "is_dir")(follow_symlinks = !count_links) &&
          !(count_links && exists_as_link(native_text(py_getattr(e, "path"))))
      }, logical(1))
      names <- lapply(entries, py_getattr, "name")
      list(dirs = py_list(names[is_dir]), files = py_list(names[!is_dir]))
    }
    push <- function(path, dirs) {
      kept <- Filter(function(name) {
        py_bool(followlinks) || !exists_as_link(native_text(join(path, name)))
      }, py_collect(dirs))
      for (name in rev(kept)) stack[[length(stack) + 1L]] <<- list(path = join(path, name))
    }
    next_item <- function() {
      if (!is.null(pending)) {
        push(pending$path, pending$dirs)
        pending <<- NULL
      }
      while (length(stack) > 0L) {
        item <- stack[[length(stack)]]
        stack[[length(stack)]] <<- NULL
        if (!is.null(item$result)) return(list(stopped = FALSE, value = item$result))
        found <- visit(item$path)
        if (is.null(found)) next
        result <- py_tuple(list(item$path, found$dirs, found$files))
        if (topdown) {
          pending <<- list(path = item$path, dirs = found$dirs)
          return(list(stopped = FALSE, value = result))
        }
        stack[[length(stack) + 1L]] <<- list(result = result)
        push(item$path, found$dirs)
      }
      list(stopped = TRUE, value = NULL)
    }
    make_iterator(next_item)
  }
  link_error <- function(ok, src) {
    if (!ok) raise_errno("EACCES", "a required privilege is not held by the client", fs_path(src))
    py_none()
  }
  mask <- function() as.integer(Sys.umask(NA))
  out <- list(
    stat = function(path, dir_fd = NULL, follow_symlinks = TRUE) stat_path(path, py_bool(follow_symlinks)),
    lstat = function(path, dir_fd = NULL) stat_path(path, FALSE),
    stat_result = stat_class(),
    DirEntry = dir_entry_class(),
    listdir = function(path = ".") {
      if (is.null(path)) path <- "."
      names <- as.list(list_directory(path))
      if (is.raw(data_of(fs_path(path)))) names <- lapply(names, function(x) charToRaw(enc2utf8(x)))
      py_list(names)
    },
    scandir = scan_directory,
    walk = walk,
    `_walk_symlinks_as_files` = links_as_files,
    rename = function(src, dst, ...) move(src, dst, !on_windows()),
    replace = function(src, dst, ...) move(src, dst, TRUE),
    chdir = function(path) {
      text <- native_text(path)
      need_path(file.exists(text), fs_path(path))
      if (!dir.exists(text)) raise_errno("ENOTDIR", "Not a directory", fs_path(path))
      setwd(text)
      py_none()
    },
    chmod = function(path, mode, dir_fd = NULL, follow_symlinks = TRUE) {
      text <- native_text(path)
      need_path(file.exists(text), fs_path(path))
      Sys.chmod(text, as.octmode(bitwAnd(as.integer(index_value(mode)), 4095L)), use_umask = FALSE)
      py_none()
    },
    umask = function(mask) {
      old <- Sys.umask(NA)
      Sys.umask(as.octmode(as.integer(index_value(mask))))
      as.integer(old)
    },
    utime = function(path, times = NULL, ns = NULL, dir_fd = NULL, follow_symlinks = TRUE) {
      text <- native_text(path)
      need_path(file.exists(text), fs_path(path))
      when <- if (!is.null(ns)) {
        as.numeric(as_bigz_exact(py_collect(ns)[[2L]])) / 1e9
      } else if (!is.null(times)) {
        as.numeric(py_collect(times)[[2L]])
      } else {
        as.numeric(Sys.time())
      }
      Sys.setFileTime(text, as.POSIXct(when, origin = "1970-01-01"))
      py_none()
    },
    readlink = function(path, dir_fd = NULL) {
      text <- native_text(path)
      link <- suppressWarnings(Sys.readlink(text))
      if (is.na(link) || !nzchar(link)) {
        need_path(file.exists(text), fs_path(path))
        raise_errno("EINVAL", "Invalid argument", fs_path(path))
      }
      link
    },
    symlink = function(src, dst, target_is_directory = FALSE, dir_fd = NULL) {
      if (file.exists(native_text(dst))) os_error_exists(fs_path(src))
      link_error(suppressWarnings(file.symlink(native_text(src), native_text(dst))), src)
    },
    link = function(src, dst, ...) {
      need_path(file.exists(native_text(src)), fs_path(src))
      if (file.exists(native_text(dst))) os_error_exists(fs_path(src))
      link_error(suppressWarnings(file.link(native_text(src), native_text(dst))), src)
    },
    urandom = function(size) .Call(ffi_random, as.integer(index_value(size))),
    supports_dir_fd = py_set(), supports_fd = py_set(), supports_follow_symlinks = py_set(),
    supports_effective_ids = py_set(),
    defpath = if (on_windows()) ".;C:\\bin" else "/bin:/usr/bin",
    get_terminal_size = function(fd = 1L) raise_errno("EBADF", "Bad file descriptor"),
    terminal_size = record_class("terminal_size", "os", c("columns", "lines")),
    getlogin = function() Sys.info()[["login"]],
    cpu_count = function() NULL,
    process_cpu_count = function() NULL
  )
  if (!on_windows()) {
    ids <- function(what) function() as.integer(py_getattr(stat_result(tempdir()), what))
    out <- c(out, list(
      getuid = ids("st_uid"), geteuid = ids("st_uid"), getgid = ids("st_gid"), getegid = ids("st_gid"),
      uname = function() {
        info <- Sys.info()
        make_namedtuple("posix.uname_result", c("sysname", "nodename", "release", "version", "machine"))(
          info[["sysname"]], info[["nodename"]], info[["release"]], info[["version"]], info[["machine"]]
        )
      }
    ))
  }
  out
}
