# `ntpath` and `posixpath`. `os.path` is the one for the current platform.

on_windows <- function() .Platform$OS.type == "windows"

# A path as R reports it, in the form that Python uses on this platform.
native_path <- function(path) if (on_windows()) gsub("/", "\\", path, fixed = TRUE) else path

path_text <- function(path) {
  path <- data_of(fs_path(path))
  if (is_bytes(path)) refuse_unsupported("bytes as a path")
  path
}

nt_backslashes <- function(path) gsub("/", "\\", path, fixed = TRUE)

# Position of the first backslash at or after `from`, or 0.
nt_next_separator <- function(path, from) {
  found <- regexpr("\\", substring(path, from), fixed = TRUE)[[1L]]
  if (found < 0L) 0L else from + found - 1L
}

# Drive, root and the rest of a Windows path.
nt_splitroot <- function(path) {
  plain <- nt_backslashes(path)
  cut <- function(drive, root) {
    c(substr(path, 1L, drive), substr(path, drive + 1L, drive + root), substring(path, drive + root + 1L))
  }
  if (startsWith(plain, "\\\\")) {
    start <- if (toupper(substr(plain, 1L, 8L)) == "\\\\?\\UNC\\") 9L else 3L
    server_end <- nt_next_separator(plain, start)
    share_end <- if (server_end > 0L) nt_next_separator(plain, server_end + 1L) else 0L
    return(if (share_end == 0L) c(path, "", "") else cut(share_end - 1L, 1L))
  }
  if (startsWith(plain, "\\")) return(cut(0L, 1L))
  if (substr(plain, 2L, 2L) == ":") return(cut(2L, if (substr(plain, 3L, 3L) == "\\") 1L else 0L))
  c("", "", path)
}

posix_splitroot <- function(path) {
  slashes <- attr(regexpr("^/*", path), "match.length")
  root <- if (slashes == 2L) 2L else min(slashes, 1L)
  c("", substr(path, 1L, root), substring(path, root + 1L))
}

nt_join <- function(path, more) {
  current <- nt_splitroot(path)
  for (piece in more) {
    parts <- nt_splitroot(piece)
    if (nzchar(parts[[2L]])) {
      if (!nzchar(parts[[1L]])) parts[[1L]] <- current[[1L]]
      current <- parts
      next
    }
    if (nzchar(parts[[1L]]) && parts[[1L]] != current[[1L]]) {
      if (tolower(parts[[1L]]) != tolower(current[[1L]])) {
        current <- parts
        next
      }
      current[[1L]] <- parts[[1L]]
    }
    if (grepl("[^\\\\/]$", current[[3L]])) current[[3L]] <- paste0(current[[3L]], "\\")
    current[[3L]] <- paste0(current[[3L]], parts[[3L]])
  }
  if (nzchar(current[[3L]]) && !nzchar(current[[2L]]) && grepl("[^:\\\\/]$", current[[1L]])) current[[2L]] <- "\\"
  paste(current, collapse = "")
}

posix_join <- function(path, more) {
  for (piece in more) {
    path <- if (startsWith(piece, "/")) {
      piece
    } else {
      paste0(path, if (nzchar(path) && !endsWith(path, "/")) "/", piece)
    }
  }
  path
}

# The home directory as Python finds it. R's own `~` is the Documents folder on
# Windows.
expand_home <- function(path, windows) {
  if (!startsWith(path, "~")) return(path)
  user_end <- regexpr(if (windows) "[\\\\/]" else "/", path, perl = TRUE)[[1L]]
  user <- if (user_end < 0L) substring(path, 2L) else substr(path, 2L, user_end - 1L)
  rest <- if (user_end < 0L) "" else substring(path, user_end)
  if (!windows) {
    home <- if (nzchar(user)) NA_character_ else Sys.getenv("HOME", NA_character_)
    if (is.na(home)) return(path.expand(path))
    expanded <- paste0(sub("/+$", "", home), rest)
    return(if (nzchar(expanded)) expanded else "/")
  }
  home <- Sys.getenv("USERPROFILE", NA_character_)
  if (is.na(home)) {
    home <- Sys.getenv("HOMEPATH", NA_character_)
    if (is.na(home)) return(path)
    home <- nt_join(Sys.getenv("HOMEDRIVE"), home)
  }
  if (nzchar(user) && user != Sys.getenv("USERNAME")) {
    if (Sys.getenv("USERNAME") != sub("^.*[\\\\/]", "", home)) return(path)
    home <- nt_join(sub("[\\\\/]+[^\\\\/]*$", "", home), user)
  }
  paste0(home, rest)
}

common_prefix <- function(items) {
  if (length(items) == 0L) return(character())
  size <- min(lengths(items))
  same <- vapply(seq_len(size), function(i) length(unique(vapply(items, `[[`, "", i))) == 1L, logical(1))
  items[[1L]][seq_len(match(FALSE, same, nomatch = size + 1L) - 1L)]
}

nt_reserved_names <- c(
  "CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$",
  paste0(rep(c("COM", "LPT"), each = 12L), c(1:9, "\u00b9", "\u00b2", "\u00b3"))
)

# Replaces `$name`, `${name}` and, for Windows, `%name%`.
expand_variables <- function(path, windows) {
  pattern <- if (windows) "'[^']*'?|%(?:%|[^%]*%?)|\\$(?:\\$|[-A-Za-z0-9_]+|\\{[^}]*\\}?)" else "\\$(?:[A-Za-z0-9_]+|\\{[^}]*\\}?)"
  found <- gregexpr(pattern, path, perl = TRUE)
  value_of <- function(text) {
    if (startsWith(text, "'")) return(text)
    if (text %in% c("%%", "$$")) return(substr(text, 1L, 1L))
    closed <- if (startsWith(text, "%")) nchar(text) > 1L && endsWith(text, "%") else !startsWith(text, "${") || endsWith(text, "}")
    if (!closed) return(text)
    name <- gsub("^%|%$|^\\$\\{?|\\}$", "", text)
    value <- if (nzchar(name)) Sys.getenv(name, NA_character_) else NA_character_
    if (is.na(value)) text else value
  }
  regmatches(path, found) <- lapply(regmatches(path, found), function(texts) vapply(texts, value_of, ""))
  path
}

common_path <- function(paths, windows, splitroot) {
  paths <- vapply(py_collect(paths), path_text, "")
  if (length(paths) == 0L) {
    py_raise("ValueError", sprintf("commonpath() arg is an empty %s", if (windows) "iterable" else "sequence"))
  }
  if (windows) paths <- nt_backslashes(paths)
  parts <- lapply(paths, splitroot)
  part <- function(i) vapply(parts, `[[`, "", i)
  if (windows && length(unique(tolower(part(1L)))) != 1L) py_raise("ValueError", "Paths don't have the same drive")
  if (length(unique(if (windows) part(2L) else startsWith(paths, "/"))) != 1L) {
    py_raise("ValueError", if (windows && !nzchar(parts[[1L]][[1L]])) {
      "Can't mix rooted and not-rooted paths"
    } else {
      "Can't mix absolute and relative paths"
    })
  }
  sep <- if (windows) "\\" else "/"
  names_in <- function(path) Filter(function(x) !(x %in% c("", ".")), strsplit(path, sep, fixed = TRUE)[[1L]])
  pieces <- lapply(part(3L), names_in)
  shared <- length(common_prefix(lapply(pieces, normcase_all, windows)))
  root <- if (windows) paste0(parts[[1L]][[1L]], parts[[1L]][[2L]]) else substr(paths[[1L]], 0L, startsWith(paths[[1L]], "/"))
  paste0(root, paste(pieces[[1L]][seq_len(shared)], collapse = sep))
}

# `os.path.ALLOW_MISSING`: `realpath()` accepts missing files but no other error.
build_allow_missing <- function() {
  cls <- py_class("ALLOW_MISSING", list(), list(`__repr__` = function(self) "os.path.ALLOW_MISSING"))
  new_instance(unwrap_cls(cls))
}

allow_missing <- function() {
  if (is.null(stdlib_cache$.allow_missing)) stdlib_cache$.allow_missing <- build_allow_missing()
  stdlib_cache$.allow_missing
}

path_kind <- function(path) {
  if (exists_as_link(path)) "link" else if (dir.exists(path)) "dir" else if (file.exists(path)) "file" else ""
}

# The path without links, `.` and `..`, resolved from left to right as the system
# does. `kind` and `target` look at the file system.
posix_realpath <- function(path, strict, missing_ok, cwd = getwd(), kind = path_kind, target = Sys.readlink) {
  names_in <- function(path) Filter(function(x) !(x %in% c("", ".")), strsplit(path, "/", fixed = TRUE)[[1L]])
  parent <- function(path) {
    up <- sub("/[^/]*$", "", path)
    if (nzchar(up)) up else "/"
  }
  fail <- function(code, text, path) if (strict) raise_errno(code, text, path)
  # A list entry in `rest` ends the link that it names.
  rest <- as.list(names_in(path))
  done <- if (startsWith(path, "/")) "/" else cwd
  links <- new.env(parent = emptyenv())
  while (length(rest) > 0L) {
    name <- rest[[1L]]
    rest <- rest[-1L]
    if (is.list(name)) {
      assign(name[[1L]], done, envir = links)
      next
    }
    if (name == "..") {
      done <- parent(done)
      next
    }
    here <- paste0(sub("/$", "", done), "/", name)
    found <- kind(here)
    if (found == "link") {
      known <- get0(here, envir = links, inherits = FALSE)
      if (is.null(known)) {
        to <- target(here)
        assign(here, "", envir = links)
        rest <- c(as.list(names_in(to)), list(list(here)), rest)
        if (startsWith(to, "/")) done <- "/"
        next
      }
      if (!nzchar(known)) fail("ELOOP", "Too many levels of symbolic links", here)
      done <- if (nzchar(known)) known else here
      next
    }
    if (found == "" && !missing_ok) fail("ENOENT", "No such file or directory", here)
    if (found == "file" && any(vapply(rest, is.character, logical(1)))) fail("ENOTDIR", "Not a directory", here)
    done <- here
  }
  done
}

# Windows resolves the part of the path that exists. The rest is added to it.
nt_realpath <- function(path, strict, missing_ok) {
  resolved <- function(path) {
    tryCatch(suppressWarnings(normalizePath(path, "\\", mustWork = TRUE)), error = function(e) NULL)
  }
  whole <- resolved(path)
  if (!is.null(whole)) return(whole)
  if (strict && !missing_ok) need_path(FALSE, path)
  missing <- character()
  repeat {
    # Windows sees a link whose target is gone, but R cannot read it.
    if (strict && file.exists(path)) raise_errno("EINVAL", "Cannot resolve the link", path)
    up <- sub("[^\\]+$", "", path)
    if (up == path || !nzchar(up)) return(paste0(path, paste(missing, collapse = "\\")))
    missing <- c(substring(path, nchar(up) + 1L), missing)
    path <- if (grepl("^.:\\\\$", up)) up else sub("\\\\$", "", up)
    found <- resolved(path)
    if (!is.null(found)) return(paste(c(sub("\\\\$", "", found), missing), collapse = "\\"))
  }
}

is_bytes_path <- function(x) is_bytes(data_of(x)) || (is_plain_sequence(x) && any(vapply(py_collect(x), is_bytes, NA)))

is_plain_sequence <- function(x) inherits(x, "pyrt_list") || inherits(x, "pyrt_tuple")

# A function of `os.path` that also takes its paths as bytes, and then gives
# bytes back.
with_bytes_paths <- function(fn) {
  force(fn)
  decoded <- function(x) {
    if (is_plain_sequence(x)) return(py_list(lapply(py_collect(x), decoded)))
    if (is_bytes(data_of(x))) return(native_text(x))
    if (is.character(data_of(x))) py_raise("TypeError", "Can't mix strings and bytes in path components")
    x
  }
  encoded <- function(x) {
    if (is.character(x)) return(charToRaw(enc2utf8(x)))
    if (inherits(x, "pyrt_tuple")) py_tuple(lapply(x$items, encoded)) else x
  }
  wrapper <- function(...) {
    args <- list(...)
    if (!any(vapply(args, is_bytes_path, NA))) return(fn(...))
    encoded(do.call(fn, lapply(args, decoded), quote = TRUE))
  }
  attr(wrapper, "__name__") <- attr(fn, "__name__", exact = TRUE)
  wrapper
}

path_functions <- c(
  "join", "split", "basename", "dirname", "splitdrive", "splitroot", "splitext", "isabs", "normcase", "normpath",
  "abspath", "realpath", "relpath", "commonprefix", "commonpath", "expandvars", "expanduser", "islink", "isjunction",
  "lexists", "ismount", "exists", "isfile", "isdir", "getsize", "getmtime"
)

build_path_module <- function(windows) {
  module <- build_text_path_module(windows)
  for (name in intersect(path_functions, names(module))) module[[name]] <- with_bytes_paths(module[[name]])
  module
}

build_text_path_module <- function(windows) {
  sep <- if (windows) "\\" else "/"
  last_separator <- if (windows) "[\\\\/][^\\\\/]*$" else "/[^/]*$"
  trailing <- if (windows) "[\\\\/]+$" else "/+$"
  splitroot <- if (windows) nt_splitroot else posix_splitroot
  join <- function(path, ...) {
    more <- lapply(list(...), path_text)
    if (windows) nt_join(path_text(path), more) else posix_join(path_text(path), more)
  }
  split_path <- function(p) {
    p <- path_text(p)
    # A path of slashes only is all root here, unlike in `splitroot()`.
    lead <- if (windows) nchar(paste(splitroot(p)[1:2], collapse = "")) else 0L
    rest <- substring(p, lead + 1L)
    cut <- max(regexpr(last_separator, rest, perl = TRUE)[[1L]], 0L)
    head <- substr(rest, 1L, cut)
    trimmed <- sub(trailing, "", head)
    if (!windows && !nzchar(trimmed)) trimmed <- head
    c(paste0(substr(p, 1L, lead), trimmed), substring(rest, cut + 1L))
  }
  isabs <- function(s) {
    s <- path_text(s)
    if (windows) grepl("^(.:\\\\|\\\\\\\\)", nt_backslashes(s)) else startsWith(s, "/")
  }
  normpath <- function(path) {
    path <- path_text(path)
    if (windows) path <- nt_backslashes(path)
    parts <- splitroot(path)
    kept <- character()
    for (part in strsplit(parts[[3L]], sep, fixed = TRUE)[[1L]]) {
      if (part %in% c("", ".")) next
      if (part != "..") {
        kept <- c(kept, part)
      } else if (length(kept) > 0L && kept[[length(kept)]] != "..") {
        kept <- kept[-length(kept)]
      } else if (!nzchar(parts[[2L]])) {
        kept <- c(kept, part)
      }
    }
    result <- paste0(parts[[1L]], parts[[2L]], paste(kept, collapse = sep))
    if (nzchar(result)) result else "."
  }
  normcase <- function(s) if (windows) tolower(nt_backslashes(path_text(s))) else path_text(s)
  abspath <- function(path) normpath(join(native_path(getwd()), path))
  pieces <- function(path) Filter(nzchar, strsplit(path, sep, fixed = TRUE)[[1L]])

  make_mod_env(
    sep = sep,
    altsep = if (windows) "/",
    curdir = ".",
    pardir = "..",
    extsep = ".",
    pathsep = if (windows) ";" else ":",
    devnull = if (windows) "nul" else "/dev/null",
    join = join,
    split = function(p) py_tuple(as.list(split_path(p))),
    basename = function(p) split_path(p)[[2L]],
    dirname = function(p) split_path(p)[[1L]],
    splitdrive = function(p) {
      parts <- if (windows) splitroot(path_text(p)) else c("", "", path_text(p))
      py_tuple(list(parts[[1L]], paste0(parts[[2L]], parts[[3L]])))
    },
    splitroot = function(p) py_tuple(as.list(splitroot(path_text(p)))),
    splitext = function(p) {
      p <- path_text(p)
      name <- sub(if (windows) "^.*[\\\\/]" else "^.*/", "", p)
      dot <- regexpr("^\\.*[^.].*\\K\\.[^.]*$", name, perl = TRUE)[[1L]]
      ext <- if (dot < 0L) "" else substring(name, dot)
      py_tuple(list(substr(p, 1L, nchar(p) - nchar(ext)), ext))
    },
    isabs = isabs,
    normcase = normcase,
    normpath = normpath,
    abspath = abspath,
    realpath = function(filename, strict = FALSE) {
      missing_ok <- identical(strict, allow_missing())
      strict <- missing_ok || py_bool(strict)
      if (windows) return(nt_realpath(abspath(filename), strict, missing_ok))
      posix_realpath(path_text(filename), strict, missing_ok, cwd = native_path(getwd()))
    },
    relpath = function(path, start = ".") {
      path <- path_text(path)
      if (!nzchar(path)) py_raise("ValueError", "no path specified")
      target <- abspath(path)
      origin <- abspath(start)
      drives <- c(splitroot(target)[[1L]], splitroot(origin)[[1L]])
      if (normcase(drives[[1L]]) != normcase(drives[[2L]])) {
        py_raise("ValueError", sprintf(
          "path is on mount %s, start on mount %s", py_repr(drives[[1L]]), py_repr(drives[[2L]])
        ))
      }
      to <- pieces(splitroot(target)[[3L]])
      from <- pieces(splitroot(origin)[[3L]])
      shared <- length(common_prefix(lapply(list(to, from), normcase_all, windows)))
      steps <- c(rep("..", length(from) - shared), to[seq_along(to) > shared])
      if (length(steps) == 0L) "." else paste(steps, collapse = sep)
    },
    commonprefix = function(m) {
      paths <- lapply(py_collect(m), path_text)
      paste(common_prefix(strsplit(as.character(unlist(paths)), "")), collapse = "")
    },
    commonpath = function(paths) common_path(paths, windows, splitroot),
    expandvars = function(path) expand_variables(path_text(path), windows),
    defpath = if (windows) ".;C:\\bin" else "/bin:/usr/bin",
    supports_unicode_filenames = windows,
    isreserved = if (windows) function(path) {
      parts <- strsplit(nt_backslashes(splitroot(path_text(path))[[3L]]), "\\", fixed = TRUE)[[1L]]
      any(vapply(parts, function(name) {
        if (grepl("[. ]$", name)) return(!(name %in% c(".", "..")))
        grepl('[\001-\037"*:<>?|/]', name) || toupper(sub(" +$", "", sub("[.].*$", "", name))) %in% nt_reserved_names
      }, logical(1)))
    },
    ALLOW_MISSING = allow_missing(),
    lexists = function(path) {
      path <- path_text(path)
      file.exists(path) || exists_as_link(path)
    },
    islink = function(path) exists_as_link(path_text(path)),
    isjunction = function(path) {
      # R's `Sys.readlink()` also resolves junctions; `lstat()` knows only links.
      path <- path_text(path)
      on_windows() && dir.exists(path) && exists_as_link(path) && !is_symbolic_link(path)
    },
    ismount = function(path) is_mount_point(path_text(path)),
    samefile = function(f1, f2) same_stat(stat_path(f1), stat_path(f2)),
    sameopenfile = function(fp1, fp2) same_stat(stat_path(fp1), stat_path(fp2)),
    samestat = function(s1, s2) same_stat(s1, s2),
    getatime = function(filename) py_getattr(stat_path(filename), "st_atime"),
    getctime = function(filename) py_getattr(stat_path(filename), "st_ctime"),
    expanduser = function(path) expand_home(path_text(path), windows),
    exists = function(path) file.exists(path_text(path)),
    isfile = function(path) file.exists(path_text(path)) && !dir.exists(path_text(path)),
    isdir = function(s) dir.exists(path_text(s)),
    getsize = function(filename) {
      filename <- path_text(filename)
      need_path(file.exists(filename), filename)
      py_int(file.size(filename))
    },
    getmtime = function(filename) {
      filename <- path_text(filename)
      need_path(file.exists(filename), filename)
      as.numeric(file.mtime(filename))
    }
  )
}

same_stat <- function(a, b) {
  py_eq(py_getattr(a, "st_ino"), py_getattr(b, "st_ino")) && py_eq(py_getattr(a, "st_dev"), py_getattr(b, "st_dev"))
}

is_symbolic_link <- function(path) {
  mode <- as.integer(py_getattr(stat_path(path, follow = FALSE), "st_mode"))
  bitwAnd(mode, 61440L) == 40960L
}

is_mount_point <- function(path) {
  if (!file.exists(path)) return(FALSE)
  if (on_windows()) {
    parts <- nt_splitroot(nt_backslashes(normalizePath(path)))
    return(!nzchar(parts[[3L]]) && any(nzchar(parts[1:2])))
  }
  if (is_symbolic_link(path)) return(FALSE)
  here <- stat_path(path, follow = FALSE)
  parent <- stat_path(file.path(path, ".."), follow = FALSE)
  !py_eq(py_getattr(here, "st_dev"), py_getattr(parent, "st_dev")) || py_eq(py_getattr(here, "st_ino"), py_getattr(parent, "st_ino"))
}

normcase_all <- function(names, windows) if (windows) tolower(names) else names
