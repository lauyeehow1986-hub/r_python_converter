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
  user_end <- regexpr(if (windows) "[\\\\/]" else "/", path)[[1L]]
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

build_path_module <- function(windows) {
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
    cut <- max(regexpr(last_separator, rest)[[1L]], 0L)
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
      path <- abspath(filename)
      if (py_bool(strict)) need_path(file.exists(path), path)
      normpath(normalizePath(path, sep, mustWork = FALSE))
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

normcase_all <- function(names, windows) if (windows) tolower(names) else names
