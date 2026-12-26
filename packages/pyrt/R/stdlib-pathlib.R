# `pathlib`: the pure paths, which do not read the file system. `Path` is converted.

# A regular expression for one component of a shell pattern.
glob_part_regex <- function(part, sep) {
  not_sep <- if (sep == "\\") "[^\\\\]" else "[^/]"
  if (part == "*") return(paste0(not_sep, "+"))
  pieces <- regmatches(part, gregexpr("\\*+|\\?|\\[!?\\]?[^]]*\\]|(?s:.)", part, perl = TRUE))[[1L]]
  paste(vapply(pieces, function(piece) {
    if (startsWith(piece, "*")) return(paste0(not_sep, "*"))
    if (piece == "?") return(not_sep)
    if (nchar(piece) > 1L) {
      inside <- gsub("([\\\\\\[&~|])", "\\\\\\1", substr(piece, 2L, nchar(piece) - 1L), perl = TRUE)
      inside <- sub("^\\]", "\\\\]", sub("^(!?)\\]", "\\1\\\\]", sub("^\\^", "\\\\^", inside)))
      return(paste0("[", sub("^!", "^", inside), "]"))
    }
    gsub("([^A-Za-z0-9_])", "\\\\\\1", piece, perl = TRUE)
  }, ""), collapse = "")
}

glob_matches <- function(regex, text, case_sensitive) {
  grepl(paste0(if (!case_sensitive) "(?i)", "(?s)\\A(?:", regex, ")\\z"), text, perl = TRUE)
}

# A pattern for a whole path, in which `**` stands for any number of components.
glob_path_regex <- function(parts, sep) {
  slash <- if (sep == "\\") "\\\\" else sep
  parts <- parts[!(parts == "**" & c(FALSE, utils::head(parts, -1L) == "**"))]
  last <- length(parts)
  paste(vapply(seq_along(parts), function(i) {
    if (parts[[i]] == "**") return(if (i == last) ".*" else sprintf("(?:.+%s)?", slash))
    paste0(glob_part_regex(parts[[i]], sep), if (i < last) slash)
  }, ""), collapse = "")
}

build_pathlib_module <- function() {
  ntpath <- py_stdlib("ntpath")
  posixpath <- py_stdlib("posixpath")
  classes <- new.env(parent = emptyenv())
  slots <- function(self) .subset2(self, "__dict__")
  is_pure <- function(x) py_isinstance(x, classes$PurePath)
  parser_of <- function(self) py_getattr(self, "parser")
  is_windows <- function(self) identical(parser_of(self), ntpath)

  # Drive, root and components, which are read from the text once.
  parsed <- function(self) {
    slots <- slots(self)
    if (!is.null(slots$.parsed)) return(slots$.parsed)
    raw <- slots$.raw
    windows <- is_windows(self)
    path <- if (length(raw) == 0L) "" else if (windows) nt_join(raw[[1L]], raw[-1L]) else posix_join(raw[[1L]], raw[-1L])
    if (windows) path <- nt_backslashes(path)
    sep <- if (windows) "\\" else "/"
    found <- if (windows) nt_splitroot(path) else posix_splitroot(path)
    if (!nzchar(found[[2L]]) && startsWith(found[[1L]], sep) && !endsWith(found[[1L]], sep)) {
      drive <- str_pieces(found[[1L]], sep)
      if ((length(drive) == 4L && !drive[[3L]] %in% c("", "?", ".")) || length(drive) == 6L) found[[2L]] <- sep
    }
    tail <- strsplit(found[[3L]], sep, fixed = TRUE)[[1L]]
    assign(".parsed", list(
      drive = found[[1L]], root = found[[2L]], tail = tail[nzchar(tail) & tail != "."], sep = sep, windows = windows
    ), envir = slots)
    slots$.parsed
  }
  format_parts <- function(p, drive = p$drive, root = p$root, tail = p$tail) {
    if (nzchar(drive) || nzchar(root)) return(paste0(drive, root, paste(tail, collapse = p$sep)))
    if (p$windows && length(tail) > 0L && nzchar(nt_splitroot(tail[[1L]])[[1L]])) tail <- c(".", tail)
    paste(tail, collapse = p$sep)
  }
  text <- function(self) {
    shown <- format_parts(parsed(self))
    if (nzchar(shown)) shown else "."
  }
  with_segments <- function(self, ...) py_getattr(self, "with_segments")(...)
  remake <- function(self, tail, drive = parsed(self)$drive, root = parsed(self)$root) {
    with_segments(self, format_parts(parsed(self), drive, root, tail))
  }
  as_path <- function(self, other) if (is_pure(other)) other else with_segments(self, other)
  normcase <- function(self) if (is_windows(self)) tolower(text(self)) else text(self)
  same <- function(self, other) is_pure(other) && identical(parser_of(self), parser_of(other)) && normcase(self) == normcase(other)
  ancestors <- function(self) {
    tail <- parsed(self)$tail
    lapply(seq_along(tail), function(i) remake(self, utils::head(tail, -i)))
  }
  is_within <- function(self, other) any(vapply(c(list(self), ancestors(self)), same, logical(1), other = other))
  parts_of <- function(self) {
    p <- parsed(self)
    c(if (nzchar(p$drive) || nzchar(p$root)) paste0(p$drive, p$root), p$tail)
  }
  name_of <- function(self) {
    tail <- parsed(self)$tail
    if (length(tail) == 0L) "" else tail[[length(tail)]]
  }
  # The name without its last extension, and that extension.
  split_name <- function(self) {
    name <- name_of(self)
    bare <- sub("^\\.+", "", name)
    dot <- regexpr("\\.[^.]*$", name, perl = TRUE)[[1L]]
    stem <- if (dot > 0L) substr(name, 1L, dot - 1L) else name
    list(
      stem = if (nzchar(sub("^\\.+", "", stem))) stem else name,
      suffix = if (grepl(".", bare, fixed = TRUE)) sub("^.*(\\.[^.]*)$", "\\1", bare) else ""
    )
  }
  with_name <- function(self, name) {
    p <- parsed(self)
    if (!nzchar(name) || grepl(p$sep, name, fixed = TRUE) || (p$windows && grepl("/", name, fixed = TRUE)) || name == ".") {
      py_raise("ValueError", paste0("Invalid name ", py_repr(name)))
    }
    if (length(p$tail) == 0L) py_raise("ValueError", paste0(py_repr(self), " has an empty name"))
    remake(self, c(utils::head(p$tail, -1L), name))
  }
  join_or_refuse <- function(expr) py_try(expr, handlers = list(TypeError = function(e) not_implemented))
  compare <- function(op) {
    function(self, other) {
      if (!is_pure(other) || !identical(parser_of(self), parser_of(other))) return(not_implemented)
      parts <- function(x) py_list(as.list(str_pieces(normcase(x), parsed(x)$sep)))
      op(parts(self), parts(other))
    }
  }
  as_posix <- function(self) gsub(parsed(self)$sep, "/", text(self), fixed = TRUE)
  is_absolute <- function(self) {
    if (is_windows(self)) return(ntpath$isabs(text(self)))
    any(startsWith(as.character(unlist(slots(self)$.raw)), "/"))
  }
  is_sensitive <- function(self, case_sensitive) if (is.null(case_sensitive)) !is_windows(self) else py_bool(case_sensitive)

  parents_class <- py_class("_PathParents", list(shared_abc_types()$Sequence), list(
    `__init__` = function(self, path) {
      assign(".path", path, envir = slots(self))
      py_none()
    },
    `__len__` = function(self) length(parsed(slots(self)$.path)$tail),
    `__getitem__` = function(self, idx) {
      found <- ancestors(slots(self)$.path)
      if (inherits(idx, "pyrt_slice")) return(py_getitem(py_tuple(found), idx))
      if (idx < 0L) idx <- idx + length(found)
      if (idx < 0L || idx >= length(found)) py_raise("IndexError", idx)
      found[[idx + 1L]]
    },
    `__repr__` = function(self) sprintf("<%s.parents>", type_label(slots(self)$.path))
  ))

  classes$PurePath <- py_class("PurePath", list(), list(
    parser = if (on_windows()) ntpath else posixpath,
    `__new__` = py_staticmethod(function(cls, ...) {
      if (identical(unwrap_cls(cls), unwrap_cls(classes$PurePath))) {
        cls <- if (on_windows()) classes$PureWindowsPath else classes$PurePosixPath
      }
      new_instance(unwrap_cls(cls))
    }),
    `__init__` = function(self, ...) {
      raw <- lapply(list(...), function(arg) {
        if (is_pure(arg)) return(if (identical(parser_of(arg), parser_of(self))) slots(arg)$.raw else list(as_posix(arg)))
        if (inherits(arg, "pyrt_instance") && !has_data(arg)) {
          fspath <- special_method(arg, "__fspath__")
          if (!is.null(fspath)) arg <- fspath()
        }
        if (!is.character(data_of(arg))) {
          py_raise("TypeError", sprintf(
            "argument should be a str or an os.PathLike object where __fspath__ returns a str, not '%s'", type_label(arg)
          ))
        }
        list(data_of(arg))
      })
      assign(".raw", unlist(raw, recursive = FALSE), envir = slots(self))
      py_none()
    },
    with_segments = function(self, ...) py_type(self)(...),
    `__reduce__` = function(self) py_tuple(list(py_type(self), py_tuple(slots(self)$.raw))),
    joinpath = function(self, ...) with_segments(self, self, ...),
    `__truediv__` = function(self, key) join_or_refuse(with_segments(self, self, key)),
    `__rtruediv__` = function(self, key) join_or_refuse(with_segments(self, key, self)),
    `__str__` = text,
    `__fspath__` = function(self) py_str(self),
    `__bytes__` = function(self) str_encode(text(self)),
    `__repr__` = function(self) sprintf("%s(%s)", type_label(self), py_repr(as_posix(self))),
    `__hash__` = function(self) py_builtin("hash")(normcase(self)),
    `__eq__` = function(self, other) if (is_pure(other)) same(self, other) else not_implemented,
    `__lt__` = compare(py_lt), `__le__` = compare(py_le), `__gt__` = compare(py_gt), `__ge__` = compare(py_ge),
    as_posix = as_posix,
    drive = py_property(function(self) parsed(self)$drive),
    root = py_property(function(self) parsed(self)$root),
    anchor = py_property(function(self) paste0(parsed(self)$drive, parsed(self)$root)),
    parts = py_property(function(self) py_tuple(as.list(parts_of(self)))),
    parent = py_property(function(self) {
      tail <- parsed(self)$tail
      if (length(tail) == 0L) self else remake(self, utils::head(tail, -1L))
    }),
    parents = py_property(function(self) parents_class(self)),
    name = py_property(name_of),
    stem = py_property(function(self) split_name(self)$stem),
    suffix = py_property(function(self) split_name(self)$suffix),
    suffixes = py_property(function(self) {
      bare <- sub("^\\.+", "", name_of(self))
      py_list(as.list(paste0(rep(".", length(str_pieces(bare, ".")) - 1L), str_pieces(bare, ".")[-1L])))
    }),
    with_name = function(self, name) with_name(self, data_of(name)),
    with_stem = function(self, stem) {
      suffix <- split_name(self)$suffix
      if (nzchar(suffix) && !nzchar(stem)) py_raise("ValueError", paste0(py_repr(self), " has a non-empty suffix"))
      with_name(self, paste0(stem, suffix))
    },
    with_suffix = function(self, suffix) {
      stem <- split_name(self)$stem
      if (!nzchar(stem)) py_raise("ValueError", paste0(py_repr(self), " has an empty name"))
      if (nzchar(suffix) && !startsWith(suffix, ".")) py_raise("ValueError", paste0("Invalid suffix ", py_repr(suffix)))
      with_name(self, paste0(stem, suffix))
    },
    relative_to = function(self, other, ..., walk_up = FALSE) {
      if (...length() > 0L) py_raise("TypeError", "relative_to() takes 2 positional arguments but more were given")
      other <- as_path(self, other)
      steps <- c(list(other), ancestors(other))
      for (i in seq_along(steps)) {
        path <- steps[[i]]
        if (is_within(self, path)) {
          tail <- parsed(self)$tail
          rest <- tail[seq_along(tail) > length(parsed(path)$tail)]
          return(remake(self, c(rep("..", i - 1L), rest), "", ""))
        }
        if (!py_bool(walk_up)) {
          py_raise("ValueError", sprintf("%s is not in the subpath of %s", py_repr(text(self)), py_repr(text(other))))
        }
        if (name_of(path) == "..") {
          py_raise("ValueError", sprintf("'..' segment in %s cannot be walked", py_repr(text(other))))
        }
      }
      py_raise("ValueError", sprintf("%s and %s have different anchors", py_repr(text(self)), py_repr(text(other))))
    },
    is_relative_to = function(self, other) is_within(self, as_path(self, other)),
    is_absolute = is_absolute,
    as_uri = function(self) {
      if (!is_absolute(self)) py_raise("ValueError", "relative path can't be expressed as a file URI")
      drive <- parsed(self)$drive
      path <- as_posix(self)
      if (grepl("^.:$", drive)) return(paste0("file:///", drive, url_quote(substring(path, 3L))))
      paste0(if (nzchar(drive)) "file:" else "file://", url_quote(path))
    },
    match = function(self, path_pattern, case_sensitive = NULL) {
      pattern <- as_path(self, path_pattern)
      parts <- rev(parts_of(self))
      wanted <- rev(parts_of(pattern))
      if (length(wanted) == 0L) py_raise("ValueError", "empty pattern")
      anchored <- nzchar(parsed(pattern)$drive) || nzchar(parsed(pattern)$root)
      if (length(parts) < length(wanted) || (length(parts) > length(wanted) && anchored)) return(FALSE)
      sensitive <- is_sensitive(self, case_sensitive)
      sep <- parsed(self)$sep
      all(vapply(seq_along(wanted), function(i) {
        if (i == length(wanted) && anchored) {
          return(if (sensitive) parts[[i]] == wanted[[i]] else tolower(parts[[i]]) == tolower(wanted[[i]]))
        }
        glob_matches(glob_part_regex(wanted[[i]], sep), parts[[i]], sensitive)
      }, logical(1)))
    },
    full_match = function(self, pattern, case_sensitive = NULL) {
      pattern <- as_path(self, pattern)
      sensitive <- is_sensitive(self, case_sensitive)
      p <- parsed(pattern)
      own <- parsed(self)
      fold <- if (sensitive) identity else tolower
      if (fold(paste0(own$drive, own$root)) != fold(paste0(p$drive, p$root))) return(FALSE)
      glob_matches(glob_path_regex(p$tail, p$sep), paste(own$tail, collapse = own$sep), sensitive)
    }
  ))
  classes$PurePosixPath <- py_class("PurePosixPath", list(classes$PurePath), list(parser = posixpath))
  classes$PureWindowsPath <- py_class("PureWindowsPath", list(classes$PurePath), list(parser = ntpath))
  add_converted_part(make_mod_env(
    PurePath = classes$PurePath, PurePosixPath = classes$PurePosixPath, PureWindowsPath = classes$PureWindowsPath,
    UnsupportedOperation = py_class("UnsupportedOperation", list("NotImplementedError"))
  ), "_pyrt_pathlib", c("Path", "PosixPath", "WindowsPath"))
}
