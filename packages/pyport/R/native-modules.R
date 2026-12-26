# Extension modules written in C.
#
# A C file with a function `PyInit_name()` is a Python module. Its code stays as
# it is. The converted package compiles it together with `pyport_python.c`, an
# implementation of the C API of Python on top of R and `pyrt`. A module that
# needs more of the C API than that is left out, with a diagnostic. Code that has
# a fallback for a missing extension then uses it.

native_diagnostic <- function(message, code = "PYPORT_NATIVE_UNSUPPORTED") {
  list(code = code, level = "warning", message = message, lineno = NA_integer_, col_offset = NA_integer_)
}

read_text <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  text <- rawToChar(bytes[bytes != as.raw(0L)])
  text <- iconv(text, "UTF-8", "UTF-8", sub = "?")
  gsub("\r\n?", "\n", text, perl = TRUE)
}

# ---- Extensions of a package ----

# The value of a simple expression in `setup.py`: text, numbers, `None` (as `NA`)
# or a list of these. An error means that it is not simple.
setup_value <- function(node, variables) {
  again <- function(x) setup_value(x, variables)
  switch(node$kind,
    Constant = if (is.null(node$value)) NA else if (is.character(node$value) || is.numeric(node$value)) node$value else stop("constant"),
    List = , Tuple = lapply(node$elts, again),
    Name = if (is.null(variables[[node$id]])) stop("name") else again(variables[[node$id]]),
    BinOp = {
      if (!identical(node$op$kind, "Add")) stop("operator")
      sides <- list(again(node$left), again(node$right))
      if (all(vapply(sides, is.character, logical(1)))) paste0(sides[[1L]], sides[[2L]]) else c(as.list(sides[[1L]]), as.list(sides[[2L]]))
    },
    Call = {
      is_join <- identical(node$func$kind, "Attribute") && identical(node$func$attr, "join") &&
        identical(node$func$value$attr, "path")
      if (!is_join) stop("call")
      paste(vapply(node$args, again, character(1)), collapse = "/")
    },
    stop("expression")
  )
}

clean_path <- function(path) {
  path <- gsub("\\", "/", path, fixed = TRUE)
  parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
  out <- character()
  for (part in parts[!(parts %in% c("", "."))]) {
    out <- if (part == ".." && length(out) > 0L && out[[length(out)]] != "..") out[-length(out)] else c(out, part)
  }
  paste(out, collapse = "/")
}

# Calls of `Extension()` in `setup.py`.
setup_extensions <- function(src_dir) {
  path <- file.path(src_dir, "setup.py")
  if (!file.exists(path)) return(list())
  tree <- tryCatch(parse_python(read_text(path)), error = function(e) NULL)
  if (is.null(tree)) return(list())
  variables <- list()
  for (node in find_nodes(tree, "Assign")) {
    if (length(node$targets) == 1L && identical(node$targets[[1L]]$kind, "Name")) {
      variables[[node$targets[[1L]]$id]] <- node$value
    }
  }
  calls <- Filter(function(node) {
    name <- if (identical(node$func$kind, "Attribute")) node$func$attr else node$func$id
    identical(name, "Extension")
  }, find_nodes(tree, "Call"))
  arguments <- c("name", "sources", "include_dirs", "define_macros", "undef_macros", "library_dirs", "libraries")
  lapply(calls, function(node) {
    given <- stats::setNames(node$args, arguments[seq_along(node$args)])
    for (keyword in node$keywords) if (!is.null(keyword$arg)) given[[keyword$arg]] <- keyword$value
    value <- function(name) {
      if (is.null(given[[name]])) return(list())
      tryCatch(setup_value(given[[name]], variables), error = function(e) NULL)
    }
    list(
      name = value("name"), sources = value("sources"), include_dirs = value("include_dirs"),
      macros = value("define_macros"), libraries = value("libraries")
    )
  })
}

# The modules that the C files make, with their source files. The name comes from
# `setup.py`, else from the imports of the package, else from the folder.
find_extensions <- function(src_dir, c_files, imported) {
  text <- stats::setNames(lapply(c_files, function(file) c_code_only(read_text(file.path(src_dir, file)))), c_files)
  init <- lapply(text, function(code) {
    unique(sub("^PyInit_", "", regmatches(code, gregexpr("\\bPyInit_\\w+(?=\\s*\\()", code, perl = TRUE))[[1L]]))
  })
  declared <- Filter(function(ext) is.character(ext$name) && length(ext$sources) > 0L, setup_extensions(src_dir))
  out <- list()
  for (file in c_files[lengths(init) > 0L]) {
    short <- init[[file]][[1L]]
    match <- Filter(function(ext) {
      sub("^.*[.]", "", ext$name) == short && file %in% vapply(ext$sources, clean_path, character(1))
    }, declared)
    if (length(match) > 0L) {
      ext <- match[[1L]]
      ext$sources <- vapply(ext$sources, clean_path, character(1))
      ext$include_dirs <- vapply(ext$include_dirs, clean_path, character(1))
    } else {
      candidates <- imported[sub("^.*[.]", "", imported) == short]
      folder <- dirname(file)
      in_package <- file.exists(file.path(src_dir, folder, "__init__.py"))
      name <- if (length(candidates) > 0L) candidates[[1L]] else if (folder != "." && in_package) {
        paste0(gsub("/", ".", sub("^src/", "", folder), fixed = TRUE), ".", short)
      } else {
        short
      }
      helpers <- c_files[dirname(c_files) == folder & lengths(init) == 0L]
      included <- basename(unlist(lapply(text, local_includes)))
      ext <- list(name = name, sources = c(file, helpers[!(basename(helpers) %in% included)]), include_dirs = character(),
                  macros = list(), libraries = list())
    }
    ext$init <- short
    ext$cython <- grepl("__Pyx_", text[[file]], fixed = TRUE)
    out[[length(out) + 1L]] <- ext
  }
  out[!duplicated(vapply(out, function(ext) ext$name, character(1)))]
}

# ---- Reading C code ----

# C code without comments, and with empty strings and characters. The names in
# `#include` lines stay.
c_code_only <- function(code) {
  code <- gsub("\\\\\n", " ", code)
  pattern <- paste0(
    "(?m)^[ \t]*#[ \t]*include[^\n]*(*SKIP)(*FAIL)|/\\*(?s:.*?)\\*/|//[^\n]*|",
    "\"(?:[^\"\\\\\n]|\\\\.)*\"|'(?:[^'\\\\\n]|\\\\.)*'"
  )
  at <- gregexpr(pattern, code, perl = TRUE)
  regmatches(code, at) <- lapply(regmatches(code, at), function(found) {
    first <- substr(found, 1L, 1L)
    ifelse(first == "/", " ", ifelse(first == "'", "0", "\"\""))
  })
  code
}

local_includes <- function(code) {
  found <- regmatches(code, gregexpr("(?m)^[ \t]*#[ \t]*include[ \t]*\"[^\"\n]+\"", code, perl = TRUE))[[1L]]
  sub("^.*\"([^\"]+)\"$", "\\1", found)
}

# What the preprocessor of a build for CPython knows. Other names are unknown.
c_known_macros <- c(
  PY_VERSION_HEX = "0x030E00F0", PY_MAJOR_VERSION = "3", PY_MINOR_VERSION = "14", PY_MICRO_VERSION = "0",
  PYPORT_PYTHON_H = "1"
)
c_missing_macros <- c("PYPY_VERSION", "PYPY_VERSION_NUM", "GRAALVM_PYTHON", "Py_LIMITED_API", "Py_GIL_DISABLED", "Py_DEBUG", "Py_TRACE_REFS",
                      "CYTHON_COMPILING_IN_PYPY", "HPY")

# The value of the condition of an `#if`, or `NA`.
c_condition <- function(text) {
  for (form in c("\\bdefined\\s*\\(\\s*(\\w+)\\s*\\)", "\\bdefined\\s+(\\w+)")) {
    at <- gregexpr(form, text, perl = TRUE)
    regmatches(text, at) <- lapply(regmatches(text, at), function(found) {
      name <- sub(form, "\\1", found, perl = TRUE)
      ifelse(name %in% names(c_known_macros), " 1 ", ifelse(name %in% c_missing_macros, " 0 ", " NA "))
    })
  }
  text <- gsub("\\b(0[xX][0-9A-Fa-f]+|[0-9]+)[uUlL]+\\b", "\\1", text, perl = TRUE)
  at <- gregexpr("\\b[A-Za-z_]\\w*", text, perl = TRUE)
  regmatches(text, at) <- lapply(regmatches(text, at), function(found) {
    ifelse(found %in% names(c_known_macros), c_known_macros[found], ifelse(found %in% c_missing_macros, "0", "NA"))
  })
  # Only numbers and operators are left, so that the text is safe to evaluate.
  if (!grepl("^(?:\\s|0[xX][0-9A-Fa-f]+|[0-9]+|NA|&&|\\|\\||[<>=!]=|[<>!()+*-])+$", text, perl = TRUE)) return(NA)
  value <- tryCatch(eval(parse(text = text, keep.source = FALSE), baseenv()), error = function(e) NA)
  if (length(value) == 1L) as.logical(value) else NA
}

# Removes the parts that a build for CPython 3.14 does not compile.
c_active_code <- function(code) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  kind <- sub("^\\s*#\\s*(\\w+).*$", "\\1", lines, perl = TRUE)
  kind[!grepl("^\\s*#\\s*(if|ifdef|ifndef|elif|else|endif)\\b", lines, perl = TRUE)] <- ""
  rest <- sub("^\\s*#\\s*\\w+", "", lines, perl = TRUE)
  keep <- rep(TRUE, length(lines))
  # `taken` of a level is TRUE after a branch that is certainly used.
  active <- TRUE
  taken <- FALSE
  for (i in seq_along(lines)) {
    level <- length(active)
    if (kind[[i]] == "") {
      keep[[i]] <- all(active)
      next
    }
    keep[[i]] <- FALSE
    if (kind[[i]] == "endif") {
      if (level > 1L) {
        active <- active[-level]
        taken <- taken[-level]
      }
      next
    }
    value <- switch(kind[[i]],
      ifdef = c_condition(paste0("defined(", trimws(rest[[i]]), ")")),
      ifndef = !c_condition(paste0("defined(", trimws(rest[[i]]), ")")),
      `else` = TRUE,
      c_condition(rest[[i]])
    )
    if (kind[[i]] %in% c("if", "ifdef", "ifndef")) {
      active <- c(active, !isFALSE(value))
      taken <- c(taken, isTRUE(value))
    } else {
      active[[level]] <- !taken[[level]] && !isFALSE(value)
      taken[[level]] <- taken[[level]] || isTRUE(value)
    }
  }
  paste(lines[keep], collapse = "\n")
}

c_api_names <- "\\b(?:_?Py[A-Z]\\w*|_?Py_\\w+|PY_\\w+|METH_\\w+|ob_[a-z]\\w*|tp_[a-z]\\w*|T_[A-Z]+|NPY_\\w+)\\b"

all_matches <- function(pattern, code) unique(regmatches(code, gregexpr(pattern, code, perl = TRUE))[[1L]])

native_file <- function(name) system.file("native", name, package = "pyport", mustWork = TRUE)

# The names of the C API in the code that the converted package does not have.
unsupported_c_api <- function(code) {
  supported <- all_matches("\\b[A-Za-z_]\\w*", c_code_only(read_text(native_file("pyport_python.h"))))
  own <- c(
    sub("^.*\\s", "", all_matches("(?m)^\\s*#\\s*define\\s+\\w+", code)),
    sub("\\s*\\($", "", all_matches("\\b\\w+\\s*\\((?=[^;{}()]*(?:\\([^;{}()]*\\)[^;{}()]*)*\\)\\s*\\{)", code)),
    sub("^\\}\\s*", "", all_matches("\\}\\s*\\w+(?=\\s*;)", code))
  )
  headers <- all_matches("(?m)(?<=^#include <)(?:numpy/[^>\n]+|datetime\\.h|structmember\\.h|frameobject\\.h)", code)
  headers <- c(headers, intersect(local_includes(code), c("datetime.h", "structmember.h", "frameobject.h")))
  types <- if (grepl("\\bPyTypeObject\\s+\\w+\\s*[=;]", code, perl = TRUE)) "PyTypeObject"
  names <- all_matches(c_api_names, code)
  names <- names[!grepl("^PyInit_", names)]
  unique(c(types, headers, setdiff(names, c(supported, own))))
}

# The source files of an extension with the files of the package that they
# include.
extension_files <- function(ext, src_dir) {
  queue <- ext$sources
  files <- character()
  while (length(queue) > 0L) {
    file <- queue[[1L]]
    queue <- queue[-1L]
    if (file %in% files) next
    files <- c(files, file)
    path <- file.path(src_dir, file)
    if (!file.exists(path)) next
    for (name in local_includes(c_code_only(read_text(path)))) {
      places <- vapply(c(dirname(file), ext$include_dirs, "."), function(dir) clean_path(paste0(dir, "/", name)), character(1))
      queue <- c(queue, utils::head(places[file.exists(file.path(src_dir, places))], 1L))
    }
  }
  files
}

# Why a package cannot have an extension, or `NULL`.
extension_problem <- function(ext, src_dir) {
  if (any(vapply(ext[c("sources", "include_dirs", "macros", "libraries")], is.null, logical(1)))) {
    return("`setup.py` computes its build settings")
  }
  libraries <- setdiff(unlist(ext$libraries), c("m", "c"))
  if (length(libraries) > 0L) return(sprintf("it needs the library '%s'", libraries[[1L]]))
  if (any(grepl("^\\.\\.|^[A-Za-z]:", ext$files))) return("it uses files outside the package")
  missing <- ext$files[!file.exists(file.path(src_dir, ext$files))]
  if (length(missing) > 0L) return(sprintf("its source file '%s' does not exist", missing[[1L]]))
  if (any(grepl("\\.pyx$", ext$files))) return("it is written in Cython and has no C code")
  if (ext$cython) return("its C code was made by Cython, which uses the internals of CPython")
  code <- paste(vapply(ext$files, function(file) c_code_only(read_text(file.path(src_dir, file))), character(1)), collapse = "\n")
  names <- unsupported_c_api(c_active_code(code))
  if (length(names) == 0L) return(NULL)
  more <- length(names) - 8L
  sprintf("it uses parts of the C API that a converted package does not have: %s%s", paste(utils::head(names, 8L), collapse = ", "),
          if (more > 0L) sprintf(" and %d more", more) else "")
}

# ---- Building ----

macro_flag <- function(macro) {
  macro <- unlist(macro)
  value <- if (length(macro) < 2L || is.na(macro[[2L]])) "" else paste0("=", macro[[2L]])
  sprintf("'-D%s%s'", macro[[1L]], value)
}

# Writes the folder `src` of a package with the extensions.
write_extensions <- function(extensions, src_dir, out) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  files <- unique(unlist(lapply(extensions, function(ext) ext$files)))
  for (file in files) {
    dir.create(dirname(file.path(out, file)), recursive = TRUE, showWarnings = FALSE)
    write_lf(strsplit(read_text(file.path(src_dir, file)), "\n", fixed = TRUE)[[1L]], file.path(out, file))
  }
  write_lf(readLines(native_file("pyport_python.h"), encoding = "UTF-8"), file.path(out, "Python.h"))
  write_lf(readLines(native_file("pyport_python.c"), encoding = "UTF-8"), file.path(out, "pyport_python.c"))
  number <- seq_along(extensions)
  init <- vapply(extensions, function(ext) paste0("PyInit_", ext$init), character(1))
  write_lf(c(
    "/* Generated by pyport: entry points of the C modules. */",
    "#include \"Python.h\"",
    "",
    sprintf("PyObject *%s(void);", init),
    "",
    sprintf("SEXP pyport_init_%d(SEXP module, SEXP api) {\n  return pyport_module(module, api, %s);\n}\n", number, init),
    "static const R_CallMethodDef entries[] = {",
    sprintf("  {\"pyport_init_%d\", (DL_FUNC)&pyport_init_%d, 2},", number, number),
    "  {\"pyport_call\", (DL_FUNC)&pyport_call, 4},",
    "  {NULL, NULL, 0}",
    "};",
    "",
    "#include <R_ext/Visibility.h>",
    "",
    "void attribute_visible R_init_@package@(DllInfo *dll) {",
    "  R_registerRoutines(dll, NULL, entries, NULL, NULL);",
    "  R_useDynamicSymbols(dll, FALSE);",
    "}"
  ), file.path(out, "pyport_init.c"))
  sources <- unique(unlist(lapply(extensions, function(ext) ext$sources)))
  if (any(grepl("\\.(cc|cpp|cxx)$", sources, ignore.case = TRUE))) {
    write_lf("/* Generated by pyport: makes R link with the C++ compiler. */", file.path(out, "pyport_cpp.cpp"))
    sources <- c(sources, "pyport_cpp.cpp")
  }
  folders <- unique(unlist(lapply(extensions, function(ext) ext$include_dirs)))
  flags <- unique(c("-I.", paste0("-I", folders[nzchar(folders)], recycle0 = TRUE), unlist(lapply(extensions, function(ext) lapply(ext$macros, macro_flag)))))
  write_lf(c(
    paste("PKG_CPPFLAGS =", paste(flags, collapse = " ")),
    paste("OBJECTS =", paste(sub("\\.[A-Za-z]+$", ".o", c("pyport_init.c", "pyport_python.c", sources)), collapse = " "))
  ), file.path(out, "Makevars"))
}

# Names of the functions in the shared library use the name of the package.
name_library <- function(out, r_pkg) {
  path <- file.path(out, "pyport_init.c")
  lines <- readLines(path, encoding = "UTF-8")
  write_lf(gsub("@package@", gsub(".", "_", r_pkg, fixed = TRUE), lines, fixed = TRUE), path)
}

run_shlib <- function(dir, library, files) {
  old <- setwd(dir)
  on.exit(setwd(old))
  output <- suppressWarnings(system2(file.path(R.home("bin"), "R"), c("CMD", "SHLIB", "-o", library, files), stdout = TRUE, stderr = TRUE))
  if (is.null(attr(output, "status"))) NULL else output
}

compiler_works <- function() {
  dir <- tempfile("pyport-cc-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  writeLines("int pyport_one(void) { return 1; }", file.path(dir, "one.c"))
  is.null(run_shlib(dir, paste0("one", .Platform$dynlib.ext), "one.c"))
}

# Compiles the extensions in a temporary folder. The result has the path of the
# library, or the message of the compiler.
compile_extensions <- function(extensions, src_dir, r_pkg) {
  dir <- tempfile("pyport-src-")
  write_extensions(extensions, src_dir, dir)
  name_library(dir, r_pkg)
  library <- paste0(gsub(".", "_", r_pkg, fixed = TRUE), .Platform$dynlib.ext)
  output <- run_shlib(dir, library, "pyport_init.c")
  if (is.null(output)) return(list(library = file.path(dir, library)))
  unlink(dir, recursive = TRUE)
  errors <- grep("error|undefined|multiple definition", output, value = TRUE, ignore.case = TRUE)
  list(message = trimws(utils::head(c(errors, output), 1L)))
}

# Code that registers the C modules.
extension_code <- function(extensions) {
  modules <- Map(function(ext, i) {
    c(
      sprintf("pyrt::py_module(.py_modules, %s, {", deparse_r_str(ext$name)),
      "  pyrt::py_c_module(",
      "    environment(),",
      sprintf("    function(module, api) .Call(pyport_init_%d, module, api),", i),
      "    function(fn, module, args, names) .Call(pyport_call, fn, module, args, names)",
      "  )",
      "})"
    )
  }, extensions, seq_along(extensions))
  c("# Generated by pyport: modules written in C", unlist(modules))
}

# Chooses the extensions that a converted package can have, and compiles them.
# `library` is `NULL` if there is no compiler.
prepare_extensions <- function(src_dir, native_ext, extensions, module_names, r_pkg) {
  diagnostics <- list()
  refuse <- function(name, reason) {
    diagnostics[[length(diagnostics) + 1L]] <<- native_diagnostic(
      sprintf("The C module '%s' is left out: %s. Importing it raises an ImportError.", name, reason)
    )
  }
  made <- vapply(extensions, function(ext) ext$name, character(1))
  for (file in native_ext$pyx_files) {
    c_file <- sub("\\.pyx$", ".c", file, ignore.case = TRUE)
    if (!(c_file %in% native_ext$c_files) && !(paste0(c_file, "pp") %in% native_ext$c_files)) {
      refuse(gsub("/", ".", sub("^src/", "", sub("\\.pyx$", "", file, ignore.case = TRUE)), fixed = TRUE),
             "it is written in Cython and has no C code")
    }
  }
  usable <- list()
  for (ext in extensions) {
    if (ext$name %in% module_names) {
      diagnostics[[length(diagnostics) + 1L]] <- native_diagnostic(
        sprintf("The C module '%s' is left out: the package has a Python module of the same name, which it uses instead.", ext$name)
      )
      next
    }
    ext$files <- if (is.null(ext$sources) || is.null(ext$include_dirs)) character() else extension_files(ext, src_dir)
    problem <- extension_problem(ext, src_dir)
    if (is.null(problem)) usable[[length(usable) + 1L]] <- ext else refuse(ext$name, problem)
  }
  library <- NULL
  if (length(usable) > 0L) {
    built <- compile_extensions(usable, src_dir, r_pkg)
    if (is.null(built$library) && !compiler_works()) {
      diagnostics[[length(diagnostics) + 1L]] <- native_diagnostic(
        "The C code was not checked, because R found no C compiler. Modules that need it at import could not be loaded.",
        "PYPORT_NATIVE_NOT_CHECKED"
      )
    } else {
      if (is.null(built$library)) {
        good <- list()
        for (ext in usable) {
          one <- compile_extensions(c(good, list(ext)), src_dir, r_pkg)
          if (is.null(one$library)) {
            refuse(ext$name, sprintf("it does not compile: %s", one$message))
          } else {
            good <- c(good, list(ext))
            built <- one
          }
        }
        usable <- good
      }
      library <- built$library
    }
  }
  list(extensions = usable, left_out = setdiff(made, vapply(usable, function(ext) ext$name, character(1))),
       library = library, diagnostics = diagnostics)
}
