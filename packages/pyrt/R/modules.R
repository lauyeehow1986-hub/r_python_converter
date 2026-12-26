#' Modules of a converted package
#'
#' Each Python module of a converted package has an environment of its own.
#' As in Python, its code runs when it is first imported. Generated packages
#' register their modules with `py_module()` and then load them.
#'
#' * `py_modules()` creates the registry of a package.
#' * `py_module()` registers a module without running its code.
#' * `py_import_module()` runs the code of a module, unless it has run before,
#'   and returns the module.
#' * `py_import_star()` copies the public names of a module.
#' * `py_load_modules()` imports every module and copies the exported objects to
#'   the namespace of the package. A module that the package itself does not
#'   import, and that raises an error while it loads, is left out: as in Python,
#'   the error appears when code imports that module.
#' * `py_live_exports()` exports global variables that functions reassign.
#'   Reading such an export gives the current value.
#'
#' @param env For `py_modules()`, the namespace of the package. For
#'   `py_import_star()`, the environment to copy the names to. For
#'   `py_live_exports()`, the environment to create the exports in.
#' @param dependencies Named character vector with the converted packages that
#'   this package uses. The names are the Python packages and the values are the
#'   R packages.
#' @param modules Registry created by `py_modules()`.
#' @param path Folder of the installed R package. Its folder `python` has the
#'   data files of the Python package. `""` if there are none.
#' @param name Full name of the module, such as `"pkg.utils"`.
#' @param body Code of the module.
#' @param native `TRUE` for a compiled module, whose functions are in the
#'   namespace of the package.
#' @param top `TRUE` to return the top-level package, as `import pkg.utils`
#'   does, instead of the module itself.
#' @param module A module returned by `py_import_module()`.
#' @param exports Named character vector. The names are the exported objects and
#'   the values are the modules that hold them.
#' @returns `py_modules()` returns the registry and `py_import_module()` returns
#'   a module, whose attributes are available with `$`. The other functions are
#'   called for their side effects and return `NULL` invisibly.
#' @examples
#' modules <- py_modules(environment())
#' py_module(modules, "pkg.utils", {
#'   answer <- 42L
#' })
#' py_import_module(modules, "pkg.utils")$answer
#' @export
py_modules <- function(env, dependencies = character()) {
  modules <- new.env(parent = emptyenv())
  modules$package <- env
  modules$dependencies <- dependencies
  modules$path <- ""
  modules$failed <- character()
  modules$registered <- new.env(parent = emptyenv())
  modules
}

#' @rdname py_modules
#' @export
py_module <- function(modules, name, body = NULL, native = FALSE) {
  record <- new.env(parent = emptyenv())
  record$name <- name
  body <- substitute(body)
  # R loads each variable of an installed package when it is used. Inside of the
  # registry, the code of all modules would load together.
  if (!is.null(body)) assign(code_variable(name), body, envir = modules$package)
  record$state <- if (native) "loaded" else "new"
  record$env <- if (native) modules$package else new.env(parent = modules$package)
  if (!native) attr(record$env, "py_module") <- TRUE
  record$module <- make_mod_env(`__name__` = name, .target = record$env, .modules = modules)
  class(record$module) <- c("pyrt_package_module", class(record$module))
  assign(name, record, envir = modules$registered)
  invisible(NULL)
}

code_variable <- function(name) paste0(".py_code_", name)

#' @rdname py_modules
#' @export
py_import_module <- function(modules, name, top = FALSE) {
  parts <- strsplit(name, ".", fixed = TRUE)[[1L]]
  for (n in seq_along(parts)) {
    record <- load_module(modules, paste(parts[seq_len(n)], collapse = "."))
    if (n == 1L) root <- record$module
  }
  if (top) root else record$module
}

#' @rdname py_modules
#' @export
py_import_star <- function(module, env) {
  target <- if (inherits(module, "pyrt_package_module")) .subset2(module, ".target") else module
  public <- get0("__all__", envir = target, inherits = FALSE)
  public <- if (is.null(public)) {
    grep("^[^_.]", ls(target), value = TRUE)
  } else {
    vapply(py_collect(public), as.character, character(1))
  }
  for (name in public) assign(name, py_import_from(module, name), envir = env)
  invisible(NULL)
}

#' @rdname py_modules
#' @export
py_load_modules <- function(modules, exports = character(), path = "") {
  if (nzchar(path)) {
    # The folder is `inst/python` in the source of the R package.
    folders <- file.path(path, c("python", "inst/python"))
    modules$path <- c(folders[dir.exists(folders)], "")[[1L]]
  }
  for (name in module_load_order(modules)) {
    if (!grepl(".", name, fixed = TRUE)) {
      load_module(modules, name, replace = FALSE)
    } else {
      load_optional_module(modules, name)
    }
  }
  for (name in names(exports)) {
    assign(name, module_export(modules, exports[[name]], name), envir = modules$package)
  }
  invisible(NULL)
}

# Python would import a module of a package only when code asks for it. If the
# import fails here, its warnings are left out, and code that imports the module
# gets them with the error.
load_optional_module <- function(modules, name) {
  held <- list()
  loaded <- tryCatch(
    withCallingHandlers(
      {
        load_module(modules, name, replace = FALSE)
        TRUE
      },
      pyrt_warning = function(w) {
        held[[length(held) + 1L]] <<- w
        tryInvokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      modules$failed[[name]] <- conditionMessage(e)
      FALSE
    }
  )
  if (loaded) for (w in held) warning(w)
}

#' @rdname py_modules
#' @export
py_live_exports <- function(modules, exports, env) {
  for (name in names(exports)) {
    local({
      export <- name
      from <- exports[[name]]
      if (exists(export, envir = env, inherits = FALSE)) rm(list = export, envir = env)
      makeActiveBinding(export, function(value) {
        if (!missing(value)) stop(sprintf("Cannot assign to '%s'.", export), call. = FALSE)
        module_export(modules, from, export)
      }, env)
    })
  }
  invisible(NULL)
}

make_mod_env <- function(...) {
  items <- list(...)
  for (name in names(items)) {
    item <- items[[name]]
    is_plain <- is.function(item) && !is.primitive(item) && length(setdiff(names(attributes(item)), "srcref")) == 0L
    if (is_plain) attr(items[[name]], "__name__") <- name
  }
  env <- list2env(items, parent = emptyenv())
  class(env) <- "pyrt_module"
  env
}

# Modules of the standard library that are converted from their Python source. The
# files in `inst/pystd` have their code, and `pystd-names.R` registers them.
converted_stdlib <- py_modules(environment())

# The folder is `inst/pystd` when the package is loaded from its source.
stdlib_folder <- function() {
  folders <- file.path(getNamespaceInfo(topenv(), "path"), c("pystd", "inst/pystd"))
  folders[dir.exists(folders)][[1L]]
}

module_code <- function(modules, name) {
  if (!identical(modules, converted_stdlib)) return(get0(code_variable(name), envir = modules$package, inherits = FALSE))
  file <- file.path(stdlib_folder(), paste0(name, ".R"))
  parse(file, keep.source = FALSE, encoding = "UTF-8")[[1L]]
}

# Most code of a module runs only once, when it loads. By default, R would first
# compile each class and each loop in it, which takes several times as long as
# running them. Functions are compiled as usual when they are used later.
eval_module <- function(code, env) {
  level <- compiler::enableJIT(0L)
  on.exit(compiler::enableJIT(level))
  eval(code, env)
}

is_converted_stdlib <- function(name) exists(name, envir = converted_stdlib$registered, inherits = FALSE)

# Adds names to a module that R code defines. The converted module `part` has them,
# and it loads when one of them is used.
add_converted_part <- function(module, part, names) {
  for (name in names) {
    local({
      from <- name
      delayedAssign(from, py_getattr(load_module(converted_stdlib, part)$module, from), assign.env = module)
    })
  }
  attr(module, "converted_names") <- c(attr(module, "converted_names", exact = TRUE), names)
  module
}

# The converted module `name` of a module that R code defines, such as
# `urllib.request`, or `NULL`.
converted_submodule <- function(module, name) {
  full <- paste0(get0("__name__", envir = module, inherits = FALSE), ".", name)
  if (is_converted_stdlib(full)) load_module(converted_stdlib, full)$module
}

# Packages come before their modules, as when Python imports them.
# `__main__` is a script: importing the package does not run it.
module_load_order <- function(modules) {
  names <- ls(modules$registered, all.names = TRUE, sorted = FALSE)
  names <- names[!grepl("(^|[.])__main__$", names)]
  names[order(lengths(strsplit(names, ".", fixed = TRUE)), names, method = "radix")]
}

# An export is an attribute of its module or, for submodules, the module itself.
module_export <- function(modules, from, name) {
  record <- get(from, envir = modules$registered, inherits = FALSE)
  if (from %in% names(modules$failed)) {
    # Such a module can work on the system where the package was converted.
    return(function(...) py_raise("ImportError", sprintf("cannot import '%s': %s", from, modules$failed[[from]])))
  }
  if (exists(name, envir = record$env, inherits = FALSE)) {
    get(name, envir = record$env, inherits = FALSE)
  } else {
    record$module
  }
}

# A directory without `__init__.py` is a package as well.
is_namespace_package <- function(modules, name) {
  any(startsWith(ls(modules$registered, all.names = TRUE), paste0(name, ".")))
}

# The registry of the converted package that has the module `name`, or `NULL`.
dependency_modules <- function(modules, name) {
  top <- sub("[.].*$", "", name)
  if (!(top %in% names(modules$dependencies))) return(NULL)
  asNamespace(modules$dependencies[[top]])$.py_modules
}

# Data files of the package are in a folder with its name. `NULL` for a module.
module_folder <- function(modules, name) {
  folder <- file.path(modules$path, gsub(".", "/", name, fixed = TRUE))
  if (nzchar(modules$path) && dir.exists(folder)) return(folder)
  if (is_namespace_package(modules, name)) ""
}

load_module <- function(modules, name, replace = TRUE) {
  record <- get0(name, envir = modules$registered, inherits = FALSE)
  if (is.null(record)) {
    dependency <- dependency_modules(modules, name)
    if (!is.null(dependency)) return(load_module(dependency, name))
    if (!is_namespace_package(modules, name)) {
      py_raise("ModuleNotFoundError", sprintf("No module named '%s'", name))
    }
    py_module(modules, name)
    record <- get(name, envir = modules$registered, inherits = FALSE)
  }
  # Modules that import each other see what the other has defined so far.
  if (record$state != "new") return(record)

  # Python imports the package of a module first, which may import the module.
  package <- sub("[.][^.]*$", "", name)
  if (package != name && exists(package, envir = modules$registered, inherits = FALSE)) {
    load_module(modules, package)
    if (record$state != "new") return(record)
  }

  record$state <- "loading"
  sys_modules()$set(name, record$module)
  on.exit(if (record$state == "loading") {
    record$state <- "new"
    rm(list = ls(record$env, all.names = TRUE), envir = record$env)
    if (sys_modules()$contains(name)) sys_modules()$delitem(name)
  })
  assign(".py_mod_env", record$env, envir = record$env)
  assign("__name__", name, envir = record$env)
  assign("__doc__", "", envir = record$env)
  folder <- module_folder(modules, name)
  file <- if (!nzchar(modules$path)) {
    ""
  } else if (is.null(folder)) {
    paste0(file.path(modules$path, gsub(".", "/", name, fixed = TRUE)), ".py")
  } else {
    file.path(modules$path, gsub(".", "/", name, fixed = TRUE), "__init__.py")
  }
  assign("__file__", native_path(file), envir = record$env)
  if (!is.null(folder)) {
    assign("__path__", py_list(if (nzchar(folder)) list(native_path(folder)) else list()), envir = record$env)
  }
  # Python would have stopped at the import, which other modules may expect.
  code <- module_code(modules, name)
  withCallingHandlers(eval_module(code, record$env), pyrt_exception = function(e) {
    if (is.null(e$unsupported_module) || !is.null(active_exc$current)) return()
    py_raise("ModuleNotFoundError", sprintf("No module named '%s' (pyrt does not support it)", e$unsupported_module))
  })
  record$state <- "loaded"

  parent <- get0(sub("[.][^.]*$", "", name), envir = modules$registered, inherits = FALSE)
  if (grepl(".", name, fixed = TRUE) && !is.null(parent)) {
    child <- sub("^.*[.]", "", name)
    if (replace || !exists(child, envir = parent$env, inherits = FALSE)) {
      assign(child, record$module, envir = parent$env)
    }
  }
  record
}

# The registry that has the module `name`, or `NULL`.
registry_of <- function(modules, name) {
  if (exists(name, envir = modules$registered, inherits = FALSE)) return(modules)
  dependency <- dependency_modules(modules, name)
  if (!is.null(dependency)) return(registry_of(dependency, name))
  if (is_namespace_package(modules, name)) modules
}

# Imports a module whose name is only known when the code runs. The packages of
# the calling code come first, then the modules that were imported before.
dynamic_import <- function(name, package = NULL) {
  name <- need_text(data_of(name), sprintf("module name must be str, not %s", type_label(name)))
  if (startsWith(name, ".")) {
    if (is.null(package)) {
      py_raise("TypeError", sprintf(
        "the 'package' argument is required to perform a relative import for %s", py_repr(name)
      ))
    }
    level <- nchar(sub("^([.]+).*$", "\\1", name))
    parts <- strsplit(data_of(package), ".", fixed = TRUE)[[1L]]
    if (level > length(parts)) py_raise("ImportError", "attempted relative import beyond top-level package")
    rest <- substring(name, level + 1L)
    name <- paste(c(parts[seq_len(length(parts) - level + 1L)], if (nzchar(rest)) rest), collapse = ".")
  }
  if (!nzchar(name)) py_raise("ValueError", "Empty module name")
  for (env in running_modules()) {
    modules <- get0(".py_modules", envir = env)
    if (!is.null(modules) && !is.null(registry_of(modules, name))) return(py_import_module(modules, name))
  }
  loaded <- find_imported(name)
  if (!is.null(loaded)) return(loaded)
  parts <- strsplit(name, ".", fixed = TRUE)[[1L]]
  if (!parts[[1L]] %in% py_stdlib_names()) {
    py_raise("ModuleNotFoundError", sprintf("No module named '%s'", parts[[1L]]))
  }
  module <- py_stdlib(parts[[1L]], strict = TRUE)
  for (part in parts[-1L]) {
    module <- py_getattr(module, part, missing_sentinel_import)
    if (identical(module, missing_sentinel_import)) {
      py_raise("ModuleNotFoundError", sprintf("No module named '%s'", name))
    }
  }
  sys_modules()$set(name, module)
  module
}

py_builtin_import <- function(name, globals = NULL, locals = NULL, fromlist = NULL, level = 0L) {
  if (level > 0L) {
    package <- if (!is.null(globals)) py_getitem(globals, "__name__") else ""
    name <- paste0(strrep(".", level), name)
    return(dynamic_import(name, package))
  }
  module <- dynamic_import(name)
  if (!is.null(fromlist) && py_bool(fromlist)) return(module)
  dynamic_import(sub("[.].*$", "", data_of(name)))
}

# A module that is in `sys.modules` or that an importer in `sys.meta_path` knows,
# or `NULL`.
find_imported <- function(name) {
  modules <- sys_modules()
  if (modules$contains(name)) return(modules$get(name))
  for (finder in py_collect(py_getattr(py_stdlib("sys"), "meta_path"))) {
    spec <- py_getattr(finder, "find_spec")(name, NULL)
    if (is.null(spec)) next
    loader <- py_getattr(spec, "loader")
    module <- py_getattr(loader, "create_module")(spec)
    if (is.null(module)) module <- py_getattr(py_stdlib("types"), "ModuleType")(name)
    modules$set(name, module)
    run_import(function() py_getattr(loader, "exec_module")(module), name)
    return(modules$get(name))
  }
  NULL
}

# Forgets the module `name` if running its code fails.
run_import <- function(run, name) {
  done <- FALSE
  on.exit(if (!done && sys_modules()$contains(name)) sys_modules()$delitem(name))
  run()
  done <- TRUE
}

# `sys.modules`: the modules that were imported so far.
sys_modules <- function() {
  if (is.null(stdlib_cache$.modules)) stdlib_cache$.modules <- py_dict()
  stdlib_cache$.modules
}

# The submodule `attr` of a package, or `NULL`.
import_submodule <- function(module, attr) {
  modules <- .subset2(module, ".modules")
  name <- paste0(.subset2(module, "__name__"), ".", attr)
  if (!exists(name, envir = modules$registered, inherits = FALSE) && !is_namespace_package(modules, name)) return(NULL)
  load_module(modules, name)$module
}

package_module_getattr <- function(mod, attr, default = missing_sentinel) {
  if (identical(attr, "__name__")) return(.subset2(mod, "__name__"))
  target <- .subset2(mod, ".target")
  if (exists(attr, envir = target, inherits = FALSE)) return(get(attr, envir = target, inherits = FALSE))
  # `import http.client` binds `http`, whose module `client` loads when it is used.
  if (identical(.subset2(mod, ".modules"), converted_stdlib)) {
    submodule <- import_submodule(mod, attr)
    if (!is.null(submodule)) return(submodule)
  }
  compute <- get0("__getattr__", envir = target, mode = "function", inherits = FALSE)
  if (!is.null(compute)) {
    if (inherits(default, "pyrt_missing")) return(compute(attr))
    return(tryCatch(compute(attr), AttributeError = function(e) default))
  }
  if (!inherits(default, "pyrt_missing")) return(default)
  py_raise("AttributeError", sprintf("module '%s' has no attribute '%s'", .subset2(mod, "__name__"), attr))
}

#' @export
`$.pyrt_package_module` <- function(x, name) package_module_getattr(x, name)

package_module_setattr <- function(mod, attr, value) {
  target <- .subset2(mod, ".target")
  if (environmentIsLocked(target)) {
    py_raise("NotImplementedError", sprintf(
      "pyrt cannot change '%s' of the compiled module '%s'", attr, .subset2(mod, "__name__")
    ))
  }
  assign(attr, value, envir = target)
}
