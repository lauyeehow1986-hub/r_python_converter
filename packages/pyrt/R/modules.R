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
#'   the namespace of the package.
#' * `py_live_exports()` exports global variables that functions reassign.
#'   Reading such an export gives the current value.
#'
#' @param env For `py_modules()`, the namespace of the package. For
#'   `py_import_star()`, the environment to copy the names to. For
#'   `py_live_exports()`, the environment to create the exports in.
#' @param modules Registry created by `py_modules()`.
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
py_modules <- function(env) {
  modules <- new.env(parent = emptyenv())
  modules$package <- env
  modules$registered <- new.env(parent = emptyenv())
  modules
}

#' @rdname py_modules
#' @export
py_module <- function(modules, name, body = NULL, native = FALSE) {
  record <- new.env(parent = emptyenv())
  record$name <- name
  record$body <- substitute(body)
  record$state <- if (native) "loaded" else "new"
  record$env <- if (native) modules$package else new.env(parent = modules$package)
  if (!native) attr(record$env, "py_module") <- TRUE
  record$module <- make_mod_env(`__name__` = name, .target = record$env, .modules = modules)
  class(record$module) <- c("pyrt_package_module", class(record$module))
  assign(name, record, envir = modules$registered)
  invisible(NULL)
}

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
  target <- .subset2(module, ".target")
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
py_load_modules <- function(modules, exports = character()) {
  for (name in module_load_order(modules)) {
    load_module(modules, name, replace = FALSE)
  }
  for (name in names(exports)) {
    assign(name, module_export(modules, exports[[name]], name), envir = modules$package)
  }
  invisible(NULL)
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

load_module <- function(modules, name, replace = TRUE) {
  record <- get0(name, envir = modules$registered, inherits = FALSE)
  if (is.null(record)) {
    if (!is_namespace_package(modules, name)) {
      py_raise("ModuleNotFoundError", sprintf("No module named '%s'", name))
    }
    py_module(modules, name)
    record <- get(name, envir = modules$registered, inherits = FALSE)
  }
  # Modules that import each other see what the other has defined so far.
  if (record$state != "new") return(record)

  record$state <- "loading"
  on.exit(if (record$state == "loading") record$state <- "new")
  assign(".py_mod_env", record$env, envir = record$env)
  assign("__name__", name, envir = record$env)
  assign("__doc__", "", envir = record$env)
  assign("__file__", "", envir = record$env)
  eval(record$body, record$env)
  record$body <- NULL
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
