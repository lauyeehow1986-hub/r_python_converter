# Helpers that generated functions use to follow Python's calling and name
# lookup rules where R's differ.

#' Python argument passing in generated functions
#'
#' Generated functions keep ordinary R formals and call `py_check_args()` first.
#' It evaluates the arguments in the order in which the caller wrote them (R
#' would evaluate each one on first use, or never). It also rejects keyword
#' names that R matched only partially: `f(val = 1)` must not set `value`.
#'
#' `py_callable()` returns something that R can call with `f(...)`, which
#' instances with a `__call__` method are not.
#'
#' @param ... The formals of the calling function, except `...` itself.
#' @param x Value that Python code calls.
#' @returns `py_check_args()` returns `NULL` invisibly and raises `TypeError`
#'   for missing or partially matched arguments. `py_callable()` returns a
#'   function and raises `TypeError` when `x` cannot be called.
#' @examples
#' f <- function(value, scale = 2L) {
#'   py_check_args(value, scale)
#'   py_mul(value, scale)
#' }
#' f(scale = 3L, value = 2L)
#' try(f(val = 2L))
#' @export
py_check_args <- function(...) {
  fn_frame <- sys.parent()
  supplied <- sys.call(fn_frame)
  has_dots <- any(vapply(as.list(supplied)[-1L], identical, logical(1), y = quote(...)))
  if (is.null(names(supplied)) && !has_dots) {
    list(...)
    return(invisible(NULL))
  }

  fn_env <- parent.frame()
  arg_names <- names(supplied)[-1L]
  if (is.null(arg_names)) arg_names <- rep("", length(supplied) - 1L)
  if (has_dots) arg_names <- c(arg_names, dots_names(parent.frame(2L)))
  keywords <- arg_names[nzchar(arg_names)]
  fn_formals <- names(formals(sys.function(fn_frame)))
  before_dots <- if ("..." %in% fn_formals) {
    fn_formals[seq_len(match("...", fn_formals) - 1L)]
  } else {
    fn_formals
  }

  for (kw in setdiff(keywords, fn_formals)) {
    partial <- before_dots[startsWith(before_dots, kw)]
    if (length(partial) == 0L) next
    fn_name <- if (is.name(supplied[[1L]])) paste0(as.character(supplied[[1L]]), "()") else "function"
    if ("..." %in% fn_formals) {
      py_raise("TypeError", sprintf(
        "%s cannot take keyword '%s': R matches it to the parameter '%s'; pass '%s' by name as well",
        fn_name, kw, partial[[1L]], partial[[1L]]
      ))
    }
    py_raise("TypeError", sprintf("%s got an unexpected keyword argument '%s'", fn_name, kw))
  }

  by_keyword <- keywords[keywords %in% fn_formals]
  if (length(by_keyword) > 0L) {
    # Python evaluates positional arguments first, then keywords as written.
    for (nm in c(setdiff(before_dots, by_keyword), by_keyword)) {
      if (!is_missing_arg(nm, fn_env)) get(nm, envir = fn_env, inherits = FALSE)
    }
  }
  list(...)
  invisible(NULL)
}

is_missing_arg <- function(name, env) {
  identical(eval(call("substitute", as.name(name)), env), quote(expr = ))
}

# Names of the `...` in frame `env`; "" for unnamed elements.
dots_names <- function(env) {
  if (!exists("...", envir = env, inherits = TRUE)) return(character())
  nms <- eval(quote(names(as.list(substitute(list(...)))[-1L])), env)
  if (is.null(nms)) character() else nms
}

#' @rdname py_check_args
#' @export
py_callable <- function(x) {
  if (is.function(x)) return(x)
  if (inherits(x, "pyrt_instance")) {
    fn <- py_getattr_default(x, "__call__", NULL)
    if (!is.null(fn)) return(fn)
  }
  py_raise("TypeError", sprintf("'%s' object is not callable", type_label(x)))
}

#' Look up a module-level name
#'
#' Generated code uses this for names that the converter could not find in the
#' Python source. Only the module and the environments that enclose it are
#' searched. R's own functions are not: a misspelt `lenght` or an unsupported
#' built-in must raise `NameError` rather than find an unrelated R object.
#'
#' @param name Name to look up.
#' @param env Environment of the module.
#' @returns The value of the name. Raises `NameError` if there is none.
#' @examples
#' module <- new.env()
#' module$answer <- 42L
#' py_global("answer", module)
#' try(py_global("question", module))
#' @export
py_global <- function(name, env) {
  env <- module_env_with(name, env)
  if (is.null(env)) py_raise("NameError", sprintf("name '%s' is not defined", name))
  get(name, envir = env, inherits = FALSE)
}

# The first environment from `env` outwards that defines `name`, or `NULL`.
module_env_with <- function(name, env) {
  while (!identical(env, emptyenv()) && !identical(env, baseenv()) &&
         !identical(env, globalenv()) && !identical(env, .BaseNamespaceEnv)) {
    if (exists(name, envir = env, inherits = FALSE)) return(env)
    env <- parent.env(env)
  }
  NULL
}

#' A module of the converted package
#'
#' All modules of a converted package share one R namespace. Generated code uses
#' this function where Python code needs a module as a value, as in
#' `from . import utils; utils.f()`.
#'
#' @param env Environment that holds the names of every module.
#' @param name Full name of the module, such as `"pkg.utils"`.
#' @param submodules Full names of the modules below it.
#' @returns A module object, whose attributes are looked up in `env`.
#' @examples
#' shared <- new.env()
#' shared$answer <- 42L
#' py_getattr(py_package_module(shared, "pkg.utils"), "answer")
#' @export
py_package_module <- function(env, name, submodules = character()) {
  mod <- make_mod_env(`__name__` = name, .target = env, .submodules = submodules)
  class(mod) <- c("pyrt_package_module", class(mod))
  mod
}

# A name defined in a module comes before a submodule of the same name.
package_module_getattr <- function(mod, attr, default = missing_sentinel) {
  if (identical(attr, "__name__")) return(.subset2(mod, "__name__"))
  target <- .subset2(mod, ".target")
  env <- module_env_with(attr, target)
  if (!is.null(env)) return(get(attr, envir = env, inherits = FALSE))
  child <- paste0(.subset2(mod, "__name__"), ".", attr)
  submodules <- .subset2(mod, ".submodules")
  if (child %in% submodules) {
    return(py_package_module(target, child, submodules[startsWith(submodules, paste0(child, "."))]))
  }
  if (!inherits(default, "pyrt_missing")) return(default)
  py_raise("AttributeError", sprintf("module '%s' has no attribute '%s'", .subset2(mod, "__name__"), attr))
}

#' @export
`$.pyrt_package_module` <- function(x, name) package_module_getattr(x, name)

package_module_setattr <- function(mod, attr, value) {
  env <- module_env_with(attr, .subset2(mod, ".target"))
  if (is.null(env)) env <- .subset2(mod, ".target")
  # The names of an installed package cannot change, except those that the
  # converter saw being reassigned.
  if (environmentIsLocked(env) || (exists(attr, envir = env, inherits = FALSE) && bindingIsLocked(attr, env))) {
    py_raise("NotImplementedError", sprintf(
      "pyrt cannot reassign '%s' of module '%s' here", attr, .subset2(mod, "__name__")
    ))
  }
  assign(attr, value, envir = env)
}
