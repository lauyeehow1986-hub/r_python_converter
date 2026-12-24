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
#' @param x Value that Python code calls, or the object that has the method `name`.
#' @param name Name of the method.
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
  if (has_dots) {
    is_dots <- vapply(as.list(supplied)[-1L], identical, logical(1), y = quote(...))
    arg_names <- as.list(arg_names)
    arg_names[is_dots] <- list(dots_names(parent.frame(2L)))
    arg_names <- as.character(unlist(arg_names))
  }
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
    if ("..." %in% fn_formals) {
      # Leave the caller with the result of a call that R cannot misread.
      value <- call_with_exact_names(sys.function(fn_frame), fn_formals, before_dots, arg_names, fn_env)
      do.call("return", list(value), envir = fn_env, quote = TRUE)
    }
    fn_name <- if (is.name(supplied[[1L]])) paste0(as.character(supplied[[1L]]), "()") else "function"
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

# R matches the keyword `al` to a parameter `alpha`. Python passes it on in
# `**kwargs`. This repeats the call of `fn` whose frame is `env` with a prefix on
# such keywords; `py_split_varargs()` removes the prefix.
call_with_exact_names <- function(fn, fn_formals, before_dots, arg_names, env) {
  target <- ifelse(arg_names %in% fn_formals, arg_names, "")
  is_partial <- vapply(arg_names, function(nm) {
    nzchar(nm) && !(nm %in% fn_formals) && any(startsWith(setdiff(before_dots, target), nm))
  }, logical(1))
  for (i in which(is_partial)) {
    open <- setdiff(before_dots, target)
    target[[i]] <- open[startsWith(open, arg_names[[i]])][[1L]]
  }
  # Unnamed arguments fill the other parameters in order; `...` takes the rest.
  unnamed <- which(!nzchar(arg_names))
  open <- setdiff(before_dots, target)
  n <- min(length(unnamed), length(open))
  target[unnamed[seq_len(n)]] <- open[seq_len(n)]

  extra <- eval(quote(list(...)), env)
  in_dots <- cumsum(!nzchar(target))
  args <- lapply(seq_along(target), function(i) {
    if (nzchar(target[[i]])) get(target[[i]], envir = env, inherits = FALSE) else extra[[in_dots[[i]]]]
  })
  is_ambiguous <- vapply(arg_names, function(nm) {
    nzchar(nm) && !(nm %in% fn_formals) && any(startsWith(before_dots, nm))
  }, logical(1))
  names(args) <- ifelse(is_ambiguous, paste0(exact_name_prefix, arg_names), arg_names)
  do.call(fn, args, quote = TRUE)
}

exact_name_prefix <- "\001"

is_missing_arg <- function(name, env) {
  identical(eval(call("substitute", as.name(name)), env), quote(expr = ))
}

# Names of the `...` in frame `env`; "" for unnamed elements.
dots_names <- function(env) {
  if (!exists("...", envir = env, inherits = TRUE)) return(character())
  dots <- eval(quote(as.list(substitute(list(...)))[-1L]), env)
  if (is.null(names(dots))) rep("", length(dots)) else names(dots)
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

#' @rdname py_check_args
#' @export
py_method <- function(x, name) {
  fn <- py_getattr(x, name)
  if (is.function(fn)) fn else py_callable(fn)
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
  if (!is.null(env)) return(get(name, envir = env, inherits = FALSE))
  if (name %in% py_builtin_names()) return(py_builtin(name))
  py_raise("NameError", sprintf("name '%s' is not defined", name))
}

# The first environment from `env` outwards that defines `name`, or `NULL`.
module_env_with <- function(name, env) {
  while (!identical(env, emptyenv()) && !identical(env, baseenv()) &&
         !identical(env, globalenv()) && !identical(env, .BaseNamespaceEnv)) {
    if (exists(name, envir = env, inherits = FALSE)) return(env)
    # Behind a module is the namespace of the package, which exports objects of
    # other modules. Python does not see those without an import.
    if (isTRUE(attr(env, "py_module", exact = TRUE))) return(NULL)
    env <- parent.env(env)
  }
  NULL
}
