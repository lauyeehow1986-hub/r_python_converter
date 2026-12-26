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
  supplied <- sys.call(-1L)
  # 0: only positional arguments, 1: also `...`, 2: some have names.
  kind <- .Call(ffi_call_kind, supplied)
  if (kind == 0L || (kind == 1L && !dots_have_names(parent.frame(2L)))) {
    list(...)
    return(invisible(NULL))
  }
  fn_frame <- sys.parent()
  fn_env <- parent.frame()
  arg_names <- supplied_names(supplied, parent.frame(2L))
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
    raise_call_error(sys.function(fn_frame), arg_names)
    fn_name <- if (is.name(supplied[[1L]])) paste0(as.character(supplied[[1L]]), "()") else "function"
    py_raise("TypeError", sprintf("%s got an unexpected keyword argument '%s'", fn_name, kw))
  }

  by_keyword <- keywords[keywords %in% fn_formals]
  # R fills `b` with the `1` of `f(1, a = 2)`; Python has two values for `a`.
  if (any(by_keyword %in% before_dots[seq_len(min(sum(!nzchar(arg_names)), length(before_dots)))])) {
    raise_call_error(sys.function(fn_frame), arg_names)
  }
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

# Names of the arguments in `call`, which was made in the frame `env`; "" for
# unnamed ones.
supplied_names <- function(call, env) {
  args <- as.list(call)[-1L]
  arg_names <- names(args)
  if (is.null(arg_names)) arg_names <- rep("", length(args))
  is_dots <- vapply(args, identical, logical(1), y = quote(...))
  if (!any(is_dots)) return(arg_names)
  arg_names <- as.list(arg_names)
  arg_names[is_dots] <- list(dots_names(env))
  as.character(unlist(arg_names))
}

# The parameters of a generated function, or `NULL` for other functions. Those
# start with their qualified name as a string, which has no effect in R.
# With `lambda`, lambda expressions count too. They have no such string, and are
# recognised by not coming from this package.
python_signature <- function(fn, lambda = FALSE) {
  if (is.primitive(fn)) return(NULL)
  code <- body(fn)
  is_block <- is.call(code) && identical(code[[1L]], quote(`{`)) && length(code) >= 2L
  is_def <- is_block && is.character(code[[2L]])
  if (!is_def && (!lambda || identical(topenv(environment(fn)), package_env))) return(NULL)
  params <- as.list(formals(fn))
  has_default <- !vapply(params, identical, logical(1), y = quote(expr = ))
  names <- as.character(names(params))
  dots <- match("...", names, nomatch = length(names) + 1L)
  # `x <- pyrt::py_split_varargs(...)`, without `pyrt::` in this package.
  is_split <- function(line) {
    is.call(line) && length(line) == 3L && is.call(line[[3L]]) &&
      (identical(line[[3L]][[1L]], quote(pyrt::py_split_varargs)) ||
         identical(line[[3L]][[1L]], quote(py_split_varargs)))
  }
  lines <- if (is_block) as.list(code)[-1L]
  split <- Find(is_split, lines)
  positional <- seq_along(names) < dots
  list(
    qualname = if (is_def) code[[2L]] else "<lambda>",
    names = sub("^[.]pos_", "", names[positional]),
    only_positional = startsWith(names[positional], ".pos_"),
    has_default = has_default[positional],
    keyword_only = names[seq_along(names) > dots],
    keyword_has_default = has_default[seq_along(names) > dots],
    vararg = isTRUE(split[[3L]]$vararg),
    kwarg = isTRUE(split[[3L]]$kwarg),
    # Name of the variable for `*args` or `**kwargs`, given as "args" or "kwargs".
    variable = function(part) {
      source <- call("$", split[[2L]], as.name(part))
      line <- Find(function(line) is.call(line) && length(line) == 3L && identical(line[[3L]], source), lines)
      as.character(line[[2L]])
    },
    default = function(name) {
      name <- names[names %in% c(name, paste0(".pos_", name))]
      eval(params[[name]], environment(fn))
    }
  )
}

quoted_names <- function(names) {
  names <- paste0("'", names, "'")
  n <- length(names)
  if (n < 3L) return(paste(names, collapse = " and "))
  paste0(paste(names[-n], collapse = ", "), ", and ", names[[n]])
}

# What CPython says about a call with these arguments, or `NULL` if the call is
# right or `fn` is not a generated function.
call_error_message <- function(fn, arg_names) {
  sig <- python_signature(fn)
  if (is.null(sig)) return(NULL)
  arg_names <- sub(paste0("^", exact_name_prefix), "", arg_names)
  keywords <- arg_names[nzchar(arg_names)]
  given <- sum(!nzchar(arg_names))
  n <- length(sig$names)
  filled <- sig$names[seq_len(min(given, n))]
  by_name <- c(sig$names[!sig$only_positional], sig$keyword_only)
  complain <- function(fmt, ...) paste0(sig$qualname, "() ", sprintf(fmt, ...))
  plural <- function(count) if (count == 1L) "" else "s"

  for (keyword in keywords) {
    if (keyword %in% by_name) {
      if (keyword %in% filled) return(complain("got multiple values for argument '%s'", keyword))
      filled <- c(filled, keyword)
    } else if (!sig$kwarg) {
      misused <- intersect(sig$names[sig$only_positional], keywords)
      if (length(misused) > 0L) {
        return(complain(
          "got some positional-only arguments passed as keyword arguments: '%s'", paste(misused, collapse = ", ")
        ))
      }
      return(complain("got an unexpected keyword argument '%s'", keyword))
    }
  }
  if (given > n && !sig$vararg) {
    required <- sum(!sig$has_default)
    keyword_given <- sum(sig$keyword_only %in% keywords)
    return(complain(
      "takes %s positional argument%s but %d%s %s given",
      if (required < n) sprintf("from %d to %d", required, n) else n,
      if (required < n) "s" else plural(n),
      given,
      if (keyword_given > 0L) {
        sprintf(" positional argument%s (and %d keyword-only argument%s)", plural(given), keyword_given, plural(keyword_given))
      } else {
        ""
      },
      if (given == 1L && keyword_given == 0L) "was" else "were"
    ))
  }
  missing <- setdiff(sig$names[!sig$has_default], filled)
  kind <- "positional"
  if (length(missing) == 0L) {
    missing <- setdiff(sig$keyword_only[!sig$keyword_has_default], filled)
    kind <- "keyword-only"
  }
  if (length(missing) == 0L) return(NULL)
  complain("missing %d required %s argument%s: %s", length(missing), kind, plural(length(missing)), quoted_names(missing))
}

raise_call_error <- function(fn, arg_names) {
  message <- call_error_message(fn, arg_names)
  if (!is.null(message)) py_raise("TypeError", message)
}

# Evaluates `code` and replaces the errors that R itself raises for wrong
# arguments by those of Python. R does not say which function it was about, so
# this has to look for it while the calls are still on the stack.
with_call_errors <- function(code) {
  withCallingHandlers(code, simpleError = explain_call_error, missingArgError = explain_call_error)
}

explain_call_error <- function(e) {
  message <- conditionMessage(e)
  mentions <- function(...) any(vapply(c(...), function(fmt) grepl(r_msg_pattern(fmt), message), logical(1)))
  if (mentions("argument \"%s\" is missing, with no default")) {
    checks <- which(vapply(seq_len(sys.nframe()), function(i) identical(sys.function(i), py_check_args), logical(1)))
    if (length(checks) == 0L) return(NULL)
    callee <- sys.parents()[[max(checks)]]
    if (callee == 0L) return(NULL)
    caller <- sys.parents()[[callee]]
    env <- if (caller == 0L) globalenv() else sys.frame(caller)
    raise_call_error(sys.function(callee), supplied_names(sys.call(callee), env))
  } else if (is.call(conditionCall(e)) && mentions("unused argument %s", "unused arguments %s")) {
    call <- conditionCall(e)
    # The call was made in one of the frames, most likely the last.
    for (env in rev(sys.frames())) {
      fn <- called_function(call[[1L]], env)
      if (is.function(fn)) raise_call_error(fn, supplied_names(call, env))
    }
  }
  NULL
}

# The function that `expr` stands for in `env`, unless finding it runs code.
called_function <- function(expr, env) {
  if (is.function(expr)) return(expr)
  if (is.symbol(expr)) return(get0(as.character(expr), envir = env, mode = "function"))
  is_lookup <- is.call(expr) && length(expr) == 3L && is.symbol(expr[[2L]]) && is.character(expr[[3L]]) &&
    (identical(expr[[1L]], quote(pyrt::py_method)) || identical(expr[[1L]], quote(pyrt::py_getattr)))
  if (is_lookup) return(tryCatch(eval(expr, env), error = function(e) NULL))
  if (!is.call(expr) || length(expr) != 2L || !identical(expr[[1L]], quote(pyrt::py_callable))) return(NULL)
  # `(lambda x: x)(1)`
  is_lambda <- is.call(expr[[2L]]) && identical(expr[[2L]][[1L]], quote(`function`))
  if (is_lambda) eval(expr[[2L]], env) else called_function(expr[[2L]], env)
}

is_missing_arg <- function(name, env) {
  identical(eval(call("substitute", as.name(name)), env), quote(expr = ))
}

dots_have_names <- function(env) {
  !exists("...", envir = env, inherits = FALSE) || !is.null(eval(quote(...names()), env))
}

# Names of the `...` in frame `env`; "" for unnamed elements.
dots_names <- function(env) {
  if (!exists("...", envir = env, inherits = TRUE)) return(character())
  dots <- eval(quote(as.list(substitute(list(...)))[-1L]), env)
  if (is.null(names(dots))) rep("", length(dots)) else names(dots)
}

#' Read a local variable that may have no value
#'
#' Generated functions use this where Python code may read a variable before it
#' assigns one. R would go on to look for the name outside of the function.
#'
#' @param name Name of the variable.
#' @param env Frame of the function.
#' @returns The value. Raises `UnboundLocalError` if there is none.
#' @examples
#' f <- function(set) {
#'   env <- environment()
#'   if (set) x <- 1L
#'   py_local("x", env)
#' }
#' f(TRUE)
#' try(f(FALSE))
#' @export
py_local <- function(name, env) {
  if (exists(name, envir = env, inherits = FALSE)) return(get(name, envir = env, inherits = FALSE))
  py_raise("UnboundLocalError", sprintf(
    "cannot access local variable '%s' where it is not associated with a value", sub("^[.]py_var_", "", name)
  ))
}

# Python looks for `__call__()` in the class only, so not in `__getattr__()`.
call_method_of <- function(x) {
  cls <- unwrap_cls(.subset2(x, "__class__"))
  hit <- find_in_mro(.subset2(cls, "mro"), "__call__")
  if (hit$found && !is.null(hit$attr)) bind_descriptor(hit$attr, x, cls)
}

#' @rdname py_check_args
#' @export
py_callable <- function(x) {
  if (is.function(x)) return(x)
  if (inherits(x, "pyrt_instance")) {
    fn <- call_method_of(x)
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
  if (name %in% c(py_builtin_names(), unsupported_builtins)) return(py_builtin(name))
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
