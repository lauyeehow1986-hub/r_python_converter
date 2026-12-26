# Attributes of functions: `f.calls = 0`, `f.__name__` and bound methods.
#
# R copies a function when an attribute of it changes. A Python function that
# gets its first attribute is therefore stored again under its own name, now
# with an environment that holds its attributes and that all later copies share.

#' Name a Python function
#'
#' Generated code calls `py_function()` for the functions of a package that
#' reads names or docstrings, such as `f.__name__`.
#'
#' @param fn A function.
#' @param name,qualname Values for `__name__` and `__qualname__`.
#' @param doc The docstring, or `NULL`.
#' @param annotate `NULL`, or a function that gives the annotations as a `dict`.
#'   Its argument tells whether annotations in quotes are wanted as types.
#' @returns `fn` with these attributes.
#' @examples
#' f <- py_function(function(x) x, "f", doc = "Return x.")
#' py_getattr(f, "__name__")
#' @export
py_function <- function(fn, name, qualname = name, doc = NULL, annotate = NULL) {
  attr(fn, "__name__") <- name
  attr(fn, "__qualname__") <- qualname
  attr(fn, "__doc__") <- doc
  attr(fn, ".py_annotate") <- remember_annotations(annotate)
  fn
}

# Python writes these in C, so that they accept no attributes.
is_builtin_function <- function(x) {
  is.primitive(x) || is.character(attr(x, "py_c_function", exact = TRUE)) || (is.function(x) && !is.object(x) && identical(environment(x), topenv()))
}

builtin_function_names <- c(
  "len", "repr", "isinstance", "issubclass", "getattr", "setattr", "hasattr", "delattr", "iter", "next", "aiter", "anext", "print",
  "sorted", "min", "max", "sum", "all", "any", "abs", "divmod", "pow", "round", "ord", "chr", "hex", "oct", "bin",
  "ascii", "callable", "hash", "id", "vars", "dir", "open", "input", "compile", "format",
  "__import__"
)

# Name under which `py_builtin()` gives `fn`, or `NULL`.
builtin_function_name <- function(fn) {
  home <- attr(fn, "py_c_function", exact = TRUE)
  if (is.character(home)) return(home[[2L]])
  for (name in builtin_function_names) if (identical(py_builtin(name), fn)) return(name)
  NULL
}

# Modules that are written in C in CPython, with the functions in them that are not.
c_modules <- list(
  math = NULL, operator = NULL, `_operator` = NULL, bisect = NULL, struct = NULL, select = NULL, time = NULL,
  binascii = NULL, zlib = NULL, unicodedata = NULL, gc = NULL, `_socket` = NULL, `_csv` = NULL, sys = NULL,
  heapq = c("merge", "nlargest", "nsmallest"),
  os = c(
    "makedirs", "removedirs", "renames", "walk", "fwalk", "get_exec_path", "fdopen", "popen", "fsencode", "fsdecode",
    "getenv", "getenvb", "add_dll_directory"
  )
)

# Names that a C function has in several places, such as `operator.__and__`.
c_function_name <- function(name, module) {
  aliases <- c(bisect = "bisect_right", insort = "insort_right", process_cpu_count = "cpu_count")
  if (name %in% names(aliases)) return(aliases[[name]])
  if (!grepl("^__.*__$", name)) return(name)
  plain <- gsub("^__|__$", "", name)
  if (exists(paste0(plain, "_"), envir = module, inherits = FALSE)) paste0(plain, "_") else plain
}

# The attribute `py_c_function` has the module and the name of the function.
mark_c_functions <- function(module, name) {
  if (!(name %in% names(c_modules))) return(invisible(module))
  home <- switch(name,
    operator = , bisect = , heapq = , struct = paste0("_", name),
    os = if (.Platform$OS.type == "windows") "nt" else "posix",
    name
  )
  for (item in setdiff(ls(module, all.names = TRUE), c_modules[[name]])) {
    fn <- get(item, envir = module)
    if (is.function(fn) && !is.primitive(fn) && !is.object(fn)) {
      attr(fn, "py_c_function") <- c(home, c_function_name(item, module))
      assign(item, fn, envir = module)
    }
  }
  if (name == "bisect") {
    assign("bisect", get("bisect_right", envir = module), envir = module)
    assign("insort", get("insort_right", envir = module), envir = module)
  }
  invisible(module)
}

# A callable object that does not become a method.
c_callable <- function(fn) structure(fn, py_c_function = TRUE)

package_env <- topenv()

# As in Python, a class does not turn C functions or bound methods into methods.
becomes_method <- function(fn) {
  if (!is.null(attr(fn, "py_c_function", exact = TRUE)) || identical(body(fn), bound_method_body)) return(FALSE)
  if (is_method_of_builtin(fn)) return(FALSE)
  # Functions of Python code are not in the namespace of this package.
  if (!is.primitive(fn) && !identical(environment(fn), package_env)) return(TRUE)
  is.null(builtin_function_name(fn))
}

# Is `fn` a method that belongs to a string, a container or an iterator already,
# such as `[].append`?
# A quick test for most functions of Python code: no attributes, and an
# environment that this package did not make.
is_python_function <- function(fn) {
  if (typeof(fn) != "closure" || !is.null(attributes(fn))) return(FALSE)
  env <- environment(fn)
  !identical(env, package_env) && !identical(env, emptyenv()) && !identical(parent.env(env), package_env)
}

is_method_of_builtin <- function(fn) {
  if (!is.null(attr(fn, "__self__", exact = TRUE))) return(TRUE)
  env <- environment(fn)
  if (is.null(env) || identical(env, package_env) || !identical(parent.env(env), package_env)) return(FALSE)
  owner <- get0("self", envir = env, inherits = FALSE)
  inherits(owner, "pyrt_container") ||
    (is.character(get0("s", envir = env, inherits = FALSE)) && exists("method", envir = env, inherits = FALSE))
}

# ---- Bound methods -----------------------------------------------------------

bound_method <- function(func, self) {
  force(func)
  force(self)
  function(...) func(self, ...)
}

bound_method_body <- quote(func(self, ...))

is_bound_method <- function(x) {
  is.function(x) && !is.primitive(x) && !is.object(x) && identical(body(x), bound_method_body)
}

method_func <- function(x) get("func", envir = environment(x), inherits = FALSE)
method_self <- function(x) get("self", envir = environment(x), inherits = FALSE)

# `a.m == a.m`: two objects in Python as well.
same_method <- function(x, y) {
  py_is(method_self(x), method_self(y)) && identical(method_func(x), method_func(y))
}

# ---- Attributes --------------------------------------------------------------

function_store <- function(fn) attr(fn, "py_attrs", exact = TRUE)

# Attribute of a function as `list(found, value)`.
function_getattr <- function(fn, name) {
  hit <- function(value) list(found = TRUE, value = value)
  store <- function_store(fn)
  if (!is.null(store) && exists(name, envir = store, inherits = FALSE)) return(hit(get(name, envir = store)))
  if (name %in% c("py_attrs", ".py_annotate")) return(list(found = FALSE, value = NULL))
  value <- attr(fn, name, exact = TRUE)
  if (!is.null(value)) return(hit(value))
  if (is_bound_method(fn)) {
    if (name == "__self__") return(hit(method_self(fn)))
    if (name == "__func__") return(hit(method_func(fn)))
    if (name %in% c("__reduce__", "__reduce_ex__")) {
      parts <- list(method_self(fn), function_getattr(method_func(fn), "__name__")$value)
      return(hit(function(...) py_tuple(list(py_builtin("getattr"), py_tuple(parts)))))
    }
    if (name != "__call__") return(function_getattr(method_func(fn), name))
  }
  switch(name,
    `__call__` = return(hit(fn)),
    `__name__` = if (is_builtin_function(fn)) {
      return(hit(builtin_function_name(fn)))
    } else if (!is.null(sig <- python_signature(fn))) {
      return(hit(sub("^.*[.]", "", sig$qualname)))
    },
    `__dict__` = if (!is_builtin_function(fn)) return(hit(function_dict(fn))),
    # `py_function()` records the name together with the docstring.
    `__doc__` = if (!is.null(attr(fn, "__name__", exact = TRUE))) return(hit(NULL)),
    `__module__` = {
      home <- attr(fn, "py_c_function", exact = TRUE)
      if (is.character(home)) return(hit(home[[1L]]))
      if (is_builtin_function(fn)) return(hit("builtins"))
      module <- get0("__name__", envir = environment(fn), mode = "character")
      if (!is.null(module) && nzchar(module)) return(hit(module))
      known <- stdlib_home(fn)
      return(hit(if (is.null(known)) "__main__" else known))
    },
    `__get__` = if (!is_builtin_function(fn)) {
      return(hit(function(instance, owner = NULL) if (is.null(instance)) fn else bound_method(fn, instance)))
    },
    `__qualname__` = {
      sig <- if (!is_builtin_function(fn)) python_signature(fn)
      return(if (is.null(sig)) function_getattr(fn, "__name__") else hit(sig$qualname))
    },
    `__globals__` = if (is.environment(globals <- get0(".py_mod_env", envir = environment(fn)))) {
      return(hit(py_globals(globals)))
    },
    `__annotations__` = if (!is_builtin_function(fn)) return(hit(annotations_of(fn))),
    `__defaults__` = ,
    `__kwdefaults__` = ,
    `__code__` = if (!is_builtin_function(fn) && !is.null(sig <- python_signature(fn, lambda = TRUE))) {
      return(hit(switch(name,
        `__defaults__` = {
          given <- sig$names[sig$has_default]
          if (length(given) > 0L) py_tuple(lapply(given, sig$default))
        },
        `__kwdefaults__` = {
          given <- sig$keyword_only[sig$keyword_has_default]
          if (length(given) > 0L) py_dict(lapply(given, function(key) list(key, sig$default(key))))
        },
        `__code__` = code_object(fn, sig)
      )))
    }
  )
  list(found = FALSE, value = NULL)
}

# The loaded module of the standard library that has the function `fn`, or `NULL`.
stdlib_home <- function(fn) {
  name <- attr(fn, "__name__", exact = TRUE)
  if (is.null(name)) return(NULL)
  for (home in ls(stdlib_cache)) {
    module <- get(home, envir = stdlib_cache)
    if (!is.environment(module) || name %in% attr(module, "converted_names", exact = TRUE)) next
    if (py_is(get0(name, envir = module, inherits = FALSE), fn)) return(home)
  }
  NULL
}

# Attributes of functions that are not in `__dict__`.
function_fields <- c("__name__", "__qualname__", "__doc__", "__module__", "__defaults__", "__kwdefaults__")

function_dict <- function(fn) {
  out <- py_dict()
  store <- function_store(fn)
  if (is.null(store)) return(out)
  for (name in rev(ls(store, all.names = TRUE, sorted = FALSE))) {
    if (!(name %in% function_fields)) out$set(name, get(name, envir = store))
  }
  out
}

# `expr` is the code that gave `fn` in the frame `env`.
function_setattr <- function(fn, name, value, expr, env) {
  if (is_builtin_function(fn) || is_bound_method(fn)) {
    py_raise("AttributeError", sprintf("'%s' object has no attribute '%s' and no __dict__ for setting new attributes", type_label(fn), name))
  }
  store <- function_store(fn)
  if (is.null(store)) {
    # Without a hash table, R lists the variables in reverse order of creation.
    store <- new.env(hash = FALSE, parent = emptyenv())
    old <- fn
    attr(fn, "py_attrs") <- store
    replace_function(expr, env, old, fn)
  }
  assign(name, value, envir = store)
  invisible(NULL)
}

# Stores `new` wherever the code `expr` found the function `old`.
replace_function <- function(expr, env, old, new) {
  if (is.symbol(expr)) {
    name <- as.character(expr)
    origin <- NULL
    while (!identical(env, emptyenv()) && !exists(name, envir = env, inherits = FALSE)) env <- parent.env(env)
    if (identical(env, emptyenv())) return(invisible(NULL))
    # An argument is also known under the name that the caller has for it.
    frame <- which(vapply(sys.frames(), identical, logical(1), env))
    if (length(frame) > 0L && name %in% names(formals(sys.function(frame[[1L]])))) {
      origin <- eval(call("substitute", expr), env)
      caller <- sys.parents()[[frame[[1L]]]]
      caller <- if (caller == 0L) globalenv() else sys.frame(caller)
    }
    if (bindingIsLocked(name, env)) refuse_unsupported("setting an attribute of a function of another package")
    if (identical(get(name, envir = env), old)) assign(name, new, envir = env)
    if (is.language(origin) && !identical(origin, expr)) replace_function(origin, caller, old, new)
    if (is.symbol(origin) && identical(origin, expr) && !identical(caller, env)) {
      replace_function(origin, caller, old, new)
    }
  } else if (is.call(expr) && length(expr) == 3L && is.character(expr[[3L]])) {
    called <- expr[[1L]]
    if (is.call(called)) called <- called[[3L]]
    if (identical(called, quote(py_getattr))) {
      owner <- eval(expr[[2L]], env)
      if (inherits(owner, "pyrt_class")) {
        dict <- cls_field(owner, "dict")
        if (identical(dict[[expr[[3L]]]], old)) set_class_attr(owner, expr[[3L]], new)
      } else if (inherits(owner, c("pyrt_instance", "pyrt_package_module"))) {
        py_setattr(owner, expr[[3L]], new)
      }
    }
  }
  invisible(NULL)
}

function_delattr <- function(fn, name) {
  store <- function_store(fn)
  if (is.null(store) || !exists(name, envir = store, inherits = FALSE)) {
    py_raise("AttributeError", sprintf("'%s' object has no attribute '%s'", type_label(fn), name))
  }
  rm(list = name, envir = store)
}

# `functools.wraps()`: `fn` with the attributes of `wrapped`.
wrapper_assignments <- c("__module__", "__name__", "__qualname__", "__doc__", "__annotate__", "__type_params__")

update_wrapper <- function(fn, wrapped, assigned = NULL, updated = NULL, expr = NULL, env = NULL) {
  assigned <- if (is.null(assigned)) wrapper_assignments else as.character(py_collect(assigned))
  updated <- if (is.null(updated)) "__dict__" else as.character(py_collect(updated))
  if (inherits(fn, "pyrt_instance")) return(update_wrapper_object(fn, wrapped, assigned, updated))
  if (!is.function(fn) || is_builtin_function(fn)) return(fn)
  store <- function_store(fn)
  if (is.null(store)) {
    store <- new.env(hash = FALSE, parent = emptyenv())
    old <- fn
    attr(fn, "py_attrs") <- store
    # `update_wrapper(f, g)` changes `f` itself, also when its result is not used.
    if (!is.null(expr)) replace_function(expr, env, old, fn)
  }
  for (name in setdiff(assigned, c("__annotate__", "__type_params__"))) {
    value <- py_getattr(wrapped, name, missing_sentinel_import)
    if (!identical(value, missing_sentinel_import)) assign(name, value, envir = store)
  }
  annotate <- annotate_of(wrapped)
  if (!is.null(annotate) && any(c("__annotate__", "__annotations__") %in% assigned)) {
    attr(fn, ".py_annotate") <- annotate
  }
  if (is.function(wrapped) && "__dict__" %in% updated) {
    own <- function_dict(wrapped)
    for (key in own$.keys) assign(key, own$get(key), envir = store)
  }
  assign("__wrapped__", wrapped, envir = store)
  fn
}

# The same for an object that acts as a function.
update_wrapper_object <- function(object, wrapped, assigned, updated) {
  for (name in setdiff(assigned, c("__annotate__", "__type_params__"))) {
    value <- py_getattr(wrapped, name, missing_sentinel_import)
    if (!identical(value, missing_sentinel_import)) py_setattr(object, name, value)
  }
  for (name in updated) {
    fields <- py_getattr(wrapped, name, NULL)
    if (!is.null(fields)) py_getattr(py_getattr(object, name), "update")(fields)
  }
  py_setattr(object, "__wrapped__", wrapped)
  object
}

# ---- `property`, `staticmethod` and `classmethod` as objects ------------------

descriptor_type_name <- function(x) {
  for (name in descriptor_types) if (inherits(x, paste0("pyrt_", name))) return(name)
  NULL
}

# `property.__doc__` is the documentation of the getter by default.
property_doc <- function(fget, doc = NULL) {
  if (is.null(doc) && is.function(fget)) attr(fget, "__doc__", exact = TRUE) else doc
}

is_abstract_member <- function(x) {
  if (is.null(x)) return(FALSE)
  if (inherits(x, "pyrt_instance")) return(py_bool(py_getattr(x, "__isabstractmethod__", FALSE)))
  if (inherits(x, "pyrt_property")) {
    return(is_abstract_member(x$fget) || is_abstract_member(x$fset) || is_abstract_member(x$fdel))
  }
  if (inherits(x, c("pyrt_staticmethod", "pyrt_classmethod"))) x <- x$fn
  is.function(x) && isTRUE(function_getattr(x, "__isabstractmethod__")$value)
}

# Methods and attributes of the descriptor types, for `builtin_methods()`.
descriptor_methods <- function(name) {
  dict <- list(
    `__get__` = function(self, instance, owner = NULL) {
      bind_descriptor(data_of(self), instance, if (is.null(owner)) unwrap_cls(py_type(instance)) else unwrap_cls(owner))
    },
    `__isabstractmethod__` = py_property(function(self) is_abstract_member(data_of(self)))
  )
  if (name != "property") {
    inner <- py_property(function(self) data_of(self)$fn)
    if (name == "staticmethod") dict[["__call__"]] <- function(.self, ...) data_of(.self)$fn(...)
    return(c(dict, list(`__func__` = inner, `__wrapped__` = inner)))
  }
  part <- function(field) {
    force(field)
    py_property(function(self) data_of(self)[[field]])
  }
  changed <- function(field) {
    force(field)
    function(self, fn) {
      prop <- data_of(self)
      prop[field] <- list(fn)
      out <- py_property(prop$fget, prop$fset, prop$fdel, prop$`__doc__`)
      if (inherits(self, "pyrt_instance")) {
        py_getattr(self, "__class__")(prop$fget, prop$fset, prop$fdel, prop$`__doc__`)
      } else {
        out
      }
    }
  }
  c(dict, list(
    `__set__` = function(self, instance, value) {
      property_set(data_of(self), instance, value)
      py_none()
    },
    `__delete__` = function(self, instance) {
      property_delete(data_of(self), instance)
      py_none()
    },
    fget = part("fget"), fset = part("fset"), fdel = part("fdel"),
    getter = changed("fget"), setter = changed("fset"), deleter = changed("fdel")
  ))
}

property_text <- function(instance, name) {
  sprintf("property%s of '%s' object", if (is.null(name)) "" else sprintf(" '%s'", name), type_label(instance))
}

property_set <- function(prop, instance, value, name = NULL) {
  if (is.null(prop$fset)) {
    py_raise("AttributeError", paste(property_text(instance, name), "has no setter"))
  }
  prop$fset(instance, value)
}

property_delete <- function(prop, instance, name = NULL) {
  if (is.null(prop$fdel)) {
    py_raise("AttributeError", paste(property_text(instance, name), "has no deleter"))
  }
  prop$fdel(instance)
}
