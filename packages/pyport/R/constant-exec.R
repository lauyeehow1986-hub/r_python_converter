# `exec("...")` with constant text, in the code of a module, runs that text in
# the module. The converter puts its statements in place of the call. Any other
# use of `exec()` stays, and raises an error when it runs.

inline_constant_exec <- function(tree) {
  if (!identical(tree$kind, "Module")) return(tree)
  names <- names_of_exec(tree)
  if (length(names) == 0L) return(tree)
  inline_exec_calls(tree, names)
}

# The names that mean `exec` in a module: `exec` itself unless the module sets
# it, and names set by `name = getattr(module, "exec")`. Code for Python 2 often
# defines such a name as a function in another branch.
names_of_exec <- function(tree) {
  aliases <- unlist(lapply(find_nodes(tree, "Assign"), function(node) {
    target <- node$targets[[1L]]
    if (length(node$targets) == 1L && target$kind == "Name" && is_exec_lookup(node$value)) target$id
  }))
  bound <- analyze_python(tree)$scope$locals
  others <- unlist(lapply(find_nodes(tree, c("Assign", "AugAssign", "AnnAssign", "For", "NamedExpr")), function(node) {
    targets <- if (is.null(node$targets)) list(node$target) else node$targets
    if (is_exec_lookup(node$value)) return(NULL)
    unlist(lapply(targets, function(target) lapply(find_nodes(target, "Name"), `[[`, "id")))
  }))
  c(if (!("exec" %in% bound)) "exec", setdiff(aliases, others))
}

is_exec_lookup <- function(node) {
  if (!is_py_ast(node)) return(FALSE)
  if (node$kind == "Name") return(node$id == "exec")
  if (node$kind == "Attribute") return(node$attr == "exec" && is_py_ast(node$value, "Name") && node$value$id == "builtins")
  node$kind == "Call" && is_py_ast(node$func, "Name") && node$func$id == "getattr" && length(node$args) >= 2L &&
    identical(node$args[[2L]]$value, "exec")
}

inline_exec_calls <- function(node, names) {
  for (field in c("body", "orelse", "finalbody")) {
    if (length(node[[field]]) == 0L || is_py_ast(node[[field]])) next
    node[[field]] <- unlist(lapply(node[[field]], function(statement) {
      code <- constant_exec_code(statement, names)
      if (!is.null(code)) return(code)
      if (statement$kind %in% c("FunctionDef", "AsyncFunctionDef", "ClassDef")) return(list(statement))
      list(inline_exec_calls(statement, names))
    }), recursive = FALSE)
  }
  if (length(node$handlers) > 0L) node$handlers <- lapply(node$handlers, inline_exec_calls, names)
  node
}

# The statements that a call of `exec()` runs, or `NULL` when they are not known.
constant_exec_code <- function(statement, names) {
  if (statement$kind != "Expr" || !is_py_ast(statement$value, "Call")) return(NULL)
  call <- statement$value
  if (!is_py_ast(call$func, "Name") || !(call$func$id %in% names)) return(NULL)
  if (length(call$args) != 1L || length(call$keywords) > 0L || !is_py_ast(call$args[[1L]], "Constant")) return(NULL)
  text <- call$args[[1L]]$value
  if (!is.character(text) || length(text) != 1L) return(NULL)
  tree <- tryCatch(parse_python(text), pyport_syntax_error = function(e) NULL)
  if (length(tree$body) == 0L) return(NULL)
  tree$body
}
