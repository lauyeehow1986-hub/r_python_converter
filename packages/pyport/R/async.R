# `async` and `await`.
#
# A coroutine is a generator that belongs to an object of its own kind. The
# functions here rewrite the syntax tree so that the rest of the converter only
# sees generators: `await x` becomes `yield from pyrt::py_await(x)`, and
# `async for`, `async with` and asynchronous comprehensions become the
# statements that Python defines them by. A node of the kind `RuntimeCall`
# stands for a call to a function of 'pyrt'.

lower_async <- function(tree) {
  count <- 0L
  new_name <- function() {
    count <<- count + 1L
    paste0(".py_async_", count)
  }
  # Whether the function around the current node is an asynchronous generator.
  in_generator <- FALSE

  lower <- function(node) {
    if (is.list(node) && !is_py_ast(node)) {
      if (length(node) > 0L && all(vapply(node, is_statement, logical(1)))) return(lower_body(node))
      node[] <- lapply(node, lower)
      return(node)
    }
    if (!is_py_ast(node)) return(node)
    if (node$kind %in% c("FunctionDef", "AsyncFunctionDef", "Lambda")) return(lower_function(node))
    if (node$kind == "ClassDef") {
      outer <- in_generator
      on.exit(in_generator <<- outer)
      in_generator <<- FALSE
    }
    for (field in setdiff(names(node), "kind")) {
      if (is.list(node[[field]])) node[[field]] <- lower(node[[field]])
    }
    switch(node$kind,
      Await = async_wait(node$value, attr(node, "loc")),
      Yield = if (in_generator) replace_field(node, "value", runtime_call("py_async_value", node$value)) else node,
      node
    )
  }

  lower_function <- function(node) {
    # Defaults and decorators belong to the code around the function.
    outer <- in_generator
    node$args <- lower(node$args)
    if (!is.null(node$decorator_list)) node$decorator_list <- lower(node$decorator_list)
    is_async <- node$kind == "AsyncFunctionDef"
    in_generator <<- is_async && ast_has_yield(node$body)
    if (is_async) {
      node <- set_kind(node, "FunctionDef")
      node$async <- if (in_generator) "py_async_generator" else "py_coroutine"
    }
    node$body <- lower(node$body)
    in_generator <<- outer
    node
  }

  # Asynchronous comprehensions become functions in front of the statement.
  lower_body <- function(stmts) {
    out <- list()
    for (stmt in stmts) {
      found <- if (has_async_parts(stmt)) take_comprehensions(stmt, new_name) else list(defs = list(), node = stmt)
      expanded <- switch(found$node$kind,
        AsyncWith = expand_async_with(found$node, new_name),
        AsyncFor = expand_async_for(found$node, new_name),
        list(found$node)
      )
      parts <- c(found$defs, expanded)
      for (part in parts) {
        # An expansion can hold further `async` statements.
        out[[length(out) + 1L]] <- lower(part)
      }
    }
    out
  }
  lower(tree)
}

statement_kinds <- c(
  "FunctionDef", "AsyncFunctionDef", "ClassDef", "Return", "Delete", "Assign", "TypeAlias", "AugAssign", "AnnAssign",
  "For", "AsyncFor", "While", "If", "With", "AsyncWith", "Match", "Raise", "Try", "TryStar", "Assert", "Import",
  "ImportFrom", "Global", "Nonlocal", "Expr", "Pass", "Break", "Continue"
)

is_statement <- function(node) is_py_ast(node, statement_kinds)

runtime_call <- function(fn, ..., .loc = NULL) {
  ast_node("RuntimeCall", fn = fn, args = list(...), .loc = .loc)
}

async_wait <- function(value, loc = NULL) {
  ast_node("YieldFrom", value = runtime_call("py_await", value), .loc = loc)
}

set_kind <- function(node, kind) {
  node$kind <- kind
  class(node) <- c(paste0("py_ast_", kind), "py_ast_node")
  node
}

load_name <- function(id) ast_node("Name", id = id, ctx = ast_op("Load"))

assign_name <- function(target, value, loc = NULL) {
  if (is.character(target)) target <- ast_node("Name", id = target, ctx = ast_op("Store"))
  ast_node("Assign", targets = list(target), value = value, .loc = loc)
}

none_node <- function() ast_node("Constant", value = NULL, ctype = "NoneType")
bool_node <- function(value) ast_node("Constant", value = value, ctype = "bool")

# Whether `node` has `await` or `async` outside of the functions in it.
has_async_parts <- function(node) {
  if (is.list(node) && !is_py_ast(node)) return(any(vapply(node, has_async_parts, logical(1))))
  if (!is_py_ast(node)) return(FALSE)
  if (node$kind %in% c("Await", "AsyncFor", "AsyncWith")) return(TRUE)
  if (is_py_ast(node, "comprehension") && isTRUE(node$is_async == 1L)) return(TRUE)
  if (node$kind %in% c("FunctionDef", "AsyncFunctionDef", "ClassDef", "Lambda")) return(FALSE)
  any(vapply(node[names(node) != "kind"], has_async_parts, logical(1)))
}

# with EXPR as TARGET: the expansion in "The async with statement" of the
# language reference.
expand_async_with <- function(stmt, new_name) {
  loc <- attr(stmt, "loc")
  item <- stmt$items[[1L]]
  body <- stmt$body
  if (length(stmt$items) > 1L) {
    inner <- stmt
    inner$items <- stmt$items[-1L]
    body <- list(inner)
  }
  manager <- new_name()
  exit <- new_name()
  value <- new_name()
  open <- new_name()
  error <- new_name()
  leave <- function(...) async_wait(runtime_call("py_async_exit", load_name(exit), ...), loc)
  negated <- function(e) ast_node("UnaryOp", op = ast_op("Not"), operand = e)
  handler <- ast_node(
    "ExceptHandler",
    type = runtime_call("py_builtin", ast_node("Constant", value = "BaseException", ctype = "str")), name = error,
    body = list(
      assign_name(open, bool_node(FALSE)),
      ast_node("If", test = negated(leave(load_name(error))), body = list(
        ast_node("Raise", exc = NULL, cause = NULL, .loc = loc)
      ), orelse = list())
    )
  )
  if (!is.null(item$optional_vars)) body <- c(list(assign_name(item$optional_vars, load_name(value), loc)), body)
  guarded <- ast_node("Try", body = body, handlers = list(handler), orelse = list(), finalbody = list(), .loc = loc)
  list(
    assign_name(manager, item$context_expr, loc),
    assign_name(exit, runtime_call("py_async_exit_method", load_name(manager)), loc),
    assign_name(value, async_wait(runtime_call("py_async_enter", load_name(manager)), loc), loc),
    assign_name(open, bool_node(TRUE)),
    ast_node("Try", body = list(guarded), handlers = list(), orelse = list(), finalbody = list(
      ast_node("If", test = load_name(open), body = list(ast_node("Expr", value = leave())), orelse = list())
    ), .loc = loc)
  )
}

expand_async_for <- function(stmt, new_name) {
  loc <- attr(stmt, "loc")
  iterator <- new_name()
  step <- new_name()
  more <- runtime_call("py_async_more", ast_node(
    "NamedExpr",
    target = ast_node("Name", id = step, ctx = ast_op("Store")),
    value = ast_node("YieldFrom", value = runtime_call("py_async_step", load_name(iterator)), .loc = loc)
  ))
  list(
    assign_name(iterator, runtime_call("py_async_iter", stmt$iter), loc),
    ast_node("While", test = more, body = c(
      list(assign_name(stmt$target, runtime_call("py_async_item", load_name(step)), loc)), stmt$body
    ), orelse = stmt$orelse, .loc = loc)
  )
}

comprehension_kinds <- c("ListComp", "SetComp", "DictComp", "GeneratorExp")

# Replaces the outermost comprehensions of a statement that are asynchronous,
# not those in the statements inside of it.
take_comprehensions <- function(stmt, new_name) {
  defs <- list()
  walk <- function(node) {
    if (is.list(node) && !is_py_ast(node)) {
      node[] <- lapply(node, walk)
      return(node)
    }
    if (!is_py_ast(node) || is_statement(node) || node$kind == "Lambda") return(node)
    if (node$kind %in% comprehension_kinds && is_async_comprehension(node)) {
      part <- comprehension_function(node, new_name, walk(node$generators[[1L]]$iter))
      defs[[length(defs) + 1L]] <<- part$def
      return(part$call)
    }
    walk_fields(node)
  }
  walk_fields <- function(node) {
    for (field in setdiff(names(node), "kind")) if (is.list(node[[field]])) node[[field]] <- walk(node[[field]])
    node
  }
  if (is_py_ast(stmt, c("FunctionDef", "AsyncFunctionDef", "ClassDef"))) return(list(defs = list(), node = stmt))
  stmt <- walk_fields(stmt)
  list(defs = defs, node = stmt)
}

is_async_comprehension <- function(node) {
  node$generators[[1L]]$iter <- NULL
  has_async_parts(node)
}

comprehension_function <- function(node, new_name, source) {
  loc <- attr(node, "loc")
  name <- new_name()
  param <- new_name()
  out <- new_name()
  expr <- function(e) ast_node("Expr", value = e, .loc = loc)
  add <- function(method) {
    fn <- ast_node("Attribute", value = load_name(out), attr = method, ctx = ast_op("Load"))
    expr(ast_node("Call", func = fn, args = list(node$elt), keywords = list(), .loc = loc))
  }
  body <- list(switch(node$kind,
    ListComp = add("append"),
    SetComp = add("add"),
    DictComp = assign_name(
      ast_node("Subscript", value = load_name(out), slice = node$key, ctx = ast_op("Store")), node$value, loc
    ),
    GeneratorExp = expr(ast_node("Yield", value = node$elt, .loc = loc))
  ))
  for (i in rev(seq_along(node$generators))) {
    part <- node$generators[[i]]
    for (test in rev(part$ifs)) body <- list(ast_node("If", test = test, body = body, orelse = list(), .loc = loc))
    body <- list(ast_node(
      if (isTRUE(part$is_async == 1L)) "AsyncFor" else "For",
      target = part$target, iter = if (i == 1L) load_name(param) else part$iter, body = body, orelse = list(), .loc = loc
    ))
  }
  # `:=` assigns to a variable of the function around the comprehension.
  outer <- walrus_names(node)
  if (length(outer) > 0L) body <- c(list(ast_node("Nonlocal", names = as.list(outer))), body)
  empty <- switch(node$kind,
    ListComp = ast_node("List", elts = list(), ctx = ast_op("Load")),
    SetComp = ast_node("Set", elts = list()),
    DictComp = ast_node("Dict", keys = list(), values = list())
  )
  if (!is.null(empty)) {
    body <- c(list(assign_name(out, empty)), body, list(ast_node("Return", value = load_name(out))))
  }
  args <- ast_node(
    "arguments", posonlyargs = list(), args = list(ast_node("arg", arg = param)), vararg = NULL,
    kwonlyargs = list(), kw_defaults = list(), kwarg = NULL, defaults = list()
  )
  def <- ast_node("AsyncFunctionDef", name = name, args = args, body = body, decorator_list = list(), .loc = loc)
  call <- ast_node("Call", func = load_name(name), args = list(source), keywords = list(), .loc = loc)
  list(def = def, call = if (node$kind == "GeneratorExp") call else ast_node("Await", value = call, .loc = loc))
}

walrus_names <- function(node) {
  found <- character()
  walk <- function(n) {
    if (is_py_ast(n, "Lambda")) return()
    if (is_py_ast(n, "NamedExpr")) found <<- c(found, n$target$id)
    if (is.list(n)) for (part in unclass(n)) walk(part)
  }
  walk(node)
  unique(found)
}
