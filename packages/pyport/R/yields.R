# `yield` inside of larger expressions.
#
# Generated generators can only stop between statements. The functions here
# move each `yield` in an expression to an assignment in front of the
# statement, together with everything that Python evaluates before it.

# The expressions directly inside of `node`, in the order in which Python
# evaluates them, each as a path for `node[[path]]`.
operand_paths <- function(node) {
  at <- function(...) {
    path <- node
    out <- integer()
    for (step in list(...)) {
      out <- c(out, if (is.character(step)) match(step, names(path)) else step)
      path <- path[[step]]
    }
    if (is_py_ast(path)) list(out)
  }
  each <- function(field, ...) {
    unlist(lapply(seq_along(node[[field]]), function(i) at(field, i, ...)), recursive = FALSE)
  }
  switch(node$kind,
    BinOp = c(at("left"), at("right")),
    UnaryOp = at("operand"),
    Compare = c(at("left"), each("comparators")),
    RuntimeCall = each("args"),
    Call = c(at("func"), each("args"), each("keywords", "value")),
    Attribute = ,
    Starred = ,
    NamedExpr = ,
    Yield = ,
    YieldFrom = at("value"),
    Subscript = c(at("value"), at("slice")),
    Slice = c(at("lower"), at("upper"), at("step")),
    Tuple = ,
    List = ,
    Set = each("elts"),
    Dict = unlist(lapply(seq_along(node$values), function(i) c(at("keys", i), at("values", i))), recursive = FALSE),
    JoinedStr = each("values"),
    FormattedValue = c(at("value"), at("format_spec")),
    ListComp = ,
    SetComp = ,
    DictComp = ,
    GeneratorExp = at("generators", 1L, "iter")
  )
}

# Splits an expression with `yield` into statements to run first (`pre`) and
# the expression that is left (`expr`). `new_name()` gives unused names.
hoist_yields <- function(expr, new_name) {
  if (!ast_has_yield(expr)) return(list(pre = list(), expr = expr))
  hoist <- function(e) hoist_yields(e, new_name)
  var <- function(id) ast_node("Name", id = id, ctx = ast_op("Load"), .loc = attr(expr, "loc"))
  set <- function(id, value) ast_node("Assign", targets = list(var(id)), value = value, .loc = attr(expr, "loc"))
  negated <- function(e) ast_node("UnaryOp", op = ast_op("Not"), operand = e)
  when <- function(test, body, orelse = list()) ast_node("If", test = test, body = body, orelse = orelse)

  if (expr$kind == "BoolOp") {
    id <- new_name()
    steps <- lapply(expr$values, function(e) {
      part <- hoist(e)
      c(part$pre, list(set(id, part$expr)))
    })
    goes_on <- if (expr$op$kind == "And") var(id) else negated(var(id))
    pre <- Reduce(function(step, rest) c(step, list(when(goes_on, rest))), steps, right = TRUE)
    return(list(pre = pre, expr = var(id)))
  }
  if (expr$kind == "IfExp") {
    id <- new_name()
    test <- hoist(expr$test)
    branch <- function(e) {
      part <- hoist(e)
      c(part$pre, list(set(id, part$expr)))
    }
    pre <- c(test$pre, list(when(test$expr, branch(expr$body), branch(expr$orelse))))
    return(list(pre = pre, expr = var(id)))
  }
  if (expr$kind == "Compare" && length(expr$ops) > 1L) {
    # `a < b < c` stops after `a < b` if that is false.
    left <- expr$left
    links <- list()
    for (i in seq_along(expr$ops)) {
      right <- expr$comparators[[i]]
      if (i < length(expr$ops)) {
        id <- new_name()
        right <- ast_node("NamedExpr", target = var(id), value = right)
      }
      links[[i]] <- ast_node("Compare", left = left, ops = expr$ops[i], comparators = list(right))
      if (i < length(expr$ops)) left <- var(id)
    }
    return(hoist(ast_node("BoolOp", op = ast_op("And"), values = links)))
  }

  out <- hoist_operands(expr, new_name)
  if (out$expr$kind %in% c("Yield", "YieldFrom")) {
    id <- new_name()
    out <- list(pre = c(out$pre, list(set(id, out$expr))), expr = var(id))
  }
  out
}

# The same for the operands of `node` only.
hoist_operands <- function(node, new_name, paths = operand_paths(node)) {
  yields <- vapply(paths, function(path) ast_has_yield(node[[path]]), logical(1))
  if (!any(yields)) {
    if (ast_has_yield(node) && !(node$kind %in% c("Yield", "YieldFrom"))) {
      stop(sprintf("Unsupported use of `yield` in an expression of kind '%s'.", node$kind))
    }
    return(list(pre = list(), expr = node))
  }
  pre <- list()
  last <- max(which(yields))
  for (i in seq_len(last)) {
    path <- paths[[i]]
    part <- hoist_yields(node[[path]], new_name)
    pre <- c(pre, part$pre)
    if (i < last) {
      # The function in a call is found by name, as the generated code for a
      # built-in function or a method depends on it.
      kept <- if (node$kind == "Call" && i == 1L) hold_function(part$expr, new_name) else hold_value(part$expr, new_name)
      pre <- c(pre, kept$pre)
      part$expr <- kept$expr
    }
    node[[path]] <- part$expr
  }
  list(pre = pre, expr = node)
}

# Stores the value of `expr` before a `yield` that follows it.
hold_value <- function(expr, new_name) {
  if (is_py_ast(expr, "Constant") || (is_py_ast(expr, "Name") && startsWith(expr$id, ".py_"))) {
    return(list(pre = list(), expr = expr))
  }
  if (expr$kind %in% c("Starred", "Slice", "FormattedValue")) {
    pre <- list()
    for (path in operand_paths(expr)) {
      part <- hold_value(expr[[path]], new_name)
      pre <- c(pre, part$pre)
      expr[[path]] <- part$expr
    }
    return(list(pre = pre, expr = expr))
  }
  id <- ast_node("Name", id = new_name(), ctx = ast_op("Load"), .loc = attr(expr, "loc"))
  list(pre = list(ast_node("Assign", targets = list(id), value = expr, .loc = attr(expr, "loc"))), expr = id)
}

hold_function <- function(expr, new_name) {
  if (is_py_ast(expr, "Name")) return(list(pre = list(), expr = expr))
  if (!is_py_ast(expr, "Attribute")) return(hold_value(expr, new_name))
  if (is_py_ast(expr$value, "Name") || is_super_call(expr$value)) return(list(pre = list(), expr = expr))
  part <- hold_value(expr$value, new_name)
  expr$value <- part$expr
  list(pre = part$pre, expr = expr)
}

is_super_call <- function(expr) {
  is_py_ast(expr, "Call") && is_py_ast(expr$func, "Name") && identical(expr$func$id, "super")
}

# Moves the `yield`s out of the expressions of a statement. The result has the
# statements to run first and the statement that is left. A `yield` that is the
# whole value of a statement stays, as the generated code can stop there.
hoist_statement <- function(stmt, new_name) {
  pre <- list()
  hoist_field <- function(field) {
    if (!is_py_ast(stmt[[field]])) return()
    part <- hoist_yields(stmt[[field]], new_name)
    pre <<- c(pre, part$pre)
    stmt[[field]] <<- part$expr
  }
  # Parts of assignment targets, which are evaluated from left to right.
  hoist_target <- function(target, hold) {
    if (!is_py_ast(target, c("Attribute", "Subscript", "Tuple", "List", "Starred"))) return(target)
    if (!is_py_ast(target, c("Attribute", "Subscript"))) {
      for (path in operand_paths(target)) target[[path]] <- hoist_target(target[[path]], hold)
      return(target)
    }
    part <- hoist_operands(target, new_name)
    pre <<- c(pre, part$pre)
    target <- part$expr
    if (hold) {
      for (path in operand_paths(target)) {
        kept <- hold_value(target[[path]], new_name)
        pre <<- c(pre, kept$pre)
        target[[path]] <- kept$expr
      }
    }
    target
  }
  is_yield <- function(e) is_py_ast(e, c("Yield", "YieldFrom"))

  switch(stmt$kind,
    Expr = ,
    Return = {
      if (is_yield(stmt$value)) {
        part <- hoist_operands(stmt$value, new_name)
        return(list(pre = part$pre, stmt = replace_field(stmt, "value", part$expr)))
      }
      hoist_field("value")
    },
    Assign = {
      targets_yield <- ast_has_yield(stmt$targets)
      if (is_yield(stmt$value) && !targets_yield) {
        part <- hoist_operands(stmt$value, new_name)
        return(list(pre = part$pre, stmt = replace_field(stmt, "value", part$expr)))
      }
      hoist_field("value")
      if (targets_yield) {
        part <- hold_value(stmt$value, new_name)
        pre <- c(pre, part$pre)
        stmt$value <- part$expr
        for (i in seq_along(stmt$targets)) {
          one <- ast_node("Assign", targets = list(hoist_target(stmt$targets[[i]], FALSE)), value = stmt$value)
          if (i == length(stmt$targets)) stmt <- one else pre <- c(pre, list(one))
        }
      }
    },
    AnnAssign = {
      hoist_field("value")
      stmt$target <- hoist_target(stmt$target, FALSE)
    },
    AugAssign = {
      if (ast_has_yield(stmt$value)) {
        # Python reads the target before it evaluates the value.
        stmt$target <- hoist_target(stmt$target, TRUE)
        old <- hold_value(stmt$target, new_name)
        pre <- c(pre, old$pre)
        hoist_field("value")
        pre <- c(pre, list(ast_node("AugAssign", target = old$expr, op = stmt$op, value = stmt$value)))
        stmt <- ast_node("Assign", targets = list(stmt$target), value = old$expr)
      } else {
        stmt$target <- hoist_target(stmt$target, FALSE)
      }
    },
    If = ,
    While = hoist_field("test"),
    For = hoist_field("iter"),
    Match = hoist_field("subject"),
    Raise = {
      if (ast_has_yield(stmt$cause)) {
        hoist_field("exc")
        part <- hold_value(stmt$exc, new_name)
        pre <- c(pre, part$pre)
        stmt$exc <- part$expr
        hoist_field("cause")
      } else {
        hoist_field("exc")
      }
    },
    Assert = {
      if (ast_has_yield(stmt$msg)) {
        # The message is evaluated only if the assertion fails.
        hoist_field("test")
        fails <- ast_node("UnaryOp", op = ast_op("Not"), operand = stmt$test)
        msg <- hoist_yields(stmt$msg, new_name)
        false <- ast_node("Constant", value = FALSE, ctype = "bool")
        body <- c(msg$pre, list(ast_node("Assert", test = false, msg = msg$expr)))
        stmt <- ast_node("If", test = fails, body = body, orelse = list())
      } else {
        hoist_field("test")
      }
    },
    Delete = {
      for (i in seq_along(stmt$targets)) stmt$targets[[i]] <- hoist_target(stmt$targets[[i]], FALSE)
    },
    With = {
      part <- hoist_yields(stmt$items[[1L]]$context_expr, new_name)
      pre <- part$pre
      stmt$items[[1L]]$context_expr <- part$expr
    }
  )
  list(pre = pre, stmt = stmt)
}

replace_field <- function(node, field, value) {
  node[[field]] <- value
  node
}
