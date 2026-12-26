# Local variables that may be read before they have a value.
#
# Python raises `UnboundLocalError` for those. R would go on to look for the name
# outside of the function and find an unrelated object, or report nothing useful.

# Sets `maybe_unbound` on each `Name` in the body of the function `node` that may
# be read without a value. `locals` are the function's own variables and `params`
# those that have a value from the start.
#
# The state of the walk is the set of names that surely have a value. `NULL`
# stands for code that is never reached, where every name counts as assigned.
mark_unbound_names <- function(node, locals, params) {
  assigned <- params
  shadowed <- character()
  loop_exits <- list()

  join <- function(a, b) if (is.null(a)) b else if (is.null(b)) a else intersect(a, b)
  bind <- function(names) if (!is.null(assigned)) assigned <<- union(assigned, names)
  unbind <- function(names) if (!is.null(assigned)) assigned <<- setdiff(assigned, names)

  # Walks `part` from the state `from`. `assigned` holds the state after it.
  visit_from <- function(part, from) {
    assigned <<- from
    visit(part)
  }

  visit_target <- function(target) {
    if (is_py_ast(target, "Name")) {
      bind(target$id)
    } else if (is_py_ast(target, c("Tuple", "List"))) {
      target$elts <- lapply(target$elts, visit_target)
    } else if (is_py_ast(target, "Starred")) {
      target$value <- visit_target(target$value)
    } else {
      target <- visit(target)
    }
    target
  }

  visit_fields <- function(node, fields = names(node)) {
    for (field in fields) {
      if (is.list(node[[field]])) node[[field]] <- visit(node[[field]])
    }
    node
  }

  visit_loop <- function(node) {
    is_for <- !is_py_ast(node, "While")
    outer_exits <- loop_exits
    loop_exits <<- list()
    if (is_for) node$iter <- visit(node$iter)
    # A later round starts without the names that the body deletes.
    unbind(deleted_names(node$body))
    if (!is_for) node$test <- visit(node$test)
    entry <- assigned
    if (is_for) node$target <- visit_target(node$target)
    node$body <- visit(node$body)
    endless <- !is_for && is_py_ast(node$test, "Constant") && isTRUE(as.logical(node$test$value))
    node$orelse <- visit_from(node$orelse, if (!endless) entry)
    for (exit in loop_exits) assigned <<- join(assigned, exit)
    loop_exits <<- outer_exits
    node
  }

  visit_try <- function(node) {
    start <- assigned
    node$body <- visit(node$body)
    # An exception can come from any statement of the body.
    in_handler <- if (!is.null(start)) setdiff(start, deleted_names(node$body))
    node$orelse <- visit(node$orelse)
    end <- assigned
    for (i in seq_along(node$handlers)) {
      handler <- node$handlers[[i]]
      assigned <<- in_handler
      handler <- visit_fields(handler, "type")
      bind(handler$name)
      handler$body <- visit(handler$body)
      unbind(handler$name)
      node$handlers[[i]] <- handler
      end <- join(end, assigned)
    }
    if (length(node$finalbody) == 0L) {
      assigned <<- end
      return(node)
    }
    before <- if (!is.null(start)) setdiff(start, deleted_names(node[c("body", "handlers", "orelse")]))
    node$finalbody <- visit_from(node$finalbody, before)
    if (!is.null(assigned)) {
      gained <- setdiff(assigned, before)
      assigned <<- if (!is.null(end)) setdiff(union(end, gained), deleted_names(node$finalbody))
    }
    node
  }

  visit_with <- function(node) {
    for (i in seq_along(node$items)) {
      node$items[[i]] <- visit_fields(node$items[[i]], "context_expr")
      if (!is.null(node$items[[i]]$optional_vars)) {
        node$items[[i]]$optional_vars <- visit_target(node$items[[i]]$optional_vars)
      }
    }
    start <- assigned
    node$body <- visit(node$body)
    # A context manager may end an exception that its body raised.
    is_open <- function(item) {
      call <- item$context_expr
      is_py_ast(call, "Call") && is_py_ast(call$func, "Name") && call$func$id == "open"
    }
    if (!all(vapply(node$items, is_open, logical(1))) && !is.null(start)) {
      assigned <<- join(assigned, setdiff(start, deleted_names(node$body)))
    }
    node
  }

  visit_match <- function(node) {
    node$subject <- visit(node$subject)
    start <- assigned
    end <- NULL
    is_total <- FALSE
    for (i in seq_along(node$cases)) {
      case <- node$cases[[i]]
      assigned <<- start
      case$pattern <- visit(case$pattern)
      bind(pattern_names(case$pattern))
      case <- visit_fields(case, c("guard", "body"))
      node$cases[[i]] <- case
      end <- join(end, assigned)
      is_total <- is_total || (is_py_ast(case$pattern, "MatchAs") && is.null(case$pattern$pattern) && is.null(case$guard))
    }
    assigned <<- if (is_total) end else join(end, start)
    node
  }

  visit_comprehension <- function(node) {
    node$generators[[1L]]$iter <- visit(node$generators[[1L]]$iter)
    after <- assigned
    outer_shadowed <- shadowed
    targets <- unlist(lapply(node$generators, function(generator) collect_target_ids(generator$target)))
    shadowed <<- union(shadowed, targets)
    for (i in seq_along(node$generators)) {
      node$generators[[i]] <- visit_fields(node$generators[[i]], if (i == 1L) "ifs" else c("iter", "ifs"))
    }
    node <- visit_fields(node, intersect(c("key", "value", "elt"), names(node)))
    shadowed <<- outer_shadowed
    assigned <<- after
    node
  }

  # Defaults, decorators and bases run where the function or class is defined.
  visit_definition <- function(node) {
    node <- visit_fields(node, intersect(c("decorator_list", "bases", "keywords"), names(node)))
    if (!is.null(node$args)) node$args <- visit_fields(node$args, c("defaults", "kw_defaults"))
    bind(node$name)
    node
  }

  visit <- function(node) {
    if (!is_py_ast(node)) {
      for (i in seq_along(node)) if (is.list(node[[i]])) node[[i]] <- visit(node[[i]])
      return(node)
    }
    switch(node$kind,
      Name = {
        if (!is.null(assigned) && node$id %in% locals && !(node$id %in% c(assigned, shadowed))) {
          node$maybe_unbound <- TRUE
        }
      },
      Assign = {
        node$value <- visit(node$value)
        node$targets <- lapply(node$targets, visit_target)
      },
      AugAssign = {
        node <- visit_fields(node, c("target", "value"))
        if (is_py_ast(node$target, "Name")) bind(node$target$id)
      },
      AnnAssign = {
        if (!is.null(node$value)) {
          node$value <- visit(node$value)
          node$target <- visit_target(node$target)
        }
      },
      NamedExpr = {
        node$value <- visit(node$value)
        bind(node$target$id)
      },
      If = ,
      IfExp = {
        node$test <- visit(node$test)
        start <- assigned
        node$body <- visit(node$body)
        end <- assigned
        node$orelse <- visit_from(node$orelse, start)
        assigned <<- join(end, assigned)
      },
      BoolOp = {
        node$values[[1L]] <- visit(node$values[[1L]])
        after <- assigned
        node$values[-1L] <- visit(node$values[-1L])
        assigned <<- after
      },
      While = ,
      For = ,
      AsyncFor = node <- visit_loop(node),
      Try = ,
      TryStar = node <- visit_try(node),
      With = ,
      AsyncWith = node <- visit_with(node),
      Match = node <- visit_match(node),
      Return = ,
      Raise = {
        node <- visit_fields(node)
        assigned <<- NULL
      },
      Break = {
        if (!is.null(assigned)) loop_exits <<- c(loop_exits, list(assigned))
        assigned <<- NULL
      },
      Continue = assigned <<- NULL,
      Delete = {
        for (i in seq_along(node$targets)) {
          if (!is_py_ast(node$targets[[i]], "Name")) node$targets[[i]] <- visit(node$targets[[i]])
        }
        unbind(deleted_names(node))
      },
      Import = ,
      ImportFrom = {
        for (alias in node$names) bind(if (is.null(alias$asname)) sub("[.].*$", "", alias$name) else alias$asname)
      },
      FunctionDef = ,
      AsyncFunctionDef = ,
      ClassDef = ,
      Lambda = node <- visit_definition(node),
      ListComp = ,
      SetComp = ,
      DictComp = ,
      GeneratorExp = node <- visit_comprehension(node),
      node <- visit_fields(node)
    )
    node
  }

  node$body <- visit(node$body)
  node
}

# Names that `node` removes with `del`, not counting nested functions.
deleted_names <- function(node) {
  if (is_py_ast(node, c("FunctionDef", "AsyncFunctionDef", "ClassDef", "Lambda"))) return(character())
  if (is_py_ast(node, "Delete")) return(unlist(lapply(node$targets, collect_target_ids)))
  if (is.list(node)) as.character(unlist(lapply(node, deleted_names))) else character()
}

# Names that a pattern of a `match` statement binds.
pattern_names <- function(pattern) {
  if (!is.list(pattern)) return(character())
  own <- if (is_py_ast(pattern, c("MatchAs", "MatchStar"))) {
    pattern$name
  } else if (is_py_ast(pattern, "MatchMapping")) {
    pattern$rest
  }
  nested <- if (!is_py_ast(pattern, c("Attribute", "Name", "Constant"))) lapply(unclass(pattern), pattern_names)
  as.character(c(own, unlist(nested)))
}
