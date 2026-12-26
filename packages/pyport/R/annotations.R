# Annotations of functions and classes. Generated code has them only if a module
# of the package reads them.

reads_annotations <- function(tree) {
  readers <- c(
    "__annotations__", "__annotate__", "get_type_hints", "get_annotations", "signature", "Signature",
    "getfullargspec", "singledispatch", "singledispatchmethod"
  )
  for (node in find_nodes(tree, c("Attribute", "Constant", "ImportFrom", "Name"))) {
    names <- switch(node$kind,
      Attribute = node$attr,
      Constant = if (is.character(node$value)) node$value,
      ImportFrom = vapply(node$names, function(al) al$name, character(1)),
      Name = node$id
    )
    if (any(names %in% readers)) return(TRUE)
  }
  FALSE
}

# `from __future__ import annotations` turns annotations into text.
has_text_annotations <- function(tree) {
  any(vapply(find_nodes(tree, "ImportFrom"), function(node) {
    identical(node$module, "__future__") &&
      any(vapply(node$names, function(al) al$name == "annotations", logical(1)))
  }, logical(1)))
}

annotation_as_text <- function(node) {
  text <- annotation_text(node)
  if (is.null(text)) node else ast_node("Constant", value = text, ctype = "str")
}

# Source code of an annotation, or `NULL` for code that annotations rarely have.
annotation_text <- function(node) {
  parts <- function(nodes) {
    texts <- lapply(nodes, annotation_text)
    if (!any(vapply(texts, is.null, logical(1)))) paste(unlist(texts), collapse = ", ")
  }
  with_parts <- function(fmt, ...) {
    texts <- list(...)
    if (!any(vapply(texts, is.null, logical(1)))) do.call(sprintf, c(list(fmt), texts))
  }
  switch(node$kind,
    Name = node$id,
    Attribute = with_parts("%s.%s", annotation_text(node$value), node$attr),
    Constant = switch(node$ctype,
      str = if (!grepl("['\\\\[:cntrl:]]", node$value)) paste0("'", node$value, "'"),
      None = "None",
      ellipsis = "...",
      int = format(node$value, scientific = FALSE),
      bool = if (isTRUE(node$value)) "True" else "False",
      NULL
    ),
    Subscript = with_parts(
      "%s[%s]", annotation_text(node$value),
      if (is_py_ast(node$slice, "Tuple")) parts(node$slice$elts) else annotation_text(node$slice)
    ),
    List = with_parts("[%s]", if (length(node$elts) == 0L) "" else parts(node$elts)),
    BinOp = if (is_py_ast(node$op, "BitOr")) {
      with_parts("%s | %s", annotation_text(node$left), annotation_text(node$right))
    },
    NULL
  )
}

# The annotation with the code that its quotes contain.
annotation_as_type <- function(node) {
  if (!is_py_ast(node)) return(node)
  is_form <- function(node, name) {
    (is_py_ast(node, "Name") && node$id == name) || (is_py_ast(node, "Attribute") && node$attr == name)
  }
  switch(node$kind,
    Constant = if (identical(node$ctype, "str")) {
      parsed <- tryCatch(parse_python(trimws(node$value), mode = "eval")$body, error = function(e) NULL)
      if (is.null(parsed)) node else annotation_as_type(parsed)
    } else {
      node
    },
    Subscript = {
      if (is_form(node$value, "Annotated") && is_py_ast(node$slice, "Tuple")) {
        node$slice$elts[[1L]] <- annotation_as_type(node$slice$elts[[1L]])
      } else if (!is_form(node$value, "Literal")) {
        node$slice <- annotation_as_type(node$slice)
      }
      node
    },
    Tuple = ,
    List = {
      node$elts <- lapply(node$elts, annotation_as_type)
      node
    },
    BinOp = {
      node$left <- annotation_as_type(node$left)
      node$right <- annotation_as_type(node$right)
      node
    },
    node
  )
}
