# The functions and classes of `ast` that work on nodes. `ast.literal_eval()` is written in R.
function(lib) {
  source <- readLines(file.path(lib, "ast.py"), encoding = "UTF-8")
  paste0("from _ast import *\n\n", paste(vapply(
    c("dump", "copy_location", "fix_missing_locations", "increment_lineno", "iter_fields", "iter_child_nodes",
      "get_docstring", "_line_pattern", "_splitlines_no_ff", "_pad_whitespace", "get_source_segment", "walk", "compare",
      "NodeVisitor", "NodeTransformer", "unparse"),
    take_definition, character(1), source = source
  ), collapse = "\n"), "\n")
}
