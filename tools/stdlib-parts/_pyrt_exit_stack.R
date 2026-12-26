# Classes of `contextlib`. The rest of the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "contextlib.py"), encoding = "UTF-8")
  first <- grep("^class _BaseExitStack", source)
  abstract <- grep("^class AbstractContextManager", source)
  abstract_end <- grep("^class ContextDecorator", source) - 1L
  last <- grep("^class nullcontext", source) - 1L
  stopifnot(length(first) == 1L, length(last) == 1L, last > first, length(abstract) == 1L, abstract_end > abstract)
  paste0(
    "import abc\nimport os\nimport sys\nimport _collections_abc\nfrom collections import deque\n",
    "from functools import wraps\nfrom types import GenericAlias, MethodType\n\n",
    paste(source[abstract:abstract_end], collapse = "\n"), "\n",
    paste(source[first:last], collapse = "\n"), "\n",
    paste(vapply(
      c("ContextDecorator", "AsyncContextDecorator", "_GeneratorContextManagerBase", "_AsyncGeneratorContextManager",
        "asynccontextmanager", "aclosing", "_RedirectStream", "redirect_stdout", "redirect_stderr", "chdir"),
      take_definition, character(1), source = source
    ), collapse = "\n"), "\n"
  )
}
