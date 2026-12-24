# The class `ExitStack` of `contextlib`. The rest of the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "contextlib.py"), encoding = "UTF-8")
  first <- grep("^class _BaseExitStack", source)
  abstract <- grep("^class AbstractContextManager", source)
  abstract_end <- grep("^class AbstractAsyncContextManager", source) - 1L
  last <- grep("^# Inspired by discussions on https://bugs.python.org/issue29302", source) - 1L
  stopifnot(length(first) == 1L, length(last) == 1L, last > first, length(abstract) == 1L, abstract_end > abstract)
  paste0(
    "import abc\nimport sys\nimport _collections_abc\nfrom collections import deque\n",
    "from types import GenericAlias, MethodType\n\n",
    paste(source[abstract:abstract_end], collapse = "\n"), "\n",
    paste(source[first:last], collapse = "\n"), "\n"
  )
}
