# The part of `functools` that dispatches on the type of an argument. The rest of
# the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "functools.py"), encoding = "UTF-8")
  first <- grep("^def _c3_merge", source)
  last <- grep("^### cached_property", source) - 2L
  source <- paste(source[first:last], collapse = "\n")
  # Only functions whose package reads annotations have them.
  source <- replace_once(
    source, "ann = getattr(cls, '__annotate__', None)", "ann = getattr(cls, '__annotations__', None)"
  )
  source <- replace_once(source, "            if ann is None:", "            if not ann:")
  source <- replace_once(source, "            from annotationlib import Format, ForwardRef\n", "")
  source <- replace_once(source, "get_type_hints(func, format=Format.FORWARDREF)", "get_type_hints(func)")
  source <- replace_between(source, "                elif isinstance(cls, ForwardRef):", "                else:\n")
  paste0(
    "from abc import get_cache_token\nfrom functools import update_wrapper\n",
    "from types import GenericAlias, MappingProxyType, UnionType\n\n", source, "\n"
  )
}
