# The part of `functools` that dispatches on the type of an argument. The rest of
# the module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "functools.py"), encoding = "UTF-8")
  first <- grep("^def _c3_merge", source)
  last <- grep("^### cached_property", source) - 2L
  source <- paste(source[first:last], collapse = "\n")
  # Converted functions do not keep their annotations.
  old_start <- regexpr("            ann = getattr(cls, '__annotate__', None)", source, fixed = TRUE)
  old_end <- regexpr("        if isinstance(cls, UnionType):\n            for arg", source, fixed = TRUE)
  stopifnot(old_start > 0L, old_end > old_start)
  source <- paste0(
    substr(source, 1L, old_start - 1L),
    "            if callable(cls):\n",
    "                raise NotImplementedError('pyrt does not support register() with the class in an annotation')\n",
    "            raise TypeError(\n",
    "                f\"Invalid first argument to `register()`: {cls!r}. \"\n",
    "                f\"Use either `@register(some_class)` or plain `@register` \"\n",
    "                f\"on an annotated function.\"\n",
    "            )\n\n",
    substring(source, old_end)
  )
  paste0(
    "from abc import get_cache_token\nfrom functools import update_wrapper\n",
    "from types import GenericAlias, MappingProxyType, UnionType\n\n", source, "\n"
  )
}
