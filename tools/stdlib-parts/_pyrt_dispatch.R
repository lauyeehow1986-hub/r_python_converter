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
  # Without the placeholders for arguments that the class of CPython accepts.
  partial_method <- '
class partialmethod:
    def __init__(self, func, /, *args, **keywords):
        if not callable(func) and not hasattr(func, "__get__"):
            raise TypeError(f"the first argument {func!r} must be a callable or a descriptor")
        if isinstance(func, partialmethod):
            args = func.args + args
            keywords = {**func.keywords, **keywords}
            func = func.func
        self.func = func
        self.args = args
        self.keywords = keywords

    def _make_unbound_method(self):
        def _method(cls_or_self, /, *args, **keywords):
            return self.func(cls_or_self, *self.args, *args, **{**self.keywords, **keywords})
        return _method

    def __get__(self, obj, cls=None):
        if isinstance(self.func, (classmethod, staticmethod)):
            return partial(self.func.__get__(obj, cls), *self.args, **self.keywords)
        method = self._make_unbound_method()
        return method if obj is None else MethodType(method, obj)
'
  paste0(
    "from abc import get_cache_token\nfrom functools import partial, update_wrapper\n",
    "from types import GenericAlias, MappingProxyType, MethodType, UnionType\n\n", source, "\n", partial_method
  )
}
