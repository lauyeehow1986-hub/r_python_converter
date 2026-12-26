# The class of CPython that is written in C shows the module as well.
function(source) {
  source <- replace_once(
    source, "return f\"{self.__class__.__name__}(key=", "return f\"{self.__class__.__module__}.{self.__class__.__qualname__}(key="
  )
  replace_once(
    source, "return f\"{self.__class__.__name__}.from_file(",
    "return f\"{self.__class__.__module__}.{self.__class__.__qualname__}.from_file("
  )
}
