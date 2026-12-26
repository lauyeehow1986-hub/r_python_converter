# Functions have a docstring only where the code of their package reads one.
function(source) {
  replace_once(source, "getattr(user_function, '__doc__')", "getattr(user_function, '__doc__', None)")
}
