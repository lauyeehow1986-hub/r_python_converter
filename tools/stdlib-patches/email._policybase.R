# Some values, such as `'+'`, have no docstring in pyrt, and need none here.
function(source) {
  replace_once(
    source, "        if attr.__doc__ and attr.__doc__.startswith('+'):",
    "        if (getattr(attr, '__doc__', None) or '').startswith('+'):"
  )
}
