# R has no frames of Python code.
function(source) {
  replace_once(source, "    if f is None:\n        f = sys._getframe().f_back\n", "")
}
