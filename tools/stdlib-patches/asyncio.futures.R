# R has no frames of Python code.
function(source) replace_once(source, "sys._getframe(1)", "None")
