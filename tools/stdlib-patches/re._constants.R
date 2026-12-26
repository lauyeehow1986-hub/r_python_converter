# `re.PatternError` is written in R.
function(source) replace_between(source, "class PatternError(Exception):", "class _NamedIntConstant", "from re import PatternError\nerror = PatternError\n\n\n")
