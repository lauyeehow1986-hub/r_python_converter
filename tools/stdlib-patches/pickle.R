# There is no `_pickle`, so this module does its work. R text cannot hold NUL.
function(source) {
  source <- replace_once(source, '            tmp = tmp.replace("\\0", "\\\\u0000")\n', "")
  source <- replace_between(source, "# Use the faster _pickle if possible", "def _main(args=None):", "
Pickler, Unpickler = _Pickler, _Unpickler
dump, dumps, load, loads = _dump, _dumps, _load, _loads

")
  source <- sub("def _main\\(args=None\\):.*$", "", source)
  # `dir()` for the names of the opcodes.
  lines <- strsplit(source, "\n", fixed = TRUE)[[1L]]
  constants <- regmatches(lines, regexpr("^[A-Z][A-Z0-9_]+(?= += )", lines, perl = TRUE))
  source <- replace_once(
    source, "x for x in dir() if x.isupper() and not x.startswith('_')",
    sprintf("[%s]", paste0("'", sort(unique(constants), method = "radix"), "'", collapse = ", "))
  )
  source <- replace_between(source, "try:\n    from _pickle import PickleBuffer", "# Shortcut for", "_HAVE_PICKLE_BUFFER = False\n\n")
  source <- replace_once(source, "raise EOFError\n", "raise EOFError(\"Ran out of input\")\n")
  # `sys.modules` has only the modules that were imported so far. The import
  # also finds the modules of the package that is loading.
  source <- replace_once(
    source, "        __import__(module_name, level=0)\n        module = sys.modules[module_name]\n",
    "        module = importlib.import_module(module_name)\n"
  )
  source <- replace_once(source, "        __import__(module, level=0)\n", "        found = importlib.import_module(module)\n")
  source <- replace_once(source, "_getattribute(sys.modules[module], dotted_path)", "_getattribute(found, dotted_path)")
  source <- replace_once(source, "return getattr(sys.modules[module], name)", "return getattr(found, name)")
  # Before protocol 3, bytes become text, which cannot hold NUL here. A list of
  # numbers can, and every Python version reads it.
  source <- replace_once(
    source, "                self.save_reduce(bytes, (), obj=obj)\n            else:\n",
    paste0(
      "                self.save_reduce(bytes, (), obj=obj)\n            elif 0 in obj:\n",
      "                self.save_reduce(bytes, (list(obj),), obj=obj)\n            else:\n"
    )
  )
  replace_once(source, "import _compat_pickle\n", "import _compat_pickle\nimport importlib\n")
}
