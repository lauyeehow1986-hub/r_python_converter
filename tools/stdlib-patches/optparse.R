# `Values.read_file()` runs a file of Python code, which needs `exec()`.
function(source) {
  replace_once(
    source, "        vars = {}\n        exec(open(filename).read(), vars)\n        self._update(vars, mode)\n",
    "        raise NotImplementedError('optparse: pyrt cannot run Python code in files')\n"
  )
}
