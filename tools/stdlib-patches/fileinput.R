# Without the command line of `python -m fileinput`.
function(source) {
  source <- replace_between(source, "def _test():", "if __name__ == '__main__':")
  sub("if __name__ == '__main__':.*$", "", source)
}
