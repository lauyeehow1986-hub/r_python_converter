# Without the command line of `python -m filecmp`.
function(source) {
  source <- replace_between(source, "def demo():", "if __name__ == '__main__':")
  sub("if __name__ == '__main__':.*$", "", source)
}
