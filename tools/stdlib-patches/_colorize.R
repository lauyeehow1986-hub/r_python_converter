# The console of R on Windows does not tell whether it shows colours.
function(source) {
  replace_between(
    source, "    if sys.platform == \"win32\":", "    try:\n        return os.isatty(file.fileno())",
    "    if sys.platform == \"win32\":\n        return False\n\n"
  )
}
