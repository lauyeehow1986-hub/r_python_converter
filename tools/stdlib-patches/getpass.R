# R has no way to switch off the echo of a terminal, so this is what CPython
# does where it finds none: it warns and reads the line. R text cannot hold NUL.
function(source) {
  source <- replace_once(source, "        elif char == '\\x00':\n            continue\n", "")
  source <- replace_between(source, "def unix_getpass(", "def fallback_getpass(")
  source <- replace_between(source, "# Bind the name getpass", "else:\n    getpass = unix_getpass", "# Bind\ngetpass = fallback_getpass\n")
  source <- replace_once(source, "else:\n    getpass = unix_getpass", "")
  # R knows the name in the password database.
  replace_between(source, "    try:\n        import pwd", "# Bind", "    return os.getlogin()\n\n\n")
}
