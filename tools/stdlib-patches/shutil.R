# `_winapi.NeedCurrentDirectoryForExePath()` in Python.
function(source) {
  source <- replace_once(source, "_winapi.NeedCurrentDirectoryForExePath(\n                os.fsdecode(cmd))", "_needs_curdir(os.fsdecode(cmd))")
  source <- replace_once(
    source, "def _win_path_needs_curdir(cmd, mode):",
    paste0(
      "def _needs_curdir(cmd):\n",
      "    return '\\\\' in cmd or 'NoDefaultCurrentDirectoryInExePath' not in os.environ\n\n\n",
      "def _win_path_needs_curdir(cmd, mode):"
    )
  )
  replace_once(source, "    import _winapi\n", "    _winapi = None\n")
}
