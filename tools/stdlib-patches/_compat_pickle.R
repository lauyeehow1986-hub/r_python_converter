# `WindowsError` only exists on Windows, and this file is for all platforms.
function(source) {
  replace_between(source, "try:\n    WindowsError\n", "for excname in PYTHON2_EXCEPTIONS:")
}
