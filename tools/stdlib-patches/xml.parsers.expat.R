# `errors` and `model` are attributes of this module; pyrt has no `sys.modules` to add them to.
function(source) {
  sub("\n\n# provide pyexpat submodules.*$", "", replace_once(source, "import sys\n\n", ""))
}
