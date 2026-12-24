# The functions of `urllib.parse` that split one part off a URL. The rest of the
# module is written in R.
function(lib) {
  source <- readLines(file.path(lib, "urllib", "parse.py"), encoding = "UTF-8")
  source <- source[grep("^def to_bytes", source):length(source)]
  paste0("import re\nimport warnings\n\n", paste(source, collapse = "\n"), "\n")
}
