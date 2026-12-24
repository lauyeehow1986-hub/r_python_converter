# `HtmlDiff` marks changes with NUL characters, which R text cannot hold. A
# private character does the same.
function(source) {
  old <- "'\\0"
  stopifnot(grepl(old, source, fixed = TRUE))
  gsub(old, "'\\ue000", source, fixed = TRUE)
}
