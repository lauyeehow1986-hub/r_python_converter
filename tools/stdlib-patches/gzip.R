# R text cannot hold the character that `chr(0)` stands for.
function(source) {
  old <- "chr(flags).encode('latin-1')"
  stopifnot(grepl(old, source, fixed = TRUE))
  sub(old, "bytes((flags,))", source, fixed = TRUE)
}
