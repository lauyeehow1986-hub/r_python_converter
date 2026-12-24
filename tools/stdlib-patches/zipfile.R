# R text cannot hold the character that `chr(0)` stands for, so no name has it.
function(source) {
  old <- "filename.find(chr(0))"
  stopifnot(grepl(old, source, fixed = TRUE))
  sub(old, "-1", source, fixed = TRUE)
}
