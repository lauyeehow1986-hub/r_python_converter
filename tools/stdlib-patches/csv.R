# R text cannot hold the character that `chr(0)` stands for, so no sample has it.
function(source) {
  old <- "for c in range(127)]"
  stopifnot(grepl(old, source, fixed = TRUE))
  sub(old, "for c in range(1, 127)]", source, fixed = TRUE)
}
