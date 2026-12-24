# R runs the callbacks after the garbage collection, when `self` may be gone too.
function(source) {
  old <- "            if self._alive:"
  stopifnot(grepl(old, source, fixed = TRUE))
  sub(old, "            if self is not None and self._alive:", source, fixed = TRUE)
}
