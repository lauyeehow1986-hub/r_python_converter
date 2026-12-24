# R text cannot hold the NUL that ends the checksum, bytes can.
function(source) {
  old <- 'bytes("%06o\\0" % chksum, "ascii")'
  stopifnot(grepl(old, source, fixed = TRUE))
  sub(old, 'bytes("%06o" % chksum, "ascii") + b"\\0"', source, fixed = TRUE)
}
