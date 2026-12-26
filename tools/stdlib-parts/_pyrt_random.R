# Distributions of `random.Random` that random.R does not have, as functions
# whose first argument is the generator.
function(lib) {
  source <- readLines(file.path(lib, "random.py"), encoding = "UTF-8")
  method <- function(name) {
    first <- grep(sprintf("^    def %s\\(", name), source)
    stopifnot(length(first) == 1L)
    later <- grep("^(    )?[^ ]", source)
    last <- c(later[later > first], length(source) + 1L)[[1L]] - 1L
    paste(sub("^    ", "", source[first:last]), collapse = "\n")
  }
  names <- c("vonmisesvariate", "gammavariate", "betavariate", "paretovariate", "weibullvariate", "binomialvariate")
  constants <- grep("^(LOG4|SG_MAGICCONST) = ", source, value = TRUE)
  stopifnot(length(constants) == 2L)
  paste(c(
    grep("^from math import", source, value = TRUE), "from operator import index as _index", constants,
    vapply(names, method, character(1))
  ), collapse = "\n")
}
