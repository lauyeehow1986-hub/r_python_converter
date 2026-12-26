# Builds packages/pyrt/R/sysdata.rda, the tables of pyrt's `unicodedata`.
# Dev-only: needs the CPython version that the comparison tests use.
# Usage, from the repository root: Rscript tools/unicode-data.R [python]

args <- commandArgs(trailingOnly = TRUE)
python <- if (length(args) > 0L) args[[1L]] else "python"
dir <- tempfile("unicode")
dir.create(dir)
stopifnot(system2(python, c("tools/unicode_data.py", shQuote(dir))) == 0L)

read_table <- function(name) {
  lines <- readLines(file.path(dir, paste0(name, ".txt")), encoding = "UTF-8")
  strsplit(paste0(lines, "\t."), "\t", fixed = TRUE)
}
column <- function(rows, i) vapply(rows, `[[`, character(1), i)
runs <- function(name) {
  rows <- read_table(name)
  value <- column(rows, 2L)
  levels <- unique(value)
  list(start = as.integer(column(rows, 1L)), level = match(value, levels), levels = levels)
}
ints <- function(name, i) as.integer(column(read_table(name), i))

properties <- c(
  "category", "bidirectional", "combining", "mirrored", "east_asian_width", "decimal", "digit", "numeric",
  "flags"
)
unicode_data <- list(
  version = readLines(file.path(dir, "version.txt")),
  runs = lapply(stats::setNames(properties, properties), runs),
  name_points = ints("names", 1L),
  names = paste(column(read_table("names"), 2L), collapse = "\n"),
  ideographs = list(first = ints("ideographs", 1L), last = ints("ideographs", 2L)),
  decomposition_points = ints("decomposition", 1L),
  decompositions = paste(column(read_table("decomposition"), 2L), collapse = "\n"),
  compositions = list(first = ints("compositions", 1L), second = ints("compositions", 2L), joined = ints("compositions", 3L))
)
# Changed characters of each case; `to` holds one or more code points.
cases <- c("upper", "lower", "title", "casefold")
unicode_data$case <- lapply(stats::setNames(cases, cases), function(name) {
  list(from = ints(name, 1L), to = column(read_table(name), 2L))
})
save(unicode_data, file = "packages/pyrt/R/sysdata.rda", compress = "xz", version = 3L)
cat("sysdata.rda:", file.size("packages/pyrt/R/sysdata.rda"), "bytes\n")
