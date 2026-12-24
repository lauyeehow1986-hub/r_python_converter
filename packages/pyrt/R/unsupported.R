# Stand-ins for Python names that `pyrt` does not implement. Importing such a
# name works, because a package may never use it. Using it raises an error that
# names it.

unsupported_name <- function(label) {
  structure(function(...) refuse_unsupported(label), class = c("pyrt_unsupported", "function"), label = label)
}

is_unsupported <- function(x) inherits(x, "pyrt_unsupported")

unsupported_label <- function(x) base::attr(x, "label", exact = TRUE)

refuse_unsupported <- function(x) {
  label <- if (is_unsupported(x)) unsupported_label(x) else x
  py_raise("NotImplementedError", sprintf("pyrt does not support %s", label))
}

#' @export
`$.pyrt_unsupported` <- function(x, name) refuse_unsupported(x)

#' @export
format.pyrt_unsupported <- function(x, ...) sprintf("<unsupported: %s>", unsupported_label(x))

#' @export
print.pyrt_unsupported <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

# Classes of which no value can exist in `pyrt`, so that `isinstance()` has a
# certain answer. Classes that describe built-in values must not be listed.
never_instantiated <- sprintf("'%s'", c(
  "decimal.Decimal", "fractions.Fraction", "uuid.UUID", "ipaddress.IPv4Address", "ipaddress.IPv6Address",
  paste0("pathlib.", c("PurePath", "PurePosixPath", "PureWindowsPath", "Path", "PosixPath", "WindowsPath"))
))

has_no_instances <- function(x) unsupported_label(x) %in% never_instantiated
