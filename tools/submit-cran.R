#!/usr/bin/env Rscript
# tools/submit-cran.R
#
# Builds the source packages for CRAN in `dist/` and, with `--submit`, uploads
# one of them. Run it from the root of the repository. `pyrt` goes first:
# `pyport` can only be submitted once CRAN has the version of `pyrt` it needs.
#
# Usage:
#   Rscript tools/submit-cran.R                      # build both packages
#   Rscript tools/submit-cran.R --submit pyrt        # upload the built pyrt
#   Rscript tools/submit-cran.R --submit pyport      # upload the built pyport
#
# CRAN then sends the maintainer an email with a link to confirm.

description <- function(package) read.dcf(file.path("packages", package, "DESCRIPTION"))[1L, ]

tarball <- function(package) {
  file.path("dist", sprintf("%s_%s.tar.gz", package, description(package)[["Version"]]))
}

build <- function() {
  dir.create("dist", showWarnings = FALSE)
  # The vignettes of pyport run with the pyrt built here, not with an installed one.
  lib <- tempfile("lib")
  dir.create(lib)
  .libPaths(c(lib, .libPaths()))
  for (package in c("pyrt", "pyport")) {
    pkgbuild::build(file.path("packages", package), dest_path = "dist", quiet = TRUE)
    if (package == "pyrt") {
      utils::install.packages(tarball(package), lib = lib, repos = NULL, type = "source", quiet = TRUE)
    }
    cat(sprintf("%s: %.1f MB\n", tarball(package), file.size(tarball(package)) / 1e6))
  }
}

# The version of pyrt that pyport needs.
needed_pyrt <- function() {
  imports <- description("pyport")[["Imports"]]
  sub(".*\\bpyrt\\s*\\(>=\\s*([0-9.-]+)\\s*\\).*", "\\1", gsub("\n", " ", imports))
}

check_order <- function(on_cran) {
  needed <- needed_pyrt()
  if (!"pyrt" %in% rownames(on_cran) || package_version(on_cran["pyrt", "Version"]) < needed) {
    stop(sprintf("CRAN does not have pyrt %s yet. Submit pyrt first and wait until it is published.", needed))
  }
}

submit <- function(package) {
  if (!package %in% c("pyrt", "pyport")) stop("Name the package to submit: pyrt or pyport.")
  if (!file.exists(tarball(package))) {
    stop(sprintf("'%s' does not exist. Run this script without --submit first.", tarball(package)))
  }
  if (package == "pyport") {
    check_order(utils::available.packages(repos = "https://cran.r-project.org", type = "source"))
  }
  cat("Submitting", tarball(package), "to CRAN\n")
  devtools:::upload_cran(pkg = file.path("packages", package), built_path = tarball(package))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) == 0L) {
    build()
  } else if (length(args) == 2L && args[[1L]] == "--submit") {
    submit(args[[2L]])
  } else {
    stop("Usage: Rscript tools/submit-cran.R [--submit pyrt|pyport]")
  }
}
