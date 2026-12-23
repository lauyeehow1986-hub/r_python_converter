test_that("check_python_license accepts permissive and copyleft licenses and refuses proprietary ones", {
  mit <- check_python_license("MIT")
  expect_identical(mit$category, "permissive")
  expect_identical(mit$cran_license, "MIT + file LICENSE")
  expect_true(mit$needs_license_file)

  bsd <- check_python_license("BSD-3-Clause")
  expect_identical(bsd$category, "permissive")
  expect_identical(bsd$cran_license, "BSD_3_clause + file LICENSE")

  apache <- check_python_license("Apache-2.0")
  expect_identical(apache$category, "permissive")
  expect_identical(apache$cran_license, "Apache License (== 2.0)")
  expect_false(apache$needs_license_file)

  gpl <- check_python_license("GPL-3.0-or-later")
  expect_identical(gpl$category, "copyleft")
  expect_identical(gpl$cran_license, "GPL (>= 3)")
  expect_false(gpl$needs_license_file)

  lgpl <- check_python_license("LGPL-2.1")
  expect_identical(lgpl$category, "copyleft")
  expect_identical(lgpl$cran_license, "LGPL-2.1")

  expect_error(
    check_python_license("Proprietary - All Rights Reserved"),
    class = "pyport_license_error"
  )
  expect_error(
    check_python_license("CC-BY-NC-4.0"),
    class = "pyport_license_error"
  )
})

test_that("convert_pytest_code lowers pytest and unittest suites into runnable testthat tests", {
  py_suite <- "
import pytest
import unittest

def helper_add(x, y):
    return x + y

def test_basic_math():
    assert helper_add(2, 3) == 5
    assert helper_add(-1, 1) == 0
    with pytest.raises(ZeroDivisionError):
        _ = 10 // 0

class TestSuite(unittest.TestCase):
    def test_assertions(self):
        self.assertEqual(helper_add(10, 20), 30)
        self.assertTrue(5 > 2)
        self.assertFalse(2 > 5)
        self.assertIsNone(None)
"
  r_test_code <- convert_pytest_code(py_suite)
  expect_match(r_test_code, "test_that\\(\"test_basic_math\"")
  expect_match(r_test_code, "test_that\\(\"TestSuite::test_assertions\"")
  expect_match(r_test_code, "testthat::expect_error")

  # Evaluate the generated testthat code in a fresh environment!
  env <- new.env(parent = globalenv())
  eval(parse(text = r_test_code), envir = env)
})

test_that("pyport::convert builds a standalone multi-module R package with translated tests", {
  py_dir <- tempfile("pypkg_iterbox_")
  dir.create(file.path(py_dir, "iterbox"), recursive = TRUE)
  dir.create(file.path(py_dir, "tests"), recursive = TRUE)
  on.exit(unlink(py_dir, recursive = TRUE), add = TRUE)

  writeLines(c(
    "[project]",
    "name = \"iter-box\"",
    "version = \"0.2.1\"",
    "description = \"Iteration and windowing utilities\"",
    "license = \"MIT\""
  ), file.path(py_dir, "pyproject.toml"))

  writeLines(c(
    "def chunked(iterable, n):",
    "    if n <= 0:",
    "        raise ValueError('n must be positive')",
    "    buf = []",
    "    for item in iterable:",
    "        buf.append(item)",
    "        if len(buf) == n:",
    "            yield buf",
    "            buf = []",
    "    if len(buf) > 0:",
    "        yield buf",
    "",
    "class Accumulator:",
    "    def __init__(self, start=0):",
    "        self.total = start",
    "    def add(self, x):",
    "        self.total += x",
    "        return self.total"
  ), file.path(py_dir, "iterbox", "core.py"))

  writeLines(c(
    "from .core import chunked, Accumulator",
    "",
    "__all__ = ['chunked', 'Accumulator', 'flatten_once']",
    "",
    "def flatten_once(nested):",
    "    return [item for sub in nested for item in sub]"
  ), file.path(py_dir, "iterbox", "__init__.py"))

  writeLines(c(
    "import pytest",
    "from iterbox import chunked, Accumulator, flatten_once",
    "",
    "def test_chunked_and_flatten():",
    "    chunks = list(chunked([1, 2, 3, 4, 5], 2))",
    "    assert len(chunks) == 3",
    "    flat = flatten_once(chunks)",
    "    assert flat == [1, 2, 3, 4, 5]",
    "    with pytest.raises(ValueError):",
    "        list(chunked([1, 2], 0))",
    "",
    "def test_accumulator():",
    "    acc = Accumulator(10)",
    "    assert acc.add(5) == 15",
    "    assert acc.add(7) == 22"
  ), file.path(py_dir, "tests", "test_iterbox.py"))

  r_pkg_dir <- tempfile("rpkg_iterbox_")
  on.exit(unlink(r_pkg_dir, recursive = TRUE), add = TRUE)

  res <- convert(py_dir, r_pkg_dir)
  expect_identical(res$pkg_name, "iter.box")
  expect_identical(res$version, "0.2.1")
  expect_true(all(c("chunked", "Accumulator", "flatten_once") %in% res$exports))
  expect_true(file.exists(file.path(r_pkg_dir, "DESCRIPTION")))
  expect_true(file.exists(file.path(r_pkg_dir, "NAMESPACE")))
  expect_true(file.exists(file.path(r_pkg_dir, "LICENSE")))
  expect_true(file.exists(file.path(r_pkg_dir, "tests", "testthat", "test-iterbox.R")))

  # Evaluate the generated package's R files and run its generated testthat suite!
  pkg_env <- new.env(parent = globalenv())
  r_sources <- sort(list.files(file.path(r_pkg_dir, "R"), full.names = TRUE))
  for (rf in r_sources) {
    eval(parse(file = rf, keep.source = FALSE), envir = pkg_env)
  }
  test_file <- file.path(r_pkg_dir, "tests", "testthat", "test-iterbox.R")
  eval(parse(file = test_file, keep.source = FALSE), envir = pkg_env)
})

local_py_source <- function(files, env = parent.frame()) {
  src <- tempfile("pysrc_")
  dir.create(src)
  unlink_on_exit(src, env)
  for (nm in names(files)) {
    dir.create(dirname(file.path(src, nm)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[nm]], file.path(src, nm))
  }
  src
}

local_dest <- function(env = parent.frame()) {
  dest <- tempfile("rdest_")
  unlink_on_exit(dest, env)
  dest
}

unlink_on_exit <- function(path, env) {
  do.call(on.exit, list(bquote(unlink(.(path), recursive = TRUE)), add = TRUE), envir = env)
}

mod_py <- "def one():\n    return 1"
mit_toml <- c("[project]", "name = \"lictest\"", "license = \"MIT\"")

test_that("license versions are never widened", {
  cran <- function(x) check_python_license(x)$cran_license
  expect_identical(cran("GPL-2.0-only"), "GPL-2")
  expect_identical(cran("GPL-2.0-or-later"), "GPL (>= 2)")
  expect_identical(cran("GPLv3"), "GPL-3")
  expect_identical(cran("GPLv3+"), "GPL (>= 3)")
  expect_identical(cran("GNU General Public License v2 or later (GPLv2+)"), "GPL (>= 2)")
  expect_identical(cran("AGPL-3.0-only"), "AGPL-3")
  expect_identical(cran("BSD-2-Clause"), "BSD_2_clause + file LICENSE")
  expect_identical(cran("MIT OR Apache-2.0"), "MIT + file LICENSE")
})

test_that("missing, unrecognized and restrictive licenses are errors", {
  reason <- function(x) {
    tryCatch(check_python_license(x), pyport_license_error = function(e) e$reason)
  }
  for (x in list(NULL, character(), NA_character_, "", "Custom License", "MIT AND Foo-1.0", "GPL-9.0")) {
    expect_identical(reason(x), "unknown")
  }
  for (x in c("SSPL-1.0", "BUSL-1.1", "CC-BY-ND-4.0", "Proprietary")) {
    expect_identical(reason(x), "refused")
  }
})

test_that("convert() needs a license and leaves dest untouched without one", {
  src <- local_py_source(list("mod.py" = mod_py))
  dest <- local_dest()
  expect_error(convert(src, dest), class = "pyport_license_error")
  expect_false(dir.exists(dest))
  expect_identical(convert(src, dest, license = "MIT")$license$spdx, "MIT")
})

test_that("license = cannot override what upstream declares", {
  src <- local_py_source(list(
    "mod.py" = mod_py, "setup.cfg" = c("[metadata]", "name = x", "license = GPL-3.0-only")
  ))
  expect_warning(res <- convert(src, local_dest(), license = "MIT"), "Ignoring")
  expect_identical(res$license$cran_license, "GPL-3")

  src <- local_py_source(list("mod.py" = mod_py, "setup.cfg" = c("[metadata]", "license = Proprietary")))
  expect_error(convert(src, local_dest(), license = "MIT"), class = "pyport_license_error")
})

test_that("licenses are found in classifiers, wheel metadata, SPDX tags and license files", {
  spdx <- function(...) convert(local_py_source(list("mod.py" = mod_py, ...)), local_dest())$license$spdx
  expect_identical(
    spdx("pyproject.toml" = "classifiers = [\"License :: OSI Approved :: MIT License\"]"), "MIT"
  )
  expect_identical(
    spdx("x-1.0.dist-info/METADATA" = c("Name: x", "License-Expression: Apache-2.0")), "Apache-2.0"
  )
  expect_identical(
    spdx("setup.py" = "from setuptools import setup\nsetup(name='x', license='BSD-3-Clause')"),
    "BSD-3-Clause"
  )
  gpl3 <- c("GNU GENERAL PUBLIC LICENSE", "Version 3, 29 June 2007")
  expect_identical(spdx("COPYING" = gpl3), "GPL-3.0-only")
  expect_identical(spdx("COPYING" = gpl3, "setup.cfg" = "license = GPL"), "GPL-3.0-only")

  tagged <- local_py_source(list("mod.py" = c("# SPDX-License-Identifier: MIT", mod_py)))
  expect_identical(convert(file.path(tagged, "mod.py"), local_dest())$license$spdx, "MIT")
})

test_that("upstream license files are honored and preserved", {
  src <- local_py_source(list(
    "mod.py" = mod_py, "pyproject.toml" = mit_toml, "LICENSE" = "No derivative works are permitted."
  ))
  expect_error(convert(src, local_dest()), class = "pyport_license_error")

  notice <- c("MIT License", "", "Copyright (c) 2015-2019 Ada Example", "")
  src <- local_py_source(list("mod.py" = mod_py, "pyproject.toml" = mit_toml, "LICENSE" = notice))
  dest <- local_dest()
  convert(src, dest)
  expect_identical(
    readLines(file.path(dest, "LICENSE"))[1:2],
    c("YEAR: 2015-2019", "COPYRIGHT HOLDER: Ada Example")
  )
  expect_identical(readLines(file.path(dest, "inst", "upstream-license", "LICENSE")), notice)
})

test_that("convert() only overwrites packages it generated", {
  src <- local_py_source(list("mod.py" = mod_py, "pyproject.toml" = mit_toml))
  dest <- local_dest()
  dir.create(dest)
  thesis <- file.path(dest, "thesis.txt")
  writeLines("years of work", thesis)
  expect_error(convert(src, dest), "not generated by pyport")
  expect_identical(readLines(thesis), "years of work")

  unlink(thesis)
  convert(src, dest)
  writeLines("stale", file.path(dest, "R", "99-stale.R"))
  writeLines("keep", file.path(dest, "NOTES.txt"))
  expect_error(convert(src, dest, overwrite = FALSE), "overwrite = FALSE")
  convert(src, dest)
  expect_false(file.exists(file.path(dest, "R", "99-stale.R")))
  expect_true(file.exists(file.path(dest, "NOTES.txt")))
})

test_that("convert() refuses a dest that is, or contains, the source", {
  src <- local_py_source(list("pkg/mod.py" = mod_py, "pkg/pyproject.toml" = mit_toml))
  expect_error(convert(file.path(src, "pkg"), file.path(src, "pkg")), "contains `source`")
  expect_error(convert(file.path(src, "pkg"), src), "contains `source`")
  expect_true(file.exists(file.path(src, "pkg", "mod.py")))
})

test_that("convert() says once per session that it runs the source", {
  src <- local_py_source(list("mod.py" = mod_py, "pyproject.toml" = mit_toml))
  pyport_state$informed <- NULL
  expect_message(convert(src, local_dest()), "top-level code")
  expect_no_message(convert(src, local_dest()))
})

test_that("convert() stops when metadata and license text disagree", {
  src <- tempfile("src")
  dir.create(src)
  writeLines("def f():\n    return 1", file.path(src, "mod.py"))
  writeLines(c("[project]", 'name = "m"', 'license = "MIT"'), file.path(src, "pyproject.toml"))
  writeLines(c("GNU GENERAL PUBLIC LICENSE", "Version 3, 29 June 2007"), file.path(src, "LICENSE"))
  out <- tempfile("out")

  expect_error(convert(src, out), "conflicting", class = "pyport_license_error")
  expect_error(convert(src, out, license = "BSD-3-Clause"), class = "pyport_license_error")
  suppressMessages(convert(src, out, license = "GPL-3.0-only"))
  expect_match(readLines(file.path(out, "DESCRIPTION")), "^License: GPL-3$", all = FALSE)
})

test_that("a missing required license text leaves an earlier conversion intact", {
  src <- tempfile("src")
  dir.create(src)
  writeLines("def f():\n    return 1", file.path(src, "mod.py"))
  out <- tempfile("out")
  suppressMessages(convert(src, out, license = "MIT"))
  before <- list.files(out, recursive = TRUE)

  expect_error(convert(src, out, license = "ISC"), "original text", class = "pyport_license_error")
  expect_identical(list.files(out, recursive = TRUE), before)
})

test_that("metadata ignores same-named keys in tool tables and file references", {
  src <- tempfile("src")
  dir.create(src)
  writeLines(c(
    "[tool.other]", 'name = "wrong"', 'license = "GPL-3.0-only"', 'version = "9.9.9"',
    "[project]", 'name = "right"', 'version = "1.2.3"', "keywords = [", '  "a"', "]",
    'license = "MIT"'
  ), file.path(src, "pyproject.toml"))
  meta <- pyport:::read_python_metadata(src)
  expect_identical(meta$name, "right")
  expect_identical(meta$version, "1.2.3")
  expect_identical(meta$license, "MIT")

  unlink(file.path(src, "pyproject.toml"))
  writeLines(c("[metadata]", "name = right", "license = file: LICENSE", "[mypy]", "name = wrong"),
             file.path(src, "setup.cfg"))
  meta <- pyport:::read_python_metadata(src)
  expect_identical(meta$name, "right")
  expect_length(meta$license, 0L)
})
