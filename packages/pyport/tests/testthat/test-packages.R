# Write a Python package, given its files by path, and convert it.
convert_files <- function(files) {
  src <- tempfile("pysrc")
  files[["pyproject.toml"]] <- '[project]\nname = "mypkg"\nversion = "1.0"\nlicense = {text = "MIT"}'
  files[["LICENSE"]] <- "MIT License\n\nCopyright (c) 2020 A B"
  for (path in names(files)) {
    dir.create(dirname(file.path(src, path)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[path]], file.path(src, path))
  }
  dest <- tempfile("rpkg")
  result <- suppressMessages(convert(src, dest))
  result$dir <- dest
  result$codes <- vapply(result$diagnostics, function(d) d$code, character(1))
  result
}

# Load the R code like an installed package: in order and with locked bindings.
load_converted <- function(result) {
  ns <- new.env(parent = globalenv())
  collate <- read.dcf(file.path(result$dir, "DESCRIPTION"), fields = "Collate")[[1L]]
  for (file in scan(text = collate, what = "", quote = "'", quiet = TRUE)) {
    sys.source(file.path(result$dir, "R", file), envir = ns)
  }
  lockEnvironment(ns, bindings = TRUE)
  ns
}

test_that("modules of a package can import each other", {
  result <- convert_files(list(
    "src/mypkg/__init__.py" = paste(
      "from .alpha import Child, use_utils as uu", "from . import utils", "from .sub import deep",
      "import mypkg.sub.deep as dd",
      "def top():",
      "    return repr((Child().hi(), uu(), utils.double(4), deep.deepf(), dd.deepf()))",
      sep = "\n"
    ),
    "src/mypkg/alpha.py" = paste(
      "from mypkg.zbase import Base", "from . import utils as u",
      "class Child(Base):", "    def hi(self):", "        return 'child ' + super().hi()",
      "def use_utils():", "    from .utils import double as d, double", "    import mypkg.utils",
      "    u.COUNT = 5",
      "    return d(1) + double(2) + mypkg.utils.double(3) + u.get()",
      sep = "\n"
    ),
    "src/mypkg/zbase.py" = "class Base:\n    def hi(self):\n        return 'base'",
    "src/mypkg/utils.py" = "COUNT = 0\ndef double(x):\n    return 2 * x\ndef get():\n    return COUNT",
    "src/mypkg/sub/__init__.py" = "",
    "src/mypkg/sub/deep.py" = "def deepf():\n    return 'deep'"
  ))
  ns <- load_converted(result)
  expect_identical(ns$top(), "('child base', 17, 8, 'deep', 'deep')")
  expect_length(result$codes, 0L)
  expect_true("uu" %in% result$exports)
})

test_that("functions can reassign global variables in an installed package", {
  result <- convert_files(list("mypkg/__init__.py" = paste(
    "_cache = None", "limit = 3",
    "def cached():", "    global _cache", "    if _cache is None:", "        _cache = 0",
    "    _cache += limit", "    return _cache",
    "def peek():", "    return _cache",
    "def local():", "    _cache = 'local'", "    return _cache",
    sep = "\n"
  )))
  ns <- load_converted(result)
  ns$cached()
  expect_equal(ns$cached(), 6L)
  expect_identical(ns$local(), "local")
  expect_equal(ns$peek(), 6L)
})

test_that("name clashes between modules and unsupported imports are reported", {
  result <- convert_files(list(
    "mypkg/__init__.py" = "import socket\nfrom .a import run_a",
    "mypkg/a.py" = "def _helper():\n    return 'a'\ndef run_a():\n    return _helper()",
    "mypkg/b.py" = "def _helper():\n    return 'b'"
  ))
  expect_setequal(result$codes, c("PYPORT_NAME_COLLISION", "PYPORT_UNSUPPORTED_IMPORT"))
})

test_that("only unsupported metaclasses are reported", {
  codes <- function(code) {
    vapply(attr(transpile_python(code), "diagnostics"), function(d) d$code, character(1))
  }
  expect_false("PYPORT_METACLASS" %in% codes("import abc\nclass A(metaclass=abc.ABCMeta):\n    pass"))
  expect_true("PYPORT_METACLASS" %in% codes("class M:\n    pass\nclass A(metaclass=M):\n    pass"))
})

test_that("tests of a package can use its modules as objects", {
  code <- convert_pytest_code(
    "import mypkg.utils as ut\ndef test_double():\n    n = 2\n    assert ut.double(n) == 4",
    pkg_name = "mypkg", package_modules = c("mypkg", "mypkg.utils")
  )
  shared <- new.env(parent = globalenv())
  shared$double <- function(x) 2L * x
  env <- new.env(parent = globalenv())
  env$.py_mod_env <- shared
  env$test_that <- function(desc, code) force(code)
  expect_no_error(eval(parse(text = code), env))
})
