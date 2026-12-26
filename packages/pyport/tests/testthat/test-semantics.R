# Expected results come from CPython. `tools/python_semantics.py` in the
# repository holds the programs and regenerates the fixture.
test_that("converted code gives the same results as CPython", {
  skip_if_not_installed("jsonlite")
  # `recursion_900` nests deeper than R allows by default.
  old <- options(expressions = 20000L)
  on.exit(options(old))
  programs <- jsonlite::fromJSON(test_path("fixtures", "python-semantics.json"), simplifyVector = FALSE)
  # All programs take about ten minutes.
  if (!identical(Sys.getenv("NOT_CRAN"), "true")) programs <- programs[seq(1L, length(programs), by = 12L)]
  # Some programs write files, so they run in a temporary directory.
  work_dir <- tempfile()
  dir.create(work_dir)
  old_wd <- setwd(work_dir)
  on.exit({
    setwd(old_wd)
    unlink(work_dir, recursive = TRUE)
  }, add = TRUE)
  # `pickle` looks the module up.
  imported <- pyrt::py_stdlib("sys")$modules
  on.exit(imported$pop("m", NULL), add = TRUE)
  for (name in names(programs)) {
    module <- list2env(list(`__name__` = "m"), parent = globalenv())
    assign(".py_mod_env", module, envir = module)
    class(module) <- "pyrt_module"
    imported$set("m", module)
    actual <- tryCatch(
      as.character(eval_python(programs[[name]]$code, module)$f()),
      error = function(e) paste("Error:", conditionMessage(e))
    )
    expect_identical(enc2utf8(actual), enc2utf8(programs[[name]]$expected), label = name)
  }
})

test_that("code that cannot be converted faithfully fails instead of guessing", {
  expect_error(
    eval_python("import tkinter\ndef f():\n    return tkinter.Tk(1)")$f(),
    "module 'tkinter' has no attribute 'Tk' (pyrt does not support this module)",
    fixed = TRUE
  )
  expect_error(
    eval_python("from tkinter import Tk\ndef f():\n    return Tk(1)")$f(),
    "pyrt does not support 'tkinter.Tk'", fixed = TRUE
  )
  guarded <- eval_python("try:\n    from tkinter import Tk\nexcept ImportError:\n    Tk = None")
  expect_true(pyrt::is_py_none(guarded$Tk))
})

test_that("recursion that is too deep for R raises RecursionError", {
  module <- eval_python(
    "def loop(n):\n    return loop(n + 1)\ndef f():\n    try:\n        loop(0)\n    except RecursionError as e:\n        return str(e)"
  )
  expect_identical(module$f(), "maximum recursion depth exceeded")
})
