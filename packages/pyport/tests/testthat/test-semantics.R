# Expected results come from CPython. `tools/python_semantics.py` in the
# repository holds the programs and regenerates the fixture.
test_that("converted code gives the same results as CPython", {
  skip_if_not_installed("jsonlite")
  # `recursion_900` nests deeper than R allows by default.
  old <- options(expressions = 20000L)
  on.exit(options(old))
  programs <- jsonlite::fromJSON(test_path("fixtures", "python-semantics.json"), simplifyVector = FALSE)
  # Some programs write files, so they run in a temporary directory.
  work_dir <- tempfile()
  dir.create(work_dir)
  old_wd <- setwd(work_dir)
  on.exit({
    setwd(old_wd)
    unlink(work_dir, recursive = TRUE)
  }, add = TRUE)
  for (name in names(programs)) {
    actual <- tryCatch(
      as.character(eval_python(programs[[name]]$code)$f()),
      error = function(e) paste("Error:", conditionMessage(e))
    )
    expect_identical(enc2utf8(actual), enc2utf8(programs[[name]]$expected), label = name)
  }
})

test_that("code that cannot be converted faithfully fails instead of guessing", {
  expect_error(
    eval_python("import signal\ndef f():\n    return signal.setitimer(1)")$f(),
    "module 'signal' has no attribute 'setitimer' (pyrt does not support this module)",
    fixed = TRUE
  )
  expect_error(
    eval_python("from signal import setitimer\ndef f():\n    return setitimer(1)")$f(),
    "pyrt does not support 'signal.setitimer'", fixed = TRUE
  )
  guarded <- eval_python("try:\n    from signal import setitimer\nexcept ImportError:\n    setitimer = None")
  expect_true(pyrt::is_py_none(guarded$setitimer))
})

test_that("recursion that is too deep for R raises RecursionError", {
  module <- eval_python(
    "def loop(n):\n    return loop(n + 1)\ndef f():\n    try:\n        loop(0)\n    except RecursionError as e:\n        return str(e)"
  )
  expect_identical(module$f(), "maximum recursion depth exceeded")
})
