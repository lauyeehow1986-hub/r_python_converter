# Expected results come from CPython. `tools/python_semantics.py` in the
# repository holds the programs and regenerates the fixture.
test_that("converted code gives the same results as CPython", {
  skip_if_not_installed("jsonlite")
  programs <- jsonlite::fromJSON(test_path("fixtures", "python-semantics.json"), simplifyVector = FALSE)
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
    eval_python("class M(type):\n    pass"),
    "cannot subclass"
  )
  partial <- eval_python("def g(value=1, **kw):\n    return value\ndef f():\n    return g(val=3)")
  expect_error(partial$f(), class = "TypeError")
  expect_error(
    eval_python("import socket\ndef f():\n    return socket.create_connection(1)")$f(),
    "module 'socket' has no attribute 'create_connection' (pyrt does not support this module)",
    fixed = TRUE
  )
  expect_error(eval_python("from socket import create_connection"), class = "ImportError")
})
