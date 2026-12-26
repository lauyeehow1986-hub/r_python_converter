# `pyport` compiles C code against the functions that `py_c_module()` gives to it.
# The tests of `pyport` run real C code. Here R functions take its place.

c_module <- function(init) {
  package <- new.env()
  package$.py_modules <- modules <- py_modules(package)
  body <- substitute(
    pyrt::py_c_module(environment(), init, function(fn, module, args, names) fn(module, args, names)),
    list(init = init)
  )
  eval(bquote(pyrt::py_module(modules, "_native", {.(body)})))
  py_import_module(modules, "_native")
}

test_that("a C module gets its functions from the C code", {
  module <- c_module(function(module, api) {
    api$func(module, "echo", function(module, args, names) list(args, names), "Returns the arguments.")
    NULL
  })
  echo <- py_getattr(module, "echo")
  expect_identical(echo(1L, key = "a"), list(list(1L, key = "a"), c("", "key")))
  expect_identical(py_repr(echo), "<built-in function echo>")
  expect_identical(py_getattr(echo, "__doc__"), "Returns the arguments.")
  expect_identical(py_getattr(echo, "__module__"), "_native")
  expect_identical(py_getattr(py_type(echo), "__name__"), "builtin_function_or_method")
})

test_that("errors of C code are Python exceptions", {
  module <- c_module(function(module, api) {
    api$func(module, "fail", function(module, args, names) {
      structure(list(py_builtin("ValueError")("bad")), class = "pyrt_c_error")
    }, NULL)
    NULL
  })
  expect_error(py_getattr(module, "fail")(), "bad", class = "ValueError")
})

test_that("a C module works in a registry with any name", {
  registry <- py_modules(environment())
  py_module(registry, "_answer", {
    pyrt::py_c_module(
      environment(),
      init = function(module, api) api$func(module, "answer", function() 42L, "The answer."),
      call = function(fn, module, args, names) fn()
    )
  })
  expect_identical(py_import_module(registry, "_answer")$answer(), 42L)
})
