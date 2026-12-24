test_that("integers above 2^31 are added as numbers", {
  expect_identical(py_str(py_add(py_pow(2L, 40L), py_pow(2L, 41L))), "3298534883328")
})

test_that("unsupported modules and names raise errors that say so", {
  expect_error(py_stdlib("socket", strict = TRUE), class = "ModuleNotFoundError")
  expect_error(py_import_from(py_stdlib("socket"), "x"), "does not support", class = "ImportError")
  expect_error(py_import_from(py_stdlib("math"), "nope"), class = "ImportError")
  expect_equal(py_import_from(py_stdlib("math"), "pi"), pi)
})

test_that("package modules look names up in the shared environment", {
  pkg <- new.env(parent = globalenv())
  pkg$answer <- 42L
  state <- new.env(parent = pkg)
  state$count <- 0L
  mod <- py_package_module(state, "pkg", "pkg.utils")
  expect_identical(py_getattr(mod, "answer"), 42L)
  expect_identical(mod$count, 0L)
  expect_identical(py_getattr(py_getattr(mod, "utils"), "__name__"), "pkg.utils")
  expect_error(py_getattr(mod, "nope"), "module 'pkg' has no attribute 'nope'", class = "AttributeError")

  py_setattr(mod, "count", 3L)
  expect_identical(state$count, 3L)
  lockEnvironment(pkg, bindings = TRUE)
  expect_error(py_setattr(mod, "answer", 1L), class = "NotImplementedError")
})

test_that("warnings carry their Python category and can be ignored", {
  warnings <- py_stdlib("warnings")
  expect_warning(warnings$warn("old", make_builtin_exc_class("DeprecationWarning")), "old", class = "DeprecationWarning")
  guard <- warnings$catch_warnings()
  guard$`__enter__`()
  warnings$simplefilter("ignore")
  expect_no_warning(warnings$warn("quiet"))
  guard$`__exit__`(NULL, NULL, NULL)
  expect_warning(warnings$warn("loud"), "UserWarning: loud")
})

test_that("namedtuple classes refuse methods that would be ignored", {
  base <- py_stdlib("typing")$NamedTuple
  expect_error(
    py_class("P", list(base), list(.py_fields = "x", `__eq__` = function(self, other) TRUE)),
    class = "NotImplementedError"
  )
})

test_that("keyword-only dataclass fields raise an error", {
  dataclasses <- py_stdlib("dataclasses")
  expect_error(dataclasses$field(kw_only = TRUE), class = "NotImplementedError")
  expect_error(dataclasses$dataclass(kw_only = TRUE), class = "NotImplementedError")
})

test_that("unsupported metaclasses raise an error", {
  expect_error(py_class("A", kwds = list(metaclass = function(...) NULL)), class = "NotImplementedError")
})
