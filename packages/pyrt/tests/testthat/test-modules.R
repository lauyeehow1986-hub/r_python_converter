test_that("integers above 2^31 are added as numbers", {
  expect_identical(py_str(py_add(py_pow(2L, 40L), py_pow(2L, 41L))), "3298534883328")
})

test_that("unsupported modules and names raise errors that say so", {
  expect_error(py_stdlib("socket", strict = TRUE), class = "ModuleNotFoundError")
  expect_error(py_import_from(py_stdlib("socket"), "x"), "does not support", class = "ImportError")
  expect_error(py_import_from(py_stdlib("math"), "nope"), class = "ImportError")
  expect_equal(py_import_from(py_stdlib("math"), "pi"), pi)
})

local_modules <- function() {
  ns <- new.env(parent = globalenv())
  ns$modules <- py_modules(ns)
  ns
}

test_that("modules run once, when they are first imported", {
  ns <- local_modules()
  runs <- 0L
  ns$ns_runs <- function() runs <<- runs + 1L
  py_module(ns$modules, "pkg", {
    ns_runs()
    answer <- 42L
  })
  py_module(ns$modules, "pkg.utils", answer <- 1L)
  expect_identical(runs, 0L)
  pkg <- py_import_module(ns$modules, "pkg.utils", top = TRUE)
  py_import_module(ns$modules, "pkg")
  expect_identical(runs, 1L)
  expect_identical(py_getattr(pkg, "answer"), 42L)
  expect_identical(pkg$utils$answer, 1L)
  expect_identical(py_getattr(pkg$utils, "__name__"), "pkg.utils")
  expect_error(pkg$nope, "module 'pkg' has no attribute 'nope'", class = "AttributeError")
  expect_error(py_import_module(ns$modules, "pkg.nope"), "No module named 'pkg.nope'", class = "ModuleNotFoundError")
})

test_that("a module that fails to load can be imported again", {
  ns <- local_modules()
  ns$fail <- TRUE
  py_module(ns$modules, "m", {
    if (fail) stop("not yet")
    x <- 1L
  })
  expect_error(py_import_module(ns$modules, "m"), "not yet")
  ns$fail <- FALSE
  expect_identical(py_import_module(ns$modules, "m")$x, 1L)
})

test_that("live exports follow the module", {
  ns <- local_modules()
  py_module(ns$modules, "pkg", {
    count <- 0L
    other <- 5L
  })
  py_load_modules(ns$modules, c(other = "pkg"))
  py_live_exports(ns$modules, c(count = "pkg"), ns)
  lockEnvironment(ns, bindings = TRUE)
  py_setattr(py_import_module(ns$modules, "pkg"), "count", 3L)
  expect_identical(ns$count, 3L)
  expect_identical(ns$other, 5L)
  expect_error(ns$count <- 1L, "Cannot assign|locked")
})

test_that("star imports respect `__all__`", {
  ns <- local_modules()
  py_module(ns$modules, "a", {
    x <- 1L
    .y <- 2L
    `_z` <- 3L
  })
  py_module(ns$modules, "b", {
    `__all__` <- pyrt::py_list(list("_z"))
    x <- 1L
    `_z` <- 3L
  })
  into <- new.env()
  py_import_star(py_import_module(ns$modules, "a"), into)
  expect_identical(ls(into, all.names = TRUE), "x")
  into <- new.env()
  py_import_star(py_import_module(ns$modules, "b"), into)
  expect_identical(ls(into, all.names = TRUE), "_z")
})

test_that("compiled modules cannot be changed", {
  ns <- local_modules()
  ns$fast <- function() 1L
  py_module(ns$modules, "pkg._c", native = TRUE)
  lockEnvironment(ns, bindings = TRUE)
  mod <- py_import_module(ns$modules, "pkg._c")
  expect_identical(mod$fast(), 1L)
  expect_error(py_setattr(mod, "fast", 1L), class = "NotImplementedError")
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
