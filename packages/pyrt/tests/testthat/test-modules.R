test_that("integers above 2^31 are added as numbers", {
  expect_identical(py_str(py_add(py_pow(2L, 40L), py_pow(2L, 41L))), "3298534883328")
})

test_that("unsupported modules and names raise errors that say so", {
  expect_error(py_stdlib("bz2", strict = TRUE), class = "ModuleNotFoundError")
  expect_error(py_import_from(py_stdlib("bz2"), "x"), "does not support", class = "ImportError")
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

test_that("a module loads after its package", {
  ns <- local_modules()
  py_module(ns$modules, "pkg", {
    order <- "pkg"
    Path <- pyrt::py_import_from(pyrt:::load_module(modules, "pkg.path")$module, "Path")
  })
  py_module(ns$modules, "pkg.path", {
    order <- pyrt::py_getattr(pyrt:::load_module(modules, "pkg")$module, "order")
    Path <- "path"
  })
  path <- load_module(ns$modules, "pkg.path")$module
  expect_identical(path$order, "pkg")
  expect_identical(py_import_module(ns$modules, "pkg")$Path, "path")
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

test_that("namedtuple classes can define dunder methods", {
  base <- py_stdlib("typing")$NamedTuple
  point <- py_class("P", list(base), list(.py_fields = "x", `__eq__` = function(self, other) TRUE))
  expect_true(py_eq(point(1L), point(2L)))
  expect_identical(point(1L)$x, 1L)
})

test_that("keyword-only dataclass fields cannot be given by position", {
  dataclasses <- py_stdlib("dataclasses")
  point <- dataclasses$dataclass(kw_only = TRUE)(py_class("P", dict = list(.py_fields = c("x", "y"), y = 2L)))
  expect_identical(point(x = 1L)$y, 2L)
  expect_error(point(1L), "takes 1 positional argument but 2 were given", class = "TypeError")
  expect_error(point(), "missing 1 required keyword-only argument: 'x'", class = "TypeError")
})

test_that("a function can serve as metaclass", {
  tag <- function(name, bases, ns, ...) paste("made", name)
  expect_identical(py_class("A", kwds = list(metaclass = tag)), "made A")
})

test_that("flags combine and reject values out of range", {
  enum <- py_stdlib("enum")
  perm <- py_class("Perm", list(enum$Flag), list(R = 4L, W = 2L, X = 1L))
  expect_identical(py_repr(py_bitor(perm$R, perm$X)), "<Perm.R|X: 5>")
  expect_true(py_in(perm$R, perm(6L)))
  expect_error(perm(8L), "invalid value 8", class = "ValueError")
})

test_that("copies of objects are independent", {
  copy <- py_stdlib("copy")
  node <- py_class("Node")()
  py_setattr(node, "items", py_list(list(1L)))
  py_setattr(node, "me", node)
  deep <- copy$deepcopy(node)
  expect_true(py_is(deep$me, deep))
  expect_false(py_is(deep$items, node$items))
  expect_true(py_is(copy$copy(node)$items, node$items))
})

test_that("keywords that abbreviate a parameter reach `**kwargs`", {
  fn <- function(alpha, ...) {
    py_check_args(...)
    list(alpha = alpha, kwargs = py_split_varargs(list(...))$kwargs)
  }
  got <- fn(1L, al = 5L)
  expect_identical(got$alpha, 1L)
  expect_identical(py_repr(got$kwargs), "{'al': 5}")
})

test_that("a module can compute attributes with `__getattr__()` and `__dir__()`", {
  ns <- local_modules()
  py_module(ns$modules, "lazy", {
    known <- 1L
    `__getattr__` <- function(name) {
      if (name == "made") return("made by __getattr__")
      pyrt::py_raise("AttributeError", paste("no", name))
    }
    `__dir__` <- function() pyrt::py_list(list("made", "known"))
  })
  lazy <- py_import_module(ns$modules, "lazy")
  expect_identical(lazy$known, 1L)
  expect_identical(lazy$made, "made by __getattr__")
  expect_identical(py_import_from(lazy, "made"), "made by __getattr__")
  expect_error(lazy$other, "no other", class = "AttributeError")
  expect_identical(py_getattr(lazy, "other", 5L), 5L)
  expect_error(py_import_from(lazy, "other"), "cannot import name 'other' from 'lazy'", class = "ImportError")
  expect_identical(py_repr(py_builtin("dir")(lazy)), "['known', 'made']")
})

test_that("R does not compile the code of a module while it loads", {
  modules <- py_modules(new.env(parent = topenv()))
  py_module(modules, "quick", {
    level <- compiler::enableJIT(-1L)
  })
  py_module(modules, "broken", {
    stop("broken")
  })
  before <- compiler::enableJIT(3L)
  on.exit(compiler::enableJIT(before))
  expect_identical(py_import_module(modules, "quick")$level, 0L)
  expect_identical(compiler::enableJIT(-1L), 3L)
  expect_error(py_import_module(modules, "broken"), "broken")
  expect_identical(compiler::enableJIT(-1L), 3L)
})

test_that("modules of the standard library are read when they are first used", {
  files <- list.files(stdlib_folder(), "[.]R$")
  expect_setequal(sub("[.]R$", "", files), ls(converted_stdlib$registered, all.names = TRUE))
  expect_identical(py_repr(py_stdlib("colorsys")$rgb_to_hls(1, 0, 0)), "(0.0, 0.5, 1.0)")
})
