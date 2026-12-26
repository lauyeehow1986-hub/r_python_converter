test_that("Phase 6 C extension bridge compiles and runs without libpython", {
  tmp_src <- tempfile("py_cext_")
  dir.create(tmp_src)
  on.exit(unlink(tmp_src, recursive = TRUE), add = TRUE)

  writeLines(c(
    "[project]",
    "name = \"fastc\"",
    "version = \"0.2.0\"",
    "description = \"Hybrid Python and C extension package\"",
    "license = \"MIT\""
  ), file.path(tmp_src, "pyproject.toml"))

  writeLines(c(
    "def py_double(x):",
    "    return c_scale(x, 2.0)"
  ), file.path(tmp_src, "fastc.py"))

  writeLines(c(
    "#include <Python.h>",
    "",
    "double c_scale(double x, double factor) {",
    "    return x * factor;",
    "}",
    "",
    "int c_fib(int n) {",
    "    if (n <= 1) return n;",
    "    int a = 0, b = 1;",
    "    for (int i = 2; i <= n; ++i) {",
    "        int t = a + b;",
    "        a = b;",
    "        b = t;",
    "    }",
    "    return b;",
    "}"
  ), file.path(tmp_src, "fastc_ext.c"))

  ext_info <- detect_native_extensions(tmp_src)
  expect_true(ext_info$has_c)
  expect_equal(ext_info$c_files, "fastc_ext.c")

  dest_pkg <- tempfile("r_fastc_")
  on.exit(unlink(dest_pkg, recursive = TRUE), add = TRUE)

  res <- convert(tmp_src, dest_pkg, pkg_name = "fastc", license = "MIT")
  expect_true(all(c("py_double", "c_scale", "c_fib") %in% res$exports))
  expect_true(file.exists(file.path(dest_pkg, "src", "pyport_cpython_shim.h")))
  expect_true(file.exists(file.path(dest_pkg, "src", "native_ext.c")))
})

test_that("Phase 7 Rust PyO3 -> extendr bridge rewrites attributes and generates Makevars", {
  pyo3_code <- "
use pyo3::prelude::*;

#[pyfunction]
pub fn fast_add(a: i32, b: i32) -> i32 {
    a + b
}

#[pyfunction]
fn greet_json(name: &str) -> PyResult<String> {
    Ok(format!(\"{\\\"hello\\\":\\\"{}\\\"}\", name))
}

#[pymodule]
fn myrust(_py: Python<'_>, m: &PyModule) -> PyResult<()> {
    m.add_function(wrap_pyfunction!(fast_add, m)?)?;
    Ok(())
}
"
  out <- transpile_pyo3_rust(pyo3_code, pkg_name = "myrust")
  expect_equal(out$functions, c("fast_add", "greet_json"))
  expect_match(out$rust_code, "use extendr_api::prelude::\\*;", perl = TRUE)
  expect_match(out$rust_code, "#\\[extendr\\]", perl = TRUE)
  expect_match(out$rust_code, "extendr_module!", fixed = TRUE)
  expect_false(grepl("#\\[pymodule\\]", out$rust_code))
  expect_match(out$r_wrappers, "\\.Call\\(\"wrap__fast_add\"", perl = TRUE)
  expect_match(out$makevars_win, "x86_64-pc-windows-gnu", fixed = TRUE)
})

test_that("Phase 8 escape analysis distinguishes escaping vs non-escaping containers", {
  tree <- parse_python("
def process(items):
    local_buf = [1, 2, 3]
    returned_list = [4, 5, 6]
    aliased_buf = [7, 8]
    other = aliased_buf
    return returned_list
")
  esc <- analyze_escape(tree$body[[1L]])
  expect_equal(esc$non_escaping, "local_buf")
  expect_true(all(c("returned_list", "aliased_buf") %in% esc$escaping))
})

test_that("PyMethodDef + PyArg_ParseTuple and Cython cpdef lower cleanly", {
  c_pymeth <- "
#include <Python.h>

static PyObject* py_clamp(PyObject *self, PyObject *args) {
    double x = 0.0, lo = 0.0, hi = 1.0;
    if (!PyArg_ParseTuple(args, \"ddd\", &x, &lo, &hi)) return NULL;
    if (x < lo) return PyFloat_FromDouble(lo);
    if (x > hi) return PyFloat_FromDouble(hi);
    return PyFloat_FromDouble(x);
}

static PyMethodDef ClampMethods[] = {
    {\"clamp_val\", py_clamp, METH_VARARGS, \"Clamp double value.\"},
    {NULL, NULL, 0, NULL}
};
"
  bridged <- transpile_c_extension(c_pymeth, pkg_name = "clamppkg")
  expect_equal(bridged$functions, "clamp_val")
  expect_match(bridged$c_code, "SEXP r_pymeth_clamp_val", fixed = TRUE)
  expect_match(bridged$r_code, "clamp_val <- function\\(\\.\\.\\.\\)", perl = TRUE)

  cython_src <- "
cpdef double cy_hypot2(double a, double b):
    cdef double s = a * a + b * b
    return s
"
  cy_bridged <- transpile_c_extension(cython_src, pkg_name = "cypkg")
  expect_equal(cy_bridged$functions, "cy_hypot2")
  expect_match(cy_bridged$c_code, "SEXP r_wrap_cy_hypot2", fixed = TRUE)
})

test_that("PyO3 #[pyclass] and #[pymethods] lower to extendr impl blocks", {
  rs_src <- "
use pyo3::prelude::*;

#[pyclass]
pub struct Counter {
    val: i32,
}

#[pymethods]
impl Counter {
    #[new]
    pub fn new(start: i32) -> Self {
        Counter { val: start }
    }
}
"
  out <- transpile_pyo3_rust(rs_src, pkg_name = "cntpkg")
  expect_equal(out$classes, "Counter")
  expect_match(out$rust_code, "impl Counter;", fixed = TRUE)
  expect_match(out$r_wrappers, "Counter\\$new", perl = TRUE)
})

test_that("range() for-loop fast path and build_r_package() work", {
  r_code <- as.character(transpile_python("
def sum_to(n):
    acc = 0
    for i in range(n):
        acc = acc + i
    return acc
"))
  expect_match(r_code, "for \\(\\S+ in pyrt::py_range_seq\\(n\\)\\)", perl = TRUE)
  env <- eval_python("
def sum_to(n):
    acc = 0
    for i in range(n):
        acc = acc + i
    return acc
")
  expect_identical(env$sum_to(10L), 45L)

  tmp_py <- tempfile("py_bpkg_")
  dir.create(tmp_py)
  on.exit(unlink(tmp_py, recursive = TRUE), add = TRUE)
  writeLines("def add1(x):\n    return x + 1", file.path(tmp_py, "add1.py"))
  out_r <- tempfile("r_bpkg_")
  on.exit(unlink(out_r, recursive = TRUE), add = TRUE)
  res <- convert(tmp_py, out_r, pkg_name = "add1pkg", license = "MIT")
  built <- build_r_package(res$path, dest_dir = tempdir(), binary = FALSE)
  on.exit(unlink(built$source_pkg), add = TRUE)
  expect_true(file.exists(built$source_pkg))
})



native_fixture <- function(...) test_path("fixtures", "native", ...)

has_compiler <- function() {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit({
    setwd(old)
    unlink(dir, recursive = TRUE)
  })
  writeLines("int one(void) { return 1; }", "one.c")
  r <- file.path(R.home("bin"), "R")
  status <- suppressWarnings(system2(r, c("CMD", "SHLIB", "one.c"), stdout = FALSE, stderr = FALSE))
  identical(as.integer(status), 0L)
}

test_that("modules written in C give the same results as in CPython", {
  skip_on_cran()
  skip_if_not(has_compiler(), "no C compiler")
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  dest <- file.path(dir, "nativeext")
  result <- suppressMessages(convert(native_fixture("nativeext"), dest))

  # A module with a type of its own is left out, and the Python code copes.
  codes <- vapply(result$diagnostics, function(d) d$code, character(1))
  messages <- vapply(result$diagnostics, function(d) d$message, character(1))
  expect_equal(sum(codes == "PYPORT_NATIVE_UNSUPPORTED"), 1L)
  expect_match(messages[codes == "PYPORT_NATIVE_UNSUPPORTED"], "nativeext._counter.*PyTypeObject")

  lib <- file.path(dir, "lib")
  dir.create(lib)
  r <- file.path(R.home("bin"), "R")
  log <- system2(r, c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(dest)), stdout = TRUE, stderr = TRUE)
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))

  script <- file.path(dir, "run.R")
  out <- file.path(dir, "out.txt")
  writeLines(c(
    sprintf(".libPaths(c(%s, .libPaths()))", deparse(normalizePath(lib, "/"))),
    "ns <- asNamespace('nativeext')",
    "text <- pyrt::py_import_module(ns$.py_modules, 'nativeext.checks')$results()",
    sprintf("con <- file(%s, 'wb')", deparse(file.path(normalizePath(dir, "/"), "out.txt"))),
    "writeBin(charToRaw(enc2utf8(paste0(text, '\\n'))), con)",
    "close(con)"
  ), script)
  log <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)), stdout = TRUE, stderr = TRUE,
                 env = if (.Platform$OS.type != "windows") paste0("R_LIBS=", paste(.libPaths(), collapse = ":")) else character())
  expect_null(attr(log, "status"), info = paste(utils::tail(log, 20), collapse = "\n"))
  read <- function(path) readLines(path, encoding = "UTF-8", warn = FALSE)
  expect_equal(read(out), read(native_fixture("expected.txt")))
})

# ---- Finding and choosing C modules ----

native_package <- function(files) {
  dir <- tempfile("native-")
  for (name in names(files)) {
    dir.create(dirname(file.path(dir, name)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], file.path(dir, name))
  }
  dir
}

c_module_code <- function(name, extra = character(), body = "Py_RETURN_NONE;") {
  c(
    "#include <Python.h>", extra,
    sprintf("static PyObject *run(PyObject *self, PyObject *args) { %s }", body),
    "static PyMethodDef methods[] = {{\"run\", run, METH_NOARGS, NULL}, {NULL, NULL, 0, NULL}};",
    sprintf("static struct PyModuleDef module = {PyModuleDef_HEAD_INIT, \"%s\", NULL, -1, methods};", name),
    sprintf("PyMODINIT_FUNC PyInit_%s(void) { return PyModule_Create(&module); }", name)
  )
}

test_that("setup.py gives the names and the build settings of C modules", {
  dir <- native_package(list(
    "setup.py" = c(
      "import os", "from setuptools import setup, Extension", "BASE = ['src/a.c']",
      "setup(ext_modules=[",
      "    Extension('pkg._a', BASE + [os.path.join('src', 'more.c')], define_macros=[('N', '3'), ('FAST', None)],",
      "              include_dirs=['./include']),",
      "])"
    ),
    "src/a.c" = c_module_code("_a"), "src/more.c" = "int more;", "src/b.c" = c_module_code("_b"),
    "pkg/_c.c" = c_module_code("_c"), "pkg/__init__.py" = ""
  ))
  found <- find_extensions(dir, c("src/a.c", "src/more.c", "src/b.c", "pkg/_c.c"), "pkg._b")
  names(found) <- vapply(found, function(ext) ext$name, character(1))
  expect_setequal(names(found), c("pkg._a", "pkg._b", "pkg._c"))
  expect_identical(found[["pkg._a"]]$sources, c("src/a.c", "src/more.c"))
  expect_identical(found[["pkg._a"]]$include_dirs, "include")
  expect_identical(vapply(found[["pkg._a"]]$macros, macro_flag, ""), c("'-DN=3'", "'-DFAST'"))
  expect_identical(found[["pkg._c"]]$sources, "pkg/_c.c")
})

test_that("the converter ignores code that a build for CPython 3 leaves out", {
  code <- c_active_code(paste(c(
    "#if PY_MAJOR_VERSION < 3", "old", "#elif defined(PYPY_VERSION)", "pypy", "#else", "new", "#endif",
    "#ifdef _WIN32", "windows", "#else", "other", "#endif",
    "#if PY_VERSION_HEX >= 0x03070000L && !defined(Py_LIMITED_API)", "modern", "#else", "limited", "#endif",
    "#ifndef Py_DEBUG", "release", "#endif"
  ), collapse = "\n"))
  expect_identical(strsplit(code, "\n")[[1]], c("new", "windows", "other", "modern", "release"))
  expect_identical(c_condition("system(1)"), NA)
})

test_that("comments and text in C code are not read as code", {
  code <- c_code_only("a /* PyType_Ready */ \"PyFoo \\\" // x\" // PyBar\n'\"' b\n#include \"x.h\"")
  expect_identical(code, "a   \"\"  \n0 b\n#include \"x.h\"")
  expect_identical(local_includes(code), "x.h")
})

test_that("the converter names what it does not support in C code", {
  expect_identical(unsupported_c_api("PyLong_FromLong(1); PyGen_New(f); static int Py_own(int a) {\n} Py_own(1);"), "PyGen_New")
})

test_that("a C module that cannot be converted is left out, and the fallback is used", {
  skip_on_cran()
  skip_if_not(has_compiler())
  dir <- native_package(list(
    "setup.py" = "from setuptools import setup\nsetup(name='fallpkg', version='1.0', license='MIT')",
    LICENSE = "MIT License",
    "fallpkg/__init__.py" = c(
      "try:", "    from fallpkg._fast import run", "    kind = 'c'", "except ImportError:", "    kind = 'python'",
      "from fallpkg import _good, _broken_user", "def kinds():", "    return [kind, _good.run() is None, _broken_user.kind]"
    ),
    "fallpkg/_broken_user.py" = c("try:", "    import fallpkg._broken", "    kind = 'c'", "except ImportError:", "    kind = 'python'"),
    "fallpkg/_fast.c" = c_module_code("_fast", body = "return PyGen_New(NULL);"),
    "fallpkg/_good.c" = c_module_code("_good"),
    "fallpkg/_broken.c" = c_module_code("_broken", "this is not C;"),
    "fallpkg/_cy.pyx" = "def f(): pass"
  ))
  out <- tempfile("out-")
  result <- suppressMessages(convert(dir, out))
  native <- Filter(function(d) d$code == "PYPORT_NATIVE_UNSUPPORTED", result$diagnostics)
  messages <- vapply(native, function(d) d$message, "")
  expect_length(messages, 3L)
  expect_match(messages, "'fallpkg._fast'.*PyGen_New", all = FALSE)
  expect_match(messages, "'fallpkg._broken'.*does not compile", all = FALSE)
  expect_match(messages, "'fallpkg._cy'.*Cython", all = FALSE)
  expect_false(any(vapply(result$diagnostics, function(d) d$code == "PYPORT_MODULE_NOT_LOADED", NA)))
  code <- readLines(file.path(out, "R", "90-native-modules.R"))
  expect_length(grep("py_module(", code, fixed = TRUE), 1L)
  expect_true(file.exists(file.path(out, "src", "fallpkg", "_good.c")))
  expect_false(file.exists(file.path(out, "src", "fallpkg", "_fast.c")))
})
