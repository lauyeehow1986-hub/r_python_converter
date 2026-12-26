facts <- function(sysname, release, version, machine, os_version) {
  platform_facts(c(sysname = sysname, release = release, version = version, nodename = "h", machine = machine), os_version)
}

test_that("platform facts use the names that Python reports", {
  windows <- facts("Windows", "10 x64", "build 26300", "x86-64", "Windows 11 x64 (build 26300)")
  expect_identical(windows[c("system", "release", "version", "machine")], list(
    system = "Windows", release = "11", version = "10.0.26300", machine = "AMD64"
  ))
  expect_identical(platform_tag(windows), "win-amd64")
  expect_identical(facts("Windows", "10 x64", "build 19045", "x86-64", "Windows 10 x64 (build 19045)")$release, "10")
  server <- facts("Windows", "10 x64", "build 20348", "x86-64", "Windows Server 2022 x64 (build 20348)")
  expect_identical(server$release, "2022Server")

  linux <- facts("Linux", "6.8.0-1", "#1 SMP", "x86_64", "Ubuntu 24.04 LTS")
  expect_identical(linux$release, "6.8.0-1")
  expect_identical(platform_tag(linux), "linux-x86_64")

  mac <- facts("Darwin", "23.5.0", "Darwin Kernel Version 23.5.0", "arm64", "macOS Sonoma 14.5")
  expect_identical(mac$mac_version, "14.5")
  expect_identical(platform_tag(mac), "macosx-14.5-arm64")
})

test_that("the platform module describes this computer", {
  platform <- py_stdlib("platform")
  uname <- platform$uname()
  expect_identical(uname$system, platform$system())
  expect_identical(platform$system(), switch(Sys.info()[["sysname"]], Windows = "Windows", Darwin = "Darwin", Linux = "Linux"))
  expect_length(py_collect(platform$mac_ver()), 3L)
  expect_identical(platform$python_version(), "3.12.0")
  expect_identical(py_collect(platform$python_version_tuple()), list("3", "12", "0"))
  expect_identical(platform$python_implementation(), "pyrt")
})

test_that("sysconfig and importlib.machinery describe an interpreter without compiled modules", {
  sysconfig <- py_stdlib("sysconfig")
  expect_identical(sysconfig$get_config_var("py_version_nodot"), "312")
  expect_null(sysconfig$get_config_var("SOABI"))
  expect_identical(sysconfig$get_config_var("Py_DEBUG"), 0L)
  expect_identical(sysconfig$get_platform(), platform_tag(platform_facts()))
  machinery <- py_stdlib("importlib.machinery")
  expect_identical(py_collect(machinery$EXTENSION_SUFFIXES), list())
  expect_identical(py_collect(machinery$all_suffixes()), list(".py", ".pyc"))
  expect_identical(py_stdlib("importlib")$import_module("re"), py_stdlib("re"))
  expect_error(py_stdlib("importlib")$import_module("nosuchmodule"), "ModuleNotFoundError")
})

test_that("realpath() resolves links in the folders of a path that does not exist", {
  path_module <- py_getattr(py_stdlib("os"), "path")
  realpath <- py_getattr(path_module, "realpath")
  missing_ok <- py_getattr(path_module, "ALLOW_MISSING")
  top <- realpath(tempfile("links"))
  dir.create(file.path(top, "in"), recursive = TRUE)
  dir.create(file.path(top, "out"))
  link <- file.path(top, "in", "link")
  made <- if (.Platform$OS.type == "windows") Sys.junction(file.path(top, "out"), link) else file.symlink(file.path(top, "out"), link)
  skip_if_not(isTRUE(made), "cannot create links here")
  join <- py_getattr(path_module, "join")
  expect_identical(realpath(link), join(top, "out"))
  expect_identical(realpath(join(link, "new", "a.txt")), join(top, "out", "new", "a.txt"))
  expect_identical(realpath(join(link, "new"), strict = missing_ok), join(top, "out", "new"))
  expect_error(realpath(join(link, "new"), strict = TRUE), "FileNotFoundError")
  unlink(file.path(top, "out"), recursive = TRUE)
  expect_error(realpath(join(link, "new"), strict = TRUE), "Error")

  tarfile <- py_stdlib("tarfile")
  member <- py_getattr(tarfile, "TarInfo")("link/evil.txt")
  dir.create(file.path(top, "out"))
  expect_error(py_getattr(tarfile, "data_filter")(member, join(top, "in")), "outside the destination")
})

test_that("realpath() follows links as the kernel of a POSIX system does", {
  tree <- list(
    "/a" = "dir", "/a/f" = "file", "/a/up" = "../b", "/b" = "dir", "/b/c" = "dir", "/abs" = "/b/c",
    "/l1" = "l2", "/l2" = "l1", "/gone" = "nowhere/x", "/chain" = "abs/.."
  )
  look <- function(path) if (is.null(tree[[path]])) "" else tree[[path]]
  resolve <- function(path, strict = FALSE, missing_ok = FALSE) {
    pyrt:::posix_realpath(path, strict, missing_ok, cwd = "/a", kind = function(p) {
      if (look(p) %in% c("", "dir", "file")) look(p) else "link"
    }, target = look)
  }
  expect_identical(resolve("f"), "/a/f")
  expect_identical(resolve("up/c/./new"), "/b/c/new")
  expect_identical(resolve("/abs/../q"), "/b/q")
  expect_identical(resolve("/chain/c"), "/b/c")
  expect_identical(resolve("/gone/y"), "/nowhere/x/y")
  expect_identical(resolve("/"), "/")
  expect_identical(resolve("/l1/x"), "/l1/x")
  expect_error(resolve("/l1", TRUE, TRUE), "symbolic links")
  expect_error(resolve("/a/f/x", TRUE, TRUE), "Not a directory")
  expect_error(resolve("/zz", TRUE), "No such file")
  expect_identical(resolve("/zz/y", TRUE, TRUE), "/zz/y")
})

test_that("ctypes can declare functions of a system library but not call them", {
  ctypes <- py_stdlib("ctypes")
  expect_error(py_stdlib("ctypes", strict = TRUE), "ctypes")
  library <- py_getattr(ctypes, "CDLL")("somelib")
  fn <- py_getattr(library, "some_function")
  py_setattr(fn, "argtypes", py_list(list(py_getattr(ctypes, "c_int"))))
  expect_error(py_call(fn, 1L), "cannot call system libraries")
  declared <- py_getattr(ctypes, "CFUNCTYPE")(NULL)(py_tuple(list("abs", library)))
  expect_error(py_call(declared, list(1L)), "'abs'.*cannot call system libraries")
  on_windows <- .Platform$OS.type == "windows"
  expect_identical(py_hasattr(ctypes, "WINFUNCTYPE"), on_windows)
  skip_if_not(on_windows)
  kernel <- py_getattr(py_getattr(ctypes, "windll"), "kernel32")
  expect_identical(py_call(py_getattr(kernel, "GetStdHandle"), list(-10L)), -10L)
  expect_error(py_call(py_getattr(kernel, "GetLastError")), "cannot call system libraries")
})

test_that("exec exists by name but refuses to run", {
  exec <- py_getattr(py_stdlib("builtins"), "exec")
  expect_error(exec("x = 1"), "exec")
})

test_that("a TLS object without a server name is refused before the handshake", {
  ssl <- tryCatch(py_stdlib("ssl", strict = TRUE), error = function(e) NULL)
  skip_if(is.null(ssl), "built without OpenSSL")
  bio <- function() py_getattr(ssl, "MemoryBIO")()
  context <- py_getattr(ssl, "create_default_context")()
  nameless <- context$wrap_bio(bio(), bio())
  expect_error(nameless$do_handshake(), "check_hostname requires server_hostname")
  out <- bio()
  named <- context$wrap_bio(bio(), out, server_hostname = "example.org")
  expect_error(named$do_handshake(), class = "SSLWantReadError")
  expect_gt(length(out$read()), 0L)
})

test_that("a slice shows and compares its parts", {
  expect_identical(py_repr(py_slice(1L, 2L)), "slice(1, 2, None)")
  expect_true(py_eq(py_slice(1L, 2L), py_slice(1L, 2L)))
  expect_false(py_eq(py_slice(1L, 2L), py_slice(1L, 3L)))
})

test_that("functions of a module have a name when R keeps their source", {
  fn <- eval(parse(text = "function(x) x", keep.source = TRUE))
  module <- make_mod_env(identity = fn)
  expect_identical(py_getattr(module$identity, "__name__"), "identity")
})

test_that("the size of an open file does not depend on its name", {
  for (mode in c("w+b", "r+b", "rb", "ab", "wb")) {
    path <- tempfile()
    writeBin(as.raw(1:5), path)
    con <- file(path, mode)
    if (mode != "rb") writeBin(as.raw(1:3), con)
    flush(con)
    expected <- c(`w+b` = 3, `r+b` = 5, rb = 5, ab = 8, wb = 3)[[mode]]
    expect_identical(connection_size(con, reads = mode %in% c("w+b", "r+b", "rb")), expected, label = mode)
    close(con)
    unlink(path)
  }
})

test_that("an open file works after its name is gone", {
  skip_on_os("windows")
  path <- tempfile()
  store <- file_store(path, "w+")
  unlink(path)
  store$write(0, as.raw(1:4))
  expect_identical(store$size(), 4)
  store$write(6, as.raw(9L))
  expect_identical(store$read(0, 100), as.raw(c(1:4, 0, 0, 9)))
  store$truncate(2)
  expect_identical(store$read(0, 100), as.raw(1:2))
  store$close()
})

test_that("text converts to the nearest number without help from `long double`", {
  # `as.double()` rounds these wrongly: the first two on x86, the others where
  # `long double` has 64 bits.
  expect_identical(text_to_double("93.617089"), 93617089 / 1000000)
  expect_identical(text_to_double("86521690927e15"), 86521690927 * 1e15)
  expect_identical(sprintf("%a", text_to_double("1e300")), "0x1.7e43c8800759cp+996")
  expect_identical(text_to_double("-1.7976931348623157e308"), -.Machine$double.xmax)
  expect_identical(text_to_double("5e-324"), 2^-1074)
  expect_identical(text_to_double(c("1e999", "x", "", "1 ", NA)), c(Inf, NA, NA, NA, NA))
})

test_that("pdb can be imported and extended but refuses to debug", {
  pdb <- py_stdlib("pdb")
  debugger <- py_getattr(pdb, "Pdb")()
  expect_error(py_getattr(pdb, "set_trace")(), "browser()", fixed = TRUE)
  expect_error(py_getattr(debugger, "set_trace")(), "browser()", fixed = TRUE)
})

test_that("a class namespace with contents is refused", {
  type_class <- py_builtin("type")
  meta <- py_class("Meta", bases = list(type_class), dict = list(
    `__prepare__` = py_classmethod(function(cls, name, bases, ...) py_dict(a = 1L))
  ))
  expect_error(py_class("A", kwds = list(metaclass = meta)), "__prepare__", fixed = TRUE)
})
