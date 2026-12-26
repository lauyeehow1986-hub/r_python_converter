# Converts modules of CPython's standard library that are written in Python with
# pyport itself, to packages/pyrt/inst/pystd. Also writes the list of these modules,
# packages/pyrt/R/pystd-names.R.
# Dev-only: needs the CPython version that the comparison tests use, and an
# installed pyport. The output does not depend on the platform.
# Usage, from the repository root: Rscript tools/stdlib-modules.R <Lib folder> [module...]

modules <- c(
  "_ast", "_ast_unparse", "_pyrt_ast", "re._constants", "re._parser", "argparse", "asyncio", "asyncio.base_events", "asyncio.base_futures", "asyncio.base_tasks", "asyncio.constants",
  "asyncio.coroutines", "asyncio.events", "asyncio.exceptions", "asyncio.format_helpers", "asyncio.futures",
  "asyncio.graph", "asyncio.locks", "asyncio.log", "asyncio.mixins", "asyncio.protocols", "asyncio.queues",
  "asyncio.runners", "asyncio.selector_events", "asyncio.staggered", "asyncio.streams", "asyncio.subprocess",
  "asyncio.taskgroups", "asyncio.tasks", "asyncio.threads", "asyncio.timeouts", "asyncio.transports", "base64",
  "calendar", "cmd", "colorsys", "compression", "compression._common", "compression._common._streams", "concurrent",
  "concurrent.futures", "concurrent.futures._base", "concurrent.futures.thread", "configparser", "contextvars",
  "copyreg", "csv", "dbm", "dbm.dumb", "difflib", "email", "email._encoded_words", "email._header_value_parser",
  "email._parseaddr", "email._policybase", "email.base64mime", "email.charset", "email.contentmanager",
  "email.encoders", "email.errors", "email.feedparser", "email.generator", "email.header", "email.headerregistry",
  "email.iterators", "email.message", "email.mime", "email.mime.application", "email.mime.audio", "email.mime.base",
  "email.mime.image", "email.mime.message", "email.mime.multipart", "email.mime.nonmultipart", "email.mime.text",
  "email.parser", "email.policy", "email.quoprimime", "email.utils", "filecmp", "fileinput", "fnmatch", "getopt",
  "getpass", "glob", "graphlib", "gzip", "hmac", "html", "html.entities", "html.parser", "http", "http.client",
  "http.cookiejar", "http.cookies", "http.server", "inspect", "ipaddress", "linecache", "mimetypes", "netrc",
  "optparse", "pickle", "pkgutil", "plistlib", "pprint", "queue", "quopri", "reprlib", "sched", "secrets",
  "selectors", "shelve", "shutil", "signal", "smtplib", "socket", "socketserver", "ssl", "stat", "statistics",
  "subprocess", "tarfile", "tempfile", "threading", "timeit", "token", "tokenize", "tomllib", "tomllib._parser",
  "tomllib._re", "tomllib._types", "unittest", "unittest._log", "unittest.async_case", "unittest.case",
  "unittest.loader", "unittest.main", "unittest.result", "unittest.runner", "unittest.signals", "unittest.suite",
  "unittest.util", "urllib.error", "urllib.request", "urllib.response", "uuid", "wave", "weakref", "xml", "xml.dom",
  "xml.dom.NodeFilter", "xml.dom.domreg", "xml.dom.expatbuilder", "xml.dom.minicompat", "xml.dom.minidom",
  "xml.dom.pulldom", "xml.dom.xmlbuilder", "xml.etree", "xml.etree.ElementInclude", "xml.etree.ElementPath",
  "xml.etree.ElementTree", "xml.parsers", "xml.parsers.expat", "xml.sax", "xml.sax._exceptions",
  "xml.sax.expatreader", "xml.sax.handler", "xml.sax.saxutils", "xml.sax.xmlreader", "xmlrpc", "xmlrpc.client",
  "zipfile", "zipfile._path", "zipfile._path.glob", "zoneinfo", "zoneinfo._common", "zoneinfo._tzpath",
  "zoneinfo._zoneinfo", "_colorize", "_compat_pickle", "_contextvars", "_markupbase", "_pyrt_ctypes", "_pyrt_pdb",
  "_pyrt_dispatch", "_pyrt_exit_stack", "_pyrt_heapq", "_pyrt_json", "_pyrt_pathlib", "_pyrt_random",
  "_pyrt_resources", "_pyrt_string", "_pyrt_traceback", "_pyrt_urlsplit", "_weakrefset"
)

args <- commandArgs(trailingOnly = TRUE)
lib <- args[[1L]]
if (length(args) > 1L) modules <- args[-1L]

# Helpers for the files in stdlib-parts and stdlib-patches.

# The lines of a top-level definition with its decorators.
take_definition <- function(source, name) {
  first <- grep(sprintf("^(def|class) %s\\b|^%s = ", name, name), source, perl = TRUE)
  stopifnot(length(first) == 1L)
  later <- grep("^[^ #)]", source)
  last <- c(later[later > first], length(source) + 1L)[[1L]] - 1L
  while (startsWith(source[[first - 1L]], "@")) first <- first - 1L
  paste(source[first:last], collapse = "\n")
}

replace_once <- function(text, old, new) {
  stopifnot(lengths(regmatches(text, gregexpr(old, text, fixed = TRUE))) == 1L)
  sub(old, new, text, fixed = TRUE)
}

# Replaces the text from `start` up to `end`.
replace_between <- function(text, start, end, new = "") {
  from <- regexpr(start, text, fixed = TRUE)
  to <- regexpr(end, substring(text, from), fixed = TRUE) + from - 1L
  stopifnot(from > 0L, to > from)
  paste0(substr(text, 1L, from - 1L), new, substring(text, to))
}

convert_module <- function(name) {
  path <- file.path(lib, gsub(".", "/", name, fixed = TRUE))
  is_package <- dir.exists(path)
  path <- if (is_package) file.path(path, "__init__.py") else paste0(path, ".py")
  # Parts of a module whose other parts are written in R.
  part <- file.path("tools", "stdlib-parts", paste0(name, ".R"))
  source <- if (file.exists(part)) {
    source(part, local = TRUE)$value(lib)
  } else {
    paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  }
  # What this folder has instead of a part of the module that cannot be converted.
  patch <- file.path("tools", "stdlib-patches", paste0(name, ".R"))
  if (file.exists(patch)) source <- source(patch, local = TRUE)$value(source)
  tree <- pyport:::absolute_imports(pyport::parse_python(source), name, is_package)
  code <- pyport:::transpile_module(tree, module_name = paste0("Lib/", gsub(".", "/", name, fixed = TRUE), ".py"))
  for (d in attr(code, "diagnostics")) message(name, ": ", d$message)
  code <- pyport:::wrap_module(as.character(code), name)
  first <- which(startsWith(code, "pyrt::py_module("))
  stopifnot(length(first) == 1L, code[[length(code)]] == "})")
  code[[first]] <- "{"
  code[[length(code)]] <- "}"
  code <- gsub("pyrt::", "", code, fixed = TRUE)
  code <- c(
    "# Generated by tools/stdlib-modules.R from the source of CPython. Do not edit.",
    "# Copyright (c) 2001 Python Software Foundation; All Rights Reserved.",
    "# See inst/COPYRIGHTS.", code
  )
  con <- file(file.path("packages/pyrt/inst/pystd", paste0(name, ".R")), "wb")
  on.exit(close(con))
  writeLines(code, con, useBytes = TRUE)
}

for (name in modules) {
  tryCatch(convert_module(name), error = function(e) message("FAILED ", name, ": ", conditionMessage(e)))
}

names <- sub("[.]R$", "", list.files("packages/pyrt/inst/pystd", "[.]R$", all.files = TRUE))
names <- encodeString(sort(names, method = "radix"), quote = "\"")
con <- file("packages/pyrt/R/pystd-names.R", "wb")
writeLines(c(
  "# Generated by tools/stdlib-modules.R. Do not edit.",
  "# The modules in `inst/pystd`.",
  "for (name in c(", paste0("  ", names, c(rep(",", length(names) - 1L), "")), ")) py_module(converted_stdlib, name)", "rm(name)"
), con)
close(con)
