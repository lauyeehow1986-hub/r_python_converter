# `platform`, `sysconfig` and `importlib`. They describe this computer, and an
# interpreter (`pyrt`, see `sys_constants()`) that has no compiled modules.

# The names Python uses for what `Sys.info()` reports.
platform_facts <- function(info = Sys.info(), os_version = utils::osVersion) {
  info <- as.list(info)
  if (is.null(os_version)) os_version <- ""
  out <- list(
    system = info$sysname, node = info$nodename, release = info$release, version = info$version,
    machine = info$machine, mac_version = ""
  )
  if (out$system == "Windows") {
    build <- as.integer(sub("^build ([0-9]+).*$", "\\1", info$version))
    server <- "^Windows Server ([0-9]+).*$"
    out$release <- if (grepl(server, os_version)) {
      paste0(sub(server, "\\1", os_version), "Server")
    } else if (build >= 22000L) "11" else "10"
    out$version <- paste0("10.0.", build)
    out$machine <- switch(info$machine, `x86-64` = , x86_64 = "AMD64", aarch64 = , arm64 = "ARM64", info$machine)
  } else if (out$system == "Darwin") {
    out$mac_version <- sub("^.*?([0-9]+(\\.[0-9]+)*).*$", "\\1", os_version)
  }
  out
}

platform_tag <- function(facts) {
  switch(facts$system,
    Windows = paste0("win-", tolower(facts$machine)),
    Darwin = paste("macosx", sub("^([0-9]+\\.[0-9]+).*$", "\\1", facts$mac_version), facts$machine, sep = "-"),
    paste(tolower(facts$system), facts$machine, sep = "-")
  )
}

python_version_parts <- c("3", "12", "0")

build_platform_module <- function() {
  facts <- platform_facts()
  fields <- c("system", "node", "release", "version", "machine")
  uname <- do.call(make_namedtuple("uname_result", fields), facts[fields])
  get <- function(field) {
    force(field)
    function() facts[[field]]
  }
  is_mac <- facts$system == "Darwin"
  refused <- function(name) unsupported_name(paste0("'platform.", name, "'"))
  make_mod_env(
    system = get("system"), node = get("node"), release = get("release"), version = get("version"),
    machine = get("machine"), uname = function() uname,
    mac_ver = function(release = "", versioninfo = py_tuple(list("", "", "")), machine = "") {
      if (is_mac) py_tuple(list(facts$mac_version, versioninfo, facts$machine)) else py_tuple(list(release, versioninfo, machine))
    },
    python_version = function() paste(python_version_parts, collapse = "."),
    python_version_tuple = function() py_tuple(as.list(python_version_parts)),
    python_implementation = function() "pyrt",
    python_compiler = refused("python_compiler"), python_build = refused("python_build"),
    platform = refused("platform"), processor = refused("processor"), architecture = refused("architecture"),
    libc_ver = refused("libc_ver"), win32_ver = refused("win32_ver"),
    freedesktop_os_release = refused("freedesktop_os_release"), ios_ver = refused("ios_ver"),
    android_ver = refused("android_ver")
  )
}

build_sysconfig_module <- function() {
  short <- paste(python_version_parts[1:2], collapse = ".")
  # As in Python, a name that this interpreter does not define gives `None`.
  variables <- list(
    py_version = paste(python_version_parts, collapse = "."), py_version_short = short,
    py_version_nodot = paste(python_version_parts[1:2], collapse = ""), Py_DEBUG = 0L, Py_GIL_DISABLED = 0L
  )
  get <- function(name) variables[[data_of(name)]]
  refused <- function(name) unsupported_name(paste0("'sysconfig.", name, "'"))
  make_mod_env(
    get_config_var = get,
    get_config_vars = function(...) {
      if (...length() > 0L) return(py_list(lapply(list(...), get)))
      out <- py_dict()
      for (name in names(variables)) out$set(name, variables[[name]])
      out
    },
    get_platform = function() platform_tag(platform_facts()),
    get_python_version = function() short,
    is_python_build = function(...) FALSE,
    get_path = refused("get_path"), get_paths = refused("get_paths"),
    get_makefile_filename = refused("get_makefile_filename"), get_config_h_filename = refused("get_config_h_filename")
  )
}

module_spec_class <- function() {
  if (is.null(stdlib_cache$.module_spec)) {
    stdlib_cache$.module_spec <- py_class("ModuleSpec", list(), list(
      `__module__` = "importlib.machinery",
      `__init__` = function(self, name, loader, origin = NULL, loader_state = NULL, is_package = NULL) {
        py_setattr(self, "name", name)
        py_setattr(self, "loader", loader)
        py_setattr(self, "origin", origin)
        py_setattr(self, "loader_state", loader_state)
        py_setattr(self, "submodule_search_locations", if (py_bool(is_package)) py_list())
        py_none()
      },
      parent = py_property(function(self) {
        name <- py_getattr(self, "name")
        if (!is.null(py_getattr(self, "submodule_search_locations"))) return(name)
        if (grepl(".", name, fixed = TRUE)) sub("[.][^.]*$", "", name) else ""
      })
    ))
  }
  stdlib_cache$.module_spec
}

spec_from_loader <- function(name, loader, origin = NULL, is_package = NULL) {
  if (is.null(is_package)) {
    asks <- py_getattr(loader, "is_package", missing_sentinel_import)
    if (!identical(asks, missing_sentinel_import)) is_package <- asks(name)
  }
  module_spec_class()(name, loader, origin = origin, is_package = is_package)
}

build_importlib_module <- function() {
  refused <- function(name) unsupported_name(paste0("'importlib.", name, "'"))
  machinery <- make_mod_env(
    SOURCE_SUFFIXES = py_list(list(".py")), BYTECODE_SUFFIXES = py_list(list(".pyc")),
    EXTENSION_SUFFIXES = py_list(list()),
    all_suffixes = function() py_list(list(".py", ".pyc")),
    FileFinder = unsupported_type("importlib.machinery.FileFinder"),
    SourceFileLoader = unsupported_type("importlib.machinery.SourceFileLoader"),
    SourcelessFileLoader = unsupported_type("importlib.machinery.SourcelessFileLoader"),
    ExtensionFileLoader = unsupported_type("importlib.machinery.ExtensionFileLoader"),
    PathFinder = unsupported_type("importlib.machinery.PathFinder"),
    ModuleSpec = module_spec_class()
  )
  # Files and data of installed Python packages do not exist here.
  part <- function(module, names, works = list()) {
    items <- lapply(names, function(name) refused(paste0(module, ".", name)))
    env <- do.call(make_mod_env, c(stats::setNames(items, names), works))
    assign("__name__", paste0("importlib.", module), envir = env)
    env
  }
  assign("__name__", "importlib.machinery", envir = machinery)
  make_mod_env(
    machinery = machinery,
    util = part("util", c(
      "find_spec", "module_from_spec", "spec_from_file_location", "cache_from_source", "source_from_cache",
      "MAGIC_NUMBER"
    ), list(spec_from_loader = spec_from_loader)),
    resources = add_converted_part(part("resources", character()), "_pyrt_resources", c(
      "files", "as_file", "path", "read_text", "read_binary", "open_text", "open_binary", "is_resource"
    )),
    metadata = part("metadata", c("version", "metadata", "distribution", "distributions", "entry_points", "files")),
    import_module = dynamic_import, reload = refused("reload"),
    invalidate_caches = function() py_none()
  )
}
