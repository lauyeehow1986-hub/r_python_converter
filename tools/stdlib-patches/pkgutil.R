# Packages here have no loaders: their data files are in a folder of the R package.
function(source) {
  start <- regexpr("    spec = importlib.util.find_spec(package)\n    if spec is None:\n        return None\n    loader = spec.loader", source, fixed = TRUE)
  end <- regexpr("    # Modify the resource name to be compatible with the loader.get_data", source, fixed = TRUE)
  last <- "    return loader.get_data(resource_name)\n"
  stopifnot(start > 0L, end > start, grepl(last, source, fixed = TRUE))
  source <- paste0(
    substr(source, 1L, start - 1L),
    "    mod = importlib.import_module(package)\n",
    "    if not getattr(mod, '__file__', None):\n        return None\n\n",
    substring(source, end)
  )
  sub(last, "    with open(resource_name, 'rb') as file:\n        return file.read()\n", source, fixed = TRUE)
}
