# CPython falls back to the `tzdata` package. R brings the same data with it on
# the systems that have none.
function(source) {
  source <- replace_once(source, "import struct\n", "import os\nimport struct\n\n\ndef _r_zones():
    share = os.environ.get(\"R_SHARE_DIR\") or os.path.join(os.environ.get(\"R_HOME\", \"\"), \"share\")
    return os.path.join(share, \"zoneinfo\")\n")
  replace_between(
    source, "    from importlib import resources\n", "    except (ImportError, FileNotFoundError,",
    "    path = os.path.join(_r_zones(), *key.split(\"/\"))
    try:
        if os.path.isdir(path):
            raise IsADirectoryError
        return open(path, \"rb\")
"
  )
}
