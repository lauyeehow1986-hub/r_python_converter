# The default search path of CPython's own builds, and the time zones of R in
# place of those of the `tzdata` package.
function(source) {
  source <- replace_once(source, "import sysconfig\n", "")
  source <- replace_once(
    source, "sysconfig.get_config_var(\"TZPATH\")",
    "\"\" if os.name == \"nt\" else \"/usr/share/zoneinfo:/usr/lib/zoneinfo:/usr/share/lib/zoneinfo:/etc/zoneinfo\""
  )
  source <- replace_once(source, "    from importlib import resources\n", "    from ._common import _r_zones\n")
  source <- replace_between(
    source, "    # Start with loading from the tzdata package", "    def valid_key(fpath):", ""
  )
  replace_once(source, "for tz_root in TZPATH:", "for tz_root in (*TZPATH, _r_zones()):")
}
