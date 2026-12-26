# Only `dbm.dumb` is written in Python. The others are compiled.
function(source) {
  source <- replace_once(source, "_names = ['dbm.sqlite3', 'dbm.gnu', 'dbm.ndbm', 'dbm.dumb']", "_names = ['dbm.dumb']")
  source <- replace_between(source, "try:\n    from dbm import ndbm", "def open(", "ndbm = None\n\n\n")
  sub("if __name__ == \"__main__\":.*$", "", source)
}
