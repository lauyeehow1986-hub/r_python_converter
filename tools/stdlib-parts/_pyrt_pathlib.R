# The classes of `pathlib` that read the file system. The pure paths are written in R.
function(lib) {
  source <- readLines(file.path(lib, "pathlib", "__init__.py"), encoding = "UTF-8")
  helpers <- readLines(file.path(lib, "pathlib", "_os.py"), encoding = "UTF-8")

  path <- take_definition(source, "Path")
  # What this class uses of the inner state of pure paths in CPython.
  path <- replace_once(path, "    __slots__ = ('_info',)\n", "
    def _from_parsed_string(self, path_str):
        return self.with_segments(path_str)

    def _from_parsed_parts(self, drv, root, tail):
        return self.with_segments(drv + root + self.parser.sep.join(tail))

    @property
    def _tail(self):
        return list(self.parts[1:] if self.anchor else self.parts)
")
  path <- replace_once(path, "        path._str = path_str\n", "")
  path <- replace_once(path, "        path._str = cwd  # getcwd() returns a normalized path\n", "")
  path <- replace_between(
    path, "            drv, root, tail = self._parse_path(homedir)", "\n        return self\n",
    "            return self.with_segments(homedir, *self._tail[1:])\n"
  )
  path <- replace_between(
    path, "        from urllib.request import pathname2url", "\n    @classmethod\n    def from_uri",
    "        return super().as_uri()\n"
  )
  # `CopyFile2()` of Windows also copies the times and the attributes.
  path <- replace_between(
    path, "        with magic_open(source, 'rb')", "    if os.name == 'nt':",
    "        shutil.copyfile(source, self)
        if preserve_metadata or os.name == 'nt':
            copy_info(source.info, self)

"
  )
  path <- gsub("sys\\.audit\\([^\n]*\\)\n", "pass\n", path)
  pattern <- paste(source[grep("    def _parse_pattern", source) + seq(0L, 22L)], collapse = "\n")
  stopifnot(endsWith(pattern, "return parts"))

  paste(c(
    "import io\nimport operator\nimport os\nimport posixpath\nimport shutil",
    "from errno import EINVAL, ENODATA, ENOTSUP, EOPNOTSUPP, EPERM, EACCES, EXDEV",
    "from glob import _StringGlobber, _no_recurse_symlinks",
    "from pathlib import PurePath, PurePosixPath, PureWindowsPath, UnsupportedOperation",
    "from stat import S_IMODE, S_ISDIR, S_ISREG, S_ISSOCK, S_ISBLK, S_ISCHR, S_ISFIFO, S_ISLNK",
    "try:\n    import pwd\nexcept ImportError:\n    pwd = None",
    "try:\n    import grp\nexcept ImportError:\n    grp = None",
    vapply(
      c("ensure_distinct_paths", "ensure_different_files", "copy_info", "_PathInfoBase", "_WindowsPathInfo", "_PosixPathInfo",
        "PathInfo", "DirEntryInfo"),
      function(name) take_definition(helpers, name), character(1)
    ),
    sub("\n+$", "", path), paste0("    @classmethod\n", pattern),
    take_definition(source, "PosixPath"), take_definition(source, "WindowsPath")
  ), collapse = "\n\n")
}
