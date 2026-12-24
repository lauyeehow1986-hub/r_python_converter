# The functions of `importlib.resources`. This code is not from CPython, whose
# version works with the loaders of its import system.
function(lib) {
  '
import importlib
import os
from contextlib import contextmanager
from pathlib import PurePath


class DataPath(PurePath):
    """Path of a file or folder with data of a package"""

    def exists(self):
        return os.path.exists(self)

    def is_file(self):
        return os.path.isfile(self)

    def is_dir(self):
        return os.path.isdir(self)

    def iterdir(self):
        for name in os.listdir(self):
            yield self.joinpath(name)

    def open(self, mode="r", buffering=-1, encoding=None, errors=None, newline=None):
        return open(self, mode, buffering, encoding, errors, newline)

    def read_bytes(self):
        with self.open("rb") as f:
            return f.read()

    def read_text(self, encoding=None, errors=None, newline=None):
        with self.open("r", -1, encoding, errors, newline) as f:
            return f.read()


def files(anchor=None):
    if anchor is None:
        raise NotImplementedError("pyrt does not support files() without the name of a package")
    module = importlib.import_module(anchor) if isinstance(anchor, str) else anchor
    paths = list(getattr(module, "__path__", None) or ())
    folder = paths[0] if paths else os.path.dirname(getattr(module, "__file__", None) or "")
    if not folder:
        raise FileNotFoundError(f"no data files for {module.__name__!r}")
    return DataPath(folder)


@contextmanager
def as_file(path):
    yield path


def path(anchor, *path_names):
    return as_file(files(anchor).joinpath(*path_names))


def open_binary(anchor, *path_names):
    return files(anchor).joinpath(*path_names).open("rb")


def open_text(anchor, *path_names, encoding="utf-8", errors="strict"):
    return files(anchor).joinpath(*path_names).open("r", encoding=encoding, errors=errors)


def read_binary(anchor, *path_names):
    return files(anchor).joinpath(*path_names).read_bytes()


def read_text(anchor, *path_names, encoding="utf-8", errors="strict"):
    return files(anchor).joinpath(*path_names).read_text(encoding=encoding, errors=errors)


def is_resource(anchor, *path_names):
    return files(anchor).joinpath(*path_names).is_file()
'
}
