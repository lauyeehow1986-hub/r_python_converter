"""Records what the C extensions of the native fixture do under CPython.

Builds `packages/pyport/tests/testthat/fixtures/native/nativeext` with a C
compiler, runs its checks, and saves the text that they return. Usage:

    python -I tools/native_semantics.py [path of gcc]
"""
import importlib
import pathlib
import shutil
import subprocess
import sys
import sysconfig
import tempfile

ROOT = pathlib.Path(__file__).resolve().parent.parent
FIXTURE = ROOT / "packages/pyport/tests/testthat/fixtures/native"
EXTENSIONS = {"_core": ["core.c", "helpers.c"], "_text": ["text.c"], "_counter": ["counter.c"]}


def main():
    compiler = sys.argv[1] if len(sys.argv) > 1 else "cc"
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as folder:
        package = pathlib.Path(folder) / "nativeext"
        shutil.copytree(FIXTURE / "nativeext/nativeext", package)
        base = pathlib.Path(sys.base_prefix)
        for name, files in EXTENSIONS.items():
            target = package / (name + sysconfig.get_config_var("EXT_SUFFIX"))
            sources = [str(FIXTURE / "nativeext/src" / file) for file in files]
            command = [compiler, "-shared", "-O1", "-Wall", "-I" + sysconfig.get_path("include"), *sources, "-o", str(target)]
            if sys.platform == "win32":
                command.append(str(base / "libs" / f"python{sys.version_info[0]}{sys.version_info[1]}.lib"))
            else:
                command.insert(1, "-fPIC")
            subprocess.run(command, check=True)
        sys.path.insert(0, folder)
        text = importlib.import_module("nativeext.checks").results()
    (FIXTURE / "expected.txt").write_text(text + "\n", encoding="utf-8", newline="\n")


main()
