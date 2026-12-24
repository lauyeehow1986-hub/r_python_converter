# pyport 0.2.0

## Breaking changes

* Generated packages need `pyrt` 0.2.0 or later.
* Each module of a package has its own namespace. When two modules define the same name, the package exports the first; use `module$name` for the other.

## Fixes

* Calls follow Python's argument rules: missing, unexpected and repeated arguments raise a `TypeError`.
* `try`/`except`/`finally` and `with` blocks work with `return`, `break`, `continue` and `yield` inside them.
* Reading a variable that is not set raises `NameError` or `UnboundLocalError` instead of finding an R object of the same name.
* Functions can reassign global variables in an installed package. This used to fail with "cannot change value of locked binding".
* Exported global variables show the current value after a function reassigns them.
* A keyword that abbreviates a parameter name reaches `**kwargs` instead of that parameter.
* Classes with a custom metaclass no longer get a `PYPORT_METACLASS` warning, because `pyrt` 0.2.0 supports them.
* Modules of one package can import each other, under any name and in any file order.
* `try: import x` / `except ImportError:` runs the fallback when `x` is not supported.

## New diagnostics

* `PYPORT_UNSUPPORTED_IMPORT` for a module that `pyrt` does not implement.
* `PYPORT_UNKNOWN_NAME` for a name that is not defined anywhere.
* `PYPORT_NAME_COLLISION` for modules that define the same name, of which only one can be exported.

# pyport 0.1.1

## Breaking changes

* `convert()` and `check_python_license()` now stop with a `pyport_license_error` when a license is missing or not recognized. Previously both cases were treated as MIT. `convert()` gains a `license` argument for sources that you own or whose license you have confirmed; it cannot override a license that the source declares.
* `convert()` no longer deletes a non-empty `dest` directory that it did not generate, or one that contains `source`. When it replaces an earlier conversion, it keeps files it does not generate, such as `.git`.

## Fixes

* License versions are no longer widened: `GPL-2.0-only` maps to `GPL-2` instead of `GPL (>= 2)`, and likewise for `LGPL`, `AGPL` and `Apache-2.0`.
* Licenses are also read from trove classifiers, `License-Expression`, wheel `METADATA`, `setup.py`, `SPDX-License-Identifier` comments in single files, and upstream license files. Source-available licenses such as SSPL and BUSL are refused.
* Generated packages keep the upstream copyright year and holder where these can be read, and include the upstream license and notice files in `inst/upstream-license/`.
* `convert()` now documents, and says once per session, that it runs the top-level code of the package it converts.
* Compiled routines are registered with `R_forceSymbols()`, to address the `forceSymbols` NOTE in the CRAN checks.

* `convert()` stops when the declared license and the license text disagree, such as `MIT` metadata next to a GPL text, unless `license` names one of the two.
* `convert()` leaves an earlier conversion in `dest` untouched when a required license text is missing.
* Package metadata is read only from the metadata tables of `pyproject.toml` and `setup.cfg`, not from same-named keys of other tools.

# pyport 0.1.0

* Initial CRAN release of `pyport`: converts Python packages (`.py`, source directories, `.tar.gz` sdists, `.whl` wheels) into standalone, native R packages (`.tar.gz` source tarballs and `.zip`/`.tgz` binaries) that run without Python or `reticulate`.
* Offline Python parser (`parse_python`, `parse_python_file`, `ast_dump`) powered by `treesitter` and a vendored `tree-sitter-python` v0.23.6 C grammar (ABI 14).
* Lexical scope analyzer (`analyze_python`), escape analyzer (`analyze_escape`), and R code transpiler (`transpile_python`, `eval_python`) with fast-path `range()` loop lowering.
* Standalone R package generator (`convert`, `build_r_package`), license auditor (`check_python_license`), and `pytest`/`unittest` -> `testthat` test suite translator (`convert_pytest_code`).
* Native C/C++/Cython (`cpython_shim_header`, `transpile_c_extension` supporting `<Python.h>`, `PyMethodDef`, `PyArg_ParseTuple`, and Cython `cdef`/`cpdef`) and Rust `PyO3` -> `extendr` (`transpile_pyo3_rust` supporting `#[pyfunction]`, `#[pyclass]`, `#[pymethods]`) bridges.
