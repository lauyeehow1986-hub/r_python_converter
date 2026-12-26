# pyport 0.4.0

## Breaking changes

* Generated packages need `pyrt` 0.4.0 or later.
* `async` functions return coroutines instead of running straight through.

## New features

* C extension modules written with the Python C API are converted together with the package, when they define functions only. `convert()` compiles them and checks that they load. Types written in C, and calls that the bridge does not have, are refused with the diagnostic `PYPORT_NATIVE_UNSUPPORTED`. `PYPORT_NATIVE_NOT_CHECKED` marks code that could not be compiled.
* Rust extension modules written with PyO3 are converted when they define functions of simple types.
* `async` and `await`, asynchronous generators and comprehensions.
* Type parameters, as in `def f[T](x)` and `class C[T]`, and `type` statements.
* `locals()` in functions, and `vars()` and `dir()` without arguments.
* `exec()` of constant text in the code of a module is translated together with the module.
* Functions know their line in the Python file, in packages that read `co_firstlineno`.

## Fixes

* Strings can hold the NUL character, so the diagnostic `PYPORT_NUL_IN_STR` is gone.
* `with a if b else c as d:` and `with lambda: x as d:` are read correctly.
* Star imports take the names of modules with a dot, such as `from os.path import *`.
* f-strings keep the spaces in `{x = }`, and their format specifications can have escapes.

# pyport 0.3.0

## Breaking changes

* Generated packages need `pyrt` 0.3.0 or later.

## New features

* Generated code is faster, because it leaves out checks for variables that are always set and for literals.
* `except*`, `yield` inside expressions and lambdas, and annotations that code reads at run time.
* Classes and modules keep their docstrings in `__doc__`, as functions already did.

## Fixes

* Help pages of generated packages break long usage lines, which gave a note in `R CMD check --as-cran`.
* Calls of unsupported built-in functions, such as `exec()`, raise an error that names them.

# pyport 0.2.0

## Breaking changes

* Generated packages need `pyrt` 0.2.0 or later.
* Each module of a package has its own namespace. When two modules define the same name, the package exports the first; use `module$name` for the other.

## New features

* `convert()` gains `dependencies`, which names the converted R packages that a package imports.
* Data files of a Python package are copied to `inst/python`, where `__file__`, `open()`, `importlib.resources` and `pkgutil.get_data()` find them. Programs and compiled files are left out.
* A module that cannot be imported, for example because it needs another system, no longer stops the conversion. The package is generated without its exports.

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
* Importing something that `pyrt` does not support no longer stops the conversion. The error comes when the code uses it.
* Python modules run each time the generated package is loaded, not once when it is installed. Installed packages used to keep the paths, times and environment variables of the installation, and `isinstance()` could be wrong for standard library classes.
* Python names that are reserved words in R, such as `function` and `next`, can be used as variables and parameters.
* Float literals keep their exact value on every platform. R misreads a few numbers, and many on Macs with Apple Silicon, so generated code converts those with `float()`.
* String literals that end a line with an escaped backslash keep it.
* Short Apache and MPL notices are recognized as license texts.
* Generated packages declare the variables of generator expressions, which `R CMD check` used to report as undefined.
* Help pages of names that differ only in case, such as `Repr` and `repr`, no longer overwrite each other on Windows and macOS.
* Large sources convert several times faster.

## New diagnostics

* `PYPORT_UNSUPPORTED_IMPORT` for a module that `pyrt` does not implement.
* `PYPORT_RESERVED_NAME` for a module that defines a name that R uses for its own syntax, such as `function`.
* `PYPORT_UNKNOWN_NAME` for a name that is not defined anywhere.
* `PYPORT_NAME_COLLISION` for modules that define the same name, of which only one can be exported.
* `PYPORT_MODULE_NOT_LOADED` for a module that cannot be imported, with the reason.
* `PYPORT_FILE_SKIPPED` for a file that is left out of the package.
* `PYPORT_NUL_IN_STR` for text with a NUL character, which R cannot hold. The character used to be dropped without a message.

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
