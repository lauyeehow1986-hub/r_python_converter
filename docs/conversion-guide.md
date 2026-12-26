# Python-to-R Conversion Guide: Capabilities, Limitations & Best Practices

This guide describes what to expect from [`pyport`](../packages/pyport) and [`pyrt`](../packages/pyrt) for converting Python packages into standalone, native R packages without Python runtime dependencies.

---

## 1. Summary: What to Expect

**`pyport` is experimental. Small, self-contained, pure-Python code often converts; most real packages need manual work.** Measured in December 2026 on Windows with R 4.5.2:

| Check | Result |
|:---|:---|
| 78 short snippets covering everyday Python on 0.1.0, compared with CPython 3.14.7 | 36 gave the same result, 21 gave a **different result without an error**, 21 raised an error |
| 117 short snippets on 0.2.0: the 78 above and 39 added while fixing them | 115 gave the same result, 1 raised an error (recursion 900 levels deep), 1 differed only in the wording of an error message |
| 112 more snippets, written after 0.2.0 and first run on it | On 0.2.0, 74 gave the same result, 14 gave a **different result without an error**, 24 raised an error. On 0.4.0: 111, 0 and 1 (`exec()`) |
| 81 more snippets, written after 0.3.0 and first run on it | On 0.3.0, 39 gave the same result, 9 gave a **different result without an error**, 33 raised an error. On 0.4.0, after fixing what they showed: 79, 0 and 2 (`exec()` and `sqlite3`) |
| Speed of nine small benchmarks on 0.4.0 | CPython is about 50 to 850 times faster |
| 37 real sources passed to `convert()`: 22 standard library modules and 15 packages that `pip` includes | All 37 converted on 0.4.0, 0.3.0 and 0.2.0, 4 on 0.1.0. `requests` needs its dependencies converted first. On 0.3.0, all 37 passed `R CMD check --as-cran` with no notes |
| Calls to the 22 converted modules, compared with CPython | 21 modules gave the same result for all 94 calls; `statistics` for 10 of 11 (1 differed in the last digit) |
| Calls to 11 of the 15 converted packages, compared with CPython | `tomli`, `tomli_w`, `resolvelib`, `platformdirs`, `msgpack`, `distro`, `idna` and `packaging` gave the same results. `requests` and `urllib3` did so with a local HTTPS server, except for no `zstd` compression. `distlib` differed only where it uses `importlib.util.cache_from_source()`, which is not supported |
| 39 more packages from PyPI, each with a short program, compared with CPython on 0.4.0 | 34 gave the same result, including `click`, `lark`, `h11`, `jsonpatch`, `markdown-it-py`, `sortedcontainers` and `tenacity`. Five failed with an error: `attrs`, `outcome`, `pycparser`, `pyparsing` and `typing_extensions`. See [Test Suites](tested-packages.md) |

0.4.0 was developed against these snippets and sources, so expect other code to do worse. The newer snippets show how much: before any fix for them, one in eight or nine silently gave a wrong result. "Converted" means that the package installs and loads, not that all of it works: functions that need something `pyrt` does not support, such as `sqlite3`, `exec()` of generated code or calling system libraries through `ctypes`, raise an error when called. Always compare a converted package with the original Python on your own inputs before you rely on it.

### Before you convert

- **Only convert code you trust.** `convert()` runs the package's top-level code in your R session, and compiles and loads its C code, with your permissions.
- **A license is required.** `convert()` stops if the upstream license is missing, not recognized, or forbids derivative works. If you own the code or have confirmed its license, pass it explicitly, e.g. `license = "MIT"`.
- **The output directory** must be new, empty, or a package that `convert()` generated earlier.

### Converting a package

```r
library(pyport)

# Convert Python package directory, tarball, or wheel into standalone R package
res <- pyport::convert("path/to/python_package", "path/to/output_r_pkg", pkg_name = "mypkg")

# Load and use immediately
pkgload::load_all(res$path)
```

`convert()` then:
1. **Parses Python 3 syntax** using an embedded Tree-Sitter grammar with zero Python installation or virtualenv requirements.
2. **Transpiles Python ASTs** into R code backed by the `pyrt` runtime.
3. **Generates the package files**: `DESCRIPTION`, `NAMESPACE`, and `LICENSE` (including BSD `ORGANIZATION` stubs).
4. **Generates `.Rd` help pages** for all exported functions and classes.
5. **Transpiles `pytest` and `unittest` suites** directly into native `testthat` tests.

---

## 2. Supported Features

`pyport` and `pyrt` implement the following, in part. Unsupported cases may raise an error or, as measured above, give a different result:

| Domain | Supported Capabilities | How It Works Under the Hood |
|:---|:---|:---|
| **Mathematical & Statistical Algorithms** | Numerical models, differential equations, optimization, signal filtering, statistical tests, loss functions, regression | Pure-Python mathematical operations map directly to R primitives and `pyrt` numerical helpers. |
| **Object-Oriented Programming (OOP)** | Classes, methods, C3 linearization (MRO), multiple inheritance, `@property`, `@staticmethod`, `@classmethod`, `super()` | `pyrt::py_class` constructs callable R environments with reference semantics, property getters/setters, and class-level MRO dispatch. |
| **Containers & Slicing** | 0-based indexing, negative indices (`[-1]`), step slicing (`[::2]`), `list`, `dict`, `set`, `tuple` | `pyrt` reference-semantics containers (`py_list`, `py_dict`, `py_set`, `py_tuple`) mutate in place across aliases without copy-on-write overhead. |
| **Python Standard Library** | `math`, `random` (MT19937 + SHA-512), `itertools`, `functools`, `operator`, `collections`, `re`, `json`, `datetime` (with time zones), `heapq`, `bisect`, `statistics`, `inspect`, `pathlib`, `string`, `struct`, `io` and `open()`, `decimal`, `fractions`, `shlex`, `codecs`, `csv`, `argparse`, `configparser`, `zipfile`, `tarfile`, `hashlib`, `socket`, `ssl`, `http.client`, `urllib`, `asyncio`, `threading`, `subprocess`, `email`, `xml`, `pickle`, `unittest`, `os.path`, `sys` and others (see `?pyrt::py_stdlib`) | Built natively into `pyrt::py_stdlib()`, running entirely inside R. |
| **NumPy Array Operations** | Array broadcasting, matrix multiplication (`@`), `.T` transpose, axis reductions (`mean`, `sum`, `std`, `var`), `.reshape()`, `.flatten()`, `dot()` | `pyrt_ndarray` wraps R numeric matrices and multidimensional arrays with 0-based indexing and vectorized arithmetic. |
| **Scikit-Learn Architecture** | Estimator mixins (`BaseEstimator`, `ClassifierMixin`, `RegressorMixin`), `fit`, `predict`, `transform`, `fit_transform`, pipelines | Exercised by the scikit-learn-style subset in [`corpus/scikit-learn`](../corpus/scikit-learn). |
| **Automated Test Conversion** | `pytest` test functions, assertions (`assert x == y`, `assert abs(a - b) < tol`), test fixtures | `convert_pytest_code()` maps assertions into `testthat::expect_true`, `expect_equal`, and `expect_identical`. |

---

## 3. When Manual Guidance or Developer Assistance is Needed

The most common cases are:

### A. Large Compiled C / C++ / Fortran / Cython Cores
- **Limitation**: Packages that rely heavily on massive legacy compiled libraries (e.g., LAPACK/ODEPACK Fortran routines inside `scipy`, or GPU-bound CUDA engines in `torch`/`tensorflow`) cannot be auto-transpiled from raw C/Fortran into pure R code.
- **Recommended Solution**:
  - Convert the pure-Python / algorithmic layer of the package.
  - Link to existing R native equivalents (such as R's internal BLAS/LAPACK or `Rcpp`).
  - C extension modules that only define functions are converted by `convert()`. Modules that define their own types, and Cython modules, are refused with the diagnostic `PYPORT_NATIVE_UNSUPPORTED`.

### B. Dynamic Runtime Metaprogramming
- **Limitation**: Static AST transpilation requires code to be syntactically visible ahead of time. Packages that dynamically generate code at runtime via `eval()`, `exec()`, or inspect live stack frames via `inspect.getsource()` or `sys._getframe()` cannot be statically resolved. The exception is `exec()` of constant text at the top level of a module, which is translated with the module.
- **Recommended Solution**: Replace dynamic class generation with explicit class hierarchies or declarative registries before running `pyport::convert()`.

### C. Deep Recursion
- **Limitation**: R stops nested calls much earlier than Python's default limit of 1,000. With R's default settings, a simple recursive function reaches about 700 levels and a recursive method about 600. The error is a `RecursionError`, which converted code can catch.
- **Recommended Solution**: Run `options(expressions = 20000)` before the call, which allows about 1,600 levels, or rewrite the function as a loop.

### D. Type Subtleties Between Python and R
- **String Conversion of Numbers**:
  - In Python, `str(2)` produces `"2"`.
  - In R, numeric literal `2` is a double (`2.0`). Calling `pyrt::py_builtin("str")(2)` produces `"2.0"`.
  - *Fix*: Pass integer literals (`2L`) or strings directly when exact character formatting is required.
- **Container Length Checks in R**:
  - In R base, `length(env)` on a `pyrt_list` returns the count of environment bindings (e.g. 14 methods).
  - *Fix*: Use `pyrt::py_len(x)`, `as.list(x)`, or `as.numeric(x)` to inspect element counts.

### E. Networking and the Operating System
- **TLS**: the `ssl` module needs OpenSSL 1.1.1 or later when `pyrt` is built from source. Without it, `pyrt` installs, but `import ssl` raises `ModuleNotFoundError`. TLS features that are not implemented, such as session reuse, pre-shared keys and SNI callbacks, raise an error.
- **Sockets**: only TCP over IPv4 and IPv6. `truststore` converts, but on Windows and macOS it cannot verify certificates, because it calls system libraries.
- **Threads** run one at a time. A thread runs until it ends or waits, on top of the code that waits for it. Two threads that answer each other again and again, such as a server with `serve_forever()` and its client in one process, stop with a `RuntimeError` after 30 seconds. Callbacks of weak references run only when R collects garbage.
- **Text**: `pyrt` stores the NUL character and lone surrogates as the private characters U+10D7FF to U+10DFFF, so text with those characters is refused. Text with NUL cannot be printed to the console.
- **Tracebacks** have no line numbers or code. Packages that compare them, such as `pyparsing`, do not work.
- **Function attributes**: set attributes such as `f.cache = {}` before giving the function a second name. An alias made earlier does not see them.

### F. Dependencies, Data Files and Optional Modules
- **Dependencies**: convert and install the packages that a package imports first, then name them: `convert("requests", "out/rrequests", dependencies = c(urllib3 = "rurllib3", idna = "ridna", certifi = "rcertifi"))`.
- **Data files** are copied to `inst/python`. Programs and compiled files are left out and reported as `PYPORT_FILE_SKIPPED`.
- **Modules that cannot be imported**, for example because they need another system, are left out and reported as `PYPORT_MODULE_NOT_LOADED`.

---

## 4. Step-by-Step Conversion Workflow

```bash
# Step 1: Ensure pyrt and pyport are loaded
Rscript -e "pkgload::load_all('packages/pyrt'); pkgload::load_all('packages/pyport')"

# Step 2: Convert the Python package to R
Rscript -e "pyport::convert('path/to/python_src', 'build/mypkg_r', pkg_name = 'mypkg')"

# Step 3: Run the converted test suite
Rscript -e "pkgload::load_all('build/mypkg_r'); testthat::test_dir('build/mypkg_r/tests/testthat')"

# Step 4: Run R CMD check
Rscript -e "rcmdcheck::rcmdcheck('build/mypkg_r', args = '--no-manual')"

# Step 5: Build portable source tarball
Rscript -e "pkgbuild::build('build/mypkg_r', dest_path = 'dist')"
```

---

## 5. Examples

- **`scikitlearn`**: 33 classes and functions converted from [`corpus/scikit-learn`](../corpus/scikit-learn), a pure-Python subset written in the style of scikit-learn. It is not the scikit-learn 1.5.0 distribution.
- **Bulk regression scripts**: see [Test Suites](tested-packages.md) for what they do and do not check.
