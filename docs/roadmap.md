# Roadmap

What each version covers, and what comes next. The versions of `pyrt` and `pyport` move together. Plans have no dates; they change with what users report.

| Version | State | Content |
|:---|:---|:---|
| 0.1.0 | On CRAN | First converter: functions, classes, containers, a small part of the standard library |
| 0.1.1, 0.2.0 | In the repository | License checks, argument rules, `try`/`with`, imports between modules, files, sockets, `ssl`, `decimal`, `datetime`, archives |
| 0.3.0 | In the repository | Speed, formatting as in CPython, Unicode tables, more modules |
| 0.4.0 | This version | Coroutines and `asyncio`, threads that run one at a time, `subprocess`, `email`, `xml`, `pickle`, `unittest`, `zoneinfo`, C and Rust extension modules of functions, faster loading |

## Next

In order of how many real packages each item blocks.

1. **Types written in C.** 0.4.0 converts C extension modules that define functions. Modules that define their own types (`PyTypeObject`, `PyType_FromSpec`) are refused with a diagnostic.
2. **Cython.** Generate C++ from `.pyx` files instead of refusing them.
3. **NumPy, pandas and SciPy.** `pyrt` has only part of NumPy. Packages that build on these three need far more of it, checked against the original libraries.
4. **Speed.** Use plain R vectors where the converter can prove that no two variables share a list, and move more of the attribute lookup to C.
5. **Typing internals and traceback lines.** `typing_extensions` uses private names of `typing`, and `pyparsing` compares line numbers in tracebacks.
6. **The rest of the standard library:** `sqlite3`, `bz2`, `lzma`, `unittest.mock`, `hashlib.scrypt()` and conversations between threads.

## Not planned

- `eval()`, `exec()` and `compile()` of code that is only known at run time. A converted package has no Python parser, and carrying one would make `pyrt` a Python interpreter. This rules out `attrs` and `pycparser`. `exec()` of constant text at the top level of a module is translated.
- Threads that run at the same time. R runs one piece of R code at a time.
- Converting packages whose license does not allow derivative works.

## How a version is judged

- Every feature starts with a program whose result comes from CPython. The tests compare against the stored results, so they need no Python.
- Real packages are converted, installed and compared with CPython. The [README](../README.md) has the numbers, including what fails.
- A wrong result without an error counts as worse than a missing feature.
