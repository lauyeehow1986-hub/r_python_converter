## Update

* Registers compiled routines with `R_forceSymbols(dll, TRUE)`, to address the NOTE "Please ensure forceSymbols = TRUE in dynlib" on the CRAN Fedora r-devel machines.
* `convert()` no longer replaces a non-empty directory that it did not generate.
* `convert()` stops when the upstream license is missing or not recognized, instead of assuming MIT.
* Corrects converted code that gave a different result from Python. Needs `pyrt` 0.4.0, which should be accepted first.
* Converts C extension modules written with the Python C API. `convert()` compiles their code in `tempdir()` to check that it loads.
* Versions 0.2.0 and 0.3.0 were not submitted. `NEWS.md` lists their changes too.

## R CMD check results

0 errors | 0 warnings | 2 notes

* Note: days since last update. The update is early because the previous version could delete a user's directory and could assign a license that upstream did not grant.
* Note: `'NULL'` is found in the check directory. It is an empty directory that also appears when `pyrt` 0.1.0 is checked on the same Windows machine.

## Test environments

* Local Windows 11 x64 (R 4.5.2 ucrt, Rtools45 GCC 14.3.0)
* GitHub Actions, no notes: Ubuntu 26.04 (R-devel, R 4.6.2, R 4.5.3), Windows Server 2025 (R 4.6.2) and macOS 26 arm64 (R 4.6.2)

## Notes for CRAN reviewers

* `pyport` includes the MIT-licensed `tree-sitter-python` v0.23.6 C grammar (`src/parser.c`, `src/scanner.c`) so that Python source code can be parsed offline without a Python installation. The copyright holders are credited in `Authors@R` and `LICENSE`.
