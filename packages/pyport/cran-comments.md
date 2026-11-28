## Resubmission

This is a resubmission of `pyport` 0.1.0 addressing all reviewer feedback:

1. **Working directory and environment restoration (`R/convert.R`)**:
   * In `build_r_package()`, `on.exit(setwd(old_wd), add = TRUE, after = FALSE)` is registered immediately before `setwd(work_build)`, guaranteeing restoration even on error and prior to temporary directory cleanup.
   * `R_LIBS` for child `R CMD INSTALL` processes is passed to the child process (`env` on Unix, child batch wrapper on Windows) without modifying the parent R session's environment variables.
2. **Documentation `\value` tags**:
   * All exported function `.Rd` files in `man/` include `\value` tags describing the returned object structure and meaning.
3. **`pyrt` dependency availability on Windows**:
   * `pyrt` (0.1.0) is published on CRAN (<https://CRAN.R-project.org/package=pyrt>) with source, macOS, and Windows (`r-devel`, `r-release`, `r-oldrel`) binaries available.

## R CMD check results

0 errors | 0 warnings | 1 note

* Note: New submission.

## Test environments

* Local Windows 11 x64 (R 4.5.2 ucrt, Rtools45 GCC 14.3.0)
* Debian GNU/Linux (CRAN incoming pre-test, R-devel)
* GitHub Actions: Ubuntu latest (R-release, R-devel), macOS latest (R-release), Windows latest (R-release)

## Notes for CRAN reviewers

* `pyport` is the companion transpiler package to `pyrt` (accepted on CRAN: <https://CRAN.R-project.org/package=pyrt>).
* `pyport` includes the MIT-licensed `tree-sitter-python` v0.23.6 C grammar (`src/parser.c`, `src/scanner.c`) so Python source code can be parsed offline without any Python installation. The copyright holders (`Max Brunsfeld` and `Tree-sitter authors`) are credited in `Authors@R` and `LICENSE`.
