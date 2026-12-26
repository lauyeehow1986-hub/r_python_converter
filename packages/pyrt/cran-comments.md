## Update

* Registers compiled routines with `R_forceSymbols(dll, TRUE)`, to address the NOTE "Please ensure forceSymbols = TRUE in dynlib" on the CRAN Fedora r-devel machines.
* Corrects operations that gave a different result from Python, and adds functions and Python modules that `pyport` 0.4.0 needs. No exported function was removed.
* New system requirements: zlib, and optionally OpenSSL (>= 1.1.1) for the Python module `ssl`. `configure` looks for OpenSSL; the package installs without it.
* The R files in `inst/pystd` are translated from the Python standard library. The package reads one of them when the Python module is first used, so that installing and loading stay fast. `inst/COPYRIGHTS` has the license, and `Authors@R` names the copyright holder.
* Versions 0.2.0 and 0.3.0 were not submitted. `NEWS.md` lists their changes too.

## R CMD check results

0 errors | 0 warnings | 1 note

* Note: `'NULL'` is found in the check directory. It is an empty directory that also appears when 0.1.0 is checked on the same Windows machine.

## Test environments

* Local Windows 11 x64 (R 4.5.2 ucrt, Rtools45 GCC 14.3.0)
* GitHub Actions, no notes: Ubuntu 26.04 (R-devel, R 4.6.2, R 4.5.3), Windows Server 2025 (R 4.6.2) and macOS 26 arm64 (R 4.6.2)
* win-builder, no notes: Windows Server 2022 (R-devel, 2026-12-25 r91158)

## Reverse dependencies

`pyport` imports `pyrt`. The version on CRAN, 0.1.0, and the coming 0.4.0 were checked against this version, with no errors or warnings. `pyport` 0.4.0 will be submitted after `pyrt` is accepted.
