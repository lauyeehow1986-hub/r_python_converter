## Update

* Registers compiled routines with `R_forceSymbols(dll, TRUE)`, to address the NOTE "Please ensure forceSymbols = TRUE in dynlib" on the CRAN Fedora r-devel machines.
* Corrects operations that gave a different result from Python, and adds functions that `pyport` 0.2.0 needs. No exported function was removed.
* New system requirements: zlib, and optionally OpenSSL (>= 1.1.1) for the Python module `ssl`. `configure` looks for OpenSSL; the package installs without it.
* The files `R/pystd-*.R` are translated from the Python standard library. `inst/COPYRIGHTS` has the license, and `Authors@R` names the copyright holder.

## R CMD check results

0 errors | 0 warnings | 1 note

* Note: `'NULL'` is found in the check directory. It is an empty directory that also appears when 0.1.0 is checked on the same Windows machine.

## Test environments

* Local Windows 11 x64 (R 4.5.2 ucrt, Rtools45 GCC 14.3.0)

## Reverse dependencies

`pyport` imports `pyrt`. `pyport` 0.2.0 was checked against this version, with no errors or warnings.
