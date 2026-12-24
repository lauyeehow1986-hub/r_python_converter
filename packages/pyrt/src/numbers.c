#include <R.h>
#include <Rinternals.h>
#include <stdlib.h>

/*
 * Text to double with the C library's strtod(), which rounds correctly.
 * R's own conversion goes through `long double`: it is a bit off for some
 * numbers, and for many where `long double` is no larger than `double`.
 * Returns NA for text that is not a number as a whole.
 */
SEXP ffi_text_to_double(SEXP x) {
  if (TYPEOF(x) != STRSXP) Rf_error("`x` must be a character vector.");
  R_xlen_t n = Rf_xlength(x);
  SEXP res = PROTECT(Rf_allocVector(REALSXP, n));
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP elt = STRING_ELT(x, i);
    const char *text = CHAR(elt);
    char *end = NULL;
    double value = elt == NA_STRING ? NA_REAL : strtod(text, &end);
    REAL(res)[i] = (elt == NA_STRING || end == text || *end != '\0') ? NA_REAL : value;
  }
  UNPROTECT(1);
  return res;
}
