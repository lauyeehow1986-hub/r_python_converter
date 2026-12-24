/* Weak references to environments, for Python's `weakref`. */
#include <R.h>
#include <Rinternals.h>

/* `finalizer` is an R function of the object, or NULL. */
SEXP ffi_weakref_new(SEXP key, SEXP finalizer) {
  if (TYPEOF(key) != ENVSXP) Rf_error("a weak reference needs an environment");
  return R_MakeWeakRef(key, R_NilValue, finalizer, FALSE);
}

/* The object, or NULL when it is gone. */
SEXP ffi_weakref_key(SEXP ref) { return R_WeakRefKey(ref); }
