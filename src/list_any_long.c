#include <limits.h>
#include "tibble.h"

// In C, because `lengths()` dispatches on the `length()` methods of the
// elements, which may fail or call back into tibble
SEXP tibble_list_any_long(SEXP x) {
  if (TYPEOF(x) != VECSXP) {
    Rf_error("Internal: tibble_list_any_long: `x` must be a list.");
  }

  const R_xlen_t len = Rf_xlength(x);
  for (R_xlen_t i = 0; i < len; ++i) {
    if (Rf_xlength(VECTOR_ELT(x, i)) > INT_MAX) {
      return Rf_ScalarLogical(1);
    }
  }

  return Rf_ScalarLogical(0);
}
