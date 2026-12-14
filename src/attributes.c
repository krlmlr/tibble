#include "tibble.h"

SEXP tibble_make_rownames(R_xlen_t nrow) {
  SEXP rownames;
  if (nrow <= INT_MAX) {
    PROTECT(rownames = Rf_allocVector(INTSXP, 2));
    INTEGER(rownames)[0] = NA_INTEGER;
    INTEGER(rownames)[1] = -(int)nrow;
  } else {
    PROTECT(rownames = Rf_allocVector(REALSXP, 2));
    REAL(rownames)[0] = NA_REAL;
    REAL(rownames)[1] = -(double)nrow;
  }
  UNPROTECT(1);
  return rownames;
}
