#include "tibble.h"

// Same as `which()` for each column of a logical matrix, without the names.
// Missing values are not selected.
SEXP tibble_matrix_to_cells(SEXP x) {
  SEXP dim = PROTECT(Rf_getAttrib(x, R_DimSymbol));
  if (TYPEOF(x) != LGLSXP || TYPEOF(dim) != INTSXP || Rf_xlength(dim) != 2) {
    Rf_error("Internal: tibble_matrix_to_cells: `x` must be a logical matrix.");
  }
  const int nrow = INTEGER(dim)[0];
  const int ncol = INTEGER(dim)[1];
  const int* p_x = LOGICAL(x);

  SEXP out = PROTECT(Rf_allocVector(VECSXP, ncol));
  for (int j = 0; j < ncol; ++j, p_x += nrow) {
    int n = 0;
    for (int i = 0; i < nrow; ++i) {
      n += (p_x[i] == TRUE);
    }

    // Counted first to allocate only once
    SEXP rows = Rf_allocVector(INTSXP, n);
    SET_VECTOR_ELT(out, j, rows);
    int* p_rows = INTEGER(rows);
    for (int i = 0, k = 0; k < n; ++i) {
      if (p_x[i] == TRUE) {
        p_rows[k++] = i + 1;
      }
    }
  }

  UNPROTECT(2);
  return out;
}
