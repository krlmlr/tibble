#include "tibble.h"

// Performs the work of `new_tibble()` after argument checking.
//
// x: a bare list, all its attributes except the row names are kept
// nrow: an integer
// class_: the full class, including "data.frame"
// attrs: a pairlist of attributes to add or replace, or NULL.
//   Attributes with an empty name are ignored, `NULL` removes an attribute.
//   The values are never evaluated, some packages store calls here.
SEXP tibble_new_tibble(SEXP x, SEXP nrow, SEXP class_, SEXP attrs) {
  if (TYPEOF(x) != VECSXP) {
    Rf_error("Internal: tibble_new_tibble: `x` must be a list.");
  }
  if (TYPEOF(nrow) != INTSXP || Rf_xlength(nrow) != 1) {
    Rf_error("Internal: tibble_new_tibble: `nrow` must be an integer.");
  }

  R_xlen_t n = Rf_xlength(x);
  // Faster than copying the elements here
  SEXP out = PROTECT(Rf_shallow_duplicate(x));

  // The order of the attributes matters for hashing: row names come first,
  // names and class come last, as with `vctrs::new_data_frame()`.
  Rf_setAttrib(out, R_NamesSymbol, R_NilValue);
  Rf_setAttrib(out, R_RowNamesSymbol, R_NilValue);

  SEXP row_names;
  if (INTEGER(nrow)[0] == 0) {
    row_names = PROTECT(Rf_allocVector(INTSXP, 0));
  } else {
    row_names = PROTECT(tibble_make_rownames(INTEGER(nrow)[0]));
  }
  Rf_setAttrib(out, R_RowNamesSymbol, row_names);

  for (SEXP node = attrs; node != R_NilValue; node = CDR(node)) {
    SEXP tag = TAG(node);
    if (tag == R_NilValue || tag == R_RowNamesSymbol) {
      continue;
    }
    if (tag == R_NamesSymbol && n == 0) {
      continue;
    }
    Rf_setAttrib(out, tag, CAR(node));
  }

  // `names(x)` is only used if the attributes don't override it
  if (Rf_getAttrib(out, R_NamesSymbol) == R_NilValue) {
    SEXP names = PROTECT(
      n == 0 ? Rf_allocVector(STRSXP, 0) : Rf_getAttrib(x, R_NamesSymbol)
    );
    Rf_setAttrib(out, R_NamesSymbol, names);
    UNPROTECT(1);
  }

  Rf_setAttrib(out, R_ClassSymbol, class_);

  UNPROTECT(2);
  return out;
}
