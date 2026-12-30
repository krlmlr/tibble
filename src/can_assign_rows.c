#include <limits.h>
#include <stdbool.h>
#include <string.h>
#include "tibble.h"

// Only types that vctrs casts, proxies and restores itself.
// The methods of other classes can signal conditions or have side effects,
// and must run exactly once.
static bool is_native_type(SEXP x) {
  switch (TYPEOF(x)) {
  case LGLSXP:
  case INTSXP:
  case REALSXP:
  case CPLXSXP:
  case STRSXP:
  case RAWSXP:
    break;
  default:
    return false;
  }

  if (!Rf_isObject(x)) {
    return true;
  }

  const SEXP cls = Rf_getAttrib(x, R_ClassSymbol);
  if (TYPEOF(cls) != STRSXP) {
    return false;
  }

  // The errors for arrays with a class depend on the way they are assigned,
  // the same goes for factors without valid levels below
  if (Rf_getAttrib(x, R_DimSymbol) != R_NilValue) {
    return false;
  }

  const bool is_int = (TYPEOF(x) == INTSXP);
  const bool is_num = (is_int || TYPEOF(x) == REALSXP);
  const char* cls_1 = CHAR(STRING_ELT(cls, 0));

  switch (Rf_xlength(cls)) {
  case 1:
    return (is_int && strcmp(cls_1, "factor") == 0 &&
            TYPEOF(Rf_getAttrib(x, R_LevelsSymbol)) == STRSXP) ||
           (is_num && strcmp(cls_1, "Date") == 0);
  case 2:
    return is_num && strcmp(cls_1, "POSIXct") == 0 &&
           strcmp(CHAR(STRING_ELT(cls, 1)), "POSIXt") == 0;
  default:
    return false;
  }
}

// Same as `vec_size()` for native types
static R_xlen_t native_size(SEXP x) {
  const SEXP dim = Rf_getAttrib(x, R_DimSymbol);
  return dim == R_NilValue ? Rf_xlength(x) : INTEGER(dim)[0];
}

// `vec_assign()` relies on columns of the same size in a data frame
static bool have_native_type_and_same_size(SEXP x) {
  const R_xlen_t n = Rf_xlength(x);
  R_xlen_t size = 0;

  for (R_xlen_t i = 0; i < n; ++i) {
    const SEXP elt = VECTOR_ELT(x, i);
    if (!is_native_type(elt)) {
      return false;
    }

    const R_xlen_t elt_size = native_size(elt);
    if (i == 0) {
      size = elt_size;
    } else if (elt_size != size) {
      return false;
    }
  }

  return n > 0 && size <= INT_MAX;
}

// Can `value` be assigned to rows of `x` with one `vec_assign()` call
// for all columns? Both are lists of the same length.
SEXP tibble_can_assign_rows(SEXP x, SEXP value) {
  if (TYPEOF(x) != VECSXP || TYPEOF(value) != VECSXP ||
      Rf_xlength(x) != Rf_xlength(value)) {
    Rf_error(
      "Internal: tibble_can_assign_rows: `x` and `value` must be lists of the "
      "same length."
    );
  }

  if (!have_native_type_and_same_size(x) ||
      !have_native_type_and_same_size(value)) {
    return Rf_ScalarLogical(FALSE);
  }

  // `vectbl_assign()` can change the type of these columns
  const R_xlen_t n = Rf_xlength(x);
  for (R_xlen_t i = 0; i < n; ++i) {
    if (TYPEOF(VECTOR_ELT(x, i)) == LGLSXP &&
        TYPEOF(VECTOR_ELT(value, i)) != LGLSXP) {
      return Rf_ScalarLogical(FALSE);
    }
  }

  return Rf_ScalarLogical(TRUE);
}
