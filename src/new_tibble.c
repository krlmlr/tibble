#include <Rversion.h>
#include "tibble.h"

// Copies the elements but not the attributes.
static SEXP copy_list(SEXP x) {
#if R_VERSION < R_Version(4, 0, 0)
  // Without reference counting, the elements must be marked as shared.
  // This is a side effect of the copy, which is not used otherwise.
  // `MARK_NOT_MUTABLE()` is a function only since R 3.6.0, and not usable in
  // every version before.
  Rf_shallow_duplicate(x);
#endif

  R_xlen_t n = Rf_xlength(x);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, n));

  for (R_xlen_t i = 0; i < n; ++i) {
    SET_VECTOR_ELT(out, i, VECTOR_ELT(x, i));
  }

  UNPROTECT(1);
  return out;
}

static SEXP make_rownames(SEXP nrow) {
  if (TYPEOF(nrow) == REALSXP) {
    // Data frames don't support long columns, the number of rows is unknown.
    SEXP out = Rf_allocVector(INTSXP, 2);
    INTEGER(out)[0] = NA_INTEGER;
    INTEGER(out)[1] = NA_INTEGER;
    return out;
  }

  int size = INTEGER(nrow)[0];
  if (size == 0) {
    return Rf_allocVector(INTSXP, 0);
  }
  return tibble_make_rownames(size);
}

// Performs the work of `new_tibble()` after argument checking.
//
// x: a bare list, its attributes are kept except for the row names
// nrow: a nonnegative integer, or a double if it doesn't fit
// names: the names, coerced to character if necessary
// class_: the full class, including "data.frame"
// attrs: a pairlist of attributes to add or replace, or NULL.
//   Attributes with an empty name and `names` are ignored.
//   `NULL` removes an attribute.
//   The values are never evaluated, some packages store calls here.
//
// The order of the attributes affects hashes.
// It is the same as with `vctrs::new_data_frame()`,
// with the attributes `n` and `x` after the class.
SEXP tibble_new_tibble(SEXP x, SEXP nrow, SEXP names, SEXP class_, SEXP attrs) {
  if (TYPEOF(x) != VECSXP) {
    Rf_error("Internal: tibble_new_tibble: `x` must be a list.");
  }
  if (!Rf_isNumeric(nrow) || Rf_xlength(nrow) != 1) {
    Rf_error("Internal: tibble_new_tibble: `nrow` must be a number.");
  }

  SEXP syms_n = Rf_install("n");
  SEXP syms_x = Rf_install("x");

  SEXP attr_n = PROTECT(Rf_getAttrib(x, syms_n));
  SEXP attr_x = PROTECT(Rf_getAttrib(x, syms_x));
  SEXP dim = PROTECT(Rf_getAttrib(x, R_DimSymbol));
  SEXP row_names = PROTECT(make_rownames(nrow));

  SEXP out = PROTECT(copy_list(x));

#if R_VERSION < R_Version(4, 6, 0)
  // Reserves the first position
  Rf_setAttrib(out, R_RowNamesSymbol, row_names);
#endif

  // Not included in "most attributes", like the names
  if (dim != R_NilValue) {
    Rf_setAttrib(out, R_DimSymbol, dim);
    SEXP dimnames = PROTECT(Rf_getAttrib(x, R_DimNamesSymbol));
    Rf_setAttrib(out, R_DimNamesSymbol, dimnames);
    UNPROTECT(1);
  }

  // Also copies the S4 bit and the row names
  Rf_copyMostAttrib(x, out);
  if (Rf_isS4(out)) {
    out = Rf_asS4(out, FALSE, 0);
  }
  UNPROTECT(1);
  PROTECT(out);

#if R_VERSION < R_Version(4, 6, 0)
  Rf_setAttrib(out, R_RowNamesSymbol, row_names);
#else
  Rf_setAttrib(out, R_RowNamesSymbol, R_NilValue);
#endif
  Rf_setAttrib(out, syms_n, R_NilValue);
  Rf_setAttrib(out, syms_x, R_NilValue);

  for (SEXP node = attrs; node != R_NilValue; node = CDR(node)) {
    SEXP tag = TAG(node);
    SEXP value = CAR(node);

    if (tag == R_NilValue || tag == R_RowNamesSymbol || tag == R_NamesSymbol) {
      continue;
    } else if (tag == syms_n) {
      attr_n = value;
    } else if (tag == syms_x) {
      attr_x = value;
    } else if (tag == R_ClassSymbol && value != R_NilValue) {
      // Only possible by splicing
      Rf_error(
        "formal argument \"class\" matched by multiple actual arguments"
      );
    } else {
      Rf_setAttrib(out, tag, value);
    }
  }

  if (attr_n == R_MissingArg || attr_x == R_MissingArg) {
    Rf_error(
      "argument \"%s\" is missing, with no default",
      attr_n == R_MissingArg ? "n" : "x"
    );
  }

  Rf_setAttrib(out, R_NamesSymbol, names);
#if R_VERSION >= R_Version(4, 6, 0)
  Rf_setAttrib(out, R_RowNamesSymbol, row_names);
#endif
  Rf_setAttrib(out, R_ClassSymbol, class_);
  Rf_setAttrib(out, syms_n, attr_n);
  Rf_setAttrib(out, syms_x, attr_x);

  UNPROTECT(5);
  return out;
}
