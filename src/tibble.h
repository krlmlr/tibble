#ifndef TIBBLE_H
#define TIBBLE_H

#define R_NO_REMAP
#include <Rinternals.h>

SEXP tibble_matrixToDataFrame(SEXP xSEXP);
SEXP tibble_string_to_indices(SEXP x);
SEXP tibble_need_coerce(SEXP x);
SEXP tibble_list_any_long(SEXP x);
SEXP tibble_update_attrs(SEXP x, SEXP dots);
SEXP tibble_restore_impl(SEXP xo, SEXP x);
SEXP tibble_new_tibble(SEXP x, SEXP nrow, SEXP names, SEXP class_, SEXP attrs);
SEXP tibble_matrix_to_cells(SEXP x);
SEXP tibble_can_assign_rows(SEXP x, SEXP value);
SEXP tibble_make_rownames(R_xlen_t nrow);

#endif /* TIBBLE_H */
