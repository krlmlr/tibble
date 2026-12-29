tbl_subset_matrix <- function(x, j, j_arg, call = caller_env()) {
  cells <- matrix_to_cells(j, x, j_arg, call)
  col_idx <- cells_to_col_idx(cells)

  if (is_empty(col_idx)) {
    return(unspecified())
  }

  xo <- unclass(x)
  values <- vector("list", length(col_idx))
  for (k in seq_along(col_idx)) {
    j <- col_idx[[k]]
    values[[k]] <- vec_slice(xo[[j]], cells[[j]])
  }

  names(values) <- names(x)[col_idx]

  # Also checks conformity of vectors, the names are used in the error message:
  unname(vec_c(!!!values, .name_spec = ~.x))
}

tbl_subassign_matrix <- function(
  x,
  j,
  value,
  j_arg,
  value_arg,
  call = caller_env()
) {
  # FIXME: use size argument in vctrs >= 0.3.0

  if (!vec_is(value)) {
    abort_subset_matrix_scalar_type(j_arg, value_arg, call)
  }

  if (vec_size(value) != 1) {
    abort_subset_matrix_must_be_scalar(j_arg, value_arg, call)
  }

  cells <- matrix_to_cells(j, x, j_arg, call)
  col_idx <- cells_to_col_idx(cells)

  if (is_empty(col_idx)) {
    return(x)
  }

  # Update a bare list to avoid the cost of `[[<-` for each column
  xo <- unclass(x)

  withCallingHandlers(
    for (j in col_idx) {
      xo[[j]] <- vectbl_assign(xo[[j]], cells[[j]], value)
    },
    vctrs_error_incompatible_type = function(cnd) {
      abort_assign_incompatible_type(
        x,
        rep(list(value), j),
        j,
        value_arg,
        cnd,
        call = call
      )
    }
  )

  vectbl_restore(xo, x)
}

matrix_to_cells <- function(j, x, j_arg, call = caller_env()) {
  if (!is_bare_logical(j)) {
    abort_subset_matrix_must_be_logical(j_arg, call)
  }
  if (!identical(dim(j), dim(x))) {
    abort_subset_matrix_must_have_same_dimensions(j_arg, call)
  }

  .Call(`tibble_matrix_to_cells`, j)
}

cells_to_col_idx <- function(cells) {
  which(lengths(cells) > 0)
}

# Errors ------------------------------------------------------------------

abort_subset_matrix_must_be_logical <- function(j_arg, call = caller_env()) {
  tibble_abort(
    call = call,
    paste0(
      "Subscript ",
      tick(as_label(j_arg)),
      " is a matrix, it must be of type logical."
    )
  )
}

abort_subset_matrix_must_have_same_dimensions <- function(
  j_arg,
  call = caller_env()
) {
  tibble_abort(
    call = call,
    paste0(
      "Subscript ",
      tick(as_label(j_arg)),
      " is a matrix, it must have the same dimensions as the input."
    )
  )
}

abort_subset_matrix_scalar_type <- function(
  j_arg,
  value_arg,
  call = caller_env()
) {
  tibble_abort(
    call = call,
    paste0(
      "Subscript ",
      tick(as_label(j_arg)),
      " is a matrix, the data ",
      tick(as_label(value_arg)),
      " must be a vector of size 1."
    )
  )
}

abort_subset_matrix_must_be_scalar <- function(
  j_arg,
  value_arg,
  call = caller_env()
) {
  tibble_abort(
    call = call,
    paste0(
      "Subscript ",
      tick(as_label(j_arg)),
      " is a matrix, the data ",
      tick(as_label(value_arg)),
      " must have size 1."
    )
  )
}
