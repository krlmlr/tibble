#' Tibble constructor and validator
#'
#' @description
#' Creates or validates a subclass of a tibble.
#' These function is mostly useful for package authors that implement subclasses of a tibble, like \pkg{sf} or \pkg{tsibble}.
#'
#' `new_tibble()` creates a new object as a subclass of `tbl_df`, `tbl` and `data.frame`.
#' This function is optimized for performance, checks are reduced to a minimum.
#' See [vctrs::new_data_frame()] for details.
#'
#' @param x A tibble-like object.
#' @param ... Name-value pairs of additional attributes.
#' @param nrow The number of rows, inferred from `x` if omitted.
#' @param class Subclasses to assign to the new object, default: none.
#' @param subclass Deprecated, retained for compatibility.
#'   Please use the `class` argument.
#'
#' @seealso
#' [tibble()] and [as_tibble()] for ways to construct a tibble with recycling of scalars and automatic name repair,
#' and [vctrs::df_list()] and [vctrs::new_data_frame()] for lower-level implementations.
#'
#' @export
#' @examples
#' # The nrow argument can be omitted:
#' new_tibble(list(a = 1:3, b = 4:6))
#'
#' # Existing row.names attributes are ignored:
#' try(validate_tibble(new_tibble(trees, nrow = 3)))
#'
#' # The length of all columns must be compatible with the nrow argument:
#' try(validate_tibble(new_tibble(list(a = 1:3, b = 4:6), nrow = 2)))
new_tibble <- function(x, ..., nrow = NULL, class = NULL, subclass = NULL) {
  # For compatibility with tibble < 2.0.0
  if (is.null(class) && !is.null(subclass)) {
    deprecate_stop(
      "2.0.0",
      "tibble::new_tibble(subclass = )",
      "new_tibble(class = )"
    )
  }

  #' @section Construction:
  #'
  #' For `new_tibble()`, `x` must be a list.
  x <- unclass(x)

  if (typeof(x) != "list") {
    abort_new_tibble_must_be_list()
  }

  #' The `nrow` argument may be omitted as of tibble 3.1.4.
  #' If present, every element of the list `x` should have [vctrs::vec_size()] equal to this value.
  #' (But this is not checked by the constructor).
  #' This takes the place of the "row.names" attribute in a data frame.
  if (!is.null(nrow)) {
    if (
      !is.numeric(nrow) ||
        length(nrow) != 1 ||
        nrow < 0 ||
        !is_integerish(nrow, 1) ||
        nrow >= 2147483648
    ) {
      abort_new_tibble_nrow_must_be_nonnegative()
    }
    nrow <- as.integer(nrow)
  }

  attrs <- if (!missing(...)) pairlist2(...)

  #' `x` must have names (or be empty),
  #' but the names are not checked for correctness.
  if (!is.null(attrs) && "names" %in% names(attrs)) {
    # The last one wins
    names <- attrs[[max(which(names(attrs) == "names"))]]
    if (is_missing(names)) {
      names <- ""
    }
  } else {
    # `names()` also returns the dimnames of a one-dimensional list
    names <- attributes(x)[["names"]]
  }
  if (length(x) == 0) {
    names <- character()
  } else if (is.null(names)) {
    abort_names_must_be_non_null()
  }

  if (is.null(class)) {
    class <- tibble_class
  } else {
    class <- c(class[!class %in% tibble_class], tibble_class)
  }

  if (is.null(nrow)) {
    nrow <- if (length(x) == 0) 0L else vec_size(.subset2(x, 1L))
  }

  if (!is.character(class)) {
    abort("`class` must be NULL or a character vector", call = NULL)
  }

  .Call(`tibble_new_tibble`, x, nrow, names, as.vector(class), attrs)
}

#' @description
#' `validate_tibble()` checks a tibble for internal consistency.
#' Correct behavior can be guaranteed only if this function runs without raising an error.
#'
#' @rdname new_tibble
#' @export
validate_tibble <- function(x) {
  #' @section Validation:
  #' `validate_tibble()` checks for "minimal" names
  check_minimal_names(x)

  #' and that all columns are vectors, data frames or matrices.
  check_valid_cols(unclass(x))

  #' It also makes sure that all columns have the same length,
  #' and that [vctrs::vec_size()] is consistent with the data.
  validate_nrow(names(x), col_lengths(x), vec_size(x))

  x
}

check_minimal_names <- function(x) {
  names <- names(x)

  if (is.null(names)) {
    abort_names_must_be_non_null()
  }

  if (anyNA(names)) {
    abort_column_names_cannot_be_empty(which(is.na(names)), repair_hint = FALSE)
  }

  invisible(x)
}

# Same as `map_int(x, vec_size)`, checks all elements at once
col_lengths <- function(x) {
  # For few columns, the setup below costs more than it saves.
  # `length(x)` could call a method.
  if (length(unclass(x)) < 5L) {
    return(map_int(x, vec_size))
  }

  # `map_int()` also dispatches on `as.list()`
  cols <- if (is.object(x)) as.list(x) else x

  if (!is_plain_list(cols) || list_any_long(cols)) {
    return(map_int(x, vec_size))
  }

  # Checking with `list_all_vectors()` first is too slow for columns with a class
  sizes <- tryCatch(
    vctrs::list_sizes(cols),
    vctrs_error_scalar_type = function(cnd) NULL
  )
  if (is.null(sizes)) {
    # Raises the error with the original message and call
    return(map_int(x, vec_size))
  }

  names(sizes) <- names(x)
  sizes
}

validate_nrow <- function(names, lengths, nrow) {
  # Validate column lengths, don't recycle
  bad_len <- which(lengths != nrow)
  if (has_length(bad_len)) {
    abort_incompatible_size(
      nrow,
      names,
      lengths,
      "Requested with `nrow` argument"
    )
  }
}

tibble_class <- c("tbl_df", "tbl", "data.frame")

# Errors ------------------------------------------------------------------

abort_new_tibble_must_be_list <- function(call = caller_env()) {
  tibble_abort(call = call, "`x` must be a list.")
}

abort_new_tibble_nrow_must_be_nonnegative <- function(call = caller_env()) {
  tibble_abort(
    call = call,
    "`nrow` must be a nonnegative whole number smaller than 2^31."
  )
}
