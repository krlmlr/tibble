needs_dim <- function(x) {
  length(dim(x)) > 1L
}

has_null_names <- function(x) {
  is.null(names(x))
}

needs_list_col <- function(x) {
  is_list(x) || !vec_is(x) || vec_size(x) != 1L
}

# No class and no dimensions, `vctrs::list_sizes()` doesn't support list arrays
is_plain_list <- function(x) {
  is_list(x) && !is.object(x) && is.null(dim(x))
}

# `vctrs::list_sizes()` fails for scalars, and returns wrong sizes for long vectors.
# `lengths()` returns a double vector if any element is a long vector.
list_sizes_works <- function(x) {
  vctrs::list_all_vectors(x) && is.integer(lengths(x, use.names = FALSE))
}

# Work around bug in R 3.3.0
# Can be reassigned during loading (#544)
safe_match <- match


nchar_width <- function(x) {
  nchar(x, type = "width")
}

is_rstudio <- function() {
  !is.na(Sys.getenv("RSTUDIO", unset = NA))
}
