vectbl_names2 <- function(
  x,
  .name_repair = c(
    "check_unique",
    "unique",
    "universal",
    "minimal",
    "unique_quiet",
    "universal_quiet"
  ),
  quiet = FALSE,
  call = caller_env()
) {
  name <- vec_names2(x, repair = "minimal", quiet = quiet)
  repaired_names(
    name,
    repair_hint = TRUE,
    .name_repair = .name_repair,
    quiet = quiet,
    call = call
  )
}

set_repaired_names <- function(
  x,
  repair_hint,
  .name_repair = c(
    "check_unique",
    "unique",
    "universal",
    "minimal",
    "unique_quiet",
    "universal_quiet"
  ),
  quiet = FALSE,
  call = caller_env()
) {
  # `set_names()` adds names to empty objects that lack them,
  # removes attributes from the names, and calls the methods of classed objects
  if (
    typeof(x) == "list" &&
      !is.object(x) &&
      length(x) > 0 &&
      is.null(attributes(names2(x))) &&
      needs_no_repair(names2(x), .name_repair)
  ) {
    return(x)
  }

  names <- repaired_names(
    names2(x),
    repair_hint,
    .name_repair = .name_repair,
    quiet = quiet,
    call = call
  )
  set_names(x, names)
}

repaired_names <- function(
  name,
  repair_hint,
  .name_repair = c(
    "check_unique",
    "unique",
    "universal",
    "minimal",
    "unique_quiet",
    "universal_quiet"
  ),
  quiet = FALSE,
  details = NULL,
  call = caller_env()
) {
  if (needs_no_repair(name, .name_repair)) {
    return(name)
  }

  subclass_name_repair_errors(
    name = name,
    details = details,
    repair_hint = repair_hint,
    vec_as_names(
      name,
      repair = .name_repair,
      quiet = quiet || !is_character(.name_repair)
    ),
    call = call
  )
}

# Shortcut for `"check_unique"`, the default, avoids regular expressions and condition handlers.
# `FALSE` means that `vec_as_names()` must decide and raise the errors and warnings,
# the check for two leading dots is deliberately too strict.
# Like `vec_as_names()`, this uses only the first element of `.name_repair`,
# therefore a vector with all choices works here too.
# `name` comes first to keep the order in which the arguments are evaluated.
needs_no_repair <- function(name, .name_repair) {
  is.character(name) &&
    is.character(.name_repair) &&
    length(.name_repair) > 0 &&
    identical(.subset2(.name_repair, 1L), "check_unique") &&
    !anyNA(name) &&
    all(nzchar(name)) &&
    !any(startsWith(name, "..")) &&
    # `vec_as_names()` may warn about invalid strings, depending on the locale
    all(validEnc(name)) &&
    !anyDuplicated.default(name)
}

# Errors ------------------------------------------------------------------

abort_column_names_cannot_be_empty <- function(
  names,
  repair_hint,
  details = NULL,
  parent = NULL,
  call = caller_env()
) {
  tibble_abort(
    invalid_df("must be named", names, use_repair(repair_hint)),
    names = names,
    parent = parent,
    call = call
  )
}

abort_column_names_cannot_be_dot_dot <- function(
  names,
  repair_hint,
  parent = NULL,
  call = caller_env()
) {
  tibble_abort(
    invalid_df(
      "must not have names of the form ... or ..j",
      names,
      use_repair(repair_hint)
    ),
    names = names,
    parent = parent,
    call = call
  )
}

abort_column_names_must_be_unique <- function(
  names,
  repair_hint,
  parent = NULL,
  call = caller_env()
) {
  tibble_abort(
    invalid_df(
      "must not be duplicated",
      names,
      use_repair(repair_hint),
      message = "Column name(s)"
    ),
    names = names,
    parent = parent,
    call = call
  )
}

# Subclassing errors ------------------------------------------------------

subclass_name_repair_errors <- function(
  expr,
  name,
  details = NULL,
  repair_hint = FALSE,
  call
) {
  withCallingHandlers(
    expr,

    # FIXME: use cnd$names with vctrs >= 0.3.0
    vctrs_error_names_cannot_be_empty = function(cnd) {
      abort_column_names_cannot_be_empty(
        detect_empty_names(name),
        details = details,
        parent = cnd,
        repair_hint = repair_hint,
        call = call
      )
    },
    vctrs_error_names_cannot_be_dot_dot = function(cnd) {
      abort_column_names_cannot_be_dot_dot(
        detect_dot_dot(name),
        parent = cnd,
        repair_hint = repair_hint,
        call = call
      )
    },
    vctrs_error_names_must_be_unique = function(cnd) {
      abort_column_names_must_be_unique(
        detect_duplicates(name),
        parent = cnd,
        repair_hint = repair_hint,
        call = call
      )
    }
  )
}

# Anticipate vctrs 0.3.0 release: locations replaced by names
detect_empty_names <- function(names) {
  which(names == "")
}
detect_dot_dot <- function(names) {
  grep("^[.][.](?:[.]|[1-9][0-9]*)$", names)
}
detect_duplicates <- function(names) {
  names[which(duplicated(names))]
}
