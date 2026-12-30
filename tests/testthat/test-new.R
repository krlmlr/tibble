test_that("new_tibble() with new class argument", {
  tbl <- new_tibble(
    data.frame(a = 1:3),
    names = "b",
    attr1 = "value1",
    attr2 = 2,
    nrow = 3,
    class = c("nt", "data.frame")
  )

  # Can't compare directly due to dplyr:::all.equal.tbl_df()
  expect_identical(class(tbl), c("nt", "tbl_df", "tbl", "data.frame"))
  expect_equal(
    unclass(tbl),
    structure(
      list(b = 1:3),
      attr1 = "value1",
      attr2 = 2,
      names = "b",
      row.names = .set_row_names(3L)
    )
  )
})

test_that("new_tibble() with additional attributes", {
  df <- data.frame(a = 1:3)
  foo <- df
  attr(foo, "foo") <- "bar"

  tbl_df <- new_tibble(df, nrow = 3, foo = "baz")
  tbl_foo <- new_tibble(foo, nrow = 3, foo = "baz")
  expect_identical(tbl_df, tbl_foo)
})

test_that("new_tibble() can add attributes on zero column tibbles with no attributes", {
  expect_identical(
    attr(new_tibble(list(), nrow = 0L, foo = 10), "foo"),
    10
  )
})

test_that("new_tibble() ignores unnamed additional attributes", {
  expect_identical(
    new_tibble(list(x = 1), "foo", nrow = 1),
    new_tibble(list(x = 1), nrow = 1)
  )

  expect_identical(
    new_tibble(list(x = 1), "foo", bar = "bar", nrow = 1),
    new_tibble(list(x = 1), bar = "bar", nrow = 1)
  )
})

test_that("new_tibble() allows setting names through `...`", {
  expect_identical(
    new_tibble(list(1), names = "x", nrow = 1),
    new_tibble(list(x = 1), nrow = 1)
  )
})

test_that("new_tibble() supports missing `nrow` (#781)", {
  expect_identical(new_tibble(list()), tibble())
  expect_identical(new_tibble(list(a = 1:3)), tibble(a = 1:3))
})

test_that("new_tibble() keeps x and n attributes", {
  expect_identical(
    attr(new_tibble(list(x = 1), n = 2, nrow = 1), "n"),
    2
  )

  expect_identical(
    attr(new_tibble(structure(list(x = 1), n = 2), nrow = 1), "n"),
    2
  )

  expect_identical(
    attr(new_tibble(structure(list(x = 1), x = "value"), nrow = 1), "x"),
    "value"
  )
})

test_that("new_tibble() supports language objects", {
  expect_identical(
    new_tibble(list(), foo = quote(bar())),
    structure(new_tibble(list()), foo = quote(bar()))
  )
})

test_that("new_tibble() doesn't evaluate language objects", {
  tbl <- new_tibble(
    list(a = 1),
    n = quote(stop("n")),
    foo = quote(stop("foo")),
    bar = quote(sym),
    !!!list(x = quote(stop("x")))
  )

  expect_identical(attr(tbl, "n"), quote(stop("n")))
  expect_identical(attr(tbl, "x"), quote(stop("x")))
  expect_identical(attr(tbl, "foo"), quote(stop("foo")))
  expect_identical(attr(tbl, "bar"), quote(sym))
})

test_that("new_tibble() with `NULL` and duplicate attributes", {
  x <- structure(list(a = 1), foo = 1, n = 2)

  expect_named(
    attributes(new_tibble(x, foo = NULL, n = NULL)),
    c("names", "row.names", "class"),
    ignore.order = TRUE
  )
  expect_identical(attr(new_tibble(x, foo = 3, foo = 4), "foo"), 4)
  expect_identical(attr(new_tibble(x, n = 3, n = 4), "n"), 4)
  expect_null(attr(new_tibble(x, foo = 3, foo = NULL), "foo"))
  expect_identical(attr(new_tibble(x, foo = NULL, foo = 3), "foo"), 3)
})

test_that("new_tibble() ignores row names", {
  x <- data.frame(a = 1:2, row.names = c("x", "y"))

  expect_identical(.row_names_info(new_tibble(x), 0L), c(NA, -2L))
  expect_identical(.row_names_info(new_tibble(x, nrow = 5), 0L), c(NA, -5L))
  expect_identical(
    .row_names_info(new_tibble(list(a = 1:2), row.names = c("x", "y")), 0L),
    c(NA, -2L)
  )
  expect_identical(
    .row_names_info(new_tibble(list(a = integer())), 0L),
    integer()
  )
  expect_identical(.row_names_info(new_tibble(list(), nrow = 0), 0L), integer())
})

test_that("new_tibble() with names in `...`", {
  x <- list(a = 1, b = 2)

  expect_named(new_tibble(x, names = c("u", "v")), c("u", "v"))
  expect_named(new_tibble(x, names = 1:2), c("1", "2"))
  expect_named(new_tibble(x, names = NULL, names = c("u", "v")), c("u", "v"))
  expect_named(new_tibble(x, names = c("", NA)), c("", NA))
  expect_identical(new_tibble(list(), names = "a"), new_tibble(list()))

  expect_tibble_abort(
    new_tibble(x, names = NULL),
    abort_names_must_be_non_null()
  )
  expect_tibble_abort(
    new_tibble(x, names = c("u", "v"), names = NULL),
    abort_names_must_be_non_null()
  )
  expect_error(new_tibble(x, names = c("a", "b", "c")), "names")
})

test_that("new_tibble() with empty arguments in `...`", {
  x <- list(a = 1, b = 2)

  expect_named(new_tibble(x, names = ), c("", NA))
  expect_identical(new_tibble(list(), names = ), new_tibble(list()))
  expect_identical(new_tibble(x, , foo = 1), new_tibble(x, foo = 1))
  expect_error(new_tibble(x, n = ), "is missing, with no default")
  expect_identical(new_tibble(x, n = , n = 1), new_tibble(x, n = 1))
})

test_that("new_tibble() doesn't match attribute names partially", {
  tbl <- new_tibble(
    list(a = 1),
    nam = "nam",
    row.name = "row.name",
    clas = "clas",
    nro = "nro"
  )

  expect_identical(
    attributes(tbl)[c("nam", "row.name", "clas", "nro")],
    list(nam = "nam", row.name = "row.name", clas = "clas", nro = "nro")
  )
  expect_named(tbl, "a")
  expect_identical(class(tbl), c("tbl_df", "tbl", "data.frame"))
  expect_tibble_abort(
    new_tibble(list(1), nam = "a"),
    abort_names_must_be_non_null()
  )
})

test_that("new_tibble() with lists that have dimensions", {
  matrix <- structure(list(1, 2), dim = 1:2)
  tbl <- new_tibble(matrix, names = c("a", "b"))
  expect_named(tbl, c("a", "b"))
  expect_identical(attr(tbl, "dim"), 1:2)

  # `names()` returns the dimnames here
  expect_tibble_abort(
    new_tibble(structure(list(1, 2), dim = 2L, dimnames = list(c("a", "b")))),
    abort_names_must_be_non_null()
  )
})

test_that("new_tibble() with unusual classes", {
  x <- list(a = 1)

  expect_identical(
    attr(new_tibble(x, class = c("tbl_df", "k", "data.frame", "k")), "class"),
    c("k", "k", "tbl_df", "tbl", "data.frame")
  )
  expect_identical(
    attr(new_tibble(x, class = c(name = "k")), "class"),
    c("k", "tbl_df", "tbl", "data.frame")
  )
  expect_identical(new_tibble(x, class = character()), new_tibble(x))
  expect_identical(
    class(new_tibble(x, class = 1)),
    c("1", "tbl_df", "tbl", "data.frame")
  )
  expect_error(
    new_tibble(x, class = list("k")),
    "`class` must be NULL or a character vector",
    class = "rlang_error"
  )

  # Avoid splicing in `expect_error()`
  splice_class <- function() new_tibble(x, !!!list(class = "k"))
  expect_error(splice_class(), "matched by multiple")
})

test_that("new_tibble() with a first column that has no size", {
  expect_error(
    new_tibble(list(a = mean)),
    class = "vctrs_error_scalar_type"
  )
  expect_error(
    new_tibble(list(a = quote(x))),
    class = "vctrs_error_scalar_type"
  )
  expect_identical(attr(new_tibble(list(a = mean), nrow = 1), "row.names"), 1L)
  expect_identical(nrow(new_tibble(list(a = NULL, b = 1))), 0L)
  expect_identical(nrow(new_tibble(list(a = data.frame(b = 1:3)))), 3L)
  expect_identical(nrow(new_tibble(list(a = matrix(1:6, 3)))), 3L)
})

test_that("new_tibble() with a first column that is too long for a data frame", {
  skip_if(getRversion() < "3.5.0")

  # Compact, doesn't use memory
  expect_warning(tbl <- new_tibble(list(a = seq_len(2^31))), NA)
  expect_named(tbl, "a")
  expect_identical(nrow(tbl), NA_integer_)
})

test_that("new_tibble() requires a list", {
  expect_error(new_tibble(NULL), "must be a list")
  expect_error(new_tibble(expression(a = 1)), "must be a list")
  expect_error(new_tibble(pairlist(a = 1)), "must be a list")
})

test_that("new_tibble() with an S4 object", {
  local_class <- methods::setClass(
    "tibble_test_list",
    contains = "list",
    slots = list(foo = "character"),
    where = environment()
  )
  x <- local_class(list(1, 2), foo = "bar")
  names(x) <- c("a", "b")

  tbl <- new_tibble(x)
  expect_false(isS4(tbl))
  expect_true(isS4(x))
  expect_identical(tbl, new_tibble(list(a = 1, b = 2), foo = "bar"))
})

test_that("new_tibble() has a stable order of attributes", {
  # Relevant for hashes
  x <- structure(list(1), k = 1, names = "a", n = 2, l = 3)
  tbl <- new_tibble(x, names = "b", m = 4, k = 5)

  # Same as `vctrs::new_data_frame()`
  if (getRversion() >= "4.6.0") {
    order <- c("k", "l", "m", "names", "row.names", "class", "n")
  } else {
    order <- c("row.names", "k", "l", "m", "names", "class", "n")
  }
  expect_named(attributes(tbl), order)
})

test_that("new_tibble() doesn't modify its input", {
  col <- c(1, 2)
  foo <- c(3, 4)
  x <- structure(list(a = col), foo = foo, class = "bar")

  tbl <- new_tibble(x, baz = foo)
  tbl$a[[1]] <- 0
  names(tbl) <- "b"
  attr(tbl, "foo")[[1]] <- 0
  attr(tbl, "baz")[[1]] <- 0

  expect_identical(col, c(1, 2))
  expect_identical(foo, c(3, 4))
  expect_identical(
    x,
    structure(list(a = c(1, 2)), foo = c(3, 4), class = "bar")
  )

  tbl <- new_tibble(x)
  x[["a"]][[1]] <- 0
  expect_identical(tbl[["a"]], c(1, 2))
})

test_that("new_tibble checks", {
  scoped_lifecycle_errors()

  expect_identical(new_tibble(list(), nrow = 0), tibble())
  expect_identical(new_tibble(list(), nrow = 5), tibble(.rows = 5))
  expect_identical(
    new_tibble(list(a = 1:3, b = 4:6), nrow = 3),
    tibble(a = 1:3, b = 4:6)
  )
  expect_tibble_abort(
    new_tibble(1:3, nrow = 1),
    abort_new_tibble_must_be_list()
  )
  expect_tibble_abort(
    new_tibble(list(a = 1), nrow = -1),
    abort_new_tibble_nrow_must_be_nonnegative()
  )
  expect_tibble_abort(
    new_tibble(list(a = 1), nrow = "a"),
    abort_new_tibble_nrow_must_be_nonnegative()
  )
  expect_tibble_abort(
    new_tibble(list(a = 1), nrow = 1:2),
    abort_new_tibble_nrow_must_be_nonnegative()
  )
  expect_tibble_abort(
    new_tibble(list(a = 1), nrow = 2147483648),
    abort_new_tibble_nrow_must_be_nonnegative()
  )
  expect_tibble_abort(
    new_tibble(list(1), nrow = 1),
    abort_names_must_be_non_null()
  )
  expect_error(
    new_tibble(set_names(list(1), NA_character_), nrow = 1),
    NA
  )
  expect_error(
    new_tibble(set_names(list(1), ""), nrow = 1),
    NA
  )
  expect_error(
    new_tibble(list(a = 1, b = 2:3), nrow = 1),
    NA
  )
  expect_error(
    new_tibble(
      structure(list(a = 1, b = 2), row.names = .set_row_names(2)),
      nrow = 1
    ),
    NA
  )
})

test_that("validate_tibble() checks", {
  expect_tibble_abort(
    validate_tibble(new_tibble(list(a = 1, b = 2:3), nrow = 1)),
    abort_incompatible_size(
      1,
      c("a", "b"),
      1:2,
      "Requested with `nrow` argument"
    )
  )
})

test_that("output test", {
  expect_snapshot(error = TRUE, {
    new_tibble(1:3, nrow = 1)
    new_tibble(as.list(1:3))
  })
})

test_that("col_lengths() returns the size of each column", {
  x <- list(
    a = 1:3,
    b = NULL,
    data.frame(x = 1:2),
    d = matrix(1:4, 1),
    e = new_rcrd(list(x = 1:2)),
    f = as.POSIXlt(c("2020-01-01", "2020-01-02"), tz = "UTC"),
    g = list()
  )
  sizes <- c(a = 3L, b = 0L, 2L, d = 1L, e = 2L, f = 2L, g = 0L)
  expect_identical(col_lengths(x), sizes)
  expect_identical(col_lengths(x[-2]), sizes[-2])
  expect_identical(col_lengths(unname(x[-2])), unname(sizes[-2]))
  expect_identical(col_lengths(x[1:3]), sizes[1:3])
  expect_identical(col_lengths(list()), integer())
})

test_that("col_lengths() supports classed lists and arrays", {
  expect_identical(col_lengths(tibble(a = 1:2, b = 3:4)), c(a = 2L, b = 2L))
  expect_identical(
    col_lengths(vctrs::list_of(a = 1:2, b = 1L)),
    c(a = 2L, b = 1L)
  )
  expect_identical(
    col_lengths(structure(list(a = 1:2), class = c("foo", "list"))),
    c(a = 2L)
  )

  # Many columns
  x <- list(a = 1:2, b = 3:4, c = 5:6, d = 7:8, e = 9:10)
  sizes <- c(a = 2L, b = 2L, c = 2L, d = 2L, e = 2L)
  expect_identical(col_lengths(as_tibble(x)), sizes)
  expect_identical(col_lengths(vctrs::as_list_of(x)), sizes)
  expect_identical(
    col_lengths(structure(x, class = c("foo", "list"))),
    sizes
  )
  expect_identical(
    col_lengths(array(list(1, 1:2, 3, 4, 5, 6, 7, 8), c(2, 2, 2))),
    c(1L, 2L, 1L, 1L, 1L, 1L, 1L, 1L)
  )
})

test_that("col_lengths() fails for scalars and long vectors", {
  expect_error(
    col_lengths(list(a = 1, b = mean)),
    "`x` must be a vector",
    fixed = TRUE,
    class = "vctrs_error_scalar_type"
  )
  expect_error(
    col_lengths(list(a = 1, b = 2, c = 3, d = 4, e = mean)),
    "`x` must be a vector",
    fixed = TRUE,
    class = "vctrs_error_scalar_type"
  )

  # Compact sequences and 64-bit lengths are needed
  skip_if(getRversion() < "3.5.0")
  skip_if(.Machine$sizeof.pointer < 8)
  expect_error(col_lengths(list(a = 1:2^31)))
  expect_error(col_lengths(list(a = 1:(2^32 + 1))))
  expect_error(col_lengths(list(a = 1, b = 2, c = 3, d = 4, e = 1:2^31)))
  expect_error(col_lengths(list(1, 2, 3, 4, 1:(2^32 + 1))))
})

test_that("col_lengths() doesn't call the length() method of the list", {
  length_fails <- function(x) stop("length fails")
  vctrs::s3_register("base::length", "tibble_list_length_fails", length_fails)
  class <- c("tibble_list_length_fails", "list")

  x <- structure(list(a = 1:2), class = class)
  expect_identical(col_lengths(x), c(a = 2L))
  x <- structure(list(a = 1, b = 1, c = 1, d = 1, e = 1), class = class)
  expect_identical(col_lengths(x), c(a = 1L, b = 1L, c = 1L, d = 1L, e = 1L))
})

test_that("validate_tibble() doesn't call the length() method of columns", {
  length_fails <- function(x) stop("length fails")
  length_huge <- function(x) 2^33
  length_recursive <- function(x) nrow(as_tibble(list(v = x)))
  vctrs::s3_register("base::length", "tibble_length_fails", length_fails)
  vctrs::s3_register("base::length", "tibble_length_huge", length_huge)
  vctrs::s3_register(
    "base::length",
    "tibble_length_recursive",
    length_recursive
  )
  classes <- paste0("tibble_length_", c("fails", "huge", "recursive"))

  for (class in classes) {
    col <- structure(1:2, class = class)
    x <- new_tibble(list(a = col), nrow = 2)
    expect_silent(validate_tibble(x))
    x <- new_tibble(list(a = col, b = 1:2, c = 1:2, d = 1:2, e = col), nrow = 2)
    expect_silent(validate_tibble(x))
  }
})
