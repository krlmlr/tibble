test_that("as.data.frame()", {
  df <- data.frame(a = 1:3)
  expect_identical(as.data.frame(as_tibble(df)), df)
})

test_that("as.data.frame() strips inner names (#837)", {
  tbl <- tibble(a = c(b = 1:3))
  expect_identical(as.data.frame(tbl)$a, 1:3)
})

test_that("as.data.frame() keeps inner names for lists (#837)", {
  tbl <- tibble(a = list(b = 1:3))
  expect_identical(as.data.frame(tbl)$a, list(b = 1:3))
})

test_that("as.data.frame() keeps inner names for records", {
  tbl <- tibble(x = new_rcrd(list(a = 1:3)))
  expect_identical(as.data.frame(tbl)$x, new_rcrd(list(a = 1:3)))
})

test_that("as.data.frame() keeps zero-column data frames and matrices (#970)", {
  tbl <- tibble(x = 1:2, y = new_tibble(list(), nrow = 2))
  expect_identical(as.data.frame(tbl)$y, tbl$y)

  mat <- tibble(x = 1:2, y = matrix(integer(), nrow = 2))
  expect_identical(as.data.frame(mat)$y, mat$y)
})

test_that("as.data.frame() strips names of vectors with attributes", {
  tbl <- tibble(
    fct = factor(c(a = "x", b = "y")),
    date = as.Date(c(a = "2020-01-01", b = "2020-01-02")),
    lst = I(list(a = 1, b = 2)),
    lst_of = vctrs::list_of(a = 1, b = 2)
  )

  expect_identical(
    unclass(as.data.frame(tbl)),
    structure(
      list(
        fct = factor(c("x", "y")),
        date = as.Date(c("2020-01-01", "2020-01-02")),
        lst = I(list(1, 2)),
        lst_of = vctrs::list_of(1, 2)
      ),
      row.names = 1:2
    )
  )
})

test_that("as.data.frame() strips row names of data frames and matrices", {
  tbl <- tibble(
    df = data.frame(x = 1:2, row.names = c("a", "b")),
    mat = matrix(1:4, 2, dimnames = list(c("a", "b"), c("x", "y")))
  )
  df <- as.data.frame(tbl)

  expect_identical(df$df, data.frame(x = 1:2))
  expect_identical(df$mat, matrix(1:4, 2, dimnames = list(NULL, c("x", "y"))))
})

test_that("as.data.frame() drops subclasses and row names, keeps attributes", {
  tbl <- new_tibble(list(a = c(x = 1L, y = 2L)), foo = "bar", class = "sub")
  attr(tbl, "row.names") <- c("u", "v")
  tbl_copy <- unserialize(serialize(tbl, NULL))

  df <- as.data.frame(tbl)
  expect_identical(df, structure(data.frame(a = 1:2), foo = "bar"))
  expect_identical(.row_names_info(df), -2L)

  # The input is not modified
  expect_identical(tbl, tbl_copy)
})

test_that("as.data.frame() has compact row names for zero rows", {
  row_names_info <- function(x) .row_names_info(as.data.frame(x), 0L)

  expect_identical(row_names_info(tibble(a = integer())), c(NA, 0L))
  expect_identical(row_names_info(tibble()), c(NA, 0L))
  expect_identical(row_names_info(tibble(.rows = 3)), c(NA, -3L))
})

test_that("as.data.frame() repairs invalid tibbles", {
  tbl <- new_tibble(list(a = 1, b = c(x = 2), c = NULL, d = 1:3), nrow = 3)
  expect_identical(
    as.data.frame(tbl),
    data.frame(a = c(1, 1, 1), b = c(2, 2, 2), d = 1:3)
  )

  expect_identical(
    as.data.frame(new_tibble(list(a = NULL, b = integer()), nrow = 0)),
    data.frame(b = integer())
  )

  expect_error(
    as.data.frame(new_tibble(list(a = 1:2), nrow = 3)),
    class = "tibble_error_assign_incompatible_size"
  )
  expect_error(
    as.data.frame(new_tibble(list(a = quote(x)), nrow = 1)),
    class = "tibble_error_assign_vector"
  )
})

test_that("as.data.frame() fails for tibbles without names", {
  tbl <- new_tibble(list(a = 1:2), nrow = 2)
  attr(tbl, "names") <- NULL
  expect_error(as.data.frame(tbl))
})

test_that("as.data.frame() returns an S3 object for S4 objects", {
  tbl <- asS4(tibble(a = c(x = 1)))
  expect_true(isS4(tbl))

  expect_warning(df <- as.data.frame(tbl), "S4")
  expect_false(isS4(df))
  expect_identical(df, data.frame(a = 1))
})

test_that("as.data.frame() keeps records next to other columns", {
  rcrd <- new_rcrd(list(a = 1:2, b = c("x", "y")))
  tbl <- tibble(x = c(u = 1, v = 2), rcrd = rcrd, y = c(u = 3, v = 4))
  df <- as.data.frame(tbl)

  expect_identical(df$x, c(1, 2))
  expect_identical(df$rcrd, rcrd)
  expect_identical(df$y, c(3, 4))
})

test_that("as.data.frame() supports POSIXlt", {
  time <- as.POSIXlt(c("2020-01-01", "2020-01-02"), tz = "UTC")
  # tibble() converts to POSIXct
  tbl <- new_tibble(list(time = time), nrow = 2)
  df <- as.data.frame(tbl)

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_s3_class(df$time, "POSIXlt")
  expect_identical(format(df$time), c("2020-01-01", "2020-01-02"))
})

test_that("as.data.frame() keeps nested tibbles", {
  inner <- tibble(b = c(x = 1L, y = 2L))
  df <- as.data.frame(tibble(a = 1:2, inner = inner))

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_identical(df$inner, inner)
})

test_that("as.data.frame() supports grouped data frames as columns", {
  skip_if_not_installed("dplyr")

  inner <- dplyr::group_by(tibble(g = c(1, 1, 2)), g)
  df <- as.data.frame(tibble(a = 1:3, inner = inner))

  expect_s3_class(df, "data.frame", exact = TRUE)
  expect_identical(df$inner, inner)
})

test_that("names<-() strips attributes from the names", {
  tbl <- new_tibble(list(a = 1, b = 2), foo = "bar", class = "sub")
  tbl_copy <- unserialize(serialize(tbl, NULL))
  expected <- new_tibble(list(c = 1, d = 2), foo = "bar", class = "sub")

  renamed <- tbl
  names(renamed) <- structure(c(x = "c", y = "d"), foo = "bar", class = "baz")
  expect_identical(renamed, expected)
  expect_null(attributes(attr(renamed, "names")))

  # The input is not modified
  expect_identical(tbl, tbl_copy)
})

test_that("names<-() is deprecated for factors", {
  scoped_lifecycle_warnings()

  tbl <- tibble(a = 1, b = 2)
  expect_warning(
    names(tbl) <- factor(c("d", "c")),
    class = "lifecycle_warning_deprecated"
  )
  expect_identical(tbl, tibble(d = 1, c = 2))
})

test_that("names<-() checks the length without dispatch", {
  scoped_lifecycle_warnings()
  rlang::local_bindings(
    length.tibble_test_names = function(x) 2L,
    .env = globalenv()
  )

  tbl <- tibble(a = 1, b = 2)
  expect_warning(
    expect_warning(
      names(tbl) <- structure("c", class = "tibble_test_names"),
      class = "lifecycle_warning_deprecated"
    ),
    class = "lifecycle_warning_deprecated"
  )
  expect_identical(names(tbl), c("c", NA))
})

test_that("names<-()", {
  new_tbl <- function(...) {
    data <- list(1, "b")
    names(data) <- c(...)
    new_tibble(data, nrow = 1)
  }

  set_tbl_names <- function(names) {
    tbl_copy <- new_tbl("a", "b")
    names(tbl_copy) <- names
    tbl_copy
  }

  expect_equal(set_tbl_names(c("c", "d")), new_tbl("c", "d"))

  scoped_lifecycle_warnings()

  if (!is_rstudio()) {
    suppressWarnings(
      expect_warning(
        set_tbl_names(NULL),
        class = "lifecycle_warning_deprecated"
      )
    )
  }

  # Two warnings, require testthat > 2.3.2:
  suppressWarnings(
    expect_warning(
      expect_identical(set_tbl_names("c"), new_tbl("c", NA_character_)),
      class = "lifecycle_warning_deprecated"
    )
  )

  expect_warning(
    expect_identical(set_tbl_names(letters[3:5]), new_tbl("c", "d")),
    class = "lifecycle_warning_deprecated"
  )

  expect_warning(
    expect_identical(set_tbl_names(3:4), new_tbl(3:4)),
    class = "lifecycle_warning_deprecated"
  )
})

test_that("output test", {
  skip_if_not_installed("testthat", "3.0.0.9000")

  expect_snapshot({
    df <- tibble(a = 1, b = 2)

    names(df) <- NULL
    names(df) <- "c"
    names(df) <- c("..1", "..2")
  })
})
