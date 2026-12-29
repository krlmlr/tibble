test_that("[.tbl_df supports subsetting with a logical matrix (#649)", {
  foo <- tibble(x = 1:10, y = 1:10, z = letters[1:10])

  m <- matrix(c(rep(FALSE, 8), rep(TRUE, 3), rep(FALSE, 19)), ncol = 3)
  expect_equal(foo[m], c(9, 10, 1))

  m <- matrix(c(rep(FALSE, 18), rep(TRUE, 3), rep(FALSE, 9)), ncol = 3)
  expect_error(foo[m], class = "vctrs_error_incompatible_type")
})

test_that("[<-.tbl_df supports subsetting with a logical matrix (#649)", {
  foo <- tibble(x = 1:10, y = 1:10, z = letters[1:10])

  m <- matrix(c(rep(FALSE, 8), rep(TRUE, 3), rep(FALSE, 19)), ncol = 3)
  foo[m] <- 1
  expect_equal(foo[m], c(1, 1, 1))

  expect_error(foo[m] <- 1:3)

  m <- matrix(c(rep(FALSE, 18), rep(TRUE, 3), rep(FALSE, 9)), ncol = 3)
  expect_snapshot(error = TRUE, {
    foo[m] <- 1
  })
})

test_that("[<-.tbl_df with logical matrix keeps class and attributes", {
  x <- new_tibble(
    list(a = c(1, NA), b = c(NA, 2), c = c("x", "y")),
    nrow = 2,
    foo = "bar",
    class = "my_tbl"
  )
  expected <- new_tibble(
    list(a = c(1, 0), b = c(0, 2), c = c("x", "y")),
    nrow = 2,
    foo = "bar",
    class = "my_tbl"
  )

  y <- x
  y[is.na(y)] <- 0
  expect_identical(y, expected)

  # No cell selected
  y[is.na(y)] <- 1
  expect_identical(y, expected)
})

test_that("[<-.tbl_df with logical matrix keeps row names if no cell is selected", {
  x <- tibble(a = 1:2)
  attr(x, "row.names") <- c("r1", "r2")

  y <- x
  y[matrix(FALSE, 2, 1)] <- 0L
  expect_identical(y, x)
})

test_that("logical matrix selects cells column by column", {
  foo <- tibble(a = 1:3, b = c(x = 4, y = 5, z = 6), c = 7:9)

  m <- matrix(c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE), 3)
  expect_identical(foo[m], c(1L, 3L, 8L, 9L))
  expect_identical(foo[!m], c(2, 4, 5, 6, 7))
  expect_identical(foo[m | TRUE], as.numeric(1:9))
  expect_identical(foo[m & FALSE], vctrs::unspecified())
})

test_that("missing values in a logical matrix are ignored", {
  foo <- tibble(a = 1:3, b = 4:6)

  m <- matrix(c(NA, TRUE, FALSE, NA, NA, NA), ncol = 2)
  expect_identical(foo[m], 2L)
  expect_identical(foo[matrix(NA, 3, 2)], vctrs::unspecified())

  bar <- foo
  bar[m] <- 0L
  expect_identical(bar, tibble(a = c(1L, 0L, 3L), b = 4:6))

  bar <- foo
  bar[matrix(NA, 3, 2)] <- 0L
  expect_identical(bar, foo)
})

test_that("logical matrix works with zero rows or columns", {
  no_rows <- tibble(a = integer(), b = character())
  no_cols <- tibble(.rows = 3)
  nothing <- tibble()

  expect_identical(no_rows[matrix(NA, 0, 2)], vctrs::unspecified())
  expect_identical(no_cols[matrix(NA, 3, 0)], vctrs::unspecified())
  expect_identical(nothing[matrix(NA, 0, 0)], vctrs::unspecified())

  x <- no_rows
  x[matrix(NA, 0, 2)] <- 1
  expect_identical(x, no_rows)

  x <- no_cols
  x[matrix(NA, 3, 0)] <- 1
  expect_identical(x, no_cols)
})

test_that("dimnames of a logical matrix are ignored", {
  foo <- tibble(a = 1:2, b = c("x", "y"))
  dimnames <- list(c("r1", "r2"), c("m1", "m2"))

  m <- matrix(c(TRUE, TRUE, FALSE, FALSE), 2, dimnames = dimnames)
  expect_identical(foo[m], 1:2)

  bar <- foo
  bar[m] <- 0L
  expect_identical(bar, tibble(a = c(0L, 0L), b = c("x", "y")))

  # The error message shows the names of the tibble
  expect_snapshot(error = TRUE, {
    foo[m | TRUE]
  })
  expect_snapshot(error = TRUE, {
    foo[m | TRUE] <- 0L
  })
})

test_that("logical matrix must be bare and have the right dimensions", {
  foo <- tibble(a = 1:2, b = 3:4)

  expect_snapshot(error = TRUE, {
    foo[matrix(1, 2, 2)]
  })
  expect_snapshot(error = TRUE, {
    foo[structure(matrix(TRUE, 2, 2), class = "foo")]
  })
  expect_snapshot(error = TRUE, {
    foo[matrix(TRUE, 1, 2)]
  })
  expect_snapshot(error = TRUE, {
    foo[matrix(TRUE, 2, 3)] <- 1L
  })
})

test_that("logical matrix works with duplicate, empty, and missing names", {
  m <- matrix(c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE), 2)

  foo <- new_tibble(list(1:2, 3:4, 5:6), names = c("a", "a", "a"))
  expect_identical(foo[m], c(1L, 6L))

  foo <- new_tibble(list(1:2, 3:4, 5:6), names = c("", NA, ""))
  expect_identical(foo[m], c(1L, 6L))

  foo[m] <- 0L
  expect_identical(
    foo,
    new_tibble(list(c(0L, 2L), 3:4, c(5L, 0L)), names = c("", NA, ""))
  )
})

test_that("logical matrix works with columns that aren't atomic vectors", {
  m <- matrix(c(TRUE, FALSE, FALSE, TRUE), 2)

  foo <- tibble(a = list(1, 2), b = list("a", "b"))
  expect_identical(foo[m], list(1, "b"))

  foo <- tibble(a = tibble(k = 1:2), b = tibble(k = 3:4, l = 5:6))
  expect_identical(unname(as.list(foo[m])), list(c(1L, 4L), c(NA, 6L)))

  foo <- tibble(a = matrix(1:4, 2), b = matrix(5:8, 2))
  expect_identical(foo[m], matrix(c(1L, 6L, 3L, 8L), 2))

  rcrd <- vctrs::new_rcrd(list(k = 1:2))
  foo <- tibble(a = rcrd, b = rcrd)
  foo[m] <- vctrs::new_rcrd(list(k = 0L))
  expect_identical(foo$a, vctrs::new_rcrd(list(k = c(0L, 2L))))
  expect_identical(foo$b, vctrs::new_rcrd(list(k = c(1L, 0L))))

  foo <- tibble(a = factor(c("x", "y")), b = factor(c("y", "z")))
  expect_identical(foo[m], factor(c("x", "z"), levels = c("x", "y", "z")))
})

test_that("subsetting and assignment with a logical matrix keep the input", {
  foo <- tibble(a = c(1, NA), b = c(NA, 2))
  m <- is.na(foo)

  bar <- foo
  bar[m] <- 0
  bar[!m]

  expect_identical(foo, tibble(a = c(1, NA), b = c(NA, 2)))
  expect_identical(m, is.na(foo))
})

test_that("logical matrix extracts columns without the methods of a subclass", {
  foo <- new_tibble(list(a = 1:2, b = 3:4), class = "tibble_sticky")

  # Always keeps the first column
  rlang::local_bindings(
    `[.tibble_sticky` = function(x, i, ...) {
      if (is.matrix(i)) {
        return(NextMethod())
      }
      new_tibble(unclass(x)[union(1L, i)], class = "tibble_sticky")
    },
    .env = rlang::global_env()
  )

  m <- matrix(c(FALSE, FALSE, FALSE, TRUE), 2)
  expect_identical(foo[m], 4L)
})
