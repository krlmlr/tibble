# [ -----------------------------------------------------------------------

test_that("[ never drops", {
  mtcars2 <- as_tibble(mtcars)

  expect_s3_class(mtcars2[, 1], "data.frame")
  expect_s3_class(mtcars2[, 1], "tbl_df")
  expect_equal(mtcars2[, 1], mtcars2[1])
})

test_that("[ retains class", {
  mtcars2 <- as_tibble(mtcars)

  expect_identical(class(mtcars2), class(mtcars2[1:5, ]))
  expect_identical(class(mtcars2), class(mtcars2[, 1:5]))
  expect_identical(class(mtcars2), class(mtcars2[1:5, 1:5]))
})

test_that("[ and as_tibble commute", {
  mtcars2 <- as_tibble(mtcars)
  expect_identical(mtcars2, as_tibble(mtcars))
  expect_identical(mtcars2[], remove_rownames(as_tibble(mtcars[])))
  expect_identical(mtcars2[1:5, ], remove_rownames(as_tibble(mtcars[1:5, ])))
  expect_identical(mtcars2[, 1:5], remove_rownames(as_tibble(mtcars[, 1:5])))
  expect_equal(mtcars2[1:5, 1:5], remove_rownames(as_tibble(mtcars[1:5, 1:5])))
  expect_identical(mtcars2[1:5], remove_rownames(as_tibble(mtcars[1:5])))
})

test_that("[ with 0 cols creates correct row names (#656)", {
  zero_row <- as_tibble(trees)[, 0]
  expect_s3_class(zero_row, "tbl_df")
  expect_equal(nrow(zero_row), 31)
  expect_equal(ncol(zero_row), 0)

  expect_identical(zero_row, as_tibble(trees)[0])
})

test_that("[ with 0 cols returns correct number of rows", {
  trees_tbl <- as_tibble(trees)
  nrow_trees <- nrow(trees_tbl)

  expect_equal(nrow(trees_tbl[0]), nrow_trees)
  expect_equal(nrow(trees_tbl[, 0]), nrow_trees)

  expect_equal(nrow(trees_tbl[, 0][1:10, ]), 10)
  expect_equal(nrow(trees_tbl[0][1:10, ]), 10)
  expect_equal(nrow(trees_tbl[1:10, ][, 0]), 10)
  expect_equal(nrow(trees_tbl[1:10, ][0]), 10)
  expect_equal(nrow(trees_tbl[1:10, 0]), 10)

  expect_equal(nrow(trees_tbl[, 0][-(1:10), ]), nrow_trees - 10)
  expect_equal(nrow(trees_tbl[0][-(1:10), ]), nrow_trees - 10)
  expect_equal(nrow(trees_tbl[-(1:10), ][, 0]), nrow_trees - 10)
  expect_equal(nrow(trees_tbl[-(1:10), ][0]), nrow_trees - 10)
  expect_equal(nrow(trees_tbl[-(1:10), 0]), nrow_trees - 10)
})

test_that("[ with '0' for rows works correctly (#1636)", {
  simple_tbl <- tibble(a = 1:3)
  simple_df <- data.frame(a = 1:3)

  expect_identical(
    suppressWarnings(simple_tbl["0", ]),
    as_tibble(simple_df["0", , drop = FALSE])
  )
  expect_identical(
    suppressWarnings(simple_tbl[as.character(0:1), ]),
    as_tibble(simple_df[as.character(0:1), , drop = FALSE])
  )
  expect_identical(
    suppressWarnings(simple_tbl[as.character(-1:0), ]),
    as_tibble(simple_df[as.character(-1:0), , drop = FALSE])
  )
})

test_that("[ with explicit NULL works as expected (#696)", {
  trees_tbl <- as_tibble(trees)

  expect_identical(trees_tbl[NULL], trees_tbl[0])
  expect_identical(trees_tbl[, NULL], trees_tbl[, 0])
  expect_identical(trees_tbl[NULL, ], trees_tbl[0, ])
  expect_identical(trees_tbl[NULL, NULL], tibble())
})

test_that("[.tbl_df is careful about names (#1245)", {
  foo <- tibble(x = 1:10, y = 1:10)

  expect_error(
    foo["z"],
    class = "vctrs_error_subscript_oob"
  )
  expect_error(
    foo[c("x", "y", "z")],
    class = "vctrs_error_subscript_oob"
  )

  expect_error(
    foo[, "z"],
    class = "vctrs_error_subscript_oob"
  )
  expect_error(
    foo[, c("x", "y", "z")],
    class = "vctrs_error_subscript_oob"
  )

  verify_errors({
    foo <- tibble(x = 1:10, y = 1:10)
    expect_error(
      foo[c("x", "y", "z")],
      class = "vctrs_error_subscript_oob"
    )
    expect_error(
      foo[c("w", "x", "y", "z")],
      class = "vctrs_error_subscript_oob"
    )
  })
})

test_that("[.tbl_df is careful about column indexes (#83)", {
  verify_errors({
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    expect_identical(foo[1:3], foo)

    expect_error(
      foo[0.5],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[1:5],
      class = "vctrs_error_subscript_oob"
    )

    expect_error(
      foo[-1:1],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[c(-1, 1)],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[c(-1, NA)],
      class = "vctrs_error_subscript_type"
    )

    expect_error(
      foo[-4],
      class = "vctrs_error_subscript_oob"
    )
    expect_error(
      foo[c(1:3, NA)],
      class = "vctrs_error_subscript_type"
    )

    expect_error(foo[as.matrix(1)])

    expect_error(foo[array(1, dim = c(1, 1, 1))])
  })
})

test_that("[.tbl_df is careful about column flags (#83)", {
  verify_errors({
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    expect_identical(foo[TRUE], foo)
    expect_identical(foo[c(TRUE, TRUE, TRUE)], foo)
    expect_identical(foo[FALSE], foo[integer()])
    expect_identical(foo[c(FALSE, TRUE, FALSE)], foo[2])

    expect_error(
      foo[c(TRUE, TRUE)],
      class = "vctrs_error_subscript_size"
    )
    expect_error(
      foo[c(TRUE, TRUE, FALSE, FALSE)],
      class = "vctrs_error_subscript_size"
    )
    expect_error(
      foo[c(TRUE, TRUE, NA)],
      class = "vctrs_error_subscript_type"
    )

    expect_tibble_abort(
      foo[as.matrix(TRUE)],
      abort_subset_matrix_must_have_same_dimensions(quote(as.matrix(TRUE)))
    )
    expect_error(
      foo[array(TRUE, dim = c(1, 1, 1))],
      class = "vctrs_error_subscript_type"
    )
  })
})

test_that("[.tbl_df rejects unknown column indexes (#83)", {
  verify_errors({
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    expect_error(
      foo[list(1:3)],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[as.list(1:3)],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[factor(1:3)],
      class = "vctrs_error_subscript_oob"
    )
    expect_error(
      foo[Sys.Date()],
      class = "vctrs_error_subscript_type"
    )
    expect_error(
      foo[Sys.time()],
      class = "vctrs_error_subscript_type"
    )
  })
})

test_that("[.tbl_df supports character subsetting (#312)", {
  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_identical(foo[as.character(2:4), ], foo[2:4, ])

  scoped_lifecycle_silence()

  expect_identical(foo[as.character(9:12), ], foo[c(9:10, NA, NA), ])
  expect_identical(
    foo[letters, ],
    foo[rlang::rep_along(letters, NA_integer_), ]
  )
  expect_identical(foo["9a", ], foo[NA_integer_, ])
})

test_that("[.tbl_df emits lifecycle warnings with invalid character subsetting", {
  scoped_lifecycle_errors()

  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_error(foo[as.character(9:12), ])
  expect_error(foo[letters, ])
  expect_error(foo["9a", ])
})

test_that("[.tbl_df supports integer subsetting (#312)", {
  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_identical(foo[2:4, ], as_tibble(as.data.frame(foo)[2:4, ]))
  expect_identical(foo[-3:-5, ], foo[c(1:2, 6:10), ])

  scoped_lifecycle_silence()

  expect_identical(foo[9:12, ], foo[c(9:10, NA, NA), ])
  expect_identical(foo[-(9:12), ], foo[1:8, ])
})

test_that("[.tbl_df emits lifecycle warnings with invalid integer subsetting", {
  scoped_lifecycle_errors()

  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_error(foo[9:12, ])
  expect_error(foo[-(9:12), ])
})

test_that("[.tbl_df supports character subsetting if row names are present (#312)", {
  foo <- as_tibble(mtcars, rownames = NA)
  idx <- function(x) rownames(mtcars)[x]

  expect_identical(foo[idx(2:4), ], foo[2:4, ])
  expect_identical(foo[idx(-3:-5), ], foo[-3:-5, ])
  expect_identical(foo[idx(29:34), ], foo[c(29:32, NA, NA), ])

  scoped_lifecycle_silence()

  expect_identical(
    foo[letters, ],
    foo[rlang::rep_along(letters, NA_integer_), ]
  )
  expect_identical(foo["9a", ], foo[NA_integer_, ])
})

test_that("[.tbl_df emits lifecycle warnings with invalid character subsetting", {
  scoped_lifecycle_errors()

  foo <- as_tibble(mtcars, rownames = NA)
  idx <- function(x) rownames(mtcars)[x]

  expect_error(foo[letters, ])
  expect_error(foo["9a", ])
})

test_that("[.tbl_df supports logical subsetting (#318)", {
  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_identical(foo[c(FALSE, rep(TRUE, 3), rep(F, 6)), ], foo[2:4, ])
  expect_identical(foo[TRUE, ], foo)
  expect_identical(foo[FALSE, ], foo[0L, ])

  expect_error(foo[c(TRUE, FALSE), ], class = "vctrs_error_subscript_size")
})

test_that("[.tbl_df is no-op if args missing", {
  expect_identical(df_all[], df_all)
})

test_that("[.tbl_df supports drop argument (#311)", {
  expect_identical(df_all[, 2, drop = TRUE], df_all[[2]])
  expect_identical(df_all[1, 2, drop = TRUE], df_all[[2]][[1]])
  expect_identical(df_all[1, , drop = TRUE], df_all[1, , ])
})

test_that("[.tbl_df ignores drop argument (with warning) without j argument (#307)", {
  expect_warning(expect_identical(df_all[1, drop = TRUE], df_all[1]))
})

test_that("[.tbl_df emits errors with matrix row subsetting (#760)", {
  scoped_lifecycle_errors()

  foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
  expect_error(foo[matrix(1:2, ncol = 2), ])
  expect_error(foo[matrix(rep(TRUE, 10), ncol = 2), ])
})


test_that("[.tbl_df is careful about attributes (#155)", {
  df <- tibble(x = 1:2, y = x)
  attr(df, "along for the ride") <- "still here"

  expect_identical(attr(df[names(df)], "along for the ride"), "still here")
  expect_identical(attr(df["x"], "along for the ride"), "still here")
  expect_identical(attr(df[1:2], "along for the ride"), "still here")
  expect_identical(attr(df[2], "along for the ride"), "still here")
  expect_identical(attr(df[c(TRUE, FALSE)], "along for the ride"), "still here")
  expect_identical(attr(df[, names(df)], "along for the ride"), "still here")
  expect_identical(attr(df[, "x"], "along for the ride"), "still here")
  expect_identical(attr(df[, 1:2], "along for the ride"), "still here")
  expect_identical(attr(df[, 2], "along for the ride"), "still here")
  expect_identical(
    attr(df[, c(TRUE, FALSE)], "along for the ride"),
    "still here"
  )
  expect_identical(attr(df[1, names(df)], "along for the ride"), "still here")
  expect_identical(attr(df[1, "x"], "along for the ride"), "still here")
  expect_identical(attr(df[1, 1:2], "along for the ride"), "still here")
  expect_identical(attr(df[1, 2], "along for the ride"), "still here")
  expect_identical(
    attr(df[1, c(TRUE, FALSE)], "along for the ride"),
    "still here"
  )

  expect_identical(attr(df[1:2, ], "along for the ride"), "still here")
  expect_identical(attr(df[-1, ], "along for the ride"), "still here")

  expect_identical(attr(df[,], "along for the ride"), "still here")
  expect_identical(attr(df[], "along for the ride"), "still here")
})

# [[ ----------------------------------------------------------------------

test_that("[[.tbl_df ignores exact argument", {
  foo <- tibble(x = 1:10, y = 1:10)
  expect_warning(foo[["x"]], NA)
  expect_warning(foo[["x", exact = FALSE]], "ignored")
  expect_identical(getElement(foo, "y"), 1:10)
})

test_that("[[.tbl_df supports symbols (#691)", {
  foo <- tibble(x = 1:10, y = 1:10)
  expect_identical(foo[[quote(x)]], 1:10)
})

test_that("[[.tbl_df throws error with NA index", {
  verify_errors({
    foo <- tibble(x = 1:10, y = 1:10)
    expect_error(foo[[NA]])
    expect_error(foo[[NA_integer_]])
    expect_error(foo[[NA_real_]])
    expect_error(foo[[NA_character_]])
  })
})

test_that("[[ returns NULL if name doesn't exist", {
  scoped_lifecycle_silence()

  df <- tibble(x = 1)
  expect_null(df[["y"]])
  expect_null(df[[1, "y"]])
})

test_that("[[ drops inner names only with double subscript (#681)", {
  a <- c(x = 1)
  b <- data.frame(bb = 1, row.names = "y")
  c <- matrix(1, dimnames = list(rows = "z", cols = "cc"))

  df <- tibble(a, b = b, c)
  expect_identical(df[["a"]], a)
  expect_identical(df[[1, "a"]], 1)
  expect_identical(df[["b"]], b)
  expect_identical(df[[1, "b"]], data.frame(bb = 1))
  expect_identical(df[["c"]], c)
  expect_null(rownames(df[[1, "c"]]))

  df <- tibble(x = new_rcrd(list(a = 1:3)))
  expect_identical(df[[1, "x"]], new_rcrd(list(a = 1L)))
})

test_that("can use two-dimensional indexing with [[", {
  trees2 <- as_tibble(trees)
  expect_equal(trees2[[1, 2]], trees[[1, 2]])
  expect_equal(trees2[[2, 3]], trees[[2, 3]])
})

test_that("can use two-dimensional indexing with matrix and data frame columns (#440)", {
  df <- tibble::tibble(
    x = 1:3,
    y = matrix(9:1, ncol = 3),
    z = tibble::tibble(a = 1:3, b = 3:1)
  )

  expect_identical(df[[1, "y"]], df[1, ]$y)
  expect_identical(df[[1, "z"]], df[1, ]$z)
})

test_that("can use classed character indexes (#778)", {
  df <- tibble::tibble(a = 1:3, b = LETTERS[1:3])

  expect_identical(df[mychr(letters[1:2])], df)
  expect_identical(df[[mychr("a")]], df[["a"]])
  expect_null(df[[mychr("c")]])

  expect_silent(df[mychr(letters[1:2])] <- df)
  expect_silent(df[mychr(letters[3:4])] <- df)
  expect_silent(df[[mychr("c")]] <- 1)
  expect_silent(df[[mychr("a")]] <- df[["a"]])
})

test_that("can use classed integer indexes (#778)", {
  df <- tibble::tibble(a = 1:3, b = LETTERS[1:3])

  expect_identical(df[myint(1:3), myint(1:2)], df)
  expect_identical(df[[myint(2)]], df[[2]])

  expect_silent(df[myint(1:2)] <- df)
  expect_silent(df[myint(3:4)] <- list(c = 4, d = 5))
  expect_silent(df[[myint(2)]] <- df[[2]])
  expect_silent(df[[myint(3)]] <- 1)
})

test_that("can use classed logical indexes (#778)", {
  df <- tibble::tibble(a = 1:3, b = LETTERS[1:3])

  expect_identical(df[mylgl(TRUE), mylgl(TRUE)], df)

  expect_silent(df[mylgl(TRUE), ] <- df)
  expect_silent(df[mylgl(TRUE), mylgl(TRUE)] <- df)
})

# $ -----------------------------------------------------------------------

test_that("$ throws warning if name doesn't exist", {
  df <- tibble(x = 1)
  expect_warning(
    expect_null(df$y),
    "Unknown or uninitialised column: `y`",
    fixed = TRUE
  )
})

test_that("$ doesn't do partial matching", {
  df <- tibble(partial = 1)
  expect_warning(
    expect_null(df$p),
    "Unknown or uninitialised column: `p`",
    fixed = TRUE
  )
  expect_warning(
    expect_null(df$part),
    "Unknown or uninitialised column: `part`",
    fixed = TRUE
  )
  expect_error(df$partial, NA)
})

# [[<- --------------------------------------------------------------------

test_that("[[<-.tbl_df with two indexes assigns", {
  df <- tibble(x = 1:2, y = x)
  df[[1, "x"]] <- 3
  expect_identical(df, tibble(x = 3:2, y = 1:2))
  df[[2, 2]] <- 0
  expect_identical(df, tibble(x = 3:2, y = 1:0))
})

test_that("[[<-.tbl_df can update and add columns (#748)", {
  df <- tibble(x = 1:2, y = x)
  df[["x"]] <- 3:4
  expect_identical(df, tibble(x = 3:4, y = 1:2))
  df[["w"]] <- 5:6
  expect_identical(df, tibble(x = 3:4, y = 1:2, w = 5:6))
})

test_that("[[<-.tbl_df can remove columns (#666)", {
  df <- tibble(x = 1:2, y = x)
  df[["x"]] <- NULL
  expect_identical(df, tibble(y = 1:2))
  df[["z"]] <- NULL
  expect_identical(df, tibble(y = 1:2))
})

test_that("[[<-.tbl_df requires scalar, positive if numeric", {
  df <- tibble(x = 1:2, y = x)
  expect_error(df[[c("x", "y")]] <- 1, class = "vctrs_error_subscript_type")
  expect_error(df[[1:2]] <- 1, class = "vctrs_error_subscript_type")
  expect_error(df[[-1]] <- 1, class = "vctrs_error_subscript_type")
})

test_that("[[<-.tbl_df supports symbols (#691)", {
  foo <- tibble(x = 1:10, y = 1:10)
  foo[[quote(x)]] <- 10:1
  expect_identical(foo$x, 10:1)
})

# [<- ---------------------------------------------------------------------

test_that("[<-.tbl_df can remove columns", {
  df <- tibble(x = 1:2, y = x)
  df["x"] <- NULL
  expect_identical(df, tibble(y = 1:2))

  df <- tibble(x = 1:2, y = x)
  df[, "x"] <- NULL
  expect_identical(df, tibble(y = 1:2))

  df <- tibble(x = 1:2, y = x, z = y)
  df[, c("x", "z")] <- NULL
  expect_identical(df, tibble(y = 1:2))

  df["z"] <- NULL
  expect_identical(df, tibble(y = 1:2))
})

test_that("[<-.tbl_df throws an error with duplicate indexes (#658)", {
  verify_errors({
    df <- tibble(x = 1:2, y = x)
    expect_tibble_abort(
      df[c(1, 1)] <- 3,
      abort_assign_duplicate_column_subscript(c(1, 1))
    )
    expect_tibble_abort(
      df[, c(1, 1)] <- 3,
      abort_assign_duplicate_column_subscript(c(1, 1))
    )
    expect_tibble_abort(
      df[c(1, 1), ] <- 3,
      abort_assign_duplicate_row_subscript(c(1, 1))
    )
  })
})

test_that("[<-.tbl_df supports adding new rows with [i, j] (#651)", {
  df <- tibble(x = 1:2, y = x)
  df[3, "x"] <- 3
  expect_identical(df, tibble(x = 1:3, y = c(1:2, NA)))
  expect_false(has_rownames(df))
})

test_that("[<-.tbl_df supports adding new columns with [i, j] (#651)", {
  df <- tibble(x = 1:2, y = x)
  df[2, "z"] <- 3
  expect_identical(df, tibble(x = 1:2, y = x, z = c(NA, 3)))
  expect_false(has_rownames(df))
})

test_that("[<-.tbl_df supports adding new rows and columns with [i, j] (#651)", {
  df <- tibble(x = 1:2, y = x)
  df[3, "z"] <- 3
  expect_identical(df, tibble(x = c(1:2, NA), y = x, z = c(NA, NA, 3)))
  expect_false(has_rownames(df))
})

test_that("[<-.tbl_df supports negative subsetting", {
  df <- tibble(x = 1:3, y = x, z = y)
  df[2:3, 2:3] <- 0:-1
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))

  df <- tibble(x = 1:3, y = x, z = y)
  df[-1, 2:3] <- 0:-1
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))

  df <- tibble(x = 1:3, y = x, z = y)
  df[2:3, -1] <- 0:-1
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))

  df <- tibble(x = 1:3, y = x, z = y)
  df[2:3, -1] <- list(0:-1, 0:-1)
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))

  df <- tibble(x = 1:3, y = x, z = y)
  df[-1, -1] <- 0:-1
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))

  df <- tibble(x = 1:3, y = x, z = y)
  df[-1, -1] <- list(0:-1, 0:-1)
  expect_equal(df, tibble(x = 1:3, y = 1:-1, z = 1:-1))
})

test_that("[<-.tbl_df supports adding duplicate columns", {
  df <- tibble(x = 1:2)
  df[2] <- tibble(x = 3:4)
  expect_identical(df, tibble(x = 1:2, x = 3:4, .name_repair = "minimal"))
})


test_that("[<-.tbl_df supports matrix on the RHS (#762)", {
  df <- tibble(x = 1:4, y = letters[1:4])
  df[1:2] <- matrix(8:1, ncol = 2)
  expect_identical(df, tibble(x = 8:5, y = 4:1))

  df <- tibble(x = 1:4, y = letters[1:4])
  df[1:2] <- array(4:1, dim = c(4, 1, 1))
  expect_identical(df, tibble(x = 4:1, y = 4:1))

  df <- tibble(x = 1:4, y = letters[1:4])
  df[1:2] <- array(8:1, dim = c(4, 2, 1))
  expect_identical(df, tibble(x = 8:5, y = 4:1))

  df <- tibble(x = 1:4, y = letters[1:4])
  expect_tibble_abort(
    df[1:3, 1:2] <- matrix(6:1, ncol = 2),
    abort_assign_incompatible_type(
      df,
      as.data.frame(matrix(6:1, ncol = 2)),
      2,
      quote(matrix(6:1, ncol = 2)),
      tryCatch(vctrs::vec_assign(letters, 1:3, 3:1), error = identity)
    )
  )
  expect_tibble_abort(
    df[1:2] <- array(8:1, dim = c(2, 1, 4)),
    abort_need_rhs_vector_or_null(quote(array(8:1, dim = c(2, 1, 4))))
  )
  expect_tibble_abort(
    df[1:2] <- array(8:1, dim = c(4, 1, 2)),
    abort_need_rhs_vector_or_null(quote(array(8:1, dim = c(4, 1, 2))))
  )
})

test_that("[<- with explicit NULL doesn't change anything (#696)", {
  trees_tbl_orig <- as_tibble(trees)

  trees_tbl <- trees_tbl_orig
  trees_tbl[NULL] <- NA
  expect_identical(trees_tbl, trees_tbl_orig)

  trees_tbl <- trees_tbl_orig
  trees_tbl[, NULL] <- NA
  expect_identical(trees_tbl, trees_tbl_orig)

  trees_tbl <- trees_tbl_orig
  trees_tbl[NULL, ] <- NA
  expect_identical(trees_tbl, trees_tbl_orig)

  trees_tbl <- trees_tbl_orig
  trees_tbl[NULL, NULL] <- NA
  expect_identical(trees_tbl, trees_tbl_orig)
})

test_that("[<- with FALSE still adds column (#846)", {
  tbl <- tibble(a = 1:3)
  tbl[FALSE, "b"] <- 2
  expect_identical(tbl, tibble(a = 1:3, b = NA_real_))
})

test_that("[<-.tbl_df is careful about attributes (#155)", {
  df <- tibble(x = 1:2, y = x)
  attr(df, "along for the ride") <- "still here"

  df[names(df)] <- df
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df["x"] <- 3:4
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1:2] <- 5:6
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[2] <- 7:8
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[c(TRUE, FALSE)] <- 9:10
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))

  df[, names(df)] <- df
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[, "x"] <- 3:4
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[, 1:2] <- 5:6
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[, 2] <- 7:8
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[, c(TRUE, FALSE)] <- 9:10
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))

  df[1, names(df)] <- df[1, ]
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1, "x"] <- 3
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1, 1:2] <- 5
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1, 2] <- 7
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1, c(TRUE, FALSE)] <- 9
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))

  df[1:2, ] <- df
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[1:2, ] <- df[1, ]
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))

  df[,] <- df
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
  df[] <- df
  expect_identical(attr(df, "along for the ride"), "still here")
  expect_false(has_rownames(df))
})

# $<- ---------------------------------------------------------------------

test_that("$<- doesn't throw warning if name doesn't exist", {
  df <- tibble(x = 1)
  expect_warning(
    df$y <- 2,
    NA
  )
  expect_identical(df, tibble(x = 1, y = 2))
  expect_false(has_rownames(df))
})

test_that("$<- throws different warning if attempting a partial initialization (#199)", {
  df <- tibble(x = 1:3)
  expect_warning(
    df$y[1] <- 2,
    "Unknown or uninitialised column: `y`",
    fixed = TRUE
  )

  expect_tibble_abort(
    expect_warning(
      df$z[1:2] <- 2,
      "Unknown or uninitialised column: `z`",
      fixed = TRUE
    ),
    abort_assign_incompatible_size(3, list(1:2), 1, NULL, quote(`<dbl>`))
  )
})

test_that("$<- recycles only values of length one", {
  df <- tibble(x = 1:3)

  df$y <- 4
  expect_identical(df, tibble(x = 1:3, y = 4))
  expect_false(has_rownames(df))

  df$z <- 5:7
  expect_identical(df, tibble(x = 1:3, y = 4, z = 5:7))
  expect_false(has_rownames(df))

  verify_errors({
    df <- tibble(x = 1:3)

    expect_tibble_abort(
      df$w <- 8:9,
      abort_assign_incompatible_size(3, list(8:9), 1, NULL, quote(8:9))
    )

    expect_tibble_abort(
      df$a <- character(),
      abort_assign_incompatible_size(
        3,
        list(character()),
        1,
        NULL,
        quote(character())
      )
    )
  })
})

test_that("$<- and [[<- accept all vector types as a column", {
  values <- list(
    raw = as.raw(1:3),
    complex = c(1i, 2i, NA),
    named = c(x = 1, y = 2, z = 3),
    factor = factor(c("a", NA, "b")),
    lt = as.POSIXlt("2020-01-01", tz = "UTC") + 0:2,
    list = list(1, NULL, "a"),
    df = data.frame(x = 1:3),
    matrix = matrix(1:6, nrow = 3),
    rcrd = vctrs::new_rcrd(list(x = 1:3))
  )

  for (value in values) {
    expected <- new_tibble(list(a = 1:3, b = value), nrow = 3)

    df <- tibble(a = 1:3)
    df$b <- value
    expect_identical(df, expected)

    df <- tibble(a = 1:3, b = 1:3)
    df[["b"]] <- value
    expect_identical(df, expected)
  }
})

test_that("$<- and [[<- recycle values of size one of all types", {
  values <- list(
    raw = as.raw(1),
    complex = 1i,
    na = NA_character_,
    named = c(x = 1),
    s4 = asS4(1),
    factor = factor("a"),
    list = list(1:2),
    df = data.frame(x = 1),
    matrix = matrix(1:2, nrow = 1)
  )

  for (value in values) {
    for (n in c(0L, 1L, 3L)) {
      expected <- vctrs::vec_recycle(value, n)

      df <- tibble(a = seq_len(n))
      df$b <- value
      df[["a"]] <- value
      expect_identical(.subset2(df, "a"), expected)
      expect_identical(.subset2(df, "b"), expected)
      expect_identical(nrow(df), n)
    }
  }
})

test_that("$<- and [[<- reject values of the wrong type or size", {
  for (value in list(mean, quote(a + b), quote(a), expression(1, 2, 3))) {
    df <- tibble(a = 1:3)
    expect_error(df$a <- value, "Assigned data `value` must be a vector")
    expect_error(df[["b"]] <- value, "Assigned data `value` must be a vector")
    expect_identical(df, tibble(a = 1:3))
  }

  for (value in list(1:2, integer(), list(1, 2), data.frame(x = 1:2))) {
    df <- tibble(a = 1:3)
    expect_error(
      df$a <- value,
      "Assigned data `value` must be compatible with existing data",
      class = "tibble_error_assign_incompatible_size"
    )
    expect_error(
      df[["b"]] <- value,
      "Assigned data `value` must be compatible with existing data",
      class = "tibble_error_assign_incompatible_size"
    )
    expect_identical(df, tibble(a = 1:3))
  }

  df <- tibble(a = 1)
  expect_error(
    df$a <- integer(),
    class = "tibble_error_assign_incompatible_size"
  )
})

test_that("$<- and [[<- use the first match for duplicate names", {
  df <- tibble(a = 1, b = 2, a = 3, .name_repair = "minimal")

  updated <- df
  updated$a <- 4
  expect_identical(
    updated,
    tibble(a = 4, b = 2, a = 3, .name_repair = "minimal")
  )

  removed <- df
  removed[["a"]] <- NULL
  expect_identical(removed, tibble(b = 2, a = 3))
})

test_that("$<- and [[<- support empty, missing and non-ASCII names", {
  df <- new_tibble(rlang::set_names(list(1, 2), c("", NA)), nrow = 1)

  df[[""]] <- 3
  expect_identical(unclass(df)[[1]], 3)

  # Not the same as a missing name
  df$`NA` <- 4
  expect_identical(names(df), c("", NA, "NA"))

  expect_error(
    df[[NA_character_]] <- 5,
    class = "vctrs_error_subscript_type"
  )
  expect_error(`$<-.tbl_df`(df, NA_character_, 5), "string")

  latin1 <- "\xe9"
  Encoding(latin1) <- "latin1"
  df <- new_tibble(rlang::set_names(list(1), "\u00e9"), nrow = 1)
  df[[latin1]] <- 2
  expect_identical(as.list(df), rlang::set_names(list(2), "\u00e9"))
})

test_that("[[<- drops the attributes of the subscript", {
  df <- tibble(a = 1)
  df[[c(x = "b")]] <- 2
  df[[factor("c")]] <- 3
  expect_identical(df, tibble(a = 1, b = 2, c = 3))
})

test_that("$<- and [[<- keep the number of rows without columns", {
  df <- tibble(a = 1:3)
  df$a <- NULL
  expect_identical(df, tibble(.rows = 3))
  df$b <- NULL
  expect_identical(df, tibble(.rows = 3))
  df[["b"]] <- 1
  expect_identical(df, tibble(b = c(1, 1, 1)))
})

test_that("$<- and [[<- keep the attributes and their order", {
  df <- new_tibble(
    list(a = 1:3, b = 1:3),
    nrow = 3,
    foo = "bar",
    class = "sub"
  )
  others <- function(x) {
    attributes(x)[setdiff(names(attributes(x)), c("names", "row.names"))]
  }

  updated <- df
  updated$a <- 3:1
  expect_identical(attributes(updated), attributes(df))
  expect_identical(names(attributes(updated)), names(attributes(df)))

  added <- df
  added$c <- 3:1
  removed <- df
  removed[["b"]] <- NULL
  unchanged <- df
  unchanged[["c"]] <- NULL

  for (x in list(added, removed, unchanged)) {
    # Other attributes come last, this matters for hashes
    expect_identical(names(attributes(x))[1:2], c("names", "row.names"))
    expect_identical(names(others(x)), names(others(df)))
    expect_identical(others(x), others(df))
  }
})

test_that("$<- and [[<- don't modify their inputs", {
  df <- tibble(a = c(1, 2, 3), b = 4)
  value <- c(5, 6, 7)

  x <- df
  x$a <- value
  x[["c"]] <- value
  x$b <- NULL
  x$a[1] <- 0
  x[["c"]][2] <- 0

  expect_identical(df, tibble(a = c(1, 2, 3), b = 4))
  expect_identical(value, c(5, 6, 7))
  expect_identical(x, tibble(a = c(0, 6, 7), c = c(5, 0, 7)))
})

test_that("$<- and [[<- use the number of rows of a corrupt tibble", {
  df <- structure(
    list(a = 1:3),
    row.names = 1:2,
    class = c("tbl_df", "tbl", "data.frame")
  )

  df$b <- 1
  df[["c"]] <- 1:2
  expect_identical(.subset2(df, "b"), c(1, 1))
  expect_identical(.subset2(df, "c"), 1:2)
  expect_error(
    df$a <- 1:3,
    class = "tibble_error_assign_incompatible_size"
  )
})

test_that("$<- and [[<- evaluate the data before the value", {
  log <- character()
  record <- function(what, x) {
    log <<- c(log, what)
    x
  }

  `$<-.tbl_df`(record("x", tibble(a = 1)), "a", record("value", 2))
  expect_identical(log, c("x", "value"))

  log <- character()
  `[[<-.tbl_df`(record("x", tibble(a = 1)), "a", value = record("value", 2))
  expect_identical(log, c("x", "value"))
})

test_that("$<- and [[<- don't use the length() method of the value", {
  registerS3method(
    "length",
    "tibble_test_no_length",
    function(x) stop("length() called"),
    envir = baseenv()
  )

  for (n in c(1L, 3L)) {
    value <- structure(seq_len(n) + 0, class = "tibble_test_no_length")

    df <- tibble(a = 1:3)
    df$a <- value
    df[["b"]] <- value
    expect_identical(unclass(.subset2(df, "a")), rep_len(c(1, 2, 3)[1:n], 3))
    expect_identical(unclass(.subset2(df, "b")), rep_len(c(1, 2, 3)[1:n], 3))
  }
})

test_that("$<- and [[<- call vec_proxy() no more often than needed", {
  calls <- 0L
  registerS3method(
    "vec_proxy",
    "tibble_test_count_proxy",
    function(x, ...) {
      calls <<- calls + 1L
      unclass(x)
    },
    envir = asNamespace("vctrs")
  )
  count_calls <- function(expr) {
    calls <<- 0L
    force(expr)
    calls
  }

  for (n in c(1L, 3L)) {
    value <- structure(seq_len(n), class = "tibble_test_count_proxy")
    df <- tibble(a = 1:3)

    # The number of calls depends on the version of vctrs
    expected <- count_calls(vctrs::vec_recycle(value, 3L))

    expect_identical(count_calls(df$a <- value), expected)
    expect_identical(count_calls(df$b <- value), expected)
    expect_identical(count_calls(df[["a"]] <- value), expected)
    expect_identical(count_calls(df[["c"]] <- value), expected)
  }
})

test_that("[[<- uses the names() method of a subclass", {
  registerS3method(
    "names",
    "tibble_test_upper",
    function(x) toupper(NextMethod()),
    envir = baseenv()
  )
  stored_names <- function(x) attr(unclass(x), "names")

  df <- new_tibble(list(a = 1), nrow = 1, class = "tibble_test_upper")
  df[["A"]] <- 2
  expect_identical(stored_names(df), "a")
  expect_identical(unclass(df)[[1]], 2)

  df[["b"]] <- 3
  expect_identical(stored_names(df), c("a", "b"))
})

test_that("$<- and [[<- report corrupt data frames that can't be recycled", {
  value <- structure(list(x = mean), class = "data.frame", row.names = 1L)
  df <- tibble(a = 1:3)
  expect_error(df$a <- value, "Assigned data `value` must be a vector")
  expect_error(df[["b"]] <- value, "Assigned data `value` must be a vector")
})

test_that("$<-, [[<- and [<- are equivalent for one column", {
  plain <- tibble(a = 1:3, b = 4:6)
  tibbles <- list(
    plain,
    new_tibble(plain, nrow = 3, foo = "bar", class = "sub"),
    # Class before names and row names
    structure(
      list(1:3, 4:6),
      class = c("sub", "tbl_df", "tbl", "data.frame"),
      foo = "bar",
      row.names = 1:3,
      names = c("a", "b")
    ),
    tibble(.rows = 3)
  )
  values <- list(
    NULL,
    3:1,
    1,
    factor("a"),
    as.Date("2020-01-01"),
    list(1),
    list(1, 2, 3),
    data.frame(x = 1:3),
    c(x = 1)
  )

  for (x in tibbles) {
    for (value in values) {
      # Update or remove an existing column, add a column or remove nothing
      for (name in c("a", "new")) {
        dollar <- eval(bquote(`$<-`(x, .(as.name(name)), value)))
        subset2 <- x
        subset2[[name]] <- value
        subset <- x
        subset[name] <- list(value)

        expect_identical(dollar, subset)
        expect_identical(subset2, subset)
        expect_identical(names(attributes(dollar)), names(attributes(subset)))
        expect_identical(names(attributes(subset2)), names(attributes(subset)))
      }
    }
  }
})

test_that("output test", {
  skip_if_not_installed("vctrs", "0.6.5.9000")

  expect_snapshot(error = TRUE, {
    "# [.tbl_df is careful about names (#1245)"
    foo <- tibble(x = 1:10, y = 1:10)
    foo[c("x", "y", "z")]
    foo[c("w", "x", "y", "z")]
    foo[as.matrix("x")]
    foo[array("x", dim = c(1, 1, 1))]

    "# [.tbl_df is careful about column indexes (#83)"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[0.5]
    foo[1:5]
    foo[-1:1]
    foo[c(-1, 1)]
    foo[c(-1, NA)]
    foo[-4]
    foo[c(1:3, NA)]
    foo[as.matrix(1)]
    foo[array(1, dim = c(1, 1, 1))]
    foo[mean]
    foo[foo]

    "# [.tbl_df is careful about row indexes"
    foo <- tibble(x = 1:3, y = 1:3, z = 1:3)
    foo[0.5, ]
    invisible(foo[1:5, ])
    foo[-1:1, ]
    foo[c(-1, 1), ]
    foo[c(-1, NA), ]
    invisible(foo[-4, ])
    foo[array(1, dim = c(1, 1, 1)), ]
    foo[mean, ]
    foo[foo, ]

    "# [.tbl_df is careful about column flags (#83)"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[c(TRUE, TRUE)]
    foo[c(TRUE, TRUE, FALSE, FALSE)]
    foo[c(TRUE, TRUE, NA)]
    foo[as.matrix(TRUE)]
    foo[array(TRUE, dim = c(1, 1, 1))]

    "# [.tbl_df is careful about row flags"
    foo <- tibble(x = 1:3, y = 1:3, z = 1:3)
    foo[c(TRUE, TRUE), ]
    foo[c(TRUE, TRUE, FALSE, FALSE), ]
    foo[array(TRUE, dim = c(1, 1, 1)), ]

    "# [.tbl_df rejects unknown column indexes (#83)"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[list(1:3)]
    foo[as.list(1:3)]
    foo[factor(1:3)]
    foo[Sys.Date()]

    "# [.tbl_df rejects unknown row indexes"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[list(1:3), ]
    foo[as.list(1:3), ]
    foo[factor(1:3), ]
    foo[Sys.Date(), ]

    "# [.tbl_df and matrix subsetting"
    foo <- tibble(a = 1:3, b = letters[1:3])
    foo[is.na(foo)]
    foo[!is.na(foo)]
    foo[as.matrix("x")]
    foo[array("x", dim = c(1, 1, 1))]

    "# [.tbl_df and OOB indexing"
    foo <- tibble(a = 1:3, b = letters[1:3])
    invisible(foo[3:5, ])
    invisible(foo[-(3:5), ])
    invisible(foo["x", ])

    "# [.tbl_df and logical recycling"
    foo <- tibble(a = 1:4, b = a)
    foo[c(TRUE, FALSE), ]

    "# [[.tbl_df rejects invalid column indexes"
    foo <- tibble(x = 1:10, y = 1:10)
    foo[[]]
    foo[[, 1]]
    foo[[1, ]]
    foo[[,]]
    foo[[1:3]]
    foo[[letters[1:3]]]
    foo[[TRUE]]
    foo[[-1]]
    foo[[1.5]]
    foo[[3]]
    foo[[Inf]]
    foo[[mean]]
    foo[[foo]]

    "# [[.tbl_df throws error with NA index"
    foo <- tibble(x = 1:10, y = 1:10)
    foo[[NA]]

    "# $.tbl_df and partial matching/invalid columns"
    foo <- tibble(data = 1:10)
    foo$d
    foo$e

    "# [<-.tbl_df rejects unknown column indexes (#83)"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[list(1:3)] <- 1
    foo[as.list(1:3)] <- 1
    foo[factor(1:3)] <- 1
    foo[Sys.Date()] <- 1

    "# [.tbl_df emits lifecycle warnings with one-column matrix indexes (#760)"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    invisible(foo[matrix(1:2, ncol = 1), ])
    invisible(foo[matrix(rep(TRUE, 10), ncol = 1), ])

    "# [<-.tbl_df rejects unknown row indexes"
    foo <- tibble(x = 1:10, y = 1:10, z = 1:10)
    foo[list(1:3), ] <- 1
    foo[as.list(1:3), ] <- 1
    foo[factor(1:3), ] <- 1
    foo[Sys.Date(), ] <- 1

    "# [<-.tbl_df throws an error with duplicate indexes (#658)"
    df <- tibble(x = 1:2, y = x)
    df[c(1, 1)] <- 3
    df[, c(1, 1)] <- 3
    df[c(1, 1), ] <- 3

    "# [<-.tbl_df throws an error with NA indexes"
    df <- tibble(x = 1:2, y = x)
    df[NA] <- 3
    df[NA, ] <- 3

    "# [<-.tbl_df and logical indexes"
    df <- tibble(x = 1:2, y = x)
    df[FALSE] <- 1
    df
    df[, TRUE] <- 2
    df

    "# [<-.tbl_df throws an error with bad RHS"
    df <- tibble(x = 1:2, y = x)
    df[] <- mean
    df[] <- lm(y ~ x, df)

    "# [<-.tbl_df throws an error with OOB assignment"
    df <- tibble(x = 1:2, y = x)
    df[4:5] <- 3
    df[4:5, ] <- 3
    df[-4, ] <- 3
    df[-(4:5), ] <- 3

    "# [<-.tbl_df and recycling"
    df <- tibble(x = 1:3, y = x, z = y)
    df[1:2] <- list(0, 0, 0)
    df[] <- list(0, 0)
    df[1, ] <- 1:3
    df[1:2, ] <- 1:3
    df[,] <- 1:2
    df[1, ] <- list(a = 1:3, b = 1)
    df[1, ] <- list(a = 1, b = 1:3)
    df[1:2, ] <- list(a = 1:3, b = 1)
    df[1:2, ] <- list(a = 1, b = 1:3)
    df[1, 1:2] <- list(a = 1:3, b = 1)
    df[1, 1:2] <- list(a = 1, b = 1:3)
    df[1:2, 1:2] <- list(a = 1:3, b = 1)
    df[1:2, 1:2] <- list(a = 1, b = 1:3)
    df[1, ] <- list(a = 1:3, b = 1, c = 1:3)
    df[1, ] <- list(a = 1, b = 1:3, c = 1:3)
    df[1:2, ] <- list(a = 1:3, b = 1, c = 1:3)
    df[1:2, ] <- list(a = 1, b = 1:3, c = 1:3)

    "# [<-.tbl_df and coercion"
    df <- tibble(x = 1:3, y = letters[1:3], z = as.list(1:3))
    df[1:3, 1:2] <- df[2:3]
    df[1:3, 1:2] <- df[1]
    df[1:3, 1:2] <- df[[1]]
    df[1:3, 1:3] <- df[3:1]
    df[1:3, 1:3] <- NULL

    "# [<-.tbl_df and overwriting NA"
    df <- tibble(
      x = rep(NA, 3),
      z = matrix(NA, ncol = 2, dimnames = list(NULL, c("a", "b")))
    )
    df[1, "x"] <- 5
    df[1, "z"] <- 5
    df

    "# [<-.tbl_df and overwriting with NA"
    df <- tibble(
      a = TRUE,
      b = 1L,
      c = sqrt(2),
      d = 3i + 1,
      e = "e",
      f = raw(1),
      g = tibble(x = 1, y = 1),
      h = matrix(1:3, nrow = 1)
    )
    df[FALSE, "a"] <- NA
    df[FALSE, "b"] <- NA
    df[FALSE, "c"] <- NA
    df[FALSE, "d"] <- NA
    df[FALSE, "e"] <- NA
    df[FALSE, "f"] <- NA
    df[FALSE, "g"] <- NA
    df[FALSE, "h"] <- NA
    df
    df[integer(), "a"] <- NA
    df[integer(), "b"] <- NA
    df[integer(), "c"] <- NA
    df[integer(), "d"] <- NA
    df[integer(), "e"] <- NA
    df[integer(), "f"] <- NA
    df[integer(), "g"] <- NA
    df[integer(), "h"] <- NA
    df
    df[1, "a"] <- NA
    df[1, "b"] <- NA
    df[1, "c"] <- NA
    df[1, "d"] <- NA
    df[1, "e"] <- NA
    df[1, "f"] <- NA
    df[1, "g"] <- NA
    df[1, "h"] <- NA
    df

    "# [<-.tbl_df and matrix subsetting"
    foo <- tibble(a = 1:3, b = letters[1:3])
    foo[!is.na(foo)] <- "bogus"
    foo[as.matrix("x")] <- NA
    foo[array("x", dim = c(1, 1, 1))] <- NA
    foo[is.na(foo)] <- 1:3
    foo[is.na(foo)] <- lm(a ~ b, foo)

    "# [[<-.tbl_df rejects invalid column indexes"
    foo <- tibble(x = 1:10, y = 1:10)
    foo[[]] <- 1
    foo[[, 1]] <- 1
    foo[[1, ]] <- 1
    foo[[,]] <- 1
    foo[[1:3]] <- 1
    foo[[letters[1:3]]] <- 1
    foo[[TRUE]] <- 1
    foo[[NA_integer_]] <- 1
    foo[[mean]] <- 1
    foo[[foo]] <- 1
    foo[[1:3, 1]] <- 1
    foo[[TRUE, 1]] <- 1
    foo[[mean, 1]] <- 1
    foo[[foo, 1]] <- 1

    "# [[<-.tbl_df throws an error with OOB assignment"
    df <- tibble(x = 1:2, y = x)
    df[[4]] <- 3

    "# [[<-.tbl_df throws an error with bad RHS"
    df <- tibble(x = 1:2, y = x)
    df[[1]] <- mean
    df[[1]] <- lm(y ~ x, df)

    "# [[<-.tbl_df recycles only values of length one"
    df <- tibble(x = 1:3)
    df[["x"]] <- 8:9
    df[["w"]] <- 8:9
    df[["a"]] <- character()

    "# [<-.tbl_df throws an error with invalid values"
    df <- tibble(x = 1:2, y = x)
    df[1] <- lm(y ~ x, df)
    df[1:2, 1] <- NULL

    "# $<- recycles only values of length one"
    df <- tibble(x = 1:3)
    df$x <- 8:9
    df$w <- 8:9
    df$a <- character()
  })
})

test_that("[[<- restores class", {
  skip_if_not_installed("dplyr")

  df <- dplyr::group_by(mtcars, cyl)
  df[[1]] <- mtcars$cyl
  expect_s3_class(df, "grouped_df")

  df <- dplyr::group_by(mtcars, cyl)
  df[[2]] <- mtcars$vs
  expect_s3_class(df, "grouped_df")
  expect_identical(dplyr::group_data(df)$cyl, c(0, 1))
})

test_that("[.tbl_df slices the rows of all column types", {
  x <- tibble(
    named = c(a = 1, b = 2, c = 3),
    list = list(1, "b", NULL),
    df = tibble(x = 1:3),
    matrix = matrix(1:6, nrow = 3),
    rcrd = vctrs::new_rcrd(list(x = 1:3, y = 4:6))
  )

  expect_identical(
    x[c(3, NA, 1), ],
    tibble(
      named = vctrs::vec_slice(c(a = 1, b = 2, c = 3), c(3L, NA, 1L)),
      list = list(NULL, NULL, 1),
      df = tibble(x = c(3L, NA, 1L)),
      matrix = matrix(c(3L, NA, 1L, 6L, NA, 4L), nrow = 3),
      rcrd = vctrs::new_rcrd(list(x = c(3L, NA, 1L), y = c(6L, NA, 4L)))
    )
  )
})

test_that("[[ counts empty and named arguments", {
  df <- tibble(a = 1:3, b = letters[1:3])
  wrapper <- function(x, i, j) x[[i, j]]
  wrapper_one <- function(x, i) x[[i]]

  expect_identical(df[[i = "a"]], 1:3)
  expect_identical(do.call(`[[`, list(df, "a")), 1:3)
  expect_identical(do.call(`[[`, list(df, 2L, "a")), 2L)
  expect_identical(lapply(list(df), `[[`, "b"), list(letters[1:3]))
  expect_identical(wrapper_one(df, "a"), 1:3)
  expect_identical(wrapper(df, 2, "a"), 2L)

  expect_snapshot(error = TRUE, {
    df[["a", ]]
    df[[, "a"]]
    df[[j = "a"]]
    df[[exact = TRUE]]
    wrapper_one(df)
    wrapper(df, "a")
  })
  expect_warning(expect_identical(df[["a", exact = FALSE]], 1:3), "ignored")
})

test_that("[[ evaluates the subscripts once, rows first", {
  df <- tibble(a = 1:3)
  seen <- character()
  see <- function(name, value) {
    seen <<- c(seen, name)
    value
  }

  expect_identical(df[[see("i", 2), see("j", "a")]], 2L)
  expect_identical(seen, c("i", "j"))

  seen <- character()
  expect_error(df[[see("i", 4), see("j", "a")]])
  expect_identical(seen, "i")

  seen <- character()
  expect_identical(df[[see("i", "a")]], 1:3)
  expect_null(df[[see("i", "x")]])
  expect_identical(seen, c("i", "i"))
})

test_that("[[ keeps errors raised while evaluating the row subscript", {
  df <- tibble(a = 1:3)

  # Evaluating the subscript isn't about the rows of `df`
  cnd <- expect_error(
    df[[vctrs::vec_as_location(5, 2), "a"]],
    class = "vctrs_error_subscript_oob"
  )
  expect_null(cnd$subscript_elt)
})

test_that("[ and [[ use the first of several columns with the same name", {
  df <- new_tibble(list(a = 1, a = 2, x = 3, x = 4, "NA" = 5), nrow = 1L)
  attr(df, "names") <- c("a", "a", "", NA, "NA")

  expect_identical(unname(as.list(df["a"])), list(1))
  expect_identical(unname(as.list(df[c("a", "a")])), list(1, 1))
  expect_identical(unname(as.list(df["NA"])), list(5))
  expect_identical(df[["a"]], 1)
  expect_identical(df[["NA"]], 5)

  expect_error(df[""], class = "vctrs_error_subscript_type")
  expect_error(df[c("a", "")], class = "vctrs_error_subscript_type")
  expect_error(df[NA_character_], class = "vctrs_error_subscript_type")
  expect_error(df[c("a", NA)], class = "vctrs_error_subscript_type")
  expect_error(df[[NA_character_]], class = "vctrs_error_subscript_type")
})

test_that("[ matches column names across encodings", {
  utf8 <- "\u00e4"
  latin1 <- iconv(utf8, "UTF-8", "latin1")

  df <- tibble(1, b = 2, .name_repair = ~ c(utf8, "b"))
  expect_identical(df[latin1], df[1])
  expect_identical(df[c("b", latin1)], df[2:1])

  df <- tibble(1, b = 2, .name_repair = ~ c(latin1, "b"))
  expect_identical(df[utf8], df[1])
})

test_that("[ and [[ check numeric subscripts", {
  df <- tibble(a = 1:3, b = 4:6, c = 7:9)

  for (bad in list(1.5, 1 + 1e-12, 2^31, 2^53, Inf, -Inf, -1.5)) {
    expect_error(df[bad], class = "vctrs_error_subscript")
    expect_error(df[[bad]], class = "vctrs_error_subscript")
    expect_error(df[[bad, "a"]], class = "vctrs_error_subscript")
  }
  for (bad in list(1.5, c(1, 1.5), c(1, -1), c(-1, 1), c(-1, NA))) {
    expect_error(df[bad, ], class = "vctrs_error_subscript")
    expect_error(df[bad], class = "vctrs_error_subscript")
  }
  for (bad in list(0, -0, -1, 4L, NA, NA_real_, NaN, 1:2, TRUE)) {
    expect_error(df[[bad, "a"]], class = "vctrs_error_subscript")
  }

  expect_identical(df[c(0, -0)], df[integer()])
  expect_identical(df[c(-0, 2), ], df[2, ])
  expect_identical(df[c(-0, -2)], df[c("a", "c")])
  expect_identical(df[c(-2, -2), ], df[c(1, 3), ])
  expect_identical(df[c(NaN, 1), ], df[c(NA, 1), ])
  expect_identical(
    df[c(2, 2, 1), ],
    tibble(a = c(2L, 2:1), b = a + 3L, c = a + 6L)
  )
  expect_identical(df[-(1:3), ], df[0, ])
})

test_that("[ and [[ ignore attributes of subscripts", {
  df <- tibble(a = 1:3, b = 4:6)
  rows <- tibble(a = c(1L, 3L), b = c(4L, 6L))

  expect_identical(df[c(x = 1, y = 3), ], rows)
  expect_identical(df[c(x = -2), ], rows)
  expect_identical(df[c(x = TRUE, y = FALSE, z = TRUE), ], rows)
  expect_identical(df[structure(c(1L, 3L), foo = "bar"), ], rows)
  expect_identical(df[array(c(1, 3)), ], rows)
  expect_identical(df[c(x = "b", y = "a")], df[2:1])
  expect_identical(df[c(x = 2)], df["b"])
  expect_identical(df[[c(x = "b")]], 4:6)
  expect_identical(df[[c(x = 2), "b"]], 5L)
  expect_identical(df[factor("b")], df["b"])
})

test_that("[ with a one-column matrix of rows is deprecated", {
  scoped_lifecycle_errors()
  df <- tibble(a = 1:3)

  expect_error(df[matrix(1:2), ], class = "lifecycle_error_deprecated")
  expect_error(
    df[matrix(c(TRUE, FALSE, TRUE)), ],
    class = "lifecycle_error_deprecated"
  )
})

test_that("[ supports negative and logical rows for any number of rows", {
  for (n in c(1L, 2L, 999:1002)) {
    df <- tibble(a = seq_len(n))
    keep <- df$a %% 2L == 0L

    expect_identical(df[-1, ], tibble(a = seq_len(n)[-1]))
    expect_identical(df[-n:-1, ], tibble(a = integer()))
    expect_identical(df[-which(!keep), ], tibble(a = df$a[keep]))
    expect_identical(df[keep, ], tibble(a = df$a[keep]))
    expect_identical(df[TRUE, ], df)
    expect_identical(df[c(NA, keep[-1]), ]$a, c(NA, df$a[-1][keep[-1]]))
    expect_error(df[rep(TRUE, n + 1L), ], class = "vctrs_error_subscript_size")
    expect_error(df[c(-1, NA), ], class = "vctrs_error_subscript")
  }
})

test_that("[ does not change the subscripts", {
  df <- tibble(a = 1:3, b = 4:6)
  i <- c(x = 1L, y = 2L)
  j <- 1:2

  df[i, j]
  df[[i[1], "a"]]
  df2 <- df
  df2[j] <- list(1, 2)

  expect_identical(i, c(x = 1L, y = 2L))
  expect_identical(j, 1:2)
  expect_identical(df, tibble(a = 1:3, b = 4:6))
})

test_that("[<- and [[<- mention the assignment for bad subscripts", {
  df <- tibble(a = 1:3, b = 4:6)

  expect_snapshot(error = TRUE, {
    df[[4, "a"]] <- 1L
    df[[1.5, "a"]] <- 1L
    df[[NA, "a"]] <- 1L
    df[c(TRUE, NA)] <- 1L
    df[c(TRUE, FALSE, TRUE)] <- 1L
  })

  df[[c(x = 2), "a"]] <- 0L
  expect_identical(df$a, c(1L, 0L, 3L))
  df[c(FALSE, TRUE)] <- 0L
  expect_identical(df$b, rep(0L, 3))
})

test_that("[<- assigns rows of many columns like it assigns each column", {
  df <- tibble(
    int = 1:3,
    dbl = c(0.5, 1.5, 2.5),
    chr = letters[1:3],
    lgl = c(TRUE, FALSE, NA),
    fct = factor(c("a", "b", "a")),
    date = as.Date("2020-01-01") + 0:2,
    dttm = as.POSIXct("2020-01-01", tz = "UTC") + 0:2,
    lst = list(1, "b", NULL),
    df = tibble(x = 1:3, y = letters[1:3]),
    mat = matrix(1:6, ncol = 2),
    rcrd = vctrs::new_rcrd(list(a = 1:3)),
    named = c(x = 1, y = 2, z = 3)
  )
  df <- vctrs::vec_cbind(df, set_names(df, paste0(names(df), "2")))
  original <- df
  by_col <- function(i, value) {
    for (j in seq_along(df)) {
      df[i, j] <- value[j]
    }
    df
  }

  out <- df
  out[1, ] <- df[3, ]
  expect_identical(out, by_col(1, df[3, ]))
  expect_identical(out$lst, list(NULL, "b", NULL))
  expect_identical(out$df, tibble(x = c(3L, 2:3), y = c("c", "b", "c")))
  expect_identical(out$named, c(x = 3, y = 2, z = 3))

  out <- df
  out[c(3, 1), ] <- df[1:2, ]
  expect_identical(out, by_col(c(3, 1), df[1:2, ]))

  out <- df
  out[2:3, ] <- df[1, ]
  expect_identical(out, by_col(2:3, df[1, ]))

  out <- df
  out[2, 24:1] <- df[1, 24:1]
  expect_identical(out, by_col(2, df[1, ]))

  out <- df
  out[2, ] <- NA
  expect_identical(out$int, c(1L, NA, 3L))
  expect_identical(out$fct, factor(c("a", NA, "a"), levels = c("a", "b")))
  expect_identical(out$lst, list(1, NULL, NULL))
  expect_identical(out[c(1, 3), ], df[c(1, 3), ])

  out <- df
  out[4, ] <- df[2, ]
  expect_identical(out[1:3, ], df)
  expect_identical(out$chr, c("a", "b", "c", "b"))

  out <- df
  out[integer(), ] <- df[1, ]
  expect_identical(out, df)
  out[integer(), ] <- df[0, ]
  expect_identical(out, df)

  expect_identical(df, original)
})

test_that("[<- assigns rows of many columns of basic types", {
  df <- tibble(
    int = 1:3,
    dbl = c(0.5, 1.5, 2.5),
    chr = letters[1:3],
    lgl = c(TRUE, FALSE, NA),
    na = NA,
    cpl = 1:3 + 1i,
    raw = as.raw(1:3),
    fct = factor(c("a", "b", "a")),
    date = as.Date("2020-01-01") + 0:2,
    dttm = as.POSIXct("2020-01-01", tz = "UTC") + 0:2,
    named = c(x = 1, y = 2, z = 3),
    mat = matrix(1:6, ncol = 2)
  )
  original <- df

  out <- df
  out[c(3, 1), ] <- df[1:2, ]
  expected <- df
  for (j in seq_along(df)) {
    expected[c(3, 1), j] <- df[1:2, j]
  }
  expect_identical(out, expected)
  expect_identical(out$int, c(2L, 2L, 1L))
  expect_identical(out$fct, factor(c("b", "b", "a")))
  expect_identical(out$mat, matrix(c(2L, 2L, 1L, 5L, 5L, 4L), ncol = 2))
  expect_identical(out$named, c(x = 2, y = 2, z = 1))

  out <- df
  out[4:5, ] <- NA
  expect_identical(out, df[c(1:3, NA, NA), ])

  # Compatible types
  value <- as.list(df[1, ])
  value$int <- 7
  value$dbl <- 8L
  value$fct <- "b"
  value$date <- as.POSIXct("2021-01-01", tz = "UTC")
  value$na <- FALSE
  out <- df
  out[1, ] <- value
  expect_identical(out$int, c(7L, 2:3))
  expect_identical(out$dbl, c(8, 1.5, 2.5))
  expect_identical(out$fct, factor(c("b", "b", "a")))
  expect_identical(
    out$date,
    as.Date(c("2021-01-01", "2020-01-02", "2020-01-03"))
  )
  expect_identical(out$na, c(FALSE, NA, NA))

  expect_identical(df, original)
})

test_that("[<- matches many columns by position and keeps attributes", {
  df <- new_tibble(
    set_names(as.list(1:20), c("a", "a", NA, "", letters[5:20])),
    nrow = 1,
    foo = "bar",
    class = "sub"
  )
  value <- set_names(as.list(20:1), letters[20:1])

  out <- df
  out[1, ] <- value

  expect_identical(lapply(seq_along(out), function(j) out[[j]]), as.list(20:1))
  # The order depends on the version of vctrs
  expect_mapequal(attributes(out), attributes(df))
})

test_that("[<- can change the type of logical columns among many", {
  df <- new_tibble(set_names(as.list(1:20), letters[1:20]), nrow = 1)
  df <- df[c(1, 1), ]
  df$b <- NA
  df$c <- NA
  value <- set_names(as.list(1:20), letters[1:20])

  out <- df
  out[1, ] <- value
  expect_identical(out$a, c(1L, 1L))
  expect_identical(out$b, c(2L, NA))
  expect_identical(out$c, c(3L, NA))

  value$b <- "x"
  value$c <- TRUE
  out <- df
  out[1, ] <- value
  expect_identical(out$b, c("x", NA))
  expect_identical(out$c, c(TRUE, NA))
})

test_that("[<- recycles each element when assigning to many columns", {
  df <- new_tibble(set_names(rep(list(1:3), 20), letters[1:20]), nrow = 3)
  value <- rep(list(0L), 20)
  value[[5]] <- 8:9

  out <- df
  out[2:3, ] <- value
  expect_identical(out$a, c(1L, 0L, 0L))
  expect_identical(out$e, c(1L, 8L, 9L))

  value[[5]] <- 7:9
  expect_error(
    df[2:3, ] <- value,
    class = "tibble_error_assign_incompatible_size"
  )
})

test_that("[<- reports the first offending column of many", {
  df <- new_tibble(set_names(rep(list(1:3), 20), letters[1:20]), nrow = 3)
  value <- as.list(1:20)
  value[[11]] <- "x"
  value[[7]] <- 1.5
  original <- df

  cnd <- expect_error(
    df[2, ] <- value,
    class = "tibble_error_assign_incompatible_type"
  )
  expect_identical(cnd$j, 7L)
  expect_identical(cnd$name, "g")
  expect_s3_class(cnd$parent, "vctrs_error_cast_lossy")
  expect_identical(df, original)
})

test_that("[<- signals warnings of the columns once for many columns", {
  local_bindings(
    vec_cast.tibble_noisy.tibble_noisy = function(x, to, ...) {
      warning("Noisy cast")
      x
    },
    .env = global_env()
  )
  df <- new_tibble(set_names(rep(list(1:3), 20), letters[1:20]), nrow = 3)
  df$b <- structure(1:3, class = "tibble_noisy")
  value <- as.list(1:20)
  value[[2]] <- structure(7L, class = "tibble_noisy", foo = "bar")
  value[[12]] <- "x"

  warnings <- character()
  expect_error(
    withCallingHandlers(
      df[1, ] <- value,
      warning = function(cnd) {
        warnings <<- c(warnings, conditionMessage(cnd))
        invokeRestart("muffleWarning")
      }
    ),
    class = "tibble_error_assign_incompatible_type"
  )
  expect_identical(warnings, "Noisy cast")
})

test_that("[<- shows warnings that appear only once for many columns", {
  local_options(rlib_warning_verbosity = "default")
  local_bindings(
    vec_cast.tibble_once.tibble_once = function(x, to, ...) {
      warn("Once", .frequency = "once", .frequency_id = "tibble_once")
      x
    },
    .env = global_env()
  )
  reset_warning_verbosity("tibble_once")
  df <- new_tibble(set_names(rep(list(1:3), 20), letters[1:20]), nrow = 3)
  df$b <- structure(1:3, class = "tibble_once")
  value <- as.list(1:20)
  value[[2]] <- structure(7L, class = "tibble_once", foo = "bar")

  expect_warning(df[1, ] <- value, "Once")
  expect_no_warning(df[2, ] <- value)
  expect_identical(unclass(df$b), c(7L, 7L, 3L))
})

test_that("[<- keeps results and errors for unusual columns among many", {
  df <- new_tibble(set_names(rep(list(1:2), 12), letters[1:12]), nrow = 2)
  value <- as.list(12:1)

  # Classed arrays
  df$b <- structure(c(1, 2, 3, 4), dim = c(2L, 2L), class = "Date")
  value[[2]] <- structure(c(8, 9), dim = c(1L, 2L), class = "Date")
  out <- df
  out[1, ] <- value
  expect_identical(
    out$b,
    structure(c(8, 2, 9, 4), dim = c(2L, 2L), class = "Date")
  )
  expect_identical(out$l, c(1L, 2L))

  value[[2]] <- 1L
  cnd <- expect_error(
    out[1, ] <- value,
    class = "tibble_error_assign_incompatible_type"
  )
  expect_identical(cnd$name, "b")

  # Corrupt factor
  df$b <- structure(1:2, levels = 1:2, class = "factor")
  value[[2]] <- df$b[1]
  expect_error(df[1, ] <- value, "corrupt factor")
  value[[2]] <- NA
  expect_error(df[1, ] <- value, "corrupt factor")
})

test_that("[<- keeps the row names of long tibbles with many columns", {
  df <- new_tibble(set_names(rep(list(1:1000), 12), letters[1:12]), nrow = 1000)
  df[2, ] <- as.list(1:12)

  expect_identical(.row_names_info(df, 0L), c(NA, -1000L))
  expect_identical(df$l[1:3], c(1L, 12L, 3L))
})

test_that("[[ fails for a matrix as column subscript", {
  tbl <- tibble(a = 1:2, b = 3:4)

  expect_error(tbl[[matrix("a")]], class = "lifecycle_error_deprecated")
  expect_error(tbl[[matrix(1L)]], class = "lifecycle_error_deprecated")
  expect_error(tbl[[matrix(1)]], class = "lifecycle_error_deprecated")
  expect_identical(tbl[[c(name = "a")]], 1:2)
  expect_identical(tbl[[c(name = 2)]], 3:4)
})

# Errors in the shortcut are silent, the loop would give the same result
test_that("tbl_subassign_row_all() assigns by position for all basic types", {
  x <- list(
    lgl = c(TRUE, FALSE, NA),
    int = 1:3,
    dbl = c(0.5, 1.5, 2.5),
    cpl = 1:3 + 1i,
    chr = letters[1:3],
    raw = as.raw(1:3),
    fct = factor(c("a", "b", "a")),
    date = as.Date("2020-01-01") + 0:2,
    dttm = as.POSIXct("2020-01-01", tz = "UTC") + 0:2,
    mat = matrix(1:6, ncol = 2),
    int2 = 4:6,
    int3 = 7:9
  )
  value <- map(x, vec_slice, 3:2)
  expected <- unname(map(x, vec_slice, c(3L, 2L, 2L)))

  x_names <- c("a", "a", NA, "", letters[5:10], "k", "l")
  value_names <- list(
    names(x),
    x_names,
    # Integer columns swapped, assigning by name would succeed
    c(x_names[1:10], "l", "k"),
    rep("", 12),
    rep(NA_character_, 12),
    NULL
  )

  for (nms in list(names(x), x_names)) {
    for (value_nms in value_names) {
      names(x) <- nms
      attr(x, "row.names") <- .set_row_names(3L)
      names(value) <- value_nms

      out <- tbl_subassign_row_all(x, c(1L, 3L), value)
      expect_false(is.null(out))
      expect_identical(map(seq_along(out), function(j) out[[j]]), expected)
      expect_identical(attributes(out), attributes(x))
    }
  }
})

test_that("tbl_subassign_row_all() returns NULL if the loop must run", {
  x <- set_names(rep(list(1:3), 12), letters[1:12])
  value <- as.list(1:12)
  assign_with <- function(x_col, value_col, i = 1L) {
    x[[2]] <- x_col
    value[[2]] <- value_col
    tbl_subassign_row_all(x, i, value)
  }
  expect_false(is.null(assign_with(1:3, 4L)))

  # Types with methods
  expect_null(assign_with(list(1, 2, 3), list(4)))
  expect_null(assign_with(tibble(a = 1:3), tibble(a = 4L)))
  expect_null(assign_with(factor(1:3, ordered = TRUE), NA))
  expect_null(assign_with(structure(1:3, class = "foo"), 4L))
  expect_null(assign_with(1:3, structure(4L, class = "foo")))
  expect_null(assign_with(structure(1:3, dim = 3L, class = "Date"), NA))
  expect_null(assign_with(structure(1:3, levels = 1:3, class = "factor"), NA))

  # Change of the type
  expect_null(assign_with(NA[c(1, 1, 1)], 4L))

  # Different sizes
  expect_null(assign_with(1:3, 4:5, i = 1:2))
  expect_null(assign_with(1:2, 4L))

  # Errors
  expect_null(assign_with(1:3, "a"))
  expect_null(assign_with(1:3, 1.5))
  expect_null(assign_with(1:3, 4L, i = 4L))
})
