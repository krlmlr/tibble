test_that("has_rownames and remove_rownames", {
  expect_false(has_rownames(trees))
  expect_true(has_rownames(mtcars))
  expect_false(has_rownames(remove_rownames(mtcars)))
  expect_false(has_rownames(remove_rownames(trees)))
  expect_false(has_rownames(1:10))
})

test_that("setting row names on a tibble raises a warning", {
  mtcars2 <- as_tibble(mtcars)
  expect_false(has_rownames(mtcars2))

  expect_warning(
    rownames(mtcars2) <- rownames(mtcars),
    "deprecated",
    fixed = TRUE
  )
})

test_that("rownames_to_column keeps the tbl classes (#882)", {
  res <- rownames_to_column(mtcars)
  expect_false(has_rownames(res))
  expect_equal(class(res), class(mtcars))
  expect_equal(res$rowname, rownames(mtcars))
  expect_tibble_abort(
    rownames_to_column(mtcars, "wt"),
    abort_column_names_must_be_unique("wt", repair_hint = FALSE)
  )

  mtcars2 <- as_tibble(mtcars, rownames = NA)

  res1 <- rownames_to_column(mtcars2, "Make&Model")
  expect_false(has_rownames(res1))
  expect_equal(class(res1), class(mtcars2))
  expect_equal(res1$`Make&Model`, rownames(mtcars))
  expect_tibble_abort(
    rownames_to_column(mtcars2, "wt"),
    abort_column_names_must_be_unique("wt", repair_hint = FALSE)
  )
})

test_that("rowid_to_column keeps the tbl classes", {
  res <- rowid_to_column(mtcars)
  expect_false(has_rownames(res))
  expect_equal(class(res), class(mtcars))
  expect_equal(res$rowid, seq_len(nrow(mtcars)))
  expect_tibble_abort(
    rowid_to_column(mtcars, "wt"),
    abort_column_names_must_be_unique("wt", repair_hint = FALSE)
  )

  mtcars2 <- as_tibble(mtcars, rownames = NA)

  res1 <- rowid_to_column(mtcars2, "row_id")
  expect_false(has_rownames(res1))
  expect_equal(class(res1), class(mtcars2))
  expect_equal(res1$row_id, seq_len(nrow(mtcars)))
  expect_tibble_abort(
    rowid_to_column(mtcars2, "wt"),
    abort_column_names_must_be_unique("wt", repair_hint = FALSE)
  )
})

test_that("column_to_rownames returns tbl", {
  var <- "car"
  mtcars1 <- as_tibble(mtcars, rownames = NA)

  expect_true(has_rownames(mtcars1))
  res0 <- rownames_to_column(mtcars1, var)
  expect_warning(res <- column_to_rownames(res0, var), NA)
  expect_true(has_rownames(res))
  expect_equal(class(res), class(mtcars))
  expect_equal(rownames(res), rownames(mtcars1))
  expect_equal(res, mtcars)
  expect_false(has_name(res, var))

  mtcars1$num <- rev(seq_len(nrow(mtcars)))
  res0 <- rownames_to_column(mtcars1)
  expect_warning(res <- column_to_rownames(res0, var = "num"), NA)
  expect_true(has_rownames(res))
  expect_equal(rownames(res), as.character(mtcars1$num))
  expect_tibble_abort(
    column_to_rownames(res),
    abort_already_has_rownames()
  )
  expect_tibble_abort(
    column_to_rownames(rownames_to_column(mtcars1, var), "num2"),
    abort_unknown_column_names("num2")
  )
})

test_that("converting to data frame does not add row names", {
  expect_false(has_rownames(as.data.frame(as_tibble(trees))))
})

test_that("work around structure() bug (#852)", {
  expect_false(has_rownames(structure(trees, .drop = FALSE)))
})

test_that("rownames_to_column() and rowid_to_column() keep attributes", {
  df <- data.frame(a = 1:2, row.names = c("x", "y"))
  attr(df, "foo") <- "bar"

  exp <- data.frame(rowname = c("x", "y"), a = 1:2)
  attr(exp, "foo") <- "bar"
  expect_identical(attributes(rownames_to_column(df))[["foo"]], "bar")
  expect_equal(rownames_to_column(df), exp)

  tbl <- new_tibble(list(a = 3:4), foo = "bar")
  expect_identical(
    rowid_to_column(tbl),
    new_tibble(list(rowid = 1:2, a = 3:4), foo = "bar")
  )
  expect_identical(
    rownames_to_column(tbl),
    new_tibble(list(rowname = c("1", "2"), a = 3:4), foo = "bar")
  )
})

test_that("rownames_to_column() and rowid_to_column() work without rows or columns", {
  expect_identical(
    rowid_to_column(tibble(a = 1)[0, ]),
    tibble(rowid = integer(), a = numeric())
  )
  expect_identical(
    rownames_to_column(tibble(a = 1)[0, ]),
    tibble(rowname = character(), a = numeric())
  )
  expect_identical(rowid_to_column(tibble(.rows = 2)), tibble(rowid = 1:2))
  expect_identical(
    rownames_to_column(data.frame(row.names = c("x", "y"))),
    data.frame(rowname = c("x", "y"))
  )
})

test_that("rownames_to_column() and rowid_to_column() reject bad names", {
  df <- data.frame(a = 1:2)
  dup <- set_names(data.frame(1:2, 3:4), c("a", "a"))

  expect_snapshot(error = TRUE, {
    rownames_to_column(df, 1)
    rownames_to_column(df, c("x", "y"))
  })
  expect_error(rownames_to_column(df, ""), class = "tibble_error")
  expect_error(rownames_to_column(df, "..1"), class = "tibble_error")
  expect_error(rownames_to_column(dup), class = "lifecycle_error_deprecated")
  expect_error(rowid_to_column(dup), class = "lifecycle_error_deprecated")
})

test_that("rownames_to_column() and rowid_to_column() keep the order of attributes", {
  with_attributes <- function(...) {
    out <- list(a = 1:2)
    attributes(out) <- list(names = "a", row.names = 1:2, ...)
    out
  }
  df_before <- with_attributes(foo = "x", class = "data.frame")
  df_after <- with_attributes(class = "data.frame", foo = "x")
  tbl_before <- with_attributes(foo = "x", class = tibble_class)
  tbl_after <- with_attributes(class = tibble_class, foo = "x")

  class_first <- c("names", "row.names", "class", "foo")
  class_last <- c("names", "row.names", "foo", "class")

  expect_identical(
    names(attributes(rownames_to_column(df_before))),
    class_first
  )
  expect_identical(names(attributes(rownames_to_column(df_after))), class_first)
  expect_identical(
    names(attributes(rownames_to_column(tbl_before))),
    class_last
  )
  expect_identical(
    names(attributes(rownames_to_column(tbl_after))),
    class_first
  )

  expect_identical(names(attributes(rowid_to_column(df_before))), class_first)
  expect_identical(names(attributes(rowid_to_column(df_after))), class_first)
  expect_identical(names(attributes(rowid_to_column(tbl_before))), class_last)
  expect_identical(names(attributes(rowid_to_column(tbl_after))), class_first)
})

test_that("output test", {
  expect_snapshot(error = TRUE, {
    rownames_to_column(mtcars, "cyl")
    rowid_to_column(trees, "Volume")

    column_to_rownames(mtcars, "cyl")
    column_to_rownames(trees, "foo")
  })
})
