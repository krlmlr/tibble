test_that("lst handles named and unnamed NULL arguments", {
  expect_equal(lst(NULL), list("NULL" = NULL))
  expect_identical(lst(a = NULL), list(a = NULL))
  expect_identical(
    lst(NULL, b = NULL, 1:3),
    list("NULL" = NULL, b = NULL, "1:3" = 1:3)
  )
})

test_that("lst handles internal references", {
  expect_identical(lst(a = 1, b = a), list(a = 1, b = 1))
  expect_identical(lst(a = NULL, b = a), list(a = NULL, b = NULL))
})

test_that("lst supports duplicate names (#291)", {
  expect_identical(lst(a = 1, a = a + 1, b = a), list(a = 1, a = 2, b = 2))
  expect_identical(
    lst(b = 1, a = b, a = b + 1, b = a),
    list(b = 1, a = 1, a = 2, b = 2)
  )
})

test_that("lst does not warn when subsetting earlier elements", {
  expect_warning(
    expect_identical(lst(a = 1, b = 2, c = 3), list(a = 1, b = 2, c = 3)),
    NA
  )
  expect_warning(
    expect_identical(
      lst(a = 1, a = a + 1, b = NULL, c = a + 1, d = c),
      list(a = 1, a = 2, b = NULL, c = 3, d = 3)
    ),
    NA
  )
})
