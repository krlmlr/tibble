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

test_that("lst() doesn't evaluate values", {
  value <- structure(list(1), class = "foo")
  fun <- function() 1

  expect_identical(
    lst(a = 1:3, b = NULL, !!!list(c = value, d = fun, e = NULL)),
    list(a = 1:3, b = NULL, c = value, d = fun, e = NULL)
  )
  expect_identical(lst(!!!list(a = 1, a = 2), b = a), list(a = 1, a = 2, b = 2))
  expect_identical(lst(a = quote(b)), list(a = quote(b)))
  expect_identical(lst(a = expression(1, b)), list(a = expression(1, b)))
})

test_that("the last lst() element with the same name wins, even if it is `NULL`", {
  expect_identical(
    lst(a = 1, a = NULL, b = is.null(a)),
    list(a = 1, a = NULL, b = TRUE)
  )
  expect_identical(
    lst(a = NULL, a = 1, b = a),
    list(a = NULL, a = 1, b = 1)
  )
})

test_that("functions created in lst() see the elements defined before them", {
  b <- "outside"

  out <- lst(
    a = 1,
    f = function() list(a, b),
    a = 2,
    b = 3,
    g = function() list(a, b)
  )
  expect_identical(out$f(), list(1, "outside"))
  expect_identical(out$g(), list(2, 3))
})

test_that("formulas and quosures created in lst() see the elements defined before them", {
  out <- lst(a = 1, f = ~a, q = quo(a), a = 2)
  expect_identical(eval(f_rhs(out$f), f_env(out$f)), 1)
  expect_identical(eval_tidy(out$q), 1)
})

test_that("functions created in lst() keep the environment of their quosure", {
  q1 <- local({
    x <- "first"
    quo(function() x)
  })
  q2 <- local({
    x <- "second"
    quo(x)
  })

  out <- lst(f = !!q1, y = !!q2)
  expect_identical(out$f(), "first")
  expect_identical(out$y, "second")
})

test_that("assignments in lst() don't affect later elements", {
  expect_identical(
    lst(
      a = 1,
      b = {
        a <- 2
        a
      },
      c = {
        a <<- 3
        a
      },
      d = a
    ),
    list(a = 1, b = 2, c = 3, d = 1)
  )

  out <- lst(
    n = 0,
    up = function() n <<- n + 1,
    down = function() n <<- n - 1,
    first = up(),
    m = n
  )
  expect_identical(out$m, 0)
  expect_identical(out$up(), 2)
  expect_identical(out$down(), -1)
})

test_that("lst() supports the .data pronoun", {
  expect_identical(
    lst(a = 1, a = 2, b = .data$a, c = .data[["b"]]),
    list(a = 1, a = 2, b = 2, c = 2)
  )
  expect_error(lst(a = 1, b = .data$c, c = 2), class = "rlang_error")
})
