test_that("set_repaired_names()", {
  x <- set_names(1:3, letters[1:3])
  expect_equal(set_repaired_names(x), x)
  expect_tibble_abort(
    set_repaired_names(1, repair_hint = FALSE),
    abort_column_names_cannot_be_empty(1, repair_hint = FALSE)
  )
})

test_that("repaired_names()", {
  expect_equal(repaired_names(letters[1:3], repair_hint = FALSE), letters[1:3])
  expect_tibble_abort(
    repaired_names(c(""), repair_hint = FALSE),
    abort_column_names_cannot_be_empty(1, repair_hint = FALSE)
  )
  expect_tibble_abort(
    repaired_names(c("..1"), repair_hint = FALSE),
    abort_column_names_cannot_be_dot_dot(1, repair_hint = FALSE)
  )
  expect_tibble_abort(
    repaired_names(c("a", "a"), repair_hint = FALSE),
    abort_column_names_must_be_unique("a", repair_hint = FALSE)
  )
  expect_equal(
    repaired_names(c("a", "a"), .name_repair = "minimal"),
    c("a", "a")
  )
})

test_that("set_repaired_names() keeps attributes and adds names to empty objects", {
  x <- structure(list(a = 1, b = 2), class = "foo", bar = "baz")
  expect_identical(set_repaired_names(x, repair_hint = FALSE), x)

  df <- data.frame(a = 1:2, b = 3:4, row.names = c("x", "y"))
  expect_identical(set_repaired_names(df, repair_hint = FALSE), df)

  expect_identical(
    set_repaired_names(list(), repair_hint = FALSE),
    set_names(list(), character())
  )
  expect_identical(
    set_repaired_names(set_names(list(), character()), repair_hint = FALSE),
    set_names(list(), character())
  )
})

test_that("set_repaired_names() doesn't modify its input", {
  x <- list(a = 1, b = 2)
  out <- set_repaired_names(x, repair_hint = FALSE)
  out$a <- 3
  names(out)[[2]] <- "c"
  expect_identical(x, list(a = 1, b = 2))

  x <- list(a = 1, a = 2)
  out <- set_repaired_names(
    x,
    repair_hint = FALSE,
    .name_repair = "unique_quiet"
  )
  expect_named(out, c("a...1", "a...2"))
  expect_named(x, c("a", "a"))
})

test_that("as_tibble() removes attributes from names", {
  name <- structure(c(a = "A", b = "B"), foo = "bar")

  x <- structure(list(1:2, 3:4), names = name)
  expect_identical(attributes(names(x)), attributes(name))
  expect_identical(names(as_tibble(x)), c("A", "B"))

  df <- structure(data.frame(1:2, 3:4), names = name)
  expect_identical(attributes(names(df)), attributes(name))
  expect_identical(names(as_tibble(df)), c("A", "B"))
  expect_identical(
    names(set_repaired_names(df, repair_hint = FALSE)),
    c("A", "B")
  )
})

test_that("add_column() calls the `names<-` method of a subclass", {
  calls <- 0
  # Methods in the global environment are found from everywhere
  rlang::local_bindings(
    `names<-.tibble_test_names` = function(x, value) {
      calls <<- calls + 1
      attr(x, "assigned") <- value
      NextMethod()
    },
    .env = globalenv()
  )

  df <- structure(
    list(a = 1:2),
    class = c("tibble_test_names", "data.frame"),
    row.names = 1:2
  )
  out <- set_repaired_names(df, repair_hint = FALSE)
  expect_identical(attr(out, "assigned"), "a")

  calls <- 0
  out <- add_column(df, b = 3:4)
  expect_gt(calls, 0)
  expect_named(out, c("a", "b"))
})

test_that("repaired_names() returns valid names unchanged", {
  expect_identical(
    repaired_names(character(), repair_hint = FALSE),
    character()
  )

  # Names that only resemble `..1` or `...`
  name <- c(".", "..", "..a", "..0", "....", "a...1", "a b", "if", "NA")
  expect_identical(repaired_names(name, repair_hint = FALSE), name)

  name <- structure(c(x = "a", y = "b"), foo = "bar")
  expect_identical(repaired_names(name, repair_hint = FALSE), name)
})

test_that("repaired_names() checks names in all supported forms of `.name_repair`", {
  check_forms <- list(
    "check_unique",
    c(foo = "check_unique"),
    structure("check_unique", class = "foo"),
    c("check_unique", "unique")
  )

  for (.name_repair in check_forms) {
    expect_identical(
      repaired_names(
        c("a", "b"),
        repair_hint = FALSE,
        .name_repair = .name_repair
      ),
      c("a", "b")
    )
    expect_tibble_abort(
      repaired_names(
        c("a", "a"),
        repair_hint = FALSE,
        .name_repair = .name_repair
      ),
      abort_column_names_must_be_unique("a", repair_hint = FALSE)
    )
  }
})

test_that("repaired_names() applies other repair strategies to valid names", {
  repair <- function(.name_repair) {
    repaired_names(
      c("a b", "c"),
      repair_hint = FALSE,
      .name_repair = .name_repair,
      quiet = TRUE
    )
  }

  expect_identical(repair("minimal"), c("a b", "c"))
  expect_identical(repair("unique"), c("a b", "c"))
  expect_identical(repair("universal"), c("a.b", "c"))
  expect_identical(repair(c("universal", "check_unique")), c("a.b", "c"))
  expect_identical(repair(toupper), c("A B", "C"))
  expect_identical(repair(~ paste0(.x, "_")), c("a b_", "c_"))

  expect_error(repair("foo"))
  expect_error(repair(character()))
  expect_error(repair(NA_character_))
  expect_error(repair(factor("check_unique")))
  expect_error(repair(1))
})

test_that("repaired_names() rejects missing names", {
  # The class of the error depends on the version of vctrs
  expect_error(repaired_names(c("a", NA), repair_hint = FALSE))
  expect_error(as_tibble(set_names(list(1, 2), c("a", NA))))
})

test_that("repaired_names() compares names across encodings", {
  utf8 <- "\u00e9"
  latin1 <- iconv(utf8, "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")

  expect_identical(
    Encoding(repaired_names(c(latin1, "a"), repair_hint = FALSE)),
    c("latin1", "unknown")
  )
  expect_error(
    repaired_names(c(latin1, utf8), repair_hint = FALSE),
    class = "tibble_error_column_names_must_be_unique"
  )

  bytes <- "\xe9"
  Encoding(bytes) <- "bytes"
  expect_identical(
    repaired_names(c(bytes, "a"), repair_hint = FALSE),
    c(bytes, "a")
  )
})

test_that("repaired_names() evaluates the names before `.name_repair`", {
  order <- character()
  repaired_names(
    {
      order <- c(order, "name")
      "a"
    },
    repair_hint = FALSE,
    .name_repair = {
      order <- c(order, ".name_repair")
      "check_unique"
    }
  )
  expect_identical(order, c("name", ".name_repair"))
})

test_that("needs_no_repair() is conservative", {
  expect_true(needs_no_repair(c("a", "b"), "check_unique"))
  expect_true(needs_no_repair("a", eval(formals(repaired_names)$.name_repair)))

  expect_false(needs_no_repair(c("a", "a"), "check_unique"))
  expect_false(needs_no_repair(c("a", ""), "check_unique"))
  expect_false(needs_no_repair(c("a", NA), "check_unique"))
  expect_false(needs_no_repair("...", "check_unique"))
  expect_false(needs_no_repair("..1", "check_unique"))
  expect_false(needs_no_repair(NULL, "check_unique"))
  expect_false(needs_no_repair(1, "check_unique"))

  # Declared as UTF-8, but not valid
  invalid <- "\xff\xfe"
  Encoding(invalid) <- "UTF-8"
  expect_false(needs_no_repair(invalid, "check_unique"))

  expect_false(needs_no_repair("a", "unique"))
  expect_false(needs_no_repair("a", "minimal"))
  expect_false(needs_no_repair("a", c("unique", "check_unique")))
  expect_false(needs_no_repair("a", character()))
  expect_false(needs_no_repair("a", NULL))
  expect_false(needs_no_repair("a", factor("check_unique")))
  expect_false(needs_no_repair("a", quote(check_unique)))
  expect_false(needs_no_repair("a", identity))
})

test_that("output test", {
  skip_if_not_installed("vctrs", "0.3.8.9001")

  expect_snapshot(error = TRUE, {
    repaired_names(letters[1:3], repair_hint = FALSE)
    repaired_names("", repair_hint = FALSE)
    repaired_names("", repair_hint = TRUE)
    repaired_names(c("a", "a"), repair_hint = FALSE)
    repaired_names("..1", repair_hint = FALSE)
    repaired_names(c("a", "a"), repair_hint = FALSE, .name_repair = "universal")
    repaired_names(
      c("a", "a"),
      repair_hint = FALSE,
      .name_repair = "universal",
      quiet = TRUE
    )
    repaired_names(c("if"), repair_hint = FALSE, .name_repair = "universal")
  })
})
