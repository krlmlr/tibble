# The cases, and the functions that run them.
#
# Sourced by the processes that run.R starts, one for each ref, and by coverage.R, with tibble attached.
# Each case is a call to tibble, where possible with the base R call on a data frame that does the same work.
#
# Every ref runs this file, so it only uses functions that tibble exports.
# The fixtures are built without tibble, to be the same for each ref and to leave coverage to the cases.
# A new case needs a unique name, and an expression that returns its result without a side effect.

cases <- list()
case <- function(group, name, tibble, df = NULL) {
  stopifnot(!name %in% names(cases))
  cases[[name]] <<- list(
    group = group,
    tibble = substitute(tibble),
    data.frame = substitute(df)
  )
}

# Fixtures -----------------------------------------------------------------
as_tbl <- function(df) {
  class(df) <- c("tbl_df", "tbl", "data.frame")
  df
}
# Deterministic without relying on the random number generator of the R version
scramble <- function(n) (seq_len(n) * 7919) %% 10007

sqrt_abs <- function(x) sqrt(abs(x))

small_df <- data.frame(a = 1:3, b = c(1.5, -2, 3), c = c("x", "y", "z"))
small <- as_tbl(small_df)
row1 <- small_df[1, ]

mid_df <- data.frame(
  id = sprintf("id%03d", 1:100),
  a = scramble(100),
  b = scramble(100) - 5000,
  g = rep(c("u", "v", "w", "x"), 25)
)
mid <- as_tbl(mid_df)
# As many rows as a tibble shows
top_df <- mid_df[1:10, ]

long_df <- data.frame(
  a = scramble(1e5),
  b = scramble(1e5) - 5000,
  c = rep(letters[1:25], 4000)
)
long <- as_tbl(long_df)
long_rows <- as.integer(seq(1, 1e5, by = 100))

wide_list <- setNames(
  lapply(1:1000, function(i) scramble(100) + i),
  paste0("x", 1:1000)
)
wide_df <- as.data.frame(wide_list)
wide <- as_tbl(wide_df)
wide_row <- lapply(wide_list, `[[`, 1L)

num_df <- as.data.frame(matrix(scramble(1000) - 5000, 100, 10))
num <- as_tbl(num_df)
gaps_df <- num_df
gaps_df[num_df > 4000] <- NA
gaps <- as_tbl(gaps_df)
num_neg <- as.matrix(num_df) < 0

cols3 <- list(a = 1:3, b = c(1.5, -2, 3), c = c("x", "y", "z"))
cols50 <- wide_list[1:50]
dup_cols <- list(a = 1:3, a = 4:6, `b c` = 7:9)

m_dbl <- matrix(scramble(10000), 1000, 10, dimnames = list(NULL, LETTERS[1:10]))
m_plain <- unname(m_dbl)
m_int <- m_dbl
storage.mode(m_int) <- "integer"
m_lgl <- m_dbl > 5000
m_chr <- m_dbl
storage.mode(m_chr) <- "character"
basis <- poly(1:100, 3)
tab <- table(cyl = rep(4:6, 10), gear = rep(1:2, 15), am = rep(0:1, each = 15))
monthly <- ts(matrix(scramble(240), 120, 2, dimnames = list(NULL, c("u", "v"))))
rows_df <- data.frame(a = 1:32, b = scramble(32))
rownames(rows_df) <- sprintf("row %d", 1:32)
keyed_df <- data.frame(rowname = rownames(rows_df), b = scramble(32))
keyed <- as_tbl(keyed_df)

named <- setNames(scramble(100), sprintf("n%03d", 1:100))
pairs_df <- data.frame(name = names(named), value = unname(named))
pairs <- as_tbl(pairs_df)

# Calls that are too long to write out, as functions without arguments
long_call <- function(name, args) {
  as.function(list(as.call(c(as.name(name), args))), envir = globalenv())
}
tibble_50 <- long_call("tibble", lapply(cols50, `[`, 1:3))
data_frame_50 <- long_call("data.frame", lapply(cols50, `[`, 1:3))
tribble_100 <- long_call(
  "tribble",
  c(
    list(quote(~a), quote(~b), quote(~c)),
    unlist(
      lapply(1:100, function(i) list(i, i / 2, paste0("v", i))),
      recursive = FALSE
    )
  )
)

# Construction -------------------------------------------------------------
case(
  "Construct",
  "tibble(): 3 columns",
  tibble(a = 1:3, b = c(1.5, -2, 3), c = c("x", "y", "z")),
  data.frame(a = 1:3, b = c(1.5, -2, 3), c = c("x", "y", "z"))
)
case(
  "Construct",
  "tibble(): recycling",
  tibble(a = 1, b = "x", c = 1:100),
  data.frame(a = 1, b = "x", c = 1:100)
)
case(
  "Construct",
  "tibble(): columns that refer to earlier ones",
  tibble(a = 1:3, b = a * 2, c = a + b),
  {
    a <- 1:3
    b <- a * 2
    data.frame(a = a, b = b, c = a + b)
  }
)
case("Construct", "tibble(): 50 columns", tibble_50(), data_frame_50())
case(
  "Construct",
  "tibble(): list column",
  tibble(a = 1:3, l = list(1, 2:3, "x")),
  data.frame(a = 1:3, l = I(list(1, 2:3, "x")))
)
case(
  "Construct",
  "tibble(): unnamed data frame",
  tibble(small_df, d = 4:6),
  data.frame(small_df, d = 4:6)
)
case("Construct", "tibble(): packed data frame", tibble(a = 1:3, d = small_df))
case(
  "Construct",
  "tibble(): !!! with 50 columns",
  tibble(!!!cols50),
  do.call(data.frame, cols50)
)
case(
  "Construct",
  "tibble(): .rows",
  tibble(a = 1, b = "x", .rows = 100),
  data.frame(a = rep(1, 100), b = rep("x", 100))
)
case(
  "Construct",
  "tibble(): .name_repair = \"unique\"",
  tibble(a = 1:3, b = 4:6, .name_repair = "unique")
)
case("Construct", "tibble(): no columns", tibble(), data.frame())
case(
  "Construct",
  "tibble_row()",
  tibble_row(a = 1, b = "x", l = list(1:3)),
  data.frame(a = 1, b = "x", l = I(list(1:3)))
)
case("Construct", "lst()", lst(a = 1, b = a + 1, c = "x"), {
  a <- 1
  list(a = a, b = a + 1, c = "x")
})
case("Construct", "tribble(): 3 rows", tribble(~a, ~b, 1, "x", 2, "y", 3, "z"))
case("Construct", "tribble(): 100 rows", tribble_100())
case(
  "Construct",
  "tribble(): list column",
  tribble(~a, ~l, 1, 1:3, 2, "x", 3, NULL)
)
case(
  "Construct",
  "frame_matrix()",
  frame_matrix(~a, ~b, 1, 2, 3, 4, 5, 6),
  matrix(
    c(1, 2, 3, 4, 5, 6),
    ncol = 2,
    byrow = TRUE,
    dimnames = list(NULL, c("a", "b"))
  )
)
case(
  "Construct",
  "new_tibble()",
  new_tibble(cols3, nrow = 3L),
  structure(cols3, class = "data.frame", row.names = .set_row_names(3L))
)
case(
  "Construct",
  "new_tibble(): class and attributes",
  new_tibble(cols3, nrow = 3L, class = "my_tbl", source = "file", n = 3),
  structure(
    cols3,
    class = c("my_tbl", "data.frame"),
    row.names = .set_row_names(3L),
    source = "file",
    n = 3
  )
)
case("Construct", "validate_tibble()", validate_tibble(small))
case("Construct", "validate_tibble(): 1000 columns", validate_tibble(wide))

# Coercion -----------------------------------------------------------------
case("Coerce", "as_tibble(): data frame", as_tibble(small_df))
case("Coerce", "as_tibble(): data frame, 1000 columns", as_tibble(wide_df))
case("Coerce", "as_tibble(): tibble", as_tibble(small))
case("Coerce", "as_tibble(): list", as_tibble(cols3), as.data.frame(cols3))
case(
  "Coerce",
  "as_tibble(): list, 1000 columns",
  as_tibble(wide_list),
  as.data.frame(wide_list)
)
case(
  "Coerce",
  "as_tibble(): list with recycling",
  as_tibble(list(a = 1, b = 1:3)),
  as.data.frame(list(a = 1, b = 1:3))
)
case(
  "Coerce",
  "as_tibble(): double matrix, 1000 x 10",
  as_tibble(m_dbl),
  as.data.frame(m_dbl)
)
case(
  "Coerce",
  "as_tibble(): integer matrix, 1000 x 10",
  as_tibble(m_int),
  as.data.frame(m_int)
)
case(
  "Coerce",
  "as_tibble(): logical matrix, 1000 x 10",
  as_tibble(m_lgl),
  as.data.frame(m_lgl)
)
case(
  "Coerce",
  "as_tibble(): character matrix, 1000 x 10",
  as_tibble(m_chr),
  as.data.frame(m_chr)
)
case(
  "Coerce",
  "as_tibble(): matrix without column names",
  as_tibble(m_plain, .name_repair = "unique_quiet"),
  as.data.frame(m_plain)
)
case(
  "Coerce",
  "as_tibble(): table",
  as_tibble(tab),
  as.data.frame(tab, stringsAsFactors = FALSE)
)
case("Coerce", "as_tibble(): poly", as_tibble(basis), as.data.frame(basis))
case("Coerce", "as_tibble(): NULL", as_tibble(NULL), as.data.frame(NULL))
case("Coerce", "as_tibble(): ts", as_tibble(monthly), as.data.frame(monthly))
case(
  "Coerce",
  "as_tibble(): rownames = \"name\"",
  as_tibble(rows_df, rownames = "name"),
  data.frame(name = rownames(rows_df), rows_df, row.names = NULL)
)
case(
  "Coerce",
  "as_tibble_row(): vector",
  as_tibble_row(c(a = 1, b = 2, c = 3)),
  as.data.frame(as.list(c(a = 1, b = 2, c = 3)))
)
case(
  "Coerce",
  "as_tibble_row(): list",
  as_tibble_row(list(a = 1, b = "x")),
  as.data.frame(list(a = 1, b = "x"))
)
case(
  "Coerce",
  "as_tibble_col()",
  as_tibble_col(1:3, "a"),
  data.frame(a = 1:3)
)
case("Coerce", "as.data.frame()", as.data.frame(small))
case("Coerce", "as.data.frame(): 1000 columns", as.data.frame(wide))
case(
  "Coerce",
  "enframe(): named",
  enframe(named),
  data.frame(name = names(named), value = unname(named))
)
case(
  "Coerce",
  "enframe(): unnamed",
  enframe(1:100),
  data.frame(name = 1:100, value = 1:100)
)
case(
  "Coerce",
  "enframe(): name = NULL",
  enframe(named, name = NULL),
  data.frame(value = unname(named))
)
case(
  "Coerce",
  "deframe()",
  deframe(pairs),
  setNames(pairs_df$value, pairs_df$name)
)

case("Coerce", "is_tibble()", is_tibble(small), is.data.frame(small_df))

# Extraction ---------------------------------------------------------------
case("Extract", "x$a", small$a, small_df$a)
case("Extract", "x[[\"a\"]]", small[["a"]], small_df[["a"]])
case("Extract", "x[[2]]", small[[2]], small_df[[2]])
case(
  "Extract",
  "x[[fct]]",
  small[[factor("b")]],
  small_df[[as.character(factor("b"))]]
)
case("Extract", "x[[2, \"b\"]]", small[[2, "b"]], small_df[[2, "b"]])

# Subsetting ---------------------------------------------------------------
case("Subset", "x[\"a\"]", small["a"], small_df["a"])
case("Subset", "x[c(\"a\", \"b\")]", small[c("a", "b")], small_df[c("a", "b")])
case("Subset", "x[-1]", small[-1], small_df[-1])
case(
  "Subset",
  "x[lgl]",
  small[c(TRUE, FALSE, TRUE)],
  small_df[c(TRUE, FALSE, TRUE)]
)
case("Subset", "x[i, ]", small[2:3, ], small_df[2:3, ])
case("Subset", "x[-i, ]", mid[-(1:10), ], mid_df[-(1:10), ])
case("Subset", "x[lgl, ]", mid[mid$b > 0, ], mid_df[mid_df$b > 0, ])
case(
  "Subset",
  "x[chr, ]",
  small[c("1", "3"), ],
  small_df[c("1", "3"), ]
)
case("Subset", "x[i, j]", small[2:3, "a"], small_df[2:3, "a", drop = FALSE])
case(
  "Subset",
  "x[, j]",
  small[, c("a", "b")],
  small_df[, c("a", "b")]
)
case(
  "Subset",
  "x[i, j, drop = TRUE]",
  small[2:3, "a", drop = TRUE],
  small_df[2:3, "a", drop = TRUE]
)
case(
  "Subset",
  "x[lgl matrix], 100 x 10",
  num[num_neg],
  num_df[num_neg]
)
case("Subset", "head()", head(mid), head(mid_df))
case(
  "Subset",
  "x[i, ]: 1000 of 1e5 rows",
  long[long_rows, ],
  long_df[long_rows, ]
)
case(
  "Subset",
  "x[lgl, ]: 1e5 rows",
  long[long$b > 0, ],
  long_df[long_df$b > 0, ]
)
case(
  "Subset",
  "x[order(x$a), ]: 1e5 rows",
  long[order(long$a), ],
  long_df[order(long_df$a), ]
)
case("Subset", "x[i, ]: 1000 columns", wide[1:10, ], wide_df[1:10, ])
case("Subset", "x[j]: 1000 columns", wide[500:1], wide_df[500:1])

# Subassignment ------------------------------------------------------------
# `x` is local to the case, so that the assignment copies as it does for a user.
case(
  "Assign",
  "x$a <- update",
  {
    x <- small
    x$a <- 4:6
    x
  },
  {
    x <- small_df
    x$a <- 4:6
    x
  }
)
case(
  "Assign",
  "x$d <- add",
  {
    x <- small
    x$d <- 4:6
    x
  },
  {
    x <- small_df
    x$d <- 4:6
    x
  }
)
case(
  "Assign",
  "x$a <- NULL",
  {
    x <- small
    x$a <- NULL
    x
  },
  {
    x <- small_df
    x$a <- NULL
    x
  }
)
case(
  "Assign",
  "x[[\"a\"]] <- update",
  {
    x <- small
    x[["a"]] <- 4:6
    x
  },
  {
    x <- small_df
    x[["a"]] <- 4:6
    x
  }
)
case(
  "Assign",
  "x[[\"d\"]] <- add",
  {
    x <- small
    x[["d"]] <- 4:6
    x
  },
  {
    x <- small_df
    x[["d"]] <- 4:6
    x
  }
)
case(
  "Assign",
  "x[[\"a\"]] <- NULL",
  {
    x <- small
    x[["a"]] <- NULL
    x
  },
  {
    x <- small_df
    x[["a"]] <- NULL
    x
  }
)
case(
  "Assign",
  "x[j] <- list",
  {
    x <- small
    x[c("a", "b")] <- list(4:6, 7)
    x
  },
  {
    x <- small_df
    x[c("a", "b")] <- list(4:6, 7)
    x
  }
)
case(
  "Assign",
  "x[2:3] <- lapply(x[2:3], f)",
  {
    x <- mid
    x[2:3] <- lapply(x[2:3], sqrt_abs)
    x
  },
  {
    x <- mid_df
    x[2:3] <- lapply(x[2:3], sqrt_abs)
    x
  }
)
case(
  "Assign",
  "x[] <- lapply(x, f)",
  {
    x <- small
    x[] <- lapply(x, rev)
    x
  },
  {
    x <- small_df
    x[] <- lapply(x, rev)
    x
  }
)
case(
  "Assign",
  "x[i, ] <- row",
  {
    x <- small
    x[2, ] <- row1
    x
  },
  {
    x <- small_df
    x[2, ] <- row1
    x
  }
)
case(
  "Assign",
  "x[i, j] <- value",
  {
    x <- small
    x[2, "b"] <- 0
    x
  },
  {
    x <- small_df
    x[2, "b"] <- 0
    x
  }
)
case(
  "Assign",
  "x[i, j] <- NA",
  {
    x <- small
    x[2, "b"] <- NA
    x
  },
  {
    x <- small_df
    x[2, "b"] <- NA
    x
  }
)
case(
  "Assign",
  "x$d <- NA, then x[i, \"d\"] <- value",
  {
    x <- small
    x$d <- NA
    x[2, "d"] <- "z"
    x
  },
  {
    x <- small_df
    x$d <- NA
    x[2, "d"] <- "z"
    x
  }
)
case(
  "Assign",
  "x[i, new] <- value",
  {
    x <- small
    x[2, "d"] <- 0
    x
  },
  {
    x <- small_df
    x[2, "d"] <- 0
    x
  }
)
case(
  "Assign",
  "x[[i, j]] <- value",
  {
    x <- small
    x[[2, "b"]] <- 0
    x
  },
  {
    x <- small_df
    x[[2, "b"]] <- 0
    x
  }
)
case(
  "Assign",
  "x[lgl, j] <- value: 1e5 rows",
  {
    x <- long
    x[x$b < 0, "b"] <- 0
    x
  },
  {
    x <- long_df
    x[x$b < 0, "b"] <- 0
    x
  }
)
case(
  "Assign",
  "x[x < 0] <- 0: 100 x 10",
  {
    x <- num
    x[x < 0] <- 0
    x
  },
  {
    x <- num_df
    x[x < 0] <- 0
    x
  }
)
case(
  "Assign",
  "x[is.na(x)] <- 0: 100 x 10",
  {
    x <- gaps
    x[is.na(x)] <- 0
    x
  },
  {
    x <- gaps_df
    x[is.na(x)] <- 0
    x
  }
)
case(
  "Assign",
  "x[n + 1, ] <- row",
  {
    x <- mid
    x[nrow(x) + 1, ] <- list("id101", 1, 2, "u")
    x
  },
  {
    x <- mid_df
    x[nrow(x) + 1, ] <- list("id101", 1, 2, "u")
    x
  }
)
case(
  "Assign",
  "x[[j]] <- update: 1000 columns",
  {
    x <- wide
    x[["x500"]] <- 0
    x
  },
  {
    x <- wide_df
    x[["x500"]] <- 0
    x
  }
)
case(
  "Assign",
  "x[i, ] <- row: 1000 columns",
  {
    x <- wide
    x[2, ] <- wide_row
    x
  },
  {
    x <- wide_df
    x[2, ] <- wide_row
    x
  }
)
case(
  "Assign",
  "x$b[i] <- value in a loop of 10",
  {
    x <- mid
    for (i in 1:10) {
      x$b[i] <- i
    }
    x
  },
  {
    x <- mid_df
    for (i in 1:10) {
      x$b[i] <- i
    }
    x
  }
)
case(
  "Assign",
  "x[i, \"b\"] <- value in a loop of 10",
  {
    x <- mid
    for (i in 1:10) {
      x[i, "b"] <- i
    }
    x
  },
  {
    x <- mid_df
    for (i in 1:10) {
      x[i, "b"] <- i
    }
    x
  }
)
case(
  "Assign",
  "names(x) <- value",
  {
    x <- small
    names(x) <- c("u", "v", "w")
    x
  },
  {
    x <- small_df
    names(x) <- c("u", "v", "w")
    x
  }
)

# Rows, columns, row names -------------------------------------------------
case(
  "Rows and columns",
  "add_row(): at the end",
  add_row(small, a = 4L, b = 0, c = "w"),
  rbind(small_df, data.frame(a = 4L, b = 0, c = "w"))
)
case(
  "Rows and columns",
  "add_row(): .before",
  add_row(small, a = 4L, .before = 2)
)
case(
  "Rows and columns",
  "add_column(): at the end",
  add_column(small, d = 4:6),
  cbind(small_df, d = 4:6)
)
case(
  "Rows and columns",
  "add_column(): .before",
  add_column(small, d = 0, .before = "b"),
  cbind(small_df[1], d = 0, small_df[2:3])
)
case(
  "Rows and columns",
  "rownames_to_column()",
  rownames_to_column(rows_df),
  data.frame(rowname = rownames(rows_df), rows_df, row.names = NULL)
)
case(
  "Rows and columns",
  "rowid_to_column()",
  rowid_to_column(small),
  cbind(rowid = seq_len(nrow(small_df)), small_df)
)
case(
  "Rows and columns",
  "column_to_rownames()",
  column_to_rownames(keyed),
  {
    x <- keyed_df
    rownames(x) <- x$rowname
    x$rowname <- NULL
    x
  }
)
case(
  "Rows and columns",
  "remove_rownames()",
  remove_rownames(rows_df),
  {
    x <- rows_df
    rownames(x) <- NULL
    x
  }
)
case("Rows and columns", "has_rownames()", has_rownames(rows_df))

# Names --------------------------------------------------------------------
case(
  "Names",
  "as_tibble(): .name_repair = \"minimal\"",
  as_tibble(dup_cols, .name_repair = "minimal")
)
case(
  "Names",
  "as_tibble(): .name_repair = \"unique_quiet\"",
  as_tibble(dup_cols, .name_repair = "unique_quiet")
)
case(
  "Names",
  "as_tibble(): .name_repair = \"universal_quiet\"",
  as_tibble(dup_cols, .name_repair = "universal_quiet"),
  as.data.frame(dup_cols)
)
case(
  "Names",
  "as_tibble(): .name_repair = <function>",
  as_tibble(cols3, .name_repair = toupper)
)

# Functions from base R that call the methods ------------------------------
case("Base R on tibbles", "rbind()", rbind(small, small), {
  rbind(small_df, small_df)
})
case("Base R on tibbles", "cbind()", cbind(small, d = 1), {
  cbind(small_df, d = 1)
})
case("Base R on tibbles", "split()", split(mid, mid$g), split(mid_df, mid_df$g))
case("Base R on tibbles", "unique()", unique(mid), unique(mid_df))
case(
  "Base R on tibbles",
  "merge()",
  merge(mid, mid[c("id", "a")], by = "id"),
  merge(mid_df, mid_df[c("id", "a")], by = "id")
)
case(
  "Base R on tibbles",
  "transform()",
  transform(mid, a = a + b),
  transform(mid_df, a = a + b)
)

# Display ------------------------------------------------------------------
case("Display", "tbl_sum()", tbl_sum(small))
# An end-to-end figure: nearly all of this time is spent in pillar.
case("Display", "format() (mostly pillar)", format(mid), format(top_df))
case("Display", "str()", capture.output(str(small)), {
  capture.output(str(small_df))
})

# Conditions that are caught -----------------------------------------------
case(
  "Caught conditions",
  "tibble(): duplicate names",
  tryCatch(tibble(a = 1, a = 2), error = identity)
)
case(
  "Caught conditions",
  "tibble(): incompatible sizes",
  tryCatch(tibble(a = 1:2, b = 1:3), error = identity),
  tryCatch(data.frame(a = 1:2, b = 1:3), error = identity)
)
case(
  "Caught conditions",
  "as_tibble(): not a vector",
  tryCatch(as_tibble(list(a = 1, b = mean)), error = identity),
  tryCatch(as.data.frame(list(a = 1, b = mean)), error = identity)
)
case(
  "Caught conditions",
  "x$unknown",
  suppressWarnings(small$unknown)
)
case(
  "Caught conditions",
  "x[\"unknown\"]",
  tryCatch(small["unknown"], error = identity),
  tryCatch(small_df["unknown"], error = identity)
)
case(
  "Caught conditions",
  "x[i, j] <- incompatible type",
  tryCatch(
    {
      x <- small
      x[2, "a"] <- "x"
    },
    error = identity
  )
)

# Running ------------------------------------------------------------------
# Compiled functions, as the code in a package is, that find the fixtures in the global environment
compile <- function(body, args = NULL) {
  compiler::cmpfun(as.function(c(args, body), envir = globalenv()))
}

# Leaves the process with a heap that has been through several garbage collections,
# as in a session that runs for a while.
# In a new process, an allocation gets memory that the system still has to provide,
# and that takes longer than the allocation itself.
use_heap <- function() {
  # Large vectors, 600 MB in total, and small ones, which R keeps in pages of its own.
  # Each loop triggers about ten collections, see `gcinfo()`, and both together take less than a second.
  for (i in 1:20000) {
    numeric(4000)
  }
  for (i in 1:5e5) {
    numeric(1)
  }
  invisible(gc())
}

# Seconds for a batch of calls
time_batch <- function(f, reps) {
  start <- Sys.time()
  f(reps)
  as.numeric(Sys.time() - start, units = "secs")
}

# Compiles a case, and unless `reps` is given,
# finds the number of calls that takes at least `target` seconds.
prepare_case <- function(name, side, target, reps = NULL) {
  body <- cases[[name]][[side]]
  f <- compile(
    bquote(
      for (.i in seq_len(reps)) {
        .(body)
      }
    ),
    alist(reps = )
  )
  # So that no case pays for the garbage of the one before
  gc(full = FALSE)
  # The first call can be much slower than the others.
  time_batch(f, 1L)
  prepared <<- f
  if (!is.null(reps)) {
    return(reps)
  }
  # On a busy machine, one batch can take several times longer than the next,
  # so a batch is long enough only if the shortest of three is.
  reps <- 1L
  for (step in 1:30) {
    t <- time_batch(f, reps)
    if (t >= target) {
      t <- min(t, time_batch(f, reps), time_batch(f, reps))
    }
    if (t >= target) {
      break
    }
    # A coarse clock can show no time at all, which says little about the number of calls that is missing.
    factor <- if (t > 0) min(50, 1.1 * target / t) else 4
    reps <- as.integer(min(1e7, ceiling(reps * factor)))
  }
  reps
}
prepared <- NULL

# Seconds per call of the case that was prepared last
time_case <- function(reps) {
  time_batch(prepared, reps) / reps
}

case_result <- function(name) {
  normalize(compile(cases[[name]]$tibble)())
}

# Replaces what legitimately varies between two runs or two refs:
# environments with their addresses, source references, bytecode,
# and the calls that led to a condition.
normalize <- function(x) {
  if (is.environment(x)) {
    return("<environment>")
  }
  if (is.function(x)) {
    return(paste(deparse(x, control = NULL), collapse = "\n"))
  }
  if (typeof(x) %in% c("externalptr", "weakref", "bytecode")) {
    return(paste0("<", typeof(x), ">"))
  }
  # `attributes()` also expands compact row names, which have several forms.
  a <- attributes(x)
  a <- a[setdiff(sort(names(a)), c("srcref", "srcfile", "wholeSrcref"))]
  attributes(x) <- NULL
  if (is.language(x)) {
    x <- paste(deparse(x), collapse = "\n")
  } else if (is.list(x)) {
    if ("condition" %in% a$class) {
      keep <- a$names != "trace"
      x <- x[keep]
      a$names <- a$names[keep]
    }
    x <- lapply(x, normalize)
  }
  if (length(a)) list(value = x, attributes = lapply(a, normalize)) else x
}

# Runs each case exactly once, for coverage.R.
# Deprecated calls are not worth measuring, so a warning from one that slips in is shown.
run_once <- function() {
  options(lifecycle_verbosity = "warning", warn = 1)
  for (x in cases) {
    eval(x$tibble, new.env(parent = globalenv()))
  }
}
