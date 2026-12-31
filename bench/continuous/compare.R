# Usage: Rscript compare.R <out.md> <platform=summary.csv>...
#
# Sets the results of run.R from several platforms side by side.
# Only ratios are shown, because times from different machines say nothing about tibble.
args <- commandArgs(TRUE)
if (length(args) < 2) {
  stop("Usage: Rscript compare.R <out.md> <platform=summary.csv>...")
}
platforms <- sub("=.*$", "", args[-1])
files <- sub("^[^=]*=", "", args[-1])
results <- lapply(files, function(f) {
  d <- read.csv(
    f,
    colClasses = c(base_change = "character", main_change = "character")
  )
  # A column without any change is read as missing.
  d[c("base_change", "main_change")][is.na(d[c(
    "base_change",
    "main_change"
  )])] <- ""
  d
})
names(results) <- platforms

keys <- unique(do.call(rbind, lapply(results, `[`, c("group", "case"))))
# One row per case, one column per platform
pick <- function(column) {
  x <- vapply(
    results,
    function(d) as.character(d[[column]][match(keys$case, d$case)]),
    character(nrow(keys))
  )
  matrix(x, nrow(keys), dimnames = list(NULL, platforms))
}
number <- function(x) `storage.mode<-`(x, "double")

row_md <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
table_md <- function(columns, body) {
  c(
    row_md(columns),
    row_md(c("---", rep("---:", length(columns) - 1L))),
    apply(body, 1, row_md)
  )
}
code <- function(x) paste0("`", gsub("|", "\\|", x, fixed = TRUE), "`")

against <- c("base", "main")
ratio <- lapply(paste0(against, "_ratio"), function(x) number(pick(x)))
change <- lapply(paste0(against, "_change"), function(x) {
  x <- pick(x)
  ifelse(is.na(x), "", x)
})
names(ratio) <- names(change) <- against
against <- against[vapply(ratio, function(x) any(!is.na(x)), NA)]

ratio_cells <- function(label) {
  x <- ratio[[label]]
  text <- ifelse(is.na(x), "", sprintf("%.2f", x))
  marked <- nzchar(change[[label]])
  text[marked] <- sprintf("**%s %s**", text[marked], change[[label]][marked])
  text
}
df_ratio <- number(pick("df_ratio"))
body <- cbind(
  code(keys$case),
  do.call(cbind, lapply(against, ratio_cells)),
  ifelse(is.na(df_ratio), "", sprintf("%.2f", df_ratio))
)
columns <- c(
  "Case",
  if (length(against)) {
    paste0("head / ", rep(against, each = length(platforms)), ", ", platforms)
  },
  paste0("head / data.frame, ", platforms)
)

md <- c(
  "## Platforms side by side",
  "",
  "Ratios above 1 are slower, and changes are marked as in the report of each platform.",
  ""
)
for (label in against) {
  for (platform in platforms) {
    x <- change[[label]][, platform]
    mean <- exp(mean(log(ratio[[label]][, platform]), na.rm = TRUE))
    md <- c(
      md,
      sprintf(
        "- head / %s on %s: %d slower, %d faster; geometric mean of the ratios %.3f",
        label,
        platform,
        sum(x == "slower"),
        sum(x == "faster"),
        mean
      )
    )
  }
}
if (length(against)) {
  # A change that several platforms show is more likely to be real.
  marks <- Reduce(`+`, lapply(change[against], function(x) rowSums(x != "")))
  size <- do.call(
    pmax,
    c(
      lapply(against, function(label) {
        x <- abs(log(ratio[[label]]))
        x[change[[label]] == ""] <- 0
        apply(x, 1, max)
      })
    )
  )
  top <- order(-marks, -size)[seq_len(min(20, sum(marks > 0)))]
  md <- c(
    md,
    "",
    "### Changes, those on most platforms first",
    "",
    if (length(top)) {
      table_md(columns, body[top, , drop = FALSE])
    } else {
      "No case changed."
    }
  )
}
md <- c(md, "", "### All cases")
for (group in unique(keys$group)) {
  md <- c(
    md,
    "",
    paste("####", group),
    "",
    table_md(columns, body[keys$group == group, , drop = FALSE])
  )
}
writeLines(md, args[[1]])
