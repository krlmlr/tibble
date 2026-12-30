# Usage: Rscript coverage.R [out.md]
#
# Runs each case once, with the coverage of tibble's code recorded, to show what the benchmarks leave out.
# Needs the covr package.
args <- commandArgs(TRUE)
self <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
here <- dirname(normalizePath(self, "/"))
root <- dirname(dirname(here))
out <- if (length(args)) {
  file.path(normalizePath(dirname(args[[1]]), "/"), basename(args[[1]]))
} else {
  stdout()
}
# The .Rprofile of the repository sets its own flags for the compiler.
Sys.unsetenv("R_MAKEVARS_USER")
setwd(tempdir())

# Code that is out of scope by nature
out_of_scope <- c(
  # Deprecated or superseded
  "R/deprecated.R",
  "R/dftbl.R",
  "R/tidy_names.R",
  "R/print.R",
  # Vendored helpers
  "R/compat-friendly-type.R",
  "R/compat-lazyeval.R",
  "R/compat-lifecycle.R",
  "R/compat-purrr.R",
  "R/compat-strrep.R",
  # Interactive, or only for tests and documentation
  "R/view.R",
  "R/galley.R",
  "R/ansi.R",
  # Option factories
  "R/aaa-options.R",
  "R/options-tibble.R",
  "R/options.R",
  # Runs when the package is loaded or built
  "R/aaa-r-version.R",
  "R/zzz.R"
)

# A copy, because covr compiles the C code in place
src <- file.path(tempfile("src"), "tibble")
dir.create(src, recursive = TRUE)
file.copy(
  file.path(root, c("DESCRIPTION", "NAMESPACE", "LICENSE", "R", "src")),
  src,
  recursive = TRUE
)
unlink(
  list.files(
    file.path(src, "src"),
    "[.](o|so|dll|gcda|gcno)$",
    full.names = TRUE
  ),
  expand = FALSE
)
coverage <- covr::package_coverage(
  src,
  type = "none",
  quiet = FALSE,
  code = sprintf(
    "source(\"%s\", local = globalenv()); run_once()",
    file.path(here, "cases.R")
  )
)

lines <- covr::tally_coverage(coverage, by = "line")
lines$filename <- gsub("\\", "/", lines$filename, fixed = TRUE)
percent <- function(d) 100 * mean(d$value > 0)
count <- function(d) sprintf("%d of %d lines", sum(d$value > 0), nrow(d))
scoped <- lines[!lines$filename %in% out_of_scope, ]

# Functions that only build error messages: abort_*(), msg_*(), and those that no other function calls.
# No case is needed for each of them.
definitions <- list()
for (file in list.files(file.path(src, "R"), "[.][rR]$", full.names = TRUE)) {
  for (x in as.list(parse(file))) {
    if (is.call(x) && identical(x[[1]], quote(`<-`)) && is.name(x[[2]])) {
      definitions[[as.character(x[[2]])]] <- all.names(x[[3]])
    }
  }
}
callers <- function(f) {
  found <- names(definitions)[vapply(definitions, function(x) f %in% x, NA)]
  generic <- sub("[.].*", "", f)
  c(setdiff(found, f), if (generic != f) intersect(generic, names(definitions)))
}
exported <- parseNamespaceFile("tibble", dirname(src))$exports
for_errors <- grep("^(abort|msg)_", names(definitions), value = TRUE)
repeat {
  more <- Filter(
    function(f) length(callers(f)) && all(callers(f) %in% for_errors),
    setdiff(names(definitions), c(for_errors, exported))
  )
  if (!length(more)) {
    break
  }
  for_errors <- c(for_errors, more)
}
no_errors <- scoped[!scoped$functions %in% for_errors, ]

row_md <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
files <- split(lines, lines$filename)
files <- files[order(vapply(files, percent, 0), names(files))]
is_scoped <- !names(files) %in% out_of_scope
file_table <- c(
  row_md(c("File", "Covered", "Lines")),
  row_md(c("---", "---:", "---:")),
  vapply(
    files[is_scoped],
    function(d) {
      row_md(c(
        paste0("`", d$filename[[1]], "`"),
        sprintf("%.0f%%", percent(d)),
        nrow(d)
      ))
    },
    ""
  )
)
list_md <- function(x) {
  if (length(x)) paste(paste0("`", x, "`"), collapse = ", ") else "none"
}
none <- names(files)[vapply(files, percent, 0) == 0]

functions <- tapply(
  scoped$value > 0,
  paste0(scoped$filename, ": ", scoped$functions),
  any
)
uncovered <- names(functions)[!functions]
is_error <- sub(".*: ", "", uncovered) %in% for_errors

md <- c(
  "## Coverage of the benchmark cases",
  "",
  sprintf("- All code: %.1f%%, %s", percent(lines), count(lines)),
  sprintf("- Code in scope: %.1f%%, %s", percent(scoped), count(scoped)),
  sprintf(
    "- Code in scope without the functions that only build error messages: %.1f%%, %s",
    percent(no_errors),
    count(no_errors)
  ),
  paste(
    "- In scope and without coverage:",
    list_md(setdiff(none, out_of_scope))
  ),
  paste(
    "- Out of scope and without coverage:",
    list_md(intersect(none, out_of_scope))
  ),
  paste(
    "- Out of scope:",
    list_md(intersect(out_of_scope, names(files)))
  ),
  "",
  "### Files in scope",
  "",
  file_table,
  "",
  "### Functions in scope that no case calls",
  "",
  if (any(!is_error)) paste0("- `", uncovered[!is_error], "`") else "None.",
  "",
  paste(
    "Functions that only build error messages:",
    list_md(sub(".*: ", "", uncovered[is_error]))
  )
)
writeLines(md, out)
