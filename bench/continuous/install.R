# Usage: Rscript install.R <libs> [head = HEAD] [base = main] [main = main]
#
# Installs each ref into its own library below <libs>, and lists them in <libs>/refs.csv.
# `base` and `main` stand for the merge base of `head` with that ref.
# `main` is dropped where it is the same commit as `base`.
args <- commandArgs(TRUE)
if (!length(args)) {
  stop("Usage: Rscript install.R <libs> [head] [base] [main]")
}
arg <- function(i, default) {
  if (length(args) >= i && nzchar(args[[i]])) args[[i]] else default
}
dir.create(args[[1]], showWarnings = FALSE, recursive = TRUE)
libs <- normalizePath(args[[1]], "/")
self <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
root <- dirname(dirname(dirname(normalizePath(self, "/"))))

git <- function(...) {
  out <- suppressWarnings(system2(
    "git",
    shQuote(c("-C", root, ...)),
    stdout = TRUE
  ))
  if (is.null(attr(out, "status"))) out else character()
}

resolve <- function(ref) {
  if (startsWith(ref, "-")) {
    stop("Not a ref: ", ref)
  }
  # A local branch can lag behind its remote, and a checkout in CI has none.
  # `HEAD` is left out because `origin/HEAD` is the default branch.
  candidates <- c(
    if (!grepl("^HEAD\\b", ref)) paste0("refs/remotes/origin/", ref),
    ref
  )
  for (x in candidates) {
    sha <- git("rev-parse", "--verify", "--quiet", paste0(x, "^{commit}"))
    if (length(sha)) {
      return(sha)
    }
  }
  stop("Unknown ref: ", ref)
}
merge_base <- function(head, ref) {
  sha <- git("merge-base", head, resolve(ref))
  if (!length(sha)) {
    stop("No common ancestor with ", ref)
  }
  sha[[1]]
}

ref <- c(head = arg(2, "HEAD"), base = arg(3, "main"), main = arg(4, "main"))
head <- resolve(ref[["head"]])
sha <- c(
  head = head,
  base = merge_base(head, ref[["base"]]),
  main = merge_base(head, ref[["main"]])
)
if (sha[["main"]] == sha[["base"]]) {
  sha <- sha[c("head", "base")]
}

install <- function(label) {
  cat("::group::Install ", label, " (", sha[[label]], ")\n", sep = "")
  on.exit(cat("::endgroup::\n"))
  src <- tempfile("src")
  tar <- tempfile(fileext = ".tar")
  git("archive", "--format=tar", "-o", tar, sha[[label]])
  utils::untar(tar, exdir = src)
  lib <- file.path(libs, label)
  unlink(lib, recursive = TRUE)
  dir.create(lib)
  status <- system2(
    file.path(R.home("bin"), "R"),
    c(
      "CMD",
      "INSTALL",
      "--no-docs",
      "--no-test-load",
      paste0("--library=", shQuote(lib)),
      shQuote(src)
    )
  )
  status == 0 && dir.exists(file.path(lib, "tibble"))
}
installed <- vapply(names(sha), install, NA)

refs <- data.frame(
  label = names(sha),
  ref = ref[names(sha)],
  sha = sha,
  lib = file.path(libs, names(sha)),
  installed = installed
)
write.csv(refs, file.path(libs, "refs.csv"), row.names = FALSE)
print(refs[c("label", "ref", "sha", "installed")], row.names = FALSE)

# A ref that does not install must not cost the numbers of the others.
# run.R reports it, and fails where it is `head`.
for (label in names(sha)[!installed]) {
  cat("::error::", label, " (", sha[[label]], ") did not install\n", sep = "")
}
