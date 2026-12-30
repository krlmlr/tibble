# Usage: Rscript run.R <outdir> <libs> [rounds = 8]
#
# Times the cases of cases.R for the refs that install.R left in <libs>,
# and writes raw.csv, env.txt, summary.csv and summary.md to <outdir>.
# BENCH_ONLY is a regular expression for the names of the cases to run.
args <- commandArgs(TRUE)
if (length(args) < 2) {
  stop("Usage: Rscript run.R <outdir> <libs> [rounds]")
}
outdir <- args[[1]]
rounds <- if (length(args) > 2) suppressWarnings(as.integer(args[[3]])) else 8L
if (is.na(rounds) || rounds < 1) {
  stop("The number of rounds must be a positive integer")
}
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
outdir <- normalizePath(outdir, "/")
refs <- read.csv(file.path(args[[2]], "refs.csv"))
# So that a run that is stopped does not leave the report of an earlier one
unlink(
  file.path(
    outdir,
    c("raw.csv", "env.txt", "summary.csv", "summary.md", "workers.log")
  ),
  expand = FALSE
)
self <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
cases_file <- file.path(dirname(normalizePath(self, "/")), "cases.R")
# Away from the .Rprofile of the repository, which the processes would read
setwd(tempdir())

# A change is marked if its ratio is beyond the threshold in either direction,
# and if the confidence interval over the rounds excludes 1.
# Chosen from runs that compare a commit with itself, see README.md.
threshold <- 1.05
level <- 0.99

# Seconds that a batch of calls takes at least, long enough for a clock that ticks every few milliseconds
target <- 0.01
batches <- 5L

# Seconds without an answer after which a process is stopped
limit <- 60

# Runs ---------------------------------------------------------------------
problems <- sprintf("%s did not install", refs$label[!refs$installed])
fatal <- "head" %in% refs$label[!refs$installed]
refs <- refs[refs$installed, ]
labels <- refs$label
one_line <- function(x) gsub("[\r\n]+", " ", x)
# Leaves a report even if there is nothing to measure
give_up <- function(why) {
  writeLines(
    paste0("**", c(why, unique(problems)), "**\n"),
    file.path(outdir, "summary.md")
  )
  stop(paste(c(why, unique(problems)), collapse = "; "))
}
if (!length(labels)) {
  give_up("No ref is installed")
}

# Without this, each message waits up to 40 ms for the one before to be acknowledged.
options(socketOptions = "no-delay")

# One process per ref, and one for the data frames, all idle except for the one that runs a batch.
# They take turns after every batch, a few milliseconds apart,
# because the speed of a shared machine can change by a factor of two within seconds.
# The data frames need a process of their own:
# a process that has just run is faster, which would favor the ref that also ran them.
base_r <- if ("head" %in% labels) "data.frame"

# On Linux, the memory that a garbage collection frees goes back to the system or not,
# depending on where it lies, which doubles the cost of an allocation in some processes.
Sys.setenv(MALLOC_TRIM_THRESHOLD_ = 2^30)

# Refs that still run; `labels` are those in the report.
active <- labels

# Returns `NULL` if no ref is left.
# `failed` are the refs that have already failed to load once in this round.
start <- function(failed = character()) {
  if (!length(active)) {
    return(NULL)
  }
  names <- c(active, base_r)
  cluster <- list()
  what <- "R"
  failure <- tryCatch(
    {
      cluster$workers <- parallel::makePSOCKcluster(
        length(names),
        rscript_args = c("-e", shQuote("options(socketOptions = 'no-delay')")),
        outfile = file.path(outdir, "workers.log"),
        timeout = limit
      )
      names(cluster$workers) <- names
      cluster$pids <- unlist(parallel::clusterCall(cluster$workers, Sys.getpid))
      for (name in names) {
        what <- if (identical(name, base_r)) "head" else name
        load_ref(cluster$workers[name], refs$lib[refs$label == what])
      }
      NULL
    },
    error = function(cnd) one_line(conditionMessage(cnd))
  )
  if (is.null(failure)) {
    return(cluster)
  }
  stop_workers(cluster)
  failure <- sprintf("%s does not load in round %d (%s)", what, round, failure)
  if (!what %in% failed) {
    message(failure, ", trying again")
    notes <<- c(notes, paste0(failure, ", tried again"))
    return(start(c(failed, what)))
  }
  # Must not cost the numbers of the others, nor what this ref has so far
  report_problem(paste(failure, "for the second time"))
  # Without R itself, there is nothing left to run.
  active <<- if (what != "R") setdiff(active, what)
  if (!"head" %in% active) {
    base_r <<- NULL
  }
  start(failed)
}
load_ref <- function(worker, lib) {
  parallel::clusterCall(
    worker,
    function(lib, file) {
      library(tibble, lib.loc = lib)
      stopifnot(dirname(getNamespaceInfo("tibble", "path")) == lib)
      source(file, local = globalenv())
      use_heap()
      NULL
    },
    lib,
    cases_file
  )
}
notes <- character()
report_problem <- function(problem) {
  message(problem)
  problems <<- c(problems, problem)
  fatal <<- TRUE
}
stop_workers <- function(cluster) {
  # A process that hangs does not listen, and one that died is gone.
  if (length(cluster$pids)) {
    tools::pskill(cluster$pids, tools::SIGKILL)
  }
  for (worker in cluster$workers) {
    close(worker$con)
  }
}
# Calls a function of cases.R in one process.
# An error of the case is returned, an error of the connection is thrown.
ask <- function(cluster, label, fun, ...) {
  running <<- label
  parallel::clusterCall(
    cluster$workers[label],
    function(fun, ...) {
      tryCatch(
        list(value = do.call(fun, list(...))),
        error = function(cnd) list(error = conditionMessage(cnd))
      )
    },
    fun,
    ...
  )[[1]]
}

# Times one case in all processes
run_case <- function(cluster, name, round) {
  todo <- c(active, if (!is.null(cases[[name]]$data.frame)) base_r)
  rows <- list()
  record <- function(label, batch, answer) {
    failed <- !is.null(answer$error)
    rows[[length(rows) + 1L]] <<- data.frame(
      group = cases[[name]]$group,
      case = name,
      label,
      round,
      batch,
      calls = if (failed) NA else calls[[paste(name, label)]],
      seconds = if (failed) NA else answer$value,
      error = if (failed) one_line(answer$error) else ""
    )
    failed
  }
  for (label in todo) {
    side <- if (identical(label, base_r)) "data.frame" else "tibble"
    # Calibrated once, which is quicker, and gives each round the same work
    known <- calls[[paste(name, label)]]
    x <- ask(cluster, label, "prepare_case", name, side, target, known)
    if (is.null(x$error)) {
      calls[[paste(name, label)]] <<- x$value
    } else {
      record(label, NA, x)
      todo <- setdiff(todo, label)
    }
  }
  if (round == 1) {
    # Garbage is collected after so many calls, so refs of similar speed run the same number.
    keys <- paste(name, intersect(todo, labels))
    n <- unlist(calls[keys])
    if (length(n) && max(n) < 2 * min(n)) {
      calls[keys] <<- max(n)
    }
  }
  for (batch in seq_len(batches)) {
    for (label in sample(todo)) {
      # The data frames only give the scale, so they need less precision.
      if (identical(label, base_r) && batch > 3) {
        next
      }
      x <- ask(cluster, label, "time_case", calls[[paste(name, label)]])
      if (record(label, batch, x)) {
        todo <- setdiff(todo, label)
      }
    }
  }
  do.call(rbind, rows)
}

# The results come after the timings, so that they do not weigh on the garbage collector.
run_result <- function(cluster, name) {
  for (label in active) {
    x <- ask(cluster, label, "case_result", name)
    # Wrapped, because a list drops an element that is NULL
    results[[label]][name] <<- list(x)
  }
}

source(cases_file)
only <- Sys.getenv("BENCH_ONLY")
if (nzchar(only)) {
  cases <- cases[grepl(only, names(cases))]
}
if (!length(cases)) {
  give_up(paste("No case matches", only))
}

parts <- list()
results <- list()
calls <- list()
raw <- NULL
running <- ""
for (round in seq_len(rounds)) {
  started <- Sys.time()
  # New processes for each round, because a process can be fast or slow by chance
  cluster <- start()
  if (is.null(cluster)) {
    break
  }
  attempt <- function(name, code) {
    tryCatch(code, error = function(cnd) {
      problem <- sprintf(
        "%s died or took more than %d s in round %d, case %s (%s)",
        running,
        limit,
        round,
        name,
        one_line(conditionMessage(cnd))
      )
      report_problem(problem)
      # Not run again, because waiting for it in each round could take too long
      cases[[name]] <<- NULL
      stop_workers(cluster)
      cluster <<- start()
      NULL
    })
  }
  for (name in names(cases)) {
    rows <- attempt(name, run_case(cluster, name, round))
    parts <- c(parts, list(rows))
  }
  # After each round, so that a run that is stopped keeps its data
  raw <- do.call(rbind, parts)
  if (!is.null(raw)) {
    write.csv(raw, file.path(outdir, "raw.csv"), row.names = FALSE)
  }
  if (round == 1) {
    for (name in names(cases)) {
      attempt(name, run_result(cluster, name))
    }
  }
  if (!is.null(cluster)) {
    stop_workers(cluster)
  }
  took <- as.numeric(Sys.time() - started, units = "secs")
  cat(sprintf("Round %d of %d: %.0f s\n", round, rounds, took))
}
if (is.null(raw)) {
  give_up("No case finished")
}
refs <- refs[refs$label %in% raw$label, ]
labels <- refs$label

# Environment --------------------------------------------------------------
cpu <- switch(
  Sys.info()[["sysname"]],
  Linux = sub(
    ".*: ",
    "",
    grep("^model name", readLines("/proc/cpuinfo"), value = TRUE)
  ),
  Darwin = system2(
    "sysctl",
    c("-n", "machdep.cpu.brand_string"),
    stdout = TRUE
  ),
  Sys.getenv("PROCESSOR_IDENTIFIER")
)
versions <- vapply(
  c("rlang", "vctrs", "pillar"),
  function(p) as.character(packageVersion(p)),
  ""
)
env <- c(
  # The branch shows at once if `base` is not the intended one.
  sprintf(
    "%s: `%s`%s (tibble %s)",
    labels,
    substr(refs$sha, 1, 10),
    ifelse(
      labels == "head",
      "",
      sprintf(", merge base with `%s`", refs$ref)
    ),
    vapply(refs$lib, function(l) as.character(packageVersion("tibble", l)), "")
  ),
  paste0(R.version.string, ", ", R.version$platform),
  paste(names(versions), versions, collapse = ", "),
  paste0(c(cpu, "unknown CPU")[[1]], ", ", parallel::detectCores(), " cores")
)
writeLines(env, file.path(outdir, "env.txt"))

# Summary ------------------------------------------------------------------
ok <- raw[raw$error == "", ]
keys <- unique(raw[c("group", "case")])
cells <- tapply(
  ok$seconds,
  list(
    factor(ok$case, keys$case),
    factor(ok$round, seq_len(rounds)),
    factor(ok$batch, seq_len(batches)),
    factor(ok$label, c("base", "main", "head", "data.frame"))
  ),
  mean
)
# Seconds of one case and label, with one row per round and one column per batch
seconds <- function(case, label) {
  matrix(cells[case, , , label], rounds, batches)
}
middle <- function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)

# Ratio of two labels, from batches that ran next to each other.
# Each round gives one value, the median over its batches on the log scale.
# The result is their mean, with a t interval over the rounds.
compare <- function(x, y) {
  d <- apply(log(x / y), 1, middle)
  d <- d[!is.na(d)]
  n <- length(d)
  half <- if (n > 1) qt((1 + level) / 2, n - 1) * sd(d) / sqrt(n) else NA_real_
  ratio <- if (n) exp(mean(d)) else NA_real_
  low <- ratio * exp(-half)
  high <- ratio * exp(half)
  change <- if (is.na(half)) {
    ""
  } else if (ratio > threshold && low > 1) {
    "slower"
  } else if (ratio < 1 / threshold && high < 1) {
    "faster"
  } else {
    ""
  }
  data.frame(ratio, low, high, change)
}

against <- if ("head" %in% labels) intersect(c("base", "main"), labels)
summary <- do.call(
  rbind,
  lapply(seq_len(nrow(keys)), function(k) {
    case <- keys$case[[k]]
    row <- keys[k, ]
    for (label in c("base", "main", "head", "data.frame")) {
      row[[label]] <- middle(seconds(case, label))
    }
    for (label in c("base", "main")) {
      x <- compare(seconds(case, "head"), seconds(case, label))
      row[paste(label, names(x), sep = "_")] <- x
    }
    row$df_ratio <- compare(
      seconds(case, "head"),
      seconds(case, "data.frame")
    )$ratio
    row
  })
)
write.csv(summary, file.path(outdir, "summary.csv"), row.names = FALSE)

# Report -------------------------------------------------------------------
row_md <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
table_md <- function(columns, body) {
  c(
    row_md(columns),
    row_md(c("---", rep("---:", length(columns) - 1L))),
    apply(body, 1, row_md)
  )
}
# A pipe would end the cell.
code <- function(x) paste0("`", gsub("|", "\\|", x, fixed = TRUE), "`")
time <- function(x) {
  us <- x * 1e6
  ifelse(
    is.na(x),
    "",
    ifelse(
      us < 1000,
      paste(formatC(us, digits = 3, format = "fg", flag = "#"), "µs"),
      paste(formatC(us / 1000, digits = 3, format = "fg", flag = "#"), "ms")
    )
  )
}
# Without the trailing point that `flag = "#"` leaves
time_md <- function(x) sub("\\. ", " ", time(x))
ratio_md <- function(d, label) {
  col <- function(name) d[[paste(label, name, sep = "_")]]
  text <- sprintf("%.2f", col("ratio"))
  range <- ifelse(
    is.na(col("low")),
    "",
    sprintf(" (%.2f to %.2f)", col("low"), col("high"))
  )
  marked <- nzchar(col("change"))
  text <- ifelse(marked, sprintf("**%s %s**", text, col("change")), text)
  ifelse(is.na(col("ratio")), "", paste0(text, range))
}
cases_md <- function(d) {
  shown <- intersect(c("base", "main", "head"), labels)
  body <- cbind(
    code(d$case),
    vapply(against, function(l) ratio_md(d, l), character(nrow(d))) |>
      matrix(nrow = nrow(d)),
    vapply(shown, function(l) time_md(d[[l]]), character(nrow(d))) |>
      matrix(nrow = nrow(d)),
    time_md(d$data.frame),
    ifelse(is.na(d$df_ratio), "", sprintf("%.2f", d$df_ratio))
  )
  table_md(
    c(
      "Case",
      if (length(against)) paste("head /", against),
      shown,
      "data.frame",
      "head / data.frame"
    ),
    body
  )
}

marked <- function(d, label) nzchar(d[[paste0(label, "_change")]])
overall <- function(label) {
  change <- summary[[paste0(label, "_change")]]
  ratio <- summary[[paste0(label, "_ratio")]]
  sprintf(
    "head / %s: %d slower, %d faster, of %d cases; geometric mean of the ratios %.3f",
    label,
    sum(change == "slower"),
    sum(change == "faster"),
    sum(!is.na(ratio)),
    exp(mean(log(ratio), na.rm = TRUE))
  )
}

md <- c(paste("-", env), "")
if (length(problems) || length(notes)) {
  md <- c(
    md,
    if (length(notes)) paste("- **Note:**", notes),
    if (length(problems)) paste("- **Incomplete:**", problems),
    ""
  )
}
if (length(against)) {
  size <- do.call(
    pmax,
    c(
      lapply(against, function(l) {
        ifelse(marked(summary, l), abs(log(summary[[paste0(l, "_ratio")]])), 0)
      })
    )
  )
  # A ref that was dropped has fewer rounds than were asked for.
  n <- vapply(
    against,
    function(l) {
      length(intersect(ok$round[ok$label == "head"], ok$round[ok$label == l]))
    },
    0L
  )
  counted <- if (length(unique(n)) == 1) {
    paste(n[[1]], "round(s)")
  } else {
    paste(n, "round(s) for", against, collapse = " and ")
  }
  top <- summary[order(-size), ][seq_len(min(20, sum(size > 0))), ]
  md <- c(
    md,
    "### Biggest changes",
    "",
    paste("-", vapply(against, overall, "")),
    "",
    if (nrow(top)) cases_md(top) else "No case changed.",
    "",
    sprintf(
      paste(
        "Ratios are geometric means over %s, with a %g%% confidence interval; above 1 is slower.",
        "A change is marked if the interval excludes 1 and the ratio is above %.2f or below %.2f.",
        "Times are medians, and \"data.frame\" is base R doing the same work."
      ),
      counted,
      100 * level,
      threshold,
      1 / threshold
    ),
    ""
  )
  if (sum(size > 0) > nrow(top)) {
    md <- c(
      md,
      sprintf("%d more are marked below.", sum(size > 0) - nrow(top)),
      ""
    )
  }
}

# Output that differs between refs
first_difference <- function(x, y) {
  why <- tryCatch(all.equal(x, y), error = conditionMessage)
  why <- if (isTRUE(why)) "differs in type or storage" else why[[1]]
  substr(gsub("[\r\n]+", " ", why), 1, 200)
}
differences <- character()
for (label in intersect(against, names(results))) {
  for (case in intersect(names(results$head), names(results[[label]]))) {
    x <- results[[label]][[case]]
    y <- results$head[[case]]
    # Listed as an error instead
    if (!is.null(x$error) || !is.null(y$error)) {
      next
    }
    if (!identical(x, y)) {
      why <- first_difference(x$value, y$value)
      differences <- c(
        differences,
        sprintf("- %s, head and %s: %s", code(case), label, why)
      )
    }
  }
}
if (length(against)) {
  md <- c(
    md,
    "### Different output",
    "",
    if (length(differences)) differences else "None.",
    ""
  )
}

bad <- raw[raw$error != "", c("case", "label", "error")]
for (label in names(results)) {
  for (case in names(results[[label]])) {
    error <- results[[label]][[case]]$error
    if (!is.null(error) && !any(bad$case == case & bad$label == label)) {
      error <- paste("when its output was saved:", one_line(error))
      bad <- rbind(bad, data.frame(case, label, error))
    }
  }
}
bad <- unique(bad)
md <- c(md, "### Errors", "")
md <- c(
  md,
  if (nrow(bad)) {
    sprintf("- %s, %s: %s", code(bad$case), bad$label, bad$error)
  } else {
    "None."
  },
  "",
  "### All cases"
)
for (group in unique(summary$group)) {
  md <- c(
    md,
    "",
    paste("####", group),
    "",
    cases_md(summary[summary$group == group, ])
  )
}
con <- file(file.path(outdir, "summary.md"), "w", encoding = "UTF-8")
writeLines(md, con)
close(con)

broken <- unique(bad$case[bad$label %in% c("head", "data.frame")])
if (length(broken)) {
  fatal <- TRUE
  problems <- c(problems, paste("error on head:", broken))
}
if (fatal) {
  stop("The report is incomplete: ", paste(problems, collapse = "; "))
}
