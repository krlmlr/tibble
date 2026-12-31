# Continuous benchmarks

The workflow `bench` runs these benchmarks on Linux, macOS and Windows for each pull request that touches the code.
It compares up to three refs:

- `head`: the last commit of the pull request.
- `base`: the merge base with the branch that the pull request targets.
- `main`: the merge base with `main`, left out where it is the same commit as `base`.

For a pull request that is stacked on another one, `head / base` is its own effect, and `head / main` that of the stack so far.
The reports are in the summary of the workflow run, in the job log, and in the artifacts.
Each run that is not canceled also posts a new comment on its pull request, with the changes on all platforms and a link to that summary.
The run of a pull request from a fork must not write, so there the workflow `bench-link` posts only the link when the run completes.
It posts nothing if a newer commit was pushed or the pull request was closed in the meantime.
It runs from the default branch, so a change to it takes effect only once it is merged.
A change in speed never fails the job, but a case that errors on `head` or a process that dies or hangs does.

## Run locally

From the root of the repository, compare the last commit with `main`:

```sh
Rscript bench/continuous/install.R /tmp/libs HEAD main && Rscript bench/continuous/run.R /tmp/bench /tmp/libs
```

The report is `/tmp/bench/summary.md`.
Only what is committed counts, and any commit, branch or tag can stand in for `HEAD` and `main`.
Like in the workflow, the second one stands for its merge base with the first one.
It is looked up at `origin` first, because a local copy of it can be out of date.
Nothing beyond base R and the packages that tibble imports is needed.

Set `BENCH_ONLY` to a regular expression to run only the cases with a matching name.
A third argument to `run.R` sets the number of rounds, 8 by default.
With two refs, a round takes about half a minute.

## Read the report

- Each round starts one new process per ref, and the processes take turns every few milliseconds.
  The speed of a shared machine changes all the time, and this way the changes affect all refs alike.
- A ratio is formed from neighboring batches, with their median taken in each round.
  The report shows the geometric mean over the rounds with a 99% confidence interval, above 1 is slower.
- Each process first fills its heap and has it collected several times, as in a session that has run for a while.
  Otherwise memory that is new to the process makes every allocation look more expensive than it is.
  What remains is that the timings of a case cover a few hundredths of a second in each round.
  They include few garbage collections, and the median leaves out a batch that is hit by one,
  so the cost of collecting much garbage is understated.
  On Linux, the processes also keep freed memory instead of returning it to the system, which sessions do by default.
  To judge a change that is about allocations, measure it in a long run as well.
- A change is marked if the interval excludes 1 and the ratio is beyond 5%.
  Comparing a commit with itself marks one or two of more than a hundred cases, so a single mark can be chance.
  A mark on more than one platform, or one that a second run repeats, is a better sign.
- A ref that does not load is tried once more in the same round, with a note in the report.
  After a second failure it is left out of the rounds that follow, and the job fails.
  It keeps the numbers from the rounds before, and the report says how many rounds each ratio covers.
- With fewer rounds the intervals become much wider, and only large changes are marked.
- "data.frame" is base R doing the same work on a data frame, where there is such a call.
- The C code is compiled with the default flags of R, not with those for debugging that the `.Rprofile` of the repository sets.
- "Different output" lists the cases that return something else on `head` than on the other refs.
  It ignores what always varies, such as environments and the trace of an error.

## Files

- `cases.R`: the cases with their fixtures, and the functions that run them.
  It always comes from the checkout, and runs with each ref, so it only uses what tibble exports.
- `install.R`: installs each ref into its own library.
- `run.R`: runs the cases and writes `raw.csv`, `env.txt`, `summary.csv` and `summary.md`.
- `compare.R`: puts the `summary.csv` of several platforms side by side.
- `coverage.R`: reports how much of tibble's code the cases run, and which functions they leave out.
  Run it with `Rscript bench/continuous/coverage.R`, it needs the covr package.

This line only tests the workflow.
