## ===========================================================================
## The parallel layer end to end: each workers_per_config width on three
## mirai daemons, an interrupt on inner daemons and its resume, the inner
## daemons' start-up, and the engine contract
## ===========================================================================
##
## Rscript .github/scripts/parallel-end-to-end.R
##
## Run it from the repository root, against an installed build of the same
## checkout (R CMD INSTALL .). The cross-platform workflow runs it on GitHub's
## Windows and macOS runners. It runs on Linux too, where the checks that
## count processes (Windows only) are reported as not run.
##
## Settings, from the environment:
##
##   HORIZONS_E2E_OUT            where the outputs go (default: a new
##                               directory, horizons-e2e-<date>-<time>, in
##                               the system's temporary directory, so it
##                               outlives the run; the first INFO line names
##                               it)
##   HORIZONS_E2E_CACHE          where the KSSL library is cached (default:
##                               horizons' own cache, where select_training()
##                               keeps it, so later runs reuse it)
##   HORIZONS_E2E_TESTS          the tests/testthat directory part D reads
##                               (default: tests/testthat under the working
##                               directory)
##   HORIZONS_E2E_ONLY           "contract" runs part D alone
##   HORIZONS_E2E_CONTRACT_DESC  passes part D's test_file() the name of one
##                               describe block, to run that block alone
##   HORIZONS_E2E_INTERRUPT      "hook" interrupts part B's child through the
##                               in-process hook rather than an OS interrupt
##
## What runs. control_horizons(workers_per_config = w) sets how many of the
## user's mirai daemons each configuration (or fit() member) uses
## (?control_horizons). On n daemons the width is min(w, n). At w = 1 each
## configuration is one task on one daemon. At 1 < w < n each one's task
## starts w inner daemons on its daemon's host (start_inner_daemons():
## mirai::daemons(url = local_url()) and launch_local() there, with R_LIBS and
## one BLAS and OpenMP thread set while they start), takes w of the n slots,
## and resets them as the task ends, however it ends. At w = n configurations
## run one at a time from the session and tune sends their folds to the n
## daemons directly, with no inner daemon. Processes, signals, environments
## and library paths behave differently on Windows, macOS and Linux, so each
## platform needs its own run.
##
## The data are public: 500 topsoil KSSL samples with total carbon from
## OSSL's KSSL library (CC-BY, downloaded and cached on first use), 400 to
## train on and 100 to predict. The grid is four configurations (plsr, rf,
## xgboost and cubist on snv with PCA), 4 folds, on mirai::daemons(3), so each
## case is reachable: w = 2 is one group of two with one worker unused, and
## w = 3 the full width, its 4 folds in 2 rounds per tune call. horizons fits
## each Cubist model in a process of its own, so at w = 2 an inner daemon
## starts those processes: three levels under the user's daemon.
##
## Every parallel run must be identical (identical(), no tolerance) to the
## same run made sequentially in this session. That holds where BLAS runs on
## one thread, so this session pins it to one (RhpcBLASctl, when installed)
## before the sequential reference: R's own BLAS on Windows has one thread
## anyway, and an OpenBLAS elsewhere would otherwise run the reference on
## several while horizons pins the daemons to one.
##
## Each run's plan line (the tree's "Parallel:" line, from evaluate() and
## fit() with verbose on, captured) and layout record (evaluation$layout,
## models$layout; ?evaluate, ?fit) are checked against what they should be
## for this grid: the record worked here from its formulas, not read from
## horizons (width min(w, n); groups floor(n / w) below n and 1 at it; unused
## the remainder n mod w, plus the empty groups when there are fewer units
## than groups, plus the workers past the fold count in each busy group;
## order "longest first"; reruns 0), and the line written out in full.
##
## A trace on start_inner_daemons(), installed on each of the user's daemons
## with mirai::everywhere() and in this session, records each start: the
## seconds from its call to its return (all n connected, and each set up as
## a daemon is for a unit), whether they connected, and, on Windows, the
## processes under the daemon (ps::ps_children(), recursive) with whether
## each runs `mirai::daemon(` (an inner daemon: a separately fitted model's
## process runs `mirai:::.daemon(`) and R_LIBS, OMP_NUM_THREADS and
## OPENBLAS_NUM_THREADS from its environment, as plain strings (ps returns
## the environment as a Dlist, a class that subsetting and unname() keep,
## so identical() against a string fails however right the value is). It
## sends no task to the inner daemons and draws nothing random. In this
## session no start may happen at any width: it would set daemons on the
## user's own profile.
##
## Inner processes left are counted from ps: this check's mirai daemons
## running now (`mirai::daemon(` on their command line, and this check's
## HORIZONS_E2E_TAG in their environment, so another run on the machine is
## not counted), against the count with only the user's three daemons up, so
## a difference is an inner daemon (a separately fitted model's process runs
## `mirai:::.daemon(` and is not counted). Windows only; on Linux and macOS
## the counts are not taken (this check reads no command line there) and
## those checks are reported as not run.
##
##   A. Each width to the end. A0: the sequential reference, no daemons set:
##      evaluate(), fit(n_best = 2) and predict(). A1, A2, A3: the same on
##      three daemons of their own at workers_per_config = 1, 2 and 3. Checks
##      for each: evaluate()'s and fit()'s plan lines and layout records (and
##      none recorded by the reference); at w = 2 every configuration's and
##      every member's inner daemons connected, two each, and no log note
##      that a pool did not connect or stopped; at w = 1 and 3 no start on the
##      daemons; at every width none in this session; after evaluate() and
##      after fit() no profile left set on the user's daemons, all three
##      connected, the same three; (Windows) no inner daemon process left
##      after evaluate(), fit() and predict(); and identical to the
##      sequential reference (evaluate()'s results tables, runtime_secs set
##      aside: every configuration's status, metrics and chosen
##      hyperparameters, and the other tables; its scoring record; fit()'s
##      members, their results and out-of-fold predictions; predict()).
##   B. Interrupted part-way through a configuration on inner daemons, then
##      resumed. A child session (callr) sets mirai::daemons(3) and runs
##      evaluate() at workers_per_config = 2 into a checkpoint directory.
##      There the configurations run one at a time, and the session writes
##      each one's checkpoint as it collects it, before it sends the next, so
##      the second start of inner daemons comes after the first checkpoint.
##      This process waits, up to 30 minutes, for the trace on the child's
##      daemons to see that second start, then waits two seconds and
##      interrupts the child (with the first OS interrupt that reaches a
##      control child running a bare Sys.sleep() loop, or the in-process hook
##      when none does). If the second start does not come in that time, or
##      evaluate() ends first, no interrupt is sent and B's interrupt checks
##      fail saying so, since there was nothing to interrupt. The child
##      records how evaluate() ended, the checkpoints and the run files in the
##      output directory's tmp/ then and once its daemons are idle, counts the
##      inner daemons left (for up to 30 s) and checks its daemons: all three
##      connected, no profile set on any, a task runs. Then this process sets
##      daemons of its own and calls evaluate() at workers_per_config = 2 into
##      the same directory, which resumes from the checkpoints, then
##      fit(n_best = 2) and predict() as in A2. Checks: the interrupt landed
##      while a configuration's inner daemons ran, with some but not all
##      configurations checkpointed; evaluate() ended by it; (Windows) no
##      inner daemon process left once the daemons were idle; the user's
##      daemons usable after; the resumed evaluate() read back every
##      checkpoint the interrupted run wrote (the tree's "from checkpoint"
##      count) and ran the rest; its layout record is its own (its units the
##      configurations left); the resumed evaluate(), fit() and predict()
##      identical to the sequential reference, as in A; no run file left in
##      the output directory's tmp/ after the resumed evaluate() (the payload
##      and the fold preparations, the cache the interrupt kept), and nothing
##      new under this session's tempdir() after it, nor after fit() and
##      predict(); (Windows) no inner daemon process left after them.
##   C. The inner daemons' start-up time: each start's seconds in A2
##      (evaluate()'s and fit()'s) and B (the interrupted run's, and the
##      resumed run's evaluate() and fit()) (INFO), and a check that every
##      start connected (within INNER_START_SECONDS); on Windows, a check that
##      each start's inner daemons (the processes under its daemon running
##      `mirai::daemon(`, at least n of them) started with OMP_NUM_THREADS
##      and OPENBLAS_NUM_THREADS at 1 and R_LIBS naming its daemon's library
##      paths, in order, compared normalized (separators, case, empty and
##      trailing entries).
##   D. The engine contract: tests/testthat/test-engine-contract.R, with its
##      helpers, run by testthat::test_file() against the installed horizons,
##      with NOT_CRAN and HORIZONS_SLOW_TESTS on, so every engine's tests run
##      where the platform allows. Each test is a check: PASS, FAIL with its
##      messages, or a skip recorded as INFO with its reason (a skip is the
##      platform or a missing package, never the behaviour under test; a
##      model whose packages are not installed skips by name). A test that
##      skips for the slow tier is a FAIL, since the tier is on here: as in
##      R-CMD-check.yaml's "Check the slow tier ran", a misspelt or dropped
##      variable must not pass as a skip.
##
## Output in HORIZONS_E2E_OUT: summary.txt (each check PASS or FAIL, a check
## not run SKIP, and what each step saw, INFO), each run's tree, child.log,
## and the results as .rds. Exits 1 if a check fails.

suppressPackageStartupMessages(library(horizons))

### The default outputs go beside tempdir(), not in it: R removes tempdir()
### when the session ends, and with it the summary and child.log
OUT   <- Sys.getenv("HORIZONS_E2E_OUT",
                    file.path(dirname(tempdir()), format(Sys.time(), "horizons-e2e-%Y%m%d-%H%M%S")))
CACHE <- Sys.getenv("HORIZONS_E2E_CACHE")
RUN   <- OUT
if (nzchar(CACHE)) {
  dir.create(CACHE, recursive = TRUE, showWarnings = FALSE)
  options(horizons.cache_dir = CACHE)
}
dir.create(RUN, recursive = TRUE, showWarnings = FALSE)
options(horizons.library_download = TRUE, horizons.verbose = FALSE)

summary_file <- file.path(RUN, "summary.txt")
cat("", file = summary_file)
say <- function(...) {
  line <- sprintf(...)
  cat(line, "\n", sep = "")
  cat(line, "\n", sep = "", file = summary_file, append = TRUE)
}
failed <- character()
check <- function(name, ok, detail = "") {
  ok <- isTRUE(ok)
  if (!ok) failed <<- c(failed, name)
  say("%s  %s%s", if (ok) "PASS" else "FAIL", name, if (nzchar(detail)) paste0(" (", detail, ")") else "")
}
not_run <- function(name, why) say("SKIP  %s (%s)", name, why)
info <- function(...) say("INFO  %s", sprintf(...))
`%||%` <- function(a, b) if (is.null(a)) b else a

info("outputs in %s; the KSSL library cached in %s", normalizePath(OUT, winslash = "/"),
     getOption("horizons.cache_dir", tools::R_user_dir("horizons", which = "cache")))

## A wait that never ends fails the run instead of running to the job's
## timeout
with_deadline <- function(expr, seconds) {
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  expr
}
timed <- function(label, expr) {
  t0 <- Sys.time()
  value <- force(expr)
  info("%s: %.1f s", label, as.numeric(difftime(Sys.time(), t0, units = "secs")))
  value
}

windows   <- .Platform$OS.type == "windows"
N_DAEMONS <- 3L
FOLDS     <- 4L
N_BEST    <- 2L

## BLAS on one thread in this session (the header says why); horizons pins
## the daemons' itself
blas <- if (requireNamespace("RhpcBLASctl", quietly = TRUE)) {
  RhpcBLASctl::blas_set_num_threads(1L)
  sprintf("BLAS pinned to one thread in this session (now %s)", format(RhpcBLASctl::blas_get_num_procs()))
} else "RhpcBLASctl not installed, BLAS threads in this session left as R set them"
### INNER_START_SECONDS is internal; read from the package so the value
### reported is the one the installed build uses
info("%s; %s; horizons %s, mirai %s, nanonext %s, tune %s, rules %s, ps %s; %d cores; INNER_START_SECONDS %s; %s",
     R.version.string, utils::sessionInfo()$running, packageVersion("horizons"), packageVersion("mirai"),
     packageVersion("nanonext"), packageVersion("tune"), packageVersion("rules"), packageVersion("ps"),
     parallel::detectCores(), format(horizons:::INNER_START_SECONDS), blas)

## This check's processes carry HORIZONS_E2E_TAG, and so does every process
## they start; another run on the machine does not
tag <- paste0("horizons-e2e-", Sys.getpid(), "-", format(Sys.time(), "%H%M%S"))
Sys.setenv(HORIZONS_E2E_TAG = tag)

## ---------------------------------------------------------------------------
## D. The engine contract, defined here and run after C
## ---------------------------------------------------------------------------

one_line <- function(x) substr(gsub("\\s+", " ", paste(x, collapse = " ")), 1, 400)

contract <- function() {

  tests <- Sys.getenv("HORIZONS_E2E_TESTS", file.path("tests", "testthat"))
  file  <- file.path(tests, "test-engine-contract.R")
  check("D: the engine contract's tests were found", file.exists(file), file)
  if (!file.exists(file)) return(invisible(NULL))
  info("engine contract: %s, against horizons %s at %s", normalizePath(file, winslash = "/"),
       packageVersion("horizons"), find.package("horizons"))
  if (!requireNamespace("testthat", quietly = TRUE)) {
    check("D: the engine contract ran", FALSE, "testthat is not installed")
    return(invisible(NULL))
  }

  desc <- Sys.getenv("HORIZONS_E2E_CONTRACT_DESC")
  Sys.setenv(NOT_CRAN = "true", HORIZONS_SLOW_TESTS = "true")
  res <- tryCatch(timed("the engine contract (test-engine-contract.R, slow tier)",
    testthat::test_file(file, package = "horizons", load_package = "installed", reporter = "summary",
                        stop_on_failure = FALSE, desc = if (nzchar(desc)) desc)),
    error = function(e) { check("D: the engine contract ran", FALSE, one_line(conditionMessage(e))); NULL })
  if (is.null(res)) return(invisible(NULL))

  messages <- function(t, cls) vapply(Filter(function(e) inherits(e, cls), t$results), conditionMessage, character(1))
  ### helper-tier.R's skip reason, the string R-CMD-check.yaml greps for
  tier_skip <- "slow tier (set HORIZONS_SLOW_TESTS"
  n <- c(pass = 0L, fail = 0L, skip = 0L)
  for (t in res) {
    bad   <- c(messages(t, "expectation_failure"), messages(t, "expectation_error"))
    skips <- messages(t, "expectation_skip")
    name  <- paste("D: contract:", t$test)
    if (length(bad)) {
      n[["fail"]] <- n[["fail"]] + 1L
      check(name, FALSE, one_line(bad))
    } else if (any(grepl(tier_skip, skips, fixed = TRUE))) {
      n[["fail"]] <- n[["fail"]] + 1L
      check(name, FALSE, paste("skipped for the slow tier, which this check turns on:", one_line(skips)))
    } else if (length(skips)) {
      n[["skip"]] <- n[["skip"]] + 1L
      info("SKIP %s (%s)", name, one_line(skips))
    } else {
      n[["pass"]] <- n[["pass"]] + 1L
      check(name, TRUE)
    }
  }
  info("engine contract: %d tests, %d passed, %d failed, %d skipped", length(res), n[["pass"]], n[["fail"]], n[["skip"]])
  saveRDS(as.data.frame(res), file.path(RUN, "contract.rds"))

}

finish <- function() {
  if (length(failed)) {
    say("RESULT: %d check(s) failed: %s", length(failed), paste(failed, collapse = "; "))
    quit(status = 1)
  }
  say("RESULT: every check passed")
}

if (Sys.getenv("HORIZONS_E2E_ONLY") == "contract") {
  contract()
  finish()
  quit(status = 0)
}

## Parts A to C need a horizons with workers_per_config and inner daemons
stopifnot(exists("start_inner_daemons", envir = asNamespace("horizons"), inherits = FALSE),
          "workers_per_config" %in% names(formals(control_horizons)))

## This check's mirai daemons running now (Windows; NA elsewhere)
tagged_daemons <- function(tag) {
  if (.Platform$OS.type != "windows") return(NA_integer_)
  n <- 0L
  for (p in ps::ps_pids()) {
    h   <- tryCatch(ps::ps_handle(p), error = function(e) NULL)
    if (is.null(h)) next
    cmd <- tryCatch(paste(ps::ps_cmdline(h), collapse = " "), error = function(e) "")
    if (!grepl("mirai::daemon(", cmd, fixed = TRUE)) next
    env <- tryCatch(ps::ps_environ(h)[["HORIZONS_E2E_TAG"]], error = function(e) NA_character_)
    if (identical(unname(env), tag)) n <- n + 1L
  }
  n
}

## The trace on start_inner_daemons(), installed on a daemon or in this
## session: one .rds per start in `dir`, and `flag` created once a start has
## connected. A trace installed before on the same process is replaced. The
## function is internal, so the trace reaches it through the namespace.
install_start_log <- function(dir, flag) {
  ns <- asNamespace("horizons")
  if (!exists("start_inner_daemons", envir = ns, inherits = FALSE)) return(FALSE)
  state <- new.env()
  on_start <- function(n) {
    state$t0 <- Sys.time(); state$n <- n
    invisible(NULL)
  }
  on_started <- function(value) {
    suppressWarnings(tryCatch({
      secs <- as.numeric(difftime(Sys.time(), state$t0, units = "secs"))
      kids <- if (.Platform$OS.type == "windows") {
        tryCatch(ps::ps_children(ps::ps_handle(), recursive = TRUE), error = function(e) list())
      } else list()
      children <- lapply(kids, function(h) tryCatch({
        e   <- ps::ps_environ(h)
        val <- function(v) if (v %in% names(e)) as.character(unclass(e)[[v]]) else NA_character_
        cmd <- tryCatch(paste(ps::ps_cmdline(h), collapse = " "), error = function(e) "")
        list(pid = ps::ps_pid(h), name = ps::ps_name(h), daemon = grepl("mirai::daemon(", cmd, fixed = TRUE),
             R_LIBS = val("R_LIBS"), OMP_NUM_THREADS = val("OMP_NUM_THREADS"), OPENBLAS_NUM_THREADS = val("OPENBLAS_NUM_THREADS"))
      }, error = function(e) list(pid = NA_integer_, name = NA_character_, daemon = FALSE)))
      saveRDS(list(pid = Sys.getpid(), n = state$n, started = value, secs = secs, at = Sys.time(),
                   lib = .libPaths(), children = children),
              file.path(dir, sprintf("start-%d-%s.rds", Sys.getpid(), format(Sys.time(), "%H%M%OS3"))))
      if (isTRUE(value) && nzchar(flag)) file.create(flag)
    }, error = function(e) NULL))
    invisible(NULL)
  }
  ### untrace() fails on a function that is not traced
  if (inherits(get("start_inner_daemons", envir = ns), "functionWithTrace")) {
    suppressMessages(untrace("start_inner_daemons", where = ns))
  }
  suppressMessages(trace("start_inner_daemons", where = ns, print = FALSE,
                         tracer = bquote(.(on_start)(n)), exit = bquote(.(on_started)(returnValue(NA)))))
  TRUE
}

## The start records a trace wrote
read_starts <- function(dir) {
  f <- list.files(dir, pattern = "^start-.*\\.rds$", full.names = TRUE)
  lapply(f, readRDS)
}
starts_connected <- function(starts) vapply(starts, function(s) isTRUE(s$started), logical(1))
starts_asked     <- function(starts) vapply(starts, function(s) as.integer(s$n %||% NA_integer_), integer(1))

## The layout record a run of `units` configurations (or members) should
## have on n daemons at workers_per_config = w, with k folds, longest first,
## worked from its formulas
expected_layout <- function(w, n, units, k) {
  width  <- min(w, n)
  full   <- width >= n
  groups <- if (full) 1L else n %/% width
  busy   <- min(groups, units)
  unused <- (if (full) 0L else n %% width) +                  # the remainder
    (if (full) 0L else max(groups - units, 0L) * width) +     # the empty groups
    busy * max(width - k, 0L)                                 # the workers past the folds
  list(workers_per_config = as.integer(w), width = as.integer(width), groups = as.integer(groups),
       unused = as.integer(unused), order = "longest first", reruns = 0L)
}
same_layout <- function(x, expected) {
  is.list(x) && setequal(names(x), names(expected)) && identical(x[names(expected)], expected)
}
describe_layout <- function(x) {
  if (is.null(x)) return("NULL")
  paste(names(x), vapply(x, function(v) paste(format(v), collapse = "/"), character(1)), sep = " ", collapse = ", ")
}

## The plan lines, by width, as horizons should print them for this grid
## (four configurations, two members, four folds) on three daemons
expected_lines <- list(
  c(evaluate = "Parallel: 3 configurations at a time, one worker each (3 daemons); longest first.",
    fit      = "Parallel: 2 members at a time, one worker each (3 daemons, 1 unused); longest first."),
  c(evaluate = "Parallel: one configuration at a time on 2 workers (3 daemons, 1 unused); longest first.",
    fit      = "Parallel: one member at a time on 2 workers (3 daemons, 1 unused); longest first."),
  c(evaluate = "Parallel: one configuration at a time on all 3 daemons; longest first. 4 folds on 3 workers run in 2 rounds per tune call.",
    fit      = "Parallel: one member at a time on all 3 daemons; longest first. 4 folds on 3 workers run in 2 rounds per tune call.")
)

## The plan line in a captured tree, without the tree's prefix
plan_line <- function(out) {
  hit <- grep("Parallel:", out, value = TRUE, fixed = TRUE)
  if (length(hit) == 0L) return(NA_character_)
  paste(trimws(substring(hit, regexpr("Parallel:", hit, fixed = TRUE))), collapse = " | ")
}

## The configurations a captured tree says it read back from checkpoints
## (its Configs line's "from checkpoint"), 0 when it read none, NA with no
## Configs line
read_back <- function(out) {
  line <- grep("Configs: ", out, value = TRUE, fixed = TRUE)
  if (length(line) == 0L) return(NA_integer_)
  m <- regmatches(line[1], regexpr("[0-9]+(?= from checkpoint)", line[1], perl = TRUE))
  if (length(m) == 0L) 0L else as.integer(m)
}

## The run files in an output directory's tmp/ (the payload and the fold
## preparations), and a description
run_files <- function(output_dir) {
  d <- file.path(output_dir, "tmp")
  if (!dir.exists(d)) return(character(0))
  sort(list.files(d, all.files = TRUE, no.. = TRUE))
}
describe_files <- function(files) if (length(files)) paste(files, collapse = ", ") else "nothing"
payloads <- function(files) files[grepl("^payload-.*\\.rds$|\\.rds\\.tmp$", files)]

## What this session's tempdir() holds, but this check's own output (when
## HORIZONS_E2E_OUT names a directory under it), relative to it
temp_files <- function() {
  td  <- normalizePath(tempdir(), winslash = "/", mustWork = FALSE)
  out <- normalizePath(OUT, winslash = "/", mustWork = FALSE)
  f   <- normalizePath(list.files(td, recursive = TRUE, all.files = TRUE, include.dirs = TRUE, no.. = TRUE,
                                  full.names = TRUE), winslash = "/", mustWork = FALSE)
  f   <- f[f != out & !startsWith(f, paste0(out, "/"))]
  sort(substring(f, nchar(td) + 2L))
}

## ---------------------------------------------------------------------------
## The data: 500 topsoil KSSL samples with total carbon
## ---------------------------------------------------------------------------

### resolve_source() is internal: it is how horizons reads a registered
### library, and there is no exported way yet to get one as data
lib  <- timed("the KSSL library", horizons:::resolve_source("kssl", ask = FALSE, verbose = TRUE)$pool)
a    <- lib$data$analysis
pred <- lib$data$role_map$variable[lib$data$role_map$role == "predictor"]

set.seed(307)
rows <- sort(sample(which(!is.na(a$total_carbon) & !is.na(a$upper_depth_cm) & a$upper_depth_cm < 30), 500))
df   <- data.frame(sample_id = sprintf("K%03d", seq_along(rows)), a[rows, pred], check.names = FALSE)
y    <- data.frame(sample_id = df$sample_id, total_carbon = a$total_carbon[rows])
rm(lib, a); invisible(gc())

train <- add_response(spectra(df[1:400, ], id_col = "sample_id"), source = y[1:400, ], variable = "total_carbon")
new   <- spectra(df[401:500, ], id_col = "sample_id")

configured <- validate(configure(train,
  outcome             = "total_carbon",
  models              = c("plsr", "rf", "xgboost", "cubist"),
  preprocessing       = "snv",
  feature_selection   = "pca",
  cv_folds            = FOLDS,
  grid_size           = 4L,
  bayesian_iter       = 2L,
  final_bayesian_iter = 2L))

configs    <- configured$config$configs
config_ids <- configs$config_id
stopifnot(length(config_ids) == 4L)
info("%d training rows x %d predictors, %d configurations (%s), %d folds, %d rows to predict; %d daemons",
     nrow(train$data$analysis), length(pred), length(config_ids), paste(config_ids, collapse = ", "), FOLDS,
     nrow(new$data$analysis), N_DAEMONS)

stopifnot(is.null(mirai::info()))

## The user's daemons, connected; their pids
start_daemons <- function() {
  mirai::daemons(N_DAEMONS)
  t0 <- Sys.time()
  while (mirai::info()[["connections"]] < N_DAEMONS) {
    if (difftime(Sys.time(), t0, units = "secs") > 120) stop(sprintf("the %d daemons did not connect within 120 s", N_DAEMONS))
    Sys.sleep(0.1)
  }
  unlist(with_deadline(mirai::everywhere(Sys.getpid())[], 60))
}

## The user's daemons as a run leaves them: whether any has a profile set,
## how many are connected, their pids
daemons_state <- function() {
  list(sets        = unlist(with_deadline(mirai::everywhere(mirai::daemons_set())[], 60)),
       connections = mirai::info()[["connections"]],
       pids        = unlist(with_deadline(mirai::everywhere(Sys.getpid())[], 60)))
}

eval_control <- function(w, dir, verbose = FALSE) {
  control_horizons(allow_par = TRUE, workers_per_config = w, output_dir = dir, verbose = verbose)
}

## No daemon of this check's left from an earlier part (Windows), so a count
## taken next is the user's three daemons' alone
none_left <- function(seconds = 30) {
  t0 <- Sys.time()
  while (isTRUE(tagged_daemons(tag) > 0L) && difftime(Sys.time(), t0, units = "secs") < seconds) Sys.sleep(0.5)
  n <- tagged_daemons(tag)
  if (isTRUE(n > 0L)) info("%d of this check's mirai daemons still running %d s after the last part's ended", n, seconds)
  invisible(n)
}

## ---------------------------------------------------------------------------
## A0. The sequential reference
## ---------------------------------------------------------------------------

run_reference <- function() {
  ev <- timed("A0 evaluate(), sequential", with_deadline(
    evaluate(configured, seed = 307L, control = control_horizons(verbose = FALSE)), 3600))
  ft <- timed("A0 fit(), sequential", with_deadline(
    fit(ev, n_best = N_BEST, seed = 307L, control = control_horizons(verbose = FALSE)), 3600))
  pr <- predict(ft, new)
  list(eval = ev, fit = ft, pred = pr)
}
ref <- tryCatch(run_reference(), error = function(e) { check("A0, the sequential reference, ran", FALSE, conditionMessage(e)); NULL })
if (!is.null(ref)) {
  check("A0: the sequential run records no layout (evaluation$layout and models$layout NULL)",
        is.null(ref$eval$evaluation$layout) && is.null(ref$fit$models$layout),
        sprintf("%s; %s", describe_layout(ref$eval$evaluation$layout), describe_layout(ref$fit$models$layout)))
}

## ---------------------------------------------------------------------------
## A1, A2, A3. Each width on three daemons
## ---------------------------------------------------------------------------

## One width's run: evaluate() into `output_dir`, fit() and predict() on
## three daemons of its own, with the trace on the daemons (evaluate()'s
## starts and fit()'s apart) and in this session; also the run files in
## `output_dir`'s tmp/ once evaluate() returns, and this session's
## tempdir() before evaluate(), after it and after predict() (B's resume
## reads these). B's resume is run_width(2) under its own name, into B's
## checkpoint directory.
run_width <- function(w, name = sprintf("a%d", w), label = sprintf("A%d (workers_per_config = %d)", w, w),
                      output_dir = file.path(RUN, name)) {
  none_left()
  pids <- start_daemons()
  on.exit(mirai::daemons(0), add = TRUE)
  baseline <- tagged_daemons(tag)
  dirs <- stats::setNames(file.path(RUN, sprintf("starts-%s-%s", name, c("evaluate", "fit", "session"))),
                          c("evaluate", "fit", "session"))
  for (d in dirs) { unlink(d, recursive = TRUE); dir.create(d) }
  on_daemons <- function(dir) {
    invisible(with_deadline(mirai::everywhere(install_start_log(dir, ""), .args = list(install_start_log = install_start_log,
                                                                                      dir = dir))[], 60))
  }
  install_start_log(dirs[["session"]], "")
  on.exit(suppressMessages(untrace("start_inner_daemons", where = asNamespace("horizons"))), add = TRUE)

  on_daemons(dirs[["evaluate"]])
  temp_before <- temp_files()
  eval_out <- utils::capture.output(ev <- timed(sprintf("%s evaluate() on %d daemons", label, N_DAEMONS), with_deadline(
    evaluate(configured, seed = 307L, control = eval_control(w, output_dir, verbose = TRUE)), 3600)))
  tmp_after_eval  <- run_files(output_dir)
  temp_after_eval <- temp_files()
  after_eval <- daemons_state()

  on_daemons(dirs[["fit"]])
  fit_out <- utils::capture.output(ft <- timed(sprintf("%s fit() on the same daemons", label), with_deadline(
    fit(ev, n_best = N_BEST, seed = 307L,
        control = control_horizons(allow_par = TRUE, workers_per_config = w, verbose = TRUE)), 3600)))
  after_fit <- daemons_state()
  pr <- predict(ft, new)
  temp_after <- temp_files()
  Sys.sleep(2)
  left <- tagged_daemons(tag)
  list(w = w, eval = ev, fit = ft, pred = pr, eval_out = eval_out, fit_out = fit_out, after_eval = after_eval,
       after_fit = after_fit, pids = pids, baseline = baseline, left = left, starts = lapply(dirs, read_starts),
       tmp_after_eval = tmp_after_eval,
       temp_new = list(eval = setdiff(temp_after_eval, temp_before), all = setdiff(temp_after, temp_before)))
}

## One width's checks, but the comparison with the reference
check_width <- function(a) {
  w <- a$w
  A <- sprintf("A%d", w)
  writeLines(c(a$eval_out, a$fit_out), file.path(RUN, sprintf("a%d-tree.txt", w)))

  ## The plan lines and the layout records
  for (verb in c("evaluate", "fit")) {
    line   <- plan_line(if (verb == "evaluate") a$eval_out else a$fit_out)
    layout <- if (verb == "evaluate") a$eval$evaluation$layout else a$fit$models$layout
    units  <- if (verb == "evaluate") length(config_ids) else N_BEST
    check(sprintf("%s: %s()'s plan line as expected", A, verb),
          identical(line, expected_lines[[w]][[verb]]), format(line))
    check(sprintf("%s: %s()'s layout record as its formulas give it", A, verb),
          same_layout(layout, expected_layout(w, N_DAEMONS, units, FOLDS)),
          sprintf("recorded: %s; expected: %s", describe_layout(layout), describe_layout(expected_layout(w, N_DAEMONS, units, FOLDS))))
  }

  ## The inner daemons: what the log says of them, and the trace's starts
  notes <- unique(unlist(lapply(list(a$eval$log, a$fit$log), function(lg) {
    if (is.null(lg) || !"message" %in% names(lg)) return(character())
    lg$message[grepl("inner daemon", lg$message, ignore.case = TRUE)]
  })))
  for (m in notes) info("%s's log: %s", A, gsub("\\s+", " ", m))
  s_eval <- a$starts$evaluate; s_fit <- a$starts$fit; s_session <- a$starts$session
  if (w > 1L && w < N_DAEMONS) {
    check(sprintf("%s: every configuration's inner daemons connected, %d each (the trace on the daemons)", A, w),
          length(s_eval) == length(config_ids) && all(starts_connected(s_eval)) && all(starts_asked(s_eval) == w),
          sprintf("%d starts seen for %d configurations, %d connected, asked for %s", length(s_eval), length(config_ids),
                  sum(starts_connected(s_eval)), paste(starts_asked(s_eval), collapse = "/")))
    check(sprintf("%s: every member's inner daemons connected, %d each (the trace on the daemons)", A, w),
          length(s_fit) == N_BEST && all(starts_connected(s_fit)) && all(starts_asked(s_fit) == w),
          sprintf("%d starts seen for %d members, %d connected, asked for %s", length(s_fit), N_BEST,
                  sum(starts_connected(s_fit)), paste(starts_asked(s_fit), collapse = "/")))
    unstarted <- any(grepl("did not connect", notes, fixed = TRUE))
    stopped   <- any(grepl("stopped while", notes, fixed = TRUE))
    check(sprintf("%s: no log note that a pool of inner daemons did not connect or stopped", A), !unstarted && !stopped,
          sprintf("did not connect: %s; stopped: %s", unstarted, stopped))
  } else {
    check(sprintf("%s: no inner daemons started on the daemons (the trace)", A), length(s_eval) + length(s_fit) == 0L,
          sprintf("%d starts in evaluate(), %d in fit()", length(s_eval), length(s_fit)))
  }
  check(sprintf("%s: no inner daemons started in this session (the trace)", A), length(s_session) == 0L,
        sprintf("%d starts", length(s_session)))

  ## The user's daemons, as evaluate() and fit() left them
  unset <- rep(FALSE, N_DAEMONS)
  ok_state <- function(st) identical(unname(st$sets), unset) && identical(as.integer(st$connections), N_DAEMONS) &&
    setequal(st$pids, a$pids)
  check(sprintf("%s: after evaluate() and after fit() no profile is left set on the user's daemons, and all %d are connected, the same %d",
                A, N_DAEMONS, N_DAEMONS),
        ok_state(a$after_eval) && ok_state(a$after_fit),
        sprintf("daemons_set() %s, then %s; %s, then %s connected", paste(a$after_eval$sets, collapse = ", "),
                paste(a$after_fit$sets, collapse = ", "), format(a$after_eval$connections), format(a$after_fit$connections)))
  if (windows) {
    check(sprintf("%s: no inner daemon process left after evaluate(), fit() and predict()", A), identical(a$left, a$baseline),
          sprintf("this check's mirai daemons: %d with the user's %d up, %d after", a$baseline, N_DAEMONS, a$left))
  } else {
    not_run(sprintf("%s: no inner daemon process left", A), "counted on Windows only")
  }
}

## A run's results tables, as evaluate() stores them on its evaluation slot
eval_tables <- function(run) run$eval$evaluation[horizons:::RESULTS_TABLES]

## One run's results against the sequential reference
compare_to_reference <- function(a, A = sprintf("A%d", a$w)) {
  e  <- a$eval$evaluation; er <- ref$eval$evaluation
  r  <- e$results; rr <- er$results
  check(sprintf("%s: it and the sequential run returned every configuration, in configuration order", A),
        identical(r$config_id, config_ids) && identical(rr$config_id, config_ids))
  check(sprintf("%s: every configuration succeeded in it and in the sequential run", A),
        all(r$status == "success") && all(rr$status == "success"),
        sprintf("%d and %d of %d", sum(r$status == "success"), sum(rr$status == "success"), length(config_ids)))
  ## The chosen hyperparameters as fit() reads them, one point a configuration
  chosen <- function(ev) lapply(stats::setNames(config_ids, config_ids), function(id) horizons:::params_point(ev$params, id))
  m <- e$metrics; mr <- er$metrics
  check(sprintf("%s: status, the eighteen metrics and the chosen hyperparameters identical to the sequential run", A),
        identical(r$status, rr$status) && identical(m, mr) && identical(chosen(e), chosen(er)),
        if (identical(dim(m), dim(mr))) {
          sprintf("max |difference| in the metrics %.3g", max(c(0, abs(m$.estimate - mr$.estimate)), na.rm = TRUE))
        } else sprintf("%d and %d metrics rows", nrow(m), nrow(mr)))
  untime <- function(x) x[setdiff(names(x), c("runtime_secs", "timestamp"))]
  rest   <- c("results", setdiff(horizons:::RESULTS_TABLES, c("results", "metrics")), "scoring")
  differ <- rest[!vapply(rest, function(t) identical(untime(e[[t]]), untime(er[[t]])), logical(1))]
  check(sprintf("%s: the other tables (runtime_secs set aside) and the scoring record identical to the sequential run", A),
        length(differ) == 0L,
        if (length(differ)) paste("differ:", paste(differ, collapse = ", ")) else paste(length(rest), "compared"))
  ## The members' tables (runtime_secs set aside), as the evaluation's are
  same_members <- all(vapply(horizons:::RESULTS_TABLES, function(t) {
    identical(untime(a$fit$models[[t]]), untime(ref$fit$models[[t]]))
  }, logical(1)))
  check(sprintf("%s: fit() chose the sequential run's members, with identical results tables, out-of-fold and test predictions", A),
        identical(a$fit$models$best_config, ref$fit$models$best_config) &&
          identical(a$fit$models$results$config_id, ref$fit$models$results$config_id) &&
          same_members &&
          identical(a$fit$models$cv_predictions, ref$fit$models$cv_predictions) &&
          identical(a$fit$models$test_predictions, ref$fit$models$test_predictions),
        paste(a$fit$models$results$config_id, collapse = ", "))
  check(sprintf("%s: predict() identical to the sequential run's", A), identical(a$pred, ref$pred), paste(nrow(a$pred), "rows"))
}

a_runs <- lapply(seq_len(N_DAEMONS), function(w) {
  tryCatch(run_width(w), error = function(e) {
    check(sprintf("A%d, workers_per_config = %d, ran", w, w), FALSE, conditionMessage(e))
    NULL
  })
})

for (a in Filter(Negate(is.null), a_runs)) {
  check_width(a)
  if (!is.null(ref)) compare_to_reference(a)
}
if (!is.null(ref)) {
  saveRDS(c(list(reference = eval_tables(ref)),
            stats::setNames(lapply(a_runs, function(a) if (!is.null(a)) eval_tables(a)),
                            sprintf("a%d", seq_along(a_runs)))),
          file.path(RUN, "a-results.rds"))
}

## ---------------------------------------------------------------------------
## B. Interrupted part-way through a configuration on inner daemons, then
## resumed
## ---------------------------------------------------------------------------

parent_hit <- FALSE
guarded <- function(expr) {
  tryCatch(expr, interrupt = function(cnd) {
    parent_hit <<- TRUE
    info("this process was interrupted too (it shares the child's console)")
    NULL
  })
}

## An interrupt to `proc`: on Windows a console CTRL+C or CTRL+BREAK, through
## the small tool processx ships for it (internal to processx); SIGINT
## elsewhere
send_interrupt <- function(proc, kind) {
  if (windows) {
    r <- processx::run(processx:::get_tool("interrupt"), c(as.character(proc$get_pid()), kind), error_on_status = FALSE)
    list(how = sprintf("processx's interrupt tool, CTRL+%s", if (kind == "c") "C" else "BREAK"),
         status = r$status, output = trimws(gsub("\\s+", " ", paste(r$stdout, r$stderr))))
  } else {
    list(how = "SIGINT", status = if (isTRUE(proc$interrupt())) 0L else 1L, output = "")
  }
}

control_reached <- function(kind) {
  out   <- file.path(RUN, sprintf("control-%s.rds", kind))
  ready <- file.path(RUN, sprintf("control-%s.ready", kind))
  unlink(c(out, ready))
  proc  <- callr::r_bg(function(out, ready) {
    res <- tryCatch({
      file.create(ready)
      t0 <- Sys.time()
      while (difftime(Sys.time(), t0, units = "secs") < 60) Sys.sleep(0.1)
      "not interrupted in 60 s"
    }, interrupt = function(cnd) "interrupt")
    saveRDS(res, out)
  }, args = list(out = out, ready = ready))
  t0 <- Sys.time()
  while (!file.exists(ready) && proc$is_alive() && difftime(Sys.time(), t0, units = "secs") < 60) Sys.sleep(0.1)
  Sys.sleep(1)
  sent <- guarded(send_interrupt(proc, kind)) %||% list(how = kind, status = NA, output = "")
  guarded(proc$wait(30000))
  if (proc$is_alive()) proc$kill()
  res <- if (file.exists(out)) readRDS(out) else "no result (the process ended without one)"
  info("control (a bare Sys.sleep() loop in a callr child), %s: tool status %s%s; the loop: %s; exit status %s",
       sent$how, format(sent$status), if (nzchar(sent$output)) paste0(", output '", sent$output, "'") else "",
       res, format(proc$get_exit_status()))
  identical(res, "interrupt")
}

## Whichever OS interrupt reaches a control child first interrupts the
## evaluate() child; if none does, the in-process hook (a trace on
## connected_daemons() in the child that interrupts it once this process
## creates a flag file) stands in
forced <- Sys.getenv("HORIZONS_E2E_INTERRUPT") == "hook"
kinds  <- if (windows) c("c", "b") else "c"
method <- "hook"
if (!forced) for (k in kinds) if (control_reached(k)) { method <- k; break }
info("the evaluate() child is interrupted by %s", if (method == "hook") {
  if (forced) "the in-process hook (HORIZONS_E2E_INTERRUPT=hook)" else "the in-process hook: no OS interrupt reached the control"
} else if (windows) sprintf("processx's interrupt tool, CTRL+%s", if (method == "c") "C" else "BREAK") else "SIGINT")

saveRDS(configured, file.path(RUN, "configured.rds"))
ckpt     <- file.path(RUN, "b")
ckpt_dir <- file.path(ckpt, "checkpoints")
starts_b <- file.path(RUN, "starts-b"); unlink(starts_b, recursive = TRUE); dir.create(starts_b, showWarnings = FALSE)
up_flag  <- file.path(RUN, "inner-up")
int_flag <- file.path(RUN, "interrupt-now")
end_file <- file.path(RUN, "child-end.rds")
listing  <- function() sort(list.files(ckpt_dir, pattern = "\\.rds$"))
unlink(c(up_flag, int_flag, end_file)); unlink(ckpt, recursive = TRUE)
none_left()

child <- callr::r_bg(function(configured_file, ckpt, ckpt_dir, end_file, hook, int_flag, up_flag, starts_b, n_daemons,
                              install_start_log, tagged_daemons, run_files, tag) {

  suppressPackageStartupMessages(library(horizons))

  if (hook) {
    suppressMessages(trace("connected_daemons", where = asNamespace("horizons"), print = FALSE,
                           tracer = bquote(if (file.exists(.(int_flag))) { unlink(.(int_flag)); rlang::interrupt() })))
  }

  mirai::daemons(n_daemons)
  on.exit(mirai::daemons(0), add = TRUE)
  t0 <- Sys.time()
  while (mirai::info()[["connections"]] < n_daemons && difftime(Sys.time(), t0, units = "secs") < 120) Sys.sleep(0.1)
  pids     <- unlist(mirai::everywhere(Sys.getpid())[])
  baseline <- tagged_daemons(tag)
  invisible(mirai::everywhere(install_start_log(dir, flag), .args = list(install_start_log = install_start_log,
                                                                         dir = starts_b, flag = up_flag))[])

  configured <- readRDS(configured_file)
  listing    <- function() sort(list.files(ckpt_dir, pattern = "\\.rds$"))
  ended <- tryCatch({
    evaluate(configured, seed = 307L,
             control = control_horizons(allow_par = TRUE, workers_per_config = 2L, output_dir = ckpt, verbose = FALSE))
    "finished"
  }, interrupt = function(cnd) "interrupt",
     error = function(e) paste("error:", conditionMessage(e)))
  rec <- list(ended = ended, at = Sys.time(), pids = pids, baseline = baseline, listing = listing(), tmp = run_files(ckpt))
  saveRDS(rec, end_file)

  ## The daemons idle (a configuration the cancel did not reach runs on),
  ## then the inner daemons left, for up to 30 s
  t1 <- Sys.time()
  while (isTRUE(mirai::info()[["executing"]] > 0) && difftime(Sys.time(), t1, units = "secs") < 900) Sys.sleep(0.5)
  rec$idle_at <- Sys.time()
  rec$idle    <- list(listing = listing(), tmp = run_files(ckpt))
  rec$left <- NA_integer_
  repeat {
    rec$left <- tagged_daemons(tag)
    if (is.na(rec$left) || rec$left == baseline || difftime(Sys.time(), rec$idle_at, units = "secs") > 30) break
    Sys.sleep(0.5)
  }
  rec$left_at <- Sys.time()

  ## The user's daemons, usable
  rec$sets        <- tryCatch(unlist(mirai::everywhere(mirai::daemons_set())[]), error = function(e) conditionMessage(e))
  rec$connections <- mirai::info()[["connections"]]
  rec$pids_after  <- tryCatch(unlist(mirai::everywhere(Sys.getpid())[]), error = function(e) conditionMessage(e))
  rec$task        <- tryCatch(mirai::mirai(1 + 1)[], error = function(e) conditionMessage(e))
  saveRDS(rec, end_file)

}, args = list(configured_file = file.path(RUN, "configured.rds"), ckpt = ckpt, ckpt_dir = ckpt_dir, end_file = end_file,
               hook = method == "hook", int_flag = int_flag, up_flag = up_flag, starts_b = starts_b,
               n_daemons = N_DAEMONS, install_start_log = install_start_log, tagged_daemons = tagged_daemons,
               run_files = run_files, tag = tag),
stdout = file.path(RUN, "child.log"), stderr = "2>&1")

## The interrupt goes only to a configuration on inner daemons, once one is
## checkpointed: wait for the second start of inner daemons (the header says
## why it follows the first checkpoint), up to UP_WAIT seconds, and send
## nothing if it does not come or evaluate() ends first
UP_WAIT         <- 1800
INTERRUPT_START <- 2L
n_starts <- function() length(list.files(starts_b, pattern = "^start-.*\\.rds$"))
t_start  <- Sys.time()
deadline <- t_start + 3600
while (!(file.exists(up_flag) && n_starts() >= INTERRUPT_START) && !file.exists(end_file) && child$is_alive() &&
       difftime(Sys.time(), t_start, units = "secs") < UP_WAIT) Sys.sleep(0.1)
t_up <- Sys.time()
up   <- file.exists(up_flag) && n_starts() >= INTERRUPT_START
info("start %d of a configuration's inner daemons, %.1f s after the child started: %s; %d of %d configurations checkpointed then",
     INTERRUPT_START, as.numeric(difftime(t_up, t_start, units = "secs")), up, length(listing()), length(config_ids))
sent_interrupt <- FALSE
running_at_interrupt <- FALSE
if (up) {
  Sys.sleep(2)
  running_at_interrupt <- child$is_alive() && !file.exists(end_file)
}
t_interrupt  <- Sys.time()
at_interrupt <- listing()
if (running_at_interrupt) {
  if (method == "hook") {
    file.create(int_flag)
    info("interrupt sent: the flag file for the in-process hook")
  } else {
    sent <- guarded(send_interrupt(child, method)) %||% list(how = method, status = NA, output = "")
    info("interrupt sent: %s, tool status %s%s", sent$how, format(sent$status),
         if (nzchar(sent$output)) paste0(", output '", sent$output, "'") else "")
  }
  sent_interrupt <- TRUE
} else {
  info("no interrupt sent: %s", if (!up) {
    sprintf("start %d of inner daemons did not come within %d s, or evaluate() ended first", INTERRUPT_START, UP_WAIT)
  } else "evaluate() had ended in the two seconds after the inner daemons connected")
}
guarded(while (child$is_alive() && Sys.time() <= deadline) Sys.sleep(0.5))
while (child$is_alive() && Sys.time() <= deadline) Sys.sleep(0.5)
if (child$is_alive()) { info("the child was still running at the deadline; killed"); child$kill() }
info("the child exited with status %s", format(child$get_exit_status()))

rec <- if (file.exists(end_file)) readRDS(end_file) else NULL
secs_after <- function(t) if (is.null(t)) NA_real_ else as.numeric(difftime(t, t_interrupt, units = "secs"))
if (!is.null(rec)) {
  info("in the child, evaluate() ended: %s, %.1f s after the interrupt; its daemons idle %.1f s after it",
       rec$ended, secs_after(rec$at), secs_after(rec$idle_at))
  info("this check's mirai daemons in the child: %s with the user's %d up, %s once idle (%.1f s after the interrupt)",
       format(rec$baseline), N_DAEMONS, format(rec$left), secs_after(rec$left_at))
  info("checkpoints when the interrupted evaluate() returned: %d (%s); written after it, while its daemons ran on: %s",
       length(rec$listing), describe_files(sub("\\.rds$", "", rec$listing)),
       if (is.null(rec$idle)) "not read" else describe_files(sub("\\.rds$", "", setdiff(rec$idle$listing, rec$listing))))
  info("output_dir/tmp/ when the interrupted evaluate() returned: %s", describe_files(rec$tmp))
  if (!is.null(rec$idle)) info("output_dir/tmp/ once its daemons were idle: %s", describe_files(rec$idle$tmp))
}

## What the interrupt left in output_dir/tmp/ once the child had exited
## (recorded): the fold preparations a resume reuses, and on Windows a
## payload a daemon still had open
left_by_interrupt <- run_files(ckpt)
info("whether the interrupt left a payload: %s in output_dir/tmp/ once the child had exited (%s)",
     if (length(payloads(left_by_interrupt))) "yes, a payload is" else "no, none is", describe_files(left_by_interrupt))

check("B: the interrupt was sent while a configuration's inner daemons ran",
      up && running_at_interrupt && sent_interrupt,
      sprintf("inner daemons up: %s; evaluate() still running two seconds later: %s; sent: %s", up, running_at_interrupt, sent_interrupt))
check("B: the interrupt was sent part-way through the run: some configurations checkpointed, not all",
      sent_interrupt && length(at_interrupt) >= 1L && length(at_interrupt) < length(config_ids),
      sprintf("%d of %d checkpointed when it was sent", length(at_interrupt), length(config_ids)))
check("B: evaluate() in the child ended by the interrupt", sent_interrupt && identical(rec$ended, "interrupt"),
      if (!sent_interrupt) "no interrupt was sent" else if (is.null(rec)) "the child recorded nothing" else sprintf("it ended: %s", rec$ended))
if (windows) {
  check("B: no inner daemon process left once the child's daemons were idle",
        !is.null(rec) && identical(rec$left, rec$baseline),
        if (is.null(rec)) "the child recorded nothing" else sprintf("%s with the user's %d up, %s after", format(rec$baseline), N_DAEMONS, format(rec$left)))
} else {
  not_run("B: no inner daemon process left", "counted on Windows only")
}
check(sprintf("B: the user's daemons usable after: all %d connected, the same %d, no profile set on any, a task runs", N_DAEMONS, N_DAEMONS),
      !is.null(rec) && identical(as.integer(rec$connections), N_DAEMONS) && identical(unname(rec$sets), rep(FALSE, N_DAEMONS)) &&
        is.numeric(rec$pids_after) && setequal(rec$pids_after, rec$pids) && identical(rec$task, 2),
      if (is.null(rec)) "the child recorded nothing" else
        sprintf("%s connected; daemons_set() %s; the task gave %s", format(rec$connections), paste(format(rec$sets), collapse = ", "),
                format(rec$task)))

## The resume: in this session, on daemons of its own, at
## workers_per_config = 2 into the same directory, then fit() and predict()
## as in A2
before_resume <- listing()
resumed <- tryCatch(run_width(2L, name = "b-resumed", label = "B, resumed (workers_per_config = 2)", output_dir = ckpt),
                    error = function(e) {
                      check("B, the resumed evaluate(), fit() and predict(), ran", FALSE, conditionMessage(e))
                      NULL
                    })
if (!is.null(resumed)) {
  writeLines(c(resumed$eval_out, resumed$fit_out), file.path(RUN, "b-resumed-tree.txt"))
  saveRDS(eval_tables(resumed), file.path(RUN, "b-resumed-results.rds"))
  k      <- read_back(resumed$eval_out)
  n_left <- length(config_ids) - length(before_resume)
  info("the resumed evaluate() read back %s of %d configurations from checkpoints (the tree's Configs line); %d were checkpointed before it (%s)",
       format(k), length(config_ids), length(before_resume), describe_files(sub("\\.rds$", "", before_resume)))
  check("B: the resumed evaluate() read back every checkpoint the interrupted run wrote, and ran the configurations left",
        identical(k, length(before_resume)) && k >= 1L && k < length(config_ids),
        sprintf("read back %s; %d checkpointed before it; %d of %d left to run", format(k), length(before_resume), n_left,
                length(config_ids)))
  check("B: the resumed run records its own layout, its formulas at the configurations left",
        same_layout(resumed$eval$evaluation$layout, expected_layout(2L, N_DAEMONS, n_left, FOLDS)),
        sprintf("recorded: %s; expected: %s", describe_layout(resumed$eval$evaluation$layout),
                describe_layout(expected_layout(2L, N_DAEMONS, n_left, FOLDS))))
  if (!is.null(ref)) compare_to_reference(resumed, "B, resumed")
  check("B: no run file left in output_dir/tmp/ after the resumed evaluate() (a payload or a fold preparation)",
        length(resumed$tmp_after_eval) == 0L,
        sprintf("before the resume: %s; after it: %s", describe_files(left_by_interrupt), describe_files(resumed$tmp_after_eval)))
  check("B: nothing new under this session's tempdir() after the resumed evaluate(), nor after fit() and predict()",
        length(resumed$temp_new$eval) == 0L && length(resumed$temp_new$all) == 0L,
        sprintf("new after evaluate(): %s; after predict(): %s", describe_files(resumed$temp_new$eval),
                describe_files(resumed$temp_new$all)))
  if (windows) {
    check("B: no inner daemon process left after the resumed evaluate(), fit() and predict()", identical(resumed$left, resumed$baseline),
          sprintf("this check's mirai daemons: %d with the user's %d up, %d after", resumed$baseline, N_DAEMONS, resumed$left))
  } else {
    not_run("B: no inner daemon process left after the resumed run", "counted on Windows only")
  }
}

## ---------------------------------------------------------------------------
## C. The inner daemons' start-up
## ---------------------------------------------------------------------------

starts <- c(read_starts(file.path(RUN, "starts-a2-evaluate")), read_starts(file.path(RUN, "starts-a2-fit")), read_starts(starts_b),
            read_starts(file.path(RUN, "starts-b-resumed-evaluate")), read_starts(file.path(RUN, "starts-b-resumed-fit")))
secs   <- vapply(starts, function(s) s$secs, numeric(1))
if (length(starts)) {
  info("inner daemons' start-up (from start_inner_daemons()'s call to its return: all connected, and each set up as a daemon is for a unit), %d starts in A2 and B: %s s; median %.2f s",
       length(starts), paste(sprintf("%.2f", secs), collapse = ", "), stats::median(secs))
}
check("C: every start of inner daemons connected, within INNER_START_SECONDS",
      length(starts) >= 1L && all(starts_connected(starts)),
      sprintf("%d starts, %d connected", length(starts), sum(starts_connected(starts))))
## Library paths as R_LIBS lists them, normalized: split on the path
## separator, empty entries dropped, each path normalized with forward
## slashes and no trailing one, and on Windows case-folded
norm_paths <- function(x, sep = .Platform$path.sep) {
  p <- unlist(strsplit(as.character(x), sep, fixed = TRUE))
  p <- p[!is.na(p) & nzchar(p)]
  p <- sub("/+$", "", gsub("\\", "/", normalizePath(p, winslash = "/", mustWork = FALSE), fixed = TRUE))
  if (windows) tolower(p) else p
}
if (windows) {
  ## Each start's inner daemons: the processes under its daemon that run a
  ## mirai daemon
  per_start <- lapply(starts, function(s) {
    inner <- Filter(function(k) isTRUE(k$daemon), s$children)
    list(n = s$n, lib = norm_paths(s$lib), inner = inner,
         others = vapply(Filter(function(k) !isTRUE(k$daemon), s$children), function(k) k$name %||% "?", character(1)))
  })
  ok_process <- function(k, lib) {
    identical(k$OMP_NUM_THREADS, "1") && identical(k$OPENBLAS_NUM_THREADS, "1") && identical(norm_paths(k$R_LIBS), lib)
  }
  for (ps_i in per_start) {
    if (length(ps_i$others)) info("other processes under the daemon as its inner daemons connected (not checked): %s",
                                  paste(ps_i$others, collapse = ", "))
    for (k in ps_i$inner) {
      info("an inner daemon: %s (pid %s), R_LIBS %s, OMP_NUM_THREADS %s, OPENBLAS_NUM_THREADS %s; its daemon's library paths %s; as expected: %s",
           k$name, format(k$pid), format(k$R_LIBS), format(k$OMP_NUM_THREADS), format(k$OPENBLAS_NUM_THREADS),
           paste(ps_i$lib, collapse = .Platform$path.sep), ok_process(k, ps_i$lib))
    }
  }
  n_inner <- vapply(per_start, function(p) length(p$inner), integer(1))
  n_asked <- vapply(per_start, function(p) as.integer(p$n), integer(1))
  if (length(per_start) && sum(n_inner) > 0L) {
    check("C: each start's inner daemons started with one BLAS and OpenMP thread and their daemon's library paths",
          all(n_inner >= n_asked) &&
            all(unlist(lapply(per_start, function(p) vapply(p$inner, ok_process, logical(1), lib = p$lib)))),
          sprintf("%d starts; inner daemons found %s, asked for %s", length(per_start),
                  paste(n_inner, collapse = "/"), paste(n_asked, collapse = "/")))
  } else {
    check("C: each start's inner daemons were found under its daemon (ps::ps_children(), running mirai::daemon())", FALSE,
          sprintf("%d starts, no inner daemon process found", length(per_start)))
  }
}

unlink(file.path(RUN, "configured.rds"))
unlink(c(file.path(RUN, sprintf("a%d", seq_len(N_DAEMONS))), ckpt), recursive = TRUE)

## ---------------------------------------------------------------------------
## D. The engine contract (defined above)
## ---------------------------------------------------------------------------

contract()

finish()
