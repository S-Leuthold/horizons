## ---------------------------------------------------------------------------
## Test helpers: mirai daemons, deadlines and warning filtering
## ---------------------------------------------------------------------------
## The package never sets daemons; tests that need some set them for the
## duration of the calling test and reset them on its exit. Two daemons is
## the CRAN-conformant maximum under _R_CHECK_LIMIT_CORES_. Daemons are new
## Rscript processes, which load the horizons R_LIBS names, so the tests that
## run work on them need an installed build with R_LIBS on it.

## Set `n` daemons on the default profile until the calling frame exits, and
## wait until they are connected. autoexit = NA: a daemon finishes exiting
## when the reset drops its connection, where mirai's default kills it 200 ms
## after daemons(0), cutting off the trace file a daemon writes on exit under
## covr. Named apart from mirai's own local_daemons(), which switches the
## active profile instead. Setting daemons moves the caller's random stream by
## one draw, so a test of the stream sets its seed after this.
local_test_daemons <- function(n = 2L, ..., .env = parent.frame()) {

  mirai::daemons(n, ..., autoexit = NA)
  withr::defer(mirai::daemons(0), envir = .env)

  with_deadline(
    while (connected_daemons() < n) Sys.sleep(0.05),
    seconds = 30
  )

  invisible(n)

}

## A task no daemon will ever take, for the stops a wait makes when no daemon
## is left, without starting one: daemons set on a URL that no daemon dials,
## so the dispatcher holds the task and none is connected. The daemons are
## reset when the calling frame exits.
local_unresolved_task <- function(.env = parent.frame()) {

  mirai::daemons(url = mirai::local_url())
  withr::defer(mirai::daemons(0), envir = .env)

  mirai::mirai(NULL)

}

## What daemon_reports() returns from daemons that load horizons `version`
## and lack nothing, one report per process id: the mock of the door's check
## for tests that do not start daemons.
daemons_on <- function(version = as.character(utils::packageVersion("horizons")), pids = 1:2) {
  lapply(as.integer(pids), function(pid) list(pid = pid, version = version, missing = character(0)))
}

matching_daemons <- function(...) daemons_on()

## Evaluate `expr` with a deadline, so a wait that never ends fails the test
## instead of stalling the run. setTimeLimit() ends both a polling wait and
## mirai's blocking collect, with a plain error that fires once. Inside a
## unit that error is contained as the unit's failure, and the call goes on,
## so the deadline is also read from the clock: whatever `expr` returned or
## raised, once the time is up the test fails with a class no expectation
## matches, and no parent an expectation could match through. An error
## raised after the time was up is named in the message, as text, so the
## log says whether the call was slow or failed another way. A wait after
## the limit fired has none; the CI job's timeout is the backstop for it.
## An expectation of an error around with_deadline() names the error's
## class, since the deadline's message carries the replaced error's text.
with_deadline <- function(expr, seconds = 60) {

  start <- Sys.time()
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)

  passed <- function(replaced = NULL) {
    if (difftime(Sys.time(), start, units = "secs") >= seconds) {
      raised <- if (!is.null(replaced)) {
        paste0("The error raised then (", class(replaced)[[1]], "): ", conditionMessage(replaced))
      }
      rlang::abort(c(sprintf("The test's deadline of %s seconds passed.", seconds), i = raised),
                   class = "horizons_test_deadline")
    }
  }

  value <- withCallingHandlers(expr, error = function(e) passed(e))
  passed()

  value

}

## xgboost's and lightgbm's fits can stall for minutes on a two-core Windows
## runner beside other busy processes, where rf's and cubist's slow in
## proportion, and neither OMP_NUM_THREADS = 1 nor OMP_WAIT_POLICY = PASSIVE
## relieves it. Until the cause is known, a test whose deadline it has passed
## on Windows skips there when it fits either of `models`, naming the report.
skip_if_fits_stall <- function(models) {
  stalls <- intersect(models, c("xgboost", "lightgbm"))
  testthat::skip_if(.Platform$OS.type == "windows" && length(stalls) > 0L, paste0(
    paste0(stalls, "'s", collapse = " and "), " fits can stall for minutes on a small Windows machine beside other busy processes ",
    "(https://github.com/S-Leuthold/horizons/issues/302)"))
}

## The default profile's daemons as a run found or left them: how many were
## set, whether any are, their dispatcher (a new one after any reset, even to
## the same size) and how many are connected
daemons_record <- function() {

  list(n          = mirai::nextget("n"),
       set        = mirai::daemons_set(),
       dispatcher = mirai::nextget("dispatcher"),
       connected  = connected_daemons())

}

## A process ending itself at once, as the out-of-memory killer would end
## it: evaluated in a daemon, or handed to run_isolated(), to plant a death.
## The signal is written as its number. tools::SIGKILL is NA on Windows,
## where pskill() given NA does nothing, while any number ends the process
## there (pskill() always uses TerminateProcess on Windows).
kill_this_process <- quote(tools::pskill(Sys.getpid(), 9L))

## Whether a process is running: signal 0 checks without sending anything.
## tools::pskill() sends no signal 0 on Windows, so a test that reads it
## skips there.
process_alive <- function(pid) {
  isTRUE(tools::pskill(as.integer(pid), 0L))
}

## Wait up to `seconds` for every process in `pids` to end; TRUE when they
## all have
processes_end <- function(pids, seconds = 5) {
  until <- Sys.time() + seconds
  while (any(vapply(pids, process_alive, logical(1))) && Sys.time() < until) Sys.sleep(0.05)
  !any(vapply(pids, process_alive, logical(1)))
}

## A library holding another horizons, until the calling frame exits: a
## package of that name at version 0.0.0.1, holding nothing else, installed
## with R CMD INSTALL (a few seconds). What a process started with only the
## environment's library paths would load first when R_LIBS names it.
local_decoy_horizons <- function(.env = parent.frame()) {

  src <- withr::local_tempdir(.local_envir = .env)
  lib <- withr::local_tempdir(.local_envir = .env)

  dir.create(file.path(src, "R"))
  writeLines(c("Package: horizons", "Version: 0.0.0.1", "Title: Another horizons",
               "Description: A package of the same name, for a test.", "License: MIT",
               "Encoding: UTF-8"),
             file.path(src, "DESCRIPTION"))
  writeLines("export(decoy)", file.path(src, "NAMESPACE"))
  writeLines("decoy <- function() TRUE", file.path(src, "R", "decoy.R"))

  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "--no-test-load", "--no-docs", paste0("--library=", shQuote(lib)), shQuote(src)),
                    stdout = FALSE, stderr = FALSE)

  if (!identical(as.integer(status), 0L) || !dir.exists(file.path(lib, "horizons"))) {
    testthat::skip("another horizons could not be installed for the test")
  }

  lib

}

## Replace the isolated engines' fit with one whose process kills itself on
## the calls `dies()` picks (it is given the call's number), so a test sees a
## real death of an isolated fit's process, until the calling frame exits.
## The other calls fit as the engine would.
local_dying_fits <- function(dies, .env = parent.frame()) {

  calls     <- 0L
  real_fit  <- isolated_fit

  testthat::local_mocked_bindings(isolated_fit = function(..., .isolated_fit, .isolated_engine) {
    calls <<- calls + 1L
    if (dies(calls)) {
      run_isolated(kill_this_process, what = paste0("a ", .isolated_engine, " fit"))
    }
    real_fit(..., .isolated_fit = .isolated_fit, .isolated_engine = .isolated_engine)
  }, .package = "horizons", .env = .env)

}

## Evaluate `expr` letting only warnings that match `keep` (a condition class
## or a message regex) propagate. The small fixtures trip rsample's
## stratification warnings, which are not the subject of any test here; this
## muffles them so expect_warning() sees only the one under test.
keep_only_warning <- function(expr, keep) {
  withCallingHandlers(expr, warning = function(w) {
    matches <- inherits(w, keep) || grepl(keep, conditionMessage(w))
    if (!matches) invokeRestart("muffleWarning")
  })
}

## Evaluate `expr`, muffling every warning, and return its value with the
## warnings of `class` whose message matches `pattern`, as conditions: for a
## test that a warning is raised once, with its class. By default, every
## warning.
collect_warnings <- function(expr, pattern = "", class = "warning") {
  warned <- list()
  value  <- withCallingHandlers(expr, warning = function(w) {
    if (inherits(w, class) && grepl(pattern, conditionMessage(w))) warned[[length(warned) + 1L]] <<- w
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warned)
}

## A worker's payload for one rf config on 40 rows, as evaluate() builds it
worker_payload <- function() {

  obj   <- make_eval_object(n = 40, n_wn = 20, n_configs = 1)
  set.seed(1)
  split <- rsample::initial_split(obj$data$analysis, prop = 0.8)
  folds <- rsample::vfold_cv(rsample::training(split), v = 3)

  list(
    data            = split$data,
    resample_idx    = horizons:::resample_indices(split, folds),
    configs         = obj$config$configs,
    role_map        = obj$data$role_map,
    grid_size       = 2L,
    bayesian_iter   = 0L,
    tune_ranges     = TUNE_RANGES,
    max_weights     = DEFAULT_MAX_WEIGHTS,
    no_improve      = BAYES_NO_IMPROVE_DEFAULT,
    prune           = FALSE,
    prune_threshold = 1,
    seed            = 42L,
    sg_window       = 13L,
    pca_threshold   = 0.9,
    outcome_range   = c(-Inf, Inf),
    response_bound  = NULL,
    metric          = DEFAULT_METRIC,
    data_fp         = horizons:::eval_data_fingerprint(rsample::training(split),
                                                       obj$data$role_map),
    fold_cache_dir  = NULL,
    keep_traces     = FALSE,
    isolate         = TRUE,
    pkg_version     = as.character(utils::packageVersion("horizons"))
  )

}

## What an evaluation or a fit scored, for comparing two runs of it: the
## slot's results tables less the run time, which differs from run to run,
## and less the notes, which the two kinds of run can capture differently
scored_tables <- function(x, slot = "evaluation") {

  tables <- x[[slot]][c("results", "metrics", "params", "search", "candidates")]
  tables$results$runtime_secs <- NULL
  tables

}

## What a configuration's slice scored, for comparing two runs of it: its
## tables less the run time, without the attributes a worker or a unit puts
## on it
scored_slice <- function(slice) {

  slice <- slice[RESULTS_TABLES]
  slice$results$runtime_secs <- NULL
  slice

}

## The payload written to a file as evaluate() writes it, in a directory
## deleted when the calling frame exits: its absolute path, which the worker
## reads as a daemon does
worker_payload_file <- function(shared = worker_payload(), .env = parent.frame()) {

  path <- file.path(withr::local_tempdir(.local_envir = .env), "payload.rds")

  stopifnot(is.null(horizons:::write_output_file(shared, path)))

  path

}

## The window's tasks run as they are sent, in this session, until the
## calling frame exits: mirai() is mocked to hand back a window's task (one
## that sends a worker) already resolved, whose value is its worker's, so the
## real window (dispatch_units()) collects every task sent in a round as one
## pass. Any other task, an isolated fit's, goes to mirai as before. The
## daemons are mocked as `n` matching ones on another machine. For the
## members axis's path through fit() without daemons, under load_all() too;
## what the transport does is the installed-build tests'
## (test-pipeline-fit-members.R).
local_tasks_in_session <- function(n = 2L, .env = parent.frame()) {

  real_mirai <- mirai::mirai

  testthat::local_mocked_bindings(
    running_under_load_all = function() FALSE,
    daemon_reports         = function(...) daemons_on(pids = seq_len(n)),
    check_parallel_backend = function(...) TRUE,
    connected_daemons      = function() as.integer(n),
    daemons_dispatch       = function() TRUE,
    .package = "horizons", .env = .env
  )

  testthat::local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
    if (!is.function(.args$worker)) return(real_mirai(.expr, ..., .args = .args, .timeout = .timeout, .compute = .compute))
    list(data = eval(.expr, .args))
  }, .package = "mirai", .env = .env)

}
