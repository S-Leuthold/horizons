## ---------------------------------------------------------------------------
## Tests: parallelism helpers (R/utils-parallel.R)
## ---------------------------------------------------------------------------
## These run with no installed build: the axis resolver is a pure function,
## and the backend helpers only read the daemons. Tests that set daemons reset
## them on exit (local_test_daemons(), helper-parallel.R).

## =========================================================================
## resolve_parallel_axis()
## =========================================================================

describe("resolve_parallel_axis()", {

  it("is sequential whenever allow_par = FALSE, whatever the width, with no width", {

    for (w in c(1L, 4L, 100L)) {
      r <- resolve_parallel_axis(w, allow_par = FALSE, n_daemons = 0L)
      expect_equal(r$axis, "sequential", info = w)
      expect_false(r$dispatch_configs)
      expect_false(r$tune_allow_par)
      expect_null(r$width)
    }

  })

  it("sends each configuration to a daemon below the daemons connected, and tune's folds to the daemons at the full width, clamping a width above them", {

    ## Each case: the width asked for, the daemons, and the path and width
    cases <- tibble::tribble(
      ~asked, ~n,  ~axis,       ~width,
      1L,     2L,  "configs",   1L,
      1L,     16L, "configs",   1L,
      2L,     16L, "configs",   2L,
      5L,     16L, "configs",   5L,
      15L,    16L, "configs",   15L,
      16L,    16L, "resamples", 16L,
      2L,     2L,  "resamples", 2L,
      12L,    8L,  "resamples", 8L,
      100L,   4L,  "resamples", 4L
    )

    for (k in seq_len(nrow(cases))) {

      r    <- resolve_parallel_axis(cases$asked[k], TRUE, cases$n[k])
      what <- sprintf("workers_per_config = %d on %d daemons", cases$asked[k], cases$n[k])

      expect_identical(r$axis, cases$axis[k], label = what)
      expect_identical(r$width, cases$width[k], label = what)
      expect_identical(r$dispatch_configs, cases$axis[k] == "configs", label = what)
      expect_identical(r$tune_allow_par, cases$axis[k] == "resamples", label = what)

    }

  })

  ## A width that is not a whole number of at least 1 and a malformed
  ## allow_par are refused by control_horizons() (test-control.R); fewer
  ## than two daemons never reach the resolver (check_parallel_backend()).

})

## =========================================================================
## parallel_layout() and the plan line
## =========================================================================

## A parallel run's layout, from the axis the resolver gives it
layout_for <- function(asked, n, units, folds, longest_first = TRUE) {
  parallel_layout(resolve_parallel_axis(asked, TRUE, n), asked, n, units, folds, longest_first)
}

describe("parallel_layout()", {

  ## A layout's numbers, as the record holds them
  layout_of <- function(asked, width, groups, unused, order = "longest first") {
    list(workers_per_config = asked, width = width, groups = groups, unused = unused, order = order, reruns = 0L)
  }

  it("gives the width, the groups at once and the workers left unused for each case of the layout", {

    ## Each case: the width asked for, the daemons, the units and the folds
    cases <- list(
      list(what = "one worker each, every daemon busy", args = list(1L, 16L, 40L, 5L),
           want = layout_of(1L, 1L, 16L, 0L)),
      list(what = "groups of 5 on 16 daemons, the remainder 1 unused", args = list(5L, 16L, 40L, 5L),
           want = layout_of(5L, 5L, 3L, 1L)),
      list(what = "3 members on 16 daemons, the empty groups unused", args = list(1L, 16L, 3L, 5L),
           want = layout_of(1L, 1L, 16L, 13L)),
      list(what = "the full width, one at a time, the workers past the folds unused", args = list(8L, 8L, 12L, 5L),
           want = layout_of(8L, 8L, 1L, 3L)),
      list(what = "a width above the daemons, clamped", args = list(12L, 8L, 12L, 5L),
           want = layout_of(12L, 8L, 1L, 3L)),
      list(what = "groups wider than the folds", args = list(8L, 16L, 40L, 5L),
           want = layout_of(8L, 8L, 2L, 6L)),
      list(what = "the full width with more folds than daemons", args = list(2L, 2L, 4L, 3L),
           want = layout_of(2L, 2L, 1L, 0L))
    )

    for (case in cases) {
      got <- do.call(layout_for, case$args)
      expect_identical(got, case$want, label = case$what)
    }

    expect_identical(layout_for(1L, 4L, 8L, 5L, longest_first = FALSE)$order, "grid")

  })

  it("is NULL for a run in this session, and for one with no unit left to run, which lays nothing out", {

    expect_null(parallel_layout(resolve_parallel_axis(2L, FALSE, 0L), 2L, 0L, 4L, 5L, TRUE))

    for (w in c(1L, 2L, 4L)) expect_null(layout_for(w, 4L, 0L, 5L), label = w)

  })

})

describe("parallel_tree_lines()", {

  plan <- function(asked, n, n_units, folds = 5L, longest_first = TRUE, ...) {
    parallel_tree_lines(layout_for(asked, n, n_units, folds, longest_first), n, n_units, folds,
                        models = "plsr", isolate = TRUE, ...)
  }

  it("words the plan line for each case of the layout, for configurations and for members", {

    expect_snapshot({
      ## One worker each; groups with a remainder; the full width
      writeLines(plan(1L, 16L, 40L))
      writeLines(plan(5L, 16L, 40L))
      writeLines(plan(8L, 8L, 12L))
      ## Clamped above the daemons, in grid order
      writeLines(plan(12L, 8L, 12L, longest_first = FALSE))
      ## A width that does not divide the folds, below the daemons and at
      ## the full width
      writeLines(plan(2L, 16L, 40L))
      writeLines(plan(2L, 2L, 4L, folds = 3L))
      ## Fewer units than groups: the width that would use them, capped at
      ## the folds, and none when it is not above the width
      writeLines(plan(1L, 16L, 3L, unit = "member"))
      writeLines(plan(1L, 16L, 3L, folds = 2L, unit = "member"))
      writeLines(plan(4L, 8L, 1L, folds = 3L, unit = "member"))
      ## Members in rank order, and one member alone
      writeLines(plan(1L, 4L, 4L, longest_first = FALSE, unit = "member"))
      writeLines(plan(1L, 4L, 1L, folds = 2L, unit = "member"))
      ## Without the dispatcher
      writeLines(plan(1L, 4L, 8L, no_dispatcher = TRUE))
      writeLines(plan(4L, 4L, 8L, no_dispatcher = TRUE))
    })

  })

  it("says nothing of the plan with no unit left to run, and under debug that the run is in this session", {

    expect_null(plan(1L, 4L, 0L))
    expect_null(plan(2L, 4L, 0L, pinned = FALSE))
    expect_identical(parallel_tree_lines(NULL, 0L, 4L, 5L, "plsr", TRUE, debug_off = TRUE),
                     "Parallel: off, since debug runs in this session")
    expect_null(parallel_tree_lines(NULL, 0L, 4L, 5L, "plsr", TRUE))

  })

  it("adds a line saying BLAS is not pinned, and how to pin it, only when units run on inner daemons and it cannot be", {

    lines <- plan(2L, 4L, 8L, pinned = FALSE)

    expect_length(lines, 2L)
    expect_identical(lines[[2]], paste0(
      "BLAS threads: not pinned, so a configuration on inner daemons can differ from an unsplit run in rounding ",
      "(install RhpcBLASctl, or Sys.setenv(OPENBLAS_NUM_THREADS = 1) before mirai::daemons())"
    ))
    expect_match(plan(2L, 4L, 8L, pinned = FALSE, unit = "member")[[2]], "so a member on inner daemons", fixed = TRUE)

    ## Pinned, one worker each, or the full width: no inner daemons, or
    ## nothing to say of them
    expect_length(plan(2L, 4L, 8L, pinned = TRUE), 1L)
    expect_length(plan(1L, 4L, 8L, pinned = FALSE), 1L)
    expect_length(plan(4L, 4L, 8L, pinned = FALSE), 1L)

  })

  it("ends with the isolated fits' line", {

    lines <- parallel_tree_lines(layout_for(1L, 4L, 8L, 5L), 4L, 8L, 5L, models = "cubist", isolate = TRUE)

    expect_length(lines, 2L)
    expect_match(lines[[2]], "^Isolated fits: cubist")

  })

})

## =========================================================================
## config_costs() and dispatch_order()
## =========================================================================

describe("config_costs()", {

  it("has a positive cost for every model and feature selection configure() admits", {

    keys <- as.vector(outer(VALID_MODELS, VALID_FEATURE_SELECTION, paste, sep = "/"))

    ## Each cell once: a second copy of a cell would never be read, since a
    ## lookup takes the first
    expect_identical(sort(names(CONFIG_COST_SECONDS)), sort(keys))
    expect_true(all(is.finite(CONFIG_COST_SECONDS) & CONFIG_COST_SECONDS > 0))

  })

  it("has a row exponent for every model, once", {

    expect_identical(sort(names(CONFIG_ROW_EXPONENT)), sort(VALID_MODELS))
    expect_true(all(is.finite(CONFIG_ROW_EXPONENT) & CONFIG_ROW_EXPONENT > 0))

  })

  it("is the cell at the grid's rows", {

    configs <- tibble::tibble(model = c("cubist", "plsr"), feature_selection = c("pca", "none"))

    expect_equal(config_costs(configs, CONFIG_ROWS_REF), unname(CONFIG_COST_SECONDS[c("cubist/pca", "plsr/none")]))

  })

  it("reorders models by their row exponents as the rows grow", {

    ## Cubist's fits grow faster with the rows than xgboost's: the cheaper
    ## configuration on the measured grid is the dearer one on a library
    ## draw's rows
    configs <- tibble::tibble(model = c("xgboost", "cubist"), feature_selection = c("correlation", "pca"))

    expect_gt(CONFIG_ROW_EXPONENT[["cubist"]], CONFIG_ROW_EXPONENT[["xgboost"]])
    expect_identical(dispatch_order(config_costs(configs, CONFIG_ROWS_REF)), c(1L, 2L))
    expect_identical(dispatch_order(config_costs(configs, 8272)), c(2L, 1L))

  })

  it("refuses a configuration whose cell the table lacks, as a bug", {

    configs <- tibble::tibble(model = "rf", feature_selection = "lasso")

    expect_error(config_costs(configs, 100), "has no cost for", class = "horizons_error_internal")

  })

})

describe("dispatch_order()", {

  it("starts the longest first, and keeps grid order among equal costs", {

    expect_identical(dispatch_order(c(5, 30, 10, 10, 1)), c(2L, 3L, 4L, 1L, 5L))
    expect_identical(dispatch_order(c(5, 30, 10, 10, 1), longest_first = TRUE), c(2L, 3L, 4L, 1L, 5L))

  })

  it("keeps grid order when optimize_order = FALSE asks it", {

    expect_identical(dispatch_order(c(5, 30, 10, 10, 1), longest_first = FALSE), 1:5)
    expect_identical(dispatch_order(numeric(0), longest_first = FALSE), integer(0))

  })

})

## =========================================================================
## The daemons
## =========================================================================

describe("connected_daemons()", {

  it("is 0 with no daemons set", {

    mirai::daemons(0)

    expect_identical(connected_daemons(), 0L)

  })

  it("counts the daemons connected, which check_parallel_backend() passes silently at two", {

    skip_on_cran()
    local_test_daemons(2)

    expect_identical(connected_daemons(), 2L)

    ## Two daemons are enough: no warning, and TRUE
    expect_silent(ok <- check_parallel_backend("evaluate", log_open("evaluate")))
    expect_true(ok)

  })

})

describe("check_parallel_backend()", {

  it("records a substitution and returns FALSE with no daemons, naming the call to set them", {

    mirai::daemons(0)
    collector <- log_open("evaluate")

    expect_no_warning(ok <- check_parallel_backend("evaluate", collector))
    expect_false(ok)

    rows <- log_close(collector)
    msg  <- gsub("\\s+", " ", rows$message)
    expect_identical(rows$topic, "substitution")
    expect_match(msg, "but 0 mirai daemons are connected, so it ran sequentially", fixed = TRUE)
    expect_match(msg, "Set daemons before calling, for example `mirai::daemons(4)`", fixed = TRUE)
    expect_match(msg, "A `future::plan()` is no longer used.", fixed = TRUE)

  })

  it("records it for a single daemon (the #37 shape)", {

    skip_on_cran()
    local_test_daemons(1)
    collector <- log_open("fit")

    expect_false(check_parallel_backend("fit", collector))
    rows <- log_close(collector)
    expect_match(rows$message, "fit().*1 mirai daemon is connected")

  })

  it("never sets, resizes or resets the daemons", {

    skip_on_cran()
    local_test_daemons(2)

    ## The dispatcher is a new one after any reset, even to the same size
    before <- daemons_record()

    check_parallel_backend("evaluate", log_open("evaluate"))

    expect_identical(daemons_record(), before)

  })

})

## =========================================================================
## The configs axis's window and the stops on the daemons
## =========================================================================
## mirai() is mocked to hand each configuration's value back at once, as a
## resolved task: a list whose `data` is the value, which mirai::unresolved()
## reads as resolved.

## A daemon's death as mirai returns it
died_value <- function() structure(19L, class = "errorValue")

describe("await_round()", {

  it("stops when no daemon is connected while a task waits, rather than waiting for ever", {

    skip_on_cran()

    task <- local_unresolved_task()

    expect_error(
      with_deadline(await_round(list(task), function() rlang::abort("No daemon is left.", class = "test_no_daemons")), 10),
      class = "test_no_daemons"
    )

  })

})

## A configuration's slice as its task returns it: its results row, and a
## failure's error note
task_slice <- function(id, status = "success") {

  if (identical(status, "failed")) return(failed_slice(id, "SOC", "Grid search failed: mocked", slot = "evaluation"))

  slice         <- empty_tables("evaluation")
  slice$results <- tibble::tibble(config_id = id, outcome = "SOC", status = status, runtime_secs = 1)
  slice

}

describe("dispatch_configs()", {

  it("collects every task that finished in a pass before it stops, so the stop carries their tables", {

    ## Equal costs, so they start in grid order
    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002", "cfg_003"),
                              model = "plsr", feature_selection = "none")
    row     <- function(id) task_slice(id)

    ## The first configuration's daemon died, and the second's row came in
    ## in the same pass
    values <- list(died_value(), row("cfg_002"), row("cfg_003"))

    local_mocked_bindings(connected_daemons = function() 2L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = values[[.args$config_i]])
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()

    err <- expect_error(
      dispatch_configs(configs, 1:3, "payload.rds", finished, function() bind_slices(finished$slices, "evaluation"),
                       finish = function(i, row) NULL),
      class = "horizons_error_systemic"
    )

    expect_identical(err$results$results$config_id, "cfg_002")
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "The mirai daemon running configuration \"cfg_001\" stopped while it ran (`errorValue` 19, Connection reset)",
                 fixed = TRUE)
    expect_null(err$parent)

  })

  it("says memory ran out in a daemon's death when the out-of-memory count rose while its configuration ran, and claims neither cause when it did not", {

    configs <- tibble::tibble(config_id = "cfg_001", model = "plsr", feature_selection = "none")

    local_mocked_bindings(connected_daemons = function() 2L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = died_value())
    }, .package = "mirai")

    ## The count read as the configuration is sent and as it stops, `counts`
    ## in turn; the configuration on `inner` daemons
    stop_with <- function(counts, inner = 2L) {
      reads <- 0L
      local_mocked_bindings(oom_kills = function() {
        reads <<- reads + 1L
        counts[[min(reads, length(counts))]]
      })
      finished      <- new.env(parent = emptyenv())
      finished$slices <- list()
      err <- expect_error(dispatch_configs(configs, 1L, "payload.rds", finished, function() NULL,
                                           finish = function(i, row) NULL, inner = inner),
                          class = "horizons_error_systemic")
      gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
    }

    rose <- stop_with(c(0L, 2L))
    expect_match(rose, "Memory ran out while it ran: the system's out-of-memory killer ended 2 processes.",
                 fixed = TRUE)
    expect_match(rose, "Fewer daemons need less memory (set a smaller count with `mirai::daemons()`), and `control_horizons(workers_per_config = 1)` starts no inner daemons.",
                 fixed = TRUE)
    expect_no_match(rose, "A daemon stops this way", fixed = TRUE)

    ## With no configuration on inner daemons, turning them off is no remedy
    unsplit <- stop_with(c(0L, 2L), inner = 1L)
    expect_match(unsplit, "Fewer daemons need less memory (set a smaller count with `mirai::daemons()`).", fixed = TRUE)
    expect_no_match(unsplit, "workers_per_config", fixed = TRUE)

    ## Kills counted before it was sent are not its cause; and no count, no
    ## claim
    for (flat in list(c(3L, 3L), c(NA_integer_, NA_integer_))) {
      msg <- stop_with(flat)
      expect_no_match(msg, "Memory ran out", fixed = TRUE)
      expect_match(msg, "A daemon stops this way when the system kills it, most often for memory, or when its engine crashes.",
                   fixed = TRUE)
      expect_match(msg, "Fewer daemons need less memory", fixed = TRUE)
    }

  })

  it("does not give a kill counted while an earlier configuration ran as the cause of a later one's death", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002"), model = "plsr", feature_selection = "none")

    ## One daemon, so they run in turn: the first is killed for memory in a
    ## way the run survives (an inner daemon of its own, say) and returns its
    ## row; the second's daemon then dies with nothing more counted
    kills <- 0L
    local_mocked_bindings(connected_daemons = function() 1L, oom_kills = function() kills)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      if (.args$config_i == 1L) {
        kills <<- 1L
        list(data = task_slice("cfg_001"))
      } else {
        list(data = died_value())
      }
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()

    err <- expect_error(dispatch_configs(configs, 1:2, "payload.rds", finished, function() bind_slices(finished$slices, "evaluation"),
                                         finish = function(i, row) NULL),
                        class = "horizons_error_systemic")
    msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))

    expect_identical(err$results$results$config_id, "cfg_001")
    expect_match(msg, "The mirai daemon running configuration \"cfg_002\" stopped while it ran", fixed = TRUE)
    expect_no_match(msg, "Memory ran out", fixed = TRUE)
    expect_match(msg, "A daemon stops this way when the system kills it", fixed = TRUE)

  })

  it("hands each slice to finish once it is in finished$slices, and stops where finish stops", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002", "cfg_003"),
                              model = "plsr", feature_selection = "none")

    local_mocked_bindings(connected_daemons = function() 1L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = task_slice(configs$config_id[.args$config_i]))
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()
    handed        <- list()

    ## The second row's finish stops the run, as a failed write does
    finish <- function(i, row) {
      handed[[length(handed) + 1L]] <<- list(i = i, id = row$results$config_id, in_rows = length(finished$slices))
      if (i == 2L) rlang::abort("The write failed.", class = "test_finish_stop")
    }

    expect_error(dispatch_configs(configs, 1:3, "payload.rds", finished, function() NULL, finish = finish),
                 class = "test_finish_stop")

    expect_identical(handed, list(list(i = 1L, id = "cfg_001", in_rows = 1L), list(i = 2L, id = "cfg_002", in_rows = 2L)))

  })

  it("collects every slice of a pass before it finishes any, then hands those that did not fail first, so a stop carries the whole pass", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002", "cfg_003", "cfg_004"),
                              model = "plsr", feature_selection = "none")
    status  <- c("failed", "failed", "success", "search_skipped")

    ## Three daemons: the first three come in together, the fourth after
    local_mocked_bindings(connected_daemons = function() 3L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = task_slice(configs$config_id[.args$config_i], status[.args$config_i]))
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()
    handed        <- list()

    ## The first row handed stops the run, as a trip does
    finish <- function(i, row) {
      handed[[length(handed) + 1L]] <<- list(id = row$results$config_id, in_rows = length(finished$slices))
      if (length(handed) == 2L) rlang::abort("The breaker tripped.", class = "test_finish_stop")
    }

    expect_error(dispatch_configs(configs, 1:4, "payload.rds", finished, function() NULL, finish = finish),
                 class = "test_finish_stop")

    ## The success first, then the failures in the order collected, each once
    ## all three were in finished$slices
    expect_identical(handed, list(list(id = "cfg_003", in_rows = 3L), list(id = "cfg_001", in_rows = 3L)))
    expect_identical(vapply(finished$slices, function(s) s$results$config_id, character(1)), c("cfg_001", "cfg_002", "cfg_003"))

  })

  it("stops as systemic, naming the file and why, with the tables so far, when a daemon cannot read the configurations' data", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002", "cfg_003"),
                              model = "plsr", feature_selection = "none")
    row     <- function(id) task_slice(id)

    ## The second configuration's daemon could not read the payload, and the
    ## first's row came in in the same pass
    unread <- structure(list(path = "/runs/out/tmp/payload-1a2b.rds", reason = "the file system is gone",
                             file = "the configurations' data"),
                        class = "horizons_run_file_unread")
    values <- list(row("cfg_001"), unread, row("cfg_003"))

    local_mocked_bindings(connected_daemons = function() 2L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = values[[.args$config_i]])
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()

    err <- expect_error(
      dispatch_configs(configs, 1:3, unread$path, finished, function() bind_slices(finished$slices, "evaluation"),
                       finish = function(i, row) NULL),
      class = "horizons_error_systemic"
    )

    msg <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
    expect_match(msg, "The mirai daemon running configuration \"cfg_002\" could not read the configurations' data from",
                 fixed = TRUE)
    expect_match(msg, "/runs/out/tmp/payload-1a2b.rds", fixed = TRUE)
    expect_match(msg, "the file system is gone", fixed = TRUE)

    ## Both ways the file goes: daemons that cannot reach output_dir, and
    ## another run started into it
    expect_match(msg, "daemons on another machine need an `output_dir` on a file system they share with it", fixed = TRUE)
    expect_match(msg, "One `output_dir` serves one run at a time, and a run started into it removes an earlier run's files.",
                 fixed = TRUE)
    expect_identical(err$results$results$config_id, "cfg_001")
    expect_null(err$parent)

  })

})

## The window on a clock of its own: mirai() is mocked to start a unit at
## the clock's time and resolve it `dur` rounds later, and each wait moves
## the clock one round, so which units start when, and how many slots are in
## flight each round, follow from the window's rule alone.
run_window <- function(slots, dur, width, order = seq_along(slots), .env = parent.frame()) {

  clock <- new.env(parent = emptyenv())
  clock$t     <- 0L
  clock$start <- rep(NA_integer_, length(slots))
  clock$busy  <- integer(0)

  testthat::local_mocked_bindings(
    connected_daemons = function() width,
    await_round = function(tasks, no_daemons) {
      running <- which(!is.na(clock$start) & clock$start <= clock$t & clock$t < clock$start + dur)
      clock$busy <- c(clock$busy, sum(slots[running]))
      clock$t <- clock$t + 1L
    },
    .env = .env
  )
  testthat::local_mocked_bindings(
    mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      clock$start[.args$unit] <- clock$t
      list(unit = .args$unit, data = .args$unit)
    },
    unresolved = function(x) clock$t < clock$start[x$unit] + dur[x$unit],
    stop_mirai = function(x) invisible(NULL),
    .package = "mirai", .env = .env
  )

  task_call <- quote(worker(unit))

  with_deadline(dispatch_units(
    n           = length(slots),
    order       = order,
    task        = function(i) list(call = task_call, args = list(worker = identity, unit = i)),
    collect     = function(i, value) NULL,
    label       = function(i) list(what = "unit", id = i),
    rows_so_far = function() NULL,
    slots       = function(i) slots[[i]]
  ), 10)

  list(start = clock$start, busy = clock$busy)

}

describe("dispatch_units() with slots", {

  it("never has more slots in flight than daemons connected", {

    got <- run_window(slots = c(3L, 1L, 1L, 2L, 1L, 1L), dur = c(4L, 1L, 2L, 3L, 1L, 2L), width = 4L)

    expect_false(anyNA(got$start))
    expect_lte(max(got$busy), 4L)

  })

  it("passes over a unit whose slots are not free for the next that fits, and starts it first once they are", {

    ## On 4 daemons: A (1) and B (2) start; C needs 3, so D (1) starts in its
    ## place. Once B and D are done C starts, ahead of F behind it, which
    ## would also have fitted
    got <- run_window(slots = c(A = 1L, B = 2L, C = 3L, D = 1L, E = 1L, F = 1L),
                      dur   = c(10L, 2L, 5L, 1L, 1L, 1L), width = 4L)

    expect_identical(got$start[[4]], 0L)
    expect_lt(got$start[[4]], got$start[[3]])
    expect_lt(got$start[[3]], got$start[[6]])
    expect_lte(max(got$busy), 4L)

  })

  it("starts a unit wider than the daemons connected once nothing is in flight, alone", {

    got <- run_window(slots = c(1L, 4L, 1L), dur = c(2L, 2L, 1L), width = 2L)

    ## The third fits beside the first and starts; the wide one waits until
    ## both are done, then runs alone, its 4 slots the only ones in flight
    expect_identical(got$start, c(0L, 2L, 0L))
    expect_identical(got$busy, c(2L, 1L, 4L, 4L))

  })

  it("starts units of one slot in their order, as many at once as daemons connected", {

    got <- run_window(slots = rep(1L, 5), dur = c(1L, 3L, 1L, 1L, 1L), width = 2L, order = c(2L, 4L, 1L, 3L, 5L))

    expect_identical(got$start, c(1L, 0L, 2L, 0L, 3L))
    expect_lte(max(got$busy), 2L)

  })

  it("runs floor(n / w) units of the width at once, never more than the daemons, at each width a run can have", {

    ## Twelve units of the run's width, each four rounds long, on n daemons
    for (n in c(4L, 5L, 16L)) {
      for (w in c(1L, 2L, 5L)[c(1L, 2L, 5L) < n]) {

        what <- sprintf("w = %d on %d daemons", w, n)
        got  <- run_window(slots = rep(w, 12), dur = rep(4L, 12), width = n)

        expect_false(anyNA(got$start), label = what)
        expect_lte(max(got$busy), n, label = what)
        expect_identical(max(got$busy), min(n %/% w, 12L) * w, label = what)

      }
    }

  })

})

describe("dispatch_units() for fit()'s members", {

  ## fit()'s members axis runs its members through the same window, labeled
  ## as members of fit(): each stop names the member and the verb (#60)
  run_members <- function(values, width = 2L) {

    local_mocked_bindings(connected_daemons = function() width)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      list(data = values[[.args$i]])
    }, .package = "mirai")

    got <- list()

    dispatch_units(
      n           = length(values),
      order       = seq_along(values),
      task        = function(i) list(call = quote(worker(i)), args = list(worker = identity, i = i)),
      collect     = function(i, value) got[[i]] <<- value,
      label       = function(i) list(what = "member", id = sprintf("cfg_%03d", i)),
      rows_so_far = function() {
        bind_slices(lapply(which(!vapply(got, is.null, logical(1))), function(i) {
          mock_member(sprintf("cfg_%03d", i))$slice
        }), "models")
      },
      verb        = "fit"
    )

  }

  it("stops as systemic, naming the member and fit(), with the members so far, when a member's daemon dies", {

    err <- expect_error(run_members(list(list(status = "success"), died_value())), class = "horizons_error_systemic")

    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "The mirai daemon running member \"cfg_002\" stopped while it ran (`errorValue` 19, Connection reset), so `fit()` cannot go on.",
                 fixed = TRUE)
    expect_identical(err$results$results$config_id, "cfg_001")

  })

})

describe("daemon_reports()", {

  it("stops as systemic when a daemon dies during the check, with the verb's empty table, as the window does", {

    local_mocked_bindings(everywhere = function(...) structure(list(list(data = died_value())), class = "mirai_map"),
                          .package = "mirai")

    empty <- bind_slices(list(), "models")
    err   <- expect_error(daemon_reports("rules", "fit", empty), class = "horizons_error_systemic")

    expect_false(inherits(err, "horizons_error_dependency"))
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "A mirai daemon stopped while `fit()` checked the daemons before the run (`errorValue` 19, Connection reset)",
                 fixed = TRUE)
    expect_identical(err$results, empty)

  })

  it("says memory ran out when the out-of-memory count rose during the check, and gives no remedy of inner daemons, none having started", {

    local_mocked_bindings(everywhere = function(...) structure(list(list(data = died_value())), class = "mirai_map"),
                          .package = "mirai")
    reads <- 0L
    local_mocked_bindings(oom_kills = function() {
      reads <<- reads + 1L
      if (reads == 1L) 4L else 5L
    })

    err <- expect_error(daemon_reports("rules", "evaluate"), class = "horizons_error_systemic")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "Memory ran out while it ran: the system's out-of-memory killer ended 1 process.",
                 fixed = TRUE)
    expect_match(msg, "Fewer daemons need less memory", fixed = TRUE)
    expect_no_match(msg, "inner_daemons", fixed = TRUE)

  })

})

## =========================================================================
## What ended a process: the kernel's out-of-memory count
## =========================================================================
## The readers on control-group trees built in a temporary directory, through
## the cgroup_paths() seam.

## A cgroup v2 tree, until the calling frame exits: this process named in
## its groups' file by `self`, and a `memory.events` holding `oom_kill`
## `count` in each group of `with` ("/" the mount's root), with a
## `memory.events.local` beside it whose count is lower, as a group's own is
## when the kills were below it. Returns the mount's root.
local_cgroup_tree <- function(path, with = path, count = 3L, self = paste0("0::", path), .env = parent.frame()) {

  base <- withr::local_tempdir(.local_envir = .env)
  root <- file.path(base, "cgroup")
  at   <- function(p) if (p %in% c("", "/")) root else file.path(root, sub("^/+", "", p))

  dir.create(at(path), recursive = TRUE)

  for (w in with) {
    dir.create(at(w), recursive = TRUE, showWarnings = FALSE)
    events <- function(k) c("low 0", "high 0", "max 4", paste("oom", k + 1L), paste("oom_kill", k), "oom_group_kill 0")
    writeLines(events(count), file.path(at(w), "memory.events"))
    writeLines(events(max(count - 2L, 0L)), file.path(at(w), "memory.events.local"))
  }

  if (!is.null(self)) writeLines(self, file.path(base, "self"))

  testthat::local_mocked_bindings(cgroup_paths = function() list(self = file.path(base, "self"), root = root),
                                  .package = "horizons", .env = .env)

  root

}

## A directory as one spelling of it. The walk up a tree goes through
## dirname(), which on Windows writes the path with forward slashes; what
## memory_cgroup() promises is which directory is the group.
same_dir <- function(path) normalizePath(path, winslash = "/")

describe("memory_cgroup() and oom_kills()", {

  it("read the count of this process's own group, the hierarchical one, not the group's local count", {

    root <- local_cgroup_tree("/user.slice/user-1000.slice/session-2.scope")

    expect_identical(same_dir(memory_cgroup()), same_dir(file.path(root, "user.slice/user-1000.slice/session-2.scope")))
    expect_identical(oom_kills(), 3L)

  })

  it("walk up to the nearest group with memory.events, which a group below an enabled subtree lacks", {

    ## A Slurm task's processes, with the controller enabled down to the
    ## step's user group only
    root <- local_cgroup_tree("/system.slice/slurmstepd.scope/job_7/step_0/user/task_0",
                              with = "/system.slice/slurmstepd.scope/job_7/step_0/user", count = 5L)

    expect_identical(same_dir(memory_cgroup()), same_dir(file.path(root, "system.slice/slurmstepd.scope/job_7/step_0/user")))
    expect_identical(oom_kills(), 5L)

  })

  it("read a container's own group at the mount's root, where its cgroup namespace puts it", {

    root <- local_cgroup_tree("/", with = "/", count = 1L)

    expect_identical(same_dir(memory_cgroup()), same_dir(root))
    expect_identical(oom_kills(), 1L)

  })

  it("give no count where there is none to read, and never fail", {

    ## The host's root, which has no memory.events
    local_cgroup_tree("/", with = character(0))
    expect_null(memory_cgroup())
    expect_identical(oom_kills(), NA_integer_)

  })

  it("give no count on cgroup v1, without the file (macOS, Windows), without an oom_kill line, or with a file they cannot read", {

    ## cgroup v1: no line for the unified hierarchy
    local_cgroup_tree("/user.slice", self = c("12:memory:/user.slice", "1:name=systemd:/user.slice"))
    expect_identical(oom_kills(), NA_integer_)

    ## No file naming this process's groups
    local_cgroup_tree("/user.slice", self = NULL)
    expect_identical(oom_kills(), NA_integer_)

    ## A memory.events without the line
    root <- local_cgroup_tree("/user.slice")
    writeLines(c("low 0", "high 0"), file.path(root, "user.slice", "memory.events"))
    expect_identical(oom_kills(), NA_integer_)

    ## One that cannot be read: a directory in its place
    root <- local_cgroup_tree("/user.slice", with = character(0))
    dir.create(file.path(root, "user.slice", "memory.events"))
    expect_no_warning(expect_identical(oom_kills(), NA_integer_))

  })

  it("read this system's own files as a count or NA, never an error", {

    kills <- oom_kills()

    expect_type(kills, "integer")
    expect_length(kills, 1L)
    expect_true(is.na(kills) || kills >= 0L)

  })

})

describe("death_cause_lines()", {

  it("says memory ran out, and what was counted, when the count rose while the work ran", {

    expect_identical(death_cause_lines(2L), c(
      "x" = "Memory ran out while it ran: the system's out-of-memory killer ended 2 processes.",
      "i" = "Fewer daemons need less memory (set a smaller count with {.code mirai::daemons()})."
    ))
    expect_match(death_cause_lines(1L)[["x"]], "ended 1 process.", fixed = TRUE)

  })

  it("gives turning inner daemons off as a remedy only where the run split a unit over them", {

    for (kills in list(2L, NA_integer_)) {
      expect_identical(death_cause_lines(kills, split = TRUE)[[2]],
                       "Fewer daemons need less memory (set a smaller count with {.code mirai::daemons()}), and {.code control_horizons(workers_per_config = 1)} starts no inner daemons.")
      expect_no_match(death_cause_lines(kills)[[2]], "workers_per_config", fixed = TRUE)
    }

    expect_identical(death_cause_lines(2L, "process", split = TRUE), death_cause_lines(2L, "process"))

  })

  it("names the usual causes and claims neither when the count did not rise or could not be read", {

    for (kills in list(0L, NA_integer_)) {
      lines <- death_cause_lines(kills)
      expect_named(lines, c("i", "i"))
      expect_identical(lines[[1]], "A daemon stops this way when the system kills it, most often for memory, or when its engine crashes.")
    }

  })

  it("words an isolated process's cause and gives its own remedy", {

    expect_identical(death_cause_lines(NA_integer_, "process"), c(
      "i" = "A process stops this way when the system kills it, most often for memory, or when its engine crashes.",
      "i" = "{.code control_horizons(isolate = FALSE)} starts no process for it."
    ))
    expect_named(death_cause_lines(3L, "process"), c("x", "i"))

  })

})

## =========================================================================
## Inner daemons: a long configuration's folds on daemons of its own
## =========================================================================
## A configuration's task starts them on its daemon's default profile. Here
## the session stands in for that daemon, with no daemons of its own set, so
## each test resets the profile it sets.

describe("start_inner_daemons()", {

  it("starts the daemons on this process's profile, with its libraries and one thread, leaving its variables as they were", {

    skip_on_cran()

    mirai::daemons(0)
    vars <- c("R_LIBS", "OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS")
    was  <- Sys.getenv(vars, unset = NA)
    withr::defer(mirai::daemons(0))

    expect_true(with_deadline(start_inner_daemons(2L, "rf", "none"), 30))
    expect_identical(connected_daemons(), 2L)

    seen <- with_deadline(mirai::collect_mirai(mirai::mirai(Sys.getenv(vars), vars = vars)), 30)

    expect_identical(seen[["R_LIBS"]], paste(.libPaths(), collapse = .Platform$path.sep))
    expect_identical(unname(seen[c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS")]),
                     rep(as.character(ENGINE_THREADS), 2))
    expect_identical(Sys.getenv(vars, unset = NA), was)

  })

  it("sets each inner daemon up as a configuration's daemon is: the engines' thread options, kept from task to task (installed build)", {

    skip_on_cran()
    skip_if_dev_package()

    mirai::daemons(0)
    withr::defer(mirai::daemons(0))

    expect_true(with_deadline(start_inner_daemons(2L, "rf", "none"), 30))

    ## Read by a task on each, after the set-up's own: mirai's cleanup
    ## restores a daemon's options after every task but what everywhere() set
    wanted <- engine_thread_options()
    seen   <- with_deadline(mirai::everywhere(lapply(stats::setNames(nm = names), getOption),
                                              .args = list(names = names(wanted)))[], 30)

    expect_length(seen, 2L)
    for (s in seen) expect_identical(s, wanted)

  })

  it("resets the profile and says so when the daemons do not connect in time", {

    skip_on_cran()

    mirai::daemons(0)
    withr::defer(mirai::daemons(0))
    local_mocked_bindings(launch_local = function(...) invisible(NULL), .package = "mirai")

    expect_false(with_deadline(start_inner_daemons(2L, "rf", "none", seconds = 0.5), 10))
    expect_false(mirai::daemons_set())

  })

})

describe("watch_inner_daemons()", {

  it("returns the configuration's value while its inner daemons stay, and the death's record once one has gone", {

    skip_on_cran()

    mirai::daemons(0)
    withr::defer(mirai::daemons(0))
    expect_true(with_deadline(start_inner_daemons(2L, "plsr", "none"), 30))

    expect_identical(watch_inner_daemons("row", 2L, "cfg_001"), "row")

    ## One inner daemon kills itself, and the configuration returns
    kill_one <- function() {
      mirai::mirai(kill_this_process)
      while (connected_daemons() > 1L) Sys.sleep(0.05)
      "row"
    }
    died <- with_deadline(watch_inner_daemons(kill_one(), 2L, "cfg_001"), 30)

    expect_s3_class(died, "horizons_inner_daemon_died")
    expect_identical(died[c("id", "started", "connected")], list(id = "cfg_001", started = 2L, connected = 1L))
    ## A kill by a signal is not the out-of-memory killer's
    expect_type(died$oom_kills, "integer")
    expect_true(is.na(died$oom_kills) || died$oom_kills == 0L)

    ## The same when the configuration's error is how the death showed
    fail_after <- function() {
      while (connected_daemons() > 1L) Sys.sleep(0.05)
      rlang::abort("Argument 1 must be a data frame or a named atomic vector.")
    }
    expect_s3_class(watch_inner_daemons(fail_after(), 2L, "cfg_001"), "horizons_inner_daemon_died")

  })

  it("passes a configuration's error through while its inner daemons stay", {

    local_mocked_bindings(connected_daemons = function() 2L)

    expect_error(watch_inner_daemons(rlang::abort("its own", class = "test_own"), 2L, "cfg_001"),
                 class = "test_own")

  })

  it("puts the out-of-memory count's rise over the work on the death's record", {

    connected <- 2L
    counts    <- c(7L, 9L)
    local_mocked_bindings(connected_daemons = function() connected,
                          oom_kills         = function() { k <- counts[[1]]; counts <<- counts[-1]; k })

    died <- watch_inner_daemons({ connected <- 1L; "row" }, 2L, "cfg_001")

    expect_identical(died$oom_kills, 2L)

  })

})

describe("run_on_inner_daemons()", {

  it("runs the unit again on its own daemon, once, without inner daemons, after one of them stops, resetting them first", {

    calls <- character(0)

    local_mocked_bindings(
      start_inner_daemons = function(...) TRUE,
      watch_inner_daemons = function(expr, n, id) {
        expr
        structure(list(id = id, started = n, connected = n - 1L, oom_kills = 2L), class = "horizons_inner_daemon_died")
      }
    )
    local_mocked_bindings(
      daemons = function(n, ...) calls <<- c(calls, paste("daemons", n)),
      info    = function(...) c(completed = 4L),
      .package = "mirai"
    )

    run   <- function(on_inner) {
      calls <<- c(calls, paste("run", on_inner))
      tibble::tibble(config_id = "cfg_001", on_inner = on_inner)
    }
    value <- run_on_inner_daemons(run, 3L, tibble::tibble(config_id = "cfg_001", model = "rf", feature_selection = "none"))

    expect_identical(calls, c("run TRUE", "daemons 0", "run FALSE", "daemons 0"))
    expect_false(value$on_inner)
    expect_identical(attr(value, "inner_daemons"),
                     list(daemons = 3L, started = TRUE, completed = 0L, died = 1L, oom_kills = 2L))

  })

  it("records no death, and the tasks the inner daemons ran, when none stops", {

    completed <- 4L

    local_mocked_bindings(start_inner_daemons = function(...) TRUE,
                          watch_inner_daemons = function(expr, n, id) expr)
    local_mocked_bindings(daemons = function(...) NULL,
                          info    = function(...) c(completed = completed),
                          .package = "mirai")

    value <- run_on_inner_daemons(function(on_inner) { completed <<- 10L; "row" }, 2L,
                                  tibble::tibble(config_id = "cfg_001", model = "rf", feature_selection = "none"))

    expect_identical(attr(value, "inner_daemons"),
                     list(daemons = 2L, started = TRUE, completed = 6L, died = 0L, oom_kills = NA_integer_))

  })

})

describe("dispatch_configs() and inner daemons", {

  it("sends each configuration's daemons with its task and keeps its slice's record of them apart", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002"), model = "plsr", feature_selection = "none")
    sent    <- list()

    local_mocked_bindings(connected_daemons = function() 3L)
    local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .timeout = NULL, .compute = NULL) {
      sent[[length(sent) + 1L]] <<- .args$inner
      row <- task_slice(configs$config_id[.args$config_i])
      attr(row, "inner_daemons") <- list(daemons = .args$inner, started = .args$inner > 1L, completed = 0L, died = 0L,
                                         oom_kills = NA_integer_)
      list(data = row)
    }, .package = "mirai")

    finished      <- new.env(parent = emptyenv())
    finished$slices <- list()

    dispatch_configs(configs, 1:2, "payload.rds", finished, function() NULL, finish = function(i, row) NULL,
                     inner = c(1L, 2L))

    expect_identical(unlist(sent), c(1L, 2L))
    expect_null(attr(finished$slices[[2]], "inner_daemons"))
    expect_identical(finished$inner$cfg_002$daemons, 2L)

  })

  it("takes as many of the window's slots for each configuration as its daemons", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002"), model = "plsr", feature_selection = "none")
    seen    <- NULL

    local_mocked_bindings(dispatch_units = function(..., slots, call) seen <<- vapply(1:2, slots, integer(1)))

    dispatch_configs(configs, 1:2, "payload.rds", new.env(), function() NULL, finish = function(i, row) NULL,
                     inner = c(1L, 2L))

    expect_identical(seen, c(1L, 2L))

  })

})

describe("log_inner_daemons()", {

  ## Four configurations on 2 inner daemons each: the first's connected,
  ## the second's and third's did not, the fourth's connected
  records <- list(
    cfg_001 = list(daemons = 2L, started = TRUE, completed = 6L, died = 0L, oom_kills = NA_integer_),
    cfg_002 = list(daemons = 2L, started = FALSE, completed = 0L, died = 0L, oom_kills = NA_integer_),
    cfg_003 = list(daemons = 2L, started = FALSE, completed = 0L, died = 0L, oom_kills = NA_integer_),
    cfg_004 = list(daemons = 2L, started = TRUE, completed = 6L, died = 0L, oom_kills = NA_integer_)
  )
  ids   <- names(records)
  width <- rep(2L, 4)

  notes <- function(pinned = TRUE, inner = width, recs = records) {
    collector <- log_open("evaluate")
    log_inner_daemons(collector, ids, inner, pinned, recs)
    rows <- log_close(collector)
    rows$message <- gsub("\\s+", " ", rows$message)
    rows
  }

  it("notes, from what each task says, the configurations whose inner daemons did not connect, and says nothing of those that ran on them, which the plan said", {

    rows <- notes()

    expect_identical(rows$type, "note")
    expect_identical(rows$ids, list(c("cfg_002", "cfg_003")))
    expect_match(rows$message[[1]],
                 "for 2 configurations did not connect within 60 seconds, so they ran their folds on their own daemons",
                 fixed = TRUE)
    expect_false(any(grepl("ran the folds of", rows$message, fixed = TRUE)))

    ## One that did not connect, alone
    one <- notes(recs = records[c("cfg_001", "cfg_002")], inner = c(2L, 2L, 1L, 1L))
    expect_match(one$message[[1]], "for 1 configuration did not connect within 60 seconds, so it ran its folds on its own daemon:",
                 fixed = TRUE)

    ## None on inner daemons: nothing to say
    expect_identical(nrow(notes(inner = rep(1L, 4))), 0L)

  })

  it("notes, when BLAS cannot be pinned, that the configurations run on inner daemons can differ in rounding, and how to pin it", {

    rows <- notes(pinned = FALSE)
    blas <- rows[grepl("could not pin BLAS", rows$message, fixed = TRUE), ]

    expect_identical(blas$ids, list(c("cfg_001", "cfg_004")))
    expect_match(blas$message,
                 "since RhpcBLASctl is not installed, so the 2 configurations run on inner daemons can differ in floating-point rounding from the same run without them",
                 fixed = TRUE)
    expect_match(blas$message, "or set `Sys.setenv(OPENBLAS_NUM_THREADS = 1)` before `mirai::daemons()`", fixed = TRUE)

    ## Pinned, or none started on inner daemons: nothing of it
    expect_false(any(grepl("could not pin BLAS", notes()$message, fixed = TRUE)))
    started_none <- lapply(records, function(r) { r$started <- FALSE; r })
    expect_false(any(grepl("could not pin BLAS", notes(pinned = FALSE, recs = started_none)$message, fixed = TRUE)))

  })

  it("notes the units that ran again on their own daemon after their inner daemons stopped, with what the count says, and names them nowhere else", {

    again_note <- function(rows) rows[grepl("stopped while", rows$message, fixed = TRUE), ]

    ## The first configuration's inner daemons connected and one stopped,
    ## the out-of-memory count up by one
    recs         <- records
    recs$cfg_001 <- list(daemons = 2L, started = TRUE, completed = 0L, died = 1L, oom_kills = 1L)
    rows         <- notes(recs = recs, pinned = FALSE)
    again        <- again_note(rows)

    expect_identical(again$type, "note")
    expect_identical(again$ids, list("cfg_001"))
    expect_match(again$message, "The inner daemons `evaluate()` started for 1 configuration stopped while it ran, so it ran again on its own daemon, without them:",
                 fixed = TRUE)
    expect_match(again$message, "Memory ran out while it ran: the system's out-of-memory killer ended 1 process.",
                 fixed = TRUE)
    expect_match(again$message, "`control_horizons(workers_per_config = 1)` starts no inner daemons.", fixed = TRUE)

    ## Not also among those that can differ in rounding: it ran unsplit
    blas <- rows[grepl("could not pin BLAS", rows$message, fixed = TRUE), ]
    expect_identical(blas$ids, list("cfg_004"))

    ## Two: the largest count is said, not their sum, since two units on
    ## one machine can both have seen the same kill; one with no count is
    ## left out; with none, no claim
    recs$cfg_002 <- list(daemons = 2L, started = TRUE, completed = 0L, died = 2L, oom_kills = 3L)
    two <- again_note(notes(recs = recs))
    expect_identical(two$ids, list(c("cfg_001", "cfg_002")))
    expect_match(two$message, "started for 2 configurations stopped while they ran, so they ran again on their own daemons, without them:",
                 fixed = TRUE)
    expect_match(two$message, "ended 3 processes", fixed = TRUE)

    recs$cfg_001$oom_kills <- NA_integer_
    expect_match(again_note(notes(recs = recs))$message, "ended 3 processes", fixed = TRUE)

    recs$cfg_002$oom_kills <- NA_integer_
    none <- again_note(notes(recs = recs))
    expect_no_match(none$message, "Memory ran out", fixed = TRUE)
    expect_match(none$message, "A daemon stops this way when the system kills it, most often for memory", fixed = TRUE)

  })

  it("words the summary's line on the units that ran again, and gives none when no unit did", {

    recs         <- records
    recs$cfg_001 <- list(daemons = 2L, started = TRUE, completed = 0L, died = 1L, oom_kills = 1L)

    expect_identical(inner_retry_tree_line(recs, "configuration"),
                     "Inner daemons: 1 configuration ran again on its own daemon after its inner daemons stopped (see the log)")

    recs$cfg_002 <- list(daemons = 2L, started = TRUE, completed = 0L, died = 1L, oom_kills = NA_integer_)
    expect_identical(inner_retry_tree_line(recs, "member"),
                     "Inner daemons: 2 members ran again on their own daemons after their inner daemons stopped (see the log)")

    expect_null(inner_retry_tree_line(records))
    expect_null(inner_retry_tree_line(list()))

  })

  it("says member for fit()'s members on the log", {

    collector <- log_open("fit")
    log_inner_daemons(collector, ids, width, FALSE, records, verb = "fit", unit = "member")
    rows <- log_close(collector)
    msg  <- gsub("\\s+", " ", rows$message)

    expect_match(msg[[1]], "started for 2 members did not connect within 60 seconds, so they ran their folds on their own daemons",
                 fixed = TRUE)
    expect_match(msg[[2]], "so the 2 members run on inner daemons can differ in floating-point rounding", fixed = TRUE)

  })

})

## =========================================================================
## Isolated work: one call in a process of its own
## =========================================================================
## run_isolated() relies on mirai starting a new process for each mirai() sent
## to a profile no daemons() call set (mirai 2.7.2: compute_env() is NULL for
## it, and do_mirai() takes the ephemeral_daemon() branch). The first two
## tests are the guard on that: a later mirai that reused a process for the
## name fails the first, on every platform, and one that held the call fails
## it at its deadline rather than hanging the run; a process left running
## fails the second, on CI first. Every call here waits under a deadline.

describe("run_isolated()", {

  it("runs each call in a process of its own", {

    pids <- with_deadline(c(run_isolated(quote(Sys.getpid()), what = "a test"),
                            run_isolated(quote(Sys.getpid()), what = "a test")), 30)

    expect_length(unique(pids), 2L)
    expect_false(Sys.getpid() %in% pids)

  })

  it("leaves no process running once each value is back", {

    ### tools::pskill() sends no signal 0 on Windows, so it cannot ask
    skip_on_os("windows")

    pids <- with_deadline(c(run_isolated(quote(Sys.getpid()), what = "a test"),
                            run_isolated(quote(Sys.getpid()), what = "a test")), 30)

    expect_true(processes_end(pids))

  })

  it("leaves the daemons as it found them, and runs in none of them", {

    skip_on_cran()

    ## With none set
    mirai::daemons(0)
    before <- daemons_record()
    with_deadline(run_isolated(quote(Sys.getpid()), what = "a test"), 30)
    expect_identical(daemons_record(), before)
    expect_false(mirai::daemons_set(.compute = isolated_profile()))

    ## With two set: the call's process is none of theirs
    local_test_daemons(2)
    before      <- daemons_record()
    daemon_pids <- unlist(with_deadline(mirai::everywhere(Sys.getpid(), .compute = NULL)[], 30))
    pid         <- with_deadline(run_isolated(quote(Sys.getpid()), what = "a test"), 30)

    expect_identical(daemons_record(), before)
    expect_false(pid %in% daemon_pids)
    expect_false(mirai::daemons_set(.compute = isolated_profile()))

  })

  it("starts its process on this session's libraries, so a value it is sent that loads horizons loads this one", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## A process started on the environment's paths alone would find another
    ## horizons first
    decoy <- local_decoy_horizons()
    withr::local_envvar(R_LIBS = decoy)

    ## A function of horizons' namespace loads horizons as the process reads
    ## the message, before the body sets its paths
    loaded <- getNamespaceInfo("horizons", "path")
    path   <- with_deadline(run_isolated(quote(getNamespaceInfo("horizons", "path")),
                                         list(f = draw_training_set), what = "a test",
                                         libraries = unique(c(dirname(loaded), .libPaths()))), 30)

    expect_identical(normalizePath(path), normalizePath(loaded))
    expect_identical(Sys.getenv("R_LIBS"), decoy)

  })

  it("prints what the process printed, and raises its warnings, messages and error here, in order and with their classes", {

    raised <- list()

    err <- expect_error(
      withCallingHandlers(
        utils::capture.output(
          with_deadline(run_isolated(quote({
            cat("printed in the process\n")
            message("a message")
            warning("a warning")
            rlang::abort("an error", class = c("horizons_error_probe", "horizons_error_run", "horizons_error"),
                         field = "a field")
          }), what = "a test"), 30),
          file = (printed <- withr::local_tempfile())
        ),
        warning = function(w) {
          raised[[length(raised) + 1L]] <<- w
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          raised[[length(raised) + 1L]] <<- m
          invokeRestart("muffleMessage")
        }
      ),
      class = "horizons_error_probe"
    )

    expect_identical(readLines(printed), "printed in the process")
    expect_length(raised, 2L)
    expect_s3_class(raised[[1]], "message")
    expect_match(conditionMessage(raised[[1]]), "a message")
    expect_s3_class(raised[[2]], "simpleWarning")
    expect_identical(conditionMessage(raised[[2]]), "a warning")

    expect_identical(class(err)[1:3], c("horizons_error_probe", "horizons_error_run", "horizons_error"))
    expect_identical(err$field, "a field")
    expect_identical(conditionMessage(err), "an error")

  })

  it("returns the value of a call that warns, and takes its values by name", {

    expect_warning(
      value <- with_deadline(run_isolated(quote({ warning("careful"); a + b }), list(a = 1, b = 2), what = "a test"), 30),
      "careful"
    )
    expect_identical(value, 3)

    expect_error(run_isolated(quote(1), list(1), what = "a test"), class = "horizons_error_internal")
    expect_error(run_isolated(quote(1), list(.horizons_seed = 1), what = "a test"),
                 class = "horizons_error_internal")

  })

  it("sends a plain body however horizons was installed: no source references and no coverage counts", {

    ## A keep-source install would put srcrefs on the body's calls, and covr
    ## its count() calls in them; either makes the body large, and the
    ## process load horizons to read it
    body <- isolated_body(quote(f(x = x)))

    expect_identical(body, str2lang(deparse1(body, collapse = "\n")))
    expect_false(any(c("count", "covr") %in% all.names(body)))
    expect_lt(length(serialize(body, NULL)), 5000)
    expect_true("f" %in% all.names(body))
    expect_false(".horizons_expr" %in% all.names(body))

  })

  it("is called by name: each argument a symbol of its own name, so the call holds none of the data", {

    expect_identical(call_by_name(quote(f), list(a = 1:3, b = "x")), quote(f(a = a, b = b)))
    expect_identical(call_by_name(quote(pkg::f), list()), quote(pkg::f()))
    expect_error(call_by_name(quote(f), list(1)), class = "horizons_error_internal")
    expect_error(call_by_name(quote(f), list(a = 1, 2)), class = "horizons_error_internal")

  })

  it("seeds its process from one draw of the caller's stream, so the caller's seed governs what it draws", {

    draw <- function() with_deadline(run_isolated(quote(stats::runif(2)), what = "a test"), 30)

    set.seed(11)
    first <- draw()
    after <- stats::runif(1)

    set.seed(11)
    again <- draw()

    ## Another seed, another draw in the process
    set.seed(12)
    other <- draw()

    set.seed(11)
    sample.int(100000L, 1L)

    expect_identical(again, first)
    expect_false(identical(other, first))
    expect_identical(stats::runif(1), after)

  })

  it("stops as horizons_error_process_died when its process ends without its result", {

    err <- expect_error(
      with_deadline(run_isolated(kill_this_process, what = "a Cubist fit"), 30),
      class = "horizons_error_process_died"
    )

    expect_s3_class(err, "horizons_error_run")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, paste(PROCESS_DIED, "a Cubist fit ended without returning its result"), fixed = TRUE)
    expect_match(msg, "(mirai's `errorValue` 19, Connection reset)", fixed = TRUE)
    expect_match(msg, "control_horizons(isolate = FALSE)", fixed = TRUE)
    expect_identical(connected_daemons(), 0L)

  })

  it("says memory ran out when the out-of-memory count rose while its process ran, and names the usual causes when it did not", {

    ## The count read before the process starts and as its death is met
    die <- function(counts) {
      reads <- 0L
      local_mocked_bindings(oom_kills = function() {
        reads <<- reads + 1L
        counts[[min(reads, length(counts))]]
      })
      err <- expect_error(
        with_deadline(run_isolated(kill_this_process, what = "a Cubist fit"), 30),
        class = "horizons_error_process_died"
      )
      conditionMessage(err)
    }

    rose <- die(c(5L, 6L))
    expect_match(gsub("\\s+", " ", rose), "Memory ran out while it ran: the system's out-of-memory killer ended 1 process.",
                 fixed = TRUE)
    expect_match(gsub("\\s+", " ", rose), "`control_horizons(isolate = FALSE)` starts no process for it.", fixed = TRUE)

    flat <- die(c(5L, 5L))
    expect_no_match(flat, "Memory ran out", fixed = TRUE)
    expect_match(gsub("\\s+", " ", flat), "A process stops this way when the system kills it, most often for memory, or when its engine crashes.",
                 fixed = TRUE)

    ## A row keeps tune's note of it within condition_summary()'s 300
    ## characters, which cuts a longer text: either way it is kept whole
    for (msg in list(rose, flat)) {
      kept <- condition_summary(msg)
      expect_lte(nchar(kept), 300L)
      expect_false(endsWith(kept, "..."))
      expect_true(endsWith(kept, "`control_horizons(isolate = FALSE)` starts no process for it."))
    }

    ## The deaths recorded here for a Bayesian search, taken so none is left
    take_process_deaths()

  })

  it("ends its process when it is stopped before the value is back", {

    skip_on_cran()
    ### tools::pskill() sends no signal 0 on Windows, so it cannot ask
    skip_on_os("windows")

    pid_file <- withr::local_tempfile()

    stopped <- tryCatch({
      setTimeLimit(elapsed = 3, transient = TRUE)
      run_isolated(quote({ writeLines(as.character(Sys.getpid()), pid_file); Sys.sleep(60) }),
                   list(pid_file = pid_file), what = "a test")
    }, error = function(e) e)
    setTimeLimit(elapsed = Inf)

    expect_s3_class(stopped, "error")
    expect_true(file.exists(pid_file))
    expect_true(processes_end(as.integer(readLines(pid_file)), seconds = 2))

  })

})

describe("resume_hint()", {

  it("names the checkpoints when there is an output_dir, and the results field whenever it holds rows", {

    some <- bind_slices(list(failed_slice("cfg_001", "SOC", "boom", slot = "evaluation")), "evaluation")
    none <- bind_slices(list(), "evaluation")

    expect_named(resume_hint(some, "out"), c("i", "i"))
    expect_match(resume_hint(some, "out")[1], "checkpointed in", fixed = TRUE)
    expect_match(resume_hint(some, "out")[2], "results", fixed = TRUE)
    expect_named(resume_hint(none, "out"), "i")
    expect_match(resume_hint(some, NULL), "results", fixed = TRUE)
    expect_null(resume_hint(none, NULL))
    expect_null(resume_hint(NULL, NULL))

  })

  it("counts the units in either verb's tables by their results table", {

    members <- function(ids) bind_slices(lapply(ids, function(id) mock_member(id)$slice), "models")
    configs <- function(ids) bind_slices(lapply(ids, failed_slice, outcome = "SOC", message = "boom",
                                                slot = "evaluation"), "evaluation")

    expect_identical(n_finished(members(c("cfg_001", "cfg_002"))), 2L)
    expect_identical(n_finished(configs(c("cfg_001", "cfg_002", "cfg_003"))), 3L)
    expect_identical(n_finished(members(character(0))), 0L)
    expect_identical(n_finished(NULL), 0L)

    expect_match(resume_hint(members("cfg_001"), NULL), "results", fixed = TRUE)
    expect_null(resume_hint(members(character(0)), NULL))

  })

  it("says what the verb finished so far is in the results field, naming the verb the stop is raised for, and only when something finished, in the fold-entry and output-write stops too", {

    flat  <- function(e) gsub("\\s+", " ", conditionMessage(e))
    said  <- function(verb) paste0("What `", verb, "()` finished so far is in this error's results field.")
    some  <- bind_slices(list(mock_member("cfg_001", status = "failed")$slice), "models")
    none  <- bind_slices(list(), "models")

    ## resume_hint()'s lines are interpolated where the stop is raised, so
    ## the verb is the one that stops
    stop_for <- function(verb) {
      tryCatch(abort_horizons(c("Stopped.", resume_hint(some, NULL)), kind = "run"), horizons_error = flat)
    }

    expect_match(stop_for("fit"), said("fit"), fixed = TRUE)
    expect_match(stop_for("evaluate"), said("evaluate"), fixed = TRUE)

    ## The same sentence, by the same rule, in the other stops that carry the
    ## results so far
    unread <- function(results) {
      tryCatch(abort_fold_entry_unread("out/fold-1.rds", "truncated", results, verb = "fit"), horizons_error = flat)
    }
    expect_match(unread(some), said("fit"), fixed = TRUE)
    expect_no_match(unread(none), "finished so far", fixed = TRUE)
    expect_match(unread(none), "truncated", fixed = TRUE)

    finished  <- bind_slices(list(failed_slice("cfg_001", "SOC", "Grid search failed: boom", slot = "evaluation")), "evaluation")
    unwritten <- function(results) {
      tryCatch(abort_output_write("out/checkpoints", "read-only", results), horizons_error = flat)
    }
    expect_match(unwritten(finished), said("evaluate"), fixed = TRUE)
    expect_no_match(unwritten(bind_slices(list(), "evaluation")), "finished so far", fixed = TRUE)
    expect_match(unwritten(bind_slices(list(), "evaluation")), "read-only", fixed = TRUE)

  })

})

describe("pass_finish_order()", {

  it("puts the units that did not fail first, each group in the order collected", {

    expect_identical(pass_finish_order(c(TRUE, FALSE, TRUE, FALSE, FALSE)), c(2L, 4L, 5L, 1L, 3L))
    expect_identical(pass_finish_order(c(FALSE, FALSE)), c(1L, 2L))
    expect_identical(pass_finish_order(logical(0)), integer(0))

  })

})

describe("abort_no_daemons()", {

  it("says what evaluate() and fit() spend a daemon's tasks on: the door's check and each isolated search", {

    for (verb in c("evaluate", "fit")) {

      err <- expect_error(abort_no_daemons(NULL, verb = verb), class = "horizons_error_no_daemons")
      msg <- gsub("\\s+", " ", conditionMessage(err))
      expect_match(msg, paste0("`", verb, "()` spends one task on each daemon checking it before the run, ",
                               "and, when tune's folds run on the daemons, two more for each Bayesian search of a model ",
                               "whose fits are isolated, one before the search and one after."),
                   fixed = TRUE, info = verb)

    }

    ## ensemble() checks no daemon at its door
    err <- expect_error(abort_no_daemons(NULL, verb = "ensemble"), class = "horizons_error_no_daemons")
    expect_no_match(conditionMessage(err), "spends one task", fixed = TRUE)

  })

})

## =========================================================================
## Thread pinning
## =========================================================================

## RhpcBLASctl looks uninstalled to the caller's frame; every other package
## resolves as usual
without_rhpcblasctl <- function(env = parent.frame()) {

  real <- base::requireNamespace
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) {
      !identical(package, "RhpcBLASctl") && real(package, ...)
    },
    .package = "base", .env = env
  )

}

describe("pin_threads()", {

  it("pins each engine thread option the model table declares, and restores them", {

    ## A second engine's option, so a pin that names ranger's alone fails
    local_model_specs(list(xgboost = list(threads = list(option = "horizons.test.threads"))))
    withr::local_options(ranger.num.threads = 7L, horizons.test.threads = NULL)

    unpin <- pin_threads()

    expect_identical(getOption("ranger.num.threads"), 1L)
    expect_identical(getOption("horizons.test.threads"), 1L)

    unpin()

    expect_identical(getOption("ranger.num.threads"), 7L)
    expect_null(getOption("horizons.test.threads"))

  })

  it("pins BLAS, OpenMP and data.table to one thread and restores each", {

    skip_if_not_installed("RhpcBLASctl")
    skip_if_not_installed("data.table")

    ## Each count is raised to 2 first: a session started with the thread
    ## variables at 1 would pass before the pin ran. data.table caps at
    ## OMP_NUM_THREADS and at OpenMP's count, so both go first.
    withr::local_envvar(OMP_NUM_THREADS = NA)

    counts <- function() {
      c(blas = RhpcBLASctl::blas_get_num_procs(),
        omp  = RhpcBLASctl::omp_get_max_threads(),
        dt   = data.table::getDTthreads())
    }

    old <- counts()
    withr::defer({
      RhpcBLASctl::blas_set_num_threads(old[["blas"]])
      RhpcBLASctl::omp_set_num_threads(old[["omp"]])
      data.table::setDTthreads(old[["dt"]])
    })

    RhpcBLASctl::blas_set_num_threads(2L)
    RhpcBLASctl::omp_set_num_threads(2L)
    data.table::setDTthreads(2L)

    ## A reference BLAS ignores the call, so only the counts that moved are
    ## checked
    raised <- counts() == 2
    skip_if_not(any(raised), "no thread count here can be raised")

    ## What the pin asks the BLAS for, which a BLAS reads its own way
    asked     <- integer(0)
    real_blas <- RhpcBLASctl::blas_set_num_threads
    local_mocked_bindings(blas_set_num_threads = function(n) {
      asked <<- c(asked, n)
      real_blas(n)
    }, .package = "RhpcBLASctl")

    unpin <- pin_threads()
    expect_identical(asked[1], 1L)
    expect_equal(counts()[raised], c(blas = 1, omp = 1, dt = 1)[raised])

    unpin()
    expect_equal(counts()[raised], c(blas = 2, omp = 2, dt = 2)[raised])

  })

  it("without RhpcBLASctl, pins quietly: the environment variables are the user's to set", {

    withr::local_envvar(OPENBLAS_NUM_THREADS = NA, OMP_NUM_THREADS = NA)
    without_rhpcblasctl()

    expect_no_message(unpin <- pin_threads())
    unpin()

  })

  it("without RhpcBLASctl, still pins data.table and restores it", {

    skip_if_not_installed("data.table")

    withr::local_envvar(OPENBLAS_NUM_THREADS = NA, OMP_NUM_THREADS = NA)

    old_dt <- data.table::getDTthreads()
    withr::defer(data.table::setDTthreads(old_dt))

    ## data.table caps at OpenMP's count, so that goes up first
    if (requireNamespace("RhpcBLASctl", quietly = TRUE)) {
      old_omp <- RhpcBLASctl::omp_get_max_threads()
      withr::defer(RhpcBLASctl::omp_set_num_threads(old_omp))
      RhpcBLASctl::omp_set_num_threads(2L)
    }

    data.table::setDTthreads(2L)
    skip_if_not(data.table::getDTthreads() == 2L, "data.table's threads cannot be raised here")

    without_rhpcblasctl()

    suppressMessages(unpin <- pin_threads())
    expect_identical(data.table::getDTthreads(), 1L)

    unpin()
    expect_identical(data.table::getDTthreads(), 2L)

  })

})
