## ---------------------------------------------------------------------------
## Tests: what the package returns and ships keeps no captured frame
## ---------------------------------------------------------------------------
## A closure, formula, quosure, recipe selector or model argument keeps the
## frame it was made in alive, and a stored object or a daemon's task then
## carries that frame's data (helper-frames.R). This file walks, in a fresh
## process on an installed build:
##
## - what every function in the namespace returns, on every call, when it is
##   a carrier (a function, formula, quosure, recipe, workflow, model spec,
##   fitted model or metric set) or a list holding one, as an element or in a
##   list column (the builders pass), through one run of configure(),
##   evaluate(), fit(), ensemble() and predict(), and a cold-start fit() with
##   a Bayesian stage. The functions traced are the namespace's at run time,
##   so a function added later is checked with no edit here.
## - every object those verbs return.
## - every argument handed to mirai::mirai() (its `...` and `.args`),
##   mirai::everywhere() and tune's four entry points (the workflow, and the
##   metrics, control, parameters and the rest), on two daemons, on the
##   configurations axis and the resamples axis (the payloads pass).
##
## What it does not see: a function the run never calls, which the floors
## below bound from beneath, and so the verbs it does not run
## (select_training(), validate(), average(), and the fits an isolated
## engine runs in a process of its own); a carrier deeper than a list column
## in what a function returns, until it reaches a returned object or a
## payload; mirai::mirai()'s `.expr`, the code a task runs; and the payload
## file the configurations axis writes for its workers, which a task is
## handed as a path.
##
## It runs in a process of its own because it traces every function in the
## namespace, and on an installed build because its daemons load the
## package from the library. Under covr it is skipped: covr's
## instrumentation changes every function the walk reads, and its daemons
## would load the package from covr's temporary library.

## The two passes, in a fresh process. `helpers` are the paths of
## helper-frames.R and helper-fixtures.R, which the process sources.
frame_walk_child <- function(helpers) {

  suppressPackageStartupMessages(library(horizons))
  options(horizons.verbose = FALSE)
  for (h in helpers) sys.source(h, envir = globalenv())

  ns   <- asNamespace("horizons")
  head_names <- function() {
    vapply(sys.calls(), function(cl) {
      h <- cl[[1]]
      if (is.symbol(h)) as.character(h) else if (is.call(h) && length(h) == 3) as.character(h[[3]]) else ""
    }, character(1))
  }

  ## 280 simulated spectra at 10 cm-1, 260 modelled and 20 to predict: every
  ## table bound from the training rows has 100 rows or more (208 training,
  ## 166 fit, 110 in a fit fold's analysis part), and the data is over the
  ## half megabyte the walk reports
  sim  <- withr::with_seed(42L, make_peak_spectra(280))
  rows <- seq_len(260)
  pool <- spectra(sim$spectra[rows, ], id_col = "sample_id") |>
    standardize(resample = 10) |>
    add_response(source = sim$response[rows, ], variable = "SOC")
  new  <- standardize(spectra(sim$spectra[-rows, ], id_col = "sample_id"), resample = 10)

  ## -------------------------------------------------------------------------
  ## The builders pass
  ## -------------------------------------------------------------------------
  ## Each return is reported unless its frame is one of three made and
  ## dropped where they are used, each for a reason:
  ## - fold_entry_reader() returns a reader whose promises are the fold
  ##   entries of the unit that made it; it is called and removed inside that
  ##   unit, and never stored or shipped.
  ## - add_response_step(), called by fold_response(), returns a recipe that
  ##   fold_response() preps and drops at once.
  ## - a step added while build_recipe() is building holds the frame until
  ##   build_recipe() strips its selectors at its end, which its own return
  ##   is checked for.
  ## Whatever such a return could carry into a stored object or a daemon's
  ## task is what the object walk and the payloads pass check.

  builders <- new.env()

  record_return <- function(fname) {
    val <- returnValue(default = NULL)
    if (is.null(val) || !holds_frame_carrier(val)) return(invisible())
    found <- reported_frames(val)
    heads <- head_names()
    why   <- if (length(found) == 0) {
      "clean"
    } else if (fname == "fold_entry_reader") {
      "fold_entry_reader"
    } else if (fname == "add_response_step" && "fold_response" %in% heads) {
      "fold_response"
    } else if (sum(heads == "build_recipe") > (fname == "build_recipe")) {
      "building"
    } else {
      "reported"
    }
    entry <- builders[[fname]]
    if (is.null(entry)) entry <- list(calls = 0L, why = character(0), example = NA_character_)
    entry$calls <- entry$calls + 1L
    entry$why   <- c(entry$why, why)
    if (why == "reported" && is.na(entry$example)) {
      entry$example <- paste0(class(val)[1], ": ", describe_frame(found[[1]]))
    }
    builders[[fname]] <- entry
    invisible()
  }

  fns <- Filter(function(nm) { f <- get(nm, envir = ns); is.function(f) && !is.primitive(f) },
                ls(ns, all.names = TRUE))
  fns <- setdiff(fns, c(".onLoad", ".onAttach", ".onUnload"))

  traced <- 0L
  for (nm in fns) {
    traced <- traced + isTRUE(tryCatch({
      suppressMessages(trace(nm, exit = bquote(.(record_return)(.(nm))), where = ns, print = FALSE))
      TRUE
    }, error = function(e) FALSE))
  }

  sequential <- control_horizons(allow_par = FALSE, isolate = FALSE)
  t0 <- proc.time()[["elapsed"]]

  ## The run's warnings, each once, are returned rather than raised here
  warned <- character(0)
  collect_warnings <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      warned <<- union(warned, paste0(class(w)[1], ": ", conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  }

  objects <- collect_warnings({
    configured <- configure(pool, outcome = "SOC", models = c("plsr", "rf"), preprocessing = "snv_deriv1",
                            feature_selection = c("none", "correlation", "pca"),
                            transformations = c("none", "log"), cv_folds = 3L, grid_size = 3L,
                            bayesian_iter = 0L)
    evaluated <- evaluate(configured, seed = 307L, control = sequential)
    fitted    <- fit(evaluated, n_best = 3L, compute_uq = TRUE, control = sequential)
    ensembled <- ensemble(fitted, control = control_horizons(allow_par = FALSE))

    ## A cold start of one forest with one Bayesian iteration, so the
    ## search's builders run without a search on every configuration
    cold <- configure(pool, outcome = "SOC", models = "rf", preprocessing = "snv_deriv1",
                      cv_folds = 3L, grid_size = 3L, bayesian_iter = 1L)

    list(configured         = configured,
         evaluated          = evaluated,
         fitted             = fitted,
         ensembled          = ensembled,
         predicted          = predict(fitted, new),
         ensemble_predicted = predict(ensembled, new),
         cold_fit           = fit(cold, compute_uq = FALSE, compute_ad = FALSE, seed = 307L,
                                  control = sequential))
  })

  for (nm in fns) try(suppressMessages(untrace(nm, where = ns)), silent = TRUE)
  builders_secs <- proc.time()[["elapsed"]] - t0

  object_walks   <- lapply(objects, walk_frames)
  object_reports <- lapply(object_walks, function(found) {
    vapply(Filter(frame_reported, found), describe_frame, character(1))
  })
  object_frames  <- vapply(object_walks, length, integer(1))
  object_nodes   <- vapply(object_walks, function(found) attr(found, "nodes"), integer(1))

  builder_table <- do.call(rbind, lapply(sort(ls(builders)), function(fname) {
    e <- builders[[fname]]
    data.frame(fn = fname, calls = e$calls,
               reported = sum(e$why == "reported"),
               fold_entry_reader = sum(e$why == "fold_entry_reader"),
               fold_response = sum(e$why == "fold_response"),
               building = sum(e$why == "building"),
               example = e$example, stringsAsFactors = FALSE)
  }))

  ## -------------------------------------------------------------------------
  ## The payloads pass
  ## -------------------------------------------------------------------------

  payloads <- new.env()
  axis     <- NA_character_

  record_payload <- function(site, args) {
    heads  <- head_names()
    hits   <- heads[heads %in% fns]
    caller <- if (length(hits)) hits[length(hits)] else "?"
    key    <- paste(axis, site, caller, sep = " | ")
    found  <- reported_frames(args)
    entry  <- payloads[[key]]
    if (is.null(entry)) {
      entry <- list(axis = axis, site = site, caller = caller, n = 0L, reported = 0L, example = NA_character_)
    }
    entry$n        <- entry$n + 1L
    entry$reported <- entry$reported + (length(found) > 0)
    if (length(found) && is.na(entry$example)) entry$example <- describe_frame(found[[1]])
    payloads[[key]] <- entry
    invisible()
  }

  suppressMessages({
    trace("mirai", where = asNamespace("mirai"), print = FALSE,
          tracer = bquote(.(record_payload)("mirai::mirai()",
                                            c(list(...), if (exists(".args", inherits = FALSE)) list(.args = .args)))))
    trace("everywhere", where = asNamespace("mirai"), print = FALSE,
          tracer = bquote(.(record_payload)("mirai::everywhere()",
                                            c(list(...), if (exists(".args", inherits = FALSE)) list(.args = .args)))))
    for (g in c("tune_grid", "tune_bayes", "fit_resamples", "last_fit")) {
      trace(g, where = asNamespace("tune"), print = FALSE,
            tracer = bquote(.(record_payload)(.(paste0("tune::", g, "()")), c(list(object = object), list(...)))))
    }
  })

  mirai::daemons(2L, autoexit = NA)
  deadline <- Sys.time() + 60
  while (ns$connected_daemons() < 2L && Sys.time() < deadline) Sys.sleep(0.05)
  t0 <- proc.time()[["elapsed"]]

  ## Four configurations. On the configurations axis tune runs on the
  ## daemons, where nothing is traced, and the payload is the task mirai()
  ## ships, so the Bayesian search runs on the resamples axis only, where
  ## tune_bayes() is called in the session
  collect_warnings({
    for (axis in c("configs", "resamples")) {
      grid <- configure(pool, outcome = "SOC", models = c("plsr", "rf"), preprocessing = "snv_deriv1",
                        feature_selection = c("none", "correlation"), cv_folds = 3L, grid_size = 3L,
                        bayesian_iter = if (axis == "resamples") 1L else 0L)
      evaluated <- evaluate(grid, seed = 307L,
                            control = control_horizons(allow_par = TRUE, workers_per_config = if (axis == "configs") 1L else 2L,
                                                       output_dir = file.path(tempdir(), paste0("walk-", axis))))
      fitted    <- fit(evaluated, n_best = 2L, compute_uq = TRUE,
                       control = control_horizons(allow_par = TRUE, workers_per_config = if (axis == "configs") 1L else 2L))
      ensemble(fitted, control = control_horizons(allow_par = TRUE))
    }
  })

  payloads_secs <- proc.time()[["elapsed"]] - t0
  mirai::daemons(0L)

  payload_table <- do.call(rbind, lapply(sort(ls(payloads)), function(key) {
    as.data.frame(payloads[[key]], stringsAsFactors = FALSE)
  }))

  list(n_functions = length(fns), traced = traced, builders = builder_table, objects = object_reports,
       object_frames = object_frames, object_nodes = object_nodes, payloads = payload_table, warnings = warned,
       seconds = c(builders = builders_secs, payloads = payloads_secs))

}

build_frame_walk <- function() {
  callr::r(frame_walk_child,
           args    = list(helpers = c(testthat::test_path("helper-frames.R"),
                                      testthat::test_path("helper-fixtures.R"))),
           timeout = 900)
}

frame_walk <- function() memo_fixture("frame_walk", build_frame_walk)

## The fewest nodes the walk visits in each returned object, about half the
## count when this was written (469, 843, 26546, 27978, 8, 6 and 9192), so a
## walk that passes over an object fails
OBJECT_NODE_FLOORS <- c(configured = 200, evaluated = 400, fitted = 13000, ensembled = 14000,
                        predicted = 4, ensemble_predicted = 3, cold_fit = 4500)

skip_unless_walk_runs <- function() {
  skip_unless_slow_tier()
  skip_if_dev_package()
  skip_if_not_installed("callr")
  testthat::skip_if(identical(Sys.getenv("R_COVR"), "true"),
                    "covr instruments every function the walk reads")
}

describe("the frame walk", {

  it("traces every function in the namespace, and sees the builders and payload sites the checks rest on", {

    skip_unless_walk_runs()
    walk <- frame_walk()

    expect_gt(walk$traced, 600)
    expect_gt(walk$traced, 0.95 * walk$n_functions)

    seen <- walk$builders$fn[walk$builders$calls > 0]
    for (fn in c("build_recipe", "fold_workflow", "define_model_spec", "tuning_metric_set",
                 "meta_learner_spec", "seed_engine")) {
      expect_true(fn %in% seen, label = fn)
    }

    payloads <- walk$payloads
    expect_true(any(payloads$axis == "configs" & payloads$site == "mirai::mirai()"))
    for (site in c("tune::tune_grid()", "tune::fit_resamples()", "tune::last_fit()", "tune::tune_bayes()")) {
      expect_true(any(payloads$axis == "resamples" & payloads$site == site), label = site)
    }

    ## The run's warnings were collected, not raised in the walk: shown here,
    ## so a new one is seen (the run raised none when this was written)
    for (warned in walk$warnings) warning(warned, call. = FALSE)

  })

  it("finds no captured frame in any object the verbs return", {

    skip_unless_walk_runs()
    walk <- frame_walk()

    expect_setequal(names(walk$objects), c("configured", "evaluated", "fitted", "ensembled",
                                           "predicted", "ensemble_predicted", "cold_fit"))
    for (name in names(walk$objects)) {
      expect_identical(walk$objects[[name]], character(0), label = name)
    }

    ## The walk went through each object, whose cut would be reported above,
    ## and through the frames it holds: the ensemble's meta-learner keeps two
    expect_true(all(walk$object_nodes >= OBJECT_NODE_FLOORS[names(walk$object_nodes)]))
    expect_gt(walk$object_frames[["ensembled"]], 0)

  })

  it("finds no captured frame in any return of a function in the namespace, but the three made and dropped where they are used", {

    skip_unless_walk_runs()
    walk     <- frame_walk()
    builders <- walk$builders

    bad <- builders[builders$reported > 0, ]
    expect(nrow(bad) == 0,
           paste0("Returns that keep a frame:\n",
                  paste0("  ", bad$fn, " (", bad$reported, " of ", bad$calls, " calls): ", bad$example,
                         collapse = "\n")))

    ## Each exception is still needed, so the list stays the list of what
    ## the run makes
    expect_gt(sum(builders$fold_entry_reader[builders$fn == "fold_entry_reader"]), 0)
    expect_gt(sum(builders$fold_response[builders$fn == "add_response_step"]), 0)
    expect_gt(sum(builders$building), 0)

  })

  it("finds no captured frame in anything shipped to a daemon or handed to tune, on either axis", {

    skip_unless_walk_runs()
    walk     <- frame_walk()
    payloads <- walk$payloads

    expect_setequal(unique(payloads$axis), c("configs", "resamples"))

    bad <- payloads[payloads$reported > 0, ]
    expect(nrow(bad) == 0,
           paste0("Payloads that keep a frame:\n",
                  paste0("  ", bad$axis, ": ", bad$site, " from ", bad$caller, " (", bad$reported, " of ", bad$n, "): ",
                         bad$example, collapse = "\n")))

  })

})
