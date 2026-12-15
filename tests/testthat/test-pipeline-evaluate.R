## ---------------------------------------------------------------------------
## Tests: evaluate()
## ---------------------------------------------------------------------------
## make_eval_object() is defined in helper-fixtures.R

## =========================================================================
## Shared fixtures (helper-memo.R)
## =========================================================================
## Built on first use and shared by every test in this file that needs them.

## EV60: a finished evaluate() with no output_dir, at n = 60 and two configs.
build_ev60 <- function() {

  obj <- make_eval_object(n = 60, n_configs = 2)
  suppressWarnings(evaluate(obj, seed = 42L))

}

ev60 <- function() memo_fixture("ev60", build_ev60)

## A slice for a mocked evaluate_single_config(), in the shape the runner
## returns: the status, the twelve readings (each cross-validated value the
## test value plus 0.25), one chosen candidate with one parameter, the
## warnings as notes and the runtime; a failed configuration with its error.
## `template` is a configuration's results row, for the outcome's name.
mock_eval_row <- function(template, config_id, status, rpd = 1.5,
                          warnings = NULL, error = NA_character_,
                          runtime = 1.25) {

  outcome <- template$outcome[1]
  notes   <- tibble::tibble(config_id = config_id, outcome = outcome, type = rep("warning", length(warnings)),
                            class = NA_character_, note = as.character(warnings), n = 1L,
                            trace = rep(list(NULL), length(warnings)))

  if (status == "failed") {
    return(failed_slice(config_id, outcome, error, notes = notes, runtime_secs = runtime, slot = "evaluation"))
  }

  metrics <- c(rmse = 0.5, rrmse = 20, rsq_trad = 0.6, ccc = 0.7, rpd = rpd, mae = 0.4)
  cv      <- tibble::tibble(.metric = names(metrics), .estimate = unname(metrics) + 0.25, std_err = 0.05)

  candidates <- list(
    candidates = tibble::tibble(config_id = config_id, outcome = outcome, candidate = 1L, iter = 0L,
                                group = NA_character_, .metric = cv$.metric, mean = cv$.estimate,
                                std_err = cv$std_err, n = 3L, chosen = TRUE),
    params     = tibble::tibble(config_id = config_id, outcome = outcome, candidate = 1L, parameter = "mtry",
                                value = 2, chosen = TRUE)
  )

  new_slice(config_id, outcome, status, cv, hand_scores(metrics), hand_scores(metrics),
            candidates, list(below_prune_threshold = NA, bayes_iter = NA_integer_, bayes_stop = NA_character_),
            notes = notes, runtime_secs = runtime, slot = "evaluation")

}

## A checkpoint file with its configuration's cross-validated value of a
## metric set to `value`, as a file edited by hand
with_file_cv <- function(file, metric, value) {

  file$slice <- set_cv_value(file$slice, metric, value)
  file

}

## A configuration's cross-validated value of a metric in a checkpoint file
file_cv <- function(file, metric) metric_of(file$slice, metric, "cv")

## Checkpoint templates. Most checkpoint tests start from the same first run
## into an output_dir and then edit or resume it. That run is built once per
## settings variant as a template directory, and each test gets its own copy
## in `$dir` (deleted when the test ends), so a test that edits checkpoint
## rows cannot reach another. `$value` holds the object the template was run
## on (`obj`) and the first run's result (`first`); a test resumes that
## object from its copy.
##
##   CK-A  two configs, prune = FALSE
##   CK-B  two configs, prune = TRUE at the default threshold of 1
##   CK-C  as CK-A, on twelve predictors
##   CK-D  as CK-A, on twenty predictors
build_checkpoints <- function(dir, prune = FALSE, n_wn = 10) {

  obj   <- make_eval_object(n_wn = n_wn, n_configs = 2)
  first <- suppressWarnings(evaluate(obj, prune = prune,
                                     prune_threshold = 1,
                                     seed = 42L, control = control_horizons(output_dir = dir)))

  list(obj = obj, first = first)

}

## CK-D's object has no recipe record, and one of its users resumes it with
## an explicit sg_window = 9 and pca_threshold = 0.995. Those are the values
## the recipe runs without a record, so both record the same settings; the
## build checks the files it wrote, so that a change to the defaults fails
## here rather than turning that test's refusals into refusals of something
## else.
build_checkpoints_d <- function(dir) {

  out <- build_checkpoints(dir, n_wn = 20)

  files    <- lapply(list.files(file.path(dir, "checkpoints"), full.names = TRUE),
                     readRDS)
  recorded <- lapply(files, function(f) f$scoring$settings[c("sg_window", "pca_threshold")])

  if (length(files) != 2L ||
      !all(vapply(recorded, identical, logical(1),
                  eval_settings(sg_window = 9L, pca_threshold = 0.995)))) {
    stop("CK-D's checkpoints do not record sg_window = 9, pca_threshold = 0.995.",
         call. = FALSE)
  }

  out

}

## The log's notes on files in the checkpoint store it could not use
## (log_unreadable_checkpoints()). The other notes a run on these fixtures
## writes, rsample's on its small strata, are not under test where this is
## read.
store_notes <- function(log) {
  log[log$type == "note" & grepl("could not be used as", log$message, fixed = TRUE), ]
}

ck_a <- function(.env = parent.frame()) {
  memo_dir("ck_a", build_checkpoints, prune = FALSE, .env = .env)
}

ck_b <- function(.env = parent.frame()) {
  memo_dir("ck_b", build_checkpoints, prune = TRUE, .env = .env)
}

ck_c <- function(.env = parent.frame()) {
  memo_dir("ck_c", build_checkpoints, n_wn = 12, .env = .env)
}

ck_d <- function(.env = parent.frame()) {
  memo_dir("ck_d", build_checkpoints_d, .env = .env)
}

## =========================================================================
## Gate checks
## =========================================================================

describe("evaluate() - gate checks", {

  it("aborts when config$configs is NULL", {

    obj <- make_eval_object()
    obj$config$configs <- NULL

    expect_error(evaluate(obj), "No configurations found", class = "horizons_error_input")

  })

  it("aborts when config$configs has zero rows", {

    obj <- make_eval_object()
    obj$config$configs <- obj$config$configs[0, ]

    expect_error(evaluate(obj), "No configurations found", class = "horizons_error_input")

  })

  it("aborts when outcome column has no non-NA values, naming the remedy", {

    obj <- make_eval_object()
    outcome <- obj$data$role_map$variable[obj$data$role_map$role == "outcome"]
    obj$data$analysis[[outcome]] <- NA_real_

    err <- expect_error(evaluate(obj), "outcome.*NA", class = "horizons_error_input")
    expect_match(conditionMessage(err), "another outcome", fixed = TRUE)
    expect_identical(rlang::call_name(err$call), "evaluate")

  })

  it("refuses a training part without more rows than folds, counting only rows with an observed outcome", {

    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))

    ## Three rows: the split leaves two to train on, under the three folds
    err <- expect_error(evaluate(make_eval_object(n = 3)), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping

    expect_match(msg, "The training part has 2 rows, but 3-fold cross-validation needs more training rows than folds.",
                 fixed = TRUE)
    expect_match(msg, "3 rows have an observed outcome; the test set holds 1.", fixed = TRUE)
    expect_match(msg, "fewer `cv_folds`", fixed = TRUE)

    ## Eight rows, five without an outcome: three can be modeled
    obj <- make_eval_object(n = 8)
    obj$data$analysis$SOC[1:5] <- NA_real_

    expect_error(evaluate(obj), "The training part has 2 rows", fixed = TRUE,
                 class = "horizons_error_input")

  })

  it("refuses one row with an observed outcome by the same rule, before the split is drawn", {

    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))

    ## A split holds one row out, so one row leaves none to train on
    one <- make_eval_object(n = 10)
    one$data$analysis$SOC[-1] <- NA_real_

    err <- expect_error(evaluate(one, seed = 42L), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "The training part has 0 rows, but 3-fold cross-validation needs more training rows than folds.",
                 fixed = TRUE)
    expect_match(msg, "1 row has an observed outcome; the test set holds 1.", fixed = TRUE)
    expect_identical(rlang::call_name(err$call), "evaluate")

  })

  it("runs a small sample, warning once that its folds are small", {

    ## Read the fixture before the runner is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    ## Eight rows, three without an outcome: five modeled, four to train on
    ## in three folds of one or two. Refused under 2 * cv_folds until 0.12.0.
    obj <- make_eval_object(n = 8)
    obj$data$analysis$SOC[1:3] <- NA_real_

    ## (helper-parallel.R's collect_warnings(): this file's own is defined below)
    got <- collect_warnings(evaluate(obj, seed = 42L), "")

    quality <- Filter(function(w) inherits(w, "horizons_warning_quality"), got$warnings)
    expect_length(quality, 1L)
    expect_match(conditionMessage(quality[[1]]), "The smallest cross-validation fold has 1 row to assess",
                 fixed = TRUE)
    expect_identical(sum(got$value$log$topic == "quality"), 1L)
    expect_identical(got$value$evaluation$n_train, 4L)

    ## Folds of ten or more rows are not small
    quiet <- collect_warnings(evaluate(make_eval_object(n = 40), seed = 42L), "")
    expect_false(any(vapply(quiet$warnings, inherits, logical(1), "horizons_warning_quality")))

  })

  it("aborts with invalid metric name", {

    obj <- make_eval_object()

    err <- expect_error(evaluate(obj, metric = "accuracy"), "`metric` must be one of",
                        class = "horizons_error_input")
    expect_match(conditionMessage(err), "\"accuracy\"", fixed = TRUE)

  })

  it("refuses rsq at evaluate()'s and fit()'s door, offering rsq_trad", {

    ## R² is 1 - SSE/SST, rsq_trad; the squared correlation is no metric of
    ## the set
    expect_error(check_rank_metric_arg("rsq"), "rsq_trad", class = "horizons_error_input")
    expect_null(check_rank_metric_arg("rsq_trad"))

  })

  it("refuses a seed, prune or prune_threshold it cannot use, before anything is drawn", {

    local_mocked_bindings(
      draw_eval_split        = function(...) stop("a split was drawn"),
      evaluate_single_config = function(...) stop("a configuration ran")
    )

    obj <- make_eval_object()

    ## NULL is the default: the seed the object records, else the session's
    for (bad in list(1.5, NA, "307", Inf, c(1, 2), .Machine$integer.max + 1)) {
      expect_error(evaluate(obj, seed = bad), "`seed`", fixed = TRUE,
                   class = "horizons_error_input")
    }

    for (bad in list(NA, "yes", c(TRUE, FALSE), NULL)) {
      expect_error(evaluate(obj, prune = bad), "`prune`", fixed = TRUE,
                   class = "horizons_error_input")
    }

    for (bad in list(-1, NA_real_, Inf, "1", c(1, 2), NULL)) {
      expect_error(evaluate(obj, prune_threshold = bad), "`prune_threshold`", fixed = TRUE,
                   class = "horizons_error_input")
    }

  })

  it("refuses, before anything is drawn, configurations whose engine or selection step needs a package that is not installed, naming each", {

    local_mocked_bindings(
      draw_eval_split        = function(...) stop("a split was drawn"),
      evaluate_single_config = function(...) stop("a configuration ran")
    )

    ## Packages that are installed nowhere, for cubist's engine and for the
    ## boruta step
    local_model_specs(list(cubist = list(packages = c("rules", "horizonsFakePkgXYZ123"))))
    steps <- SELECTION_PACKAGES
    steps[["boruta"]] <- "horizonsFakePkgABC456"
    local_mocked_bindings(SELECTION_PACKAGES = steps)

    obj <- make_eval_object(n_configs = 2)
    obj$config$configs$feature_selection[1] <- "boruta"

    err <- expect_error(evaluate(obj), class = "horizons_error_missing_package")

    expect_s3_class(err, "horizons_error_dependency")
    expect_identical(rlang::call_name(err$call), "evaluate")
    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "`evaluate()` needs 2 packages that are not installed.", fixed = TRUE)
    expect_match(msg, "horizonsFakePkgXYZ123, needed for cubist", fixed = TRUE)
    expect_match(msg, "horizonsFakePkgABC456, needed for boruta feature selection", fixed = TRUE)
    expect_match(msg, "or leave out the models or the feature selection that need them in `configure()`",
                 fixed = TRUE)

    ## The configurations with everything installed run as before
    obj$config$configs <- obj$config$configs[obj$config$configs$model == "rf", ]
    obj$config$configs$feature_selection <- "none"
    expect_error(evaluate(obj), "a split was drawn", fixed = TRUE)

  })

  it("refuses, before anything is drawn, a recorded range a configured model's parameter cannot take, once the engines are found", {

    skip_if_not_installed("Cubist")

    local_mocked_bindings(
      draw_eval_split        = function(...) stop("a split was drawn"),
      evaluate_single_config = function(...) stop("a configuration ran")
    )

    ## A range configure() could not type had rules not been installed then,
    ## which the validator, checking shape alone, lets through
    obj <- make_eval_object(n_configs = 2)
    obj$config$tuning$ranges$committees <- c(1.5, 25)
    expect_identical(validate_horizons_data(obj), obj)

    err <- expect_error(evaluate(obj), class = "horizons_error_validation")

    expect_identical(rlang::call_name(err$call), "evaluate")
    expect_match(err$findings, "committees.* is not a range of cubist's .*committees")

    ## An engine that is not installed is refused as missing, not typed
    local_model_specs(list(cubist = list(packages = c("rules", "horizonsFakePkgXYZ123"))))
    expect_error(evaluate(obj), class = "horizons_error_missing_package")

  })

  it("refuses an axis whose names are not wavenumbers at its door, before anything is drawn (#121)", {

    ## Names the door validator cannot read as wavenumbers, so it cannot
    ## check their order either: refused as an invalid object
    local_mocked_bindings(
      draw_eval_split = function(...) stop("a split was drawn"),
      evaluate_single_config = function(...) stop("a configuration ran")
    )

    obj  <- make_eval_object()
    pred <- obj$data$role_map$role == "predictor"
    olds <- obj$data$role_map$variable[pred]
    news <- sub("^wn_", "wn_X", olds)
    names(obj$data$analysis)[match(olds, names(obj$data$analysis))] <- news

    ## The first two bands swapped
    obj$data$role_map$variable[pred] <- news[c(2, 1, 3:length(news))]

    err <- expect_error(evaluate(obj), class = "horizons_error_validation")
    expect_true(any(grepl("do not parse as a wavenumber: wn_X", err$findings, fixed = TRUE)))

  })

  it("refuses a column added after configure() with no role_map entry (#24)", {

    ## validate_horizons_eval() (at return) certifies the evaluation slot,
    ## not the base data contract, so a column landing in $data$analysis
    ## after configure() — by a later parse_ids(), or a direct assignment —
    ## used to reach build_recipe()'s `outcome ~ .` as an unregistered
    ## predictor, undetected. evaluate()'s entry-stage validate_horizons_data()
    ## call closes that gap.

    obj <- make_eval_object()
    obj$data$analysis$stray_column <- seq_len(nrow(obj$data$analysis))

    expect_error(
      evaluate(obj),
      "[Mm]issing from.*role_map"
    )

  })

})

## =========================================================================
## Success path
## =========================================================================

describe("evaluate() - success path", {

  ## The object EV60 evaluates
  obj <- make_eval_object(n = 60, n_configs = 2)

  it("is a horizons_eval holding the six results tables and one scoring record, the default rank metric, and a split that covers every row", {

    result <- ev60()
    ev     <- result$evaluation

    ## The validator gates on horizons_eval alone; the rest of the class is
    ## asserted here
    expect_identical(class(result), c("horizons_eval", "horizons_data", "list"))

    ## Each table with exactly its columns: the stamps a row used to carry
    ## (the scoring schema, the data's fingerprint and the settings) are on
    ## no table
    empty <- empty_tables("evaluation")

    for (name in RESULTS_TABLES) {
      expect_identical(names(ev[[name]]), names(empty[[name]]), label = name)
    }

    stamps <- c("scoring_schema", "data_hash", "data_n_rows", "data_fields", "settings", "prune_threshold")
    expect_false(any(stamps %in% unlist(lapply(ev[RESULTS_TABLES], names))))

    ## The record, once: the scoring schema, the run's settings, and the
    ## training rows' fingerprint
    expect_identical(names(ev$scoring), c("schema", "settings", "data"))
    expect_identical(ev$scoring$schema, SCORING_SCHEMA)
    expect_identical(ev$scoring$settings$metric, "rmse")
    expect_identical(ev$scoring$settings$seed, 42)
    expect_identical(ev$scoring$settings$prune, TRUE)
    expect_identical(ev$scoring$data$data_n_rows, ev$n_train)
    expect_identical(ev$scoring$data$test_n_rows, ev$n_test)
    expect_identical(names(ev$scoring$data),
                     c("data_hash", "data_n_rows", "data_fields", "trimmed_fields", "test_n_rows", "test_fields"))
    ## No trim: the record of no trimmed rows, their ids and outcome values
    expect_named(ev$scoring$data$trimmed_fields, c("ids", "outcome_values"))

    ## RMSE by default, which the help page shows and fit() falls back to
    expect_identical(result$evaluation$metric, "rmse")
    expect_identical(formals(evaluate)$metric, DEFAULT_METRIC)
    expect_identical(DEFAULT_METRIC, "rmse")

    expect_true(result$evaluation$n_train > 0)
    expect_true(result$evaluation$n_test > 0)
    expect_equal(result$evaluation$n_train + result$evaluation$n_test,
                 nrow(obj$data$analysis))

  })

  it("writes exactly the evaluation keys new_horizons_data() declares (#71)", {

    result <- ev60()

    ## The constructor's empty slot is what configure() resets to, so it has
    ## to name what evaluate() actually writes.
    expect_identical(names(result$evaluation), names(new_horizons_data()$evaluation))

  })

  it("records that it screened the configurations (#45)", {

    result <- ev60()

    ## fit()'s cold start writes FALSE; evaluate() ranked, so TRUE.
    expect_true(result$evaluation$screened)

  })

  it("has non-NA metrics for successful configs", {

    result <- ev60()

    success_rows <- result$evaluation$results$status == "success"
    expect_true(any(success_rows))

    ## The metrics two test rows define. ccc is also undefined, and NA, when
    ## a success's test predictions are constant.
    for (m in c("rmse", "rrmse", "rpd", "mae")) {
      expect_false(any(is.na(metric_values(result$evaluation, "test", m)[success_rows])),
                   info = paste("NA found in", m))
    }

  })

  it("refuses to return results that break the results contract", {

    ## Read the fixture before the runner is mocked (helper-memo.R). Nothing
    ## reads the test RMSE before the validator does.
    template <- ev60()$evaluation$results[1, ]

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        slice <- mock_eval_row(template, config_row$config_id, "success")
        slice$metrics <- slice$metrics[!(slice$metrics$set == "test" & slice$metrics$.metric == "rmse"), ]
        slice
      }
    )

    expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L)),
      regexp = "must hold 18 pooled rows for each scored configuration", fixed = TRUE,
      class = "horizons_error_validation"
    )

  })

})

## =========================================================================
## The folds a configuration reads its training rows from (#116)
## =========================================================================

describe("evaluate() - the folds a configuration reads its training rows from (#116)", {

  it("hands each configuration folds cut from the split's training part itself", {

    ## evaluate_single_config() reads its training rows from the folds rather
    ## than copying them out of the split again, so the two must be one frame
    real <- evaluate_single_config
    seen <- NULL

    local_mocked_bindings(evaluate_single_config = function(config_row, split, cv_folds, ...) {
      seen <<- list(split = split, cv_folds = cv_folds)
      real(config_row, split, cv_folds, ...)
    })

    ev <- suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L,
                                    control = control_horizons(verbose = FALSE)))

    expect_identical(ev$evaluation$results$status, "success")
    expect_identical(seen$cv_folds$splits[[1]]$data, rsample::training(seen$split))

  })

})

## =========================================================================
## Metric ranking
## =========================================================================

describe("evaluate() - its control", {

  it("records the control it ran with, defaults filled in", {

    ctrl <- ev60()$evaluation$control

    expect_s3_class(ctrl, "horizons_control")
    expect_identical(names(ctrl), names(resolve_control(NULL, "evaluate")))
    expect_false(ctrl$allow_par)
    expect_identical(ctrl$workers_per_config, 1L)
    expect_true(ctrl$optimize_order)
    expect_identical(ctrl$breaker, BREAKER_FAILURES)

  })

  it("says in the tree which models fit in a process of their own, and with isolation off says so and notes it", {

    ## Read the fixture before the runner is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]
    seen     <- list()

    local_mocked_bindings(evaluate_single_config = function(config_row, ..., isolate) {
      seen[[config_row$config_id]] <<- isolate
      mock_eval_row(template, config_row$config_id, "success")
    })

    run <- function(...) {
      out <- utils::capture.output(ev <- suppressWarnings(evaluate(
        make_eval_object(n = 60, n_configs = 2), seed = 42L,
        control = control_horizons(verbose = TRUE, ...)
      )))
      list(line = grep("Isolated fits:", out, value = TRUE, fixed = TRUE), ev = ev)
    }

    ## The line's wording is isolation_tree_line()'s, pinned in its own test
    ## (test-isolated-engines.R) and the tree's snapshot
    on <- run()
    expect_identical(on$line, paste0("│  ", isolation_tree_line(c("rf", "cubist"), TRUE)))
    expect_false(any(on$ev$log$type == "note" & grepl("isolate = FALSE", on$ev$log$message, fixed = TRUE)))
    expect_true(on$ev$evaluation$control$isolate)
    expect_identical(unlist(seen), c(cfg_001 = TRUE, cfg_002 = TRUE))

    off <- run(isolate = FALSE)
    note <- off$ev$log[off$ev$log$type == "note" & grepl("isolate = FALSE", off$ev$log$message, fixed = TRUE), ]
    expect_identical(off$line, paste0("│  ", isolation_tree_line(c("rf", "cubist"), FALSE)))
    expect_identical(nrow(note), 1L)
    expect_identical(note$ids, list("cubist"))
    expect_false(off$ev$evaluation$control$isolate)
    expect_identical(unlist(seen), c(cfg_001 = FALSE, cfg_002 = FALSE))

  })

  it("refuses a control field it does not use, before anything runs", {

    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))

    expect_error(evaluate(make_eval_object(n = 60, n_configs = 1),
                          control = control_horizons(min_calib_rows = 10L)),
                 "min_calib_rows: fit(), ensemble()", fixed = TRUE, class = "horizons_error_input")

  })

  it("runs sequentially when allow_par = TRUE has no backend, and says so once, on the log too", {

    mirai::daemons(0)

    got <- collect_warnings(
      evaluate(make_eval_object(n = 60, n_configs = 1), prune = FALSE, seed = 42L,
               control = control_horizons(allow_par = TRUE)),
      "mirai daemons are connected"
    )
    ev <- got$value
    w  <- got$warnings[[1]]

    ## The warning rows: rsample's notes on the 60-row draws are not under test
    warned <- ev$log[ev$log$type == "warning", ]

    expect_length(got$warnings, 1L)
    expect_s3_class(w, "horizons_warning_substitution")
    expect_match(conditionMessage(w), "evaluate\\(\\).*0 mirai daemons are connected")
    expect_identical(warned$verb, "evaluate")
    expect_identical(warned$topic, "substitution")
    expect_identical(w$log, warned)
    expect_null(ev$evaluation$layout)

  })

})


describe("evaluate() - metric ranking", {

  it("selects best config by specified metric", {

    skip_unless_slow_tier()

    obj <- make_eval_object(n_configs = 2)
    result <- suppressWarnings(evaluate(obj, metric = "rsq_trad", seed = 42L))

    expect_equal(result$evaluation$metric, "rsq_trad")

    ## Best config is the highest CROSS-VALIDATED rsq_trad among successes
    ## (#50)
    successes <- result$evaluation$results$config_id[result$evaluation$results$status == "success"]
    cv        <- metric_values(result$evaluation, "cv", "rsq_trad")[successes]

    expect_equal(result$evaluation$best_config, names(cv)[which.max(cv)])

  })

  it("records the six cross-validated readings for every scored configuration", {

    ev <- ev60()$evaluation
    ok <- ev$results$config_id[ev$results$status == "success"]
    cv <- ev$metrics[ev$metrics$set == "cv" & ev$metrics$config_id %in% ok, , drop = FALSE]

    expect_identical(nrow(cv), 6L * length(ok))

    ## rmse and rpd are always defined; ccc can be NA when a fold's
    ## predictions are near-constant, and tune's mean carries that NA.
    expect_true(all(is.finite(metric_values(ev, "cv", "rmse")[ok])))
    expect_true(all(is.finite(metric_values(ev, "cv", "rpd")[ok])))

  })

})

## =========================================================================
## rank_configs_by_cv() — the shared ranking rule
## =========================================================================

describe("rank_configs_by_cv()", {

  ## The configurations as the ranking reads them (ranking_frame()), each
  ## with its cross-validated value of the metric
  frame <- function(value) tibble::tibble(config_id = c("a", "b", "c"), status = "success", value = value)

  it("orders best-first by the cross-validated value, in the metric's direction", {

    expect_equal(rank_configs_by_cv(frame(c(1.5, 2.5, 2.0)), "rpd")$config_id,  c("b", "c", "a"))
    expect_equal(rank_configs_by_cv(frame(c(1.2, 0.6, 0.9)), "rmse")$config_id, c("b", "c", "a"))

  })

  it("ranks the cross-validated readings of the tables, never the test-set ones", {

    ## The test set would put a first, the cross-validated values b
    template <- tibble::tibble(outcome = "SOC")
    tables   <- bind_slices(list(mock_eval_row(template, "a", "success", rpd = 3.0),
                                 mock_eval_row(template, "b", "success", rpd = 1.0)), "evaluation")
    m        <- tables$metrics
    m$.estimate[m$set == "cv" & m$.metric == "rpd"] <- c(1.5, 2.5)
    tables$metrics <- m

    expect_identical(rank_configs_by_cv(ranking_frame(tables, "rpd"), "rpd")$config_id, c("b", "a"))

  })

  it("leaves out configurations without a value, silently: the verbs that rank say so", {

    unranked <- frame(c(NA_real_, 2.5, 2.0))

    expect_no_warning(ranked <- rank_configs_by_cv(unranked, "rpd"))
    expect_equal(ranked$config_id, c("b", "c"))

    ## A plain data frame ranks the same
    expect_identical(rank_configs_by_cv(as.data.frame(unranked), "rpd")$config_id, c("b", "c"))

    ## Nothing to rank: no rows, and the caller decides what that means
    expect_no_warning(none <- rank_configs_by_cv(frame(NA_real_), "rpd"))
    expect_identical(nrow(none), 0L)
    expect_named(none, names(unranked))

  })

  it("breaks a tie on config_id in radix order, so a session in any locale names the same winner", {

    ## Radix order puts "B" before "a"; a locale's collation puts "a" first
    tied <- tibble::tibble(config_id = c("cfg_a", "cfg_B"), status = "success", value = 2)

    in_c <- withr::with_collate("C", rank_configs_by_cv(tied, "rpd")$config_id)
    expect_identical(in_c, c("cfg_B", "cfg_a"))

    suppressWarnings(withr::local_collate("en_US.UTF-8"))
    skip_if(identical(sort(tied$config_id), sort(tied$config_id, method = "radix")),
            "no locale here that collates case apart from radix order")

    expect_identical(rank_configs_by_cv(tied, "rpd")$config_id, in_c)

  })

})

## =========================================================================
## All configs fail
## =========================================================================

describe("evaluate() - all configs fail", {

  ## evaluate() aborts before it assigns x$evaluation, so the message's old
  ## hint ("Check evaluation$results") could not be followed. The results now
  ## ride on the condition, so a loop over subsets can recover them (#41).
  it("signals horizons_error_all_configs_failed, carrying the results and naming the errors", {

    obj <- make_eval_object(n_configs = 5)

    ## Every configuration fails as it runs, with four distinct messages; one
    ## carries braces, which must reach the message as text rather than be
    ## read as a cli template. (An unknown model would now be refused at the
    ## door, before any configuration runs.)
    tags <- stats::setNames(c("{wn_600}", "nope_2", "nope_2", "nope_4", "nope_5"),
                            obj$config$configs$config_id)
    local_mocked_bindings(build_recipe = function(config, ...) {
      stop("recipe broke for '", tags[[config$config_id]], "'", call. = FALSE)
    })

    err <- tryCatch(
      suppressWarnings(evaluate(obj)),
      horizons_error_all_configs_failed = function(e) e
    )

    expect_s3_class(err, "horizons_error_all_configs_failed")
    expect_s3_class(err, "horizons_error_run")

    ## The results tables, each configuration's error in its notes
    expect_identical(names(err$results), RESULTS_TABLES)
    expect_identical(err$results$results$config_id, obj$config$configs$config_id)
    expect_true(all(err$results$results$status == "failed"))
    expect_true(all(grepl("recipe broke for", config_errors(err$results)$error_message, fixed = TRUE)))

    ## The first three distinct messages, each with the configs that raised
    ## it; the fourth is counted, not listed.
    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "All configurations failed", fixed = TRUE)
    expect_match(msg, "'{wn_600}'", fixed = TRUE)
    expect_match(msg, "'nope_2'", fixed = TRUE)
    expect_match(msg, "cfg_002, cfg_003", fixed = TRUE)
    expect_match(msg, "'nope_4'", fixed = TRUE)
    expect_no_match(msg, "'nope_5'", fixed = TRUE)
    expect_match(msg, "1 more distinct error message")

    ## How to recover the table after an uncaught abort; nothing here came
    ## from a checkpoint, so no checkpoint note.
    expect_match(msg, "rlang::last_error()$results", fixed = TRUE)
    expect_no_match(msg, "loaded from checkpoints", fixed = TRUE)

  })

  it("names three of the configurations loaded from checkpoints and counts the rest", {

    ids     <- sprintf("cfg_%03d", 1:5)
    results <- bind_slices(lapply(ids, failed_slice, outcome = "SOC", message = "mocked", slot = "evaluation"), "evaluation")

    err <- expect_error(
      abort_all_configs_failed(results, checkpoint_ids = ids,
                               output_dir = "runs/soc"),
      class = "horizons_error_all_configs_failed"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "5 configurations were loaded from checkpoints in runs/soc rather than run (cfg_001, cfg_002, cfg_003 and 2 more).",
                 fixed = TRUE)
    expect_match(msg, "To re-run them, delete their files, checkpoints/<config_id>.rds.", fixed = TRUE)

  })

})

## =========================================================================
## NA outcome handling
## =========================================================================

describe("evaluate() - NA outcome rows", {

  it("modelling_rows(), the rule fit() shares, drops and counts NA outcomes (#67)", {

    df <- tibble::tibble(sample_id = c("A", "B", "C", "D"),
                         y         = c(1, NA, 3, NA))

    kept <- modelling_rows(df, "y")

    expect_identical(kept$data$sample_id, c("A", "C"))
    expect_identical(kept$n_dropped, 2L)

    ## Nothing to drop: the table comes back untouched
    complete <- df[c(1, 3), ]
    expect_identical(modelling_rows(complete, "y")$data, complete)
    expect_identical(modelling_rows(complete, "y")$n_dropped, 0L)

    expect_error(modelling_rows(df[c(2, 4), ], "y"),
                 class = "horizons_error_input")

  })

  it("modelling_rows() leaves out the rows a step flagged, counted apart from the NA outcomes", {

    df <- tibble::tibble(sample_id = c("A", "B", "C", "D"),
                         y         = c(1, NA, 3, 4),
                         .flag     = c(NA, NA, "standardize", NA))

    kept <- modelling_rows(df, "y")

    expect_identical(kept$data$sample_id, c("A", "D"))
    expect_identical(kept$n_dropped, 1L)
    expect_identical(kept$n_flagged, 1L)

    ## No row left once the flagged and the unobserved are out
    expect_error(modelling_rows(df[2:3, ], "y"), "Every row with an outcome is flagged",
                 class = "horizons_error_input")

  })

  it("modelling_rows() refuses a table with no rows as having none, not as all NA or all flagged", {

    df <- tibble::tibble(sample_id = character(0), y = numeric(0), .flag = character(0))

    err <- expect_error(modelling_rows(df, "y"), "The data has no rows.", fixed = TRUE,
                        class = "horizons_error_input")

    expect_no_match(conditionMessage(err), "NA", fixed = TRUE)
    expect_no_match(conditionMessage(err), "flagged", fixed = TRUE)

  })

  it("names an outcome column the analysis table lacks, rather than calling it all NA", {

    ## evaluate()'s own modelling_rows() check has a dedicated "no such
    ## column" message for exactly this case, distinct from "all NA" — but
    ## the entry-stage validate_horizons_data() call (#24) now certifies the
    ## base data contract first, and a role_map row with no matching analysis
    ## column is a structural defect that check catches before
    ## modelling_rows() ever runs. Either way the message names SOC
    ## and never claims the values are all NA.

    obj <- make_eval_object()
    obj$data$analysis$SOC <- NULL

    err <- expect_error(evaluate(obj),
                        class = "horizons_error_validation")

    expect_match(conditionMessage(err), "SOC", fixed = TRUE)
    expect_match(conditionMessage(err), "missing from", fixed = TRUE)
    expect_no_match(conditionMessage(err), "All outcome values are NA", fixed = TRUE)

  })

  ## A configured object with no outcome role is refused at the door
  ## (config_findings(), test-class-core.R), so modelling_rows() is
  ## only reached with an outcome column the table holds.

})

## =========================================================================
## draw_eval_split(): the one split draw evaluate() and fit() share (#45)
## =========================================================================
## fit() cold-starts a configured object with one configuration by drawing
## the split itself, so the draw moved out of evaluate() into a helper both
## verbs call. It has to give the split evaluate() drew before the move.

describe("check_fold_rows() and log_small_folds()", {

  it("refuses as many training rows as folds or fewer, and no more", {

    ## rsample refuses as many folds as rows
    expect_error(rsample::vfold_cv(data.frame(x = 1:3), v = 3))

    expect_no_error(check_fold_rows(4L, 3L, n_modelled = 5L, n_test = 1L))
    expect_error(check_fold_rows(3L, 3L, n_modelled = 4L, n_test = 1L),
                 "The training part has 3 rows, but 3-fold cross-validation needs more training rows than folds.",
                 fixed = TRUE, class = "horizons_error_input")

  })

  it("warns when the smallest fold has fewer than SMALL_FOLD_ROWS rows to assess, and only then", {

    folds_of <- function(n) rsample::vfold_cv(data.frame(x = seq_len(n)), v = 3)

    at <- log_open("evaluate")
    expect_identical(log_small_folds(at, folds_of(3L * SMALL_FOLD_ROWS)), SMALL_FOLD_ROWS)
    expect_identical(nrow(log_close(at)), 0L)

    under <- log_open("evaluate")
    log_small_folds(under, folds_of(3L * (SMALL_FOLD_ROWS - 1L)))
    log <- log_close(under)
    expect_identical(log$topic, "quality")
    expect_match(log$message, paste0("The smallest cross-validation fold has ", SMALL_FOLD_ROWS - 1L, " rows"),
                 fixed = TRUE)

  })

})

describe("draw_eval_split()", {

  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$data$analysis$SOC[c(3, 17, 41)] <- NA_real_

  ## The draw written out: the rows with an observed outcome, then, in the
  ## unit evaluate/split, a stratified split, falling back to an unstratified
  ## one.
  draw_before <- function(analysis, seed) {

    modelled <- modelling_rows(analysis, "SOC")$data

    with_unit_seed(seed, "evaluate/split", tryCatch(
      rsample::initial_split(modelled, prop = SPLIT_PROP, strata = dplyr::all_of("SOC")),
      error = function(e) rsample::initial_split(modelled, prop = SPLIT_PROP)
    ))

  }

  it("draws the split in the unit evaluate/split, leaving the caller's stream as found", {

    withr::local_seed(11)
    stream <- .Random.seed

    for (seed in c(1L, 42L, 307L)) {

      drawn  <- suppressWarnings(draw_eval_split(obj$data$analysis, "SOC", seed, obj$config$tuning$cv_folds))
      before <- suppressWarnings(draw_before(obj$data$analysis, seed))

      expect_identical(drawn$split$in_id, before$in_id, info = paste("seed", seed))
      expect_identical(drawn$split$data, before$data, info = paste("seed", seed))
      expect_true(drawn$stratified)
      expect_identical(drawn$n_dropped, 3L)

    }

    expect_identical(.Random.seed, stream)

  })

  it("falls back to an unstratified split where evaluate() did", {

    real_initial_split <- rsample::initial_split

    local_mocked_bindings(
      initial_split = function(data, prop = 3 / 4, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_initial_split(data, prop = prop, ...)
      },
      .package = "rsample"
    )

    drawn  <- draw_eval_split(obj$data$analysis, "SOC", 42L, obj$config$tuning$cv_folds)
    before <- draw_before(obj$data$analysis, 42L)

    expect_false(drawn$stratified)
    expect_true(drawn$strata_failed)
    expect_identical(drawn$split$in_id, before$in_id)

  })

  it("reports an unstratified split when rsample drops the strata without failing (#91)", {

    ## 30 rows: too few for rsample to bin the outcome, so it warns and draws
    ## unstratified, and the draw used to be reported stratified
    small <- make_eval_object(n = 30, n_configs = 1)

    drawn <- suppressWarnings(draw_eval_split(small$data$analysis, "SOC", 42L, small$config$tuning$cv_folds))

    expect_false(drawn$stratified)
    expect_false(drawn$strata_failed)

  })

  it("is the split evaluate() stores", {

    ev    <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L))
    drawn <- suppressWarnings(draw_eval_split(obj$data$analysis, "SOC", 42L, obj$config$tuning$cv_folds))

    expect_identical(ev$evaluation$split$in_id, drawn$split$in_id)

    ## Stored slim: the draw's id and outcome columns, the rows being
    ## data$analysis
    expect_identical(ev$evaluation$split$data, drawn$split$data[, c("sample_id", "SOC")])

    ## No trim was requested, so none is applied or recorded (#77)
    expect_identical(trim_training_responses(drawn$split, "SOC", NULL, "sample_id"),
                     list(split = drawn$split, record = NULL))
    expect_true("response_trim" %in% names(ev$evaluation))
    expect_null(ev$evaluation$response_trim)

  })

})

## =========================================================================
## Response outliers are trimmed from the training partition (#77)
## =========================================================================
## validate(remove_outliers = "response") used to compute Tukey fences over
## every row and remove the rows outside them before any split existed, so
## the test set lost exactly its hardest cases, chosen by their own labels.
## validate() now records the request; evaluate() draws the split on the
## untrimmed rows and fences the training partition alone.

## make_eval_object() with eight extreme labels, four high and four low. At
## seed 307 the draw puts some of them on each side of the split, which the
## first test checks, since everything after it rests on that.
EXTREME_IDS <- sprintf("S%03d", c(1:4, 31:34))

make_extreme_object <- function() {

  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$data$analysis$SOC[match(EXTREME_IDS, obj$data$analysis$sample_id)] <-
    c(20, 25, 30, 35, -15, -20, -25, -30)
  ## The low extremes are negative, so the outcome is signed (#76)
  obj$config$outcome_range <- c(-Inf, Inf)
  obj

}

## Run `expr`, keeping every warning's condition object (so a class can be
## checked) and muffling them all, so none reaches the test reporter.
collect_warnings <- function(expr) {

  caught <- list()

  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      caught[[length(caught) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )

  list(value = value, warnings = caught)

}

has_warning_class <- function(warnings, class) {
  any(vapply(warnings, inherits, logical(1), class))
}

## The Tukey fences on a set of values, computed here rather than through the
## package's helper, so the test does not check the helper against itself.
fences_of <- function(values, k = 1.5) {
  q <- stats::quantile(values, c(0.25, 0.75), names = FALSE)
  c(q[1] - k * (q[2] - q[1]), q[2] + k * (q[2] - q[1]))
}

describe("evaluate() - response outliers are trimmed from the training partition (#77)", {

  obj <- make_extreme_object()
  utils::capture.output(
    v <- suppressWarnings(validate(obj, remove_outliers = "response"))
  )
  request <- response_trim_request(v)

  ## The split as drawn, before any trim
  plain       <- suppressWarnings(draw_eval_split(v$data$analysis, "SOC", 307L, v$config$tuning$cv_folds))$split
  train_plain <- rsample::training(plain)
  test_plain  <- rsample::testing(plain)

  fences        <- fences_of(train_plain$SOC)
  expected_trim <- train_plain$sample_id[train_plain$SOC < fences[1] | train_plain$SOC > fences[2]]

  out <- utils::capture.output(
    ev <- suppressWarnings(evaluate(v, prune = FALSE, seed = 307L, control = control_horizons(verbose = TRUE)))
  )
  trim <- ev$evaluation$response_trim

  it("rests on a draw with extreme labels on both sides of the split", {

    expect_true(any(EXTREME_IDS %in% test_plain$sample_id))
    expect_true(any(EXTREME_IDS %in% train_plain$sample_id))

  })

  it("keeps every extreme row that lands in the test set in the test set", {

    test_ids <- rsample::testing(ev$evaluation$split)$sample_id

    expect_identical(test_ids, test_plain$sample_id)
    expect_true(all(intersect(EXTREME_IDS, test_plain$sample_id) %in% test_ids))
    expect_equal(ev$evaluation$n_test, nrow(test_plain))

  })

  it("trims the training rows outside fences from the training labels alone", {

    expect_gt(length(expected_trim), 0)
    expect_setequal(trim$trimmed_ids, expected_trim)
    expect_equal(c(trim$lower, trim$upper), fences)

    train_ids <- rsample::training(ev$evaluation$split)$sample_id

    expect_identical(train_ids, setdiff(train_plain$sample_id, expected_trim))
    expect_equal(ev$evaluation$n_train, length(train_ids))

    ## Fences over the whole table are others, so this test can tell the two
    ## rules apart
    expect_false(isTRUE(all.equal(fences_of(v$data$analysis$SOC), fences)))

  })

  it("records what it did, and says so in the tree", {

    expect_identical(trim$outcome, "SOC")
    expect_identical(trim$method, "iqr")
    expect_identical(trim$threshold, 1.5)
    expect_identical(trim$fences_from, "training")
    expect_identical(trim$n_training, nrow(train_plain))
    expect_true(is.na(trim$skipped))

    expect_true(any(grepl(paste0("Response outliers: ", length(expected_trim), " of ",
                                 nrow(train_plain), " training rows trimmed"),
                          out, fixed = TRUE)))
    expect_true(any(grepl("from the training partition; test rows untouched", out, fixed = TRUE)))

  })

  it("draws the CV folds from the trimmed training rows", {

    folds <- NULL

    testthat::with_mocked_bindings(
      evaluate_single_config = function(...) {
        folds <<- list(...)$cv_folds
        tibble::tibble(config_id = list(...)$config_row$config_id,
                       status = "failed", error_message = "mocked")
      },
      tryCatch(suppressWarnings(evaluate(v, seed = 307L)),
               error = function(e) NULL),
      .package = "horizons"
    )

    fold_ids <- unique(unlist(lapply(folds$splits, function(s) {
      c(rsample::analysis(s)$sample_id, rsample::assessment(s)$sample_id)
    })))

    expect_setequal(fold_ids, setdiff(train_plain$sample_id, expected_trim))
    expect_false(any(expected_trim %in% fold_ids))

  })

  it("trims the same training rows whatever the test rows' labels are", {

    ## The partition is held fixed: the draw is stratified on every label by
    ## design, as it always was, so what must not read a test label is the
    ## trim. Every test row's outcome is moved a long way inside the drawn
    ## split, and the trim must come out the same.
    drawn   <- suppressWarnings(draw_eval_split(v$data$analysis, "SOC", 307L, v$config$tuning$cv_folds))
    is_test <- !seq_len(nrow(drawn$split$data)) %in% drawn$split$in_id

    relabelled <- drawn$split
    relabelled$data$SOC[is_test] <- relabelled$data$SOC[is_test] * 50 + 400

    ## Whole-table fences move under the relabeling, so a whole-table rule
    ## would trim otherwise
    expect_false(isTRUE(all.equal(fences_of(drawn$split$data$SOC),
                                  fences_of(relabelled$data$SOC))))

    a <- trim_training_responses(drawn$split, "SOC", request, "sample_id")
    b <- trim_training_responses(relabelled, "SOC", request, "sample_id")

    expect_gt(length(a$record$trimmed_ids), 0)
    expect_identical(b$record, a$record)
    expect_identical(rsample::training(b$split), rsample::training(a$split))

    ## and the test part is the relabeled one, untrimmed
    expect_identical(rsample::testing(b$split)$sample_id,
                     rsample::testing(drawn$split)$sample_id)
    expect_identical(rsample::testing(b$split)$SOC, relabelled$data$SOC[is_test])

  })

  it("trims a split drawn on a plain data frame as it trims a tibble's", {

    ## The validator takes the analysis table as any data frame, and the
    ## split is drawn on it as it is
    base_df      <- plain
    base_df$data <- as.data.frame(plain$data)

    a <- trim_training_responses(plain, "SOC", request, "sample_id")
    b <- trim_training_responses(base_df, "SOC", request, "sample_id")

    expect_gt(length(a$record$trimmed_ids), 0)
    expect_identical(b$record, a$record)
    expect_s3_class(b$split$data, "data.frame")
    expect_identical(rsample::training(b$split)$sample_id, rsample::training(a$split)$sample_id)
    expect_identical(rsample::testing(b$split)$sample_id, test_plain$sample_id)

  })

  it("counts the training rows left by the trim when it refuses too few rows for the folds", {

    ## As many folds as the trimmed training part has rows, and fewer than
    ## the rows as drawn: the refusal counts what the folds would be drawn on
    n_left <- nrow(train_plain) - length(expected_trim)
    short  <- v
    short$config$tuning$cv_folds <- n_left

    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))

    err <- expect_error(suppressWarnings(evaluate(short, seed = 307L)), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, paste0("The training part has ", n_left, " rows, but ", n_left,
                             "-fold cross-validation needs more training rows than folds."), fixed = TRUE)
    expect_match(msg, paste0("the response trim left out ", length(expected_trim)), fixed = TRUE)

  })

  it("fingerprints the trim: an untrimmed run's checkpoints are refused, naming it", {

    tmpdir <- withr::local_tempdir()

    untrimmed <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 307L, control = control_horizons(output_dir = tmpdir)))

    expect_true(is.na(untrimmed$evaluation$scoring$settings$response_threshold))
    expect_identical(ev$evaluation$scoring$settings$response_threshold, 1.5)

    err <- expect_error(
      suppressWarnings(evaluate(v, prune = FALSE, seed = 307L, control = control_horizons(output_dir = tmpdir))),
      class = "horizons_error_input"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "different set of training samples", fixed = TRUE)
    expect_match(msg, "response_threshold = NA (this run: 1.5)", fixed = TRUE)

  })

  it("fingerprints the outcomes of the rows the trim set aside, which set the response bound: one corrected refuses a resume, naming them", {

    tmpdir <- withr::local_tempdir()

    suppressWarnings(evaluate(v, prune = FALSE, seed = 307L, control = control_horizons(output_dir = tmpdir)))

    ## The largest trimmed outcome corrected upward: still outside the
    ## fences and in the top stratum, so the split, the trim, the rows
    ## fitted on and the test rows are what they were, and only the bound
    ## those rows set moves
    rows      <- v$data$analysis
    top       <- trim$trimmed_ids[which.max(rows$SOC[match(trim$trimmed_ids, rows$sample_id)])]
    corrected <- v
    corrected$data$analysis$SOC[rows$sample_id == top] <- max(rows$SOC) + 5

    err <- tryCatch(
      suppressWarnings(evaluate(corrected, prune = FALSE, seed = 307L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    msg <- if (inherits(err, "condition")) gsub("\\s+", " ", conditionMessage(err)) else ""
    expect_match(msg, "was scored with different outcome values for the training samples trimmed as response outliers.",
                 fixed = TRUE)
    expect_match(msg, "set the response bound", fixed = TRUE)
    expect_false(grepl("for the same training samples", msg, fixed = TRUE))
    expect_false(grepl("test samples", msg, fixed = TRUE))

  })

  it("records and compares the rows the trim set aside only under the response bound: with it off a corrected one resumes every configuration, and switching it on is refused by its setting", {

    tmpdir <- withr::local_tempdir()
    off    <- control_horizons(output_dir = tmpdir, response_bound = FALSE)

    first <- suppressWarnings(evaluate(v, prune = FALSE, seed = 307L, control = off))
    expect_false("trimmed_fields" %in% names(first$evaluation$scoring$data))

    ## The largest trimmed outcome corrected, as in the bound-on case above
    rows      <- v$data$analysis
    top       <- trim$trimmed_ids[which.max(rows$SOC[match(trim$trimmed_ids, rows$sample_id)])]
    corrected <- v
    corrected$data$analysis$SOC[rows$sample_id == top] <- max(rows$SOC) + 5

    real <- evaluate_single_config
    ran  <- 0L
    local_mocked_bindings(evaluate_single_config = function(...) {
      ran <<- ran + 1L
      real(...)
    })

    ## Without the bound nothing stored depends on that row: every
    ## configuration resumes
    again <- tryCatch(
      suppressWarnings(evaluate(corrected, prune = FALSE, seed = 307L, control = off)),
      horizons_error = function(e) e
    )
    expect_s3_class(again, "horizons_eval")
    expect_identical(ran, 0L)

    ## Turned on over a store scored without it: refused by the setting
    on <- tryCatch(
      suppressWarnings(evaluate(corrected, prune = FALSE, seed = 307L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )
    expect_s3_class(on, "horizons_error_input")
    msg <- if (inherits(on, "condition")) gsub("\\s+", " ", conditionMessage(on)) else ""
    expect_match(msg, "response_bound = FALSE (this run: TRUE)", fixed = TRUE)
    expect_identical(ran, 0L)

  })

  it("round-trips the trimmed split through the parallel transport", {

    split    <- rebuild_split(ev)$split
    cv_folds <- rsample::vfold_cv(rsample::training(split), v = 3)
    rebuilt  <- rebuild_resamples(split$data, resample_indices(split, cv_folds))

    expect_identical(rsample::testing(rebuilt$split)$sample_id,
                     rsample::testing(split)$sample_id)
    expect_identical(rsample::training(rebuilt$split)$sample_id,
                     rsample::training(split)$sample_id)

  })

  it("refuses a request recorded for another outcome", {

    other <- v
    other$validation$outliers$response_trim$outcome <- "pH"

    ## Refused at the door, as an object configure() and validate() could
    ## not have written
    err <- expect_error(evaluate(other),
                        class = "horizons_error_validation")

    expect_true(any(grepl("response-trim request is for pH, but the object models SOC",
                          err$findings, fixed = TRUE)))

  })

  it("refuses a request without a single positive threshold", {

    for (bad in list(0, -1, NA_real_, "1.5", c(1.5, 3))) {

      edited <- v
      edited$validation$outliers$response_trim$threshold <- bad

      err <- expect_error(validate_horizons_data(edited), class = "horizons_error_validation")

      expect_true(any(grepl("response_trim$threshold must be a single positive number",
                            err$findings, fixed = TRUE)), label = deparse(bad))

    }

  })

  it("records a skipped trim and trims nothing when the training partition has no fences", {

    ## The trim runs inside the verb, which records it and warns once at its
    ## end; here the verb's collector stands in
    trim_with <- function(split) {
      collector <- log_open("evaluate")
      out       <- trim_training_responses(split, "SOC", request, "sample_id", collector)
      log       <- log_close(collector)
      caught    <- collect_warnings(signal_log(collector))
      list(value = out, log = log, warnings = caught$warnings)
    }

    flat <- plain
    flat$data$SOC[flat$in_id] <- 2

    caught <- trim_with(flat)

    expect_identical(caught$log$topic, "skipped")
    expect_length(caught$warnings, 1L)
    expect_s3_class(caught$warnings[[1]], "horizons_warning_skipped")
    expect_identical(caught$value$record$skipped, "zero_iqr")
    expect_length(caught$value$record$trimmed_ids, 0)
    expect_identical(caught$value$split, flat)

    ## The warning gives the reason, which differs with three outcome values
    reason <- function(caught) gsub("\\s+", " ", conditionMessage(caught$warnings[[1]]))

    expect_match(reason(caught), "be drawn on the training partition: its outcome has a zero interquartile range.",
                 fixed = TRUE)
    expect_match(caught$log$message, "No training rows were trimmed.", fixed = TRUE)

    few <- plain
    few$data$SOC[few$in_id[-(1:3)]] <- NA_real_

    caught <- trim_with(few)

    expect_identical(caught$value$record$skipped, "too_few")
    expect_match(reason(caught), "be drawn on the training partition: it has fewer than four outcome values (3).",
                 fixed = TRUE)

    ## Fences drawn: nothing recorded
    expect_identical(nrow(trim_with(plain)$log), 0L)

  })

})

## =========================================================================
## evaluate()'s tree header says what the draws did (#91)
## =========================================================================
## The split line printed "stratified" whatever the draw did, and the notes
## for a failed stratified draw printed above the tree's header.

## evaluate()'s console output down to its first configuration, which is
## mocked to stop the run: only the header is under test.
evaluate_header <- function(obj) {

  utils::capture.output(
    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))),
        header_rendered = function(e) NULL
      ),
      evaluate_single_config = function(...) rlang::abort("stop", class = "header_rendered"),
      .package = "horizons"
    )
  )

}

describe("evaluate() - the response bound in the stored metrics", {

  it("takes the bound from the training part and the rows the trim left out of it, by fit()'s rule, never from the test rows", {

    ## The largest outcome the split holds out raised above every other,
    ## which keeps it in the top quartile's stratum
    obj <- make_eval_object(n = 60, n_configs = 1)
    held_out <- rsample::testing(suppressWarnings(draw_eval_split(obj$data$analysis, "SOC", 12L,
                                                                  obj$config$tuning$cv_folds))$split)$sample_id
    top_test <- which(obj$data$analysis$sample_id %in% held_out)
    top_test <- top_test[which.max(obj$data$analysis$SOC[top_test])]
    obj$data$analysis$SOC[top_test] <- max(obj$data$analysis$SOC) + 1

    ev    <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 12L, control = control_horizons(verbose = FALSE)))
    train <- rsample::training(rebuild_split(ev)$split)

    expect_gt(max(obj$data$analysis$SOC), max(train$SOC))
    expect_identical(ev$evaluation$response_bound, compute_response_bound(train$SOC, DEFAULT_OUTCOME_RANGE))

    ## After a response trim, the trimmed rows too, as fit() takes them
    trim <- make_eval_object(n = 60, n_configs = 1)
    trim$data$analysis$SOC[c(1:4, 31:34)] <- c(20, 25, 30, 35, -15, -20, -25, -30)
    trim$config$outcome_range <- c(-Inf, Inf)
    utils::capture.output(trim <- suppressWarnings(validate(trim, remove_outliers = "response")))

    tr      <- suppressWarnings(evaluate(trim, prune = FALSE, seed = 307L, control = control_horizons(verbose = FALSE)))
    rows    <- tr$data$analysis
    trimmed <- tr$evaluation$response_trim$trimmed_ids
    kept    <- rsample::training(rebuild_split(tr)$split)

    expect_gt(length(trimmed), 0L)
    expect_identical(tr$evaluation$response_bound,
                     compute_response_bound(c(kept$SOC, rows$SOC[rows$sample_id %in% trimmed]), c(-Inf, Inf)))

  })

  it("scores the test rows on the bounded predictions, with their count and a note, and warns once naming the configurations, resumed ones included", {

    obj <- make_blowup_object(4)
    dir <- withr::local_tempdir()

    got <- collect_warnings(evaluate(obj, prune = FALSE, seed = 307L,
                                     control = control_horizons(output_dir = dir, verbose = FALSE)))
    ev  <- got$value
    m   <- ev$evaluation$metrics

    for (id in ev$evaluation$results$config_id) {
      expect_identical(m$n_bounded[m$config_id == id & m$set == "test"], rep(1L, length(METRICS)), label = id)
      ## The training rows are scored under the same bound, which none of
      ## them passes
      expect_identical(m$n_bounded[m$config_id == id & m$set == "train"], rep(0L, length(METRICS)), label = id)
      expect_true(all(is.finite(m$.estimate[m$config_id == id & m$set == "test" & m$.metric != "ccc"])), label = id)
      expect_true(any(startsWith(warnings_of(ev$evaluation, id),
                                 "1 test prediction was above the response upper bound")), label = id)
    }

    said <- function(warnings) {
      Filter(function(w) inherits(w, "horizons_warning_applicability") &&
               grepl("scored by `evaluate()`", conditionMessage(w), fixed = TRUE), warnings)
    }
    first <- said(got$warnings)
    expect_length(first, 1L)
    expect_match(conditionMessage(first[[1]]), "\"plsr_cfg\" 1, \"elastic_net_cfg\" 1", fixed = TRUE)

    ## Resumed from the checkpoints, the count is said again
    again <- collect_warnings(evaluate(obj, prune = FALSE, seed = 307L,
                                       control = control_horizons(output_dir = dir, verbose = FALSE)))
    expect_identical(again$value$evaluation$metrics, m)
    expect_length(said(again$warnings), 1L)

  })

  it("scores without the bound under response_bound = FALSE: nothing counted, an overflow's metrics not finite and why, no warning, the bound still recorded", {

    ## A run whose stored counts do not follow the setting stops at its
    ## validator, so a stop is read as a failure here
    got <- tryCatch(collect_warnings(evaluate(make_blowup_object(4000), prune = FALSE, seed = 307L,
                                              control = control_horizons(response_bound = FALSE, verbose = FALSE))),
                    horizons_error = function(e) list(value = e, warnings = list()))
    ev  <- got$value
    m   <- ev$evaluation$metrics

    expect_s3_class(ev, "horizons_eval")

    ## Neither the test nor the training rows are counted
    expect_true(all(is.na(m$n_bounded)))

    for (id in ev$evaluation$results$config_id) {
      expect_false(is.finite(m$.estimate[m$config_id == id & m$set == "test" & m$.metric == "rmse"]), label = id)
      expect_true("The test-set metrics are not finite: a back-transformed prediction overflowed." %in%
                    warnings_of(ev$evaluation, id), label = id)
    }

    expect_length(Filter(function(w) inherits(w, "horizons_warning_applicability"), got$warnings), 0L)

    ## The bound is recorded whether or not it was applied, and the setting
    ## with the scoring record
    expect_true(is.finite(ev$evaluation$response_bound))
    expect_false(ev$evaluation$scoring$settings$response_bound)

  })

})

describe("evaluate() - the split line and the fallback notes (#91)", {

  it("says unstratified when rsample drew the split without strata", {

    ## 30 rows are too few for rsample to bin the outcome
    out <- evaluate_header(make_eval_object(n = 30, n_configs = 1))

    expect_true("│  Split: 24 train / 6 test (80/20, unstratified)" %in% out)
    expect_true("│  Tuning: 3-fold CV (unstratified), grid = 2, bayesian = 0" %in% out)
    expect_false(any(grepl("(stratified)", out, fixed = TRUE)))
    expect_false(any(grepl(", stratified)", out, fixed = TRUE)))

  })

  it("says stratified when the strata held", {

    out <- evaluate_header(make_eval_object(n = 60, n_configs = 1))

    expect_true("│  Split: 48 train / 12 test (80/20, stratified)" %in% out)
    expect_true("│  Tuning: 3-fold CV (stratified), grid = 2, bayesian = 0" %in% out)

  })

  it("says the folds are unstratified under a stratified split", {

    ## 45 rows bin into two strata; the 35 training rows the folds are drawn
    ## on are too few
    out <- evaluate_header(make_eval_object(n = 45, n_configs = 1))

    expect_true(any(grepl("^│  Split: 35 train / 10 test \\(80/20, stratified\\)$", out)))
    expect_true("│  Tuning: 3-fold CV (unstratified), grid = 2, bayesian = 0" %in% out)

  })

  it("prints the notes for a failed stratified draw inside the tree, under the lines they qualify", {

    real_initial_split <- rsample::initial_split
    real_vfold_cv      <- rsample::vfold_cv

    local_mocked_bindings(
      initial_split = function(data, prop = 3 / 4, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_initial_split(data, prop = prop, ...)
      },
      vfold_cv = function(data, v = 10, repeats = 1, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_vfold_cv(data, v = v, repeats = repeats, ...)
      },
      .package = "rsample"
    )

    out <- evaluate_header(make_eval_object(n = 60, n_configs = 1))

    header     <- grep("┌ Evaluation", out, fixed = TRUE)
    split_line <- grep("│  Split: ", out, fixed = TRUE)
    split_note <- grep("Stratified split failed, retrying without strata", out, fixed = TRUE)
    cv_line    <- grep("│  Tuning: ", out, fixed = TRUE)
    cv_note    <- grep("Stratified CV failed, retrying without strata", out, fixed = TRUE)

    expect_length(header, 1L)
    expect_identical(out[split_line], "│  Split: 48 train / 12 test (80/20, unstratified)")
    expect_identical(out[cv_line], "│  Tuning: 3-fold CV (unstratified), grid = 2, bayesian = 0")
    expect_identical(split_note, split_line + 1L)
    expect_identical(cv_note, cv_line + 1L)
    expect_identical(out[split_note], "│  Stratified split failed, retrying without strata")
    expect_identical(out[cv_note], "│  Stratified CV failed, retrying without strata")
    expect_true(all(c(split_note, cv_note) > header))

  })

  it("prints a note under each draw rsample stratified on fewer strata than asked", {

    ## 60 rows bin into three quartile strata, and the 48 training rows the
    ## folds are drawn on into two
    out <- evaluate_header(make_eval_object(n = 60, n_configs = 1))

    split_line <- grep("│  Split: ", out, fixed = TRUE)
    cv_line    <- grep("│  Tuning: ", out, fixed = TRUE)

    expect_identical(out[split_line], "│  Split: 48 train / 12 test (80/20, stratified)")
    expect_identical(out[split_line + 1L], "│  Stratified split on fewer strata: too little data for 4")
    expect_identical(out[cv_line + 1L], "│  Stratified CV on fewer strata: too little data for 4")

  })

  it("warns once, recorded first, when rsample had too little data to stratify, in its words, and nothing else escapes", {

    ## Read the fixture before anything is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    ## 30 rows: rsample warns twice on each draw, and draws both without strata
    got <- collect_warnings(evaluate(make_eval_object(n = 30, n_configs = 1), seed = 42L))
    sub <- Filter(function(w) inherits(w, "horizons_warning_substitution"), got$warnings)

    expect_true(all(vapply(got$warnings, inherits, logical(1), "horizons_warning")))
    expect_length(sub, 1L)

    msg <- gsub("\\s+", " ", conditionMessage(sub[[1]]))
    expect_match(msg, "The stratified draw of the train/test split found one stratum in the outcome, so it was drawn without strata",
                 fixed = TRUE)
    expect_match(msg, "The stratified draw of the cross-validation folds found one stratum in the outcome", fixed = TRUE)
    expect_match(msg, "Too little data to stratify", fixed = TRUE)

    log <- got$value$log[got$value$log$type == "warning", ]
    expect_identical(log$topic[log$topic == "substitution"], "substitution")
    expect_identical(log$n[log$topic == "substitution"], 2L)
    expect_identical(sub[[1]]$log, log[log$topic == "substitution", ])

  })

  it("records a draw rsample stratified on fewer strata as a note on the log, and warns nothing for it", {

    template <- ev60()$evaluation$results[1, ]

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L))

    expect_false(any(vapply(got$warnings, inherits, logical(1), "horizons_warning_substitution")))
    expect_true(all(vapply(got$warnings, inherits, logical(1), "horizons_warning")))

    notes <- got$value$log[got$value$log$type == "note", ]
    expect_identical(nrow(notes), 2L)
    expect_match(notes$message[1], "The stratified draw of the train/test split had too little data for 4 strata, so rsample drew it on fewer.",
                 fixed = TRUE)
    expect_match(notes$message[1], "Stratification will use 3 breaks instead", fixed = TRUE)
    expect_match(notes$message[2], "The stratified draw of the cross-validation folds had too little data for 4 strata",
                 fixed = TRUE)

  })

  it("warns substitution for the draws a zero-inflated outcome leaves unstratified, though rsample says nothing", {

    template <- ev60()$evaluation$results[1, ]

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    ## 100 rows, 85 of them 0: the quartiles tie, so each draw forms one
    ## stratum, and rsample draws both without strata, silently
    obj <- make_eval_object(n = 100, n_configs = 1)
    obj$data$analysis$SOC <- c(rep(0, 85), seq(0.5, 7.5, by = 0.5))

    got <- collect_warnings(evaluate(obj, seed = 42L))
    sub <- Filter(function(w) inherits(w, "horizons_warning_substitution"), got$warnings)

    expect_length(sub, 1L)

    msg <- gsub("\\s+", " ", conditionMessage(sub[[1]]))
    expect_match(msg, "The stratified draw of the train/test split found one stratum in the outcome, so it was drawn without strata.",
                 fixed = TRUE)
    expect_match(msg, "The stratified draw of the cross-validation folds found one stratum in the outcome", fixed = TRUE)

    log <- got$value$log
    expect_identical(log$n[log$topic %in% "substitution"], 2L)
    expect_identical(sum(got$value$log$type == "note" & grepl("strata", got$value$log$message)), 0L)

  })

  it("warns once, recorded first, that a failed stratified draw fell back, with why", {

    ## Read the fixture before anything is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]

    real_initial_split <- rsample::initial_split
    real_vfold_cv      <- rsample::vfold_cv

    local_mocked_bindings(
      initial_split = function(data, prop = 3 / 4, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_initial_split(data, prop = prop, ...)
      },
      vfold_cv = function(data, v = 10, repeats = 1, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_vfold_cv(data, v = v, repeats = repeats, ...)
      },
      .package = "rsample"
    )
    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L))
    sub <- Filter(function(w) inherits(w, "horizons_warning_substitution"), got$warnings)

    expect_length(sub, 1L)
    msg <- gsub("\\s+", " ", conditionMessage(sub[[1]]))
    expect_match(msg, "The stratified draw of the train/test split failed, so it was drawn without strata",
                 fixed = TRUE)
    expect_match(msg, "The stratified draw of the cross-validation folds failed", fixed = TRUE)
    expect_match(msg, "stratification refused", fixed = TRUE)

    log <- got$value$log
    expect_identical(log$topic, "substitution")
    expect_identical(log$n, 2L)
    expect_identical(sub[[1]]$log, log)

  })

  it("draws the split and the folds in their units, on an outcome whose strata draw random numbers", {

    ## A pooled outcome (5 is under 10 % of the rows): make_strata() samples a
    ## stratum for each pooled row, in the split and again in the folds. The
    ## check runs make_strata() before each draw, so without its RNG restore
    ## the draws would move.
    obj <- make_eval_object(n = 96, n_configs = 1)
    set.seed(3)
    obj$data$analysis$SOC <- sample(c(rep(1:4, each = 23), rep(5, 4)))

    captured <- NULL

    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L)),
        header_rendered = function(e) NULL
      ),
      evaluate_single_config = function(config_row, split, cv_folds, ...) {
        captured <<- list(split = split, cv_folds = cv_folds)
        rlang::abort("stop", class = "header_rendered")
      },
      .package = "horizons"
    )

    ## The two draws written out, each in its unit
    split <- with_unit_seed(42L, "evaluate/split",
                            rsample::initial_split(obj$data$analysis, prop = SPLIT_PROP,
                                                   strata = dplyr::all_of("SOC")))
    folds <- with_unit_seed(42L, "evaluate/folds",
                            rsample::vfold_cv(rsample::training(split), v = 3L,
                                              strata = dplyr::all_of("SOC")))

    expect_identical(captured$split$in_id, split$in_id)
    expect_identical(lapply(captured$cv_folds$splits, `[[`, "in_id"),
                     lapply(folds$splits, `[[`, "in_id"))

  })

})

## =========================================================================
## The progress tree
## =========================================================================

describe("evaluate() - the progress tree", {

  it("prints each config's result, the counts and the best config, fresh and resumed, and nothing when quiet", {

    ## Read the fixture before the runner is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]

    ## One config of each status, so each count differs from the others
    rows <- list(
      cfg_001 = mock_eval_row(template, "cfg_001", "success", rpd = 2.1234, runtime = 3.21),
      cfg_002 = mock_eval_row(template, "cfg_002", "search_skipped", rpd = 0.8765,
                              warnings = "Search-skipped config warned", runtime = 0.54),
      cfg_003 = mock_eval_row(template, "cfg_003", "failed",
                              warnings = "Failed config warned",
                              error = "Grid search failed: mocked", runtime = 0.07)
    )

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]]
    )

    ## Two outcomes missing, for the dropped-rows line
    obj <- make_eval_object(n = 60, n_configs = 3)
    obj$data$analysis$SOC[c(5, 9)] <- NA_real_

    dir    <- withr::local_tempdir()
    failed <- file.path(dir, "checkpoints", "cfg_003.rds")
    run    <- function(verbose = TRUE) {
      suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir, verbose = verbose)))
    }

    expect_snapshot(invisible(run()))

    ## Quiet: nothing on stdout, and nothing on stderr (no GC report either)
    unlink(failed)
    err <- utils::capture.output(type = "message",
      out <- utils::capture.output(invisible(run(verbose = FALSE)))
    )
    expect_identical(out, character())
    expect_identical(err, character())

    ## Resumed: two configs from their checkpoints, the failed one run again
    unlink(failed)
    expect_snapshot(invisible(run()))

  })

})

## =========================================================================
## Checkpointing
## =========================================================================

describe("evaluate() - checkpointing", {

  it("writes one checkpoint file per config, and no other store", {

    ck     <- ck_b()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    checkpoint_dir <- file.path(tmpdir, "checkpoints")

    ## The per-config files are the only store (#42); the manifest is for
    ## monitor_evaluate()
    expect_setequal(list.files(checkpoint_dir),
                    paste0(obj$config$configs$config_id, ".rds"))
    expect_setequal(list.files(tmpdir), c("checkpoints", "eval_manifest.rds"))

  })

  it("creates an output_dir that does not exist yet, however deep", {

    obj <- make_eval_object(n = 60, n_configs = 1)
    dir <- file.path(withr::local_tempdir(), "runs", "soc")

    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir))),
        header_rendered = function(e) NULL
      ),
      evaluate_single_config = function(...) rlang::abort("stop", class = "header_rendered"),
      .package = "horizons"
    )

    expect_true(dir.exists(file.path(dir, "checkpoints")))
    expect_true(file.exists(file.path(dir, "eval_manifest.rds")))

  })

  it("resumes a store this version wrote with every configuration kept and none run, its tables as the run left them", {

    ck    <- ck_a()
    first <- ck$value$first
    ran   <- character(0)

    ## A configuration run again is recorded, and stands in with the first
    ## configuration's tables
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      template_slice(first$evaluation, config_row$config_id)
    })

    out <- utils::capture.output(again <- suppressWarnings(
      evaluate(ck$value$obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = ck$dir, verbose = TRUE))
    ))

    expect_identical(ran, character(0))
    expect_true("\u2502  Configs: 2 total (2 from checkpoint)" %in% out)

    for (name in RESULTS_TABLES) {
      expect_identical(again$evaluation[[name]], first$evaluation[[name]], label = name)
    }

    expect_identical(again$evaluation$scoring, first$evaluation$scoring)

  })

  it("names a file written by 0.13.0 or earlier, and one in a later format, as another checkpoint format, and evaluates their configurations again", {

    ck   <- ck_a()
    ckpt <- file.path(ck$dir, "checkpoints")

    ## cfg_001 as 0.13.0 wrote it, the one-row result with no format marker;
    ## cfg_002 marked with a format later than this version's
    saveRDS(tibble::tibble(config_id = "cfg_001", status = "success", rmse = 1), file.path(ckpt, "cfg_001.rds"))
    saveRDS(list(format = CHECKPOINT_FORMAT + 1L, slice = list()), file.path(ckpt, "cfg_002.rds"))

    template <- ck$value$first$evaluation
    ran      <- character(0)

    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      template_slice(template, config_row$config_id)
    })

    out <- utils::capture.output(again <- suppressWarnings(
      evaluate(ck$value$obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = ck$dir, verbose = TRUE))
    ))

    expect_identical(ran, c("cfg_001", "cfg_002"))
    expect_true(paste("\u2502  Dropped 1 checkpoint written in an earlier checkpoint format, by an earlier version",
                      "of horizons (will be re-evaluated)") %in% out)
    expect_true(paste("\u2502  Dropped 1 checkpoint written in a later checkpoint format, by a later version of",
                      "horizons (will be re-evaluated)") %in% out)

    ## Named as another format, not as a file it could not use
    expect_identical(nrow(store_notes(again$log)), 0L)
    expect_false(any(grepl("Could not use", out, fixed = TRUE)))

    ## Each written again in this version's format
    expect_identical(readRDS(file.path(ckpt, "cfg_001.rds"))$format, CHECKPOINT_FORMAT)
    expect_identical(readRDS(file.path(ckpt, "cfg_002.rds"))$format, CHECKPOINT_FORMAT)

  })

  it("names a file an earlier development build wrote, before the training rows, as an earlier format, and resumes its own", {

    ck   <- ck_a()
    ckpt <- file.path(ck$dir, "checkpoints")

    ## cfg_001 as the development builds before the training rows and the
    ## count wrote it, format 2; cfg_002 as this version wrote it
    format_2 <- readRDS(file.path(ckpt, "cfg_001.rds"))
    format_2$format <- 2L
    format_2$slice$metrics <- format_2$slice$metrics[format_2$slice$metrics$set != "train",
                                                     setdiff(names(format_2$slice$metrics), "n_bounded")]
    saveRDS(format_2, file.path(ckpt, "cfg_001.rds"))

    template <- ck$value$first$evaluation
    ran      <- character(0)

    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      template_slice(template, config_row$config_id)
    })

    ## A run that read the file as current would stop at its validator on
    ## the file's twelve rows, so a stop is read as a failure here
    out <- utils::capture.output(again <- tryCatch(suppressWarnings(
      evaluate(ck$value$obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = ck$dir, verbose = TRUE))
    ), horizons_error = function(e) e))

    expect_s3_class(again, "horizons_eval")
    expect_identical(ran, "cfg_001")
    expect_true(paste("\u2502  Dropped 1 checkpoint written in an earlier checkpoint format, by an earlier version",
                      "of horizons (will be re-evaluated)") %in% out)
    kept <- if (inherits(again, "horizons_eval")) again$evaluation$metrics[again$evaluation$metrics$config_id == "cfg_002", ]
    expect_identical(kept, template$metrics[template$metrics$config_id == "cfg_002", ])
    expect_identical(readRDS(file.path(ckpt, "cfg_001.rds"))$format, CHECKPOINT_FORMAT)

  })

  ## A config can succeed with no value to rank on. rank_configs_by_cv()
  ## refused such rows unclassed and without the results, then evaluate()
  ## aborted; the configurations were scored, so the evaluation is returned,
  ## without a best_config, and says so once.
  it("returns without a best_config when no success has a cross-validated value of the metric, says so once, and fit() asks for another metric", {

    ck     <- ck_b()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    for (f in list.files(file.path(tmpdir, "checkpoints"), full.names = TRUE)) {
      saveRDS(with_file_cv(readRDS(f), "rmse", NA_real_), f)
    }

    out <- utils::capture.output(got <- collect_warnings(
      evaluate(obj, seed = 42L, control = control_horizons(output_dir = tmpdir, verbose = TRUE))
    ))
    ev  <- got$value

    expect_s3_class(ev, "horizons_eval")
    expect_identical(ev$evaluation$best_config, NA_character_)
    expect_true("\u2514\u2500 Best: none, since no configuration that succeeded has a CV RMSE" %in% out)
    expect_setequal(ev$evaluation$results$config_id, obj$config$configs$config_id)

    skipped <- Filter(function(w) inherits(w, "horizons_warning_skipped"), got$warnings)
    expect_length(skipped, 1L)
    expect_match(conditionMessage(skipped[[1]]), "2 succeeded, but none has a cross-validated RMSE", fixed = TRUE)
    ## The skipped row: the folds rsample had too little data to stratify at
    ## 40 rows are this call's substitution, not under test here
    warned <- ev$log[ev$log$topic %in% "skipped", ]
    expect_identical(warned$verb, "evaluate")
    expect_setequal(warned$ids[[1]], obj$config$configs$config_id)

    ## fit() refuses it at its door, naming a metric the results hold
    err <- expect_error(fit(ev, compute_uq = FALSE, compute_ad = FALSE),
                        "2 succeeded, but none has a cross-validated RMSE.", fixed = TRUE,
                        class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "fit(x, metric = )", fixed = TRUE)
    expect_match(msg, "\"rpd\"", fixed = TRUE)
    expect_no_match(msg, "\"rmse\"", fixed = TRUE)

  })

  it("leaves a configuration without the ranking metric out of the ranking, and says so once", {

    ## Read the fixture before the runner is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]

    rows <- list(
      cfg_001 = mock_eval_row(template, "cfg_001", "success", rpd = 2.1),
      cfg_002 = mock_eval_row(template, "cfg_002", "success", rpd = 1.4)
    )
    rows$cfg_001 <- set_cv_value(rows$cfg_001, "rmse", NA_real_)

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]]
    )

    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L))
    ev  <- got$value

    expect_identical(ev$evaluation$best_config, "cfg_002")

    skipped <- Filter(function(w) inherits(w, "horizons_warning_skipped"), got$warnings)
    expect_length(skipped, 1L)
    expect_match(conditionMessage(skipped[[1]]), "1 configuration left out of the ranking, with no cross-validated RMSE.",
                 fixed = TRUE)
    warned <- ev$log[ev$log$type == "warning", ]
    expect_identical(warned$ids[[1]], "cfg_001")
    expect_identical(skipped[[1]]$log, warned)

  })

})

## =========================================================================
## Pruning passthrough
## =========================================================================

describe("evaluate() - pruning", {

  it("passes prune settings to evaluate_single_config", {

    obj <- make_eval_object(n_configs = 1)

    ## The gate only runs when there is a Bayesian stage to skip (#38)
    obj$config$tuning$bayesian_iter <- 1L

    ## Set a very high prune threshold — RPD must be above 9999
    result <- suppressWarnings(evaluate(obj, prune = TRUE, prune_threshold = 9999, seed = 42L))

    ## The single config's search should be skipped
    expect_equal(result$evaluation$results$status, "search_skipped")

  })

})

## =========================================================================
## Recipe settings passthrough (#62)
## =========================================================================

describe("evaluate() - recipe settings", {

  ## Capture what evaluate() hands to evaluate_single_config() without tuning.
  capture_recipe_args <- function(obj) {

    seen <- NULL

    testthat::with_mocked_bindings(
      evaluate_single_config = function(...) {
        seen <<- list(...)[c("sg_window", "pca_threshold")]
        tibble::tibble(config_id = list(...)$config_row$config_id,
                       status = "failed", error_message = "mocked")
      },
      tryCatch(suppressWarnings(evaluate(obj, seed = 42L)),
               error = function(e) NULL),
      .package = "horizons"
    )

    seen

  }

  ## Twenty predictors, 2 cm-1 apart, so a window of 13 fits the spectrum.
  obj <- make_eval_object(n_wn = 20, n_configs = 1)

  it("passes configure()'s sg_window and pca_threshold to every config", {

    obj$config$recipe <- list(sg_window = 13L, pca_threshold = 0.9)

    expect_identical(capture_recipe_args(obj),
                     list(sg_window = 13L, pca_threshold = 0.9))

  })

  ## A window as wide as the spectrum used to pass prep() and fail every
  ## config inside tune ("Grid search failed"); a wider one failed them all
  ## ("All configurations failed"). Neither named the window. evaluate() now
  ## refuses both before a single config runs.

  refused_without_running <- function(obj) {

    ran <- 0L

    err <- testthat::with_mocked_bindings(
      evaluate_single_config = function(...) {
        ran <<- ran + 1L
        tibble::tibble(config_id = "cfg_001", status = "failed")
      },
      tryCatch(evaluate(obj, seed = 42L),
               error = function(e) e),
      .package = "horizons"
    )

    list(error = err, ran = ran)

  }

  it("refuses a window as wide as the spectrum, naming both numbers and the width", {

    narrow <- make_eval_object(n_wn = 9, n_configs = 1)
    narrow$config$recipe <- list(sg_window = 9L, pca_threshold = 0.995)

    out <- refused_without_running(narrow)

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(conditionMessage(out$error), "9 grid points (18 cm", fixed = TRUE)
    expect_match(conditionMessage(out$error), "9 spectral columns", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

  it("refuses a window wider than the spectrum the same way", {

    obj$config$recipe <- list(sg_window = 21L, pca_threshold = 0.995)

    out <- refused_without_running(obj)

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(conditionMessage(out$error), "21 grid points (42 cm", fixed = TRUE)
    expect_match(conditionMessage(out$error), "20 spectral columns", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

  it("records the settings it ran with, the width measured on the axis it ran on", {

    ## The axis here is 4 cm-1, as if standardize() had coarsened the object
    ## after configure(): the record follows the axis the recipe saw, which is
    ## why configure() stores no width of its own.
    coarse <- obj
    wn_old <- coarse$data$role_map$variable[coarse$data$role_map$role == "predictor"]
    wn_new <- paste0("wn_", seq(4000, by = -4, length.out = length(wn_old)))
    names(coarse$data$analysis)[match(wn_old, names(coarse$data$analysis))] <- wn_new
    coarse$data$role_map$variable[match(wn_old, coarse$data$role_map$variable)] <- wn_new
    coarse$config$recipe <- list(sg_window = 7L, pca_threshold = 0.9)

    result <- suppressWarnings(evaluate(coarse, seed = 42L))

    expect_identical(result$evaluation$recipe,
                     list(sg_window = 7L, sg_window_cm = 28, pca_threshold = 0.9))

  })

})

## =========================================================================
## No Savitzky-Golay window across a gap in the axis
## =========================================================================
## The window methods convolve adjacent columns whatever their spacing, so
## on an axis with a gap the columns beside it would hold a window that
## treats the gap's two sides as neighbors. evaluate() refuses the call
## before a configuration runs; raw and snv read each column on its own.

describe("evaluate() - no window method across a gap in the axis", {

  ## 40 bands 2 cm-1 apart less the 15 from 3954 to 3926: one gap of 32
  ## cm-1, over three times the spacing and over 30 cm-1
  gapped <- delete_axis_columns(make_eval_object(n_wn = 40, n_configs = 3),
                                paste0("wn_", seq(3954, 3926, by = -2)))

  ## How many configurations evaluate() ran, and the condition it ended on
  runs <- function(obj, preprocessing) {

    obj$config$configs$preprocessing <- preprocessing
    ran <- 0L

    err <- testthat::with_mocked_bindings(
      evaluate_single_config = function(...) {
        ran <<- ran + 1L
        failed_slice(list(...)$config_row$config_id, "SOC", "mocked", slot = "evaluation")
      },
      tryCatch(suppressWarnings(evaluate(obj, seed = 42L)), error = function(e) e),
      .package = "horizons"
    )

    list(error = err, ran = ran)

  }

  it("refuses a grid with a window method before any configuration runs, naming the gap and the methods", {

    out <- runs(gapped, c("raw", "deriv1", "snv_deriv2"))
    msg <- gsub("\\s+", " ", conditionMessage(out$error))

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(msg, "The wavenumber axis has 1 gap, and \"deriv1\" and \"snv_deriv2\" run a window along it.", fixed = TRUE)
    expect_match(msg, "3924 to 3956 cm", fixed = TRUE)
    expect_match(msg, "the 8 columns beside it", fixed = TRUE)
    expect_match(msg, "it now keeps the bands and masks them", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

  it("names the gaps as select_training() does: five in cm-1, and a count of the rest", {

    ## 200 bands 2 cm-1 apart less seven runs of 15: seven 32 cm-1 holes
    starts <- seq(3980, by = -50, length.out = 7)
    seven  <- delete_axis_columns(make_eval_object(n_wn = 200, n_configs = 3),
                                  paste0("wn_", unlist(lapply(starts, function(s) seq(s, s - 28, by = -2)))))

    out <- runs(seven, c("raw", "deriv1", "snv_deriv2"))
    msg <- gsub("\\s+", " ", conditionMessage(out$error))

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(msg, "The wavenumber axis has 7 gaps", fixed = TRUE)
    expect_match(msg, paste0("3650 to 3682, 3700 to 3732, 3750 to 3782, 3800 to 3832, ",
                             "3850 to 3882 cm-1 and 2 more."), fixed = TRUE)
    expect_no_match(msg, "3900 to 3932", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

  it("runs raw and snv on the same axis", {

    out <- runs(gapped, c("raw", "snv", "raw"))

    ## Every mocked configuration fails, so the run ends on that
    expect_s3_class(out$error, "horizons_error_all_configs_failed")
    expect_identical(out$ran, 3L)

  })

  it("runs every window method on an axis with no gap", {

    whole <- make_eval_object(n_wn = 40, n_configs = 3)
    out   <- runs(whole, c("sg", "deriv2", "snv_deriv1"))

    expect_s3_class(out$error, "horizons_error_all_configs_failed")
    expect_identical(out$ran, 3L)

  })

  it("runs every window method on an axis whose band is masked rather than deleted", {

    ## The 15 bands deleted above, kept and masked: the window reads them
    masked <- mask_axis_columns(make_eval_object(n_wn = 40, n_configs = 3),
                                paste0("wn_", seq(3954, 3926, by = -2)))
    out    <- runs(masked, c("deriv1", "snv_deriv2", "sg"))

    expect_s3_class(out$error, "horizons_error_all_configs_failed")
    expect_identical(out$ran, 3L)

  })

  it("scores raw and snv on a masked band as on the band deleted, and runs the window methods only on the masked one", {

    ## Sixty bands, the 15 from 3922 to 3894 a band more than the window's
    ## half from either end of the axis, which the edge trim treats alike
    band    <- paste0("wn_", seq(3922, 3894, by = -2))
    obj     <- make_eval_object(n = 60, n_wn = 60, n_configs = 2)
    obj$config$configs$preprocessing <- c("raw", "snv")

    masked  <- suppressWarnings(evaluate(mask_axis_columns(obj, band), prune = FALSE, seed = 5L))
    deleted <- suppressWarnings(evaluate(delete_axis_columns(obj, band), prune = FALSE, seed = 5L))

    expect_identical(masked$evaluation$results$status, deleted$evaluation$results$status)
    expect_identical(masked$evaluation$metrics, deleted$evaluation$metrics)

    expect_identical(runs(mask_axis_columns(obj, band), c("deriv1", "snv_deriv2"))$ran, 2L)
    expect_s3_class(runs(delete_axis_columns(obj, band), c("deriv1", "snv_deriv2"))$error, "horizons_error_input")

  })

  it("refuses a mask that leaves the window nothing to model, before any configuration runs", {

    ## The window of 9 keeps bands 5 to 36 of 40; all of them masked
    keeps  <- paste0("wn_", seq(4000, by = -2, length.out = 40))[5:36]
    out    <- runs(mask_axis_columns(make_eval_object(n_wn = 40, n_configs = 3), keeps),
                   c("raw", "raw", "raw"))
    msg    <- gsub("\\s+", " ", conditionMessage(out$error))

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(msg, "Every spectral column the Savitzky-Golay window leaves is masked", fixed = TRUE)
    expect_match(msg, "it trims 4 columns from each end of the 40 on the axis", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

})

## =========================================================================
## Ranking tie-break and checkpoint scoring schema (review, 2026-09-15)
## =========================================================================

describe("rank_configs_by_cv() - tie-break", {

  it("breaks ties on config_id so the order of the configurations cannot change the winner", {

    frame <- function(value) {
      tibble::tibble(config_id = c("cfg_003", "cfg_001", "cfg_002"), status = "success", value = value)
    }

    by_rpd <- frame(c(1.029, 1.029, 0.955))

    expect_equal(rank_configs_by_cv(by_rpd, "rpd")$config_id[1],  "cfg_001")
    expect_equal(rank_configs_by_cv(frame(c(0.50, 0.50, 0.70)), "rmse")$config_id[1], "cfg_001")

    ## same configurations, different order -> same winner
    expect_equal(rank_configs_by_cv(by_rpd[c(2, 3, 1), ], "rpd")$config_id[1], "cfg_001")

  })

})

describe("checkpoint scoring schema", {

  it("drops checkpoints of another schema, or recording less than the run, and keeps the rest", {

    run_fp   <- list(data_hash = "h", data_n_rows = 10L,
                     data_fields = list(ids = "i", outcome = "SOC"),
                     test_n_rows = 3L, test_fields = list(ids = "t", outcome_values = "v", predictors = "p"))
    settings <- eval_settings(cv_folds = 3L, seed = 42L, seed_rule = SEED_RULE)
    scoring  <- list(schema = SCORING_SCHEMA, settings = settings, data = run_fp)

    ## A file as this version writes it, then variants of it
    current <- list(format = CHECKPOINT_FORMAT, slice = NULL, scoring = scoring)

    variant <- function(id, edit) {
      list(file = edit(current), format = CHECKPOINT_FORMAT, id = id, source = paste0(id, ".rds"),
           path = paste0(id, ".rds"))
    }

    other_rows <- function(f) {
      f$scoring$data$data_hash   <- "other"
      f$scoring$data$data_fields <- list(ids = "j", outcome = "SOC")
      f
    }

    candidates <- list(
      variant("keep",        identity),
      variant("schema_1",    function(f) { f$scoring$schema <- 1L; f }),
      ## Schema 4 scored a "none" configuration's cross-validated values on
      ## unclamped predictions, so they are not ranked beside clamped ones
      ## (#104)
      variant("schema_4",    function(f) { f$scoring$schema <- 4L; f }),
      ## Schema 9 capped mtry and num_comp at the training part's predictors
      ## alone, so a fold that kept fewer was asked for more than it had
      variant("schema_9",    function(f) { f$scoring$schema <- 9L; f }),
      ## Schema 10's final fit drew a Boruta or CARS selection of its own,
      ## which the bounds did not cover
      variant("schema_10",   function(f) { f$scoring$schema <- 10L; f }),
      variant("schema_na",   function(f) { f$scoring$schema <- NA_integer_; f }),
      variant("schema_none", function(f) { f$scoring$schema <- NULL; f }),
      variant("no_hash",     function(f) { f$scoring$data$data_hash <- NULL; f }),
      variant("no_fields",   function(f) { f$scoring$data$data_fields <- NULL; f }),
      variant("one_field",   function(f) { f$scoring$data$data_fields <- run_fp$data_fields["ids"]; f }),
      ## Written before the test rows had a record
      variant("no_test_fields", function(f) { f$scoring$data$test_fields <- NULL; f }),
      variant("one_test_field", function(f) { f$scoring$data$test_fields <- run_fp$test_fields["ids"]; f }),
      variant("no_settings", function(f) { f$scoring$settings <- NULL; f }),
      variant("one_setting", function(f) { f$scoring$settings <- settings["seed"]; f }),
      ## Written before the seed rule: no seed_rule, and a split drawn
      ## another way, so other training rows. Dropped, not refused.
      variant("pre_rule",    function(f) {
        f$scoring$settings <- settings[names(settings) != "seed_rule"]
        other_rows(f)
      }),
      ## Drawn under another seed rule, so on another split: dropped too,
      ## whether its rows differ from this run's or not
      variant("other_rule",  function(f) {
        f$scoring$settings$seed_rule <- SEED_RULE + 1L
        other_rows(f)
      }),
      variant("other_rule_same_rows", function(f) {
        f$scoring$settings$seed_rule <- SEED_RULE + 1L
        f
      })
    )

    gated <- gate_checkpoints(candidates, scoring)

    expect_named(gated$kept, "keep")
    expect_equal(gated$n_foreign, 16L)
    expect_length(gated$refused, 0)

    ## Under the rule's own version the verdict is the schema's, before the
    ## data are compared
    other_rule <- candidates[[length(candidates) - 1L]]$file
    expect_identical(checkpoint_verdict(other_rule, scoring)$verdict, "foreign_schema")

    ## A run with no fingerprint of its own resumes nothing
    unverifiable <- gate_checkpoints(candidates[1], list(schema = SCORING_SCHEMA, settings = settings,
                                                         data = list(data_hash = NA_character_)))

    expect_length(unverifiable$kept, 0)
    expect_equal(unverifiable$n_foreign, 1L)

  })

  it("checks the fingerprint before the schema, field by field", {

    run_fp <- list(data_hash = "this", data_n_rows = 10L,
                   data_fields = list(ids = "i", outcome = "SOC"))
    run    <- list(schema = SCORING_SCHEMA, settings = NULL, data = run_fp)

    ## Written on other rows AND under an earlier schema: refused, not
    ## quietly dropped.
    other <- list(format = CHECKPOINT_FORMAT, slice = NULL,
                  scoring = list(schema = 1L, settings = NULL,
                                 data = list(data_hash = "other", data_n_rows = 10L,
                                             data_fields = list(ids = "j", outcome = "SOC"))))

    v <- checkpoint_verdict(other, run)

    expect_identical(v$verdict, "data_mismatch")
    expect_identical(v$data_differ, "ids")

    ## The same fields under another hash, as when the ids were sorted in
    ## another locale's collation: resumed, not refused.
    same <- other
    same$scoring$schema           <- SCORING_SCHEMA
    same$scoring$data$data_fields <- run_fp$data_fields

    expect_identical(checkpoint_verdict(same, run)$verdict, "keep")

  })

  it("compares the test rows' fields after the training fields, under names of their own", {

    test_fields <- list(ids = "t", outcome_values = "v", predictors = "p")
    run_fp <- list(data_hash = "this", data_n_rows = 10L, data_fields = list(ids = "i", outcome = "SOC"),
                   test_n_rows = 3L, test_fields = test_fields)
    run    <- list(schema = SCORING_SCHEMA, settings = NULL, data = run_fp)
    file   <- list(format = CHECKPOINT_FORMAT, slice = NULL, scoring = run)

    expect_identical(checkpoint_verdict(file, run)$verdict, "keep")

    ## A test row's spectrum moved: refused as a changed training row is
    moved <- file
    moved$scoring$data$test_fields$predictors <- "q"

    v <- checkpoint_verdict(moved, run)
    expect_identical(v$verdict, "data_mismatch")
    expect_identical(v$data_differ, "test_predictors")

    ## Both parts moved: the training fields first
    both <- moved
    both$scoring$data$data_fields$ids <- "j"
    expect_identical(checkpoint_verdict(both, run)$data_differ, c("ids", "test_predictors"))

  })

  it("records the current schema in the evaluation's scoring record", {

    expect_identical(ev60()$evaluation$scoring$schema, SCORING_SCHEMA)

  })

  it("on resume, re-evaluates configs whose checkpoint was scored under an earlier schema", {

    ck     <- ck_b()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    first <- ck$value$first

    ## Rewrite one per-config checkpoint as one of an earlier schema, with a
    ## value that would win if it were trusted
    f    <- file.path(tmpdir, "checkpoints", "cfg_001.rds")
    file <- with_file_cv(readRDS(f), "rpd", 999)
    file$scoring$schema <- SCORING_SCHEMA - 1L
    saveRDS(file, f)

    out <- capture.output(
      second <- suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = tmpdir, verbose = TRUE)))
    )

    expect_true(any(grepl("written under an earlier schema", out)))
    expect_false(any(metric_values(second$evaluation, "cv", "rpd") == 999))
    expect_equal(second$evaluation$best_config, first$evaluation$best_config)

  })

  it("on resume, re-evaluates configs whose checkpoint was written before the seed rule, or under another", {

    ## A checkpoint as an earlier version wrote it (no seed_rule among its
    ## settings), and one a later rule wrote: each with a split drawn another
    ## way, so its rows differ from this run's
    for (rule in list(NULL, SEED_RULE + 1L)) {

      ck     <- ck_b()
      obj    <- ck$value$obj
      tmpdir <- ck$dir

      f    <- file.path(tmpdir, "checkpoints", "cfg_001.rds")
      file <- with_file_cv(readRDS(f), "rpd", 999)
      file$scoring$settings$seed_rule       <- rule
      file$scoring$data$data_hash           <- "0000deadbeef"
      file$scoring$data$data_fields$ids     <- "0000deadbeef"
      saveRDS(file, f)

      out <- capture.output(
        second <- suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = tmpdir, verbose = TRUE)))
      )

      info <- if (is.null(rule)) "no seed_rule" else paste("seed_rule", rule)
      expect_true(any(grepl("Dropped 1 checkpoint written under an earlier schema", out, fixed = TRUE)), info = info)
      expect_false(any(metric_values(second$evaluation, "cv", "rpd") == 999), info = info)
      expect_identical(second$evaluation$scoring$settings$seed_rule, as.double(SEED_RULE), info = info)

    }

  })

  it("prints the checkpoint notes inside the tree, under the Configs line (#91)", {

    ck     <- ck_b()
    obj    <- ck$value$obj
    tmpdir <- ck$dir
    ckpt   <- file.path(tmpdir, "checkpoints")

    ## cfg_002 rewritten as a checkpoint of an earlier schema, and a copy of
    ## cfg_001 filed under a config the grid does not have
    file <- readRDS(file.path(ckpt, "cfg_002.rds"))
    file$scoring$schema <- SCORING_SCHEMA - 1L
    saveRDS(file, file.path(ckpt, "cfg_002.rds"))

    elsewhere <- readRDS(file.path(ckpt, "cfg_001.rds"))
    elsewhere$slice <- relabel_configs(elsewhere$slice, "cfg_001", "cfg_009")
    saveRDS(elsewhere, file.path(ckpt, "cfg_009.rds"))

    ## Resume, stopping at the first config the run has to evaluate
    out <- utils::capture.output(
      testthat::with_mocked_bindings(
        tryCatch(
          suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = tmpdir, verbose = TRUE))),
          header_rendered = function(e) NULL
        ),
        evaluate_single_config = function(...) rlang::abort("stop", class = "header_rendered"),
        .package = "horizons"
      )
    )

    header  <- grep("┌ Evaluation", out, fixed = TRUE)
    configs <- grep("│  Configs: ", out, fixed = TRUE)

    expect_length(header, 1L)
    expect_true(configs > header)
    expect_identical(out[configs + 0:2], c(
      "│  Configs: 2 total (1 from checkpoint)",
      "│  Dropped 1 checkpoint for a configuration not in this grid",
      "│  Dropped 1 checkpoint written under an earlier schema (will be re-evaluated)"
    ))

    ## The loaded count is the Configs line's; its own line printed above
    ## the header
    expect_false(any(grepl("checkpointed results", out, fixed = TRUE)))

  })

})

## =========================================================================
## Checkpoint data provenance (2026-09-21)
## =========================================================================
## A dry run and a real run sharing one output_dir used to resume each
## other's results, because checkpoints are keyed by config_id alone.

describe("eval_data_fingerprint()", {

  it("hashes the id column, invariant to row order", {

    df <- tibble::tibble(sample_id = c("c", "a", "b"), x = 1:3)
    rm <- tibble::tibble(variable = c("sample_id", "x"),
                         role     = c("id", "predictor"))

    fp1 <- eval_data_fingerprint(df, rm)
    fp2 <- eval_data_fingerprint(df[c(3, 1, 2), ], rm)

    expect_identical(fp1$data_hash, fp2$data_hash)
    expect_identical(fp1$data_n_rows, 3L)

  })

  it("changes when the row set changes", {

    rm <- tibble::tibble(variable = "sample_id", role = "id")

    a <- eval_data_fingerprint(tibble::tibble(sample_id = c("a", "b")), rm)
    b <- eval_data_fingerprint(tibble::tibble(sample_id = c("a", "c")), rm)

    expect_false(identical(a$data_hash, b$data_hash))

  })

  it("changes when the outcome changes on the same rows", {

    df <- tibble::tibble(sample_id = c("a", "b"), clay = c(1, 2), oc = c(3, 4))

    clay <- eval_data_fingerprint(
      df,
      tibble::tibble(variable = c("sample_id", "clay", "oc"),
                     role     = c("id", "outcome", "response"))
    )

    oc <- eval_data_fingerprint(
      df,
      tibble::tibble(variable = c("sample_id", "clay", "oc"),
                     role     = c("id", "response", "outcome"))
    )

    ## generate_config_id() does not hash the outcome, so without this the two
    ## runs share config ids AND a fingerprint.
    expect_false(identical(clay$data_hash, oc$data_hash))

    ## The outcome's role-map row is one of the rows that shape a row
    expect_setequal(compare_record(clay$data_fields, oc$data_fields)$differ,
                    c("outcome", "roles", "outcome_values"))

  })

  it("gives the fingerprint it always has whatever the session's serialization version", {

    ## digest() serializes under options(serializeVersion = ), which would
    ## make a resume read its own checkpoints as another run's data
    rm <- tibble::tibble(variable = c("sample_id", "wn_1", "y"), role = c("id", "predictor", "outcome"))
    df <- tibble::tibble(sample_id = c("c", "a", "b"), wn_1 = c(1, 2, 3), y = c(7, 8, 9))

    expect_identical(withr::with_options(list(serializeVersion = 3L), eval_data_fingerprint(df, rm)),
                     eval_data_fingerprint(df, rm))

  })

  it("returns NA when no identifier column is available", {

    fp <- eval_data_fingerprint(tibble::tibble(x = 1:3), NULL)

    expect_identical(fp$data_hash, NA_character_)
    expect_identical(fp$data_n_rows, 3L)
    expect_null(fp$data_fields)

  })

  ## The hash covers the ids and the outcome name only; the fields cover the
  ## values on those rows (#42).
  roles_xy <- tibble::tibble(variable = c("sample_id", "wn_1", "wn_2", "y"),
                             role     = c("id", "predictor", "predictor", "outcome"))
  df_xy    <- tibble::tibble(sample_id = c("c", "a", "b"), wn_1 = c(1, 2, 3),
                             wn_2 = c(4, 5, 6), y = c(7, 8, 9))

  it("records the value fields, invariant to row order", {

    fp1 <- eval_data_fingerprint(df_xy, roles_xy)
    fp2 <- eval_data_fingerprint(df_xy[c(2, 3, 1), ], roles_xy)

    expect_named(fp1$data_fields, c("outcome", "ids", "roles", "outcome_values",
                                    "predictors"))
    expect_identical(fp1$data_fields$outcome, "y")
    expect_identical(fp1$data_fields, fp2$data_fields)

  })

  it("records the same fields whatever the session's collation", {

    ## Radix order puts "A" before "a"; a locale's collation puts "a" first
    mixed <- df_xy
    mixed$sample_id <- c("b", "A", "a")

    in_c <- withr::with_collate("C", eval_data_fingerprint(mixed, roles_xy)$data_fields)

    suppressWarnings(withr::local_collate("en_US.UTF-8"))
    skip_if(identical(sort(mixed$sample_id), sort(mixed$sample_id, method = "radix")),
            "no locale here that collates case apart from radix order")

    expect_identical(eval_data_fingerprint(mixed, roles_xy)$data_fields, in_c)

  })

  it("changes only the predictor field when the spectra change on the same ids", {

    spectra <- df_xy
    spectra$wn_1 <- spectra$wn_1 + 0.001

    cmp <- compare_record(eval_data_fingerprint(spectra, roles_xy)$data_fields,
                          eval_data_fingerprint(df_xy, roles_xy)$data_fields)

    expect_identical(cmp$differ, "predictors")
    expect_identical(eval_data_fingerprint(spectra, roles_xy)$data_hash,
                     eval_data_fingerprint(df_xy, roles_xy)$data_hash)

  })

  it("changes only the outcome-values field when the outcome is rescaled under its name", {

    rescaled   <- df_xy
    rescaled$y <- rescaled$y * 10

    cmp <- compare_record(eval_data_fingerprint(rescaled, roles_xy)$data_fields,
                          eval_data_fingerprint(df_xy, roles_xy)$data_fields)

    expect_identical(cmp$differ, "outcome_values")

  })

  it("changes the roles field when a column changes role", {

    roles_meta <- roles_xy
    roles_meta$role[roles_meta$variable == "wn_2"] <- "meta"

    cmp <- compare_record(eval_data_fingerprint(df_xy, roles_meta)$data_fields,
                          eval_data_fingerprint(df_xy, roles_xy)$data_fields)

    expect_setequal(cmp$differ, c("roles", "predictors"))

  })

  it("ignores roles that never reach the model: a sibling response or a meta column", {

    wider <- df_xy
    wider$clay <- c(1, 2, 3)
    wider$note <- c("p", "q", "r")

    roles_wider <- rbind(roles_xy,
                         tibble::tibble(variable = c("clay", "note"),
                                        role     = c("response", "meta")))

    expect_identical(eval_data_fingerprint(wider, roles_wider)$data_fields,
                     eval_data_fingerprint(df_xy, roles_xy)$data_fields)

  })

  it("is unchanged for an object with nothing masked: the hashes are the ones from before the masked role", {

    ## Pinned at the commit before the masked role, so checkpoints written
    ## then still resume
    fp <- eval_data_fingerprint(df_xy, roles_xy)

    expect_identical(fp$data_hash, "fff9c38278348879f5cec36963a9ac37")
    expect_identical(fp$data_fields, list(outcome        = "y",
                                          ids            = "44d916ee3f07c5bb",
                                          roles          = "8cc0a7cea12a3bce",
                                          outcome_values = "b6f20ea623194e83",
                                          predictors     = "753447db92c5cbbb"))

  })

  it("hashes the test rows by the training rows' rule, leaving the training fields as they were", {

    fp   <- eval_data_fingerprint(df_xy, roles_xy)
    test <- test_rows_fingerprint(df_xy, roles_xy)

    ## The training fields as they were before the test rows had a record
    value_fields <- list(ids = "44d916ee3f07c5bb", outcome_values = "b6f20ea623194e83",
                         predictors = "753447db92c5cbbb")
    expect_identical(fp$data_fields[names(value_fields)], value_fields)

    ## The same rows as test rows hash to the same values, in any row order
    expect_identical(test, list(test_n_rows = 3L, test_fields = value_fields))
    expect_identical(test_rows_fingerprint(df_xy[c(2, 3, 1), ], roles_xy), test)

    ## No identifier column: nothing to compare
    expect_null(test_rows_fingerprint(tibble::tibble(x = 1:3), NULL)$test_fields)

  })

  it("reads a masked column's values and role, which reach the model through the windows beside it", {

    masked_xy <- roles_xy
    masked_xy$role[masked_xy$variable == "wn_2"] <- "masked"

    base <- eval_data_fingerprint(df_xy, masked_xy)$data_fields

    ## A column whose role flips from predictor to masked
    flipped <- compare_record(base, eval_data_fingerprint(df_xy, roles_xy)$data_fields)
    expect_identical(flipped$differ, "roles")

    ## A masked column's values
    moved      <- df_xy
    moved$wn_2 <- moved$wn_2 + 1
    changed    <- compare_record(eval_data_fingerprint(moved, masked_xy)$data_fields, base)
    expect_identical(changed$differ, "predictors")

  })

})

## A condition's message on one line: cli wraps at the console width, so a
## phrase can straddle a line break.
flat_message <- function(err) {
  gsub("\\s+", " ", paste(conditionMessage(err), collapse = " "))
}

describe("evaluate() - checkpoint data provenance", {

  it("records the fingerprint and settings once, as the scoring record on the evaluation, in each checkpoint and in the manifest", {

    ck     <- ck_a()
    tmpdir <- ck$dir

    res     <- ck$value$first
    scoring <- res$evaluation$scoring

    expect_false(is.na(scoring$data$data_hash))
    expect_identical(scoring$data$data_n_rows, res$evaluation$n_train)

    manifest <- readRDS(file.path(tmpdir, "eval_manifest.rds"))
    expect_identical(manifest$schema_version, 8L)
    expect_identical(manifest$scoring, scoring)
    expect_false(any(c("scoring_schema", "data_hash", "data_n_rows", "data_fields", "settings") %in%
                       names(manifest)))

    ## Each configuration's id, in the grid's order (its cost: the test
    ## below)
    expect_identical(manifest$config_ids, c("cfg_001", "cfg_002"))

    expect_identical(scoring$settings,
                     eval_settings(cv_folds = 3L, grid_size = 2L,
                                   bayesian_iter = 0L,
                                   ## horizons' default ranges, in the
                                   ## record's text, and the stopping rule
                                   tune_ranges = "committees 1 to 25; num_comp 1 to 30",
                                   ## and the weight budget, at its default
                                   max_weights = 10000,
                                   no_improve = 10L,
                                   ## the metric that chose each row's
                                   ## hyperparameters, at its default
                                   metric = "rmse",
                                   prune = FALSE,
                                   prune_threshold = NA_real_, seed = 42L,
                                   seed_rule = SEED_RULE,
                                   ## configure()'s recipe settings (#62), at
                                   ## the defaults an unconfigured record runs
                                   sg_window = 9L, pca_threshold = 0.995,
                                   ## and its outcome range (#76), likewise
                                   outcome_range = c(0, Inf),
                                   ## no response trim requested (#77)
                                   response_threshold = NA_real_,
                                   ## the test and training metrics scored
                                   ## under the response bound
                                   response_bound = TRUE,
                                   ## and isolation, since the grid fits
                                   ## cubist
                                   isolate = TRUE))

    ## Each checkpoint carries the run's record, beside its format and the
    ## configuration's slice
    file <- readRDS(file.path(tmpdir, "checkpoints", "cfg_001.rds"))
    expect_identical(names(file), c("format", "slice", "scoring"))
    expect_identical(file$format, CHECKPOINT_FORMAT)
    expect_identical(file$scoring, scoring)
    expect_identical(scoring$data$data_fields$outcome, "SOC")

  })

  it("records each configuration's expected cost for the monitor in the grid's order, not the order they start in", {

    ## plsr before rf in the grid, and rf's cost the larger, so a record in
    ## the order they start would differ. Read once the manifest is written,
    ## before any configuration runs.
    obj <- make_eval_object(n_configs = 2)
    obj$config$configs$model <- c("plsr", "rf")
    dir <- withr::local_tempdir()

    local_mocked_bindings(evaluate_single_config = function(...) rlang::abort("stop", class = "manifest_written"))
    tryCatch(suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir, verbose = FALSE))),
             manifest_written = function(e) NULL)

    manifest <- readRDS(file.path(dir, "eval_manifest.rds"))
    rows     <- manifest$scoring$data$data_n_rows

    ## Each cell times the rows over the grid's, raised to its model's
    ## exponent
    expected <- c(CONFIG_COST_SECONDS[["plsr/none"]] * (rows / CONFIG_ROWS_REF)^CONFIG_ROW_EXPONENT[["plsr"]],
                  CONFIG_COST_SECONDS[["rf/none"]] * (rows / CONFIG_ROWS_REF)^CONFIG_ROW_EXPONENT[["rf"]])

    expect_lt(expected[[1]], expected[[2]])
    expect_identical(manifest$config_ids, c("cfg_001", "cfg_002"))
    expect_equal(manifest$config_cost, expected)

  })

  it("aborts when the same output_dir is resumed on a different row set", {

    ## CK-A's object has 40 rows
    tmpdir <- ck_a()$dir

    expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      class = "horizons_error_input"
    )

    err <- tryCatch(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    msg <- flat_message(err)

    expect_match(msg, "different data")
    expect_match(msg, basename(tmpdir), fixed = TRUE)
    expect_match(msg, "different set of training samples")
    expect_match(msg, "output_dir")

    ## Another run's checkpoints, not out-of-date ones
    expect_match(msg, "or delete the checkpoints in", fixed = TRUE)
    expect_no_match(msg, "stale", fixed = TRUE)

    ## Reported from the verb the user called, not from a helper.
    expect_identical(as.character(err$call[[1]]), "evaluate")

    ## The seeds agree, so the refusal names none to pass
    expect_no_match(msg, "to resume it")

  })

  it("names the seed to pass when the checkpoints were tuned at another one", {

    ## A run that took its seed from the session draws another in a new
    ## session, so its split moves and the checkpoints are refused as written
    ## on other rows; the refusal says which seed resumes them
    ck <- ck_a()

    err <- tryCatch(
      suppressWarnings(evaluate(ck$value$obj, prune = FALSE, seed = 43L,
                                control = control_horizons(output_dir = ck$dir))),
      horizons_error_input = function(e) e
    )

    msg <- flat_message(err)

    expect_match(msg, "different data")
    expect_match(msg, "Pass `seed = 42` to resume it.", fixed = TRUE)

  })

  it("aborts when the same rows are re-run under a different outcome", {

    ck     <- ck_a()
    tmpdir <- ck$dir

    ## Same rows, same config ids, different response. Only the outcome name
    ## differs, which is the collision generate_config_id() cannot see.
    obj_soc <- ck$value$obj

    obj_clay <- obj_soc
    names(obj_clay$data$analysis)[names(obj_clay$data$analysis) == "SOC"] <- "clay"
    obj_clay$data$role_map$variable[obj_clay$data$role_map$variable == "SOC"] <- "clay"

    err <- tryCatch(
      suppressWarnings(evaluate(obj_clay, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")

    ## Named, not two opaque hashes.
    msg <- flat_message(err)
    expect_match(msg, "computed for outcome SOC; this run models clay")
    expect_match(msg, "one `output_dir` per outcome")

  })

  ## The same samples with other values used to resume, because the hash
  ## covers the ids and the outcome name only (#42).
  refuses_on <- function(edit) {

    ## Twelve predictors (CK-C), so demoting one still leaves the spectrum
    ## wider than the default window of 9 and evaluate()'s window check (#62)
    ## does not refuse ahead of the checkpoint gate under test.
    ck     <- ck_c(.env = parent.frame())
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    tryCatch(
      suppressWarnings(evaluate(edit(obj), prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

  }

  it("aborts when the spectra change on the same samples", {

    err <- refuses_on(function(o) {
      o$data$analysis$wn_4000 <- o$data$analysis$wn_4000 + 0.01
      o
    })

    expect_s3_class(err, "horizons_error_input")
    msg <- flat_message(err)
    expect_match(msg, "different predictor values")
    expect_no_match(msg, "different outcome values")

  })

  it("aborts when the outcome is rescaled under the same name", {

    err <- refuses_on(function(o) {
      o$data$analysis$SOC <- o$data$analysis$SOC * 10
      o
    })

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err),
                 "different outcome values")

  })

  it("aborts when a predictor changes role", {

    err <- refuses_on(function(o) {
      o$data$role_map$role[o$data$role_map$variable == "wn_3982"] <- "meta"
      ## Keep the stored count honest so the only thing wrong with this
      ## object is what the test means to exercise — evaluate()'s own
      ## fingerprint catching the role change — rather than also tripping
      ## the entry-stage validate_horizons_data() call (#24) on a stale
      ## n_predictors.
      o$data$n_predictors <- sum(o$data$role_map$role == "predictor")
      o
    })

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "role_map")

  })

  it("resumes after add_response() joins another property", {

    ## A sibling response is held out of the model (response_hold), so it
    ## cannot change what a row holds, and must not refuse the resume.
    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    first <- ck$value$first

    lab <- tibble::tibble(sample_id = obj$data$analysis$sample_id,
                          clay      = seq_len(nrow(obj$data$analysis)))
    invisible(capture.output(wider <- add_response(obj, lab, variable = "clay")))

    caught <- collect_warnings(
      evaluate(wider, prune = FALSE,
               seed = 42L, control = control_horizons(output_dir = tmpdir))
    )

    ## Nothing unusable in the store: no note of it on the log
    expect_named(caught$value$log, names(new_log()))
    expect_identical(nrow(store_notes(caught$value$log)), 0L)
    expect_equal(caught$value$evaluation$results$runtime_secs,
                 first$evaluation$results$runtime_secs)

  })

})

## =========================================================================
## The test rows' record
## =========================================================================
## A configuration's test metrics are computed on the test rows, which no
## fold reads, so the training fingerprint alone let a changed test row
## resume with the test metrics of the old one.

describe("evaluate() - the test rows' record", {

  ## CK-A's object with one test row's value of `column` moved by `by`. The
  ## split is drawn on the outcome's strata and the folds on the training
  ## rows, so a small move keeps both.
  move_row <- function(obj, first, column, by, part = rsample::testing) {
    id <- part(first$evaluation$split)$sample_id[1]
    at <- obj$data$analysis$sample_id == id
    obj$data$analysis[[column]][at] <- obj$data$analysis[[column]][at] + by
    obj
  }

  ## The refusal's message on one line, or "" when the run went on
  refusal_of <- function(expr) {
    tryCatch({
      expr
      ""
    }, horizons_error_input = function(e) flat_message(e))
  }

  first_predictor <- function(obj) obj$data$role_map$variable[obj$data$role_map$role == "predictor"][1]

  it("refuses a resume after a test row's spectrum changes, naming the test samples, and runs nothing", {

    ck    <- ck_a()
    obj   <- ck$value$obj
    first <- ck$value$first

    moved <- move_row(obj, first, first_predictor(obj), 0.01)

    ran <- 0L
    local_mocked_bindings(evaluate_single_config = function(...) {
      ran <<- ran + 1L
      rlang::abort("a configuration ran", class = "ran_a_configuration")
    })

    msg <- refusal_of(suppressWarnings(evaluate(moved, prune = FALSE, seed = 42L,
                                                control = control_horizons(output_dir = ck$dir))))

    expect_match(msg, "were written on different data", fixed = TRUE)
    expect_match(msg, "different predictor values for the same test samples", fixed = TRUE)
    expect_match(msg, "would report test-set metrics computed on other test rows", fixed = TRUE)

    ## The training rows and the split are as they were
    expect_no_match(msg, "training samples", fixed = TRUE)
    expect_no_match(msg, "different set of test samples", fixed = TRUE)
    expect_no_match(msg, "tuned on the wrong rows", fixed = TRUE)

    expect_identical(ran, 0L)

  })

  it("refuses a resume after a test row's outcome value changes without moving the split, naming the test samples' outcome values", {

    ck    <- ck_a()
    obj   <- ck$value$obj
    first <- ck$value$first

    msg <- refusal_of(suppressWarnings(evaluate(move_row(obj, first, "SOC", 1e-6), prune = FALSE, seed = 42L,
                                                control = control_horizons(output_dir = ck$dir))))

    expect_match(msg, "different outcome values for the same test samples", fixed = TRUE)
    expect_no_match(msg, "different predictor values", fixed = TRUE)
    expect_no_match(msg, "different set of", fixed = TRUE)

  })

  it("evaluates again a checkpoint written without the test rows' record, rather than refusing it", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    first  <- ck$value$first
    path   <- file.path(ck$dir, "checkpoints", "cfg_001.rds")

    file <- readRDS(path)
    file$scoring$data$test_n_rows <- NULL
    file$scoring$data$test_fields <- NULL
    saveRDS(file, path)

    template <- first$evaluation$results[1, ]
    ran      <- character(0)
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      mock_eval_row(template, config_row$config_id, "success")
    })

    again <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                       control = control_horizons(output_dir = ck$dir)))

    expect_identical(ran, "cfg_001")
    expect_identical(readRDS(path)$scoring, again$evaluation$scoring)

  })

  it("keys the fold preparations by the training rows alone, so a changed test row moves none", {

    ck    <- ck_a()
    first <- ck$value$first

    ## A feature selection, so each fold has a preparation to key
    obj <- ck$value$obj
    obj$config$configs$feature_selection <- "correlation"

    real  <- fold_prep_units
    files <- list()
    local_mocked_bindings(fold_prep_units = function(...) {
      files[[length(files) + 1L]] <<- fold_unit_files(real(...))
      rlang::abort("listed", class = "fold_units_listed")
    })

    list_units <- function(o) {
      tryCatch(suppressWarnings(evaluate(o, prune = FALSE, seed = 42L, control = control_horizons(verbose = FALSE))),
               fold_units_listed = function(e) NULL)
    }

    predictor <- first_predictor(obj)
    list_units(obj)
    list_units(move_row(obj, first, predictor, 0.01))
    list_units(move_row(obj, first, predictor, 0.01, part = rsample::training))

    expect_length(files, 3L)
    expect_gt(length(files[[1]]), 0L)
    expect_identical(files[[2]], files[[1]])

    ## A training row's value does move them
    expect_false(identical(files[[3]], files[[1]]))

  })

})

## =========================================================================
## One checkpoint store (#42)
## =========================================================================
## One file per config under checkpoints/, named by its config id, is the
## store; a file counts only for the config its name says.

describe("evaluate() - one checkpoint store (#42)", {

  it("notes a per-config file it cannot read, without warning, and re-evaluates that config", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    writeLines("not an rds file", file.path(tmpdir, "checkpoints", "cfg_001.rds"))

    ## Only time is lost, so it is a note on the log and a line in the tree
    out <- utils::capture.output(warns <- testthat::capture_warnings(
      second <- evaluate(obj, prune = FALSE, seed = 42L,
                         control = control_horizons(output_dir = tmpdir, verbose = TRUE))
    ))

    ## (rsample's notes on the small strata are not under test)
    expect_false(any(grepl("cfg_001.rds", warns, fixed = TRUE)))
    note <- store_notes(second$log)
    expect_identical(nrow(note), 1L)
    expect_identical(note$ids[[1]], "checkpoints/cfg_001.rds")
    expect_match(note$message, "1 file in .* could not be used as a checkpoint, so its configuration was evaluated again.")
    expect_match(note$message, "checkpoints/cfg_001.rds: ", fixed = TRUE)
    expect_true(any(grepl("Could not use checkpoints/cfg_001.rds: .* \\(will be re-evaluated\\)$", out)))
    expect_setequal(second$evaluation$results$config_id, c("cfg_001", "cfg_002"))

    ## Re-evaluated and rewritten, so the next resume can read it.
    expect_identical(readRDS(file.path(tmpdir, "checkpoints", "cfg_001.rds"))$slice$results$config_id,
                     "cfg_001")

  })

  it("never lets a stray file stand in for a config's own file", {

    skip_unless_slow_tier()

    ## A stray row file named like a temp file sorts ahead of most model
    ## prefixes, so a reader taking the first row per config would let it
    ## shadow the real file (review finding, #42). Config ids with a model
    ## prefix reproduce the order.
    obj <- make_eval_object(n_configs = 2)
    obj$config$configs$config_id <- c("rf_001", "rf_002")
    tmpdir <- withr::local_tempdir()

    suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir)))

    real     <- readRDS(file.path(tmpdir, "checkpoints", "rf_001.rds"))
    leftover <- with_file_cv(real, "rpd", 999)      # a valid checkpoint, made to win
    saveRDS(leftover, file.path(tmpdir, "checkpoints", "file1a2b3c.rds"))

    expect_identical(
      list.files(file.path(tmpdir, "checkpoints"))[1], "file1a2b3c.rds"
    )

    second <- suppressWarnings(
      evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))
    )

    expect_equal(metric_of(second$evaluation, "rpd", "cv", "rf_001"), file_cv(real, "rpd"))

    note <- store_notes(second$log)$message
    expect_length(note, 1L)
    expect_true(grepl("file1a2b3c.rds: holds config rf_001; not a checkpoint name",
                      note, fixed = TRUE))

  })

  it("reads the format marker first: this format's file whole, a marked file of another format as that format, and anything else as unreadable", {

    dir   <- withr::local_tempdir()
    write <- function(x) {
      f <- tempfile(tmpdir = dir, fileext = ".rds")
      saveRDS(x, f)
      f
    }

    slice <- mock_eval_row(tibble::tibble(outcome = "SOC"), "cfg_001", "success")
    file  <- list(format = CHECKPOINT_FORMAT, slice = slice, scoring = list(schema = SCORING_SCHEMA))

    expect_identical(read_checkpoint_file(write(file)),
                     list(file = file, format = CHECKPOINT_FORMAT, id = "cfg_001", error = NULL))

    ## 0.13.0 and earlier wrote the one-row result with no marker: format 1,
    ## named by the configuration it holds
    row <- tibble::tibble(config_id = "cfg_001", status = "success")
    expect_identical(read_checkpoint_file(write(row)),
                     list(file = NULL, format = 1L, id = "cfg_001", error = NULL))

    ## A later format is that format, whatever else it holds
    expect_identical(read_checkpoint_file(write(list(format = CHECKPOINT_FORMAT + 1L, rows = "whatever"))),
                     list(file = NULL, format = CHECKPOINT_FORMAT + 1L, id = NA_character_, error = NULL))

    ## Two rows, a list with no marker, a row with no config_id, and a
    ## marker that is not a whole number
    for (bad in list(rbind(row, row), as.list(row), row["status"], list(format = "2", slice = slice))) {
      expect_identical(read_checkpoint_file(write(bad)),
                       list(file = NULL, format = NA_integer_, id = NA_character_,
                            error = "not a checkpoint: it has no format marker"))
    }

    ## This format's marker on a file without the configuration's tables
    expect_match(read_checkpoint_file(write(list(format = CHECKPOINT_FORMAT, slice = list())))$error,
                 paste0("marked as checkpoint format ", CHECKPOINT_FORMAT, ", but it holds no configuration's tables"),
                 fixed = TRUE)

  })

  it("refuses a foreign-schema checkpoint written on other data", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    f       <- file.path(tmpdir, "checkpoints", "cfg_001.rds")
    foreign <- readRDS(f)
    ## Scored on other samples: another hash and another ids field
    foreign$scoring$schema                <- 1L
    foreign$scoring$data$data_hash        <- "0000deadbeef"
    foreign$scoring$data$data_fields$ids  <- "0000deadbeef"
    saveRDS(foreign, f)

    ## The fingerprint is checked before the schema, so the checkpoint aborts
    ## rather than being dropped silently.
    err <- tryCatch(
      suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "cfg_001.rds", fixed = TRUE)

  })

})

## =========================================================================
## A failed write to output_dir is systemic
## =========================================================================
## Every later write to the same directory would fail the same way, so the
## run stops at once with the rows so far (the razor, rule 3). The writes
## were base R's own: a read-only directory gave a warning and then an
## unclassed "cannot open the connection", and a refused rename left a
## temporary file behind and wrote nothing, without a word.

## A directory that rejects writes, for the test's duration. Running as root
## writes through the mode, which the test skips on: what the platform can do,
## not the behavior under test.
local_read_only_dir <- function(path, .env = parent.frame()) {

  Sys.chmod(path, "0555")
  withr::defer(Sys.chmod(path, "0755"), envir = .env)
  testthat::skip_if(file.access(path, 2L) == 0L, "the directory stays writable (root)")

  invisible(path)

}

describe("write_output_file()", {

  it("writes the file whole and returns NULL", {

    dir  <- withr::local_tempdir()
    path <- file.path(dir, "x.rds")

    expect_null(write_output_file(list(a = 1), path))
    expect_identical(readRDS(path), list(a = 1))
    expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")

  })

  it("returns why it could not write into a read-only directory, raising nothing", {

    dir <- local_read_only_dir(withr::local_tempdir())

    expect_no_condition(why <- write_output_file(list(a = 1), file.path(dir, "x.rds")))
    expect_match(why, "cannot open", fixed = TRUE)
    expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)

  })

  it("returns why a rename was refused, leaving no temporary file behind", {

    dir <- withr::local_tempdir()
    dir.create(file.path(dir, "x.rds"))   # a directory where the file should go

    expect_no_condition(why <- write_output_file(list(a = 1), file.path(dir, "x.rds")))
    expect_type(why, "character")
    expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "x.rds")

  })

})

describe("evaluate() - a failed write to output_dir", {

  it("stops at the first checkpoint it cannot write, naming the directory, with the rows so far, and runs nothing after", {

    ## Read the fixture before the runner is mocked (helper-memo.R)
    template <- ev60()$evaluation$results[1, ]
    ran      <- character(0)

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        ran <<- c(ran, config_row$config_id)
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    tmpdir <- withr::local_tempdir()
    store  <- file.path(tmpdir, "checkpoints")
    dir.create(store)
    dir.create(file.path(store, "cfg_001.rds"))   # the first rename is refused

    err <- expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
                                control = control_horizons(output_dir = tmpdir))),
      class = "horizons_error_systemic"
    )

    expect_identical(class(err)[1], "horizons_error_systemic")
    expect_s3_class(err, "horizons_error_run")
    expect_match(flat_message(err), "`evaluate()` could not write to", fixed = TRUE)
    expect_match(flat_message(err), store, fixed = TRUE)
    expect_match(flat_message(err), "cfg_001.rds: ", fixed = TRUE)
    expect_identical(err$results$results$config_id, "cfg_001")
    expect_identical(ran, "cfg_001")
    expect_false(any(grepl("\\.tmp$", list.files(store, all.files = TRUE))))

  })

  it("stops before any configuration when output_dir cannot be created, with the empty results table", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- character(0)

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        ran <<- c(ran, config_row$config_id)
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    parent <- local_read_only_dir(withr::local_tempdir())

    expect_no_warning(err <- expect_error(
      evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
               control = control_horizons(output_dir = file.path(parent, "run"))),
      class = "horizons_error_systemic"
    ))

    expect_match(flat_message(err), "could not write to", fixed = TRUE)
    expect_match(flat_message(err), file.path(parent, "run"), fixed = TRUE)
    ## The directory's own failure, not the manifest's after it
    expect_match(flat_message(err), "checkpoints: cannot create dir", fixed = TRUE)
    expect_identical(err$results, empty_tables("evaluation"))
    expect_identical(ran, character(0))

  })

  it("stops before any configuration when the manifest cannot be written, with the empty results table", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- character(0)

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) {
        ran <<- c(ran, config_row$config_id)
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    tmpdir <- withr::local_tempdir()
    dir.create(file.path(tmpdir, "eval_manifest.rds"))   # its rename is refused

    err <- expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
                                control = control_horizons(output_dir = tmpdir))),
      class = "horizons_error_systemic"
    )

    expect_match(flat_message(err), "eval_manifest.rds: ", fixed = TRUE)
    expect_identical(err$results, empty_tables("evaluation"))
    expect_identical(ran, character(0))
    expect_false(any(grepl("\\.tmp$", list.files(tmpdir, all.files = TRUE))))

  })

})

## =========================================================================
## Tuning-settings provenance (#42)
## =========================================================================
## The data fingerprint says which rows a checkpoint was scored on, not how it
## was tuned. Reconfiguring cv_folds or grid_size and re-running into the same
## output_dir used to resume results tuned under the old settings, silently.

describe("eval_settings()", {

  it("is invariant to integer versus double spelling", {

    expect_identical(eval_settings(grid_size = 10L, seed = 42L),
                     eval_settings(grid_size = 10, seed = 42))

  })

  it("names the settings that differ, and separates the ones a row lacks", {

    current <- eval_settings(cv_folds = 5L, grid_size = 10L, seed = 42L)
    stored  <- eval_settings(cv_folds = 5L, grid_size = 20L)

    cmp <- compare_record(stored, current)

    expect_identical(cmp$differ, "grid_size")
    expect_identical(cmp$missing, "seed")

    none <- compare_record(NULL, current)
    expect_length(none$differ, 0)
    expect_setequal(none$missing, names(current))

  })

})

describe("evaluate() - tuning-settings provenance", {

  it("records whether the response bound was applied, and refuses to resume under the other setting, naming it", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    expect_true(ck$value$first$evaluation$scoring$settings$response_bound)

    err <- tryCatch(
      suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                control = control_horizons(output_dir = tmpdir, response_bound = FALSE))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "response_bound = TRUE (this run: FALSE)", fixed = TRUE)

  })

  it("refuses to resume checkpoints tuned under a different grid_size, naming it", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    changed <- obj
    changed$config$tuning$grid_size <- obj$config$tuning$grid_size + 1L

    err <- tryCatch(
      suppressWarnings(evaluate(changed, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")

    msg <- flat_message(err)
    expect_match(msg, "grid_size")
    expect_match(msg, "settings")
    expect_match(msg, "output_dir")
    expect_match(msg, "or delete the checkpoints in", fixed = TRUE)
    expect_no_match(msg, "stale", fixed = TRUE)
    expect_identical(as.character(err$call[[1]]), "evaluate")

  })

  it("refuses a changed prune threshold while pruning, and ignores it when not", {

    ## CK-B was run with prune = TRUE, prune_threshold = 1
    ck     <- ck_b()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    expect_error(
      suppressWarnings(evaluate(obj, prune = TRUE,
                                prune_threshold = 2, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      "prune_threshold",
      class = "horizons_error_input"
    )

    ## With pruning off the threshold is never read, so it cannot have
    ## changed what a row holds. CK-A was run with prune = FALSE,
    ## prune_threshold = 1.
    ck_off <- ck_a()
    off    <- ck_off$dir

    first  <- ck_off$value$first
    second <- suppressWarnings(evaluate(obj, prune = FALSE,
                                        prune_threshold = 2, seed = 42L, control = control_horizons(output_dir = off)))

    expect_equal(second$evaluation$results$runtime_secs,
                 first$evaluation$results$runtime_secs)

  })

  it("refuses to resume under another metric, naming it, and resumes under the same, reporting nothing unreadable", {

    ## CK-A was tuned and ranked by the default metric, rmse
    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir

    first <- ck$value$first
    expect_identical(first$evaluation$scoring$settings$metric, "rmse")

    ## The metric chose each row's hyperparameters, so a row tuned by
    ## another is another configuration's choice, refused as every setting
    ## is. The call runs inside the expectation, so a resume that should have
    ## refused fails the expectations below rather than erroring.
    err <- NULL
    expect_no_error(err <- tryCatch(
      suppressWarnings(evaluate(obj, prune = FALSE, metric = "rpd", seed = 42L,
                                control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    ))

    expect_s3_class(err, "horizons_error_input")
    expect_match(if (inherits(err, "condition")) flat_message(err) else "",
                 "metric = rmse (this run: rpd)", fixed = TRUE)

    caught <- collect_warnings(
      evaluate(obj, prune = FALSE, metric = "rmse", seed = 42L, control = control_horizons(output_dir = tmpdir))
    )
    second <- caught$value

    expect_equal(second$evaluation$results$runtime_secs,
                 first$evaluation$results$runtime_secs)
    expect_equal(second$evaluation$metric, "rmse")

    ## A clean store reports nothing unreadable: these per-config files, so
    ## the resume records no note, and a directory with no checkpoints/.
    expect_named(second$log, names(new_log()))
    expect_identical(nrow(store_notes(second$log)), 0L)

    store <- read_checkpoint_store(tmpdir)
    expect_length(store$files, 2L)
    expect_length(store$unreadable, 0L)

    empty <- read_checkpoint_store(withr::local_tempdir())
    expect_length(empty$files, 0L)
    expect_length(empty$unreadable, 0L)

  })

  ## configure()'s recipe settings (#62) are object-level, so the config id
  ## does not carry them; the settings record is what keeps a run with another
  ## window from resuming rows built with the old one.

  it("refuses to resume checkpoints built with a different sg_window or pca_threshold, naming it", {

    ## CK-D was run with no recipe record, which stamps the same settings as
    ## this one (checked when CK-D is built)
    ck     <- ck_d()
    obj    <- ck$value$obj
    obj$config$recipe <- list(sg_window = 9L, pca_threshold = 0.995)
    tmpdir <- ck$dir

    wider <- obj
    wider$config$recipe$sg_window <- 11L

    err <- tryCatch(
      suppressWarnings(evaluate(wider, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "sg_window")
    expect_match(flat_message(err), "settings")

    tighter <- obj
    tighter$config$recipe$pca_threshold <- 0.9

    expect_error(
      suppressWarnings(evaluate(tighter, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir))),
      "pca_threshold",
      class = "horizons_error_input"
    )

  })

  ## Isolation decides cubist's neighbor cutoff, and so its scores, so a grid
  ## that fits cubist records it; another grid does not, and resumes across
  ## a change of it.

  it("refuses to resume a grid with cubist under the other isolate setting, naming it, and evaluates again a row that does not record it", {

    ## CK-A's grid fits rf and cubist, each cubist fit in a process of its own
    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir
    first  <- ck$value$first

    expect_identical(first$evaluation$scoring$settings$isolate, TRUE)

    err <- tryCatch(
      suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                control = control_horizons(output_dir = tmpdir, isolate = FALSE))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "isolate = TRUE (this run: FALSE)", fixed = TRUE)

    ## Rows written before isolation was recorded are evaluated again, as a
    ## row missing any setting is
    for (f in list.files(file.path(tmpdir, "checkpoints"), full.names = TRUE)) {
      file <- readRDS(f)
      file$scoring$settings$isolate <- NULL
      saveRDS(file, f)
    }

    template <- first$evaluation$results[1, ]
    ran      <- character(0)
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      mock_eval_row(template, config_row$config_id, "success")
    })

    again <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir)))

    expect_setequal(ran, obj$config$configs$config_id)

    ## The configurations evaluated again are checkpointed with the setting
    rewritten <- list.files(file.path(tmpdir, "checkpoints"), full.names = TRUE)
    expect_length(rewritten, length(ran))
    for (f in rewritten) expect_identical(readRDS(f)$scoring$settings$isolate, TRUE, label = basename(f))

  })

  it("refuses to resume checkpoints tuned over other ranges or under another weight budget, naming them, and evaluates again a row that does not record them", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir
    first  <- ck$value$first

    expect_identical(unique(first$evaluation$scoring$settings$tune_ranges),
                     "committees 1 to 25; num_comp 1 to 30")

    changed <- obj
    changed$config$tuning$ranges <- merge_ranges(list(committees = c(1, 8)))

    err <- tryCatch(
      suppressWarnings(evaluate(changed, prune = FALSE, seed = 42L,
                                control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err),
                 "tune_ranges = committees 1 to 25; num_comp 1 to 30 (this run: committees 1 to 8; num_comp 1 to 30)",
                 fixed = TRUE)

    ## The weight budget the same way, though no configuration here is an
    ## mlp: every row records it, as every row records the ranges
    expect_identical(first$evaluation$scoring$settings$max_weights, 10000)

    budget <- obj
    budget$config$tuning$max_weights <- 20

    err <- tryCatch(
      suppressWarnings(evaluate(budget, prune = FALSE, seed = 42L,
                                control = control_horizons(output_dir = tmpdir))),
      horizons_error_input = function(e) e
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(flat_message(err), "max_weights = 10000 (this run: 20)", fixed = TRUE)

    ## Rows written before the ranges were recorded are evaluated again, as
    ## a row missing any setting is
    for (f in list.files(file.path(tmpdir, "checkpoints"), full.names = TRUE)) {
      file <- readRDS(f)
      file$scoring$settings$tune_ranges <- NULL
      saveRDS(file, f)
    }

    template <- first$evaluation$results[1, ]
    ran      <- character(0)
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      mock_eval_row(template, config_row$config_id, "success")
    })

    again <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir)))

    expect_setequal(ran, obj$config$configs$config_id)

  })

  it("refuses to resume checkpoints searched under another no_improve, naming it, and evaluates again a row that does not record it", {

    ck     <- ck_a()
    obj    <- ck$value$obj
    tmpdir <- ck$dir
    first  <- ck$value$first

    expect_identical(first$evaluation$scoring$settings$no_improve, 10)

    for (other in list(3L, FALSE)) {

      err <- tryCatch(
        suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                  control = control_horizons(output_dir = tmpdir, no_improve = other))),
        horizons_error_input = function(e) e
      )

      expect_s3_class(err, "horizons_error_input")
      expect_match(flat_message(err), paste0("no_improve = 10 (this run: ", other, ")"), fixed = TRUE)

    }

    for (f in list.files(file.path(tmpdir, "checkpoints"), full.names = TRUE)) {
      file <- readRDS(f)
      file$scoring$settings$no_improve <- NULL
      saveRDS(file, f)
    }

    template <- first$evaluation$results[1, ]
    ran      <- character(0)
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      mock_eval_row(template, config_row$config_id, "success")
    })

    again <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir)))

    expect_setequal(ran, obj$config$configs$config_id)

  })

  it("records no isolate setting for a grid that fits no isolated model, which resumes across a change of it", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- character(0)
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      ran <<- c(ran, config_row$config_id)
      mock_eval_row(template, config_row$config_id, "success")
    })

    obj <- make_eval_object(n = 60, n_configs = 2)
    obj$config$configs$model <- c("rf", "plsr")
    tmpdir <- withr::local_tempdir()

    first <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                       control = control_horizons(output_dir = tmpdir, isolate = FALSE)))
    expect_false("isolate" %in% names(first$evaluation$scoring$settings))
    expect_length(ran, 2L)

    resumed <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(output_dir = tmpdir)))
    expect_length(ran, 2L)
    expect_identical(resumed$evaluation$results$config_id, first$evaluation$results$config_id)

  })

})


## =========================================================================
## The Bayesian budget per tuned parameter
## =========================================================================

describe("evaluate() - the Bayesian budget per tuned parameter", {

  it("says in the tree which models' searches the budget raises", {

    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      mock_eval_row(template, config_row$config_id, "success")
    })

    obj <- make_eval_object(n = 60, n_configs = 2)
    obj$config$configs$model        <- c("rf", "xgboost")
    obj$config$tuning$bayesian_iter <- 3L

    out <- utils::capture.output(
      suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(verbose = TRUE)))
    )

    ## rf tunes two parameters and xgboost six, on a grid of 2
    expect_true(any(grepl("bayesian = 3 (raised to 18 for rf, 58 for xgboost: at least 10 points a tuned parameter)",
                          out, fixed = TRUE)))

  })

})


## =========================================================================
## The Bayesian search's stopping rule
## =========================================================================
## Each configuration's search row records its search's stop (bayes_stop);
## evaluate() counts them, resumed configurations included, into one line in
## the tree and one note on the log.

describe("evaluate() - the Bayesian search's stopping rule", {

  ## Slices as evaluate_single_config() returns them, each with the stop
  ## given
  stopping_rows <- function(stops) {
    template <- ev60()$evaluation$results[1, ]
    function(config_row, ...) {
      slice <- mock_eval_row(template, config_row$config_id, "success")
      slice$search$bayes_stop <- unname(stops[config_row$config_id])
      slice$search$bayes_iter <- if (is.na(slice$search$bayes_stop)) NA_integer_ else 3L
      slice
    }
  }

  line <- paste0("The Bayesian search stopped early in 1 of the 2 configurations it ran in, after 10 iterations ",
                 "without improvement; `control_horizons(no_improve = FALSE)` runs every iteration, and a larger ",
                 "number waits longer.")

  it("says how many searches the rule stopped, in the tree and once on the log, naming the override", {

    stops <- c(cfg_001 = "no_improve", cfg_002 = "completed", cfg_003 = NA)
    local_mocked_bindings(evaluate_single_config = stopping_rows(stops))

    out <- utils::capture.output(
      ev <- suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L,
                                      control = control_horizons(verbose = TRUE)))
    )

    expect_true(paste0("\u2502  ", line) %in% out)
    expect_identical(ev$evaluation$search$bayes_stop, unname(stops))

    notes <- ev$log[ev$log$verb == "evaluate" & ev$log$type == "note", ]
    expect_identical(sum(grepl("stopped early", notes$message, fixed = TRUE)), 1L)
    expect_true(line %in% notes$message)

  })

  it("says nothing when no search stopped by the rule", {

    local_mocked_bindings(evaluate_single_config = stopping_rows(c(cfg_001 = "completed", cfg_002 = NA)))

    out <- utils::capture.output(
      ev <- suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
                                      control = control_horizons(verbose = TRUE)))
    )

    expect_false(any(grepl("stopped early", out, fixed = TRUE)))
    expect_false(any(grepl("stopped early", ev$log$message, fixed = TRUE)))

  })

  it("counts the stops of the rows it resumes from checkpoints", {

    local_mocked_bindings(evaluate_single_config = stopping_rows(c(cfg_001 = "no_improve", cfg_002 = "completed")))

    obj <- make_eval_object(n = 60, n_configs = 2)
    dir <- withr::local_tempdir()
    suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    ## Every row resumed: nothing is evaluated again
    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration was evaluated again"))
    resumed <- suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    notes <- resumed$log[resumed$log$verb == "evaluate" & resumed$log$type == "note", ]
    expect_true(line %in% notes$message)

  })

})


## =========================================================================
## plsr on PCA scores
## =========================================================================
## On PCA scores every plsr count is the least-squares fit on the kept
## components (#278), so a grid that pairs them says so once, in a short line
## in the tree and the whole sentence on the log, and warns nothing: nothing
## departs from what was asked.

describe("evaluate() - plsr on PCA scores", {

  pairing_run <- function(models, selections) {
    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) {
      mock_eval_row(template, config_row$config_id, "success")
    })
    obj <- make_eval_object(n = 60, n_configs = length(models))
    obj$config$configs$model             <- models
    obj$config$configs$feature_selection <- selections
    out <- utils::capture.output(
      ev <- suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(verbose = TRUE)))
    )
    list(out = out, ev = ev)
  }

  it("words the tree's line and the log's note for one configuration and for several", {

    one <- tibble::tibble(config_id = "cfg_001", model = "plsr", feature_selection = "pca")
    two <- tibble::tibble(config_id = c("a", "b", "c"), model = c("plsr", "rf", "plsr"),
                          feature_selection = c("pca", "pca", "pca"))

    expect_identical(pls_pca_note(one)$line,
                     "plsr on PCA scores (1 configuration): least squares on the kept components, so num_comp tunes nothing")
    expect_identical(pls_pca_note(two)$line,
                     "plsr on PCA scores (2 configurations): least squares on the kept components, so num_comp tunes nothing")

    expect_identical(pls_pca_note(one)$note, paste0(
      "plsr on PCA scores (1 configuration): PLS re-projects scores PCA has already projected, so it fits ",
      "least squares on the kept components and every component count is the same model; it runs, and tunes nothing."
    ))
    expect_identical(pls_pca_note(two)$ids, c("a", "c"))
    expect_match(pls_pca_note(two)$note, "^plsr on PCA scores \\(2 configurations\\): .*; they run, and tune nothing\\.$")

  })

  it("says once, in the tree and as a note on the log naming the configurations, what plsr fits on PCA scores", {

    got  <- pairing_run(c("plsr", "plsr", "rf"), c("pca", "none", "pca"))
    said <- pls_pca_note(got$ev$config$configs)

    ### The tree's line is the short one, the log's note the whole sentence
    expect_identical(sum(grepl("plsr on PCA scores", got$out, fixed = TRUE)), 1L)
    expect_true(paste0("\u2502  ", said$line) %in% got$out)

    log   <- got$ev$log[got$ev$log$verb == "evaluate", ]
    about <- grepl("plsr on PCA scores", log$message, fixed = TRUE)
    expect_identical(sum(about), 1L)
    expect_identical(log$type[about], "note")
    expect_identical(log$message[about], said$note)
    expect_identical(log$ids[about][[1]], "cfg_001")

  })

  it("says nothing when no configuration pairs plsr with PCA", {

    got <- pairing_run(c("plsr", "rf"), c("none", "pca"))

    expect_false(any(grepl("plsr on PCA scores", got$out, fixed = TRUE)))
    expect_false(any(grepl("plsr on PCA scores", got$ev$log$message, fixed = TRUE)))

  })

})


## =========================================================================
## What the configurations report on the log
## =========================================================================

describe("evaluate() - the configurations' warnings and failures on the log", {

  ## Each slice as evaluate_single_config() returns it: its unit's records
  ## on it, a substitution warning among them, and another package's
  ## warning, which stays in its notes
  warning_runner <- function(template) {
    function(config_row, ...) {
      id    <- config_row$config_id
      slice <- mock_eval_row(template, id, "success", warnings = "Kept the grid's choice.")
      attr(slice, "unit_records") <- run_unit({
        warn_in_unit("substitution", "Kept the grid's choice.")
        warning("ranger warned")
      }, "configuration", id)$records
      slice
    }
  }

  ## The log's rows for a topic, their times aside
  topic_rows <- function(ev, topic) {
    rows <- ev$log[ev$log$topic %in% topic, ]
    rows[setdiff(names(rows), "time")]
  }

  it("lifts a configuration's horizons warning onto the log once, naming the configurations, and keeps its records in the checkpoint", {

    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = warning_runner(template))

    dir <- withr::local_tempdir()
    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
                                     control = control_horizons(output_dir = dir)))
    ev  <- got$value

    subs <- Filter(function(w) inherits(w, "horizons_warning_substitution"), got$warnings)
    expect_length(subs, 1L)
    expect_false(any(vapply(got$warnings, function(w) grepl("ranger warned", conditionMessage(w)),
                            logical(1))))

    row <- ev$log[ev$log$topic %in% "substitution", ]
    expect_identical(row$ids[[1]], c("cfg_001", "cfg_002"))
    expect_match(row$message, "Kept the grid's choice. In 2 configurations", fixed = TRUE)
    expect_identical(subs[[1]]$log, row)

    ## Not on the tables, and in the checkpoint's slice, for a resumed run
    ## to raise
    expect_null(attr(ev$evaluation$results, "unit_records"))
    expect_true("Kept the grid's choice." %in%
                  attr(readRDS(file.path(dir, "checkpoints", "cfg_001.rds"))$slice, "unit_records")$message)

  })

  it("raises a resumed configuration's warnings again, once, naming it, with the log row the first run wrote", {

    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = warning_runner(template))

    dir   <- withr::local_tempdir()
    obj   <- make_eval_object(n = 60, n_configs = 2)
    first <- collect_warnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    ## Every configuration checkpointed, so nothing runs
    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))
    again <- collect_warnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    subs <- Filter(function(w) inherits(w, "horizons_warning_substitution"), again$warnings)
    expect_length(subs, 1L)
    expect_match(conditionMessage(subs[[1]]), "Kept the grid's choice.", fixed = TRUE)

    expect_identical(topic_rows(again$value, "substitution"), topic_rows(first$value, "substitution"))
    expect_identical(again$value$evaluation$notes, first$value$evaluation$notes)

  })

  it("resumes a checkpoint that keeps no records, raising nothing for it", {

    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = warning_runner(template))

    dir <- withr::local_tempdir()
    obj <- make_eval_object(n = 60, n_configs = 2)
    suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    ## cfg_002's checkpoint as one written without its records
    path <- file.path(dir, "checkpoints", "cfg_002.rds")
    file <- readRDS(path)
    attr(file$slice, "unit_records") <- NULL
    saveRDS(file, path)

    local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"))
    again <- collect_warnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir)))

    row <- topic_rows(again$value, "substitution")
    expect_identical(row$ids[[1]], "cfg_001")
    expect_length(Filter(function(w) inherits(w, "horizons_warning_substitution"), again$warnings), 1L)

  })

  it("says which configurations failed in one partial_failure warning, with each distinct cause from their error notes", {

    template <- ev60()$evaluation$results[1, ]

    ## A failed configuration's warning is a note of its own, not a cause
    rows <- list(
      cfg_001 = mock_eval_row(template, "cfg_001", "success"),
      cfg_002 = mock_eval_row(template, "cfg_002", "failed", error = "Grid search failed: mocked {cause}",
                              warnings = "An engine warned before it failed."),
      cfg_003 = mock_eval_row(template, "cfg_003", "failed", error = "Grid search failed: mocked {cause}")
    )

    local_mocked_bindings(
      evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]]
    )

    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L))
    ev  <- got$value

    partial <- Filter(function(w) inherits(w, "horizons_warning_partial_failure"), got$warnings)
    expect_length(partial, 1L)

    row <- ev$log[ev$log$topic %in% "partial_failure", ]
    expect_identical(row$ids[[1]], c("cfg_002", "cfg_003"))
    expect_identical(row$n, 2L)
    expect_match(row$message, "2 of 3 configurations failed, so the evaluation holds the rest.",
                 fixed = TRUE)
    expect_match(row$message, "Grid search failed: mocked {cause} (cfg_002, cfg_003)", fixed = TRUE)
    expect_no_match(row$message, "An engine warned", fixed = TRUE)
    expect_true("An engine warned before it failed." %in% ev$evaluation$notes$note)

  })

  it("raises no partial_failure warning when every configuration succeeded", {

    expect_false("partial_failure" %in% ev60()$log$topic)

  })

  it("names a configuration whose Bayesian search failed in one substitution warning (#209)", {

    ## A search that cannot start. A grid of one point would do it, but
    ## configure() and the door refuse that, so tune_bayes() is made to fail
    ## (the unit's own test runs the grid of one).
    local_mocked_bindings(tune_bayes = function(...) stop("the search could not start"),
                          .package = "tune")

    obj <- make_eval_object(n = 60, n_configs = 1)
    obj$config$tuning$bayesian_iter <- 2L

    got <- collect_warnings(evaluate(obj, prune = FALSE, seed = 42L))
    ev  <- got$value

    subs <- Filter(function(w) inherits(w, "horizons_warning_substitution"), got$warnings)
    expect_length(subs, 1L)
    expect_match(conditionMessage(subs[[1]]), "The Bayesian search failed", fixed = TRUE)

    row <- ev$log[ev$log$topic %in% "substitution", ]
    expect_identical(row$ids[[1]], "cfg_001")
    expect_identical(ev$evaluation$results$status, "success")

  })

  it("stops at the first configuration's failure under debug, with its own error", {

    local_mocked_bindings(build_recipe = function(...) stop("no recipe for this config"))

    ## The configuration's own error, not a contained failure: without debug
    ## both configurations fail and the call ends in the all-failed abort
    err <- expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L,
                                                  control = control_horizons(debug = TRUE))),
                        "no recipe for this config", fixed = TRUE, class = "simpleError")
    expect_false(inherits(err, "horizons_error"))

  })

  it("keeps a failed configuration's class, and its backtrace under keep_traces", {

    local_mocked_bindings(build_recipe = function(...) stop("no recipe for this config"))

    run <- function(keep_traces) {
      suppressWarnings(tryCatch(
        evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L,
                 control = control_horizons(keep_traces = keep_traces)),
        horizons_error_all_configs_failed = function(e) e$results
      ))
    }

    kept <- error_note(run(TRUE))
    expect_identical(kept$class, "simpleError")
    expect_type(kept$trace[[1]], "character")

    expect_null(error_note(run(FALSE))$trace[[1]])

  })

})


## =========================================================================
## Stopping early: the circuit breaker and a worker's death
## =========================================================================

describe("evaluate() - the circuit breaker", {

  ## Failed rows from a mocked runner: the same failure in every
  ## configuration but for its id and a number, unless `differ` names it
  failing_runner <- function(template, ran, differ = character(0), succeed = character(0)) {
    function(config_row, ...) {
      id <- config_row$config_id
      ran$ids <- c(ran$ids, id)
      if (id %in% succeed) return(mock_eval_row(template, id, "success"))
      slice <- mock_eval_row(template, id, "failed", error = paste0(
        if (id %in% differ) "Grid search failed: " else "Recipe building failed: ",
        "no recipe for ", id, " at ", nchar(id) * 7, " rows"))
      slice$notes$class[slice$notes$type == "error"] <- "simpleError"
      slice
    }
  }

  it("stops at the third identical failure across two models, with the rows so far, checkpointing none", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))

    dir <- withr::local_tempdir()
    err <- expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 5), seed = 42L,
                                control = control_horizons(output_dir = dir))),
      class = "horizons_error_systemic"
    )

    expect_true(inherits(err, "horizons_error_run"))
    expect_identical(ran$ids, c("cfg_001", "cfg_002", "cfg_003"))
    expect_identical(err$results$results$config_id, c("cfg_001", "cfg_002", "cfg_003"))
    expect_match(conditionMessage(err), "The first 3 configurations to run all failed the same way, across 2 models",
                 fixed = TRUE)
    expect_match(conditionMessage(err), "breaker = FALSE", fixed = TRUE)
    expect_length(list.files(file.path(dir, "checkpoints")), 0L)

    ## Where the failures are, in words true for either verb's results
    expect_match(flat_message(err), "They are in this error's results field and were not checkpointed", fixed = TRUE)

    held <- list(held = as.list(1:3), cause = "boom", factors = character(0), values = list())
    fit_err <- tryCatch(abort_breaker_trip(held, tibble::tibble(config_id = "cfg_001"), 2L, verb = "fit",
                                           units = "members", checkpoints = FALSE),
                        horizons_error_systemic = function(e) e)
    expect_match(flat_message(fit_err), "`fit()` stopped rather than run the other 2.", fixed = TRUE)
    expect_match(flat_message(fit_err), "They are in this error's results field.", fixed = TRUE)
    expect_no_match(flat_message(fit_err), "checkpointed", fixed = TRUE)

  })

  it("does not stop when the identical failures share one model of the grid's, and checkpoints them at the end", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))

    ## Three on rf, then the one on cubist, which is the last
    obj <- make_eval_object(n = 60, n_configs = 4)
    obj$config$configs$model <- c("rf", "rf", "rf", "cubist")

    dir <- withr::local_tempdir()
    expect_error(suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir))),
                 class = "horizons_error_all_configs_failed")

    expect_length(ran$ids, 4L)
    expect_setequal(list.files(file.path(dir, "checkpoints")), paste0(obj$config$configs$config_id, ".rds"))

  })

  it("trips only on failures spanning two of each part the configurations vary in, whatever order they finish in", {

    obj  <- make_breaker_grid_object()
    grid <- obj$config$configs
    cars <- which(grid$feature_selection == "cars")

    ## The position in `order` at which the breaker trips on the failures of
    ## the configurations in `failing` (NA when it does not), the rest
    ## succeeding
    trips_at <- function(order, failing, configs = grid) {
      breaker <- new_breaker(3L, configs)
      for (k in seq_along(order)) {
        id      <- configs$config_id[order[k]]
        failure <- if (order[k] %in% failing) {
          list(config_id = id, class = "simpleError",
               message = paste0("Fold preparation failed: CARS found no fold for ", id))
        }
        breaker_feed(breaker, id, configs[order[k], ], failure)
        if (breaker$tripped) return(k)
      }
      NA_integer_
    }

    ## CARS's fold preparation failing: its six configurations span the
    ## three models and both preprocessing methods, but one selection, so
    ## in no order does it trip, however many finish before a success,
    ## though any three of them span two models
    rest   <- setdiff(seq_len(nrow(grid)), cars)
    orders <- list(c(cars, rest), c(rev(cars), rest), c(cars[c(1, 3, 5, 2, 4, 6)], rest), c(rest, cars))
    for (o in orders) expect_identical(trips_at(o, cars), NA_integer_)

    ## A failure every configuration shares trips, on configure()'s order at
    ## the fifth, the first of the second model, where a rule on two models
    ## alone trips too (feature selection varies fastest, the model slowest)
    everything <- seq_len(nrow(grid))
    expect_identical(trips_at(everything, everything), 5L)
    expect_identical(trips_at(c(cars, rest), everything), 7L)

    ## A part the grid has one value of is not counted: on one model, the
    ## failures need only span the selections
    one_model <- grid[grid$model == "rf", ]
    expect_identical(trips_at(seq_len(nrow(one_model)), seq_len(nrow(one_model)), one_model), 3L)

  })

  it("counts the parts of the configurations a resumed run runs, not those it resumes", {

    template <- ev60()$evaluation$results[1, ]

    ## Four models on two preprocessing methods; the four on raw are
    ## checkpointed by a first run of them alone
    obj <- make_eval_object(n = 60, n_configs = 8)
    obj$config$configs$model         <- rep(c("rf", "cubist", "plsr", "elastic_net"), 2L)
    obj$config$configs$preprocessing <- rep(c("raw", "snv"), each = 4L)
    raw <- obj$config$configs$config_id[1:4]

    first <- obj
    first$config$configs   <- obj$config$configs[1:4, ]
    first$config$n_configs <- 4L

    dir <- withr::local_tempdir()
    testthat::with_mocked_bindings(
      suppressWarnings(evaluate(first, seed = 42L, control = control_horizons(output_dir = dir))),
      evaluate_single_config = failing_runner(template, new.env(), succeed = raw)
    )

    ## Resumed on the whole grid, the four on snv fail alike: they vary in
    ## their models alone, so three across two models stop the run
    ran <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran, succeed = raw))
    err <- expect_error(suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(output_dir = dir))),
                        class = "horizons_error_systemic")

    expect_identical(ran$ids, obj$config$configs$config_id[5:7])
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "The first 3 configurations to run all failed the same way, across 3 models, so `evaluate()` stopped rather than run the other 1.",
                 fixed = TRUE)

  })

  it("says what the failures span when it stops", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))

    ## Two models and two preprocessing methods, in configure()'s order:
    ## the third is the first of the second model
    obj <- make_eval_object(n = 60, n_configs = 4)
    obj$config$configs$model         <- c("cubist", "cubist", "rf", "rf")
    obj$config$configs$preprocessing <- c("raw", "snv", "raw", "snv")

    err <- expect_error(suppressWarnings(evaluate(obj, seed = 42L)), class = "horizons_error_systemic")

    expect_identical(ran$ids, obj$config$configs$config_id[1:3])
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "The first 3 configurations to run all failed the same way, across 2 models and 2 preprocessing methods, so `evaluate()` stopped rather than run the other 1.",
                 fixed = TRUE)

  })

  it("is disarmed by a success, and the configurations it held are checkpointed then", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    written  <- character(0)
    real     <- write_checkpoint
    local_mocked_bindings(
      evaluate_single_config = failing_runner(template, ran, succeed = "cfg_003"),
      write_checkpoint       = function(slice, scoring, checkpoint_dir) {
        written <<- c(written, slice$results$config_id)
        real(slice, scoring, checkpoint_dir)
      }
    )

    dir <- withr::local_tempdir()
    ev  <- suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 5), seed = 42L,
                                     control = control_horizons(output_dir = dir)))

    expect_length(ran$ids, 5L)
    expect_identical(ev$evaluation$best_config, "cfg_003")
    expect_length(list.files(file.path(dir, "checkpoints")), 5L)

    ## Each is written once, in the order run: the held ones go with the
    ## success that disarms the breaker, and not again when the loop ends
    expect_identical(written, sprintf("cfg_%03d", 1:5))

  })

  it("is disarmed by a different failure, and is off at breaker = FALSE", {

    template <- ev60()$evaluation$results[1, ]

    ran <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran, differ = "cfg_002"))
    expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 5), seed = 42L)),
                 class = "horizons_error_all_configs_failed")
    expect_length(ran$ids, 5L)

    ran <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))
    expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 5), seed = 42L,
                                           control = control_horizons(breaker = FALSE))),
                 class = "horizons_error_all_configs_failed")
    expect_length(ran$ids, 5L)

  })

  it("does not stop when nothing is left to run: the last identical failures end in the all-failed abort, checkpointed", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))

    dir <- withr::local_tempdir()
    err <- expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L,
                                                  control = control_horizons(output_dir = dir))),
                        class = "horizons_error_all_configs_failed")

    expect_false(inherits(err, "horizons_error_systemic"))
    expect_length(ran$ids, 3L)
    expect_identical(err$results$results$config_id, c("cfg_001", "cfg_002", "cfg_003"))
    expect_length(list.files(file.path(dir, "checkpoints")), 3L)

  })

  it("ends either way in an error of the run kind carrying the rows, which the subset loop in ?evaluate catches", {

    template <- ev60()$evaluation$results[1, ]
    local_mocked_bindings(evaluate_single_config = failing_runner(template, new.env()))

    obj    <- make_eval_object(n = 60, n_configs = 5)
    caught <- lapply(list(control_horizons(), control_horizons(breaker = FALSE)), function(control) {
      tryCatch(suppressWarnings(evaluate(obj, seed = 42L, control = control)),
               horizons_error_run = function(e) e)
    })

    expect_s3_class(caught[[1]], "horizons_error_systemic")
    expect_identical(caught[[1]]$results$results$config_id, sprintf("cfg_%03d", 1:3))
    expect_s3_class(caught[[2]], "horizons_error_all_configs_failed")
    expect_identical(caught[[2]]$results$results$config_id, sprintf("cfg_%03d", 1:5))

  })

  it("waits for its limit", {

    template <- ev60()$evaluation$results[1, ]
    ran      <- new.env()
    local_mocked_bindings(evaluate_single_config = failing_runner(template, ran))

    err <- expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 6), seed = 42L,
                                                  control = control_horizons(breaker = 4L))),
                        class = "horizons_error_systemic")
    expect_length(ran$ids, 4L)
    expect_length(err$results$results$config_id, 4L)

  })

  it("holds the units it is handed, reads only the failure its caller gives, and reports the first held failure's message", {

    configs <- tibble::tibble(config_id = c("cfg_001", "cfg_002", "cfg_003"), model = c("rf", "cubist", "rf"),
                              transformation = "none", preprocessing = "raw", feature_selection = "none")
    failure <- function(id) list(config_id = id, class = "simpleError", message = paste0("Grid search failed: boom in ", id))

    breaker <- new_breaker(3L, configs)

    ## Held, whatever the unit is: the breaker reads the failure alone
    expect_identical(breaker_feed(breaker, list(unit = "first"), configs[1, ], failure("cfg_001")), list())
    expect_identical(breaker_feed(breaker, "the second's slice", configs[2, ], failure("cfg_002")), list())
    expect_identical(breaker$cause, "Grid search failed: boom in cfg_001")
    expect_false(breaker$tripped)

    ## A unit its caller says did not fail releases the held ones before it
    expect_identical(breaker_feed(breaker, "third", configs[3, ], NULL),
                     list(list(unit = "first"), "the second's slice", "third"))
    expect_false(breaker$armed)

  })

  it("counts two failures as one when they differ only in the configuration's id, numbers and spacing", {

    row <- function(id, message, class = "simpleError") {
      list(config_id = id, class = class, message = message)
    }

    ## Ids as configure() writes them: the model, the recipe and a hash
    a <- "rf_raw_none_none_a3f91c"
    b <- "cubist_snv_log_pca_0b7e2d"

    same <- breaker_key(row(a, paste0("Grid search failed: boom in ", a, " at 12  rows")))

    expect_identical(breaker_key(row(b, paste0("Grid search failed: boom in ", b, " at 15 rows"))), same)
    expect_false(identical(breaker_key(row(b, paste0("Recipe building failed: boom in ", b, " at 15 rows"))), same))
    expect_false(identical(breaker_key(row(b, paste0("Grid search failed: boom in ", b, " at 15 rows"),
                                           class = "horizons_error_run")), same))

  })

})

## The breaker on real configurations: lightgbm, rf and xgboost, two
## preprocessing methods, CARS and no selection (make_breaker_grid_object()).
## test-evaluate-parallel.R runs the same two on the configs axis.

describe("evaluate() - the circuit breaker on a grid of models, preprocessing methods and selections", {

  it("runs the grid when CARS's fold preparation fails, in the order the configs axis starts them, CARS's configurations failed and the rest scored", {

    skip_unless_slow_tier()
    skip_if_not_installed("bonsai")
    skip_if_not_installed("lightgbm")

    ## CARS's six first, as the configs axis starts them when its cells are
    ## the costliest: any three of them span two models
    obj <- make_breaker_grid_object()
    obj$config$configs <- obj$config$configs[order(obj$config$configs$feature_selection != "cars"), ]
    local_mocked_bindings(cars_folds = function(y, k) stop("CARS found no fold to score its subsets on"))

    dir  <- withr::local_tempdir()
    ev   <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                      control = control_horizons(output_dir = dir, verbose = FALSE)))
    rows   <- ev$evaluation$results
    cars   <- endsWith(rows$config_id, "_cars")
    errors <- config_errors(ev$evaluation)

    expect_identical(rows$status[cars], rep("failed", 6L))
    expect_setequal(errors$config_id, rows$config_id[cars])
    expect_length(unique(errors$error_message), 1L)
    expect_match(errors$error_message[1], "CARS found no fold to score its subsets on", fixed = TRUE)
    expect_identical(rows$status[!cars], rep("success", 6L))
    expect_length(list.files(file.path(dir, "checkpoints")), 12L)

  })

  it("stops a failure every configuration shares at the first configuration of the second model, on configure()'s order", {

    skip_unless_slow_tier()
    skip_if_not_installed("bonsai")
    skip_if_not_installed("lightgbm")

    ## Every configuration's own recipe fails, the same way but for its id;
    ## the fold preparations, built from the recipe with the response
    ## transformed, are built as ever
    real <- build_recipe
    ran  <- character(0)
    local_mocked_bindings(build_recipe = function(config_row, ..., transformed = FALSE) {
      if (isTRUE(transformed)) return(real(config_row, ..., transformed = transformed))
      ran <<- c(ran, config_row$config_id)
      stop(paste0("no recipe for ", config_row$config_id, " at ", nchar(config_row$config_id) * 7, " rows"))
    })

    obj <- make_breaker_grid_object()
    dir <- withr::local_tempdir()
    err <- expect_error(suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                                  control = control_horizons(output_dir = dir, verbose = FALSE))),
                        class = "horizons_error_systemic")

    ## lightgbm's four, then rf's first, where a rule on two models alone
    ## stops too: the selection varies fastest and the model slowest
    expect_identical(ran, obj$config$configs$config_id[1:5])
    expect_identical(err$results$results$config_id, obj$config$configs$config_id[1:5])
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "The first 5 configurations to run all failed the same way, across 2 models, 2 preprocessing methods and 2 feature selections, so `evaluate()` stopped rather than run the other 7.",
                 fixed = TRUE)
    expect_length(list.files(file.path(dir, "checkpoints")), 0L)

  })

})

## =========================================================================
## Threads on a run in this session (#114)
## =========================================================================

describe("evaluate() - threads on a run in this session (#114)", {

  ## What each configuration's spec was built with, and ranger's option as
  ## it was built
  spec_threads <- function(obj, control) {
    seen <- list()
    real <- define_model_spec
    local_mocked_bindings(define_model_spec = function(model, isolate = TRUE, threads = ENGINE_THREADS,
                                                         max_weights = DEFAULT_MAX_WEIGHTS) {
      seen[[length(seen) + 1L]] <<- list(threads = threads, option = getOption("ranger.num.threads"))
      real(model, isolate, threads, max_weights)
    })
    suppressWarnings(evaluate(obj, seed = 42L, control = control))
    seen
  }

  it("builds each configuration's spec on control_horizons(threads = ) threads, with ranger's option at that count while it runs, and on one without it", {

    withr::local_options(ranger.num.threads = 7L)
    obj <- make_eval_object(n = 60, n_configs = 1)

    four <- spec_threads(obj, control_horizons(threads = 4))
    one  <- spec_threads(obj, control_horizons())

    expect_gt(length(four), 0L)
    expect_true(all(vapply(four, function(x) x$threads == 4 && identical(x$option, 4L), logical(1))))
    expect_gt(length(one), 0L)
    expect_true(all(vapply(one, function(x) x$threads == 1 && identical(x$option, 1L), logical(1))))

    ## The session's own, once each run is over
    expect_identical(getOption("ranger.num.threads"), 7L)

  })

  it("leaves the session's OpenMP and BLAS threads as they are on a run in the session, whatever threads is", {

    skip_if_not_installed("RhpcBLASctl")

    ## Raised first, so a run that pinned either to one would show it:
    ## threads is the engines' own count, and BLAS and OpenMP are pinned
    ## only where a parallel run fits (pin_threads(), prepare_worker())
    old_omp  <- RhpcBLASctl::omp_get_max_threads()
    old_blas <- RhpcBLASctl::blas_get_num_procs()
    withr::defer({
      RhpcBLASctl::omp_set_num_threads(old_omp)
      RhpcBLASctl::blas_set_num_threads(old_blas)
    })
    RhpcBLASctl::omp_set_num_threads(2L)
    RhpcBLASctl::blas_set_num_threads(2L)
    skip_if_not(RhpcBLASctl::omp_get_max_threads() == 2L, "OpenMP's threads cannot be raised here")
    skip_if_not(RhpcBLASctl::blas_get_num_procs() == 2L, "BLAS's threads cannot be raised here")

    seen <- NULL
    real <- define_model_spec
    local_mocked_bindings(define_model_spec = function(model, isolate = TRUE, threads = ENGINE_THREADS,
                                                         max_weights = DEFAULT_MAX_WEIGHTS) {
      seen <<- c(threads = threads, omp = RhpcBLASctl::omp_get_max_threads(), blas = RhpcBLASctl::blas_get_num_procs())
      real(model, isolate, threads, max_weights)
    })

    suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L,
                              control = control_horizons(threads = 4)))

    expect_equal(seen, c(threads = 4, omp = 2, blas = 2))
    expect_identical(RhpcBLASctl::omp_get_max_threads(), 2L)
    expect_identical(as.integer(RhpcBLASctl::blas_get_num_procs()), 2L)

  })

  it("refuses threads above one with allow_par, before anything is drawn", {

    local_mocked_bindings(draw_eval_split = function(...) stop("the split was drawn"))

    err <- expect_error(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L,
                                 control = control_horizons(allow_par = TRUE, threads = 4)),
                        class = "horizons_error_input")
    expect_match(gsub("\\s+", " ", conditionMessage(err)), "`control_horizons(threads = 4)` is for a run in this session",
                 fixed = TRUE)

  })

  it("gives rf, xgboost and lightgbm the same results on one thread and on two, each fitting trees that split (the tier, at fixture size)", {

    skip_if_not_installed("xgboost")
    skip_if_not_installed("bonsai")
    skip_if_not_installed("lightgbm")

    obj <- make_eval_object(n_configs = 3)
    obj$config$configs$model <- c("rf", "xgboost", "lightgbm")

    run  <- function(threads) {
      suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(threads = threads)))
    }
    one <- run(1)
    two <- run(2)

    expect_identical(one$evaluation$results$status, c("success", "success", "success"))

    ## Each model's predictions vary on every fold and on the test set and
    ## beat the outcome's mean, so its row depends on the splits its trees
    ## chose
    expect_fits_nontrivial(one)

    expect_identical(scored_tables(two), scored_tables(one))

  })

})

## On the resamples axis tune runs the folds on the daemons, and a death there
## is no error of tune's own: the connected daemons fall across the
## configuration. These mock the axis and the count; the two after them kill
## a real daemon.

## An isolated fit's process that dies is its configuration's failure: the
## row reads failed with the reason, and the run goes on, since no daemon
## of the user's pool died (local_dying_fits(), helper-parallel.R).

describe("evaluate() - an isolated fit's process that dies", {

  it("fails its configuration with the reason, whatever fold it was, and the run goes on", {

    ## One grid fit of the cubist configuration dies: its other candidates
    ## were scored on every fold, so the fold rule alone would keep it
    local_dying_fits(function(i) i == 2L)

    before <- connected_daemons()
    res    <- with_deadline(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L)), 300)$evaluation

    expect_identical(res$results$status, c("success", "failed"))
    expect_identical(error_note(res, res$results$config_id[2])$class, "horizons_error_process_died")
    expect_match(error_of(res, res$results$config_id[2]),
                 paste("^Grid search failed:", PROCESS_DIED, "a Cubist fit ended without returning its result"))
    expect_identical(connected_daemons(), before)

  })

  it("fails its configuration when the process dies during the Bayesian search", {

    skip_unless_slow_tier()

    ## Every fit once the search starts dies, so tune drops each candidate it
    ## proposes
    in_search <- FALSE
    real_bayes <- tune::tune_bayes
    local_mocked_bindings(tune_bayes = function(...) {
      in_search <<- TRUE
      on.exit(in_search <<- FALSE)
      real_bayes(...)
    }, .package = "tune")
    local_dying_fits(function(i) in_search)

    obj <- make_eval_object(n = 60, n_configs = 2)
    obj$config$tuning$bayesian_iter <- 2L

    res <- with_deadline(suppressWarnings(evaluate(obj, seed = 42L, prune = FALSE)), 300)$evaluation

    expect_identical(res$results$status, c("success", "failed"))
    expect_identical(error_note(res, res$results$config_id[2])$class, "horizons_error_process_died")
    expect_match(error_of(res, res$results$config_id[2]), paste("^Bayesian search failed:", PROCESS_DIED))

    ## Under debug, which stops at the first failure, the death is the reason
    ## given, not a candidate dropped with no record of why
    err <- expect_error(
      with_deadline(suppressWarnings(evaluate(obj, seed = 42L, prune = FALSE,
                                              control = control_horizons(debug = TRUE))), 300),
      class = "horizons_error_process_died"
    )
    expect_match(conditionMessage(err), PROCESS_DIED, fixed = TRUE)

  })

  it("does not fail a later configuration's Bayesian search with a death an earlier one's grid met", {

    skip_unless_slow_tier()

    ## cubist first, its second grid fit dying; then rf, whose search reads
    ## the deaths recorded in this session once it returns
    local_dying_fits(function(i) i == 2L)

    obj <- make_eval_object(n = 60, n_configs = 2)
    obj$config$configs$model <- c("cubist", "rf")
    obj$config$tuning$bayesian_iter <- 2L

    res <- with_deadline(suppressWarnings(evaluate(obj, seed = 42L, prune = FALSE)), 300)$evaluation

    expect_identical(res$results$status, c("failed", "success"))
    expect_identical(error_note(res, res$results$config_id[1])$class, "horizons_error_process_died")

  })

  it("fails its configuration on the resamples axis too, where tune prints the dropped candidate's reason on a daemon (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    local_test_daemons(2)

    ## On the daemons, every isolated fit's process dies while the flag
    ## exists, which the search alone creates: so each candidate the search
    ## proposes fails in every fold, and tune drops it with its note
    flag <- withr::local_tempfile()
    with_deadline(mirai::everywhere({
      ns   <- asNamespace("horizons")
      real <- get("isolated_fit", ns)
      unlockBinding("isolated_fit", ns)
      assign("isolated_fit", function(..., .isolated_fit, .isolated_engine) {
        if (file.exists(flag)) {
          get("run_isolated", ns)(kill, what = "a Cubist fit")
        }
        real(..., .isolated_fit = .isolated_fit, .isolated_engine = .isolated_engine)
      }, envir = ns)
    }, .args = list(flag = flag, kill = kill_this_process), .compute = NULL)[], 30)

    real_bayes <- tune::tune_bayes
    local_mocked_bindings(tune_bayes = function(...) {
      file.create(flag)
      on.exit(unlink(flag))
      real_bayes(...)
    }, .package = "tune")

    obj <- make_eval_object(n = 60, n_configs = 2)
    obj$config$tuning$bayesian_iter <- 2L

    res <- with_deadline(suppressWarnings(evaluate(obj, seed = 42L, prune = FALSE,
      control = control_horizons(allow_par = TRUE, workers_per_config = 2L)
    )), 600)$evaluation

    expect_identical(res$results$status, c("success", "failed"))
    expect_identical(error_note(res, res$results$config_id[2])$class, "horizons_error_process_died")
    expect_match(error_of(res, res$results$config_id[2]), paste("^Bayesian search failed:", PROCESS_DIED))

  })

})

describe("evaluate() - a worker's death", {

  it("stops the run as systemic when the daemons fall across a configuration, with the rows finished so far", {

    template <- ev60()$evaluation$results[1, ]
    fallen   <- FALSE

    local_mocked_bindings(
      check_parallel_backend = function(...) TRUE,
      check_parallel_workers = function(...) invisible(NULL),
      connected_daemons      = function() if (fallen) 1L else 2L,
      evaluate_single_config = function(config_row, ...) {
        if (config_row$config_id == "cfg_002") fallen <<- TRUE
        mock_eval_row(template, config_row$config_id, "success")
      }
    )

    ## In grid order, so the second configuration is the one the fall spoils
    run <- function(output_dir = NULL) {
      fallen <<- FALSE
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L,
                                control = control_horizons(allow_par = TRUE, workers_per_config = 2L,
                                                           optimize_order = FALSE, output_dir = output_dir)))
    }

    err <- expect_error(run(), class = "horizons_error_systemic")

    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "A mirai daemon stopped while `evaluate()` was running", fixed = TRUE)
    expect_match(msg, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)
    expect_match(msg, "in this error's results field", fixed = TRUE)
    expect_identical(err$results$results$config_id, "cfg_001")
    ## No unit error to chain to: the configuration's row came back
    expect_null(err$parent)
    expect_length(gregexpr("A mirai daemon stopped while", msg, fixed = TRUE)[[1]], 1L)

    ## With an output_dir, the finished configurations are on disk to resume
    ## from, and the configuration the fall spoiled is not
    dir <- withr::local_tempdir()
    err <- expect_error(run(dir), class = "horizons_error_systemic")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "calling `evaluate()` again with it resumes from them", fixed = TRUE)
    ## and the results field too, which holds a row whose checkpoint failed
    expect_match(msg, "in this error's results field", fixed = TRUE)
    expect_identical(list.files(file.path(dir, "checkpoints")), "cfg_001.rds")

  })

  it("carries a results table with every column and no rows when the daemons fall across the first configuration", {

    fallen <- FALSE

    local_mocked_bindings(
      check_parallel_backend = function(...) TRUE,
      check_parallel_workers = function(...) invisible(NULL),
      connected_daemons      = function() if (fallen) 1L else 2L,
      evaluate_single_config = function(config_row, ...) {
        fallen <<- TRUE
        stop("Argument 1 must be a data frame or a named atomic vector.")
      }
    )

    err <- expect_error(
      suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L,
                                control = control_horizons(allow_par = TRUE, workers_per_config = 2L))),
      class = "horizons_error_systemic"
    )

    ## Chained to the unit's error
    expect_match(conditionMessage(err$parent), "Argument 1 must be a data frame", fixed = TRUE)

    ## The tables, every one present and typed, with no configuration in them
    expect_identical(err$results, empty_tables("evaluation"))

  })

  it("stops with the rows so far when fewer than two daemons are connected as a configuration starts", {

    template <- ev60()$evaluation$results[1, ]
    real_feed <- breaker_feed

    ## Every daemon but `left` is gone before the second configuration starts
    run <- function(left) {

      emptied <- FALSE

      testthat::with_mocked_bindings(
        suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 3), seed = 42L,
                                  control = control_horizons(allow_par = TRUE, workers_per_config = 2L))),
        check_parallel_backend = function(...) TRUE,
        check_parallel_workers = function(...) invisible(NULL),
        connected_daemons      = function() if (emptied) left else 2L,
        evaluate_single_config = function(config_row, ...) mock_eval_row(template, config_row$config_id, "success"),
        ## The first configuration's row is in, and its daemons read, by the
        ## time the breaker sees it
        breaker_feed           = function(...) {
          emptied <<- TRUE
          real_feed(...)
        },
        .package = "horizons"
      )

    }

    for (left in 0:1) {

      err <- expect_error(run(left), class = "horizons_error_no_daemons")

      expect_s3_class(err, "horizons_error_systemic")
      expect_identical(err$results$results$config_id, "cfg_001")
      msg <- gsub("\\s+", " ", conditionMessage(err))
      expect_match(msg, "`maxtasks` tasks, or past `idletime` or `walltime`", fixed = TRUE)
      expect_match(msg, "`evaluate()` spends one task on each daemon checking it before the run", fixed = TRUE)
      ## Not wrapped as a death
      expect_null(err$parent)

    }

    expect_match(gsub("\\s+", " ", conditionMessage(expect_error(run(0L)))),
                 "No mirai daemon is connected, so `evaluate()` stopped", fixed = TRUE)
    ## With one, tune would run the configuration sequentially, silently (#37)
    expect_match(gsub("\\s+", " ", conditionMessage(expect_error(run(1L)))),
                 "Only one mirai daemon is connected, and `evaluate()` needs two to run its work in parallel", fixed = TRUE)

  })

  it("stops a resamples-axis run whose daemon is killed in a fold (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    local_test_daemons(2)

    ## The model's fit kills the daemon it runs on, on an analysis set, once;
    ## never the parent, which fits the whole training part. Each fold's
    ## recipe is prepped in the parent, so the kill is planted in ranger on
    ## the daemons. Once only: with every daemon gone, tune would wait for its
    ## queued folds for ever (a documented limit). The kill is claimed with
    ## dir.create(), which succeeds in one process only, so two daemons
    ## cannot both pass the check before either has claimed it.
    killed <- file.path(withr::local_tempdir(), "killed")
    with_deadline(mirai::everywhere({
      real <- ranger::ranger
      utils::assignInNamespace("ranger", function(..., x = NULL) {
        if (NROW(x) < 45 && Sys.getpid() != parent && dir.create(killed, showWarnings = FALSE)) {
          eval(kill)
        }
        real(..., x = x)
      }, ns = "ranger")
    }, killed = killed, parent = Sys.getpid(), kill = kill_this_process)[], 30)

    err <- expect_error(
      with_deadline(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 1), seed = 42L,
                                              control = control_horizons(allow_par = TRUE, workers_per_config = 2L))), 120),
      class = "horizons_error_systemic"
    )

    expect_true(dir.exists(killed))
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)
    expect_length(gregexpr("A mirai daemon stopped while", msg, fixed = TRUE)[[1]], 1L)
    expect_identical(nrow(err$results$results), 0L)

  })

  it("stops a resamples-axis run whose daemon is killed during a Bayesian iteration, checkpointing nothing (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    local_test_daemons(2)

    ## tune's search stops quietly there ("Optimization stopped
    ## prematurely") and returns what it had, so the death is read from the
    ## daemons connected, and the search it cut short is never kept. The kill
    ## is armed at the search's second Gaussian-process prediction, once an
    ## iteration has run, and fires once, on a daemon, in the model's fit
    ## (ranger, planted on the daemons: each fold's recipe is prepped in the
    ## parent). Once is claimed with dir.create(), which succeeds in one
    ## process only: a pool left with no daemon would wait inside tune.
    armed  <- withr::local_tempfile(pattern = "armed")
    killed <- file.path(withr::local_tempdir(), "killed")
    with_deadline(mirai::everywhere({
      real <- ranger::ranger
      utils::assignInNamespace("ranger", function(...) {
        if (file.exists(armed) && Sys.getpid() != parent && dir.create(killed, showWarnings = FALSE)) {
          eval(kill)
        }
        real(...)
      }, ns = "ranger")
    }, armed = armed, killed = killed, parent = Sys.getpid(), kill = kill_this_process)[], 30)
    real_pred_gp <- tune:::pred_gp
    n_pred       <- 0L
    local_mocked_bindings(pred_gp = function(...) {
      n_pred <<- n_pred + 1L
      if (n_pred == 2L) file.create(armed)
      real_pred_gp(...)
    }, .package = "tune")

    obj <- make_eval_object(n = 60, n_configs = 1)
    obj$config$tuning$grid_size     <- 3L
    obj$config$tuning$bayesian_iter <- 4L

    dir <- withr::local_tempdir()
    err <- expect_error(
      with_deadline(suppressWarnings(evaluate(obj, seed = 42L,
                                              control = control_horizons(allow_par = TRUE, workers_per_config = 2L,
                                                                         output_dir = dir))), 120),
      class = "horizons_error_systemic"
    )

    expect_true(dir.exists(killed))
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "A mirai daemon stopped", fixed = TRUE)
    expect_match(msg, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)
    ## The configuration's row, the search cut short, was never kept
    expect_identical(nrow(err$results$results), 0L)
    expect_length(list.files(file.path(dir, "checkpoints")), 0L)

  })

  it("says memory ran out when the out-of-memory count rose over the unit, and only what the daemons' count shows when it did not", {

    ## A daemon leaves while the unit runs; the out-of-memory count is read
    ## before it and as the run stops, `counts` in turn
    stop_with <- function(counts) {
      connected <- 2L
      reads     <- 0L
      local_mocked_bindings(
        connected_daemons = function() connected,
        oom_kills         = function() {
          reads <<- reads + 1L
          counts[[min(reads, length(counts))]]
        }
      )
      err <- expect_error(stop_on_worker_death({ connected <- 1L; "a row" }, NULL, NULL, daemons = TRUE),
                          class = "horizons_error_systemic")
      gsub("\\s+", " ", conditionMessage(err))
    }

    rose <- stop_with(c(0L, 1L))
    expect_match(rose, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)
    expect_match(rose, "Memory ran out while it ran: the system's out-of-memory killer ended 1 process.",
                 fixed = TRUE)
    expect_match(rose, "Fewer daemons need less memory", fixed = TRUE)
    ## No inner daemons run under tune, so turning them off is no remedy
    expect_no_match(rose, "workers_per_config", fixed = TRUE)

    ## A daemon that exits under its own limit is not a death, so with no
    ## rise nothing is said of a cause
    for (flat in list(c(4L, 4L), c(NA_integer_, NA_integer_))) {
      msg <- stop_with(flat)
      expect_match(msg, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)
      expect_no_match(msg, "Memory ran out|A daemon stops this way|Fewer daemons need less memory")
    }

  })

  it("lets an error that is not a worker's death through, unwrapped", {

    boom <- simpleError("Not a worker's death.")
    err  <- expect_error(stop_on_worker_death(stop(boom), list(), NULL), "Not a worker's death.", fixed = TRUE)

    expect_identical(class(err), class(boom))
    expect_null(err$parent)

  })

  it("lets a systemic stop through untouched, since whoever raises one gives it the rows so far", {

    ## The window's death and no-daemons stops on the configs axis, and any
    ## other: none is read as a death, or wrapped a second time
    for (class in list("horizons_error_systemic", c("horizons_error_no_daemons", "horizons_error_systemic"))) {

      raised <- NULL
      err    <- expect_error(stop_on_worker_death(
        withCallingHandlers(
          abort_horizons("Stopped with its rows.", kind = "run", class = class, results = "its rows"),
          error = function(e) raised <<- e
        ),
        "the wrapper's rows", NULL
      ), class = class[1])

      expect_identical(err, raised)
      expect_identical(err$results, "its rows")
      expect_null(err$parent)

    }

  })

})


## =========================================================================
## A package missing where a configuration ran is systemic
## =========================================================================
## The door checks the packages in this session, so one missing mid-run is
## missing on a worker, for every configuration that needs it: the run stops,
## as for a worker's death, with the rows so far. It used to fail each such
## configuration in turn, as a contained run failure, and the breaker, which
## needs a failure spanning two models, did not trip.

describe("evaluate() - a package missing where a configuration ran", {

  it("stops the run as systemic, chained to the missing package, with the rows finished so far", {

    real_spec <- define_model_spec

    ## cubist's engine cannot be loaded where its configuration runs, though
    ## the door found it in this session, and typed the ranges on its
    ## parameters there (check_range_types())
    local_mocked_bindings(define_model_spec = function(model, ...) {
      at_door <- any(vapply(sys.calls(), function(cl) identical(cl[[1]], quote(range_type_findings)), logical(1)))
      if (model == "cubist" && !at_door) loadNamespace("horizonsFakePkgXYZ123")
      real_spec(model, ...)
    })

    err <- expect_error(suppressWarnings(evaluate(make_eval_object(n = 60, n_configs = 2), seed = 42L)),
                        class = "horizons_error_systemic")

    expect_identical(class(err)[1], "horizons_error_systemic")
    expect_s3_class(err$parent, "horizons_error_missing_package")
    expect_true(rlang::cnd_inherits(err, "packageNotFoundError"))
    expect_identical(err$results$results$config_id, "cfg_001")
    expect_identical(err$results$results$status, "success")

    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "A package `evaluate()` needs is not installed where its work ran", fixed = TRUE)
    expect_match(msg, "horizonsFakePkgXYZ123", fixed = TRUE)
    ## A sequential run: the hint covers it as well as a parallel one
    expect_match(msg, "If the run was parallel, a daemon's library lacks this one: install it there.", fixed = TRUE)
    expect_match(msg, "If not, `evaluate()` does not check for it, which is a bug in horizons", fixed = TRUE)
    expect_length(gregexpr("is not installed where its work ran", msg, fixed = TRUE)[[1]], 1L)

  })

  it("lets a dependency error that is not a missing package through, unwrapped", {

    err <- expect_error(
      stop_on_worker_death(abort_horizons("Another version.", kind = "dependency"), list(), NULL),
      "Another version.", fixed = TRUE
    )

    expect_identical(class(err)[1], "horizons_error_dependency")

  })

})


## =========================================================================
## The ranking report: what was left out, and what to rank by instead
## =========================================================================

describe("evaluate() - the ranking report when configurations whose search was skipped hold the metric", {

  rows_with <- function(template, statuses, cv_ccc) {
    rows <- Map(function(id, status, ccc) {
      set_cv_value(mock_eval_row(template, id, status), "ccc", ccc)
    }, sprintf("cfg_%03d", seq_along(statuses)), statuses, cv_ccc)
    stats::setNames(rows, sprintf("cfg_%03d", seq_along(statuses)))
  }

  it("names only the successes when none has the metric, says the one whose search was skipped is not ranked, and never suggests it", {

    template <- ev60()$evaluation$results[1, ]
    rows     <- rows_with(template, c("success", "search_skipped"), c(NA_real_, 0.6))
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]])

    out <- utils::capture.output(got <- collect_warnings(
      evaluate(make_eval_object(n = 60, n_configs = 2), metric = "ccc", seed = 42L,
               control = control_horizons(verbose = TRUE))
    ))
    ev <- got$value

    expect_identical(ev$evaluation$best_config, NA_character_)
    expect_true("\u2514\u2500 Best: none, since no configuration that succeeded has a CV CCC" %in% out)

    skipped <- Filter(function(w) inherits(w, "horizons_warning_skipped"), got$warnings)
    expect_length(skipped, 1L)
    msg <- gsub("\\s+", " ", conditionMessage(skipped[[1]]))
    expect_match(msg, "1 succeeded, but none has a cross-validated CCC.", fixed = TRUE)
    expect_match(msg, "1 configuration whose Bayesian search was skipped has one, but those are ranked only when none succeeded.",
                 fixed = TRUE)
    expect_match(msg, "Rank by a metric the results hold: `fit(metric = )`, or `evaluate(metric = )` to tune by it too, with one of",
                 fixed = TRUE)
    expect_no_match(msg, "\"ccc\"", fixed = TRUE)
    expect_identical(ev$log$ids[ev$log$topic %in% "skipped"][[1]], "cfg_001")

    ## fit() refuses it the same way, and suggests only a metric that ranks
    err <- expect_error(fit(ev, metric = "ccc", compute_uq = FALSE, compute_ad = FALSE),
                        "1 succeeded, but none has a cross-validated CCC.", fixed = TRUE)
    fit_msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(fit_msg, "fit(x, metric = )", fixed = TRUE)
    expect_no_match(fit_msg, "\"ccc\"", fixed = TRUE)

  })

  it("suggests no metric the outcome range refuses: rrmse under a range with a negative lower bound", {

    template <- ev60()$evaluation$results[1, ]
    results  <- bind_slices(rows_with(template, c("success", "search_skipped"), c(NA_real_, 0.6)), "evaluation")
    how      <- "`fit(x, metric = )`"

    expect_identical(
      utils::tail(unranked_reason(results, "ccc", how, outcome_range = c(-Inf, Inf)), 1),
      c(i = "Rank by a metric the results hold: `fit(x, metric = )` with one of \"rmse\", \"rsq_trad\", \"rpd\", and \"mae\".")
    )
    expect_identical(
      utils::tail(unranked_reason(results, "ccc", how, outcome_range = c(0, Inf)), 1),
      c(i = "Rank by a metric the results hold: `fit(x, metric = )` with one of \"rmse\", \"rrmse\", \"rsq_trad\", \"rpd\", and \"mae\".")
    )

  })

  it("ranks the configurations whose search was skipped when none succeeded, and says which lack the metric", {

    template <- ev60()$evaluation$results[1, ]
    rows     <- rows_with(template, c("search_skipped", "search_skipped"), c(NA_real_, 0.6))
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]])

    got <- collect_warnings(evaluate(make_eval_object(n = 60, n_configs = 2), metric = "ccc", seed = 42L))
    ev  <- got$value

    expect_identical(ev$evaluation$best_config, "cfg_002")

    skipped <- Filter(function(w) inherits(w, "horizons_warning_skipped"), got$warnings)
    expect_length(skipped, 1L)
    expect_match(conditionMessage(skipped[[1]]), "1 configuration left out of the ranking, with no cross-validated CCC.",
                 fixed = TRUE)
    expect_identical(ev$log$ids[ev$log$topic %in% "skipped"][[1]], "cfg_001")

  })

  it("says in the tree's footer that no configuration whose search was skipped has the metric when none succeeded and none has it", {

    template <- ev60()$evaluation$results[1, ]
    rows     <- rows_with(template, c("search_skipped", "search_skipped"), c(NA_real_, NA_real_))
    local_mocked_bindings(evaluate_single_config = function(config_row, ...) rows[[config_row$config_id]])

    out <- utils::capture.output(ev <- suppressWarnings(
      evaluate(make_eval_object(n = 60, n_configs = 2), metric = "ccc", seed = 42L,
               control = control_horizons(verbose = TRUE))
    ))

    expect_identical(ev$evaluation$best_config, NA_character_)
    expect_true("\u2514\u2500 Best: none, since no configuration whose Bayesian search was skipped has a CV CCC" %in% out)

  })

})


## =========================================================================
## Each fold's prep, built once per run
## =========================================================================
##
## Before any configuration runs, evaluate() builds each fold prep its
## pending configurations need once (fold_prep_units()), and each
## configuration assembles its folds from its own. With an output_dir the
## entries are run files in tmp/: kept through an interruption and the stops
## that leave configurations to run, reused by the resumed run, and removed
## once every configuration has its row.

## Five configurations on two fold preps: elastic_net and plsr on one
## correlation prep (plsr bounds num_comp, so the training part's too), PCA
## under no transformation and under log on one PCA prep, and rf with no
## selection, which has none
CACHE_CONFIGS <- list(
  enet_corr = c(model = "elastic_net", transformation = "none", selection = "correlation"),
  plsr_corr = c(model = "plsr",        transformation = "none", selection = "correlation"),
  enet_pca  = c(model = "elastic_net", transformation = "none", selection = "pca"),
  enet_plog = c(model = "elastic_net", transformation = "log",  selection = "pca"),
  rf_none   = c(model = "rf",          transformation = "none", selection = "none")
)

cache_object <- function(ids = names(CACHE_CONFIGS)) {

  obj  <- make_eval_object(n = 60, n_wn = 30, n_configs = length(ids))
  spec <- CACHE_CONFIGS[ids]
  of   <- function(field) unname(vapply(spec, `[[`, character(1), field))

  obj$config$configs <- tibble::tibble(
    config_id         = paste0("cfg_", ids),
    model             = of("model"),
    transformation    = of("transformation"),
    preprocessing     = "snv",
    feature_selection = of("selection")
  )

  obj

}

cache_run <- function(obj, dir = NULL, ...) {
  suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                            control = control_horizons(output_dir = dir, verbose = FALSE, ...)))
}

## The configurations' results, without what varies from run to run
cache_rows <- function(ev) scored_tables(ev)

## The uninterrupted run into an output_dir, and what it left there
build_cache_base <- function() {
  dir <- tempfile("cache-base-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  ev  <- cache_run(cache_object(), dir)
  list(rows = cache_rows(ev), left = list.files(dir, recursive = TRUE, all.files = TRUE, include.dirs = TRUE))
}
cache_base <- function() memo_fixture("cache_base", build_cache_base)

## Each fold prep built from here on, by the unit's file name
count_fold_preps <- function(.env = parent.frame()) {
  real <- prep_fold_entry
  seen <- new.env(parent = emptyenv())
  seen$names <- character(0)
  testthat::local_mocked_bindings(prep_fold_entry = function(unit, ...) {
    seen$names <- c(seen$names, unit$name)
    real(unit, ...)
  }, .env = .env)
  seen
}

## A run stopped as the second configuration starts, as an interrupt stops it
interrupted_run <- function(obj, dir) {
  real  <- evaluate_single_config
  calls <- 0L
  testthat::with_mocked_bindings(
    tryCatch(cache_run(obj, dir), interrupt = function(i) "interrupted"),
    evaluate_single_config = function(...) {
      calls <<- calls + 1L
      if (calls == 2L) rlang::interrupt()
      real(...)
    }
  )
}

describe("evaluate() - each fold's prep built once per run", {

  it("builds each fold prep once however many configurations read it, in memory without an output_dir, each configuration scoring as it does alone", {

    obj  <- cache_object()
    real <- evaluate_single_config
    args <- list()
    rows <- list()

    local_mocked_bindings(evaluate_single_config = function(...) {
      call <- list(...)
      row  <- real(...)
      args[[call$config_row$config_id]] <<- call
      rows[[call$config_row$config_id]] <<- row
      row
    })

    writes <- 0L
    real_write <- write_output_file
    local_mocked_bindings(write_output_file = function(value, path) {
      writes <<- writes + 1L
      real_write(value, path)
    })

    seen   <- count_fold_preps()
    before <- list.files(tempdir(), recursive = TRUE, all.files = TRUE)
    ev     <- cache_run(obj)

    ## The correlation prep's three folds and its training part (plsr bounds
    ## num_comp), and the PCA prep's three folds: under no transformation
    ## and under log, one; rf with no selection, none
    expect_length(seen$names, 7L)
    expect_identical(anyDuplicated(seen$names), 0L)
    expect_true(all(ev$evaluation$results$status == "success"))

    ## Nothing written without an output_dir
    expect_identical(writes, 0L)
    expect_identical(list.files(tempdir(), recursive = TRUE, all.files = TRUE), before)

    ## Each configuration that shares a prep, run on its own on the same
    ## folds, preps its own with the run's code and gives the same results
    for (id in paste0("cfg_", c("enet_corr", "plsr_corr", "enet_pca", "enet_plog"))) {
      alone <- do.call(real, utils::modifyList(args[[id]], list(fold_entries = NULL)))
      expect_identical(scored_slice(alone), scored_slice(rows[[id]]), label = id)
    }

  })

  it("leaves only the manifest and the checkpoints in output_dir once the run is complete", {

    skip_unless_slow_tier()

    base <- cache_base()

    expect_setequal(base$left, c("checkpoints", "eval_manifest.rds",
                                 file.path("checkpoints", paste0("cfg_", names(CACHE_CONFIGS), ".rds"))))

  })

  it("keeps the fold preps through an interrupt; the resumed run reuses them beside one it does not need, builds again one whose prep failed, and scores as the uninterrupted run", {

    skip_unless_slow_tier()

    base <- cache_base()
    obj  <- cache_object()
    dir  <- withr::local_tempdir()

    expect_identical(interrupted_run(obj, dir), "interrupted")

    kept <- list.files(file.path(dir, "tmp"))
    expect_length(kept, 7L)
    expect_true(all(grepl("^fold-[0-9a-f]+\\.rds$", kept)))

    ## An earlier run's prep this run does not need, and one it needs whose
    ## prep failed, which a run after a fix prepares again
    writeLines("left", file.path(dir, "tmp", "fold-0000.rds"))
    failed        <- readRDS(file.path(dir, "tmp", kept[1]))
    failed$failed <- TRUE
    saveRDS(failed, file.path(dir, "tmp", kept[1]))

    seen <- count_fold_preps()
    ev   <- cache_run(obj, dir)

    expect_identical(seen$names, kept[1])
    expect_identical(cache_rows(ev), base$rows)
    expect_false(dir.exists(file.path(dir, "tmp")))

  })

  it("does not read a fold prep whose file records another's: it builds it again, with one note on the log", {

    skip_unless_slow_tier()

    base <- cache_base()
    obj  <- cache_object()
    dir  <- withr::local_tempdir()

    interrupted_run(obj, dir)
    kept <- list.files(file.path(dir, "tmp"))

    ## One prep's file copied over another's, under the name this run needs
    file.copy(file.path(dir, "tmp", kept[1]), file.path(dir, "tmp", kept[2]), overwrite = TRUE)

    seen <- count_fold_preps()
    ev   <- cache_run(obj, dir)

    expect_identical(seen$names, kept[2])
    expect_identical(cache_rows(ev), base$rows)

    notes <- ev$log$message[ev$log$type == "note"]
    expect_identical(sum(grepl("1 fold preparation in .* could not be used, so it was prepared again", notes)), 1L)
    expect_true(any(grepl("holds another fold preparation's record", notes, fixed = TRUE)))

    ## The note names the file, then why it could not be read
    expect_true(any(grepl(paste0(file.path("tmp", kept[2]), ": holds another fold preparation's record"),
                          notes, fixed = TRUE)))

  })

  it("keeps the fold preps after a breaker trip or a failed checkpoint write, and removes them after the all-failed abort", {

    skip_unless_slow_tier()

    template <- ev60()$evaluation$results[1, ]
    failing  <- function(config_row, ...) {
      slice <- mock_eval_row(template, config_row$config_id, "failed",
                             error = "Recipe building failed: no recipe at 42 rows")
      slice$notes$class[slice$notes$type == "error"] <- "simpleError"
      slice
    }
    preps_in <- function(dir) list.files(file.path(dir, "tmp"), pattern = "^fold-")

    ## The first three fail the same way across two models
    dir <- withr::local_tempdir()
    testthat::with_mocked_bindings(
      expect_error(cache_run(cache_object(), dir), class = "horizons_error_systemic"),
      evaluate_single_config = failing
    )
    expect_length(preps_in(dir), 7L)

    ## The first checkpoint cannot be written
    dir <- withr::local_tempdir()
    dir.create(file.path(dir, "checkpoints", "cfg_enet_corr.rds"), recursive = TRUE)
    testthat::with_mocked_bindings(
      expect_error(cache_run(cache_object(), dir), class = "horizons_error_systemic"),
      evaluate_single_config = function(config_row, ...) mock_eval_row(template, config_row$config_id, "success")
    )
    expect_length(preps_in(dir), 7L)

    ## Every configuration has its row, all failed: the run is complete
    dir <- withr::local_tempdir()
    testthat::with_mocked_bindings(
      expect_error(cache_run(cache_object(), dir, breaker = FALSE), class = "horizons_error_all_configs_failed"),
      evaluate_single_config = failing
    )
    expect_false(dir.exists(file.path(dir, "tmp")))

  })

  it("stops as systemic before any configuration runs when a fold prep cannot be written, naming the directory", {

    obj   <- cache_object(c("enet_corr", "rf_none"))
    real  <- fold_prep_units
    names <- NULL

    ## The preps' names, from a run stopped as its first configuration starts
    testthat::with_mocked_bindings(
      tryCatch(cache_run(obj, withr::local_tempdir()), first = function(e) NULL),
      fold_prep_units = function(...) {
        units <- real(...)
        names <<- fold_unit_files(units)
        units
      },
      evaluate_single_config = function(...) rlang::abort("stop", class = "first")
    )

    expect_length(names, 3L)

    ## A directory where the second would be written
    dir <- withr::local_tempdir()
    dir.create(file.path(dir, "tmp", names[2]), recursive = TRUE)
    ran <- 0L

    err <- testthat::with_mocked_bindings(
      expect_error(cache_run(obj, dir), class = "horizons_error_systemic"),
      evaluate_single_config = function(...) {
        ran <<- ran + 1L
        rlang::abort("ran")
      }
    )

    expect_identical(ran, 0L)
    expect_match(cli::ansi_strip(conditionMessage(err)), "could not write to", fixed = TRUE)
    expect_match(cli::ansi_strip(conditionMessage(err)), names[2], fixed = TRUE)
    expect_identical(nrow(err$results$results), 0L)

  })

  it("says on the tree how many fold preps it built and for how many selections, and nothing with no selection", {

    skip_unless_slow_tier()

    obj <- cache_object(c("enet_corr", "rf_none"))

    out <- utils::capture.output(suppressWarnings(
      evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
    ))

    expect_true(any(grepl("^\u2502  Fold preps: 3 for 1 selection, in [0-9.]+ s$", out)))

    ## None with no selection
    out <- utils::capture.output(suppressWarnings(
      evaluate(cache_object("rf_none"), prune = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
    ))

    expect_false(any(grepl("Fold preps", out, fixed = TRUE)))

  })

})
