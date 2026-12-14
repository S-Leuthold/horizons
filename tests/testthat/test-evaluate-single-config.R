## ---------------------------------------------------------------------------
## Tests: evaluate_single_config()
## ---------------------------------------------------------------------------

## Helper: create minimal data + split + folds + role_map for evaluation
make_eval_setup <- function(n = 40, n_wn = 10) {

  set.seed(42)

  ## Spectra (n samples x n_wn wavelengths) and an outcome they carry
  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  ## Role map
  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## Create split and folds (suppress stratification warnings for tiny data)
  split <- suppressWarnings(rsample::initial_split(df, prop = 0.75, strata = "SOC"))
  train <- rsample::training(split)
  folds <- suppressWarnings(rsample::vfold_cv(train, v = 3, strata = "SOC"))

  list(data = df, split = split, folds = folds, role_map = roles, train_data = train)

}

## Helper: create a config row (matching config$configs schema)
make_eval_config <- function(model             = "rf",
                             transformation    = "none",
                             preprocessing     = "raw",
                             feature_selection = "none",
                             config_id         = "test_cfg_001") {

  tibble::tibble(
    config_id         = config_id,
    model             = model,
    transformation    = transformation,
    preprocessing     = preprocessing,
    feature_selection = feature_selection
  )

}

## =========================================================================
## Shared evaluation (helper-memo.R)
## =========================================================================
## One plain successful evaluate_single_config() result (rf, grid of 2, no
## Bayesian stage, prune gate off), built on its first use in a process and
## read by every block below that asserts on that run.

build_esc <- function() {

  setup <- make_eval_setup()

  evaluate_single_config(
    config_row    = make_eval_config(),
    split         = setup$split,
    cv_folds      = setup$folds,
    role_map      = setup$role_map,
    grid_size     = 2,
    bayesian_iter = 0,
    prune         = FALSE,
    seed          = 42L
  )

}

esc <- function() memo_fixture("esc", build_esc)

## =========================================================================
## Success path
## =========================================================================

describe("evaluate_single_config() - success path", {

  it("returns its slice of the results tables, which hold one configuration as the validator's rules require", {

    result <- esc()

    expect_identical(names(result), EVALUATION_TABLES)
    expect_identical(table_findings(result, "test_cfg_001", "SOC"), character(0))
    expect_identical(result$results$config_id, "test_cfg_001")
    expect_identical(result$results$status, "success")
    expect_true(result$results$runtime_secs > 0)

    ## Twelve readings, the six metrics cross-validated then on the test set,
    ## every one of them a value here
    expect_identical(result$metrics$set, rep(c("cv", "test"), each = 6L))
    expect_identical(result$metrics$.metric, rep(names(METRICS), 2L))
    expect_false(anyNA(result$metrics$.estimate))

    ## A clean run has no error and no warning to record
    expect_identical(nrow(result$notes), 0L)
    expect_identical(nrow(result$search), 1L)

  })

  it("marks one candidate chosen, whose cross-validated rows are its metrics' cv rows and whose parameters are its params' (#50)", {

    result <- esc()
    chosen <- result$candidates[result$candidates$chosen, , drop = FALSE]

    expect_identical(length(unique(chosen$candidate)), 1L)
    expect_identical(unique(result$params$candidate[result$params$chosen]), chosen$candidate[1])

    ## Every metric of this run covers every fold, so the chosen candidate's
    ## means are the cross-validated readings
    cv <- result$metrics[result$metrics$set == "cv", , drop = FALSE]
    expect_true(all(chosen$n == 3L))
    expect_identical(chosen$mean[match(cv$.metric, chosen$.metric)], cv$.estimate)

    ## The CV panel and the test panel are different quantities; if they were
    ## ever identical the lookup would be reading the wrong thing.
    expect_false(isTRUE(all.equal(metric_of(result, "rmse", "cv"), metric_of(result, "rmse", "test"))))

    ## The chosen point, as fit() reads it, is the chosen candidate's
    ## parameters, tune's .config label not kept
    point <- chosen_params(result)
    expect_identical(names(point), result$params$parameter[result$params$chosen])
    expect_identical(unname(unlist(point)), result$params$value[result$params$chosen])
    expect_false(".config" %in% names(point))

  })

  it("keeps tune's standard error of each cross-validated mean for the chosen candidate", {

    result <- esc()
    cv     <- result$metrics[result$metrics$set == "cv", , drop = FALSE]
    chosen <- result$candidates[result$candidates$chosen, , drop = FALSE]

    expect_identical(chosen$std_err[match(cv$.metric, chosen$.metric)], cv$std_err)
    expect_true(all(is.finite(cv$std_err)))
    expect_true(all(is.na(result$metrics$std_err[result$metrics$set == "test"])))

  })

  it("writes nothing to the console, on either stream, leaving what it has to say on its notes", {

    ## rf preps the recipe for its mtry bound, and collects that prep's
    ## garbage before tuning, and again after its Bayesian search: the
    ## collections must not report themselves either. R's own reports go to
    ## the message stream without a condition, so the stream itself is
    ## captured. One Bayesian iteration, the budget rule held off.
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    setup  <- make_eval_setup()
    result <- NULL

    stderr_lines <- utils::capture.output(
      stdout_lines <- utils::capture.output(
        result <- evaluate_single_config(
          config_row    = make_eval_config(),
          split         = setup$split,
          cv_folds      = setup$folds,
          role_map      = setup$role_map,
          grid_size     = 2,
          bayesian_iter = 1,
          seed          = 42L
        )
      ),
      type = "message"
    )

    expect_identical(status_of(result), "success")
    expect_gt(result$search$bayes_iter, 0L)
    expect_identical(stdout_lines, character(0))
    expect_identical(stderr_lines, character(0))

  })

})

## =========================================================================
## cv_metric_rows()
## =========================================================================

describe("cv_metric_rows()", {

  ## A real tune_grid() result on a tiny workflow, so the panel lookup is
  ## checked against tune's own collect_metrics() rather than a mock.
  set.seed(4903)
  d <- tibble::tibble(x1 = stats::rnorm(40), x2 = stats::rnorm(40))
  d$y <- 1 + 2 * d$x1 + stats::rnorm(40, sd = 0.3)
  folds <- rsample::vfold_cv(d, v = 3)

  wf <- workflows::workflow() |>
    workflows::add_recipe(recipes::recipe(y ~ ., d)) |>
    workflows::add_model(parsnip::rand_forest(mtry = tune::tune(), trees = 50) |>
                           parsnip::set_engine("ranger") |>
                           parsnip::set_mode("regression"))

  ps <- dials::finalize(workflows::extract_parameter_set_dials(wf), d[, 1:2])

  set.seed(4904)
  tr <- tune::tune_grid(wf, folds, grid = 2, param_info = ps,
                        metrics = tuning_metric_set("none"))
  best <- tune::select_best(tr, metric = "rmse")

  ## The rows' estimates, named by metric
  panel_of <- function(...) {
    rows <- cv_metric_rows(...)
    as.list(stats::setNames(rows$.estimate, rows$.metric))
  }

  it("returns the collect_metrics() means and standard errors at best_params$.config", {

    rows <- cv_metric_rows(tr, best)
    cm   <- tune::collect_metrics(tr)
    cm   <- cm[cm$.config == best$.config, ]

    expect_identical(rows$.metric, names(METRICS))

    for (m in names(METRICS)) {
      expect_equal(rows$.estimate[rows$.metric == m], cm$mean[cm$.metric == m], info = m)
      expect_equal(rows$std_err[rows$.metric == m], cm$std_err[cm$.metric == m], info = m)
    }

  })

  it("keeps a mean only when it covers every fold, given the folds drawn", {

    ## ccc undefined on one fold (constant predictions there): the mean over
    ## the other two is left out rather than ranked on
    per_fold <- tune::collect_metrics(tr, summarize = FALSE)
    mine     <- per_fold$.config == best$.config
    per_fold$.estimate[mine & per_fold$.metric == "ccc" & per_fold$id == "Fold1"] <- NA_real_

    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune")

    panel <- panel_of(tr, best, n_folds = 3L)

    expect_true(is.na(panel$ccc))
    expect_equal(panel$rmse, mean(per_fold$.estimate[mine & per_fold$.metric == "rmse"]))

    ## Without the folds drawn, the mean over the folds with a value is kept
    expect_equal(panel_of(tr, best)$ccc,
                 mean(per_fold$.estimate[mine & per_fold$.metric == "ccc"], na.rm = TRUE))

  })

  it("keeps rsq_trad over every fold where ccc is undefined, and records a mean that is not finite as NA", {

    ## A fold whose predictions are constant leaves ccc undefined and
    ## rsq_trad defined: 0 when they sit at the measured values' mean
    per_fold <- tune::collect_metrics(tr, summarize = FALSE)
    mine     <- per_fold$.config == best$.config
    flat     <- mine & per_fold$id == "Fold1"
    per_fold$.estimate[flat & per_fold$.metric == "ccc"]      <- NA_real_
    per_fold$.estimate[flat & per_fold$.metric == "rsq_trad"] <- 0

    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune")

    panel <- panel_of(tr, best, n_folds = 3L)

    expect_true(is.na(panel$ccc))
    expect_equal(panel$rsq_trad, mean(per_fold$.estimate[mine & per_fold$.metric == "rsq_trad"]))
    expect_identical(
      cv_na_line(names(panel)[is.na(unlist(panel))], length(panel)),
      "Cross-validated ccc is NA: it could not be computed on every fold, and a cross-validated mean is kept only over every fold."
    )

    ## A fold whose measured values are constant gives an rsq_trad of -Inf
    ## (SST is 0), which is no value, so there is no mean over every fold
    per_fold$.estimate[mine & per_fold$id == "Fold2" & per_fold$.metric == "rsq_trad"] <- -Inf

    expect_true(is.na(panel_of(tr, best, n_folds = 3L)$rsq_trad))

  })

  it("leaves out of the choice a candidate without the choosing metric on every fold, and only under that metric", {

    ## The candidate best by ccc is undefined on one fold, as ccc is on a fold
    ## whose predictions are constant; its RMSE is there on every fold
    by_ccc   <- tune::show_best(tr, metric = "ccc", n = Inf)$.config
    per_fold <- tune::collect_metrics(tr, summarize = FALSE)
    per_fold$.estimate[per_fold$.config == by_ccc[1] & per_fold$.metric == "ccc" & per_fold$id == "Fold1"] <- NA_real_

    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune")

    expect_false(by_ccc[1] %in% complete_configs(tr, "ccc", 3L))
    expect_true(by_ccc[1] %in% complete_configs(tr, "rmse", 3L))
    expect_identical(select_complete(tr, "ccc", 3L)$.config, by_ccc[2])

    ## The row's note names the metric, and why it can be missing
    expect_identical(
      incomplete_note(tr, "ccc", 3L, n_grid = 2L),
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by ccc (ccc is undefined on a fold whose predictions or measured values are all the same)."
    )
    expect_null(incomplete_note(tr, "rmse", 3L, n_grid = 2L))

  })

  it("words the fold rule naming the metric, whichever it is, and saying why for the three that can be undefined on a fold the fit predicted", {

    words <- lapply(names(METRICS), fold_rule_words)

    expect_identical(vapply(words, `[[`, character(1), "scored"),
                     paste0("scored on every fold by ", names(METRICS)))
    expect_identical(
      stats::setNames(lapply(words, `[[`, "why"), names(METRICS)),
      list(rmse     = NULL,
           rrmse    = "rrmse is undefined on a fold whose measured values average 0",
           rsq_trad = "rsq_trad is undefined on a fold whose measured values are all the same",
           ccc      = "ccc is undefined on a fold whose predictions or measured values are all the same",
           rpd      = NULL,
           mae      = NULL)
    )

  })

  it("counts a fold whose value is not finite as a fold without it, and names why rsq_trad can be missing", {

    ## The candidate best by rsq_trad has -Inf on one fold, as on a fold whose
    ## measured values are all the same (SST is 0); every other value is there
    by_rsq   <- tune::show_best(tr, metric = "rsq_trad", n = Inf)$.config
    per_fold <- tune::collect_metrics(tr, summarize = FALSE)
    per_fold$.estimate[per_fold$.config == by_rsq[1] & per_fold$.metric == "rsq_trad" &
                         per_fold$id == "Fold2"] <- -Inf

    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune")

    expect_false(by_rsq[1] %in% complete_configs(tr, "rsq_trad", 3L))
    expect_true(by_rsq[1] %in% complete_configs(tr, "rmse", 3L))
    expect_identical(select_complete(tr, "rsq_trad", 3L)$.config, by_rsq[2])
    expect_identical(
      incomplete_note(tr, "rsq_trad", 3L, n_grid = 2L),
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rsq_trad (rsq_trad is undefined on a fold whose measured values are all the same)."
    )

  })

  it("under debug, leaves out a candidate without the choosing metric on a fold it was scored on, and stops for one with no predictions on a fold", {

    by_ccc   <- tune::show_best(tr, metric = "ccc", n = Inf)$.config
    per_fold <- tune::collect_metrics(tr, summarize = FALSE)
    fold_1   <- per_fold$.config == by_ccc[1] & per_fold$id == "Fold1"
    per_fold$.estimate[fold_1 & per_fold$.metric == "ccc"] <- NA_real_

    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune")

    ## ccc undefined on a fold the fit predicted is the fold rule's to leave
    ## out, not a failure for debug to stop on
    kept <- tryCatch(rank_complete(tr, "ccc", 3L, debug = TRUE),
                     horizons_error_run = function(e) conditionMessage(e))
    expect_identical(if (is.data.frame(kept)) kept$.config else kept, by_ccc[2])

    ## A fold with no predictions leaves every metric missing, rmse included:
    ## a fit that failed there, which debug stops on
    per_fold$.estimate[fold_1] <- NA_real_

    err <- expect_error(rank_complete(tr, "ccc", 3L, debug = TRUE), class = "horizons_error_run")
    expect_match(conditionMessage(err), "a candidate was not scored on every fold", fixed = TRUE)

  })

  it("counts each candidate on its own folds, as tune's summary does not when two share their values", {

    ## tune pools the folds of candidates with equal hyperparameters, so a
    ## Bayesian iteration that proposes a grid point again reports both on
    ## twice the folds; the per-fold metrics count each on its own three
    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      out <- real_metrics(x, ..., summarize = summarize)
      if (summarize) out$n <- 2L * out$n
      out
    }, .package = "tune")

    expect_setequal(complete_configs(tr, "rmse", 3L), unique(tune::collect_metrics(tr)$.config))
    expect_null(incomplete_note(tr, "rmse", 3L, n_grid = 2L))
    expect_true(is.finite(panel_of(tr, best, n_folds = 3L)$rmse))

  })

  it("summarizes each candidate's folds as tune does: the same mean, count and standard error", {

    ## The summary fit() also reads its members' folds through
    ours  <- config_metrics(tr)
    tunes <- tune::collect_metrics(tr)
    both  <- merge(ours, tunes, by = c(".config", ".metric"), suffixes = c("", "_tune"))

    expect_identical(nrow(both), nrow(tunes))
    expect_identical(both$mean, both$mean_tune)
    expect_identical(both$n, as.integer(both$n_tune))
    expect_equal(both$std_err, both$std_err_tune)

    ## Kept over every fold only
    short <- over_every_fold(ours, 4L)
    expect_true(all(is.na(short$mean)) && all(is.na(short$std_err)))
    expect_identical(over_every_fold(ours, 3L)$mean, ours$mean)

  })

  it("says which cross-validated metrics are NA and why, in one line both verbs share", {

    expect_null(cv_na_line(character(0), 6L))
    expect_identical(
      cv_na_line("ccc", 6L),
      "Cross-validated ccc is NA: it could not be computed on every fold, and a cross-validated mean is kept only over every fold."
    )
    expect_match(cv_na_line(c("rsq_trad", "ccc"), 6L), "^Cross-validated rsq_trad and ccc are NA: they could not")
    expect_identical(
      cv_na_line(c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae"), 6L),
      "No cross-validated metric could be recovered at the selected hyperparameters."
    )

  })

  it("lets a failure to read the metrics through, for the configuration to fail on", {

    local_mocked_bindings(collect_metrics = function(...) stop("metrics unreadable"),
                          .package = "tune")

    expect_error(cv_metric_rows(tr, best), "metrics unreadable", fixed = TRUE)

  })

  it("returns a row per metric, all NA, rather than erroring when the lookup is impossible", {

    ## The same shape as rows that were looked up, so a slice is built the
    ## same way either way
    all_na <- tibble::tibble(.metric = names(METRICS), .estimate = NA_real_, std_err = NA_real_)

    expect_identical(cv_metric_rows(NULL, best), all_na)
    expect_identical(cv_metric_rows(tr, best[, setdiff(names(best), ".config")]), all_na)
    expect_identical(cv_metric_rows(tr, best[0, ]), all_na)
    expect_identical(cv_metric_rows(tr, NULL), all_na)

  })

})

## =========================================================================
## Failure paths
## =========================================================================

describe("evaluate_single_config() - failure paths", {

  setup <- make_eval_setup()

  it("returns 'failed', naming the stage, when the model spec cannot be built", {

    ## An unknown model is refused at the door; this is a spec that fails as
    ## it is built
    local_mocked_bindings(define_model_spec = function(...) stop("no spec for this model"))
    config <- make_eval_config()

    result <- evaluate_single_config(
      config_row    = config,
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 42L
    )

    expect_equal(status_of(result), "failed")
    expect_true(grepl("Model specification failed", error_of(result)))
    expect_true(grepl("no spec for this model", error_of(result), fixed = TRUE))

  })

  it("returns 'failed', naming the stage, when the recipe cannot be built", {

    local_mocked_bindings(build_recipe = function(...) stop("no recipe for this config"))
    config <- make_eval_config()

    result <- evaluate_single_config(
      config_row    = config,
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 42L
    )

    expect_equal(status_of(result), "failed")
    expect_true(grepl("Recipe building failed", error_of(result)))
    expect_true(grepl("no recipe for this config", error_of(result), fixed = TRUE))

  })

  it("returns 'failed' when Boruta fails, rather than selecting by correlation (#75)", {

    skip_if_not_installed("Boruta")

    ## step_select_boruta() used to catch this and select the columns most
    ## correlated with the outcome, so the config succeeded under the boruta
    ## label. rf fails where evaluate_single_config() preps the recipe to
    ## bound mtry; elastic_net has no mtry and fails at its first fold's
    ## prep.
    local_mocked_bindings(Boruta = function(...) stop("Boruta could not run"),
                          .package = "Boruta")

    step <- c(rf = "^Recipe preparation failed: ", elastic_net = "^Fold preparation failed: ")

    for (model in c("rf", "elastic_net")) {

      config <- make_eval_config(model = model, feature_selection = "boruta")

      result <- evaluate_single_config(
        config_row    = config,
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        grid_size     = 2,
        bayesian_iter = 0,
        seed          = 42L
      )

      expect_equal(status_of(result), "failed", label = model)
      expect_true(is.na(metric_of(result, "rmse", "cv")), label = model)

      ## The step's own class and words on the row, not Boruta's error's
      expect_identical(error_note(result)$class, "horizons_error_boruta", label = model)
      expect_match(error_of(result), step[[model]], label = model)
      expect_match(error_of(result), "Boruta feature selection failed: Boruta could not run",
                   fixed = TRUE, label = model)

    }

  })

  it("keeps a failure's root class on its error note, and its backtrace there only under keep_traces", {

    local_mocked_bindings(define_model_spec = function(...) stop("no spec for this model"))

    run <- function(keep_traces) {
      evaluate_single_config(config_row = make_eval_config(), split = setup$split, cv_folds = setup$folds,
                             role_map = setup$role_map, grid_size = 2, bayesian_iter = 0, seed = 42L,
                             keep_traces = keep_traces)
    }

    kept  <- run(TRUE)
    plain <- run(FALSE)

    expect_identical(error_note(kept)$class, "simpleError")
    expect_type(error_note(kept)$trace[[1]], "character")
    expect_gt(length(error_note(kept)$trace[[1]]), 0L)

    expect_identical(error_note(plain)$class, "simpleError")
    expect_null(error_note(plain)$trace[[1]])

  })

  it("keeps a caught warning's root class on its notes row, and NA on a warning known only from tune's notes", {

    real_recipe <- build_recipe
    local_mocked_bindings(
      build_recipe      = function(...) {
        warning("the recipe stage warned", call. = FALSE)
        real_recipe(...)
      },
      ## A warning a fit raised inside tune reaches the configuration only
      ## as the text tune kept
      tune_note_records = function(...) text_records("a fold's fit warned")
    )

    row <- evaluate_single_config(config_row = make_eval_config(), split = setup$split, cv_folds = setup$folds,
                                  role_map = setup$role_map, grid_size = 2, bayesian_iter = 0, prune = FALSE,
                                  seed = 42L)

    caught <- row$notes[grepl("the recipe stage warned", row$notes$note, fixed = TRUE), , drop = FALSE]
    noted  <- row$notes[grepl("a fold's fit warned", row$notes$note, fixed = TRUE), , drop = FALSE]

    expect_identical(status_of(row), "success")
    expect_identical(c(caught$type, noted$type), c("warning", "warning"))
    expect_identical(caught$class, "simpleWarning")
    expect_identical(noted$class, NA_character_)

  })

  it("returns a slice of the six tables with no reading, parameter or candidate on failure", {

    ## A spec that fails as it is built: an unknown model is refused at the
    ## door, and one reaching the builder is an internal error
    local_mocked_bindings(define_model_spec = function(...) stop("no spec for this model"))
    config <- make_eval_config()

    result <- evaluate_single_config(
      config_row    = config,
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 42L
    )

    ## A reading that was not taken is not a row, so the slice binds with
    ## the scored ones into tables with no gap to fill
    expect_identical(names(result), EVALUATION_TABLES)
    expect_identical(c(nrow(result$metrics), nrow(result$params), nrow(result$candidates)), c(0L, 0L, 0L))
    expect_identical(c(nrow(result$results), nrow(result$search)), c(1L, 1L))
    expect_identical(result$notes$type, "error")
    expect_identical(table_findings(result, "test_cfg_001", "SOC"), character(0))
    expect_true(is.na(metric_of(result, "rmse")))
    expect_null(chosen_params(result))

  })

})

## =========================================================================
## Pruning
## =========================================================================

describe("evaluate_single_config() - pruning", {

  setup  <- make_eval_setup()
  config <- make_eval_config()

  ## Prune threshold of 9999 will prune any realistic model (RPD < 9999).
  ## tune_bayes() is wrapped to record whether the Bayesian stage ran.
  bayes_ran  <- FALSE
  real_bayes <- tune::tune_bayes

  result <- testthat::with_mocked_bindings(
    evaluate_single_config(
      config_row      = config,
      split           = setup$split,
      cv_folds        = setup$folds,
      role_map        = setup$role_map,
      grid_size       = 2,
      bayesian_iter   = 5,
      prune           = TRUE,
      prune_threshold = 9999,
      seed            = 42L
    ),
    tune_bayes = function(...) {
      bayes_ran <<- TRUE
      real_bayes(...)
    },
    .package = "tune"
  )

  it("returns 'search_skipped' status when grid RPD is below threshold, and skips the Bayesian stage", {

    expect_equal(status_of(result), "search_skipped")
    expect_false(bayes_ran)

  })

  it("still computes metrics when its search is skipped (from grid search)", {

    ## Configs whose search was skipped still get last_fit metrics
    expect_false(is.na(metric_of(result, "rmse")))
    expect_false(is.na(metric_of(result, "rsq_trad")))

  })

  it("records the gate's reading in its search row (the threshold is the run's setting)", {

    expect_identical(result$search$below_prune_threshold, TRUE)

  })

})

## =========================================================================
## The prune gate reads only candidates scored on every fold (#101)
## =========================================================================

describe("evaluate_single_config() - the prune gate under the fold rule (#101)", {

  it("reads the best candidate scored on every fold, not one that missed a fold", {

    setup <- make_eval_setup()

    run <- function(...) {
      suppressWarnings(evaluate_single_config(
        config_row      = make_eval_config(),
        split           = setup$split,
        cv_folds        = setup$folds,
        role_map        = setup$role_map,
        grid_size       = 3,
        bayesian_iter   = 1,
        prune           = TRUE,
        seed            = 42L,
        ...
      ))
    }

    ## The grid's candidates by RPD, from a run that keeps its grid result
    ## (the first tune_grid() call; the Bayesian search makes its own)
    real_grid <- tune::tune_grid
    grid      <- NULL
    local_mocked_bindings(tune_grid = function(...) {
      res <- real_grid(...)
      if (is.null(grid)) grid <<- res
      res
    }, .package = "tune")
    run(prune_threshold = 0)

    cm  <- tune::collect_metrics(grid)
    rpd <- cm[cm$.metric == "rpd", ]
    rpd <- rpd[order(-rpd$mean), ]

    ## The test needs two distinct best candidates for its threshold to sit
    ## between; every draw here is seeded, so a tie is a change to fail on
    expect_gt(rpd$mean[1], rpd$mean[2])

    ## The best candidate is marked as missing a fold, and the threshold sits
    ## between it and the next: read alone, the next is below it
    real_metrics <- tune::collect_metrics
    local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      out <- real_metrics(x, ..., summarize = summarize)
      if (!summarize && ".config" %in% names(out)) {
        out$.estimate[out$.config == rpd$.config[1] & out$id == "Fold1"] <- NA_real_
      }
      out
    }, .package = "tune")

    result <- run(prune_threshold = mean(rpd$mean[1:2]))

    expect_identical(result$search$below_prune_threshold, TRUE)
    expect_identical(status_of(result), "search_skipped")

    ## Under debug a candidate missing a fold stops the call, since leaving
    ## it out is containment
    expect_error(run(prune_threshold = 0, debug = TRUE), "a candidate was not scored on every fold",
                 fixed = TRUE, class = "horizons_error_run")

  })

})


## =========================================================================
## The metric it is given chooses the hyperparameters
## =========================================================================
## One metric tunes and ranks: it leads the metric set the search optimizes,
## it chooses among the candidates with it on every fold, and with none the
## configuration fails, naming it. The grid's folds are scored by hand here,
## so the metrics can disagree on purpose.

describe("evaluate_single_config() - the metric it is given chooses the hyperparameters", {

  setup <- make_eval_setup()

  ## A grid of two candidates, its per-fold metrics rewritten by `score`
  ## (one fold's metrics and the fold's position) before anything reads them
  run_scored <- function(metric, score, ...) {

    real_grid <- tune::tune_grid
    local_mocked_bindings(tune_grid = function(...) {
      res <- real_grid(...)
      for (f in seq_len(nrow(res))) res$.metrics[[f]] <- score(res$.metrics[[f]], f)
      res
    }, .package = "tune")

    suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      prune         = FALSE,
      seed          = 42L,
      metric        = metric,
      ...
    ))

  }

  it("takes the candidate best on the metric it is given, where RMSE and RPD disagree", {

    ## On every fold the first candidate has the lower RMSE and the second
    ## the higher RPD
    disagree <- function(m, f) {
      cand <- match(m$.config, sort(unique(m$.config)))
      m$.estimate[m$.metric == "rmse"] <- c(1, 2)[cand[m$.metric == "rmse"]]
      m$.estimate[m$.metric == "rpd"]  <- c(1, 3)[cand[m$.metric == "rpd"]]
      m
    }

    by_rmse <- run_scored("rmse", disagree)
    by_rpd  <- run_scored("rpd", disagree)

    expect_identical(c(status_of(by_rmse), status_of(by_rpd)), c("success", "success"))
    expect_equal(c(metric_of(by_rmse, "rmse", "cv"), metric_of(by_rmse, "rpd", "cv")), c(1, 1))
    expect_equal(c(metric_of(by_rpd, "rmse", "cv"), metric_of(by_rpd, "rpd", "cv")), c(2, 3))
    expect_false(identical(chosen_params(by_rmse), chosen_params(by_rpd)))

  })

  it("hands the Bayesian search the whole metric set, led by the metric it is given", {

    seen <- list()
    local_mocked_bindings(bayes_search = function(..., initial, metrics) {
      seen[[length(seen) + 1L]] <<- names(attributes(metrics)$metrics)
      list(results = initial, n_dropped = 0L, n_iter = 0L, stop = "completed")
    })

    for (m in c("ccc", DEFAULT_METRIC)) {
      suppressWarnings(evaluate_single_config(
        config_row = make_eval_config(), split = setup$split, cv_folds = setup$folds,
        role_map = setup$role_map, grid_size = 2, bayesian_iter = 5, seed = 42L, metric = m
      ))
    }

    expect_identical(seen, list(c("ccc", setdiff(names(METRICS), "ccc")),
                                c(DEFAULT_METRIC, setdiff(names(METRICS), DEFAULT_METRIC))))

  })

  it("fails a configuration with no grid candidate that has the metric on every fold, naming the metric and why", {

    ## ccc undefined on the first fold for every candidate, as on a fold whose
    ## predictions are constant
    no_ccc <- function(m, f) {
      if (f == 1) m$.estimate[m$.metric == "ccc"] <- NA_real_
      m
    }

    row <- run_scored("ccc", no_ccc)

    expect_identical(status_of(row), "failed")
    expect_match(error_of(row),
                 "no grid candidate was scored on every fold by ccc: ccc is undefined on a fold whose predictions or measured values are all the same",
                 fixed = TRUE)
    expect_identical(metric_of(row, "ccc", "cv"), NA_real_)

    ## The same grid under RMSE chooses: the fold rule reads the metric that
    ## chooses, and the row's ccc is NA, which its line says
    ok <- run_scored("rmse", no_ccc)

    expect_identical(status_of(ok), "success")
    expect_identical(metric_of(ok, "ccc", "cv"), NA_real_)
    expect_match(warnings_of(ok), "Cross-validated ccc is NA", fixed = TRUE, all = FALSE)

  })

  it("fails a configuration whose grid candidates have the metric on no fold at all, naming the metric and why", {

    ## ccc undefined on every fold for every candidate, as for a model that
    ## predicts a constant: tune's own ranking has no candidate left to read
    never_ccc <- function(m, f) {
      m$.estimate[m$.metric == "ccc"] <- NA_real_
      m
    }

    row <- run_scored("ccc", never_ccc)

    expect_identical(status_of(row), "failed")
    expect_match(error_of(row),
                 "no grid candidate was scored on every fold by ccc: ccc is undefined on a fold whose predictions or measured values are all the same",
                 fixed = TRUE)
    expect_identical(error_note(row)$class, "horizons_error_run")

  })

  it("fails a configuration whose every candidate has an rsq_trad of -Inf on a fold, naming the metric and why", {

    ## One fold's measured values all the same: SST is 0 there, so every
    ## candidate's rsq_trad is -Inf on it, which is no value to compare on
    flat_fold <- function(m, f) {
      if (f == 1) m$.estimate[m$.metric == "rsq_trad"] <- -Inf
      m
    }

    row <- run_scored("rsq_trad", flat_fold)

    expect_identical(status_of(row), "failed")
    expect_match(error_of(row),
                 "no grid candidate was scored on every fold by rsq_trad: rsq_trad is undefined on a fold whose measured values are all the same",
                 fixed = TRUE)
    expect_identical(metric_of(row, "rsq_trad", "cv"), NA_real_)

  })

})

## =========================================================================
## A Bayesian search that proposes a grid point again
## =========================================================================
## tune pools the folds of candidates with equal hyperparameters, so both the
## grid point and the iteration that repeated it report twice the folds drawn.
## Counted that way, both were left out as incomplete and the choice moved
## (a plsr search on 150 rows: 2 of 8 seeds). This is one of those seeds.

describe("evaluate_single_config() - a Bayesian search that repeats a grid point", {

  it("chooses as tune does, counting each candidate on its own folds", {

    skip_unless_slow_tier()

    obj <- make_eval_object(n = 150, n_wn = 40, n_configs = 1)
    set.seed(8)
    X <- as.matrix(obj$data$analysis[, grep("^wn_", names(obj$data$analysis))])
    obj$data$analysis$SOC <- 3 + as.numeric(X %*% stats::rnorm(40, sd = 0.3)) + stats::rnorm(150, sd = 0.5)
    obj$data$analysis$SOC <- obj$data$analysis$SOC - min(obj$data$analysis$SOC) + 0.1

    set.seed(42)
    split <- rsample::initial_split(obj$data$analysis, prop = 0.8)
    folds <- rsample::vfold_cv(rsample::training(split), v = 5)
    train <- rsample::training(split)

    config <- obj$config$configs[1, ]
    config$model <- "plsr"

    set.seed(42, kind = "Mersenne-Twister")
    rec <- build_recipe(config, train, obj$data$role_map)
    wf  <- workflows::workflow() |> workflows::add_recipe(rec) |>
      workflows::add_model(define_model_spec("plsr"))
    prepped <- recipes::prep(rec)
    baked   <- recipes::bake(prepped, NULL)
    preds   <- baked[, prepped_predictors(prepped, baked)]
    ps <- cap_by_data(dials::finalize(apply_tune_ranges(workflows::extract_parameter_set_dials(wf), TUNE_RANGES),
                                      preds),
                      ncol(preds), min_analysis_rows(folds))
    tm <- tuning_metric_set("none", outcome_range = c(0, Inf))

    grid    <- tune::.check_grid(grid = 10L, workflow = wf, pset = ps)
    grid_rs <- suppressMessages(tune::tune_grid(wf, folds, grid = grid, metrics = tm, param_info = ps,
                                                control = tune::control_grid(verbose = FALSE)))
    set.seed(42, kind = "Mersenne-Twister")
    bayes <- suppressMessages(tune::tune_bayes(wf, folds, initial = grid_rs, iter = 15, param_info = ps,
                                               metrics = tm, control = tune::control_bayes(verbose = FALSE,
                                                                                           no_improve = 10)))

    ## The fixture repeats a proposal: tune reports some candidate on ten folds
    summary <- tune::collect_metrics(bayes)
    expect_true(any(summary$.metric == "rmse" & summary$n == 10L))

    chosen <- select_complete(bayes, "rmse", 5L)
    expect_identical(chosen$.config, tune::select_best(bayes, metric = "rmse")$.config)
    expect_null(incomplete_note(bayes, "rmse", 5L, n_grid = nrow(grid)))
    cv <- cv_metric_rows(bayes, chosen, 5L)
    expect_false(anyNA(cv$.estimate[cv$.metric %in% c("rmse", "rpd")]))

  })

})


## =========================================================================
## Tuning metrics are on the original scale (#49 / #38)
## =========================================================================
## The response transform is a skip = TRUE recipe step, so tune never applies
## it to the assessment set. Before tuning_metric_set() the prune gate
## compared original-scale truth to log-scale predictions and stamped healthy
## log models "pruned". This fixture has a strong log-linear signal, so a
## correctly scored grid search must clear prune_threshold = 1.0 comfortably.
## It is also this file's only log-transformed run: test predictions scored
## without the back-transform fail the original-scale RPD check below.

describe("evaluate_single_config() - tuning on the original scale", {

  setup <- make_eval_setup(n = 100, n_wn = 30)

  ## Overwrite the fixture's outcome with a strong log-linear one, keeping
  ## the split/fold row membership from make_eval_setup(). The signal is the
  ## peak's apex and its flanks (bands 15 to 17 of 30, make_signal_spectra()),
  ## interior wavenumbers the SG window (9) does not trim away, centered so
  ## log1p(SOC) spreads about 1.5 with a standard deviation near 0.5. The
  ## elastic net is linear in log space, so original-scale test RPD lands
  ## around 8 when the grid is scored honestly; scored cross-scale the same
  ## grid reads below 1 and the config is pruned.
  set.seed(4902)
  wn_names <- paste0("wn_", seq(4000, by = -2, length.out = 30))
  signal   <- rowMeans(as.matrix(setup$data[, wn_names[15:17]]))
  setup$data$SOC <- expm1(1.5 + 2.4 * (signal - mean(signal)) +
                            stats::rnorm(nrow(setup$data), sd = 0.05))
  setup$split$data <- setup$data
  setup$folds <- suppressWarnings(
    rsample::vfold_cv(rsample::training(setup$split), v = 3, strata = "SOC")
  )

  config <- make_eval_config(model = "elastic_net", transformation = "log")

  ## bayesian_iter = 1: the prune gate only runs when there is a Bayesian
  ## stage to skip (#38), and this test is about the gate. The budget rule,
  ## which would raise the stage to ten points a parameter, is held off, so
  ## the stage is the one iteration.
  ##
  ## show_best() is wrapped, passing through, to record the results the
  ## hyperparameters are chosen from (its last call is the choice; the prune
  ## gate's is on the grid). The returned row cannot show whether the
  ## Bayesian stage ran here, since the stage's one candidate need not
  ## change the choice.
  real_show_best <- tune::show_best
  selected_from  <- NULL

  result <- with_mocked_bindings(with_mocked_bindings(
    evaluate_single_config(
      config_row      = config,
      split           = setup$split,
      cv_folds        = setup$folds,
      role_map        = setup$role_map,
      grid_size       = 3,
      bayesian_iter   = 1,
      prune           = TRUE,
      prune_threshold = 1.0,
      seed            = 42L
    ),
    show_best = function(x, ...) {
      selected_from <<- x
      real_show_best(x, ...)
    },
    .package = "tune"
  ), BAYES_POINTS_PER_PARAM = 0L)

  it("does not prune a healthy log-transformed config at prune_threshold = 1.0", {

    expect_equal(status_of(result), "success")

    ## Not pruned, so the Bayesian stage ran and its results were kept: the
    ## choice was made from tune_bayes() iteration results, the grid's
    ## candidates at .iter 0 and the one iteration's at .iter 1.
    expect_s3_class(selected_from, "iteration_results")
    expect_equal(sort(unique(tune::collect_metrics(selected_from)$.iter)), c(0, 1))

  })

  it("reports an original-scale test RPD consistent with the strong signal", {

    expect_gt(metric_of(result, "rpd"), 1.5)

  })

})

## =========================================================================
## The prune gate is a no-op without a Bayesian stage (#38)
## =========================================================================
## The gate decides whether to skip Bayesian optimization. With
## bayesian_iter = 0 there is none to skip, yet a config below the threshold
## was labeled "pruned", and evaluate() and fit() treat that label as a
## fallback rank.

describe("evaluate_single_config() - prune gate at bayesian_iter = 0 (#38)", {

  setup  <- make_eval_setup()
  config <- make_eval_config()

  ## A threshold no model clears: with a Bayesian stage this config is pruned
  ## (see the pruning block above).
  result <- suppressWarnings(evaluate_single_config(
    config_row      = config,
    split           = setup$split,
    cv_folds        = setup$folds,
    role_map        = setup$role_map,
    grid_size       = 2,
    bayesian_iter   = 0,
    prune           = TRUE,
    prune_threshold = 9999,
    seed            = 42L
  ))

  it("labels the config a success, since no Bayesian stage was skipped", {

    expect_equal(status_of(result), "success")

  })

  it("still records that the config fell below the threshold", {

    ## The quality signal is kept apart from the status label, so fit() can
    ## warn at bayesian_iter = 0, where nothing is pruned.
    expect_identical(result$search$below_prune_threshold, TRUE)

  })

  it("records no reading when prune = FALSE", {

    ## The shared evaluation is this config at bayesian_iter = 0 with
    ## prune = FALSE
    unpruned <- esc()

    expect_identical(unpruned$search$below_prune_threshold, NA)

  })

  it("defaults prune_threshold to 1.0, the value evaluate() passes", {

    expect_identical(formals(evaluate_single_config)$prune_threshold, 1.0)
    expect_identical(formals(evaluate_single_config)$prune_threshold,
                     formals(evaluate)$prune_threshold)

  })

})


## =========================================================================
## A Bayesian search that fails keeps the grid's choice, and the row says so
## (#209)
## =========================================================================

describe("evaluate_single_config() - a Bayesian search that fails (#209)", {

  setup <- make_eval_setup()

  ## The search's own size, which the budget rule would raise for rf's two
  ## parameters: these tests need a Bayesian stage, not the rule
  run <- function(grid_size) {
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = grid_size,
      bayesian_iter = 2,
      prune         = FALSE,
      seed          = 42L
    ))
  }

  it("keeps the grid's choice and records on the row that the search failed", {

    ## A grid of one gives tune_bayes() a single initial point; it needs two,
    ## so the search aborts every time. configure() refuses this combination,
    ## but the unit takes its sizes directly. The recorder is the pruning
    ## test's, shown here to see a search that does run.
    bayes_ran  <- FALSE
    real_bayes <- tune::tune_bayes
    local_mocked_bindings(tune_bayes = function(...) {
      bayes_ran <<- TRUE
      real_bayes(...)
    }, .package = "tune")

    result <- run(grid_size = 1)

    expect_true(bayes_ran)
    expect_equal(status_of(result), "success")
    expect_true(any(grepl(
      "The Bayesian search failed, so the hyperparameters were chosen from the grid alone",
      warnings_of(result), fixed = TRUE
    )))

    ## The row's record of the search: it failed before its first iteration
    expect_identical(result$search$bayes_stop, "stopped_on_error")
    expect_identical(result$search$bayes_iter, 0L)

    ## A substitution warning of the unit's, which evaluate() lifts to its log
    records <- attr(result, "unit_records")
    expect_identical(records$class[records$type == "warning" &
                                     startsWith(records$cause, "The Bayesian search failed")],
                     "horizons_warning_substitution")

  })

  it("does not fall back under debug: the search's failure stops the call", {

    expect_error(evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 1,
      bayesian_iter = 2,
      seed          = 42L,
      debug         = TRUE
    ))

  })

  ## tune recovers from an error in its search loop by returning the
  ## iterations finished so far; here the second Gaussian-process
  ## prediction fails, so one iteration has finished
  gp_fails_at <- function(n, raise = function() stop("the GP broke")) {
    real_pred_gp <- tune:::pred_gp
    calls        <- 0L
    function(...) {
      calls <<- calls + 1L
      if (calls == n) raise()
      real_pred_gp(...)
    }
  }

  it("keeps the iterations a search finished before it stopped, and says so with the cause", {

    local_mocked_bindings(pred_gp = gp_fails_at(2L), .package = "tune")

    real_select <- select_complete
    chosen_from <- NULL
    local_mocked_bindings(select_complete = function(results, ...) {
      chosen_from <<- results
      real_select(results, ...)
    })

    result <- run(grid_size = 2)

    expect_equal(status_of(result), "success")
    expect_identical(max(chosen_from$.iter), 1L)

    ## It began a second iteration, which failed, and kept the first
    expect_identical(result$search$bayes_stop, "stopped_on_error")
    expect_identical(result$search$bayes_iter, 2L)
    expect_true(any(grepl(
      "The Bayesian search stopped early, after 1 iteration, so the hyperparameters were chosen from those and the grid: the GP broke",
      warnings_of(result), fixed = TRUE
    )))

    records <- attr(result, "unit_records")
    expect_identical(records$class[startsWith(records$cause, "The Bayesian search stopped early")],
                     "horizons_warning_substitution")

  })

  it("stops at an error in the search loop under debug, with that error", {

    local_mocked_bindings(pred_gp = gp_fails_at(2L), .package = "tune")

    expect_error(evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 2,
      seed          = 42L,
      debug         = TRUE
    ), "the GP broke", fixed = TRUE)

  })

  it("lets a bug or a systemic stop in the search loop through, which tune would have recovered from", {

    local_mocked_bindings(pred_gp = gp_fails_at(2L, function() {
      abort_horizons("Broken in the search loop.", kind = "internal")
    }), .package = "tune")
    expect_error(run(grid_size = 2), "Broken in the search loop.", fixed = TRUE,
                 class = "horizons_error_internal")

    local_mocked_bindings(pred_gp = gp_fails_at(2L, function() {
      abort_horizons("The run cannot go on.", kind = "run", class = "horizons_error_systemic")
    }), .package = "tune")
    expect_error(run(grid_size = 2), "The run cannot go on.", fixed = TRUE,
                 class = "horizons_error_systemic")

  })

  it("raises a Ctrl-C during the search again once tune has returned, rather than keeping the iterations before it", {

    ## tune's on.exit() return cancels the interrupt's unwind as it does an
    ## error's, so without the record the search's first iteration came back
    ## as the configuration's result
    local_mocked_bindings(pred_gp = gp_fails_at(2L, rlang::interrupt), .package = "tune")

    got <- tryCatch(run(grid_size = 2), interrupt = function(i) "interrupted")

    expect_identical(got, "interrupted")

  })

  it("stops under debug when a candidate the search proposed fails in every fold", {

    ## The engine fails on every Bayesian candidate and on none of the grid's:
    ## tune drops such a candidate without a note, and the search returns
    in_search   <- FALSE
    real_glmnet <- glmnet::glmnet
    real_bayes  <- tune::tune_bayes
    local_mocked_bindings(glmnet = function(...) {
      if (in_search) stop("the engine broke on a Bayesian candidate")
      real_glmnet(...)
    }, .package = "glmnet")
    local_mocked_bindings(tune_bayes = function(...) {
      in_search <<- TRUE
      on.exit(in_search <<- FALSE)
      real_bayes(...)
    }, .package = "tune")

    search <- function(debug) {
      suppressWarnings(evaluate_single_config(
        config_row    = make_eval_config(model = "elastic_net"),
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        grid_size     = 3,
        bayesian_iter = 2,
        seed          = 42L,
        debug         = debug
      ))
    }

    contained <- search(debug = FALSE)
    expect_equal(status_of(contained), "success")
    expect_true(any(grepl("The Bayesian search produced no results", warnings_of(contained), fixed = TRUE)))

    expect_error(search(debug = TRUE), "failed in every fold, and tune keeps no record of why: All models failed for:",
                 fixed = TRUE, class = "horizons_error_run")

  })

  it("stops under debug when a candidate the search proposed fails on one fold, with tune's error", {

    skip_unless_slow_tier()

    ## The engine fails, in the search only, on the one fold whose analysis
    ## rows lack the first training row: tune keeps the candidate's other
    ## folds and a note for that one. The search is the two iterations
    ## asked for, the budget rule held off.
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    in_search   <- FALSE
    value       <- rsample::training(setup$split)$SOC[1]
    real_glmnet <- glmnet::glmnet
    real_bayes  <- tune::tune_bayes
    local_mocked_bindings(glmnet = function(x, y, ...) {
      if (in_search && length(y) > 15 && !any(y == value)) {
        stop("the engine broke on one fold of a Bayesian candidate")
      }
      real_glmnet(x, y, ...)
    }, .package = "glmnet")
    local_mocked_bindings(tune_bayes = function(...) {
      in_search <<- TRUE
      on.exit(in_search <<- FALSE)
      real_bayes(...)
    }, .package = "tune")

    err <- tryCatch(suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = "elastic_net"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 3,
      bayesian_iter = 2,
      seed          = 42L,
      debug         = TRUE
    )), error = function(e) e)

    expect_s3_class(err, "horizons_error_run")
    expect_match(conditionMessage(err), "a fit failed inside tune", fixed = TRUE)
    expect_match(conditionMessage(err), "the engine broke on one fold of a Bayesian candidate", fixed = TRUE)

  })

  it("counts a candidate the search proposed that failed in every fold among the candidates left out", {

    ## As above: tune drops each Bayesian candidate, and its iteration log is
    ## the only record of them, read outside debug too. The search is the two
    ## iterations asked for, the budget rule held off.
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    in_search   <- FALSE
    real_glmnet <- glmnet::glmnet
    real_bayes  <- tune::tune_bayes
    local_mocked_bindings(glmnet = function(...) {
      if (in_search) stop("the engine broke on a Bayesian candidate")
      real_glmnet(...)
    }, .package = "glmnet")
    local_mocked_bindings(tune_bayes = function(...) {
      in_search <<- TRUE
      on.exit(in_search <<- FALSE)
      real_bayes(...)
    }, .package = "tune")

    result <- suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = "elastic_net"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 3,
      bayesian_iter = 2,
      seed          = 42L
    ))

    ## Both iterations' candidates, beside the grid's three
    expect_equal(status_of(result), "success")
    expect_true(any(grepl(
      "2 of 5 candidates were left out of the choice of hyperparameters, not being scored on every fold by rmse.",
      warnings_of(result), fixed = TRUE
    )))

  })

  it("counts a candidate whose resampling errored as a whole among the candidates left out", {

    ## tune's try() catches the error and logs "Couldn't estimate performance",
    ## and the search then stops on an error of its own
    in_search  <- FALSE
    real_grid  <- tune::tune_grid
    real_bayes <- tune::tune_bayes
    local_mocked_bindings(
      tune_grid = function(...) {
        if (in_search) stop("the candidate's resampling broke")
        real_grid(...)
      },
      tune_bayes = function(...) {
        in_search <<- TRUE
        on.exit(in_search <<- FALSE)
        real_bayes(...)
      },
      .package = "tune"
    )

    result <- run(grid_size = 2)

    expect_equal(status_of(result), "success")
    expect_true(any(grepl("The Bayesian search failed", warnings_of(result), fixed = TRUE)))
    expect_true(any(grepl(
      "1 of 3 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse.",
      warnings_of(result), fixed = TRUE
    )))

  })

  it("falls back only from a run failure: a bug inside the search still stops the call", {

    local_mocked_bindings(tune_bayes = function(...) {
      abort_horizons("Broken inside the search.", kind = "internal")
    }, .package = "tune")

    expect_error(run(grid_size = 2), "Broken inside the search.", fixed = TRUE,
                 class = "horizons_error_internal")

  })

  it("records the search's own warnings on the row", {

    real_bayes <- tune::tune_bayes
    local_mocked_bindings(tune_bayes = function(...) {
      warning("the search warned")
      real_bayes(...)
    }, .package = "tune")

    result <- run(grid_size = 2)

    expect_equal(status_of(result), "success")
    expect_true("the search warned" %in% warnings_of(result))

  })

  it("records it when the search returns without an iteration past the grid", {

    ## tune drops a candidate that fails in every fold, as this one does, and
    ## returns rather than erroring: the result holds only the grid.
    local_mocked_bindings(
      more_results = function(...) simpleError("All models failed for: x"),
      .package     = "tune"
    )

    result <- run(grid_size = 2)

    expect_equal(status_of(result), "success")
    expect_true(any(grepl(
      "The Bayesian search produced no results, so the hyperparameters were chosen from the grid alone.",
      warnings_of(result), fixed = TRUE
    )))

    ## Every iteration it was given began, and no error ended it
    expect_identical(result$search$bayes_stop, "completed")
    expect_identical(result$search$bayes_iter, 2L)

  })

})


describe("evaluate_single_config() - the Bayesian budget per tuned parameter", {

  it("gives a three-parameter model's search ten points a parameter less the grid, and a one-parameter model what was asked", {

    skip_if_not_installed("Cubist")

    asked <- list()
    local_mocked_bindings(bayes_search = function(..., initial, iter) {
      asked[[length(asked) + 1L]] <<- iter
      list(results = initial, n_dropped = 0L, n_iter = 0L, stop = "completed")
    })

    setup <- make_eval_setup(n = 40, n_wn = 12)
    run   <- function(model) {
      suppressWarnings(evaluate_single_config(config_row = make_eval_config(model = model), split = setup$split,
                                              cv_folds = setup$folds, role_map = setup$role_map, grid_size = 2,
                                              bayesian_iter = 3, seed = 42L, isolate = FALSE))
    }

    expect_identical(status_of(run("cubist")), "success")
    expect_identical(asked[[1]], 28L)

    ## rf tunes two: 20 points less the grid
    expect_identical(status_of(run("rf")), "success")
    expect_identical(asked[[2]], 18L)

  })

})


describe("evaluate_single_config() - the Bayesian search's stopping rule", {

  ## rf on a few rows, with a search long enough that the rule ends it well
  ## before its budget: no_improve = 1 stops at the first iteration that
  ## does not improve on the best. The budget rule is held off, so the
  ## search runs the iterations asked for, and the search's result is kept
  ## to read each iteration from.
  run_rf <- function(no_improve, bayesian_iter) {
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    real_search <- bayes_search
    seen        <- new.env()
    local_mocked_bindings(bayes_search = function(...) {
      seen$search <- real_search(...)
      seen$search
    })
    setup <- make_eval_setup(n = 40, n_wn = 12)
    row   <- suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = bayesian_iter,
      no_improve    = no_improve,
      seed          = 42L
    ))
    list(row = row, results = seen$search$results)
  }

  it("stops by the rule and records the iterations it began, and with FALSE runs every one", {

    stopped <- run_rf(1L, 20)
    n_iter  <- stopped$row$search$bayes_iter
    expect_identical(status_of(stopped$row), "success")
    expect_identical(stopped$row$search$bayes_stop, "no_improve")
    expect_gte(n_iter, 1L)
    expect_lt(n_iter, 20L)

    ## The limit used was 1: every iteration before the last improved on the
    ## best, and the last did not
    expect_identical(improved_each(stopped$results, n_iter), c(rep(TRUE, n_iter - 1L), FALSE))

    ## FALSE runs past where the limit stopped, to every iteration asked for
    full <- run_rf(FALSE, n_iter + 2L)
    expect_identical(status_of(full$row), "success")
    expect_identical(full$row$search$bayes_stop, "completed")
    expect_identical(full$row$search$bayes_iter, n_iter + 2L)

  })

  it("records no search on a row that ran none", {

    row <- esc()
    expect_identical(row$search$bayes_iter, NA_integer_)
    expect_identical(row$search$bayes_stop, NA_character_)

  })

  it("keeps how far its search went on the row, failed or not, as fit() keeps it on a member", {

    ## The search stops by the rule at its fourth iteration, and the choice
    ## after it fails, reading a result that is not there
    local_mocked_bindings(bayes_search = function(...) {
      list(results = NULL, n_dropped = 0L, n_iter = 4L, stop = "no_improve")
    })

    setup <- make_eval_setup(n = 40, n_wn = 12)
    row   <- suppressWarnings(evaluate_single_config(
      config_row = make_eval_config(), split = setup$split, cv_folds = setup$folds,
      role_map = setup$role_map, grid_size = 2, bayesian_iter = 20, seed = 42L
    ))

    expect_identical(status_of(row), "failed")
    expect_identical(row$search$bayes_iter, 4L)
    expect_identical(row$search$bayes_stop, "no_improve")

  })

})

## =========================================================================
## Each stage's failure exit
## =========================================================================
## The recipe and model stages' exits are pinned by the failure-path tests
## above. Each later stage is a labeled step of the configuration's unit and,
## when it errors, the failed row names the stage; each case asserts the stage
## and the cause.

describe("evaluate_single_config() - each stage's failure exit", {

  run_on_shared <- function(prune = FALSE) {

    setup <- make_eval_setup()

    evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      prune         = prune,
      seed          = 42L
    )

  }

  expect_failed_at <- function(result, stage, cause) {

    expect_equal(status_of(result), "failed")
    expect_match(error_of(result), paste0("^", stage, " failed: "))
    expect_match(error_of(result), cause, fixed = TRUE)
    expect_true(all(is.na(c(metric_of(result, "rmse"), metric_of(result, "rpd"),
                            metric_of(result, "rmse", "cv"), metric_of(result, "rpd", "cv")))))

  }

  it("names the workflow stage when the model cannot join the workflow", {

    local_mocked_bindings(define_model_spec = function(...) "not a model specification")

    expect_failed_at(run_on_shared(), "Workflow creation", "model_spec")

  })

  it("names the parameter finalization when the tuning bounds cannot be set", {

    ## rf's mtry bound is set from the prepped recipe's predictors
    local_mocked_bindings(cap_by_data = function(...) stop("the bounds broke"))

    expect_failed_at(run_on_shared(), "Parameter finalization", "the bounds broke")

  })

  it("names the parameter finalization when the configured ranges cannot be applied", {

    local_mocked_bindings(apply_tune_ranges = function(...) stop("the ranges broke"))

    expect_failed_at(run_on_shared(), "Parameter finalization", "the ranges broke")

  })

  it("names the configuration's evaluation when a failure arises outside every stage", {

    ## The tuning metric set is built between the labeled stages
    local_mocked_bindings(tuning_metric_set = function(...) stop("no metric set"))

    expect_failed_at(run_on_shared(), "Evaluation", "no metric set")

  })

  it("names the grid search when tune_grid() errors", {

    local_mocked_bindings(tune_grid = function(...) stop("the grid broke"),
                          .package = "tune")

    result <- run_on_shared()

    expect_failed_at(result, "Grid search", "the grid broke")
    expect_identical(error_note(result)$class, "simpleError")
    expect_true(result$results$runtime_secs > 0)

  })

  it("names the prune check when it errors", {

    ## The grid stage ranks its candidates by RMSE; the prune check, by RPD
    real_rank <- rank_complete
    local_mocked_bindings(rank_complete = function(results, metric, ...) {
      if (identical(metric, "rpd")) stop("the ranking broke")
      real_rank(results, metric, ...)
    })

    expect_failed_at(run_on_shared(prune = TRUE), "Prune check", "the ranking broke")

  })

  it("names the parameter selection when it errors", {

    local_mocked_bindings(select_complete = function(...) stop("nothing to select"))

    expect_failed_at(run_on_shared(), "Parameter selection", "nothing to select")

  })

  it("names the parameter selection when the chosen candidate's warnings cannot be read", {

    local_mocked_bindings(candidate_of = function(...) stop("the candidate is unreadable"))

    expect_failed_at(run_on_shared(), "Parameter selection", "the candidate is unreadable")

  })

  it("names the parameter selection when the candidates left out cannot be counted", {

    local_mocked_bindings(incomplete_note = function(...) stop("the count broke"))

    expect_failed_at(run_on_shared(), "Parameter selection", "the count broke")

  })

  it("names the cross-validated metrics when they cannot be read", {

    local_mocked_bindings(cv_metric_rows = function(...) stop("metrics unreadable"))

    expect_failed_at(run_on_shared(), "Cross-validated metrics", "metrics unreadable")

  })

  it("names the workflow finalization when it errors", {

    local_mocked_bindings(finalize_workflow = function(...) stop("cannot finalize"),
                          .package = "tune")

    expect_failed_at(run_on_shared(), "Workflow finalization", "cannot finalize")

  })

  it("names the test-set evaluation when last_fit() errors", {

    local_mocked_bindings(last_fit = function(...) stop("the last fit broke"),
                          .package = "tune")

    expect_failed_at(run_on_shared(), "Test evaluation", "the last fit broke")

  })

  it("names the test-set evaluation when the final fit's predictions cannot be collected", {

    ## Broken only once the selection record has been read, so the error
    ## arises at the runner's own call, after last_fit() returned
    record_read  <- FALSE
    real_reports <- selection_reports
    real_collect <- tune::collect_predictions

    local_mocked_bindings(selection_reports = function(...) {
      out <- real_reports(...)
      record_read <<- TRUE
      out
    })
    local_mocked_bindings(collect_predictions = function(...) {
      if (record_read) stop("the predictions broke")
      real_collect(...)
    }, .package = "tune")

    result <- run_on_shared()

    expect_true(record_read)
    expect_failed_at(result, "Test evaluation", "the predictions broke")

  })

  it("names the selection record when it cannot be read from the final fit", {

    local_mocked_bindings(selection_reports = function(...) stop("the record broke"))

    expect_failed_at(run_on_shared(), "Selection record", "the record broke")

  })

  it("names the back-transformation when it errors", {

    ## The tuning metrics back-transform inside tune; the runner's own call
    ## comes after last_fit()
    last_fit_done <- FALSE
    real_last_fit <- tune::last_fit
    real_bt       <- back_transform_predictions

    local_mocked_bindings(last_fit = function(...) {
      last_fit_done <<- TRUE
      real_last_fit(...)
    }, .package = "tune")
    local_mocked_bindings(back_transform_predictions = function(...) {
      if (last_fit_done) stop("the inverse broke")
      real_bt(...)
    })

    expect_failed_at(run_on_shared(), "Back-transformation", "the inverse broke")

  })

  it("names the test metrics when the test rows cannot be scored", {

    local_mocked_bindings(compute_original_scale_metrics = function(...) stop("the test rows could not be scored"))

    expect_failed_at(run_on_shared(), "Test metrics", "the test rows could not be scored")

  })

})


## =========================================================================
## A run whose stages warn and whose test metrics cannot be computed
## =========================================================================
## One run, read by four tests: every stage's warnings reach the
## configuration's notes (#96); test metrics that cannot be computed come
## back as six NA readings; a CV metric left NA is named in a note (the line
## for all six, cv_na_line()'s other wording, is checked with
## cv_metric_rows()); and tune's parallel_over = "everything" is accepted (a
## refusal would fail the build, and every test below with it).
## render_notes() shows five lines besides the package's notes, most
## frequent first, and tune adds notes of its own, so each stage's warning
## is raised ten times, more than any note can arrive.

build_esc_mocked <- function() {

  setup <- make_eval_setup()

  real_recipe   <- build_recipe
  real_spec     <- define_model_spec
  real_preds    <- prepped_predictors
  real_grid     <- tune::tune_grid
  real_last_fit <- tune::last_fit

  warn_then <- function(message, f) {
    function(...) {
      for (i in 1:10) warning(message, call. = FALSE)
      f(...)
    }
  }

  result <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      evaluate_single_config(
        config_row    = make_eval_config(),
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        grid_size     = 2,
        bayesian_iter = 0,
        prune         = FALSE,
        parallel_over = "everything",
        seed          = 42L
      ),
      tune_grid = warn_then("the grid stage warned", real_grid),
      last_fit  = warn_then("the test-set stage warned", real_last_fit),
      .package  = "tune"
    ),
    build_recipe       = warn_then("the recipe stage warned", real_recipe),
    define_model_spec  = warn_then("the model stage warned", real_spec),
    prepped_predictors = warn_then("the finalize stage warned", real_preds),
    ## What compute_original_scale_metrics() returns when fewer than two test
    ## rows have both a truth and a prediction; the runner calls it for the
    ## test rows only
    compute_original_scale_metrics = function(...) {
      tibble::tibble(.metric    = c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae"),
                     .estimator = "standard", .estimate = NA_real_, n = 1L)
    },
    ## ccc undefined on a fold, as with constant predictions there; the
    ## other five covered every fold
    cv_metric_rows = function(...) {
      tibble::tibble(.metric   = c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae"),
                     .estimate = c(0.7, 35, 0.4, NA_real_, 1.1, 0.6),
                     std_err   = c(0.1, 5, 0.1, NA_real_, 0.2, 0.1))
    }
  )

  list(setup = setup, result = result)

}

esc_mocked <- function() memo_fixture("esc_mocked", build_esc_mocked)

describe("evaluate_single_config() - a run on parallel_over = 'everything' whose stages warn and whose test metrics cannot be computed", {

  it("carries every stage's warnings into the row's log (#96)", {

    result <- esc_mocked()$result
    expect_equal(status_of(result), "success")

    for (message in c("the recipe stage warned", "the model stage warned",
                      "the finalize stage warned", "the grid stage warned",
                      "the test-set stage warned")) {
      expect_true(any(grepl(message, warnings_of(result), fixed = TRUE)), label = message)
    }

  })

  it("reports all six test metrics as NA readings when they cannot be computed, and says why in a note", {

    result <- esc_mocked()$result
    test   <- result$metrics[result$metrics$set == "test", , drop = FALSE]

    expect_identical(test$.metric, names(METRICS))
    expect_identical(test$.estimate, rep(NA_real_, 6L))
    expect_identical(result$notes$type[startsWith(result$notes$note, "The test-set metrics are NA")], "note")
    expect_true(
      "The test-set metrics are NA: 1 test row has both an observed value and a prediction, and they need two." %in%
        warnings_of(result)
    )

  })

  it("names in a note the cross-validated metrics left NA at the selected parameters", {

    result <- esc_mocked()$result

    expect_identical(metric_of(result, "ccc", "cv"), NA_real_)
    expect_true(paste0("Cross-validated ccc is NA: it could not be computed on every fold, ",
                       "and a cross-validated mean is kept only over every fold.") %in%
                  warnings_of(result))

  })

})


describe("evaluate_single_config() - warnings its caller caught outside the unit", {

  it("keeps them in its notes with its own, deduplicated, and the tree's lines capped (#96)", {

    ## The configuration fails at once, so its warnings are the caller's
    ## alone: seven distinct, one of them twice
    setup <- make_eval_setup()
    local_mocked_bindings(build_recipe = function(...) stop("no recipe"))

    outside <- text_records(c(rep("A package warned while it loaded.", 2),
                              paste("Another package warned:", c("alpha", "beta", "gamma", "delta", "epsilon",
                                                                  "zeta"))))

    row <- evaluate_single_config(config_row = make_eval_config(), split = setup$split,
                                  cv_folds = setup$folds, role_map = setup$role_map,
                                  seed = 42L, outside_warnings = outside)

    expect_identical(status_of(row), "failed")
    expect_identical(warnings_of(row), c(
      "A package warned while it loaded.",
      paste("Another package warned:", c("alpha", "beta", "gamma", "delta")),
      "2 more distinct warnings not shown."
    ))

    ## The notes hold every one, with its count
    warned <- row$notes[row$notes$type == "warning", , drop = FALSE]
    expect_identical(nrow(warned), 7L)
    expect_identical(warned$n, c(2L, rep(1L, 6L)))

  })

})


describe("evaluate_single_config() - parallel_over", {

  it("refuses anything but 'resamples' or 'everything', naming the argument", {

    ## The abort is rlang's own, from arg_match0(), which takes no class, so
    ## its text is the check.
    setup <- make_eval_setup()

    expect_error(
      evaluate_single_config(
        config_row    = make_eval_config(),
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        parallel_over = "folds",
        seed          = 42L
      ),
      "`parallel_over` must be one of"
    )

  })

})


## =========================================================================
## The stages' units
## =========================================================================

describe("evaluate_single_config() - the stages' units", {

  it("returns the shared run whatever the caller's RNG kind and state", {

    ## The grid's rf fits draw from their stage's unit, and the CV panel
    ## reads them
    setup <- make_eval_setup()

    result <- withr::with_seed(99, .rng_kind = "L'Ecuyer-CMRG", evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      prune         = FALSE,
      seed          = 42L
    ))

    readings <- function(x) {
      c(metric_of(x, "rmse"), metric_of(x, "rpd"), metric_of(x, "rmse", "cv"), metric_of(x, "rpd", "cv"))
    }
    expect_identical(readings(result), readings(esc()))

  })

  it("starts the Bayesian search from its stage's seed, and gives that seed to tune and the engine", {

    ## The search is a unit of its own, so it proposes the same candidates
    ## whatever the grid search drew and on either axis
    setup      <- make_eval_setup()
    config     <- make_eval_config()
    real_bayes <- tune::tune_bayes
    at_search  <- NULL
    args       <- NULL

    local_mocked_bindings(tune_bayes = function(object, ...) {
      at_search <<- get(".Random.seed", envir = globalenv())
      args      <<- list(object = object, ...)
      real_bayes(object, ...)
    }, .package = "tune")

    result <- evaluate_single_config(
      config_row    = config,
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 1,
      seed          = 42L
    )

    bayes_seed <- unit_seed(42L, c("evaluate", config$config_id, "bayes"))
    pinned     <- withr::with_seed(bayes_seed, .rng_kind = "Mersenne-Twister",
                                   .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection",
                                   get(".Random.seed", envir = globalenv()))

    expect_identical(status_of(result), "success")
    expect_false(is.null(at_search))
    expect_identical(at_search, pinned)
    expect_identical(args$control$seed, bayes_seed)
    expect_identical(rlang::eval_tidy(workflows::extract_spec_parsnip(args$object)$eng_args$seed), bayes_seed)

  })

  it("preps each fold, and the bounds, from its own unit's seed, named by what is prepped", {

    ## rf bounds mtry, so the fold recipe of its trained selection is prepped
    ## on the whole training part too. Every recipe prep is recorded with the
    ## stream it starts from; each unit's must be among them.
    setup     <- make_eval_setup()
    real_prep <- recipes::prep
    starts    <- list()

    local_mocked_bindings(prep = function(x, ...) {
      starts[[length(starts) + 1L]] <<- get0(".Random.seed", envir = globalenv())
      real_prep(x, ...)
    }, .package = "recipes")

    result <- evaluate_single_config(
      config_row    = make_eval_config(feature_selection = "pca"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 42L
    )

    pinned <- function(name) {
      withr::with_seed(unit_seed(42L, name), .rng_kind = "Mersenne-Twister",
                       .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection",
                       get(".Random.seed", envir = globalenv()))
    }
    started <- function(name) any(vapply(starts, identical, logical(1), pinned(name)))

    expect_identical(status_of(result), "success")

    for (unit in c(setup$folds$id, "training")) {
      expect_true(started(c("evaluate", "prep", "raw", "pca", unit)), label = unit)
    }

  })

})


## =========================================================================
## Run time
## =========================================================================

describe("evaluate_single_config() - run time", {

  it("records the run time in seconds when a configuration runs past a minute", {

    ## A clock that moves 90 s on after the runner's first reading of it. A
    ## configuration whose model spec fails is the quickest to run, and its
    ## row is timed as every row is.
    setup <- make_eval_setup()
    t0    <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
    reads <- 0L

    local_mocked_bindings(define_model_spec = function(...) stop("no spec for this model"))

    result <- with_mocked_bindings(
      evaluate_single_config(
        config_row    = make_eval_config(),
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        grid_size     = 2,
        bayesian_iter = 0,
        seed          = 42L
      ),
      Sys.time = function() {
        reads <<- reads + 1L
        if (reads == 1L) t0 else t0 + 90
      },
      .package = "base"
    )

    expect_identical(status_of(result), "failed")
    expect_identical(result$results$runtime_secs, 90)

  })

})


## =========================================================================
## mtry ceiling — the predictor count comes from the recipe's roles
## =========================================================================

describe("the mtry upper bound", {

  ## A sibling lab measurement is held at role `response_hold`: it is in the
  ## baked frame and it is not a predictor. Subtracting outcome, id and meta
  ## off the baked frame therefore counted it, and tune_grid() could sample
  ## an mtry one larger than the model matrix is wide.

  make_setup_with_sibling <- function(n = 40, n_wn = 20) {

    setup <- make_eval_setup(n = n, n_wn = n_wn)

    setup$train_data$clay <- stats::runif(nrow(setup$train_data), 5, 60)
    setup$role_map        <- rbind(setup$role_map,
                                   tibble::tibble(variable = "clay", role = "response"))

    setup

  }

  ## The frame the old subtraction would have handed dials::finalize()
  subtracted_width <- function(baked) {

    length(setdiff(names(baked), c("SOC", "sample_id")))

  }

  it("counts only the predictor-role columns of the prepped recipe", {

    setup   <- make_setup_with_sibling()
    recipe  <- build_recipe(make_eval_config(), setup$train_data, setup$role_map)
    prepped <- recipes::prep(recipe)
    baked   <- recipes::bake(prepped, new_data = NULL)

    pred_vars <- prepped_predictors(prepped, baked)

    ## The sibling survives into the baked frame, and is not a predictor
    expect_true("clay" %in% names(baked))
    expect_false("clay" %in% pred_vars)
    expect_identical(length(pred_vars), subtracted_width(baked) - 1L)

  })

  it("finalizes mtry at the true predictor count, not the baked width", {

    setup   <- make_setup_with_sibling()
    recipe  <- build_recipe(make_eval_config(), setup$train_data, setup$role_map)
    prepped <- recipes::prep(recipe)
    baked   <- recipes::bake(prepped, new_data = NULL)

    pred_vars <- prepped_predictors(prepped, baked)

    wflow <- workflows::workflow() |>
      workflows::add_recipe(recipe) |>
      workflows::add_model(parsnip::rand_forest(mtry = hardhat::tune()) |>
                             parsnip::set_engine("ranger") |>
                             parsnip::set_mode("regression"))

    param_set <- workflows::extract_parameter_set_dials(wflow)

    finalized <- dials::finalize(param_set, baked[, pred_vars, drop = FALSE])

    mtry_range <- dials::range_get(finalized$object[[which(finalized$name == "mtry")]])

    expect_identical(as.integer(mtry_range$upper), length(pred_vars))
    expect_lt(as.integer(mtry_range$upper), subtracted_width(baked))

  })

})


## =========================================================================
## A configuration's warnings are its chosen candidate's (#109)
## =========================================================================

describe("evaluate_single_config() - the warnings of the chosen candidate (#109)", {

  ## The grid is fixed, its order unlike .config's, with mtry = 50 above the
  ## predictors: ranger warns for those candidates only. The choice is fixed
  ## at mtry = 2, and the recipe warns at every prep. `stages` stands in for
  ## the reading of tune's grid schedule when given (tune_grid() reads the
  ## schedule too, so the schedule itself cannot be replaced here).
  run_fixed_grid <- function(stages = NULL) {

    setup <- make_eval_setup()
    fixed <- tibble::tibble(mtry = c(50L, 2L, 50L, 3L), min_n = c(5L, 5L, 2L, 2L))

    ## The size evaluate_single_config() asks for becomes the fixed grid;
    ## tune_grid()'s own check of that grid passes through
    real_check_grid <- tune::.check_grid
    local_mocked_bindings(.check_grid = function(grid, ...) {
      real_check_grid(if (is.numeric(grid)) fixed else grid, ...)
    }, .package = "tune")

    if (!is.null(stages)) local_mocked_bindings(grid_model_stages = stages)

    warn_recipe <- function(config_row, train_data, role_map, ...) {
      recipes::recipe(SOC ~ ., data = train_data) |>
        recipes::update_role("sample_id", new_role = "id") |>
        recipes::step_BoxCox(recipes::all_predictors())
    }

    local_mocked_bindings(
      build_recipe    = warn_recipe,
      select_complete = function(results, ...) {
        cm <- tune::collect_metrics(results)
        utils::head(cm[cm$mtry == 2L, c("mtry", "min_n", ".config")], 1)
      }
    )

    evaluate_single_config(
      config_row    = make_eval_config(),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      bayesian_iter = 0,
      seed          = 42L
    )

  }

  it("leaves out the warnings of candidates it did not choose, and keeps the recipe's", {

    result <- run_fixed_grid()

    expect_identical(status_of(result), "success")
    expect_identical(chosen_params(result)$mtry, 2)
    expect_false(any(grepl("columns were requested", warnings_of(result), fixed = TRUE)))
    expect_true(any(grepl("Non-positive values in selected variable", warnings_of(result), fixed = TRUE)))

  })

  it("keeps every grid candidate's warnings, and says why, when tune's grid schedule has another shape", {

    result <- run_fixed_grid(stages = function(...) {
      stop("tune's grid schedule has no model_stage column", call. = FALSE)
    })

    expect_identical(status_of(result), "success")
    expect_true(any(grepl("columns were requested", warnings_of(result), fixed = TRUE)))
    expect_true(paste0("The warnings of every grid candidate are shown, not only the chosen one's: ",
                       "tune's grid schedule has no model_stage column.") %in% warnings_of(result))

  })

})


## =========================================================================
## A PLS config's component range (#216)
## =========================================================================

describe("exhaustive_grid()", {

  it("is every point of a whole-number space that fits the budget, and NULL otherwise", {

    one <- dials::parameters(list(dials::num_comp(c(1L, 4L))))
    expect_identical(exhaustive_grid(one, 4)$num_comp, 1:4)
    expect_null(exhaustive_grid(one, 3))

    two <- dials::parameters(list(dials::mtry(c(1L, 2L)), dials::min_n(c(2L, 3L))))
    expect_identical(nrow(exhaustive_grid(two, 4)), 4L)
    expect_null(exhaustive_grid(two, 3))

    ## A continuous parameter, transformed or not, an integer one on a
    ## transformed scale, or a range not finalized, has no points to count
    expect_null(exhaustive_grid(dials::parameters(list(dials::num_comp(c(1L, 4L)), dials::penalty())), 1e6))
    expect_null(exhaustive_grid(dials::parameters(list(dials::num_comp(c(1L, 4L)), dials::mixture())), 1e6))
    log_k <- dials::new_quant_param(type = "integer", range = c(0L, 2L), inclusive = c(TRUE, TRUE),
                                    trans = dials::penalty()$trans, label = c(k = "k"))
    expect_null(exhaustive_grid(dials::parameters(list(log_k)), 1e6))
    expect_null(exhaustive_grid(dials::parameters(list(dials::mtry())), 1e6))

  })

  it("counts only the values inside an exclusive bound, and is NULL for an empty space", {

    k <- function(range, inclusive) {
      dials::new_quant_param(type = "integer", range = range, inclusive = inclusive, label = c(k = "k"))
    }

    ## 1 and 5 are excluded, so three points fit a budget of three
    open <- dials::parameters(list(k(c(1L, 5L), c(FALSE, FALSE))))
    expect_identical(exhaustive_grid(open, 3)$k, 2:4)

    ## A range whose only value is excluded has no points, and nor has a
    ## parameter set with no parameters
    expect_null(exhaustive_grid(dials::parameters(list(k(c(1L, 1L), c(FALSE, TRUE)))), 10))
    expect_null(exhaustive_grid(dials::parameters(list()), 10))

  })

  it("counts a submodel's values as one fit, so its whole range fits any budget the other parameters' points fit", {

    pls <- dials::parameters(list(dials::num_comp(c(1L, 30L))))
    expect_identical(exhaustive_grid(pls, 1, submodel = "num_comp")$num_comp, 1:30)
    expect_null(exhaustive_grid(pls, 29))

    ## mars's num_terms shares a fit for each prod_degree: 2 fits, 78 points
    mars <- dials::parameters(list(dials::num_terms(c(2L, 40L)), dials::prod_degree()))
    expect_identical(nrow(exhaustive_grid(mars, 2, submodel = "num_terms")), 78L)
    expect_null(exhaustive_grid(mars, 1, submodel = "num_terms"))

  })

})

describe("evaluate_single_config() - a search space that fits the budget", {

  run_plsr <- function(setup, model = "plsr", bayesian_iter = 3, ...) {

    real_grid  <- tune::tune_grid
    real_bayes <- tune::tune_bayes
    seen       <- new.env()
    local_mocked_bindings(
      tune_grid  = function(..., grid) {
        if (is.null(seen$grid)) seen$grid <- grid
        real_grid(..., grid = grid)
      },
      tune_bayes = function(...) {
        seen$bayes <- TRUE
        real_bayes(...)
      },
      .package = "tune"
    )

    row <- suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = model),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = bayesian_iter,
      seed          = 42L,
      ...
    ))

    list(row = row, grid = seen$grid, bayes = isTRUE(seen$bayes))

  }

  it("grids every point and runs no Bayesian stage, with no warning, when the space has no more points than both together", {

    ## 12 wavenumbers keep 4 predictors past the raw step's edge trim, so
    ## num_comp takes 4 values against a budget of 2 + 3
    got <- run_plsr(make_eval_setup(n = 60, n_wn = 12))

    expect_identical(status_of(got$row), "success")
    expect_identical(got$grid$num_comp, 1:4)
    expect_false(got$bayes)
    expect_false(any(grepl("Bayesian", warnings_of(got$row), fixed = TRUE)))

    records <- attr(got$row, "unit_records")
    expect_false(any(startsWith(records$class, "horizons_warning_")))

  })

  it("grids plsr's every count at the defaults, one fit a fold, with no Bayesian stage", {

    ## 40 wavenumbers keep 32 predictors and 100 rows make folds of 50: 30
    ## counts, which one fit scores, against the defaults' 10 and 15
    local_mocked_bindings(bayes_search = function(...) stop("a Bayesian stage ran"))
    setup <- make_eval_setup(n = 100, n_wn = 40)

    row <- suppressWarnings(evaluate_single_config(
      config_row = make_eval_config(model = "plsr"), split = setup$split, cv_folds = setup$folds,
      role_map = setup$role_map, seed = 42L
    ))

    expect_identical(status_of(row), "success")
    expect_identical(row$search$bayes_iter, NA_integer_)
    expect_true(chosen_params(row)$num_comp %in% 1:30)

  })

  it("still searches a space whose fits outnumber the budget", {

    ## rf on the 4 predictors 12 wavenumbers keep: 4 values of mtry by 39 of
    ## min_n, one fit each, against a budget of 2 + 1 (the budget rule held
    ## off, which would raise it to 2 + 18)
    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    got <- run_plsr(make_eval_setup(n = 60, n_wn = 12), model = "rf", bayesian_iter = 1)

    expect_identical(status_of(got$row), "success")
    expect_identical(nrow(got$grid), 2L)
    expect_true(got$bayes)

  })

  it("grids whole a space that fits the raised budget, though not the iterations asked for", {

    ## rf on the 4 predictors 12 wavenumbers keep, min_n ranged to 2 to 5: 16
    ## fits against 2 + 3 asked for, and 2 + 18 once the budget rule raises
    ## the two-parameter search
    got <- run_plsr(make_eval_setup(n = 60, n_wn = 12), model = "rf", bayesian_iter = 3,
                    tune_ranges = list(min_n = c(2, 5)))

    expect_identical(status_of(got$row), "success")
    expect_identical(nrow(got$grid), 16L)
    expect_false(got$bayes)
    expect_identical(got$row$search$bayes_iter, NA_integer_)

  })

})

describe("evaluate_single_config() - a PLS config", {

  it("chooses one component when every fold's second component cannot be formed, scoring every count, rather than failing", {

    ## As some BLAS round PCA scores, the second component's weight comes out
    ## exactly 0, which pls returns as NaN in that weight and in every
    ## count's coefficients of the fit (test-pls-engine.R shows it on numbers
    ## every BLAS sums exactly). Here every fold's fit of two or more
    ## components comes back that way, its scores left finite, so only the
    ## weight shows it. One fit a fold serves every count of the grid, 1 to 4
    ## on the 4 predictors 12 wavenumbers keep, and each stops at 1.
    real_plsr  <- pls::plsr
    degenerate <- 0L
    local_mocked_bindings(plsr = function(..., ncomp) {
      fit <- real_plsr(..., ncomp = ncomp)
      if (ncomp >= 2) {
        degenerate <<- degenerate + 1L
        fit$loading.weights[, 2:ncomp] <- NaN
        fit$coefficients[]             <- NaN
      }
      fit
    }, .package = "pls")

    real_grid <- tune::tune_grid
    seen      <- new.env()
    local_mocked_bindings(tune_grid = function(...) {
      seen$result <- real_grid(...)
      seen$result
    }, .package = "tune")

    setup <- make_eval_setup(n = 60, n_wn = 12)
    row   <- suppressWarnings(evaluate_single_config(
      config_row = make_eval_config(model = "plsr"), split = setup$split, cv_folds = setup$folds,
      role_map = setup$role_map, grid_size = 2, bayesian_iter = 3, seed = 42L
    ))

    expect_identical(degenerate, nrow(setup$folds))
    expect_identical(status_of(row), "success")
    expect_identical(chosen_params(row)$num_comp, 1)
    expect_false(any(grepl("candidate", warnings_of(row), fixed = TRUE)))

    cm <- tune::collect_metrics(seen$result)
    cm <- cm[cm$.metric == "rmse", ]
    expect_identical(sort(cm$num_comp), 1:4)
    expect_identical(length(unique(cm$mean)), 1L)

  })

  it("hands tune_grid() num_comp up to the predictors and the smallest fold's rows less one, at most 30", {

    ## 20 wavenumbers keep 12 predictors past the raw step's edge trim, and
    ## the 60 training rows make 39-row analysis sets at the smallest, so the
    ## predictors set the cap. The grid search is stopped once it has the set.
    setup      <- make_eval_setup(n = 80, n_wn = 20)
    param_info <- NULL
    local_mocked_bindings(tune_grid = function(..., param_info) {
      param_info <<- param_info
      stop("stopped after the parameter set")
    }, .package = "tune")

    evaluate_single_config(
      config_row    = make_eval_config(model = "plsr"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 42L
    )

    num_comp <- param_info$object[[which(param_info$name == "num_comp")]]
    expect_equal(c(num_comp$range$lower, num_comp$range$upper), c(1, 12))
    expect_gt(min_analysis_rows(setup$folds) - 1, 12)

  })

})

describe("evaluate_single_config() - the ranges searched (tune_ranges)", {

  ## Cubist on a few rows, its fits in this process (isolate = FALSE: the
  ## ranges do not depend on where a fit runs). The grid and every candidate
  ## the Bayesian search tried are read from the calls.
  run_cubist <- function(tune_ranges) {

    skip_if_not_installed("Cubist")

    seen         <- new.env()
    real_search  <- bayes_search
    real_grid    <- tune::tune_grid
    local_mocked_bindings(bayes_search = function(...) {
      out <- real_search(...)
      seen$searched <- out$results
      out
    })
    local_mocked_bindings(tune_grid = function(..., grid) {
      seen$grid <- grid
      real_grid(..., grid = grid)
    }, .package = "tune")

    setup <- make_eval_setup(n = 40, n_wn = 12)

    row <- suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = "cubist"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 3,
      bayesian_iter = 3,
      tune_ranges   = tune_ranges,
      seed          = 42L,
      isolate       = FALSE
    ))

    list(row = row, grid = seen$grid$committees,
         searched = tune::collect_metrics(seen$searched)$committees)

  }

  it("draws the grid and every Bayesian candidate within a committees range tune_ranges sets", {

    got <- run_cubist(list(committees = c(1, 8)))

    expect_identical(status_of(got$row), "success")
    expect_true(all(got$grid >= 1 & got$grid <= 8))
    expect_true(all(got$searched >= 1 & got$searched <= 8))
    expect_lte(chosen_params(got$row)$committees, 8)

  })

  it("searches committees within 1 to 25 by default", {

    got <- run_cubist(TUNE_RANGES)

    expect_identical(status_of(got$row), "success")
    expect_true(all(got$grid <= 25))
    expect_true(all(got$searched <= 25))

  })

  it("clamps a ranged mtry above the predictors to them, and fails a num_comp range the data cannot hold", {

    ## 12 wavenumbers keep 4 predictors past the raw step's edge trim
    setup <- make_eval_setup(n = 40, n_wn = 12)
    seen  <- new.env()
    local_mocked_bindings(tune_grid = function(..., param_info) {
      seen$param_info <- param_info
      stop("stopped after the parameter set")
    }, .package = "tune")

    evaluate_single_config(config_row = make_eval_config(model = "rf"), split = setup$split,
                           cv_folds = setup$folds, role_map = setup$role_map, grid_size = 2,
                           bayesian_iter = 0, tune_ranges = list(mtry = c(2, 200)), seed = 42L)

    mtry <- seen$param_info$object[[which(seen$param_info$id == "mtry")]]
    expect_equal(c(mtry$range$lower, mtry$range$upper), c(2, 4))

    row <- evaluate_single_config(config_row = make_eval_config(model = "plsr"), split = setup$split,
                                  cv_folds = setup$folds, role_map = setup$role_map, grid_size = 2,
                                  bayesian_iter = 0, tune_ranges = list(num_comp = c(10, 30)),
                                  seed = 42L)

    expect_identical(status_of(row), "failed")
    expect_match(error_of(row), "Parameter finalization")
    expect_match(error_of(row), "num_comp.* range 10 to 30 holds no value the data can fit: at most 4")

  })

})

describe("evaluate_single_config() - a PLS row's warnings when one fit serves every count (#109)", {

  ## Counts 1 to 12 gridded whole on folds of eight predictors: the grid's
  ## one fit a fold is at 12, which pls_fit() caps at 8 and warns about. The
  ## bound is widened past the data (finalize_bound() mocked), as a fold whose
  ## selection kept fewer predictors than the training part's prep left it
  ## before the bound read every fold's, and the choice is mocked, so the
  ## row's count is the test's.
  run_capped <- function(chosen) {

    local_mocked_bindings(
      finalize_bound  = function(param_set, ...) {
        stats::update(param_set, num_comp = dials::num_comp(c(1L, 12L)))
      },
      select_complete = function(results, metric, n_folds, debug = FALSE) {
        cm <- tune::collect_metrics(results)
        unique(cm[cm$num_comp == chosen, c("num_comp", ".config")])
      }
    )

    ## 16 wavenumbers keep 8 predictors past the raw step's edge trim
    setup <- make_eval_setup(n = 60, n_wn = 16)

    suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = "plsr"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 12,
      bayesian_iter = 0,
      seed          = 42L
    ))

  }

  it("leaves off the grid stage's cap when the chosen count fits every fold", {

    row <- run_capped(2L)

    expect_identical(status_of(row), "success")
    expect_false(any(grepl("PLS fitted", warnings_of(row), fixed = TRUE)))

  })

  it("says once, for the chosen count, which folds could not hold it", {

    row   <- run_capped(10L)
    lines <- warnings_of(row)[grepl("PLS fitted", warnings_of(row), fixed = TRUE)]

    expect_identical(status_of(row), "success")
    expect_true(any(grepl("PLS fitted 8 components, not the 10 asked for: .*3 of 3 folds", lines)))
    expect_false(any(grepl("the 12 asked for", lines, fixed = TRUE)))

  })

})

describe("evaluate_single_config() - the bounds every fold's prep sets", {

  ## Correlation selection on 22 bands (30 past the raw step's trim), its
  ## first fold's prep cut to three predictors, as a selection that kept
  ## fewer there leaves it, while the training part's keeps more. The
  ## parameter set tune is handed is kept for the test, and the search runs.
  run_fewer_in_fold <- function(model, ...) {

    real_prep <- prep_fold_entry
    real_grid <- tune::tune_grid
    seen      <- new.env()

    local_mocked_bindings(prep_fold_entry = function(unit, ...) {
      entry <- real_prep(unit, ...)
      if (identical(unit$fold_i, 0L)) seen$training <- length(entry$kept)
      if (identical(unit$fold_i, 1L)) entry$kept <- entry$kept[1:3]
      entry
    })
    local_mocked_bindings(tune_grid = function(..., param_info) {
      seen$param_info <- param_info
      real_grid(..., param_info = param_info)
    }, .package = "tune")

    setup <- make_eval_setup(n = 60, n_wn = 30)

    row <- evaluate_single_config(
      config_row    = make_eval_config(model = model, feature_selection = "correlation"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 4,
      bayesian_iter = 0,
      seed          = 42L,
      ...
    )

    list(row = row, training = seen$training, param_info = seen$param_info)

  }

  range_of <- function(param_info, id) {
    r <- param_info$object[[which(param_info$id == id)]]$range
    c(r$lower, r$upper)
  }

  it("caps mtry and num_comp at the fewest predictors a fold keeps, so every candidate is fitted as proposed on every fold", {

    models <- c("rf", "xgboost", "plsr",
                if (requireNamespace("bonsai", quietly = TRUE) && requireNamespace("lightgbm", quietly = TRUE)) "lightgbm")

    for (model in models) {

      got <- run_fewer_in_fold(model)
      id  <- if (model == "plsr") "num_comp" else "mtry"

      ## The training part kept more than the cut fold, and the range stops
      ## at the cut fold's three: lightgbm fails a candidate above a fold's
      ## predictors, ranger truncates it with a warning, and xgboost passes
      ## over it silently
      expect_gt(got$training, 3L, label = model)
      expect_equal(range_of(got$param_info, id)[2], 3, label = model)
      expect_identical(status_of(got$row), "success", label = model)
      expect_false(any(grepl("left out of the choice|columns were requested|feature_fraction",
                             warnings_of(got$row))), label = model)
      expect_lte(chosen_params(got$row)[[id]], 3, label = model)

    }

  })

  it("caps mlp's hidden_units within the weight budget on the most predictors a prep keeps, and says so", {

    skip_if_not_installed("nnet")

    ## Two predictors past the raw step's trim: a network of h units holds
    ## 4h + 1 weights, so a budget of 20 holds 4 units, and nnet, given the
    ## budget as its limit, would refuse a fifth
    setup <- make_eval_setup()
    real  <- tune::tune_grid
    seen  <- new.env()

    local_mocked_bindings(tune_grid = function(..., param_info) {
      seen$param_info <- param_info
      real(..., param_info = param_info)
    }, .package = "tune")

    mlp_row <- function(max_weights) {
      suppressWarnings(evaluate_single_config(
        config_row = make_eval_config(model = "mlp"), split = setup$split, cv_folds = setup$folds,
        role_map = setup$role_map, grid_size = 6, bayesian_iter = 0, seed = 42L, max_weights = max_weights
      ))
    }

    row <- mlp_row(20)

    expect_equal(range_of(seen$param_info, "hidden_units"), c(1, 4))
    expect_identical(status_of(row), "success")
    expect_false(any(grepl("left out of the choice", warnings_of(row), fixed = TRUE)))

    note <- "The weight budget capped hidden_units at 4, below the range's 10: a network of more units on 2 predictors holds more than 20 weights."
    expect_true(any(grepl(note, warnings_of(row), fixed = TRUE)))

    ## and its unit records it as a note, for the verb's log
    records <- attr(row, "unit_records")
    expect_true(any(records$type == "note" & grepl(note, records$message, fixed = TRUE)))

    ## No budget: the range as dials has it, and nothing to say
    row <- mlp_row(Inf)

    expect_equal(range_of(seen$param_info, "hidden_units"), c(1, 10))
    expect_identical(status_of(row), "success")
    expect_false(any(grepl("weight budget", warnings_of(row), fixed = TRUE)))

  })

})

describe("evaluate_single_config() - the final fit selects what the bounds were read from", {

  ## 80 bands, 72 past the raw step's trim, at run seed 1: Boruta keeps 8 on
  ## the training part and 7, 10 and 10 on the folds, and CARS 3 and 21, 6
  ## and 2. A final fit that drew a selection of its own kept 6 under Boruta
  ## (lightgbm's final fit failed at mtry 7, ranger truncated it) and 9 under
  ## CARS. What the training part's prep kept and the final fit's recipe
  ## selected are kept for the test.
  run_selection <- function(model, selection, ...) {

    real_prep <- prep_fold_entry
    real_rep  <- selection_reports
    seen      <- new.env()

    local_mocked_bindings(
      prep_fold_entry   = function(unit, ...) {
        entry <- real_prep(unit, ...)
        if (identical(unit$fold_i, 0L)) seen$training <- entry$kept
        entry
      },
      selection_reports = function(workflow, ...) {
        steps      <- workflows::extract_recipe(workflow)$steps
        seen$final <- Filter(function(s) inherits(s, c("step_select_boruta", "step_select_cars")), steps)[[1]]$selected_vars
        real_rep(workflow, ...)
      }
    )

    setup <- make_eval_setup(n = 90, n_wn = 80)

    row <- suppressWarnings(evaluate_single_config(
      config_row    = make_eval_config(model = model, feature_selection = selection),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 0,
      seed          = 1L,
      ...
    ))

    list(row = row, training = seen$training, final = seen$final)

  }

  it("keeps the training part's Boruta or CARS selection in the final fit, so no fit there is truncated", {

    skip_if_not_installed("Boruta")

    for (selection in c("boruta", "cars")) {

      got <- run_selection("rf", selection)

      expect_identical(status_of(got$row), "success", label = selection)
      expect_gt(length(got$training), 0L)
      expect_setequal(got$final, got$training)
      expect_false(any(grepl("(test set)", warnings_of(got$row), fixed = TRUE)), label = selection)

    }

  })

  it("fits lightgbm's final model at the mtry a fold capped, where a Boruta draw of its own had kept fewer", {

    skip_if_not_installed("Boruta")
    skip_if_not_installed("bonsai")
    skip_if_not_installed("lightgbm")

    got <- run_selection("lightgbm", "boruta", tune_ranges = list(mtry = c(7, 10)))

    expect_identical(status_of(got$row), "success")
    expect_identical(chosen_params(got$row)$mtry, 7)
    expect_gte(length(got$final), 7L)

  })

})

describe("evaluate_single_config() - a selection step's warning comes from the final fit's recipe", {

  it("raises Boruta keeping every band once, for every model, read from the final fit", {

    skip_if_not_installed("Boruta")

    local_mocked_bindings(Boruta = mock_boruta_rejecting, .package = "Boruta")

    ## 20 bands, 12 after the transform step's trim
    wide <- make_eval_setup(n_wn = 20)

    ## rf preps the recipe for its mtry bounds inside the unit, elastic_net
    ## does not; either way the one warning is the final fit's, lifted with
    ## its class, and neither the bounds prep's nor the folds' preps' is
    ## taken
    for (model in c("rf", "elastic_net")) {

      result <- evaluate_single_config(
        config_row    = make_eval_config(model = model, feature_selection = "boruta"),
        split         = wide$split,
        cv_folds      = wide$folds,
        role_map      = wide$role_map,
        grid_size     = 2,
        bayesian_iter = 0,
        seed          = 42L
      )

      rec <- attr(result, "unit_records")
      hit <- rec[rec$type == "warning" & rec$class == "horizons_warning_substitution", , drop = FALSE]

      expect_identical(status_of(result), "success", label = model)
      expect_identical(nrow(hit), 1L, label = model)
      expect_identical(hit$step, "selection_record", label = model)
      expect_match(hit$message, "Boruta rejected all", fixed = TRUE, label = model)

    }

  })

})



## =========================================================================
## Prep once: each fold's recipe prepped once, every candidate scored on it
## =========================================================================

## The configuration's grid search, recorded as it ran, and the same search
## as tune ran it before: the whole recipe in the workflow over the raw
## folds, with the grid, metrics, parameters and control the configuration
## used, under the grid stage's seed
grid_as_before <- function(config, setup, grid_size = 3L) {

  real_tune_grid <- tune::tune_grid
  ran            <- NULL

  local_mocked_bindings(tune_grid = function(object, ...) {
    result <- real_tune_grid(object, ...)
    ran    <<- list(args = list(...), result = result)
    result
  }, .package = "tune")

  row <- evaluate_single_config(
    config_row    = config,
    split         = setup$split,
    cv_folds      = setup$folds,
    role_map      = setup$role_map,
    grid_size     = grid_size,
    bayesian_iter = 0,
    seed          = 42L
  )

  recipe <- build_recipe(config, setup$folds$splits[[1]]$data, setup$role_map)
  wflow  <- workflows::workflow() |>
    workflows::add_recipe(recipe) |>
    workflows::add_model(define_model_spec(config$model))
  stage  <- c("evaluate", config$config_id, "tune")

  before <- with_unit_seed(42L, stage, suppressMessages(real_tune_grid(
    seed_engine(wflow, unit_seed(42L, stage)),
    resamples  = setup$folds,
    grid       = ran$args$grid,
    metrics    = ran$args$metrics,
    param_info = ran$args$param_info,
    control    = ran$args$control
  )))

  per_fold <- function(r) {
    m <- tune::collect_metrics(r, summarize = FALSE)
    m[order(m$.config, m$id, m$.metric), ]
  }

  list(row = row, folds = ran$args$resamples, now = per_fold(ran$result), before = per_fold(before))

}

describe("evaluate_single_config() - each fold's recipe prepped once", {

  it("scores every candidate on every fold as tuning the whole recipe did, for PCA", {

    ## PCA's scores are the columns a fold's prep makes rather than keeps,
    ## the riskiest to place
    setup <- make_eval_setup(n = 60, n_wn = 30)
    got   <- grid_as_before(make_eval_config(model = "elastic_net", feature_selection = "pca"), setup)

    expect_identical(status_of(got$row), "success")
    expect_identical(got$now, got$before)

  })

  it("scores every candidate on every fold as tuning the whole recipe did, for no selection and correlation", {

    skip_unless_slow_tier()

    setup <- make_eval_setup(n = 60, n_wn = 30)

    for (selection in c("none", "correlation")) {

      got <- grid_as_before(make_eval_config(model = "elastic_net", feature_selection = selection), setup)

      expect_identical(status_of(got$row), "success", label = selection)
      expect_identical(got$now, got$before, label = selection)

    }

  })

  it("scores them so under a transformed response too, each fold assessed on the outcome as measured", {

    setup <- make_eval_setup(n = 60, n_wn = 30)
    train <- setup$folds$splits[[1]]$data

    got <- grid_as_before(make_eval_config(model = "elastic_net", transformation = "log"), setup)

    expect_identical(status_of(got$row), "success")
    expect_identical(got$now, got$before)

    for (i in seq_len(nrow(setup$folds))) {
      in_id  <- setup$folds$splits[[i]]$in_id
      out_id <- rsample::complement(setup$folds$splits[[i]])
      expect_identical(rsample::assessment(got$folds$splits[[i]])$SOC, train$SOC[out_id])
      expect_equal(rsample::analysis(got$folds$splits[[i]])$SOC, log(train$SOC[in_id] + 1))
    }

  })

  it("preps a selection step once per fold whatever the candidates, so every candidate in a fold sees one band set", {

    ## CARS draws its partition (cars_folds()) once a prep: three folds, the
    ## bounds prep and the final fit, for a grid of two and a Bayesian
    ## iteration that tuning the whole recipe would prep the folds again for
    setup     <- make_eval_setup(n = 60, n_wn = 30)
    real_cars <- cars_folds
    preps     <- 0L

    local_mocked_bindings(cars_folds = function(...) {
      preps <<- preps + 1L
      real_cars(...)
    })

    result <- evaluate_single_config(
      config_row    = make_eval_config(feature_selection = "cars"),
      split         = setup$split,
      cv_folds      = setup$folds,
      role_map      = setup$role_map,
      grid_size     = 2,
      bayesian_iter = 1,
      seed          = 42L
    )

    expect_identical(status_of(result), "success")
    expect_identical(preps, nrow(setup$folds) + 2L)

  })

  it("selects the same bands on every fold for two configurations that prep one recipe", {

    skip_unless_slow_tier()

    ## rf and elastic_net with CARS on the same preprocessing and response:
    ## their fold preps are one unit each, by what is prepped, not by the
    ## configuration, so CARS draws the same on each fold for both
    setup      <- make_eval_setup(n = 60, n_wn = 30)
    real_folds <- assemble_folds
    bands      <- list()

    local_mocked_bindings(assemble_folds = function(...) {
      out <- real_folds(...)
      bands[[length(bands) + 1L]] <<- lapply(out$folds$splits, function(s) names(s$data))
      out
    })

    for (model in c("rf", "elastic_net")) {

      result <- evaluate_single_config(
        config_row    = make_eval_config(model = model, feature_selection = "cars",
                                         config_id = paste0("cfg_", model)),
        split         = setup$split,
        cv_folds      = setup$folds,
        role_map      = setup$role_map,
        grid_size     = 2,
        bayesian_iter = 0,
        seed          = 42L
      )

      expect_identical(status_of(result), "success", label = model)

    }

    expect_length(bands, 2L)
    expect_identical(bands[[1]], bands[[2]])

    ## CARS selected, rather than keeping every band, on some fold
    expect_true(any(lengths(bands[[1]]) < 1L + 22L))

  })

})
