## ---------------------------------------------------------------------------
## Tests: fit_single_config()
## ---------------------------------------------------------------------------
## TDD: Defines the output contract for the fit() capture layer BEFORE
## implementation.

## ---------------------------------------------------------------------------
## Helper: build minimal data, split, folds, and role_map for fit testing
## ---------------------------------------------------------------------------

make_fit_setup <- function(n = 60, n_wn = 10, seed = 42, outcome_noise = 0.4) {

  set.seed(seed)

  ## Spectra and an outcome they carry
  sim      <- make_signal_spectra(n, n_wn, outcome_noise)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  role_map <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## Split F (train/test for fit)
  split_F <- suppressWarnings(
    rsample::initial_split(df, prop = 0.75, strata = "SOC")
  )
  train_F <- rsample::training(split_F)

  ## No UQ split — train_Fit = train_F for simplicity
  folds <- suppressWarnings(
    rsample::vfold_cv(train_F, v = 3, strata = "SOC")
  )

  list(
    data       = df,
    split_F    = split_F,
    train_F    = train_F,
    folds      = folds,
    role_map   = role_map
  )

}

## Helper: config row matching configure() output
make_fit_config <- function(model             = "rf",
                            transformation    = "none",
                            preprocessing     = "raw",
                            feature_selection = "none",
                            config_id         = "fit_test_001") {

  tibble::tibble(
    config_id         = config_id,
    model             = model,
    transformation    = transformation,
    preprocessing     = preprocessing,
    feature_selection = feature_selection
  )

}

## Helper: mock best_params from evaluate (rf defaults)
make_fit_best_params <- function(mtry = 5L, trees = 200L, min_n = 5L) {

  tibble::tibble(
    mtry  = as.integer(mtry),
    trees = as.integer(trees),
    min_n = as.integer(min_n)
  )

}


## Expected fields in the output list: the member's slice of the members'
## results tables, and its fitted parts
EXPECTED_FIT_FIELDS <- c("slice", "workflow", "cv_predictions", "test_predictions", "uq", "ad", "retune_gain")

## A member's cross-validated rows of `metrics`: .metric, .estimate, std_err
cv_rows_of <- function(slice) {

  slice$metrics[slice$metrics$set == "cv", c(".metric", ".estimate", "std_err")]

}

## A member's test-set rows of `metrics`
test_rows_of <- function(slice) {

  slice$metrics[slice$metrics$set == "test", , drop = FALSE]

}

## Expected columns in cv_predictions
EXPECTED_CV_PRED_COLS <- c(
  ".row", ".fold", "config_id", ".pred", ".pred_trans", "truth"
)


## =========================================================================
## Shared fit (helper-memo.R)
## =========================================================================
## One successful fit_single_config() result, built on its first use in a
## process and read by every block below that asserts on a successful fit.
## The fixture learns: its outcome is carried by the bands the raw step's
## edge trim leaves (make_signal_spectra()), with little measurement noise, so
## the bootstrap interval of its test RPD reaches well past its CV mean RPD
## and the fit is not flagged CV above test. Returns the setup with the result,
## since some tests read the split.

build_fsc <- function() {

  setup <- make_fit_setup(outcome_noise = 0.1)

  result <- fit_single_config(
    config_row       = make_fit_config(),
    split_F          = setup$split_F,
    cv_resamples     = setup$folds,
    calib_data       = NULL,
    role_map         = setup$role_map,
    best_params_eval = make_fit_best_params(),
    final_bayesian_iter = 0L,
    grid_size        = 2L,
    compute_uq       = FALSE,
    allow_par        = FALSE,
    seed             = 42L
  )

  list(setup = setup, result = result)

}

fsc <- function() memo_fixture("fsc", build_fsc)


## =========================================================================
## Success path
## =========================================================================

describe("fit_single_config() - success path", {

  it("is a list with every expected field: its config_id, a positive runtime, no error, and cv_above_test FALSE with no reason", {

    result <- fsc()$result
    expect_true(is.list(result))
    expect_named(result, EXPECTED_FIT_FIELDS)
    expect_identical(table_findings(unbounded_slot(result$slice), "fit_test_001", "SOC", slot = "models"), character(0))
    expect_equal(result$slice$results$config_id, "fit_test_001")
    expect_true(is.logical(result$slice$results$cv_above_test))
    expect_true(result$slice$results$runtime_secs > 0)
    expect_true(is.na(error_of(result$slice)))

    ## The shared fit learns, so it is not flagged (see build_fsc())
    expect_true(!is.na(result$slice$results$cv_above_test))
    expect_false(result$slice$results$cv_above_test)
    expect_true(is.na(result$slice$results$cv_above_test_reason))

    ## Its re-tune is off (final_bayesian_iter = 0), so it kept evaluate()'s
    ## parameters with no starting grid and no search: no candidates, and the
    ## tuned parameters it kept, as doubles, chosen, with no candidate number
    expect_false(search_of(result$slice)$retune_moved)
    expect_true(search_of(result$slice)$warm_start)
    expect_identical(search_of(result$slice)[c("start_grid_size", "bayes_iter", "bayes_stop")],
                     tibble::tibble(start_grid_size = NA_integer_, bayes_iter = NA_integer_,
                                    bayes_stop = NA_character_))
    expect_identical(nrow(result$slice$candidates), 0L)
    expect_identical(result$slice$params[c("candidate", "parameter", "chosen")],
                     tibble::tibble(candidate = NA_integer_, parameter = c("mtry", "min_n"), chosen = TRUE))
    expect_type(result$slice$params$value, "double")
    expect_identical(chosen_params(result$slice)$min_n, 5)

  })

  it("sets status to 'success'", {

    result <- fsc()$result
    expect_equal(status_of(result$slice), "success")

  })

})


## =========================================================================
## Fitted workflow
## =========================================================================

describe("fit_single_config() - fitted workflow", {

  it("is butchered for storage and can still predict on new data", {

    shared <- fsc()
    result <- shared$result

    expect_s3_class(result$workflow, "butchered_workflow")

    test_data <- rsample::testing(shared$setup$split_F)
    preds <- stats::predict(result$workflow, new_data = test_data)

    expect_s3_class(preds, "tbl_df")
    expect_true(".pred" %in% names(preds))
    expect_equal(nrow(preds), nrow(test_data))

  })

})


## =========================================================================
## OOF predictions shape
## =========================================================================

describe("fit_single_config() - cv_predictions", {

  it("is a tibble with every expected column, finite truth, a numeric .row, a character .fold and one config_id", {

    cv_preds <- fsc()$result$cv_predictions
    expect_s3_class(cv_preds, "tbl_df")
    expect_true(all(EXPECTED_CV_PRED_COLS %in% names(cv_preds)))
    expect_true(all(is.finite(cv_preds$truth)))
    expect_true(is.integer(cv_preds$.row) || is.numeric(cv_preds$.row))
    expect_true(is.character(cv_preds$.fold))
    expect_true(all(cv_preds$config_id == "fit_test_001"))

  })

  it(".pred is on original scale (not transformed)", {

    cv_preds <- fsc()$result$cv_predictions

    ## With transformation = "none", .pred == .pred_trans
    expect_equal(cv_preds$.pred, cv_preds$.pred_trans)

  })

  it("has one row per sample in training data (each sample appears once)", {

    shared   <- fsc()
    cv_preds <- shared$result$cv_predictions

    ## OOF: each training sample appears exactly once across folds
    n_train <- nrow(rsample::training(shared$setup$split_F))
    expect_equal(nrow(cv_preds), n_train)

  })

})


## =========================================================================
## CV metrics
## =========================================================================

describe("fit_single_config() - the cross-validated metrics rows", {

  it("hold each of the 6 metrics' mean over the folds of its out-of-fold predictions, with its standard error", {

    result <- fsc()$result
    cv_met <- cv_rows_of(result$slice)
    expect_identical(cv_met$.metric, names(METRICS))

    ## Recomputed from the OOF predictions, fold by fold: the standard error
    ## is the folds' sd over sqrt(folds)
    cv_preds <- result$cv_predictions
    per_fold <- purrr::map_dfr(
      split(cv_preds, cv_preds$.fold),
      ~ compute_original_scale_metrics(.x$truth, .x$.pred)
    )
    expected <- per_fold |>
      dplyr::group_by(.metric) |>
      dplyr::summarise(mean    = mean(.estimate),
                       std_err = stats::sd(.estimate) / sqrt(dplyr::n()))

    expected <- expected[match(cv_met$.metric, expected$.metric), ]
    expect_equal(cv_met$.estimate, expected$mean)
    expect_equal(cv_met$std_err, expected$std_err)

  })

  ## Read the fixture before a mock (helper-memo.R); a rerun is the fixture's
  ## run, so its out-of-fold predictions are the same
  rerun_with_fold_metrics <- function(shared, fold_metrics) {

    local_mocked_bindings(compute_original_scale_metrics = fold_metrics)

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      seed                = 42L
    )

  }

  it("keeps a cross-validated mean only over every fold: a fold with too few pairs leaves it NA, and says so", {

    ## A fold left with one complete pair has NA metrics, so no metric has a
    ## mean over every fold, nor a standard error, as in evaluate()
    shared <- fsc()
    preds  <- shared$result$cv_predictions
    folds  <- split(preds, preds$.fold)
    real   <- compute_original_scale_metrics

    result <- rerun_with_fold_metrics(shared, function(truth, estimate) {
      if (identical(truth, folds[[1]]$truth)) return(real(truth[1], estimate[1]))
      real(truth, estimate)
    })

    expect_identical(result$cv_predictions, preds)
    expect_length(folds, 3L)

    cv_met <- cv_rows_of(result$slice)
    expect_true(all(is.na(cv_met$.estimate)))
    expect_true(all(is.na(cv_met$std_err)))
    expect_true("No cross-validated metric could be recovered at the selected hyperparameters." %in%
                  warnings_of(result$slice))

  })

  it("averages rmse, rpd and rsq_trad over every fold when a fold's predictions are constant, leaves ccc NA, and keeps a warning raised while scoring on the row (#102)", {

    shared <- fsc()
    preds  <- shared$result$cv_predictions
    folds  <- split(preds, preds$.fold)
    real   <- compute_original_scale_metrics

    result <- rerun_with_fold_metrics(shared, function(truth, estimate) {
      if (identical(truth, folds[[1]]$truth)) {
        estimate <- rep(mean(estimate), length(estimate))
        warning("the first fold's predictions are constant")
      }
      real(truth, estimate)
    })

    cv_met <- cv_rows_of(result$slice)
    flat   <- c(list(rep(mean(folds[[1]]$.pred), nrow(folds[[1]]))), lapply(folds[-1], `[[`, ".pred"))
    rmse   <- mapply(function(f, p) yardstick::rmse_vec(f$truth, p), folds, flat)

    expect_equal(cv_met$.estimate[cv_met$.metric == "rmse"], mean(rmse))
    expect_equal(cv_met$std_err[cv_met$.metric == "rmse"], stats::sd(rmse) / sqrt(3))
    expect_true(is.finite(cv_met$.estimate[cv_met$.metric == "rpd"]))
    expect_true(is.finite(cv_met$.estimate[cv_met$.metric == "rsq_trad"]))
    expect_true(is.na(cv_met$.estimate[cv_met$.metric == "ccc"]))

    ## Every cross-validated metric is stored, so the line names ccc, the one
    ## left NA, as evaluate()'s configurations' do; the warning raised while
    ## the constant fold was scored is the member's
    expect_identical(startsWith(warnings_of(result$slice), "Cross-validated"),
                     warnings_of(result$slice) == cv_na_line("ccc", length(METRICS)))
    expect_true(cv_na_line("ccc", length(METRICS)) %in% warnings_of(result$slice))
    expect_true(any(grepl("the first fold's predictions are constant", warnings_of(result$slice), fixed = TRUE)))
    expect_identical(result$slice$notes$class[grepl("the first fold's predictions are constant",
                                                    result$slice$notes$note, fixed = TRUE)],
                     "simpleWarning")

  })

})


## =========================================================================
## Test metrics
## =========================================================================

describe("fit_single_config() - the test-set metrics rows", {

  it("hold the 6 metrics on the original scale (finite, reasonable), with no standard error", {

    slice    <- fsc()$result$slice
    test_met <- slice$metrics[slice$metrics$set == "test", ]
    expect_identical(test_met$.metric, names(METRICS))
    expect_true(all(is.na(test_met$std_err)))
    expect_true(is.finite(metric_of(slice, "rmse")))
    expect_true(metric_of(slice, "rmse") > 0)

  })

  it("are the metrics of the member's stored test predictions, one row per test row, its stored workflow's back-transformed predictions", {

    shared    <- fsc()
    test_rows <- rsample::testing(shared$setup$split_F)
    preds     <- back_transform_predictions(stats::predict(shared$result$workflow, new_data = test_rows)$.pred, "none")
    stored    <- shared$result$test_predictions

    expect_named(stored, c("sample_id", "config_id", "truth", ".pred", ".pred_unbounded"))
    expect_identical(stored$sample_id, test_rows$sample_id)
    expect_identical(stored$truth, test_rows$SOC)
    expect_identical(unique(stored$config_id), "fit_test_001")
    expect_identical(stored$.pred, preds)
    expect_identical(stored$.pred_unbounded, stored$.pred)
    expect_identical(compute_original_scale_metrics(stored$truth, stored$.pred)$.estimate,
                     test_rows_of(shared$result$slice)$.estimate)

  })

  it("score the fit rows as the test rows, from the stored workflow's predictions of every one of them", {

    shared   <- fsc()
    slice    <- shared$result$slice
    fit_rows <- rsample::training(shared$setup$split_F)
    preds    <- stats::predict(shared$result$workflow, new_data = fit_rows)$.pred
    want     <- compute_original_scale_metrics(fit_rows$SOC, back_transform_predictions(preds, "none"))

    train <- slice$metrics[slice$metrics$set == "train", ]
    expect_identical(train$.metric, names(METRICS))
    expect_identical(train$.estimate, want$.estimate)
    expect_true(all(is.na(train$std_err)))
    expect_identical(unique(want$n), nrow(fit_rows))

  })

})


## =========================================================================
## Back-transformation
## =========================================================================

describe("fit_single_config() - log transformation", {

  setup  <- make_fit_setup()

  ## Ensure SOC is positive for log transform
  setup$train_F$SOC <- abs(setup$train_F$SOC) + 0.1
  test_data <- rsample::testing(setup$split_F)

  config <- make_fit_config(transformation = "log")
  best_p <- make_fit_best_params()

  ## The re-tune on, so it selects (#49): one Bayesian iteration, the budget
  ## rule held off
  result <- testthat::with_mocked_bindings(fit_single_config(
    config_row       = config,
    split_F          = setup$split_F,
    cv_resamples     = setup$folds,
    calib_data       = NULL,
    role_map         = setup$role_map,
    best_params_eval = best_p,
    final_bayesian_iter = 1L,
    grid_size        = 2L,
    compute_uq       = FALSE,
    allow_par        = FALSE,
    seed             = 42L
  ), BAYES_POINTS_PER_PARAM = 0L)

  it("succeeds with log transformation", {

    expect_equal(status_of(result$slice), "success")

  })

  it(".pred and .pred_trans differ when transformation is applied", {

    cv_preds <- result$cv_predictions

    ## .pred_trans should be on log scale, .pred on original scale
    ## They should NOT be identical
    expect_false(all(cv_preds$.pred == cv_preds$.pred_trans))

  })

  it("scores the test rows on the original scale, from the back-transformed predictions", {

    preds <- stats::predict(result$workflow, new_data = test_data)$.pred
    preds <- back_transform_predictions(preds, "log")

    expect_equal(metric_of(result$slice, "rmse"), yardstick::rmse_vec(test_data$SOC, preds))

  })

  it("scores every fit row, from the stored workflow's back-transformed predictions of them", {

    fit_rows <- rsample::training(setup$split_F)
    preds    <- back_transform_predictions(stats::predict(result$workflow, new_data = fit_rows)$.pred, "log")
    want     <- compute_original_scale_metrics(fit_rows$SOC, preds)

    expect_identical(unique(want$n), nrow(fit_rows))
    expect_identical(test_rows_of(result$slice)$.metric, want$.metric)
    expect_equal(result$slice$metrics$.estimate[result$slice$metrics$set == "train"], want$.estimate)

  })

  it("selects best_params through the original-scale tuning metric set (#49)", {

    ## tune_warmstart_bayes() selects on the metric by name, rmse at the
    ## default. The transformed-config metric set comes from
    ## tuning_metric_set(), which must keep that name for selection to
    ## succeed at all.
    expect_s3_class(chosen_params(result$slice), "data.frame")
    expect_equal(nrow(chosen_params(result$slice)), 1L)
    expect_identical(search_of(result$slice)$bayes_iter, 1L)

  })

})


## =========================================================================
## Failure paths
## =========================================================================

## Every stage runs as a step of the member's unit and, when it errors,
## returns the failed result naming the stage. With a stage's exit removed
## the config still fails, but at a later stage and under that stage's name,
## so each case asserts the stage and the cause. Stages are made to fail by mocking a
## horizons step or tune::fit_resamples(), or, for the final fit, by missing
## predictor values that only train_data holds (the folds carry their own
## copy of the rows).

describe("fit_single_config() - failure paths", {

  ## The runner on the shared fit's setup. Each test reads fsc() before it
  ## mocks anything, so the shared fit is never built under a mock
  ## (helper-memo.R).
  run_on_shared <- function(setup,
                            config_row          = make_fit_config(),
                            train_data          = NULL,
                            best_params_eval    = make_fit_best_params(),
                            final_bayesian_iter = 0L) {

    fit_single_config(
      config_row          = config_row,
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = NULL,
      train_data          = train_data,
      role_map            = setup$role_map,
      best_params_eval    = best_params_eval,
      final_bayesian_iter = final_bayesian_iter,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    )

  }

  ## The re-tune's stages run only with the re-tune on: one Bayesian
  ## iteration, the budget rule held off, since these tests need the stage
  ## and not its length
  run_retuned <- function(setup) {

    local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)
    run_on_shared(setup, final_bayesian_iter = 1L)

  }

  ## The failed result: the stage named ahead of the cause, the documented
  ## values of a failed config (warm_start and start_grid_size NA when it
  ## failed before the re-tune; start_grid_size NA, with warm_start TRUE,
  ## when the re-tune was off, so no grid ran), and no fitted parts
  expect_failed_at <- function(result, stage, cause, warm_start, gridded = isFALSE(warm_start)) {

    expect_equal(status_of(result$slice), "failed")
    expect_match(error_of(result$slice), paste0("^", stage, " failed: "))
    expect_match(error_of(result$slice), cause, fixed = TRUE)
    expect_true(all(EXPECTED_FIT_FIELDS %in% names(result)))
    expect_identical(result$slice$results$cv_above_test, NA)
    expect_identical(result$slice$results$cv_above_test_reason, NA_character_)
    expect_identical(search_of(result$slice)$warm_start, warm_start)

    if (gridded) {
      expect_true(is.integer(search_of(result$slice)$start_grid_size) && !is.na(search_of(result$slice)$start_grid_size))
    } else {
      expect_identical(search_of(result$slice)$start_grid_size, NA_integer_)
    }

    expect_null(result$workflow)
    expect_null(result$cv_predictions)
    for (table in c("metrics", "params", "candidates")) {
      expect_identical(nrow(result$slice[[table]]), 0L, label = table)
    }
    expect_identical(table_findings(unbounded_slot(result$slice), result$slice$results$config_id, "SOC", slot = "models"),
                     character(0))

  }

  it("names the recipe stage when the recipe cannot be built", {

    setup <- fsc()$setup
    local_mocked_bindings(build_recipe = function(...) stop("no recipe for this config"))

    expect_failed_at(run_on_shared(setup), "Recipe building", "no recipe for this config",
                     warm_start = NA)

  })

  it("returns 'failed' when the model spec cannot be built, with every expected field and no fitted parts", {

    ## An unknown model is refused at the door; this is a spec that fails as
    ## it is built
    setup <- fsc()$setup
    local_mocked_bindings(define_model_spec = function(...) stop("no spec for this model"))
    expect_failed_at(run_on_shared(setup), "Model specification", "no spec for this model",
                     warm_start = NA)

  })

  it("names the workflow stage when the model cannot join the workflow", {

    setup <- fsc()$setup
    local_mocked_bindings(define_model_spec = function(...) "not a model specification")

    expect_failed_at(run_on_shared(setup), "Workflow creation", "model_spec", warm_start = NA)

  })

  it("names the fold preparation when the training rows' spectra cannot be baked", {

    ## The first bake handed a whole recipe is the one that transforms the
    ## training rows' spectra once, before the folds are prepped: prep()
    ## bakes its steps one at a time. (The bounds prep's own failure is named
    ## "Recipe preparation", test-failure-messages.R.)
    setup     <- fsc()$setup
    real_bake <- recipes::bake
    local_mocked_bindings(bake = function(object, ...) {
      if (inherits(object, "recipe")) stop("the prepped recipe could not be baked")
      real_bake(object, ...)
    }, .package = "recipes")

    expect_failed_at(run_on_shared(setup), "Fold preparation",
                     "the prepped recipe could not be baked", warm_start = NA)

  })

  it("names the recipe preparation when the recipe prepped for the bounds cannot be baked", {

    ## With a trained selection the third bake handed a whole recipe is the
    ## bounds prep's (rf's mtry): after the training rows' spectra are
    ## transformed, and the outcome the folds train on is baked
    setup     <- fsc()$setup
    real_bake <- recipes::bake
    bakes     <- 0L
    local_mocked_bindings(bake = function(object, ...) {
      if (inherits(object, "recipe")) {
        bakes <<- bakes + 1L
        if (bakes == 3L) stop("the prepped recipe could not be baked")
      }
      real_bake(object, ...)
    }, .package = "recipes")

    expect_failed_at(run_on_shared(setup, config_row = make_fit_config(feature_selection = "pca")),
                     "Recipe preparation", "the prepped recipe could not be baked", warm_start = NA)

  })

  it("names the parameter finalization when the bounds cannot be set", {

    setup <- fsc()$setup
    local_mocked_bindings(cap_by_data = function(...) stop("the bounds could not be set"))

    expect_failed_at(run_on_shared(setup), "Parameter finalization",
                     "the bounds could not be set", warm_start = NA)

  })

  it("names the parameter finalization when the configured ranges cannot be applied", {

    setup <- fsc()$setup
    local_mocked_bindings(apply_tune_ranges = function(...) stop("the ranges broke"))

    expect_failed_at(run_on_shared(setup), "Parameter finalization", "the ranges broke",
                     warm_start = NA)

  })

  it("names the re-tune when the warm-start search errors", {

    setup <- fsc()$setup
    local_mocked_bindings(tune_warmstart_bayes = function(...) stop("the search broke"))

    ## Its starting grid was built, so how the re-tune started is recorded
    expect_failed_at(run_retuned(setup), "Warm-start tuning", "the search broke",
                     warm_start = TRUE, gridded = TRUE)

  })

  it("names the parameter selection when the chosen candidate cannot be read", {

    setup <- fsc()$setup
    local_mocked_bindings(candidate_of = function(...) stop("the chosen candidate could not be read"))

    expect_failed_at(run_retuned(setup), "Parameter selection",
                     "the chosen candidate could not be read", warm_start = TRUE, gridded = TRUE)

  })

  it("names the parameter selection when the re-tune's choice cannot be made", {

    setup <- fsc()$setup
    local_mocked_bindings(choose_member_params = function(...) stop("the choice broke"))

    expect_failed_at(run_retuned(setup), "Parameter selection", "the choice broke",
                     warm_start = TRUE, gridded = TRUE)

  })

  it("names the parameter selection when the left-out candidates cannot be counted", {

    setup <- fsc()$setup
    local_mocked_bindings(incomplete_note = function(...) stop("the left-out candidates could not be counted"))

    expect_failed_at(run_retuned(setup), "Parameter selection",
                     "the left-out candidates could not be counted", warm_start = TRUE, gridded = TRUE)

  })

  it("names the workflow finalization when it errors", {

    setup <- fsc()$setup
    local_mocked_bindings(finalize_workflow = function(...) stop("cannot finalize"),
                          .package = "tune")

    expect_failed_at(run_on_shared(setup), "Workflow finalization", "cannot finalize",
                     warm_start = TRUE)

  })

  it("names the OOF stage when the resampled fits error", {

    setup <- fsc()$setup
    local_mocked_bindings(fit_resamples = function(...) stop("the resampled fits broke"),
                          .package = "tune")

    expect_failed_at(run_on_shared(setup), "OOF predictions", "the resampled fits broke",
                     warm_start = TRUE)

  })

  it("names the OOF back-transformation when it errors", {

    setup <- fsc()$setup
    ## The OOF call is the only one with a prediction per training row; the
    ## tuning metrics back-transform one fold's assessment rows at a time
    n_train <- nrow(setup$train_F)
    real_bt <- back_transform_predictions
    local_mocked_bindings(back_transform_predictions = function(predictions, ...) {
      if (length(predictions) == n_train) stop("the OOF inverse broke")
      real_bt(predictions, ...)
    })

    expect_failed_at(run_on_shared(setup), "OOF back-transformation", "the OOF inverse broke",
                     warm_start = TRUE)

  })

  it("names the cross-validated metrics when the folds cannot be summarized", {

    setup <- fsc()$setup
    local_mocked_bindings(over_every_fold = function(...) stop("the folds could not be summarized"))

    expect_failed_at(run_on_shared(setup), "Cross-validated metrics",
                     "the folds could not be summarized", warm_start = TRUE)

  })

  it("names the final fit when it errors", {

    setup <- fsc()$setup
    ## glmnet refuses missing predictor values; the column is one the raw
    ## step's edge trim keeps
    train <- rsample::training(setup$split_F)
    train[[grep("^wn_", names(train), value = TRUE)[5]]][1:3] <- NA

    expect_failed_at(run_on_shared(setup, make_fit_config(model = "elastic_net"),
                                   train_data = train, best_params_eval = NULL),
                     "Final model fit", "missing values", warm_start = FALSE)

  })

  it("names the test prediction when it errors", {

    setup <- fsc()$setup
    ## The runner's call is the only one that predicts from a whole workflow
    real_predict <- stats::predict
    local_mocked_bindings(predict = function(object, ...) {
      if (inherits(object, "workflow")) stop("the test rows could not be predicted")
      real_predict(object, ...)
    }, .package = "stats")

    expect_failed_at(run_on_shared(setup), "Test prediction",
                     "the test rows could not be predicted", warm_start = TRUE)

  })

  it("names the test back-transformation when it errors", {

    ## The folds are back-transformed as they are scored, and a fold can
    ## hold as many rows as the test set, so the test rows' call is known by
    ## its predictions: those of the runner's one prediction from a whole
    ## workflow, which is of the test rows
    setup        <- fsc()$setup
    test_preds   <- NULL
    real_predict <- stats::predict
    local_mocked_bindings(predict = function(object, ...) {
      predicted <- real_predict(object, ...)
      if (inherits(object, "workflow")) test_preds <<- predicted$.pred
      predicted
    }, .package = "stats")
    real_bt <- back_transform_predictions
    local_mocked_bindings(back_transform_predictions = function(predictions, ...) {
      if (identical(predictions, test_preds)) stop("the test inverse broke")
      real_bt(predictions, ...)
    })

    expect_failed_at(run_on_shared(setup), "Test back-transformation", "the test inverse broke",
                     warm_start = TRUE)

  })

  it("names the test metrics when the test rows cannot be scored", {

    ## The folds are scored by the same function; only the test rows' call
    ## fails
    setup        <- fsc()$setup
    test_truth   <- rsample::testing(setup$split_F)$SOC
    real_metrics <- compute_original_scale_metrics
    local_mocked_bindings(compute_original_scale_metrics = function(truth, estimate) {
      if (identical(truth, test_truth)) stop("the test rows could not be scored")
      real_metrics(truth, estimate)
    })

    expect_failed_at(run_on_shared(setup), "Test metrics", "the test rows could not be scored",
                     warm_start = TRUE)

  })

  it("names the CV-above-test check when it errors", {

    setup <- fsc()$setup
    local_mocked_bindings(check_cv_above_test = function(...) stop("the check broke"))

    expect_failed_at(run_on_shared(setup), "CV-above-test check", "the check broke",
                     warm_start = TRUE)

  })

})


## =========================================================================
## The CV-above-test check
## =========================================================================

describe("fit_single_config() - the metric it is given", {

  it("hands its re-tune the metric it is given, leading the metric set the search optimizes", {

    ## The shared fit's setup, read before anything is mocked (helper-memo.R)
    setup <- fsc()$setup
    seen  <- NULL

    ## The re-tune is recorded and then stopped: the member fails there,
    ## which is all this needs. One Bayesian iteration, the budget rule held
    ## off, so the re-tune runs.
    local_mocked_bindings(
      tune_warmstart_bayes = function(..., metric_set, metric = DEFAULT_METRIC) {
        seen <<- c(metric = metric, first = names(attributes(metric_set)$metrics)[1])
        stop("recorded")
      },
      BAYES_POINTS_PER_PARAM = 0L
    )

    result <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = NULL,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 1L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L,
      metric              = "ccc"
    )

    expect_identical(seen, c(metric = "ccc", first = "ccc"))
    expect_identical(status_of(result$slice), "failed")

  })

})


describe("fit_single_config() - the CV-above-test check", {

  config <- make_fit_config()
  best_p <- make_fit_best_params()

  it("cv_above_test_reason is a string when cv_above_test is TRUE", {

    ## The shared fit's setup with its test rows' outcomes replaced by noise,
    ## so the test RPD falls well below the CV RPD
    deg_setup <- fsc()$setup

    test_rows <- rsample::complement(deg_setup$split_F)
    train_soc <- deg_setup$train_F$SOC
    deg_setup$split_F$data$SOC[test_rows] <- withr::with_seed(
      7, stats::rnorm(length(test_rows), mean(train_soc), stats::sd(train_soc))
    )

    flagged <- fit_single_config(
      config_row       = config,
      split_F          = deg_setup$split_F,
      cv_resamples     = deg_setup$folds,
      calib_data       = NULL,
      role_map         = deg_setup$role_map,
      best_params_eval = best_p,
      final_bayesian_iter = 0L,
      grid_size        = 2L,
      compute_uq       = FALSE,
      allow_par        = FALSE,
      seed             = 42L
    )

    expect_equal(status_of(flagged$slice), "success")
    expect_true(flagged$slice$results$cv_above_test)
    expect_true(is.character(flagged$slice$results$cv_above_test_reason))
    expect_true(nchar(flagged$slice$results$cv_above_test_reason) > 0)
    expect_match(flagged$slice$results$cv_above_test_reason, "below the CV mean RPD",
                 fixed = TRUE)

  })

})


## =========================================================================
## UQ and AD skipped when compute_uq and compute_ad are FALSE
## =========================================================================
## fit_single_config() fits UQ only when compute_uq is TRUE and a calibration
## set is given, and AD only when compute_ad is TRUE and one is given. fit()
## also drops the bundles when its flags are FALSE, so these gates are visible
## only here, with a calibration set present.

describe("fit_single_config() - a warm-start search that fails (#209)", {

  it("keeps the starting grid's choice and records on the member that the search failed", {

    shared <- fsc()

    ## The search errors before its first iteration, as tune_bayes() does on
    ## a starting grid of one point
    local_mocked_bindings(tune_bayes = function(...) stop("The GP model requires 2+ initial points."),
                          .package = "tune")

    result <- suppressWarnings(fit_single_config(
      config_row          = make_fit_config(),
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      calib_data          = NULL,
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 2L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      compute_ad          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    ))

    expect_equal(status_of(result$slice), "success")
    expect_true(any(grepl(
      "The warm-start Bayesian search failed, so the hyperparameters were chosen from its starting grid alone",
      warnings_of(result$slice), fixed = TRUE
    )))

    ## A substitution warning on the member's records, which fit() lifts once
    ## to its log, as evaluate()'s configuration does
    records <- attr(result, "unit_records")
    fell_back <- startsWith(records$message, "The warm-start Bayesian search failed")
    expect_identical(records$class[fell_back], "horizons_warning_substitution")

  })

})

describe("fit_single_config() - UQ and AD disabled", {

  it("uq and ad are NULL when compute_uq and compute_ad are FALSE, even with a calibration set", {

    shared <- fsc()

    ## fit_uq() and fit_ad() return sentinels, so a gate that let either run
    ## would leave a bundle whatever the calibration set's size. The test rows
    ## stand in for the calibration set: with both mocked, nothing reads them.
    local_mocked_bindings(
      fit_uq = function(...) list(sentinel = "fit_uq() ran"),
      fit_ad = function(...) list(sentinel = "fit_ad() ran")
    )

    result <- fit_single_config(
      config_row       = make_fit_config(),
      split_F          = shared$setup$split_F,
      cv_resamples     = shared$setup$folds,
      calib_data       = rsample::testing(shared$setup$split_F),
      role_map         = shared$setup$role_map,
      best_params_eval = make_fit_best_params(),
      final_bayesian_iter = 0L,
      grid_size        = 2L,
      compute_uq       = FALSE,
      compute_ad       = FALSE,
      allow_par        = FALSE,
      seed             = 42L
    )

    ## The fit reached the UQ and AD steps, so only the gates kept the
    ## bundles out
    expect_equal(status_of(result$slice), "success")
    expect_null(result$uq)
    expect_null(result$ad)

  })

})


## =========================================================================
## Row minimums
## =========================================================================

describe("fit_single_config() - row minimums", {

  it("hands its minimums to the UQ, AD and CV-above-test steps", {

    shared <- fsc()

    seen <- list()
    local_mocked_bindings(
      fit_uq            = function(..., min_calib_rows) { seen$uq <<- min_calib_rows; NULL },
      fit_ad            = function(..., min_calib_rows, min_ad_rows) {
        seen$ad <<- c(min_calib_rows, min_ad_rows)
        NULL
      },
      check_cv_above_test = function(..., min_n) {
        seen$cv_above_test <<- min_n
        list(cv_above_test = FALSE, reason = NA_character_)
      }
    )

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      calib_data          = rsample::testing(shared$setup$split_F),
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = TRUE,
      compute_ad          = TRUE,
      allow_par           = FALSE,
      seed                = 42L,
      min_calib_rows      = 12L,
      min_ad_rows         = 5L,
      min_cv_above_test_rows = 6L
    )

    expect_identical(seen, list(cv_above_test = 6L, uq = 12L, ad = c(12L, 5L)))

  })

})


## =========================================================================
## A run whose stages warn and whose last steps fail
## =========================================================================
## One run, read by three tests: every stage's warnings reach the member's
## log (#96); test metrics that cannot be computed come back as six NAs; a
## butcher() failure stores the unbutchered workflow. render_warning_log()
## shows five lines, most frequent first; each stage's warning is raised ten
## times, more than any of tune's notes can arrive, and mtry is the two
## predictors the raw step keeps, so tune adds no note of its own. The
## re-tune runs, so its stage warns: one Bayesian iteration, the budget rule
## held off.

build_fsc_mocked <- function() {

  setup      <- make_fit_setup(outcome_noise = 0.1)
  test_truth <- rsample::testing(setup$split_F)$SOC

  real_recipe    <- build_recipe
  real_spec      <- define_model_spec
  real_preds     <- prepped_predictors
  real_tune      <- tune_warmstart_bayes
  real_resamples <- tune::fit_resamples
  real_metrics   <- compute_original_scale_metrics

  warn_then <- function(message, f) {
    function(...) {
      for (i in 1:10) warning(message, call. = FALSE)
      f(...)
    }
  }

  run <- function() {
    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = NULL,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(mtry = 2L),
      final_bayesian_iter = 1L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    )
  }

  result <- testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      testthat::with_mocked_bindings(
        run(),
        fit_resamples = warn_then("the OOF stage warned", real_resamples),
        .package = "tune"
      ),
      butcher = function(x, ...) stop("butcher failed"),
      .package = "butcher"
    ),
    BAYES_POINTS_PER_PARAM = 0L,
    build_recipe         = warn_then("the recipe stage warned", real_recipe),
    define_model_spec    = warn_then("the model stage warned", real_spec),
    prepped_predictors   = warn_then("the finalize stage warned", real_preds),
    tune_warmstart_bayes = warn_then("the tuning stage warned", real_tune),
    ## What compute_original_scale_metrics() returns when fewer than two test
    ## rows have both a truth and a prediction
    compute_original_scale_metrics = function(truth, estimate) {
      if (identical(truth, test_truth)) return(real_metrics(truth[1], estimate[1]))
      real_metrics(truth, estimate)
    }
  )

  list(setup = setup, result = result)

}

fsc_mocked <- function() memo_fixture("fsc_mocked", build_fsc_mocked)

describe("fit_single_config() - a run whose stages warn and whose last steps fail", {

  it("carries every stage's warnings into the member's log (#96)", {

    result <- fsc_mocked()$result
    expect_equal(status_of(result$slice), "success")

    for (message in c("the recipe stage warned", "the model stage warned",
                      "the finalize stage warned", "the tuning stage warned",
                      "the OOF stage warned")) {
      expect_true(any(grepl(message, warnings_of(result$slice), fixed = TRUE)), label = message)
    }

  })

  it("reports all six test metrics as NA when they cannot be computed, and says why", {

    test_met <- test_rows_of(fsc_mocked()$result$slice)
    expect_identical(test_met$.metric, names(METRICS))
    expect_identical(test_met$.estimate, rep(NA_real_, length(METRICS)))
    expect_true(
      "The test-set metrics are NA: 1 test row has both an observed value and a prediction, and they need two." %in%
        warnings_of(fsc_mocked()$result$slice)
    )

  })

  it("stores the unbutchered workflow when butcher() fails, and it predicts, with a note saying so", {

    shared <- fsc_mocked()
    wf     <- shared$result$workflow

    expect_s3_class(wf, "workflow")
    expect_false(inherits(wf, "butchered_workflow"))

    test_data <- rsample::testing(shared$setup$split_F)
    expect_equal(nrow(stats::predict(wf, new_data = test_data)), nrow(test_data))

    ## A note on the member's row and in its records, for fit() to log; not a
    ## warning
    note <- "The fitted workflow is stored whole, not slimmed: butcher failed"
    expect_true(any(startsWith(warnings_of(shared$result$slice), note)))

    records <- attr(shared$result, "unit_records")
    expect_identical(records$type[startsWith(records$message, note)], "note")
    expect_identical(records$unit[startsWith(records$message, note)], "member")

  })

})


## =========================================================================
## Measured coverage when it cannot be measured (#118)
## =========================================================================
## fit_uq() returns a sentinel bundle, so the coverage step is reached without
## a quantile forest; the test rows stand in for the calibration set.

describe("fit_single_config() - measured coverage when it cannot be measured (#118)", {

  run_with_uq <- function(setup) {

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = rsample::testing(setup$split_F),
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(mtry = 2L),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = TRUE,
      allow_par           = FALSE,
      seed                = 42L
    )

  }

  no_coverage <- list(test_coverage = NA_real_, test_mean_width = NA_real_, n_test = 0L)

  skipped_lines <- function(result) {
    records <- attr(result, "unit_records")
    records$message[records$class %in% "horizons_warning_skipped"]
  }

  it("leaves the figures NA and says coverage was skipped, with the interval step that failed, when no intervals can be built", {

    setup <- fsc()$setup
    ## predict_intervals() fails at the step it labels
    local_mocked_bindings(
      fit_uq            = function(...) list(sentinel = "fit_uq() ran"),
      predict_intervals = function(...) unit_step("uq_quantiles", stop("intervals could not be built"))
    )

    result <- run_with_uq(setup)

    expect_equal(status_of(result$slice), "success")
    expect_identical(result$uq[names(no_coverage)], no_coverage)
    expect_identical(skipped_lines(result), paste(
      "Measured test coverage was not computed: Interval quantiles failed:",
      "intervals could not be built"
    ))

  })

  it("leaves the figures NA, and keeps the bundle, when measuring errors, and says why", {

    setup <- fsc()$setup
    local_mocked_bindings(
      fit_uq                 = function(...) list(sentinel = "fit_uq() ran"),
      test_interval_coverage = function(...) stop("coverage could not be measured")
    )

    result <- run_with_uq(setup)

    expect_equal(result$uq$sentinel, "fit_uq() ran")
    expect_identical(result$uq[names(no_coverage)], no_coverage)
    expect_true(startsWith(skipped_lines(result),
                           "Measured test coverage was not computed: coverage could not be measured"))

  })

  it("hands the CV-above-test check the bounded test predictions and the measured coverage the unbounded ones, as predict() builds intervals around them", {

    setup <- fsc()$setup
    seen  <- list()
    real_check <- check_cv_above_test
    local_mocked_bindings(
      fit_uq                 = function(...) list(sentinel = "fit_uq() ran"),
      test_interval_coverage = function(uq, test_preds, ...) {
        seen$coverage <<- test_preds
        list(test_coverage = 0.9, test_mean_width = 1, n_test = length(test_preds))
      },
      check_cv_above_test    = function(cv_metrics, test_truth, test_preds, ...) {
        seen$check <<- test_preds
        real_check(cv_metrics, test_truth, test_preds, ...)
      }
    )

    ## A bound under most test predictions, so it changes them
    bound  <- stats::median(rsample::testing(setup$split_F)$SOC)
    result <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = rsample::testing(setup$split_F),
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(mtry = 2L),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = TRUE,
      allow_par           = FALSE,
      seed                = 42L,
      response_bound      = bound
    )

    stored <- result$test_predictions
    expect_gt(sum(stored$.pred_unbounded > bound), 0L)
    expect_identical(seen$check, stored$.pred)
    expect_identical(seen$coverage, stored$.pred_unbounded)
    expect_identical(max(stored$.pred), bound)

    ## The test rows' readings are the bounded predictions', with their count
    test <- result$slice$metrics[result$slice$metrics$set == "test", ]
    expect_identical(test$.estimate, compute_original_scale_metrics(stored$truth, stored$.pred)$.estimate)
    expect_identical(unique(test$n_bounded), sum(stored$.pred_unbounded > bound))

  })

  it("says the interval recipe's bake failed when the test rows cannot be baked for it", {

    ## Every bake after the bundle is built is the test rows' for coverage
    setup     <- fsc()$setup
    uq_ran    <- FALSE
    real_bake <- recipes::bake
    local_mocked_bindings(fit_uq = function(...) {
      uq_ran <<- TRUE
      list(sentinel = "fit_uq() ran")
    })
    local_mocked_bindings(bake = function(object, ...) {
      if (uq_ran) stop("the test rows could not be baked")
      real_bake(object, ...)
    }, .package = "recipes")

    result <- run_with_uq(setup)

    expect_equal(status_of(result$slice), "success")
    expect_identical(result$uq[names(no_coverage)], no_coverage)
    expect_identical(skipped_lines(result), paste(
      "Measured test coverage was not computed: Interval recipe bake failed:",
      "the test rows could not be baked"
    ))

  })

  it("lets the interval builder's tripwire stop the member", {

    setup <- fsc()$setup
    local_mocked_bindings(
      fit_uq            = function(...) list(sentinel = "fit_uq() ran"),
      predict_intervals = function(...) abort_horizons("Rows misaligned.", kind = "internal")
    )

    expect_error(run_with_uq(setup), "Rows misaligned.", fixed = TRUE,
                 class = "horizons_error_internal")

  })

  it("leaves the figures NA when no test row has both bounds", {

    ## Intervals come back, but every bound is NA, as they are when every test
    ## prediction is: no row can be scored
    local_mocked_bindings(predict_intervals = function(uq, point_pred, ...) {
      tibble::tibble(.pred_lower = NA_real_, .pred_upper = NA_real_,
                     .interval_width = NA_real_)[rep(1L, length(point_pred)), ]
    })

    coverage <- test_interval_coverage(uq = list(), test_preds = rep(NA_real_, 4),
                                       test_features = NULL, test_truth = c(1, 2, 3, 4),
                                       config_id = "cfg_001", outcome_range = c(0, Inf))

    expect_identical(coverage, no_coverage)

  })

  it("scores only the rows with an outcome and both bounds", {

    ## Of five rows, one lacks its outcome, one its lower bound and one its
    ## upper bound; of the two scored, the first is covered and the second
    ## is not
    intervals <- tibble::tibble(.pred_lower     = c(0, 0, 0, NA, 1),
                                .pred_upper     = c(2, 2, 4, 3, NA),
                                .interval_width = c(2, 2, 4, NA, NA))

    expect_identical(interval_coverage(c(1, NA, 5, 2, 3), intervals),
                     list(test_coverage = 0.5, test_mean_width = 3, n_test = 2L))

  })

})


## =========================================================================
## A search space that fits the budget
## =========================================================================
## 20 wavenumbers keep 12 predictors past the raw step's edge trim, so a
## plsr member's num_comp takes 12 values.

describe("fit_single_config() - a search space that fits the budget", {

  run_plsr <- function(final_bayesian_iter, model = "plsr", ...) {

    setup    <- make_fit_setup(n_wn = 20)
    searched <- FALSE

    local_mocked_bindings(bayes_search = function(...) {
      searched <<- TRUE
      list(results = list(...)$initial, n_dropped = 0L, n_iter = 0L, stop = "completed")
    })

    result <- fit_single_config(
      config_row          = make_fit_config(model = model),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = final_bayesian_iter,
      grid_size           = 2L,
      seed                = 42L,
      ...
    )

    list(result = result, searched = searched)

  }

  it("grids every point and runs no Bayesian search, with no warning, when the space has no more points than both together", {

    got <- run_plsr(25L)

    expect_identical(status_of(got$result$slice), "success")
    expect_false(got$searched)
    expect_identical(search_of(got$result$slice)$start_grid_size, 12L)
    expect_false(any(grepl("Bayesian search", warnings_of(got$result$slice), fixed = TRUE)))

  })

  it("grids plsr's every count whatever the budget, one fit a fold", {

    got <- run_plsr(1L)

    expect_identical(status_of(got$result$slice), "success")
    expect_false(got$searched)
    expect_identical(search_of(got$result$slice)$start_grid_size, 12L)

  })

  it("still searches a space whose fits outnumber the budget", {

    ## rf on 12 predictors: 12 values of mtry by 39 of min_n
    got <- run_plsr(5L, model = "rf")

    expect_identical(status_of(got$result$slice), "success")
    expect_true(got$searched)
    expect_identical(search_of(got$result$slice)$start_grid_size, 2L)

  })

  it("grids whole a space that fits the raised budget, though not the iterations asked for", {

    ## rf over 5 values of mtry by 3 of min_n: 15 fits against 2 + 3 asked
    ## for, and 2 + 18 once the budget rule raises the two-parameter search
    got <- run_plsr(3L, model = "rf", tune_ranges = list(mtry = c(1, 5), min_n = c(2, 4)))

    expect_identical(status_of(got$result$slice), "success")
    expect_false(got$searched)
    expect_identical(search_of(got$result$slice)$start_grid_size, 15L)

  })

})


## =========================================================================
## The ranges searched (tune_ranges)
## =========================================================================

describe("fit_single_config() - the ranges searched (tune_ranges)", {

  it("keeps the warm-start grid and every re-tune candidate within a committees range, evaluate()'s choice outside it clamped", {

    skip_if_not_installed("Cubist")

    seen        <- new.env()
    real_retune <- tune_warmstart_bayes
    local_mocked_bindings(tune_warmstart_bayes = function(...) {
      seen$grid <- list(...)$initial_grid
      out       <- real_retune(...)
      seen$results <- out$tune_results
      seen$best    <- out$best_params
      out
    })

    setup  <- make_fit_setup(n = 40, n_wn = 12)
    result <- suppressWarnings(fit_single_config(
      config_row          = make_fit_config(model = "cubist"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = tibble::tibble(committees = 20L, neighbors = 3L, max_rules = 20L),
      final_bayesian_iter = 3L,
      grid_size           = 3L,
      tune_ranges         = list(committees = c(1, 8)),
      seed                = 42L,
      isolate             = FALSE
    ))

    expect_identical(status_of(result$slice), "success")
    expect_true(search_of(result$slice)$warm_start)
    expect_true(all(seen$grid$committees >= 1 & seen$grid$committees <= 8))
    expect_true(8L %in% seen$grid$committees)
    expect_true(all(tune::collect_metrics(seen$results)$committees <= 8))

    ## Every candidate the re-tune scored is in the member's tables, the one
    ## it kept chosen, as a configuration's are
    expect_identical(result$slice[c("candidates", "params")],
                     candidate_tables(seen$results, seen$best, result$slice$results$config_id, "SOC")[c("candidates", "params")])
    expect_identical(table_findings(unbounded_slot(result$slice), result$slice$results$config_id, "SOC", slot = "models"),
                     character(0))

  })

})


## =========================================================================
## The Bayesian budget per tuned parameter
## =========================================================================

describe("fit_single_config() - the Bayesian budget per tuned parameter", {

  it("gives the re-tune ten points a tuned parameter less the points it starts from when that is more than asked", {

    seen <- NULL
    local_mocked_bindings(tune_warmstart_bayes = function(..., bayesian_iter) {
      seen <<- bayesian_iter
      stop("stopped after the budget")
    })

    setup <- make_fit_setup()
    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 3L,
      grid_size           = 2L,
      seed                = 42L
    )

    ## rf tunes two: 20 points less the start of evaluate()'s point and its
    ## two neighbors, not the grid of 2
    expect_identical(seen, 17L)

  })

})


## =========================================================================
## The points the re-tune starts from
## =========================================================================

describe("fit_single_config() - the points the re-tune starts from", {

  ## The re-tune is stopped once it has its starting grid
  start_of <- function(model, best_params_eval, setup = make_fit_setup(), grid_size = 7L) {

    seen <- NULL
    local_mocked_bindings(tune_warmstart_bayes = function(..., initial_grid) {
      seen <<- initial_grid
      stop("stopped after the starting grid")
    })

    member <- fit_single_config(
      config_row          = make_fit_config(model = model),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = best_params_eval,
      final_bayesian_iter = 3L,
      grid_size           = grid_size,
      seed                = 42L,
      isolate             = FALSE
    )

    list(member = member, grid = seen)

  }

  it("starts from evaluate()'s point and d points drawn around it for d tuned parameters, whatever grid_size is", {

    rf <- start_of("rf", make_fit_best_params())

    expect_identical(search_of(rf$member$slice)$start_grid_size, 3L)
    expect_identical(nrow(rf$grid), 3L)
    expect_true(point_in_grid(tibble::tibble(mtry = 2L, min_n = 5L), rf$grid))

    skip_if_not_installed("Cubist")

    cubist <- start_of("cubist", tibble::tibble(committees = 5L, neighbors = 3L, max_rules = 20L),
                       setup = make_fit_setup(n_wn = 12))

    expect_identical(search_of(cubist$member$slice)$start_grid_size, 4L)

  })

  it("starts a cold start from a space-filling grid of grid_size points", {

    expect_identical(search_of(start_of("rf", NULL)$member$slice)$start_grid_size, 7L)

  })

})


## =========================================================================
## The re-tune off (final_bayesian_iter = 0)
## =========================================================================

describe("fit_single_config() - the re-tune off", {

  ## The re-tune's grid and its search, recorded as they are asked for
  run_off <- function(best_params_eval, model = "rf") {

    asked      <- character(0)
    real_grid  <- build_warmstart_grid
    real_tune  <- tune_warmstart_bayes
    local_mocked_bindings(
      build_warmstart_grid = function(...) { asked <<- c(asked, "grid"); real_grid(...) },
      tune_warmstart_bayes = function(...) { asked <<- c(asked, "tune"); real_tune(...) }
    )

    setup  <- fsc()$setup
    result <- fit_single_config(
      config_row          = make_fit_config(model = model),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = best_params_eval,
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      seed                = 42L
    )

    list(result = result, asked = asked)

  }

  it("keeps evaluate()'s parameters, clamped, with no starting grid and no search", {

    ## evaluate()'s mtry of 5 is above the two predictors the raw step keeps
    got <- run_off(make_fit_best_params())

    expect_identical(got$asked, character(0))
    expect_identical(status_of(got$result$slice), "success")
    expect_identical(chosen_params(got$result$slice)$mtry, 2)
    expect_identical(chosen_params(got$result$slice)$min_n, 5)
    expect_false(search_of(got$result$slice)$retune_moved)
    expect_true(search_of(got$result$slice)$warm_start)
    expect_identical(search_of(got$result$slice)$start_grid_size, NA_integer_)
    expect_identical(search_of(got$result$slice)$bayes_iter, NA_integer_)
    expect_identical(search_of(got$result$slice)$bayes_stop, NA_character_)

  })

  it("still grids a cold start, choosing its best candidate", {

    got <- run_off(NULL)

    expect_identical(got$asked, c("grid", "tune"))
    expect_identical(search_of(got$result$slice)$start_grid_size, 2L)
    expect_identical(search_of(got$result$slice)$retune_moved, NA)

  })

  it("clamps evaluate()'s mtry to the fewest predictors any of the member's preps keeps", {

    ## Correlation selection on 22 bands, the first fold's prep cut to three
    ## predictors while the training part's keeps more, as in
    ## evaluate_single_config()'s tests: evaluate()'s mtry of 20 is clamped
    ## to the three every out-of-fold fit can take
    real_prep <- prep_fold_entry
    training  <- NULL
    local_mocked_bindings(prep_fold_entry = function(unit, ...) {
      entry <- real_prep(unit, ...)
      if (identical(unit$fold_i, 0L)) training <<- length(entry$kept)
      if (identical(unit$fold_i, 1L)) entry$kept <- entry$kept[1:3]
      entry
    })

    setup  <- make_fit_setup(n = 60, n_wn = 30)
    result <- fit_single_config(
      config_row          = make_fit_config(feature_selection = "correlation"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(mtry = 20L),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      seed                = 42L
    )

    expect_gt(training, 3L)
    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$mtry, 3)
    expect_false(any(grepl("columns were requested", warnings_of(result$slice), fixed = TRUE)))

  })

  it("keeps the training part's Boruta or CARS selection in its final fit", {

    skip_if_not_installed("Boruta")

    ## The setup evaluate_single_config()'s test reads (80 bands), here at
    ## run seed 5: of seeds 1 to 5 and 7, the only one where a final fit
    ## drawing a selection of its own keeps other bands under both
    ## selections (3 and 7 do under Boruta alone). The seed the final fit's
    ## selection draws under is checked without the draws in the stages'
    ## units, below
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

    setup <- make_fit_setup(n = 90, n_wn = 80)

    for (selection in c("boruta", "cars")) {

      seen$training <- seen$final <- NULL
      result <- suppressWarnings(fit_single_config(
        config_row          = make_fit_config(feature_selection = selection),
        split_F             = setup$split_F,
        cv_resamples        = setup$folds,
        role_map            = setup$role_map,
        best_params_eval    = make_fit_best_params(mtry = 1L),
        final_bayesian_iter = 0L,
        grid_size           = 2L,
        seed                = 5L
      ))

      expect_identical(status_of(result$slice), "success", label = selection)
      expect_gt(length(seen$training), 0L)
      expect_setequal(seen$final, seen$training)

    }

  })

  it("clamps evaluate()'s hidden_units within the weight budget it is given, and says so", {

    skip_if_not_installed("nnet")

    ## Two predictors past the raw step's trim, so a budget of 20 weights
    ## holds 4 hidden units
    setup  <- fsc()$setup
    result <- suppressWarnings(fit_single_config(
      config_row          = make_fit_config(model = "mlp"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = tibble::tibble(hidden_units = 8L, penalty = 0.01, epochs = 50L),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      max_weights         = 20,
      seed                = 42L
    ))

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$hidden_units, 4)
    expect_true(any(grepl("The weight budget capped hidden_units at 4, below the range's 10", warnings_of(result$slice),
                          fixed = TRUE)))

  })

})


describe("fit_single_config() - a kept or moved member's out-of-fold predictions", {

  ## The re-tune's choice made on hand-set scores (lead_scores(), as in the
  ## margin's tests below), against the same member with the re-tune off,
  ## started from the parameters chosen: its out-of-fold predictions are
  ## fit_resamples() at those parameters under the `oof` stage on either path
  member_at <- function(lead = NULL, best_params_eval = make_fit_best_params()) {

    setup     <- fsc()$setup
    incumbent <- tibble::tibble(mtry = 2L, min_n = 5L)

    if (!is.null(lead)) {
      local_hand_scored_grid(lead_scores(incumbent, lead)$score)
      local_mocked_bindings(bayes_search = function(...) {
        list(results = list(...)$initial, n_dropped = 0L, n_iter = 1L, stop = "completed")
      })
    }

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = best_params_eval,
      final_bayesian_iter = if (is.null(lead)) 0L else 1L,
      grid_size           = 3L,
      seed                = 42L
    )

  }

  it("gives a kept member evaluate()'s point's predictions, and a moved one its candidate's", {

    kept  <- member_at(lead = 0.5)
    moved <- member_at(lead = 2)

    expect_false(search_of(kept$slice)$retune_moved)
    expect_true(search_of(moved$slice)$retune_moved)

    off_kept  <- member_at(best_params_eval = make_fit_best_params())
    off_moved <- member_at(best_params_eval = chosen_params(moved$slice)[c("mtry", "min_n")])

    expect_identical(kept$cv_predictions, off_kept$cv_predictions)
    expect_identical(test_rows_of(kept$slice), test_rows_of(off_kept$slice))
    expect_identical(moved$cv_predictions, off_moved$cv_predictions)
    expect_false(identical(moved$cv_predictions, kept$cv_predictions))

  })

})


## =========================================================================
## The re-tune's stopping rule
## =========================================================================

describe("fit_single_config() - the re-tune's stopping rule", {

  it("passes no_improve to the re-tune, and keeps how far its search went on the member, failed or not", {

    setup <- make_fit_setup()
    seen  <- NULL
    local_mocked_bindings(tune_warmstart_bayes = function(..., no_improve) {
      seen <<- no_improve
      list(tune_results = NULL, best_params = NULL, grid = NULL, n_dropped = 0L,
           bayes_iter = 4L, bayes_stop = "no_improve")
    })

    ## The member fails after its re-tune, reading the warnings of a result
    ## that is not there, and still says how far the search went
    member <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 30L,
      grid_size           = 2L,
      no_improve          = 2L,
      seed                = 42L
    )

    expect_identical(seen, 2L)
    expect_identical(status_of(member$slice), "failed")
    expect_identical(search_of(member$slice)$bayes_iter, 4L)
    expect_identical(search_of(member$slice)$bayes_stop, "no_improve")

  })

  it("keeps whether the re-tune moved off evaluate()'s parameters, and by how much, on a member that fails after its choice", {

    setup <- make_fit_setup()
    local_mocked_bindings(tune_warmstart_bayes = function(...) {
      list(tune_results = NULL, best_params = NULL, moved = TRUE, gain = 2, grid = NULL,
           n_dropped = 0L, bayes_iter = 4L, bayes_stop = "completed")
    })

    member <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 3L,
      grid_size           = 2L,
      seed                = 42L,
      keep_traces         = TRUE
    )

    expect_identical(status_of(member$slice), "failed")
    expect_true(search_of(member$slice)$retune_moved)
    expect_identical(member$retune_gain, 2)

    ## Its one error, with its class and, under keep_traces, its backtrace;
    ## its search's record; and no readings
    error <- error_note(member$slice)
    expect_identical(nrow(error), 1L)
    expect_false(is.na(error$class))
    expect_type(error$trace[[1]], "character")
    expect_identical(search_of(member$slice)[c("warm_start", "start_grid_size", "bayes_iter", "bayes_stop")],
                     tibble::tibble(warm_start = TRUE, start_grid_size = 3L, bayes_iter = 4L,
                                    bayes_stop = "completed"))
    for (table in c("metrics", "params", "candidates")) {
      expect_identical(nrow(member$slice[[table]]), 0L, label = table)
    }

  })

})


## =========================================================================
## The re-tune's choice: evaluate()'s point unless a candidate beats it
## =========================================================================
## The starting grid's fold RMSEs are set by hand (set_fold_rmse()), so each
## test fixes how far the best candidate leads evaluate()'s point, in the
## best's standard errors (LEAD_SE).

describe("fit_single_config() - the re-tune keeps evaluate()'s hyperparameters unless a candidate beats them by the margin", {

  ## rf's starting grid of three points: the first candidate other than
  ## evaluate()'s point leads it by `lead` of its standard errors, and the
  ## third trails both. The search returns its starting grid, so the choice
  ## is made on these scores.
  run_scored <- function(lead) {

    setup     <- fsc()$setup
    ## evaluate()'s mtry of 5, clamped to the two predictors the raw step keeps
    incumbent <- tibble::tibble(mtry = 2L, min_n = 5L)
    scores    <- lead_scores(incumbent, lead)

    local_hand_scored_grid(scores$score)
    local_mocked_bindings(bayes_search = function(...) {
      list(results = list(...)$initial, n_dropped = 0L, n_iter = 1L, stop = "completed")
    })

    result <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 1L,
      grid_size           = 3L,
      seed                = 42L
    )

    list(result = result, incumbent = incumbent, other = scores$other())

  }

  it("keeps evaluate()'s point when the best candidate leads it by less than its standard error", {

    got <- run_scored(0.5)

    expect_identical(status_of(got$result$slice), "success")
    expect_equal(chosen_params(got$result$slice)[c("mtry", "min_n")], got$incumbent)
    expect_identical(table_findings(unbounded_slot(got$result$slice), "fit_test_001", "SOC", slot = "models"),
                     character(0))
    expect_false(search_of(got$result$slice)$retune_moved)
    expect_equal(got$result$retune_gain, 0.5)

  })

  it("moves to the best candidate when it leads evaluate()'s point by more", {

    got <- run_scored(2)

    expect_identical(status_of(got$result$slice), "success")
    expect_equal(chosen_params(got$result$slice)[c("mtry", "min_n")], got$other)
    expect_false(isTRUE(all(got$other == got$incumbent)))
    expect_true(search_of(got$result$slice)$retune_moved)
    expect_equal(got$result$retune_gain, 2)

  })

  ## A plsr member's counts are gridded whole: 20 wavenumbers keep 12
  ## predictors, so num_comp takes 1 to 12. Count 3 is the best, `incumbent`
  ## scores as `scores` gives, and every other count trails.
  run_whole <- function(num_comp, scored_at, scores) {

    setup <- make_fit_setup(n_wn = 20)

    local_hand_scored_grid(function(row) {
      if (row$num_comp == 3L) LEAD_BASE else if (row$num_comp == scored_at) scores else LEAD_BASE + 10
    })

    fit_single_config(
      config_row          = make_fit_config(model = "plsr"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = tibble::tibble(num_comp = num_comp),
      final_bayesian_iter = 1L,
      grid_size           = 2L,
      seed                = 42L
    )

  }

  it("keeps evaluate()'s count on a space gridded whole, as on a search", {

    result <- run_whole(5L, 5L, LEAD_BASE + 0.5 * LEAD_SE)

    expect_identical(status_of(result$slice), "success")
    expect_identical(search_of(result$slice)$start_grid_size, 12L)
    expect_identical(chosen_params(result$slice)$num_comp, 5)
    expect_false(search_of(result$slice)$retune_moved)

  })

  it("keeps evaluate()'s count clamped into fit()'s range when it lies outside it", {

    ## evaluate() chose 30 components; fit()'s 12 predictors cap the range
    result <- run_whole(30L, 12L, LEAD_BASE + 0.5 * LEAD_SE)

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$num_comp, 12)
    expect_false(search_of(result$slice)$retune_moved)

  })

  it("takes the best candidate, saying why, when evaluate()'s point was not scored on every fold (#101)", {

    result <- run_whole(5L, 5L, c(LEAD_BASE[1:2], NA))

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$num_comp, 3)
    expect_true(search_of(result$slice)$retune_moved)
    expect_identical(result$retune_gain, NA_real_)
    expect_true(paste0("evaluate()'s hyperparameters were not scored on every fold by rmse in fit()'s ",
                       "re-tune, so the re-tune's best candidate was taken.") %in% warnings_of(result$slice))

  })

  it("names the overflow when evaluate()'s point was left out for an infinite rmse on a fold", {

    result <- run_whole(5L, 5L, c(LEAD_BASE[1:2], Inf))

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$num_comp, 3)
    expect_true(search_of(result$slice)$retune_moved)
    expect_true(paste0("evaluate()'s hyperparameters were not scored on every fold by rmse in fit()'s ",
                       "re-tune (rmse is not finite on a fold where a back-transformed prediction overflowed), ",
                       "so the re-tune's best candidate was taken.") %in% warnings_of(result$slice))

  })

})


## =========================================================================
## A PLS member's warnings when one fit serves every count (#109)
## =========================================================================

describe("fit_single_config() - a PLS member's warnings when one fit serves every count (#109)", {

  ## Counts 1 to 12 gridded whole on folds of eight predictors (16
  ## wavenumbers past the raw step's edge trim): the re-tune's one fit a
  ## fold is at 12, capped at 8. The bound is widened past the data and the
  ## choice fixed, as in evaluate_single_config()'s tests.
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

    setup <- make_fit_setup(n = 60, n_wn = 16)

    suppressWarnings(fit_single_config(
      config_row          = make_fit_config(model = "plsr"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = 0L,
      grid_size           = 12L,
      seed                = 42L
    ))

  }

  it("leaves off the re-tune stage's cap when the chosen count fits every fold", {

    result <- run_capped(2L)

    expect_identical(status_of(result$slice), "success")
    expect_false(any(grepl("PLS fitted", warnings_of(result$slice), fixed = TRUE)))

  })

  it("says a fold could not hold the chosen count from its out-of-fold fits", {

    result <- run_capped(10L)
    lines  <- warnings_of(result$slice)[grepl("PLS fitted", warnings_of(result$slice), fixed = TRUE)]

    expect_identical(status_of(result$slice), "success")
    expect_true(any(grepl("PLS fitted 8 components, not the 10 asked for: .*3 of 3 folds", lines)))
    expect_false(any(grepl("the 12 asked for", lines, fixed = TRUE)))

  })

})


## =========================================================================
## The warnings of the chosen candidate (#109)
## =========================================================================
## The re-tune's grid is fixed, with mtry = 50 above the predictors: ranger
## warns for those candidates only. The choice is fixed at mtry = 2, and the
## recipe warns at every prep. `stages` stands in for the reading of tune's
## grid schedule when given. A cold start, so the choice is the best
## candidate's, which select_complete() gives, with no point of evaluate()'s
## to keep.

describe("fit_single_config() - the warnings of the chosen candidate (#109)", {

  run_fixed_grid <- function(stages = NULL) {

    setup <- fsc()$setup
    fixed <- tibble::tibble(mtry = c(50L, 2L, 50L, 3L), min_n = c(5L, 5L, 2L, 2L))

    if (!is.null(stages)) local_mocked_bindings(grid_model_stages = stages)

    warn_recipe <- function(config_row, train_data, role_map, ...) {
      recipes::recipe(SOC ~ ., data = train_data) |>
        recipes::update_role("sample_id", new_role = "id") |>
        recipes::step_BoxCox(recipes::all_predictors())
    }

    local_mocked_bindings(
      build_recipe         = warn_recipe,
      build_warmstart_grid = function(...) fixed,
      select_complete      = function(results, ...) {
        cm <- tune::collect_metrics(results)
        utils::head(cm[cm$mtry == 2L, c("mtry", "min_n", ".config")], 1)
      }
    )

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = 0L,
      grid_size           = 4L,
      seed                = 42L
    )

  }

  it("leaves out the warnings of candidates its re-tune did not choose, and keeps the recipe's", {

    result <- run_fixed_grid()

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$mtry, 2)
    expect_false(any(grepl("columns were requested", warnings_of(result$slice), fixed = TRUE)))
    expect_true(any(grepl("Non-positive values in selected variable", warnings_of(result$slice), fixed = TRUE)))

  })

  it("keeps every grid candidate's warnings, and says why, when tune's grid schedule has another shape", {

    result <- run_fixed_grid(stages = function(...) {
      stop("tune's grid schedule has no model_stage column", call. = FALSE)
    })

    expect_identical(status_of(result$slice), "success")
    expect_true(any(grepl("columns were requested", warnings_of(result$slice), fixed = TRUE)))
    expect_true(paste0("The warnings of every grid candidate are shown, not only the chosen one's: ",
                       "tune's grid schedule has no model_stage column.") %in% warnings_of(result$slice))

  })

})


## =========================================================================
## UQ and AD as units of their own (#145)
## =========================================================================
## A failure inside either costs the member only what it computes, is named
## in a skipped warning the member raises, and a tripwire inside stops the
## member. The test rows stand in for the calibration set.

describe("fit_single_config() - UQ and AD as units of their own (#145)", {

  run_addons <- function(setup = fsc()$setup, debug = FALSE, ...) {

    fit_single_config(
      config_row          = make_fit_config(),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = rsample::testing(setup$split_F),
      role_map            = setup$role_map,
      best_params_eval    = make_fit_best_params(mtry = 2L),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      allow_par           = FALSE,
      seed                = 42L,
      debug               = debug,
      ...
    )

  }

  skipped_lines <- function(result) {
    records <- attr(result, "unit_records")
    records$message[records$class %in% "horizons_warning_skipped"]
  }

  it("keeps the member without intervals when the quantile forest fails, and says why", {

    ## Only the quantile forest fails: the member's own rf runs on ranger too
    real_ranger <- ranger::ranger
    local_mocked_bindings(ranger = function(...) {
      if (isTRUE(list(...)$quantreg)) stop("forest failed")
      real_ranger(...)
    }, .package = "ranger")

    result <- run_addons(compute_uq = TRUE, min_calib_rows = 5L)

    expect_equal(status_of(result$slice), "success")
    expect_null(result$uq)
    expect_false(is.null(result$workflow))

    line <- skipped_lines(result)
    expect_length(line, 1L)
    expect_true(startsWith(line, "Prediction intervals (UQ) were not computed: Quantile forest failed: forest failed"))
    expect_true(any(startsWith(warnings_of(result$slice), "Prediction intervals (UQ) were not computed")))

  })

  it("keeps the member without an applicability domain when its data cannot support one, and says why", {

    ## The test rows, fewer than the default min_calib_rows, are the
    ## calibration set; the member is fitted as before
    result <- run_addons(compute_ad = TRUE)

    expect_equal(status_of(result$slice), "success")
    expect_null(result$ad)
    expect_true(startsWith(skipped_lines(result),
                           "The applicability domain (AD) was not computed: The calibration set has"))

  })

  it("stops the member at a tripwire inside UQ: the out-of-fold rows past the mold", {

    ## The mold read a row short, so the last out-of-fold .row indexes no
    ## training row
    real_mold <- mold_predictors
    local_mocked_bindings(mold_predictors = function(wf) real_mold(wf)[-1, , drop = FALSE])

    expect_error(run_addons(compute_uq = TRUE, min_calib_rows = 5L), "Out-of-fold rows",
                 class = "horizons_error_internal")

  })

  it("stops at an add-on's failure under debug, rather than skipping it", {

    local_mocked_bindings(fit_ad = function(...) stop("the domain broke"))

    err <- expect_error(run_addons(compute_ad = TRUE, debug = TRUE), "the domain broke", fixed = TRUE)

    ## The error itself, not one horizons wrapped it in
    expect_s3_class(err, "simpleError")
    expect_false(inherits(err, "horizons_error"))

  })

  it("keeps an add-on's own warning on the member's records and its row", {

    ## The domain is computed, and warns on the way
    real_fit_ad <- fit_ad
    local_mocked_bindings(fit_ad = function(...) {
      warning("the domain is thin")
      real_fit_ad(...)
    })

    result <- run_addons(compute_ad = TRUE, min_calib_rows = 5L, min_ad_rows = 5L)

    expect_equal(status_of(result$slice), "success")
    expect_false(is.null(result$ad))

    records <- attr(result, "unit_records")
    thin    <- records[records$message %in% "the domain is thin", , drop = FALSE]
    expect_equal(nrow(thin), 1L)
    expect_equal(thin$unit, "member")
    expect_equal(thin$type, "warning")
    expect_true(any(grepl("the domain is thin", warnings_of(result$slice), fixed = TRUE)))

  })

  it("a member at p > n carries no AD warning on its row", {

    ## 60 wavenumbers keep 52 predictors past the raw step's edge trim, more
    ## than the 45 training rows
    setup   <- make_fit_setup(n_wn = 60)
    result  <- run_addons(setup, compute_ad = TRUE, min_calib_rows = 5L, min_ad_rows = 5L)
    without <- run_addons(setup, min_calib_rows = 5L, min_ad_rows = 5L)

    expect_equal(status_of(result$slice), "success")
    expect_false(is.null(result$ad))
    expect_gt(length(result$ad$centroid), 45L)

    ## The domain adds nothing to the member's warnings or its records
    expect_identical(warnings_of(result$slice), warnings_of(without$slice))
    expect_identical(attr(result, "unit_records")$message,
                     attr(without, "unit_records")$message)

  })

})


## =========================================================================
## The stages' units
## =========================================================================

describe("fit_single_config() - the stages' units", {

  it("returns the same fit whatever the caller's RNG kind and state", {

    skip_unless_slow_tier()

    ## A daemon set with daemons(seed = ) is on L'Ecuyer-CMRG.
    ## Each stage is a unit of its own, so the caller's state shows nowhere,
    ## the warm-start grid stage included, whose forests would otherwise draw
    ## their seeds from the stream: its scores, read from tune's result for
    ## that stage (the first tune_grid() call), would differ between the two
    ## callers.
    setup     <- fsc()$setup
    real_grid <- tune::tune_grid

    run <- function() {

      grid_stage <- NULL
      local_mocked_bindings(tune_grid = function(...) {
        result <- real_grid(...)
        if (is.null(grid_stage)) grid_stage <<- result
        result
      }, .package = "tune")

      fit <- fit_single_config(
        config_row          = make_fit_config(),
        split_F             = setup$split_F,
        cv_resamples        = setup$folds,
        calib_data          = NULL,
        role_map            = setup$role_map,
        best_params_eval    = NULL,
        final_bayesian_iter = 1L,
        grid_size           = 2L,
        compute_uq          = FALSE,
        allow_par           = FALSE,
        seed                = 42L
      )

      list(fit = fit, grid = tune::collect_metrics(grid_stage))

    }

    mersenne <- withr::with_seed(1, run())
    lecuyer  <- withr::with_seed(99, .rng_kind = "L'Ecuyer-CMRG", run())

    expect_identical(lecuyer$grid, mersenne$grid)
    expect_identical(chosen_params(lecuyer$fit$slice), chosen_params(mersenne$fit$slice))
    expect_identical(lecuyer$fit$cv_predictions, mersenne$fit$cv_predictions)

  })

  it("fits the final model from its seed, however much of the stream the out-of-fold fits drew", {

    ## The forest draws its seed from the stream, which the out-of-fold fits
    ## draw from too, by an amount that depends on where they ran. Here they
    ## draw five numbers more than the shared fit's did, and the final model,
    ## read through its test metrics, is the shared fit's.
    shared        <- fsc()
    real_resample <- tune::fit_resamples
    drawn         <- 0L
    local_mocked_bindings(fit_resamples = function(...) {
      result <- real_resample(...)
      drawn  <<- length(stats::runif(5))
      result
    }, .package = "tune")

    result <- fit_single_config(
      config_row          = make_fit_config(),
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      calib_data          = NULL,
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    )

    expect_identical(drawn, 5L)
    expect_identical(status_of(result$slice), "success")
    expect_identical(test_rows_of(result$slice), test_rows_of(shared$result$slice))

  })

  it("starts each stage from its own seed, gives the final fit's engine that stage's seed, and its recipe the training part's selection seed", {

    shared         <- fsc()
    config         <- make_fit_config()
    real_grid      <- build_warmstart_grid
    real_check     <- check_cv_above_test
    real_recipe    <- build_recipe
    real_resamples <- tune::fit_resamples
    real_tune_grid <- tune::tune_grid
    at             <- list()

    ## The re-tune on, so its starting grid is drawn: one Bayesian iteration,
    ## the budget rule held off. The configuration's own recipe is the one
    ## built on untransformed rows (a fold's prep builds on transformed ones);
    ## the selection seed it is given is recorded, whether or not its
    ## selection draws
    local_mocked_bindings(
      BAYES_POINTS_PER_PARAM = 0L,
      build_warmstart_grid = function(...) {
        at$grid <<- get(".Random.seed", envir = globalenv())
        real_grid(...)
      },
      check_cv_above_test = function(...) {
        at$cv_above_test <<- get(".Random.seed", envir = globalenv())
        real_check(...)
      },
      build_recipe = function(..., transformed = FALSE, selection_seed = NULL) {
        if (!transformed) at$recipe_seed <<- c(at$recipe_seed, selection_seed)
        real_recipe(..., transformed = transformed, selection_seed = selection_seed)
      }
    )

    ## The engine seed the out-of-fold fits and the warm-start grid's search
    ## are given; the Bayesian stage calls tune_grid() again, so its first
    ## call is the grid's
    local_mocked_bindings(
      fit_resamples = function(object, ...) {
        at$oof_seed <<- rlang::eval_tidy(workflows::extract_spec_parsnip(object)$eng_args$seed)
        real_resamples(object, ...)
      },
      tune_grid = function(object, ...) {
        if (is.null(at$grid_seed)) {
          at$grid_seed <<- rlang::eval_tidy(workflows::extract_spec_parsnip(object)$eng_args$seed)
        }
        real_tune_grid(object, ...)
      },
      .package = "tune"
    )

    result <- withr::with_seed(5, fit_single_config(
      config_row          = config,
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      calib_data          = NULL,
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 1L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    ))

    entry <- function(name) {
      withr::with_seed(unit_seed(42L, c("fit", config$config_id, name)),
                       .rng_kind = "Mersenne-Twister", .rng_normal_kind = "Inversion",
                       .rng_sample_kind = "Rejection", get(".Random.seed", envir = globalenv()))
    }

    expect_identical(status_of(result$slice), "success")
    expect_identical(at$grid, entry("warmstart-grid"))
    expect_identical(at$cv_above_test, entry("cv_above_test"))
    expect_identical(at$oof_seed, unit_seed(42L, c("fit", config$config_id, "oof")))
    expect_identical(at$grid_seed, unit_seed(42L, c("fit", config$config_id, "warmstart-tune")))

    engine <- workflows::extract_spec_parsnip(result$workflow)$eng_args
    expect_identical(rlang::eval_tidy(engine$seed), unit_seed(42L, c("fit", config$config_id, "final-fit")))

    ## The configuration's recipe is built once, with the seed the training
    ## part's prep draws its selection under, so its final fit selects what
    ## that prep selected
    expect_identical(at$recipe_seed, selection_seed(42L, "fit", config, "training"))

  })

  it("preps each fold, and the bounds, from its own unit's seed, named by what is prepped", {

    ## rf bounds mtry, so the fold recipe of its trained selection is
    ## prepped on the whole training part too. Every recipe prep is recorded
    ## with the stream it starts from; each unit's must be among them.
    shared    <- fsc()
    real_prep <- recipes::prep
    starts    <- list()

    local_mocked_bindings(prep = function(x, ...) {
      starts[[length(starts) + 1L]] <<- get0(".Random.seed", envir = globalenv())
      real_prep(x, ...)
    }, .package = "recipes")

    result <- fit_single_config(
      config_row          = make_fit_config(feature_selection = "pca"),
      split_F             = shared$setup$split_F,
      cv_resamples        = shared$setup$folds,
      calib_data          = NULL,
      role_map            = shared$setup$role_map,
      best_params_eval    = make_fit_best_params(),
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    )

    pinned <- function(name) {
      withr::with_seed(unit_seed(42L, name), .rng_kind = "Mersenne-Twister",
                       .rng_normal_kind = "Inversion", .rng_sample_kind = "Rejection",
                       get(".Random.seed", envir = globalenv()))
    }
    started <- function(name) any(vapply(starts, identical, logical(1), pinned(name)))

    expect_identical(status_of(result$slice), "success")

    for (unit in c(shared$setup$folds$id, "training")) {
      expect_true(started(c("fit", "prep", "raw", "pca", unit)), label = unit)
    }

  })

})


## =========================================================================
## Out-of-fold predictions keep their samples
## =========================================================================

describe("fit_single_config() - out-of-fold predictions on prepped folds", {

  it("numbers .row by the rows the folds were cut from, each once, with each sample, its outcome, and UQ's features", {

    ## PCA, whose scores the folds place by position. The quantile forest
    ## is recorded as UQ trains it: each out-of-fold residual is paired with
    ## the features of the row .row names, which must be its own sample's.
    setup       <- make_fit_setup(n_wn = 30)
    train       <- setup$folds$splits[[1]]$data
    real_forest <- fit_quantile_forest
    features    <- NULL

    local_mocked_bindings(fit_quantile_forest = function(oof_features, ...) {
      features <<- oof_features
      real_forest(oof_features, ...)
    })

    result <- fit_single_config(
      config_row          = make_fit_config(model = "elastic_net", feature_selection = "pca"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = rsample::testing(setup$split_F),
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = TRUE,
      min_calib_rows      = 5L,
      seed                = 42L
    )

    cv <- result$cv_predictions

    expect_identical(status_of(result$slice), "success")
    expect_identical(sort(cv$.row), seq_len(nrow(train)))
    expect_identical(cv$sample_id, train$sample_id[cv$.row])
    expect_identical(cv$truth, train$SOC[cv$.row])

    own <- recipes::bake(workflows::extract_recipe(result$workflow, estimated = TRUE),
                         new_data = train[cv$.row, , drop = FALSE], recipes::all_predictors())
    expect_false(is.null(features))
    expect_equal(as.data.frame(features), as.data.frame(own), ignore_attr = TRUE)

  })

})



## =========================================================================
## A PLS config's component range (#216)
## =========================================================================

describe("fit_single_config() - a PLS config", {

  it("tunes num_comp up to the predictors and the smallest fold's rows less one, at most 30", {

    ## 60 wavenumbers keep 52 predictors past the raw step's edge trim; the
    ## 45 training rows make analysis sets of 29 to 31 rows, so the smallest
    ## set's rows less one bind, below 30. The re-tune is stopped once it has
    ## the parameter set.
    setup     <- make_fit_setup(n_wn = 60)
    param_set <- NULL
    local_mocked_bindings(tune_warmstart_bayes = function(..., param_set) {
      param_set <<- param_set
      stop("stopped after the parameter set")
    })

    fit_single_config(
      config_row          = make_fit_config(model = "plsr"),
      split_F             = setup$split_F,
      cv_resamples        = setup$folds,
      calib_data          = NULL,
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = 0L,
      grid_size           = 2L,
      compute_uq          = FALSE,
      allow_par           = FALSE,
      seed                = 42L
    )

    num_comp <- param_set$object[[which(param_set$name == "num_comp")]]
    expect_equal(c(num_comp$range$lower, num_comp$range$upper),
                 c(1, min_analysis_rows(setup$folds) - 1))
    expect_lt(min_analysis_rows(setup$folds) - 1, 30)

  })

})

describe("fit_single_config() - a selection step's warning comes from the final fit's recipe", {

  it("raises Boruta keeping every band once, read from the final fit", {

    skip_if_not_installed("Boruta")

    local_mocked_bindings(Boruta = mock_boruta_rejecting, .package = "Boruta")

    setup <- make_fit_setup(n_wn = 20)

    ## rf preps the recipe for its mtry bounds, and the final fit preps it
    ## again; neither's warning is taken, only the record the reader reads
    for (model in c("rf", "elastic_net")) {

      result <- fit_single_config(
        config_row          = make_fit_config(model = model, feature_selection = "boruta"),
        split_F             = setup$split_F,
        cv_resamples        = setup$folds,
        role_map            = setup$role_map,
        best_params_eval    = NULL,
        final_bayesian_iter = 0L,
        grid_size           = 2L,
        seed                = 42L
      )

      rec <- attr(result, "unit_records")
      hit <- rec[rec$type == "warning" & rec$class == "horizons_warning_substitution", , drop = FALSE]

      expect_identical(status_of(result$slice), "success", label = model)
      expect_identical(nrow(hit), 1L, label = model)
      expect_identical(hit$step, "selection_record", label = model)

    }

  })

})

describe("fit_single_config() - a failed Boruta run (#75)", {

  it("fails the member with the step's class and words, rather than Boruta's error's", {

    skip_if_not_installed("Boruta")

    setup <- make_fit_setup(n_wn = 20)

    local_mocked_bindings(Boruta = function(...) stop("Boruta could not run"), .package = "Boruta")

    ## rf fails where the recipe is prepped for its mtry bounds; elastic_net
    ## has no mtry and fails inside the re-tune
    for (model in c("rf", "elastic_net")) {

      result <- fit_single_config(
        config_row          = make_fit_config(model = model, feature_selection = "boruta"),
        split_F             = setup$split_F,
        cv_resamples        = setup$folds,
        role_map            = setup$role_map,
        best_params_eval    = NULL,
        final_bayesian_iter = 0L,
        grid_size           = 2L,
        seed                = 42L
      )

      expect_identical(status_of(result$slice), "failed", label = model)
      expect_identical(error_note(result$slice)$class, "horizons_error_boruta", label = model)
      expect_match(error_of(result$slice), "Boruta feature selection failed: Boruta could not run",
                   fixed = TRUE, label = model)

    }

  })

})
