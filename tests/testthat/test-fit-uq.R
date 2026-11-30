## ---------------------------------------------------------------------------
## Tests: fit-uq.R
## ---------------------------------------------------------------------------
## TDD: Tests for fit_uq() (CQR-style uncertainty quantification) and
## compute_c_alpha() (conformal finite-sample correction).


## =========================================================================
## compute_c_alpha() — pure math, no data dependencies
## =========================================================================

describe("compute_c_alpha() - basic contract", {

  ## Simple known scores
  scores <- seq(0, 1, length.out = 100)

  it("increases with higher coverage level", {

    c90 <- compute_c_alpha(scores, level = 0.90)
    c95 <- compute_c_alpha(scores, level = 0.95)
    expect_true(c95 > c90)

  })

  ## A level outside (0, 1) is refused at predict()'s door, where the stored
  ## level_default is checked (test-class-core.R); fit_uq() passes a constant.
  ## So are too few finite scores: fit_uq() keeps a bundle only with enough
  ## (below), and the validator refuses a saved one with fewer.

})


describe("compute_c_alpha() - finite-sample correction", {

  it("uses ceiling((1-alpha)*(n+1))/n formula", {

    ## For n = 100, level = 0.90:
    ##   alpha = 0.1
    ##   q_prob = min(1, ceiling(0.9 * 101) / 100) = min(1, ceiling(90.9) / 100)
    ##         = min(1, 91/100) = 0.91
    scores <- seq(0, 1, length.out = 100)
    result <- compute_c_alpha(scores, level = 0.90)

    ## Manual calculation
    expected <- stats::quantile(scores, probs = 0.91, type = 7, names = FALSE)
    expect_equal(result, expected)

  })

  it("caps q_prob at 1 for very small calibration sets", {

    ## For n = 5, level = 0.95:
    ##   q_prob = min(1, ceiling(0.95 * 6) / 5) = min(1, ceiling(5.7) / 5)
    ##         = min(1, 6/5) = min(1, 1.2) = 1.0
    scores <- c(0.1, 0.2, 0.3, 0.4, 0.5)
    result <- compute_c_alpha(scores, level = 0.95)

    expected <- stats::quantile(scores, probs = 1.0, type = 7, names = FALSE)
    expect_equal(result, expected)

  })

  it("reads only the finite scores, in the quantile and in n", {

    ## The fit validator admits a saved bundle whose scores hold non-finite
    ## values beside enough finite ones, and predict() hands them over as
    ## they are. Counted, an Inf would move the order statistic; an NA would
    ## stop quantile().
    ##
    ## By hand: 30 finite scores evenly spaced on [0, 1] at level 0.90 give
    ## k = ceiling(0.9 * 31) = 28, and the quantile at 28/30 of an evenly
    ## spaced grid on [0, 1] is 28/30 itself, 14/15. Counting the three
    ## non-finite values (n = 33) would give k = 31 and a different value.
    scores <- seq(0, 1, length.out = 30)

    expect_equal(compute_c_alpha(scores, level = 0.90), 14 / 15)
    expect_equal(compute_c_alpha(c(scores, NA, NaN, Inf), level = 0.90), 14 / 15)

  })

})


## =========================================================================
## fit_uq() — needs a fitted workflow + OOF predictions + calib data
## =========================================================================

## Helper: create a minimal setup for UQ testing.
## We need: (1) a fitted workflow, (2) OOF predictions in the right shape,
## (3) calibration data, (4) role_map.
## `edit_recipe` takes the built recipe and returns the one to fit, for tests
## that need a step build_recipe() never adds.
make_uq_setup <- function(n_train = 60, n_calib = 40, n_wn = 10, seed = 42,
                          edit_recipe = identity) {

  set.seed(seed)

  wn_names <- paste0("wn_", seq(4000, by = -2, length.out = n_wn))
  outcome  <- "SOC"

  ## --- Training data ---
  spec_mat_train <- matrix(rnorm(n_train * n_wn), nrow = n_train)
  colnames(spec_mat_train) <- wn_names

  train_data <- tibble::as_tibble(spec_mat_train)
  train_data$sample_id <- paste0("T", sprintf("%03d", seq_len(n_train)))
  train_data[[outcome]] <- 2 + rowMeans(spec_mat_train[, 1:3]) * 0.5 +
    rnorm(n_train, sd = 0.5)

  ## --- Calibration data ---
  spec_mat_calib <- matrix(rnorm(n_calib * n_wn), nrow = n_calib)
  colnames(spec_mat_calib) <- wn_names

  calib_data <- tibble::as_tibble(spec_mat_calib)
  calib_data$sample_id <- paste0("C", sprintf("%03d", seq_len(n_calib)))
  calib_data[[outcome]] <- 2 + rowMeans(spec_mat_calib[, 1:3]) * 0.5 +
    rnorm(n_calib, sd = 0.5)

  ## --- Role map ---
  role_map <- tibble::tibble(
    variable = c("sample_id", wn_names, outcome),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## --- Build and fit a simple workflow ---
  config <- tibble::tibble(
    config_id = "uq_test", model = "rf", transformation = "none",
    preprocessing = "raw", feature_selection = "none"
  )

  recipe <- edit_recipe(build_recipe(config, train_data, role_map))
  spec   <- parsnip::rand_forest(mtry = 5L, trees = 50L, min_n = 5L) %>%
    parsnip::set_engine("ranger") %>%
    parsnip::set_mode("regression")

  wf <- workflows::workflow() %>%
    workflows::add_recipe(recipe) %>%
    workflows::add_model(spec)

  fitted_wf <- workflows::fit(wf, data = train_data)

  ## --- Fake OOF predictions (mimicking fit_single_config output) ---
  ## In real use, these come from fit_resamples. For testing, we generate
  ## plausible predictions.
  set.seed(seed + 1)
  oof_preds_raw <- stats::predict(fitted_wf, new_data = train_data)$.pred
  oof_noise     <- rnorm(n_train, sd = 0.3)

  oof_predictions <- tibble::tibble(
    .row        = seq_len(n_train),
    .fold       = rep(paste0("Fold", 1:3), length.out = n_train),
    config_id   = "uq_test",
    .pred       = oof_preds_raw + oof_noise,
    .pred_trans  = oof_preds_raw + oof_noise,
    truth       = train_data[[outcome]]
  )

  list(
    fitted_wf       = fitted_wf,
    oof_predictions = oof_predictions,
    calib_data      = calib_data,
    train_data      = train_data,
    role_map        = role_map,
    outcome_col     = outcome
  )

}


describe("fit_uq() - return contract", {

  setup <- make_uq_setup()

  result <- fit_uq(
    fitted_workflow = setup$fitted_wf,
    oof_predictions = setup$oof_predictions,
    calib_data      = setup$calib_data,
    role_map        = setup$role_map,
    transformation  = "none",
    level_default   = 0.90
  )

  it("is a list with every expected field, each of the right kind", {

    expect_true(is.list(result))

    expected_fields <- c(
      "quantile_model", "scores", "n_calib", "level_default",
      "oof_coverage", "mean_width"
    )
    expect_true(all(expected_fields %in% names(result)))

    ## The trained recipe is the workflow's; the bundle keeps no copy
    expect_false("prepped_recipe" %in% names(result))

    expect_s3_class(result$quantile_model, "ranger")

    expect_true(is.numeric(result$scores))
    expect_true(length(result$scores) > 0)
    expect_equal(result$n_calib, length(result$scores))

    expect_equal(result$level_default, 0.90)

    expect_true(result$oof_coverage >= 0)
    expect_true(result$oof_coverage <= 1)

    expect_true(result$mean_width > 0)

  })

  it("scores are signed and finite (true CQR convention)", {

    ## Signed nonconformity scores (Romano et al. 2019): may be negative
    ## where the predicted quantile band already brackets the residual.
    ## They must be finite (NA scores are dropped upstream). Most calibration
    ## residuals at this fixture fall inside the band, so some scores are
    ## negative; scores taken as absolute values would have none.
    expect_true(all(is.finite(result$scores)))
    expect_true(any(result$scores < 0))

  })

  it("oof_coverage and mean_width describe the out-of-fold bands, recomputed from the bundle", {

    ## At the fixture's own calibration set the bands cover every out-of-fold
    ## truth, and a coverage of 1 cannot tell the two-sided check from one
    ## that accepts a truth inside either bound. Calibration truths close to
    ## the point predictions give negative scores, so c_alpha narrows the
    ## bands until some truths fall outside them.
    calib <- setup$calib_data
    calib[[setup$outcome_col]] <- withr::with_seed(1, {
      stats::predict(setup$fitted_wf, new_data = calib)$.pred +
        stats::rnorm(nrow(calib), sd = 0.1)
    })

    narrow <- fit_uq(
      fitted_workflow = setup$fitted_wf,
      oof_predictions = setup$oof_predictions,
      calib_data      = calib,
      role_map        = setup$role_map,
      transformation  = "none",
      level_default   = 0.90
    )

    oof      <- setup$oof_predictions
    features <- workflows::extract_mold(setup$fitted_wf)$predictors[oof$.row, , drop = FALSE]
    alpha    <- 1 - 0.90
    q        <- stats::predict(narrow$quantile_model, data = as.data.frame(features),
                               type = "quantiles",
                               quantiles = c(alpha / 2, 1 - alpha / 2))$predictions

    ## The conformal quantile by hand, as an order statistic: with n scores
    ## sorted, k = ceiling((1 - alpha) * (n + 1)), and the k-th smallest plus
    ## 1 - k / n of the step to the next (the k-th itself when k = n)
    sorted   <- sort(narrow$scores)
    n        <- length(sorted)
    k        <- ceiling((1 - alpha) * (n + 1))
    expect_lt(k, n)
    c_alpha  <- sorted[k] + (1 - k / n) * (sorted[k + 1] - sorted[k])
    lower    <- oof$.pred + q[, 1] - c_alpha
    upper    <- oof$.pred + q[, 2] + c_alpha
    covered  <- oof$truth >= lower & oof$truth <= upper

    expect_true(any(covered))
    expect_true(any(!covered))

    expect_equal(narrow$oof_coverage, mean(covered))
    expect_equal(narrow$mean_width, mean(upper - lower))

  })

})


describe("fit_uq() - conformal scores properties", {

  setup <- make_uq_setup()

  result <- fit_uq(
    fitted_workflow = setup$fitted_wf,
    oof_predictions = setup$oof_predictions,
    calib_data      = setup$calib_data,
    role_map        = setup$role_map,
    transformation  = "none",
    level_default   = 0.90
  )

  it("scores are computed on calibration data (not training)", {

    expect_equal(result$n_calib, nrow(setup$calib_data))

  })

  it("scores are the signed CQR scores of the calibration residuals, taken after the clamp to the outcome range", {

    ## The intervals are served around clamped point predictions, so the
    ## clamp must reach the calibration residuals too. An upper bound at the
    ## median calibration prediction binds on half the set. The scores are
    ## recomputed from the bundle's own quantile model on the baked
    ## calibration features.
    preds <- stats::predict(setup$fitted_wf, new_data = setup$calib_data)$.pred
    cap   <- stats::median(preds)

    expect_true(any(preds > cap))

    clamped <- fit_uq(
      fitted_workflow = setup$fitted_wf,
      oof_predictions = setup$oof_predictions,
      calib_data      = setup$calib_data,
      role_map        = setup$role_map,
      transformation  = "none",
      level_default   = 0.90,
      outcome_range   = c(0, cap)
    )

    features <- recipes::bake(workflows::extract_recipe(setup$fitted_wf, estimated = TRUE),
                              new_data = setup$calib_data, recipes::all_predictors())
    alpha    <- 1 - 0.90
    q        <- stats::predict(clamped$quantile_model, data = as.data.frame(features),
                               type = "quantiles",
                               quantiles = c(alpha / 2, 1 - alpha / 2))$predictions
    r        <- setup$calib_data[[setup$outcome_col]] - pmin(preds, cap)

    expect_equal(clamped$scores, pmax(q[, 1] - r, r - q[, 2]))

  })

  it("scores leave out calibration rows with no outcome, in n_calib and in the minimum", {

    ## Of the 40 rows, ten missing outcomes leave exactly N_CALIB_MIN to
    ## score, which is enough; eleven leave one fewer, which is not.
    fit_missing <- function(n_missing) {
      calib <- setup$calib_data
      calib[[setup$outcome_col]][seq_len(n_missing)] <- NA_real_
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = setup$oof_predictions,
        calib_data      = calib,
        role_map        = setup$role_map
      )
    }

    n_missing <- nrow(setup$calib_data) - N_CALIB_MIN

    expect_gt(n_missing, 0L)

    at_min <- fit_missing(n_missing)

    expect_false(is.null(at_min))
    expect_equal(at_min$n_calib, N_CALIB_MIN)
    expect_length(at_min$scores, N_CALIB_MIN)
    expect_false(anyNA(at_min$scores))

    expect_error(fit_missing(n_missing + 1L),
                 "29 of the 40 calibration rows have a finite score, fewer than the 30",
                 fixed = TRUE, class = "horizons_error_run")

  })

  it("counts only finite scores, so an infinite outcome is left out too", {

    calib <- setup$calib_data
    calib[[setup$outcome_col]][seq_len(nrow(calib) - N_CALIB_MIN)] <- NA_real_
    calib[[setup$outcome_col]][nrow(calib)] <- Inf

    expect_error(
      fit_uq(fitted_workflow = setup$fitted_wf, oof_predictions = setup$oof_predictions,
             calib_data = calib, role_map = setup$role_map),
      "29 of the 40 calibration rows have a finite score", fixed = TRUE,
      class = "horizons_error_run"
    )

  })

})


describe("fit_uq() - too few calibration points", {

  ## Create setup with only 10 calibration points (below N_CALIB_MIN = 30)
  setup <- make_uq_setup(n_calib = 10)

  it("fails, saying why, when the calibration set is too small", {

    expect_error(
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = setup$oof_predictions,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map,
        transformation  = "none",
        level_default   = 0.90
      ),
      "The calibration set has 10 rows, fewer than `min_calib_rows` (30).", fixed = TRUE,
      class = "horizons_error_run"
    )

  })

  it("takes its minimum from min_calib_rows", {

    ## 10 rows: refused at the default 30, used at a minimum of 8
    args <- list(fitted_workflow = setup$fitted_wf, oof_predictions = setup$oof_predictions,
                 calib_data = setup$calib_data, role_map = setup$role_map,
                 transformation = "none", level_default = 0.90)

    expect_error(do.call(fit_uq, args), class = "horizons_error_run")
    expect_false(is.null(do.call(fit_uq, c(args, min_calib_rows = 8L))))

  })

  it("refuses fewer scores than its level's order statistic needs, whatever the minimum", {

    ## 8 rows: the 90% correction would need the 9th smallest of 8 scores
    fit_small <- function(n_calib) {
      small <- make_uq_setup(n_calib = n_calib)
      fit_uq(fitted_workflow = small$fitted_wf, oof_predictions = small$oof_predictions,
             calib_data = small$calib_data, role_map = small$role_map,
             transformation = "none", level_default = 0.90, min_calib_rows = 2L)
    }

    expect_error(fit_small(8), "8 of the 8 calibration rows have a finite score, fewer than the 9",
                 fixed = TRUE, class = "horizons_error_run")
    expect_equal(fit_small(9)$n_calib, 9L)

  })

})


describe("fit_uq() - a model on a single predictor", {

  it("trains its quantile forest and scores its calibration set when the recipe leaves one predictor", {

    ## A selection step can keep a single column. The out-of-fold features
    ## taken from the mold must stay a one-column frame for the forest. At
    ## 10 wavenumbers the raw step leaves spec1 and spec2.
    setup <- suppressWarnings(make_uq_setup(edit_recipe = function(rec) {
      recipes::step_rm(rec, spec2)
    }))

    expect_identical(names(workflows::extract_mold(setup$fitted_wf)$predictors), "spec1")

    result <- fit_uq(
      fitted_workflow = setup$fitted_wf,
      oof_predictions = setup$oof_predictions,
      calib_data      = setup$calib_data,
      role_map        = setup$role_map
    )

    expect_s3_class(result$quantile_model, "ranger")
    expect_identical(result$quantile_model$forest$independent.variable.names, "spec1")
    expect_equal(result$n_calib, nrow(setup$calib_data))
    expect_true(is.finite(result$mean_width))

  })

})


describe("fit_uq() - prepped recipe can bake new data", {

  setup <- make_uq_setup()

  result <- fit_uq(
    fitted_workflow = setup$fitted_wf,
    oof_predictions = setup$oof_predictions,
    calib_data      = setup$calib_data,
    role_map        = setup$role_map,
    transformation  = "none",
    level_default   = 0.90
  )

  it("trains its forest on the predictors the workflow's own recipe bakes", {

    ## predict() serves the intervals from the rows it baked through the
    ## member's workflow, so the forest's features must be those
    baked <- recipes::bake(workflows::extract_recipe(setup$fitted_wf, estimated = TRUE),
                           new_data = setup$calib_data,
                           recipes::all_predictors())
    expect_true(nrow(baked) == nrow(setup$calib_data))
    expect_identical(result$quantile_model$forest$independent.variable.names, names(baked))

    ## Should NOT contain outcome or id columns
    expect_false(setup$outcome_col %in% names(baked))
    expect_false("sample_id" %in% names(baked))

  })

})


## =========================================================================
## A prediction step that fails
## =========================================================================
## Each failing step is caught: a calibration prediction that fails returns
## NULL (the config degrades to no UQ), and an out-of-fold one leaves the
## diagnostics NA. The quantile predictions go through ranger's predict()
## method, which the point model also calls, so the mock below fails only
## the quantile prediction on the rows it is given.

quantile_prediction_failing_on <- function(n_rows) {

  real_predict <- getS3method("predict", "ranger")

  function(object, data, ...) {

    if (identical(list(...)$type, "quantiles") && nrow(data) == n_rows) {
      stop("quantile prediction failed")
    }

    real_predict(object, data, ...)

  }

}

describe("fit_uq() - a prediction step that fails", {

  ## suppressWarnings() around the setup only, as in the row-alignment block
  setup <- suppressWarnings(make_uq_setup())

  ## Run as fit_single_config() runs it: a unit of its own
  run_uq <- function(debug = FALSE) {
    run_unit(fit_uq(
      fitted_workflow = setup$fitted_wf,
      oof_predictions = setup$oof_predictions,
      calib_data      = setup$calib_data,
      role_map        = setup$role_map,
      debug           = debug
    ), unit = "uq", id = "cfg_001", debug = debug)
  }

  it("fails at the step the calibration prediction failed in, for its unit to record", {

    ## Each call mocks one method for its own duration
    fail_with <- function(class, method) {
      local_mocked_s3_method("predict", class, method)
      run_uq()
    }

    ## The point prediction on the calibration set
    point <- fail_with("workflow", function(object, new_data, ...) stop("point prediction failed"))

    expect_true(point$failed)
    expect_identical(point$records$step, "uq_calibration_predict")
    expect_true(startsWith(unit_failure_message(point$records, NULL),
                           "Calibration prediction failed: point prediction failed"))

    ## The quantile prediction on the calibration set
    quantiles <- fail_with("ranger", quantile_prediction_failing_on(nrow(setup$calib_data)))

    expect_true(quantiles$failed)
    expect_identical(quantiles$records$step, "uq_calibration_quantiles")
    expect_true(startsWith(unit_failure_message(quantiles$records, NULL),
                           "Calibration quantiles failed: quantile prediction failed"))

    ## The back-transformation of the calibration predictions
    back <- with_mocked_bindings(
      run_uq(),
      back_transform_predictions = function(...) stop("back-transformation failed")
    )

    expect_true(back$failed)
    expect_identical(back$records$step, "uq_back_transform")
    expect_true(startsWith(unit_failure_message(back$records, NULL),
                           "Calibration back-transformation failed: back-transformation failed"))

  })

  it("keeps the bundle, with NA diagnostics and a note saying why, when the out-of-fold quantile prediction fails", {

    local_mocked_s3_method(
      "predict", "ranger",
      quantile_prediction_failing_on(nrow(setup$oof_predictions))
    )

    out    <- run_uq()
    result <- out$value

    expect_false(out$failed)
    expect_equal(result$n_calib, nrow(setup$calib_data))
    expect_identical(result$oof_coverage, NA_real_)
    expect_identical(result$mean_width, NA_real_)

    note <- out$records[out$records$type == "note", , drop = FALSE]
    expect_true(startsWith(note$message, paste(
      "The in-sample interval diagnostics (oof_coverage, mean_width) were not computed:",
      "quantile prediction failed"
    )))

    ## Under debug the failure stops the unit instead
    expect_error(run_uq(debug = TRUE), "quantile prediction failed", fixed = TRUE)

  })

  it("lets a tripwire inside the diagnostics through, whatever its parent", {

    ## A parent from another package is the case a declined handler would
    ## be offered again, and contain
    real_predict <- getS3method("predict", "ranger")
    local_mocked_s3_method("predict", "ranger", function(object, data, ...) {
      if (nrow(data) == nrow(setup$oof_predictions)) {
        abort_horizons("Rows misaligned.", kind = "internal",
                       parent = simpleError("the upstream cause"))
      }
      real_predict(object, data, ...)
    })

    expect_error(run_uq(), "Rows misaligned.", fixed = TRUE, class = "horizons_error_internal")

  })

})


## =========================================================================
## The quantile forest's seed
## =========================================================================
## ranger's `seed` fixes the trees, but quantreg draws the node values it
## stores from R's stream, so fit() grows the forest in the member's `forest`
## stage (with_unit_seed()), with that stage's seed given to ranger as well.

describe("fit_quantile_forest() - the seed", {

  setup     <- suppressWarnings(make_uq_setup())
  features  <- mold_predictors(setup$fitted_wf)
  residuals <- setup$oof_predictions$truth - setup$oof_predictions$.pred
  stage     <- c("fit", "uq_test", "forest")

  grow <- function(root) {
    with_unit_seed(root, stage, fit_quantile_forest(features, residuals, seed = unit_seed(root, stage)))
  }

  run_uq <- function() {
    with_unit_seed(7L, stage, suppressWarnings(fit_uq(
      fitted_workflow = setup$fitted_wf,
      oof_predictions = setup$oof_predictions,
      calib_data      = setup$calib_data,
      role_map        = setup$role_map,
      seed            = unit_seed(7L, stage)
    )))
  }

  it("gives the same forest in the same stage, whatever the caller's stream", {

    a <- withr::with_seed(1, grow(7L))
    b <- withr::with_seed(2, grow(7L))
    c <- withr::with_seed(3, .rng_kind = "L'Ecuyer-CMRG", grow(7L))
    d <- withr::with_seed(1, grow(8L))

    expect_identical(b$random.node.values, a$random.node.values)
    expect_identical(c$random.node.values, a$random.node.values)
    expect_identical(b$forest$split.values, a$forest$split.values)
    expect_identical(c$forest$split.values, a$forest$split.values)
    expect_false(identical(d$random.node.values, a$random.node.values))

    ## So the calibration scores fit_uq() stores depend on the stage alone
    expect_identical(withr::with_seed(2, run_uq())$scores,
                     withr::with_seed(1, run_uq())$scores)

  })

  it("draws its node values from the stream, which the stage seeds", {

    ## The same ranger seed under two streams: the trees agree, the stored
    ## node values do not, so the stage's seed is what fixes them
    a <- withr::with_seed(1, fit_quantile_forest(features, residuals, seed = 7L))
    b <- withr::with_seed(2, fit_quantile_forest(features, residuals, seed = 7L))

    expect_identical(b$forest$split.values, a$forest$split.values)
    expect_false(identical(b$random.node.values, a$random.node.values))

  })

})


## =========================================================================
## The quantile forest's settings: its size, and threads pinned at the call
## site (M6, 2026-09-15)
## =========================================================================

describe("uq_min_node_size()", {

  it("keeps ranger's default up to 1,250 rows and grows with the rows past it", {

    expect_identical(uq_min_node_size(1L), 5L)
    expect_identical(uq_min_node_size(1250L), 5L)
    expect_identical(uq_min_node_size(1251L), 6L)
    expect_identical(uq_min_node_size(6616L), 27L)

  })

})

describe("fit_uq() - the quantile forest's settings", {

  it("grows the forest the rule sizes", {

    withr::local_seed(3)
    x <- data.frame(a = stats::rnorm(1300), b = stats::rnorm(1300), c = stats::rnorm(1300))

    forest <- fit_quantile_forest(x, stats::rnorm(1300), seed = 1L)

    expect_equal(forest$min.node.size, 6)
    expect_equal(forest$num.trees, UQ_QUANTILE_TREES)

  })

  it("calls ranger with the settings, and num.threads = 1", {

    setup    <- make_uq_setup()
    captured <- NULL

    ## Capture ranger's arguments without fitting: the mocked error is the
    ## forest step's failure, which fit_uq() raises for its unit to record
    expect_error(testthat::with_mocked_bindings(
      ranger = function(...) { captured <<- list(...); stop("captured") },
      suppressWarnings(fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = setup$oof_predictions,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map,
        transformation  = "none",
        level_default   = 0.90
      )),
      .package = "ranger"
    ), "captured", fixed = TRUE)

    expect_false(is.null(captured))
    expect_identical(captured$num.threads, 1L)
    expect_identical(captured$num.trees, UQ_QUANTILE_TREES)
    expect_identical(captured$min.node.size, uq_min_node_size(nrow(setup$oof_predictions)))

  })

})


## =========================================================================
## Row alignment before positional pairing (#140)
## =========================================================================
## The OOF features are indexed by .row into the mold, and the calibration
## predictions, features and truth are paired by position. A recipe step that
## dropped rows would misalign them; the length mismatch recycled with at most
## a base R warning and produced a bundle with wrong scores.

describe("fit_uq() - row alignment", {

  ## suppressWarnings() around the setup only: the fixture's forest asks for
  ## more mtry than the recipe leaves predictors, and ranger says so.

  it("aborts when an out-of-fold .row is past the rows the model was fit on, below 1 or NA", {

    setup <- suppressWarnings(make_uq_setup())
    oof   <- setup$oof_predictions
    oof$.row[1] <- nrow(setup$train_data) + 1L

    expect_error(
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = oof,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map
      ),
      "Out-of-fold rows do not line up with the rows the model was fit on.",
      fixed = TRUE, class = "horizons_error_internal"
    )

    ## A zero or NA .row indexes no row of the mold, so the forest's features
    ## would come out a row short of its residuals or blank
    fit_with_row <- function(row) {
      oof <- setup$oof_predictions
      oof$.row[1] <- row
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = oof,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map
      )
    }

    expect_error(fit_with_row(0L), "Out-of-fold rows",
                 class = "horizons_error_internal")
    expect_error(fit_with_row(NA_integer_), "Out-of-fold rows",
                 class = "horizons_error_internal")

  })

  it("aborts when the recipe drops a calibration row at bake", {

    ## The filter keeps every training row (ids "T...") and drops one
    ## calibration row, from predict() and bake() alike.
    setup <- suppressWarnings(make_uq_setup(edit_recipe = function(rec) {
      recipes::step_filter(rec, sample_id != "C001", skip = FALSE)
    }))

    expect_error(
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = setup$oof_predictions,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map
      ),
      "Calibration predictions", class = "horizons_error_internal"
    )

  })

  it("aborts when the calibration features are baked a row short", {

    ## Predictions served whole, so only the feature bake is short.
    setup     <- suppressWarnings(make_uq_setup())
    real_bake <- recipes::bake

    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      tibble::tibble(.pred = rep(2, nrow(new_data)))
    })

    local_mocked_bindings(
      bake = function(object, new_data, ...) {
        real_bake(object, new_data = new_data[-1, ], ...)
      },
      .package = "recipes"
    )

    expect_error(
      fit_uq(
        fitted_workflow = setup$fitted_wf,
        oof_predictions = setup$oof_predictions,
        calib_data      = setup$calib_data,
        role_map        = setup$role_map
      ),
      "Calibration features baked through the recipe",
      class = "horizons_error_internal"
    )

  })

})
