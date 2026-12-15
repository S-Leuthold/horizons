## ---------------------------------------------------------------------------
## Tests: fit()
## ---------------------------------------------------------------------------
## Integration tests for the fit() pipeline verb. These exercise the full
## pipeline: horizons_data → configure → validate → evaluate → fit.


## Expected columns in models$results
EXPECTED_FIT_RESULT_COLS <- c(
  "config_id", "status", "cv_above_test", "cv_above_test_reason",
  "rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae",
  "cv_rmse_mean", "cv_rmse_se", "cv_rpd_mean", "cv_rpd_se",
  "best_params", "error_message", "runtime_secs"
)

## Expected columns in cv_predictions
EXPECTED_FIT_CV_PRED_COLS <- c(
  ".row", "sample_id", ".fold", "config_id", ".pred", ".pred_trans", "truth"
)


## ---------------------------------------------------------------------------
## Shared fixtures, built on first use (helper-memo.R)
## ---------------------------------------------------------------------------
## Read-only: a test that needs a changed object changes its own copy.

## make_fit_object() at its defaults: 60 rows, two configs, evaluated
mfo <- function() memo_fixture("mfo", make_fit_object)

## The two-member fit. Its re-tune runs two Bayesian iterations after the
## warm-start grid, so fit() runs tune_warmstart_bayes()'s Bayesian stage end
## to end here; the budget rule, which would raise them to 18 for rf and 28
## for cubist, is held off for the build, since these tests need the stage,
## not its length. At n = 60 the calibration set is under N_CALIB_MIN, so UQ
## and AD would be off whatever the flags said.
build_fit60 <- function() {

  local_mocked_bindings(BAYES_POINTS_PER_PARAM = 0L)

  obj <- make_fit_object(n = 60, n_configs = 2)
  obj$config$tuning$final_bayesian_iter <- 2L

  result <- suppressWarnings(
    fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
  )

  list(obj = obj, fit = result)

}

fit60 <- function() memo_fixture("fit60", build_fit60)

## One member at n = 250 with UQ on: the calibration split clears N_CALIB_MIN
## (calib = 0.2 * 0.8 * n = 40), so UQ actually runs.
build_fit250_uq <- function() {

  obj <- make_fit_object(n = 250, n_configs = 1, seed = 42)
  obj$config$tuning$final_bayesian_iter <- 0L

  result <- suppressWarnings(
    fit(obj, n_best = 1L, compute_uq = TRUE, compute_ad = FALSE, seed = 42L)
  )

  list(obj = obj, fit = result)

}

fit250_uq <- function() memo_fixture("fit250_uq", build_fit250_uq)


## =========================================================================
## Preflight validation
## =========================================================================

describe("fit() - preflight validation", {

  it("aborts on non-horizons_eval input", {

    expect_error(
      fit(list(a = 1)),
      "needs a <horizons_eval> from `evaluate()`", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  it("aborts when no successful configs in evaluation", {

    ## Every configuration failed, as the tables of an evaluate() that
    ## stopped in its all-failed abort hold them
    obj     <- mfo()
    ids     <- obj$evaluation$results$config_id
    outcome <- obj$evaluation$results$outcome[1]

    obj$evaluation[RESULTS_TABLES] <- bind_slices(lapply(ids, failed_slice, outcome = outcome,
                                                            message = "Grid search failed: mocked",
                                                            slot = "evaluation"), "evaluation")

    expect_error(
      fit(obj),
      "No configuration in the evaluation can be fitted", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  it("aborts when the evaluation record has no results", {

    ## The key is present, but the table is NULL or has no rows: the eval
    ## validator at fit()'s door refuses both.
    obj <- mfo()

    no_results <- obj
    no_results$evaluation["results"] <- list(NULL)

    err <- expect_error(fit(no_results), class = "horizons_error_validation")
    expect_true(any(grepl("results must be a data frame", err$findings, fixed = TRUE)))

    no_rows <- obj
    no_rows$evaluation$results <- no_rows$evaluation$results[0, ]

    err <- expect_error(fit(no_rows), class = "horizons_error_validation")
    expect_true(any(grepl("results has no rows", err$findings, fixed = TRUE)))

  })

  it("refuses a predictor axis whose names are not wavenumbers at its door, before anything is drawn (#121)", {

    ## Names the validator cannot read as wavenumbers, so it cannot check
    ## their order either: refused as an invalid object
    obj <- mfo()
    wn  <- obj$data$role_map$variable[obj$data$role_map$role == "predictor"]
    new <- paste0("wn_X", c(3990, 4000, rev(seq(3900, by = 2, length.out = length(wn) - 2))))

    names(obj$data$analysis)[match(wn, names(obj$data$analysis))] <- new
    obj$data$role_map$variable[match(wn, obj$data$role_map$variable)] <- new

    local_mocked_bindings(
      draw_stratified   = function(...) stop("a draw was made"),
      fit_single_config = function(...) stop("a member was fitted")
    )

    err <- expect_error(fit(obj, n_best = 1L), class = "horizons_error_validation")
    expect_true(any(grepl("do not parse as a wavenumber: wn_X3990", err$findings, fixed = TRUE)))

  })

  it("refuses a column added after configure() with no role_map entry (#24)", {

    ## validate_horizons_fit() (at return) certifies the models slot, not the
    ## base data contract, so a column landing in $data$analysis after
    ## configure() — by a later parse_ids(), or a direct assignment — used to
    ## reach build_recipe()'s `outcome ~ .` as an unregistered predictor,
    ## undetected. fit()'s entry-stage validate_horizons_data() call closes
    ## that gap.

    obj <- mfo()
    obj$data$analysis$stray_column <- seq_len(nrow(obj$data$analysis))

    expect_error(
      fit(obj),
      "[Mm]issing from.*role_map"
    )

  })

})


## =========================================================================
## Success path
## =========================================================================

describe("fit() - success path", {

  it("writes exactly the models keys new_horizons_data() declares (#71)", {

    result <- fit60()$fit

    ## The constructor's empty slot is what configure() resets to, so it has
    ## to name what fit() actually writes.
    expect_identical(names(result$models), names(new_horizons_data()$models))

  })

  it("records how the run went, and its validator checks the record as evaluation's (#60)", {

    result <- fit60()$fit

    ## In this session: one worker, and no layout, the key present
    expect_identical(result$models["workers"], list(workers = 1L))
    expect_true("layout" %in% names(result$models))
    expect_null(result$models$layout)

    ## Each key checked on its own presence, as evaluation's are, each value
    ## refused by its own finding
    layout  <- list(workers_per_config = 2L, width = 2L, groups = 2L, unused = 0L, order = "longest first", reruns = 0L)
    finding <- c(workers = "workers must be a single positive whole number",
                 layout  = "layout$order must be one of")

    for (bad in list(list(workers = 0L), list(workers = 1.5), list(layout = utils::modifyList(layout, list(order = "random"))))) {
      edited <- result
      edited$models[names(bad)] <- list(bad[[1]])
      expect_error(validate_horizons_fit(edited), finding[[names(bad)]], fixed = TRUE,
                   class = "horizons_error_validation", label = names(bad))
    }

    ## A parallel run's layout passes
    edited <- result
    edited$models$layout <- layout
    expect_s3_class(validate_horizons_fit(edited), "horizons_fit")

    ## fit() writes both on every path, so a fit without them, one saved
    ## before they were recorded, is refused and re-run, as for any key
    saved <- result
    saved$models[c("layout", "workers")] <- NULL
    expect_error(validate_horizons_fit(saved), "Contract keys missing from models: workers, layout",
                 fixed = TRUE, class = "horizons_error_validation")

  })

  it("orders members by the cross-validated rank metric and records the top one as best_config, with the rank metric used", {

    shared <- fit60()
    obj    <- shared$obj
    result <- shared$fit

    ## Members are ranked on the cross-validated metric from
    ## evaluation$metrics (#50)
    metric    <- obj$evaluation$metric
    successes <- ranking_candidates(ranking_frame(obj$evaluation, metric))$rows
    expected  <- rank_configs_by_cv(successes, metric)$config_id

    expect_equal(result$models$results$config_id, expected[seq_len(nrow(result$models$results))])

    ## best_config is the durable ranking fact predict() reads; it must be the
    ## first config in best-first workflow order, and a real fitted config.
    expect_equal(result$models$best_config, names(result$models$workflows)[1])
    expect_true(result$models$best_config %in% names(result$models$workflows))
    expect_true(is.character(result$models$metric))

  })

  it("re-running evaluate() on it empties models and ensemble (#70)", {

    skip_unless_slow_tier()

    result <- fit60()$fit

    ## The shared fit has compute_uq = FALSE, so carry a bundle the way
    ## compute_uq = TRUE leaves one; otherwise has_uq() is FALSE before and
    ## after
    fitted <- result
    fitted$models$uq <- stats::setNames(list(list(quantile_model = "a UQ bundle")),
                                        names(fitted$models$workflows)[1])
    fitted$ensemble$method <- "weighted"

    expect_true(has_uq(fitted))

    re <- suppressWarnings(evaluate(fitted, prune = FALSE, seed = 42L))

    blank <- new_horizons_data()

    expect_identical(class(re), c("horizons_eval", "horizons_data", "list"))
    expect_false(has_uq(re))
    expect_identical(re$models,   blank$models)
    expect_identical(re$ensemble, blank$ensemble)

  })

  it("re-running fit() on an ensemble with n_best = 1 empties the ensemble and fits one member (#70)", {

    result <- fit60()$fit

    ens <- suppressWarnings(
      ensemble(result, method = "weighted", optimize = FALSE,
               compute_uq = FALSE)
    )

    ## Keep the re-fit cheap; the budget is not what is under test
    ens$config$tuning$final_bayesian_iter <- 0L

    refit <- suppressWarnings(
      fit(ens, n_best = 1L, compute_uq = FALSE, seed = 42L)
    )

    expect_identical(class(refit), c("horizons_fit", "horizons_eval", "horizons_data", "list"))
    expect_identical(refit$ensemble, new_horizons_data()$ensemble)

    ## n_best = 1 of the two configurations fits one member
    expect_equal(refit$models$n_models, 1L)

  })

})


## =========================================================================
## CV predictions
## =========================================================================

describe("fit() - its control", {

  it("records the control it ran with, defaults filled in", {

    ctrl <- fit60()$fit$models$control

    expect_s3_class(ctrl, "horizons_control")
    expect_identical(names(ctrl), names(resolve_control(NULL, "fit")))
    expect_identical(ctrl$min_calib_rows, N_CALIB_MIN)

  })

  it("passes its row minimums to every member's fit", {

    seen <- NULL
    local_mocked_bindings(fit_single_config = function(..., min_calib_rows, min_ad_rows, min_cv_above_test_rows) {
      seen <<- c(min_calib_rows, min_ad_rows, min_cv_above_test_rows)
      rlang::abort("stop", class = "member_reached")
    })

    expect_error(
      suppressWarnings(fit(mfo(), n_best = 1L, compute_uq = FALSE, compute_ad = FALSE,
                           control = control_horizons(min_calib_rows = 12L, min_ad_rows = 5L,
                                                      min_cv_above_test_rows = 6L))),
      class = "member_reached"
    )
    expect_identical(seen, c(12L, 5L, 6L))

  })

  it("fits its members on control_horizons(threads = ) threads, with ranger's option at that count, and on one without it (#114)", {

    withr::local_options(ranger.num.threads = 7L)
    base <- mfo()

    ## What each member is sent, and the option as it is fitted
    sent <- function(control) {
      seen <- NULL
      local_mocked_bindings(fit_single_config = function(..., threads) {
        seen <<- c(threads = threads, option = getOption("ranger.num.threads"))
        rlang::abort("stop", class = "member_reached")
      })
      expect_error(suppressWarnings(fit(base, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, control = control)),
                   class = "member_reached")
      seen
    }

    expect_equal(sent(control_horizons(threads = 3)), c(threads = 3, option = 3))
    expect_equal(sent(control_horizons()), c(threads = 1, option = 1))
    expect_identical(getOption("ranger.num.threads"), 7L)

    ## And a member fitted on them: rf's engine argument in its workflow
    obj <- make_fit_object(n_configs = 1, models = "rf")
    obj$config$tuning$final_bayesian_iter <- 0L
    res <- suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                control = control_horizons(threads = 2)))
    spec <- workflows::extract_spec_parsnip(res$models$workflows[[1]])
    expect_identical(rlang::eval_tidy(spec$eng_args$num.threads), 2L)

  })

  it("refuses threads above one with allow_par, before anything is fitted (#114)", {

    obj <- mfo()
    local_mocked_bindings(fit_single_config = function(...) stop("a member was fitted"))

    expect_error(fit(obj, n_best = 1L, control = control_horizons(allow_par = TRUE, threads = 2)),
                 "is for a run in this session", class = "horizons_error_input")

  })

  it("gates UQ and AD on the calibration rows it is given as the minimum", {

    ## 60 rows: 48 in Split F's training part, 10 of them calibration rows
    obj <- mfo()
    run <- function(min_calib_rows) {
      calib <- NULL
      local_mocked_bindings(fit_single_config = function(..., calib_data) {
        calib <<- calib_data
        rlang::abort("stop", class = "member_reached")
      })
      try(suppressWarnings(fit(obj, n_best = 1L, control = control_horizons(min_calib_rows = min_calib_rows))),
          silent = TRUE)
      calib
    }

    expect_null(run(N_CALIB_MIN))
    expect_false(is.null(run(9L)))

  })

})


describe("fit() - cv_predictions", {

  it("is a tibble with every expected column and the predictions of every successful config", {

    result   <- fit60()$fit
    cv_preds <- result$models$cv_predictions

    expect_s3_class(cv_preds, "tbl_df")
    expect_true(all(EXPECTED_FIT_CV_PRED_COLS %in% names(cv_preds)))
    expect_true(is.integer(cv_preds$.row) || is.numeric(cv_preds$.row))

    successful <- result$models$results %>%
      dplyr::filter(status == "success") %>%
      dplyr::pull(config_id)
    pred_configs <- unique(cv_preds$config_id)
    expect_true(all(successful %in% pred_configs))

  })

})


## =========================================================================
## Results tibble
## =========================================================================

describe("fit() - models$results", {

  it("is a tibble with every expected column and one row per member, and records each success's metrics", {

    shared <- fit60()
    obj    <- shared$obj
    res    <- shared$fit$models$results

    expect_s3_class(res, "tbl_df")
    expect_true(all(EXPECTED_FIT_RESULT_COLS %in% names(res)))
    expect_equal(nrow(res), min(2L, sum(obj$evaluation$results$status == "success")))
    expect_true(is.list(res$best_params))

    successes <- dplyr::filter(res, status == "success")

    expect_gt(nrow(successes), 0)

    ## Test metrics, the CV estimates and the CV-above-test flag
    expect_true(all(is.finite(successes$rmse)))
    expect_true(all(is.finite(successes$rpd)))
    expect_true(all(!is.na(successes$cv_above_test)))
    expect_true(all(is.finite(successes$cv_rmse_mean)))
    expect_true(all(is.finite(successes$cv_rpd_mean)))

  })

})


## =========================================================================
## Out-of-fold predictions keep their samples (#131)
## =========================================================================
## .row is a position in the rows the final models are fit on, and the
## object no longer carries a separate map from it; cv_predictions carries
## sample_id itself.

describe("fit() - cv_predictions carries sample_id", {

  it("names the training row .row indexes", {

    result <- fit60()$fit
    cv     <- result$models$cv_predictions

    ## With UQ and AD off nothing is carved out for calibration, so the fit
    ## rows are Split F's training part.
    train <- rsample::training(result$evaluation$split)

    expect_type(cv$sample_id, "character")
    expect_false(anyNA(cv$sample_id))
    expect_identical(cv$sample_id, train$sample_id[cv$.row])

    ## truth comes from tune, independently of the lookup: it is that
    ## sample's outcome
    expect_equal(cv$truth, train$SOC[cv$.row])

  })

  it("has one prediction per training sample per config", {

    result <- fit60()$fit
    cv     <- result$models$cv_predictions

    train <- rsample::training(result$evaluation$split)

    for (cfg in unique(cv$config_id)) {

      expect_setequal(cv$sample_id[cv$config_id == cfg], train$sample_id)
      expect_equal(anyDuplicated(cv$sample_id[cv$config_id == cfg]), 0L)

    }

  })

})


## =========================================================================
## UQ integration
## =========================================================================

describe("fit() - the folds a member reads its training rows from (#116)", {

  it("hands each member folds cut from the training rows it passes, with UQ's calibration rows carved out", {

    ## fit_single_config() transforms and preps the frame its folds were cut
    ## from and fits the final model on train_data: the two must be one frame
    seen <- NULL

    testthat::with_mocked_bindings(
      fit_single_config = function(...) {
        seen <<- list(...)[c("cv_resamples", "train_data")]
        stop("stopped once the member's arguments were seen")
      },
      tryCatch(
        suppressWarnings(fit(make_fit_object(n = 250, n_configs = 1), n_best = 1L,
                             compute_uq = TRUE, compute_ad = FALSE)),
        error = function(e) NULL
      ),
      .package = "horizons"
    )

    expect_false(is.null(seen))
    expect_s3_class(seen$cv_resamples, "rset")
    expect_identical(seen$cv_resamples$splits[[1]]$data, seen$train_data)

  })

})

describe("fit() - UQ enabled", {

  ## fit250_uq(): n = 250, so the calibration split clears N_CALIB_MIN = 30
  ## and UQ actually runs. Shared with the "scores on evaluate()'s split"
  ## block below.

  it("models$uq is a list when compute_uq = TRUE and enough data, and models$ad is NULL with compute_ad = FALSE", {

    result <- fit250_uq()$fit

    expect_false(is.null(result$models$uq))
    expect_true(is.list(result$models$uq))

    ## At this size AD computes when asked (the "AD enabled" block), so its
    ## absence here is the flag's doing
    expect_null(result$models$ad)

  })

  it("UQ bundles are named by config_id", {

    result <- fit250_uq()$fit

    expect_false(is.null(result$models$uq))
    expect_true(length(result$models$uq) > 0)
    expect_true(!is.null(names(result$models$uq)))

  })

  it("UQ bundles have expected fields", {

    result <- fit250_uq()$fit

    expect_false(is.null(result$models$uq))

    uq_bundle <- result$models$uq[[1]]

    expected <- c("quantile_model", "scores", "n_calib",
                  "level_default", "oof_coverage", "mean_width",
                  "test_coverage", "test_mean_width", "n_test")
    expect_true(all(expected %in% names(uq_bundle)))
    expect_false("prepped_recipe" %in% names(uq_bundle))

    ## Coverage measured on the held-out test rows (#118)
    expect_gt(uq_bundle$n_test, 0)
    expect_gte(uq_bundle$test_coverage, 0)
    expect_lte(uq_bundle$test_coverage, 1)
    expect_gt(uq_bundle$test_mean_width, 0)

  })

  it("measures coverage on the held-out test rows with the intervals predict() serves (#118)", {

    result <- fit250_uq()$fit

    expect_false(is.null(result$models$uq))

    uq_bundle <- result$models$uq[[result$models$best_config]]
    held_out  <- rsample::testing(rebuild_split(result)$split)
    p         <- predict(result, held_out, interval = TRUE)
    covered   <- held_out$SOC >= p$.pred_lower & held_out$SOC <= p$.pred_upper

    expect_identical(uq_bundle$n_test, nrow(held_out))
    expect_equal(uq_bundle$test_coverage, mean(covered))
    expect_equal(uq_bundle$test_mean_width, mean(p$.interval_width))

  })

})


describe("fit() - AD enabled", {

  ## n = 250 so the shared calibration split clears N_CALIB_MIN = 30
  ## (calib = 0.2 * 0.8 * n = 40). AD must ACTUALLY compute here, not just be
  ## NULL-tolerated — the assertions below require a populated bundle. The
  ## re-tune budget is not under test.
  obj <- make_fit_object(n = 250, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L

  result <- suppressWarnings(
    fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = TRUE, seed = 42L)
  )

  it("models$ad populates as a named list keyed by config_id", {

    expect_false(is.null(result$models$ad))
    expect_true(is.list(result$models$ad))
    expect_true(length(result$models$ad) > 0)
    expect_true(!is.null(names(result$models$ad)))
    expect_true(all(names(result$models$ad) %in% names(result$models$workflows)))

  })

  it("AD bundles carry centroid, covariance, increasing thresholds, n_calib", {

    bundle <- result$models$ad[[1]]

    expect_true(all(c("form", "centroid", "cov_matrix", "ad_thresholds", "n_calib")
                    %in% names(bundle)))
    expect_identical(bundle$form, "full")
    expect_length(bundle$ad_thresholds, 4)
    expect_true(all(diff(bundle$ad_thresholds) > 0))
    expect_equal(length(bundle$centroid), nrow(bundle$cov_matrix))
    expect_true(bundle$n_calib >= N_CALIB_MIN)

  })

  it("AD and UQ are independent (AD on, UQ off)", {

    expect_null(result$models$uq)     # compute_uq = FALSE
    expect_true(has_ad(result))       # ... but AD present

  })

})


## =========================================================================
## final_bayesian_iter reaches the re-tune (#46)
## =========================================================================

describe("fit() - final_bayesian_iter", {

  ## Capture what fit() hands to fit_single_config() without running a fit.
  capture_final_iter <- function(obj) {

    captured <- NULL

    testthat::with_mocked_bindings(
      fit_single_config = function(...) {
        captured <<- list(...)$final_bayesian_iter
        list(config_id = list(...)$config_row$config_id, status = "failed",
             cv_above_test = NA, cv_above_test_reason = NA_character_,
             fitted_workflow = NULL, best_params = NULL,
             cv_predictions = NULL, test_metrics = NULL, cv_metrics = NULL,
             uq = NULL, ad = NULL, warnings = NULL,
             error_message = "mocked", runtime_secs = 0)
      },
      tryCatch(
        fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
        error = function(e) NULL
      ),
      .package = "horizons"
    )

    captured

  }

  obj <- make_fit_object(n = 60, n_configs = 1)

  it("passes configure()'s final_bayesian_iter, not the screening bayesian_iter", {

    obj$config$tuning$bayesian_iter       <- 0L
    obj$config$tuning$final_bayesian_iter <- 7L

    expect_identical(capture_final_iter(obj), 7L)

  })

})


## =========================================================================
## The recipe settings evaluate() ran with reach the re-tune (#62)
## =========================================================================

describe("fit() - recipe settings", {

  capture_recipe_args <- function(obj) {

    seen <- NULL

    testthat::with_mocked_bindings(
      fit_single_config = function(...) {
        seen <<- list(...)[c("sg_window", "pca_threshold")]
        list(config_id = list(...)$config_row$config_id, status = "failed",
             cv_above_test = NA, cv_above_test_reason = NA_character_,
             fitted_workflow = NULL, best_params = NULL,
             cv_predictions = NULL, test_metrics = NULL, cv_metrics = NULL,
             uq = NULL, ad = NULL, warnings = NULL,
             error_message = "mocked", runtime_secs = 0)
      },
      tryCatch(
        suppressWarnings(
          fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE)
        ),
        error = function(e) NULL
      ),
      .package = "horizons"
    )

    seen

  }

  obj <- make_fit_object(n = 60, n_configs = 1)

  it("passes configure()'s sg_window and pca_threshold to fit_single_config()", {

    obj$config$recipe <- list(sg_window = 7L, pca_threshold = 0.9)

    expect_identical(capture_recipe_args(obj),
                     list(sg_window = 7L, pca_threshold = 0.9))

  })

})


## =========================================================================
## No member runs a Savitzky-Golay window across a gap in the axis
## =========================================================================

describe("fit() - no window method across a gap in the axis", {

  ## An evaluation made before evaluate() refused a window method on a gapped
  ## axis: 40 bands 2 cm-1 apart less the 15 from 3954 to 3926 (one gap of 32
  ## cm-1), a raw and a deriv1 configuration, evaluated with the check off
  obj <- delete_axis_columns(make_eval_object(n = 60, n_wn = 40, n_configs = 2),
                             paste0("wn_", seq(3954, 3926, by = -2)))
  obj$config$configs$model         <- "rf"
  obj$config$configs$preprocessing <- c("raw", "deriv1")

  ev <- testthat::with_mocked_bindings(
    suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L)),
    check_window_gaps = function(...) invisible(NULL),
    .package = "horizons"
  )

  ## How many members fit() fitted, and the condition it ended on
  members_fitted <- function(ev) {

    ran <- 0L

    err <- testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(fit(ev, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
        error = function(e) e
      ),
      fit_single_config = function(...) { ran <<- ran + 1L; NULL },
      .package = "horizons"
    )

    list(error = err, ran = ran)

  }

  it("refuses a member that runs a window method on it, before any member is fitted", {

    out <- members_fitted(rank_configs_as(ev, c("cfg_002", "cfg_001")))

    expect_s3_class(out$error, "horizons_error_input")
    expect_match(conditionMessage(out$error), "\"deriv1\" runs a window along it", fixed = TRUE)
    expect_match(conditionMessage(out$error), "3924 to 3956 cm", fixed = TRUE)
    expect_identical(out$ran, 0L)

  })

  it("fits the members that do not, from the same evaluation", {

    out <- members_fitted(rank_configs_as(ev, c("cfg_001", "cfg_002")))

    expect_false(inherits(out$error, "horizons_error_input"))
    expect_identical(out$ran, 1L)

  })

})


## =========================================================================
## No modeling verb reads a masked column
## =========================================================================

describe("evaluate(), fit() and predict() - masked columns are never read", {

  it("score, fit, bound and predict the same for raw and snv with every other row's masked values poisoned", {

    skip_unless_slow_tier()

    ## Thirty bands, five masked; raw and snv read no neighbor, so a masked
    ## value reaches nothing they compute
    masked_cols <- paste0("wn_", seq(3962, 3954, by = -2))
    base        <- mask_axis_columns(make_eval_object(n = 200, n_wn = 30, n_configs = 2), masked_cols)
    base$config$configs$model         <- "rf"
    base$config$configs$preprocessing <- c("raw", "snv")
    base$config$tuning$final_bayesian_iter <- 0L

    poison <- function(obj) {
      rows <- seq(1, nrow(obj$data$analysis), by = 2)
      obj$data$analysis[rows, masked_cols] <- 1e6
      obj
    }

    run <- function(obj) {
      ev <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 11L))
      ft <- suppressWarnings(fit(ev, n_best = 2L, seed = 11L))
      list(ev = ev, ft = ft)
    }

    clean <- run(base)
    wild  <- run(poison(base))

    expect_identical(wild$ev$evaluation$metrics, clean$ev$evaluation$metrics)
    expect_identical(wild$ft$models$cv_predictions, clean$ft$models$cv_predictions)
    expect_identical(wild$ft$models$results[, c("config_id", "rmse", "rpd", "cv_rmse_mean")],
                     clean$ft$models$results[, c("config_id", "rmse", "rpd", "cv_rmse_mean")])

    ## New data, with and without its masked values poisoned, through the
    ## intervals and the applicability domain
    new_data <- base$data$analysis[1:20, c("sample_id", axis_columns(base$data$role_map))]
    wild_new <- new_data
    wild_new[seq(1, 20, by = 2), masked_cols] <- 1e6

    out_clean <- predict(clean$ft, new_data, config = "all")
    out_wild  <- predict(wild$ft, wild_new, config = "all")

    expect_true(all(c(".pred_lower", ".ad_distance") %in% names(out_clean)))
    expect_identical(out_wild, out_clean)

  })

})


describe("fit() - seed reproducibility", {

  ## The train/test split is evaluate()'s, so what fit()'s seed controls is
  ## the CV folds. UQ and AD are off, so no calibration draw precedes the
  ## folds, and the ambient RNG is set differently before each call: the
  ## folds must follow `seed`, not whatever state the caller left.
  obj <- make_fit_object(n = 60, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L

  fit_at <- function(seed, ambient) {
    set.seed(ambient)
    suppressWarnings(
      fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = seed)
    )
  }

  ## Fold membership per row. cv_predictions is grouped by fold, so the raw
  ## .fold column has the same run lengths whichever rows fall in each fold
  ## and cannot tell two fold assignments apart; order it by .row.
  fold_of_row <- function(r) {
    cp <- r$models$cv_predictions
    cp$.fold[order(cp$.row)]
  }

  r1 <- fit_at(123L, ambient = 1L)
  r2 <- fit_at(123L, ambient = 2L)
  r3 <- fit_at(124L, ambient = 1L)

  it("same seed produces the same folds and fit rows", {

    rows_of <- function(r) {
      cp <- r$models$cv_predictions
      unique(cp[order(cp$.row), c(".row", "sample_id")])
    }

    expect_identical(fold_of_row(r1), fold_of_row(r2))
    expect_identical(rows_of(r1), rows_of(r2))

  })

  it("a different seed produces different folds", {

    expect_false(identical(fold_of_row(r1), fold_of_row(r3)))

  })

})


## =========================================================================
## Split F is evaluate()'s split
## =========================================================================
## A fresh Split F (at seed + 1 since #50) drew most of its test rows from
## evaluate()'s training rows, which chose the members and tuned the
## warm-start parameters. evaluate()'s test rows are the only ones nothing was
## selected on, so fit() scores on them, and carves the calibration set out
## of evaluate()'s training rows.

describe("fit() - scores on evaluate()'s split", {

  ## fit250_uq(): n = 250, so the calibration split clears N_CALIB_MIN and UQ
  ## runs.

  it("reuses evaluate()'s split, so its test rows are evaluate()'s", {

    shared <- fit250_uq()
    obj    <- shared$obj
    r      <- shared$fit

    ## Stored once, as evaluate() stored it: positions, the id and the outcome
    expect_false("split" %in% names(r$models))
    expect_identical(r$evaluation$split, obj$evaluation$split)
    expect_named(r$evaluation$split$data, c("sample_id", "SOC"))

    ## fit() scored on evaluate()'s test rows and fitted on none of them: each
    ## member's measured coverage counts them, and no out-of-fold prediction
    ## is for one
    test_ids <- rsample::testing(obj$evaluation$split)$sample_id

    for (id in names(r$models$uq)) {
      expect_identical(r$models$uq[[id]]$n_test, length(test_ids), label = id)
    }
    expect_length(intersect(unique(r$models$cv_predictions$sample_id), test_ids), 0L)

  })

  it("partitions the modeled rows into test, calibration and fit rows", {

    shared <- fit250_uq()
    obj    <- shared$obj
    r      <- shared$fit

    expect_false(is.null(r$models$uq))

    ## Split C is reproducible from its unit, fit/calibration, and
    ## evaluate()'s training rows alone.
    split_C <- with_unit_seed(42L, "fit/calibration",
                              rsample::initial_split(rsample::training(obj$evaluation$split),
                                                     prop = CALIB_PROP,
                                                     strata = dplyr::all_of("SOC")))

    test_ids  <- rsample::testing(r$evaluation$split)$sample_id
    calib_ids <- rsample::testing(split_C)$sample_id
    fit_ids   <- unique(r$models$cv_predictions$sample_id)

    expect_setequal(rsample::training(split_C)$sample_id, fit_ids)
    expect_equal(r$models$uq[[1]]$n_calib, length(calib_ids))

    expect_length(intersect(test_ids, calib_ids), 0L)
    expect_length(intersect(test_ids, fit_ids), 0L)
    expect_length(intersect(calib_ids, fit_ids), 0L)
    expect_setequal(c(test_ids, calib_ids, fit_ids),
                    obj$evaluation$split$data$sample_id)

  })

  it("refuses an object whose split no longer matches its rows", {

    obj <- fit250_uq()$obj

    stale <- obj
    stale$data$analysis <- stale$data$analysis[-1, ]
    ## Keep the stored row count honest so the only thing wrong with this
    ## object is what the test means to exercise — the split no longer
    ## indexing these rows — rather than also tripping fit()'s new
    ## entry-stage validate_horizons_data() (#24) on a stale n_rows.
    stale$data$n_rows <- nrow(stale$data$analysis)

    expect_error(
      fit(stale, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      "does not index the rows this object models",
      class = "horizons_error_input"
    )

    ## Same ids, one outcome changed: the split's rows no longer carry the
    ## outcomes it was stratified and scored on.
    relabelled <- obj
    relabelled$data$analysis$SOC[1] <- relabelled$data$analysis$SOC[1] + 1

    expect_error(
      fit(relabelled, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      "does not index the rows this object models",
      class = "horizons_error_input"
    )

    ## A record without the key, or with a split that is not an rsplit, is
    ## refused by the eval validator at fit()'s door.
    no_split <- obj
    no_split$evaluation$split <- NULL

    err <- expect_error(
      fit(no_split, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      class = "horizons_error_validation"
    )
    expect_true(any(grepl("Metadata keys missing from evaluation: split", err$findings, fixed = TRUE)))

    bad_split <- obj
    bad_split$evaluation$split <- "an rsplit"

    err <- expect_error(
      fit(bad_split, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      class = "horizons_error_validation"
    )
    expect_true(any(grepl("split must be an <rsplit> object", err$findings, fixed = TRUE)))

  })

  it("still fits after add_response() adds a sibling response", {

    obj <- fit250_uq()$obj

    lab <- tibble::tibble(sample_id = obj$data$analysis$sample_id,
                          clay      = seq_len(nrow(obj$data$analysis)))

    utils::capture.output(
      with_clay <- add_response(obj, lab, variable = "clay")
    )

    r_clay <- suppressWarnings(
      fit(with_clay, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
    )

    expect_s3_class(r_clay, "horizons_fit")
    expect_true("clay" %in% names(rebuild_split(r_clay)$split$data))
    expect_identical(rsample::testing(rebuild_split(r_clay)$split)$sample_id,
                     rsample::testing(obj$evaluation$split)$sample_id)

  })

})


## =========================================================================
## Members are ranked on the cross-validated metric, not the test set (#50)
## =========================================================================

describe("fit() - member ranking (#50)", {

  ## The shared fit's two configurations rank the same on either metric, so
  ## it cannot tell the two rules apart. Here the evaluation's CV and test
  ## RMSEs disagree, and mocked members record the order fit() re-tunes them in.
  it("re-tunes members in the cross-validated rank metric's order when the test-set metric disagrees", {

    obj <- mfo()
    res <- obj$evaluation$results

    expect_identical(obj$evaluation$metric, "rmse")
    expect_identical(res$status, c("success", "success"))

    ## Best first by CV, worst first by the test set
    obj <- with_cv_value(obj, "rmse", c(1.0, 1.5), ids = res$config_id)
    m   <- obj$evaluation$metrics
    at  <- m$set == "test" & m$.metric == "rmse"
    m$.estimate[at] <- c(3.0, 1.0)[match(m$config_id[at], res$config_id)]
    obj$evaluation$metrics <- m

    seen <- character(0)

    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(
          fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
        ),
        horizons_error_all_members_failed = function(e) NULL
      ),
      fit_single_config = function(...) {
        cfg  <- list(...)$config_row
        seen <<- c(seen, cfg$config_id)
        list(config_id = cfg$config_id, status = "failed", error_message = "mocked",
             runtime_secs = 0)
      },
      .package = "horizons"
    )

    expect_identical(seen, res$config_id)

  })

})


## =========================================================================
## allow_par with no backend (M2e, 2026-09-15)
## =========================================================================

describe("fit() - a PCA member stores only the components it uses", {

  ## One plsr + PCA configuration, cold-started, with UQ and AD on (200 rows,
  ## so the calibration split clears its minimum). The same fit with the cut
  ## switched off keeps the full rotation; everything the member computes
  ## after the final fit has to come out the same.
  obj <- make_eval_object(n = 200, n_wn = 40, n_configs = 1)
  obj$config$configs$model             <- "plsr"
  obj$config$configs$feature_selection <- "pca"
  obj$config$recipe$pca_threshold      <- 0.9
  obj$config$tuning$final_bayesian_iter <- 0L

  fit_pca <- function() {
    suppressWarnings(fit(obj, compute_uq = TRUE, compute_ad = TRUE, seed = 11L))
  }

  ## The cut fit is built once and read by every test here; the full one only
  ## by the comparison
  fit_pca_cut <- function() memo_fixture("fit_pca_cut", fit_pca)

  pca_step <- function(f) {
    steps <- workflows::extract_recipe(f$models$workflows[[1]], estimated = TRUE)$steps
    steps[[which(vapply(steps, inherits, logical(1), what = "step_pca"))]]
  }

  ## New rows from the training rows' process
  set.seed(9)
  new_rows <- tibble::as_tibble(make_signal_spectra(25, n_wn = 40)$spectra)
  new_rows$sample_id <- sprintf("N%02d", 1:25)

  it("fits plsr on the scores at one component, the least-squares fit on them, not a count fitted to rounding", {

    ## Scaled, the PCA scores are uncorrelated with one variance, so the
    ## first PLS component already fits the outcome by least squares on
    ## them, and every count from 2 on holds that one component (#278)
    cut <- fit_pca_cut()

    expect_identical(cut$models$results$best_params[[1]]$num_comp, 1L)
    expect_false(cut$models$results$cv_above_test)
    expect_identical(workflows::extract_fit_engine(cut$models$workflows[[1]])$horizons_ncomp, 1L)

    test_rows <- rsample::testing(rebuild_split(cut)$split)
    expect_no_warning(predict(cut, test_rows, interval = TRUE), class = "horizons_warning_applicability")
    expect_no_warning(predict(cut, new_rows, interval = TRUE), class = "horizons_warning_applicability")

  })

  it("keeps num_comp columns of the rotation, as extract_recipe() sees it", {

    cut  <- fit_pca_cut()
    step <- pca_step(cut)

    expect_identical(ncol(step$res$rotation), as.integer(step$num_comp))
    expect_lt(step$num_comp, nrow(step$res$rotation))

  })

  it("predicts, scores and calibrates exactly as the full rotation does", {

    cut  <- fit_pca_cut()
    full <- local({
      local_mocked_bindings(cut_pca_rotation = function(fitted_wf) fitted_wf)
      fit_pca()
    })

    expect_gt(ncol(pca_step(full)$res$rotation), pca_step(full)$num_comp)
    expect_length(cut$models$uq, 1L)
    expect_length(cut$models$ad, 1L)

    expect_identical(predict(cut, new_rows, interval = TRUE),
                     predict(full, new_rows, interval = TRUE))

    metrics <- c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae", "cv_rmse_mean", "cv_rpd_mean")
    expect_identical(cut$models$results[metrics], full$models$results[metrics])
    expect_identical(cut$models$cv_predictions, full$models$cv_predictions)
    expect_identical(cut$models$ad, full$models$ad)

    uq_fields <- c("scores", "test_coverage", "test_mean_width", "n_calib")
    expect_identical(cut$models$uq[[1]][uq_fields], full$models$uq[[1]][uq_fields])

  })

  it("measures its test coverage on the intervals predict() serves, from the workflow's recipe", {

    cut <- fit_pca_cut()
    uq  <- cut$models$uq[[1]]

    expect_false("prepped_recipe" %in% names(uq))

    ## The member's bundle bakes nothing of its own: its measured coverage is
    ## the coverage of predict()'s intervals on the same test rows
    test_rows <- rsample::testing(rebuild_split(cut)$split)
    p         <- predict(cut, test_rows, interval = TRUE)
    covered   <- test_rows$SOC >= p$.pred_lower & test_rows$SOC <= p$.pred_upper

    expect_identical(uq$n_test, nrow(test_rows))
    expect_equal(uq$test_coverage, mean(covered))
    expect_equal(uq$test_mean_width, mean(p$.interval_width))

  })

})


describe("fit() - allow_par without a usable backend", {

  it("warns once naming fit() and the daemons connected, on the log too, then runs sequentially", {

    skip_unless_slow_tier()

    mirai::daemons(0)
    obj <- make_fit_object(n = 60, n_configs = 1)
    obj$config$tuning$final_bayesian_iter <- 0L

    got <- collect_warnings(
      fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 123L,
          control = control_horizons(allow_par = TRUE)),
      "mirai daemons are connected"
    )
    r <- got$value
    w <- got$warnings[[1]]

    expect_length(got$warnings, 1L)
    expect_s3_class(w, "horizons_warning_substitution")
    expect_match(conditionMessage(w), "fit\\(\\).*0 mirai daemons are connected")
    expect_s3_class(r, "horizons_fit")
    expect_true("substitution" %in% r$log$topic[r$log$verb == "fit"])

  })

  it("pins the parent's threads while a backend it can use runs, and restores them on exit", {

    ## Stopped at the workers' check, which comes after the pin, so nothing
    ## is fitted
    obj   <- make_fit_object(n = 60, n_configs = 1)
    calls <- character()
    local_mocked_bindings(
      check_parallel_backend = function(...) TRUE,
      connected_daemons      = function() 2L,
      pin_threads            = function() {
        calls <<- c(calls, "pin")
        function() calls <<- c(calls, "restore")
      },
      check_parallel_workers = function(...) stop("stopped at the door")
    )

    expect_error(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                     control = control_horizons(allow_par = TRUE)),
                 "stopped at the door", fixed = TRUE)
    expect_identical(calls, c("pin", "restore"))

  })

})

## On two daemons tune runs the re-tune and the OOF fits on them, which
## advances the parent's RNG stream differently from the
## sequential loop. Each stage of fit_single_config() is a unit of its own,
## so the result does not depend on that.
##
## rf and cubist, fit60()'s members. Each cubist fit runs in a process of its
## own, so its neighbor cutoff does not depend on the fits made before it,
## here or on a daemon. The cubist member is end-to-end cover of that path,
## not its guard: on this fixture's ten predictors the cutoff can come out
## the same with isolation off. The guard is the direct test at 300
## predictors (test-isolated-engines.R, "a cubist fit through
## define_model_spec()").

describe("fit() - on two daemons", {

  it("matches the sequential fit exactly, and leaves the daemons as it found them (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## rf on PCA, so its fold preparations, and the training part's that
    ## bounds mtry, are built on the daemons too
    obj <- make_fit_object(n = 60, n_configs = 2, feature_selection = c("pca", "none"))
    obj$config$tuning$final_bayesian_iter <- 2L

    seq_fit <- suppressWarnings(
      fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
    )

    ## The members compared learned something, so a difference in them would show
    expect_fits_nontrivial(seq_fit)

    local_test_daemons(2)
    before <- list(n = mirai::nextget("n"), dispatcher = mirai::nextget("dispatcher"),
                   connected = connected_daemons())

    par_fit <- with_deadline(suppressWarnings(
      fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
          control = control_horizons(allow_par = TRUE, workers_per_config = 2L))
    ), 300)

    expect_identical(list(n = mirai::nextget("n"), dispatcher = mirai::nextget("dispatcher"),
                          connected = connected_daemons()), before)
    ## The work ran on the daemons: more tasks completed on these fresh
    ## daemons than the one each that the check at the door spends
    expect_gt(mirai::info()[["completed"]], 2L)

    cols <- c("config_id", "status", "rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae",
              "cv_rmse_mean", "cv_rmse_se", "cv_rpd_mean", "cv_rpd_se")

    expect_equal(par_fit$models$results[cols], seq_fit$models$results[cols])
    expect_equal(par_fit$models$results$best_params,
                 seq_fit$models$results$best_params)
    expect_equal(par_fit$models$cv_predictions, seq_fit$models$cv_predictions)

  })

})


## =========================================================================
## Selection provenance (2026-09-21)
## =========================================================================
## fit()'s calibration rows come from the training object. When that object
## came from select_training(), predict() needs to know, because conformal
## coverage does not transfer to a selected training set.

## A shape-complete stand-in for a real $selection, so this does not depend on
## running select_training() (and survives a validator that checks the
## shape). Column sets match validate_horizons_data()'s selection-record
## check (R/class-core.R) and select_training()'s own construction
## (R/pipeline-select-training.R) as of the 2026-09 design, not an earlier
## draft of the schema.
make_selection_stub <- function() {

  list(
    settings         = list(method = "neighbours", n_target = 10L,
                            seed = 1L, seed_rule = SEED_RULE),
    membership       = tibble::tibble(target_id = character(0),
                                      property  = character(0),
                                      pool_id   = character(0),
                                      distance  = numeric(0),
                                      rank      = integer(0),
                                      space     = character(0),
                                      retained  = logical(0)),
    groups           = tibble::tibble(group      = character(0),
                                      n_targets  = integer(0),
                                      n_rows     = integer(0),
                                      target_ids = list(),
                                      pool_ids   = list()),
    pool_sizes       = tibble::tibble(property  = character(0),
                                      available = integer(0),
                                      drawn     = integer(0)),
    target_distances = tibble::tibble(target_id = character(0),
                                      property  = character(0),
                                      nearest   = numeric(0),
                                      mean_k    = numeric(0),
                                      space     = character(0)),
    exclusions       = tibble::tibble(property           = character(0),
                                      target_id           = character(0),
                                      pool_id              = character(0),
                                      distance             = numeric(0),
                                      rank                 = integer(0),
                                      reference_distance   = numeric(0),
                                      reason               = character(0))
  )

}

describe("fit() - selection provenance", {

  it("records FALSE when the training object carried no selection", {

    result <- fit60()$fit

    expect_false(result$models$selection_present)

  })

  it("records TRUE when the training object carried a selection", {

    skip_unless_slow_tier()

    obj           <- make_fit_object(n_configs = 1)
    obj$selection <- make_selection_stub()
    obj$config$tuning$final_bayesian_iter <- 0L

    result <- suppressWarnings(
      fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
    )

    expect_true(result$models$selection_present)

  })

})


## =========================================================================
## fit()'s tree header says what the draws did, and holds its notes (#91)
## =========================================================================
## The CV line printed "stratified" whatever the folds were, and the notes on
## the member count, a failed stratified draw and an undersized calibration
## set printed above the tree's header.

## fit()'s console output down to its first member, which is mocked to fail:
## only the header is under test.
fit_header <- function(obj, ...) {

  utils::capture.output(
    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(fit(obj, seed = 42L, control = control_horizons(verbose = TRUE), ...)),
        horizons_error_all_members_failed = function(e) NULL
      ),
      fit_single_config = function(...) {
        list(config_id = "cfg_001", status = "failed", error_message = "mocked",
             runtime_secs = 0)
      },
      .package = "horizons"
    )
  )

}

## =========================================================================
## What fit() reports at its end
## =========================================================================
## The members are mocked to succeed (the fitted workflow is a stand-in, which
## the validator does not read), so each test pays only for fit()'s own draws.

fake_member <- function(config_row, ...) {

  list(
    config_id = config_row$config_id, status = "success", cv_above_test = FALSE,
    cv_above_test_reason = NA_character_, fitted_workflow = "fitted workflow",
    best_params = tibble::tibble(mtry = 2L), warm_start = TRUE, start_grid_size = 2L,
    cv_predictions = NULL,
    test_metrics = tibble::tibble(rmse = 0.5, rrmse = 20, rsq_trad = 0.6, ccc = 0.7, rpd = 1.5, mae = 0.4),
    cv_metrics = tibble::tibble(.metric = c("rmse", "rpd"), mean = c(0.45, 1.6), std_err = c(0.03, 0.1)),
    uq = NULL, ad = NULL, warnings = NULL, error_message = NA_character_, runtime_secs = 1
  )

}

## The warnings fit() raised, by class, and the object
fit_reports <- function(obj, ...) {

  got <- collect_warnings(
    testthat::with_mocked_bindings(
      fit(obj, n_best = 1L, seed = 42L, ...),
      fit_single_config = fake_member, .package = "horizons"
    ),
    "."
  )

  list(value = got$value, warnings = got$warnings,
       classes = vapply(got$warnings, function(w) class(w)[1], character(1)))

}

describe("fit() - what it reports at its end", {

  it("warns skipped, whatever verbose is, when the calibration set is too small for UQ and AD (#145)", {

    ## 60 rows: a calibration set of 10, under min_calib_rows
    both <- fit_reports(mfo())
    w    <- both$warnings[both$classes == "horizons_warning_skipped"]

    expect_length(w, 1L)
    expect_match(conditionMessage(w[[1]]),
                 "Prediction intervals (UQ) and the applicability domain (AD) were not computed for any member: the calibration set has 10 rows, fewer than `min_calib_rows` (30).",
                 fixed = TRUE)
    ## Ten rows reach the floor control_horizons() holds min_calib_rows to,
    ## so lowering it to ten would let both run
    expect_match(conditionMessage(w[[1]]),
                 "Fit on more rows, or lower `control_horizons(min_calib_rows = )` to 10 or fewer; the calibration set needs at least 9 rows.",
                 fixed = TRUE)

    ## The record names the one member, whichever configuration ranked first
    log <- both$value$log[both$value$log$verb == "fit", ]
    expect_identical(log$topic[log$topic %in% "skipped"], "skipped")
    expect_identical(log$ids[log$topic %in% "skipped"][[1]], both$value$models$results$config_id)

    ## Only what was asked for is named, and nothing when neither was
    ad_only <- fit_reports(mfo(), compute_uq = FALSE)
    expect_match(conditionMessage(ad_only$warnings[ad_only$classes == "horizons_warning_skipped"][[1]]),
                 "^The applicability domain \\(AD\\) was not computed")

    uq_only <- fit_reports(mfo(), compute_ad = FALSE)
    expect_match(conditionMessage(uq_only$warnings[uq_only$classes == "horizons_warning_skipped"][[1]]),
                 "^Prediction intervals \\(UQ\\) were not computed for any member")

    neither <- fit_reports(mfo(), compute_uq = FALSE, compute_ad = FALSE)
    expect_false("horizons_warning_skipped" %in% neither$classes)
    expect_true(length(neither$classes) == 0 || !any(grepl("calibration", vapply(neither$warnings, conditionMessage, ""))))

  })

  it("offers lowering min_calib_rows only when an allowed value would let the calibration run, as ensemble() does", {

    remedy <- function(n_calib, compute_uq = TRUE) {
      collector <- log_open("fit")
      log_calibration_skip(collector, compute_uq, TRUE, n_calib, 30L, "cfg_001")
      gsub("\\s+", " ", log_close(collector)$message)
    }

    ## At the floor control_horizons() holds min_calib_rows to, nine rows,
    ## lowering it to the rows drawn would let the calibration run
    expect_match(remedy(9L),
                 "Fit on more rows, or lower `control_horizons(min_calib_rows = )` to 9 or fewer; the calibration set needs at least 9 rows.",
                 fixed = TRUE)

    ## Below it no value helps, with the applicability domain alone too,
    ## since the floor is min_calib_rows' own
    for (compute_uq in c(TRUE, FALSE)) {
      short <- remedy(8L, compute_uq)
      expect_match(short, "Fit on more rows: the calibration set needs at least 9 rows whatever `min_calib_rows` is.",
                   fixed = TRUE)
      expect_false(grepl("lower", short, fixed = TRUE))
    }

  })

  it("warns skipped once, naming the members, when their prediction intervals could not be built (#145)", {

    ## Real fits of the members, several seconds even without the search
    skip_unless_slow_tier()

    ## A calibration set of 10 passes min_calib_rows = 10, and each member's
    ## UQ unit fails; the members are fitted all the same. No Bayesian
    ## iterations: the search is not what is tested.
    obj <- mfo()
    obj$config$tuning$final_bayesian_iter <- 0L

    local_mocked_bindings(fit_uq = function(...) stop("the forest broke"))

    got <- collect_warnings(
      fit(obj, n_best = 2L, seed = 42L, compute_ad = FALSE,
          control = control_horizons(min_calib_rows = 10L)),
      "."
    )
    w <- got$warnings[vapply(got$warnings, inherits, logical(1), "horizons_warning_skipped")]

    expect_length(w, 1L)
    expect_match(conditionMessage(w[[1]]),
                 "Prediction intervals (UQ) were not computed: the forest broke", fixed = TRUE)
    expect_match(conditionMessage(w[[1]]), "In 2 members", fixed = TRUE)

    expect_identical(got$value$models$results$status, c("success", "success"))
    expect_null(got$value$models$uq)

    log <- got$value$log[got$value$log$verb == "fit" & got$value$log$topic %in% "skipped", ]
    expect_identical(nrow(log), 1L)
    expect_setequal(log$ids[[1]], got$value$models$results$config_id)

  })

  it("leaves cv_above_test NA when the CV-above-test check could not run, and warns skipped once, naming the members", {

    ## Real fits of the members, several seconds even without the search
    skip_unless_slow_tier()

    ## No Bayesian iterations: the search is not what is tested. Verbose, so
    ## the tree reads a cv_above_test that is NA too
    obj <- mfo()
    obj$config$tuning$final_bayesian_iter <- 0L

    tree <- utils::capture.output(got <- collect_warnings(
      fit(obj, n_best = 2L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
          control = control_horizons(min_cv_above_test_rows = 50L, verbose = TRUE)),
      "."
    ))
    res <- got$value$models$results

    expect_false(any(grepl("CV above test", tree, fixed = TRUE)))
    expect_true(any(grepl("Successful: 2 / 2", tree, fixed = TRUE)))
    w   <- got$warnings[vapply(got$warnings, inherits, logical(1), "horizons_warning_skipped")]
    why <- "The CV-above-test check did not run: the test set has"

    expect_identical(res$cv_above_test, c(NA, NA))
    expect_identical(res$cv_above_test_reason, c(NA_character_, NA_character_))
    expect_true(all(vapply(res$warnings, function(x) any(startsWith(x, why)), logical(1))))

    expect_length(w, 1L)
    expect_match(conditionMessage(w[[1]]), why, fixed = TRUE)
    expect_match(conditionMessage(w[[1]]), "In 2 members", fixed = TRUE)

  })

  it("warns substitution once for the draws that fell back to no strata, naming each, with why", {

    ## A cold start with AD on draws three: the train/test split, the
    ## calibration split and the folds. Built before anything is mocked.
    obj <- make_eval_object(n = 60, n_configs = 1)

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

    got <- fit_reports(obj, compute_uq = FALSE, compute_ad = TRUE)
    w   <- got$warnings[got$classes == "horizons_warning_substitution"]

    expect_length(w, 1L)
    msg <- gsub("\\s+", " ", conditionMessage(w[[1]]))
    expect_match(msg, "The stratified draw of the train/test split failed", fixed = TRUE)
    expect_match(msg, "The stratified draw of the calibration split failed", fixed = TRUE)
    expect_match(msg, "The stratified draw of the cross-validation folds failed", fixed = TRUE)
    expect_match(msg, "stratification refused", fixed = TRUE)

    ## The log holds the three, under one substitution row
    log <- got$value$log[got$value$log$verb == "fit" & got$value$log$topic %in% "substitution", ]
    expect_identical(log$n, 3L)

  })

  it("warns substitution once for the draws rsample had too little data to stratify, in its words, and nothing else escapes", {

    ## A cold start on 30 rows with AD on: the split, the calibration split
    ## and the folds each have too few rows for rsample to bin the outcome
    got <- fit_reports(make_eval_object(n = 30, n_configs = 1), compute_uq = FALSE, compute_ad = TRUE)
    w   <- got$warnings[got$classes == "horizons_warning_substitution"]

    expect_true(all(vapply(got$warnings, inherits, logical(1), "horizons_warning")))
    expect_length(w, 1L)
    msg <- gsub("\\s+", " ", conditionMessage(w[[1]]))
    expect_match(msg, "The stratified draw of the train/test split found one stratum in the outcome", fixed = TRUE)
    expect_match(msg, "The stratified draw of the calibration split found one stratum in the outcome", fixed = TRUE)
    expect_match(msg, "The stratified draw of the cross-validation folds found one stratum in the outcome", fixed = TRUE)
    expect_match(msg, "Too little data to stratify", fixed = TRUE)

    log <- got$value$log[got$value$log$verb == "fit" & got$value$log$topic %in% "substitution", ]
    expect_identical(log$n, 3L)

  })

  it("warns quality when its own smallest assessment fold is small", {

    ## 48 fit rows in 6 folds: 8 to assess in each
    obj <- mfo()
    obj$config$tuning$cv_folds <- 6L

    got <- fit_reports(obj, compute_uq = FALSE, compute_ad = FALSE)
    w   <- got$warnings[got$classes == "horizons_warning_quality"]

    expect_length(w, 1L)
    expect_match(conditionMessage(w[[1]]), "The smallest cross-validation fold has 8 rows to assess",
                 fixed = TRUE)

    ## At 3 folds of 16, nothing
    quiet <- fit_reports(mfo(), compute_uq = FALSE, compute_ad = FALSE)
    expect_false("horizons_warning_quality" %in% quiet$classes)

  })

  it("refuses fit rows no more than the folds, once calibration has taken its share", {

    ## 250 rows: 200 in the training part, 40 of them for calibration, so the
    ## folds would be drawn from 160 rows
    obj <- fit250_uq()$obj
    obj$config$tuning$cv_folds <- 170L

    local_mocked_bindings(fit_single_config = function(...) stop("a member was fitted"))

    err <- expect_error(suppressWarnings(fit(obj, n_best = 1L, seed = 42L)),
                        "needs more training rows than folds", class = "horizons_error_input")
    ## The fit rows and the calibration rows make up the training part
    msg      <- gsub("\\s+", " ", conditionMessage(err))
    fit_rows <- as.integer(sub(".*The training part has ([0-9]+) rows.*", "\\1", msg))
    calib    <- as.integer(sub(".*the calibration set ([0-9]+).*", "\\1", msg))
    expect_identical(fit_rows + calib, nrow(rsample::training(obj$evaluation$split)))
    expect_true(calib >= N_CALIB_MIN)

  })

})


describe("fit() - the draw lines and the notes (#91)", {

  it("says the CV folds are unstratified when rsample drew them without strata", {

    ## 40 rows: 32 fit rows, too few for rsample to bin the outcome
    out <- fit_header(make_eval_object(n = 40, n_configs = 1),
                      compute_uq = FALSE, compute_ad = FALSE)

    expect_true("│  CV: 3-fold unstratified" %in% out)
    expect_false(any(grepl("CV: .*stratified on", out)))

  })

  it("says the CV folds are stratified when the strata held", {

    out <- fit_header(make_eval_object(n = 60, n_configs = 1),
                      compute_uq = FALSE, compute_ad = FALSE)

    expect_true("│  CV: 3-fold stratified on SOC" %in% out)

  })

  it("says whether the calibration split stratified, and which capabilities it serves", {

    ## 250 rows: a calibration set of 40, over N_CALIB_MIN
    obj <- make_eval_object(n = 250, n_configs = 1)

    expect_true("│  UQ and AD calibration: 158 fit / 40 calibration, stratified on SOC" %in%
                  fit_header(obj))

    ## With AD alone the holdout used to go unreported
    expect_true("│  AD calibration: 158 fit / 40 calibration, stratified on SOC" %in%
                  fit_header(obj, compute_uq = FALSE, compute_ad = TRUE))

    real_initial_split <- rsample::initial_split

    local_mocked_bindings(
      initial_split = function(data, prop = 3 / 4, strata = NULL, ...) {
        if (!missing(strata)) stop("stratification refused")
        real_initial_split(data, prop = prop, ...)
      },
      .package = "rsample"
    )

    out        <- fit_header(obj, compute_uq = FALSE, compute_ad = TRUE)
    calib_line <- grep("│  AD calibration: ", out, fixed = TRUE)

    expect_match(out[calib_line], "calibration, unstratified$")
    expect_identical(out[calib_line + 1L],
                     "│  Stratified calibration split failed, retrying without strata")

  })

  it("prints the draw and calibration notes inside the tree, under the lines they qualify", {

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

    ## A cold start draws the split itself; 60 rows leave a calibration set
    ## under N_CALIB_MIN
    out <- fit_header(make_eval_object(n = 60, n_configs = 1))

    header     <- grep("┌ fit", out, fixed = TRUE)
    split_line <- grep("│  Split: ", out, fixed = TRUE)
    split_note <- grep("Stratified split failed, retrying without strata", out, fixed = TRUE)
    calib_note <- grep("Calibration set too small (10 < 30). Disabling UQ and AD.", out, fixed = TRUE)
    cv_line    <- grep("│  CV: ", out, fixed = TRUE)
    cv_note    <- grep("Stratified CV failed, retrying without strata", out, fixed = TRUE)

    expect_length(header, 1L)
    expect_identical(out[split_line],
                     "│  Split: 48 train / 12 test (the rows evaluate() holds out at this seed, unstratified)")
    expect_identical(split_note, split_line + 1L)
    expect_identical(calib_note, split_note + 1L)
    expect_identical(out[cv_line], "│  CV: 3-fold unstratified")
    expect_identical(cv_note, cv_line + 1L)
    expect_true(all(c(split_note, calib_note, cv_note) > header))

  })

  it("prints the n_best note inside the tree, under the member count", {

    skip_unless_slow_tier()

    ev <- make_fit_object(n = 60, n_configs = 1)

    out <- fit_header(ev, n_best = 3L, compute_uq = FALSE, compute_ad = FALSE)

    header  <- grep("┌ fit", out, fixed = TRUE)
    members <- grep("│  Fitting top 1 of 1 configurations", out, fixed = TRUE)
    note    <- grep("Requested n_best = 3 but only 1 successful configs available. Using 1.",
                    out, fixed = TRUE)

    expect_length(header, 1L)
    expect_true(members > header)
    expect_identical(note, members + 1L)

  })

})


## =========================================================================
## The progress tree
## =========================================================================

describe("fit() - the progress tree", {

  it("prints each member's result, the counts, the selected member and the runtime", {

    ## Read the fixture before the runner is mocked (helper-memo.R), ranked
    ## so the members run and print in the order below
    obj <- rank_configs_as(mfo(), c("cfg_001", "cfg_002"))

    ## The runner's results for the two members: one that succeeded, flagged CV above test
    ## and warned, and one that failed. The fitted workflow is a stand-in;
    ## nothing past the validator, which does not check its class, reads it.
    members <- list(
      cfg_001 = list(
        config_id = "cfg_001", status = "success", cv_above_test = TRUE,
        cv_above_test_reason = "test RPD 1.100 (95% bootstrap interval [0.900, 1.300], 12 test rows) is below the CV mean RPD 2.000",
        fitted_workflow = "fitted workflow", best_params = tibble::tibble(mtry = 2L, min_n = 5L),
        warm_start = TRUE, start_grid_size = 2L, cv_predictions = NULL,
        test_metrics = tibble::tibble(rmse = 0.512, rrmse = 20.4, rsq_trad = 0.61,
                                      ccc = 0.72, rpd = 1.1, mae = 0.41),
        cv_metrics = tibble::tibble(.metric = c("rmse", "rpd"), mean = c(0.4567, 2.0),
                                    std_err = c(0.0321, 0.1234)),
        uq = NULL, ad = NULL, warnings = "The final fit warned",
        error_message = NA_character_, runtime_secs = 12.34
      ),
      cfg_002 = list(
        config_id = "cfg_002", status = "failed", cv_above_test = NA, cv_above_test_reason = NA_character_,
        fitted_workflow = NULL, best_params = NULL, warm_start = TRUE, start_grid_size = 2L,
        cv_predictions = NULL, test_metrics = NULL, cv_metrics = NULL, uq = NULL, ad = NULL,
        warnings = NULL, error_message = "Warm-start tuning failed: mocked", runtime_secs = 3.4
      )
    )

    local_mocked_bindings(fit_single_config = function(config_row, ...) members[[config_row$config_id]])

    ## The clock reads a minute and a half after the start, so the runtime
    ## line is in minutes
    start <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")
    ticks <- 0L
    clock <- function() {
      ticks <<- ticks + 1L
      if (ticks == 1L) start else start + 90
    }

    run <- function() {
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE,
                             seed = 42L, control = control_horizons(verbose = TRUE))),
        Sys.time = clock, .package = "base"
      )
    }

    expect_snapshot(invisible(run()))

  })

  it("prints each member's block in rank order once every member is in, on the members axis (#60)", {

    ## As above, the members fitted on two daemons, each a task of its own,
    ## run in this session as they are sent (helper-parallel.R); the second
    ## is sent first, so they come in out of rank
    obj <- rank_configs_as(mfo(), c("cfg_001", "cfg_002"))

    members <- list(
      cfg_001 = list(
        config_id = "cfg_001", status = "success", cv_above_test = FALSE, cv_above_test_reason = NA_character_,
        fitted_workflow = "fitted workflow", best_params = tibble::tibble(mtry = 2L, min_n = 5L),
        warm_start = TRUE, start_grid_size = 2L, cv_predictions = NULL,
        test_metrics = tibble::tibble(rmse = 0.512, rrmse = 20.4, rsq_trad = 0.61, ccc = 0.72, rpd = 1.1, mae = 0.41),
        cv_metrics = tibble::tibble(.metric = c("rmse", "rpd"), mean = c(0.4567, 2.0), std_err = c(0.0321, 0.1234)),
        uq = NULL, ad = NULL, warnings = "The final fit warned", error_message = NA_character_, runtime_secs = 12.34
      ),
      cfg_002 = list(
        config_id = "cfg_002", status = "failed", cv_above_test = NA, cv_above_test_reason = NA_character_,
        fitted_workflow = NULL, best_params = NULL, warm_start = TRUE, start_grid_size = 2L,
        cv_predictions = NULL, test_metrics = NULL, cv_metrics = NULL, uq = NULL, ad = NULL,
        warnings = NULL, error_message = "Warm-start tuning failed: mocked", runtime_secs = 3.4
      )
    )

    local_tasks_in_session(2L)
    local_mocked_bindings(
      fit_single_config = function(config_row, ...) members[[config_row$config_id]],
      config_costs      = function(configs, n_rows) as.numeric(seq_len(nrow(configs)))
    )

    lines <- utils::capture.output(suppressWarnings(
      fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
          control = control_horizons(allow_par = TRUE, verbose = TRUE))
    ))
    at <- function(text) grep(text, lines, fixed = TRUE)

    ## The blocks, the header and the summary are printed by the code the
    ## snapshot above holds; what the members axis adds is the order: each
    ## member's line once, in rank order, each block under its own member's
    ## line, and both before the summary
    first   <- at("[1/2] Random Forest")
    second  <- at("[2/2] Cubist")
    test    <- at("Test: RPD = 1.1")
    failed  <- at("FAILED: Warm-start tuning failed: mocked")
    summary <- at("Summary")

    for (line in list(first, second, test, failed, summary)) expect_length(line, 1L)

    expect_lt(first, test)
    expect_lt(test, second)
    expect_lt(second, failed)
    expect_lt(failed, summary)

  })

})


## =========================================================================
## The parallel door: the Parallel line, and isolation turned off
## =========================================================================
## What fit() checks and says at its door before anything is fitted, read
## with the daemons, their reports and the members mocked, as evaluate()'s
## door is (test-evaluate-parallel.R).

describe("fit() - its door on daemons", {

  it("says nothing of memory, gives the Parallel line its daemons, and notes isolation turned off", {

    ## Read the fixture before anything is mocked (helper-memo.R)
    obj <- mfo()

    member <- function(id) list(
      config_id = id, status = "success", cv_above_test = FALSE, cv_above_test_reason = NA_character_,
      fitted_workflow = "fitted workflow", best_params = tibble::tibble(mtry = 2L, min_n = 5L),
      warm_start = TRUE, start_grid_size = 2L, cv_predictions = NULL,
      test_metrics = tibble::tibble(rmse = 0.5, rrmse = 20, rsq_trad = 0.6, ccc = 0.7, rpd = 1.5, mae = 0.4),
      cv_metrics = tibble::tibble(.metric = c("rmse", "rpd"), mean = c(0.45, 2.0), std_err = c(0.03, 0.1)),
      uq = NULL, ad = NULL, warnings = NULL, error_message = NA_character_, runtime_secs = 1
    )

    local_mocked_bindings(
      running_under_load_all = function() FALSE,
      daemon_reports         = matching_daemons,
      check_parallel_backend = function(...) TRUE,
      connected_daemons      = function() 2L,
      fit_single_config      = function(config_row, ...) member(config_row$config_id)
    )

    run <- function(...) {
      out <- utils::capture.output(got <- collect_warnings(
        fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
            control = control_horizons(allow_par = TRUE, workers_per_config = 2L, verbose = TRUE, ...))
      ))
      c(got, list(output = out))
    }

    on    <- run()
    input <- Filter(function(w) inherits(w, "horizons_warning_input"), on$warnings)

    expect_length(input, 0L)
    expect_false(any(grepl("memory", on$value$log$message, fixed = TRUE)))
    expect_identical(grep("Parallel:", on$output, value = TRUE, fixed = TRUE),
                     "│  Parallel: one member at a time on all 2 daemons; longest first. 3 folds on 2 workers run in 2 rounds per tune call.")
    expect_false(any(grepl("isolate = FALSE", on$value$log$message[on$value$log$type == "note"], fixed = TRUE)))

    ## With isolation off the tree says so, and the log notes the model
    off  <- run(isolate = FALSE)
    note <- off$value$log[off$value$log$type == "note" &
                            grepl("isolate = FALSE", off$value$log$message, fixed = TRUE), ]

    expect_identical(grep("Isolated fits:", off$output, value = TRUE, fixed = TRUE),
                     paste0("│  ", isolation_tree_line(obj$config$configs$model, FALSE)))
    expect_identical(nrow(note), 1L)
    expect_identical(note$ids, list("cubist"))

  })

})


## =========================================================================
## check_cv_above_test(): a bootstrap interval for the test RPD (#119, #77)
## =========================================================================

describe("check_cv_above_test()", {

  ## 48 test rows from a healthy fit: the point RPD (2.93) sits below the old
  ## cv_mean - 2 * cv_se band (3.389), but its bootstrap interval reaches the
  ## CV mean, so it is not flagged (#119)
  set.seed(11)
  truth   <- stats::rnorm(48, 15, 3)
  healthy <- truth + stats::rnorm(48, 0, 3 / 3.2)
  cv_119  <- tibble::tibble(.metric = "rpd", mean = 3.627, std_err = 0.119)

  ## A fit far worse than its CV estimate
  set.seed(12)
  poor  <- truth + stats::rnorm(48, 0, 3 / 1.1)
  cv_4  <- tibble::tibble(.metric = "rpd", mean = 4, std_err = 0.1)

  it("does not flag a healthy fit whose point estimate falls below the old band", {

    expect_lt(rpd_vec(truth, healthy), 3.627 - 2 * 0.119)
    expect_false(check_cv_above_test(cv_119, truth, healthy)$cv_above_test)

  })

  it("flags a fit whose whole bootstrap interval lies below the CV mean", {

    out <- check_cv_above_test(cv_4, truth, poor)

    expect_true(out$cv_above_test)
    expect_match(out$reason, "95% bootstrap interval", fixed = TRUE)
    expect_match(out$reason, "48 test rows", fixed = TRUE)
    expect_match(out$reason, "below the CV mean RPD 4.000", fixed = TRUE)

    ## The test RPD leads, then its interval and its rows; the CV mean ends it
    expect_match(out$reason, paste0("^test RPD [0-9.]+ \\(95% bootstrap interval \\[[0-9.]+, [0-9.]+\\], ",
                                    "48 test rows\\) is below the CV mean RPD 4\\.000$"))

  })

  it("takes its minimum number of test rows from min_n", {

    ## Twelve of the poor fit's test rows: flagged at a minimum of 10, not at 20
    expect_true(check_cv_above_test(cv_4, truth[1:12], poor[1:12])$cv_above_test)
    expect_identical(check_cv_above_test(cv_4, truth[1:12], poor[1:12], min_n = 20L)$cv_above_test, NA)

  })

  it("draws its bootstrap from the stream it is given, which the member's cv_above_test stage seeds", {

    ## The stage's stream gives one interval whatever the caller's, the
    ## L'Ecuyer-CMRG kind a parallel worker runs included; another root gives
    ## another. fit_single_config() runs the check in this stage
    ## (test-fit-single-config.R).
    in_stage <- function(root) {
      with_unit_seed(root, c("fit", "cfg", "cv_above_test"), check_cv_above_test(cv_4, truth, poor))
    }

    first  <- withr::with_seed(1, in_stage(7L))
    second <- withr::with_seed(2, in_stage(7L))
    worker <- withr::with_seed(3, .rng_kind = "L'Ecuyer-CMRG", in_stage(7L))
    other  <- withr::with_seed(1, in_stage(8L))

    expect_true(first$cv_above_test)
    expect_identical(second, first)
    expect_identical(worker, first)
    expect_false(identical(other$reason, first$reason))

    ## Outside a stage, the stream decides
    expect_identical(withr::with_seed(9, check_cv_above_test(cv_4, truth, poor)),
                     withr::with_seed(9, check_cv_above_test(cv_4, truth, poor)))
    expect_false(identical(withr::with_seed(9, check_cv_above_test(cv_4, truth, poor))$reason,
                           withr::with_seed(10, check_cv_above_test(cv_4, truth, poor))$reason))

  })

  it("scores a bootstrap resample of tied test outcomes as an RPD of 0", {

    ## Eight of ten outcomes tie, so about one resample in ten draws only the
    ## tied rows: its SD is 0 while its RMSE is not, and its RPD is 0, which
    ## then sets the interval's lower bound. Every error is 1 and no
    ## resample's SD reaches 2.2, so the whole interval lies below 4 whatever
    ## the draws.
    tied <- c(rep(5, 8), 6, 9)

    out <- check_cv_above_test(cv_4, tied, tied + c(1, -1, 1, -1, 1, -1, 1, -1, 1, -1))

    expect_true(out$cv_above_test)
    expect_match(out$reason, "95% bootstrap interval [0.000, ", fixed = TRUE)

  })

  it("scores a bootstrap resample with no error as an infinite RPD", {

    ## Nine of ten predictions are exact, so about a third of the resamples
    ## draw only those: their RMSE is 0 and their RPD infinite. The tenth is
    ## off by 30, so every other resample's RMSE is at least 9.4 and no
    ## resample's SD reaches 14.3: their RPDs are all below the CV mean of 4,
    ## whatever the draws, and only the infinite ones set the interval's upper
    ## bound above it, so the fit is not flagged
    t10 <- c(5, 8, 11, 14, 17, 20, 23, 26, 29, 32)
    p10 <- t10 + c(rep(0, 9), 30)
    out <- NULL

    expect_no_error(out <- withr::with_seed(1, check_cv_above_test(cv_4, t10, p10)))
    expect_false(out$cv_above_test)

  })

  ## Thirty test rows inside [0, 30] predicted well, and two extremes far
  ## outside predicted badly
  set.seed(13)
  t_fenced <- c(stats::runif(30, 1, 29), 80, -40)
  p_fenced <- c(t_fenced[1:30] + stats::rnorm(30, 0, 0.5), 15, 15)
  fences   <- c(lower = 0, upper = 30)

  it("compares within the fences when the rows were trimmed", {

    out <- check_cv_above_test(cv_4, t_fenced, p_fenced, response_fences = fences)

    expect_false(out$cv_above_test)
    expect_true(is.na(out$reason))

  })

  it("says the comparison was within the fences when it flags", {

    out <- check_cv_above_test(cv_4, t_fenced, rep(15, 32), response_fences = fences)

    expect_true(out$cv_above_test)
    expect_match(out$reason, "30 test rows of 32 within the training fences [0, 30]",
                 fixed = TRUE)

  })

  ## A check that cannot run leaves cv_above_test NA, not FALSE, with why; the
  ## reason stays the record of a TRUE flag
  cannot_run <- function(out, cause) {
    expect_identical(out$cv_above_test, NA)
    expect_identical(out$reason, NA_character_)
    expect_identical(out$cause, cause)
  }

  it("does not run with too few test rows to bootstrap, and says so", {

    cannot_run(check_cv_above_test(cv_4, truth[1:5], poor[1:5]),
               "the test set has 5 usable rows, fewer than the 10 it bootstraps from (`min_cv_above_test_rows`)")

    cannot_run(check_cv_above_test(cv_4, truth[1], poor[1]),
               "the test set has 1 usable row, fewer than the 10 it bootstraps from (`min_cv_above_test_rows`)")

    cannot_run(check_cv_above_test(cv_4, t_fenced, rep(15, 32), response_fences = c(lower = 100, upper = 200)),
               paste0("the test set has 0 usable rows of 32 within the training fences [100, 200], ",
                      "fewer than the 10 it bootstraps from (`min_cv_above_test_rows`)"))

  })

  it("does not run when the test outcomes are constant, and says so", {

    cannot_run(check_cv_above_test(cv_4, rep(5, 20), stats::rnorm(20, 5)),
               "the test outcomes are constant, so their RPD says nothing about the fit")

  })

  it("does not run without a finite CV RPD, and says so", {

    no_rpd <- tibble::tibble(.metric = "rmse", mean = 1, std_err = 0.1)
    na_rpd <- tibble::tibble(.metric = "rpd", mean = NA_real_, std_err = NA_real_)

    for (cv in list(no_rpd, na_rpd)) {
      cannot_run(check_cv_above_test(cv, truth, poor),
                 "there is no finite cross-validated RPD to compare the test RPD with")
    }

  })

  it("does not run when the test RPD is not finite, and says so", {

    local_mocked_bindings(rpd_vec = function(...) NaN)

    cannot_run(check_cv_above_test(cv_4, truth, poor), "the test RPD is not finite")

  })

})


## =========================================================================
## format_test_coverage(): the console line for measured coverage (#118)
## =========================================================================

describe("format_test_coverage()", {

  it("reports the measured coverage, the row count and the nominal level", {

    uq <- list(level_default = 0.9, test_coverage = 0.875, n_test = 48L,
               test_mean_width = 3.0412)

    expect_identical(
      format_test_coverage(uq),
      "UQ coverage: 87.5% on 48 held-out test rows (nominal 90%, mean width 3.04)"
    )

  })

  it("says the coverage was not measured when it is missing", {

    expect_match(format_test_coverage(list(level_default = 0.9)),
                 "not measured (nominal 90%)", fixed = TRUE)
    expect_match(format_test_coverage(list(level_default = 0.9, test_coverage = NA_real_)),
                 "not measured", fixed = TRUE)

  })

})


## ---------------------------------------------------------------------------
## fit() - each fold's prep, built once for the call
## ---------------------------------------------------------------------------

## elastic_net and plsr on one correlation prep (plsr bounds num_comp, so the
## training part's too), evaluated and ranked so both are members
build_shared_prep_eval <- function() {
  obj <- make_eval_object(n = 60, n_wn = 30, n_configs = 2)
  obj$config$configs <- tibble::tibble(
    config_id         = c("cfg_enet", "cfg_plsr"),
    model             = c("elastic_net", "plsr"),
    transformation    = "none",
    preprocessing     = "snv",
    feature_selection = "correlation"
  )
  obj$config$tuning$final_bayesian_iter <- 0L
  suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = FALSE)))
}
shared_prep_eval <- function() memo_fixture("shared_prep_eval", build_shared_prep_eval)

describe("fit() - each fold's prep built once for the call", {

  it("builds each fold prep its members read once, and each member fits as it does alone", {

    skip_unless_slow_tier()

    ev   <- shared_prep_eval()
    real <- fit_single_config
    args <- list()
    kept <- list()

    local_mocked_bindings(fit_single_config = function(...) {
      call   <- list(...)
      member <- real(...)
      args[[call$config_row$config_id]] <<- call
      kept[[call$config_row$config_id]] <<- member
      member
    })

    real_prep <- prep_fold_entry
    built     <- character(0)
    local_mocked_bindings(prep_fold_entry = function(unit, ...) {
      built <<- c(built, unit$name)
      real_prep(unit, ...)
    })

    ft <- suppressWarnings(fit(ev, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                               control = control_horizons(verbose = FALSE)))

    ## The correlation prep's three folds and its training part, once for
    ## both members, named under fit()
    expect_length(built, 4L)
    expect_identical(anyDuplicated(built), 0L)
    expect_setequal(names(args), c("cfg_enet", "cfg_plsr"))
    expect_true(all(ft$models$results$status == "success"))

    ## Each member, fitted on its own on the same folds, preps its own with
    ## fit()'s code and fits the same
    fields <- c("status", "best_params", "cv_predictions", "test_metrics", "cv_metrics", "warnings",
                "error_message", "warm_start", "start_grid_size")
    built  <- character(0)

    for (id in names(args)) {
      alone <- do.call(real, utils::modifyList(args[[id]], list(fold_entries = NULL)))
      expect_identical(alone[fields], kept[[id]][fields], label = id)
    }

    expect_length(built, 7L)

  })

})

describe("fit() - its fold preparations on the daemons", {

  it("says once, on the log and the tree, that daemons without the dispatcher lose the order and the cancellation of its fold preparations (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ev <- shared_prep_eval()
    local_test_daemons(2, dispatcher = FALSE)

    out <- utils::capture.output(got <- collect_warnings(with_deadline(
      fit(ev, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
          control = control_horizons(allow_par = TRUE, workers_per_config = 2L, verbose = TRUE)),
      120
    ), class = "horizons_warning_input"))

    expect_length(got$warnings, 1L)
    msg <- gsub("\\s+", " ", conditionMessage(got$warnings[[1]]))
    expect_match(msg, "set with `dispatcher = FALSE`, so `fit()` cannot start the longest fold preparations first",
                 fixed = TRUE)
    expect_true(any(grepl("Parallel: one member at a time on all 2 daemons (no dispatcher); longest first.", out, fixed = TRUE)))
    expect_identical(got$value$models$results$status, "success")

  })

  it("stops naming the members still to fit when no daemon is left for its fold preparations (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## Two members on seven fold preparations (rf on PCA, which bounds mtry,
    ## and elastic_net on correlation), and two daemons that exit after two
    ## tasks each: the check at the door takes one of each, two preparations
    ## the others, and the five left have no daemon. Both members are still
    ## to fit.
    obj <- make_fit_object(n = 60, n_configs = 2, models = c("rf", "elastic_net"),
                           feature_selection = c("pca", "correlation"))
    local_test_daemons(2, maxtasks = 2)

    err <- expect_error(
      with_deadline(suppressWarnings(fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                         control = control_horizons(allow_par = TRUE, verbose = FALSE))), 60),
      class = "horizons_error_no_daemons"
    )

    expect_s3_class(err, "horizons_error_systemic")
    expect_identical(nrow(err$results), 0L)

    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "No mirai daemon is connected, so `fit()` stopped with 2 members still to fit.", fixed = TRUE)

  })

})


describe("the weight budget through evaluate() and fit()", {

  it("reaches every mlp configuration and member, each capped within it, and each verb's log says so", {

    skip_if_not_installed("nnet")

    ## Two predictors past the raw step's trim, so a budget of 20 weights
    ## holds 4 hidden units of mlp's 1 to 10
    obj <- make_eval_object(n = 60, n_configs = 1)
    obj$config$configs$model      <- "mlp"
    obj$config$configs$config_id  <- "cfg_mlp"
    obj$config$tuning$max_weights <- 20

    note <- "The weight budget capped hidden_units at 4, below the range's 10"

    evaluated <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = FALSE)))

    expect_identical(status_of(evaluated$evaluation), "success")
    expect_lte(chosen_params(evaluated$evaluation)$hidden_units, 4)
    expect_identical(evaluated$evaluation$scoring$settings$max_weights, 20)

    logged <- evaluated$log[evaluated$log$verb == "evaluate" & grepl(note, evaluated$log$message, fixed = TRUE), ]
    expect_identical(nrow(logged), 1L)
    expect_identical(logged$type, "note")
    expect_identical(logged$ids[[1]], "cfg_mlp")

    ## fit() reads the same budget: its member's range is capped by it, and
    ## its log says so too
    fitted <- suppressWarnings(fit(evaluated, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                   control = control_horizons(verbose = FALSE)))

    expect_identical(fitted$models$results$status, "success")
    expect_lte(fitted$models$results$best_params[[1]]$hidden_units, 4L)
    expect_true(any(fitted$log$verb == "fit" & fitted$log$type == "note" &
                      grepl(note, fitted$log$message, fixed = TRUE)))

  })

})
