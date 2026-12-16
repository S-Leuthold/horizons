## ---------------------------------------------------------------------------
## Tests: fit() and the outcome's rows and range
## ---------------------------------------------------------------------------
## fit() with rows that have no measured outcome (#67), with a response bound
## (#68), and after evaluate()'s response trim (#77, #137). Each block builds
## its own objects; make_fit_object() is in helper-fixtures.R, and the shared
## fit fixtures stay in test-pipeline-fit.R.


## =========================================================================
## NA-outcome rows are dropped before Split F (#67)
## =========================================================================
## evaluate() drops rows whose outcome is NA. fit() used to split the
## unfiltered table, so its partition was over a different frame and the
## NA-outcome rows reached the fit.

describe("fit() - NA-outcome rows (#67)", {

  obj <- make_fit_object(n = 60, n_configs = 1, seed = 42, n_na = 6L)
  obj$config$tuning$final_bayesian_iter <- 0L

  na_ids <- obj$data$analysis$sample_id[is.na(obj$data$analysis$SOC)]

  ## One verbose run, keeping the console tree for the drop report.
  out <- utils::capture.output(
    r <- suppressWarnings(
      fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
    )
  )

  it("keeps NA-outcome rows out of Split F and the row index", {

    expect_length(na_ids, 6L)
    expect_false(any(na_ids %in% r$evaluation$split$data$sample_id))
    expect_false(anyNA(r$evaluation$split$data$SOC))
    expect_false(any(na_ids %in% unique(r$models$cv_predictions$sample_id)))

  })

  it("scores on the frame evaluate() split", {

    expect_identical(r$evaluation$split, obj$evaluation$split)
    expect_identical(rebuild_split(r)$split$data,
                     obj$data$analysis[!is.na(obj$data$analysis$SOC), , drop = FALSE])

  })

  it("reports the rows it dropped in the console tree", {

    expect_true(any(grepl("Dropped 6 rows with NA outcome", out, fixed = TRUE)))

  })

})


describe("fit() - NA-outcome rows with UQ on (#67)", {

  ## n = 300 with 40 NA outcomes leaves 260 modeled rows, enough for the
  ## calibration split to clear N_CALIB_MIN.
  obj <- make_fit_object(n = 300, n_configs = 1, seed = 42, n_na = 40L)
  obj$config$tuning$final_bayesian_iter <- 0L

  r <- suppressWarnings(
    fit(obj, n_best = 1L, compute_uq = TRUE, compute_ad = FALSE, seed = 42L)
  )

  analysis  <- obj$data$analysis
  test_ids  <- rsample::testing(r$evaluation$split)$sample_id
  fit_ids   <- unique(r$models$cv_predictions$sample_id)
  calib_ids <- setdiff(rsample::training(r$evaluation$split)$sample_id, fit_ids)

  it("calibrates UQ on the rows left between the fit rows and the test part", {

    expect_false(is.null(r$models$uq))
    expect_equal(r$models$uq[[1]]$n_calib, length(calib_ids))
    expect_equal(length(test_ids) + length(fit_ids) + length(calib_ids), 260L)

  })

  it("puts no NA outcome in any partition", {

    outcome_of <- function(ids) analysis$SOC[match(ids, analysis$sample_id)]

    expect_false(anyNA(outcome_of(test_ids)))
    expect_false(anyNA(outcome_of(calib_ids)))
    expect_false(anyNA(outcome_of(fit_ids)))

  })

  it("takes the response bound over the fit rows alone, never the calibration rows (#68)", {

    ## The largest calibration outcome raised above every other, in the
    ## table and in evaluate()'s split, which keeps it in the top quartile's
    ## stratum, so every partition is drawn as it was
    top    <- calib_ids[which.max(analysis$SOC[match(calib_ids, analysis$sample_id)])]
    higher <- max(analysis$SOC, na.rm = TRUE) + 1
    raised <- obj
    raised$data$analysis$SOC[analysis$sample_id %in% top] <- higher
    raised$evaluation$split$data$SOC[raised$evaluation$split$data$sample_id %in% top] <- higher

    rr <- suppressWarnings(fit(raised, n_best = 1L, compute_uq = TRUE, compute_ad = FALSE, seed = 42L))

    outcome_of <- function(ids) raised$data$analysis$SOC[match(ids, raised$data$analysis$sample_id)]
    fit_rows   <- unique(rr$models$cv_predictions$sample_id)
    calib_rows <- setdiff(rsample::training(rr$evaluation$split)$sample_id, fit_rows)

    ## Precondition: the partitions held, and a calibration row's outcome
    ## lies above every fit row's, so a bound that read it would differ
    expect_setequal(calib_rows, calib_ids)
    expect_gt(max(outcome_of(calib_rows)), max(outcome_of(fit_rows)))

    expect_identical(rr$models$response_bound, compute_response_bound(outcome_of(fit_rows), outcome_range_setting(raised)))

  })

})


## =========================================================================
## response_bound is taken over the rows the final models are fit on (#68)
## =========================================================================

describe("fit() - response_bound (#68)", {

  ## A whole-table bound and a training-row bound differ when the object's
  ## largest outcome is held out. fit() starts cold here, drawing the split
  ## evaluate() would (#45); the largest outcome that split holds out is
  ## raised above every other, which keeps it in the top quartile's stratum,
  ## so the split is drawn as it was.
  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L

  held_out <- rsample::testing(suppressWarnings(draw_eval_split(obj$data$analysis, "SOC", 12L, obj$config$tuning$cv_folds))$split)$sample_id
  top_test <- which(obj$data$analysis$sample_id %in% held_out)
  top_test <- top_test[which.max(obj$data$analysis$SOC[top_test])]
  obj$data$analysis$SOC[top_test] <- max(obj$data$analysis$SOC) + 1

  r <- suppressWarnings(
    fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 12L)
  )

  it("equals the largest fit-row outcome times RESPONSE_BOUND_MARGIN", {

    soc      <- obj$data$analysis$SOC
    fit_rows <- obj$data$analysis$sample_id %in% unique(r$models$cv_predictions$sample_id)

    ## Precondition: the fixture discriminates
    expect_gt(max(soc), max(soc[fit_rows]))

    expect_equal(r$models$response_bound,
                 max(soc[fit_rows]) * RESPONSE_BOUND_MARGIN)

  })

  it("reaches each member before it runs, the bound its test and training metrics are scored under, in this session and in a task of its own, and none with the bound off", {

    handed <- function(...) {
      seen <- list()
      local_mocked_bindings(fit_single_config = function(config_row, ..., response_bound, split_F) {
        seen <<- c(seen, list(response_bound))
        ## Counted under the bound, NA without it, as a member scores
        counts <- if (is.null(response_bound)) c(test = NA_integer_, train = NA_integer_) else c(test = 0L, train = 0L)
        mock_member(config_row$config_id, n_bounded = counts, split_F = split_F)
      })
      got <- suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 12L, ...))
      list(seen = seen, bound = got$models$response_bound)
    }

    in_session <- handed()
    expect_identical(in_session$seen, list(r$models$response_bound))
    expect_identical(in_session$bound, r$models$response_bound)

    local_tasks_in_session(2L)
    as_task <- handed(control = control_horizons(allow_par = TRUE))
    expect_identical(as_task$seen, list(r$models$response_bound))

    ## Off: no bound reaches the member, and the bound is recorded still
    off <- handed(control = control_horizons(response_bound = FALSE))
    expect_identical(off$seen, list(NULL))
    expect_identical(off$bound, r$models$response_bound)

  })

})


## =========================================================================
## evaluate()'s response trim is reused, not recomputed (#77)
## =========================================================================
## validate(remove_outliers = "response") no longer removes rows; evaluate()
## trims the training rows outside fences from its training partition and
## records them. fit() leaves out exactly those rows, on both paths, and
## scores on the untrimmed test rows.

describe("fit() - evaluate()'s response trim (#77)", {

  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$data$analysis$SOC[c(1:4, 31:34)] <- c(20, 25, 30, 35, -15, -20, -25, -30)
  ## The low extremes are negative, so the outcome is signed (#76)
  obj$config$outcome_range <- c(-Inf, Inf)
  obj$config$tuning$final_bayesian_iter <- 0L

  utils::capture.output(
    v <- suppressWarnings(validate(obj, remove_outliers = "response"))
  )

  ev      <- suppressWarnings(evaluate(v, prune = FALSE, seed = 307L))
  trimmed <- ev$evaluation$response_trim$trimmed_ids

  ## What fit() hands its member, without tuning: the split, the rows it fits
  ## on, the console tree and the warnings (kept, and muffled, so none
  ## reaches the reporter).
  seen_by_fit <- function(x, verbose = FALSE) {

    seen   <- NULL
    caught <- list()

    out <- utils::capture.output(
      withCallingHandlers(
        testthat::with_mocked_bindings(
          tryCatch(
            fit(x, compute_uq = FALSE, compute_ad = FALSE, seed = 307L, control = control_horizons(verbose = verbose)),
            horizons_error_all_members_failed = function(e) NULL
          ),
          fit_single_config = function(...) {
            args <- list(...)
            seen <<- list(split = args$split_F, train = args$train_data)
            mock_member(args$config_row$config_id, status = "failed", runtime_secs = 0)
          },
          .package = "horizons"
        ),
        warning = function(w) {
          caught[[length(caught) + 1L]] <<- w
          invokeRestart("muffleWarning")
        }
      )
    )

    c(seen, list(out = out, warnings = caught))

  }

  warm <- seen_by_fit(ev, verbose = TRUE)

  it("fits without the rows evaluate() trimmed, and scores on its untrimmed test rows", {

    expect_gt(length(trimmed), 0)
    expect_false(any(trimmed %in% warm$train$sample_id))
    expect_identical(warm$train$sample_id,
                     rsample::training(ev$evaluation$split)$sample_id)
    expect_identical(rsample::testing(warm$split)$sample_id,
                     rsample::testing(ev$evaluation$split)$sample_id)

  })

  it("says so in its tree", {

    expect_true(any(grepl(paste0("Response outliers: ", length(trimmed), " of ",
                                 ev$evaluation$response_trim$n_training,
                                 " training rows trimmed"),
                          warm$out, fixed = TRUE)))

  })

  it("trims the same rows on a cold start, through the same helper", {

    cold <- seen_by_fit(v)

    expect_identical(cold$train$sample_id, warm$train$sample_id)
    expect_identical(rsample::testing(cold$split)$sample_id,
                     rsample::testing(warm$split)$sample_id)

    ## The cold start's record is evaluate()'s
    record <- suppressWarnings(cold_start_evaluation(v, NULL, 307L))

    expect_identical(record$evaluation$response_trim, ev$evaluation$response_trim)
    expect_identical(record$evaluation$split$data, ev$evaluation$split$data)
    expect_identical(record$evaluation$split$in_id, ev$evaluation$split$in_id)

  })

  it("refuses the split once the record of its trimmed rows is gone", {

    ## The request goes too, so the trim-request check (#137) passes and the
    ## split check is the one that refuses
    no_record <- ev
    no_record$evaluation["response_trim"] <- list(NULL)
    no_record$validation$outliers["response_trim"] <- list(NULL)

    expect_error(
      suppressWarnings(fit(no_record, compute_uq = FALSE, compute_ad = FALSE)),
      "does not index the rows this object models",
      class = "horizons_error_input"
    )

  })

  f <- suppressWarnings(
    fit(ev, compute_uq = FALSE, compute_ad = FALSE, seed = 307L)
  )

  it("fits and scores end to end on the trimmed split", {

    expect_s3_class(f, "horizons_fit")
    expect_false(any(trimmed %in% unique(f$models$cv_predictions$sample_id)))
    expect_setequal(unique(f$models$cv_predictions$sample_id),
                    rsample::training(ev$evaluation$split)$sample_id)
    expect_true(is.finite(metric_of(f$models, "rmse")))

  })

  it("sets the response bound over the fit rows and the trimmed rows", {

    ## The trimmed rows are training-partition rows: a bound below a value
    ## observed there would clamp the extremes the trim set aside.
    analysis <- obj$data$analysis
    fit_soc  <- analysis$SOC[match(unique(f$models$cv_predictions$sample_id), analysis$sample_id)]
    trim_soc <- analysis$SOC[match(trimmed, analysis$sample_id)]

    expect_gt(max(trim_soc), max(fit_soc))
    expect_equal(f$models$response_bound,
                 compute_response_bound(c(fit_soc, trim_soc), c(-Inf, Inf)))

  })

  it("says in summary() that the split's training part was trimmed", {

    out <- format(summary(f))

    expect_true(paste0(printed_field("", ""), length(trimmed), " training rows trimmed as response outliers") %in% out)
    expect_false(any(grepl("trimmed as response outliers", format(f), fixed = TRUE)))

  })

  ## What fit() hands its member with UQ on, whose calibration set is drawn
  ## from the untrimmed training part: the fit rows, the calibration rows
  ## and the folds
  rows_handed <- function(control) {

    seen <- NULL

    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(fit(ev, n_best = 1L, compute_uq = TRUE, compute_ad = FALSE, seed = 307L,
                             control = control)),
        horizons_error_all_members_failed = function(e) NULL
      ),
      fit_single_config = function(...) {
        args <- list(...)
        seen <<- list(train = args$train_data, calib = args$calib_data, folds = args$cv_resamples)
        mock_member(args$config_row$config_id, status = "failed", runtime_secs = 0)
      },
      .package = "horizons"
    )

    seen

  }

  it("hands a member on the members axis the rows and folds it has in this session, the trimmed rows calibrating and never fitting (#60)", {

    ## At 60 rows the calibration set holds 9 rows, a trimmed one among them
    session <- rows_handed(control_horizons(min_calib_rows = 9))

    ## A members-axis task rebuilds its rows from what it carries
    ## (member_payload(), rebuild_resamples()), run here as it is sent
    local_tasks_in_session(2L)
    task <- rows_handed(control_horizons(min_calib_rows = 9, allow_par = TRUE))

    expect_true(any(trimmed %in% session$calib$sample_id))

    expect_identical(task$train, session$train)
    expect_identical(task$calib, session$calib)
    expect_identical(lapply(task$folds$splits, rsample::analysis), lapply(session$folds$splits, rsample::analysis))
    expect_identical(lapply(task$folds$splits, rsample::assessment), lapply(session$folds$splits, rsample::assessment))

    ## The out-of-fold predictions are made on the folds' assessment rows,
    ## so no trimmed row reaches them
    held_out <- unlist(lapply(task$folds$splits, function(s) rsample::assessment(s)$sample_id))

    expect_false(any(trimmed %in% task$train$sample_id))
    expect_false(any(trimmed %in% held_out))

  })

})


## =========================================================================
## A trim request changed after evaluate() is refused, not ignored (#137)
## =========================================================================
## validate() writes its request on an evaluated object without resetting
## the evaluation, and fit() reuses the trim evaluate() applied rather than
## reading the request. A request that differs from that trim never reached
## the fit, silently; fit() now refuses it before anything is fitted.

describe("fit() - a trim request changed after evaluate() (#137)", {

  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$data$analysis$SOC[c(1:4, 31:34)] <- c(20, 25, 30, 35, -15, -20, -25, -30)
  ## The low extremes are negative, so the outcome is signed (#76)
  obj$config$outcome_range <- c(-Inf, Inf)
  obj$config$tuning$final_bayesian_iter <- 0L

  quiet_validate <- function(x, ...) {

    utils::capture.output(out <- suppressWarnings(validate(x, ...)))
    out

  }

  quiet_evaluate <- function(x) {

    suppressWarnings(evaluate(x, prune = FALSE, seed = 307L))

  }

  untrimmed <- quiet_evaluate(obj)
  trimmed   <- quiet_evaluate(quiet_validate(obj, remove_outliers = "response"))

  ## fit()'s refusal, with its message stripped of styling; NULL if it fitted
  refusal <- function(x) {

    cnd <- rlang::catch_cnd(
      suppressWarnings(fit(x, compute_uq = FALSE, compute_ad = FALSE, seed = 307L)),
      classes = "horizons_error_input"
    )

    if (is.null(cnd)) return(NULL)

    list(cnd = cnd, message = cli::ansi_strip(conditionMessage(cnd)))

  }

  it("refuses a trim requested after evaluate()", {

    late <- refusal(quiet_validate(untrimmed, remove_outliers = "response"))

    expect_s3_class(late$cnd, "horizons_error_input")
    expect_match(late$message, "requests a trim of SOC at 1.5 x IQR", fixed = TRUE)
    expect_match(late$message, "applied none", fixed = TRUE)
    expect_match(late$message, "Re-run `evaluate()` to apply the current request", fixed = TRUE)

  })

  it("refuses a trim dropped after evaluate()", {

    dropped <- refusal(quiet_validate(trimmed))

    expect_s3_class(dropped$cnd, "horizons_error_input")
    expect_match(dropped$message, "applied a trim of SOC at 1.5 x IQR", fixed = TRUE)
    expect_match(dropped$message, "now requests none", fixed = TRUE)

    ## The cheap way back is offered first, and it works
    expect_match(dropped$message,
                 'validate(x, remove_outliers = "response", response_threshold = 1.5)',
                 fixed = TRUE)
    expect_match(dropped$message, "Or re-run `evaluate()`", fixed = TRUE)

    restored <- quiet_validate(quiet_validate(trimmed), remove_outliers = "response",
                               response_threshold = 1.5)

    expect_null(refusal(restored))

  })

  it("refuses a request at another threshold", {

    ## fit() reuses the recorded rows; fences recomputed at the new threshold
    ## would trim others, so the request used to be ignored
    other <- refusal(quiet_validate(trimmed, remove_outliers = "response",
                                    response_threshold = 3))

    expect_s3_class(other$cnd, "horizons_error_input")
    expect_match(other$message, "threshold is 3 x IQR; `evaluate()` trimmed at 1.5 x IQR",
                 fixed = TRUE)

  })

  it("refuses a request for another outcome at the door, and one for another method by name", {

    ## configure() clears the request, so only an edited object carries one
    ## for another outcome: the door validator refuses it, as an object the
    ## verbs could not have written
    other_outcome <- trimmed
    other_outcome$validation$outliers$response_trim$outcome <- "pH"

    err <- expect_error(
      fit(other_outcome, compute_uq = FALSE, compute_ad = FALSE, seed = 307L),
      class = "horizons_error_validation"
    )
    expect_true(any(grepl("response-trim request is for pH, but the object models SOC",
                          err$findings, fixed = TRUE)))

    ## Another method for the same outcome is a request validate() can write,
    ## so fit() refuses it against the trim evaluate() applied
    other_method <- trimmed
    other_method$validation$outliers$response_trim$method <- "mad"

    out <- refusal(other_method)

    expect_s3_class(out$cnd, "horizons_error_input")
    expect_match(out$message, "method is \"mad\"; `evaluate()` used \"iqr\"", fixed = TRUE)
    expect_no_match(out$message, "threshold is", fixed = TRUE)

  })

  it("compares a trim that drew no fences by the request it ran for", {

    ## Most outcomes equal: the training partition's IQR is zero, so
    ## evaluate() records a skipped trim and trims nothing
    flat <- make_eval_object(n = 60, n_configs = 1)
    flat$data$analysis$SOC[1:48] <- 2
    flat$config$tuning$final_bayesian_iter <- 0L

    skipped <- quiet_evaluate(quiet_validate(flat, remove_outliers = "response"))

    expect_identical(skipped$evaluation$response_trim$skipped, "zero_iqr")
    expect_null(check_trim_request(skipped))

    ## The record says a trim was requested; a request withdrawn since does
    ## not match it
    withdrawn <- refusal(quiet_validate(skipped))

    expect_s3_class(withdrawn$cnd, "horizons_error_input")
    expect_match(withdrawn$message, "no fences could be drawn, so it trimmed no rows",
                 fixed = TRUE)

  })

  it("fits as before when the request matches", {

    skip_unless_slow_tier()

    ## validate() run again with the same request, and with none on an
    ## evaluation that trimmed nothing
    same <- quiet_validate(trimmed, remove_outliers = "response")

    expect_null(check_trim_request(same))
    expect_null(check_trim_request(quiet_validate(untrimmed)))

    f_before <- suppressWarnings(fit(trimmed, compute_uq = FALSE, compute_ad = FALSE, seed = 307L))
    f_same   <- suppressWarnings(fit(same, compute_uq = FALSE, compute_ad = FALSE, seed = 307L))

    expect_s3_class(f_same, "horizons_fit")
    expect_identical(metric_of(f_same$models, "rmse"), metric_of(f_before$models, "rmse"))
    expect_setequal(unique(f_same$models$cv_predictions$sample_id),
                    rsample::training(trimmed$evaluation$split)$sample_id)

  })

})


## =========================================================================
## The conformal calibration pool is the untrimmed training part (#77)
## =========================================================================
## Split conformal needs calibration rows exchangeable with the rows it will
## be asked about, extremes included. A pool trimmed of them undercovered,
## silently. The pool is the untrimmed training part (the trimmed rows are
## training rows, never test rows); the trimmed rows are dropped from the fit
## rows only.

describe("fit() - calibration after a response trim (#77)", {

  ## n = 250, so the calibration set clears N_CALIB_MIN, with twenty extreme
  ## labels, so some trimmed rows land in it at this seed
  obj <- make_eval_object(n = 250, n_configs = 1)
  extreme <- c(1:10, 101:110)
  obj$data$analysis$SOC[extreme] <- c(seq(20, 38, by = 2), seq(-20, -38, by = -2))
  ## The low extremes are negative, so the outcome is signed (#76)
  obj$config$outcome_range <- c(-Inf, Inf)

  utils::capture.output(
    v <- suppressWarnings(validate(obj, remove_outliers = "response"))
  )

  seen <- NULL

  testthat::with_mocked_bindings(
    tryCatch(
      suppressWarnings(fit(v, compute_uq = TRUE, compute_ad = TRUE, seed = 307L)),
      horizons_error_all_members_failed = function(e) NULL
    ),
    fit_single_config = function(...) {
      args <- list(...)
      seen <<- list(split = args$split_F, train = args$train_data,
                    calib = args$calib_data, fences = args$response_fences)
      mock_member(args$config_row$config_id, status = "failed", runtime_secs = 0)
    },
    .package = "horizons"
  )

  record  <- suppressWarnings(cold_start_evaluation(v, NULL, 307L))$evaluation
  trimmed <- record$response_trim$trimmed_ids

  train_ids <- seen$train$sample_id
  calib_ids <- seen$calib$sample_id
  test_ids  <- rsample::testing(seen$split)$sample_id

  it("draws calibration rows from the trimmed rows too, and never fits on one", {

    expect_gt(length(trimmed), 0)
    expect_gt(sum(trimmed %in% calib_ids), 0)
    expect_false(any(trimmed %in% train_ids))

  })

  it("keeps calibration, fit and test rows apart, and takes nothing from the test part", {

    expect_length(intersect(calib_ids, train_ids), 0L)
    expect_length(intersect(calib_ids, test_ids), 0L)
    expect_length(intersect(train_ids, test_ids), 0L)

    ## The pool is the untrimmed training partition: the split's training
    ## part plus the trimmed rows, every one of them either calibrating or
    ## fitting, trimmed rows only calibrating
    pool <- c(rsample::training(seen$split)$sample_id, trimmed)

    expect_setequal(c(calib_ids, train_ids, trimmed[!trimmed %in% calib_ids]), pool)

  })

  it("passes the trim's fences to the CV-above-test check", {

    expect_equal(seen$fences,
                 c(lower = record$response_trim$lower, upper = record$response_trim$upper))

  })

})


## =========================================================================
## The stored metrics are scored on the predictions predict() delivers
## =========================================================================
## A log-scale outcome and one test row far outside the training spectra
## (make_blowup_object(), fitted by blowup_fit()): at a finite overshoot its
## prediction passes the response bound, and at a large one the
## back-transform overflows.

describe("fit() - the response bound in the stored metrics", {

  it("scores each member's test rows on the bounded predictions predict() delivers, counts them, notes them and warns once", {

    run    <- blowup_fit(4)
    ft     <- run$fit
    blown  <- attr(run$obj, "blown")
    bound  <- ft$models$response_bound
    test   <- rsample::testing(rebuild_split(ft)$split)
    served <- suppressWarnings(predict(ft, test, config = "all"))

    for (id in names(ft$models$workflows)) {

      mine   <- served[served$config_id == id, ]
      truth  <- test$SOC[match(mine$sample_id, test$sample_id)]
      stored <- ft$models$metrics[ft$models$metrics$config_id == id & ft$models$metrics$set == "test", ]

      ## The stored readings are those of what predict() serves, and finite
      expect_identical(stored$.estimate, compute_original_scale_metrics(truth, mine$.pred)$.estimate, label = id)
      expect_true(all(is.finite(stored$.estimate[stored$.metric != "ccc"])), label = id)
      expect_identical(stored$n_bounded, rep(1L, length(METRICS)), label = id)

      ## The training rows are scored under the same bound, which none of
      ## them passes
      train <- ft$models$metrics[ft$models$metrics$config_id == id & ft$models$metrics$set == "train", ]
      expect_identical(train$n_bounded, rep(0L, length(METRICS)), label = id)

      ## The blown row: bounded in .pred, its size kept in .pred_unbounded
      row <- ft$models$test_predictions[ft$models$test_predictions$config_id == id &
                                          ft$models$test_predictions$sample_id == blown, ]
      expect_identical(row$.pred, bound, label = id)
      expect_gt(row$.pred_unbounded, bound)
      expect_true(any(startsWith(warnings_of(ft$models, id), "1 test prediction was above the response upper bound")),
                  label = id)

    }

    ## One applicability warning naming both members, with the setting
    bounded <- Filter(function(w) inherits(w, "horizons_warning_applicability"), run$warnings)
    expect_length(bounded, 1L)
    expect_match(conditionMessage(bounded[[1]]), "2 predictions scored by `fit()` were above the response upper bound",
                 fixed = TRUE)
    expect_match(conditionMessage(bounded[[1]]), "\"plsr_cfg\" 1, \"elastic_net_cfg\" 1", fixed = TRUE)

    ## The cross-validated readings are never bounded: a run with the bound
    ## off has the same
    off <- blowup_fit(4, response_bound = FALSE)$fit
    expect_identical(ft$models$metrics[ft$models$metrics$set == "cv", ],
                     off$models$metrics[off$models$metrics$set == "cv", ])

  })

  it("with the bound off, scores and predicts without it: an overflow's metrics are not finite and say why, and predict() returns it", {

    run   <- blowup_fit(4000, response_bound = FALSE)
    ft    <- run$fit
    blown <- attr(run$obj, "blown")
    test  <- rsample::testing(rebuild_split(ft)$split)

    for (id in names(ft$models$workflows)) {

      stored <- ft$models$metrics[ft$models$metrics$config_id == id & ft$models$metrics$set == "test", ]
      expect_false(is.finite(stored$.estimate[stored$.metric == "rmse"]), label = id)
      expect_true(all(is.na(stored$n_bounded)), label = id)

      ## Nor are the training rows counted
      train <- ft$models$metrics[ft$models$metrics$config_id == id & ft$models$metrics$set == "train", ]
      expect_identical(train$n_bounded, rep(NA_integer_, length(METRICS)), label = id)
      expect_true("The test-set metrics are not finite: a back-transformed prediction overflowed." %in%
                    warnings_of(ft$models, id), label = id)

    }

    expect_length(Filter(function(w) inherits(w, "horizons_warning_applicability"), run$warnings), 0L)
    expect_true(is.finite(ft$models$response_bound))

    ## predict() follows the fit: the overflow served as it is, no warning
    expect_no_warning(served <- predict(ft, test[test$sample_id == blown, ], config = "all"),
                      class = "horizons_warning_applicability")
    expect_true(all(is.infinite(served$.pred)))

  })

})
