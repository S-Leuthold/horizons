## ---------------------------------------------------------------------------
## Tests: configure(outcome_range = ) and every clamp that reads it (#76)
## ---------------------------------------------------------------------------
## Two package-wide assumptions made every outcome non-negative: fit()'s
## response bound (max * 1.5, validated positive) and a zero floor on every
## scored and served prediction. A signed property such as d13C aborted after
## all of fit()'s tuning, or had its negative predictions clamped to zero.
## configure()'s outcome_range replaces both, with c(0, Inf) as the default so
## nothing changes for a non-negative outcome.


## ---------------------------------------------------------------------------
## Fixtures
## ---------------------------------------------------------------------------

#' A pre-configure horizons_data built on make_eval_object(): SOC is a
#' response, not yet an outcome, and there is no grid. `value` maps the
#' fixture's SOC (around 2, all positive) to the outcome under test.
#' @noRd
make_range_hd <- function(n = 60, value = identity) {

  obj <- make_eval_object(n = n, n_configs = 1)

  obj$data$analysis$SOC <- value(obj$data$analysis$SOC)
  obj$data$role_map$role[obj$data$role_map$variable == "SOC"] <- "response"
  obj$data$n_responses  <- 1L
  obj$config$configs    <- NULL
  obj$config$n_configs  <- NULL

  obj

}

#' configure() with a small, fast grid: one rf configuration, no Bayesian
#' stage, three folds. Console output is discarded.
#' @noRd
configure_small <- function(x, ...) {

  invisible(utils::capture.output(
    res <- configure(x, models = "rf", cv_folds = 3L, grid_size = 2L,
                     bayesian_iter = 0L, final_bayesian_iter = 0L, ...)
  ))

  res

}

## A d13C-like outcome: the fixture's SOC stretched and shifted to roughly
## -27 to -17 per mil, every value negative.
to_d13c <- function(soc) -22 + 3 * (soc - 2)

## A condition's message on one line: cli wraps long messages, which would
## split the phrases the tests look for.
flat_message <- function(e) gsub("\\s+", " ", conditionMessage(e))

## summary() prints the table's size in memory, which changes between R
## versions. The snapshot keeps the line and replaces its value.
scrub_memory <- function(lines) {

  sub("(Memory:) [0-9.]+ (bytes|Kb|Mb|Gb)$", "\\1 <size>", lines)

}


## ---------------------------------------------------------------------------
## Fitted fixtures, built once on first use (helper-memo.R)
## ---------------------------------------------------------------------------
## Each is built by the first test that asks for it, not when the file is
## sourced, so a failed build fails the tests that read it rather than the
## whole file. Tests read them and never modify them.

#' The signed outcome end to end: configured for c(-Inf, Inf), evaluated with
#' checkpoints written to `dir`, fitted with UQ, and eight rows predicted with
#' intervals. n = 250 leaves enough rows for the calibration split to clear
#' N_CALIB_MIN, so the intervals are exercised too.
#' @noRd
build_signed_run <- function(dir) {

  hd  <- make_range_hd(n = 250, value = to_d13c)
  cfg <- configure_small(hd, outcome_range = c(-Inf, Inf))

  ev <- suppressWarnings(
    evaluate(cfg, prune = FALSE, seed = 42L, control = control_horizons(output_dir = dir))
  )

  fitted <- suppressWarnings(
    fit(ev, n_best = 1L, compute_uq = TRUE, compute_ad = FALSE, seed = 42L)
  )

  new_data <- hd$data$analysis[1:8, setdiff(names(hd$data$analysis), "SOC")]
  p        <- predict(fitted, new_data, interval = TRUE)

  list(hd = hd, cfg = cfg, ev = ev, fitted = fitted, p = p)

}

#' The signed run's objects, with `outdir`, the caller's own copy of its
#' checkpoint directory
#' @noRd
signed_run <- function(.env = parent.frame()) {

  run <- memo_dir("signed_run", build_signed_run, .env = .env)
  c(run$value, list(outdir = run$dir))

}

#' The non-negative fixture as make_eval_object() builds it, under the
#' default range, cold-started at no Bayesian budget
#' @noRd
build_nonneg_fit <- function() {

  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L

  fitted <- suppressWarnings(
    fit(obj, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
  )

  list(obj = obj, fitted = fitted)

}

nonneg_fit <- function() memo_fixture("nonneg_fit", build_nonneg_fit)

#' A non-negative outcome whose range is capped at its largest value,
#' cold-started
#' @noRd
build_capped_fit <- function() {

  hd  <- make_range_hd(n = 60)
  top <- max(hd$data$analysis$SOC)
  cfg <- configure_small(hd, outcome_range = c(0, top))

  cold <- suppressWarnings(
    fit(cfg, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
  )

  list(hd = hd, top = top, cold = cold)

}

capped_fit <- function() memo_fixture("capped_fit", build_capped_fit)


## ===========================================================================
## The rule, the accessor and the clamp
## ===========================================================================

describe("is_valid_outcome_range()", {

  it("accepts two numbers, lower below upper, either end infinite", {

    expect_true(is_valid_outcome_range(c(0, Inf)))
    expect_true(is_valid_outcome_range(c(-Inf, Inf)))
    expect_true(is_valid_outcome_range(c(-Inf, 0)))
    expect_true(is_valid_outcome_range(c(-5, 5)))
    expect_true(is_valid_outcome_range(c(0L, 100L)))

  })

  it("refuses anything else", {

    for (bad in list(c(1, 1), c(2, 1), c(0, NA), c(NaN, 1), 0, c(0, 1, 2),
                     "a", NULL, c(Inf, Inf), c(-Inf, -Inf))) {

      expect_false(is_valid_outcome_range(bad), info = deparse(bad))

    }

  })

})

describe("outcome_range_setting()", {

  it("reads the recorded range", {

    x <- list(config = list(outcome_range = c(-Inf, Inf)))
    expect_identical(outcome_range_setting(x), c(-Inf, Inf))

  })

  ## A missing range, or one configure() could not have written, is refused
  ## at every verb's door (config_findings(), test-class-core.R), so this
  ## only reads.

})

describe("clamp_to_outcome_range()", {

  it("floors at zero under the default range, passing NAs through", {

    expect_identical(clamp_to_outcome_range(c(-2, NA, 0.5, 1e6)),
                     c(0, NA, 0.5, 1e6))

  })

  it("clamps nothing under c(-Inf, Inf), and both ends under a finite range", {

    x <- c(-30, -1, NA, 4, 150)

    expect_identical(clamp_to_outcome_range(x, c(-Inf, Inf)), x)
    expect_identical(clamp_to_outcome_range(x, c(-10, 100)),
                     c(-10, -1, NA, 4, 100))

  })

})


## ===========================================================================
## back_transform_predictions() and the tuning metrics
## ===========================================================================

describe("back_transform_predictions() - outcome_range", {

  it("defaults to the zero floor it has always applied", {

    expect_identical(eval(formals(back_transform_predictions)$outcome_range),
                     DEFAULT_OUTCOME_RANGE)
    expect_identical(back_transform_predictions(c(-2, 3), "none"),
                     c(0, 3))

  })

  it("keeps negative predictions under a signed range", {

    expect_identical(
      back_transform_predictions(c(-25, -18), "none",
                                 outcome_range = c(-Inf, Inf)),
      c(-25, -18)
    )

    ## log(x + 1) back-transforms below zero for x in (-1, 0); only the
    ## default range floors it
    expect_equal(back_transform_predictions(log(0.5), "log",
                                            outcome_range = c(-Inf, Inf)),
                 -0.5)
    expect_identical(back_transform_predictions(log(0.5), "log"), 0)

  })

  it("caps at a finite upper bound, silently", {

    expect_silent(
      out <- back_transform_predictions(c(50, 140), "none",
                                        outcome_range = c(0, 100))
    )
    expect_identical(out, c(50, 100))

  })

  it("winsorizes to a negative response bound under a signed range", {

    ## The bound itself is checked against the range by the fit validator at
    ## predict()'s door; under a signed range a negative bound applies.
    out <- apply_response_bound(
      back_transform_predictions(c(-20, -10), "none", outcome_range = c(-Inf, Inf)),
      -12
    )
    expect_identical(out$values, c(-20, -12))
    expect_identical(out$over, c(FALSE, TRUE))

  })

  ## The range comes from outcome_range_setting(), which reads a value the
  ## door validators have checked.

})

describe("tuning_metric_set() - outcome_range", {

  ## The truth sits below zero; the log-scale estimate back-transforms to
  ## -0.5. Under the default range the estimate is floored to 0 before it is
  ## scored, under a signed range it is scored as it is.
  df <- tibble::tibble(truth = c(-0.5, -0.4, -0.6),
                       estimate = log(c(0.5, 0.6, 0.4)))

  it("scores the clamped estimate, as the test-set scoring does", {

    floored <- tuning_metric_set("log", metrics = "rmse")(df, truth = truth, estimate = estimate)
    signed  <- tuning_metric_set("log", metrics = "rmse",
                                 outcome_range = c(-Inf, Inf))(df, truth = truth, estimate = estimate)

    expect_equal(signed$.estimate, 0)
    expect_equal(floored$.estimate, sqrt(mean(df$truth^2)))

  })

})


describe("evaluate() - an untransformed response's tuning metrics (#104)", {

  it("scores the cross-validation on the clamped fold predictions, as the test set is scored", {

    ## An outcome that is zero for half the rows and rises linearly with a
    ## band the raw step keeps (it trims four of the ten from each edge),
    ## above its median: a linear model's fold predictions go below the
    ## default range's floor at the low end
    hd   <- make_range_hd(n = 60)
    band <- hd$data$analysis$wn_3992
    hd$data$analysis$SOC <- pmax(2 * (band - stats::median(band)), 0)
    invisible(utils::capture.output(
      cfg <- configure(hd, models = "plsr", cv_folds = 3L, grid_size = 2L,
                       bayesian_iter = 0L, final_bayesian_iter = 0L)
    ))

    ## tune's own result, with its fold predictions kept
    real_tune_grid <- tune::tune_grid
    tuned <- NULL
    local_mocked_bindings(tune_grid = function(object, ..., control) {
      control$save_pred <- TRUE
      tuned <<- real_tune_grid(object, ..., control = control)
      tuned
    }, .package = "tune")

    ev <- suppressWarnings(evaluate(cfg, prune = FALSE, seed = 42L))

    preds <- tune::collect_predictions(tuned, summarize = FALSE)
    expect_true(any(preds$.pred < 0))

    per_fold <- dplyr::summarise(
      preds,
      clamped = yardstick::rmse_vec(.data$SOC, pmax(.data$.pred, 0)),
      raw     = yardstick::rmse_vec(.data$SOC, .data$.pred),
      .by     = c("id", ".config")
    )

    scored <- tune::collect_metrics(tuned, summarize = FALSE)
    scored <- scored[scored$.metric == "rmse", c("id", ".config", ".estimate")]
    joined <- dplyr::inner_join(per_fold, scored, by = c("id", ".config"))

    ## Every candidate on every fold is scored on its clamped predictions
    expect_equal(nrow(joined), nrow(per_fold))
    expect_equal(joined$.estimate, joined$clamped, tolerance = 1e-12)
    expect_true(any(abs(joined$raw - joined$clamped) > 1e-6))

    ## and the configuration's cross-validated RMSE is one candidate's
    ## clamped mean
    means <- dplyr::summarise(joined, clamped = mean(.data$clamped), .by = ".config")
    expect_equal(sum(abs(means$clamped - metric_of(ev$evaluation, "rmse", "cv")) < 1e-10), 1L)

  })

})


## ===========================================================================
## compute_response_bound(): above the maximum for any sign, unchanged by default
## ===========================================================================

describe("compute_response_bound()", {

  it("is max * RESPONSE_BOUND_MARGIN, to the bit, under the default range", {

    set.seed(76)
    tops <- c(stats::runif(500, 0.001, 1e4), 45.2, 1, 0.1, 3.7e-5, 1e12)

    got <- vapply(tops, function(t) compute_response_bound(c(t / 3, NA, t)), numeric(1))

    expect_identical(got, tops * RESPONSE_BOUND_MARGIN)

  })

  it("lies strictly above the maximum for a negative, a zero and a mixed-sign maximum", {

    neg   <- compute_response_bound(c(-30, -22, -15), c(-Inf, Inf))
    zero  <- compute_response_bound(c(-4, -1, 0), c(-Inf, Inf))
    mixed <- compute_response_bound(c(-3, 0.5, 2), c(-Inf, Inf))

    expect_identical(neg, -15 + 0.5 * 15)
    expect_gt(neg, -15)
    expect_gt(zero, 0)
    expect_gt(mixed, 2)

  })

  it("anchors on a finite lower bound, and caps at a finite upper one", {

    expect_identical(compute_response_bound(c(-3, 2), c(-5, Inf)), 2 + 0.5 * 7)
    expect_identical(compute_response_bound(c(10, 80), c(0, 100)), 100)
    expect_identical(compute_response_bound(c(10, 50), c(0, 100)), 75)

  })

})


## ===========================================================================
## configure()
## ===========================================================================

describe("configure() - outcome_range", {

  it("records the non-negative default, configure()'s formal, under a key the constructor declares", {

    res <- configure_small(make_range_hd())

    expect_identical(res$config$outcome_range, DEFAULT_OUTCOME_RANGE)
    expect_identical(eval(formals(configure)$outcome_range), DEFAULT_OUTCOME_RANGE)
    expect_true("outcome_range" %in% names(new_horizons_data()$config))

  })

  it("records a range as an unnamed double, and prints it when it is not the default", {

    out <- utils::capture.output(
      res <- configure(make_range_hd(value = to_d13c), models = "rf",
                       outcome_range = c(lower = -Inf, upper = Inf), verbose = TRUE)
    )

    expect_identical(res$config$outcome_range, c(-Inf, Inf))
    expect_true(any(grepl("range c(-Inf, Inf)", out, fixed = TRUE)))

    res_int <- configure_small(make_range_hd(), outcome_range = c(0L, 100L))
    expect_identical(res_int$config$outcome_range, c(0, 100))

  })

  it("refuses a malformed range", {

    for (bad in list(c(1, 0), c(0, 0), 5, c(0, NA), "c(0, Inf)")) {

      expect_error(
        configure_small(make_range_hd(), outcome_range = bad),
        "`outcome_range` must be a numeric vector of length 2",
        class = "horizons_error_input",
        info  = deparse(bad)
      )

    }

  })

  it("refuses a negative outcome under the default, classed and naming outcome_range and its remedy", {

    err <- expect_error(
      configure_small(make_range_hd(value = to_d13c)),
      class = "horizons_error_input"
    )

    ## One kind only: the condition was classed twice before
    expect_false(inherits(err, "horizons_configure_error"))
    expect_match(conditionMessage(err), "outcome_range")
    expect_match(conditionMessage(err), "c(-Inf, Inf)", fixed = TRUE)

  })

  it("refuses an outcome above a finite upper bound", {

    expect_error(
      configure_small(make_range_hd(), outcome_range = c(0, 1)),
      "outcome_range",
      class = "horizons_error_input"
    )

  })

  it("ignores missing outcome values", {

    hd <- make_range_hd(value = function(v) { v[1:3] <- NA_real_; v })

    expect_no_error(configure_small(hd))

  })

  it("ignores a flagged row's outcome, as the verbs that model do", {

    hd <- make_range_hd(value = function(v) { v[1] <- -5; v })
    hd$data$analysis$.flag <- c("standardize", rep(NA_character_, 59))
    hd$data$role_map <- tibble::add_row(hd$data$role_map, variable = ".flag", role = "meta")

    expect_no_error(configure_small(hd))

    hd$data$analysis$.flag[1] <- NA_character_

    expect_error(configure_small(hd), "outcome_range", class = "horizons_error_input")

  })

  it("applies the range to the outcome it configures, not to other responses", {

    ## Two responses: SOC (positive) and d13C (negative). One object models
    ## one outcome, so the range belongs to that outcome alone.
    hd <- make_range_hd()
    hd$data$analysis$d13C <- to_d13c(hd$data$analysis$SOC)
    hd$data$role_map <- rbind(hd$data$role_map,
                              tibble::tibble(variable = "d13C", role = "response"))
    hd$data$n_responses <- 2L

    expect_no_error(configure_small(hd, outcome = "SOC"))
    expect_error(configure_small(hd, outcome = "d13C"), class = "horizons_error_input")
    expect_no_error(configure_small(hd, outcome = "d13C", outcome_range = c(-Inf, Inf)))

  })

})


## ===========================================================================
## A signed outcome end to end: configure -> evaluate -> fit -> predict
## ===========================================================================

describe("a d13C-like outcome with outcome_range = c(-Inf, Inf)", {

  ## The run is signed_run(): configure, evaluate with checkpoints, fit with
  ## UQ, and predict with intervals, built once for the block.

  it("has an all-negative outcome (the fixture discriminates)", {

    truth <- signed_run()$hd$data$analysis$SOC

    expect_true(all(truth < 0))
    expect_true(all(truth > -30 & truth < -15))

  })

  it("evaluates, scoring test-set predictions that were not floored at zero", {

    ev  <- signed_run()$ev
    res <- ev$evaluation

    expect_identical(status_of(res), "success")

    ## Floored at zero, every prediction would miss by more than 15 per mil,
    ## and so would the RMSE. Scored as predicted it is about the outcome's
    ## own spread.
    expect_lt(metric_of(res, "rmse"), 5)
    expect_lt(metric_of(res, "rmse", "cv"), 5)
    expect_gt(metric_of(res, "rpd"), 0.5)

  })

  it("fits, with negative out-of-fold predictions and a negative bound above the maximum", {

    run    <- signed_run()
    hd     <- run$hd
    fitted <- run$fitted
    truth  <- hd$data$analysis$SOC

    expect_s3_class(fitted, "horizons_fit")
    expect_true(all(fitted$models$cv_predictions$.pred < 0))
    expect_lt(metric_of(fitted$models, "rmse"), 5)

    fit_rows <- hd$data$analysis$sample_id %in% unique(fitted$models$cv_predictions$sample_id)
    y_fit    <- truth[fit_rows]

    expect_identical(fitted$models$response_bound,
                     max(y_fit) + (RESPONSE_BOUND_MARGIN - 1) * (max(y_fit) - min(y_fit)))
    expect_lt(fitted$models$response_bound, 0)
    expect_gt(fitted$models$response_bound, max(y_fit))

  })

  it("predicts negative points and negative interval bounds", {

    p <- signed_run()$p

    expect_true(all(p$.pred < 0))
    expect_true(all(c(".pred_lower", ".pred_upper") %in% names(p)))
    expect_true(all(p$.pred_upper < 0))
    expect_true(all(p$.pred_lower <= p$.pred_upper))

  })

  it("fingerprints the range: a resume under another range refuses", {

    run    <- signed_run()
    cfg    <- run$cfg
    outdir <- run$outdir

    other <- cfg
    other$config$outcome_range <- c(-40, 0)

    expect_error(
      suppressWarnings(evaluate(other, prune = FALSE,
                                seed = 42L, control = control_horizons(output_dir = outdir))),
      "outcome_range",
      class = "horizons_error_input"
    )

  })

  it("refuses to fit an evaluation scored under another range, before fitting", {

    ## c(-40, 0) contains the data, so only the comparison with the range
    ## evaluate() recorded on its rows can refuse it
    ev    <- signed_run()$ev
    moved <- ev
    moved$config$outcome_range <- c(-40, 0)

    local_mocked_bindings(
      fit_single_config = function(...) stop("fit_single_config() was reached"),
      .package = "horizons"
    )

    err <- expect_error(fit(moved, n_best = 1L),
                        class = "horizons_error_input")
    expect_match(flat_message(err), "outcome_range")
    expect_match(flat_message(err), "c(-Inf, Inf)", fixed = TRUE)
    expect_match(flat_message(err), "c(-40, 0)", fixed = TRUE)

  })

  it("refuses to rank by rrmse, in evaluate() and in fit(), before tuning", {

    run <- signed_run()
    cfg <- run$cfg
    ev  <- run$ev

    local_mocked_bindings(
      evaluate_single_config = function(...) stop("evaluate_single_config() was reached"),
      fit_single_config      = function(...) stop("fit_single_config() was reached"),
      .package = "horizons"
    )

    expect_error(evaluate(cfg, metric = "rrmse"), "rrmse",
                 class = "horizons_error_input")
    expect_error(fit(ev, metric = "rrmse"), "rrmse",
                 class = "horizons_error_input")

    ## ...and when the rrmse comes from the evaluation fit() would re-tune
    by_rrmse <- ev
    by_rrmse$evaluation$metric                   <- "rrmse"
    by_rrmse$evaluation$scoring$settings$metric <- "rrmse"
    expect_error(fit(by_rrmse), "rrmse",
                 class = "horizons_error_input")

  })

  it("ensemble() refuses an outcome outside the range at entry", {

    fitted <- signed_run()$fitted

    stale <- fitted
    stale$config$outcome_range <- DEFAULT_OUTCOME_RANGE

    ## One member would also be refused, later; the range check comes first
    expect_error(ensemble(stale), "outcome_range",
                 class = "horizons_error_input")

  })

  it("summary() shows the range when it is not the default", {

    cfg   <- signed_run()$cfg
    plain <- configure_small(make_range_hd())

    expect_snapshot(
      {
        summary(cfg)
        summary(plain)
      },
      transform = scrub_memory
    )

  })

})


## ===========================================================================
## The same outcome under the default range: refused before any tuning
## ===========================================================================

describe("a negative outcome under the default range", {

  ## make_eval_object() carries configure()'s default range. configure()
  ## would have refused the outcome; evaluate() and a cold-start fit() must
  ## refuse it before they draw or tune anything.
  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$data$analysis$SOC <- to_d13c(obj$data$analysis$SOC)

  ## Each verb's expensive steps are replaced with recorders: none may run.
  mock_expensive_steps <- function(env = parent.frame()) {

    reached <- new.env()
    reached$steps <- character()

    local_mocked_bindings(
      draw_eval_split        = function(...) { reached$steps <- c(reached$steps, "draw_eval_split");        stop("drew a split") },
      evaluate_single_config = function(...) { reached$steps <- c(reached$steps, "evaluate_single_config"); stop("tuned a config") },
      fit_single_config      = function(...) { reached$steps <- c(reached$steps, "fit_single_config");      stop("fitted a config") },
      .package = "horizons",
      .env     = env
    )

    reached

  }

  it("evaluate() aborts, classed, naming outcome_range, before a split or a config", {

    reached <- mock_expensive_steps()

    elapsed <- system.time(
      err <- expect_error(evaluate(obj), class = "horizons_error_input")
    )[["elapsed"]]

    expect_match(conditionMessage(err), "outcome_range")
    expect_match(conditionMessage(err), "c(-Inf, Inf)", fixed = TRUE)
    expect_length(reached$steps, 0)
    expect_lt(elapsed, 5)

  })

  it("a cold-start fit() aborts the same way, before a split or a config", {

    reached <- mock_expensive_steps()

    err <- expect_error(fit(obj), class = "horizons_error_input")

    expect_match(conditionMessage(err), "outcome_range")
    expect_length(reached$steps, 0)

  })

  it("reads the rows the verbs model: a flagged row outside the range is no model's, and is not refused", {

    ## A non-negative outcome but for one row, which a step flagged
    flagged <- make_eval_object(n = 60, n_configs = 1)
    flagged$data$analysis$SOC[1] <- -5
    flagged$data$analysis$.flag  <- c("standardize", rep(NA_character_, 59))
    flagged$data$role_map <- tibble::add_row(flagged$data$role_map, variable = ".flag", role = "meta")

    for (verb in c("evaluate", "fit", "ensemble")) {
      expect_no_error(check_outcome_range(flagged, verb = verb))
    }

    ## evaluate() and a cold-start fit() go on to draw their split
    reached <- mock_expensive_steps()

    expect_error(evaluate(flagged), "drew a split", fixed = TRUE)
    expect_error(fit(flagged), "drew a split", fixed = TRUE)
    expect_identical(reached$steps, c("draw_eval_split", "draw_eval_split"))

    ## Unflagged, the same row is refused
    flagged$data$analysis$.flag[1] <- NA_character_

    expect_error(check_outcome_range(flagged, verb = "evaluate"), "outcome_range",
                 class = "horizons_error_input")

  })

})


## ===========================================================================
## The default: floor at zero and today's bound, for a non-negative outcome
## ===========================================================================

describe("a non-negative outcome under the default range", {

  ## make_eval_object() carries configure()'s default range. The bound and
  ## the floor must be what they were before the range existed. The bound,
  ## max * RESPONSE_BOUND_MARGIN, is tested to the bit in
  ## compute_response_bound()'s tests above, and over the fit rows end to end
  ## in test-pipeline-fit.R (#68). The fit is nonneg_fit(), shared with the
  ## malformed-range block below.

  it("refuses a configured object without the key, naming it", {

    fx     <- nonneg_fit()
    fitted <- fx$fitted

    expect_no_error(validate_horizons_fit(fitted))

    ## the constructor's shape with the key present but NULL, at predict()'s
    ## door
    keyed <- fitted
    keyed$config["outcome_range"] <- list(NULL)
    new_data <- fx$obj$data$analysis[1:5, setdiff(names(fx$obj$data$analysis), "SOC")]

    err <- expect_error(predict(keyed, new_data, interval = FALSE),
                        class = "horizons_error_validation")
    expect_true(any(grepl("config$outcome_range is not a usable range (two numbers, lower below upper): it is `NULL`",
                          err$findings, fixed = TRUE)))

  })

  it("floors a negative prediction at zero, as predict() always has", {

    fx       <- nonneg_fit()
    obj      <- fx$obj
    fitted   <- fx$fitted
    new_data <- obj$data$analysis[1:5, setdiff(names(obj$data$analysis), "SOC")]

    ## The fitted forest cannot predict below its training range, so the
    ## stored workflow's predict method is replaced with one that does.
    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      tibble::tibble(.pred = rep(-1, nrow(new_data)))
    })

    old <- predict(fitted, new_data, interval = FALSE)
    expect_identical(old$.pred, rep(0, 5))

    ## The same object configured for a signed outcome serves the -1
    signed <- fitted
    signed$config$outcome_range <- c(-Inf, Inf)
    expect_identical(predict(signed, new_data, interval = FALSE)$.pred, rep(-1, 5))

  })

  it("rejects a bound at or below the floor, as the validator always has", {

    fitted <- nonneg_fit()$fitted

    neg <- fitted
    neg$models$response_bound <- -5
    expect_error(suppressMessages(validate_horizons_fit(neg)),
                 class = "horizons_error_validation")

    ## ...which a signed range accepts
    neg$config$outcome_range <- c(-Inf, Inf)
    expect_no_error(validate_horizons_fit(neg))

  })

})


## ===========================================================================
## A finite upper bound caps predictions
## ===========================================================================

describe("a finite upper bound", {

  ## A cap test only, not a way to choose a range: a range comes from the
  ## property's physical bounds, never from the data. Here the upper bound is
  ## the largest observed value so the bound formula (1.5 times the fit rows'
  ## maximum) lands above it and is capped. fit() validates its return, and
  ## the validator refuses a bound above the upper bound, so capped_fit()
  ## fails to build if the bound is not capped. It is cold-started once for
  ## the block.

  it("caps served predictions at the range, silently", {

    fx   <- capped_fit()
    hd   <- fx$hd
    top  <- fx$top
    cold <- fx$cold

    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      tibble::tibble(.pred = rep(1e3, nrow(new_data)))
    })

    new_data <- hd$data$analysis[1:4, setdiff(names(hd$data$analysis), "SOC")]

    expect_no_warning(p <- predict(cold, new_data, interval = FALSE))
    expect_identical(p$.pred, rep(top, 4))

  })

  it("refuses a bound above the upper bound", {

    fx   <- capped_fit()
    top  <- fx$top
    cold <- fx$cold

    over <- cold
    over$models$response_bound <- top + 1
    expect_error(suppressMessages(validate_horizons_fit(over)),
                 class = "horizons_error_validation")

  })

})


## ===========================================================================
## The ensemble combine and its fold models read the range too
## ===========================================================================

describe("ensemble combines and fold predictions - outcome_range", {

  member_pred <- tibble::tibble(
    config_id = rep(c("a", "b"), each = 2),
    sample_id = rep(c("s1", "s2"), 2),
    .pred     = c(-20, -18, -22, -16)
  )
  weights <- tibble::tibble(member = c("a", "b"), coef = c(0.5, 0.5))

  it("combine_ensemble_weighted() floors by default and keeps a signed combination", {

    expect_identical(combine_ensemble_weighted(member_pred, weights)$.pred, c(0, 0))
    expect_identical(combine_ensemble_weighted(member_pred, weights, c(-Inf, Inf))$.pred,
                     c(-21, -17))

  })

  it("predict_fold_model() clamps a weighted fold model's output to the range", {

    mat <- data.frame(member_a = c(-20, -18), member_b = c(-22, -16))

    expect_identical(predict_fold_model(weights, "weighted", mat), c(0, 0))
    expect_identical(predict_fold_model(weights, "weighted", mat, c(-Inf, Inf)),
                     c(-21, -17))
    expect_identical(predict_fold_model(weights, "weighted", mat, c(-18, Inf)),
                     c(-18, -17))

  })

})


## ===========================================================================
## Review follow-ups (#76)
## ===========================================================================

describe("configure() - a range with a negative floor and a response transform", {

  it("refuses log, log10 and sqrt, naming both arguments", {

    for (tr in c("log", "log10", "sqrt")) {

      err <- expect_error(
        configure_small(make_range_hd(value = to_d13c),
                        transformations = c("none", tr),
                        outcome_range = c(-Inf, Inf)),
        class = "horizons_error_input",
        info  = tr
      )

      expect_match(flat_message(err), "transformations", info = tr)
      expect_match(flat_message(err), "outcome_range", info = tr)
      expect_match(flat_message(err), tr, fixed = TRUE, info = tr)

    }

    ## A floor just below zero is enough: sqrt is NaN there
    expect_error(
      configure_small(make_range_hd(), transformations = "sqrt",
                      outcome_range = c(-0.5, Inf)),
      class = "horizons_error_input"
    )

  })

  it("accepts them under the default range, and 'none' under a signed one", {

    expect_no_error(configure_small(make_range_hd(),
                                    transformations = c("log", "log10", "sqrt")))
    expect_no_error(configure_small(make_range_hd(value = to_d13c),
                                    transformations = "none",
                                    outcome_range = c(-Inf, Inf)))

  })

})

describe("check_rank_metric_range()", {

  it("refuses rrmse only under a negative floor", {

    expect_error(check_rank_metric_range("rrmse", c(-Inf, Inf), "evaluate"),
                 "rrmse", class = "horizons_error_input")
    expect_error(check_rank_metric_range("rrmse", c(-5, 5), "fit"),
                 class = "horizons_error_input")

    expect_null(check_rank_metric_range("rrmse", DEFAULT_OUTCOME_RANGE, "evaluate"))
    expect_null(check_rank_metric_range("rrmse", c(0, 100), "evaluate"))
    expect_null(check_rank_metric_range("rmse", c(-Inf, Inf), "evaluate"))
    expect_null(check_rank_metric_range(NULL, c(-Inf, Inf), "fit"))

  })

})

describe("checkpoints and the outcome range", {

  it("compare a recorded range as any setting is, and name it", {

    data_fp <- list(data_hash = "h", data_n_rows = 10L, data_fields = list(ids = "i"))
    signed  <- eval_settings(cv_folds = 3L, grid_size = 2L, outcome_range = c(-Inf, Inf))
    scoring <- function(settings) list(schema = SCORING_SCHEMA, settings = settings, data = data_fp)

    file <- list(format = CHECKPOINT_FORMAT, slice = NULL, scoring = scoring(signed))

    keep <- checkpoint_verdict(file, scoring(signed))
    expect_identical(keep$verdict, "keep")

    moved_range <- eval_settings(cv_folds = 3L, grid_size = 2L, outcome_range = c(-40, 0))
    moved       <- checkpoint_verdict(file, scoring(moved_range))

    expect_identical(moved$verdict, "settings_mismatch")
    expect_identical(moved$settings_differ, "outcome_range")
    expect_identical(
      describe_settings_diff(moved$stored_settings, moved_range, moved$settings_differ),
      "outcome_range = -Inf, Inf (this run: -40, 0)"
    )

  })

})

describe("check_evaluated_outcome_range()", {

  ## An evaluation whose scoring record holds these settings
  x_with <- function(settings) list(evaluation = list(scoring = list(settings = settings)))

  it("passes an evaluation that records this range", {

    signed <- eval_settings(outcome_range = c(-Inf, Inf))
    expect_null(check_evaluated_outcome_range(x_with(signed), c(-Inf, Inf)))

    default <- eval_settings(outcome_range = DEFAULT_OUTCOME_RANGE)
    expect_null(check_evaluated_outcome_range(x_with(default), DEFAULT_OUTCOME_RANGE))

  })

  it("refuses a recorded range that differs, and a record that holds none under every range", {

    signed <- eval_settings(outcome_range = c(-Inf, Inf))
    err    <- expect_error(check_evaluated_outcome_range(x_with(signed), DEFAULT_OUTCOME_RANGE),
                           class = "horizons_error_input")
    expect_match(flat_message(err), "recorded c(-Inf, Inf); this object's range is c(0, Inf)", fixed = TRUE)

    ## A scoring record without its settings is the eval validator's finding
    ## (test-utils-tables.R), so an evaluation reaches this only with one
    old <- eval_settings(seed = 1L)

    for (range in list(DEFAULT_OUTCOME_RANGE, c(-Inf, Inf))) {

      expect_error(check_evaluated_outcome_range(x_with(old), range),
                   "recorded no outcome range;",
                   fixed = TRUE, class = "horizons_error_input")

    }

  })

})

describe("validate_horizons_fit() - a malformed outcome range", {

  ## A fitted object from the non-negative fixture, cold-started and cheap:
  ## nonneg_fit(), the same fit the default-range block reads.

  it("is refused by the base validator, before the fit's own findings are read", {

    fitted <- nonneg_fit()$fitted

    broken <- fitted
    broken$config$outcome_range <- c(5, 1)
    broken$models$n_models      <- 99L

    err <- expect_error(validate_horizons_fit(broken), class = "horizons_error_validation")

    expect_true(any(grepl("config$outcome_range is not a usable range", err$findings, fixed = TRUE)))
    expect_false(any(grepl("n_models", err$findings, fixed = TRUE)))

  })

})

describe("infinite outcome values", {

  it("count as breaches whatever the range", {

    b <- outcome_range_breach(c(1, Inf, NA), DEFAULT_OUTCOME_RANGE)
    expect_identical(b$n_infinite, 1L)
    expect_identical(b$n_below + b$n_above, 0L)

    expect_false(is.null(outcome_range_breach(c(-5, -Inf), c(-Inf, Inf))))
    expect_null(outcome_range_breach(c(-5, NA, 3), c(-Inf, Inf)))

  })

  it("are named with each other kind of breach, one line each, with the count and the extreme", {

    ## The lines are the refusal's bullets (check_outcome_range()); the
    ## snapshot below shows a breach of the lower bound only.
    b <- outcome_range_breach(c(-1, 2, 12, 15, Inf, NA), c(0, 10))

    expect_identical(b$lines, c(
      "1 of 5 values below the lower bound 0 (minimum -1)",
      "2 of 5 values above the upper bound 10 (maximum 15)",
      "1 of 5 values infinite, which no range admits; correct or drop it"
    ))

    expect_identical(
      outcome_range_breach(c(Inf, -Inf), c(-Inf, Inf))$lines,
      "2 of 2 values infinite, which no range admits; correct or drop them"
    )

  })

  it("leave a non-numeric outcome to other checks", {

    ## is.finite() is FALSE for every string, so without the type check a
    ## character outcome would read as all infinite
    expect_null(outcome_range_breach(c("a", "b"), DEFAULT_OUTCOME_RANGE))

  })

  it("are refused by configure() before the bound could become Inf", {

    hd <- make_range_hd(value = function(v) { v[2] <- Inf; v })

    err <- expect_error(configure_small(hd), class = "horizons_error_input")
    expect_match(flat_message(err), "outcome_range")

  })

})

describe("the remedy text", {

  it("points at the property's physical bounds, not the data's", {

    obj <- make_eval_object(n = 60, n_configs = 1)
    obj$data$analysis$SOC <- to_d13c(obj$data$analysis$SOC)

    expect_error(check_outcome_range(obj, verb = "evaluate"),
                 class = "horizons_error_input")
    expect_snapshot(check_outcome_range(obj, verb = "evaluate"), error = TRUE)

  })

})
