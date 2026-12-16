## ---------------------------------------------------------------------------
## Tests: Custom yardstick metrics (RPD, RRMSE, CCC)
## ---------------------------------------------------------------------------

## Known-answer test data:
## truth    = c(1, 2, 3, 4, 5)
## estimate = c(1.1, 2.2, 2.8, 4.1, 4.9)
##
## By hand:
##   residuals = c(-0.1, -0.2, 0.2, -0.1, 0.1)
##   RMSE      = sqrt(mean(c(0.01, 0.04, 0.04, 0.01, 0.01))) = sqrt(0.022) ≈ 0.14832
##   MAE       = mean(c(0.1, 0.2, 0.2, 0.1, 0.1)) = 0.14
##   SD(truth) = sd(c(1,2,3,4,5)) = sqrt(2.5) ≈ 1.58114
##   RPD       = SD / RMSE ≈ 1.58114 / 0.14832 ≈ 10.66
##   mean(truth) = 3
##   RRMSE     = 100 * RMSE / mean = 100 * 0.14832 / 3 ≈ 4.944

describe("rpd_vec()", {

  it("computes RPD = SD(truth) / RMSE for known values", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    result <- rpd_vec(truth, estimate)

    rmse_expected <- sqrt(mean((truth - estimate)^2))
    sd_expected   <- sd(truth)
    rpd_expected  <- sd_expected / rmse_expected

    expect_equal(result, rpd_expected, tolerance = 1e-10)

  })

  it("returns Inf for perfect predictions (RMSE = 0)", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1, 2, 3, 4, 5)

    expect_equal(rpd_vec(truth, estimate), Inf)

  })

  it("handles NA removal when na_rm = TRUE", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, NA)

    result <- rpd_vec(truth, estimate, na_rm = TRUE)
    expect_true(is.finite(result))
    expect_true(result > 0)

  })

  it("returns NA when na_rm = FALSE and NAs present", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    result <- rpd_vec(truth, estimate, na_rm = FALSE)
    expect_true(is.na(result))

  })

  it("uses SD of truth, not estimate", {

    ## Constant truth → SD = 0, so RPD should be 0 (or NA)
    truth    <- c(5, 5, 5, 5, 5)
    estimate <- c(4, 5, 6, 5, 4)

    result <- rpd_vec(truth, estimate)
    expect_equal(result, 0)

  })

})

describe("rrmse_vec()", {

  it("computes RRMSE = 100 * RMSE / mean(truth)", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    result <- rrmse_vec(truth, estimate)

    rmse_expected  <- sqrt(mean((truth - estimate)^2))
    rrmse_expected <- 100 * rmse_expected / mean(truth)

    expect_equal(result, rrmse_expected, tolerance = 1e-10)

  })

  it("returns 0 for perfect predictions", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1, 2, 3, 4, 5)

    expect_equal(rrmse_vec(truth, estimate), 0)

  })

  it("handles NA removal when na_rm = TRUE", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, NA)

    result <- rrmse_vec(truth, estimate, na_rm = TRUE)
    expect_true(is.finite(result))
    expect_true(result >= 0)

  })

  it("returns NA when na_rm = FALSE and NAs present", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    expect_identical(rrmse_vec(truth, estimate, na_rm = FALSE), NA_real_)

  })

  it("returns NA when mean(truth) is zero, rather than dividing by it", {

    truth    <- c(-2, -1, 0, 1, 2)
    estimate <- c(-1.8, -1.1, 0.2, 0.9, 2.1)

    expect_identical(rrmse_vec(truth, estimate), NA_real_)

  })

})

describe("ccc_vec()", {

  it("returns 1 for perfect agreement", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1, 2, 3, 4, 5)

    expect_equal(ccc_vec(truth, estimate), 1.0)

  })

  it("returns a value between -1 and 1 for imperfect agreement", {

    truth    <- c(1, 2, 3, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    result <- ccc_vec(truth, estimate)
    expect_true(result > 0 && result <= 1)

    ## Precision times accuracy: Pearson r is below 1 here, so the bias
    ## correction alone would be another number
    expect_lt(cor(truth, estimate), 1)
    expect_equal(result, yardstick::ccc_vec(truth, estimate))

  })

  it("is less than Pearson r when systematic bias exists", {

    ## Shift all predictions by a constant (bias)
    truth    <- c(1, 2, 3, 4, 5)
    estimate <- truth + 2  # constant bias of 2

    ccc_val <- ccc_vec(truth, estimate)
    r_val   <- cor(truth, estimate)

    ## Perfect correlation but biased → CCC < r
    expect_equal(r_val, 1.0)
    expect_true(ccc_val < r_val)

    ## By how much: Lin's coefficient, as yardstick computes it
    expect_equal(ccc_val, yardstick::ccc_vec(truth, estimate))

  })

  it("returns NA with fewer than 2 observations", {

    expect_true(is.na(ccc_vec(1, 1)))

  })

  it("returns NA, without a warning, when SD of either vector is zero", {

    constant <- c(5, 5, 5, 5)
    varying  <- c(4, 5, 6, 7)

    ## Undefined, so not left to cor(), which warns on a zero SD
    expect_no_warning(expect_identical(ccc_vec(constant, varying), NA_real_))
    expect_no_warning(expect_identical(ccc_vec(varying, constant), NA_real_))

  })

  it("handles NA removal when na_rm = TRUE", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, NA)

    result <- ccc_vec(truth, estimate, na_rm = TRUE)
    expect_true(is.finite(result))

  })

  it("returns NA when na_rm = FALSE and NAs present, as rpd_vec() and rrmse_vec() do (#176)", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, 2.2, 2.8, 4.1, 4.9)

    expect_identical(ccc_vec(truth, estimate, na_rm = FALSE), NA_real_)
    expect_identical(ccc_vec(estimate, truth, na_rm = FALSE), NA_real_)

  })

})

## ===========================================================================
## tuning_metric_set()
## ===========================================================================

describe("tuning_metric_set()", {

  all_metric_names <- names(METRICS)

  ## Original-scale truth, with predictions that live on each transformed scale
  set.seed(4901)
  truth <- stats::rgamma(60, shape = 3)
  noise <- stats::rnorm(60, sd = 0.05)

  transformed_estimates <- list(
    log   = log(truth + 1) + noise,
    log10 = log10(truth + 1) + noise,
    sqrt  = sqrt(truth) + noise
  )

  ## One prediction below zero on the sqrt scale, which back-transforms to 0
  transformed_estimates$sqrt[1] <- -0.1

  directions <- function(ms) {
    vapply(attributes(ms)$metrics, function(m) attr(m, "direction"), character(1))
  }

  it("clamps the estimate to outcome_range for transformation = 'none' (#104)", {

    ## Estimates below and above the range are scored as they are served,
    ## clamped, as every transformed set and every reported metric is
    est <- c(-0.5, 12, (truth + noise)[-(1:2)])
    df  <- tibble::tibble(truth = truth, estimate = est)

    got  <- tuning_metric_set("none", outcome_range = c(0, 10))(df, truth = truth, estimate = estimate)
    want <- compute_original_scale_metrics(truth = truth, estimate = pmin(pmax(est, 0), 10))

    expect_equal(got$.metric, all_metric_names)

    for (m in all_metric_names) {
      expect_equal(got$.estimate[got$.metric == m], want$.estimate[want$.metric == m],
                   tolerance = 1e-12, info = m)
    }

    ## The clamp binds here: scored unclamped, the rmse is another number
    expect_gt(abs(got$.estimate[got$.metric == "rmse"] - yardstick::rmse_vec(truth, est)), 0.01)

  })

  it("scores every metric on the original scale for each transformation", {

    ## compute_original_scale_metrics() scores through the plain rpd, rrmse
    ## and ccc metric objects, the wrapped set through their _vec functions,
    ## so this also checks each object's data-frame method against its _vec.
    for (trans in names(transformed_estimates)) {

      est <- transformed_estimates[[trans]]
      df  <- tibble::tibble(truth = truth, estimate = est)

      got  <- tuning_metric_set(trans)(df, truth = truth, estimate = estimate)
      want <- compute_original_scale_metrics(
        truth    = truth,
        estimate = back_transform_predictions(est, trans)
      )

      expect_equal(got$.metric, all_metric_names, info = trans)

      for (m in all_metric_names) {
        expect_equal(
          got$.estimate[got$.metric == m],
          want$.estimate[want$.metric == m],
          tolerance = 1e-12,
          info      = paste(trans, m)
        )
      }

    }

  })

  it("preserves metric names and directions so select_best()/show_best() keep working", {

    ## The exported rrmse, rpd and ccc objects, which
    ## compute_original_scale_metrics() scores through, carry the same
    ## directions as the wrapped set
    expect_identical(vapply(list(rrmse, rpd, ccc), attr, character(1), "direction"),
                     c("minimize", "maximize", "maximize"))

    for (trans in c("none", "log", "log10", "sqrt")) {

      ms <- tuning_metric_set(trans)

      expect_equal(names(attributes(ms)$metrics), all_metric_names, info = trans)
      expect_equal(unname(directions(ms)), unname(METRICS), info = trans)

    }

  })

  it("honors the metrics argument and its order", {

    ms  <- tuning_metric_set("log", metrics = c("rpd", "rmse"))
    df  <- tibble::tibble(truth = truth, estimate = transformed_estimates$log)
    got <- ms(df, truth = truth, estimate = estimate)

    expect_equal(got$.metric, c("rpd", "rmse"))

  })

  it("puts `first` at the head of the set, the rest in their order, since tune's search optimizes the first", {

    for (m in names(METRICS)) {

      ms <- tuning_metric_set("none", first = m)

      expect_identical(names(attributes(ms)$metrics), c(m, setdiff(names(METRICS), m)), info = m)
      expect_identical(attr(attributes(ms)$metrics[[1]], "direction"), METRICS[[m]], info = m)

    }

    ## The default metric leads the whole set as it stands
    expect_identical(names(attributes(tuning_metric_set("none", first = DEFAULT_METRIC))$metrics),
                     c(DEFAULT_METRIC, setdiff(names(METRICS), DEFAULT_METRIC)))

  })

  it("is not a cross-scale comparison (the #49 regression)", {

    ## A near-perfect log-scale prediction. Scored cross-scale it looks poor,
    ## because original-scale truth is being compared to log-scale estimates.
    df <- tibble::tibble(truth = truth, estimate = transformed_estimates$log)

    naive <- tuning_metric_set("none")(df, truth = truth, estimate = estimate)
    fixed <- tuning_metric_set("log")(df,  truth = truth, estimate = estimate)

    naive_rmse <- naive$.estimate[naive$.metric == "rmse"]
    fixed_rmse <- fixed$.estimate[fixed$.metric == "rmse"]
    naive_rpd  <- naive$.estimate[naive$.metric == "rpd"]
    fixed_rpd  <- fixed$.estimate[fixed$.metric == "rpd"]

    expect_lt(fixed_rmse, naive_rmse / 5)
    expect_gt(fixed_rpd, 5)
    expect_lt(naive_rpd, 2)

  })

  it("carries none of its caller's frame, so serializing it sends no training data", {

    ## As the single-config fits call it: the transformation and the range
    ## are the caller's variables, beside its data
    build_beside_data <- function(n_rows) {
      training_data  <- matrix(0, nrow = n_rows, ncol = 1000)
      transformation <- "log"
      outcome_range  <- c(0, Inf)
      list(set       = tuning_metric_set(transformation, outcome_range = outcome_range),
           data_size = length(serialize(training_data, NULL)))
    }

    big   <- build_beside_data(1000)
    small <- build_beside_data(1)

    ## The set's own size depends on how the package was installed (kept
    ## source references add to it), so it is measured against itself beside
    ## a one-row frame: the caller's data must add nothing
    expect_gt(big$data_size, 8e6)
    expect_lt(length(serialize(big$set, NULL)) - length(serialize(small$set, NULL)),
              big$data_size / 10)

  })

  ## An unknown transformation is refused at every verb's door, before a
  ## metric set is built (config_findings(), test-class-core.R; #234). The
  ## metric names are the two callers' constants, and the range is read
  ## through outcome_range_setting(), which the door validators guarantee, so
  ## the metric set checks neither.

})

## ===========================================================================
## METRICS: the one list of the metrics
## ===========================================================================
## Both metric sets score exactly the metrics METRICS names, in its order, and
## each is optimized in the direction written out here, by hand, so a
## direction changed in the constant is caught rather than read back from it.

describe("METRICS", {

  directions <- c(rmse = "minimize", rrmse = "minimize", rsq_trad = "maximize",
                  ccc = "maximize", rpd = "maximize", mae = "minimize")

  truth    <- c(3, 5, 6, 8, 9, 11, 12, 14, 15, 17)
  estimate <- truth + c(0.3, -0.2, 0.1, -0.4, 0.2, -0.1, 0.3, -0.2, 0.1, -0.1)

  it("names each metric once, with the direction it is optimized in", {

    expect_false(anyDuplicated(names(METRICS)) > 0)
    expect_identical(METRICS[sort(names(METRICS))], directions[sort(names(directions))])
    expect_true(DEFAULT_METRIC %in% names(METRICS))

  })

  it("is what both metric sets score, in its order, and each wrapped metric keeps its direction", {

    for (trans in c("none", "log", "log10", "sqrt")) {

      ms <- tuning_metric_set(trans)

      expect_identical(names(attributes(ms)$metrics), names(METRICS), info = trans)
      expect_identical(
        vapply(attributes(ms)$metrics, attr, character(1), "direction"),
        directions[names(METRICS)],
        info = trans
      )

      scored <- ms(tibble::tibble(truth = truth, estimate = estimate), truth = truth, estimate = estimate)
      expect_identical(scored$.metric, names(METRICS), info = trans)

    }

    ## compute_original_scale_metrics() scores the same metrics, through
    ## their yardstick objects, in the same order, and when too few pairs
    ## leave every one NA
    expect_identical(compute_original_scale_metrics(truth, estimate)$.metric, names(METRICS))
    expect_identical(compute_original_scale_metrics(1, 1)$.metric, names(METRICS))

    ## A subset is scored in the order it is asked for, each metric with its
    ## own direction
    some <- tuning_metric_set("none", metrics = c("ccc", "rmse"))
    expect_identical(vapply(attributes(some)$metrics, attr, character(1), "direction"),
                     directions[c("ccc", "rmse")])

  })

})

## ===========================================================================
## The six metrics on differently trained models
## ===========================================================================
## One truth and four sets of predictions that differ in kind: a good model
## (small unbiased errors), one biased by a constant, one shrunk halfway to
## the mean (as an over-regularized model is), and a noisy one (large
## unbiased errors). Each metric is computed by hand from its definition, and
## the places the metrics disagree are stated: R², 1 - SSE/SST, counts the
## bias the squared correlation would not, so on one truth it ranks the
## models as RPD does; RPD and RRMSE read only the size of the errors; CCC
## reads agreement, so it ranks the shrunk model last where RPD ranks it
## second.

describe("tuning_metric_set() - the six metrics on a good, a biased and a noisy model", {

  truth  <- c(3, 5, 6, 8, 9, 11, 12, 14, 15, 17)
  models <- list(
    good    = truth + c(0.3, -0.2, 0.1, -0.4, 0.2, -0.1, 0.3, -0.2, 0.1, -0.1),
    shifted = truth + 3,
    shrunk  = mean(truth) + 0.5 * (truth - mean(truth)),
    noisy   = truth + c(2.5, -3, 1.5, -2, 3, -2.5, 2, -1.5, 3, -3)
  )

  ## By hand: RMSE and MAE from the errors, RRMSE as a percentage of the mean
  ## truth, R² as 1 - SSE/SST, RPD the truth's standard deviation over the
  ## RMSE, and Lin's CCC on sample moments
  by_hand <- function(t, e) {
    err  <- e - t
    rmse <- sqrt(mean(err^2))
    c(rmse     = rmse,
      rrmse    = 100 * rmse / mean(t),
      rsq_trad = 1 - sum(err^2) / sum((t - mean(t))^2),
      ccc      = 2 * stats::cov(t, e) / (stats::var(t) + stats::var(e) + (mean(t) - mean(e))^2),
      rpd      = stats::sd(t) / rmse,
      mae      = mean(abs(err)))
  }

  scored_by_set <- function(e) {
    got <- tuning_metric_set("none")(tibble::tibble(truth = truth, estimate = e),
                                     truth = truth, estimate = estimate)
    stats::setNames(got$.estimate, got$.metric)
  }

  it("scores each model's six metrics as their definitions give them, R² and MAE among them", {

    for (name in names(models)) {

      ## Every prediction is inside the default range, so the clamp is idle
      expect_true(all(models[[name]] > 0), label = name)

      got  <- scored_by_set(models[[name]])
      want <- by_hand(truth, models[[name]])

      expect_named(got, names(want))
      expect_equal(got, want, tolerance = 1e-12, label = name)

    }

    ## Three values written out, so the hand definitions are pinned as well:
    ## the shrunk model's errors are half the truth's deviations, so its MAE
    ## is half their mean absolute deviation, 1.9, its CCC is
    ## 2 * 0.5 / (1 + 0.25) = 0.8, and its R² is 1 - 0.5^2 = 0.75
    expect_equal(scored_by_set(models$shrunk)[["mae"]], 1.9, tolerance = 1e-12)
    expect_equal(scored_by_set(models$shrunk)[["ccc"]], 0.8, tolerance = 1e-12)
    expect_equal(scored_by_set(models$shrunk)[["rsq_trad"]], 0.75, tolerance = 1e-12)

  })

  it("gives the biased models an R² below the good model's, as CCC, RPD and RRMSE count the bias, though each is perfectly correlated with the truth", {

    scored <- lapply(models, scored_by_set)
    metric <- function(m) vapply(scored, `[[`, numeric(1), m)

    for (biased in c("shifted", "shrunk")) {
      expect_equal(stats::cor(truth, models[[biased]])^2, 1, tolerance = 1e-12)
      expect_lt(metric("rsq_trad")[[biased]], metric("rsq_trad")[["good"]])
      expect_lt(metric("ccc")[[biased]],      metric("ccc")[["good"]])
      expect_lt(metric("rpd")[[biased]],      metric("rpd")[["good"]])
      expect_gt(metric("rrmse")[[biased]],    metric("rrmse")[["good"]])
    }

  })

  it("ranks the models alike by RPD, RRMSE and R², and differently by CCC", {

    scored <- lapply(models, scored_by_set)
    metric <- function(m) vapply(scored, `[[`, numeric(1), m)

    ## RPD and RRMSE read the errors' size: the shrunk model's are smaller
    ## than the noisy one's, and the shifted one's are the largest
    expect_identical(names(sort(metric("rpd"), decreasing = TRUE)),
                     c("good", "shrunk", "noisy", "shifted"))
    expect_identical(names(sort(metric("rrmse"))),
                     c("good", "shrunk", "noisy", "shifted"))

    ## CCC reads agreement with the truth, so shrinking costs more than noise
    expect_identical(names(sort(metric("ccc"), decreasing = TRUE)),
                     c("good", "noisy", "shifted", "shrunk"))

    ## R² is 1 - SSE/SST, a function of RPD on one truth, so it ranks as RPD
    ## does
    expect_identical(names(sort(metric("rsq_trad"), decreasing = TRUE)),
                     c("good", "shrunk", "noisy", "shifted"))

  })

})

## ===========================================================================
## rsq_trad: R² as 1 - SSE/SST
## ===========================================================================
## yardstick's rsq_trad, through both metric sets: equal to 1 - SSE/SST by
## hand on predictions that are good, biased, compressed, or constant (where
## the squared correlation and CCC are undefined), under every
## transformation; -Inf on measured values that are all the same.

describe("rsq_trad", {

  truth   <- c(3, 5, 6, 8, 9, 11, 12, 14, 15, 17)
  by_hand <- function(t, e) 1 - sum((t - e)^2) / sum((t - mean(t))^2)
  cases   <- list(
    good       = truth + c(0.3, -0.2, 0.1, -0.4, 0.2, -0.1, 0.3, -0.2, 0.1, -0.1),
    biased     = truth + 3,
    compressed = mean(truth) + 0.5 * (truth - mean(truth)),
    at_mean    = rep(mean(truth), length(truth)),
    flat_low   = rep(4, length(truth))
  )

  ## The estimate as tune hands it to the metric: on the transformed scale
  forward <- list(none = identity, log = function(y) log(y + 1),
                  log10 = function(y) log10(y + 1), sqrt = sqrt)

  it("is 1 - SSE/SST, as yardstick's rsq_trad is, through both metric sets and every transformation, constant predictions included", {

    for (name in names(cases)) {

      e    <- cases[[name]]
      want <- by_hand(truth, e)

      expect_equal(yardstick::rsq_trad_vec(truth, e), want, tolerance = 1e-12, label = name)

      scored <- compute_original_scale_metrics(truth, e)
      expect_equal(scored$.estimate[scored$.metric == "rsq_trad"], want, tolerance = 1e-12,
                   label = paste(name, "compute_original_scale_metrics()"))

      for (trans in names(forward)) {
        set <- tuning_metric_set(trans, metrics = "rsq_trad")
        got <- set(tibble::tibble(truth = truth, estimate = forward[[trans]](e)),
                   truth = truth, estimate = estimate)
        expect_equal(got$.estimate, want, tolerance = 1e-10, label = paste(name, trans))
      }

    }

    ## Written out: compressed halfway to the mean, 1 - 0.5^2; biased by 3 on
    ## a truth whose squares about the mean sum to 190, 1 - 90 / 190; at the
    ## truth's mean, 0; constant below it, negative
    expect_equal(by_hand(truth, cases$compressed), 0.75)
    expect_equal(by_hand(truth, cases$biased), 1 - 90 / 190)
    expect_equal(by_hand(truth, cases$at_mean), 0)
    expect_lt(by_hand(truth, cases$flat_low), 0)

  })

  it("is -Inf on measured values that are all the same, as yardstick's is, through both metric sets", {

    flat <- rep(5, 10)
    e    <- flat + c(0.3, -0.2, 0.1, -0.4, 0.2, -0.1, 0.3, -0.2, 0.1, -0.1)

    expect_identical(yardstick::rsq_trad_vec(flat, e), -Inf)

    scored <- compute_original_scale_metrics(flat, e)
    expect_identical(scored$.estimate[scored$.metric == "rsq_trad"], -Inf)

    got <- tuning_metric_set("none", metrics = "rsq_trad")(tibble::tibble(truth = flat, estimate = e),
                                                           truth = truth, estimate = estimate)
    expect_identical(got$.estimate, -Inf)

  })

})

## ===========================================================================
## metric_label(): the name a metric is printed under
## ===========================================================================

describe("metric_label()", {

  it("prints rsq_trad as R², and every other metric in upper case", {

    withr::local_options(cli.unicode = TRUE)

    expect_identical(metric_label(names(METRICS)),
                     c("RMSE", "RRMSE", "R\u00B2", "CCC", "RPD", "MAE"))
    expect_identical(metric_change_line("rmse", "rsq_trad", retune = FALSE),
                     "Ranking by R\u00B2, where evaluate() tuned by RMSE: each member keeps the hyperparameters RMSE chose.")

  })

  it("prints rsq_trad as R2 where the console cannot show Unicode", {

    withr::local_options(cli.unicode = FALSE)

    expect_identical(metric_label(names(METRICS)), c("RMSE", "RRMSE", "R2", "CCC", "RPD", "MAE"))

  })

})

describe("make_original_scale_metric()", {

  it("carries nothing of its caller's frame, so a tune task stays small", {

    ## tune serializes the metric set to a worker with every task, and the
    ## metric's functions keep make_original_scale_metric()'s frame, so an
    ## argument left a promise there would carry its caller's frame with it:
    ## here 40 MB, in the verbs the folds and the training rows. Each
    ## argument is the caller's own variable, so any left a promise carries
    ## the frame.
    in_a_heavy_frame <- function() {
      heavy          <- numeric(5e6)
      name           <- "rmse"
      vec_fn         <- yardstick::rmse_vec
      direction      <- "minimize"
      transformation <- "log"
      outcome_range  <- c(0, Inf)
      make_original_scale_metric(name, vec_fn, direction, transformation, outcome_range)
    }

    metric <- in_a_heavy_frame()

    expect_lt(length(serialize(metric, NULL)), 1e6)

    ## And it still scores the back-transformed estimate under its name
    scored <- metric(data.frame(truth = c(1, 2, 4), estimate = log1p(c(1, 2, 4))), truth, estimate)
    expect_identical(scored$.metric, "rmse")
    expect_equal(scored$.estimate, 0)

  })

})
