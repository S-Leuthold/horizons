## ---------------------------------------------------------------------------
## Tests: Back-transform utilities
## ---------------------------------------------------------------------------

describe("back_transform_predictions()", {

  it("handles NA values gracefully", {

    preds <- c(1, NA, 3, NA, 5)

    result_log  <- back_transform_predictions(preds, "log")
    result_sqrt <- back_transform_predictions(preds, "sqrt")

    expect_equal(sum(is.na(result_log)), 2)
    expect_equal(sum(is.na(result_sqrt)), 2)
    expect_true(is.finite(result_log[1]))
    expect_true(is.finite(result_sqrt[1]))

  })

  it("handles empty vectors", {

    result <- back_transform_predictions(numeric(0), "log")
    expect_length(result, 0)

  })

  it("handles NULL input", {

    result <- back_transform_predictions(NULL, "log")
    expect_null(result)

  })

  it("is case-insensitive", {

    preds <- c(0.5, 1.0, 1.5)

    expect_equal(
      back_transform_predictions(preds, "LOG"),
      back_transform_predictions(preds, "log")
    )

    expect_equal(
      back_transform_predictions(preds, "Sqrt"),
      back_transform_predictions(preds, "sqrt")
    )

  })

  it("refuses an unknown transformation as a bug, since the doors refuse one first (#234)", {

    ## Serving it untransformed was the defect: predictions on the wrong scale
    expect_error(back_transform_predictions(c(1, 2, 3), "boxcox"),
                 "boxcox", class = "horizons_error_internal")

  })

  it("treats \"notrans\", \"na\", \"\" and NA as unknown, as it treats \"boxcox\"", {

    ## "none" is the only spelling of no transformation, so these are never
    ## mistaken for it, and are refused as a bug
    preds <- c(1, 2, 3)

    for (trans in list("notrans", "NoTrans", "na", "NA", "", NA)) {

      label <- deparse(trans)

      expect_error(back_transform_predictions(preds, trans),
                   class = "horizons_error_internal", label = label)

    }

  })

  it("raises no warning on large or negative transformed values", {

    ## Large log-scale values are the response bound's to report, where
    ## predict() serves them; a negative sqrt-scale value is set to 0, which is
    ## correctness rather than a departure.
    expect_silent(back_transform_predictions(c(1, 2, 60), "log"))
    expect_silent(back_transform_predictions(c(1, 2, 60), "log10"))
    expect_silent(back_transform_predictions(c(1, -0.5, 3), "sqrt"))

  })

  it("clamps negative sqrt predictions to 0 rather than squaring them", {

    ## Regression guard: the clamp is correctness, not a warning; a negative
    ## sqrt-scale value must be floored to 0 (not squared into a wrong
    ## positive, e.g. -0.5 -> 0.25).
    result <- back_transform_predictions(c(1, -0.5, 3), "sqrt")

    expect_equal(result[2], 0)        # clamped, NOT 0.25
    expect_equal(result, c(1, 0, 9))  # 1^2, clamp, 3^2

  })

  it("floors negative original-scale output at zero for every transformation (#53)", {

    ## log / log10: a transformed-scale value below 0 back-transforms below 0
    ## (exp(-2) - 1 = -0.86). Deploy floors it; evaluation must score the same
    ## vector. "none": a model can predict a negative clay percent directly.
    expect_equal(back_transform_predictions(c(-2, 0, 1),   "log"),
                 c(0, 0, exp(1) - 1))
    expect_equal(back_transform_predictions(c(-2, 0, 1),   "log10"),
                 c(0, 0, 9))
    expect_equal(back_transform_predictions(c(-1, 0, 2.5), "none"),
                 c(0, 0, 2.5))

    ## NAs survive the floor
    expect_equal(back_transform_predictions(c(-1, NA), "none"), c(0, NA))

  })

  it("is an exact round-trip: inverse(forward(y)) == y for every transform", {

    ## Property test that would have caught the original exp(x) vs exp(x)-1
    ## bug. Forward transforms mirror the recipe steps:
    ##   log   -> log(y + 1)     sqrt  -> sqrt(y)     log10 -> log10(y + 1)
    y <- c(0.1, 1, 5, 42, 100)

    expect_equal(back_transform_predictions(log(y + 1),   "log"),   y, tolerance = 1e-10)
    expect_equal(back_transform_predictions(sqrt(y),      "sqrt"),  y, tolerance = 1e-10)
    expect_equal(back_transform_predictions(log10(y + 1), "log10"), y, tolerance = 1e-10)
    expect_equal(back_transform_predictions(y,            "none"),  y, tolerance = 1e-10)

  })

})

describe("apply_response_bound()", {

  ## predict() applies the bound to the original-scale predictions
  ## back_transform_predictions() returns, so these compose the two. The
  ## bound is silent: predict() reports what it clamped (log_winsorized()).

  it("applies after the floor, so both hold at once", {

    expect_silent(
      r <- apply_response_bound(back_transform_predictions(c(-3, 0.5, 10), "log"), 5)
    )

    expect_equal(r$values, c(0, exp(0.5) - 1, 5))
    expect_identical(r$over, c(FALSE, FALSE, TRUE))

  })

  it("winsorizes log-scale blow-ups to the bound and marks what it clamped", {

    ## The 257 g/kg escape: an unconstrained log-scale prediction inflates
    ## through exp() to a physically impossible value. With a bound supplied,
    ## the output is clamped to exactly the bound.
    preds <- c(1, 2, 7)  # exp(7) - 1 = 1095.6

    result <- apply_response_bound(back_transform_predictions(preds, "log"), 100)

    expect_equal(result$values[3], 100)
    expect_equal(result$values[1:2], exp(c(1, 2)) - 1, tolerance = 1e-10)
    expect_identical(result$over, c(FALSE, FALSE, TRUE))

  })

  it("applies the bound uniformly across all transforms", {

    bound <- function(x, trans) apply_response_bound(back_transform_predictions(x, trans), 100)$values

    expect_equal(bound(c(1, 500), "none")[2],  100)
    expect_equal(bound(c(1, 30),  "sqrt")[2],  100)   # 30^2 = 900 -> clamped
    expect_equal(bound(c(1, 4),   "log10")[2], 100)   # 10^4 - 1 = 9999 -> clamped

  })

  it("round-trip stays exact when nothing exceeds a generous bound", {

    y <- c(0.1, 1, 5, 42, 100)

    r <- apply_response_bound(back_transform_predictions(log(y + 1), "log"), 1e6)

    expect_equal(r$values, y, tolerance = 1e-10)
    expect_false(any(r$over))

  })

  it("passes NA values through unclamped when a bound is supplied", {

    result <- apply_response_bound(back_transform_predictions(c(1, NA, 7), "log"), 100)

    expect_true(is.na(result$values[2]))
    expect_equal(result$values[3], 100)
    expect_identical(result$over, c(FALSE, FALSE, TRUE))

  })

  it("is a no-op without a bound", {

    expect_identical(apply_response_bound(c(1, 1e9), NULL),
                     list(values = c(1, 1e9), over = c(FALSE, FALSE)))

  })

})

describe("log_winsorized()", {

  it("collects one applicability warning naming the count, the largest value and the samples", {

    values  <- c(1, 2, exp(7) - 1)
    report  <- winsorized_report(c("a", "b", "c"), values,
                                 apply_response_bound(values, 100), 100)
    col     <- log_open("predict")

    log_winsorized(col, list(report, NULL))
    rows <- log_rows(col)

    expect_identical(rows$topic, "applicability")
    expect_match(rows$message, "1 sample was predicted above the response upper bound", fixed = TRUE)
    expect_match(rows$message, "1095.63", fixed = TRUE)
    expect_identical(rows$ids[[1]], "c")

  })

  it("counts samples, not predictions, and gives each configuration's count", {

    values <- c(200, 300)
    report <- winsorized_report(c("a", "b"), values,
                                apply_response_bound(values, 100), 100)
    col    <- log_open("predict")

    log_winsorized(col, list(cfg_1 = report, cfg_2 = report))
    rows <- log_rows(col)

    expect_identical(rows$n, 2L)
    expect_identical(rows$ids[[1]], c("a", "b"))
    expect_match(rows$message, "2 samples were predicted above", fixed = TRUE)
    expect_match(rows$message, '"cfg_1" 2, "cfg_2" 2', fixed = TRUE)

  })

  it("adds nothing when nothing was winsorized", {

    col <- log_open("predict")
    log_winsorized(col, list(NULL, NULL))
    expect_length(col$events, 0)

  })

})

describe("compute_original_scale_metrics()", {

  it("drops NA pairs before computing", {

    truth    <- c(1, 2, NA, 4, 5)
    estimate <- c(1.1, NA, 2.8, 4.1, 4.9)

    result <- compute_original_scale_metrics(truth, estimate)

    ## The same metrics as the 3 complete pairs alone: (1,1.1), (4,4.1), (5,4.9)
    expect_s3_class(result, "tbl_df")
    expect_identical(result$.metric, names(METRICS))
    expect_equal(result, compute_original_scale_metrics(c(1, 4, 5), c(1.1, 4.1, 4.9)))
    expect_identical(unique(result$n), 3L)
    expect_false(anyNA(result$.estimate))

    ## Pairs are dropped before the count, so one complete pair is too few:
    ## every metric NA, counted, and no warning
    expect_no_warning(short <- compute_original_scale_metrics(c(1, 2, NA), c(1.1, NA, 3)))
    expect_identical(names(short), names(result))
    expect_identical(short$.metric, result$.metric)
    expect_identical(short$.estimator, result$.estimator)
    expect_true(all(is.na(short$.estimate)))
    expect_identical(unique(short$n), 1L)

  })

  it("returns a row per metric, each NA, with no warning, when no pair is complete", {

    expect_no_warning(result <- compute_original_scale_metrics(NA_real_, NA_real_))

    ## The same rows, in the same order, as a table that was scored
    expect_identical(result$.metric, names(METRICS))
    expect_identical(result$.metric, compute_original_scale_metrics(c(1, 4, 5), c(1.1, 4.1, 4.9))$.metric)
    expect_identical(result$.estimate, rep(NA_real_, length(METRICS)))
    expect_identical(unique(result$n), 0L)

    ## The reason a configuration's row gives for them
    expect_identical(metrics_na_reason(result),
                     "The test-set metrics are NA: 0 test rows have both an observed value and a prediction, and they need two.")
    expect_null(metrics_na_reason(compute_original_scale_metrics(c(1, 4, 5), c(1.1, 4.1, 4.9))))

  })

})

describe("score_set()", {

  truth    <- c(1, 2, 3, 4, 5)
  estimate <- c(1.1, 2.2, 7, 5, NA)

  it("scores the estimates themselves, and counts nothing, with no bound", {

    got <- score_set(truth, estimate)

    expect_identical(got$metrics, compute_original_scale_metrics(truth, estimate))
    expect_identical(got$n_bounded, NA_integer_)
    expect_identical(got$pred, estimate)
    expect_identical(got$pred_unbounded, estimate)

  })

  it("scores the predictions bounded as predict() bounds them, counting the values above the bound, and neither one at it nor an NA", {

    got <- score_set(truth, estimate, bound = 5)

    expect_identical(got$pred, c(1.1, 2.2, 5, 5, NA))
    expect_identical(got$pred_unbounded, estimate)
    expect_identical(got$n_bounded, 1L)
    expect_identical(got$metrics, compute_original_scale_metrics(truth, c(1.1, 2.2, 5, 5, NA)))

    expect_identical(score_set(truth[1:3], c(1, 2, 3), bound = 5)$n_bounded, 0L)

  })

})

describe("bounded_note() and metrics_not_finite_reason()", {

  it("says how many predictions of a set the bound changed, the bound and the largest value it replaced, and nothing when it changed none or was off", {

    truth <- c(1, 2, 3)
    got   <- score_set(truth, c(1, 9.123, 12.456), bound = 5)

    expect_identical(bounded_note(got, "test"),
                     "2 test predictions were above the response upper bound (5) and scored at it; the largest was 12.46.")
    expect_identical(bounded_note(score_set(truth, c(1, 2, 6), bound = 5), "train"),
                     "1 training prediction was above the response upper bound (5) and scored at it; the largest was 6.")
    expect_null(bounded_note(score_set(truth, c(1, 2, 3), bound = 5), "test"))
    expect_null(bounded_note(score_set(truth, c(1, 2, 30)), "test"))

  })

  it("names the overflow when a scored prediction is infinite, per set, and nothing for finite or NA predictions", {

    expect_identical(metrics_not_finite_reason(score_set(c(1, 2, 3), c(1, Inf, 3)), "test"),
                     "The test-set metrics are not finite: a back-transformed prediction overflowed.")
    expect_identical(metrics_not_finite_reason(score_set(c(1, 2, 3), c(1, Inf, 3)), "train"),
                     "The training-set metrics are not finite: a back-transformed prediction overflowed.")
    expect_null(metrics_not_finite_reason(score_set(c(1, 2, 3), c(1, NA, 3)), "test"))
    expect_null(metrics_not_finite_reason(score_set(c(1, 2, 3), c(1, 2, 3)), "test"))

    ## Bounded, the overflow is the bound, and finite
    expect_null(metrics_not_finite_reason(score_set(c(1, 2, 3), c(1, Inf, 3), bound = 5), "test"))

  })

})

describe("score_rows()", {

  it("refuses predictions that do not line up with the rows they score and are kept beside", {

    ## A workflow whose predict() returns one value for three rows, as a
    ## recipe step that drops rows at bake would shorten them
    short <- structure(list(), class = "horizons_test_short_workflow")
    registerS3method("predict", "horizons_test_short_workflow",
                     function(object, new_data, ...) tibble::tibble(.pred = 1), envir = asNamespace("stats"))

    rows <- tibble::tibble(sample_id = c("a", "b", "c"), SOC = c(1, 2, 3))
    err  <- tryCatch(score_rows(short, rows, "test", "SOC", "none", c(0, Inf), NULL),
                     horizons_error_internal = function(e) e)

    expect_s3_class(err, "horizons_error_internal")
    expect_match(if (inherits(err, "condition")) conditionMessage(err) else "",
                 "The test predictions do not line up with the test rows", fixed = TRUE)

  })

})

describe("score_lines()", {

  it("says what a scored set's bound changed and, with the bound off, why its metrics are not finite, for whose predictions they were", {

    truth <- c(1, 2, 3)

    ## The bound on: the count, the bound and the largest value it replaced
    expect_identical(score_lines(score_set(truth, c(1, Inf, 7), bound = 5), "train"),
                     "2 training predictions were above the response upper bound (5) and scored at it; the largest was Inf.")
    expect_identical(score_lines(score_set(truth, c(1, 9, 3), bound = 5), "test", "the ensemble's"),
                     "1 of the ensemble's test predictions was above the response upper bound (5) and scored at it; the largest was 9.")

    ## The bound off: the overflow's reason, and nothing more
    expect_identical(score_lines(score_set(truth, c(1, Inf, 3)), "test"),
                     "The test-set metrics are not finite: a back-transformed prediction overflowed.")
    expect_identical(score_lines(score_set(truth, c(1, Inf, 3)), "test", "member \"cfg_001\"'s"),
                     "Member \"cfg_001\"'s test-set metrics are not finite: a back-transformed prediction overflowed.")

    ## Nothing to say
    expect_null(score_lines(score_set(truth, c(1, 2, 3), bound = 5), "test"))
    expect_null(score_lines(score_set(truth, c(1, 2, 3)), "train"))

  })

})
