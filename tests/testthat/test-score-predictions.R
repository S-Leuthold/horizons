## ---------------------------------------------------------------------------
## Tests: score_predictions()
## ---------------------------------------------------------------------------
## The metrics against yardstick's own functions and the package's scorer of
## stored readings, the two ways in, configurations and groups, what `n`
## counts, coverage and the out-of-domain share, a real predict() output
## against its members' stored test readings, and every refusal.


## ---------------------------------------------------------------------------
## Shared data
## ---------------------------------------------------------------------------

## Eight samples, their predictions and their measured values, with a layer
## to group by
score_pairs <- function() {

  tibble::tibble(
    sample_id = paste0("S", 1:8),
    .pred     = c(1.10, 2.30, 2.70, 4.20, 4.90, 6.40, 6.80, 8.30),
    SOC       = c(1.00, 2.00, 3.00, 4.00, 5.00, 6.00, 7.00, 8.00),
    layer     = c("top", "top", "top", "top", "sub", "sub", "sub", "sub")
  )

}

## The predictions alone, and the measured values as a lab table
score_predicted <- function() score_pairs()[, c("sample_id", ".pred")]
score_lab       <- function() score_pairs()[, c("sample_id", "SOC", "layer")]

## Every metric's reading of one set of pairs, by name
estimates_of <- function(scores) stats::setNames(scores$.estimate, scores$.metric)

## The metrics every reading holds, in their order
SCORE_METRICS <- c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae", "bias", "rpiq")

## A fitted object of two members, 60 samples, no intervals or domain: the
## tests' evaluated object (make_fit_object()) fitted with no Bayesian
## re-tune
build_score_fit <- function() {

  obj <- make_fit_object(n = 60, n_configs = 2)
  obj$config$tuning$final_bayesian_iter <- 0L

  suppressWarnings(fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L))

}

score_fit <- function() memo_fixture("score_fit", build_score_fit)


## ---------------------------------------------------------------------------
## The metrics
## ---------------------------------------------------------------------------

describe("score_predictions() - the metrics", {

  it("scores the six stored metrics as compute_original_scale_metrics() and yardstick do", {

    pairs  <- score_pairs()
    scores <- score_predictions(pairs, truth = SOC)
    got    <- estimates_of(scores)

    stored <- compute_original_scale_metrics(pairs$SOC, pairs$.pred)
    expect_identical(got[stored$.metric], stats::setNames(stored$.estimate, stored$.metric))

    expect_equal(got[["rmse"]],     yardstick::rmse_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["rsq_trad"]], yardstick::rsq_trad_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["mae"]],      yardstick::mae_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["rrmse"]],    rrmse_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["ccc"]],      ccc_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["rpd"]],      rpd_vec(pairs$SOC, pairs$.pred))
    expect_equal(got[["rpiq"]],     yardstick::rpiq_vec(pairs$SOC, pairs$.pred))

  })

  it("scores the bias as prediction minus measurement, the reverse of yardstick's msd", {

    pairs <- score_pairs()
    bias  <- estimates_of(score_predictions(pairs, truth = SOC))[["bias"]]

    expect_equal(bias, mean(pairs$.pred - pairs$SOC))
    expect_equal(bias, -yardstick::msd_vec(pairs$SOC, pairs$.pred))

    ## Predictions that run high give a positive bias
    high <- pairs
    high$.pred <- high$SOC + 0.5
    expect_equal(estimates_of(score_predictions(high, truth = SOC))[["bias"]], 0.5)

  })

  it("returns the metrics in their order, with group and n, and no config_id without one", {

    scores <- score_predictions(score_pairs(), truth = SOC)

    expect_named(scores, c("group", ".metric", ".estimate", "n"))
    expect_identical(scores$.metric, SCORE_METRICS)
    expect_type(scores$group, "character")
    expect_true(all(is.na(scores$group)))
    expect_type(scores$n, "integer")
    expect_identical(unique(scores$n), 8L)

  })

  it("applies no transformation or bound to the predictions", {

    ## A prediction below zero and one far above the rest are scored as given
    pairs <- score_pairs()
    pairs$.pred[1] <- -3
    pairs$.pred[8] <- 80

    got <- estimates_of(score_predictions(pairs, truth = SOC))
    expect_equal(got[["rmse"]], sqrt(mean((pairs$.pred - pairs$SOC)^2)))

  })

})


## ---------------------------------------------------------------------------
## The two ways in
## ---------------------------------------------------------------------------

describe("score_predictions() - the two ways in", {

  it("gives the same rows with the measured values beside the predictions or joined to them", {

    beside <- score_predictions(score_pairs(), truth = SOC)
    joined <- score_predictions(score_predicted(), truth = SOC, source = score_lab())

    expect_identical(joined, beside)

  })

  it("takes a column name bare or quoted", {

    pairs <- score_pairs()

    expect_identical(score_predictions(pairs, truth = "SOC", estimate = ".pred"),
                     score_predictions(pairs, truth = SOC, estimate = .pred))
    expect_identical(score_predictions(score_predicted(), truth = "SOC", source = score_lab()),
                     score_predictions(score_predicted(), truth = SOC, source = score_lab()))

  })

  it("scores a column other than .pred as the estimate", {

    pairs <- score_pairs()
    names(pairs)[names(pairs) == ".pred"] <- "predicted"

    expect_identical(score_predictions(pairs, truth = SOC, estimate = predicted),
                     score_predictions(score_pairs(), truth = SOC))

  })

  it("joins on a key the two tables name differently", {

    lab <- score_lab()
    names(lab)[names(lab) == "sample_id"] <- "Lab_ID"

    expect_identical(score_predictions(score_predicted(), truth = SOC, source = lab,
                                       by = c(sample_id = "Lab_ID")),
                     score_predictions(score_pairs(), truth = SOC))

  })

  it("reads the measured values from a CSV file", {

    path <- withr::local_tempfile(fileext = ".csv")
    utils::write.csv(score_lab(), path, row.names = FALSE)

    expect_identical(score_predictions(score_predicted(), truth = SOC, source = path),
                     score_predictions(score_pairs(), truth = SOC))

  })

  it("reads a key of text of any class as the text it holds", {

    predicted <- score_predicted()
    predicted$sample_id <- factor(predicted$sample_id)

    expect_identical(score_predictions(predicted, truth = SOC, source = score_lab()),
                     score_predictions(score_pairs(), truth = SOC))

  })

})


## ---------------------------------------------------------------------------
## What n counts
## ---------------------------------------------------------------------------

describe("score_predictions() - the pairs scored", {

  it("leaves out unmeasured samples and missing predictions, and n counts the rest", {

    predicted <- score_predicted()
    predicted$.pred[2] <- NA
    lab <- score_lab()[-c(7, 8), ]

    scores <- score_predictions(predicted, truth = SOC, source = lab)

    ## Eight predicted, six measured, one of those not predicted
    expect_identical(unique(scores$n), 5L)

    kept <- score_pairs()[c(1, 3:6), ]
    expect_identical(scores, score_predictions(kept, truth = SOC))

  })

  it("scores predictions that repeat a sample row by row, the same through either way in", {

    ## Replicate scans predicted one row each: three rows for each of four
    ## samples, which the lab measured once
    lab       <- score_lab()[1:4, ]
    predicted <- tibble::tibble(sample_id = rep(lab$sample_id, each = 3),
                                .pred     = rep(lab$SOC, each = 3) + c(-0.2, 0.1, 0.4))

    beside <- score_predictions(dplyr::left_join(predicted, lab, by = "sample_id"), truth = SOC)

    ## Through source the predictions' key was refused for repeating, while the
    ## same rows joined by hand were scored
    joined <- expect_no_error(score_predictions(predicted, truth = SOC, source = lab))
    expect_identical(joined, beside)

    ## n counts rows, not samples
    expect_identical(unique(joined$n), 12L)
    expect_equal(estimates_of(joined)[["bias"]], 0.1)

    ## Under predict(config = "all"), the scans repeat within each configuration
    configs <- dplyr::bind_rows(tibble::add_column(predicted, config_id = "cfg_a"),
                                tibble::add_column(predicted, config_id = "cfg_b"))
    scores  <- expect_no_error(score_predictions(configs, truth = SOC, source = lab))
    expect_identical(scores[scores$config_id == "cfg_b", -1], beside)

  })

  it("gives every metric NA with fewer than two pairs", {

    lab <- score_lab()[1, ]

    scores <- score_predictions(score_predicted(), truth = SOC, source = lab)

    expect_identical(scores$.metric, SCORE_METRICS)
    expect_true(all(is.na(scores$.estimate)))
    expect_identical(unique(scores$n), 1L)

  })

})


## ---------------------------------------------------------------------------
## Configurations and groups
## ---------------------------------------------------------------------------

describe("score_predictions() - configurations and groups", {

  it("scores each configuration on its own rows, in the order they appear", {

    first  <- score_predicted()
    second <- score_predicted()
    second$.pred <- second$.pred + 1

    predicted <- dplyr::bind_rows(
      tibble::add_column(second, config_id = "cfg_b", .after = "sample_id"),
      tibble::add_column(first,  config_id = "cfg_a", .after = "sample_id")
    )

    scores <- score_predictions(predicted, truth = SOC, source = score_lab())

    expect_named(scores, c("config_id", "group", ".metric", ".estimate", "n"))
    expect_identical(unique(scores$config_id), c("cfg_b", "cfg_a"))

    one <- function(id, pred) {
      got <- scores[scores$config_id == id, -1]
      expect_identical(got, score_predictions(pred, truth = SOC, source = score_lab()))
    }

    one("cfg_a", first)
    one("cfg_b", second)

  })

  it("scores over every row first, then each group, in sorted order", {

    scores <- score_predictions(score_predicted(), truth = SOC, source = score_lab(), group = "layer")

    expect_identical(unique(scores$group), c(NA, "sub", "top"))
    expect_identical(scores$.metric, rep(SCORE_METRICS, 3))

    pairs <- score_pairs()
    expect_identical(scores[is.na(scores$group), ], score_predictions(pairs, truth = SOC))

    top <- scores[!is.na(scores$group) & scores$group == "top", ]
    expect_identical(top$.estimate, score_predictions(pairs[pairs$layer == "top", ], truth = SOC)$.estimate)
    expect_identical(unique(top$n), 4L)

  })

  it("orders text groups in byte order, the same in every locale", {

    ## Under en_US collation sort() gives a, Ap, b, Bt: the groups' order
    ## followed the session's locale
    suppressWarnings(withr::local_collate("en_US.UTF-8", .local_envir = environment()))
    skip_if_not(identical(sort(c("b", "Bt", "a")), c("a", "b", "Bt")), "no en_US collation here")

    lab <- score_lab()
    lab$layer <- c("Bt", "Bt", "a", "a", "Ap", "Ap", "b", "b")

    scores <- score_predictions(score_predicted(), truth = SOC, source = lab, group = "layer")

    expect_identical(unique(scores$group), c(NA, "Ap", "Bt", "a", "b"))

  })

  it("orders a factor's groups by its levels", {

    lab <- score_lab()
    lab$layer <- factor(lab$layer, levels = c("top", "sub"))

    scores <- score_predictions(score_predicted(), truth = SOC, source = lab, group = "layer")

    expect_identical(unique(scores$group), c(NA, "top", "sub"))

  })

  it("counts a row whose group is NA in the reading over every row only", {

    lab <- score_lab()
    lab$layer[c(1, 5)] <- NA

    scores <- score_predictions(score_predicted(), truth = SOC, source = lab, group = "layer")

    n_of <- function(g) unique(scores$n[if (is.na(g)) is.na(scores$group) else scores$group %in% g])

    expect_identical(n_of(NA), 8L)
    expect_identical(n_of("top"), 3L)
    expect_identical(n_of("sub"), 3L)

  })

  it("groups by a column of the predictions as well as of the source", {

    pairs  <- score_pairs()
    scores <- score_predictions(pairs, truth = SOC, group = "layer")

    expect_identical(scores, score_predictions(score_predicted(), truth = SOC,
                                               source = score_lab(), group = "layer"))

  })

  it("groups within each configuration", {

    predicted <- dplyr::bind_rows(
      tibble::add_column(score_predicted(), config_id = "cfg_a", .after = "sample_id"),
      tibble::add_column(score_predicted(), config_id = "cfg_b", .after = "sample_id")
    )

    scores <- score_predictions(predicted, truth = SOC, source = score_lab(), group = "layer")

    expect_identical(nrow(scores), 2L * 3L * length(SCORE_METRICS))
    expect_identical(scores$group[scores$config_id == "cfg_b"], rep(c(NA, "sub", "top"), each = length(SCORE_METRICS)))

  })

})


## ---------------------------------------------------------------------------
## Grouped data
## ---------------------------------------------------------------------------

## Two configurations of the eight samples, with different predictions, and
## a site beside the layer
score_two_configs <- function() {

  first  <- score_predicted()
  second <- score_predicted()
  second$.pred <- second$.pred + c(0.3, -0.2, 0.5, 0.1, -0.4, 0.2, 0.6, -0.1)

  dplyr::bind_rows(
    tibble::add_column(first,  config_id = "cfg_b", site = rep(c("x", "y"), 4), .after = "sample_id"),
    tibble::add_column(second, config_id = "cfg_a", site = rep(c("x", "y"), 4), .after = "sample_id")
  )

}

describe("score_predictions() - grouped data", {

  it("scores a data frame grouped by config_id rather than refusing it", {

    ## dplyr::select() on a grouped table adds the grouping column back, so
    ## .pred selected two columns and the call was refused for it
    predicted <- score_two_configs()

    grouped <- expect_no_error(
      score_predictions(dplyr::group_by(predicted, config_id), truth = SOC, source = score_lab())
    )

    ## config_id once, leading, in the grouping's order
    expect_named(grouped, c("config_id", "group", ".metric", ".estimate", "n"))
    expect_identical(unique(grouped$config_id), c("cfg_a", "cfg_b"))

    ## Each configuration's readings are the ungrouped call's
    ungrouped <- score_predictions(predicted, truth = SOC, source = score_lab())
    for (id in c("cfg_a", "cfg_b")) {
      expect_identical(grouped[grouped$config_id == id, ], ungrouped[ungrouped$config_id == id, ])
    }

  })

  it("reads a grouped source ungrouped", {

    ## Lab values averaged with group_by() and summarise() arrive grouped
    lab <- dplyr::group_by(score_lab(), sample_id)

    got <- expect_no_error(score_predictions(score_predicted(), truth = SOC, source = lab, group = "layer"))
    expect_identical(got, score_predictions(score_predicted(), truth = SOC, source = score_lab(), group = "layer"))

  })

  it("gives one set of readings per group, each the ungrouped call on that group's rows", {

    predicted <- score_two_configs()
    lab       <- score_lab()

    grouped <- score_predictions(dplyr::group_by(predicted, site), truth = SOC, source = lab, group = "layer")

    ## The grouping column leads, then what the ungrouped call returns
    expect_named(grouped, c("site", "config_id", "group", ".metric", ".estimate", "n"))
    expect_identical(unique(grouped$site), c("x", "y"))

    for (s in c("x", "y")) {
      want <- score_predictions(predicted[predicted$site == s, ], truth = SOC, source = lab, group = "layer")
      expect_identical(grouped[grouped$site == s, -1], want)
    }

  })

  it("agrees with group = on each group's numbers, and differs only in shape", {

    pairs <- score_pairs()

    by_dplyr <- score_predictions(dplyr::group_by(pairs, layer), truth = SOC)
    by_arg   <- score_predictions(pairs, truth = SOC, group = "layer")

    ## group_by() gives each layer only; group = gives every row, then each
    expect_identical(unique(by_dplyr$layer), c("sub", "top"))
    expect_identical(unique(by_arg$group), c(NA, "sub", "top"))

    for (layer in c("sub", "top")) {
      a <- by_dplyr[by_dplyr$layer == layer, ]
      b <- by_arg[!is.na(by_arg$group) & by_arg$group == layer, ]
      expect_identical(a$.metric, b$.metric)
      expect_identical(a$.estimate, b$.estimate)
      expect_identical(a$n, b$n)
    }

  })

  it("gives a group kept empty by .drop = FALSE one reading, every value NA", {

    pairs <- score_pairs()
    pairs$layer <- factor(pairs$layer, levels = c("top", "sub", "deep"))

    scores <- score_predictions(dplyr::group_by(pairs, layer, .drop = FALSE), truth = SOC)
    deep   <- scores[scores$layer == "deep", ]

    expect_identical(deep$.metric, SCORE_METRICS)
    expect_true(all(is.na(deep$.estimate)))
    expect_identical(unique(deep$n), 0L)

  })

  it("refuses a grouping column the output names its own", {

    pairs <- score_pairs()
    names(pairs)[names(pairs) == "layer"] <- "group"
    grouped <- dplyr::group_by(pairs, group)

    expect_error(score_predictions(grouped, truth = SOC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(grouped, truth = SOC))

  })

})


## ---------------------------------------------------------------------------
## Coverage and the out-of-domain share
## ---------------------------------------------------------------------------

describe("score_predictions() - coverage and the out-of-domain share", {

  it("adds coverage only when the interval columns exist, as interval_coverage() scores it", {

    pairs <- score_pairs()
    expect_false("coverage" %in% score_predictions(pairs, truth = SOC)$.metric)

    pairs$.pred_lower <- pairs$.pred - c(0.5, 0.1, 0.5, 0.1, 0.5, 0.5, 0.1, 0.5)
    pairs$.pred_upper <- pairs$.pred + 0.5
    pairs$.pred_upper[3] <- NA

    scores <- score_predictions(pairs, truth = SOC)
    row    <- scores[scores$.metric == "coverage", ]

    expected <- interval_coverage(pairs$SOC, tibble::tibble(
      .pred_lower = pairs$.pred_lower, .pred_upper = pairs$.pred_upper,
      .interval_width = pairs$.pred_upper - pairs$.pred_lower
    ))

    expect_identical(scores$.metric, c(SCORE_METRICS, "coverage"))
    expect_identical(row$.estimate, expected$test_coverage)
    expect_identical(row$n, 7L)

    ## Of seven rows with both bounds, two measured values lie below theirs
    expect_equal(row$.estimate, 5 / 7)

  })

  it("adds the out-of-domain share only when .ad_flag exists, over the measured rows with a flag", {

    pairs <- score_pairs()
    expect_false("ood_share" %in% score_predictions(pairs, truth = SOC)$.metric)

    pairs$.ad_flag <- c("Q1", "OOD", "Q2", NA, "Q4", "OOD", "Q1", "Q3")
    pairs$.pred[6] <- NA
    pairs$SOC[8]   <- NA

    scores <- score_predictions(pairs, truth = SOC)
    row    <- scores[scores$.metric == "ood_share", ]

    ## Seven measured rows, one without a flag: six, two of them OOD, one of
    ## those with no prediction
    expect_identical(scores$.metric, c(SCORE_METRICS, "ood_share"))
    expect_identical(row$n, 6L)
    expect_equal(row$.estimate, 2 / 6)

  })

  it("counts the rows predict() abstained on in the out-of-domain share", {

    ## Under abstain_ood = TRUE, predict() leaves an out-of-domain row's
    ## prediction and bounds NA; the share was over complete pairs only, so
    ## it could only be 0
    pairs <- score_pairs()
    pairs$.ad_flag <- c("Q1", "OOD", "Q2", "OOD", "Q3", "Q1", "OOD", "Q2")
    pairs$.pred[pairs$.ad_flag == "OOD"] <- NA

    scores <- score_predictions(pairs, truth = SOC)
    row    <- scores[scores$.metric == "ood_share", ]

    expect_equal(row$.estimate, 3 / 8)
    expect_identical(row$n, 8L)

    ## The other readings count the five rows with a prediction
    expect_identical(scores$n[scores$.metric == "rmse"], 5L)

  })

  it("gives both NA with nothing to count", {

    pairs <- score_pairs()
    pairs$.pred_lower <- NA_real_
    pairs$.pred_upper <- NA_real_
    pairs$.ad_flag    <- NA_character_

    scores <- score_predictions(pairs, truth = SOC)
    extra  <- scores[scores$.metric %in% c("coverage", "ood_share"), ]

    expect_true(all(is.na(extra$.estimate)))
    expect_identical(extra$n, c(0L, 0L))

  })

})


## ---------------------------------------------------------------------------
## A real predict() output
## ---------------------------------------------------------------------------

describe("score_predictions() - predict()'s output", {

  it("reproduces each member's stored test readings from predict() on the test rows", {

    fitted   <- score_fit()
    analysis <- fitted$data$analysis
    test_ids <- unique(fitted$models$test_predictions$sample_id)

    new       <- analysis[analysis$sample_id %in% test_ids, setdiff(names(analysis), "SOC")]
    predicted <- predict(fitted, new, config = "all")

    scores <- score_predictions(predicted, truth = SOC, source = analysis[, c("sample_id", "SOC")])

    stored <- fitted$models$metrics
    stored <- stored[stored$set == "test" & is.na(stored$group), ]

    for (id in fitted$models$results$config_id) {

      got  <- scores[scores$config_id == id & scores$.metric %in% names(METRICS), ]
      want <- stored[stored$config_id == id, ]

      expect_identical(got$.metric, want$.metric)
      expect_equal(got$.estimate, want$.estimate)
      expect_identical(unique(got$n), length(test_ids))

    }

  })

})


## ---------------------------------------------------------------------------
## Refusals
## ---------------------------------------------------------------------------

describe("score_predictions() - refusals", {

  it("refuses data that is not a data frame, or has no rows", {

    expect_error(score_predictions(list(.pred = 1, SOC = 1), truth = SOC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(list(.pred = 1, SOC = 1), truth = SOC))

    expect_error(score_predictions(score_pairs()[0, ], truth = SOC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_pairs()[0, ], truth = SOC))

  })

  it("refuses a missing truth, a column not there, and a name that selects more than one", {

    pairs <- score_pairs()

    expect_error(score_predictions(pairs), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs))

    expect_error(score_predictions(pairs, truth = OC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs, truth = OC))

    expect_error(score_predictions(pairs[, c("sample_id", "SOC")], truth = SOC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs[, c("sample_id", "SOC")], truth = SOC))

    expect_error(score_predictions(score_predicted(), truth = OC, source = score_lab()), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_predicted(), truth = OC, source = score_lab()))

    expect_error(score_predictions(pairs, truth = c(SOC, .pred)), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs, truth = c(SOC, .pred)))

  })

  it("refuses a column that does not hold plain numbers", {

    pairs <- score_pairs()

    expect_error(score_predictions(pairs, truth = layer), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs, truth = layer))

    pairs$SOC <- structure(pairs$SOC, class = "measurement")
    expect_error(score_predictions(pairs, truth = SOC), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(pairs, truth = SOC))

  })

  it("refuses a truth column in both tables, and a group column in neither or both", {

    expect_error(score_predictions(score_pairs(), truth = SOC, source = score_lab()), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_pairs(), truth = SOC, source = score_lab()))

    expect_error(score_predictions(score_pairs(), truth = SOC, group = "depth"), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_pairs(), truth = SOC, group = "depth"))

    expect_error(score_predictions(score_predicted(), truth = SOC, source = score_lab(), group = "depth"),
                 class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE,
                    score_predictions(score_predicted(), truth = SOC, source = score_lab(), group = "depth"))

    predicted <- score_pairs()[, c("sample_id", ".pred", "layer")]
    expect_error(score_predictions(predicted, truth = SOC, source = score_lab(), group = "layer"),
                 class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE,
                    score_predictions(predicted, truth = SOC, source = score_lab(), group = "layer"))

    expect_error(score_predictions(score_pairs(), truth = SOC, group = c("layer", "sample_id")),
                 class = "horizons_error_input")

  })

  it("refuses a truth or group naming the source's key column under a named by", {

    ## The join keeps the predictions' sample_id and drops the lab's Lab_ID: a
    ## group of Lab_ID was dropped with it, silently, leaving the reading over
    ## every row only
    predicted <- score_predicted()
    lab       <- score_lab()
    names(lab)[names(lab) == "sample_id"] <- "Lab_ID"
    key       <- c(sample_id = "Lab_ID")

    err <- tryCatch(score_predictions(predicted, truth = SOC, source = lab, by = key, group = "Lab_ID"),
                    error = identity)
    expect_s3_class(err, "horizons_error_input")

    expect_snapshot(error = TRUE, cnd_class = TRUE,
                    score_predictions(predicted, truth = SOC, source = lab, by = key, group = "Lab_ID"))

    ## A numeric key named as truth failed inside the metrics, unclassed
    predicted <- score_predicted()
    predicted$sample_id <- seq_len(nrow(predicted))
    numbered  <- tibble::tibble(lab_no = seq_len(nrow(predicted)), SOC = score_lab()$SOC)

    err <- tryCatch(score_predictions(predicted, truth = lab_no, source = numbered,
                                      by = c(sample_id = "lab_no")),
                    error = identity)
    expect_s3_class(err, "horizons_error_input")
    expect_match(conditionMessage(err), "`truth` names lab_no, the source's join column", fixed = TRUE)

  })

  it("refuses a by that names no column as an input error", {

    ## An empty by used to fail inside the key check with base R's unclassed
    ## "argument is of length zero"
    for (by in list(NULL, character(0), NA_character_)) {

      err <- tryCatch(score_predictions(score_predicted(), truth = SOC, source = score_lab(), by = by),
                      error = identity)
      expect_s3_class(err, "horizons_error_input")
      expect_identical(rlang::call_name(err$call), "score_predictions")

    }

    predicted <- score_predicted()
    lab       <- score_lab()
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(predicted, truth = SOC, source = lab, by = character(0)))

  })

  it("refuses a source that is neither a data frame nor a file", {

    expect_error(score_predictions(score_predicted(), truth = SOC, source = 1), class = "horizons_error_input")
    expect_error(score_predictions(score_predicted(), truth = SOC, source = "no/such/file.csv"),
                 class = "horizons_error_input")

  })

  it("refuses NA keys on either side", {

    predicted <- score_predicted()
    predicted$sample_id[2] <- NA
    lab <- score_lab()
    lab$sample_id[c(3, 4)] <- NA

    expect_error(score_predictions(predicted, truth = SOC, source = lab), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(predicted, truth = SOC, source = lab))

  })

  it("refuses a key repeated in the source", {

    lab <- score_lab()
    lab$sample_id[2] <- "S1"

    expect_error(score_predictions(score_predicted(), truth = SOC, source = lab), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_predicted(), truth = SOC, source = lab))

  })

  it("refuses keys of types that cannot join, and a join that matches nothing", {

    lab <- score_lab()
    lab$sample_id <- seq_len(nrow(lab))

    expect_error(score_predictions(score_predicted(), truth = SOC, source = lab), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_predicted(), truth = SOC, source = lab))

    lab <- score_lab()
    lab$sample_id <- tolower(lab$sample_id)

    expect_error(score_predictions(score_predicted(), truth = SOC, source = lab), class = "horizons_error_input")
    expect_snapshot(error = TRUE, cnd_class = TRUE, score_predictions(score_predicted(), truth = SOC, source = lab))

  })

  it("says, as add_response() does, when a case or whitespace difference would match", {

    ## The lab's ids are lower case and the predictions' upper case, so the
    ## hint raises the source's case
    lab <- score_lab()
    lab$sample_id <- tolower(lab$sample_id)

    err <- tryCatch(score_predictions(score_predicted(), truth = SOC, source = lab), error = identity)
    expect_s3_class(err, "horizons_error_input")
    expect_match(conditionMessage(err),
                 "This looks like a case mismatch: try `mutate(source, sample_id = toupper(sample_id))`.",
                 fixed = TRUE)

    ## Stray spaces in the lab's ids, under a key the two tables name
    ## differently
    lab <- score_lab()
    lab$sample_id <- paste0(" ", lab$sample_id)
    names(lab)[names(lab) == "sample_id"] <- "Lab_ID"

    err <- tryCatch(score_predictions(score_predicted(), truth = SOC, source = lab, by = c(sample_id = "Lab_ID")),
                    error = identity)
    expect_s3_class(err, "horizons_error_input")
    expect_match(conditionMessage(err),
                 "This looks like a whitespace issue: try `mutate(source, Lab_ID = trimws(Lab_ID))`.",
                 fixed = TRUE)
    expect_no_match(conditionMessage(err), "case mismatch", fixed = TRUE)

    ## Stray spaces in the predictions' ids: the hint says they are there, as
    ## trimming the source would match nothing
    predicted <- score_predicted()
    predicted$sample_id <- paste0(predicted$sample_id, " ")

    err <- tryCatch(score_predictions(predicted, truth = SOC, source = score_lab()), error = identity)
    expect_match(conditionMessage(err),
                 "This looks like a whitespace issue: the spaces are in the prediction data's sample_id, so trim them there.",
                 fixed = TRUE)

    ## Spaces on both sides: only trimming both matches
    lab <- score_lab()
    lab$sample_id <- paste0(" ", lab$sample_id)

    err <- tryCatch(score_predictions(predicted, truth = SOC, source = lab), error = identity)
    expect_match(conditionMessage(err),
                 "This looks like a whitespace issue: sample_id matches more samples with surrounding spaces ignored, so trim the spaces from both keys.",
                 fixed = TRUE)

  })

})
