## ---------------------------------------------------------------------------
## Tests: relations the results keep
## ---------------------------------------------------------------------------
## A model's results have no exact expected value, but horizons promises
## relations between results: the same rows under other ids give the same
## results, spectra given in either wavenumber order give the same object,
## an outcome in other units scales the errors and leaves the rest alone,
## and an outcome with no relation to the spectra scores no skill. Each test
## runs the verbs from spectra() on simulated spectra and compares two runs.
## Every relation first shows the base run learned something, since two runs
## that learned nothing are identical for no reason.


## ---------------------------------------------------------------------------
## Fixtures
## ---------------------------------------------------------------------------

## spectra() to evaluate(), and fit() when `do_fit`, on the given rows and
## outcome: resampled to 10 cm-1, SNV and first derivative, three folds and a
## grid of two, sequential. Builders call it, so it runs under their seed.
run_relations <- function(spectra_df, response, models = c("plsr", "rf"),
                          feature_selection = c("none", "correlation"),
                          preprocessing = "snv_deriv1", resample = 10,
                          do_fit = TRUE, seed = 307L, prune = TRUE) {

  pool <- spectra(spectra_df, id_col = "sample_id") |>
    standardize(resample = resample) |>
    add_response(source = response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = models,
                          preprocessing = preprocessing,
                          feature_selection = feature_selection,
                          cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L)

  evaluated <- evaluate(configured, seed = seed, prune = prune,
                        control = control_horizons(allow_par = FALSE))

  fitted <- if (do_fit) fit(evaluated, n_best = 2L, control = control_horizons(allow_par = FALSE))

  list(pool = pool, evaluated = evaluated, fitted = fitted)

}

## The base run: 240 simulated spectra on the standard axis through every
## verb, two engines and two selections, and 20 more spectra held back for
## predict()
build_relations_base <- function() {

  sim  <- withr::with_seed(42L, make_peak_spectra(260))
  rows <- seq_len(240)

  out     <- run_relations(sim$spectra[rows, ], sim$response[rows, ])
  out$new <- standardize(spectra(sim$spectra[-rows, ], id_col = "sample_id"), resample = 10)
  out$predicted <- predict(out$fitted, out$new)
  out$sim <- sim
  out

}

relations_base <- function() memo_fixture("relations_base", build_relations_base)

## The base run's rows in the same order under other ids, whose sort order
## differs from the originals'. `ids` maps each original id to its new one.
build_relations_relabelled <- function() {

  sim  <- withr::with_seed(42L, make_peak_spectra(260))
  rows <- seq_len(240)
  ids  <- stats::setNames(withr::with_seed(11L, sprintf("ZQ-%05d", sample(99999L, 260L))),
                          sim$spectra$sample_id)

  relabel <- function(df) {
    df$sample_id <- unname(ids[df$sample_id])
    df
  }

  out     <- run_relations(relabel(sim$spectra[rows, ]), relabel(sim$response[rows, ]))
  out$new <- standardize(spectra(relabel(sim$spectra[-rows, ]), id_col = "sample_id"), resample = 10)
  out$predicted <- predict(out$fitted, out$new)
  out$ids <- ids
  out

}

relations_relabelled <- function() memo_fixture("relations_relabelled", build_relations_relabelled)

## The base run's two configurations without selection, on the same spectra
## with the outcome times `k`
build_relations_scaled <- function(k, models = c("plsr", "rf")) {

  sim  <- withr::with_seed(42L, make_peak_spectra(260))
  rows <- seq_len(240)
  response <- sim$response[rows, ]
  response$SOC <- response$SOC * k

  run_relations(sim$spectra[rows, ], response, models = models,
                feature_selection = "none", do_fit = FALSE)$evaluated

}

relations_scaled <- function(k, models = c("plsr", "rf")) {
  memo_fixture(paste0("relations_scaled_", k), build_relations_scaled, k = k, models = models)
}

## The metric columns of evaluate()'s results, test and cross-validated
metric_columns <- function(results) {
  m <- c("rmse", "rrmse", "rsq", "ccc", "rpd", "mae")
  results[, c("config_id", m, paste0("cv_", m))]
}

## Independent noise bands, where a selection made with the folds' held-out
## rows has room to show: `n` rows of 851 bands on a 4 cm-1 axis with no
## shape in common, and an outcome that is the sum of six bands plus noise,
## shifted positive. `permute` (a seed) shuffles the outcome under it.
noise_bands <- function(n = 120L, seed = 42L, permute = NULL) {

  sim <- withr::with_seed(seed, {
    X <- matrix(stats::rnorm(n * 851L), nrow = n)
    colnames(X) <- paste0("wn_", seq(4000, by = -4, length.out = 851L))
    y <- 10 + 2 * rowSums(X[, c(50, 51, 52, 300, 301, 302)]) + stats::rnorm(n, sd = 0.5)
    spectra <- tibble::as_tibble(X)
    spectra$sample_id <- sprintf("N%03d", seq_len(n))
    list(spectra = spectra, response = tibble::tibble(sample_id = spectra$sample_id, SOC = y - min(y) + 1))
  })

  if (!is.null(permute)) sim$response$SOC <- withr::with_seed(permute, sample(sim$response$SOC))

  sim

}

## One configuration through evaluate() on noise bands, unpruned, since a
## permuted outcome's RPD sits near the default prune threshold of 1
build_noise_run <- function(model, feature_selection, permute = NULL, seed = 42L) {

  sim  <- noise_bands(seed = seed, permute = permute)
  pool <- spectra(sim$spectra, id_col = "sample_id") |>
    standardize(resample = 4, trim = NULL) |>
    add_response(source = sim$response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = model, preprocessing = "raw",
                          feature_selection = feature_selection,
                          cv_folds = 5L, grid_size = 3L, bayesian_iter = 0L)

  evaluate(configured, seed = 307L, prune = FALSE, control = control_horizons(allow_par = FALSE))

}

noise_run <- function(model, feature_selection, permute = NULL) {
  memo_fixture(paste("noise_run", model, feature_selection, if (is.null(permute)) "learned" else permute),
               build_noise_run, model = model, feature_selection = feature_selection, permute = permute)
}


## ---------------------------------------------------------------------------
## Relabelled sample ids
## ---------------------------------------------------------------------------

describe("relations - relabelled sample ids", {

  it("give identical results through evaluate(), fit() and predict()", {

    skip_unless_slow_tier()

    base  <- relations_base()
    relab <- relations_relabelled()

    ## The base run learned, so identical results are not two runs of nothing
    expect_fits_nontrivial(base$evaluated)

    ## The same rows in the same order, under ids that sort in another order:
    ## a split or folds drawn in the ids' order would differ
    old <- base$pool$data$analysis$sample_id
    new <- relab$pool$data$analysis$sample_id
    expect_identical(new, unname(relab$ids[old]))
    expect_false(identical(order(new), order(old)))

    a <- base$evaluated$evaluation
    b <- relab$evaluated$evaluation
    expect_identical(metric_columns(b$results), metric_columns(a$results))
    expect_identical(b$results$best_params, a$results$best_params)
    expect_identical(b$best_config, a$best_config)

    fa <- base$fitted$models
    fb <- relab$fitted$models
    numeric_columns <- function(r) r[, vapply(r, is.numeric, logical(1)) & names(r) != "runtime_secs"]
    expect_identical(numeric_columns(fb$results), numeric_columns(fa$results))
    expect_identical(fb$cv_predictions$sample_id, unname(relab$ids[fa$cv_predictions$sample_id]))
    expect_identical(fb$cv_predictions$.pred, fa$cv_predictions$.pred)

    ## The intervals ran for every member, and their scores and measured
    ## coverage are the same
    expect_false(any(vapply(fa$uq, is.null, logical(1))))
    expect_identical(lapply(fb$uq, `[[`, "scores"), lapply(fa$uq, `[[`, "scores"))
    expect_identical(lapply(fb$uq, `[[`, "test_coverage"), lapply(fa$uq, `[[`, "test_coverage"))

    pa <- base$predicted
    pb <- relab$predicted
    expect_identical(pb$sample_id, unname(relab$ids[pa$sample_id]))
    expect_identical(pb[setdiff(names(pb), "sample_id")], pa[setdiff(names(pa), "sample_id")])

  })

})


## ---------------------------------------------------------------------------
## Wavenumber order
## ---------------------------------------------------------------------------

describe("relations - wavenumber order", {

  ## Off the standard grid, so standardize() resamples
  off_grid <- function(n) withr::with_seed(3L, make_peak_spectra(n, wn = seq(4003.1, 596.4, by = -1.93)))

  increasing <- function(df) {
    wn <- grep("^wn_", names(df), value = TRUE)
    df[, c(rev(wn), "sample_id")]
  }

  without_log_time <- function(x) {
    x$log <- without_time(x$log)
    x
  }

  it("gives identical objects from spectra() and standardize() for columns given increasing or decreasing", {

    sim <- off_grid(30)
    inc <- increasing(sim$spectra)

    ## The two tables hold the same columns in opposite orders
    wn_inc <- wn_values(grep("^wn_", names(inc), value = TRUE))
    expect_true(all(diff(wn_inc) > 0))

    from_dec <- spectra(sim$spectra, id_col = "sample_id")
    from_inc <- spectra(inc, id_col = "sample_id")

    expect_identical(without_log_time(from_inc), without_log_time(from_dec))
    expect_identical(without_log_time(standardize(from_inc)), without_log_time(standardize(from_dec)))

  })

  it("gives identical results through evaluate() from either order", {

    skip_unless_slow_tier()

    sim <- off_grid(80)

    run <- function(df) {
      run_relations(df, sim$response, models = "plsr", feature_selection = "none",
                    resample = 2, do_fit = FALSE)$evaluated
    }

    from_dec <- run(sim$spectra)
    from_inc <- run(increasing(sim$spectra))

    expect_fits_nontrivial(from_dec)
    expect_identical(metric_columns(from_inc$evaluation$results), metric_columns(from_dec$evaluation$results))
    expect_identical(from_inc$evaluation$results$best_params, from_dec$evaluation$results$best_params)

  })

})


## ---------------------------------------------------------------------------
## Outcome units
## ---------------------------------------------------------------------------
## An outcome in other units, the same values times a constant, scales the
## errors by that constant and leaves every unitless metric and the choice
## as they were, for an engine whose fit is equivariant to the outcome's
## scale: plsr centres and scales the outcome, and a forest's split on a
## positive rescaling is the same split. A factor of 8, a power of two,
## scales every floating-point value exactly, so any difference is a real
## dependence on the units; at a factor of 10 plsr holds to rounding, while
## a forest's near-tied splits can reorder under rounding, so it is not
## asserted there. Engines whose penalty or loss terms are absolute numbers
## (elastic_net, the boosters, mlp, cubist) are not equivariant in this
## sense and are not asserted at all. Only the untransformed outcome:
## log(y + 1) is not equivariant to y's units.

describe("relations - outcome units", {

  it("scales RMSE and MAE by 8 and leaves RRMSE, RPD, R², CCC and the choice as they were, plsr and rf", {

    skip_unless_slow_tier()

    base   <- relations_base()
    scaled <- relations_scaled(8)

    expect_fits_nontrivial(base$evaluated)

    b <- scaled$evaluation$results
    a <- base$evaluated$evaluation$results
    a <- a[match(b$config_id, a$config_id), ]

    expect_setequal(sub("_.*", "", b$config_id), c("plsr", "rf"))
    expect_false(anyNA(a$config_id))

    for (m in c("rmse", "mae", "cv_rmse", "cv_mae")) {
      expect_identical(b[[m]], 8 * a[[m]], label = m)
    }
    for (m in c("rrmse", "rpd", "rsq", "ccc", "cv_rrmse", "cv_rpd", "cv_rsq", "cv_ccc")) {
      expect_identical(b[[m]], a[[m]], label = m)
    }

    expect_identical(b$best_params, a$best_params)

    ## The base's best configuration is one of the two, and it is still
    ## chosen
    expect_true(base$evaluated$evaluation$best_config %in% b$config_id)
    expect_identical(scaled$evaluation$best_config, base$evaluated$evaluation$best_config)

  })

  it("scales plsr's RMSE and MAE by 10 to rounding, and leaves the rest", {

    skip_unless_slow_tier()

    base   <- relations_base()
    scaled <- relations_scaled(10, models = "plsr")

    b <- scaled$evaluation$results
    a <- base$evaluated$evaluation$results
    a <- a[match(b$config_id, a$config_id), ]

    expect_identical(nrow(b), 1L)
    expect_false(anyNA(a$config_id))

    for (m in c("rmse", "mae", "cv_rmse", "cv_mae")) {
      expect_lt(abs(b[[m]] / (10 * a[[m]]) - 1), 1e-10, label = m)
    }
    for (m in c("rrmse", "rpd", "rsq", "ccc", "cv_rrmse", "cv_rpd", "cv_rsq", "cv_ccc")) {
      expect_lt(abs(b[[m]] / a[[m]] - 1), 1e-10, label = m)
    }

    expect_identical(b$best_params, a$best_params)

  })

})


## ---------------------------------------------------------------------------
## Permuted labels
## ---------------------------------------------------------------------------
## An outcome shuffled against the spectra has no relation to them, so
## evaluate() must score it no skill, in cross-validation and on the test
## set. A feature selection that read a fold's held-out rows, or a final fit
## that read the test rows, would find skill in the noise. On smooth spectra
## the selections have little room to show either, so the fixture is
## independent noise bands, where they do (noise_bands()).
##
## The thresholds come from 20 seeds of the data and the permutation, on the
## package as it is and with each leak planted: a permuted outcome scored a
## CV RPD of at most 1.073 (a selection prepped with the folds' held-out
## rows: at least 1.240) and a test RPD of at most 1.078 (a final fit on the
## test rows as well: at least 1.752); the unpermuted outcome scored a CV
## RPD of at least 4.71. CARS is not asserted: its 20 seeds overlap (at most
## 1.05 as it is, as low as 0.94 with the leak), so no ceiling separates
## them. Boruta is not asserted: on a permuted outcome it confirms no band
## with the leak planted or without it, so there is no skill to see.

describe("relations - permuted labels", {

  it("score no skill through evaluate() with correlation selection, where the outcome itself scores well", {

    skip_unless_slow_tier()

    learned  <- noise_run("elastic_net", "correlation")$evaluation$results
    permuted <- noise_run("plsr", "correlation", permute = 1L)$evaluation$results

    expect_identical(c(learned$status, permuted$status), c("success", "success"))

    ## The outcome itself is learned through the same selection: floor 3,
    ## 1.71 under the worst of 20 seeds
    expect_gt(learned$cv_rpd, 3)

    ## Shuffled, it is not: ceilings 1.15 in cross-validation (0.077 over the
    ## worst of 20 seeds, 0.090 under the leak's best) and 1.3 on the test
    ## set (0.22 over, 0.45 under)
    expect_lt(permuted$cv_rpd, 1.15)
    expect_lt(permuted$rpd, 1.3)

  })

})
