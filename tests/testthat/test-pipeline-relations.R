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
## `tune_ranges` is configure()'s.
run_relations <- function(spectra_df, response, models = c("plsr", "rf"),
                          feature_selection = c("none", "correlation"),
                          preprocessing = "snv_deriv1", resample = 10,
                          do_fit = TRUE, seed = 307L, prune = TRUE,
                          tune_ranges = NULL) {

  pool <- spectra(spectra_df, id_col = "sample_id") |>
    standardize(resample = resample) |>
    add_response(source = response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = models,
                          preprocessing = preprocessing,
                          feature_selection = feature_selection,
                          cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L,
                          tune_ranges = tune_ranges)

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
  m <- c("rmse", "rrmse", "rsq_trad", "ccc", "rpd", "mae")
  results[, c("config_id", m, paste0("cv_", m))]
}

## Independent noise bands, where a selection made with the folds' held-out
## rows has room to show: `n` rows of 851 bands on a 4 cm-1 axis with no
## shape in common, and an outcome that is the sum of six bands plus noise,
## shifted positive. With `shared`, bands 50 to 109 share a factor and the
## outcome follows the factor instead, a signal plsr can find through the
## selection. `permute` (a seed) shuffles the outcome under it.
noise_bands <- function(n = 120L, seed = 42L, permute = NULL, shared = FALSE) {

  sim <- withr::with_seed(seed, {
    X <- matrix(stats::rnorm(n * 851L), nrow = n)
    colnames(X) <- paste0("wn_", seq(4000, by = -4, length.out = 851L))
    if (shared) {
      factor_values <- stats::rnorm(n)
      X[, 50:109]   <- X[, 50:109] + factor_values
      y <- 10 + 3 * factor_values + stats::rnorm(n, sd = 0.5)
    } else {
      y <- 10 + 2 * rowSums(X[, c(50, 51, 52, 300, 301, 302)]) + stats::rnorm(n, sd = 0.5)
    }
    spectra <- tibble::as_tibble(X)
    spectra$sample_id <- sprintf("N%03d", seq_len(n))
    list(spectra = spectra, response = tibble::tibble(sample_id = spectra$sample_id, SOC = y - min(y) + 1))
  })

  if (!is.null(permute)) sim$response$SOC <- withr::with_seed(permute, sample(sim$response$SOC))

  sim

}

## One configuration through evaluate() on noise bands, unpruned, since a
## permuted outcome's RPD sits near the default prune threshold of 1
build_noise_run <- function(model, feature_selection, permute = NULL, seed = 42L, shared = FALSE) {

  sim  <- noise_bands(seed = seed, permute = permute, shared = shared)
  pool <- spectra(sim$spectra, id_col = "sample_id") |>
    standardize(resample = 4, trim = NULL) |>
    add_response(source = sim$response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = model, preprocessing = "raw",
                          feature_selection = feature_selection,
                          cv_folds = 5L, grid_size = 3L, bayesian_iter = 0L)

  evaluate(configured, seed = 307L, prune = FALSE, control = control_horizons(allow_par = FALSE))

}

noise_run <- function(model, feature_selection, permute = NULL, shared = FALSE) {
  memo_fixture(paste("noise_run", model, feature_selection, if (is.null(permute)) "learned" else permute,
                     if (shared) "shared"),
               build_noise_run, model = model, feature_selection = feature_selection, permute = permute,
               shared = shared)
}


## Simulated spectra on the 10 cm-1 grid, which standardize(resample = 10)
## keeps as given, so a column set in the table reaches the model unchanged
grid10_spectra <- function(n, seed, ...) {
  withr::with_seed(seed, make_peak_spectra(n, wn = seq(4000, 600, by = -10), ...))
}

## A noiseless linear outcome of three bands: 150 simulated spectra and an
## outcome that is an exact linear function of the bands at 1600, 1030 and
## 2400 cm-1, through evaluate() and fit() on raw spectra, plsr and
## elastic_net
build_recovery <- function(seed = 42L) {

  sim <- grid10_spectra(150L, seed)
  sim$response$SOC <- 2 + 30 * sim$spectra$wn_1600 + 20 * sim$spectra$wn_1030 -
    10 * sim$spectra$wn_2400

  pool <- spectra(sim$spectra, id_col = "sample_id") |>
    standardize(resample = 10) |>
    add_response(source = sim$response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = c("plsr", "elastic_net"),
                          preprocessing = "raw", cv_folds = 5L, grid_size = 3L,
                          bayesian_iter = 0L)

  evaluated <- evaluate(configured, seed = seed, control = control_horizons(allow_par = FALSE))
  fitted    <- fit(evaluated, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE,
                   control = control_horizons(allow_par = FALSE))

  list(pool = pool, evaluated = evaluated, fitted = fitted)

}

recovery <- function() memo_fixture("recovery", build_recovery)

## Each value of `spectra_df`'s bands times 1 + u * .Machine$double.eps, with
## u uniform on [-1, 1]
with_rounding_noise <- function(spectra_df) {

  withr::with_seed(99L, {
    for (col in grep("^wn_", names(spectra_df), value = TRUE)) {
      spectra_df[[col]] <- spectra_df[[col]] *
        (1 + stats::runif(nrow(spectra_df), -1, 1) * .Machine$double.eps)
    }
  })

  spectra_df

}

## The base run's spectra with rounding-scale noise, through evaluate()
build_rounding_noise <- function() {

  sim  <- withr::with_seed(42L, make_peak_spectra(260))
  rows <- seq_len(240)

  run_relations(with_rounding_noise(sim$spectra[rows, ]), sim$response[rows, ], do_fit = FALSE)

}

rounding_noise <- function() memo_fixture("rounding_noise", build_rounding_noise)

## Spectra of rank 3 with no noise (a baseline and two peaks), and an
## outcome that is exactly the first peak's height rescaled, through plsr on
## raw spectra tuned at 5 to 10 components, as given or with rounding-scale
## noise. Centered, the spectra hold two components, so every fit stops
## there, and a later component would be formed from rounding error.
build_exact_rank <- function(rounding = FALSE) {

  sim <- grid10_spectra(150L, 42L, noise = 0, outcome_sd = 0)
  if (rounding) sim$spectra <- with_rounding_noise(sim$spectra)

  run_relations(sim$spectra, sim$response, models = "plsr", feature_selection = "none",
                preprocessing = "raw", do_fit = FALSE, prune = FALSE,
                tune_ranges = list(num_comp = c(5L, 10L)))$evaluated

}

exact_rank <- function(rounding = FALSE) {
  memo_fixture(paste0("exact_rank_", rounding), build_exact_rank, rounding = rounding)
}

## One plsr configuration of the base run through evaluate() at five seeds
build_seed_runs <- function(seeds = 1:5) {

  sim  <- withr::with_seed(42L, make_peak_spectra(260))
  rows <- seq_len(240)

  pool <- spectra(sim$spectra[rows, ], id_col = "sample_id") |>
    standardize(resample = 10) |>
    add_response(source = sim$response[rows, ], variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = "plsr", preprocessing = "snv_deriv1",
                          cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L)

  lapply(stats::setNames(seeds, seeds), function(seed) {
    flat_results(evaluate(configured, seed = seed, control = control_horizons(allow_par = FALSE))$evaluation)
  })

}

seed_runs <- function() memo_fixture("seed_runs", build_seed_runs)

## Exactly collinear predictors (`kind = "collinear"`: the band at 2000 cm-1
## a copy of 2010's, and 1500's exactly twice 1510's), or a predictor
## exactly equal to the outcome (`kind = "outcome"`: the band at 2500 cm-1),
## through evaluate() on raw spectra for one engine, unpruned. A model that
## fits the outcome exactly has an infinite RPD in every fold, which no
## ranking can read, so that kind is ranked by RMSE.
build_collinear <- function(model, kind) {

  sim <- grid10_spectra(150L, 42L)
  X   <- sim$spectra

  if (kind == "collinear") {
    X$wn_2000 <- X$wn_2010
    X$wn_1500 <- 2 * X$wn_1510
  } else {
    X$wn_2500 <- sim$response$SOC
  }

  pool <- spectra(X, id_col = "sample_id") |>
    standardize(resample = 10) |>
    add_response(source = sim$response, variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = model, preprocessing = "raw",
                          cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L)

  list(pool = pool,
       evaluated = evaluate(configured, metric = if (kind == "outcome") "rmse" else "rpd",
                            seed = 307L, prune = FALSE,
                            control = control_horizons(allow_par = FALSE)))

}

collinear <- function(model, kind) {
  memo_fixture(paste("collinear", model, kind), build_collinear, model = model, kind = kind)
}

## ---------------------------------------------------------------------------
## Relabeled sample ids
## ---------------------------------------------------------------------------

describe("relations - relabeled sample ids", {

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

    base_eval  <- base$evaluated$evaluation
    relab_eval <- relab$evaluated$evaluation
    expect_identical(metric_columns(flat_results(relab_eval)), metric_columns(flat_results(base_eval)))
    expect_identical(flat_results(relab_eval)$best_params, flat_results(base_eval)$best_params)
    expect_identical(relab_eval$best_config, base_eval$best_config)

    fa <- base$fitted$models
    fb <- relab$fitted$models
    numeric_columns <- function(results) {
      results[, vapply(results, is.numeric, logical(1)) & names(results) != "runtime_secs"]
    }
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
    expect_identical(metric_columns(flat_results(from_inc$evaluation)), metric_columns(flat_results(from_dec$evaluation)))
    expect_identical(flat_results(from_inc$evaluation)$best_params, flat_results(from_dec$evaluation)$best_params)

  })

})


## ---------------------------------------------------------------------------
## Outcome units
## ---------------------------------------------------------------------------
## An outcome in other units, the same values times a constant, scales the
## errors by that constant and leaves every unitless metric and the choice
## as they were, for an engine whose fit is equivariant to the outcome's
## scale: plsr centers and scales the outcome, and a forest's split on a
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

    scaled_results <- flat_results(scaled$evaluation)
    base_results   <- flat_results(base$evaluated$evaluation)
    base_results   <- base_results[match(scaled_results$config_id, base_results$config_id), ]

    expect_setequal(sub("_.*", "", scaled_results$config_id), c("plsr", "rf"))
    expect_false(anyNA(base_results$config_id))

    for (m in c("rmse", "mae", "cv_rmse", "cv_mae")) {
      expect_identical(scaled_results[[m]], 8 * base_results[[m]], label = m)
    }
    for (m in c("rrmse", "rpd", "rsq_trad", "ccc", "cv_rrmse", "cv_rpd", "cv_rsq_trad", "cv_ccc")) {
      expect_identical(scaled_results[[m]], base_results[[m]], label = m)
    }

    expect_identical(scaled_results$best_params, base_results$best_params)

    ## The base's best configuration is one of the two, and it is still
    ## chosen
    expect_true(base$evaluated$evaluation$best_config %in% scaled_results$config_id)
    expect_identical(scaled$evaluation$best_config, base$evaluated$evaluation$best_config)

  })

  it("scales plsr's RMSE and MAE by 10 to rounding, and leaves the rest", {

    skip_unless_slow_tier()

    base   <- relations_base()
    scaled <- relations_scaled(10, models = "plsr")

    expect_fits_nontrivial(base$evaluated)

    scaled_results <- flat_results(scaled$evaluation)
    base_results   <- flat_results(base$evaluated$evaluation)
    base_results   <- base_results[match(scaled_results$config_id, base_results$config_id), ]

    expect_identical(nrow(scaled_results), 1L)
    expect_false(anyNA(base_results$config_id))

    for (m in c("rmse", "mae", "cv_rmse", "cv_mae")) {
      expect_lt(abs(scaled_results[[m]] / (10 * base_results[[m]]) - 1), 1e-10, label = m)
    }
    for (m in c("rrmse", "rpd", "rsq_trad", "ccc", "cv_rrmse", "cv_rpd", "cv_rsq_trad", "cv_ccc")) {
      expect_lt(abs(scaled_results[[m]] / base_results[[m]] - 1), 1e-10, label = m)
    }

    expect_identical(scaled_results$best_params, base_results$best_params)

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
## test rows as well: at least 1.752). CARS is not asserted: its 20 seeds
## overlap (at most 1.05 as it is, as low as 0.94 with the leak), so no
## ceiling separates them. Boruta is not asserted: on a permuted outcome it
## confirms no band with the leak planted or without it, so there is no
## skill to see.
##
## The engine and selection asserted are first shown to find skill on noise
## bands. plsr does not learn the six-band outcome through the selection (a
## CV RPD of 1.04 to 1.37 over 20 seeds), so that arm gives 60 of the bands
## a factor the outcome follows (noise_bands(shared = TRUE)), where plsr
## scored a CV RPD of at least 3.98. The permuted arm stays on independent
## bands: with the shared factor a final fit on the test rows scored a test
## RPD as low as 1.01 over 20 seeds, so the leak would not show.

describe("relations - permuted labels", {

  it("score no skill through evaluate() with correlation selection, where an outcome the bands hold scores well", {

    skip_unless_slow_tier()

    learned  <- flat_results(noise_run("plsr", "correlation", shared = TRUE)$evaluation)
    permuted <- flat_results(noise_run("plsr", "correlation", permute = 1L)$evaluation)

    expect_identical(c(learned$status, permuted$status), c("success", "success"))

    ## plsr finds an outcome the bands hold through the same selection: floor
    ## 3, 0.98 under the worst of 20 seeds
    expect_gt(learned$cv_rpd, 3)

    ## Shuffled, it is not: ceilings 1.15 in cross-validation (0.077 over the
    ## worst of 20 seeds, 0.090 under the leak's best) and 1.3 on the test
    ## set (0.22 over, 0.45 under)
    expect_lt(permuted$cv_rpd, 1.15)
    expect_lt(permuted$rpd, 1.3)

  })

})


## ---------------------------------------------------------------------------
## Recovery on a noiseless outcome
## ---------------------------------------------------------------------------
## An outcome that is an exact linear function of three of the bands the
## models read is recovered by a linear engine, to an R² near 1 in
## cross-validation, on the test set and in fit(). How near is per engine:
## elastic_net's penalty can select the three bands, while plsr's components
## smooth over every band's noise. Floors from 20 seeds of the data and the
## run: plsr's worst R² (1 - SSE/SST) was 0.9896 (test) and RPD 9.98,
## elastic_net's 0.99838 and 25.2.

describe("relations - recovery on a noiseless outcome", {

  it("recovers an exact linear function of three bands, plsr and elastic_net, through evaluate() and fit()", {

    skip_unless_slow_tier()

    rec <- recovery()

    ## The outcome is the bands' function, in the table the models read
    analysis <- rec$pool$data$analysis
    expect_equal(analysis$SOC, 2 + 30 * analysis$wn_1600 + 20 * analysis$wn_1030 - 10 * analysis$wn_2400,
                 tolerance = 1e-12)

    ev <- flat_results(rec$evaluated$evaluation)
    ft <- rec$fitted$models$results
    expect_identical(unique(c(ev$status, ft$status)), "success")
    expect_setequal(sub("_raw_.*", "", ft$config_id), c("plsr", "elastic_net"))

    ## Floors with their margins under the worst of 20 seeds: plsr R² 0.985
    ## (0.0046) and RPD 8 (1.98); elastic_net R² 0.997 (0.0014) and RPD 20
    ## (5.2)
    floors <- list(plsr = c(rsq_trad = 0.985, rpd = 8), elastic_net = c(rsq_trad = 0.997, rpd = 20))

    for (model in names(floors)) {

      eval_row <- ev[startsWith(ev$config_id, paste0(model, "_raw_")), ]
      fit_row  <- ft[startsWith(ft$config_id, paste0(model, "_raw_")), ]
      expect_identical(c(nrow(eval_row), nrow(fit_row)), c(1L, 1L))

      expect_gt(eval_row$cv_rsq_trad, floors[[model]][["rsq_trad"]], label = paste(model, "CV R²"))
      expect_gt(eval_row$rsq_trad,    floors[[model]][["rsq_trad"]], label = paste(model, "test R²"))
      expect_gt(fit_row$rsq_trad,     floors[[model]][["rsq_trad"]], label = paste(model, "fit() test R²"))
      expect_gt(eval_row$cv_rpd, floors[[model]][["rpd"]], label = paste(model, "CV RPD"))
      expect_gt(eval_row$rpd,    floors[[model]][["rpd"]], label = paste(model, "test RPD"))

    }

  })

})


## ---------------------------------------------------------------------------
## Noise at rounding scale
## ---------------------------------------------------------------------------
## Spectra changed by a relative .Machine$double.eps give the same results:
## the metrics to a relative 1e-8 and the choices exactly. On the base run
## they moved by at most 2e-14. On spectra of exact low rank a fit that
## formed components past the rank would be fitting rounding error, which the
## same noise moves: there the PLS engine stops at the rank, and the test
## asserts that it did.

describe("relations - noise at rounding scale", {

  it("moves no metric by more than a relative 1e-8, and no choice, plsr and rf", {

    skip_unless_slow_tier()

    base  <- relations_base()
    noisy <- rounding_noise()

    expect_fits_nontrivial(base$evaluated)

    ## The noise reached the spectra the models read
    wn <- grep("^wn_", names(base$pool$data$analysis), value = TRUE)
    expect_false(identical(noisy$pool$data$analysis[wn], base$pool$data$analysis[wn]))

    base_metrics  <- metric_columns(flat_results(base$evaluated$evaluation))
    noisy_metrics <- metric_columns(flat_results(noisy$evaluated$evaluation))

    expect_identical(noisy_metrics$config_id, base_metrics$config_id)
    expect_setequal(sub("_.*", "", base_metrics$config_id), c("plsr", "rf"))
    expect_lt(max(abs(as.matrix(noisy_metrics[, -1]) / as.matrix(base_metrics[, -1]) - 1)), 1e-8)
    expect_identical(flat_results(noisy$evaluated$evaluation)$best_params,
                     flat_results(base$evaluated$evaluation)$best_params)

  })

  it("leaves a fit held at the spectra's rank where it was", {

    skip_unless_slow_tier()

    exact   <- exact_rank(FALSE)
    rounded <- exact_rank(TRUE)

    exact_results   <- flat_results(exact$evaluation)
    rounded_results <- flat_results(rounded$evaluation)
    sd_y            <- stats::sd(exact$data$analysis$SOC)

    ## Every fit asked for 5 or more components stopped at the 2 the spectra
    ## hold, and recovered the outcome to rounding
    for (evaluation in list(exact$evaluation, rounded$evaluation)) {
      lines <- unlist(lapply(evaluation$results$config_id, function(id) warnings_of(evaluation, id)))
      expect_match(paste(lines, collapse = "\n"), "PLS fitted 2 components", fixed = TRUE)
    }
    expect_lt(exact_results$rmse, 1e-8 * sd_y)

    ## And the rounding-scale noise moved nothing past rounding: the errors by
    ## under 1e-8 of the outcome's sd (they moved by 1e-10 of it; a fit past
    ## the rank moves the CV RMSE by 5e-8), the rest by under 1e-8
    for (m in c("rmse", "mae", "cv_rmse", "cv_mae")) {
      expect_lt(abs(rounded_results[[m]] - exact_results[[m]]), 1e-8 * sd_y, label = m)
    }
    for (m in c("rsq_trad", "ccc", "cv_rsq_trad", "cv_ccc")) {
      expect_lt(abs(rounded_results[[m]] - exact_results[[m]]), 1e-8, label = m)
    }
    expect_identical(rounded_results$best_params, exact_results$best_params)

  })

})


## ---------------------------------------------------------------------------
## Seeds
## ---------------------------------------------------------------------------
## Different seeds draw different splits and folds, so the results differ,
## within a spread. From 20 seeds on this configuration: every CV RPD at least
## 3.41, and the CV RMSE's range 7.6% of its mean (any five seeds of them span
## less). Which of two close configurations wins is not promised across
## seeds, so it is not asserted.

describe("relations - seeds", {

  it("give results that differ by seed, each with skill, within a stated spread", {

    skip_unless_slow_tier()

    runs    <- seed_runs()
    status  <- vapply(runs, function(run) run$status, character(1))
    cv_rmse <- vapply(runs, function(run) run$cv_rmse, numeric(1))
    cv_rpd  <- vapply(runs, function(run) run$cv_rpd, numeric(1))

    expect_identical(unname(status), rep("success", 5))

    ## The seed is used: no two seeds score the same
    expect_identical(length(unique(cv_rmse)), 5L)

    ## Every seed's fit has skill: floor 3, 0.41 under the worst of 20
    expect_true(all(cv_rpd > 3))

    ## The CV RMSE's range is under 10% of its mean: 2.4 points over the 20
    ## seeds' range, and a split at half the rows reads 13.1% at these seeds
    expect_lt((max(cv_rmse) - min(cv_rmse)) / mean(cv_rmse), 0.10)

  })

})


## ---------------------------------------------------------------------------
## Exact collinearity
## ---------------------------------------------------------------------------
## Spectra are collinear by nature, so exactly collinear predictors are
## valid data, and every engine fits them: one band a copy of its neighbor
## and one exactly twice its neighbor. So is a predictor exactly equal to
## the outcome, on every engine but plsr. An exact fit has an infinite RPD,
## so for that case the errors are what must be finite. A later engine, or a
## check at a door, that refused such data fails here.

describe("relations - exactly collinear predictors", {

  for (model in VALID_MODELS) {

    it(paste0("are accepted and fitted by ", model), {

      skip_unless_slow_tier()
      for (pkg in MODEL_SPECS[[model]]$packages) skip_if_not_installed(pkg)

      expect_no_error(run <- collinear(model, "collinear"))
      analysis <- run$pool$data$analysis
      expect_identical(analysis$wn_2000, analysis$wn_2010)
      expect_identical(analysis$wn_1500, 2 * analysis$wn_1510)

      results <- flat_results(run$evaluated$evaluation)
      expect_identical(results$status, "success")
      expect_true(all(is.finite(unlist(metric_columns(results)[, -1]))))

    })

  }

  for (model in setdiff(VALID_MODELS, "plsr")) {

    it(paste0("include a predictor equal to the outcome, accepted and fitted by ", model), {

      skip_unless_slow_tier()
      for (pkg in MODEL_SPECS[[model]]$packages) skip_if_not_installed(pkg)

      expect_no_error(run <- collinear(model, "outcome"))
      analysis <- run$pool$data$analysis
      expect_identical(analysis$wn_2500, analysis$SOC)

      results <- flat_results(run$evaluated$evaluation)
      expect_identical(results$status, "success")
      expect_true(all(is.finite(unlist(results[, c("rmse", "mae", "rrmse", "cv_rmse", "cv_mae", "cv_rrmse")]))))

    })

  }

})
