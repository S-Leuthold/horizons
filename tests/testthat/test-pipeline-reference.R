## ---------------------------------------------------------------------------
## Tests: evaluate(), fit() and predict() rebuilt by hand
## ---------------------------------------------------------------------------
## What the verbs computed, rebuilt outside horizons from prospectr, pls,
## rsample, yardstick and base R, on simulated spectra, and compared. The
## rebuild does not reuse horizons' recorded choices: the preprocessing, the
## model, the PCA, the scoring and the intervals' arithmetic are written out
## here. It leans on horizons only where a result cannot be rebuilt
## otherwise, each lean named where it is made:
##
## - The folds are not stored on the object, so they are redrawn as the verbs
##   draw them, under the run's unit seed for the stage and with the
##   package's strata settings. The split is stored, and is redrawn too, to
##   show the redraw matches. A CV RMSE that agrees to 1e-8 could not come
##   from other folds, so the comparisons tie the redraw to what was used.
## - The intervals read the stored quantile forest, which cannot be grown
##   again by hand without copying horizons' settings for it; everything
##   computed from it is rebuilt.
##
## Tolerance 1e-8 throughout: with the resample rebuilt as standardize()
## documents it, every difference is rounding.


## ---------------------------------------------------------------------------
## Fixture
## ---------------------------------------------------------------------------

## 240 simulated raw spectra on an axis off the standard grid (4003.1 to
## 596.4 cm-1 at 1.93), so standardize() resamples, and 20 more held back
## for predict(); plsr on SNV and first derivative, with and without a log
## outcome and PCA, through evaluate() at five folds
build_reference <- function() {

  sim  <- withr::with_seed(42L, make_peak_spectra(260, wn = seq(4003.1, 596.4, by = -1.93)))
  rows <- seq_len(240)

  raw          <- spectra(sim$spectra[rows, ], id_col = "sample_id")
  standardized <- standardize(raw)
  pool         <- add_response(standardized, source = sim$response[rows, ], variable = "SOC")

  configured <- configure(pool, outcome = "SOC", models = "plsr", preprocessing = "snv_deriv1",
                          transformations = c("none", "log"), feature_selection = c("none", "pca"),
                          cv_folds = 5L)

  evaluated <- evaluate(configured, seed = 307L, control = control_horizons(allow_par = FALSE))

  list(sim = sim, rows = rows, raw = raw, standardized = standardized, pool = pool,
       configured = configured, evaluated = evaluated)

}

reference <- function() memo_fixture("reference", build_reference)


## ---------------------------------------------------------------------------
## The rebuild
## ---------------------------------------------------------------------------

## A spectral table as a matrix, rows named by sample_id, with its axis
spectral_matrix <- function(x) {
  roles <- x$data$role_map
  cols  <- roles$variable[roles$role == "predictor"]
  m     <- as.matrix(x$data$analysis[, cols])
  rownames(m) <- x$data$analysis$sample_id
  list(x = m, wn = as.numeric(sub("^wn_", "", cols)))
}

## The resample as standardize() documents it: onto the multiples of 2 cm-1
## inside the trim bounds, by spline, from the raw points inside the bounds
## and the one beyond each, highest wavenumber first
hand_resample <- function(X, wn, bounds = c(600, 4000), step = 2) {
  ord  <- order(wn)
  w    <- wn[ord]
  keep <- ord[max(which(w <= bounds[1])):min(which(w >= bounds[2]))]
  grid <- seq(bounds[2], bounds[1], by = -step)
  out  <- prospectr::resample(X[, keep], wav = wn[keep], new.wav = rev(grid), interpol = "spline")
  out  <- out[, rev(seq_len(ncol(out))), drop = FALSE]
  dimnames(out) <- list(rownames(X), NULL)
  list(x = out, wn = grid)
}

## SNV, then a first-derivative Savitzky-Golay filter on a window of 9. On a
## symmetric window, polynomial orders 1 and 2 give the same first-derivative
## filter.
hand_snv_deriv1 <- function(X) {
  out <- prospectr::savitzkyGolay(prospectr::standardNormalVariate(X), m = 1, p = 2, w = 9)
  matrix(as.numeric(out), nrow = nrow(X), dimnames = list(rownames(X), NULL))
}

## PLS by NIPALS on predictors scaled to unit variance, as pls::plsr() fits
## it, and its predictions at each count in `ncomp`, one column each
plsr_hand_fit <- function(x, y, ncomp) {
  d   <- data.frame(y = y)
  d$x <- x
  pls::plsr(y ~ x, data = d, ncomp = max(ncomp), scale = TRUE, method = "oscorespls")
}

plsr_hand_predict <- function(fit, x_new, ncomp) {
  nd   <- data.frame(row = seq_len(nrow(x_new)))
  nd$x <- x_new
  matrix(stats::predict(fit, newdata = nd, ncomp = ncomp), nrow = nrow(x_new))
}

## PCA estimated on `x_fit` alone, centred and scaled, kept to the share of
## variance `threshold`
pca_hand <- function(x_fit, threshold) {
  pc   <- stats::prcomp(x_fit, center = TRUE, scale. = TRUE)
  keep <- seq_len(min(which(cumsum(pc$sdev^2) / sum(pc$sdev^2) >= threshold)))
  function(x) stats::predict(pc, x)[, keep, drop = FALSE]
}

## The outcome's transformation and its inverse, the inverse clamped to the
## outcome's range
forward_of <- function(transformation) switch(transformation, none = identity, log = function(y) log(y + 1))

back_of <- function(transformation, bound) {
  function(p) pmin(pmax(switch(transformation, none = p, log = exp(p) - 1), bound[1]), bound[2])
}

## The six metrics from their definitions
hand_metrics <- function(truth, estimate) {
  e    <- estimate - truth
  rmse <- sqrt(mean(e^2))
  c(rmse  = rmse,
    rrmse = 100 * rmse / mean(truth),
    rsq   = stats::cor(truth, estimate)^2,
    ccc   = yardstick::ccc_vec(truth, estimate),
    rpd   = stats::sd(truth) / rmse,
    mae   = mean(abs(e)))
}

## The split's two parts and evaluate()'s folds, redrawn as evaluate() draws
## them (the lean: the run's unit seed for each stage, the strata settings)
eval_partitions <- function(ref) {
  split <- ref$evaluated$evaluation$split
  seed  <- ref$evaluated$evaluation$seed
  train <- split$data[split$in_id, ]
  list(
    split   = split,
    train   = train,
    test    = split$data[-split$in_id, ],
    redrawn = with_unit_seed(seed, "evaluate/split", rsample::initial_split(
      split$data, prop = SPLIT_PROP, strata = "SOC", breaks = STRATA_BREAKS, pool = STRATA_POOL)),
    folds   = with_unit_seed(seed, "evaluate/folds", rsample::vfold_cv(
      train, v = 5L, strata = "SOC", breaks = STRATA_BREAKS, pool = STRATA_POOL))
  )
}

## Everything the rebuild computes from the raw spectra: the resampled
## spectra, the model matrix, and for each configuration the CV curve over
## every count, the count at its minimum, and the fold-mean RMSE and RPD there
build_reference_hand <- function() {

  ref       <- reference()
  raw       <- spectral_matrix(ref$raw)
  resampled <- hand_resample(raw$x, raw$wn)
  model_x   <- hand_snv_deriv1(resampled$x)
  parts     <- eval_partitions(ref)
  configs   <- ref$configured$config$configs
  threshold <- ref$evaluated$evaluation$recipe$pca_threshold
  bound     <- ref$configured$config$outcome_range
  max_comp  <- ref$configured$config$tuning$ranges$num_comp[2]

  cv <- lapply(stats::setNames(configs$config_id, configs$config_id), function(id) {

    cfg     <- configs[configs$config_id == id, ]
    forward <- forward_of(cfg$transformation)
    back    <- back_of(cfg$transformation, bound)
    pca     <- cfg$feature_selection == "pca"

    ## On PCA scores scaled to unit variance the first PLS component is
    ## already the least-squares fit, so one component is every count
    counts <- if (pca) 1L else seq_len(max_comp)

    per_fold <- lapply(parts$folds$splits, function(s) {
      a <- rsample::analysis(s)
      h <- rsample::assessment(s)
      x_fit <- model_x[a$sample_id, , drop = FALSE]
      x_new <- model_x[h$sample_id, , drop = FALSE]
      if (pca) {
        scores <- pca_hand(x_fit, threshold)
        x_fit  <- scores(x_fit)
        x_new  <- scores(x_new)
      }
      pred <- back(plsr_hand_predict(plsr_hand_fit(x_fit, forward(a$SOC), counts), x_new, counts))
      rmse <- sqrt(colMeans((pred - h$SOC)^2))
      list(rmse = rmse, rpd = stats::sd(h$SOC) / rmse)
    })

    rmse   <- do.call(cbind, lapply(per_fold, `[[`, "rmse"))
    rpd    <- do.call(cbind, lapply(per_fold, `[[`, "rpd"))
    curve  <- rowMeans(rmse)
    at     <- which.min(curve)

    list(curve = curve, chosen = counts[at], cv_rmse = curve[at], cv_rpd = mean(rpd[at, ]),
         sorted = sort(curve))

  })

  list(raw = raw, resampled = resampled, matrix = model_x, cv = cv)

}

reference_hand <- function() memo_fixture("reference_hand", build_reference_hand)


## fit() of the two best configurations, with intervals and the domain, and
## predict() of the 20 held-back spectra by each member
build_reference_fit <- function() {

  ref    <- reference()
  fitted <- fit(ref$evaluated, n_best = 2L, control = control_horizons(allow_par = FALSE))
  new    <- standardize(spectra(ref$sim$spectra[-ref$rows, ], id_col = "sample_id"))

  predicted <- lapply(stats::setNames(nm = fitted$models$results$config_id),
                      function(id) predict(fitted, new, config = id))

  list(fitted = fitted, new = new, predicted = predicted)

}

reference_fit <- function() memo_fixture("reference_fit", build_reference_fit)

## fit()'s calibration rows, fit rows and folds, redrawn as fit() draws them
## from evaluate()'s training rows (the lean: the run's unit seeds for the
## two stages, the strata settings)
fit_partitions <- function(ref, fitted) {
  parts <- eval_partitions(ref)
  seed  <- fitted$models$seed
  calib <- with_unit_seed(seed, "fit/calibration", rsample::initial_split(
    parts$train, prop = CALIB_PROP, strata = "SOC", breaks = STRATA_BREAKS, pool = STRATA_POOL))
  fit_rows <- rsample::training(calib)
  c(parts, list(
    fit_rows  = fit_rows,
    cal_rows  = rsample::testing(calib),
    fit_folds = with_unit_seed(seed, "fit/folds", rsample::vfold_cv(
      fit_rows, v = 5L, strata = "SOC", breaks = STRATA_BREAKS, pool = STRATA_POOL))
  ))
}

## One member rebuilt: its feature space (the model matrix, or PCA scores
## estimated on the rows it is fitted on) and its model at evaluate()'s
## chosen count, fitted on `ids`; `predict()` gives back-transformed,
## clamped predictions and `features()` the space's columns for given ids,
## or for a given model matrix
hand_member <- function(ref, hand, id, ids) {

  cfg   <- ref$configured$config$configs[ref$configured$config$configs$config_id == id, ]
  k     <- hand$cv[[id]]$chosen
  x_fit <- hand$matrix[ids, , drop = FALSE]
  space <- if (cfg$feature_selection == "pca") {
    pca_hand(x_fit, ref$evaluated$evaluation$recipe$pca_threshold)
  } else {
    identity
  }
  y     <- ref$pool$data$analysis$SOC[match(ids, ref$pool$data$analysis$sample_id)]
  model <- plsr_hand_fit(space(x_fit), forward_of(cfg$transformation)(y), k)
  back  <- back_of(cfg$transformation, ref$configured$config$outcome_range)

  features <- function(x) space(if (is.character(x)) hand$matrix[x, , drop = FALSE] else x)

  list(features = features,
       predict  = function(x) as.numeric(back(plsr_hand_predict(model, features(x), k))))

}

## The stored quantile forest's two quantiles at the 0.90 level, on a member's
## features named as the forest names them, in the order the recipe makes
## them (the lean: the forest itself)
forest_quantiles <- function(uq, features) {
  names_used <- uq$quantile_model$forest$independent.variable.names
  stopifnot(ncol(features) == length(names_used))
  df <- as.data.frame(features)
  names(df) <- names_used
  q <- stats::predict(uq$quantile_model, data = df, type = "quantiles", quantiles = c(0.05, 0.95))$predictions
  list(low = q[, 1], high = q[, 2])
}

## The conformal quantile by hand: with n scores sorted, k = ceiling(0.9 *
## (n + 1)), and the k-th smallest plus 1 - k / n of the step to the next
hand_c_alpha <- function(scores) {
  s <- sort(scores)
  n <- length(s)
  k <- ceiling(0.9 * (n + 1))
  stopifnot(k < n)
  s[k] + (1 - k / n) * (s[k + 1] - s[k])
}

## A member's interval bounds by hand: the point plus each quantile, less
## and plus the conformal quantile, ordered, then clamped to the range
hand_bounds <- function(point, q, c_alpha, bound) {
  lower <- point + q$low - c_alpha
  upper <- point + q$high + c_alpha
  clamp <- function(v) pmin(pmax(v, bound[1]), bound[2])
  list(lower = clamp(pmin(lower, upper)), upper = clamp(pmax(lower, upper)))
}


## ---------------------------------------------------------------------------
## evaluate()
## ---------------------------------------------------------------------------

describe("evaluate() rebuilt by hand", {

  it("preprocesses as prospectr does: the resample from the raw spectra, then SNV and the derivative", {

    skip_unless_slow_tier()

    ref  <- reference()
    hand <- reference_hand()

    ## The raw axis is off the grid, so the resample ran
    expect_false(all(hand$raw$wn %% 2 == 0))
    std <- spectral_matrix(ref$standardized)
    expect_identical(std$wn, hand$resampled$wn)

    std_x <- std$x[rownames(hand$resampled$x), , drop = FALSE]
    expect_lt(max(abs(hand$resampled$x - std_x)), 1e-8)

    ## What horizons feeds the model: its transform step on its own
    ## standardized spectra
    cols <- colnames(std$x)
    step_data <- tibble::as_tibble(std_x)
    step_data$sample_id <- rownames(std_x)
    prepped <- recipes::recipe(step_data) |>
      recipes::update_role(sample_id, new_role = "id") |>
      recipes::update_role(dplyr::all_of(cols), new_role = "predictor") |>
      step_transform_spectra(dplyr::all_of(cols), preprocessing = "snv_deriv1", window_size = 9L) |>
      recipes::prep(training = step_data)
    baked <- recipes::bake(prepped, new_data = NULL)
    baked <- as.matrix(baked[, setdiff(names(baked), "sample_id")])

    expect_identical(dim(baked), dim(hand$matrix))
    expect_lt(max(abs(baked - hand$matrix)), 1e-8)

  })

  it("splits and folds the rows as rsample does: disjoint, covering, stratified, and no test row in a fold", {

    skip_unless_slow_tier()

    ref   <- reference()
    parts <- eval_partitions(ref)
    train <- parts$train$sample_id
    test  <- parts$test$sample_id

    ## The split: disjoint, covering every row with an outcome, and
    ## stratified, each outcome quartile's training share within 0.02 of 0.8
    expect_length(intersect(train, test), 0)
    expect_false(anyDuplicated(parts$split$data$sample_id) > 0)
    expect_setequal(c(train, test), ref$pool$data$analysis$sample_id[!is.na(ref$pool$data$analysis$SOC)])

    y     <- parts$split$data$SOC
    bins  <- cut(y, stats::quantile(y, 0:4 / 4), include.lowest = TRUE)
    share <- as.numeric(table(bins[parts$split$in_id]) / table(bins))
    expect_true(all(abs(share - 0.8) < 0.02))

    ## The stored split is the one its seed draws
    expect_identical(parts$redrawn$in_id, parts$split$in_id)

    ## The folds partition the training rows, by id on both sides of each,
    ## and hold no test row
    held <- lapply(parts$folds$splits, function(s) rsample::assessment(s)$sample_id)
    kept <- lapply(parts$folds$splits, function(s) rsample::analysis(s)$sample_id)
    expect_length(held, 5)
    expect_false(anyDuplicated(unlist(held)) > 0)
    expect_setequal(unlist(held), train)
    for (f in seq_along(held)) {
      expect_length(intersect(held[[f]], kept[[f]]), 0)
      expect_setequal(c(held[[f]], kept[[f]]), train)
    }
    expect_length(intersect(test, c(unlist(held), unlist(kept))), 0)

  })

  it("chooses the count at the lowest CV RMSE of the curve rebuilt fold by fold, and scores it so", {

    skip_unless_slow_tier()

    ref     <- reference()
    hand    <- reference_hand()
    parts   <- eval_partitions(ref)
    results <- ref$evaluated$evaluation$results
    configs <- ref$configured$config$configs

    expect_identical(nrow(results), 4L)
    expect_identical(unique(results$status), "success")

    for (id in results$config_id) {

      res <- results[results$config_id == id, ]
      cv  <- hand$cv[[id]]

      expect_identical(as.integer(res$best_params[[1]]$num_comp), as.integer(cv$chosen), label = id)
      expect_lt(abs(res$cv_rmse - cv$cv_rmse), 1e-8, label = id)
      expect_lt(abs(res$cv_rpd - cv$cv_rpd), 1e-8, label = id)

    }

    ## On PCA the components are estimated inside each fold: the CV RMSE
    ## differs from the one a PCA estimated on every training row gives
    pca_ids <- configs$config_id[configs$feature_selection == "pca"]
    expect_length(pca_ids, 2)

    for (id in pca_ids) {

      res     <- results[results$config_id == id, ]
      cfg     <- configs[configs$config_id == id, ]
      forward <- forward_of(cfg$transformation)
      back    <- back_of(cfg$transformation, ref$configured$config$outcome_range)
      across  <- pca_hand(hand$matrix[parts$train$sample_id, , drop = FALSE],
                          ref$evaluated$evaluation$recipe$pca_threshold)

      leaked <- mean(vapply(parts$folds$splits, function(s) {
        a    <- rsample::analysis(s)
        h    <- rsample::assessment(s)
        fit  <- plsr_hand_fit(across(hand$matrix[a$sample_id, , drop = FALSE]), forward(a$SOC), 1L)
        pred <- back(plsr_hand_predict(fit, across(hand$matrix[h$sample_id, , drop = FALSE]), 1L))
        sqrt(mean((pred - h$SOC)^2))
      }, numeric(1)))

      expect_gt(abs(leaked - res$cv_rmse), 0.01, label = id)

    }

  })

  it("fits the chosen count on the training rows and scores the test rows as their definitions give", {

    skip_unless_slow_tier()

    ref     <- reference()
    hand    <- reference_hand()
    parts   <- eval_partitions(ref)
    results <- ref$evaluated$evaluation$results
    configs <- ref$configured$config$configs

    for (id in results$config_id) {

      res     <- results[results$config_id == id, ]
      cfg     <- configs[configs$config_id == id, ]
      forward <- forward_of(cfg$transformation)
      back    <- back_of(cfg$transformation, ref$configured$config$outcome_range)
      k       <- hand$cv[[id]]$chosen

      x_fit <- hand$matrix[parts$train$sample_id, , drop = FALSE]
      x_new <- hand$matrix[parts$test$sample_id, , drop = FALSE]
      if (cfg$feature_selection == "pca") {
        scores <- pca_hand(x_fit, ref$evaluated$evaluation$recipe$pca_threshold)
        x_fit  <- scores(x_fit)
        x_new  <- scores(x_new)
      }

      pred <- as.numeric(back(plsr_hand_predict(plsr_hand_fit(x_fit, forward(parts$train$SOC), k), x_new, k)))
      want <- hand_metrics(parts$test$SOC, pred)
      got  <- unlist(res[, names(want)])

      expect_lt(max(abs(got - want)), 1e-8, label = id)

    }

  })

})


## ---------------------------------------------------------------------------
## fit()
## ---------------------------------------------------------------------------
## What fit() computes that is worth rebuilding: the members the ranking
## picks, its partitions, each member's out-of-fold predictions and CV
## metrics, its final fit on the test rows, and the intervals' arithmetic.
## Bookkeeping is not rebuilt: statuses, runtimes, the control and parallel
## records, the slimmed workflows, and the applicability domain, which has
## references of its own (test-ad.R). The re-tune is off by default, so each
## member keeps evaluate()'s count, which the tests assert first.

describe("fit() rebuilt by hand", {

  it("takes as members the two best configurations by the CV RPD rebuilt by hand, best first", {

    skip_unless_slow_tier()

    hand   <- reference_hand()
    fitted <- reference_fit()$fitted

    cv_rpd <- vapply(hand$cv, `[[`, numeric(1), "cv_rpd")
    best   <- names(sort(cv_rpd, decreasing = TRUE))[1:2]

    ## Distinct, so the order is the ranking's
    expect_false(anyDuplicated(sort(cv_rpd, decreasing = TRUE)[1:3]) > 0)
    expect_identical(fitted$models$rank_metric, "rpd")
    expect_identical(fitted$models$results$config_id, best)
    expect_identical(fitted$models$best_config, best[1])

  })

  it("draws its calibration rows, fit rows and folds from the training rows alone, by id on every side", {

    skip_unless_slow_tier()

    ref    <- reference()
    fitted <- reference_fit()$fitted
    parts  <- fit_partitions(ref, fitted)
    fit_id <- parts$fit_rows$sample_id
    cal_id <- parts$cal_rows$sample_id
    test   <- parts$test$sample_id

    expect_length(intersect(fit_id, cal_id), 0)
    expect_setequal(c(fit_id, cal_id), parts$train$sample_id)
    expect_length(intersect(test, c(fit_id, cal_id)), 0)
    expect_identical(vapply(fitted$models$uq, `[[`, integer(1), "n_calib"),
                     stats::setNames(rep(length(cal_id), 2), fitted$models$results$config_id))

    ## The out-of-fold predictions hold each fit row once per member, and no
    ## calibration or test row
    oof <- fitted$models$cv_predictions
    expect_true("sample_id" %in% names(oof))
    for (id in fitted$models$results$config_id) {
      own <- oof$sample_id[oof$config_id == id]
      expect_false(anyDuplicated(own) > 0, label = id)
      expect_setequal(own, fit_id)
    }
    expect_length(intersect(oof$sample_id, c(cal_id, test)), 0)

    ## The folds partition the fit rows
    held <- lapply(parts$fit_folds$splits, function(s) rsample::assessment(s)$sample_id)
    expect_false(anyDuplicated(unlist(held)) > 0)
    expect_setequal(unlist(held), fit_id)

  })

  it("predicts each fit row out of fold as the rebuild does, and scores the folds so", {

    skip_unless_slow_tier()

    ref    <- reference()
    hand   <- reference_hand()
    fitted <- reference_fit()$fitted
    parts  <- fit_partitions(ref, fitted)
    res    <- fitted$models$results
    oof    <- fitted$models$cv_predictions

    ## No re-tune ran, so each member is fitted at evaluate()'s count
    expect_identical(res$retune_moved, c(FALSE, FALSE))
    expect_true(all(is.na(res$start_grid_size)))

    for (id in res$config_id) {

      folds <- lapply(parts$fit_folds$splits, function(s) {
        a <- rsample::analysis(s)
        h <- rsample::assessment(s)
        m <- hand_member(ref, hand, id, a$sample_id)
        pred <- m$predict(h$sample_id)
        list(ids = h$sample_id, pred = pred, rmse = sqrt(mean((pred - h$SOC)^2)),
             rpd = stats::sd(h$SOC) / sqrt(mean((pred - h$SOC)^2)))
      })

      ids  <- unlist(lapply(folds, `[[`, "ids"))
      pred <- unlist(lapply(folds, `[[`, "pred"))
      own  <- oof[oof$config_id == id, ]

      expect_identical(nrow(own), length(ids))
      expect_lt(max(abs(own$.pred[match(ids, own$sample_id)] - pred)), 1e-8, label = id)
      expect_lt(abs(res$cv_rmse_mean[res$config_id == id] - mean(vapply(folds, `[[`, numeric(1), "rmse"))), 1e-8, label = id)
      expect_lt(abs(res$cv_rpd_mean[res$config_id == id] - mean(vapply(folds, `[[`, numeric(1), "rpd"))), 1e-8, label = id)

    }

  })

  it("fits each member on the fit rows and scores the test rows as their definitions give", {

    skip_unless_slow_tier()

    ref    <- reference()
    hand   <- reference_hand()
    fitted <- reference_fit()$fitted
    parts  <- fit_partitions(ref, fitted)
    res    <- fitted$models$results

    for (id in res$config_id) {

      m    <- hand_member(ref, hand, id, parts$fit_rows$sample_id)
      want <- hand_metrics(parts$test$SOC, m$predict(parts$test$sample_id))
      got  <- unlist(res[res$config_id == id, names(want)])

      expect_lt(max(abs(got - want)), 1e-8, label = id)

    }

  })

  it("builds the intervals' scores, conformal quantile and measured coverage as the rebuild does", {

    skip_unless_slow_tier()

    ref    <- reference()
    hand   <- reference_hand()
    fitted <- reference_fit()$fitted
    parts  <- fit_partitions(ref, fitted)
    bound  <- ref$configured$config$outcome_range

    ## Both members have their intervals, one on the spectra and one on PCA
    ## scores
    expect_false(any(vapply(fitted$models$uq, is.null, logical(1))))
    expect_setequal(ref$configured$config$configs$feature_selection[
      match(fitted$models$results$config_id, ref$configured$config$configs$config_id)], c("none", "pca"))

    for (id in fitted$models$results$config_id) {

      uq <- fitted$models$uq[[id]]
      m  <- hand_member(ref, hand, id, parts$fit_rows$sample_id)

      ## The signed scores of the calibration residuals
      cal    <- parts$cal_rows
      resid  <- cal$SOC - m$predict(cal$sample_id)
      q      <- forest_quantiles(uq, m$features(cal$sample_id))
      scores <- pmax(q$low - resid, resid - q$high)
      expect_lt(max(abs(uq$scores - scores)), 1e-8, label = id)

      ## The bounds on the test rows from the conformal quantile, and how
      ## many test outcomes they cover
      test   <- parts$test
      bounds <- hand_bounds(m$predict(test$sample_id), forest_quantiles(uq, m$features(test$sample_id)),
                            hand_c_alpha(scores), bound)
      expect_identical(uq$n_test, nrow(test))
      expect_equal(uq$test_coverage, mean(test$SOC >= bounds$lower & test$SOC <= bounds$upper))
      expect_lt(abs(uq$test_mean_width - mean(bounds$upper - bounds$lower)), 1e-8, label = id)

    }

  })

})


## ---------------------------------------------------------------------------
## predict()
## ---------------------------------------------------------------------------

describe("predict() rebuilt by hand", {

  ## The held-back spectra through the rebuild's preprocessing, from the
  ## simulated table itself
  new_model_matrix <- function(ref) {
    sim <- ref$sim$spectra[-ref$rows, ]
    wn  <- grep("^wn_", names(sim), value = TRUE)
    X   <- as.matrix(sim[, wn])
    rownames(X) <- sim$sample_id
    hand_snv_deriv1(hand_resample(X, as.numeric(sub("^wn_", "", wn)))$x)
  }

  it("predicts new spectra by each member as the rebuild does", {

    skip_unless_slow_tier()

    ref     <- reference()
    hand    <- reference_hand()
    out     <- reference_fit()
    fitted  <- out$fitted
    parts   <- fit_partitions(ref, fitted)
    x_new   <- new_model_matrix(ref)

    for (id in fitted$models$results$config_id) {

      m    <- hand_member(ref, hand, id, parts$fit_rows$sample_id)
      pred <- m$predict(x_new)
      got  <- out$predicted[[id]]

      ## Every prediction is under the response bound, so the bound's
      ## winsorizing is not what is compared
      expect_lt(max(pred), fitted$models$response_bound, label = id)

      expect_identical(got$sample_id, rownames(x_new))
      expect_lt(max(abs(got$.pred - pred)), 1e-8, label = id)

    }

  })

  it("gives new spectra the interval the rebuild builds from the stored forest", {

    skip_unless_slow_tier()

    ref    <- reference()
    hand   <- reference_hand()
    out    <- reference_fit()
    fitted <- out$fitted
    parts  <- fit_partitions(ref, fitted)
    x_new  <- new_model_matrix(ref)

    for (id in fitted$models$results$config_id) {

      uq     <- fitted$models$uq[[id]]
      m      <- hand_member(ref, hand, id, parts$fit_rows$sample_id)
      bounds <- hand_bounds(m$predict(x_new), forest_quantiles(uq, m$features(x_new)),
                            hand_c_alpha(uq$scores), ref$configured$config$outcome_range)
      got    <- out$predicted[[id]]

      expect_false(anyNA(got$.pred_lower))
      expect_lt(max(abs(got$.pred_lower - bounds$lower)), 1e-8, label = id)
      expect_lt(max(abs(got$.pred_upper - bounds$upper)), 1e-8, label = id)

    }

  })

})
