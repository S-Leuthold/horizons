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
