# Test Data Fixtures and Generators
# Helper functions to create consistent test data across the test suite


## ---------------------------------------------------------------------------
## Simulated raw spectra on a whole axis
## ---------------------------------------------------------------------------

#' `n` simulated raw mid-infrared spectra on the axis `wn` (highest
#' wavenumber first, the standard 2 cm-1 grid by default), for tests that run
#' the verbs from spectra() on: a baseline sloping up toward low wavenumbers,
#' two Gaussian peaks near 1600 and 1030 cm-1 whose heights vary by row, and
#' white noise of sd `noise` on every band. The outcome follows the first
#' peak's height, 5 + 25 * height plus normal noise of sd `outcome_sd`, so it
#' lies near 7.5 to 20 and a model on any preprocessing finds it. Draws from
#' the session's random stream, so the caller seeds it. Returns `spectra`, a
#' tibble of `wn_<wavenumber>` columns and `sample_id` (`<prefix>001` on),
#' `response`, a tibble of `sample_id` and `SOC`, and `heights`, the peaks'
#' heights by row.
make_peak_spectra <- function(n, wn = seq(4000, 600, by = -2), noise = 0.005,
                              outcome_sd = 1, prefix = "S") {

  heights  <- cbind(stats::runif(n, 0.1, 0.6), stats::runif(n, 0.1, 0.4))
  baseline <- 0.2 + 0.0001 * (4000 - wn)
  peak_1   <- exp(-(wn - 1600)^2 / (2 * 80^2))
  peak_2   <- exp(-(wn - 1030)^2 / (2 * 60^2))

  X <- outer(rep(1, n), baseline) + outer(heights[, 1], peak_1) +
    outer(heights[, 2], peak_2) +
    matrix(stats::rnorm(n * length(wn), sd = noise), nrow = n)
  colnames(X) <- paste0("wn_", wn)

  ids     <- sprintf("%s%03d", prefix, seq_len(n))
  spectra <- tibble::as_tibble(X)
  spectra$sample_id <- ids

  list(spectra  = spectra,
       response = tibble::tibble(sample_id = ids,
                                 SOC = 5 + 25 * heights[, 1] + stats::rnorm(n, sd = outcome_sd)),
       heights  = heights)

}


## ---------------------------------------------------------------------------
## A raw object whose replicate scans share an id
## ---------------------------------------------------------------------------

#' A raw object, read by spectra() from a table, one row per scan of `ids`,
#' so the replicate scans of a sample share its id and are not next to each
#' other in the table: by default five samples, A to E, with three, two,
#' two, one and one scans. An `NA` in `ids` leaves a row without a
#' `sample_id`, as parse_ids(too_few = "na") does. The meta column `scan`
#' holds each row's position in the table, so a test can see which rows a
#' verb kept and in what order. Seeded on its own; the session's random
#' stream is left as it was.
make_replicate_object <- function(ids  = c("A", "B", "A", "C", "B", "A", "D", "C", "E"),
                                  n_wn = 6L,
                                  seed = 11L) {

  withr::local_seed(seed)

  wn_cols <- paste0("wn_", seq(4000, 600, length.out = n_wn))

  df <- tibble::as_tibble(
    matrix(stats::runif(length(ids) * n_wn, 0.2, 1.2), nrow = length(ids),
           dimnames = list(NULL, wn_cols))
  )
  df$id   <- ids
  df$scan <- seq_along(ids)

  spectra(df, id_col = "id", wavelength_cols = wn_cols, verbose = FALSE)

}


## ---------------------------------------------------------------------------
## Synthetic spectra with an outcome every preprocessing keeps
## ---------------------------------------------------------------------------

#' `n` synthetic spectra of `n_wn` bands and an outcome they carry, for any
#' fixture whose rows go through a configuration's recipe. Each spectrum is
#' one baseline shape shared by every row (half a cosine across the bands), a
#' peak whose height varies by row, and small noise; the outcome is the
#' peak's height rescaled, plus measurement noise drawn uniformly within
#' `outcome_noise` of it.
#'
#' The peak's apex is the band just past the middle and its flank the one
#' before it, so both sit in the bands the default window keeps
#' (transform_spectra_matrix() trims (window - 1) / 2 bands at each edge,
#' leaving the middle two of ten): the raw and smoothed bands read the
#' height, the first derivative the flank's slope, the second the apex's
#' curvature. The baseline gives SNV a shape to scale each spectrum against,
#' so the height survives its division. The outcome lies between
#' 1 - outcome_noise and 3 + outcome_noise by construction, inside the
#' default outcome_range, as a soil property does. Draws from the session's
#' random stream, so the caller seeds it. Returns `spectra`, a matrix named on
#' the fixtures' wavenumber axis, and `outcome`.
make_signal_spectra <- function(n, n_wn = 10, outcome_noise = 0.4) {

  band     <- seq_len(n_wn)
  baseline <- cos(pi * (band - 1) / max(n_wn - 1, 1))
  peak     <- exp(-(band - (n_wn %/% 2 + 1))^2 / 2)
  height   <- stats::runif(n)

  spectra <- outer(rep(1, n), baseline) + outer(height, peak) +
    matrix(stats::rnorm(n * n_wn, sd = 0.03), nrow = n)
  colnames(spectra) <- paste0("wn_", seq(4000, by = -2, length.out = n_wn))

  list(spectra = spectra,
       outcome = 1 + 2 * height + stats::runif(n, -outcome_noise, outcome_noise))

}


## ---------------------------------------------------------------------------
## Synthetic spectra whose sites and regions carry shared signal
## ---------------------------------------------------------------------------

#' Synthetic spectra from sites grouped into regions, for tests of grouped
#' resampling and of evaluation by group. Rows come in sites of `site_sizes`
#' rows each, in site order, and site `i` belongs to region
#' `((i - 1) %% n_regions) + 1`. `lone_site = TRUE` appends one site of a
#' single row, which falls in the first region beside other sites.
#'
#' Each row has the shape make_signal_spectra() gives (a shared baseline and
#' a peak whose height varies by row) and the same within-site outcome,
#' 1 + 2 * height plus uniform noise within `outcome_noise`. On top of that,
#' each region and each site raises one band of its own by 0.15, five times
#' the band noise, and shifts the outcome: each site sits `site_effect` above
#' or below its region's level, and each region `region_effect` above or
#' below. The sites' signs are shuffled inside each region, so every region
#' with two or more sites holds a site above and a site below, and the
#' regions' signs are shuffled the same way, so both occur. A constant
#' `site_effect + region_effect` keeps the outcome positive, inside the
#' default outcome_range.
#'
#' What makes it a grouped fixture: a model learns a site's effect from the
#' site's band only when that site's other rows are in training. For a site
#' it has never seen, the band held only noise in training, so the site's
#' effect cannot be predicted from the other sites, and a random split scores
#' better than one that keeps each site, or each region, whole.
#'
#' What it promises, and test-helper-fixtures.R holds it to: at the default
#' sizes, with or without the one-row site, lm() and a ranger forest of 200
#' trees at its default settings, on raw spectra, score worse under
#' site-grouped five-fold, leave-one-site-out and leave-region-out splits
#' than under random five-fold. It promises nothing at other sizes or for
#' other models, and nothing about the order of leave-region-out against
#' leave-site-out, which depends on how the data are built. Setting
#' `site_effect` to zero alone can leave a gap, since a model reads part of a
#' region's effect off its sites' bands and a held-out site loses that part.
#'
#' The axis is derived from the groups and the default window, not chosen:
#' the (DEFAULT_SG_WINDOW - 1) / 2 bands at each edge that the window trims
#' (four at a window of 9), the peak's flank, apex and flank, then a band
#' per region and a band per site, so 27 bands at the defaults and 28 with
#' the one-row site. Draws from the session's random stream, so the caller
#' seeds it. Returns `spectra`, a matrix named on the fixtures' wavenumber
#' axis; `outcome`; `site` and `region`, one label per row; `within`, the
#' within-site part of the outcome; and `site_effect` and `region_effect`,
#' each site's and each region's shift, named by label.
make_grouped_spectra <- function(site_sizes = c(5, 6, 6, 7, 8, 8, 9, 10, 11, 12, 16, 24),
                                 n_regions = 4, lone_site = FALSE,
                                 site_effect = 1, region_effect = 1,
                                 outcome_noise = 0.4) {

  stopifnot(length(site_sizes) >= n_regions)

  ## Sites in row order, each in one region
  if (lone_site) site_sizes <- c(site_sizes, 1)
  n_sites   <- length(site_sizes)
  n         <- sum(site_sizes)
  region_of <- (seq_len(n_sites) - 1) %% n_regions + 1
  site_ix   <- rep(seq_len(n_sites), times = site_sizes)
  region_ix <- region_of[site_ix]

  ## The axis: the bands the default window trims, the peak's flank, apex
  ## and flank, a band per region, a band per site, and the trimmed bands
  ## at the other edge
  trim        <- (DEFAULT_SG_WINDOW - 1) / 2
  n_wn        <- trim + 3 + n_regions + n_sites + trim
  band        <- seq_len(n_wn)
  region_band <- trim + 3 + seq_len(n_regions)
  site_band   <- trim + 3 + n_regions + seq_len(n_sites)

  baseline <- cos(pi * (band - 1) / (n_wn - 1))
  peak     <- exp(-(band - (trim + 2))^2 / 2)
  height   <- stats::runif(n)

  ## Signs alternate from a random start and are then shuffled, so any two or
  ## more groups hold both. sample.int() keeps a group of one from being read
  ## as sample(n).
  shuffle <- function(x) x[sample.int(length(x))]
  signs   <- function(k) shuffle(rep_len(shuffle(c(-1, 1)), k))

  site_sign <- numeric(n_sites)
  for (r in seq_len(n_regions)) {
    in_region            <- which(region_of == r)
    site_sign[in_region] <- signs(length(in_region))
  }
  region_sign <- signs(n_regions)

  ## Each row raises its region's band and its site's band
  marks <- matrix(0, n, n_wn)
  marks[cbind(seq_len(n), region_band[region_ix])] <- 0.15
  marks[cbind(seq_len(n), site_band[site_ix])]     <- 0.15

  spectra <- outer(rep(1, n), baseline) + outer(height, peak) + marks +
    matrix(stats::rnorm(n * n_wn, sd = 0.03), nrow = n)
  colnames(spectra) <- paste0("wn_", seq(4000, by = -2, length.out = n_wn))

  within        <- 1 + 2 * height + stats::runif(n, -outcome_noise, outcome_noise)
  site_shift    <- site_effect * site_sign
  region_shift  <- region_effect * region_sign
  site_labels   <- sprintf("site_%02d", seq_len(n_sites))
  region_labels <- sprintf("region_%d", seq_len(n_regions))

  list(spectra       = spectra,
       outcome       = site_effect + region_effect + within +
                       site_shift[site_ix] + region_shift[region_ix],
       site          = site_labels[site_ix],
       region        = region_labels[region_ix],
       within        = within,
       site_effect   = stats::setNames(site_shift, site_labels),
       region_effect = stats::setNames(region_shift, region_labels))

}


## ---------------------------------------------------------------------------
## Evaluate Test Object
## ---------------------------------------------------------------------------

#' Build a minimal horizons_data object ready for evaluate()
make_eval_object <- function(n = 40, n_wn = 10, n_configs = 2,
                             add_validation = TRUE) {

  set.seed(42)

  ## Spectra and an outcome they carry
  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  ## Role map
  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## Build configs
  models <- rep(c("rf", "cubist"), length.out = n_configs)
  configs <- tibble::tibble(
    config_id         = paste0("cfg_", sprintf("%03d", seq_len(n_configs))),
    model             = models,
    transformation    = "none",
    preprocessing     = "raw",
    feature_selection = "none"
  )

  ## Built from the constructor, so every key the contract declares (the log
  ## among them) arrives on its own; only what the tests set is written here.
  obj <- new_horizons_data(analysis = df, role_map = roles)

  obj$config$configs       <- configs
  obj$config$n_configs     <- n_configs
  obj$config$tuning        <- list(cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L,
                                   final_bayesian_iter = DEFAULT_FINAL_BAYES_ITER,
                                   ranges = merge_ranges(NULL), max_weights = DEFAULT_MAX_WEIGHTS)

  ## What configure() writes beside the grid, at its defaults
  obj$config$recipe        <- list(sg_window     = DEFAULT_SG_WINDOW,
                                   pca_threshold = DEFAULT_PCA_THRESHOLD)
  obj$config$outcome_range <- DEFAULT_OUTCOME_RANGE

  obj$validation["passed"]    <- list(if (add_validation) TRUE)
  obj$validation["timestamp"] <- list(if (add_validation) Sys.time())

  obj

}

#' make_eval_object() on the grid the circuit breaker's rule is read on: the
#' three models with a thread argument (lightgbm, rf, xgboost), two
#' preprocessing methods and two feature selections (CARS and none), twelve
#' configurations in configure()'s order, each named by its parts
make_breaker_grid_object <- function(n = 60) {

  obj  <- make_eval_object(n = n, n_configs = 12)
  grid <- tidyr::crossing(model = c("lightgbm", "rf", "xgboost"), transformation = "none",
                          preprocessing = c("raw", "snv"), feature_selection = c("cars", "none"))

  grid$config_id     <- paste(grid$model, grid$preprocessing, grid$feature_selection, sep = "_")
  obj$config$configs <- grid[, c("config_id", "model", "transformation", "preprocessing", "feature_selection")]

  obj

}

#' make_eval_object()'s configuration and validation on make_grouped_spectra()'s
#' data, for tests of grouped resampling and of evaluation by group: the
#' analysis table holds `sample_id`, the bands as predictors, the outcome as
#' `SOC`, and the `site` and `region` labels as `meta` columns, which
#' evaluate() carries and no model is given. The configuration and
#' validation fields are make_eval_object()'s, so they are set in one place:
#' the recipe settings and the outcome range at configure()'s defaults, and
#' the tuning budget at make_eval_object()'s smaller one for tests (3 folds,
#' a grid of 2, no Bayesian iterations). The data are drawn under `seed`;
#' `lone_site` adds the one-row site.
make_grouped_eval_object <- function(n_configs = 2, lone_site = FALSE, seed = 42,
                                     add_validation = TRUE) {

  template <- make_eval_object(n_configs = n_configs, add_validation = add_validation)

  set.seed(seed)
  sim      <- make_grouped_spectra(lone_site = lone_site)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(nrow(df))))
  df$SOC       <- sim$outcome
  df$site      <- sim$site
  df$region    <- sim$region

  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC", "site", "region"),
    role     = c("id", rep("predictor", length(wn_names)), "outcome", "meta", "meta")
  )

  obj            <- new_horizons_data(analysis = df, role_map = roles)
  obj$config     <- template$config
  obj$validation <- template$validation

  obj

}


## ---------------------------------------------------------------------------
## An axis with a gap in it, made by hand
## ---------------------------------------------------------------------------

#' `obj` with the predictor columns `cols` deleted from its table and its
#' role map, its predictor count kept true, so its axis has a gap where they
#' were: what an earlier standardize(remove_water = TRUE), a band cut
#' upstream or an instrument's missing region leaves. Every name in `cols`
#' must be a predictor.
delete_axis_columns <- function(obj, cols) {

  role_map <- obj$data$role_map
  stopifnot(all(cols %in% role_map$variable[role_map$role == "predictor"]))

  obj$data$analysis     <- obj$data$analysis[, setdiff(names(obj$data$analysis), cols)]
  obj$data$role_map     <- role_map[!role_map$variable %in% cols, ]
  obj$data$n_predictors <- sum(obj$data$role_map$role == "predictor")

  obj

}


## ---------------------------------------------------------------------------
## An axis with masked columns, made by hand
## ---------------------------------------------------------------------------

#' `obj` with the predictor columns `cols` given the masked role, its
#' predictor count kept true: what standardize(remove_water = TRUE) makes of
#' the water bands, on an object small enough to test with. The columns stay
#' in the table and on the axis. Every name in `cols` must be a predictor.
mask_axis_columns <- function(obj, cols) {

  role_map <- obj$data$role_map
  stopifnot(all(cols %in% role_map$variable[role_map$role == "predictor"]))

  role_map$role[role_map$variable %in% cols] <- "masked"

  obj$data$role_map     <- role_map
  obj$data$n_predictors <- sum(role_map$role == "predictor")

  obj

}


## ---------------------------------------------------------------------------
## Fit Test Object: a minimal horizons_eval object ready for fit()
## ---------------------------------------------------------------------------

make_fit_object <- function(n = 60, n_wn = 10, n_configs = 2, seed = 42,
                            n_na = 0L, models = c("rf", "cubist"), feature_selection = "none") {

  set.seed(seed)

  ## Spectra and an outcome they carry
  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  ## Rows with no measured outcome, as add_response() leaves them (#67)
  if (n_na > 0) df$SOC[seq_len(n_na)] <- NA_real_

  ## Role map
  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## Configs: rf + cubist by default (fast, tunable), with no selection
  ## unless one is given for each
  configs <- tibble::tibble(
    config_id         = paste0("cfg_", sprintf("%03d", seq_len(n_configs))),
    model             = models[seq_len(n_configs)],
    transformation    = "none",
    preprocessing     = "raw",
    feature_selection = rep_len(feature_selection, n_configs)
  )

  ## Built from the constructor, so every key the contract declares (the log
  ## among them) arrives on its own; only what the tests set is written here.
  obj <- new_horizons_data(analysis = df, role_map = roles)

  obj$config$configs       <- configs
  obj$config$n_configs     <- n_configs
  obj$config$tuning        <- list(cv_folds = 3L, grid_size = 2L, bayesian_iter = 0L,
                                   final_bayesian_iter = DEFAULT_FINAL_BAYES_ITER,
                                   ranges = merge_ranges(NULL), max_weights = DEFAULT_MAX_WEIGHTS)

  ## What configure() writes beside the grid, at its defaults
  obj$config$recipe        <- list(sg_window     = DEFAULT_SG_WINDOW,
                                   pca_threshold = DEFAULT_PCA_THRESHOLD)
  obj$config$outcome_range <- DEFAULT_OUTCOME_RANGE

  obj$validation$passed    <- TRUE
  obj$validation$timestamp <- Sys.time()

  ## Run evaluate() to populate evaluation slot
  ## prune = FALSE ensures every config gets status "success"
  suppressWarnings(
    evaluate(obj, prune = FALSE, seed = seed)
  )

}


## ---------------------------------------------------------------------------
## A back-transform blow-up
## ---------------------------------------------------------------------------

#' make_eval_object() with a log-transformed outcome, two linear models that
#' extrapolate (plsr and elastic_net), and one held-out row's spectrum far
#' outside the training spectra: its peak raised by `height`, so its
#' prediction lands far above the training outcomes. At the default height
#' the prediction is finite and above the response bound; at 4000 the
#' back-transform overflows to `Inf`. The row is the first of those
#' evaluate() holds out at `seed`, which depend on the outcome and the seed
#' alone (draw_eval_split()); it is `attr(, "blown")`.
make_blowup_object <- function(height = 4, n = 80, seed = 307L) {

  models <- c("plsr", "elastic_net")
  n_wn   <- 14L

  obj <- make_eval_object(n = n, n_wn = n_wn, n_configs = length(models))
  obj$config$configs$model          <- models
  obj$config$configs$config_id      <- paste0(models, "_cfg")
  obj$config$configs$transformation <- "log"
  obj$config$tuning$grid_size       <- 4L

  analysis <- obj$data$analysis
  split    <- draw_eval_split(analysis, "SOC", seed, obj$config$tuning$cv_folds)$split
  blown    <- analysis$sample_id[setdiff(seq_len(nrow(analysis)), split$in_id)[1]]

  wn   <- obj$data$role_map$variable[obj$data$role_map$role == "predictor"]
  peak <- exp(-(seq_len(n_wn) - (n_wn %/% 2 + 1))^2 / 2)
  at   <- match(blown, analysis$sample_id)

  analysis[at, wn] <- as.list(unlist(analysis[at, wn]) + height * peak)
  obj <- set_analysis(obj, analysis)

  structure(obj, blown = blown)

}

#' fit() of make_blowup_object(height) after evaluate(), at seed 307, two
#' members (plsr and elastic_net), no UQ or AD, run under
#' `control_horizons(response_bound = )`, built once per process.
#'
#' @return List: `obj` (the object, with `attr(, "blown")`), `fit` and
#'   `warnings` (every warning fit() raised).
blowup_fit <- function(height, response_bound = TRUE) {
  memo_fixture("blowup_fit", build_blowup_fit, height = height, response_bound = response_bound)
}

build_blowup_fit <- function(height, response_bound) {
  obj <- make_blowup_object(height)
  ev  <- suppressWarnings(evaluate(obj, seed = 307L, prune = FALSE, control = control_horizons(verbose = FALSE)))
  got <- collect_warnings(fit(ev, n_best = 2L, seed = 307L, compute_uq = FALSE, compute_ad = FALSE,
                              control = control_horizons(response_bound = response_bound, verbose = FALSE)), ".")
  list(obj = obj, fit = got$value, warnings = got$warnings)
}

## ---------------------------------------------------------------------------
## An evaluation ranked by hand
## ---------------------------------------------------------------------------

#' `obj` (an evaluated object) with its configurations ranked in the order of
#' `ids`, which names every one of them, best first, for a test of fit()
#' whose point is the order its members run or print in, whatever the
#' fixture's fits scored. Only the cross-validated value of the
#' evaluation's rank metric changes, set to 1 to `length(ids)` in the
#' metric's direction ([set_cv_value()]), and best_config with it.
rank_configs_as <- function(obj, ids) {

  metric <- obj$evaluation$metric
  score  <- seq_along(ids)

  ## A configuration left out would keep its own score and could rank ahead
  ## of best_config
  stopifnot(setequal(ids, obj$evaluation$results$config_id), !anyDuplicated(ids))

  if (METRICS[[metric]] == "maximize") score <- rev(score)

  obj$evaluation             <- set_cv_value(obj$evaluation, metric, score, ids)
  obj$evaluation$best_config <- ids[1]
  obj

}

#' `tables` (the results tables, a slice, or the evaluation slot) with the
#' cross-validated value of `metric` set to `value` for the configurations
#' `ids` (every one by default; `value` recycled over them, in their order),
#' as tables edited by hand that still pass the validator: the `metrics` row
#' and the chosen candidate's reading it is read from both change. An `NA`
#' value has no standard error.
set_cv_value <- function(tables, metric, value, ids = tables$results$config_id) {

  value <- rep_len(as.double(value), length(ids))

  cand <- tables$candidates
  ac   <- which(cand$chosen %in% TRUE & cand$.metric == metric & is.na(cand$group) & cand$config_id %in% ids)
  cand$mean[ac] <- value[match(cand$config_id[ac], ids)]

  m  <- tables$metrics
  at <- which(m$set == "cv" & m$.metric == metric & is.na(m$group) & m$config_id %in% ids)
  m$.estimate[at] <- value[match(m$config_id[at], ids)]
  m$std_err[at]   <- ifelse(is.na(m$.estimate[at]), NA_real_,
                            cand$std_err[ac][match(m$config_id[at], cand$config_id[ac])])

  tables$candidates <- cand
  tables$metrics    <- m
  tables

}


## ---------------------------------------------------------------------------
## Reading a configuration's slice, or the results tables
## ---------------------------------------------------------------------------

#' A set's scores as score_set() returns them, by hand: the value of each
#' metric of METRICS, in that order (or named), and the count of predictions
#' the response bound changed: 0 by default, the bound applied and nothing
#' above it, as under the default setting; `NA` when it was not applied.
hand_scores <- function(values, n_bounded = 0L) {

  values <- if (is.null(names(values))) stats::setNames(values, names(METRICS)) else values

  list(metrics   = tibble::tibble(.metric = names(METRICS), .estimate = unname(values[names(METRICS)])),
       n_bounded = as.integer(n_bounded))

}

#' A scored configuration's slice built by hand: its test-set and
#' cross-validated value of each metric of METRICS, in that order, its
#' training-set value (the test set's unless given), and one chosen
#' candidate holding `params`.
hand_scored_slice <- function(config_id, outcome, test, cv, params = list(mtry = 2), train = test) {

  candidates <- list(
    candidates = tibble::tibble(config_id = config_id, outcome = outcome, candidate = 1L, iter = 0L,
                                group = NA_character_, .metric = names(METRICS), mean = cv, std_err = 0.05,
                                n = 5L, chosen = TRUE),
    params     = tibble::tibble(config_id = config_id, outcome = outcome, candidate = 1L, parameter = names(params),
                                value = as.double(unlist(params)), chosen = TRUE)
  )

  new_slice(config_id, outcome, "success",
            cv         = tibble::tibble(.metric = names(METRICS), .estimate = cv, std_err = 0.05),
            test       = hand_scores(test),
            train      = hand_scores(train),
            candidates = candidates,
            ## the prune gate's reading as prune = FALSE writes it, and no
            ## Bayesian search
            search     = list(below_prune_threshold = NA, bayes_iter = NA_integer_, bayes_stop = NA_character_),
            runtime_secs = 1,
            slot       = "evaluation")

}

#' A member as fit_single_config() returns it, built by hand, for the tests
#' that mock the members: its slice of the members' tables and its fitted
#' parts. `test`, `train` and `cv` are named values of the metrics (a
#' metric left out is `NA`), `cv_se` the cross-validated standard errors,
#' and `n_bounded` the test and training sets' counts (0, the bound applied
#' and nothing above it, as under the default setting; `NA` with it off);
#' `search` the
#' member's `search` record, its re-tune off by default, so `params` holds
#' the point kept and `candidates` nothing; a `start_grid_size` that is not
#' `NA` gives it one candidate, chosen. `warnings` are its warnings' lines.
#' A failed member has its `error`, `class` and `trace`, and no fitted parts.
#' A member's test predictions are `test_predictions`, or else one row per
#' test row of `split_F` (the split fit() hands the member, whose test rows
#' the fit validator holds every member to), each predicted at its observed
#' value; without either, none (a typed table with no rows). A mock of
#' fit_single_config() passes its `split_F` through.
mock_member <- function(config_id, status = "success", outcome = "SOC",
                        test = c(rmse = 0.5, rrmse = 20, rsq_trad = 0.6, ccc = 0.7, rpd = 1.5, mae = 0.4),
                        train = test, cv = c(rmse = 0.45, rpd = 1.6), cv_se = c(rmse = 0.03, rpd = 0.1),
                        n_bounded = c(test = 0L, train = 0L), split_F = NULL,
                        params = list(mtry = 2L), search = list(), cv_above_test = FALSE,
                        cv_above_test_reason = NA_character_, warnings = NULL, error = "mocked",
                        class = NA_character_, trace = NULL, workflow = "fitted workflow",
                        cv_predictions = NULL, test_predictions = NULL, uq = NULL, ad = NULL,
                        retune_gain = NA_real_, runtime_secs = 1) {

  search <- utils::modifyList(list(warm_start = TRUE, start_grid_size = NA_integer_, bayes_iter = NA_integer_,
                                   bayes_stop = NA_character_, retune_moved = FALSE), search)
  notes  <- if (length(warnings) > 0) warning_notes(text_records(warnings), config_id, outcome)

  if (identical(status, "failed")) {

    return(list(
      slice = failed_slice(config_id, outcome, error, class = class, trace = trace, search = search,
                           notes = notes, runtime_secs = runtime_secs, slot = "models"),
      workflow = NULL, cv_predictions = NULL, test_predictions = NULL, uq = NULL, ad = NULL,
      retune_gain = retune_gain
    ))

  }

  metric_rows <- function(values, se = NULL) {
    tibble::tibble(.metric = names(METRICS), .estimate = unname(values[names(METRICS)]),
                   std_err = if (!is.null(se)) unname(se[names(METRICS)]) else NA_real_)
  }

  point <- tibble::as_tibble(params)

  candidates <- if (is.na(search$start_grid_size)) {
    point_tables(point, config_id, outcome)
  } else {
    list(
      candidates = tibble::tibble(config_id = config_id, outcome = outcome, candidate = 1L, iter = 0L,
                                  group = NA_character_, .metric = names(METRICS),
                                  mean = unname(cv[names(METRICS)]), std_err = unname(cv_se[names(METRICS)]),
                                  n = 3L, chosen = TRUE),
      params     = dplyr::mutate(point_tables(point, config_id, outcome)$params, candidate = 1L)
    )
  }

  test_data <- if (!is.null(split_F)) rsample::testing(split_F)

  list(
    slice = new_slice(config_id, outcome, "success",
                      cv           = metric_rows(cv, cv_se),
                      test         = list(metrics = metric_rows(test), n_bounded = n_bounded[["test"]]),
                      train        = list(metrics = metric_rows(train), n_bounded = n_bounded[["train"]]),
                      candidates   = candidates,
                      search       = search,
                      results      = list(cv_above_test = cv_above_test, cv_above_test_reason = cv_above_test_reason),
                      notes        = notes,
                      runtime_secs = runtime_secs,
                      slot         = "models"),
    workflow = workflow, cv_predictions = cv_predictions,
    test_predictions = test_predictions %||% tibble::tibble(
      sample_id       = as.character(test_data$sample_id),
      config_id       = rep(config_id, NROW(test_data)),
      truth           = as.double(test_data[[outcome]]),
      .pred           = as.double(test_data[[outcome]]),
      .pred_unbounded = as.double(test_data[[outcome]])
    ),
    uq = uq, ad = ad, retune_gain = retune_gain
  )

}

#' A unit's slice as the validator reads it when the unit ran without the
#' response bound (`response_bound = NULL`, evaluate_single_config()'s and
#' fit_single_config()'s default): under the setting that turns it off, so
#' its uncounted test and training rows are what the rule asks.
unbounded_slot <- function(tables) {

  c(tables, list(control = control_horizons(response_bound = FALSE)))

}

#' One configuration's value of a metric in a set of the `metrics` table,
#' from a slice or the tables, unnamed; `NA` when it has none.
metric_of <- function(tables, metric, set = "test", config_id = tables$results$config_id[1]) {

  unname(metric_values(tables, set, metric)[config_id])

}

#' A configuration's error note, as its flat row's `error_message` was:
#' `NA` when it has none.
error_of <- function(tables, config_id = tables$results$config_id[1]) {

  errors <- config_errors(tables)

  if (!config_id %in% errors$config_id) return(NA_character_)

  errors$error_message[match(config_id, errors$config_id)]

}

#' A configuration's error note's row of `notes` (`class`, `trace`).
error_note <- function(tables, config_id = tables$results$config_id[1]) {

  tables$notes[tables$notes$type %in% "error" & tables$notes$config_id %in% config_id, , drop = FALSE]

}

#' A configuration's warnings and notes as the tree shows them, as its flat
#' row's `warnings` cell was: `NULL` when it has none.
warnings_of <- function(tables, config_id = tables$results$config_id[1]) {

  render_notes(tables$notes[tables$notes$config_id %in% config_id, , drop = FALSE])

}

#' An evaluation's readings as one row per configuration, for the tests that
#' compare runs value by value: its status, the test-set value of each metric
#' of METRICS and its cross-validated value (`cv_<metric>`), and the chosen
#' hyperparameters (`best_params`, as doubles).
flat_results <- function(evaluation) {

  res <- evaluation$results
  out <- tibble::tibble(config_id = res$config_id, status = res$status)

  for (m in names(METRICS)) out[[m]] <- unname(metric_values(evaluation, "test", m))
  for (m in names(METRICS)) out[[paste0("cv_", m)]] <- unname(metric_values(evaluation, "cv", m))

  out$best_params <- lapply(res$config_id, function(id) params_point(evaluation$params, id))
  out

}

#' The hyperparameters a configuration's search chose, as doubles.
chosen_params <- function(tables, config_id = tables$results$config_id[1]) {

  params_point(tables$params, config_id)

}

#' A configuration's row of `search`.
search_of <- function(tables, config_id = tables$results$config_id[1]) {

  tables$search[tables$search$config_id %in% config_id, , drop = FALSE]

}

#' A configuration's status.
status_of <- function(tables, config_id = tables$results$config_id[1]) {

  tables$results$status[match(config_id, tables$results$config_id)]

}

#' `x` with the cross-validated value of `metric` set to `value` for the
#' configurations `ids` (every one by default), as an evaluation edited by
#' hand: `value` is recycled over `ids`, in their order ([set_cv_value()]).
with_cv_value <- function(x, metric, value, ids = x$evaluation$results$config_id) {

  x$evaluation <- set_cv_value(x$evaluation, metric, value, ids)
  x

}

#' A configuration's slice made from the first configuration of an
#' evaluation's tables under another id: a stand-in for what
#' evaluate_single_config() returns.
template_slice <- function(tables, config_id) {

  relabel_configs(tables[RESULTS_TABLES], tables$results$config_id[1], config_id)

}

#' An evaluation's tables with configurations `to`, each holding the rows of
#' the configuration of `from` beside it, and no other.
relabel_configs <- function(evaluation, from, to) {

  for (name in RESULTS_TABLES) {

    x     <- evaluation[[name]]
    parts <- lapply(seq_along(to), function(k) {
      rows <- x[x$config_id == from[k], , drop = FALSE]
      rows$config_id <- rep(to[k], nrow(rows))
      rows
    })

    evaluation[[name]] <- dplyr::bind_rows(c(list(x[0, ]), parts))

  }

  evaluation

}

## ---------------------------------------------------------------------------
## The model table with some rows' fields replaced
## ---------------------------------------------------------------------------

#' MODEL_SPECS with the named rows' fields replaced, for the calling frame.
#' `rows` holds a list of fields per model, merged with utils::modifyList():
#' a field that is a list is replaced field by field (`threads`), any other
#' whole (`packages`). A package installed nowhere stands for a missing
#' engine, and a second engine's thread option for a table that declares
#' more than ranger's, whatever this machine has installed.
local_model_specs <- function(rows, .env = parent.frame()) {

  testthat::local_mocked_bindings(MODEL_SPECS = utils::modifyList(MODEL_SPECS, rows), .package = "horizons",
                                  .env = .env)

}


## ---------------------------------------------------------------------------
## A tune result scored by hand
## ---------------------------------------------------------------------------

#' A tune result with its candidates' fold RMSEs set by hand, so a test of
#' fit()'s re-tune choice fixes the means and standard errors it reads.
#' `rmse` takes one row of a fold's metrics (its parameters among its
#' columns) and returns that candidate's RMSE on every fold, in the result's
#' fold order.
set_fold_rmse <- function(results, rmse) {

  for (f in seq_len(nrow(results))) {

    m <- results$.metrics[[f]]

    for (r in which(m$.metric == "rmse")) m$.estimate[r] <- rmse(m[r, , drop = FALSE])[f]

    results$.metrics[[f]] <- m

  }

  results

}

#' tune_grid() as the re-tune calls it, its fold RMSEs then set by
#' set_fold_rmse(), for the calling frame
local_hand_scored_grid <- function(rmse, .env = parent.frame()) {

  real_grid <- tune::tune_grid

  testthat::local_mocked_bindings(tune_grid = function(...) set_fold_rmse(real_grid(...), rmse),
                                  .package = "tune", .env = .env)

}

## Three folds' RMSEs for a hand-scored candidate, and their standard error
## (the folds' sd over the square root of three): a candidate at
## LEAD_BASE + k * LEAD_SE trails one at LEAD_BASE by k of its standard errors
LEAD_BASE <- c(1.0, 1.2, 1.4)
LEAD_SE   <- 0.2 / sqrt(3)

#' A scorer for set_fold_rmse() that puts the best candidate `lead` of its
#' standard errors ahead of `incumbent` (evaluate()'s point, clamped): the
#' incumbent at LEAD_BASE + lead * LEAD_SE, the first other candidate the
#' scorer is asked for at LEAD_BASE, and the rest far behind. `$score` is the
#' scorer; `$other()` returns that first other candidate's tuned parameters
#' once the grid has been scored.
lead_scores <- function(incumbent, lead) {

  other <- NULL

  list(
    score = function(row) {
      point <- row[names(incumbent)]
      if (point_matches(incumbent, point)) return(LEAD_BASE + lead * LEAD_SE)
      if (is.null(other)) other <<- point
      if (point_matches(other, point)) LEAD_BASE else LEAD_BASE + 10
    },
    other = function() other
  )

}


## ---------------------------------------------------------------------------
## A valid evaluated object built by hand
## ---------------------------------------------------------------------------

## A configuration grid the door validator accepts (config_findings()), one
## row per id
valid_config_grid <- function(config_id, model = "rf") {

  tibble::tibble(config_id         = config_id,
                 model             = model,
                 transformation    = "none",
                 preprocessing     = "raw",
                 feature_selection = "none")

}

## A minimal valid horizons_eval, built inline (the test-class-core idiom). The
## validators check the split's class and its columns (the id and the outcome,
## by the role map), and the fit validator that its ids are in the analysis
## table, so a classed list with no rows stands in for a real one.
make_valid_eval <- function() {

  ## Two scored configurations (helper-fixtures.R): their test-set and
  ## cross-validated value of each metric, in METRICS' order
  tables <- bind_slices(list(
    hand_scored_slice("cfg_a", "SOC", test = c(1.0, 0.1, 0.9, 0.9, 2.0, 0.8), cv = c(1.1, 0.11, 0.88, 0.88, 1.9, 0.9)),
    hand_scored_slice("cfg_b", "SOC", test = c(2.0, 0.2, 0.8, 0.8, 1.5, 1.1), cv = c(2.1, 0.21, 0.78, 0.78, 1.4, 1.2))
  ), "evaluation")

  ## The run's record, once
  scoring <- list(
    schema   = SCORING_SCHEMA,
    settings = eval_settings(
      cv_folds = 5L, grid_size = 10L, bayesian_iter = 15L, metric = "rpd",
      prune = FALSE, prune_threshold = NA_real_, seed = 42L, seed_rule = SEED_RULE,
      sg_window = DEFAULT_SG_WINDOW, pca_threshold = DEFAULT_PCA_THRESHOLD,
      outcome_range = DEFAULT_OUTCOME_RANGE, response_threshold = NA_real_
    ),
    data     = list(data_hash = "h", data_n_rows = 80L, data_fields = list(outcome = "SOC", ids = "i"),
                    test_n_rows = 20L, test_fields = list(ids = "t"))
  )

  obj <- list(
    ## A configuration the door validator accepts (config_findings()), with
    ## what configure() writes beside the grid at its defaults
    config = list(
      configs = valid_config_grid(c("cfg_a", "cfg_b"), model = c("rf", "plsr")),
      n_configs = 2L,
      tuning  = list(cv_folds = 5L, grid_size = 10L, bayesian_iter = 15L,
                     final_bayesian_iter = DEFAULT_FINAL_BAYES_ITER,
                     ranges = merge_ranges(NULL), max_weights = DEFAULT_MAX_WEIGHTS),
      recipe  = list(sg_window     = DEFAULT_SG_WINDOW,
                     pca_threshold = DEFAULT_PCA_THRESHOLD),
      outcome_range = DEFAULT_OUTCOME_RANGE
    ),
    data       = valid_data_slot(),
    evaluation = c(tables, list(
      scoring          = scoring,
      best_config      = "cfg_a",
      metric           = "rpd",
      screened         = TRUE,
      split            = structure(list(data   = tibble::tibble(sample_id = character(),
                                                                SOC       = numeric()),
                                        in_id  = integer(),
                                        out_id = NA),
                                   class = c("rsplit", "list")),
      n_train          = 80L,
      n_test           = 20L,
      response_trim    = NULL,
      response_bound   = 45.2,
      workers          = 4L,
      layout           = list(workers_per_config = 1L, width = 1L, groups = 4L, unused = 0L,
                              order = "longest first", reruns = 0L),
      recipe           = list(sg_window = 9L, sg_window_cm = 18,
                              pca_threshold = 0.995),
      seed             = 42L,
      seed_rule        = SEED_RULE,
      control          = NULL,
      runtime_secs     = 12.3,
      timestamp        = Sys.time()
    )),
    log = new_log()
  )

  class(obj) <- c("horizons_eval", "horizons_data", "list")
  obj

}

## A small valid analysis table and role map, for the chain tests: two
## samples, three wavenumbers, one outcome.
valid_data_slot <- function() {

  analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    `4000`    = c(0.1, 0.2),
    `3998`    = c(0.2, 0.3),
    `3996`    = c(0.3, 0.4),
    SOC       = c(1.0, 2.0)
  )

  role_map <- tibble::tibble(
    variable = names(analysis),
    role     = c("id", "predictor", "predictor", "predictor", "outcome")
  )

  list(analysis = analysis, role_map = role_map)

}
