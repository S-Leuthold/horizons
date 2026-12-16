## ---------------------------------------------------------------------------
## Tests: predict.horizons_fit()
## ---------------------------------------------------------------------------
## Exercises the predict() verb end to end: point predictions, config
## selection, conformal intervals, the axis-alignment schema gate, the
## non-negativity clamp, graceful degradation, and empirical coverage.
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Helper: build a horizons_eval ready for fit(), large enough for UQ
## ---------------------------------------------------------------------------

make_predict_eval <- function(n = 300, n_wn = 10, transformation = "none",
                              seed = 42, model = "rf") {

  set.seed(seed)

  ## Spectra and a positive outcome they carry, so models fit and intervals
  ## mean something. The outcome stays comfortably positive, so the non-neg
  ## clamp is not spuriously triggered by the clean-data tests (a dedicated
  ## test forces a negative).
  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  configs <- tibble::tibble(
    config_id         = "cfg_001",
    model             = model,
    transformation    = transformation,
    preprocessing     = "raw",
    feature_selection = "none"
  )

  ## Built from the constructor, so every key the contract declares (the log
  ## among them) arrives on its own; only what the tests set is written here.
  obj <- new_horizons_data(analysis = df, role_map = roles)

  obj$config$configs       <- configs
  obj$config$n_configs     <- 1L
  obj$config$tuning        <- list(cv_folds = 3L, grid_size = 3L,
                                   bayesian_iter = 0L, final_bayesian_iter = 0L,
                                   ranges = merge_ranges(NULL), max_weights = DEFAULT_MAX_WEIGHTS)

  ## What configure() writes beside the grid, at its defaults
  obj$config$recipe        <- list(sg_window     = DEFAULT_SG_WINDOW,
                                   pca_threshold = DEFAULT_PCA_THRESHOLD)
  obj$config$outcome_range <- DEFAULT_OUTCOME_RANGE

  obj$validation$passed <- TRUE

  ## The results tables of one scored configuration (helper-fixtures.R),
  ## which fit() ranks on the cross-validated readings (#50). Its chosen
  ## point names one of rf's two tuned parameters, so fit() starts from its
  ## space-filling grid as it does with no point at all.
  tables <- bind_slices(list(hand_scored_slice("cfg_001", "SOC",
                                               test = c(0.4, 0.1, 0.8, 0.85, 1.5, 0.3),
                                               cv   = c(0.45, 0.11, 0.78, 0.83, 1.4, 0.33))), "evaluation")

  ## The settings and data evaluate() records once
  scoring <- list(
    schema   = SCORING_SCHEMA,
    settings = eval_settings(
      cv_folds = 3L, grid_size = 3L, bayesian_iter = 0L, metric = "rpd",
      prune = FALSE, prune_threshold = NA_real_, seed = seed,
      seed_rule = SEED_RULE,
      sg_window = DEFAULT_SG_WINDOW,
      pca_threshold = DEFAULT_PCA_THRESHOLD,
      outcome_range = DEFAULT_OUTCOME_RANGE,
      response_threshold = NA_real_
    ),
    data     = list(data_hash = "h", data_n_rows = as.integer(round(n * 0.8)), data_fields = list(outcome = "SOC"),
                    test_n_rows = as.integer(n - round(n * 0.8)), test_fields = list(ids = "t"))
  )

  evaluation <- c(tables, list(
    scoring     = scoring,
    best_config = "cfg_001",
    metric      = "rpd",
    screened    = TRUE,
    layout       = NULL,
    workers      = 1L,
    ## Stored as evaluate() stores it: positions, the id and the outcome
    split        = slim_split(rsample::initial_split(df, prop = 0.8), obj$data$role_map),
    n_train      = as.integer(round(nrow(df) * 0.8)),
    n_test       = nrow(df) - as.integer(round(nrow(df) * 0.8)),
    ## The bound the test and training metrics were scored under
    response_bound = compute_response_bound(df$SOC),
    recipe       = list(sg_window = DEFAULT_SG_WINDOW, sg_window_cm = NA_real_,
                        pca_threshold = DEFAULT_PCA_THRESHOLD),
    ## The run's seed, which fit() takes
    seed         = as.integer(seed),
    seed_rule    = SEED_RULE,
    runtime_secs = 1,
    timestamp    = Sys.time()
  ))
  obj$evaluation[names(evaluation)] <- evaluation

  class(obj) <- c("horizons_eval", "horizons_data", "list")
  obj

}

## New-data tibble on the SAME training axis, from the training rows' process.
make_new_spectra <- function(n = 8, n_wn = 10, seed = 99) {

  set.seed(seed)
  df <- tibble::as_tibble(make_signal_spectra(n, n_wn)$spectra)
  df$sample_id <- paste0("NEW", seq_len(n))
  df

}

## Fit once, reuse across tests (UQ on; n large enough that calib >= N_CALIB_MIN).
fitted_fixture <- fit(make_predict_eval(), n_best = 1L, compute_uq = TRUE)

## A two-member copy of a fitted object, with no new fit: the best member's
## workflow, UQ and AD bundles, config row and evaluation row filed again under
## a second config_id. A claim about "each config" needs more than one config
## to fail.
add_member_copy <- function(fit, config_id = "cfg_002") {

  from <- fit$models$best_config

  fit$models$workflows[[config_id]] <- fit$models$workflows[[from]]
  fit$models$uq[[config_id]]        <- fit$models$uq[[from]]
  fit$models$ad[[config_id]]        <- fit$models$ad[[from]]
  fit$models$n_models               <- length(fit$models$workflows)

  copy_row <- function(tbl) {
    row           <- tbl[tbl$config_id == from, ]
    row$config_id <- config_id
    dplyr::bind_rows(tbl, row)
  }

  fit$config$configs   <- copy_row(fit$config$configs)
  fit$config$n_configs <- nrow(fit$config$configs)

  ids <- fit$evaluation$results$config_id
  fit$evaluation[RESULTS_TABLES] <- relabel_configs(fit$evaluation[RESULTS_TABLES], c(ids, from),
                                                       c(ids, config_id))

  ## The member's rows of the members' tables, under the copy's id
  members <- fit$models$results$config_id
  fit$models[RESULTS_TABLES] <- relabel_configs(fit$models[RESULTS_TABLES], c(members, from),
                                                c(members, config_id))
  fit$models$test_predictions <- copy_row(fit$models$test_predictions)

  validate_horizons_fit(fit)

}


## ---------------------------------------------------------------------------
## Point predictions
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - point predictions", {

  new_df <- make_new_spectra()

  it("returns one finite .pred per row of new_data, keyed by its sample_id", {

    p <- predict(fitted_fixture, new_df, interval = FALSE)

    expect_s3_class(p, "tbl_df")
    expect_equal(nrow(p), nrow(new_df))
    expect_true(".pred" %in% names(p))
    expect_true("sample_id" %in% names(p))

    ## The zero floor cannot bind here (these predictions sit near 5);
    ## test-outcome-range.R forces a negative prediction to test it.
    expect_true(all(is.finite(p$.pred)))
    expect_equal(p$sample_id, new_df$sample_id)

  })

  it("keys the rows of a data frame with no sample_id by their row numbers", {

    bare <- new_df[setdiff(names(new_df), "sample_id")]
    p    <- NULL

    expect_no_error(p <- predict(fitted_fixture, bare, interval = FALSE))
    expect_identical(p$sample_id, as.character(seq_len(nrow(new_df))))
    expect_true(all(is.finite(p$.pred)))

  })

})


describe("predict.horizons_fit() - metadata columns of any kind", {

  ## A column beside the spectra is not a predictor, whatever it holds: one
  ## carrying a class (a measurement in units, say) and a list column are
  ## carried past the model, and the predictions are the ones without them
  new_df <- make_new_spectra()
  plain  <- predict(fitted_fixture, new_df, interval = FALSE)

  with_meta <- new_df
  with_meta$depth <- structure(seq(5, by = 10, length.out = nrow(new_df)), unit = "cm",
                               class = "measurement")
  with_meta$notes <- lapply(seq_len(nrow(new_df)), function(i) letters[seq_len(i %% 3 + 1)])

  it("predicts the same values for new data with a classed and a list metadata column", {

    expect_true(is.numeric(with_meta$depth) && inherits(with_meta$depth, "measurement"))
    expect_type(with_meta$notes, "list")

    expect_no_error(got <- predict(fitted_fixture, with_meta, interval = FALSE))

    expect_identical(got$sample_id, plain$sample_id)
    expect_identical(got$.pred, plain$.pred)

  })

  it("predicts the same values when the metadata columns come through spectra()", {

    expect_no_error(read <- spectra(with_meta, id_col = "sample_id"))
    meta <- read$data$role_map$variable[read$data$role_map$role == "meta"]

    expect_setequal(meta, c("depth", "notes"))
    expect_identical(predict(fitted_fixture, read, interval = FALSE)$.pred, plain$.pred)

  })

})


describe("predict.horizons_fit() - the wavelength columns at the door", {

  ## The rule spectra() holds a data frame's wavelength columns to: each
  ## column the model reads holds plain numbers, so a list column, or
  ## numbers carrying a class, is refused before any configuration bakes it
  new_df <- make_new_spectra()
  wn     <- grep("^wn_", names(new_df), value = TRUE)

  it("refuses wavelength columns of numbers carrying a class, naming them and the class", {

    classed <- new_df
    for (col in wn[1:2]) classed[[col]] <- structure(classed[[col]], class = "measurement")
    expect_true(is.numeric(classed[[wn[1]]]))

    err <- expect_error(predict(fitted_fixture, classed, interval = FALSE))
    expect_s3_class(err, "horizons_error_input")
    expect_snapshot(error = TRUE, predict(fitted_fixture, classed, interval = FALSE))

  })

  it("refuses a list wavelength column, naming it", {

    listed <- new_df
    listed[[wn[1]]] <- as.list(listed[[wn[1]]])

    err <- expect_error(predict(fitted_fixture, listed, interval = FALSE))
    expect_s3_class(err, "horizons_error_input")
    expect_snapshot(error = TRUE, predict(fitted_fixture, listed, interval = FALSE))

  })

})


## ---------------------------------------------------------------------------
## Config selection
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - config selection", {

  new_df <- make_new_spectra()

  it("config = 'best' uses the top-ranked config (single block, no config_id col)", {

    p <- predict(fitted_fixture, new_df, config = "best", interval = FALSE)

    expect_equal(nrow(p), nrow(new_df))
    expect_false("config_id" %in% names(p))

  })

  it("a specific config_id works", {

    p <- predict(fitted_fixture, new_df, config = "cfg_001", interval = FALSE)
    expect_equal(nrow(p), nrow(new_df))

  })

  it("config = 'all' returns a block per config with a config_id column", {

    two <- add_member_copy(fitted_fixture)
    p   <- predict(two, new_df, config = "all", interval = FALSE)

    expect_true("config_id" %in% names(p))
    expect_equal(nrow(p), nrow(new_df) * 2L)
    expect_equal(p$config_id,
                 rep(names(two$models$workflows), each = nrow(new_df)))

  })

  it("refuses a config that names no member, or puts \"best\" or \"all\" beside others, as predict()", {

    ## "best" and "all" stand alone
    for (bad in list(c("best", "all"), c("cfg_001", "best"), c("all", "cfg_001"))) {
      err <- expect_error(predict(fitted_fixture, new_df, config = bad), class = "horizons_error_input",
                          label = deparse1(bad))
      expect_match(conditionMessage(err), "`config` takes \"best\" or \"all\" on its own, not beside other members.",
                   fixed = TRUE, label = deparse1(bad))
      expect_identical(rlang::call_name(err$call), "predict", label = deparse1(bad))
    }

    ## Ranks are whole numbers of at least 1, and ids are strings that are
    ## not NA; anything else says what config takes
    for (bad in list(TRUE, 1.5, 0, -1, NA_real_, Inf, numeric(0), NULL, NA_character_, character(0),
                     c("cfg_001", NA), factor("cfg_001"))) {
      err <- expect_error(predict(fitted_fixture, new_df, config = bad), class = "horizons_error_input",
                          label = deparse1(bad))
      expect_match(gsub("\\s+", " ", conditionMessage(err)), "or ranks, whole numbers of at least 1", fixed = TRUE,
                   label = deparse1(bad))
      expect_identical(rlang::call_name(err$call), "predict", label = deparse1(bad))
    }

  })

  it("an unknown config_id errors informatively", {

    expect_error(
      predict(fitted_fixture, new_df, config = "nonsense"),
      "not among the fitted models", class = "horizons_error_input"
    )

  })

  it("names every unknown id, and lists what config takes as one list read with \"or\"", {

    fx  <- ens_fitted()
    ids <- names(fx$models$workflows)

    err <- expect_error(predict(fx, ens_test_set(), config = c(ids[1], "nonsense", "other")),
                        class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "Configs \"nonsense\" and \"other\" are not among the fitted models.", fixed = TRUE)
    expect_match(msg, paste0("Available: ", paste0("\"", ids, "\"", collapse = ", "), ", \"best\", or \"all\"; ",
                             "or ranks, as `show_best()` numbers the members."), fixed = TRUE)
    expect_identical(rlang::call_name(err$call), "predict")

  })

})


## ---------------------------------------------------------------------------
## Members by rank
## ---------------------------------------------------------------------------
## config takes ranks, the members' places as show_best() lists them, by
## their own cross-validated metric. The stored fixture has three members
## with distinct predictions, so a rank that reached the wrong member would
## show.

describe("predict.horizons_fit() - members by rank", {

  it("uses show_best()'s first member by default, rank 1, where the evaluation ranked another member first", {

    fx    <- ens_fitted()
    new   <- ens_test_set()
    first <- show_best(fx, n = 1)$config_id

    ## The fixture's two rankings disagree (fixtures/README.md): the
    ## evaluation put another of the members first
    expect_true(fx$evaluation$best_config %in% names(fx$models$workflows))
    expect_false(identical(first, fx$evaluation$best_config))

    by_default <- predict(fx, new, interval = FALSE)

    expect_identical(fx$models$best_config, first)
    expect_identical(by_default, predict(fx, new, config = first, interval = FALSE))
    expect_identical(by_default, predict(fx, new, config = 1, interval = FALSE))
    expect_false(identical(by_default$.pred,
                           predict(fx, new, config = fx$evaluation$best_config, interval = FALSE)$.pred))

  })

  it("predicts a rank's member, numbered as show_best() lists the members, in one block", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id

    expect_length(ranked, 3L)

    for (k in seq_along(ranked)) {

      by_rank <- predict(fx, new, config = k, interval = FALSE)

      expect_identical(by_rank, predict(fx, new, config = ranked[k], interval = FALSE), label = k)
      expect_false("config_id" %in% names(by_rank), label = k)

    }

    ## A rank given as an integer is the same rank
    expect_identical(predict(fx, new, config = 2L, interval = FALSE),
                     predict(fx, new, config = 2, interval = FALSE))

  })

  it("predicts several ranks as the long output, one block per member in the order given", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id
    all    <- predict(fx, new, config = "all", interval = FALSE)

    two <- predict(fx, new, config = c(3, 1), interval = FALSE)

    expect_identical(names(two), names(all))
    expect_identical(two$config_id, rep(ranked[c(3, 1)], each = nrow(new)))
    expect_identical(two, dplyr::bind_rows(all[all$config_id == ranked[3], ], all[all$config_id == ranked[1], ]))

  })

  it("predicts several members by id as it does by rank, one rule for both", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id

    by_rank <- predict(fx, new, config = c(3, 1), interval = FALSE)
    by_id   <- tryCatch(predict(fx, new, config = ranked[c(3, 1)], interval = FALSE), error = function(e) e)

    expect_identical(by_id, by_rank)

  })

  it("reads a member named twice once, by rank or by id", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id

    twice_rank <- tryCatch(predict(fx, new, config = c(2, 1, 2), interval = FALSE), error = function(e) e)
    twice_id   <- tryCatch(predict(fx, new, config = ranked[c(2, 1, 2)], interval = FALSE), error = function(e) e)
    once       <- tryCatch(predict(fx, new, config = c(1, 1), interval = FALSE), error = function(e) e)

    expect_identical(twice_rank, predict(fx, new, config = c(2, 1), interval = FALSE))
    expect_identical(twice_id, predict(fx, new, config = c(2, 1), interval = FALSE))
    expect_identical(once, predict(fx, new, config = 1, interval = FALSE))

  })

  it("predicts \"all\" in the members' own ranking, the members without a rank after the ranked ones", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id

    ## The fixture holds its members in the evaluation's order, which is not
    ## their own ranking (fixtures/README.md)
    expect_false(identical(names(fx$models$workflows), ranked))

    all <- predict(fx, new, config = "all", interval = FALSE)

    expect_identical(unique(all$config_id), ranked)
    expect_identical(all, predict(fx, new, config = seq_along(ranked), interval = FALSE))

    ## The second has no cross-validated RMSE, so it has no rank and comes last
    fx$models <- set_cv_value(fx$models, "rmse", NA_real_, ranked[2])

    expect_identical(unique(predict(fx, new, config = "all", interval = FALSE)$config_id), ranked[c(1, 3, 2)])

  })

  it("refuses a rank past the ranked members, naming how many there are", {

    fx  <- ens_fitted()
    new <- ens_test_set()

    err <- expect_error(predict(fx, new, config = 4), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "`config` asks for rank 4, but the fit has 3 ranked members.", fixed = TRUE)
    expect_match(msg, "Ranks number the members 1 to 3, as `show_best()` lists them, by their own cross-validated RMSE.",
                 fixed = TRUE)
    expect_identical(rlang::call_name(err$call), "predict")

    err <- expect_error(predict(fx, new, config = c(1, 4, 5)), class = "horizons_error_input")
    expect_match(gsub("\\s+", " ", conditionMessage(err)), "asks for ranks 4 and 5, but the fit has 3 ranked members",
                 fixed = TRUE)

  })

  it("gives a member without a cross-validated value of the metric no rank, and names it when a rank runs past", {

    fx     <- ens_fitted()
    new    <- ens_test_set()
    ranked <- show_best(fx, n = Inf)$config_id

    ## The second has no cross-validated RMSE, so the third moves up to 2
    fx$models <- set_cv_value(fx$models, "rmse", NA_real_, ranked[2])
    fx        <- validate_horizons_fit(fx)

    expect_identical(show_best(fx, n = Inf)$config_id, ranked[c(1, 3)])
    expect_identical(predict(fx, new, config = 2, interval = FALSE),
                     predict(fx, new, config = ranked[3], interval = FALSE))

    err <- expect_error(predict(fx, new, config = 3), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "asks for rank 3, but the fit has 2 ranked members.", fixed = TRUE)
    expect_match(msg, paste0("A member without a cross-validated RMSE has no rank; `config` takes its id: \"",
                             ranked[2], "\"."), fixed = TRUE)

  })

  it("refuses on an ensemble, which predicts as a whole, each argument only a fitted object takes, in those words", {

    ens <- ens_built("weighted", compute_uq = FALSE)
    new <- ens_test_set()

    fit_only <- c(lapply(list(2, c(1, 2), "best", "all", ens$ensemble$weights$member[1]),
                         function(value) list(config = value)),
                  list(list(abstain_ood = TRUE), list(abstain_ood = FALSE)))

    for (args in fit_only) {

      label <- deparse1(args)
      err   <- expect_error(rlang::inject(predict(ens, new, !!!args)), class = "horizons_error_input", label = label)
      msg   <- gsub("\\s+", " ", conditionMessage(err))

      expect_match(msg, paste0("An ensemble predicts as a whole, from all its members, so it takes no `", names(args),
                               "`."), fixed = TRUE, label = label)
      expect_match(msg, "on the fitted object the ensemble was built from", fixed = TRUE, label = label)
      expect_false(grepl("misspell", msg, fixed = TRUE), label = label)
      expect_identical(rlang::call_name(err$call), "predict", label = label)

    }

    ## Both at once, in one refusal; an argument no method takes is still a
    ## misspelling
    err <- expect_error(predict(ens, new, config = 1, abstain_ood = TRUE, confg = 2), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "so it takes no `config` and `abstain_ood`.", fixed = TRUE)
    expect_match(msg, "Unknown: `confg`.", fixed = TRUE)
    expect_match(msg, "Did you misspell an argument name?", fixed = TRUE)

  })

})


## ---------------------------------------------------------------------------
## Conformal intervals
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - intervals", {

  new_df <- make_new_spectra()

  it("returns ordered intervals by default", {

    ## The point need not sit inside its interval: CQR bands are asymmetric
    ## and a winsorized .pred can fall outside, so only the bounds' order and
    ## width are promised here; the outcome range is checked below.
    p <- predict(fitted_fixture, new_df)

    expect_true(all(c(".pred_lower", ".pred_upper", ".interval_width") %in% names(p)))
    expect_true(all(p$.pred_lower <= p$.pred_upper))
    expect_equal(p$.interval_width, p$.pred_upper - p$.pred_lower)

    ## The bounds are CQR's: the quantile forest's alpha / 2 and 1 - alpha / 2
    ## residual quantiles about the point, each widened by the conformal
    ## margin, put in order and floored at the outcome range's 0. Neither the
    ## floor nor the response bound binds on this fixture's points.
    uq       <- fitted_fixture$models$uq[["cfg_001"]]
    alpha    <- 1 - uq$level_default
    features <- as.data.frame(recipes::bake(
      workflows::extract_recipe(fitted_fixture$models$workflows[["cfg_001"]], estimated = TRUE),
      new_data = new_df, recipes::all_predictors()
    ))
    q        <- stats::predict(uq$quantile_model, data = features, type = "quantiles",
                               quantiles = c(alpha / 2, 1 - alpha / 2))$predictions
    margin   <- compute_c_alpha(uq$scores, uq$level_default)
    lower    <- p$.pred + q[, 1] - margin
    upper    <- p$.pred + q[, 2] + margin

    expect_equal(p$.pred_lower, pmax(pmin(lower, upper), 0))
    expect_equal(p$.pred_upper, pmax(pmax(lower, upper), 0))

  })

  it("clamps both interval bounds to a recorded outcome range", {

    ## A range set inside the unclamped bounds, so both ends bind. No refit:
    ## predict() reads the range at serving time.
    p0 <- predict(fitted_fixture, new_df)
    r  <- c(stats::median(p0$.pred_lower), stats::median(p0$.pred_upper))

    expect_true(any(p0$.pred_lower < r[1]))
    expect_true(any(p0$.pred_upper > r[2]))

    ## The response bounds have to lie inside the range the door validator
    ## checks them against, so they move with the range.
    capped <- fitted_fixture
    capped$config$outcome_range      <- r
    capped$models$response_bound     <- r[2]
    capped$evaluation$response_bound <- r[2]

    p <- predict(capped, new_df)

    expect_true(all(p$.pred_lower >= r[1] & p$.pred_upper <= r[2]))
    expect_true(all(p$.pred_lower <= p$.pred_upper))
    expect_equal(p$.interval_width, p$.pred_upper - p$.pred_lower)

  })

  it("no quantile crossings even with signed conformal margins", {

    ## A margin this negative pulls each raw bound past the other, so the
    ## ordering below holds only through the crossing repair.
    local_mocked_bindings(compute_c_alpha = function(scores, level) -1e6)

    p <- predict(fitted_fixture, new_df)

    expect_true(all(p$.pred_lower <= p$.pred_upper))
    expect_true(all(p$.interval_width >= 0))

  })


  it("interval = FALSE returns point predictions only", {

    p <- predict(fitted_fixture, new_df, interval = FALSE)
    expect_false(".pred_lower" %in% names(p))

  })

  it("returns point predictions, silently, for a config with no UQ bundle by default", {

    ## Strip the UQ bundle to simulate compute_uq = FALSE for this config.
    no_uq <- fitted_fixture
    no_uq$models["uq"] <- list(NULL)

    expect_no_warning(p <- predict(no_uq, new_df))
    expect_false(".pred_lower" %in% names(p))
    expect_true(".pred" %in% names(p))

  })

  it("gives NA bounds, and says so once, when interval = TRUE asks for intervals a config has no bundle for (#145)", {

    no_uq <- fitted_fixture
    no_uq$models["uq"] <- list(NULL)

    w <- expect_warning(p <- predict(no_uq, new_df, interval = TRUE),
                        class = "horizons_warning_skipped")

    expect_identical(w$log$ids[[1]], "cfg_001")
    expect_match(conditionMessage(w), "no UQ bundle", fixed = TRUE)
    expect_true(all(c(".pred_lower", ".pred_upper", ".interval_width") %in% names(p)))
    expect_true(all(is.na(p$.pred_lower)))
    expect_true(all(is.finite(p$.pred)))

  })

  it("under config = 'all', fills the bounds of the configs with a bundle and leaves the rest NA", {

    two <- add_member_copy(fitted_fixture)
    two$models$uq[["cfg_002"]] <- NULL

    expect_no_warning(p <- predict(two, new_df, config = "all"))

    expect_true(all(!is.na(p$.pred_lower[p$config_id == "cfg_001"])))
    expect_true(all(is.na(p$.pred_lower[p$config_id == "cfg_002"])))

  })

  it("refuses an interval that is not TRUE, FALSE or NULL", {

    expect_error(predict(fitted_fixture, new_df, interval = "yes"),
                 "`interval` must be `TRUE`, `FALSE`, or `NULL`", fixed = TRUE,
                 class = "horizons_error_input")

  })

})


## ---------------------------------------------------------------------------
## Axis-alignment schema gate
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - schema gate", {

  it("errors informatively when new_data is missing expected wavelengths", {

    bad <- make_new_spectra()
    names(bad)[1:3] <- c("wn_9000", "wn_8998", "wn_8996")  # off training axis

    expect_error(
      predict(fitted_fixture, bad),
      "missing.*predictor column"
    )

  })

  ## models$predictor_schema is a later addition; objects written before it
  ## skip the wavenumber-axis gate.
  it("still skips the axis gate when predictor_schema is NULL", {

    obj <- list(models = list(predictor_schema = NULL))
    new <- tibble::tibble(sample_id = "A", nonsense = 1)

    ## Nothing on the training axis at all, but no schema to check it against.
    expect_true(check_predictor_schema(obj, new, new))

  })

})


## ---------------------------------------------------------------------------
## A model trained with masked columns
## ---------------------------------------------------------------------------
## Its transform reads the masked columns beside the modeled ones, so new
## data must carry them; new data that masks a column the model was trained
## on is refused.

describe("predict.horizons_fit() - a model trained with masked columns", {

  ## Twenty bands, two inside the window's reach masked, and a first
  ## derivative, whose windows read them
  masked_cols <- c("wn_3972", "wn_3970")
  train       <- mask_axis_columns(make_predict_eval(n = 150, n_wn = 20), masked_cols)
  train$config$configs$preprocessing <- "deriv1"

  masked_fit <- suppressWarnings(fit(train, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE))

  new_df <- make_new_spectra(n_wn = 20)
  new_hd <- function(masked = character(0)) {
    roles <- tibble::tibble(variable = c(grep("^wn_", names(new_df), value = TRUE), "sample_id"),
                            role     = c(rep("predictor", 20), "id"))
    hd <- new_horizons_data(analysis = new_df, role_map = roles)
    if (length(masked)) mask_axis_columns(hd, masked) else hd
  }

  it("records the modeled columns as its schema, and needs the masked ones in new data too", {

    expect_identical(masked_fit$models$predictor_schema,
                     setdiff(grep("^wn_", names(new_df), value = TRUE), masked_cols))

    err <- expect_error(predict(masked_fit, new_df[, setdiff(names(new_df), "wn_3970")]),
                        "missing 1 predictor column the model expects", fixed = TRUE,
                        class = "horizons_error_input")
    expect_match(gsub("\\s+", " ", conditionMessage(err)), "1 of them is masked in the training data", fixed = TRUE)

    ## The same as an object whose axis lacks them
    short <- delete_axis_columns(new_hd(), masked_cols)

    expect_error(predict(masked_fit, short), "missing 2 predictor columns the model expects",
                 fixed = TRUE, class = "horizons_error_input")

  })

  it("predicts the same from new data with the same mask, without it, or as a data frame", {

    as_frame  <- predict(masked_fit, new_df, interval = FALSE)
    unmasked  <- predict(masked_fit, new_hd(), interval = FALSE)
    same_mask <- predict(masked_fit, new_hd(masked_cols), interval = FALSE)

    expect_true(all(is.finite(as_frame$.pred)))
    expect_identical(unmasked, as_frame)
    expect_identical(same_mask, as_frame)

  })

  it("refuses new data that masks a column the model was trained on", {

    err <- expect_error(predict(masked_fit, new_hd(c(masked_cols, "wn_3974"))),
                        "masks 1 column the model was trained on", fixed = TRUE,
                        class = "horizons_error_input")
    expect_match(gsub("\\s+", " ", conditionMessage(err)), "remove_water = FALSE", fixed = TRUE)

    ## And a model trained with nothing masked, on new data that masks
    expect_error(predict(fitted_fixture, mask_axis_columns(
                   new_horizons_data(analysis = make_new_spectra(),
                                     role_map  = tibble::tibble(variable = c(paste0("wn_", seq(4000, by = -2, length.out = 10)), "sample_id"),
                                                                role     = c(rep("predictor", 10), "id"))),
                   "wn_3992")),
                 "masks 1 column the model was trained on", fixed = TRUE, class = "horizons_error_input")

  })

  it("refuses it for an ensemble too, whose door is the same check", {

    ens  <- ens_built("weighted", compute_uq = FALSE)
    wn   <- ens$models$predictor_schema
    rows <- ens_test_set()[, c("sample_id", wn)]
    hd   <- new_horizons_data(analysis = rows,
                              role_map = tibble::tibble(variable = c("sample_id", wn),
                                                        role     = c("id", rep("predictor", length(wn)))))

    expect_error(predict(ens, mask_axis_columns(hd, wn[10])),
                 "masks 1 column the model was trained on", fixed = TRUE, class = "horizons_error_input")

  })

  it("returns NA for a row missing a value in a masked column, which its windows read", {

    holed <- new_df
    holed$wn_3970[3] <- NA_real_

    out <- suppressWarnings(predict(masked_fit, holed, interval = FALSE))

    expect_true(is.na(out$.pred[3]))
    expect_true(all(is.finite(out$.pred[-3])))

  })

})


## ---------------------------------------------------------------------------
## Non-negativity floor
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - non-negativity floor", {

  ## Soil properties from MIR are non-negative; interval bounds floor at 0.
  ## The point floor cannot bind on this fixture (its predictions sit near 5);
  ## test-outcome-range.R forces a negative prediction to test it.
  it("floors interval bounds at 0", {

    ## A margin this large takes every raw lower bound far below 0
    local_mocked_bindings(compute_c_alpha = function(scores, level) 1e6)

    p <- predict(fitted_fixture, make_new_spectra())
    expect_equal(p$.pred_lower, rep(0, nrow(p)))

  })

})


## ---------------------------------------------------------------------------
## Input validation
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - input validation", {

  it("rejects a non-horizons_fit object", {

    err <- expect_error(predict.horizons_fit(list(), make_new_spectra()),
                        class = "horizons_error_validation")
    expect_true(any(grepl("is not a <horizons_fit> object", err$findings, fixed = TRUE)))

  })

  it("refuses new_data that is neither a horizons_data nor a data frame, as predict()", {

    err <- expect_error(predict(fitted_fixture, as.matrix(make_new_spectra())),
                        class = "horizons_error_input")
    expect_identical(rlang::call_name(err$call), "predict")
    expect_snapshot(predict(fitted_fixture, list(a = 1)), error = TRUE)

  })

  it("refuses a horizons_data new_data with no predictor columns", {

    new_df <- make_new_spectra()
    hd <- new_horizons_data(
      analysis = new_df,
      role_map = tibble::tibble(variable = names(new_df),
                                role     = c(rep("meta", ncol(new_df) - 1L), "id"))
    )

    err <- expect_error(predict(fitted_fixture, hd), class = "horizons_error_input")
    expect_identical(rlang::call_name(err$call), "predict")
    expect_snapshot(predict(fitted_fixture, hd), error = TRUE)

  })

  it("refuses at its door a fit whose transformation it does not know, serving nothing (#234)", {

    ## An object edited out of shape: an unknown transformation once reached
    ## the back-transform, which served the predictions untransformed
    broken <- fitted_fixture
    broken$config$configs$transformation <- "bogus"

    err <- expect_error(predict(broken, make_new_spectra(), interval = FALSE),
                        class = "horizons_error_validation")
    expect_true(any(grepl("unknown transformation value \"bogus\"", err$findings, fixed = TRUE)))

  })

  it("refuses at its door a fit whose data was removed by hand, and one whose grid has no models (#257)", {

    ## No verb returns a fit without its data, so it is checked as the
    ## configured object it is rather than refused for its split
    stripped <- fitted_fixture
    stripped$data$analysis <- NULL
    stripped$data$role_map <- NULL

    err <- expect_error(predict(stripped, make_new_spectra(), interval = FALSE),
                        class = "horizons_error_validation")
    expect_true("The object is configured but has no outcome role" %in% err$findings)

    stripped$config$configs$model <- NULL

    err <- expect_error(predict(stripped, make_new_spectra(), interval = FALSE),
                        class = "horizons_error_validation")
    expect_true("config$configs has no model column" %in% err$findings)

  })

  it("refuses an abstain_ood that is not TRUE or FALSE", {

    new_df <- make_new_spectra()

    expect_error(predict(fitted_fixture, new_df, abstain_ood = NA),
                 "`abstain_ood` must be `TRUE` or `FALSE`", fixed = TRUE,
                 class = "horizons_error_input")

  })

  it("accepts a horizons_data object as new_data", {

    ## Wrap new spectra as a minimal horizons_data (id + predictors), plus a
    ## meta column, which is not a predictor and so is dropped by role.
    new_df      <- make_new_spectra()
    wn          <- setdiff(names(new_df), "sample_id")
    new_df$site <- "plot_1"

    hd <- new_horizons_data(
      analysis = new_df,
      role_map = tibble::tibble(
        variable = c("sample_id", wn, "site"),
        role     = c("id", rep("predictor", length(wn)), "meta")
      )
    )

    expect_named(resolve_new_data(hd), c("sample_id", wn))

    p <- predict(fitted_fixture, hd, interval = FALSE)
    expect_equal(nrow(p), nrow(new_df))

  })

})


## ---------------------------------------------------------------------------
## Arguments in `...` (#141)
## ---------------------------------------------------------------------------
## predict() has no level argument: intervals are at the level the UQ was
## calibrated at. A `level` warns that it is ignored, and any other argument
## (a misspelled one, say) aborts rather than being dropped.

describe("predict.horizons_fit() - arguments in ...", {

  new_df <- make_new_spectra()

  it("warns that level is ignored and returns the calibration-level intervals", {

    ## Precondition: the fixture's bundle was calibrated at 0.90.
    expect_equal(fitted_fixture$models$uq[["cfg_001"]]$level_default, 0.90)

    reference <- predict(fitted_fixture, new_df)

    w <- expect_warning(
      p <- predict(fitted_fixture, new_df, level = 0.95),
      class = "horizons_warning_input"
    )

    expect_match(conditionMessage(w), "0.9.", fixed = TRUE)
    expect_equal(p, reference)

    ## Raised at the end, carrying its record
    expect_identical(w$log$topic, "input")
    expect_identical(w$log$verb, "predict")

  })

  it("names the bundle's calibration level, or the default when there is no bundle", {

    ## The warning reads uq$level_default, not the constant.
    relevelled <- fitted_fixture
    relevelled$models$uq[["cfg_001"]]$level_default <- 0.8

    w <- expect_warning(
      predict(relevelled, new_df, level = 0.95),
      class = "horizons_warning_input"
    )

    expect_match(conditionMessage(w), "0.8.", fixed = TRUE)

    no_uq <- fitted_fixture
    no_uq$models["uq"] <- list(NULL)

    w <- expect_warning(
      predict(no_uq, new_df, level = 0.95),
      class = "horizons_warning_input"
    )

    expect_match(conditionMessage(w), paste0(DEFAULT_UQ_LEVEL, "."), fixed = TRUE)

  })

  it("errors on any other argument, naming it", {

    expect_error(
      predict(fitted_fixture, new_df, intervals = FALSE),
      class  = "horizons_error_input",
      regexp = "intervals"
    )

    ## The stats convention's `newdata` is not `new_data`.
    expect_error(
      predict(fitted_fixture, newdata = new_df),
      class  = "horizons_error_input",
      regexp = "newdata"
    )

  })

  it("a call with neither is unchanged", {

    expect_no_warning(p <- predict(fitted_fixture, new_df))
    expect_true(all(c(".pred", ".pred_lower", ".pred_upper") %in% names(p)))

  })

})

describe("check_predict_dots()", {

  it("does not evaluate the dots, and collects the level warning rather than raising it", {

    col <- log_open("predict")

    expect_no_warning(
      check_predict_dots(level = stop("evaluated"), .level_default = 0.9, .collector = col)
    )
    expect_identical(log_rows(col)$topic, "input")

    expect_error(
      check_predict_dots(foo = stop("evaluated"), .level_default = 0.9,
                         .collector = log_open("predict")),
      class  = "horizons_error_input",
      regexp = "foo"
    )

  })

  it("refuses unnamed arguments, showing them", {

    expect_error(
      check_predict_dots(0.95, .level_default = 0.9, .collector = log_open("predict")),
      class  = "horizons_error_input",
      regexp = "0.95"
    )

  })

  it("aborts rather than warns when level comes with an unknown argument", {

    expect_error(
      check_predict_dots(level = 0.95, foo = 1, .level_default = 0.9,
                         .collector = log_open("predict")),
      class = "horizons_error_input"
    )

  })

  it("is silent on empty dots", {

    col <- log_open("predict")
    expect_no_condition(check_predict_dots(.level_default = 0.9, .collector = col))
    expect_length(col$events, 0)

  })

  it("checks user arguments that share a name with its own", {

    col <- log_open("predict")

    expect_error(
      check_predict_dots(call = 1, .level_default = 0.9, .collector = col),
      class  = "horizons_error_input",
      regexp = "call"
    )

    expect_error(
      check_predict_dots(level_default = 0.95, .level_default = 0.9, .collector = col),
      class  = "horizons_error_input",
      regexp = "level_default"
    )

    expect_error(
      check_predict_dots(collector = 1, .level_default = 0.9, .collector = col),
      class  = "horizons_error_input",
      regexp = "collector"
    )

  })

})


## ---------------------------------------------------------------------------
## Rows that cannot be predicted: bake first, predict the rest
## ---------------------------------------------------------------------------
## A row flagged on arrival, or non-finite after a configuration's recipe, is
## returned as NA in every column and named in one flagged warning; no engine,
## forest or distance sees it (conditions.md, rows are removed only where
## modeling happens).

describe("predict.horizons_fit() - one row of new_data", {

  it("returns one prediction with its interval and AD for a single row", {

    one <- make_new_spectra(n = 1)

    p <- predict(fitted_fixture, one)

    expect_equal(nrow(p), 1L)
    expect_true(is.finite(p$.pred) && is.finite(p$.pred_lower) && is.finite(p$.pred_upper))
    expect_lte(p$.pred_lower, p$.pred_upper)
    expect_false(is.na(p$.ad_flag))

  })

})


describe("predict.horizons_fit() - zero rows of new_data", {

  it("returns zero rows with the call's columns, running no engine", {

    seen <- 0L
    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      seen <<- seen + 1L
      stop("no engine should run")
    })

    zero <- make_new_spectra()[0, ]

    p <- predict(fitted_fixture, zero)

    expect_equal(nrow(p), 0L)
    expect_named(p, c("sample_id", ".pred", ".pred_lower", ".pred_upper", ".interval_width",
                      ".ad_distance", ".ad_flag"))
    expect_identical(seen, 0L)

    two <- add_member_copy(fitted_fixture)
    expect_true("config_id" %in% names(predict(two, zero, config = "all", interval = FALSE)))

  })

  it("still says an ignored level is ignored", {

    expect_warning(predict(fitted_fixture, make_new_spectra()[0, ], level = 0.95),
                   class = "horizons_warning_input")

  })

})


describe("predict.horizons_fit() - flagged rows", {

  new_df <- make_new_spectra()
  wn     <- grep("^wn_", names(new_df), value = TRUE)

  ## The rows each call of the workflow's predict method was given
  local_engine_rows <- function(env = parent.frame()) {
    seen <- new.env()
    seen$rows <- integer(0)
    real <- utils::getS3method("predict", "workflow")
    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      seen$rows <- c(seen$rows, nrow(new_data))
      real(object, new_data, ...)
    }, frame = env)
    seen
  }

  as_flagged_data <- function(df, flag) {
    df$.flag <- flag
    new_horizons_data(
      analysis = df,
      role_map = tibble::tibble(
        variable = c(wn, "sample_id", ".flag"),
        role     = c(rep("predictor", length(wn)), "id", "meta")
      )
    )
  }

  it("returns rows flagged on arrival as NA, unpredicted, and names them once", {

    flag   <- rep(NA_character_, nrow(new_df))
    flag[c(2, 5)] <- "standardize"
    seen   <- local_engine_rows()

    w <- expect_warning(p <- predict(fitted_fixture, as_flagged_data(new_df, flag)),
                        class = "horizons_warning_flagged")

    expect_identical(seen$rows, nrow(new_df) - 2L)
    expect_setequal(w$log$ids[[1]], new_df$sample_id[c(2, 5)])
    expect_match(conditionMessage(w), "flagged on arrival", fixed = TRUE)

    expect_true(all(is.na(as.matrix(p[c(2, 5), c(".pred", ".pred_lower", ".pred_upper", ".ad_distance")]))))

    ## The other rows are what they are without the flagged ones
    alone <- predict(fitted_fixture, new_df[-c(2, 5), ])
    expect_equal(p[-c(2, 5), ], alone, ignore_attr = TRUE)

  })

  it("returns a row non-finite after the recipe as NA, naming it once over every configuration", {

    bad <- new_df
    bad[3, wn] <- NA_real_
    two <- add_member_copy(fitted_fixture)

    w <- collect_warnings(p <- predict(two, bad, config = "all"), "could not be predicted")$warnings

    expect_length(w, 1L)
    expect_identical(w[[1]]$log$ids[[1]], bad$sample_id[3])
    expect_identical(w[[1]]$log$n, 1L)

    ## Both configurations left it non-finite, and the warning names them
    msg <- gsub("[[:space:]\u00a0]+", " ", conditionMessage(w[[1]]))
    expect_match(msg, 'not finite after the recipe of "cfg_001" and "cfg_002"', fixed = TRUE)

    row3 <- p[p$sample_id == bad$sample_id[3], ]
    expect_true(all(is.na(as.matrix(row3[, c(".pred", ".pred_lower", ".ad_distance")]))))
    expect_true(all(is.finite(p$.pred[p$sample_id != bad$sample_id[3]])))

  })

  it("returns a flat spectrum in a bare data frame as NA, naming it once, not twice", {

    ## The transform step returns it NA and names it; predict() names it
    ## too, by sample id, and the step's own warning is not raised again
    flat <- new_df
    flat[4, wn] <- 0.5

    w <- collect_warnings(p <- predict(fitted_fixture, flat))$warnings

    expect_length(w, 1L)
    expect_true(inherits(w[[1]], "horizons_warning_flagged"))
    expect_identical(w[[1]]$log$ids[[1]], flat$sample_id[4])
    expect_false(grepl("step_transform_spectra", conditionMessage(w[[1]]), fixed = TRUE))
    expect_true(is.na(p$.pred[p$sample_id == flat$sample_id[4]]))
    expect_true(all(is.finite(p$.pred[p$sample_id != flat$sample_id[4]])))

  })

  it("predicts nothing when every row is bad, and keeps every column", {

    flag <- rep("standardize", nrow(new_df))
    seen <- local_engine_rows()

    w <- expect_warning(p <- predict(fitted_fixture, as_flagged_data(new_df, flag)),
                        class = "horizons_warning_flagged")

    expect_length(seen$rows, 0L)
    expect_equal(nrow(p), nrow(new_df))
    expect_true(all(c(".pred", ".pred_lower", ".ad_distance", ".ad_flag") %in% names(p)))

    ## A numeric NA, the type .pred has when anything is predicted
    expect_identical(p$.pred, rep(NA_real_, nrow(new_df)))

  })

  it("fails a configuration at its bake step when the bake cannot run", {

    local_mocked_bindings(bake_predictors = function(...) stop("the recipe broke"))

    err <- expect_error(predict(fitted_fixture, new_df), class = "horizons_error_prediction_failed")
    expect_identical(err$results$step, "bake")

  })

})


## ---------------------------------------------------------------------------
## What predict() reports, and where (decision 1)
## ---------------------------------------------------------------------------
## predict() returns predictions only. Its warnings are collected as it runs
## and raised once per topic at its end, each carrying its record as the
## field `log`; nothing is written to the object.

describe("predict.horizons_fit() - what it reports", {

  new_df <- make_new_spectra()

  ## Three topics in one call: an ignored level (input), winsorized
  ## predictions (applicability), intervals on a selected fit (quality)
  noisy <- function() {
    x <- fitted_fixture
    x$models$response_bound    <- stats::median(predict(fitted_fixture, new_df)$.pred)
    x$models$selection_present <- TRUE
    x
  }

  it("raises each topic once, at the end, with its record", {

    caught <- list()
    p <- withCallingHandlers(
      predict(noisy(), new_df, level = 0.95),
      warning = function(w) {
        caught[[length(caught) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )

    topics <- vapply(caught, function(w) w$log$topic, character(1))
    expect_identical(sort(topics), c("applicability", "input", "quality"))
    expect_true(all(vapply(caught, inherits, logical(1), what = "horizons_warning")))
    expect_null(attr(p, "winsorized"))

  })

  it("under warn = 2, ends with the predictions on the error", {

    x <- noisy()
    reference <- suppressWarnings(predict(x, new_df))

    withr::local_options(warn = 2)

    err <- expect_error(predict(x, new_df), class = "horizons_error_promoted_warnings")
    expect_identical(err$object, reference)
    expect_setequal(err$log$topic, c("applicability", "quality"))

  })

})


## ---------------------------------------------------------------------------
## Empirical coverage (the high-value assertion: validates signed CQR + scale)
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - empirical coverage", {

  it("achieves approximately nominal coverage on held-out data", {

    ## Hold out a labeled test set the model never saw, predict 90% intervals,
    ## and check the fraction covered is in a tolerance band around 0.90. This
    ## is the test that would catch a double-transform scale bug or a broken
    ## conformal margin. Data-size gated for safety.
    ## Same data-generating process as the training fixture's.
    set.seed(2024)
    n_test  <- 120
    sim     <- make_signal_spectra(n_test)
    test_df <- tibble::as_tibble(sim$spectra)
    test_df$sample_id <- paste0("T", seq_len(n_test))
    truth   <- sim$outcome

    p <- predict(fitted_fixture, test_df)   # intervals at the fitted level (0.90)

    covered  <- mean(truth >= p$.pred_lower & truth <= p$.pred_upper)

    ## Wide tolerance: synthetic data + a single split is noisy, but a broken
    ## interval (e.g. double back-transform) would land far outside this band.
    expect_gt(covered, 0.70)
    expect_lte(covered, 1.00)

  })

})


## ---------------------------------------------------------------------------
## Response upper bound (deploy-time winsorization guardrail)
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - response bound guardrail", {

  new_df <- make_new_spectra()

  it("fit() stores models$response_bound = max(training outcome) * RESPONSE_BOUND_MARGIN", {

    ## The training rows are the ones the final model was fit on, whose ids
    ## the out-of-fold predictions carry (#68); UQ is on here, so the
    ## calibration rows are out.
    ##
    ## A bound over Split F's whole training part and one over the fit rows
    ## differ when the training part's largest outcome is a calibration row.
    ## The shared fit's largest calibration outcome is raised above every
    ## other, which keeps it in the top stratum of the calibration split, so
    ## the refit draws that split as it was. The stored split records the
    ## outcome too, and is raised with it.
    eval_obj  <- make_predict_eval()
    analysis  <- eval_obj$data$analysis
    train_ids <- rsample::training(fitted_fixture$evaluation$split)$sample_id
    calib_ids <- setdiff(train_ids, fitted_fixture$models$cv_predictions$sample_id)
    top_calib <- which(analysis$sample_id %in% calib_ids)
    top_calib <- top_calib[which.max(analysis$SOC[top_calib])]
    eval_obj$data$analysis$SOC[top_calib]    <- max(analysis$SOC) + 1
    eval_obj$evaluation$split$data$SOC[top_calib] <- max(analysis$SOC) + 1

    ## suppressWarnings(): tibble's note that the hand-built evaluation has
    ## no best_params column, as the shared fit raises it
    refit <- suppressWarnings(fit(eval_obj, n_best = 1L, compute_uq = TRUE))

    soc      <- eval_obj$data$analysis$SOC
    ids      <- eval_obj$data$analysis$sample_id
    fit_rows <- ids %in% unique(refit$models$cv_predictions$sample_id)

    ## Precondition: the fixture discriminates
    expect_gt(max(soc[ids %in% train_ids]), max(soc[fit_rows]))

    expect_equal(refit$models$response_bound, max(soc[fit_rows]) * RESPONSE_BOUND_MARGIN)

  })

  it("winsorizes predictions to an injected low bound with a visible warning", {

    ## Force the clamp by injecting a bound below the known prediction range.
    p_raw <- predict(fitted_fixture, new_df, interval = FALSE)
    bound <- stats::median(p_raw$.pred)   # guaranteed to clip ~half the values

    clamped_fixture <- fitted_fixture
    clamped_fixture$models$response_bound <- bound

    w <- expect_warning(
      p <- predict(clamped_fixture, new_df, interval = FALSE),
      "winsorized", class = "horizons_warning_applicability"
    )

    expect_true(all(p$.pred <= bound))
    expect_equal(nrow(p), nrow(new_df))

    ## The record names the samples it clamped
    clipped <- new_df$sample_id[p_raw$.pred > bound]
    expect_gt(length(clipped), 0)
    expect_setequal(w$log$ids[[1]], clipped)
    expect_identical(w$log$n, length(clipped))

  })

  it("follows the fit's setting: bounds under the default and a control without the field, and serves unbounded, silently, under response_bound = FALSE", {

    p_raw <- predict(fitted_fixture, new_df, interval = FALSE)
    bound <- stats::median(p_raw$.pred)

    low <- fitted_fixture
    low$models$response_bound <- bound
    expect_true(low$models$control$response_bound)

    ## A control recorded before the field existed applies the bound
    old <- low
    old$models$control$response_bound <- NULL
    expect_identical(served_response_bound(old), bound)
    expect_warning(p_old <- predict(old, new_df, interval = FALSE), "winsorized",
                   class = "horizons_warning_applicability")
    expect_true(all(p_old$.pred <= bound))

    ## Off: the predictions as the members made them, and no warning. A fit
    ## made with it off stored its test and training readings uncounted
    off <- low
    off$models$control$response_bound <- FALSE
    off$models$metrics$n_bounded[off$models$metrics$set != "cv"] <- NA_integer_
    expect_null(served_response_bound(off))
    expect_no_warning(p_off <- predict(off, new_df, interval = FALSE), class = "horizons_warning_applicability")
    expect_identical(p_off$.pred, p_raw$.pred)

  })

  ## A fit without a response_bound was written by an earlier version; the
  ## door validator refuses it (#234), so there is no backward-compatible
  ## path to test.

  it("raises one warning for every configuration it winsorized, naming each sample once", {

    p_raw <- predict(fitted_fixture, new_df, interval = FALSE)
    bound <- stats::median(p_raw$.pred)

    two <- add_member_copy(fitted_fixture)
    two$models$response_bound <- bound

    warns <- collect_warnings(predict(two, new_df, config = "all", interval = FALSE),
                              "winsorized")$warnings

    expect_length(warns, 1L)
    clipped <- new_df$sample_id[p_raw$.pred > bound]
    ## n counts the samples, as every log row's n counts its ids; the
    ## predictions per configuration are in the message
    expect_setequal(warns[[1]]$log$ids[[1]], clipped)
    expect_identical(warns[[1]]$log$n, length(clipped))
    for (id in names(two$models$workflows)) {
      expect_match(conditionMessage(warns[[1]]), sprintf('"%s" %d', id, length(clipped)),
                   fixed = TRUE)
    }

  })

  it("names only the predictions it serves: a sample abstained on is not reported as winsorized", {

    ## Half the batch far out of domain, and a bound under every prediction,
    ## so every row is over it
    ood_df  <- new_df
    wn      <- grep("^wn_", names(ood_df))
    shifted <- 1:4
    ood_df[shifted, wn] <- ood_df[shifted, wn] + 10

    p_raw <- predict(fitted_fixture, ood_df, interval = FALSE)
    low   <- fitted_fixture
    low$models$response_bound <- min(p_raw$.pred) / 2

    w <- collect_warnings(p <- predict(low, ood_df, interval = FALSE, abstain_ood = TRUE),
                          "winsorized")$warnings

    abstained <- is.na(p$.pred)
    expect_true(any(abstained) && any(!abstained))

    expect_length(w, 1L)
    expect_setequal(w[[1]]$log$ids[[1]], ood_df$sample_id[!abstained])

  })

  it("does not clamp interval bounds (only the point prediction)", {

    ## .pred_upper deliberately stays unclamped: truncating the interval
    ## would overstate confidence exactly where the model is least
    ## trustworthy. Inject a bound just below the max point prediction and
    ## confirm intervals still extend past it.
    p_raw <- predict(fitted_fixture, new_df)
    bound <- max(p_raw$.pred) * 0.99

    clamped_fixture <- fitted_fixture
    clamped_fixture$models$response_bound <- bound

    p <- suppressWarnings(predict(clamped_fixture, new_df))

    clamped <- p_raw$.pred > bound
    expect_true(any(clamped))

    expect_true(all(p$.pred <= bound))
    expect_true(any(p$.pred_upper > bound))

    ## The intervals are built around the unclamped point, so the clamp
    ## leaves both bounds exactly where they were on the rows it touched.
    expect_equal(p$.pred_upper[clamped], p_raw$.pred_upper[clamped])
    expect_equal(p$.pred_lower[clamped], p_raw$.pred_lower[clamped])

  })

})


## ---------------------------------------------------------------------------
## Applicability domain columns
## ---------------------------------------------------------------------------

describe("predict.horizons_fit() - applicability domain", {

  ## fitted_fixture is fit with compute_ad = TRUE by default (n = 300 → the
  ## calibration split clears N_CALIB_MIN), so it carries an AD bundle.
  new_df <- make_new_spectra(n = 12)

  it("emits .ad_distance and .ad_flag when the object has an AD bundle", {

    expect_true(has_ad(fitted_fixture))

    p <- predict(fitted_fixture, new_df, interval = FALSE)

    expect_true(all(c(".ad_distance", ".ad_flag") %in% names(p)))
    expect_type(p$.ad_distance, "double")
    expect_true(all(p$.ad_distance >= 0))
    expect_s3_class(p$.ad_flag, "factor")
    expect_true(all(levels(p$.ad_flag) == c("Q1", "Q2", "Q3", "Q4", "OOD")))

  })

  it("flags far-shifted spectra as OOD, and by default still predicts them", {

    expect_true(has_ad(fitted_fixture))

    ood_df <- new_df
    wn     <- grep("^wn_", names(ood_df))
    ood_df[, wn] <- ood_df[, wn] + 10        # shift far off the training axis

    p <- predict(fitted_fixture, ood_df, interval = FALSE)
    expect_true(mean(p$.ad_flag == "OOD") > 0.5)

    ## abstain_ood = FALSE is the default, so the OOD rows keep their predictions
    expect_true(all(!is.na(p$.pred)))

  })

  it("abstain_ood = TRUE NAs only the OOD rows' predictions and preserves .ad_distance", {

    expect_true(has_ad(fitted_fixture))

    ## Half the batch shifted far off the training axis, half left in domain
    ood_df  <- new_df
    wn      <- grep("^wn_", names(ood_df))
    shifted <- 1:6
    ood_df[shifted, wn] <- ood_df[shifted, wn] + 10

    p <- predict(fitted_fixture, ood_df, interval = FALSE, abstain_ood = TRUE)

    ood <- p$.ad_flag == "OOD"
    expect_true(any(ood))
    expect_true(any(!ood))

    expect_true(all(is.na(p$.pred[ood])))          # abstained
    expect_true(all(!is.na(p$.ad_distance)))       # distance always preserved

    ## The in-domain rows keep the predictions they get without abstention
    kept <- predict(fitted_fixture, ood_df, interval = FALSE)
    expect_equal(p$.pred[!ood], kept$.pred[!ood])

    ## With intervals, an abstained row loses its bounds and width too
    with_pi <- predict(fitted_fixture, ood_df, abstain_ood = TRUE)
    pi_cols <- c(".pred", ".pred_lower", ".pred_upper", ".interval_width")

    expect_identical(with_pi$.ad_flag, p$.ad_flag)
    expect_true(all(is.na(as.matrix(with_pi[ood, pi_cols]))))
    expect_false(anyNA(as.matrix(with_pi[!ood, pi_cols])))

  })

  it("one malformed spectrum costs that row, not the whole batch's AD or abstention", {

    expect_true(has_ad(fitted_fixture))

    ## Four out-of-domain spectra plus one that bakes to NA. Before #145's
    ## predict side, the single NA row made the AD return NULL for the batch,
    ## which silently removed the AD columns AND the abstention the caller
    ## asked for. Now the row is returned NA, flagged, and the rest are scored.
    bad_df    <- make_new_spectra(n = 5)
    wn        <- grep("^wn_", names(bad_df))
    bad_df[, wn]    <- bad_df[, wn] + 10        # far out of domain
    bad_df[3, wn]   <- NA_real_                 # malformed spectrum

    flagged <- collect_warnings(
      p <- predict(fitted_fixture, bad_df, interval = FALSE, abstain_ood = TRUE),
      "could not be predicted"
    )$warnings

    expect_true(all(c(".ad_distance", ".ad_flag") %in% names(p)))
    expect_equal(sum(!is.na(p$.ad_distance)), 4L)
    expect_true(is.na(p$.ad_distance[3]) && is.na(p$.pred[3]))

    ## Abstention still applies to the four scored rows.
    expect_true(all(p$.ad_flag[-3] == "OOD"))
    expect_true(all(is.na(p$.pred[-3])))

    expect_length(flagged, 1L)
    expect_s3_class(flagged[[1]], "horizons_warning_flagged")
    expect_identical(flagged[[1]]$log$ids[[1]], bad_df$sample_id[3])

  })

  it("flags every row when the stored thresholds tie, and abstains on exactly the rows past the cutoff (#240)", {

    expect_true(has_ad(fitted_fixture))

    ## Duplicate calibration spectra tie the quartiles. The bundle still
    ## passes the door, whose thresholds need only be non-decreasing.
    tied   <- fitted_fixture
    cid    <- names(tied$models$ad)[1]
    thr    <- tied$models$ad[[cid]]$ad_thresholds
    thr[2] <- thr[1]
    tied$models$ad[[cid]]$ad_thresholds <- thr

    ## Half the batch shifted far off the training axis, so both sides of the
    ## cutoff are present
    ood_df <- new_df
    wn     <- grep("^wn_", names(ood_df))
    ood_df[1:6, wn] <- ood_df[1:6, wn] + 10

    expect_no_warning(p <- predict(tied, ood_df, interval = FALSE))

    expect_false(anyNA(p$.ad_flag))
    expect_false(any(p$.ad_flag == "Q2"))

    ood <- p$.ad_flag == "OOD"
    expect_true(any(ood) && any(!ood))
    expect_identical(ood, p$.ad_distance > thr[4])

    abstained <- predict(tied, ood_df, interval = FALSE, abstain_ood = TRUE)
    expect_identical(is.na(abstained$.pred), ood)

  })

  it("refuses abstain_ood at its door when a configuration predicted has no AD", {

    no_ad <- fitted_fixture
    no_ad$models["ad"] <- list(NULL)

    err <- expect_error(predict(no_ad, new_df, interval = FALSE, abstain_ood = TRUE),
                        class = "horizons_error_input")
    expect_match(conditionMessage(err), "needs an applicability domain for every configuration",
                 fixed = TRUE)
    expect_match(conditionMessage(err), "cfg_001", fixed = TRUE)

  })

  it("refuses abstention under config = 'all' when any configuration has no AD, naming it and the ones that do", {

    two <- add_member_copy(fitted_fixture)
    two$models$ad[["cfg_002"]] <- NULL

    expect_true(has_ad(two))
    expect_null(two$models$ad[["cfg_002"]])

    expect_error(predict(two, new_df, config = "all", interval = FALSE, abstain_ood = TRUE),
                 "cfg_002", class = "horizons_error_input")
    expect_snapshot(predict(two, new_df, config = "all", interval = FALSE, abstain_ood = TRUE),
                    error = TRUE)

    ## The configuration with an AD bundle abstains on its own
    p <- predict(two, new_df, config = "cfg_001", interval = FALSE, abstain_ood = TRUE)
    expect_true(all(c(".ad_distance", ".ad_flag") %in% names(p)))

  })

  it("is silent about abstention and about AD when the object has no AD bundle and abstain_ood is not requested", {

    no_ad <- fitted_fixture
    no_ad$models["ad"] <- list(NULL)

    expect_no_warning(predict(no_ad, new_df, interval = FALSE))

  })

  it("refuses at its door an AD bundle whose centroid no longer matches its covariance (#234)", {

    expect_true(has_ad(fitted_fixture))

    ## A bundle edited out of shape: predict() used to fail inside
    ## predict_ad() and drop the AD columns with a warning; the door now
    ## refuses the object, naming the bundle.
    broken <- fitted_fixture
    cid    <- names(broken$models$ad)[1]
    broken$models$ad[[cid]]$centroid <- broken$models$ad[[cid]]$centroid[-1]

    err <- expect_error(predict(broken, new_df, config = cid, interval = FALSE),
                        class = "horizons_error_validation")

    expect_true(any(grepl(cid, err$findings, fixed = TRUE) &
                    grepl("(the full form) does not carry", err$findings, fixed = TRUE)))

  })

})


## ---------------------------------------------------------------------------
## Conformal coverage on a selected training set (2026-09-21)
## ---------------------------------------------------------------------------
## select_training() picks calibration rows for proximity to the targets, so
## they are not exchangeable with arbitrary new_data and the conformal
## guarantee does not transfer. predict() says so; nothing else changes.

describe("predict.horizons_fit() - selected training set", {

  new_df <- make_new_spectra()

  ## Same fitted object, with fit()'s selection flag flipped on. fitted_fixture
  ## was built with compute_uq = TRUE, which the warning also depends on.
  selected_fixture <- fitted_fixture
  selected_fixture$models$selection_present <- TRUE

  ## The same object with no UQ bundle: intervals are not returned at all, so
  ## there is no coverage claim to qualify.
  selected_no_uq <- selected_fixture
  selected_no_uq$models["uq"] <- list(NULL)

  it("the fixture carries UQ, so the gate is exercised", {

    expect_true(has_uq(selected_fixture))
    expect_false(has_uq(selected_no_uq))

  })

  it("warns once, with its class, when intervals are requested on a selected fit", {

    warns <- testthat::capture_warnings(
      p <- predict(selected_fixture, new_df, interval = TRUE)
    )

    hits <- grepl("Conformal coverage is not guaranteed", warns)

    expect_equal(sum(hits), 1L)
    expect_true(any(grepl("target_distances", warns)))
    expect_equal(nrow(p), nrow(new_df))

    expect_warning(
      predict(selected_fixture, new_df, interval = TRUE),
      class = "horizons_warning_quality"
    )

  })

  it("warns once per call, not once per config", {

    two <- add_member_copy(selected_fixture)

    warns <- testthat::capture_warnings(
      p <- predict(two, new_df, config = "all", interval = TRUE)
    )

    expect_equal(sum(grepl("Conformal coverage is not guaranteed", warns)), 1L)
    expect_equal(nrow(p), nrow(new_df) * 2L)

  })

  it("is silent when intervals are not requested", {

    warns <- testthat::capture_warnings(
      predict(selected_fixture, new_df, interval = FALSE)
    )

    expect_false(any(grepl("Conformal coverage", warns)))

  })

  it("is silent on a selected fit with no UQ, where no intervals are returned", {

    warns <- testthat::capture_warnings(
      p <- predict(selected_no_uq, new_df)
    )

    expect_length(warns, 0L)
    expect_false(".pred_lower" %in% names(p))

    ## Asked for explicitly, the bounds are NA, and the coverage is not
    ## qualified
    warns <- testthat::capture_warnings(predict(selected_no_uq, new_df, interval = TRUE))
    expect_false(any(grepl("Conformal coverage", warns)))

  })

  it("is silent when the configuration predicted has no bundle, though another has one (#145)", {

    ## The gate reads the intervals returned, not whether any configuration
    ## of the object has a bundle
    two <- add_member_copy(selected_fixture)
    two$models$uq[["cfg_001"]] <- NULL

    expect_true(has_uq(two))

    warns <- testthat::capture_warnings(
      p <- predict(two, new_df, config = "cfg_001", interval = TRUE)
    )

    expect_false(any(grepl("Conformal coverage", warns)))
    expect_true(all(is.na(p$.pred_lower)))

  })

  it("is silent when the intervals could not be computed", {

    broken <- selected_fixture
    broken$models$uq[["cfg_001"]]$quantile_model <- structure(list(), class = "not_a_real_model")

    warns <- testthat::capture_warnings(predict(broken, new_df, interval = TRUE))

    expect_false(any(grepl("Conformal coverage", warns)))

  })

  it("is silent when the fit carried no selection", {

    warns <- testthat::capture_warnings(
      predict(fitted_fixture, new_df, interval = TRUE)
    )

    expect_false(any(grepl("Conformal coverage", warns)))

  })

})


## ---------------------------------------------------------------------------
## ensure_predict_namespaces() — per-model coverage and scoping (#65)
## ---------------------------------------------------------------------------
## Every model horizons supports maps to at least one predict-time namespace
## (its `packages` in MODEL_SPECS, R/constants.R). Some of those packages are
## Suggests, so whether they are installed varies by machine. The tests below
## read what ensure_predict_namespaces() asks the missing-package gate for,
## which does not vary; the gate's own tests (test-utils-models.R) and the
## scoping test cover the abort that names a missing package.

make_ns_probe_fit <- function(model, config_id = "cfg1", with_uq = FALSE,
                              extra_configs = NULL) {

  configs <- tibble::tibble(config_id = config_id, model = model)

  if (!is.null(extra_configs)) {

    configs <- dplyr::bind_rows(configs, extra_configs)

  }

  obj <- list(
    models = list(
      workflows = stats::setNames(as.list(rep(TRUE, nrow(configs))),
                                  configs$config_id),
      uq        = if (with_uq) {
        stats::setNames(list(list(quantile_model = TRUE)), config_id)
      } else {
        NULL
      }
    ),
    config = list(configs = configs)
  )

  class(obj) <- "horizons_fit"
  obj

}

## The packages ensure_predict_namespaces() hands the missing-package gate,
## which loads each one or aborts naming those missing (its tests in
## test-utils-models.R, and the scoping test below). The gate is replaced, so
## this reads the same whatever is installed.
requested_packages <- function(obj, config_ids) {

  needed <- NULL

  testthat::with_mocked_bindings(
    ensure_predict_namespaces(obj, config_ids = config_ids),
    check_packages = function(needed_pkgs, ...) needed <<- needed_pkgs
  )

  needed

}

describe("ensure_predict_namespaces() - per-model coverage", {

  for (m in VALID_MODELS) {

    pkgs <- MODEL_SPECS[[m]]$packages

    it(paste0("model '", m, "' requires its engine package(s)"), {

      expect_true(all(pkgs %in% names(requested_packages(make_ns_probe_fit(m), "cfg1"))))

    })

  }

  it("also requires ranger, for prediction intervals, when the object carries a per-config UQ bundle", {

    needed <- requested_packages(make_ns_probe_fit("elastic_net", with_uq = TRUE), "cfg1")

    expect_identical(needed$ranger, "prediction intervals")

    ## Without a bundle, nothing the configuration predicts needs ranger
    expect_null(requested_packages(make_ns_probe_fit("elastic_net"), "cfg1")$ranger)

  })

  it("always requires workflows, parsnip and recipes, to dispatch on a stored workflow", {

    needed <- requested_packages(make_ns_probe_fit("plsr"), "cfg1")

    expect_identical(needed$workflows, "predicting from a stored workflow")
    expect_identical(needed$parsnip,   "predicting from a stored workflow")
    expect_identical(needed$recipes,   "predicting from a stored workflow")

  })

  it("does not ask for a selection step's packages, which a trained step's bake does not call", {

    obj <- make_ns_probe_fit("plsr")
    obj$config$configs$feature_selection <- "boruta"

    needed <- requested_packages(obj, "cfg1")

    expect_true("pls" %in% names(needed))
    expect_false("Boruta" %in% names(needed))

  })

  it("does not require ranger for a horizons_ensemble's own predict path", {

    ## An ensemble inherits $models$uq from the underlying fit but never
    ## consults it at predict time (ensemble intervals are CV+ fold refits,
    ## not a quantile forest; see the roxygen on ensure_predict_namespaces()).
    ## glmnet is a hard Import, so this must succeed regardless of whether
    ## ranger happens to be installed.
    obj <- make_ns_probe_fit("elastic_net", with_uq = TRUE)

    ## As a plain fit, the same bundle asks for ranger
    expect_identical(requested_packages(obj, "cfg1")$ranger, "prediction intervals")

    obj$ensemble <- list(weights = tibble::tibble(member = "cfg1"))
    class(obj) <- c("horizons_ensemble", "horizons_fit")

    expect_false("ranger" %in% names(requested_packages(obj, "cfg1")))
    expect_no_error(ensure_predict_namespaces(obj, config_ids = "cfg1"))

  })

  it("scopes the engine check to the configs actually being predicted", {

    ## A fit that stores both an rf config (being predicted) and a mars
    ## config (not) must not require mars's engine just because the object
    ## also holds a mars config somewhere — predict(fit, config = "cfg_rf")
    ## must not need it installed to predict the rf one. mars is mapped to a
    ## package that is never installed, so the check below sees a missing
    ## package wherever it runs, whether or not earth is installed.
    local_model_specs(list(mars = list(packages = "horizonsFakePkgXYZ123")))

    obj <- make_ns_probe_fit(
      "rf", config_id = "cfg_rf",
      extra_configs = tibble::tibble(config_id = "cfg_mars", model = "mars")
    )

    ## ranger is a hard Import, so scoping to cfg_rf alone must succeed
    ## regardless of what else the object stores.
    expect_no_error(ensure_predict_namespaces(obj, config_ids = "cfg_rf"))

    ## An unscoped check (every stored config, the pre-fix behavior) aborts
    ## naming mars's package even though only cfg_rf was ever requested.
    expect_error(
      ensure_predict_namespaces(obj, config_ids = c("cfg_rf", "cfg_mars")),
      "horizonsFakePkgXYZ123",
      class = "horizons_error_missing_package"
    )

  })

})


## ---------------------------------------------------------------------------
## The intervals and the AD are units of their own (#65, #145)
## ---------------------------------------------------------------------------
## Before #65, any failure in the bake-then-quantile-predict step (e.g. a
## missing ranger namespace on the quantile forest) degraded to NULL with no
## message. Now each failure is the intervals unit's, recorded with its step:
## the configuration keeps its predictions, its interval columns are NA, and
## it is named in one skipped warning.

describe("predict_intervals() - a failure is the intervals unit's", {

  new_df <- make_new_spectra()
  point_pred <- rep(5, nrow(new_df))

  cfg_id   <- names(fitted_fixture$models$workflows)[1]
  uq       <- fitted_fixture$models$uq[[cfg_id]]
  features <- as.data.frame(bake_predictors(fitted_fixture$models$workflows[[cfg_id]], new_df))

  failed_step <- function(out) out$records$step[out$records$type == "failure"]

  it("the fixture carries a UQ bundle, so the gate is exercised", {

    expect_false(is.null(uq))

  })

  it("fails at its quantiles step when the quantile model cannot predict", {

    broken_uq <- uq
    broken_uq$quantile_model <- structure(list(), class = "not_a_real_model")

    out <- run_unit(predict_intervals(broken_uq, point_pred, features), "intervals", cfg_id)

    expect_true(out$failed)
    expect_identical(failed_step(out), "uq_quantiles")

  })

  it("end to end: predict(interval = TRUE) keeps the predictions, leaves the bounds NA, and says so once", {

    broken_fixture <- fitted_fixture
    broken_fixture$models$uq[[cfg_id]]$quantile_model <-
      structure(list(), class = "not_a_real_model")

    p <- NULL

    w <- expect_warning(
      p <- predict(broken_fixture, new_df, interval = TRUE),
      class = "horizons_warning_skipped"
    )

    expect_match(conditionMessage(w),
                 "Prediction intervals (UQ) were not computed: Interval quantiles failed:",
                 fixed = TRUE)
    expect_identical(w$log$ids[[1]], cfg_id)

    expect_true(all(is.finite(p$.pred)))
    expect_true(all(c(".pred_lower", ".pred_upper", ".interval_width") %in% names(p)))
    expect_true(all(is.na(p$.pred_lower) & is.na(p$.pred_upper)))

  })

})


## ---------------------------------------------------------------------------
## Each configuration's predictions are one unit
## ---------------------------------------------------------------------------
## A configuration that cannot predict comes back as NA rows with one
## partial_failure warning; when nothing can be predicted, predict() aborts
## with the failures in results. A tripwire still stops the call.

describe("predict.horizons_fit() - each configuration is one unit", {

  new_df <- make_new_spectra()

  broken_member <- function(fit, ids) {
    for (id in ids) fit$models$workflows[[id]] <- "not a workflow"
    fit
  }

  it("returns NA rows for a configuration that cannot predict, and names it once", {

    two <- broken_member(add_member_copy(fitted_fixture), "cfg_002")

    w <- expect_warning(p <- predict(two, new_df, config = "all"),
                        class = "horizons_warning_partial_failure")

    expect_identical(w$log$ids[[1]], "cfg_002")
    expect_match(conditionMessage(w), "New-data bake failed:", fixed = TRUE)

    expect_equal(nrow(p), 2L * nrow(new_df))

    failed <- p[p$config_id == "cfg_002", ]
    kept   <- p[p$config_id == "cfg_001", ]

    expect_true(all(is.na(as.matrix(failed[, c(".pred", ".pred_lower", ".pred_upper", ".ad_distance")]))))
    expect_true(all(is.na(failed$.ad_flag)))
    expect_true(all(is.finite(kept$.pred)))

    ## The same predictions whether or not the warning is heard
    expect_identical(suppressWarnings(predict(two, new_df, config = "all")), p)

  })

  it("aborts with the failure in results when the configuration asked for cannot predict", {

    ## Its predictions cannot be back-transformed: the step is named
    err <- testthat::with_mocked_bindings(
      expect_error(predict(fitted_fixture, new_df, interval = FALSE),
                   class = "horizons_error_prediction_failed"),
      back_transform_predictions = function(...) stop("the inverse broke")
    )

    expect_identical(err$results$step, "back_transform")
    expect_match(err$results$error_message, "^Back-transformation failed: the inverse broke")

    ## Its engine cannot predict
    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      stop("the engine broke")
    })

    err <- expect_error(predict(fitted_fixture, new_df), class = "horizons_error_prediction_failed")

    expect_s3_class(err, "horizons_error_run")
    expect_identical(err$results$config_id, "cfg_001")
    expect_identical(err$results$step, "predict")
    expect_match(err$results$error_message, "^Prediction failed: the engine broke")
    expect_snapshot(predict(fitted_fixture, new_df), error = TRUE)

  })

  it("aborts with every failure when every configuration fails", {

    broken <- broken_member(add_member_copy(fitted_fixture), c("cfg_001", "cfg_002"))

    err <- expect_error(predict(broken, new_df, config = "all"),
                        class = "horizons_error_prediction_failed")

    expect_setequal(err$results$config_id, c("cfg_001", "cfg_002"))

  })

  it("lets the applicability domain's column-name tripwire stop the call", {

    ## Same length, reordered names: distances would bind to the wrong
    ## features, so this is a bug, not a run failure
    reordered <- fitted_fixture
    cid       <- names(reordered$models$ad)[1]
    names(reordered$models$ad[[cid]]$centroid) <- rev(names(reordered$models$ad[[cid]]$centroid))

    expect_error(predict(reordered, new_df, config = cid, interval = FALSE),
                 "Feature column names must match", class = "horizons_error_internal")

  })

  it("keeps the predictions when the applicability domain cannot be computed, and names it", {

    local_mocked_bindings(calculate_ad_distance = function(...) stop("covariance is singular"))

    w <- expect_warning(p <- predict(fitted_fixture, new_df, interval = FALSE),
                        class = "horizons_warning_skipped")

    expect_match(conditionMessage(w),
                 "The applicability domain (AD) was not computed: Applicability-domain distance failed: covariance is singular",
                 fixed = TRUE)
    expect_true(all(is.finite(p$.pred)))
    expect_true(all(c(".ad_distance", ".ad_flag") %in% names(p)))
    expect_true(all(is.na(p$.ad_distance) & is.na(p$.ad_flag)))

  })

  it("raises a warning the applicability domain raised, as the configuration's, and keeps its distances", {

    real_ad <- predict_ad
    local_mocked_bindings(predict_ad = function(...) {
      warning("the domain is thin")
      real_ad(...)
    })

    got <- collect_warnings(predict(fitted_fixture, new_df, interval = FALSE))
    p   <- got$value

    expect_true(all(is.finite(p$.ad_distance)))
    expect_true(any(grepl("the domain is thin", vapply(got$warnings, conditionMessage, character(1)),
                          fixed = TRUE)))

  })

  it("abstains on every row of a configuration whose applicability domain cannot be computed", {

    local_mocked_bindings(calculate_ad_distance = function(...) stop("covariance is singular"))

    w <- expect_warning(p <- predict(fitted_fixture, new_df, abstain_ood = TRUE),
                        class = "horizons_warning_skipped")

    expect_match(conditionMessage(w), "the predictions are `NA` under `abstain_ood = TRUE`",
                 fixed = TRUE)
    expect_true(all(is.na(as.matrix(p[, c(".pred", ".pred_lower", ".pred_upper", ".interval_width")]))))

  })

  it("raises a horizons warning a configuration raised while predicting, once, naming it", {

    real <- utils::getS3method("predict", "workflow")

    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      warn_in_unit("substitution", "A member substituted something.")
      real(object, new_data, ...)
    })

    w <- collect_warnings(predict(add_member_copy(fitted_fixture), new_df, config = "all",
                                  interval = FALSE),
                          "A member substituted something")$warnings

    expect_length(w, 1L)
    expect_s3_class(w[[1]], "horizons_warning_substitution")
    expect_setequal(w[[1]]$log$ids[[1]], c("cfg_001", "cfg_002"))

  })

  it("raises another package's warning from a configuration once, as quality, naming it", {

    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      warning("the engine says hello", call. = FALSE)
      tibble::tibble(.pred = rep(5, nrow(new_data)))
    })

    w <- collect_warnings(predict(add_member_copy(fitted_fixture), new_df, config = "all",
                                  interval = FALSE),
                          "the engine says hello")$warnings

    expect_length(w, 1L)
    expect_s3_class(w[[1]], "horizons_warning_quality")
    expect_setequal(w[[1]]$log$ids[[1]], c("cfg_001", "cfg_002"))

  })

})


## ---------------------------------------------------------------------------
## Row alignment before positional binds (#140)
## ---------------------------------------------------------------------------
## predict_one_config() attaches .pred, the interval columns and the AD columns
## to new_data's sample_id by position, and abstain_ood blanks rows by the same
## alignment. A step upstream that dropped a row has to stop predict(), not
## shift every later value onto another sample. bind_cols() and tibble() already
## refused most size mismatches with an unrelated error, but recycled a single
## row across the batch, and the interval arithmetic recycled any vector whose
## length divides the batch.

describe("predict() - row alignment before positional binds", {

  new_df <- make_new_spectra()
  n_new  <- nrow(new_df)
  cfg_id <- names(fitted_fixture$models$workflows)[1]

  it("aborts when the point predictions are a row short", {

    ## A recipe step that filtered rows at bake would do this.
    local_mocked_s3_method("predict", "workflow", function(object, new_data, ...) {
      tibble::tibble(.pred = rep(5, nrow(new_data) - 1L))
    })

    expect_error(predict(fitted_fixture, new_df, interval = FALSE),
                 "Point predictions for config", class = "horizons_error_internal")

  })

  it("aborts when the interval columns are a row short", {

    local_mocked_bindings(predict_intervals = function(...) {
      tibble::tibble(.pred_lower = rep(1, n_new - 1L), .pred_upper = rep(9, n_new - 1L),
                     .interval_width = rep(8, n_new - 1L))
    })

    expect_error(predict(fitted_fixture, new_df, interval = TRUE),
                 "Interval columns for config", class = "horizons_error_internal")

  })

  it("aborts when a single AD row would be recycled across the batch and abstained on", {

    expect_true(has_ad(fitted_fixture))

    ## One OOD row recycled by bind_cols() used to blank every prediction.
    local_mocked_bindings(predict_ad = function(...) {
      tibble::tibble(.ad_distance = 99,
                     .ad_flag     = factor("OOD", levels = c("Q1", "Q2", "Q3", "Q4", "OOD")))
    })

    expect_error(predict(fitted_fixture, new_df, interval = FALSE, abstain_ood = TRUE),
                 "Applicability-domain columns for config",
                 class = "horizons_error_internal")

  })

  it("is silent when every bind lines up", {

    expect_no_error(p <- predict(fitted_fixture, new_df, interval = TRUE))
    expect_identical(p$sample_id, new_df$sample_id)

  })

})

describe("predict_intervals() - row alignment before the bounds are assembled", {

  new_df   <- make_new_spectra()
  cfg_id   <- names(fitted_fixture$models$workflows)[1]
  uq       <- fitted_fixture$models$uq[[cfg_id]]
  features <- as.data.frame(bake_predictors(fitted_fixture$models$workflows[[cfg_id]], new_df))

  it("aborts when point_pred does not have one value per baked row", {

    ## Half the rows: point_pred + q_low recycled this without an error.
    expect_error(predict_intervals(uq, rep(5, nrow(new_df) / 2), features, config_id = cfg_id),
                 "Point predictions for config", class = "horizons_error_internal")

    ## And a bake that dropped rows meets the same check
    expect_error(predict_intervals(uq, rep(5, nrow(new_df)), features[seq_len(nrow(new_df) / 2), ]),
                 "Point predictions", class = "horizons_error_internal")

  })

  it("is silent on the ordinary path", {

    expect_no_error(out <- predict_intervals(uq, rep(5, nrow(new_df)), features))
    expect_identical(nrow(out), nrow(new_df))

  })

})


## ---------------------------------------------------------------------------
## Fresh-process round trip (#65)
## ---------------------------------------------------------------------------
## The bug: predict() on a deserialized horizons_fit fails unless workflows
## (and, when a config's model needs one, its engine package) is already
## loaded — a plain `library(horizons)` on an installed build does not load
## them (see the roxygen on ensure_predict_namespaces(), R/pipeline-predict.R;
## verified directly with `Rscript --vanilla` against a from-scratch
## `R CMD INSTALL` with the fix reverted: predict() failed with exactly the
## issue's "no applicable method for 'predict'" error, and succeeded with the
## fix restored). Reproduced here the way a deployed model actually gets
## used: saveRDS() a fit, predict from it in a genuinely fresh process via
## callr, with no namespace preloaded.
##
## The fixture is elastic_net (glmnet — a hard Import, always available),
## not rf: parsnip's own predict.model_fit() dispatch loads an rf's ranger
## engine as a side effect of the point prediction alone (MODEL_PREDICT_
## PACKAGES's rationale, R/constants.R), which would make the interval
## columns come back even if ensure_predict_namespaces()'s ranger-for-UQ
## branch were broken or missing — the point-prediction step would have
## already loaded ranger first, for an unrelated reason, and silently
## covered for it. elastic_net's own predict path never touches ranger, so
## this fixture genuinely exercises that branch: with the fix reverted,
## point predictions alone would still succeed (glmnet needs no extra
## namespace), and only the interval half would fail.
##
## Only meaningful against an installed build — pkgload::load_all() (the
## natural way to run the CURRENT dev tree in a callr child) turns out to
## eagerly load workflows/ranger/tune/xgboost/butcher as part of simulating
## the installed package, even with the #65 fix reverted, so a load_all()
## child cannot independently re-trigger the missing-namespace defect
## (confirmed directly while writing this test, by trying exactly that).
## devtools::test() always load_all()s first, with no way to opt out — "run
## devtools::test() after devtools::install()" does NOT avoid this, since
## devtools::test() ignores what happens to be installed and load_all()s
## regardless. So rather than ship a branch that always passes without
## testing anything, this test skips under load_all() (skip_if_dev_package(),
## from helper-load-all.R, shared with test-evaluate-parallel.R) and runs
## only where the package is genuinely just installed and not load_all()'d:
## R CMD check, or testthat::test_local(load_package = "installed").

describe("predict.horizons_fit() - fresh-process round trip", {

  testthat::skip_if_not_installed("callr")
  testthat::skip_on_cran()
  skip_if_dev_package()

  elastic_net_fixture <- fit(make_predict_eval(model = "elastic_net"),
                             n_best = 1L, compute_uq = TRUE)

  fit_path <- tempfile(fileext = ".rds")
  saveRDS(elastic_net_fixture, fit_path)

  new_df <- make_new_spectra()

  run_in_fresh_process <- function(interval) {

    callr::r(
      func = function(fit_path, new_df, interval) {

        library(horizons)

        predict(readRDS(fit_path), new_df, interval = interval)

      },
      args = list(fit_path = fit_path, new_df = new_df, interval = interval)
    )

  }

  it("predicts point estimates with no namespace preloaded in the caller", {

    skip_unless_slow_tier()

    p <- run_in_fresh_process(interval = FALSE)

    expect_true(".pred" %in% names(p))
    expect_equal(nrow(p), nrow(new_df))
    expect_true(all(is.finite(p$.pred)))

  })

  it("predicts intervals with no namespace preloaded in the caller", {

    expect_true(has_uq(elastic_net_fixture))

    p <- run_in_fresh_process(interval = TRUE)

    expect_true(all(c(".pred_lower", ".pred_upper", ".interval_width") %in% names(p)))
    expect_true(all(p$.pred_lower <= p$.pred_upper))

  })

})


## =========================================================================
## Validating the fit loads no engine its members do not use
## =========================================================================
## The validators check the recorded tuning ranges' shape alone; typing them
## builds each model's engine, which evaluate() and fit() do at their doors
## after their package checks. So predicting from a fit whose grid
## configured cubist, with no cubist member, never loads Cubist (rules loads
## with horizons, whose parsnip engines it registers). A fresh process shows
## it, since this one has loaded Cubist already. Only an installed build, as
## the round trip above.

describe("predict.horizons_fit() - the engines a fresh process loads", {

  it("predicts from a fit whose grid configured cubist without loading Cubist, when no member is cubist", {

    testthat::skip_if_not_installed("callr")
    testthat::skip_on_cran()
    skip_if_dev_package()

    ## The stored fit: cubist, plsr and rf configured, three rf members
    fixture <- ens_fitted()
    expect_true("cubist" %in% fixture$config$configs$model)
    expect_false("cubist" %in% fixture$config$configs$model[
      fixture$config$configs$config_id %in% names(fixture$models$workflows)])

    got <- callr::r(
      func = function(fit_path, new_df) {
        library(horizons)
        attached <- loadedNamespaces()
        p        <- predict(readRDS(fit_path), new_df, interval = FALSE)
        list(n      = nrow(p),
             added  = intersect(setdiff(loadedNamespaces(), attached), c("rules", "Cubist")),
             cubist = "Cubist" %in% loadedNamespaces())
      },
      args = list(fit_path = normalizePath(testthat::test_path("fixtures", "ensemble_fit.rds")),
                  new_df   = ens_test_set())
    )

    expect_gt(got$n, 0L)
    expect_identical(got$added, character(0))
    expect_false(got$cubist)

  })

})
