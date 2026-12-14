## ---------------------------------------------------------------------------
## Tests: fit-warmstart.R
## ---------------------------------------------------------------------------
## TDD: These tests define the contract for build_warmstart_grid() and
## tune_warmstart_bayes() BEFORE implementation.

## Helper: create a param_set with known structure for testing
## Uses rf params (mtry, trees, min_n) which cover integer, log-scale, and
## standard integer cases.
make_warmstart_param_set <- function(n_predictors = 20) {

  spec <- parsnip::rand_forest(
    mtry  = hardhat::tune(),
    trees = hardhat::tune(),
    min_n = hardhat::tune()
  ) %>%
    parsnip::set_engine("ranger") %>%
    parsnip::set_mode("regression")

  wf <- workflows::workflow() %>%
    workflows::add_model(spec) %>%
    workflows::add_variables(
      outcomes   = "SOC",
      predictors = paste0("wn_", seq_len(n_predictors))
    )

  ps <- workflows::extract_parameter_set_dials(wf)

  ## Finalize mtry upper bound (needs actual predictor count)
  ps <- dials::finalize(ps, tibble::tibble(
    !!!stats::setNames(
      as.list(rep(0, n_predictors)),
      paste0("wn_", seq_len(n_predictors))
    )
  ))

  ps

}

## Helper: create a param_set for xgboost (has log-scale params)
make_xgb_param_set <- function(n_predictors = 20) {

  spec <- parsnip::boost_tree(
    mtry           = hardhat::tune(),
    trees          = hardhat::tune(),
    min_n          = hardhat::tune(),
    learn_rate     = hardhat::tune(),
    tree_depth     = hardhat::tune()
  ) %>%
    parsnip::set_engine("xgboost") %>%
    parsnip::set_mode("regression")

  wf <- workflows::workflow() %>%
    workflows::add_model(spec) %>%
    workflows::add_variables(
      outcomes   = "SOC",
      predictors = paste0("wn_", seq_len(n_predictors))
    )

  ps <- workflows::extract_parameter_set_dials(wf)

  dials::finalize(ps, tibble::tibble(
    !!!stats::setNames(
      as.list(rep(0, n_predictors)),
      paste0("wn_", seq_len(n_predictors))
    )
  ))

}

## Helper: create best_params tibble matching tune::select_best() output
make_best_params <- function(mtry = 10L, trees = 500L, min_n = 5L) {

  tibble::tibble(
    mtry  = as.integer(mtry),
    trees = as.integer(trees),
    min_n = as.integer(min_n)
  )

}

make_xgb_best_params <- function(mtry = 10L, trees = 200L, min_n = 5L,
                                  learn_rate = 0.01, tree_depth = 6L) {

  tibble::tibble(
    mtry       = as.integer(mtry),
    trees      = as.integer(trees),
    min_n      = as.integer(min_n),
    learn_rate = learn_rate,
    tree_depth = as.integer(tree_depth)
  )

}


## =========================================================================
## generate_candidates() — one parameter's candidates
## =========================================================================

describe("generate_candidates()", {

  ## The order is part of the result: expand.grid() lays the grid out in it,
  ## and a grid over max_points is sampled by row position.
  it("spreads around the best value in the parameter's own space, clamped, in order", {

    lr   <- dials::learn_rate()
    mtry <- dials::mtry(c(1L, 20L))
    prop <- dials::sample_prop()

    ## log10 space for a transformed parameter
    expect_equal(generate_candidates(0.01, lr), 10^(-2 + c(-0.5, -0.25, 0, 0.25, 0.5)))

    ## whole steps for an integer one, kept integer
    expect_identical(generate_candidates(10L, mtry), 8:12)
    expect_identical(generate_candidates(20L, mtry), 18:20)

    ## proportional steps for a continuous one, clamped and deduplicated
    expect_equal(generate_candidates(0.5, prop), 0.5 * c(0.8, 0.9, 1, 1.1, 1.2))
    expect_equal(generate_candidates(1, prop), c(0.8, 0.9, 1))
    expect_equal(generate_candidates(0.11, prop), c(0.1, 0.11, 0.121, 0.132))

  })

})


## =========================================================================
## build_warmstart_grid() — grid construction
## =========================================================================

describe("build_warmstart_grid() - basic contract", {

  param_set   <- make_warmstart_param_set()
  best_params <- make_best_params()

  grid <- build_warmstart_grid(best_params, param_set, max_points = 25)

  it("is a tibble with columns matching the param_set names", {

    expect_s3_class(grid, "tbl_df")
    expect_true(all(param_set$name %in% names(grid)))

  })

})


describe("build_warmstart_grid() - integer params", {

  param_set   <- make_warmstart_param_set()
  best_params <- make_best_params(mtry = 10L, trees = 500L, min_n = 5L)

  grid <- build_warmstart_grid(best_params, param_set, max_points = 25)

  it("produces integer values for mtry, trees and min_n", {

    expect_true(all(grid$mtry == as.integer(grid$mtry)))
    expect_true(all(grid$trees == as.integer(grid$trees)))
    expect_true(all(grid$min_n == as.integer(grid$min_n)))

  })

})


describe("build_warmstart_grid() - range clamping", {

  ## Best params on the range edges (mtry at its upper bound of 20, min_n at
  ## its lower bound of 2, trees at its lower bound of 1), so the +/- 2
  ## candidates around each fall outside the range unless they are clamped.
  param_set   <- make_warmstart_param_set()
  best_params <- make_best_params(mtry = 20L, trees = 1L, min_n = 2L)

  grid <- build_warmstart_grid(best_params, param_set, max_points = 50)

  param_range <- function(name) {
    param_set$object[[which(param_set$name == name)]]$range
  }

  it("keeps mtry, min_n and trees within their ranges from a best point on the bounds", {

    ## Extract the finalized mtry param from our param_set
    mtry_param <- param_set$object[[which(param_set$name == "mtry")]]
    expect_equal(best_params$mtry, mtry_param$range$upper)
    expect_true(all(grid$mtry >= mtry_param$range$lower))
    expect_true(all(grid$mtry <= mtry_param$range$upper))

    expect_equal(best_params$min_n, param_range("min_n")$lower)
    expect_true(all(grid$min_n >= 1))
    expect_true(all(grid$min_n >= param_range("min_n")$lower))

    expect_equal(best_params$trees, param_range("trees")$lower)
    expect_true(all(grid$trees >= 1))

  })

  it("clamps a best point outside the range into it, rather than adding it as found", {

    ## fit()'s range can be narrower than the one evaluate() chose from: a
    ## best mtry of 27 against fit()'s 1 to 20, and a learn_rate above its
    ## log10 range
    outside <- build_warmstart_grid(make_best_params(mtry = 27L), param_set, max_points = 50)

    expect_true(all(outside$mtry <= param_range("mtry")$upper))
    expect_true(any(outside$mtry == param_range("mtry")$upper))
    expect_type(outside$mtry, "integer")

    ## An integer parameter's clamped value is a whole number of integer type,
    ## whatever type the best point gave it; at max_points = 10 the grid
    ## overflows, so the best point's own row is bound to the sampled ones
    as_double <- build_warmstart_grid(tibble::tibble(mtry = 27, trees = 500, min_n = 5),
                                      param_set, max_points = 10)
    expect_type(as_double$mtry, "integer")

    xgb_set  <- make_xgb_param_set()
    lr_param <- xgb_set$object[[which(xgb_set$name == "learn_rate")]]
    lr_upper <- lr_param$trans$inverse(lr_param$range$upper)
    xgb_grid <- build_warmstart_grid(make_xgb_best_params(learn_rate = lr_upper * 10), xgb_set,
                                     max_points = 25)

    expect_true(all(xgb_grid$learn_rate <= lr_upper * (1 + 1e-8)))

  })

})


describe("build_warmstart_grid() - log-scale params (xgboost)", {

  param_set   <- make_xgb_param_set()
  best_params <- make_xgb_best_params()

  grid <- build_warmstart_grid(best_params, param_set, max_points = 25)

  it("produces strictly positive learn_rate values", {

    expect_true(all(grid$learn_rate > 0))

  })

  it("keeps learn_rate within dials range (original scale)", {

    ## learn_rate range is stored in log10 space; inverse to get original.
    ## Read from the param set, which carries the engine's tuning range and is
    ## the range the grid is clamped to.
    lr_param <- param_set$object[[which(param_set$name == "learn_rate")]]
    orig_lower <- lr_param$trans$inverse(lr_param$range$lower)
    orig_upper <- lr_param$trans$inverse(lr_param$range$upper)

    ## Best learn_rate at each bound in turn, so the candidates beyond it in
    ## log10 space fall outside the range unless they are clamped
    upper_params <- make_xgb_best_params(learn_rate = orig_upper)
    upper_grid <- build_warmstart_grid(upper_params, param_set, max_points = 25)

    expect_true(all(upper_grid$learn_rate >= orig_lower))
    expect_true(all(upper_grid$learn_rate <= orig_upper))

    lower_params <- make_xgb_best_params(learn_rate = orig_lower)
    lower_grid <- build_warmstart_grid(lower_params, param_set, max_points = 25)

    expect_true(all(lower_grid$learn_rate >= orig_lower))
    expect_true(all(lower_grid$learn_rate <= orig_upper))

  })

})


describe("build_warmstart_grid() - NULL/NA fallback", {

  param_set <- make_warmstart_param_set()

  it("returns a grid when best_params is NULL", {

    grid <- build_warmstart_grid(NULL, param_set, max_points = 25)
    expect_s3_class(grid, "tbl_df")
    expect_gte(nrow(grid), 1)
    expect_true(all(param_set$name %in% names(grid)))

  })

  it("returns a grid when best_params has NA values", {

    bad_params <- tibble::tibble(mtry = NA_integer_, trees = NA_integer_,
                                  min_n = NA_integer_)
    grid <- build_warmstart_grid(bad_params, param_set, max_points = 25)
    expect_s3_class(grid, "tbl_df")
    expect_gte(nrow(grid), 1)

  })

  it("starts from the space-filling grid when one value of best_params is missing (#229)", {

    ## A partly missing row errored in point_in_grid(), with and without
    ## overflow; it is not a warm start, so it goes where an all-missing row goes
    partial <- tibble::tibble(mtry = 10L, trees = NA_integer_, min_n = 5L)

    expect_false(usable_best_params(partial, param_set))

    for (n in c(25L, 200L)) {
      grid <- build_warmstart_grid(partial, param_set, max_points = n)
      expect_identical(grid, dials::grid_space_filling(param_set, size = n), info = n)
      expect_identical(nrow(grid), n, info = n)
    }

  })

  it("returns a grid when best_params has wrong columns", {

    wrong_params <- tibble::tibble(alpha = 0.5, lambda = 0.01)
    grid <- build_warmstart_grid(wrong_params, param_set, max_points = 25)
    expect_s3_class(grid, "tbl_df")
    expect_gte(nrow(grid), 1)

  })

})


describe("build_warmstart_grid() - the random stream (#51)", {

  it("samples an overflowing grid from the stream it is given, the best point first", {

    ## 125 combinations against max_points = 10, so the grid is sampled. The
    ## member builds it in its warmstart-grid stage (test-fit-single-config.R)
    param_set   <- make_warmstart_param_set()
    best_params <- make_best_params()

    grid  <- withr::with_seed(9, build_warmstart_grid(best_params, param_set, max_points = 10))
    again <- withr::with_seed(9, build_warmstart_grid(best_params, param_set, max_points = 10))
    other <- withr::with_seed(10, build_warmstart_grid(best_params, param_set, max_points = 10))

    expect_identical(nrow(grid), 10L)
    expect_identical(again, grid)
    expect_false(identical(other, grid))
    expect_identical(grid[1, names(other)], other[1, ])

  })

})


describe("build_warmstart_grid() - max_points truncation", {

  param_set   <- make_warmstart_param_set()
  best_params <- make_best_params()

  it("caps grid at max_points when expansion would exceed it", {

    ## 5 values per param × 3 params = 125 combos > max_points = 10
    grid <- build_warmstart_grid(best_params, param_set, max_points = 10)
    expect_lte(nrow(grid), 10)

  })

  it("samples the capped rows from across the whole grid, not its first rows", {

    ## The first nine combinations without the best point hold min_n at its
    ## lowest candidate and trees at its two lowest
    grid <- build_warmstart_grid(best_params, param_set, max_points = 10)

    expect_identical(nrow(grid), 10L)
    expect_identical(as.list(grid[1, names(best_params)]), as.list(best_params))

    for (p in names(best_params)) {
      expect_gt(length(unique(grid[[p]][-1])), 2, label = p)
    }

  })

  it("includes the best_params point in the grid", {

    grid <- build_warmstart_grid(best_params, param_set, max_points = 25)

    ## The exact best values should appear in the grid
    has_best <- any(
      grid$mtry == best_params$mtry &
      grid$trees == best_params$trees &
      grid$min_n == best_params$min_n
    )
    expect_true(has_best)

    ## A best value inside its range is kept exactly as given, not as its
    ## round trip through the log10 scale its candidates are spread on
    xgb_best <- make_xgb_best_params(learn_rate = 0.05)
    xgb_grid <- build_warmstart_grid(xgb_best, make_xgb_param_set(), max_points = 25)

    expect_identical(as.list(xgb_grid[1, names(xgb_best)]), as.list(xgb_best))

  })

  it("holds max_points rows, the best point once, when the sample would have drawn it (#228)", {

    ## The issue's case: 25 candidate combinations against 24 points, where
    ## the seeded sample of 23 drew the best point and the grid came out 23
    wf <- workflows::workflow(
      SOC ~ .,
      parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
        parsnip::set_engine("glmnet")
    )
    enet <- workflows::extract_parameter_set_dials(wf)
    best <- tibble::tibble(penalty = 0.01, mixture = 0.5)

    grid <- build_warmstart_grid(best, enet, max_points = 24L)

    expect_identical(nrow(grid), 24L)
    expect_identical(sum(point_matches(best, grid)), 1L)

  })

  it("holds max_points rows for every best point whose grid overflows (#228)", {

    ## About one best point in ten lost a row at configure()'s default
    ## grid_size of 10, the max_points fit()'s re-tune passes
    wf <- workflows::workflow(
      SOC ~ .,
      parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
        parsnip::set_engine("glmnet")
    )
    spaces <- list(rf = param_set, enet = workflows::extract_parameter_set_dials(wf))

    for (model in names(spaces)) {

      ps     <- spaces[[model]]
      points <- withr::with_seed(228, dials::grid_random(ps, size = 100))

      for (i in seq_len(nrow(points))) {

        best   <- points[i, ps$name]
        n_full <- prod(vapply(seq_len(nrow(ps)), function(j) {
          length(generate_candidates(best[[ps$name[j]]], ps$object[[j]]))
        }, integer(1)))

        if (n_full <= 10) next

        grid <- build_warmstart_grid(best, ps, max_points = 10L)

        expect_identical(nrow(grid), 10L, info = paste(model, i))
        expect_identical(sum(point_matches(best, grid)), 1L, info = paste(model, i))

      }

    }

  })

  it("holds max_points rows at a best penalty near 1e-9, whose log-scale neighbors are other points", {

    ## Matched at an absolute tolerance of 1.5e-8, every candidate penalty
    ## from 10^-9.5 to 10^-8.5 was taken for the best point, so five rows
    ## left the grid before sampling and it came out 21
    wf <- workflows::workflow(
      SOC ~ .,
      parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
        parsnip::set_engine("glmnet")
    )
    enet <- workflows::extract_parameter_set_dials(wf)
    best <- tibble::tibble(penalty = 1e-9, mixture = 0.5)

    full <- tidyr::expand_grid(
      penalty = generate_candidates(1e-9, enet$object[[which(enet$name == "penalty")]]),
      mixture = generate_candidates(0.5, enet$object[[which(enet$name == "mixture")]])
    )

    expect_identical(sum(point_matches(best, full)), 1L)

    grid <- build_warmstart_grid(best, enet, max_points = 24L)

    expect_identical(nrow(grid), 24L)
    expect_identical(sum(point_matches(best, grid)), 1L)

  })

  it("matches a value that differs from the best point only in its last bits", {

    ## A transformed parameter's candidate at offset 0 is the best value's
    ## round trip through its scale
    best   <- tibble::tibble(penalty = 1e-9, mixture = 0.5, trees = 500L)
    nudged <- tibble::tibble(penalty = 1e-9 * (1 + 4 * .Machine$double.eps),
                             mixture = 0.5 * (1 - 4 * .Machine$double.eps),
                             trees   = 500L)

    expect_true(point_matches(best, nudged))
    expect_true(point_in_grid(best, nudged))

  })

  it("adds a best point its candidates miss, and still holds at most max_points", {

    ## fit() passes tune::select_best() output, which always lies on its own
    ## candidate lattice; a direct call to this exported function need not.
    ## mtry = 10.5 rounds to the candidates 8, 10 and 12, so the 75 combinations
    ## lack the best point. At max_points = 75 they are not sampled, and the
    ## best point bound to them makes 76 rows, one over.
    off_lattice <- make_best_params()
    off_lattice$mtry <- 10.5

    grid <- build_warmstart_grid(off_lattice, param_set, max_points = 75)

    expect_identical(nrow(grid), 75L)
    has_best <- grid$mtry == off_lattice$mtry &
      grid$trees == off_lattice$trees &
      grid$min_n == off_lattice$min_n
    expect_true(any(has_best))

  })

})


## =========================================================================
## tune_warmstart_bayes() — orchestration
## =========================================================================

## Helper: create minimal data + workflow for tune tests.
## Self-contained — does NOT depend on helpers from other test files.
make_tune_setup <- function(n = 40, n_wn = 10, seed = 42) {

  set.seed(seed)

  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  role_map <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  split <- suppressWarnings(rsample::initial_split(df, prop = 0.75, strata = "SOC"))
  train <- rsample::training(split)
  folds <- suppressWarnings(rsample::vfold_cv(train, v = 3, strata = "SOC"))

  config <- tibble::tibble(
    config_id         = "tune_test_001",
    model             = "rf",
    transformation    = "none",
    preprocessing     = "raw",
    feature_selection = "none"
  )

  recipe    <- build_recipe(config, train, role_map)
  spec      <- define_model_spec("rf")
  wf        <- workflows::workflow() %>%
    workflows::add_recipe(recipe) %>%
    workflows::add_model(spec)

  param_set <- workflows::extract_parameter_set_dials(wf)

  ## Finalize mtry from prepped data
  prepped   <- recipes::prep(recipe)
  baked     <- recipes::bake(prepped, new_data = NULL)
  pred_cols <- setdiff(names(baked), c("SOC", "sample_id"))
  param_set <- dials::finalize(param_set, baked[, pred_cols, drop = FALSE])

  list(
    folds      = folds,
    wf         = wf,
    param_set  = param_set,
    metric_set = yardstick::metric_set(yardstick::rmse, yardstick::rsq_trad)
  )

}


describe("tune_warmstart_bayes() - return contract", {

  ts <- make_tune_setup()

  best_params <- tibble::tibble(
    mtry  = 5L,
    trees = 100L,
    min_n = 5L
  )

  it("is a list with tune_results, a single-row best_params tibble, the grid it started from and the dropped count", {

    grid <- build_warmstart_grid(best_params, ts$param_set, max_points = 25L)

    result <- expect_no_warning(tune_warmstart_bayes(
      workflow      = ts$wf,
      cv_resamples  = ts$folds,
      initial_grid  = grid,
      param_set     = ts$param_set,
      bayesian_iter = 0L,
      metric_set    = ts$metric_set,
      allow_par     = FALSE,
      config_id     = "tune_test_001",
      seed          = 42L
    ))

    expect_true(is.list(result))
    expect_true("tune_results" %in% names(result))
    expect_s3_class(result$best_params, "tbl_df")
    expect_equal(nrow(result$best_params), 1)
    expect_true(".config" %in% names(result$best_params))

    ## Chosen by RMSE, named outright rather than left to tune's default of
    ## the metric set's first metric
    expect_identical(
      result$best_params$.config,
      tune::select_best(result$tune_results, metric = "rmse")$.config
    )

    ## The grid comes back, for the member to read its notes through (#109)
    expect_identical(result$grid, grid)

    ## No Bayesian stage, so no candidate it proposed was dropped, and no
    ## search to record
    expect_identical(result$n_dropped, 0L)
    expect_identical(result$bayes_iter, NA_integer_)
    expect_identical(result$bayes_stop, NA_character_)

    ## No incumbent was given, so there was nothing to keep
    expect_identical(result$moved, NA)
    expect_identical(result$gain, NA_real_)

  })

  it("starts from evaluate()'s parameters when they are usable", {

    expect_true(usable_best_params(best_params, ts$param_set))

  })

})


describe("tune_warmstart_bayes() - a Bayesian search that fails (#209)", {

  it("keeps the grid's choice and says why, with a substitution warning", {

    ts <- make_tune_setup()

    ## A starting grid of one point: tune_bayes() needs two, so it aborts.
    ## Outside a member's unit the warning is an ordinary one of its topic.
    w <- expect_warning(
      result <- keep_only_warning(tune_warmstart_bayes(
        workflow      = ts$wf,
        cv_resamples  = ts$folds,
        initial_grid  = build_warmstart_grid(tibble::tibble(mtry = 5L, trees = 100L, min_n = 5L),
                                             ts$param_set, max_points = 1L),
        param_set     = ts$param_set,
        bayesian_iter = 2L,
        metric_set    = ts$metric_set,
        allow_par     = FALSE,
        config_id     = "tune_test_001",
        seed          = 42L
      ), "horizons_warning_substitution"),
      class = "horizons_warning_substitution"
    )

    expect_match(conditionMessage(w),
                 "The warm-start Bayesian search failed, so the hyperparameters were chosen from its starting grid alone",
                 fixed = TRUE)
    expect_equal(nrow(result$best_params), 1)

  })

  it("keeps the grid's choice and says why when the search returns no iteration, keeping evaluate()'s point there by the margin", {

    ts        <- make_tune_setup()
    best      <- tibble::tibble(mtry = 5L, trees = 100L, min_n = 5L)
    incumbent <- clamp_best_params(best, ts$param_set)

    ## What tune_bayes() returns when every candidate fails: the starting
    ## grid's results alone, which it marks as iteration 0. The grid's fold
    ## RMSEs are set so that another candidate leads evaluate()'s point by
    ## half of its standard error, and the rest trail.
    local_hand_scored_grid(lead_scores(incumbent, 0.5)$score)
    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      initial$.iter <- 0L
      initial
    }, .package = "tune")

    w <- expect_warning(
      result <- tune_warmstart_bayes(
        workflow      = ts$wf,
        cv_resamples  = ts$folds,
        initial_grid  = build_warmstart_grid(best, ts$param_set, max_points = 3L),
        param_set     = ts$param_set,
        incumbent     = incumbent,
        bayesian_iter = 2L,
        metric_set    = ts$metric_set,
        allow_par     = FALSE,
        config_id     = "tune_test_001",
        seed          = 42L
      ),
      class = "horizons_warning_substitution"
    )

    expect_match(conditionMessage(w),
                 "The warm-start Bayesian search produced no results, so the hyperparameters were chosen from its starting grid alone.",
                 fixed = TRUE)
    expect_equal(nrow(result$best_params), 1)

    ## The grid's choice is the margin's: evaluate()'s point, not the
    ## candidate that leads it by less than its standard error
    expect_true(point_matches(incumbent, result$best_params[names(incumbent)]))
    expect_false(result$moved)
    expect_equal(result$gain, 0.5)

  })

  it("does not fall back under debug, stopping with the search's error", {

    ts <- make_tune_setup()

    expect_error(
      tune_warmstart_bayes(
        workflow      = ts$wf,
        cv_resamples  = ts$folds,
        initial_grid  = build_warmstart_grid(tibble::tibble(mtry = 5L, trees = 100L, min_n = 5L),
                                             ts$param_set, max_points = 1L),
        param_set     = ts$param_set,
        bayesian_iter = 2L,
        metric_set    = ts$metric_set,
        allow_par     = FALSE,
        debug         = TRUE,
        config_id     = "tune_test_001",
        seed          = 42L
      ),
      "The GP model requires 2+ initial points", fixed = TRUE
    )

  })

  it("raises what the search raises from its Bayesian step, for the member's unit to name", {

    ts <- make_tune_setup()

    local_mocked_bindings(bayes_search = function(...) stop("the search broke"))

    out <- run_unit(tune_warmstart_bayes(
      workflow      = ts$wf,
      cv_resamples  = ts$folds,
      initial_grid  = build_warmstart_grid(tibble::tibble(mtry = 5L, trees = 100L, min_n = 5L),
                                           ts$param_set, max_points = 3L),
      param_set     = ts$param_set,
      bayesian_iter = 2L,
      metric_set    = ts$metric_set,
      allow_par     = FALSE,
      config_id     = "tune_test_001",
      seed          = 42L
    ), unit = "member", id = "tune_test_001")

    expect_true(out$failed)
    expect_identical(unit_failure_message(out$records, "Fit"),
                     "Warm-start Bayesian search failed: the search broke")

  })

})


describe("tune_warmstart_bayes() - a starting grid that errors", {

  it("raises the cause, for the member's unit to record", {

    ts <- make_tune_setup()

    local_mocked_bindings(tune_grid = function(...) stop("the grid broke"), .package = "tune")

    expect_error(
      tune_warmstart_bayes(
        workflow      = ts$wf,
        cv_resamples  = ts$folds,
        initial_grid  = build_warmstart_grid(tibble::tibble(mtry = 5L, trees = 100L, min_n = 5L),
                                             ts$param_set, max_points = 3L),
        param_set     = ts$param_set,
        bayesian_iter = 0L,
        metric_set    = ts$metric_set,
        allow_par     = FALSE,
        config_id     = "tune_test_001",
        seed          = 42L
      ),
      "the grid broke", fixed = TRUE
    )

  })

})


describe("tune_warmstart_bayes() - fallback behavior", {

  ts <- make_tune_setup()

  it("still returns results from the space-filling grid when best_params is NULL", {

    ## A three-point fallback grid: the fallback does not depend on its size
    expect_false(usable_best_params(NULL, ts$param_set))

    result <- tune_warmstart_bayes(
      workflow      = ts$wf,
      cv_resamples  = ts$folds,
      initial_grid  = build_warmstart_grid(NULL, ts$param_set, max_points = 3L),
      param_set     = ts$param_set,
      bayesian_iter = 0L,
      metric_set    = ts$metric_set,
      allow_par     = FALSE,
      config_id     = "tune_test_001",
      seed          = 42L
    )

    expect_true(is.list(result))
    expect_s3_class(result$best_params, "tbl_df")
    expect_equal(nrow(result$best_params), 1)

  })

})


describe("tune_warmstart_bayes() - Bayesian stage", {

  it("runs Bayesian iterations after the grid when bayesian_iter > 0", {

    ts <- make_tune_setup()

    best_params <- tibble::tibble(
      mtry  = 2L,
      trees = 100L,
      min_n = 5L
    )

    budget <- 2L
    warm   <- build_warmstart_grid(best_params, ts$param_set, max_points = 5L)

    ## A search that ran raises no substitution warning
    expect_no_warning(
      result <- tune_warmstart_bayes(
        workflow      = ts$wf,
        cv_resamples  = ts$folds,
        initial_grid  = warm,
        param_set     = ts$param_set,
        bayesian_iter = budget,
        metric_set    = ts$metric_set,
        allow_par     = FALSE,
        config_id     = "tune_test_001",
        seed          = 42L
      ),
      class = "horizons_warning_substitution"
    )

    ## The warm start was usable, so the re-tune did not fall back to a
    ## space-filling grid
    expect_true(usable_best_params(best_params, ts$param_set))

    ## Its results replaced the grid's: tune_bayes() returns iteration results,
    ## with .iter 0 for the starting grid and 1 onwards for each iteration. The
    ## whole budget runs, since it is well under the no-improvement limit.
    expect_s3_class(result$tune_results, "iteration_results")
    metrics <- tune::collect_metrics(result$tune_results)
    expect_true(".iter" %in% names(metrics))
    expect_equal(max(metrics$.iter), budget)

    ## And the member's record of it: every iteration began, the budget
    ## spent
    expect_identical(result$bayes_iter, budget)
    expect_identical(result$bayes_stop, "completed")

    ## The Bayesian stage started from the warm-start grid, which carries the
    ## best point, not from a starting design of its own
    tuned <- ts$param_set$name
    start <- dplyr::distinct(metrics[metrics$.iter == 0, tuned])
    expect_true(any(start$mtry == 2L & start$min_n == 5L))
    expect_equal(
      dplyr::arrange(start, dplyr::across(dplyr::all_of(tuned))),
      dplyr::arrange(warm[, tuned], dplyr::across(dplyr::all_of(tuned))),
      ignore_attr = TRUE
    )

    expect_s3_class(result$best_params, "tbl_df")
    expect_equal(nrow(result$best_params), 1)

  })

  it("does not depend on the caller's random stream (#151)", {

    ## About 4 s at its smallest budget that still shows the defect
    skip_unless_slow_tier()

    ## An elastic net with an interior optimum, which glmnet fits
    ## deterministically, so only the search's own draws can differ. Were the
    ## search not a unit of its own, it would read whatever stream the grid
    ## stage left, which differs between the sequential and parallel paths;
    ## here two caller seeds stand in for that, and choose two different
    ## points.
    dat <- withr::with_seed(11, {
      x <- matrix(stats::rnorm(120 * 30), 120)
      colnames(x) <- paste0("x", 1:30)
      d <- tibble::as_tibble(x)
      d$y <- x[, 1] + 0.5 * x[, 2] + 0.3 * x[, 3] + stats::rnorm(120)
      d
    })
    folds <- withr::with_seed(12, rsample::vfold_cv(dat, v = 3))

    wf <- workflows::workflow(
      y ~ .,
      parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
        parsnip::set_engine("glmnet")
    )
    ps   <- workflows::extract_parameter_set_dials(wf)
    grid <- build_warmstart_grid(NULL, ps, max_points = 3L)
    ms   <- tuning_metric_set("none", metrics = c("rmse", "rsq_trad"))

    run <- function(caller_seed) {

      withr::local_seed(caller_seed)
      r <- tune_warmstart_bayes(wf, folds, grid, ps, bayesian_iter = 3L,
                                metric_set = ms, seed = 42L, config_id = "glmnet_151")
      scored <- tune::collect_metrics(r$tune_results)

      list(best     = r$best_params[c("penalty", "mixture")],
           proposed = scored[scored$.metric == "rmse" & scored$.iter > 0, c("penalty", "mixture")])

    }

    runs <- lapply(1:2, run)

    expect_equal(nrow(runs[[1]]$proposed), 3L)
    expect_identical(runs[[2]], runs[[1]])

  })

})


describe("choose_member_params()", {

  ## A four-candidate glmnet grid on three folds, its fold RMSEs then set by
  ## hand: candidate i is penalty i / 10, scored as `scores[[i]]` gives. The
  ## best is penalty 0.2; evaluate()'s point, the incumbent, is penalty 0.1.
  scored <- function(incumbent_rmse) {
    wf     <- workflows::workflow(mpg ~ ., parsnip::linear_reg(penalty = tune::tune()) |>
                                    parsnip::set_engine("glmnet"))
    folds  <- withr::with_seed(1, rsample::vfold_cv(mtcars, v = 3))
    grid   <- tibble::tibble(penalty = (1:4) / 10)
    scores <- list(incumbent_rmse, LEAD_BASE, LEAD_BASE + 10, LEAD_BASE + 20)
    res    <- tune::tune_grid(wf, folds, grid = grid, metrics = yardstick::metric_set(yardstick::rmse))
    set_fold_rmse(res, function(row) scores[[match(row$penalty, grid$penalty)]])
  }

  incumbent <- tibble::tibble(penalty = 0.1)
  choose    <- function(incumbent_rmse, ...) choose_member_params(scored(incumbent_rmse), incumbent, "rmse", 3L, ...)

  it("keeps evaluate()'s point unless the best candidate leads it by more than one of the best's standard errors", {

    stays <- choose(LEAD_BASE + 0.9 * LEAD_SE)
    expect_identical(stays$best_params$penalty, 0.1)
    expect_false(stays$moved)
    expect_equal(stays$gain, 0.9)
    expect_named(stays$best_params, c("penalty", ".config"))

    moves <- choose(LEAD_BASE + 1.1 * LEAD_SE)
    expect_identical(moves$best_params$penalty, 0.2)
    expect_true(moves$moved)
    expect_equal(moves$gain, 1.1)

    ## A tie stays, whichever of the two tune ranks first
    tie <- choose(LEAD_BASE)
    expect_identical(tie$best_params$penalty, 0.1)
    expect_false(tie$moved)
    expect_identical(tie$gain, 0)

  })

  it("measures the lead in the best candidate's standard errors, so an incumbent whose error sits in one fold moves", {

    ## The incumbent equals the best on two folds and is 0.6 worse on the
    ## third. Its own standard error grows with that one fold (0.31, against
    ## the best's 0.12), so in its own errors the best would lead it by 0.65
    ## and it would stay; in the best's the lead is 1.7, and it moves.
    one_fold <- LEAD_BASE + c(0, 0, 0.6)
    got      <- choose(one_fold)

    expect_true(got$moved)
    expect_identical(got$best_params$penalty, 0.2)
    expect_equal(got$gain, 0.2 / LEAD_SE)
    expect_lt(0.2 / (stats::sd(one_fold) / sqrt(3)), 1)

  })

  it("takes the best candidate, with no gain, when evaluate()'s point was not scored on every fold (#101)", {

    got <- choose(c(LEAD_BASE[1:2], NA))

    expect_identical(got$best_params$penalty, 0.2)
    expect_true(got$moved)
    expect_identical(got$gain, NA_real_)

  })

  it("keeps evaluate()'s point, with no gain, when the best candidate's standard error is not finite", {

    ## No lead can be shown past a margin with no size, so the point stays
    res <- scored(LEAD_BASE)
    local_mocked_bindings(rank_complete = function(...) {
      tibble::tibble(penalty = c(0.2, 0.1), .metric = "rmse", .estimator = "standard",
                     mean = c(1, 2), n = 3L, std_err = c(NA_real_, 0.1), .config = c("best", "point"))
    })

    got <- tryCatch(choose_member_params(res, incumbent, "rmse", 3L),
                    error = function(e) list(error = conditionMessage(e)))

    expect_null(got$error)
    expect_identical(got$moved, FALSE)
    expect_identical(got$best_params$.config, "point")
    expect_identical(got$gain, NA_real_)

  })

  it("chooses as select_complete() does, recording no move, with no incumbent", {

    res <- scored(LEAD_BASE + 0.5 * LEAD_SE)
    got <- choose_member_params(res, NULL, "rmse", 3L)

    expect_identical(got$best_params, select_complete(res, "rmse", 3L))
    expect_identical(got$moved, NA)
    expect_identical(got$gain, NA_real_)

  })

  it("takes the lead in the metric's own direction, so on a metric to maximize it moves past the margin and stays inside it", {

    ## The same grid scored by a metric to maximize: the fold values are the
    ## RMSE scorer's turned over (10 minus them), so the best candidate is
    ## penalty 0.2 with the same standard error, and the incumbent trails it
    ## by the same lead. Read as written for a metric to minimize, the lead
    ## would be negative and the incumbent would never move.
    on_rpd <- function(incumbent_rmse) {
      res <- scored(incumbent_rmse)
      for (f in seq_len(nrow(res))) {
        m       <- res$.metrics[[f]]
        flipped <- m[m$.metric == "rmse", , drop = FALSE]
        flipped$.metric   <- "rpd"
        flipped$.estimate <- 10 - flipped$.estimate
        res$.metrics[[f]] <- dplyr::bind_rows(m, flipped)
      }
      attr(res, "metrics") <- yardstick::metric_set(yardstick::rmse, rpd)
      res
    }

    moves <- choose_member_params(on_rpd(LEAD_BASE + 1.1 * LEAD_SE), incumbent, "rpd", 3L)
    expect_true(moves$moved)
    expect_identical(moves$best_params$penalty, 0.2)
    expect_equal(moves$gain, 1.1)

    stays <- choose_member_params(on_rpd(LEAD_BASE + 0.9 * LEAD_SE), incumbent, "rpd", 3L)
    expect_false(stays$moved)
    expect_identical(stays$best_params$penalty, 0.1)
    expect_equal(stays$gain, 0.9)

  })

  it("chooses in tune_warmstart_bayes() by the metric it is given, where RPD and RMSE disagree", {

    ## The grid above, scored as before, with each candidate's fold RPDs set
    ## equal to its fold RMSEs rather than turned over: RPD is maximized, so
    ## its best candidate is penalty 0.4, RMSE's worst, and evaluate()'s
    ## point (penalty 0.1) trails it far past the margin
    grid   <- tibble::tibble(penalty = (1:4) / 10)
    scores <- list(LEAD_BASE + 1.1 * LEAD_SE, LEAD_BASE, LEAD_BASE + 10, LEAD_BASE + 20)
    real_grid <- tune::tune_grid
    local_mocked_bindings(tune_grid = function(...) {
      res <- set_fold_rmse(real_grid(...), function(row) scores[[match(row$penalty, grid$penalty)]])
      for (f in seq_len(nrow(res))) {
        m   <- res$.metrics[[f]]
        at  <- which(m$.metric == "rpd")
        by  <- m[m$.metric == "rmse", , drop = FALSE]
        m$.estimate[at] <- by$.estimate[match(m$.config[at], by$.config)]
        res$.metrics[[f]] <- m
      }
      res
    }, .package = "tune")

    wf    <- workflows::workflow(mpg ~ ., parsnip::linear_reg(penalty = tune::tune()) |>
                                   parsnip::set_engine("glmnet"))
    folds <- withr::with_seed(1, rsample::vfold_cv(mtcars, v = 3))

    got <- tune_warmstart_bayes(wf, folds, grid, workflows::extract_parameter_set_dials(wf),
                                incumbent     = incumbent,
                                bayesian_iter = 0L,
                                metric_set    = yardstick::metric_set(yardstick::rmse, rpd),
                                metric        = "rpd",
                                seed          = 42L,
                                config_id     = "glmnet_rpd")

    expect_identical(got$best_params$penalty, 0.4)
    expect_true(got$moved)

  })

})


describe("search_budget()", {

  it("raises the iterations asked for to ten points a tuned parameter, grid included, and never lowers them", {

    cases <- tibble::tribble(
      ~iter, ~n_params, ~grid, ~expected,
      15L,   1L,        10L,   15L,     # plsr: 10 points less the grid is below what was asked
      15L,   2L,        10L,   15L,     # rf, elastic_net, svm_rbf, mars
      15L,   3L,        10L,   20L,     # cubist, mlp
      15L,   4L,        10L,   30L,     # lightgbm
      15L,   6L,        10L,   50L,     # xgboost
      25L,   3L,        10L,   25L,     # fit()'s re-tune
      25L,   6L,        10L,   50L,
      2L,    2L,        2L,    18L,
      60L,   6L,        10L,   60L,     # more than the rule asks: kept
      0L,    6L,        10L,   0L       # turned off: stays off
    )

    for (i in seq_len(nrow(cases))) {
      expect_identical(search_budget(cases$iter[i], cases$n_params[i], cases$grid[i]), cases$expected[i],
                       label = paste(cases[i, 1:3], collapse = ", "))
    }

  })

  it("names the models whose search it raises, for the trees, by their budget, and none that never searches", {

    expect_identical(raised_budgets(c("rf", "cubist", "xgboost", "cubist", "mlp"), 15L, 10L),
                     "raised to 20 for cubist and mlp, 50 for xgboost: at least 10 points a tuned parameter")
    expect_null(raised_budgets(c("rf", "plsr"), 15L, 10L))
    expect_null(raised_budgets("xgboost", 0L, 10L))

    ## plsr tunes only its submodel, so it is gridded whole and never
    ## searches, whatever its budget would be
    expect_identical(raised_budgets(c("plsr", "rf"), 3L, 5L),
                     "raised to 15 for rf: at least 10 points a tuned parameter")
    expect_null(raised_budgets("plsr", 3L, 5L))

    ## fit()'s re-tune of evaluate()'s members starts from each member's point
    ## and d points drawn around it for d tuned parameters, whatever the grid
    expect_identical(raised_budgets(c("rf", "cubist", "lightgbm", "xgboost", "mlp"), 25L, 10L, warm = TRUE),
                     "raised to 26 for cubist and mlp, 35 for lightgbm, 53 for xgboost: at least 10 points a tuned parameter")
    expect_identical(raised_budgets("cubist", 25L, 2L, warm = TRUE), raised_budgets("cubist", 25L, 10L, warm = TRUE))
    expect_identical(warm_start_size(3L), 4L)

  })

  it("names the models whose re-tune grids its space whole, from their ranges before the data", {

    skip_if_not_installed("earth")

    ## plsr's components are one fit a fold, and mars's space at the defaults
    ## two (num_terms is its submodel), so both are gridded whole at any
    ## budget a re-tune runs; rf's mtry has no range until the data set one
    expect_identical(whole_space_models(c("rf", "plsr", "mars", "plsr"), 25L, 10L, TUNE_RANGES, warm = TRUE),
                     c("plsr", "mars"))
    expect_identical(whole_space_models(c("rf", "plsr", "mars"), 1L, 10L, TUNE_RANGES), c("plsr", "mars"))
    expect_identical(whole_space_models("rf", 25L, 10L, TUNE_RANGES, warm = TRUE), character(0))

    ## A cold start of one point with no search is a budget of one fit: plsr's
    ## whole range, not mars's two fits
    expect_identical(whole_space_models(c("plsr", "mars"), 0L, 1L, TUNE_RANGES), "plsr")

    ## The ranges are the configured ones: a narrower num_comp is still one fit
    expect_identical(whole_space_models("plsr", 25L, 10L, list(num_comp = c(1, 5)), warm = TRUE), "plsr")

  })

})


describe("bayes_search()", {

  ## A model's workflow, which the search reads its engine from
  lm_workflow <- workflows::workflow(recipes::recipe(mpg ~ ., data = mtcars), parsnip::linear_reg())

  it("raises a package missing on a worker during the search again, rather than falling back from it", {

    ## tune's loop recovers from the error and returns; the search records it
    ## as it is raised
    local_mocked_bindings(tune_bayes = function(...) {
      loadNamespace("horizonsFakePkgXYZ123")
    }, .package = "tune")

    expect_no_warning(expect_error(
      bayes_search(workflow = lm_workflow, resamples = NULL, initial = NULL, iter = 1L,
                   param_info = NULL, metrics = NULL),
      class = "packageNotFoundError"
    ))

  })

  it("caps the line tune logged for a candidate it dropped, as another package's text, when debug stops on it", {

    long <- paste0("All models failed for: ", strrep("penalty=1e-04, ", 70))

    local_mocked_bindings(tune_bayes = function(...) {
      message(long)
      NULL
    }, .package = "tune")

    err <- expect_error(
      bayes_search(workflow = lm_workflow, resamples = NULL, initial = NULL, iter = 1L,
                   param_info = NULL, metrics = NULL, debug = TRUE),
      class = "horizons_error_run"
    )

    msg <- conditionMessage(err)

    expect_match(msg, "tune keeps no record of why: All models failed for: penalty", fixed = TRUE)
    expect_match(msg, "...", fixed = TRUE)
    expect_lt(nchar(msg), 500)

  })

  it("counts the iterations it began from tune's log, a last one tune dropped included, and why it ended", {

    ## tune binds no row for an iteration whose candidate failed in every
    ## fold, so the result's last .iter is 1 while two iterations began
    ts      <- make_tune_setup()
    initial <- tune::tune_grid(ts$wf, ts$folds, grid = 2, metrics = ts$metric_set)
    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      message("\u2500\u2500 Iteration 1 \u2500\u2500")
      message("\u2500\u2500 Iteration 2 \u2500\u2500")
      message("x All models failed for: mtry=3, min_n=4")
      out <- initial
      out$.iter <- c(0L, rep(1L, nrow(out) - 1L))
      out
    }, .package = "tune")

    got <- bayes_search(workflow = ts$wf, resamples = ts$folds, initial = initial, iter = 2L,
                        param_info = ts$param_set, metrics = ts$metric_set, seed = 1L)

    expect_identical(got$n_iter, 2L)
    expect_identical(got$stop, "completed")
    expect_identical(got$n_dropped, 1L)

    ## tune's own line when its rule stops the search
    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      message("\u2500\u2500 Iteration 1 \u2500\u2500")
      message("! No improvement for 1 iterations; returning current results.")
      out <- initial
      out$.iter <- c(0L, rep(1L, nrow(out) - 1L))
      out
    }, .package = "tune")

    got <- bayes_search(workflow = ts$wf, resamples = ts$folds, initial = initial, iter = 8L,
                        param_info = ts$param_set, metrics = ts$metric_set, seed = 1L, no_improve = 1L)

    expect_identical(got[c("n_iter", "stop")], list(n_iter = 1L, stop = "no_improve"))

  })

  it("records a search an error ended as stopped_on_error, and one that ran every iteration asked for as completed", {

    ts      <- make_tune_setup()
    initial <- tune::tune_grid(ts$wf, ts$folds, grid = 2, metrics = ts$metric_set)

    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      message("\u2500\u2500 Iteration 1 \u2500\u2500")
      stop("the search's loop broke")
    }, .package = "tune")

    got <- suppressWarnings(bayes_search(workflow = ts$wf, resamples = ts$folds, initial = initial, iter = 3L,
                                         param_info = ts$param_set, metrics = ts$metric_set, seed = 1L))

    expect_identical(got$stop, "stopped_on_error")
    expect_identical(got$results, initial)

    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      for (i in 1:3) message("\u2500\u2500 Iteration ", i, " \u2500\u2500")
      out <- initial
      out$.iter <- c(0L, rep(3L, nrow(out) - 1L))
      out
    }, .package = "tune")

    got <- bayes_search(workflow = ts$wf, resamples = ts$folds, initial = initial, iter = 3L,
                        param_info = ts$param_set, metrics = ts$metric_set, seed = 1L)

    expect_identical(got[c("n_iter", "stop")], list(n_iter = 3L, stop = "completed"))
    expect_true(all(c(got$stop, "no_improve") %in% BAYES_STOPS))

  })

  it("records a search the rule stopped on its last iteration as one that ran its budget, which no early-stop line counts", {

    ## tune checks its rule after every iteration, the last included: at
    ## no_improve = 2, two iterations asked for that both fail to improve end
    ## with tune's line, on a search that was ending anyway
    ts      <- make_tune_setup()
    initial <- tune::tune_grid(ts$wf, ts$folds, grid = 2, metrics = ts$metric_set)
    local_mocked_bindings(tune_bayes = function(object, resamples, initial, ...) {
      message("\u2500\u2500 Iteration 1 \u2500\u2500")
      message("\u2500\u2500 Iteration 2 \u2500\u2500")
      message("! No improvement for 2 iterations; returning current results.")
      out <- initial
      out$.iter <- c(0L, rep(2L, nrow(out) - 1L))
      out
    }, .package = "tune")

    got <- bayes_search(workflow = ts$wf, resamples = ts$folds, initial = initial, iter = 2L,
                        param_info = ts$param_set, metrics = ts$metric_set, seed = 1L, no_improve = 2L)

    expect_identical(got[c("n_iter", "stop")], list(n_iter = 2L, stop = "completed"))
    expect_null(early_stop_line(got$stop, 2L, "The Bayesian search", "configuration"))

  })

  it("stops by tune's rule and says so, and with FALSE runs every iteration (the canary for tune's line)", {

    ## A real search on a smooth surface: at no_improve = 1 it stops at the
    ## first iteration that does not improve on the best, which tune says in
    ## the line this reads; with FALSE it runs every iteration
    wf <- workflows::workflow(mpg ~ ., parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
                                parsnip::set_engine("glmnet"))
    ps      <- dials::parameters(list(dials::penalty(c(-3, 0)), dials::mixture(c(0, 1))))
    folds   <- withr::with_seed(3, rsample::vfold_cv(mtcars, v = 3))
    ms      <- tuning_metric_set("none", metrics = c("rmse", "rsq_trad"))
    initial <- withr::with_seed(4, tune::tune_grid(wf, folds, grid = 4, param_info = ps, metrics = ms))

    stopped <- bayes_search(workflow = wf, resamples = folds, initial = initial, iter = 20L,
                            param_info = ps, metrics = ms, seed = 5L, no_improve = 1L)

    expect_identical(stopped$stop, "no_improve")
    expect_lt(stopped$n_iter, 20L)
    expect_identical(stopped$n_iter, max(stopped$results$.iter))

    ## The limit used was 1: every iteration before the last improved on the
    ## best, and the last did not
    expect_identical(improved_each(stopped$results, stopped$n_iter),
                     c(rep(TRUE, stopped$n_iter - 1L), FALSE))

    ## FALSE runs past where the limit stopped, to every iteration asked for
    asked <- stopped$n_iter + 2L
    full  <- bayes_search(workflow = wf, resamples = folds, initial = initial, iter = asked,
                          param_info = ps, metrics = ms, seed = 5L, no_improve = FALSE)

    expect_identical(full[c("n_iter", "stop")], list(n_iter = asked, stop = "completed"))
    expect_identical(max(full$results$.iter), asked)

  })

  it("reads the record of isolated fits' deaths only for a model fitted through an isolated twin", {

    skip_if_not_installed("rules")
    skip_if_not_installed("Cubist")

    reads <- list()
    local_mocked_bindings(isolated_deaths = function(on_daemons) {
      reads[[length(reads) + 1L]] <<- on_daemons
      character(0)
    })
    local_mocked_bindings(tune_bayes = function(...) NULL, .package = "tune")

    ## The search returns nothing, which it warns of: not what this reads
    search <- function(spec) {
      reads <<- list()
      suppressWarnings(bayes_search(workflow = workflows::workflow(recipes::recipe(mpg ~ ., data = mtcars), spec),
                                    resamples = NULL, initial = NULL, iter = 1L, param_info = NULL,
                                    metrics = NULL, allow_par = TRUE))
      reads
    }

    ## rf, and cubist with isolation off: no process of their own, so no
    ## record emptied or read, here or on a daemon
    expect_length(search(define_model_spec("rf")), 0L)
    expect_length(search(define_model_spec("cubist", isolate = FALSE)), 0L)

    ## cubist through its twin: emptied before the search, read after it, on
    ## the daemons
    expect_identical(search(define_model_spec("cubist")), list(TRUE, TRUE))

  })

})
