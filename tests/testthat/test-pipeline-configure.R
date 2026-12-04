## ---------------------------------------------------------------------------
## Tests for pipeline-configure.R: configure() function
## ---------------------------------------------------------------------------

library(testthat)
library(horizons)


## ---------------------------------------------------------------------------
## Helpers: Create horizons_data fixtures for testing
## ---------------------------------------------------------------------------

#' Create minimal horizons_data with one response (SOC)
#'
#' Simulates post-add_response() state: has spectral predictors and one
#' response variable in role_map and analysis tibble.
#'
#' @return A horizons_data object ready for configure().
#' @noRd
make_single_response_hd <- function() {

  ## Predictor columns are declared in decreasing wavenumber order:
  ## validate_horizons_data() (invariant I2) requires it, and configure() now
  ## calls it at the end of every run.
  analysis <- tibble::tibble(
    sample_id = c("S001", "S002", "S003"),
    `602`     = c(0.12, 0.22, 0.32),
    `601`     = c(0.11, 0.21, 0.31),
    `600`     = c(0.10, 0.20, 0.30),
    SOC       = c(1.2, 3.4, 5.6)
  )

  role_map <- tibble::tibble(
    variable = c("sample_id", "602", "601", "600", "SOC"),
    role     = c("id", "predictor", "predictor", "predictor", "response")
  )

  new_horizons_data(analysis = analysis, role_map = role_map)

}


#' Create horizons_data with two responses (SOC and pH)
#' @noRd
make_multi_response_hd <- function() {

  ## Predictor columns are declared in decreasing wavenumber order:
  ## validate_horizons_data() (invariant I2) requires it, and configure() now
  ## calls it at the end of every run.
  analysis <- tibble::tibble(
    sample_id = c("S001", "S002", "S003"),
    `602`     = c(0.12, 0.22, 0.32),
    `601`     = c(0.11, 0.21, 0.31),
    `600`     = c(0.10, 0.20, 0.30),
    SOC       = c(1.2, 3.4, 5.6),
    pH        = c(5.5, 6.0, 6.5)
  )

  role_map <- tibble::tibble(
    variable = c("sample_id", "602", "601", "600", "SOC", "pH"),
    role     = c("id", "predictor", "predictor", "predictor", "response", "response")
  )

  new_horizons_data(analysis = analysis, role_map = role_map)

}


#' Silently run configure() — suppresses CLI tree output
#' @noRd
quiet_configure <- function(...) {
  suppressWarnings(
    invisible(capture.output(
      result <- configure(...)
    ))
  )
  result
}


## ===========================================================================
## 1. Validation tests
## ===========================================================================

describe("configure() validation", {

  test_that("rejects non-horizons_data input", {

    expect_error(
      configure(data.frame(x = 1)),
      "`x` must be a horizons_data object, not a data frame.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects object with no response data", {

    ## Build an object with no response variables
    analysis <- tibble::tibble(
      sample_id = c("S001", "S002"),
      `600`     = c(0.1, 0.2)
    )

    role_map <- tibble::tibble(
      variable = c("sample_id", "600"),
      role     = c("id", "predictor")
    )

    hd <- new_horizons_data(analysis = analysis, role_map = role_map)

    expect_error(
      configure(hd),
      "Use `add_response()` to join response variables before configuring.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("errors when multiple responses and no outcome specified", {

    hd <- make_multi_response_hd()

    expect_error(
      configure(hd),
      "`x` has several responses, so `outcome` must name one.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("error for multiple responses lists available variables", {

    hd <- make_multi_response_hd()

    ## The responses are a bullet of the condition, and nothing prints
    ## beside it (#109)
    expect_snapshot(configure(hd), error = TRUE, cnd_class = TRUE)

  })

  test_that("errors when specified outcome doesn't exist, matching it case-sensitively", {

    hd <- make_multi_response_hd()

    expect_error(
      configure(hd, outcome = "TotalN"),
      "`outcome` must name a response, and \"TotalN\" is not one.", fixed = TRUE,
      class = "horizons_error_input"
    )

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, outcome = "soc"),
      "\"soc\" is not one", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("error for invalid models includes invalid and valid values", {

    hd <- make_single_response_hd()

    err <- expect_error(
      configure(hd, models = c("rf", "fake_model")),
      "`models` must be among the values horizons knows.", fixed = TRUE,
      class = "horizons_error_input"
    )
    expect_match(conditionMessage(err), "Not known: \"fake_model\".", fixed = TRUE)
    expect_match(conditionMessage(err), "Valid values: \"rf\"", fixed = TRUE)

  })

  test_that("error for invalid transformations", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, transformations = "box_cox"),
      "`transformations` must be among the values horizons knows.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("error for invalid preprocessing", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, preprocessing = "msc"),
      "`preprocessing` must be among the values horizons knows.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("error for invalid feature_selection", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, feature_selection = "rfe"),
      "`feature_selection` must be among the values horizons knows.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("refuses an empty axis, or a NULL one, at its door, naming it", {

    hd <- make_single_response_hd()

    for (axis in c("models", "transformations", "preprocessing", "feature_selection")) {

      for (empty in list(character(0), NULL)) {

        args <- stats::setNames(list(empty), axis)
        err  <- expect_error(do.call(configure, c(list(hd), args)),
                             class = "horizons_error_input", info = axis)

        msg <- conditionMessage(err)
        expect_match(msg, paste0("`", axis, "` must name at least one value."), fixed = TRUE, info = axis)
        expect_match(msg, if (is.null(empty)) "Got `NULL`." else "Got `character(0)`.", fixed = TRUE,
                     info = axis)
        expect_match(msg, "Valid values:", fixed = TRUE, info = axis)

      }

    }

  })

  test_that("errors for cv_folds < 2", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, cv_folds = 1),
      "`cv_folds` must be a whole number larger than or equal to 2", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("errors for grid_size < 1", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, grid_size = 0),
      "`grid_size` must be a whole number larger than or equal to 1", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("errors for bayesian_iter < 0", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, bayesian_iter = -1),
      "`bayesian_iter` must be a whole number larger than or equal to 0", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("errors for final_bayesian_iter < 0", {

    hd <- make_single_response_hd()

    expect_error(
      configure(hd, final_bayesian_iter = -1),
      "`final_bayesian_iter` must be a whole number larger than or equal to 0", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("refuses a grid of one when either Bayesian search would start from it (#209)", {

    hd <- make_single_response_hd()

    expect_error(
      capture.output(configure(hd, grid_size = 1, bayesian_iter = 5, final_bayesian_iter = 0)),
      "`grid_size` must be at least 2 when a Bayesian search runs", fixed = TRUE,
      class = "horizons_error_input"
    )

    ## fit()'s re-tune starts from the grid when evaluate()'s parameters are
    ## unusable
    expect_error(
      capture.output(configure(hd, grid_size = 1, bayesian_iter = 0, final_bayesian_iter = 25)),
      "`grid_size` must be at least 2 when a Bayesian search runs", fixed = TRUE,
      class = "horizons_error_input"
    )

    ## With no Bayesian search at either stage, a grid of one is still valid.
    expect_no_error(capture.output(
      configure(hd, grid_size = 1, bayesian_iter = 0, final_bayesian_iter = 0)
    ))

  })

  test_that("rejects an sg_window that is even, below 5, fractional or not a scalar (#62)", {

    hd <- make_single_response_hd()

    ## 3 is odd but too narrow: deriv2 fits a cubic, which needs 5 points.
    for (bad in list(10L, 8, 3L, 1L, 7.5, NA_integer_, Inf, "9", c(9L, 11L))) {

      expect_error(
        capture.output(configure(hd, sg_window = bad)),
        "`sg_window` must be an odd whole number of at least 5.", fixed = TRUE,
        class = "horizons_error_input",
        info  = paste("sg_window =", deparse(bad))
      )

    }

  })

  test_that("rejects a pca_threshold outside (0, 1] or not a single number (#62)", {

    hd <- make_single_response_hd()

    for (bad in list(0, -0.5, 1.01, 2, NA_real_, NaN, "0.99", c(0.9, 0.99))) {

      expect_error(
        capture.output(configure(hd, pca_threshold = bad)),
        "`pca_threshold` must be a single number in \\(0, 1\\]",
        class = "horizons_error_input",
        info  = paste("pca_threshold =", deparse(bad))
      )

    }

  })

  test_that("accepts the boundary recipe settings: sg_window = 5, pca_threshold = 1", {

    hd <- make_single_response_hd()

    result <- quiet_configure(hd, sg_window = 5L, pca_threshold = 1)

    expect_identical(result$config$recipe$sg_window, 5L)
    expect_identical(result$config$recipe$pca_threshold, 1)

  })

})


## ===========================================================================
## 2. Outcome promotion tests
## ===========================================================================

describe("configure() outcome promotion", {

  test_that("auto-selects single response as outcome", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd)

    outcome_rows <- result$data$role_map[result$data$role_map$role == "outcome", ]
    expect_equal(nrow(outcome_rows), 1)
    expect_equal(outcome_rows$variable, "SOC")

  })

  test_that("promotes specified response to outcome role", {

    hd     <- make_multi_response_hd()
    result <- quiet_configure(hd, outcome = "pH")

    outcome_rows <- result$data$role_map[result$data$role_map$role == "outcome", ]
    expect_equal(outcome_rows$variable, "pH")

  })

  test_that("other responses remain as role 'response'", {

    hd     <- make_multi_response_hd()
    result <- quiet_configure(hd, outcome = "SOC")

    ph_role <- result$data$role_map$role[result$data$role_map$variable == "pH"]
    expect_equal(ph_role, "response")

  })

})


## ===========================================================================
## 3. Config grid tests
## ===========================================================================

describe("configure() config grid", {

  test_that("correct row count (Cartesian product of all axes)", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              models          = c("rf", "cubist"),
                              transformations = c("none", "log"),
                              preprocessing   = c("raw", "snv"),
                              feature_selection = "none")

    ## 2 models x 2 transforms x 2 preproc x 1 fs = 8
    expect_equal(nrow(result$config$configs), 8)

    ## 4 x 2 x 3 x 2 = 48, with the feature_selection axis varied too
    result <- quiet_configure(hd,
                              models            = c("rf", "cubist", "plsr", "xgboost"),
                              transformations   = c("none", "log"),
                              preprocessing     = c("raw", "snv", "sg"),
                              feature_selection = c("none", "pca"))

    expect_equal(nrow(result$config$configs), 48)

  })

  test_that("all 5 columns present, and no per-config parameter columns (#62)", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd)

    ## The three list-columns that stood here were never read by the recipe
    ## builder, so they claimed per-config overrides that did not exist.
    expected_cols <- c("config_id", "model", "transformation", "preprocessing",
                       "feature_selection")

    expect_equal(sort(names(result$config$configs)), sort(expected_cols))

  })

  test_that("config IDs are unique and name their configuration", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              models        = c("rf", "cubist", "plsr"),
                              preprocessing = c("raw", "snv"))

    ids <- result$config$configs$config_id
    expect_equal(length(ids), length(unique(ids)))

    ## model_preprocessing_transformation_featureselection_<6-character hash>
    cfg <- result$config$configs
    expect_true(all(grepl("_[0-9a-f]{6}$", ids)))
    expect_identical(sub("_[0-9a-f]{6}$", "", ids),
                     paste(cfg$model, cfg$preprocessing, cfg$transformation,
                           cfg$feature_selection, sep = "_"))

  })

  test_that("config IDs are deterministic (same inputs produce same IDs)", {

    hd <- make_single_response_hd()
    r1 <- quiet_configure(hd, models = c("rf", "cubist"))
    r2 <- quiet_configure(hd, models = c("rf", "cubist"))

    expect_equal(r1$config$configs$config_id, r2$config$configs$config_id)

  })

  test_that("config IDs do not depend on the session's serialization version", {

    ## digest() serializes its input under options(serializeVersion = ),
    ## which would rename every configuration; the hash pins version 2,
    ## today's default
    id <- function(version) {
      withr::with_options(list(serializeVersion = version),
                          generate_config_id("rf", "snv", "log", "pca"))
    }

    expect_identical(id(3L), id(2L))
    expect_identical(id(2L), withr::with_options(list(serializeVersion = NULL),
                                                 generate_config_id("rf", "snv", "log", "pca")))

  })

  test_that("config IDs do not depend on the recipe settings (#62)", {

    ## The settings are object-level, so two objects that differ only in them
    ## name their configs identically; nothing per-config changed.
    hd      <- make_single_response_hd()
    default <- quiet_configure(hd, models = c("rf", "plsr"),
                               feature_selection = c("none", "pca"))
    tuned   <- quiet_configure(hd, models = c("rf", "plsr"),
                               feature_selection = c("none", "pca"),
                               sg_window = 15L, pca_threshold = 0.9)

    expect_identical(tuned$config$configs$config_id,
                     default$config$configs$config_id)

  })

  test_that("single-everything config produces 1 row", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              models            = "rf",
                              transformations   = "none",
                              preprocessing     = "raw",
                              feature_selection = "none")

    expect_equal(nrow(result$config$configs), 1)

  })

})


## ===========================================================================
## 4. Storage tests
## ===========================================================================

describe("configure() storage", {

  test_that("config$configs is a tibble", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd)

    expect_s3_class(result$config$configs, "tbl_df")

  })

  test_that("config$n_configs matches nrow(config$configs)", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              models = c("rf", "cubist"),
                              preprocessing = c("raw", "snv"))

    expect_equal(result$config$n_configs, nrow(result$config$configs))

  })

  test_that("config$tuning stores all three params correctly", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              cv_folds      = 10L,
                              grid_size     = 20L,
                              bayesian_iter = 25L)

    expect_equal(result$config$tuning$cv_folds, 10L)
    expect_equal(result$config$tuning$grid_size, 20L)
    expect_equal(result$config$tuning$bayesian_iter, 25L)

  })

  test_that("config$expansion stores all original inputs", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              models          = c("rf", "cubist"),
                              transformations = "log",
                              preprocessing   = "snv",
                              feature_selection = "pca")

    exp <- result$config$expansion
    expect_named(exp, c("outcome", "models", "transformations", "preprocessing",
                        "feature_selection"))
    expect_equal(exp$outcome, "SOC")
    expect_equal(exp$models, c("rf", "cubist"))
    expect_equal(exp$transformations, "log")
    expect_equal(exp$preprocessing, "snv")
    expect_equal(exp$feature_selection, "pca")

  })

  ## -------------------------------------------------------------------------
  ## Recipe settings (#62)
  ## -------------------------------------------------------------------------
  ## configure() used to write config$defaults (a window of 11, an order of 2,
  ## a PCA threshold of 0.99, a correlation_n of 200) while the recipe ran a
  ## window of 9, a method-determined order, a threshold of 0.995 and a
  ## correlation step with no n at all. The record now holds what runs.

  test_that("config$recipe records the settings the recipe runs, at their defaults", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd)

    expect_identical(result$config$recipe$sg_window, 9L)
    expect_identical(result$config$recipe$pca_threshold, 0.995)
    expect_null(result$config$defaults)

  })

  test_that("config$recipe stores sg_window and pca_threshold as given", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd, sg_window = 15, pca_threshold = 0.9)

    ## Nothing axis-dependent is stored: the window's width in cm-1 would go
    ## stale if standardize() ran after configure(), so evaluate() records it.
    expect_identical(result$config$recipe,
                     list(sg_window = 15L, pca_threshold = 0.9))
    expect_identical(recipe_settings(result),
                     list(sg_window = 15L, pca_threshold = 0.9))

  })

  test_that("configure()'s recipe defaults are the package's constants", {

    ## The constants are also build_recipe()'s and the single-config
    ## runners' defaults, so a grid configured by default and a recipe built
    ## by default must run the same settings.
    fm <- formals(configure)

    expect_identical(fm$sg_window, DEFAULT_SG_WINDOW)
    expect_identical(fm$pca_threshold, DEFAULT_PCA_THRESHOLD)

  })

  test_that("final_bayesian_iter defaults to 0, so fit()'s re-tune is off unless asked for", {

    ## configure()'s default is the constant the constructor and the
    ## single-member runner take, so an object built either way runs the
    ## same fit()
    expect_identical(formals(configure)$final_bayesian_iter, DEFAULT_FINAL_BAYES_ITER)
    expect_identical(DEFAULT_FINAL_BAYES_ITER, 0L)
    expect_identical(formals(fit_single_config)$final_bayesian_iter, quote(DEFAULT_FINAL_BAYES_ITER))
    expect_identical(new_horizons_data()$config$tuning$final_bayesian_iter, 0L)

    result <- quiet_configure(make_single_response_hd())
    expect_identical(result$config$tuning$final_bayesian_iter, 0L)

    ## With fit()'s re-tune off by default, a grid of one needs only
    ## evaluate()'s search off (#209)
    expect_no_error(capture.output(configure(make_single_response_hd(), grid_size = 1, bayesian_iter = 0)))

  })

  test_that("config$recipe is a key of the constructor's config slot", {

    expect_true("recipe" %in% names(new_horizons_data()$config))

  })

  ## axis_spacing_cm() converts the window to cm-1 for configure()'s console
  ## line and evaluate()'s record, each reading the axis at that moment.

  test_that("axis_spacing_cm() reads the spacing of the predictor axis", {

    ## The fixture's predictors are 600, 601 and 602: one cm-1 apart.
    hd <- make_single_response_hd()

    expect_equal(axis_spacing_cm(hd), 1)

    ## wn_-prefixed names, 4 cm-1 apart
    old <- c("600", "601", "602")
    new <- paste0("wn_", c(608, 604, 600))
    names(hd$data$analysis)[match(old, names(hd$data$analysis))] <- new
    hd$data$role_map$variable[match(old, hd$data$role_map$variable)] <- new

    expect_equal(axis_spacing_cm(hd), 4)

  })

  test_that("axis_spacing_cm() reads the axis before a recorded grid step that disagrees", {

    ## An object select_training() returned before #90 carries the pool's
    ## standardize() record on the targets' axis, so the recorded step
    ## can describe a different grid.
    hd <- make_single_response_hd()
    hd$data$standardization <- list(grid = list(step = 4))

    expect_equal(axis_spacing_cm(hd), 1)

  })

  test_that("axis_spacing_cm() falls back to the recorded grid step, then to NA", {

    ## Predictor names that are not wavenumbers carry no spacing of their own.
    hd  <- make_single_response_hd()
    old <- c("600", "601", "602")
    new <- c("band_a", "band_b", "band_c")
    names(hd$data$analysis)[match(old, names(hd$data$analysis))] <- new
    hd$data$role_map$variable[match(old, hd$data$role_map$variable)] <- new

    expect_true(is.na(axis_spacing_cm(hd)))

    hd$data$standardization <- list(grid = list(step = 2))
    expect_equal(axis_spacing_cm(hd), 2)

  })

  test_that("re-configuring an object from an earlier version drops its covariates column", {

    hd <- make_single_response_hd()

    ## configure() writes a fresh grid, so a covariates column an earlier
    ## version wrote does not survive it.
    old <- quiet_configure(hd)
    old$config$configs$covariates <- NA_character_

    expect_false("covariates" %in% names(quiet_configure(old)$config$configs))

  })

})


## ===========================================================================
## 5. Reconfiguration tests
## ===========================================================================

describe("configure() tune_ranges", {

  test_that("records horizons' default ranges with the given ones over them, sorted, and the constructor's default is the table", {

    hd <- make_single_response_hd()

    expect_identical(quiet_configure(hd)$config$tuning$ranges,
                     list(committees = c(1, 25), num_comp = c(1, 30)))
    expect_identical(new_horizons_data()$config$tuning$ranges, merge_ranges(NULL))

    got <- quiet_configure(hd, tune_ranges = list(mtry = c(2L, 50L), committees = c(1, 8)))
    expect_identical(got$config$tuning$ranges,
                     list(committees = c(1, 8), mtry = c(2, 50), num_comp = c(1, 30)))

    ## In dials' units: a log-scale parameter's range in log10
    got <- quiet_configure(hd, models = "xgboost", tune_ranges = list(learn_rate = c(-3, -1)))
    expect_identical(got$config$tuning$ranges$learn_rate, c(-3, -1))

    ## An empty list gives no range of its own, and the defaults stand
    expect_no_error(got <- quiet_configure(hd, tune_ranges = list()))
    expect_identical(got$config$tuning$ranges,
                     list(committees = c(1, 25), num_comp = c(1, 30)))

  })

  test_that("refuses ranges it cannot search, naming each, as an input error", {

    hd  <- make_single_response_hd()
    bad <- list(
      list(models = "cubist", tune_ranges = list(commitees = c(1, 8))),
      list(models = "cubist", tune_ranges = list(mtry = c(1, 8))),
      list(tune_ranges = c(committees = 8)),
      list(tune_ranges = list(c(1, 8))),
      list(tune_ranges = list(committees = c(1, 8), committees = c(2, 9))),
      list(tune_ranges = list(committees = c(1, 8, 9))),
      list(tune_ranges = list(committees = c(NA, 8))),
      list(tune_ranges = list(num_comp = c(1, Inf))),
      list(tune_ranges = list(committees = c(8, 8))),
      ## A count the data bound, starting below 1: every plsr count fails at
      ## 0, and ranger reads mtry = 0 as its default
      list(models = "plsr", tune_ranges = list(num_comp = c(0, 20))),
      list(models = "rf", tune_ranges = list(mtry = c(-1, 50))),
      ## and a network of no hidden units, which has no hidden layer
      list(models = "mlp", tune_ranges = list(hidden_units = c(0, 5)))
    )

    said <- vapply(bad, function(args) {
      err <- expect_error(do.call(configure, c(list(hd, verbose = FALSE), args)),
                          class = "horizons_error_input")
      conditionMessage(err)
    }, character(1))

    expect_snapshot(writeLines(said, sep = "\n\n"))

  })

  test_that("refuses a range written with braces as an input error, showing them as written", {

    ## The findings are rendered text, so a brace in one is shown, not read
    ## as a cli template
    err <- expect_error(configure(make_single_response_hd(), verbose = FALSE,
                                  tune_ranges = list(committees = "{1, 50}")),
                        class = "horizons_error_input")
    expect_match(conditionMessage(err), "{1, 50}", fixed = TRUE)
    expect_match(err$findings, "committees must be two finite numbers", fixed = TRUE)

  })

  test_that("refuses a fractional bound on a whole-number parameter, in dials' words, where the engine is installed", {

    skip_if_not_installed("Cubist")

    err <- expect_error(configure(make_single_response_hd(), verbose = FALSE,
                                  tune_ranges = list(committees = c(1.5, 25))),
                        class = "horizons_error_input")
    expect_match(conditionMessage(err), "committees.* is not a range of cubist's .*committees")

  })

})


describe("configure() max_weights", {

  test_that("records the weight budget as a double, 10000 by default and in the constructor, Inf for none", {

    hd <- make_single_response_hd()

    expect_identical(quiet_configure(hd)$config$tuning$max_weights, 10000)
    expect_identical(new_horizons_data()$config$tuning$max_weights, DEFAULT_MAX_WEIGHTS)
    expect_identical(quiet_configure(hd, models = "mlp", max_weights = 20L)$config$tuning$max_weights, 20)
    expect_identical(quiet_configure(hd, models = "mlp", max_weights = Inf)$config$tuning$max_weights, Inf)

    ## configure()'s default is the package's constant, which the runners
    ## and the constructor take
    expect_identical(formals(configure)$max_weights, DEFAULT_MAX_WEIGHTS)

  })

  test_that("shows a weight budget other than the default on its Tuning line", {

    hd   <- make_single_response_hd()
    line <- function(...) {
      out <- utils::capture.output(configure(hd, models = "mlp", verbose = TRUE, ...))
      grep("Tuning:", out, value = TRUE, fixed = TRUE)
    }

    expect_match(line(max_weights = 40000), "at most 40000 weights a network", fixed = TRUE)
    expect_match(line(max_weights = Inf), "no weight budget", fixed = TRUE)
    expect_false(grepl("weight", line(), fixed = TRUE))

  })

  test_that("refuses a budget that is not a whole number of at least 1, or Inf, as an input error", {

    hd <- make_single_response_hd()

    for (bad in list(0, 0.5, 10000.5, -Inf, NA_real_, "10000", c(10, 20), NULL)) {
      expect_error(configure(hd, models = "mlp", verbose = FALSE, max_weights = bad), "max_weights",
                   class = "horizons_error_input", label = deparse(bad))
    }

  })

})


describe("configure() reconfiguration", {

  test_that("calling configure() twice overwrites cleanly", {

    hd <- make_single_response_hd()
    r1 <- quiet_configure(hd, models = c("rf", "cubist"))

    expect_equal(r1$config$n_configs, 2)

    r2 <- quiet_configure(r1, models = "plsr")

    expect_equal(r2$config$n_configs, 1)
    expect_equal(r2$config$configs$model, "plsr")

  })

  test_that("previous outcome reverts to 'response' before new promotion", {

    hd <- make_multi_response_hd()
    r1 <- quiet_configure(hd, outcome = "SOC")

    ## SOC is outcome after first configure
    expect_equal(
      r1$data$role_map$role[r1$data$role_map$variable == "SOC"],
      "outcome"
    )

    r2 <- quiet_configure(r1, outcome = "pH")

    ## SOC reverted, pH is now outcome
    expect_equal(
      r2$data$role_map$role[r2$data$role_map$variable == "SOC"],
      "response"
    )
    expect_equal(
      r2$data$role_map$role[r2$data$role_map$variable == "pH"],
      "outcome"
    )

  })

  test_that("re-configuring reports a replaced configuration, and warns only when it discards an evaluation or a fit", {

    hd <- make_single_response_hd()
    r1 <- quiet_configure(hd)

    ## A configuration alone: what was asked for, so a note and a tree line
    expect_no_warning(r2 <- configure(r1))
    row <- r2$log[r2$log$verb == "configure", ]
    expect_identical(row$type, "note")
    expect_identical(row$message, "Replaced the previous configuration.")
    expect_output(configure(r1, verbose = TRUE), "Replaced the previous configuration", fixed = TRUE)

    ## A validation is cleared with the configuration, and the note says so,
    ## with the response-trim request when there was one
    vd <- r1
    vd$validation$timestamp <- Sys.time()
    row <- configure(vd)$log
    expect_identical(row$message[row$verb == "configure"],
                     "Replaced the previous configuration. Cleared the validation; run `validate()` again.")
    vd$validation$outliers$response_trim <- list(outcome = "SOC", method = "iqr", threshold = 1.5)
    row <- configure(vd)$log
    expect_match(row$message[row$verb == "configure"],
                 "Cleared the validation, with its response-trim request; run `validate()` again.", fixed = TRUE)

    ## An evaluation and a fit are runs the user loses, so they are warned,
    ## by name, after being written to the log
    ev <- r1
    ev$evaluation$results <- tibble::tibble(config_id = "cfg_a")
    ev$models$workflows   <- list(cfg_a = "a fitted workflow")

    w <- expect_warning(r3 <- configure(ev),
                        "Re-configuring discarded evaluation results and fitted models", fixed = TRUE,
                        class = "horizons_warning_input")
    row <- r3$log[r3$log$verb == "configure", ]
    expect_identical(row$topic, "input")
    expect_identical(w$log, row)
    expect_null(r3$evaluation$results)

    ## An ensemble is named with them
    en <- ev
    en$ensemble$method <- "weighted"
    expect_warning(configure(en),
                   "Re-configuring discarded evaluation results, fitted models, and an ensemble", fixed = TRUE,
                   class = "horizons_warning_input")

  })

})


## ===========================================================================
## 6. CLI output tests
## ===========================================================================

describe("configure() CLI output", {

  test_that("is quiet under horizons.verbose = FALSE, prints when asked, and checks verbose", {

    hd <- make_single_response_hd()

    withr::local_options(horizons.verbose = FALSE)
    expect_silent(configure(hd, models = "rf"))
    expect_output(configure(hd, models = "rf", verbose = TRUE), "Configuring pipelines")

    withr::local_options(horizons.verbose = TRUE)
    expect_output(configure(hd, models = "rf"), "Configuring pipelines")

    expect_error(configure(hd, verbose = "yes"),
                 "`verbose` must be `TRUE` or `FALSE`", fixed = TRUE,
                 class = "horizons_error_input")

  })

  test_that("prints the outcome, models, tuning, recipe settings and config count, with the PCA threshold only when PCA runs", {

    hd <- make_single_response_hd()

    ## The window's width in cm-1 is read from the axis. The fixture's
    ## predictors are 1 cm-1 apart, where the width equals the window in
    ## points, so they are renamed 4 cm-1 apart and the printed width shows
    ## the conversion.
    old <- c("600", "601", "602")
    new <- paste0("wn_", c(600, 604, 608))
    names(hd$data$analysis)[match(old, names(hd$data$analysis))] <- new
    hd$data$role_map$variable[match(old, hd$data$role_map$variable)] <- new

    expect_snapshot({
      result <- configure(hd, models = c("rf", "cubist"), verbose = TRUE)
      result <- configure(hd, sg_window = 11L, verbose = TRUE)
      result <- configure(hd, feature_selection = "pca", pca_threshold = 0.9, verbose = TRUE)
    })

  })

})


## ===========================================================================
## 7. Edge case tests
## ===========================================================================

describe("configure() edge cases", {

  test_that("all defaults (only outcome specified) -> 3 configs (rf, cubist, plsr)", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd)

    expect_equal(result$config$n_configs, 3)
    expect_true(all(c("rf", "cubist", "plsr") %in% result$config$configs$model))

  })

  test_that("tuning param boundaries: cv_folds = 2, grid_size = 1, no Bayesian search at either stage", {

    ## A grid of one is valid only with no Bayesian search to start from it
    ## (#209), so both iteration counts are 0.
    hd     <- make_single_response_hd()
    result <- quiet_configure(hd,
                              cv_folds            = 2L,
                              grid_size           = 1L,
                              bayesian_iter       = 0L,
                              final_bayesian_iter = 0L)

    expect_equal(result$config$tuning$cv_folds, 2L)
    expect_equal(result$config$tuning$grid_size, 1L)
    expect_equal(result$config$tuning$bayesian_iter, 0L)
    expect_equal(result$config$tuning$final_bayesian_iter, 0L)

  })

  test_that("duplicated axis values are deduplicated", {

    hd     <- make_single_response_hd()
    result <- quiet_configure(hd, models = c("rf", "rf"))

    ## tidyr::crossing deduplicates, so should get 1 rf row (times default axes)
    rf_count <- sum(result$config$configs$model == "rf")

    ## With defaults: 1 model x 1 transform x 1 preproc x 1 fs = 1
    expect_equal(rf_count, 1)

  })

})


## ---------------------------------------------------------------------------
## Stored counts and the promotion the reconfigure gives back
## ---------------------------------------------------------------------------

describe("configure() and the object contract", {

  test_that("configure() recounts n_responses after promoting the outcome, so the object survives the validator the next verb runs", {

    ## configure() |> standardize() is the chain that used to abort.
    ## Arrange — two responses, one of which is about to become the outcome
    fx <- make_select_fixture(n_pool = 40)

    expect_identical(fx$pool$data$n_responses, 2L)

    ## Act
    result <- quiet_configure(fx$pool, outcome = "clay")

    ## Assert — the stored count follows the role map, so the next verb's
    ## validator does not abort on a legal chain
    expect_identical(result$data$n_responses, 1L)
    expect_identical(
      result$data$n_responses,
      sum(result$data$role_map$role == "response")
    )
    expect_no_error(validate_horizons_data(result))

    ## And again after the outcome moves
    again <- quiet_configure(result, outcome = "oc")

    expect_identical(again$data$n_responses, 1L)
    expect_no_error(validate_horizons_data(again))

  })


  test_that("reconfiguring drops every promotion the object had earned", {

    ## Arrange — a configured object dressed as a fitted one
    fx  <- make_select_fixture(n_pool = 40)
    obj <- quiet_configure(fx$pool, outcome = "clay")

    obj$evaluation$results      <- tibble::tibble(config_id = "cfg_a")
    obj$evaluation$best_config  <- "cfg_a"
    obj$evaluation$split        <- "an rsplit"
    obj$models$workflows        <- list(cfg_a = "a fitted workflow")
    obj$models$n_models         <- 1L
    obj$models$cv_predictions   <- tibble::tibble(.row = 1L, sample_id = "P001", .pred = 1)
    obj$models$predictor_schema <- c("wn_4000")
    obj$ensemble$method         <- "weighted"

    ## Keys the old hand-kept clear list missed (#70)
    obj$evaluation$rank_metric  <- "rpd"
    obj$evaluation$n_train      <- 30L
    obj$evaluation$runtime_secs <- 1
    obj$models$results          <- tibble::tibble(config_id = "cfg_a")
    obj$models$uq               <- list(cfg_a = list(quantile_model = "a UQ bundle"))
    obj$models$ad               <- list(cfg_a = list(centroid = 1))
    obj$ensemble$model          <- "a trained meta-learner"

    class(obj) <- c("horizons_fit", "horizons_eval", "horizons_data", "list")

    ## Act
    result <- quiet_configure(obj, outcome = "oc")

    ## Assert — the slots and the class are both claims about state that the
    ## new outcome has invalidated, so all three slots are back to the
    ## constructor's shape, key for key
    blank <- new_horizons_data()

    expect_identical(result$evaluation, blank$evaluation)
    expect_identical(result$models,     blank$models)
    expect_identical(result$ensemble,   blank$ensemble)
    expect_false(has_uq(result))

    expect_identical(class(result), c("horizons_data", "list"))
    expect_identical(promoted_state(result), character())
    expect_no_error(validate_horizons_data(result))

  })


  test_that("reconfiguring clears the validation verdict and keeps the removal record (#70)", {

    ## Arrange — a configured object that validate() has judged, with one
    ## outlier removed (P099 is no longer in the analysis table)
    fx  <- make_select_fixture(n_pool = 40)
    obj <- quiet_configure(fx$pool, outcome = "clay")

    removal <- list(removed_ids    = "P099",
                    removal_detail = tibble::tibble(sample_id = "P099", reason = "spectral"),
                    removed        = TRUE)

    obj$validation$passed                <- TRUE
    obj$validation$checks                <- tibble::tibble(check_id = "P001", status = "pass")
    obj$validation$timestamp             <- Sys.time()
    obj$validation$outliers$spectral_ids <- c("P099", "P012")
    obj$validation$outliers$response_ids <- "P007"
    obj$validation$outliers[names(removal)] <- removal

    ## Act
    result <- quiet_configure(obj, outcome = "oc")

    ## Assert — the verdict and the flags are for the old outcome; the rows
    ## that left are still gone
    blank <- new_horizons_data()

    expect_identical(names(result$validation), names(blank$validation))
    expect_identical(names(result$validation$outliers), names(blank$validation$outliers))

    expect_null(result$validation$passed)
    expect_null(result$validation$checks)
    expect_null(result$validation$timestamp)
    expect_null(result$validation$outliers$spectral_ids)
    expect_null(result$validation$outliers$response_ids)

    expect_identical(result$validation$outliers[names(removal)], removal)

  })


  test_that("reconfiguring a real ensemble() result resets it (#70)", {

    ## Arrange — the cached fit, through ensemble(). This used to abort in
    ## set_analysis(): the hand-kept clear list missed ensemble$model, which
    ## promoted_state() counts as promotion.
    fitted <- readRDS(test_path("fixtures", "ensemble_fit.rds"))
    ens    <- suppressWarnings(
      ensemble(fitted, method = "weighted", optimize = FALSE,
               compute_uq = FALSE)
    )

    ## The fixture was fitted without UQ bundles; carry one the way
    ## fit(compute_uq = TRUE) leaves it, or has_uq() is FALSE before and after.
    ens$models$uq <- stats::setNames(list(list(quantile_model = "a UQ bundle")),
                                     names(ens$models$workflows)[1])

    ## A removal validate() made before evaluate(), and a select_training()
    ## record. Both describe rows, not the outcome.
    removal <- list(removed_ids    = "sample_999",
                    removal_detail = tibble::tibble(sample_id = "sample_999", reason = "spectral"),
                    removed        = TRUE)

    ens$validation$outliers[names(removal)] <- removal
    ens$selection <- make_selection_record(pool_ids = ens$data$analysis$sample_id[1:10])

    expect_true(has_uq(ens))
    expect_true("an ensemble" %in% promoted_state(ens))

    ## Act
    result <- quiet_configure(ens)

    ## Assert
    expect_identical(class(result), c("horizons_data", "list"))
    expect_identical(promoted_state(result), character())
    expect_false(has_uq(result))

    blank <- new_horizons_data()

    expect_identical(result$evaluation, blank$evaluation)
    expect_identical(result$models,     blank$models)
    expect_identical(result$ensemble,   blank$ensemble)

    expect_identical(result$selection, ens$selection)
    expect_identical(result$validation$outliers[names(removal)], removal)
    expect_null(result$validation$passed)

    expect_no_error(validate_horizons_data(result))

  })


  test_that("evaluating a re-configured fit matches evaluating the plain object (#70)", {

    skip_unless_slow_tier()

    ## What the reset promises: nothing the clay fit earned leaks into the oc
    ## evaluation. elastic_net, because glmnet is in Imports, so the test
    ## needs no optional engine, and it is fast and bit-reproducible; cubist
    ## is not (#51).
    fx    <- make_select_fixture(n_pool = 60)
    plain <- fx$pool
    args  <- list(models = "elastic_net", grid_size = 2L, bayesian_iter = 0L,
                  final_bayesian_iter = 0L, cv_folds = 3L)

    run_configure <- function(x, outcome) do.call(quiet_configure, c(list(x, outcome = outcome), args))
    run_evaluate  <- function(x) suppressWarnings(evaluate(x, prune = FALSE, seed = 7L))

    fit_clay <- suppressWarnings(
      fit(run_evaluate(run_configure(plain, "clay")),
          n_best = 1L, compute_uq = FALSE, seed = 7L)
    )

    ## The fit really earned state for the reset to drop
    expect_s3_class(fit_clay, "horizons_fit")

    ## Re-configured, the fit is the plain object configured the same way,
    ## so nothing is left for the evaluation to read, but the log, which
    ## keeps what the fit reported, as a reset keeps it, and gains
    ## configure()'s warning naming what it discarded
    reconfigured <- run_configure(fit_clay, "oc")
    fresh        <- run_configure(plain, "oc")

    expect_identical(reconfigured$log[seq_len(nrow(fit_clay$log)), ], fit_clay$log)
    added <- reconfigured$log[-seq_len(nrow(fit_clay$log)), ]
    expect_identical(added$verb, "configure")
    expect_identical(added$topic, "input")

    reconfigured$log <- fresh$log
    expect_identical(reconfigured, fresh)

    via_fit   <- run_evaluate(run_configure(fit_clay, "oc"))
    via_plain <- run_evaluate(run_configure(plain, "oc"))

    ## Timing columns are the only thing allowed to differ
    untimed <- function(results) results[, setdiff(names(results), "runtime_secs")]

    expect_identical(via_fit$evaluation$split$in_id, via_plain$evaluation$split$in_id)
    expect_equal(untimed(via_fit$evaluation$results), untimed(via_plain$evaluation$results))
    expect_identical(via_fit$evaluation$best_config, via_plain$evaluation$best_config)
    expect_identical(via_fit$models, via_plain$models)

  })


  test_that("configure() warns when a selection was drawn for other properties", {

    ## Arrange — a select_training() record drawn for clay only
    obj <- make_selected_object()
    obj$selection$settings$properties <- "clay"

    global <- obj
    global$selection$settings$scope <- "global"

    ## Act
    to_oc     <- testthat::capture_warnings(utils::capture.output(configure(obj, outcome = "oc")))
    to_clay   <- testthat::capture_warnings(utils::capture.output(configure(obj, outcome = "clay")))
    global_oc <- testthat::capture_warnings(utils::capture.output(configure(global, outcome = "oc")))

    ## Assert — a global draw takes the whole pool, so there is nothing to lose
    expect_true(any(grepl("drawn by `select_training()` for clay, and oc is not one of them", to_oc,
                          fixed = TRUE)))
    expect_true(any(grepl("Re-run `select_training()` with oc among `properties`", to_oc, fixed = TRUE)))

    ## Raised once, after it was written to the object's log
    w <- expect_warning(res <- configure(obj, outcome = "oc"), class = "horizons_warning_input")
    expect_identical(w$log, res$log[res$log$verb == "configure", ])
    expect_false(any(grepl("select_training", to_clay)))
    expect_false(any(grepl("select_training", global_oc)))

  })


  test_that("configure() catches a corrupt input the verb itself never checks: an increasing axis or duplicate sample ids (#24)", {

    ## Arrange — an increasing wavenumber axis. configure() only touches
    ## role_map's outcome/response roles and the config$ fields; it never
    ## reads or reorders the predictor axis, so nothing about building the
    ## grid would catch this. The new end-of-verb validate_horizons_data()
    ## call (#24) is what catches it.
    hd <- make_single_response_hd()

    pred_rows <- which(hd$data$role_map$role == "predictor")
    hd$data$role_map[pred_rows, ] <- hd$data$role_map[rev(pred_rows), ]

    ## Act & Assert ------------------------------------------------------------

    expect_error(
      capture.output(configure(hd, models = "rf")),
      regexp = "strictly decreasing",
      class  = "horizons_error_validation"
    )

    ## Arrange — replicate scans that never went through average(). Duplicate
    ## sample_id is a legitimate, warned-about state before average() (see
    ## spectra()/parse_ids()/standardize()); by the time an object reaches
    ## configure() the full-stage validator treats the same condition as an
    ## error, since nothing downstream can collapse it.
    hd <- make_single_response_hd()
    hd$data$analysis$sample_id <- c("S001", "S001", "S003")

    ## Act & Assert ------------------------------------------------------------

    expect_error(
      capture.output(configure(hd, models = "rf")),
      regexp = "Duplicate.*sample_id",
      class  = "horizons_error_validation"
    )

  })

})
