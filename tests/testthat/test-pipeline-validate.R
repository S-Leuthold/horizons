## ---------------------------------------------------------------------------
## Tests for pipeline-validate.R: validate() function
## ---------------------------------------------------------------------------

library(testthat)
library(horizons)


## ---------------------------------------------------------------------------
## Helpers: Fixture factory + quiet wrapper
## ---------------------------------------------------------------------------

#' Create a post-configure() horizons_data object for validation testing
#'
#' Default (n=100, 50 predictors, varied outcome) passes all checks cleanly.
#' Override parameters to create specific failure conditions.
#'
#' @param n_samples Number of samples (default 100)
#' @param n_predictors Number of spectral predictor columns (default 50)
#' @param outcome_name Name of outcome variable (default "SOC")
#' @param outcome_values Override outcome vector (length must match n_samples)
#' @param has_outcome Whether to include outcome (default TRUE)
#' @param cv_folds CV folds for tuning config (default 5L)
#' @param constant_cols Integer indices of predictors to make constant (0-var)
#' @param has_config Whether config$configs is non-NULL (default TRUE)
#'
#' @return horizons_data object ready for validate()
#' @noRd
make_configured_hd <- function(n_samples      = 100L,
                               n_predictors   = 50L,
                               outcome_name   = "SOC",
                               outcome_values = NULL,
                               has_outcome    = TRUE,
                               cv_folds       = 5L,
                               constant_cols  = integer(0),
                               has_config     = TRUE) {

  set.seed(42)

  ## Build sample IDs
  sample_ids <- sprintf("S%03d", seq_len(n_samples))

  ## Build predictor matrix (rnorm, varied). Decreasing wavenumber order:
  ## validate_horizons_data() (invariant I2) requires it, and validate() now
  ## calls it at the end of every run.
  wn_names <- as.character(seq(600 + n_predictors - 1, 600, by = -1))
  pred_mat <- matrix(stats::rnorm(n_samples * n_predictors, mean = 0.3, sd = 0.1),
                     nrow    = n_samples,
                     ncol    = n_predictors)
  colnames(pred_mat) <- wn_names

  ## Make constant columns if requested
  for (idx in constant_cols) {

    if (idx <= n_predictors) {

      pred_mat[, idx] <- 1.0

    }

  }

  ## Build analysis tibble
  analysis <- tibble::as_tibble(pred_mat)
  analysis <- tibble::add_column(analysis, sample_id = sample_ids, .before = 1)

  ## Build role_map
  role_map <- tibble::tibble(
    variable = c("sample_id", wn_names),
    role     = c("id", rep("predictor", n_predictors))
  )

  ## Add outcome if requested
  if (has_outcome) {

    if (is.null(outcome_values)) {

      outcome_values <- stats::rnorm(n_samples, mean = 15, sd = 5)

    }

    analysis[[outcome_name]] <- outcome_values

    role_map <- rbind(role_map, tibble::tibble(
      variable = outcome_name,
      role     = "outcome"
    ))

  }

  ## Build config section
  if (has_config) {

    configs <- tibble::tibble(
      config_id         = "rf_raw_none_none_abc123",
      model             = "rf",
      transformation    = "none",
      preprocessing     = "raw",
      feature_selection = "none"
    )

  } else {

    configs <- NULL

  }

  ## Built from the constructor, so every key the contract declares arrives
  ## on its own; only what the tests set is written here.
  obj <- new_horizons_data(analysis = analysis, role_map = role_map)

  obj$config$configs          <- configs
  obj$config$n_configs        <- if (!is.null(configs)) nrow(configs)
  obj$config$tuning$cv_folds  <- cv_folds

  ## What configure() writes beside the grid, at its defaults
  if (has_config) {

    obj$config$recipe        <- list(sg_window     = DEFAULT_SG_WINDOW,
                                     pca_threshold = DEFAULT_PCA_THRESHOLD)
    obj$config$outcome_range <- DEFAULT_OUTCOME_RANGE

  }

  obj

}


#' Silently run validate() — suppresses CLI tree output and warnings
#' @noRd
quiet_validate <- function(...) {

  suppressWarnings(
    invisible(capture.output(
      result <- validate(...)
    ))
  )
  result

}


## ===========================================================================
## 1. Input validation tests
## ===========================================================================

describe("validate() input validation", {

  test_that("rejects non-horizons_data input", {

    expect_error(
      validate(data.frame(x = 1)),
      "`x` must be a horizons_data object, not a data frame.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects unconfigured object (config$configs is NULL)", {

    hd <- make_configured_hd(has_config = FALSE)

    expect_error(
      validate(hd),
      "Run `configure()` first.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects invalid remove_outliers value", {

    hd <- make_configured_hd()

    expect_error(
      validate(hd, remove_outliers = "both"),
      "Got `\"both\"`.", fixed = TRUE,
      class = "horizons_error_input"
    )

    expect_error(
      validate(hd, remove_outliers = 42),
      "`remove_outliers` must be `FALSE`, `TRUE`, \"spectral\" or \"response\".", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects invalid spectral_method", {

    hd <- make_configured_hd()

    expect_error(
      validate(hd, spectral_method = "robust"),
      "`spectral_method` must be one of \"mahalanobis\".", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects invalid response_method", {

    hd <- make_configured_hd()

    expect_error(
      validate(hd, response_method = "zscore"),
      "`response_method` must be one of \"iqr\".", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects spectral_threshold out of (0, 1)", {

    hd <- make_configured_hd()

    expect_error(
      validate(hd, spectral_threshold = -0.1),
      "`spectral_threshold` must be a single number between 0 and 1, exclusive.", fixed = TRUE,
      class = "horizons_error_input"
    )

    expect_error(
      validate(hd, spectral_threshold = 1.0),
      "`spectral_threshold` must be a single number between 0 and 1, exclusive.", fixed = TRUE,
      class = "horizons_error_input"
    )

    expect_error(
      validate(hd, spectral_threshold = NA),
      "`spectral_threshold` must be a single number between 0 and 1, exclusive.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("rejects non-positive response_threshold", {

    hd <- make_configured_hd()

    expect_error(
      validate(hd, response_threshold = 0),
      "`response_threshold` must be a single positive number.", fixed = TRUE,
      class = "horizons_error_input"
    )

    expect_error(
      validate(hd, response_threshold = -1),
      "`response_threshold` must be a single positive number.", fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  test_that("notes a re-validation, and replaces the checks rather than appending", {

    hd <- make_configured_hd()
    r1 <- quiet_validate(hd)

    ## What the user asked for: a note and a tree line, not a warning
    expect_no_warning(r2 <- validate(r1))
    row <- r2$log[r2$log$verb == "validate", ]
    expect_identical(row$type, "note")
    expect_identical(row$message, "Replaced the previous validation.")
    expect_output(validate(r1, verbose = TRUE), "Replaced the previous validation", fixed = TRUE)

    expect_equal(nrow(r2$validation$checks), nrow(r1$validation$checks))

  })

})


## ===========================================================================
## 2. Sample count checks (P001, P001b, P002)
## ===========================================================================

describe("validate() sample count checks", {

  ## P001 — Recommended sample count (n_total >= 50) ---------------------------

  test_that("P001 passes at boundary (n=50)", {

    result <- quiet_validate(make_configured_hd(n_samples = 50))

    p001 <- result$validation$checks[result$validation$checks$check_id == "P001", ]
    expect_equal(p001$status, "pass")

  })

  test_that("P001 fails below threshold (n=49)", {

    result <- quiet_validate(make_configured_hd(n_samples = 49))

    p001 <- result$validation$checks[result$validation$checks$check_id == "P001", ]
    expect_equal(p001$status, "fail")
    expect_equal(p001$severity, "WARNING")

  })

  ## P001b — CV feasibility (the training part has more rows than folds) ------

  test_that("P001b passes at the fold rule's boundary (8 rows, a training part of 6, folds=5)", {

    result <- quiet_validate(make_configured_hd(n_samples = 8, cv_folds = 5L))

    p001b <- result$validation$checks[result$validation$checks$check_id == "P001b", ]
    expect_equal(p001b$status, "pass")
    expect_identical(p001b$value, "6 training rows (need > 5)")
    expect_true(result$validation$passed)

  })

  test_that("P001b fails below the boundary (7 rows, a training part of 5, folds=5) -> passed=FALSE, and shows it", {

    out <- capture.output(result <- suppressWarnings(
      validate(make_configured_hd(n_samples = 7, cv_folds = 5L), verbose = TRUE)
    ))

    p001b <- result$validation$checks[result$validation$checks$check_id == "P001b", ]
    expect_equal(p001b$status, "fail")
    expect_equal(p001b$severity, "ERROR")
    expect_identical(p001b$value, "5 training rows (need > 5)")
    expect_false(result$validation$passed)
    expect_true(any(grepl("\u2717 CV feasibility: 5 training rows for 5 folds (need > 5)", out, fixed = TRUE)))

  })

  test_that("P001b and P002 count the training part without moving the session's random stream", {

    hd <- make_configured_hd(n_samples = 60, cv_folds = 5L)

    set.seed(11)
    quiet_validate(hd)
    after <- stats::runif(1)

    set.seed(11)
    expect_identical(stats::runif(1), after)

  })

  test_that("P001b fails when high NA reduces n_model below threshold", {

    ## 100 samples, 96% NA → n_model = 4, cv_folds = 5 → 4 < 10 → fail
    outcome_vals <- c(stats::rnorm(4, 15, 5), rep(NA, 96))
    result <- quiet_validate(make_configured_hd(
      n_samples      = 100,
      outcome_values = outcome_vals,
      cv_folds       = 5L
    ))

    p001b <- result$validation$checks[result$validation$checks$check_id == "P001b", ]
    expect_equal(p001b$status, "fail")
    expect_false(result$validation$passed)

  })

  ## P002 — Samples per fold ---------------------------------------------------

  test_that("P002 passes with 10+ samples per fold", {

    result <- quiet_validate(make_configured_hd(n_samples = 100, cv_folds = 5L))

    p002 <- result$validation$checks[result$validation$checks$check_id == "P002", ]
    expect_equal(p002$status, "pass")

  })

  test_that("P002 fails below 10 per fold", {

    ## n=49, folds=5 → a training part of 39, 7 per fold → fail
    result <- quiet_validate(make_configured_hd(n_samples = 49, cv_folds = 5L))

    p002 <- result$validation$checks[result$validation$checks$check_id == "P002", ]
    expect_equal(p002$status, "fail")
    expect_equal(p002$severity, "WARNING")

  })

  test_that("P002 divides the training part into folds, not every row", {

    ## 55 rows are 11 a fold over all of them, but the split's training part
    ## of 43 gives folds of 8
    result <- quiet_validate(make_configured_hd(n_samples = 55, cv_folds = 5L))

    p002 <- result$validation$checks[result$validation$checks$check_id == "P002", ]
    expect_equal(p002$status, "fail")
    expect_identical(p002$value, "~8")

  })

})


## ===========================================================================
## 2b. The sample-size verdict agrees with evaluate()'s door
## ===========================================================================

describe("validate()'s sample-size checks and evaluate()'s fold rule", {

  ## What evaluate() does with the object at its door: "refused" when the fold
  ## rule refuses it, else the rows of its smallest assessment fold, read
  ## where it decides whether to warn (no configuration is tuned)
  evaluate_door <- function(obj) {

    real_small_folds <- log_small_folds
    seen <- NULL

    local_mocked_bindings(
      log_small_folds = function(collector, folds) {
        seen <<- real_small_folds(collector, folds)
        stop("past the door")
      },
      evaluate_single_config = function(...) stop("a configuration ran")
    )

    ### Only the fold rule's refusal counts; any other is an error here
    fold_rule <- "cross-validation needs more training rows than folds"

    refused <- tryCatch({
      suppressWarnings(evaluate(obj, seed = 42L))
      FALSE
    }, horizons_error_input = function(e) {
      if (grepl(fold_rule, gsub("\\s+", " ", conditionMessage(e)), fixed = TRUE)) TRUE else stop(e)
    }, error = function(e) if (identical(conditionMessage(e), "past the door")) FALSE else stop(e))

    if (refused) "refused" else seen

  }

  verdict <- function(obj) {

    checks <- quiet_validate(obj)$validation$checks
    stats::setNames(checks$status, checks$check_id)

  }

  ## Flag rows as standardize() does
  flag <- function(obj, rows) {

    obj$data$analysis$.flag <- ifelse(seq_len(nrow(obj$data$analysis)) %in% rows,
                                      "standardize", NA_character_)
    obj$data$role_map <- tibble::add_row(obj$data$role_map, variable = ".flag", role = "meta")
    obj

  }

  it("passes 8 rows at 5 folds, which evaluate() runs", {

    obj <- make_eval_object(n = 8)
    obj$config$tuning$cv_folds <- 5L

    expect_identical(verdict(obj)[["P001b"]], "pass")
    expect_type(evaluate_door(obj), "integer")

  })

  it("fails 20 rows of which 16 are flagged at 5 folds, which evaluate() refuses", {

    obj <- flag(make_eval_object(n = 20), rows = 1:16)
    obj$config$tuning$cv_folds <- 5L

    expect_identical(verdict(obj)[["P001b"]], "fail")
    expect_identical(evaluate_door(obj), "refused")

  })

  it("fails one modelled row, a training part of none, which evaluate() refuses by the same rule", {

    obj <- make_eval_object(n = 10)
    obj$config$tuning$cv_folds <- 5L
    obj$data$analysis$SOC[-1] <- NA_real_

    checks <- quiet_validate(obj)$validation$checks

    expect_identical(checks$value[checks$check_id == "P001b"], "0 training rows (need > 5)")
    expect_identical(verdict(obj)[["P001b"]], "fail")
    expect_identical(evaluate_door(obj), "refused")

  })

  it("warns of small folds where evaluate() warns, on the training part's folds", {

    ## 55 rows: folds of 8 or fewer, so both warn; 80: folds of 12, neither
    for (n in c(55L, 80L)) {

      obj <- make_eval_object(n = n)
      obj$config$tuning$cv_folds <- 5L

      smallest <- evaluate_door(obj)

      expect_identical(smallest < SMALL_FOLD_ROWS, n == 55L, info = n)
      expect_identical(verdict(obj)[["P002"]] == "pass", smallest >= SMALL_FOLD_ROWS, info = n)

    }

  })

  ## Spectra far from the rest, which the spectral screen removes
  with_spectral_outliers <- function(obj, rows) {

    pred <- obj$data$role_map$variable[obj$data$role_map$role == "predictor"]
    obj$data$analysis[rows, pred] <- obj$data$analysis[rows, pred] * 50
    obj

  }

  it("scores the fold rule on the rows its spectral removal leaves, which evaluate() refuses", {

    ## 8 rows give a training part of 6, which passes; the 6 left give 4
    obj <- with_spectral_outliers(make_eval_object(n = 8), rows = 1:2)
    obj$config$tuning$cv_folds <- 5L

    out <- capture.output(v <- suppressWarnings(
      validate(obj, remove_outliers = "spectral", spectral_threshold = 0.5, verbose = TRUE)
    ))
    p001b <- v$validation$checks[v$validation$checks$check_id == "P001b", ]

    expect_identical(verdict(obj)[["P001b"]], "pass")
    expect_setequal(v$validation$outliers$removed_ids, c("S001", "S002"))
    expect_identical(p001b$status, "fail")
    expect_identical(p001b$value, "4 training rows (need > 5)")
    expect_false(v$validation$passed)
    expect_true(any(grepl("Samples: 6 (", out, fixed = TRUE)))
    expect_identical(evaluate_door(v), "refused")

  })

  it("warns of small folds on the rows its spectral removal leaves, where evaluate() warns", {

    ## 65 rows give a training part of 50, folds of 10; the 63 left give 48,
    ## folds of 9
    obj <- with_spectral_outliers(make_eval_object(n = 65), rows = 1:2)
    obj$config$tuning$cv_folds <- 5L

    v    <- quiet_validate(obj, remove_outliers = "spectral")
    p002 <- v$validation$checks[v$validation$checks$check_id == "P002", ]

    expect_identical(verdict(obj)[["P002"]], "pass")
    expect_setequal(v$validation$outliers$removed_ids, c("S001", "S002"))
    expect_identical(p002$status, "fail")
    expect_identical(p002$value, "~9")
    expect_lt(evaluate_door(v), SMALL_FOLD_ROWS)

  })

})


## ===========================================================================
## 3. Outcome checks (P003, P004, gating)
## ===========================================================================

describe("validate() outcome checks", {

  ## Gating behavior -----------------------------------------------------------

  test_that("refuses at its door a configured object with no outcome role", {

    ## configure() always assigns one, so the object was edited by hand
    hd  <- make_configured_hd(has_outcome = FALSE)
    err <- expect_error(quiet_validate(hd), class = "horizons_error_validation")

    expect_true(any(grepl("configured but has no outcome role", err$findings, fixed = TRUE)))

  })

  ## P003 — Outcome variance ---------------------------------------------------

  test_that("P003 passes with normal variance", {

    result <- quiet_validate(make_configured_hd())

    p003 <- result$validation$checks[result$validation$checks$check_id == "P003", ]
    expect_equal(p003$status, "pass")

    ## The variance, to four significant digits, as the tree prints it
    expect_identical(p003$value, "26.61")

  })

  test_that("P003 fails with constant outcome -> passed=FALSE", {

    result <- quiet_validate(make_configured_hd(
      outcome_values = rep(5.0, 100)
    ))

    p003 <- result$validation$checks[result$validation$checks$check_id == "P003", ]
    expect_equal(p003$status, "fail")
    expect_equal(p003$severity, "ERROR")
    expect_false(result$validation$passed)

  })

  test_that("P003 computes variance on non-NA values only", {

    ## 3 varied values + 97 NAs → var of the 3 is > 0 → pass
    outcome_vals <- c(1, 5, 10, rep(NA, 97))
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    p003 <- result$validation$checks[result$validation$checks$check_id == "P003", ]
    expect_equal(p003$status, "pass")

  })

  test_that("P003 fails when only 1 non-NA value (var undefined)", {

    outcome_vals <- c(5.0, rep(NA, 99))
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    p003 <- result$validation$checks[result$validation$checks$check_id == "P003", ]
    expect_equal(p003$status, "fail")

  })

  test_that("P003 reads the rows a spectral removal leaves, which evaluate() refuses as constant", {

    ## The one row with another value is a spectral outlier
    hd <- make_configured_hd(outcome_values = c(9, rep(5, 99)))
    hd$data$analysis[1, 2:51] <- 100 * hd$data$analysis[1, 2:51]

    result <- quiet_validate(hd, remove_outliers = "spectral")
    p003   <- result$validation$checks[result$validation$checks$check_id == "P003", ]

    expect_true("S001" %in% result$validation$outliers$removed_ids)
    expect_identical(p003$status, "fail")
    expect_false(result$validation$passed)
    expect_error(suppressWarnings(evaluate(result, seed = 42L)),
                 class = "horizons_error_input", regexp = "zero variance")

  })

  ## P004 — Outcome NA proportion ----------------------------------------------

  test_that("P004 passes at threshold (20% NA)", {

    outcome_vals <- c(stats::rnorm(80, 15, 5), rep(NA, 20))
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    p004 <- result$validation$checks[result$validation$checks$check_id == "P004", ]
    expect_equal(p004$status, "pass")
    expect_identical(p004$value, "20/100 (20%)")

  })

  test_that("P004 fails above threshold (25% NA)", {

    outcome_vals <- c(stats::rnorm(75, 15, 5), rep(NA, 25))
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    p004 <- result$validation$checks[result$validation$checks$check_id == "P004", ]
    expect_equal(p004$status, "fail")
    expect_equal(p004$severity, "WARNING")

  })

  test_that("P004 fails with 100% NA", {

    outcome_vals <- rep(NA_real_, 100)
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    p004 <- result$validation$checks[result$validation$checks$check_id == "P004", ]
    expect_equal(p004$status, "fail")

  })

})


## ===========================================================================
## 4. Predictor checks (P007)
## ===========================================================================

describe("validate() predictor checks", {

  test_that("P007 flags constant predictor columns", {

    result <- quiet_validate(make_configured_hd(constant_cols = c(1L, 2L, 3L)))

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    expect_equal(p007$status, "fail")
    expect_equal(p007$severity, "WARNING")
    expect_equal(p007$value, "3")

  })

  test_that("P007 flags predictor with var < 1e-10 but not var = 1e-9", {

    hd <- make_configured_hd()

    ## Make one predictor with variance < 1e-10 (effectively constant)
    hd$data$analysis[["600"]] <- 1.0 + seq_len(100) * 1e-12

    ## Make another predictor with variance ~ 1e-9 (just above threshold)
    hd$data$analysis[["601"]] <- 1.0 + seq_len(100) * 1e-6

    result <- quiet_validate(hd)

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    ## Only "600" should be flagged, not "601"
    expect_equal(p007$value, "1")

  })

  test_that("P007 only checks predictor columns, not outcome or id", {

    ## Create fixture where outcome is constant but predictors vary
    result <- quiet_validate(make_configured_hd(
      outcome_values = rep(5.0, 100)
    ))

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    ## P007 should pass — constant outcome doesn't affect predictor check
    expect_equal(p007$status, "pass")

  })

})


## ===========================================================================
## 4b. Cubist feasibility check (P010)
## ===========================================================================

describe("validate() cubist feasibility check (P010)", {

  test_that("P010 fires for cubist + feature_selection = 'none' above the cell threshold", {

    hd <- make_configured_hd()
    hd$config$configs$model             <- "cubist"
    hd$config$configs$feature_selection <- "none"

    ## Lower CUBIST_MAX_CELLS so the default fixture's 100 x 50 = 5,000 cells
    ## trips it without building a library-scale matrix.
    local_mocked_bindings(CUBIST_MAX_CELLS = 100, .package = "horizons")

    ## Reported in the check and the tree, not warned
    expect_no_warning(result <- validate(hd))
    expect_output(validate(hd, verbose = TRUE), "Cubist feasibility: 100 x 50 cells, 1 config(s) flagged",
                  fixed = TRUE)

    p010 <- result$validation$checks[result$validation$checks$check_id == "P010", ]
    expect_equal(p010$status, "fail")
    expect_equal(p010$severity, "WARNING")
    expect_equal(p010$value, "1 config(s); 100 x 50 = 5,000 cells")

  })

  test_that("P010 does not fire with feature_selection = 'pca'", {

    hd <- make_configured_hd()
    hd$config$configs$model             <- "cubist"
    hd$config$configs$feature_selection <- "pca"

    local_mocked_bindings(CUBIST_MAX_CELLS = 100, .package = "horizons")

    expect_no_warning(capture.output(result <- validate(hd)))

    p010 <- result$validation$checks[result$validation$checks$check_id == "P010", ]
    expect_equal(p010$status, "pass")

  })

  test_that("P010 does not fire below the cell threshold", {

    hd <- make_configured_hd()
    hd$config$configs$model             <- "cubist"
    hd$config$configs$feature_selection <- "none"
    ## Default CUBIST_MAX_CELLS (2e6) is far above 100 x 50 = 5,000 cells.

    expect_no_warning(capture.output(result <- validate(hd)))

    p010 <- result$validation$checks[result$validation$checks$check_id == "P010", ]
    expect_equal(p010$status, "pass")

  })

  test_that("P010 does not fire for non-cubist models even above the threshold", {

    hd <- make_configured_hd()
    hd$config$configs$model             <- "rf"
    hd$config$configs$feature_selection <- "none"

    local_mocked_bindings(CUBIST_MAX_CELLS = 100, .package = "horizons")

    expect_no_warning(capture.output(result <- validate(hd)))

    p010 <- result$validation$checks[result$validation$checks$check_id == "P010", ]
    expect_equal(p010$status, "pass")

  })

  test_that("P010 counts only the affected configs, and warns nothing", {

    hd <- make_configured_hd()
    hd$config$configs <- tibble::tibble(
      config_id         = c("cubist_raw_none_none_ab12cd", "rf_raw_none_none_ef34gh"),
      model             = c("cubist", "rf"),
      transformation    = "none",
      preprocessing     = "raw",
      feature_selection = "none"
    )

    local_mocked_bindings(CUBIST_MAX_CELLS = 100, .package = "horizons")

    ## The report is the advice; nothing is raised (the Cubist warning went)
    expect_no_warning(result <- validate(hd))

    p010 <- result$validation$checks[result$validation$checks$check_id == "P010", ]
    expect_equal(p010$value, "1 config(s); 100 x 50 = 5,000 cells")

  })

})


## ===========================================================================
## 4c. No Savitzky-Golay window across a gap in the axis (P011)
## ===========================================================================

describe("validate() window method across a gap (P011)", {

  ## 50 bands 1 cm-1 apart less the 31 from 640 to 610: one gap of 32 cm-1,
  ## over three times the spacing and over 30 cm-1
  gapped <- delete_axis_columns(make_configured_hd(), as.character(640:610))

  p011 <- function(result) result$validation$checks[result$validation$checks$check_id == "P011", ]

  test_that("P011 fails as an ERROR when the grid runs a window method on an axis with a gap, as evaluate() and fit() refuse", {

    hd <- gapped
    hd$config$configs$preprocessing <- "deriv1"

    expect_output(result <- suppressWarnings(validate(hd, verbose = TRUE)),
                  "Window across a gap: deriv1 on an axis with 1 gap", fixed = TRUE)

    check <- p011(result)
    expect_equal(check$status, "fail")
    expect_equal(check$severity, "ERROR")
    expect_equal(check$value, "1 gap(s) in the axis; window methods: deriv1")
    expect_false(result$validation$passed)

    ## The door both verbs share refuses the same object
    expect_error(check_window_gaps(hd), class = "horizons_error_input")

  })

  test_that("P011 passes on the same axis when the grid runs raw and snv only", {

    hd <- gapped
    hd$config$configs <- rbind(hd$config$configs, hd$config$configs)
    hd$config$configs$config_id     <- c("rf_raw_none_none_abc123", "rf_snv_none_none_def456")
    hd$config$configs$preprocessing <- c("raw", "snv")
    hd$config$n_configs             <- 2L

    check <- p011(quiet_validate(hd))

    expect_equal(check$status, "pass")
    expect_equal(check$value, "1 gap(s) in the axis; window methods: none")

  })

  test_that("P011 passes with a window method on an axis with no gap", {

    hd <- make_configured_hd()
    hd$config$configs$preprocessing <- "snv_deriv2"

    check <- p011(quiet_validate(hd))

    expect_equal(check$status, "pass")
    expect_equal(check$value, "0 gap(s) in the axis; window methods: snv_deriv2")

  })

})


## ===========================================================================
## 5. Spectral outlier detection (P005)
## ===========================================================================

describe("validate() spectral outlier detection", {

  test_that("P005 compares each distance with its exact in-sample reference, which can flag where chi-squared cannot (#227)", {

    ## Clean noise, 100 x 50: 47 components are kept, and chi-squared's
    ## 97.5% point lies above every distance, so it could never flag
    hd     <- make_configured_hd()
    result <- quiet_validate(hd)

    pred   <- as.matrix(hd$data$analysis[, -c(1, ncol(hd$data$analysis))])
    pca    <- stats::prcomp(pred, scale. = TRUE)
    n      <- nrow(pred)
    k      <- min(which(cumsum(pca$sdev^2) / sum(pca$sdev^2) >= 0.99)[1], n - 2, 50)
    scores <- pca$x[, 1:k, drop = FALSE]
    d      <- stats::mahalanobis(scores, colMeans(scores), stats::cov(scores))

    exact  <- (n - 1)^2 / n * stats::qbeta(0.975, k / 2, (n - k - 1) / 2)

    expect_identical(result$validation$outliers$spectral_ids,
                     hd$data$analysis$sample_id[d > exact])
    expect_length(result$validation$outliers$spectral_ids, 2L)
    expect_false(any(d > stats::qchisq(0.975, df = k)))

  })

  test_that("P005 detects injected spectral outliers", {

    hd <- make_configured_hd(n_samples = 100, n_predictors = 50)

    ## Inject 3 extreme spectral outliers, scaled far from the distribution
    ## (mean=0.3, sd=0.1, so 300 is ~3000 SDs away). Scaled, not set to one
    ## value: a spectrum with no spread is refused before validate() runs
    for (col in names(hd$data$analysis)[2:51]) {

      hd$data$analysis[[col]][1:3] <- 1000 * hd$data$analysis[[col]][1:3]

    }

    result <- quiet_validate(hd)

    expect_true(length(result$validation$outliers$spectral_ids) >= 3)

  })

  test_that("P005 stores sample_id values, not integer indices", {

    hd <- make_configured_hd()

    ## Inject 1 outlier
    for (col in names(hd$data$analysis)[2:51]) {

      hd$data$analysis[[col]][1] <- 100 * hd$data$analysis[[col]][1]

    }

    result <- quiet_validate(hd)

    ids <- result$validation$outliers$spectral_ids
    expect_type(ids, "character")
    if (length(ids) > 0) {

      expect_true(all(ids %in% hd$data$analysis$sample_id))

    }

  })

  test_that("P005 excludes NZV columns from PCA", {

    hd <- make_configured_hd(n_predictors = 10, constant_cols = c(1L, 2L, 3L))

    ## Should still run PCA on 7 remaining clean columns
    result <- suppressWarnings(quiet_validate(hd))
    expect_true("P005" %in% result$validation$checks$check_id)

  })

  test_that("P005 skips when the cap leaves no component, below three samples (#227)", {

    hd <- make_configured_hd(n_samples = 2, cv_folds = 2L)

    ## The response check skips too, so the spectral skip is one bullet
    w <- expect_warning(result <- validate(hd), class = "horizons_warning_skipped")
    expect_match(conditionMessage(w), "Spectral outlier detection did not run: too few samples (2).",
                 fixed = TRUE)

    expect_equal(length(result$validation$outliers$spectral_ids), 0)

    ## The report says the check did not run, rather than that it found nothing
    p005 <- result$validation$checks[result$validation$checks$check_id == "P005", ]
    expect_identical(p005$value, "not run: too few samples (2)")
    expect_identical(w$log, result$log[result$log$verb == "validate", ])

  })

  test_that("P005 runs from three samples, with no fixed minimum (#227)", {

    for (n in 3:4) {

      hd <- make_configured_hd(n_samples = n, cv_folds = 2L)

      warnings <- testthat::capture_warnings(result <- validate(hd))
      expect_false(any(grepl("Spectral outlier detection did not run", warnings, fixed = TRUE)),
                   info = paste("n =", n))

      p005 <- result$validation$checks[result$validation$checks$check_id == "P005", ]
      expect_match(p005$value, "flagged$", info = paste("n =", n))

    }

  })

  test_that("P005 and P007 leave flagged rows out, and never flag or remove one", {

    ## A flagged row holding NA, and a column constant among the other rows:
    ## left in, the NA would stop the PCA and the column would vary
    hd <- make_configured_hd(n_predictors = 20)
    pred <- hd$data$role_map$variable[hd$data$role_map$role == "predictor"]

    hd$data$analysis[[pred[1]]] <- c(9, rep(0.5, 99))
    hd$data$analysis[[pred[5]]][1] <- NA
    hd$data$analysis[[pred[6]]][1] <- 1000
    hd$data$analysis$.flag <- c("standardize", rep(NA_character_, 99))
    hd$data$role_map <- tibble::add_row(hd$data$role_map, variable = ".flag", role = "meta")

    result <- quiet_validate(hd, remove_outliers = "spectral")

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    expect_identical(p007$value, "1")
    expect_match(result$validation$checks$value[result$validation$checks$check_id == "P005"], "flagged$")

    expect_false("S001" %in% result$validation$outliers$spectral_ids)
    expect_true("S001" %in% result$data$analysis$sample_id)

  })

  test_that("P005 skips with fewer than 2 clean predictors after NZV", {

    ## 3 predictors, 2 constant → 1 clean → skip. (Every predictor constant
    ## would leave each spectrum with no spread, refused before validate().)
    hd <- make_configured_hd(n_predictors = 3, constant_cols = c(1L, 2L))

    expect_warning(result <- validate(hd),
                   "Spectral outlier detection did not run: fewer than 2 predictor columns vary.",
                   fixed = TRUE, class = "horizons_warning_skipped")

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    expect_equal(p007$value, "2")

    expect_equal(length(result$validation$outliers$spectral_ids), 0)

    ## One wavenumber is one column that varies: the same skip, nothing near zero
    one <- make_configured_hd(n_predictors = 1)

    expect_warning(result <- validate(one),
                   "Spectral outlier detection did not run: fewer than 2 predictor columns vary.",
                   fixed = TRUE, class = "horizons_warning_skipped")

    p007 <- result$validation$checks[result$validation$checks$check_id == "P007", ]
    expect_identical(p007$status, "pass")
    expect_identical(p007$value, "0")

  })

  test_that("P005 respects spectral_threshold parameter", {

    hd <- make_configured_hd(n_samples = 200, n_predictors = 20)

    ## Inject moderate outliers
    for (col in names(hd$data$analysis)[2:21]) {

      hd$data$analysis[[col]][1:3] <- hd$data$analysis[[col]][1:3] + 5

    }

    result_strict <- quiet_validate(hd, spectral_threshold = 0.95)
    result_loose  <- quiet_validate(hd, spectral_threshold = 0.999)

    ## The stricter threshold flags more rows (8 against 3 on this fixture)
    expect_gt(
      length(result_strict$validation$outliers$spectral_ids),
      length(result_loose$validation$outliers$spectral_ids)
    )

  })

  test_that("P005 returns character(0) when skipped, not NULL", {

    hd <- make_configured_hd(n_samples = 4, cv_folds = 2L)
    result <- suppressWarnings(quiet_validate(hd))

    expect_identical(result$validation$outliers$spectral_ids, character(0))

  })

})


## ===========================================================================
## 6. Response outlier detection (P006)
## ===========================================================================

describe("validate() response outlier detection", {

  test_that("P006 detects no outliers in clean outcome", {

    ## Use uniform-ish values that won't have IQR outliers
    outcome_vals <- seq(10, 20, length.out = 100)
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    expect_equal(length(result$validation$outliers$response_ids), 0)

  })

  test_that("P006 detects extreme high values", {

    outcome_vals <- c(stats::rnorm(97, 15, 2), 100, 200, 300)
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    expect_true(length(result$validation$outliers$response_ids) >= 2)

  })

  test_that("P006 detects extreme low values", {

    outcome_vals <- c(stats::rnorm(97, 15, 2), -100, -200, -300)
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    expect_true(length(result$validation$outliers$response_ids) >= 2)

  })

  test_that("P006 stores sample_id values", {

    outcome_vals <- c(stats::rnorm(97, 15, 2), 100, 200, 300)
    hd     <- make_configured_hd(outcome_values = outcome_vals)
    result <- quiet_validate(hd)

    ids <- result$validation$outliers$response_ids
    expect_type(ids, "character")
    expect_true(all(ids %in% hd$data$analysis$sample_id))

  })

  test_that("P006 respects response_threshold parameter", {

    ## Seeded: about one unseeded draw in fourteen puts no row between the two
    ## fences, so the counts would tie
    outcome_vals <- c(withr::with_seed(42, stats::rnorm(95, 15, 2)),
                      30, 35, 40, 45, 50)
    hd <- make_configured_hd(outcome_values = outcome_vals)

    result_strict <- quiet_validate(hd, response_threshold = 1.0)
    result_loose  <- quiet_validate(hd, response_threshold = 3.0)

    ## The stricter fence flags more rows (11 against 5 on this draw)
    expect_gt(
      length(result_strict$validation$outliers$response_ids),
      length(result_loose$validation$outliers$response_ids)
    )

  })

  test_that("P006 leaves flagged rows out of its fences and its flags", {

    ## An extreme label on a flagged row: modelling never reads it
    outcome_vals <- c(1000, seq(10, 20, length.out = 99))
    hd <- make_configured_hd(outcome_values = outcome_vals)
    hd$data$analysis$.flag <- c("standardize", rep(NA_character_, 99))
    hd$data$role_map <- tibble::add_row(hd$data$role_map, variable = ".flag", role = "meta")

    result <- quiet_validate(hd)

    expect_identical(result$validation$outliers$response_ids, character(0))
    expect_identical(result$validation$checks$value[result$validation$checks$check_id == "P006"],
                     "0 flagged")

  })

  test_that("P006 is INFO severity and does not affect passed", {

    outcome_vals <- c(stats::rnorm(97, 15, 2), 100, 200, 300)
    result <- quiet_validate(make_configured_hd(outcome_values = outcome_vals))

    expect_true("P006" %in% result$validation$checks$check_id)
    expect_true(result$validation$passed)

  })

  test_that("P006 skips with fewer than 4 non-NA outcome values", {

    outcome_vals <- c(1.0, 2.0, 3.0, rep(NA, 97))

    expect_warning(result <- validate(make_configured_hd(outcome_values = outcome_vals)),
                   "Response outlier detection did not run: too few outcome values (3).",
                   fixed = TRUE, class = "horizons_warning_skipped")

    expect_equal(length(result$validation$outliers$response_ids), 0)
    p006 <- result$validation$checks[result$validation$checks$check_id == "P006", ]
    expect_identical(p006$value, "not run: too few outcome values (3)")

  })

  test_that("raises one skipped warning per call, naming every check that could not run", {

    ## Two of three predictors constant, and a constant outcome: both checks
    ## skip, each a bullet of one warning
    hd <- make_configured_hd(n_predictors = 3, constant_cols = c(1L, 2L),
                             outcome_values = rep(5.0, 100))

    warnings <- testthat::capture_warnings(result <- validate(hd))
    expect_length(warnings, 1L)

    w <- tryCatch(validate(hd), horizons_warning_skipped = identity)
    expect_match(conditionMessage(w), "2 skipped warnings in `validate()`", fixed = TRUE)
    expect_match(conditionMessage(w), "Spectral outlier detection did not run: fewer than 2 predictor columns vary.",
                 fixed = TRUE)
    expect_match(conditionMessage(w), "Response outlier detection did not run: the outcome's IQR is zero.",
                 fixed = TRUE)

    p006 <- result$validation$checks[result$validation$checks$check_id == "P006", ]
    expect_identical(p006$value, "not run: the outcome's IQR is zero")

  })

})


## ===========================================================================
## 7. Outlier removal
## ===========================================================================

describe("validate() outlier removal", {

  ## Helper: create fixture with known outliers
  make_outlier_hd <- function() {

    hd <- make_configured_hd(n_samples = 100, n_predictors = 20)

    ## Inject 5 spectral outliers (samples 1-5)
    for (col in names(hd$data$analysis)[2:21]) {

      hd$data$analysis[[col]][1:5] <- 100 * hd$data$analysis[[col]][1:5]

    }

    ## Inject 3 response outliers (samples 4-6, so sample 4-5 overlap)
    hd$data$analysis[["SOC"]][4:6] <- 500

    hd

  }

  test_that("remove_outliers=FALSE: no removal, outliers stored", {

    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = FALSE)

    expect_false(result$validation$outliers$removed)
    expect_equal(result$validation$outliers$removed_ids, character(0))
    expect_equal(result$data$n_rows, 100)

  })

  test_that("remove_outliers=TRUE: removes the spectral outliers and requests the response trim (#77)", {

    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = TRUE)
    out    <- result$validation$outliers

    expect_true(out$removed)
    expect_setequal(out$removed_ids, out$spectral_ids)
    expect_true(result$data$n_rows < 100)

    ## The removed rows are gone, and the counts say so
    expect_equal(result$data$n_rows, 100 - length(out$removed_ids))
    expect_equal(nrow(result$data$analysis), result$data$n_rows)
    expect_false(any(out$removed_ids %in% result$data$analysis$sample_id))

    ## S006 is a response outlier only: flagged, not removed. Every
    ## response-only row stays, for evaluate() to trim if it lands in the
    ## training partition
    expect_true("S006" %in% out$response_ids)
    expect_true("S006" %in% result$data$analysis$sample_id)
    expect_true(all(setdiff(out$response_ids, out$spectral_ids) %in%
                      result$data$analysis$sample_id))

    expect_identical(out$response_trim,
                     list(outcome = "SOC", method = "iqr", threshold = 1.5))

  })

  test_that("says on the log and the tree how many rows the screen removed, and that it was before any split", {

    hd  <- make_outlier_hd()
    out <- capture.output(result <- suppressWarnings(
      validate(hd, remove_outliers = "spectral", verbose = TRUE)
    ))
    removed <- result$validation$outliers$removed_ids

    ## A note on the log, which later verbs carry, naming the rows, with the
    ## removal record as its detail
    note <- result$log[result$log$type == "note" &
                         grepl("spectral outlier", result$log$message, fixed = TRUE), ]

    expect_identical(nrow(note), 1L)
    expect_match(note$message, paste0("Removed ", length(removed), " spectral outliers before any split"),
                 fixed = TRUE)
    expect_match(note$message, "the rows a later test set is drawn from are the ones left", fixed = TRUE)
    expect_setequal(note$ids[[1]], removed)
    expect_identical(note$detail[[1]], result$validation$outliers$removal_detail)

    ## And the tree
    expect_true(any(grepl(paste0("Removed ", length(removed), " spectral outliers before any split"),
                          out, fixed = TRUE)))
    expect_true(any(grepl(paste0(result$data$n_rows, " samples remaining, which a later test set is drawn from"),
                          out, fixed = TRUE)))

    ## Detection alone removes nothing and notes nothing
    kept <- quiet_validate(hd, remove_outliers = FALSE)
    expect_false(any(grepl("spectral outlier", kept$log$message, fixed = TRUE)))

  })

  test_that("the NA share and the Cubist check count the rows a spectral removal leaves", {

    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = "spectral")
    checks <- result$validation$checks
    n_left <- result$data$n_rows

    expect_lt(n_left, 100)
    expect_identical(checks$value[checks$check_id == "P004"], paste0("0/", n_left, " (0%)"))
    expect_match(checks$value[checks$check_id == "P010"], paste0("; ", n_left, " x 20 = "), fixed = TRUE)

  })

  test_that("remove_outliers='spectral': removes only spectral outliers", {

    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = "spectral")

    ## Only spectral outlier IDs should be removed
    removed <- result$validation$outliers$removed_ids
    spectral <- result$validation$outliers$spectral_ids
    expect_true(all(removed %in% spectral))

    ## and nothing is asked of evaluate()
    expect_null(result$validation$outliers$response_trim)

  })

  test_that("remove_outliers='response': removes nothing on labels and records the trim request (#77)", {

    ## The whole-table fences span the rows evaluate() will hold out, so
    ## removing on them would drop the test set's extremes by their own
    ## labels. The request goes to evaluate(), which fences its training
    ## partition instead.
    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = "response",
                             response_threshold = 2)
    out    <- result$validation$outliers

    expect_equal(result$data$n_rows, 100)
    expect_false(out$removed)
    expect_equal(out$removed_ids, character(0))
    expect_null(out$removal_detail)

    ## Flagged for information, and every flagged row still there
    expect_true(all(c("S004", "S005", "S006") %in% out$response_ids))
    expect_true(all(out$response_ids %in% result$data$analysis$sample_id))

    expect_identical(out$response_trim,
                     list(outcome = "SOC", method = "iqr", threshold = 2))

  })

  test_that("remove_outliers=FALSE records no trim request, and a second call replaces one", {

    hd <- make_outlier_hd()

    expect_null(quiet_validate(hd)$validation$outliers$response_trim)

    requested <- quiet_validate(hd, remove_outliers = "response")
    expect_false(is.null(requested$validation$outliers$response_trim))

    ## The request is this call's, like the flags; it does not accumulate
    again <- quiet_validate(requested, remove_outliers = FALSE)
    expect_null(again$validation$outliers$response_trim)

  })

  test_that("no outliers detected: remove_outliers=TRUE does nothing", {

    ## Use controlled outcome to ensure no IQR outliers
    ## A threshold at which the clean fixture flags nothing
    outcome_vals <- seq(10, 20, length.out = 100)
    hd     <- make_configured_hd(outcome_values = outcome_vals)
    result <- quiet_validate(hd, remove_outliers = TRUE, spectral_threshold = 0.9999)

    expect_false(result$validation$outliers$removed)
    expect_equal(result$validation$outliers$removed_ids, character(0))
    expect_equal(result$data$n_rows, 100)

  })

  test_that("removal_detail records the reason and threshold behind each removal, and the trim request its own (#77)", {

    ## Rows 1-3 are spectral only, 4-5 both, 6 response only
    hd     <- make_outlier_hd()
    result <- quiet_validate(hd, remove_outliers = TRUE,
                             spectral_threshold = 0.99, response_threshold = 2)

    out    <- result$validation$outliers
    detail <- out$removal_detail

    expect_s3_class(detail, "tbl_df")
    expect_named(detail, c("sample_id", "reason", "spectral_threshold"))
    expect_gt(nrow(detail), 0)

    ## S004 and S005 carry both kinds of outlier, and a row outside both
    ## kinds of fence is removed as spectral, not "both": only the spectral
    ## detector removes rows (#77)
    expect_true(all(c("S004", "S005") %in% intersect(out$spectral_ids, out$response_ids)))
    expect_true(all(c("S004", "S005") %in% detail$sample_id))

    expect_true(all(detail$reason == "spectral"))
    expect_true(all(detail$spectral_threshold == 0.99))

    ## The response threshold travels with the request instead
    expect_identical(result$validation$outliers$response_trim$threshold, 2)
    expect_false("S006" %in% detail$sample_id)

  })

  test_that("validate() refuses a spectral_threshold that would remove every sample", {

    ## Three samples, two alike: at 0.3 every distance exceeds the cutoff
    hd   <- make_configured_hd(n_samples = 3, cv_folds = 2L)
    pred <- hd$data$role_map$variable[hd$data$role_map$role == "predictor"]
    base <- sin(seq(0, 6, length.out = length(pred))) + 2
    hd$data$analysis[, pred] <- as.data.frame(rbind(base, base, base * 1.5 + 0.3))

    ## Ten noise spectra: at 0.05 every one is flagged
    ten <- make_configured_hd(n_samples = 10, cv_folds = 2L)

    for (case in list(list(hd, 0.3), list(ten, 0.05))) {

      x <- case[[1]]; thr <- case[[2]]

      ## Detection alone flags every sample, and keeps them
      kept <- quiet_validate(x, spectral_threshold = thr)
      expect_length(kept$validation$outliers$spectral_ids, nrow(x$data$analysis))

      ## Removal is refused as the argument's, not as a bug
      expect_error(
        suppressWarnings(capture.output(validate(x, remove_outliers = TRUE, spectral_threshold = thr))),
        "flags every sample the check reads as a spectral outlier", fixed = TRUE,
        class = "horizons_error_input"
      )

    }

    ## A flagged row is never removed nor modelled, so it leaves nothing either
    ten$data$analysis$.flag <- c("standardize", rep(NA_character_, 9))
    ten$data$role_map <- tibble::add_row(ten$data$role_map, variable = ".flag", role = "meta")
    expect_length(quiet_validate(ten, spectral_threshold = 0.05)$validation$outliers$spectral_ids, 9L)

    err <- expect_error(
      suppressWarnings(capture.output(validate(ten, remove_outliers = "spectral", spectral_threshold = 0.05))),
      class = "horizons_error_input"
    )
    expect_identical(rlang::call_name(err$call), "validate")

  })

})


## ===========================================================================
## 7b. The removal record across re-configure and re-validate
## ===========================================================================

describe("validate() keeps the removal record", {

  ## The outlier fixture plus a second response, pH, whose only outliers are
  ## rows 50 and 51 (so it can be configured after SOC's removals)
  make_two_response_hd <- function() {

    hd <- make_configured_hd(n_samples = 100, n_predictors = 20)

    for (col in names(hd$data$analysis)[2:21]) {

      hd$data$analysis[[col]][1:5] <- 100 * hd$data$analysis[[col]][1:5]

    }

    hd$data$analysis[["SOC"]][4:6] <- 500

    analysis    <- hd$data$analysis
    analysis$pH <- round(seq(5.5, 7.0, length.out = nrow(analysis)), 3)
    analysis$pH[50:51] <- 60

    role_map <- dplyr::bind_rows(hd$data$role_map,
                                 tibble::tibble(variable = "pH", role = "response"))

    set_analysis(hd, analysis, role_map)

  }

  quiet_reconfigure <- function(x, outcome) {

    suppressWarnings(invisible(utils::capture.output(
      result <- configure(x, outcome = outcome)
    )))
    result

  }

  record_of <- function(x) x$validation$outliers[c("removed_ids", "removal_detail", "removed")]

  test_that("the record survives configure() and a second validate() (#70)", {

    ## validate(remove_outliers = TRUE) |> configure(outcome = "pH") |> validate()
    v1 <- quiet_validate(make_two_response_hd(), remove_outliers = TRUE)
    v2 <- quiet_validate(quiet_reconfigure(v1, "pH"))

    expect_true(v1$validation$outliers$removed)
    expect_identical(record_of(v2), record_of(v1))
    expect_false(any(v2$validation$outliers$removed_ids %in% v2$data$analysis$sample_id))

  })

  test_that("a second validate() that removes more rows adds to the record", {

    v1 <- quiet_validate(make_two_response_hd(), remove_outliers = TRUE)

    ## New spectral outliers on rows 50 and 51, after the first removal. Only
    ## spectral outliers leave the object now (#77), so they are what a
    ## second call can add.
    reconfigured <- quiet_reconfigure(v1, "pH")
    analysis     <- reconfigured$data$analysis
    spec_cols    <- reconfigured$data$role_map$variable[reconfigured$data$role_map$role == "predictor"]
    analysis[analysis$sample_id %in% c("S050", "S051"), spec_cols] <- 100 * analysis[analysis$sample_id %in% c("S050", "S051"), spec_cols]
    reconfigured <- set_analysis(reconfigured, analysis)

    v3 <- quiet_validate(reconfigured, remove_outliers = "spectral")

    first  <- v1$validation$outliers
    out    <- v3$validation$outliers
    added  <- setdiff(out$removed_ids, first$removed_ids)

    expect_true(all(c("S050", "S051") %in% added))
    expect_true(all(first$removed_ids %in% out$removed_ids))
    expect_true(out$removed)

    ## One detail row per removed id, the earlier rows unchanged, the new
    ## ones spectral
    expect_identical(sort(out$removal_detail$sample_id), sort(out$removed_ids))
    expect_identical(out$removal_detail[seq_len(nrow(first$removal_detail)), ],
                     first$removal_detail)
    new_rows <- out$removal_detail[out$removal_detail$sample_id %in% added, ]
    expect_true(all(new_rows$reason == "spectral"))

    expect_false(any(out$removed_ids %in% v3$data$analysis$sample_id))

  })

  test_that("configure() clears the trim request with the verdict (#77)", {

    ## Made for SOC's labels; the rows are all still there, so there is
    ## nothing to keep once the outcome changes
    v1 <- quiet_validate(make_two_response_hd(), remove_outliers = "response")

    expect_false(is.null(v1$validation$outliers$response_trim))

    reconfigured <- quiet_reconfigure(v1, "pH")

    expect_null(reconfigured$validation$outliers$response_trim)
    expect_identical(reconfigured$data$n_rows, v1$data$n_rows)

  })

})


## ===========================================================================
## 8. Validation passed logic + CLI output
## ===========================================================================

describe("validate() passed logic and CLI output", {

  test_that("is quiet under horizons.verbose = FALSE, prints when asked, and checks verbose", {

    hd <- make_configured_hd(n_predictors = 20)

    withr::local_options(horizons.verbose = FALSE)
    expect_silent(validate(hd))
    expect_output(validate(hd, verbose = TRUE), "Validating")

    withr::local_options(horizons.verbose = TRUE)
    expect_output(validate(hd), "Validating")

    expect_error(validate(hd, verbose = "yes"),
                 "`verbose` must be `TRUE` or `FALSE`", fixed = TRUE,
                 class = "horizons_error_input")

  })

  test_that("passed=TRUE when all checks pass, in a table with the report's columns in order", {

    result <- quiet_validate(make_configured_hd())
    expect_true(result$validation$passed)
    expect_named(result$validation$checks, c("description", "status", "severity", "value", "check_id"))

  })

  test_that("passed=TRUE with only WARNINGs (no ERRORs)", {

    ## n=40 fails P001 (WARNING) but no ERRORs
    result <- quiet_validate(make_configured_hd(n_samples = 40, cv_folds = 2L))

    expect_true(result$validation$passed)

    ## and the tree's status says it passed with warnings
    expect_snapshot(validate(make_configured_hd(n_samples = 40, cv_folds = 2L), verbose = TRUE))

  })

  test_that("passed=TRUE with only INFOs (outliers detected)", {

    hd <- make_configured_hd()
    for (col in names(hd$data$analysis)[2:51]) {

      hd$data$analysis[[col]][1:3] <- 100 * hd$data$analysis[[col]][1:3]

    }

    result <- quiet_validate(hd)
    expect_true(result$validation$passed)

  })

  test_that("CLI output shows PASSED when all clean", {

    hd <- make_configured_hd()

    expect_snapshot(validate(hd, verbose = TRUE))

  })

  test_that("CLI output shows FAILED when ERROR present", {

    hd <- make_configured_hd(outcome_values = rep(5.0, 100))

    expect_snapshot(validate(hd, verbose = TRUE))

  })

  test_that("CLI output shows outlier removal summary when removal happens", {

    hd <- make_configured_hd()
    for (col in names(hd$data$analysis)[2:51]) {

      hd$data$analysis[[col]][1:3] <- 100 * hd$data$analysis[[col]][1:3]

    }

    expect_snapshot(validate(hd, remove_outliers = TRUE, verbose = TRUE))

  })

  test_that("CLI output says a response trim goes to evaluate() and removes nothing here (#77)", {

    outcome_vals <- c(stats::rnorm(97, 15, 2), 100, 200, 300)
    hd           <- make_configured_hd(outcome_values = outcome_vals)

    requested <- capture.output(suppressWarnings(validate(hd, remove_outliers = "response",
                                                          verbose = TRUE)))
    plain     <- capture.output(suppressWarnings(validate(hd, verbose = TRUE)))

    expect_true(any(grepl("Response outliers: [0-9]+ on the whole table, not removed", requested)))
    expect_true(any(grepl("Trim requested: evaluate() fences its training partition",
                          requested, fixed = TRUE)))
    expect_false(any(grepl("Removed", requested, fixed = TRUE)))

    expect_false(any(grepl("Trim requested", plain, fixed = TRUE)))

  })

})


## ===========================================================================
## 9. Edge cases and integration
## ===========================================================================

describe("validate() edge cases", {

  test_that("idempotency: same data validated twice gives same result", {

    hd <- make_configured_hd()
    r1 <- quiet_validate(hd)
    r2 <- suppressWarnings(quiet_validate(hd))

    expect_equal(r1$validation$checks$status, r2$validation$checks$status)
    expect_equal(r1$validation$passed, r2$validation$passed)

  })

  test_that("validation$timestamp is POSIXct", {

    result <- quiet_validate(make_configured_hd())
    expect_s3_class(result$validation$timestamp, "POSIXct")

  })

  test_that("returns horizons_data class invisibly", {

    hd <- make_configured_hd()
    output <- capture.output(
      result <- suppressWarnings(validate(hd))
    )

    expect_s3_class(result, "horizons_data")

  })

})


## ===========================================================================
## 12. Outlier removal maintains the selection record
## ===========================================================================

describe("validate() and the selection record", {

  ## Helper: a configured object with spectral outliers and a selection record
  make_selected_hd <- function() {

    hd <- make_configured_hd(n_samples = 40L, n_predictors = 20L)

    ## Inject 5 spectral outliers
    for (col in names(hd$data$analysis)[2:21]) {

      hd$data$analysis[[col]][1:5] <- 100 * hd$data$analysis[[col]][1:5]

    }

    hd$selection <- make_selection_record(pool_ids = hd$data$analysis$sample_id)

    hd

  }

  test_that("removing outliers refilters each group, recounts n_rows and drawn, and records rows_removed", {

    hd     <- make_selected_hd()
    result <- quiet_validate(hd, remove_outliers = "spectral")

    surviving <- result$data$analysis$sample_id
    n_removed <- length(result$validation$outliers$removed_ids)

    expect_true(n_removed > 0)

    for (i in seq_len(nrow(result$selection$groups))) {

      ids <- result$selection$groups$pool_ids[[i]]

      expect_true(all(ids %in% surviving))
      expect_identical(result$selection$groups$n_rows[i], length(ids))

    }

    expect_identical(sum(result$selection$groups$n_rows), length(surviving))

    expect_identical(result$selection$rows_removed, as.integer(n_removed))
    expect_true(all(result$selection$pool_sizes$drawn == result$data$n_rows))
    expect_identical(result$selection$pool_sizes$available,
                     hd$selection$pool_sizes$available)

  })


  test_that("removing nothing leaves the record untouched", {

    hd     <- make_selected_hd()
    result <- quiet_validate(hd, remove_outliers = FALSE)

    expect_identical(result$selection, hd$selection)

  })


  test_that("validate() aborts when asked to remove outliers from a fitted object", {

    ## Arrange — the row operation would strand the split and the row index
    hd <- make_selected_hd()
    hd$models$workflows <- list(cfg_a = "a fitted workflow")

    ## Act & Assert — refused at validate()'s door, not by the row helper
    err <- expect_error(
      suppressWarnings(capture.output(validate(hd, remove_outliers = "spectral"))),
      "It carries fitted models.", fixed = TRUE,
      class = "horizons_error_input"
    )
    expect_identical(rlang::call_name(err$call), "validate")

    ## With nothing to remove the object is still validated
    expect_no_error(suppressWarnings(capture.output(validate(hd, remove_outliers = FALSE))))

  })

})


## ===========================================================================
## 9. Structural validation on return (#24)
## ===========================================================================

describe("validate() and the structural validator", {

  test_that("validate() catches a corrupt input the verb itself never checks (#24)", {

    ## Arrange — an increasing wavenumber axis. validate()'s own checks are
    ## about sample counts, outcome health and outliers; none of them read or
    ## enforce predictor order, so nothing here would ever catch this. The new
    ## end-of-verb validate_horizons_data() call (#24) is what catches it.
    hd <- make_configured_hd(n_samples = 20, n_predictors = 5)

    pred_rows <- which(hd$data$role_map$role == "predictor")
    hd$data$role_map[pred_rows, ] <- hd$data$role_map[rev(pred_rows), ]

    ## Act & Assert ------------------------------------------------------------

    expect_error(
      capture.output(validate(hd)),
      class = "horizons_error_validation"
    )

  })

  test_that("validate() refuses to return an object its own removal broke (#24)", {

    ## Arrange — the row helper that removes the outliers gives back an
    ## object with one sample id twice. validate()'s own checks never read
    ## the ids; the end-of-verb validate_horizons_data() call is what
    ## catches it.
    real <- subset_rows
    local_mocked_bindings(subset_rows = function(...) {
      out <- real(...)
      out$data$analysis$sample_id[2] <- out$data$analysis$sample_id[1]
      out
    })

    ## Act & Assert ------------------------------------------------------------

    err <- expect_error(quiet_validate(make_configured_hd(), remove_outliers = "spectral"),
                        class = "horizons_error_validation")
    expect_true(any(grepl("Duplicate sample_id values: ", err$findings, fixed = TRUE)))

  })

})


## ===========================================================================
## Masked columns are never read
## ===========================================================================

test_that("validate() reads no masked column: its near-zero-variance count and outlier ids are the same with the masked values poisoned", {

  ## Ten of the 50 bands masked; every other row's masked values replaced
  masked_cols <- as.character(630:621)
  hd          <- mask_axis_columns(make_configured_hd(), masked_cols)

  poisoned <- hd
  rows     <- seq(1, nrow(poisoned$data$analysis), by = 2)
  poisoned$data$analysis[rows, masked_cols] <- 1e6

  clean <- quiet_validate(hd)
  wild  <- quiet_validate(poisoned)

  expect_identical(wild$validation$checks, clean$validation$checks)
  expect_identical(wild$validation$outliers, clean$validation$outliers)

  ## The masked columns held at one value in every row: zero variance, which
  ## the near-zero-variance count would take if it read them
  flat <- hd
  flat$data$analysis[, masked_cols] <- 0.3

  still <- quiet_validate(flat)
  p007  <- function(v) v$validation$checks$value[v$validation$checks$check_id == "P007"]

  expect_identical(p007(clean), "0")
  expect_identical(p007(still), "0")
  expect_identical(still$validation$checks, clean$validation$checks)

})
