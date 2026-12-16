## ---------------------------------------------------------------------------
## print(), format() and summary(): the sections of a data object
## ---------------------------------------------------------------------------

## The objects the snapshots print, built by hand so every value is fixed: a
## data object with two responses, the same configured with one of them the
## outcome, and the same validated, its record set by hand.
print_stages <- function() {

  analysis <- tibble::tibble(
    sample_id = c("SAMPLE_001", "SAMPLE_002", "SAMPLE_003", "SAMPLE_004"),
    `4000`    = c(0.1, 0.2, 0.3, 0.4),
    `3998`    = c(0.2, 0.3, 0.4, 0.5),
    `3996`    = c(0.3, 0.4, 0.5, 0.6),
    SOC       = c(1.5, 2.5, 3.5, 4.5),
    POM_C     = c(0.5, 0.7, 0.9, 1.1)
  )

  roles <- c("id", "predictor", "predictor", "predictor", "response", "response")

  log <- tibble::add_row(
    new_log(),
    verb    = c("spectra", "add_response"),
    type    = c("note", "warning"),
    topic   = c(NA, "coverage"),
    message = c("Read 1 OPUS file from 1 path: 4 scans and 3 predictors, with horizons 0.12.0.",
                "2 of 4 samples matched the source, so 2 have no response values."),
    ids     = list("/path/to/spectra", c("SAMPLE_003", "SAMPLE_004")),
    n       = c(1L, 2L),
    time    = as.POSIXct(c("2026-10-21 08:00:00", "2026-10-21 08:00:05"), tz = "UTC")
  )

  data     <- new_horizons_data(analysis, tibble::tibble(variable = names(analysis), role = roles))
  data$log <- log

  ## Configured: SOC the outcome, two models by three transformations
  roles[names(analysis) == "SOC"] <- "outcome"
  configured     <- new_horizons_data(analysis, tibble::tibble(variable = names(analysis), role = roles))
  configured$log <- log

  grid <- tidyr::crossing(model = c("rf", "cubist"), transformation = c("none", "log", "sqrt"),
                          preprocessing = "raw", feature_selection = "none")
  grid$config_id <- paste(grid$model, grid$preprocessing, grid$transformation, grid$feature_selection, sep = "_")

  configured$config$configs       <- grid[, c("config_id", "model", "transformation", "preprocessing",
                                              "feature_selection")]
  configured$config$n_configs     <- nrow(grid)
  configured$config$expansion     <- list(outcome = "SOC", models = c("rf", "cubist"),
                                          transformations = c("none", "log", "sqrt"),
                                          preprocessing = "raw", feature_selection = "none")
  configured$config$recipe        <- list(sg_window = DEFAULT_SG_WINDOW, pca_threshold = DEFAULT_PCA_THRESHOLD)
  configured$config$outcome_range <- DEFAULT_OUTCOME_RANGE

  ## Validated: one warning failed, one spectral outlier flagged, a trim asked for
  validated <- configured
  validated$validation$passed    <- TRUE
  validated$validation$timestamp <- as.POSIXct("2026-10-21 08:01:00", tz = "UTC")
  validated$validation$checks    <- tibble::tibble(
    description = c("Sample size", "CV feasibility", "Outcome variance", "Spectral outliers", "Response outliers"),
    status      = c("fail", "pass", "pass", "pass", "pass"),
    severity    = c("WARNING", "", "", "", ""),
    value       = c("4 (need >= 50)", "3 training rows for 2 folds", "1.67", "1 flagged", "0 flagged"),
    check_id    = c("P001", "P001b", "P003", "P005", "P006")
  )
  validated$validation$outliers$spectral_ids  <- "SAMPLE_004"
  validated$validation$outliers$response_trim <- list(outcome = "SOC", method = "iqr", threshold = 1.5)

  list(data       = validate_horizons_data(data),
       configured = validate_horizons_data(configured),
       validated  = validate_horizons_data(validated))

}

## The labels a later stage prints, which an earlier one must not
LATER_LABELS <- c(data       = "^(Configured|Checks|Validation|Search|Members|Ensemble|Intervals) ",
                  configured = "^(Checks|Validation|Search|Members|Ensemble|Intervals) ",
                  validated  = "^(Validation|Search|Members|Ensemble|Intervals) ")


## ---------------------------------------------------------------------------
## The snapshots
## ---------------------------------------------------------------------------

test_that("print() and summary() of a data object show its data and its log", {

  x <- print_stages()$data

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})

test_that("print() and summary() of a configured object add the configurations", {

  x <- print_stages()$configured

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})

test_that("print() and summary() of a validated object add validate()'s checks", {

  x <- print_stages()$validated

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})


## ---------------------------------------------------------------------------
## What the methods return
## ---------------------------------------------------------------------------

test_that("print() returns its object invisibly, and summary() a horizons_summary that prints invisibly", {

  for (x in c(print_stages(), list(empty = new_horizons_data()))) {

    printed <- withr::with_output_sink(nullfile(), withVisible(print(x)))
    s       <- summary(x)
    shown   <- withr::with_output_sink(nullfile(), withVisible(print(s)))

    expect_false(printed$visible)
    expect_identical(printed$value, x)
    expect_s3_class(s, "horizons_summary")
    expect_false(shown$visible)
    expect_identical(shown$value, s)

  }

})

test_that("format() returns the printed lines, one element per line", {

  x <- print_stages()$validated

  lines <- format(x)

  expect_type(lines, "character")
  expect_false(any(grepl("\n", lines, fixed = TRUE)))
  expect_identical(utils::capture.output(print(x)), lines)
  expect_identical(utils::capture.output(print(summary(x))), format(summary(x)))

})

test_that("summary() holds each section's facts, with the log and the checks as stored", {

  x <- print_stages()$validated
  s <- summary(x)

  expect_named(s, c("class", "data", "selection", "configuration", "checks", "log"))
  expect_identical(s$class, "horizons_data")
  expect_null(s$selection)
  expect_identical(s$log, x$log)
  expect_identical(s$checks$checks, x$validation$checks)
  expect_identical(s$data$n_samples, 4L)
  expect_identical(s$data$range, c(4000, 3996))
  expect_identical(s$data$outcome, "SOC")
  expect_identical(s$data$responses, "POM_C")
  expect_identical(s$configuration$n_configs, 6L)
  expect_identical(s$configuration$models, c("cubist", "rf"))
  expect_identical(c(s$checks$n_errors, s$checks$n_warnings), c(0L, 1L))
  expect_identical(s$checks$n_spectral, 1L)

})


## ---------------------------------------------------------------------------
## Sections shown only when their slot is filled
## ---------------------------------------------------------------------------

test_that("each object prints no section of a later stage", {

  stages <- print_stages()

  for (stage in names(stages)) {

    expect_false(any(grepl(LATER_LABELS[[stage]], format(stages[[stage]]))), info = stage)

  }

  ## Nothing of validate() at print length until it has run; at summary
  ## length it says it has not
  expect_false(any(grepl("validate()", format(stages$configured), fixed = TRUE)))
  expect_true("Checks      validate() not run" %in% format(summary(stages$configured)))

  ## A selection only on an object drawn from a pool
  expect_false(any(grepl("^Selection", format(summary(stages$validated)))))

})

test_that("an empty object prints its hint and nothing else", {

  obj <- new_horizons_data()

  expect_identical(format(obj)[-1], "Use spectra() to load data.")
  expect_match(format(obj)[1], "horizons_data: empty", fixed = TRUE)

})

test_that("print() and summary() read a malformed object without refusing it", {

  x <- print_stages()$validated

  ## A record set by hand without its table: the errors from passed alone
  no_table <- x
  no_table$validation$checks <- NULL
  expect_true("Checks      validate(): 0 errors" %in% format(no_table))

  no_table$validation$passed <- FALSE
  expect_true("Checks      validate(): 1 or more errors; evaluate() would refuse" %in% format(no_table))

  ## No config slot, no role map, a log that is not a table
  gone <- x
  gone$config        <- NULL
  gone$data$role_map <- NULL
  gone$log           <- "not a table"

  expect_no_error(lines <- format(gone))
  expect_no_error(format(summary(gone)))
  expect_false(any(grepl("^(Configured|Log) ", lines)))

})

test_that("the Checks line says evaluate() would refuse when a check is an error", {

  x <- print_stages()$validated
  x$validation$passed <- FALSE
  x$validation$checks$status[3]   <- "fail"
  x$validation$checks$severity[3] <- "ERROR"

  expect_true("Checks      validate(): 1 error, 1 warning; evaluate() would refuse" %in% format(x))
  expect_true("            failed: Sample size (warning), Outcome variance (error)" %in% format(summary(x)))

})


## ---------------------------------------------------------------------------
## Width, Unicode and the arguments
## ---------------------------------------------------------------------------

test_that("print() and summary() draw in plain text where the console cannot show Unicode", {

  testthat::local_reproducible_output(unicode = FALSE)

  for (x in print_stages()) {

    lines <- c(format(x), format(summary(x)))

    expect_true(all(!grepl("[^ -~]", lines)), info = paste(lines, collapse = "\n"))

  }

  expect_true(any(grepl("(4000 to 3996 cm-1)", format(print_stages()$data), fixed = TRUE)))

})

test_that("print() draws Unicode where it can, and follows the console's width", {

  testthat::local_reproducible_output(unicode = TRUE, width = 60)

  x     <- print_stages()$validated
  lines <- format(x)

  expect_identical(cli::ansi_nchar(lines[1], type = "width"), 60L)
  expect_true(all(cli::ansi_nchar(c(lines, format(summary(x))), type = "width") <= 60))
  expect_true(any(grepl("(4000–3996 cm⁻¹)", lines, fixed = TRUE)))

})

test_that("print(width = ) sets the width, and Inf wraps nothing", {

  x <- print_stages()$configured

  narrow <- format(x, width = 50)
  wide   <- format(x, width = Inf)

  expect_true(all(cli::ansi_nchar(narrow, type = "width") <= 50))
  expect_identical(cli::ansi_nchar(narrow[1], type = "width"), 50L)
  expect_gt(length(narrow), length(wide))
  expect_length(grep("^Configured ", wide), 1)
  expect_false(any(grepl("^ {12}", wide)))

})

test_that("print() takes n and width as tibble's print() does, and refuses values they cannot take", {

  x <- print_stages()$data

  ## A data object prints no table, so n changes nothing
  expect_identical(format(x, n = 1), format(x))
  expect_identical(format(x, n = Inf), format(x))

  for (bad in list(0, 1.5, -1, "5", NA, c(5, 10))) {

    expect_error(format(x, n = bad), class = "horizons_error_input")
    expect_error(format(x, width = bad), class = "horizons_error_input")

  }

  expect_error(print(x, width = 0), class = "horizons_error_input")

})


## ---------------------------------------------------------------------------
## The drawing helpers
## ---------------------------------------------------------------------------

test_that("field_lines() pads the label to its column and indents every later line to the value's", {

  lines <- field_lines("Data", c("first value", "second value"), 80)

  expect_identical(lines, c("Data        first value", "            second value"))

  ## A long value wraps within the width, a hung element further in
  wrapped <- field_lines("Log", paste(rep("word", 30), collapse = " "), 40, hang = 2L)

  expect_true(all(nchar(wrapped) <= 40))
  expect_true(all(startsWith(wrapped[-1], strrep(" ", PRINT_LABEL_WIDTH + 2))))
  expect_identical(field_lines("Log", character(0), 80), character(0))

})

test_that("table_lines() aligns columns and drops them from the right until the table fits", {

  columns <- list(id   = c("", "a_long_configuration_id", "b"),
                  cv   = c("CV RMSE", "2.131 +/- 0.175", "2.2"),
                  test = c("Test RMSE", "2.135", "2.3"),
                  rpd  = c("Test RPD", "1.13", "1.2"))

  full <- table_lines(columns, Inf)

  expect_identical(full$dropped, character(0))
  expect_identical(full$lines[2], "a_long_configuration_id  2.131 +/- 0.175  2.135      1.13")
  expect_identical(nchar(full$lines[1]), nchar("a_long_configuration_id  2.131 +/- 0.175  Test RMSE  Test RPD"))

  fits <- table_lines(columns, 50, keep = 2L)

  expect_identical(fits$dropped, c("Test RMSE", "Test RPD"))
  expect_true(all(nchar(fits$lines) <= 50))

  ## The kept columns stay even when they alone are wider
  kept <- table_lines(columns, 10, keep = 2L)

  expect_identical(kept$dropped, c("Test RMSE", "Test RPD"))
  expect_identical(kept$lines[2], "a_long_configuration_id  2.131 +/- 0.175")

})

test_that("fmt_num() fixes the decimals and prints a missing value as NA", {

  expect_identical(fmt_num(c(2.1314, 0.1, NA), 3), c("2.131", "0.100", "NA"))
  expect_identical(fmt_num(7480.38466864709, 0), "7480")

})

test_that("sym() falls back to plain text where the console cannot show Unicode", {

  withr::local_options(cli.unicode = FALSE)
  expect_identical(vapply(c("range", "plus_minus", "r2", "per_cm"), sym, character(1)),
                   c(range = " to ", plus_minus = "+/-", r2 = "R2", per_cm = "cm-1"))

  withr::local_options(cli.unicode = TRUE)
  expect_identical(vapply(c("range", "plus_minus", "r2", "per_cm"), sym, character(1)),
                   c(range = "–", plus_minus = "±", r2 = "R²", per_cm = "cm⁻¹"))

})
