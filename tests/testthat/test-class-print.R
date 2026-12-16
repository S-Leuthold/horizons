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

## The stored fixture as evaluate() left it: its members, and fit()'s rows
## of its log, removed
evaluated_fixture <- function() {

  ev      <- reset_slots(ens_fitted(), c("models", "ensemble"))
  ev$log  <- ev$log[ev$log$verb != "fit", , drop = FALSE]
  class(ev) <- c("horizons_eval", "horizons_data", "list")

  validate_horizons_eval(ev)

}

## The stored fixture with every flag the members' lines report set by
## hand: its second member flagged CV above test, its first with two test
## predictions the response bound changed, its third failed, and intervals
## on the first two, the second's listed first
flagged_fixture <- function() {

  fx     <- ens_fitted()
  ranked <- ranked_ids(fx$models, fx$models$metric)
  at     <- function(id) fx$models$results$config_id == id
  m      <- fx$models$metrics

  fx$models$results$cv_above_test[at(ranked[2])]        <- TRUE
  fx$models$results$cv_above_test_reason[at(ranked[2])] <-
    "test RPD 1.130 (95% bootstrap interval [0.812, 1.302], 12 test rows) is below the CV mean RPD 1.410"
  fx$models$metrics$n_bounded[m$config_id == ranked[1] & m$set == "test"] <- 2L
  fx$models$results$status[at(ranked[3])] <- "failed"
  fx$models$workflows[[ranked[3]]]        <- NULL

  fx$models$uq <- stats::setNames(
    list(list(level_default = 0.9, test_coverage = 11 / 12, test_mean_width = 9.2867, n_test = 12L),
         list(level_default = 0.9, test_coverage = 0.75, test_mean_width = 7.5, n_test = 12L)),
    ranked[c(2, 1)]
  )

  fx

}

## The stored fixture with an ensemble slot written by hand in round
## numbers: weights in another order than the members' ranking, test
## readings that beat the best member's, one test prediction the response
## bound changed, measured intervals and one warning of its own. The
## members' readings on the ensemble's rows are their stored test readings,
## as ensemble() scores them.
ensembled_fixture <- function() {

  fx     <- ens_fitted()
  ranked <- ranked_ids(fx$models, fx$models$metric)
  test   <- fx$models$metrics
  test   <- test[test$set == "test" & is.na(test$group), , drop = FALSE]

  weights <- tibble::tibble(member = ranked[c(2, 1, 3)], coef = c(0.35, 0.4, 0.25))
  members <- tibble::tibble(.metric = test$.metric, .estimator = "standard", .estimate = test$.estimate,
                            config_id = test$config_id, n_bounded = 0L)

  x <- fx
  x$ensemble <- list(
    method          = "weighted",
    model           = weights,
    weights         = weights,
    predictions     = NULL,
    metrics         = tibble::tibble(.metric = names(METRICS), .estimator = "standard",
                                     .estimate = c(2.1, 11.5, 0.2, 0.45, 1.15, 1.75), n_bounded = 1L),
    member_metrics  = members,
    improvement     = min(members$.estimate[members$.metric == "rmse"]) - 2.1,
    oof_predictions = NULL,
    optimize        = TRUE,
    seed            = 42L,
    seed_rule       = SEED_RULE,
    uq              = list(level_default = 0.9, n_calib = 43L, test_coverage = 11 / 12, test_mean_width = 9.2867,
                           n_test = 12L),
    control         = NULL,
    warnings        = "The ensemble's own warning, as ensemble() records it.",
    timestamp       = as.POSIXct("2026-12-16 12:00:00", tz = "UTC"),
    runtime_secs    = 0.5
  )
  class(x) <- c("horizons_ensemble", class(fx))

  x

}

## An object's configuration ids made 47 characters long, the longest the
## grid can make, everywhere print() and summary() read them
long_ids <- function(x) {

  ids <- x$config$configs$config_id
  map <- stats::setNames(sprintf("elastic_net_snv_deriv2_log10_correlation_%06d", seq_along(ids)), ids)

  rename <- function(obj) {

    if (is.data.frame(obj)) {
      for (column in intersect(c("config_id", "member"), names(obj))) {
        hit <- obj[[column]] %in% names(map)
        obj[[column]][hit] <- unname(map[obj[[column]][hit]])
      }
      return(obj)
    }

    if (is.character(obj) && length(obj) == 1 && isTRUE(obj %in% names(map))) return(unname(map[[obj]]))

    if (is.list(obj) && (!is.object(obj) || inherits(obj, "horizons_data"))) {
      obj[] <- lapply(obj, rename)
      if (length(obj) && !is.null(names(obj)) && all(names(obj) %in% names(map))) {
        names(obj) <- unname(map[names(obj)])
      }
    }

    obj

  }

  rename(x)

}

## The labels a later stage prints, which an earlier one must not
LATER_LABELS <- c(data       = "^(Configured|Checks|Validation|Search|Members|Ensemble|Intervals)( |,)",
                  configured = "^(Checks|Validation|Search|Members|Ensemble|Intervals)( |,)",
                  validated  = "^(Validation|Search|Members|Ensemble|Intervals)( |,)",
                  evaluated  = "^(Configured|Members|Ensemble|Intervals)( |,)",
                  fitted     = "^(Configured|Search|Ensemble)( |,)",
                  ensembled  = "^(Configured|Search)( |,)|^predict\\(\\) uses")

## Printed numbers equal the table's to the decimals printed
expect_as_printed <- function(printed, values, digits) {

  expect_true(all(abs(printed - values) <= 0.5 * 10^-digits + 1e-9),
              label = paste(printed, collapse = ", "))

}

## The rows of a printed results table: each line that starts with a rank,
## split into its columns
printed_rows <- function(lines) {

  rows <- grep("^ *[0-9]+ [a-z][a-z0-9_]* {2,}", lines, value = TRUE)

  lapply(strsplit(trimws(rows), " {2,}"), function(cols) {
    first <- strsplit(cols[1], " ", fixed = TRUE)[[1]]
    c(rank = first[1], id = first[2], cols[-1])
  })

}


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


test_that("print() and summary() of an evaluated object add how it was validated and the search", {

  x <- evaluated_fixture()

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})


test_that("print() and summary() of a fitted object show its members, ranked by their own CV", {

  x <- ens_fitted()

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})

test_that("print() and summary() of a fitted object give each flag's line where it fires", {

  x <- flagged_fixture()

  expect_snapshot({
    print(x)
    summary(x)
  }, transform = scrub_summary)

})

test_that("print() and summary() of an ensembled object show the ensemble against its best member, and its members' weights", {

  x <- ensembled_fixture()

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

  expect_named(s, c("class", "data", "selection", "configuration", "checks", "validation", "evaluation", "members",
                    "ensemble", "log"))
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

test_that("summary()'s Search part holds the accessors' tables, and its Validation part what the object records", {

  x <- evaluated_fixture()
  s <- summary(x)

  expect_identical(s$class, "horizons_eval")
  expect_identical(s$evaluation$metrics, collect_metrics(x))
  expect_identical(s$evaluation$notes, collect_notes(x))
  expect_identical(s$evaluation$best, show_best(x, n = Inf))
  expect_identical(s$evaluation$search, x$evaluation$search)
  expect_identical(s$evaluation$counts, c(succeeded = 9L, search_skipped = 0L, failed = 0L))
  expect_identical(s$evaluation$metric, "rmse")

  expect_identical(s$validation[c("scheme", "n_test", "n_train", "cv_folds", "cv_rows", "n_trimmed", "seed")],
                   list(scheme = "random split", n_test = 12L, n_train = 43L, cv_folds = 5, cv_rows = 43L,
                        n_trimmed = 0L, seed = 42L))
  expect_identical(s$validation$response_bound, x$evaluation$response_bound)

})

test_that("summary()'s Members part holds the accessors' tables, and its Search part evaluate()'s", {

  x <- ens_fitted()
  s <- summary(x)

  expect_identical(s$class, "horizons_fit")
  expect_identical(s$members$metrics, collect_metrics(x))
  expect_identical(s$members$notes, collect_notes(x))
  expect_identical(s$members$best, show_best(x, n = Inf))
  expect_identical(s$members$search, x$models$search)
  expect_identical(s$members$results, x$models$results)
  expect_identical(s$members$default, x$models$best_config)
  expect_identical(s$members$default, show_best(x, n = 1)$config_id)
  expect_identical(s$evaluation$metrics, collect_metrics(x, from = "evaluate"))
  expect_identical(s$evaluation$notes, collect_notes(x, from = "evaluate"))
  expect_identical(s$evaluation$best, show_best(x, n = Inf, from = "evaluate"))
  expect_null(s$members$intervals)
  expect_identical(s$validation$cv_rows, length(unique(x$models$cv_predictions$sample_id)))

  ## The figures of the intervals, not the bundles
  flagged <- summary(flagged_fixture())$members$intervals

  expect_named(flagged, c("config_id", "level_default", "test_coverage", "test_mean_width", "n_test"))
  expect_identical(flagged$n_test, c(12L, 12L))

  ## Nothing in the summary is a model
  expect_lt(as.numeric(utils::object.size(s)), as.numeric(utils::object.size(x)) / 4)

})

test_that("the numbers print() shows of a fitted object are its tables'", {

  x    <- ens_fitted()
  rows <- printed_rows(format(x, width = Inf))
  best <- show_best(x, n = Inf)
  cv   <- collect_metrics(x, set = "cv")
  cv   <- cv[cv$.metric == "rmse" & is.na(cv$group), ]

  expect_identical(vapply(rows, `[[`, "", "id"), best$config_id)

  number <- function(i) as.numeric(vapply(rows, `[[`, "", i))
  values <- strsplit(vapply(rows, `[[`, "", 3), " +/- ", fixed = TRUE)

  expect_as_printed(as.numeric(vapply(values, `[[`, "", 1)), best$cv_rmse, 3)
  expect_as_printed(as.numeric(vapply(values, `[[`, "", 2)), cv$std_err[match(best$config_id, cv$config_id)], 3)
  expect_as_printed(number(4), best$test_rmse, 3)
  expect_as_printed(number(5), best$test_rsq_trad, 3)
  expect_as_printed(number(6), best$test_rpd, 2)

  ## Every reading of the summary's sets' tables
  lines <- summary_lines(x)

  for (set in c(cv = "CV", test = "Test", train = "Training")) {

    at    <- which(startsWith(lines, set))[1]
    table <- printed_rows(lines[at + seq_len(nrow(best))])
    name  <- names(which(c(cv = "CV", test = "Test", train = "Training") == set))

    expect_identical(vapply(table, `[[`, "", "id"), best$config_id, info = set)

    for (i in seq_along(METRICS)) {

      metric <- names(METRICS)[i]
      expect_as_printed(as.numeric(vapply(table, `[[`, "", i + 2L)), best[[paste0(name, "_", metric)]],
                        METRIC_DIGITS[[metric]])

    }

  }

})

test_that("the numbers print() shows of an evaluated object are its tables'", {

  x    <- evaluated_fixture()
  rows <- printed_rows(format(x, n = Inf, width = Inf))
  best <- show_best(x, n = Inf)
  cv   <- collect_metrics(x, type = "long", set = "cv")
  cv   <- cv[cv$.metric == "rmse" & is.na(cv$group), ]

  expect_identical(vapply(rows, `[[`, "", "id"), best$config_id)
  expect_identical(vapply(rows, `[[`, "", "rank"), as.character(seq_len(nrow(best))))

  ## CV RMSE +/- its standard error, test RMSE and test RPD, at the decimals printed
  number <- function(i) as.numeric(vapply(rows, `[[`, "", i))
  values <- strsplit(vapply(rows, `[[`, "", 3), " +/- ", fixed = TRUE)

  expect_as_printed(as.numeric(vapply(values, `[[`, "", 1)), best$cv_rmse, 3)
  expect_as_printed(as.numeric(vapply(values, `[[`, "", 2)), cv$std_err[match(best$config_id, cv$config_id)], 3)
  expect_as_printed(number(4), best$test_rmse, 3)
  expect_as_printed(number(5), best$test_rpd, 2)

})

test_that("summary()'s Ensemble part holds the slot's tables, and its Members part the accessors'", {

  x <- ens_built("weighted")
  s <- summary(x)
  e <- x$ensemble

  expect_identical(s$class, "horizons_ensemble")
  expect_identical(s$ensemble$weights, e$weights)
  expect_identical(s$ensemble$metrics, e$metrics)
  expect_identical(s$ensemble$member_metrics, e$member_metrics)
  expect_identical(s$ensemble[c("method", "n_members", "metric", "optimize", "seed", "improvement", "warnings",
                                "runtime_secs")],
                   list(method = "weighted", n_members = nrow(e$weights), metric = x$models$metric,
                        optimize = e$optimize, seed = e$seed, improvement = e$improvement, warnings = e$warnings,
                        runtime_secs = e$runtime_secs))
  expect_identical(unlist(s$ensemble$intervals),
                   unlist(list(level_default = e$uq$level_default, test_coverage = e$uq$test_coverage,
                               test_mean_width = e$uq$test_mean_width, n_test = e$uq$n_test)))
  expect_identical(s$members$metrics, collect_metrics(x))
  expect_identical(s$members$best, show_best(x, n = Inf))

  ## No intervals: none to hold
  expect_null(summary(ens_built("weighted", compute_uq = FALSE))$ensemble$intervals)

})

test_that("the numbers print() shows of an ensembled object are its tables'", {

  testthat::local_reproducible_output()

  x     <- ens_built("weighted")
  e     <- x$ensemble
  lines <- format(x, width = Inf)
  of    <- function(table, m) table$.estimate[table$.metric == m]

  ## The ensemble's test readings, then its best member's and the difference
  readings <- regmatches(lines, regexec("^Ensemble +test RMSE ([0-9.]+), R2 ([0-9.]+), RPD ([0-9.]+)$", lines))
  readings <- as.numeric(unlist(readings[lengths(readings) > 0])[-1])

  expect_as_printed(readings[1:2], c(of(e$metrics, "rmse"), of(e$metrics, "rsq_trad")), 3)
  expect_as_printed(readings[3], of(e$metrics, "rpd"), 2)

  versus <- regmatches(lines, regexec("^ +best member ([0-9.]+), so the ensemble is ([0-9.]+) (better|worse)$", lines))
  versus <- unlist(versus[lengths(versus) > 0])[-1]

  expect_as_printed(as.numeric(versus[1]), min(of(e$member_metrics, "rmse")), 3)
  expect_identical(versus[3], if (e$improvement > 0) "better" else "worse")

  ## The gap is the difference of the two values as printed, so the line
  ## adds up whichever way the stored improvement would round on its own
  ## (the straddling cases are in the wording test below)
  expect_equal(as.numeric(versus[2]), abs(readings[1] - as.numeric(versus[1])), tolerance = 1e-9)

  expect_true(paste0(printed_field("Intervals", ""), format_test_coverage(e$uq)) %in% lines)

  ## The members' rows: in the members' ranking, each with its weight, its CV
  ## value and its test value
  rows <- printed_rows(lines)
  best <- show_best(x, n = Inf)

  expect_identical(vapply(rows, `[[`, "", "id"), best$config_id)
  expect_as_printed(as.numeric(vapply(rows, `[[`, "", 3)), e$weights$coef[match(best$config_id, e$weights$member)], 3)
  expect_as_printed(as.numeric(sub(" .*", "", vapply(rows, `[[`, "", 4))), best$cv_rmse, 3)
  expect_as_printed(as.numeric(vapply(rows, `[[`, "", 5)), best$test_rmse, 3)

  ## summary()'s table: the ensemble's and each member's test reading of
  ## every metric, with the weights
  summed <- summary_lines(x)
  at     <- which(startsWith(summed, "Test ") & grepl("Weight", summed, fixed = TRUE))
  table  <- strsplit(trimws(summed[at + seq_len(nrow(best) + 1)]), " {2,}")

  expect_identical(table[[1]][1], "ensemble")
  expect_identical(vapply(table[-1], function(r) sub("^[0-9]+ ", "", r[1]), ""), best$config_id)

  for (i in seq_along(METRICS)) {

    metric  <- names(METRICS)[i]
    members <- e$member_metrics[e$member_metrics$.metric == metric, ]

    expect_as_printed(as.numeric(table[[1]][i + 1]), of(e$metrics, metric), METRIC_DIGITS[[metric]])
    expect_as_printed(as.numeric(vapply(table[-1], `[[`, "", i + 2)),
                      members$.estimate[match(best$config_id, members$config_id)], METRIC_DIGITS[[metric]])

  }

})

test_that("the Ensemble lines say better, worse or the same, and leave out what was not measured", {

  x <- ensembled_fixture()

  expect_true(printed_field("", "best member 2.121, so the ensemble is 0.021 better") %in% format(x))
  expect_true("Ensemble: 1 test prediction fell outside the response bound and was bound to prevent runaway metrics." %in%
                format(x, width = Inf))

  ## The same when the two print the same: the ensemble's reading beside the
  ## best member's
  best  <- min(x$ensemble$member_metrics$.estimate[x$ensemble$member_metrics$.metric == "rmse"])
  level <- x
  level$ensemble$metrics$.estimate[level$ensemble$metrics$.metric == "rmse"] <- best - 0.0001
  level$ensemble$improvement <- 0.0001

  expect_true(printed_field("Ensemble", "test RMSE 2.121, R2 0.200, RPD 1.15") %in% format(level))
  expect_true(printed_field("", "best member 2.121, the same as the ensemble") %in% format(level))

  ## Values that straddle a rounding boundary: the comparison follows the
  ## printed values, not the improvement rounded on its own
  straddle <- function(ensemble, member) {
    y  <- x
    mm <- y$ensemble$member_metrics
    at <- which(mm$.metric == "rmse" & mm$.estimate == best)
    y$ensemble$member_metrics$.estimate[at] <- member
    y$ensemble$metrics$.estimate[y$ensemble$metrics$.metric == "rmse"] <- ensemble
    y$ensemble$improvement <- member - ensemble
    format(y)
  }

  apart <- straddle(2.1204, 2.1206)

  expect_true(printed_field("Ensemble", "test RMSE 2.120, R2 0.200, RPD 1.15") %in% apart)
  expect_true(printed_field("", "best member 2.121, so the ensemble is 0.001 better") %in% apart)
  expect_true(printed_field("", "best member 2.121, the same as the ensemble") %in% straddle(2.1206, 2.1214))

  ## Worse: the sign of the improvement
  worse <- straddle(2.1300, 2.1214)

  expect_true(printed_field("", "best member 2.121, so the ensemble is 0.009 worse") %in% worse)

  ## Nothing to compare: the readings alone
  none <- x
  none$ensemble$improvement <- NA_real_
  lines <- format(none)

  expect_false(any(grepl("best member", lines, fixed = TRUE)))
  expect_true(printed_field("Ensemble", "test RMSE 2.100, R2 0.200, RPD 1.15") %in% lines)

  ## Intervals not measured, or none
  unmeasured <- x
  unmeasured$ensemble$uq$test_coverage <- NA_real_

  expect_true(printed_field("Intervals", "90% intervals, not measured on the test values") %in% format(unmeasured))

  x$ensemble$uq <- NULL

  expect_true(printed_field("Intervals", "none") %in% format(x))
  expect_true(printed_field("Intervals", "none") %in% format(summary(x)))

})

test_that("the Search line counts what succeeded, had its search skipped and failed, by the object's metric", {

  x <- evaluated_fixture()

  expect_true(printed_field("Search", "9 succeeded, 0 failed; ranked by CV RMSE") %in% format(x))
  expect_true("Configurations, ranked by CV RMSE" %in% format(x))

  ## Ranked by RPD: the header, the columns and the order follow it, and the
  ## test column RPD would repeat is RMSE
  by_rpd <- x
  by_rpd$evaluation$metric <- "rpd"
  lines  <- format(by_rpd)
  at     <- which(lines == "Configurations, ranked by CV RPD")
  table  <- lines[(at + 1):(at + 6)]

  expect_true(printed_field("Search", "9 succeeded, 0 failed; ranked by CV RPD") %in% lines)
  expect_length(at, 1L)
  expect_match(table[1], "^ +CV RPD +Test RPD +Test RMSE$")
  expect_identical(vapply(printed_rows(table), `[[`, "", "id"), show_best(x, metric = "rpd")$config_id)

  ## Skipped and failed configurations are counted; a skip only when there is one
  x$evaluation$results$status[c(1, 2)] <- "search_skipped"
  x$evaluation$results$status[3]       <- "failed"

  expect_true(printed_field("Search", "6 succeeded, 2 search skipped, 1 failed; ranked by CV RMSE") %in% format(x))

  ## Nothing ranked: no table, and where to look
  x$evaluation$results$status <- "failed"
  lines <- format(x)

  expect_true(printed_field("Search", "0 succeeded, 9 failed; ranked by CV RMSE") %in% lines)
  expect_true("No configuration has a CV RMSE; collect_notes(x)" %in% lines)
  expect_false(any(startsWith(lines, "Configurations, ranked")))

})

test_that("print() shows the top five configurations unless n says, and names the columns the width drops", {

  x <- evaluated_fixture()

  expect_length(printed_rows(format(x)), 5)
  expect_true("4 more: show_best(x, n = Inf)" %in% format(x))

  expect_length(printed_rows(format(x, n = 2)), 2)
  expect_true("7 more: show_best(x, n = Inf)" %in% format(x, n = 2))

  expect_length(printed_rows(format(x, n = Inf)), 9)
  expect_false(any(grepl("more: show_best", format(x, n = Inf), fixed = TRUE)))

  ## Narrower than the table: the test columns go from the right, named
  narrow <- format(x, width = 50)

  expect_true(all(cli::ansi_nchar(narrow, type = "width") <= 50))
  expect_true("Not shown: Test RMSE, Test RPD; collect_metrics(x)" %in% narrow)
  expect_match(narrow[which(narrow == "Configurations, ranked by CV RMSE") + 1], "^ +CV RMSE$")

})

test_that("a table too wide for the console drops columns from the right and names them, keeping the id whole", {

  ## At 80 columns, with ids of 47 characters: the evaluated table loses its
  ## test RPD, the fitted one its test R2 and RPD, the ensembled one its
  ## test RMSE beside the weights
  dropped <- list(evaluated = "Not shown: Test RPD; collect_metrics(x)",
                  fitted    = "Not shown: Test R2, Test RPD; collect_metrics(x)",
                  ensembled = "Not shown: Test RMSE; collect_metrics(x)")
  objects <- list(evaluated = evaluated_fixture(), fitted = ens_fitted(), ensembled = ensembled_fixture())

  for (stage in names(objects)) {

    x      <- long_ids(objects[[stage]])
    lines  <- format(x, width = 80)
    rows   <- printed_rows(lines)
    tables <- if (stage == "evaluated") x$evaluation else x$models
    first  <- ranked_ids(tables, tables$metric)[1]

    expect_identical(nchar(first), 47L, info = stage)
    expect_true(all(cli::ansi_nchar(lines, type = "width") <= 80), info = stage)
    expect_true(dropped[[stage]] %in% lines, info = stage)
    expect_identical(rows[[1]][["id"]], first, info = stage)

    ## Wide enough, every column
    expect_false(any(startsWith(format(x, width = Inf), "Not shown: ")), info = stage)

  }

})

test_that("print() shows up to ten members unless n says, and names predict()'s member by its id when it has no rank", {

  x <- ens_fitted()

  expect_length(printed_rows(format(x, n = 2)), 2)
  expect_true("1 more: show_best(x, n = Inf)" %in% format(x, n = 2))
  expect_false(any(grepl("more: show_best", format(x), fixed = TRUE)))

  ## A member with no CV value of the metric has no rank: its row follows
  ## the ranked ones by its id, and predict()'s line names it so
  unranked <- x$models$best_config
  m        <- x$models$metrics
  x$models$metrics$.estimate[m$config_id == unranked & m$set == "cv" & m$.metric == "rmse"] <- NA

  block <- format(x, width = Inf)

  expect_identical(strsplit(trimws(block[which(startsWith(block, "Members, ranked")) + 4]), " {2,}")[[1]],
                   c(unranked, "NA", "2.121", "0.163", "1.14"))
  expect_true(paste0("predict() uses ", unranked, ".") %in% block)

})

test_that("the Intervals line names the member predict() uses, and the members without intervals", {

  x     <- flagged_fixture()
  lines <- format(x, width = Inf)

  expect_true(paste0(printed_field("Intervals", "member 1: "), format_test_coverage(x$models$uq[[x$models$best_config]])) %in% lines)

  ## The second member's bundle gone: the members without intervals named
  x$models$uq <- x$models$uq[x$models$best_config]
  lines <- format(x, width = Inf)
  at    <- which(startsWith(lines, "Intervals"))

  expect_identical(lines[at + 1], printed_field("", "member 2 has no intervals"))

  ## Sam's wording, on the numbers it was drawn from
  expect_identical(format_test_coverage(list(level_default = 0.9, test_coverage = 11 / 12, n_test = 12L,
                                             test_mean_width = 9.2867)),
                   "11 of 12 test values (92%) fell inside their 90% intervals; mean width 9.29")

})

test_that("a configuration whose test predictions the response bound changed gets a line", {

  x      <- evaluated_fixture()
  second <- show_best(x)$config_id[2]
  m      <- x$evaluation$metrics
  at     <- m$config_id == second & m$set == "test"

  x$evaluation$metrics$n_bounded[at] <- 2L

  expect_true(paste("Configuration 2: 2 test predictions fell outside the response bound and were bound",
                    "to prevent runaway metrics.") %in% format(x, width = Inf))

  ## The training predictions' count in summary() only, which shows the
  ## training metrics' table
  x$evaluation$metrics$n_bounded[m$config_id == second & m$set == "train"] <- 1L

  expect_false(any(grepl("training prediction", format(x, width = Inf), fixed = TRUE)))
  expect_true(paste("Configuration 2: 1 training prediction fell outside the response bound and was bound",
                    "to prevent runaway metrics.") %in% summary_lines(x))

})

test_that("each object prints no section of a later stage", {

  stages <- c(print_stages(), list(evaluated = evaluated_fixture(), fitted = ens_fitted(),
                                    ensembled = ensembled_fixture()))

  for (stage in names(stages)) {

    expect_false(any(grepl(LATER_LABELS[[stage]], format(stages[[stage]]))), info = stage)

  }

  ## Nothing of validate() at print length until it has run; at summary
  ## length it says it has not
  expect_false(any(grepl("validate()", format(stages$configured), fixed = TRUE)))
  expect_true(printed_field("Checks", "validate() not run") %in% format(summary(stages$configured)))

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
  expect_true(printed_field("Checks", "validate(): 0 errors") %in% format(no_table))

  no_table$validation$passed <- FALSE
  expect_true(printed_field("Checks", "validate(): 1 or more errors; evaluate() would refuse") %in% format(no_table))

  ## No config slot, no role map, a log that is not a table
  gone <- x
  gone$config        <- NULL
  gone$data$role_map <- NULL
  gone$log           <- "not a table"

  expect_no_error(lines <- format(gone))
  expect_no_error(format(summary(gone)))
  expect_false(any(grepl("^(Configured|Log) ", lines)))

  ## An evaluation whose tables cannot be read, or that names no best
  ## configuration: the counts, and no table
  ev <- evaluated_fixture()
  ev$evaluation$metrics$std_err <- NULL

  expect_no_error(lines <- format(ev))
  expect_no_error(format(summary(ev)))
  expect_true(printed_field("Search", "9 succeeded, 0 failed; ranked by CV RMSE") %in% lines)
  expect_false(any(startsWith(lines, "Configurations, ranked")))
  expect_null(summary(ev)$evaluation$metrics)

  ev <- evaluated_fixture()
  ev$evaluation$best_config <- NA_character_
  ev$evaluation$n_test      <- NULL
  ev$config$tuning          <- NULL

  expect_no_error(lines <- format(ev))
  expect_true(printed_field("Validation", "test set of NA samples (random split);") %in% lines)

  ## An ensemble slot whose tables cannot be read, whose bundle is not one,
  ## or whose members' slot is gone: no readings to show, so no section, as
  ## the Members section shows no table without its tables
  ens <- ensembled_fixture()
  ens$ensemble$weights        <- "not a table"
  ens$ensemble$member_metrics <- tibble::tibble(.metric = "rmse")
  ens$ensemble$metrics        <- NULL
  ens$ensemble$uq             <- "not a bundle"

  expect_no_error(lines <- format(ens))
  expect_no_error(summed <- format(summary(ens)))
  expect_match(lines[1], "horizons_ensemble: weighted", fixed = TRUE)
  expect_false(any(startsWith(c(lines, summed), "Ensemble ")))

  ens$models <- NULL

  expect_no_error(lines <- format(ens))
  expect_no_error(format(summary(ens)))
  expect_false(any(startsWith(lines, "Members")))

})

test_that("the Checks line says evaluate() would refuse when a check is an error", {

  x <- print_stages()$validated
  x$validation$passed <- FALSE
  x$validation$checks$status[3]   <- "fail"
  x$validation$checks$severity[3] <- "ERROR"

  expect_true(printed_field("Checks", "validate(): 1 error, 1 warning; evaluate() would refuse") %in% format(x))
  expect_true(printed_field("", "failed: Sample size (warning), Outcome variance (error)") %in% format(summary(x)))

})


## ---------------------------------------------------------------------------
## What each line reads, on records the fixtures do not hold
## ---------------------------------------------------------------------------

test_that("summary() says an outlier check that did not run, rather than counting what it found", {

  x <- print_stages()$validated

  ## validate() records a check it could not run as "not run: <why>" and
  ## stores no ids for it
  x$validation$checks$value[x$validation$checks$check_id == "P006"] <- "not run: the outcome's IQR is zero"
  x$validation$outliers$response_ids <- character(0)

  s <- summary(x)

  expect_true(printed_field("", "outliers flagged: 1 spectral, response not run (the outcome's IQR is zero); 0 removed") %in%
                summary_lines(x))
  expect_identical(s$checks$response_not_run, "the outcome's IQR is zero")
  expect_identical(s$checks$n_response, NA_integer_)
  expect_identical(s$checks$n_spectral, 1L)
  expect_null(s$checks$spectral_not_run)

})

test_that("print() and summary() read a slot below config or validation that is not a list as absent", {

  x <- print_stages()$validated
  x$config$tuning     <- 5L
  x$config$expansion  <- "not a list"
  x$validation$outliers <- "not a list"

  expect_no_error(format(x))
  expect_no_error(format(summary(x)))

  ## And a config slot that is not a list, on the modeled objects
  for (obj in list(evaluated_fixture(), ens_fitted())) {

    obj$config <- "not a list"

    expect_no_error(format(obj))
    expect_no_error(format(summary(obj)))

  }

})

test_that("the header goes on a line of its own when it does not fit on the rule, rather than being cut", {

  fx    <- ens_fitted()
  lines <- format(fx, width = 50)

  expect_match(lines[1], "^-- horizons_fit -+$")
  expect_identical(lines[2], "3 members, the top 3 of 9 configurations, refit")
  expect_true(all(cli::ansi_nchar(lines, type = "width") <= 50))

  ## Where it fits, on the rule
  expect_match(format(fx, width = 80)[1], "^-- horizons_fit: 3 members, the top 3 of 9 configurations, refit -+$")

  ## width = Inf draws the rule at the console's width, and fits the header
  ## to that, on a console too narrow for it
  withr::local_options(cli.width = 40)

  for (lines in list(format(fx, width = Inf), utils::capture.output(print(fx, width = Inf)))) {

    expect_match(lines[1], "^-- horizons_fit -+$")
    expect_identical(lines[2], "3 members, the top 3 of 9 configurations, refit")

  }

})

test_that("print() refuses an n or width it cannot take as print()", {

  x <- print_stages()$data

  err <- tryCatch(print(x, width = 0), error = function(e) e)

  expect_s3_class(err, "horizons_error_input")
  expect_identical(rlang::call_name(err$call), "print")

})

test_that("summary() reads the response bound and the seed as the one readers do, on an evaluation run with the bound off", {

  x <- evaluated_fixture()
  x$evaluation$control$response_bound <- FALSE

  s <- summary(x)

  expect_null(s$validation$response_bound)
  expect_true(any(grepl("response bound: not applied", format(s), fixed = TRUE)))

  ## On, as the fixture ran: the bound it recorded
  expect_identical(summary(evaluated_fixture())$validation$response_bound, evaluated_fixture()$evaluation$response_bound)

  ## The seed is the root the object records last
  for (obj in list(evaluated_fixture(), ens_fitted(), ensembled_fixture())) {
    expect_identical(summary(obj)$validation$seed, recorded_seed(obj))
  }

})

test_that("summary() of a fit whose members' CV ran on fewer rows than the search's gives both counts", {

  fx   <- ens_fitted()
  cv   <- fx$models$cv_predictions
  held <- utils::head(unique(cv$sample_id), 9)

  ## As if a calibration set of nine had been held out of the members' folds
  fx$models$cv_predictions <- cv[!cv$sample_id %in% held, , drop = FALSE]

  folds <- paste0("CV of ", count_of(fx$evaluation$scoring$settings$cv_folds, "fold"), " on ")

  expect_true(printed_field("", paste0(folds, "43 for the search, 34 for the members")) %in% summary_lines(fx))

  ## print() shows the members' table alone, and its count
  expect_true(printed_field("", paste0(folds, "34")) %in% format(fx, width = Inf))

  ## Counts that agree are said once
  expect_true(printed_field("", paste0(folds, "43")) %in% summary_lines(ens_fitted()))

})

test_that("the members table's n counts the ranked members, which show_best() lists, and the others always show", {

  ## Two ranked members and a failed one
  x <- flagged_fixture()
  x$models$results$cv_above_test <- FALSE
  ranked <- ranked_ids(x$models, x$models$metric)
  failed <- x$models$results$config_id[x$models$results$status == "failed"]

  expect_length(ranked, 2L)

  ## Every ranked member shown: no pointer, though a failed one follows
  two <- format(x, n = 2, width = Inf)

  expect_identical(vapply(printed_rows(two), `[[`, "", "id"), ranked)
  expect_false(any(grepl("more: show_best", two, fixed = TRUE)))
  expect_true(any(grepl(paste0("^ +", failed, " +failed$"), two)))

  ## One ranked member cut: one more, which show_best() lists, and the
  ## failed one still shown
  one <- format(x, n = 1, width = Inf)

  expect_true("1 more: show_best(x, n = Inf)" %in% one)
  expect_true(any(grepl(paste0("^ +", failed, " +failed$"), one)))
  expect_identical(length(ranked) - length(printed_rows(one)), 1L)

})

test_that("the CV above test line prints the test RPD the check compared, over the rows inside the training fences after a trim", {

  fx     <- ens_fitted()
  ranked <- ranked_ids(fx$models, fx$models$metric)
  flag   <- ranked[2]
  at     <- fx$models$results$config_id == flag

  fx$models$results$cv_above_test[at] <- TRUE

  ## A trim whose fences leave out the four highest test values, so the
  ## check compared the test RPD over the other eight
  preds <- fx$models$test_predictions[fx$models$test_predictions$config_id == flag, , drop = FALSE]
  upper <- sort(preds$truth)[8]

  fx$evaluation$response_trim <- list(outcome = "Bulk_C", method = "iqr", threshold = 1.5, fences_from = "training",
                                      lower = min(preds$truth) - 1, upper = upper, n_training = 44L,
                                      trimmed_ids = "a training row", skipped = NA_character_)

  metrics  <- collect_metrics(ens_fitted())
  inside   <- preds$truth <= upper
  compared <- rpd_vec(preds$truth[inside], preds$.pred[inside])
  table    <- reading_of(metrics, flag, "test", "rpd")
  cv       <- reading_of(metrics, flag, "cv", "rpd")

  ## The two readings differ at the decimals printed
  expect_false(identical(fmt_num(compared, 2), fmt_num(table, 2)))

  expect_true(paste0("CV above test: member 2 (test RPD ", fmt_num(compared, 2), ", CV RPD ", fmt_num(cv, 2), ")") %in%
                format(fx, width = Inf))
  expect_equal(summary(fx)$members$cv_above_test$test_rpd, compared)

  ## Without a trim, the tables' test RPD, which the check compared
  fx$evaluation$response_trim <- NULL

  expect_true(paste0("CV above test: member 2 (test RPD ", fmt_num(table, 2), ", CV RPD ", fmt_num(cv, 2), ")") %in%
                format(fx, width = Inf))

})

test_that("the Weight column is one column as long as the members, blank where a weight cannot be read", {

  ## Only the weights unreadable: the members' readings still print, and no
  ## member row carries the header's word
  ens <- ensembled_fixture()
  ens$ensemble$weights <- "not a table"

  summed <- summary_lines(ens)
  at     <- which(startsWith(summed, "Test ") & grepl("Weight", summed, fixed = TRUE))
  rows   <- summed[at + 1:4]

  expect_length(at, 1L)
  expect_false(any(grepl("Weight", rows, fixed = TRUE)))
  expect_identical(vapply(strsplit(trimws(rows), " {2,}"), length, integer(1)), rep(7L, 4))

  ## A weight that is NA reads blank in both tables
  ens <- ensembled_fixture()
  ens$ensemble$weights$coef[1] <- NA
  member <- ens$ensemble$weights$member[1]

  printed <- grep(member, format(ens, width = Inf), value = TRUE, fixed = TRUE)
  summed  <- grep(member, summary_lines(ens), value = TRUE, fixed = TRUE)

  expect_false(any(grepl("\\bNA\\b", c(printed, summed))))

})

test_that("an ensemble's readings print without the columns only the bound's line reads", {

  ## As an ensemble saved before the response bound's counts were recorded
  old <- ensembled_fixture()
  old$ensemble$metrics$n_bounded        <- NULL
  old$ensemble$member_metrics$n_bounded <- NULL

  ## And without a warning about the column they lack
  expect_no_warning(lines <- format(old))
  expect_no_warning(format(summary(old)))

  expect_true(printed_field("Ensemble", "test RMSE 2.100, R2 0.200, RPD 1.15") %in% lines)
  expect_true(printed_field("", "best member 2.121, so the ensemble is 0.021 better") %in% lines)
  expect_false(any(grepl("fell outside the response bound", lines, fixed = TRUE)))

})

test_that("the Ensemble line wraps with the hanging indent the other sections use", {

  lines <- format(ensembled_fixture(), width = 60)
  at    <- which(startsWith(lines, printed_field("", "best member")))

  expect_length(at, 1L)
  expect_identical(lines[at + 1], paste0(strrep(" ", PRINT_LABEL_WIDTH + 2), "better"))

})

test_that("a fit whose members are every configuration says so in its header", {

  fx      <- ens_fitted()
  members <- fx$models$results$config_id

  every <- fx
  every$evaluation$results <- every$evaluation$results[every$evaluation$results$config_id %in% members, , drop = FALSE]

  expect_match(format(every, width = Inf)[1], "horizons_fit: 3 members, from all 3 configurations, refit", fixed = TRUE)

  one <- every
  one$models$results       <- one$models$results[1, , drop = FALSE]
  one$evaluation$results   <- one$evaluation$results[1, , drop = FALSE]

  expect_match(format(one, width = Inf)[1], "horizons_fit: 1 member, from 1 configuration, refit", fixed = TRUE)

  ## Fewer members than configurations: the top of them
  expect_match(format(fx, width = Inf)[1], "horizons_fit: 3 members, the top 3 of 9 configurations, refit", fixed = TRUE)

})

test_that("every label fits its column with room before its value", {

  labels <- c("Data", "Selection", "Configured", "Checks", "Validation", "Search", "Members", "Ensemble",
              "Intervals", "Log")

  expect_true(all(nchar(labels) + 2L <= PRINT_LABEL_WIDTH))
  expect_true(printed_field("Configured", "6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1 feature selection") %in%
                format(print_stages()$configured, width = Inf))

})

test_that("the cli the package requires has what the printed lines and messages call", {

  ## ansi_collapse()'s sep2 is cli 3.6.2's; DESCRIPTION requires at least it
  expect_true("sep2" %in% names(formals(cli::ansi_collapse)))
  imports <- read.dcf(system.file("DESCRIPTION", package = "horizons"), fields = "Imports")[1, "Imports"]

  expect_match(imports, "cli \\(>= 3\\.6\\.2\\)")

})


## ---------------------------------------------------------------------------
## Width, Unicode and the arguments
## ---------------------------------------------------------------------------

test_that("print() and summary() draw in plain text where the console cannot show Unicode", {

  testthat::local_reproducible_output(unicode = FALSE)

  for (x in c(print_stages(), list(evaluated_fixture(), ens_fitted(), flagged_fixture(), ensembled_fixture()))) {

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

  ## The tables' standard errors with their sign, within the width
  ev <- format(evaluated_fixture())
  fx <- c(format(flagged_fixture()), format(summary(flagged_fixture())))

  expect_true(all(cli::ansi_nchar(c(ev, fx), type = "width") <= 60))
  expect_true(any(grepl("^1 plsr_raw_sqrt_none_8af1ca +2[.]131 ± 0[.]175", ev)))
  expect_true(any(grepl("^1 plsr_raw_log_none_f34a30 +2[.]347 ± 0[.]221", fx)))
  expect_true(any(grepl("^CV +RMSE +RRMSE +R² ", fx)))

})

test_that("print(width = ) sets the width, and Inf wraps nothing", {

  x <- print_stages()$configured

  narrow <- format(x, width = 50)
  wide   <- format(x, width = Inf)

  expect_true(all(cli::ansi_nchar(narrow, type = "width") <= 50))
  expect_identical(cli::ansi_nchar(narrow[1], type = "width"), 50L)
  expect_gt(length(narrow), length(wide))
  expect_length(grep("^Configured ", wide), 1)
  expect_false(any(startsWith(wide, strrep(" ", PRINT_LABEL_WIDTH))))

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

  expect_identical(lines, c(printed_field("Data", "first value"), printed_field("", "second value")))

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

test_that("sym() and metric_label() fall back to plain text where the console cannot show Unicode", {

  withr::local_options(cli.unicode = FALSE)
  expect_identical(vapply(c("range", "plus_minus", "per_cm"), sym, character(1)),
                   c(range = " to ", plus_minus = "+/-", per_cm = "cm-1"))
  expect_identical(metric_label("rsq_trad"), "R2")

  withr::local_options(cli.unicode = TRUE)
  expect_identical(vapply(c("range", "plus_minus", "per_cm"), sym, character(1)),
                   c(range = "–", plus_minus = "±", per_cm = "cm⁻¹"))
  expect_identical(metric_label("rsq_trad"), "R²")

})
