## ---------------------------------------------------------------------------
## Tests: fit() started cold
## ---------------------------------------------------------------------------
## fit() on a configured object with one configuration and no evaluation
## (#45): it draws the split evaluate() would draw and records an unscreened
## evaluation. Each block builds its own objects.


## =========================================================================
## Cold start: a configured object with one configuration (#45)
## =========================================================================
## With one configuration there is nothing for evaluate() to screen, so fit()
## takes the configured object, draws the split evaluate() would draw at the
## same seed, and re-tunes from a space-filling grid where evaluate()'s
## parameters would otherwise seed it.

describe("fit() - cold start from one configuration (#45)", {

  ## make_eval_object() is configured, not evaluated (helper-fixtures.R)
  obj <- make_eval_object(n = 60, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L

  cold_out <- utils::capture.output(
    cold <- suppressWarnings(
      fit(obj, compute_uq = FALSE, compute_ad = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
    )
  )

  ## The same configuration through evaluate(), at the same seed
  ev <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L))

  warm_out <- utils::capture.output(
    warm <- suppressWarnings(
      fit(ev, compute_uq = FALSE, compute_ad = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
    )
  )

  it("fits a configured object without evaluate(), and predict() works on it", {

    expect_identical(class(cold), c("horizons_fit", "horizons_eval", "horizons_data", "list"))
    expect_identical(validate_horizons_fit(cold), cold)
    expect_identical(names(cold$models$workflows), "cfg_001")

    new_data <- obj$data$analysis[1:5, setdiff(names(obj$data$analysis), "SOC")]
    p        <- predict(cold, new_data, interval = FALSE)

    expect_identical(p$sample_id, new_data$sample_id)
    expect_true(all(is.finite(p$.pred)))

  })

  it("records an unscreened evaluation: one not_evaluated configuration, no readings, no parameters, no scoring record", {

    rec <- cold$evaluation

    expect_false(rec$screened)
    expect_identical(rec$best_config, "cfg_001")

    ## The metric the configuration was tuned by: the default, or the one
    ## fit() is given
    expect_identical(rec$metric, "rmse")
    expect_identical(cold_start_evaluation(obj, "mae", 42L, log_open("fit"))$evaluation$metric, "mae")
    ## The tables evaluate() writes: one results row, not evaluated, and a
    ## search row of NAs; no reading, parameter, candidate or note
    expect_identical(rec$results, tibble::tibble(config_id = "cfg_001", outcome = "SOC",
                                                 status = "not_evaluated", runtime_secs = NA_real_))
    expect_identical(rec$search, tibble::tibble(config_id = "cfg_001", outcome = "SOC",
                                                below_prune_threshold = NA, bayes_iter = NA_integer_,
                                                bayes_stop = NA_character_))

    empty <- empty_tables("evaluation")

    for (name in c("metrics", "params", "notes", "candidates")) {
      expect_identical(rec[[name]], empty[[name]], label = name)
    }

    ## Nothing was scored, so there is no scoring record, nor a bound any
    ## reading was scored under, and the record passes the rules the
    ## validator holds evaluate()'s to
    expect_true("scoring" %in% names(rec))
    expect_null(rec$scoring)
    expect_true("response_bound" %in% names(rec))
    expect_null(rec$response_bound)
    expect_identical(table_findings(rec, "cfg_001", "SOC", slot = "evaluation"), character(0))
    expect_identical(validate_horizons_eval(cold), cold)
    expect_equal(rec$n_train + rec$n_test, 60)

  })

  it("gives the member's tables from the accessors, and no rows of evaluate()'s on a cold start", {

    ## The member's own readings, by default
    expect_identical(collect_metrics(cold)[names(cold$models$metrics)], cold$models$metrics)
    expect_identical(unique(collect_metrics(cold)$config_id), "cfg_001")
    expect_identical(show_best(cold)$config_id, "cfg_001")

    ## Nothing was evaluated
    expect_identical(nrow(collect_metrics(cold, from = "evaluate")), 0L)
    expect_identical(nrow(collect_notes(cold, from = "evaluate")), 0L)
    expect_identical(nrow(show_best(cold, from = "evaluate")), 0L)

    ## A fitted object returns the evaluation it was fitted from on request
    expect_gt(nrow(collect_metrics(ev)), 0L)
    expect_identical(collect_metrics(warm, from = "evaluate"), collect_metrics(ev))
    expect_identical(collect_notes(warm, from = "evaluate"), collect_notes(ev))
    expect_identical(show_best(warm, from = "evaluate"), show_best(ev))
    expect_identical(collect_metrics(warm)[names(warm$models$metrics)], warm$models$metrics)

  })

  it("holds out the rows evaluate() holds out at the same seed", {

    expect_identical(cold$evaluation$split$in_id, ev$evaluation$split$in_id)

    ## Both fit on evaluate()'s training rows, so neither on its test rows
    train_ids <- rsample::training(ev$evaluation$split)$sample_id

    expect_setequal(unique(cold$models$cv_predictions$sample_id), train_ids)
    expect_setequal(unique(warm$models$cv_predictions$sample_id), train_ids)

  })

  it("holds out evaluate()'s rows when some outcomes are NA", {

    skip_unless_slow_tier()

    with_na <- obj
    with_na$data$analysis$SOC[c(2, 9, 30)] <- NA_real_

    cold_na <- suppressWarnings(
      fit(with_na, compute_uq = FALSE, compute_ad = FALSE, seed = 7L)
    )
    ev_na <- suppressWarnings(
      evaluate(with_na, prune = FALSE, seed = 7L)
    )

    expect_named(cold_na$evaluation$split$data, c("sample_id", "SOC"))
    expect_identical(cold_na$evaluation$split$data, ev_na$evaluation$split$data)
    expect_identical(cold_na$evaluation$split$in_id, ev_na$evaluation$split$in_id)

  })

  it("prints and records the space-filling start", {

    expect_true(any(grepl("Cold start: no warm-start parameters; grid of 2 points",
                          cold_out, fixed = TRUE)))

    ## At bayesian_iter = 0 the cold start grids only, as evaluate() does, and
    ## the header and one note say no search ran and how to run one, rather
    ## than "0 iterations"
    none <- paste0("none (`bayesian_iter = 0`), so the member keeps the grid's best; ",
                   "`configure(bayesian_iter = )` above 0 searches from the grid")
    expect_true(paste0("\u2502  Bayesian: ", none) %in% cold_out)
    expect_false(any(grepl("0 iterations", cold_out, fixed = TRUE)))

    notes <- cold$log$message[cold$log$verb == "fit" & cold$log$type == "note"]
    expect_identical(sum(notes == paste0("The cold start's Bayesian search, as evaluate()'s: ", none, ".")), 1L)
    expect_false(cold$models$search$warm_start)
    expect_identical(cold$models$search$start_grid_size, 2L)

    ## No parameters of evaluate()'s to keep: the best candidate, and no
    ## record of a move
    expect_identical(cold$models$search$retune_moved, NA)

    ## Its search's candidates, the one kept chosen in both tables, as a
    ## configuration's
    expect_gt(nrow(cold$models$candidates), 0L)
    expect_identical(unique(cold$models$candidates$config_id), "cfg_001")
    expect_identical(table_findings(cold$models, "cfg_001", "SOC", slot = "models"), character(0))
    expect_false(any(grepl("Re-tune:", cold_out, fixed = TRUE)))

  })

  it("records a warm start on the evaluate() path and prints no space-filling note", {

    expect_true(warm$models$search$warm_start)
    expect_false(any(grepl("space-filling", warm_out, fixed = TRUE)))
    expect_false(is.na(warm$models$search$retune_moved))

  })

  it("says in the tree that it started cold from a configured object", {

    expect_true(any(grepl("Cold start: 1 configuration, not screened by evaluate()",
                          cold_out, fixed = TRUE)))
    expect_true(any(grepl("horizons_data → horizons_fit", cold_out, fixed = TRUE)))
    expect_false(any(grepl("Cold start", warm_out, fixed = TRUE)))

  })

  ## The Evaluation section of print() or summary(): the lines after its
  ## heading, up to the blank line that ends it.
  evaluation_section <- function(out) {
    start <- which(out == "Evaluation")[1]
    end   <- start + which(out[-seq_len(start)] == "")[1]
    out[(start + 1):(end - 1)]
  }

  it("prints and summarizes the record as unevaluated, and nothing else", {

    only_line <- "   └─ Configs evaluated: none (fit() started cold from 1 configuration)"

    ## No success count, results, rank metric or runtime to contradict it
    expect_identical(evaluation_section(utils::capture.output(print(cold))), only_line)
    expect_identical(evaluation_section(utils::capture.output(summary(cold))), only_line)
    expect_false(any(grepl("none (fit() started cold", utils::capture.output(print(warm)),
                           fixed = TRUE)))

  })

  it("closes print()'s evaluation branch on its last line, cold or not", {

    ## A fitted object's Best line used to stay open (├─)
    warm_section <- evaluation_section(utils::capture.output(print(warm)))
    expect_match(warm_section[length(warm_section)], "^   └─ Best: ")
    expect_false(any(grepl("└─", warm_section[-length(warm_section)], fixed = TRUE)))

    ## Nothing succeeded: Successful is the last line, and used to stay open
    none_succeeded <- ev
    none_succeeded$evaluation$results$status <- "search_skipped"

    none_section <- evaluation_section(utils::capture.output(print(none_succeeded)))
    expect_identical(none_section[length(none_section)], "   └─ Successful: 0")

  })

  ## A cold start's tuning is its configuration's only tuning and stands in
  ## for evaluate()'s, so it runs evaluate()'s budget, bayesian_iter; a
  ## final_bayesian_iter, the re-tune's budget, is not read
  cold_member <- function(config_row, search = list(), split_F = NULL) {
    mock_member(config_row$config_id, params = list(mtry = 2L, min_n = 5L),
                search = utils::modifyList(list(warm_start = FALSE, start_grid_size = 2L, retune_moved = NA),
                                           search),
                split_F = split_F)
  }

  it("runs bayesian_iter, as evaluate() would, and prints it as the budget, not final_bayesian_iter", {

    budget <- obj
    budget$config$tuning$bayesian_iter       <- 1L
    budget$config$tuning$final_bayesian_iter <- 0L
    seen   <- NULL

    out <- utils::capture.output(
      got <- testthat::with_mocked_bindings(
        collect_warnings(
          fit(budget, compute_uq = FALSE, compute_ad = FALSE, seed = 42L, control = control_horizons(verbose = TRUE)),
          class = "horizons_warning_input"
        ),
        fit_single_config = function(config_row, ..., final_bayesian_iter, split_F) {
          seen <<- final_bayesian_iter
          cold_member(config_row, search = list(bayes_iter = 1L, bayes_stop = "no_improve"), split_F = split_F)
        },
        .package = "horizons"
      )
    )

    ## The member is handed bayesian_iter, which the budget raises to ten
    ## points a tuned parameter as in evaluate(): rf's two from a grid of two
    expect_identical(seen, 1L)
    search <- paste0("1 iterations (`bayesian_iter`) from a space-filling grid ",
                     "(raised to 18 for rf: at least 10 points a tuned parameter)")
    expect_true(paste0("\u2502  Bayesian: ", search) %in% out)

    notes <- got$value$log$message[got$value$log$verb == "fit" & got$value$log$type == "note"]
    expect_identical(sum(notes == paste0("The cold start's Bayesian search, as evaluate()'s: ", search, ".")), 1L)

    ## A search the stopping rule ended is the cold start's, not a re-tune's
    expect_true(any(startsWith(notes, "The cold start's Bayesian search stopped early in 1 of the 1 member it ran in")))
    expect_false(any(grepl("re-tune", notes, fixed = TRUE)))

    ## final_bayesian_iter at 0 is not set, so nothing is ignored
    expect_length(got$warnings, 0L)

  })

  it("ignores a final_bayesian_iter above 0, saying so once with an input warning on the log", {

    budget <- obj
    budget$config$tuning$bayesian_iter       <- 0L
    budget$config$tuning$final_bayesian_iter <- 7L
    seen   <- NULL

    got <- testthat::with_mocked_bindings(
      collect_warnings(
        fit(budget, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
        class = "horizons_warning_input"
      ),
      fit_single_config = function(config_row, ..., final_bayesian_iter, split_F) {
        seen <<- final_bayesian_iter
        cold_member(config_row, split_F = split_F)
      },
      .package = "horizons"
    )

    expect_identical(seen, 0L)
    expect_length(got$warnings, 1L)

    msg <- paste0("`final_bayesian_iter` is ignored on a cold start, which tunes its one configuration as ",
                  "`evaluate()` would, by `bayesian_iter` (0); `final_bayesian_iter` sets the re-tune of ",
                  "`evaluate()`'s members only.")
    expect_match(gsub("\\s+", " ", conditionMessage(got$warnings[[1]])), msg, fixed = TRUE)

    log <- got$value$log
    expect_identical(log$message[log$verb == "fit" & log$type == "warning" & log$topic %in% "input"], msg)

  })

  it("names a member gridded whole in its header, in place of a search it never runs", {

    whole <- obj
    whole$config$configs$model <- "plsr"

    ## Stop at the first member: only the header is under test
    out <- utils::capture.output(
      testthat::with_mocked_bindings(
        tryCatch(
          suppressWarnings(
            fit(whole, compute_uq = FALSE, compute_ad = FALSE, control = control_horizons(verbose = TRUE))
          ),
          horizons_error_all_members_failed = function(e) NULL
        ),
        fit_single_config = function(...) {
          mock_member("cfg_001", status = "failed", runtime_secs = 0)
        },
        .package = "horizons"
      )
    )

    expect_true("\u2502  Bayesian: none; plsr gridded whole" %in% out)
    expect_false(any(grepl("iterations from a space-filling grid", out, fixed = TRUE)))

  })

  ## The CV-above-test check compares the test RPD with fit()'s own
  ## out-of-fold CV on the fit rows, not with evaluate()'s, so a cold start
  ## has what the check needs.
  it("checks CV above test against its own cross-validation, which a cold start has", {

    res <- cold$models$results

    expect_true(is.finite(metric_of(cold$models, "rpd", "cv")))
    expect_true(is.finite(unname(metric_values(cold$models, "cv", "rpd", "std_err"))))
    expect_type(res$cv_above_test, "logical")
    expect_false(is.na(res$cv_above_test))

  })

  it("re-fits a cold-started fit as a cold start, keeping its recorded metric", {

    skip_unless_slow_tier()

    cold_rmse <- suppressWarnings(
      fit(obj, metric = "rmse", compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
    )

    again_out <- utils::capture.output(
      again <- suppressWarnings(
        fit(cold_rmse, compute_uq = FALSE, compute_ad = FALSE, seed = 42L, control = control_horizons(verbose = TRUE))
      )
    )

    expect_s3_class(again, "horizons_fit")
    expect_false(again$evaluation$screened)
    expect_identical(again$evaluation$split$in_id, cold$evaluation$split$in_id)

    ## metric = NULL carries the recorded one, as it carries evaluate()'s
    expect_identical(again$evaluation$metric, "rmse")
    expect_identical(again$models$metric, "rmse")

    expect_true(any(grepl("horizons_fit → horizons_fit", again_out, fixed = TRUE)))

  })

  ## evaluate() and the cold start both write `screened`, so an evaluation
  ## without it is not a current object (#130). It is refused before any
  ## member is re-tuned, not by the fit validator after all of them are.
  it("refuses an evaluation without `screened` before fitting anything", {

    legacy <- ev
    legacy$evaluation$screened <- NULL

    expect_false("screened" %in% names(legacy$evaluation))

    local_mocked_bindings(
      fit_single_config = function(...) stop("fit_single_config() was called")
    )

    err <- expect_error(
      fit(legacy, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
      class = "horizons_error_validation"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "missing", fixed = TRUE)
    expect_match(msg, "screened", fixed = TRUE)
    expect_match(msg, "Re-run evaluate()", fixed = TRUE)

  })

  it("names every missing evaluation key in the refusal", {

    legacy <- ev
    legacy$evaluation$recipe        <- NULL
    legacy$evaluation$response_trim <- NULL

    local_mocked_bindings(
      fit_single_config = function(...) stop("fit_single_config() was called")
    )

    err <- expect_error(
      fit(legacy, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
      class = "horizons_error_validation"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "response_trim", fixed = TRUE)
    expect_match(msg, "recipe", fixed = TRUE)

  })

  it("is refused by ensemble(), as any single-member fit is", {

    expect_error(ensemble(cold), "needs at least 2 fitted members; `x` has 1",
                 fixed = TRUE, class = "horizons_error_input")

  })

  it("refuses more than one configuration, naming evaluate()", {

    two <- make_eval_object(n = 60, n_configs = 2)

    err <- expect_error(fit(two), class = "horizons_error_input")

    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "can start without `evaluate()` only from a single configuration", fixed = TRUE)
    expect_match(msg, "2 configurations", fixed = TRUE)

  })

  it("names an outcome column the analysis table lacks", {

    ## fit() validates the object at its door, before the cold start reads
    ## the outcome, so this is the refusal a user meets, not "All outcome
    ## values are NA".
    gone <- make_eval_object(n = 60, n_configs = 1)
    outcome <- gone$data$role_map$variable[gone$data$role_map$role == "outcome"]
    gone$data$analysis[[outcome]] <- NULL

    err <- expect_error(fit(gone), class = "horizons_error_validation")

    expect_true(any(grepl(paste0("missing from analysis: \"", outcome, "\""), err$findings, fixed = TRUE)))

  })

  it("records evaluation$recipe as evaluate() does, and builds its recipe from it (#62)", {

    expect_identical(cold$evaluation$recipe, ev$evaluation$recipe)

    ## A non-default record reaches both the evaluation record and the re-tune
    tuned <- obj
    tuned$config$recipe <- list(sg_window = 7L, pca_threshold = 0.9)

    seen <- NULL

    testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(
          fit(tuned, compute_uq = FALSE, compute_ad = FALSE)
        ),
        horizons_error_all_members_failed = function(e) NULL
      ),
      fit_single_config = function(...) {
        seen <<- list(...)[c("sg_window", "pca_threshold")]
        mock_member("cfg_001", status = "failed", runtime_secs = 0)
      },
      .package = "horizons"
    )

    expect_identical(seen, list(sg_window = 7L, pca_threshold = 0.9))
    ## The helper draws the split, and rsample warns about thin quantiles
    record <- suppressWarnings(cold_start_evaluation(tuned, NULL, 42L))

    expect_identical(record$evaluation$recipe,
                     list(sg_window = 7L, sg_window_cm = 14, pca_threshold = 0.9))

  })

  it("refuses a Savitzky-Golay window as wide as the spectrum, as evaluate() does (#62)", {

    ## make_eval_object() has 10 spectral columns
    wide <- obj
    wide$config$recipe <- list(sg_window = 11L, pca_threshold = 0.995)

    ran <- 0L

    err <- testthat::with_mocked_bindings(
      tryCatch(fit(wide, seed = 42L), error = function(e) e),
      fit_single_config = function(...) { ran <<- ran + 1L; NULL },
      .package = "horizons"
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(conditionMessage(err), "11 grid points (22 cm", fixed = TRUE)
    expect_match(conditionMessage(err), "10 spectral columns", fixed = TRUE)
    expect_identical(ran, 0L)

  })

  it("refuses a window method on an axis with a gap in it, as evaluate() does", {

    ## 40 bands 2 cm-1 apart less the 15 from 3954 to 3926: one gap of 32 cm-1
    gapped <- delete_axis_columns(make_eval_object(n = 60, n_wn = 40, n_configs = 1),
                                  paste0("wn_", seq(3954, 3926, by = -2)))
    gapped$config$configs$preprocessing <- "deriv1"

    ran <- 0L

    err <- testthat::with_mocked_bindings(
      tryCatch(fit(gapped, seed = 42L), error = function(e) e),
      fit_single_config = function(...) { ran <<- ran + 1L; NULL },
      .package = "horizons"
    )

    expect_s3_class(err, "horizons_error_input")
    expect_match(conditionMessage(err), "3924 to 3956 cm", fixed = TRUE)
    expect_match(conditionMessage(err), "\"deriv1\" runs a window along it", fixed = TRUE)
    expect_identical(ran, 0L)

    ## raw reads each column on its own, so the same axis starts cold
    gapped$config$configs$preprocessing <- "raw"

    testthat::with_mocked_bindings(
      tryCatch(suppressWarnings(fit(gapped, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
               error = function(e) e),
      fit_single_config = function(...) { ran <<- ran + 1L; NULL },
      .package = "horizons"
    )

    expect_identical(ran, 1L)

  })

  it("refuses a training part with no more rows than folds, as evaluate() does", {

    ## 4 rows: 3 in the training part, for 3 folds. fit()'s own check on the
    ## rows its folds are drawn from refuses it, before any member is fitted,
    ## at the boundary evaluate() refuses at; 5 rows run (below)
    few <- make_eval_object(n = 4, n_configs = 1)

    local_mocked_bindings(fit_single_config = function(...) stop("a member was fitted"))

    err <- expect_error(suppressWarnings(fit(few, seed = 42L)), "The training part has 3 rows",
                        fixed = TRUE, class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "3-fold cross-validation needs more training rows than folds", fixed = TRUE)

  })

  it("refuses one row with an observed outcome by the same rule, before the split is drawn", {

    ## A split holds one row out, so one row leaves none to train on
    one <- make_eval_object(n = 10, n_configs = 1)
    one$data$analysis$SOC[-1] <- NA_real_

    local_mocked_bindings(fit_single_config = function(...) stop("a member was fitted"))

    err <- expect_error(suppressWarnings(fit(one, seed = 42L)), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))

    expect_match(msg, "The training part has 0 rows, but 3-fold cross-validation needs more training rows than folds.",
                 fixed = TRUE)
    expect_identical(rlang::call_name(err$call), "fit")

  })

  it("runs below the old floor of twice cv_folds, once the training part outnumbers the folds", {

    ## 5 rows: 4 in the training part, which the old floor of 6 refused
    few <- make_eval_object(n = 5, n_configs = 1)

    local_mocked_bindings(
      fit_single_config = function(...) rlang::abort("reached", class = "member_reached")
    )

    expect_error(suppressWarnings(fit(few, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
                 class = "member_reached")

  })

  it("refuses a configured object with no configuration", {

    none <- obj
    none$config$configs <- obj$config$configs[0, ]

    expect_error(fit(none), "configure()", class = "horizons_error_input")

  })

  it("refuses a column added after configure() with no role_map entry on the cold-start path too (#24)", {

    ## The entry-stage validate_horizons_data() call runs after cold_start_evaluation()
    ## populates $evaluation (Step 0), on the configured-object path exactly as it
    ## does on the horizons_eval path — a column with no role_map entry must not
    ## reach build_recipe()'s outcome ~ . undetected just because there was no
    ## evaluate() call to certify the object first.
    stray <- obj
    stray$data$analysis$stray_column <- seq_len(nrow(stray$data$analysis))

    expect_error(
      fit(stray, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
      "[Mm]issing from.*role_map"
    )

  })

  ## On the evaluate() path an unknown metric used to surface as a missing
  ## cv_<metric> column, with the advice to re-run evaluate().
  it("refuses an unknown metric on either path, naming it and the valid ones", {

    for (x in list(obj, ev)) {

      err <- expect_error(fit(x, metric = "accuracy"),
                          class = "horizons_error_input")

      msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
      expect_match(msg, "accuracy", fixed = TRUE)
      expect_match(msg, "rrmse", fixed = TRUE)
      expect_no_match(msg, "Re-run", fixed = TRUE)

    }

  })

  it("refuses a compute_uq, compute_ad, n_best or seed it cannot use, before anything is fitted", {

    local_mocked_bindings(
      fit_single_config = function(...) stop("fit_single_config() was called")
    )

    for (bad in list(NULL, NA, c(TRUE, FALSE), "yes")) {

      expect_error(fit(ev, compute_uq = bad), "compute_uq", class = "horizons_error_input")
      expect_error(fit(ev, compute_ad = bad), "compute_ad", class = "horizons_error_input")

    }

    for (bad in list(0, 1.5, "5", NA, c(1, 2), .Machine$integer.max + 1)) {

      expect_error(fit(ev, n_best = bad), "`n_best`", fixed = TRUE,
                   class = "horizons_error_input")

    }

    for (bad in list(1.5, NA, "307", Inf, c(1, 2), .Machine$integer.max + 1)) {

      expect_error(fit(ev, seed = bad), "`seed`", fixed = TRUE,
                   class = "horizons_error_input")

    }

  })

})


## =========================================================================
## Cold start with UQ and AD on (#45)
## =========================================================================
## The calibration set is carved from the cold start's own training part, as
## it is from evaluate()'s, and predict() serves intervals and AD from it.

describe("fit() - cold start with UQ and AD (#45)", {

  ## n = 250 with 10 NA outcomes: 240 modeled rows, enough for the
  ## calibration split to clear N_CALIB_MIN
  obj <- make_eval_object(n = 250, n_configs = 1)
  obj$config$tuning$final_bayesian_iter <- 0L
  obj$data$analysis$SOC[seq(5, 50, by = 5)] <- NA_real_

  cold <- suppressWarnings(
    fit(obj, compute_uq = TRUE, compute_ad = TRUE, seed = 42L)
  )

  modelled_ids <- obj$data$analysis$sample_id[!is.na(obj$data$analysis$SOC)]
  test_ids     <- rsample::testing(cold$evaluation$split)$sample_id
  fit_ids      <- unique(cold$models$cv_predictions$sample_id)

  ## Split C, reproduced from its unit and the training part alone
  split_C   <- with_unit_seed(42L, "fit/calibration",
                              rsample::initial_split(rsample::training(cold$evaluation$split),
                                                     prop = CALIB_PROP,
                                                     strata = dplyr::all_of("SOC")))
  calib_ids <- rsample::testing(split_C)$sample_id

  it("partitions the modeled frame into disjoint test, calibration and fit rows", {

    expect_length(modelled_ids, 240L)
    expect_setequal(rsample::training(split_C)$sample_id, fit_ids)

    expect_length(intersect(test_ids, calib_ids), 0L)
    expect_length(intersect(test_ids, fit_ids), 0L)
    expect_length(intersect(calib_ids, fit_ids), 0L)
    expect_setequal(c(test_ids, calib_ids, fit_ids), modelled_ids)
    expect_identical(length(c(test_ids, calib_ids, fit_ids)), 240L)

    expect_equal(cold$models$uq[[1]]$n_calib, length(calib_ids))

  })

  it("serves intervals and AD flags from predict()", {

    expect_true(has_uq(cold))
    expect_true(has_ad(cold))

    new_data <- obj$data$analysis[1:6, setdiff(names(obj$data$analysis), "SOC")]
    p        <- predict(cold, new_data, interval = TRUE)

    expect_true(all(c(".pred_lower", ".pred_upper", ".ad_distance", ".ad_flag") %in% names(p)))
    expect_true(all(p$.pred_lower <= p$.pred_upper))
    expect_false(anyNA(p$.ad_flag))

  })

})
