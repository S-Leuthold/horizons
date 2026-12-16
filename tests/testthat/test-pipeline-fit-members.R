## ---------------------------------------------------------------------------
## Tests: fit() and the members it takes
## ---------------------------------------------------------------------------
## Which members fit() takes from an evaluation when none passed the prune
## gate or all fell below it (#38), and what it does when members fail. The
## blocks read their fit objects from fit_obj(), below, or build their own;
## make_fit_object() is in helper-fixtures.R.

## The fit objects the member tests read, built once per process
## (helper-memo.R). Each test reads its object inside its own it() block,
## before anything is mocked, so no build runs under a mock.
fit_obj <- function(n_configs) {
  memo_fixture("members_fit_obj", make_fit_object, n = 60, n_configs = n_configs)
}

## The configuration of `obj` that fits `model`
member_of <- function(obj, model) {
  obj$config$configs$config_id[obj$config$configs$model == model]
}

## fit_obj(2L) with `n` evaluated configurations, its two repeated, ranked in
## config_id order, whose models are `models` repeated in that order: rf,
## cubist, rf, cubist, ... by default. Read inside an it() block, before
## anything is mocked.
ranked_members <- function(n, models = c("rf", "cubist")) {

  obj  <- fit_obj(2L)
  ids  <- sprintf("cfg_%03d", seq_len(n))
  from <- rep(obj$config$configs$config_id, length.out = n)

  configs <- obj$config$configs[match(from, obj$config$configs$config_id), ]

  configs$config_id <- ids
  configs$model     <- rep(models, length.out = n)

  obj$config$configs   <- configs
  obj$config$n_configs <- as.integer(n)
  obj$evaluation       <- relabel_configs(obj$evaluation, from, ids)

  rank_configs_as(obj, ids)

}


## =========================================================================
## No config passed the prune gate: fit() takes evaluate()'s fallback (#38)
## =========================================================================
## evaluate() takes best_config from the pruned configs when none succeeded.
## fit() kept successes only, so it refused the object evaluate() had just
## returned ("No successful configurations").

describe("fit() - an evaluation with only pruned configs (#38)", {

  ## A threshold no model clears, with a Bayesian stage for the gate to skip,
  ## so evaluate() prunes both configs.
  obj <- make_eval_object(n = 60, n_configs = 2)
  obj$config$tuning$bayesian_iter       <- 1L
  obj$config$tuning$final_bayesian_iter <- 0L

  pruned <- suppressWarnings(
    evaluate(obj, prune = TRUE, prune_threshold = 9999,
             seed = 42L)
  )

  it("fits the pruned configs in evaluate()'s order, and warns that it fell back", {

    skip_unless_slow_tier()

    ## Precondition: nothing succeeded, and evaluate() still named a winner
    expect_true(all(pruned$evaluation$results$status == "search_skipped"))

    w <- expect_warning(
      r <- keep_only_warning(
        fit(pruned, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
        "horizons_warning_quality"
      ),
      class = "horizons_warning_quality"
    )

    ## One quality warning, on the log too: pruned members are below the
    ## threshold by definition. It names the threshold and each member's cv RPD.
    msg <- gsub("\\s+", " ", conditionMessage(w))   # undo cli line wrapping

    expect_true("quality" %in% r$log$topic[r$log$verb == "fit"])
    expect_match(msg, "prune gate", fixed = TRUE)
    expect_match(msg, "prune threshold of 9999", fixed = TRUE)

    cv_rpd <- metric_values(pruned$evaluation, "cv", "rpd")

    for (id in names(cv_rpd)) {
      expect_match(msg, paste0(id, " ", formatC(cv_rpd[[id]], digits = 2, format = "f")), fixed = TRUE)
    }

    expected <- rank_configs_by_cv(ranking_frame(pruned$evaluation, pruned$evaluation$metric),
                                   pruned$evaluation$metric)$config_id

    expect_s3_class(r, "horizons_fit")
    expect_identical(r$models$results$config_id, expected)
    expect_identical(r$models$best_config, show_best(r, n = 1)$config_id)

  })

  it("refuses when no pruned config carries the ranking metric", {

    unranked <- with_cv_value(pruned, "rmse", NA_real_)

    expect_error(
      fit(unranked, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      paste0("None succeeded, and none of the ", nrow(unranked$evaluation$results),
             " configurations whose Bayesian search was skipped has a cross-validated RMSE."), fixed = TRUE,
      class = "horizons_error_input"
    )

  })

  ## rank_configs_by_cv() used to refuse this unclassed.
  it("refuses, classed, when configs succeeded but none has the ranking metric", {

    unranked <- with_cv_value(pruned, "rmse", NA_real_)
    unranked$evaluation$results$status <- "success"

    err <- expect_error(
      fit(unranked, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
      "succeeded, but none has",
      class = "horizons_error_input"
    )

    ## evaluate() returns such an evaluation, so the remedy is another metric
    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "fit(x, metric = )", fixed = TRUE)
    expect_no_match(msg, "Re-run", fixed = TRUE)

  })

  it("leaves a configuration without the ranking metric out, and says so once", {

    left_out     <- pruned$evaluation$results$config_id[1]
    one_unranked <- with_cv_value(pruned, "rmse", NA_real_, ids = left_out)
    one_unranked$evaluation$results$status <- "success"

    got <- collect_warnings(
      fit(one_unranked, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
      "left out of the ranking"
    )

    expect_length(got$warnings, 1L)
    expect_s3_class(got$warnings[[1]], "horizons_warning_skipped")
    expect_match(conditionMessage(got$warnings[[1]]), left_out, fixed = TRUE)

    ## The skipped ranking is one row of the log; the members also fell below
    ## the prune threshold, a quality row of its own
    log <- got$value$log[got$value$log$verb == "fit" & got$value$log$topic %in% "skipped", ]
    expect_identical(nrow(log), 1L)
    expect_identical(log$ids[[1]], left_out)
    expect_false(left_out %in% got$value$models$results$config_id)

  })

})


## =========================================================================
## Every member fell below the prune threshold at bayesian_iter = 0 (#38)
## =========================================================================
## With no Bayesian stage the gate skips nothing, so nothing is pruned and
## the fallback warning cannot fire. The gate's reading is recorded apart from
## the status (below_prune_threshold), and fit() warns from it.

describe("fit() - members below the prune threshold at bayesian_iter = 0 (#38)", {

  obj <- make_eval_object(n = 60, n_configs = 2)
  obj$config$tuning$bayesian_iter       <- 0L
  obj$config$tuning$final_bayesian_iter <- 0L

  below <- suppressWarnings(
    evaluate(obj, prune = TRUE, prune_threshold = 9999,
             seed = 42L)
  )

  it("warns, naming the threshold and the members' cv RPD", {

    skip_unless_slow_tier()

    ## Precondition: both are successes, and both fell below the threshold
    expect_true(all(below$evaluation$results$status == "success"))
    expect_true(all(below$evaluation$search$below_prune_threshold))

    w <- expect_warning(
      r <- keep_only_warning(
        fit(below, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
        "horizons_warning_quality"
      ),
      class = "horizons_warning_quality"
    )

    msg <- gsub("\\s+", " ", conditionMessage(w))   # undo cli line wrapping

    ## Not the fallback: these configs succeeded
    expect_no_match(msg, "prune gate", fixed = TRUE)
    cv_rpd <- metric_values(below$evaluation, "cv", "rpd")

    expect_match(msg, "prune threshold of 9999", fixed = TRUE)

    for (id in names(cv_rpd)) {
      expect_match(msg, paste0(id, " ", formatC(cv_rpd[[id]], digits = 2, format = "f")), fixed = TRUE)
    }

    expect_s3_class(r, "horizons_fit")
    expect_equal(r$models$n_models, 2L)

  })

  it("is quiet when a member cleared the threshold", {

    skip_unless_slow_tier()

    cleared <- below
    cleared$evaluation$search$below_prune_threshold[1] <- FALSE

    r <- suppressWarnings(
      fit(cleared, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
    )

    expect_false(any(grepl("prune threshold", r$log$message[r$log$verb == "fit"], fixed = TRUE)))
    expect_s3_class(r, "horizons_fit")

  })

  ## An evaluation of two configurations as the warning reads it: their
  ## status, the prune gate's reading in `search`, the cross-validated RPD
  ## in `metrics` beside a test-set RPD that differs from it, and the
  ## threshold in the scoring record's settings
  evaluation_of <- function(status, below, threshold, cv_rpd) {

    ids    <- c("cfg_001", "cfg_002")
    slices <- lapply(seq_along(ids), function(k) {
      s <- empty_tables("evaluation")
      s$results <- tibble::tibble(config_id = ids[k], outcome = "SOC", status = status, runtime_secs = 1)
      s$search  <- tibble::tibble(config_id = ids[k], outcome = "SOC", below_prune_threshold = below,
                                  bayes_iter = NA_integer_, bayes_stop = NA_character_)
      s$metrics <- tibble::tibble(config_id = ids[k], outcome = "SOC", set = c("cv", "test"), group = NA_character_,
                                  .metric = "rpd", .estimate = c(cv_rpd[k], cv_rpd[k] + 1), std_err = NA_real_,
                                  n_bounded = NA_integer_)
      s
    })

    c(bind_slices(slices, "evaluation"), list(scoring = list(settings = eval_settings(prune_threshold = threshold))))

  }

  it("reads the threshold from the scoring record and each member's cross-validated RPD from metrics", {

    col <- log_open("fit")
    log_members_below_threshold(col, evaluation_of("success", TRUE, 1.25, c(0.93, 0.88)), c("cfg_001", "cfg_002"),
                                fallback = FALSE)
    msg <- log_close(col)$message

    expect_match(msg, "prune threshold of 1.25", fixed = TRUE)
    expect_match(msg, "Cross-validated RPD: cfg_001 0.93, cfg_002 0.88.", fixed = TRUE)

  })

  ## Unpruned below-threshold members under a configured bayesian_iter > 0
  ## came from configurations scored with no Bayesian stage (resumed
  ## checkpoints of a bayesian_iter = 0 run); naming bayesian_iter = 0 as the
  ## setting would be a false cause.
  it("words its explanation from the configured bayesian_iter", {

    members <- evaluation_of("success", TRUE, 1, c(0.93, 0.88))

    warn_text <- function(bayesian_iter) {
      col <- log_open("fit")
      log_members_below_threshold(col, members, c("cfg_001", "cfg_002"), fallback = FALSE,
                                  bayesian_iter = bayesian_iter)
      log_close(col)$message
    }

    expect_match(warn_text(0L), "no Bayesian stage to skip (`bayesian_iter = 0`)",
                 fixed = TRUE)

    at_five <- warn_text(5L)
    expect_match(at_five, "configured `bayesian_iter = 5`", fixed = TRUE)
    expect_no_match(at_five, "no Bayesian stage to skip", fixed = TRUE)

    expect_match(warn_text(NULL), "No search was skipped, so they ranked as successes.",
                 fixed = TRUE)

  })

  ## Configurations with no reading (NA, as prune = FALSE writes them): one
  ## whose search was skipped is below the threshold all the same, since the
  ## gate skipped it, and a success is not. A member with no cross-validated
  ## RPD is listed as NA.
  it("counts a pruned member without a reading as below the threshold, and a success without one as not", {

    logged <- function(members, fallback) {
      col <- log_open("fit")
      log_members_below_threshold(col, members, c("cfg_001", "cfg_002"), fallback = fallback)
      log_close(col)
    }

    log <- logged(evaluation_of("search_skipped", NA, NA_real_, c(0.93, NA_real_)), fallback = TRUE)
    expect_identical(log$topic, "quality")
    expect_match(log$message, "prune threshold (not recorded)", fixed = TRUE)
    expect_match(log$message, "Cross-validated RPD: cfg_001 0.93, cfg_002 NA.", fixed = TRUE)
    expect_identical(log$ids[[1]], c("cfg_001", "cfg_002"))

    expect_identical(nrow(logged(evaluation_of("success", NA, NA_real_, c(0.93, NA_real_)), fallback = FALSE)), 0L)

  })

})


## =========================================================================
## Every member fails
## =========================================================================
## fit() used to carry on to validate_horizons_fit(), which refused the empty
## workflows slot with a structural message that said nothing about why the
## members failed; and the members table dropped error_message.

describe("fit() - member failures", {

  ## Two members, no Bayesian iterations; read inside each it() block
  member_obj <- function() {
    obj <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 0L
    obj
  }

  ## A member failure as fit_single_config() reports one. The message carries
  ## braces, which must reach the abort as text, not as a cli template.
  failed_member <- function(...) {

    cfg <- list(...)$config_row

    mock_member(cfg$config_id, status = "failed",
                error = paste0("Warm-start tuning failed: {", cfg$model, "} diverged"), runtime_secs = 0)

  }

  it("aborts with horizons_error_all_members_failed when every member fails, naming the errors", {

    obj <- member_obj()

    err <- testthat::with_mocked_bindings(
      tryCatch(
        suppressWarnings(
          fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE)
        ),
        horizons_error_all_members_failed = function(e) e
      ),
      fit_single_config = failed_member,
      .package = "horizons"
    )

    expect_s3_class(err, "horizons_error_all_members_failed")

    msg <- gsub("\\s+", " ", conditionMessage(err))   # undo cli line wrapping
    expect_match(msg, "{rf} diverged", fixed = TRUE)
    expect_match(msg, "{cubist} diverged", fixed = TRUE)

    ## The members' results tables, every table present and typed though no
    ## member was scored, each member's error a note
    expect_named(err$results, RESULTS_TABLES)
    expect_identical(lapply(err$results, function(x) vapply(x, typeof, character(1))),
                     lapply(empty_tables("models"), function(x) vapply(x, typeof, character(1))))
    expect_setequal(err$results$results$config_id, c("cfg_001", "cfg_002"))
    expect_true(all(err$results$results$status == "failed"))
    expect_identical(nrow(err$results$metrics), 0L)
    expect_identical(error_of(err$results, "cfg_001"), "Warm-start tuning failed: {rf} diverged")

  })

  it("keeps each member's error in models$notes", {

    skip_unless_slow_tier()

    obj <- member_obj()

    real_fit_single_config <- fit_single_config

    r <- testthat::with_mocked_bindings(
      suppressWarnings(
        fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)
      ),
      fit_single_config = function(...) {
        if (list(...)$config_row$config_id == "cfg_002") {
          failed_member(...)
        } else {
          real_fit_single_config(...)
        }
      },
      .package = "horizons"
    )

    res <- r$models$results

    expect_identical(error_of(r$models, "cfg_002"), "Warm-start tuning failed: {cubist} diverged")
    expect_true(all(is.na(vapply(res$config_id[res$status == "success"], error_of, character(1),
                                 tables = r$models))))

  })

})


## =========================================================================
## Each member is one unit
## =========================================================================
## The members are mocked (the fitted workflow is a stand-in, which the
## validator does not read), so each test pays only for fit()'s own draws.

describe("fit() - each member is one unit", {

  ## Four members, ranked in config_id order: rf, cubist, rf, cubist by
  ## default (ranked_members())
  four_members <- function(models = c("rf", "cubist")) ranked_members(4L, models)

  ## A member that succeeded, with a warning, and one that failed, as
  ## fit_single_config() returns them; `search` and `retune_gain` set a
  ## member's re-tune record
  fitted_member <- function(config_row, search = list(), retune_gain = NA_real_, split_F = NULL) {

    mock_member(config_row$config_id, search = utils::modifyList(list(start_grid_size = 2L), search),
                warnings = "The member's engine warned", retune_gain = retune_gain, split_F = split_F)

  }

  failed_member <- function(config_row, ...) {

    mock_member(config_row$config_id, status = "failed", search = list(start_grid_size = 2L),
                error = "Final model fit failed: the engine broke on 12 rows", class = "simpleError",
                trace = "the backtrace, as text")

  }

  it("ranks and re-tunes by the evaluation's metric unless given another, hands it to every member, records it, and says so once when it differs", {

    obj       <- fit_obj(2L)
    evaluated <- obj$evaluation$metric
    expect_identical(evaluated, "rmse")

    fit_with <- function(..., from = obj) {
      seen <- list()
      out  <- utils::capture.output(
        fitted <- testthat::with_mocked_bindings(
          suppressWarnings(fit(from, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                               control = control_horizons(verbose = TRUE), ...)),
          fit_single_config = function(config_row, ..., metric = NULL, split_F) {
            seen[[config_row$config_id]] <<- metric
            fitted_member(config_row, split_F = split_F)
          },
          .package = "horizons"
        )
      )
      list(fitted = fitted, out = out, seen = seen)
    }

    by_ccc <- fit_with(metric = "ccc")

    ## Ranked by CCC, and every member re-tunes by it
    expect_identical(by_ccc$fitted$models$metric, "ccc")
    expect_identical(by_ccc$fitted$models$results$config_id,
                     rank_configs_by_cv(ranking_frame(obj$evaluation, "ccc"), "ccc")$config_id[1:2])
    expect_identical(unname(unlist(by_ccc$seen)), c("ccc", "ccc"))

    ## Said once, in the tree and as a note, with what it means for the
    ## members; with the re-tune on it says what the re-tune does
    line <- "Ranking by CCC, where evaluate() tuned by RMSE: each member keeps the hyperparameters RMSE chose."
    expect_identical(metric_change_line("rmse", "ccc", retune = FALSE), line)
    expect_identical(sum(by_ccc$out == paste0("\u2502  ", line)), 1L)
    expect_identical(sum(by_ccc$fitted$log$message == line & by_ccc$fitted$log$type == "note"), 1L)
    expect_identical(
      metric_change_line("rmse", "ccc", retune = TRUE),
      "Ranking by CCC, where evaluate() tuned by RMSE: each member's re-tune starts from the hyperparameters RMSE chose and leaves them only for a lead in CCC."
    )

    ## evaluate()'s own metric, given or not: nothing to say
    for (same in list(fit_with(), fit_with(metric = "rmse"))) {
      expect_identical(unname(unlist(same$seen)), c("rmse", "rmse"))
      expect_identical(same$fitted$models$metric, "rmse")
      expect_false(any(grepl("Ranking by", c(same$out, same$fitted$log$message), fixed = TRUE)))
    }

    ## An evaluation that recorded another metric than the default: fit()
    ## ranks and re-tunes by it when given none, and records it
    by_ccc_eval <- obj
    by_ccc_eval$evaluation$metric                  <- "ccc"
    by_ccc_eval$evaluation$scoring$settings$metric <- "ccc"

    inherited <- fit_with(from = by_ccc_eval)
    expect_identical(unname(unlist(inherited$seen)), c("ccc", "ccc"))
    expect_identical(inherited$fitted$models$metric, "ccc")
    expect_identical(inherited$fitted$models$results$config_id,
                     rank_configs_by_cv(ranking_frame(obj$evaluation, "ccc"), "ccc")$config_id[1:2])
    expect_false(any(grepl("Ranking by", c(inherited$out, inherited$fitted$log$message), fixed = TRUE)))
    expect_null(metric_change_line("rmse", "rmse", retune = TRUE))

  })

  it("passes no_improve to every member's re-tune, keeps each member's search record, and says how many stopped early", {

    obj  <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 25L
    seen <- list()
    out  <- utils::capture.output(
      fitted <- testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(no_improve = 3L, verbose = TRUE))),
        fit_single_config = function(config_row, ..., no_improve, split_F) {
          seen[[config_row$config_id]] <<- no_improve
          fitted_member(config_row, split_F = split_F, search = list(
            bayes_iter = 3L, bayes_stop = if (config_row$config_id == "cfg_001") "no_improve" else "completed"
          ))
        },
        .package = "horizons"
      )
    )

    expect_identical(unname(unlist(seen)), c(3L, 3L))

    res <- fitted$models$search
    expect_identical(res$bayes_iter, c(3L, 3L))
    expect_identical(res$bayes_stop[res$config_id == "cfg_001"], "no_improve")
    expect_identical(res$bayes_stop[res$config_id == "cfg_002"], "completed")

    line <- paste0("The re-tune's Bayesian search stopped early in 1 of the 2 members it ran in, after 3 ",
                   "iterations without improvement; `control_horizons(no_improve = FALSE)` runs every ",
                   "iteration, and a larger number waits longer.")
    expect_true(paste0("\u2502  \u251C\u2500 ", line) %in% out)
    expect_true(line %in% fitted$log$message[fitted$log$verb == "fit" & fitted$log$type == "note"])

  })

  it("says per member whether its re-tune kept evaluate()'s hyperparameters, and counts those that did among the members with them to keep", {

    ## Three members: one kept evaluate()'s parameters, one moved off them,
    ## and one had none to keep (its re-tune chose with no incumbent)
    obj   <- four_members()
    obj$config$tuning$final_bayesian_iter <- 25L
    calls <- 0L
    out   <- utils::capture.output(
      fitted <- testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 3L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(verbose = TRUE))),
        fit_single_config = function(config_row, ..., split_F) {
          calls <<- calls + 1L
          fitted_member(config_row, split_F = split_F, search = list(retune_moved = c(FALSE, TRUE, NA)[calls]),
                        retune_gain = c(0.4, 1.8, NA)[calls])
        },
        .package = "horizons"
      )
    )

    expect_identical(fitted$models$search$retune_moved, c(FALSE, TRUE, NA))

    expect_identical(sum(grepl("Re-tune: kept evaluate()'s hyperparameters; the best candidate was better by 0.4 of its standard errors",
                               out, fixed = TRUE)), 1L)
    expect_identical(sum(grepl("Re-tune: moved to a candidate better by 1.8 of its standard errors",
                               out, fixed = TRUE)), 1L)
    expect_identical(sum(grepl("\u251C\u2500 Re-tune:", out, fixed = TRUE)), 2L)

    line <- paste0("The re-tune kept evaluate()'s hyperparameters for 1 of 2 members: the best candidate replaces ",
                   "them only when its CV RMSE is lower by more than its standard error, or when they were not ",
                   "scored on every fold by rmse.")
    expect_true(paste0("\u2502  \u251C\u2500 ", line) %in% out)
    expect_true(line %in% fitted$log$message[fitted$log$verb == "fit" & fitted$log$type == "note"])

  })

  it("words the line on members that kept evaluate()'s hyperparameters in the ranking metric's name, direction and fold rule", {

    withr::local_options(cli.unicode = TRUE)

    expect_identical(
      retune_kept_line(c(FALSE, TRUE, NA), "rpd"),
      paste0("The re-tune kept evaluate()'s hyperparameters for 1 of 2 members: the best candidate replaces ",
             "them only when its CV RPD is higher by more than its standard error, or when they were not ",
             "scored on every fold by rpd.")
    )
    expect_identical(
      retune_kept_line(c(FALSE, FALSE), "rsq_trad"),
      paste0("The re-tune kept evaluate()'s hyperparameters for 2 of 2 members: the best candidate replaces ",
             "them only when its CV R\u00B2 is higher by more than its standard error, or when they were not ",
             "scored on every fold by rsq_trad (rsq_trad is undefined on a fold whose measured values are all ",
             "the same).")
    )
    expect_null(retune_kept_line(c(TRUE, NA), "rpd"))

  })

  it("names the members gridded whole in its header, in place of a search they never run", {

    skip_if_not_installed("earth")

    ## rf searches; plsr's components are gridded whole, one fit a fold, and
    ## so is mars's space, two fits. At one iteration the floor raises rf's
    ## budget and would raise mars's, which never searches.
    obj <- four_members(c("rf", "plsr"))
    obj$config$configs$model[obj$config$configs$config_id == "cfg_004"] <- "mars"
    obj$config$tuning$final_bayesian_iter <- 1L
    out <- utils::capture.output(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 4L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(verbose = TRUE))),
        fit_single_config = function(config_row, ..., split_F) fitted_member(config_row, split_F = split_F),
        .package = "horizons"
      )
    )

    expect_identical(
      grep("Re-tune: ", out, value = TRUE, fixed = TRUE)[1],
      paste0("\u2502  Re-tune: from evaluate()'s hyperparameters and d points drawn around them for d tuned ",
             "parameters, 1 iterations (raised to 17 for rf: at least 10 points a tuned parameter); ",
             "plsr and mars gridded whole; ",
             "evaluate()'s are kept unless the best candidate is better by more than its standard error")
    )

    ## Every member gridded whole: no search's words at all
    expect_identical(retune_header_line(25L, NULL, character(0), "plsr"),
                     paste0("Re-tune: plsr gridded whole; evaluate()'s are kept unless the best candidate is ",
                            "better by more than its standard error"))

  })

  it("never prints a moved member's lead at or below the margin, nor a kept member's above it", {

    ## A lead just past one standard error rounds to 1 at two digits, which
    ## would read as a lead the margin keeps
    expect_identical(retune_member_line(TRUE, 1.004),
                     "Re-tune: moved to a candidate better by more than 1 of its standard errors")
    expect_identical(retune_member_line(TRUE, 1.8),
                     "Re-tune: moved to a candidate better by 1.8 of its standard errors")
    expect_identical(retune_member_line(FALSE, 0.996),
                     "Re-tune: kept evaluate()'s hyperparameters; the best candidate was better by 1 of its standard errors")
    expect_identical(retune_member_line(FALSE, 1),
                     "Re-tune: kept evaluate()'s hyperparameters; the best candidate was better by 1 of its standard errors")

  })

  it("says once, in its header and on its log, that the re-tune is off at final_bayesian_iter = 0, the default, and counts no member as kept", {

    obj <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 0L

    out <- utils::capture.output(
      fitted <- testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(verbose = TRUE))),
        fit_single_config = function(config_row, ..., split_F) fitted_member(config_row, split_F = split_F, search = list(retune_moved = FALSE)),
        .package = "horizons"
      )
    )

    off <- paste0("off (`final_bayesian_iter = 0`, the default), so each member keeps evaluate()'s ",
                  "hyperparameters; `configure(final_bayesian_iter = )` above 0 turns it on")

    expect_true(paste0("\u2502  Re-tune: ", off) %in% out)
    expect_false(any(grepl("\u251C\u2500 Re-tune:", out, fixed = TRUE)))
    expect_false(any(grepl("The re-tune kept", out, fixed = TRUE)))

    notes <- fitted$log$message[fitted$log$verb == "fit" & fitted$log$type == "note"]
    expect_identical(sum(notes == paste0("The re-tune is ", off, ".")), 1L)
    expect_false(any(grepl("The re-tune kept", notes, fixed = TRUE)))

  })

  it("records each member's failure class, backtrace and warnings, and warns partial_failure once", {

    obj <- fit_obj(2L)

    got <- collect_warnings(
      testthat::with_mocked_bindings(
        fit(obj, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L),
        fit_single_config = function(config_row, ..., split_F) {
          if (config_row$config_id == "cfg_002") failed_member(config_row) else fitted_member(config_row, split_F = split_F)
        },
        .package = "horizons"
      ),
      "."
    )

    ## Each member read by the configuration it is, whichever ranked first:
    ## the failure's one error note, with its class and trace, and the
    ## success's warning, with none
    models <- got$value$models

    expect_identical(error_note(models, "cfg_002")$class, "simpleError")
    expect_identical(error_note(models, "cfg_002")$trace, list("the backtrace, as text"))
    expect_identical(nrow(error_note(models, "cfg_001")), 0L)
    expect_identical(warnings_of(models, "cfg_001"), "The member's engine warned")

    partial <- Filter(function(w) inherits(w, "horizons_warning_partial_failure"), got$warnings)
    expect_length(partial, 1L)
    expect_match(conditionMessage(partial[[1]]), "1 of 2 members failed, so the fit holds the rest",
                 fixed = TRUE)
    expect_match(conditionMessage(partial[[1]]), "Final model fit failed: the engine broke", fixed = TRUE)

    log <- got$value$log[got$value$log$verb == "fit" & got$value$log$topic %in% "partial_failure", ]
    expect_identical(log$ids[[1]], "cfg_002")

  })

  it("passes debug and keep_traces to every member, and with debug runs them in this session", {

    obj  <- fit_obj(1L)
    seen <- list()
    out  <- utils::capture.output(
      ## rsample's own stratification notice is not under test
      fitted <- testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 1L,
                             compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(allow_par = TRUE, debug = TRUE,
                                                        keep_traces = TRUE, verbose = TRUE))),
        fit_single_config = function(config_row, ..., allow_par, debug, keep_traces, split_F) {
          seen <<- list(allow_par = allow_par, debug = debug, keep_traces = keep_traces)
          fitted_member(config_row, split_F = split_F)
        },
        check_parallel_backend = function(...) stop("the backend was checked"),
        .package = "horizons"
      )
    )

    expect_identical(seen, list(allow_par = FALSE, debug = TRUE, keep_traces = TRUE))
    expect_true("│  Parallel: off, since debug runs in this session" %in% out)
    expect_s3_class(fitted, "horizons_fit")

  })

  it("stops early, with the members so far, when the first ones fail the same way across two models", {

    obj   <- four_members()
    calls <- 0L

    err <- expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 4L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
        fit_single_config = function(config_row, ...) {
          calls <<- calls + 1L
          failed_member(config_row)
        },
        .package = "horizons"
      ),
      class = "horizons_error_systemic"
    )

    expect_identical(calls, 3L)
    expect_identical(nrow(err$results$results), 3L)
    expect_match(conditionMessage(err), "The first 3 members to run all failed the same way, across 2 models",
                 fixed = TRUE)
    expect_match(conditionMessage(err), "`fit()` stopped rather than run the other 1", fixed = TRUE)

  })

  it("does not stop for failures on one of the members' models, nor when the breaker is off", {

    ## Ranked rf, rf, rf, cubist: the first three fail on one model, and
    ## the one on another is the last
    one_model <- four_members(models = c("rf", "rf", "rf", "cubist"))

    expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(one_model, n_best = 4L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
        fit_single_config = failed_member, .package = "horizons"
      ),
      class = "horizons_error_all_members_failed"
    )

    expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(four_members(), n_best = 4L, compute_uq = FALSE, compute_ad = FALSE,
                             seed = 42L, control = control_horizons(breaker = FALSE))),
        fit_single_config = failed_member, .package = "horizons"
      ),
      class = "horizons_error_all_members_failed"
    )

  })

  it("ends as all-failed rather than systemic when the breaker's run fills the last members", {

    ## Three members, all failing the same way across two models: nothing is
    ## left to save by stopping
    obj <- four_members()

    expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 3L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
        fit_single_config = failed_member, .package = "horizons"
      ),
      class = "horizons_error_all_members_failed"
    )

  })

  it("stops with the members so far when the daemons fall across a member", {

    obj    <- fit_obj(2L)
    ran    <- character(0)
    fallen <- FALSE

    err <- expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 2L,
                             compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(allow_par = TRUE, workers_per_config = 2L))),
        check_parallel_backend = function(...) TRUE,
        check_parallel_workers = function(...) invisible(NULL),
        connected_daemons      = function() if (fallen) 1L else 2L,
        fit_single_config      = function(config_row, ..., split_F) {
          ran <<- c(ran, config_row$config_id)
          if (length(ran) == 2L) fallen <<- TRUE
          fitted_member(config_row, split_F = split_F)
        },
        .package = "horizons"
      ),
      class = "horizons_error_systemic"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "A mirai daemon stopped while `fit()` was running", fixed = TRUE)
    expect_match(msg, "Fewer mirai daemons were connected after the work than before it", fixed = TRUE)

    ## The rows so far are the member that finished before the daemons fell
    expect_identical(err$results$results$config_id, ran[1])
    expect_null(err$parent)

  })

  it("fails the member whose every out-of-fold fit failed and returns the other, rather than stopping fit() (#102)", {

    ## Real fits of the members, several seconds even without the search
    skip_unless_slow_tier()

    ## The cubist member's engine fails on every fold, but only while its
    ## out-of-fold predictions are made; the rf member is untouched. No
    ## Bayesian iterations: the search is not what is tested.
    obj <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 0L

    in_oof <- FALSE
    real_cubist    <- Cubist::cubist
    real_resamples <- tune::fit_resamples
    local_mocked_bindings(cubist = function(...) {
      if (in_oof) stop("the engine broke on every fold")
      real_cubist(...)
    }, .package = "Cubist")
    local_mocked_bindings(fit_resamples = function(...) {
      in_oof <<- TRUE
      on.exit(in_oof <<- FALSE)
      real_resamples(...)
    }, .package = "tune")

    ## Fitted in this session, where the mock is: an isolated fit's process
    ## would fit with the real engine
    got <- collect_warnings(
      fit(obj, n_best = 2L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
          control = control_horizons(isolate = FALSE)),
      "."
    )
    ## Each member read by its model, whichever ranked first
    res    <- got$value$models$results
    rf     <- res[res$config_id == member_of(obj, "rf"), ]
    cubist <- res[res$config_id == member_of(obj, "cubist"), ]

    expect_identical(c(rf$status, cubist$status), c("success", "failed"))
    expect_match(error_of(got$value$models, cubist$config_id),
                 "^OOF predictions failed: every out-of-fold fit failed \u2014 the engine broke on every fold")
    expect_identical(names(got$value$models$workflows), rf$config_id)
    expect_true(any(vapply(got$warnings, inherits, logical(1), "horizons_warning_partial_failure")))

  })

  it("fails the member whose isolated final fit's process dies, outside tune, and returns the other", {

    ## Real fits of the members
    skip_unless_slow_tier()

    obj <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 0L

    ## The cubist member's process dies on its final fit, the one fit made
    ## outside tune's calls
    in_tune     <- 0L
    real_grid   <- tune::tune_grid
    real_resamp <- tune::fit_resamples
    inside <- function(f) function(...) {
      in_tune <<- in_tune + 1L
      on.exit(in_tune <<- in_tune - 1L)
      f(...)
    }
    local_mocked_bindings(tune_grid = inside(real_grid), fit_resamples = inside(real_resamp),
                          .package = "tune")
    local_dying_fits(function(i) in_tune == 0L)

    before <- connected_daemons()
    got    <- with_deadline(collect_warnings(
      fit(obj, n_best = 2L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE),
      "."
    ), 300)
    ## Each member read by its model, whichever ranked first
    res    <- got$value$models$results
    rf     <- res[res$config_id == member_of(obj, "rf"), ]
    cubist <- res[res$config_id == member_of(obj, "cubist"), ]

    expect_identical(c(rf$status, cubist$status), c("success", "failed"))
    expect_identical(error_note(got$value$models, cubist$config_id)$class, "horizons_error_process_died")
    expect_match(error_of(got$value$models, cubist$config_id),
                 paste("^Final model fit failed:", PROCESS_DIED, "a Cubist fit"))
    expect_identical(names(got$value$models$workflows), rf$config_id)
    expect_identical(connected_daemons(), before)

  })

  it("stops with the members so far when a daemon dies during a warm-start Bayesian search, which tune cuts short quietly", {

    ## Real fits of the members, several seconds even without the search
    skip_unless_slow_tier()

    ## A daemon that dies inside an iteration makes tune stop the search and
    ## return what it had ("Optimization stopped prematurely"), no error: so
    ## the second member's search returns its initial grid as the daemons
    ## fall, and the member is never kept.
    obj    <- fit_obj(2L)
    obj$config$tuning$final_bayesian_iter <- 25L
    calls  <- 0L
    fallen <- FALSE

    local_mocked_bindings(tune_bayes = function(...) {
      calls <<- calls + 1L
      if (calls == 2L) fallen <<- TRUE
      list(...)$initial
    }, .package = "tune")
    local_mocked_bindings(
      check_parallel_backend = function(...) TRUE,
      check_parallel_workers = function(...) invisible(NULL),
      connected_daemons      = function() if (fallen) 1L else 2L
    )

    ## At the full width, in rank order, so the first member to run is the
    ## best ranked
    err <- expect_error(
      suppressWarnings(fit(obj, n_best = 2L,
                           compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                           control = control_horizons(allow_par = TRUE, workers_per_config = 2L,
                                                      optimize_order = FALSE))),
      class = "horizons_error_systemic"
    )

    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "A mirai daemon stopped while `fit()` was running", fixed = TRUE)
    expect_match(msg, "Fewer mirai daemons were connected", fixed = TRUE)

    ## The rows so far are the first member fit() ran, the best ranked
    expect_identical(err$results$results$config_id,
                     rank_configs_by_cv(ranking_frame(obj$evaluation, obj$evaluation$metric),
                                        obj$evaluation$metric)$config_id[1])

  })

  it("stops at a Ctrl-C during a warm-start Bayesian search, rather than keeping the iterations before it", {

    ## One member: its grid and one Bayesian iteration run before the
    ## interrupt, about two seconds. tune's on.exit() return cancels the
    ## interrupt's unwind, so without the record the search's first iteration
    ## came back as the member's result.
    ##
    ## The warm start is centered on a min_n the 32 rows a fold trains on can
    ## split: around evaluate()'s min_n of 40, every starting candidate
    ## predicts a constant, their scores tie, and tune's search stops before
    ## its first iteration.
    obj          <- fit_obj(1L)
    obj$config$tuning$final_bayesian_iter <- 25L
    params <- obj$evaluation$params
    params$value[params$chosen & params$parameter == "min_n"] <- 5
    obj$evaluation$params <- params
    real_pred_gp <- tune:::pred_gp
    calls        <- 0L
    local_mocked_bindings(pred_gp = function(...) {
      calls <<- calls + 1L
      if (calls == 2L) rlang::interrupt()
      real_pred_gp(...)
    }, .package = "tune")

    got <- tryCatch(
      suppressWarnings(fit(obj, n_best = 1L,
                           compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
      interrupt = function(i) "interrupted"
    )

    expect_identical(got, "interrupted")

  })

  it("carries the members' tables, every column and no rows, when the daemons fall across the first member", {

    obj    <- fit_obj(2L)
    fallen <- FALSE

    err <- expect_error(
      testthat::with_mocked_bindings(
        suppressWarnings(fit(obj, n_best = 2L,
                             compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                             control = control_horizons(allow_par = TRUE, workers_per_config = 2L))),
        check_parallel_backend = function(...) TRUE,
        check_parallel_workers = function(...) invisible(NULL),
        connected_daemons      = function() if (fallen) 1L else 2L,
        fit_single_config      = function(config_row, ...) {
          fallen <<- TRUE
          stop("Argument 1 must be a data frame or a named atomic vector.")
        },
        .package = "horizons"
      ),
      class = "horizons_error_systemic"
    )

    ## Chained to the member's error
    expect_match(conditionMessage(err$parent), "Argument 1 must be a data frame", fixed = TRUE)

    ## The members' tables, typed and empty, before the first member
    expect_identical(err$results, empty_tables("models"))

  })

  it("carries the members' tables, every column and no rows, when no daemon is left during the check at the door", {

    skip_on_cran()

    ## The check's task is one no daemon takes, and none is connected
    obj  <- fit_obj(1L)
    task <- local_unresolved_task()
    local_mocked_bindings(everywhere = function(...) structure(list(task), class = "mirai_map"),
                          .package = "mirai")

    err <- expect_error(
      testthat::with_mocked_bindings(
        with_deadline(suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                           control = control_horizons(allow_par = TRUE))), 30),
        running_under_load_all = function() FALSE,
        check_parallel_backend = function(...) TRUE,
        draw_stratified        = function(...) stop("a draw was made"),
        .package = "horizons"
      ),
      class = "horizons_error_no_daemons"
    )

    ## The members' tables, typed and empty, before the first member
    expect_identical(err$results, empty_tables("models"))

  })

  it("refuses a parallel run its workers cannot match, before anything is drawn", {

    obj <- fit_obj(1L)

    run <- function(...) {
      testthat::with_mocked_bindings(
        fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
            control = control_horizons(allow_par = TRUE)),
        check_parallel_backend = function(...) TRUE,
        draw_stratified        = function(...) stop("a draw was made"),
        fit_single_config      = function(...) stop("a member was fitted"),
        ...,
        .package = "horizons"
      )
    }

    expect_error(run(running_under_load_all = function() TRUE),
                 "Parallel `fit()` cannot run under `devtools::load_all()`", fixed = TRUE,
                 class = "horizons_error_dependency")

    expect_error(run(running_under_load_all = function() FALSE,
                     daemon_reports          = function(...) daemons_on("0.0.1")),
                 "A mirai daemon loads horizons 0.0.1", fixed = TRUE,
                 class = "horizons_error_dependency")

  })

  it("writes nothing to either stream when quiet, collecting each member's garbage silently", {

    ## R's reports of a collection go to the message stream without a
    ## condition, so the stream itself is captured. butcher's first load in a
    ## session reports there an S3 method it overwrites, which is butcher's
    ## output and not fit()'s, so it is loaded first.
    obj <- fit_obj(1L)
    obj$config$tuning$final_bayesian_iter <- 0L
    suppressMessages(loadNamespace("butcher"))
    result <- NULL

    stderr_lines <- utils::capture.output(
      stdout_lines <- utils::capture.output(
        result <- suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE,
                                       seed = 42L))
      ),
      type = "message"
    )

    expect_identical(result$models$results$status, "success")
    expect_identical(stdout_lines, character(0))
    expect_identical(stderr_lines, character(0))

  })

  it("refuses to return an object its members broke (#24)", {

    ## The member is fitted, then its status is made one a member does not
    ## take; nothing in fit() but its end-of-verb validation reads it
    obj <- fit_obj(1L)
    obj$config$tuning$final_bayesian_iter <- 0L
    real_member <- fit_single_config
    fitted      <- NULL
    local_mocked_bindings(fit_single_config = function(...) {
      m <- real_member(...)
      fitted <<- m$slice$results$status
      m$slice$results$status <- "search_skipped"
      m
    })

    err <- expect_error(
      suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
      class = "horizons_error_validation"
    )

    expect_identical(fitted, "success")
    expect_true(any(grepl("status holds \"search_skipped\"", err$findings, fixed = TRUE)))

  })

})


## =========================================================================
## The member predict() uses by default
## =========================================================================
## fit() took its members in the evaluation's order, and set best_config to
## the first of them, while show_best() and print() rank the members by
## their own cross-validated values; where the two orders disagreed,
## predict() used a member other than the one listed first. best_config is
## now the first by the members' own values, one ranking per fitted object.

describe("fit() - the member predict() uses by default", {

  ## Each member's own cross-validated value of every metric, in METRICS'
  ## order: cfg_002 is best on each, then cfg_003, then cfg_001, the
  ## evaluation's best
  own_cv <- list(
    cfg_001 = c(rmse = 0.50, rrmse = 0.12, rsq_trad = 0.70, ccc = 0.75, rpd = 1.6, mae = 0.40),
    cfg_002 = c(rmse = 0.40, rrmse = 0.10, rsq_trad = 0.80, ccc = 0.85, rpd = 2.0, mae = 0.30),
    cfg_003 = c(rmse = 0.45, rrmse = 0.11, rsq_trad = 0.75, ccc = 0.80, rpd = 1.8, mae = 0.35)
  )

  ## Three members of an evaluation ranked cfg_001, cfg_002, cfg_003, each a
  ## stand-in with the cross-validated values `cv` gives it; the fitted
  ## workflow is a stand-in, which nothing past the validator reads
  fit_with_cv <- function(cv) {

    obj <- ranked_members(3L)
    expect_identical(obj$evaluation$best_config, "cfg_001")
    expect_identical(obj$evaluation$metric, "rmse")

    local_mocked_bindings(
      fit_single_config = function(config_row, ..., split_F) {
        mock_member(config_row$config_id, cv = cv[[config_row$config_id]], cv_se = cv[[config_row$config_id]] / 10,
                    split_F = split_F)
      }
    )

    ## The warnings fit() raises are kept on the result, to be read, and
    ## its console tree on another
    warned <- list()
    tree   <- utils::capture.output(fitted <- withCallingHandlers(
      fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
          control = control_horizons(verbose = TRUE)),
      warning = function(w) {
        warned[[length(warned) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    ))

    structure(fitted, warned = warned, tree = tree)

  }

  ## The warnings of one class a fit_with_cv() result raised, and the line of
  ## its tree that names predict()'s default
  warned_of <- function(fitted, class) Filter(function(w) inherits(w, class), attr(fitted, "warned"))
  default_line <- function(fitted) grep("(CV-selected|Default, as no member)", attr(fitted, "tree"), value = TRUE)

  it("is the first member by the members' own cross-validated metric, show_best()'s first row, where the evaluation ranked another first", {

    fitted <- fit_with_cv(own_cv)

    ## The members are held in the evaluation's order, whose first is not
    ## the members' own first
    expect_identical(fitted$models$results$config_id, c("cfg_001", "cfg_002", "cfg_003"))
    expect_identical(fitted$models$best_config, "cfg_002")
    expect_identical(show_best(fitted)$config_id, c("cfg_002", "cfg_003", "cfg_001"))
    expect_identical(fitted$models$best_config, show_best(fitted, n = 1)$config_id)

    ## And predict()'s default reads it, which is rank 1, the ranks numbering
    ## show_best()'s rows
    expect_identical(resolve_config_ids(fitted, "best"), "cfg_002")
    expect_identical(resolve_config_ids(fitted, 1), "cfg_002")
    expect_identical(resolve_config_ids(fitted, c(3, 2)), c("cfg_001", "cfg_003"))

  })

  it("leaves out a member without a value of the metric, and takes the first member fitted when none has one", {

    ## cfg_002 has no cross-validated RMSE, so cfg_003 is first
    without <- own_cv
    without$cfg_002[["rmse"]] <- NA_real_

    fitted <- fit_with_cv(without)
    expect_identical(fitted$models$best_config, "cfg_003")
    expect_identical(fitted$models$best_config, show_best(fitted, n = 1)$config_id)

    ## The member left out is said, as the candidates' ranking says its own,
    ## and the default is still chosen on CV
    skipped <- warned_of(fitted, "horizons_warning_skipped")
    expect_length(skipped, 1L)
    expect_match(gsub("\\s+", " ", conditionMessage(skipped[[1]])),
                 "1 member left out of the ranking, with no cross-validated RMSE.", fixed = TRUE)
    expect_match(conditionMessage(skipped[[1]]), "cfg_002", fixed = TRUE)
    expect_length(warned_of(fitted, "horizons_warning_quality"), 0L)
    expect_match(default_line(fitted), "CV-selected: cfg_003", fixed = TRUE)

    ## No member has one: nothing ranks, and the first member fitted is used
    none <- lapply(own_cv, function(values) replace(values, "rmse", NA_real_))

    fitted <- fit_with_cv(none)
    expect_identical(nrow(show_best(fitted)), 0L)
    expect_identical(fitted$models$best_config, "cfg_001")
    expect_identical(resolve_config_ids(fitted, "best"), "cfg_001")

    ## Said: every member left out, and predict()'s default chosen on no
    ## metric; the tree does not call it CV-selected
    skipped <- warned_of(fitted, "horizons_warning_skipped")
    quality <- warned_of(fitted, "horizons_warning_quality")
    expect_length(skipped, 1L)
    expect_match(gsub("\\s+", " ", conditionMessage(skipped[[1]])), "3 members left out of the ranking", fixed = TRUE)
    expect_length(quality, 1L)
    expect_match(gsub("\\s+", " ", conditionMessage(quality[[1]])),
                 "No member has a cross-validated RMSE, so none is ranked, and `predict()` uses \"cfg_001\"",
                 fixed = TRUE)
    expect_match(default_line(fitted), "Default, as no member has a CV RMSE: cfg_001", fixed = TRUE)
    expect_false(any(grepl("CV-selected", attr(fitted, "tree"), fixed = TRUE)))

    ## and no member has a rank, which a rank asked for says
    err <- expect_error(resolve_config_ids(fitted, 1), class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "asks for rank 1, but the fit has 0 ranked members.", fixed = TRUE)
    expect_match(msg, "Members without a cross-validated RMSE have no rank; `config` takes their ids:", fixed = TRUE)

  })

})


## =========================================================================
## The packages the members need, checked at the door
## =========================================================================
## A missing engine used to fail every member that needed it, one by one, as
## run failures; it is refused before any member is fitted, for the members
## alone.

describe("fit() - the members' packages", {

  it("refuses, before any member is fitted, a member whose engine is not installed, and checks only the members", {

    ## Read the fixture before anything is mocked (helper-memo.R)
    x <- rank_configs_as(fit_obj(2), c("cfg_001", "cfg_002"))   # cfg_001 (rf) ranks first

    local_mocked_bindings(
      fit_single_config = function(...) rlang::abort("reached", class = "member_reached")
    )

    ## cubist's engine is installed nowhere
    local_model_specs(list(cubist = list(packages = c("rules", "horizonsFakePkgXYZ123"))))

    err <- expect_error(fit(x, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE),
                        class = "horizons_error_missing_package")

    expect_s3_class(err, "horizons_error_dependency")
    expect_identical(rlang::call_name(err$call), "fit")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "`fit()` needs 1 package that is not installed.", fixed = TRUE)
    expect_match(msg, "horizonsFakePkgXYZ123, needed for cubist", fixed = TRUE)

    ## The one member, rf, needs nothing missing, so it is fitted
    expect_error(fit(x, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
                 class = "member_reached")

  })

  it("refuses, before any member is fitted, a recorded range a member's parameter cannot take, typing only the members", {

    skip_if_not_installed("Cubist")

    ## Read the fixture before anything is mocked (helper-memo.R)
    x <- rank_configs_as(fit_obj(2), c("cfg_001", "cfg_002"))   # cfg_001 (rf) ranks first

    ## A range configure() could not type had rules not been installed then
    x$config$tuning$ranges$committees <- c(1.5, 25)

    local_mocked_bindings(
      fit_single_config = function(...) rlang::abort("reached", class = "member_reached")
    )

    err <- expect_error(fit(x, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE),
                        class = "horizons_error_validation")

    expect_identical(rlang::call_name(err$call), "fit")
    expect_match(err$findings, "committees.* is not a range of cubist's .*committees")

    ## The one member, rf, does not tune committees, so it is fitted
    expect_error(fit(x, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE),
                 class = "member_reached")

  })

  it("stops as systemic, with the members so far, when a member's package is missing where it ran", {

    x <- rank_configs_as(fit_obj(2), c("cfg_001", "cfg_002"))   # cfg_001 (rf) is fitted first

    ## cubist's engine cannot be loaded where its member is fitted, though
    ## the door found it in this session, and typed the ranges on its
    ## parameters there (check_range_types())
    real_spec <- define_model_spec
    local_mocked_bindings(define_model_spec = function(model, ...) {
      at_door <- any(vapply(sys.calls(), function(cl) identical(cl[[1]], quote(range_type_findings)), logical(1)))
      if (model == "cubist" && !at_door) loadNamespace("horizonsFakePkgXYZ123")
      real_spec(model, ...)
    })

    err <- expect_error(
      suppressWarnings(fit(x, n_best = 2L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L)),
      class = "horizons_error_systemic"
    )

    expect_identical(class(err)[1], "horizons_error_systemic")
    expect_s3_class(err$parent, "horizons_error_missing_package")
    expect_identical(err$results$results$config_id, "cfg_001")
    expect_identical(err$results$results$status, "success")
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 "A package `fit()` needs is not installed where its work ran", fixed = TRUE)

  })

})


## =========================================================================
## A member's fit as a task: fit_member_worker()
## =========================================================================
## What the members axis sends a daemon for each member (#60), called here in
## this session: it needs no daemon, so these run under load_all() too, but
## for the split member, whose inner daemons load the installed horizons. The
## task carries its member's data, as fit()'s fold preparations' tasks do,
## since fit() has no output_dir to write a payload file to.

## One member, rf on PCA, so the task carries fold preparations and the
## training part's that bounds mtry, with UQ and AD on, so it carries the
## calibration split's positions too: what fit() hands it and what it
## returns, recorded as it is fitted in this session, its calibration split,
## and the task fit() would send for it, through a serialization round trip
## as mirai sends it
build_member_task <- function() {

  obj <- make_fit_object(n = 100, n_configs = 1, feature_selection = "pca")

  seen       <- NULL
  split_C    <- NULL
  real_fit   <- fit_member
  real_parts <- calibration_parts

  fitted <- testthat::with_mocked_bindings(
    suppressWarnings(fit(obj, n_best = 1L, seed = 42L, control = control_horizons(min_calib_rows = 10))),
    fit_member = function(config_row, best_params_eval, fold_entries, inputs, settings, ...) {
      value <- real_fit(config_row, best_params_eval, fold_entries, inputs, settings, ...)
      seen  <<- list(config_row = config_row, best_params = best_params_eval, fold_entries = fold_entries,
                     inputs = inputs, settings = settings, value = value)
      value
    },
    calibration_parts = function(split, ...) {
      split_C <<- split
      real_parts(split, ...)
    }
  )

  shared  <- member_payload(seen$inputs$split_F, NULL, seen$inputs$cv_resamples, split_C, seen$inputs$role_map,
                            seen$settings)
  payload <- unserialize(serialize(member_task_payload(shared, seen$config_row, seen$best_params,
                                                       seen$fold_entries), NULL))

  list(fitted = fitted, seen = seen, split_C = split_C, payload = payload)

}

member_task <- function() memo_fixture("member_task", build_member_task)

## Two fits of one member that must be the same wherever they ran: the
## member's tables less its run time, its notes among them only with
## `notes`, its out-of-fold predictions, its re-tune's lead, its intervals
## and its domain, and what its workflow predicts
expect_same_member <- function(got, want, test_rows, notes = TRUE) {

  scored <- function(member) {
    slice <- scored_slice(member$slice)
    if (!notes) slice$notes <- NULL
    slice
  }

  expect_identical(scored(got), scored(want))
  expect_identical(got$cv_predictions, want$cv_predictions)
  expect_identical(got$test_predictions, want$test_predictions)
  expect_identical(got$retune_gain, want$retune_gain)
  expect_equal(got$uq, want$uq)
  expect_equal(got$ad, want$ad)
  expect_identical(predict(got$workflow, test_rows), predict(want$workflow, test_rows))

}

describe("fit_member_worker() - a member's fit as a task", {

  it("keeps its body out of fit()'s frame and takes its inputs as arguments", {

    expect_true(isNamespace(environment(fit_member_worker)))
    expect_named(formals(fit_member_worker), c("payload", "inner"))

  })

  it("fits its member as this session fits it, its intervals and its domain among them, and keeps a warning raised outside the member's unit", {

    skip_unless_slow_tier()

    member <- member_task()
    seen   <- member$seen

    expect_fits_nontrivial(member$fitted)
    expect_false(is.null(seen$fold_entries))
    expect_false(is.null(member$split_C))
    expect_setequal(names(member$payload), FIT_ARG_NAMES)

    ## A package's warning as the daemon loads the member's packages, which
    ## mirai would drop
    real_prepare <- prepare_worker
    local_mocked_bindings(prepare_worker = function(...) {
      warning("a package warned as it loaded")
      real_prepare(...)
    })

    task <- fit_member_worker(member$payload)

    expect_identical(attr(task, "inner_daemons"),
                     list(daemons = 1L, started = FALSE, completed = 0L, died = 0L, oom_kills = NA_integer_))
    expect_true(any(grepl("a package warned as it loaded", warnings_of(task$slice), fixed = TRUE)))
    expect_true(all(warnings_of(seen$value$slice) %in% warnings_of(task$slice)))

    expect_same_member(task, seen$value, rsample::testing(seen$inputs$split_F), notes = FALSE)

  })

  it("fits a split member's folds on its inner daemons as an unsplit one's on its own, and counts their tasks (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## The worker in this session, which stands in for its daemon
    mirai::daemons(0)
    member <- member_task()

    split   <- with_deadline(fit_member_worker(member$payload, inner = 3L), 120)
    unsplit <- with_deadline(fit_member_worker(member$payload, inner = 1L), 120)

    ## The member's folds went to its inner daemons, tune sending a call's
    ## three folds together, so the count is a multiple of three, which the
    ## inner daemons' three set-up tasks would not leave it
    expect_true(attr(split, "inner_daemons")$started)
    expect_gte(attr(split, "inner_daemons")$completed, 3L)
    expect_identical(attr(split, "inner_daemons")$completed %% 3L, 0L)
    expect_identical(attr(unsplit, "inner_daemons"),
                     list(daemons = 1L, started = FALSE, completed = 0L, died = 0L, oom_kills = NA_integer_))
    expect_false(mirai::daemons_set())

    expect_same_member(split, unsplit, rsample::testing(member$seen$inputs$split_F))

  })

  it("fits a member again on its own daemon, without inner daemons, when one of them dies, as an unsplit member (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## The worker in this session, which stands in for its daemon, as for a
    ## configuration (test-evaluate-parallel.R): a fold's fit kills the inner
    ## daemon it runs on, once, claimed with dir.create()
    mirai::daemons(0)
    member     <- member_task()
    killed     <- file.path(withr::local_tempdir(), "killed")
    real_start <- start_inner_daemons

    local_mocked_bindings(start_inner_daemons = function(...) {
      started <- real_start(...)
      if (started) {
        mirai::everywhere({
          real <- ranger::ranger
          utils::assignInNamespace("ranger", function(...) {
            if (Sys.getpid() != parent && dir.create(killed, showWarnings = FALSE)) {
              eval(kill)
            }
            real(...)
          }, ns = "ranger")
        }, killed = killed, parent = Sys.getpid(), kill = kill_this_process)[]
      }
      started
    })

    retried <- with_deadline(fit_member_worker(member$payload, inner = 3L), 120)
    unsplit <- with_deadline(fit_member_worker(member$payload, inner = 1L), 120)
    record  <- attr(retried, "inner_daemons")

    expect_true(dir.exists(killed))
    expect_identical(record[c("daemons", "started", "completed", "died")],
                     list(daemons = 3L, started = TRUE, completed = 0L, died = 1L))
    expect_false(mirai::daemons_set())

    expect_same_member(retried, unsplit, rsample::testing(member$seen$inputs$split_F))

  })

  it("refuses a payload with a key missing, and a worker on another version, as the configuration worker does", {

    good <- stats::setNames(vector("list", length(FIT_ARG_NAMES)), FIT_ARG_NAMES)
    good$pkg_version <- as.character(utils::packageVersion("horizons"))

    err <- expect_error(fit_member_worker(good[setdiff(names(good), "settings")]),
                        "Malformed worker payload", class = "horizons_error_internal")
    expect_match(conditionMessage(err), "Missing: settings; unexpected: -", fixed = TRUE)

    ## The version first: another version's keys may differ, and that is
    ## not a bug
    other <- good[setdiff(names(good), "settings")]
    other$pkg_version <- "0.0.0"

    expect_error(fit_member_worker(other), "but this session runs 0.0.0.", fixed = TRUE,
                 class = "horizons_error_dependency")

  })

})


## =========================================================================
## The members axis: each member a task of its own (#60)
## =========================================================================
## fit()'s members on the daemons, through the window evaluate()'s configs
## axis runs through. The tests in this session run the real window with
## each task computed as it is sent (local_tasks_in_session(),
## helper-parallel.R); those on daemons need an installed build.

## Three members of three kinds: rf on PCA (a seeded engine, with fold
## preparations and the training part's prep that bounds mtry), plsr (a
## submodel engine) and cubist (each fit in a process of its own). Read
## inside each it() block, before anything is mocked.
members_axis_obj <- function() {
  memo_fixture("members_axis_obj", make_fit_object, n = 100, n_configs = 3,
               models = c("rf", "plsr", "cubist"), feature_selection = c("pca", "none", "none"))
}

## UQ and AD on, at a calibration minimum these rows meet
members_control <- function(...) control_horizons(min_calib_rows = 10, ...)

## The parts of two fits of the same members that must be identical
## whatever axis they ran on: the members' tables without their run times,
## their notes, the out-of-fold predictions, each member's intervals and
## domain, the chosen member, and what predict() serves from them
expect_same_members <- function(got, want) {

  expect_identical(scored_tables(got, "models"), scored_tables(want, "models"))
  expect_identical(got$models$notes, want$models$notes)
  expect_identical(got$models$best_config, want$models$best_config)
  expect_identical(got$models$cv_predictions, want$models$cv_predictions)
  expect_identical(got$models$test_predictions, want$models$test_predictions)
  expect_equal(got$models$uq, want$models$uq)
  expect_equal(got$models$ad, want$models$ad)

  new_rows <- rsample::testing(rebuild_split(want)$split)
  expect_identical(suppressWarnings(predict(got, new_rows)), suppressWarnings(predict(want, new_rows)))

}

describe("fit() - the members axis (#60)", {

  it("fits every member as this session does, each a task of its own, and keeps them in rank order when they finish out of it", {

    skip_unless_slow_tier()
    skip_if_not_installed("Cubist")

    obj     <- members_axis_obj()
    in_turn <- suppressWarnings(fit(obj, n_best = 3L, seed = 42L, control = members_control()))

    ## The members compared learned something, so a difference would show
    expect_fits_nontrivial(in_turn)

    ## Costs rising with rank, so the window sends the last-ranked member
    ## first and the best last: collected out of rank
    local_tasks_in_session(2L)
    local_mocked_bindings(config_costs = function(configs, n_rows) as.numeric(seq_len(nrow(configs))))

    sent <- character(0)
    real_worker <- fit_member_worker
    local_mocked_bindings(fit_member_worker = function(payload, inner = 1L) {
      sent <<- c(sent, payload$config_row$config_id)
      real_worker(payload, inner)
    })

    as_tasks <- suppressWarnings(fit(obj, n_best = 3L, seed = 42L,
                                     control = members_control(allow_par = TRUE)))

    expect_identical(sent, rev(in_turn$models$results$config_id))
    expect_same_members(as_tasks, in_turn)

    ## The run's record: the axis and the daemons it began with
    expect_identical(as_tasks$models$workers, 2L)
    expect_identical(as_tasks$models$layout,
                     list(workers_per_config = 1L, width = 1L, groups = 2L, unused = 0L, order = "longest first",
                          reruns = 0L))
    expect_identical(in_turn$models$workers, 1L)
    expect_null(in_turn$models$layout)

    ## Nothing the members say is lost on the way
    expect_identical(without_time(log_rows_added(obj, as_tasks)), without_time(log_rows_added(obj, in_turn)))

  })

  ## A member as fit_single_config() returns one, fitted or failed, for the
  ## tests of what fit() does with them; the fitted workflow is a stand-in,
  ## which nothing past the validator reads
  stand_in <- function(config_row, failed = FALSE, split_F = NULL) {
    mock_member(config_row$config_id, status = if (failed) "failed" else "success",
                error = "Final model fit failed: the engine broke on 12 rows", class = "simpleError",
                split_F = split_F)
  }

  it("hands each member evaluate()'s chosen point as stored, in this session and in its task, and fits it at the values dials types, integers where they are", {

    obj <- fit_obj(1L)
    obj$config$tuning$final_bayesian_iter <- 0L
    id    <- obj$evaluation$best_config
    point <- params_point(obj$evaluation$params, id)

    ## Every value is stored as a double, rf's integers among them
    expect_true(all(vapply(point, is.double, logical(1))))

    run <- function(allow_par) {

      handed      <- NULL
      typed       <- NULL
      real_fit    <- fit_member
      real_retype <- retype_params
      testthat::local_mocked_bindings(
        fit_member = function(config_row, best_params_eval, ...) {
          handed <<- best_params_eval
          real_fit(config_row, best_params_eval, ...)
        },
        retype_params = function(...) typed <<- real_retype(...)
      )

      fitted <- suppressWarnings(fit(obj, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                     control = control_horizons(allow_par = allow_par)))
      list(handed = handed, best = typed, stored = chosen_params(fitted$models, id))

    }

    in_session <- run(FALSE)

    local_tasks_in_session(2L)
    as_task <- run(TRUE)

    for (got in list(in_session, as_task)) {

      ## Handed as stored, and fitted at the same values, each parameter
      ## dials types as an integer an integer again: the re-tune is off, so
      ## the member's point is evaluate()'s
      expect_identical(got$handed, point)
      expect_identical(names(got$best), names(point))
      expect_true(all(vapply(got$best, is.integer, logical(1))))
      expect_equal(unlist(got$best), unlist(point))

      ## Stored as the point the member kept, a double again
      expect_identical(got$stored, point)

    }

  })

  it("hands each member's task the configured weight budget, which caps its mlp there as in this session", {

    skip_if_not_installed("nnet")

    ## Two predictors past the raw step's trim, so a budget of 20 weights
    ## holds 4 hidden units of mlp's 1 to 10: a budget that differs from the
    ## default shows whether the task fitted under the object's or its own
    obj <- make_eval_object(n = 60, n_configs = 1)
    obj$config$configs$model      <- "mlp"
    obj$config$configs$config_id  <- "cfg_mlp"
    obj$config$tuning$max_weights <- 20

    evaluated <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = FALSE)))

    local_tasks_in_session(2L)

    budgets     <- numeric(0)
    real_worker <- fit_member_worker
    local_mocked_bindings(fit_member_worker = function(payload, inner = 1L) {
      budgets <<- c(budgets, payload$settings$max_weights)
      real_worker(payload, inner)
    })

    as_task <- suppressWarnings(fit(evaluated, n_best = 1L, compute_uq = FALSE, compute_ad = FALSE, seed = 42L,
                                    control = control_horizons(allow_par = TRUE, verbose = FALSE)))

    expect_identical(budgets, 20)
    expect_identical(as_task$models$layout$width, 1L)
    expect_identical(as_task$models$results$status, "success")
    expect_lte(chosen_params(as_task$models)$hidden_units, 4)
    expect_true(any(as_task$log$verb == "fit" & as_task$log$type == "note" &
                      grepl("The weight budget capped hidden_units at 4", as_task$log$message, fixed = TRUE)))

  })

  it("lays the members out by the width, as evaluate() its configurations: each a task of its own below the daemons, in this session with tune's folds on the daemons at the full width", {

    obj <- members_axis_obj()

    local_tasks_in_session(2L)
    local_mocked_bindings(fit_single_config = function(config_row, ..., split_F) stand_in(config_row, split_F = split_F))

    axis_at <- function(w) {
      suppressWarnings(fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                           control = control_horizons(allow_par = TRUE, workers_per_config = w)))$models$layout
    }

    ## On two daemons: one member a daemon, then the full width, clamped
    ## above it, both widths recorded
    expect_identical(axis_at(1L)[c("workers_per_config", "width", "groups")],
                     list(workers_per_config = 1L, width = 1L, groups = 2L))
    expect_identical(axis_at(2L)[c("workers_per_config", "width", "groups")],
                     list(workers_per_config = 2L, width = 2L, groups = 1L))
    expect_identical(axis_at(5L)[c("workers_per_config", "width", "groups")],
                     list(workers_per_config = 5L, width = 2L, groups = 1L))

  })

  it("sends every member's task the width, a single member included, at the defaults", {

    obj <- ranked_members(3L)

    local_tasks_in_session(4L)
    local_mocked_bindings(fit_single_config = function(config_row, ..., split_F) stand_in(config_row, split_F = split_F))

    sent        <- integer(0)
    real_worker <- fit_member_worker
    local_mocked_bindings(fit_member_worker = function(payload, inner = 1L) {
      sent <<- c(sent, inner)
      real_worker(payload, inner)
    })

    run <- function(...) {
      sent <<- integer(0)
      suppressWarnings(fit(obj, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                           control = control_horizons(allow_par = TRUE, ...), n_best = 3L))
      sent
    }

    expect_identical(run(), rep(1L, 3L))
    local_mocked_bindings(start_inner_daemons = function(...) FALSE)
    expect_identical(run(workers_per_config = 2L), rep(2L, 3L))
    expect_identical(run(workers_per_config = 3L), rep(3L, 3L))

    ## One member is a task of its own at the default width, as a cold
    ## start's is
    sent <- integer(0)
    one  <- suppressWarnings(fit(obj, n_best = 1L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                                 control = control_horizons(allow_par = TRUE)))
    expect_identical(sent, 1L)
    expect_identical(one$models$layout$width, 1L)

  })

  it("starts the members longest first, or in rank order with optimize_order = FALSE, on the window and in this session at the full width, keeping them by rank", {

    ## Costs rising with rank, so longest first is the last-ranked first
    obj <- ranked_members(3L)
    local_mocked_bindings(config_costs = function(configs, n_rows) as.numeric(seq_len(nrow(configs))))

    started <- character(0)
    local_mocked_bindings(fit_single_config = function(config_row, ..., allow_par, split_F) {
      started <<- c(started, config_row$config_id)
      stand_in(config_row, split_F = split_F)
    })

    run <- function(n, w, optimize_order) {
      local_tasks_in_session(n)
      started <<- character(0)
      fitted <- suppressWarnings(fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                                     control = control_horizons(allow_par = TRUE, workers_per_config = w,
                                                                optimize_order = optimize_order)))
      list(started = started, ids = fitted$models$results$config_id, width = fitted$models$layout$width,
           order = fitted$models$layout$order)
    }

    ids <- sprintf("cfg_%03d", 1:3)

    ## Each a task of its own, and at the full width in this session
    for (case in list(list(n = 4L, w = 1L), list(n = 2L, w = 2L))) {

      longest <- run(case$n, case$w, TRUE)
      ranked  <- run(case$n, case$w, FALSE)
      what    <- paste("width", case$w)

      expect_identical(longest$width, case$w, label = what)
      expect_identical(longest$started, rev(ids), label = what)
      expect_identical(ranked$started, ids, label = what)

      ## The order the record says ran
      expect_identical(c(longest$order, ranked$order), c("longest first", "grid"), label = what)

      ## Kept by rank whatever order they ran in
      expect_identical(longest$ids, ids, label = what)
      expect_identical(ranked$ids, ids, label = what)

    }

  })

  it("stops when the first members to come in fail the same way across two models, and not when a success comes in with them", {

    ## Five members ranked rf, cubist, rf, cubist, rf: the first three fail
    ## alike, the last two succeed
    obj   <- ranked_members(5L)
    fails <- c("cfg_001", "cfg_002", "cfg_003")

    ## Equal costs, so the window starts them in rank order, each member on
    ## one daemon
    local_mocked_bindings(
      fit_single_config = function(config_row, ..., split_F) stand_in(config_row, config_row$config_id %in% fails, split_F = split_F),
      config_costs      = function(configs, n_rows) rep(1, nrow(configs))
    )

    run <- function(n, w = 1L) {
      local_tasks_in_session(n)
      suppressWarnings(fit(obj, n_best = 5L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                           control = control_horizons(allow_par = TRUE, workers_per_config = w)))
    }

    ## At the full width they run one after another in this session, in
    ## rank order: the third failure trips it with two members still to fit
    err <- expect_error(run(2L, w = 2L), class = "horizons_error_systemic")

    expect_identical(err$results$results$config_id, fails)
    expect_match(conditionMessage(err), "The first 3 members to run all failed the same way, across 2 models",
                 fixed = TRUE)
    expect_match(conditionMessage(err), "`fit()` stopped rather than run the other 2", fixed = TRUE)

    ## On four the first four come in in one pass, the three failures and a
    ## success, while the fifth waits: the success is read first, so the
    ## failures are ordinary ones and the fit returns. Read failures first,
    ## they would trip it with the fifth still to fit.
    fitted <- tryCatch(run(4L), horizons_error_systemic = function(e) e)

    expect_s3_class(fitted, "horizons_fit")
    expect_identical(fitted$models$results$status, c("failed", "failed", "failed", "success", "success"))
    expect_identical(fitted$models$best_config, "cfg_004")

  })

  it("says in its summary and on the log that a member ran again on its own daemon after its inner daemons stopped", {

    obj <- ranked_members(3L)

    ## Each member on two inner daemons, which start; one of the first
    ## member's stops while it runs, the count up by one, and its task runs
    ## it again without them
    local_tasks_in_session(4L)
    local_mocked_bindings(
      fit_single_config   = function(config_row, ..., split_F) stand_in(config_row, split_F = split_F),
      start_inner_daemons = function(...) TRUE,
      watch_inner_daemons = function(expr, n, id) {
        value <- expr
        if (id != "cfg_001") return(value)
        structure(list(id = id, started = n, connected = n - 1L, oom_kills = 1L), class = "horizons_inner_daemon_died")
      }
    )

    out <- utils::capture.output(fitted <- suppressWarnings(
      fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
          control = control_horizons(allow_par = TRUE, workers_per_config = 2L, verbose = TRUE))
    ))

    expect_identical(fitted$models$results$status, rep("success", 3L))
    expect_identical(grep("ran again on its own daemon", out, value = TRUE, fixed = TRUE),
                     "\u2502  \u251C\u2500 Inner daemons: 1 member ran again on its own daemon after its inner daemons stopped (see the log)")

    note <- fitted$log[fitted$log$type == "note" & grepl("stopped while it ran", fitted$log$message, fixed = TRUE), ]
    expect_identical(note$ids, list("cfg_001"))
    expect_identical(fitted$models$layout$reruns, 1L)
    expect_match(gsub("\\s+", " ", note$message),
                 "The inner daemons `fit()` started for 1 member stopped while it ran, so it ran again on its own daemon, without them:",
                 fixed = TRUE)

  })

  it("runs a debug run in this session, as one asked for in parallel on the members axis", {

    obj <- members_axis_obj()

    local_mocked_bindings(
      fit_single_config      = function(config_row, ..., split_F) stand_in(config_row, split_F = split_F),
      check_parallel_backend = function(...) stop("the backend was checked"),
      fit_member_worker      = function(...) stop("a member was sent out")
    )

    fitted <- suppressWarnings(fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                                   control = control_horizons(allow_par = TRUE, debug = TRUE)))

    expect_identical(fitted$models$workers, 1L)
    expect_null(fitted$models$layout)

  })

})


## The members fitted in this session, read once per process: what every
## members-axis run is compared with
members_in_turn <- function() {
  memo_fixture("members_axis_in_turn", function() {
    suppressWarnings(fit(members_axis_obj(), n_best = 3L, seed = 42L, control = members_control()))
  })
}

describe("fit() - the members axis on daemons (#60)", {

  it("fits every member on two daemons as this session does, and leaves the daemons as it found them (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()
    skip_if_not_installed("Cubist")

    obj     <- members_axis_obj()
    in_turn <- members_in_turn()
    expect_fits_nontrivial(in_turn)

    local_test_daemons(2)
    before <- daemons_record()

    on_two <- with_deadline(suppressWarnings(
      fit(obj, n_best = 3L, seed = 42L, control = members_control(allow_par = TRUE))
    ), 300)

    expect_identical(daemons_record(), before)
    ## The members ran on the daemons: more tasks completed than the one each
    ## the check at the door spends and rf's fold preparations
    expect_gt(mirai::info()[["completed"]], 2L + 4L)

    expect_same_members(on_two, in_turn)
    expect_identical(on_two$models$workers, 2L)
    expect_identical(on_two$models$layout$width, 1L)

  })

  it("fits members whose folds run on inner daemons as this session does (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()
    skip_if_not_installed("Cubist")

    obj     <- members_axis_obj()
    in_turn <- members_in_turn()

    ## At a width of two on three daemons each member runs alone, its three
    ## folds on two inner daemons; each daemon notes the inner daemons its
    ## member's task has connected as the member starts
    local_test_daemons(3)

    started <- withr::local_tempfile(pattern = "started")
    with_deadline(mirai::everywhere({
      ns   <- asNamespace("horizons")
      real <- get("fit_single_config", envir = ns)
      utils::assignInNamespace("fit_single_config", function(config_row, ...) {
        cat(paste0(config_row$config_id, " ", sum(mirai::info()[["connections"]]), "\n"), file = started, append = TRUE)
        real(config_row, ...)
      }, ns = "horizons")
    }, started = started)[], 30)

    split <- with_deadline(suppressWarnings(
      fit(obj, n_best = 3L, seed = 42L, control = members_control(allow_par = TRUE, workers_per_config = 2L))
    ), 300)

    expect_setequal(readLines(started), paste(in_turn$models$results$config_id, 2L))
    expect_false(any(grepl("did not connect", split$log$message, fixed = TRUE)))
    expect_same_members(split, in_turn)

  })

  it("stops as systemic, with the members so far, when a member's daemon dies, and cancels the member in flight (installed build)", {

    skip_unless_slow_tier()
    skip_on_cran()
    skip_if_dev_package()

    ## Ranked, and started, in config order: the first two together, the
    ## third once a daemon is free
    obj <- rank_configs_as(members_axis_obj(), c("cfg_001", "cfg_002", "cfg_003"))
    local_mocked_bindings(config_costs = function(configs, n_rows) as.numeric(rev(seq_len(nrow(configs)))))

    local_test_daemons(2)
    marks <- withr::local_tempdir()

    ## On the daemons, through the file system, every wait with a deadline:
    ## the first member finishes; the second holds its daemon until the run
    ## has stopped; the third, started on the first's daemon, kills it once
    ## the first is in, a poll later
    with_deadline(mirai::everywhere({
      ns   <- asNamespace("horizons")
      real <- get("fit_single_config", envir = ns)
      utils::assignInNamespace("fit_single_config", function(config_row, ...) {
        id    <- config_row$config_id
        until <- Sys.time() + 100
        file.create(file.path(marks, paste0(id, "-started")))
        if (id == "cfg_002") {
          while (Sys.time() < until) Sys.sleep(0.05)
        }
        if (id == "cfg_003") {
          while (!file.exists(file.path(marks, "cfg_001-done")) && Sys.time() < until) Sys.sleep(0.05)
          Sys.sleep(1)
          eval(kill)
        }
        value <- real(config_row, ...)
        file.create(file.path(marks, paste0(id, "-done")))
        value
      }, ns = "horizons")
    }, marks = marks, kill = kill_this_process)[], 30)

    err <- expect_error(
      with_deadline(suppressWarnings(fit(obj, n_best = 3L, seed = 42L, compute_uq = FALSE, compute_ad = FALSE,
                                         control = control_horizons(allow_par = TRUE))), 120),
      class = "horizons_error_systemic"
    )

    ## Raised once, by the window, naming the member and the transport's
    ## error value
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, paste("The mirai daemon running member \"cfg_003\" stopped while it ran",
                            "(`errorValue` 19, Connection reset), so `fit()` cannot go on."),
                 fixed = TRUE)
    expect_match(msg, "in this error's results field", fixed = TRUE)
    expect_null(err$parent)
    expect_identical(err$results$results$config_id, "cfg_001")
    expect_identical(err$results$results$status, "success")

    ## The second member was canceled, not run on: once the daemon left is
    ## idle, it has not finished
    with_deadline(while (mirai::info()[["executing"]] > 0L) Sys.sleep(0.1), 60)
    expect_setequal(list.files(marks), c("cfg_001-started", "cfg_001-done", "cfg_002-started", "cfg_003-started"))

  })

})
