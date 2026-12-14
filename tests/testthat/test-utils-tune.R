## ---------------------------------------------------------------------------
## Tests: the helpers that gather what tune and the fold preps report
## ---------------------------------------------------------------------------

describe("capture_fold_warnings()", {

  it("records another package's warning with its fold and muffles it, and lets a horizons warning go on", {

    seen <- character(0)

    out <- withCallingHandlers(
      capture_fold_warnings({
        warning("a step warned", call. = FALSE)
        warn_in_unit("quality", "A horizons notice.")
        "the prep"
      }, "Fold2"),
      warning = function(w) {
        seen <<- c(seen, conditionMessage(w))
        rlang::cnd_muffle(w)
      }
    )

    expect_identical(out$value, "the prep")
    expect_identical(out$arrivals$cause, "a step warned")
    expect_identical(out$arrivals$fold, "Fold2")
    expect_identical(seen, "A horizons notice.")

  })

  it("lets a warning signaled without a muffle restart go on to the unit, recording nothing", {

    ## warn = -1: the warning goes on past the helper, as it should, and
    ## testthat would otherwise report it as the test's
    withr::local_options(warn = -1)
    seen <- 0L
    out  <- NULL

    expect_no_error(out <- withCallingHandlers(
      capture_fold_warnings({
        signalCondition(simpleWarning("A warning with no muffle restart."))
        "the prep"
      }, "Fold1"),
      warning = function(w) seen <<- seen + 1L
    ))

    expect_identical(out$value, "the prep")
    expect_identical(nrow(out$arrivals), 0L)
    expect_identical(seen, 1L)

  })

})

describe("fold_warning_records()", {

  it("keeps each group's location and the folds that raised it", {

    recs <- fold_warning_records(list(
      tibble::tibble(cause = "a step warned", where = "`step_foo()`", class = "simpleWarning", fold = "Fold1"),
      tibble::tibble(cause = c("a step warned", "another"), where = c("`step_foo()`", NA), class = "simpleWarning",
                     fold = "Fold3")
    ), 3L)

    expect_identical(recs$cause, c("a step warned", "another"))
    expect_identical(recs$where, c("`step_foo()`", NA))
    expect_identical(recs$folds, list(c("Fold1", "Fold3"), "Fold3"))
    expect_identical(recs$n, c(2L, 1L))

  })

})

## ---------------------------------------------------------------------------
## Each warning record's type and class
## ---------------------------------------------------------------------------

describe("unit_warning_records()", {

  it("keeps the type and the root class the unit recorded for each warning and note", {

    records <- run_unit({
      rlang::warn("a classed warning", class = "upstream_warning")
      warning("a plain warning", call. = FALSE)
      warn_in_unit("substitution", "Kept the grid's choice.")
      note_in_unit("A note from the package.")
    }, "configuration", "cfg_1")$records

    recs <- unit_warning_records(records)

    expect_identical(recs$type, c("warning", "warning", "warning", "note"))
    expect_identical(recs$class, c("upstream_warning", "simpleWarning", "horizons_warning_substitution",
                                   "horizons_note"))

  })

})

describe("fold_warning_records()", {

  it("keeps the root class a fold prep's warning was raised with", {

    arrivals <- lapply(c("Fold1", "Fold2"), function(fold) {
      capture_fold_warnings(rlang::warn("a step warned", class = "step_warning"), fold)$arrivals
    })

    expect_identical(arrivals[[1]]$class, "step_warning")

    recs <- fold_warning_records(arrivals, 2L)

    expect_identical(recs$class, "step_warning")
    expect_identical(recs$type, "warning")
    expect_identical(recs$folds, list(c("Fold1", "Fold2")))

  })

})

describe("summarise_warning_records()", {

  ## tune's notes of the warning, on two folds: text, with no class
  tune_notes <- function(note) {
    x <- tibble::tibble(
      id     = c("Fold1", "Fold2"),
      .notes = rep(list(tibble::tibble(location = "preprocessor 1/1", type = "warning", note = note)), 2L)
    )
    class(x) <- c("tune_results", class(x))
    tune_note_records(x, "warning", scope = "cv")
  }

  it("gives a caught warning and tune's note of it one line with the caught warning's class, a line tune alone kept no class, and the package's own line the type note", {

    caught <- run_unit(rlang::warn("careful: 3 columns", class = "upstream_warning"),
                       "configuration", "cfg_1")$records

    ## tune's records first, so the line's class is not simply its first
    ## record's
    lines <- summarise_warning_records(dplyr::bind_rows(
      tune_notes("careful: 3 columns"),
      unit_warning_records(caught),
      tune_notes("only tune kept this"),
      text_records("Cross-validated ccc is NA.", pinned = TRUE)
    ))

    expect_identical(lines$line, c("careful: 3 columns (2 of 2 folds)", "only tune kept this (2 of 2 folds)",
                                   "Cross-validated ccc is NA."))
    expect_identical(lines$type, c("warning", "warning", "note"))
    expect_identical(lines$class, c("upstream_warning", NA, NA))
    expect_identical(lines$n, c(3L, 2L, 1L))

  })

  it("takes each text's class from text_records(), and a text that arrives twice its first", {

    recs <- text_records(c("a", "b", "a"), class = c("first_warning", NA, "second_warning"))

    expect_identical(recs$cause, c("a", "b"))
    expect_identical(recs$class, c("first_warning", NA))
    expect_identical(recs$type, c("warning", "warning"))
    expect_identical(text_records("a line", pinned = TRUE)$type, "note")

  })

  it("gives records and lines no column for what the tree always shows, which is read from the type and the class", {

    caught <- run_unit({
      warn_in_unit("substitution", "Kept the grid's choice.")
      note_in_unit("A note from the package.")
    }, "configuration", "cfg_1")$records

    records <- dplyr::bind_rows(
      unit_warning_records(caught),
      fold_warning_records(list(tibble::tibble(cause = "a step warned", where = NA_character_, class = "step_warning",
                                               fold = "Fold1")), 3L),
      tune_notes("only tune kept this"),
      text_records("A line the package wrote.", pinned = TRUE),
      ## A warning a worker caught outside the unit, with a horizons class
      text_records("Kept the grid's choice on a worker.", class = "horizons_warning_substitution")
    )

    columns <- c("cause", "where", "type", "class", "n", "scope", "folds", "n_folds")
    expect_identical(names(new_warning_log()), columns)
    expect_identical(names(records), columns)
    expect_identical(names(summarise_warning_records(records)), c("line", "type", "class", "n"))
    expect_identical(names(summarise_warning_records(new_warning_log())), c("line", "type", "class", "n"))

    ## The worker's horizons warning is shown however many others arrive
    shown <- render_warning_log(dplyr::bind_rows(records, text_records(rep(c("p", "q", "r", "s", "t", "u"), 3))))
    expect_true("Kept the grid's choice on a worker." %in% shown)
    expect_true("Kept the grid's choice." %in% shown)

  })

})

## ---------------------------------------------------------------------------
## A prediction that overflowed its back-transform on a fold
## ---------------------------------------------------------------------------
## A log or square-root back-transform that overflows gives an infinite
## prediction, so rmse, rrmse and mae are infinite on that fold; a fold with
## no predictions has them NA. The per-fold metrics of a real tune result are
## edited by hand.

describe("the fold rule on a fold whose rmse is not finite", {

  set.seed(4903)
  d <- tibble::tibble(x1 = stats::rnorm(40), x2 = stats::rnorm(40))
  d$y <- 1 + 2 * d$x1 + stats::rnorm(40, sd = 0.3)
  folds <- rsample::vfold_cv(d, v = 3)

  wf <- workflows::workflow() |>
    workflows::add_recipe(recipes::recipe(y ~ ., d)) |>
    workflows::add_model(parsnip::rand_forest(mtry = tune::tune(), trees = 50) |>
                           parsnip::set_engine("ranger") |>
                           parsnip::set_mode("regression"))

  ps <- dials::finalize(workflows::extract_parameter_set_dials(wf), d[, 1:2])

  set.seed(4904)
  tr <- tune::tune_grid(wf, folds, grid = 2, param_info = ps, metrics = tuning_metric_set("none"))

  by_rmse   <- tune::show_best(tr, metric = "rmse", n = Inf)$.config
  tune_fold <- tune::collect_metrics(tr, summarize = FALSE)

  ## The per-fold metrics with `metrics` of the candidates `configs` set to
  ## `value` on Fold1, read by every caller for the calling test
  local_fold_values <- function(configs, metrics, value, .env = parent.frame()) {
    per_fold <- tune_fold
    hit      <- per_fold$.config %in% configs & per_fold$id == "Fold1" & per_fold$.metric %in% metrics
    per_fold$.estimate[hit] <- value
    real_metrics <- tune::collect_metrics
    testthat::local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
      if (summarize) real_metrics(x, ...) else per_fold
    }, .package = "tune", .env = .env)
  }

  overflow <- c("rmse", "rrmse", "mae")

  it("names the overflow when a candidate left out has an infinite rmse on a fold, and gives no reason when it is NA", {

    local_fold_values(by_rmse[1], overflow, Inf)

    expect_identical(
      incomplete_note(tr, "rmse", 3L, n_grid = 2L),
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse (rmse is not finite on a fold where a back-transformed prediction overflowed)."
    )
    expect_identical(select_complete(tr, "rmse", 3L)$.config, by_rmse[2])

    ## With every candidate overflowed there is none to choose, and the
    ## failure says why
    local_fold_values(by_rmse, overflow, Inf)
    err <- expect_error(abort_none_complete(tr, "rmse", "grid candidate"), class = "horizons_error_run")
    expect_match(conditionMessage(err),
                 "no grid candidate was scored on every fold by rmse: rmse is not finite on a fold where a back-transformed prediction overflowed",
                 fixed = TRUE)

    ## A fold with no predictions is not an overflow
    local_fold_values(by_rmse[1], overflow, NA_real_)
    expect_identical(
      incomplete_note(tr, "rmse", 3L, n_grid = 2L),
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse."
    )

  })

  it("names the overflow under mae and rrmse as the choosing metric too", {

    local_fold_values(by_rmse[1], overflow, Inf)

    for (m in c("mae", "rrmse")) {
      expect_identical(
        incomplete_note(tr, m, 3L, n_grid = 2L),
        paste0("1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by ",
               m, " (", m, " is not finite on a fold where a back-transformed prediction overflowed)."),
        info = m
      )
    }

  })

  it("names the overflow in fit()'s note when the re-tune leaves out evaluate()'s point for it, under rmse and rrmse", {

    ## evaluate()'s point is the candidate best by rmse
    incumbent <- tune_fold[tune_fold$.config == by_rmse[1], "mtry"][1, ]
    line      <- function(m, why = NULL) {
      paste0("evaluate()'s hyperparameters were not scored on every fold by ", m, " in fit()'s re-tune",
             if (!is.null(why)) paste0(" (", why, ")"), ", so the re-tune's best candidate was taken.")
    }

    local_fold_values(by_rmse[1], overflow, Inf)
    for (m in c("rmse", "rrmse")) {
      expect_identical(retune_left_out_line(tr, incumbent, m),
                       line(m, paste(m, "is not finite on a fold where a back-transformed prediction overflowed")),
                       info = m)
    }

    ## A fold with no predictions is not an overflow
    local_fold_values(by_rmse[1], overflow, NA_real_)
    expect_identical(retune_left_out_line(tr, incumbent, "rmse"), line("rmse"))

    ## Another candidate's overflow is not the point's
    local_fold_values(by_rmse[2], overflow, Inf)
    expect_identical(retune_left_out_line(tr, incumbent, "rmse"), line("rmse"))

  })

  it("under debug, leaves out a candidate whose rmse is infinite on a fold and goes on, and stops for one with no rmse there", {

    local_fold_values(by_rmse[1], overflow, Inf)
    ranked <- NULL
    expect_no_error(ranked <- rank_complete(tr, "rmse", 3L, debug = TRUE))
    expect_identical(ranked$.config, by_rmse[2])

    local_fold_values(by_rmse[1], overflow, NA_real_)
    err <- expect_error(rank_complete(tr, "rmse", 3L, debug = TRUE), class = "horizons_error_run")
    expect_match(conditionMessage(err), "a candidate was not scored on every fold by rmse", fixed = TRUE)

  })

})
