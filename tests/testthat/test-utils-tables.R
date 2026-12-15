## ---------------------------------------------------------------------------
## Tests: the results tables' builders, readers and checks
## ---------------------------------------------------------------------------

## A tune result's per-fold metrics written by hand: three grid candidates
## and two Bayesian iterations of a model tuning mtry and min_n, on three
## folds, each value distinct. `iter = FALSE` gives a grid's result, which
## has no .iter column.
hand_per_fold <- function(iter = TRUE) {

  cands <- tibble::tibble(
    .config = c("pre0_mod1_post0", "pre0_mod2_post0", "pre0_mod3_post0", "iter01", "iter02"),
    .iter   = c(0L, 0L, 0L, 1L, 2L),
    mtry    = c(2L, 5L, 9L, 3L, 4L),
    min_n   = c(10L, 4L, 20L, 7L, 8L)
  )
  if (!iter) cands <- cands[cands$.iter == 0L, ]

  rows <- tidyr::expand_grid(cands, id = paste0("Fold", 1:3), .metric = names(METRICS))
  rows$.estimator <- "standard"
  rows$.estimate  <- seq_len(nrow(rows)) / 100

  rows[c("id", "mtry", "min_n", ".metric", ".estimator", ".estimate", ".config", if (iter) ".iter")]

}

## A stand-in for the tune result the hand-written metrics are read from:
## tune names a result's tuned parameters on its `parameters` attribute
hand_result <- structure(list(), parameters = tibble::tibble(id = c("mtry", "min_n")))

## tune::collect_metrics() reading `per_fold` for the calling test
local_per_fold <- function(per_fold, .env = parent.frame()) {

  real <- tune::collect_metrics
  testthat::local_mocked_bindings(collect_metrics = function(x, ..., summarize = TRUE) {
    if (summarize) real(x, ...) else per_fold
  }, .package = "tune", .env = .env)

}

## A scored configuration's slice from the hand-written result, its chosen
## candidate iter01 (helper-parallel.R's scored_slice() is another thing)
hand_result_slice <- function(config_id = "cfg_001", outcome = "SOC", notes = NULL) {

  best       <- tibble::tibble(mtry = 3L, min_n = 7L, .config = "iter01")
  candidates <- candidate_tables(hand_result, best, config_id, outcome)

  new_slice(
    config_id  = config_id,
    outcome    = outcome,
    status     = "success",
    cv         = chosen_cv_rows(candidates$candidates, 3L),
    test       = list(metrics = tibble::tibble(.metric = rev(names(METRICS)), .estimate = rev(seq_along(METRICS)) + 0.5),
                      n_bounded = 0L),
    train      = hand_scores(seq_along(METRICS) + 0.25),
    candidates = candidates,
    search     = list(below_prune_threshold = FALSE, bayes_iter = 2L, bayes_stop = "completed"),
    notes      = notes,
    runtime_secs = 1.5,
    slot       = "evaluation"
  )

}

## A member's slice: with `searched` its re-tune's candidates from the
## hand-written result, its chosen candidate iter01; without, the point it
## kept, with no candidates
hand_member_slice <- function(config_id = "cfg_001", outcome = "SOC", searched = TRUE, notes = NULL) {

  best       <- tibble::tibble(mtry = 3L, min_n = 7L, .config = "iter01")
  candidates <- if (searched) {
    candidate_tables(hand_result, best, config_id, outcome)
  } else {
    point_tables(best[c("mtry", "min_n")], config_id, outcome)
  }

  new_slice(
    config_id  = config_id,
    outcome    = outcome,
    status     = "success",
    cv         = tibble::tibble(.metric = names(METRICS), .estimate = seq_along(METRICS) / 10, std_err = 0.01),
    test       = hand_scores(seq_along(METRICS) + 0.5),
    train      = hand_scores(seq_along(METRICS) + 0.25),
    candidates = candidates,
    search     = list(warm_start = TRUE, start_grid_size = if (searched) 3L else NA_integer_,
                      bayes_iter = if (searched) 2L else NA_integer_,
                      bayes_stop = if (searched) "completed" else NA_character_, retune_moved = FALSE),
    results    = list(cv_above_test = FALSE, cv_above_test_reason = NA_character_),
    notes      = notes,
    runtime_secs = 2.5,
    slot       = "models"
  )

}

describe("empty_tables() and bind_slices()", {

  it("hold the six tables with their columns and types, and bind no slices to the same", {

    empty <- empty_tables("evaluation")

    expect_named(empty, RESULTS_TABLES)
    expect_identical(
      lapply(empty, function(x) vapply(x, typeof, character(1))),
      list(
        results    = c(config_id = "character", outcome = "character", status = "character", runtime_secs = "double"),
        metrics    = c(config_id = "character", outcome = "character", set = "character", group = "character",
                       .metric = "character", .estimate = "double", std_err = "double", n_bounded = "integer"),
        params     = c(config_id = "character", outcome = "character", candidate = "integer",
                       parameter = "character", value = "double", chosen = "logical"),
        search     = c(config_id = "character", outcome = "character", below_prune_threshold = "logical",
                       bayes_iter = "integer", bayes_stop = "character"),
        notes      = c(config_id = "character", outcome = "character", type = "character", class = "character",
                       note = "character", n = "integer", trace = "list"),
        candidates = c(config_id = "character", outcome = "character", candidate = "integer", iter = "integer",
                       group = "character", .metric = "character", mean = "double", std_err = "double",
                       n = "integer", chosen = "logical")
      )
    )
    expect_true(all(vapply(empty, nrow, integer(1)) == 0L))
    expect_identical(bind_slices(list(), "evaluation"), empty)

  })

  it("give the members their own columns in their places, and the shared columns as the evaluation's", {

    members    <- empty_tables("models")
    evaluation <- empty_tables("evaluation")

    expect_named(members, RESULTS_TABLES)
    expect_identical(vapply(members$results, typeof, character(1)),
                     c(config_id = "character", outcome = "character", status = "character",
                       cv_above_test = "logical", cv_above_test_reason = "character", runtime_secs = "double"))
    expect_identical(vapply(members$search, typeof, character(1)),
                     c(config_id = "character", outcome = "character", warm_start = "logical",
                       start_grid_size = "integer", bayes_iter = "integer", bayes_stop = "character",
                       retune_moved = "logical"))
    for (name in c("metrics", "params", "notes", "candidates")) {
      expect_identical(members[[name]], evaluation[[name]], label = name)
    }
    expect_true(all(vapply(members, nrow, integer(1)) == 0L))
    expect_identical(bind_slices(list(), "models"), members)

    expect_error(empty_tables("ensemble"), class = "rlang_error")

  })

})

describe("new_slice(), failed_slice() and point_tables() for a member", {

  local_per_fold(hand_per_fold())

  it("writes a member's own columns, and its search's candidates when it searched", {

    slice <- hand_member_slice("cfg_001")

    expect_identical(slice$results[c("status", "cv_above_test", "cv_above_test_reason", "runtime_secs")],
                     tibble::tibble(status = "success", cv_above_test = FALSE, cv_above_test_reason = NA_character_,
                                    runtime_secs = 2.5))
    expect_identical(slice$search[c("warm_start", "start_grid_size", "bayes_iter", "bayes_stop", "retune_moved")],
                     tibble::tibble(warm_start = TRUE, start_grid_size = 3L, bayes_iter = 2L, bayes_stop = "completed",
                                    retune_moved = FALSE))
    expect_identical(nrow(slice$candidates), 5L * length(METRICS))
    expect_identical(params_point(slice$params, "cfg_001"), tibble::tibble(mtry = 3, min_n = 7))

  })

  it("keeps a failed member's record of its search, and leaves the rest NA", {

    slice <- failed_slice("cfg_003", "SOC", "Final fit failed: boom", class = "simpleError",
                          search = list(warm_start = TRUE, start_grid_size = 3L, bayes_iter = 4L,
                                        bayes_stop = "no_improve", retune_moved = TRUE),
                          runtime_secs = 0.5, slot = "models")

    expect_identical(slice$search[c("warm_start", "start_grid_size", "bayes_iter", "bayes_stop", "retune_moved")],
                     tibble::tibble(warm_start = TRUE, start_grid_size = 3L, bayes_iter = 4L,
                                    bayes_stop = "no_improve", retune_moved = TRUE))
    expect_identical(slice$results[c("status", "cv_above_test", "cv_above_test_reason")],
                     tibble::tibble(status = "failed", cv_above_test = NA, cv_above_test_reason = NA_character_))
    expect_identical(slice_failure(slice), list(config_id = "cfg_003", class = "simpleError",
                                                message = "Final fit failed: boom"))
    for (table in c("metrics", "params", "candidates")) expect_identical(nrow(slice[[table]]), 0L, label = table)

  })

  it("gives the point a member kept one chosen params row per parameter, with no candidate, and no candidates rows", {

    point <- point_tables(tibble::tibble(mtry = 3L, learn_rate = 0.0123), "cfg_001", "SOC")

    expect_null(point$candidates)
    expect_identical(point$params, tibble::tibble(config_id = "cfg_001", outcome = "SOC", candidate = NA_integer_,
                                                  parameter = c("mtry", "learn_rate"), value = c(3, 0.0123),
                                                  chosen = TRUE))
    expect_identical(params_point(point$params, "cfg_001"), tibble::tibble(mtry = 3, learn_rate = 0.0123))

    slice <- hand_member_slice("cfg_002", searched = FALSE)
    expect_identical(nrow(slice$candidates), 0L)
    expect_identical(slice$search$start_grid_size, NA_integer_)

  })

  it("refuses a results or search row written without one of its columns, or with one its table lacks", {

    expect_error(failed_slice("cfg_003", "SOC", "boom", search = list(below_prune_threshold = NA), slot = "models"),
                 class = "horizons_error_internal")
    expect_error(new_slice("cfg_001", "SOC", "success", cv = tibble::tibble(.metric = character(0)),
                           test = hand_scores(rep(NA_real_, 6)), train = hand_scores(rep(NA_real_, 6)), candidates = list(),
                           search = list(bayes_iter = 1L, bayes_stop = "completed"), slot = "models"),
                 class = "horizons_error_internal")

  })

})

describe("new_slice()", {

  local_per_fold(hand_per_fold())

  it("gives eighteen metrics rows, cross-validated then test then train in METRICS' order, with no standard error on a test or training row, and the parameters as doubles", {

    slice <- hand_result_slice()

    expect_identical(slice$results$status, "success")
    expect_identical(slice$metrics$set, rep(c("cv", "test", "train"), each = length(METRICS)))
    expect_identical(slice$metrics$.metric, rep(names(METRICS), 3L))
    expect_true(all(is.na(slice$metrics$group)))
    expect_true(all(is.na(slice$metrics$std_err[slice$metrics$set %in% c("test", "train")])))
    expect_true(all(!is.na(slice$metrics$std_err[slice$metrics$set == "cv"])))
    expect_identical(slice$metrics$.estimate[slice$metrics$set == "train"], seq_along(METRICS) + 0.25)
    ## The test values in METRICS' order, whatever order they came in
    expect_identical(slice$metrics$.estimate[slice$metrics$set == "test"], seq_along(METRICS) + 0.5)
    expect_type(slice$params$value, "double")
    expect_identical(slice$search[c("below_prune_threshold", "bayes_iter", "bayes_stop")],
                     tibble::tibble(below_prune_threshold = FALSE, bayes_iter = 2L, bayes_stop = "completed"))
    expect_identical(nrow(slice$notes), 0L)

  })

  it("writes each set's count of bounded predictions on its six rows, and none on the cross-validated rows", {

    slice <- new_slice("cfg_001", "SOC", "success",
                       cv         = tibble::tibble(.metric = names(METRICS), .estimate = 1, std_err = 0.1),
                       test       = hand_scores(rep(2, 6), n_bounded = 3L),
                       train      = hand_scores(rep(3, 6), n_bounded = 0L),
                       candidates = point_tables(tibble::tibble(mtry = 2), "cfg_001", "SOC"),
                       search     = list(warm_start = TRUE, start_grid_size = NA_integer_, bayes_iter = NA_integer_,
                                         bayes_stop = NA_character_, retune_moved = FALSE),
                       results    = list(cv_above_test = FALSE, cv_above_test_reason = NA_character_),
                       slot       = "models")

    expect_identical(slice$metrics$n_bounded, rep(c(NA, 3L, 0L), each = length(METRICS)))

  })

})

describe("failed_slice() and unevaluated_slice()", {

  it("give a failed configuration one results row, its search's record, its error and its warnings, and nothing else", {

    warned <- warning_notes(text_records("a package warned"), "cfg_002", "SOC")
    slice  <- failed_slice("cfg_002", "SOC", "Grid search failed: boom", class = "simpleError",
                           trace = c("1. f()", "2. g()"),
                           search = list(bayes_iter = 3L, bayes_stop = "stopped_on_error"),
                           notes = warned, runtime_secs = 0.2, slot = "evaluation")

    expect_identical(slice$results$status, "failed")
    expect_identical(slice$search$bayes_iter, 3L)
    expect_identical(slice$search$bayes_stop, "stopped_on_error")
    expect_identical(slice$notes$type, c("error", "warning"))
    expect_identical(slice$notes$class, c("simpleError", NA))
    expect_identical(slice$notes$note, c("Grid search failed: boom", "a package warned"))
    expect_identical(slice$notes$trace, list(c("1. f()", "2. g()"), NULL))
    for (table in c("metrics", "params", "candidates")) expect_identical(nrow(slice[[table]]), 0L, label = table)

  })

  it("give a configuration the cold start did not evaluate one results row and one search row of NAs", {

    slice <- unevaluated_slice("cfg_001", "SOC")

    expect_identical(slice$results$status, "not_evaluated")
    expect_identical(slice$search$bayes_stop, NA_character_)
    expect_identical(vapply(slice, nrow, integer(1)),
                     c(results = 1L, metrics = 0L, params = 0L, search = 1L, notes = 0L, candidates = 0L))

  })

})

describe("candidate_tables()", {

  it("keys a Bayesian result's candidates in the grid's order then the iterations', keeps a short one with its folds, and marks the chosen one", {

    per_fold <- hand_per_fold()
    ## iter01 has no rmse on one fold
    per_fold$.estimate[per_fold$.config == "iter01" & per_fold$.metric == "rmse" & per_fold$id == "Fold2"] <- NA
    local_per_fold(per_fold)

    got <- candidate_tables(hand_result, tibble::tibble(mtry = 3L, min_n = 7L, .config = "iter01"),
                            "cfg_001", "SOC")
    cand <- got$candidates

    expect_identical(unique(cand$candidate), 1:5)
    expect_identical(cand$iter[!duplicated(cand$candidate)], c(0L, 0L, 0L, 1L, 2L))
    expect_identical(cand$.metric, rep(names(METRICS), 5L))
    expect_identical(unique(cand$candidate[cand$chosen]), 4L)
    expect_true(all(cand$chosen[cand$candidate == 4L]))

    ## The short candidate keeps its mean over the folds it has, with their
    ## count
    short <- cand[cand$candidate == 4L & cand$.metric == "rmse", ]
    kept  <- per_fold$.estimate[per_fold$.config == "iter01" & per_fold$.metric == "rmse"]
    expect_identical(short$n, 2L)
    expect_equal(short$mean, mean(kept, na.rm = TRUE))

    ## Each candidate's parameters, candidate by candidate, as doubles
    expect_identical(got$params$candidate, rep(1:5, each = 2L))
    expect_identical(got$params$parameter, rep(c("mtry", "min_n"), 5L))
    expect_identical(got$params$value, as.double(c(2, 10, 5, 4, 9, 20, 3, 7, 4, 8)))
    expect_identical(got$params$chosen, rep(c(FALSE, FALSE, FALSE, TRUE, FALSE), each = 2L))

  })

  it("counts a grid's candidates, which have no iteration column, as iteration 0", {

    local_per_fold(hand_per_fold(iter = FALSE))

    got <- candidate_tables(hand_result, tibble::tibble(mtry = 5L, min_n = 4L, .config = "pre0_mod2_post0"),
                            "cfg_001", "SOC")

    expect_identical(unique(got$candidates$candidate), 1:3)
    expect_identical(unique(got$candidates$iter), 0L)
    expect_identical(unique(got$candidates$candidate[got$candidates$chosen]), 2L)
    expect_identical(unique(got$params$candidate[got$params$chosen]), 2L)

  })

})

describe("candidate_tables() and the tuned parameters", {

  it("takes the tuned parameters from the tune result, not from every other column of its metrics", {

    ## A column tune adds to the per-fold metrics that is not a parameter
    per_fold <- hand_per_fold(iter = FALSE)
    per_fold$.eval_time <- NA_real_
    local_per_fold(per_fold)

    got <- candidate_tables(hand_result, tibble::tibble(mtry = 5L, min_n = 4L, .config = "pre0_mod2_post0"),
                            "cfg_001", "SOC")

    expect_identical(unique(got$params$parameter), c("mtry", "min_n"))
    expect_false(anyNA(got$params$value))

  })

})

describe("candidate_tables() on a real tune result", {

  it("holds tune's own summary of every candidate, and the chosen candidate's parameters are select_best()'s", {

    set.seed(4903)
    d <- tibble::tibble(x1 = stats::rnorm(40), x2 = stats::rnorm(40))
    d$y <- 1 + 2 * d$x1 + stats::rnorm(40, sd = 0.3)
    folds <- rsample::vfold_cv(d, v = 3)
    wf <- workflows::workflow() |>
      workflows::add_recipe(recipes::recipe(y ~ ., d)) |>
      workflows::add_model(parsnip::rand_forest(mtry = tune::tune(), min_n = tune::tune(), trees = 50) |>
                             parsnip::set_engine("ranger") |>
                             parsnip::set_mode("regression"))
    ps <- dials::finalize(workflows::extract_parameter_set_dials(wf), d[, 1:2])
    ps <- stats::update(ps, min_n = dials::min_n(c(2L, 10L)))
    tr <- withr::with_seed(4904, tune::tune_grid(wf, folds, grid = 3, param_info = ps,
                                                 metrics = tuning_metric_set("none")))
    best <- tune::select_best(tr, metric = "rmse")

    got   <- candidate_tables(tr, best, "cfg_001", "y")
    tunes <- tune::collect_metrics(tr)
    cand  <- got$candidates

    ## Candidate k is the k-th grid candidate tune reports
    configs <- unique(tune::collect_metrics(tr, summarize = FALSE)$.config)
    at      <- match(paste(configs[cand$candidate], cand$.metric), paste(tunes$.config, tunes$.metric))

    expect_identical(nrow(cand), nrow(tunes))
    expect_false(anyNA(at))
    expect_equal(cand$mean, tunes$mean[at], tolerance = 1e-12)
    expect_equal(cand$std_err, tunes$std_err[at], tolerance = 1e-12)
    expect_identical(cand$n, tunes$n[at])
    expect_identical(unique(configs[cand$candidate[cand$chosen]]), best$.config)

    chosen <- cand[cand$chosen, ]
    mine   <- tunes[tunes$.config == best$.config, ]

    point <- got$params[got$params$chosen, ]
    expect_identical(point$value, as.double(unlist(best[point$parameter])))

    ## The cross-validated rows are the chosen candidate's, tune's own means
    rows <- chosen_cv_rows(cand, 3L)
    expect_identical(rows$.estimate, chosen$mean[match(rows$.metric, chosen$.metric)])
    expect_identical(rows$std_err, chosen$std_err[match(rows$.metric, chosen$.metric)])
    expect_equal(rows$.estimate, mine$mean[match(rows$.metric, mine$.metric)], tolerance = 1e-12)

  })

})

describe("chosen_cv_rows()", {

  it("gives each metric's mean and standard error over every fold at the chosen candidate, and both NA when a fold is missing or not finite", {

    per_fold <- hand_per_fold(iter = FALSE)
    mine     <- per_fold$.config == "pre0_mod2_post0"
    per_fold$.estimate[mine & per_fold$.metric == "ccc" & per_fold$id == "Fold1"]      <- NA_real_
    per_fold$.estimate[mine & per_fold$.metric == "rsq_trad" & per_fold$id == "Fold3"] <- -Inf
    local_per_fold(per_fold)

    cand <- candidate_tables(hand_result, tibble::tibble(mtry = 5L, min_n = 4L, .config = "pre0_mod2_post0"),
                             "cfg_001", "SOC")$candidates
    rows <- chosen_cv_rows(cand, 3L)

    expect_identical(rows$.metric, names(METRICS))

    rmse <- per_fold$.estimate[mine & per_fold$.metric == "rmse"]
    expect_equal(rows$.estimate[rows$.metric == "rmse"], mean(rmse))
    expect_equal(rows$std_err[rows$.metric == "rmse"], stats::sd(rmse) / sqrt(3))

    for (m in c("ccc", "rsq_trad")) {
      expect_identical(unlist(rows[rows$.metric == m, c(".estimate", "std_err")], use.names = FALSE),
                       c(NA_real_, NA_real_), label = m)
    }

    ## Only the chosen candidate is read
    other <- per_fold$.config == "pre0_mod1_post0" & per_fold$.metric == "rmse"
    expect_false(isTRUE(all.equal(rows$.estimate[rows$.metric == "rmse"], mean(per_fold$.estimate[other]))))

    ## A mean over fewer folds than were drawn is NA
    expect_true(all(is.na(chosen_cv_rows(cand, 4L)$.estimate)))

  })

})

describe("warning_notes() and render_notes()", {

  it("give one row per line, in order of arrival, with its type, class and count", {

    caught <- run_unit(rlang::warn("careful: 3 columns", class = "upstream_warning"), "configuration", "cfg_1")$records
    notes  <- warning_notes(dplyr::bind_rows(
      text_records(c("careful: 3 columns", "careful: 3 columns")),
      unit_warning_records(caught),
      text_records("Cross-validated ccc is NA.", pinned = TRUE)
    ), "cfg_001", "SOC")

    expect_identical(notes$note, c("careful: 3 columns", "Cross-validated ccc is NA."))
    expect_identical(notes$type, c("warning", "note"))
    expect_identical(notes$class, c("upstream_warning", NA))
    expect_identical(notes$n, c(3L, 1L))
    expect_identical(notes$config_id, c("cfg_001", "cfg_001"))
    expect_identical(notes$trace, list(NULL, NULL))

  })

  it("records a note's class as NA whether it was raised inside the unit or written as text, and keeps a warning's", {

    caught <- run_unit({
      note_in_unit("hidden_units is capped at 5.")
      rlang::warn("careful: 3 columns", class = "upstream_warning")
    }, "configuration", "cfg_1")$records

    notes <- warning_notes(dplyr::bind_rows(
      unit_warning_records(caught),
      text_records("Cross-validated ccc is NA.", pinned = TRUE)
    ), "cfg_001", "SOC")

    expect_identical(notes$note, c("hidden_units is capped at 5.", "careful: 3 columns", "Cross-validated ccc is NA."))
    expect_identical(notes$type, c("note", "warning", "note"))
    expect_identical(notes$class, c(NA, "upstream_warning", NA))

  })

  it("shows the package's lines and horizons' warnings first, then the five most frequent, then a count, as the rendered log did", {

    caught <- run_unit({
      warn_in_unit("substitution", "Kept the grid's choice.")
      warn_in_unit("substitution", "Kept the grid's choice.")
      warn_in_unit("substitution", "Kept the grid's choice.")
    }, "configuration", "cfg_1")$records

    records <- dplyr::bind_rows(
      text_records(c(rep("often", 5), rep("second", 4), rep("third", 3), "a", "b", "c", "d")),
      text_records("a package line", pinned = TRUE),
      unit_warning_records(caught)
    )

    expected <- c("a package line", "Kept the grid's choice.", "often", "second", "third", "a", "b",
                  "2 more distinct warnings not shown.")

    expect_identical(render_notes(warning_notes(records, "cfg_001", "SOC")), expected)
    expect_identical(render_warning_log(records), expected)

    ## An error is not a line, and no lines is NULL
    error_only <- failed_slice("cfg_001", "SOC", "Grid search failed: boom", slot = "evaluation")$notes
    expect_null(render_notes(error_only))

  })

})

describe("the tables' readers", {

  local_per_fold(hand_per_fold())

  tables <- bind_slices(list(
    hand_result_slice("cfg_001"),
    failed_slice("cfg_002", "SOC", "Grid search failed: boom in cfg_002", class = "simpleError", slot = "evaluation")
  ), "evaluation")

  it("read each configuration's value of a metric in a set, NA for one with no row", {

    cv   <- metric_values(tables, "cv", "rmse")
    test <- metric_values(tables, "test", "rmse")

    expect_named(cv, c("cfg_001", "cfg_002"))
    expect_identical(unname(test), c(1.5, NA))
    expect_identical(unname(cv[2]), NA_real_)
    expect_identical(unname(cv[1]), tables$metrics$.estimate[tables$metrics$set == "cv" &
                                                                tables$metrics$.metric == "rmse"])

    expect_identical(ranking_frame(tables, "rmse"),
                     tibble::tibble(config_id = c("cfg_001", "cfg_002"), status = c("success", "failed"),
                                    value = unname(cv)))

  })

  it("read the chosen hyperparameters, the errors and a slice's failure", {

    expect_identical(params_point(tables$params, "cfg_001"), tibble::tibble(mtry = 3, min_n = 7))
    expect_null(params_point(tables$params, "cfg_002"))

    expect_identical(config_errors(tables),
                     tibble::tibble(config_id = "cfg_002", error_message = "Grid search failed: boom in cfg_002"))
    expect_identical(distinct_config_errors(config_errors(tables)),
                     c(x = "Grid search failed: boom in cfg_002 (cfg_002)"))

    expect_null(slice_failure(hand_result_slice("cfg_001")))
    expect_identical(slice_failure(failed_slice("cfg_002", "SOC", "Grid search failed: boom", class = "simpleError", slot = "evaluation")),
                     list(config_id = "cfg_002", class = "simpleError", message = "Grid search failed: boom"))

  })

})

describe("table_findings()", {

  local_per_fold(hand_per_fold())

  valid <- function() {
    c(bind_slices(list(
      hand_result_slice("cfg_001"),
      failed_slice("cfg_002", "SOC", "Grid search failed: boom", class = "simpleError", slot = "evaluation")
    ), "evaluation"), list(
      metric      = "rmse",
      screened    = TRUE,
      scoring     = list(schema = SCORING_SCHEMA,
                         settings = list(metric = "rmse", seed_rule = SEED_RULE),
                         data = list(data_hash = "abc", data_n_rows = 40L, data_fields = list(),
                                     test_n_rows = 10L, test_fields = list()))
    ))
  }

  findings_of <- function(ev) table_findings(ev, c("cfg_001", "cfg_002"), "SOC", slot = "evaluation")
  finds <- function(ev, text) any(grepl(text, findings_of(ev), fixed = TRUE))

  it("passes a valid set, and an evaluation nothing was scored in with no scoring record", {

    expect_identical(findings_of(valid()), character(0))

    cold <- c(bind_slices(list(unevaluated_slice("cfg_001", "SOC"), unevaluated_slice("cfg_002", "SOC")), "evaluation"),
              list(metric = "rmse", screened = FALSE, scoring = NULL))
    expect_identical(findings_of(cold), character(0))

  })

  it("names a table without its columns, and a duplicated reading", {

    ev <- valid()
    ev$candidates$group <- NULL
    expect_true(finds(ev, "candidates must have exactly the columns"))

    ev <- valid()
    ev$metrics <- dplyr::bind_rows(ev$metrics, ev$metrics[1, ])
    expect_true(finds(ev, "metrics holds a reading more than once"))

  })

  it("names a scored configuration without its twelve readings, and readings of one not scored", {

    ev <- valid()
    ev$metrics <- ev$metrics[-1, ]
    expect_true(finds(ev, "metrics must hold 18 pooled rows for each scored configuration"))

    ev <- valid()
    ev$metrics <- ev$metrics[ev$metrics$set != "train" | ev$metrics$.metric != "mae", ]
    expect_true(finds(ev, "metrics must hold 18 pooled rows for each scored configuration, a cross-validated, a test and a training value of each metric"))

    ev <- valid()
    extra <- ev$metrics[1, ]
    extra$config_id <- "cfg_002"
    ev$metrics <- dplyr::bind_rows(ev$metrics, extra)
    expect_true(finds(ev, "metrics holds rows of \"cfg_002\", which was not scored"))

  })

  it("names a standard error on a test or training row", {

    ev <- valid()
    ev$metrics$std_err[ev$metrics$set == "test"][1] <- 0.1
    expect_true(finds(ev, "standard error on a test-set or training-set row"))

    ev <- valid()
    ev$metrics$std_err[ev$metrics$set == "train"][1] <- 0.1
    expect_true(finds(ev, "standard error on a test-set or training-set row"))

  })

  it("names a count on a cross-validated row, a negative count, and counts that differ within one reading", {

    ev <- valid()
    ev$metrics$n_bounded[ev$metrics$set == "cv"] <- 0L
    expect_true(finds(ev, "metrics holds a count n_bounded on a cross-validated row"))

    ev <- valid()
    ev$metrics$n_bounded[ev$metrics$set == "test"] <- -1L
    expect_true(finds(ev, "metrics holds a negative count n_bounded"))

    ev <- valid()
    ev$metrics$n_bounded[ev$metrics$set == "train"] <- c(1L, rep(0L, 5L))
    expect_true(finds(ev, "metrics holds counts n_bounded that differ within one reading"))

    ## One count on a reading's six rows passes
    ev <- valid()
    ev$metrics$n_bounded[ev$metrics$set == "train"] <- 2L
    expect_identical(findings_of(ev), character(0))

  })

  it("names a test or training row without a count when the bound was applied, and one with a count when it was not", {

    applied <- "metrics must count on every test-set and training-set row the predictions the response bound changed (n_bounded), since the bound was applied"
    off     <- "metrics holds a count n_bounded, though the response bound was not applied"

    ## The bound applied: the slot's control has it on, or does not say
    ev <- valid()
    ev$metrics$n_bounded[ev$metrics$set == "test"] <- NA_integer_
    expect_true(finds(ev, applied))

    ev$control <- control_horizons(response_bound = TRUE)
    expect_true(finds(ev, applied))

    ## Turned off: a count on any test or training row is refused, and NA
    ## on every one passes
    ev <- valid()
    ev$control <- control_horizons(response_bound = FALSE)
    expect_true(finds(ev, off))

    ev$metrics$n_bounded[ev$metrics$set %in% c("test", "train")] <- NA_integer_
    expect_identical(findings_of(ev), character(0))

  })

  it("names a failed configuration with two errors", {

    ev <- valid()
    ev$notes <- dplyr::bind_rows(ev$notes, ev$notes[ev$notes$type == "error", ])
    expect_true(finds(ev, "notes must hold exactly one error for each failed configuration"))

  })

  it("names a scored configuration without exactly one chosen candidate", {

    ev <- valid()
    ev$candidates$chosen <- FALSE
    ev$params$chosen     <- FALSE
    expect_true(finds(ev, "must each have exactly one chosen candidate"))

    ev <- valid()
    ev$params$chosen[ev$params$candidate == 1L] <- TRUE
    ev$candidates$chosen[ev$candidates$candidate == 1L] <- TRUE
    expect_true(finds(ev, "must each have exactly one chosen candidate"))

  })

  it("names a configuration whose params and candidates choose different candidates", {

    ev <- valid()
    ev$params$chosen <- ev$params$candidate == 1L
    expect_true(finds(ev, "params and candidates choose different candidates for \"cfg_001\""))
    expect_false(finds(ev, "must each have exactly one chosen candidate"))

  })

  it("names a configuration results does not hold, and a set or a note type outside its values", {

    ev <- valid()
    stray <- ev$notes[ev$notes$type == "error", ]
    stray$config_id <- "cfg_999"
    stray$type      <- "warning"
    ev$notes <- dplyr::bind_rows(ev$notes, stray)
    expect_true(finds(ev, "notes holds a configuration results does not"))

    ev <- valid()
    ev$metrics$set[ev$metrics$set == "test"][1] <- "fit"
    expect_true(finds(ev, "set holds \"fit\"; it takes \"cv\", \"test\", or \"train\""))

    ev <- valid()
    info <- ev$notes[ev$notes$type == "error", ]
    info$type <- "info"
    ev$notes <- dplyr::bind_rows(ev$notes, info)
    expect_true(finds(ev, "type holds \"info\"; it takes"))

  })

  it("names a duplicated parameter or candidate reading, and one of a configuration that was not scored", {

    ev <- valid()
    ev$params <- dplyr::bind_rows(ev$params, ev$params[1, ])
    expect_true(finds(ev, "params holds a candidate's parameter more than once"))

    ev <- valid()
    ev$candidates <- dplyr::bind_rows(ev$candidates, ev$candidates[1, ])
    expect_true(finds(ev, "candidates holds a candidate's reading more than once"))

    ## cfg_002 failed
    ev <- valid()
    extra <- ev$params[!ev$params$chosen, ][1, ]
    extra$config_id <- "cfg_002"
    ev$params <- dplyr::bind_rows(ev$params, extra)
    expect_true(finds(ev, "params holds the parameters of a configuration that was not scored"))

    ev <- valid()
    extra <- ev$candidates[!ev$candidates$chosen, ][1, ]
    extra$config_id <- "cfg_002"
    ev$candidates <- dplyr::bind_rows(ev$candidates, extra)
    expect_true(finds(ev, "candidates holds the candidates of a configuration that was not scored"))

  })

  it("names a negative iteration or fold count, a parameter of a candidate candidates lacks, and a count below 1", {

    ev <- valid()
    ev$candidates$iter[1] <- -1L
    expect_true(finds(ev, "candidates holds a negative iter or n"))

    ev <- valid()
    ev$candidates$n[1] <- -1L
    expect_true(finds(ev, "candidates holds a negative iter or n"))

    ev <- valid()
    ev$params$candidate[!ev$params$chosen][1] <- 99L
    expect_true(finds(ev, "params holds a candidate candidates does not"))

    ev <- valid()
    ev$notes$n[1] <- 0L
    expect_true(finds(ev, "notes holds a count n below 1"))

  })

  it("names a search table without exactly one row for each configuration", {

    ev <- valid()
    ev$search <- dplyr::bind_rows(ev$search, ev$search[1, ])
    expect_true(finds(ev, "search must have exactly one row for each configuration"))

    ev <- valid()
    ev$search <- ev$search[-1, ]
    expect_true(finds(ev, "search must have exactly one row for each configuration"))

  })

  it("names cross-validated rows that are not the chosen candidate's readings over every fold", {

    rule <- "metrics' cross-validated rows must be the chosen candidate's readings over every fold; those of \"cfg_001\" are not"
    cv   <- function(ev, metric) which(ev$metrics$set == "cv" & ev$metrics$.metric == metric)

    ev <- valid()
    ev$metrics$.estimate[cv(ev, "rmse")] <- ev$metrics$.estimate[cv(ev, "rmse")] + 1e-9
    expect_true(finds(ev, rule))

    ev <- valid()
    ev$metrics$std_err[cv(ev, "rpd")] <- 0.5
    expect_true(finds(ev, rule))

    ## NA where the chosen candidate has a finite reading over every fold
    ev <- valid()
    ev$metrics[cv(ev, "ccc"), c(".estimate", "std_err")] <- NA_real_
    expect_true(finds(ev, rule))

    ## NA where it is short of a fold is the rule
    ev <- valid()
    ev$metrics[cv(ev, "ccc"), c(".estimate", "std_err")] <- NA_real_
    ev$candidates$n[ev$candidates$chosen & ev$candidates$.metric == "ccc"] <- 2L
    expect_identical(findings_of(ev), character(0))

  })

  it("names an outcome that is not the outcome column's name", {

    ev <- valid()
    ev$search$outcome[1] <- "N"
    expect_true(finds(ev, "outcome in search must be the outcome column's name"))

  })

  it("names a scoring record without its data, and one whose metric is not the evaluation's", {

    ev <- valid()
    ev$scoring$data <- NULL
    expect_true(finds(ev, "scoring must record the scoring schema"))

    ## The test rows' record is part of the data
    ev <- valid()
    ev$scoring$data$test_fields <- NULL
    expect_true(finds(ev, "scoring must record the scoring schema"))

    ev <- valid()
    ev$scoring$settings$metric <- "rpd"
    expect_true(finds(ev, "scoring$settings$metric must be the metric the evaluation records"))

  })

})

describe("table_findings() on the members' tables", {

  local_per_fold(hand_per_fold())

  grid <- c("cfg_001", "cfg_002", "cfg_003", "cfg_004")

  valid <- function() {
    bind_slices(list(
      hand_member_slice("cfg_001"),
      hand_member_slice("cfg_002", searched = FALSE),
      failed_slice("cfg_003", "SOC", "Final fit failed: boom", class = "simpleError", slot = "models")
    ), "models")
  }

  findings_of <- function(models) table_findings(models, grid, "SOC", slot = "models")
  finds <- function(models, text) any(grepl(text, findings_of(models), fixed = TRUE))

  it("passes members that are some of the grid, one searched, one that kept its point and one failed", {

    expect_identical(findings_of(valid()), character(0))

    ## A member's cross-validated rows are its out-of-fold pass's, which its
    ## search's reading of the chosen candidate need not equal
    models <- valid()
    models$metrics$.estimate[models$metrics$set == "cv" & models$metrics$config_id == "cfg_001"] <- 99
    expect_identical(findings_of(models), character(0))

  })

  it("names a status outside the members' and a member not in the grid", {

    models <- valid()
    models$results$status[1] <- "search_skipped"
    expect_true(finds(models, "status holds \"search_skipped\"; it takes \"success\" or \"failed\""))

    expect_true(any(grepl("results has a row for a configuration not in config$configs: cfg_001",
                          table_findings(valid(), c("cfg_002", "cfg_003"), "SOC", slot = "models"), fixed = TRUE)))

  })

  it("names a searched member without its chosen candidate", {

    models <- valid()
    models$candidates$chosen[models$candidates$config_id == "cfg_001"] <- FALSE
    expect_true(finds(models, "\"cfg_001\" must each have exactly one chosen candidate"))

  })

  it("names a member that searched nothing with candidates, or with params that are not its kept point", {

    rule <- "\"cfg_002\" searched no candidates"

    models <- valid()
    stray  <- models$candidates[models$candidates$config_id == "cfg_001", ]
    stray$config_id <- "cfg_002"
    models$candidates <- dplyr::bind_rows(models$candidates, stray)
    expect_true(finds(models, rule))

    models <- valid()
    models$params$candidate[models$params$config_id == "cfg_002"] <- 1L
    expect_true(finds(models, rule))

    models <- valid()
    models$params <- models$params[models$params$config_id != "cfg_002", ]
    expect_true(finds(models, rule))

  })

  it("names an empty members table, and no scoring record is asked of it", {

    expect_true(finds(bind_slices(list(), "models"), "records every member"))
    expect_false(any(grepl("scoring", findings_of(valid()))))

  })

  it("holds the evaluation's results to the whole grid, as before", {

    expect_true(any(grepl("results has no row for a configuration of config$configs: cfg_002",
                          table_findings(c(bind_slices(list(hand_result_slice("cfg_001")), "evaluation"),
                                           list(metric = "rmse", screened = FALSE, scoring = NULL)),
                                         c("cfg_001", "cfg_002"), "SOC", slot = "evaluation"),
                          fixed = TRUE)))

  })

})

describe("retype_params()", {

  it("makes the parameters dials types as integers integers, and leaves the doubles", {

    param_set <- dials::parameters(list(dials::mtry(c(1L, 10L)), dials::learn_rate()))
    best      <- tibble::tibble(mtry = 3, learn_rate = 0.0123)

    got <- retype_params(best, param_set)

    expect_identical(got, tibble::tibble(mtry = 3L, learn_rate = 0.0123))

  })

})
