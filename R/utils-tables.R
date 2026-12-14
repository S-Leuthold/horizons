## ---------------------------------------------------------------------------
## The results tables: evaluate()'s results as six tables keyed by config_id
## ---------------------------------------------------------------------------
## Each configuration's unit returns its slice of each table, a named list of
## the six with that configuration's rows (a "slice"). evaluate() binds the
## slices into the tables it stores on the evaluation slot, and a stop
## carries the tables of the configurations finished so far. Every slice and
## every bound table is made by binding onto empty_tables(), the one
## definition of the columns and their types, so a column cannot be missing
## or mistyped in one writer. Every table holds `outcome`, the outcome
## column's name, after `config_id`; `metrics` and `candidates` hold `group`,
## NA for a reading pooled over every row, which is every row today.

## ---------------------------------------------------------------------------
## The tables' shape
## ---------------------------------------------------------------------------

#' The results tables, with no rows
#'
#' @description
#' * `results`: one row per configuration: `config_id`, `outcome`, `status`
#'   (one of `EVAL_STATUSES`) and `runtime_secs`.
#' * `metrics`: twelve rows per scored configuration (status `"success"` or
#'   `"search_skipped"`), a cross-validated and a test-set row per metric of
#'   `METRICS`, and none for any other: `set` (one of `METRIC_SETS`),
#'   `group`, `.metric`, `.estimate`, and `std_err`, the cross-validated
#'   mean's standard error (`NA` on a test row). A value that is not defined
#'   is a row with `.estimate` `NA`.
#' * `params`: every candidate's tuned hyperparameters, one row per candidate
#'   and parameter of a scored configuration: `candidate`, `parameter`,
#'   `value` (a double, whatever the parameter's type) and `chosen` (`TRUE`
#'   on the candidate the search chose).
#' * `search`: one row per configuration: `below_prune_threshold` (the prune
#'   gate's reading, `NA` when it did not run), `bayes_iter` and `bayes_stop`
#'   (the iterations the Bayesian search began, and why it ended, one of
#'   `BAYES_STOPS`; both `NA` when no search ran).
#' * `notes`: one row per error, distinct warning and explanatory line of a
#'   configuration: `type` (one of `NOTE_TYPES`), `class` (the root class of
#'   the error or warning, `NA` when it is not known), `note`, `n` (how often
#'   it arrived) and `trace` (a list: the error's backtrace as text under
#'   `keep_traces`, else `NULL`).
#' * `candidates`: every candidate the search scored, six rows each:
#'   `candidate` (counted within the configuration: the grid's candidates in
#'   the grid's order, then the Bayesian iterations in order), `iter` (its
#'   Bayesian iteration, 0 for the grid), `group`, `.metric`, `mean` and
#'   `std_err` over the folds it has a value on, `n` (those folds), and
#'   `chosen`.
#'
#' @return Named list of the six tables (`EVALUATION_TABLES`), each a tibble
#'   with its columns and no rows.
#' @keywords internal
#' @noRd
empty_tables <- function() {

  key <- list(config_id = character(0), outcome = character(0))

  list(
    results    = tibble::as_tibble(c(key, list(status = character(0), runtime_secs = double(0)))),
    metrics    = tibble::as_tibble(c(key, list(set = character(0), group = character(0), .metric = character(0),
                                               .estimate = double(0), std_err = double(0)))),
    params     = tibble::as_tibble(c(key, list(candidate = integer(0), parameter = character(0),
                                               value = double(0), chosen = logical(0)))),
    search     = tibble::as_tibble(c(key, list(below_prune_threshold = logical(0), bayes_iter = integer(0),
                                               bayes_stop = character(0)))),
    notes      = tibble::as_tibble(c(key, list(type = character(0), class = character(0), note = character(0),
                                               n = integer(0), trace = list()))),
    candidates = tibble::as_tibble(c(key, list(candidate = integer(0), iter = integer(0), group = character(0),
                                               .metric = character(0), mean = double(0), std_err = double(0),
                                               n = integer(0), chosen = logical(0))))
  )

}

#' Bind slices into the results tables
#'
#' @description
#' Each table is the slices' rows bound onto [empty_tables()]'s, in the
#' order of `slices`, so every table is present, with its columns and
#' types, whether or not any configuration finished. A slice's attributes
#' (its unit's records) are not kept.
#'
#' @param slices List of slices, each a named list of the six tables.
#' @return Named list of the six tables.
#' @keywords internal
#' @noRd
bind_slices <- function(slices) {

  empty <- empty_tables()

  stats::setNames(lapply(EVALUATION_TABLES, function(name) {
    dplyr::bind_rows(c(list(empty[[name]]), lapply(slices, `[[`, name)))
  }), EVALUATION_TABLES)

}

## ---------------------------------------------------------------------------
## A configuration's slice
## ---------------------------------------------------------------------------

#' The slice of a configuration that was scored
#'
#' @param config_id,outcome Character(1). The configuration's id and the
#'   outcome column's name.
#' @param status Character(1). `"success"` or `"search_skipped"`.
#' @param cv Tibble from [chosen_cv_rows()]: `.metric`, `.estimate` and
#'   `std_err` at the chosen hyperparameters.
#' @param test Tibble with `.metric` and `.estimate`: the test set's scores
#'   ([compute_original_scale_metrics()]).
#' @param candidates List with `candidates` and `params`, from
#'   [candidate_tables()].
#' @param search List with `below_prune_threshold`, `bayes_iter` and
#'   `bayes_stop`.
#' @param notes The configuration's `notes` rows ([warning_notes()]), or
#'   `NULL`.
#' @param runtime_secs Numeric(1).
#' @return Named list of the six tables: one `results` and one `search` row,
#'   the twelve `metrics` rows (cross-validated, then test, each in
#'   `METRICS`' order; a metric with no value is a row with `.estimate`
#'   `NA`), and the candidates' rows.
#' @keywords internal
#' @noRd
new_slice <- function(config_id, outcome, status, cv, test, candidates, search, notes = NULL,
                      runtime_secs = NA_real_) {

  slice   <- empty_tables()
  metrics <- names(METRICS)
  cv      <- cv[match(metrics, cv$.metric), , drop = FALSE]
  test    <- test[match(metrics, test$.metric), , drop = FALSE]

  slice$results <- dplyr::bind_rows(slice$results, tibble::tibble(
    config_id = config_id, outcome = outcome, status = status, runtime_secs = as.double(runtime_secs)
  ))

  slice$metrics <- dplyr::bind_rows(slice$metrics, tibble::tibble(
    config_id = config_id,
    outcome   = outcome,
    set       = rep(METRIC_SETS, each = length(metrics)),
    group     = NA_character_,
    .metric   = rep(metrics, length(METRIC_SETS)),
    .estimate = as.double(c(cv$.estimate, test$.estimate)),
    ### A test-set value is one reading, with no standard error
    std_err   = as.double(c(cv$std_err, rep(NA_real_, length(metrics))))
  ))

  slice$params     <- dplyr::bind_rows(slice$params, candidates$params)
  slice$candidates <- dplyr::bind_rows(slice$candidates, candidates$candidates)
  slice$search     <- dplyr::bind_rows(slice$search, search_row(config_id, outcome, search))
  slice$notes      <- dplyr::bind_rows(slice$notes, notes)

  slice

}

#' The slice of a configuration that failed
#'
#' @description
#' One `results` row, one `search` row and one `error` note, then the
#' configuration's warnings; no metrics, parameters or candidates, since a
#' reading that was not taken is not a row. The search's record is kept
#' when the configuration failed after its search ran.
#'
#' @param config_id,outcome Character(1).
#' @param message Character(1). The failed step and the cause
#'   ([unit_failure_message()]).
#' @param class Character(1). The failure's root class, `NA` when unknown.
#' @param trace The backtrace as text, or `NULL`.
#' @param bayes_iter,bayes_stop The Bayesian search's record, `NA` when no
#'   search ran.
#' @param notes The configuration's warning rows ([warning_notes()]), or
#'   `NULL`.
#' @param runtime_secs Numeric(1).
#' @return Named list of the six tables.
#' @keywords internal
#' @noRd
failed_slice <- function(config_id, outcome, message, class = NA_character_, trace = NULL,
                         bayes_iter = NA_integer_, bayes_stop = NA_character_, notes = NULL,
                         runtime_secs = NA_real_) {

  slice <- empty_tables()

  slice$results <- dplyr::bind_rows(slice$results, tibble::tibble(
    config_id = config_id, outcome = outcome, status = "failed", runtime_secs = as.double(runtime_secs)
  ))
  slice$search  <- dplyr::bind_rows(slice$search, search_row(config_id, outcome, list(
    below_prune_threshold = NA, bayes_iter = bayes_iter, bayes_stop = bayes_stop
  )))
  slice$notes   <- dplyr::bind_rows(
    slice$notes,
    tibble::tibble(config_id = config_id, outcome = outcome, type = "error", class = as.character(class),
                   note = as.character(message), n = 1L, trace = list(trace)),
    notes
  )

  slice

}

#' The slice of a configuration `fit()`'s cold start did not evaluate
#'
#' @param config_id,outcome Character(1).
#' @return Named list of the six tables: one `results` row with status
#'   `"not_evaluated"`, one `search` row of `NA`s, the rest empty.
#' @keywords internal
#' @noRd
unevaluated_slice <- function(config_id, outcome) {

  slice <- empty_tables()

  slice$results <- dplyr::bind_rows(slice$results, tibble::tibble(
    config_id = config_id, outcome = outcome, status = "not_evaluated", runtime_secs = NA_real_
  ))
  slice$search  <- dplyr::bind_rows(slice$search, search_row(config_id, outcome, list(
    below_prune_threshold = NA, bayes_iter = NA_integer_, bayes_stop = NA_character_
  )))

  slice

}

#' A configuration's `search` row
#'
#' @param config_id,outcome Character(1).
#' @param search List with `below_prune_threshold`, `bayes_iter` and
#'   `bayes_stop`.
#' @return One-row tibble.
#' @keywords internal
#' @noRd
search_row <- function(config_id, outcome, search) {

  tibble::tibble(config_id             = config_id,
                 outcome               = outcome,
                 below_prune_threshold = as.logical(search$below_prune_threshold),
                 bayes_iter            = as.integer(search$bayes_iter),
                 bayes_stop            = as.character(search$bayes_stop))

}

#' A configuration's warnings and the package's lines, as `notes` rows
#'
#' @description
#' One row per line of [summarise_warning_records()]: its type, its class,
#' the line as the tree shows it, and how often it arrived, in order of
#' first arrival. A note's class is `NA`, whether the package wrote it as
#' text or raised it inside the unit ([note_in_unit()]): a note is the
#' package's own line, not a condition another package raised.
#'
#' @param records Records shaped like [new_warning_log()]'s.
#' @param config_id,outcome Character(1).
#' @return Tibble shaped like [empty_tables()]'s `notes`.
#' @keywords internal
#' @noRd
warning_notes <- function(records, config_id, outcome) {

  lines   <- summarise_warning_records(records)
  n_lines <- nrow(lines)

  tibble::tibble(config_id = rep(config_id, n_lines), outcome = rep(outcome, n_lines), type = lines$type,
                 class = replace(lines$class, lines$type == "note", NA_character_), note = lines$line,
                 n = lines$n, trace = rep(list(NULL), n_lines))

}

#' The lines a configuration's warnings and notes show in the tree
#'
#' @description
#' The package's own lines and horizons' warnings first, in order of
#' arrival, then the `max_shown` other warnings that arrived most often,
#' then one line counting the rest. A message carrying a value that differs
#' per fold or per grid point would otherwise fill the tree. The cap is for
#' the tree only: `notes` holds every line.
#'
#' @param notes `notes` rows; an `error` row is not a line here.
#' @param max_shown Integer. Distinct warnings to show besides those always
#'   shown.
#' @return Character, or `NULL` when there are no lines.
#' @keywords internal
#' @noRd
render_notes <- function(notes, max_shown = 5L) {

  lines <- notes[notes$type %in% c("warning", "note"), , drop = FALSE]

  if (nrow(lines) == 0) return(NULL)

  always  <- lines$type == "note" | startsWith(lines$class, "horizons_warning_") %in% TRUE
  notices <- lines$note[always]
  rest    <- lines[!always, , drop = FALSE]
  rest    <- rest$note[order(-rest$n, seq_len(nrow(rest)))]
  n_more  <- length(rest) - max_shown

  c(
    notices,
    utils::head(rest, max_shown),
    if (n_more > 0) {

      paste0(n_more, " more distinct warning", if (n_more > 1) "s", " not shown.")

    }
  )

}

## ---------------------------------------------------------------------------
## Every candidate a configuration's search scored
## ---------------------------------------------------------------------------

#' The `candidates` and `params` rows of a tune result
#'
#' @description
#' Each candidate tune scored, read from its per-fold metrics, as
#' [config_metrics()] reads them: its own mean, standard error and folds for
#' each metric, kept when it was scored on fewer folds than were drawn
#' (#101 leaves it out of the choice, not out of the record), with its tuned
#' parameters as doubles. A candidate that failed on every fold has no
#' metrics in tune's result, so no row. Candidates are counted within the
#' configuration: the grid's in the order tune reports them, which is the
#' grid's, then the Bayesian iterations in order, one candidate each. The
#' candidate whose `.config` the chosen hyperparameters carry is `chosen`.
#'
#' @param tune_results The tune result the hyperparameters were chosen from
#'   (grid or Bayesian).
#' @param best_params One-row tibble of the chosen hyperparameters, with
#'   `.config`.
#' @param config_id,outcome Character(1).
#' @return List with `candidates` and `params`, shaped like
#'   [empty_tables()]'s.
#' @keywords internal
#' @noRd
candidate_tables <- function(tune_results, best_params, config_id, outcome) {

  per_fold <- tune::collect_metrics(tune_results, summarize = FALSE)

  ## The tuned parameters are the per-fold table's other columns
  not_params <- c(".metric", ".estimator", ".estimate", ".config", ".iter")
  params     <- setdiff(names(per_fold), c(grep("^id", names(per_fold), value = TRUE), not_params))

  ## One row per candidate, in the order tune reports them within each
  ## iteration, the grid being iteration 0
  first <- !duplicated(per_fold$.config)
  key   <- per_fold[first, c(".config", params), drop = FALSE]
  iter  <- if (".iter" %in% names(per_fold)) as.integer(per_fold$.iter[first]) else rep(0L, nrow(key))
  ord   <- order(iter, seq_len(nrow(key)))
  key   <- key[ord, , drop = FALSE]
  iter  <- iter[ord]

  candidate <- seq_len(nrow(key))
  chosen    <- key$.config %in% best_params$.config[[1]]

  ## Each candidate's metrics over its own folds, in METRICS' order
  summary <- summarise_folds(per_fold, c(".config", ".metric"))
  summary <- summary[summary$.metric %in% names(METRICS), , drop = FALSE]
  at      <- match(summary$.config, key$.config)
  summary <- summary[order(at, match(summary$.metric, names(METRICS))), , drop = FALSE]
  at      <- match(summary$.config, key$.config)

  candidates <- tibble::tibble(
    config_id = rep(config_id, nrow(summary)),
    outcome   = rep(outcome, nrow(summary)),
    candidate = candidate[at],
    iter      = iter[at],
    group     = NA_character_,
    .metric   = summary$.metric,
    mean      = summary$mean,
    std_err   = summary$std_err,
    n         = summary$n,
    chosen    = chosen[at]
  )

  ## Each candidate's parameters, candidate by candidate
  long <- expand.grid(parameter = params, k = candidate, stringsAsFactors = FALSE)

  param_rows <- tibble::tibble(
    config_id = rep(config_id, nrow(long)),
    outcome   = rep(outcome, nrow(long)),
    candidate = candidate[long$k],
    parameter = long$parameter,
    value     = vapply(seq_len(nrow(long)), function(r) as.double(key[[long$parameter[r]]][long$k[r]]),
                       numeric(1)),
    chosen    = chosen[long$k]
  )

  list(candidates = candidates, params = param_rows)

}

#' The cross-validated rows of a configuration's `metrics`
#'
#' @description
#' Its chosen candidate's reading of each metric of `METRICS`, read from its
#' `candidates` rows: the values `evaluate()` and `fit()` rank on. A mean
#' over fewer folds than `n_folds` (a `ccc` undefined on a fold whose
#' predictions were constant, say), or one that is not finite, is `NA`, and
#' so is its standard error ([over_every_fold()]), so every value ranked
#' covers every fold. The unit writes `metrics`' cross-validated rows with
#' it, and [table_findings()] checks them with it.
#'
#' @param candidates `candidates` rows of one configuration
#'   ([candidate_tables()]); only the chosen candidate's are read.
#' @param n_folds Integer(1). The folds drawn.
#' @return Tibble with one row per metric of `METRICS`, in its order:
#'   `.metric`, `.estimate` and `std_err`.
#' @keywords internal
#' @noRd
chosen_cv_rows <- function(candidates, n_folds) {

  metrics <- names(METRICS)
  chosen  <- over_every_fold(candidates[candidates$chosen %in% TRUE, , drop = FALSE], n_folds)
  at      <- match(metrics, chosen$.metric)
  keep    <- !is.na(at) & is.finite(chosen$mean[at])

  out <- tibble::tibble(.metric = metrics, .estimate = NA_real_, std_err = NA_real_)

  out$.estimate[keep] <- chosen$mean[at[keep]]
  out$std_err[keep]   <- chosen$std_err[at[keep]]

  out

}

#' Hyperparameters re-typed from their dials parameters
#'
#' @description
#' `params` stores every value as a double; a parameter dials types as an
#' integer (`mtry`, `committees`) is made an integer again before a
#' workflow is finalized with it, so the model is fitted with the value it
#' was scored with.
#'
#' @param best_params One-row tibble of hyperparameters, each a double.
#' @param param_set A dials parameter set holding them.
#' @return `best_params`, with each parameter dials types as an integer an
#'   integer.
#' @keywords internal
#' @noRd
retype_params <- function(best_params, param_set) {

  for (p in intersect(names(best_params), param_set$id)) {

    object <- param_set$object[[match(p, param_set$id)]]

    if (identical(object$type, "integer")) best_params[[p]] <- as.integer(best_params[[p]])

  }

  best_params

}

## ---------------------------------------------------------------------------
## Reading the tables
## ---------------------------------------------------------------------------

#' One metric's values for each configuration
#'
#' @param tables The results tables, or a slice.
#' @param set Character(1). One of `METRIC_SETS`.
#' @param metric Character(1). One of `names(METRICS)`.
#' @return Numeric, named by `tables$results$config_id`, in its order; `NA`
#'   for a configuration with no such row, and for one whose value is not
#'   defined. Only the pooled rows (`group` `NA`) are read.
#' @keywords internal
#' @noRd
metric_values <- function(tables, set, metric) {

  rows <- tables$metrics[tables$metrics$set %in% set & tables$metrics$.metric %in% metric &
                           is.na(tables$metrics$group), , drop = FALSE]
  ids  <- tables$results$config_id

  stats::setNames(rows$.estimate[match(ids, rows$config_id)], ids)

}

#' The configurations as the ranking reads them
#'
#' @param tables The results tables.
#' @param metric Character(1). The metric they are ranked by.
#' @return Tibble with one row per configuration: `config_id`, `status` and
#'   `value`, its cross-validated value of `metric` (`NA` when it has none).
#' @keywords internal
#' @noRd
ranking_frame <- function(tables, metric) {

  tibble::tibble(config_id = tables$results$config_id,
                 status    = tables$results$status,
                 value     = unname(metric_values(tables, "cv", metric)))

}

#' The hyperparameters a configuration's search chose
#'
#' @description
#' The one reader of the chosen point: its rows of `params` marked
#' `chosen`, as a one-row tibble.
#'
#' @param params The `params` table.
#' @param config_id Character(1).
#' @return One-row tibble with a double column per tuned parameter, in
#'   stored order, or `NULL` when the configuration has none (one that was
#'   not scored).
#' @keywords internal
#' @noRd
params_point <- function(params, config_id) {

  rows <- params[params$config_id %in% config_id & params$chosen %in% TRUE, , drop = FALSE]

  if (nrow(rows) == 0) return(NULL)

  tibble::as_tibble(stats::setNames(as.list(rows$value), rows$parameter))

}

#' The configurations' errors, for the messages that list them
#'
#' @param tables The results tables.
#' @return Tibble with `config_id` and `error_message`, one row per `error`
#'   note, as [distinct_config_errors()] reads them.
#' @keywords internal
#' @noRd
config_errors <- function(tables) {

  errors <- tables$notes[tables$notes$type %in% "error", , drop = FALSE]

  tibble::tibble(config_id = errors$config_id, error_message = errors$note)

}

#' What the circuit breaker reads of a configuration that failed
#'
#' @param slice A configuration's slice.
#' @return `NULL` when it did not fail; otherwise a list with its
#'   `config_id`, the failure's root `class` and its `message`, as
#'   [breaker_feed()] takes it.
#' @keywords internal
#' @noRd
slice_failure <- function(slice) {

  if (!identical(slice$results$status, "failed")) return(NULL)

  error <- slice$notes[slice$notes$type %in% "error", , drop = FALSE]

  list(config_id = slice$results$config_id, class = error$class[1], message = error$note[1])

}

## ---------------------------------------------------------------------------
## The tables' checks
## ---------------------------------------------------------------------------

#' The findings on an evaluation's results tables and its scoring record
#'
#' @description
#' What [validate_horizons_eval()] checks of the tables:
#'
#' * each of `EVALUATION_TABLES` is a data frame with exactly its columns
#'   ([empty_tables()]), of their types;
#' * `results` has a row for each configuration of the grid and no other,
#'   each once, its `status` one of `EVAL_STATUSES`; every other table's
#'   `config_id` is among them, and `outcome` is the outcome column's name
#'   in every table;
#' * `metrics` is unique on `config_id`, `outcome`, `set`, `group` and
#'   `.metric`, its `set` one of `METRIC_SETS` and `.metric` one of
#'   `names(METRICS)`; among the pooled rows (`group` `NA`) each scored
#'   configuration has each set and metric once, twelve rows, and no other
#'   configuration has any; a test row has no standard error;
#' * `params` is unique on `config_id`, `outcome`, `candidate` and
#'   `parameter`, and holds scored configurations' candidates only;
#' * `search` has one row per configuration, its `bayes_stop` one of
#'   `BAYES_STOPS` or `NA`;
#' * `notes`' `type` is one of `NOTE_TYPES`, each failed configuration has
#'   exactly one `error` row and no other configuration has any, `n` is at
#'   least 1, and `trace` is a list;
#' * `candidates` is unique on `config_id`, `outcome`, `candidate`, `group`
#'   and `.metric`, holds scored configurations only, its `iter` and `n` not
#'   negative;
#' * each scored configuration has exactly one chosen candidate, the same
#'   one in `params` and `candidates`, and its cross-validated `metrics`
#'   rows are that candidate's readings over every fold ([chosen_cv_rows()]);
#' * `scoring`, when the evaluation was screened, is a list of a whole
#'   `schema`, a named `settings` list whose `metric` is the slot's (when the
#'   slot's is a metric, which the validator checks), and a
#'   `data` record holding `data_hash`, `data_n_rows`, `data_fields`,
#'   `test_n_rows` and `test_fields`;
#'   when it was not (`fit()`'s cold start), it is `NULL`.
#'
#' @param evaluation The `evaluation` slot.
#' @param config_ids Character: the grid's configuration ids, or `NULL` when
#'   the object has no grid (a finding of its own).
#' @param outcome Character(1): the outcome column's name, or `NULL` when it
#'   is not known.
#' @return Character vector of findings, empty when every rule holds.
#' @keywords internal
#' @noRd
table_findings <- function(evaluation, config_ids, outcome) {

  findings <- character(0)
  found    <- function(...) findings <<- c(findings, cli::format_inline(..., .envir = parent.frame()))
  empty    <- empty_tables()

  ## Each table's shape ---------------------------------------------------------

  shaped <- vapply(EVALUATION_TABLES, function(name) {

    x <- evaluation[[name]]

    if (!is.data.frame(x)) {
      found("{.field {name}} must be a data frame of the results tables")
      return(FALSE)
    }

    want <- vapply(empty[[name]], typeof, character(1))
    have <- vapply(x, typeof, character(1))

    if (!identical(names(have), names(want)) || !identical(unname(have), unname(want))) {
      expected <- paste0(names(want), " <", want, ">", collapse = ", ")
      found("{.field {name}} must have exactly the columns {expected}")
      return(FALSE)
    }

    TRUE

  }, logical(1))

  tbl     <- evaluation[EVALUATION_TABLES]
  ids     <- if (shaped[["results"]]) tbl$results$config_id else character(0)
  scored  <- if (shaped[["results"]]) ids[tbl$results$status %in% c("success", "search_skipped")] else character(0)
  failed  <- if (shaped[["results"]]) ids[tbl$results$status %in% "failed"] else character(0)
  dup_key <- function(x, cols) anyDuplicated(as.data.frame(x[cols])) > 0

  ## results ---------------------------------------------------------------------

  if (shaped[["results"]]) {

    if (nrow(tbl$results) == 0) found("{.field results} has no rows; {.fn evaluate} records every configuration")

    if (anyDuplicated(ids) > 0) found("{.field results} holds a configuration more than once")

    ## Named five at a time: a lost batch of a large grid would otherwise
    ## flood the report
    if (!is.null(config_ids) && !setequal(ids, config_ids)) {

      show_ids <- function(x) {
        shown <- paste(utils::head(x, 5), collapse = ", ")
        if (length(x) > 5) paste0(shown, ", and ", length(x) - 5, " more") else shown
      }

      lost    <- setdiff(config_ids, ids)
      foreign <- setdiff(ids, config_ids)

      if (length(lost) > 0) {
        found("{.field results} has no row for {cli::qty(length(lost))}{?a configuration/configurations} of {.field config$configs}: {show_ids(lost)}")
      }

      if (length(foreign) > 0) {
        found("{.field results} has {cli::qty(length(foreign))}{?a row/rows} for {?a configuration/configurations} not in {.field config$configs}: {show_ids(foreign)}")
      }

    }

    findings <- c(findings, value_findings(tbl$results$status, EVAL_STATUSES, "status"))

  }

  ## Keys shared by every table ---------------------------------------------------

  for (name in EVALUATION_TABLES[shaped]) {

    x <- tbl[[name]]

    if (shaped[["results"]] && name != "results" && !all(x$config_id %in% ids)) {
      found("{.field {name}} holds a configuration {.field results} does not")
    }

    if (!is.null(outcome) && !all(x$outcome %in% outcome)) {
      found("{.field outcome} in {.field {name}} must be the outcome column's name, {.val {outcome}}")
    }

  }

  ## metrics ---------------------------------------------------------------------

  if (shaped[["metrics"]]) {

    m <- tbl$metrics

    if (dup_key(m, c("config_id", "outcome", "set", "group", ".metric"))) {
      found("{.field metrics} holds a reading more than once (by configuration, outcome, set, group and metric)")
    }

    findings <- c(findings, value_findings(m$set, METRIC_SETS, "set"),
                  value_findings(m$.metric, names(METRICS), ".metric"))

    pooled <- m[is.na(m$group), , drop = FALSE]
    counts <- table(factor(pooled$config_id, levels = unique(c(ids, pooled$config_id))))
    n_want <- length(METRIC_SETS) * length(METRICS)

    short <- scored[counts[scored] != n_want | is.na(counts[scored])]
    extra <- setdiff(names(counts)[counts > 0], scored)

    if (length(short) > 0) {
      found("{.field metrics} must hold {n_want} pooled rows for each scored configuration, a cross-validated and a test value of each metric; {.val {short}} {?does/do} not")
    }

    if (length(extra) > 0) {
      found("{.field metrics} holds rows of {.val {extra}}, which {?was/were} not scored")
    }

    if (any(!is.na(m$std_err[m$set %in% "test"]))) {
      found("{.field metrics} holds a standard error on a test-set row, which is one reading")
    }

  }

  ## params and candidates ----------------------------------------------------

  if (shaped[["params"]]) {

    if (dup_key(tbl$params, c("config_id", "outcome", "candidate", "parameter"))) {
      found("{.field params} holds a candidate's parameter more than once")
    }

    if (any(!tbl$params$config_id %in% scored)) {
      found("{.field params} holds the parameters of a configuration that was not scored")
    }

  }

  if (shaped[["candidates"]]) {

    cand <- tbl$candidates

    if (dup_key(cand, c("config_id", "outcome", "candidate", "group", ".metric"))) {
      found("{.field candidates} holds a candidate's reading more than once")
    }

    if (any(!cand$config_id %in% scored)) {
      found("{.field candidates} holds the candidates of a configuration that was not scored")
    }

    if (any(cand$iter < 0L | cand$n < 0L, na.rm = TRUE)) {
      found("{.field candidates} holds a negative {.field iter} or {.field n}")
    }

    if (shaped[["params"]]) {

      in_cands <- paste(tbl$params$config_id, tbl$params$candidate) %in% paste(cand$config_id, cand$candidate)

      if (!all(in_cands)) found("{.field params} holds a candidate {.field candidates} does not")

    }

  }

  ## The chosen candidate: one per scored configuration, the same in both
  if (shaped[["params"]] && shaped[["candidates"]] && length(scored) > 0) {

    chosen_of <- function(x) {
      lapply(stats::setNames(scored, scored), function(id) unique(x$candidate[x$config_id == id & x$chosen %in% TRUE]))
    }

    in_params <- chosen_of(tbl$params)
    in_cands  <- chosen_of(tbl$candidates)

    not_one  <- scored[lengths(in_params) != 1L | lengths(in_cands) != 1L]
    disagree <- setdiff(scored[!mapply(identical, in_params, in_cands)], not_one)

    if (length(not_one) > 0) {
      found("{.val {not_one}} must each have exactly one chosen candidate in {.field params} and in {.field candidates}")
    }

    if (length(disagree) > 0) {
      found("{.field params} and {.field candidates} choose different candidates for {.val {disagree}}")
    }

  }

  ## The cross-validated rows: the chosen candidate's readings over every
  ## fold, the folds drawn being its fullest reading's, since the metric that
  ## chose it covers every fold
  if (shaped[["metrics"]] && shaped[["candidates"]] && length(scored) > 0) {

    chosen <- tbl$candidates[tbl$candidates$chosen %in% TRUE & is.na(tbl$candidates$group), , drop = FALSE]
    cv     <- tbl$metrics[tbl$metrics$set %in% "cv" & is.na(tbl$metrics$group), , drop = FALSE]

    differ <- scored[vapply(scored, function(id) {

      mine <- chosen[chosen$config_id == id, , drop = FALSE]

      ### Without exactly one chosen candidate there is nothing to compare;
      ### the rule above names it
      if (length(unique(mine$candidate)) != 1L) return(FALSE)

      want <- chosen_cv_rows(mine, max(c(0L, mine$n), na.rm = TRUE))
      have <- cv[cv$config_id == id, , drop = FALSE]
      at   <- match(have$.metric, want$.metric)

      !identical(have$.estimate, want$.estimate[at]) || !identical(have$std_err, want$std_err[at])

    }, logical(1))]

    if (length(differ) > 0) {
      found("{.field metrics}' cross-validated rows must be the chosen candidate's readings over every fold; those of {.val {differ}} are not")
    }

  }

  ## search ----------------------------------------------------------------------

  if (shaped[["search"]]) {

    if (shaped[["results"]] && (anyDuplicated(tbl$search$config_id) > 0 || !setequal(tbl$search$config_id, ids))) {
      found("{.field search} must have exactly one row for each configuration")
    }

    findings <- c(findings, value_findings(tbl$search$bayes_stop, BAYES_STOPS, "bayes_stop", na_ok = TRUE))

  }

  ## notes -----------------------------------------------------------------------

  if (shaped[["notes"]]) {

    notes  <- tbl$notes
    errors <- notes$config_id[notes$type %in% "error"]

    findings <- c(findings, value_findings(notes$type, NOTE_TYPES, "type"))

    if (shaped[["results"]] && (anyDuplicated(errors) > 0 || !setequal(errors, failed))) {
      found("{.field notes} must hold exactly one error for each failed configuration, and none for any other")
    }

    if (any(notes$n < 1L, na.rm = TRUE)) found("{.field notes} holds a count {.field n} below 1")

  }

  ## scoring ---------------------------------------------------------------------

  scoring <- evaluation$scoring

  if (isTRUE(evaluation$screened)) {

    data_fields <- c("data_hash", "data_n_rows", "data_fields", "test_n_rows", "test_fields")

    if (!is.list(scoring) ||
        !(is.numeric(scoring$schema) && length(scoring$schema) == 1L && isTRUE(scoring$schema == round(scoring$schema))) ||
        !(is.list(scoring$settings) && !is.null(names(scoring$settings))) ||
        !(is.list(scoring$data) && all(data_fields %in% names(scoring$data)))) {

      found("{.field scoring} must record the scoring {.field schema} (a whole number), the {.field settings} and the {.field data} ({.field {data_fields}}) the evaluation was scored on")

    } else if (isTRUE(evaluation[["metric"]] %in% names(METRICS)) &&
               !identical(scoring$settings$metric, evaluation[["metric"]])) {

      found("{.field scoring$settings$metric} must be the metric the evaluation records")

    }

  } else if (!is.null(scoring)) {

    found("{.field scoring} must be NULL on an evaluation nothing was scored in")

  }

  findings

}
