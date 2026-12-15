## ---------------------------------------------------------------------------
## The results tables: each slot's results as six tables keyed by config_id
## ---------------------------------------------------------------------------
## evaluate() holds its configurations' results as six tables on the
## evaluation slot, and fit() its members' as the same six on the models
## slot. Each unit (a configuration, or a member) returns its slice of each
## table, a named list of the six with that unit's rows (a "slice"). The
## verb binds the slices into the tables it stores, and a stop carries the
## tables of the units finished so far. Every slice and every bound table is
## made by binding onto empty_tables(), the one definition of the columns
## and their types, so a column cannot be missing or mistyped in one writer.
## The columns are shared by both slots but for a few each slot holds alone
## (SLOT_COLUMNS). Every table holds `outcome`, the outcome column's name,
## after `config_id`; `metrics` and `candidates` hold `group`, NA for a
## reading pooled over every row, which is every row today.

## ---------------------------------------------------------------------------
## The tables' shape
## ---------------------------------------------------------------------------

#' The results tables of a slot, with no rows
#'
#' @description
#' The columns both slots share, written once here, with each slot's own
#' placed where `SLOT_COLUMNS` says:
#'
#' * `results`: one row per unit: `config_id`, `outcome`, `status` (one of
#'   `EVAL_STATUSES` for a configuration, `MEMBER_STATUSES` for a member) and
#'   `runtime_secs`; a member's also `cv_above_test` and
#'   `cv_above_test_reason`, after `status`.
#' * `metrics`: eighteen rows per scored unit (a configuration with status
#'   `"success"` or `"search_skipped"`, a member with status `"success"`), a
#'   cross-validated, a test-set and a training-set row per metric of
#'   `METRICS`, and none for any other: `set` (one of `METRIC_SETS`),
#'   `group`, `.metric`, `.estimate`, `std_err`, the cross-validated mean's
#'   standard error (`NA` on a test or training row), and `n_bounded`, the
#'   predictions the response bound changed in that reading (`NA` on a
#'   cross-validated row, and where the bound was not applied). A value that
#'   is not defined is a row with `.estimate` `NA`.
#' * `params`: the tuned hyperparameters, one row per candidate and
#'   parameter of a scored unit: `candidate`, `parameter`, `value` (a
#'   double, whatever the parameter's type) and `chosen` (`TRUE` on the
#'   candidate the search chose). A member whose search did not run has the
#'   point it kept, `candidate` `NA` and `chosen` `TRUE`.
#' * `search`: one row per unit: `bayes_iter` and `bayes_stop` (the
#'   iterations the Bayesian search began, and why it ended, one of
#'   `BAYES_STOPS`; both `NA` when no search ran); a configuration's also
#'   `below_prune_threshold` (the prune gate's reading, `NA` when it did not
#'   run), first; a member's also `warm_start` and `start_grid_size` (how its
#'   search started, first) and `retune_moved` (whether it left
#'   `evaluate()`'s hyperparameters, last).
#' * `notes`: one row per error, distinct warning and explanatory line of a
#'   unit: `type` (one of `NOTE_TYPES`), `class` (the root class of the
#'   error or warning, `NA` when it is not known), `note`, `n` (how often it
#'   arrived) and `trace` (a list: the error's backtrace as text under
#'   `keep_traces`, else `NULL`).
#' * `candidates`: every candidate the search scored, six rows each:
#'   `candidate` (counted within the unit: the grid's candidates in the
#'   order tune reports them, then the Bayesian iterations in order), `iter`
#'   (its Bayesian iteration, 0 for the grid), `group`, `.metric`, `mean` and
#'   `std_err` over the folds it has a value on, `n` (those folds), and
#'   `chosen`.
#'
#' @param slot Character(1). One of `RESULTS_SLOTS`: `"evaluation"` or
#'   `"models"`.
#' @return Named list of the six tables (`RESULTS_TABLES`), each a tibble
#'   with its columns and no rows.
#' @keywords internal
#' @noRd
empty_tables <- function(slot) {

  slot <- rlang::arg_match0(slot, RESULTS_SLOTS)
  key  <- list(config_id = character(0), outcome = character(0))

  shared <- list(
    results    = c(key, list(status = character(0), runtime_secs = double(0))),
    metrics    = c(key, list(set = character(0), group = character(0), .metric = character(0),
                             .estimate = double(0), std_err = double(0), n_bounded = integer(0))),
    params     = c(key, list(candidate = integer(0), parameter = character(0), value = double(0),
                             chosen = logical(0))),
    search     = c(key, list(bayes_iter = integer(0), bayes_stop = character(0))),
    notes      = c(key, list(type = character(0), class = character(0), note = character(0), n = integer(0),
                             trace = list())),
    candidates = c(key, list(candidate = integer(0), iter = integer(0), group = character(0),
                             .metric = character(0), mean = double(0), std_err = double(0), n = integer(0),
                             chosen = logical(0)))
  )

  ## Each of the slot's own columns after the shared column it is named by
  own <- SLOT_COLUMNS[[slot]]

  stats::setNames(lapply(RESULTS_TABLES, function(name) {

    columns <- shared[[name]]

    for (after in names(own[[name]])) {
      columns <- append(columns, own[[name]][[after]], after = match(after, names(columns)))
    }

    tibble::as_tibble(columns)

  }), RESULTS_TABLES)

}

#' Bind slices into the results tables
#'
#' @description
#' Each table is the slices' rows bound onto [empty_tables()]'s, in the
#' order of `slices`, so every table is present, with its columns and
#' types, whether or not any unit finished. A slice's attributes (its
#' unit's records) are not kept.
#'
#' @param slices List of slices, each a named list of the six tables.
#' @param slot Character(1). The slot they are bound for, one of
#'   `RESULTS_SLOTS`.
#' @return Named list of the six tables.
#' @keywords internal
#' @noRd
bind_slices <- function(slices, slot) {

  empty <- empty_tables(slot)

  stats::setNames(lapply(RESULTS_TABLES, function(name) {
    dplyr::bind_rows(c(list(empty[[name]]), lapply(slices, `[[`, name)))
  }), RESULTS_TABLES)

}

## ---------------------------------------------------------------------------
## A unit's slice
## ---------------------------------------------------------------------------

#' The slice of a unit that was scored
#'
#' @param config_id,outcome Character(1). The unit's id and the outcome
#'   column's name.
#' @param status Character(1). A scored status: `"success"` or, for a
#'   configuration, `"search_skipped"`.
#' @param cv Tibble with `.metric`, `.estimate` and `std_err`: the
#'   cross-validated readings at the chosen hyperparameters
#'   ([chosen_cv_rows()] for a configuration; a member's out-of-fold pass).
#' @param test,train The test set's and the training rows' scores
#'   ([score_set()]): `metrics`, with `.metric` and `.estimate`, and
#'   `n_bounded`.
#' @param candidates List with `candidates` and `params`, from
#'   [candidate_tables()], or for a member whose search did not run from
#'   [point_tables()].
#' @param search Named list: the slot's `search` columns besides the key
#'   (`below_prune_threshold`, `bayes_iter` and `bayes_stop` for a
#'   configuration; `warm_start`, `start_grid_size`, `bayes_iter`,
#'   `bayes_stop` and `retune_moved` for a member).
#' @param results Named list: the slot's own `results` columns
#'   (`cv_above_test` and `cv_above_test_reason` for a member; none for a
#'   configuration).
#' @param notes The unit's `notes` rows ([warning_notes()]), or `NULL`.
#' @param runtime_secs Numeric(1).
#' @param slot Character(1). One of `RESULTS_SLOTS`.
#' @return Named list of the six tables: one `results` and one `search` row,
#'   the eighteen `metrics` rows (cross-validated, then test, then training,
#'   each in `METRICS`' order; a metric with no value is a row with
#'   `.estimate` `NA`), and the candidates' rows.
#' @keywords internal
#' @noRd
new_slice <- function(config_id, outcome, status, cv, test, train, candidates, search, results = list(),
                      notes = NULL, runtime_secs = NA_real_, slot) {

  slice   <- empty_tables(slot)
  metrics <- names(METRICS)
  key     <- list(config_id = config_id, outcome = outcome)

  slice$results <- table_row(slice$results, c(key, list(status = status), results,
                                               list(runtime_secs = runtime_secs)))

  ## Each set's six readings in METRICS' order. A test-set or training-set
  ## value is one reading, with no standard error, and records how many
  ## predictions the response bound changed; a cross-validated one is not
  ## bounded, so it has no count.
  scores <- list(cv    = list(metrics = cv, n_bounded = NA_integer_),
                 test  = test,
                 train = train)

  slice$metrics <- dplyr::bind_rows(c(list(slice$metrics), lapply(METRIC_SETS, function(name) {

    got     <- scores[[name]]$metrics[match(metrics, scores[[name]]$metrics$.metric), , drop = FALSE]
    std_err <- if (name == "cv") as.double(got$std_err) else NA_real_

    tibble::tibble(
      config_id = config_id,
      outcome   = outcome,
      set       = name,
      group     = NA_character_,
      .metric   = metrics,
      .estimate = as.double(got$.estimate),
      std_err   = std_err,
      n_bounded = as.integer(scores[[name]]$n_bounded)
    )

  })))

  slice$params     <- dplyr::bind_rows(slice$params, candidates$params)
  slice$candidates <- dplyr::bind_rows(slice$candidates, candidates$candidates)
  slice$search     <- table_row(slice$search, c(key, search))
  slice$notes      <- dplyr::bind_rows(slice$notes, notes)

  slice

}

#' The slice of a unit that failed
#'
#' @description
#' One `results` row, one `search` row and one `error` note, then the
#' unit's warnings; no metrics, parameters or candidates, since a reading
#' that was not taken is not a row. The search's record is kept when the
#' unit failed after its search ran; every column of `results` and `search`
#' the unit did not record is `NA`.
#'
#' @param config_id,outcome Character(1).
#' @param message Character(1). The failed step and the cause
#'   ([unit_failure_message()]).
#' @param class Character(1). The failure's root class, `NA` when unknown.
#' @param trace The backtrace as text, or `NULL`.
#' @param search Named list: the slot's `search` columns the unit recorded
#'   before it failed, the rest `NA` (see [new_slice()]).
#' @param notes The unit's warning rows ([warning_notes()]), or `NULL`.
#' @param runtime_secs Numeric(1).
#' @param slot Character(1). One of `RESULTS_SLOTS`.
#' @return Named list of the six tables.
#' @keywords internal
#' @noRd
failed_slice <- function(config_id, outcome, message, class = NA_character_, trace = NULL, search = list(),
                         notes = NULL, runtime_secs = NA_real_, slot) {

  slice <- empty_tables(slot)
  key   <- list(config_id = config_id, outcome = outcome)

  slice$results <- table_row(slice$results, c(key, list(status = "failed", runtime_secs = runtime_secs)),
                             fill = TRUE)
  slice$search  <- table_row(slice$search, c(key, search), fill = TRUE)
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
#' @return Named list of the evaluation's six tables: one `results` row with
#'   status `"not_evaluated"`, one `search` row of `NA`s, the rest empty.
#' @keywords internal
#' @noRd
unevaluated_slice <- function(config_id, outcome) {

  slice <- empty_tables("evaluation")
  key   <- list(config_id = config_id, outcome = outcome)

  slice$results <- table_row(slice$results, c(key, list(status = "not_evaluated")), fill = TRUE)
  slice$search  <- table_row(slice$search, key, fill = TRUE)

  slice

}

#' One row of a table, each value of its column's type
#'
#' @description
#' The one writer of a unit's `results` and `search` rows, so each value
#' takes its column's type from [empty_tables()] and no column is left out.
#'
#' @param table The table with no rows ([empty_tables()]'s).
#' @param values Named list of single values, one per column. A name that is
#'   not a column is a bug.
#' @param fill Logical(1). Whether a column `values` does not hold is `NA`
#'   (a failed unit's record) rather than a bug.
#' @return One-row tibble with `table`'s columns, in its order.
#' @keywords internal
#' @noRd
table_row <- function(table, values, fill = FALSE) {

  unknown <- setdiff(names(values), names(table))
  absent  <- if (fill) character(0) else setdiff(names(table), names(values))
  single  <- lengths(values) == 1L

  if (length(unknown) > 0 || length(absent) > 0 || !all(single)) {

    wrong <- c(unknown, absent, names(values)[!single])

    abort_horizons(
      "A results row was written with {.field {wrong}} not one value for each of its table's columns.",
      kind = "internal"
    )

  }

  tibble::as_tibble(lapply(stats::setNames(names(table), names(table)), function(name) {

    value <- if (name %in% names(values)) values[[name]] else NA
    storage.mode(value) <- typeof(table[[name]])
    value

  }))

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
#' configuration: the grid's in the order tune reports them, then the
#' Bayesian iterations in order, one candidate each. The candidate whose
#' `.config` the chosen hyperparameters carry is `chosen`.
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

  ## The tuned parameters, named as tune names them, as select_complete()
  ## reads them
  params <- tune::.get_tune_parameter_names(tune_results)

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

#' The `candidates` and `params` rows of a member whose search did not run
#'
#' @description
#' With the re-tune off a member keeps `evaluate()`'s hyperparameters,
#' clamped into its range, and scores them by its out-of-fold pass alone, so
#' nothing was searched: it has no `candidates` rows, and its `params` rows
#' are the point it kept, marked `chosen`, with `candidate` `NA`, since it
#' was not a candidate of a search. [params_point()] reads it as it reads a
#' searched unit's chosen candidate.
#'
#' @param point One-row tibble of the hyperparameters kept, one column each.
#' @param config_id,outcome Character(1).
#' @return List with `candidates` (`NULL`, no rows) and `params`, shaped
#'   like [empty_tables()]'s.
#' @keywords internal
#' @noRd
point_tables <- function(point, config_id, outcome) {

  params <- names(point)

  list(
    candidates = NULL,
    params     = tibble::tibble(
      config_id = rep(config_id, length(params)),
      outcome   = rep(outcome, length(params)),
      candidate = rep(NA_integer_, length(params)),
      parameter = params,
      value     = vapply(params, function(p) as.double(point[[p]][[1]]), numeric(1), USE.NAMES = FALSE),
      chosen    = rep(TRUE, length(params))
    )
  )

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
#' @param tables The results tables, or a slice, of either slot.
#' @param set Character(1). One of `METRIC_SETS`.
#' @param metric Character(1). One of `names(METRICS)`.
#' @param column Character(1). The column read: `".estimate"`, or
#'   `"std_err"` for the cross-validated mean's standard error.
#' @return Numeric, named by `tables$results$config_id`, in its order; `NA`
#'   for a configuration with no such row, and for one whose value is not
#'   defined. Only the pooled rows (`group` `NA`) are read.
#' @keywords internal
#' @noRd
metric_values <- function(tables, set, metric, column = ".estimate") {

  rows <- tables$metrics[tables$metrics$set %in% set & tables$metrics$.metric %in% metric &
                           is.na(tables$metrics$group), , drop = FALSE]
  ids  <- tables$results$config_id

  stats::setNames(rows[[column]][match(ids, rows$config_id)], ids)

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

#' The findings on a slot's results tables, and an evaluation's scoring record
#'
#' @description
#' What [validate_horizons_eval()] checks of `evaluation`'s tables, and
#' [validate_horizons_fit()] of `models`':
#'
#' * each of `RESULTS_TABLES` is a data frame with exactly its slot's
#'   columns ([empty_tables()]), of their types;
#' * `results` holds each unit once, its `status` one of `EVAL_STATUSES` for
#'   a configuration and `MEMBER_STATUSES` for a member: in `evaluation` a
#'   row for each configuration of the grid and no other, in `models` at
#'   least one row and only configurations of the grid (the members are a
#'   few of them); every other table's `config_id` is among them, and
#'   `outcome` is the outcome column's name in every table;
#' * `metrics` is unique on `config_id`, `outcome`, `set`, `group` and
#'   `.metric`, its `set` one of `METRIC_SETS` and `.metric` one of
#'   `names(METRICS)`; among the pooled rows (`group` `NA`) each scored unit
#'   (a configuration with status `"success"` or `"search_skipped"`, a member
#'   with status `"success"`) has each set and metric once, eighteen rows,
#'   and no other unit has any; a test or training row has no standard
#'   error; `n_bounded` is `NA` on every cross-validated row, never negative,
#'   and one value on the rows of one reading, and on the test-set and
#'   training-set rows it is an integer when the slot's control applied the
#'   response bound and `NA` when it did not ([bounded_count_findings()]);
#' * `params` is unique on `config_id`, `outcome`, `candidate` and
#'   `parameter`, and holds scored units' only;
#' * `search` has one row per unit, its `bayes_stop` one of `BAYES_STOPS` or
#'   `NA`;
#' * `notes`' `type` is one of `NOTE_TYPES`, each failed unit has exactly
#'   one `error` row and no other unit has any, `n` is at least 1, and
#'   `trace` is a list;
#' * `candidates` is unique on `config_id`, `outcome`, `candidate`, `group`
#'   and `.metric`, holds scored units only, its `iter` and `n` not
#'   negative;
#' * each scored unit whose search ran (every scored configuration; a member
#'   whose `start_grid_size` is not `NA`) has exactly one chosen candidate,
#'   the same one in `params` and `candidates`, and every candidate in
#'   `params` is in `candidates`; a member whose search did not run has no
#'   `candidates` rows, and its `params` rows are the point it kept, each
#'   `chosen` with `candidate` `NA`;
#' * in `evaluation`, each scored configuration's cross-validated `metrics`
#'   rows are its chosen candidate's readings over every fold
#'   ([chosen_cv_rows()]). A member's are its out-of-fold pass's, which can
#'   differ from its search's reading of the chosen candidate, and are not
#'   checked here;
#' * in `evaluation`, `scoring`, when the evaluation was screened, is a list
#'   of a whole `schema`, a named `settings` list whose `metric` is the
#'   slot's (when the slot's is a metric, which the validator checks), and a
#'   `data` record holding `data_hash`, `data_n_rows`, `data_fields`,
#'   `test_n_rows` and `test_fields`; when it was not (`fit()`'s cold
#'   start), it is `NULL`.
#'
#' @param tables The slot: `evaluation`, or `models`.
#' @param config_ids Character: the grid's configuration ids, or `NULL` when
#'   the object has no grid (a finding of its own).
#' @param outcome Character(1): the outcome column's name, or `NULL` when it
#'   is not known.
#' @param slot Character(1). Which slot `tables` is, one of `RESULTS_SLOTS`.
#' @return Character vector of findings, empty when every rule holds.
#' @keywords internal
#' @noRd
table_findings <- function(tables, config_ids, outcome, slot) {

  findings <- character(0)
  found    <- function(...) findings <<- c(findings, cli::format_inline(..., .envir = parent.frame()))
  empty    <- empty_tables(slot)
  members  <- identical(slot, "models")

  ## Each table's shape ---------------------------------------------------------

  shaped <- vapply(RESULTS_TABLES, function(name) {

    x <- tables[[name]]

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

  tbl      <- tables[RESULTS_TABLES]
  statuses <- if (members) MEMBER_STATUSES else EVAL_STATUSES
  scorable <- if (members) "success" else c("success", "search_skipped")
  ids      <- if (shaped[["results"]]) tbl$results$config_id else character(0)
  scored   <- if (shaped[["results"]]) ids[tbl$results$status %in% scorable] else character(0)
  failed   <- if (shaped[["results"]]) ids[tbl$results$status %in% "failed"] else character(0)
  dup_key  <- function(x, cols) anyDuplicated(as.data.frame(x[cols])) > 0

  ## The scored units whose search ran: every configuration, and a member
  ## with a starting grid (a member that kept evaluate()'s point ran none)
  searched <- if (members && shaped[["search"]]) {
    intersect(scored, tbl$search$config_id[!is.na(tbl$search$start_grid_size)])
  } else if (members) {
    character(0)
  } else {
    scored
  }
  pointed <- if (members && shaped[["search"]]) setdiff(scored, searched) else character(0)

  ## results ---------------------------------------------------------------------

  if (shaped[["results"]]) {

    if (nrow(tbl$results) == 0) {
      verb <- if (members) "fit" else "evaluate"
      unit <- if (members) "member" else "configuration"
      found("{.field results} has no rows; {.fn {verb}} records every {unit}")
    }

    if (anyDuplicated(ids) > 0) found("{.field results} holds a configuration more than once")

    ## Named five at a time: a lost batch of a large grid would otherwise
    ## flood the report. The members are some of the grid's configurations,
    ## so only a foreign one is named for them.
    if (!is.null(config_ids)) {

      show_ids <- function(x) {
        shown <- paste(utils::head(x, 5), collapse = ", ")
        if (length(x) > 5) paste0(shown, ", and ", length(x) - 5, " more") else shown
      }

      lost    <- if (members) character(0) else setdiff(config_ids, ids)
      foreign <- setdiff(ids, config_ids)

      if (length(lost) > 0) {
        found("{.field results} has no row for {cli::qty(length(lost))}{?a configuration/configurations} of {.field config$configs}: {show_ids(lost)}")
      }

      if (length(foreign) > 0) {
        found("{.field results} has {cli::qty(length(foreign))}{?a row/rows} for {?a configuration/configurations} not in {.field config$configs}: {show_ids(foreign)}")
      }

    }

    findings <- c(findings, value_findings(tbl$results$status, statuses, "status"))

  }

  ## Keys shared by every table ---------------------------------------------------

  for (name in RESULTS_TABLES[shaped]) {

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
      found("{.field metrics} must hold {n_want} pooled rows for each scored configuration, a cross-validated, a test and a training value of each metric; {.val {short}} {?does/do} not")
    }

    if (length(extra) > 0) {
      found("{.field metrics} holds rows of {.val {extra}}, which {?was/were} not scored")
    }

    if (any(!is.na(m$std_err[m$set %in% c("test", "train")]))) {
      found("{.field metrics} holds a standard error on a test-set or training-set row, which is one reading")
    }

    ## The count of predictions the response bound changed: a cross-validated
    ## reading is never bounded; a test-set or training-set reading's count
    ## follows the one rule (bounded_count_findings()), under the setting
    ## the slot was scored under, its control's
    if (any(!is.na(m$n_bounded[m$set %in% "cv"]))) {
      found("{.field metrics} holds a count {.field n_bounded} on a cross-validated row, which the response bound never reaches")
    }

    sets     <- m$set %in% c("test", "train")
    findings <- c(findings, bounded_count_findings(
      m$n_bounded[sets],
      reading = paste(m$config_id, m$outcome, m$set, m$group, sep = "\r")[sets],
      applied = !isFALSE(tables$control$response_bound),
      field   = "metrics",
      by      = "configuration, outcome, set and group"
    ))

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

      mine     <- tbl$params$config_id %in% searched
      in_cands <- paste(tbl$params$config_id, tbl$params$candidate)[mine] %in% paste(cand$config_id, cand$candidate)

      if (!all(in_cands)) found("{.field params} holds a candidate {.field candidates} does not")

    }

  }

  ## The chosen candidate: one per unit whose search ran, the same in both
  if (shaped[["params"]] && shaped[["candidates"]] && length(searched) > 0) {

    chosen_of <- function(x) {
      lapply(stats::setNames(searched, searched),
             function(id) unique(x$candidate[x$config_id == id & x$chosen %in% TRUE]))
    }

    in_params <- chosen_of(tbl$params)
    in_cands  <- chosen_of(tbl$candidates)

    not_one  <- searched[lengths(in_params) != 1L | lengths(in_cands) != 1L]
    disagree <- setdiff(searched[!mapply(identical, in_params, in_cands)], not_one)

    if (length(not_one) > 0) {
      found("{.val {not_one}} must each have exactly one chosen candidate in {.field params} and in {.field candidates}")
    }

    if (length(disagree) > 0) {
      found("{.field params} and {.field candidates} choose different candidates for {.val {disagree}}")
    }

  }

  ## A member whose search did not run: the point it kept, and no candidates
  if (shaped[["params"]] && shaped[["candidates"]] && length(pointed) > 0) {

    p <- tbl$params[tbl$params$config_id %in% pointed, , drop = FALSE]

    not_point <- union(
      intersect(pointed, tbl$candidates$config_id),
      c(setdiff(pointed, p$config_id), p$config_id[!is.na(p$candidate) | !p$chosen %in% TRUE])
    )

    if (length(not_point) > 0) {
      found("{.val {unique(not_point)}} searched no candidates, so {.field candidates} must hold none of {?its/their} rows and {.field params} only the point kept, each {.field chosen} with {.field candidate} NA")
    }

  }

  ## The cross-validated rows: the chosen candidate's readings over every
  ## fold, the folds drawn being its fullest reading's, since the metric that
  ## chose it covers every fold. A member's are its out-of-fold pass's.
  if (!members && shaped[["metrics"]] && shaped[["candidates"]] && length(scored) > 0) {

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

  ## scoring (the evaluation's) ------------------------------------------------

  if (members) return(findings)

  scoring <- tables$scoring

  if (isTRUE(tables$screened)) {

    data_fields <- c("data_hash", "data_n_rows", "data_fields", "test_n_rows", "test_fields")

    if (!is.list(scoring) ||
        !(is.numeric(scoring$schema) && length(scoring$schema) == 1L && isTRUE(scoring$schema == round(scoring$schema))) ||
        !(is.list(scoring$settings) && !is.null(names(scoring$settings))) ||
        !(is.list(scoring$data) && all(data_fields %in% names(scoring$data)))) {

      found("{.field scoring} must record the scoring {.field schema} (a whole number), the {.field settings} and the {.field data} ({.field {data_fields}}) the evaluation was scored on")

    } else if (isTRUE(tables[["metric"]] %in% names(METRICS)) &&
               !identical(scoring$settings$metric, tables[["metric"]])) {

      found("{.field scoring$settings$metric} must be the metric the evaluation records")

    }

  } else if (!is.null(scoring)) {

    found("{.field scoring} must be NULL on an evaluation nothing was scored in")

  }

  findings

}
