## ---------------------------------------------------------------------------
## The accessors: collect_metrics(), collect_notes() and show_best()
## ---------------------------------------------------------------------------
## Methods for tune's generics, re-exported, so a tidymodels user already
## knows their names. Each reads the evaluation slot's tables and joins each
## configuration's four descriptors from `config$configs`; none computes a
## value that is not stored.

#' @importFrom tune collect_metrics
#' @export
tune::collect_metrics

#' @importFrom tune collect_notes
#' @export
tune::collect_notes

#' @importFrom tune show_best
#' @export
tune::show_best

#' Read the results tables of an evaluation or a fit
#'
#' @description
#' Methods for tune's [tune::collect_metrics()], [tune::collect_notes()] and
#' [tune::show_best()] that read the results tables [evaluate()] stores on
#' `x$evaluation` (see "The results tables" in [evaluate()]) and [fit()]
#' stores on `x$models` (see "The results tables" in [fit()]), with each
#' configuration's `model`, `transformation`, `preprocessing` and
#' `feature_selection` joined from `x$config$configs` after `config_id`. They
#' reshape and sort what is stored and compute nothing.
#'
#' - `collect_metrics()` returns the `metrics` rows of the sets asked for:
#'   long, one row per reading, or wide, one row per configuration with a
#'   column per set and metric (`cv_rmse`, `test_rmse`, `train_rmse`, ...)
#'   holding the estimates. The cross-validated standard errors and each
#'   reading's `n_bounded` are in the long form.
#' - `collect_notes()` returns the `notes` rows of the types asked for: each
#'   configuration's error, each distinct warning it raised with its class
#'   and count, and horizons' own explanatory notes.
#' - `show_best()` returns the `n` best configurations by their
#'   cross-validated value of `metric`, best first, in `collect_metrics()`'s
#'   wide layout. It ranks by the rule `evaluate()` picks `best_config` by
#'   and `fit()` picks its members by: the configurations that succeeded,
#'   or, when none did, those whose Bayesian search was skipped, with ties
#'   going to the first `config_id`. So, on an evaluation and with `metric`
#'   left `NULL`, its first row is `best_config`, and its first `n_best`
#'   rows are the configurations `fit(n_best = )` takes.
#'
#' On a fitted or ensembled object each returns the members' tables, which
#' `fit()` wrote, and `from = "evaluate"` returns the tables of the
#' evaluation it was fitted from. An evaluated object takes
#' `from = "evaluate"` too, its default, so code reading evaluated and
#' fitted objects alike can ask each for the evaluation's tables; it
#' refuses `from = "fit"`, since it has not been fitted. `show_best()` then ranks the members by
#' their own cross-validated values, those `fit()` took at each member's
#' chosen point, by the same rule, the members that failed left out, and by
#' `models$metric` when `metric` is `NULL`. Its first row can differ from
#' `models$best_config`, which is `evaluate()`'s first choice among the
#' members.
#'
#' Each checks `x` as [fit()] does, so an object whose tables are not this
#' version's (one saved by an earlier version, say) is refused with a
#' validation error rather than read as holding no rows. A configuration or
#' member that was not scored (one that failed) has no `metrics` rows, so it
#' has no row in `collect_metrics()` either. On an object [fit()] started
#' cold, nothing was evaluated, so `from = "evaluate"` returns no rows.
#'
#' @param x A `horizons_eval` object, from [evaluate()], or an object fitted
#'   or ensembled from one.
#' @param ... Not used; anything passed here is refused.
#' @param type For `collect_metrics()`, `"long"` (the default) or `"wide"`.
#'   For `collect_notes()`, the note types to return, any of `"error"`,
#'   `"warning"` and `"note"`; all three by default.
#' @param set The metric sets to return, any of `"cv"` (cross-validated),
#'   `"test"` (the test set) and `"train"` (the training rows the final
#'   model was fitted on); all three by default.
#' @param metric The metric to rank by, one of `"rmse"`, `"rrmse"`,
#'   `"rsq_trad"`, `"ccc"`, `"rpd"` and `"mae"`; the metric the tables'
#'   verb ranked by when `NULL`. Metrics to maximize sort downward.
#' @param n The number of configurations to return, at most; a whole
#'   number of at least 1.
#' @param from The verb whose tables to read: `"fit"`, the members' tables
#'   on `x$models`, the default on a fitted or ensembled object, or
#'   `"evaluate"`, the evaluation's on `x$evaluation`, the default on an
#'   evaluated object, which holds only those and refuses `"fit"`.
#'
#' @return A tibble.
#'
#' `collect_metrics(type = "long")`: `config_id`, the four descriptors,
#' `outcome`, `set`, `group` (`NA` for a reading over every row), `.metric`,
#' `.estimate`, `std_err` (`NA` on test-set and training-set rows) and
#' `n_bounded` (how many predictions the response bound changed, `NA` on
#' cross-validated rows and on every row where the bound was not applied).
#'
#' `collect_metrics(type = "wide")` and `show_best()`: `config_id`, the four
#' descriptors, `outcome`, `group`, and one column of estimates per set
#' asked for and metric, named `<set>_<metric>`.
#'
#' `collect_notes()`: `config_id`, the four descriptors, `outcome`, `type`,
#' `class` (the condition's class, `NA` when it has none), `note`, `n` (how
#' many times it was raised) and `trace` (an error's backtrace, kept under
#' `control_horizons(keep_traces = TRUE)`).
#'
#' @seealso [evaluate()] and [fit()], whose "The results tables" sections
#'   describe each table and every value its columns take, and
#'   [score_predictions()], which scores any predictions against measured
#'   values with the same metrics.
#'
#' @examples
#' \dontrun{
#' e <- evaluate(x)
#'
#' collect_metrics(e, set = "cv")
#' collect_metrics(e, type = "wide")
#' collect_notes(e, type = "error")
#' show_best(e, metric = "rpd", n = 3)
#'
#' f <- fit(e, n_best = 3)
#'
#' collect_metrics(f, set = "test")
#' collect_metrics(f, from = "evaluate")
#' }
#'
#' @name evaluation_accessors
NULL

#' @rdname evaluation_accessors
#' @export
collect_metrics.horizons_eval <- function(x, ..., type = c("long", "wide"), set = c("cv", "test", "train"),
                                          from = "evaluate") {

  x <- validate_horizons_eval(x)
  check_accessor_dots()

  table_metrics(accessor_tables(x, from), x$config$configs, type, set)

}

#' @rdname evaluation_accessors
#' @export
collect_metrics.horizons_fit <- function(x, ..., type = c("long", "wide"), set = c("cv", "test", "train"),
                                         from = c("fit", "evaluate")) {

  x <- validate_horizons_fit(x)
  check_accessor_dots()

  table_metrics(accessor_tables(x, from), x$config$configs, type, set)

}

#' @rdname evaluation_accessors
#' @export
collect_notes.horizons_eval <- function(x, ..., type = c("error", "warning", "note"), from = "evaluate") {

  x <- validate_horizons_eval(x)
  check_accessor_dots()

  table_notes(accessor_tables(x, from), x$config$configs, type)

}

#' @rdname evaluation_accessors
#' @export
collect_notes.horizons_fit <- function(x, ..., type = c("error", "warning", "note"), from = c("fit", "evaluate")) {

  x <- validate_horizons_fit(x)
  check_accessor_dots()

  table_notes(accessor_tables(x, from), x$config$configs, type)

}

#' @rdname evaluation_accessors
#' @export
show_best.horizons_eval <- function(x, ..., metric = NULL, n = 5, from = "evaluate") {

  x <- validate_horizons_eval(x)
  check_accessor_dots()

  table_best(accessor_tables(x, from), x$config$configs, metric, n)

}

#' @rdname evaluation_accessors
#' @export
show_best.horizons_fit <- function(x, ..., metric = NULL, n = 5, from = c("fit", "evaluate")) {

  x <- validate_horizons_fit(x)
  check_accessor_dots()

  table_best(accessor_tables(x, from), x$config$configs, metric, n)

}

## ---------------------------------------------------------------------------
## The accessors' work, on either slot's tables
## ---------------------------------------------------------------------------

#' The tables an accessor reads
#'
#' @description
#' `from` takes the same values on every object: an evaluated object takes
#' `"evaluate"` as a fitted one does, and refuses `"fit"`, the members'
#' tables, which only [fit()] writes.
#'
#' @param x A validated `horizons_eval` or `horizons_fit`.
#' @param from The accessor's `from`.
#' @param call The frame a refusal reports: the accessor's.
#' @return The `models` slot for `"fit"`, the `evaluation` slot for
#'   `"evaluate"`; aborts with class `horizons_error_input` for anything
#'   else, and for `"fit"` on an object that has not been fitted.
#' @keywords internal
#' @noRd
accessor_tables <- function(x, from, call = rlang::caller_env()) {

  from <- check_accessor_choices(from, c("fit", "evaluate"), call = call)

  if (identical(from, "evaluate")) return(x$evaluation)

  if (!inherits(x, "horizons_fit")) {

    abort_horizons(c(
      "{.code from = \"fit\"} reads the members' tables, which {.fn fit} writes, and this object has not been fitted.",
      "i" = "Its evaluation's tables are {.code from = \"evaluate\"}, the default on an evaluated object."
    ), kind = "input", call = call)

  }

  x$models

}

#' collect_metrics() on one slot's tables
#'
#' @param tables The slot: `x$evaluation` or `x$models`.
#' @param configs `x$config$configs`.
#' @param type,set The accessor's arguments.
#' @param call The frame a refusal reports: the accessor's.
#' @return As [collect_metrics()][evaluation_accessors].
#' @keywords internal
#' @noRd
table_metrics <- function(tables, configs, type, set, call = rlang::caller_env()) {

  type <- check_accessor_choices(type, c("long", "wide"), call = call)
  set  <- check_accessor_choices(set, METRIC_SETS, several = TRUE, call = call)

  rows <- tables$metrics[tables$metrics$set %in% set, , drop = FALSE]

  if (identical(type, "wide")) rows <- wide_metrics(rows, set)

  with_descriptors(rows, configs)

}

#' collect_notes() on one slot's tables
#'
#' @inheritParams table_metrics
#' @param type The accessor's argument.
#' @return As [collect_notes()][evaluation_accessors].
#' @keywords internal
#' @noRd
table_notes <- function(tables, configs, type, call = rlang::caller_env()) {

  type <- check_accessor_choices(type, NOTE_TYPES, several = TRUE, call = call)

  with_descriptors(tables$notes[tables$notes$type %in% type, , drop = FALSE], configs)

}

#' show_best() on one slot's tables
#'
#' @inheritParams table_metrics
#' @param metric,n The accessor's arguments; `metric` defaults to the slot's
#'   own (`metric`).
#' @return As [show_best()][evaluation_accessors].
#' @keywords internal
#' @noRd
table_best <- function(tables, configs, metric, n, call = rlang::caller_env()) {

  metric <- metric %||% tables[["metric"]]
  check_rank_metric_arg(metric, call = call)
  check_arg(rlang::check_number_whole, n, min = 1, allow_infinite = TRUE, call = call)

  ranked <- rank_configs_by_cv(ranking_candidates(ranking_frame(tables, metric))$rows, metric)
  ids    <- utils::head(ranked$config_id, n)

  ## The pooled row of each configuration, in the ranking's order
  wide <- table_metrics(tables, configs, "wide", METRIC_SETS)
  wide <- wide[is.na(wide$group), , drop = FALSE]

  wide[match(ids, wide$config_id), , drop = FALSE]

}

## ---------------------------------------------------------------------------
## Helpers
## ---------------------------------------------------------------------------

#' Refuse anything passed in an accessor's dots
#'
#' @param env The accessor's frame, whose dots are checked.
#' @param call The frame the refusal reports: the accessor's.
#' @return `NULL`, invisibly; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
check_accessor_dots <- function(env = rlang::caller_env(), call = rlang::caller_env()) {

  rlang::check_dots_empty(env = env, call = call, error = function(cnd) {
    abort_horizons("Arguments in {.arg ...} must be empty.", kind = "input", parent = cnd, call = call)
  })

}

#' Check an accessor's choice argument
#'
#' @param value The argument's value. Its default, the whole set of
#'   choices, means the first choice when `several` is `FALSE` and every
#'   choice when it is `TRUE`.
#' @param choices Character: the values it may take.
#' @param several Logical(1). Whether it may take more than one.
#' @param arg The argument's name, as the user wrote it.
#' @param call The frame the refusal reports: the accessor's.
#' @return The choice, or the choices in `choices`' order; aborts with class
#'   `horizons_error_input`.
#' @keywords internal
#' @noRd
check_accessor_choices <- function(value, choices, several = FALSE,
                                   arg  = rlang::caller_arg(value),
                                   call = rlang::caller_env()) {

  if (identical(value, choices)) return(if (several) choices else choices[1])

  ok <- is.character(value) && length(value) >= 1 && !anyNA(value) && all(value %in% choices) &&
    (several || length(value) == 1)

  if (!ok) {

    abort_horizons(c(
      if (several) "{.arg {arg}} must be one or more of {.val {choices}}." else "{.arg {arg}} must be one of {.val {choices}}.",
      "x" = "Got {.val {value}}."
    ), kind = "input", call = call)

  }

  choices[choices %in% value]

}

#' The `metrics` rows, one row per configuration
#'
#' @param rows `metrics` rows.
#' @param set The sets they hold, in `METRIC_SETS`' order.
#' @return Tibble: `config_id`, `outcome`, `group`, and a column of
#'   estimates for each set and metric, `<set>_<metric>`, in the sets' and
#'   `METRICS`' order; `NA` where there is no reading.
#' @keywords internal
#' @noRd
wide_metrics <- function(rows, set) {

  keys    <- c("config_id", "outcome", "group")
  columns <- as.vector(t(outer(set, names(METRICS), paste, sep = "_")))

  wide <- tidyr::pivot_wider(rows[c(keys, "set", ".metric", ".estimate")],
                             names_from = c("set", ".metric"), values_from = ".estimate", names_sep = "_")

  for (col in setdiff(columns, names(wide))) wide[[col]] <- rep(NA_real_, nrow(wide))

  wide[c(keys, columns)]

}

#' Join each configuration's descriptors after its id
#'
#' @param rows A table with a `config_id` column.
#' @param configs `config$configs`.
#' @return `rows`, with `model`, `transformation`, `preprocessing` and
#'   `feature_selection` after `config_id`.
#' @keywords internal
#' @noRd
with_descriptors <- function(rows, configs) {

  descriptors <- c("model", "transformation", "preprocessing", "feature_selection")
  at          <- match(rows$config_id, configs$config_id)

  tibble::as_tibble(c(rows["config_id"],
                      as.list(configs[at, descriptors, drop = FALSE]),
                      rows[setdiff(names(rows), "config_id")]))

}
