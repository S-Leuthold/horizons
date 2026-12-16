# Score predictions against measured values
#
# score_predictions() takes a data frame of predictions, predict()'s output or
# any other, with the measured values beside them or in a second table joined
# on sample_id, and returns one long table of readings in the shape of the
# stored metrics table. It is not a pipeline verb: it takes and returns data
# frames, writes no log and prints nothing.

## ---------------------------------------------------------------------------
## score_predictions()
## ---------------------------------------------------------------------------

#' Score Predictions Against Measured Values
#'
#' @description
#' Scores a set of predictions against the measured values of the same
#' samples, with the metrics `evaluate()` and `fit()` store, plus the bias and
#' the RPIQ, and, when the predictions carry `predict()`'s interval and
#' applicability-domain columns, the interval coverage and the share of
#' samples out of domain. The readings come back as one long table, one row
#' per metric, by configuration when the predictions hold several, and by
#' group when a grouping column is named or `data` is grouped.
#'
#' @details
#' **Two ways in.** With `source = NULL`, `data` holds both columns: `truth`
#' and `estimate` are columns of `data`. With `source`, the measured values
#' are in a second table, a data frame or the path of a CSV file, as
#' [add_response()] takes them: `truth` is a column of `source`, which is
#' joined onto `data` by `by`, and every row of `data` is kept. A sample with
#' no measured value is predicted but not scored, so predicting more samples
#' than were measured is the ordinary case, and `n` says how many were
#' scored. `truth` and `estimate` are column names, bare or quoted.
#'
#' **The join.** The key is checked as [add_response()] checks it, and each
#' refusal is an error of class `horizons_error_input`: `by` names one column
#' present in both tables; keys of text of any class (a factor, say) are read
#' as the text they hold; keys of types that cannot join without a conversion
#' (text against a number) are refused, naming both types; an `NA` key on
#' either side is refused, with the count on each; and a key repeated in
#' `source` is refused. A key may repeat in `data`, and each of its rows is
#' joined to its sample's one measured value: a `predict(config = "all")`
#' tibble holds each sample once per configuration, and replicate scans
#' predicted one row each hold it once per scan. When no sample of `data`
#' matches `source`, the call is refused, and the refusal says when a case or
#' whitespace difference would match more samples, and how to fix it. A
#' `truth` column present in `data` as well as in `source` is refused, since
#' which one is meant is not clear; so is a `group` column present in both.
#' Under a named `by`, a `truth` or `group` naming the source's key column is
#' refused, since the join keeps only the prediction data's key column.
#'
#' **Configurations and groups.** When `data` has a `config_id` column, as
#' `predict(config = "all")` returns, each configuration is scored on its own
#' rows. Within each, the first reading is over every row, with `group` `NA`;
#' with `group` given, a reading follows for each value of that column (a
#' factor's in its level order, any other's sorted in byte order, the same
#' in every locale), and a row whose group is `NA` counts in the first
#' reading only.
#'
#' **Grouped data.** A `data` grouped with `dplyr::group_by()` is scored one
#' group at a time, as yardstick's metrics and [rpd()][horizons_metrics] score
#' one: the grouping columns lead the output, and within each group the
#' readings are what the call gives on that group's rows alone, by
#' configuration and by `group` as above. A grouping by `config_id` is the
#' split already made, so `config_id` appears once. The two ways of grouping
#' differ in shape, not in numbers: `group_by(layer)` gives each layer's
#' readings with `layer` as a leading column and no reading over every row, as
#' yardstick does, while `group = "layer"` gives the reading over every row
#' first and then each layer's, in the `group` column, as the results tables
#' hold them. Each layer's readings are the same either way. A grouping column
#' may not take a name the output gives its own columns (`group`, `.metric`,
#' `.estimate`, `n`). A grouped `source` is read ungrouped, as
#' [add_response()] reads it.
#'
#' **What is scored.** A pair with a missing value on either side (a sample
#' not measured, a prediction `predict()` returned as `NA`, or one it
#' abstained on under `abstain_ood = TRUE`) is left out, and `n` counts the
#' pairs scored. Each row is a pair: predictions that repeat a sample, such as
#' replicate scans predicted one row each, are scored row by row through
#' either way in, so `n` counts rows, not samples, and a sample with more
#' scans weighs more in the reading. Averaging the scans first, with
#' [average()] before [predict()], gives one row per sample. With fewer than
#' two pairs, every metric of the reading is `NA`, as in the stored tables.
#' The predictions are scored as given: `predict()` has already
#' back-transformed them, clamped them to the outcome range and applied the
#' response bound, so no transformation or bound is applied here, and a
#' reading of `predict()`'s output on a member's test rows equals that
#' member's stored test reading.
#'
#' **The metrics**, the values `.metric` takes, in the order they come:
#'
#' * `rmse`, the root mean squared error, in the response's units. Lower is
#'   better.
#' * `rrmse`, the RMSE as a percentage of the mean measured value. Lower is
#'   better.
#' * `rsq_trad`, R² as 1 - SSE/SST, the share of the measured values'
#'   variance the predictions explain: 1 for perfect predictions, 0 for
#'   predictions no better than the mean, and negative for predictions worse
#'   than it. Higher is better. This is not the squared correlation, which
#'   ignores bias.
#' * `ccc`, Lin's concordance correlation coefficient: agreement with the
#'   1:1 line, combining correlation and bias, from -1 to 1. Higher is
#'   better.
#' * `rpd`, the ratio of performance to deviation: the standard deviation of
#'   the measured values over the RMSE. Higher is better.
#' * `mae`, the mean absolute error, in the response's units. Lower is
#'   better.
#' * `bias`, the mean of prediction minus measurement, in the response's
#'   units: positive when the predictions run high. Closer to 0 is better.
#'   `yardstick::msd()` has the opposite sign (measurement minus prediction).
#' * `rpiq`, the ratio of performance to interquartile distance: the
#'   interquartile range of the measured values over the RMSE, which does not
#'   assume the measured values are normally distributed. Higher is better.
#' * `coverage`, only when `data` has `.pred_lower` and `.pred_upper`, as
#'   `predict()` returns them with intervals: the share of measured values
#'   inside their interval, over the rows with a measured value and both
#'   bounds. Compare it with the level the intervals were calibrated at in
#'   [fit()], 0.90 by default.
#' * `ood_share`, only when `data` has `.ad_flag`, as `predict()` returns it
#'   with an applicability domain: the share of the measured rows that
#'   `predict()` flagged `"OOD"` (out of domain), whether or not it gave
#'   them a prediction. It is read over the rows with a measured value and a
#'   flag, and its `n` counts those rows. The other readings' `n` counts only
#'   the measured rows with a prediction, so under `abstain_ood = TRUE`,
#'   which leaves an out-of-domain row's prediction `NA`, the difference
#'   between the two counts is the rows `predict()` abstained on, when every
#'   row has a flag. The flag also falls on some samples that are like the
#'   training rows, at a rate set by the size of [fit()]'s calibration set:
#'   on average one in `m + 1` of them for a calibration set of `m` rows, up
#'   to 198 (3% at the default minimum of 30), and at most 1% from 99 rows
#'   on (see
#'   `.ad_flag` in [predict()][predict.horizons_fit]). For one fit the rate
#'   varies around that average, widely when the calibration set is small,
#'   so a share a few times the average is not on its own evidence that the
#'   samples are unlike the training rows.
#'
#' @param data A data frame of predictions, such as [predict()]'s output,
#'   with at least one row. A data frame grouped with `dplyr::group_by()` is
#'   scored group by group (Details).
#' @param truth The column of measured values, bare or quoted: a column of
#'   `source` when `source` is given, else of `data`. It must hold plain
#'   numbers.
#' @param estimate The column of predictions in `data`, bare or quoted.
#'   Default `".pred"`, [predict()]'s column. It must hold plain numbers.
#' @param source `NULL` (the default), when `data` holds the measured values;
#'   or the measured values to join: a data frame, or the path of a CSV file,
#'   read with `readr::read_csv()`, as [add_response()] reads one.
#' @param by `character`. The join key, used when `source` is given. Default
#'   `"sample_id"`. A named vector when the two tables name it differently:
#'   `c("sample_id" = "Lab_ID")`, where the name is the column in `data` and
#'   the value the column in `source`, as in [add_response()].
#' @param group `NULL` (the default), or the name of one column, of `data`
#'   or of `source`, to score by as well as over every row.
#'
#' @return A tibble with one row per reading and metric, led by the grouping
#'   columns when `data` is grouped:
#'   \describe{
#'     \item{config_id}{The configuration, present when `data` has a
#'       `config_id` column.}
#'     \item{group}{Character. `NA` for the reading over every row; the
#'       group's value, as text, for a reading of one group.}
#'     \item{.metric}{The metric, one of those above.}
#'     \item{.estimate}{Its value; `NA` when it cannot be computed (fewer
#'       than two pairs, a constant measured value for `ccc`, a mean
#'       measured value of 0 for `rrmse`, no row to count for `coverage` or
#'       `ood_share`).}
#'     \item{n}{Integer. The rows the reading counts, rows and not
#'       samples: the complete pairs for the first eight metrics; for
#'       `coverage`, the rows with a measured value and both bounds; for
#'       `ood_share`, the rows with a measured value and a flag, whether or
#'       not they have a prediction. So `n` can differ between the rows of
#'       one reading.}
#'   }
#'
#' @references
#' Bellon-Maurel, V., Fernandez-Ahumada, E., Palagos, B., Roger, J.-M., &
#' McBratney, A. (2010). Critical review of chemometric indicators commonly
#' used for assessing the quality of the prediction of soil attributes by NIR
#' spectroscopy. *TrAC Trends in Analytical Chemistry*, 29(9), 1073-1081.
#' \doi{10.1016/j.trac.2010.05.006}
#'
#' Kvålseth, T. O. (1985). Cautionary note about R². *The American
#' Statistician*, 39(4), 279-285. \doi{10.1080/00031305.1985.10479448}
#'
#' Lin, L. I.-K. (1989). A concordance correlation coefficient to evaluate
#' reproducibility. *Biometrics*, 45(1), 255-268. \doi{10.2307/2532051}
#'
#' Williams, P. C. (1987). Variables affecting near-infrared reflectance
#' spectroscopic analysis. In P. Williams & K. Norris (Eds.),
#' *Near-infrared technology in the agricultural and food industries*.
#' American Association of Cereal Chemists, St. Paul, MN.
#'
#' @seealso [predict()][predict.horizons_fit] for the predictions,
#'   [collect_metrics()][evaluation_accessors] for the readings `evaluate()`
#'   and `fit()` store, and [rpd()][horizons_metrics] for the package's
#'   metrics as yardstick metrics.
#'
#' @examples
#' predictions <- data.frame(sample_id = c("A", "B", "C", "D", "E"),
#'                           .pred     = c(1.2, 2.1, 2.8, 4.3, 5.2))
#'
#' lab <- data.frame(sample_id = c("A", "B", "C", "D"),
#'                   SOC       = c(1.0, 2.0, 3.1, 4.0),
#'                   layer     = c("top", "top", "sub", "sub"))
#'
#' # Measured values in a second table, joined on sample_id; E is not scored
#' score_predictions(predictions, truth = SOC, source = lab)
#'
#' # By layer, as well as over every sample
#' score_predictions(predictions, truth = SOC, source = lab, group = "layer")
#'
#' # Both columns in one table
#' joined <- merge(predictions, lab)
#' score_predictions(joined, truth = "SOC")
#'
#' \dontrun{
#' # Every fitted configuration, with its intervals and domain flags
#' predicted <- predict(fitted, new_spectra, config = "all")
#' score_predictions(predicted, truth = SOC, source = "lab_results.csv")
#' }
#'
#' @export
score_predictions <- function(data,
                              truth,
                              estimate = ".pred",
                              source   = NULL,
                              by       = "sample_id",
                              group    = NULL) {

  ## ---------------------------------------------------------------------------
  ## Step 1: The predictions and their columns
  ## ---------------------------------------------------------------------------

  check_arg(rlang::check_data_frame, data)

  if (nrow(data) == 0) abort_no_rows(arg = "data", what = "the predictions")

  check_arg(rlang::check_string, group, allow_null = TRUE)

  ## The dplyr groups of `data` -------------------------------------------------
  ### One set of readings per group, as yardstick's metrics give, with the
  ### grouping columns leading. Every column is read from the ungrouped
  ### table: dplyr::select() adds grouping columns back to what it selects.

  grouped_by <- dplyr::group_vars(data)
  group_keys <- if (length(grouped_by) > 0) dplyr::group_keys(data)
  group_rows <- if (length(grouped_by) > 0) dplyr::group_rows(data)
  data       <- dplyr::ungroup(data)

  clash <- intersect(grouped_by, c("group", ".metric", ".estimate", "n"))

  if (length(clash) > 0) {

    abort_horizons(c(
      "{.arg data} is grouped by {cli::qty(clash)}{?a column/columns} the output names {?its/their} own.",
      "x" = "Grouped by: {.field {clash}}.",
      "i" = "Rename {cli::qty(clash)}{?it/them} before grouping, as {.code dplyr::rename()} does."
    ), kind = "input")

  }

  estimate_col <- score_column(data, rlang::enquo(estimate), "estimate", "the prediction data")

  ## ---------------------------------------------------------------------------
  ## Step 2: The measured values, beside the predictions or joined to them
  ## ---------------------------------------------------------------------------

  if (is.null(source)) {

    truth_col <- score_column(data, rlang::enquo(truth), "truth", "the prediction data")
    check_group_column(group, data, NULL)

    scored <- data

  } else {

    measured  <- read_response_source(source)$data
    truth_col <- score_column(measured, rlang::enquo(truth), "truth", "the source data")

    ## Which column is meant would not be clear --------------------------------

    if (truth_col %in% names(data)) {

      abort_horizons(c(
        "{.arg truth} names a column of both the prediction data and the source data.",
        "x" = "Both hold {.field {truth_col}}.",
        "i" = "Rename or drop it in {.arg data} to score the source's, or leave {.arg source} {.code NULL} to score the one {.arg data} holds."
      ), kind = "input")

    }

    check_group_column(group, data, measured)

    ## The key: add_response()'s checks, joined many-to-one ------------------
    ### The source's key is unique; the predictions' may repeat, once per
    ### configuration or once per replicate scan, and each row is scored. The
    ### checks end on add_response()'s refusal of a join that matches nothing.

    keys <- check_join_keys(data, measured, by,
                            labels      = c(data = "prediction", source = "source"),
                            many_to_one = TRUE)

    ## A column the join does not keep ---------------------------------------
    ### Under a named `by`, the join keeps the prediction data's key column and
    ### drops the source's, so a `truth` or `group` naming it would be lost.

    dropped_key <- setdiff(keys$by_source, keys$by_data)
    names_key   <- c(truth = truth_col, group = group)
    names_key   <- names_key[names_key %in% dropped_key]

    if (length(names_key) > 0) {

      arg <- names(names_key)[[1]]

      abort_horizons(c(
        "{.arg {arg}} names {.field {dropped_key}}, the source's join column, which the join does not keep.",
        "i" = "The join matches {.field {dropped_key}} to {.field {keys$by_data}} in the prediction data and keeps only that column.",
        "i" = "Copy {.field {dropped_key}} to a column of its own in {.arg source}, and name that column."
      ), kind = "input")

    }

    ## Join the measured values onto every prediction -------------------------
    ### NA keys were refused above; na_matches = "never" states the same rule.

    from_source <- unique(c(keys$by_source, truth_col,
                            if (!is.null(group) && group %in% names(measured)) group))

    keyed <- data
    keyed[[keys$by_data]] <- keys$data_key

    scored <- dplyr::left_join(
      keyed,
      keys$source[, from_source, drop = FALSE],
      by         = stats::setNames(keys$by_source, keys$by_data),
      na_matches = "never"
    )

  }

  ## ---------------------------------------------------------------------------
  ## Step 3: The readings, one set per dplyr group or one over every row
  ## ---------------------------------------------------------------------------
  ## Within a dplyr group, the readings are what the ungrouped call gives on
  ## its rows: one per configuration, each over every row and then per group.

  intervals <- if (all(c(".pred_lower", ".pred_upper") %in% names(scored))) {
    tibble::tibble(.pred_lower     = scored$.pred_lower,
                   .pred_upper     = scored$.pred_upper,
                   .interval_width = scored$.pred_upper - scored$.pred_lower)
  }

  if (is.null(group_keys)) {

    return(score_units(scored, seq_len(nrow(scored)), truth_col, estimate_col, group, intervals))

  }

  per_group <- lapply(seq_len(nrow(group_keys)), function(i) {

    readings <- score_units(scored, group_rows[[i]], truth_col, estimate_col, group, intervals)

    ### A config_id grouping is the split score_units() already makes, so the
    ### column is carried once, where the grouping puts it
    if ("config_id" %in% grouped_by) readings$config_id <- NULL

    dplyr::bind_cols(group_keys[rep(i, nrow(readings)), , drop = FALSE], readings)

  })

  dplyr::bind_rows(per_group)

}


## ---------------------------------------------------------------------------
## Helpers
## ---------------------------------------------------------------------------

#' The readings of some rows: per configuration, over every row and per group
#'
#' @description
#' One unit per `config_id` among `rows` (in order of first appearance), or
#' one when the table has no such column. Within each, the reading over every
#' row (`group` `NA`), then, when `group` is given, one per value of that
#' column among the unit's rows: a factor's in its level order, any other's
#' in radix (byte) order. A row whose group is `NA` is in the first reading
#' only.
#'
#' @param scored The predictions with the measured values beside them.
#' @param rows Integer. The rows of `scored` to read.
#' @param truth_col,estimate_col Character(1). The two columns.
#' @param group `NULL`, or Character(1), the column to score by.
#' @param intervals `NULL`, or the interval columns of every row of `scored`
#'   (`score_reading()`'s `intervals`).
#' @return A tibble: `config_id` when `scored` has one, `group`, `.metric`,
#'   `.estimate` and `n`. With no rows, one reading, every value `NA` and
#'   `n` 0, its `config_id` `NA`.
#' @keywords internal
#' @noRd
score_units <- function(scored, rows, truth_col, estimate_col, group, intervals) {

  ### No rows (a dplyr group kept empty by .drop = FALSE) give one reading,
  ### all NA, as yardstick gives an empty group
  has_config <- "config_id" %in% names(scored)
  configs    <- if (has_config && length(rows) > 0) unique(scored$config_id[rows]) else NA
  unit_of    <- if (has_config) match(scored$config_id[rows], configs) else rep(1L, length(rows))

  readings <- lapply(seq_along(configs), function(i) {

    unit_rows <- rows[unit_of == i]

    ### The reading over every row, then one per group present in the unit
    group_rows <- list(unit_rows)
    group_vals <- NA_character_

    if (!is.null(group)) {

      values       <- scored[[group]][unit_rows]
      ### In radix (byte) order, as the package orders ids: the same in every locale
      group_levels <- if (is.factor(values)) {
        levels(droplevels(values))
      } else {
        sort(unique(values[!is.na(values)]), method = "radix")
      }

      group_rows <- c(group_rows, lapply(group_levels, function(level) {
        unit_rows[!is.na(values) & values == level]
      }))
      group_vals <- c(group_vals, as.character(group_levels))

    }

    unit_readings <- lapply(seq_along(group_rows), function(j) {

      rows_j  <- group_rows[[j]]
      reading <- score_reading(
        truth     = scored[[truth_col]][rows_j],
        estimate  = scored[[estimate_col]][rows_j],
        intervals = if (!is.null(intervals)) intervals[rows_j, , drop = FALSE],
        ad_flag   = if (".ad_flag" %in% names(scored)) scored$.ad_flag[rows_j]
      )

      tibble::add_column(reading, group = group_vals[[j]], .before = 1)

    })

    unit <- dplyr::bind_rows(unit_readings)

    if (has_config) unit <- tibble::add_column(unit, config_id = configs[[i]], .before = 1)

    unit

  })

  dplyr::bind_rows(readings)

}

#' The one column an argument names, holding plain numbers
#'
#' @description
#' Resolves `truth` or `estimate` as yardstick does, a bare or quoted column
#' name through `dplyr::select()`, and refuses, as input errors: no column
#' given; a name that selects no column, or more than one; a column that is
#' not numeric; and numbers carrying a class (`check_plain_numbers()`).
#'
#' @param table The table the column belongs to.
#' @param quo The argument, quoted with [rlang::enquo()].
#' @param arg Character(1). The argument's name.
#' @param side Character(1). The table, as the message names it ("the
#'   prediction data").
#' @param call The frame the refusals report: the verb's.
#' @return Character(1), the column's name.
#' @keywords internal
#' @noRd
score_column <- function(table, quo, arg, side, call = rlang::caller_env()) {

  if (rlang::quo_is_missing(quo)) {

    abort_horizons("{.arg {arg}} is absent but must be supplied.", kind = "input", call = call)

  }

  label  <- rlang::as_label(quo)
  chosen <- rlang::try_fetch(names(dplyr::select(table, !!quo)), error = function(e) NULL)

  if (length(chosen) != 1) {

    abort_horizons(c(
      "{.arg {arg}} must name one column of {side}.",
      "x" = if (is.null(chosen)) "{.code {label}} is not one of its columns." else "{.code {label}} selects {length(chosen)} columns.",
      "i" = "Its columns: {.field {names(table)}}."
    ), kind = "input", call = call)

  }

  column <- table[[chosen]]

  if (!is.numeric(column)) {

    abort_horizons(c(
      "{.arg {arg}} must name a column of numbers.",
      "x" = "{.field {chosen}} is {.obj_type_friendly {column}}."
    ), kind = "input", call = call)

  }

  check_plain_numbers(table, chosen, "Scored columns", call = call)

  chosen

}

#' Refuse a group column that is not in exactly one table
#'
#' @param group `NULL` or Character(1), the argument.
#' @param data The predictions.
#' @param measured The table of measured values, or `NULL` when there is none.
#' @param call The frame the refusals report: the verb's.
#' @return `NULL`, invisibly, when `group` is `NULL` or names a column of one
#'   table.
#' @keywords internal
#' @noRd
check_group_column <- function(group, data, measured, call = rlang::caller_env()) {

  if (is.null(group)) return(invisible(NULL))

  in_data     <- group %in% names(data)
  in_measured <- !is.null(measured) && group %in% names(measured)

  if (in_data && in_measured) {

    abort_horizons(c(
      "{.arg group} names a column of both the prediction data and the source data.",
      "x" = "Both hold {.field {group}}.",
      "i" = "Rename or drop it in one of them."
    ), kind = "input", call = call)

  }

  if (!in_data && !in_measured) {

    abort_horizons(c(
      if (is.null(measured)) {
        "{.arg group} must name a column of the prediction data."
      } else {
        "{.arg group} must name a column of the prediction data or the source data."
      },
      "x" = "{.field {group}} is not one of {if (is.null(measured)) 'its' else 'their'} columns."
    ), kind = "input", call = call)

  }

  invisible(NULL)

}

#' Score one reading: the stored metrics, the bias and the RPIQ, and the
#' coverage and out-of-domain share when their columns exist
#'
#' @description
#' The six metrics of `METRICS` come from [compute_original_scale_metrics()],
#' the scorer of every stored test and training reading, so a reading here
#' equals the stored one on the same pairs. The bias and the RPIQ are scored
#' on the same complete pairs, `NA` below two as the six are. The coverage
#' is `interval_coverage()`'s, over the rows with a measured value and both
#' bounds; the out-of-domain share is over the rows with a measured value
#' and a flag, whether or not they have a prediction, so it counts the rows
#' `predict()` abstained on.
#'
#' @param truth,estimate Numeric. The measured values and the predictions.
#' @param intervals `NULL`, or a tibble of `.pred_lower`, `.pred_upper` and
#'   `.interval_width`, aligned to `truth`.
#' @param ad_flag `NULL`, or the `.ad_flag` values, aligned to `truth`.
#' @return A tibble of `.metric`, `.estimate` and `n` (integer), one row per
#'   metric, in the order the help page lists them.
#' @keywords internal
#' @noRd
score_reading <- function(truth, estimate, intervals = NULL, ad_flag = NULL) {

  stored   <- compute_original_scale_metrics(truth, estimate)
  complete <- stats::complete.cases(truth, estimate)
  n_pairs  <- sum(complete)
  scorable <- n_pairs >= 2

  ### The bias is prediction minus measurement; yardstick's msd is the reverse
  bias <- if (scorable) mean(estimate[complete] - truth[complete]) else NA_real_
  rpiq <- if (scorable) yardstick::rpiq_vec(truth[complete], estimate[complete]) else NA_real_

  reading <- tibble::tibble(
    .metric   = c(stored$.metric, "bias", "rpiq"),
    .estimate = c(stored$.estimate, bias, rpiq),
    n         = as.integer(c(stored$n, n_pairs, n_pairs))
  )

  if (!is.null(intervals)) {

    covered <- interval_coverage(truth, intervals)

    reading <- tibble::add_row(reading, .metric = "coverage",
                               .estimate = covered$test_coverage,
                               n         = as.integer(covered$n_test))

  }

  if (!is.null(ad_flag)) {

    ### Measured rows, predicted or not: under abstain_ood = TRUE an
    ### out-of-domain row's prediction is NA, and it still counts here
    flagged <- !is.na(truth) & !is.na(ad_flag)

    reading <- tibble::add_row(reading, .metric = "ood_share",
                               .estimate = if (any(flagged)) mean(ad_flag[flagged] == "OOD") else NA_real_,
                               n         = sum(flagged))

  }

  reading

}
