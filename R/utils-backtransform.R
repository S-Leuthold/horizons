#' Back-transform Predictions to Original Scale
#'
#' @description
#' Inverts response transformations applied by `step_log(offset = 1)` or
#' `step_sqrt()` during recipe preprocessing. This is the single source of
#' truth for back-transformation logic in horizons.
#'
#' **Important:** `step_log(offset = 1)` computes `log(x + 1)`, so the correct
#' inverse is `exp(x) - 1`, NOT `exp(x)`. Similarly, `step_log(base = 10,
#' offset = 1)` computes `log10(x + 1)`, so the inverse is `10^x - 1`.
#'
#' Original-scale output is clamped to `outcome_range` for every
#' transformation, including `"none"`. The range is the outcome's physical
#' range, set by [configure()]; its default, `c(0, Inf)`, is the non-negative
#' floor the package has always applied, which is a physical constraint only
#' for non-negative properties. A signed property (δ13C, say) is configured
#' with `outcome_range = c(-Inf, Inf)` and is not floored at all (#76).
#' Clamping here means the evaluation, OOF and calibration paths score the
#' same predictions a deployed model would serve, rather than a vector that
#' differs from it wherever a model extrapolated past the range (#53). The
#' response bound is a different thing ([apply_response_bound()]): applied
#' to the point predictions `predict()` serves and to the stored test-set
#' and training-set metrics, which score what it serves, and never to a
#' cross-validated score, because the ranking must see raw upper-tail
#' behavior.
#'
#' A negative value on the square-root scale is set to 0 before squaring, so
#' it cannot square into a wrong positive. That is correctness, not a
#' departure from what was asked, so it is silent, as the clamp is.
#'
#' @param predictions Numeric vector of predictions on the transformed scale.
#' @param transformation Character: "none", "log", "sqrt", or "log10".
#' @param outcome_range Numeric length-2 vector, lower < upper, either end
#'   possibly infinite: the outcome's physical range, which every
#'   original-scale value is clamped to. A `-Inf` lower bound applies no
#'   floor and an `Inf` upper bound no cap. Default `DEFAULT_OUTCOME_RANGE`,
#'   `c(0, Inf)`, the non-negative floor.
#'
#' @return Numeric vector on the original response scale, clamped to
#'   `outcome_range`.
#' @keywords internal
back_transform_predictions <- function(predictions, transformation,
                                       outcome_range = DEFAULT_OUTCOME_RANGE) {

  if (is.null(predictions) || length(predictions) == 0) return(predictions)

  ### outcome_range and transformation come from outcome_range_setting() and
  ### the configuration grid, which every verb's door validator has checked.

  transformation <- tolower(as.character(transformation))

  out <- switch(transformation,

    "none" = predictions,

    "log" = exp(predictions) - 1,

    "sqrt" = {

      ## A negative value on the sqrt scale would square into an impossible
      ## positive original value (-3 -> +9), so it is set to 0 first.
      neg <- predictions < 0 & !is.na(predictions)

      predictions[neg] <- 0

      predictions^2

    },

    "log10" = 10^predictions - 1,

    ## Default: the door validators refuse a transformation outside
    ## VALID_TRANSFORMATIONS (#234), so reaching here is a bug. Serving the
    ## predictions untransformed would be silently wrong.
    abort_horizons(
      "{.arg transformation} {.val {transformation}} is not one horizons back-transforms.",
      kind = "internal"
    )

  )

  ## Physical range: a value outside the outcome's range is not a model
  ## behavior worth scoring or serving. The default range is non-negative,
  ## the floor #53 applied; a signed property configures a range with no
  ## floor (#76). Applied uniformly after the switch so every transform
  ## (including "none") is covered, and
  ## applied here rather than at each caller so evaluation scores exactly what
  ## predict() serves (#53). The sqrt clamp above is a different thing: it
  ## prevents a negative sqrt-scale value from squaring into a wrong positive.
  clamp_to_outcome_range(out, outcome_range)

}

## ---------------------------------------------------------------------------
## apply_response_bound
## ---------------------------------------------------------------------------

#' Winsorize Predictions to the Deploy-Time Response Upper Bound
#'
#' @description
#' The guardrail `predict()` applies to the point predictions it serves: each
#' configuration's in `predict_one_config()`, and the combined output in
#' `predict.horizons_ensemble()`; and the verbs apply it to the predictions
#' every stored test-set and training-set metric is scored on
#' (`score_set()`), so a stored reading describes what `predict()` serves.
#' Values above `upper_bound` are clamped to it; `upper_bound = NULL` is a
#' no-op. Silent itself: it returns which values it clamped, and `predict()`
#' reports them once per call, in one `horizons_warning_applicability`
#' naming the samples, as the verbs report the counts they stored.
#'
#' @param values Numeric vector, original response scale.
#' @param upper_bound Single finite numeric (negative for a signed outcome
#'   whose training values are all negative), or NULL (no clamp).
#' @return List: `values`, winsorized to `upper_bound` where it was exceeded,
#'   and `over`, a logical vector marking the values that were.
#' @keywords internal
apply_response_bound <- function(values, upper_bound) {

  if (is.null(upper_bound)) {

    return(list(values = values, over = rep(FALSE, length(values))))

  }

  over <- !is.na(values) & values > upper_bound

  values[over] <- upper_bound

  list(values = values, over = over)

}

#' The response bound a fitted object serves and scores under
#'
#' @description
#' The one reader of the setting `fit()` was run with
#' (`control_horizons(response_bound = )`), which `predict()` and the
#' ensemble follow, so the stored metrics are scored as `predict()` serves:
#' `models$response_bound` when the setting is on, `NULL` (no bound) when it
#' is off. A fit whose recorded control lacks the field (one made before it
#' existed) applies the bound. Given `evaluation` as the slot, the same
#' rule reads the bound `evaluate()`'s readings were scored under, which it
#' records whether or not it applied it.
#'
#' @param object A `horizons_fit`.
#' @param slot The slot whose bound and setting are read: `object$models`
#'   (the default) or `object$evaluation`.
#' @return Single numeric, or `NULL`.
#' @keywords internal
#' @noRd
served_response_bound <- function(object, slot = object$models) {

  control <- if (is.list(slot$control)) slot$control

  if (!isFALSE(control$response_bound)) slot$response_bound

}

## ---------------------------------------------------------------------------
## clamp_to_outcome_range
## ---------------------------------------------------------------------------

#' Clamp Predictions or Interval Bounds to the Outcome's Physical Range
#'
#' @description
#' The one clamp every scoring and serving path applies (#76): values below
#' the lower bound of `outcome_range` are raised to it, values above the upper
#' bound lowered to it, and `NA`s pass through. An infinite end clamps
#' nothing, so the default range, `c(0, Inf)`, is the zero floor the package
#' applied before the range existed, and `c(-Inf, Inf)` leaves a signed
#' property untouched.
#'
#' This is the physical constraint, applied silently and everywhere. The
#' response bound ([apply_response_bound()]) is a different thing: a
#' guardrail against blow-ups, applied to served point predictions and the
#' stored test-set and training-set metrics, and reported with a warning.
#'
#' @param x Numeric vector, original response scale.
#' @param outcome_range Numeric length-2 vector from
#'   [outcome_range_setting()]. Default `DEFAULT_OUTCOME_RANGE`.
#' @return `x`, clamped to `outcome_range`.
#' @keywords internal
#' @noRd
clamp_to_outcome_range <- function(x, outcome_range = DEFAULT_OUTCOME_RANGE) {

  x[!is.na(x) & x < outcome_range[1]] <- outcome_range[1]
  x[!is.na(x) & x > outcome_range[2]] <- outcome_range[2]
  x

}

## ---------------------------------------------------------------------------
## compute_response_bound
## ---------------------------------------------------------------------------

#' The Deploy-Time Response Bound for a Set of Training Outcomes
#'
#' @description
#' `fit()` stores this bound, and `predict()` winsorizes served point
#' predictions to it. It lies strictly above the training maximum whatever
#' the outcome's sign:
#'
#' `bound = max + (RESPONSE_BOUND_MARGIN - 1) * (max - anchor)`
#'
#' where the anchor is the lower bound of `outcome_range` when that bound is
#' finite, and the training minimum when it is `-Inf`. The bound therefore
#' allows half the span from the anchor to the maximum above the maximum.
#' Under the default range the anchor is 0 and the bound is `max * 1.5`,
#' identical to the double for every normal double (`0.5 * max` is then
#' exact, so both expressions round the same real number once), so objects
#' and tests pinned to the old formula are unchanged. The
#' old formula itself was wrong for a signed outcome: at a negative maximum
#' `max * 1.5` lies below the maximum, and at a zero maximum it is zero. A
#' finite upper bound of `outcome_range` caps the result, since nothing above
#' it is served anyway.
#'
#' @param y Numeric vector of training outcomes; `NA`s are dropped.
#' @param outcome_range Numeric length-2 vector. Default
#'   `DEFAULT_OUTCOME_RANGE`.
#' @return Single numeric: the bound.
#' @keywords internal
#' @noRd
compute_response_bound <- function(y, outcome_range = DEFAULT_OUTCOME_RANGE) {

  y      <- y[!is.na(y)]
  top    <- max(y)
  anchor <- if (is.finite(outcome_range[1])) outcome_range[1] else min(y)

  min(top + (RESPONSE_BOUND_MARGIN - 1) * (top - anchor), outcome_range[2])

}

## ---------------------------------------------------------------------------
## compute_original_scale_metrics
## ---------------------------------------------------------------------------

#' Compute Every Metric on the Original Response Scale
#'
#' @description
#' After back-transforming predictions, compute the full metric set used in
#' `evaluation$results`. This is the canonical metric computation point —
#' called once per config after last_fit + back-transform.
#'
#' A metric undefined on the rows it is given is `NA`, and the run goes on:
#' with fewer than two complete pairs every metric is, so all of them come
#' back `NA` rather than as an empty table, and the caller records why.
#'
#' @param truth Numeric vector of observed values (original scale).
#' @param estimate Numeric vector of predicted values (back-transformed).
#'
#' @return Tibble with one row per metric of `METRICS`, in its order (`rmse`,
#'   `rrmse`, `rsq_trad`, `ccc`, `rpd`, `mae`), and the columns `.metric`,
#'   `.estimator`, `.estimate` and `n`, the complete pairs the metrics were
#'   scored on. Every `.estimate` is `NA` when `n` is below 2.
#' @keywords internal
compute_original_scale_metrics <- function(truth, estimate) {

  ## Drop NA pairs --------------------------------------------------------

  metric_data <- tibble::tibble(
    truth    = truth,
    estimate = estimate
  )

  metric_data <- metric_data[stats::complete.cases(metric_data), ]
  n_pairs     <- nrow(metric_data)

  if (n_pairs < 2) {

    return(tibble::tibble(
      .metric    = names(METRICS),
      .estimator = "standard",
      .estimate  = NA_real_,
      n          = n_pairs
    ))

  }

  ## Compute every metric, in METRICS' order -------------------------------

  ### The tuning metric set, with nothing to back-transform or clamp, since
  ### the estimate already is on the original scale: one registry of the
  ### metrics' functions, so tuning and the test set score alike
  metric_fn <- tuning_metric_set("none", outcome_range = c(-Inf, Inf))

  scored   <- metric_fn(metric_data, truth = truth, estimate = estimate)
  scored$n <- n_pairs

  scored

}

#' Score a set of predictions as the verbs store them
#'
#' @description
#' The one scorer of every stored test-set and training-set reading:
#' `evaluate()`'s, `fit()`'s and the ensemble's. The predictions arrive
#' back-transformed and clamped to `outcome_range`; the response bound is
#' applied to them as `predict()` applies it ([apply_response_bound()]), and
#' the metrics are those of the bounded values, so a stored reading is a
#' reading of what `predict()` delivers. Cross-validated readings are not
#' scored here: the search ranks on them, clamped to `outcome_range` only.
#'
#' @param truth Numeric. The observed values, original scale.
#' @param estimate Numeric. The predictions, back-transformed and clamped to
#'   `outcome_range`.
#' @param bound Single numeric, the response bound, or `NULL` when it is not
#'   applied.
#' @return List: `metrics` ([compute_original_scale_metrics()] of the
#'   bounded predictions), `n_bounded` (the predictions the bound changed,
#'   an integer, `NA` when `bound` is `NULL`), `pred` (the bounded
#'   predictions), `pred_unbounded` (`estimate`), `bound` (the bound applied,
#'   or `NULL`) and `over` (a logical vector marking the predictions it
#'   changed), so what is said of the set ([score_lines()]) reads the score
#'   alone.
#' @keywords internal
#' @noRd
score_set <- function(truth, estimate, bound = NULL) {

  bounded <- apply_response_bound(estimate, bound)

  list(
    metrics        = compute_original_scale_metrics(truth, bounded$values),
    n_bounded      = if (is.null(bound)) NA_integer_ else sum(bounded$over),
    pred           = bounded$values,
    pred_unbounded = estimate,
    bound          = bound,
    over           = bounded$over
  )

}

#' Predict a set of rows, back-transform the predictions and score them
#'
#' @description
#' One reading of a set as the verbs store it: the workflow predicts the
#' rows, the predictions are back-transformed and clamped to
#' `outcome_range` ([back_transform_predictions()]), as `predict()` does,
#' and [score_set()] scores them under the bound. Each step runs as the
#' unit's step of the set's name (`test_predict`, `test_back_transform` and
#' `test_metrics`, or the `train_` ones), so a failure names the step and
#' the set.
#'
#' @param workflow A fitted workflow.
#' @param rows The rows to predict, raw (not through the recipe), holding
#'   the outcome.
#' @param set Character(1). `"test"` or `"train"`.
#' @param outcome_col Character(1). The outcome column.
#' @param transformation Character(1). The response transformation.
#' @param outcome_range Numeric length-2 vector. The outcome's range.
#' @param bound Single numeric, or `NULL`. The response bound applied.
#' @return The score ([score_set()]).
#' @keywords internal
#' @noRd
score_rows <- function(workflow, rows, set, outcome_col, transformation, outcome_range, bound) {

  pred <- unit_step(paste0(set, "_predict"), stats::predict(workflow, new_data = rows)$.pred)

  ## Scored against the rows' outcomes, and kept beside their ids, by
  ## position: a recipe step that drops rows at bake would shorten the
  ## predictions, and a single value would be recycled across every row
  words <- set_words(set)$noun
  check_rows_aligned(paste0("The ", words, " predictions"), paste0("the ", words, " rows"),
                     n = length(pred), n_expected = nrow(rows))

  pred <- unit_step(paste0(set, "_back_transform"), back_transform_predictions(
    pred, transformation, outcome_range = outcome_range
  ))

  unit_step(paste0(set, "_metrics"), score_set(rows[[outcome_col]], pred, bound))

}

#' What a scored set says about itself
#'
#' @description
#' The lines a stored reading carries: how many predictions the response
#' bound changed ([bounded_note()]) and, with the bound off, why its metrics
#' are not finite ([metrics_not_finite_reason()]). `evaluate()` and `fit()`
#' write them as their units' notes, and the ensemble to its `warnings`,
#' naming whose predictions they were.
#'
#' @param score From [score_set()].
#' @param set Character(1). `"test"` or `"train"`.
#' @param whose `NULL`, or Character(1) naming whose predictions they were,
#'   in the possessive (`"the ensemble's"`).
#' @return Character, or `NULL` when there is nothing to say.
#' @keywords internal
#' @noRd
score_lines <- function(score, set, whose = NULL) {

  c(bounded_note(score, set, whose), metrics_not_finite_reason(score, set, whose))

}

#' The words a note uses for a scored set
#'
#' @param set Character(1). `"test"` or `"train"`.
#' @return List: `noun` (`"test"`, `"training"`) and `metrics` (`"test-set"`,
#'   `"training-set"`).
#' @keywords internal
#' @noRd
set_words <- function(set) {

  switch(set,
         test  = list(noun = "test", metrics = "test-set"),
         train = list(noun = "training", metrics = "training-set"))

}

#' The note on a scored set's predictions the response bound changed
#'
#' @description
#' A unit writes it where a count is above zero, so the tree shows it under
#' the configuration or member, and it says the largest value the bound
#' replaced, which only the unit holds (`evaluate()` stores no
#' predictions). The ensemble, which keeps its own and its members' lines
#' in one list, names whose predictions they were.
#'
#' @param score From [score_set()], which holds the bound it applied and the
#'   predictions it changed.
#' @param set Character(1). `"test"` or `"train"`.
#' @param whose `NULL`, or Character(1) naming whose predictions they were,
#'   in the possessive (`"the ensemble's"`).
#' @return Character(1), or `NULL` when the bound changed nothing or was not
#'   applied.
#' @keywords internal
#' @noRd
bounded_note <- function(score, set, whose = NULL) {

  n <- score$n_bounded

  if (is.na(n) || n == 0L) return(NULL)

  bound   <- score$bound
  largest <- max(score$pred_unbounded[score$over])
  noun    <- set_words(set)$noun
  counted <- if (is.null(whose)) {
    paste0(n, " ", noun, " prediction", if (n != 1L) "s")
  } else {
    paste0(n, " of ", whose, " ", noun, " predictions")
  }

  paste0(counted, " ", if (n == 1L) "was" else "were",
         " above the response upper bound (", round(bound, 2), ") and scored at it; the largest was ",
         round(largest, 2), ".")

}

#' The stored readings the response bound changed, by unit and set
#'
#' @param tables The results tables of either slot.
#' @return Tibble with `config_id`, `set` (`"test"` or `"train"`) and `n`,
#'   one row per pooled reading whose count is above zero, in the tables'
#'   order.
#' @keywords internal
#' @noRd
bounded_counts <- function(tables) {

  m <- tables$metrics
  m <- m[m$set %in% c("test", "train") & is.na(m$group) & m$.metric == names(METRICS)[1] &
           !is.na(m$n_bounded) & m$n_bounded > 0L, , drop = FALSE]

  tibble::tibble(config_id = m$config_id, set = m$set, n = m$n_bounded)

}

#' The ensemble's stored test readings the response bound changed
#'
#' @param ensemble The `ensemble` slot, from [build_ensemble_contract()].
#' @return List: `combined`, the count on the ensemble's own readings (0 when
#'   the bound was not applied), and `members`, shaped as [bounded_counts()]'s
#'   return, one row per member whose count is above zero.
#' @keywords internal
#' @noRd
ensemble_bounded_counts <- function(ensemble) {

  combined <- ensemble$metrics$n_bounded[1]
  mm       <- ensemble$member_metrics
  mm       <- mm[mm$.metric == names(METRICS)[1] & !is.na(mm$n_bounded) & mm$n_bounded > 0L, , drop = FALSE]

  list(combined = if (is.na(combined)) 0L else combined,
       members  = tibble::tibble(config_id = mm$config_id, set = rep("test", nrow(mm)), n = mm$n_bounded))

}

#' Say once how many stored predictions the response bound changed
#'
#' @description
#' One `horizons_warning_applicability` a call, as `predict()` says it of
#' what it serves ([log_winsorized()]): the count, the bound, the counts by
#' unit for each set, and the setting that turns the bound off. The log
#' writes one warning per topic a call, so in a call that raises another
#' applicability warning these lines join it. The largest value the bound
#' replaced is in each unit's note ([bounded_note()]). An ensemble's
#' combined predictions are counted apart from its members', and its setting
#' is the fit's, which `ensemble()` follows.
#'
#' @param collector The verb's collector.
#' @param counts From [bounded_counts()] (resumed units' included), or the
#'   ensemble's members' ([ensemble_bounded_counts()]).
#' @param bound Single numeric, the bound recorded.
#' @param verb Character(1). `"evaluate"`, `"fit"` or `"ensemble"`.
#' @param unit Character(1). `"configuration"` or `"member"`.
#' @param combined Integer(1). The ensemble's combined test predictions the
#'   bound changed; 0 for the other verbs.
#' @return `collector`, invisibly.
#' @keywords internal
#' @noRd
log_bounded <- function(collector, counts, bound, verb, unit, combined = 0L) {

  total <- sum(counts$n) + combined

  if (total == 0) return(invisible(collector))

  by    <- function(set) {
    rows <- counts[counts$set == set, , drop = FALSE]
    if (nrow(rows) > 0) paste0('"', rows$config_id, '" ', rows$n, collapse = ", ")
  }
  test  <- by("test")
  train <- by("train")

  setting <- if (verb == "ensemble") {
    "{.fn fit} run with {.code control_horizons(response_bound = FALSE)} scores and predicts without the bound, and the ensemble follows it."
  } else {
    "{.code control_horizons(response_bound = FALSE)} scores and predicts without the bound."
  }

  log_warning(collector, "applicability", c(
    "{total} prediction{?s} scored by {.fn {verb}} {cli::qty(total)}{?was/were} above the response upper bound ({round(bound, 2)}) and scored at it.",
    "i" = if (combined > 0) "The ensemble's combined test predictions: {combined}.",
    "i" = if (!is.null(test)) "Test predictions, by {unit}: {test}.",
    "i" = if (!is.null(train)) "Training predictions, by {unit}: {train}.",
    "i" = setting
  ), ids = unique(counts$config_id), n = total)

}

#' The tree's line on the predictions the response bound changed
#'
#' @param total Integer(1). The stored predictions the bound changed.
#' @param bound Single numeric, the bound recorded.
#' @return Character(1), or `NULL` when it changed none.
#' @keywords internal
#' @noRd
bounded_tree_line <- function(total, bound) {

  if (total == 0) return(NULL)

  paste0(total, " stored prediction", if (total != 1) "s", " scored at the response upper bound (",
         round(bound, 2), ")")

}

#' Why a scored set's metrics are not finite
#'
#' @description
#' With the response bound off, a back-transformed prediction that overflows
#' (a log-scale prediction past what `exp()` can represent) is infinite, and
#' the metrics scored on it are not finite. The reason is the cross-validated
#' note's ([incomplete_note()]): the overflowed back-transform, with no
#' instruction. With the bound on the prediction is bounded and this never
#' fires.
#'
#' @param score From [score_set()].
#' @param set Character(1). `"test"` or `"train"`.
#' @param whose `NULL`, or Character(1) naming whose metrics they are, in
#'   the possessive (`"the ensemble's"`), as [bounded_note()] takes it.
#' @return Character(1), or `NULL` when no scored prediction is infinite.
#' @keywords internal
#' @noRd
metrics_not_finite_reason <- function(score, set, whose = NULL) {

  if (!any(is.infinite(score$pred))) return(NULL)

  subject <- if (is.null(whose)) "The" else paste0(toupper(substr(whose, 1, 1)), substring(whose, 2))

  paste0(subject, " ", set_words(set)$metrics, " metrics are not finite: a back-transformed prediction overflowed.")

}

#' Why a configuration's or member's test-set metrics are NA
#'
#' @param metrics The test set's table from [compute_original_scale_metrics()].
#' @return Character(1) for its warnings, or `NULL` when the metrics were
#'   computed.
#' @keywords internal
#' @noRd
metrics_na_reason <- function(metrics) {

  n <- metrics$n[1]

  if (n >= 2) return(NULL)

  paste0("The test-set metrics are NA: ", n, " test row",
         if (n == 1) " has" else "s have",
         " both an observed value and a prediction, and they need two.")

}
