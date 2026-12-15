# Weighted-average meta-learner for the ensemble() verb
#
# The simplest of the three engines, and the one that proves the contract
# end to end: it derives per-member weights from the out-of-fold matrix, asks
# each member to predict the held-out Split-F test set, combines those by the
# weights, and packs the unified ensemble contract. No tuning, no meta-model —
# just inverse-RMSE (or equal) weighting. Built first precisely because it
# exercises every part of the contract with the least machinery.

## ---------------------------------------------------------------------------
## fit_ensemble_weighted()
## ---------------------------------------------------------------------------

#' Fit a Weighted-Average Ensemble
#'
#' @description
#' Combines member predictions by a fixed weighted average. With
#' `optimize = TRUE` (default) weights are proportional to inverse out-of-fold
#' RMSE, so more accurate members contribute more; with `optimize = FALSE`
#' every member is weighted equally (a plain average — the honest no-tuning
#' baseline).
#'
#' The weights come from the out-of-fold matrix, but the reported `test_F`
#' predictions come from each member predicting the held-out set fresh (via
#' `predict_one_config()`, which predicts once and back-transforms once) and
#' then being combined, over the test rows every member could use. This keeps
#' the evaluation honest: weights are learned on OOF data, performance is
#' measured on data no member saw.
#'
#' @param object A `horizons_fit` object.
#' @param members Character vector of member `config_id`s (from
#'   [gather_members()]).
#' @param oof The out-of-fold matrix list from [build_oof_matrix()].
#' @param rank_metric Character. Metric the object was ranked by (for the
#'   improvement comparison).
#' @param optimize Logical. Inverse-RMSE weighting (`TRUE`) or equal weights
#'   (`FALSE`). Default `TRUE`.
#' @param seed Integer. The run's seed, recorded on the contract (the engine
#'   itself is deterministic); ensemble UQ derives its calibration partition
#'   from it.
#' @param call The frame a member's failure to predict the test rows reports
#'   (`ensemble()`'s).
#'
#' @return The ensemble contract list from [build_ensemble_contract()], with
#'   what the run recorded as attributes (`with_run_records()`). Runs inside
#'   `ensemble()`'s meta-learner unit, each step labeled.
#'
#' @keywords internal
#' @importFrom rlang .data
fit_ensemble_weighted <- function(object,
                                  members,
                                  oof,
                                  rank_metric,
                                  optimize = TRUE,
                                  seed,
                                  call     = rlang::caller_env()) {

  started <- Sys.time()

  ## -------------------------------------------------------------------------
  ## Step 1: Derive weights from the out-of-fold matrix
  ## -------------------------------------------------------------------------

  ## Shared with ensemble UQ's per-fold calibration pass, which re-derives
  ## weights inside each fold's analysis set by the same rule.
  weights <- unit_step("member_weights", derive_member_weights(
    predictors = oof$predictors,
    truth      = oof$truth,
    members    = oof$members,
    optimize   = optimize
  ))

  raw_weights <- weights$coef

  ## -------------------------------------------------------------------------
  ## Step 2: Combined out-of-fold predictions
  ## -------------------------------------------------------------------------

  ## Weighted combination of the OOF member predictions, stored as
  ## ensemble$oof_predictions for inspection. Neither the point predictions
  ## nor ensemble UQ use them: fit_ensemble_uq() calibrates on a fresh
  ## partition of the members' CV predictions.

  oof_mat        <- as.matrix(oof$predictors[, paste0("member_", oof$members)])
  oof_combined   <- as.numeric(oof_mat %*% raw_weights)

  ## Combined predictions are clamped to the outcome's range, as every served
  ## prediction is (#76); a floor at 0 under the default range.
  outcome_range <- outcome_range_setting(object)

  oof_pred <- tibble::tibble(
    .row  = oof$row,
    .pred = clamp_to_outcome_range(oof_combined, outcome_range),
    truth = oof$truth
  )

  ## -------------------------------------------------------------------------
  ## Step 3: Members predict the held-out test set, then combine
  ## -------------------------------------------------------------------------

  ## Each member predicts the held-out Split-F test set (shared helper).
  member_pred <- unit_step("test_predict", predict_members_on_test(object, members, call = call))

  ## The rows every member could use, as predict() combines them; the members
  ## are scored on the same rows
  usable <- unit_step("combine", usable_member_rows(member_pred))

  ## Combine per-member test_F predictions by the weights, sample-aligned.
  ensemble_pred <- unit_step("combine", usable |>
    dplyr::left_join(weights, by = c("config_id" = "member")) |>
    dplyr::group_by(.data$sample_id) |>
    dplyr::summarise(
      .pred = sum(.data$.pred * .data$coef),
      truth = dplyr::first(.data$truth),
      .groups = "drop"
    ))

  ensemble_pred$.pred <- clamp_to_outcome_range(ensemble_pred$.pred, outcome_range)

  ## -------------------------------------------------------------------------
  ## Step 4: Pack the contract (scoring is centralized in the builder)
  ## -------------------------------------------------------------------------

  contract <- unit_step("test_metrics", build_ensemble_contract(
    method        = "weighted",
    model         = weights,
    weights       = weights,
    ensemble_pred = ensemble_pred,
    member_pred   = usable,
    rank_metric   = rank_metric,
    runtime_secs  = as.numeric(difftime(Sys.time(), started, units = "secs")),
    oof_pred      = oof_pred,
    optimize      = optimize,
    seed          = seed,
    ## Scored on what predict() delivers, under the setting fit() ran with;
    ## the members' predictions combined above stay unbounded
    response_bound = served_response_bound(object)
  ))

  with_run_records(contract, member_pred)

}

## ---------------------------------------------------------------------------
## derive_member_weights()
## ---------------------------------------------------------------------------

#' Derive Member Weights from OOF Predictions (the Weighted-Engine Rule)
#'
#' @description
#' The weighted engine's weighting rule as a pure function: inverse
#' out-of-fold RMSE (`optimize = TRUE`) or equal weights (`FALSE`), normalized
#' to sum to 1. Extracted so ensemble UQ's per-fold calibration pass can
#' re-derive weights inside each fold's analysis set by the identical rule —
#' the CV+ fold algorithm must match the deployed one.
#'
#' @param predictors Tibble with `member_<config_id>` columns of original-scale
#'   OOF predictions.
#' @param truth Numeric vector of observed values, aligned to `predictors`
#'   rows.
#' @param members Character vector of member `config_id`s, in column order.
#' @param optimize Logical. Inverse-RMSE weighting (`TRUE`) or equal weights
#'   (`FALSE`).
#'
#' @return Tibble with `member` and `coef` (normalized, sums to 1).
#'
#' @noRd
derive_member_weights <- function(predictors, truth, members, optimize) {

  ## Per-member OOF RMSE against truth. Column order follows members, so the
  ## weight vector lines up with the member columns by position.
  member_rmse <- vapply(
    members,
    function(m) {
      yardstick::rmse_vec(truth, predictors[[paste0("member_", m)]],
                          na_rm = TRUE)
    },
    numeric(1)
  )

  raw_weights <- if (optimize) {

    ## Inverse RMSE: better members weighted higher. Guard a zero RMSE (a
    ## member that fit the OOF data perfectly) against division by zero.
    inv <- 1 / pmax(member_rmse, .Machine$double.eps)
    inv / sum(inv)

  } else {

    rep(1 / length(members), length(members))

  }

  tibble::tibble(
    member = members,
    coef   = as.numeric(raw_weights)
  )

}
