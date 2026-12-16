# Internal helpers for the ensemble() verb
#
# These establish the contract every meta-learner engine fills. The load-bearing
# piece is build_oof_matrix(): it turns the flat cv_predictions tibble that fit()
# stores into the single canonical artifact — a wide [.row x member] matrix of
# out-of-fold predictions plus the aligned truth vector — that all three engines
# (linear / weighted / xgb) train on. No engine may read cv_predictions directly;
# they consume the matrix. That uniform input is what makes the meta-learner set
# extensible: a new engine is "fit a combiner on the matrix", nothing more.

## ---------------------------------------------------------------------------
## gather_members()
## ---------------------------------------------------------------------------

#' Identify Ensemble Members from a Fitted Object
#'
#' @description
#' Reads the fitted object and returns the configs eligible to be ensemble
#' members: those that fit successfully and have both a stored workflow and
#' out-of-fold predictions. This is a pure read of slots `fit()` already
#' populated — it does not refit, rerank, or recompute success.
#'
#' @param object A `horizons_fit` object (output of [fit()]).
#'
#' @return A list with:
#'   \describe{
#'     \item{members}{Character vector of member `config_id`s.}
#'     \item{workflows}{Named list of fitted workflows, one per member.}
#'     \item{best_config}{The fitted object's `models$best_config`, the
#'       member [predict()] uses by default, carried for reference. The
#'       ensemble's improvement is measured against the member with the best
#'       test value, not against it.}
#'     \item{rank_metric}{The metric the object was ranked by.}
#'   }
#'
#' @keywords internal
gather_members <- function(object) {

  ### ensemble() checks the class at its door, and its fit validator again.

  models  <- object$models
  results <- models$results

  ## A member needs all three: success status, a stored workflow, and OOF
  ## predictions. fit() only stores workflows for successes, but a config can
  ## succeed at fit and still lack cv_predictions (e.g. CV collection failed),
  ## so we intersect all three rather than trusting status alone.

  succeeded <- results$config_id[results$status == "success"]
  have_wf   <- names(models$workflows)
  have_oof  <- unique(models$cv_predictions$config_id)

  members <- intersect(intersect(succeeded, have_wf), have_oof)

  ### ensemble() refuses fewer than two at its door.

  list(
    members     = members,
    workflows   = models$workflows[members],
    best_config = models$best_config,
    rank_metric = models[["metric"]]
  )

}

## ---------------------------------------------------------------------------
## build_oof_matrix()
## ---------------------------------------------------------------------------

#' Build the Canonical Out-of-Fold Prediction Matrix
#'
#' @description
#' The single artifact every meta-learner engine consumes. Reshapes the flat
#' `cv_predictions` tibble (one row per sample-per-config) into a wide matrix
#' where each column is one member's out-of-fold prediction and each row is a
#' training sample, aligned by `.row`. The aligned `truth` vector travels with
#' it.
#'
#' Predictions are taken from `.pred` — the original response scale. The
#' transformed-scale `.pred_trans` column is deliberately not used: the
#' meta-learner trains on original-scale member predictions so that members
#' fit under different response transformations are combined on a common
#' scale. (This is the cardinal back-transform invariant: `fit()` has already
#' back-transformed `.pred` exactly once.)
#'
#' @param object A `horizons_fit` object.
#' @param members Character vector of member `config_id`s (from
#'   [gather_members()]).
#'
#' @return A list with:
#'   \describe{
#'     \item{predictors}{Tibble, one row per `.row`, one column per member
#'       (named `member_<config_id>`), holding original-scale OOF predictions.}
#'     \item{truth}{Numeric vector of observed values, aligned to
#'       `predictors` row order.}
#'     \item{row}{Integer vector of `.row` ids, aligned to `predictors`.}
#'     \item{sample_id}{The rows' `sample_id`s, aligned to `predictors`.}
#'     \item{members}{The member `config_id`s, in column order.}
#'   }
#'
#' @keywords internal
build_oof_matrix <- function(object, members) {

  cv <- object$models$cv_predictions

  cv <- cv[cv$config_id %in% members, c(".row", "sample_id", "config_id", ".pred", "truth")]

  ## Every member covers the same .row set, with no row twice: fit() fails a
  ## member that missed a fold (#101), and the door validator refuses a fit
  ## whose cv_predictions do not line up (validate_horizons_fit()).

  ## Wide reshape: one column per member, rows keyed by .row. Sort by .row so
  ## the predictor matrix, truth, and row index are all in the same order.
  ## The validator's refusal of a duplicate .row for a member is what keeps
  ## pivot_wider() from building list-columns here; inside ensemble() this
  ## runs as the meta-learner unit's first step (oof_matrix).

  ## Carry truth and sample_id through the pivot — each is constant per .row,
  ## so it rides as an id column and comes out aligned, avoiding a separate
  ## dedup-and-reorder.

  wide <- tidyr::pivot_wider(
    cv[, c(".row", "sample_id", "truth", "config_id", ".pred")],
    names_from   = "config_id",
    values_from  = ".pred",
    names_prefix = "member_"
  )

  wide <- wide[order(wide$.row), ]

  ## Column order follows the members argument (stable, caller-controlled).
  member_cols <- paste0("member_", members)

  list(
    predictors = wide[, member_cols, drop = FALSE],
    truth      = wide$truth,
    row        = wide$.row,
    sample_id  = wide$sample_id,
    members    = members
  )

}

## ---------------------------------------------------------------------------
## meta_tune_control()
## ---------------------------------------------------------------------------

#' tune control objects for the meta-learner, with allow_par explicit
#'
#' @description
#' tune's control constructors default to `allow_par = TRUE`, so before
#' 2026-09-15 the meta-learner tuning and OOF pass dispatched onto any
#' registered backend with no argument to say otherwise. Both calls
#' now build their control here, from the `allow_par` field of `ensemble()`'s
#' control, and the result is what the tests assert on.
#'
#' @param kind `"grid"` (for `tune_grid()`) or `"resamples"` (for
#'   `fit_resamples()`).
#' @param allow_par Logical, from `ensemble()`'s control.
#' @return A `control_grid` or `control_resamples` object.
#' @keywords internal
#' @noRd
meta_tune_control <- function(kind = c("grid", "resamples"), allow_par = FALSE) {

  kind <- match.arg(kind)

  if (kind == "grid") {

    tune::control_grid(save_pred = FALSE, allow_par = allow_par,
                       parallel_over = "resamples")

  } else {

    tune::control_resamples(save_pred = TRUE, allow_par = allow_par,
                            parallel_over = "resamples")

  }

}

## ---------------------------------------------------------------------------
## predict_members_on_test()
## ---------------------------------------------------------------------------

#' Predict Each Member on the Held-Out Test Set
#'
#' @description
#' Has every ensemble member predict the Split-F assessment set (the held-out
#' evaluation data `fit()` was scored on, rebuilt from `evaluation$split` and
#' the object's rows by `rebuild_split()`), via `predict_members()` — predict
#' once, back-transform once, one unit per member. Shared by all engines so the
#' meaning of "test_F" and the per-member prediction contract live in one
#' place. A member that cannot predict the test rows aborts with
#' `horizons_error_prediction_failed`, reporting `call`; inside `ensemble()`
#' the meta-learner's unit contains it. What the members' units recorded
#' (their warnings, the rows they could not use) rides on the result as the
#' attributes `"unit_records"` and `"flagged"`, for `ensemble()` to report.
#'
#' @param object A `horizons_fit` object.
#' @param members Character vector of member `config_id`s.
#' @param call The frame a member's failure to predict the test rows, or a
#'   split that no longer indexes the object's rows, reports (`ensemble()`'s).
#'
#' @return A long tibble: `config_id`, `sample_id`, `.pred`, `truth` (original
#'   scale), one block per member, with the attributes `"unit_records"` and
#'   `"flagged"`.
#'
#' @keywords internal
predict_members_on_test <- function(object, members, call = rlang::caller_env()) {

  ## The namespaces the members' predict methods live in were loaded at
  ## ensemble()'s door (ensure_predict_namespaces()), the one caller.

  ## The test rows rebuilt from evaluate()'s split and the object's rows, as
  ## fit() rebuilt them to score the members (rebuild_split()).
  test_data   <- rsample::assessment(rebuild_split(object, call = call)$split)
  role_map    <- object$data$role_map
  outcome_col <- role_map$variable[role_map$role == "outcome"]

  ## Carry truth keyed by sample_id and join it on, rather than pairing it
  ## positionally — predict_one_config()'s output is keyed to sample_id, and
  ## recipes::bake() does not contract row-order preservation.
  truth_df <- tibble::tibble(
    sample_id = test_data$sample_id,
    truth     = test_data[[outcome_col]]
  )

  ## The sample_id-keyed join below is load-bearing: a duplicate key would
  ## fan out each member's predictions. The fit validator at ensemble()'s door
  ## refuses a split whose rows do not carry unique sample_ids.
  ##
  ## The members predict through the same helper predict() uses, without the
  ## response bound (still clamped to outcome_range, as their out-of-fold
  ## predictions were): these predictions are the meta-learner's inputs, and
  ## must match the out-of-fold predictions it trained on, which the bound
  ## never touched. The stored test metrics (metrics, member_metrics,
  ## improvement) are scored on what predict() delivers, the bound applied
  ## in build_ensemble_contract(), so a member's blow-up stays visible as its
  ## count, n_bounded, and its line in the ensemble's warnings. A member that
  ## cannot predict the test rows stops the build with the same error.
  member_pred <- predict_members(
    object, members, test_data,
    header = "The ensemble could not be built: {n_failed} of its {n_total} member{?s} could not predict the test rows.",
    call   = call
  )

  ## What the members' units recorded travels as data to ensemble(), which
  ## reports it with the meta-learner's
  out <- dplyr::left_join(drop_block_reports(member_pred), truth_df, by = "sample_id")

  attr(out, "unit_records") <- attr(member_pred, "unit_records")
  attr(out, "flagged")      <- attr(member_pred, "flagged")

  out

}

#' Carry what a meta-learner's run recorded on its contract
#'
#' @description
#' The engines run inside `ensemble()`'s meta-learner unit and return the
#' contract. What the run recorded that the unit cannot see travels on it as
#' attributes, which `ensemble()` reads and drops: the members' unit records
#' and the test rows they could not use (from [predict_members_on_test()]),
#' the warning records tune kept as notes, and the tree's line for the
#' meta-learner's folds.
#'
#' @param contract From [build_ensemble_contract()].
#' @param member_pred From [predict_members_on_test()].
#' @param warning_log Records shaped like [new_warning_log()]'s.
#' @param strata_line The tree's line for the meta-learner's cross-validation
#'   folds ([strata_tree_line()]), or `NULL` when they stratified as asked or
#'   the engine draws none.
#' @return `contract`, with the attributes `"unit_records"`, `"flagged"`,
#'   `"warning_log"` and `"strata_line"`.
#' @keywords internal
#' @noRd
with_run_records <- function(contract, member_pred, warning_log = new_warning_log(),
                             strata_line = NULL) {

  attr(contract, "unit_records") <- attr(member_pred, "unit_records")
  attr(contract, "flagged")      <- attr(member_pred, "flagged")
  attr(contract, "warning_log")  <- warning_log
  attr(contract, "strata_line")  <- strata_line

  contract

}

## ---------------------------------------------------------------------------
## meta_formula()
## ---------------------------------------------------------------------------

#' The Meta-Learner's Formula, in an Environment That Holds Nothing
#'
#' @description
#' `.truth ~ .` for the meta-learner's workflows. A formula written inline
#' keeps the frame it was written in, and the fitted workflow stores that
#' formula (and the terms built from it), so an ensemble would carry
#' `ensemble()`'s frame, the fitted object among it, in its model and in each
#' CV+ fold model. The formula's environment is an empty child of the package
#' namespace instead: the terms name only columns of the meta-frame, so
#' nothing is looked up in it.
#'
#' @return A two-sided formula.
#' @keywords internal
#' @noRd
meta_formula <- function() {

  rlang::new_formula(quote(.truth), quote(.),
                     env = rlang::new_environment(parent = rlang::ns_env("horizons")))

}

## ---------------------------------------------------------------------------
## meta_learner_spec()
## ---------------------------------------------------------------------------

#' The Meta-Learner's Model Specification, Built in a Frame That Holds Nothing
#'
#' @description
#' The `penalized` and `xgb` meta-learners' parsnip specifications, with
#' `tune()` placeholders when `optimize` is `TRUE` and fixed values
#' otherwise. parsnip keeps each model argument as a quosure on the frame the
#' specification was written in, and never forces it, so a specification
#' written inside an engine function keeps that function's frame, the fitted
#' object, the out-of-fold matrix and `ensemble()`'s frame through their
#' promises among it. tune serializes the workflow with every task it sends
#' the daemons under `allow_par`, and the fitted meta-learner stores the
#' specification, so either would carry the fitted object. This frame binds
#' `method`, `optimize` and the small specification itself (`spec`), and
#' nothing of the caller's, as [meta_formula()]'s environment holds nothing
#' and `fold_workflow()` forces its outcome name.
#'
#' Each branch writes its arguments literally, not as an inline `if`
#' (`trees = if (optimize) tune() else 500`): parsnip would keep the
#' unevaluated `if` as the quosure, tune would read `tune()` in its text and
#' flag the argument tunable when `optimize = FALSE`, and `fit_resamples()`
#' would abort with "arguments have been tagged for tuning".
#'
#' @param method Character(1). `"penalized"` (glmnet, `penalty` and
#'   `mixture`; fixed at `penalty = 0.01`, `mixture = 1`) or `"xgb"`
#'   (xgboost, `trees`, `tree_depth` and `learn_rate`; fixed at 500, 3 and
#'   0.05, conservative for a small meta-feature space).
#' @param optimize Logical(1). Tune the hyperparameters (`TRUE`) or fix them.
#' @return A parsnip model specification.
#' @keywords internal
#' @noRd
meta_learner_spec <- function(method, optimize) {

  if (identical(method, "xgb")) {

    spec <- if (optimize) {
      parsnip::boost_tree(trees = tune::tune(), tree_depth = tune::tune(), learn_rate = tune::tune())
    } else {
      parsnip::boost_tree(trees = 500, tree_depth = 3, learn_rate = 0.05)
    }

    return(spec |>
             parsnip::set_engine("xgboost") |>
             parsnip::set_mode("regression"))

  }

  if (identical(method, "penalized")) {

    spec <- if (optimize) {
      parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune())
    } else {
      parsnip::linear_reg(penalty = 0.01, mixture = 1)
    }

    return(parsnip::set_engine(spec, "glmnet"))

  }

  abort_horizons("{.fn meta_learner_spec} has no specification for method {.val {method}}.",
                 kind = "internal")

}

## ---------------------------------------------------------------------------
## fit_tuned_meta_learner()
## ---------------------------------------------------------------------------

#' Fit a Tuned Meta-Learner Over the Out-of-Fold Matrix
#'
#' @description
#' The shared scaffold behind the `penalized` and `xgb` engines: build the
#' meta-training frame from the OOF matrix, optionally tune the meta-learner's
#' hyperparameters by CV on that matrix (the tuning resamples come only from the
#' OOF matrix — `test_F` never enters the tuning path, so the reported
#' performance is honest), refit the winner on the full matrix, then have the
#' members predict `test_F` and combine those predictions *through* the fitted
#' meta-model, over the test rows every member could use. The engine supplies the model spec, the tuning grid, and a
#' closure that extracts member weights from the fitted model. Candidates are
#' scored on their combination clamped to the outcome's range, as the served
#' combination is ([tuning_metric_set()] with `transformation = "none"`).
#'
#' @param object A `horizons_fit` object.
#' @param members Character vector of member `config_id`s.
#' @param oof The out-of-fold matrix list from [build_oof_matrix()].
#' @param rank_metric Character. Metric to tune and rank on.
#' @param optimize Logical. Tune hyperparameters (`TRUE`) or fit the spec as-is
#'   (`FALSE`, spec carries fixed values).
#' @param method Character. Method label for the contract and error messages.
#' @param spec A `parsnip` model spec (with `tune()` placeholders when
#'   `optimize = TRUE`, fixed values otherwise).
#' @param grid The tuning grid (ignored when `optimize = FALSE`).
#' @param extract_weights A function `(meta_fit, members) -> tibble(member,
#'   coef)` that reads the member weighting from the fitted model.
#' @param allow_par Logical. From `ensemble()`'s control; both tune calls
#'   build their control through `meta_tune_control()` with it, so the
#'   meta-learner never dispatches onto the daemons unless asked.
#'   Default `FALSE`.
#' @param seed Integer. The run's seed, recorded on the contract. `ensemble()`
#'   runs the meta-learner in the unit `ensemble/meta-folds`
#'   (`with_unit_seed()`), so the tuning resamples and the genuine meta-OOF
#'   are reproducible, and an engine that takes a seed (xgboost) is given
#'   that unit's (`seed_engine()`).
#' @param debug Logical. From `ensemble()`'s control: a failure inside tune,
#'   or a candidate left out for a missing fold, stops the call.
#' @param call The frame a member's failure to predict the test rows reports
#'   (`ensemble()`'s).
#'
#' @return The ensemble contract list from [build_ensemble_contract()], with
#'   what the run recorded as attributes (`with_run_records()`). Runs inside
#'   `ensemble()`'s meta-learner unit, each step labeled: every candidate
#'   failing, no candidate scored on every fold, or an out-of-fold pass that
#'   misses a fold is a run failure of the unit. Aborts with class
#'   `horizons_error_internal` when the meta-model returns a different number
#'   of out-of-fold predictions than there are OOF rows, or of `test_F`
#'   predictions than there are test samples.
#'
#' @keywords internal
fit_tuned_meta_learner <- function(object,
                                   members,
                                   oof,
                                   rank_metric,
                                   optimize,
                                   method,
                                   spec,
                                   grid,
                                   extract_weights,
                                   seed,
                                   allow_par = FALSE,
                                   debug     = FALSE,
                                   call      = rlang::caller_env()) {

  ## `allow_par` (from `ensemble()`'s control) reaches both tune calls via
  ## meta_tune_control(); documented on the roxygen block above.

  started <- Sys.time()

  member_cols <- paste0("member_", oof$members)

  meta_frame        <- oof$predictors
  meta_frame$.truth <- oof$truth

  ## An engine that takes a seed (the xgb meta-learner's) is given the
  ## unit's, rather than drawing one
  meta_wflow <- workflows::workflow() |>
    workflows::add_model(spec) |>
    workflows::add_formula(meta_formula()) |>
    seed_engine(unit_seed(seed, "ensemble/meta-folds"))

  ## Combined predictions are clamped to the outcome's range, as every served
  ## prediction is (#76); a floor at 0 under the default range. The tuning
  ## scores the clamped combination too, so the candidate chosen is the one
  ## best on what is served (#104).
  outcome_range <- outcome_range_setting(object)
  meta_metrics  <- tuning_metric_set("none", outcome_range = outcome_range)

  ## The warnings tune keeps as notes: the chosen candidate's (#109) and the
  ## out-of-fold pass's. They are the ensemble's own, for its `warnings`.
  warning_log <- new_warning_log()

  ## CV folds on the OOF matrix. Built once: the same resamples drive both
  ## hyperparameter tuning (when optimize) and the genuine meta-OOF below, so
  ## the held-out-fold meta predictions are produced on the identical splits.
  ## Stratify on the (original-scale) outcome so folds stay balanced on skewed
  ## soil properties. A draw rsample stratifies on fewer bins than asked, or
  ## leaves unstratified, is reported from this unit as evaluate()'s and
  ## fit()'s draws are (draw_stratified()). Drawn first in the meta-learner's
  ## unit, so they depend on the run's seed alone.

  drawn <- draw_stratified(
    outcome      = meta_frame$.truth,
    stratified   = function() rsample::vfold_cv(meta_frame, v = META_CV_FOLDS, strata = ".truth",
                                                breaks = STRATA_BREAKS, pool = STRATA_POOL),
    unstratified = function() rsample::vfold_cv(meta_frame, v = META_CV_FOLDS)
  )
  report_strata_in_unit(drawn, "meta-learner's cross-validation folds")

  folds   <- drawn$draw
  n_folds <- nrow(folds)

  ## A small assessment fold is weak, not wrong, as in evaluate() and fit():
  ## it runs, with one quality warning where a result rests on the folds, the
  ## tuning's choice. Untuned, they feed only the out-of-fold diagnostics.
  ## ensemble()'s door refused a matrix without more rows than folds.
  if (optimize) {
    report_small_folds_in_unit(folds, "meta-learner cross-validation",
                               consequence = "so the meta-learner's tuning choice rests on few rows")
  }

  ## Tune (CV on the OOF matrix only) then refit, or refit the fixed spec ----
  ## As evaluate() tunes: tune's console notes muffled and read from the
  ## result instead; every candidate failing fails the meta-learner; and only
  ## a candidate scored on every fold takes part in the choice (#101).

  if (optimize) {

    tune_res <- unit_step("tune_grid", {
      results <- suppressMessages(tune::tune_grid(
        meta_wflow,
        resamples = folds,
        grid      = grid,
        metrics   = meta_metrics,
        control   = meta_tune_control("grid", allow_par)
      ))
      check_tune_result(results, "every meta-learner candidate failed", debug = debug)
      results
    })

    ## rank_metric is one of names(METRICS), which the fit validator at
    ## ensemble()'s door checks. It chooses, as it chose the members, among
    ## the candidates with it on every fold.

    best <- unit_step("select_best", select_complete(tune_res, rank_metric, n_folds, debug))

    if (nrow(best) == 0) {

      unit_step("select_best", abort_none_complete(tune_res, rank_metric, "meta-learner candidate"))

    }

    candidate   <- candidate_of(tune_res, best, grid, meta_wflow)
    warning_log <- dplyr::bind_rows(
      warning_log,
      tune_note_records(tune_res, type = "warning", scope = "cv", candidate = candidate)
    )

    ## Pinned on the ensemble's own row, as evaluate() and fit() pin them on
    ## a configuration's: the line saying every candidate's warnings are
    ## shown when the chosen one's could not be told apart (#109), and the
    ## candidates left out of the choice for a missing fold (#101)
    unmapped <- unmapped_line(candidate)

    if (!is.null(unmapped)) {

      warning_log <- dplyr::bind_rows(warning_log, text_records(unmapped, pinned = TRUE))

    }

    left_out <- incomplete_note(tune_res, rank_metric, n_folds, nrow(grid))

    if (!is.null(left_out)) {

      warning_log <- dplyr::bind_rows(warning_log, text_records(left_out, pinned = TRUE))

    }

    final_wflow <- unit_step("finalize_workflow", tune::finalize_workflow(meta_wflow, best))

  } else {

    final_wflow <- meta_wflow

  }

  meta_fit <- unit_step("final_fit", parsnip::fit(final_wflow, data = meta_frame))

  ## Member weights (engine-specific extraction) ---------------------------

  weights <- unit_step("member_weights", extract_weights(meta_fit, oof$members))

  ## Genuine meta out-of-fold predictions (the Phase-2 conformal-calibration
  ## seed). Each row is predicted by a meta-model that never saw it in training:
  ## fit_resamples refits final_wflow on every fold's analysis set and predicts
  ## its held-out assessment set, so collect_predictions returns one honest OOF
  ## prediction per training row. This replaces the earlier in-sample
  ## combination (meta_fit predicting its own training frame), which was 26x
  ## overconfident and invalid for conformal calibration (FIT_REVIEW_FINDINGS
  ## I1). collect_predictions' .row indexes into meta_frame (1..n), whose rows
  ## are oof's in oof$row order (build_oof_matrix() sorts them by .row), so
  ## ordering by it puts the predictions in oof$row order.
  ##
  ## CALIBRATION CAVEAT (why ensemble UQ does NOT use these residuals): the
  ## OOF predictions are out-of-fold w.r.t. the meta-model COEFFICIENTS, but in
  ## the optimize = TRUE path the hyperparameters were selected by tune_grid on
  ## these same folds, so the residuals carry hyperparameter-selection bias.
  ## Route B (implemented in ensemble-uq.R): fit_ensemble_uq() draws a FRESH
  ## fold partition in its own unit, refits the finalized workflow per fold with
  ## the fold models retained, and aggregates via genuine CV+ order statistics
  ## (cv_plus_bounds()) — never through compute_c_alpha(). These contract
  ## oof_predictions remain for diagnostics and the fold-honesty regression
  ## tests, not for calibration.

  oof_by_pos <- unit_step("oof_predictions", {

    oof_res <- suppressMessages(tune::fit_resamples(
      final_wflow,
      resamples = folds,
      metrics   = meta_metrics,
      control   = meta_tune_control("resamples", allow_par)
    ))

    check_tune_result(oof_res, "the meta-learner's out-of-fold pass failed", debug = debug)

    warning_log <- dplyr::bind_rows(
      warning_log, tune_note_records(oof_res, type = "warning", scope = "cv")
    )

    oof_collected <- tune::collect_predictions(oof_res)

    ## A fold that failed leaves its rows unpredicted: the meta-learner is
    ## then not scored on every row, which fails it, as a member whose
    ## out-of-fold predictions miss a fold fails (#101)
    if (nrow(oof_collected) < length(oof$row)) {

      abort_tune_failure(oof_res, cli::format_inline(
        "the meta-learner's out-of-fold pass predicted {nrow(oof_collected)} of the {length(oof$row)} rows"
      ))

    }

    ## Put the fold-held-out predictions in oof$row order. collect_predictions'
    ## .row is the meta_frame position, and meta_frame holds oof's rows in
    ## oof$row order, so ordering by position is that order.
    oof_collected$.pred[order(oof_collected$.row)]

  })

  ## Bound to oof$row and oof$truth by position below. A fold that failed to
  ## predict is refused above, so a short vector here is a bug, and a single
  ## value would be recycled across every row.
  check_rows_aligned(
    what       = "Meta-model out-of-fold predictions",
    to         = "the out-of-fold rows",
    n          = length(oof_by_pos),
    n_expected = length(oof$row)
  )

  oof_pred <- tibble::tibble(
    .row  = oof$row,
    .pred = clamp_to_outcome_range(oof_by_pos, outcome_range),
    truth = oof$truth
  )

  ## Members predict test_F; combine THROUGH the fitted meta-model ----------

  member_pred <- unit_step("test_predict", predict_members_on_test(object, members, call = call))

  ## The rows every member could use, as predict() combines them; the members
  ## are scored on the same rows
  usable <- unit_step("combine", usable_member_rows(member_pred))

  ## Wide member-prediction matrix with the SAME column names the meta-model
  ## trained on; truth rides through the pivot (constant per sample).
  test_wide <- usable |>
    dplyr::select("sample_id", "truth", "config_id", ".pred") |>
    tidyr::pivot_wider(names_from   = "config_id",
                       values_from  = ".pred",
                       names_prefix = "member_")

  combined <- unit_step("combine", stats::predict(
    meta_fit,
    new_data = test_wide[, member_cols, drop = FALSE]
  )$.pred)

  ## Attached to test_wide$sample_id and truth by position, as at predict
  ## time in combine_ensemble_metamodel(): a short prediction would be
  ## recycled and the test metrics scored on the wrong samples.
  check_rows_aligned(
    what       = "Meta-model predictions",
    to         = "the test samples the members predicted",
    n          = length(combined),
    n_expected = nrow(test_wide)
  )

  ensemble_pred <- tibble::tibble(
    sample_id = test_wide$sample_id,
    .pred     = clamp_to_outcome_range(combined, outcome_range),
    truth     = test_wide$truth
  )

  contract <- unit_step("test_metrics", build_ensemble_contract(
    method        = method,
    model         = meta_fit,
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

  with_run_records(contract, member_pred, warning_log,
                   strata_line = strata_tree_line(drawn, "meta-learner CV"))

}

## ---------------------------------------------------------------------------
## build_ensemble_contract()
## ---------------------------------------------------------------------------

#' Assemble the Unified Ensemble Contract
#'
#' @description
#' Packs an engine's outputs into the canonical `ensemble` slot that every
#' meta-learner method populates identically. This is pure assembly plus
#' centralized scoring — it fits nothing. Engines fit their combiner and hand
#' back the fitted model, the member weights, and `test_F` predictions; all
#' performance scoring happens here so that metrics, member metrics, and the
#' improvement comparison are computed the same way for every method.
#'
#' Scoring goes through `score_set()`, the scorer of every stored test-set
#' reading in `evaluate()` and `fit()`, so an ensemble's metrics are directly
#' comparable to its members' metrics. Each reading is of what `predict()`
#' delivers: the combined point bounded once by the response bound, as
#' `predict()` on the ensemble bounds it, and each member's predictions
#' bounded as `predict()` bounds that member's alone, each with the count the
#' bound changed (`n_bounded`). The members' predictions the combination was
#' made from are not bounded: they are the meta-learner's inputs.
#'
#' @param method Character. The meta-learner method (`"penalized"`,
#'   `"weighted"`, `"xgb"`).
#' @param model The fitted meta-learner object (engine-specific).
#' @param weights Tibble with one row per member: `member` (config_id) and
#'   `coef`, the member's weight as its method gives it: for `penalized` the
#'   glmnet coefficient at the chosen penalty (signed and not normalized, the
#'   intercept left out), for `weighted` the inverse-RMSE or equal weight
#'   (summing to 1), and for `xgb` xgboost's Gain importance (0 for a member
#'   no tree splits on).
#' @param ensemble_pred Tibble of ensemble `test_F` predictions: `sample_id`,
#'   `.pred`, `truth` (original scale).
#' @param member_pred Tibble of per-member `test_F` predictions: `config_id`,
#'   `sample_id`, `.pred`, `truth` (original scale). Used for `member_metrics`
#'   and the improvement baseline.
#' @param rank_metric Character. The metric the object was ranked by; the
#'   axis on which improvement is measured.
#' @param runtime_secs Numeric. Engine wall-clock, for the record.
#' @param oof_pred Tibble or NULL. The ensemble's combined out-of-fold
#'   predictions (`.row`, `.pred`, `truth`, original scale) — the by-product
#'   each engine already computes to derive its weights. Carried for
#'   diagnostics and the fold-honesty regression tests; ensemble UQ calibrates
#'   on its own fresh-partition residuals (see [fit_ensemble_uq()]), not on
#'   these. Default NULL.
#' @param optimize Logical. The build-time optimize flag, recorded so
#'   ensemble UQ can re-derive fold weights (weighted method) by the same
#'   rule.
#' @param seed Integer. The run's seed, recorded so ensemble UQ can draw its
#'   calibration partition in its own unit, `ensemble/cvplus`, with the
#'   seeding rule's version (`seed_rule`).
#' @param response_bound Single numeric, the bound the fitted object serves
#'   under (`served_response_bound()`), or `NULL` when `fit()` ran with
#'   `control_horizons(response_bound = FALSE)`.
#'
#' @return A list matching the `ensemble` slot contract: `method`, `model`,
#'   `weights`, `predictions` (the combined test predictions: `.pred` as
#'   scored and served, `.pred_unbounded` before the bound), `metrics` and
#'   `member_metrics` (each with `n_bounded`), `improvement`,
#'   `oof_predictions`, `optimize`, `seed`, `seed_rule`, `uq` (populated by
#'   [fit_ensemble_uq()]), `control` (filled by [ensemble()]), `warnings`
#'   (the scoring's own lines, for the ensemble and each member: the
#'   predictions the bound changed, with the largest value it replaced, and
#'   metrics that are not finite because a back-transformed prediction
#'   overflowed; `NULL` when there are none; [ensemble()] adds the run's),
#'   `timestamp`, `runtime_secs`.
#'
#' @details
#' **The `model` slot is typed per method:**
#'
#' | method      | `$model` contains                                          |
#' |-------------|------------------------------------------------------------|
#' | `weighted`  | the weights tibble (`member`, `coef`) — same object as `$weights` |
#' | `penalized` | the trained meta `workflow` (glmnet)                       |
#' | `xgb`       | the trained meta `workflow` (xgboost)                      |
#'
#' Both metamodel methods store the *workflow*, not an extracted engine —
#' `combine_ensemble_metamodel()` and ensemble UQ's fold refits
#' (`workflows::extract_spec_parsnip()`) depend on this.
#'
#' @keywords internal
build_ensemble_contract <- function(method,
                                    model,
                                    weights,
                                    ensemble_pred,
                                    member_pred,
                                    rank_metric,
                                    runtime_secs,
                                    oof_pred = NULL,
                                    optimize,
                                    seed,
                                    response_bound) {

  ## Ensemble performance on test_F, as predict() delivers it ----------------

  ## The combined point bounded once, as predict() on the ensemble bounds it;
  ## the stored predictions keep the value before the bound beside it. The
  ## pair count each set was scored on is not stored with the metrics.
  scored  <- score_set(ensemble_pred$truth, ensemble_pred$.pred, response_bound)
  metrics <- stored_readings(scored)

  predictions                 <- ensemble_pred
  predictions$.pred           <- scored$pred
  predictions$.pred_unbounded <- scored$pred_unbounded
  predictions                 <- dplyr::relocate(predictions, ".pred_unbounded", .after = ".pred")

  ## Per-member performance on the same test_F set --------------------------

  ## Each member's predictions bounded as predict() bounds that member's
  ## alone, so a member's reading here is its test reading in models$metrics
  member_scores <- lapply(split(member_pred, member_pred$config_id),
                          function(mp) score_set(mp$truth, mp$.pred, response_bound))

  member_metrics <- dplyr::bind_rows(lapply(names(member_scores), function(id) {

    m <- stored_readings(member_scores[[id]])
    m <- tibble::add_column(m, config_id = id, .before = "n_bounded")
    m

  }))

  ## The scoring's own lines: the predictions the bound changed, with the
  ## largest value it replaced, and metrics an overflowed back-transform left
  ## not finite, for the ensemble and each member, named apart
  lines <- score_lines(scored, "test", "the ensemble's")

  for (id in names(member_scores)) {

    lines <- c(lines, score_lines(member_scores[[id]], "test", paste0("member \"", id, "\"'s")))

  }

  ## Improvement = ensemble vs best member on the rank metric, sign-aware ----
  ## (negative is a real outcome — xgb can degrade; we report it, not hide it.)
  ## A metric undefined on the test rows is NA, for the ensemble or a member;
  ## the improvement is NA when the ensemble's is, or no member has one.

  ens_val <- metrics$.estimate[metrics$.metric == rank_metric]

  member_vals <- member_metrics$.estimate[member_metrics$.metric == rank_metric]
  member_vals <- member_vals[!is.na(member_vals)]

  improvement <- if (is.na(ens_val) || length(member_vals) == 0) {

    NA_real_

  } else if (METRICS[[rank_metric]] == "maximize") {

    ens_val - max(member_vals)

  } else {

    min(member_vals) - ens_val

  }

  list(
    method          = method,
    model           = model,
    weights         = weights,
    predictions     = predictions,
    metrics         = metrics,
    member_metrics  = member_metrics,
    improvement     = improvement,
    oof_predictions = oof_pred,
    optimize        = optimize,
    seed            = seed,
    seed_rule       = SEED_RULE,
    uq              = NULL,
    control         = NULL,
    warnings        = lines,
    timestamp       = Sys.time(),
    runtime_secs    = runtime_secs
  )

}

#' A scored set's metrics as the ensemble stores them
#'
#' @param score From [score_set()].
#' @return Tibble: `.metric`, `.estimator`, `.estimate` and `n_bounded`, the
#'   count on each row.
#' @keywords internal
#' @noRd
stored_readings <- function(score) {

  m           <- score$metrics
  m$n         <- NULL
  m$n_bounded <- rep(as.integer(score$n_bounded), nrow(m))
  m

}

## ---------------------------------------------------------------------------
## predict.horizons_ensemble()
## ---------------------------------------------------------------------------

#' Predict Soil Properties from a Fitted Ensemble
#'
#' @description
#' Generates stacked-ensemble predictions for new spectra. Every member predicts
#' via the same per-config primitive [predict.horizons_fit()] uses
#' (`predict_one_config()` — predict once, back-transform once), and the member
#' predictions are combined by the meta-learner stored in `object$ensemble`. The
#' combination differs by method: `weighted` takes a fixed weighted average of
#' member predictions; `penalized` and `xgb` feed the member predictions through
#' the fitted meta-model.
#'
#' @param object A `horizons_ensemble` object (the output of [ensemble()]).
#' @param new_data Spectra to predict. Either a `horizons_data` object or a
#'   tibble/data.frame whose predictor (wavelength) columns match the training
#'   schema. **The spectra must already be on the training axis** — the same
#'   requirement as [predict.horizons_fit()]; see its Details for the axis-
#'   alignment limitation.
#' @param interval CV+ conformal prediction intervals, from the ensemble's own
#'   uncertainty bundle (`object$ensemble$uq`, calibrated by
#'   [fit_ensemble_uq()] — on by default in [ensemble()]). `NULL` (the
#'   default): intervals when the bundle exists, and none, silently, when it
#'   does not. `TRUE`: intervals asked for; without a bundle the bounds are
#'   `NA`, with one warning of class `horizons_warning_skipped`. `FALSE`:
#'   none. The intervals are at the level they were calibrated at in
#'   [ensemble()], 0.90 by default (see Details). When the members were fit
#'   on a response-trimmed training partition (`validate(remove_outliers =
#'   "response")`, #77), the training rows the trim set aside calibrate the
#'   intervals too (#103), so the calibration rows are exchangeable with new
#'   data, extremes included, and coverage over new data as a whole is at the
#'   level. The coverage is marginal: a sample whose outcome lies far outside
#'   the training fences is rarely inside its interval.
#' @param ... Not used; present for S3 method consistency. A `level` passed
#'   here is ignored with a warning (see Details), and any other argument is
#'   an error. An ensemble predicts as a whole, every member combined by its
#'   meta-learner, so it takes no `config`: one passed, a rank, an id,
#'   `"best"` or `"all"`, is refused with an error of class
#'   `horizons_error_input`. One member's predictions come from the fitted
#'   object the ensemble was built from, through
#'   [predict.horizons_fit()]'s `config`.
#'
#' @return A tibble, one row per row of `new_data`, in its order (zero rows
#'   give zero rows with the same columns):
#'   \describe{
#'     \item{sample_id}{Sample identifier from `new_data`.}
#'     \item{.pred}{Ensemble point prediction, original response scale.}
#'   }
#'   Interval columns (`.pred_lower`, `.pred_upper`, `.interval_width`) are
#'   put in place by `sample_id` when `interval = TRUE`, or `NULL` and the
#'   ensemble has a CV+ bundle.
#'
#' @details
#' All ensemble members must predict successfully. A member that fails to
#' predict on `new_data`, or a combination that fails, aborts the call with
#' `horizons_error_prediction_failed`, the failures in its `results` field —
#' the meta-learner's combination is only valid over the exact member set it
#' was trained on, so dropping a member would silently change what is being
#' predicted. A row any member could not use (flagged on arrival, or
#' non-finite after its recipe) is returned as `NA` and named in one
#' `horizons_warning_flagged`. CV+ intervals that cannot be computed leave
#' their columns `NA`, with one `horizons_warning_skipped`. The predictions
#' come back one row per row of `new_data`, in its order.
#'
#' **Response upper bound.** The combined point is winsorized once to the
#' fitted object's response upper bound (`models$response_bound`), with one
#' `horizons_warning_applicability` when any value is, as
#' [predict.horizons_fit()] winsorizes a configuration's; the members'
#' predictions it combines are not. The ensemble's stored test metrics were
#' scored on the predictions bounded this way. An ensemble of a fit made with
#' `control_horizons(response_bound = FALSE)` predicts without the bound,
#' raising no warning.
#'
#' **Interval semantics.** Bounds are genuine CV+ aggregates (Barber et al.
#' 2021) over the retained fold models and signed calibration residuals — not
#' `point +/- margin`. The deployed point prediction can therefore
#' occasionally fall outside its own interval (a known property of
#' jackknife+/CV+; the bounds come from fold-model predictions, not the
#' full-data refit). This is deliberate and not repaired.
#'
#' **Interval level.** Intervals are at the coverage level the CV+ bundle was
#' calibrated at in [ensemble()], 0.90 by default. `predict()` has no `level`
#' argument: a `level` is ignored with a warning of class
#' `horizons_warning_input`, and any other argument it does not take is an
#' error of class `horizons_error_input`.
#'
#' @examples
#' \dontrun{
#' ens <- ensemble(fit(evaluated, n_best = 5))
#' predict(ens, new_spectra)
#' }
#'
#' @exportS3Method stats::predict horizons_ensemble
predict.horizons_ensemble <- function(object,
                                      new_data,
                                      interval = NULL,
                                      ...) {

  ## -------------------------------------------------------------------------
  ## Step 0: Preflight
  ## -------------------------------------------------------------------------

  ## The caller's random state is left as found, as predict() on a fit
  ## leaves it
  local_rng_state()

  ## The object as it arrives (#234). S3 dispatch guarantees the class; the
  ## validator's gate refuses a direct ::: call, an ensemble slot with no
  ## model, a member set of fewer than two, and an unknown method.
  object <- validate_horizons_ensemble(object)

  ## What the call reports is collected here and raised once per topic at
  ## its end (finish_predict()). predict() writes nothing to the object.
  collector <- log_open("predict")

  check_arg(rlang::check_bool, interval, allow_null = TRUE)

  ## The fit's config chooses members; an ensemble predicts as a whole, so
  ## one passed here is refused in those words rather than as an unknown
  ## argument
  if ("config" %in% names(rlang::enquos(...))) {

    abort_horizons(c(
      "An ensemble predicts as a whole, from all {length(object$ensemble$weights$member)} of its members, so it takes no {.arg config}.",
      "i" = "To predict from one member, use the fitted object the ensemble was built from, with {.arg config} there."
    ), kind = "input")

  }

  ## Nothing in `...` is used. A `level` warns, naming the level the CV+
  ## bundle was calibrated at; anything else aborts (#141).
  check_predict_dots(..., .level_default = object$ensemble$uq$level_default,
                     .collector = collector)

  ## -------------------------------------------------------------------------
  ## Step 1: Resolve the authoritative member set
  ## -------------------------------------------------------------------------

  ## The members the meta-learner actually trained on are exactly the rows of
  ## the weights tibble. Read them directly rather than re-deriving via
  ## gather_members(), which intersects train-time slots (cv_predictions) and
  ## could disagree with what the fitted meta-model saw.
  ##
  ## Every step below reads this member set, starting with
  ## ensure_predict_namespaces(), which needs it to know which engines are
  ## actually in play; the door validator requires at least two members.
  members <- object$ensemble$weights$member

  ## `library(horizons)` does not load workflows, most modeling engines, or
  ## ranger (#65); see ensure_predict_namespaces() (R/pipeline-predict.R) for
  ## why. Scoped to the member set, not every config the underlying fit
  ## stored — gather_members() can drop a stored config that lacks
  ## out-of-fold predictions, so "stored" and "member" are not always the
  ## same set.
  ensure_predict_namespaces(object, members)

  ## -------------------------------------------------------------------------
  ## Step 2: Resolve new_data, then validate it carries the training axis
  ## -------------------------------------------------------------------------

  new_spectra <- resolve_new_data(new_data)

  check_predictor_schema(object, new_spectra, new_data)

  ## sample_id keys every combine below (the weighted average groups on it,
  ## the wide pivot keys rows on it, the intervals join on it), so a repeated
  ## id would fan out each member's predictions.
  if (anyDuplicated(new_spectra$sample_id)) {

    dupes <- unique(new_spectra$sample_id[duplicated(new_spectra$sample_id)])

    abort_horizons(c(
      "{.arg new_data}'s {.field sample_id}s must be unique to predict from an ensemble.",
      "x" = "{length(dupes)} repeat{?s}: {.val {utils::head(dupes, 5)}}.",
      "i" = "Give each row its own {.field sample_id}, or {.fn average} replicate scans first."
    ), kind = "input")

  }

  ## -------------------------------------------------------------------------
  ## Step 3: Every member predicts new_data (long frame, original scale)
  ## -------------------------------------------------------------------------
  ## Each member is one unit, as each configuration is in predict() on a fit;
  ## one that cannot predict stops the call (predict_members()).

  member_pred <- predict_members(object, members, new_spectra)
  records     <- attr(member_pred, "unit_records")
  flagged     <- attr(member_pred, "flagged")
  member_pred <- drop_block_reports(member_pred)

  ## A row any member could not use is not predicted by the ensemble
  usable <- usable_member_rows(member_pred, flagged)

  ## -------------------------------------------------------------------------
  ## Step 4: Combine member predictions by the meta-learner (per method)
  ## -------------------------------------------------------------------------
  ## One row per row of new_data, in its order; NA where nothing could be
  ## predicted. The interval columns are there whenever intervals were asked
  ## for and the ensemble has a CV+ bundle.

  method        <- object$ensemble$method
  outcome_range <- outcome_range_setting(object)
  uq            <- object$ensemble$uq
  intervals     <- !isFALSE(interval) && !is.null(uq)
  winsorized    <- NULL

  out <- tibble::tibble(sample_id = new_spectra$sample_id,
                        .pred     = rep(NA_real_, nrow(new_spectra)))

  if (intervals || isTRUE(interval)) {

    out$.pred_lower     <- rep(NA_real_, nrow(out))
    out$.pred_upper     <- rep(NA_real_, nrow(out))
    out$.interval_width <- rep(NA_real_, nrow(out))

  }

  ## Intervals asked for, and no CV+ bundle to build them from (#145)
  if (isTRUE(interval) && is.null(uq)) log_missing_intervals(collector, ensemble = TRUE)

  if (nrow(usable) > 0) {

    ## The combination is one unit: when it fails there is nothing to return
    combined <- run_unit(unit_step("combine", switch(
      method,

      weighted = combine_ensemble_weighted(usable, object$ensemble$weights,
                                           outcome_range),

      penalized = ,
      xgb       = combine_ensemble_metamodel(usable, members,
                                             object$ensemble$model,
                                             outcome_range)

      ### No default: the door validator refuses any other method.
    )), unit = "combination", id = method)

    records <- dplyr::bind_rows(records, combined$records)

    if (combined$failed) {

      abort_prediction_failed(records, "The ensemble cannot predict: its combination failed.")

    }

    point <- combined$value

    ## Deploy-time response-bound guardrail, applied ONCE at the combined
    ## output, as the ensemble's stored metrics were scored, and not at all
    ## when fit() ran with control_horizons(response_bound = FALSE). Members
    ## predict above without it (clamped to outcome_range only: their
    ## predictions are meta-learner features and must match the member OOF
    ## the meta-learner trained and the UQ fold models calibrated on, which
    ## the bound never touched); the physically-impossible-blow-up
    ## protection lands here, on the value a user actually receives. The 257
    ## g/kg escape this guards against was an ensemble output. Interval bounds
    ## are deliberately not bounded (uncertainty must not be truncated), so a
    ## point the bound clamped can sit below an upper bound it left alone —
    ## coherent, and documented.
    bound      <- served_response_bound(object)
    bounded    <- apply_response_bound(point$.pred, bound)
    winsorized <- winsorized_report(point$sample_id, point$.pred, bounded, bound)

    out$.pred[match(point$sample_id, out$sample_id)] <- bounded$values

    ## -----------------------------------------------------------------------
    ## Step 5: CV+ intervals, a unit of their own
    ## -----------------------------------------------------------------------
    ## The CV+ assembler reuses the Step-3 member predictions (members are
    ## never re-predicted) and returns sample_id-keyed interval columns, put
    ## in place by key, not by position. A failure leaves the bounds NA.

    if (intervals) {

      cv_plus <- run_unit(predict_ensemble_intervals(uq, usable, outcome_range),
                          unit = "intervals", id = "ensemble")

      records <- dplyr::bind_rows(records,
                                  cv_plus$records[cv_plus$records$type != "failure", , drop = FALSE])

      if (cv_plus$failed) {

        cause <- unit_failure_message(cv_plus$records, outside = NULL)

        log_warning(collector, "skipped",
                    "Prediction intervals (CV+) were not computed: {cause}")

      } else {

        bounds <- cv_plus$value
        at     <- match(bounds$sample_id, out$sample_id)

        out$.pred_lower[at]     <- bounds$.pred_lower
        out$.pred_upper[at]     <- bounds$.pred_upper
        out$.interval_width[at] <- bounds$.interval_width

        log_missing_bounds(collector, bounds)

      }

    }

  }

  ## -------------------------------------------------------------------------
  ## Step 6: Report, once per topic
  ## -------------------------------------------------------------------------

  log_prediction_reports(collector, records, flagged, list(winsorized))

  ## Conformal coverage on a selected training set, said only when intervals
  ## came back (#145)
  log_interval_quality(collector, object, intervals_returned(out))

  finish_predict(collector, out)

}

#' Collect a warning for the rows whose CV+ bounds are NA
#'
#' A row the members could predict but whose CV+ augmented set held a missing
#' value gets `NA` bounds (#145). Named in one `skipped` warning, beside the
#' rows that are `NA` because they were flagged.
#'
#' @param collector The call's collector.
#' @param bounds The CV+ interval columns, with `sample_id`.
#' @return `collector`, invisibly.
#' @keywords internal
#' @noRd
log_missing_bounds <- function(collector, bounds) {

  missing <- bounds$sample_id[is.na(bounds$.pred_lower) | is.na(bounds$.pred_upper)]

  if (length(missing) == 0) return(invisible(collector))

  n <- length(missing)

  log_warning(collector, "skipped", c(
    "Prediction intervals (CV+) were not computed for {n} sample{?s}: a fold model's prediction or a calibration residual was missing.",
    "i" = "{shown_ids(missing)}."
  ), ids = missing)

}

## ---------------------------------------------------------------------------
## combine_ensemble_weighted() — weighted-average combine (silent helper)
## ---------------------------------------------------------------------------

#' Combine member predictions by the ensemble weights
#'
#' The predict-time generalization of the `weighted` engine's train-time
#' combine (`fit_ensemble_weighted()`): join the per-member weights, then take
#' the weighted sum per sample. Clamped to the outcome's range, a floor at
#' zero under the default (#76).
#'
#' @param member_pred Long tibble from [predict_members()] (`config_id`,
#'   `sample_id`, `.pred`).
#' @param weights The ensemble weights tibble (`member`, `coef`).
#' @param outcome_range Numeric length-2 vector from
#'   [outcome_range_setting()]. Default `DEFAULT_OUTCOME_RANGE`.
#' @return A tibble: `sample_id`, `.pred` (ensemble point prediction).
#' @noRd
combine_ensemble_weighted <- function(member_pred, weights,
                                      outcome_range = DEFAULT_OUTCOME_RANGE) {

  joined <- member_pred |>
    dplyr::left_join(weights, by = c("config_id" = "member"))

  ## Every member has a weight: member_pred is built from weights$member, and
  ## the ensemble validator at predict()'s door refuses duplicate members and
  ## NA coefficients.

  out <- joined |>
    dplyr::group_by(.data$sample_id) |>
    dplyr::summarise(.pred = sum(.data$.pred * .data$coef),
                     .groups = "drop")

  out$.pred <- clamp_to_outcome_range(out$.pred, outcome_range)

  out

}

## ---------------------------------------------------------------------------
## combine_ensemble_metamodel() — meta-model combine (silent helper)
## ---------------------------------------------------------------------------

#' Combine member predictions through a fitted meta-model
#'
#' The predict-time generalization of the `penalized`/`xgb` engines' train-time
#' combine: widen the member predictions into the `member_<config_id>` matrix
#' the meta-model trained on, then run them THROUGH the fitted meta-workflow.
#' Clamped to the outcome's range, a floor at zero under the default (#76).
#'
#' The wide-frame columns are selected explicitly from the trained-on member
#' set (not from whatever the pivot happens to produce). Every member is
#' there: `predict_members()` returns every member or aborts, and `predict()`
#' combines only when there are rows to combine.
#'
#' @param member_pred Long tibble from [predict_members()].
#' @param members Character vector of the trained-on member `config_id`s.
#' @param model The fitted meta-workflow (`object$ensemble$model`).
#' @param outcome_range Numeric length-2 vector from
#'   [outcome_range_setting()]. Default `DEFAULT_OUTCOME_RANGE`.
#' @return A tibble: `sample_id`, `.pred` (ensemble point prediction).
#'   Aborts with class `horizons_error_internal` when the meta-model returns
#'   a different number of predictions than there are samples.
#' @noRd
combine_ensemble_metamodel <- function(member_pred, members, model,
                                       outcome_range = DEFAULT_OUTCOME_RANGE) {

  member_cols <- paste0("member_", members)

  wide <- member_pred |>
    dplyr::select("sample_id", "config_id", ".pred") |>
    tidyr::pivot_wider(names_from   = "config_id",
                       values_from  = ".pred",
                       names_prefix = "member_")

  combined <- stats::predict(
    model,
    new_data = wide[, member_cols, drop = FALSE]
  )$.pred

  ## Attached to wide$sample_id by position: the meta-model's predictions
  ## carry no key of their own.
  check_rows_aligned(
    what       = "Meta-model predictions",
    to         = "the samples the members predicted",
    n          = length(combined),
    n_expected = nrow(wide)
  )

  tibble::tibble(
    sample_id = wide$sample_id,
    .pred     = clamp_to_outcome_range(combined, outcome_range)
  )

}
