#' Pipeline: Validate Data for Modeling
#'
#' @description
#' Runs pre-flight checks on a configured `horizons_data` object before
#' expensive model evaluation. Checks sample sufficiency, outcome health,
#' predictor quality, and detects spectral and response outliers.
#'
#' @details
#' `validate()` is an advisory pre-flight report, run between `configure()`
#' and `evaluate()`. Running it is optional and nothing gates on its verdict:
#' `evaluate()` and `fit()` refuse invalid input themselves, including the
#' problems its ERROR checks report (a training part without more rows than
#' CV folds, an outcome with zero variance, and a Savitzky-Golay method in
#' the grid on a wavenumber axis with a gap in it, P011, which would run its
#' window across the gap). Detection is mandatory;
#' outlier removal is opt-in. The function populates the `validation`
#' section of the object and sets `validation$passed` based on whether any
#' ERROR-severity checks failed.
#'
#' **The rows counted:** the checks read the object `validate()` returns,
#' after any spectral removal it makes, except the two outlier detections
#' and the near-zero-variance check, which read the rows the screen ran on.
#' The sample-size and outcome-variance checks count its rows that the
#' modeling verbs model: those with an observed outcome that no step flagged
#' (`.flag`). The fold checks read the training part
#' `evaluate()`'s train/test split leaves of them, on the rule the verbs
#' apply: P001b is an ERROR when it has no more rows than CV folds, which
#' `evaluate()` and `fit()` refuse, and P002 a WARNING when an even split of
#' it into folds leaves fewer than 10 rows in a fold, as the verbs warn. A
#' training part P001b passes can still be refused once rows leave it after
#' the split: a response trim requested here, and `fit()`'s calibration set
#' when UQ or AD is on.
#'
#' **Severity levels:**
#'
#' - **ERROR**: A problem `evaluate()` and `fit()` refuse. `validation$passed`
#'   set to `FALSE`.
#' - **WARNING**: Noteworthy. Does not affect `passed`.
#' - **INFO**: Descriptive/detection results. Does not affect `passed`.
#'
#' **The report's status line:** "Status: FAILED" when an ERROR check
#' failed, so [evaluate()] and [fit()] would refuse the object as it stands;
#' "Status: PASSED with warnings" when none did and a WARNING check failed;
#' "Status: PASSED" when no ERROR or WARNING check failed. PASSED says only
#' that none of the ERROR checks failed. It says nothing about how good the
#' data are or how well models will fit them, and a training part can still
#' be refused once rows leave it after the split (see **The rows counted**
#' above). `validation$passed` records the same verdict, `FALSE` for FAILED;
#' [print()][print.horizons_data()] and [summary()][summary.horizons_data()]
#' show the failed checks counted by severity rather than the verdict.
#'
#' **Outlier detection:**
#'
#' Spectral outliers are detected via Mahalanobis distance on PCA scores
#' of the raw (unpreprocessed) spectral matrix, scaled to unit variance per
#' wavenumber. Each sample's squared distance is compared with its exact
#' in-sample reference distribution, a scaled Beta (Tracy, Young and Mason
#' 1992), rather than chi-squared, which ignores that the center and
#' covariance are estimated from the same samples and cannot flag any sample
#' when many components are kept for the sample count. The check runs from
#' three samples. Rows a step flagged (`.flag`) are left out of it, and of
#' the near-zero-variance check, as modeling leaves them out; a flagged row
#' is never removed as an outlier. Response outliers use IQR-based Tukey
#' fences on the outcome variable, over the unflagged rows too.
#'
#' **Response outliers are trimmed from the training partition, not here:**
#'
#' Spectral outliers are removed here, since the detector reads no labels.
#' They leave before any split, so the test set `evaluate()` later draws comes
#' from the screened rows; the tree and a note on the object's log say how
#' many were removed. Response outliers are not removed here. Fences computed
#' over the whole table would include the rows `evaluate()` later holds out as
#' its test set, and removing the rows outside them before any split exists
#' takes exactly the hardest cases out of the test set, chosen by their own
#' labels, so the test metrics come out optimistic (#77). So `validate()`
#' flags the rows outside the whole-table fences for information
#' (`response_ids`, check P006) and, when `remove_outliers` asks for response
#' removal, records the request in `validation$outliers$response_trim`.
#' `evaluate()` then draws its train/test split on the untrimmed rows,
#' computes the fences from the training partition's labels alone, and trims
#' the training rows outside them before any CV fold is drawn; test rows are
#' never removed on their labels. `fit()` reuses that split and those trimmed
#' rows, and its cold start applies the same rule. On an object already
#' evaluated, a request that differs from the trim `evaluate()` applied makes
#' `fit()` refuse until `evaluate()` runs again. A later `configure()` clears
#' the request with the rest of the verdict, since it was made for the outcome
#' being replaced.
#'
#' **Checks that cannot run:**
#'
#' When the spectral check cannot run (fewer than two predictor columns vary,
#' or too few samples) or the response check cannot (too few outcome values,
#' or an IQR of zero), its row in `validation$checks` reads "not run" and
#' says why, and the call raises one `horizons_warning_skipped` naming each,
#' after writing it to the object's log.
#'
#' **Idempotency:**
#'
#' Running `validate()` again replaces the verdict, the checks, the flagged
#' ids and the response-trim request, and says so in verbose output and a
#' note on the object's log. The removal record accumulates
#' instead: rows an earlier call removed are gone from the object and stay
#' gone, so their ids and detail rows are kept and this call's removals are
#' added to them. Re-validation operates on the reduced dataset.
#'
#' **Removal before modeling only:** removing outliers changes the rows the
#' splits and models of [evaluate()], [fit()] and [ensemble()] are keyed to,
#' so an evaluated, fitted or ensembled object is refused when there is
#' something to remove. Detection alone runs on one.
#'
#' @param x `horizons_data`. Configured object (must have `config$configs`).
#' @param remove_outliers `logical(1) or character(1)`. `FALSE` to detect
#'   only (default). `"spectral"` removes the spectral outliers from the
#'   object. `"response"` removes nothing here: it asks `evaluate()` (and
#'   `fit()`'s cold start) to trim, from the training partition only, the
#'   training rows outside Tukey fences computed on that partition's labels,
#'   with `response_threshold` as the multiplier. `TRUE` does both.
#' @param spectral_method `character(1)`. Spectral outlier detection method.
#'   Currently only `"mahalanobis"`. Default: `"mahalanobis"`.
#' @param spectral_threshold `numeric(1)`. The quantile of the squared
#'   Mahalanobis distance's exact in-sample reference distribution above
#'   which a sample is flagged. Default: `0.975`. A threshold low enough to
#'   flag every sample is refused when the spectral outliers are to be
#'   removed, since nothing would be left to model.
#' @param response_method `character(1)`. Response outlier detection method.
#'   Currently only `"iqr"`. Default: `"iqr"`.
#' @param response_threshold `numeric(1)`. IQR multiplier for Tukey fences,
#'   both the whole-table flags and the training-partition fences
#'   `evaluate()` trims by. Default: `1.5`.
#' @param verbose `logical(1)`. Print the report. Default:
#'   `getOption("horizons.verbose", TRUE)`, as every verb's.
#'
#' @return `horizons_data`. Same object with `validation` section populated:
#'   - `validation$passed`: `TRUE` if no ERROR checks failed (the report's
#'     PASSED; see Details). A record of this
#'     report; no modeling verb reads it
#'   - `validation$checks`: tibble of check results
#'   - `validation$outliers`: the ids this call flagged (`spectral_ids`,
#'     and `response_ids`, flagged on the whole table for information and
#'     never removed here); `response_trim`, the request for `evaluate()`
#'     when `remove_outliers` is `TRUE` or `"response"` (a list of the
#'     `outcome`, the `method` and the `threshold`), otherwise `NULL`; and
#'     the record of every removal so far (`removed_ids`, `removed`, and
#'     `removal_detail`, one row per removed sample with `sample_id`, the
#'     `reason` it was removed for, and the `spectral_threshold` in force).
#'     Only spectral outliers are removed, so `reason` is `"spectral"`.
#'   - `validation$timestamp`: when validation ran
#'
#' @seealso [exclude_samples()], which removes the samples you name, with
#'   the reason for each recorded on the log, and [keep_samples()], which
#'   keeps only the samples you name.
#'
#' @examples
#' \dontrun{
#' x |>
#'   configure(models = c("rf", "cubist")) |>
#'   validate() |>
#'   evaluate()
#'
#' # Remove spectral outliers, and trim response outliers from
#' # evaluate()'s training partition
#' x |> validate(remove_outliers = TRUE)
#'
#' # Remove only spectral outliers
#' x |> validate(remove_outliers = "spectral")
#' }
#'
#' @export
validate <- function(x,
                     remove_outliers    = FALSE,
                     spectral_method    = "mahalanobis",
                     spectral_threshold = 0.975,
                     response_method    = "iqr",
                     response_threshold = 1.5,
                     verbose            = getOption("horizons.verbose", TRUE)) {

  ## ---------------------------------------------------------------------------
  ## Step 0: (header moved to Step 15 — output after computation)
  ## ---------------------------------------------------------------------------

  ## ---------------------------------------------------------------------------
  ## Helper: record a single check result
  ## ---------------------------------------------------------------------------

  run_check <- function(check_id, description, condition, severity, value = NULL) {

    tibble::tibble(
      check_id    = check_id,
      description = description,
      status      = if (condition) "pass" else "fail",
      severity    = severity,
      value       = as.character(value %||% "")
    )

  }

  ## ---------------------------------------------------------------------------
  ## Step 1: Input validation
  ## ---------------------------------------------------------------------------

  ## 1.1 Class check ------------------------------------------------------------

  if (!inherits(x, "horizons_data")) {

    abort_horizons(
      "{.arg x} must be a horizons_data object, not {.obj_type_friendly {x}}.",
      kind = "input"
    )

  }

  ## 1.1b The object as it arrives (#234) ------------------------------------------

  x <- validate_horizons_data(x)

  check_arg(rlang::check_bool, verbose)

  ## 1.2 Config must exist ------------------------------------------------------

  if (is.null(x$config$configs)) {

    abort_horizons(c(
      "{.arg x} is not configured.",
      "i" = "Run {.fn configure} first."
    ), kind = "input")

  }

  ## 1.3 Validate arguments -----------------------------------------------------

  if (!isFALSE(remove_outliers) && !isTRUE(remove_outliers) &&
      !(rlang::is_string(remove_outliers) && remove_outliers %in% c("spectral", "response"))) {

    abort_horizons(c(
      "{.arg remove_outliers} must be {.code FALSE}, {.code TRUE}, {.val spectral} or {.val response}.",
      "x" = "Got {.code {paste(deparse(remove_outliers), collapse = ' ')}}."
    ), kind = "input")

  }

  if (!rlang::is_string(spectral_method) || spectral_method != "mahalanobis") {

    abort_horizons(c(
      "{.arg spectral_method} must be one of {.val mahalanobis}.",
      "x" = "Got {.code {paste(deparse(spectral_method), collapse = ' ')}}."
    ), kind = "input")

  }

  if (!rlang::is_string(response_method) || response_method != "iqr") {

    abort_horizons(c(
      "{.arg response_method} must be one of {.val iqr}.",
      "x" = "Got {.code {paste(deparse(response_method), collapse = ' ')}}."
    ), kind = "input")

  }

  ### Open intervals, which rlang's checkers cannot state.
  if (!is.numeric(spectral_threshold) || length(spectral_threshold) != 1 ||
      is.na(spectral_threshold) || spectral_threshold <= 0 || spectral_threshold >= 1) {

    abort_horizons(c(
      "{.arg spectral_threshold} must be a single number between 0 and 1, exclusive.",
      "x" = "Got {.code {paste(deparse(spectral_threshold), collapse = ' ')}}."
    ), kind = "input")

  }

  if (!is.numeric(response_threshold) || length(response_threshold) != 1 ||
      is.na(response_threshold) || response_threshold <= 0) {

    abort_horizons(c(
      "{.arg response_threshold} must be a single positive number.",
      "x" = "Got {.code {paste(deparse(response_threshold), collapse = ' ')}}."
    ), kind = "input")

  }

  collector <- log_open("validate")

  ## 1.4 Re-validation ----------------------------------------------------------
  ## What the user asked for: reported, not warned.

  revalidated <- !is.null(x$validation$passed)

  if (revalidated) {

    log_note(collector, "Replaced the previous validation.")

  }

  ## ---------------------------------------------------------------------------
  ## Step 2: The table as it arrives, its outcome and the folds
  ## ---------------------------------------------------------------------------

  analysis <- x$data$analysis

  ## Outcome extraction ---------------------------------------------------------

  ### The door validator has refused a configured object without exactly one
  ### outcome, or one whose column is not in the analysis table.
  outcome_col <- x$data$role_map$variable[x$data$role_map$role == "outcome"]

  ## CV folds from tuning config ------------------------------------------------

  ### A whole number of at least 2, which the door validator checks.
  cv_folds <- x$config$tuning$cv_folds

  ## ---------------------------------------------------------------------------
  ## Step 3: Initialize checks collector
  ## ---------------------------------------------------------------------------

  checks <- tibble::tibble(
    check_id    = character(0),
    description = character(0),
    status      = character(0),
    severity    = character(0),
    value       = character(0)
  )

  ## ---------------------------------------------------------------------------
  ## Step 4: P007 — Near-zero variance predictors (runs before PCA)
  ## ---------------------------------------------------------------------------

  predictor_cols <- x$data$role_map$variable[x$data$role_map$role == "predictor"]
  predictor_cols <- intersect(predictor_cols, names(analysis))

  ## A flagged row is one a step could not use, and modeling leaves it out,
  ## so the predictor checks and the spectral outlier check read the other
  ## rows. The same rows in both, so the columns the PCA scales are the ones
  ## that vary among the rows it sees. A flagged row is never removed as an
  ## outlier.
  clean_analysis <- analysis[!flagged_rows(analysis), , drop = FALSE]

  nzv_cols <- character(0)
  if (length(predictor_cols) > 0) {

    variances <- vapply(
      clean_analysis[, predictor_cols, drop = FALSE],
      function(col) {
        non_na <- col[!is.na(col)]
        if (length(non_na) < 2) return(NA_real_)
        stats::var(non_na)
      },
      numeric(1)
    )

    nzv_cols <- predictor_cols[!is.na(variances) & variances < 1e-10]

  }

  checks <- rbind(checks, run_check(
    "P007", "Near-zero variance predictors",
    condition = length(nzv_cols) == 0,
    severity  = "WARNING",
    value     = as.character(length(nzv_cols))
  ))

  ## ---------------------------------------------------------------------------
  ## Step 4b: Spectral outliers, detected and, when asked, removed
  ## ---------------------------------------------------------------------------
  ## Before anything is counted, so the sample-size and outcome-variance
  ## checks below score the rows validate() returns, the ones evaluate() gets.
  ## Only spectral outliers leave the object here, since that detector reads
  ## no labels; response outliers are never removed here (Step 12, #77).

  spectral <- detect_spectral_outliers(
    analysis       = clean_analysis,
    predictor_cols = predictor_cols,
    nzv_cols       = nzv_cols,
    threshold      = spectral_threshold
  )

  spectral_outlier_ids <- spectral$ids

  ### A check that could not run says so, here and in the report, rather
  ### than reading as one that found nothing.
  if (!is.null(spectral$skipped)) {

    log_warning(collector, "skipped",
                "Spectral outlier detection did not run: {spectral$skipped}.")

  }

  remove_spectral <- isTRUE(remove_outliers) || identical(remove_outliers, "spectral")
  trim_response   <- isTRUE(remove_outliers) || identical(remove_outliers, "response")

  removed_ids    <- character(0)
  removal_detail <- NULL
  did_remove     <- FALSE

  if (remove_spectral && length(spectral_outlier_ids) > 0) {

    ## A low threshold can flag every row the check saw, and removing them
    ## would leave nothing to model. The threshold is the user's, so it is
    ## refused here, by name, rather than reaching subset_rows()'s tripwire
    ## as a bug. Flagged rows are never removed, and never modeled either.
    if (length(spectral_outlier_ids) == nrow(clean_analysis)) {

      abort_horizons(c(
        "{.arg spectral_threshold} = {spectral_threshold} flags every sample the check reads as a spectral outlier, so removing them would leave none to model.",
        "i" = "Raise {.arg spectral_threshold} (the default is 0.975), or keep the samples with {.code remove_outliers = FALSE}."
      ), kind = "input")

    }

    ## Removing rows from an evaluated or fitted object would strand its
    ## splits; refused here, where the rows would change, so an object with
    ## nothing to remove is still validated.
    check_unpromoted(x)

    ## validate() records the removal in x$validation$outliers below.
    x <- subset_rows(x, keep = !x$data$analysis$sample_id %in% spectral_outlier_ids)

    removal_detail <- tibble::tibble(
      sample_id          = spectral_outlier_ids,
      reason             = "spectral",
      spectral_threshold = as.numeric(spectral_threshold)
    )

    removed_ids <- spectral_outlier_ids
    did_remove  <- TRUE

    ## The screen runs before any split, so a later test set is drawn from
    ## the rows it leaves. Said on the log, which every later verb carries,
    ## and in the tree; a note, since removing them was the user's call.
    log_note(collector, c(
      "Removed {length(removed_ids)} spectral outlier{?s} before any split: the rows a later test set is drawn from are the ones left.",
      "i" = "Samples: {shown_ids(removed_ids)}.",
      "i" = "Each sample and the threshold it was removed at are in this row's {.field detail}."
    ), ids = removed_ids, detail = removal_detail)

  }

  ## ---------------------------------------------------------------------------
  ## Step 4c: The table returned, and the rows the verbs model
  ## ---------------------------------------------------------------------------
  ## Every check below reads the table validate() returns, but P006's
  ## detection, which reads the rows the screen ran on, as P007 and P005 do.
  ## The sample-size checks count what evaluate() and fit() count: the rows
  ## with an observed outcome and no flag (modelling_mask(), the rule
  ## modelling_rows() applies), and the training part evaluate()'s split
  ## leaves of them, drawn at the root evaluate() takes by default.

  returned     <- x$data$analysis
  n_total      <- nrow(returned)
  outcome_vals <- returned[[outcome_col]]

  modelled <- modelling_mask(returned, outcome_col)
  n_model  <- sum(modelled)
  n_train  <- training_part_rows(returned, outcome_col, seed = recorded_seed(x) %||% 0L,
                                 cv_folds = cv_folds)

  ## ---------------------------------------------------------------------------
  ## Step 5: P001 — Recommended sample count (n_model)
  ## ---------------------------------------------------------------------------

  checks <- rbind(checks, run_check(
    "P001", "Recommended sample count",
    condition = n_model >= 50,
    severity  = "WARNING",
    value     = as.character(n_model)
  ))

  ## ---------------------------------------------------------------------------
  ## Step 6: P001b — CV feasibility (n_train)
  ## ---------------------------------------------------------------------------
  ## The fold rule evaluate() and fit() refuse on (check_fold_rows()).

  checks <- rbind(checks, run_check(
    "P001b", "Feasible CV split",
    condition = is_foldable(n_train, cv_folds),
    severity  = "ERROR",
    value     = paste0(n_train, " training rows (need > ", cv_folds, ")")
  ))

  ## ---------------------------------------------------------------------------
  ## Step 7: P002 — Samples per CV fold (n_train)
  ## ---------------------------------------------------------------------------
  ## The verbs warn when the smallest assessment fold has fewer than
  ## SMALL_FOLD_ROWS rows (log_small_folds()). An even split of the training
  ## part has floor(n_train / cv_folds) in its smallest fold; a stratified one
  ## can have a row or so fewer.

  samples_per_fold <- floor(n_train / cv_folds)

  checks <- rbind(checks, run_check(
    "P002", "Samples per CV fold",
    condition = samples_per_fold >= SMALL_FOLD_ROWS,
    severity  = "WARNING",
    value     = paste0("~", samples_per_fold)
  ))

  ## ---------------------------------------------------------------------------
  ## Step 8: P003 — Outcome variance
  ## ---------------------------------------------------------------------------

  outcome_complete <- outcome_vals[modelled]
  outcome_var      <- if (length(outcome_complete) >= 2) stats::var(outcome_complete) else 0

  checks <- rbind(checks, run_check(
    "P003", "Outcome variance",
    condition = outcome_var > 0,
    severity  = "ERROR",
    value     = format(outcome_var, digits = 4)
  ))

  ## ---------------------------------------------------------------------------
  ## Step 9: P004 — Outcome NA proportion
  ## ---------------------------------------------------------------------------

  n_na     <- sum(is.na(outcome_vals))
  pct_na   <- round(100 * n_na / n_total, 1)

  checks <- rbind(checks, run_check(
    "P004", "Outcome NA proportion",
    condition = pct_na <= 20,
    severity  = "WARNING",
    value     = paste0(n_na, "/", n_total, " (", pct_na, "%)")
  ))

  ## ---------------------------------------------------------------------------
  ## Step 10: P005 — Spectral outliers (detected in Step 4b)
  ## ---------------------------------------------------------------------------

  checks <- rbind(checks, run_check(
    "P005", "Spectral outliers",
    condition = TRUE,
    severity  = "INFO",
    value     = if (is.null(spectral$skipped)) {
      paste0(length(spectral_outlier_ids), " flagged")
    } else {
      paste0("not run: ", spectral$skipped)
    }
  ))

  ## ---------------------------------------------------------------------------
  ## Step 11: P006 — Response outlier detection
  ## ---------------------------------------------------------------------------

  ### Flagged rows are left out, as P005, P007 and evaluate()'s trim leave
  ### them out.
  response <- detect_response_outliers(
    analysis    = clean_analysis,
    outcome_col = outcome_col,
    threshold   = response_threshold
  )

  response_outlier_ids <- response$ids
  response_skipped     <- response$skipped

  if (!is.null(response_skipped)) {

    log_warning(collector, "skipped",
                "Response outlier detection did not run: {response_skipped}.")

  }

  checks <- rbind(checks, run_check(
    "P006", "Response outliers",
    condition = TRUE,
    severity  = "INFO",
    value     = if (is.null(response_skipped)) {
      paste0(length(response_outlier_ids), " flagged")
    } else {
      paste0("not run: ", response_skipped)
    }
  ))

  ## ---------------------------------------------------------------------------
  ## Step 11b: P010 — Cubist feasibility at full resolution
  ## ---------------------------------------------------------------------------

  n_pred_cols        <- length(predictor_cols)
  n_cells            <- n_total * n_pred_cols
  cubist_flagged_ids <- check_cubist_feasibility(
    configs      = x$config$configs,
    n_total      = n_total,
    n_predictors = n_pred_cols,
    max_cells    = CUBIST_MAX_CELLS
  )

  checks <- rbind(checks, run_check(
    "P010", "Cubist feasibility at full resolution",
    condition = length(cubist_flagged_ids) == 0,
    severity  = "WARNING",
    value     = paste0(length(cubist_flagged_ids), " config(s); ", n_total, " x ",
                       n_pred_cols, " = ", format(n_cells, big.mark = ",", scientific = FALSE),
                       " cells")
  ))

  ## ---------------------------------------------------------------------------
  ## Step 11c: P011 — No Savitzky-Golay window across a gap in the axis
  ## ---------------------------------------------------------------------------
  ## The rule evaluate() and fit() refuse on (check_window_gaps()), for every
  ## configuration of the grid.

  window   <- window_gaps(x)
  n_gaps   <- NROW(window$gaps)
  window_n <- if (length(window$methods)) paste(window$methods, collapse = ", ") else "none"

  checks <- rbind(checks, run_check(
    "P011", "No window method across a gap",
    condition = n_gaps == 0L || length(window$methods) == 0L,
    severity  = "ERROR",
    value     = paste0(n_gaps, " gap(s) in the axis; window methods: ", window_n)
  ))

  ## ---------------------------------------------------------------------------
  ## Step 12: The response-trim request
  ## ---------------------------------------------------------------------------
  ## Response outliers are never removed here (#77): the fences above span
  ## every row, including the rows evaluate() will hold out, so removing on
  ## them would take the test set's hardest cases out by their own labels. A
  ## response request is recorded instead, and evaluate() trims the training
  ## partition on fences from its labels alone.
  ##
  ## The request evaluate() and fit()'s cold start read. The outcome is
  ## recorded so a request can never be applied to another outcome's labels;
  ## configure() clears it with the verdict anyway.
  response_trim <- if (trim_response) {
    list(outcome   = outcome_col,
         method    = response_method,
         threshold = as.numeric(response_threshold))
  } else {
    NULL
  }

  ## ---------------------------------------------------------------------------
  ## Step 13: Determine passed/failed
  ## ---------------------------------------------------------------------------

  error_checks <- checks[checks$severity == "ERROR" & checks$status == "fail", ]
  passed       <- nrow(error_checks) == 0

  has_warnings <- any(checks$severity == "WARNING" & checks$status == "fail")

  ## ---------------------------------------------------------------------------
  ## Step 14: Store results
  ## ---------------------------------------------------------------------------

  x$validation$passed    <- passed
  x$validation$timestamp <- Sys.time()

  ## Reorder for cleaner display; blank severity on passing checks
  checks <- checks[, c("description", "status", "severity", "value", "check_id")]
  checks$severity[checks$status == "pass"] <- ""
  x$validation$checks <- checks

  ## The flags and the trim request are this call's; the removal record
  ## accumulates. Rows an earlier call removed (possibly before a
  ## re-configure) are gone from the object and stay gone, so their record is
  ## kept and this call's removals are added to it.
  prior <- x$validation$outliers

  all_removed_ids <- union(prior$removed_ids %||% character(0), removed_ids)
  all_detail      <- if (is.null(prior$removal_detail) && is.null(removal_detail)) {
    NULL
  } else {
    dplyr::bind_rows(prior$removal_detail, removal_detail)
  }

  ### Single-bracket assignment of list(value) keeps the key when value is NULL.
  x$validation$outliers["spectral_ids"]   <- list(spectral_outlier_ids)
  x$validation$outliers["response_ids"]   <- list(response_outlier_ids)
  x$validation$outliers["response_trim"]  <- list(response_trim)
  x$validation$outliers["removed_ids"]    <- list(all_removed_ids)
  x$validation$outliers["removal_detail"] <- list(all_detail)
  x$validation$outliers["removed"]        <- list(isTRUE(prior$removed) || did_remove)

  ## ---------------------------------------------------------------------------
  ## Step 14b: Re-validate structural integrity
  ## ---------------------------------------------------------------------------

  x <- validate_horizons_data(x)

  x$log <- log_close(collector, x$log)

  ## ---------------------------------------------------------------------------
  ## Step 15: CLI output
  ## ---------------------------------------------------------------------------

  if (verbose) {

    cat(paste0("\u251C\u2500 ", cli::style_bold("Validating"), "...\n"))

    if (revalidated) {

      cat(paste0("\u2502  \u251C\u2500 Replaced the previous validation\n"))

    }

    ## Sample checks --------------------------------------------------------------

    ### The rows the verbs model, of the rows returned when some are left out
    p001 <- checks[checks$check_id == "P001", ]
    sym  <- if (p001$status == "pass") cli::col_green("\u2713") else cli::col_yellow("\u26A0")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Samples: ", n_model,
               if (n_model < n_total) paste0(" of ", n_total, " modeled"),
               " (\u2265 50)\n"))

    p001b <- checks[checks$check_id == "P001b", ]
    sym   <- if (p001b$status == "pass") cli::col_green("\u2713") else cli::col_red("\u2717")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " CV feasibility: ", n_train,
               " training rows for ", cv_folds, " folds (need > ", cv_folds, ")\n"))

    ## Outcome checks -------------------------------------------------------------

    p003 <- checks[checks$check_id == "P003", ]
    sym  <- if (p003$status == "pass") cli::col_green("\u2713") else cli::col_red("\u2717")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Outcome variance: ",
               format(outcome_var, digits = 4), "\n"))

    p004 <- checks[checks$check_id == "P004", ]
    sym  <- if (p004$status == "pass") cli::col_green("\u2713") else cli::col_yellow("\u26A0")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Missing: ", n_na, "/", n_total,
               " (", pct_na, "%)\n"))

    ## Predictor checks -----------------------------------------------------------

    p007 <- checks[checks$check_id == "P007", ]
    sym  <- if (p007$status == "pass") cli::col_green("\u2713") else cli::col_yellow("\u26A0")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Near-zero variance: ",
               length(nzv_cols), "\n"))

    p010 <- checks[checks$check_id == "P010", ]
    sym  <- if (p010$status == "pass") cli::col_green("\u2713") else cli::col_yellow("\u26A0")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Cubist feasibility: ",
               n_total, " x ", n_pred_cols, " cells, ",
               length(cubist_flagged_ids), " config(s) flagged\n"))

    p011 <- checks[checks$check_id == "P011", ]
    sym  <- if (p011$status == "pass") cli::col_green("\u2713") else cli::col_red("\u2717")
    cat(paste0("\u2502  \u251C\u2500 ", sym, " Window across a gap: ",
               if (p011$status == "pass") "none" else {
                 paste0(window_n, " on an axis with ", n_gaps, " gap", if (n_gaps != 1) "s")
               }, "\n"))

    ## Outlier detection ----------------------------------------------------------

    cat(paste0("\u2502  \u251C\u2500 ",
               cli::col_cyan("\u2139"), " Spectral outliers: ",
               if (is.null(spectral$skipped)) length(spectral_outlier_ids) else "not run", "\n"))

    cat(paste0("\u2502  \u251C\u2500 ",
               cli::col_cyan("\u2139"), " Response outliers: ",
               if (is.null(response_skipped)) length(response_outlier_ids) else "not run",
               if (!is.null(response_trim)) " on the whole table, not removed" else "",
               "\n"))

    ## Where the request goes, so nobody reads the count above as rows gone
    if (!is.null(response_trim)) {

      cat(paste0("\u2502  \u2502  \u2514\u2500 Trim requested: evaluate() fences its training ",
                 "partition (", format(response_trim$threshold), " x IQR) and trims ",
                 "training rows only; test rows untouched\n"))

    }

    ## Outlier removal summary ----------------------------------------------------

    if (did_remove) {

      cat(paste0("\u2502  \u251C\u2500 Removed ", length(removed_ids), " spectral outlier",
                 if (length(removed_ids) != 1) "s", " before any split\n"))
      cat(paste0("\u2502  \u251C\u2500 ", x$data$n_rows, " samples remaining, which a later test set is drawn from\n"))

    }

    ## Status line ----------------------------------------------------------------

    status_str <- if (!passed) {
      cli::style_bold(cli::col_red("FAILED"))
    } else if (has_warnings) {
      cli::style_bold(cli::col_yellow("PASSED with warnings"))
    } else {
      cli::style_bold(cli::col_green("PASSED"))
    }

    cat(paste0("\u2502  \u2514\u2500 Status: ", status_str, "\n"))
    cat("\u2502\n")

  }

  signal_log(collector, x)

  ## ---------------------------------------------------------------------------
  ## Return
  ## ---------------------------------------------------------------------------

  invisible(x)

}


## =============================================================================
## Internal helpers
## =============================================================================


#' Detect spectral outliers via Mahalanobis distance on PCA scores
#'
#' @description
#' Computes PCA on the raw spectral matrix (scaled to unit variance per
#' wavenumber), retains components capturing 99% of variance, then flags
#' samples whose squared Mahalanobis distance exceeds the `threshold`
#' quantile of its exact in-sample reference distribution.
#'
#' @details
#' The center and covariance are estimated from the same samples the
#' distances are computed for, so the distances are not chi-squared: each
#' is `(n - 1)^2 / n` times a Beta(`k / 2`, `(n - k - 1) / 2`) variable
#' (Tracy, Young and Mason 1992), bounded above by `(n - 1)^2 / n`. The
#' chi-squared cutoff exceeds that bound when `k` is large for `n`, so it
#' could flag nothing (#227). The Beta exists whenever `k <= n - 2`, which
#' the cap below guarantees, so the check runs whenever the cap leaves a
#' component: from three samples.
#'
#' @param analysis `tibble`. The rows to check: the analysis table less its
#'   flagged rows.
#' @param predictor_cols `character`. Predictor column names.
#' @param nzv_cols `character`. Near-zero variance columns to exclude.
#' @param threshold `numeric(1)`. The reference distribution's quantile
#'   (0-1).
#'
#' @return `list`: `ids`, the `sample_id` values flagged, and `skipped`,
#'   `NULL` when the check ran, otherwise why it could not.
#'
#' @noRd
detect_spectral_outliers <- function(analysis, predictor_cols, nzv_cols, threshold) {

  ## Exclude near-zero variance columns
  clean_cols <- setdiff(predictor_cols, nzv_cols)

  if (length(clean_cols) < 2) {

    return(list(ids = character(0),
                skipped = "fewer than 2 predictor columns vary"))

  }

  n <- nrow(analysis)

  ## The cap below keeps k <= n - 2, so with fewer than three samples it
  ## leaves no component to test.
  if (n - 2 < 1) {

    return(list(ids = character(0),
                skipped = paste0("too few samples (", n, ")")))

  }

  ## PCA on raw spectra, scaled to unit variance per wavenumber
  ## Scaling ensures equal weighting so high-variance regions (e.g., water bands)
  ## don't dominate detection. Catches instrumentation-driven outliers.
  spectra_matrix <- as.matrix(analysis[, clean_cols, drop = FALSE])

  pca <- stats::prcomp(spectra_matrix, scale. = TRUE)

  ## Retain components capturing 99% variance, capped. The cumulative share
  ## ends at 1, so some component reaches 99%.
  cumvar <- cumsum(pca$sdev^2) / sum(pca$sdev^2)
  k <- which(cumvar >= 0.99)[1]

  k <- min(k, n - 2, 50)

  ## The scores' covariance is diagonal, with the kept components' positive
  ## variances, so it is never singular.
  scores <- pca$x[, 1:k, drop = FALSE]
  center <- colMeans(scores)
  S      <- stats::cov(scores)

  ## Distances against the exact in-sample reference ---------------------------

  distances <- stats::mahalanobis(scores, center, S)
  cutoff    <- (n - 1)^2 / n * stats::qbeta(threshold, k / 2, (n - k - 1) / 2)

  list(ids = analysis$sample_id[distances > cutoff], skipped = NULL)

}


#' Detect response outliers via IQR-based Tukey fences
#'
#' @description
#' Flags outcome values outside `[Q1 - threshold*IQR, Q3 + threshold*IQR]`,
#' with the fences from [tukey_fences()] over the whole table. Only non-NA
#' outcome values are considered for fence computation. `validate()` reports
#' these flags and removes nothing on them (#77); `evaluate()` computes its
#' own fences on the training partition.
#'
#' @param analysis `tibble`. The analysis table.
#' @param outcome_col `character(1)`. Name of the outcome column.
#' @param threshold `numeric(1)`. IQR multiplier.
#'
#' @return `list`: `ids`, the `sample_id` values flagged, and `skipped`,
#'   `NULL` when the check ran, otherwise why it could not.
#'
#' @noRd
detect_response_outliers <- function(analysis, outcome_col, threshold) {

  outcome_vals <- analysis[[outcome_col]]
  fences       <- tukey_fences(outcome_vals, threshold)

  if (identical(fences$skipped, "too_few")) {

    return(list(ids = character(0),
                skipped = paste0("too few outcome values (", fences$n, ")")))

  }

  if (identical(fences$skipped, "zero_iqr")) {

    return(list(ids = character(0), skipped = "the outcome's IQR is zero"))

  }

  outlier_mask <- !is.na(outcome_vals) &
    (outcome_vals < fences$lower | outcome_vals > fences$upper)

  list(ids = analysis$sample_id[outlier_mask], skipped = NULL)

}


#' Tukey fences on a set of outcome values
#'
#' @description
#' `[Q1 - threshold*IQR, Q3 + threshold*IQR]` over the non-NA values. The one
#' fence rule shared by `validate()`'s whole-table flags and the
#' training-partition trim `evaluate()` and `fit()`'s cold start apply
#' ([trim_training_responses()]), so the two cannot drift apart.
#'
#' @param values `numeric`. Outcome values; `NA` is ignored.
#' @param threshold `numeric(1)`. IQR multiplier.
#'
#' @return `list` with `lower` and `upper` (`NA` when skipped), `n` (the
#'   non-NA values the fences were computed over), and `skipped`: `NA`, or
#'   `"too_few"` (fewer than four values) or `"zero_iqr"` (an IQR of zero, or
#'   near it), when no fences can be drawn.
#'
#' @noRd
tukey_fences <- function(values, threshold) {

  values <- values[!is.na(values)]
  n      <- length(values)

  if (n < 4) {

    return(list(lower = NA_real_, upper = NA_real_, n = n, skipped = "too_few"))

  }

  q   <- stats::quantile(values, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]

  if (iqr < sqrt(.Machine$double.eps)) {

    return(list(lower = NA_real_, upper = NA_real_, n = n, skipped = "zero_iqr"))

  }

  list(lower   = q[1] - threshold * iqr,
       upper   = q[2] + threshold * iqr,
       n       = n,
       skipped = NA_character_)

}


#' Flag cubist configs at risk of not finishing on a large predictor table
#'
#' @description
#' Cubist fits a linear model in every rule, so its cost grows sharply with
#' predictor count in a way most other `MODEL_SPECS` entries do not (see
#' `CUBIST_MAX_CELLS` in `R/constants.R` for the measurement this threshold
#' is set from). Flags configuration rows that pair `model == "cubist"` with
#' `feature_selection == "none"` — i.e. no dimension reduction ahead of
#' Cubist — once the analysis table's cell count exceeds `max_cells`.
#'
#' @param configs `tibble`. `x$config$configs`, with `model` and
#'   `feature_selection` columns.
#' @param n_total `integer(1)`. `nrow(analysis)`.
#' @param n_predictors `integer(1)`. Predictor column count.
#' @param max_cells `numeric(1)`. Cell-count (`n_total * n_predictors`)
#'   threshold above which cubist + `"none"` configs are flagged.
#'
#' @return `character`. `config_id` values of flagged rows (`character(0)`
#'   if none, including when the table is below `max_cells`).
#'
#' @noRd
check_cubist_feasibility <- function(configs, n_total, n_predictors, max_cells) {

  if ((n_total * n_predictors) <= max_cells) return(character(0))

  flagged <- configs$model == "cubist" & configs$feature_selection == "none"

  configs$config_id[flagged]

}
