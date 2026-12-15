## -----------------------------------------------------------------------------
## class-core.R: S3 class constructors for horizons objects
## -----------------------------------------------------------------------------
##
## Class hierarchy:
##   horizons_data → horizons_eval → horizons_fit → horizons_ensemble
##
## This file contains internal constructors (new_*) that build the object
## structure. User-facing constructors (spectra(), etc.) live in pipeline-*.R.
##
## -----------------------------------------------------------------------------


#' Internal constructor for horizons_data class
#'
#' @description
#' Builds the foundational 8-section object structure for horizons workflows.
#' This is a low-level constructor that assembles the object without validation.
#' User-facing constructors like `spectra()` call this internally after input
#' checking.
#'
#' @details
#' The horizons_data class is the base of the class hierarchy (horizons_data →
#' horizons_eval → horizons_fit → horizons_ensemble). This constructor
#' initializes all 8 sections with either provided values or NULL defaults:
#'
#' 1. **data**: The analysis tibble, role_map, the stored counts and the
#'    standardization record
#' 2. **config**: Model configurations and tuning parameters
#' 3. **validation**: Pre-flight check results and outlier tracking
#' 4. **evaluation**: Model comparison results (populated by evaluate())
#' 5. **models**: Fitted workflows and UQ models (populated by fit())
#' 6. **ensemble**: Optional stacked ensemble (populated by ensemble())
#' 7. **selection**: The record of a draw from a reference pool, `NULL`
#'    unless the object came from `select_training()`
#' 8. **log**: What the verbs reported, and the data verbs' record of each
#'    call: the sources and settings the object was made with
#'
#' The selection record is a list with `settings` (every lever the draw used),
#' `reconciliation` (which of the targets' wavenumbers the training set has:
#' the library's columns they share, and those the library lacks),
#' `search` (the axis distances were measured on, and whether a cached space
#' was used), `pool` (row count and an id hash of the source pool),
#' `library` (where the library came from), `depth` (the depth restriction as
#' applied), `units` (the photometric comparison), `membership` (one
#' row per target-property-pool_id draw, with distance and rank), `groups`
#' (one row per scope group, carrying its target and pool ids), `pool_sizes`
#' (drawn and available per property), `target_distances`, `resemblance`,
#' `exclusions` (twins dropped from a neighborhood), `n_excluded_union` (twin
#' rows removed from the union), `short_draws` (draws that fell short of `k`),
#' `clustering` and `timestamp`. When rows leave afterwards, `set_analysis()`
#' recomputes the row-level parts and records `rows_removed`.
#'
#' Derived values (n_rows, n_predictors, n_responses) are
#' computed from the provided data rather than passed as arguments. This
#' ensures consistency and prevents mismatches between metadata and actual
#' data.
#'
#' This function does NOT validate inputs. Call [validate_horizons_data()]
#' after construction to verify structural integrity.
#'
#' @param analysis `tibble or NULL.` The analysis data in wide format with
#'   sample_id column and wavelength columns as predictors. Default: `NULL`.
#' @param role_map `tibble or NULL.` Maps variable names to roles (id,
#'   predictor, outcome, response, meta). Must have columns `variable` and
#'   `role`. Default: `NULL`.
#'
#' @return `horizons_data`. An unvalidated horizons_data object with class
#'   `c("horizons_data", "list")`.
#'
#' @seealso [validate_horizons_data()] for structural validation,
#'   `spectra()` for user-facing construction.
#'
#' @noRd
new_horizons_data <- function(analysis = NULL,
                              role_map = NULL) {

 ## ----------------------------------------------------------------------------
 ## Compute derived counts from role_map
 ## ----------------------------------------------------------------------------

  if (!is.null(role_map)) {

    n_predictors <- sum(role_map$role == "predictor", na.rm = TRUE)
    n_responses  <- sum(role_map$role == "response", na.rm = TRUE)

  } else {

    n_predictors <- NULL
    n_responses  <- NULL

  }

  n_rows <- if (!is.null(analysis)) nrow(analysis) else NULL


  ## ---------------------------------------------------------------------------
  ## Build object structure
  ## ---------------------------------------------------------------------------

  obj <- list(

    ## -------------------------------------------------------------------------
    ## Section 1: DATA — The canonical modeling table
    ## -------------------------------------------------------------------------

    data = list(analysis        = analysis,
                role_map        = role_map,
                n_rows          = n_rows,
                n_predictors    = n_predictors,
                n_responses     = n_responses,

                ## Written by standardize(): what the verbs read of how the
                ## spectra were standardized (see ?standardize). NULL until
                ## then.
                standardization = NULL),

    ## -------------------------------------------------------------------------
    ## Section 2: CONFIG — Model configurations
    ## -------------------------------------------------------------------------

    config = list(configs   = NULL,
                  n_configs = NULL,

                  ## Same shape and defaults as configure() writes.
                  tuning = list(cv_folds            = 5L,
                                grid_size           = 10L,
                                bayesian_iter       = 15L,
                                final_bayesian_iter = DEFAULT_FINAL_BAYES_ITER,
                                ranges              = merge_ranges(NULL),
                                max_weights         = DEFAULT_MAX_WEIGHTS),

                  ## Written by configure(): list(sg_window, pca_threshold),
                  ## the settings build_recipe() applies to every config.
                  ## NULL until then; see recipe_settings().
                  recipe = NULL,

                  ## Written by configure(): numeric(2), the outcome's
                  ## physical range every prediction is clamped to (#76).
                  ## NULL until then; see outcome_range_setting().
                  outcome_range = NULL,

                  ## Written by configure(): the arguments it was given
                  ## (outcome, models, transformations, preprocessing,
                  ## feature_selection).
                  expansion = NULL),

    ## -------------------------------------------------------------------------
    ## Section 3: VALIDATION — Pre-flight check results
    ## -------------------------------------------------------------------------

    validation = list(passed    = NULL,
                      checks    = NULL,
                      timestamp = NULL,

                      ## response_trim: validate()'s request that evaluate()
                      ## trim response outliers from its training partition
                      ## (list(outcome, method, threshold)), or NULL (#77)
                      outliers = list(spectral_ids   = NULL,
                                      response_ids   = NULL,
                                      response_trim  = NULL,
                                      removed_ids    = NULL,
                                      removal_detail = NULL,
                                      removed        = FALSE)),

    ## -------------------------------------------------------------------------
    ## Section 4: EVALUATION — Model comparison results (horizons_eval+)
    ## -------------------------------------------------------------------------

    ## Populated by evaluate(); keys mirror what it writes. fit()'s cold start
    ## (#45) writes the same keys less the run provenance, with screened FALSE.
    ## The six results tables are empty_tables()'s (R/utils-tables.R).
    evaluation = list(results          = NULL,  ## tibble: one row per config: status, runtime_secs
                      metrics          = NULL,  ## tibble: cv, test and train value of each metric, eighteen rows per scored config
                      params           = NULL,  ## tibble: every candidate's tuned parameters, the chosen one marked
                      search           = NULL,  ## tibble: one row per config: the prune gate's reading, the Bayesian search's iterations and end
                      notes            = NULL,  ## tibble: each config's error, distinct warnings and the package's notes
                      candidates       = NULL,  ## tibble: every candidate's cross-validated metrics, the chosen one marked
                      scoring          = NULL,  ## list: schema, settings and data the configs were scored under; NULL on a cold start
                      best_config      = NULL,  ## character: top config_id
                      metric           = NULL,  ## character: the metric configs were tuned and ranked by; read with [["metric"]], since $ partially matches metrics when it is missing
                      screened         = NULL,  ## logical: TRUE if evaluate() ranked the configs, FALSE for fit()'s cold start
                      split            = NULL,  ## rsplit: train/test partition fit() reuses, less any training rows response_trim trimmed; its data only the id and outcome columns (rebuild_split() restores the rows)
                      n_train          = NULL,  ## integer: training rows after any trim
                      n_test           = NULL,  ## integer
                      response_trim    = NULL,  ## list: the training-partition response trim and its fences, or NULL when none was requested (#77)
                      response_bound   = NULL,  ## numeric: the response bound, by fit()'s rule from the training part, recorded whether or not the test and training metrics were scored under it; NULL on a cold start
                      workers          = NULL,  ## integer: the daemons connected when the run began, 1 when sequential
                      layout           = NULL,  ## list: how the run was laid out across the daemons (workers_per_config, width, groups, unused, order, reruns), NULL when sequential or nothing was left to run
                      recipe           = NULL,  ## list: sg_window, sg_window_cm, pca_threshold the configs ran with
                      seed             = NULL,  ## integer: the run's root seed, which every draw is seeded from with its name; fit() takes it unless given one
                      seed_rule        = NULL,  ## integer: SEED_RULE, the version of the rule that turned the root into each draw's seed
                      control          = NULL,  ## horizons_control evaluate() ran with, or NULL
                      runtime_secs     = NULL,  ## numeric
                      timestamp        = NULL), ## POSIXct

    ## -------------------------------------------------------------------------
    ## Section 5: MODELS — Finalized models + UQ (horizons_fit+)
    ## -------------------------------------------------------------------------

    ## Populated by fit(); keys mirror what it writes. The six results tables
    ## are empty_tables("models")'s (R/utils-tables.R).
    models = list(workflows         = NULL,  ## list of butchered fitted workflows
                  n_models          = NULL,  ## integer
                  best_config       = NULL,  ## character: top config_id (best-first order)
                  metric            = NULL,  ## character: the metric members were ranked and re-tuned by
                  predictor_schema  = NULL,  ## character: training-axis predictor columns
                  response_bound    = NULL,  ## numeric: deploy-time winsorization bound (compute_response_bound(): max + 0.5 * (max - anchor), capped at a finite upper bound of outcome_range)
                  cv_predictions    = NULL,  ## tibble: .row, sample_id, .fold, config_id, .pred_trans, truth, .pred
                  test_predictions  = NULL,  ## tibble: sample_id, config_id, truth, .pred (as scored and served), .pred_unbounded
                  results           = NULL,  ## tibble: one row per member: status, the CV-above-test check, runtime_secs
                  metrics           = NULL,  ## tibble: cv (out-of-fold), test and train value of each metric, eighteen rows per member that succeeded
                  params            = NULL,  ## tibble: every candidate's tuned parameters, the kept one marked; with the re-tune off the point kept
                  search            = NULL,  ## tibble: one row per member: how its re-tune started, its Bayesian search's iterations and end, whether it moved
                  notes             = NULL,  ## tibble: each member's error, distinct warnings and the package's notes
                  candidates        = NULL,  ## tibble: every candidate the re-tune scored, the kept one marked; none with the re-tune off
                  uq                = NULL,  ## list of UQ bundles (one per config), or NULL
                  ad                = NULL,  ## list of AD bundles (one per config), or NULL
                  selection_present = NULL,  ## logical: training rows came from select_training()
                  seed              = NULL,  ## integer: the run's root seed; ensemble() and a re-fit take it unless given one
                  seed_rule         = NULL,  ## integer: SEED_RULE
                  workers           = NULL,  ## integer: the daemons connected when the run began, 1 when sequential
                  layout            = NULL,  ## list: how the run was laid out across the daemons, as evaluation's, NULL when sequential
                  control           = NULL,  ## horizons_control fit() ran with, or NULL
                  timestamp         = NULL,  ## POSIXct
                  runtime_secs      = NULL), ## numeric

    ## -------------------------------------------------------------------------
    ## Section 6: ENSEMBLE — Optional ensemble (horizons_ensemble)
    ## -------------------------------------------------------------------------

    ## Populated by ensemble(); shape mirrors build_ensemble_contract().
    ensemble = list(method          = NULL,
                    model           = NULL,   ## weights tibble (weighted) or trained workflow (penalized/xgb)
                    weights         = NULL,
                    predictions     = NULL,   ## tibble: sample_id, .pred (as scored and served), .pred_unbounded, truth
                    metrics         = NULL,   ## tibble: .metric, .estimator, .estimate, n_bounded
                    member_metrics  = NULL,   ## tibble: .metric, .estimator, .estimate, config_id, n_bounded
                    improvement     = NULL,
                    oof_predictions = NULL,
                    optimize        = NULL,   ## build-time optimize flag (for UQ fold re-derivation)
                    seed            = NULL,   ## integer: the run's root seed, which fit_ensemble_uq() re-derives the CV+ units' seeds from
                    seed_rule       = NULL,   ## integer: SEED_RULE
                    uq              = NULL,   ## CV+ conformal bundle from fit_ensemble_uq(), or NULL
                    control         = NULL,   ## horizons_control ensemble() ran with, or NULL
                    warnings        = NULL,   ## the ensemble's own warnings, as a member's, or NULL
                    timestamp       = NULL,
                    runtime_secs    = NULL),

    ## -------------------------------------------------------------------------
    ## Section 7: SELECTION — The record of a draw from a reference pool
    ## -------------------------------------------------------------------------

    ## Populated by select_training(); NULL on every object that never went
    ## through the verb. Shape is checked by validate_horizons_data().
    selection = NULL,

    ## -------------------------------------------------------------------------
    ## Section 8: LOG — What the verbs reported
    ## -------------------------------------------------------------------------

    ## Every verb appends the warnings it raised and the notes it reported,
    ## and the data verbs a note recording each call; nothing resets it (see
    ## ?horizons_conditions).
    log = new_log()
  )


  ## -------------------------------------------------------------------------
  ## Set class and return
  ## -------------------------------------------------------------------------

  class(obj) <- c("horizons_data", "list")

  obj

}


#' Structural validator for horizons_data objects
#'
#' @description
#' Checks structural integrity of a horizons_data object. Silent on success;
#' on failure it collects every finding and aborts once with all of them in
#' the condition (`horizons_error_validation`, see [abort_validation()]).
#'
#' @details
#' This validator checks structural requirements, not data quality. It ensures
#' the object is well-formed and internally consistent. Data quality checks
#' (outlier detection, response distribution, etc.) belong in separate
#' diagnostic functions.
#'
#' **Stages.** `spectra()`, `parse_ids()` and `standardize()` run before
#' replicate scans have been collapsed to one row per sample, so more than
#' one row can legitimately share a `sample_id` (Bruker's own OPUS naming
#' does this: `S100-1.0` and `S100-1.1` both become `S100-1` once the
#' extension is stripped). Those three verbs call this validator with
#' `stage = "raw"`, where a duplicate or `NA` `sample_id` passes silently:
#' data legal at one stage is not warned about for what a later verb will
#' refuse. `average()` is where replicates collapse, so from `average()`
#' onward (`average()`, `add_response()`, `configure()`, `validate()`,
#' `select_training()`, and every other caller) the default `stage = "full"`
#' applies, and the same conditions abort.
#'
#' **Validation checks performed:**
#'
#' 1. **Pairing**: If `analysis` exists, `role_map` must also exist (and vice
#'    versa). This is a gate check — failure here aborts immediately, since
#'    subsequent checks depend on both being present.
#'
#' 2. **sample_id presence**: The column must exist in `analysis`. Always an
#'    error, in both stages.
#'
#' 3. **sample_id missingness**: NA values in `sample_id`. An error at
#'    `stage = "full"`; not checked at `stage = "raw"`, where
#'    `parse_ids(too_few = "na")` documents leaving unmatched filenames
#'    unresolved.
#'
#' 4. **sample_id uniqueness**: Duplicate `sample_id` values (NAs excluded;
#'    see check 3). An error at `stage = "full"`, naming the duplicates and
#'    pointing at [average()]; not checked at `stage = "raw"`.
#'
#' 5. **Spectral columns**: In a row not flagged (`.flag`), the columns of
#'    the axis (role = "predictor", and role = "masked" for a band kept and
#'    never modeled, [axis_columns()]) must not contain `NA` or `Inf`
#'    values, and the spectrum must have spread over its predictors: one
#'    whose every value is equal is refused, by the rule `standardize()`
#'    flags by ([unusable_spectra()]). An object with masked columns has at
#'    least one predictor. Checked at `stage = "full"`, and not when
#'    `spectra = FALSE`: a non-finite value outside `standardize()`'s
#'    eventual trim range is legitimately still there before the trim runs,
#'    and `standardize()` flags a spectrum with a non-finite value left after
#'    trimming and resampling, or with no spread. `average()`, which runs
#'    before `standardize()` in the documented order, passes
#'    `spectra = FALSE`; every other full-stage caller checks the spectra.
#'    The first 3 problematic columns, or the first 5 flat spectra, are
#'    named.
#'
#' 6. **Wavelength naming and order**: Every name on the axis, predictor or
#'    masked, must be a
#'    wavenumber (`wn_<number>` or a bare number, #121) and parse to a
#'    distinct numeric value, in strictly decreasing order across both roles
#'    (e.g., 4000, 3998, 3996...). A name that does not parse (`wn_X4000`, two decimal
#'    points) or a value that repeats (`600` and `600.0`) is named directly
#'    rather than folded into a generic "must be strictly decreasing"
#'    message. Always checked, in both stages.
#'
#' 7. **role_map completeness**: Every column in `analysis` must appear in
#'    `role_map`, and every `role_map` row must name a real column
#'    (predictors) or a real non-predictor column. Missing columns are
#'    listed. Always checked.
#'
#' 8. **role_map uniqueness**: Every `analysis` column has exactly one
#'    `role_map` row. A column named twice (whatever the roles) makes
#'    `role_map$role[role_map$variable == x]` ambiguous to every consumer
#'    that expects a scalar, and lets a column silently fall through
#'    `build_recipe()`'s `outcome ~ .` as an unintended predictor. Always
#'    checked.
#'
#' 9. **Single id role, on `sample_id`**: Exactly one variable must have
#'    role = "id", and it must be `sample_id`. Zero or multiple id roles
#'    both fail, as does an id role on any other column: the recipe, `fit()`
#'    and `predict()` find the id column by role, while this validator and
#'    the row writers read `sample_id` by name.
#'
#' 10. **Role vocabulary**: Every role is one of `id`, `predictor`,
#'     `masked`, `outcome`, `response`, `meta`. A typo'd role makes a column invisible
#'     to every consumer, so it fails here rather than silently. A
#'     `covariate` role is refused with its own message, which points at
#'     `meta`: horizons does not model covariates, and `meta` carries a
#'     column without modeling it.
#'
#' 11. **Outcome cardinality**: At most one variable has role = "outcome"
#'     (invariant I3).
#'
#' 12. **Stored counts**: `n_rows`, `n_predictors` and `n_responses`, when
#'     present, equal the values recomputed from `analysis` and `role_map`.
#'     The contract treats these as derived; the implementation stores them,
#'     so they are checked.
#'
#' 13. **Selection record**: when `x$selection` is non-NULL it must be a list
#'     carrying `settings` (a list) plus `membership`, `groups`,
#'     `pool_sizes`, `target_distances` and `exclusions` (data frames, each
#'     with the columns its consumers index by name), and every retained
#'     `pool_id` it names must be a `sample_id` in `analysis` (I4b). Shape
#'     and containment only — the contents are the verb's business.
#'
#' 14. **Configuration**: on a configured object (unless `config = FALSE`),
#'     the checks in [config_findings()]: unique configuration ids, known
#'     models, transformations, preprocessing and feature selection, a usable
#'     outcome range, the four tuning budgets as whole numbers (at least 2
#'     folds), a weight budget of at least 1 or `Inf`, valid recipe
#'     settings, one outcome, and a response-trim
#'     request for that outcome with a usable threshold. Every class
#'     validator reaches these through the chain.
#'
#' 15. **No provenance**: an object carrying a `provenance` slot was made
#'     before it was retired, and is refused with the remedy of re-running
#'     the pipeline: the verbs read the standardization record from
#'     `data$standardization` and the history from the log, so its record
#'     would go unread.
#'
#' 16. **Standardization record**: a `data$standardization` that records a
#'     convex-hull baseline carries its `baseline_range`, two numbers, the
#'     range the hull was fitted over, which `select_training()` compares
#'     (#107).
#'
#' **No rows**: an `analysis` with no rows is refused at either stage,
#' straight after the pairing gate, as an input error (`horizons_error_input`,
#' [abort_no_rows()]) rather than a validation error: the object is
#' well-formed, and the remedy is the step that emptied it. So every verb
#' that validates at its door refuses zero rows the same way; `predict()`
#' does not validate `new_data`, and gives zero rows for zero rows.
#'
#' Empty objects (both analysis and role_map NULL, and no `config$configs`)
#' pass validation — this allows for incremental object construction. The
#' selection record is checked even on an otherwise empty object. A
#' configured object with no data is checked as a configured object
#' (#257): its configuration's findings, among them the outcome role it
#' lacks, and its selection record's.
#'
#' @param x `horizons_data`. The object to validate.
#' @param stage `character(1)`. `"full"` (default) or `"raw"`. See Details.
#' @param config `logical(1)`. Check the configuration of a configured
#'   object (see [config_findings()]). `configure()` passes `FALSE`, since
#'   rewriting the configuration is the remedy for a bad one.
#' @param spectra `logical(1)`. At `stage = "full"`, check the spectra of
#'   the rows not flagged (check 5). `average()` passes `FALSE`: it runs
#'   before `standardize()` in the documented order, and `standardize()` is
#'   where an unusable spectrum is decided and flagged, the remedy the
#'   finding names.
#' @param call The frame the error reports: the verb that validated.
#'
#' @return `horizons_data`. The input object, unchanged, if validation
#'   passes. Aborts with class `horizons_error_validation` if it fails, and
#'   with class `horizons_error_input` when `analysis` has no rows.
#'
#' @seealso [new_horizons_data()] for object construction.
#'
#' @noRd
validate_horizons_data <- function(x,
                                   stage   = c("full", "raw"),
                                   config  = TRUE,
                                   spectra = TRUE,
                                   call    = rlang::caller_env()) {

  stage <- match.arg(stage)

  ## Checked once the object is configured. configure() validates with
  ## config = FALSE, since rewriting the configuration is the remedy for a bad
  ## one.
  check_config <- isTRUE(config) && !is.null(x$config$configs)

  ## ---------------------------------------------------------------------------
  ## Selection record — checked whether or not the object carries data
  ## ---------------------------------------------------------------------------

  selection_errors <- check_selection_shape(x$selection, x$data$analysis$sample_id)

  ## ---------------------------------------------------------------------------
  ## An object with no data
  ## ---------------------------------------------------------------------------
  ## One nothing has been done to, being built up, has only its selection
  ## record to check. One that is configured is checked as a configured
  ## object, with its configuration's findings, the outcome role it lacks
  ## among them (#257): no verb returns one, so it is a modeled object with
  ## its data removed by hand.

  if (is.null(x$data$analysis) && is.null(x$data$role_map)) {

    errors <- c(selection_errors, if (check_config) config_findings(x))

    if (length(errors) > 0) {

      abort_validation(errors, call = call)

    }

    return(x)

  }

  ## ---------------------------------------------------------------------------
  ## Gate check: analysis and role_map must be paired
  ## ---------------------------------------------------------------------------

  has_analysis <- !is.null(x$data$analysis)
  has_role_map <- !is.null(x$data$role_map)

  if (has_analysis && !has_role_map) {

    abort_validation(cli::format_inline("Object has {.field analysis} but no {.field role_map}"),
                     call = call)

  }

  if (has_role_map && !has_analysis) {

    abort_validation(cli::format_inline("Object has {.field role_map} but no {.field analysis}"),
                     call = call)

  }

  ## ---------------------------------------------------------------------------
  ## Gate check: the analysis table has rows
  ## ---------------------------------------------------------------------------
  ## Nothing is malformed in a table with no rows, but no verb can work on
  ## one, and each would otherwise give a cause of its own (an NA outcome, a
  ## flag, a QC drop) or pass it on. So it is one input refusal, at every
  ## door this validator guards. predict() reads new_data without it, and
  ## returns zero rows for zero rows.

  if (nrow(x$data$analysis) == 0) abort_no_rows(call = call)

  ## ---------------------------------------------------------------------------
  ## Collect findings
  ## ---------------------------------------------------------------------------

  errors   <- selection_errors
  analysis <- x$data$analysis

  ## The log ----
  ## Every object carries one from spectra() on; nothing resets it.

  if (!is.data.frame(x$log) || !all(names(new_log()) %in% names(x$log))) {

    errors <- c(errors, cli::format_inline(
      "The object has no {.field log}, or its log is not the table the verbs write ({.field {names(new_log())}})"
    ))

  }

  ## Provenance ----
  ## Retired: how an object was made is its data verbs' notes on the log, and
  ## the standardization record is data$standardization. An object still
  ## carrying the slot was made by an earlier version, whose record the verbs
  ## no longer read, so it would pass as never standardized.

  if ("provenance" %in% names(x)) {

    errors <- c(errors, cli::format_inline(
      "The object carries a {.field provenance} slot, which horizons no longer writes: it was made by an earlier version. Re-run the pipeline from {.fn spectra}."
    ))

  }

  ## The standardization record ----
  ## A record that says the spectra carry a convex-hull baseline holds the
  ## range the hull was fitted over, which select_training() compares between
  ## a library and its targets (#107); standardize() always writes it.

  std <- x$data$standardization

  if (is.list(std) && isTRUE(std$baseline)) {

    hull <- std$baseline_range

    if (!(is.numeric(hull) && length(hull) == 2 && !anyNA(hull))) {

      errors <- c(errors, cli::format_inline(
        "{.field data$standardization} records a convex-hull baseline but no {.field baseline_range} (two numbers), the range the hull was fitted over"
      ))

    }

  }

  ## Flagged rows ----
  ## A step that keeps a sample it cannot use marks it in .flag (NA for a
  ## clean row, else the step), a meta column that exists once a row is
  ## flagged. Flagged rows may hold non-finite predictors; the modeling
  ## verbs leave them out (modelling_rows()).

  flagged <- rep(FALSE, nrow(analysis))

  if (".flag" %in% names(analysis)) {

    flag_role <- x$data$role_map$role[x$data$role_map$variable %in% ".flag"]

    if (!identical(flag_role, "meta") || !is.character(analysis$.flag)) {

      errors <- c(errors, cli::format_inline(
        "{.field .flag} must be a character column with the {.field meta} role"
      ))

    } else {

      flagged <- !is.na(analysis$.flag)

    }

  }
  role_map <- x$data$role_map

  ## sample_id checks ----
  ## Replicate scans share an id until average() collapses them, so at the raw
  ## stage a duplicate or NA id is the designed input and passes silently; the
  ## verbs that need unique ids (average(), then every verb at the full stage)
  ## refuse them at their door.

  if (!"sample_id" %in% names(analysis)) {

    errors <- c(errors, cli::format_inline("Column {.field sample_id} missing from {.field analysis}"))

  } else if (stage == "full") {

    na_id_count <- sum(is.na(analysis$sample_id))

    if (na_id_count > 0) {

      errors <- c(errors, cli::format_inline("{na_id_count} NA {.field sample_id} value{?s}; give every row an id in the source, or with {.fn parse_ids}"))

    }

    ## Duplicates, NAs excluded (reported above, not also as duplicates of
    ## each other). The first 5 are named: at library scale the full list is
    ## unreadable.

    non_na_ids <- analysis$sample_id[!is.na(analysis$sample_id)]
    dup_ids    <- unique(non_na_ids[duplicated(non_na_ids)])

    if (length(dup_ids) > 0) {

      dup_str <- paste(utils::head(dup_ids, 5), collapse = ", ")

      if (length(dup_ids) > 5) {

        dup_str <- paste0(dup_str, ", and ", length(dup_ids) - 5, " more")

      }

      errors <- c(errors, cli::format_inline(
        "Duplicate {.field sample_id} values: {dup_str}. Use {.fn average} to aggregate replicates, or check your data."
      ))

    }

  }

  ## Wavelength column checks --------------------------------------------------
  ## Over the axis: the predictors and any masked columns between them
  ## (axis_columns()). A masked column is measured and never modeled, but the
  ## transform's windows read it beside its modeled neighbors.

  predictor_vars <- role_map$variable[role_map$role %in% "predictor"]
  axis_vars      <- axis_columns(role_map)
  masked_vars    <- masked_columns(role_map)

  # Guard against role_map columns missing from analysis -----------------------
  # A masked column missing is reported with the other non-predictors below.

  missing_predictors <- setdiff(predictor_vars, names(analysis))

  if (length(missing_predictors) > 0) {

    col_list <- paste(missing_predictors[1:min(5, length(missing_predictors))], collapse = ", ")
    errors   <- c(errors, cli::format_inline("Predictors in {.field role_map} missing from {.field analysis}: {col_list}"))
    predictor_vars <- intersect(predictor_vars, names(analysis))

  }

  axis_vars   <- intersect(axis_vars, names(analysis))
  masked_vars <- intersect(masked_vars, names(analysis))

  # Masked columns need a predictor beside them -------------------------------

  if (length(masked_vars) > 0 && length(predictor_vars) == 0) {

    errors <- c(errors, cli::format_inline(
      "{.field role_map} masks {length(masked_vars)} spectral column{?s} and has no predictor: at least one column of the axis must be modeled"
    ))

  }

  ### Flagged rows are left out of the non-finite check below.
  axis_cols <- analysis[!flagged, axis_vars, drop = FALSE]

  # Check for NA, Inf and no spread — full stage only ------------------------
  # A non-finite value outside standardize()'s trim range is legitimately
  # there before the trim runs (Inf no less than NA); standardize() flags a
  # row with a non-finite value that survives trimming and resampling, or
  # with no spread. average() runs before it in the documented order and
  # passes spectra = FALSE; every other full-stage caller enforces this.
  # Each finding names the columns by their role, predictor or masked.

  if (stage != "raw" && isTRUE(spectra)) {

    for (role_cols in list(list(cols = predictor_vars, what = "predictor"),
                           list(cols = masked_vars,    what = "masked"))) {

      if (length(role_cols$cols) == 0) next

      na_check <- sapply(axis_cols[role_cols$cols], function(col) any(is.na(col)))

      if (any(na_check)) {

        na_cols  <- names(na_check)[na_check]
        col_list <- paste(na_cols[1:min(3, length(na_cols))], collapse = ", ")
        errors   <- c(errors, cli::format_inline("NA values in {role_cols$what} columns: {col_list}; trim them off with {.fn standardize}, or fix the source spectra"))

      }

      inf_check <- sapply(axis_cols[role_cols$cols], function(col) any(is.infinite(col)))

      if (any(inf_check)) {

        inf_cols <- names(inf_check)[inf_check]
        col_list <- paste(inf_cols[1:min(3, length(inf_cols))], collapse = ", ")
        errors   <- c(errors, cli::format_inline("Infinite values in {role_cols$what} columns: {col_list}; trim them off with {.fn standardize}, or fix the source spectra"))

      }

    }

    ### The rule standardize() flags by; the non-finite rows are named above
    flat <- unusable_spectra(axis_cols, masked = axis_vars %in% masked_vars) %in% "no spread"

    if (any(flat)) {

      n_flat   <- sum(flat)
      flat_ids <- analysis$sample_id[!flagged][flat]
      errors   <- c(errors, cli::format_inline(
        "{n_flat} spectr{?um/a} with no spread (every value equal): {shown_ids(flat_ids)}; {.fn standardize} flags {cli::qty(n_flat)}{?it/them}, or fix the source spectra"
      ))

    }

  }

  # Check wavelength naming and order ---------------------------------------
  # Every column of the axis is a wavenumber, named wn_<number> or a bare
  # number (#121): the spectral steps and the grid comparisons read the axis
  # from the names, so a name that does not parse would leave its band's
  # place unchecked. The order holds across the two roles, so a masked band
  # sits between its neighbors.

  if (length(axis_vars) > 0) {

    wn_num <- wn_values(axis_vars)

    ## A name that does not parse is named directly, rather than reaching
    ## `diff()` as NA or disappearing into a generic message. The first 5 are
    ## named: an axis of 1,700 such names is unreadable in full.

    unparseable <- axis_vars[is.na(wn_num)]

    if (length(unparseable) > 0) {

      col_list <- paste(utils::head(unparseable, 5), collapse = ", ")

      if (length(unparseable) > 5) {

        col_list <- paste0(col_list, ", and ", length(unparseable) - 5, " more")

      }

      errors <- c(errors, cli::format_inline(
        "{cli::qty(length(unparseable))}Predictor column name{?s} that {?does/do} not parse as a wavenumber: {col_list}"
      ))

    } else if (length(wn_num) > 1) {

      ## Two columns naming the same wavenumber (e.g. "600" and "600.0")
      ## trivially fail strict decrease once sorted; name every column in
      ## the pair (not just the later occurrence duplicated() flags) rather
      ## than reporting the generic order failure.

      dup_wn <- axis_vars[wn_num %in% wn_num[duplicated(wn_num)]]

      if (length(dup_wn) > 0) {

        errors <- c(errors, cli::format_inline("Duplicate wavenumber columns: {shown_ids(dup_wn)}"))

      } else if (!all(diff(wn_num) < 0)) {

        errors <- c(errors, cli::format_inline("Wavelength columns must be in strictly decreasing order"))

      }

    }

  }

  ## role_map completeness checks ----------------------------------------------

  # Columns in analysis but not in role_map
  missing_from_role_map <- setdiff(names(analysis), role_map$variable)

  if (length(missing_from_role_map) > 0) {

    errors <- c(errors, cli::format_inline("Columns missing from {.field role_map}: {shown_ids(missing_from_role_map)}"))

  }

  # Columns in role_map but not in analysis (non-predictors already handled above)
  non_predictor_vars     <- role_map$variable[!role_map$role %in% "predictor"]
  missing_from_analysis  <- setdiff(non_predictor_vars, names(analysis))

  if (length(missing_from_analysis) > 0) {

    errors <- c(errors, cli::format_inline("Non-predictor columns in {.field role_map} missing from {.field analysis}: {shown_ids(missing_from_analysis)}"))

  }

  # Every analysis column has exactly one role_map row (not just at least
  # one, checked above). A duplicated variable makes
  # role_map$role[role_map$variable == x] ambiguous, and lets the column
  # fall through build_recipe()'s `outcome ~ .` as an unregistered predictor
  # rather than failing loudly.

  dup_role_map_vars <- unique(role_map$variable[duplicated(role_map$variable)])

  if (length(dup_role_map_vars) > 0) {

    errors <- c(errors, cli::format_inline(
      "{cli::qty(length(dup_role_map_vars))}Column{?s} with more than one {.field role_map} row: {shown_ids(dup_role_map_vars)}"
    ))

  }

  ## Rows with no role ---------------------------------------------------------
  ## A role map edited by hand can hold an NA role; the checks below read the
  ## roles with %in%, as axis_columns() does, so none of them fails on it. On
  ## an object a verb built, which stores its counts, a predictor or response
  ## column given an NA role no longer counts as one, so the stored counts
  ## check below is a second finding.

  na_role_vars <- role_map$variable[is.na(role_map$role)]

  if (length(na_role_vars) > 0) {

    errors <- c(errors, cli::format_inline(
      "{cli::qty(length(na_role_vars))}Column{?s} with an {.code NA} role in {.field role_map}: {shown_ids(na_role_vars)}"
    ))

  }

  ## id role checks ------------------------------------------------------------

  n_id_roles <- sum(role_map$role %in% "id")

  if (n_id_roles == 0) {

    errors <- c(errors, cli::format_inline("No {.field id} role found in {.field role_map}"))

  } else if (n_id_roles > 1) {

    errors <- c(errors, cli::format_inline("Multiple {.field id} roles in {.field role_map} (exactly one required)"))

  } else {

    ## The recipe, fit() and predict() find the id column by its role; this
    ## validator, the row writers and the joins read it by name. Requiring
    ## the role to sit on sample_id is what makes the two the same column.

    id_var <- role_map$variable[role_map$role %in% "id"]

    if (!isTRUE(id_var == "sample_id")) {

      errors <- c(errors, cli::format_inline("The {.field id} role is on {.field {id_var}}; it must be on {.field sample_id}"))

    }

  }

  ## Role vocabulary checks ----------------------------------------------------

  ## `masked` is a spectral column kept on the axis and never modeled
  ## (axis_columns()), which standardize(remove_water = TRUE) writes.
  valid_roles   <- c("id", "predictor", "masked", "outcome", "response", "meta")

  ## horizons does not model covariates. A column given that role is refused
  ## by name, pointing at the role that carries it, rather than reported as
  ## one more unknown role.
  covariate_vars <- role_map$variable[role_map$role %in% "covariate"]

  if (length(covariate_vars) > 0) {

    n_cov  <- length(covariate_vars)
    errors <- c(errors, cli::format_inline(
      "{cli::qty(n_cov)}Column{?s} with the {.field covariate} role, which horizons does not model: {shown_ids(covariate_vars)}. Give {cli::qty(n_cov)}{?it/them} the {.field meta} role, which carries a column without modeling it."
    ))

  }

  unknown_roles <- setdiff(unique(role_map$role[!is.na(role_map$role)]), c(valid_roles, "covariate"))

  if (length(unknown_roles) > 0) {

    role_list <- paste(unknown_roles, collapse = ", ")
    known     <- paste(valid_roles, collapse = ", ")
    errors    <- c(errors, cli::format_inline("Unknown roles in {.field role_map}: {role_list} (expected one of: {known})"))

  }

  ## Outcome cardinality checks ------------------------------------------------

  n_outcome_roles <- sum(role_map$role %in% "outcome")

  if (n_outcome_roles > 1) {

    outcome_vars <- role_map$variable[role_map$role %in% "outcome"]
    errors       <- c(errors, cli::format_inline("Multiple {.field outcome} roles in {.field role_map} (at most one allowed): {shown_ids(outcome_vars)}"))

  }

  ## Stored count checks -------------------------------------------------------
  ## The contract calls these derived; the implementation stores them. The
  ## constructor and recount_data() write them from the table and the role
  ## map, so counts that disagree were edited by hand, and are checked here.

  stored <- list(n_rows       = x$data$n_rows,
                 n_predictors = x$data$n_predictors,
                 n_responses  = x$data$n_responses)

  actual <- list(n_rows       = nrow(analysis),
                 n_predictors = sum(role_map$role == "predictor", na.rm = TRUE),
                 n_responses  = sum(role_map$role == "response",  na.rm = TRUE))

  for (count_name in names(stored)) {

    value <- stored[[count_name]]

    if (is.null(value)) {

      next

    }

    if (length(value) != 1 || !is.numeric(value) || value != actual[[count_name]]) {

      errors <- c(errors, cli::format_inline(
        "Stored {.field {count_name}} ({paste(value, collapse = ', ')}) does not match the data ({actual[[count_name]]})"
      ))

    }
  }

  ## Configuration --------------------------------------------------------------

  if (check_config) {

    errors <- c(errors, config_findings(x))

  }

  ## ---------------------------------------------------------------------------
  ## Abort on any finding, or return
  ## ---------------------------------------------------------------------------

  if (length(errors) > 0) {

    abort_validation(errors, call = call)

  }

  x

}


#' Refuse a table with no rows
#'
#' @description
#' The one refusal for zero rows: [validate_horizons_data()] raises it at the
#' door of every verb that validates there, and [modelling_rows()] for a
#' table that reaches it empty. An input error, since the object is
#' well-formed and the rows went missing upstream; the remedy is the step
#' that emptied it. A verb that takes two objects raises it again naming the
#' argument that had none ([validate_select_input()]).
#'
#' @param arg,what [Character(1) or `NULL`.] The argument that had no rows
#'   and what it is (`"library"`, `"the pool"`), for a verb that takes more
#'   than one object; `NULL` says "The data".
#' @param parent The condition this one is raised again from, or `NULL`.
#' @param call The frame the refusal reports: the verb's.
#' @return Does not return; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
abort_no_rows <- function(arg = NULL, what = NULL, parent = NULL, call = rlang::caller_env()) {

  subject <- if (is.null(arg)) "The data" else "{.arg {arg}}, {what},"

  abort_horizons(c(
    paste(subject, "has no rows."),
    "i" = "Check the filter, join or source that left it empty."
  ), kind = "input", parent = parent, call = call)

}


## ---------------------------------------------------------------------------
## control_finding() — The control a verb recorded
## ---------------------------------------------------------------------------

#' A finding when a slot's recorded control is not one
#'
#' @param control The slot's `control` key.
#' @param slot Character(1). The slot, for the message.
#' @return Character, empty when `control` is `NULL` or a `horizons_control`.
#' @noRd
control_finding <- function(control, slot) {

  if (is.null(control) || inherits(control, "horizons_control")) return(character())

  cli::format_inline("{.field {slot}$control} must be NULL or a {.cls horizons_control}")

}


## ---------------------------------------------------------------------------
## ad_bundle_ok() — The shape predict() needs of an AD bundle
## ---------------------------------------------------------------------------

#' Whether an applicability-domain bundle has the shape predict() reads
#'
#' The centroid and thresholds, and the covariance in the form the bundle
#' names ([compute_ad_metadata()]): a square `cov_matrix` of the centroid's
#' length (`"full"`), or a `scale` of that length, a `basis` with that many
#' rows and fewer columns, one of `values` per basis column and a `lambda` in
#' (0, 1] (`"low_rank"`).
#'
#' @param bundle One entry of `models$ad`.
#' @return `TRUE` or `FALSE`.
#' @seealso [validate_horizons_fit()]
#' @noRd
ad_bundle_ok <- function(bundle) {

  if (!is.list(bundle)) return(FALSE)

  centroid   <- bundle$centroid
  thresholds <- bundle$ad_thresholds
  p          <- length(centroid)

  common <- is.numeric(centroid) && p > 0 && !anyNA(centroid) &&
    is.numeric(thresholds) && length(thresholds) == 4 && !anyNA(thresholds) &&
    !is.unsorted(thresholds)

  if (!common || !rlang::is_string(bundle$form)) return(FALSE)

  ## The covariance in the form compute_ad_metadata() chose
  switch(bundle$form,

    full = {
      cov_matrix <- bundle$cov_matrix
      is.matrix(cov_matrix) && is.numeric(cov_matrix) &&
        nrow(cov_matrix) == p && ncol(cov_matrix) == p
    },

    low_rank = {
      basis <- bundle$basis
      is.numeric(bundle$scale) && length(bundle$scale) == p && !anyNA(bundle$scale) &&
        is.matrix(basis) && is.numeric(basis) && nrow(basis) == p && ncol(basis) < p &&
        is.numeric(bundle$values) && length(bundle$values) == ncol(basis) &&
        !anyNA(bundle$values) &&
        rlang::is_scalar_double(bundle$lambda) && !is.na(bundle$lambda) &&
        bundle$lambda > 0 && bundle$lambda <= 1
    },

    FALSE
  )

}


## ---------------------------------------------------------------------------
## config_findings() — The configuration a configured object must carry
## ---------------------------------------------------------------------------

#' Findings on a configured object's configuration
#'
#' @description
#' What every verb after `configure()` reads from `config` and `validation`,
#' checked once at the door instead of where each value is used: a usable
#' outcome range, a tuning record whose four budgets are whole numbers of at
#' least `configure()`'s minimums, with a grid of at least two points while
#' either Bayesian search runs, a weight budget of at least 1 (a whole
#' number, or `Inf`), recipe settings `configure()` would accept,
#' a configuration grid with unique ids whose models, transformations,
#' preprocessing and feature selection are all known, one outcome, and a
#' response-trim request that is for that outcome and has a usable threshold.
#'
#' @param x A `horizons_data` with `config$configs` set.
#' @return [Character.] Validation messages, possibly empty.
#' @seealso [validate_horizons_data()]
#' @noRd
config_findings <- function(x) {

  findings <- character()
  configs  <- x$config$configs

  ## The grid ------------------------------------------------------------------

  if (!is.data.frame(configs)) {

    ### Its columns are read below; worded as the eval validator words a
    ### missing grid
    findings <- c(findings, cli::format_inline(
      "{.field config$configs} must be the configuration grid {.fn configure} wrote (a data frame)"
    ))

  } else {

    ### Every later verb looks a configuration up by its id
    dup_ids <- unique(configs$config_id[duplicated(configs$config_id)])

    if (length(dup_ids) > 0) {

      findings <- c(findings, cli::format_inline(
        "{.field config$configs} has {cli::qty(length(dup_ids))}{?a /}duplicate {.field config_id}{cli::qty(length(dup_ids))}{?s} {.val {dup_ids}}"
      ))

    }

    vocabularies <- list(model             = VALID_MODELS,
                         transformation    = VALID_TRANSFORMATIONS,
                         preprocessing     = VALID_PREPROCESSING,
                         feature_selection = VALID_FEATURE_SELECTION)

    for (column in names(vocabularies)) {

      if (!column %in% names(configs)) {

        findings <- c(findings, cli::format_inline(
          "{.field config$configs} has no {.field {column}} column"
        ))
        next

      }

      unknown <- setdiff(unique(as.character(configs[[column]])), vocabularies[[column]])

      if (length(unknown) > 0) {

        findings <- c(findings, cli::format_inline(
          "{.field config$configs} has {cli::qty(length(unknown))}{?an /}unknown {.field {column}} {cli::qty(length(unknown))}value{?s} {.val {unknown}} (known: {.val {vocabularies[[column]]}})"
        ))

      }

    }

  }

  ## Settings every later verb reads -------------------------------------------
  ## configure() writes each of them, under the rules its own door applies, so
  ## one that is missing or breaks a rule was edited by hand. A value is shown
  ## deparsed, so a missing one reads as NULL.

  range <- x$config$outcome_range

  if (!is_valid_outcome_range(range)) {

    findings <- c(findings, cli::format_inline(
      "{.field config$outcome_range} is not a usable range (two numbers, lower below upper): it is {.code {deparse1(range)}}"
    ))

  }

  tuning <- x$config$tuning

  if (!is.list(tuning)) {

    ### Its settings are read by name below
    findings <- c(findings, cli::format_inline(
      "{.field config$tuning} must be the list of tuning settings {.fn configure} wrote, not {.obj_type_friendly {tuning}}"
    ))

  } else {

    ### configure()'s minimums: folds to split, a grid to start from, and
    ### either search may be off
    tuning_minimums <- c(cv_folds = 2, grid_size = 1, bayesian_iter = 0,
                         final_bayesian_iter = 0)
    tuning_ok       <- TRUE

    for (field in names(tuning_minimums)) {

      value   <- tuning[[field]]
      minimum <- tuning_minimums[[field]]

      if (!(is.numeric(value) && length(value) == 1 && is.finite(value) &&
            value >= minimum && value == round(value))) {

        tuning_ok <- FALSE
        findings  <- c(findings, cli::format_inline(
          "{.field config$tuning${field}} must be a whole number of at least {minimum}, not {.code {deparse1(value)}}"
        ))

      }

    }

    ### And configure()'s rule on the three together: evaluate()'s Bayesian
    ### search and fit()'s on a cold start (bayesian_iter), and fit()'s re-tune
    ### of a member whose parameters from evaluate() are unusable
    ### (final_bayesian_iter), start from the grid, and tune_bayes() needs two
    ### of its points (#209)
    if (tuning_ok && tuning$grid_size < 2 &&
        (tuning$bayesian_iter > 0 || tuning$final_bayesian_iter > 0)) {

      findings <- c(findings, cli::format_inline(
        "{.field config$tuning$grid_size} must be at least 2 while {.field bayesian_iter} or {.field final_bayesian_iter} is above 0, not {.code {deparse1(tuning$grid_size)}}"
      ))

    }

    ### The weight budget (configure(max_weights = )): a whole number of at
    ### least 1, or Inf for none (is_valid_max_weights(), configure()'s rule)
    max_weights <- tuning$max_weights

    if (!is_valid_max_weights(max_weights)) {

      findings <- c(findings, cli::format_inline(
        "{.field config$tuning$max_weights} must be a whole number of at least 1, or {.code Inf}, not {.code {deparse1(max_weights)}}"
      ))

    }

    ### The ranges the models are searched over, which configure() writes:
    ### their shape (tune_range_findings()). Their types need the models'
    ### engines, which evaluate() and fit() check at their doors before typing
    ### them (check_range_types()), so validating an object loads no engine
    range_findings <- tune_range_findings(tuning$ranges, arg = "config$tuning$ranges",
                                          check_names = FALSE)
    findings       <- c(findings, sub("\\.$", "", range_findings))

  }

  recipe        <- x$config$recipe
  sg_window     <- if (is.list(recipe)) recipe$sg_window
  pca_threshold <- if (is.list(recipe)) recipe$pca_threshold

  if (!(is_valid_sg_window(sg_window) &&
        is.numeric(pca_threshold) && length(pca_threshold) == 1 &&
        !is.na(pca_threshold) && pca_threshold > 0 && pca_threshold <= 1)) {

    findings <- c(findings, cli::format_inline(
      "{.field config$recipe} must be a list with an odd whole {.field sg_window} of at least {SG_WINDOW_MIN} and a {.field pca_threshold} in (0, 1], not {.code {deparse1(recipe)}}"
    ))

  }

  ## The outcome and its trim request --------------------------------------------

  outcome <- x$data$role_map$variable[x$data$role_map$role %in% "outcome"]

  if (length(outcome) == 0) {

    findings <- c(findings, cli::format_inline(
      "The object is configured but has no {.field outcome} role"
    ))

  }

  request <- x$validation$outliers$response_trim

  if (!is.null(request)) {

    if (length(outcome) == 1 && !identical(as.character(request$outcome), outcome)) {

      findings <- c(findings, cli::format_inline(
        "{.fn validate}'s response-trim request is for {.field {request$outcome}}, but the object models {.field {outcome}}; re-run {.fn configure}, which clears the request, then {.fn validate}"
      ))

    }

    threshold <- request$threshold

    if (!(is.numeric(threshold) && length(threshold) == 1 && !is.na(threshold) &&
          threshold > 0)) {

      findings <- c(findings, cli::format_inline(
        "{.field validation$outliers$response_trim$threshold} must be a single positive number; re-run {.fn configure}, which clears the request, then {.fn validate}"
      ))

    }

  }

  findings

}


## ---------------------------------------------------------------------------
## check_selection_shape() \u2014 Structural checks on x$selection
## ---------------------------------------------------------------------------

#' Check the shape of a selection record
#'
#' @description
#' Returns one message per structural problem in `x$selection`, or an empty
#' character vector when the record is absent or well-formed. Shape only:
#' the record's contents are `select_training()`'s business, but every
#' consumer (`print()`, `summary()`, `subset_rows()`) dereferences these
#' fields, so a partially-formed record should fail at validation rather
#' than inside a print method.
#'
#' @details
#' Three layers, in order. Each named field is present and of the right
#' type; each table carries the columns its consumers index by name; and,
#' when `sample_ids` is given, every `pool_id` the record claims is a row of
#' the object actually is one. That last check is invariant I4b, and it is
#' the one that catches a record left describing the pre-subset object —
#' the failure `subset_rows()` exists to prevent, which is otherwise
#' invisible until a join silently drops rows.
#'
#' Membership rows marked `retained = FALSE` are exempt from containment.
#' They record a neighbor the union subtraction removed, which was never in
#' `data$analysis` by construction. A membership without the column fails
#' the column check, and its containment is not checked.
#'
#' @param selection [List or NULL.] The record to check.
#' @param sample_ids [Character or NULL.] `data$analysis$sample_id`, for the
#'   containment check. `NULL` skips it, which is what an object with no
#'   analysis table needs. Default: `NULL`.
#'
#' @return [Character.] Validation messages, possibly empty.
#'
#' @seealso [validate_horizons_data()]
#' @noRd
check_selection_shape <- function(selection, sample_ids = NULL) {

  if (is.null(selection)) {

    return(character())

  }

  if (!is.list(selection)) {

    return(cli::format_inline("{.field selection} must be a list, not {.cls {class(selection)[1]}}"))

  }

  errors <- character()

  ## settings is a list; the row-level parts are all tables ------------------

  if (is.null(selection$settings)) {

    errors <- c(errors, cli::format_inline("{.field selection$settings} is missing"))

  } else if (!is.list(selection$settings)) {

    errors <- c(errors, cli::format_inline("{.field selection$settings} must be a list, not {.cls {class(selection$settings)[1]}}"))

  } else {

    errors <- c(errors, control_finding(selection$settings$control, "selection$settings"))

    ## The run's root, which evaluate() takes, and its rule; a record made
    ## before they were kept has neither
    unrecorded <- setdiff(c("seed", "seed_rule"), names(selection$settings))

    if (length(unrecorded) > 0) {

      errors <- c(errors, cli::format_inline("{.field selection$settings} records no {.field {unrecorded}}"))

    }

    errors <- c(errors, seed_record_findings(selection$settings, "selection$settings"))

  }

  tables <- list(
    membership       = c("target_id", "property", "pool_id", "distance", "rank",
                         "space", "retained"),
    groups           = c("group", "n_targets", "n_rows", "target_ids", "pool_ids"),
    pool_sizes       = c("property", "available", "drawn"),
    target_distances = c("target_id", "property", "nearest", "mean_k", "space"),
    exclusions       = c("property", "target_id", "pool_id", "distance", "rank",
                         "reference_distance", "reason")
  )

  for (field in names(tables)) {

    value <- selection[[field]]

    if (is.null(value)) {

      errors <- c(errors, cli::format_inline("{.field selection${field}} is missing"))

    } else if (!is.data.frame(value)) {

      errors <- c(errors, cli::format_inline("{.field selection${field}} must be a data frame, not {.cls {class(value)[1]}}"))

    } else {

      missing_cols <- setdiff(tables[[field]], names(value))

      if (length(missing_cols)) {

        errors <- c(errors, cli::format_inline(
          "{.field selection${field}} is missing column{?s} {.field {missing_cols}}"
        ))

      }

    }
  }

  ## I4b: every id the record claims is a row of the object is one ----------

  if (!is.null(sample_ids)) {

    membership <- selection$membership

    if (is.data.frame(membership) &&
        all(c("pool_id", "retained") %in% names(membership))) {

      retained <- !is.na(membership$retained) & membership$retained
      foreign  <- setdiff(membership$pool_id[retained], sample_ids)

      if (length(foreign)) {

        errors <- c(errors, cli::format_inline(
          "{length(foreign)} {.field pool_id}{?s} in {.field selection$membership} {?is/are} not in {.field data$analysis}: {.val {utils::head(foreign, 3)}}"
        ))

      }

    }

    groups <- selection$groups

    if (is.data.frame(groups) && "pool_ids" %in% names(groups)) {

      foreign <- setdiff(unlist(groups$pool_ids, use.names = FALSE), sample_ids)

      if (length(foreign)) {

        errors <- c(errors, cli::format_inline(
          "{length(foreign)} id{?s} in {.field selection$groups$pool_ids} {?is/are} not in {.field data$analysis}: {.val {utils::head(foreign, 3)}}"
        ))

      }

    }

  }

  errors

}


## ---------------------------------------------------------------------------
## describe_selection() \u2014 Printable pieces of a selection record
## ---------------------------------------------------------------------------

#' Render a selection record into printable fields
#'
#' @description
#' Turns `x$selection` into the strings `print()` and `summary()` display,
#' with every dereference guarded so a partially-formed or hand-edited
#' record prints "unknown" rather than erroring inside a print method.
#'
#' @details
#' `print()` and `summary()` show the same facts at different depths, so
#' they share this one renderer and cannot drift apart. `removed_suffix` is
#' empty unless rows have left the object since the draw, in which case it
#' names the count \u2014 the record describes a draw the object no longer
#' matches exactly, and that should be visible.
#'
#' @param selection [List.] The record from `x$selection`.
#'
#' @return [List.] Character fields: `scope`, `groups`, `k`, `target_rows`,
#'   `target_source`, `pool_rows`, `drawn`, `space`, `metric`, `twins`,
#'   `removed_suffix`, `properties`, `n_membership`.
#'
#' @seealso [print.horizons_data()], [summary.horizons_data()]
#' @noRd
describe_selection <- function(selection) {

  or_unknown <- function(value) {

    if (is.null(value) || !length(value)) "unknown" else paste(value, collapse = ", ")

  }

  s  <- selection$settings
  ps <- selection$pool_sizes

  ## Group count ---------------------------------------------------------------

  groups <- if (is.data.frame(selection$groups)) {

    paste0(nrow(selection$groups), " group", if (nrow(selection$groups) != 1L) "s" else "")

  } else {

    "groups unknown"

  }

  ## k, scalar or one entry per property ---------------------------------------

  k_str <- if (is.null(s$k) || !length(s$k)) {

    "unknown"

  } else if (length(unique(s$k)) == 1L) {

    as.character(s$k[[1]])

  } else {

    paste(paste0(names(s$k), " = ", s$k), collapse = ", ")

  }

  ## Drawn per property --------------------------------------------------------

  drawn <- if (is.data.frame(ps) && all(c("property", "drawn", "available") %in% names(ps))) {

    paste(paste0(ps$property, " ", ps$drawn, "/", ps$available), collapse = ", ")

  } else {

    "unknown"

  }

  ## Space, with its component count -------------------------------------------

  space <- if (is.null(s$space) || !length(s$space)) {

    "unknown"

  } else {

    paste0(toupper(s$space), " ", or_unknown(s$ncomp_retained), " components")

  }

  removed <- selection$rows_removed

  list(
    scope          = or_unknown(s$scope),
    groups         = groups,
    k              = k_str,
    target_rows    = or_unknown(selection$targets$n_rows),
    target_source  = or_unknown(source_label(selection$targets$source)),
    pool_rows      = or_unknown(selection$pool$n_rows),
    drawn          = drawn,
    space          = space,
    metric         = or_unknown(s$metric),
    ## Flagged is per neighborhood; removed is what actually left the union
    ## (batch and cluster subtract flagged ids; global keeps every row).
    twins          = if (is.data.frame(selection$exclusions)) {
      paste0(nrow(selection$exclusions), " flagged, ",
             or_unknown(selection$n_excluded_union), " removed")
    } else {
      "unknown"
    },
    removed_suffix = if (!is.null(removed) && length(removed) && removed > 0) {
      paste0("; rows removed since the draw: ", removed)
    } else {
      ""
    },
    properties     = or_unknown(s$properties),
    n_membership   = if (is.data.frame(selection$membership)) nrow(selection$membership) else "unknown"
  )

}


## ---------------------------------------------------------------------------
## abort_validation() — Report accumulated validation findings and abort
## ---------------------------------------------------------------------------

#' Abort because an object breaks its class contract
#'
#' @description
#' The one abort behind every validator. Each finding is an `x` bullet, the
#' first five shown and the rest counted, with every finding kept on the
#' condition as `findings`; the closing `i` bullet is the remedy. The
#' findings are text the validator has already rendered, so they go in as
#' values and their braces are never read as a cli template.
#'
#' @param findings [Character.] One message per failed check.
#' @param class_name [Character.] The class whose contract failed, for the
#'   header.
#' @param remedy [Character.] What the user can do about it.
#' @param call The frame the error reports: the verb that validated.
#'
#' @return [NULL.] Never returns; aborts with class
#'   `horizons_error_validation`.
#'
#' @seealso [validate_horizons_data()]
#' @noRd
abort_validation <- function(findings,
                             class_name = "horizons_data",
                             remedy     = VALIDATION_REMEDY,
                             call       = rlang::caller_env()) {

  abort_findings(findings, "The {.cls {class_name}} object failed validation.",
                 kind = "validation", remedy = remedy, call = call)

}


#' Abort with every finding a check collected
#'
#' @description
#' The one shape for a refusal that carries several findings, used by
#' [abort_validation()] and `select_training()`'s argument checks: the
#' header, each finding an `x` bullet, the first five shown and the rest
#' counted, and the remedy, if any, as the closing `i` bullet. Every finding
#' is kept on the condition as `findings`. The findings are text already
#' rendered, so they go in as values and their braces are never read as a
#' cli template.
#'
#' @param findings [Character.] One message per failed check.
#' @param header [Character.] The first line, a cli template interpolated in
#'   `.envir`.
#' @param kind [Character.] The condition kind, as [abort_horizons()] takes
#'   it.
#' @param remedy [Character or NULL.] What the user can do about it. `NULL`
#'   when each finding names its own. Default: `NULL`.
#' @param call The frame the error reports.
#' @param .envir The environment `header` is interpolated in.
#'
#' @return Does not return.
#' @noRd
abort_findings <- function(findings, header, kind, remedy = NULL,
                           call   = rlang::caller_env(),
                           .envir = rlang::caller_env()) {

  shown  <- utils::head(findings, 5L)
  n_more <- length(findings) - length(shown)

  abort_horizons(
    c(header,
      stats::setNames(cli_escape(shown), rep("x", length(shown))),
      if (n_more > 0) c("i" = paste0(n_more, " more finding", if (n_more > 1) "s", " not shown; all are in the error's `findings` field.")),
      if (!is.null(remedy)) c("i" = remedy)),
    kind     = kind,
    ## Plain text: cli styles the findings in a color session, and a field
    ## is data a handler matches or writes out
    findings = cli::ansi_strip(findings),
    call     = call,
    .envir   = .envir
  )

}

#' What to do about an object that fails the base contract
#'
#' @keywords internal
#' @noRd
VALIDATION_REMEDY <- paste(
  "If the object was edited by hand or saved by an older version of horizons,",
  "rebuild it with the verbs that wrote it: it cannot be repaired in place."
)

#' What to do about an object that fails a class contract
#'
#' @keywords internal
#' @noRd
EVAL_REMEDY     <- "Re-run evaluate() on the object, which rewrites its evaluation record."
FIT_REMEDY      <- "Re-run fit() on the object, which rewrites its fitted models."
ENSEMBLE_REMEDY <- "Re-run ensemble() on the fitted object, which rebuilds the ensemble."


## ---------------------------------------------------------------------------
## contract_keys() — The keys a promoted slot must carry
## ---------------------------------------------------------------------------

## Keys a slot may lack because a current code path that writes the slot
## leaves them out. Everything else new_horizons_data() declares for the slot
## is required. Objects built by earlier versions get no allowance: they are
## re-run.
CONTRACT_KEYS_OPTIONAL <- list(

  ## evaluate()'s run provenance, which fit()'s cold start leaves out
  ## because no evaluate() ran
  evaluation = c("workers", "layout"),

  ## fit() writes every key
  models     = character(),

  ## ensemble() writes every key
  ensemble   = character()

)

#' Required keys of a promoted slot
#'
#' @description
#' The keys [new_horizons_data()] declares for `slot`, less the ones
#' `CONTRACT_KEYS_OPTIONAL` lists as left out by a current code path. The
#' constructor is the single statement of each slot's shape, so the
#' validators derive their completeness check from it rather than keeping
#' lists of their own.
#'
#' @param slot [Character.] One of `"evaluation"`, `"models"`, `"ensemble"`.
#'
#' @return [Character.] The required keys, in the constructor's order.
#'
#' @seealso [validate_horizons_eval()], [validate_horizons_fit()],
#'   [validate_horizons_ensemble()]
#' @noRd
contract_keys <- function(slot) {

  setdiff(names(new_horizons_data()[[slot]]), CONTRACT_KEYS_OPTIONAL[[slot]])

}

## ---------------------------------------------------------------------------
## run_provenance_findings() — How a run went: its daemons and its layout
## ---------------------------------------------------------------------------

#' Findings on a slot's record of how its run went
#'
#' @description
#' `evaluation` and `models` record the daemons connected when their verb's
#' run began (`workers`, 1 when it ran in the session) and how the run was
#' laid out across them (`layout`, [parallel_layout()], `NULL` when it ran
#' in the session). Each key is checked on its own presence: when present,
#' `workers` is a single positive whole number, and `layout` is `NULL` or a
#' list of exactly `workers_per_config`, `width`, `groups`, `unused`,
#' `order` and `reruns`, the four counts and `workers_per_config` single
#' whole numbers (`workers_per_config`, `width` and `groups` at least 1,
#' `width` at most `workers_per_config`, `unused` and `reruns` at least 0)
#' and `order` `"longest first"` or `"grid"`.
#'
#' @param slot The slot: `x$evaluation` or `x$models`.
#' @return Character, empty when both are absent or valid.
#' @keywords internal
#' @noRd
run_provenance_findings <- function(slot) {

  errors <- character()

  if ("layout" %in% names(slot) && !is.null(slot$layout)) {
    errors <- c(errors, layout_findings(slot$layout))
  }

  ## `workers` is the daemons connected when the run began (observed), 1
  ## when it ran sequentially: a single positive whole number.

  if ("workers" %in% names(slot)) {

    w <- slot$workers

    if (!is.numeric(w) || length(w) != 1 || is.na(w) || w < 1 || w != as.integer(w)) {

      errors <- c(errors, cli::format_inline(
        "{.field workers} must be a single positive whole number"
      ))

    }

  }

  errors

}

#' Whether a value is a single whole number within bounds
#'
#' @description
#' The one test the validators use for a whole number on a record: the run's
#' seed and its rule ([seed_record_findings()]) and the layout's counts
#' ([layout_findings()]). Compared with `trunc()`, so a double beyond R's
#' integer range is read as the number it is, not coerced to `NA`.
#'
#' @param x The value.
#' @param min,max Numeric(1). The bounds, inclusive.
#' @return Logical(1).
#' @keywords internal
#' @noRd
is_whole_number <- function(x, min, max = Inf) {

  is.numeric(x) && length(x) == 1 && !is.na(x) && x == trunc(x) && x >= min && x <= max

}

#' Findings on a run's layout record
#'
#' @param layout A slot's `layout`, not `NULL`.
#' @return Character, empty when it is valid.
#' @keywords internal
#' @noRd
layout_findings <- function(layout) {

  fields <- c("workers_per_config", "width", "groups", "unused", "order", "reruns")

  if (!is.list(layout) || is.object(layout) || !setequal(names(layout), fields) || length(layout) != length(fields)) {
    return(cli::format_inline("{.field layout} must be {.code NULL} or a list of {.field {fields}}"))
  }

  errors <- character()

  for (f in c("workers_per_config", "width", "groups")) {
    if (!is_whole_number(layout[[f]], 1)) {
      errors <- c(errors, cli::format_inline("{.field layout${f}} must be a single whole number of at least 1"))
    }
  }

  for (f in c("unused", "reruns")) {
    if (!is_whole_number(layout[[f]], 0)) {
      errors <- c(errors, cli::format_inline("{.field layout${f}} must be a single whole number of at least 0"))
    }
  }

  if (is_whole_number(layout$width, 1) && is_whole_number(layout$workers_per_config, 1) &&
      layout$width > layout$workers_per_config) {
    errors <- c(errors, cli::format_inline("{.field layout$width} must be at most {.field layout$workers_per_config}"))
  }

  if (!rlang::is_string(layout$order) || !layout$order %in% c("longest first", "grid")) {
    errors <- c(errors, cli::format_inline("{.field layout$order} must be one of {.val {c('longest first', 'grid')}}"))
  }

  errors

}


#' The finding on a column whose values must come from a fixed set
#'
#' @param x The column.
#' @param allowed Character: every value it takes.
#' @param field Character(1). How the finding names the column.
#' @param na_ok Logical(1). Whether `NA` is one of its values.
#' @return Character(1) naming the values outside `allowed` and the values
#'   it takes, or `character(0)` when every value is one of them.
#' @noRd
value_findings <- function(x, allowed, field, na_ok = FALSE) {

  bad <- unique(x[!(x %in% allowed | (na_ok & is.na(x)))])

  if (length(bad) == 0) return(character(0))

  shown <- paste(vapply(bad, function(v) if (is.na(v)) "NA" else encodeString(v, quote = "\""), character(1)),
                 collapse = ", ")
  takes <- if (na_ok) c(encodeString(allowed, quote = "\""), "NA") else encodeString(allowed, quote = "\"")

  cli::format_inline("{.field {field}} holds {shown}; it takes {.or {takes}}")

}

#' The findings on the counts of predictions the response bound changed
#'
#' @description
#' The one rule for `n_bounded` wherever a stored test-set or training-set
#' reading carries it: both slots' `metrics` ([table_findings()]) and the
#' ensemble's `metrics` and `member_metrics`. A count is never negative, is
#' one value on the rows of one reading, and is `NA` exactly when the bound
#' was not applied: an integer on every row under the setting the reading
#' was scored under (`control_horizons(response_bound = )`, on unless it is
#' `FALSE`), `NA` on every row with it off.
#'
#' @param n Integer. The counts on the test-set and training-set rows.
#' @param reading Character, one value per row: the reading the row belongs
#'   to.
#' @param applied Logical(1). Whether the bound was applied.
#' @param field Character(1). How the findings name the table.
#' @param by Character(1). What a reading is keyed by, for the finding.
#' @return Character vector of findings, empty when the rule holds.
#' @noRd
bounded_count_findings <- function(n, reading, applied, field, by) {

  findings <- character(0)

  if (any(n < 0L, na.rm = TRUE)) {
    findings <- c(findings, cli::format_inline("{.field {field}} holds a negative count {.field n_bounded}"))
  }

  if (any(tapply(n, reading, function(x) length(unique(x))) > 1L)) {
    findings <- c(findings, cli::format_inline(
      "{.field {field}} holds counts {.field n_bounded} that differ within one reading (by {by})"
    ))
  }

  if (applied && anyNA(n)) {
    findings <- c(findings, cli::format_inline(
      "{.field {field}} must count on every test-set and training-set row the predictions the response bound changed ({.field n_bounded}), since the bound was applied"
    ))
  } else if (!applied && any(!is.na(n))) {
    findings <- c(findings, cli::format_inline(
      "{.field {field}} holds a count {.field n_bounded}, though the response bound was not applied ({.code control_horizons(response_bound = FALSE)})"
    ))
  }

  findings

}

#' The findings on a slot's seed record
#'
#' @description
#' Every modeling verb records the run's root (`seed`) and the seeding
#' rule's version (`seed_rule`) on its slot: the root a whole number a verb's
#' `seed` accepts, which later verbs take ([recorded_seed()]), and the
#' version a whole number of at least 1. Each is checked when its key is
#' there; a missing key is the completeness check's finding.
#'
#' @param record The slot, or `selection$settings`.
#' @param where How the findings name it, e.g. `"evaluation"`.
#' @return Character vector of findings, empty when both hold.
#' @noRd
seed_record_findings <- function(record, where) {

  c(
    if ("seed" %in% names(record) && !is_whole_number(record$seed, -SEED_MAX, SEED_MAX)) {
      cli::format_inline("{.field {where}$seed} must be a single whole number, the run's seed")
    },
    if ("seed_rule" %in% names(record) && !is_whole_number(record$seed_rule, 1, Inf)) {
      cli::format_inline("{.field {where}$seed_rule} must be a single whole number of at least 1")
    }
  ) %||% character()

}


#' Validate a horizons_ensemble object's contract
#'
#' @description
#' Structural validation of the `$ensemble` slot against the contract
#' [build_ensemble_contract()] packs (see its docs for the authoritative
#' field list and the per-method `$model` table). Called once at the end of
#' [ensemble()] so every returned object is certified; all checks are
#' structural (types, columns, key sets) — nothing predicts, so the cost is
#' the base validator's one pass over the table.
#'
#' @details
#' Gate checks (abort immediately, with class `horizons_error_validation`):
#' the object inherits `horizons_ensemble`, `$ensemble` is a list, and
#' `$ensemble$method` is present.
#'
#' A `horizons_ensemble` is also a `horizons_fit`, so after the gates this
#' delegates to [validate_horizons_fit()], which runs the evaluation and base
#' validators in turn; the parent slots must still hold.
#'
#' Accumulated checks (reported together, in one condition):
#'
#' 1. **Slot completeness**: every key [new_horizons_data()] declares for
#'    the `ensemble` slot is present (see [contract_keys()]): `method`,
#'    `model`, `weights`, `predictions`, `metrics`, `member_metrics`,
#'    `improvement`, `oof_predictions`, `optimize`, `seed`, `seed_rule`, `uq`,
#'    `control`, `warnings`, `timestamp`, `runtime_secs`. Extra keys are
#'    tolerated.
#' 2. **method**: one of `weighted`, `penalized`, `xgb`.
#' 3. **weights**: data frame with character `member` + numeric `coef`,
#'    at least 2 rows, unique members, no NA coefficients.
#' 4. **model, per method**: `weighted` carries the weights tibble
#'    (`member` + `coef` columns); `penalized`/`xgb` carry a trained
#'    `workflow`.
#' 5. **predictions**: data frame with `sample_id`, numeric `.pred`,
#'    numeric `.pred_unbounded`, numeric `truth`.
#' 6. **metrics**: data frame with `.metric`, `.estimator`, `.estimate` and
#'    an integer `n_bounded`, held to the rule of the results tables' counts
#'    ([bounded_count_findings()]) under the fit's setting
#'    (`models$control$response_bound`), which `ensemble()` scores under: one
#'    value on every row, never negative, `NA` exactly when the setting is
#'    off.
#' 7. **member_metrics**: data frame with `.metric`, `.estimate`,
#'    `config_id` and an integer `n_bounded`, held to the same rule, one
#'    value on each member's rows; every `config_id` must be a known member.
#' 8. **improvement**: single numeric; `NA` when the ensemble or every
#'    member has no value of the rank metric.
#' 9. **oof_predictions**: NULL, or data frame with `.row`, `.pred`, `truth`.
#' 10. **optimize / seed**: a single logical and the run's root, a single
#'     whole number, the build-time settings [fit_ensemble_uq()] rebuilds the
#'     fold models with; `seed_rule` a whole number of at least 1
#'     ([seed_record_findings()]).
#' 11. **uq**: NULL, or a CV+ bundle — a list with `method == "cv_plus"` and
#'     the core fields `fold_models`, `calib`, `n_calib`, `level_default`
#'     (see [fit_ensemble_uq()]), whose `members` match the weights' and
#'     whose calibration set supports intervals at `level_default`.
#' 12. **timestamp**: POSIXct. **runtime_secs**: single non-negative numeric.
#' 13. **warnings**: NULL or character, the ensemble's own warnings.
#'
#' @param x `horizons_ensemble`. The object to validate.
#' @param call The frame the error reports: the verb that validated.
#'
#' @return `horizons_ensemble`. The input object, unchanged, if validation
#'   passes. Aborts with class `horizons_error_validation` on failure.
#'
#' @seealso [build_ensemble_contract()] for contract assembly,
#'   [fit_ensemble_uq()] for the uq bundle.
#'
#' @noRd
validate_horizons_ensemble <- function(x, call = rlang::caller_env()) {

  ## ---------------------------------------------------------------------------
  ## Gate checks
  ## ---------------------------------------------------------------------------

  if (!inherits(x, "horizons_ensemble")) {

    abort_validation(cli::format_inline("{.arg x} is not a {.cls horizons_ensemble} object"),
                     "horizons_ensemble", ENSEMBLE_REMEDY, call = call)

  }

  if (!is.list(x$ensemble)) {

    abort_validation(cli::format_inline("Object has no {.field ensemble} slot to validate"),
                     "horizons_ensemble", ENSEMBLE_REMEDY, call = call)

  }

  if (is.null(x$ensemble$method)) {

    abort_validation(cli::format_inline("The {.field ensemble} slot carries no {.field method}"),
                     "horizons_ensemble", ENSEMBLE_REMEDY, call = call)

  }

  ## The fit contract is inherited, and through it the evaluation and base
  ## contracts: enforce them first, so a bad parent slot surfaces here.
  x <- validate_horizons_fit(x, call = call)

  ## ---------------------------------------------------------------------------
  ## Collect errors for remaining checks
  ## ---------------------------------------------------------------------------

  errors <- character()
  ens    <- x$ensemble

  ## Slot completeness ----------------------------------------------------------

  missing_keys <- setdiff(contract_keys("ensemble"), names(ens))

  if (length(missing_keys) > 0) {

    key_list <- paste(missing_keys, collapse = ", ")
    errors   <- c(errors, cli::format_inline("Contract keys missing from {.field ensemble}: {key_list}"))

  }

  ## method ---------------------------------------------------------------------

  valid_methods <- c("weighted", "penalized", "xgb")

  if (!is.character(ens$method) || length(ens$method) != 1 ||
      !ens$method %in% valid_methods) {

    errors <- c(errors, cli::format_inline("{.field method} must be one of: {paste(valid_methods, collapse = ', ')}"))

  }

  ## weights ---------------------------------------------------------------------

  w       <- ens$weights
  w_valid <- is.data.frame(w) && all(c("member", "coef") %in% names(w))

  if (!w_valid) {

    errors <- c(errors, cli::format_inline("{.field weights} must be a data frame with {.field member} and {.field coef} columns"))

  } else {

    if (nrow(w) < 2) {

      errors <- c(errors, cli::format_inline("{.field weights} needs at least 2 members; found {nrow(w)}"))

    }

    if (!is.character(w$member)) {

      errors <- c(errors, cli::format_inline("{.field weights$member} must be character"))

    }

    if (anyDuplicated(w$member) > 0) {

      errors <- c(errors, cli::format_inline("Duplicate members in {.field weights}"))

    }

    if (!is.numeric(w$coef) || anyNA(w$coef)) {

      errors <- c(errors, cli::format_inline("{.field weights$coef} must be numeric with no NAs"))

    }

  }

  ## model, typed per method ------------------------------------------------------

  if (identical(ens$method, "weighted")) {

    if (!is.data.frame(ens$model) ||
        !all(c("member", "coef") %in% names(ens$model))) {

      errors <- c(errors, cli::format_inline("{.field model} for method {.val weighted} must be the weights tibble ({.field member} + {.field coef})"))

    } else if (!identical(ens$model, ens$weights)) {

      ## The contract documents model and weights as the SAME object for the
      ## weighted method; a decoupling means an engine refactor broke it.
      errors <- c(errors, cli::format_inline("{.field model} and {.field weights} must be identical for method {.val weighted}"))

    }

  } else if (ens$method %in% c("penalized", "xgb")) {

    if (!inherits(ens$model, "workflow") ||
        !workflows::is_trained_workflow(ens$model)) {

      errors <- c(errors, cli::format_inline("{.field model} for method {.val {ens$method}} must be a trained {.cls workflow}"))

    }

  }

  ## predictions -------------------------------------------------------------------

  ## The combined test predictions as scored and served (.pred) and before
  ## the response bound (.pred_unbounded)
  p <- ens$predictions

  if (!is.data.frame(p) ||
      !all(c("sample_id", ".pred", ".pred_unbounded", "truth") %in% names(p))) {

    errors <- c(errors, cli::format_inline("{.field predictions} must be a data frame with {.field sample_id}, {.field .pred}, {.field .pred_unbounded}, {.field truth}"))

  } else if (!is.numeric(p$.pred) || !is.numeric(p$.pred_unbounded) || !is.numeric(p$truth)) {

    errors <- c(errors, cli::format_inline("{.field predictions} columns {.field .pred}, {.field .pred_unbounded} and {.field truth} must be numeric"))

  }

  ## metrics -------------------------------------------------------------------------

  ## Each reading with the count of the predictions the bound changed, by
  ## the rule the results tables' counts follow, under the fit's setting,
  ## which ensemble() scores under: the ensemble's metrics are one reading,
  ## and each member's are one
  m       <- ens$metrics
  applied <- !isFALSE(x$models$control$response_bound)

  if (!is.data.frame(m) ||
      !all(c(".metric", ".estimator", ".estimate", "n_bounded") %in% names(m))) {

    errors <- c(errors, cli::format_inline("{.field metrics} must be a data frame with {.field .metric}, {.field .estimator}, {.field .estimate}, {.field n_bounded}"))

  } else if (!is.integer(m$n_bounded)) {

    errors <- c(errors, cli::format_inline("{.field metrics$n_bounded} must be integer"))

  } else {

    errors <- c(errors, bounded_count_findings(m$n_bounded, rep("ensemble", nrow(m)), applied,
                                               field = "metrics", by = "the ensemble"))

  }

  ## member_metrics -----------------------------------------------------------------

  mm <- ens$member_metrics

  if (!is.data.frame(mm) ||
      !all(c(".metric", ".estimate", "config_id", "n_bounded") %in% names(mm))) {

    errors <- c(errors, cli::format_inline("{.field member_metrics} must be a data frame with {.field .metric}, {.field .estimate}, {.field config_id}, {.field n_bounded}"))

  } else if (!is.integer(mm$n_bounded)) {

    errors <- c(errors, cli::format_inline("{.field member_metrics$n_bounded} must be integer"))

  } else {

    errors <- c(errors, bounded_count_findings(mm$n_bounded, as.character(mm$config_id), applied,
                                               field = "member_metrics", by = "member"))

    unknown <- if (w_valid) setdiff(unique(mm$config_id), w$member) else character(0)

    if (length(unknown) > 0) {

      id_list <- paste(unknown, collapse = ", ")
      errors  <- c(errors, cli::format_inline("{.field member_metrics} references non-member config_ids: {id_list}"))

    }

  }

  ## improvement ---------------------------------------------------------------------

  ## NA when the ensemble or every member has no value of the rank metric
  ## (build_ensemble_contract()), which is a reading, not a broken object
  if (!is.numeric(ens$improvement) || length(ens$improvement) != 1) {

    errors <- c(errors, cli::format_inline("{.field improvement} must be a single numeric"))

  }

  ## oof_predictions -----------------------------------------------------------------

  oof <- ens$oof_predictions

  if (!is.null(oof)) {

    if (!is.data.frame(oof) ||
        !all(c(".row", ".pred", "truth") %in% names(oof))) {

      errors <- c(errors, cli::format_inline("{.field oof_predictions} must be NULL or a data frame with {.field .row}, {.field .pred}, {.field truth}"))

    }

  }

  ## optimize / seed (read by fit_ensemble_uq() to rebuild the fold models) ----------

  if (!is.logical(ens$optimize) || length(ens$optimize) != 1) {

    errors <- c(errors, cli::format_inline("{.field optimize} must be a single logical"))

  }

  errors <- c(errors, seed_record_findings(ens, "ensemble"))

  ## uq: NULL or a CV+ bundle ----------------------------------------------------------

  uq <- ens$uq

  if (!is.null(uq)) {

    uq_core <- c("fold_models", "calib", "n_calib", "level_default")

    if (!is.list(uq) || !identical(uq$method, "cv_plus") ||
        !all(uq_core %in% names(uq))) {

      errors <- c(errors, cli::format_inline("{.field uq} must be NULL or a CV+ bundle ({.field method} = {.val cv_plus} with {paste(uq_core, collapse = ', ')})"))

    } else {

      ## Cross-checks: the bundle's internal references must stay consistent
      ## with the contract and with each other. A stale members list predicts
      ## against the wrong columns; an out-of-range fold id degrades to NA
      ## bounds via R's NA-on-out-of-range matrix indexing — both are silent
      ## at predict time, so catch them here.
      ## predict() needs every member's prediction to build the bounds
      if (is.null(uq$members)) {

        errors <- c(errors, cli::format_inline("{.field uq} names no {.field members}"))

      } else if (w_valid && !setequal(uq$members, w$member)) {

        errors <- c(errors, cli::format_inline("{.field uq$members} does not match {.field weights$member} (stale or foreign uq bundle)"))

      }

      calib_cols <- c(".row", "fold", ".pred_oof", "truth", "residual")

      if (!is.data.frame(uq$calib) ||
          !all(calib_cols %in% names(uq$calib))) {

        errors <- c(errors, cli::format_inline("{.field uq$calib} must be a data frame with {paste(calib_cols, collapse = ', ')}"))

      } else if (!all(uq$calib$fold %in% seq_along(uq$fold_models))) {

        errors <- c(errors, cli::format_inline("{.field uq$calib$fold} references fold models that do not exist ({length(uq$fold_models)} retained)"))

      } else {

        ## The bounds are order statistics of the calibration set, so it has
        ## to hold enough rows for the default level
        level   <- uq$level_default
        n_calib <- nrow(uq$calib)

        if (!identical(as.integer(uq$n_calib), as.integer(n_calib))) {

          errors <- c(errors, cli::format_inline("{.field uq$n_calib} ({uq$n_calib}) does not match the rows of {.field uq$calib} ({n_calib})"))

        } else if (!(is.numeric(level) && length(level) == 1 && !is.na(level) &&
                     level > 0 && level < 1)) {

          ## In the fit validator's words for the same field
          errors <- c(errors, cli::format_inline("{.field uq} has no {.field level_default} in (0, 1)"))

        } else if (is.null(cv_plus_indices(n_calib, level))) {

          errors <- c(errors, cli::format_inline("{.field uq$calib} ({n_calib} row{?s}) cannot support intervals at {.field level_default} {.val {level}}"))

        }

      }

    }

  }

  ## control ----------------------------------------------------------------------------

  errors <- c(errors, control_finding(ens$control, "ensemble"))

  ## warnings: the ensemble's own, rendered as a member's ----------------------

  if (!is.null(ens$warnings) && !is.character(ens$warnings)) {

    errors <- c(errors, cli::format_inline("{.field ensemble$warnings} must be NULL or character"))

  }

  ## timestamp / runtime ---------------------------------------------------------------

  if (!inherits(ens$timestamp, "POSIXct")) {

    errors <- c(errors, cli::format_inline("{.field timestamp} must be POSIXct"))

  }

  if (!is.numeric(ens$runtime_secs) || length(ens$runtime_secs) != 1 ||
      is.na(ens$runtime_secs) || ens$runtime_secs < 0) {

    errors <- c(errors, cli::format_inline("{.field runtime_secs} must be a single non-negative numeric"))

  }

  ## ---------------------------------------------------------------------------
  ## Report errors or return
  ## ---------------------------------------------------------------------------

  if (length(errors) > 0) {

    abort_validation(errors, "horizons_ensemble", ENSEMBLE_REMEDY, call = call)

  }

  x

}


#' Validate a horizons_eval object's contract
#'
#' @description
#' Structural validation of the `$evaluation` slot written by [evaluate()]
#' (see `pipeline-evaluate.R`, "Store evaluation metadata"). Called once at
#' the end of [evaluate()] so every promoted `horizons_eval` is certified
#' against invariant I5 (the results tables complete; `best_config` is a
#' real config). All checks are structural (types, columns, key membership) —
#' nothing refits, so the cost is the base validator's one pass over the
#' tables.
#'
#' @details
#' Gate checks (abort immediately, with class `horizons_error_validation`):
#' the object inherits `horizons_eval` and `$evaluation` is a list.
#'
#' A `horizons_eval` is also a `horizons_data`, so after the gates this
#' delegates to [validate_horizons_data()] at `stage = "full"`; the base
#' contract must still hold.
#'
#' Accumulated checks (reported together, in one condition):
#'
#' 1. **Slot completeness**: every key [new_horizons_data()] declares for
#'    the `evaluation` slot is present (see [contract_keys()]): the six
#'    results tables (`results`, `metrics`, `params`, `search`, `notes`,
#'    `candidates`), `scoring`, `best_config`, `metric`, `screened`,
#'    `split`, `n_train`, `n_test`,
#'    `response_trim`, `recipe`, `seed`, `seed_rule`, `control`,
#'    `runtime_secs`, `timestamp`. `seed` must be a single whole number and
#'    `seed_rule` one of at least 1 ([seed_record_findings()]); an
#'    evaluation made before they were recorded is refused. The
#'    run-provenance keys `layout` and `workers` are tolerated when absent
#'    ([fit()]'s cold start writes neither, since no [evaluate()] ran) and
#'    validated when present: `layout` `NULL` (a run in the session, or one
#'    with nothing left to run) or the list of the run's layout, its six
#'    fields each of its kind; `workers` a single positive whole number.
#'    `recipe` (the recipe settings the configs ran with, #62) must be a
#'    list whose `sg_window` is a single whole number and whose
#'    `pca_threshold` is a single number. `screened` (#45) must be `TRUE` or
#'    `FALSE`. `response_bound`, the bound the test-set and training-set
#'    metrics were scored under, is a single finite number inside the
#'    outcome's range when `screened`, and `NULL` when not (the cold start
#'    scored nothing). `response_trim` (the training-partition response trim, #77)
#'    may be `NULL`; when it is a record, `fit()` and its console tree read
#'    it, so its `trimmed_ids` must be a character vector (the rows [fit()]
#'    drops to line the split up with the object), `threshold` a single
#'    positive number, `n_training` a single non-negative whole number,
#'    `skipped` a single character (`NA` when fences were drawn), and `lower`
#'    and `upper` single numbers, finite whenever rows were trimmed, since
#'    the CV-above-test check reads them.
#' 2. **The results tables and `scoring`** ([table_findings()]): each table
#'    with exactly its columns and types; `results` one row for each
#'    configuration of `x$config$configs` and no other (failed,
#'    search-skipped and not-evaluated configs keep their rows, so a config
#'    with no row was lost, and a row with no config describes a config that
#'    isn't there), its `status` one of `EVAL_STATUSES`; every table's
#'    `outcome` the role map's outcome column; eighteen pooled `metrics` rows
#'    for each scored configuration and none for any other; one `search` row
#'    per configuration, its `bayes_stop` one of `BAYES_STOPS` or `NA`; one
#'    `error` note for each failed configuration; one chosen candidate for
#'    each scored configuration, the same in `params` and `candidates`; and,
#'    when `screened`, a `scoring` record of the schema, the settings (its
#'    `metric` the slot's) and the data, `NULL` otherwise. The grid itself is
#'    required (#212): the base validator checks the configuration only on
#'    an object that has one.
#' 3. **best_config** (I5): a length-1 character, `NA` when no
#'    configuration has the ranking metric, otherwise present in
#'    `results$config_id` and in `x$config$configs$config_id`.
#' 4. **metric**: a length-1 character naming one of the metrics of
#'    `METRICS`: the one that chose the hyperparameters and ranked.
#' 5. **split**: an `rsplit` (the train/test partition `fit()` reuses) whose
#'    `data` holds exactly the id and outcome columns ([split_columns()]),
#'    since the rows are `data$analysis`. A split carrying the modeling
#'    rows was stored by an earlier version and is refused.
#' 6. **n_train / n_test**: single non-negative whole numbers.
#' 7. **runtime_secs**: single non-negative numeric. **timestamp**: POSIXct.
#'
#' @param x `horizons_eval`. The object to validate.
#' @param call The frame the error reports: the verb that validated.
#'
#' @return `horizons_eval`. The input object, unchanged, if validation passes.
#'   Aborts with class `horizons_error_validation` on failure.
#'
#' @seealso [validate_horizons_fit()] for the finalized-model contract,
#'   [validate_horizons_data()] for the base contract.
#'
#' @noRd
validate_horizons_eval <- function(x, call = rlang::caller_env()) {

  ## ---------------------------------------------------------------------------
  ## Gate checks
  ## ---------------------------------------------------------------------------

  if (!inherits(x, "horizons_eval")) {

    abort_validation(cli::format_inline("{.arg x} is not a {.cls horizons_eval} object"),
                     "horizons_eval", EVAL_REMEDY, call = call)

  }

  if (!is.list(x$evaluation)) {

    abort_validation(cli::format_inline("Object has no {.field evaluation} slot to validate"),
                     "horizons_eval", EVAL_REMEDY, call = call)

  }

  ## The base contract is inherited: enforce it first, at the full stage,
  ## so a bad data slot surfaces here.
  x <- validate_horizons_data(x, call = call)

  ## ---------------------------------------------------------------------------
  ## Collect errors for remaining checks
  ## ---------------------------------------------------------------------------

  errors  <- character()
  ev      <- x$evaluation
  cfg_ids <- x$config$configs$config_id

  ## The configuration grid (#212) ----------------------------------------------
  ## Every verb that writes an evaluation reads it, and the base validator
  ## checks the configuration only on an object that has one, so an
  ## evaluation without it would pass with its configuration unchecked. The
  ## checks below that read the grid leave a missing one to this finding.

  if (!is.data.frame(x$config$configs)) {

    errors <- c(errors, cli::format_inline(
      "{.field config$configs} must be the configuration grid {.fn configure} wrote (a data frame)"
    ))

  }

  ## Slot completeness ----------------------------------------------------------

  missing_keys <- setdiff(contract_keys("evaluation"), names(ev))

  if (length(missing_keys) > 0) {

    key_list <- paste(missing_keys, collapse = ", ")
    errors   <- c(errors, cli::format_inline("Metadata keys missing from {.field evaluation}: {key_list}"))

  }

  ## layout / workers (run provenance) ------------------------------------------
  ## Tolerated when ABSENT, because fit()'s cold start runs no evaluate() and
  ## writes neither. When a key is present it must be valid; a NULL layout is
  ## a run in the session. Each key is checked on its own presence.

  errors <- c(errors, run_provenance_findings(ev))

  ## screened (#45) -------------------------------------------------------------
  ## Whether best_config was chosen by ranking (TRUE) or is the one
  ## configuration fit() started cold from (FALSE). This check and the two
  ## below run only when the key is there; the completeness check above has
  ## already reported a missing one.

  if ("screened" %in% names(ev) && !rlang::is_bool(ev$screened)) {

    errors <- c(errors, cli::format_inline("{.field screened} must be TRUE or FALSE"))

  }

  ## recipe (the settings the configs ran with, #62) ---------------------------
  ## Both evaluate() and the cold start write it through evaluation_recipe().

  if ("recipe" %in% names(ev)) {

    rc <- ev$recipe
    sw <- if (is.list(rc)) rc$sg_window else NULL
    pt <- if (is.list(rc)) rc$pca_threshold else NULL

    if (!is.numeric(sw) || length(sw) != 1 || is.na(sw) || sw != round(sw) ||
        !is.numeric(pt) || length(pt) != 1 || is.na(pt)) {

      errors <- c(errors, cli::format_inline(
        "{.field recipe} must be a list with a single whole {.field sg_window} and a single numeric {.field pca_threshold}"
      ))

    }

  }

  ## seed / seed_rule (the run's root, which fit() takes) -----------------------
  ## Both evaluate() and the cold start write them.

  errors <- c(errors, seed_record_findings(ev, "evaluation"))

  ## response_trim (the training-partition trim, #77) ---------------------------
  ## NULL when no trim was requested. fit() reads trimmed_ids to line the
  ## split up with the rows the object models, the fences for its
  ## CV-above-test check, and the rest for its console tree, so a malformed
  ## record is refused here rather than read as "nothing trimmed" or crashing
  ## the tree.

  if ("response_trim" %in% names(ev) && !is.null(ev$response_trim)) {

    rt <- ev$response_trim

    is_number <- function(v) is.numeric(v) && length(v) == 1

    rt_ok <- is.list(rt) &&
      is.character(rt$trimmed_ids) &&
      is_number(rt$threshold) && !is.na(rt$threshold) && rt$threshold > 0 &&
      is_number(rt$n_training) && !is.na(rt$n_training) &&
        rt$n_training >= 0 && rt$n_training == round(rt$n_training) &&
      is.character(rt$skipped) && length(rt$skipped) == 1 &&
      is_number(rt$lower) && is_number(rt$upper) &&
      (length(rt$trimmed_ids) == 0 ||
         (is.finite(rt$lower) && is.finite(rt$upper) && is.na(rt$skipped)))

    if (!rt_ok) {

      errors <- c(errors, cli::format_inline(
        "{.field response_trim} must be NULL or a record with a character {.field trimmed_ids}, a positive {.field threshold}, a whole {.field n_training}, a single character {.field skipped}, and single numbers {.field lower} and {.field upper}, finite when rows were trimmed"
      ))

    }

  }

  ## response_bound (the bound the test and training metrics were scored
  ## under) ---------------------------------------------------------------------
  ## evaluate() records it whether or not it applied it, as fit() records
  ## its own; the cold start, which scored nothing, records NULL. A missing
  ## key is the completeness check's finding.

  if ("response_bound" %in% names(ev)) {

    if (isTRUE(ev$screened)) {

      ### The base validator, run first, has refused an unusable range.
      errors <- c(errors, response_bound_findings(ev$response_bound, outcome_range_setting(x)))

    } else if (isFALSE(ev$screened) && !is.null(ev$response_bound)) {

      errors <- c(errors, cli::format_inline(
        "{.field response_bound} must be NULL on an evaluation nothing was scored in"
      ))

    }

  }

  ## The results tables and the scoring record (I5: complete tables) -----------
  ## One finding per rule broken (table_findings()). A missing grid is
  ## reported above, and the tables are then held to no grid.

  role_map    <- x$data$role_map
  outcome_col <- role_map$variable[role_map$role %in% "outcome"]

  errors <- c(errors, table_findings(ev,
                                     config_ids = if (is.data.frame(x$config$configs)) cfg_ids,
                                     outcome    = if (length(outcome_col) == 1L) outcome_col,
                                     slot       = "evaluation"))

  ## best_config (I5: names a real config) --------------------------------------

  ## NA when no configuration has the ranking metric: the evaluation is
  ## returned, and fit() has nothing to choose from.
  bc <- ev$best_config

  if (!is.character(bc) || length(bc) != 1) {

    errors <- c(errors, cli::format_inline("{.field best_config} must be a single {.cls character} config_id, or {.val {NA}}"))

  } else if (!is.na(bc)) {

    if (is.data.frame(ev$results) && !bc %in% ev$results$config_id) {

      errors <- c(errors, cli::format_inline("{.field best_config} ({bc}) is not present in {.field results$config_id}"))

    }

    ## Cross-check against the config catalog, a missing one being reported
    ## above: a best_config that names no defined config means the ranking
    ## pointed at a row that the config table never held.
    if (!is.null(cfg_ids) && !bc %in% cfg_ids) {

      errors <- c(errors, cli::format_inline("{.field best_config} ({bc}) is not present in {.field config$configs$config_id}"))

    }

  }

  ## control ----------------------------------------------------------------------

  errors <- c(errors, control_finding(ev$control, "evaluation"))

  ## metric ---------------------------------------------------------------------

  rm <- ev[["metric"]]

  if (!is.character(rm) || length(rm) != 1 || !rm %in% names(METRICS)) {

    errors <- c(errors, cli::format_inline("{.field metric} must be one of: {paste(names(METRICS), collapse = ', ')}"))

  }

  ## split ----------------------------------------------------------------------
  ## The positions of the partition and the id and outcome columns that tell
  ## whether they still name the same rows; the rows themselves are
  ## data$analysis (rebuild_split()). A split carrying the modeling rows was
  ## stored by an earlier version, and a fit or ensemble on it holds those
  ## rows two or three times over.

  if (!inherits(ev$split, "rsplit")) {

    errors <- c(errors, cli::format_inline("{.field split} must be an {.cls rsplit} object"))

  } else {

    split_cols <- split_columns(x$data$role_map)
    held_cols  <- names(ev$split$data)

    if (length(setdiff(held_cols, split_cols)) > 0) {

      errors <- c(errors, cli::format_inline(
        "{.field split} holds columns besides the id and the outcome ({.field {split_cols}}): it was stored by an earlier version, which kept the modeling rows in it."
      ))

    } else if (!identical(held_cols, split_cols)) {

      errors <- c(errors, cli::format_inline(
        "{.field split}'s data must hold the id and the outcome columns, {.field {split_cols}}, in that order"
      ))

    }

  }

  ## n_train / n_test -----------------------------------------------------------

  for (nm in c("n_train", "n_test")) {

    val <- ev[[nm]]

    if (!is.numeric(val) || length(val) != 1 || is.na(val) ||
        val < 0 || val != round(val)) {

      errors <- c(errors, cli::format_inline("{.field {nm}} must be a single non-negative whole number"))

    }

  }

  ## runtime / timestamp --------------------------------------------------------

  if (!is.numeric(ev$runtime_secs) || length(ev$runtime_secs) != 1 ||
      is.na(ev$runtime_secs) || ev$runtime_secs < 0) {

    errors <- c(errors, cli::format_inline("{.field runtime_secs} must be a single non-negative numeric"))

  }

  if (!inherits(ev$timestamp, "POSIXct")) {

    errors <- c(errors, cli::format_inline("{.field timestamp} must be POSIXct"))

  }

  ## ---------------------------------------------------------------------------
  ## Report errors or return
  ## ---------------------------------------------------------------------------

  if (length(errors) > 0) {

    abort_validation(errors, "horizons_eval", EVAL_REMEDY, call = call)

  }

  x

}


#' The findings on a recorded response bound
#'
#' @description
#' One rule for `models$response_bound` and `evaluation$response_bound`: a
#' single finite numeric inside the outcome's range (#76). The clamp
#' compares predictions against it, so a bound at or below the floor, or a
#' non-finite one, would silently clamp everything or nothing.
#'
#' @param rb The recorded bound.
#' @param rng Numeric length 2: the object's `outcome_range`, or `NULL` when
#'   the object has none to hold it to (a finding of its own).
#' @return Character vector of findings, empty when the rule holds.
#' @keywords internal
#' @noRd
response_bound_findings <- function(rb, rng) {

  if (!is.numeric(rb) || length(rb) != 1 || !is.finite(rb)) {

    return(cli::format_inline("{.field response_bound} must be a single finite numeric"))

  }

  if (is.numeric(rng) && length(rng) == 2L && (rb <= rng[1] || rb > rng[2])) {

    return(cli::format_inline(
      "{.field response_bound} must be a single finite numeric above the lower bound of {.field outcome_range} ({rng[1]}) and no higher than its upper bound ({rng[2]})"
    ))

  }

  character(0)

}


#' Validate a horizons_fit object's contract
#'
#' @description
#' Structural validation of the `$models` slot written by [fit()] (see
#' `pipeline-fit.R`, Step 6). Called once at the end of [fit()] so every
#' promoted `horizons_fit` is certified against invariants I6 (workflow keys
#' are a subset of config ids) and I7 (UQ keys are a subset of workflow
#' keys), plus the `response_bound` guardrail contract the winsorization work
#' introduced; [ensemble()] calls it on entry, and
#' [validate_horizons_ensemble()] runs it first. All checks are structural —
#' nothing predicts — so the cost is the base validator's one pass over the
#' table.
#'
#' @details
#' A `horizons_fit` is also a `horizons_eval`, so after the gates this
#' delegates to [validate_horizons_eval()], which runs the base validator in
#' turn; the evaluation and data slots must still hold.
#'
#' Gate checks (abort immediately, with class `horizons_error_validation`):
#' the object inherits `horizons_fit` and `$models` is a list.
#'
#' Accumulated checks (reported together, in one condition):
#'
#' 1. **Slot completeness**: every key [new_horizons_data()] declares for
#'    the `models` slot is present (see [contract_keys()]), 24 in all:
#'    `workflows`, `n_models`, `best_config`, `metric`,
#'    `predictor_schema`, `response_bound`, `cv_predictions`,
#'    `test_predictions`, the six
#'    results tables (`results`, `metrics`, `params`, `search`, `notes`,
#'    `candidates`), `uq`, `ad`, `selection_present`, `seed`, `seed_rule`,
#'    `workers`, `layout`, `control`, `timestamp`, `runtime_secs`. [fit()]
#'    writes every one, so a fit made before the seed was recorded is
#'    refused. Extra keys are tolerated. The run-provenance keys `workers`
#'    and `layout` are checked as `evaluation`'s are.
#' 2. **workflows**: a non-empty named list; `n_models` equals its length.
#' 3. **best_config**: a length-1 character that is one of the workflow keys.
#' 4. **metric**: a length-1 character naming one of the metrics of
#'    `METRICS`: the one the members were ranked, and re-tuned, by.
#' 5. **predictor_schema**: a non-empty character vector (the training-axis
#'    columns the predict() schema gate reads).
#' 6. **response_bound** (the winsorization guardrail): a single finite
#'    numeric consistent with the object's `outcome_range` (#76): above its
#'    lower bound and no higher than its upper bound. Under the default
#'    range, `c(0, Inf)`, that is a single positive finite numeric; under
#'    `c(-Inf, Inf)` any finite bound, negative included.
#' 7. **selection_present**: `TRUE` or `FALSE`. **seed** a single whole
#'    number and **seed_rule** one of at least 1 ([seed_record_findings()]).
#' 8. **I6 — workflow ⊆ config**: every workflow key is a defined config id
#'    in `x$config$configs$config_id`, the grid the eval validator requires.
#' 9. **I7 — uq ⊆ workflows**: `uq` is NULL, or a named list whose keys are a
#'    subset of the workflow keys (not every fitted config earns a UQ bundle —
#'    only successful ones with sufficient calibration data). Each bundle
#'    has a `level_default` in (0, 1) and at least
#'    `conformal_min_rows(level_default)` finite `scores`, which `predict()`
#'    takes the conformal margin from.
#' 10. **cv_predictions**: every member covers the same `.row` set, with no
#'    `.row` twice for a member, since `ensemble()` reads them as one matrix.
#' 11. **runtime_secs**: single non-negative numeric. **timestamp**: POSIXct.
#' 12. **The evaluation split** the members were scored on, which
#'    `ensemble()` rebuilds its test rows from: its ids are unique and all in
#'    `data$analysis`. The rows themselves are not rebuilt here.
#' 13. **The members' results tables** ([table_findings()], the `models`
#'    slot's rules): each table with exactly its columns and types;
#'    `results` at least one row, each member once and a configuration of
#'    `x$config$configs`, its `status` `"success"` or `"failed"`; eighteen
#'    pooled `metrics` rows for each member that succeeded and none for one
#'    that failed; one `search` row per member; one `error` note for each
#'    failed member; one chosen candidate, the same in `params` and
#'    `candidates`, for each member whose search ran, and for one whose
#'    search did not run the point it kept in `params` and no `candidates`.
#'    A member's cross-validated rows are its out-of-fold pass's and are not
#'    checked against its candidates (*not enforced*).
#' 14. **workflows are successes**: every workflow's member has status
#'    `"success"` in `results`.
#' 15. **test_predictions**: a data frame of exactly `sample_id`,
#'    `config_id` (character), `truth`, `.pred` and `.pred_unbounded`
#'    (doubles), one row per member and test row: every member a fitted
#'    workflow's, and each fitted workflow's member holding a row for every
#'    test row of `evaluation$split` and for no other sample, each once.
#'
#' @param x `horizons_fit`. The object to validate.
#' @param call The frame the error reports: the verb that validated.
#'
#' @return `horizons_fit`. The input object, unchanged, if validation passes.
#'   Aborts with class `horizons_error_validation` on failure.
#'
#' @seealso [validate_horizons_eval()] for the parent contract,
#'   [validate_horizons_ensemble()] for the ensemble contract.
#'
#' @noRd
validate_horizons_fit <- function(x, call = rlang::caller_env()) {

  ## ---------------------------------------------------------------------------
  ## Gate checks
  ## ---------------------------------------------------------------------------

  if (!inherits(x, "horizons_fit")) {

    abort_validation(cli::format_inline("{.arg x} is not a {.cls horizons_fit} object"),
                     "horizons_fit", FIT_REMEDY, call = call)

  }

  if (!is.list(x$models)) {

    abort_validation(cli::format_inline("Object has no {.field models} slot to validate"),
                     "horizons_fit", FIT_REMEDY, call = call)

  }

  ## The evaluation contract is inherited, and through it the base contract —
  ## enforce them first. They abort with the same condition class on failure,
  ## so a bad parent slot surfaces here.
  x <- validate_horizons_eval(x, call = call)

  ## ---------------------------------------------------------------------------
  ## Collect errors for remaining checks
  ## ---------------------------------------------------------------------------

  errors <- character()
  md     <- x$models

  ## Slot completeness ----------------------------------------------------------

  missing_keys <- setdiff(contract_keys("models"), names(md))

  if (length(missing_keys) > 0) {

    key_list <- paste(missing_keys, collapse = ", ")
    errors   <- c(errors, cli::format_inline("Contract keys missing from {.field models}: {key_list}"))

  }

  ## workflows + n_models -------------------------------------------------------

  wf        <- md$workflows
  wf_keys   <- names(wf)
  wf_valid  <- is.list(wf) && length(wf) > 0 && !is.null(wf_keys) &&
                 all(nzchar(wf_keys))

  if (!wf_valid) {

    errors <- c(errors, cli::format_inline("{.field workflows} must be a non-empty named list of fitted workflows"))

  }

  if (!is.numeric(md$n_models) || length(md$n_models) != 1 ||
      is.na(md$n_models) || md$n_models != length(wf)) {

    errors <- c(errors, cli::format_inline("{.field n_models} must equal {.code length(workflows)} ({length(wf)})"))

  }

  ## best_config ----------------------------------------------------------------

  bc <- md$best_config

  if (!is.character(bc) || length(bc) != 1 || is.na(bc)) {

    errors <- c(errors, cli::format_inline("{.field best_config} must be a single {.cls character} config_id"))

  } else if (wf_valid && !bc %in% wf_keys) {

    errors <- c(errors, cli::format_inline("{.field best_config} ({bc}) is not among the fitted {.field workflows}"))

  }

  ## control ----------------------------------------------------------------------

  errors <- c(errors, control_finding(md$control, "models"))

  ## layout / workers (run provenance) --------------------------------------------
  ## As evaluation's, by the one check both validators call

  errors <- c(errors, run_provenance_findings(md))

  ## metric ---------------------------------------------------------------------

  rm <- md[["metric"]]

  if (!is.character(rm) || length(rm) != 1 || !rm %in% names(METRICS)) {

    errors <- c(errors, cli::format_inline("{.field metric} must be one of: {paste(names(METRICS), collapse = ', ')}"))

  }

  ## predictor_schema -----------------------------------------------------------

  ps <- md$predictor_schema

  if (!is.character(ps) || length(ps) == 0 || anyNA(ps)) {

    errors <- c(errors, cli::format_inline("{.field predictor_schema} must be a non-empty character vector of training-axis columns"))

  }

  ## response_bound (the winsorization guardrail) -------------------------------
  ## fit() always writes it. It must be a single finite numeric inside the
  ## outcome's range (#76): the clamp compares predictions against it, so a
  ## bound at or below the floor, or a non-finite one, would silently clamp
  ## everything or nothing. Under the default range that is the
  ## positive-finite rule the guardrail shipped with; a signed outcome's bound
  ## may be negative. A missing key is reported by the completeness check.

  if ("response_bound" %in% names(md)) {

    ### The base validator, run first, has refused an unusable range.
    errors <- c(errors, response_bound_findings(md$response_bound, outcome_range_setting(x)))

  }

  ## selection_present -----------------------------------------------------------
  ## Whether the training rows came from select_training(); predict() reads
  ## it to warn about the intervals. A missing key is reported above.

  if ("selection_present" %in% names(md) &&
      !rlang::is_bool(md$selection_present)) {

    errors <- c(errors, cli::format_inline("{.field selection_present} must be TRUE or FALSE"))

  }

  ## seed / seed_rule (the run's root, which ensemble() takes) ------------------

  errors <- c(errors, seed_record_findings(md, "models"))

  ## The evaluation split ---------------------------------------------------------
  ## Split F, the partition the members were scored on and ensemble()
  ## rebuilds its test rows from (rebuild_split()). The eval validator has
  ## checked its class and columns. Its ids are checked against the table it
  ## points into, one pass over the id column; the rows are rebuilt only by
  ## the verbs that read them.

  split_ids <- x$evaluation$split$data[[id_column(x$data$role_map)]]

  if (anyDuplicated(split_ids) > 0) {

    ## The ensemble keys the members' test predictions by sample_id
    errors <- c(errors, cli::format_inline("{.field evaluation$split}'s rows do not carry unique {.field sample_id}s"))

  } else if (!all(split_ids %in% x$data$analysis[[id_column(x$data$role_map)]])) {

    n_out  <- sum(!split_ids %in% x$data$analysis[[id_column(x$data$role_map)]])
    errors <- c(errors, cli::format_inline("{.field evaluation$split} names {n_out} sample{?s} the analysis table does not hold"))

  }

  ## The members' results tables ------------------------------------------------
  ## By the rules the evaluation's are held to, with the members' own: a
  ## member is one of the grid's configurations, it succeeds or fails, and
  ## one that kept evaluate()'s point searched no candidates
  ## (table_findings()). The eval validator, run first, requires the grid.

  outcome_col <- x$data$role_map$variable[x$data$role_map$role %in% "outcome"]

  errors <- c(errors, table_findings(md, config_ids = x$config$configs$config_id,
                                     outcome = if (length(outcome_col) == 1L) outcome_col,
                                     slot = "models"))

  ## Every fitted workflow is a member that succeeded, which is what
  ## gather_members() and predict() take it for
  if (wf_valid && is.data.frame(md$results) && all(c("config_id", "status") %in% names(md$results))) {

    not_success <- setdiff(wf_keys, md$results$config_id[md$results$status %in% "success"])

    if (length(not_success) > 0) {
      errors <- c(errors, cli::format_inline(
        "{.field workflows} holds {cli::qty(length(not_success))}{?a member/members} without status {.val success} in {.field results}: {.val {not_success}}"
      ))
    }

  }

  ## I6: workflow keys are a subset of config ids -------------------------------

  ## The eval validator, run first, requires the grid.
  cfg_ids <- x$config$configs$config_id

  if (wf_valid) {

    unknown <- setdiff(wf_keys, cfg_ids)

    if (length(unknown) > 0) {

      id_list <- paste(unknown, collapse = ", ")
      errors  <- c(errors, cli::format_inline("{.field workflows} keys not present in {.field config$configs$config_id}: {id_list}"))

    }

  }

  ## I7: uq keys are a subset of workflow keys ----------------------------------
  ## uq is NULL when compute_uq = FALSE or no config earned a bundle. When
  ## present it is a per-config-keyed named list; its keys must be a subset of
  ## the fitted workflows (a UQ bundle for a config with no fitted model would
  ## never be reachable at predict time).

  uq <- md$uq

  if (!is.null(uq)) {

    uq_keys <- names(uq)

    if (!is.list(uq) || is.null(uq_keys) || !all(nzchar(uq_keys))) {

      errors <- c(errors, cli::format_inline("{.field uq} must be NULL or a named list keyed by config_id"))

    } else if (wf_valid) {

      orphan <- setdiff(uq_keys, wf_keys)

      if (length(orphan) > 0) {

        id_list <- paste(orphan, collapse = ", ")
        errors  <- c(errors, cli::format_inline("{.field uq} keys not present in {.field workflows}: {id_list}"))

      }

    }

    ## predict() computes each config's interval width at the bundle's
    ## default level
    if (is.list(uq)) {

      bad_level <- names(uq)[!vapply(uq, function(b) {
        level <- if (is.list(b)) b$level_default
        is.numeric(level) && length(level) == 1 && !is.na(level) && level > 0 && level < 1
      }, logical(1))]

      if (length(bad_level) > 0) {

        errors <- c(errors, cli::format_inline(
          "{.field uq} {cli::qty(length(bad_level))}bundle{?s} {.val {bad_level}} {?has/have} no {.field level_default} in (0, 1)"
        ))

      }

      ## predict() takes the conformal margin from the saved scores, which
      ## need as many finite values as the level's order statistic: fewer,
      ## and the interval would cover less than its level, or nothing at all
      ok_level   <- setdiff(names(uq), bad_level)
      bad_scores <- ok_level[!vapply(uq[ok_level], function(b) {
        scores <- b$scores
        is.numeric(scores) && sum(is.finite(scores)) >= conformal_min_rows(b$level_default)
      }, logical(1))]

      if (length(bad_scores) > 0) {

        errors <- c(errors, cli::format_inline(
          "{.field uq} {cli::qty(length(bad_scores))}bundle{?s} {.val {bad_scores}} {?has/have} fewer finite {.field scores} than {?its/their} {.field level_default} needs"
        ))

      }

    }

  }

  ## The members' out-of-fold predictions line up ---------------------------------
  ## ensemble() reads them as one matrix keyed by .row: a member missing a row
  ## would leave a hole in it, and a row twice would make a cell a list. fit()
  ## fails a member that missed a fold (#101), so a fit that breaks this was
  ## changed after it.

  cv <- md$cv_predictions

  if (is.data.frame(cv) && nrow(cv) > 0 && all(c(".row", "config_id") %in% names(cv))) {

    rows_by_member <- split(cv$.row, cv$config_id)
    all_rows       <- sort(unique(cv$.row))

    short  <- names(rows_by_member)[!vapply(rows_by_member, setequal, logical(1), all_rows)]
    repeated <- names(rows_by_member)[vapply(rows_by_member, anyDuplicated, integer(1)) > 0]

    if (length(short) > 0) {

      errors <- c(errors, cli::format_inline(
        "{.field cv_predictions} for {cli::qty(length(short))}member{?s} {.val {short}} {?does/do} not cover every {.field .row} the other members do"
      ))

    }

    if (length(repeated) > 0) {

      errors <- c(errors, cli::format_inline(
        "{.field cv_predictions} for {cli::qty(length(repeated))}member{?s} {.val {repeated}} {?has/have} a {.field .row} more than once"
      ))

    }

  }

  ## The members' test predictions ------------------------------------------------
  ## A record the ensemble's diagnostics are to read by member and sample,
  ## so each pair is one row, a member is one fitted workflow's, and each
  ## member predicted every test row of the stored split and no other
  ## sample: its rows are read off the stored split alone. A missing key is
  ## the completeness check's finding.

  tp <- md$test_predictions

  if ("test_predictions" %in% names(md)) {

    tp_cols <- c("sample_id", "config_id", "truth", ".pred", ".pred_unbounded")

    if (!is.data.frame(tp) || !identical(names(tp), tp_cols) || !is.character(tp$config_id) ||
        !is.atomic(tp$sample_id) || !all(vapply(tp[c("truth", ".pred", ".pred_unbounded")], is.double, logical(1)))) {

      errors <- c(errors, cli::format_inline(
        "{.field test_predictions} must be a data frame of exactly {.field {tp_cols}}: {.field config_id} character and {.field truth}, {.field .pred} and {.field .pred_unbounded} doubles"
      ))

    } else {

      if (anyDuplicated(as.data.frame(tp[c("config_id", "sample_id")])) > 0) {
        errors <- c(errors, cli::format_inline("{.field test_predictions} holds a member's prediction of a sample more than once"))
      }

      stray <- setdiff(tp$config_id, wf_keys)

      if (wf_valid && length(stray) > 0) {
        errors <- c(errors, cli::format_inline("{.field test_predictions} holds {cli::qty(length(stray))}{?a member/members} with no fitted workflow: {.val {stray}}"))
      }

      ## The split's ids were checked above; a split whose ids repeat has
      ## its own finding, and the rows are not compared against it
      test_ids <- if (wf_valid && anyDuplicated(split_ids) == 0) {
        as.character(rsample::testing(x$evaluation$split)[[id_column(x$data$role_map)]])
      }
      partial  <- if (!is.null(test_ids)) {
        wf_keys[!vapply(wf_keys, function(k) setequal(as.character(tp$sample_id[tp$config_id == k]), test_ids),
                        logical(1))]
      }

      if (length(partial) > 0) {
        errors <- c(errors, cli::format_inline("{.field test_predictions} must hold each member's prediction of every test row of {.field evaluation$split} and of no other sample; {cli::qty(length(partial))}member{?s} {.val {partial}} {?does/do} not"))
      }

    }

  }

  ## AD keys are a subset of workflow keys --------------------------------------
  ## ad is NULL when compute_ad = FALSE or no config earned metadata. Same
  ## contract as uq: a per-config-keyed named list whose keys must be a subset
  ## of the fitted workflows (AD metadata for an unfitted config is unreachable
  ## at predict time). AD and uq are independent — either can be present alone.

  ad <- md$ad

  if (!is.null(ad)) {

    ad_keys <- names(ad)

    if (!is.list(ad) || is.null(ad_keys) || !all(nzchar(ad_keys))) {

      errors <- c(errors, cli::format_inline("{.field ad} must be NULL or a named list keyed by config_id"))

    } else if (wf_valid) {

      orphan <- setdiff(ad_keys, wf_keys)

      if (length(orphan) > 0) {

        id_list <- paste(orphan, collapse = ", ")
        errors  <- c(errors, cli::format_inline("{.field ad} keys not present in {.field workflows}: {id_list}"))

      }

    }

    ## predict() measures distances with the centroid and covariance and bins
    ## them by the thresholds, so each bundle's shape is checked here
    if (is.list(ad)) {

      bad_shape <- names(ad)[!vapply(ad, ad_bundle_ok, logical(1))]

      ### Named by the covariance's form, since each form needs other fields
      bad_form <- vapply(ad[bad_shape], function(b) {
        if (is.list(b) && rlang::is_string(b$form) && b$form %in% c("full", "low_rank")) b$form else "none"
      }, character(1))

      needs <- c(
        full     = "(the full form) {?does/do} not carry a numeric {.field centroid}, a square {.field cov_matrix} of its length, and four non-decreasing {.field ad_thresholds}",
        low_rank = "(the low-rank form) {?does/do} not carry a numeric {.field centroid}, a {.field scale} of its length, a {.field basis} with that many rows and fewer columns, one of {.field values} per basis column, a {.field lambda} in (0, 1], and four non-decreasing {.field ad_thresholds}",
        none     = "{?does/do} not name {?its/their} covariance's {.field form}, {.val full} or {.val low_rank}"
      )

      for (form in intersect(names(needs), bad_form)) {

        ids    <- bad_shape[bad_form == form]
        errors <- c(errors, cli::format_inline(paste(
          "{.field ad} {cli::qty(length(ids))}bundle{?s} {.val {ids}}", needs[[form]]
        )))

      }

    }

  }

  ## runtime / timestamp --------------------------------------------------------

  if (!is.numeric(md$runtime_secs) || length(md$runtime_secs) != 1 ||
      is.na(md$runtime_secs) || md$runtime_secs < 0) {

    errors <- c(errors, cli::format_inline("{.field runtime_secs} must be a single non-negative numeric"))

  }

  if (!inherits(md$timestamp, "POSIXct")) {

    errors <- c(errors, cli::format_inline("{.field timestamp} must be POSIXct"))

  }

  ## ---------------------------------------------------------------------------
  ## Report errors or return
  ## ---------------------------------------------------------------------------

  if (length(errors) > 0) {

    abort_validation(errors, "horizons_fit", FIT_REMEDY, call = call)

  }

  x

}


## -----------------------------------------------------------------------------
## Stage predicates + capability checks
## -----------------------------------------------------------------------------
##
## Lightweight, side-effect-free tests of an object's pipeline stage and
## capabilities. Stage predicates are pure `inherits()` checks against the
## class hierarchy (horizons_data -> horizons_eval -> horizons_fit ->
## horizons_ensemble); has_uq() inspects the fitted UQ slot. All are safe to
## call on any object (including non-horizons ones) — they answer FALSE rather
## than erroring.
##
## -----------------------------------------------------------------------------


#' Has the object been evaluated?
#'
#' @description
#' `TRUE` if `x` has passed through [evaluate()] — i.e. it carries the
#' `horizons_eval` class (and, by the hierarchy, so does every `horizons_fit`
#' and `horizons_ensemble`).
#'
#' @param x Any object.
#'
#' @return `logical(1)`.
#'
#' @seealso [is_fitted()], [is_ensembled()].
#'
#' @noRd
is_evaluated <- function(x) {

  inherits(x, "horizons_eval")

}


#' Has the object been fitted?
#'
#' @description
#' `TRUE` if `x` has passed through [fit()] — i.e. it carries the
#' `horizons_fit` class (and, by the hierarchy, so does every
#' `horizons_ensemble`).
#'
#' @param x Any object.
#'
#' @return `logical(1)`.
#'
#' @seealso [is_evaluated()], [is_ensembled()].
#'
#' @noRd
is_fitted <- function(x) {

  inherits(x, "horizons_fit")

}


#' Has an ensemble been built on the object?
#'
#' @description
#' `TRUE` if `x` has passed through [ensemble()] — i.e. it carries the
#' `horizons_ensemble` class.
#'
#' @param x Any object.
#'
#' @return `logical(1)`.
#'
#' @seealso [is_evaluated()], [is_fitted()].
#'
#' @noRd
is_ensembled <- function(x) {

  inherits(x, "horizons_ensemble")

}


#' Does the fitted object carry uncertainty quantification?
#'
#' @description
#' `TRUE` if [fit()] calibrated conformal UQ bundles that survive on the
#' object — i.e. `x$models$uq` is a non-empty list. Formalizes the inline
#' `!is.null(x$models$uq) && length(x$models$uq) > 0` test used by the print
#' and summary methods. Safe on any object: a missing `models` slot answers
#' `FALSE`.
#'
#' @details
#' This checks the single-model UQ slot populated by [fit()] (per-config CQR
#' bundles). It does NOT inspect the ensemble UQ slot (`x$ensemble$uq`),
#' which is a separate CV+ bundle written by [ensemble()].
#'
#' @param x Any object (typically `horizons_fit`).
#'
#' @return `logical(1)`.
#'
#' @seealso [is_fitted()], [validate_horizons_fit()].
#'
#' @noRd
has_uq <- function(x) {

  is.list(x) && !is.null(x$models$uq) && length(x$models$uq) > 0

}


#' Does the fitted object carry applicability-domain metadata?
#'
#' @description
#' `TRUE` if [fit()] computed AD metadata that survives on the object — i.e.
#' `x$models$ad` is a non-empty list. Parallels [has_uq()]; AD and UQ are
#' independent capabilities (either can be present without the other). Safe on
#' any object: a missing `models` slot answers `FALSE`.
#'
#' @details
#' Checks the per-config AD slot populated by [fit()] (each entry a
#' `centroid`, the covariance in one of its two forms, and `ad_thresholds`).
#' Whether a given config earned a bundle depends on `compute_ad` and a
#' sufficient calibration set.
#'
#' @param x Any object (typically `horizons_fit`).
#'
#' @return `logical(1)`.
#'
#' @seealso [has_uq()], [is_fitted()], [validate_horizons_fit()].
#'
#' @noRd
has_ad <- function(x) {

  is.list(x) && !is.null(x$models$ad) && length(x$models$ad) > 0

}


## ---------------------------------------------------------------------------
## selected_member() \u2014 The fitted member print() and summary() report
## ---------------------------------------------------------------------------

#' Find the member fit() selected, for print() and summary()
#'
#' @description
#' Returns the readings of `models$best_config`, the member `fit()` chose
#' on cross-validated ranks and the one `predict()` uses by default, from
#' its rows of the results tables, with the label `fit()`'s console gives
#' it. The member with the
#' lowest test error is never reported in its place: that is a best of N on
#' the held-out rows, optimistic, and can name a different configuration.
#'
#' @param x A `horizons_fit`.
#'
#' @return `NULL` when `models$best_config` is unset or has no row in
#'   `models$results`; otherwise a list with `id`, `test` and `cv` (its
#'   test-set and cross-validated value of each metric of `METRICS`, named
#'   by metric, from `models$metrics`), `cv_se` (the cross-validated values'
#'   standard errors, likewise) and `label`: `"Cold-started"` after `fit()`'s
#'   cold start, where nothing was ranked, else `"CV-selected"`.
#'
#' @seealso [print.horizons_data()], [summary.horizons_data()]
#' @noRd
selected_member <- function(x) {

  best_id <- x$models$best_config
  models  <- x$models

  if (!is.character(best_id) || length(best_id) != 1L || is.na(best_id) ||
      !is.data.frame(models$results) || !is.data.frame(models$metrics)) {

    return(NULL)

  }

  if (!best_id %in% models$results$config_id) return(NULL)

  values <- function(set, column = ".estimate") {
    vapply(names(METRICS), function(m) unname(metric_values(models, set, m, column)[best_id]), numeric(1))
  }

  list(
    id    = best_id,
    test  = values("test"),
    cv    = values("cv"),
    cv_se = values("cv", "std_err"),
    label = if (isFALSE(x$evaluation$screened)) "Cold-started" else "CV-selected"
  )

}


#' The member whose measured interval coverage print() and summary() report
#'
#' @description
#' The figure belongs to one member, so it is named: the member `fit()`
#' selected when it has a UQ bundle, else the first that does.
#'
#' @param x A `horizons_fit` with at least one UQ bundle.
#' @return Character(1), a `config_id` among `names(x$models$uq)`.
#' @keywords internal
#' @noRd
uq_report_member <- function(x) {

  best_id <- x$models$best_config

  if (!is.null(best_id) && best_id %in% names(x$models$uq)) best_id else names(x$models$uq)[1]

}

#' The line print() and summary() report an ensemble's own intervals with
#'
#' @description
#' The CV+ intervals `predict()` serves for an ensemble are its own, not its
#' members', so they get a line of their own, with their measured coverage
#' on the held-out test rows ([format_test_coverage()]), as a member's has.
#'
#' @param x A `horizons_ensemble`.
#' @return Character(1).
#' @keywords internal
#' @noRd
ensemble_uq_line <- function(x) {

  uq <- x$ensemble$uq

  paste0("Ensemble intervals (CV+): ",
         if (is.null(uq)) cli::col_silver("disabled") else format_test_coverage(uq))

}


#' The source an object was read from, on one line
#'
#' @description
#' `spectra()` records the paths it was given, which can be thousands of
#' files, so `summary()` shows the first of a training set's targets and
#' counts the rest.
#'
#' @param source `selection$targets$source`: character.
#' @return Character(1).
#' @keywords internal
#' @noRd
source_label <- function(source) {

  if (length(source) <= 1) return(as.character(source))

  paste0(source[1], " and ", length(source) - 1, " more")

}

#' print()'s line for the log: its warnings and notes, counted
#'
#' @description
#' Reads the log as a table, as every reader of it does: no verb's row is
#' singled out.
#'
#' @param log The object's log, shaped like [new_log()]'s.
#' @return `NULL`, invisibly; prints the section.
#' @keywords internal
#' @noRd
print_log_count <- function(log) {

  if (!is.data.frame(log)) return(invisible(NULL))

  n_warn <- sum(log$type == "warning", na.rm = TRUE)
  n_note <- sum(log$type == "note", na.rm = TRUE)

  cat(cli::style_bold("Log\n"))
  cat(paste0("   \u2514\u2500 ", n_warn, " warning", if (n_warn != 1) "s", ", ",
             n_note, " note", if (n_note != 1) "s", "\n"))
  cat("\n")

  invisible(NULL)

}

#' summary()'s section for the log: every row, in order
#'
#' @description
#' One line per row: when its call ran, the verb, for a warning its topic,
#' and the message, in the order the verbs wrote them. The data verbs' notes
#' record how the object was made, so the section reads as its history, and
#' its first time is when the object was made. Like [print_log_count()], it
#' reads the log as a table. A row without a time (a log built by hand)
#' shows none.
#'
#' @inheritParams print_log_count
#' @return `NULL`, invisibly; prints the section.
#' @keywords internal
#' @noRd
summary_log <- function(log) {

  if (!is.data.frame(log)) return(invisible(NULL))

  cat(cli::style_bold("Log\n"))

  n <- nrow(log)

  if (n == 0) {

    cat(cli::col_silver("   \u2514\u2500 (empty)\n\n"))
    return(invisible(NULL))

  }

  time  <- if ("time" %in% names(log)) format(log$time, "%Y-%m-%d %H:%M:%S") else rep(NA, n)
  when  <- ifelse(is.na(time), "", paste0(time, " "))
  lines <- paste0(when, log$verb, "()",
                  ifelse(log$type == "warning", paste0(" warning (", log$topic, ")"), ""),
                  ": ", log$message)

  branch <- c(rep("\u251C\u2500", n - 1), "\u2514\u2500")

  cat(paste0("   ", branch, " ", lines, "\n"), sep = "")
  cat("\n")

  invisible(NULL)

}

#' The best configuration's score, as print() and summary() show it
#'
#' @description
#' The CV value of the rank metric, which ranked it (#50), then its held-out
#' test value, each labeled: one line both methods print, so the two cannot
#' give one "Best" two unlabeled values.
#'
#' @param evaluation The `evaluation` slot, holding the results tables.
#' @param best_id Character(1). The best configuration's id.
#' @param metric Character(1). The rank metric.
#' @return Character(1), e.g. `"CV RMSE = 1.84 (test RMSE = 2.1)"`.
#' @keywords internal
#' @noRd
best_config_score <- function(evaluation, best_id, metric) {

  cv   <- metric_values(evaluation, "cv", metric)[[best_id]]
  test <- metric_values(evaluation, "test", metric)[[best_id]]

  paste0("CV ", metric_label(metric), " = ", round(cv, 3),
         " (test ", metric_label(metric), " = ", round(test, 3), ")")

}

#' Print method for horizons_data objects
#'
#' @description
#' Displays a concise, tree-style summary of a horizons_data object. Shows
#' key dimensions, the current pipeline stage and how many warnings and notes
#' the log holds at a glance.
#'
#' @details
#' The print output adapts based on what's populated in the object:
#'
#' - **Empty objects** (no data and an empty log): Shows "(empty)" with a
#'   hint to use `spectra()`
#' - **Objects with data**: Shows sample count, predictor count, wavenumber
#'   range, and the outcome and responses if present
#' - **The log**: How many warnings and notes it holds; [summary()] lists
#'   them
#'
#' The output uses the tree-style formatting of the verbs' progress output.
#'
#' @param x `horizons_data`. The object to print.
#' @param ... Additional arguments (ignored, for S3 compatibility).
#'
#' @return `horizons_data`. The input object, returned invisibly.
#'
#' @export
print.horizons_data <- function(x, ...) {

  ## ---------------------------------------------------------------------------
  ## Header
  ## ---------------------------------------------------------------------------

  ## Most-derived class first: horizons_ensemble inherits horizons_fit, so the
  ## ensemble check must precede the fit check or an ensemble mislabels as a fit.
  class_label <- if (inherits(x, "horizons_ensemble")) {
    "horizons_ensemble"
  } else if (inherits(x, "horizons_fit")) {
    "horizons_fit"
  } else if (inherits(x, "horizons_eval")) {
    "horizons_eval"
  } else {
    "horizons_data"
  }

  cat(cli::style_bold(paste0("\u2500\u2500 ", class_label, " \u2500\u2500\n\n")))

  ## ---------------------------------------------------------------------------
  ## Check if truly empty (no data and nothing on the log)
  ## ---------------------------------------------------------------------------

  has_data <- !is.null(x$data$analysis)
  has_log  <- is.data.frame(x$log) && nrow(x$log) > 0

  if (!has_data && !has_log) {

    cat(cli::col_silver("(empty)\n\n"))
    cat(cli::col_silver("Use spectra() to load data.\n"))
    return(invisible(x))

  }

  ## ---------------------------------------------------------------------------
  ## Data section
  ## ---------------------------------------------------------------------------

  if (has_data) {

    cat(cli::style_bold("Data\n"))

    # Samples
    cat(paste0("   \u251C\u2500 Samples: ", x$data$n_rows, "\n"))

    # Determine which optional sections follow Samples
    has_responses <- !is.null(x$data$n_responses) && x$data$n_responses > 0
    has_outcome   <- any(x$data$role_map$role == "outcome")

    # Predictors with wavenumber range
    if (!is.null(x$data$n_predictors) && x$data$n_predictors > 0) {

      ## The range is the axis's, masked bands included, read as every
      ## reader reads it (axis_wavenumbers()), and the masked columns are
      ## counted beside the predictors
      axis_wn        <- axis_wavenumbers(x)
      axis_wn        <- axis_wn[!is.na(axis_wn)]
      n_masked       <- length(masked_columns(x$data$role_map))
      masked_str     <- if (n_masked > 0) paste0(", ", n_masked, " masked") else ""

      has_more <- has_outcome || has_responses
      branch   <- if (has_more) "\u251C\u2500" else "\u2514\u2500"

      if (length(axis_wn) > 0) {

        wn_range  <- range(axis_wn)
        range_str <- paste0(" (", wn_range[2], "\u2013", wn_range[1], " cm\u207B\u00B9", masked_str, ")")
        cat(paste0("   ", branch, " Predictors: ", x$data$n_predictors, range_str, "\n"))

      } else {

        cat(paste0("   ", branch, " Predictors: ", x$data$n_predictors,
                   if (n_masked > 0) paste0(" (", n_masked, " masked)"), "\n"))

      }
    }

    # Outcome (promoted response)
    if (has_outcome) {

      outcome_var <- x$data$role_map$variable[x$data$role_map$role == "outcome"]
      branch      <- if (has_responses) "\u251C\u2500" else "\u2514\u2500"
      cat(paste0("   ", branch, " Outcome: ", outcome_var, "\n"))

    }

    # Responses
    if (has_responses) {

      response_vars <- x$data$role_map$variable[x$data$role_map$role == "response"]
      cat(paste0("   \u2514\u2500 Responses: ", paste(response_vars, collapse = ", "), "\n"))

    }

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Selection section (rows drawn from a pool by select_training())
  ## ---------------------------------------------------------------------------

  if (!is.null(x$selection)) {

    sel <- describe_selection(x$selection)

    cat(cli::style_bold("Selection\n"))
    cat(paste0("   \u251c\u2500 Scope: ", sel$scope, " (", sel$groups, ")\n"))
    cat(paste0("   \u251c\u2500 k: ", sel$k, "\n"))
    cat(paste0("   \u251c\u2500 Targets: ", sel$target_rows, " rows\n"))
    cat(paste0("   \u251c\u2500 Pool: ", sel$pool_rows, " rows; drawn per property: ", sel$drawn, "\n"))
    cat(paste0("   \u2514\u2500 Space: ", sel$space, ", ", sel$metric,
               "; twins excluded: ", sel$twins, sel$removed_suffix, "\n"))
    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Evaluation section (horizons_eval and beyond)
  ## ---------------------------------------------------------------------------

  has_eval <- !is.null(x$evaluation$results)

  ## fit()'s cold start (#45) records its one configuration without
  ## evaluating it, so there is no success count or winner to report.
  if (has_eval && isFALSE(x$evaluation$screened)) {

    cat(cli::style_bold("Evaluation\n"))
    n_cold <- nrow(x$evaluation$results)
    cat(paste0("   \u2514\u2500 Configs evaluated: none (fit() started cold from ",
               n_cold, " configuration", if (n_cold != 1) "s", ")\n"))
    cat("\n")

  } else if (has_eval) {

    cat(cli::style_bold("Evaluation\n"))

    eval_res  <- x$evaluation$results
    n_success <- sum(eval_res$status == "success", na.rm = TRUE)
    n_total   <- nrow(eval_res)

    ## The Best line prints only when a configuration succeeded and is the
    ## best. Whichever line is last closes the branch; the Best line used to
    ## stay open on a fitted object, and Successful did whenever nothing
    ## succeeded.
    best_id   <- x$evaluation$best_config
    metric    <- x$evaluation[["metric"]] %||% DEFAULT_METRIC
    show_best <- n_success > 0 && length(best_id) == 1 && isTRUE(best_id %in% eval_res$config_id)

    cat(paste0("   \u251C\u2500 Configs evaluated: ", n_total, "\n"))
    cat(paste0("   ", if (show_best) "\u251C\u2500" else "\u2514\u2500",
               " Successful: ", n_success, "\n"))

    ## Best config
    if (show_best) {

      ## Ranking is on the CV metric (#50), which the eval validator
      ## requires; the held-out test value goes beside it.
      cat(paste0("   \u2514\u2500 Best: ", best_id, " \u2014 ",
                 best_config_score(x$evaluation, best_id, metric), "\n"))

    }

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Models section (horizons_fit)
  ## ---------------------------------------------------------------------------

  has_models <- !is.null(x$models$workflows)

  if (has_models) {

    cat(cli::style_bold("Models\n"))

    n_models <- x$models$n_models %||% length(x$models$workflows)
    cat(paste0("   \u251C\u2500 Fitted: ", n_models, "\n"))

    ## The member fit() selected on CV ranks, with its test metrics (#136)
    sel <- selected_member(x)

    if (!is.null(sel)) {

      cat(paste0(
        "   \u251C\u2500 ", sel$label, ": ", sel$id,
        " \u2014 test RMSE = ", round(sel$test[["rmse"]], 3),
        ", RPD = ", round(sel$test[["rpd"]], 2), "\n"
      ))

    }

    ## UQ status, with the measured coverage of one member's intervals, and
    ## an ensemble's own intervals after it
    uq_present  <- has_uq(x)
    is_ensemble <- inherits(x, "horizons_ensemble")
    branch      <- if (is_ensemble) "\u251C\u2500" else "\u2514\u2500"
    stem        <- if (is_ensemble) "\u2502" else " "

    if (uq_present) {

      uq_id <- uq_report_member(x)

      cat(paste0("   ", branch, " UQ: ", cli::col_green("enabled"),
                 " (", length(x$models$uq), " configs)\n"))
      cat(paste0("   ", stem, "     \u2514\u2500 ", uq_id, ": ",
                 format_test_coverage(x$models$uq[[uq_id]]), "\n"))

    } else {

      cat(paste0("   ", branch, " UQ: ", cli::col_silver("disabled"), "\n"))

    }

    if (is_ensemble) cat(paste0("   \u2514\u2500 ", ensemble_uq_line(x), "\n"))

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Log section: what the verbs reported, counted
  ## ---------------------------------------------------------------------------

  print_log_count(x$log)

  ## ---------------------------------------------------------------------------
  ## Status hint
  ## ---------------------------------------------------------------------------

  cat(cli::col_silver("Use summary() for details.\n"))

  invisible(x)

}


#' Summary method for horizons_data objects
#'
#' @description
#' Displays a comprehensive, detailed summary of a horizons_data object. Shows
#' data characteristics, configuration status, every row of the log, and
#' pipeline state. Designed for scientists who want to see the complete
#' picture.
#'
#' @details
#' The summary output provides significantly more detail than `print()`:
#'
#' - **Data section**: Sample ID preview, wavenumber range and step size,
#'   response names, outcome variable, memory footprint
#' - **Selection section**: Scope and groups, properties, k, pool size, rows
#'   drawn per property, similarity space and metric, twins excluded, and any
#'   rows removed since the draw (present only for objects from
#'   `select_training()`)
#' - **Configuration section**: Tuning parameter defaults, config count, and
#'   the outcome range when it is not the default `c(0, Inf)`
#' - **Validation section**: Whether validation has run, pass/fail status
#' - **Evaluation section**: The configurations' outcomes and the rank
#'   metric, then the best configuration with its model, its cross-validated
#'   value of the rank metric (which ranked it) beside its held-out test
#'   value, as `print()` shows them, and its other test metrics
#' - **Log section**: Every row of the log, in order: when its call ran, the
#'   verb, for a warning its topic, and the message. The data verbs' notes
#'   record how the object was made, from the source onward
#' - **Pipeline status**: Current stage and next step guidance, noting when
#'   the rows were drawn from a pool
#'
#' Uses tree-style formatting consistent with the rest of the package.
#'
#' @param object `horizons_data`. The object to summarize.
#' @param ... Additional arguments (ignored, for S3 compatibility).
#'
#' @return `horizons_data`. The input object, returned invisibly.
#'
#' @export
summary.horizons_data <- function(object, ...) {

  x <- object

  ## ---------------------------------------------------------------------------
  ## Header
  ## ---------------------------------------------------------------------------

  header_line <- paste0(rep("\u2500", 79), collapse = "")
  ## Most-derived class first: horizons_ensemble inherits horizons_fit, so the
  ## ensemble check must precede the fit check or an ensemble mislabels as a fit.
  class_label <- if (inherits(x, "horizons_ensemble")) {
    "horizons_ensemble"
  } else if (inherits(x, "horizons_fit")) {
    "horizons_fit"
  } else if (inherits(x, "horizons_eval")) {
    "horizons_eval"
  } else {
    "horizons_data"
  }

  header_text <- paste0("\u2500\u2500 ", class_label, " summary ")
  pad_len     <- max(0, 80 - nchar(header_text))
  cat(cli::style_bold(paste0(header_text,
      paste0(rep("\u2500", pad_len), collapse = ""), "\n\n")))

  ## ---------------------------------------------------------------------------
  ## Data section
  ## ---------------------------------------------------------------------------

  has_data <- !is.null(x$data$analysis)

  if (has_data) {

    cat(cli::style_bold("Data\n"))

    ## Samples with preview ----

    sample_ids   <- x$data$analysis$sample_id
    n_to_show    <- min(3, length(sample_ids))
    preview      <- paste(sample_ids[1:n_to_show], collapse = ", ")
    if (length(sample_ids) > 3) preview <- paste0(preview, ", ...")

    cat(paste0("   \u251C\u2500 Samples: ", x$data$n_rows, "\n"))
    cat(paste0("   \u2502     \u2514\u2500 First: ", preview, "\n"))

    ## Determine which optional sections exist ----

    has_responses  <- !is.null(x$data$n_responses) && x$data$n_responses > 0
    has_outcome    <- any(x$data$role_map$role == "outcome")

    ## Predictors with range and step ----

    if (!is.null(x$data$n_predictors) && x$data$n_predictors > 0) {

      ## The range and step are the axis's, masked bands included, read as
      ## every reader reads it (axis_wavenumbers()), and the masked columns
      ## are counted beside the predictors
      axis_wn        <- axis_wavenumbers(x)
      axis_wn        <- axis_wn[!is.na(axis_wn)]
      n_masked       <- length(masked_columns(x$data$role_map))

      cat(paste0("   \u251C\u2500 Predictors: ", x$data$n_predictors,
                 if (n_masked > 0) paste0(" (", n_masked, " masked)"), "\n"))

      if (length(axis_wn) > 1) {

        wn_range <- range(axis_wn)

        ### The axis's spacing as every other reader takes it, the median
        ### step, so a drifted first step does not stand for the axis
        wn_step <- axis_spacing_cm(x)

        cat(paste0("   \u2502     ", if (is.na(wn_step)) "\u2514" else "\u251C",
                   "\u2500 Range: ", wn_range[2], "\u2013", wn_range[1], " cm\u207B\u00B9\n"))
        if (!is.na(wn_step)) cat(paste0("   \u2502     \u2514\u2500 Step: ", wn_step, " cm\u207B\u00B9\n"))

      }
    }

    ## Responses with names ----

    if (has_responses) {

      response_vars <- x$data$role_map$variable[x$data$role_map$role == "response"]
      resp_list     <- paste(response_vars, collapse = ", ")

      cat(paste0("   \u251C\u2500 Responses: ", resp_list, "\n"))

    }

    ## Outcome ----

    if (has_outcome) {

      outcome_vars <- x$data$role_map$variable[x$data$role_map$role == "outcome"]
      outcome_list <- paste(outcome_vars, collapse = ", ")

      cat(paste0("   \u251C\u2500 Outcome: ", outcome_list, "\n"))

    }

    ## Memory footprint ----
    ## The tree's last line, so every line above it is a middle branch.

    mem_bytes <- object.size(x$data$analysis)
    mem_str   <- format(mem_bytes, units = "auto")

    cat(paste0("   \u2514\u2500 Memory: ", mem_str, "\n"))

    cat("\n")

  } else {

    cat(cli::style_bold("Data\n"))
    cat(cli::col_silver("   \u2514\u2500 (no data loaded)\n\n"))

  }

  ## ---------------------------------------------------------------------------
  ## Selection section (rows drawn from a pool by select_training())
  ## ---------------------------------------------------------------------------

  if (!is.null(x$selection)) {

    sel <- describe_selection(x$selection)

    cat(cli::style_bold("Selection\n"))
    cat(paste0("   \u251c\u2500 Scope: ", sel$scope, " (", sel$groups, ")\n"))
    cat(paste0("   \u251c\u2500 Properties: ", sel$properties, "\n"))
    cat(paste0("   \u251c\u2500 k: ", sel$k, "\n"))
    cat(paste0("   \u251c\u2500 Targets: ", sel$target_rows, " rows (source: ", sel$target_source, ")\n"))
    cat(paste0("   \u251c\u2500 Pool: ", sel$pool_rows, " rows\n"))
    cat(paste0("   \u2502     \u251c\u2500 Drawn per property: ", sel$drawn, "\n"))
    cat(paste0("   \u2502     \u2514\u2500 Membership rows: ", sel$n_membership, "\n"))
    cat(paste0("   \u251c\u2500 Space: ", sel$space, "\n"))
    cat(paste0("   \u2502     \u2514\u2500 Metric: ", sel$metric, "\n"))

    cat(paste0("   \u2514\u2500 Twins excluded: ", sel$twins, "\n"))

    ## Rows can leave after the draw (validate(remove_outliers = TRUE)); the
    ## record is recomputed for them, and the gap is worth naming.
    if (nzchar(sel$removed_suffix)) {

      cat(cli::col_yellow(paste0("         \u2514\u2500 Rows removed since the draw: ",
                                 x$selection$rows_removed, "\n")))

    }

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Configuration section
  ## ---------------------------------------------------------------------------

  cat(cli::style_bold("Configuration\n"))

  n_configs <- if (!is.null(x$config$n_configs)) x$config$n_configs else 0

  if (n_configs > 0 && !is.null(x$config$expansion)) {

    ## Configured — show expansion axes
    exp <- x$config$expansion

    cat(paste0("   \u251C\u2500 Configs defined: ", n_configs, "\n"))
    cat(paste0("   \u251C\u2500 Outcome: ", exp$outcome, "\n"))

    ## The range only when it is not the default (#76). Read raw and checked,
    ## so a summary of an object without one prints rather than aborts.
    range_rec <- x$config$outcome_range

    if (is.numeric(range_rec) && !identical(as.double(range_rec), DEFAULT_OUTCOME_RANGE)) {
      cat(paste0("   \u251C\u2500 Outcome range: ", format_outcome_range(range_rec), "\n"))
    }

    cat(paste0("   \u251C\u2500 Models: ", paste(exp$models, collapse = ", "), "\n"))
    cat(paste0("   \u251C\u2500 Preprocessing: ", paste(exp$preprocessing, collapse = ", "), "\n"))
    cat(paste0("   \u251C\u2500 Transformations: ", paste(exp$transformations, collapse = ", "), "\n"))
    cat(paste0("   \u251C\u2500 Feature selection: ", paste(exp$feature_selection, collapse = ", "), "\n"))

    cat(paste0("   \u2514\u2500 Tuning:\n"))
    cat(paste0("         \u251C\u2500 Grid size: ", x$config$tuning$grid_size, "\n"))
    cat(paste0("         \u251C\u2500 Bayesian iterations: ", x$config$tuning$bayesian_iter, "\n"))
    cat(paste0("         \u2514\u2500 CV folds: ", x$config$tuning$cv_folds, "\n"))

  } else {

    ## Not configured yet
    cat(paste0("   \u251C\u2500 Configs defined: ", n_configs, "\n"))
    cat(paste0("   \u2514\u2500 Tuning defaults:\n"))
    cat(paste0("         \u251C\u2500 Grid size: ", x$config$tuning$grid_size, "\n"))
    cat(paste0("         \u251C\u2500 Bayesian iterations: ", x$config$tuning$bayesian_iter, "\n"))
    cat(paste0("         \u2514\u2500 CV folds: ", x$config$tuning$cv_folds, "\n"))

  }

  cat("\n")

  ## ---------------------------------------------------------------------------
  ## Validation section
  ## ---------------------------------------------------------------------------

  cat(cli::style_bold("Validation\n"))

  if (is.null(x$validation$passed)) {

    cat(cli::col_silver(paste0("   \u2514\u2500 Status: not run\n")))

  } else if (x$validation$passed) {

    cat(cli::col_green(paste0("   \u2514\u2500 Status: passed\n")))

  } else {

    cat(cli::col_red(paste0("   \u2514\u2500 Status: failed\n")))

  }

  cat("\n")

  ## ---------------------------------------------------------------------------
  ## Evaluation section (horizons_eval and beyond)
  ## ---------------------------------------------------------------------------

  has_eval <- !is.null(x$evaluation$results)

  ## fit()'s cold start (#45) records its one configuration without
  ## evaluating it, so there are no results, rank metric or runtime to report.
  if (has_eval && isFALSE(x$evaluation$screened)) {

    cat(cli::style_bold("Evaluation\n"))
    n_cold <- nrow(x$evaluation$results)
    cat(paste0("   \u2514\u2500 Configs evaluated: none (fit() started cold from ",
               n_cold, " configuration", if (n_cold != 1) "s", ")\n"))
    cat("\n")

  } else if (has_eval) {

    cat(cli::style_bold("Evaluation\n"))

    eval_res  <- x$evaluation$results
    n_success <- sum(eval_res$status == "success", na.rm = TRUE)
    n_skipped <- sum(eval_res$status == "search_skipped", na.rm = TRUE)
    n_failed  <- sum(eval_res$status == "failed", na.rm = TRUE)
    n_total   <- nrow(eval_res)

    cat(paste0("   \u251C\u2500 Configs evaluated: ", n_total, "\n"))
    cat(paste0("   \u251C\u2500 Results: ",
               cli::col_green(paste0(n_success, " success")), ", ",
               n_skipped, " search skipped, ",
               cli::col_red(paste0(n_failed, " failed")), "\n"))

    metric <- x$evaluation[["metric"]] %||% DEFAULT_METRIC
    cat(paste0("   \u251C\u2500 Rank metric: ", metric_label(metric), "\n"))

    ## Best config with metrics. NA when no configuration has the ranking
    ## metric, which the eval validator allows.
    if (n_success > 0 && !is.null(x$evaluation$best_config) && !is.na(x$evaluation$best_config)) {

      best_id <- x$evaluation$best_config

      if (best_id %in% eval_res$config_id) {

        ## Look up model display name from configs
        cfg_row    <- x$config$configs[x$config$configs$config_id == best_id, ]
        model_name <- if (nrow(cfg_row) > 0) model_label(cfg_row$model) else {
          best_id
        }

        cat(paste0("   \u251C\u2500 Best: ", best_id, " (", model_name, ")\n"))

        ## The rank metric's CV value, which ranked it, and its test value,
        ## as print() shows them, whatever the metric; then the other key
        ## test metrics, labeled as test metrics
        lines <- best_config_score(x$evaluation, best_id, metric)

        metric_cols <- setdiff(c("rmse", "rpd", "rsq_trad", "ccc"), metric)

        if (length(metric_cols) > 0) {

          metric_strs <- vapply(metric_cols, function(m) {
            paste0(metric_label(m), " = ", round(metric_values(x$evaluation, "test", m)[[best_id]], 3))
          }, character(1))

          lines <- c(lines, paste0("Test ", paste(metric_strs, collapse = ", ")))

        }

        if (length(lines) > 0) {

          branch <- c(rep("\u251C\u2500", length(lines) - 1), "\u2514\u2500")
          cat(paste0("   \u2502     ", branch, " ", lines, "\n"), sep = "")

        }

      }

    }

    ## Runtime
    if (!is.null(x$evaluation$runtime_secs)) {

      cat(paste0("   \u2514\u2500 Runtime: ", round(x$evaluation$runtime_secs, 1), " sec\n"))

    } else {

      cat(paste0("   \u2514\u2500 Timestamp: ",
                 format(x$evaluation$timestamp, "%Y-%m-%d %H:%M:%S"), "\n"))

    }

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Models section (horizons_fit)
  ## ---------------------------------------------------------------------------

  has_models <- !is.null(x$models$workflows)

  if (has_models) {

    cat(cli::style_bold("Models (fit)\n"))

    n_models  <- x$models$n_models %||% length(x$models$workflows)
    fit_res   <- x$models$results

    cat(paste0("   \u251C\u2500 Fitted models: ", n_models, "\n"))

    if (!is.null(fit_res)) {

      n_success  <- sum(fit_res$status == "success", na.rm = TRUE)
      n_above    <- sum(fit_res$cv_above_test, na.rm = TRUE)
      n_failed   <- sum(fit_res$status == "failed", na.rm = TRUE)

      cat(paste0("   \u251C\u2500 Results: ",
                 cli::col_green(paste0(n_success, " success")),
                 if (n_above > 0) paste0(" (", cli::col_yellow(paste0(n_above, " CV above test")), ")") else "",
                 if (n_failed > 0) paste0(", ", cli::col_red(paste0(n_failed, " failed"))) else "",
                 "\n"))

      ## The member fit() selected on CV ranks, with its test metrics (#136)
      sel <- selected_member(x)

      if (!is.null(sel)) {

        cat(paste0("   \u251C\u2500 ", sel$label, ": ", sel$id, "\n"))
        cat(paste0("   \u2502     \u251C\u2500 Test RMSE = ", round(sel$test[["rmse"]], 3),
                   ", RPD = ", round(sel$test[["rpd"]], 2),
                   ", R\u00B2 = ", round(sel$test[["rsq_trad"]], 3), "\n"))
        cat(paste0("   \u2502     \u2514\u2500 CV RMSE = ",
                   round(sel$cv[["rmse"]], 3), " \u00B1 ",
                   round(sel$cv_se[["rmse"]], 3), "\n"))

      }

    }

    ## Split info
    if (!is.null(x$evaluation$split)) {

      n_train <- x$evaluation$n_train
      n_test  <- x$evaluation$n_test

      ## After a response trim (#77) the CV above ran on trimmed training
      ## rows and the test metrics on untrimmed ones; say so beside the pair.
      n_trimmed <- length(x$evaluation$response_trim$trimmed_ids)

      cat(paste0("   \u251C\u2500 Split: ", n_train, " train / ", n_test, " test",
                 if (n_trimmed > 0) {
                   paste0(" (", n_trimmed, " training row", if (n_trimmed != 1) "s",
                          " trimmed)")
                 } else "",
                 "\n"))

    }

    ## UQ status
    uq_present <- has_uq(x)

    if (uq_present) {

      ## One member's measured coverage, named, since the figure belongs to
      ## one config and not to all of them
      uq_id <- uq_report_member(x)

      cat(paste0("   \u251C\u2500 UQ: ", cli::col_green("enabled"),
                 " (", length(x$models$uq), " configs)\n"))
      cat(paste0("   \u2502     \u2514\u2500 ", uq_id, ": ",
                 format_test_coverage(x$models$uq[[uq_id]]), "\n"))

    } else {

      cat(paste0("   \u251C\u2500 UQ: ", cli::col_silver("disabled"), "\n"))

    }

    ## An ensemble's own intervals, which are what predict() serves for it
    if (inherits(x, "horizons_ensemble")) {

      cat(paste0("   \u251C\u2500 ", ensemble_uq_line(x), "\n"))

    }

    ## Runtime
    if (!is.null(x$models$runtime_secs)) {

      runtime_str <- if (x$models$runtime_secs > 60) {
        paste0(round(x$models$runtime_secs / 60, 1), " min")
      } else {
        paste0(round(x$models$runtime_secs, 1), " sec")
      }

      cat(paste0("   \u2514\u2500 Runtime: ", runtime_str, "\n"))

    } else {

      cat(paste0("   \u2514\u2500 Timestamp: ",
                 format(x$models$timestamp, "%Y-%m-%d %H:%M:%S"), "\n"))

    }

    cat("\n")

  }

  ## ---------------------------------------------------------------------------
  ## Log section: every row, in order
  ## ---------------------------------------------------------------------------

  summary_log(x$log)

  ## ---------------------------------------------------------------------------
  ## Pipeline status
  ## ---------------------------------------------------------------------------

  cat(cli::style_bold("Pipeline Status\n"))

  ## Selection is a state, not a step: a selected object is a training set
  ## drawn from a pool, and the next step is the same one it would otherwise
  ## be. Naming it keeps the status honest about what the rows are.
  if (!is.null(x$selection)) {

    sel_state <- describe_selection(x$selection)

    cat(paste0("   \u251c\u2500 Rows: drawn from a pool by select_training() (scope: ",
               sel_state$scope, ")\n"))

  }

  # Determine next step based on object state
  if (!has_data) {

    next_step <- "spectra()"

  } else if (is.null(x$config$configs) || x$config$n_configs == 0) {

    next_step <- "configure()"

  } else if (is.null(x$evaluation$results)) {

    ## validate() is an optional pre-flight report (#132): suggested only
    ## before evaluate(), never in place of the next step of an evaluated or
    ## fitted object that skipped it.
    next_step <- if (is.null(x$validation$passed)) "validate()" else "evaluate()"

  } else if (is.null(x$models$workflows)) {

    next_step <- "fit()"
  } else {

    next_step <- "predict()"

  }

  cat(paste0("   \u2514\u2500 Next step: ", next_step, "\n"))

  cat("\n")

  ## ---------------------------------------------------------------------------
  ## Footer
  ## ---------------------------------------------------------------------------

  cat(paste0(rep("\u2500", 80), collapse = ""), "\n")

  invisible(x)

}
