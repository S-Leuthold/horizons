# R/utils-subset.R
# Writes to the analysis table of horizons_data (issues #43, #135). Three
# internals: replace the table and recompute every derived count, select rows
# by sample_id, and append columns. The first two refuse to run on a promoted
# object, because everything a promotion earns is keyed to a row order they
# can change; the verbs refuse it at their door, so here it is a bug.
# Appending columns moves no rows and runs on any class.


## ---------------------------------------------------------------------------
## promoted_state() — Name the downstream state a row operation would strand
## ---------------------------------------------------------------------------

#' Describe the promoted state carried by a horizons object
#'
#' @description
#' Returns human-readable names for every piece of downstream state that a
#' row-level operation would leave keyed to rows that no longer exist. An
#' empty character vector means the object is a plain, unpromoted
#' `horizons_data` and row operations are safe.
#'
#' @details
#' The `evaluation`, `models` and `ensemble` slots are present on every
#' object, carrying constructor defaults, so the presence of a slot is not
#' evidence of promotion. The test is on the specific fields a verb writes
#' when it earns the promotion: `evaluation$results` and `evaluation$split`
#' from `evaluate()`, `models$workflows` from `fit()`,
#' `ensemble$method` or `ensemble$model` from `ensemble()`. Anything
#' narrower would miss a promotion; anything broader trips on a default
#' (`models$uq` is `list(enabled = FALSE)` on objects `spectra()` built
#' before it used `new_horizons_data()`, which is not a fitted model).
#'
#' [reset_promotion()] clears everything this function names, and lives
#' beside it so the two stay in step.
#'
#' The class vector is promotion in its own right. `evaluate()` and `fit()`
#' prepend `horizons_eval` and `horizons_fit`, and a class carrying one of
#' those is a claim about state that a row operation would falsify, whether
#' or not the particular slot this function knows about happens to be
#' filled.
#'
#' @param x [horizons_data.] The object to inspect.
#'
#' @return [Character.] Names of the filled downstream slots, possibly empty.
#'
#' @seealso [set_analysis()], [subset_rows()], [reset_promotion()]
#' @noRd
promoted_state <- function(x) {

  states <- character()

  if (!is.null(x$evaluation$results))   states <- c(states, "evaluation results")
  if (!is.null(x$evaluation$split))     states <- c(states, "an evaluation split")
  if (!is.null(x$models$workflows))     states <- c(states, "fitted models")

  if (!is.null(x$ensemble$method) || !is.null(x$ensemble$model)) {

    states <- c(states, "an ensemble")

  }

  if (!identical(class(x), c("horizons_data", "list"))) {

    states <- c(states, paste0("the class ", class(x)[1]))

  }

  states

}


## ---------------------------------------------------------------------------
## reset_promotion() — Return a promoted object to a plain horizons_data
## ---------------------------------------------------------------------------

#' Clear everything a promotion earned
#'
#' @description
#' Returns `x` with the `evaluation`, `models` and `ensemble` slots back in
#' the shape [new_horizons_data()] gives them, the validation verdict
#' cleared, and the class demoted to `c("horizons_data", "list")`. After it,
#' [promoted_state()] is empty.
#'
#' @details
#' This undoes what `evaluate()`, `fit()` and `ensemble()` write, and it
#' lives beside [promoted_state()] so the two stay in step. The three slots
#' are replaced whole from the constructor rather than cleared key by key,
#' so a key a verb gains later is cleared without anyone having to add it
#' to a list here.
#'
#' Two things survive on purpose:
#'
#' * The record of rows `validate()` already removed (`removed_ids`,
#'   `removal_detail` and `removed` in `validation$outliers`). Those rows are
#'   gone from the analysis table and stay gone, so the record is still
#'   true. The verdict (`passed`, `checks`, `timestamp`), the flagged ids
#'   (`spectral_ids`, `response_ids`) and the response-trim request
#'   (`response_trim`, which removed nothing from the object) are cleared,
#'   because `validate()` recomputes them for the rows and outcome in front
#'   of it.
#' * `x$selection`. The `select_training()` record describes which rows were
#'   drawn, not the outcome they are modeled for, and `fit()` reads its
#'   presence into `models$selection_present`.
#'
#' `x$config` is the caller's to replace; `configure()` overwrites it.
#'
#' @param x [horizons_data.] The object to reset.
#'
#' @return [horizons_data.] `x` with class `c("horizons_data", "list")` and
#'   an empty [promoted_state()].
#'
#' @seealso [promoted_state()], [configure()]
#' @noRd
reset_promotion <- function(x) {

  ## Downstream slots go back to the constructor's shape ----------------------

  x <- reset_slots(x, c("evaluation", "models", "ensemble"))

  ## Validation: clear the verdict, keep the record of removed rows -----------

  ### Single-bracket assignment of list(value) keeps the key when value is NULL.
  outliers     <- x$validation$outliers
  x$validation <- new_horizons_data()$validation

  x$validation$outliers["removed_ids"]    <- list(outliers$removed_ids)
  x$validation$outliers["removal_detail"] <- list(outliers$removal_detail)
  x$validation$outliers["removed"]        <- list(outliers$removed %||% FALSE)

  ## The class is the claim that the state is there --------------------------

  class(x) <- c("horizons_data", "list")

  x

}


## ---------------------------------------------------------------------------
## reset_slots() — Return named slots to the constructor's shape
## ---------------------------------------------------------------------------

#' Return slots to the shape new_horizons_data() gives them
#'
#' @description
#' Replaces each named slot of `x` with the constructor's empty version, key
#' for key. The building block of [reset_promotion()], and what a verb that
#' re-runs uses to clear the slots downstream of its own: `evaluate()` resets
#' `models` and `ensemble` before writing `evaluation`, and `fit()` resets
#' `ensemble` before writing `models`, so a re-run never leaves a later
#' verb's state (UQ bundles, a meta-learner) describing models that are no
#' longer there. The class is the calling verb's to set.
#'
#' @param x [horizons_data.] The object to reset.
#' @param slots [Character.] Slot names; each must be a section of
#'   [new_horizons_data()].
#'
#' @return [horizons_data.] `x` with those slots replaced.
#'
#' @seealso [reset_promotion()], [promoted_state()]
#' @noRd
reset_slots <- function(x, slots) {

  blank   <- new_horizons_data()
  unknown <- setdiff(slots, names(blank))

  if (length(unknown)) {

    abort_horizons("{.fn reset_slots} does not know {.field {unknown}}.", kind = "internal")

  }

  ### list(value) keeps the key even for a slot whose empty value is NULL.
  for (slot in slots) {

    x[slot] <- list(blank[[slot]])

  }

  x

}


## ---------------------------------------------------------------------------
## check_unpromoted() — Abort when a row operation would strand state
## ---------------------------------------------------------------------------

#' Refuse a row operation on a promoted object
#'
#' @description
#' Aborts when `x` carries any state from [evaluate()], [fit()] or
#' [ensemble()], naming what it found. Silent otherwise.
#'
#' The verbs that change an object's data, its rows, ids or spectra
#' (`parse_ids()`, `average()`, `standardize()`, `validate()`), call it at
#' their door, as a refusal of the
#' user's input. [set_analysis()] and [subset_rows()] call it again with
#' `kind = "internal"`: behind those doors a promoted object reaching them is
#' a bug.
#'
#' @param x [horizons_data.] The object to check.
#' @param kind [Character.] `"input"` at a verb's door, `"internal"` in the
#'   helpers.
#' @param call The frame the error reports, the caller's by default, so the
#'   message names the verb.
#'
#' @return [NULL.] Called for its side effect. Aborts with class
#'   `horizons_error_<kind>` when `x` is promoted.
#'
#' @seealso [promoted_state()]
#' @noRd
check_unpromoted <- function(x, kind = "input", call = rlang::caller_env()) {

  states <- promoted_state(x)

  if (!length(states)) {

    return(invisible(NULL))

  }

  abort_horizons(c(
    "{.arg x} must not be evaluated, fitted or ensembled, as this changes its data.",
    "x" = "It carries {states}.",
    "i" = "Changing the data now would leave that state keyed to data the object no longer has.",
    "i" = "Change the data before {.fn evaluate}, or start again from the object you evaluated."
  ), kind = kind, call = call)

}


## ---------------------------------------------------------------------------
## set_analysis() — Replace the analysis table and recompute counts
## ---------------------------------------------------------------------------

#' Replace the analysis table of a horizons_data object
#'
#' @description
#' Sets `x$data$analysis` (and optionally `x$data$role_map`) and recomputes
#' `n_rows`, `n_predictors` and `n_responses` from the role map, so the
#' counts have one source of truth. Every verb that changes the
#' rows of the analysis table, or rebuilds it, goes through here; a verb that
#' only adds columns uses [add_columns()].
#'
#' @details
#' The role map and the analysis columns must agree exactly; a mismatch is
#' a bug in the caller, not something this function repairs. Structural
#' validation (`validate_horizons_data()`) is the caller's job, because a
#' verb may make several changes before the object is whole again.
#'
#' When `x` carries a `select_training()` record and the row set changes,
#' the record is recomputed here rather than by the caller, because every
#' verb that drops rows goes through this function and a record left
#' describing the pre-change object is stale in a way nothing downstream
#' notices. The new ids must be a subset of the old ones: a caller that
#' renames rows (`average(by = )` promoting a grouping column) has broken
#' the link between the record and the object, and that is refused rather
#' than silently dropping the record.
#'
#' The object must be unpromoted. An object carrying evaluation results,
#' fitted models or an ensemble is refused by name, because `evaluation$split`,
#' `models$cv_predictions` and `evaluation$results` are keyed to a row order
#' this function is free to change, and nothing downstream would notice.
#' The verbs refuse such an object at their door ([check_unpromoted()]), so
#' one reaching here is a bug.
#'
#' @param x [horizons_data.] The object to update.
#' @param analysis [Tibble.] The new analysis table.
#' @param role_map [Tibble or NULL.] A new role map, or `NULL` to keep the
#'   existing one. Default: `NULL`.
#'
#' @return [horizons_data.] `x` with the table and counts replaced. The input
#'   is not modified.
#'
#' @seealso [subset_rows()], [validate_horizons_data()]
#' @noRd
set_analysis <- function(x, analysis, role_map = NULL) {

  check_unpromoted(x, kind = "internal")

  if (is.null(role_map)) role_map <- x$data$role_map

  ## Columns and roles must agree exactly -------------------------------------

  missing_roles <- setdiff(names(analysis), role_map$variable)
  missing_cols  <- setdiff(role_map$variable, names(analysis))

  if (length(missing_roles) || length(missing_cols)) {

    abort_horizons(c(
      "{.arg analysis} and {.arg role_map} disagree.",
      "x" = if (length(missing_roles)) "Columns without a role: {.field {missing_roles}}.",
      "x" = if (length(missing_cols))  "Roles without a column: {.field {missing_cols}}."
    ), kind = "internal")

  }

  old_ids <- x$data$analysis$sample_id

  x$data$analysis <- analysis
  x$data$role_map <- role_map
  x               <- recount_data(x)

  ## Keep the selection record describing the rows that are actually here ------

  if (!is.null(x$selection) && !is.null(old_ids)) {

    new_ids <- analysis$sample_id

    if (!setequal(old_ids, new_ids)) {

      unknown <- setdiff(new_ids, old_ids)

      ### The verbs that rename rows refuse an object with a record at their
      ### door (average()'s custom `by`, parse_ids()), so this is a bug.
      if (length(unknown)) {

        abort_horizons(c(
          "{.fn set_analysis} cannot maintain the selection record.",
          "x" = "{length(unknown)} new {.field sample_id}{?s} {?is/are} not in the object the draw described.",
          "i" = "A record can be refiltered when rows leave, not when they are renamed."
        ), kind = "internal")

      }

      x$selection <- subset_selection(selection = x$selection,
                                      keep_ids  = new_ids,
                                      n_removed = length(setdiff(old_ids, new_ids)),
                                      analysis  = analysis)

    }

  }

  x

}


## ---------------------------------------------------------------------------
## add_columns() — Append columns without moving rows
## ---------------------------------------------------------------------------

#' Append columns to the analysis table of a horizons object
#'
#' @description
#' Adds new columns to `x$data$analysis`, a role-map row for each, and
#' recomputes the stored counts. The table keeps its rows, in their order,
#' so this runs on any class: unlike [set_analysis()], it does not refuse a
#' promoted object.
#'
#' @details
#' The analysis table changes in two ways only: rows, or a rebuilt table,
#' through [set_analysis()], and new columns through here. Nothing a
#' promotion earns is keyed to a column that did not exist when it was
#' earned, so a new column strands nothing as long as no modeling verb reads
#' it by role. `role` is therefore `"response"` or `"meta"`. A new predictor,
#' outcome or id column would change what `configure()`, `evaluate()` and
#' `fit()` see, and is written through [set_analysis()] on an unpromoted
#' object instead.
#'
#' `columns` holds one row per row of the table, in the table's order. The
#' row count is checked. A caller that built `columns` by joining onto the
#' table also passes the table's `sample_id` in it, as the row key: the key
#' must equal the table's `sample_id` row for row, so a join that dropped,
#' duplicated or reordered rows is refused instead of being attached to the
#' wrong samples. The key is dropped, not added. A caller that passes no key
#' vouches for the order itself, as `parse_ids()` does when it parses the
#' table's own `filename` column in place.
#'
#' A name already in the table is refused at the callers' doors, so a
#' column is never overwritten here. Structural validation is the caller's
#' job, as for [set_analysis()].
#'
#' @param x [horizons_data.] The object to update, of any class.
#' @param columns [Data frame.] The new columns, one row per row of
#'   `x$data$analysis` in the same order, optionally with the table's
#'   `sample_id` as the row key.
#' @param role [Character.] The role of every new column: `"response"` or
#'   `"meta"`.
#' @param after [Character or NULL.] An existing column to place the new
#'   columns after, or `NULL` to append them at the end. Default: `NULL`.
#'
#' @return [horizons_data.] `x` with the columns, their roles and the counts
#'   updated. The input is not modified. Errors of class
#'   `horizons_error_internal` on a wrong row count, a key out of step with
#'   the table, or a role other than the two above.
#'
#' @seealso [set_analysis()], [validate_horizons_data()]
#' @noRd
add_columns <- function(x, columns, role, after = NULL) {

  if (!rlang::is_string(role) || !role %in% c("response", "meta")) {

    abort_horizons(c(
      "{.arg role} must be {.val response} or {.val meta}.",
      "i" = "A new predictor, outcome or id column changes what modeling reads; write it with {.fn set_analysis}."
    ), kind = "internal")

  }

  analysis <- x$data$analysis
  n_rows   <- nrow(analysis)

  ## Rows: the same count, and the same order when a key is given --------------

  if (nrow(columns) != n_rows) {

    abort_horizons(c(
      "{.arg columns} must have one row per row of the analysis table.",
      "x" = "Got {nrow(columns)} row{?s} for {n_rows}."
    ), kind = "internal")

  }

  if ("sample_id" %in% names(columns)) {

    if (!identical(columns$sample_id, analysis$sample_id)) {

      abort_horizons(c(
        "{.arg columns} are not in the analysis table's row order.",
        "x" = "Their {.field sample_id} key differs from the table's, row for row.",
        "i" = "New columns attach by position, so they must keep the table's rows in its order."
      ), kind = "internal")

    }

    columns$sample_id <- NULL

  }

  ## Append ---------------------------------------------------------------------
  ### A name already in the table is refused by its callers' doors
  ### (add_response(), parse_ids()), and by tibble::add_column() behind them,
  ### so a column is never overwritten here.

  new_roles <- tibble::tibble(
    variable = names(columns),
    role     = rep(role, ncol(columns))
  )

  x$data$analysis <- tibble::add_column(analysis, columns, .after = after)
  x$data$role_map <- dplyr::bind_rows(x$data$role_map, new_roles)

  recount_data(x)

}


## ---------------------------------------------------------------------------
## recount_data() — Recompute the counts stored beside the table
## ---------------------------------------------------------------------------

#' Recompute the stored counts from the analysis table and role map
#'
#' @description
#' Sets `n_rows` from the analysis table and `n_predictors` and
#' `n_responses` from the role map. [set_analysis()] and [add_columns()] both
#' end here, so the counts are computed in one place.
#'
#' @param x [horizons_data.] The object, with its table and role map already
#'   written.
#'
#' @return [horizons_data.] `x` with the three counts replaced.
#'
#' @noRd
recount_data <- function(x) {

  role_map <- x$data$role_map

  x$data$n_rows       <- nrow(x$data$analysis)
  x$data$n_predictors <- sum(role_map$role == "predictor", na.rm = TRUE)
  x$data$n_responses  <- sum(role_map$role == "response",  na.rm = TRUE)

  x

}


## ---------------------------------------------------------------------------
## subset_rows() — Select rows by sample_id
## ---------------------------------------------------------------------------

#' Select rows of a horizons_data object
#'
#' @description
#' Returns `x` with only the rows in `keep`. When `keep` is a character
#' vector of `sample_id`s, every row of each id is kept, the ids in the order
#' `keep` gives them and an id's rows in the table's order; when it is a
#' logical, the rows it marks, in the table's order. Columns and roles are
#' unchanged. The selection record, when there is one, is recomputed for the
#' surviving rows; everything else outside `x$data` is unchanged.
#'
#' @details
#' An id names a sample, whatever stage the object is at. Before `average()`
#' the replicate scans of a sample share its id, so selecting the id selects
#' every scan; after it, an id has one row.
#'
#' Before this existed, rows were dropped inline in `validate()` and rebuilt
#' in `average()`, each maintaining the same small invariant by hand. Any
#' internal operation that needs a subset of samples (a per-group fit, a
#' holdout, a training set drawn from a pool) should use this rather than
#' subsetting the source tibble before `spectra()`, which discards the log
#' and its record of how the object was made.
#'
#' The object must be unpromoted. An object carrying evaluation results,
#' fitted models or an ensemble is refused by name: the split, the row index
#' and the fitted workflows are all keyed to a row order this function
#' changes, and a subset taken after `evaluate()` would produce right-looking
#' numbers against the wrong samples.
#' As in [set_analysis()], the verbs refuse it at their door first.
#'
#' When `x` carries a selection record from `select_training()`, the record
#' is recomputed rather than left describing the pre-subset object.
#' `membership` is filtered to surviving `pool_id`s, each group's `pool_ids`
#' is filtered and `n_rows` recounted, and `pool_sizes$drawn` is recounted
#' per property. `exclusions`, `resemblance`, `target_distances`,
#' `settings` and `clustering` describe the draw itself and are left alone,
#' and the running count of rows that have left since the draw is recorded
#' in `selection$rows_removed`. The per-row `.drawn_by`, `.min_distance` and
#' `.group` columns are per-row facts and survive the subset unchanged.
#'
#' The calling verb records the subset in its own terms (`validate()` in its
#' removal record, `select_training()` in the selection record); this
#' function writes nothing to the log, and keeps it as it was.
#'
#' @param x [horizons_data.] The object to subset.
#' @param keep [Character or logical.] `sample_id`s to keep, every row of
#'   each, or a logical vector of length `n_rows`. Every id must exist and
#'   none may repeat.
#'
#' @return [horizons_data.] The subset. Errors of class
#'   `horizons_error_internal` on a promoted object, or on unknown,
#'   duplicated or empty `keep`: its callers pass neither.
#'
#' @seealso [set_analysis()], [subset_selection()]
#' @noRd
subset_rows <- function(x, keep) {

  check_unpromoted(x, kind = "internal")

  analysis <- x$data$analysis
  ids      <- analysis$sample_id
  n_before <- nrow(analysis)

  ## Resolve keep to a row index ----------------------------------------------

  ### Every caller passes sample_ids or a logical over the rows.
  if (is.logical(keep)) {

    if (length(keep) != n_before) {

      abort_horizons(c(
        "A logical {.arg keep} must have one entry per row.",
        "x" = "Got {length(keep)} for {n_before} rows."
      ), kind = "internal")

    }

    rows <- which(keep)

  } else {

    dup <- keep[duplicated(keep)]

    if (length(dup)) {

      abort_horizons(c(
        "{.arg keep} contains duplicated ids.",
        "x" = "{.val {unique(dup)}}"
      ), kind = "internal")

    }

    unknown <- setdiff(keep, ids)

    if (length(unknown)) {

      shown <- utils::head(unknown, 5)

      abort_horizons(c(
        "{length(unknown)} id{?s} in {.arg keep} {?is/are} not in the data.",
        "x" = "{.val {shown}}{if (length(unknown) > 5) ', ...' else ''}"
      ), kind = "internal")

    }

    ### Every row of each id, the ids in keep's order; order() is stable, so
    ### an id's rows keep the table's order. With unique ids this is
    ### match(keep, ids), row for row.
    rows <- which(ids %in% keep)
    rows <- rows[order(match(ids[rows], keep))]

  }

  if (!length(rows)) {

    abort_horizons("{.arg keep} selects no rows.", kind = "internal")

  }

  ## Apply ---------------------------------------------------------------------

  ## set_analysis() recomputes the selection record for the surviving rows.
  set_analysis(x, analysis[rows, , drop = FALSE])

}


## ---------------------------------------------------------------------------
## subset_selection() — Recompute the selection record for surviving rows
## ---------------------------------------------------------------------------

#' Recompute a selection record after rows have left
#'
#' @description
#' Filters the row-level parts of a `select_training()` record to the rows
#' that are still in the object, and recounts the two derived counts that
#' depend on them. The parts that describe the draw rather than the result
#' are left as they were.
#'
#' @details
#' Three things are recomputed. `membership` keeps only the rows whose
#' `pool_id` survived, except for rows already marked `retained = FALSE` —
#' those record a neighbor the union subtraction dropped, were never in the
#' analysis table, and are kept so the draw stays readable. Each group's
#' `pool_ids` is filtered to the survivors and `n_rows` is recounted from it.
#' `pool_sizes$drawn` is recounted per property from the retained membership
#' rows — except under `scope = "global"`, where the draw is every eligible
#' row, so a property's count is the surviving rows that carry it (#153).
#'
#' Scope is read from `settings$scope` rather than inferred from an empty
#' `membership`: a batch draw whose rows have all left is also empty, and
#' treating it as global would report the whole object as drawn.
#'
#' `exclusions`, `resemblance`, `target_distances`, `settings`,
#' `clustering` and `pool` are statements about the draw, and stay true
#' after rows leave; they are untouched. `rows_removed` accumulates across
#' repeated subsets so the gap between the record and the object is visible
#' rather than inferred.
#'
#' A `membership` without the `retained` column is refused: the validator
#' requires the column, and without it there is no telling the rows that
#' must survive from the ones the union subtraction already dropped.
#'
#' @param selection [List.] The record from `x$selection`.
#' @param keep_ids [Character.] `sample_id`s still in the object.
#' @param n_removed [Integer.] Rows dropped by this subset.
#' @param analysis [Data frame.] The object's analysis table after the
#'   subset, whose response columns a global record's counts are read from.
#'
#' @return [List.] The recomputed record.
#'
#' @seealso [subset_rows()]
#' @noRd
subset_selection <- function(selection, keep_ids, n_removed, analysis) {

  membership <- selection$membership
  retained   <- NULL

  if (!is.null(membership)) {

    ### The base validator, which every verb runs at its door, requires the
    ### retained column.
    is_retained <- !is.na(membership$retained) & membership$retained

    keep_row             <- !is_retained | membership$pool_id %in% keep_ids
    membership           <- membership[keep_row, , drop = FALSE]
    retained             <- membership[is_retained[keep_row], , drop = FALSE]
    selection$membership <- membership

  }

  ## Groups: filter the ids, recount the rows ---------------------------------

  groups <- selection$groups

  if (!is.null(groups) && "pool_ids" %in% names(groups)) {

    groups$pool_ids <- lapply(groups$pool_ids, function(ids) ids[ids %in% keep_ids])
    groups$n_rows   <- as.integer(lengths(groups$pool_ids))

    selection$groups <- groups

  }

  ## Pool sizes: recount what is still drawn, per property --------------------

  pool_sizes <- selection$pool_sizes

  if (!is.null(pool_sizes) && all(c("property", "drawn") %in% names(pool_sizes))) {

    if (identical(selection$settings$scope, "global")) {

      ### scope = "global" draws every eligible row, so the survivors are the
      ### draw, and each property's are those that carry it (#153)
      kept             <- analysis$sample_id %in% keep_ids
      pool_sizes$drawn <- vapply(pool_sizes$property,
                                 function(p) sum(!is.na(analysis[[p]][kept])),
                                 integer(1), USE.NAMES = FALSE)

      selection$pool_sizes <- pool_sizes

    } else if (!is.null(retained)) {

      pool_sizes$drawn <- vapply(pool_sizes$property,
                                 function(p) length(unique(retained$pool_id[retained$property == p])),
                                 integer(1), USE.NAMES = FALSE)

      selection$pool_sizes <- pool_sizes

    }

  }

  selection$rows_removed <- (selection$rows_removed %||% 0L) + as.integer(n_removed)

  selection

}


## ---------------------------------------------------------------------------
## axis_columns(), masked_columns(), mask_ranges() — the axis and its mask
## ---------------------------------------------------------------------------

#' The spectral axis of a role map, and the columns on it that are masked
#'
#' @description
#' A spectral column holds one of two roles. A `predictor` is modeled. A
#' `masked` column is measured and kept on the axis but never modeled:
#' `standardize(remove_water = TRUE)` gives the water bands that role, where
#' it used to delete them, so the spectral transform's windows read real
#' neighbors on either side of a band and the band is dropped after it.
#' Together the two roles are the axis, in role-map order, which the
#' validator holds to strictly decreasing wavenumber.
#'
#' A reader that models, scales, selects or counts the spectra reads the
#' `predictor` role, as it always has. A reader that needs the axis whole
#' reads it here: the transform, `standardize()`, `average()`'s mean, the
#' data fingerprint, `predict()`'s door and `select_training()`'s axis. These
#' helpers and the role vocabulary are the only code that spells the masked
#' role, so no reader restates the rule.
#'
#' @param role_map Tibble with `variable` and `role` columns.
#'
#' @return Character. `axis_columns()`: the predictor and masked columns;
#'   `masked_columns()`: the masked ones. Both in role-map order, empty when
#'   there are none.
#'
#' @noRd
axis_columns <- function(role_map) {

  as.character(role_map$variable[role_map$role %in% c("predictor", "masked")])

}

#' @rdname axis_columns
#' @noRd
masked_columns <- function(role_map) {

  as.character(role_map$variable[role_map$role %in% "masked"])

}

#' Each run of masked columns as a wavenumber range
#'
#' @description
#' How a mask crosses to another grid: `select_training()` takes its mask as
#' ranges (`mask = `), and a run of masked columns on one axis is the range
#' from its lowest wavenumber to its highest. On a grid that shares the axis
#' the ranges select the same columns; on a finer one they select the
#' columns between the run's own ends.
#'
#' @param wn Numeric. The axis's wavenumbers, in column order.
#' @param masked Logical, one per column of the axis.
#'
#' @return A two-column numeric matrix, low then high, one row per run, in
#'   increasing order; `NULL` when nothing is masked.
#'
#' @noRd
mask_ranges <- function(wn, masked) {

  if (!any(masked)) return(NULL)

  runs   <- rle(as.logical(masked))
  ends   <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  inside <- which(runs$values)

  ranges <- t(vapply(inside, function(r) range(wn[starts[r]:ends[r]]), numeric(2)))

  unname(ranges[order(ranges[, 1]), , drop = FALSE])

}

#' Which wavenumbers lie in any of a set of ranges
#'
#' @param wn Numeric. Wavenumbers.
#' @param ranges A two-column matrix, low then high, one range per row, or
#'   `NULL`.
#'
#' @return Logical, one per wavenumber, bounds included; all `FALSE` for
#'   `NULL` ranges.
#'
#' @noRd
in_ranges <- function(wn, ranges) {

  inside <- rep(FALSE, length(wn))

  for (i in seq_len(NROW(ranges))) inside <- inside | (wn >= ranges[i, 1] & wn <= ranges[i, 2])

  inside

}


## ---------------------------------------------------------------------------
## sort_axis_decreasing() — Put the axis in decreasing order
## ---------------------------------------------------------------------------

#' Put an object's spectral axis in decreasing wavenumber order
#'
#' @description
#' Reorders the axis's columns ([axis_columns()]: the predictors and any
#' masked columns) among themselves, in `data$analysis` and `data$role_map`
#' alike, so a masked column keeps its place between its neighbors. Names,
#' values and roles are untouched and every other column keeps its place.
#' Shared by [spectra()] and [standardize()]: both sort their axis on this
#' helper, since a source can arrive in either order (a KSSL-shaped library
#' is stored increasing) and every check and downstream step assumes
#' decreasing.
#'
#' @param x `horizons_data.` The object.
#'
#' @return `list.` With elements:
#'   - `x`: The object, reordered through `set_analysis()` when anything moved
#'   - `sorted`: Whether any column moved
#'
#' @noRd
sort_axis_decreasing <- function(x) {

  analysis <- x$data$analysis
  role_map <- x$data$role_map

  pred_vars <- axis_columns(role_map)
  pred_rows <- match(pred_vars, role_map$variable)

  ### A predictor name that is not a wavenumber leaves the order to the
  ### validator rather than being pushed to the end.
  wavenumbers <- wn_values(pred_vars)
  axis_order  <- order(wavenumbers, decreasing = TRUE)

  if (anyNA(wavenumbers) || identical(axis_order, seq_along(pred_vars))) {

    return(list(x = x, sorted = FALSE))

  }

  ## The same slots in both tables, filled in the new order ------------------

  role_map[pred_rows, ] <- role_map[pred_rows[axis_order], ]

  cols <- names(analysis)
  cols[cols %in% pred_vars] <- pred_vars[axis_order]

  list(
    x      = set_analysis(x, analysis[, cols, drop = FALSE], role_map),
    sorted = TRUE
  )

}
