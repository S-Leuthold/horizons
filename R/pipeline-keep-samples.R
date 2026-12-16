# R/pipeline-keep-samples.R
# Keep or exclude the samples a user names, every scan of each, with each
# exclusion and its reason recorded on the object's log.


## =============================================================================
## Section 1: The verbs
## =============================================================================


## ---------------------------------------------------------------------------
## keep_samples(), exclude_samples() — Keep or remove samples by id
## ---------------------------------------------------------------------------

#' Keep or exclude samples by id
#'
#' @description
#' `keep_samples()` keeps the samples named in `ids` and removes the rest.
#' `exclude_samples()` removes the samples named in `ids` and keeps the
#' rest, and records each sample it removed, with the reason given, on the
#' object's log.
#'
#' An id names a sample, whatever stage the object is at. Before
#' [average()], the replicate scans of a sample share its `sample_id`, and
#' every scan of a sample named in `ids` is kept or removed with it.
#'
#' @details
#' **The rows.** The rows that stay keep the order they have in the table,
#' whatever order `ids` names them in, and their columns are unchanged:
#' `.flag`, the response and metadata columns and the per-row columns
#' [select_training()] writes stay as they were. The two verbs are
#' complements: `keep_samples(x, ids)` and `exclude_samples(x, others)`,
#' where `others` names every other sample, leave the same rows. An id
#' named more than once is read once.
#'
#' A row whose `sample_id` is `NA`, as [parse_ids()] leaves one under
#' `too_few = "na"`, names no sample, so `ids` cannot name it:
#' `keep_samples()` always removes it, and `exclude_samples()` never does.
#'
#' **Refusals.** Each is an input error (`horizons_error_input`):
#'
#' * `x` is not a `horizons_data` object.
#' * `x` has been evaluated, fitted or ensembled. Its splits, models and
#'   ensemble are keyed to the rows it has, and changing them would leave
#'   those describing samples it no longer holds. Keep or exclude samples
#'   before [evaluate()], or start again from the object you evaluated.
#' * `ids` is not a character vector (a factor is read as the text it
#'   holds), or holds an `NA`.
#' * An id in `ids` is not a `sample_id` of the data. The error names up to
#'   five such ids. Ids are matched exactly, as text, so check their case
#'   and spacing. An exclusion that skipped an unknown id would leave in the
#'   data a sample you believe is out.
#' * No row would be left: `keep_samples()` with no ids, or
#'   `exclude_samples()` naming every sample.
#' * `reason` is not `NULL`, one reason, or one reason per id in `ids`.
#'
#' `exclude_samples()` with no ids removes nothing and records the call, so
#' a script that passes a computed list that is sometimes empty keeps
#' working.
#'
#' **The log.** Each call writes one note on the object's log (see
#' [horizons_conditions]); nothing resets the log, so the note stays on the
#' object through every later verb. `keep_samples()`'s note says how many
#' samples and rows were kept of how many, and its `ids` are the samples
#' kept. `exclude_samples()`'s says how many samples and rows were removed,
#' its `ids` are the samples, and its `detail` is a table with one row per
#' sample removed:
#'
#' * `sample_id`: the sample, as `ids` names it
#' * `reason`: the reason given for it, or `NA` when none was. An id named
#'   more than once with different reasons keeps each, joined by `"; "`
#' * `n_rows`: the rows removed with it: its scans before [average()], one
#'   after
#'
#' `dplyr::bind_rows(x$log$detail[x$log$verb == "exclude_samples"])`
#' gathers every exclusion made on the object, to join to a sample table by
#' `sample_id`. A call that removed nothing carries the table with no rows.
#'
#' **What else changes.** A [select_training()] record is kept true, as
#' when [validate()] removes rows: the draw's membership and groups are
#' filtered to the samples left, its counts drawn are recounted, and its
#' `rows_removed` counts what has left since the draw. The configuration and
#' the validation are left as they are. `validate()`'s verdict and flags
#' were read on the rows it saw, so run `validate()` again after changing
#' the rows.
#'
#' @param x A `horizons_data` object, at any stage before [evaluate()].
#' @param ids Character. The `sample_id`s of the samples to keep or
#'   exclude. A factor is read as the text it holds.
#' @param reason `NULL`, or character: why the samples are excluded, one
#'   reason for every sample or one per id in `ids`, in the same order. An
#'   `NA` records no reason for its id. Recorded in the `detail` of the
#'   call's note on the log. Default: `NULL`, no reason.
#' @param verbose `logical(1)`. Print the report. Default:
#'   `getOption("horizons.verbose", TRUE)`, as every verb's.
#'
#' @return `x` with the rows of the samples kept, in the table's order, and:
#'   * `data$n_rows`: recounted
#'   * `selection`: a [select_training()] record, when `x` carries one,
#'     refiltered to the samples left
#'   * `log`: the call's note, with `exclude_samples()`'s table in its
#'     `detail`
#'
#' @seealso [average()], which collapses the scans of each sample, and
#'   [validate()], which can remove spectral outliers.
#'
#' @examples
#' \dontrun{
#' # Keep three samples
#' hd |> keep_samples(c("S001", "S002", "S003"))
#'
#' # Exclude two samples, with the reason for each
#' hd <- hd |>
#'   exclude_samples(c("S014", "S027"),
#'                   reason = c("contaminated in the lab", "mislabeled bag"))
#'
#' # Every sample excluded so far, and why
#' dplyr::bind_rows(hd$log$detail[hd$log$verb == "exclude_samples"])
#' }
#'
#' @export
keep_samples <- function(x,
                         ids,
                         verbose = getOption("horizons.verbose", TRUE)) {

  ## ---------------------------------------------------------------------------
  ## Step 1: The door
  ## ---------------------------------------------------------------------------

  x <- check_samples_object(x)

  check_arg(rlang::check_bool, verbose)

  ids <- unique(read_sample_ids(ids, x$data$analysis$sample_id))

  ## ---------------------------------------------------------------------------
  ## Step 2: The rows kept
  ## ---------------------------------------------------------------------------
  ## A logical over the table, so the rows keep its order and the two verbs
  ## are complements. A row whose id is NA names no sample, so it is never
  ## kept.

  before    <- x$data$analysis$sample_id
  keep      <- before %in% ids
  n_samples <- length(unique(before[!is.na(before)]))
  n_na_rows <- sum(is.na(before))

  if (!any(keep)) {

    abort_horizons(c(
      "{.arg ids} is empty, so all {n_samples} sample{?s} would be removed and no rows left.",
      "i" = "Name the samples to keep."
    ), kind = "input")

  }

  collector <- log_open("keep_samples")

  ## subset_rows() keeps the selection record true, through set_analysis().
  x <- subset_rows(x, keep = keep)
  x <- validate_horizons_data(x, stage = "raw")

  ## ---------------------------------------------------------------------------
  ## Step 3: The call's record
  ## ---------------------------------------------------------------------------

  log_note(collector, c(
    "Kept {length(ids)} of {n_samples} sample{?s} ({sum(keep)} of {length(before)} row{?s}).",
    "i" = if (n_na_rows > 0) "{n_na_rows} row{?s} without a {.field sample_id} {?was/were} removed, since an id cannot name {?it/them}."
  ), ids = ids)

  x$log <- log_close(collector, x$log)

  ## ---------------------------------------------------------------------------
  ## Step 4: Verbose output
  ## ---------------------------------------------------------------------------

  if (verbose) {

    kept_line <- cli::format_inline(
      "Kept {length(ids)} of {n_samples} sample{?s} ({sum(keep)} of {length(before)} row{?s})"
    )

    cat(paste0("\u251C\u2500 ", cli::style_bold("Keeping samples"), "...\n"))

    if (n_na_rows > 0) {

      cat(paste0("\u2502  \u251C\u2500 ", kept_line, "\n"))
      cat(paste0("\u2502  \u2514\u2500 ", cli::format_inline(
        "{n_na_rows} row{?s} without a sample_id removed"
      ), "\n"))

    } else {

      cat(paste0("\u2502  \u2514\u2500 ", kept_line, "\n"))

    }

    cat("\u2502\n")

  }

  signal_log(collector, x)

  x

}


## ---------------------------------------------------------------------------
## exclude_samples()
## ---------------------------------------------------------------------------

#' @rdname keep_samples
#' @export
exclude_samples <- function(x,
                            ids,
                            reason  = NULL,
                            verbose = getOption("horizons.verbose", TRUE)) {

  ## ---------------------------------------------------------------------------
  ## Step 1: The door
  ## ---------------------------------------------------------------------------

  x <- check_samples_object(x)

  check_arg(rlang::check_bool, verbose)

  given   <- read_sample_ids(ids, x$data$analysis$sample_id)
  reasons <- read_exclusion_reasons(reason, given)
  ids     <- reasons$sample_id

  ## ---------------------------------------------------------------------------
  ## Step 2: The rows removed
  ## ---------------------------------------------------------------------------
  ## The complement of keep_samples()'s logical. A row whose id is NA names
  ## no sample, so it is never removed.

  before    <- x$data$analysis$sample_id
  remove    <- before %in% ids
  n_samples <- length(unique(before[!is.na(before)]))

  if (all(remove)) {

    abort_horizons(c(
      "{.arg ids} names every sample in the data, so all {n_samples} sample{?s} would be removed and no rows left.",
      "i" = "Name only the samples to remove."
    ), kind = "input")

  }

  collector <- log_open("exclude_samples")

  ## subset_rows() keeps the selection record true, through set_analysis().
  x <- subset_rows(x, keep = !remove)
  x <- validate_horizons_data(x, stage = "raw")

  ## ---------------------------------------------------------------------------
  ## Step 3: The call's record
  ## ---------------------------------------------------------------------------
  ## One note, whose detail is a row per sample removed: its reason and the
  ## rows that left with it, joined to a sample table by sample_id.

  n_out    <- length(ids)
  rows_out <- sum(remove)

  detail <- tibble::tibble(
    sample_id = reasons$sample_id,
    reason    = reasons$reason,
    n_rows    = as.integer(table(factor(before[remove], levels = ids)))
  )

  if (n_out > 0) {

    log_note(collector, c(
      "Excluded {n_out} sample{?s} ({rows_out} row{?s}): {shown_ids(ids)}.",
      "i" = "Each sample, the reason given for it and the rows removed with it are in this row's {.field detail}."
    ), ids = ids, detail = detail)

  } else {

    log_note(collector, "Excluded no samples, as {.arg ids} named none.", detail = detail)

  }

  x$log <- log_close(collector, x$log)

  ## ---------------------------------------------------------------------------
  ## Step 4: Verbose output
  ## ---------------------------------------------------------------------------

  if (verbose) {

    cat(paste0("\u251C\u2500 ", cli::style_bold("Excluding samples"), "...\n"))
    cat(paste0("\u2502  \u251C\u2500 ", cli::format_inline(
      "Excluded {n_out} of {n_samples} sample{?s} ({rows_out} of {length(before)} row{?s})"
    ), "\n"))
    cat(paste0("\u2502  \u2514\u2500 ", cli::format_inline(
      "{n_samples - n_out} sample{?s} remaining ({x$data$n_rows} row{?s})"
    ), "\n"))
    cat("\u2502\n")

  }

  signal_log(collector, x)

  x

}


## =============================================================================
## Section 2: The door's helpers
## =============================================================================


## ---------------------------------------------------------------------------
## check_samples_object() — The object keep and exclude accept
## ---------------------------------------------------------------------------

#' Refuse an object keep_samples() and exclude_samples() cannot change
#'
#' @description
#' A `horizons_data`, valid at the `raw` stage, where replicate scans share
#' an id, and unpromoted, since its rows change. A row subset adds no
#' duplicate or `NA` id and no new value, so an object valid at the `full`
#' stage on entry is still valid at it on return.
#'
#' @param x The object the user passed.
#' @param call The frame the refusals report: the verb's.
#'
#' @return `x`, validated. Aborts with `horizons_error_input` on an object
#'   of another class or a promoted one, and `horizons_error_validation` on
#'   a malformed one.
#' @noRd
check_samples_object <- function(x, call = rlang::caller_env()) {

  if (!inherits(x, "horizons_data")) {

    abort_horizons(
      "{.arg x} must be a horizons_data object, not {.obj_type_friendly {x}}.",
      kind = "input", call = call
    )

  }

  x <- validate_horizons_data(x, stage = "raw", call = call)

  check_unpromoted(x, call = call)

  x

}


## ---------------------------------------------------------------------------
## read_sample_ids() — The ids a user named, read as text and checked
## ---------------------------------------------------------------------------

#' Read and check the sample ids a user named
#'
#' @description
#' Text of any class, read as the strings it holds (`plain_text()`), as
#' `add_response()` reads a key. An `NA` names no sample, and an id that is
#' not a `sample_id` of the data is refused rather than skipped: an
#' exclusion that skipped a mistyped id would leave in the sample the user
#' believes is out. Repeats are kept, in the order given, so a caller can
#' pair them with other arguments before reading them once.
#'
#' @param ids The user's `ids`.
#' @param sample_ids Character. The table's `sample_id` column.
#' @param call The frame the refusals report: the verb's.
#'
#' @return Character, `ids` as plain text, repeats and order as given.
#'   Aborts with `horizons_error_input`.
#' @noRd
read_sample_ids <- function(ids, sample_ids, call = rlang::caller_env()) {

  if (!is_text(ids)) {

    abort_horizons(
      "{.arg ids} must be a character vector of sample ids, not {.obj_type_friendly {ids}}.",
      kind = "input", call = call
    )

  }

  ids  <- plain_text(ids)
  n_na <- sum(is.na(ids))

  if (n_na > 0) {

    abort_horizons(c(
      "{.arg ids} must not hold {.code NA}, which names no sample.",
      "x" = "It holds {n_na} {.code NA} entr{?y/ies}.",
      "i" = "Drop the {.code NA} entries."
    ), kind = "input", call = call)

  }

  unknown <- setdiff(ids, sample_ids)

  if (length(unknown) > 0) {

    abort_horizons(c(
      "{length(unknown)} id{?s} in {.arg ids} {?names/name} no sample in the data.",
      "x" = "Not a {.field sample_id}: {shown_ids(unknown)}.",
      "i" = "Ids are matched exactly, as text, so check their case and spacing."
    ), kind = "input", call = call)

  }

  ids

}


## ---------------------------------------------------------------------------
## read_exclusion_reasons() — One reason per sample excluded
## ---------------------------------------------------------------------------

#' Pair each sample excluded with the reason given for it
#'
#' @description
#' `reason` is `NULL`, one reason for every id, or one per id as given,
#' repeats included. An id given more than once keeps each distinct reason
#' given for it, joined by `"; "`, so no reason is dropped silently; an
#' `NA` reason is none.
#'
#' @param reason The user's `reason`.
#' @param ids Character. The ids as given, from `read_sample_ids()`.
#' @param call The frame the refusals report: the verb's.
#'
#' @return Tibble with one row per distinct id, in the order first given:
#'   `sample_id` and `reason` (character, `NA` when none was given). Aborts
#'   with `horizons_error_input`.
#' @noRd
read_exclusion_reasons <- function(reason, ids, call = rlang::caller_env()) {

  if (is.null(reason)) {

    reason <- rep(NA_character_, length(ids))

  } else {

    if (!is_text(reason)) {

      abort_horizons(
        "{.arg reason} must be {.code NULL} or a character vector, not {.obj_type_friendly {reason}}.",
        kind = "input", call = call
      )

    }

    reason <- plain_text(reason)

    if (length(reason) == 1L) {

      reason <- rep(reason, length(ids))

    } else if (length(reason) != length(ids)) {

      abort_horizons(c(
        "{.arg reason} must hold one reason for every sample, or one per id in {.arg ids}.",
        "x" = "It holds {length(reason)}, for {length(ids)} id{?s}."
      ), kind = "input", call = call)

    }

  }

  samples <- unique(ids)

  joined <- vapply(samples, function(id) {
    given <- unique(reason[ids == id & !is.na(reason)])
    if (length(given) > 0) paste(given, collapse = "; ") else NA_character_
  }, character(1), USE.NAMES = FALSE)

  tibble::tibble(sample_id = samples, reason = joined)

}
