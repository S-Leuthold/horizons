#' Pipeline: Join Response Data
#'
#' @description
#' Joins lab-measured response data to a `horizons_data` object. This is the
#' bridge between spectral preprocessing and modeling - everything downstream
#' (`configure()`, `evaluate()`, etc.) requires response data.
#'
#' @details
#' `add_response()` performs a left join between the horizons analysis tibble
#' and a source of lab-measured data. Only columns named in `variable` are
#' joined; all other source columns are ignored.
#'
#' **Source types:**
#'
#' * **tibble/data.frame** (canonical): Joined directly. User controls all
#'   preprocessing.
#'
#' * **character path** (convenience): Read via `readr::read_csv()`, then
#'   joined. CSV only - for other formats, read the data yourself and pass
#'   the tibble.
#'
#' **Join behavior:**
#'
#' Left-join semantics matching `dplyr::left_join()` conventions. Strict exact
#' matching - no case-folding or fuzzy matching, and no number read as text
#' or text as a number: keys that `dplyr::left_join()` cannot join without
#' converting one are refused at the door, naming both types. An integer key
#' joins a double one, and a key of text of any class on either side (a
#' factor, ids built with `glue`) is read as the plain text it holds before
#' the join; text does not join a number, so a source whose lab ids
#' `readr::read_csv()` read as numbers is refused against `sample_id`, which
#' is text (read the key as text instead). When no sample matches, the
#' join is refused; when fewer than half match, it runs and warns
#' (`horizons_warning_coverage`, naming the unmatched samples on the
#' object's log); when half or more match, the unmatched samples are named
#' in a note on the log and counted in verbose output. The refusal and the
#' warning say when a case or whitespace difference would match more samples,
#' and how to fix it.
#'
#' **Missing values:**
#'
#' "Matched" counts samples whose join key is found in the source. A matched
#' sample whose value is `NA` in the source is matched but unmeasured, so the
#' console also reports, and the call's note on the log records, the
#' non-missing count of each variable. Rows with missing values are kept: an
#' object can carry several responses (`select_training()` puts every pool
#' response on one object), and a row missing one of them may carry another. `evaluate()` and
#' `fit()` drop the rows whose outcome is `NA` when they model it.
#'
#' An `NA` join key on either side is refused before anything is joined, and
#' the error gives the number of `NA` keys on each side. An `NA` key
#' identifies no sample; left in, it would be matched to an `NA` key on the
#' other side. On the horizons side one is usually left by `parse_ids(too_few
#' = "na")`: resolve it with `parse_ids()` or drop the row. `average()`
#' refuses an `NA` grouping value for the same reason, so a chain that
#' already ran `average()` cannot reach `add_response()` with an `NA`
#' `sample_id`. On the source side, drop the rows that have no key.
#'
#' **Duplicate detection:**
#'
#' Aborts if duplicates exist in either the source join key (would multiply
#' spectral rows) or the horizons join key (indicates replicates haven't been
#' averaged - suggests `average()` first).
#'
#' **Repeated calls:**
#'
#' Can be called multiple times to join variables from different sources.
#' Aborts if a variable name already exists in the analysis tibble.
#'
#' Joined variables receive `role = "response"` in the role map. Use
#' `configure()` to promote one response to `role = "outcome"` for modeling.
#'
#' @param x `horizons_data`. Object from pipeline (post-`average()`, unique
#'   `sample_id` required).
#' @param source `tibble, data.frame, or character path`. Response data source.
#'   If a path, read via `readr::read_csv()`.
#' @param variable `character vector`. Column name(s) in the source to join as
#'   response variables. Required - no default. Must be columns of plain
#'   numbers: a number carrying a class (`units`, `integer64`) is refused,
#'   naming its class, to be converted first.
#' @param by `character`. Join key. Default `"sample_id"`. Use a named vector
#'   for mismatched column names: `c("sample_id" = "Lab_ID")` where the name
#'   is the horizons-side column and the value is the source-side column.
#' @param verbose `logical(1)`. Print the join's report. Default:
#'   `getOption("horizons.verbose", TRUE)`, as every verb's.
#'
#' @return A modified `horizons_data` object with:
#'   * Response columns added to `data$analysis`
#'   * New entries in `data$role_map` with `role = "response"`
#'   * Updated `data$n_responses` count
#'   * A note on the object's `log` recording the call, after any coverage
#'     warning or note: the variables, which are its `ids`, the source (its
#'     path, or a data frame), the key, the samples matched and the measured
#'     values per variable
#'
#' @examples
#' \dontrun{
#' # Tibble source (canonical)
#' lab <- readr::read_csv("lab_results.csv")
#' hd |> add_response(lab, variable = c("SOC", "POM_C"), by = "sample_id")
#'
#' # Path source (convenience)
#' hd |> add_response("lab_results.csv", variable = "SOC")
#'
#' # Named join key (different column names)
#' hd |> add_response(lab, variable = "SOC", by = c("sample_id" = "Lab_ID"))
#'
#' # Multiple sources (separate calls)
#' hd |>
#'   add_response(lab_carbon, variable = c("SOC", "POM_C")) |>
#'   add_response(lab_ph, variable = "pH")
#' }
#'
#' @export

add_response <- function(x,
                         source,
                         variable,
                         by      = "sample_id",
                         verbose = getOption("horizons.verbose", TRUE)) {

  ## ---------------------------------------------------------------------------
  ## Step 1: Input validation
  ## ---------------------------------------------------------------------------

  ## 1.1 x must be horizons_data -----------------------------------------------

  if (!inherits(x, "horizons_data")) {

    abort_horizons(
      "{.arg x} must be a horizons_data object, not {.obj_type_friendly {x}}.",
      kind = "input"
    )

  }

  ## 1.1b The object as it arrives (#234) ------------------------------------------

  x <- validate_horizons_data(x)

  check_arg(rlang::check_bool, verbose)

  ## 1.2-1.3 The source: a data frame, or a CSV file read -------------------

  read         <- read_response_source(source)
  source       <- read$data
  source_label <- read$label

  ## 1.4 variable is non-empty and unique ----------------------------------------
  ### rlang exports no checker for a character vector.

  if (!is.character(variable) || length(variable) == 0) {

    abort_horizons(
      "{.arg variable} must be a character vector of column names, not {.obj_type_friendly {variable}}.",
      kind = "input"
    )

  }

  if (anyDuplicated(variable)) {

    dup_vars <- unique(variable[duplicated(variable)])

    abort_horizons(c(
      "{.arg variable} names a column more than once.",
      "x" = "Repeated: {.field {dup_vars}}."
    ), kind = "input")

  }

  ## 1.5 variable columns exist in source --------------------------------------

  missing_vars <- setdiff(variable, names(source))

  if (length(missing_vars) > 0) {

    abort_horizons(c(
      "{cli::qty(missing_vars)}{?A variable is/Variables are} not in the source data.",
      "x" = "Missing: {.field {missing_vars}}.",
      "i" = "Available: {.field {names(source)}}."
    ), kind = "input")

  }

  ## 1.5b No variable takes a name horizons reserves, such as `.flag` ---------

  check_reserved_columns(variable,
                         remedy = "Rename the column before joining it with {.fn add_response}.")

  ## 1.5 variable columns are numeric ------------------------------------------

  non_numeric <- variable[!vapply(source[variable], is.numeric, logical(1))]

  if (length(non_numeric) > 0) {

    non_numeric_types <- vapply(
      source[non_numeric], function(col) class(col)[1], character(1)
    )
    type_strs <- paste0(non_numeric, " (", non_numeric_types, ")")

    abort_horizons(c(
      "Response variables must be numeric.",
      "x" = "Not numeric: {type_strs}."
    ), kind = "input")

  }

  ## 1.5c variable columns are plain numbers ----------------------------------
  ## The rule spectra() holds a wavelength column to (check_plain_numbers())

  check_plain_numbers(source, variable, "Response variables")

  ## 1.6 variable names don't already exist in horizons data -------------------

  existing <- intersect(variable, names(x$data$analysis))

  if (length(existing) > 0) {

    current_responses <- x$data$role_map$variable[x$data$role_map$role == "response"]

    abort_horizons(c(
      "{cli::qty(existing)}{?A variable is/Variables are} already in the data.",
      "x" = "Already present: {.field {existing}}.",
      "i" = if (length(current_responses)) "Current responses: {.field {current_responses}}.",
      "i" = "Rename the source column, or join a different variable."
    ), kind = "input")

  }

  ## 1.7-1.10 The key: one column on each side, read as the join reads it,
  ## of types that join, with no NA and no repeat on either side, matching at
  ## least one sample ---------------------------------------------------------
  ## The door validator refuses duplicate sample_ids, with average() as the
  ## remedy, so a repeat on the horizons side is reached only by a meta key.
  ## The table's key is read for the join only; the object keeps its column
  ## as it is.

  keys         <- check_join_keys(x$data$analysis, source, by)
  by_horizons  <- keys$by_data
  by_source    <- keys$by_source
  horizons_key <- keys$data_key
  source       <- keys$source

  ## ---------------------------------------------------------------------------
  ## Step 2: Prepare join
  ## ---------------------------------------------------------------------------

  ## Select only join key + variable columns from source -----------------------

  join_cols   <- c(by_source, variable)
  source_slim <- source[, join_cols, drop = FALSE]

  ## ---------------------------------------------------------------------------
  ## Step 3: Diagnose match quality
  ## ---------------------------------------------------------------------------

  horizons_ids <- x$data$analysis[[by_horizons]]
  source_ids   <- source_slim[[by_source]]
  n_horizons   <- length(horizons_ids)
  matched      <- horizons_ids %in% source_ids
  n_matched    <- sum(matched)
  n_unmatched  <- n_horizons - n_matched
  match_rate   <- n_matched / n_horizons

  ## No match at all was refused with the key checks, with the case and
  ## whitespace hints (keys$hints), which the under-half warning carries too.

  collector     <- log_open("add_response")
  unmatched_ids <- as.character(x$data$analysis$sample_id[!matched])

  ## Under half matched: the result is weaker than its output shows ------------
  ## Half or more: the unmatched samples are reported, not warned.

  low_match <- match_rate < 0.5

  if (low_match) {

    log_warning(collector, "coverage", c(
      "{n_matched} of {n_horizons} samples matched the source, so {n_unmatched} {?has/have} no response values.",
      keys$hints
    ), ids = unmatched_ids)

  } else if (n_unmatched > 0) {

    log_note(collector,
             "{n_unmatched} of {n_horizons} samples matched nothing in the source, so their responses are {.code NA}.",
             ids = unmatched_ids)

  }

  ## ---------------------------------------------------------------------------
  ## Step 4: Execute join
  ## ---------------------------------------------------------------------------

  ## Build the by argument for dplyr::left_join() ----------------------------

  join_by <- stats::setNames(by_source, by_horizons)

  ## Join onto the key columns only; the table itself is written below -------
  ### NA keys were refused in 1.8; na_matches = "never" states the same rule.

  key_cols   <- intersect(c("sample_id", by_horizons), names(x$data$analysis))
  table_keys <- x$data$analysis[, key_cols, drop = FALSE]
  table_keys[[by_horizons]] <- horizons_key

  joined <- dplyr::left_join(
    table_keys,
    source_slim,
    by         = join_by,
    na_matches = "never"
  )

  ## ---------------------------------------------------------------------------
  ## Step 5: Update object
  ## ---------------------------------------------------------------------------

  ## Count measured values per variable ----------------------------------------
  ## n_matched counts join-key hits; a matched sample whose source value is NA
  ## is matched but unmeasured. Count what each variable actually carries.

  n_non_missing <- vapply(variable,
                          function(v) sum(!is.na(joined[[v]])),
                          integer(1))

  ## Add the response columns, their roles and the counts ----------------------
  ### sample_id rides along as the row key: add_columns() refuses the columns
  ### unless the join kept the table's rows in order, then drops it.

  x <- add_columns(x,
                   columns = joined[, intersect(c("sample_id", variable), names(joined)), drop = FALSE],
                   role    = "response")

  ## ---------------------------------------------------------------------------
  ## Step 5b: Re-validate
  ## ---------------------------------------------------------------------------

  x <- validate_horizons_data(x)

  ## The call's record: what was joined, from where --------------------------
  ## A note, never raised, after the coverage event; its ids are the
  ## variables joined.

  from     <- if (identical(source_label, "tibble")) "a data frame" else "{.file {source_label}}"
  on       <- if (identical(by_horizons, by_source)) "{.field {by_horizons}}" else "{.field {by_horizons}} = {.field {by_source}}"
  measured <- paste0(variable, " ", n_non_missing, collapse = ", ")

  log_note(collector,
           paste0("Joined {.field {variable}} from ", from, " on ", on,
                  ": {n_matched} of {n_horizons} samples matched, with measured values per variable: {measured}."),
           ids = variable)

  x$log <- log_close(collector, x$log)

  ## ---------------------------------------------------------------------------
  ## Step 6: Progress output
  ## ---------------------------------------------------------------------------

  if (verbose) {

    matched_str <- paste0(n_matched, "/", n_horizons, " samples")

    if (n_unmatched > 0 && !low_match) {

      matched_str <- paste0(matched_str, " (", n_unmatched, " unmatched \u2192 NA)")

    }

    ## Under half matched the line is yellow; its hints are in the warning.
    matched_line <- paste0("Matched: ", matched_str)

    cat(paste0("\u251C\u2500 ", cli::style_bold("Adding response data"), "...\n"))
    cat(paste0("\u2502  \u251C\u2500 Source: ", source_label, "\n"))
    cat(paste0("\u2502  \u251C\u2500 ",
               if (low_match) cli::col_yellow(matched_line) else matched_line, "\n"))
    cat("\u2502  \u2514\u2500 Variables:\n")

    for (i in seq_along(variable)) {
      branch <- if (i < length(variable)) "\u251C\u2500" else "\u2514\u2500"
      cat(paste0("\u2502     ", branch, " ", variable[i], ": ",
                 n_non_missing[[i]], "/", n_horizons, " non-missing\n"))
    }
    cat("\u2502\n")

  }

  signal_log(collector, x)

  ## ---------------------------------------------------------------------------
  ## Step 7: Return
  ## ---------------------------------------------------------------------------

  x

}


## ---------------------------------------------------------------------------
## The source and the key, shared with score_predictions()
## ---------------------------------------------------------------------------

#' Read the measured values a verb joins
#'
#' @description
#' The one reading of a `source` argument, [add_response()]'s and
#' [score_predictions()]'s: a data frame is taken as it is, ungrouped (dplyr
#' groups, often left by `summarise()`, mean nothing to a table of measured
#' values), and a single string is the path of a CSV file, read with
#' `readr::read_csv()`. Anything else, or a path to no file, is refused as an
#' input error.
#'
#' @param source The argument as given.
#' @param call The frame the refusals report: the verb's.
#' @return List: `data`, the table, and `label`, the file's path, or
#'   `"tibble"` for a data frame.
#' @keywords internal
#' @noRd
read_response_source <- function(source, call = rlang::caller_env()) {

  is_path   <- is.character(source) && length(source) == 1
  is_tibble <- inherits(source, "data.frame")

  if (!is_path && !is_tibble) {

    abort_horizons(
      "{.arg source} must be a data frame or the path of a CSV file, not {.obj_type_friendly {source}}.",
      kind = "input", call = call
    )

  }

  if (!is_path) return(list(data = dplyr::ungroup(source), label = "tibble"))

  if (!file.exists(source)) {

    abort_horizons(c(
      "The source file does not exist.",
      "x" = "Path: {.file {source}}."
    ), kind = "input", call = call)

  }

  list(data = readr::read_csv(source, show_col_types = FALSE), label = source)

}

#' Check that two tables join on one key, each row to one source row
#'
#' @description
#' The one set of key checks behind every verb that joins measured values
#' onto a table, [add_response()]'s and [score_predictions()]'s. `by` names
#' one column, present on both sides. A key of text of any class on either
#' side (a factor, ids built with glue, a meta column `spectra()` kept with
#' its class) is read as the plain text it holds (`plain_text()`): a class
#' left on it would ride into the joined key, whose type is the two keys'
#' common one, or have no common type with the other side's text at all.
#' Then the two keys must join without a conversion, neither may hold an
#' `NA`, and the source's may not repeat a value; the table's may not
#' either, unless the join is many-to-one. Last, at least one of the table's
#' keys must match the source's; the refusal carries the case and whitespace
#' hints (`key_match_hints()`), which are returned for [add_response()]'s
#' under-half warning. Each refusal is an input error naming the side by its
#' label.
#'
#' @param data The table joined onto.
#' @param source The table holding the values joined.
#' @param by The verb's `by`: one column name, or one named
#'   (`c(table_col = "source_col")`) when the two sides name it differently.
#' @param labels Character(2), named `data` and `source`: the words the
#'   messages name each side by: `c(data = "horizons", source = "source")`
#'   gives "the horizons data" and "the source".
#' @param many_to_one Logical(1). `FALSE` (the default): the table's key
#'   may not repeat either, [add_response()]'s rule for the object's table.
#'   `TRUE`: the table's key may repeat, and each of its rows joins the one
#'   source row of its sample: [score_predictions()]'s, whose predictions
#'   hold a sample once per configuration under `predict(config = "all")`,
#'   and once per scan when replicate scans are predicted one row each.
#' @param call The frame the refusals report: the verb's.
#' @return List: `by_data` and `by_source`, the key's column on each side;
#'   `data_key`, the table's key as the join reads it; `source`, with its
#'   key read so; and `hints`, the case and whitespace hints, empty when
#'   neither would match more samples.
#' @keywords internal
#' @noRd
check_join_keys <- function(data,
                            source,
                            by,
                            labels      = c(data = "horizons", source = "source"),
                            many_to_one = FALSE,
                            call        = rlang::caller_env()) {

  data_label   <- labels[["data"]]
  source_label <- labels[["source"]]

  ## The key names one column on each side -----------------------------------

  if (length(by) > 1) {

    abort_horizons(c(
      "{.arg by} must name one join column, not {length(by)}.",
      "x" = "Got: {.field {by}}.",
      "i" = "Make a composite key column first, then join on it."
    ), kind = "input", call = call)

  }

  ### NULL, character(0), NA or a number name no column; a named string passes.
  check_arg(rlang::check_string, by, call = call)

  ### A `by` of length one is named or not; it cannot be partly named.
  if (!is.null(names(by)) && any(names(by) != "")) {

    by_data   <- names(by)
    by_source <- unname(by)

  } else {

    by_data   <- by
    by_source <- by

  }

  if (!by_data %in% names(data)) {

    abort_horizons(c(
      "The join column {.field {by_data}} is not in the {data_label} data.",
      "i" = "Available: {.field {names(data)}}."
    ), kind = "input", call = call)

  }

  if (!by_source %in% names(source)) {

    abort_horizons(c(
      "The join column {.field {by_source}} is not in the {source_label} data.",
      "i" = "Available: {.field {names(source)}}."
    ), kind = "input", call = call)

  }

  ## A text key is read as text -----------------------------------------------

  given_data_key   <- data[[by_data]]
  given_source_key <- source[[by_source]]

  data_key <- if (is_text(given_data_key)) plain_text(given_data_key) else given_data_key

  if (is_text(given_source_key)) source[[by_source]] <- plain_text(given_source_key)
  source_key <- source[[by_source]]

  ## The two keys join without a conversion -----------------------------------
  ## The join's own rule, checked on the keys alone, with no rows: dplyr joins
  ## an integer key to a double one, but not text to a number. Converting one
  ## here would not be exact (as.character(1e5) is "1e+05"), and %in% would
  ## convert silently, so it is refused. The keys keep their class with no
  ## rows: `key[0]` drops a class that has no `[` method of its own, which
  ## would hide it from this check and leave it to the join.

  no_rows <- function(key) {
    kept       <- attributes(key)
    kept$names <- NULL
    key        <- key[0]
    attributes(key) <- kept
    key
  }

  key_types_join <- rlang::try_fetch(
    {
      dplyr::left_join(tibble::tibble(key = no_rows(data_key)),
                       tibble::tibble(key = no_rows(source_key)), by = "key")
      TRUE
    },
    dplyr_error_join_incompatible_type = function(e) FALSE
  )

  if (!key_types_join) {

    remedy <- if (is.character(data_key)) {
      "Read the {source_label}'s {.field {by_source}} as text, as {.code readr::read_csv(file, col_types = readr::cols({by_source} = \"c\"))} does, so each key is kept as written."
    } else {
      "Give {.field {by_source}} in the {source_label} the type {.field {by_data}} has in the {data_label} data before joining."
    }

    abort_horizons(c(
      "The join keys hold different types, so no key can match exactly.",
      "x" = "{.field {by_data}} is {.obj_type_friendly {given_data_key}} in the {data_label} data and {.field {by_source}} is {.obj_type_friendly {given_source_key}} in the {source_label}.",
      "i" = remedy
    ), kind = "input", call = call)

  }

  ## No NA keys on either side ------------------------------------------------
  ## An NA key identifies no sample. Left in, an NA on each side would pass
  ## the duplicate checks below and be joined to each other.

  n_na_data   <- sum(is.na(given_data_key))
  n_na_source <- sum(is.na(source_key))

  if (n_na_data > 0 || n_na_source > 0) {

    na_counts <- c(
      if (n_na_data > 0)   paste0(n_na_data, " in ", data_label, " data ('", by_data, "')"),
      if (n_na_source > 0) paste0(n_na_source, " in ", source_label, " ('", by_source, "')")
    )

    abort_horizons(c(
      "NA values in join key: {paste(na_counts, collapse = ', ')}.",
      "i" = "An NA key identifies no sample, so it cannot be joined.",
      "i" = "Drop the rows without a key, or fill their keys in, then join."
    ), kind = "input", call = call)

  }

  ## No repeated key in the source --------------------------------------------

  source_dup_idx <- duplicated(source_key)

  if (any(source_dup_idx)) {

    dup_vals   <- unique(source_key[source_dup_idx])
    dup_counts <- table(source_key)[as.character(dup_vals)]
    dup_strs   <- paste0('"', names(dup_counts), '" (', dup_counts, "x)")

    abort_horizons(c(
      "Duplicate values in {source_label} join key {.field {by_source}}.",
      "x" = "Duplicated: {dup_strs}.",
      "i" = "Each sample must appear exactly once in the {source_label} data."
    ), kind = "input", call = call)

  }

  ## No repeated key in the table, unless the join is many-to-one -------------

  data_dup_idx <- if (many_to_one) FALSE else duplicated(given_data_key)

  if (any(data_dup_idx)) {

    dup_vals   <- unique(given_data_key[data_dup_idx])
    dup_counts <- table(given_data_key)[as.character(dup_vals)]
    dup_strs   <- paste0('"', names(dup_counts), '" (', dup_counts, "x)")

    abort_horizons(c(
      "Duplicate values in {data_label} join key {.field {by_data}}.",
      "x" = "Duplicated: {dup_strs}.",
      "i" = "Each sample must have its own key value to join on."
    ), kind = "input", call = call)

  }

  ## No sample matched: nothing to join ---------------------------------------
  ## The case and whitespace hints ride on this refusal and on add_response()'s
  ## under-half warning.

  data_ids <- unique(data_key)
  hints    <- key_match_hints(data_ids, source_key, by_data, by_source, data_label)

  if (!any(data_ids %in% source_key)) {

    data_title   <- tools::toTitleCase(data_label)
    source_title <- tools::toTitleCase(source_label)
    d_preview    <- paste0('"', utils::head(data_ids, 3), '"', collapse = ", ")
    s_preview    <- paste0('"', utils::head(source_key, 3), '"', collapse = ", ")

    abort_horizons(c(
      "No sample in the {data_label} data matches the {source_label}.",
      "x" = "0 of {length(data_ids)} samples matched on {.field {by_data}}.",
      "i" = "{data_title} IDs: {d_preview}{if (length(data_ids) > 3) ', ...' else ''}.",
      "i" = "{source_title} IDs: {s_preview}{if (length(source_key) > 3) ', ...' else ''}.",
      hints
    ), kind = "input", call = call)

  }

  list(by_data = by_data, by_source = by_source, data_key = data_key, source = source, hints = hints)

}

#' Say when a case or whitespace difference would match more samples
#'
#' @description
#' The hints a join's no-match refusal and [add_response()]'s under-half
#' warning carry. The case hint names the change to the source's key that
#' matches more samples, `tolower()` or `toupper()`; when the keys match only
#' with case ignored on both sides, it says so without naming either. The
#' whitespace hint, by the same rule, names `trimws()` on the source only
#' when that matches more samples; when trimming the table's keys would, it
#' says the spaces are there; and when only trimming both would, it says so.
#'
#' @param data_ids The table's keys, each once.
#' @param source_ids The source's keys.
#' @param by_data,by_source Character(1). The key's column in the table and
#'   in the source, as the hints name them.
#' @param data_label Character(1). The table, as the hints name it
#'   (`"horizons"` gives "the horizons data").
#' @return A named character vector of `"i"` bullets, empty when neither
#'   difference would match more samples. The columns' names are written into
#'   each bullet, with their braces doubled, so the bullets read the same in
#'   whichever frame raises them.
#' @keywords internal
#' @noRd
key_match_hints <- function(data_ids, source_ids, by_data, by_source, data_label) {

  n_exact <- sum(data_ids %in% source_ids)
  column  <- gsub("([{}])", "\\1\\1", by_source)
  key     <- gsub("([{}])", "\\1\\1", by_data)

  case_hint <- if (sum(tolower(data_ids) %in% tolower(source_ids)) > n_exact) {

    n_lower <- sum(data_ids %in% tolower(source_ids))
    n_upper <- sum(data_ids %in% toupper(source_ids))
    change  <- if (n_lower >= n_upper) "tolower" else "toupper"

    if (max(n_lower, n_upper) > n_exact) {
      c("i" = paste0("This looks like a case mismatch: try {.code mutate(source, ", column, " = ", change, "(", column, "))}."))
    } else {
      c("i" = paste0("This looks like a case mismatch: {.field ", column, "} matches more samples with case ignored, so give the two keys the same case."))
    }

  }

  whitespace_hint <- if (sum(trimws(data_ids) %in% trimws(source_ids)) > n_exact) {

    if (sum(data_ids %in% trimws(source_ids)) > n_exact) {
      c("i" = paste0("This looks like a whitespace issue: try {.code mutate(source, ", column, " = trimws(", column, "))}."))
    } else if (sum(trimws(data_ids) %in% source_ids) > n_exact) {
      c("i" = paste0("This looks like a whitespace issue: the spaces are in the ", data_label, " data's {.field ", key, "}, so trim them there."))
    } else {
      c("i" = paste0("This looks like a whitespace issue: {.field ", column, "} matches more samples with surrounding spaces ignored, so trim the spaces from both keys."))
    }

  }

  c(case_hint, whitespace_hint)

}
