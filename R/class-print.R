## ---------------------------------------------------------------------------
## print(), format() and summary() for horizons objects
## ---------------------------------------------------------------------------
## One method each, built from sections. Each section is a pair: a function
## that reads its facts from the object (NULL when its slot is absent) and a
## function that turns those facts into lines, at print length or at summary
## length. summary() keeps the facts as a horizons_summary; print() and
## format() write the same facts at print length, so the two cannot disagree
## on a number. The sections and their order are the list SECTIONS at the end
## of this file: a later stage adds its output as one pair and one entry.

## The width of a line's label: "Data        55 samples, ...". Values of
## several lines continue under the first, indented as far.
PRINT_LABEL_WIDTH <- 12L

## ---------------------------------------------------------------------------
## Drawing helpers
## ---------------------------------------------------------------------------

#' The header's rule, at the width asked for
#'
#' @description
#' Drawn by cli, so its line character falls back to ASCII where Unicode is
#' not available and its weight follows cli's color settings.
#'
#' @param text Character(1). The rule's label.
#' @param width Numeric(1). The width to draw at; the console's when not
#'   finite.
#' @return Character(1).
#' @keywords internal
#' @noRd
rule_line <- function(text, width) {

  if (!is.finite(width)) width <- cli::console_width()

  cli::style_bold(format(cli::rule(left = text, width = width)))

}

#' A labeled field: the label padded to its column, then the value
#'
#' @description
#' Each element of `value` starts a line; a line longer than the width wraps,
#' and every line after the first is indented to the value's column, those of
#' a wrapped element `hang` spaces further.
#'
#' @param label Character(1). Fits within `PRINT_LABEL_WIDTH - 1` characters;
#'   `""` for a field continuing the one above.
#' @param value Character. One element per line before wrapping.
#' @param width Numeric(1). The line width; `Inf` wraps nothing.
#' @param hang Integer(1). The further indent of a wrapped element's lines.
#' @return Character, one element per line; empty when `value` is.
#' @keywords internal
#' @noRd
field_lines <- function(label, value, width, hang = 0L) {

  value <- as.character(value)

  if (!length(value)) return(character(0))

  room <- if (is.finite(width)) max(width - PRINT_LABEL_WIDTH, 10L) else Inf
  body <- unlist(lapply(value, function(v) {
    wrapped <- as.character(cli::ansi_strwrap(v, width = room, exdent = hang))
    if (length(wrapped)) wrapped else ""
  }))

  indent <- strrep(" ", PRINT_LABEL_WIDTH)
  first  <- paste0(as.character(cli::ansi_align(label, PRINT_LABEL_WIDTH)), body[1])

  if (length(body) == 1L) return(first)

  c(first, paste0(indent, body[-1]))

}

#' A table's lines, its columns aligned, dropping columns that do not fit
#'
#' @description
#' Each column is left-aligned on its display width, two spaces apart. When
#' the table is wider than `width`, columns are dropped from the right until
#' it fits, never the first `keep`, and the dropped columns' headers are
#' returned so the caller can name them under the table.
#'
#' @param columns A list of character vectors of equal length, each a
#'   column with its header first.
#' @param width Numeric(1). The widest the table may be; `Inf` drops nothing.
#' @param keep Integer(1). The leading columns that are never dropped.
#' @return A list: `lines`, character, the header line first; `dropped`,
#'   character, the headers of the columns dropped, in order.
#' @keywords internal
#' @noRd
table_lines <- function(columns, width, keep = 1L) {

  widths <- vapply(columns, function(col) max(cli::ansi_nchar(col, type = "width")), numeric(1))
  wide   <- function(k) sum(widths[seq_len(k)]) + 2 * (k - 1)

  shown <- length(columns)

  while (is.finite(width) && shown > keep && wide(shown) > width) shown <- shown - 1L

  padded <- Map(function(col, w) as.character(cli::ansi_align(col, w)),
                columns[seq_len(shown)], widths[seq_len(shown)])
  lines  <- sub(" +$", "", do.call(paste, c(unname(padded), sep = "  ")))

  dropped <- vapply(columns[-seq_len(shown)], function(col) col[[1]], character(1))

  list(lines = lines, dropped = unname(dropped))

}

#' The symbols the printed lines use, with their plain-text fallbacks
#'
#' @description
#' Where the console cannot show Unicode (cli's [cli::is_utf8_output()]),
#' each symbol falls back to plain text: the range's dash to " to ", the
#' plus-minus sign to "+/-", R squared to "R2" and cm-1's superscripts to
#' "cm-1". cli supplies the superscripts' fallbacks and has no plus-minus
#' sign, so that one is the package's.
#'
#' @param name Character(1): `"range"`, `"plus_minus"`, `"r2"` or `"per_cm"`.
#' @return Character(1).
#' @keywords internal
#' @noRd
sym <- function(name) {

  utf8 <- cli::is_utf8_output()

  switch(name,
    range      = if (utf8) cli::symbol$en_dash else " to ",
    plus_minus = if (utf8) "\u00b1" else "+/-",
    r2         = paste0("R", cli::symbol$sup_2),
    per_cm     = paste0("cm", cli::symbol$sup_minus, cli::symbol$sup_1)
  )

}

#' Numbers as printed: a fixed count of decimals
#'
#' @param x Numeric.
#' @param digits Integer(1). Decimals to show.
#' @return Character, as long as `x`; `"NA"` for a missing value.
#' @keywords internal
#' @noRd
fmt_num <- function(x, digits) {

  out <- formatC(as.double(x), format = "f", digits = digits)
  out[is.na(x)] <- "NA"

  out

}

#' A count and its noun, plural unless the count is one
#'
#' @param n Numeric(1).
#' @param noun Character(1), singular.
#' @return Character(1), e.g. `"1 sample"`, `"55 samples"`.
#' @keywords internal
#' @noRd
count_of <- function(n, noun) {

  paste0(n, " ", noun, if (!identical(as.numeric(n), 1)) "s")

}

#' A value as printed, or "unknown" when there is none
#'
#' @param value Any vector, or `NULL`.
#' @return Character(1): the values joined by commas.
#' @keywords internal
#' @noRd
or_unknown <- function(value) {

  if (is.null(value) || !length(value)) "unknown" else paste(value, collapse = ", ")

}

## ---------------------------------------------------------------------------
## Data
## ---------------------------------------------------------------------------

#' The Data section's facts: the table's size, its axis and its variables
#'
#' @description
#' Reads the axis as every reader of it does ([axis_wavenumbers()]), masked
#' columns included, and counts the masked columns beside the predictors.
#'
#' @param x A horizons object.
#' @return `NULL` without an analysis table; otherwise a list: `n_samples`,
#'   `n_predictors`, `n_masked`, `range` (the axis's highest and lowest
#'   wavenumber, `NULL` when it has none), `step` (the median spacing in
#'   cm-1, `NA` when unknown), `outcome` and `responses` (variable names),
#'   `first_ids` (the first three sample ids) and `memory` (the analysis
#'   table's size, an `object_size`).
#' @keywords internal
#' @noRd
data_facts <- function(x) {

  analysis <- x$data$analysis

  if (is.null(analysis)) return(NULL)

  role_map <- x$data$role_map
  role_of  <- function(role) {
    if (is.data.frame(role_map)) as.character(role_map$variable[role_map$role %in% role]) else character(0)
  }

  axis <- axis_wavenumbers(x)
  axis <- axis[!is.na(axis)]

  ids <- as.character(analysis$sample_id)

  list(
    n_samples    = x$data$n_rows %||% nrow(analysis),
    n_predictors = x$data$n_predictors %||% length(role_of("predictor")),
    n_masked     = length(masked_columns(role_map)),
    range        = if (length(axis)) rev(range(axis)) else NULL,
    step         = if (length(axis) > 1) axis_spacing_cm(x) else NA_real_,
    outcome      = role_of("outcome"),
    responses    = role_of("response"),
    first_ids    = utils::head(ids, 3),
    memory       = utils::object.size(analysis)
  )

}

#' The Data section's lines
#'
#' @description
#' At print length one line: the samples, the predictors with the axis's
#' range in whole wavenumbers and any masked columns, and the outcome, or
#' the responses when no outcome is set. At summary length that line, then
#' the first sample ids, the range to one decimal with the step, the
#' responses and the table's size in memory.
#'
#' @param facts [data_facts()]'s list, or `NULL`.
#' @param detail `"print"` or `"summary"`.
#' @param all Every section's facts, as [summary_facts()] returns them.
#' @param n The tables' row cap, `NULL` for each table's own (not used here).
#' @param width Numeric(1). The line width.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
data_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  masked <- if (facts$n_masked > 0) paste0(facts$n_masked, " masked")

  predictors <- if (isTRUE(facts$n_predictors > 0)) {

    ends   <- unique(fmt_num(facts$range, 0))
    within <- c(if (length(ends)) paste0(paste(ends, collapse = sym("range")), " ", sym("per_cm")), masked)

    paste0(count_of(facts$n_predictors, "predictor"),
           if (length(within)) paste0(" (", paste(within, collapse = ", "), ")"))

  }

  variables <- if (length(facts$outcome)) {
    paste(facts$outcome, collapse = ", ")
  } else if (length(facts$responses)) {
    paste0("responses: ", paste(facts$responses, collapse = ", "))
  }

  line <- paste(c(count_of(facts$n_samples, "sample"), predictors, variables), collapse = ", ")

  if (detail == "print") return(field_lines("Data", line, width))

  more <- c(
    if (length(facts$first_ids)) {
      paste0("sample ids: ", paste(facts$first_ids, collapse = ", "),
             if (facts$n_samples > length(facts$first_ids)) ", ...")
    },
    if (length(facts$range) && facts$range[1] != facts$range[2]) {
      paste0("range: ", fmt_num(facts$range[1], 1), sym("range"), fmt_num(facts$range[2], 1), " ", sym("per_cm"),
             if (!is.na(facts$step)) paste0("; step: ", fmt_num(facts$step, 2), " ", sym("per_cm")))
    },
    if (length(facts$outcome) && length(facts$responses)) {
      paste0("responses: ", paste(facts$responses, collapse = ", "))
    },
    paste0("memory: ", format(facts$memory, units = "auto"))
  )

  field_lines("Data", c(line, more), width)

}

## ---------------------------------------------------------------------------
## Selection
## ---------------------------------------------------------------------------

#' The Selection section's facts: the record of the draw
#'
#' @param x A horizons object.
#' @return `NULL` without a selection record; otherwise
#'   [describe_selection()]'s strings, each `"unknown"` where the record
#'   lacks it, with `rows_removed`, the rows that left since the draw.
#' @keywords internal
#' @noRd
selection_facts <- function(x) {

  if (is.null(x$selection)) return(NULL)

  removed <- x$selection$rows_removed

  c(describe_selection(x$selection),
    list(rows_removed = if (is.numeric(removed) && length(removed) == 1) removed else 0))

}

#' The Selection section's lines
#'
#' @description
#' At print length three lines: the scope, groups, k and the rows the draw
#' started from; the rows drawn per property; the space and the twins
#' excluded. At summary length every fact of the record, with the rows
#' removed since the draw when there are some.
#'
#' @inheritParams data_lines
#' @param facts [selection_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
selection_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  removed <- if (facts$rows_removed > 0) paste0("rows removed since the draw: ", facts$rows_removed)

  if (detail == "print") {

    return(field_lines("Selection", c(
      paste0(facts$scope, " scope (", facts$groups, "), k = ", facts$k, "; ",
             facts$target_rows, " target rows, ", facts$pool_rows, " pool rows"),
      paste0("drawn per property: ", facts$drawn),
      paste0("space: ", facts$space, ", ", facts$metric, "; twins: ", facts$twins),
      removed
    ), width))

  }

  field_lines("Selection", c(
    paste0(facts$scope, " scope (", facts$groups, "); properties: ", facts$properties, "; k = ", facts$k),
    paste0("targets: ", facts$target_rows, " rows (source: ", facts$target_source, ")"),
    paste0("pool: ", facts$pool_rows, " rows, ", facts$n_membership, " membership rows"),
    paste0("drawn per property: ", facts$drawn),
    paste0("space: ", facts$space, ", ", facts$metric),
    paste0("twins excluded: ", facts$twins),
    removed
  ), width)

}

## ---------------------------------------------------------------------------
## Configuration
## ---------------------------------------------------------------------------

#' The Configuration section's facts: the grid and its tuning settings
#'
#' @description
#' The grid's axes are read from the configurations themselves
#' (`config$configs`), so they are what the grid holds.
#'
#' @param x A horizons object.
#' @return `NULL` without a `config` slot; otherwise a list: `n_configs`,
#'   `outcome`, `outcome_range`, `models`, `transformations`,
#'   `preprocessing`, `feature_selection` (each `NULL` before
#'   `configure()`), and `tuning` (`grid_size`, `bayesian_iter`,
#'   `cv_folds`).
#' @keywords internal
#' @noRd
configuration_facts <- function(x) {

  cfg <- x$config

  if (!is.list(cfg)) return(NULL)

  configs    <- cfg$configs
  n_configs  <- cfg$n_configs %||% NROW(configs)
  configured <- isTRUE(n_configs > 0)

  axis_values <- function(column) {
    if (configured && is.data.frame(configs) && column %in% names(configs)) unique(as.character(configs[[column]]))
  }

  outcome <- if (configured) {
    cfg$expansion$outcome %||% data_facts(x)$outcome
  }

  list(
    n_configs         = if (configured) n_configs else 0L,
    outcome           = outcome,
    outcome_range     = if (configured) cfg$outcome_range,
    models            = axis_values("model"),
    transformations   = axis_values("transformation"),
    preprocessing     = axis_values("preprocessing"),
    feature_selection = axis_values("feature_selection"),
    tuning            = list(grid_size     = cfg$tuning$grid_size,
                             bayesian_iter = cfg$tuning$bayesian_iter,
                             cv_folds      = cfg$tuning$cv_folds)
  )

}

#' The Configuration section's lines
#'
#' @description
#' Printed under the label "Configured". At print length, on an object
#' configured and not yet evaluated, one line: the configurations, the
#' models and how many values each other axis takes. At summary length that
#' line, then the outcome and its range when it is not the default, each
#' axis's values and the tuning settings; before `configure()`, the tuning
#' defaults.
#'
#' @inheritParams data_lines
#' @param facts [configuration_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
configuration_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  tuning <- paste0("grid size ", or_unknown(facts$tuning$grid_size),
                   ", Bayesian iterations ", or_unknown(facts$tuning$bayesian_iter),
                   ", CV folds ", or_unknown(facts$tuning$cv_folds))

  if (facts$n_configs == 0) {

    if (detail == "print") return(character(0))

    return(field_lines("Configured", c("0 configurations", paste0("tuning defaults: ", tuning)), width))

  }

  axes <- c(if (length(facts$transformations)) count_of(length(facts$transformations), "transformation"),
            if (length(facts$preprocessing)) paste0(length(facts$preprocessing), " preprocessing"),
            if (length(facts$feature_selection)) paste0(length(facts$feature_selection), " feature selection"))

  line <- paste0(count_of(facts$n_configs, "configuration"),
                 if (length(facts$models)) paste0(": ", paste(facts$models, collapse = ", ")),
                 if (length(axes)) paste0("; ", paste(axes, collapse = ", ")))

  if (detail == "print") {

    ## Once evaluated, the header carries the count and the results follow
    if (!is.null(all$evaluation)) return(character(0))

    return(field_lines("Configured", line, width))

  }

  range <- facts$outcome_range
  shown <- is.numeric(range) && !identical(as.double(range), DEFAULT_OUTCOME_RANGE)

  field_lines("Configured", c(
    line,
    paste0("outcome: ", or_unknown(facts$outcome),
           if (shown) paste0("; outcome range: ", format_outcome_range(range))),
    paste0("transformations: ", or_unknown(facts$transformations)),
    paste0("preprocessing: ", or_unknown(facts$preprocessing)),
    paste0("feature selection: ", or_unknown(facts$feature_selection)),
    paste0("tuning: ", tuning)
  ), width)

}

## ---------------------------------------------------------------------------
## Checks: validate()'s record
## ---------------------------------------------------------------------------

#' The Checks section's facts: validate()'s record, counted
#'
#' @description
#' Counts the failed checks of `validation$checks` by severity. A check
#' that passed carries no severity on the record, so only failures are
#' counted. A record without its checks table (one set by hand) gives the
#' errors from `passed` alone.
#'
#' @param x A horizons object.
#' @return `NULL` when `validate()` has not run; otherwise a list: `passed`,
#'   `n_errors` and `n_warnings` (`NA` when the record cannot say),
#'   `failed` (each failed check's description and severity), `checks` (the
#'   table, or `NULL`), `n_spectral`, `n_response` and `n_removed` (the
#'   outlier ids flagged and removed) and `response_trim` (the request for
#'   `evaluate()`, or `NULL`).
#' @keywords internal
#' @noRd
checks_facts <- function(x) {

  v <- x$validation

  if (!is.list(v) || is.null(v$passed)) return(NULL)

  checks <- v$checks
  table  <- is.data.frame(checks) && all(c("status", "severity", "description") %in% names(checks))
  failed <- if (table) checks[checks$status == "fail", , drop = FALSE]

  count <- function(severity) if (table) sum(failed$severity == severity) else NA_integer_

  out <- v$outliers

  list(
    passed        = isTRUE(v$passed),
    n_errors      = if (table) count("ERROR") else if (isTRUE(v$passed)) 0L else NA_integer_,
    n_warnings    = count("WARNING"),
    failed        = if (table) paste0(failed$description, " (", tolower(failed$severity), ")") else character(0),
    checks        = if (table) checks,
    n_spectral    = length(out$spectral_ids),
    n_response    = length(out$response_ids),
    n_removed     = length(out$removed_ids),
    response_trim = out$response_trim
  )

}

#' The Checks section's lines
#'
#' @description
#' At print length one line, once `validate()` has run: its errors and
#' warnings, with "evaluate() would refuse" when there is an error. At
#' summary length that line, then the failed checks by name, the outliers
#' flagged and removed and any response trim requested; "validate() not
#' run" before it has run.
#'
#' @inheritParams data_lines
#' @param facts [checks_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
checks_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) {

    return(if (detail == "summary") field_lines("Checks", "validate() not run", width) else character(0))

  }

  errors <- if (is.na(facts$n_errors)) "1 or more errors" else count_of(facts$n_errors, "error")

  line <- paste0("validate(): ", errors,
                 if (!is.na(facts$n_warnings)) paste0(", ", count_of(facts$n_warnings, "warning")),
                 if (!facts$passed) "; evaluate() would refuse")

  if (detail == "print") return(field_lines("Checks", line, width))

  trim <- facts$response_trim

  field_lines("Checks", c(
    line,
    if (length(facts$failed)) paste0("failed: ", paste(facts$failed, collapse = ", ")),
    paste0("outliers flagged: ", facts$n_spectral, " spectral, ", facts$n_response, " response; ",
           facts$n_removed, " removed"),
    if (is.list(trim)) {
      paste0("response trim requested: ", or_unknown(trim$threshold),
             " x IQR, on evaluate()'s training rows")
    }
  ), width)

}

## ---------------------------------------------------------------------------
## Log
## ---------------------------------------------------------------------------

#' The Log section's facts: the log itself
#'
#' @param x A horizons object.
#' @return The log table, or `NULL` when the object has none.
#' @keywords internal
#' @noRd
log_facts <- function(x) {

  if (is.data.frame(x$log)) x$log else NULL

}

#' The Log section's lines
#'
#' @description
#' At print length one line, when the log has rows: its warnings and notes,
#' counted. At summary length the counts, then every row in order: when its
#' call ran, the verb, for a warning its topic, and the message. A row
#' without a time (a log built by hand) shows none.
#'
#' @inheritParams data_lines
#' @param facts [log_facts()]'s table, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
log_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  rows   <- nrow(facts)
  counts <- paste0(count_of(sum(facts$type == "warning", na.rm = TRUE), "warning"), ", ",
                   count_of(sum(facts$type == "note", na.rm = TRUE), "note"))

  if (detail == "print") {

    if (rows == 0) return(character(0))

    return(field_lines("Log", paste0(counts, "; summary() for the full record"), width))

  }

  if (rows == 0) return(field_lines("Log", "(empty)", width))

  time <- if ("time" %in% names(facts)) format(facts$time, "%Y-%m-%d %H:%M:%S") else rep(NA, rows)
  when <- ifelse(is.na(time), "", paste0(time, " "))

  entries <- paste0(when, facts$verb, "()",
                    ifelse(facts$type == "warning", paste0(" warning (", facts$topic, ")"), ""),
                    ": ", facts$message)

  field_lines("Log", c(counts, entries), width, hang = 2L)

}

## ---------------------------------------------------------------------------
## The header, and the sections gathered and written
## ---------------------------------------------------------------------------

#' The most derived horizons class of an object
#'
#' @param x A horizons object.
#' @return Character(1).
#' @keywords internal
#' @noRd
horizons_class <- function(x) {

  ## horizons_ensemble inherits horizons_fit, which inherits horizons_eval
  for (cls in c("horizons_ensemble", "horizons_fit", "horizons_eval")) {
    if (inherits(x, cls)) return(cls)
  }

  "horizons_data"

}

#' Whether an object holds nothing: no data and nothing on its log
#'
#' @param facts [summary_facts()]'s list.
#' @return Logical(1).
#' @keywords internal
#' @noRd
is_empty_facts <- function(facts) {

  is.null(facts$data) && (is.null(facts$log) || nrow(facts$log) == 0)

}

#' The header's description of the object
#'
#' @param facts [summary_facts()]'s list.
#' @return Character(1), e.g. `"55 samples, 9 configurations"`.
#' @keywords internal
#' @noRd
header_description <- function(facts) {

  if (is_empty_facts(facts)) return("empty")

  n_configs <- facts$configuration$n_configs %||% 0

  paste0(count_of(facts$data$n_samples %||% 0, "sample"),
         if (n_configs > 0) paste0(", ", count_of(n_configs, "configuration")))

}

#' The header: the class and its one-line description, on a rule
#'
#' @description
#' Built once for both lengths, with "summary" after the class at summary
#' length. An empty object's header is followed by the hint to load data.
#'
#' @param facts [summary_facts()]'s list.
#' @inheritParams data_lines
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
header_lines <- function(facts, detail, width) {

  text <- paste0(facts$class, if (detail == "summary") " summary", ": ", header_description(facts))

  c(rule_line(text, width), if (is_empty_facts(facts)) "Use spectra() to load data.")

}

#' Every section's facts, as summary() keeps them
#'
#' @param x A horizons object.
#' @return A list: `class`, then one element per entry of `SECTIONS`, in its
#'   order, each that section's facts or `NULL`.
#' @keywords internal
#' @noRd
summary_facts <- function(x) {

  c(list(class = horizons_class(x)), lapply(SECTIONS, function(section) section$facts(x)))

}

#' Write gathered facts as lines, at either length
#'
#' @description
#' The header, then each section of `SECTIONS` in order. A section that
#' stands apart (a table) starts its lines with a blank one; runs of blank
#' lines are kept to one and none ends the output.
#'
#' @param facts [summary_facts()]'s list.
#' @param detail `"print"` or `"summary"`.
#' @param n The tables' row cap, `NULL` for each table's own.
#' @param width Numeric(1). The line width; `Inf` wraps nothing.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
format_facts <- function(facts, detail, n, width) {

  lines <- header_lines(facts, detail, width)

  for (name in names(SECTIONS)) {
    lines <- c(lines, SECTIONS[[name]]$lines(facts[[name]], detail, facts, n, width))
  }

  blank <- lines == ""
  lines <- lines[!(blank & c(FALSE, utils::head(blank, -1)))]

  while (length(lines) && lines[length(lines)] == "") lines <- lines[-length(lines)]

  lines

}

#' Check print()'s and format()'s `n` and `width`
#'
#' @param n,width The arguments.
#' @param call The frame a refusal reports.
#' @return `width`, with `NULL` read as the console's width; aborts with
#'   class `horizons_error_input` for a value either cannot take.
#' @keywords internal
#' @noRd
check_print_args <- function(n, width, call = rlang::caller_env()) {

  check_arg(rlang::check_number_whole, n, min = 1, allow_infinite = TRUE, allow_null = TRUE, call = call)
  check_arg(rlang::check_number_whole, width, min = 1, allow_infinite = TRUE, allow_null = TRUE, call = call)

  width %||% cli::console_width()

}

## ---------------------------------------------------------------------------
## The methods
## ---------------------------------------------------------------------------

#' Print a horizons object
#'
#' @description
#' `print()` shows a horizons object on one screen: a header naming its class
#' and what it holds, then one line or block per kind of fact the object
#' carries, in the order the verbs add them. A section whose slot is empty
#' shows nothing. `format()` returns the same lines as a character vector.
#'
#' @details
#' On a data object, a configured one and a validated one:
#'
#' - **Header**: the class, then the samples and, once [configure()] has
#'   run, the configurations; "empty" for an object holding nothing, with a
#'   pointer to [spectra()].
#' - **Data**: the samples; the predictors with the axis's range in whole
#'   wavenumbers and any masked columns; the outcome, or the responses when
#'   no outcome is set.
#' - **Selection**: on a training set drawn by [select_training()], the
#'   scope, groups and k, the rows of the targets and the pool, the rows
#'   drawn per property, the similarity space and the twins excluded.
#' - **Configured**: once [configure()] has run and until [evaluate()] has,
#'   the configurations, their models and how many values each other axis
#'   takes.
#' - **Checks**: once [validate()] has run, its failed checks counted by
#'   severity, with "evaluate() would refuse" when one is an error (an
#'   ERROR-level check is one [evaluate()] and [fit()] refuse).
#' - **Log**: the warnings and notes on the object's log, counted; their
#'   text is in [summary()][summary.horizons_data()].
#'
#' Nothing that changes from run to run (a size in memory, a runtime, a
#' time) is printed; [summary()][summary.horizons_data()] has them. Lines are
#' drawn with cli, so they follow the console's width, and where the console
#' cannot show Unicode the symbols fall back to plain text: "7480 to 615"
#' for the range's dash, "cm-1", "R2" and "+/-".
#'
#' @param x A horizons object: `horizons_data`, or an object evaluated,
#'   fitted or ensembled from one.
#' @param n The number of rows to show of the tables an evaluated, fitted or
#'   ensembled object prints, at most: a whole number of at least 1, or
#'   `Inf` for every row. `NULL`, the default, shows the five best
#'   configurations of an evaluation and up to ten members of a fit.
#' @param width The width of the output: a whole number of at least 1, or
#'   `Inf`, which wraps no line and shows every column of a table. `NULL`,
#'   the default, is the console's width ([cli::console_width()]).
#' @param ... Not used.
#'
#' @return `print()` returns `x`, invisibly. `format()` returns a character
#'   vector, one element per line.
#'
#' @seealso [summary.horizons_data()], which shows every section in full and
#'   returns its facts as an object.
#'
#' @export
print.horizons_data <- function(x, n = NULL, width = NULL, ...) {

  cat(format(x, n = n, width = width, ...), sep = "\n")

  invisible(x)

}

#' @rdname print.horizons_data
#' @export
format.horizons_data <- function(x, n = NULL, width = NULL, ...) {

  width <- check_print_args(n, width)

  ## Until the evaluated, fitted and ensembled sections are built from the
  ## same pairs, an object with results prints as it did before them.
  if (!is.null(x$evaluation$results)) return(utils::capture.output(print_horizons_legacy(x)))

  format_facts(summary_facts(x), "print", n, width)

}

#' Summarize a horizons object
#'
#' @description
#' `summary()` gathers every section `print()` shows, at full length, into an
#' object of class `horizons_summary`; printing it shows each section in
#' full. It reads the object as it stands and never refuses one.
#'
#' @details
#' A `horizons_summary` is a list with one part per section, `NULL` where the
#' object has no such slot:
#'
#' - `class`: the object's class, the most derived of `horizons_data`,
#'   `horizons_eval`, `horizons_fit` and `horizons_ensemble`.
#' - `data`: `n_samples`, `n_predictors`, `n_masked`, `range` (the axis's
#'   highest and lowest wavenumber), `step` (its median spacing in cm-1),
#'   `outcome`, `responses`, `first_ids` (the first three sample ids) and
#'   `memory` (the analysis table's size).
#' - `selection`: the record of a [select_training()] draw: `scope`,
#'   `groups`, `properties`, `k`, `target_rows`, `target_source`,
#'   `pool_rows`, `drawn`, `n_membership`, `space`, `metric`, `twins`,
#'   `removed_suffix` and `rows_removed`, as text, "unknown" where the
#'   record lacks one.
#' - `configuration`: `n_configs`, `outcome`, `outcome_range`, the values of
#'   each axis of the grid (`models`, `transformations`, `preprocessing`,
#'   `feature_selection`) and `tuning` (`grid_size`, `bayesian_iter`,
#'   `cv_folds`).
#' - `checks`: [validate()]'s record: `passed`, `n_errors` and `n_warnings`
#'   (the failed checks of each severity), `failed` (each failed check),
#'   `checks` (the table of checks), `n_spectral`, `n_response` and
#'   `n_removed` (outlier ids flagged and removed) and `response_trim`.
#' - `log`: the object's log, as stored.
#'
#' Printed, the summary shows each section's `print()` line, then: the first
#' sample ids, the axis's range to one decimal and its step, the responses
#' and the table's size in memory under Data; every fact of a selection
#' record; the outcome, its range when it is not the default, each axis's
#' values and the tuning settings under Configured ("0 configurations" and
#' the tuning defaults before [configure()]); the failed checks, the
#' outliers and any response trim requested under Checks ("validate() not
#' run" before it has); and every row of the log with the time its call ran.
#'
#' @param object A horizons object.
#' @param x A `horizons_summary`.
#' @param ... Not used.
#'
#' @return `summary()` returns a `horizons_summary`. Its `print()` method
#'   returns it invisibly, and its `format()` method returns a character
#'   vector, one element per line.
#'
#' @seealso [print.horizons_data()]
#'
#' @export
summary.horizons_data <- function(object, ...) {

  ## Until the evaluated, fitted and ensembled sections are built from the
  ## same pairs, an object with results is summarized as it was before them.
  if (!is.null(object$evaluation$results)) return(summary_horizons_legacy(object))

  structure(summary_facts(object), class = "horizons_summary")

}

#' @rdname summary.horizons_data
#' @export
format.horizons_summary <- function(x, ...) {

  format_facts(x, "summary", Inf, cli::console_width())

}

#' @rdname summary.horizons_data
#' @export
print.horizons_summary <- function(x, ...) {

  cat(format(x, ...), sep = "\n")

  invisible(x)

}

## ---------------------------------------------------------------------------
## The sections, in the order they print
## ---------------------------------------------------------------------------
## Each entry pairs a section's facts function and its lines function; its
## name is its part of the horizons_summary. A later stage adds its output as
## one entry here, at its place in the order.

SECTIONS <- list(
  data          = list(facts = data_facts,          lines = data_lines),
  selection     = list(facts = selection_facts,     lines = selection_lines),
  configuration = list(facts = configuration_facts, lines = configuration_lines),
  checks        = list(facts = checks_facts,        lines = checks_lines),
  log           = list(facts = log_facts,           lines = log_lines)
)
