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

## The width of a line's label column: "Data        55 samples, ...", two
## spaces past the longest labels, "Validation" and "Configured". Values of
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
#' plus-minus sign to "+/-" and cm-1's superscripts to "cm-1". cli supplies
#' the superscripts' fallbacks and has no plus-minus sign, so that one is
#' the package's. R squared is a metric's name, so it comes from
#' [metric_label()], with the same fallback.
#'
#' @param name Character(1): `"range"`, `"plus_minus"` or `"per_cm"`.
#' @return Character(1).
#' @keywords internal
#' @noRd
sym <- function(name) {

  utf8 <- cli::is_utf8_output()

  switch(name,
    range      = if (utf8) cli::symbol$en_dash else " to ",
    plus_minus = if (utf8) "\u00b1" else "+/-",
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

#' A single number, or `NA` for anything else
#'
#' @param value Any value.
#' @return Numeric(1).
#' @keywords internal
#' @noRd
one_number <- function(value) {

  if (is.numeric(value) && length(value) == 1) value else NA_real_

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

#' Words joined as a list is read: "a", "a and b", "a, b and c"
#'
#' @param words Character.
#' @return Character(1).
#' @keywords internal
#' @noRd
and_list <- function(words) {

  n <- length(words)

  if (n <= 1) return(paste(words, collapse = ""))

  paste0(paste(words[-n], collapse = ", "), " and ", words[n])

}

#' A line under a table, wrapped to the width
#'
#' @description
#' A line that does not sit in the label column (the pointer under a table,
#' a flag) wraps when it is wider than the width, its later lines indented
#' two spaces.
#'
#' @param text Character. One element per line before wrapping.
#' @param width Numeric(1). The line width; `Inf` wraps nothing.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
note_lines <- function(text, width) {

  if (!is.finite(width)) return(as.character(text))

  ## strwrap() keeps a line shorter than its width, so a line as wide as the
  ## table above it fits at one more
  unlist(lapply(text, function(t) as.character(cli::ansi_strwrap(t, width = width + 1, exdent = 2))))

}

#' A runtime as printed: seconds, or minutes past one
#'
#' @param secs Numeric(1), or `NULL`.
#' @return Character(1), or `NULL` when `secs` is not a single number.
#' @keywords internal
#' @noRd
fmt_runtime <- function(secs) {

  if (!is.numeric(secs) || length(secs) != 1 || is.na(secs)) return(NULL)

  if (secs > 60) paste(fmt_num(secs / 60, 1), "min") else paste(fmt_num(secs, 1), "sec")

}

## ---------------------------------------------------------------------------
## The results tables, as the evaluated and fitted sections print them
## ---------------------------------------------------------------------------

## The decimals each metric prints with: three for those on the outcome's
## scale and for R squared and CCC, two for RPD, one for RRMSE, a percentage
METRIC_DIGITS <- c(rmse = 3L, rrmse = 1L, rsq_trad = 3L, ccc = 3L, rpd = 2L, mae = 3L)

#' Whether a slot's results tables can be read as the accessors read them
#'
#' @description
#' The accessors validate the object first; print() and summary() never
#' refuse one, so they read the tables only when the columns the accessors'
#' table functions use are there, and the rank metric is one of `METRICS`.
#'
#' @param tables The `evaluation` or `models` slot.
#' @param configs `config$configs`.
#' @return Logical(1).
#' @keywords internal
#' @noRd
readable_tables <- function(tables, configs) {

  has <- function(table, columns) is.data.frame(table) && all(columns %in% names(table))
  metric <- tables[["metric"]]

  is.list(tables) &&
    has(tables$results, c("config_id", "status")) &&
    has(tables$metrics, c("config_id", "outcome", "set", "group", ".metric", ".estimate", "std_err", "n_bounded")) &&
    has(tables$notes, c("config_id", "type", "note")) &&
    has(configs, c("config_id", "model", "transformation", "preprocessing", "feature_selection")) &&
    is.character(metric) && length(metric) == 1 && isTRUE(metric %in% names(METRICS))

}

#' The grid of configurations a results section's tables are read with
#'
#' @param x A horizons object.
#' @return `config$configs`, or `NULL` when the `config` slot is not a list
#'   (one set by hand), so the facts never stop print() or summary().
#' @keywords internal
#' @noRd
grid_of <- function(x) {

  if (is.list(x$config)) x$config$configs

}

#' The tables a results section keeps, as the accessors return them
#'
#' @description
#' The same calls [collect_metrics()][evaluation_accessors],
#' [collect_notes()][evaluation_accessors] and
#' [show_best()][evaluation_accessors] make, at their defaults and with
#' every row, so a summary's tables are theirs.
#'
#' @inheritParams readable_tables
#' @return A list: `metrics`, `notes` and `best`, each `NULL` when the
#'   tables cannot be read ([readable_tables()]).
#' @keywords internal
#' @noRd
accessor_parts <- function(tables, configs) {

  if (!readable_tables(tables, configs)) return(list(metrics = NULL, notes = NULL, best = NULL))

  list(metrics = table_metrics(tables, configs, "long", METRIC_SETS),
       notes   = table_notes(tables, configs, NOTE_TYPES),
       best    = table_best(tables, configs, NULL, Inf))

}

#' One reading from a `metrics` table, pooled over groups
#'
#' @param metrics A long `metrics` table.
#' @param ids Character. The configurations.
#' @param set,metric Character(1).
#' @param column `".estimate"` or `"std_err"`.
#' @return Numeric, as long as `ids`; `NA` where there is no reading.
#' @keywords internal
#' @noRd
reading_of <- function(metrics, ids, set, metric, column = ".estimate") {

  rows <- metrics[metrics$set %in% set & metrics$.metric %in% metric & is.na(metrics$group), , drop = FALSE]

  rows[[column]][match(ids, rows$config_id)]

}

#' The metrics a reading shows: the rank metric first, then the others
#'
#' @description
#' A metric in `extra` that the rank metric repeats is shown as RMSE
#' instead, so no metric is shown twice.
#'
#' @param metric Character(1). The rank metric.
#' @param extra Character. The other metrics asked for.
#' @return Character: `metric`, then the others.
#' @keywords internal
#' @noRd
shown_metrics <- function(metric, extra) {

  extra <- unique(ifelse(extra == metric, "rmse", extra))

  c(metric, setdiff(as.character(extra), metric))

}

#' A table's first column: each row's rank and id
#'
#' @description
#' A row without a rank shows its id alone, indented as far as the ranked
#' rows' ids; with no rank in the table, the ids stand alone.
#'
#' @param ids Character. The rows' ids.
#' @param ranks Integer, as long as `ids`: each row's rank, `NA` for none.
#' @return Character, as long as `ids`.
#' @keywords internal
#' @noRd
ranked_names <- function(ids, ranks) {

  rank_text <- ifelse(is.na(ranks), "", as.character(ranks))

  if (any(nzchar(rank_text))) paste(formatC(rank_text, width = max(nchar(rank_text))), ids) else ids

}

#' A results table's lines: one row per configuration, its readings beside it
#'
#' @description
#' The first column is the row's rank and id; then any `lead` columns; then
#' the cross-validated value of the rank metric with its standard error;
#' then the test value of the rank metric and of each metric in `extra`. A
#' row without a rank (a member with no cross-validated value of the metric)
#' shows its id alone, and a failed one reads "failed". Columns drop from the
#' right when the table is wider than `width`, never the id, the `lead`
#' columns or the cross-validated value ([table_lines()]), and are named
#' under it with `pointer`.
#'
#' @param metrics A long `metrics` table.
#' @param ids Character. The rows' configurations, in order.
#' @param ranks Integer, as long as `ids`: each row's rank, `NA` for none.
#' @param failed Logical, as long as `ids`: whether the row failed.
#' @param metric Character(1). The rank metric.
#' @param extra Character. The other metrics whose test values are shown.
#' @param pointer Character(1). The accessor that has the dropped columns.
#' @param width Numeric(1). The widest the table may be.
#' @param lead A list of columns, each character with its header first, as
#'   long as `ids` after it: an ensemble's weights. `NULL` for none.
#' @return Character, one element per line. The table's heading is its
#'   caller's, on the line above, so the first column has no header.
#' @keywords internal
#' @noRd
results_table_lines <- function(metrics, ids, ranks, failed, metric, extra, pointer, width, lead = NULL) {

  first <- c("", ranked_names(ids, ranks))

  fmt <- function(set, m) ifelse(failed, "", fmt_num(reading_of(metrics, ids, set, m), METRIC_DIGITS[[m]]))

  value <- reading_of(metrics, ids, "cv", metric)
  se    <- reading_of(metrics, ids, "cv", metric, "std_err")
  cv    <- fmt_num(value, METRIC_DIGITS[[metric]])
  cv    <- ifelse(is.na(value) | is.na(se), cv, paste(cv, sym("plus_minus"), fmt_num(se, METRIC_DIGITS[[metric]])))
  cv[failed] <- "failed"

  columns <- c(
    list(first), lead, list(c(paste("CV", metric_label(metric)), cv)),
    lapply(shown_metrics(metric, extra), function(m) c(paste("Test", metric_label(m)), fmt("test", m)))
  )

  pointed_table_lines(columns, width, 2L + length(lead), pointer)

}

#' The Weight column of a table of members
#'
#' @description
#' The one home of the column `print()`'s members table and `summary()`'s
#' Test table show on an ensembled object: each member's weight to three
#' decimals, blank for a member the weights do not hold or whose weight is
#' `NA`, and blank throughout when the weights cannot be read, so the column
#' is always as long as the rows.
#'
#' @param weights The ensemble's weights table (`member`, `coef`), or
#'   `NULL`.
#' @param ids Character. The rows' members.
#' @return Character: `"Weight"`, then one cell per id.
#' @keywords internal
#' @noRd
weight_column <- function(weights, ids) {

  w <- as.double(weights$coef)[match(ids, weights$member)]

  c("Weight", ifelse(is.na(w), "", fmt_num(w, 3)))

}

#' A table's lines, with the columns the width dropped named under it
#'
#' @description
#' The table as [table_lines()] draws it, then, when columns were dropped,
#' "Not shown: <their headers>; <pointer>", naming where they can be read.
#'
#' @inheritParams table_lines
#' @param pointer Character(1). Where the dropped columns can be read.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
pointed_table_lines <- function(columns, width, keep, pointer) {

  drawn <- table_lines(columns, width, keep)

  c(drawn$lines,
    if (length(drawn$dropped)) note_lines(paste0("Not shown: ", paste(drawn$dropped, collapse = ", "), "; ", pointer),
                                          width))

}

#' The line for the predictions the response bound changed, of one row
#'
#' @param ref Character(1). How the row is named ("Member 1",
#'   "Configuration 2", "Ensemble", or an id).
#' @param n Numeric(1). How many predictions the bound changed, above zero.
#' @param set Character(1). `"test"` or `"train"`.
#' @return Character(1).
#' @keywords internal
#' @noRd
bound_sentence <- function(ref, n, set) {

  paste0(ref, ": ", n, " ", set_words(set)$noun, " prediction", if (n != 1) "s",
         " fell outside the response bound and ", if (n != 1) "were" else "was",
         " bound to prevent runaway metrics.")

}

#' The lines for the test or training predictions the response bound changed
#'
#' @description
#' One line for each row and set whose count is above zero, naming the row
#' as the table does.
#'
#' @param metrics A long `metrics` table.
#' @param refs Character, named by configuration: how each row is named
#'   ("Member 1", "Configuration 2", or an id).
#' @param sets Character. `"test"`, or `"test"` and `"train"`.
#' @param width Numeric(1).
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
bound_lines <- function(metrics, refs, sets, width) {

  counts <- bounded_counts(list(metrics = metrics))
  counts <- counts[counts$config_id %in% names(refs) & counts$set %in% sets, , drop = FALSE]
  counts <- counts[order(match(counts$config_id, names(refs)), match(counts$set, sets)), , drop = FALSE]

  if (nrow(counts) == 0) return(character(0))

  text <- vapply(seq_len(nrow(counts)), function(i) {
    bound_sentence(refs[[counts$config_id[i]]], counts$n[i], counts$set[i])
  }, character(1))

  note_lines(text, width)

}

#' The distinct errors and warnings a results section's notes hold
#'
#' @param notes A `notes` table.
#' @param noun Character(1). What a row is: `"configuration"` or `"member"`.
#' @return Character, one element per distinct note: its type, how many
#'   rows it came from, and its text.
#' @keywords internal
#' @noRd
distinct_notes <- function(notes, noun) {

  notes <- notes[notes$type %in% c("error", "warning"), , drop = FALSE]

  if (nrow(notes) == 0) return(character(0))

  key   <- paste(notes$type, notes$note, sep = "\r")
  first <- !duplicated(key)

  vapply(which(first), function(i) {
    n <- length(unique(notes$config_id[key == key[i]]))
    paste0(notes$type[i], " in ", count_of(n, noun), ": ", notes$note[i])
  }, character(1))

}

#' How a Bayesian search ended, counted over the rows of a `search` table
#'
#' @param bayes_stop Character: the table's `bayes_stop`.
#' @return Character(1), e.g. `"3 completed, 6 not run"`.
#' @keywords internal
#' @noRd
search_ends <- function(bayes_stop) {

  words <- c(completed = "completed", no_improve = "stopped with no improvement",
             stopped_on_error = "stopped on an error")
  ends  <- ifelse(is.na(bayes_stop), "not run", unname(words[bayes_stop]))
  ends[is.na(ends)] <- bayes_stop[is.na(ends)]

  shown <- c(unname(words), "not run")
  shown <- c(intersect(shown, ends), setdiff(unique(ends), shown))

  paste(vapply(shown, function(end) paste(sum(ends == end), end), character(1)), collapse = ", ")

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
#'   [describe_selection()]'s list: its strings, each `"unknown"` where the
#'   record lacks it, `n_membership` and `rows_removed`, the rows that left
#'   since the draw.
#' @keywords internal
#' @noRd
selection_facts <- function(x) {

  if (is.null(x$selection)) NULL else describe_selection(x$selection)

}

#' The Selection section's lines
#'
#' @description
#' At print length three lines: the scope, groups, k and the rows the draw
#' started from; the rows drawn per property; the space and the twins
#' excluded. At summary length every fact of the record, the library drawn
#' from and the rows eligible under what restricted the draw among them,
#' with the rows removed since the draw when there are some.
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
      paste0(facts$scope, " scope (", facts$groups, "), ", facts$k, "; ",
             facts$target_rows, " target rows, ", facts$pool_rows, " pool rows"),
      paste0("drawn per property: ", facts$drawn),
      paste0("space: ", facts$space, ", ", facts$metric, "; twins: ", facts$twins),
      removed
    ), width))

  }

  field_lines("Selection", c(
    paste0(facts$scope, " scope (", facts$groups, "); properties: ", facts$properties, "; ", facts$k),
    paste0("targets: ", facts$target_rows, " rows (source: ", facts$target_source, ")"),
    paste0("pool: ", facts$pool_rows, " rows, ", facts$n_membership, " membership rows"),
    paste0("library: ", facts$library, "; eligible: ", facts$eligible),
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

  ## A slot below config set by hand to a value that is not a list reads as
  ## absent, so these facts never stop print() or summary()
  expansion <- if (is.list(cfg$expansion)) cfg$expansion
  tuning    <- if (is.list(cfg$tuning)) cfg$tuning

  axis_values <- function(column) {
    if (configured && is.data.frame(configs) && column %in% names(configs)) unique(as.character(configs[[column]]))
  }

  outcome <- if (configured) {
    expansion$outcome %||% data_facts(x)$outcome
  }

  list(
    n_configs         = if (configured) n_configs else 0L,
    outcome           = outcome,
    outcome_range     = if (configured) cfg$outcome_range,
    models            = axis_values("model"),
    transformations   = axis_values("transformation"),
    preprocessing     = axis_values("preprocessing"),
    feature_selection = axis_values("feature_selection"),
    tuning            = list(grid_size     = tuning$grid_size,
                             bayesian_iter = tuning$bayesian_iter,
                             cv_folds      = tuning$cv_folds)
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
#' errors from `passed` alone. An outlier check that could not run
#' (`validate()` records "not run: <why>" as the check's value, P005 for
#' spectral outliers and P006 for the response's) has no count, and its
#' reason is kept, so it never reads as one that found nothing.
#'
#' @param x A horizons object.
#' @return `NULL` when `validate()` has not run; otherwise a list: `passed`,
#'   `n_errors` and `n_warnings` (`NA` when the record cannot say),
#'   `failed` (each failed check's description and severity), `checks` (the
#'   table, or `NULL`), `n_spectral`, `n_response` and `n_removed` (the
#'   outlier ids flagged and removed; `n_spectral` and `n_response` `NA`
#'   when that check did not run), `spectral_not_run` and
#'   `response_not_run` (why that check did not run, or `NULL` when it ran)
#'   and `response_trim` (the request for `evaluate()`, or `NULL`).
#' @keywords internal
#' @noRd
checks_facts <- function(x) {

  v <- x$validation

  if (!is.list(v) || is.null(v$passed)) return(NULL)

  checks <- v$checks
  table  <- is.data.frame(checks) && all(c("status", "severity", "description") %in% names(checks))
  failed <- if (table) checks[checks$status == "fail", , drop = FALSE]

  count <- function(severity) if (table) sum(failed$severity == severity) else NA_integer_

  ## The outlier record, read as absent when set by hand to something that
  ## is not a list
  out <- if (is.list(v$outliers)) v$outliers

  ## Why an outlier check did not run, from its row of the checks table
  not_run <- function(id) {
    if (!table || !all(c("check_id", "value") %in% names(checks))) return(NULL)
    value <- as.character(checks$value[checks$check_id %in% id])
    if (length(value) == 1 && isTRUE(startsWith(value, "not run"))) sub("^not run:? *", "", value)
  }

  spectral_not_run <- not_run("P005")
  response_not_run <- not_run("P006")

  list(
    passed           = isTRUE(v$passed),
    n_errors         = if (table) count("ERROR") else if (isTRUE(v$passed)) 0L else NA_integer_,
    n_warnings       = count("WARNING"),
    failed           = if (table) paste0(failed$description, " (", tolower(failed$severity), ")") else character(0),
    checks           = if (table) checks,
    n_spectral       = if (is.null(spectral_not_run)) length(out$spectral_ids) else NA_integer_,
    n_response       = if (is.null(response_not_run)) length(out$response_ids) else NA_integer_,
    n_removed        = length(out$removed_ids),
    spectral_not_run = spectral_not_run,
    response_not_run = response_not_run,
    response_trim    = out$response_trim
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

  ## A check that did not run says so in place of its count
  flagged <- function(n, why, kind) {
    if (is.null(why)) paste(n, kind) else paste0(kind, " not run", if (nzchar(why)) paste0(" (", why, ")"))
  }

  field_lines("Checks", c(
    line,
    if (length(facts$failed)) paste0("failed: ", paste(facts$failed, collapse = ", ")),
    paste0("outliers flagged: ", flagged(facts$n_spectral, facts$spectral_not_run, "spectral"), ", ",
           flagged(facts$n_response, facts$response_not_run, "response"), "; ", facts$n_removed, " removed"),
    if (is.list(trim)) {
      paste0("response trim requested: ", or_unknown(trim$threshold),
             " x IQR, on evaluate()'s training rows")
    }
  ), width)

}

## ---------------------------------------------------------------------------
## Validation: how the readings below were measured
## ---------------------------------------------------------------------------

#' How the split was drawn, as the object records it
#'
#' @description
#' The one reader of the validation scheme. The object records the split's
#' sizes and not whether its draw held its strata, so the scheme is the
#' random split `evaluate()` draws.
#'
#' @param x A horizons object with an evaluation.
#' @return Character(1).
#' @keywords internal
#' @noRd
validation_scheme <- function(x) {

  "random split"

}

#' The Validation section's facts: the test split and the folds
#'
#' @description
#' The test and training counts are the evaluation's, the training count
#' after any response trim. The folds are the scoring record's, or the
#' configured ones after `fit()`'s cold start, which scored nothing. On a
#' fitted object the CV ran on the members' rows (`models$cv_predictions`),
#' fewer than the training part when a calibration set was held out.
#'
#' @param x A horizons object.
#' @return `NULL` without an evaluation split; otherwise a list: `scheme`,
#'   `n_test`, `n_train` (the rows `evaluate()`'s CV ran on), `cv_folds`,
#'   `cv_rows` (the rows the latest CV ran on, the members' on a fitted
#'   object), `n_trimmed` (training rows trimmed as response outliers),
#'   `response_bound` (the bound the latest test and training readings were
#'   scored under, `NULL` when none was applied) and `seed` (the root the
#'   object records last, [recorded_seed()]).
#' @keywords internal
#' @noRd
validation_facts <- function(x) {

  ev <- x$evaluation

  if (!is.list(ev) || is.null(ev$split)) return(NULL)

  models  <- if (is.list(x$models) && !is.null(x$models$workflows)) x$models
  scoring <- if (is.list(ev$scoring) && is.list(ev$scoring$settings)) ev$scoring$settings
  tuning  <- if (is.list(x$config) && is.list(x$config$tuning)) x$config$tuning

  cv_rows <- if (is.data.frame(models$cv_predictions) && "sample_id" %in% names(models$cv_predictions) &&
                 nrow(models$cv_predictions) > 0) {
    length(unique(models$cv_predictions$sample_id))
  } else {
    ev$n_train
  }

  ## The readings below were scored on the latest of the two slots, under
  ## the bound its own setting applied (served_response_bound(), the one
  ## reader of the setting); the root is the one the object records last.
  ## Slots set by hand to something that is not a list read as absent.
  slots <- stats::setNames(lapply(c("ensemble", "models", "evaluation", "selection"), function(name) {
    if (is.list(x[[name]])) x[[name]]
  }), c("ensemble", "models", "evaluation", "selection"))

  list(
    scheme         = validation_scheme(x),
    n_test         = one_number(ev$n_test),
    n_train        = one_number(ev$n_train),
    cv_folds       = one_number(scoring$cv_folds %||% tuning$cv_folds),
    cv_rows        = one_number(cv_rows),
    n_trimmed      = if (is.list(ev$response_trim)) length(ev$response_trim$trimmed_ids) else 0L,
    response_bound = served_response_bound(x, models %||% ev),
    seed           = recorded_seed(slots)
  )

}

#' The Validation section's lines
#'
#' @description
#' At both lengths, how the readings were measured: the test set and its
#' scheme, then the folds and the rows the cross-validation ran on, those
#' of the latest stage's table. At summary length on a fitted object, which
#' shows the search's table above the members', when the members' CV ran on
#' fewer rows (a calibration set held out), both counts, each named by the
#' table it describes; then the training rows trimmed as response outliers,
#' the response bound and the seed.
#'
#' @inheritParams data_lines
#' @param facts [validation_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
validation_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  folds <- paste0("CV of ", count_of(facts$cv_folds, "fold"), " on ")

  ## Both tables show at summary length on a fitted object that was
  ## searched; each count beside the table it describes
  both <- detail == "summary" && !is.null(all$members) && isTRUE(all$evaluation$screened) &&
    !is.na(facts$n_train) && !isTRUE(facts$cv_rows == facts$n_train)

  measured <- c(
    paste0("test set of ", count_of(facts$n_test, "sample"), " (", facts$scheme, ");"),
    if (both) {
      paste0(folds, facts$n_train, " for the search, ", facts$cv_rows, " for the members")
    } else {
      paste0(folds, facts$cv_rows)
    }
  )

  if (detail == "print") return(field_lines("Validation", measured, width))

  bound <- facts$response_bound

  field_lines("Validation", c(
    measured,
    if (isTRUE(facts$n_trimmed > 0)) paste0(count_of(facts$n_trimmed, "training row"), " trimmed as response outliers"),
    paste0("response bound: ", if (is.numeric(bound) && length(bound) == 1) round(bound, 2) else "not applied",
           "; seed: ", or_unknown(facts$seed))
  ), width)

}

## ---------------------------------------------------------------------------
## Search: evaluate()'s results
## ---------------------------------------------------------------------------

#' The Search section's facts: evaluate()'s results, as the accessors read them
#'
#' @param x A horizons object.
#' @return `NULL` without evaluation results; otherwise a list: `screened`
#'   (`FALSE` after `fit()`'s cold start, which evaluated nothing),
#'   `n_configs`, `counts` (configurations that succeeded, had their search
#'   skipped and failed), `metric` (the rank metric), `best_config`, and the
#'   tables `metrics`, `notes` and `best` (as
#'   [collect_metrics()][evaluation_accessors],
#'   [collect_notes()][evaluation_accessors] and
#'   [show_best()][evaluation_accessors] return them with `from =
#'   "evaluate"` and every row), `search` (the search's record) and
#'   `runtime_secs`.
#' @keywords internal
#' @noRd
evaluation_facts <- function(x) {

  ev <- x$evaluation

  if (!is.list(ev) || !is.data.frame(ev$results)) return(NULL)

  status <- as.character(ev$results$status)
  parts  <- accessor_parts(ev, grid_of(x))

  c(list(
    screened     = !isFALSE(ev$screened),
    n_configs    = nrow(ev$results),
    counts       = c(succeeded      = sum(status %in% "success"),
                     search_skipped = sum(status %in% "search_skipped"),
                     failed         = sum(status %in% "failed")),
    metric       = ev[["metric"]],
    best_config  = ev$best_config
  ), parts, list(
    search       = if (is.data.frame(ev$search)) ev$search,
    runtime_secs = ev$runtime_secs
  ))

}

#' The Search section's lines
#'
#' @description
#' At print length, on an evaluated object not yet fitted: the
#' configurations that succeeded and failed and the rank metric, then the
#' heading "Configurations, ranked by CV <metric>" and the top
#' configurations by it (five unless `n` says), with the cross-validated
#' value and its standard error, the test value and the test RPD, and how
#' many more were ranked. A shown configuration whose test predictions the
#' response bound changed gets a line. At summary length, on any object
#' evaluate() ran on: that line, how the Bayesian searches ended, the
#' distinct errors and warnings and the runtime, then every configuration
#' ranked, with the bound's lines for test and training predictions.
#' Nothing after `fit()`'s cold start, which searched nothing.
#'
#' @inheritParams data_lines
#' @param facts [evaluation_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
evaluation_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts) || !facts$screened) return(character(0))

  ## At print length the results shown are the object's latest stage's
  if (detail == "print" && !is.null(all$members)) return(character(0))

  counts <- facts$counts
  metric <- facts$metric
  label  <- if (is.character(metric) && length(metric) == 1 && metric %in% names(METRICS)) metric_label(metric)

  line <- paste0(counts[["succeeded"]], " succeeded, ",
                 if (counts[["search_skipped"]] > 0) paste0(counts[["search_skipped"]], " search skipped, "),
                 counts[["failed"]], " failed",
                 if (!is.null(label)) paste0("; ranked by CV ", label))

  more <- if (detail == "summary") {
    c(if (is.data.frame(facts$search) && "bayes_stop" %in% names(facts$search)) {
        paste0("Bayesian search: ", search_ends(facts$search$bayes_stop))
      },
      if (is.data.frame(facts$search) && "below_prune_threshold" %in% names(facts$search) &&
          any(facts$search$below_prune_threshold %in% TRUE)) {
        paste0("below the prune threshold: ", sum(facts$search$below_prune_threshold %in% TRUE))
      },
      if (!is.null(facts$notes)) distinct_notes(facts$notes, "configuration"),
      if (!is.null(fmt_runtime(facts$runtime_secs))) paste0("runtime: ", fmt_runtime(facts$runtime_secs)))
  }

  head <- field_lines("Search", c(line, more), width, hang = 2L)

  if (is.null(facts$best)) return(head)

  ranked <- facts$best$config_id

  if (length(ranked) == 0) {

    return(c(head, note_lines(paste0("No configuration has a CV ", label, "; collect_notes(x)"), width)))

  }

  cap   <- if (detail == "summary") Inf else n %||% 5
  shown <- utils::head(ranked, cap)
  refs  <- stats::setNames(paste("Configuration", seq_along(shown)), shown)
  from  <- if (is.null(all$members)) "" else ", from = \"evaluate\""

  c(head, "",
    paste0("Configurations, ranked by CV ", label),
    results_table_lines(facts$metrics, shown, seq_along(shown), rep(FALSE, length(shown)), metric, "rpd",
                        paste0("collect_metrics(x", from, ")"), width),
    if (length(ranked) > length(shown)) {
      note_lines(paste0(length(ranked) - length(shown), " more: show_best(x, n = Inf)"), width)
    },
    bound_lines(facts$metrics, refs, if (detail == "summary") c("test", "train") else "test", width),
    "")

}

## ---------------------------------------------------------------------------
## Members: fit()'s results
## ---------------------------------------------------------------------------

#' The measured coverage of one bundle's intervals
#'
#' @description
#' The figures an interval bundle (a member's or the ensemble's) carries,
#' not the bundle: the level, the share of the test values inside their
#' intervals, the intervals' mean width and the test values scored. A bundle
#' without them (built by hand) gives `NA`.
#'
#' @param bundle One bundle.
#' @return A tibble of one row: `level_default`, `test_coverage`,
#'   `test_mean_width` and `n_test`.
#' @keywords internal
#' @noRd
bundle_figures <- function(bundle) {

  figure <- function(name) {
    value <- if (is.list(bundle)) bundle[[name]]
    if (is.numeric(value) && length(value) == 1) as.double(value) else NA_real_
  }

  tibble::tibble(level_default   = figure("level_default"),
                 test_coverage   = figure("test_coverage"),
                 test_mean_width = figure("test_mean_width"),
                 n_test          = as.integer(figure("n_test")))

}

#' The measured coverage of each member's intervals
#'
#' @param uq `models$uq`: bundles named by configuration.
#' @return `NULL` without bundles; otherwise a tibble: `config_id`, then
#'   [bundle_figures()]'s columns, one row per bundle.
#' @keywords internal
#' @noRd
interval_figures <- function(uq) {

  if (!is.list(uq) || !length(uq) || is.null(names(uq))) return(NULL)

  tibble::tibble(config_id = names(uq), dplyr::bind_rows(lapply(unname(uq), bundle_figures)))

}

#' The Members section's facts: fit()'s results, as the accessors read them
#'
#' @param x A horizons object.
#' @return `NULL` without fitted members; otherwise a list: `n_members`,
#'   `metric` (the metric the members are ranked by), `default` (the member
#'   `predict()` uses, `NULL` when the record names none of the fitted
#'   ones), the tables `metrics`, `notes` and `best` (as
#'   [collect_metrics()][evaluation_accessors],
#'   [collect_notes()][evaluation_accessors] and
#'   [show_best()][evaluation_accessors] return them, every row),
#'   `results` (each member's status and its CV-above-test check),
#'   `cv_above_test` ([cv_above_test_readings()]), `search` (the re-tune's
#'   record), `intervals` ([interval_figures()]), `domain` (the members with
#'   an applicability domain) and `runtime_secs`.
#' @keywords internal
#' @noRd
members_facts <- function(x) {

  m <- x$models

  if (!is.list(m) || (is.null(m$workflows) && !is.data.frame(m$results))) return(NULL)

  results <- if (is.data.frame(m$results) && all(c("config_id", "status") %in% names(m$results))) m$results
  default <- m$best_config
  parts   <- accessor_parts(m, grid_of(x))

  c(list(
    n_members = if (is.null(results)) length(m$workflows) else nrow(results),
    metric    = m[["metric"]],
    default   = if (is.character(default) && length(default) == 1 && isTRUE(default %in% names(m$workflows))) default
  ), parts, list(
    results       = results,
    cv_above_test = cv_above_test_readings(x, results, parts$metrics),
    search        = if (is.data.frame(m$search)) m$search,
    intervals     = interval_figures(m$uq),
    domain        = if (is.list(m$ad)) names(m$ad) else character(0),
    runtime_secs  = m$runtime_secs
  ))

}

#' The readings the CV-above-test check compared, for each member it flagged
#'
#' @description
#' The check compares a member's cross-validated RPD with its test RPD.
#' After a response trim the folds ran on rows inside the training fences
#' while the test rows are untrimmed, so the check takes the test RPD over
#' the test rows inside the fences (`check_cv_above_test()`), which the
#' test RPD of the results tables, over every test row, can differ from.
#' This reads that test RPD again from what the object stores: the member's
#' test predictions and the fences of the evaluation's trim, by the same
#' [rpd_vec()]. Without a trim it is the tables' test RPD.
#'
#' @param x A horizons object.
#' @param results The members' `results` table, or `NULL`.
#' @param metrics The members' long `metrics` table, or `NULL`.
#' @return `NULL` when no member was flagged or the tables cannot be read;
#'   otherwise a tibble, one row per flagged member: `config_id`, `test_rpd`
#'   and `cv_rpd`.
#' @keywords internal
#' @noRd
cv_above_test_readings <- function(x, results, metrics) {

  if (is.null(results) || is.null(metrics) || !"cv_above_test" %in% names(results)) return(NULL)

  flagged <- results$config_id[results$cv_above_test %in% TRUE]

  if (length(flagged) == 0) return(NULL)

  test_rpd <- reading_of(metrics, flagged, "test", "rpd")

  ## The trim's fences, as fit() rebuilt them from the evaluation for the
  ## check: only when rows were trimmed
  trim  <- if (is.list(x$evaluation) && is.list(x$evaluation$response_trim)) x$evaluation$response_trim
  lower <- one_number(trim$lower)
  upper <- one_number(trim$upper)
  preds <- x$models$test_predictions

  fenced <- length(trim$trimmed_ids) > 0 && !is.na(lower) && !is.na(upper) &&
    is.data.frame(preds) && all(c("config_id", "truth", ".pred") %in% names(preds))

  if (fenced) {

    test_rpd <- vapply(flagged, function(id) {
      inside <- preds$config_id %in% id & !is.na(preds$truth) & !is.na(preds$.pred) &
        preds$truth >= lower & preds$truth <= upper
      if (sum(inside) < 2) NA_real_ else rpd_vec(preds$truth[inside], preds$.pred[inside])
    }, numeric(1), USE.NAMES = FALSE)

  }

  tibble::tibble(config_id = flagged, test_rpd = as.double(test_rpd),
                 cv_rpd = as.double(reading_of(metrics, flagged, "cv", "rpd")))

}

#' The members in the order the table shows them, and how each is named
#'
#' @description
#' The ranked members first, numbered as [show_best()][evaluation_accessors]
#' and `predict(config = )` number them; then any member without a
#' cross-validated value of the metric, by its id; then the failed ones.
#'
#' @param facts [members_facts()]'s list.
#' @return A list: `ids`, `ranks` (`NA` for a member without one), `failed`
#'   (logical) and `refs` (named by id: "member 1", or the id).
#' @keywords internal
#' @noRd
member_rows <- function(facts) {

  ranked  <- facts$best$config_id
  status  <- facts$results$status
  ids     <- facts$results$config_id
  rest    <- setdiff(ids[status %in% "success"], ranked)
  failed  <- setdiff(ids[status %in% "failed"], ranked)
  all_ids <- c(ranked, rest, failed)

  list(ids    = all_ids,
       ranks  = c(seq_along(ranked), rep(NA_integer_, length(rest) + length(failed))),
       failed = all_ids %in% failed,
       refs   = stats::setNames(c(paste("member", seq_along(ranked)), rest, failed), all_ids))

}

#' Members named together: "member 2", "members 2 and 3"
#'
#' @param refs Character: [member_rows()]'s names for them.
#' @return Character(1).
#' @keywords internal
#' @noRd
members_named <- function(refs) {

  numbered <- startsWith(refs, "member ")
  numbers  <- sub("^member ", "", refs[numbered])

  and_list(c(if (length(numbers)) paste(if (length(numbers) == 1) "member" else "members", and_list(numbers)),
             refs[!numbered]))

}

#' The Intervals lines: the measured coverage of the members' intervals
#'
#' @description
#' At print length the coverage of one member's intervals, the member
#' `predict()` uses or, when it has none, the first in the table that does,
#' then the members without intervals. At summary length every member's,
#' and "no member has intervals" when none has.
#'
#' @param facts [members_facts()]'s list.
#' @param rows [member_rows()]'s list.
#' @inheritParams data_lines
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
interval_lines <- function(facts, rows, detail, width) {

  figures <- facts$intervals
  kept    <- rows$ids[!rows$failed]

  if (!is.null(figures)) figures <- figures[figures$config_id %in% kept, , drop = FALSE]

  if (is.null(figures) || nrow(figures) == 0) {

    return(if (detail == "summary") field_lines("Intervals", "no member has intervals", width) else character(0))

  }

  figures <- figures[order(match(figures$config_id, rows$ids)), , drop = FALSE]

  if (detail == "print") {

    at      <- match(facts$default %||% NA_character_, figures$config_id)
    figures <- figures[if (is.na(at)) 1L else at, , drop = FALSE]

  }

  measured <- vapply(seq_len(nrow(figures)), function(i) {
    paste0(rows$refs[[figures$config_id[i]]], ": ", format_test_coverage(as.list(figures[i, ])))
  }, character(1))

  without <- setdiff(kept, facts$intervals$config_id)

  field_lines("Intervals", c(
    measured,
    if (length(without)) {
      paste(members_named(unname(rows$refs[without])), if (length(without) == 1) "has" else "have", "no intervals")
    }
  ), width, hang = 2L)

}

#' The lines for the members the CV-above-test check flagged
#'
#' @description
#' At print length one line naming each flagged member with its test RPD
#' and its CV RPD, the readings the check compared
#' ([cv_above_test_readings()]: after a response trim, the test RPD over
#' the test rows inside the training fences); at summary length one line
#' per member with the check's reason.
#'
#' @param facts [members_facts()]'s list.
#' @param ids Character. The members shown.
#' @param refs [member_rows()]'s names.
#' @inheritParams data_lines
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
cv_above_test_lines <- function(facts, ids, refs, detail, width) {

  results <- facts$results

  if (!"cv_above_test" %in% names(results)) return(character(0))

  flagged <- intersect(ids, results$config_id[results$cv_above_test %in% TRUE])

  if (length(flagged) == 0) return(character(0))

  compared <- facts$cv_above_test
  at       <- match(flagged, compared$config_id)

  readings <- paste0(refs[flagged], " (test RPD ", fmt_num(compared$test_rpd[at], 2),
                     ", CV RPD ", fmt_num(compared$cv_rpd[at], 2), ")")

  if (detail == "print") return(note_lines(paste0("CV above test: ", paste(readings, collapse = "; ")), width))

  reason <- if ("cv_above_test_reason" %in% names(results)) {
    results$cv_above_test_reason[match(flagged, results$config_id)]
  } else {
    rep(NA_character_, length(flagged))
  }

  note_lines(ifelse(is.na(reason), paste0("CV above test: ", readings),
                    paste0("CV above test: ", refs[flagged], ", ", reason)), width)

}

#' One set's readings of every metric, one row per member
#'
#' @param metrics A long `metrics` table.
#' @param ids,ranks The members and their ranks.
#' @param set Character(1). One of `METRIC_SETS`.
#' @param width Numeric(1).
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
set_table_lines <- function(metrics, ids, ranks, set, width) {

  corner <- c(cv = "CV", test = "Test", train = "Training")[[set]]

  columns <- c(list(c(corner, ranked_names(ids, ranks))), lapply(names(METRICS), function(m) {
    c(metric_label(m), fmt_num(reading_of(metrics, ids, set, m), METRIC_DIGITS[[m]]))
  }))

  pointed_table_lines(columns, width, 1L, "collect_metrics(x)")

}

#' The re-tune's line: whether the members kept evaluate()'s hyperparameters
#'
#' @param search The members' `search` table.
#' @param screened Logical(1). `FALSE` after `fit()`'s cold start.
#' @return Character(1), or `NULL` without the table.
#' @keywords internal
#' @noRd
retune_line <- function(search, screened) {

  if (!is.data.frame(search) || !all(c("warm_start", "start_grid_size", "bayes_stop", "retune_moved") %in% names(search))) {
    return(NULL)
  }

  ends <- paste0("; Bayesian search: ", search_ends(search$bayes_stop))

  if (!screened) return(paste0("re-tune: none, as fit() ran without a prior evaluate()", ends))

  if (all(search$warm_start %in% TRUE & is.na(search$start_grid_size))) {
    return("re-tune: off; each member keeps evaluate()'s hyperparameters")
  }

  paste0("re-tune: ", sum(search$retune_moved %in% TRUE), " of ", count_of(sum(!is.na(search$retune_moved)), "member"),
         " moved from evaluate()'s hyperparameters", ends)

}

#' The members table and the flags under it
#'
#' @description
#' The heading, then the members in [member_rows()]'s order: the ranked ones
#' (up to ten at print length unless `n` says, every one at summary length),
#' each with its cross-validated value of the metric and its standard error
#' and its test values of the metric and of `extra`, then every member
#' without a rank (no cross-validated value, or failed), then how many
#' ranked members more [show_best()][evaluation_accessors] lists. Under it,
#' where they apply: the shown members flagged CV above test, those whose
#' predictions the response bound changed, and the members that failed. The
#' Members section prints it, and on an ensembled object the Ensemble
#' section, with the weights.
#'
#' @param facts [members_facts()]'s list, its tables readable.
#' @param rows [member_rows()]'s list.
#' @param extra Character. The metrics besides the rank metric whose test
#'   values are shown.
#' @param weights `NULL`, or the ensemble's weights table: each member's
#'   weight, shown after the id ([weight_column()]).
#' @inheritParams data_lines
#' @return A list: `table`, the heading, the table and the count of ranked
#'   members not shown; `flags`, the lines under it.
#' @keywords internal
#' @noRd
member_table <- function(facts, rows, detail, n, width, extra, weights = NULL) {

  metric <- facts$metric
  cap    <- if (detail == "summary") Inf else n %||% 10
  ranked <- sum(!is.na(rows$ranks))

  ## The cap counts the ranked members, which show_best() lists; the
  ## members without a rank always follow them
  kept   <- min(ranked, cap)
  shown  <- c(seq_len(kept), which(is.na(rows$ranks)))
  ids    <- rows$ids[shown]
  sets   <- if (detail == "summary") c("test", "train") else "test"

  capital  <- stats::setNames(sub("^member ", "Member ", rows$refs[ids]), ids)
  n_failed <- sum(rows$failed)

  lead <- if (!is.null(weights)) list(weight_column(weights, ids))

  list(
    table = c(
      paste0("Members, ranked by CV ", metric_label(metric)),
      results_table_lines(facts$metrics, ids, rows$ranks[shown], rows$failed[shown], metric, extra,
                          "collect_metrics(x)", width, lead),
      if (ranked > kept) note_lines(paste0(ranked - kept, " more: show_best(x, n = Inf)"), width)
    ),
    flags = c(
      cv_above_test_lines(facts, ids, rows$refs, detail, width),
      bound_lines(facts$metrics, capital, sets, width),
      if (n_failed > 0) note_lines(paste0(count_of(n_failed, "member"), " failed; collect_notes(x, type = \"error\")"), width)
    )
  )

}

#' The Members section's lines
#'
#' @description
#' At print length: the members ranked by their own cross-validated value of
#' the metric (up to ten unless `n` says), each with that value and its
#' standard error, its test value, test R squared and test RPD, numbered as
#' `predict(config = )` takes them; then the member `predict()` uses, and
#' where they apply the members flagged CV above test, those whose test
#' predictions the response bound changed, the failed members, and the
#' measured coverage of the intervals. At summary length every member, the
#' readings of every metric on the cross-validated, test and training sets,
#' and the re-tune, the applicability domain, the distinct errors and
#' warnings and the runtime. On an ensembled object the members print at
#' print length in the Ensemble section, and no line names a member
#' `predict()` uses, since it predicts with the ensemble.
#'
#' @inheritParams data_lines
#' @param facts [members_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
members_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  ensembled <- !is.null(all$ensemble)

  if (detail == "print" && ensembled) return(character(0))

  rows <- member_rows(facts)
  at   <- match(facts$default %||% NA_character_, rows$ids)

  uses <- if (!is.na(at) && !ensembled) {
    note_lines(paste0("predict() uses ", rows$refs[[at]], "."), width)
  }

  if (is.null(facts$best)) return(c("", uses, ""))

  drawn <- member_table(facts, rows, detail, n, width, c("rsq_trad", "rpd"))

  block <- c("", drawn$table, uses, drawn$flags, interval_lines(facts, rows, detail, width), "")

  if (detail == "print") return(block)

  scored <- !rows$failed
  refs   <- rows$refs

  c(block,
    unlist(lapply(METRIC_SETS, function(set) set_table_lines(facts$metrics, rows$ids[scored], rows$ranks[scored], set, width))),
    "",
    field_lines("Members", c(
      retune_line(facts$search, !isFALSE(all$evaluation$screened)),
      paste0("applicability domain: ",
             if (length(intersect(facts$domain, rows$ids))) members_named(unname(refs[intersect(rows$ids, facts$domain)])) else "none"),
      if (!is.null(facts$notes)) distinct_notes(facts$notes, "member"),
      if (!is.null(fmt_runtime(facts$runtime_secs))) paste0("runtime: ", fmt_runtime(facts$runtime_secs))
    ), width, hang = 2L))

}

## ---------------------------------------------------------------------------
## Ensemble: ensemble()'s results
## ---------------------------------------------------------------------------

#' The Ensemble section's facts: ensemble()'s results, as the slot holds them
#'
#' @description
#' Its tables are the slot's own; a table without the columns its readings
#' are read from is left out, so a slot edited by hand never stops print()
#' or summary(). A column only one line reads (`n_bounded`, for the bound's
#' line) is not required of the table, so an ensemble saved before it
#' existed still shows its readings.
#'
#' @param x A horizons object.
#' @return `NULL` without an ensemble; otherwise a list: `method`,
#'   `n_members` (the members the weights hold, `NA` when unreadable),
#'   `metric` (the metric the improvement is measured on, the members'),
#'   `optimize` and `seed` (as `ensemble()` was called), the tables
#'   `weights`, `metrics` and `member_metrics` (`NULL` when unreadable),
#'   `improvement` (`NA` when there is none to measure), `intervals` (the
#'   measured coverage of the ensemble's own intervals,
#'   [bundle_figures()]'s tibble, `NULL` when it has none), `warnings` and
#'   `runtime_secs`.
#' @keywords internal
#' @noRd
ensemble_facts <- function(x) {

  e <- x$ensemble

  if (!is.list(e) || is.null(e$method)) return(NULL)

  table_with <- function(table, columns) if (is.data.frame(table) && all(columns %in% names(table))) table

  weights <- table_with(e$weights, c("member", "coef"))

  list(
    method         = or_unknown(e$method),
    n_members      = if (is.null(weights)) NA_integer_ else length(unique(weights$member)),
    metric         = if (is.list(x$models)) x$models[["metric"]],
    optimize       = e$optimize,
    seed           = e$seed,
    weights        = weights,
    metrics        = table_with(e$metrics, c(".metric", ".estimate")),
    member_metrics = table_with(e$member_metrics, c(".metric", ".estimate", "config_id")),
    improvement    = one_number(e$improvement),
    intervals      = if (is.list(e$uq)) bundle_figures(e$uq),
    warnings       = if (is.character(e$warnings)) e$warnings else character(0),
    runtime_secs   = e$runtime_secs
  )

}

#' The ensemble's test readings, and how they compare with its best member's
#'
#' @description
#' The test value of the metric, then of R squared and RPD (RMSE in place of
#' one the metric repeats); then the best member's test value of the metric,
#' on the same rows, and by how much the ensemble is better or worse: the
#' difference of the two values as printed, so the line adds up, with
#' "better" or "worse" from the sign of `ensemble()`'s improvement, and "the
#' same as the ensemble" when the two print equal. The comparison is left
#' out when there is no improvement to measure.
#'
#' @param facts [ensemble_facts()]'s list.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
ensemble_readings <- function(facts) {

  metric <- facts$metric
  ranked <- is.character(metric) && length(metric) == 1 && isTRUE(metric %in% names(METRICS))

  if (!ranked) metric <- names(METRICS)[1]

  reading <- function(m) {
    value <- facts$metrics$.estimate[facts$metrics$.metric %in% m]
    if (length(value) == 1) value else NA_real_
  }

  shown <- shown_metrics(metric, c("rsq_trad", "rpd"))
  test  <- paste0("test ", paste(vapply(shown, function(m) paste(metric_label(m), fmt_num(reading(m), METRIC_DIGITS[[m]])),
                                        character(1)), collapse = ", "))

  members <- facts$member_metrics
  values  <- members$.estimate[members$.metric %in% metric & !is.na(members$.estimate)]
  gain    <- facts$improvement

  if (!ranked || !length(values) || is.na(gain) || is.na(reading(metric))) return(test)

  ## The comparison is read off the two values as printed, so it adds up
  digits <- METRIC_DIGITS[[metric]]
  best   <- fmt_num(if (METRICS[[metric]] == "maximize") max(values) else min(values), digits)
  ens    <- fmt_num(reading(metric), digits)
  gap    <- abs(as.numeric(ens) - as.numeric(best))

  c(test,
    paste0("best member ", best, ", ",
           if (ens == best) "the same as the ensemble" else {
             paste0("so the ensemble is ", fmt_num(gap, digits), if (gain > 0) " better" else " worse")
           }))

}

#' The ensemble's and its members' test readings of every metric
#'
#' @description
#' One row for the ensemble and one for each member it holds, in the
#' members' ranking, each with its weight and its test value of every
#' metric, on the test rows every member could use. A column the width
#' drops is named under the table.
#'
#' @param facts [ensemble_facts()]'s list.
#' @param rows [member_rows()]'s list, or `NULL` when the members' tables
#'   cannot be read.
#' @param width Numeric(1).
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
ensemble_table_lines <- function(facts, rows, width) {

  held  <- unique(c(facts$weights$member, facts$member_metrics$config_id))
  ids   <- c(intersect(rows$ids, held), setdiff(held, rows$ids))
  ranks <- rows$ranks[match(ids, rows$ids)]

  weight <- weight_column(facts$weights, ids)

  columns <- c(
    list(c("Test", ranked_names(c("ensemble", ids), c(NA, ranks))),
         c(weight[1], "", weight[-1])),
    lapply(names(METRICS), function(m) {
      ensemble <- facts$metrics$.estimate[facts$metrics$.metric %in% m]
      at       <- facts$member_metrics$.metric %in% m
      members  <- facts$member_metrics$.estimate[at][match(ids, facts$member_metrics$config_id[at])]
      c(metric_label(m), fmt_num(c(if (length(ensemble) == 1) ensemble else NA_real_,
                                   if (length(members)) members else rep(NA_real_, length(ids))), METRIC_DIGITS[[m]]))
    })
  )

  pointed_table_lines(columns, width, 2L, "summary(x)$ensemble")

}

#' The Ensemble section's lines
#'
#' @description
#' Nothing when the slot holds no readable test readings, as the Members
#' section shows no table when it has none. Otherwise, at both lengths: the
#' ensemble's test readings and how they compare with its best member's
#' ([ensemble_readings()]), and the measured coverage of
#' its own intervals, the ones `predict()` serves for it ("none" when it has
#' none). At print length then the members table as the fitted object
#' prints it, in the members' own ranking, with each member's weight and
#' without its test R squared and RPD, and under it the ensemble's test
#' predictions the response bound changed and the members' flags. At summary
#' length the method and how it was set, the seed, the runtime and the
#' ensemble's own warnings, then the ensemble's and its members' test
#' readings of every metric with their weights.
#'
#' @inheritParams data_lines
#' @param facts [ensemble_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
ensemble_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  readable <- !is.null(facts$metrics) &&
    any(!is.na(facts$metrics$.estimate[facts$metrics$.metric %in% names(METRICS)]))

  if (!readable) return(character(0))

  members <- all$members
  rows    <- if (!is.null(members$best)) member_rows(members)

  ## Read only where the table has the column: an ensemble saved before it
  ## existed has readings and no count
  n_bound <- one_number(if ("n_bounded" %in% names(facts$metrics)) facts$metrics[["n_bounded"]][1])
  bound   <- if (isTRUE(n_bound > 0)) note_lines(bound_sentence("Ensemble", n_bound, "test"), width)

  intervals <- field_lines("Intervals", if (is.null(facts$intervals)) "none" else {
    format_test_coverage(as.list(facts$intervals))
  }, width, hang = 2L)

  if (detail == "print") {

    drawn <- if (!is.null(rows)) {
      member_table(members, rows, "print", n, width, character(0), facts$weights)
    }

    return(c("", field_lines("Ensemble", ensemble_readings(facts), width, hang = 2L), intervals, "",
             drawn$table, bound, drawn$flags, ""))

  }

  how <- if (isTRUE(facts$optimize) || isFALSE(facts$optimize)) {
    words <- ensemble_weighting(facts$method, facts$optimize)
    paste0("; ", tolower(words[1]), ": ", words[2])
  }

  c("",
    field_lines("Ensemble", c(
      ensemble_readings(facts),
      paste0("method: ", facts$method, how, "; seed: ", or_unknown(facts$seed)),
      if (!is.null(fmt_runtime(facts$runtime_secs))) paste0("runtime: ", fmt_runtime(facts$runtime_secs)),
      if (length(facts$warnings)) paste0("warning: ", facts$warnings)
    ), width, hang = 2L),
    intervals,
    "",
    ensemble_table_lines(facts, rows, width),
    bound,
    "")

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
#' @description
#' An ensembled object's method and members; a fitted object's members and
#' the configurations they were the top of ("from all 3 configurations"
#' when every one became a member), or that `fit()` ran without a prior
#' `evaluate()`; an evaluated object's configurations; otherwise the
#' samples, with the configurations once [configure()] has run.
#'
#' @param facts [summary_facts()]'s list.
#' @return Character(1), e.g. `"55 samples, 9 configurations"`.
#' @keywords internal
#' @noRd
header_description <- function(facts) {

  if (is_empty_facts(facts)) return("empty")

  if (!is.null(facts$ensemble)) {

    n_members <- facts$ensemble$n_members

    return(paste0(facts$ensemble$method, if (!is.na(n_members)) paste0(", ", count_of(n_members, "member"))))

  }

  if (!is.null(facts$members)) {

    n_members <- facts$members$n_members

    if (isFALSE(facts$evaluation$screened)) {
      return(paste0(count_of(n_members, "member"), "; fit() ran without a prior evaluate()"))
    }

    n_configs <- facts$evaluation$n_configs %||% facts$configuration$n_configs %||% NA

    from <- if (!isTRUE(n_members == n_configs)) {
      paste0("the top ", n_members, " of ", count_of(n_configs, "configuration"))
    } else if (n_configs == 1) {
      "from 1 configuration"
    } else {
      paste0("from all ", count_of(n_configs, "configuration"))
    }

    return(paste0(count_of(n_members, "member"), ", ", from, ", refit"))

  }

  if (!is.null(facts$evaluation)) return(count_of(facts$evaluation$n_configs, "configuration"))

  n_configs <- facts$configuration$n_configs %||% 0

  paste0(count_of(facts$data$n_samples %||% 0, "sample"),
         if (n_configs > 0) paste0(", ", count_of(n_configs, "configuration")))

}

#' The header: the class and its one-line description, on a rule
#'
#' @description
#' Built once for both lengths, with "summary" after the class at summary
#' length. When the description does not fit on the rule at the width, the
#' rule carries the class and the description follows on a line of its own,
#' wrapped there, rather than being cut. An empty object's header is
#' followed by the hint to load data.
#'
#' @param facts [summary_facts()]'s list.
#' @inheritParams data_lines
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
header_lines <- function(facts, detail, width) {

  title       <- paste0(facts$class, if (detail == "summary") " summary")
  description <- header_description(facts)
  text        <- paste0(title, ": ", description)

  ## The rule draws its label as "-- label -", so the label fits whole, with
  ## at least one rule character after it, within the rule's width less
  ## five; an infinite width draws the rule at the console's width
  ## (rule_line()), so the header is fitted to that
  rule_width <- if (is.finite(width)) width else cli::console_width()
  fits       <- cli::ansi_nchar(text, type = "width") + 5 <= rule_width

  c(if (fits) rule_line(text, width) else c(rule_line(title, width), note_lines(description, width)),
    if (is_empty_facts(facts)) "Use spectra() to load data.")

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
#' @section What each object shows:
#' Every object shows its header, its Data line and its Log line. Beyond
#' those:
#'
#' - **A data object**, from [spectra()] onward: Selection when it was drawn
#'   by [select_training()]; Configured once [configure()] has run; Checks
#'   once [validate()] has run.
#' - **An evaluated object** (`horizons_eval`, from [evaluate()]): Checks
#'   when [validate()] ran, Validation, and Search with the top
#'   configurations.
#' - **A fitted object** (`horizons_fit`, from [fit()]): Checks when
#'   [validate()] ran, Validation, and Members with the members table and
#'   its flags, and Intervals when a member has prediction intervals. The
#'   search that chose the members is in [summary()][summary.horizons_data()].
#' - **An ensembled object** (`horizons_ensemble`, from [ensemble()]): Checks
#'   when [validate()] ran, Validation, and Ensemble with the ensemble's
#'   readings, its own Intervals line and the members table with their
#'   weights.
#'
#' Each results section prints for the object's latest stage only: the
#' search's table on an evaluated object, the members' on a fitted one, the
#' ensemble's on an ensembled one.
#'
#' @section The lines:
#' Each line starts with its label, in a column 12 characters wide; a value
#' of several lines continues under the first, and a line wider than the
#' console wraps there. In the order they print:
#'
#' - **Header**: the class and what the object holds, on a rule:
#'   "horizons_data: empty", followed by "Use spectra() to load data.", for
#'   an object holding nothing; "horizons_data: 55 samples", with ", 9
#'   configurations" once [configure()] has run; "horizons_eval: 9
#'   configurations"; "horizons_fit: 3 members, the top 3 of 9
#'   configurations, refit", or "horizons_fit: 3 members, from all 3
#'   configurations, refit" ("1 member, from 1 configuration") when every
#'   configuration became a member, or "horizons_fit: 1 member; fit() ran
#'   without a prior evaluate()" after [fit()]'s cold start;
#'   "horizons_ensemble: weighted, 3 members", with the ensemble's method
#'   (`weighted`, `penalized` or `xgb`). When the console is too narrow for
#'   the whole header on the rule, the rule carries the class and what the
#'   object holds follows on the line below.
#' - **Data**: "55 samples, 357 predictors (7480–615 cm⁻¹, 12 masked),
#'   Bulk_C": the samples; the predictors, with the axis's range in whole
#'   wavenumbers and the masked columns when there are some; and the
#'   outcome, or "responses: " and the response variables when no outcome is
#'   set.
#' - **Selection**: on a training set drawn by [select_training()], three
#'   lines: "global scope (1 group), k = 50; 120 target rows, 4000 pool
#'   rows", the scope, its groups, `k` ("k per property: clay 3, oc 5" when
#'   each property has its own) and the rows of the targets and the pool;
#'   "drawn per property: oc 50/4000", the rows drawn for each
#'   property of those available; "space: PCA 12 components, euclidean;
#'   twins: 3 flagged, 2 removed", the similarity space, its metric and the
#'   twins excluded. A fourth, "rows removed since the draw: 2", when rows
#'   have left the object since. A fact the record lacks reads "unknown".
#' - **Configured**: once [configure()] has run and until [evaluate()] has,
#'   "9 configurations: rf, cubist, plsr; 3 transformations, 1
#'   preprocessing, 1 feature selection": the configurations, their models
#'   and how many values each other axis of the grid takes.
#' - **Checks**: once [validate()] has run, "validate(): 0 errors, 1
#'   warning", its failed checks counted by severity, with "; evaluate()
#'   would refuse" when one is an error (an ERROR-level check is one
#'   [evaluate()] and [fit()] refuse). A record without its table of checks
#'   (one set by hand) gives "0 errors" when it passed and "1 or more errors"
#'   when it did not, and no count of warnings.
#' - **Validation**: once [evaluate()] has run, how the readings below it
#'   were measured: "test set of 12 samples (random split);" then "CV of 5
#'   folds on 43", the cross-validation's folds and the training rows it ran
#'   on. The split is the random split [evaluate()] draws; the object does
#'   not record whether the draw held its strata.
#' - **Search**: on an evaluated object not yet fitted, "9 succeeded, 0
#'   failed; ranked by CV RMSE", with ", 2 search skipped" after the
#'   succeeded ones when some had their Bayesian search skipped. A
#'   configuration succeeded when it ran and was scored, which says nothing
#'   about how good its model is. Then the top configurations by the rank
#'   metric under the heading "Configurations, ranked by CV RMSE", numbered
#'   from 1, five unless `n` says, each with its
#'   cross-validated value and standard error ("2.131 ± 0.175"), its test
#'   value and its test RPD (its test RMSE when ranked by RPD), and "4 more:
#'   show_best(x, n = Inf)" when more were ranked. When no configuration has
#'   a cross-validated value of the rank metric, "No configuration has a CV
#'   RMSE; collect_notes(x)" stands for the table.
#' - **Members**: on a fitted object, "Members, ranked by CV RMSE", then the
#'   members ranked by their own cross-validated value of the metric, up to
#'   ten unless `n` says, each with that value and its standard error, its
#'   test value, its test R² and its test RPD, numbered as
#'   [show_best()][evaluation_accessors] lists them and as
#'   `predict(config = )` takes them. Every member without a rank follows,
#'   whatever `n` says: one without a cross-validated value has no number
#'   and shows its id, and a failed one's row reads "failed". "1 more:
#'   show_best(x, n = Inf)" when ranked members were left out, counting only
#'   those, which [show_best()][evaluation_accessors] lists. Then
#'   "predict() uses member 1.", the member
#'   [predict()][predict.horizons_fit] uses by default, named by its id when
#'   it has no number.
#' - **Intervals**: on a fitted object whose members have prediction
#'   intervals, their measured coverage on the test set for the member
#'   `predict()` uses, or the first in the table with intervals when it has
#'   none: "member 1: 11 of 12 test values (92%) fell inside their 90%
#'   intervals; mean width 9.29", or "member 1: 90% intervals, not measured
#'   on the test values" when the coverage could not be measured; then
#'   "members 2 and 3 have no intervals" for those without.
#' - **Ensemble**: on an ensembled object, "test RMSE 2.136, R² 0.152, RPD
#'   1.13", the ensemble's test value of the metric, then of R² and RPD (of
#'   RMSE in place of the one the metric repeats); then "best member 2.121,
#'   so the ensemble is 0.015 worse" ("better" when it beats its best
#'   member, "best member 2.136, the same as the ensemble" when the two
#'   print the same), comparing it with the best test value of its members
#'   on the same rows: the difference is that of the two values as printed,
#'   and "better" or "worse" is the sign of [ensemble()]'s improvement; that
#'   line is left out when there is nothing to compare. The section shows
#'   nothing when the ensemble's test readings cannot be read (a slot edited
#'   by hand). Then **Intervals**:
#'   the measured coverage of the ensemble's own intervals, the ones
#'   [predict()][predict.horizons_ensemble] serves for it, "11 of 12 test
#'   values (92%) fell inside their 90% intervals; mean width 9.29", "90%
#'   intervals, not measured on the test values", or "none". Then the
#'   members table as a fitted object prints it, with each member's weight
#'   ("Weight": its weight for `weighted`, its coefficient for `penalized`,
#'   its importance for `xgb`; blank for a member the ensemble does not
#'   hold) and without the test R² and RPD.
#' - **Log**: "3 warnings, 5 notes; summary() for the full record", the
#'   warnings and notes on the object's log, counted, when it has any; their
#'   text is in [summary()][summary.horizons_data()].
#'
#' @section Flags:
#' Under a results table, each where it fires:
#'
#' - "CV above test: member 2 (test RPD 1.13, CV RPD 1.41)": the members
#'   whose cross-validated RPD lies above the whole 95% bootstrap interval of
#'   their test RPD, with the two RPDs the check compared. After a response
#'   trim that test RPD is over the test rows inside the training fences, as
#'   the check takes it, and can differ from the table's, over every test
#'   row.
#' - "Member 1: 2 test predictions fell outside the response bound and were
#'   bound to prevent runaway metrics.": a member, a configuration
#'   ("Configuration 2: ...") or the ensemble ("Ensemble: ...") whose test
#'   predictions the response bound changed, with how many.
#' - "1 member failed; collect_notes(x, type = "error")": the members that
#'   failed.
#' - "Not shown: Test R², Test RPD; collect_metrics(x)": the columns a table
#'   too wide for the console dropped, from the right; the row's id, its
#'   weight and its cross-validated value are never dropped.
#'
#' @section Width and plain text:
#' Nothing that changes from run to run (a size in memory, a runtime, a
#' time) is printed; [summary()][summary.horizons_data()] has them. Lines are
#' drawn with cli, so they follow the console's width, and where the console
#' cannot show Unicode the symbols fall back to plain text: "7480 to 615"
#' for the range's dash, "cm-1", "R2" and "+/-".
#'
#' @param x A horizons object: `horizons_data`, or an object evaluated,
#'   fitted or ensembled from one.
#' @param n The number of ranked rows to show of the tables an evaluated,
#'   fitted or ensembled object prints, at most: a whole number of at least
#'   1, or `Inf` for every row. `NULL`, the default, shows the five best
#'   configurations of an evaluation and up to ten ranked members of a fit;
#'   members without a rank always show.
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

  ## Checked here as well as in format(), so a refusal names print()
  check_print_args(n, width)

  cat(format(x, n = n, width = width, ...), sep = "\n")

  invisible(x)

}

#' @rdname print.horizons_data
#' @export
format.horizons_data <- function(x, n = NULL, width = NULL, ...) {

  width <- check_print_args(n, width)

  format_facts(summary_facts(x), "print", n, width)

}

#' Summarize a horizons object
#'
#' @description
#' `summary()` gathers every section `print()` shows, at full length, into an
#' object of class `horizons_summary`; printing it shows each section in
#' full. It reads the object as it stands and never refuses one.
#'
#' @section The summary object:
#' A `horizons_summary` is a list with one part per section, named as the
#' section, `NULL` where the object has no such slot. Its tables are the ones
#' the accessors return, so `summary(x)$members$metrics` is
#' `collect_metrics(x)`. It holds no model, split or interval bundle, so it is
#' small and safe to save.
#'
#' - `class`: the object's class, the most derived of `horizons_data`,
#'   `horizons_eval`, `horizons_fit` and `horizons_ensemble`.
#' - `data`: `n_samples`, `n_predictors`, `n_masked`, `range` (the axis's
#'   highest and lowest wavenumber, `NULL` without an axis), `step` (its
#'   median spacing in cm-1, `NA` when unknown), `outcome`, `responses`,
#'   `first_ids` (the first three sample ids) and `memory` (the analysis
#'   table's size, an `object_size`).
#' - `selection`: the record of a [select_training()] draw, as text:
#'   `scope`, `groups`, `properties`, `k` (as printed: "k = 50", or "k per
#'   property: clay 3, oc 5"), `target_rows`, `target_source`, `pool_rows`,
#'   `drawn`, `space`, `metric` and `twins`, each "unknown" where the record
#'   lacks it; `n_membership`, the rows of the membership
#'   table, an integer, or "unknown"; and `rows_removed`, the rows that have
#'   left the object since the draw, a number, 0 when none have.
#' - `configuration`: `n_configs`, `outcome`, `outcome_range`, the values of
#'   each axis of the grid (`models`, `transformations`, `preprocessing`,
#'   `feature_selection`) and `tuning` (`grid_size`, `bayesian_iter`,
#'   `cv_folds`).
#' - `checks`: [validate()]'s record: `passed`, `n_errors` and `n_warnings`
#'   (the failed checks of each severity; `NA` when the record has no table
#'   of checks, except `n_errors` is 0 when it passed), `failed` (each failed
#'   check and its severity), `checks` (the table of checks, `NULL` when the
#'   record has none), `n_spectral`, `n_response` and `n_removed` (outlier
#'   ids flagged and removed; `n_spectral` or `n_response` is `NA` when that
#'   check did not run), `spectral_not_run` and `response_not_run` (why that
#'   check did not run, as [validate()] recorded it, or `NULL` when it ran)
#'   and `response_trim` (the trim requested for [evaluate()], or `NULL`).
#' - `validation`: how the readings were measured: `scheme` ("random
#'   split"), `n_test`, `n_train` (after any response trim, the rows
#'   [evaluate()]'s cross-validation ran on), `cv_folds`, `cv_rows` (the rows
#'   the latest cross-validation ran on: the members' on a fitted object,
#'   fewer than `n_train` when a calibration set was held out), `n_trimmed`
#'   (training rows trimmed as response outliers), `response_bound` (the
#'   bound the latest readings were scored under, `NULL` when none was
#'   applied) and `seed` (the root the object records last).
#' - `evaluation`: [evaluate()]'s results: `screened` (`FALSE` after
#'   [fit()]'s cold start), `n_configs`, `counts` (configurations that
#'   succeeded, had their search skipped and failed), `metric`,
#'   `best_config`, `metrics`, `notes` and `best` (the tables
#'   [collect_metrics()][evaluation_accessors],
#'   [collect_notes()][evaluation_accessors] and
#'   [show_best()][evaluation_accessors] return with `from = "evaluate"`,
#'   every row), `search` (the search's record) and `runtime_secs`.
#' - `members`: [fit()]'s results: `n_members`, `metric`, `default` (the
#'   member [predict()][predict.horizons_fit] uses by default on the fitted
#'   object), `metrics`, `notes` and `best` (as the accessors return them,
#'   every row), `results` (each member's status and its CV-above-test
#'   check), `cv_above_test` (for each member the check flagged, `config_id`
#'   and the `test_rpd` and `cv_rpd` it compared; `NULL` when none was
#'   flagged), `search` (the re-tune's record), `intervals` (each member's
#'   measured interval coverage: `config_id`, `level_default`,
#'   `test_coverage`, `test_mean_width`, `n_test`), `domain` (the members
#'   with an applicability domain) and `runtime_secs`.
#' - `ensemble`: [ensemble()]'s results: `method`, `n_members`, `metric` (the
#'   metric the improvement is measured on), `optimize` and `seed` (as
#'   [ensemble()] ran), `weights`, `metrics` and `member_metrics` (the slot's
#'   tables: each member's weight, and the ensemble's and each member's test
#'   readings on the test rows every member could use), `improvement` (how
#'   much better the ensemble's test value of `metric` is than its best
#'   member's, negative when worse, `NA` when there is nothing to compare),
#'   `intervals` (the measured coverage of the ensemble's own intervals:
#'   `level_default`, `test_coverage`, `test_mean_width`, `n_test`; `NULL`
#'   when it has none), `warnings` (the ensemble's own warnings) and
#'   `runtime_secs`.
#' - `log`: the object's log, as stored.
#'
#' @section Printed:
#' The summary prints each section's [print()][print.horizons_data()] lines,
#' its tables in full, and:
#'
#' - under **Data**, the first sample ids, the axis's range to one decimal
#'   and its step, the responses when an outcome is set, and the table's
#'   size in memory;
#' - under **Selection**, every fact of the record: the properties, the
#'   targets' source, the pool's membership rows;
#' - under **Configured**, the outcome and its range when it is not the
#'   default, each axis's values and the tuning settings; before
#'   [configure()], "0 configurations" and the tuning defaults;
#' - under **Checks**, the failed checks by name, the outliers flagged and
#'   removed ("outliers flagged: 1 spectral, 0 response; 0 removed", with
#'   "response not run (the outcome's IQR is zero)" in place of a count for
#'   a check [validate()] could not run) and any response trim requested;
#'   "validate() not run" before it has;
#' - under **Validation**, on a fitted object whose members' cross-validation
#'   ran on fewer rows than the search's (a calibration set held out), both
#'   counts, each named by its table: "CV of 5 folds on 43 for the search, 34
#'   for the members"; then the training rows trimmed as response outliers,
#'   then "response bound: 40.2; seed: 42" ("response bound: not applied"
#'   when the readings were scored without it);
#' - under **Search**, on any object [evaluate()] ran on: how the Bayesian
#'   searches ended ("Bayesian search: 3 completed, 1 stopped with no
#'   improvement, 5 not run"), the configurations below the prune
#'   threshold, each distinct error and warning with the configurations it
#'   came from ("error in 2 configurations: ..."), the runtime, and every
#'   ranked configuration, with the response bound's lines for the test and
#'   training predictions;
#' - under **Members**, every member, with the reason a member was flagged
#'   CV above test, the bound's lines for the training predictions too,
#'   every member's interval coverage ("no member has intervals" when none
#'   has), the readings of every metric on the cross-validated, test and
#'   training sets (tables headed "CV", "Test" and "Training"), then the
#'   re-tune ("re-tune: off; each member keeps evaluate()'s
#'   hyperparameters", "re-tune: 2 of 3 members moved from evaluate()'s
#'   hyperparameters", or after a cold start "re-tune: none, as fit() ran
#'   without a prior evaluate()", the last two with how the Bayesian
#'   searches ended),
#'   the members with an applicability domain, the distinct errors and
#'   warnings and the runtime. On an ensembled object no line names a
#'   member `predict()` uses, since it predicts with the ensemble;
#' - under **Ensemble**, how it was combined ("method: weighted; weights:
#'   equal; seed: 42"; the weights "inverse out-of-fold RMSE" under
#'   `optimize = TRUE`; for `penalized` and `xgb`, "tuning: CV on
#'   out-of-fold matrix" or "tuning: fixed defaults"), the runtime and each
#'   of the ensemble's own warnings, then a table headed "Test" of the
#'   ensemble's and its members' weights and test readings of every metric,
#'   with the response bound's line for the ensemble's test predictions;
#' - under **Log**, every row in order with the time its call ran, the
#'   verb, for a warning its topic, and its message; "(empty)" for a log
#'   with no rows.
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
  validation    = list(facts = validation_facts,    lines = validation_lines),
  evaluation    = list(facts = evaluation_facts,    lines = evaluation_lines),
  members       = list(facts = members_facts,       lines = members_lines),
  ensemble      = list(facts = ensemble_facts,      lines = ensemble_lines),
  log           = list(facts = log_facts,           lines = log_lines)
)
