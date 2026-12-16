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

#' A results table's lines: one row per configuration, its readings beside it
#'
#' @description
#' The first column is the row's rank and id; the second, the
#' cross-validated value of the rank metric with its standard error; then
#' the test value of the rank metric and of each metric in `extra`. A row
#' without a rank (a member with no cross-validated value of the metric)
#' shows its id alone, and a failed one reads "failed". Columns drop from the
#' right when the table is wider than `width`, never the first two
#' ([table_lines()]), and are named under it with `pointer`.
#'
#' @param metrics A long `metrics` table.
#' @param ids Character. The rows' configurations, in order.
#' @param ranks Integer, as long as `ids`: each row's rank, `NA` for none.
#' @param failed Logical, as long as `ids`: whether the row failed.
#' @param metric Character(1). The rank metric.
#' @param extra Character. The other metrics whose test values are shown.
#' @param corner Character(1). The first column's header.
#' @param pointer Character(1). The accessor that has the dropped columns.
#' @param width Numeric(1). The widest the table may be.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
results_table_lines <- function(metrics, ids, ranks, failed, metric, extra, corner, pointer, width) {

  ## A metric the rank metric repeats is shown as RMSE instead
  extra <- unique(ifelse(extra == metric, "rmse", extra))
  extra <- setdiff(extra, metric)

  rank_text <- ifelse(is.na(ranks), "", as.character(ranks))
  first     <- c(corner, if (any(nzchar(rank_text))) paste(formatC(rank_text, width = max(nchar(rank_text))), ids) else ids)

  fmt <- function(set, m) ifelse(failed, "", fmt_num(reading_of(metrics, ids, set, m), METRIC_DIGITS[[m]]))

  value <- reading_of(metrics, ids, "cv", metric)
  se    <- reading_of(metrics, ids, "cv", metric, "std_err")
  cv    <- fmt_num(value, METRIC_DIGITS[[metric]])
  cv    <- ifelse(is.na(value) | is.na(se), cv, paste(cv, sym("plus_minus"), fmt_num(se, METRIC_DIGITS[[metric]])))
  cv[failed] <- "failed"

  columns <- c(
    list(first, c(paste("CV", metric_label(metric)), cv)),
    lapply(c(metric, extra), function(m) c(paste("Test", metric_label(m)), fmt("test", m)))
  )

  drawn <- table_lines(columns, width, keep = 2L)

  c(drawn$lines,
    if (length(drawn$dropped)) note_lines(paste0("Not shown: ", paste(drawn$dropped, collapse = ", "), "; ", pointer),
                                          width))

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
    n <- counts$n[i]
    paste0(refs[[counts$config_id[i]]], ": ", n, " ", set_words(counts$set[i])$noun, " prediction",
           if (n != 1) "s", " fell outside the response bound and ", if (n != 1) "were" else "was",
           " bound to prevent runaway metrics.")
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
#'   `n_test`, `n_train`, `cv_folds`, `cv_rows` (the rows the latest CV ran
#'   on), `n_trimmed` (training rows trimmed as response outliers),
#'   `response_bound` (the bound the latest test and training readings were
#'   scored under, `NULL` when none was applied) and `seed`.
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

  control <- if (is.list(models$control)) models$control

  list(
    scheme         = validation_scheme(x),
    n_test         = one_number(ev$n_test),
    n_train        = one_number(ev$n_train),
    cv_folds       = one_number(scoring$cv_folds %||% tuning$cv_folds),
    cv_rows        = one_number(cv_rows),
    n_trimmed      = if (is.list(ev$response_trim)) length(ev$response_trim$trimmed_ids) else 0L,
    response_bound = if (is.null(models)) ev$response_bound else if (!isFALSE(control$response_bound)) models$response_bound,
    seed           = if (is.null(models)) ev$seed else models$seed %||% ev$seed
  )

}

#' The Validation section's lines
#'
#' @description
#' At both lengths, how the readings were measured: the test set and its
#' scheme, then the folds and the rows the cross-validation ran on. At
#' summary length, then the training rows trimmed as response outliers, the
#' response bound and the seed.
#'
#' @inheritParams data_lines
#' @param facts [validation_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
validation_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  measured <- c(
    paste0("test set of ", count_of(facts$n_test, "sample"), " (", facts$scheme, ");"),
    paste0("CV of ", count_of(facts$cv_folds, "fold"), " on ", facts$cv_rows)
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
  parts  <- accessor_parts(ev, x$config$configs)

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
#' top configurations by it (five unless `n` says), with the cross-validated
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
    results_table_lines(facts$metrics, shown, seq_along(shown), rep(FALSE, length(shown)), metric, "rpd",
                        paste("Top", length(shown)), paste0("collect_metrics(x", from, ")"), width),
    if (length(ranked) > length(shown)) {
      note_lines(paste0(length(ranked) - length(shown), " more: show_best(x, n = Inf)"), width)
    },
    bound_lines(facts$metrics, refs, if (detail == "summary") c("test", "train") else "test", width),
    "")

}

## ---------------------------------------------------------------------------
## Members: fit()'s results
## ---------------------------------------------------------------------------

#' The measured coverage of each member's intervals
#'
#' @description
#' The figures each UQ bundle carries, not the bundle: the level, the share
#' of the test values inside their intervals, the intervals' mean width and
#' the test values scored. A bundle without them (built by hand) gives `NA`.
#'
#' @param uq `models$uq`: bundles named by configuration.
#' @return `NULL` without bundles; otherwise a tibble: `config_id`,
#'   `level_default`, `test_coverage`, `test_mean_width` and `n_test`.
#' @keywords internal
#' @noRd
interval_figures <- function(uq) {

  if (!is.list(uq) || !length(uq) || is.null(names(uq))) return(NULL)

  figure <- function(name) {
    vapply(uq, function(bundle) {
      value <- if (is.list(bundle)) bundle[[name]]
      if (is.numeric(value) && length(value) == 1) as.double(value) else NA_real_
    }, numeric(1), USE.NAMES = FALSE)
  }

  tibble::tibble(config_id       = names(uq),
                 level_default   = figure("level_default"),
                 test_coverage   = figure("test_coverage"),
                 test_mean_width = figure("test_mean_width"),
                 n_test          = as.integer(figure("n_test")))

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
#'   `results` (each member's status and its CV-above-test check), `search`
#'   (the re-tune's record), `intervals` ([interval_figures()]), `domain`
#'   (the members with an applicability domain) and `runtime_secs`.
#' @keywords internal
#' @noRd
members_facts <- function(x) {

  m <- x$models

  if (!is.list(m) || (is.null(m$workflows) && !is.data.frame(m$results))) return(NULL)

  results <- if (is.data.frame(m$results) && all(c("config_id", "status") %in% names(m$results))) m$results
  default <- m$best_config

  c(list(
    n_members = if (is.null(results)) length(m$workflows) else nrow(results),
    metric    = m[["metric"]],
    default   = if (is.character(default) && length(default) == 1 && isTRUE(default %in% names(m$workflows))) default
  ), accessor_parts(m, x$config$configs), list(
    results      = results,
    search       = if (is.data.frame(m$search)) m$search,
    intervals    = interval_figures(m$uq),
    domain       = if (is.list(m$ad)) names(m$ad) else character(0),
    runtime_secs = m$runtime_secs
  ))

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
#' and its CV RPD, the readings the check compares; at summary length one
#' line per member with the check's reason.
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

  readings <- paste0(refs[flagged], " (test RPD ", fmt_num(reading_of(facts$metrics, flagged, "test", "rpd"), 2),
                     ", CV RPD ", fmt_num(reading_of(facts$metrics, flagged, "cv", "rpd"), 2), ")")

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

  corner    <- c(cv = "CV", test = "Test", train = "Training")[[set]]
  rank_text <- ifelse(is.na(ranks), "", as.character(ranks))
  first     <- c(corner, if (any(nzchar(rank_text))) paste(formatC(rank_text, width = max(nchar(rank_text))), ids) else ids)

  columns <- c(list(first), lapply(names(METRICS), function(m) {
    c(metric_label(m), fmt_num(reading_of(metrics, ids, set, m), METRIC_DIGITS[[m]]))
  }))

  drawn <- table_lines(columns, width)

  c(drawn$lines,
    if (length(drawn$dropped)) note_lines(paste0("Not shown: ", paste(drawn$dropped, collapse = ", "),
                                                 "; collect_metrics(x)"), width))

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
#' warnings and the runtime.
#'
#' @inheritParams data_lines
#' @param facts [members_facts()]'s list, or `NULL`.
#' @return Character, one element per line.
#' @keywords internal
#' @noRd
members_lines <- function(facts, detail, all, n, width) {

  if (is.null(facts)) return(character(0))

  rows <- member_rows(facts)
  at   <- match(facts$default %||% NA_character_, rows$ids)

  uses <- if (!is.na(at)) {
    note_lines(paste0("predict() uses ", rows$refs[[at]], "."), width)
  }

  if (is.null(facts$best)) return(c("", uses, ""))

  metric <- facts$metric
  cap    <- if (detail == "summary") Inf else n %||% 10
  shown  <- seq_len(min(length(rows$ids), cap))
  ids    <- rows$ids[shown]
  refs   <- rows$refs
  sets   <- if (detail == "summary") c("test", "train") else "test"

  capital  <- stats::setNames(sub("^member ", "Member ", refs[ids]), ids)
  n_failed <- sum(rows$failed)

  block <- c(
    "",
    paste0("Members, ranked by CV ", metric_label(metric)),
    results_table_lines(facts$metrics, ids, rows$ranks[shown], rows$failed[shown], metric, c("rsq_trad", "rpd"),
                        "", "collect_metrics(x)", width),
    if (length(rows$ids) > length(ids)) {
      note_lines(paste0(length(rows$ids) - length(ids), " more: show_best(x, n = Inf)"), width)
    },
    uses,
    cv_above_test_lines(facts, ids, refs, detail, width),
    bound_lines(facts$metrics, capital, sets, width),
    if (n_failed > 0) note_lines(paste0(count_of(n_failed, "member"), " failed; collect_notes(x, type = \"error\")"), width),
    interval_lines(facts, rows, detail, width),
    ""
  )

  if (detail == "print") return(block)

  scored <- !rows$failed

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
#' A fitted object's members and the configurations they were the top of,
#' or that `fit()` ran without a prior `evaluate()`; an evaluated object's
#' configurations; otherwise the samples, with the configurations once
#' [configure()] has run.
#'
#' @param facts [summary_facts()]'s list.
#' @return Character(1), e.g. `"55 samples, 9 configurations"`.
#' @keywords internal
#' @noRd
header_description <- function(facts) {

  if (is_empty_facts(facts)) return("empty")

  if (!is.null(facts$members)) {

    n_members <- facts$members$n_members

    if (isFALSE(facts$evaluation$screened)) {
      return(paste0(count_of(n_members, "member"), "; fit() ran without a prior evaluate()"))
    }

    n_configs <- facts$evaluation$n_configs %||% facts$configuration$n_configs %||% NA

    return(paste0(count_of(n_members, "member"), ", the top ", n_members, " of ",
                  count_of(n_configs, "configuration"), ", refit"))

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
#' The sections, in the order they print:
#'
#' - **Header**: the class, then the samples and, once [configure()] has
#'   run, the configurations; on an evaluated object its configurations; on
#'   a fitted one its members and the configurations they were the top of
#'   ("3 members, the top 3 of 9 configurations, refit"), or "1 member;
#'   fit() ran without a prior evaluate()" after [fit()]'s cold start;
#'   "empty" for an object holding nothing, with a pointer to [spectra()].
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
#' - **Validation**: once [evaluate()] has run, how the readings below it
#'   were measured: the test set's size and how it was drawn ("random
#'   split"), then the cross-validation's folds and the rows it ran on.
#' - **Search**: on an evaluated object not yet fitted, the configurations
#'   that succeeded,
#'   had their Bayesian search skipped (counted only when there are some)
#'   and failed, and the rank metric; then the top configurations by it,
#'   five unless `n` says, each with its cross-validated value and standard
#'   error, its test value and its test RPD (its test RMSE when ranked by
#'   RPD), and "n more: show_best(x, n = Inf)" when more were ranked. A shown
#'   configuration whose test predictions fell outside the response bound
#'   gets a line saying how many ("Configuration 2: 2 test predictions fell
#'   outside the response bound and were bound to prevent runaway metrics.").
#'   When no configuration has a cross-validated value of the rank metric,
#'   "No configuration has a CV RMSE; collect_notes(x)" stands for the
#'   table.
#' - **Members**: on a fitted object, the members ranked by their own
#'   cross-validated value of the metric, up to ten unless `n` says, each
#'   with that value and its standard error, its test value, its test R
#'   squared and its test RPD, numbered as [show_best()][evaluation_accessors]
#'   lists them and as `predict(config = )` takes them. A member without a
#'   cross-validated value has no number and follows by its id, and a failed
#'   one follows reading "failed". Under the table: "predict() uses member
#'   1.", the member [predict()][predict.horizons_fit] uses by default; then,
#'   where they fire, the members whose CV RPD lies above their test RPD's
#'   bootstrap interval ("CV above test: member 2 (test RPD 1.13, CV RPD
#'   1.41)"), those with test predictions the response bound changed
#'   ("Member 1: 2 test predictions fell outside the response bound and were
#'   bound to prevent runaway metrics."), and the failed members counted
#'   ("1 member failed; collect_notes(x, type = "error")").
#' - **Intervals**: when a member has prediction intervals, their measured
#'   coverage for the member `predict()` uses, or the first in the table
#'   with intervals when it has none ("member 1: 11 of 12 test values (92%)
#'   fell inside their 90% intervals; mean width 9.29"), then the members
#'   without intervals ("members 2 and 3 have no intervals").
#' - **Log**: the warnings and notes on the object's log, counted; their
#'   text is in [summary()][summary.horizons_data()].
#'
#' A table wider than the console drops columns from the right, never the
#' row's id or its cross-validated value, and names them under it ("Not
#' shown: Test RPD; collect_metrics(x)").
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

  ## Until the ensemble's section is built from the same pairs, an ensembled
  ## object prints as it did before them.
  if (inherits(x, "horizons_ensemble")) return(utils::capture.output(print_horizons_legacy(x)))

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
#' - `validation`: how the readings were measured: `scheme` ("random
#'   split"), `n_test`, `n_train` (after any response trim), `cv_folds`,
#'   `cv_rows` (the rows the latest cross-validation ran on), `n_trimmed`
#'   (training rows trimmed as response outliers), `response_bound` (`NULL`
#'   when none was applied) and `seed`.
#' - `evaluation`: [evaluate()]'s results: `screened` (`FALSE` after
#'   [fit()]'s cold start), `n_configs`, `counts` (configurations that
#'   succeeded, had their search skipped and failed), `metric`,
#'   `best_config`, `metrics`, `notes` and `best` (the tables
#'   [collect_metrics()][evaluation_accessors],
#'   [collect_notes()][evaluation_accessors] and
#'   [show_best()][evaluation_accessors] return with `from = "evaluate"`,
#'   every row), `search` (the search's record) and
#'   `runtime_secs`.
#' - `members`: [fit()]'s results: `n_members`, `metric`, `default` (the
#'   member [predict()][predict.horizons_fit] uses), `metrics`, `notes` and
#'   `best` (as the accessors return them, every row), `results` (each
#'   member's status and its CV-above-test check), `search` (the re-tune's
#'   record), `intervals` (each member's measured interval coverage:
#'   `config_id`, `level_default`, `test_coverage`, `test_mean_width`,
#'   `n_test`), `domain` (the members with an applicability domain) and
#'   `runtime_secs`.
#' - `log`: the object's log, as stored.
#'
#' Printed, the summary shows each section's `print()` line, then: the first
#' sample ids, the axis's range to one decimal and its step, the responses
#' and the table's size in memory under Data; every fact of a selection
#' record; the outcome, its range when it is not the default, each axis's
#' values and the tuning settings under Configured ("0 configurations" and
#' the tuning defaults before [configure()]); the failed checks, the
#' outliers and any response trim requested under Checks ("validate() not
#' run" before it has); the training rows trimmed as response outliers, the
#' response bound and the seed under Validation; how the Bayesian searches
#' ended, the distinct errors and warnings, the runtime and every ranked
#' configuration under Search, with the response bound's lines for test and
#' training predictions; every member, with the reason a member was flagged
#' CV above test, the bound's lines for training predictions too, every
#' member's interval coverage ("no member has intervals" when none has),
#' the readings of every metric on the cross-validated, test and training
#' sets, and under Members the re-tune, the applicability domain, the
#' distinct errors and warnings and the runtime; and every row of the log
#' with the time its call ran.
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

  ## Until the ensemble's section is built from the same pairs, an
  ## ensembled object is summarized as it was before them.
  if (inherits(object, "horizons_ensemble")) return(summary_horizons_legacy(object))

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
  log           = list(facts = log_facts,           lines = log_lines)
)
