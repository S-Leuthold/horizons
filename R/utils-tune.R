## ---------------------------------------------------------------------------
## The tune helpers: failed-configuration rows, warning records, tune's notes
## and the fold rule
## ---------------------------------------------------------------------------
## The condition constructors and the condition-text helpers these use are
## in R/utils-errors.R.

## ---------------------------------------------------------------------------
## create_failed_result
## ---------------------------------------------------------------------------

#' Create a Standardized Failed-Config Result Row
#'
#' @description
#' When a config fails during evaluate()'s inner loop, this creates a
#' single-row tibble with the expected column structure so the results
#' tibble stays rectangular. All metric columns are NA, status is "failed".
#'
#' @param config_id Character. The config hash identifier.
#' @param error Error condition object, character string, or NULL.
#'
#' @return Single-row tibble with config_id, status, error_message, the
#'   failure's root class (`NA` for an error given as text), `trace` (a list
#'   holding `NULL`), a test column and a `cv_` column per metric of
#'   `METRICS` and the Bayesian search's record (all NA), and runtime_secs
#'   (NA).
#' @keywords internal
create_failed_result <- function(config_id, error = NULL) {

  ## Extract error message --------------------------------------------------

  error_msg <- if (is.null(error)) {

    NA_character_

  } else if (inherits(error, "condition")) {

    condition_summary(error)

  } else if (is.character(error)) {

    error

  } else {

    as.character(error)

  }

  ## Build result row -------------------------------------------------------

  tibble::tibble(
    config_id     = config_id,
    status        = "failed",
    below_prune_threshold = NA,
    prune_threshold       = NA_real_,
    bayes_iter            = NA_integer_,
    bayes_stop            = NA_character_,
    ## A test column and a cv_ column per metric, in METRICS' order
    !!!stats::setNames(as.list(rep(NA_real_, 2L * length(METRICS))),
                       c(names(METRICS), paste0("cv_", names(METRICS)))),
    scoring_schema = SCORING_SCHEMA,
    best_params   = list(NULL),
    error_message = error_msg,
    ## The root cause's class, so a script can tell one kind of failure from
    ## another without reading the message
    class         = if (inherits(error, "condition")) root_class(error) else NA_character_,
    trace         = list(NULL),
    warnings      = list(NULL),
    runtime_secs  = NA_real_
  )

}

## ---------------------------------------------------------------------------
## distinct_config_errors
## ---------------------------------------------------------------------------

#' Summarize the distinct error messages in a results table as cli bullets
#'
#' @description
#' Groups the configs of a results table by their `error_message` and returns
#' one `"x"` bullet per distinct message, in the order the messages first
#' appear, each followed by the configs that raised it, then an `"i"` bullet
#' counting the messages not shown. `evaluate()` and `fit()` put these
#' bullets in the abort they raise when every config (or member) fails, so
#' the cause is in the message rather than only in a table the caller may not
#' be able to reach.
#'
#' The bullets are finished: the upstream text in them has its braces escaped
#' with `cli_escape()`, so they can be passed to cli as they are. This is the
#' one place the brace-safety rule is enforced for these aborts; a caller
#' never builds the bullets itself.
#'
#' @param results Tibble with `config_id` and `error_message` columns.
#' @param n_show Integer. How many distinct messages to list. Default 3.
#' @param n_ids Integer. How many config ids to name per message before
#'   counting the rest. Default 3.
#'
#' @return Named character vector of cli bullets (names `"x"` and `"i"`),
#'   empty when no row has a message. Rows whose `error_message` is `NA` or
#'   empty are ignored.
#' @keywords internal
#' @noRd
distinct_config_errors <- function(results, n_show = 3L, n_ids = 3L) {

  ## Checked by name: `$` on a tibble without the column warns.
  if (!"error_message" %in% names(results)) {

    return(stats::setNames(character(0), character(0)))

  }

  msgs <- results$error_message

  has_msg  <- !is.na(msgs) & nzchar(msgs)
  distinct <- unique(msgs[has_msg])
  shown    <- utils::head(distinct, n_show)
  n_more   <- length(distinct) - length(shown)

  lines <- vapply(shown, function(m) {

    ids <- results$config_id[has_msg & msgs == m]

    id_label <- if (length(ids) > n_ids) {
      paste0(paste(ids[seq_len(n_ids)], collapse = ", "),
             " and ", length(ids) - n_ids, " more")
    } else {
      paste(ids, collapse = ", ")
    }

    paste0(m, " (", id_label, ")")

  }, character(1), USE.NAMES = FALSE)

  bullets <- stats::setNames(cli_escape(lines), rep("x", length(lines)))

  if (n_more > 0) {

    bullets <- c(bullets, "i" = paste0(
      n_more, " more distinct error message", if (n_more > 1) "s", " not shown."
    ))

  }

  bullets

}

## ---------------------------------------------------------------------------
## Warning records: tune's notes and captured warnings, deduplicated
## ---------------------------------------------------------------------------
## A config's warnings arrive from several places: conditions its unit
## caught (rendered by cli, possibly wrapped and bulleted), the notes tune kept
## for each resample, and the notes of the final fit on the test set. The same
## warning usually arrives from more than one of them, so they are gathered as
## records first and reduced to one line per distinct message when the config
## returns.

#' An empty set of warning records
#'
#' @return Tibble with one row per distinct text from one source: `cause`,
#'   `where` (backticked call or `NA`), `type` (`"warning"`; `"note"` for a
#'   line the package writes to explain a value or a count; `"error"` for an
#'   error note read from tune), `class` (the warning's root class, `NA` when
#'   it arrived only as text, as tune's notes do), `n` (how often it
#'   arrived), `scope` (`"cv"`, `"test set"`, or `NA` for a captured
#'   warning), `folds` (list of the resample ids that raised it), `n_folds`
#'   (resamples in that result) and `pinned` (a package notice, always
#'   shown).
#' @keywords internal
#' @noRd
new_warning_log <- function() {

  tibble::tibble(
    cause   = character(0),
    where   = character(0),
    type    = character(0),
    class   = character(0),
    n       = integer(0),
    scope   = character(0),
    folds   = list(),
    n_folds = integer(0),
    pinned  = logical(0)
  )

}

#' Warning records from captured text
#'
#' @param x Character, or a list of strings.
#' @param pinned Logical. A package notice that the cap must never hide,
#'   and the package's own text, so it is not cut at 300 characters either:
#'   a record of type `"note"`. Otherwise the text is a captured warning's.
#' @param class Character: the root class of each text's warning, one for
#'   all or one per element of `x`; a text that arrives more than once takes
#'   its first. `NA` when it is not known.
#' @return Records shaped like [new_warning_log()]'s, one per distinct text.
#' @keywords internal
#' @noRd
text_records <- function(x, pinned = FALSE, class = NA_character_) {

  x <- as.character(unlist(x))

  distinct <- unique(x)
  class    <- rep_len(as.character(class), length(x))

  ### A pinned line is the package's own text, kept whole as a message
  ### horizons composed is; captured text from another package is capped.
  parts <- lapply(distinct, condition_parts, max_chars = if (pinned) Inf else 300L)

  tibble::tibble(
    cause   = vapply(parts, `[[`, character(1), "cause"),
    where   = vapply(parts, `[[`, character(1), "where"),
    type    = if (pinned) "note" else "warning",
    class   = class[match(distinct, x)],
    n       = tabulate(match(x, distinct), nbins = length(distinct)),
    scope   = NA_character_,
    folds   = rep(list(character(0)), length(distinct)),
    n_folds = NA_integer_,
    pinned  = pinned
  )

}

#' Record the warnings a fold's prep raises, with the fold
#'
#' @description
#' Each fold's recipe is prepped in a unit of its own ([prep_fold_entry()]),
#' not inside tune, so the warnings another package raises there are recorded and
#' muffled here, each with the fold it came from, and
#' [fold_warning_records()] gives the row the folds that raised each, as
#' "(3 of 10 folds)", the count tune's notes give. A horizons warning goes
#' on to the unit, which records it with its class for the verb's log; the
#' selection steps' are muffled before they reach here
#' ([quiet_selection_warnings()]).
#'
#' @param expr The fold's prep and bakes.
#' @param fold Character(1). The fold's id.
#' @return List with `value` (the value of `expr`) and `arrivals` (tibble:
#'   `cause`, `where`, `class` (the warning's root class) and `fold`, one row
#'   per warning recorded).
#' @keywords internal
#' @noRd
capture_fold_warnings <- function(expr, fold) {

  arrivals <- list()

  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, "horizons_warning")) return(invisible(NULL))
      ### A warning signaled without a muffle restart cannot be muffled,
      ### so it goes on to the unit, which records it
      if (is.null(findRestart("muffleWarning"))) return(invisible(NULL))
      parts <- condition_parts(w)
      arrivals[[length(arrivals) + 1L]] <<- tibble::tibble(cause = parts$cause,
                                                           where = parts$where,
                                                           class = root_class(w),
                                                           fold  = fold)
      invokeRestart("muffleWarning")
    }
  )

  list(value    = value,
       arrivals = if (length(arrivals) == 0) {
         no_arrivals()
       } else {
         dplyr::bind_rows(arrivals)
       })

}

#' Warning records from the warnings each fold's prep raised
#'
#' @param arrivals List of [capture_fold_warnings()]'s `arrivals`, one per
#'   fold.
#' @param n_folds Integer. The folds prepped.
#' @return Records shaped like [new_warning_log()]'s, one per distinct text
#'   and location: `scope` `"cv"`, `folds` the folds that raised it, `n` how
#'   often it arrived, `class` the first root class the group's arrivals
#'   recorded.
#' @keywords internal
#' @noRd
fold_warning_records <- function(arrivals, n_folds) {

  arrivals <- dplyr::bind_rows(arrivals)

  if (nrow(arrivals) == 0) return(new_warning_log())

  key    <- paste0(arrivals$cause, "\r", ifelse(is.na(arrivals$where), "", arrivals$where))
  keys   <- unique(key)
  groups <- split(seq_len(nrow(arrivals)), factor(key, levels = keys))

  tibble::tibble(
    cause   = vapply(groups, function(i) arrivals$cause[i[1]], character(1), USE.NAMES = FALSE),
    where   = vapply(groups, function(i) arrivals$where[i[1]], character(1), USE.NAMES = FALSE),
    type    = "warning",
    class   = vapply(groups, function(i) first_known(arrivals$class[i]), character(1), USE.NAMES = FALSE),
    n       = vapply(groups, length, integer(1), USE.NAMES = FALSE),
    scope   = "cv",
    folds   = unname(lapply(groups, function(i) unique(arrivals$fold[i]))),
    n_folds = as.integer(n_folds),
    pinned  = FALSE
  )

}

#' Warning records from what a unit recorded
#'
#' @description
#' The warnings [run_unit()] caught in a unit, as records that merge with
#' tune's notes: a warning caught as it was raised and the same warning kept
#' in tune's notes are one line on the row. A horizons warning (one raised
#' with [warn_in_unit()]) is a package notice, so it is pinned. tune's own
#' "All models failed" warning is left out: it is raised beside a result in
#' which every model failed, and [check_tune_result()] records that as the
#' failure, with its cause.
#'
#' A note ([note_in_unit()]) is a package notice too, pinned the same way.
#' Each record keeps the type and the root class the unit recorded.
#'
#' @param records Records shaped like [new_unit_records()]'s.
#' @return Records shaped like [new_warning_log()]'s, one per warning or note.
#' @keywords internal
#' @noRd
unit_warning_records <- function(records) {

  warnings <- records[records$type %in% c("warning", "note") &
                        !startsWith(records$cause, "All models failed"), , drop = FALSE]

  tibble::tibble(
    cause   = warnings$cause,
    where   = warnings$where,
    type    = warnings$type,
    class   = warnings$class,
    n       = warnings$n,
    scope   = rep(NA_character_, nrow(warnings)),
    folds   = rep(list(character(0)), nrow(warnings)),
    n_folds = rep(NA_integer_, nrow(warnings)),
    pinned  = startsWith(warnings$class, "horizons_warning_") | warnings$type == "note"
  )

}

#' Warning or error records from the notes of a tune result
#'
#' @param tune_results A `tune_results` object (grid, Bayesian, resamples or
#'   `last_fit()`), or anything `tune::collect_notes()` reads.
#' @param type Character. Note types to keep: `"warning"`, `"error"`, or both.
#' @param scope Character(1). `"cv"` for notes from cross-validation
#'   resamples, `"test set"` for `last_fit()`'s.
#' @param candidate `NULL`, or the candidate the notes are read for, from
#'   [candidate_of()]: only the notes that belong to it are kept (#109).
#' @return Records shaped like [new_warning_log()]'s, one per distinct note
#'   text, each of its note's type, with no class (a note is text); empty
#'   when there are none. Notes that cannot be read are one pinned record
#'   saying so, with the cause, so a row never reads as clean when its notes
#'   were lost.
#' @keywords internal
#' @noRd
tune_note_records <- function(tune_results, type = "warning", scope = "cv",
                              candidate = NULL) {

  notes <- tryCatch(tune::collect_notes(tune_results), error = function(e) e)

  readable <- is.data.frame(notes) && all(c("type", "note") %in% names(notes))

  if (!readable) {

    why <- if (inherits(notes, "error")) condition_summary(notes) else "they have no type and note columns"

    return(text_records(paste0("tune's notes could not be read: ", why), pinned = TRUE))

  }

  notes <- notes[notes$type %in% type, , drop = FALSE]

  if (!is.null(candidate)) notes <- notes[notes_of(notes, candidate), , drop = FALSE]

  if (nrow(notes) == 0) return(new_warning_log())

  ## Parse each distinct note once, however many resamples raised it --------

  distinct <- unique(notes$note)
  idx      <- match(notes$note, distinct)
  parts    <- lapply(distinct, condition_parts)

  ## Which resample raised each note ------------------------------------------

  ### id, plus id2 for repeated CV. last_fit()'s notes carry no id.
  note_ids <- resample_ids(notes)

  folds <- if (is.null(note_ids)) {

    rep(list(character(0)), length(distinct))

  } else {

    lapply(split(note_ids, factor(idx, levels = seq_along(distinct))), unique)

  }

  n_folds <- length(unique(resample_ids(tune_results)))

  tibble::tibble(
    cause   = vapply(parts, `[[`, character(1), "cause"),
    where   = vapply(parts, `[[`, character(1), "where"),
    type    = notes$type[match(distinct, notes$note)],
    class   = NA_character_,
    n       = tabulate(idx, nbins = length(distinct)),
    scope   = scope,
    folds   = unname(folds),
    n_folds = as.integer(n_folds),
    pinned  = FALSE
  )

}

#' The candidate a tune result's notes are read for
#'
#' @description
#' tune keeps the notes of every candidate it tuned, so without a filter a
#' configuration reports the warnings of hyperparameters it did not choose,
#' such as an `mtry` above the predictor count on a candidate that lost
#' (#109). A note belongs to the chosen candidate when:
#'
#' * its location has no model part (the recipe's prep, or its bake of the
#'   assessment rows), since the recipe is the same for every candidate;
#' * it is a grid note (`.iter` 0) at a model stage that holds the candidate.
#'   tune numbers the model stages of `tune::schedule_grid()` in the order
#'   of the grid it was given, which is why `evaluate_single_config()` draws
#'   the grid itself; one stage holds every candidate that differs only in a
#'   submodel parameter (glmnet's `penalty`, PLS's `num_comp`);
#' * it is a Bayesian note of the candidate's own iteration;
#' * it is tune's `internal` note (yardstick's, on a metric it could not
#'   compute) of the candidate's iteration, on a fold where the candidate has
#'   a metric missing.
#'
#' @param results The tune result the candidate was chosen from.
#' @param best_params One-row tibble of the chosen hyperparameters, with
#'   `.config`.
#' @param grid The grid `tune_grid()` was given.
#' @param workflow The workflow it tuned.
#' @return List: `iter` (the candidate's Bayesian iteration, 0 for a grid
#'   candidate), `model_stages` (the grid's model stages that hold it, or
#'   `NULL` for every stage), `na_folds` (the resamples where one of its
#'   metrics is missing) and `unmapped` (why the grid's schedule could not be
#'   read, so every grid note is kept; `NULL` when it was, or not needed).
#' @keywords internal
#' @noRd
candidate_of <- function(results, best_params, grid, workflow) {

  config   <- best_params$.config[[1]]
  per_fold <- tune::collect_metrics(results, summarize = FALSE)
  mine     <- per_fold[per_fold$.config == config, , drop = FALSE]
  iter     <- if (".iter" %in% names(mine)) as.integer(mine$.iter[1]) else 0L

  ## The model stages of the grid that hold it. The schedule is tune's
  ## developer interface, so a shape it no longer has keeps every grid note,
  ## with the reason, rather than failing the configuration: the filter is
  ## for reading the row, and the row is still right without it.
  stages   <- NULL
  unmapped <- NULL

  if (iter == 0L) {

    mapped <- tryCatch(grid_model_stages(grid, workflow, best_params),
                       error = function(e) structure(condition_summary(e), class = "unmapped"))

    if (inherits(mapped, "unmapped")) unmapped <- unclass(mapped) else stages <- mapped

  }

  list(
    iter         = iter,
    model_stages = stages,
    na_folds     = unique(resample_ids(mine[is.na(mine$.estimate), , drop = FALSE])),
    unmapped     = unmapped
  )

}

#' The row's line when a candidate's warnings could not be told apart
#'
#' @param candidate From [candidate_of()].
#' @return Character(1), or `NULL` when the grid's schedule was read and the
#'   row holds only the chosen candidate's warnings.
#' @keywords internal
#' @noRd
unmapped_line <- function(candidate) {

  if (is.null(candidate$unmapped)) return(NULL)

  paste0("The warnings of every grid candidate are shown, not only the chosen one's: ",
         candidate$unmapped, ".")

}

#' The model stages of a grid that hold a candidate
#'
#' @description
#' Matched on the parameters that are not submodels, since a stage carries a
#' submodel's largest value and covers every candidate that differs only in
#' it (glmnet's `penalty`, PLS's `num_comp`).
#'
#' @param grid The grid `tune_grid()` was given.
#' @param workflow The workflow it tuned.
#' @param best_params One-row tibble of the candidate's hyperparameters.
#' @return Integer: the stages, in the order tune numbers them; `NULL` when
#'   the recipe is tuned too (several preprocessor stages), for every stage.
#'   Errors when `tune::schedule_grid()` returns a shape it does not read.
#' @keywords internal
#' @noRd
grid_model_stages <- function(grid, workflow, best_params) {

  schedule <- tune::schedule_grid(grid, workflow)

  if (!is.data.frame(schedule) || !"model_stage" %in% names(schedule)) {
    stop("tune's grid schedule has no model_stage column", call. = FALSE)
  }

  if (nrow(schedule) != 1L) return(NULL)

  model_stage <- schedule$model_stage[[1]]

  if (!is.data.frame(model_stage) || !"predict_stage" %in% names(model_stage)) {
    stop("tune's grid schedule has no predict_stage column", call. = FALSE)
  }

  params  <- setdiff(names(model_stage),
                     c("predict_stage", names(model_stage$predict_stage[[1]])))
  missing <- setdiff(params, names(best_params))

  if (length(missing) > 0) {
    stop("tune's grid schedule has parameters the candidate lacks: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  holds <- rep(TRUE, nrow(model_stage))

  for (p in params) holds <- holds & model_stage[[p]] == best_params[[p]][[1]]

  which(holds)

}

#' Which notes belong to a candidate
#'
#' @param notes `tune::collect_notes()`'s table.
#' @param candidate From [candidate_of()].
#' @return Logical, one per note.
#' @keywords internal
#' @noRd
notes_of <- function(notes, candidate) {

  if (nrow(notes) == 0) return(logical(0))

  iter  <- if (".iter" %in% names(notes)) as.integer(notes$.iter) else rep(0L, nrow(notes))
  found <- regmatches(notes$location, regexec("model ([0-9]+)/[0-9]+", notes$location))
  stage <- vapply(found, function(x) if (length(x) == 2L) as.integer(x[2]) else NA_integer_,
                  integer(1))

  own_iter <- iter == candidate$iter
  internal <- notes$location %in% "internal"
  in_stage <- is.null(candidate$model_stages) | stage %in% candidate$model_stages

  ifelse(internal, own_iter & resample_ids(notes) %in% candidate$na_folds,
         ifelse(is.na(stage), TRUE,
                own_iter & (iter > 0L | in_stage)))

}

#' The resample each row of a tune table belongs to
#'
#' @param x A data frame with `id` (and, for repeated CV, `id2`) columns.
#' @return Character, one per row, or `NULL` when `x` has no id column.
#' @keywords internal
#' @noRd
resample_ids <- function(x) {

  id_cols <- grep("^id", names(x), value = TRUE)

  if (length(id_cols) == 0) return(NULL)

  do.call(paste, c(unname(as.list(x[id_cols])), sep = "/"))

}

#' Reduce warning records to one line per distinct message
#'
#' @description
#' Records are the same message when their text matches once numbers,
#' whitespace and bullet separators are set aside, and their location is the
#' same. That joins a warning captured in full from a fit tune did not run
#' with the note tune kept for the same warning, and the variants of a
#' message that carries a value ("40 samples were requested but there were
#' 20 rows", then 30 rows).
#'
#' Each line shows the variant seen most often, then in its parentheses the
#' location, how many cross-validation folds raised it, `"test set"` when the
#' final fit on the test set raised it, and `"numbers vary"` when the
#' variants differ in their values. A test-set signal is labeled so it can
#' never be read as a cross-validation one.
#'
#' A line is a note when every record in it is one, and otherwise takes the
#' first type of its records that is not; its class is the first class its
#' records know, so a warning caught as it was raised and tune's note of it
#' are one line with the caught warning's class.
#'
#' @param records Records shaped like [new_warning_log()]'s.
#' @return Tibble with one row per distinct message, in order of first
#'   arrival: `line`, `type`, `class`, `n` (total arrivals) and `pinned`.
#' @keywords internal
#' @noRd
summarise_warning_records <- function(records) {

  if (nrow(records) == 0) {

    return(tibble::tibble(line = character(0), type = character(0), class = character(0),
                          n = integer(0), pinned = logical(0)))

  }

  ## The grouping key and the text it is shown with ---------------------------

  ### ";" is set aside with whitespace because clean_message_text() joins a
  ### bullet with "; " or with a space depending on the text before it.
  spaced <- gsub("[[:space:];]+", " ", records$cause)
  where  <- ifelse(is.na(records$where), "", records$where)
  key    <- paste0(gsub("[0-9]+", "#", spaced), "\r", where)
  keys   <- unique(key)
  groups <- split(seq_len(nrow(records)), factor(key, levels = keys))

  lines <- vapply(groups, function(i) {

    n     <- records$n[i]
    texts <- spaced[i]

    ## The variant seen most often; among equals, the fullest -----------------

    totals <- vapply(unique(texts), function(t) sum(n[texts == t]), numeric(1))
    best   <- names(totals)[totals == max(totals)]
    shown  <- i[texts %in% best]
    shown  <- shown[which.max(nchar(records$cause[shown]))]

    ## Where it came from --------------------------------------------------------

    cv      <- i[records$scope[i] %in% "cv"]
    cv_ids  <- unique(unlist(records$folds[cv]))
    ### No cross-validation record, or none that knows its fold count, has no
    ### fold count to show.
    known   <- records$n_folds[cv][!is.na(records$n_folds[cv])]
    n_folds <- if (length(known) > 0) max(known) else NA_integer_

    detail <- c(
      if (length(cv_ids) > 0 && is.finite(n_folds) && n_folds > 1) {

        paste0(length(cv_ids), " of ", n_folds, " folds")

      },
      if (any(records$scope[i] %in% "test set")) "test set",
      if (length(totals) > 1) "numbers vary"
    )

    format_condition(records$cause[shown], records$where[shown], detail)

  }, character(1), USE.NAMES = FALSE)

  tibble::tibble(
    line   = lines,
    type   = vapply(groups, function(i) {
      types <- records$type[i]
      if (all(types == "note")) "note" else types[types != "note"][1]
    }, character(1), USE.NAMES = FALSE),
    class  = vapply(groups, function(i) first_known(records$class[i]), character(1), USE.NAMES = FALSE),
    n      = vapply(groups, function(i) sum(records$n[i]), integer(1), USE.NAMES = FALSE),
    pinned = vapply(groups, function(i) any(records$pinned[i]), logical(1), USE.NAMES = FALSE)
  )

}

#' The first value that is not `NA`
#'
#' @param x Character.
#' @return Character(1): the first element of `x` that is not `NA`, or `NA`.
#' @keywords internal
#' @noRd
first_known <- function(x) {

  known <- x[!is.na(x)]

  if (length(known) > 0) known[[1]] else NA_character_

}

#' The warnings a config reports
#'
#' @description
#' One line per distinct message: the package's own notices first, then the
#' `max_shown` messages that arrived most often, then one line counting the
#' rest. A message carrying a value that differs per fold or per grid point
#' would otherwise fill the list, and a config's warnings are read in a
#' console tree and a results table.
#'
#' @param records Records shaped like [new_warning_log()]'s.
#' @param max_shown Integer. Distinct messages to show besides the notices.
#' @return Character, or `NULL` when there are no warnings.
#' @keywords internal
#' @noRd
render_warning_log <- function(records, max_shown = 5L) {

  lines <- summarise_warning_records(records)

  if (nrow(lines) == 0) return(NULL)

  notices <- lines$line[lines$pinned]
  rest    <- lines[!lines$pinned, , drop = FALSE]
  rest    <- rest$line[order(-rest$n, seq_len(nrow(rest)))]
  n_more  <- length(rest) - max_shown

  c(
    notices,
    utils::head(rest, max_shown),
    if (n_more > 0) {

      paste0(n_more, " more distinct warning", if (n_more > 1) "s", " not shown.")

    }
  )

}

## ---------------------------------------------------------------------------
## tune_note_messages
## ---------------------------------------------------------------------------

#' Distinct notes of one type from a tune result, as readable lines
#'
#' @description
#' tune catches the errors and warnings raised inside `tune_grid()`,
#' `tune_bayes()`, `fit_resamples()` and `last_fit()` and stores them in the
#' result's `.notes` column instead of signaling them, so a capture site
#' that only watches for conditions never sees them. A model fit that fails
#' or warns inside tuning, or a recipe step inside `last_fit()` (each fold's
#' recipe is prepped before tuning, [prep_fold_entry()]), leaves its only trace
#' there. This
#' reads the notes back through [condition_summary()] and returns one line
#' per distinct message (see [summarise_warning_records()]), most frequent
#' first, each saying how many folds raised it (`"3 of 5 folds"`) when the
#' result has more than one.
#'
#' tune 2.1.0 stores a warning note as the warning's raw `$message` field,
#' not its rendered message. A warning whose own message is empty, with the
#' text in a parent or body (an rlang wrapper around another warning),
#' arrives as `""` and reads as `"no message"`. That text is lost before
#' horizons sees it and cannot be recovered here. Error notes are stored
#' rendered and keep their text.
#'
#' @param tune_results A `tune_results` object (or anything
#'   `tune::collect_notes()` reads).
#' @param type Character. Note types to keep: `"error"`, `"warning"`, or both.
#'
#' @return Character vector, empty when there are no notes of that type or
#'   the notes cannot be read.
#' @keywords internal
#' @noRd
tune_note_messages <- function(tune_results, type = "warning") {

  lines <- summarise_warning_records(tune_note_records(tune_results, type))

  lines$line[order(-lines$n, seq_len(nrow(lines)))]

}

#' The cause to append when every model in a tune result failed
#'
#' @param tune_results A `tune_results` object whose models all failed.
#' @return Character(1): the most frequent distinct error note, plus a count
#'   of the other distinct errors when there are any; `NULL` when the result
#'   carries no error notes.
#' @keywords internal
#' @noRd
tune_failure_cause <- function(tune_results) {

  causes <- tune_note_messages(tune_results, type = "error")

  if (length(causes) == 0) return(NULL)

  n_other <- length(causes) - 1L

  if (n_other == 0) return(causes[1])

  paste0(causes[1], ", plus ", n_other, " other distinct error",
         if (n_other > 1) "s")

}

#' Fail a unit on what a tune call kept as text
#'
#' @description
#' tune catches every error raised inside its resampling and returns, so a
#' failure there reaches the unit only as notes and an unclassed warning. Run
#' after each tune call, inside the call's step:
#'
#' * A recipe step that failed inside tune (an error note at a preprocessor
#'   location) is reproduced outside it, when `recipe` is given, by prepping
#'   the recipe once on the training part: the step's error then ends the
#'   unit with its own class, or propagates for the kinds no unit contains.
#'   Only `last_fit()` preps a recipe inside tune, each fold's being prepped
#'   before tuning ([prep_fold_entry()]). Prepping only on failure costs a run that
#'   does not fail nothing, where a prep with feature selection can take
#'   minutes.
#' * An isolated fit whose process died, an error note starting with
#'   `PROCESS_DIED` ([abort_process_died()]), ends the unit with
#'   `horizons_error_process_died`, whatever fold or candidate it was: the
#'   configuration or member fails, as a process's death is its own failure.
#' * A result in which every model failed ([tune::.is_cataclysmic()]) ends the
#'   unit: `failure` and the most frequent error note are its message, and it
#'   carries the trace tune kept for the first error (tune keeps one for an
#'   engine's error and none for a recipe step's).
#' * Under `debug` any error note ends the unit the same way, so the first
#'   failure inside tune stops the call.
#'
#' @param results A tune result.
#' @param failure Character(1). What a result in which every model failed
#'   means, e.g. `"all models failed during CV"`; `NULL` when the caller falls
#'   back instead (the Bayesian search).
#' @param recipe The unit's untrained recipe, to reproduce a step's failure;
#'   `NULL` when it was prepped before tuning.
#' @param debug Logical(1).
#' @param call The frame the failure reports.
#' @return `NULL`, invisibly; aborts with class `horizons_error_run`.
#' @keywords internal
#' @noRd
check_tune_result <- function(results,
                              failure,
                              recipe = NULL,
                              debug  = FALSE,
                              call   = rlang::caller_env()) {

  notes  <- tune::collect_notes(results)
  errors <- notes[notes$type %in% "error", , drop = FALSE]

  ## A recipe step that failed inside tune, reproduced outside it --------------

  ### A preprocessor location without a model part is the recipe's prep, or
  ### its bake of the assessment rows ("(prediction data)").
  step_failed <- any(grepl("^preprocessor [0-9]+/[0-9]+( \\(prediction data\\))?$",
                           errors[["location"]]))

  ### The reproduction is not the model returned, so a selection step's
  ### warnings from it are not taken (one recipe, the final fit's).
  if (!is.null(recipe) && step_failed) {
    unit_step("prep", quiet_selection_warnings(recipes::prep(recipe)))
  }

  ## A fit's own process that died ----------------------------------------------

  ### An isolated fit whose process ended without its result
  ### (abort_process_died()) fails the unit whatever fold or candidate it
  ### was, since the fold rule would otherwise leave only that candidate out
  ### and the unit could succeed on what remained. tune kept the error as
  ### text, which starts with PROCESS_DIED.
  died <- errors[["note"]][grepl(PROCESS_DIED, errors[["note"]], fixed = TRUE)]

  if (length(died) > 0) abort_process_died_in_tune(died[1], call = call)

  ## Every model failed, or, under debug, any did ---------------------------------

  every_model <- !is.null(failure) && tune::.is_cataclysmic(results)

  if (!every_model && !(debug && nrow(errors) > 0)) return(invisible(NULL))

  abort_tune_failure(results, if (every_model) failure else "a fit failed inside tune",
                     call = call)

}

#' Abort a unit because an isolated fit's process died inside tune
#'
#' @param note Character(1). tune's note: the text of the
#'   `horizons_error_process_died` raised inside the fit.
#' @param call The frame the failure reports.
#' @return Does not return; aborts with class `horizons_error_process_died`
#'   (kind `run`), the note as its message, as raised.
#' @keywords internal
#' @noRd
abort_process_died_in_tune <- function(note, call = rlang::caller_env()) {

  cause <- condition_summary(note)

  abort_horizons("{cause}", kind = "run", class = "horizons_error_process_died", call = call)

}

#' Abort a unit on a failure tune kept as text
#'
#' @param results A tune result.
#' @param what Character(1). What failed, e.g. `"all models failed during
#'   CV"`.
#' @param call The frame the failure reports.
#' @return Does not return; aborts with class `horizons_error_run`, the most
#'   frequent error note as the cause, and the trace tune kept for the first
#'   error note that has one.
#' @keywords internal
#' @noRd
abort_tune_failure <- function(results, what, call = rlang::caller_env()) {

  notes  <- tune::collect_notes(results)
  errors <- notes[notes$type %in% "error", , drop = FALSE]
  cause  <- tune_failure_cause(results)

  abort_horizons(
    if (is.null(cause)) "{what}" else "{what} \u2014 {cause}",
    kind  = "run",
    trace = Find(Negate(is.null), errors[["trace"]]),
    call  = call
  )

}

## ---------------------------------------------------------------------------
## The fold rule (#101): only candidates scored on every fold are compared
## ---------------------------------------------------------------------------
## tune averages a candidate's metric over the folds it was scored on, so a
## candidate that failed on one fold is compared with the others on the folds
## that survived, which is a different and easier test. A candidate missing a
## fold is left out instead, as scikit-learn leaves out one whose mean is NaN.
## A model that fails on a fold for every candidate leaves its configuration
## none to choose from, so it fails. (A recipe step that fails on a fold
## fails the fold's prep, in the unit, before tune runs.) The folds are
## counted on the metric that does the choosing: a candidate scored on every
## fold can still lack ccc on one whose predictions were constant, and
## tune would compare it on the folds that have it. A value that is not
## finite is no value (rsq_trad is -Inf on a fold whose measured values are
## all the same), so a mean is always over finite values.

#' A metric's mean and standard error over the folds
#'
#' @description
#' One row per group of per-fold estimates: the mean over the folds with a
#' value, its standard error (`sd / sqrt(n)`, as tune's), and `n`, the
#' distinct resamples with a value. A value that is not finite counts as
#' none, as `NA` does: the fold was not scored. Both verbs summarize their
#' folds through it: `evaluate()` a tune result's ([config_metrics()]),
#' `fit()` a member's out-of-fold predictions scored fold by fold.
#'
#' @param per_fold Data frame with `.metric`, `.estimate` and the resample's
#'   `id` (and `id2` for repeated folds), one row per fold and metric.
#' @param by Character. The columns a group is keyed by.
#' @return Tibble with the `by` columns, `mean` (`NA` when no fold has a
#'   value), `std_err` (`NA` below two) and `n`.
#' @keywords internal
#' @noRd
summarise_folds <- function(per_fold, by) {

  resample <- resample_ids(per_fold)
  scored   <- is.finite(per_fold$.estimate)
  groups   <- split(seq_len(nrow(per_fold)), unname(as.list(per_fold[by])), drop = TRUE)

  out <- lapply(by, function(col) {
    vapply(groups, function(i) as.character(per_fold[[col]][i[1]]), character(1), USE.NAMES = FALSE)
  })
  names(out) <- by

  estimates <- lapply(groups, function(i) per_fold$.estimate[i][scored[i]])

  tibble::as_tibble(c(out, list(
    mean    = vapply(estimates, function(e) if (length(e) > 0) mean(e) else NA_real_,
                     numeric(1), USE.NAMES = FALSE),
    std_err = vapply(estimates, function(e) {
      if (length(e) > 1) stats::sd(e) / sqrt(length(e)) else NA_real_
    }, numeric(1), USE.NAMES = FALSE),
    n       = vapply(groups, function(i) length(unique(resample[i][scored[i]])), integer(1),
                     USE.NAMES = FALSE)
  )))

}

#' Each candidate's metrics over its own folds
#'
#' @description
#' `tune::collect_metrics()` pools the folds of candidates with equal
#' hyperparameters, so a Bayesian iteration that proposes a grid point again
#' reports both on twice the folds. Read from the per-fold metrics instead
#' ([summarise_folds()]), each `.config` is counted on the resamples it was
#' scored on, and its mean is its own.
#'
#' @param results A tune result (grid or Bayesian).
#' @return Tibble with one row per `.config` and metric: `.config`,
#'   `.metric`, `mean` (over the folds with a value; `NA` when none has one),
#'   `std_err` and `n` (the distinct resamples with a value).
#' @keywords internal
#' @noRd
config_metrics <- function(results) {

  summarise_folds(tune::collect_metrics(results, summarize = FALSE), c(".config", ".metric"))

}

#' Keep a cross-validated mean only where it covers every fold
#'
#' @description
#' The rule both verbs rank and report by: a mean over fewer folds than were
#' drawn (a correlation undefined on a fold whose predictions were constant,
#' say) would compare unlike quantities, so it is `NA`, and so is its
#' standard error.
#'
#' @param summary From [summarise_folds()].
#' @param n_folds Integer(1). The folds drawn.
#' @return `summary`, with `mean` and `std_err` `NA` where `n` is not
#'   `n_folds`.
#' @keywords internal
#' @noRd
over_every_fold <- function(summary, n_folds) {

  short <- is.na(summary$n) | summary$n != as.integer(n_folds)

  summary$mean[short]    <- NA_real_
  summary$std_err[short] <- NA_real_

  summary

}

#' The cross-validated rows of a configuration's `metrics`
#'
#' @description
#' Each metric's mean at the chosen hyperparameters, over that candidate's
#' own folds ([config_metrics()]), with its standard error: the values
#' `evaluate()` and `fit()` rank on. A mean over fewer folds than `n_folds`
#' (a `ccc` undefined on a fold whose predictions were constant, say), or
#' one that is not finite, is `NA`, and so is its standard error, so every
#' value ranked covers every fold; so is every value when there is nothing
#' to look up. A failure to read the metrics is the configuration's failure.
#'
#' @param tune_results A `tune_results` object (grid or Bayesian).
#' @param best_params One-row tibble of the chosen hyperparameters, carrying
#'   `.config`.
#' @param n_folds Integer or `NULL`. The folds drawn; `NULL` keeps a mean
#'   over any number of them.
#' @param metrics Metric names, in order. Default every metric of `METRICS`.
#' @return Tibble with one row per metric: `.metric`, `.estimate` and
#'   `std_err`.
#' @keywords internal
#' @noRd
cv_metric_rows <- function(tune_results, best_params, n_folds = NULL, metrics = names(METRICS)) {

  out <- tibble::tibble(.metric = metrics, .estimate = NA_real_, std_err = NA_real_)

  usable <- !is.null(tune_results) && !is.null(best_params) &&
    ".config" %in% names(best_params) && nrow(best_params) >= 1

  if (!usable) return(out)

  panel <- config_metrics(tune_results)
  panel <- panel[panel$.config == best_params$.config[[1]], , drop = FALSE]

  if (!is.null(n_folds)) panel <- over_every_fold(panel, n_folds)

  at   <- match(metrics, panel$.metric)
  keep <- !is.na(at) & is.finite(panel$mean[at])

  out$.estimate[keep] <- panel$mean[at[keep]]
  out$std_err[keep]   <- panel$std_err[at[keep]]

  out

}

#' The row's line on cross-validated metrics left NA
#'
#' @param metrics Character. The metrics whose cross-validated mean is `NA`.
#' @param n_metrics Integer(1). How many there are in all.
#' @return Character(1), or `NULL` when none is `NA`.
#' @keywords internal
#' @noRd
cv_na_line <- function(metrics, n_metrics) {

  if (length(metrics) == 0) return(NULL)

  if (length(metrics) == n_metrics) {
    return("CV metrics at the selected hyperparameters could not be recovered; cv_* columns are NA.")
  }

  one   <- length(metrics) == 1L
  named <- if (one) metrics else {
    paste0(paste(utils::head(metrics, -1), collapse = ", "), " and ", utils::tail(metrics, 1))
  }

  paste0("Cross-validated ", named, if (one) " is" else " are",
         " NA: ", if (one) "it" else "they", " could not be computed on every fold, and a",
         " cross-validated mean is kept only over every fold.")

}

#' The candidates of a tune result scored on every fold
#'
#' @param results A tune result (grid or Bayesian).
#' @param metric Character(1). The metric the candidates are compared on,
#'   whose finite value each needs on every fold ([summarise_folds()]).
#'   `rmse` is `NA` on a fold only when the fit made no predictions there, so
#'   counted on it the question is only whether each fold was scored; `ccc`
#'   is also undefined on a fold whose predictions were constant, and
#'   `rsq_trad` is `-Inf` on one whose measured values are all the same.
#' @param n_folds Integer(1). The folds drawn.
#' @return Character: their `.config`s.
#' @keywords internal
#' @noRd
complete_configs <- function(results, metric, n_folds) {

  panel <- config_metrics(results)

  panel$.config[panel$.metric == metric & panel$n == n_folds]

}

#' The fold rule's words for a candidate without a metric on every fold
#'
#' @description
#' The messages name the metric, whichever it is, and say why for the
#' metrics that can be undefined on a fold the fit made predictions on:
#' `ccc`, `rsq_trad` and `rrmse`. `rmse` is missing on a fold when the fit
#' made no predictions there, which needs no reason, and is not finite on
#' one where a back-transformed prediction overflowed ([overflowed()]), as
#' `rrmse` and `mae` then are: for those three the words name the overflow.
#'
#' @param metric Character(1). The metric the candidates are compared on.
#' @param overflowed Logical(1). Whether a candidate the words are about has
#'   an infinite `rmse` on a fold ([overflowed()]).
#' @return List with `scored` (`"scored on every fold by <metric>"`) and
#'   `why` (Character(1), or `NULL`).
#' @keywords internal
#' @noRd
fold_rule_words <- function(metric, overflowed = FALSE) {

  list(
    scored = paste0("scored on every fold by ", metric),
    why    = if (overflowed && metric %in% c("rmse", "rrmse", "mae")) {
      paste0(metric, " is not finite on a fold where a back-transformed prediction overflowed")
    } else {
      switch(metric,
        ccc      = "ccc is undefined on a fold whose predictions or measured values are all the same",
        rsq_trad = "rsq_trad is undefined on a fold whose measured values are all the same",
        rrmse    = "rrmse is undefined on a fold whose measured values average 0"
      )
    }
  )

}

#' Whether a candidate's back-transformed prediction overflowed on a fold
#'
#' @description
#' The measured values are finite, so `rmse` is infinite on a fold only where
#' a prediction is: a log or square-root back-transform overflowed, which a
#' finite upper `outcome_range` prevents by clamping it. A fold the fit made
#' no predictions on has `rmse` `NA` instead, which is not this.
#'
#' @param per_fold `tune::collect_metrics(summarize = FALSE)`'s table.
#' @param configs Character: the `.config`s of the candidates to look at.
#' @return Logical(1).
#' @keywords internal
#' @noRd
overflowed <- function(per_fold, configs) {

  any(is.infinite(per_fold$.estimate[per_fold$.metric == "rmse" & per_fold$.config %in% configs]))

}

#' Fail a unit whose candidates none has the metric on every fold
#'
#' @description
#' The fold rule (#101) read under the metric that chooses: with no
#' candidate to choose from, the configuration, member or meta-learner
#' fails, with tune's cause when it kept one, rather than falling back to
#' another metric.
#'
#' @param results The tune result.
#' @param metric Character(1). The metric the candidates are compared on.
#' @param what Character(1). The candidates, e.g. `"grid candidate"`.
#' @param call The frame the failure reports.
#' @return Does not return; aborts as [abort_tune_failure()] does.
#' @keywords internal
#' @noRd
abort_none_complete <- function(results, metric, what, call = rlang::caller_env()) {

  per_fold <- tune::collect_metrics(results, summarize = FALSE)
  words    <- fold_rule_words(metric, overflowed(per_fold, per_fold$.config))

  abort_tune_failure(results,
                     paste0("no ", what, " was ", words$scored, if (!is.null(words$why)) paste0(": ", words$why)),
                     call = call)

}

#' The candidates scored on every fold, best first
#'
#' @description
#' tune's own order and tie rule, as `tune::select_best()` applies them
#' (`tune::show_best()` with every candidate), restricted to the candidates
#' with `metric` on every fold ([complete_configs()]). Under `debug` a
#' candidate a fit made no predictions for on some fold (`rmse` `NA`
#' there) stops the call rather than being left out, since leaving it out
#' is containment. A candidate that lacks `metric` on a fold it was scored
#' on (`ccc` on a fold whose predictions are constant), or whose `rmse` is
#' not finite there (a back-transformed prediction overflowed), is left out
#' under `debug` too: that is the fold rule, not a failure, and there is no
#' error to show.
#'
#' @param results A tune result (grid or Bayesian).
#' @param metric Character(1). The metric to order by, in its own direction,
#'   and to count the folds on.
#' @param n_folds Integer(1). The folds drawn.
#' @param debug Logical(1).
#' @return `tune::show_best()`'s rows, possibly none.
#' @keywords internal
#' @noRd
rank_complete <- function(results, metric, n_folds, debug = FALSE) {

  if (debug) {

    ## Each candidate's folds with an rmse at all, finite or not
    per_fold  <- tune::collect_metrics(results, summarize = FALSE)
    has_rmse  <- per_fold$.metric == "rmse" & !is.na(per_fold$.estimate)
    folds     <- split(resample_ids(per_fold)[has_rmse], per_fold$.config[has_rmse])
    predicted <- names(folds)[lengths(lapply(folds, unique)) == n_folds]

    if (!all(unique(per_fold$.config) %in% predicted)) {

      abort_tune_failure(results, paste0("a candidate was not ", fold_rule_words("rmse")$scored))

    }

  }

  complete <- complete_configs(results, metric, n_folds)

  ### show_best() errors when no candidate has the metric on any fold, so
  ### with none complete the callers get no rows, and fail naming the metric
  if (length(complete) == 0) return(tune::collect_metrics(results)[0, , drop = FALSE])

  ranked <- tune::show_best(results, metric = metric, n = Inf)

  ranked[ranked$.config %in% complete, , drop = FALSE]

}

#' The best hyperparameters among the candidates scored on every fold
#'
#' @description
#' What `tune::select_best()` returns, chosen by [rank_complete()]: the
#' hyperparameters and `.config` of the first candidate.
#'
#' @inheritParams rank_complete
#' @return One-row tibble, or zero rows when no candidate was scored on every
#'   fold.
#' @keywords internal
#' @noRd
select_complete <- function(results, metric, n_folds, debug = FALSE) {

  ranked <- rank_complete(results, metric, n_folds, debug)

  utils::head(ranked[, c(tune::.get_tune_parameter_names(results), ".config"), drop = FALSE], 1)

}

#' The row's note on candidates left out for a missing fold
#'
#' @description
#' tune keeps no metrics for a candidate that failed on every fold, so the
#' result alone cannot count it: the grid's candidates the result does not
#' hold are counted from the grid's size, and the Bayesian search's from
#' `n_dropped`.
#'
#' @param results The tune result the hyperparameters were chosen from.
#' @param metric Character(1). The metric they were chosen by, which the
#'   folds are counted on and the note names ([fold_rule_words()]).
#' @param n_folds Integer(1). The folds drawn.
#' @param n_grid Integer(1). The candidates in the grid `tune_grid()` ran.
#' @param n_dropped Integer(1). Candidates the Bayesian search proposed and
#'   tune dropped, scored on no fold, which `results` does not hold.
#' @return Character(1), or `NULL` when every candidate was scored on every
#'   fold.
#' @keywords internal
#' @noRd
incomplete_note <- function(results, metric, n_folds, n_grid, n_dropped = 0L) {

  scored <- config_metrics(results)$.config
  all    <- unique(scored)

  ### A Bayesian result holds its initial grid as iteration 0.
  per_fold <- tune::collect_metrics(results, summarize = FALSE)
  in_grid  <- if (".iter" %in% names(per_fold)) {
    unique(per_fold$.config[per_fold$.iter == 0L])
  } else {
    all
  }
  n_unscored <- max(as.integer(n_grid) - length(in_grid), 0L) + n_dropped

  left_out <- setdiff(all, complete_configs(results, metric, n_folds))
  n_out    <- length(left_out) + n_unscored
  n_all    <- length(all) + n_unscored

  if (n_out == 0) return(NULL)

  cause <- tune_failure_cause(results)
  words <- fold_rule_words(metric, overflowed(per_fold, left_out))

  paste0(n_out, " of ", n_all, " candidate", if (n_all != 1) "s",
         if (n_out == 1) " was" else " were",
         " left out of the choice of hyperparameters, not being ", words$scored,
         if (!is.null(words$why)) paste0(" (", words$why, ")"),
         if (!is.null(cause)) paste0(": ", cause), ".")

}
