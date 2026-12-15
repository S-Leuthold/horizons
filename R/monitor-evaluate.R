#' Monitor a Running Parallel Evaluation
#'
#' @description
#' Displays progress for a parallel `evaluate()` run by reading checkpoint
#' files from the output directory. Run this from a separate R session while
#' `evaluate()` is running.
#'
#' The monitor reads the checkpoints through the same helpers and gates as
#' `evaluate()`: the per-config files under `checkpoints/`. A configuration
#' is neither counted nor ranked unless `evaluate()` would resume it: its
#' file must be in this version's checkpoint format, record and match the
#' training-data fingerprint and the tuning settings of the run's scoring
#' record in `eval_manifest.rds` (which `evaluate()` writes at the start of
#' each run), be scored under the current scoring schema, and belong to a
#' config in the manifest's grid. Refused checkpoints and unreadable files
#' are shown, not hidden.
#' A manifest written by another version of horizons is refused;
#' `evaluate()` rewrites it when a run starts in the directory.
#'
#' The ETA counts each config by the time it is expected to take (the
#' estimate a parallel run starts the longest first by: the seconds its
#' model and feature selection took on a measured grid, scaled to the run's
#' rows), not as one, since configs differ in length by orders of
#' magnitude. The rate and the ETA count only the configs this run has
#' finished since it started: on a resumed run, those it resumed from
#' checkpoints count towards the progress but not as its work.
#'
#' @param output_dir Character. Path to the output directory given to
#'   `evaluate()` as `control_horizons(output_dir = )`.
#' @param watch Logical. If TRUE, continuously poll for updates. Default FALSE
#'   (single snapshot).
#' @param interval Numeric. Seconds between polls when `watch = TRUE`.
#'   Default 10.
#'
#' @return Invisibly returns a list with completion stats (n_complete,
#'   n_total, rate in configs this run finished per hour, eta weighted by
#'   each config's expected time, best_config, best_metric), `ignored` (the number of
#'   checkpoints refused, by reason: `earlier_format` and `later_format`
#'   (written by an earlier or a later version of horizons, in another
#'   checkpoint format), `other_data`, `other_settings`, `earlier_schema`
#'   (another scoring schema, or recording less than the manifest),
#'   `not_in_grid`) and `unreadable` (checkpoint files that could not be
#'   read, relative to `output_dir`).
#'
#' @export
monitor_evaluate <- function(output_dir, watch = FALSE, interval = 10) {

  check_arg(rlang::check_string, output_dir)

  if (!dir.exists(output_dir)) {

    abort_horizons(c(
      "{.arg output_dir} must be a directory an {.fn evaluate} run writes to.",
      "x" = "{.path {output_dir}} does not exist.",
      "i" = "Pass the directory given to {.code control_horizons(output_dir = )}."
    ), kind = "input")

  }

  manifest <- .read_monitor_manifest(output_dir)

  if (watch) {

    on.exit(cat("\nMonitor stopped.\n"))

    repeat {

      ## Re-read on every poll: evaluate() rewrites the manifest at the start
      ## of each run, and a re-run with other settings or data would
      ## otherwise be gated against the first run's, showing 0 complete
      ## forever.
      manifest <- .read_monitor_manifest(output_dir)
      stats    <- .monitor_snapshot(manifest, output_dir)
      .render_monitor(stats, manifest)

      if (stats$n_complete >= manifest$n_total) {

        cat("\nAll configs complete!\n")
        return(invisible(stats))

      }

      Sys.sleep(interval)

    }

  } else {

    stats <- .monitor_snapshot(manifest, output_dir)
    .render_monitor(stats, manifest)
    invisible(stats)

  }

}


## -------------------------------------------------------------------------
## Internal helpers
## -------------------------------------------------------------------------


#' Read the run manifest evaluate() writes
#'
#' @description
#' Re-read on every poll in watch mode, so its refusals report as
#' `monitor_evaluate()`: the directory is the user's argument, and the
#' manifest the state it has to hold.
#'
#' @param output_dir The directory `monitor_evaluate()` was given.
#' @param call The frame a refusal reports: `monitor_evaluate()`'s.
#' @noRd
.read_monitor_manifest <- function(output_dir, call = rlang::caller_env()) {

  manifest_path <- file.path(output_dir, "eval_manifest.rds")

  if (!file.exists(manifest_path)) {

    abort_horizons(c(
      "No {.file eval_manifest.rds} in {.path {output_dir}}.",
      "i" = "{.fn evaluate} writes it when a run with {.arg output_dir} starts; has the run started?"
    ), kind = "input", call = call)

  }

  manifest <- readRDS(manifest_path)

  ## The gate below reads this schema's fields. evaluate() rewrites the
  ## manifest at the start of every run, so one of another schema is from a
  ## run by another version of horizons.
  if (!identical(manifest$schema_version, EVAL_MANIFEST_SCHEMA)) {

    abort_horizons(c(
      "The {.file eval_manifest.rds} in {.path {output_dir}} was written by another version of horizons.",
      "i" = "{.fn evaluate} rewrites it when a run starts in this directory; monitor that run."
    ), kind = "validation", call = call)

  }

  manifest

}


#' Read checkpoint directory and compute stats
#' @noRd
.monitor_snapshot <- function(manifest, output_dir) {

  ## -------------------------------------------------------------------------
  ## Read and gate the store as evaluate() does
  ## -------------------------------------------------------------------------
  ## The expected scoring record comes from the manifest, which evaluate()
  ## writes after its own gate has passed.

  store <- read_checkpoint_store(output_dir)
  gated <- gate_checkpoints(store$files, manifest$scoring, manifest$config_ids)

  verdicts <- vapply(gated$refused, `[[`, character(1), "verdict")

  ignored <- c(
    earlier_format = gated$n_earlier_format,
    later_format   = gated$n_later_format,
    other_data     = sum(verdicts == "data_mismatch"),
    other_settings = sum(verdicts == "settings_mismatch"),
    earlier_schema = gated$n_foreign,
    not_in_grid    = gated$n_not_in_grid
  )

  ## The progress counts every configuration kept, the resumed ones included; the
  ## rate and the ETA count only the configurations this run finished, the
  ## ones it set out to evaluate, since the elapsed time is this run's: on a
  ## resumed run the checkpoints from before it would otherwise read as work
  ## done in minutes
  n_complete <- length(gated$kept)
  this_run   <- intersect(names(gated$kept), manifest$pending_ids)
  elapsed    <- as.numeric(difftime(Sys.time(), manifest$start_time,
                                     units = "hours"))
  rate       <- if (elapsed > 0) length(this_run) / elapsed else NA_real_

  ## The ETA weights each configuration by its expected cost, since their
  ## lengths differ by orders of magnitude: counted alone, the few long
  ## configurations the configs axis starts first would put every one left
  ## at their length
  cost      <- stats::setNames(manifest$config_cost, manifest$config_ids)
  cost_done <- sum(cost[this_run])
  cost_left <- sum(cost) - sum(cost[names(gated$kept)])

  eta <- if (!is.na(rate) && rate > 0) {
    hrs <- cost_left * elapsed / cost_done
    if (hrs < 1) paste0(round(hrs * 60), " min") else paste0(round(hrs, 1), " hr")
  } else {
    NA_character_
  }

  pct <- round(100 * n_complete / manifest$n_total, 1)

  ## Find best so far, by the SAME rule evaluate() will use:
  ## ranking_candidates() (the successes, or the configurations whose search
  ## was skipped when none succeeded), ranked on the cross-validated metric
  ## through rank_configs_by_cv() with its config_id tie-break. When no
  ## candidate has a cross-validated value, evaluate() ranks none either.
  best_config <- NA_character_
  best_metric <- NA_real_
  metric_name <- manifest$metric

  if (length(gated$kept) > 0) {

    tables <- bind_slices(lapply(unname(gated$kept), function(k) k$file$slice), "evaluation")
    ranked <- rank_configs_by_cv(ranking_candidates(ranking_frame(tables, metric_name))$rows, metric_name)

    if (nrow(ranked) > 0) {

      best_config <- ranked$config_id[1]
      best_metric <- ranked$value[1]

    }

  }

  ## Recent completions (last 5), among the files that passed the gate.
  recent <- character(0)

  mtimes <- file.mtime(vapply(gated$kept, `[[`, character(1), "path"))

  for (k in utils::head(gated$kept[order(mtimes, decreasing = TRUE)], 5)) {

    slice <- k$file$slice
    value <- unname(metric_values(slice, "cv", metric_name))

    ## The cross-validated value evaluate() ranks on (#50)
    metric_val <- if (!is.na(value)) {
      paste0(metric_label(metric_name), " = ", round(value, 3))
    } else {
      slice$results$status
    }
    recent <- c(recent, paste0(slice$results$config_id, " ", metric_val))

  }

  list(
    n_complete  = n_complete,
    n_total     = manifest$n_total,
    pct         = pct,
    rate        = rate,
    eta         = eta,
    best_config = best_config,
    best_metric = best_metric,
    recent      = recent,
    ignored     = ignored,
    unreadable  = names(store$unreadable)
  )

}


#' Render monitor output to console
#' @noRd
.render_monitor <- function(stats, manifest) {

  cat("\014")
  cat(paste0(paste(rep("\u2500", 50), collapse = ""), "\n"))
  cat(paste0("  evaluate() monitor \u2014 ", format(Sys.time(), "%H:%M:%S"), "\n"))

  ## A parallel run's plan line, as the tree printed it as the run began,
  ## from its layout on the user's daemons (`workers` is how many) and
  ## whether they had the dispatcher
  units <- length(manifest$pending_ids)

  cat(paste0("  Parallel:  ",
             if (units == 0L) {
               "none left to run"
             } else if (is.null(manifest$layout)) {
               "none (sequential)"
             } else {
               sub("^Parallel: ", "", parallel_plan_line(manifest$layout, manifest$workers, units, manifest$cv_folds,
                                                         no_dispatcher = isTRUE(manifest$no_dispatcher),
                                                         unit = "configuration"))
             },
             "\n"))

  ## Which rows this directory is scoring. Without it, two runs pointed at
  ## one output_dir are indistinguishable in the monitor.
  data     <- manifest$scoring$data
  settings <- manifest$scoring$settings

  cat(paste0("  Data:      ", data$data_n_rows, " training and ", data$test_n_rows, " test rows of ",
             data$data_fields$outcome, ", hash ",
             substr(data$data_hash, 1, 12), "\n"))

  cat(paste0("  Settings:  ",
             paste0(names(settings), " = ",
                    vapply(settings, format_setting_value,
                           character(1)),
                    collapse = ", "),
             "\n"))

  cat(paste0(paste(rep("\u2500", 50), collapse = ""), "\n\n"))

  cat(paste0("  Progress:  ", stats$n_complete, " / ", stats$n_total,
             " (", stats$pct, "%)\n"))

  ## Checkpoints evaluate() would not resume, so they are not in the
  ## progress count.
  if (sum(stats$ignored) > 0) {

    reasons <- c(earlier_format = "earlier checkpoint format",
                 later_format   = "later checkpoint format",
                 other_data     = "other data",
                 other_settings = "other tuning settings",
                 earlier_schema = "earlier schema",
                 not_in_grid    = "config not in this grid")
    shown   <- stats$ignored[stats$ignored > 0]

    cat(paste0("  Ignored:   ", sum(stats$ignored), " checkpoint",
               if (sum(stats$ignored) != 1) "s" else "", " (",
               paste0(shown, " ", reasons[names(shown)], collapse = ", "),
               ")\n"))

  }

  if (length(stats$unreadable) > 0) {

    cat(paste0("  Unreadable: ", paste(stats$unreadable, collapse = ", "),
               "\n"))

  }

  if (!is.na(stats$rate)) {

    cat(paste0("  Rate:      ", round(stats$rate, 1), " models/hr\n"))

  }

  if (!is.na(stats$eta)) {

    cat(paste0("  ETA:       ", stats$eta, "\n"))

  }

  if (!is.na(stats$best_config)) {

    cat(paste0("  Best:      ", stats$best_config, " \u2014 ",
               metric_label(manifest$metric), " = ",
               round(stats$best_metric, 3), "\n"))

  }

  if (length(stats$recent) > 0) {

    cat(paste0("\n  Recent completions:\n"))

    for (r in stats$recent) {
      cat(paste0("    \u2022 ", r, "\n"))
    }

  }

  cat(paste0("\n", paste(rep("\u2500", 50), collapse = ""), "\n"))

}
