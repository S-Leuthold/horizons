## ---------------------------------------------------------------------------
## Parallelism helpers: the width rule, the daemons, the window that
## dispatches configurations, thread pinning
## ---------------------------------------------------------------------------
##
## The rule these implement: the user owns the mirai daemons and sets how a
## run is laid out across them (control_horizons(workers_per_config = ,
## optimize_order = )); the package arranges the work as asked. horizons
## never sets, resizes or resets the user's daemons. It calls
## mirai::daemons() in one bracket only, inside a configuration's or a
## member's task on one of them: start_inner_daemons() sets the inner daemons
## its folds run on when the width is more than one and less than the
## daemons, on that daemon's own default profile, which no other process
## sees (and resets them itself when they do not connect), and
## run_on_inner_daemons() resets them as the task ends. It never uses
## with(daemons()), with_daemons() or local_daemons(), whose scope would send
## tune's own tasks to another profile. It reads the pool with mirai::info()
## by name, never status(), and every call on the pool names
## `.compute = NULL`, the current profile, which is the one tune reads.

## ---------------------------------------------------------------------------
## resolve_parallel_axis
## ---------------------------------------------------------------------------

#' Resolve how a run is laid out across the daemons
#'
#' @description
#' Pure function from the width asked for and the daemons connected to the
#' concrete dispatch decision. It never reads the daemons, so it is
#' unit-testable with no backend and no installed build.
#'
#' The width is `workers_per_config` clamped to the daemons, `n`. Below `n`
#' each configuration (or `fit()` member) is one task on a daemon, the
#' configs axis, and its folds run on that many workers: tune runs them in
#' the task when the width is 1, and on that many inner daemons its task
#' starts on its own daemon otherwise (`run_on_inner_daemons()`). At `n`
#' configurations run one at a time in the session, the resamples axis, and
#' tune sends each one's folds to the daemons directly, so no extra process
#' starts and nothing is packed onto one machine. The internal names
#' `"configs"` and `"resamples"` are the two code paths'.
#'
#' @param workers_per_config A whole number of at least 1, as
#'   `control_horizons()` checked it.
#' @param allow_par Logical. `FALSE` short-circuits to sequential.
#' @param n_daemons Integer. The daemons connected when the run starts, at
#'   least 2 when `allow_par` is `TRUE` ([check_parallel_backend()]).
#'
#' @return A list: `axis` (`"sequential"`, `"configs"` or `"resamples"`),
#'   `dispatch_configs` (logical; dispatch the configurations to the
#'   daemons), `tune_allow_par` (logical; what the single-config functions
#'   pass to tune's control) and `width` (the workers each configuration's
#'   folds run on, `NULL` when sequential).
#' @keywords internal
resolve_parallel_axis <- function(workers_per_config, allow_par, n_daemons) {

  ### control_horizons() checked workers_per_config and allow_par;
  ### check_parallel_backend() let allow_par through only with two daemons

  if (!allow_par) {

    return(list(
      axis             = "sequential",
      dispatch_configs = FALSE,
      tune_allow_par   = FALSE,
      width            = NULL
    ))

  }

  width <- min(as.integer(workers_per_config), as.integer(n_daemons))

  if (width < n_daemons) {

    list(
      axis             = "configs",
      dispatch_configs = TRUE,
      tune_allow_par   = FALSE,
      width            = width
    )

  } else {

    list(
      axis             = "resamples",
      dispatch_configs = FALSE,
      tune_allow_par   = TRUE,
      width            = width
    )

  }

}

#' The layout a parallel run is given, as its plan line and its record say it
#'
#' @description
#' The one place the layout's numbers are computed, from the run's resolved
#' axis ([resolve_parallel_axis()], which holds the width and the route) and
#' the daemons, units and folds the run starts with. Below the daemons as
#' many groups of the width run at once as fit (`n %/% w`), and at the full
#' width one. `unused` is the workers the layout leaves without work by
#' construction, never a reading of the run: the remainder `n %% w`, the
#' empty groups when there are fewer units than groups, and the workers past
#' the fold count in each group, `w - k`, when `w > k`. Read before the run;
#' `reruns` is filled in after it ([inner_reruns()]).
#'
#' @param axis The run's axis, from [resolve_parallel_axis()].
#' @param workers_per_config A whole number of at least 1:
#'   `control_horizons(workers_per_config = )`, recorded as asked.
#' @param n_daemons Integer(1). The daemons connected when the run starts,
#'   at least 2.
#' @param units Integer(1). The configurations (or members) the run sets out
#'   to run.
#' @param folds Integer(1). The cross-validation folds.
#' @param longest_first Logical(1). `control_horizons(optimize_order = )`.
#' @return A list, the record `evaluation$layout` and `models$layout` hold:
#'   `workers_per_config` (asked), `width` (effective), `groups` (at once),
#'   `unused`, `order` (`"longest first"` or `"grid"`) and `reruns` (0);
#'   `NULL` for a run in this session, and for one with no unit left to run
#'   (every one resumed), which lays nothing out.
#' @keywords internal
#' @noRd
parallel_layout <- function(axis, workers_per_config, n_daemons, units, folds, longest_first) {

  if (axis$axis == "sequential" || units == 0L) return(NULL)

  width  <- axis$width
  groups <- if (axis$dispatch_configs) as.integer(n_daemons %/% width) else 1L

  list(
    workers_per_config = as.integer(workers_per_config),
    width              = width,
    groups             = groups,
    unused             = as.integer(n_daemons - min(groups, units) * min(width, folds)),
    order              = if (isTRUE(longest_first)) "longest first" else "grid",
    reruns             = 0L
  )

}

## ---------------------------------------------------------------------------
## The cost table: config_costs, dispatch_order
## ---------------------------------------------------------------------------

#' The seconds each configuration is expected to take
#'
#' @description
#' Each configuration's cell of `CONFIG_COST_SECONDS` (the seconds a
#' configuration of its model and feature selection took on the measured
#' local grid), times the run's rows over the grid's (`CONFIG_ROWS_REF`)
#' raised to its model's `CONFIG_ROW_EXPONENT`. A parallel run starts the
#' longest first by it when `control_horizons(optimize_order = TRUE)` asks
#' it ([dispatch_order()]), and `monitor_evaluate()` weights its ETA by it,
#' from the run's manifest. It never decides how many workers a
#' configuration gets. Only each configuration's share of the
#' run is read, so the scale of the seconds does not matter. One
#' configuration's estimate can be off by a factor of two either way, from
#' when its Bayesian search stops, which nothing knows before it runs.
#'
#' @param configs The configurations, with `model` and `feature_selection`
#'   columns.
#' @param n_rows Numeric(1). The rows the configurations are tuned on: the
#'   run's training part.
#' @return Numeric, one unnamed cost per row of `configs`.
#' @keywords internal
#' @noRd
config_costs <- function(configs, n_rows) {

  keys <- paste(configs$model, configs$feature_selection, sep = "/")
  cost <- unname(CONFIG_COST_SECONDS[keys])

  ### configure() admits only the models and selections the table holds, so a
  ### key it lacks is a cell missing from the table
  if (anyNA(cost)) {

    missing <- unique(keys[is.na(cost)])

    abort_horizons(
      "{.code CONFIG_COST_SECONDS} has no cost for {.val {missing}}.",
      kind = "internal"
    )

  }

  cost * (as.numeric(n_rows) / CONFIG_ROWS_REF)^unname(CONFIG_ROW_EXPONENT[configs$model])

}

#' The order a parallel run starts its configurations in
#'
#' @description
#' Longest first by their costs ([config_costs()]), so the longest start
#' first and the short ones fill the daemons at the end, when
#' `control_horizons(optimize_order = TRUE)` asks it; otherwise grid order.
#' Ties keep grid order, so the order is deterministic. The one order for
#' every width: the window's ([dispatch_units()]) and the session's loop at
#' the full width. The results do not depend on it: every draw is seeded
#' from the run's seed and its own name, each fit of an engine that carries
#' state from one fit to the next (`cubist`) runs in a process of its own,
#' and the rows are put back in configuration order before they are bound.
#'
#' @param costs Numeric: each configuration's cost, in grid order.
#' @param longest_first Logical(1). `control_horizons(optimize_order = )`.
#' @return Integer: the positions of `costs`, in the order to start them.
#' @keywords internal
#' @noRd
dispatch_order <- function(costs, longest_first = TRUE) {

  if (!isTRUE(longest_first)) return(seq_along(costs))

  ### order() leaves ties in their original order, which is grid order
  order(-costs)

}

## ---------------------------------------------------------------------------
## The daemons
## ---------------------------------------------------------------------------

#' The mirai daemons connected now
#'
#' @description
#' `mirai::info()[["connections"]]` on the current profile, which is the
#' number tune reads when it chooses mirai. The one place horizons reads the
#' pool's size, so tests mock it here.
#'
#' @return Integer: `0L` when no daemons are set.
#' @keywords internal
#' @noRd
connected_daemons <- function() {

  counts <- mirai::info(.compute = NULL)

  if (is.null(counts)) return(0L)

  as.integer(counts[["connections"]])

}

#' Whether the daemons have mirai's dispatcher
#'
#' @description
#' With `mirai::daemons(dispatcher = FALSE)` tasks go to the daemons in turn
#' as they are sent, and `mirai::info()` reports only the connections, its
#' other counts `NA`: the configs axis then cannot start the longest
#' configurations first or cancel those still running.
#'
#' @return Logical(1): `FALSE` when no daemons are set.
#' @keywords internal
#' @noRd
daemons_dispatch <- function() {

  counts <- mirai::info(.compute = NULL)

  !is.null(counts) && !is.na(counts[["cumulative"]])

}

#' Say that the daemons have no dispatcher, once, on the verb's log
#'
#' @description
#' The window horizons runs its own tasks through ([dispatch_units()])
#' starts the longest first and cancels those in flight when it stops, both
#' through mirai's dispatcher: without it the work runs as asked, but loses
#' both, which the run says once, as an `input` warning, and on the tree's
#' parallel line. A stopped run's tasks then run on to their end, and since
#' this session writes what each returns once it is collected (the configs
#' axis's checkpoints among it), their work is not kept. Said wherever the
#' window runs: the configs axis's configurations, `fit()`'s members on its
#' members axis, and the fold preparations on the resamples axis.
#'
#' @param collector The verb's collector, from `log_open()`.
#' @param what Character(1). What the window runs, e.g. `"configurations"`.
#' @param verb Character(1). The verb that runs it.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
log_no_dispatcher <- function(collector, what, verb) {

  log_warning(collector, "input", c(
    "The mirai daemons were set with {.code dispatcher = FALSE}, so {.fn {verb}} cannot start the longest {what} first or cancel the ones still running when it stops: those run on to their end, and what they return is not kept.",
    "i" = "mirai keeps its dispatcher unless {.code dispatcher = FALSE} is set; set the daemons again without it."
  ))

  invisible(NULL)

}

#' Check that a parallel run has daemons to run on
#'
#' @description
#' Called only when the caller asked for parallelism. The gate is two
#' connected daemons: with one, tune runs sequentially, silently, which was
#' issue #37. A `future::plan()` is not read: tune is given `allow_par = TRUE`
#' only when this passes, and then takes mirai, so it never uses a plan.
#'
#' Running sequentially is a substitution (something other than what was
#' asked ran), so it is recorded on the verb's collector as a
#' `substitution` warning, which the verb raises at its end.
#'
#' @param verb Character. The verb, for the message (`"evaluate"`).
#' @param collector The verb's collector, from `log_open()`.
#' @return `TRUE` if parallel dispatch is possible, else `FALSE`, with the
#'   warning recorded.
#' @keywords internal
check_parallel_backend <- function(verb, collector) {

  n <- connected_daemons()

  if (n >= 2L) return(TRUE)

  log_warning(collector, "substitution", c(
    "{.fn {verb}} was asked to run in parallel ({.code allow_par = TRUE}) but {n} mirai daemon{?s} {?is/are} connected, so it ran sequentially.",
    "i" = "Set daemons before calling, for example {.code mirai::daemons(4)}. A {.code future::plan()} is no longer used."
  ))

  FALSE

}

#' Wait until one of the tasks in flight resolves, or stop when no daemon is left
#'
#' @description
#' Every wait on a unit's tasks on the user's pool goes through this one, so
#' none blocks for ever; the one other wait on that pool, [isolated_deaths()]'s,
#' stops once no daemon is connected. A task queued with no daemon connected
#' waits for ever
#' under mirai, which relaunches no daemon that exits (under `maxtasks`,
#' `idletime` or `walltime`) or dies. So the wait polls, reading the
#' connected daemons at every poll, and calls `no_daemons()`, which stops
#' the run, when none is left while a task is unresolved. `race_mirai()`
#' would block in that case.
#'
#' @param tasks List of `mirai` objects, at least one.
#' @param no_daemons A function of no arguments that stops the run.
#' @return `NULL`, invisibly, once a task has resolved.
#' @keywords internal
#' @noRd
await_round <- function(tasks, no_daemons) {

  repeat {

    if (!all(vapply(tasks, mirai::unresolved, logical(1)))) return(invisible(NULL))

    if (connected_daemons() == 0L) no_daemons()

    Sys.sleep(DISPATCH_POLL_SECONDS)

  }

}

#' Stop the call because no daemon is left to run its work
#'
#' @description
#' Raised by a wait with work remaining and no daemon connected
#' ([await_round()]), and before a unit of work tune runs on the daemons
#' with fewer than two connected (`stop_on_worker_death()`), the gate
#' [check_parallel_backend()] applies before the run. The likely cause is a
#' daemon's own limit, which neither mirai nor horizons restarts it from.
#'
#' @param results The rows finished so far, carried as `results`, or `NULL`
#'   when the verb has none to carry.
#' @param n_left Integer(1) or `NULL`. What is still to run, when the caller
#'   knows it: `evaluate()`'s configurations, or `fit()`'s members.
#' @param output_dir The run's `output_dir`, or `NULL`.
#' @param verb Character(1). The verb that stops.
#' @param connected Integer(1). The daemons connected: 0, or 1 before a unit
#'   that needs two.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_no_daemons`
#'   (then `horizons_error_systemic`, kind `run`).
#' @keywords internal
#' @noRd
abort_no_daemons <- function(results, n_left = NULL, output_dir = NULL, verb = "evaluate",
                             connected = 0L, call = rlang::caller_env()) {

  abort_horizons(c(
    if (connected > 0L) {
      "Only one mirai daemon is connected, and {.fn {verb}} needs two to run its work in parallel, so it stopped before its work was done."
    } else if (is.null(n_left)) {
      "No mirai daemon is connected, so {.fn {verb}} stopped before its work was done."
    } else if (identical(verb, "fit")) {
      "No mirai daemon is connected, so {.fn {verb}} stopped with {n_left} member{?s} still to fit."
    } else {
      "No mirai daemon is connected, so {.fn {verb}} stopped with {n_left} configuration{?s} still to run."
    },
    "i" = "A daemon exits after {.arg maxtasks} tasks, or past {.arg idletime} or {.arg walltime}, and mirai does not start it again. Set daemons without those limits, or launch more with {.code mirai::launch_local()}.",
    ### The verbs that check every daemon at the door spend a task on each,
    ### and two more for each Bayesian search of an isolated model
    ### whose folds ran on the daemons: isolated_deaths() before the search,
    ### to clear the record, and after it, to read it
    "i" = if (verb %in% c("evaluate", "fit")) "{.fn {verb}} spends one task on each daemon checking it before the run, and, when tune's folds run on the daemons, two more for each Bayesian search of a model whose fits are isolated, one before the search and one after.",
    resume_hint(results, output_dir)
  ), kind = "run", class = c("horizons_error_no_daemons", "horizons_error_systemic"),
  results = results, call = call)

}

#' Where a stopped run's finished work is, for its message
#'
#' @param results The results finished so far, as the verb's stops carry them
#'   ([n_finished()]), or `NULL` when the verb has none.
#' @param output_dir The run's `output_dir`, or `NULL` (as the stops about a
#'   file in it pass it, the failed write and the unread fold preparation,
#'   which point to the `results` field alone).
#' @return A named character vector of cli lines (`"i"`), empty when there is
#'   nothing to point to, interpolated where the caller's `output_dir` and
#'   `verb` are: the checkpoints when the run has an `output_dir`, and the
#'   `results` field whenever it holds rows, since a row can be there and not
#'   on disk: one the circuit breaker held, or one whose checkpoint this
#'   session could not write.
#' @keywords internal
#' @noRd
resume_hint <- function(results, output_dir) {

  c(
    if (!is.null(output_dir)) {
      c("i" = "The configurations finished are checkpointed in {.path {output_dir}}; calling {.fn {verb}} again with it resumes from them.")
    },
    if (n_finished(results) > 0) {
      c("i" = "What {.fn {verb}} finished so far is in this error's {.field results} field.")
    }
  )

}

#' How many units a stop's results hold
#'
#' @description
#' A stop carries the verb's results so far: `fit()`'s members table, one
#' row per member, or `evaluate()`'s tables, whose `results` holds one row
#' per configuration. The one place the two shapes are told apart.
#'
#' @param results A data frame, a list of tables with `results`, or `NULL`.
#' @return Integer(1): the units finished; 0 for `NULL`.
#' @keywords internal
#' @noRd
n_finished <- function(results) {

  if (is.null(results)) return(0L)

  nrow(if (is.data.frame(results)) results else results$results)

}

#' The condition a daemon's error was, raised again in this session
#'
#' @description
#' mirai returns an error raised in a task as a `miraiError`: a string whose
#' attributes are the condition's fields (`message`, `call`, `parent`,
#' `results` and the rest) and its classes (`condition.class`). Rebuilt from
#' them, it is caught by its class and prints its message as it would have
#' in the task, so `horizons_error_missing_package`, the kinds no unit
#' contains and a version refusal keep working across the boundary.
#'
#' @param err A `miraiError`.
#' @return A condition object.
#' @keywords internal
#' @noRd
mirai_condition <- function(err) {

  fields <- attributes(err)
  fields <- fields[setdiff(names(fields), c("class", "condition.class", "stack.trace"))]

  structure(fields, class = err$condition.class)

}

#' A task's value, or the condition it ended in, raised
#'
#' @description
#' mirai returns what ends a task as its value: a `miraiError` for the
#' task's own error, raised again as the condition it was
#' ([mirai_condition()]), and any other error value for a failure of the
#' task's transport, its daemon's death (`errorValue` 19) among them, which
#' `transport` raises. A `miraiError` is an error value too, so it is read
#' first.
#'
#' @param value A task's value (`task$data`, once resolved).
#' @param transport A function of the error value that stops the call.
#' @return `value`, when it is neither.
#' @keywords internal
#' @noRd
task_value <- function(value, transport) {

  if (mirai::is_mirai_error(value)) stop(mirai_condition(value))

  if (mirai::is_error_value(value)) transport(value)

  value

}

## ---------------------------------------------------------------------------
## What ended a process: the kernel's out-of-memory count
## ---------------------------------------------------------------------------
## horizons does not check memory: how many daemons a machine can hold is the
## user's to say, and on Linux a pool too large for it is ended by the
## kernel, or by a job's or a container's limit. mirai keeps no handle on a
## process it starts, so a death reaches this session only as errorValue 19,
## which cannot tell a kill for memory from an engine that crashed. The
## kernel counts what its out-of-memory killer ends in each control group
## and the groups below it (cgroup v2's memory.events, oom_kill), and a
## process started from this one stays in its group. So a death's message
## reads the count before the work and after it: when it moved, the message
## says memory ran out and what was counted; otherwise it names the usual
## causes and claims neither. Without the count (macOS, Windows, cgroup v1,
## no memory controller) the message is the second.

#' Where this process's control group is named, and where the groups are
#'
#' @description
#' A seam, so a test can point the readers at a tree it builds.
#'
#' @return List: `self` (the file naming this process's groups) and `root`
#'   (where the unified hierarchy is mounted).
#' @keywords internal
#' @noRd
cgroup_paths <- function() {

  list(self = "/proc/self/cgroup", root = "/sys/fs/cgroup")

}

#' This process's memory control group, on cgroup v2
#'
#' @description
#' The group the kernel charges this process's memory to: its own group in
#' the unified hierarchy (the `0::` line of `/proc/self/cgroup`), or the
#' nearest above it with `memory.events`, since the memory controller is
#' enabled for a subtree, not for every group in it. Inside a container
#' with a cgroup namespace of its own the path is `/`, and the mount's root
#' is the container's group. A system without the file (macOS, Windows),
#' cgroup v1, and a group with no memory controller above it give `NULL`.
#'
#' @return Character(1), the group's directory, or `NULL`.
#' @keywords internal
#' @noRd
memory_cgroup <- function() {

  paths <- cgroup_paths()

  if (!file.exists(paths$self)) return(NULL)

  lines   <- readLines(paths$self, warn = FALSE)
  unified <- lines[startsWith(lines, "0::")]

  if (length(unified) != 1L) return(NULL)

  root <- sub("/+$", "", paths$root)
  dir  <- sub("/+$", "", paste0(root, substring(unified, 4L)))

  ## Up to the mount's root, which has the file only inside a container
  repeat {
    if (file.exists(file.path(dir, "memory.events"))) return(dir)
    if (nchar(dir) <= nchar(root)) return(NULL)
    dir <- dirname(dir)
  }

}

#' How many processes the kernel's out-of-memory killer has ended in this
#' process's control group
#'
#' @description
#' The `oom_kill` line of [memory_cgroup()]'s `memory.events`: every process
#' in the group, or below it, that any out-of-memory killer ended, the
#' kernel's own when the machine runs out and the group's when its limit is
#' reached. Every read is guarded: a cause read for a message must never
#' fail the stop it explains.
#'
#' @return Integer(1), or `NA` when there is no group, no file or no line.
#' @keywords internal
#' @noRd
oom_kills <- function() {

  tryCatch(suppressWarnings({

    dir    <- memory_cgroup()
    events <- if (!is.null(dir)) readLines(file.path(dir, "memory.events"), warn = FALSE)
    line   <- events[startsWith(events, "oom_kill ")]

    if (length(line) == 1L) as.integer(substring(line, 10L)) else NA_integer_

  }), error = function(e) NA_integer_)

}

#' The lines a death's message gives for its cause and its remedy
#'
#' @description
#' The one wording every stop on a process's death shares: the window's and
#' the door's on a daemon's ([abort_task_ended()]), `stop_on_worker_death()`'s
#' when the count moved, a configuration's inner daemons stopping
#' ([log_inner_daemons()]) and an isolated call's process
#' ([abort_process_died()]). When the out-of-memory count moved while the
#' work ran ([oom_kills()], read before it and after), it says memory ran out
#' and what was counted, not which process; otherwise the usual causes,
#' neither claimed. The count is read by the process that started the one
#' that stopped (this session for a daemon of the pool, a daemon for its
#' inner daemons and its isolated fits), so the line names no group. Then
#' the remedy: fewer daemons for a daemon, and no
#' inner daemons where the run split a unit over them; no process of its own
#' for isolated work. An isolated fit's message is kept in a row's
#' `error_message` through tune's note, cut at 300 characters
#' ([condition_summary()]), so its lines are short enough to be kept whole.
#'
#' @param kills Integer(1). The count's rise over the work, `NA` when it
#'   could not be read.
#' @param what Character(1). `"daemon"` or `"process"`: what stopped.
#' @param split Logical(1). Whether the run started inner daemons, so
#'   `control_horizons(workers_per_config = 1)` is a remedy: only a width
#'   between 1 and the daemons starts them.
#' @return A named character vector of cli lines.
#' @keywords internal
#' @noRd
death_cause_lines <- function(kills, what = c("daemon", "process"), split = FALSE) {

  what <- match.arg(what)

  cause <- if (isTRUE(kills > 0L)) {
    c("x" = paste0("Memory ran out while it ran: the system's out-of-memory killer ended ", kills,
                   if (kills == 1L) " process." else " processes."))
  } else {
    c("i" = paste0(if (what == "daemon") "A daemon" else "A process",
                   " stops this way when the system kills it, most often for memory, or when its engine crashes."))
  }

  remedy <- if (what == "daemon" && isTRUE(split)) {
    c("i" = "Fewer daemons need less memory (set a smaller count with {.code mirai::daemons()}), and {.code control_horizons(workers_per_config = 1)} starts no inner daemons.")
  } else if (what == "daemon") {
    c("i" = "Fewer daemons need less memory (set a smaller count with {.code mirai::daemons()}).")
  } else {
    c("i" = "{.code control_horizons(isolate = FALSE)} starts no process for it.")
  }

  c(cause, remedy)

}

#' The progress tree's lines on how a run goes: its layout and its isolated
#' fits
#'
#' @description
#' The one place `evaluate()`'s and `fit()`'s trees say it, so the two verbs
#' say it alike, and `monitor_evaluate()` prints the same line from the
#' manifest. For a parallel run, the plan line from its layout
#' ([parallel_layout()]): how many units run at once on how many workers,
#' the daemons, the workers the layout leaves unused, a width clamped to the
#' daemons, whether the daemons have no dispatcher, and the order; then, as
#' sentences of their own, the rounds of a tune call when the width does not
#' divide the folds, and the width that would use the empty groups when
#' there are fewer units than groups, capped at the folds and offered only
#' when it is above the width. With no unit left to run (every one resumed)
#' there is no layout, so it has nothing to say. When units run on inner
#' daemons and BLAS cannot be pinned ([blas_pinnable()]), a line saying so.
#' Or, for a parallel run asked for and run in this session under debug,
#' that line. Then [isolation_tree_line()].
#'
#' @param layout The run's layout ([parallel_layout()]), or `NULL` when it
#'   runs in this session or has no unit left to run.
#' @param n_daemons Integer(1). The daemons the run began with.
#' @param units Integer(1). The configurations (or members) it sets out to
#'   run.
#' @param folds Integer(1). The cross-validation folds.
#' @param models Character. The models the run fits.
#' @param isolate Logical(1). `control_horizons(isolate = )`.
#' @param no_dispatcher Logical(1). The daemons have no dispatcher
#'   ([daemons_dispatch()]).
#' @param debug_off Logical(1). A parallel run asked for, run sequentially
#'   since debug runs in this session.
#' @param unit Character(1). The verb's word for a unit: `"configuration"`
#'   for `evaluate()`, `"member"` for `fit()`.
#' @param pinned Logical(1). Whether BLAS and OpenMP can be pinned at run
#'   time ([blas_pinnable()]).
#' @return Character: the lines, without the tree's prefix.
#' @keywords internal
#' @noRd
parallel_tree_lines <- function(layout, n_daemons, units, folds, models, isolate, no_dispatcher = FALSE,
                                debug_off = FALSE, unit = "configuration", pinned = TRUE) {

  parallel <- if (!is.null(layout)) {
    parallel_plan_line(layout, n_daemons, units, folds, no_dispatcher, unit)
  } else if (is.null(layout) && debug_off) {
    "Parallel: off, since debug runs in this session"
  }

  blas <- if (!is.null(layout) && layout$width > 1L && layout$width < n_daemons && !isTRUE(pinned)) {
    paste0("BLAS threads: not pinned, so a ", unit, " on inner daemons can differ from an unsplit run in ",
           "rounding (install RhpcBLASctl, or Sys.setenv(OPENBLAS_NUM_THREADS = 1) before mirai::daemons())")
  }

  c(parallel, blas, isolation_tree_line(models, isolate))

}

#' The plan line of a parallel run
#'
#' @param layout,n_daemons,units,folds,no_dispatcher,unit As
#'   [parallel_tree_lines()]'s.
#' @return Character(1).
#' @keywords internal
#' @noRd
parallel_plan_line <- function(layout, n_daemons, units, folds, no_dispatcher, unit) {

  w      <- layout$width
  plural <- paste0(unit, "s")
  full   <- w >= n_daemons
  busy   <- min(layout$groups, units)

  at_once <- if (full) {
    paste0("one ", unit, " at a time on all ", n_daemons, " daemons")
  } else {
    paste0(if (busy == 1L) paste("one", unit) else paste(busy, plural), " at a time",
           if (w == 1L) paste0(", one worker", if (busy > 1L) " each") else paste0(" on ", w, " workers", if (busy > 1L) " each"))
  }

  aside <- c(
    if (!full) paste(n_daemons, "daemons"),
    if (layout$workers_per_config > w) paste0("workers_per_config = ", layout$workers_per_config, ", clamped to ", w),
    if (layout$unused > 0L) paste(layout$unused, "unused"),
    if (no_dispatcher) "no dispatcher"
  )

  order <- if (identical(layout$order, "longest first")) {
    "longest first"
  } else {
    paste0(if (unit == "member") "rank" else "grid", " order (optimize_order = FALSE)")
  }

  rounds <- if (w < folds && folds %% w != 0L) {
    paste0(" ", folds, " folds on ", w, " workers run in ", ceiling(folds / w), " rounds per tune call.")
  }

  ### The width that would put the empty groups to work, capped at the folds
  hint_w <- min(n_daemons %/% max(units, 1L), folds)
  hint   <- if (!full && units < layout$groups && hint_w > w) {
    paste0(" workers_per_config = ", hint_w, " would use ", units * hint_w, ".")
  }

  paste0("Parallel: ", at_once, if (length(aside) > 0L) paste0(" (", paste(aside, collapse = ", "), ")"),
         "; ", order, ".", rounds, hint)

}

#' How many units ran again without their inner daemons
#'
#' @param records Named list: each unit's record of its inner daemons, as
#'   [log_inner_daemons()]'s.
#' @return Integer(1).
#' @keywords internal
#' @noRd
inner_reruns <- function(records) {

  as.integer(sum(vapply(records, function(r) isTRUE(r$died > 0L), logical(1))))

}

#' The progress tree's line on the units that ran again without their inner
#' daemons
#'
#' @description
#' How many configurations or members ran again on their own daemon after
#' an inner daemon stopped ([run_on_inner_daemons()]), for the summary of
#' `evaluate()`'s and `fit()`'s trees; the log names them
#' ([log_inner_daemons()]). Read from what each task said, once the window
#' has run.
#'
#' @param records Named list: each unit's record of its inner daemons, as
#'   [log_inner_daemons()]'s.
#' @param unit Character(1). The verb's word for a unit.
#' @return Character(1), without the tree's prefix, or `NULL` when none ran
#'   again.
#' @keywords internal
#' @noRd
inner_retry_tree_line <- function(records, unit = "configuration") {

  n <- inner_reruns(records)

  if (n == 0L) return(NULL)

  paste0("Inner daemons: ", n, " ", unit, if (n != 1L) "s", " ran again on ", if (n == 1L) "its own daemon" else "their own daemons",
         " after ", if (n == 1L) "its" else "their", " inner daemons stopped (see the log)")

}

#' Say on the log what the inner daemons did that the plan could not know
#'
#' @description
#' Written once the window has run, from what each configuration's or
#' member's task says of its inner daemons ([evaluate_config_worker()],
#' [fit_member_worker()]): a note naming each whose inner daemons did not
#' connect, so it ran its folds on its own daemon; a note naming each whose
#' inner daemons stopped while it ran, so it ran again on its own daemon
#' without them ([run_on_inner_daemons()]), with what the out-of-memory
#' count says of the cause ([death_cause_lines()], the largest count among
#' them) and the remedies; and, when BLAS could not be pinned
#' ([blas_pinnable()]) and some ran on inner daemons, a note saying they can
#' differ from an unsplit run in rounding, with how to pin it. A unit that
#' ran again is said in that note alone. Which units run on inner daemons,
#' and on how many, is the plan's, which the tree says before the run.
#'
#' @param collector The verb's collector, from `log_open()`.
#' @param ids Character: the configurations, in the order of `inner`.
#' @param inner Integer: the daemons each unit's folds run on.
#' @param pinned Logical(1). Whether BLAS and OpenMP can be pinned at run
#'   time ([blas_pinnable()]).
#' @param records Named list: each configuration's record of its inner
#'   daemons, from its row, by configuration (`finished$inner`).
#' @param verb Character(1). The verb that ran them.
#' @param unit Character(1). Its word for a unit: `"configuration"` or
#'   `"member"`.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
log_inner_daemons <- function(collector, ids, inner, pinned, records, verb = "evaluate", unit = "configuration") {

  started   <- vapply(ids, function(id) isTRUE(records[[id]]$started), logical(1), USE.NAMES = FALSE)
  again     <- vapply(ids, function(id) isTRUE(records[[id]]$died > 0L), logical(1), USE.NAMES = FALSE)
  split     <- ids[inner > 1L & started & !again]
  unstarted <- ids[inner > 1L & !started]
  retried   <- ids[again]

  if (length(unstarted) > 0L) {

    n <- length(unstarted)

    log_note(collector,
      "The inner daemons {.fn {verb}} started for {n} {unit}{cli::qty(n)}{?s} did not connect within {INNER_START_SECONDS} seconds, so {cli::qty(n)}{?it/they} ran {?its/their} folds on {?its/their} own daemon{?s}: {.val {unstarted}}.",
      ids = unstarted)

  }

  if (length(retried) > 0L) {

    n     <- length(retried)
    kills <- vapply(retried, function(id) as.integer(records[[id]]$oom_kills %||% NA_integer_), integer(1))
    kills <- if (all(is.na(kills))) NA_integer_ else max(kills, na.rm = TRUE)

    log_note(collector, c(
      "The inner daemons {.fn {verb}} started for {n} {unit}{cli::qty(n)}{?s} stopped while {cli::qty(n)}{?it/they} ran, so {?it/they} ran again on {?its/their} own daemon{?s}, without them: {.val {retried}}.",
      death_cause_lines(kills, split = TRUE)
    ), ids = retried)

  }

  if (length(split) > 0L && !isTRUE(pinned)) {

    n <- length(split)

    log_note(collector, c(
      "{.fn {verb}} could not pin BLAS and OpenMP to one thread on its daemons, since {.pkg RhpcBLASctl} is not installed, so the {n} {unit}{cli::qty(n)}{?s} run on inner daemons can differ in floating-point rounding from the same run without them: {.val {split}}.",
      "i" = "Install {.pkg RhpcBLASctl} ({.code install.packages(\"RhpcBLASctl\")}), or set {.code Sys.setenv(OPENBLAS_NUM_THREADS = 1)} before {.code mirai::daemons()}, so every process runs BLAS on one thread."
    ), ids = split)

  }

  invisible(NULL)

}

## ---------------------------------------------------------------------------
## Isolated work: one call in a process of its own
## ---------------------------------------------------------------------------
## Some work runs in a process started for it alone and ended once its value
## is back: a fit whose engine carries state from one fit to the next
## (MODEL_SPECS' `isolate`, R/isolated-engines.R), and select_training()'s
## draw, so this session never holds the library. It is one mirai() call to a
## profile no daemons() call sets, which mirai answers by starting a new R
## process for that one call (mirai's ephemeral daemon, the path it takes
## when no daemons are set). horizons never sets that profile, or any other,
## and the user's daemons are not touched: the process works the same in
## this session, on a configs-axis daemon and in one of tune's fold tasks.

#' The compute profile isolated work is sent to
#'
#' @description
#' A name no `mirai::daemons()` call sets, so every `mirai()` sent to it
#' starts a process of its own. The process id makes it this process's, so a
#' daemon running isolated work uses its own, and no profile a user set by
#' name can be taken for it.
#'
#' @return Character(1).
#' @keywords internal
#' @noRd
isolated_profile <- function() {

  paste0("horizons-isolated-", Sys.getpid())

}

#' Set the environment a process about to start inherits
#'
#' @description
#' A process mirai starts (an isolated call's, an inner daemon) reads its
#' library paths from `R_LIBS` and its thread counts from the variables
#' BLAS and OpenMP read as they load, not from settings made at run time in
#' this one. So each start sets the variables it needs here, and the caller
#' puts them back as they were as it exits: [run_isolated()] once its process
#' has returned, [start_inner_daemons()] once its daemons have connected or it
#' has given up on them.
#'
#' @param vars Named character: the variables and their values.
#' @return A function of no arguments that puts every variable back as it
#'   was, unset where it was unset.
#' @keywords internal
#' @noRd
launch_env <- function(vars) {

  was <- Sys.getenv(names(vars), unset = NA, names = TRUE)

  do.call(Sys.setenv, as.list(vars))

  function() {

    for (v in names(was)) {
      if (is.na(was[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, stats::setNames(list(was[[v]]), v))
    }

    invisible(NULL)

  }

}

#' Run one call in a process of its own
#'
#' @description
#' Sends `expr` to a new R process ([isolated_profile()]) and returns its
#' value here, as if it had run in this session:
#'
#' * The process starts with this session's library paths (`libraries`):
#'   `R_LIBS` names them for the call, and its body sets them first,
#'   so it loads what this session would (a process started by mirai sees
#'   `R_LIBS` and the startup files, not paths set at run time), whatever
#'   its arguments hold. Then any `options` are set.
#' * Its random stream is seeded with one integer drawn here, from the
#'   caller's stream, under the kinds every unit pins ([with_unit_seed()]),
#'   so what it draws follows the caller's seed, and this session's stream
#'   moves by that one draw.
#' * The warnings and messages it raises are kept in order and muffled
#'   there, and what it prints is captured; here the output is printed, then
#'   each condition is raised again with its class and fields, then its
#'   error, if it ended in one, is raised as the condition it was. mirai
#'   relays none of these on its own.
#' * A process that ends without returning (killed, out of memory,
#'   `errorValue` 19) is `horizons_error_process_died` ([abort_process_died()]),
#'   its message saying whether the out-of-memory count rose while it ran
#'   ([oom_kills()], read before it starts), and is recorded in this process
#'   ([note_process_death()]), where a Bayesian search reads it.
#' * Leaving before the value is back (an error, an interrupt) drops the
#'   call, which ends its process.
#'
#' The call sent is a base-R body around `expr`, and `args` are plain
#' values the body finds by name: nothing of horizons is in the body, so a
#' process running a fit loads only what `expr` names. A function or a
#' fitted object among `args` carries its environment or its package with
#' it, which the process loads from `libraries` as it reads its message.
#'
#' @param expr A call, quoted, evaluated in the process with `args` in scope.
#' @param args Named list of the values `expr` reads.
#' @param what Character(1). What runs, for the death's message: `"a Cubist
#'   fit"`, `"the library draw"`.
#' @param options Named list of options to set in the process first.
#' @param libraries Character. The library paths the process loads from.
#' @param call The frame a death reports.
#' @return The value of `expr`.
#' @keywords internal
#' @noRd
run_isolated <- function(expr, args = list(), what, options = list(), libraries = .libPaths(),
                         call = rlang::caller_env()) {

  reserved <- intersect(names(args), ISOLATED_NAMES)

  if (length(args) > 0 && (is.null(names(args)) || any(!nzchar(names(args))) || length(reserved) > 0)) {

    abort_horizons("Every argument sent to an isolated call must have a name of its own.",
                   kind = "internal")

  }

  ## One draw from the caller's stream, as resolve_seed() draws a root
  seed <- sample.int(100000L, 1L)

  ### mirai takes a call held in a variable as the call to send; a call
  ### written in place would be sent as written
  body <- isolated_body(expr)

  ## The process starts with these libraries on its startup path, not only
  ## given them in the body: a value sent that holds a function or a fitted
  ## object loads its package as the process reads the message, before the
  ## body runs. mirai starts the process inside mirai(), which it inherits
  ## this variable from.
  restore_env <- launch_env(c(R_LIBS = paste(libraries, collapse = .Platform$path.sep)))
  on.exit(restore_env(), add = TRUE)

  ## The out-of-memory count before the process starts, for its death's
  ## message
  kills_before <- oom_kills()

  task <- mirai::mirai(
    .expr    = body,
    .args    = c(args, list(.horizons_libs    = libraries,
                            .horizons_options = options,
                            .horizons_seed    = seed)),
    .compute = isolated_profile()
  )

  ## Dropped and collected unless its value came back, so the process ends:
  ## mirai closes the call's socket when the task is collected, and the
  ## process ends with it, inside compiled code too
  collected <- FALSE
  on.exit(if (!collected) {
    mirai::stop_mirai(task)
    rm(task)
    gc(verbose = FALSE)
  }, add = TRUE)

  value     <- mirai::collect_mirai(task)
  collected <- TRUE

  ### A miraiError is the body's own failure (an option it could not set),
  ### raised as the condition it was; any other error value, the process's
  ### end without a result, recorded here as it is raised
  value <- task_value(value, function(v) {
    withCallingHandlers(abort_process_died(v, what, kills = oom_kills() - kills_before, call = call),
                        horizons_error_process_died = note_process_death)
  })

  if (length(value$output) > 0) cat(value$output, sep = "\n")

  for (cnd in value$conditions) {

    if (inherits(cnd, "warning")) warning(cnd) else if (inherits(cnd, "message")) message(cnd)

  }

  if (!is.null(value$error)) stop(value$error)

  value$value

}

#' A call to `fn` with each of `args` passed by its own name
#'
#' @description
#' How isolated work is called: each argument is a symbol of its own name,
#' which the process finds among the values [run_isolated()] sends it (and
#' the session among the same values, for work it runs itself), so the call
#' holds none of the data, and nor does a trace that records it.
#'
#' @param fn The function, by name: a symbol, or a `pkg::fun` call.
#' @param args Named list: the values the call takes, every one named.
#' @return A call.
#' @keywords internal
#' @noRd
call_by_name <- function(fn, args) {

  if (length(args) > 0 && (is.null(names(args)) || any(!nzchar(names(args))))) {

    abort_horizons("Every argument of an isolated call must have a name of its own.", kind = "internal")

  }

  as.call(c(list(fn), stats::setNames(lapply(names(args), as.name), names(args))))

}

#' The names an isolated call's body keeps for itself
#'
#' @keywords internal
#' @noRd
ISOLATED_NAMES <- c(".horizons_libs", ".horizons_options", ".horizons_seed", ".horizons_value",
                    ".horizons_error", ".horizons_conditions", ".horizons_output")

#' The body an isolated call runs, around its expression
#'
#' @description
#' Base R alone, so the process loads nothing the expression does not name.
#' A warning or a message is kept without its call (and a warning without
#' its trace), which can hold the data the call was given; the error the
#' call ends in keeps both, since the caller reports a refusal's call.
#'
#' The body is parsed from text ([ISOLATED_BODY]) at each call rather than
#' written as code in this function, so it is the same plain call however
#' horizons was installed: code here would carry the source references of a
#' keep-source install, and under covr the counts it adds, both of which
#' travel with the body and make the process load horizons.
#'
#' @param expr A call.
#' @return A call returning a list: `value`, `error` (the condition the call
#'   ended in, or `NULL`), `conditions` (the warnings and messages raised, in
#'   order) and `output` (what it printed, as lines).
#' @keywords internal
#' @noRd
isolated_body <- function(expr) {

  ### substitute() through do.call(), so it works on the parsed call rather
  ### than on the symbol holding it
  do.call(substitute, list(str2lang(ISOLATED_BODY), list(.horizons_expr = expr)))

}

#' The text of the body an isolated call runs
#'
#' @description
#' [isolated_body()] parses it and puts the call to run in place of
#' `.horizons_expr`. Text, not code, for the reason given there.
#'
#' @keywords internal
#' @noRd
ISOLATED_BODY <- '{

  .libPaths(.horizons_libs)
  if (length(.horizons_options) > 0) options(.horizons_options)
  set.seed(.horizons_seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
           sample.kind = "Rejection")

  .horizons_error      <- NULL
  .horizons_conditions <- list()

  .horizons_output <- utils::capture.output(
    .horizons_value <- tryCatch(
      withCallingHandlers(
        .horizons_expr,
        warning = function(w) {
          w$call <- NULL
          w$trace <- NULL
          .horizons_conditions[[length(.horizons_conditions) + 1L]] <<- w
          if (!is.null(findRestart("muffleWarning"))) invokeRestart("muffleWarning")
        },
        message = function(m) {
          m$call <- NULL
          .horizons_conditions[[length(.horizons_conditions) + 1L]] <<- m
          if (!is.null(findRestart("muffleMessage"))) invokeRestart("muffleMessage")
        }
      ),
      error = function(e) {
        .horizons_error <<- e
        NULL
      }
    )
  )

  list(value = .horizons_value, error = .horizons_error,
       conditions = .horizons_conditions, output = .horizons_output)

}'

#' Stop the call because an isolated process ended without its result
#'
#' @description
#' The process [run_isolated()] started for one call ended without sending
#' its value back: killed, most often by the system for memory, which mirai
#' reads as `errorValue` 19 (Connection reset). A daemon of the user's pool
#' did not die, so no pool shrank. The message says memory ran out when the
#' out-of-memory count rose while the process ran, and otherwise names the
#' usual causes ([death_cause_lines()]). It starts with `PROCESS_DIED`, by
#' which [check_tune_result()] finds it in tune's notes, where tune keeps an
#' error raised inside a fit as text.
#'
#' @param value The task's error value.
#' @param what Character(1). What ran in the process.
#' @param kills Integer(1). The out-of-memory count's rise while it ran
#'   ([oom_kills()]), `NA` when it could not be read.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_process_died`
#'   (kind `run`).
#' @keywords internal
#' @noRd
abort_process_died <- function(value, what, kills = NA_integer_, call = rlang::caller_env()) {

  code   <- as.integer(value)
  reason <- if (identical(code, 19L)) "{.code errorValue} 19, Connection reset" else "{.code errorValue} {code}"

  abort_horizons(c(
    paste0(PROCESS_DIED, " {what} ended without returning its result (mirai's ", reason, ")."),
    death_cause_lines(kills, "process")
  ), kind = "run", class = "horizons_error_process_died", call = call)

}

## ---------------------------------------------------------------------------
## The deaths of isolated work's processes, where they were met
## ---------------------------------------------------------------------------
## tune keeps an error raised inside a fit as a note, where check_tune_result()
## finds a process's death, except in a Bayesian search, which drops a
## candidate that failed in every fold, note and all. So each death is also
## recorded in the process whose call met it (run_isolated()), and the search
## reads the record there once it returns: here, or on each daemon when its
## folds ran on them (bayes_search()).

#' The deaths of the processes `run_isolated()` started from this process
#'
#' @description
#' `messages` holds each death's message, as tune would keep it in a note,
#' oldest first, until [take_process_deaths()] takes them.
#'
#' @keywords internal
#' @noRd
process_deaths <- new.env(parent = emptyenv())
process_deaths$messages <- character(0)

#' Record the death of a process `run_isolated()` started
#'
#' @param cnd The `horizons_error_process_died` being raised.
#' @return `NULL`, invisibly; the condition goes on being raised.
#' @keywords internal
#' @noRd
note_process_death <- function(cnd) {

  process_deaths$messages <- c(process_deaths$messages, conditionMessage(cnd))

  invisible(NULL)

}

#' Take the deaths recorded in this process, leaving none
#'
#' @return Character: each death's message, oldest first.
#' @keywords internal
#' @noRd
take_process_deaths <- function() {

  taken <- process_deaths$messages
  process_deaths$messages <- character(0)

  taken

}

#' Take the deaths recorded here and, for work run on them, on each daemon
#'
#' @description
#' This process's record ([take_process_deaths()]) and, when `on_daemons`,
#' each connected daemon's, read with one task on each, as the door's check
#' reaches them ([daemon_reports()]), and left empty. A daemon gone before
#' its task returns is not waited for: its death is the verb's to read from
#' the count of connected daemons.
#'
#' @param on_daemons Logical(1). Whether the work ran on the user's daemons
#'   (tune's folds on the resamples axis).
#' @return Character: the deaths' messages.
#' @keywords internal
#' @noRd
isolated_deaths <- function(on_daemons) {

  here <- take_process_deaths()

  ### tune runs the folds here when no daemons are set, whatever allow_par
  ### says
  if (!isTRUE(on_daemons) || !mirai::daemons_set(.compute = NULL) || connected_daemons() == 0L) {

    return(here)

  }

  ## A mirai_map, whose elements are plain mirai. Called through the
  ## namespace, which every daemon that ran tune's folds has loaded
  tasks <- unclass(mirai::everywhere(
    get("take_process_deaths", envir = asNamespace("horizons"))(),
    .compute = NULL
  ))

  while (any(vapply(tasks, mirai::unresolved, logical(1))) && connected_daemons() > 0L) {
    Sys.sleep(DISPATCH_POLL_SECONDS)
  }

  there <- lapply(tasks, function(task) {
    if (!mirai::unresolved(task) && is.character(task$data)) task$data else character(0)
  })

  c(here, unlist(there, use.names = FALSE))

}

## ---------------------------------------------------------------------------
## The window: units of work on the daemons, a window at a time
## ---------------------------------------------------------------------------

#' Run units of work on the daemons, a window at a time
#'
#' @description
#' The one window horizons runs its own tasks through: the configs axis's
#' configurations ([dispatch_configs()]), `fit()`'s members on its members
#' axis ([fit_member_worker()]) and a run's fold preparations
#' ([build_fold_stage()]). The units start in `order` (longest first, by a
#' cost estimate): with mirai's dispatcher a task starts in the order it was
#' submitted, so the short ones fill the daemons at the end. Each unit takes
#' `slots(i)` of the window's slots, one for a unit that is one task and
#' the width for a configuration or a member that runs its folds on inner
#' daemons ([resolve_parallel_axis()]), and the slots in flight are at most the daemons
#' connected, read again each round, so the window narrows when a daemon
#' leaves and widens when one joins. A unit whose slots are not free is
#' passed over for the next in `order` that fits, and stays first in line;
#' one wider than the daemons connected starts once nothing is in flight, so
#' a pool that shrank cannot strand it. Each is collected as it finishes and
#' the next submitted. Every wait the window makes goes through
#' [await_round()], so a window
#' left with no daemon stops the run rather than waiting for ever.
#'
#' What a task returns is read here ([task_value()]). A value is handed to
#' `collect()`. A `miraiError` is the task's own error, raised again as the
#' condition it was. Any other error value is the transport, and the window
#' stops the run itself, as `horizons_error_systemic` with the rows so far:
#' `errorValue` 19 is the daemon's death ([abort_task_ended()]), whose
#' message reads the out-of-memory count's rise since that unit was sent
#' ([oom_kills()]), so a kill the run met earlier is not given as its
#' cause. A daemon
#' that could not read a file the run wrote for it returns what went wrong
#' instead of a value, and the window stops the run on it the same way
#' ([abort_run_file_unread()]). A unit whose inner daemons fell ran again
#' on its own daemon in its task ([run_on_inner_daemons()]), so its value is
#' a value like any other. Every task that finished in a
#' pass is collected, and `pass()` then given them all, before the first that
#' ended in an error is raised, so a stop carries every row that came in with
#' it. A pool left with no daemon stops the run here too
#' ([abort_no_daemons()]).
#'
#' When the window exits by an error, an interrupt or a stop of its own, it
#' cancels every task still in flight (`mirai::stop_mirai()`). It is an
#' `on.exit()`, not a calling handler, so it runs on all three. A daemon
#' writes nothing (this session writes what each unit returns), so a unit
#' canceled or still running leaves nothing behind and its value is never
#' read. A configuration in an isolated fit stops at once, since its daemon
#' waits on the fit's process in R, and the process is ended as the wait is
#' left ([run_isolated()]); one inside another compiled fit stops only when
#' that fit returns, since the interrupt is raised once R checks for it.
#' Canceling needs mirai's dispatcher: without it `stop_mirai()` does
#' nothing and the task runs to its end, its value never read, which the verb
#' warns of ([daemons_dispatch()]).
#'
#' Each task sends a worker function and its arguments, not a closure: the
#' function's environment is horizons' namespace, which a daemon resolves to
#' its installed horizons, so nothing in this frame or the caller's travels.
#'
#' @param n Integer(1). The units.
#' @param order Integer. Their positions, in the order to start them.
#' @param task A function of a unit's position giving its task: a list with
#'   `call` (the call, quoted, naming the worker and its arguments) and
#'   `args` (the worker as `worker`, and the arguments).
#' @param collect A function of a unit's position and the value its task
#'   returned.
#' @param pass A function of the positions of the units collected in one
#'   pass, in the order they were collected, called once the pass's values
#'   are all collected and before any stop the pass raises; `NULL` for none.
#' @param label A function of a unit's position giving it for a stop's
#'   message: a list with `what` (e.g. `"configuration"`) and `id`.
#' @param rows_so_far A function of no arguments returning the results table
#'   a stop carries.
#' @param output_dir The run's `output_dir`, for a stop's message.
#' @param n_left Integer(1) or `NULL`. What is still to run, for a stop's
#'   message ([abort_no_daemons()]): `evaluate()`'s configurations, or
#'   `fit()`'s members; `NULL` counts the units not collected.
#' @param verb Character(1). The verb, for a stop's message.
#' @param slots A function of a unit's position giving the window's slots it
#'   takes, each a daemon: 1 for every unit by default.
#' @param call The frame a stop reports: the verb's.
#' @return `NULL`, invisibly, once every unit's value has been collected.
#' @keywords internal
#' @noRd
dispatch_units <- function(n, order, task, collect, label, rows_so_far, output_dir = NULL,
                           n_left = NULL, verb = "evaluate", slots = function(i) 1L, pass = NULL,
                           call = rlang::caller_env()) {

  tasks   <- list()
  waiting <- order
  n_done  <- 0L

  ## The out-of-memory count as each unit is sent, for its death's message:
  ## a kill counted before a unit started is not its cause. Turning inner
  ## daemons off is a remedy only where some unit runs on them.
  kills_at <- rep(NA_integer_, n)
  split    <- any(vapply(seq_len(n), slots, integer(1)) > 1L)

  no_daemons <- function() {
    abort_no_daemons(rows_so_far(), n_left %||% (n - n_done), output_dir, verb = verb, call = call)
  }

  ## On an error, an interrupt or a stop from the window itself; on its
  ## return nothing is in flight
  on.exit(mirai::stop_mirai(tasks), add = TRUE)

  repeat {

    ## Collect what has finished, the whole pass before any stop
    ended     <- NULL
    collected <- integer(0)

    for (key in names(tasks)) {

      if (mirai::unresolved(tasks[[key]])) next

      value        <- tasks[[key]]$data
      tasks[[key]] <- NULL

      ### A miraiError is an error value too; a run file the daemon could not
      ### read is neither, and stops the run as they do
      if (mirai::is_error_value(value) || inherits(value, "horizons_run_file_unread")) {
        if (is.null(ended)) ended <- list(value = value, i = as.integer(key))
        next
      }

      collect(as.integer(key), value)
      collected <- c(collected, as.integer(key))
      n_done    <- n_done + 1L

    }

    if (length(collected) > 0L && !is.null(pass)) pass(collected)

    if (!is.null(ended)) {
      if (inherits(ended$value, "horizons_run_file_unread")) {
        abort_run_file_unread(ended$value, label(ended$i), rows_so_far(), output_dir, verb = verb, call = call)
      }
      task_value(ended$value, function(value) {
        abort_task_ended(value, label(ended$i), rows_so_far(), output_dir, verb = verb,
                         kills = oom_kills() - kills_at[[ended$i]], split = split, call = call)
      })
    }

    if (n_done == n) return(invisible(NULL))

    ## Submit, in order, each unit whose slots are free: one that does not
    ## fit is passed over and stays first in line, and one wider than the
    ## pool starts once nothing is in flight
    width <- connected_daemons()
    busy  <- sum(vapply(names(tasks), function(key) slots(as.integer(key)), integer(1)))

    for (i in waiting) {

      if (busy >= width && width > 0L) break

      need <- slots(i)

      if (width == 0L || (busy + need > width && busy > 0L)) next

      waiting <- waiting[waiting != i]
      busy    <- busy + need
      spec    <- task(i)

      ### mirai() takes the call from a symbol bound to it; any other
      ### expression it would send as written
      task_call   <- spec$call
      kills_at[i] <- oom_kills()
      tasks[[as.character(i)]] <- mirai::mirai(task_call, .args = spec$args, .compute = NULL)

    }

    if (length(tasks) == 0L) no_daemons()

    await_round(tasks, no_daemons)

  }

}

#' Run configurations on the daemons, a window at a time
#'
#' @description
#' The configs axis's configurations through the window ([dispatch_units()]),
#' in the order the run starts them ([dispatch_order()]), each taking as many
#' of the window's slots as the daemons its folds run on (`inner`). Each task
#' carries its configuration's index and the path of the file `evaluate()`
#' wrote the payload to, which its daemon reads, so this session holds the
#' configurations and the path, and none of the data a running configuration
#' was given. A configuration's slice is appended to `finished$slices` as it
#' is collected, and what it says of its inner daemons
#' ([evaluate_config_worker()]) to `finished$inner`, by configuration. Once a
#' pass has collected every slice that came in, each is handed to `finish`,
#' which writes its checkpoint here, in this session, and may stop the run,
#' the window canceling what is in flight as it exits: so a stop carries
#' every configuration of the pass. Those that did not fail
#' ([slice_failure()]) are handed first, so a success that came in with
#' failures disarms the circuit breaker before they can trip it, and what
#' the breaker reads does not depend on the order within a pass.
#'
#' @param configs The configurations still to run, the payload's `configs`.
#' @param order Integer: the positions of `configs` in the order to start
#'   them ([dispatch_order()]).
#' @param inner Integer: the daemons each configuration's folds run on (the
#'   run's width), in the order of `configs`, which are the window's slots
#'   it takes.
#' @param payload_path Character(1). The absolute path of the file holding
#'   the payload every task reads ([evaluate_config_worker()]).
#' @param finished An environment whose `slices` the window appends each
#'   configuration's slice to, in the order they finish, and `inner` each
#'   one's record of its inner daemons, named by configuration.
#' @param rows_so_far A function of no arguments returning the results
#'   tables a stop carries: the configurations resumed and those in
#'   `finished$slices`.
#' @param finish A function of a configuration's position in `configs` and
#'   its slice, called once every slice of its pass is in `finished$slices`:
#'   `evaluate()`'s [finish_config()].
#' @param output_dir The run's `output_dir`, for a stop's message.
#' @param call The frame a stop reports: the verb's.
#' @return `NULL`, invisibly, once every configuration's slice is in
#'   `finished$slices`.
#' @keywords internal
#' @noRd
dispatch_configs <- function(configs, order, payload_path, finished, rows_so_far, finish, output_dir = NULL,
                             inner = rep(1L, nrow(configs)), call = rlang::caller_env()) {

  ### The task's call, quoted here: its names are the task's arguments
  task_call <- quote(worker(config_i, payload_path, inner))

  dispatch_units(
    n       = nrow(configs),
    order   = order,
    task    = function(i) {
      list(call = task_call,
           args = list(worker = evaluate_config_worker, config_i = i, payload_path = payload_path,
                       inner = inner[[i]]))
    },
    ## What the slice says of its inner daemons is kept apart from it
    collect = function(i, slice) {
      finished$inner  <- c(finished$inner, stats::setNames(list(attr(slice, "inner_daemons")), configs$config_id[i]))
      attr(slice, "inner_daemons") <- NULL
      finished$slices <- c(finished$slices, list(slice))
    },
    ## The pass's slices are the last collected; those that did not fail
    ## first
    pass    = function(collected) {
      slices <- utils::tail(finished$slices, length(collected))
      failed <- vapply(slices, function(slice) !is.null(slice_failure(slice)), logical(1))
      for (k in pass_finish_order(failed)) finish(collected[[k]], slices[[k]])
    },
    label   = function(i) list(what = "configuration", id = configs$config_id[i]),
    rows_so_far = rows_so_far,
    output_dir  = output_dir,
    slots       = function(i) inner[[i]],
    call        = call
  )

}

#' The order a pass's units are finished in: those that did not fail first
#'
#' @description
#' The window collects every unit that came in together before it finishes
#' any ([dispatch_units()]'s `pass`), and the circuit breaker reads them in
#' this order: a success that came in with failures disarms it before they
#' can trip it, so what the breaker reads does not depend on the order
#' within a pass. Ties keep the order they were collected in. The one rule
#' for both verbs' windows: `evaluate()`'s configurations
#' ([dispatch_configs()]) and `fit()`'s members.
#'
#' @param failed Logical, one per unit of the pass in the order collected:
#'   whether it failed, as the verb reads its own results.
#' @return Integer: positions in the pass.
#' @keywords internal
#' @noRd
pass_finish_order <- function(failed) {

  order(failed)

}

#' Stop the call because a task on the daemons ended without a result
#'
#' @description
#' A task's transport failed: its daemon died (`errorValue` 19), or another
#' error value came back in place of its result. Raised where the task is
#' read, by the window ([dispatch_units()]) and by the check of the
#' daemons at the door ([daemon_reports()]), with the rows so far, as every
#' other stop on the daemons is. Its message names the error value, and for
#' a death its cause as far as it is known ([death_cause_lines()]): memory,
#' when the out-of-memory count rose while the work ran.
#'
#' @param value The task's error value.
#' @param unit The unit the task ran, a list with `what` and `id`
#'   (`what` `"configuration"`, say), or `NULL` for the check at the door.
#' @param results The rows finished so far, carried as `results`.
#' @param output_dir The run's `output_dir`, or `NULL`.
#' @param verb Character(1). The verb that stops.
#' @param kills Integer(1). The out-of-memory count's rise while the work
#'   ran ([oom_kills()]), `NA` when it could not be read.
#' @param split Logical(1). Whether some unit of the window runs on inner
#'   daemons, for the remedy ([death_cause_lines()]); `FALSE` at the door.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_systemic`
#'   (kind `run`).
#' @keywords internal
#' @noRd
abort_task_ended <- function(value, unit, results, output_dir = NULL, verb = "evaluate",
                             kills = NA_integer_, split = FALSE, call = rlang::caller_env()) {

  code <- as.integer(value)
  died <- identical(code, 19L)
  what <- unit$what
  What <- if (!is.null(what)) paste0(toupper(substr(what, 1, 1)), substring(what, 2))
  id   <- unit$id

  abort_horizons(c(
    if (is.null(unit) && died) {
      "A mirai daemon stopped while {.fn {verb}} checked the daemons before the run ({.code errorValue} 19, Connection reset), so the run cannot go on."
    } else if (is.null(unit)) {
      "A task checking the daemons before the run ended in mirai's {.code errorValue} {code} rather than a result, so {.fn {verb}} cannot go on."
    } else if (died) {
      "The mirai daemon running {what} {.val {id}} stopped while it ran ({.code errorValue} 19, Connection reset), so {.fn {verb}} cannot go on."
    } else {
      "{What} {.val {id}}'s task ended in mirai's {.code errorValue} {code} rather than a result, so {.fn {verb}} cannot go on."
    },
    if (died) death_cause_lines(kills, split = split),
    resume_hint(results, output_dir)
  ), kind = "run", class = "horizons_error_systemic", results = results, call = call)

}

#' Stop the call because a daemon could not read a file the run wrote for it
#'
#' @description
#' On the configs axis each task reads the configurations' data from the
#' file `evaluate()` wrote in the run's directory (under `output_dir`, or
#' the session's `tempdir()` without one), and each configuration's daemon
#' its fold preparations from the same directory. A daemon that
#' cannot read one returns what went wrong instead of a value
#' ([evaluate_config_worker()], [fold_prep_worker()]). Every unit after it
#' would fail the same way, so the window stops the run here, as systemic,
#' with the rows so far, as it stops on a daemon's death
#' ([abort_task_ended()]). The message says what the axis needs: each daemon
#' reads the files at the paths this session gives it, so daemons on another
#' machine need an `output_dir` they share, and no other run is started into
#' the same `output_dir`, which would remove them.
#'
#' @param unread The daemon's value: a list of class
#'   `horizons_run_file_unread` with `path` (the file it was given),
#'   `reason` (what base R said when it read it) and `file` (what the file
#'   holds, e.g. `"the configurations' data"`).
#' @param unit The unit the task ran, a list with `what` and `id`.
#' @param results The rows finished so far, carried as `results`.
#' @param output_dir The run's `output_dir`.
#' @param verb Character(1). The verb that stops.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_systemic`
#'   (kind `run`).
#' @keywords internal
#' @noRd
abort_run_file_unread <- function(unread, unit, results, output_dir = NULL, verb = "evaluate",
                                  call = rlang::caller_env()) {

  path   <- unread$path
  reason <- unread$reason
  file   <- unread$file
  what   <- unit$what
  id     <- unit$id

  abort_horizons(c(
    "The mirai daemon running {what} {.val {id}} could not read {file} from {.path {path}}, so {.fn {verb}} cannot go on.",
    "x" = "{reason}",
    "i" = "Each daemon reads the configurations' data and their fold preparations at the paths this session gives it, in {.arg output_dir} or, without one, in this session's temporary directory, so daemons on another machine need an {.arg output_dir} on a file system they share with it, at that path. One {.arg output_dir} serves one run at a time, and a run started into it removes an earlier run's files.",
    resume_hint(results, output_dir)
  ), kind = "run", class = "horizons_error_systemic", results = results, call = call)

}

## ---------------------------------------------------------------------------
## Inner daemons: a long configuration's folds on daemons of its own
## ---------------------------------------------------------------------------
## At a width between 1 and the daemons, each configuration starts that many
## inner daemons inside its task, on its daemon's default profile, which tune reads and no
## other process sees (a daemon has no daemons of its own), and the window
## holds that many of its slots, so the cores busy stay within the user's
## daemons: the configuration's daemon waits in tune while its inner daemons
## fit the folds. The task that starts them resets them on its exit, however
## it ends; a daemon that dies takes them with it (mirai's autoexit). An inner
## daemon that dies costs its configuration time, not the run: the task runs
## it again on its own daemon, without them (run_on_inner_daemons()).

#' Start inner daemons on this daemon for its configuration's folds
#'
#' @description
#' Each inner daemon starts with this process's library paths, so it loads
#' the horizons this daemon runs, and with BLAS and OpenMP on
#' `ENGINE_THREADS`, set before they load ([launch_env()]). Waits for all
#' `n` to connect, polling, up to `seconds`; past it the profile is reset and
#' the configuration runs its folds here instead. Once they are connected,
#' each is set up as a daemon is for a unit ([prepare_worker()]: BLAS and
#' OpenMP pinned at run time too, data.table's threads, the engines' thread
#' options and the configuration's packages), through
#' `mirai::everywhere()`, whose settings outlast a daemon's cleanup and
#' which tune's tasks wait behind; this waits for it, so what the inner
#' daemons have completed is their set-up alone. The caller registers the
#' reset on its own exit before calling.
#'
#' @param n Integer(1). The inner daemons, at least 2.
#' @param models,selections The configuration's model and feature selection
#'   ([prepare_worker()]).
#' @param seconds Numeric(1). How long they have to connect.
#' @return Logical(1): `TRUE` when all `n` connected.
#' @keywords internal
#' @noRd
start_inner_daemons <- function(n, models, selections, seconds = INNER_START_SECONDS) {

  threads     <- as.character(ENGINE_THREADS)
  restore_env <- launch_env(c(R_LIBS               = paste(.libPaths(), collapse = .Platform$path.sep),
                              OMP_NUM_THREADS      = threads,
                              OPENBLAS_NUM_THREADS = threads))
  on.exit(restore_env(), add = TRUE)

  mirai::daemons(url = mirai::local_url(), .compute = NULL)
  mirai::launch_local(n, .compute = NULL)

  until <- Sys.time() + seconds

  while (connected_daemons() < n) {

    if (Sys.time() >= until) {
      mirai::daemons(0, .compute = NULL)
      return(FALSE)
    }

    Sys.sleep(DISPATCH_POLL_SECONDS)

  }

  ### everywhere() takes the call from a symbol bound to it, as mirai() does;
  ### the pin is kept, since the inner daemons end with the task
  setup <- quote({
    prepare(models, selections)
    NULL
  })
  mirai::everywhere(setup, .args = list(prepare = prepare_worker, models = models, selections = selections),
                    .compute = NULL)[]

  TRUE

}

#' Run a configuration on its inner daemons, reading their deaths
#'
#' @description
#' tune does not raise an inner daemon's death: it binds the dead task's
#' value, which fails the configuration with dplyr's "Argument 1 must be a
#' data frame", or, inside a Bayesian iteration, ends the search quietly.
#' So the inner daemons connected are read after the configuration, on its
#' return and on its error, and fewer than `n` is a death: the value is then
#' the death's record, which the bracket answers by running the unit again
#' without them ([run_on_inner_daemons()]). The out-of-memory count is read
#' before the work and put on the record ([oom_kills()]), for the note.
#'
#' @param expr The configuration's work.
#' @param n Integer(1). The inner daemons connected before it.
#' @param id Character(1). The configuration's id.
#' @return The value of `expr`, or a list of class
#'   `horizons_inner_daemon_died` holding `id`, `started` (`n`),
#'   `connected` (those left) and `oom_kills` (the out-of-memory count's
#'   rise while it ran, `NA` when it could not be read).
#' @keywords internal
#' @noRd
watch_inner_daemons <- function(expr, n, id) {

  kills_before <- oom_kills()

  died <- function() {
    structure(list(id = id, started = n, connected = connected_daemons(), oom_kills = oom_kills() - kills_before),
              class = "horizons_inner_daemon_died")
  }

  value <- rlang::try_fetch(expr, error = function(e) if (connected_daemons() < n) died() else rlang::zap())

  if (!inherits(value, "horizons_inner_daemon_died") && connected_daemons() < n) died() else value

}

#' Run a unit's work in its task, its folds on inner daemons when the width
#' asks for them
#'
#' @description
#' The bracket both verbs' workers put around their unit
#' ([evaluate_config_worker()], [fit_member_worker()]). With `inner` above
#' one it starts that many inner daemons on this daemon's own profile
#' ([start_inner_daemons()]), the reset registered before they start, so
#' they are reset as this returns, however it ends; a pool that does not
#' come up runs the folds here. It runs `run(on_inner)`, with `on_inner`
#' whether they connected, which the unit passes to tune as `allow_par`,
#' reading an inner daemon's death ([watch_inner_daemons()]), and counts
#' the tasks the inner daemons ran for the unit past their set-up. The one
#' writer of the record [log_inner_daemons()] reads for both verbs.
#'
#' When an inner daemon dies, the inner daemons left are reset, so their
#' memory is free, and the unit runs again here, on its own daemon, without
#' them: once, since the second run has no inner daemons to lose, and a
#' death during it is this daemon's own, which the window stops the run on.
#' The unit's results do not depend on whether it was split (every draw is
#' seeded from the run's seed and its own name), so the second run's value
#' is the unsplit one; the first's is dropped whole, and never reached the
#' session.
#'
#' @param run A function of one logical, `on_inner`: the unit's work.
#' @param inner Integer(1). The daemons the unit's folds run on (the run's
#'   width).
#' @param config_row The unit's configuration, a one-row data frame: its
#'   `model`, `feature_selection` and `config_id`.
#' @return The value of `run()`, with the attribute `"inner_daemons"`:
#'   `daemons` (`inner`), `started` (whether they connected), `completed`
#'   (the tasks they ran for it, past their set-up, 0 when it ran again),
#'   `died` (the inner daemons that stopped while it ran, 0 when none did)
#'   and `oom_kills` (the out-of-memory count's rise over the first run when
#'   one stopped, `NA` otherwise or when it could not be read).
#' @keywords internal
#' @noRd
run_on_inner_daemons <- function(run, inner, config_row) {

  on_inner <- FALSE

  if (inner > 1L) {
    on.exit(mirai::daemons(0, .compute = NULL), add = TRUE)
    on_inner <- start_inner_daemons(inner, config_row$model, config_row$feature_selection)
  }

  ## The tasks the inner daemons ran before the unit (their set-up), so its
  ## record counts only its own
  inner_completed <- function() as.integer(mirai::info(.compute = NULL)[["completed"]])
  before          <- if (on_inner) inner_completed() else 0L

  value <- if (on_inner) watch_inner_daemons(run(TRUE), inner, config_row$config_id) else run(FALSE)
  died  <- NULL

  if (inherits(value, "horizons_inner_daemon_died")) {

    ## The unit again, on this daemon alone: the inner daemons left are
    ## reset first, so their memory is free while it runs
    died  <- value
    mirai::daemons(0, .compute = NULL)
    value <- run(FALSE)

  }

  attr(value, "inner_daemons") <- list(daemons   = as.integer(inner),
                                       started   = on_inner,
                                       completed = if (on_inner && is.null(died)) inner_completed() - before else 0L,
                                       died      = if (is.null(died)) 0L else as.integer(died$started - died$connected),
                                       oom_kills = if (is.null(died)) NA_integer_ else died$oom_kills)

  value

}

#' Configurations' slices in configuration order
#'
#' @param slices List of configurations' slices.
#' @param config_ids Character. Every configuration's id, in configuration
#'   order.
#' @return `slices`, ordered as `config_ids`.
#' @keywords internal
#' @noRd
in_config_order <- function(slices, config_ids) {

  ids <- vapply(slices, function(slice) slice$results$config_id, character(1))

  slices[order(match(ids, config_ids))]

}

## ---------------------------------------------------------------------------
## Thread pinning
## ---------------------------------------------------------------------------

#' Pin BLAS, OpenMP, data.table and the engines' threads in this process
#'
#' @description
#' The one set-and-restore of every thread count horizons pins, for the
#' session before dispatch (in the parent, before workers are forked or
#' spawned) and for each daemon a unit's task sets up (`prepare_worker()`),
#' so a daemon, which is the user's, is left as the task found it.
#' OpenBLAS reads its thread count when it loads, so setting
#' `OPENBLAS_NUM_THREADS` inside a worker after the library is loaded is dead
#' code (proven 2026-09-15: the environment variable changed nothing, the
#' runtime call did). `RhpcBLASctl` provides the runtime call and is a
#' Suggests; without it a process relies on the environment variables being
#' set before R starts. The engines' thread options are the ones
#' `MODEL_SPECS` declares (`engine_thread_options()`), set to one.
#'
#' @return A function that restores the previous settings; call it from
#'   `on.exit()`.
#' @keywords internal
pin_threads <- function() {

  restore <- list(blas = pin_blas_threads())

  if (requireNamespace("data.table", quietly = TRUE)) {

    restore$dt <- data.table::getDTthreads()
    data.table::setDTthreads(1L)

  }

  restore$options <- options(engine_thread_options())

  function() {

    restore$blas()

    if (!is.null(restore$dt)) data.table::setDTthreads(restore$dt)

    options(restore$options)

    invisible(NULL)

  }

}

#' Pin BLAS and OpenMP to one thread in this process, at run time
#'
#' @description
#' The one runtime pin of BLAS and OpenMP, for every process that fits: the
#' session before dispatch ([pin_threads()]), and each daemon set up
#' for a unit ([prepare_worker()]): a configs-axis configuration's daemon, a
#' fold preparation's and a members-axis member's while its task runs, and a
#' split configuration's or member's inner daemons ([start_inner_daemons()]),
#' so a configuration computes alike wherever its folds and its final fit
#' run. `RhpcBLASctl` makes the call and is a
#' Suggests; without it nothing is pinned here, and a process keeps the
#' threads it started with ([blas_pinnable()]).
#'
#' @return A function of no arguments that puts both counts back as they
#'   were.
#' @keywords internal
#' @noRd
pin_blas_threads <- function() {

  restore <- list()

  if (blas_pinnable()) {

    restore$blas <- tryCatch(RhpcBLASctl::blas_get_num_procs(), error = function(e) NULL)
    restore$omp  <- tryCatch(RhpcBLASctl::omp_get_max_threads(), error = function(e) NULL)

    tryCatch(RhpcBLASctl::blas_set_num_threads(1L), error = function(e) NULL)
    tryCatch(RhpcBLASctl::omp_set_num_threads(1L),  error = function(e) NULL)

  }

  function() {

    if (!is.null(restore$blas)) {
      tryCatch(RhpcBLASctl::blas_set_num_threads(restore$blas), error = function(e) NULL)
    }

    if (!is.null(restore$omp)) {
      tryCatch(RhpcBLASctl::omp_set_num_threads(restore$omp), error = function(e) NULL)
    }

    invisible(NULL)

  }

}

#' Whether BLAS and OpenMP can be pinned at run time here
#'
#' @return Logical(1): `TRUE` when `RhpcBLASctl` is installed.
#' @keywords internal
#' @noRd
blas_pinnable <- function() {

  requireNamespace("RhpcBLASctl", quietly = TRUE)

}
