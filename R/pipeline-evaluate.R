#' Evaluate Model Configurations
#'
#' @description
#' Evaluates all model configurations from `configure()` against held-out test
#' data. Each configuration is tuned via grid search (optionally followed by
#' Bayesian optimization), evaluated on the test set, and ranked; one metric
#' does both the tuning and the ranking. The best configuration is stored for
#' downstream use by `fit()`.
#'
#' @details
#' The train/test split and the folds are drawn at random over rows,
#' stratified on the outcome, so related samples (replicates under distinct
#' ids, cores of one field) can fall on both sides; grouped validation is
#' planned.
#'
#' @param x A `horizons_data` object with `config$configs` populated by
#'   `configure()`.
#' @param metric Character. The metric that chooses each configuration's
#'   hyperparameters and ranks the configurations. One of `"rmse"`,
#'   `"rrmse"`, `"rsq_trad"`, `"ccc"`, `"rpd"`, `"mae"` (see "Metrics").
#'   The Bayesian search optimizes it, the candidate best on it is kept, and
#'   the configurations are ranked by its cross-validated value at those
#'   hyperparameters (its `"cv"` row in `evaluation$metrics`); the test-set
#'   values are reported but never used for selection, so they remain
#'   honest held-out estimates.
#'   It is recorded as `evaluation$metric`, and [fit()] ranks by it
#'   unless given another. The prune gate reads RPD whatever it is. Default
#'   `"rmse"`.
#' @param prune Logical. If TRUE, skip Bayesian optimization for configs
#'   whose grid-search RPD falls below `prune_threshold`, giving them the
#'   status `"search_skipped"`. When there is no Bayesian stage there is
#'   nothing to skip, so the config's status is `"success"`:
#'   when `configure()` set `bayesian_iter = 0`, and when the grid holds the
#'   model's whole search space (always for plsr, whose components share one
#'   fit, and for any small space of whole numbers). Either way, whether each
#'   config fell below the threshold is recorded in
#'   `evaluation$search$below_prune_threshold` (with the threshold in
#'   `evaluation$scoring$settings$prune_threshold`), and `fit()` warns when
#'   every member it fits did.
#'   Default TRUE.
#' @param prune_threshold Numeric. RPD threshold for pruning. Configs with
#'   grid-search RPD below this value skip Bayesian optimization but still
#'   receive test-set metrics from grid-search best. Default 1.0 (the
#'   "no better than the mean" line).
#' @param seed `NULL` or a whole number: the run's seed. Every draw (the
#'   train/test split, the CV folds and each configuration's stages) is
#'   seeded from it and its own name, so a configuration's results depend on
#'   the seed alone, not on the other configurations, the order they run in,
#'   the workers or the session's generator (for `cubist`, because each of
#'   its fits runs in a process of its own; see the reproducibility note in
#'   [configure()]).
#'   `NULL` (the default) takes the
#'   seed the object records (a [select_training()] result's), else one
#'   integer from the session's random stream, which is left where it was:
#'   `set.seed()` before the call chooses it, and calls with nothing drawn
#'   between them repeat. A seed drawn from the session is printed in the
#'   tree. The seed is recorded as `evaluation$seed`, and [fit()] and
#'   [ensemble()] take it unless given one.
#' @param control A [control_horizons()] object: how the run goes, and,
#'   through `isolate`, `no_improve` and `response_bound`, part of what it
#'   computes (see [control_horizons()]). `evaluate()` reads `allow_par`,
#'   `workers_per_config`, `optimize_order`, `output_dir`, `verbose`,
#'   `debug`, `breaker`, `keep_traces`, `isolate`, `threads`, `no_improve`
#'   and `response_bound`, and refuses any other field that is set. The
#'   control it ran with, defaults filled in, is recorded as
#'   `evaluation$control`.
#'
#' @section Metrics:
#' Each configuration is scored on six metrics, on the outcome's original
#' scale: on the test set and as the mean over the cross-validation folds at
#' its chosen hyperparameters, each a row of `evaluation$metrics` (`set`
#' `"test"` and `"cv"`; see "The results tables"). [fit()]'s members and
#' [ensemble()] are scored on the same six.
#'
#' * `rmse`: the root mean squared error. Lower is better.
#' * `rrmse`: the RMSE as a percentage of the mean measured value. Lower is
#'   better.
#' * `rsq_trad`: R², 1 - SSE/SST, the sum of squared errors over the sum of
#'   squares of the measured values about their mean, subtracted from 1
#'   (yardstick's `rsq_trad()`). Higher is better, and a perfect fit is 1.
#'   It counts every difference between the predicted and measured values,
#'   so predictions that are biased (too high or too low by the same amount)
#'   or compressed (pulled toward the mean) score below 1 even when they are
#'   perfectly correlated with the measured values, where the squared
#'   correlation would be 1. It is 0 for predictions no closer than the
#'   measured values' mean, negative for predictions further off, and `-Inf`
#'   on a set whose measured values are all the same, since SST is then 0.
#'   A fold where it is `-Inf` counts as a fold without it, as for any
#'   metric whose value on a fold is not finite: its cross-validated mean is
#'   `NA`, and under `metric = "rsq_trad"` a hyperparameter candidate with
#'   such a fold takes no part in the choice.
#' * `ccc`: Lin's concordance correlation coefficient, the agreement between
#'   measured and predicted values. Higher is better. It is undefined (`NA`)
#'   on a fold whose predictions or measured values are all the same, so
#'   under `metric = "ccc"` a hyperparameter candidate with such a fold takes
#'   no part in the choice, and a configuration with no grid candidate that
#'   has it on every fold fails (see "Failed configurations").
#' * `rpd`: the standard deviation of the measured values over the RMSE.
#'   Higher is better; about 1 is no better than predicting the mean.
#' * `mae`: the mean absolute error. Lower is better.
#'
#' `metric` chooses each configuration's hyperparameters and ranks the
#' configurations. The prune gate (`prune_threshold`) and [fit()]'s
#' CV-above-test check read RPD whatever `metric` is.
#'
#' The test-set and training-set readings score the predictions bounded as
#' [predict()] delivers them: a prediction above the response upper bound
#' is scored at it, the bound taken from the training part by [fit()]'s rule
#' (`max + (RESPONSE_BOUND_MARGIN - 1) * (max - anchor)`; see [fit()]'s
#' Value) and recorded as `evaluation$response_bound`. Each reading's
#' `n_bounded` counts the predictions the bound changed; a configuration
#' whose count is above zero has a note saying so, with the largest value
#' the bound replaced, and `evaluate()` warns once, with class
#' `horizons_warning_applicability`, naming them. The cross-validated
#' readings are never bounded, so the ranking sees each configuration's
#' upper tail. `control_horizons(response_bound = FALSE)` scores without
#' the bound; a back-transformed prediction that then overflows makes the
#' metrics of its set not finite, and a note says why.
#'
#' @section The results tables:
#' `evaluate()` records its results as six tables on the `evaluation` slot,
#' each keyed by `config_id` and holding `outcome`, the outcome column's
#' name:
#'
#' * `results`: one row per configuration, with its `status` and
#'   `runtime_secs`. `status` is `"success"` (scored, its search run),
#'   `"search_skipped"` (scored, its Bayesian search skipped because its best
#'   grid RPD fell below `prune_threshold`), `"failed"` (see "Failed
#'   configurations") or, on [fit()]'s cold start, `"not_evaluated"`.
#'   `"success"` says only that the configuration ran and was scored, not
#'   how good its model is: a configuration below `prune_threshold` is a
#'   success when there was no Bayesian search to skip. Its metrics say how
#'   good it is. `"search_skipped"` says, in addition, that its best grid
#'   RPD fell below the threshold.
#' * `metrics`: eighteen rows for each scored configuration, a
#'   cross-validated (`set` `"cv"`), a test-set (`"test"`) and a
#'   training-set (`"train"`) row for each metric (`.metric`, `.estimate`),
#'   and none for one that was not. A cross-validated row is the mean over
#'   the folds at the chosen hyperparameters, with its standard error
#'   (`std_err`). A test-set row is one reading of the held-out test rows,
#'   and a training-set row one reading of the training rows by the model
#'   fitted on them at those hyperparameters, each with no standard error
#'   and with `n_bounded`, the predictions the response bound changed (`NA`
#'   on a cross-validated row, and where the bound was not applied). A value
#'   that is not defined is a row with `.estimate` `NA`. `group` is `NA` on
#'   every row: each reading is pooled over the rows it was scored on.
#' * `params`: every tuned hyperparameter of every candidate the search
#'   scored (`candidate`, `parameter`, and `value`, a double whatever the
#'   parameter's type), with `chosen` `TRUE` on the candidate whose
#'   hyperparameters were kept.
#' * `search`: one row per configuration: `below_prune_threshold` (the
#'   prune gate's reading, `NA` when it did not run), and `bayes_iter` and
#'   `bayes_stop` (see "The Bayesian search's stopping rule").
#' * `notes`: one row per error, distinct warning and explanatory note of a
#'   configuration: its `type` (`"error"`, `"warning"`, or `"note"` for a
#'   line horizons writes to explain a value or a count), its root `class`
#'   (`NA` for a note, and for a warning known only from tune's record of
#'   it), its text (`note`), how often it arrived (`n`) and, for an error
#'   under `control_horizons(keep_traces = TRUE)`, its backtrace (`trace`).
#'   The progress tree shows each of a configuration's notes and horizons'
#'   own warnings, and other packages' warnings capped at the five most
#'   frequent; `notes` holds every one.
#' * `candidates`: every candidate the search scored, six rows each: its
#'   number within the configuration (`candidate`: the grid's candidates in
#'   the order tune reports them, then the Bayesian iterations'), its
#'   Bayesian iteration (`iter`, 0 for the grid), each metric's
#'   cross-validated `mean` and `std_err` over the folds it has a value on
#'   (`n`), and `chosen`. A candidate scored on fewer folds than were drawn
#'   is kept, with its `n`, though it takes no part in the choice.
#'
#' `evaluation$scoring` records once what every configuration was scored
#' under: the scoring `schema`, the `settings` (see "Checkpoints") and the
#' fingerprints of the training and test rows (`data`: `data_hash`,
#' `data_n_rows` and `data_fields` for the training rows, `trimmed_fields`
#' for the training rows a response trim set aside, whose outcomes set the
#' response bound, recorded when the bound is applied, and `test_n_rows` and
#' `test_fields` for the test rows).
#'
#' @section The Bayesian search's stopping rule:
#' Each configuration's Bayesian search stops once `no_improve` iterations in
#' a row have not improved on its best (`control_horizons(no_improve = )`,
#' default 10), tune's own rule. `evaluate()` says how many searches stopped
#' early, in its tree and as a note on the object's log, and
#' `evaluation$search` records for each configuration the iterations its
#' search began (`bayes_iter`) and why it ended (`bayes_stop`:
#' `"no_improve"`; `"completed"` when every iteration asked for ran; or
#' `"stopped_on_error"` when an error ended it and the iterations it
#' finished were kept; both `NA` when no search ran).
#' `no_improve = FALSE` runs
#' every iteration. The limit changes what a run computes, so a checkpoint
#' searched under another is not resumed.
#'
#' @section Checkpoints:
#' With `control_horizons(output_dir = )`, each config's results are
#'   written to `<output_dir>/checkpoints/<config_id>.rds` as it finishes, and
#'   a rerun into the same directory resumes from those files. A file holds
#'   its checkpoint format (`CHECKPOINT_FORMAT`, 3 since 0.14.0), the
#'   configuration's rows of the results tables, and the run's `scoring`
#'   record. The format is read first: a file written in an earlier format,
#'   by horizons 0.13.0 or earlier (one result row with no format marker) or
#'   by an earlier development build of 0.14.0, or by a later version in a
#'   later format, is dropped and its configuration evaluated again, with a
#'   line in the progress tree. It raises
#'   again the warnings the resumed configs raised when they ran, and
#'   records them and their notes on the `log`, as a run from the start
#'   would; another package's warnings stay in each configuration's `notes`.
#'   A parallel run needs none, but without one it checkpoints nothing (see
#'   "Parallelism" for the files its daemons read). A resumed configuration must have been scored on
#'   this run's training data (the outcome, the sample ids, which columns hold
#'   the `id`, `outcome` and `predictor` roles, and the outcome and predictor
#'   values) and on its test rows (their sample ids, outcome values and
#'   predictor values, which its test-set metrics were computed on), with
#'   the same outcome values on the training rows a response trim set aside
#'   when the response bound is applied (their sample ids and outcome
#'   values, which set the bound), and tuned with this run's settings
#'   (`cv_folds`, `grid_size`, `bayesian_iter`, the tuning ranges and the
#'   weight budget `max_weights` `configure()` recorded, `metric`, `prune`,
#'   `prune_threshold` when pruning, `seed`,
#'   `control_horizons(no_improve = )`, and `configure()`'s `sg_window`,
#'   `pca_threshold` and `outcome_range`), this run's response trim
#'   (`response_threshold`, `NA` when none was requested),
#'   `control_horizons(response_bound = )` and, when the grid has a `cubist`
#'   configuration, `control_horizons(isolate = )`, which
#'   decides its scores (see "Isolated fits"); either mismatch aborts,
#'   naming what differs. A checkpoint that does not record a setting this
#'   run records, written by an earlier version, is evaluated again. A run left
#'   to draw its seed from the session draws another in a new session, so
#'   its split moves: the refusal then names the seed the checkpoints were
#'   tuned with, to pass as `seed =`.
#'   So re-standardized spectra, a rescaled outcome, or another outcome on the
#'   same samples is refused rather than resumed, while adding a sibling
#'   response with `add_response()` or a `meta` column resumes. Keep one
#'   `output_dir` per outcome, and one run in it at a time: when its
#'   configurations go to the daemons a run keeps the configs' data in
#'   `<output_dir>/tmp/` while it runs and removes them as it exits, and a
#'   run removes any an earlier one left
#'   there (one killed outright leaves its own, and on Windows so can one
#'   stopped while a daemon was still reading them). A run also keeps there
#'   each fold's preparation for each feature selection its configurations
#'   need (see "Parallelism"), under a name keyed on the training data, the
#'   recipe settings and the seed: kept when the run stops before every
#'   configuration has its row (an interrupt, the circuit breaker, a failed
#'   write, a daemon's death), so a resumed run reuses them rather than
#'   preparing them again, and removed once every configuration has its row.
#'   A run removes those an earlier one left that it cannot use (another
#'   run's data, settings or seed), and prepares again one whose preparation
#'   failed, and one that cannot be read or holds another preparation, the
#'   last two with a note in the `log` and a line in the progress tree. A
#'   write to
#'   `output_dir` that fails (the directory, the manifest, a checkpoint, the
#'   configs' data or a fold's preparation) stops the run with
#'   `horizons_error_systemic`, naming the directory, the tables of the
#'   configurations finished so far as its `results`, at any width: this
#'   session writes every checkpoint, as each configuration comes back from
#'   its daemon. A checkpoint scored under an
#'   earlier scoring schema, or recording less of the data and settings
#'   than this run does, was written by an earlier version: it is
#'   dropped and its config re-evaluated. Checkpoints for configs no longer
#'   in the grid are dropped; a file that cannot be used is a note in the
#'   object's `log` and a line in the progress tree, and its config is
#'   re-evaluated.
#'
#' @section Parallelism:
#' With `control_horizons(allow_par = TRUE)`, `evaluate()` runs on the
#' [mirai](https://mirai.r-lib.org) daemons the caller has set: set them
#' before the call with `mirai::daemons(4)`, or for one call with
#' `with(mirai::daemons(4), evaluate(...))`. A `future::plan()` is not used.
#' With fewer than two daemons connected it runs sequentially and warns, with
#' class `horizons_warning_substitution`, naming the call that would set
#' them; the warning is also a row of the object's `log`. Without
#' `allow_par`, `evaluate()` runs in the calling process and never reads the
#' daemons; there `rf`, `xgboost` and `lightgbm` fit on
#' `control_horizons(threads = )` threads, one by default, and the results
#' are the same on any number. On the daemons each fits on one thread, so the
#' cores a parallel run uses are the daemons set, and `threads` above one
#' with `allow_par` is refused. It never sets, resizes or resets the
#' daemons. With `control_horizons(debug = TRUE)` it runs in this session
#' whatever `allow_par` says. On Windows, `xgboost` and `lightgbm` fits can
#' nearly stop while other processes keep every core busy, as more daemons
#' than cores do, and resume once the cores are free; the engines do this
#' outside horizons
#' ([#302](https://github.com/S-Leuthold/horizons/issues/302)).
#'
#' How a parallel run is laid out is two settings, fixed for the run and
#' printed in the progress tree as it starts:
#'
#' * `control_horizons(workers_per_config = )`, default 1: each
#'   configuration's cross-validation folds run on a group of that many
#'   daemons, and as many groups as fit run at once. A width above the
#'   daemons connected is clamped to them, which the tree says.
#' * `control_horizons(optimize_order = )`, default `TRUE`: configurations
#'   start longest first, by an estimate of each one's time (the seconds its
#'   model and feature selection took on a measured grid, scaled to the run's
#'   rows), so the short ones fill the daemons at the end; `FALSE` starts
#'   them in grid order. The rows come back in configuration order whatever
#'   order they ran in.
#'
#' The unit of parallel work is a fold: tune runs a configuration's folds as
#' tasks, each carrying every candidate of its grid stage or the one
#' candidate of a Bayesian iteration, so a group of `w` workers runs each of
#' tune's calls on `k` folds in `ceiling(k / w)` rounds, and workers past `k`
#' have no fold to run. At the default 5 folds only widths of 1 and 5 leave
#' no worker idle in the last round. How each width runs, with `n` the
#' daemons connected as the run starts:
#'
#' * 1: each configuration is one task on one daemon, tune running its folds
#'   in that task; `n` at a time.
#' * Between 1 and `n`: each configuration's task starts `w` daemons of its
#'   own (inner daemons) on its daemon's machine, for its folds, and takes
#'   `w` of the `n` daemons while it runs, its own daemon waiting in tune;
#'   `n %/% w` at a time, the remainder idle. A group lives on one machine:
#'   `evaluate()` does not place work, so on daemons spread over several
#'   machines each daemon's machine needs `w` free cores. The inner daemons
#'   start with the daemon's library paths and one BLAS and OpenMP thread,
#'   are set up for the configuration as its daemon is (the engines' thread
#'   options and the configuration's packages), and are reset when the
#'   configuration's task ends, however it ends; a daemon that dies takes
#'   them with it. Inner daemons that do not connect within a minute are
#'   reset, and the configuration runs its folds on its own daemon, with a
#'   note on the `log`. Each inner daemon is a process holding about one
#'   fold's data, and the configuration's daemon holds the folds' data while
#'   they run, so a width above 1 uses more memory, not more cores.
#' * `n` (or more, clamped): configurations run one at a time in this
#'   session, in the order above, and tune sends each one's folds to the `n`
#'   daemons directly, so no extra process starts.
#'
#' The progress tree's first line on the run says how many configurations
#' run at once on how many workers, the order, the workers the layout leaves
#' without work by construction (the remainder, empty groups when there are
#' fewer configurations than groups, and workers past the fold count), the
#' rounds of a tune call when the width does not divide the folds, and, when
#' there are fewer configurations than groups, the width that would use the
#' empty ones. `evaluation$layout` records it: `workers_per_config` (asked),
#' `width` (run), `groups`, `unused`, `order` and `reruns` (configurations
#' run again without their inner daemons, below); `NULL` for a run in this
#' session, and for one whose every configuration was resumed from
#' checkpoints, which runs none.
#'
#' Before any configuration runs, each fold's recipe is prepared once for
#' every configuration that shares its preprocessing and feature selection
#' (and, for a selection that reads the outcome, its response
#' transformation), with the training part's when a model's tuning
#' parameters are bounded by the predictors kept: a stage of its own, whose
#' line in the progress tree says how many preparations it built and how
#' many it reused. A configuration with no feature selection trains nothing
#' on a fold and has none. On a parallel run the preparations are tasks on
#' the daemons, one each, longest first, this session writing each as it
#' returns.
#'
#' When configurations go to the daemons (a width below `n`), the session
#' writes what every task shares (the configurations' data) to one file,
#' once, and each configuration's daemon reads it and its own fold
#' preparations from the same directory, so this session holds no copy of a
#' running configuration's data. With an `output_dir` the directory is
#' `<output_dir>/tmp/`; without one it is a directory of this call's own
#' under the session's `tempdir()`, removed whole however `evaluate()`
#' exits, so a large run without an `output_dir` needs the room there for
#' its fold preparations. Windows cannot delete a file another process
#' holds, so there an interrupted call waits up to five seconds for its
#' canceled tasks to let go of the files; one still held after that stays
#' until R exits, or in `output_dir` until the next call into it. The daemons read the files at the paths this
#' session gives them, so they must share its file system: true of local
#' daemons, and daemons on another machine need an `output_dir` on a file
#' system shared at that path. A daemon that cannot read a file stops the
#' run with `horizons_error_systemic`, the tables of the configurations
#' finished so far as its `results`. The data file is removed when `evaluate()` returns or stops.
#' At the full width each fold preparation's task carries its rows, and no
#' file is written but those `output_dir` keeps. Without an `output_dir`
#' and with no configuration sent to the daemons the preparations are held
#' in this session for the call.
#'
#' Every process that fits runs BLAS and OpenMP on one thread, as is usual
#' for a pool inside a pool: the inner daemons from their start, and each
#' daemon while a configuration's task or a fold preparation's runs on it,
#' set at run time through `RhpcBLASctl` and put back as the task ends. A
#' configuration's results are then the same at any width. Without
#' `RhpcBLASctl` a configuration's daemon keeps the threads it was started
#' with, so when those are more than one a configuration on inner daemons
#' can differ from the same run without them in floating-point rounding; the
#' run then says so once, in the progress tree and on the `log`, with how to
#' pin them: install `RhpcBLASctl`, or call
#' `Sys.setenv(OPENBLAS_NUM_THREADS = 1)` before `mirai::daemons()`.
#'
#' Results do not depend on the backend, the number of daemons, the width,
#' the order, which daemon runs a configuration or the order the work
#' finishes in: every draw is seeded from the run's `seed` and its own name,
#' where it is made, and each `cubist` fit runs in a process of its own (see
#' "Isolated fits" below), unless `control_horizons(isolate = FALSE)`;
#' without `RhpcBLASctl`, a configuration on inner daemons can differ in
#' rounding (above). The daemons' own seed (`mirai::daemons(seed = )`) has
#' no effect on them.
#'
#' ```
#' # Laptop: four cores, a short grid; each configuration's folds on all four.
#' mirai::daemons(4)
#' hd |> evaluate(control = control_horizons(allow_par = TRUE, workers_per_config = 4))
#'
#' # Thirty cores, one configuration per daemon, checkpointed.
#' mirai::daemons(30)
#' hd |> evaluate(control = control_horizons(allow_par = TRUE, output_dir = "output/run"))
#'
#' # Daemons for this call only.
#' with(mirai::daemons(4), evaluate(hd, control = control_horizons(allow_par = TRUE)))
#' ```
#'
#' Before dispatch, BLAS, OpenMP, data.table and ranger threads are pinned to
#' one in the calling process (via `RhpcBLASctl` when installed) and restored
#' on exit. Daemons are processes of their own: they start with the
#' environment variables the session had when `mirai::daemons()` was called
#' (`OMP_NUM_THREADS`, `OPENBLAS_NUM_THREADS`), not its in-process settings,
#' so a thread count set in the session with `options()` or `RhpcBLASctl`
#' does not reach them; each configuration's task, and each fold
#' preparation's, sets data.table's and ranger's threads to one itself, and
#' BLAS's and OpenMP's through `RhpcBLASctl` when it is installed, and puts
#' all four back as it ends. At any width the daemons load the *installed*
#' package, so a parallel run refuses, before anything is drawn, under
#' `devtools::load_all()`. Every daemon connected is then asked, one task
#' each, which horizons it loads and whether it can load the packages the
#' configurations need; a daemon on another version of horizons is refused
#' (`horizons_error_dependency`), and so is one that lacks a package
#' (`horizons_error_missing_package`, naming each and how many daemons lack
#' it). A daemon set with `maxtasks` spends one task on the check, and, when
#' tune's folds run on the daemons, two more for each Bayesian search of a
#' model whose fits are isolated, one before the search and one after.
#'
#' A daemon that dies stops the run with `horizons_error_systemic`, the
#' tables of the configurations finished so far as its `results` (and in
#' `output_dir`): when its
#' configuration's task comes back as mirai's `errorValue` 19, and at the
#' full width when fewer daemons are connected after a configuration than
#' before it, since tune reads a death as a failure of its own. That count
#' cannot tell a death from a daemon exiting under `maxtasks`, `idletime` or
#' `walltime`, so at the full width such an exit stops the run too; below
#' it, it narrows the dispatch. When work remains and no daemon is
#' connected, or at the full width fewer than two as a configuration starts
#' (tune would run it sequentially), the run stops with
#' `horizons_error_no_daemons` (also `horizons_error_systemic`), the tables
#' so far as its `results`: mirai does not start again a daemon that exits
#' under those settings, so set daemons without them for a long run, or
#' launch more with `mirai::launch_local()`. Two waits are tune's, not
#' `evaluate()`'s: a pool whose daemons all exit during one of tune's calls
#' at the full width waits inside tune, and a daemon whose library loses a
#' package after the check fails the configurations it runs there with
#' tune's "Argument 1 must be a data frame or a named atomic vector", which
#' does not name the package (below the full width it stops the run as
#' systemic). An inner daemon that stops while its configuration runs
#' (killed for memory, say) does not stop the run: the configuration runs
#' again on its own daemon, without inner daemons, once, which gives the
#' results the group would have given; its `w` daemons stay held until it ends, the
#' `log` notes it, with what the system counted of the cause (below), the
#' progress tree's summary says how many ran again, and
#' `evaluation$layout$reruns` counts them.
#'
#' When configurations on the daemons stop, by an error, an interrupt or a
#' stop of `evaluate()`'s own, it cancels the configurations still running.
#' Each configuration's checkpoint is written in this session as the
#' configuration comes back, so one the stop cancels writes nothing, and one
#' that had not come back yet is evaluated again by a resumed run; a checkpoint is
#' written whole or not at all, so one an interrupt reaches mid-write is
#' either complete or absent. A run stopped while its fold preparations run
#' cancels those still running the same way, at any width; a canceled one
#' writes nothing, since this session writes each. A configuration on inner
#' daemons ends them as its task is canceled. A configuration in an
#' isolated fit (each `cubist` fit; see "Isolated fits") stops at once, its
#' fit's process ended with it. One inside another compiled fit (an xgboost
#' fit, say) stops only when that fit returns, its daemon busy until then,
#' and writes nothing. At the full width the folds' tasks are tune's, which
#' `evaluate()` does not cancel: they run to their end on the daemons, and
#' write nothing. The cancellation and the longest-first start both need
#' mirai's dispatcher, which mirai keeps unless `dispatcher = FALSE` is set.
#' On daemons set that way the run goes as asked, but each configuration
#' goes to the next daemon in turn as it is sent, free or not, and those
#' running when the run stops go on to their end, their results not kept (no
#' checkpoint is written for them, so a resumed run evaluates them again),
#' while those queued behind them end as they start, since the configs'
#' data are gone. `evaluate()` warns of it once, with class
#' `horizons_warning_input`; the warning is also a row of the object's
#' `log`, and under `verbose` the progress tree's parallel line says "no
#' dispatcher" before any configuration runs, so a run that is stopped
#' shows it too. At the full width a run with fold preparations, which run
#' as tasks of the same kind, is warned of the same way.
#'
#' mirai relays no warning, message or output from a task. What a
#' configuration's unit records on a daemon reaches the `log` as on the
#' sequential path, and a warning raised in its task before the unit runs
#' (while the configuration's packages load, say) is kept in the
#' configuration's `notes`, with the unit's. Messages and printed output
#' are not relayed, and a warning raised while a daemon loads horizons
#' itself is dropped.
#'
#' `evaluate()` does not check memory: how many daemons to set, and how
#' wide each configuration's group is, is the user's. Each daemon holds a
#' copy of the run's data and, while it fits a model whose fits are
#' isolated, that fit's process beside it, and a configuration on inner
#' daemons adds them (above). When a run needs more memory than the machine
#' or its job allows, then depending on the system it slows down while
#' memory swaps, or a daemon is killed (by the kernel's out-of-memory
#' killer, or by the job's memory limit, and the kill can stop this session
#' too, with no message), or an allocation fails with an R error. A daemon
#' of the pool that dies stops the run as above; an inner daemon that dies
#' costs its configuration a second run (above). When a configuration's
#' task dies the stop says memory ran out when the system counted an
#' out-of-memory kill while the configuration ran (Linux, with cgroup v2),
#' and otherwise names the usual causes, memory or an engine crashing, and
#' claims neither. At the full width, where a daemon exiting under
#' `maxtasks` looks the same, it says fewer daemons were connected after the
#' configuration than before it, and says memory ran out only when the count
#' rose. A stopped run keeps the configurations that finished in
#' `output_dir`, and calling `evaluate()` again with it, on fewer daemons,
#' resumes from them.
#'
#' @section Isolated fits:
#' A model whose engine keeps state from one fit to the next in the process
#' that fits it is fitted in a process of its own, started for that one fit
#' and ended once the fitted model is back: `cubist`, whose Cubist C code
#' carries the generator behind its neighbor step's distance cutoff, and
#' memory, across fits. Its results then depend on the seed alone, and a
#' long run's memory does not grow with its fits. The fitted model comes
#' back to the process that asked for it and predicts there. This holds
#' wherever the fit runs: in this session, on a configuration's daemon, or in
#' one of tune's fold tasks at the full width or on inner daemons, where each daemon fitting
#' a `cubist` fold has its fit's process beside it. Starting the process
#' costs about 0.7 s a fit, measured on Linux. A fit's warnings and errors are raised
#' in the process that asked, with their classes, so a configuration records
#' them as it would. A fit's process that ends without its result (killed,
#' most often for memory) fails its configuration, whatever fold or stage it
#' was, its `error` note saying so, and that memory ran out when the
#' system counted it (see "Parallelism"), with `class`
#' `horizons_error_process_died`, and the run goes on, since no daemon died.
#' `control_horizons(isolate = FALSE)`, or `options(horizons.isolate =
#' FALSE)`, fits them in the process that runs the configuration instead;
#' the tree says which models were isolated, or that isolation was off, and
#' a run with it off records a note on the `log`.
#'
#' @section Response outliers:
#' When `validate()` was asked to remove response outliers
#' (`remove_outliers = TRUE` or `"response"`), it records the request and
#' removes nothing on labels. `evaluate()` draws its train/test split on the
#' untrimmed rows, computes Tukey fences (`validate()`'s
#' `response_threshold` times the IQR) from the training partition's
#' outcome values alone, and drops the training rows outside them before
#' the CV folds are drawn. Test rows are never removed on their labels, so
#' the test metrics describe the population the model will meet, extremes
#' included. `n_train` counts the training rows left after the trim, and
#' `evaluation$response_trim` records it: the `outcome`, `method` and
#' `threshold`, `fences_from` (`"training"`), the `lower` and `upper`
#' fences, `n_training` (the training rows the fences were computed over),
#' `trimmed_ids`, and `skipped` (`NA`, or why no fences could be drawn, in
#' which case nothing is trimmed and `evaluate()` warns). `fit()` reuses
#' the split and those ids. The CV assessment folds are drawn from the
#' trimmed training rows, so the cross-validated metrics (and the ranking
#' on them) describe the trimmed population; the test metrics do not.
#'
#' @section Failed configurations:
#' Before anything runs, `evaluate()` refuses configurations whose model's
#' engine or feature-selection step needs a package that is not installed,
#' naming each package and what needs it (`horizons_error_missing_package`).
#' Each configuration runs as one unit. A failure in any of its steps fails
#' that configuration alone: its `results` row has `status` `"failed"`, and
#' its `error` row in `notes` names the step and the cause ("Grid search
#' failed: ...") with the root `class` of the failure and, with
#' `control_horizons(keep_traces = TRUE)`, the backtrace as text in `trace`;
#' it has no `metrics`, `params` or `candidates` rows.
#' Each fold's recipe is prepped once, before any configuration runs, for
#' every configuration that reads it, so a recipe step (a feature
#' selection's, say) that fails while a fold is prepped fails every
#' configuration that reads that preparation, with the step's own class and
#' words; one that fails only inside the final fit is
#' reproduced by prepping the recipe once on the training part. A failure
#' tune keeps only as text (a model's fit failing inside tuning) is
#' `horizons_error_run`. A hyperparameter candidate without a value of
#' `metric` on every cross-validation fold drawn (a fold its model failed
#' on, or one where the metric is undefined: for `"ccc"` one whose
#' predictions or measured values are all the same, for `"rsq_trad"` one
#' whose measured values are all the same, for `"rrmse"` one whose measured
#' values average 0) takes no part in the choice of hyperparameters, nor one without RPD on
#' every fold in the prune gate, and a configuration with no grid candidate
#' that has `metric` on every fold fails, its message naming the metric; a
#' cross-validated mean is kept only when it covers every fold, so every
#' ranked value is on the same folds (#101). A
#' configuration whose final fit on the training part fails is failed too
#' (#102). An error that is not the
#' configuration's own (an input or dependency error, or a bug in horizons)
#' stops the call. So does a failure every configuration would share: when
#' the first configurations to run fail the same way (3 of them by default,
#' `control_horizons(breaker = )`, `FALSE` to run every configuration), and
#' between them span two of the models, the transformations, the
#' preprocessing methods and the feature selections, each of these the grid
#' has more than one of, `evaluate()` stops with `horizons_error_systemic`,
#' the tables so far as its `results`, and their failures are not
#' checkpointed. A failure that belongs to one model, one transformation,
#' one preprocessing method or one feature selection (one selection's fold
#' preparation, say) never stops the run, whatever order the configurations
#' run in: its configurations fail, and the rest run. The first
#' configurations are the first to finish, in the order the run starts them
#' (see "Parallelism"), and a stop cancels those still running. A daemon that lacks a package the
#' configurations need, which this session has, is refused before the run
#' (`horizons_error_missing_package`, see "Parallelism"); one found lacking
#' it mid-run stops the run as systemic below the full width, and at it
#' fails the configurations it runs with tune's error. An
#' isolated fit whose process dies fails its configuration with
#' `horizons_error_process_died` (see "Isolated fits").
#' So does a daemon that dies, during a Bayesian iteration too (see
#' "Parallelism"). When some configurations failed and
#' the rest are returned, one `horizons_warning_partial_failure` names them
#' with each distinct cause. A configuration whose Bayesian search stopped
#' early keeps the iterations it finished; one whose search failed before any
#' iteration, or added nothing to the grid, keeps the grid's choice. Either
#' says so in its `notes` and is named in one
#' `horizons_warning_substitution`. A configuration whose feature-selection
#' step kept every band (`horizons_warning_substitution`), confirmed nothing
#' (`horizons_warning_quality`) or had too few bands to select from
#' (`horizons_warning_skipped`) is named in that topic's warning, whatever
#' the model: what the step did is read from the final fit's recipe. With
#' `control_horizons(debug = TRUE)` nothing is contained: the first failure,
#' inside tuning included, stops the call with its backtrace, and the
#' Bayesian search is not fallen back from.
#'
#' @section When every configuration fails:
#' `best_config` is chosen from the configs that succeeded or, when none did,
#' from the configs whose Bayesian search was skipped (status
#' `"search_skipped"`) that carry a cross-validated value of `metric`. A
#' config without a value of `metric` is left out of the ranking, with one
#' `horizons_warning_skipped` naming it. When configs were evaluated but none
#' has a value of `metric`, `evaluate()` returns with `best_config` `NA` and
#' that warning, and `fit()` asks for another `metric`.
#'
#' When every config failed, `evaluate()` aborts with class
#' `horizons_error_all_configs_failed` (and `horizons_error_run`). The
#' message lists the distinct error messages (the first three, each with the
#' configs that raised it) and names any configs that were loaded from
#' checkpoints in `output_dir` rather than run, since calling `evaluate()`
#' again resumes them instead of re-running them. The results tables, each
#' failure's `error` row in `notes` included, travel on the condition as
#' `results`, because `evaluate()` aborts before it assigns `x$evaluation`;
#' after an uncaught abort, `rlang::last_error()$results` recovers them
#' without re-running.
#'
#' A failure the first configurations share across the grid (see "Failed
#' configurations") stops the call earlier, with `horizons_error_systemic`
#' (also `horizons_error_run`) and the tables of the configurations
#' finished so far as its `results`; with
#' `control_horizons(breaker = FALSE)` every configuration runs and the call
#' ends in the all-failed abort instead. Both carry `results`, so a loop over
#' subsets can catch `horizons_error_run`, tolerate a subset that fails
#' either way, and keep its errors:
#'
#' ```
#' runs <- lapply(subsets, function(hd) {
#'   tryCatch(
#'     evaluate(hd, control = control_horizons(verbose = FALSE)),
#'     horizons_error_run = function(e) e$results
#'   )
#' })
#'
#' # A horizons_eval for each subset that ranked, and the results tables so
#' # far for each subset that failed.
#' failed <- runs[!vapply(runs, inherits, logical(1), "horizons_eval")]
#' ```
#'
#' @return A `horizons_eval` object (inherits from `horizons_data`) with the
#'   results tables (see "The results tables"), `evaluation$scoring`,
#'   `evaluation$best_config`, `evaluation$split`, and
#'   associated metadata populated, including `evaluation$layout` (how the
#'   run was laid out across the daemons, `NULL` when sequential or every
#'   configuration was resumed; see
#'   "Parallelism"), `evaluation$workers` (the daemons connected when the
#'   run began; 1 when sequential) and `evaluation$recipe` (the
#'   `sg_window`, its width in cm-1 on the evaluated axis as `sg_window_cm`,
#'   and the `pca_threshold` every config's recipe ran with) and
#'   `evaluation$response_trim` (the training-partition response trim, or
#'   `NULL` when none was requested; see "Response outliers"). Test-set
#'   predictions are clamped to `configure()`'s `outcome_range` before they
#'   are scored, as are the tuning predictions of a transformed response,
#'   which are back-transformed first. Aborts, before any config runs, when
#'   `configure()`'s `sg_window` is not narrower than the spectrum, when the
#'   grid holds a Savitzky-Golay method (`"sg"`, `"deriv1"`, `"deriv2"`,
#'   `"snv_deriv1"`, `"snv_deriv2"`) and the wavenumber axis has a gap in it
#'   (a spacing over three times the median and over 30 cm-1, such as a band
#'   deleted upstream; `standardize(remove_water = TRUE)` masks its bands
#'   and leaves no gap), since the
#'   window would run across the gap as if its two sides were neighbors
#'   (`"raw"` and `"snv"` run), and, with class
#'   `horizons_error_input`, when an observed outcome lies outside
#'   `outcome_range` or is infinite, or when `metric = "rrmse"` under a range
#'   whose lower bound is negative (the mean outcome it divides by can then be
#'   zero or negative) (#76). Also with class `horizons_error_input`, it
#'   aborts when the outcome has zero variance: before the split, when every
#'   observed value is the same, and after it, when every training row left
#'   by the split and the response trim has the same value, since every
#'   config would then be tuned on a constant. The message names the outcome,
#'   the value and how many rows have it (#132). Called on an object that
#'   has already been through `fit()` or `ensemble()`, it returns a
#'   `horizons_eval` whose `models` and `ensemble` slots are empty again,
#'   since both were built on the evaluation it replaces.
#'
#' @seealso [collect_metrics()][evaluation_accessors], [collect_notes()][evaluation_accessors]
#'   and [show_best()][evaluation_accessors], which read the results tables;
#'   [print()][print.horizons_data()] and [summary()][summary.horizons_data()],
#'   which show them.
#'
#' @export
evaluate <- function(x,
                     metric          = "rmse",
                     prune           = TRUE,
                     prune_threshold = 1.0,
                     seed            = NULL,
                     control         = control_horizons()) {

  start_time <- Sys.time()

  ## The caller's random state is left as found: every draw that shapes a
  ## result is a unit of its own (with_unit_seed()), and what only moves the
  ## stream (a recipe step's id, an engine's discarded seed) is undone on exit.
  ## A session that has never drawn is given its stream first, so the stream
  ## the root is drawn from is the one left, and an unseeded call repeats.
  ensure_rng_stream()
  local_rng_state()

  ## How the run goes: the fields evaluate() reads, defaults filled in, and
  ## the record of it on the evaluation
  control    <- resolve_control(control, "evaluate")
  allow_par  <- control$allow_par
  output_dir <- control$output_dir
  verbose    <- control$verbose

  ## threads is for a run in this session (#114)
  check_threads_sequential(control)

  collector <- log_open("evaluate")

  ## -----------------------------------------------------------------------
  ## Step 0: Structural validation
  ## -----------------------------------------------------------------------
  ## validate_horizons_eval() (at return) runs the base validator too, but
  ## only after every config has run. Checking here refuses a malformed table
  ## before anything is tuned: a column added after configure() without a
  ## role_map entry — by a later parse_ids(), or a direct
  ## `x$data$analysis$col <- ...` — would otherwise reach build_recipe()'s
  ## `outcome ~ .` as an unregistered predictor (#24). Full stage: an object
  ## this far into the pipeline is expected to have unique, non-NA sample ids.

  x <- validate_horizons_data(x)

  ## -----------------------------------------------------------------------
  ## Step 1: Gate checks
  ## -----------------------------------------------------------------------

  check_rank_metric_arg(metric)
  check_arg(rlang::check_bool, prune)
  check_arg(rlang::check_number_decimal, prune_threshold, min = 0, allow_infinite = FALSE)

  ## The seed, as at every verb, is NULL or a whole number set.seed() takes
  ## unchanged. The run's root is resolved once, here, before anything
  ## draws: the seed given, else the object's, else one from the session.
  check_arg(rlang::check_number_whole, seed, min = -SEED_MAX, max = SEED_MAX, allow_null = TRUE)

  root <- resolve_seed(seed, x)
  seed <- root$seed

  configs <- x$config$configs

  if (is.null(configs) || nrow(configs) == 0) {

    abort_horizons(c(
      "No configurations found.",
      "i" = "Run {.fn configure} before {.fn evaluate}."
    ), kind = "input")

  }

  ## Every engine and selection step the configurations need, before any
  ## work: a missing one would otherwise fail every configuration that needs
  ## it, one by one.
  check_config_packages(configs, "evaluate")

  ## The recorded ranges on the parameters of the models they search, now
  ## that every engine is known to be installed: configure() typed only
  ## those whose engine it found
  check_range_types(x$config$tuning$ranges, configs$model)

  role_map    <- x$data$role_map
  outcome_col <- role_map$variable[role_map$role == "outcome"]
  analysis    <- x$data$analysis

  ## -----------------------------------------------------------------------
  ## Step 2: Handle NA outcome rows
  ## -----------------------------------------------------------------------
  ## fit() applies the same rule to the same table, so the two verbs model
  ## the same rows (#67).

  modelled  <- modelling_rows(analysis, outcome_col)
  analysis  <- modelled$data
  n_dropped <- modelled$n_dropped
  n_flagged <- modelled$n_flagged

  ## -----------------------------------------------------------------------
  ## Step 2b: The outcome has to lie inside its range
  ## -----------------------------------------------------------------------
  ## Every test-set and tuning prediction is clamped to configure()'s
  ## outcome_range, so an outcome outside it would be scored against values
  ## the predictions cannot reach. configure() refuses that already, but rows
  ## can change after configure(). Refused here, before any split or tuning,
  ## so it costs a second rather than the whole grid (#76).

  check_outcome_range(x, verb = "evaluate")
  outcome_range <- outcome_range_setting(x)

  ## rrmse divides by the mean outcome, which a range with a negative floor
  ## lets be zero or negative; ranking by its minimum would then pick the
  ## worst configuration.
  check_rank_metric_range(metric, outcome_range, verb = "evaluate")

  ## -----------------------------------------------------------------------
  ## Step 2c: The outcome has to vary
  ## -----------------------------------------------------------------------
  ## validate() reports a constant outcome, but nothing gates on its verdict,
  ## so it is refused here, before any split (#132). The training part is
  ## checked again in Step 4, once the split and the trim have drawn it.

  check_outcome_variance(x, verb = "evaluate")

  ## -----------------------------------------------------------------------
  ## Step 3: The tuning settings
  ## -----------------------------------------------------------------------
  ## Small samples are weak, not wrong, so they run: the folds' row count is
  ## checked once the split and the trim have drawn the training part (Step
  ## 4), and a small assessment fold warns (Step 5).

  tuning   <- x$config$tuning
  cv_folds <- tuning$cv_folds

  ## The ranges the models' parameters are searched over (configure()'s
  ## tune_ranges, merged over TUNE_RANGES), and the most weights a network
  ## the search proposes may have (configure()'s max_weights)
  tune_ranges <- tuning$ranges
  max_weights <- tuning$max_weights

  ## -----------------------------------------------------------------------
  ## Step 3a: The window has to fit the spectrum
  ## -----------------------------------------------------------------------
  ## Object-level recipe settings, the same for every config
  ## (recipe_settings()).
  ##
  ## configure() cannot check the window against the spectrum, because
  ## standardize() can still change the axis after it. Past this point a
  ## window as wide as the spectrum fails every config inside tune, as a
  ## "Grid search failed" or an "All configurations failed" that never names
  ## the window. The width in cm-1 is read from the axis the recipe will run
  ## on, and recorded in Step 11. The check is one helper, which fit()'s cold
  ## start (#45) applies too.

  recipe_cfg <- evaluation_recipe(x)

  ## -----------------------------------------------------------------------
  ## Step 3b: Lay the run out across the user's daemons
  ## -----------------------------------------------------------------------
  ## The user owns the daemons and sets the width each configuration's folds
  ## run on (control_horizons(workers_per_config = )). The backend check
  ## reads the daemons and downgrades to sequential, with a warning, when
  ## there are fewer than two to run on; the resolver is pure.

  ## Debug runs in this session: a backtrace from a worker shows the
  ## worker's plumbing, and no debugger attaches there. The user asked for
  ## debug, so the tree says so rather than a warning.
  debug    <- control$debug
  dispatch <- allow_par && !debug

  if (dispatch) dispatch <- check_parallel_backend("evaluate", collector)

  ## The daemons the run began with, read once, before the check below,
  ## which spends a task on each and so can end a pool set with `maxtasks`
  n_daemons <- if (dispatch) connected_daemons() else 0L
  axis      <- resolve_parallel_axis(control$workers_per_config, dispatch, n_daemons)

  plan_workers <- if (axis$axis == "sequential") 1L else n_daemons

  ## On either axis the daemons run horizons code (the fold preparations'
  ## selection steps, and on the resamples axis tune's tasks fit the models'
  ## engines, the PLS engine among them), so they must run this session's
  ## horizons and load the configurations' packages: checked here, before
  ## anything is drawn.
  if (axis$axis != "sequential") {
    check_parallel_workers("evaluate", needed_packages(configs$model, configs$feature_selection), collector,
                           results = bind_slices(list(), "evaluation"))
  }

  ## Without mirai's dispatcher the configs axis runs as asked, but loses the
  ## longest-first start and the cancellation, so it says so once, and on the
  ## tree's parallel line, which an interrupted run's console keeps
  no_dispatcher <- axis$axis == "configs" && !daemons_dispatch()

  if (no_dispatcher) log_no_dispatcher(collector, "configurations", verb = "evaluate")

  ## Fits a model's engine would otherwise carry state across run in this
  ## session when isolation is turned off, which the log notes
  log_isolation_off(collector, configs$model, control$isolate)

  if (axis$axis != "sequential") {

    unpin_threads <- pin_threads()
    on.exit(unpin_threads(), add = TRUE)

  } else {

    ## A run in this session fits the engines with a thread argument on
    ## control_horizons(threads = ) threads (#114), and their options
    ## (ranger's, which it reads to predict) match while it runs
    restore_threads <- options(engine_thread_options(control$threads))
    on.exit(options(restore_threads), add = TRUE)

  }

  ## -----------------------------------------------------------------------
  ## Step 4: Create train/test split
  ## -----------------------------------------------------------------------
  ## The draw is shared with fit()'s cold start (#45), which must hold out
  ## the rows this verb would at the same seed. `analysis` has had its NA
  ## outcomes dropped already; the helper's own pass over it then drops
  ## nothing and returns it uncopied, so the split shares its rows.
  ##
  ## A response trim validate() requested (#77) is read first, so a request
  ## that cannot apply is refused before anything is drawn, and applied to
  ## the split as drawn: the fences come from the training partition's labels
  ## alone, and only training rows outside them leave, before the folds below
  ## are drawn. fit()'s cold start makes the same call after the same draw.
  ## Without a request the split is the draw.

  trim_request <- response_trim_request(x)

  drawn <- draw_eval_split(analysis, outcome_col, seed, cv_folds)

  trimmed <- trim_training_responses(drawn$split, outcome_col, trim_request,
                                     id_col = id_column(role_map), collector = collector)
  split   <- trimmed$split

  train_data <- rsample::training(split)
  test_data  <- rsample::testing(split)
  n_train    <- nrow(train_data)
  n_test     <- nrow(test_data)

  ## The modeled rows vary (Step 2c), but when the few rows with another
  ## value all fall in the test part or are trimmed, every config would be
  ## tuned on a constant. Refused before the folds are drawn (#132).
  drawn_rows <- drawn$split$data
  trim_ids   <- trimmed$record$trimmed_ids %||% character(0)

  ## Every fold needs rows to fit on and a row to assess, and rsample refuses
  ## as many folds as rows. That is the one sample size refused, here,
  ## before anything is tuned.
  check_fold_rows(n_train, cv_folds, n_modelled = nrow(analysis),
                  n_test = n_test, n_trimmed = length(trim_ids))

  check_training_outcome_variance(
    train_data[[outcome_col]],
    held_out    = list(
      "in the test set"              = test_data[[outcome_col]],
      "trimmed as response outliers" = drawn_rows[[outcome_col]][drawn_rows[[id_column(role_map)]] %in% trim_ids]
    ),
    outcome_col = outcome_col,
    verb        = "evaluate"
  )

  ## The response bound the test-set and training-set metrics are scored
  ## under, as predict() bounds what a model serves: fit()'s rule, over the
  ## rows the final models are fitted on and the training rows the trim left
  ## out of them, which together are the training partition as drawn, so the
  ## bound never sits below a value it holds. Recorded whether or not it is
  ## applied; control_horizons(response_bound = FALSE) scores without it.
  response_bound <- compute_response_bound(rsample::training(drawn$split)[[outcome_col]], outcome_range)
  bound_applied <- if (control$response_bound) response_bound

  ## -----------------------------------------------------------------------
  ## Step 5: Create CV folds
  ## -----------------------------------------------------------------------

  ## A unit of their own. The fallback notes print inside the tree, after its
  ## header (#91).

  cv_drawn <- with_unit_seed(seed, "evaluate/folds", draw_stratified(
    outcome      = train_data[[outcome_col]],
    stratified   = function() rsample::vfold_cv(train_data, v = cv_folds,
                                                strata = dplyr::all_of(outcome_col),
                                                breaks = STRATA_BREAKS, pool = STRATA_POOL),
    unstratified = function() rsample::vfold_cv(train_data, v = cv_folds)
  ))
  cv_fold_obj <- cv_drawn$draw

  ## A stratified draw that came out unstratified, because it failed or
  ## rsample formed one stratum, is not what was asked, so each draw that did
  ## says so once. One rsample stratified on fewer bins is a note.
  log_strata_fallback(collector, drawn, "train/test split")
  log_strata_fallback(collector, cv_drawn, "cross-validation folds")

  ## A small assessment fold is weak, not wrong: it runs, with one warning.
  ## Metrics undefined on a fold that small are NA.
  log_small_folds(collector, cv_fold_obj)

  ## -----------------------------------------------------------------------
  ## Step 5b: Fingerprint the training rows
  ## -----------------------------------------------------------------------
  ## Checkpoints are keyed by config_id alone, which says nothing about the
  ## rows a result was computed on. A dry run and a real run pointed at the
  ## same output_dir therefore used to resume each other's CV results and
  ## warm-start fit() from hyperparameters tuned on the wrong data, silently
  ## (2026-09-21). The fingerprint is what makes that visible. It covers the
  ## response as well as the rows: the config id does not hash the outcome, so
  ## two responses on one row set collide by id alone. It also covers the
  ## values on those rows (#42), since re-standardized spectra keep the ids.
  ## Computed once here; the parallel worker is sent it.

  data_fp <- eval_data_fingerprint(train_data, role_map)

  ## -----------------------------------------------------------------------
  ## Step 5c: Record the settings the results depend on
  ## -----------------------------------------------------------------------
  ## The data fingerprint says which rows a checkpoint was scored on, not how
  ## it was tuned: the same rows re-run with another grid_size into the same
  ## output_dir resumed the old results silently (#42). This list is the one
  ## place a setting is added. The layout is absent on purpose
  ## (control_horizons(workers_per_config = , optimize_order = )), since the
  ## results do not depend on it. Isolation is recorded below it, for the
  ## grids it changes.

  settings <- eval_settings(
    cv_folds        = cv_folds,
    grid_size       = tuning$grid_size,
    bayesian_iter   = tuning$bayesian_iter,
    ## The ranges searched, in one text (format_ranges()), recorded for every
    ## configuration, as pca_threshold is: one whose model tunes none of them
    ## re-runs rather than resumes when only a range changed
    tune_ranges     = format_ranges(tune_ranges),
    ## The weight budget mlp's hidden_units range is capped by, recorded for
    ## every configuration as the ranges are
    max_weights     = max_weights,
    ## How far each Bayesian search goes (control_horizons(no_improve = )):
    ## a search stopped under another limit is another search. The budget
    ## rule (search_budget()) is the package's, not a setting: a change to it
    ## bumps SCORING_SCHEMA, so older checkpoints are re-evaluated
    no_improve      = control$no_improve,
    ## The metric that chose each configuration's hyperparameters: one tuned
    ## by another holds hyperparameters chosen by it, so a resume under one
    ## refuses, as under every setting here
    metric          = metric,
    prune           = prune,
    ## Read only when pruning, so it cannot have changed a result otherwise.
    prune_threshold = if (isTRUE(prune)) prune_threshold else NA_real_,
    seed            = seed,
    ## The rule that turns the seed into each unit's draws: a checkpoint
    ## drawn under another rule, or before there was one, is dropped and
    ## re-evaluated (checkpoint_verdict()).
    seed_rule       = SEED_RULE,
    ## configure()'s recipe settings (#62). pca_threshold is recorded for
    ## every configuration, PCA or not: conservative, since one that never
    ## ran PCA re-runs rather than resumes when only the threshold changed.
    sg_window       = recipe_cfg$sg_window,
    pca_threshold   = recipe_cfg$pca_threshold,
    ## The range every scored prediction is clamped to (#76): the same fit
    ## scores differently under another range, so a resume under one refuses.
    outcome_range      = outcome_range,
    ## The response trim (#77). The fingerprint above already covers the
    ## rows it left, since it hashes the trimmed training part; recording the
    ## threshold as well makes a refusal name the trim as the reason. NA when
    ## no trim was requested, as prune_threshold is when not pruning.
    response_threshold = if (is.null(trim_request)) NA_real_ else trim_request$threshold,
    ## Whether the test-set and training-set metrics are scored under the
    ## response bound (control_horizons(response_bound = )): a configuration
    ## scored under the other setting holds other test metrics
    response_bound     = control$response_bound
  )

  ## Whether the models MODEL_SPECS marks `isolate` were fitted each in a
  ## process of its own (control_horizons(isolate = )): for cubist that
  ## decides its neighbor step's cutoff, and so its scores, so a checkpoint
  ## fitted under the other setting is refused, and one written before the
  ## setting was recorded is re-evaluated. Recorded only when the grid fits such a
  ## model, so another grid's checkpoints resume as before.
  if (length(isolated_models(configs$model)) > 0) settings$isolate <- control$isolate

  ## The run's record: the scoring schema, the settings and the fingerprints
  ## of the training rows, of the training rows the trim set aside when the
  ## response bound is applied, since their outcomes reach the stored
  ## readings only through it, and of the test rows, which a resumed
  ## configuration's test metrics were computed on. Stored once on the
  ## evaluation, and with each checkpoint, which a resumed run holds to its
  ## own (checkpoint_verdict()). The fold preparations are keyed by the
  ## training rows' fields alone (`data_fp`).
  trimmed_rows <- drawn_rows[drawn_rows[[id_column(role_map)]] %in% trim_ids, , drop = FALSE]
  scoring      <- list(schema = SCORING_SCHEMA, settings = settings,
                       data = c(data_fp,
                                if (!is.null(bound_applied)) trimmed_rows_fingerprint(trimmed_rows, role_map),
                                test_rows_fingerprint(test_data, role_map)))

  ## -----------------------------------------------------------------------
  ## Step 6: Load checkpoints (if any)
  ## -----------------------------------------------------------------------
  ## One store: a file per config under checkpoints/. Every file passes the
  ## same gates in the same order (see load_eval_checkpoints()).

  checkpoint_dir    <- NULL
  checkpoint_slices <- list()
  checkpoint_notes  <- character(0)

  if (!is.null(output_dir)) {

    ## The store's directory, with output_dir itself when that is absent. A
    ## directory that cannot be created is a failed write to output_dir, so
    ## the run stops before any configuration, as it would at the first
    ## checkpoint.
    checkpoint_dir <- file.path(output_dir, "checkpoints")
    not_created    <- create_output_dir(checkpoint_dir)

    if (!is.null(not_created)) {
      abort_output_write(checkpoint_dir, not_created, bind_slices(list(), "evaluation"))
    }

    loaded <- load_eval_checkpoints(
      output_dir = output_dir,
      config_ids = configs$config_id,
      scoring    = scoring,
      collector  = collector
    )

    ## The count of loaded configurations is the Configs line's "from
    ## checkpoint", and the notes on dropped files print under it: both used
    ## to print here, above the tree's header (#91).
    checkpoint_slices <- loaded$slices
    checkpoint_notes  <- loaded$notes

  }

  ## Determine which configs still need evaluation
  completed_ids   <- names(checkpoint_slices)
  pending_ids     <- setdiff(configs$config_id, completed_ids)
  pending_configs <- configs[configs$config_id %in% pending_ids, ]
  n_total         <- nrow(configs)
  n_pending       <- length(pending_ids)

  ## How the run is laid out across the daemons, which the tree's plan line
  ## and the monitor say before anything runs and the evaluation records;
  ## none for a run in this session
  layout <- parallel_layout(axis, control$workers_per_config, n_daemons, n_pending, cv_folds, control$optimize_order)

  ## -----------------------------------------------------------------------
  ## Step 6b: The fold preps the pending configurations need
  ## -----------------------------------------------------------------------
  ## Each fold's prep is a unit of its own, named by what is prepped, and
  ## built once for every configuration that reads it (fold_prep_units()):
  ## listed before the manifest's clearing, which keeps their files.

  fold_units <- fold_prep_units(pending_configs, cv_fold_obj, role_map, verb = "evaluate",
                                data = data_fp$data_fields, seed = seed,
                                sg_window = recipe_cfg$sg_window, pca_threshold = recipe_cfg$pca_threshold)

  ## On the resamples axis the fold preps are the window's tasks, so without
  ## mirai's dispatcher they lose the longest-first start and the cancel as
  ## the configs axis's configurations do, and the run says so as that axis
  ## does
  if (axis$axis == "resamples" && length(fold_units) > 0 && !daemons_dispatch()) {
    no_dispatcher <- TRUE
    log_no_dispatcher(collector, "fold preparations", verb = "evaluate")
  }

  ## What plsr fits on PCA scores, said once for the grid: a note on the log,
  ## and a short line in the header below
  pls_pca <- pls_pca_note(configs)

  if (!is.null(pls_pca)) log_note(collector, "{pls_pca$note}", ids = pls_pca$ids)

  ## -----------------------------------------------------------------------
  ## Step 7: Render tree header
  ## -----------------------------------------------------------------------

  if (verbose) {

    cat("\n")
    cat(paste0("\u250C Evaluation ",
               paste(rep("\u2500", 50), collapse = ""), "\n"))
    cat("\u2502\n")

    seed_line <- seed_tree_line(root)

    if (!is.null(seed_line)) cat(paste0("\u2502  ", seed_line, "\n"))

    if (n_dropped > 0) {

      cat(paste0("\u2502  ",
                 cli::col_yellow("Dropped ", n_dropped,
                                  " rows with NA outcome"), "\n"))

    }

    if (n_flagged > 0) {

      cat(paste0("\u2502  ",
                 cli::col_yellow("Left out ", n_flagged,
                                  " flagged rows (see .flag)"), "\n"))

    }

    ## "stratified" only when the strata held: rsample draws unstratified
    ## below 40 rows without an error (#91; see draw_stratified()). The folds
    ## are drawn on the training part, so they can be unstratified under a
    ## stratified split.
    cat(paste0("\u2502  Split: ", n_train, " train / ", n_test, " test (",
               round(100 * SPLIT_PROP), "/", round(100 * (1 - SPLIT_PROP)), ", ",
               if (drawn$stratified) "stratified" else "unstratified", ")\n"))

    split_note <- strata_tree_line(drawn, "split")

    if (!is.null(split_note)) {

      cat(paste0("\u2502  ", cli::col_yellow(split_note), "\n"))

    }

    render_response_trim(trimmed$record)

    raised <- raised_budgets(configs$model, tuning$bayesian_iter, tuning$grid_size)

    cat(paste0("\u2502  Tuning: ", cv_folds, "-fold CV (",
               if (cv_drawn$stratified) "stratified" else "unstratified",
               "), grid = ", tuning$grid_size, ", bayesian = ",
               tuning$bayesian_iter, if (!is.null(raised)) paste0(" (", raised, ")"), "\n"))

    cv_note <- strata_tree_line(cv_drawn, "CV")

    if (!is.null(cv_note)) {

      cat(paste0("\u2502  ", cli::col_yellow(cv_note), "\n"))

    }

    cat(paste0("\u2502  Configs: ", n_total, " total",
               if (n_pending < n_total) paste0(" (", n_total - n_pending,
                                                " from checkpoint)") else "",
               "\n"))

    for (note in checkpoint_notes) {

      cat(paste0("\u2502  ", cli::col_yellow(note), "\n"))

    }

    if (!is.null(pls_pca)) cat(paste0("\u2502  ", cli::col_yellow(pls_pca$line), "\n"))

    ## A parallel run has two daemons or more
    for (line in parallel_tree_lines(layout, n_daemons, n_pending, cv_folds, configs$model, control$isolate,
                                     no_dispatcher = no_dispatcher, debug_off = allow_par && debug,
                                     pinned = blas_pinnable())) {
      cat(paste0("\u2502  ", line, "\n"))
    }

    cat("\u2502\n")

  }

  ## -----------------------------------------------------------------------
  ## Step 7b: Manifest for monitor_evaluate()
  ## -----------------------------------------------------------------------
  ## Written on EVERY run with an output_dir, whichever axis, and refreshed
  ## each time, so the monitor can watch a resamples-axis or sequential run
  ## and never reports a stale layout from an earlier run in the same
  ## directory. It records the user's daemons and the layout, and the run's
  ## scoring record, so the monitor can say which rows the run in this
  ## directory is scoring, with the data fields and the tuning settings.
  ## The monitor gates checkpoints against it, as evaluate() does, and
  ## re-reads the manifest on every poll, so it is written atomically. Each
  ## configuration's expected cost weights the monitor's ETA, and the ids
  ## this run sets out to evaluate keep the ones it resumed out of its rate.

  if (!is.null(output_dir)) {

    manifest <- list(
      schema_version               = EVAL_MANIFEST_SCHEMA,
      n_total                      = n_total,
      pending_ids                  = pending_ids,
      config_ids                   = configs$config_id,
      config_cost                  = config_costs(configs, n_train),
      start_time                   = start_time,
      metric                       = metric,
      cv_folds                     = cv_folds,
      allow_par                    = allow_par,
      workers                      = plan_workers,
      layout                       = layout,
      no_dispatcher                = no_dispatcher,
      scoring                      = scoring
    )
    manifest_path <- file.path(output_dir, "eval_manifest.rds")
    not_written   <- write_output_file(manifest, manifest_path)

    ## Before any configuration runs, so the tables so far are the
    ## configurations resumed from the store
    if (!is.null(not_written)) {
      abort_output_write(manifest_path, not_written, bind_slices(unname(checkpoint_slices), "evaluation"))
    }

    ## The call that writes the manifest owns output_dir, so, its checkpoint
    ## gates passed, it removes the run files an earlier call left and this
    ## one cannot use: it keeps the fold preps it needs, which an
    ## interrupted run left for it. Its own payload is written later, in
    ## Step 8.
    clear_run_files(output_dir, keep = fold_unit_files(fold_units))

  }

  ## The directory of the files the run keeps for its own use (the payload
  ## and the fold preps): `<output_dir>/tmp/` with an output_dir. Without
  ## one, when the configurations go to the daemons, a directory of this
  ## call's own under the session's tempdir(), since a daemon reads its files
  ## by path; nothing can resume from it, so it is removed whole however the
  ## call exits, the removal registered before it is made. Otherwise none,
  ## and the fold preps live in this call.
  run_dir <- if (!is.null(output_dir)) {
    run_files_dir(output_dir)
  } else if (axis$dispatch_configs) {
    tempfile("horizons-run-")
  }

  if (is.null(output_dir) && !is.null(run_dir)) on.exit(remove_run_paths(run_dir), add = TRUE)

  ## -----------------------------------------------------------------------
  ## Step 7c: The configs axis's payload
  ## -----------------------------------------------------------------------
  ## Written before the fold preps, whose tasks read it as the
  ## configurations' tasks do: one write a call.

  payload_path <- NULL

  if (axis$dispatch_configs) {

    ## Assemble everything a worker needs into one value, the payload, which
    ## is written to a file below and read by each task. Two serialization
    ## traps are avoided here; R/utils-resamples.R's header has the mechanism
    ## and the measurements.
    ##
    ## Do not inline the worker back into an anonymous function. A closure
    ## defined in this frame is serialized together with it, so every local —
    ## `split` and `cv_fold_obj` included — would ship with every task no
    ## matter what is passed explicitly.

    ## The daemons resolve the horizons namespace by NAME, which finds the
    ## INSTALLED library; check_parallel_workers() refused a session they
    ## could not match before anything ran.
    ##
    ## A daemon resolves a relative path against the directory it was started
    ## in, not this session's, so the directory it is sent, the run files'
    ## (where the payload and the fold preps are), is absolute, as the
    ## payload's path is below. It writes nothing: this session writes each
    ## configuration's checkpoint as it collects the slice. This session's own
    ## paths, and the messages about its writes, keep the directory as given.

    ## The configurations resumed and those finished in this call, whose
    ## tables any stop carries; the window appends each slice as it finishes.
    finished        <- new.env(parent = emptyenv())
    finished$slices <- lapply(completed_ids, function(id) checkpoint_slices[[id]])

    tables_so_far <- function() bind_slices(in_config_order(finished$slices, configs$config_id), "evaluation")

    not_created <- create_output_dir(run_dir)

    if (!is.null(not_created)) abort_output_write(run_dir, not_created, tables_so_far())

    abs_run_dir <- normalizePath(run_dir, winslash = "/", mustWork = TRUE)

    shared_args <- list(
      data            = split$data,
      resample_idx    = resample_indices(split, cv_fold_obj),
      configs         = pending_configs,
      role_map        = role_map,
      grid_size       = tuning$grid_size,
      bayesian_iter   = tuning$bayesian_iter,
      tune_ranges     = tune_ranges,
      max_weights     = max_weights,
      no_improve      = control$no_improve,
      prune           = prune,
      prune_threshold = prune_threshold,
      seed            = seed,
      sg_window       = recipe_cfg$sg_window,
      pca_threshold   = recipe_cfg$pca_threshold,
      outcome_range   = outcome_range,
      response_bound  = bound_applied,
      metric          = metric,
      data_fp         = data_fp,
      fold_cache_dir  = abs_run_dir,
      keep_traces     = control$keep_traces,
      isolate         = control$isolate,
      pkg_version     = as.character(utils::packageVersion("horizons"))
    )

    if (!setequal(names(shared_args), SHARED_ARG_NAMES)) {

      abort_horizons("The worker payload's fields do not match {.code SHARED_ARG_NAMES}.", kind = "internal")

    }

    ## The payload is written once, to a file of its own in the run's
    ## directory, which each fold prep's and each configuration's daemon reads: a task
    ## carries only its unit and the file's path, so this session holds no
    ## copy of the data while a unit runs (mirai keeps each task's message
    ## until the task is collected). The path is absolute, since a daemon
    ## resolves a relative one against the directory it was started in, and
    ## named by tempfile(), which no other call draws and which leaves the
    ## random stream alone. tempfile() checks the name is unused in the
    ## directory; only its name is kept, joined to the directory with
    ## file.path(), since on Windows tempfile() joins them with a backslash.
    ## With an output_dir its removal is registered before the write, so the
    ## file goes however evaluate() exits; the window's own exit handler,
    ## which cancels the tasks in flight, runs before it. Without one the run
    ## directory's removal takes the payload with it, and a second removal
    ## would wait on the same file again.
    payload_path <- file.path(abs_run_dir, basename(tempfile("payload-", tmpdir = abs_run_dir, fileext = ".rds")))
    if (!is.null(output_dir)) on.exit(remove_run_file(payload_path), add = TRUE)

    not_written <- write_output_file(shared_args, payload_path)

    if (!is.null(not_written)) {
      abort_output_write(file.path(run_dir, basename(payload_path)), not_written, tables_so_far())
    }

  }

  ## -----------------------------------------------------------------------
  ## Step 7d: Each fold prep, built once, before any configuration
  ## -----------------------------------------------------------------------
  ## With an output_dir the entries are run files in tmp/, kept through an
  ## interruption, so a resumed run reuses them, and removed once every
  ## configuration has its row: the removal is registered before the first
  ## is written, and acts only once Step 8 has returned. It is the clearing
  ## of Step 7b keeping nothing, registered after the payload's own
  ## removal, so it runs after it: on a completed run it finds the preps
  ## alone, every one this call's, and every task collected, so no daemon
  ## has one open. Without an output_dir the entries are files in the
  ## call's own directory when the configurations go to the daemons, which
  ## goes whole as the call exits, and otherwise live in this call.

  run_completed <- FALSE
  fold_store    <- NULL
  fold_stage    <- NULL

  if (length(fold_units) > 0) {

    fold_store <- open_fold_store(run_dir, bind_slices(unname(checkpoint_slices), "evaluation"))

    if (!is.null(output_dir)) {
      on.exit(if (isTRUE(run_completed)) clear_run_files(output_dir), add = TRUE)
    }

    fold_stage <- build_fold_stage(
      fold_units, fold_store, cv_fold_obj$splits[[1]]$data, cv_fold_obj, role_map,
      seed          = seed,
      sg_window     = recipe_cfg$sg_window,
      pca_threshold = recipe_cfg$pca_threshold,
      debug         = debug,
      keep_traces   = control$keep_traces,
      collector     = collector,
      output_dir    = output_dir,
      results       = bind_slices(unname(checkpoint_slices), "evaluation"),
      ## On a parallel run the preps are built on the daemons, one task each
      daemons       = if (axis$axis != "sequential") {
        list(payload = payload_path, n_left = n_pending, verb = "evaluate")
      }
    )

    if (verbose) {

      for (line in fold_stage_lines(fold_stage, if (axis$axis != "sequential") plan_workers)) {
        cat(paste0("\u2502  ", line, "\n"))
      }
      cat("\u2502\n")

    }

  }

  ## -----------------------------------------------------------------------
  ## Step 8: Config loop (sequential or parallel)
  ## -----------------------------------------------------------------------

  ## The configs axis's line on configurations that ran again without their
  ## inner daemons, which only it can have
  retry_line <- NULL

  if (!axis$dispatch_configs) {

    ## -------------------------------------------------------------------
    ## In this session, one configuration after another; at the full width
    ## tune runs each one's folds on the daemons
    ## -------------------------------------------------------------------

    ## Each slice in its configuration's place, whatever order they run in,
    ## so a stop carries the tables so far in configuration order
    slices    <- vector("list", nrow(configs))
    collected <- function() Filter(Negate(is.null), slices)

    ## The circuit breaker watches the first configurations to run, so a
    ## failure every configuration would share stops the call early
    ## (control_horizons(breaker = ))
    breaker <- new_breaker(control$breaker, pending_configs)

    ## When tune runs the folds on the daemons, the configurations run in
    ## the order every width starts them in (dispatch_order(),
    ## control_horizons(optimize_order = )); in this session alone, in grid
    ## order. Each keeps its place in the grid in the tree and in the tables.
    loop_order <- if (axis$axis == "resamples") {
      dispatch_order(config_costs(configs, n_train), control$optimize_order)
    } else {
      seq_len(nrow(configs))
    }

    for (step in seq_along(loop_order)) {

      i   <- loop_order[[step]]
      cfg <- configs[i, ]

      ## Pretty config description — always show full pipeline
      model_name  <- model_label(cfg$model)
      config_desc <- paste(model_name, cfg$transformation, cfg$preprocessing,
                           cfg$feature_selection, sep = " + ")
      is_last     <- step == nrow(configs)
      branch      <- if (is_last) "\u2514\u2500" else "\u251C\u2500"
      cont        <- if (is_last) "   " else "\u2502  "

      ## Skip if already checkpointed
      if (cfg$config_id %in% completed_ids) {

        if (verbose) {

          cat(paste0(
            "\u2502  ", branch, " [", i, "/", n_total, "] ",
            config_desc, "\n"
          ))
          cat(paste0("\u2502  ", cont, "\u2514\u2500 ",
                     cli::col_cyan("loaded from checkpoint"), "\n"))

        }

        slices[[i]] <- checkpoint_slices[[cfg$config_id]]
        next

      }

      ## Render config start
      if (verbose) {

        cat(paste0(
          "\u2502  ", branch, " [", i, "/", n_total, "] ",
          config_desc, "\n"
        ))

      }

      ## The configuration's fold preps, from the stage's store
      fold_entries <- if (!is.null(fold_store)) {
        config_fold_entries(fold_store, cfg, cv_fold_obj, role_map, verb = "evaluate",
                            data = data_fp$data_fields, seed = seed,
                            sg_window = recipe_cfg$sg_window, pca_threshold = recipe_cfg$pca_threshold,
                            results = bind_slices(collected(), "evaluation"))
      }

      ## Evaluate this config. On the resamples axis tune runs its folds on
      ## the daemons, and a daemon that dies or leaves stops the run, with the
      ## tables so far.
      slice <- stop_on_worker_death(evaluate_single_config(
        config_row      = cfg,
        split           = split,
        cv_folds        = cv_fold_obj,
        role_map        = role_map,
        grid_size       = tuning$grid_size,
        bayesian_iter   = tuning$bayesian_iter,
        tune_ranges     = tune_ranges,
        max_weights     = max_weights,
        no_improve      = control$no_improve,
        metric          = metric,
        prune           = prune,
        prune_threshold = prune_threshold,
        allow_par       = axis$tune_allow_par,
        seed            = seed,
        sg_window       = recipe_cfg$sg_window,
        pca_threshold   = recipe_cfg$pca_threshold,
        outcome_range   = outcome_range,
        response_bound  = bound_applied,
        debug           = debug,
        keep_traces     = control$keep_traces,
        isolate         = control$isolate,
        threads         = if (axis$axis == "sequential") control$threads else ENGINE_THREADS,
        fold_entries    = fold_entries
      ), bind_slices(collected(), "evaluation"), output_dir, daemons = axis$tune_allow_par)

      slices[[i]] <- slice

      ## Render result
      if (verbose) {

        status  <- slice$results$status
        failure <- slice_failure(slice)
        test    <- function(metric) unname(metric_values(slice, "test", metric))

        if (status == "search_skipped") {

          cat(paste0(
            "\u2502  ", cont, "\u251C\u2500 ",
            cli::col_yellow("Search skipped (grid RPD below the prune threshold)"), "\n"
          ))

        }

        if (is.null(failure)) {

          cat(paste0(
            "\u2502  ", cont, "\u251C\u2500 Test metrics: ",
            "RPD = ", round(test("rpd"), 2),
            ", ", metric_label("rsq_trad"), " = ", round(test("rsq_trad"), 2),
            ", RMSE = ", round(test("rmse"), 3), "\n"
          ))

        } else {

          cat(paste0(
            "\u2502  ", cont, "\u251C\u2500 ",
            cli::col_red("FAILED: ", failure$message), "\n"
          ))

        }

        ## Render warnings and the package's notes (yellow, one per line)
        for (w in render_notes(slice$notes)) {
          cat(paste0(
            "\u2502  ", cont, "\u251C\u2500 ",
            cli::col_yellow(w), "\n"
          ))
        }

        ## Render runtime
        cat(paste0(
          "\u2502  ", cont, "\u2514\u2500 ",
          if (is.null(failure)) {
            cli::col_green("\u2713")
          } else {
            cli::col_red("\u2717")
          },
          " ", round(slice$results$runtime_secs, 1), "s\n"
        ))

      }

      ## The breaker, then the checkpoint (#42: the per-config file is the
      ## only store), as the configs axis finishes each configuration
      not_run <- setdiff(configs$config_id[loop_order[-seq_len(step)]], completed_ids)

      finish_config(slice, cfg, breaker, length(not_run), checkpoint_dir, scoring, collected())

      ## Memory cleanup
      gc(verbose = FALSE)

    }

  } else {

    ## -------------------------------------------------------------------
    ## Parallel path: the configurations across the user's daemons
    ## -------------------------------------------------------------------

    ## The daemons are the user's: evaluate() neither sets nor resets them.
    ## A task carries the payload's path, and the file is the payload; the
    ## tests of what a task carries in test-evaluate-parallel.R guard both.

    ## The pending configurations' costs, which the window starts them
    ## longest first by when asked (dispatch_order()), and the daemons each
    ## one's folds run on: the run's width, every configuration alike
    pending_costs <- config_costs(pending_configs, n_train)
    inner_plan    <- rep(axis$width, n_pending)
    blas_pinned   <- blas_pinnable()

    if (verbose) {

      cat(paste0(
        "\u2502  Processing ", n_pending, " pending configs...\n"
      ))

      ## The monitor reads the manifest, which only an output_dir holds
      if (!is.null(output_dir)) {
        cat(paste0(
          "\u2502  Monitor: horizons::monitor_evaluate(\"",
          output_dir, "\")\n"
        ))
      }

      cat("\u2502\n")

    }

    ## Each slice is finished here as the window collects it, as the
    ## sequential loop finishes it: the circuit breaker watches the first
    ## configurations to finish, this session writes the checkpoints it
    ## releases, and a trip or a write that fails stops the run with the
    ## tables so far, the configurations in flight canceled. The
    ## configurations still to run are those not yet collected, in flight or
    ## waiting; the window collects every slice that came in together before
    ## it finishes any, those that did not fail first (dispatch_configs()).
    breaker  <- new_breaker(control$breaker, pending_configs)
    eval_env <- rlang::current_env()

    finish <- function(i, slice) {
      finish_config(slice, pending_configs[i, ], breaker,
                    n_left         = n_pending - (length(finished$slices) - length(completed_ids)),
                    checkpoint_dir = checkpoint_dir,
                    scoring        = scoring,
                    finished       = in_config_order(finished$slices, configs$config_id),
                    call           = eval_env)
    }

    ## A daemon that dies, a pool left with none, or a daemon that cannot
    ## read the payload stops the run in the window, with the tables so far,
    ## which are checkpointed; a configuration whose inner daemon dies runs
    ## again on its own daemon in its task, and its slice comes back as any
    ## other; a package missing on a daemon comes back as the worker's
    ## error, and is systemic here.
    stop_on_worker_death(
      dispatch_configs(configs = pending_configs, order = dispatch_order(pending_costs, control$optimize_order),
                       payload_path = payload_path, finished = finished, rows_so_far = tables_so_far,
                       finish = finish, output_dir = output_dir, inner = inner_plan, call = eval_env),
      tables_so_far(), output_dir
    )

    slices <- in_config_order(finished$slices, configs$config_id)

    ## What the inner daemons did, from what each task says; one whose
    ## inner daemons did not connect ran its folds on its own daemon, which
    ## costs time only
    log_inner_daemons(collector, pending_configs$config_id, inner_plan, blas_pinned, finished$inner)

    ## The configurations that ran again without their inner daemons, a line
    ## in the summary and a count on the layout
    retry_line <- inner_retry_tree_line(finished$inner, "configuration")

    if (!is.null(layout)) layout$reruns <- inner_reruns(finished$inner)

  }

  ## Every configuration has its slice, so the run is complete: its fold
  ## preps go as the call exits, after the all-failed abort below too, whose
  ## configurations are all checkpointed
  run_completed <- TRUE

  ## -----------------------------------------------------------------------
  ## Step 9: Aggregate results
  ## -----------------------------------------------------------------------

  slices <- lift_unit_records(slices, collector)
  tables <- bind_slices(slices, "evaluation")

  ## How many Bayesian searches the stopping rule ended, resumed
  ## configurations' included: a note on the log here, and a line in the
  ## footer
  stop_line <- early_stop_line(tables$search$bayes_stop, control$no_improve,
                               "The Bayesian search", "configuration")

  if (!is.null(stop_line)) log_note(collector, "{stop_line}")

  ## How many stored test and training predictions the response bound
  ## changed, resumed configurations' included: one warning, and a line in
  ## the footer
  counts     <- bounded_counts(tables)
  log_bounded(collector, counts, response_bound, "evaluate", "configuration")
  bound_line <- bounded_tree_line(sum(counts$n), response_bound)

  ## -----------------------------------------------------------------------
  ## Step 10: Determine best config
  ## -----------------------------------------------------------------------
  ## Ranking uses the cross-validated metric at each config's selected
  ## hyperparameters (its `cv` row in `metrics`), not the test-set metric.
  ## Selecting on the test set would make the reported test metric of the
  ## winner a maximum over N configs on the same rows rather than a held-out
  ## estimate (#50).

  ## Nothing usable: every configuration failed. Configurations resumed from
  ## checkpoints are named, since re-running evaluate() does not re-run them.
  evaluated <- tables$results$config_id[tables$results$status %in% c("success", "search_skipped")]

  if (length(evaluated) == 0) {

    abort_all_configs_failed(
      tables,
      checkpoint_ids = intersect(tables$results$config_id, completed_ids),
      output_dir     = output_dir
    )

  }

  ## The successes, or the configs whose search was skipped when none
  ## succeeded: the rule
  ## fit() applies to the same tables. A configuration without a value of the
  ## ranking metric is left out of the ranking, and said so once; when none
  ## has one, the evaluation is returned without a best_config, since the
  ## configurations were scored, and fit() asks for another metric.
  candidates <- ranking_candidates(ranking_frame(tables, metric))
  ranked     <- rank_configs_by_cv(candidates$rows, metric)

  best_config_id <- if (nrow(ranked) > 0) ranked$config_id[1] else NA_character_

  if (is.na(best_config_id)) {

    ## The lines are rendered already, so each is substituted as text
    reason <- unranked_reason(tables, metric, "`fit(metric = )`, or `evaluate(metric = )` to tune by it too,",
                              outcome_range)

    log_warning(collector, "skipped", c(
      "No configuration could be ranked, so the evaluation has no {.field best_config}: {reason[1]}",
      stats::setNames(sprintf("{reason[%d]}", seq_along(reason)[-1]), names(reason)[-1])
    ), ids = candidates$rows$config_id)

  } else {

    log_unranked(collector, candidates$rows, ranked, metric)

  }

  ## Some configurations failed and the rest are returned: one summary, with
  ## each distinct cause and the configurations it failed
  failed_ids <- tables$results$config_id[tables$results$status %in% "failed"]

  if (length(failed_ids) > 0) {

    n_failed <- length(failed_ids)

    log_warning(collector, "partial_failure", c(
      "{n_failed} of {nrow(tables$results)} configuration{?s} failed, so the evaluation holds the rest.",
      distinct_config_errors(config_errors(tables))
    ), ids = failed_ids)

  }

  ## -----------------------------------------------------------------------
  ## Step 11: Store evaluation metadata
  ## -----------------------------------------------------------------------

  total_runtime <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  ## Re-evaluating a fitted or ensembled object replaces the evaluation the
  ## models were selected from, so the models and the ensemble go with it.
  x <- reset_slots(x, c("models", "ensemble"))

  ## The results tables, and the run's scoring record once beside them
  x$evaluation <- c(tables, list(
    scoring          = scoring,
    best_config      = best_config_id,
    metric           = metric,
    screened         = TRUE,
    ## Positions and identity columns only: the rows are data$analysis
    split            = slim_split(split, role_map),
    n_train          = n_train,
    n_test           = n_test,
    ## What the trim did, so fit() drops the same training rows rather than
    ## recomputing fences on another set; NULL when none was requested.
    response_trim    = trimmed$record,
    ## The bound the test-set and training-set metrics were scored under, by
    ## fit()'s rule from the training part, whether or not it was applied
    response_bound   = response_bound,
    workers          = plan_workers,
    ## How the run was laid out across the daemons, NULL in this session;
    ## the run's alone, so a resumed run records its own
    layout           = layout,
    ## What every config's recipe ran with, the window's width included, so
    ## the results of an sg_window sweep can be told apart after the fact.
    recipe           = recipe_cfg,
    ## The run's root and the rule that turned it into each unit's draws:
    ## fit() and ensemble() take the root unless given one
    seed             = seed,
    seed_rule        = SEED_RULE,
    control          = control,
    runtime_secs     = total_runtime,
    timestamp        = Sys.time()
  ))

  ## -----------------------------------------------------------------------
  ## Step 12: Promote class
  ## -----------------------------------------------------------------------

  class(x) <- c("horizons_eval", "horizons_data", "list")

  ## What the run reported goes on the object's log before it is certified
  x$log <- log_close(collector, x$log)

  ## Certify the contract before returning: structural checks only (see
  ## validate_horizons_eval), so every evaluate() return matches invariant I5
  ## (the tables complete; best_config names a real config).
  x <- validate_horizons_eval(x)

  ## -----------------------------------------------------------------------
  ## Step 13: Render tree footer
  ## -----------------------------------------------------------------------

  if (verbose) {

    n_success <- sum(tables$results$status == "success")
    n_skipped <- sum(tables$results$status == "search_skipped")
    n_failed  <- sum(tables$results$status == "failed")

    cat("\u2502\n")
    cat(paste0(
      "\u2502  Results: ", n_success, " success, ",
      n_skipped, " search skipped, ", n_failed, " failed\n"
    ))

    if (!is.null(stop_line)) cat(paste0("\u2502  ", stop_line, "\n"))
    if (!is.null(retry_line)) cat(paste0("\u2502  ", retry_line, "\n"))
    if (!is.null(bound_line)) cat(paste0("\u2502  ", cli::col_yellow(bound_line), "\n"))

    if (is.na(best_config_id)) {

      ## The successes, or the configurations whose search was skipped when
      ## none succeeded
      candidates_were <- if (identical(candidates$what, "succeeded")) {
        "configuration that succeeded"
      } else {
        "configuration whose Bayesian search was skipped"
      }

      cat(paste0("\u2514\u2500 Best: none, since no ", candidates_were, " has a CV ",
                 metric_label(metric), "\n"))

    } else {

      ## Best config description
      best_cfg   <- configs[configs$config_id == best_config_id, ]
      best_model <- model_label(best_cfg$model)

      cat(paste0("\u2514\u2500 Best: ", best_config_id, " (", best_model, ") \u2014 ",
                 best_config_score(tables, best_config_id, metric), "\n"))

    }
    cat(paste0(
      paste(rep("\u2500", 62), collapse = ""), "\n"
    ))

  }

  ## Each warning the run recorded, raised once, after the tree
  signal_log(collector, x)

  x

}

## ---------------------------------------------------------------------------
## Checkpoint store
## ---------------------------------------------------------------------------
## One file per config under <output_dir>/checkpoints/ is the store (#42),
## written by this session on either path. Every file passes one gate order:
## its format, then the training-data fingerprint, then the tuning settings,
## then the scoring schema. evaluate() and monitor_evaluate() both read
## through these helpers, so the monitor never counts or ranks a
## configuration evaluate() would reject.

#' Read one per-config checkpoint file
#'
#' @description
#' The format marker is read first (`CHECKPOINT_FORMAT`), so a file of
#' another format is named as one, not read as a file of this format. A
#' one-row data frame with a `config_id` is format 1, the result row 0.10.0
#' to 0.13.0 wrote with no marker. A list marked with another format is that
#' format. A list marked with this format holds the configuration's slice
#' of the results tables and the run's scoring record.
#'
#' @param path Path to the file.
#' @return List with `file` (the file as read, when it is of this format, or
#'   `NULL`), `format` (its format, an integer, or `NA`), `id` (the
#'   configuration it holds, `NA` when a file of another format does not
#'   say) and `error` (why the file is not a usable checkpoint, or `NULL`).
#' @keywords internal
#' @noRd
read_checkpoint_file <- function(path) {

  got <- function(file = NULL, format = NA_integer_, id = NA_character_, error = NULL) {
    list(file = file, format = format, id = id, error = error)
  }

  file <- tryCatch(readRDS(path), error = function(e) e)

  if (inherits(file, "error")) return(got(error = condition_summary(file)))

  ## The one-row result of 0.13.0 and earlier, which carried no marker
  if (is.data.frame(file)) {

    if (nrow(file) == 1L && "config_id" %in% names(file)) {
      return(got(format = 1L, id = as.character(file$config_id)))
    }

    return(got(error = "not a checkpoint: it has no format marker"))

  }

  format <- if (is.list(file)) file$format

  if (!is.numeric(format) || length(format) != 1L || is.na(format) || format != round(format)) {
    return(got(error = "not a checkpoint: it has no format marker"))
  }

  if (format != CHECKPOINT_FORMAT) return(got(format = as.integer(format)))

  slice <- file$slice

  whole <- is.list(slice) && all(RESULTS_TABLES %in% names(slice)) && is.data.frame(slice$results) &&
    nrow(slice$results) == 1L && is.character(slice$results$config_id) && is.list(file$scoring)

  if (!whole) {
    return(got(error = paste0("marked as checkpoint format ", CHECKPOINT_FORMAT,
                              ", but it holds no configuration's tables and scoring record")))
  }

  got(file = file, format = CHECKPOINT_FORMAT, id = slice$results$config_id)

}

#' Read every checkpoint file in an output directory
#'
#' Reads the per-config files. A file counts only for the config its name
#' says: `<config_id>.rds` holding that config's slice. Anything else is
#' reported, never read as a checkpoint, so a stray or copied file cannot
#' stand in for a config's own; the config is re-evaluated instead. A file
#' of another format that does not say which configuration it holds is
#' taken under its name, since nothing in it is read. Nothing is gated
#' here; see [gate_checkpoints()].
#'
#' @param output_dir The directory passed to `evaluate(output_dir = )`.
#' @return List with `files`, a list of candidates, each a list of `file`
#'   (the file as read, `NULL` for one of another format), `format`, `id`
#'   (its configuration), `source` (the file, relative to `output_dir`) and
#'   `path` (the file); and `unreadable`, the reason each unusable file was
#'   refused, named by the file relative to `output_dir`.
#' @keywords internal
#' @noRd
read_checkpoint_store <- function(output_dir) {

  checkpoint_dir <- file.path(output_dir, "checkpoints")

  files <- if (dir.exists(checkpoint_dir)) {
    list.files(checkpoint_dir, pattern = "\\.rds$", full.names = TRUE)
  } else {
    character(0)
  }

  ## Pre-allocated and filled in place: a monitor polls a store of thousands
  ## of files, and growing a list per file is quadratic.
  named   <- sub("\\.rds$", "", basename(files))
  sources <- file.path("checkpoints", basename(files))
  found   <- vector("list", length(files))
  reasons <- rep(NA_character_, length(files))

  for (i in seq_along(files)) {

    got <- read_checkpoint_file(files[i])

    if (!is.null(got$error)) {

      reasons[i] <- got$error
      next

    }

    if (!is.na(got$id) && !identical(got$id, named[i])) {

      reasons[i] <- paste0("holds config ", got$id, "; not a checkpoint name")
      next

    }

    found[[i]] <- list(file = got$file, format = got$format, id = named[i], source = sources[i], path = files[i])

  }

  refused <- !is.na(reasons)

  list(files      = found[!refused],
       unreadable = stats::setNames(reasons[refused], sources[refused]))

}

#' Judge one checkpoint against the run that would resume it
#'
#' A checkpoint whose scoring record does not hold everything this run's
#' does (the fingerprint, every data field and every setting) was written by
#' another version of horizons and cannot be checked against this run, so it
#' is dropped and its config re-evaluated; so is every checkpoint when the
#' run has no fingerprint of its own (no sample id column), and every one
#' drawn under another seeding rule than the run's (`seed_rule`,
#' `SEED_RULE`), whose split and folds are others, so that a bump of the
#' rule re-evaluates rather than refuses. Every other checkpoint passes a
#' fixed gate order: the data's fingerprint (the training rows' fields, then
#' the trimmed rows' when this run and the checkpoint both applied the
#' response bound, then the test rows'), then the tuning settings, then the
#' scoring schema. The
#' fingerprint is compared field by
#' field: the fields carry everything `data_hash` does, and the hash sorts
#' the ids in the session's collation, so the same rows can hash differently
#' under another locale. A recorded value that differs is refused whatever
#' the checkpoint's scoring schema, because it means another run's results
#' are in the directory; a checkpoint scored under another scoring schema is
#' dropped and re-evaluated.
#'
#' @param file A checkpoint file of this format ([read_checkpoint_file()]).
#' @param scoring This run's scoring record: `schema`, `settings`
#'   ([eval_settings()]) and `data` ([eval_data_fingerprint()]).
#' @return List with `verdict` (`"keep"`, `"data_mismatch"`,
#'   `"settings_mismatch"` or `"foreign_schema"`, the last for either kind of
#'   dropped checkpoint), `fingerprint` (the checkpoint's `data_hash`,
#'   `data_fields`, `trimmed_fields` and `test_fields`), `data_differ`
#'   (names of data fields recorded with another value, the trimmed rows'
#'   prefixed `trimmed_` and the test rows' `test_`),
#'   `stored_settings` (the checkpoint's, or `NULL`) and
#'   `settings_differ` (names of settings recorded with another value).
#' @keywords internal
#' @noRd
checkpoint_verdict <- function(file, scoring) {

  stored    <- file$scoring
  stored_fp <- recorded_fingerprint(stored$data)
  run_fp    <- recorded_fingerprint(scoring$data)
  settings  <- scoring$settings

  kept      <- if (is.list(stored$settings)) normalize_eval_settings(stored$settings)
  cmp       <- compare_record(kept, settings[names(settings) != "seed_rule"])

  ## The training fields, then the trimmed rows' and the test rows' under
  ## names of their own, so a refusal says which rows changed. The rows a
  ## trim set aside reach the stored readings only through the response
  ## bound, so they are recorded only when it is applied, and compared only
  ## when this run and the checkpoint both applied it; a run that switches
  ## the bound on or off is refused by its setting (`response_bound`)
  bounded     <- !isFALSE(settings[["response_bound"]]) && !isFALSE(kept[["response_bound"]])
  train_cmp   <- compare_record(stored_fp$data_fields, run_fp$data_fields)
  trimmed_cmp <- if (bounded) compare_record(stored_fp$trimmed_fields, run_fp$trimmed_fields)
  test_cmp    <- compare_record(stored_fp$test_fields, run_fp$test_fields)
  data_cmp    <- list(
    differ  = c(train_cmp$differ,
                if (length(trimmed_cmp$differ) > 0) paste0("trimmed_", trimmed_cmp$differ),
                if (length(test_cmp$differ) > 0) paste0("test_", test_cmp$differ)),
    missing = c(train_cmp$missing, trimmed_cmp$missing, test_cmp$missing)
  )

  ## The seeding rule is a schema, not a setting: a checkpoint drawn under
  ## another rule, or before there was one, was scored on another split, so
  ## it is dropped before its data are compared rather than refused as
  ## written on other rows
  same_rule <- is.null(settings[["seed_rule"]]) ||
    identical(kept[["seed_rule"]], settings[["seed_rule"]])

  checkable <- !is.na(stored_fp$data_hash) && !is.na(run_fp$data_hash) &&
    length(data_cmp$missing) == 0 && length(cmp$missing) == 0

  verdict <- if (!checkable || !same_rule) {
    "foreign_schema"
  } else if (length(data_cmp$differ) > 0) {
    "data_mismatch"
  } else if (length(cmp$differ) > 0) {
    "settings_mismatch"
  } else if (!isTRUE(stored$schema == scoring$schema)) {
    "foreign_schema"
  } else {
    "keep"
  }

  list(
    verdict         = verdict,
    fingerprint     = stored_fp,
    data_differ     = data_cmp$differ,
    stored_settings = kept,
    settings_differ = cmp$differ
  )

}

#' Gate checkpoints and keep the ones a run may resume
#'
#' @description
#' A file of another format is dropped before anything in it is read, and
#' counted as from an earlier or a later version; each file of this format
#' is judged by [checkpoint_verdict()].
#'
#' @param candidates `files` from [read_checkpoint_store()].
#' @param scoring This run's scoring record; see [checkpoint_verdict()].
#' @param config_ids The configs in this run's grid, or `NULL` to keep every
#'   id.
#' @return List with `kept` (surviving candidates named by config id),
#'   `refused` (candidates that failed a fingerprint, each with its verdict
#'   fields added), and the counts `n_earlier_format` and `n_later_format`
#'   (another checkpoint format), `n_foreign` (another scoring schema, or a
#'   record holding less than the run's) and `n_not_in_grid` (config not in
#'   the grid).
#' @keywords internal
#' @noRd
gate_checkpoints <- function(candidates, scoring, config_ids = NULL) {

  formats  <- vapply(candidates, `[[`, integer(1), "format")
  verdicts <- lapply(candidates, function(cand) {
    if (identical(cand$format, CHECKPOINT_FORMAT)) checkpoint_verdict(cand$file, scoring) else list(verdict = "other_format")
  })

  verdict <- vapply(verdicts, `[[`, character(1), "verdict")
  ids     <- vapply(candidates, `[[`, character(1), "id")

  in_grid <- if (is.null(config_ids)) rep(TRUE, length(ids)) else ids %in% config_ids
  passed  <- verdict == "keep"

  ## One candidate per id: read_checkpoint_store() takes a file only under
  ## its own config's name.
  keep    <- which(passed & in_grid)
  refused <- which(verdict %in% c("data_mismatch", "settings_mismatch"))

  list(
    kept             = stats::setNames(candidates[keep], ids[keep]),
    refused          = Map(c, candidates[refused], verdicts[refused]),
    n_earlier_format = sum(formats < CHECKPOINT_FORMAT),
    n_later_format   = sum(formats > CHECKPOINT_FORMAT),
    n_foreign        = sum(verdict == "foreign_schema"),
    n_not_in_grid    = sum(passed & !in_grid)
  )

}

#' Load the checkpoints evaluate() may resume
#'
#' Reads the store, gates every file, and reports: aborts on the first
#' checkpoint written on other training data or under other settings, and
#' returns the drops, and the files it could not use, as notes for
#' `evaluate()` to print inside its tree (they used to print here, above the
#' tree's header; #91). A file it could not use costs only time, since its
#' configuration is evaluated again, so it is a note in the log, not a
#' warning.
#'
#' @param output_dir The run's output directory.
#' @param config_ids The configs in this run's grid.
#' @param scoring This run's scoring record.
#' @param call The frame to report a refusal from; the default is the
#'   caller's, so the error reads as `evaluate()`'s.
#' @param collector The verb's collector, from `log_open()`, which records
#'   the files it could not use.
#' @return List with `slices` (each kept configuration's slice, its unit's
#'   records on it, named by config id) and `notes` (character, one tree
#'   line per kind of dropped checkpoint and per file it could not use;
#'   empty when there were none).
#' @keywords internal
#' @noRd
load_eval_checkpoints <- function(output_dir, config_ids, scoring, collector, call = rlang::caller_env()) {

  store <- read_checkpoint_store(output_dir)
  gated <- gate_checkpoints(store$files, scoring, config_ids)

  ## -------------------------------------------------------------------------
  ## Refuse a directory holding another run's results
  ## -------------------------------------------------------------------------

  if (length(gated$refused) > 0) {

    first <- gated$refused[[1]]
    diffs <- describe_settings_diff(first$stored_settings, scoring$settings,
                                    first$settings_differ)

    if (first$verdict == "data_mismatch") {

      abort_checkpoint_data_mismatch(
        stored        = first$fingerprint,
        current       = scoring$data,
        output_dir    = output_dir,
        source        = first$source,
        differ        = first$data_differ,
        settings_diff = diffs,
        stored_seed   = if ("seed" %in% first$settings_differ) first$stored_settings$seed,
        call          = call
      )

    }

    abort_checkpoint_settings_mismatch(diffs, output_dir, first$source,
                                       call = call)

  }

  ## -------------------------------------------------------------------------
  ## Report what was dropped, and what could not be read
  ## -------------------------------------------------------------------------

  dropped <- function(n, what) {
    if (n > 0) paste0("Dropped ", n, " checkpoint", if (n > 1) "s", " ", what)
  }

  ## A file of another format is named as one before anything in it is
  ## read. Checkpoints scored under a different regime (SCORING_SCHEMA) are
  ## not comparable to what this run produces, and ranking them together
  ## would make best_config an artifact of which regime scored each config;
  ## those that record less than this run cannot be checked against it.
  notes <- c(
    dropped(gated$n_earlier_format,
            "written in an earlier checkpoint format, by an earlier version of horizons (will be re-evaluated)"),
    dropped(gated$n_later_format,
            "written in a later checkpoint format, by a later version of horizons (will be re-evaluated)"),
    dropped(gated$n_not_in_grid,
            if (gated$n_not_in_grid > 1) "for configurations not in this grid" else "for a configuration not in this grid"),
    dropped(gated$n_foreign, "written under an earlier schema (will be re-evaluated)")
  )

  if (length(store$unreadable) > 0) {

    log_unreadable_checkpoints(collector, store$unreadable, output_dir)

    notes <- c(notes, paste0("Could not use ", names(store$unreadable), ": ",
                             unname(store$unreadable), " (will be re-evaluated)"))

  }

  list(
    slices = lapply(gated$kept, function(cand) cand$file$slice),
    notes  = notes %||% character(0)
  )

}

#' Write one configuration's slice to the per-config store
#'
#' @param slice The configuration's slice, its unit's records on it as the
#'   attribute `"unit_records"`, which the checkpoint keeps.
#' @param scoring The run's scoring record, which each file carries for the
#'   gate of a run that resumes it ([checkpoint_verdict()]).
#' @param checkpoint_dir The `checkpoints/` directory.
#' @return `NULL` when the file was written; otherwise why it could not be,
#'   as [write_output_file()] reports it.
#' @keywords internal
#' @noRd
write_checkpoint <- function(slice, scoring, checkpoint_dir) {

  ## With its unit's records, so a run that resumes the configuration raises
  ## its warnings again, as the run that evaluated it did
  ## (lift_unit_records())
  write_output_file(list(format = CHECKPOINT_FORMAT, slice = slice, scoring = scoring),
                    checkpoint_path(checkpoint_dir, slice$results$config_id))

}

#' Where a configuration's checkpoint lives
#'
#' @param checkpoint_dir The `checkpoints/` directory.
#' @param config_id Character(1).
#' @return Character(1).
#' @keywords internal
#' @noRd
checkpoint_path <- function(checkpoint_dir, config_id) {

  file.path(checkpoint_dir, paste0(config_id, ".rds"))

}

#' Write a file into an output directory, whole or not at all
#'
#' @description
#' The one writer for what `evaluate()` puts in its `output_dir`: the
#' manifest, each configuration's checkpoint, and the files a run keeps in
#' `tmp/` for its own use ([run_files_dir()]). The file is saved with
#' `saveRDS()` under a `.rds.tmp` name the store does not list and renamed
#' into place ([write_file_whole()]), so a reader (the monitor polls while
#' workers write) never sees half a file. A write that fails, or a rename
#' that is refused, leaves no temporary file behind, and what base R said
#' about it (a warning before an error, or the rename's warning) is returned
#' rather than raised, for the verb to stop on.
#'
#' @param value The object to save.
#' @param path The file to write.
#' @return `NULL` when the file was written; otherwise Character(1), why it
#'   could not be.
#' @keywords internal
#' @noRd
write_output_file <- function(value, path) {

  write_file_whole(value, path, save = saveRDS, tmp_ext = ".rds.tmp")

}

#' Create an output directory, reporting why it could not be
#'
#' @param path The directory, created with its parents when absent.
#' @return `NULL` when it exists; otherwise Character(1), why it could not
#'   be created.
#' @keywords internal
#' @noRd
create_output_dir <- function(path) {

  if (dir.exists(path)) return(NULL)

  reasons <- character(0)

  withCallingHandlers(
    dir.create(path, recursive = TRUE),
    warning = function(w) {
      reasons <<- c(reasons, condition_summary(w))
      rlang::cnd_muffle(w)
    }
  )

  if (dir.exists(path)) return(NULL)

  if (length(reasons) == 0) reasons <- "the directory could not be created"

  paste(unique(reasons), collapse = "; ")

}

#' The directory of the files a run keeps in `output_dir` for its own use
#'
#' @description
#' `<output_dir>/tmp/`, apart from the results (`checkpoints/` and
#' `eval_manifest.rds`), so nothing that reads results lists what is in it:
#' the configs axis's payload, and the fold preparations
#' (`fold-<key>.rds`, [put_fold_entry()]).
#'
#' @param output_dir The run's `output_dir`.
#' @return Character(1).
#' @keywords internal
#' @noRd
run_files_dir <- function(output_dir) {

  file.path(output_dir, "tmp")

}

#' Remove a run file, and its directory when that is left empty
#'
#' @description
#' Called as `evaluate()` exits, however it exits, so it raises nothing: a
#' file already gone is left so, and on Windows a file a daemon still holds
#' past the wait for its release ([remove_run_paths()]) stays until the next
#' call into `output_dir` removes it ([clear_run_files()]).
#'
#' @param path The file.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
remove_run_file <- function(path) {

  remove_run_paths(path)
  remove_empty_dir(dirname(path))

}

#' Remove run files, waiting briefly for a daemon to let go of them
#'
#' @description
#' Called as `evaluate()` exits, however it exits, so it raises nothing. On
#' an interrupt or a stop, the dispatch window cancels the tasks in flight
#' before this runs ([dispatch_units()]), but a canceled task can still have
#' a run file open for a moment, and Windows does not delete a file another
#' process holds open. So the removal is tried again every
#' `DISPATCH_POLL_SECONDS` until the paths are gone or `wait` seconds have
#' passed. Elsewhere the first try removes them, so nothing waits. A path
#' still there after the wait stays: under `tempdir()` until R exits, in
#' `output_dir` until the next call into it removes it ([clear_run_files()]).
#'
#' @param paths Character. Files, or directories, which go with their
#'   contents.
#' @param wait Numeric(1). Seconds to keep trying.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
remove_run_paths <- function(paths, wait = RUN_FILES_RELEASE_SECONDS) {

  deadline <- Sys.time() + wait

  repeat {
    unlink(paths, recursive = TRUE)
    if (!any(file.exists(paths)) || Sys.time() >= deadline) return(invisible(NULL))
    Sys.sleep(DISPATCH_POLL_SECONDS)
  }

}

#' Remove the run files an earlier call left in `output_dir`
#'
#' @description
#' The call that writes the manifest owns `output_dir`, so one directory
#' serves one run at a time. Once that call's checkpoint gates have passed,
#' it removes what an earlier call left in `tmp/` and it cannot use: a
#' payload, which belongs to the call that wrote it, the writer's temporary
#' file from a write that was cut off, and every fold preparation it does
#' not need (another run's data, settings or seed are under other names). A
#' call removes its own payload as it exits, and its fold preparations once
#' every configuration has its row, by this clearing keeping nothing, so
#' these are left by a call that was interrupted or killed, or on Windows by
#' one whose daemon held the file past the wait for its release
#' ([remove_run_paths()]). Any other file in `tmp/` is
#' left alone; the directory goes when it is left empty.
#'
#' @param output_dir The run's `output_dir`.
#' @param keep Character. The fold preparations' files this call needs
#'   ([fold_unit_files()]), which it reuses or builds again.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
clear_run_files <- function(output_dir, keep = character(0)) {

  dir <- run_files_dir(output_dir)

  folds <- list.files(dir, pattern = "^fold-.*\\.rds$")

  unlink(c(list.files(dir, pattern = "^payload-.*\\.rds$|\\.rds\\.tmp$", full.names = TRUE),
           file.path(dir, setdiff(folds, keep))))
  remove_empty_dir(dir)

}

#' Remove a directory that holds nothing
#'
#' @param dir The directory. Anything that is not a directory, or a directory
#'   holding a file, is left alone.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
remove_empty_dir <- function(dir) {

  ### unlink() removes a directory only with recursive = TRUE, so it is
  ### called only once the directory is found empty
  if (dir.exists(dir) && length(list.files(dir, all.files = TRUE, no.. = TRUE)) == 0L) {
    unlink(dir, recursive = TRUE)
  }

  invisible(NULL)

}

#' Finish a configuration: the circuit breaker, then its checkpoint
#'
#' @description
#' What `evaluate()` does with each configuration's slice as it finishes, on
#' either path: the sequential loop as each configuration returns, and the
#' configs axis as its window collects each one ([dispatch_configs()]), so
#' this session writes every checkpoint. The slice feeds the breaker
#' ([breaker_feed()]), with its failure ([slice_failure()]), which holds back
#' a run of identical failures until it disarms; when it trips with
#' configurations still to run the run stops ([abort_breaker_trip()]), the
#' held configurations not checkpointed. Once nothing is left to run it
#' releases what it holds, ordinary failures after all, tripped or not, so
#' the call ends as any other whose configurations all failed. The slices
#' released are written to the store, and a write that fails stops the run
#' with the tables so far ([write_checkpoints()]).
#'
#' @param slice The configuration's slice.
#' @param config The configuration, a one-row data frame: the breaker reads
#'   its model, transformation, preprocessing and feature selection.
#' @param breaker From [new_breaker()].
#' @param n_left Integer(1). The configurations still to run once this one
#'   is done, not those resumed from checkpoints: on the configs axis those
#'   not yet collected, in flight or waiting.
#' @param checkpoint_dir The `checkpoints/` directory, or `NULL` without an
#'   `output_dir`.
#' @param scoring The run's scoring record, which each checkpoint carries.
#' @param finished List of the slices finished so far, this one among them,
#'   whose tables a stop carries as its `results`.
#' @param call The frame a stop reports: `evaluate()`'s.
#' @return `NULL`, invisibly; or does not return, when the run stops.
#' @keywords internal
#' @noRd
finish_config <- function(slice, config, breaker, n_left, checkpoint_dir, scoring, finished,
                          call = rlang::caller_env()) {

  released <- breaker_feed(breaker, slice, config, slice_failure(slice))

  if (breaker$tripped && n_left > 0) abort_breaker_trip(breaker, bind_slices(finished, "evaluation"), n_left, call = call)

  if (n_left == 0) released <- c(released, breaker_release(breaker))

  if (!is.null(checkpoint_dir)) write_checkpoints(released, scoring, checkpoint_dir, finished, call = call)

  invisible(NULL)

}

#' Write slices to the checkpoint store, stopping on the first that fails
#'
#' @param slices List of configurations' slices.
#' @param scoring The run's scoring record.
#' @param checkpoint_dir The `checkpoints/` directory.
#' @param finished List of the slices finished so far, whose tables are
#'   carried as `results` when a write fails.
#' @param call The frame the error reports: `evaluate()`'s.
#' @return `NULL`, invisibly; aborts through [abort_output_write()].
#' @keywords internal
#' @noRd
write_checkpoints <- function(slices, scoring, checkpoint_dir, finished, call = rlang::caller_env()) {

  for (slice in slices) {

    failed <- write_checkpoint(slice, scoring, checkpoint_dir)

    if (!is.null(failed)) {
      abort_output_write(checkpoint_path(checkpoint_dir, slice$results$config_id), failed,
                         bind_slices(finished, "evaluation"), call = call)
    }

  }

  invisible(NULL)

}

#' Stop the call because a write to `output_dir` failed
#'
#' @description
#' A write that fails once will fail for every configuration after it, so the
#' run stops at once, as systemic, with the tables of the configurations
#' finished so far, which its message points to when it holds any
#' ([resume_hint()]).
#'
#' @param path The file or directory that could not be written.
#' @param reason Character(1). Why, from [write_output_file()] or
#'   [create_output_dir()].
#' @param results The results tables so far ([bind_slices()]), carried as
#'   `results`.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_systemic`
#'   (kind `run`).
#' @keywords internal
#' @noRd
abort_output_write <- function(path, reason, results, call = rlang::caller_env()) {

  dir  <- dirname(path)
  name <- basename(path)
  ### The verb resume_hint()'s line names, interpolated here
  verb <- "evaluate"

  abort_horizons(c(
    "{.fn evaluate} could not write to {.path {dir}}, so the run cannot go on.",
    "x" = "{name}: {reason}",
    resume_hint(results, NULL),
    "i" = "Make {.path {dir}} writable, or set another {.code control_horizons(output_dir = )}."
  ), kind = "run", class = "horizons_error_systemic", results = results, call = call)

}

#' Record the files in the store that could not be used
#'
#' @param collector The verb's collector, from `log_open()`.
#' @param unreadable Reasons, named by file relative to `output_dir`: a read
#'   error, a file that is not a checkpoint, or a checkpoint under a name
#'   other than its config's.
#' @param output_dir The run's output directory.
#' @return `NULL`, invisibly; adds one note to the collector, its ids the
#'   files.
#' @keywords internal
#' @noRd
log_unreadable_checkpoints <- function(collector, unreadable, output_dir) {

  n_files <- length(unreadable)
  details <- paste0(names(unreadable), ": ", unname(unreadable))

  ## Each detail is substituted, not inlined, so braces in upstream error
  ## text are never read as cli markup.
  log_note(collector, c(
    "{n_files} file{?s} in {.path {output_dir}} could not be used as {cli::qty(n_files)}{?a checkpoint/checkpoints}, so {cli::qty(n_files)}{?its configuration was/their configurations were} evaluated again.",
    stats::setNames(sprintf("{details[%d]}", seq_len(n_files)), rep("x", n_files))
  ), ids = names(unreadable))

  invisible(NULL)

}

#' Lift what the configurations reported onto the call's log
#'
#' @description
#' [evaluate_single_config()] returns its unit's records on its slice, as
#' the attribute `"unit_records"`, since records are data and cross from a
#' worker with the slice. The horizons warnings among them go to the call's
#' collector in one pass, with their notes ([log_unit_records()]), so a
#' message several configurations raised is one event naming them all, and
#' the attribute is dropped from the slices. A slice resumed from a
#' checkpoint carries the records its checkpoint kept ([write_checkpoint()]),
#' so a resumed run raises its earlier configurations' warnings again, every
#' topic alike, as one event with the warnings of those it ran; a checkpoint
#' with none lifts nothing.
#'
#' @param slices List of configurations' slices.
#' @param collector The call's collector, from [log_open()].
#' @return `slices`, without the attribute.
#' @keywords internal
#' @noRd
lift_unit_records <- function(slices, collector) {

  log_unit_records(collector, dplyr::bind_rows(lapply(slices, attr, "unit_records")))

  drop_unit_records(slices)

}

#' Slices without their units' records
#'
#' @param slices List of configurations' slices.
#' @return `slices`, each without the attribute `"unit_records"`.
#' @keywords internal
#' @noRd
drop_unit_records <- function(slices) {

  lapply(slices, function(slice) {
    attr(slice, "unit_records") <- NULL
    slice
  })

}

## ---------------------------------------------------------------------------
## Stopping early: the circuit breaker and a worker's death
## ---------------------------------------------------------------------------
## Both stop the call with horizons_error_systemic and the rows so far, since
## every configuration still to run would fail the same way.

#' A circuit breaker for the configurations a run evaluates
#'
#' @description
#' Armed from the start, it watches the configurations as they finish (on
#' the configs axis, in the order the window collects them), not the rows
#' loaded from checkpoints. A success, a configuration whose search was
#' skipped, or a
#' failure unlike those before it disarms it for the rest of the call. While
#' armed it holds back the rows of the identical failures so far, and it
#' trips once there are `limit` of them spanning two values of each part of
#' a configuration that the configurations it watches vary in
#' (`BREAKER_FACTORS`: the model, the transformation, the preprocessing and
#' the feature selection), while configurations remain to be run (with none
#' left, the caller releases the rows instead). A failure that belongs to one
#' value of one of them, such as one feature selection's fold preparation
#' or one model's engine, never trips it, whatever order the configurations
#' finish in: only one every value of every part shares does.
#'
#' @param limit A whole number of at least 2, or `FALSE` for no breaker
#'   (`control_horizons(breaker = )`).
#' @param configs The configurations it watches: those the call runs, not
#'   those resumed from checkpoints. A data frame with the columns
#'   `names(BREAKER_FACTORS)`.
#' @return An environment: `armed`, `tripped`, the run's `key`, its `held`
#'   units, the `cause` (the first held failure's message), the `factors`
#'   the configurations vary in, and `values`, by factor, the held units'
#'   values of each.
#' @keywords internal
#' @noRd
new_breaker <- function(limit, configs) {

  factors <- names(BREAKER_FACTORS)

  breaker         <- new.env(parent = emptyenv())
  breaker$limit   <- limit
  breaker$armed   <- !isFALSE(limit)
  breaker$tripped <- FALSE
  breaker$key     <- NULL
  breaker$held    <- list()
  breaker$cause   <- NULL
  breaker$factors <- factors[vapply(factors, function(f) length(unique(configs[[f]])) >= 2L, logical(1))]
  breaker$values  <- stats::setNames(rep(list(character(0)), length(breaker$factors)), breaker$factors)

  breaker

}

#' Feed the breaker one finished unit
#'
#' @description
#' The breaker reads only what its caller says of the unit, so it holds a
#' configuration's result and a member alike.
#'
#' @param breaker From [new_breaker()].
#' @param unit What the unit returned, which the breaker holds or passes on.
#' @param config The configuration: a one-row data frame with the columns
#'   `names(BREAKER_FACTORS)`.
#' @param failure `NULL` when the unit did not fail; otherwise a list with
#'   its `config_id`, the failure's root `class` and its `message`.
#' @return List of the units that may be checkpointed now: `unit`, with the
#'   held units when it disarms the breaker, or none while the breaker holds
#'   it. Sets `breaker$tripped` when this unit trips it.
#' @keywords internal
#' @noRd
breaker_feed <- function(breaker, unit, config, failure) {

  if (!breaker$armed) return(list(unit))

  key <- if (!is.null(failure)) breaker_key(failure)

  if (is.null(key) || (!is.null(breaker$key) && !identical(key, breaker$key))) {

    return(c(breaker_release(breaker), list(unit)))

  }

  breaker$key   <- key
  breaker$cause <- breaker$cause %||% failure$message
  breaker$held  <- c(breaker$held, list(unit))

  for (f in breaker$factors) breaker$values[[f]] <- c(breaker$values[[f]], config[[f]])

  breaker$tripped <- length(breaker$held) >= breaker$limit &&
    all(lengths(lapply(breaker$values, unique)) >= 2L)

  list()

}

#' Disarm the breaker, releasing the units it held
#'
#' @param breaker From [new_breaker()].
#' @return List of the held units.
#' @keywords internal
#' @noRd
breaker_release <- function(breaker) {

  held          <- breaker$held
  breaker$held  <- list()
  breaker$armed <- FALSE

  held

}

#' What makes two failures the same, for the breaker
#'
#' @param failure A list with the failed unit's `config_id`, the failure's
#'   root `class` and its `message`, as [breaker_feed()] takes it.
#' @return Character(1): the failure's class and its message, with the
#'   configuration's id, the numbers and the spacing set aside. The message
#'   starts with the step, so a failure in another step is another failure.
#' @keywords internal
#' @noRd
breaker_key <- function(failure) {

  message <- gsub(failure$config_id, "<config>", failure$message, fixed = TRUE)
  message <- gsub("[0-9]+", "#", message)
  message <- gsub("[[:space:]]+", " ", trimws(message))

  paste(failure$class, message, sep = "\r")

}

#' Stop the call because the breaker tripped
#'
#' @param breaker From [new_breaker()], tripped.
#' @param results The results table so far, carried as `results`.
#' @param n_left Integer(1). The units it would still have run (not those
#'   resumed from checkpoints).
#' @param verb Character(1). The verb that stops, `"evaluate"` or `"fit"`.
#' @param units Character(1). What its units are called, plural.
#' @param checkpoints Logical(1). Whether the verb checkpoints its units, so
#'   the error says the held rows were not.
#' @param call The frame the error reports.
#' @return Does not return; aborts with class `horizons_error_systemic`
#'   (kind `run`), the results so far as `results`.
#' @keywords internal
#' @noRd
abort_breaker_trip <- function(breaker,
                               results,
                               n_left,
                               verb        = "evaluate",
                               units       = "configurations",
                               checkpoints = TRUE,
                               call        = rlang::caller_env()) {

  n_failed <- length(breaker$held)
  cause    <- breaker$cause

  ## What the failures span: "across 2 models and 2 feature selections"
  spans  <- vapply(breaker$factors, function(f) {
    paste(length(unique(breaker$values[[f]])), BREAKER_FACTORS[[f]])
  }, character(1))
  across <- if (length(spans)) paste0(", across ", cli::ansi_collapse(spans, sep2 = " and ", last = " and ")) else ""

  abort_horizons(c(
    "The first {n_failed} {units} to run all failed the same way{across}, so {.fn {verb}} stopped rather than run the other {n_left}.",
    "x" = "{cause}",
    "i" = if (checkpoints) {
      "They are in this error's {.field results} field and were not checkpointed, so a run after the fix evaluates them."
    } else {
      "They are in this error's {.field results} field."
    },
    "i" = "To run every one anyway, use {.code control_horizons(breaker = FALSE)}; to see the first failure's backtrace, {.code control_horizons(debug = TRUE)}."
  ), kind = "run", class = "horizons_error_systemic", results = results, call = call)

}

#' Stop the call when a daemon dies under tune, or a unit lacks a package
#'
#' @description
#' Wraps one unit of work: a configuration, a member, the meta-learner, or the
#' configs axis's whole dispatch. Two things are turned into
#' `horizons_error_systemic`, with the rows finished so far when the verb has
#' rows: a package missing where the work ran, and, where tune runs the
#' unit's work on the daemons, fewer daemons connected after the unit than
#' before it. Every other error passes through untouched, a systemic one
#' included: whoever raises a systemic stop gives it the rows so far.
#'
#' Under tune (`daemons = TRUE`: the resamples axis, `fit()` and
#' `ensemble()`'s tuned meta-learners) a death is not an error: tune binds
#' the dead task's value, which fails as dplyr's "Argument 1 must be a data
#' frame" and is contained as the unit's failure, or, inside a Bayesian
#' iteration, stops the search quietly. So the connected daemons are read
#' before the unit and after it, on its return and on its error, and fewer
#' after is a death. A daemon that exits under `maxtasks`, `idletime` or
#' `walltime` lowers the count too, and the count cannot tell the two apart;
#' the out-of-memory count, read beside it ([oom_kills()]), says memory ran
#' out when it rose over the unit.
#' With fewer than two connected before the unit, the run stops at once
#' ([abort_no_daemons()]): tune would run the unit sequentially, silently,
#' which is the gate [check_parallel_backend()] keeps before the run. On the
#' configs axis the window ([dispatch_configs()]) reads each task's value and
#' raises a daemon's death and the no-daemons stop itself.
#'
#' A package missing where a unit ran, which the verb checked in the session
#' before the run, reaches here as the unit's `horizons_error_missing_package`
#' ([missing_package_signal()]), or on the configs axis as the worker's.
#'
#' @param expr The work that dispatches to daemons.
#' @param results The results table finished so far, carried as `results`;
#'   evaluated only when the run stops. `NULL` when the verb has no rows to
#'   carry (`ensemble()`), and then the message promises none.
#' @param output_dir The run's `output_dir`, or `NULL`.
#' @param verb Character(1). The verb that stops: `"evaluate"`, `"fit"` or
#'   `"ensemble"`.
#' @param daemons Logical(1). Whether tune runs this unit's work on the
#'   daemons, so a death is read from the connected daemons.
#' @param call The frame the error reports.
#' @return The value of `expr`.
#' @keywords internal
#' @noRd
stop_on_worker_death <- function(expr, results, output_dir = NULL, verb = "evaluate",
                                 daemons = FALSE, call = rlang::caller_env()) {

  if (daemons) {

    before       <- connected_daemons()
    kills_before <- oom_kills()

    if (before < 2L) {
      abort_no_daemons(results, output_dir = output_dir, verb = verb, connected = before, call = call)
    }

  }

  fell  <- function() daemons && connected_daemons() < before
  kills <- function() oom_kills() - kills_before

  ## One handler for both cases. try_fetch() nests its handlers, so with one
  ## per class the systemic error raised for one would be caught by another
  ## and wrapped a second time.
  died <- function(e) {

    missing <- inherits(e, "horizons_error_missing_package")

    if (!missing && !fell()) return(rlang::zap())

    abort_worker_death(e, missing, results, output_dir, verb, call, kills = if (!missing) kills())

  }

  value <- rlang::try_fetch(expr, error = died)

  if (fell()) abort_worker_death(NULL, FALSE, results, output_dir, verb, call, kills = kills())

  value

}

#' Stop the call because a daemon left during a unit, or the unit lacks a
#' package
#'
#' @param cause The unit's error, or `NULL` when the death left none.
#' @param missing Logical(1). Whether `cause` is a package missing where the
#'   unit ran.
#' @param results,output_dir,verb,call As [stop_on_worker_death()]'s.
#' @param kills Integer(1). The out-of-memory count's rise over the unit
#'   ([oom_kills()]), `NA` when it could not be read. When it rose the
#'   message says memory ran out ([death_cause_lines()]); otherwise it says
#'   only what the count of daemons shows, since a daemon that exits under
#'   its own limit is not a death.
#' @return Does not return; aborts with class `horizons_error_systemic`
#'   (kind `run`), chained to `cause`.
#' @keywords internal
#' @noRd
abort_worker_death <- function(cause, missing, results, output_dir, verb, call, kills = NA_integer_) {

  summary <- if (missing) condition_summary(cause)

  abort_horizons(c(
    if (missing) {
      "A package {.fn {verb}} needs is not installed where its work ran, so the run cannot go on."
    } else {
      "A mirai daemon stopped while {.fn {verb}} was running, so the run cannot go on."
    },
    "x" = if (missing) "{summary}",
    ### Either the run was parallel, or the door's lists missed the package
    "i" = if (missing) {
      "{.fn {verb}} checked this session for the packages it knows of before the run. If the run was parallel, a daemon's library lacks this one: install it there. If not, {.fn {verb}} does not check for it, which is a bug in horizons: install it, and please report it."
    } else {
      "Fewer mirai daemons were connected after the work than before it: one died, or exited under {.arg maxtasks}, {.arg idletime} or {.arg walltime}, which the count cannot tell apart."
    },
    if (!missing && isTRUE(kills > 0L)) death_cause_lines(kills),
    resume_hint(results, output_dir)
  ), kind = "run", class = "horizons_error_systemic", parent = cause,
  results = results, call = call)

}

## ---------------------------------------------------------------------------
## Checkpoint settings provenance
## ---------------------------------------------------------------------------
## The data fingerprint identifies the rows a checkpoint was scored on; this
## records how it was tuned. Settings are compared by name rather than hashed
## whole, so a refusal can name what changed, and a checkpoint that records
## no value for a setting added to the list later is re-evaluated rather than
## refused.

#' Record the settings a run's results depend on
#'
#' @param ... Named settings. Numbers are stored as doubles, so `10L` and `10`
#'   record the same value.
#' @return Named list.
#' @keywords internal
#' @noRd
eval_settings <- function(...) {

  normalize_eval_settings(list(...))

}

#' @rdname eval_settings
#' @noRd
normalize_eval_settings <- function(settings) {

  lapply(settings, function(v) if (is.numeric(v)) as.double(v) else v)

}

#' Compare a checkpoint's record with this run's, field by field
#'
#' Used for the tuning settings and for the training-data fields alike.
#'
#' @param stored The checkpoint's record, or `NULL`.
#' @param current This run's record, or `NULL` when unknown.
#' @return List with `differ` (fields both record, with different values)
#'   and `missing` (fields this run records and the checkpoint does not).
#' @keywords internal
#' @noRd
compare_record <- function(stored, current) {

  stored  <- normalize_eval_settings(stored %||% list())
  current <- normalize_eval_settings(current %||% list())

  ## `%in%` rather than intersect()/setdiff(): this runs once per checkpoint
  ## on every monitor poll, and the set functions cost a tryCatch each.
  wanted  <- as.character(names(current))
  present <- wanted %in% names(stored)
  shared  <- wanted[present]

  same <- vapply(shared, function(nm) identical(stored[[nm]], current[[nm]]),
                 logical(1), USE.NAMES = FALSE)

  list(
    differ  = shared[!same],
    missing = wanted[!present]
  )

}

#' Describe differing settings for a message
#'
#' @param stored,current Settings records.
#' @param differ Names of the settings that differ.
#' @return Character vector, one `"name = old (this run: new)"` per setting.
#' @keywords internal
#' @noRd
describe_settings_diff <- function(stored, current, differ) {

  vapply(differ, function(nm) {
    paste0(nm, " = ", format_setting_value(stored[[nm]]),
           " (this run: ", format_setting_value(current[[nm]]), ")")
  }, character(1), USE.NAMES = FALSE)

}

#' Format one setting's value for a message
#'
#' @param v A setting's value.
#' @return Character scalar.
#' @keywords internal
#' @noRd
format_setting_value <- function(v) {

  if (length(v) == 1 && is.na(v)) return("NA")

  ## trim: format() pads a vector's elements to one width, which put a
  ## second space into "-Inf,  Inf" for the outcome range (#76)
  paste(format(v, trim = TRUE), collapse = ", ")

}

#' Abort on checkpoints tuned under different settings
#'
#' @param diffs Differences from [describe_settings_diff()].
#' @param output_dir The checkpoint directory being resumed.
#' @param source Which file carried the mismatching settings.
#' @param call The frame to report the error from (`evaluate()`'s).
#' @return Never returns; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
abort_checkpoint_settings_mismatch <- function(diffs, output_dir, source,
                                               call = rlang::caller_env()) {

  abort_horizons(c(
    "Checkpoints in {.path {output_dir}} were tuned under different settings.",
    "x" = "{.file {source}} was tuned with {diffs}.",
    "i" = "Resuming would rank results tuned under two sets of settings together, and warm-start {.fn fit} from them.",
    "i" = "Use a different {.arg output_dir}, or delete the checkpoints in {.path {output_dir}}."
  ), kind = "input", call = call)

}

## ---------------------------------------------------------------------------
## Checkpoint data provenance
## ---------------------------------------------------------------------------
## A checkpoint is keyed by config_id, which identifies the pipeline but not
## the rows it was scored on. The run's scoring record carries the identity
## of the training and test rows to every checkpoint write, and the gate
## checks it on every read.

#' Fingerprint the training data a run is scoring
#'
#' The hash is over the sorted identifier column plus the name of the outcome
#' column, so it is invariant to row order and to the split's RNG but changes
#' the moment either the row set or the response changes.
#'
#' The outcome is in the hash because `generate_config_id()` does not hash it:
#' `configure(outcome = "clay")` and `configure(outcome = "oc")` on the same
#' rows produce the same config ids, so without this the two runs would resume
#' each other's CV results in a shared `output_dir`. That became reachable when
#' `select_training()` started returning every pool response on one object. The
#' per-config transformation needs no such treatment — it is already part of
#' the config id, so it cannot collide.
#'
#' The hash says nothing about the values on those rows, so re-standardized
#' spectra (#64 moved the grid for the same samples) or a rescaled outcome
#' under the same name resumed stale results silently (#42). `data_fields`
#' records them by name: the outcome, the sample ids, the role-map rows whose
#' roles shape a row (`id`, `outcome`, `predictor`), and the outcome and the
#' axis's values ([axis_columns()]: the predictors and any masked columns,
#' whose values reach the model through the windows beside them) in id
#' order. The masked set is the axis less the predictors, so a column whose
#' role flips between the two moves `roles`. On an object with nothing
#' masked both fields are what they were before the role existed, so its
#' checkpoints resume. They are compared field by field, like the
#' tuning settings, so a refusal can say what changed, and a row with no
#' value for a field this run records is re-evaluated rather than refused.
#' Each value field hashes column by column, so the cost is one pass over
#' the matrix (about 0.3 s at 17,788 x 1,701) with one column in
#' memory at a time; it runs once per run, and the parallel worker is sent
#' the result rather than recomputing it.
#'
#' @param train_data Training rows (the analysis half of the split).
#' @param role_map The object's role map; the `"id"` role names the identifier
#'   column (falling back to `sample_id`), the `"outcome"` role the response,
#'   and the axis (the `"predictor"` and any masked columns) the value
#'   columns hashed.
#' @return List with `data_hash` (character, `NA` when no identifier column is
#'   available), `data_n_rows` (integer) and `data_fields` (named list of
#'   character: `outcome`, `ids`, `roles`, `outcome_values`, `predictors`;
#'   `NULL` when no identifier column is available).
#' @keywords internal
#' @noRd
eval_data_fingerprint <- function(train_data, role_map = NULL) {

  has_roles <- !is.null(role_map) && "role" %in% names(role_map)

  id_col <- if (has_roles) id_column(role_map) else "sample_id"

  outcome_col <- if (has_roles) {
    role_map$variable[role_map$role == "outcome"]
  } else {
    character(0)
  }

  outcome_col <- if (length(outcome_col) > 0) {
    sort(as.character(outcome_col))
  } else {
    NA_character_
  }

  ## No identifier column: the run is unverifiable rather than wrongly
  ## verified, so the checkpoint gate resumes no row into it.
  if (!id_col %in% names(train_data)) {

    return(list(
      data_hash   = NA_character_,
      data_n_rows = as.integer(nrow(train_data)),
      data_fields = NULL
    ))

  }

  ids <- as.character(train_data[[id_col]])

  ## Unchanged from its first version, which every checkpoint and manifest
  ## records. Its presence marks a fingerprinted row; its value is not
  ## compared, since sort() follows the session's collation and the fields
  ## below carry the same ids in a fixed order.
  data_hash <- hash_object(list(
    ids     = sort(ids),
    outcome = outcome_col
  ))

  ## -------------------------------------------------------------------------
  ## The values on those rows, by name
  ## -------------------------------------------------------------------------

  values <- row_value_hashes(train_data, role_map)

  ## Only the roles that shape a row's contents. build_recipe() models the
  ## outcome on the predictors, and the id names the rows; a sibling
  ## `response` becomes `response_hold` and `meta` stays `meta`, neither
  ## reaching the model. So add_response() of another property, or a new meta
  ## column, between two runs does not refuse a resume. The masked columns,
  ## whose values the windows beside them read, are the axis less the
  ## predictors: `predictors` hashes the axis by name, so a change of mask
  ## moves this field through the predictor rows.
  roles <- if (has_roles) {
    shaping <- role_map$role %in% c("id", "outcome", "predictor")
    data.frame(variable = as.character(role_map$variable[shaping]),
               role     = as.character(role_map$role[shaping]))
  } else {
    NULL
  }

  data_fields <- list(
    outcome        = paste(outcome_col, collapse = ", "),
    ids            = values$ids,
    roles          = hash_object(roles, algo = "xxhash64"),
    outcome_values = values$outcome_values,
    predictors     = values$predictors
  )

  list(
    data_hash   = data_hash,
    data_n_rows = as.integer(nrow(train_data)),
    data_fields = data_fields
  )

}

#' Hash a part's sample ids and the values on its rows
#'
#' The one rule both parts of the split are hashed by: the ids, the outcome's
#' values and the axis's values ([axis_columns()]), each in the ids' radix
#' order, which is locale-independent, so the hashes agree across machines
#' and do not depend on the rows' order.
#'
#' @param data A part of the split, holding the identifier column.
#' @param role_map The object's role map, or `NULL` (then `sample_id` is the
#'   identifier and no value column is hashed).
#' @return Named list of character: `ids`, `outcome_values`, `predictors`.
#' @keywords internal
#' @noRd
row_value_hashes <- function(data, role_map = NULL) {

  has_roles <- !is.null(role_map) && "role" %in% names(role_map)
  ids       <- as.character(data[[if (has_roles) id_column(role_map) else "sample_id"]])
  by_id     <- order(ids, method = "radix")

  role_cols <- function(role) {
    if (has_roles) as.character(role_map$variable[role_map$role == role]) else character(0)
  }

  list(
    ids            = hash_object(ids[by_id], algo = "xxhash64"),
    outcome_values = hash_columns(data, role_cols("outcome"), by_id),
    predictors     = hash_columns(data, if (has_roles) axis_columns(role_map) else character(0), by_id)
  )

}

#' Fingerprint the training rows a response trim set aside
#'
#' No model is fitted on them, but their outcomes set the response bound the
#' test-set and training-set metrics are scored under, by `fit()`'s rule (the
#' rows fitted on and the rows trimmed), so a resumed configuration's stored
#' readings are only as current as they are. Their ids and outcome values
#' are hashed by the training rows' rule ([row_value_hashes()]) into a record
#' of their own, which `evaluate()` keeps only when it applies the bound,
#' since without it they shape nothing stored, and which the checkpoint gate
#' compares after the training fields when the run and the checkpoint both
#' applied it, refusing a difference as it refuses a changed training row.
#' Their predictors reach nothing a run stores, so they are not recorded, and
#' the fold preparations are not keyed by the record, since no fold reads a
#' trimmed row. Without a trim it is the record of no rows.
#'
#' @param trimmed_rows The training rows the trim set aside, with their
#'   outcome.
#' @param role_map The object's role map.
#' @return List with `trimmed_fields` (named list of character: `ids`,
#'   `outcome_values`; `NULL` when no identifier column is available).
#' @keywords internal
#' @noRd
trimmed_rows_fingerprint <- function(trimmed_rows, role_map = NULL) {

  has_roles <- !is.null(role_map) && "role" %in% names(role_map)
  id_col    <- if (has_roles) id_column(role_map) else "sample_id"

  list(
    trimmed_fields = if (id_col %in% names(trimmed_rows)) row_value_hashes(trimmed_rows, role_map)[c("ids", "outcome_values")]
  )

}

#' Fingerprint the test rows a run is scoring
#'
#' The test rows are scored once per configuration, after its search, so a
#' resumed configuration's test metrics are only as current as the rows they
#' were computed on. They are hashed by the training rows' rule
#' ([row_value_hashes()]) into a record of their own, which the checkpoint
#' gate compares after the training fields. The fold preparations are keyed
#' by the training fields alone, since no fold reads a test row.
#'
#' @param test_data The test rows (the assessment half of the split).
#' @param role_map The object's role map.
#' @return List with `test_n_rows` (integer) and `test_fields` (named list of
#'   character: `ids`, `outcome_values`, `predictors`; `NULL` when no
#'   identifier column is available).
#' @keywords internal
#' @noRd
test_rows_fingerprint <- function(test_data, role_map = NULL) {

  has_roles <- !is.null(role_map) && "role" %in% names(role_map)
  id_col    <- if (has_roles) id_column(role_map) else "sample_id"

  list(
    test_n_rows = as.integer(nrow(test_data)),
    test_fields = if (id_col %in% names(test_data)) row_value_hashes(test_data, role_map)
  )

}

#' Hash columns of a table, in a given row order
#'
#' One column at a time, so only one reordered column is in memory, and the
#' column names are part of the hash.
#'
#' @param data Data frame.
#' @param cols Columns to hash; any not in `data` are skipped.
#' @param ord Row order.
#' @return Character scalar.
#' @keywords internal
#' @noRd
hash_columns <- function(data, cols, ord) {

  cols <- intersect(cols, names(data))

  per_column <- vapply(cols, function(cl) {
    hash_object(data[[cl]][ord], algo = "xxhash64")
  }, character(1))

  hash_object(per_column, algo = "xxhash64")

}

#' The fingerprint a scoring record holds
#'
#' @param data A scoring record's `data` ([eval_data_fingerprint()]'s,
#'   [trimmed_rows_fingerprint()]'s and [test_rows_fingerprint()]'s), or
#'   anything else a file from another version may hold there.
#' @return List with `data_hash`, `NA` when the record holds none, and
#'   `data_fields`, `trimmed_fields` and `test_fields`, each `NULL` when it
#'   holds none.
#' @keywords internal
#' @noRd
recorded_fingerprint <- function(data) {

  h <- if (is.list(data)) data[["data_hash"]]
  f <- if (is.list(data)) data[["data_fields"]]
  r <- if (is.list(data)) data[["trimmed_fields"]]
  t <- if (is.list(data)) data[["test_fields"]]

  list(
    data_hash      = if (is.null(h) || length(h) != 1 || is.na(h)) NA_character_ else as.character(h),
    data_fields    = if (is.list(f)) f else NULL,
    trimmed_fields = if (is.list(r)) r else NULL,
    test_fields    = if (is.list(t)) t else NULL
  )

}

#' Abort on a checkpoint written against different data
#'
#' @param stored,current Fingerprints from [recorded_fingerprint()] and
#'   [eval_data_fingerprint()].
#' @param output_dir The checkpoint directory being resumed.
#' @param source Which file carried the mismatching fingerprint.
#' @param differ Names of the fields that differ, the test rows' prefixed
#'   `test_` ([checkpoint_verdict()]).
#' @param settings_diff Settings the same row records with another value,
#'   from [describe_settings_diff()]. A changed `seed` moves the split, so it
#'   surfaces here as a data mismatch; naming it says why.
#' @param stored_seed The seed the checkpoint was tuned with when it differs
#'   from this run's, else `NULL`: a run whose seed was drawn from the session
#'   resumes only with it given.
#' @param call The frame to report the error from (`evaluate()`'s).
#' @return Never returns; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
abort_checkpoint_data_mismatch <- function(stored, current, output_dir, source,
                                           differ = character(0),
                                           settings_diff = character(0),
                                           stored_seed = NULL,
                                           call = rlang::caller_env()) {

  what <- describe_data_diff(stored$data_fields, current$data_fields, differ)

  ## Descriptions are substituted, not inlined, so a brace in an outcome name
  ## is never read as cli markup. The gate refuses only on a field the row and
  ## the run both record with different values, so a refused row always names
  ## at least one.
  found <- stats::setNames(
    sprintf("{.file {source}} %s", sprintf("{what[%d]}", seq_along(what))),
    rep("x", length(what))
  )

  test_part    <- startsWith(differ, "test_")
  trimmed_part <- startsWith(differ, "trimmed_")

  abort_horizons(c(
    "Checkpoints in {.path {output_dir}} were written on different data.",
    found,
    if (length(settings_diff) > 0) c("i" = "That checkpoint was also tuned with {settings_diff}, which may be why."),
    if (!is.null(stored_seed)) c("i" = "Pass {.code seed = {stored_seed}} to resume it."),
    if (any(!test_part & !trimmed_part)) c("i" = "Resuming would reuse cross-validated results, and warm-start {.fn fit}, from hyperparameters tuned on the wrong rows."),
    if (any(trimmed_part)) c("i" = "The rows a response trim set aside set the response bound, so resuming would report test-set and training-set metrics scored under another bound."),
    if (any(test_part)) c("i" = "Resuming would report test-set metrics computed on other test rows."),
    if ("outcome" %in% differ) c("i" = "Keep one {.arg output_dir} per outcome."),
    "i" = "Use a different {.arg output_dir}, or delete the checkpoints in {.path {output_dir}}."
  ), kind = "input", call = call)

}

#' Describe differing data fields for a message
#'
#' @param stored,current `data_fields` records.
#' @param differ Names of the fields that differ, the trimmed rows' prefixed
#'   `trimmed_` and the test rows' `test_`.
#' @return Character vector, one clause per field, each completing a sentence
#'   that starts with the checkpoint's file name.
#' @keywords internal
#' @noRd
describe_data_diff <- function(stored, current, differ) {

  ## Training fields, then the trimmed rows', then the test rows', the order
  ## the gate compares them
  clauses <- c(
    ids                    = "was scored on a different set of training samples.",
    roles                  = "was scored with different id, outcome or predictor columns (role_map).",
    outcome_values         = "was scored on different outcome values for the same training samples.",
    predictors             = "was scored on different predictor values for the same training samples (re-standardized or re-processed spectra, for example).",
    trimmed_ids            = "was scored with a different set of training samples trimmed as response outliers.",
    trimmed_outcome_values = "was scored with different outcome values for the training samples trimmed as response outliers.",
    test_ids               = "was scored on a different set of test samples.",
    test_outcome_values    = "was scored on different outcome values for the same test samples.",
    test_predictors        = "was scored on different predictor values for the same test samples (re-standardized or re-processed spectra, for example)."
  )

  out <- character(0)

  if ("outcome" %in% differ) {

    out <- paste0("was computed for outcome ", stored$outcome,
                  "; this run models ", current$outcome, ".")

  }

  c(out, unname(clauses[intersect(names(clauses), differ)]))

}

## ---------------------------------------------------------------------------
## abort_all_configs_failed — every configuration failed, with the reasons attached
## ---------------------------------------------------------------------------

#' Abort because every configuration failed
#'
#' @description
#' Raised by `evaluate()` when nothing usable came out: every configuration
#' failed (#41). A configuration that was evaluated but has no value of the
#' ranking metric is usable, so `evaluate()` returns instead. `evaluate()`
#' aborts before it assigns `x$evaluation`, so the results tables travel on
#' the condition as `results`, and the message lists the distinct error
#' messages from their `notes` (the first three, each with the configs that
#' raised it, and a count of the rest). A caller looping over subsets can
#' catch the class and keep the per-config errors; see `evaluate()`'s "When
#' every configuration fails" section.
#'
#' Configurations resumed from checkpoints are not re-run by calling
#' `evaluate()` again, so the message names them and the files to delete.
#' They are identified by `evaluate()` from the ids its loader returned,
#' without reading the checkpoint files again. Each lives in
#' `checkpoints/<config_id>.rds`.
#'
#' @param results The results tables ([bind_slices()]).
#' @param checkpoint_ids Character. Config ids among `results` that were
#'   loaded from checkpoints rather than run. Default none.
#' @param output_dir The checkpoint directory, or `NULL`.
#' @param call The call the condition is attributed to. Default: the caller,
#'   `evaluate()`.
#' @return Never returns; aborts with class
#'   `horizons_error_all_configs_failed` (kind `run`).
#' @keywords internal
#' @noRd
abort_all_configs_failed <- function(results,
                                     checkpoint_ids = character(0),
                                     output_dir     = NULL,
                                     call           = rlang::caller_env()) {

  n_total <- nrow(results$results)

  ## Resumed configurations are not re-run by calling evaluate() again, so a
  ## failure loaded from a checkpoint persists until its files are deleted.
  ## Built as plain text (the directory is the caller's), escaped for cli.
  checkpoint_note <- NULL

  if (length(checkpoint_ids) > 0 && !is.null(output_dir)) {

    n_ckpt    <- length(checkpoint_ids)
    ids_shown <- paste(utils::head(checkpoint_ids, 3), collapse = ", ")

    if (n_ckpt > 3) ids_shown <- paste0(ids_shown, " and ", n_ckpt - 3, " more")

    files <- if (n_ckpt == 1) {
      paste0("checkpoints/", checkpoint_ids, ".rds")
    } else {
      "their files, checkpoints/<config_id>.rds"
    }

    checkpoint_note <- c("i" = cli_escape(paste0(
      n_ckpt, if (n_ckpt == 1) " configuration was" else " configurations were",
      " loaded from checkpoints in ", output_dir, " rather than run (",
      ids_shown, "). To re-run ", if (n_ckpt == 1) "it" else "them",
      ", delete ", files, "."
    )))

  }

  abort_horizons(c(
    "All configurations failed, so none can be ranked.",
    "i" = "{n_total} configuration{?s} failed.",
    distinct_config_errors(config_errors(results)),
    checkpoint_note,
    "i" = "The per-config results, error messages included, are on this condition as {.field results}. Recover them without re-running with {.code rlang::last_error()$results}, or catch the class: {.code tryCatch(evaluate(x), horizons_error_all_configs_failed = function(e) e$results)}."
  ), kind = "run", class = "horizons_error_all_configs_failed", results = results,
  call = call)

}

## ---------------------------------------------------------------------------
## ranking_candidates \u2014 the one candidate rule evaluate() and fit() share
## ---------------------------------------------------------------------------

#' The configurations eligible for ranking
#'
#' @description
#' Returns the configurations `evaluate()` picks `best_config` from and
#' `fit()` picks its members from: those that succeeded, or, when none did,
#' those whose Bayesian search was skipped. [rank_configs_by_cv()] then
#' orders those with a cross-validated value of the ranking metric, and the
#' rest are the ones the verb says it left out. `fit()` used to keep
#' successes only, so it refused an evaluation whose `best_config` was a
#' configuration whose search was skipped (#38).
#'
#' @param frame The configurations as the ranking reads them
#'   ([ranking_frame()]): `config_id`, `status` and `value`.
#' @return List with `rows` (the candidates' rows of `frame`, unranked, with
#'   or without a value; zero rows when nothing succeeded or had its search
#'   skipped), `fallback` (`TRUE` when the rows are configurations whose
#'   search was skipped, because none succeeded) and `what` (`"succeeded"`
#'   or `"search_skipped"`, for the messages).
#' @keywords internal
#' @noRd
ranking_candidates <- function(frame) {

  successes <- frame[frame$status %in% "success", , drop = FALSE]

  if (nrow(successes) > 0) return(list(rows = successes, fallback = FALSE, what = "succeeded"))

  skipped <- frame[frame$status %in% "search_skipped", , drop = FALSE]

  list(rows = skipped, fallback = nrow(skipped) > 0, what = "search_skipped")

}

#' The metrics an evaluation can be ranked by
#'
#' @description
#' The ranking metrics for which [ranking_candidates()] holds a
#' configuration with a cross-validated value: what `evaluate()` and `fit()`
#' suggest when the one asked for ranks nothing, so neither suggests a
#' metric that would be refused the same way, nor one the outcome range
#' refuses ([rank_metrics_under()]).
#'
#' @param tables The results tables.
#' @param outcome_range `numeric(2)`. The outcome's range, from
#'   [outcome_range_setting()].
#' @return Character, a subset of `names(METRICS)`.
#' @keywords internal
#' @noRd
rankable_metrics <- function(tables, outcome_range) {

  metrics <- rank_metrics_under(outcome_range)

  metrics[vapply(metrics, function(m) {
    any(!is.na(ranking_candidates(ranking_frame(tables, m))$rows$value))
  }, logical(1))]

}

#' Why nothing could be ranked, for the warning and the error that say so
#'
#' @param tables The results tables.
#' @param metric Bare metric name, which ranks nothing.
#' @param how Character(1). How to rank by another metric, as rendered text,
#'   e.g. ``"`fit(x, metric = )`"``.
#' @param outcome_range `numeric(2)`. The outcome's range, which can refuse
#'   a metric ([rankable_metrics()]).
#' @return Character, rendered: the reason, then, as `"i"` bullets, where
#'   configurations whose search was skipped hold the metric and what to
#'   rank by instead.
#' @keywords internal
#' @noRd
unranked_reason <- function(tables, metric, how, outcome_range) {

  frame      <- ranking_frame(tables, metric)
  candidates <- ranking_candidates(frame)
  label      <- metric_label(metric)
  n          <- nrow(candidates$rows)
  held       <- rankable_metrics(tables, outcome_range)

  ## Configurations whose search was skipped are ranked only when nothing
  ## succeeded, so a value they hold is not one this ranking could use
  skipped_with <- if (identical(candidates$what, "succeeded")) {
    sum(frame$status %in% "search_skipped" & !is.na(frame$value))
  } else 0L

  c(
    if (n == 0) {
      cli::format_inline("None succeeded, and no configuration's Bayesian search was skipped.")
    } else if (identical(candidates$what, "succeeded")) {
      cli::format_inline("{n} succeeded, but none has a cross-validated {label}.")
    } else {
      cli::format_inline("None succeeded, and none of the {n} configuration{?s} whose Bayesian search was skipped has a cross-validated {label}.")
    },
    if (skipped_with > 0) {
      c("i" = cli::format_inline("{skipped_with} configuration{?s} whose Bayesian search was skipped {?has/have} one, but those are ranked only when none succeeded."))
    },
    "i" = if (length(held) > 0) {
      cli::format_inline("Rank by a metric the results hold: {how} with one of {.val {held}}.")
    } else {
      "No cross-validated metric was recorded; re-run `evaluate()`."
    }
  )

}

## ---------------------------------------------------------------------------
## rank_configs_by_cv \u2014 the one ranking rule evaluate() and fit() share
## ---------------------------------------------------------------------------

#' Rank configurations on the cross-validated metric
#'
#' @description
#' Orders configurations best-first by their cross-validated value of the
#' metric, the mean at each config's selected hyperparameters. This is the
#' single ranking rule for `evaluate()`'s `best_config` and `fit()`'s member
#' selection, so the two can never disagree, and neither touches a test-set
#' value (#50). A tie goes to the first `config_id` in radix order, whatever
#' the session's locale.
#'
#' A configuration without a value cannot be ranked and is left out,
#' silently: the verbs that rank say so once, with the ids, and the monitor
#' only displays the ranking. When none has a value the result has no rows.
#'
#' @param frame The configurations as the ranking reads them
#'   (`ranking_frame()`), or its rows `ranking_candidates()` kept:
#'   `config_id`, `status` and `value`, the cross-validated value of
#'   `metric`.
#' @param metric Bare metric name, e.g. `"rpd"`. Direction comes from
#'   `METRICS`.
#' @return `frame` with unrankable rows removed, ordered best-first.
#' @keywords internal
rank_configs_by_cv <- function(frame, metric) {

  frame <- frame[!is.na(frame$value), , drop = FALSE]
  vals  <- frame$value

  ## Explicit tie-break on config_id so a fresh run, a resumed run (whose
  ## order follows the checkpoint directory) and monitor_evaluate() all name
  ## the same winner when two configs tie. In radix order, as the package
  ## sorts ids everywhere, since the default is the locale's collation and a
  ## monitor may run in another locale.
  key <- if (METRICS[[metric]] == "maximize") -vals else vals

  frame[order(key, frame$config_id, method = "radix"), , drop = FALSE]

}

#' The configurations of one slot's tables, in rank order
#'
#' @description
#' The configurations [ranking_candidates()] keeps, ordered by
#' [rank_configs_by_cv()], those without a cross-validated value of `metric`
#' left out: the order [show_best()][evaluation_accessors] lists them in. On
#' a fitted object's tables it is the members' own ranking, whose first is
#' `models$best_config` and whose positions are the ranks
#' `predict(config = )` takes.
#'
#' @param tables The results tables: `x$evaluation` or `x$models`.
#' @param metric Bare metric name.
#' @return Character, best first; empty when no candidate has a value.
#' @keywords internal
#' @noRd
ranked_ids <- function(tables, metric) {

  rank_configs_by_cv(ranking_candidates(ranking_frame(tables, metric))$rows, metric)$config_id

}

#' The member predict() uses by default
#'
#' @description
#' The one rule for `models$best_config`, which [fit()] writes and the fit
#' validator holds: the first fitted member by the members' own
#' cross-validated value of `metric` ([ranked_ids()], the first row of
#' [show_best()][evaluation_accessors]), or, when no member has a value,
#' the first of `members`, the order `fit()` holds them in (the
#' evaluation's ranking).
#'
#' @param tables The members' results tables: `x$models`.
#' @param metric Bare metric name: `models$metric`.
#' @param members Character. The fitted members, in the order `fit()` holds
#'   them.
#' @return Character(1); `NA` when `members` is empty.
#' @keywords internal
#' @noRd
default_member <- function(tables, metric, members) {

  ranked <- intersect(ranked_ids(tables, metric), members)

  if (length(ranked) > 0) ranked[1] else members[1]

}

#' Record the configurations a ranking left out
#'
#' @description
#' The one record of [rank_configs_by_cv()]'s left-out configurations, which
#' `evaluate()` and `fit()` both write, for the candidates and for the
#' members: a `skipped` warning naming them, raised at the verb's end.
#'
#' @param collector The verb's collector, from `log_open()`.
#' @param candidates The rows that were ranked.
#' @param ranked What [rank_configs_by_cv()] returned for them.
#' @param metric Bare metric name.
#' @param noun Character(1). What a row is: `"configuration"` or
#'   `"member"`.
#' @return The ids left out, invisibly.
#' @keywords internal
#' @noRd
log_unranked <- function(collector, candidates, ranked, metric, noun = "configuration") {

  label    <- metric_label(metric)
  unranked <- setdiff(candidates$config_id, ranked$config_id)
  n        <- length(unranked)
  rows     <- if (n == 1) noun else paste0(noun, "s")

  if (n > 0) {

    log_warning(collector, "skipped", c(
      "{n} {rows} left out of the ranking, with no cross-validated {label}.",
      "i" = "Left out: {.val {unranked}}."
    ), ids = unranked)

  }

  invisible(unranked)

}

## ---------------------------------------------------------------------------
## modelling_rows — the one row rule every modeling verb shares
## ---------------------------------------------------------------------------

#' Keep the analysis rows a model can be fitted on
#'
#' @description
#' Leaves out the rows whose outcome is `NA` and the rows a step flagged
#' (`.flag` not `NA`), keeping both in the object. This is the single rule for
#' which rows the modeling verbs model (#67): `evaluate()` draws its split
#' from the rows it returns, and `fit()` reuses that split and applies the
#' same rule to check that the split's ids and outcomes still match the
#' object's. A flagged row is a sample a step kept but could not use, so it is
#' left out wherever a model is fitted, as a row without an outcome is.
#'
#' Rows are dropped per outcome, here, rather than when responses are joined.
#' An object can carry several responses (`select_training()` puts every pool
#' response on one object), and a row missing one of them may carry another.
#'
#' @param analysis Data frame. The object's analysis table.
#' @param outcome_col Character. Name of the outcome column, which the door
#'   validator has checked is in `analysis`.
#' @param call The frame a refusal reports: the verb's.
#' @return List with `data` (the rows kept, in their original order),
#'   `n_dropped` (integer, the rows without an outcome) and `n_flagged`
#'   (integer, the flagged rows with an outcome). Aborts with class
#'   `horizons_error_input` when no row is left.
#' @keywords internal
#' @noRd
modelling_rows <- function(analysis, outcome_col, call = rlang::caller_env()) {

  ## The verbs' doors refuse zero rows already; here too, so the checks below
  ## never read all() of an empty vector, which is TRUE
  if (nrow(analysis) == 0) abort_no_rows(call = call)

  na_mask <- is.na(analysis[[outcome_col]])
  drop    <- !modelling_mask(analysis, outcome_col)

  if (all(na_mask)) {

    abort_horizons(c(
      "All outcome values are NA, so there are no rows to model.",
      "i" = "Outcome column: {.field {outcome_col}}.",
      "i" = "Add measured values of it, or {.fn configure} another outcome."
    ), kind = "input", call = call)

  }

  if (all(drop)) {

    abort_horizons(c(
      "Every row with an outcome is flagged, so there are no rows to model.",
      "i" = "{.field .flag} names the step that could not use each one."
    ), kind = "input", call = call)

  }

  ## Return the table untouched when nothing is dropped, so an object without
  ## NA outcomes or flags splits exactly as it did before this helper existed.
  list(
    data      = if (any(drop)) analysis[!drop, , drop = FALSE] else analysis,
    n_dropped = sum(na_mask),
    n_flagged = sum(drop & !na_mask)
  )

}

#' Which analysis rows a model can be fitted on
#'
#' @description
#' The row rule [modelling_rows()] applies, as a mask: a row is modeled when
#' its outcome is observed and no step flagged it ([flagged_rows()]). A check
#' that reads the modeled rows without taking them, as `validate()`'s
#' sample-size checks and the outcome's range and variance checks
#' ([check_outcome_range()], [check_outcome_variance()]) do, reads them here,
#' so it judges the rows the modeling verbs model.
#'
#' @param analysis Data frame. The object's analysis table.
#' @param outcome_col Character. Name of the outcome column, which the door
#'   validator has checked is in `analysis`.
#' @return Logical, one per row: `TRUE` for a row a model can be fitted on.
#' @keywords internal
#' @noRd
modelling_mask <- function(analysis, outcome_col) {

  !is.na(analysis[[outcome_col]]) & !flagged_rows(analysis)

}

#' The rows a step flagged
#'
#' @description
#' The one rule every verb that computes over predictors reads the flag by: a
#' row whose `.flag` is not `NA` was kept by a step that could not use it.
#' Without a `.flag` column every row is clean. [modelling_rows()] leaves
#' flagged rows out of every model; `predict()` returns them as `NA`.
#'
#' @param data A data frame: an analysis table, or `predict()`'s `new_data`.
#' @return Logical, one per row.
#' @keywords internal
#' @noRd
flagged_rows <- function(data) {

  if (".flag" %in% names(data)) !is.na(data$.flag) else rep(FALSE, nrow(data))

}

## ---------------------------------------------------------------------------
## The small-sample rule evaluate() and fit() share
## ---------------------------------------------------------------------------
## Small n is weak, not wrong, so it runs. The one sample size refused is a
## training part without more rows than folds, which rsample cannot split
## into folds that each have rows to fit on and to assess; a small
## assessment fold warns. The trigger is the realized
## folds, not the total n. validate() reports the same rule ahead of the
## verbs, on the training part their split leaves (training_part_rows()).

#' Whether a training part has more rows than cross-validation folds
#'
#' @description
#' The fold rule: the one sample size `evaluate()` and `fit()` refuse is a
#' training part without more rows than folds ([check_fold_rows()]), and
#' `validate()`'s check P001b reports it.
#'
#' @param n_train Integer. Rows of the training part.
#' @param cv_folds Integer. `config$tuning$cv_folds`.
#' @return `TRUE` when the training part can be folded.
#' @keywords internal
#' @noRd
is_foldable <- function(n_train, cv_folds) {

  n_train > cv_folds

}

#' The rows evaluate()'s split puts in the training part
#'
#' @description
#' Draws the split `evaluate()` and `fit()` draw ([draw_eval_split()]) on the
#' modeled rows ([modelling_mask()]) and counts its training part, so
#' `validate()` checks the fold rule and the fold size on the count the verbs
#' check them on, rather than restating rsample's arithmetic (a share of
#' `SPLIT_PROP` of each stratum, rounded down). The count is before any
#' response trim, which can only lower it.
#'
#' The count depends on the outcome's values, not on the draw, except where
#' rsample pools the rows of a rare value of a few-valued outcome into the
#' other strata at random: there it can differ by a row with the root. So
#' the caller passes the root `evaluate()` would take by default, the
#' object's, where it has one. The draw is a unit's ([with_unit_seed()]), so
#' the caller's stream is left as found.
#'
#' @param analysis Data frame. The object's analysis table.
#' @param outcome_col Character. Name of the outcome column.
#' @param seed Integer. The root the split is drawn at.
#' @param cv_folds Integer. `config$tuning$cv_folds`.
#' @return Integer. The training part's rows: 0 when fewer than two rows can
#'   be modeled, since a split needs a row on each side, which is where the
#'   verbs refuse ([draw_eval_split()]).
#' @keywords internal
#' @noRd
training_part_rows <- function(analysis, outcome_col, seed, cv_folds) {

  modelled <- modelling_mask(analysis, outcome_col)

  if (sum(modelled) < 2) return(0L)

  ### The split reads the outcome alone, so only its column is passed
  drawn <- draw_eval_split(analysis[modelled, outcome_col, drop = FALSE], outcome_col, seed,
                           cv_folds)

  nrow(rsample::training(drawn$split))

}

#' Refuse a training part without more rows than cross-validation folds
#'
#' @description
#' The fold rule ([is_foldable()]) at every door that draws folds:
#' `evaluate()`'s and `fit()`'s on the training part, where the message says
#' where the other rows went, and `ensemble()`'s on the meta-learner's
#' out-of-fold matrix, which says what its rows are (`context`).
#'
#' @param n_train Integer. Rows of the training part, after the split and
#'   any response trim.
#' @param cv_folds Integer. `config$tuning$cv_folds`.
#' @param n_modelled,n_test,n_trimmed,n_calib Integer. The modeled rows,
#'   and those the split held out for the test set, the trim left out or
#'   `fit()` set aside for calibration, for the message. Read only when
#'   `context` is `NULL`.
#' @param what Character(1). What has the rows, a cli string.
#' @param context,remedy Character(1) or `NULL`. The message's context and
#'   remedy, cli strings; `NULL` for the training part's.
#' @param call The frame the refusal reports: the verb's.
#' @return `NULL`, invisibly; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
check_fold_rows <- function(n_train, cv_folds, n_modelled = NULL, n_test = NULL, n_trimmed = 0L,
                            n_calib = 0L, what = "The training part", context = NULL,
                            remedy = NULL, call = rlang::caller_env()) {

  if (is_foldable(n_train, cv_folds)) return(invisible(NULL))

  if (is.null(context)) {

    held <- c(paste0("the test set holds ", n_test),
              if (n_calib > 0) paste0("the calibration set ", n_calib),
              if (n_trimmed > 0) paste0("the response trim left out ", n_trimmed))
    elsewhere <- if (length(held) == 1) held else {
      paste0(paste(utils::head(held, -1), collapse = ", "), " and ", utils::tail(held, 1))
    }

    context <- "{n_modelled} row{?s} {?has/have} an observed outcome; {elsewhere}."

  }

  abort_horizons(c(
    paste(what, "has {n_train} row{?s}, but {cv_folds}-fold cross-validation needs more training rows than folds."),
    "i" = context,
    "i" = remedy %||% "Add rows, or {.fn configure} fewer {.arg cv_folds}."
  ), kind = "input", call = call)

}

#' The warning a small assessment fold calls for
#'
#' @description
#' The one rule for folds too small to score well: the smallest assessment
#' fold under `SMALL_FOLD_ROWS` rows is a `quality` warning, raised once.
#' [log_small_folds()] adds it to a verb's collector, and
#' [report_small_folds_in_unit()] raises it from inside a unit, as
#' [strata_report()]'s are.
#'
#' @param folds The `rset` the folds are.
#' @param what Character(1). The folds, as the message names them.
#' @param consequence Character(1). What rests on the folds, the clause that
#'   ends the message's first line: the cross-validated metrics `evaluate()`
#'   and `fit()` report by default; `ensemble()` passes its own.
#' @return List with `smallest` (the smallest fold's assessment rows),
#'   `message` (a cli message, or `NULL` when no fold is small) and `envir`
#'   (where it is interpolated).
#' @keywords internal
#' @noRd
small_folds_report <- function(folds, what = "cross-validation",
                               consequence = "so the cross-validated metrics rest on few rows") {

  n_rows   <- nrow(folds$splits[[1]]$data)
  n_folds  <- nrow(folds)
  smallest <- min(vapply(folds$splits, function(s) n_rows - length(s$in_id), integer(1)))

  message <- if (smallest < SMALL_FOLD_ROWS) c(
    paste0("The smallest {what} fold has {smallest} row{?s} to assess, ", consequence, "."),
    "i" = "{n_rows} training rows in {n_folds} folds; a metric undefined on a fold is NA."
  )

  list(smallest = smallest, message = message, envir = environment())

}

#' Warn once when the smallest assessment fold is small
#'
#' @param collector The verb's collector, from `log_open()`.
#' @param folds The `rset` the verb tunes on.
#' @return The smallest fold's assessment rows, invisibly.
#' @keywords internal
#' @noRd
log_small_folds <- function(collector, folds) {

  report <- small_folds_report(folds)

  if (!is.null(report$message)) log_warning(collector, "quality", report$message, .envir = report$envir)

  invisible(report$smallest)

}

#' Warn once when the smallest assessment fold is small, from inside a unit
#'
#' @description
#' As [log_small_folds()], for folds drawn inside a unit, which cannot reach
#' the verb's collector: the warning is raised with [warn_in_unit()], and the
#' verb lifts it onto its log.
#'
#' @inheritParams small_folds_report
#' @return The smallest fold's assessment rows, invisibly.
#' @keywords internal
#' @noRd
report_small_folds_in_unit <- function(folds, what, consequence) {

  report <- small_folds_report(folds, what, consequence)

  if (!is.null(report$message)) warn_in_unit("quality", report$message, .envir = report$envir)

  invisible(report$smallest)

}

#' Check a verb's ranking metric
#'
#' @param metric The verb's `metric` argument.
#' @param call The frame the refusal reports: the verb's.
#' @return `NULL`, invisibly; aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
check_rank_metric_arg <- function(metric, call = rlang::caller_env()) {

  if (rlang::is_string(metric) && metric %in% names(METRICS)) {

    return(invisible(NULL))

  }

  abort_horizons(c(
    "{.arg metric} must be one of {.val {names(METRICS)}}.",
    "x" = "Got {.val {metric}}."
  ), kind = "input", call = call)

}

## ---------------------------------------------------------------------------
## draw_eval_split — the one train/test draw evaluate() and fit() share
## ---------------------------------------------------------------------------

#' Draw evaluate()'s train/test split
#'
#' @description
#' The split `evaluate()` scores on and `fit()` reuses: the rows with an
#' observed outcome ([modelling_rows()]), then, in the unit
#' `evaluate/split` ([with_unit_seed()]),
#' a `SPLIT_PROP` split stratified on the outcome, falling back to an
#' unstratified one when the stratified draw fails. The split can also come
#' out unstratified with no failure: rsample drops the strata itself when it
#' cannot bin the outcome (under 40 rows, warning "Too little data to
#' stratify"; or silently, when a few-valued outcome pools into one stratum or
#' tied quantiles leave one bin). The object's `strata` attribute names the
#' outcome either way, so `stratified` in the return value is the record of
#' which happened (#91; see [draw_stratified()]). `fit()` calls it when it
#' starts cold from a configured object with one configuration (#45), so that
#' fit holds out exactly the rows `evaluate()` would have at the same seed.
#' The caller's stream is left as found.
#'
#' @param analysis Data frame. The object's analysis table. Rows whose
#'   outcome is `NA` are dropped here; a table the callers have already
#'   filtered for their sample-size gate passes through uncopied.
#' @param outcome_col Character. Name of the outcome column.
#' @param seed Integer. The run's seed, `evaluate()`'s (or `fit()`'s on a
#'   cold start).
#' @param cv_folds Integer. `config$tuning$cv_folds`, for the fold rule's
#'   refusal.
#' @param call The frame a refusal reports: the verb's.
#' @return List with `split` (the `rsplit`), `n_dropped` (integer, the rows
#'   whose outcome is `NA`), `stratified` (`FALSE` when the split is
#'   unstratified, because rsample dropped the strata or the stratified draw
#'   failed; see [draw_stratified()]), `strata_failed` (`TRUE` when the
#'   stratified draw failed and was retried without strata),
#'   `strata_error` (why it failed, or `NA`) and `strata_warnings` (what
#'   rsample warned of during the stratified draw). Aborts as
#'   [modelling_rows()] does, and with the fold rule's refusal
#'   ([check_fold_rows()]) when one row is modeled, since a split leaves it
#'   no training row.
#' @keywords internal
#' @noRd
draw_eval_split <- function(analysis, outcome_col, seed, cv_folds, call = rlang::caller_env()) {

  modelled <- modelling_rows(analysis, outcome_col, call = call)

  ## A split holds at least one row out for the test set, so one modeled
  ## row leaves none to train on, which rsample refuses unclassed. That is
  ## the fold rule's case, refused in its words before the draw.
  n_modelled <- nrow(modelled$data)

  if (n_modelled < 2) {

    check_fold_rows(0L, cv_folds, n_modelled = n_modelled, n_test = n_modelled, call = call)

  }

  drawn <- with_unit_seed(seed, "evaluate/split", draw_stratified(
    outcome      = modelled$data[[outcome_col]],
    stratified   = function() rsample::initial_split(modelled$data, prop = SPLIT_PROP,
                                                     strata = dplyr::all_of(outcome_col),
                                                     breaks = STRATA_BREAKS, pool = STRATA_POOL),
    unstratified = function() rsample::initial_split(modelled$data, prop = SPLIT_PROP)
  ))

  list(split           = drawn$draw,
       n_dropped       = modelled$n_dropped,
       stratified      = drawn$stratified,
       strata_failed   = drawn$strata_failed,
       strata_error    = drawn$strata_error,
       strata_warnings = drawn$strata_warnings)

}

## ---------------------------------------------------------------------------
## Response trim: validate()'s request, applied to the training partition
## ---------------------------------------------------------------------------
## validate() used to remove response outliers on fences computed over every
## row, before any split, so the test set lost exactly its hardest cases,
## chosen by their own labels (#77). It now records the request; these
## helpers read it and apply it to the training partition of the split
## evaluate() (and fit()'s cold start) draws.

#' The identifier column of a role map
#'
#' @param role_map The object's role map.
#' @return Character. The first `"id"` variable, else `"sample_id"`. The one
#'   rule for it: [eval_data_fingerprint()], `fit()` and the response trim
#'   all read it here.
#' @keywords internal
#' @noRd
id_column <- function(role_map) {

  id_col <- role_map$variable[role_map$role == "id"]

  if (length(id_col) == 0) "sample_id" else as.character(id_col[1])

}

#' Read validate()'s response-trim request
#'
#' @description
#' Returns the request `validate(remove_outliers = TRUE or "response")`
#' recorded in `x$validation$outliers$response_trim`, or `NULL` when there
#' is none (not requested, or cleared by a re-configure). The door
#' validator has refused a request for another outcome, or one without a
#' single positive threshold, rather than let it apply to this outcome's
#' labels.
#'
#' @param x A `horizons_data` that passed its door validation.
#' @return `NULL`, or a list with `outcome`, `method` and `threshold`.
#' @keywords internal
#' @noRd
response_trim_request <- function(x) {

  request <- x$validation$outliers$response_trim

  if (is.null(request)) return(NULL)

  ### The door validator has checked that the request is for this outcome and
  ### has a single positive threshold.
  list(outcome   = as.character(request$outcome),
       method    = request$method %||% "iqr",
       threshold = as.numeric(request$threshold))

}

#' Trim response outliers from a split's training partition
#'
#' @description
#' Computes Tukey fences ([tukey_fences()]) from the training partition's
#' outcome values alone and removes the training rows outside them. Test
#' rows are never removed and their labels are never read, so changing a
#' test row's outcome cannot change which training rows are trimmed.
#' `evaluate()` and `fit()`'s cold start call it on the split
#' [draw_eval_split()] returns, so the two apply one rule; given no request
#' it returns the split as drawn. It draws nothing from the RNG.
#'
#' The trimmed rows are dropped from the split's data, and the training
#' indices renumbered, rather than left in the data outside both parts:
#' `rsample::testing()` and the parallel transport ([resample_indices()])
#' take the test part as the complement of the training indices, so a row
#' left in the data would land in the test set. The split keeps its class,
#' attributes and `out_id = NA`, and its test part is the untrimmed test
#' rows in their original order.
#'
#' When no fences can be drawn (fewer than four training values, or a zero
#' IQR), nothing is trimmed, the record carries the reason, and the verb
#' warns once at its end (`horizons_warning_skipped`): the trim asked for
#' did not run.
#'
#' @param split The `rsplit` from [draw_eval_split()].
#' @param outcome_col Character. The outcome column.
#' @param trim The request from [response_trim_request()], or `NULL` for none.
#' @param id_col Character. The identifier column the trimmed rows are
#'   recorded by.
#' @param collector The verb's collector, from `log_open()`, which records
#'   the skipped trim.
#' @return List with `split` (the trimmed split; `split` itself when `trim`
#'   is `NULL`) and `record`: `NULL` when `trim` is, otherwise a list of
#'   `outcome`, `method`, `threshold`, `fences_from` (`"training"`), `lower`
#'   and `upper` (the fences, `NA` when skipped), `n_training` (the training
#'   rows the fences were computed over), `trimmed_ids` (character) and
#'   `skipped` (`NA`, `"too_few"` or `"zero_iqr"`).
#' @keywords internal
#' @noRd
trim_training_responses <- function(split, outcome_col, trim, id_col, collector) {

  if (is.null(trim)) return(list(split = split, record = NULL))

  train_pos <- split$in_id
  values    <- split$data[[outcome_col]][train_pos]
  fences    <- tukey_fences(values, trim$threshold)

  outside <- if (is.na(fences$skipped)) {
    !is.na(values) & (values < fences$lower | values > fences$upper)
  } else {
    rep(FALSE, length(values))
  }

  trimmed_pos <- train_pos[outside]

  record <- list(
    outcome     = trim$outcome,
    method      = trim$method,
    threshold   = trim$threshold,
    fences_from = "training",
    lower       = fences$lower,
    upper       = fences$upper,
    n_training  = length(train_pos),
    trimmed_ids = as.character(split$data[[id_col]][trimmed_pos]),
    skipped     = fences$skipped
  )

  if (!is.na(fences$skipped)) {

    why <- if (fences$skipped == "too_few") {
      paste0("it has fewer than four outcome values (", fences$n, ")")
    } else {
      "its outcome has a zero interquartile range"
    }

    log_warning(collector, "skipped", c(
      "Response trimming was requested, but no fences can be drawn on the training partition: {why}.",
      "i" = "No training rows were trimmed."
    ))

  }

  if (length(trimmed_pos) > 0) {

    ## Renumber the kept rows; the training indices keep their order.
    keep      <- !seq_len(nrow(split$data)) %in% trimmed_pos
    new_index <- cumsum(keep)

    split$in_id <- as.integer(new_index[train_pos[!outside]])
    split$data  <- split$data[keep, , drop = FALSE]

  }

  list(split = split, record = record)

}

#' Print the response-trim lines of a console tree
#'
#' @param trim The record from [trim_training_responses()], or `NULL`.
#' @return `NULL`, invisibly; prints tree lines, or nothing when there is no
#'   trim.
#' @keywords internal
#' @noRd
render_response_trim <- function(trim) {

  if (!is.null(trim) && is.na(trim$skipped)) {

    n_trimmed <- length(trim$trimmed_ids)

    cat(paste0(
      "\u2502  Response outliers: ", n_trimmed, " of ", trim$n_training,
      " training rows trimmed; fences [", signif(trim$lower, 4), ", ",
      signif(trim$upper, 4), "] (", format(trim$threshold),
      " x IQR) from the training partition; test rows untouched\n"
    ))

  } else if (!is.null(trim)) {

    cat(paste0("\u2502  ", cli::col_yellow(
      "Response outliers: trim requested, but no fences on the training partition; nothing trimmed"
    ), "\n"))

  }

  invisible(NULL)

}

## ---------------------------------------------------------------------------
## evaluation_recipe — the window check and the evaluation$recipe record
## ---------------------------------------------------------------------------

#' Check the recipe settings against the spectrum and record them
#'
#' @description
#' Reads the object's recipe settings ([recipe_settings()]) and aborts when
#' the Savitzky-Golay window is at least as wide as the spectrum, which
#' `configure()` cannot check because `standardize()` may still change the
#' axis after it (#62). Past that point such a window fails every config
#' inside tune with a message that never names it. It then refuses a grid
#' that runs a window method on an axis with a gap ([check_window_gaps()]).
#' Returns the record
#' `evaluate()` stores as `evaluation$recipe`, the window's width in cm-1 on
#' the axis the recipe runs on included. `fit()`'s cold start (#45) calls it
#' too, so a configured object that skips `evaluate()` is held to the same
#' checks and records the same settings.
#'
#' @param x A configured `horizons_data`.
#' @param call The call the condition is attributed to. Default: the caller,
#'   `evaluate()` or `fit()`.
#' @return List with `sg_window`, `sg_window_cm` (`NA` when the axis spacing
#'   cannot be read) and `pca_threshold`. Aborts with class
#'   `horizons_error_input` when the window does not fit the spectrum, or a
#'   window method would run across a gap in the axis.
#' @keywords internal
#' @noRd
evaluation_recipe <- function(x, call = rlang::caller_env()) {

  ## The window runs along the whole axis, masked columns included
  ## (axis_columns()), and the columns it leaves less the masked ones are
  ## what the model reads
  recipe_cfg <- recipe_settings(x)
  axis       <- axis_columns(x$data$role_map)
  n_spectral <- length(axis)
  window_cm  <- recipe_cfg$sg_window * axis_spacing_cm(x)

  if (recipe_cfg$sg_window >= n_spectral) {

    width <- if (is.na(window_cm)) "" else {
      paste0(" (", signif(window_cm, 3), " cm\u207B\u00B9)")
    }

    abort_horizons(c(
      "The Savitzky-Golay window is at least as wide as the spectrum.",
      "x" = "{.arg sg_window} is {recipe_cfg$sg_window} grid points{width}; the object has {n_spectral} spectral column{?s}.",
      "i" = "The window must be narrower than the spectrum. Re-run {.fn configure} with a smaller {.arg sg_window}, or keep more of the spectrum."
    ), kind = "input", call = call)

  }

  half_window <- (recipe_cfg$sg_window - 1) / 2
  trimmed     <- axis[seq.int(1 + half_window, n_spectral - half_window)]
  n_modelled  <- sum(!trimmed %in% masked_columns(x$data$role_map))

  if (n_modelled == 0) {

    abort_horizons(c(
      "Every spectral column the Savitzky-Golay window leaves is masked, so no configuration would have a predictor.",
      "x" = "{.arg sg_window} is {recipe_cfg$sg_window} grid points; it trims {half_window} column{?s} from each end of the {n_spectral} on the axis, and the {length(trimmed)} left are all masked.",
      "i" = "Keep more of the spectrum outside the masked bands, or re-run {.fn configure} with a smaller {.arg sg_window}."
    ), kind = "input", call = call)

  }

  ## Every configuration of the grid, since the call runs them all
  check_window_gaps(x, call = call)

  list(sg_window     = recipe_cfg$sg_window,
       sg_window_cm  = window_cm,
       pca_threshold = recipe_cfg$pca_threshold)

}

## ---------------------------------------------------------------------------
## window_gaps, check_window_gaps — no window across a gap in the axis
## ---------------------------------------------------------------------------

#' The gaps in the axis, and the window methods that would run across them
#'
#' @description
#' The Savitzky-Golay methods ([WINDOW_PREPROCESSING]) convolve adjacent
#' columns whatever their spacing, so on an axis with a gap in it the columns
#' beside the gap hold a window that treats its two sides as neighbors. The
#' axis is the whole of it ([axis_columns()]): a masked band is no gap, since
#' its columns are there for the window to read.
#' A gap is `grid_summary()`'s, the rule `select_training()` refuses one by
#' (`check_select_axis()`): a spacing over three times the median and over
#' 30 cm-1. An axis whose names do not parse as wavenumbers has no gap here;
#' the validator refuses it.
#'
#' @param x A configured `horizons_data`.
#' @param preprocessing Character. The methods the call runs. Default: every
#'   configuration's.
#' @return List with `gaps` (a two-column matrix, `low` and `high`, one row a
#'   gap in increasing order; `NULL` when the axis has none) and `methods`
#'   (the window methods among `preprocessing`, in [WINDOW_PREPROCESSING]'s
#'   order). Both non-empty is a call [check_window_gaps()] refuses.
#' @keywords internal
#' @noRd
window_gaps <- function(x, preprocessing = x$config$configs$preprocessing) {

  wn   <- axis_wavenumbers(x)
  gaps <- if (length(wn) > 1L && !anyNA(wn)) grid_summary(wn)$gaps

  list(gaps = gaps, methods = intersect(WINDOW_PREPROCESSING, preprocessing))

}

#' Refuse a window method on an axis with a gap in it
#'
#' @description
#' The door `evaluate()` and `fit()` share ([evaluation_recipe()] on the
#' grid, and `fit()` on its members when it reuses an evaluation, which may
#' predate this check). It refuses the call, before anything is drawn, when
#' a method the call runs would put a Savitzky-Golay window across a gap
#' ([window_gaps()]), since the columns beside the gap would hold features
#' that are not in the spectra. `"raw"` and `"snv"` read each column on its
#' own, so they run. The gap rule is a definition, not a sufficiency
#' threshold, so it has no override: the remedy is the method.
#'
#' @param x A configured `horizons_data`.
#' @param preprocessing Character. The methods the call runs. Default: every
#'   configuration's.
#' @param call The frame the refusal reports: the verb's.
#' @return `NULL`, invisibly. Aborts with class `horizons_error_input`.
#' @keywords internal
#' @noRd
check_window_gaps <- function(x, preprocessing = x$config$configs$preprocessing,
                              call = rlang::caller_env()) {

  found <- window_gaps(x, preprocessing)

  if (is.null(found$gaps) || length(found$methods) == 0L) return(invisible(NULL))

  gaps     <- found$gaps
  methods  <- found$methods
  n_gaps   <- nrow(gaps)
  shown    <- shown_gaps(gaps)
  n_beside <- recipe_settings(x)$sg_window - 1L

  abort_horizons(c(
    "The wavenumber axis has {n_gaps} gap{?s}, and {.val {methods}} {cli::qty(length(methods))}run{?s/} a window along it.",
    "x" = "{shown}.",
    "i" = "A Savitzky-Golay window would run across each gap as if its two sides were neighbors, so the {n_beside} columns beside it would hold features that are not in the spectra.",
    "i" = "If an earlier {.code standardize(remove_water = TRUE)} deleted these bands, re-run the pipeline from {.fn spectra}: it now keeps the bands and masks them.",
    "i" = "Otherwise configure {.val raw} or {.val snv}, or trim the spectra to one side of each gap ({.fn standardize}'s {.arg trim})."
  ), kind = "input", call = call)

}

## -------------------------------------------------------------------------
## The workers a parallel run dispatches to
## -------------------------------------------------------------------------

#' Refuse a parallel run whose daemons cannot run this session's horizons
#'
#' @description
#' On either parallel axis the daemons run horizons code: the fold
#' preparations' selection steps ([fold_prep_worker()]), the configs-axis
#' worker body, and on the resamples axis the engines of horizons' own (the
#' PLS engine among them) that tune's tasks call. They load horizons by name,
#' so they run the installed copy. Under `devtools::load_all()` that copy is not this source
#' tree, and a daemon would run stale code silently. Otherwise every daemon
#' connected is asked, one task each ([daemon_reports()]), which horizons it
#' loads and which of the packages the run needs (its configurations'
#' engines' and feature selections', [needed_packages()]) it cannot load,
#' and either is refused before anything is drawn. A package a daemon lacks would
#' otherwise reach the run only as tune's failure to bind the daemon's error
#' ("Argument 1 must be a data frame"), never naming the package. Without
#' mirai's dispatcher the tasks are not bound one to each daemon, so one may
#' take two while another takes none, and a daemon may join or leave between
#' the count and the check; either is a note on the log, naming how many were
#' checked. Each refusal is `horizons_error_dependency`: an environment that
#' cannot run the call. A pool left with no daemon, or a daemon that dies,
#' while the check runs stops the call as systemic ([daemon_reports()]),
#' carrying `results`.
#'
#' @param verb Character(1). The verb asking, `"evaluate"` or `"fit"`.
#' @param needed Named list: package name -> what needs it, as
#'   [needed_packages()] returns it for the run's configurations.
#' @param collector The verb's collector, from `log_open()`.
#' @param results The verb's results table with no rows, which a stop
#'   before the first unit carries, so it has the shape of one after it.
#' @param call The frame a refusal reports: the verb's.
#' @return The daemons' reports ([daemon_reports()]), invisibly.
#' @keywords internal
#' @noRd
check_parallel_workers <- function(verb, needed, collector, results = NULL, call = rlang::caller_env()) {

  if (running_under_load_all()) {

    abort_horizons(c(
      "Parallel {.fn {verb}} cannot run under {.fn devtools::load_all}.",
      "i" = "Daemons load the installed {.pkg horizons}, not this source tree, so they would run stale code.",
      "i" = "Install the package first ({.code R CMD INSTALL}), or call {.fn {verb}} without parallelism."
    ), kind = "dependency", call = call)

  }

  n_connected <- connected_daemons()
  reports     <- daemon_reports(names(needed), verb, results, call = call)
  n_checked   <- length(unique(vapply(reports, function(r) r$pid, integer(1))))

  ## horizons itself first: a daemon without it can load nothing of the run's
  lacking <- Filter(function(r) length(r$missing) > 0, reports)

  if (length(lacking) > 0) {
    abort_daemon_packages(lacking, n_checked, needed, verb, call = call)
  }

  parent <- as.character(utils::packageVersion("horizons"))
  worker <- setdiff(vapply(reports, function(r) r$version, character(1)), parent)

  if (length(worker) > 0) abort_worker_version(worker[1], parent, call = call)

  if (n_checked < n_connected) {

    log_note(collector, c(
      "{.fn {verb}} checked {n_checked} of the {n_connected} mirai daemons connected for its horizons and packages.",
      "i" = "A package missing on a daemon left unchecked fails the work it runs with tune's error, which does not name the package."
    ))

  }

  invisible(reports)

}

#' Whether horizons was loaded by `devtools::load_all()`
#'
#' @return Logical(1). A seam, so a test can force the refusal on an
#'   installed build.
#' @keywords internal
#' @noRd
running_under_load_all <- function() {

  exists(".__DEVTOOLS__", envir = asNamespace("horizons"), inherits = FALSE)

}

#' Ask each daemon which horizons it loads and which packages it lacks
#'
#' @description
#' One task on each daemon connected (`mirai::everywhere()`, which sends one
#' to every daemon and waits for a busy one; plain tasks this short would let
#' one daemon take several and leave others unchecked), each returning its process
#' id, the horizons version it loads and which of `packages` (horizons
#' first) it cannot load, loading the rest as `check_packages()` does in
#' the session. Its arguments are local to the task, so nothing is left in
#' a daemon's global environment. A daemon set with `maxtasks` spends one
#' task on it. Every wait goes through [await_round()], so a pool left with
#' no daemon stops the call rather than waiting for ever
#' (`horizons_error_no_daemons`). A daemon's own error is raised again as
#' the condition it was ([task_value()]); any other error value, a daemon's
#' death among them, stops the call as systemic, as it does on the configs
#' axis ([abort_task_ended()]), its message reading the out-of-memory count
#' taken before the check ([oom_kills()]). Both stops carry `results`.
#'
#' @param packages Character. The packages the run needs.
#' @param verb Character(1). The verb asking.
#' @param results The verb's results table with no rows, for a stop.
#' @param call The frame a refusal reports.
#' @return List, one report per task: `pid` (integer), `version`
#'   (character, `NA` when horizons cannot be loaded) and `missing`
#'   (character). A seam, so a test can report other daemons.
#' @keywords internal
#' @noRd
daemon_reports <- function(packages, verb = "evaluate", results = NULL, call = rlang::caller_env()) {

  packages <- unique(c("horizons", packages))

  ## The out-of-memory count before the check, for a death's message
  kills_before <- oom_kills()

  ## A mirai_map, whose `[` collects; its elements are plain mirai
  tasks <- unclass(mirai::everywhere({
    loads <- vapply(packages, requireNamespace, logical(1), quietly = TRUE)
    list(pid     = Sys.getpid(),
         version = if (loads[["horizons"]]) as.character(utils::packageVersion("horizons")) else NA_character_,
         missing = packages[!loads])
  }, .args = list(packages = packages), .compute = NULL))

  no_daemons <- function() abort_no_daemons(results, verb = verb, call = call)

  repeat {
    pending <- Filter(mirai::unresolved, tasks)
    if (length(pending) == 0) break
    await_round(pending, no_daemons)
  }

  lapply(tasks, function(task) task_value(task$data, function(value) {
    abort_task_ended(value, NULL, results, verb = verb, kills = oom_kills() - kills_before, call = call)
  }))

}

#' Refuse a parallel run whose daemons lack packages this session has
#'
#' @param lacking The reports, from [daemon_reports()], of the daemons that
#'   cannot load a package the run needs.
#' @param n_checked Integer(1). The daemons checked.
#' @param needed Named list: package name -> what needs it.
#' @param verb Character(1). The verb that refuses.
#' @param call The frame the refusal reports.
#' @return Does not return; aborts with class
#'   `horizons_error_missing_package` (kind `dependency`).
#' @keywords internal
#' @noRd
abort_daemon_packages <- function(lacking, n_checked, needed, verb, call = rlang::caller_env()) {

  n_lacking <- length(unique(vapply(lacking, function(r) r$pid, integer(1))))
  missing   <- unique(unlist(lapply(lacking, function(r) r$missing)))
  n_missing <- length(missing)

  ## The names and reasons are the package's own strings, as in
  ## check_packages(); the {.pkg} spans are rendered by the abort
  bullets <- vapply(missing, function(pkg) {
    reasons <- needed[[pkg]]
    paste0("{.pkg ", pkg, "}", if (length(reasons)) paste0(", needed for ", paste(reasons, collapse = ", ")))
  }, character(1))
  names(bullets) <- rep("x", length(bullets))

  abort_horizons(c(
    "{n_lacking} of the {n_checked} mirai daemon{?s} checked cannot load {n_missing} package{?s} {.fn {verb}} needs.",
    bullets,
    "i" = "A daemon loads packages from the libraries its environment named when {.fn mirai::daemons} started it. Install {cli::qty(n_missing)}{?it/them} there, or set daemons that have {?it/them}."
  ), kind = "dependency", class = "horizons_error_missing_package", call = call)

}

#' Abort because a worker loads another version of horizons
#'
#' @param worker,parent Character(1). The worker's version and this
#'   session's.
#' @param call The frame the refusal reports.
#' @return Does not return; aborts with class `horizons_error_dependency`.
#' @keywords internal
#' @noRd
abort_worker_version <- function(worker, parent, call = rlang::caller_env()) {

  abort_horizons(c(
    "A mirai daemon loads horizons {worker}, but this session runs {parent}.",
    "i" = "Reinstall the package so the daemons run matching code."
  ), kind = "dependency", call = call)

}

## -------------------------------------------------------------------------
## Parallel worker
## -------------------------------------------------------------------------

#' Stop a worker whose payload lacks a key or holds one it should not
#'
#' @description
#' Called by the three workers once the daemon's horizons is known to be
#' this session's version ([evaluate_config_worker()], [fold_prep_worker()],
#' [fit_member_worker()]), so the helper is there: another version's payload
#' keys may differ, and that
#' is a version skew, said by the version check before this.
#'
#' @param shared The payload, read or carried.
#' @param keys Character. The keys it must hold, no more and no fewer.
#' @param call The frame the error reports: the worker's.
#' @return `NULL`, invisibly; aborts with class `horizons_error_internal`
#'   when the keys differ.
#' @keywords internal
#' @noRd
check_worker_payload <- function(shared, keys, call = rlang::caller_env()) {

  if (setequal(names(shared), keys)) return(invisible(NULL))

  missing    <- setdiff(keys, names(shared))
  unexpected <- setdiff(names(shared), keys)

  abort_horizons(c(
    "Malformed worker payload.",
    "x" = "Missing: {if (length(missing)) paste(missing, collapse = ', ') else '-'}; unexpected: {if (length(unexpected)) paste(unexpected, collapse = ', ') else '-'}."
  ), kind = "internal", call = call)

}

#' Set a daemon up to run a unit: its threads, and the packages it needs
#'
#' @description
#' Every process that fits runs one thread. The daemon's threads are pinned
#' by the one pin the session's are ([pin_threads()]): BLAS and
#' OpenMP at run time through RhpcBLASctl, since OpenBLAS reads its thread
#' count when it loads and setting OPENBLAS_NUM_THREADS on a daemon, after
#' the library is loaded, changed nothing when measured (2026-09-15);
#' data.table's threads; and the thread options the model table declares
#' for its engines (ranger's, which Boruta's forests read too). The function
#' that puts all of them back is returned, for the worker to call as its
#' task ends, since the daemon is the user's. Without RhpcBLASctl the daemon
#' keeps the BLAS and OpenMP threads it started with. A daemon starts with
#' the session's environment variables from when daemons() was called, not
#' its in-process settings.
#'
#' Then the packages the unit needs are loaded, as the verb's door check
#' loaded them in the session. A daemon is a fresh process, and some of them
#' work only once loaded: bonsai registers lightgbm's engine with parsnip
#' when it loads, so without this every lightgbm configuration failed at
#' workflow creation on a daemon.
#'
#' Called by the three workers once the daemon's horizons is known to be
#' this session's version ([evaluate_config_worker()], [fold_prep_worker()],
#' [fit_member_worker()]), and on a split configuration's or member's inner
#' daemons ([start_inner_daemons()]).
#'
#' @param models,selections The unit's models and feature selections
#'   ([needed_packages()]).
#' @return A function of no arguments that puts BLAS's, OpenMP's and
#'   data.table's threads and the engines' thread options back as they were
#'   ([pin_threads()]), invisibly.
#' @keywords internal
#' @noRd
prepare_worker <- function(models, selections) {

  unpin <- pin_threads()

  for (pkg in names(needed_packages(models, selections))) requireNamespace(pkg, quietly = TRUE)

  invisible(unpin)

}

#' Evaluate One Configuration Inside a Parallel Worker
#'
#' @description
#' The body `evaluate()`'s configs axis sends each daemon
#' ([dispatch_configs()]), kept at top level on purpose.
#'
#' R serializes a closure together with its enclosing environment. A function
#' defined inside `evaluate()` therefore carries every local in that frame to
#' every worker — including the split and the resample object — regardless of
#' what is passed explicitly. Measured on the KSSL clay training set at 2 cm-1
#' (17,788 x 1,701), that was a 2.26 GiB payload per task against 232 MB of
#' genuinely needed inputs.
#'
#' Because this function lives in the package namespace, its environment is
#' serialized as a reference to the namespace, which the daemon resolves by
#' name, so a task carries the function's own code, the configuration's index
#' and the payload's path, and none of the data.
#'
#' Resolving by name has one cost, and it is the reason `evaluate()` refuses to
#' dispatch under `pkgload`: the worker loads the **installed** horizons, not the
#' source tree. A compatible-but-stale install would run old helper code behind a
#' new worker body, silently, and the worker computes every metric.
#'
#' The payload, `shared`, is the file at `payload_path`, which `evaluate()`
#' writes once for every task. The worker reads it first, with base R alone:
#' the helpers this body calls are the daemon's, and a daemon on another
#' version, which the version check exists to catch, may lack one. A file it
#' cannot read is said on what it returns, not raised, so the window stops
#' the run in the session, where the rows finished so far are
#' ([abort_run_file_unread()]). Then the version is checked, then the
#' payload's keys. Its configuration's fold preparations, which the run
#' built before any configuration and keeps in `fold_cache_dir`, are read
#' once its folds are rebuilt, by the reader the session uses
#' ([read_config_fold_entries()]), each held to its key; one it cannot read
#' is said on what it returns in the same way.
#'
#' @param config_i Integer row index into `shared$configs`. Named to avoid
#'   colliding with `shared$resample_idx`.
#' @param payload_path Character(1). The absolute path of the file holding
#'   `shared`, the list of worker inputs assembled by `evaluate()`, whose keys are
#'   fixed by `SHARED_ARG_NAMES` in `R/constants.R` and asserted on entry:
#'   `data`, `resample_idx` (from `resample_indices()`), `configs`, `role_map`,
#'   `grid_size`, `bayesian_iter`, `tune_ranges` (the ranges searched),
#'   `max_weights` (the weight budget),
#'   `no_improve` (the Bayesian searches' stopping rule),
#'   `prune`, `prune_threshold`, `seed`,
#'   `sg_window`, `pca_threshold` (the object's recipe settings),
#'   `outcome_range` (the range scored predictions are clamped to), `data_fp`
#'   (the parent's [eval_data_fingerprint()], which keys the fold
#'   preparations), `fold_cache_dir` (the run files' directory, absolute,
#'   where the fold
#'   preparations are), `keep_traces`, `isolate` and `pkg_version`. There is
#'   no `allow_par`: whether tune runs the folds on daemons is `inner`'s.
#'   There is no `debug` either, since a debug run never dispatches, no
#'   checkpoint directory, since the session writes each configuration's
#'   checkpoint as it collects the slice ([finish_config()]), and no
#'   settings, since the session writes the run's scoring record into each.
#' @param inner Integer(1). The daemons the configuration's folds run on
#'   (the run's width). With 1, tune runs them sequentially in this task.
#'   With more, the task starts that many inner daemons on its own daemon
#'   once its folds are rebuilt, tune runs the folds on them, and they are
#'   reset as the configuration returns, however it ends
#'   ([run_on_inner_daemons()], the bracket both verbs' workers share). A
#'   pool that does not come up runs the folds here, and the row says so.
#'
#' @return The configuration's slice from [evaluate_single_config()], its
#'   unit's records still on it for the parent to lift, any warning raised in
#'   the worker's own steps before the unit in its `notes` with the unit's,
#'   and its inner daemons as the attribute
#'   `"inner_daemons"` ([run_on_inner_daemons()]'s record: `daemons`,
#'   `started`, `completed`, `died` and `oom_kills`). A configuration whose
#'   inner daemons stopped ran again here without them, and its slice is
#'   that run's. When the file at
#'   `payload_path`, or one of its fold preparations, cannot be read,
#'   instead, a list of class `horizons_run_file_unread` holding the `path`,
#'   the `reason` (what base R said, any warning before the error, or that
#'   the file holds another preparation) and what the `file` holds.
#' @keywords internal
#' @noRd

evaluate_config_worker <- function(config_i, payload_path, inner = 1L) {

  ## -------------------------------------------------------------------------
  ## The payload, read from the file evaluate() wrote
  ## -------------------------------------------------------------------------
  ## With base R alone, before anything of horizons': this body travels from
  ## the session, but every helper it calls is the daemon's, and a daemon on
  ## another version, which the check below exists to catch, may lack one. A
  ## file that cannot be read is said on what is returned, not raised, so the
  ## window stops the run in the session, where the rows so far are. What
  ## base R said is kept as write_output_file() keeps it: any warning before
  ## the error, then the error.
  said   <- character(0)
  unread <- NULL

  shared <- tryCatch(
    withCallingHandlers(
      readRDS(payload_path),
      warning = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      unread <<- paste(unique(c(said, conditionMessage(e))), collapse = "; ")
      NULL
    }
  )

  if (!is.null(unread)) {
    return(structure(list(path = payload_path, reason = unread, file = "the configurations' data"),
                     class = "horizons_run_file_unread"))
  }

  ## -------------------------------------------------------------------------
  ## The worker's horizons, then the cross-process contract
  ## -------------------------------------------------------------------------
  ## A partial guard on the installed-vs-source hazard, behind the one at
  ## evaluate()'s door (check_parallel_workers()): it catches a worker
  ## loading a different horizons VERSION than the parent. It cannot catch
  ## same-version source edits, which is why evaluate() also refuses to
  ## dispatch under pkgload. Checked first, since another version's payload
  ## keys may differ, and that is a version skew, not a bug. A payload
  ## without the parent's version is malformed, below.
  worker_version <- as.character(utils::packageVersion("horizons"))

  if (rlang::is_string(shared$pkg_version) &&
      !identical(worker_version, shared$pkg_version)) {

    abort_worker_version(worker_version, shared$pkg_version)

  }

  ## A mis-keyed entry arrives as NULL. Most then error (a NULL `seed` at
  ## the first unit's seed), but `grid_size` does not:
  ## tune_grid(grid = NULL) invents its own grid, so the run would succeed
  ## while tuned over the wrong space. The parent
  ## asserts the same keys before dispatch, so a mismatch here means the
  ## transport changed the payload.
  check_worker_payload(shared, SHARED_ARG_NAMES)

  ## The daemon's threads go to one as it is set up below (BLAS's, OpenMP's
  ## and data.table's, and the engines' thread options), as the inner
  ## daemons run them, so the configuration's folds and its final fit
  ## compute alike whether it is split or not; all of them are put back as
  ## the task ends, since the daemon is the user's. The put-back is
  ## registered first and bound once the pin is made.
  unpin_threads <- function() invisible(NULL)
  on.exit(unpin_threads(), add = TRUE)

  ## mirai relays no condition from a task, so a warning raised in the
  ## worker's own steps before the configuration's unit runs (a package's
  ## while it loads, say) is caught here and kept in the configuration's
  ## notes, as another package's warning inside the unit is, rather than
  ## lost. The unit records and muffles its own; the code around it in
  ## evaluate_single_config() raises none.
  outside <- new_warning_log()

  resamples <- withCallingHandlers({

    cfg <- shared$configs[config_i, ]

    ## The daemon's threads pinned, and the configuration's packages loaded
    unpin_threads <- prepare_worker(cfg$model, cfg$feature_selection)

    ## Reconstruct the split and folds from indices. Fold membership is
    ## reproduced by construction, not by replaying the RNG.
    rebuilt <- rebuild_resamples(shared$data, shared$resample_idx)

    ## The configuration's fold preparations, which the run built once, read
    ## as the session reads them, under the payload's settings and the
    ## rebuilt folds
    rebuilt$fold_entries <- read_config_fold_entries(
      list(dir = shared$fold_cache_dir), cfg, rebuilt$cv_folds, shared$role_map, "evaluate",
      shared$data_fp$data_fields, shared$seed, shared$sg_window, shared$pca_threshold
    )

    rebuilt

  }, warning = function(w) {
    outside <<- dplyr::bind_rows(outside, text_records(condition_summary(w), class = root_class(w)))
    rlang::cnd_muffle(w)
  })

  if (inherits(resamples$fold_entries, "horizons_run_file_unread")) return(resamples$fold_entries)

  ## -------------------------------------------------------------------------
  ## The configuration, its folds on inner daemons when the plan splits it
  ## -------------------------------------------------------------------------
  ## The inner daemons are this daemon's own profile, which tune reads, and
  ## are reset as the bracket returns (run_on_inner_daemons()). A pool that
  ## does not come up runs the folds here.
  run <- function(on_inner) {
    evaluate_single_config(
      config_row       = cfg,
      split            = resamples$split,
      cv_folds         = resamples$cv_folds,
      role_map         = shared$role_map,
      grid_size        = shared$grid_size,
      bayesian_iter    = shared$bayesian_iter,
      tune_ranges      = shared$tune_ranges,
      max_weights      = shared$max_weights,
      no_improve       = shared$no_improve,
      metric           = shared$metric,
      prune            = shared$prune,
      prune_threshold  = shared$prune_threshold,
      allow_par        = on_inner,
      seed             = shared$seed,
      sg_window        = shared$sg_window,
      pca_threshold    = shared$pca_threshold,
      outcome_range    = shared$outcome_range,
      response_bound   = shared$response_bound,
      keep_traces      = shared$keep_traces,
      isolate          = shared$isolate,
      outside_warnings = outside,
      fold_entries     = resamples$fold_entries
    )
  }

  ## The slice, and what its inner daemons did, told the session, which
  ## keeps it apart from the slice
  run_on_inner_daemons(run, inner, cfg)

}
