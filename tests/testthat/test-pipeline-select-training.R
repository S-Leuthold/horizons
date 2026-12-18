# tests/testthat/test-pipeline-select-training.R
# Tests for select_training(): the verb end to end.

## The draws here run in this session: the tests replace functions inside the
## draw (the registry, the space's build, the search), which a process of its
## own would not see, and a process loads horizons for each draw. The draw's
## own process is tested with isolate = TRUE, in test-pipeline-select-training.R.
withr::local_options(horizons.isolate = FALSE)


## =============================================================================
## Helpers
## =============================================================================

#' Run the verb quietly on the fixture
#' @noRd
quiet_select <- function(fx, ...) {

  select_training(fx$targets, fx$pool, ...)

}


#' Give the fixture pool a clay its spectra predict
#'
#' @description
#' `make_select_fixture()` draws clay independently of the spectra, so no
#' model can learn it. This replaces it with a known linear function of the
#' spectra plus noise: the sum of the band means (within 20 cm-1) at one peak
#' center of each of the fixture's two families (1630 and 1420 cm-1),
#' rescaled to mean 35 and SD 8, plus Gaussian noise sized for an R² of
#' `r2`. A band is several grid steps wide, so it survives the resampling of
#' the drawn rows to the targets' 8 cm-1 grid. Each family contributes one
#' peak to the sum, so the two families' clay means are close against the
#' clay SD: the signal is in each row's own spectrum, not in which family
#' the row belongs to, and pairing the responses with the wrong rows
#' destroys it.
#'
#' @param pool [horizons_data.] `make_select_fixture()$pool`.
#' @param r2 [Numeric.] R² of the returned clay on its noise-free part.
#'   Default: `0.8`.
#' @param seed [Integer.] Seed for the noise, applied through
#'   `withr::with_seed()` so the global RNG stream is left as it was.
#'   Default: `1`.
#'
#' @return [horizons_data.] `pool` with `clay` replaced.
#' @noRd
learnable_clay_pool <- function(pool, r2 = 0.8, seed = 1) {

  ## One peak center from each of make_select_fixture()'s two families
  centres <- c(1630, 1420)

  pm   <- axis_matrix(pool)
  band <- vapply(centres, function(cc) {
    rowMeans(pm$matrix[, abs(pm$wavenumbers - cc) <= 20, drop = FALSE])
  }, numeric(nrow(pm$matrix)))

  f      <- rowSums(band)
  signal <- 35 + 8 * (f - mean(f)) / stats::sd(f)
  noise  <- withr::with_seed(seed, stats::rnorm(length(f), sd = 8 * sqrt((1 - r2) / r2)))

  pool$data$analysis$clay <- round(signal + noise, 1)

  pool

}


#' The object with `.flag` set on the rows named, as a step that kept rows
#' it could not use sets it, and one of their values made non-finite, which
#' the validator admits only in a flagged row
#' @noRd
with_flag <- function(obj, ids, step = "standardize") {

  a <- obj$data$analysis
  a$.flag <- ifelse(a$sample_id %in% ids, step, NA_character_)
  a$wn_2000[a$sample_id %in% ids] <- NA_real_

  obj$data$analysis <- a
  obj$data$role_map <- rbind(obj$data$role_map, tibble::tibble(variable = ".flag", role = "meta"))
  obj

}


## =============================================================================
## Input validation
## =============================================================================

test_that("select_training() rejects inputs that are not horizons_data", {

  fx <- select_fixture(n_pool = 60)

  expect_error(select_training(data.frame(a = 1), fx$pool),
               regexp = "`x` must be a horizons_data object", fixed = TRUE,
               class = "horizons_error_input")
  expect_error(select_training(fx$targets, data.frame(a = 1)),
               regexp = "`library` must be a horizons_data", fixed = TRUE,
               class = "horizons_error_input")

})


test_that("select_training() needs a pool with at least one response", {

  fx <- select_fixture(n_pool = 60)

  expect_error(select_training(fx$targets, fx$targets),
               regexp = "response", class = "horizons_error_input")

})


test_that("select_training() rejects unknown properties", {

  fx <- select_fixture(n_pool = 60)

  expect_error(quiet_select(fx, properties = "ph"),
               regexp = "ph", class = "horizons_error_input")

})


test_that("select_training() rejects a bad k", {

  fx <- select_fixture(n_pool = 60)

  expect_error(quiet_select(fx, k = 0),   regexp = "`k` must be", fixed = TRUE,
               class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 2.5), regexp = "`k` must be", fixed = TRUE,
               class = "horizons_error_input")
  expect_error(quiet_select(fx, k = c(clay = 5)), regexp = "oc", class = "horizons_error_input")

})


test_that("select_training() rejects bad scope, metric and space", {

  fx <- select_fixture(n_pool = 60)

  expect_error(quiet_select(fx, k = 5, scope  = "nope"), regexp = "`scope` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, metric = "nope"), regexp = "`metric` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, space  = "nope"), regexp = "`space` must be",
               fixed = TRUE, class = "horizons_error_input")

  ## An empty choice is refused too, rather than read as NA past the door
  expect_error(quiet_select(fx, k = 5, scope  = character(0)), regexp = "`scope` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, metric = character(0)), regexp = "`metric` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, space  = character(0)), regexp = "`space` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, depth  = character(0)), regexp = "`depth` must be",
               fixed = TRUE, class = "horizons_error_input")

})


test_that("select_training() refuses every argument problem at once, in one condition carrying its findings", {

  fx <- select_fixture(n_pool = 60)

  ## Six mistakes: one refusal, nothing printed, the first five shown as
  ## bullets and the sixth counted, every one of them in `findings`
  expect_silent(
    err <- expect_error(
      select_training(fx$targets, fx$pool, scope = "nope", space = "nope", metric = "nope",
                      depth = "nope", k = 0, twin_ratio = 2),
      class = "horizons_error_input", inherit = FALSE
    )
  )

  msg <- cli::ansi_strip(conditionMessage(err))

  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(msg, "The inputs failed 6 checks.", fixed = TRUE)
  expect_match(msg, "1 more finding not shown; all are in the error's `findings` field.", fixed = TRUE)
  expect_length(err$findings, 6L)

  for (arg in c("scope", "space", "metric", "depth", "k")) {
    expect_match(msg, paste0("`", arg, "` must be"), fixed = TRUE, info = arg)
  }

  expect_no_match(msg, "twin_ratio", fixed = TRUE)
  expect_match(err$findings[6], "`twin_ratio` must be a single number in (0, 1)", fixed = TRUE)

})


test_that("select_training() refuses a library it cannot resolve at its door, before the targets are validated", {

  fx <- select_fixture(n_pool = 60)

  ## A library object whose pool is not data, and the forms resolve_source()
  ## has no method for; each refused before anything is validated or read
  local_mocked_bindings(validate_select_input = function(...) stop("the targets were validated"))

  not_data <- structure(list(pool = list(a = 1), record = library_record("object")),
                        class = "horizons_library")

  cases <- list(
    list(library = 42,                                  finding = "`library` must be a horizons_data, the name of a registered library (\"kssl\") or its options (`kssl()`), or a path to a library file, not a number"),
    list(library = c("kssl", "kssl"),                   finding = "`library` must be a single name or path, not a character vector"),
    list(library = NA_character_,                       finding = "`library` must be a single name or path"),
    list(library = "ksl",                               finding = "\"ksl\" is not a registered library (registered: \"kssl\"); for a library file, pass its path"),
    list(library = file.path(tempdir(), "nope.qs2"),    finding = "does not exist; check the path, or pass a registered name (\"kssl\")"),
    list(library = not_data,                            finding = "is a <horizons_library> whose pool is a list, not a horizons_data")
  )

  for (case in cases) {

    err <- expect_error(select_training(fx$targets, case$library, k = 5),
                        class = "horizons_error_input", inherit = FALSE)

    expect_length(err$findings, 1L)
    expect_match(err$findings, case$finding, fixed = TRUE, info = case$finding)
    expect_identical(rlang::call_name(err$call), "select_training")

  }

  ## A library object whose pool is data passes the door, on to the
  ## targets' validation
  ok  <- structure(list(pool = fx$pool, record = library_record("object")),
                   class = "horizons_library")
  err <- tryCatch(select_training(fx$targets, ok, k = 5), error = function(e) e)

  expect_match(conditionMessage(err), "the targets were validated", fixed = TRUE)

})


test_that("the door refuses a registered library's options it would not have made, with the other findings, before anything is fetched", {

  fx <- select_fixture(n_pool = 60)

  ## Nothing past the door runs: not the targets' validation, not the
  ## library's resolution
  local_mocked_bindings(validate_select_input = function(...) stop("the targets were validated"),
                        resolve_registered    = function(...) stop("the library was resolved"))

  edited <- kssl(oc < 7)
  edited$filters <- c(edited$filters, list(quote(nchar(project) > 3)))

  unknown <- kssl()
  unknown$name <- "ossl"

  cases <- list(
    list(library = edited,  finding = "In `nchar(project) > 3`, `nchar(project)` uses `nchar()`, which a filter can't"),
    list(library = unknown, finding = "holds options for \"ossl\", which is not a registered library")
  )

  for (case in cases) {

    err <- expect_error(select_training(fx$targets, case$library, k = 0),
                        class = "horizons_error_input", inherit = FALSE)

    ## One refusal with k's finding beside the options'
    expect_length(err$findings, 2L)
    expect_match(err$findings[1], "`k` must be a positive integer", fixed = TRUE)
    expect_match(err$findings[2], case$finding, fixed = TRUE, info = case$finding)
    expect_identical(rlang::call_name(err$call), "select_training")

  }

  ## Options as kssl() makes them pass the door, on to the targets'
  ## validation, as "kssl" does
  for (library in list(kssl(oc < 7, missing_carbonate = "zero"), "kssl")) {

    err <- tryCatch(select_training(fx$targets, library, k = 5), error = function(e) e)
    expect_match(conditionMessage(err), "the targets were validated", fixed = TRUE)

  }

})


test_that("the checks made against a registered library before it is fetched read its options' name", {

  fx <- select_fixture(n_pool = 60)
  local_mocked_bindings(resolve_registered = function(...) stop("the library was resolved"))

  ## A property the map lacks, and a window too narrow for the library's
  ## grid, are refused for kssl() as for "kssl", before the library resolves
  for (library in list(kssl(oc < 7), "kssl")) {

    expect_error(select_training(fx$targets, library, k = 5, properties = "nope"),
                 "the kssl library's properties", fixed = TRUE, class = "horizons_error_input")
    expect_error(select_training(fx$targets, library, k = 5, window = 4, poly = 4),
                 "the kssl library's", fixed = TRUE, class = "horizons_error_input")

  }

})


test_that("the record says what restricted the draw, under every form of library", {

  ## An object library: no options, every row eligible, no rule
  fx  <- select_fixture()
  out <- suppressWarnings(quiet_select(fx, k = 5))
  n   <- nrow(fx$pool$data$analysis)

  expect_null(out$selection$library$options)
  expect_null(out$selection$library$n_filled)
  expect_true(all(c("options", "n_filled") %in% names(out$selection$library)))
  expect_identical(out$selection$eligible$n_library, n)
  expect_identical(out$selection$eligible$n_eligible, n)
  expect_identical(out$selection$eligible$rules,
                   tibble::tibble(source = character(), rule = character(), n_pass = integer()))

  ## Depth is a rule of its own, with its count; depth's record holds what
  ## was asked and whether the library records it
  deep <- fx
  upper <- rep(c(0, 15, 60), length.out = n)
  deep$pool$data$analysis$upper_depth_cm <- upper
  deep$pool$data$role_map <- rbind(deep$pool$data$role_map,
                                   tibble::tibble(variable = "upper_depth_cm", role = "meta"))

  top <- suppressWarnings(quiet_select(deep, k = 5))

  expect_identical(top$selection$eligible$rules,
                   tibble::tibble(source = "depth", rule = "upper_depth_cm < 30", n_pass = sum(upper < 30)))
  expect_identical(top$selection$eligible$n_eligible, sum(upper < 30))
  expect_identical(top$selection$depth, list(requested = "topsoil", recorded = TRUE))

  ## A library file: no options either
  path <- withr::local_tempfile(fileext = ".qs2")
  qs2::qs_save(fx$pool, path)
  from_file <- suppressWarnings(select_training(fx$targets, path, k = 5))

  expect_identical(from_file$selection$library$form, "path")
  expect_null(from_file$selection$library$options)
  expect_null(from_file$selection$library$n_filled)
  expect_identical(from_file$selection$eligible, out$selection$eligible)

})


test_that("a flagged library row is one of the library's rows and never eligible, so summary() and the hint count the pool's rows", {

  fx <- select_fixture(n_pool = 60)
  a  <- fx$pool$data$analysis
  n  <- nrow(a)

  upper <- rep(c(0, 15, 60), length.out = n)
  fx$pool$data$analysis$upper_depth_cm <- upper
  fx$pool$data$role_map <- rbind(fx$pool$data$role_map, tibble::tibble(variable = "upper_depth_cm", role = "meta"))

  ## A topsoil row flagged by an earlier step: never drawn, so not eligible
  flagged  <- a$sample_id[upper < 30][1]
  fx$pool  <- with_flag(fx$pool, flagged)
  eligible <- sum(upper < 30 & a$sample_id != flagged)

  out <- suppressWarnings(quiet_select(fx, k = 5))

  expect_identical(out$selection$pool$n_rows, n)
  expect_identical(out$selection$eligible$n_library, n)
  expect_identical(out$selection$eligible$n_eligible, eligible)
  expect_identical(out$selection$eligible$rules$n_pass, eligible)

  ## summary() says the library's rows as its pool line does
  lines <- summary_lines(out)
  expect_true(any(grepl(sprintf("pool: %d rows", n), lines, fixed = TRUE)))
  expect_true(any(grepl(sprintf("eligible: %d of %d rows (topsoil)", eligible, n), lines, fixed = TRUE)))

  ## and so does the hint of a property refused for too few eligible rows
  cnd <- rlang::catch_cnd(quiet_select(fx, k = eligible + 1L, properties = "clay"), classes = "horizons_error_input")
  msg <- gsub("\\s+", " ", cli::ansi_strip(if (is.null(cnd)) "" else conditionMessage(cnd)))
  expect_true(grepl(sprintf("%d of the library's %d rows are eligible", eligible, n), msg, fixed = TRUE))

})


test_that("a named k missing a property is reported with the pool's other problems", {

  fx <- select_fixture(n_pool = 60)

  validated <- fx$pool
  validated$validation$passed <- TRUE

  err <- expect_error(select_training(fx$targets, validated, k = c(clay = 5)),
                      class = "horizons_error_input", inherit = FALSE)

  expect_length(err$findings, 2L)
  expect_match(err$findings[1], "a verdict in validation$passed", fixed = TRUE)
  expect_match(err$findings[2], "A named `k` needs an entry for every property; missing \"oc\"", fixed = TRUE)

})


test_that("select_training() rejects a twin_ratio outside (0, 1)", {

  ## At 1 or more the threshold reaches the reference distance and flags
  ## ordinary neighbors; global's claim to see every twin rests on it
  ## sitting below.

  fx <- select_fixture(n_pool = 60)

  for (bad in list(1, 1.5, NA_real_, NA, c(0.05, 0.1))) {

    expect_error(quiet_select(fx, k = 5, twin_ratio = bad),
                 regexp = "twin_ratio", class = "horizons_error_input")

  }

  expect_no_error(quiet_select(fx, k = 5, properties = "clay", twin_ratio = 0.5))

})


test_that("select_training(space = 'pls') needs exactly one property and an integer ncomp", {

  fx <- select_fixture(n_pool = 60)

  expect_error(quiet_select(fx, k = 5, space = "pls", ncomp = 3L),
               regexp = "one property", class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 5, space = "pls", ncomp = 0.99, properties = "clay"),
               regexp = "needs a whole-number `ncomp`", fixed = TRUE,
               class = "horizons_error_input")

})


test_that("select_training() records its control and its seed: the one given, else one from the session's stream", {

  fx  <- select_fixture(n_pool = 60)
  out <- quiet_select(fx, k = 5, properties = "clay", seed = 307)

  expect_s3_class(out$selection$settings$control, "horizons_control")
  expect_identical(names(out$selection$settings$control), names(resolve_control(NULL, "select_training")))
  expect_identical(out$selection$settings$seed, 307L)
  expect_identical(out$selection$settings$seed_rule, SEED_RULE)

  ## Unseeded, the seed is drawn from the session's stream, so set.seed()
  ## chooses it
  drawn <- withr::with_seed(5, quiet_select(fx, k = 5, properties = "clay"))
  expect_identical(drawn$selection$settings$seed, withr::with_seed(5, sample.int(100000L, 1L)))

})


test_that("select_training() returns the same when every release is collected", {

  ## A smoke test of the collection branch, not a proof of equality: gc()
  ## changes no value, so the identity holds whatever the branch does. What
  ## it can catch is a release that frees something still in use, which
  ## would fail the call once collection is forced on every chunk and on the
  ## pool's release.
  fx <- select_fixture(n_pool = 60)

  untimed <- function(out) {

    out$selection$timestamp <- NULL
    out$log$time <- NULL
    out

  }

  a <- suppressWarnings(quiet_select(fx, k = 5, properties = "clay",
                                     control = control_horizons(chunk_size = 7L)))

  collected <- 0L
  real      <- collect_released
  local_mocked_bindings(
    SELECT_COLLECT_BYTES = 0,
    collect_released = function(bytes, at = SELECT_COLLECT_BYTES) {
      collected <<- collected + real(bytes, at = at)
    }
  )

  b <- suppressWarnings(quiet_select(fx, k = 5, properties = "clay",
                                     control = control_horizons(chunk_size = 7L)))

  expect_gt(collected, 0L)
  expect_identical(untimed(a), untimed(b))

})


test_that("select_training() takes the resemblance check's minimum and the chunk size from its control", {

  fx <- select_fixture(n_pool = 60)

  seen <- NULL
  draw_chunk <- NULL
  real       <- check_resemblance
  real_draw  <- draw_neighbours
  local_mocked_bindings(
    check_resemblance = function(sp, St, metric, chunk_size, seed, eligible, min_rows) {
      seen <<- c(chunk_size = chunk_size, min_rows = min_rows)
      real(sp, St, metric, chunk_size, seed = seed, eligible = eligible, min_rows = min_rows)
    },
    draw_neighbours = function(..., chunk_size) {
      draw_chunk <<- chunk_size
      real_draw(..., chunk_size = chunk_size)
    }
  )

  out <- suppressWarnings(quiet_select(fx, k = 5, properties = "clay",
                                       control = control_horizons(chunk_size = 7L, min_resemblance_rows = 1000L)))

  expect_identical(seen, c(chunk_size = 7L, min_rows = 1000L))
  expect_identical(draw_chunk, 7L)
  expect_match(out$selection$resemblance$skipped, "the check needs 1000", fixed = TRUE)

})


test_that("select_training() returns the pool's log", {

  fx <- select_fixture(n_pool = 60)
  fx$pool$log <- tibble::add_row(new_log(), verb = "spectra", type = "note", topic = NA_character_,
                                 message = "a note", ids = list("P001"), n = 1L)

  expect_identical(without_draw_note(quiet_select(fx, k = 5, properties = "clay")$log), fx$pool$log)

})


test_that("a window that does not fit in the stretch of the library the targets cover is refused, in cm-1", {

  ## Targets over 4000 to 3984 cm-1 cover five of the pool's 4 cm-1 columns,
  ## and the default 40 cm-1 window is 11 points there; prospectr needs
  ## fewer points than columns
  fx      <- select_fixture(n_pool = 60)
  targets <- make_axis_object(seq(4000, 3984, by = -8), n = 4L, prefix = "N")

  err <- expect_error(suppressWarnings(select_training(targets, fx$pool, k = 5, properties = "clay")),
                      class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(msg, "A `window` of 40 cm⁻¹ does not fit in the 16 cm⁻¹ of the library the targets cover", fixed = TRUE)
  expect_match(msg, "5 columns from 3984 to 4000", fixed = TRUE)

  ## A window exactly as many points as the overlap has columns is refused
  ## too: targets over 4000 to 3960 cover 11 columns, the window's 11 points
  exact <- make_axis_object(seq(4000, 3960, by = -8), n = 4L, prefix = "E")
  expect_error(suppressWarnings(select_training(exact, fx$pool, k = 5, properties = "clay")),
               "does not fit in the 40 cm⁻¹ of the library the targets cover", class = "horizons_error_input")

  ## A window that fits the overlap runs: 8 cm-1 is 3 points there
  expect_s3_class(suppressWarnings(select_training(targets, fx$pool, k = 5, properties = "clay",
                                                   window = 8, poly = 1L)),
                  "horizons_data")

})


test_that("select_training() writes its coverage warning to the log before raising it, once", {

  ## Targets trimmed to 1000-4000: the search is the overlap, 400 cm-1 short
  ## at the low end, which the 50 cm-1 limit used to refuse
  fx <- select_fixture(n_pool = 60, target_range = c(4000, 1000))

  warned <- list()
  out <- withCallingHandlers(
    select_training(fx$targets, fx$pool, k = 5, properties = "clay"),
    horizons_warning = function(w) {
      warned[[length(warned) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )

  ## One warning, carrying the row it wrote
  expect_length(warned, 1L)
  expect_s3_class(warned[[1]], "horizons_warning_coverage")
  expect_match(conditionMessage(warned[[1]]), "Short by 400 cm-1 at the low end", fixed = TRUE)

  ## The row is on the object, after the pool's
  row <- without_draw_note(out$log)
  row <- row[row$verb == "select_training", ]
  expect_identical(nrow(row), 1L)
  expect_identical(row$type, "warning")
  expect_identical(row$topic, "coverage")
  expect_identical(warned[[1]]$log, row)

  ## Its ids are the library columns the search left out, 600 to 996 cm-1
  left_out <- paste0("wn_", seq(996, 600, by = -4))
  expect_setequal(row$ids[[1]], left_out)
  expect_identical(row$n, length(left_out))

  ## The record does not depend on the signal
  quiet <- suppressWarnings(select_training(fx$targets, fx$pool, k = 5, properties = "clay"))
  expect_identical(without_time(quiet$log), without_time(out$log))

})


test_that("select_training() under warn = 2 ends in one error that keeps the selection", {

  fx <- select_fixture(n_pool = 60, target_range = c(4000, 1000))

  withr::local_options(warn = 2)

  err <- expect_error(select_training(fx$targets, fx$pool, k = 5, properties = "clay"),
                      class = "horizons_error_promoted_warnings")

  expect_s3_class(err$object, "horizons_data")
  expect_identical(err$log$topic, "coverage")
  kept <- without_draw_note(err$object$log)
  expect_identical(kept[kept$verb == "select_training", ]$topic, "coverage")

})


test_that("select_training() refuses a pool that carries state from later verbs", {

  fx <- select_fixture(n_pool = 60)

  ## Selection subsets the pool's rows, and a subset keeps the pool's class
  ## and sections. A promoted pool would come out still claiming to be
  ## validated or fitted, with predictions and a split keyed to a row order
  ## that no longer exists.
  fitted <- fx$pool
  class(fitted) <- c("horizons_fit", "horizons_eval", "horizons_data", "list")

  expect_error(select_training(fx$targets, fitted, k = 5),
               "`library` is a <horizons_fit>; it must be a plain horizons_data", fixed = TRUE,
               class = "horizons_error_input")

  validated <- fx$pool
  validated$validation$passed <- TRUE

  expect_error(select_training(fx$targets, validated, k = 5),
               regexp = "validation\\$passed", class = "horizons_error_input")

})


test_that("the pool check reads models$workflows, not a stray row_index (#131)", {

  fx <- select_fixture(n_pool = 60)

  stray <- fx$pool
  stray$models$row_index <- tibble::tibble(.row = 1L, sample_id = "P001")

  expect_length(check_pool_unpromoted(stray), 0L)

  fitted <- fx$pool
  fitted$models$workflows <- list(cfg_a = "a fitted workflow")

  expect_match(check_pool_unpromoted(fitted), "models$workflows", fixed = TRUE)

})


test_that("select_training() refuses a configured pool and says to use it before configure()", {

  fx <- select_fixture(n_pool = 60)

  ## The training set is a subset of the pool, so a configuration or an
  ## outcome chosen for the library would ride into it.
  utils::capture.output(configured <- configure(fx$pool, outcome = "clay", models = "plsr"))

  expect_error(select_training(fx$targets, configured, k = 5),
               regexp = "config\\$configs", class = "horizons_error_input")
  expect_error(select_training(fx$targets, configured, k = 5),
               regexp = "before `configure\\(\\)` and `validate\\(\\)`")

  ## An outcome role alone, without a configuration
  role_map <- fx$pool$data$role_map
  role_map$role[role_map$variable == "clay"] <- "outcome"
  outcome_only <- set_analysis(fx$pool, fx$pool$data$analysis, role_map)

  expect_error(select_training(fx$targets, outcome_only, k = 5),
               regexp = "outcome role \\(clay\\)", class = "horizons_error_input")

})


test_that("select_training() refuses a pool whose validation failed or that carries a removal record", {

  fx <- select_fixture(n_pool = 60)

  failed <- fx$pool
  failed$validation$passed <- FALSE

  expect_error(select_training(fx$targets, failed, k = 5),
               regexp = "validation\\$passed", class = "horizons_error_input")

  removed <- fx$pool
  removed$validation$outliers$removed_ids <- "P999"
  removed$validation$outliers$removed     <- TRUE

  expect_error(select_training(fx$targets, removed, k = 5),
               regexp = "removal record", class = "horizons_error_input")

  ## Any one part of a removal record is enough
  parts <- list(
    removed        = TRUE,
    removed_ids    = "P999",
    removal_detail = tibble::tibble(sample_id = "P999", reason = "spectral", spectral_threshold = 1)
  )

  for (part in names(parts)) {

    one <- fx$pool
    one$validation$outliers[part] <- parts[part]

    expect_match(check_pool_unpromoted(one), "a removal record in validation$outliers",
                 fixed = TRUE, info = part)

  }

})


test_that("select_training() refuses targets that fail the base contract", {

  fx <- select_fixture(n_pool = 60)

  ## Replicate scans sharing an id: the record names targets by sample_id,
  ## so they would be merged there.
  replicates <- fx$targets
  replicates$data$analysis$sample_id[2] <- replicates$data$analysis$sample_id[1]

  utils::capture.output(
    err <- expect_error(select_training(replicates, fx$pool, k = 5),
                        regexp = "`x`, the targets.*Duplicate", class = "horizons_error_validation")
  )

  ## One validation error naming the verb, with a remedy, carrying the
  ## validator's findings and the validator's error as its parent
  expect_s3_class(err, "horizons_error_validation")
  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(conditionMessage(err), "Average replicate scans with `average()`", fixed = TRUE)
  expect_s3_class(err$parent, "horizons_error_validation")
  expect_identical(err$findings, err$parent$findings)
  expect_true(any(grepl("Duplicate", err$findings)))

  ## A non-finite spectrum, which the similarity space cannot take
  non_finite <- fx$targets
  non_finite$data$analysis$wn_4000[1] <- NA_real_

  utils::capture.output(
    expect_error(select_training(non_finite, fx$pool, k = 5),
                 regexp = "NA values in predictor", class = "horizons_error_validation")
  )

  ## Checked before the library resolves, so a registered library is not
  ## fetched for targets the verb would refuse.
  utils::capture.output(
    expect_error(select_training(replicates, "kssl", k = 5),
                 regexp = "the targets", class = "horizons_error_validation")
  )

})


test_that("select_training() refuses a pool that fails the base contract", {

  fx <- select_fixture(n_pool = 60)

  broken <- fx$pool
  broken$data$analysis$wn_4000[3] <- Inf

  utils::capture.output(
    expect_error(select_training(fx$targets, broken, k = 5),
                 regexp = "`library`, the pool.*Infinite", class = "horizons_error_validation")
  )

})


test_that("select_training() refuses a target axis it cannot search, before the library resolves", {

  fx <- select_fixture(n_pool = 60)

  one    <- make_axis_object(4000, prefix = "T")
  gapped <- seq(4000, 600, by = -8)
  gapped <- make_axis_object(gapped[!(gapped >= 1580 & gapped <= 1720)], prefix = "H")

  ## The targets' axis needs nothing from the library, so a registered
  ## library is not fetched for targets the verb would refuse
  local_mocked_bindings(resolve_source = function(...) stop("the library was resolved"))

  err <- expect_error(select_training(one, fx$pool, k = 5),
                      regexp = "at least two wavenumbers", class = "horizons_error_input")
  expect_match(conditionMessage(err), "`x`, the targets", fixed = TRUE)
  expect_identical(rlang::call_name(err$call), "select_training")

  err <- expect_error(select_training(gapped, "kssl", k = 5),
                      regexp = "gap", class = "horizons_error_input")
  expect_match(conditionMessage(err), "`x`, the targets", fixed = TRUE)
  expect_match(conditionMessage(err), "mask", fixed = TRUE)
  expect_match(conditionMessage(err), "standardize(remove_water = TRUE)", fixed = TRUE)

})


test_that("select_training() refuses a library axis it cannot search, naming library", {

  fx <- select_fixture(n_pool = 60)

  one    <- make_axis_object(4000, n = 12L, prefix = "L", clay = TRUE)
  gapped <- seq(4000, 600, by = -4)
  gapped <- make_axis_object(gapped[!(gapped >= 1580 & gapped <= 1720)], n = 12L,
                             prefix = "G", clay = TRUE)

  err <- expect_error(select_training(fx$targets, one, k = 5),
                      regexp = "at least two wavenumbers", class = "horizons_error_input")
  expect_match(conditionMessage(err), "`library`, the pool", fixed = TRUE)
  expect_identical(rlang::call_name(err$call), "select_training")

  err <- expect_error(select_training(fx$targets, gapped, k = 5),
                      regexp = "1576|1724", class = "horizons_error_input")
  expect_match(conditionMessage(err), "`library`, the pool", fixed = TRUE)
  expect_match(conditionMessage(err), "mask", fixed = TRUE)

})


test_that("select_training() refuses a pool that is itself a selection", {

  fx    <- select_fixture(n_pool = 60)
  prior <- quiet_select(fx, k = 5, properties = "clay")

  ## The provenance columns would collide under bind_cols and then surface as
  ## a confusing role-map abort. Say what is actually wrong instead.
  expect_error(select_training(fx$targets, prior, k = 5),
               regexp = "itself a selection", class = "horizons_error_input")

  ## Any one of the three is enough, and is named
  for (col in c(".drawn_by", ".min_distance", ".group")) {

    pool <- fx$pool
    pool$data$analysis[[col]] <- NA
    pool$data$role_map <- rbind(pool$data$role_map, tibble::tibble(variable = col, role = "meta"))

    err <- expect_error(select_training(fx$targets, pool, k = 5),
                        class = "horizons_error_input")
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 sprintf("provenance column \"%s\", so it is itself a selection", col),
                 fixed = TRUE, info = col)

  }

})


test_that("select_training() warns when pool and targets are in different units", {

  ## Arrange: the same targets scaled by 100, the fractional-against-percent
  ## absorbance mismatch. SNV removes exactly this, so the resemblance check
  ## downstream is structurally blind to it.
  fx <- select_fixture(n_pool = 60, target_scale = 100)

  w <- expect_warning(out <- select_training(fx$targets, fx$pool, k = 5),
                      regexp = "photometric units", class = "horizons_warning_input")

  u <- out$selection$units
  expect_true(u$mismatch)
  expect_gt(u$target_iqr / u$pool_iqr, 30)

  ## The warning carries both scales
  msg <- gsub("\\s+", " ", conditionMessage(w))
  expect_match(msg, paste0("Pool absorbance: median ", signif(u$pool_median, 3),
                           ", IQR ", signif(u$pool_iqr, 3)), fixed = TRUE)
  expect_match(msg, paste0("Targets: median ", signif(u$target_median, 3),
                           ", IQR ", signif(u$target_iqr, 3)), fixed = TRUE)

  ## The same fixture in its own units does not warn. Its spectra carry a
  ## per-sample baseline offset straddling zero, so the pooled median's sign
  ## is a coin flip; only the scale is load-bearing here.
  same <- select_fixture(n_pool = 60)
  u_ok <- suppressWarnings(select_training(same$targets, same$pool, k = 5))$selection$units

  expect_false(u_ok$mismatch)
  expect_identical(u_ok$basis, "iqr")

})


test_that("the unit check catches a log-base difference and lets an instrument gain pass", {

  ## The threshold is 2, not 3, for one reason: natural-log against base-10
  ## absorbance is 2.303, and two libraries that disagree about it look like
  ## one library. A 1.5x gain difference is the band this check is not for,
  ## and it has to stay silent or the warning stops meaning anything.

  ## One matrix against a scaled copy of itself, so the fold difference is
  ## the scale factor and nothing else.
  fx <- select_fixture(n_pool = 30)
  M  <- axis_matrix(fx$pool)$matrix

  expect_true(check_photometric_units(M,  M * 100)$mismatch)
  expect_true(check_photometric_units(M,  M * 2.303)$mismatch)
  expect_false(check_photometric_units(M, M * 1.5)$mismatch)

  ## The ratio is the lever, and 2 is where it sits by default: a threefold
  ## bar is what missed the log-base case.
  expect_false(check_photometric_units(M, M * 2.303, ratio = 3)$mismatch)
  expect_true(check_photometric_units(M,  M * 1.5, ratio = 1.2)$mismatch)

  ## One side with no spread at all is as far off as a fold can be
  C <- M - stats::median(M)
  expect_true(check_photometric_units(C, C * 0)$mismatch)

  ## Medians that dominate their spread are compared as well, by fold and by
  ## sign. Offset by 10, the fixture's median sits far clear of its IQR, and
  ## the offsets below leave every IQR as it was.
  L    <- M + 10
  same <- check_photometric_units(L, L)

  expect_identical(same$basis, "median and iqr")
  expect_false(same$mismatch)
  expect_true(check_photometric_units(L, M + 30)$mismatch)
  expect_true(check_photometric_units(L, M - 10)$mismatch)

  ## And the verb warns on a log-base mismatch end to end
  log_base <- select_fixture(n_pool = 30, target_scale = 2.303)

  expect_warning(select_training(log_base$targets, log_base$pool, k = 5),
                 regexp = "photometric units", class = "horizons_warning_input")

})


test_that("median_iqr() equals stats::median() and stats::IQR() exactly", {

  ## The units check reads a library a column at a time, so its statistics
  ## must be R's own to the bit: the record compares them. Small bins and
  ## caps force the refinement and the gather-everything paths.
  set.seed(11)

  same <- function(x, rows = NULL, ...) {

    m <- as.matrix(x)
    if (!is.null(rows)) m <- m[rows, , drop = FALSE]

    got <- median_iqr(x, rows = rows, ...)

    expect_identical(got$median, stats::median(m, na.rm = TRUE))
    expect_identical(got$iqr,    stats::IQR(m,    na.rm = TRUE))

  }

  ## Odd and even counts, and ties at the ranks read
  odd  <- matrix(rnorm(35), 7)
  even <- matrix(rnorm(36), 9)
  tied <- matrix(round(rnorm(400), 1), 40)

  for (m in list(odd, even, tied)) {

    same(m)
    same(m, bins = 2L, cap = 2)
    same(m, bins = 3L, cap = 1)

  }

  ## Missing values, infinities, negative values, and nothing at all
  holes <- tied
  holes[c(3, 50, 77)]  <- NA
  holes[c(5, 90)]      <- NaN
  holes[c(8, 120, 33)] <- c(-Inf, Inf, Inf)

  same(holes)
  same(holes, bins = 2L, cap = 1)
  same(matrix(NA_real_, 3, 2))
  same(matrix(-2.5, 1, 1))
  same(matrix(c(-Inf, Inf), 1))
  same(matrix(c(Inf, Inf, 1), 1))

  ## An integer matrix keeps the integer median R gives it
  ints <- matrix(sample(1:5, 21, replace = TRUE), 7)

  same(ints)
  same(ints[, -1])
  same(ints, bins = 2L, cap = 1)

  ## A data frame's columns, mixed types and a row filter, as the matrix of
  ## the same rows
  df   <- data.frame(a = 1:6, b = c(0.5, 2, NA, 2, 3, -1), c = c(4L, 4L, 4L, NA, 1L, 2L))
  keep <- c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE)

  same(df)
  same(df, rows = keep)
  same(df[c("a", "c")], rows = keep)
  same(as.data.frame(holes), rows = rep(c(TRUE, FALSE), 20), bins = 2L, cap = 2)

})


test_that("the resemblance check is seeded and leaves the caller's RNG alone", {

  ## Arrange: a pool over the 2,000-row reference cap would be slow to build,
  ## so exercise the helper directly on a pool that is over it.
  fx <- select_fixture(n_pool = 60)
  rc <- pool_on_targets(fx)
  tm <- axis_matrix(fx$targets)
  sp <- space_on(rc$matrix, rc$wavenumbers, ncomp = 4L)
  st <- project_similarity(sp, tm$matrix, tm$wavenumbers)

  set.seed(5)
  big        <- sp
  idx        <- sample(nrow(sp$scores), 2500, replace = TRUE)
  big$scores <- sp$scores[idx, , drop = FALSE] +
                matrix(stats::rnorm(2500 * ncol(sp$scores), sd = 0.3),
                       nrow = 2500)
  rownames(big$scores) <- sprintf("B%04d", seq_len(2500))

  ## Act: two identical calls, with the caller's stream checkpointed
  set.seed(99)
  invisible(stats::runif(1))
  state <- get(".Random.seed", envir = globalenv())

  a <- check_resemblance(big, st, metric = "euclidean", chunk_size = 500L, seed = 1L)
  b <- check_resemblance(big, st, metric = "euclidean", chunk_size = 500L, seed = 1L)

  ## Assert: reproducible, and the caller's stream is exactly where it was
  expect_equal(a$threshold, b$threshold)
  expect_identical(a$beyond, b$beyond)
  expect_identical(get(".Random.seed", envir = globalenv()), state)

  ## And the seed is a real lever
  c2 <- check_resemblance(big, st, metric = "euclidean", chunk_size = 500L, seed = 7L)
  expect_false(isTRUE(all.equal(a$threshold, c2$threshold)))

  ## The reference sample is the unit select_training/resemblance: re-run
  ## from its seed, it gives the same threshold
  ref <- with_unit_seed(1L, "select_training/resemblance",
                        big$scores[sort(sample.int(2500L, 2000L)), , drop = FALSE])
  nn  <- nearest_neighbours(ref, big$scores, k = 2L, metric = "euclidean",
                            sdev = big$sdev, chunk_size = 500L)
  expect_equal(a$threshold, unname(stats::quantile(nn$dist[, 2], 0.99, na.rm = TRUE)))

  ## A session with no RNG state is left with none, whether the reference was
  ## sampled (over the cap) or not
  withr::local_preserve_seed()

  for (space in list(big, sp)) {

    rm(list = intersect(".Random.seed", ls(globalenv(), all.names = TRUE)), envir = globalenv())

    expect_no_warning(r <- check_resemblance(space, st, metric = "euclidean",
                                             chunk_size = 500L, seed = 1L))
    expect_identical(r$n_reference, min(nrow(space$scores), 2000L))
    expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))

  }

  ## A one-component space over the cap: the sampled reference is still a
  ## matrix of rows
  one        <- big
  one$scores <- big$scores[, 1, drop = FALSE]
  one$sdev   <- big$sdev[1]

  r1 <- check_resemblance(one, st[, 1, drop = FALSE], metric = "euclidean",
                          chunk_size = 500L, seed = 1L)

  expect_identical(r1$n_reference, 2000L)
  expect_true(is.finite(r1$threshold))

})


test_that("a draw that cannot reach k is recorded and warned about once", {

  ## Arrange: k equal to the measured rows leaves no spare to replace a twin.
  fx <- select_fixture(n_pool = 60)
  k  <- 60L

  w <- expect_warning(out <- select_training(fx$targets, fx$pool, k = k, properties = "clay"),
                      regexp = "could not reach k", class = "horizons_warning_coverage")

  sd_tbl <- out$selection$short_draws
  expect_named(sd_tbl, c("target_id", "property", "k_requested", "k_drawn", "reason"))
  expect_gte(nrow(sd_tbl), 1L)
  expect_true(fx$twin_id %in% sd_tbl$target_id)
  expect_true(all(sd_tbl$k_requested == k))
  expect_true(all(sd_tbl$k_drawn < k))

  ## The warning names the shortest draw, and its log row the targets
  expect_match(gsub("\\s+", " ", conditionMessage(w)),
               sprintf("Smallest: %d of %d rows, on clay", min(sd_tbl$k_drawn), k), fixed = TRUE)
  expect_setequal(w$log$ids[[1]], unique(sd_tbl$target_id))

  ## An ordinary draw records nothing and warns not at all
  ok <- quiet_select(fx, k = 10, properties = "clay")
  expect_identical(nrow(ok$selection$short_draws), 0L)

  ## Nor does global, which draws nothing, at the same k
  expect_no_warning(all_rows <- select_training(fx$targets, fx$pool, k = k, scope = "global",
                                                properties = "clay"))
  expect_identical(nrow(all_rows$selection$short_draws), 0L)

})


test_that("a target with no defined distance is one coverage warning, with the cosine remedy", {

  ## A target on the pool's centroid has no angle to any pool row under
  ## cosine. The draw records it as a short draw of nothing; the verb says
  ## so once, naming it.
  fx   <- select_fixture(n_pool = 60)
  real <- project_similarity

  local_mocked_bindings(project_similarity = function(...) {
    St <- real(...)
    St[1, ] <- 0
    St
  })

  w <- expect_warning(out <- select_training(fx$targets, fx$pool, k = 5, properties = "clay",
                                             metric = "cosine"),
                      class = "horizons_warning_coverage")

  bad <- fx$targets$data$analysis$sample_id[1]
  msg <- gsub("\\s+", " ", conditionMessage(w))

  expect_match(msg, "1 target had no defined distance to any pool row, so nothing was drawn for it", fixed = TRUE)
  expect_match(msg, "use \"euclidean\" or \"mahalanobis\" for these targets", fixed = TRUE)
  expect_identical(w$log$ids[[1]], bad)
  expect_false(bad %in% out$selection$membership$target_id)
  expect_identical(out$selection$short_draws$k_drawn[out$selection$short_draws$target_id == bad], 0L)

  ## With no distance it is not beyond the pool's spread either: no row of
  ## the record, or of the log, without an id
  expect_false(anyNA(out$selection$resemblance$beyond$target_id))
  expect_false(anyNA(unlist(out$log$ids)))

})


test_that("a library row with no defined distance is left out of the resemblance reference", {

  ## Under cosine a row on the pool's centroid has no angle, so no nearest
  ## other row. A library whose rows pair off around one of them puts that
  ## row exactly on the centroid: integer spectra, no SNV and no derivative,
  ## so the centering is exact. The center has spread, as every spectrum a
  ## verb takes must.
  fx <- select_fixture(n_pool = 60)
  p  <- length(fx$target_wn)

  centre <- 10 + seq_len(p) %% 3
  d      <- withr::with_seed(9, matrix(sample(-3:3, 15 * p, replace = TRUE), 15))
  m      <- rbind(centre, sweep(d, 2, centre, "+"), sweep(-d, 2, centre, "+"))
  colnames(m) <- paste0("wn_", fx$target_wn)

  ids <- sprintf("C%03d", seq_len(nrow(m)))
  utils::capture.output({
    pool <- spectra(dplyr::bind_cols(tibble::tibble(sample_id = ids), tibble::as_tibble(m)))
    pool <- add_response(pool, tibble::tibble(sample_id = ids, clay = seq_along(ids)), variable = "clay")
  })

  out <- suppressWarnings(select_training(fx$targets, pool, k = 5, properties = "clay", snv = FALSE,
                                          derivative = 0L, metric = "cosine"))

  expect_true(is.finite(out$selection$resemblance$threshold))
  expect_false("C001" %in% out$selection$membership$pool_id)

})


test_that("every warning is recorded on the log, one row per topic, before it is raised", {

  ## Units, a draw short of k and the resemblance check not run, in one call
  fx <- select_fixture(n_pool = 60, target_scale = 100)

  run  <- collect_warnings(select_training(fx$targets, fx$pool, k = 60L, properties = "clay",
                                           control = control_horizons(min_resemblance_rows = 1000L)))
  rows <- without_draw_note(run$value$log)
  rows <- rows[rows$verb == "select_training", ]

  ## Every warning a horizons warning, one per topic in the order the rows
  ## were written, each carrying its own row
  expect_true(all(vapply(run$warnings, inherits, logical(1), "horizons_warning")))
  expect_identical(rows$type, rep("warning", 3L))
  expect_identical(rows$topic, c("input", "coverage", "skipped"))
  expect_identical(vapply(run$warnings, function(w) w$log$topic, character(1)), rows$topic)

})


test_that("columns the library lacks and draws short of k are one coverage warning", {

  ## One row per topic per call: the targets' columns past the library's
  ## ends and the draws short of k share the coverage row, its ids holding
  ## both
  fx <- select_fixture(n_pool = 60, target_range = c(4096, 504))

  w <- expect_warning(out <- select_training(fx$targets, fx$pool, k = 60L, properties = "clay"),
                      class = "horizons_warning_coverage")

  row <- out$log[out$log$verb == "select_training" & out$log$topic %in% "coverage", ]

  expect_identical(nrow(row), 1L)
  expect_identical(w$log, row)
  expect_true(all(c("wn_4096", fx$twin_id) %in% row$ids[[1]]))
  expect_match(row$message, "2 coverage warnings in `select_training()`", fixed = TRUE)

})


test_that("a mask over most of the similarity space runs, and the tree says how much it took", {

  fx <- select_fixture(n_pool = 60)

  ## The fixture's pool runs 600 to 4000 cm-1; this mask leaves 400 to 600
  ## of it, and 1000 to 1100 cm-1
  mask <- rbind(c(1100, 5000), c(0, 1000))

  txt <- utils::capture.output(
    out <- suppressWarnings(select_training(fx$targets, fx$pool, k = 5, properties = "clay", mask = mask,
                                            control = control_horizons(verbose = TRUE)))
  )

  expect_s3_class(out, "horizons_data")
  line <- grep("Mask:", txt, value = TRUE)
  expect_length(line, 1L)
  expect_match(line, "Mask: removed 817 of the 841 columns of the similarity space; over 90 %, so check the ranges are in cm", fixed = TRUE)

  ## A mask of a band says how much it took, without the hint
  txt <- utils::capture.output(
    suppressWarnings(select_training(fx$targets, fx$pool, k = 5, properties = "clay",
                                     mask = rbind(c(1580, 1720)),
                                     control = control_horizons(verbose = TRUE)))
  )
  line <- grep("Mask:", txt, value = TRUE)
  expect_match(line, "Mask: removed 36 of the 841 columns of the similarity space", fixed = TRUE)
  expect_no_match(line, "90 %", fixed = TRUE)

  ## With no derivative there is no filter, and no edge for it to trim
  expect_no_error(
    txt <- utils::capture.output(
      suppressWarnings(select_training(fx$targets, fx$pool, k = 5, properties = "clay",
                                       derivative = 0L, mask = rbind(c(1580, 1720)),
                                       control = control_horizons(verbose = TRUE)))
    )
  )
  expect_match(grep("Mask:", txt, value = TRUE),
               "Mask: removed 36 of the 851 columns of the similarity space", fixed = TRUE)

  ## And nothing is printed without verbose
  expect_silent(suppressWarnings(select_training(fx$targets, fx$pool, k = 5, properties = "clay",
                                                 mask = mask)))

})


test_that("select_training() refuses a mask that leaves the space too few columns, against the verb", {

  fx <- select_fixture(n_pool = 60)

  err <- expect_error(quiet_select(fx, k = 5, properties = "clay", mask = rbind(c(0, 5000))),
                      "left with 0 columns, fewer than the 2", fixed = TRUE,
                      class = "horizons_error_input")
  expect_identical(rlang::call_name(err$call), "select_training")

})


test_that("select_training() refuses keep_traces, which it has no row to keep on", {

  fx <- select_fixture(n_pool = 60)

  err <- expect_error(select_training(fx$targets, fx$pool, k = 5,
                                      control = control_horizons(keep_traces = TRUE)),
                      class = "horizons_error_input")

  expect_match(conditionMessage(err), "keep_traces: evaluate(), fit(), ensemble()", fixed = TRUE)

})


## =============================================================================
## scope = "global"
## =============================================================================

test_that("scope = 'global' returns every pool row on the targets' grid", {

  fx  <- select_fixture(n_pool = 60)
  out <- quiet_select(fx, scope = "global")

  expect_s3_class(out, "horizons_data")
  expect_identical(out$data$n_rows, 60L)
  expect_setequal(out$data$analysis$sample_id, fx$pool$data$analysis$sample_id)

  ## On the targets' grid, not the pool's
  pm <- axis_matrix(out)
  expect_identical(pm$wavenumbers, fx$target_wn)

  ## Record and groups
  expect_identical(out$selection$settings$scope, "global")
  expect_identical(nrow(out$selection$groups), 1L)
  expect_identical(out$selection$groups$n_rows, 60L)
  expect_identical(nrow(out$selection$membership), 0L)

  ## The provenance columns are there, and empty: global draws nothing. They
  ## keep the drawing scopes' types, so the control arm binds with them.
  expect_true(all(c(".drawn_by", ".min_distance") %in% names(out$data$analysis)))
  expect_identical(out$data$analysis$.drawn_by,     rep(NA_integer_, 60L))
  expect_identical(out$data$analysis$.min_distance, rep(NA_real_,    60L))

})


test_that("scope = 'global' counts, per property, the returned rows that carry it (#153)", {

  ## The issue's case: oc is measured on half the 300 rows, and drawn was
  ## reported as every row, 300 of 150
  fx  <- select_fixture()
  out <- suppressWarnings(quiet_select(fx, k = 5, scope = "global"))
  ps  <- out$selection$pool_sizes

  expect_identical(ps$available, c(300L, 150L))
  expect_identical(ps$drawn, ps$available)

  ## After rows leave, recounted the same way
  kept <- subset_rows(out, out$data$analysis$sample_id[-(1:10)])
  oc   <- kept$data$analysis$oc

  expect_identical(kept$selection$pool_sizes$drawn, c(290L, sum(!is.na(oc))))

})


## =============================================================================
## scope = "batch"
## =============================================================================

test_that("scope = 'batch' draws k per target per property into one training set", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10)

  m <- out$selection$membership
  expect_true(all(table(m$target_id, m$property) == 10L))

  ## Rows enter once
  expect_false(any(duplicated(out$data$analysis$sample_id)))
  expect_setequal(out$data$analysis$sample_id, unique(m$pool_id))

  ## One group, holding every row
  g <- out$selection$groups
  expect_identical(nrow(g), 1L)
  expect_identical(g$n_rows, out$data$n_rows)
  expect_identical(g$n_targets, 8L)
  expect_setequal(g$pool_ids[[1]], out$data$analysis$sample_id)

})


test_that("provenance columns are meta and agree with the membership", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10)

  rm <- out$data$role_map
  expect_identical(rm$role[rm$variable == ".drawn_by"],     "meta")
  expect_identical(rm$role[rm$variable == ".min_distance"], "meta")
  expect_identical(rm$role[rm$variable == ".group"],        "meta")

  m  <- out$selection$membership
  a  <- out$data$analysis
  by <- tapply(m$target_id, m$pool_id, function(t) length(unique(t)))
  md <- tapply(m$distance,  m$pool_id, min)

  expect_identical(unname(a$.drawn_by), as.integer(by[a$sample_id]))
  expect_equal(unname(a$.min_distance), as.numeric(md[a$sample_id]), tolerance = 1e-12)
  expect_true(all(a$.group == 1L))

})


test_that("the return keeps every pool response and carries no similarity columns", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10, properties = "clay")

  expect_true(all(c("clay", "oc") %in% names(out$data$analysis)))
  expect_identical(out$data$n_responses, 2L)

  ## Only the targets' wavenumbers, nothing from the derivative space
  pm <- axis_matrix(out)
  expect_identical(pm$wavenumbers, fx$target_wn)
  expect_identical(out$data$n_predictors, length(fx$target_wn))

})


test_that("the sparse property draws k rows that all have it measured", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10, properties = "oc")

  m  <- out$selection$membership
  oc <- fx$pool$data$analysis$oc[match(m$pool_id, fx$pool$data$analysis$sample_id)]
  expect_false(any(is.na(oc)))

  ps <- out$selection$pool_sizes
  expect_identical(ps$property, "oc")
  expect_identical(ps$available, sum(!is.na(fx$pool$data$analysis$oc)))
  expect_identical(ps$drawn, out$data$n_rows)

})


test_that("a named k is honored per property", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = c(clay = 12, oc = 6))

  m <- out$selection$membership
  expect_true(all(table(m$target_id[m$property == "clay"]) == 12L))
  expect_true(all(table(m$target_id[m$property == "oc"])   == 6L))
  expect_identical(out$selection$settings$k, c(clay = 12L, oc = 6L))

})


test_that("the twin is excluded from its target's rows, reported, and out of the union", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10, properties = "clay")

  m    <- out$selection$membership
  mine <- m$pool_id[m$target_id == fx$twin_id]
  expect_false(fx$twin_pool_id %in% mine)

  ex <- out$selection$exclusions
  expect_identical(ex$target_id, fx$twin_id)
  expect_identical(ex$pool_id,   fx$twin_pool_id)

  ## The union, not just the neighborhood: a row excluded from one target's
  ## draw must not walk back in through another target that drew it. Here no
  ## other target drew it, so nothing had to be subtracted, and the count
  ## says so rather than overstating the work.
  expect_false(fx$twin_pool_id %in% out$data$analysis$sample_id)
  expect_identical(out$selection$n_excluded_union,
                   length(intersect(fx$twin_pool_id, unique(m$pool_id))))

  ## membership still records the pre-subtraction draw, so the two differ by
  ## exactly the excluded rows.
  expect_setequal(out$data$analysis$sample_id,
                  setdiff(unique(m$pool_id), fx$twin_pool_id))

})


test_that("a replicate cluster is excluded entirely and absent from the union", {

  ## Arrange: three replicate scans of the twinned pool row. Under the old
  ## first-to-second-nearest gap rule none of these was flagged, because
  ## every replicate distance is tiny and no gap opens.
  fx  <- select_fixture(n_pool = 100, seed = 3, n_replicates = 3)
  out <- quiet_select(fx, k = 10, properties = "clay")

  self <- c(fx$twin_pool_id, fx$replicate_pool_ids)

  ## Act / Assert: all four flagged, none in the twin's neighborhood, none
  ## in the returned training set, and the target still drew its full k.
  ex <- out$selection$exclusions
  expect_setequal(ex$pool_id[ex$target_id == fx$twin_id], self)

  m <- out$selection$membership
  expect_false(any(self %in% m$pool_id[m$target_id == fx$twin_id]))
  expect_identical(sum(m$target_id == fx$twin_id), 10L)

  expect_false(any(self %in% out$data$analysis$sample_id))
  expect_identical(out$selection$n_excluded_union, length(self))
  expect_identical(nrow(out$selection$short_draws), 0L)

})


test_that("scope = 'cluster' subtracts twins from the union too", {

  fx  <- select_fixture(n_pool = 100, seed = 3, n_replicates = 3)
  out <- quiet_select(fx, k = 10, scope = "cluster", cluster_min = 2, properties = "clay", seed = 307)

  self <- c(fx$twin_pool_id, fx$replicate_pool_ids)

  expect_false(any(self %in% out$data$analysis$sample_id))
  expect_identical(out$selection$n_excluded_union, length(self))

  ## And out of every group's pool_ids, not just the analysis table
  expect_false(any(self %in% unlist(out$selection$groups$pool_ids)))

})


test_that("scope = 'sample' subtracts the twins from the returned object too", {

  ## Nothing downstream consumes selection$groups yet, so the object a user
  ## pipes into configure() is the union whatever the scope. Leaving the
  ## twins in it under sample would train the default pipeline on every
  ## target's own replicates.

  fx  <- select_fixture(n_pool = 100, seed = 3, n_replicates = 3)
  out <- quiet_select(fx, k = 10, scope = "sample", properties = "clay")

  self <- c(fx$twin_pool_id, fx$replicate_pool_ids)

  expect_identical(out$selection$n_excluded_union, length(self))
  expect_false(any(self %in% out$data$analysis$sample_id))

  ## Each group is still that target's own draw, after the subtraction
  g    <- out$selection$groups
  mine <- g$pool_ids[[which(vapply(g$target_ids, function(t) fx$twin_id %in% t, logical(1)))]]
  expect_false(any(self %in% mine))
  expect_false(any(self %in% unlist(g$pool_ids)))

})


test_that("every target keeps k rows after the twin subtraction, or is recorded short (#149)", {

  ## The issue's case: on this fixture three targets drew the twin's pool row
  ## as an ordinary neighbor, and the subtraction left them at 139 rows,
  ## unrecorded. No target keeps any target's twin now; each takes a spare.
  fx <- select_fixture(n_pool = 300)

  for (scope in c("batch", "sample")) {

    out  <- suppressWarnings(quiet_select(fx, k = 140, properties = "clay", scope = scope))
    m    <- out$selection$membership
    kept <- m[m$retained, ]

    expect_true(all(table(kept$target_id) == 140L), info = scope)
    expect_identical(nrow(out$selection$short_draws), 0L, info = scope)

    ## The twin's row is in the neighborhoods of the targets that passed it,
    ## unretained
    passed <- m$target_id[m$pool_id == fx$twin_pool_id & !m$retained]
    expect_gte(length(setdiff(passed, fx$twin_id)), 1L)

    ## Each target's distances are over the rows it kept
    td <- out$selection$target_distances
    expect_equal(td$mean_k, as.vector(tapply(kept$distance, kept$target_id, mean)[td$target_id]))
    expect_equal(td$nearest, as.vector(tapply(kept$distance, kept$target_id, min)[td$target_id]))

    if (scope == "sample") expect_true(all(out$selection$groups$n_rows == 140L))

  }

})


test_that("membership keeps the subtracted twins, marked retained = FALSE", {

  ## The record is the only place the exclusion survives: membership is the
  ## statement of what each neighborhood was, and a row dropped from it
  ## rather than marked would take the evidence with it the first time
  ## anything filters the object's rows.

  fx  <- select_fixture(n_pool = 100, seed = 3, n_replicates = 3)
  out <- quiet_select(fx, k = 10, properties = "clay")

  m    <- out$selection$membership
  self <- c(fx$twin_pool_id, fx$replicate_pool_ids)

  expect_true("retained" %in% names(m))
  expect_type(m$retained, "logical")

  ## Every subtracted row is still in the table, and marked
  expect_true(any(m$pool_id %in% self))
  expect_true(all(!m$retained[m$pool_id %in% self]))

  ## retained is exactly membership against the object's own rows, and every
  ## target keeps k of them (#149)
  expect_setequal(unique(m$pool_id[m$retained]),
                  intersect(unique(m$pool_id), out$data$analysis$sample_id))
  expect_true(all(table(m$target_id[m$retained]) == 10L))

})


test_that("scope = 'global' runs the twin check, reports it, and keeps the rows", {

  fx  <- select_fixture(n_pool = 60, seed = 3, n_replicates = 3)
  out <- quiet_select(fx, k = 10, scope = "global")

  self <- c(fx$twin_pool_id, fx$replicate_pool_ids)

  ## The control arm of the batch-versus-global comparison has to have its
  ## leakage measured, or the comparison is biased in a fixed direction.
  ex <- out$selection$exclusions
  expect_gt(nrow(ex), 0L)
  expect_true(all(self %in% ex$pool_id[ex$target_id == fx$twin_id]))

  ## Reported, but global returns the whole pool, so nothing is removed.
  expect_identical(out$selection$n_excluded_union, 0L)
  expect_true(all(self %in% out$data$analysis$sample_id))
  expect_identical(out$data$n_rows, 63L)

  txt <- utils::capture.output(select_training(fx$targets, fx$pool, k = 10, scope = "global",
                                               control = control_horizons(verbose = TRUE)))
  expect_true(any(grepl("Twins flagged", txt)))
  expect_true(any(grepl("scope = global", txt)))

})


test_that("scope = 'global' records the exclusions batch records, under the same rule, and mean_k as the mean of k", {

  ## The control arm's twin rule has to be the rule the other arms run, or a
  ## scope sweep measures the rule as well as the scope. On these 63 rows
  ## batch takes its reference over a quarter of them, 15; global used to
  ## take max(k, 50) with no cap, a wider reference and so a looser rule,
  ## which at twin_ratio = 0.4 flagged three rows batch does not (#72).

  fx <- select_fixture(n_pool = 60, seed = 3, n_replicates = 3)

  for (ratio in c(SELECT_TWIN_RATIO, 0.4)) {

    b <- quiet_select(fx, k = 10, properties = "clay", twin_ratio = ratio)$selection
    g <- quiet_select(fx, k = 10, properties = "clay", twin_ratio = ratio, scope = "global")$selection

    ## The twins fall inside k, so batch recorded every row it flagged
    expect_gt(nrow(b$exclusions), 0L)
    expect_true(all(b$exclusions$rank <= 10L))

    ## Same rows, same reference distance, same property, row for row
    expect_identical(g$exclusions, b$exclusions)

    ## And the applicability signal is the one batch reports
    expect_identical(g$target_distances, b$target_distances)

    ## mean_k has to mean the same thing in every branch: global set it to
    ## the first column, so mean_k equaled nearest and the applicability
    ## signal the control arm reports was not the one batch reports. The
    ## identity above holds global to batch, over the same k rows with the
    ## twins dropped; these hold mean_k to its own definition.
    td <- g$target_distances
    expect_named(td, c("target_id", "property", "space", "nearest", "mean_k"))
    expect_true(all(td$mean_k >= td$nearest))
    expect_false(isTRUE(all.equal(td$mean_k, td$nearest)))

  }

})


test_that("at k = 1 batch and global record every twin in the measured pool, with one distance row per target per property", {

  ## The parity tests cannot see a fault inside draw_neighbours() that both
  ## scopes share. This one fetches every measured row, flags them all, and
  ## asks both scopes to have recorded exactly that set at the smallest k,
  ## where the fetch is narrowest: the reference width, 15 of the 63 rows for
  ## clay and 8 of the 32 for oc.

  fx <- select_fixture(n_pool = 60, seed = 3, n_replicates = 3)
  rc <- pool_on_targets(fx)
  tm <- axis_matrix(fx$targets)
  sp <- space_on(rc$matrix, rc$wavenumbers, sdev_floor = SELECT_SDEV_FLOOR)
  St <- project_similarity(sp, tm$matrix, tm$wavenumbers)
  a  <- fx$pool$data$analysis

  brute_force <- function(p, ratio) {

    measured <- intersect(rownames(sp$scores), a$sample_id[!is.na(a[[p]])])
    nn  <- nearest_neighbours(St, sp$scores[measured, , drop = FALSE], k = length(measured),
                              metric = "mahalanobis", sdev = sp$sdev)
    ref <- twin_reference(nn$dist, k_ref = twin_reference_width(length(measured)))
    hit <- which(twin_flags(nn$dist, ref, ratio = ratio), arr.ind = TRUE)

    paste(p, rownames(nn$ids)[hit[, "row"]], nn$ids[hit])

  }

  key <- function(ex) paste(ex$property, ex$target_id, ex$pool_id)

  for (ratio in c(SELECT_TWIN_RATIO, 0.4)) {

    truth <- c(brute_force("clay", ratio), brute_force("oc", ratio))
    expect_gt(length(truth), 0L)

    for (scope in c("batch", "global")) {

      sel <- quiet_select(fx, k = 1, scope = scope, twin_ratio = ratio)$selection
      ex  <- sel$exclusions
      expect_setequal(key(ex), truth)

      ## One distance row per target per property, as batch writes them
      td <- sel$target_distances
      expect_false(anyNA(td$property))
      expect_identical(nrow(td), 2L * fx$targets$data$n_rows)

    }

  }

})


#' Pool rows as targets, on the pool's own grid, ids prefixed "T"; every row
#' unless `rows` picks some, and with Gaussian noise of sd `noise` (a repeat
#' scan, at 5e-4) when it is above zero
#' @noRd
pool_as_targets <- function(fx, rows = NULL, noise = 0) {

  pa <- fx$pool$data$analysis
  if (!is.null(rows)) pa <- pa[rows, ]
  tg <- pa[, c("sample_id", grep("^wn_", names(pa), value = TRUE))]
  tg$sample_id <- paste0("T", tg$sample_id)

  if (noise > 0) {
    wn <- grep("^wn_", names(tg))
    tg[, wn] <- tg[, wn] + withr::with_seed(1, matrix(stats::rnorm(nrow(tg) * length(wn), sd = noise), nrow(tg)))
  }

  utils::capture.output(targets <- spectra(tg))
  targets

}


test_that("a draw the twin subtraction empties fails with the property and the cause", {

  ## Targets that are repeat scans of every pool row: each is its own row's
  ## twin, so no row is left for any property. The subset used to fail on an
  ## empty keep, naming neither the property nor the twin rule. They are not
  ## copies, so twin_ratio is the lever the cause names.

  fx      <- select_fixture(n_pool = 60, seed = 3)
  targets <- pool_as_targets(fx, noise = 5e-4)

  err <- expect_error(suppressWarnings(select_training(targets, fx$pool, k = 1, properties = "clay")),
                      regexp = "Every row drawn for clay was flagged", class = "horizons_error_selection_failed")

  ## The work was attempted, so the kind is run, and the cause travels with it
  expect_s3_class(err, "horizons_error_run")
  expect_match(conditionMessage(err), "lower it")
  expect_match(conditionMessage(err), "rlang::last_error()$results", fixed = TRUE)
  expect_identical(err$results$property, "clay")
  expect_match(err$results$cause, "lower it (the default is 0.05)", fixed = TRUE)

  ## Global keeps the rows, so there is nothing to empty
  expect_no_error(suppressWarnings(select_training(targets, fx$pool, k = 1, properties = "clay",
                                                   scope = "global")))

})


test_that("a draw emptied by the targets' own copies says so, not twin_ratio", {

  ## Targets that are the pool's own rows: every row a target draws is
  ## another target's copy, at distance zero to rounding, and no twin_ratio
  ## brings it back.

  fx      <- select_fixture(n_pool = 60, seed = 3)
  targets <- pool_as_targets(fx)

  err <- expect_error(suppressWarnings(select_training(targets, fx$pool, k = 1)),
                      regexp = "Every row drawn for clay and oc was flagged",
                      class = "horizons_error_selection_failed")

  expect_match(conditionMessage(err), "targets are in the pool")
  expect_no_match(conditionMessage(err), "lower it")

  ## One bullet for the cause the two share, naming both
  expect_match(gsub("\\s+", " ", conditionMessage(err)), "clay, oc: Each row was a target's own copy", fixed = TRUE)

  ## One row per property, each with its cause
  expect_identical(err$results$property, c("clay", "oc"))
  expect_true(all(grepl("targets are in the pool", err$results$cause, fixed = TRUE)))

})


test_that("a property the twin subtraction empties is left out with one partial_failure warning, and the rest drawn", {

  ## The targets are the library's rows that have oc measured, so every
  ## row drawn for oc is some target's own copy; clay has the other rows

  fx      <- select_fixture(n_pool = 60, seed = 3)
  oc_rows <- which(!is.na(fx$pool$data$analysis$oc))
  targets <- pool_as_targets(fx, oc_rows)

  run <- collect_warnings(select_training(targets, fx$pool, k = 5), class = "horizons_warning_partial_failure")
  out <- run$value
  w   <- run$warnings

  expect_length(w, 1L)

  msg <- gsub("\\s+", " ", conditionMessage(w[[1]]))
  expect_match(msg, "Every row drawn for oc was flagged as some target's twin, so it was left out of the training set", fixed = TRUE)
  expect_match(msg, "oc: Each row was a target's own copy, at distance zero, so the targets are in the pool", fixed = TRUE)
  expect_identical(w[[1]]$log$ids[[1]], "oc")

  ## Out of the properties drawn for, and drawn none; clay drawn as usual
  ps <- out$selection$pool_sizes
  expect_identical(out$selection$settings$properties, "clay")
  expect_identical(ps$drawn[ps$property == "oc"], 0L)
  expect_gt(ps$drawn[ps$property == "clay"], 0L)
  expect_gt(out$data$n_rows, 0L)

})


test_that("a target's own copy is recorded as exact, at distance zero to rounding", {

  ## The same spectrum reaches the space as a pool row and as a projected
  ## target. With the whole pool as targets the projection repeats the fit
  ## and the copies land at exactly 0; with a subset the matrix product
  ## rounds differently and they land near 1e-16, which the record called
  ## "neighbourhood" while the emptied-draw error treated them as copies.
  ## Whether a subset rounds to 0 depends on the BLAS, so the test asserts
  ## the outcome, not the distance. On the replicate fixture's first eight
  ## rows seven copies land above 0 on the reference box.

  fx <- select_fixture(n_pool = 60, seed = 3, n_replicates = 3)

  for (rows in list(NULL, 1:8)) {

    targets <- pool_as_targets(fx, rows)
    n_t     <- targets$data$n_rows

    ex <- select_training(targets, fx$pool, k = 1, properties = "clay", scope = "global")$selection$exclusions

    own <- ex$pool_id == sub("^T", "", ex$target_id)

    ## Every target's copy is flagged and recorded exact
    expect_identical(sum(own), n_t)
    expect_true(all(ex$reason[own] == "exact"))

    ## And nothing that is not a copy is called exact
    expect_true(all(ex$reason[!own] == "neighbourhood"))

  }

})


test_that("a property with no measured pool row is refused when named, under every scope, and skipped otherwise", {

  ## Global used to skip such a property; batch failed inside the draw.

  fx <- select_fixture(n_pool = 60)
  fx$pool$data$analysis$oc <- NA_real_

  for (scope in c("batch", "global")) {

    err <- expect_error(quiet_select(fx, k = 5, scope = scope, properties = c("clay", "oc")),
                        regexp = "measured rows for oc", class = "horizons_error_input")

    ## No depth column, so no depth was applied and no hint about it
    expect_no_match(conditionMessage(err), "depth = \"all\"", fixed = TRUE)

  }

  ## Not named: skipped, with one warning naming it, and out of the record
  run <- collect_warnings(quiet_select(fx, k = 5), class = "horizons_warning_skipped")
  out <- run$value
  w   <- run$warnings

  expect_length(w, 1L)
  expect_match(gsub("\\s+", " ", conditionMessage(w[[1]])),
               "No training rows were drawn for oc: the library has no measured rows for it", fixed = TRUE)
  expect_identical(w[[1]]$log$ids[[1]], "oc")
  expect_identical(out$selection$settings$properties, "clay")
  expect_identical(out$selection$pool_sizes$property, "clay")
  expect_false("oc" %in% out$selection$membership$property)

  ## oc measured only below 30 cm: topsoil leaves it unmeasured, and the
  ## refusal and the warning say depth = "all" would reach it
  deep <- select_fixture(n_pool = 60)
  upper <- rep(c(0, 60), length.out = 60)
  deep$pool$data$analysis$upper_depth_cm <- upper
  deep$pool$data$analysis$oc[upper < 30] <- NA_real_
  deep$pool$data$role_map <- rbind(deep$pool$data$role_map,
                                   tibble::tibble(variable = "upper_depth_cm", role = "meta"))

  err <- expect_error(quiet_select(deep, k = 5, properties = "oc"),
                      regexp = "measured rows for oc", class = "horizons_error_input")
  expect_match(conditionMessage(err), "depth = \"all\"", fixed = TRUE)

  w <- collect_warnings(quiet_select(deep, k = 5), class = "horizons_warning_skipped")$warnings
  expect_match(conditionMessage(w[[1]]), "depth = \"all\"", fixed = TRUE)

})


test_that("a property with fewer measured rows than k is skipped when not named, and refused when named", {

  ## oc is measured on half the fixture's 60 rows
  fx <- select_fixture(n_pool = 60)

  run <- collect_warnings(quiet_select(fx, k = 40), class = "horizons_warning_skipped")
  w   <- run$warnings

  expect_length(w, 1L)
  msg <- gsub("\\s+", " ", conditionMessage(w[[1]]))
  expect_match(msg, "No training rows were drawn for oc: the library has fewer measured rows than `k` for it", fixed = TRUE)
  expect_match(msg, "oc: 30 measured rows, k = 40.", fixed = TRUE)
  expect_identical(run$value$selection$settings$properties, "clay")
  expect_identical(run$value$selection$settings$k, c(clay = 40L))

  err <- expect_error(quiet_select(fx, k = 40, properties = c("clay", "oc")),
                      class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)), "oc: 30 measured rows, k = 40.", fixed = TRUE)

  ## Global draws nothing, so k skips nothing there
  g <- suppressWarnings(quiet_select(fx, k = 40, scope = "global"))
  expect_identical(g$selection$settings$properties, c("clay", "oc"))

  ## One measured row is counted in the singular, in the refusal and the warning
  one <- fx$pool
  one$data$analysis$oc[-which(!is.na(one$data$analysis$oc))[1]] <- NA_real_

  err <- expect_error(select_training(fx$targets, one, k = 2, properties = c("clay", "oc")),
                      class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)), "oc: 1 measured row, k = 2.", fixed = TRUE)

  w <- collect_warnings(select_training(fx$targets, one, k = 2), class = "horizons_warning_skipped")$warnings
  expect_length(w, 1L)
  expect_match(gsub("\\s+", " ", conditionMessage(w[[1]])), "oc: 1 measured row, k = 2.", fixed = TRUE)

})


test_that("a library none of whose responses can be drawn for is refused", {

  fx <- select_fixture(n_pool = 60)
  fx$pool$data$analysis$oc   <- NA_real_
  fx$pool$data$analysis$clay <- NA_real_

  local_mocked_bindings(build_similarity_space = function(...) stop("the space was built"))

  err <- expect_error(quiet_select(fx, k = 5), class = "horizons_error_input")
  expect_match(conditionMessage(err), "None of the library's responses can be drawn for", fixed = TRUE)
  expect_match(conditionMessage(err), "No measured rows: clay and oc", fixed = TRUE)

})


test_that("a library row flagged by an earlier step is left out of the space and the draw, with a line in the tree", {

  fx   <- select_fixture(n_pool = 60)
  base <- quiet_select(fx, k = 5, properties = "clay")
  hit  <- base$data$analysis$sample_id[1]

  ## Saved as a library file, so the space is cached
  path <- file.path(withr::local_tempdir(), "library.qs2")
  qs2::qs_save(with_flag(fx$pool, hit), path)
  cache <- withr::local_tempdir()
  withr::local_options(horizons.cache_dir = cache)

  txt <- utils::capture.output(
    run <- collect_warnings(select_training(fx$targets, path, k = 5, properties = "clay",
                                            control = control_horizons(verbose = TRUE)),
                            class = "horizons_warning_flagged")
  )
  out <- run$value

  ## Not drawn, not warned: the library's rows are its modeling data
  expect_false(hit %in% out$data$analysis$sample_id)
  expect_false(hit %in% out$selection$membership$pool_id)
  expect_length(run$warnings, 0L)
  expect_true(any(grepl("1 flagged row of the library left out (see .flag)", txt, fixed = TRUE)))

  ## The cached space was fit without it, and the next draw reads it
  space <- qs2::qs_read(list.files(cache, pattern = "\\.space-", full.names = TRUE))$space
  expect_identical(nrow(space$scores), 59L)
  expect_false(hit %in% rownames(space$scores))

  again <- suppressWarnings(select_training(fx$targets, path, k = 5, properties = "clay"))
  expect_true(again$selection$search$cache$hit)
  expect_identical(again$selection$membership, out$selection$membership)

})


test_that("a target flagged by an earlier step gets no training set, and is named in one flagged warning", {

  fx  <- select_fixture(n_pool = 60)
  ids <- fx$targets$data$analysis$sample_id
  bad <- ids[2]

  run <- collect_warnings(select_training(with_flag(fx$targets, bad), fx$pool, k = 5, properties = "clay"),
                          class = "horizons_warning_flagged")
  out <- run$value
  w   <- run$warnings

  expect_length(w, 1L)
  expect_match(gsub("\\s+", " ", conditionMessage(w[[1]])),
               "1 target flagged by an earlier step was left out, so no training set was drawn for it", fixed = TRUE)
  expect_identical(w[[1]]$log$ids[[1]], bad)

  expect_false(bad %in% out$selection$membership$target_id)
  expect_false(bad %in% out$selection$target_distances$target_id)

  ## The others are drawn as they are without it
  without <- suppressWarnings(select_training(subset_rows(fx$targets, ids[-2]), fx$pool, k = 5,
                                              properties = "clay"))
  expect_identical(out$selection$membership, without$selection$membership)
  expect_identical(out$data$analysis$sample_id, without$data$analysis$sample_id)

  ## One target left is still a matrix of one row, drawn for under its own id
  lone <- suppressWarnings(select_training(with_flag(fx$targets, ids[-3]), fx$pool, k = 5,
                                           properties = "clay"))
  expect_identical(unique(lone$selection$membership$target_id), ids[3])
  expect_identical(lone$selection$target_distances$target_id, ids[3])

  ## Past five, the ids are listed as predict()'s flagged warning lists them
  w <- collect_warnings(select_training(with_flag(fx$targets, ids[1:6]), fx$pool, k = 5, properties = "clay"),
                        class = "horizons_warning_flagged")$warnings

  expect_match(gsub("\\s+", " ", conditionMessage(w[[1]])),
               paste0(shown_ids(ids[1:6]), "."), fixed = TRUE)

})


test_that("every target flagged is refused before the library resolves, and every library row flagged once it has", {

  fx <- select_fixture(n_pool = 60)

  every_target <- with_flag(fx$targets, fx$targets$data$analysis$sample_id)

  with_mocked_bindings(
    {
      err <- expect_error(select_training(every_target, "kssl", k = 5), class = "horizons_error_input")
      expect_match(conditionMessage(err), "Every target was flagged by an earlier step", fixed = TRUE)
    },
    resolve_source = function(...) stop("the library was resolved")
  )

  every_row <- with_flag(fx$pool, fx$pool$data$analysis$sample_id)

  err <- expect_error(select_training(fx$targets, every_row, k = 5), class = "horizons_error_input")
  expect_match(err$findings, "Every row of `library` was flagged by an earlier step", fixed = TRUE)

})


test_that("scope = 'global' returns the eligible rows the similarity space holds", {

  fx   <- select_fixture(n_pool = 60)
  pool <- with_flag(fx$pool, c("P001", "P002"))

  out <- suppressWarnings(select_training(fx$targets, pool, k = 5, scope = "global"))

  expect_identical(out$data$n_rows, 58L)
  expect_false(any(c("P001", "P002") %in% out$data$analysis$sample_id))
  expect_identical(out$selection$eligible$n_eligible, 58L)

  ## The pool's identity is still the library's
  expect_identical(out$selection$pool$n_rows, 60L)

})


test_that("a PLS space with no more measured rows than ncomp is refused before it is built", {

  fx <- select_fixture(n_pool = 60)
  fx$pool$data$analysis$clay[-(1:3)] <- NA_real_

  local_mocked_bindings(build_similarity_space = function(...) stop("the space was built"))

  err <- expect_error(quiet_select(fx, k = 2, properties = "clay", space = "pls", ncomp = 3L),
                      class = "horizons_error_input")
  expect_match(conditionMessage(err),
               "A PLS similarity space of 3 components needs more measured rows of clay than that; the library has 3.",
               fixed = TRUE)

  ## One more measured row passes, and reaches the space
  fx$pool$data$analysis$clay[4] <- 10
  expect_error(quiet_select(fx, k = 2, properties = "clay", space = "pls", ncomp = 3L),
               "the space was built", fixed = TRUE)

})


test_that("a fixed cluster count above the targets is refused before the library resolves", {

  fx <- select_fixture(n_pool = 60)

  local_mocked_bindings(resolve_source = function(...) stop("the library resolved"))

  err <- expect_error(quiet_select(fx, k = 5, scope = "cluster", clusters = 9, cluster_min = 1),
                      class = "horizons_error_input")
  expect_match(conditionMessage(err), "`clusters` = 9 is more clusters than the 8 targets to draw for.",
               fixed = TRUE)

  ## A flagged target left out can bring the targets below the count
  targets <- with_flag(fx$targets, fx$targets$data$analysis$sample_id[8])

  err <- expect_error(suppressWarnings(select_training(targets, fx$pool, k = 5, scope = "cluster",
                                                       clusters = 8, cluster_min = 1)),
                      class = "horizons_error_input")
  expect_match(conditionMessage(err), "than the 7 targets to draw for", fixed = TRUE)
  expect_match(conditionMessage(err), "1 target flagged by an earlier step is not counted", fixed = TRUE)

})


test_that("the record carries settings, reconciliation, pool identity and distances", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10)

  s <- out$selection
  expect_identical(s$settings$scope,  "batch")
  expect_identical(s$settings$metric, "euclidean")
  expect_identical(s$settings$space,  "pca")
  expect_true(s$settings$ncomp_retained >= 1L)
  expect_identical(s$reconciliation$operation, "subset")
  expect_identical(s$reconciliation$n_shared, length(fx$target_wn))
  expect_identical(s$reconciliation$shared_range, c(600, 4000))
  expect_identical(s$reconciliation$target_only, numeric(0))
  expect_identical(s$pool$n_rows, 100L)
  expect_match(s$pool$id_hash, "^[0-9a-f]+$")
  expect_named(s$target_distances, c("target_id", "property", "space", "nearest", "mean_k"))
  expect_identical(nrow(s$target_distances), 16L)
  expect_true(all(s$target_distances$space == "all"))
  expect_s3_class(s$timestamp, "POSIXct")

})


test_that("targets read from a data frame are recorded as one, and targets no spectra() call made have no source", {

  fx <- select_fixture(n_pool = 60)

  ## The fixture reads both from data frames: the note names no path
  expect_identical(fx$targets$log$ids[[1]], character(0))
  expect_identical(quiet_select(fx, k = 5)$selection$targets$source, "data frame")

  ## A log without a spectra() note gives none, which summary() reads as
  ## unknown
  fx$targets$log <- new_log()
  out <- quiet_select(fx, k = 5)
  expect_null(out$selection$targets$source)
  expect_identical(describe_selection(out$selection)$target_source, "unknown")

})


test_that("the targets' source is read from their last spectra() note", {

  fx <- select_fixture(n_pool = 60)

  ## An earlier read ahead of the targets' own
  earlier         <- fx$targets$log[1, ]
  earlier$ids     <- list("earlier.csv")
  fx$targets$log  <- dplyr::bind_rows(earlier, fx$targets$log)
  fx$targets$log$ids[[2]] <- "batch_07.csv"

  expect_identical(quiet_select(fx, k = 5)$selection$targets$source, "batch_07.csv")

})


test_that("the record carries the targets' source, size and id hash", {

  ## The source is the paths the targets' spectra() note names, not the
  ## library's, whose log the training set carries
  fx <- select_fixture(n_pool = 60)
  fx$targets$log$ids[[1]] <- "batch_07.csv"
  fx$pool$log$ids[[1]]    <- "library.csv"

  out <- quiet_select(fx, k = 5)

  ## Hashed the way selection$pool$id_hash is: ids in radix order, so
  ## neither row order nor the session's collation locale changes it.
  ids <- fx$targets$data$analysis$sample_id
  rec <- out$selection$targets

  expect_named(rec, c("source", "n_rows", "id_hash"))
  expect_identical(rec$source,  "batch_07.csv")
  expect_identical(out$log$ids[[1]], "library.csv")
  expect_identical(rec$n_rows,  8L)
  expect_identical(rec$id_hash, digest::digest(sort(ids, method = "radix")))

  reordered <- select_training(subset_rows(fx$targets, rev(ids)), fx$pool, k = 5)

  expect_identical(reordered$selection$targets$id_hash, rec$id_hash)

  ## It describes the draw, so rows leaving afterwards leave it alone; the
  ## object's log stays the library's.
  kept <- subset_rows(out, out$data$analysis$sample_id[-1])

  expect_identical(kept$selection$targets, rec)
  expect_identical(kept$log, out$log)

})


test_that("the id hashes are the same whatever the session's serialization version", {

  ## In this session, where the option is set, rather than a process of its
  ## own, which does not carry it
  fx <- select_fixture(n_pool = 60)

  out <- withr::with_options(list(serializeVersion = 3L),
                             quiet_select(fx, k = 5, control = control_horizons(isolate = FALSE)))

  expect_identical(out$selection$targets$id_hash,
                   digest::digest(sort(fx$targets$data$analysis$sample_id, method = "radix"), serializeVersion = 2L))
  expect_identical(out$selection$pool$id_hash,
                   digest::digest(sort(fx$pool$data$analysis$sample_id, method = "radix"), serializeVersion = 2L))

})

test_that("the id hashes take radix order under a collation that orders case otherwise", {

  fx  <- select_fixture(n_pool = 60)
  ids <- fx$targets$data$analysis$sample_id

  mixed <- fx
  lower_every_other <- function(x) ifelse(seq_along(x) %% 2 == 0, tolower(x), x)
  mixed$targets$data$analysis$sample_id <- lower_every_other(ids)
  mixed$pool$data$analysis$sample_id    <- lower_every_other(fx$pool$data$analysis$sample_id)

  t_ids <- mixed$targets$data$analysis$sample_id
  p_ids <- mixed$pool$data$analysis$sample_id

  suppressWarnings(withr::local_collate("en_US.UTF-8"))
  skip_if(identical(sort(c(t_ids, p_ids)), sort(c(t_ids, p_ids), method = "radix")),
          "no locale here that collates case apart from radix order")

  hashed <- quiet_select(mixed, k = 5)

  expect_identical(hashed$selection$targets$id_hash, digest::digest(sort(t_ids, method = "radix")))
  expect_identical(hashed$selection$pool$id_hash, digest::digest(sort(p_ids, method = "radix")))

})


## The training set is the library's own columns at the wavenumbers the
## targets share (#236), and its standardization record describes those
## columns (#90). The fixture already sits on the two lattices, so
## standardize() records each grid without re-interpolating.

test_that("targets on a coarser grid get the library's own values there, and the record says step 8 (#236, #90)", {

  fx <- select_fixture(n_pool = 100)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4, trim = c(600, 4000))
    targets <- standardize(fx$targets, resample = 8, trim = c(600, 4000))
  })

  out <- select_training(targets, pool, k = 10)
  rec <- out$data$standardization
  wn  <- axis_matrix(out)$wavenumbers

  ## Every target column is shared, so nothing is warned and none is missing
  expect_identical(out$selection$reconciliation$operation, "subset")
  expect_identical(out$selection$reconciliation$n_shared, 426L)
  expect_identical(out$selection$reconciliation$target_only, numeric(0))

  ## The library's own values at the targets' wavenumbers, not a spline's
  pred <- function(x) x$data$role_map$variable[x$data$role_map$role == "predictor"]
  expect_identical(pred(out), pred(targets))
  expect_identical(axis_matrix(out)$matrix,
                   axis_matrix(subset_rows(pool, out$data$analysis$sample_id))$matrix[, match(pred(out), pred(pool))])

  ## The recorded step is the axis's spacing, the targets' 8, not the pool's 4
  expect_equal(rec$grid$step, stats::median(abs(diff(wn))))
  expect_equal(rec$grid$step, 8)
  expect_identical(rec$grid, targets$data$standardization$grid)
  expect_identical(rec$grid$n, length(wn))
  expect_equal(rec$wavelength_range, range(wn))

  ## So axis_spacing_cm()'s fallback agrees with the axis it reads first
  expect_equal(rec$grid$step, axis_spacing_cm(out))

  ## Nothing was moved, so there is no record of a move
  expect_false("reconciliation" %in% names(rec))

  ## The record keeps the pool's hull, and the standardize() arguments that
  ## produced the values are the pool's note, at the head of the training
  ## set's log
  expect_identical(rec$baseline, FALSE)
  expect_identical(out$log[seq_len(nrow(pool$log)), ], pool$log)
  expect_match(pool$log$message[nrow(pool$log)],
               "`resample = 4, trim = c(600, 4000), remove_water = FALSE, baseline = FALSE`",
               fixed = TRUE)

})


test_that("a pool already on the targets' grid keeps its standardization record (#90)", {

  fx <- select_fixture(n_pool = 100)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 8, trim = c(600, 4000))
    targets <- standardize(fx$targets, resample = 8, trim = c(600, 4000))
  })

  out <- select_training(targets, pool, k = 10)

  expect_identical(out$selection$reconciliation$operation, "none")
  expect_identical(out$data$standardization, pool$data$standardization)

})


test_that("the record describes the columns returned whatever the targets' record, and an unstandardized pool gives none (#90)", {

  fx <- select_fixture(n_pool = 100)

  ## The targets' axis is the 8 cm-1 lattice, but resample = NULL records no
  ## grid for it. The columns returned are the library's at those
  ## wavenumbers, evenly spaced on a library that had a grid, so the record
  ## gives them one.
  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4,    trim = c(600, 4000))
    targets <- standardize(fx$targets, resample = NULL, trim = c(600, 4000))
  })

  rec <- select_training(targets, pool, k = 10)$data$standardization

  expect_null(targets$data$standardization$grid)
  expect_identical(rec$grid, list(min = 600, max = 4000, step = 8, n = 426L))
  expect_identical(rec$grid$n, fx$targets$data$n_predictors)

  ## A pool standardize() never saw is not marked standardized, and the
  ## training set keeps the key the constructor declares
  plain <- quiet_select(fx, k = 10)
  expect_null(plain$data$standardization)
  expect_true("standardization" %in% names(plain$data))

})


test_that("targets on an instrument's own axis share no column and are refused, naming the standardize() call (#236)", {

  fx <- select_fixture(n_pool = 100)

  ## Off-grid, 599.7431 + 1.928571 k: on no canonical grid, and no column
  ## named as the pool's 4 cm-1 grid names them
  offgrid_wn <- rev(599.7431 + 1.928571 * (0:1762))

  set.seed(3)
  m <- rbind(gaussian_family(4, offgrid_wn, centres = c(3400, 2920, 1630, 1030)),
             gaussian_family(4, offgrid_wn, centres = c(3620, 2515, 1420, 870)))
  colnames(m) <- paste0("wn_", offgrid_wn)

  tbl <- dplyr::bind_cols(tibble::tibble(sample_id = sprintf("M%02d", 1:8)),
                          tibble::as_tibble(m))

  ## resample = NULL and trim = NULL keep the instrument's axis as it came
  utils::capture.output({
    pool    <- standardize(fx$pool, resample = 4, trim = c(600, 4000))
    targets <- standardize(spectra(tbl), resample = NULL, trim = NULL)
  })

  err <- expect_error(select_training(targets, pool, k = 10), class = "horizons_error_input")
  expect_identical(rlang::call_name(err$call), "select_training")

  ## Standardized already, so the remedy carries force = TRUE
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               "standardize(x, resample = 4, trim = c(600, 4000), force = TRUE)", fixed = TRUE)

  expect_snapshot(select_training(targets, pool, k = 10), error = TRUE)

})


test_that("targets on an instrument's own axis that share a few columns by coincidence are refused (#236)", {

  ## 599.74 + 1.93 k shares four column names with the pool's 4 cm-1 grid
  ## (1144, 1916, 2688 and 3460), which without the alignment rule would be a
  ## training set of four columns behind a coverage warning
  fx <- select_fixture(n_pool = 60)

  coincident <- rev(599.74 + 1.93 * (0:1761))
  set.seed(3)
  m <- gaussian_family(4, coincident, centres = c(3400, 2920, 1630, 1030))
  colnames(m) <- paste0("wn_", coincident)
  utils::capture.output(targets <- spectra(dplyr::bind_cols(tibble::tibble(sample_id = sprintf("C%02d", 1:4)),
                                                            tibble::as_tibble(m))))

  expect_length(intersect(colnames(m), fx$pool$data$role_map$variable), 4L)

  err <- expect_error(select_training(targets, fx$pool, k = 5), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(msg, "`x`'s wavenumbers are not on a grid aligned with `library`'s", fixed = TRUE)
  expect_match(msg, "4 of the targets' 1761 columns inside the library's range coincide", fixed = TRUE)

})


test_that("the grid door's remedy asks for the library's baseline, so following it passes (#236, #107)", {

  ## A hull-corrected library, and targets on an instrument's axis spanning
  ## it: the call that puts them on its grid has to correct them too, or it
  ## leads to the standardization door
  fx <- select_fixture(n_pool = 60)
  utils::capture.output(pool <- standardize(fx$pool, resample = 4, baseline = TRUE))
  targets <- make_axis_object(rev(598.1 + 1.93 * (0:1764)), n = 4L, prefix = "I")

  err <- expect_error(select_training(targets, pool, k = 5), class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               "`standardize(x, resample = 4, trim = c(600, 4000), baseline = TRUE)`", fixed = TRUE)

  utils::capture.output(on_grid <- standardize(targets, resample = 4, trim = c(600, 4000), baseline = TRUE))
  expect_s3_class(select_training(on_grid, pool, k = 5), "horizons_data")

})


test_that("a library on an instrument's own axis is the side named in the remedy (#236)", {

  ## No change to the targets can put them on a grid the library is not on,
  ## so the refusal names the library's call: on the targets' 4 cm-1 step
  ## when they have one, and both sides' when neither has
  library <- make_axis_object(rev(599.7431 + 1.928571 * (0:1762)), n = 40L, prefix = "L", clay = TRUE)
  utils::capture.output(targets <- standardize(make_axis_object(seq(4000, 600, by = -4), n = 4L, prefix = "T"),
                                               resample = 4))

  err <- expect_error(select_training(targets, library, k = 5), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_match(msg, "The library is on no grid of its own", fixed = TRUE)
  expect_match(msg, "Put it on one: `standardize(library, resample = 4, trim = c(600, 3996))`", fixed = TRUE)
  expect_false(grepl("standardize(x,", msg, fixed = TRUE))

  ## Following it is accepted
  utils::capture.output(library_on <- standardize(library, resample = 4, trim = c(600, 3996)))
  expect_s3_class(suppressWarnings(select_training(targets, library_on, k = 5)), "horizons_data")

  ## Neither on a grid: both calls, on a common whole-number step
  off <- make_axis_object(rev(599.74 + 1.93 * (0:1761)), n = 4L, prefix = "O")
  err <- expect_error(select_training(off, library, k = 5), class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               "Put it and the targets on one: `standardize(library, resample = 2, trim = c(600, 3996))` and `standardize(x, resample = 2, trim = c(600, 3996))`",
               fixed = TRUE)

})


test_that("targets finer than the library get its own columns, with one coverage warning naming the rest (#236)", {

  fx      <- select_fixture(n_pool = 60)
  targets <- make_axis_object(seq(4000, 600, by = -2), n = 4L, prefix = "F")

  w <- expect_warning(out <- select_training(targets, fx$pool, k = 5, properties = "clay"),
                      class = "horizons_warning_coverage")

  pred <- function(x) x$data$role_map$variable[x$data$role_map$role == "predictor"]

  ## The pool's whole axis comes back, as it was: nothing interpolated up
  expect_identical(pred(out), pred(fx$pool))
  expect_identical(out$selection$reconciliation$operation, "none")
  expect_identical(axis_matrix(out)$matrix,
                   axis_matrix(subset_rows(fx$pool, out$data$analysis$sample_id))$matrix)

  ## The 850 target columns between the pool's are named, in the record and
  ## on the log row the warning carries
  only <- setdiff(pred(targets), pred(fx$pool))
  expect_length(only, 850L)
  expect_identical(out$selection$reconciliation$target_only, as.numeric(sub("^wn_", "", only)))

  msg <- gsub("\\s+", " ", conditionMessage(w))
  expect_match(msg, "850 of the targets' 1701 wavenumber columns are not in the library", fixed = TRUE)
  expect_match(msg, "850 fall between the library's columns, which are 4 cm-1 apart", fixed = TRUE)
  expect_false(grepl("outside", msg))
  expect_identical(w$log$ids[[1]], only)
  expect_identical(w$log$n, 850L)

})


test_that("targets wider than the library get the columns they share, with the rest named (#236)", {

  ## 4096 to 504 at 8 cm-1 against a pool at 600 to 4000: twelve columns past
  ## each end, which was a refusal
  fx <- select_fixture(n_pool = 60, target_range = c(4096, 504))

  w <- expect_warning(out <- select_training(fx$targets, fx$pool, k = 5, properties = "clay"),
                      class = "horizons_warning_coverage")

  wn <- axis_matrix(out)$wavenumbers
  expect_identical(range(wn), c(600, 4000))
  expect_identical(wn, seq(4000, 600, by = -8))
  expect_identical(sort(out$selection$reconciliation$target_only),
                   sort(c(seq(4096, 4008, by = -8), seq(592, 504, by = -8))))

  msg <- gsub("\\s+", " ", conditionMessage(w))
  expect_match(msg, "24 of the targets' 450 wavenumber columns are not in the library", fixed = TRUE)
  expect_match(msg, "24 lie outside the library's 600 to 4000 cm-1", fixed = TRUE)

})


test_that("targets on an offset step get the columns both grids share, at their common step (#236)", {

  ## Targets at 6 cm-1 against a pool at 4: they share every 12 cm-1
  fx <- select_fixture(n_pool = 60)

  utils::capture.output(pool <- standardize(fx$pool, resample = 4, trim = c(600, 4000)))
  targets <- make_axis_object(seq(3996, 600, by = -6), n = 4L, prefix = "S")

  w <- expect_warning(out <- select_training(targets, pool, k = 5, properties = "clay"),
                      class = "horizons_warning_coverage")

  wn <- axis_matrix(out)$wavenumbers
  expect_identical(wn, seq(3996, 600, by = -12))

  rec <- out$data$standardization
  expect_identical(rec$grid, list(min = 600, max = 3996, step = 12, n = length(wn)))
  expect_match(out$log$message[nrow(pool$log)], "`resample = 4", fixed = TRUE)
  expect_match(gsub("\\s+", " ", conditionMessage(w)),
               "standardize the targets at a multiple of 4 cm-1 to share every column", fixed = TRUE)

})


## Standardized alike (#107): the training set is the library's spectra as
## standardize() left them, so a hull on one side only, or hulls fitted over
## different ranges, is refused before any work.

test_that("a baseline on one side only is refused, either way round (#107)", {

  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool_hull    <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    pool_plain   <- standardize(fx$pool,    resample = 4)
    target_hull  <- standardize(fx$targets, resample = 8, baseline = TRUE)
    target_plain <- standardize(fx$targets, resample = 8)
  })

  ## The library corrected, the targets not
  err <- expect_error(select_training(target_plain, pool_hull, k = 5), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(msg, "were standardized differently", fixed = TRUE)
  expect_match(msg, "The library was baseline-corrected", fixed = TRUE)
  expect_match(msg, "standardize(x, resample = 8, trim = c(600, 4000), baseline = TRUE, force = TRUE)", fixed = TRUE)
  ## The library-side remedy starts from spectra(): standardizing the corrected
  ## library again would record no baseline over values that still carry it.
  ## It keeps the library's step, which resample's default would change.
  expect_match(msg, "Or standardize the library from `spectra()` without `baseline`, `standardize(library, resample = 4, trim = c(600, 4000))`; a hull already subtracted cannot be put back", fixed = TRUE)

  ## The targets corrected, the library not
  err <- expect_error(select_training(target_hull, pool_plain, k = 5), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_match(msg, "The targets were baseline-corrected", fixed = TRUE)
  expect_match(msg, "a hull already subtracted cannot be put back", fixed = TRUE)
  expect_match(msg, "`standardize(library, resample = 4, trim = c(600, 4000), baseline = TRUE, force = TRUE)`", fixed = TRUE)

  ## Corrected on both sides over the same range, or on neither, runs
  expect_s3_class(select_training(target_hull, pool_hull, k = 5), "horizons_data")
  expect_s3_class(select_training(target_plain, pool_plain, k = 5), "horizons_data")

})


test_that("a side never standardized counts as not baseline-corrected (#107)", {

  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool_hull   <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    target_hull <- standardize(fx$targets, resample = 8, baseline = TRUE)
  })

  expect_null(fx$pool$data$standardization)
  expect_null(fx$targets$data$standardization)

  expect_error(select_training(target_hull, fx$pool, k = 5),
               "The targets were baseline-corrected", class = "horizons_error_input")
  expect_error(select_training(fx$targets, pool_hull, k = 5),
               "The library was baseline-corrected", class = "horizons_error_input")

  ## Unstandardized targets need no force = TRUE to be corrected
  err <- expect_error(select_training(fx$targets, pool_hull, k = 5), class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               "standardize(x, resample = 8, trim = c(600, 4000), baseline = TRUE)`", fixed = TRUE)

})


test_that("hulls fitted over ranges an end apart by a step or more are refused (#107)", {

  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    trimmed <- standardize(fx$targets, resample = 8, trim = c(1000, 3000), baseline = TRUE)
    one_off <- standardize(fx$targets, resample = 8, trim = c(608, 4000),  baseline = TRUE)
  })

  err <- expect_error(select_training(trimmed, pool, k = 5), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_match(msg, "the library's hull over 600 to 4000 cm-1 and the targets' over 1000 to 3000 cm-1", fixed = TRUE)
  expect_snapshot(select_training(trimmed, pool, k = 5), error = TRUE)

  ## One end off by the coarser grid's step, 8 cm-1, is a different hull
  expect_error(select_training(one_off, pool, k = 5),
               "hulls are pinned at different ends", class = "horizons_error_input")

})


test_that("hulls over ranges an end apart by less than the coarser step pass (#107)", {

  ## A 6 cm-1 grid over 600 to 4000 ends at 3996: 4 cm-1 short of the 4 cm-1
  ## library's end, under the coarser 6 cm-1 step, so it is the same hull as
  ## close as the two grids land. It shares every 12 cm-1, so it warns.
  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    targets <- standardize(fx$targets, resample = 6, baseline = TRUE)
  })

  expect_identical(targets$data$standardization$wavelength_range, c(600, 3996))

  expect_warning(out <- select_training(targets, pool, k = 5), class = "horizons_warning_coverage")
  expect_s3_class(out, "horizons_data")

})


test_that("hulls over different ranges name the range both reach, which a library file can meet too (#107)", {

  ## Targets from an instrument whose axis stops at 601.67 and 3998.47,
  ## standardized exactly as the 600 to 4000 library was: the grid points
  ## 600 and 4000 lie outside their data, so their hull runs 604 to 3996.
  ## Asking them to match the library's 600 to 4000 cannot be met; fitting
  ## the library's hull over the range both reach can.
  fx <- select_fixture(n_pool = 120)

  tm     <- axis_matrix(fx$targets)
  raw_wn <- round(rev(599.74 + 1.93 * (0:1761)), 2)
  raw_wn <- raw_wn[raw_wn >= 600 & raw_wn <= 4000]
  rs     <- resample_spectra(tm$matrix, tm$wavenumbers, new_wav = raw_wn)
  m      <- rs$matrix
  colnames(m) <- paste0("wn_", rs$wavelengths)

  utils::capture.output({
    raw     <- spectra(dplyr::bind_cols(tibble::tibble(sample_id = rownames(tm$matrix)), tibble::as_tibble(m)))
    targets <- suppressWarnings(standardize(raw, resample = 4, trim = c(600, 4000), baseline = TRUE))
    pool    <- standardize(fx$pool, resample = 4, trim = c(600, 4000), baseline = TRUE)
  })

  expect_identical(targets$data$standardization$wavelength_range, c(604, 3996))

  err <- expect_error(select_training(targets, pool, k = 10, properties = "clay"), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_match(msg, "Fit both hulls over the range both reach, 604 to 3996 cm-1", fixed = TRUE)
  expect_match(msg, "the library with `standardize(library, resample = 4, trim = c(604, 3996), baseline = TRUE)`", fixed = TRUE)

  ## The targets already fit theirs there, so they are not asked to move
  expect_false(grepl("the targets with", msg, fixed = TRUE))

  ## A library file is the user's to standardize again, so it is offered the
  ## same remedy
  path <- file.path(withr::local_tempdir(), "library.qs2")
  qs2::qs_save(pool, path)
  err <- expect_error(select_training(targets, path, k = 10, properties = "clay"), class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)), "the library with `standardize(library, resample = 4", fixed = TRUE)

  ## Following it from spectra() is accepted
  utils::capture.output(pool_both <- standardize(fx$pool, resample = 4, trim = c(604, 3996), baseline = TRUE))
  expect_s3_class(select_training(targets, pool_both, k = 10, properties = "clay"), "horizons_data")

  ## The library's hull inside the targets' at both ends: the range both
  ## reach is the library's, so only the targets are asked to move
  utils::capture.output({
    pool_short <- standardize(fx$pool,    resample = 4, trim = c(1000, 3000), baseline = TRUE)
    wide       <- standardize(fx$targets, resample = 8, baseline = TRUE)
  })

  err <- expect_error(select_training(wide, pool_short, k = 10, properties = "clay"), class = "horizons_error_input")
  msg <- gsub("\\s+", " ", conditionMessage(err))

  expect_match(msg, "Fit both hulls over the range both reach, 1000 to 3000 cm-1", fixed = TRUE)
  expect_match(msg, "the targets with `standardize(x, resample = 8, trim = c(1000, 3000), baseline = TRUE)`", fixed = TRUE)
  expect_false(grepl("the library with", msg, fixed = TRUE))

})


test_that("a hull carried through standardize(force = TRUE) is compared over the range it was fitted (#107)", {

  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    targets <- standardize(fx$targets, resample = 8, trim = c(1000, 3000), baseline = TRUE)
    ## Trimmed further without a new hull: still the 1000 to 3000 hull
    forced  <- standardize(targets, resample = 8, trim = c(1200, 2800), force = TRUE)
    ## Hulled over the library's range, then trimmed: still the library's hull
    same    <- standardize(fx$targets, resample = 8, baseline = TRUE)
    same    <- standardize(same, resample = 8, trim = c(1000, 3000), force = TRUE)
  })

  err <- expect_error(select_training(forced, pool, k = 5), class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               "the library's hull over 600 to 4000 cm-1 and the targets' over 1000 to 3000 cm-1", fixed = TRUE)

  expect_identical(same$data$standardization$wavelength_range, c(1000, 3000))
  expect_s3_class(suppressWarnings(select_training(same, pool, k = 5)), "horizons_data")

  ## The same on the library's side: hulled over 600 to 4000, then trimmed,
  ## it still matches targets hulled over 600 to 4000, whose columns past
  ## its axis are reported, not refused
  utils::capture.output({
    cut_pool <- standardize(pool, resample = 4, trim = c(1000, 3000), force = TRUE)
    full     <- standardize(fx$targets, resample = 8, baseline = TRUE)
  })

  expect_identical(cut_pool$data$standardization$wavelength_range, c(1000, 3000))
  expect_warning(out <- select_training(full, cut_pool, k = 5), class = "horizons_warning_coverage")
  expect_s3_class(out, "horizons_data")

})


test_that("a hull-corrected record without its range is refused at the door, never passed unchecked (#107, #212)", {

  fx <- select_fixture(n_pool = 60)

  utils::capture.output({
    pool    <- standardize(fx$pool,    resample = 4, baseline = TRUE)
    targets <- standardize(fx$targets, resample = 8, trim = c(1000, 3000), baseline = TRUE)
  })

  finding <- "data$standardization records a convex-hull baseline but no baseline_range (two numbers)"

  ## The record edited by hand, on either side
  no_range <- targets
  no_range$data$standardization$baseline_range <- NULL
  err <- expect_error(select_training(no_range, pool, k = 5), class = "horizons_error_validation")
  expect_true(any(grepl(finding, err$findings, fixed = TRUE)))
  expect_match(gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))),
               "rebuild it with the verbs that wrote it", fixed = TRUE)

  no_range <- pool
  no_range$data$standardization$baseline_range <- NULL
  err <- expect_error(select_training(targets, no_range, k = 5), class = "horizons_error_validation")
  expect_true(any(grepl(finding, err$findings, fixed = TRUE)))

})


test_that("the record carries the SG window in cm-1 and the space's floor", {

  fx  <- select_fixture(n_pool = 100)
  out <- suppressWarnings(quiet_select(fx, k = 10))

  s <- out$selection$settings

  ## window is a width in cm-1 and becomes the nearest odd point count on
  ## the grid the space is built on, the library's. The fixture's pool is on
  ## a 4 cm-1 grid (its targets on 8), where 40 cm-1 is 11 points exactly.
  expect_equal(s$window, SELECT_SG_WINDOW_CM)
  expect_identical(s$window_points, 11L)
  expect_equal(s$window_cm, (11 - 1) * out$selection$search$library_grid$resolution)
  expect_equal(s$window_cm, 40)

  ## derivative = 0 means no filter and so no width
  flat <- suppressWarnings(quiet_select(fx, k = 10, derivative = 0L))
  expect_identical(flat$selection$settings$window_cm, NA_real_)
  expect_identical(flat$selection$settings$window_points, NA_integer_)

  ## The similarity space's noise floor, as applied
  expect_equal(s$sdev_floor, SELECT_SDEV_FLOOR)
  expect_true(s$ncomp_retained <= s$ncomp_variance)
  ## The decay is recorded over the variance rule's set, not the floored one,
  ## so the record can be asked what the floor cut
  expect_length(s$sdev_ratio, s$ncomp_variance)
  expect_true(all(s$sdev_ratio[seq_len(s$ncomp_retained)] >= SELECT_SDEV_FLOOR))
  expect_true(all(s$sdev_ratio[-seq_len(s$ncomp_retained)] < SELECT_SDEV_FLOOR))

  ## And it is a lever, not a constant
  off <- suppressWarnings(quiet_select(fx, k = 10, sdev_floor = 0))
  expect_equal(off$selection$settings$sdev_floor, 0)
  expect_gt(off$selection$settings$ncomp_retained, s$ncomp_retained)

  expect_error(quiet_select(fx, k = 10, sdev_floor = 1),   regexp = "`sdev_floor` must be",
               fixed = TRUE, class = "horizons_error_input")
  expect_error(quiet_select(fx, k = 10, sdev_floor = -0.1), regexp = "`sdev_floor` must be",
               fixed = TRUE, class = "horizons_error_input")

})


test_that("a PLS space records, prints and warns, whatever verbose is, that it selected on the pool's own responses", {

  fx <- select_fixture(n_pool = 100)

  ## Raised quiet or not, an input warning carrying its row, which names the
  ## property
  for (verbose in c(FALSE, TRUE)) {

    txt <- utils::capture.output(
      w <- expect_warning(
        out <- select_training(fx$targets, fx$pool, k = 10, properties = "clay", space = "pls", ncomp = 3L,
                               control = control_horizons(verbose = verbose)),
        class = "horizons_warning_input"
      )
    )

    expect_match(conditionMessage(w), "so the draw chose the training set's rows by their own measured clay", fixed = TRUE)
    expect_match(conditionMessage(w), "Score it against measured targets", fixed = TRUE)
    expect_identical(w$log$topic, "input")
    expect_identical(w$log$ids[[1]], "clay")
    expect_identical(any(grepl("optimistic", txt)), verbose)

  }

  note <- out$selection$settings$space_note
  expect_true(is.character(note))
  expect_match(note, "optimistic")
  expect_match(note, "clay")

  ## A PCA run carries no such note, and raises no such warning
  expect_no_warning(pca <- quiet_select(fx, k = 10, properties = "clay"), class = "horizons_warning_input")
  expect_null(pca$selection$settings$space_note)

})


test_that("a PLS space warns only where it chooses the rows: every drawing scope, and not global, which keeps every row", {

  fx  <- select_fixture(n_pool = 100)
  pls <- function(scope, verbose = FALSE) {
    select_training(fx$targets, fx$pool, k = 10, properties = "clay", space = "pls", ncomp = 3L,
                    scope = scope, cluster_min = 2, seed = 307,
                    control = control_horizons(verbose = verbose))
  }

  for (scope in c("batch", "cluster", "sample")) {

    suppressWarnings(expect_warning(out <- pls(scope), "by their own measured clay",
                                    fixed = TRUE, class = "horizons_warning_input"))
    expect_match(out$selection$settings$space_note, "optimistic", fixed = TRUE)

  }

  ## Under global the space reaches the twin report and the target distances,
  ## never the rows: the set is a PCA space's, row for row, so there is no
  ## input warning, no note on the record, and none in the tree
  input <- list()
  txt   <- utils::capture.output(
    global <- withCallingHandlers(pls("global", verbose = TRUE), warning = function(w) {
      if (inherits(w, "horizons_warning_input")) input[[length(input) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
  )

  expect_length(input, 0L)
  expect_null(global$selection$settings$space_note)
  expect_false(any(grepl("optimistic", txt, fixed = TRUE)))
  expect_false(any(grepl("own measured", global$log$message, fixed = TRUE)))

  pca <- suppressWarnings(quiet_select(fx, k = 10, properties = "clay", scope = "global", seed = 307))
  expect_identical(global$data$analysis$sample_id, pca$data$analysis$sample_id)
  expect_identical(global$selection$settings$space, "pls")

})


test_that("a drawn set says once, in its tree and on its log, that a model evaluated on it is scored on library rows, not the targets", {

  fx   <- select_fixture(n_pool = 60)
  said <- "A model evaluated on this training set is scored on library rows drawn near the targets, not on the targets"

  txt <- utils::capture.output(
    out <- select_training(fx$targets, fx$pool, k = 5, properties = "clay",
                           control = control_horizons(verbose = TRUE))
  )

  notes <- out$log[out$log$verb == "select_training" & out$log$type == "note", ]

  expect_length(grep(said, txt, fixed = TRUE), 1L)
  expect_identical(sum(grepl(said, notes$message, fixed = TRUE)), 1L)
  expect_match(notes$message[grepl(said, notes$message, fixed = TRUE)],
               "only measured targets show how well it predicts them.", fixed = TRUE)

  ## Quiet, the log still says it; under global the rows are the library's
  quiet  <- quiet_select(fx, k = 5, properties = "clay")
  global <- suppressWarnings(quiet_select(fx, k = 5, properties = "clay", scope = "global"))

  expect_identical(sum(grepl(said, quiet$log$message, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("is scored on the library's rows, not on the targets", global$log$message, fixed = TRUE)), 1L)

})


test_that("the return validates and runs through the ordinary chain, and predicts targets with columns it lacks", {

  skip_unless_slow_tier()
  skip_on_cran()

  ## Targets 4096 to 504 cm-1 against a pool at 600 to 4000: the training
  ## set has the 426 columns they share, and the targets carry 24 more,
  ## which predict() must leave alone (#236)
  fx <- select_fixture(n_pool = 300, target_range = c(4096, 504))

  ## The draw's seed is the one evaluate() takes below
  expect_warning(out <- quiet_select(fx, k = 30, properties = "clay", seed = 307),
                 class = "horizons_warning_coverage")

  expect_no_error(validate_horizons_data(out))

  ## A small tuning budget: the chain is under test, not the search.
  utils::capture.output({
    cfg <- configure(out, outcome = "clay", models = "rf", cv_folds = 3L,
                     grid_size = 2L, bayesian_iter = 0L, final_bayesian_iter = 0L)
    cfg <- validate(cfg)
  })

  expect_s3_class(cfg, "horizons_data")
  expect_true(any(cfg$data$role_map$role == "outcome"))

  ## prune = FALSE keeps the chain independent of the pruning rule. With no
  ## Bayesian stage nothing is pruned today, but the chain is what is under
  ## test, so it shouldn't start depending on that.
  ev <- suppressWarnings(evaluate(cfg, prune = FALSE))
  expect_s3_class(ev, "horizons_eval")
  expect_true(nrow(ev$evaluation$results) >= 1L)
  expect_true(any(ev$evaluation$results$status == "success"))

  ## The targets carry none of the provenance columns (.drawn_by,
  ## .min_distance, .group) the training set does. predict() must not
  ## require them: the recipe's meta role is not baked (2026-09-21).
  ## The drawn set leaves 29 calibration rows, so the floor is lowered for the
  ## applicability domain to run
  f <- suppressWarnings(fit(ev, n_best = 1L, compute_uq = FALSE, compute_ad = TRUE,
                            control = control_horizons(min_calib_rows = 20L)))
  expect_s3_class(f, "horizons_fit")
  expect_identical(f$models$results$status, "success")
  expect_false(any(c(".drawn_by", ".min_distance", ".group") %in% names(fx$targets$data$analysis)))

  ## The applicability domain ran, so its bake and distance meet the
  ## targets' extra columns too
  expect_false(is.null(f$models$ad[[f$models$best_config]]))
  extra <- setdiff(names(fx$targets$data$analysis), f$models$predictor_schema)
  expect_length(setdiff(extra, "sample_id"), 24L)

  p <- predict(f, fx$targets, interval = FALSE)
  expect_identical(nrow(p), fx$targets$data$n_rows)
  expect_true(all(is.finite(p$.pred)))
  expect_true(all(is.finite(p$.ad_distance)))

})


## =============================================================================
## scope = "cluster"
## =============================================================================

test_that("scope = 'cluster' yields one group per target cluster", {

  fx  <- select_fixture(n_pool = 100)
  out <- quiet_select(fx, k = 10, scope = "cluster", cluster_min = 2, seed = 307)

  g <- out$selection$groups
  expect_identical(nrow(g), 2L)
  expect_identical(sum(g$n_targets), 8L)

  ## Clusters follow the families
  cl  <- out$selection$clustering$assignment
  fam <- fx$family_of_target[names(cl)]
  expect_identical(length(unique(paste(fam, cl))), 2L)

  ## Every group's rows are the union of its targets' neighborhoods
  m <- out$selection$membership
  for (i in seq_len(nrow(g))) {
    expect_setequal(g$pool_ids[[i]], unique(m$pool_id[m$target_id %in% g$target_ids[[i]]]))
  }

  ## .group is populated and the return is still the union, rows once
  expect_true(all(out$data$analysis$.group %in% 1:2))
  expect_false(any(duplicated(out$data$analysis$sample_id)))
  expect_setequal(out$data$analysis$sample_id, unique(m$pool_id))

})


test_that("scope = 'cluster' falls back to one group below the floor, through the tree", {

  fx <- select_fixture(n_pool = 100)

  ## The fallback goes through the verb's own console layer, so it obeys
  ## verbose. Routing it through cli made select_training(verbose = FALSE)
  ## print regardless.
  txt <- utils::capture.output(
    out <- select_training(fx$targets, fx$pool, k = 10, scope = "cluster", cluster_min = 5,
                           control = control_horizons(verbose = TRUE))
  )

  expect_true(any(grepl("one group", txt)))
  expect_identical(nrow(out$selection$groups), 1L)
  expect_identical(out$selection$clustering$k, 1L)

  expect_silent(select_training(fx$targets, fx$pool, k = 10, scope = "cluster",
                                cluster_min = 5))

})


## =============================================================================
## scope = "sample"
## =============================================================================

test_that("scope = 'sample' gives one group per target over the same union", {

  fx    <- select_fixture(n_pool = 100)
  batch <- quiet_select(fx, k = 10)
  samp  <- quiet_select(fx, k = 10, scope = "sample")

  expect_setequal(samp$data$analysis$sample_id, batch$data$analysis$sample_id)

  g <- samp$selection$groups
  expect_identical(nrow(g), 8L)
  expect_true(all(g$n_targets == 1L))
  expect_setequal(unlist(g$target_ids), fx$targets$data$analysis$sample_id)

  m <- samp$selection$membership
  for (i in seq_len(nrow(g))) {
    expect_setequal(g$pool_ids[[i]], unique(m$pool_id[m$target_id == g$target_ids[[i]]]))
  }

  expect_false(".group" %in% names(samp$data$analysis))

})


## =============================================================================
## Levers reach the draw
## =============================================================================

test_that("metric and space levers change which rows are drawn", {

  fx <- select_fixture(n_pool = 100)

  base <- quiet_select(fx, k = 10, properties = "clay")
  maha <- quiet_select(fx, k = 10, properties = "clay", metric = "mahalanobis")
  cosn <- quiet_select(fx, k = 10, properties = "clay", metric = "cosine")
  pls  <- suppressWarnings(quiet_select(fx, k = 10, properties = "clay", space = "pls", ncomp = 3L),
                           classes = "horizons_warning_input")

  ids <- function(o) o$selection$membership$pool_id

  expect_identical(base$selection$settings$metric, "euclidean")
  expect_false(identical(ids(base), ids(maha)))
  expect_false(identical(ids(base), ids(cosn)))
  expect_false(identical(ids(base), ids(pls)))
  expect_identical(pls$selection$settings$space, "pls")

  ## A mask over the fixture's two peaks, drawing for two properties
  mask   <- rbind(c(1350, 1700))
  both   <- quiet_select(fx, k = 10, properties = c("clay", "oc"))
  masked <- quiet_select(fx, k = 10, properties = c("clay", "oc"), mask = mask)

  expect_identical(masked$selection$settings$mask, mask)
  expect_false(identical(ids(both), ids(masked)))

})


test_that("the space is always the library's: space_rows is gone", {

  ## A space per property on its measured rows was removed on 2026-09-30:
  ## on KSSL it moved the drawn training set by about 6 %.

  fx  <- select_fixture(n_pool = 60)
  out <- quiet_select(fx, k = 5)

  expect_null(out$selection$settings$space_rows)
  expect_true(all(out$selection$membership$space == "all"))
  expect_error(quiet_select(fx, k = 5, space_rows = "measured"), "unused argument")

})


## =============================================================================
## Output
## =============================================================================

test_that("verbose = TRUE reports the pool, the space and the draw", {

  fx <- select_fixture(n_pool = 60)

  ## A seed given, so the tree prints none drawn from the session
  expect_snapshot(out <- select_training(fx$targets, fx$pool, k = 5, seed = 307,
                                         control = control_horizons(verbose = TRUE)))

})


## =============================================================================
## Leakage detector
## =============================================================================

test_that("permuting the pool's responses collapses the evaluated CV", {

  skip_unless_slow_tier()

  ## The single highest-leverage leakage detector on this path: if the
  ## selection or the recipe were carrying any information about the outcome
  ## that it should not, a model trained on shuffled labels would still
  ## score. It must not. RPD near 1 is the honest answer for noise.
  ##
  ## The pool's clay is a known function of its spectra, so the same pipeline
  ## on the unshuffled pool has to learn it. That is what makes the collapse
  ## mean something, and it is what fails if the selection pairs responses
  ## with the wrong spectra. The floor of 1.1 sits at least 0.4 below the
  ## lowest CV RPD over twenty runs varying the clay noise and evaluate()'s
  ## seed. A forest, because it also finds a leak that is not linear in the
  ## predictors.

  skip_on_cran()

  fx      <- select_fixture(n_pool = 300)
  fx$pool <- learnable_clay_pool(fx$pool)

  cv_rpd <- function(pool) {

    ## The draw's seed is the one evaluate() takes below
    out <- select_training(fx$targets, pool, k = 40, properties = "clay", seed = 307)

    utils::capture.output({
      cfg <- configure(out, outcome = "clay", models = "rf", cv_folds = 3L,
                       grid_size = 2L, bayesian_iter = 0L, final_bayesian_iter = 0L)
      cfg <- validate(cfg)
    })

    ev <- suppressWarnings(evaluate(cfg, prune = FALSE))$evaluation
    id <- ev$results$config_id[ev$results$status == "success"]

    expect_identical(length(id), 1L)

    scores <- c(cv = metric_of(ev, "rpd", "cv", id), test = metric_of(ev, "rpd", "test", id))

    ## Both readings are there, so the bounds below compare values
    expect_false(anyNA(scores))

    scores

  }

  learned <- cv_rpd(fx$pool)

  expect_gte(learned[["cv"]], 1.1)

  set.seed(4)
  shuffled <- fx$pool
  shuffled$data$analysis$clay <- sample(shuffled$data$analysis$clay)

  scores   <- cv_rpd(shuffled)
  permuted <- scores[["test"]]

  expect_lt(scores[["cv"]], 1.3)

  ## Tolerant on the upper side: this is a synthetic fixture and a small
  ## forest, so the point is that the permuted model has no signal at all,
  ## not where exactly the real one lands.
  expect_lt(permuted, 1.3)

})


## =============================================================================
## Row alignment before positional binds (#140)
## =============================================================================

test_that("select_training() refuses to bind the provenance columns to reordered rows", {

  fx               <- select_fixture(n_pool = 60)
  real_subset_rows <- subset_rows

  ## A subset that returned the drawn rows out of keep order would put each
  ## row's .drawn_by, .min_distance and .group on another row, silently.
  local_mocked_bindings(subset_rows = function(x, keep) {
    real_subset_rows(x, if (is.character(keep)) rev(keep) else keep)
  })

  expect_error(quiet_select(fx, k = 5), "Provenance columns",
               class = "horizons_error_internal")

})


test_that("select_training() refuses to return a record of the wrong shape", {

  ## The exit validation holds the verb's own output to the record's shape
  fx <- select_fixture(n_pool = 60)

  local_mocked_bindings(build_groups = function(...) tibble::tibble(group = 1L))

  utils::capture.output(
    expect_error(quiet_select(fx, k = 5), "selection\\$groups",
                 class = "horizons_error_validation")
  )

})


## =============================================================================
## The draw in a process of its own (isolate = TRUE)
## =============================================================================
## The draw runs in a process started for it, which loads the installed
## horizons, so these tests run on an installed build. The file's option runs
## every other draw here in this session.

## A draw of the fixture with its tree, its warnings and its value, under
## isolate as given
draw_with_isolate <- function(fx, isolate, ...) {
  warned <- list()
  out    <- utils::capture.output(value <- withCallingHandlers(
    select_training(fx$targets, fx$pool, seed = 7L, ...,
                    control = control_horizons(isolate = isolate, verbose = TRUE)),
    warning = function(w) {
      warned[[length(warned) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  ))
  list(value = value, output = out, warnings = warned)
}

test_that("select_training() draws in a process of its own what it draws in this session, tree, log and warnings too", {

  skip_unless_slow_tier()
  skip_on_cran()
  skip_if_dev_package()

  fx <- select_fixture()
  withr::local_options(cli.num_colors = 1L)

  ## The decision on the real reader: this installed build, loaded from the
  ## library that holds it, draws in a process of its own
  expect_null(draw_in_session(resolve_control(control_horizons(isolate = TRUE), "select_training")))

  ## k above oc's measured rows, so it is skipped with a warning; clustered,
  ## so the draw's seeded steps run
  there <- with_deadline(draw_with_isolate(fx, TRUE, k = 200, scope = "cluster", clusters = 2L), 60)
  here  <- draw_with_isolate(fx, FALSE, k = 200, scope = "cluster", clusters = 2L)

  ## Each says where it drew, and a draw here is noted
  where <- function(run) grep("Draw:", run$output, value = TRUE, fixed = TRUE)
  expect_identical(where(there), paste0("│  ├─ ", draw_tree_line(NULL)))
  expect_identical(where(here), paste0("│  ├─ ", draw_tree_line("isolate")))
  expect_identical(nrow(draw_notes(there$value$log)), 0L)
  expect_identical(nrow(draw_notes(here$value$log)), 1L)

  ## Everything else but the times and the setting that chose where it ran
  same <- function(x) {
    x$selection$timestamp <- NULL
    x$selection$settings$control$isolate <- NULL
    x$log <- without_draw_note(x$log)
    x$log$time <- NULL
    x
  }

  expect_identical(same(there$value), same(here$value))
  rest <- function(run) run$output[!grepl("Draw:", run$output, fixed = TRUE)]
  expect_identical(rest(there), rest(here))
  expect_true(any(grepl("Selecting training set", there$output, fixed = TRUE)))
  expect_length(there$warnings, 1L)
  expect_s3_class(there$warnings[[1]], "horizons_warning_skipped")
  expect_identical(lapply(there$warnings, class), lapply(here$warnings, class))
  expect_identical(vapply(there$warnings, conditionMessage, character(1)),
                   vapply(here$warnings, conditionMessage, character(1)))
  expect_true(there$value$selection$settings$control$isolate)
  expect_false(here$value$selection$settings$control$isolate)

})

test_that("a registered library's options draw in a process of its own what they draw in this session", {

  skip_unless_slow_tier()
  skip_on_cran()
  skip_if_dev_package()

  ## The miniature registered as "kssl" and built here; the process is sent
  ## its registry entry and reads the same cache
  m <- local_mini_kssl()

  draw <- function(isolate) {
    suppressWarnings(select_training(m$targets, kssl(master_horizon == "A", missing_carbonate = "zero"),
                                     k = 5L, seed = 7L, control = control_horizons(isolate = isolate)))
  }

  there <- with_deadline(draw(TRUE), 60)
  here  <- draw(FALSE)

  same <- function(x) {
    x$selection$timestamp <- NULL
    x$selection$settings$control$isolate <- NULL
    x$log <- without_draw_note(x$log)
    x$log$time <- NULL
    x
  }

  expect_identical(same(there), same(here))
  expect_true(there$selection$settings$control$isolate)

  ## The options were applied there: the filter's rows and the filled zeros
  expect_true(all(there$data$analysis$master_horizon == "A"))
  expect_gt(there$selection$library$n_filled, 0L)
  expect_identical(there$selection$eligible$rules$rule, c("upper_depth_cm < 30", "master_horizon == \"A\""))

})

test_that("select_training() refuses in its own process as it does here, naming itself, with the findings", {

  skip_unless_slow_tier()
  skip_on_cran()
  skip_if_dev_package()

  fx <- select_fixture()

  ## A property the pool lacks is found once the library is read, in the
  ## draw's process
  err <- expect_error(
    with_deadline(select_training(fx$targets, fx$pool, k = 10, properties = "nope",
                                  control = control_horizons(isolate = TRUE)), 60),
    class = "horizons_error_input"
  )

  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(err$findings, "`properties` not in the pool's responses: \"nope\"", fixed = TRUE)

})

test_that("select_training() draws in this session under isolate = FALSE, load_all() or a horizons installed again since it loaded, and says why", {

  fx <- select_fixture()

  ## A process of its own would fail the call
  local_mocked_bindings(mirai = function(...) stop("a process was started"), .package = "mirai")

  draw <- function(isolate = TRUE) {
    suppressWarnings(select_training(fx$targets, fx$pool, k = 10, seed = 7L,
                                     control = control_horizons(isolate = isolate)))
  }

  ## Each says why on the log, and records that the draw was not isolated
  in_session <- function(out, why) {
    expect_s3_class(out, "horizons_data")
    expect_match(draw_notes(out$log)$message, why, fixed = TRUE)
    expect_false(out$selection$settings$control$isolate)
  }

  in_session(draw(isolate = FALSE), "The draw ran in this session, as `control_horizons(isolate = FALSE)` asked")

  local_mocked_bindings(running_under_load_all = function() TRUE)
  in_session(draw(), "The draw ran in this session, under `devtools::load_all()`")

  local_mocked_bindings(running_under_load_all = function() FALSE,
                        in_session_library = function() list(lib = .libPaths()[1], built = "another build"))
  in_session(draw(), "is not the one it loaded")

  ## And on the build it was loaded from, in a process of its own
  local_mocked_bindings(in_session_library = function() list(lib = .libPaths()[1], built = loaded_build$built))
  expect_error(draw(), "a process was started")

})

test_that("the draw's process is seeded from the run's seed, not the session's stream", {

  fx <- select_fixture()

  ## The draw sent to a process of its own and stopped as it is sent,
  ## carrying the seed the process would have started from
  local_mocked_bindings(running_under_load_all = function() FALSE,
                        in_session_library = function() list(lib = .libPaths()[1], built = loaded_build$built))
  local_mocked_bindings(mirai = function(.expr, ..., .args = list(), .compute = NULL) {
    rlang::abort("sent", class = "draw_sent", seed = .args$.horizons_seed)
  }, .package = "mirai")

  sent_seed <- function(session_seed) {
    set.seed(session_seed)
    before <- .Random.seed
    sent   <- rlang::catch_cnd(
      select_training(fx$targets, fx$pool, k = 10, seed = 307L, control = control_horizons(isolate = TRUE)),
      classes = "draw_sent"
    )
    ## The caller's stream is left as found
    expect_identical(.Random.seed, before)
    sent$seed
  }

  ## The same root, whatever the session's stream: the unit's own draw
  expect_identical(sent_seed(1L), sent_seed(2L))
  expect_identical(sent_seed(1L), with_unit_seed(307L, "select_training/draw", sample.int(100000L, 1L)))

})

test_that("the draw's process is given this session's horizons options, the download's and the tree's", {

  withr::local_options(horizons.cache_dir = "a-cache", timeout = 1234, download.file.method = "libcurl",
                       download.file.extra = "--proxy a-proxy", HTTPUserAgent = "an-agent", digits = 5)

  got <- draw_options()

  expect_identical(
    got[c("horizons.cache_dir", "timeout", "download.file.method", "download.file.extra", "HTTPUserAgent", "digits")],
    list(horizons.cache_dir = "a-cache", timeout = 1234, download.file.method = "libcurl",
         download.file.extra = "--proxy a-proxy", HTTPUserAgent = "an-agent", digits = 5L)
  )
  expect_true(all(c("cli.num_colors", "cli.unicode") %in% names(got)))

})

test_that("select_training() stops with horizons_error_process_died when the draw's process dies", {

  fx <- select_fixture()

  ## The draw's process killed as it starts, in place of the draw
  real_mirai <- mirai::mirai
  local_mocked_bindings(running_under_load_all = function() FALSE,
                        in_session_library = function() list(lib = .libPaths()[1], built = loaded_build$built))
  local_mocked_bindings(mirai = function(.expr, ..., .compute = NULL) {
    real_mirai(.expr = kill_this_process, .compute = .compute)
  }, .package = "mirai")

  err <- expect_error(
    with_deadline(select_training(fx$targets, fx$pool, k = 10, control = control_horizons(isolate = TRUE)), 30),
    class = "horizons_error_process_died"
  )

  expect_s3_class(err, "horizons_error_run")
  expect_identical(rlang::call_name(err$call), "select_training")
  expect_match(gsub("\\s+", " ", conditionMessage(err)),
               paste(PROCESS_DIED, "the library draw ended without returning its result"), fixed = TRUE)

})



## =============================================================================
## Masked bands: one concept with select_training()'s mask
## =============================================================================

## The fixture's draw at k = 5 before the masked role existed, pinned at that
## build: with nothing masked and mask = NULL the draw is the one it was
pinned_membership <- c(
  "T01 P127", "T01 P122", "T01 P032", "T01 P013", "T01 P035", "T02 P123", "T02 P073", "T02 P066",
  "T02 P048", "T02 P025", "T03 P028", "T03 P101", "T03 P031", "T03 P129", "T03 P033", "T04 P068",
  "T04 P033", "T04 P104", "T04 P130", "T04 P080", "T05 P199", "T05 P198", "T05 P226", "T05 P186",
  "T05 P211", "T06 P291", "T06 P249", "T06 P163", "T06 P179", "T06 P214", "T07 P221", "T07 P205",
  "T07 P274", "T07 P223", "T07 P237", "T08 P240", "T08 P283", "T08 P230", "T08 P246", "T08 P296",
  "T01 P122", "T01 P013", "T01 P039", "T01 P100", "T01 P128", "T02 P123", "T02 P066", "T02 P138",
  "T02 P067", "T02 P031", "T03 P028", "T03 P101", "T03 P031", "T03 P065", "T03 P123", "T04 P130",
  "T04 P065", "T04 P101", "T04 P049", "T04 P134", "T05 P198", "T05 P186", "T05 P165", "T05 P152",
  "T05 P172", "T06 P291", "T06 P163", "T06 P179", "T06 P214", "T06 P293", "T07 P205", "T07 P237",
  "T07 P258", "T07 P286", "T07 P183", "T08 P240", "T08 P246", "T08 P296", "T08 P239", "T08 P156"
)

describe("select_training() on targets and libraries with masked bands", {

  fx <- select_fixture()

  ## The water bands, kept and masked: the low one on the targets (8 cm-1),
  ## the high one on the library (4 cm-1)
  band_of <- function(obj, lo, hi) {
    wn <- axis_wavenumbers(obj)
    axis_columns(obj$data$role_map)[wn >= lo & wn <= hi]
  }

  targets <- mask_axis_columns(fx$targets, band_of(fx$targets, 1580, 1720))
  pool    <- mask_axis_columns(fx$pool,    band_of(fx$pool,    3100, 3700))

  out <- suppressWarnings(select_training(targets, pool, k = 5))

  it("draws for masked targets, which are no gap, and masks in the training set every shared column either side masks", {

    expected <- intersect(axis_columns(out$data$role_map),
                          c(band_of(fx$targets, 1580, 1720), band_of(fx$pool, 3100, 3700)))

    expect_identical(masked_columns(out$data$role_map), expected)
    expect_identical(out$data$n_predictors,
                     length(axis_columns(out$data$role_map)) - length(expected))
    expect_identical(validate_horizons_data(out), out)

  })

  it("records the ranges the space ran with, the argument's with the targets' and the library's, sorted", {

    expect_identical(out$selection$settings$mask, rbind(c(1584, 1720), c(3100, 3700)))

    given <- suppressWarnings(select_training(targets, pool, k = 5, mask = rbind(c(2200, 2400))))
    expect_identical(given$selection$settings$mask, rbind(c(1584, 1720), c(2200, 2400), c(3100, 3700)))

  })

  it("never reads the library's masked values: the draw and its distances are the same with them poisoned", {

    ## Columns more than the derivative's half window (20 cm-1 at the default
    ## 40) inside the band, on every other row
    poisoned <- pool
    inner    <- band_of(pool, 3140, 3660)
    rows     <- seq(1, nrow(poisoned$data$analysis), by = 2)
    poisoned$data$analysis[rows, inner] <- 1e6

    again <- suppressWarnings(select_training(targets, poisoned, k = 5))

    expect_identical(again$selection$membership, out$selection$membership)
    expect_identical(again$selection$target_distances, out$selection$target_distances)
    expect_identical(again$selection$units, out$selection$units)

  })

  it("checks the photometric units on the columns neither side masks, the same columns on both", {

    ## Targets on the library's own grid, searched as they are, the low band
    ## masked on them and the high band on the library
    on_grid <- make_axis_object(axis_wavenumbers(fx$pool), prefix = "T")
    on_grid <- mask_axis_columns(on_grid, band_of(on_grid, 1580, 1720))

    drawn   <- suppressWarnings(select_training(on_grid, pool, k = 5))
    neither <- setdiff(axis_columns(pool$data$role_map),
                       c(masked_columns(pool$data$role_map), masked_columns(on_grid$data$role_map)))

    expect_identical(drawn$selection$units,
                     check_photometric_units(pool$data$analysis[neither],
                                             as.matrix(on_grid$data$analysis[neither])))

  })

  it("is the draw it was with nothing masked and mask = NULL", {

    plain <- suppressWarnings(quiet_select(fx, k = 5))
    m     <- plain$selection$membership

    expect_identical(paste(m$target_id, m$pool_id), pinned_membership)
    expect_null(plain$selection$settings$mask)
    expect_identical(masked_columns(plain$data$role_map), character(0))

  })

})
