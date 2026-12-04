## ---------------------------------------------------------------------------
## Tests: step_select_boruta()
## ---------------------------------------------------------------------------
##
## The step fixed ranger's mtry once, from all the cluster representatives,
## and handed it to every Boruta run. Boruta narrows the matrix each run, so
## once fewer than mtry / 2 attributes were left ranger aborted, and a
## tryCatch() swallowed the abort and selected the 50 columns most correlated
## with the outcome instead. A config labelled "boruta" then ran a correlation
## filter with nothing saying so (#75). These tests pin what the step does
## now: Boruta runs to completion and its decisions are the selection, a
## failed run fails the step, and a run that confirms nothing says so. Others
## check what Boruta is handed and how its forests run.

## Helper: noise columns with the outcome carried by three of them. Fifty
## columns is the most the step's clustering hands Boruta, so mtry sits at its
## ceiling of 14.
boruta_signal_data <- function(n = 60, p = 50, seed = 1) {

  set.seed(seed)

  m <- matrix(stats::rnorm(n * p), nrow = n)
  colnames(m) <- sprintf("spec%03d", seq_len(p))

  d     <- tibble::as_tibble(m)
  d$SOC <- 3 * d$spec005 + 3 * d$spec020 + 3 * d$spec035 + stats::rnorm(n, sd = 0.5)

  d

}

boruta_signal_cols <- c("spec005", "spec020", "spec035")

## Helper: the step alone on the spectral columns
boruta_recipe <- function(d) {

  recipes::recipe(SOC ~ ., data = d) |>
    step_select_boruta(dplyr::matches("^spec[0-9]+$"), outcome = "SOC")

}

## Helper: a stand-in for Boruta::Boruta() that returns the decisions
## `decide()` makes for the attribute names, without running a forest
mock_boruta_deciding <- function(decide) {

  function(x, y, ...) {

    decision <- factor(decide(colnames(x)),
                       levels = c("Tentative", "Confirmed", "Rejected"))
    names(decision) <- colnames(x)

    structure(list(finalDecision = decision), class = "Boruta")

  }

}

## Fixture: the real Boruta engine's prep of the signal data at seed 1. It
## takes most of a second and is identical every time, so the tests that read
## it share one build. A build that warns aborts (helper-memo.R), so a prep
## that starts warning still fails the no-warning test below.
build_boruta_prepped <- function() {

  d <- boruta_signal_data()

  set.seed(1)
  recipes::prep(boruta_recipe(d), training = d)

}

boruta_prepped <- function() memo_fixture("boruta_prepped", build_boruta_prepped)

## =========================================================================
## Boruta's decisions are the selection
## =========================================================================

describe("step_select_boruta() selects by Boruta (#75)", {

  it("runs Boruta to completion, past the point where the attributes left fall below mtry / 2", {

    skip_if_not_installed("Boruta")

    expect_no_warning(prepped <- boruta_prepped())

    step <- prepped$steps[[1]]
    b    <- step$boruta

    ## Every run went to ranger, and the last one ended the loop: nothing
    ## left tentative, or the run cap reached.
    expect_identical(b$runs, length(b$mtry_by_run))
    expect_gt(b$runs, 0)
    expect_true(b$n_tentative == 0 || b$runs == b$max_runs - 1)

    ## The run the fixed mtry used to abort: a run handed fewer columns than
    ## mtry, which the importance source clamped rather than passed to ranger.
    expect_identical(b$mtry, 14L)
    expect_lt(min(b$mtry_by_run), b$mtry)
    expect_true(all(b$mtry_by_run >= 1L & b$mtry_by_run <= b$mtry))

    ## Every attribute has a decision, and the counts add up to them.
    expect_identical(b$n_attributes, 50L)
    expect_identical(b$n_confirmed + b$n_tentative + b$n_rejected, b$n_attributes)
    expect_false(anyNA(b$decision))

  })

  it("selects the signal columns Boruta confirmed, and not the noise", {

    skip_if_not_installed("Boruta")

    d       <- boruta_signal_data()
    prepped <- boruta_prepped()

    step <- prepped$steps[[1]]
    b    <- step$boruta

    expect_setequal(names(b$decision)[b$decision == "Confirmed"], boruta_signal_cols)
    expect_false(b$retained_all)

    ## Fifty columns cluster into fifty singletons, so the selection is
    ## exactly the attributes Boruta did not reject. The correlation fallback
    ## kept all fifty.
    expect_setequal(step$selected_vars, names(b$decision)[b$decision != "Rejected"])
    expect_true(all(boruta_signal_cols %in% step$selected_vars))
    expect_lt(length(step$selected_vars), 50)

    baked <- recipes::bake(prepped, new_data = d)

    expect_setequal(setdiff(names(baked), "SOC"), step$selected_vars)

  })

  it("prints what Boruta decided", {

    skip_if_not_installed("Boruta")

    prepped <- boruta_prepped()

    expect_output(print(prepped$steps[[1]]), "3 confirmed")
    expect_output(print(prepped$steps[[1]]), "of 50 cluster representatives")

  })

})

## =========================================================================
## What Boruta is handed, and the forests it grows
## =========================================================================

describe("step_select_boruta() - Boruta's input and its forests", {

  it("drops near-constant columns, records them, and hands Boruta at most 50 cluster representatives", {

    skip_if_not_installed("Boruta")

    ## Sixty columns, one of them constant
    d         <- boruta_signal_data(p = 60)
    d$spec060 <- 0.5

    seen <- NULL
    local_mocked_bindings(
      Boruta = function(x, y, ...) {
        seen <<- colnames(x)
        mock_boruta_deciding(function(nm) rep("Confirmed", length(nm)))(x, y)
      },
      .package = "Boruta"
    )

    expect_no_message(prepped <- recipes::prep(boruta_recipe(d), training = d),
                      message = "near-constant")

    step <- prepped$steps[[1]]

    expect_identical(step$boruta$n_constant, 1L)
    expect_identical(step$boruta$n_bands, 59L)
    expect_false(step$boruta$skipped)
    expect_output(print(step), "1 near-constant band dropped before selection", fixed = TRUE)

    ## The 59 that vary cluster to 50; every one of them is selected
    expect_length(seen, 50L)
    expect_identical(step$boruta$n_attributes, 50L)
    expect_false("spec060" %in% seen)
    expect_setequal(step$selected_vars, sprintf("spec%03d", 1:59))

  })

  it("fits each importance forest on one thread", {

    skip_if_not_installed("Boruta")

    ## Unset, ranger takes every core, which oversubscribes when the step
    ## preps inside parallel tuning. The stand-in Boruta asks for one
    ## importance, and the stand-in forest records its thread count.
    threads <- list()
    local_mocked_bindings(
      ranger = function(x, y, ..., num.threads = NULL) {
        threads <<- c(threads, list(num.threads))
        list(variable.importance = stats::setNames(rep(1, ncol(x)), colnames(x)))
      },
      .package = "ranger"
    )
    local_mocked_bindings(
      Boruta = function(x, y, getImp, ...) {
        getImp(x, y)
        mock_boruta_deciding(function(nm) rep("Confirmed", length(nm)))(x, y)
      },
      .package = "Boruta"
    )

    d <- boruta_signal_data()
    recipes::prep(boruta_recipe(d), training = d)

    expect_identical(threads, list(1))

  })

  it("caps mtry at one less than the representatives when there are five or fewer", {

    skip_if_not_installed("Boruta")

    ## The three signal columns alone, each its own representative.
    ## round(2 * sqrt(3)) is 3, raised to the floor of 5 and capped at
    ## 3 - 1 = 2. Boruta hands each run the attributes left plus at least five
    ## shadows, so no run clamps it lower.
    d <- boruta_signal_data()[c(boruta_signal_cols, "SOC")]

    set.seed(1)
    expect_silent(prepped <- recipes::prep(boruta_recipe(d), training = d))

    b <- prepped$steps[[1]]$boruta

    expect_identical(b$n_attributes, 3L)
    expect_gt(b$runs, 0)
    expect_identical(b$mtry, 2L)
    expect_identical(b$mtry_by_run, rep(2L, b$runs))

  })

})

## =========================================================================
## A failed Boruta run fails the step
## =========================================================================

describe("a failed Boruta run fails step_select_boruta() (#75)", {

  it("aborts with horizons_error_boruta, Boruta's error in its message, rather than select by correlation", {

    skip_if_not_installed("Boruta")

    ## ranger refuses a missing outcome, so the first Boruta run fails.
    d        <- boruta_signal_data()
    d$SOC[3] <- NA

    rec <- boruta_recipe(d)

    expect_error(recipes::prep(rec, training = d), class = "horizons_error_boruta")
    expect_error(recipes::prep(rec, training = d), "Boruta feature selection failed")
    expect_error(recipes::prep(rec, training = d), "Missing data in dependent variable")

    ## recipes wraps a step's error in its own recipes_error_step, so the
    ## class is one level down the chain: cnd_inherits() finds it, as the
    ## step's documentation says to check it. A run failure, carrying the
    ## error Boruta raised in its message and ending the chain, so a unit's
    ## record keeps its class and text rather than Boruta's.
    err <- tryCatch(recipes::prep(rec, training = d), error = identity)

    expect_true(rlang::cnd_inherits(err, "horizons_error_boruta"))
    expect_true(rlang::cnd_inherits(err, "horizons_error_run"))

    ## The walk stops at the chain's end, so a prep that succeeds fails here
    ## rather than loop.
    boruta_err <- err
    while (inherits(boruta_err, "error") && !inherits(boruta_err, "horizons_error_boruta")) {
      boruta_err <- boruta_err$parent
    }
    expect_s3_class(boruta_err, "horizons_error_boruta")
    expect_null(boruta_err$parent)
    expect_match(conditionMessage(boruta_err), "Boruta feature selection failed: ", fixed = TRUE)
    expect_match(conditionMessage(boruta_err), "Missing data in dependent variable", fixed = TRUE)
    expect_identical(root_class(err), "horizons_error_boruta")

  })

  it("names Boruta and stops before running it when Boruta is not installed", {

    skip_if_not_installed("Boruta")

    ## Boruta is suggested, not imported. Only the check for it is faked
    ## here; any other check_installed() call goes to the real one.
    real_check_installed <- rlang::check_installed
    checked_reason       <- NULL

    local_mocked_bindings(
      check_installed = function(pkg, reason = NULL, ...) {

        if (identical(pkg, "Boruta")) {
          checked_reason <<- reason
          rlang::abort("Boruta is not installed.", class = "rlib_error_package_not_found")
        }

        real_check_installed(pkg, reason = reason, ...)

      },
      .package = "rlang"
    )

    local_mocked_bindings(Boruta = function(...) stop("Boruta ran"), .package = "Boruta")

    d <- boruta_signal_data()

    expect_error(recipes::prep(boruta_recipe(d), training = d),
                 class = "rlib_error_package_not_found")
    expect_match(checked_reason, "boruta")

  })

  it("carries the upstream message as text, braces included", {

    skip_if_not_installed("Boruta")

    local_mocked_bindings(Boruta = function(...) stop("ranger said {mtry}"),
                          .package = "Boruta")

    d <- boruta_signal_data()

    expect_error(recipes::prep(boruta_recipe(d), training = d),
                 class = "horizons_error_boruta")
    expect_error(recipes::prep(boruta_recipe(d), training = d),
                 "ranger said {mtry}", fixed = TRUE)

  })

})

## =========================================================================
## Boruta confirming nothing is a result, and the step says so
## =========================================================================

describe("step_select_boruta() when Boruta confirms nothing (#75)", {

  it("keeps every column and warns when Boruta rejects them all", {

    skip_if_not_installed("Boruta")

    local_mocked_bindings(
      Boruta = mock_boruta_deciding(function(nm) rep("Rejected", length(nm))),
      .package = "Boruta"
    )

    d <- boruta_signal_data()

    w <- expect_warning(prepped <- recipes::prep(boruta_recipe(d), training = d),
                        "selected nothing", class = "horizons_warning_substitution")

    step <- prepped$steps[[1]]
    b    <- step$boruta
    spec <- grep("^spec", names(d), value = TRUE)

    expect_identical(w$step, "step_select_boruta")

    expect_true(b$retained_all)
    expect_identical(b$n_rejected, 50L)
    expect_identical(b$n_confirmed, 0L)
    expect_setequal(step$selected_vars, spec)
    expect_setequal(setdiff(names(recipes::bake(prepped, new_data = d)), "SOC"), spec)
    expect_output(print(step), "Nothing selected")

  })

  it("keeps the tentative attributes and warns when none is confirmed", {

    skip_if_not_installed("Boruta")

    tentative <- c("spec005", "spec020")

    local_mocked_bindings(
      Boruta = mock_boruta_deciding(function(nm) ifelse(nm %in% tentative, "Tentative", "Rejected")),
      .package = "Boruta"
    )

    d <- boruta_signal_data()

    expect_warning(prepped <- recipes::prep(boruta_recipe(d), training = d),
                   "The selection is the 2 attributes it left tentative (2 wavenumbers)",
                   fixed = TRUE, class = "horizons_warning_quality")

    step <- prepped$steps[[1]]
    b    <- step$boruta

    expect_false(b$retained_all)
    expect_identical(b$n_confirmed, 0L)
    expect_identical(b$n_tentative, 2L)
    expect_setequal(step$selected_vars, tentative)

  })

})

## =========================================================================
## Inside resampling, Boruta sees only the fold it is prepped on
## =========================================================================

describe("step_select_boruta() inside resampling (#75)", {

  it("runs Boruta on exactly each fold's analysis rows", {

    skip_if_not_installed("Boruta")

    ## Under fifty columns each is its own cluster, so every column reaches
    ## Boruta by name and its rows can be matched against the fold's.
    d <- boruta_signal_data(n = 30, p = 36)

    calls   <- list()
    confirm <- mock_boruta_deciding(function(nm) ifelse(nm == "spec005", "Confirmed", "Rejected"))

    local_mocked_bindings(
      Boruta = function(x, y, ...) {

        calls[[length(calls) + 1L]] <<- list(y = y, spec001 = x[["spec001"]])
        confirm(x, y)

      },
      .package = "Boruta"
    )

    set.seed(3)
    folds <- rsample::vfold_cv(d, v = 3)

    ## allow_par = FALSE keeps the fits in this process, where the mock is,
    ## whatever daemons an earlier test left set.
    res <- tune::fit_resamples(
      workflows::workflow(boruta_recipe(d), parsnip::linear_reg()),
      resamples = folds,
      control   = tune::control_resamples(allow_par = FALSE)
    )

    expect_s3_class(res, "resample_results")
    expect_length(calls, nrow(folds))

    key <- function(y) paste(sort(y), collapse = ",")

    call_keys <- vapply(calls, function(cl) key(cl$y), character(1))

    for (i in seq_len(nrow(folds))) {

      analysis_rows <- rsample::analysis(folds$splits[[i]])
      hit           <- which(call_keys == key(analysis_rows$SOC))

      ## One call per fold, on that fold's analysis rows in their order, with
      ## the predictors of the same rows: no assessment row reaches Boruta.
      expect_length(hit, 1L)
      expect_identical(calls[[hit]]$y, analysis_rows$SOC)
      expect_identical(calls[[hit]]$spec001, analysis_rows$spec001)

    }

  })

})

## =========================================================================
## Input the step cannot use
## =========================================================================
##
## The refusals are horizons_error_input; raised in prep(), recipes wraps
## them in recipes_error_step, which expect_error()'s class matches through.

describe("step_select_boruta() refuses input it cannot use", {

  it("aborts at prep when the outcome is not one column of the training data", {

    ## Arrange
    d   <- boruta_signal_data()
    rec <- function(outcome) {
      recipes::recipe(SOC ~ ., data = d) |>
        step_select_boruta(dplyr::matches("^spec[0-9]+$"), outcome = outcome)
    }

    ## Act & Assert
    expect_error(recipes::prep(rec("clay"), training = d),
                 "not found in training data", fixed = TRUE,
                 class = "horizons_error_input")
    expect_error(recipes::prep(rec(c("SOC", "clay")), training = d),
                 "`outcome` must be a single string", fixed = TRUE,
                 class = "horizons_error_input")

  })

  it("aborts at bake when the step has not been trained", {

    ## Arrange
    d   <- boruta_signal_data()
    rec <- boruta_recipe(d)

    ## Act & Assert. bake() on the recipe refuses an untrained recipe before
    ## any step runs, so the step itself is baked.
    expect_error(recipes::bake(rec$steps[[1]], new_data = d),
                 "This step has not been trained yet", fixed = TRUE,
                 class = "horizons_error_input")

  })

  it("aborts at bake when new data lacks a wavenumber it selected", {

    skip_if_not_installed("Boruta")

    ## Arrange: recipes refuses new data missing an original predictor before
    ## any step bakes, so the step selects the transform step's output, and
    ## the transform is skipped at bake. The stand-in confirms every
    ## attribute.
    local_mocked_bindings(
      Boruta = mock_boruta_deciding(function(nm) rep("Confirmed", length(nm))),
      .package = "Boruta"
    )

    d        <- boruta_signal_data(n = 30, p = 36)
    names(d) <- sub("^spec", "wn_", names(d))

    rec <- recipes::recipe(SOC ~ ., data = d) |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "raw",
                             skip = TRUE) |>
      step_select_boruta(dplyr::matches("^spec[0-9]+$"), outcome = "SOC")

    prepped <- recipes::prep(rec, training = d)

    expect_length(prepped$steps[[2]]$selected_vars, 28L)

    ## Act & Assert: the missing columns named, through recipes' check (#109)
    err <- expect_error(recipes::bake(prepped, new_data = d),
                        "`new_data` lacks columns `step_select_boruta()` needs.",
                        fixed = TRUE, class = "horizons_error_input")
    expect_match(rlang::cnd_message(err), prepped$steps[[2]]$selected_vars[1], fixed = TRUE)

  })

})


describe("step_select_boruta() with too few bands to select from", {

  it("keeps the lone band left after its variance filter, runs no Boruta, and warns skipped", {

    skip_if_not_installed("Boruta")

    ## 49 constant bands and one that varies: one band is left, which
    ## hclust() refused ("must have n >= 2 objects to cluster")
    d <- boruta_signal_data(n = 30, p = 50)
    for (j in sprintf("spec%03d", 2:50)) d[[j]] <- 1

    calls <- 0L
    local_mocked_bindings(Boruta = function(...) { calls <<- calls + 1L; stop("no Boruta here") },
                          .package = "Boruta")

    w <- expect_warning(
      prepped <- suppressMessages(recipes::prep(boruta_recipe(d), training = d)),
      "had 1 band to select from, fewer than the 2 it needs, so it is kept",
      fixed = TRUE, class = "horizons_warning_skipped"
    )

    step <- prepped$steps[[1]]

    expect_identical(step$selected_vars, "spec001")
    expect_true(step$boruta$skipped)
    expect_false(step$boruta$retained_all)
    expect_identical(calls, 0L)
    expect_identical(w$step, "step_select_boruta")
    ## print() says it in the warning's words, and returns the step
    ## invisibly, as print methods do
    expect_output(shown <- withVisible(print(step)),
                  "`step_select_boruta()` had 1 band to select from, fewer than the 2 it needs, so it is kept",
                  fixed = TRUE)
    expect_false(shown$visible)
    expect_identical(shown$value, step)

    ## The record has every field a run's has, its settings among them
    expect_identical(step$boruta$n_kept, 1L)
    expect_identical(step$boruta$n_constant, 49L)
    expect_identical(step$boruta$max_runs, 25L)
    expect_identical(step$boruta$num_trees, 250L)

    ## Nothing ran, so nothing was tested, decided or counted, and no forest
    ## had an mtry: an integer NA, the type a run records
    expect_identical(step$boruta$n_attributes, 0L)
    expect_identical(step$boruta$n_confirmed, 0L)
    expect_identical(step$boruta$n_tentative, 0L)
    expect_identical(step$boruta$n_rejected, 0L)
    expect_null(step$boruta$decision)
    expect_identical(step$boruta$runs, 0L)
    expect_identical(step$boruta$mtry, NA_integer_)
    expect_identical(step$boruta$mtry_by_run, integer(0))

    ## The same with one band selected to begin with, rather than one left
    one <- boruta_signal_data(n = 30, p = 50)[c("spec001", "SOC")]
    expect_no_error(expect_warning(
      recipes::prep(boruta_recipe(one), training = one),
      "had 1 band to select from, fewer than the 2 it needs, so it is kept",
      fixed = TRUE, class = "horizons_warning_skipped"
    ))

    full <- boruta_signal_data()
    local_mocked_bindings(Boruta = mock_boruta_deciding(function(nm) rep("Confirmed", length(nm))),
                          .package = "Boruta")
    ran <- recipes::prep(boruta_recipe(full), training = full)$steps[[1]]$boruta

    expect_setequal(names(step$boruta), names(ran))

  })

  it("keeps no band when every one is near-constant, so the recipe preps and bakes to the other columns", {

    skip_if_not_installed("Boruta")

    d     <- tibble::tibble(spec001 = rep(1, 20), spec002 = rep(2, 20), spec003 = rep(3, 20))
    d$SOC <- withr::with_seed(1, stats::rnorm(20))
    rec   <- boruta_recipe(d)

    ## One prep(): the recipe's prep() bakes the training data once the step
    ## is trained, so this runs the step's bake() on its empty selection too
    warnings <- list()
    prepped  <- withCallingHandlers(
      recipes::prep(rec, training = d),
      warning = function(w) {
        warnings[[length(warnings) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )

    expect_length(warnings, 1L)
    expect_s3_class(warnings[[1]], "horizons_warning_skipped")
    expect_identical(warnings[[1]]$step, "step_select_boruta")
    expect_match(conditionMessage(warnings[[1]]),
                 "`step_select_boruta()` had no band to select from, every one being near-constant, so it keeps none.",
                 fixed = TRUE)

    step <- prepped$steps[[1]]

    expect_identical(step$selected_vars, character(0))
    expect_true(step$boruta$skipped)
    expect_identical(step$boruta$n_bands, 0L)
    expect_identical(step$boruta$n_constant, 3L)
    expect_identical(names(recipes::bake(prepped, new_data = NULL)), "SOC")
    expect_identical(names(recipes::bake(prepped, new_data = d)), "SOC")
    expect_identical(recipes::tidy(prepped, number = 1)$terms, c("spec001", "spec002", "spec003"))
    expect_output(print(step), "0 wavenumbers retained", fixed = TRUE)

  })

})


describe("step_select_boruta()'s seed", {

  it("draws under the seed it was built with, whatever stream it is prepped in, as a prep seeded with it draws", {

    skip_if_not_installed("Boruta")

    ## Weak signal, so Boruta's decisions follow its draws
    d     <- boruta_signal_data(seed = 4)
    d$SOC <- d$SOC / 6 + withr::with_seed(4, stats::rnorm(nrow(d)))

    rec <- function(seed = NULL) {
      recipes::recipe(SOC ~ ., data = d) |>
        step_select_boruta(dplyr::matches("^spec[0-9]+$"), outcome = "SOC", seed = seed)
    }

    record <- function(prepped) prepped$steps[[1]][c("selected_vars", "boruta")]

    one   <- withr::with_seed(1, record(recipes::prep(rec(11L), training = d)))
    two   <- withr::with_seed(2, record(recipes::prep(rec(11L), training = d)))
    ## Built first, since adding a step draws its id from the stream
    unseeded <- rec()
    as_if    <- withr::with_seed(11, record(recipes::prep(unseeded, training = d)))

    expect_identical(one, two)
    expect_identical(one, as_if)

    ## The stream it was prepped in is left as it found it (the recipe is
    ## built first, since adding a step draws its id)
    seeded <- rec(11L)
    withr::with_seed(3, {
      before <- .Random.seed
      recipes::prep(seeded, training = d)
      expect_identical(.Random.seed, before)
    })

  })

})

describe("step_select_boruta()'s tidy() (#109)", {

  it("tidies to its selectors before prep and the columns it removed after", {

    skip_if_not_installed("Boruta")

    d   <- boruta_signal_data()
    rec <- boruta_recipe(d)

    expect_identical(recipes::tidy(rec, number = 1)$terms, "dplyr::matches(\"^spec[0-9]+$\")")

    prepped <- boruta_prepped()
    kept    <- prepped$steps[[1]]$selected_vars

    expect_setequal(recipes::tidy(prepped, number = 1)$terms,
                    setdiff(grep("^spec", names(d), value = TRUE), kept))

  })

})
