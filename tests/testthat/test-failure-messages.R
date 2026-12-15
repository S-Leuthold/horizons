## ---------------------------------------------------------------------------
## Tests: failed and warned configs record their cause (#96)
## ---------------------------------------------------------------------------
## recipes wraps every step error in a `recipes_error_step` condition whose
## `$message` is empty, and tune keeps the errors and warnings raised inside
## its resampling in `.notes` rather than signaling them. Capture sites that
## read `$message`, or only watched for signaled conditions, stored
## "Parameter finalization failed: " with nothing after it and recorded no
## warnings at all. These tests pin the cause into the stored text.

## ---------------------------------------------------------------------------
## Fixtures
## ---------------------------------------------------------------------------

## Called from inside a recipe step, so recipes wraps what it signals.
fail_in_step <- function(x) stop("boom from step")

## The start of each recipe below. They stand in for build_recipe(), so they
## keep its contract: the spectral transform step, unless the data's spectra
## are already transformed (the recipe a fold is prepped with). A step
## below that reads a column names the outcome, which both frames hold.
mock_recipe <- function(train_data, role_map, transformed) {

  rec <- recipes::recipe(SOC ~ ., data = train_data) |>
    recipes::update_role("sample_id", new_role = "id")

  if (isTRUE(transformed)) rec else add_spectral_step(rec, role_map, "raw", DEFAULT_SG_WINDOW)

}

## A recipe whose step errors at prep. Stands in for build_recipe(), so the
## failure reaches the runners the way a real step failure (Boruta, say) does.
failing_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = fail_in_step(SOC))

}

## A recipe whose step warns at prep and changes nothing: step_BoxCox()
## refuses the non-positive spectra and leaves them as they are.
warning_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_BoxCox(recipes::all_predictors())

}

## Fails only on more rows than a cross-validation analysis set holds (about
## 20 here), so tuning succeeds and only last_fit()'s final fit on the whole
## training set (about 30) fails.
fail_on_full_training <- function(x) {

  if (length(x) > 25) stop("boom on the full training set")

  x

}

test_set_failing_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = fail_on_full_training(SOC))

}

## As fail_on_a_fold(), with a cause long enough that the failure horizons
## composes around it passes 300 characters
fail_long_on_a_fold <- function(x) {

  if (length(x) < 25) stop(paste0("boom on a fold:", strrep(" a long cause", 20)))

  x

}

long_fold_failing_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = fail_long_on_a_fold(SOC))

}

## The other way round: fails on a cross-validation analysis set (about 20
## rows) and preps on the whole training set (about 30), so the failure is
## seen only inside tune.
fail_on_a_fold <- function(x) {

  if (length(x) < 25) stop("boom on a fold")

  x

}

fold_failing_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = fail_on_a_fold(SOC))

}

## Fails on the one cross-validation analysis set that lacks a given value
## (the fold whose assessment set holds it), and nowhere else: the whole
## training set holds the value, and the sets baked (assessment, test) are
## too small to be checked.
fail_without <- function(x, value) {

  if (length(x) > 15 && !any(x == value)) stop("boom on one fold")

  x

}

one_fold_failing_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  value <- train_data$SOC[1]

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = fail_without(SOC, !!value))

}

## An engine that fails, for every candidate, on the one cross-validation
## analysis set that lacks the first training row's outcome, and nowhere
## else: the whole training part holds it.
fail_without_row_one <- function(setup, cause = "boom on one fold") {

  real_glmnet <- glmnet::glmnet
  value       <- rsample::training(setup$split)$SOC[1]

  function(x, y, ...) {
    if (length(y) > 15 && !any(y == value)) stop(cause)
    real_glmnet(x, y, ...)
  }

}

## A tripwire inside a step: a horizons bug, which no unit contains
tripwire_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = horizons:::abort_horizons("Rows misaligned.", kind = "internal"))

}

## The same tripwire, set off only on more rows than a cross-validation
## analysis set holds, as fail_on_full_training() fails: the folds' preps
## pass, and only last_fit()'s prep of the whole recipe inside tune raises it
trip_on_full_training <- function(x) {

  if (length(x) > 25) horizons:::abort_horizons("Rows misaligned.", kind = "internal")

  x

}

full_training_tripwire_recipe <- function(config_row, train_data, role_map, ..., transformed = FALSE) {

  mock_recipe(train_data, role_map, transformed) |>
    recipes::step_mutate(boom = trip_on_full_training(SOC))

}

## A tune_results-shaped object with hand-written notes, one tibble per fold.
fake_tune_results <- function(...) {

  folds <- list(...)

  x <- tibble::tibble(
    id     = paste0("Fold", seq_along(folds)),
    .notes = lapply(folds, function(f) {
      tibble::tibble(location = "preprocessor 1/1", type = f$type, note = f$note)
    })
  )

  class(x) <- c("tune_results", class(x))
  x

}

fold_notes <- function(type = character(0), note = character(0)) {

  list(type = type, note = note)

}

make_failure_setup <- function(n = 40, n_wn = 10) {

  set.seed(96)

  sim      <- make_signal_spectra(n, n_wn)
  wn_names <- colnames(sim$spectra)

  df <- tibble::as_tibble(sim$spectra)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- sim$outcome

  role_map <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  split <- suppressWarnings(rsample::initial_split(df, prop = 0.75, strata = "SOC"))
  folds <- suppressWarnings(rsample::vfold_cv(rsample::training(split), v = 3,
                                              strata = "SOC"))

  list(split = split, folds = folds, role_map = role_map)

}

make_failure_config <- function(model, selection = "none") {

  tibble::tibble(
    config_id         = paste0("cfg_", model),
    model             = model,
    transformation    = "none",
    preprocessing     = "raw",
    feature_selection = selection
  )

}

## The recipes above stand in for a feature selection's step (Boruta, say),
## so a configuration whose folds they fail or warn on has one: with no
## selection a fold's prep trains nothing, and no fold's recipe is prepped.
## Under a mocked build_recipe() the selection names the configuration's
## fold preps and changes nothing in its recipe.
step_selection <- "pca"

run_evaluate <- function(model, setup, ..., selection = "none") {

  evaluate_single_config(
    config_row    = make_failure_config(model, selection),
    split         = setup$split,
    cv_folds      = setup$folds,
    role_map      = setup$role_map,
    grid_size     = 2,
    bayesian_iter = 0,
    seed          = 42L,
    ...
  )

}

run_fit <- function(model, setup, ..., selection = "none") {

  fit_single_config(
    config_row          = make_failure_config(model, selection),
    split_F             = setup$split,
    cv_resamples        = setup$folds,
    role_map            = setup$role_map,
    best_params_eval    = NULL,
    final_bayesian_iter = 0,
    grid_size           = 2,
    seed                = 42L,
    ...
  )

}

## ---------------------------------------------------------------------------
## condition_summary()
## ---------------------------------------------------------------------------

describe("condition_summary()", {

  it("returns a base simpleError's message as it is", {

    e <- simpleError("plain base error", call = quote(f(x)))

    expect_identical(condition_summary(e), "plain base error")

  })

  it("names the root cause of an rlang parent chain and where it was wrapped", {

    wrapper <- function() {
      rlang::abort("could not build the thing", parent = simpleError("the real reason"))
    }

    e <- tryCatch(wrapper(), error = function(e) e)

    expect_identical(condition_summary(e), "the real reason (in `wrapper()`)")

  })

  it("passes over a handler frame or an operator to name the wrapper outside it", {

    ## The outermost wrapper's call says nothing useful: a handler frame,
    ## whose call has no plain function name, or an operator
    root <- simpleError("the real reason")
    step <- rlang::error_cnd(message = "step failed", call = quote(step_foo(x)),
                             parent = root)

    for (call in list(quote(value[[3L]](cond)), quote(x[[i]]))) {

      outer <- rlang::error_cnd(message = "rethrown", call = call, parent = step)

      expect_identical(condition_summary(outer), "the real reason (in `step_foo()`)",
                       info = deparse(call))

    }

  })

  it("keeps an rlang error without a parent whole", {

    e <- tryCatch(rlang::abort("no parent here"), error = function(e) e)

    expect_identical(condition_summary(e), "no parent here")

  })

  it("recovers a recipe step error whose $message is empty", {

    e <- tryCatch(
      recipes::prep(recipes::recipe(mpg ~ ., mtcars) |>
                      recipes::step_mutate(z = fail_in_step(cyl))),
      error = function(e) e
    )

    ## The reproduction from #96: the old capture read this field.
    expect_s3_class(e, "recipes_error_step")
    expect_identical(e$message, "")

    expect_identical(condition_summary(e), "boom from step (in `step_mutate()`)")

  })

  it("keeps braces from a cli abort literal and joins its bullets on one line", {

    e <- tryCatch(
      cli::cli_abort(c("Column {.val {'{wn_600}'}} is missing",
                       "i" = "Check {.arg x}.")),
      error = function(e) e
    )

    out <- condition_summary(e)

    expect_identical(out, "Column \"{wn_600}\" is missing; Check `x`.")

    ## Plain text: survives being interpolated into cli as a value.
    expect_no_error(cli::format_inline("{out}"))

  })

  it("strips ANSI styling and bullet glyphs", {

    e <- withr::with_options(list(cli.num_colors = 256), tryCatch(
      cli::cli_abort(c("Bad {.arg x}", "x" = "value {.val {3}} too big")),
      error = function(e) e
    ))

    expect_identical(condition_summary(e), "Bad `x`; value 3 too big")

  })

  it("falls back to the class when no condition in the chain has text", {

    e <- rlang::error_cnd("horizons_silent_error", message = "")

    expect_identical(condition_summary(e), "horizons_silent_error (no message)")

  })

  it("never returns an empty string", {

    blank <- structure(class = c("weird_error", "error", "condition"),
                       list(message = NULL, call = NULL))

    expect_true(nzchar(condition_summary(blank)))
    expect_true(nzchar(condition_summary("")))

  })

  it("falls back to the class when neither the message method nor the raw field can be read", {

    ## The last fallback in condition_own_text(): a conditionMessage() method
    ## that errors, and a field that cannot be read either.
    unreadable <- structure(class = c("unreadable_error", "error", "condition"),
                            list(message = "hidden", call = NULL))

    local_mocked_s3_method("conditionMessage", "unreadable_error",
                           function(c) stop("no message method"))
    local_mocked_s3_method("[[", "unreadable_error",
                           function(x, i, ...) stop("no field access"))

    expect_identical(condition_summary(unreadable), "unreadable_error (no message)")

  })

  it("reports text it cannot read as unreadable rather than failing", {

    ## Rendered text whose characters cannot be read: named as an error
    local_mocked_s3_method("as.character", "unreadable_note", function(x, ...) stop("no text"))
    note <- structure("hidden", class = "unreadable_note")

    expect_identical(condition_summary(note), "error (message could not be read)")

    ## A condition whose chain cannot be read: named by its class
    local_mocked_bindings(condition_cause = function(cnd) stop("chain could not be walked"))

    expect_identical(condition_summary(simpleError("boom")),
                     "simpleError (message could not be read)")

  })

  it("keeps a message whose bytes are not valid in the session encoding", {

    ## Invalid UTF-8 in a UTF-8 session, which made strsplit() and nchar()
    ## fail; plain latin1 elsewhere. Either way the text comes back.
    e <- simpleError("caf\xe9 failed")

    expect_match(condition_summary(e), "^caf.* failed$")

  })

  it("reads a message tune already rendered into a note", {

    note <- paste(
      "Error in `step_mutate()`:",
      "Caused by error in `dplyr::mutate()`:",
      "\u2139 In argument: `z = s(cyl)`.",
      "Caused by error in `s()`:",
      "! boom from step",
      sep = "\n"
    )

    expect_identical(condition_summary(note), "boom from step (in `step_mutate()`)")

    ## A warning note rendered under ASCII bullets (testthat, a C locale)
    ascii_note <- "There was 1 warning in `f()`.\ni In argument: `z`.\nCaused by warning:\n! kept all columns\ni 3 were rejected"

    expect_identical(condition_summary(ascii_note), "kept all columns; 3 were rejected")

  })

  it("caps a long cause but keeps its front and the location", {

    wrapper <- function() {
      rlang::abort("wrapped", parent = simpleError(paste(rep("word", 200), collapse = " ")))
    }

    out <- condition_summary(tryCatch(wrapper(), error = function(e) e),
                             max_chars = 50L)

    expect_match(out, "^word word")
    expect_match(out, "... (in `wrapper()`)", fixed = TRUE)

  })

  it("keeps a message horizons composed whole, however long: an error, a warning or a note", {

    text <- paste(paste(rep("word", 100), collapse = " "), "(in 3 of 5 folds)")

    err  <- tryCatch(abort_horizons(text, kind = "run"), error = function(e) e)
    warn <- tryCatch(warn_in_unit("substitution", text), warning = function(w) w)
    note <- tryCatch(note_in_unit(text), horizons_note = function(n) n)

    for (cnd in list(err, warn, note)) {
      expect_true(endsWith(condition_summary(cnd, max_chars = 50L), "(in 3 of 5 folds)"),
                  label = class(cnd)[1])
    }

    ## Another package's text is cut, and so is a class from before the
    ## conditions contract or a step's own, until it raises through
    ## abort_horizons()
    foreign <- simpleError(text)
    old     <- rlang::error_cnd(c("horizons_boruta_error", "horizons_input_error"), message = text)

    for (cnd in list(foreign, old)) {
      expect_match(condition_summary(cnd, max_chars = 50L), "...", fixed = TRUE)
    }

  })

  it("makes no records from no text", {

    expect_identical(text_records(character(0)), new_warning_log())
    expect_identical(text_records(list()), new_warning_log())

  })

  it("keeps a pinned line whole, as the package's own text, and caps text captured from another package", {

    line <- paste(paste(rep("word", 100), collapse = " "), "(3 of 5 folds).")

    expect_identical(text_records(line, pinned = TRUE)$cause, line)
    expect_match(text_records(line)$cause, "...", fixed = TRUE)

  })

})

## ---------------------------------------------------------------------------
## Capture sites
## ---------------------------------------------------------------------------

describe("evaluate_single_config() records the cause of a recipe step error", {

  setup <- make_failure_setup()

  it("names the cause and its class when the step fails as the recipe is prepped to bound mtry", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    result <- run_evaluate("rf", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_identical(error_of(result),
                     "Recipe preparation failed: boom from step (in `step_mutate()`)")
    expect_identical(error_note(result)$class, "simpleError")

  })

  it("fails with the step's class when the step fails as a fold's recipe is prepped", {

    ## elastic_net has no mtry, so its recipe is first prepped on the folds,
    ## once each, before tuning, and the step's own error ends the
    ## configuration there
    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_identical(error_of(result),
                     "Fold preparation failed: boom from step (in `step_mutate()`)")
    expect_identical(error_note(result)$class, "simpleError")

  })

  it("fails with the step's class and words when the step fails only on a fold's rows", {

    ## rf's recipe is prepped on the whole training part to bound mtry,
    ## where the step passes, and then on each fold's analysis rows, where
    ## it fails: the first fold's prep ends the configuration
    local_mocked_bindings(build_recipe = fold_failing_recipe, .package = "horizons")

    result <- run_evaluate("rf", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_identical(error_of(result),
                     "Fold preparation failed: boom on a fold (in `step_mutate()`)")
    expect_identical(error_note(result)$class, "simpleError")

  })

  it("keeps the location of a long cause from a fold's prep", {

    local_mocked_bindings(build_recipe = long_fold_failing_recipe, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_gt(nchar(error_of(result)), 300)
    expect_match(error_of(result), "^Fold preparation failed: boom on a fold: a long cause")
    expect_match(error_of(result), "a long cause (in `step_mutate()`)", fixed = TRUE)
    expect_identical(error_note(result)$class, "simpleError")

  })

  it("fails at the one fold whose prep fails, with the step's class and words, and stops there under debug", {

    ## The step fails on one fold's analysis rows only, and that fold's prep
    ## raises the step's own error, in the unit
    local_mocked_bindings(build_recipe = one_fold_failing_recipe, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_identical(error_of(result),
                     "Fold preparation failed: boom on one fold (in `step_mutate()`)")
    expect_identical(error_note(result)$class, "simpleError")

    expect_error(run_evaluate("elastic_net", setup, selection = step_selection, debug = TRUE), "boom on one fold", fixed = TRUE,
                 class = "recipes_error_step")

  })

  it("lets a tripwire in a step through, whether the recipe is prepped before tuning or inside it", {

    ## Before tuning: rf's bounds prep, elastic_net's first fold prep
    local({
      local_mocked_bindings(build_recipe = tripwire_recipe, .package = "horizons")

      for (model in c("rf", "elastic_net")) {

        err <- expect_error(run_evaluate(model, setup, selection = step_selection), "Rows misaligned.", fixed = TRUE)
        expect_true(rlang::cnd_inherits(err, "horizons_error_internal"), label = model)

      }
    })

    ## Inside tuning: last_fit() preps the whole recipe, where tune keeps the
    ## failure as text, so it is reproduced outside tune and propagates
    local_mocked_bindings(build_recipe = full_training_tripwire_recipe, .package = "horizons")

    err <- expect_error(run_evaluate("elastic_net", setup, selection = step_selection), "Rows misaligned.", fixed = TRUE)
    expect_true(rlang::cnd_inherits(err, "horizons_error_internal"))

  })

  it("keeps the failure's backtrace on the row only under keep_traces", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    kept <- run_evaluate("rf", setup, selection = step_selection, keep_traces = TRUE)
    expect_type(error_note(kept)$trace[[1]], "character")
    expect_gt(length(error_note(kept)$trace[[1]]), 0L)

    expect_null(error_note(run_evaluate("rf", setup, selection = step_selection))$trace[[1]])

  })

  it("stops at the first failure inside tune under debug, carrying the trace tune kept", {

    ## An engine's error, for which tune keeps a backtrace, on the first fit
    ## only: one candidate on one fold, which outside debug the
    ## configuration survives
    real_glmnet <- glmnet::glmnet
    calls       <- 0L
    local_mocked_bindings(glmnet = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) stop("the engine broke")
      real_glmnet(...)
    }, .package = "glmnet")

    contained <- suppressWarnings(run_evaluate("elastic_net", setup))
    expect_identical(status_of(contained), "success")

    calls <- 0L
    err <- expect_error(run_evaluate("elastic_net", setup, debug = TRUE),
                        "a fit failed inside tune", class = "horizons_error_run")
    expect_match(conditionMessage(err), "the engine broke", fixed = TRUE)
    expect_true(any(grepl("glmnet", format(err$trace), fixed = TRUE)))

  })

  it("stops at a step's failure under debug, with the step's own error", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    expect_error(run_evaluate("rf", setup, selection = step_selection, debug = TRUE), "boom from step", fixed = TRUE,
                 class = "recipes_error_step")

  })

})

describe("evaluate_single_config() records the warnings tune kept in .notes", {

  setup <- make_failure_setup()

  it("carries a recipe step's prep warning into the results row", {

    local_mocked_bindings(build_recipe = warning_recipe, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)
    warns  <- warnings_of(result)

    expect_identical(status_of(result), "success")
    expect_true(any(grepl("Non-positive values in selected variable", warns, fixed = TRUE)))

  })

  it("records each message once across the captured warnings, CV and the test set", {

    local_mocked_bindings(build_recipe = warning_recipe, .package = "horizons")

    ## rf preps the recipe outside tune to finalize mtry, so the same warning
    ## arrives captured in full, as a note from every fold, and as a note
    ## from the final fit on the test set.
    warns <- warnings_of(run_evaluate("rf", setup, selection = step_selection))

    non_positive <- grep("Non-positive values in selected variable", warns, fixed = TRUE)
    no_box_cox   <- grep("No Box-Cox transformation could be estimated", warns, fixed = TRUE)

    expect_length(non_positive, 1L)
    expect_length(no_box_cox, 1L)
    expect_match(warns[non_positive], "(3 of 3 folds; test set)", fixed = TRUE)

    ## One line, cleaned: no cli wrapping or bullets survive.
    expect_false(any(grepl("\n", warns)))

  })

  it("puts a step's warning on the row with the folds that raised it, when it warned on some folds only", {

    ## Two indicator columns, each constant on one fold's analysis rows:
    ## step_corr() warns of the correlation it cannot compute on those two
    ## folds' preps, and on neither the whole training part nor the third
    ids_of <- function(i) setup$folds$splits[[1]]$data$sample_id[rsample::complement(setup$folds$splits[[i]])]

    local_mocked_bindings(build_recipe = function(config_row, train_data, role_map, ..., transformed = FALSE) {
      mock_recipe(train_data, role_map, transformed) |>
        recipes::step_mutate(z1 = as.numeric(sample_id %in% !!ids_of(1)),
                             z2 = as.numeric(sample_id %in% !!ids_of(2))) |>
        recipes::step_corr(recipes::all_predictors())
    }, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)
    shown  <- grep("The correlation matrix has missing values", warnings_of(result),
                   fixed = TRUE, value = TRUE)

    expect_identical(status_of(result), "success")
    expect_length(shown, 1L)
    expect_match(shown, "2 of 3 folds)", fixed = TRUE)

  })

})

describe("evaluate_single_config() fails a configuration whose final fit fails (#102)", {

  setup <- make_failure_setup()

  it("fails it with the step's class when the recipe fails on the whole training set", {

    ## Tuning succeeds on the smaller analysis sets; last_fit()'s prep on the
    ## training part fails, and the prep outside tune reproduces it
    local_mocked_bindings(build_recipe = test_set_failing_recipe, .package = "horizons")

    result <- run_evaluate("elastic_net", setup, selection = step_selection)

    expect_identical(status_of(result), "failed")
    expect_identical(error_of(result),
                     "Recipe preparation failed: boom on the full training set (in `step_mutate()`)")
    expect_identical(error_note(result)$class, "simpleError")
    ## A reading that was not taken is not a row
    for (table in c("metrics", "params", "candidates")) expect_identical(nrow(result[[table]]), 0L, label = table)

  })

  it("fails it with tune's cause when the engine fails on the training part", {

    real_glmnet <- glmnet::glmnet
    local_mocked_bindings(glmnet = function(x, ...) {
      if (nrow(x) > 25) stop("the engine broke on the training part")
      real_glmnet(x, ...)
    }, .package = "glmnet")

    result <- run_evaluate("elastic_net", setup)

    expect_identical(status_of(result), "failed")
    expect_match(error_of(result),
                 "^Test evaluation failed: the final fit failed \u2014 the engine broke on the training part")
    expect_identical(error_note(result)$class, "horizons_error_run")

  })

})

describe("evaluate_single_config() chooses only among candidates scored on every fold (#101)", {

  setup <- make_failure_setup()

  it("fails a configuration whose every fit failed, saying so before tune's own line", {

    local_mocked_bindings(glmnet = function(...) stop("the engine always breaks"), .package = "glmnet")

    result <- suppressWarnings(run_evaluate("elastic_net", setup))

    expect_identical(status_of(result), "failed")
    expect_match(error_of(result), "^Grid search failed: all models failed during CV \u2014 ")

  })

  it("fails a configuration whose every candidate failed on a fold, rather than ranking it on the rest", {

    ## The engine fails on the one fold whose analysis rows lack the first
    ## training row, for every candidate, and nowhere else: each fold's
    ## recipe is prepped once before tuning, so a failure tune keeps on a
    ## fold is the model's
    local_mocked_bindings(glmnet = fail_without_row_one(setup), .package = "glmnet")

    result <- run_evaluate("elastic_net", setup)

    expect_identical(status_of(result), "failed")
    expect_match(error_of(result),
                 "^Grid search failed: no grid candidate was scored on every fold by rmse \u2014 ")
    expect_match(error_of(result), "boom on one fold", fixed = TRUE)
    expect_match(error_of(result), "1 of 3 folds)", fixed = TRUE)
    expect_identical(error_note(result)$class, "horizons_error_run")
    expect_true(is.na(metric_of(result, "rmse", "cv")))

  })

  it("leaves out a candidate that failed on a fold and chooses among the rest, saying so on the row", {

    ## The engine fails once, on the candidate that would win on its other
    ## folds (mixture 0.05): it is left out, and the complete one is chosen
    real_glmnet <- glmnet::glmnet
    failed      <- FALSE
    local_mocked_bindings(glmnet = function(...) {
      if (!failed && isTRUE(all.equal(list(...)$alpha, 0.05))) {
        failed <<- TRUE
        stop("the engine broke")
      }
      real_glmnet(...)
    }, .package = "glmnet")

    result <- suppressWarnings(run_evaluate("elastic_net", setup))

    expect_identical(status_of(result), "success")
    expect_identical(chosen_params(result)$mixture, 1)
    expect_true(is.finite(metric_of(result, "rmse", "cv")))
    expect_true(any(grepl(
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse: the engine broke (1 of 3 folds).",
      warnings_of(result), fixed = TRUE
    )))

  })

  it("counts a Bayesian result's grid candidate that failed on every fold, reading the grid as iteration 0 (#249)", {

    ## A grid of three, one failing on every fold, then two Bayesian
    ## iterations: the result holds two grid candidates and two proposals
    real_glmnet <- glmnet::glmnet
    local_mocked_bindings(glmnet = function(...) {
      if (isTRUE(all.equal(list(...)$alpha, 0.05))) stop("the engine broke on every fold")
      real_glmnet(...)
    }, .package = "glmnet")

    train <- rsample::training(setup$split)
    wf    <- workflows::workflow() |>
      workflows::add_recipe(recipes::recipe(SOC ~ ., data = train) |>
                              recipes::update_role(sample_id, new_role = "id")) |>
      workflows::add_model(parsnip::linear_reg(penalty = tune::tune(), mixture = tune::tune()) |>
                             parsnip::set_engine("glmnet"))
    grid  <- tibble::tibble(penalty = c(0.01, 0.01, 0.1), mixture = c(0.05, 1, 0.5))

    set.seed(1)
    initial <- suppressWarnings(suppressMessages(tune::tune_grid(wf, setup$folds, grid = grid)))
    bayes   <- suppressWarnings(suppressMessages(tune::tune_bayes(
      wf, setup$folds, initial = initial, iter = 2, control = tune::control_bayes(no_improve = Inf)
    )))

    expect_match(incomplete_note(bayes, "rmse", 3L, n_grid = nrow(grid)),
                 "^1 of 5 candidates was left out of the choice of hyperparameters")

  })

  it("counts a grid candidate that failed on every fold among those left out (#249)", {

    ## tune keeps no metrics for a candidate that fails on every fold, so
    ## only the grid's size can count it
    real_glmnet <- glmnet::glmnet
    local_mocked_bindings(glmnet = function(...) {
      if (isTRUE(all.equal(list(...)$alpha, 0.05))) stop("the engine broke on every fold")
      real_glmnet(...)
    }, .package = "glmnet")

    result <- suppressWarnings(run_evaluate("elastic_net", setup))

    expect_identical(status_of(result), "success")
    expect_identical(chosen_params(result)$mixture, 1)
    expect_true(any(grepl(
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse: the engine broke on every fold (3 of 3 folds).",
      warnings_of(result), fixed = TRUE
    )))

  })

})

describe("fit_single_config() records the cause of a recipe step error", {

  setup <- make_failure_setup()

  it("names the cause and its class when the step fails as the recipe is prepped to bound mtry", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    result <- run_fit("rf", setup, selection = step_selection)

    expect_identical(status_of(result$slice), "failed")
    expect_identical(error_of(result$slice),
                     "Recipe preparation failed: boom from step (in `step_mutate()`)")
    expect_identical(error_note(result$slice)$class, "simpleError")

  })

  it("fails with the step's class when the step fails as a fold's recipe is prepped", {

    ## elastic_net has no mtry, so its recipe is first prepped on the folds,
    ## once each, before the re-tune, and the step's own error ends the
    ## member there
    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    result <- run_fit("elastic_net", setup, selection = step_selection)

    expect_identical(status_of(result$slice), "failed")
    expect_identical(error_of(result$slice),
                     "Fold preparation failed: boom from step (in `step_mutate()`)")
    expect_identical(error_note(result$slice)$class, "simpleError")

    ## It failed before the re-tune started, so there is no start to record
    expect_true(is.na(search_of(result$slice)$warm_start))
    expect_true(is.na(search_of(result$slice)$start_grid_size))

  })

  it("fails with the step's class and words when the step fails only on a fold's rows", {

    ## As in evaluate_single_config(): the bounds prep on the whole training
    ## part passes, and the first fold's prep fails
    local_mocked_bindings(build_recipe = fold_failing_recipe, .package = "horizons")

    result <- run_fit("rf", setup, selection = step_selection)

    expect_identical(status_of(result$slice), "failed")
    expect_identical(error_of(result$slice),
                     "Fold preparation failed: boom on a fold (in `step_mutate()`)")
    expect_identical(error_note(result$slice)$class, "simpleError")

  })

  it("lets a tripwire in a step through, whether the bounds or a fold's prep raises it", {

    local_mocked_bindings(build_recipe = tripwire_recipe, .package = "horizons")

    for (model in c("rf", "elastic_net")) {

      err <- expect_error(run_fit(model, setup, selection = step_selection), "Rows misaligned.", fixed = TRUE)
      expect_true(rlang::cnd_inherits(err, "horizons_error_internal"), label = model)

    }

  })

  it("keeps the failure's backtrace on the member only under keep_traces", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    kept <- run_fit("rf", setup, selection = step_selection, keep_traces = TRUE)
    expect_type(error_note(kept$slice)$trace[[1]], "character")
    expect_gt(length(error_note(kept$slice)$trace[[1]]), 0L)

    expect_null(error_note(run_fit("rf", setup, selection = step_selection)$slice)$trace[[1]])

  })

  it("stops at the first failure inside tune under debug, carrying the trace tune kept", {

    ## An engine's error, for which tune keeps a backtrace, on the first fit
    ## only: one candidate on one fold, which outside debug the member
    ## survives
    real_glmnet <- glmnet::glmnet
    calls       <- 0L
    local_mocked_bindings(glmnet = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) stop("the engine broke")
      real_glmnet(...)
    }, .package = "glmnet")

    contained <- suppressWarnings(run_fit("elastic_net", setup))
    expect_identical(status_of(contained$slice), "success")

    calls <- 0L
    err <- expect_error(run_fit("elastic_net", setup, debug = TRUE),
                        "a fit failed inside tune", class = "horizons_error_run")
    expect_match(conditionMessage(err), "the engine broke", fixed = TRUE)
    expect_true(any(grepl("glmnet", format(err$trace), fixed = TRUE)))

  })

  it("stops at a step's failure under debug, with the step's own error", {

    local_mocked_bindings(build_recipe = failing_recipe, .package = "horizons")

    expect_error(run_fit("rf", setup, selection = step_selection, debug = TRUE), "boom from step", fixed = TRUE,
                 class = "recipes_error_step")

  })

})

describe("fit_single_config() chooses only among candidates scored on every fold, and fails a member that missed one (#101)", {

  setup <- make_failure_setup()

  it("fails a member whose every warm-start candidate failed on a fold, rather than choosing on the rest", {

    ## The engine fails on one fold for every candidate (fail_without_row_one())
    local_mocked_bindings(glmnet = fail_without_row_one(setup), .package = "glmnet")

    result <- run_fit("elastic_net", setup)

    expect_identical(status_of(result$slice), "failed")
    expect_match(error_of(result$slice),
                 "^Warm-start grid search failed: no grid candidate was scored on every fold by rmse \u2014 ")
    expect_match(error_of(result$slice), "boom on one fold", fixed = TRUE)
    expect_match(error_of(result$slice), "1 of 3 folds)", fixed = TRUE)
    expect_identical(error_note(result$slice)$class, "horizons_error_run")

  })

  it("leaves out a candidate that failed on a fold and chooses among the rest, saying so on the row", {

    ## The engine fails once, on the candidate that would win on its other
    ## folds (mixture 0.05): it is left out, and the complete one is chosen
    real_glmnet <- glmnet::glmnet
    failed      <- FALSE
    local_mocked_bindings(glmnet = function(...) {
      if (!failed && isTRUE(all.equal(list(...)$alpha, 0.05))) {
        failed <<- TRUE
        stop("the engine broke")
      }
      real_glmnet(...)
    }, .package = "glmnet")

    result <- suppressWarnings(run_fit("elastic_net", setup))

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$mixture, 1)
    expect_true(any(grepl(
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse: the engine broke (1 of 3 folds).",
      warnings_of(result$slice), fixed = TRUE
    )))

  })

  it("counts a warm-start grid candidate that failed on every fold among those left out (#249)", {

    real_glmnet <- glmnet::glmnet
    local_mocked_bindings(glmnet = function(...) {
      if (isTRUE(all.equal(list(...)$alpha, 0.05))) stop("the engine broke on every fold")
      real_glmnet(...)
    }, .package = "glmnet")

    result <- suppressWarnings(run_fit("elastic_net", setup))

    expect_identical(status_of(result$slice), "success")
    expect_identical(chosen_params(result$slice)$mixture, 1)
    expect_true(any(grepl(
      "1 of 2 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse: the engine broke on every fold (3 of 3 folds).",
      warnings_of(result$slice), fixed = TRUE
    )))

  })

  it("counts a candidate the warm-start search proposed and tune dropped among those left out", {

    ## tune's try() catches the error and logs "Couldn't estimate performance",
    ## and the search then stops on an error of its own
    in_search  <- FALSE
    real_grid  <- tune::tune_grid
    real_bayes <- tune::tune_bayes
    local_mocked_bindings(
      tune_grid = function(...) {
        if (in_search) stop("the candidate's resampling broke")
        real_grid(...)
      },
      tune_bayes = function(...) {
        in_search <<- TRUE
        on.exit(in_search <<- FALSE)
        real_bayes(...)
      },
      .package = "tune"
    )

    result <- fit_single_config(
      config_row          = make_failure_config("elastic_net"),
      split_F             = setup$split,
      cv_resamples        = setup$folds,
      role_map            = setup$role_map,
      best_params_eval    = NULL,
      final_bayesian_iter = 2L,
      grid_size           = 2,
      seed                = 42L
    )

    expect_identical(status_of(result$slice), "success")
    expect_true(any(grepl("The warm-start Bayesian search failed", warnings_of(result$slice), fixed = TRUE)))
    expect_true(any(grepl(
      "1 of 3 candidates was left out of the choice of hyperparameters, not being scored on every fold by rmse.",
      warnings_of(result$slice), fixed = TRUE
    )))

  })

  it("fails a member whose out-of-fold fits missed a fold, rather than keeping predictions without it", {

    ## The engine fails on one fold, and only while the out-of-fold
    ## predictions are made, so the re-tune chose its candidate on every fold
    oof    <- new.env()
    oof$on <- FALSE

    fails_on_a_fold <- fail_without_row_one(setup, "boom on one out-of-fold fit")
    real_glmnet     <- glmnet::glmnet
    local_mocked_bindings(glmnet = function(x, y, ...) {
      if (oof$on) fails_on_a_fold(x, y, ...) else real_glmnet(x, y, ...)
    }, .package = "glmnet")

    real_resamples <- tune::fit_resamples
    local_mocked_bindings(fit_resamples = function(...) {
      oof$on <- TRUE
      on.exit(oof$on <- FALSE)
      real_resamples(...)
    }, .package = "tune")

    result <- run_fit("elastic_net", setup)

    expect_identical(status_of(result$slice), "failed")
    expect_match(error_of(result$slice),
                 "^OOF predictions failed: out-of-fold predictions are missing for a fold \u2014 ")
    expect_match(error_of(result$slice), "boom on one out-of-fold fit", fixed = TRUE)
    expect_match(error_of(result$slice), "1 of 3 folds)", fixed = TRUE)
    expect_null(result$cv_predictions)

  })

})

describe("fit_single_config() records the warnings tune kept in .notes", {

  setup <- make_failure_setup()

  it("carries a recipe step's prep warning from the re-tune into the member's warnings, recording each message once across the captured warnings, re-tune and OOF folds", {

    local_mocked_bindings(build_recipe = warning_recipe, .package = "horizons")

    ## Every warning of the member is recorded on it, the fold metrics' too
    ## (#102): none reaches the caller
    expect_no_warning(result <- run_fit("rf", setup, selection = step_selection))
    warns <- warnings_of(result$slice)

    expect_identical(status_of(result$slice), "success")
    expect_true(any(grepl("Non-positive values in selected variable.*of 3 folds",
                          warnings_of(result$slice))))

    non_positive <- grep("Non-positive values in selected variable", warns, fixed = TRUE)

    expect_length(non_positive, 1L)
    expect_match(warns[non_positive], "(3 of 3 folds)", fixed = TRUE)
    expect_false(any(grepl("\n", warns)))

  })

})

## ---------------------------------------------------------------------------
## The note readers, on hand-written notes
## ---------------------------------------------------------------------------

describe("tune_note_messages() and tune_failure_cause()", {

  results <- fake_tune_results(
    fold_notes(c("warning", "warning", "warning", "error"),
               c("w common", "w common", "rare", "e main")),
    fold_notes(c("warning", "warning", "error"),
               c("w common", "40 samples were requested but there were 20 rows", "e main")),
    fold_notes(c("warning", "warning", "error"),
               c("w common", "40 samples were requested but there were 21 rows", "e other"))
  )

  it("gives one line per distinct message, most frequent first, with its folds", {

    expect_identical(
      tune_note_messages(results, type = "warning"),
      c("w common (3 of 3 folds)",
        "40 samples were requested but there were 20 rows (2 of 3 folds; numbers vary)",
        "rare (1 of 3 folds)")
    )

  })

  it("names the most frequent error and counts the others", {

    expect_identical(tune_failure_cause(results),
                     "e main (2 of 3 folds), plus 1 other distinct error")

    several <- fake_tune_results(fold_notes("error", "e main"), fold_notes("error", "e main"),
                                 fold_notes("error", "e second"), fold_notes("error", "e third"))

    expect_identical(tune_failure_cause(several),
                     "e main (2 of 4 folds), plus 2 other distinct errors")

  })

  it("reads a rendered error chain in a note", {

    chained <- fake_tune_results(
      fold_notes("error", "Error in `step_mutate()`:\nCaused by error in `s()`:\n! boom"),
      fold_notes()
    )

    expect_identical(tune_failure_cause(chained), "boom (in `step_mutate()`; 1 of 2 folds)")

  })

  it("is empty when there are no notes of the type", {

    quiet <- fake_tune_results(fold_notes("warning", "only a warning"), fold_notes())

    expect_identical(tune_note_messages(quiet, type = "error"), character(0))
    expect_null(tune_failure_cause(quiet))

  })

  it("says so, rather than reading as clean, when the notes cannot be read", {

    lines <- tune_note_messages(list(), type = "warning")

    expect_length(lines, 1L)
    expect_match(lines, "^tune's notes could not be read: ")

    ## The error tune raised reading them is the reason given
    local_mocked_bindings(collect_notes = function(...) stop("the notes were lost"), .package = "tune")
    expect_identical(tune_note_messages(list(), type = "warning"),
                     "tune's notes could not be read: the notes were lost")

    ## Notes of another shape are as unreadable
    local_mocked_bindings(collect_notes = function(...) tibble::tibble(x = 1), .package = "tune")
    expect_identical(tune_note_messages(list(), type = "warning"),
                     "tune's notes could not be read: they have no type and note columns")

  })

})

describe("the notes of the chosen candidate (#109)", {

  it("keeps the recipe's notes, the grid notes of the candidate's model stages, and its iteration's", {

    notes <- tibble::tibble(
      id       = c("Fold1", "Fold1", "Fold2", "Fold1", "Fold2", "Fold1", "Fold3"),
      .iter    = c(0L, 0L, 0L, 2L, 1L, 2L, 2L),
      location = c("preprocessor 1/1", "preprocessor 1/1, model 1/3", "preprocessor 1/1, model 2/3",
                   "preprocessor 1/1, model 1/1", "preprocessor 1/1, model 1/1",
                   "internal", "internal"),
      type     = "warning",
      note     = paste("note", 1:7)
    )

    ## A grid candidate in model stage 2, with a metric missing on Fold1
    grid_candidate <- list(iter = 0L, model_stages = 2L, na_folds = "Fold1")
    expect_identical(notes_of(notes, grid_candidate),
                     c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))

    ## The candidate of the second Bayesian iteration, missing a metric on Fold3
    bayes_candidate <- list(iter = 2L, model_stages = NULL, na_folds = "Fold3")
    expect_identical(notes_of(notes, bayes_candidate),
                     c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, TRUE))

  })

  it("maps a grid note to its candidate through the grid's own order, which tune numbers its model stages by", {

    ## The canary for tune's numbering: the grid's input order differs from
    ## .config's (mtry = 50, min_n = 5 is model 1/4 and pre0_mod4_post0), and
    ## only the mtry = 50 candidates warn, ranger capping mtry at the six
    ## predictors. If tune numbered stages in .config order, the warning
    ## would land on mtry = 2.
    set.seed(1)
    d <- as.data.frame(matrix(stats::rnorm(60 * 6), 60, 6,
                              dimnames = list(NULL, paste0("x", 1:6))))
    d$y   <- d$x1 + stats::rnorm(60, sd = 0.5)
    folds <- rsample::vfold_cv(d, v = 3)

    wf <- workflows::workflow() |>
      workflows::add_recipe(recipes::recipe(y ~ ., data = d)) |>
      workflows::add_model(parsnip::rand_forest(mtry = tune::tune(), min_n = tune::tune(), trees = 20) |>
                             parsnip::set_engine("ranger") |>
                             parsnip::set_mode("regression"))

    grid <- tibble::tibble(mtry = c(50L, 2L, 50L, 3L), min_n = c(5L, 5L, 2L, 2L))
    res  <- suppressWarnings(suppressMessages(
      tune::tune_grid(wf, folds, grid = grid, control = tune::control_grid(verbose = FALSE))
    ))

    cm     <- tune::collect_metrics(res)
    params <- function(mtry, min_n) {
      unique(cm[cm$mtry == mtry & cm$min_n == min_n, c("mtry", "min_n", ".config")])
    }
    warned <- function(mtry, min_n) {
      cand  <- candidate_of(res, params(mtry, min_n), grid, wf)
      lines <- render_warning_log(tune_note_records(res, candidate = cand))
      any(grepl("columns were requested", lines, fixed = TRUE))
    }

    expect_identical(params(50L, 5L)$.config, "pre0_mod4_post0")
    expect_true(warned(50L, 5L))
    expect_true(warned(50L, 2L))
    expect_false(warned(2L, 5L))
    expect_false(warned(3L, 2L))

    ## A mapped candidate adds no line saying its warnings are the grid's
    expect_null(unmapped_line(candidate_of(res, params(2L, 5L), grid, wf)))

    ## A schedule of another shape keeps every grid note, with the reason,
    ## rather than failing: the schedule is tune's developer interface
    local_mocked_bindings(schedule_grid = function(...) tibble::tibble(stage = 1L), .package = "tune")
    cand <- candidate_of(res, params(2L, 5L), grid, wf)
    expect_null(cand$model_stages)
    expect_identical(cand$unmapped, "tune's grid schedule has no model_stage column")
    expect_identical(unmapped_line(cand),
                     paste0("The warnings of every grid candidate are shown, not only the chosen one's: ",
                            "tune's grid schedule has no model_stage column."))

    local_mocked_bindings(schedule_grid = function(...) tibble::tibble(model_stage = list(tibble::tibble(mtry = 2L))),
                          .package = "tune")
    expect_identical(candidate_of(res, params(2L, 5L), grid, wf)$unmapped,
                     "tune's grid schedule has no predict_stage column")

    stage <- tibble::tibble(mtry = 2L, trees = 20L,
                            predict_stage = list(tibble::tibble(post_stage = list(tibble::tibble()))))
    local_mocked_bindings(schedule_grid = function(...) tibble::tibble(model_stage = list(stage)),
                          .package = "tune")
    expect_identical(candidate_of(res, params(2L, 5L), grid, wf)$unmapped,
                     "tune's grid schedule has parameters the candidate lacks: trees")

    ## A tuned recipe makes several preprocessor stages: every model note kept
    local_mocked_bindings(schedule_grid = function(...) tibble::tibble(model_stage = list(stage, stage)),
                          .package = "tune")
    cand <- candidate_of(res, params(2L, 5L), grid, wf)
    expect_null(cand$model_stages)
    expect_null(cand$unmapped)

  })

  it("holds every count of a PLS grid in one model stage, num_comp being a submodel, so the stage's notes reach each count", {

    ## The canary for the submodel's shape: one fit a fold, at the grid's
    ## largest count, which pls_fit() caps at the eight predictors. Read for
    ## any count the stage's note is there, which is why the runners leave
    ## the PLS cap off and read it for the chosen count (pls_cap_records()).
    set.seed(1)
    d <- as.data.frame(matrix(stats::rnorm(40 * 8), 40, 8, dimnames = list(NULL, paste0("x", 1:8))))
    d$y   <- d$x1 + stats::rnorm(40, sd = 0.5)
    folds <- rsample::vfold_cv(d, v = 3)
    wf    <- fold_workflow(define_model_spec("plsr"), "y")
    grid  <- tibble::tibble(num_comp = c(2L, 12L, 5L))

    expect_identical(nrow(tune::schedule_grid(grid, wf)$model_stage[[1]]), 1L)

    res <- suppressMessages(tune::tune_grid(wf, folds, grid = grid,
                                            control = tune::control_grid(verbose = FALSE)))
    cm  <- tune::collect_metrics(res)
    two <- unique(cm[cm$num_comp == 2L, c("num_comp", ".config")])

    expect_identical(grid_model_stages(grid, wf, two), 1L)

    lines <- render_warning_log(tune_note_records(res, candidate = candidate_of(res, two, grid, wf)))
    expect_true(any(grepl("PLS fitted 8 components, not the 12 asked for", lines, fixed = TRUE)))

  })

})

describe("render_warning_log()", {

  it("merges a captured warning with the same message from notes and the test set", {

    cv <- fake_tune_results(fold_notes("warning", "careful: 3 columns"),
                            fold_notes("warning", "careful: 3 columns"))

    last_fit_notes <- fake_tune_results(fold_notes("warning", "careful: 3 columns"))
    last_fit_notes$id <- NULL

    log <- dplyr::bind_rows(
      text_records(list("! careful:\n3 columns", "! careful:\n3 columns")),
      tune_note_records(cv, "warning", scope = "cv"),
      tune_note_records(last_fit_notes, "warning", scope = "test set")
    )

    expect_identical(render_warning_log(log), "careful: 3 columns (2 of 2 folds; test set)")

  })

  it("shows the notices, the five most frequent messages, and counts the rest", {

    log <- dplyr::bind_rows(
      text_records(c(rep("often", 5), rep("second", 4), rep("third", 3),
                     "a", "b", "c", "d")),
      text_records("a package notice", pinned = TRUE)
    )

    expect_identical(
      render_warning_log(log),
      c("a package notice", "often", "second", "third", "a", "b",
        "2 more distinct warnings not shown.")
    )

  })

  it("is NULL when there is nothing to report", {

    expect_null(render_warning_log(new_warning_log()))

  })

  it("merges a warning a unit caught with the same note, pins the package's own, and leaves out tune's all-failed warning", {

    cv <- fake_tune_results(fold_notes("warning", "careful: 3 columns"),
                            fold_notes("warning", "careful: 3 columns"))

    caught <- run_unit({
      warning("careful: 3 columns")
      warning("All models failed. Run `show_notes(.Last.tune.result)` for more information.")
      warn_in_unit("substitution", "Kept the grid's choice.")
    }, "configuration", "cfg_1")$records

    log <- dplyr::bind_rows(unit_warning_records(caught),
                            tune_note_records(cv, "warning", scope = "cv"))

    expect_identical(render_warning_log(log),
                     c("Kept the grid's choice.", "careful: 3 columns (2 of 2 folds)"))

  })

})


## ---------------------------------------------------------------------------
## A fold prep that fails in the run's stage
## ---------------------------------------------------------------------------
## evaluate() builds each fold prep once, before any configuration runs, and
## each configuration of that prep reads it: a prep that fails fails each of
## them with its own record, and one of a kind no unit contains stops the
## call from the stage.

describe("evaluate() - a fold prep that fails in the run's stage", {

  ## Three configurations on one correlation prep, across three models, and
  ## one on a PCA prep
  stage_object <- function() {
    obj <- make_eval_object(n = 60, n_wn = 30, n_configs = 4)
    obj$config$configs <- tibble::tibble(
      config_id         = c("cfg_rf", "cfg_enet", "cfg_plsr", "cfg_pca"),
      model             = c("rf", "elastic_net", "plsr", "elastic_net"),
      transformation    = "none",
      preprocessing     = "snv",
      feature_selection = c("correlation", "correlation", "correlation", "pca")
    )
    obj
  }

  ## The correlation prep's recipe with a step that fails on the one fold
  ## whose analysis rows lack a training row, and passes on the training
  ## part and on every bake (those sets are smaller)
  fail_lacking <- function(x, id) {
    if (length(x) > 20 && !id %in% x) stop("boom on one fold")
    rep(0, length(x))
  }

  local_failing_prep <- function(obj, step = function(target) rlang::expr(fail_lacking(sample_id, !!target)),
                                 .env = parent.frame()) {
    drawn  <- draw_eval_split(obj$data$analysis, "SOC", 42L, obj$config$tuning$cv_folds)
    target <- rsample::training(drawn$split)$sample_id[1]
    real   <- build_recipe
    testthat::local_mocked_bindings(build_recipe = function(config_row, train_data, role_map, ..., transformed = FALSE) {
      rec <- real(config_row, train_data, role_map, ..., transformed = transformed)
      if (isTRUE(transformed) && identical(config_row$feature_selection, "correlation")) {
        rec <- recipes::step_mutate(rec, boom = !!step(target))
      }
      rec
    }, .env = .env)
  }

  it("fails each configuration of a prep that failed on one fold, with the step's class and words, and no other", {

    skip_unless_slow_tier()

    obj <- stage_object()
    local_failing_prep(obj)

    ev   <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                      control = control_horizons(verbose = FALSE, breaker = FALSE)))
    rows <- ev$evaluation$results

    corr   <- rows[rows$config_id != "cfg_pca", ]
    errors <- error_note(ev$evaluation, corr$config_id)
    expect_true(all(corr$status == "failed"))
    expect_identical(errors$config_id, corr$config_id)
    expect_identical(errors$note, rep("Fold preparation failed: boom on one fold (in `step_mutate()`)", 3L))
    expect_identical(errors$class, rep("simpleError", 3L))
    expect_identical(rows$status[rows$config_id == "cfg_pca"], "success")

  })

  it("does not trip the breaker on its configurations, three across three models but on one feature selection, run first: the rest run", {

    obj <- stage_object()
    local_failing_prep(obj)

    ev   <- suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L, control = control_horizons(verbose = FALSE)))
    rows <- ev$evaluation$results

    expect_identical(rows$status, c("failed", "failed", "failed", "success"))
    expect_identical(ev$evaluation$best_config, "cfg_pca")

  })

  it("stops the call from the stage, before any configuration runs, on an error of a kind no unit contains", {

    obj <- stage_object()
    local_failing_prep(obj, step = function(target) {
      rlang::expr(horizons:::abort_horizons("Rows misaligned.", kind = "internal"))
    })
    ran <- 0L
    local_mocked_bindings(evaluate_single_config = function(...) {
      ran <<- ran + 1L
      rlang::abort("ran")
    })

    err <- expect_error(suppressWarnings(evaluate(obj, seed = 42L, control = control_horizons(verbose = FALSE))),
                        "Rows misaligned.", fixed = TRUE)

    expect_true(rlang::cnd_inherits(err, "horizons_error_internal"))
    expect_identical(ran, 0L)

  })

})
