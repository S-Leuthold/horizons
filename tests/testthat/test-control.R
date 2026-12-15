## ---------------------------------------------------------------------------
## Tests: control_horizons() and resolve_control()
## ---------------------------------------------------------------------------
## The constructor checks what it is given; resolve_control() gives each verb
## its own fields with the defaults filled in, and refuses a field set that
## the verb does not use. The verbs' use of the fields is tested with each
## verb.


describe("control_horizons()", {

  it("has one argument per row of the field table, every one NULL by default", {

    ctrl <- control_horizons()

    expect_s3_class(ctrl, "horizons_control")
    expect_identical(names(formals(control_horizons)), c("...", names(CONTROL_FIELDS)))
    expect_identical(names(ctrl), names(CONTROL_FIELDS))
    expect_true(all(vapply(unclass(ctrl), is.null, logical(1))))

  })

  it("names only verbs that take a control object", {

    used <- unique(unlist(lapply(CONTROL_FIELDS, `[[`, "verbs")))

    expect_true(all(used %in% CONTROL_VERBS))

    for (verb in CONTROL_VERBS) {
      expect_true("control" %in% names(formals(get(verb))), label = verb)
    }

  })

  it("refuses a value outside each field's domain, naming the field", {

    bad <- list(
      allow_par              = "yes",
      workers_per_config     = 0,
      optimize_order         = "yes",
      verbose                = NA,
      output_dir             = "",
      debug                  = 1,
      breaker                = 1,
      keep_traces            = c(TRUE, FALSE),
      chunk_size             = 0.5,
      min_calib_rows         = 1,
      min_ad_rows            = "10",
      min_cv_above_test_rows = -5,
      isolate                = "no",
      threads                = 0,
      no_improve             = 0,
      response_bound         = "yes",
      min_resemblance_rows   = NA_real_
    )

    expect_setequal(names(bad), names(CONTROL_FIELDS))

    for (field in names(bad)) {

      err <- expect_error(do.call(control_horizons, bad[field]),
                          class = "horizons_error_input", label = field)
      expect_match(conditionMessage(err), field, fixed = TRUE, label = field)

    }

  })

  it("takes threads as a whole number of at least 1, for evaluate() and fit(), defaulting to one", {

    expect_identical(control_horizons(threads = 4)$threads, 4)

    for (bad in list(0, 2.5, TRUE, NA_integer_, c(2, 4), "4")) {
      expect_error(control_horizons(threads = bad), "threads", class = "horizons_error_input",
                   label = deparse1(bad))
    }

    expect_identical(CONTROL_FIELDS$threads$verbs, c("evaluate", "fit"))
    expect_identical(resolve_control(NULL, "evaluate")$threads, ENGINE_THREADS)
    expect_identical(resolve_control(NULL, "fit")$threads, 1L)
    expect_error(resolve_control(control_horizons(threads = 2), "ensemble"), "threads",
                 class = "horizons_error_input")

  })

  it("refuses threads above one on a parallel run, and takes them on a sequential one", {

    err <- expect_error(check_threads_sequential(resolve_control(control_horizons(allow_par = TRUE, threads = 4), "fit")),
                        class = "horizons_error_input")
    msg <- gsub("\\s+", " ", conditionMessage(err))
    expect_match(msg, "`control_horizons(threads = 4)` is for a run in this session", fixed = TRUE)
    ## The rule, which holds wherever the run goes (under debug, or on fewer
    ## than two daemons, it runs in this session)
    expect_match(msg, "with `allow_par = TRUE` every engine fits on one thread, since the cores a parallel run uses are the mirai daemons set.",
                 fixed = TRUE)
    expect_match(msg, "set more daemons with `mirai::daemons(n)`", fixed = TRUE)

    expect_null(check_threads_sequential(resolve_control(control_horizons(threads = 4), "evaluate")))
    expect_null(check_threads_sequential(resolve_control(control_horizons(allow_par = TRUE), "evaluate")))

  })

  it("takes no_improve as a whole number of at least 1 or FALSE, for evaluate() and fit(), defaulting to 10", {

    expect_identical(control_horizons(no_improve = 1L)$no_improve, 1L)
    expect_false(control_horizons(no_improve = FALSE)$no_improve)

    for (bad in list(0, 2.5, TRUE, NA_integer_, c(3, 4), "5")) {
      expect_error(control_horizons(no_improve = bad), "no_improve", class = "horizons_error_input",
                   label = deparse1(bad))
    }

    expect_identical(CONTROL_FIELDS$no_improve$verbs, c("evaluate", "fit"))
    expect_identical(resolve_control(NULL, "evaluate")$no_improve, BAYES_NO_IMPROVE_DEFAULT)
    expect_identical(resolve_control(NULL, "fit")$no_improve, 10L)
    expect_error(resolve_control(control_horizons(no_improve = 3), "ensemble"), "no_improve",
                 class = "horizons_error_input")

  })

  it("takes response_bound as TRUE or FALSE, for evaluate() and fit(), defaulting to TRUE, and leaves it to the fitted object in ensemble()", {

    expect_false(control_horizons(response_bound = FALSE)$response_bound)

    for (bad in list(NA, 1, "FALSE", c(TRUE, FALSE))) {
      expect_error(control_horizons(response_bound = bad), "response_bound", class = "horizons_error_input",
                   label = deparse1(bad))
    }

    expect_identical(CONTROL_FIELDS$response_bound$verbs, c("evaluate", "fit"))
    expect_true(resolve_control(NULL, "evaluate")$response_bound)
    expect_true(resolve_control(NULL, "fit")$response_bound)
    expect_null(resolve_control(NULL, "ensemble")$response_bound)

    for (verb in c("ensemble", "select_training")) {
      expect_error(resolve_control(control_horizons(response_bound = FALSE), verb), "response_bound",
                   class = "horizons_error_input", label = verb)
    }

  })

  it("takes its fields by name only", {

    expect_error(control_horizons(TRUE), "1 value was passed by position",
                 class = "horizons_error_input")
    expect_error(control_horizons(alow_par = TRUE), "no field alow_par",
                 class = "horizons_error_input")

  })

  it("takes workers_per_config as a whole number of at least 1 and optimize_order as TRUE or FALSE, for evaluate() and fit(), defaulting to 1 and TRUE", {

    expect_identical(control_horizons(workers_per_config = 5L)$workers_per_config, 5L)
    expect_false(control_horizons(optimize_order = FALSE)$optimize_order)

    ## Each refusal is an input error naming the field and what it got
    ## 3e9 is a whole number past R's integer range, which no count can hold
    for (bad in list(0, -1, 2.5, 3e9, NA, NA_integer_, "2", TRUE, c(2, 4))) {
      err <- expect_error(control_horizons(workers_per_config = bad), class = "horizons_error_input",
                          label = deparse1(bad))
      expect_match(conditionMessage(err), "`workers_per_config` must be a whole number", fixed = TRUE,
                   label = deparse1(bad))
    }

    for (bad in list(NA, 1, "TRUE", c(TRUE, FALSE))) {
      expect_error(control_horizons(optimize_order = bad), "`optimize_order` must be", fixed = TRUE,
                   class = "horizons_error_input", label = deparse1(bad))
    }

    for (field in c("workers_per_config", "optimize_order")) {
      expect_identical(CONTROL_FIELDS[[field]]$verbs, c("evaluate", "fit"), label = field)
    }

    expect_identical(resolve_control(NULL, "evaluate")$workers_per_config, 1L)
    expect_identical(resolve_control(NULL, "fit")$workers_per_config, 1L)
    expect_true(resolve_control(NULL, "evaluate")$optimize_order)
    expect_true(resolve_control(NULL, "fit")$optimize_order)

    expect_error(resolve_control(control_horizons(workers_per_config = 2L), "ensemble"),
                 "workers_per_config: evaluate(), fit()", fixed = TRUE, class = "horizons_error_input")
    expect_error(resolve_control(control_horizons(optimize_order = FALSE), "select_training"),
                 "optimize_order: evaluate(), fit()", fixed = TRUE, class = "horizons_error_input")

  })

  it("refuses parallelize_over and inner_daemons, which workers_per_config and optimize_order replace, as fields it does not have", {

    for (field in c("parallelize_over", "inner_daemons")) {
      err <- expect_error(do.call(control_horizons, stats::setNames(list("configs"), field)),
                          class = "horizons_error_input", label = field)
      expect_match(conditionMessage(err), paste0("It has no field ", field, "."), fixed = TRUE, label = field)
    }

  })

  it("floors each row minimum at what its computation needs", {

    ## A 90% split-conformal interval needs 9 calibration rows
    expect_error(control_horizons(min_calib_rows = 8L), "larger than or equal to 9",
                 class = "horizons_error_input")
    expect_identical(control_horizons(min_calib_rows = 9L)$min_calib_rows, 9L)

    expect_error(control_horizons(min_cv_above_test_rows = 4L), "larger than or equal to 5",
                 class = "horizons_error_input")
    expect_error(control_horizons(min_ad_rows = 1L), "larger than or equal to 2",
                 class = "horizons_error_input")

  })

  it("names the CV-above-test check's minimum min_cv_above_test_rows: at least 5, 10 by default, and no other name", {

    expect_true("min_cv_above_test_rows" %in% names(CONTROL_FIELDS))
    expect_identical(resolve_control(NULL, "fit")$min_cv_above_test_rows, 10L)
    expect_identical(control_horizons(min_cv_above_test_rows = 5L)$min_cv_above_test_rows, 5L)
    expect_error(control_horizons(min_cv_above_test_rows = 4L), "larger than or equal to 5",
                 class = "horizons_error_input")

    ## The check's former name is not a field
    expect_false("min_degradation_rows" %in% names(CONTROL_FIELDS))
    expect_error(control_horizons(min_degradation_rows = 10L), "no field min_degradation_rows",
                 fixed = TRUE, class = "horizons_error_input")

  })

  it("takes FALSE or a whole number of at least 2 as the breaker", {

    expect_false(control_horizons(breaker = FALSE)$breaker)
    expect_identical(control_horizons(breaker = 5L)$breaker, 5L)

    ## Each refusal names what it was given
    expect_error(control_horizons(breaker = TRUE), "whole number of at least 2, not TRUE\\.",
                 class = "horizons_error_input")
    expect_error(control_horizons(breaker = 2.5), "not 2\\.5\\.", class = "horizons_error_input")
    expect_error(control_horizons(breaker = c(3, 4)), "not a double\\s+vector",
                 class = "horizons_error_input")

  })

  it("words a refusal as the user's call, naming the field", {

    expect_snapshot(control_horizons(min_calib_rows = 8L), error = TRUE)
    expect_snapshot(control_horizons(TRUE, alow_par = TRUE), error = TRUE)
    expect_snapshot(control_horizons(workers_per_config = 2.5), error = TRUE)
    expect_snapshot(evaluate(make_eval_object(), control = control_horizons(chunk_size = 10L)),
                    error = TRUE)
    expect_snapshot(evaluate(make_eval_object(), control = list(allow_par = TRUE)), error = TRUE)

    ctrl <- control_horizons()
    ctrl$alow_par <- TRUE
    expect_snapshot(evaluate(make_eval_object(), control = ctrl), error = TRUE)

  })

  it("prints the fields that are set, and returns the control invisibly", {

    expect_output(print(control_horizons()), "every field at its default")
    expect_output(print(control_horizons(allow_par = TRUE)), "allow_par: TRUE")
    expect_snapshot(print(control_horizons(allow_par = TRUE, workers_per_config = 4L, chunk_size = 10L)))

    ctrl <- control_horizons(allow_par = TRUE)
    expect_invisible(out <- withr::with_output_sink(nullfile(), print(ctrl)))
    expect_identical(out, ctrl)

  })

})


describe("resolve_control()", {

  it("gives each verb its own fields, with the defaults filled in", {

    for (verb in CONTROL_VERBS) {

      resolved <- resolve_control(NULL, verb)
      used     <- names(CONTROL_FIELDS)[vapply(CONTROL_FIELDS, function(f) verb %in% f$verbs, logical(1))]

      expect_s3_class(resolved, "horizons_control")
      expect_identical(names(resolved), used, label = verb)

    }

    fit_ctrl <- resolve_control(NULL, "fit")
    expect_false(fit_ctrl$allow_par)
    expect_false(fit_ctrl$keep_traces)
    expect_identical(fit_ctrl$breaker, BREAKER_FAILURES)
    expect_identical(fit_ctrl$min_calib_rows, N_CALIB_MIN)

  })

  it("keeps a value that is set", {

    resolved <- resolve_control(control_horizons(allow_par = TRUE, min_calib_rows = 12L), "fit")

    expect_true(resolved$allow_par)
    expect_identical(resolved$min_calib_rows, 12L)

  })

  it("refuses a field set that the verb does not use, naming the verbs that do", {

    err <- expect_error(resolve_control(control_horizons(output_dir = "out", chunk_size = 10L), "fit"),
                        class = "horizons_error_input")

    expect_match(conditionMessage(err), "output_dir: evaluate()", fixed = TRUE)
    expect_match(conditionMessage(err), "chunk_size: select_training()", fixed = TRUE)

  })

  it("refuses anything that is not a horizons_control, and a field it does not know", {

    expect_error(resolve_control(list(allow_par = TRUE), "evaluate"), "control_horizons",
                 class = "horizons_error_input")

    ## An edit after the constructor, with a typo
    ctrl <- control_horizons()
    ctrl$alow_par <- TRUE
    expect_error(resolve_control(ctrl, "evaluate"), "field alow_par",
                 class = "horizons_error_input")

  })

  it("reads verbose from horizons.verbose when it is not set, and is verbose without it", {

    ## The suite's setup sets the option to FALSE
    withr::local_options(horizons.verbose = NULL)
    expect_true(resolve_control(NULL, "evaluate")$verbose)

    withr::local_options(horizons.verbose = TRUE)
    expect_true(resolve_control(NULL, "evaluate")$verbose)

    withr::local_options(horizons.verbose = FALSE)
    expect_false(resolve_control(NULL, "evaluate")$verbose)
    expect_true(resolve_control(control_horizons(verbose = TRUE), "evaluate")$verbose)

    ## A bad option is reported as the option's, and a set field still wins
    withr::local_options(horizons.verbose = "loud")
    expect_error(resolve_control(NULL, "evaluate"), "getOption(\"horizons.verbose\")",
                 fixed = TRUE, class = "horizons_error_input")
    expect_false(resolve_control(control_horizons(verbose = FALSE), "evaluate")$verbose)

  })

  it("reads isolate from horizons.isolate when it is not set, for the three verbs that isolate work", {

    withr::local_options(horizons.isolate = NULL)

    for (verb in c("evaluate", "fit", "select_training")) {
      expect_true(resolve_control(NULL, verb)$isolate, label = verb)
    }

    withr::local_options(horizons.isolate = FALSE)
    expect_false(resolve_control(NULL, "fit")$isolate)
    expect_true(resolve_control(control_horizons(isolate = TRUE), "select_training")$isolate)

    ## ensemble() fits no model whose fits are isolated
    expect_null(resolve_control(NULL, "ensemble")$isolate)
    expect_error(resolve_control(control_horizons(isolate = FALSE), "ensemble"),
                 "isolate: evaluate(), fit(), select_training()", fixed = TRUE,
                 class = "horizons_error_input")

    withr::local_options(horizons.isolate = "yes")
    expect_error(resolve_control(NULL, "evaluate"), "getOption(\"horizons.isolate\")",
                 fixed = TRUE, class = "horizons_error_input")

  })

  it("gives fit() the width, as evaluate() has it, with no output_dir (#60)", {

    expect_identical(resolve_control(control_horizons(workers_per_config = 3L), "fit")$workers_per_config, 3L)

    expect_error(resolve_control(control_horizons(output_dir = "out"), "fit"),
                 "output_dir: evaluate()", fixed = TRUE, class = "horizons_error_input")

  })

})
