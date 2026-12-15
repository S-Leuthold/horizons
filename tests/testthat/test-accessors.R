## ---------------------------------------------------------------------------
## Tests: collect_metrics(), collect_notes() and show_best() on an evaluation
## ---------------------------------------------------------------------------

## An evaluation built by hand, so each accessor's result can be read off:
## two configurations that succeeded, one whose search was skipped, and one
## that failed, with a warning and a package note. Values in METRICS' order
## (rmse, rrmse, rsq_trad, ccc, rpd, mae). Built on make_valid_eval()
## (helper-fixtures.R), so it passes the validator the accessors run first.
hand_eval <- function(status = c("success", "success", "search_skipped", "failed")) {

  x   <- make_valid_eval()
  ids <- c("cfg_a", "cfg_b", "cfg_c", "cfg_d")

  tables <- bind_slices(list(
    hand_scored_slice("cfg_a", "SOC", test = c(1.0, 0.1, 0.9, 0.9, 2.0, 0.8), cv = c(1.1, 0.11, 0.88, 0.88, 1.9, 0.9)),
    hand_scored_slice("cfg_b", "SOC", test = c(2.0, 0.2, 0.8, 0.8, 1.5, 1.1), cv = c(0.9, 0.09, 0.78, 0.78, 1.4, 1.2)),
    hand_scored_slice("cfg_c", "SOC", test = c(0.5, 0.05, 0.95, 0.95, 3.0, 0.4), cv = c(0.5, 0.05, 0.95, 0.95, 3.0, 0.4)),
    failed_slice("cfg_d", "SOC", "Grid search failed: boom", class = "simpleError", slot = "evaluation")
  ), "evaluation")

  tables$results$status <- status

  tables$notes <- dplyr::bind_rows(tables$notes, tibble::tibble(
    config_id = c("cfg_a", "cfg_b"), outcome = "SOC", type = c("warning", "note"),
    class = c("simpleWarning", NA_character_), note = c("a warning", "a package note"),
    n = c(2L, 1L), trace = list(NULL, NULL)
  ))

  x$config$configs <- valid_config_grid(ids, model = c("rf", "plsr", "cubist", "rf"))
  x$config$configs$preprocessing <- c("raw", "snv", "raw", "sg")
  x$config$n_configs <- length(ids)

  x$evaluation[RESULTS_TABLES]      <- tables
  x$evaluation$metric                  <- "rmse"
  x$evaluation$scoring$settings$metric <- "rmse"
  x$evaluation$best_config             <- "cfg_b"

  x

}

descriptors <- c("model", "transformation", "preprocessing", "feature_selection")

## A real evaluation, built once
build_acc_ev <- function() {

  obj <- make_eval_object(n = 40, n_configs = 2)
  suppressMessages(suppressWarnings(evaluate(obj, prune = FALSE, seed = 42L,
                                             control = control_horizons(verbose = FALSE))))

}

acc_ev <- function() memo_fixture("acc_ev", build_acc_ev)

describe("collect_metrics()", {

  it("returns the stored rows of the sets asked for, with the configurations' descriptors, values untouched", {

    x      <- hand_eval()
    stored <- x$evaluation$metrics

    long <- collect_metrics(x)
    expect_identical(names(long), c("config_id", descriptors, names(stored)[-1]))
    expect_identical(long[names(stored)], stored)

    ## The descriptors are the configuration's own
    at <- match(long$config_id, x$config$configs$config_id)
    expect_identical(long$preprocessing, x$config$configs$preprocessing[at])

    ## Every set by default, the training rows' among them
    expect_identical(unique(long$set), c("cv", "test", "train"))

    ## One set
    cv <- collect_metrics(x, set = "cv")
    expect_identical(unique(cv$set), "cv")
    expect_identical(cv[names(stored)], stored[stored$set == "cv", ])

    train <- collect_metrics(x, set = "train")
    expect_identical(train[names(stored)], stored[stored$set == "train", ])

    ## The failed configuration has no readings
    expect_false("cfg_d" %in% long$config_id)

    ## On a real evaluation too
    ev <- acc_ev()
    expect_identical(collect_metrics(ev)[names(ev$evaluation$metrics)], ev$evaluation$metrics)

  })

  it("gives one row per configuration in the wide layout, each <set>_<metric> cell its stored estimate", {

    x    <- hand_eval()
    wide <- collect_metrics(x, type = "wide")

    columns <- c(paste0("cv_", names(METRICS)), paste0("test_", names(METRICS)), paste0("train_", names(METRICS)))
    expect_identical(names(wide), c("config_id", descriptors, "outcome", "group", columns))
    expect_identical(wide$config_id, c("cfg_a", "cfg_b", "cfg_c"))

    for (s in c("cv", "test", "train")) {
      for (m in names(METRICS)) {
        expect_identical(wide[[paste0(s, "_", m)]], unname(metric_values(x$evaluation, s, m)[wide$config_id]),
                         label = paste(s, m))
      }
    }

    ## One set, its columns only
    expect_identical(names(collect_metrics(x, type = "wide", set = "test"))[-(1:7)], paste0("test_", names(METRICS)))

  })

})

describe("collect_notes()", {

  it("returns the notes of the types asked for, all three by default, with the descriptors", {

    x     <- hand_eval()
    notes <- collect_notes(x)

    expect_identical(names(notes), c("config_id", descriptors, names(x$evaluation$notes)[-1]))
    expect_setequal(notes$type, c("error", "warning", "note"))

    errors <- collect_notes(x, type = "error")
    expect_identical(errors$config_id, "cfg_d")
    expect_identical(errors$note, "Grid search failed: boom")
    expect_identical(errors$class, "simpleError")
    expect_identical(errors$model, "rf")

    expect_identical(collect_notes(x, type = c("warning", "note"))$note, c("a warning", "a package note"))

  })

})

describe("show_best()", {

  it("ranks by the verbs' rule: the successes best first by the metric's direction, capped at n", {

    x <- hand_eval()

    ## RMSE, the evaluation's metric: lower is better, and the configuration
    ## whose search was skipped is left out while some succeeded
    best <- show_best(x)
    expect_identical(best$config_id, c("cfg_b", "cfg_a"))
    expect_identical(best$config_id[1], x$evaluation$best_config)
    expect_identical(names(best), names(collect_metrics(x, type = "wide")))

    ## RPD is maximized
    expect_identical(show_best(x, metric = "rpd")$config_id, c("cfg_a", "cfg_b"))

    expect_identical(show_best(x, n = 1)$config_id, "cfg_b")

    ## When none succeeded, the configurations whose search was skipped
    skipped <- hand_eval(c("search_skipped", "search_skipped", "search_skipped", "failed"))
    expect_identical(show_best(skipped)$config_id, c("cfg_c", "cfg_b", "cfg_a"))

  })

  it("puts best_config first on a real evaluation", {

    ev <- acc_ev()

    expect_identical(show_best(ev)$config_id[1], ev$evaluation$best_config)

  })

})

describe("the accessors on an object they cannot read", {

  it("refuse an evaluation that does not hold this version's tables, as the verbs do", {

    ## The slot as 0.13.0 wrote it: one flat row per configuration, and the
    ## metric under its old name
    old <- hand_eval()
    old$evaluation[c(setdiff(RESULTS_TABLES, "results"), "scoring", "metric")] <- NULL
    old$evaluation$results <- tibble::tibble(config_id = c("cfg_a", "cfg_b", "cfg_c", "cfg_d"), status = "success",
                                             rmse = 1.0, cv_rmse = 1.1)
    old$evaluation$rank_metric <- "rmse"

    ## Refused by the validator: an answer, or any other error, fails here
    refusal <- function(expr) tryCatch({ force(expr); NULL }, error = function(e) e)
    expect_s3_class(refusal(collect_metrics(old)), "horizons_error_validation")
    expect_s3_class(refusal(collect_notes(old)), "horizons_error_validation")
    expect_s3_class(refusal(show_best(old)), "horizons_error_validation")
    expect_s3_class(refusal(show_best(old, metric = "rmse")), "horizons_error_validation")

  })

})

describe("the accessors' arguments", {

  it("refuse anything in ... and a type, set, metric or n outside its values, as input errors", {

    x <- hand_eval()

    expect_error(collect_metrics(x, foo = 1), class = "horizons_error_input")
    expect_error(collect_metrics(x, "wide"), class = "horizons_error_input")
    expect_error(collect_notes(x, foo = 1), class = "horizons_error_input")
    expect_error(show_best(x, foo = 1), class = "horizons_error_input")

    expect_error(collect_metrics(x, type = "flat"), "must be one of", class = "horizons_error_input")
    expect_error(collect_metrics(x, set = "fit"), "must be one or more of", class = "horizons_error_input")
    expect_error(collect_notes(x, type = "info"), "must be one or more of", class = "horizons_error_input")
    expect_error(show_best(x, metric = "r2"), class = "horizons_error_input")
    expect_error(show_best(x, n = 0), class = "horizons_error_input")

  })

  it("are tune's own generics, so attaching tune after horizons masks nothing", {

    for (generic in c("collect_metrics", "collect_notes", "show_best")) {

      expect_identical(getExportedValue("horizons", generic), getExportedValue("tune", generic), label = generic)

      ## tune's generic finds the method
      expect_true(is.function(utils::getS3method(generic, "horizons_eval", optional = TRUE,
                                                 envir = asNamespace("tune"))),
                  label = generic)

    }

  })

})
