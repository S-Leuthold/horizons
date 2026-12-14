## ---------------------------------------------------------------------------
## Tests: the helpers that gather what tune and the fold preps report
## ---------------------------------------------------------------------------

describe("capture_fold_warnings()", {

  it("records another package's warning with its fold and muffles it, and lets a horizons warning go on", {

    seen <- character(0)

    out <- withCallingHandlers(
      capture_fold_warnings({
        warning("a step warned", call. = FALSE)
        warn_in_unit("quality", "A horizons notice.")
        "the prep"
      }, "Fold2"),
      warning = function(w) {
        seen <<- c(seen, conditionMessage(w))
        rlang::cnd_muffle(w)
      }
    )

    expect_identical(out$value, "the prep")
    expect_identical(out$arrivals$cause, "a step warned")
    expect_identical(out$arrivals$fold, "Fold2")
    expect_identical(seen, "A horizons notice.")

  })

  it("lets a warning signaled without a muffle restart go on to the unit, recording nothing", {

    ## warn = -1: the warning goes on past the helper, as it should, and
    ## testthat would otherwise report it as the test's
    withr::local_options(warn = -1)
    seen <- 0L
    out  <- NULL

    expect_no_error(out <- withCallingHandlers(
      capture_fold_warnings({
        signalCondition(simpleWarning("A warning with no muffle restart."))
        "the prep"
      }, "Fold1"),
      warning = function(w) seen <<- seen + 1L
    ))

    expect_identical(out$value, "the prep")
    expect_identical(nrow(out$arrivals), 0L)
    expect_identical(seen, 1L)

  })

})

describe("fold_warning_records()", {

  it("keeps each group's location and the folds that raised it", {

    recs <- fold_warning_records(list(
      tibble::tibble(cause = "a step warned", where = "`step_foo()`", fold = "Fold1"),
      tibble::tibble(cause = c("a step warned", "another"), where = c("`step_foo()`", NA), fold = "Fold3")
    ), 3L)

    expect_identical(recs$cause, c("a step warned", "another"))
    expect_identical(recs$where, c("`step_foo()`", NA))
    expect_identical(recs$folds, list(c("Fold1", "Fold3"), "Fold3"))
    expect_identical(recs$n, c(2L, 1L))

  })

})

## ---------------------------------------------------------------------------
## Each warning record's type and class
## ---------------------------------------------------------------------------

describe("unit_warning_records()", {

  it("keeps the type and the root class the unit recorded for each warning and note", {

    records <- run_unit({
      rlang::warn("a classed warning", class = "upstream_warning")
      warning("a plain warning", call. = FALSE)
      warn_in_unit("substitution", "Kept the grid's choice.")
      note_in_unit("A note from the package.")
    }, "configuration", "cfg_1")$records

    recs <- unit_warning_records(records)

    expect_identical(recs$type, c("warning", "warning", "warning", "note"))
    expect_identical(recs$class, c("upstream_warning", "simpleWarning", "horizons_warning_substitution",
                                   "horizons_note"))

  })

})

describe("fold_warning_records()", {

  it("keeps the root class a fold prep's warning was raised with", {

    arrivals <- lapply(c("Fold1", "Fold2"), function(fold) {
      capture_fold_warnings(rlang::warn("a step warned", class = "step_warning"), fold)$arrivals
    })

    expect_identical(arrivals[[1]]$class, "step_warning")

    recs <- fold_warning_records(arrivals, 2L)

    expect_identical(recs$class, "step_warning")
    expect_identical(recs$type, "warning")
    expect_identical(recs$folds, list(c("Fold1", "Fold2")))

  })

})

describe("summarise_warning_records()", {

  ## tune's notes of the warning, on two folds: text, with no class
  tune_notes <- function(note) {
    x <- tibble::tibble(
      id     = c("Fold1", "Fold2"),
      .notes = rep(list(tibble::tibble(location = "preprocessor 1/1", type = "warning", note = note)), 2L)
    )
    class(x) <- c("tune_results", class(x))
    tune_note_records(x, "warning", scope = "cv")
  }

  it("gives a caught warning and tune's note of it one line with the caught warning's class, a line tune alone kept no class, and the package's own line the type note", {

    caught <- run_unit(rlang::warn("careful: 3 columns", class = "upstream_warning"),
                       "configuration", "cfg_1")$records

    ## tune's records first, so the line's class is not simply its first
    ## record's
    lines <- summarise_warning_records(dplyr::bind_rows(
      tune_notes("careful: 3 columns"),
      unit_warning_records(caught),
      tune_notes("only tune kept this"),
      text_records("Cross-validated ccc is NA.", pinned = TRUE)
    ))

    expect_identical(lines$line, c("careful: 3 columns (2 of 2 folds)", "only tune kept this (2 of 2 folds)",
                                   "Cross-validated ccc is NA."))
    expect_identical(lines$type, c("warning", "warning", "note"))
    expect_identical(lines$class, c("upstream_warning", NA, NA))
    expect_identical(lines$n, c(3L, 2L, 1L))

  })

  it("takes each text's class from text_records(), and a text that arrives twice its first", {

    recs <- text_records(c("a", "b", "a"), class = c("first_warning", NA, "second_warning"))

    expect_identical(recs$cause, c("a", "b"))
    expect_identical(recs$class, c("first_warning", NA))
    expect_identical(recs$type, c("warning", "warning"))
    expect_identical(text_records("a line", pinned = TRUE)$type, "note")

  })

})
