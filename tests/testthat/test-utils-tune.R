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

  it("lets a warning signalled without a muffle restart go on to the unit, recording nothing", {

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
