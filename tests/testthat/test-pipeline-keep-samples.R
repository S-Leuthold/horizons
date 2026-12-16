## ---------------------------------------------------------------------------
## Tests for pipeline-keep-samples.R: keep_samples() and exclude_samples()
## ---------------------------------------------------------------------------
## make_replicate_object() (helper-fixtures.R) is a raw object of nine scans
## of five samples, not next to each other in the table: A is rows 1, 3 and
## 6, B rows 2 and 5, C rows 4 and 8, D row 7, E row 9. Its meta column
## `scan` is each row's position, so a test reads which rows a verb kept.


## =============================================================================
## Which rows stay
## =============================================================================

test_that("keep_samples() keeps every scan of each id named, in the table's order", {

  ## Arrange
  x <- make_replicate_object()

  ## Act — ids in another order than the table's
  out <- keep_samples(x, c("C", "A"))

  ## Assert — every scan of A and C, in table order, columns unchanged
  expect_identical(out$data$analysis$scan, c(1L, 3L, 4L, 6L, 8L))
  expect_identical(out$data$analysis$sample_id, c("A", "A", "C", "A", "C"))
  expect_identical(out$data$n_rows, 5L)
  expect_identical(out$data$role_map, x$data$role_map)
  expect_identical(names(out$data$analysis), names(x$data$analysis))
  expect_no_error(validate_horizons_data(out, stage = "raw"))

})


test_that("exclude_samples() removes every scan of each id named, keeping the table's order", {

  x <- make_replicate_object()

  out <- exclude_samples(x, c("C", "A"))

  expect_identical(out$data$analysis$scan, c(2L, 5L, 7L, 9L))
  expect_identical(out$data$analysis$sample_id, c("B", "B", "D", "E"))
  expect_identical(out$data$n_rows, 4L)
  expect_no_error(validate_horizons_data(out, stage = "raw"))

})


test_that("keep_samples() and exclude_samples() are complements", {

  ## Arrange
  x      <- make_replicate_object()
  named  <- c("E", "B")
  others <- setdiff(unique(x$data$analysis$sample_id), named)

  ## Act & Assert — the same table either way, and the two halves are the
  ## whole table between them
  expect_identical(keep_samples(x, named)$data, exclude_samples(x, others)$data)

  kept     <- keep_samples(x, named)$data$analysis$scan
  excluded <- exclude_samples(x, named)$data$analysis$scan

  expect_identical(sort(c(kept, excluded)), x$data$analysis$scan)
  expect_length(intersect(kept, excluded), 0L)

})


test_that("an averaged object keeps or loses one row per id", {

  ## The pool is averaged: one row per sample
  fx  <- select_fixture(n_pool = 40)
  ids <- fx$pool$data$analysis$sample_id

  kept     <- keep_samples(fx$pool, ids[c(30, 2, 11)])
  excluded <- exclude_samples(fx$pool, ids[c(30, 2, 11)], reason = "a second look")

  expect_identical(kept$data$analysis$sample_id, ids[c(2, 11, 30)])
  expect_identical(excluded$data$analysis$sample_id, ids[-c(2, 11, 30)])
  expect_identical(utils::tail(excluded$log$detail, 1)[[1]]$n_rows, c(1L, 1L, 1L))

})


test_that("a factor of ids is read as the text it holds", {

  x <- make_replicate_object()

  expect_identical(keep_samples(x, factor(c("C", "A")))$data,
                   keep_samples(x, c("C", "A"))$data)
  expect_identical(exclude_samples(x, factor("D"))$data,
                   exclude_samples(x, "D")$data)

})


test_that("an id given more than once is read once", {

  x <- make_replicate_object()

  expect_identical(keep_samples(x, c("A", "C", "A"))$data, keep_samples(x, c("A", "C"))$data)
  expect_identical(exclude_samples(x, c("D", "D"))$data, exclude_samples(x, "D")$data)

  ## And named once in the note
  out <- keep_samples(x, c("A", "C", "A"))

  expect_identical(utils::tail(out$log$ids, 1)[[1]], c("A", "C"))

})


test_that("exclude_samples() with no ids removes nothing and records the call", {

  ## Arrange — a computed list that came out empty
  x <- make_replicate_object()

  ## Act
  out <- exclude_samples(x, character(0))

  ## Assert — the table is as it was; the log gains the call's note, whose
  ## table has the three columns and no rows
  expect_identical(out$data, x$data)
  expect_identical(nrow(out$log), nrow(x$log) + 1L)

  note <- utils::tail(out$log, 1)

  expect_identical(note$verb, "exclude_samples")
  expect_identical(note$message, "Excluded no samples, as `ids` named none.")
  expect_identical(note$ids[[1]], character(0))
  expect_identical(note$detail[[1]],
                   tibble::tibble(sample_id = character(0), reason = character(0),
                                  n_rows = integer(0)))

})


test_that("a row without a sample_id cannot be named: keep_samples() removes it, exclude_samples() keeps it", {

  ## Arrange — an NA id, as parse_ids(too_few = "na") leaves one
  x <- make_replicate_object(ids = c("A", NA, "B", "A"))

  ## Act
  kept     <- keep_samples(x, "A")
  excluded <- exclude_samples(x, "A")
  all_out  <- exclude_samples(x, c("A", "B"))

  ## Assert
  expect_identical(kept$data$analysis$scan, c(1L, 4L))
  expect_identical(excluded$data$analysis$scan, c(2L, 3L))
  expect_identical(all_out$data$analysis$scan, 2L)
  expect_true(is.na(all_out$data$analysis$sample_id))

  ## keep_samples()'s note says the row went
  expect_match(utils::tail(kept$log$message, 1),
               "Kept 1 of 2 samples (2 of 4 rows). 1 row without a sample_id was removed, since an id cannot name it.",
               fixed = TRUE)

})


## =============================================================================
## The log
## =============================================================================

test_that("keep_samples() writes one note recording the call", {

  ## Arrange
  x <- make_replicate_object()

  ## Act
  out <- keep_samples(x, c("C", "A"))

  ## Assert — one row added, the call's record, the rows before it untouched
  expect_identical(nrow(out$log), nrow(x$log) + 1L)
  expect_identical(out$log[seq_len(nrow(x$log)), ], x$log)

  note <- utils::tail(out$log, 1)

  expect_identical(note$verb, "keep_samples")
  expect_identical(note$type, "note")
  expect_identical(note$topic, NA_character_)
  expect_identical(note$message, "Kept 2 of 5 samples (5 of 9 rows).")
  expect_identical(note$ids[[1]], c("C", "A"))
  expect_identical(note$n, 2L)
  expect_null(note$detail[[1]])

})


test_that("exclude_samples() records each sample, its reason and its rows in the note's detail", {

  ## Arrange
  x <- make_replicate_object()

  ## Act — one reason per id as given
  out <- exclude_samples(x, c("C", "A", "E"),
                         reason = c("contaminated", "mislabeled", NA))

  ## Assert — the note
  expect_identical(nrow(out$log), nrow(x$log) + 1L)

  note <- utils::tail(out$log, 1)

  expect_identical(note$verb, "exclude_samples")
  expect_identical(note$type, "note")
  expect_identical(note$topic, NA_character_)
  expect_identical(note$message,
                   paste0("Excluded 3 samples (6 rows): \"C\", \"A\", \"E\". Each sample, the reason ",
                          "given for it and the rows removed with it are in this row's detail."))
  expect_identical(note$ids[[1]], c("C", "A", "E"))
  expect_identical(note$n, 3L)

  ## And its table: one row per sample, in the order named; NA where no
  ## reason was given; the scans that left with each
  expect_identical(note$detail[[1]],
                   tibble::tibble(sample_id = c("C", "A", "E"),
                                  reason    = c("contaminated", "mislabeled", NA),
                                  n_rows    = c(2L, 3L, 1L)))

})


test_that("one reason is recorded for every sample, and none is NA", {

  x <- make_replicate_object()

  one  <- exclude_samples(x, c("B", "D"), reason = "below detection")
  none <- exclude_samples(x, c("B", "D"))

  expect_identical(utils::tail(one$log$detail, 1)[[1]]$reason, c("below detection", "below detection"))
  expect_identical(utils::tail(none$log$detail, 1)[[1]]$reason, c(NA_character_, NA_character_))

})


test_that("an id given more than once keeps each distinct reason given for it", {

  ## Arrange — A twice with two reasons, C twice with one, D with none
  x <- make_replicate_object()

  ## Act
  out <- exclude_samples(x, c("A", "C", "A", "C", "D", "A"),
                         reason = c("cracked cell", "low signal", "mislabeled", "low signal", NA, NA))

  ## Assert — no reason is dropped, and none is repeated
  detail <- utils::tail(out$log$detail, 1)[[1]]

  expect_identical(detail$sample_id, c("A", "C", "D"))
  expect_identical(detail$reason, c("cracked cell; mislabeled", "low signal", NA))
  expect_identical(detail$n_rows, c(3L, 2L, 1L))

})


test_that("the exclusions on an object gather into one table, as the help page shows", {

  x <- make_replicate_object()

  out <- x |>
    exclude_samples("D", reason = "duplicate of a lab sample") |>
    exclude_samples(c("B", "E"), reason = c("spilled", "no lab value"))

  gathered <- dplyr::bind_rows(out$log$detail[out$log$verb == "exclude_samples"])

  expect_identical(gathered,
                   tibble::tibble(sample_id = c("D", "B", "E"),
                                  reason    = c("duplicate of a lab sample", "spilled", "no lab value"),
                                  n_rows    = c(1L, 2L, 1L)))

})


## =============================================================================
## What else the object carries
## =============================================================================

test_that("the selection record is kept true, as subset_rows() keeps it", {

  ## Arrange — a select_training() record over 12 rows, clay and oc each
  ## drawn for every row
  obj <- selected_object(n_rows = 12L)
  ids <- obj$data$analysis$sample_id

  ## Act
  kept     <- keep_samples(obj, ids[1:8])
  excluded <- exclude_samples(obj, ids[c(3, 7, 10)], reason = "outside the study area")

  ## Assert — membership and groups filtered, drawn recounted, rows_removed
  ## counting what left
  expect_setequal(unique(kept$selection$membership$pool_id), ids[1:8])
  expect_identical(sum(kept$selection$groups$n_rows), 8L)
  expect_identical(kept$selection$pool_sizes$drawn, c(8L, 8L))
  expect_identical(kept$selection$rows_removed, 4L)

  expect_setequal(unique(excluded$selection$membership$pool_id), ids[-c(3, 7, 10)])
  expect_true(all(unlist(excluded$selection$groups$pool_ids) %in% ids[-c(3, 7, 10)]))
  expect_identical(sum(excluded$selection$groups$n_rows), 9L)
  expect_identical(excluded$selection$pool_sizes$drawn, c(9L, 9L))
  expect_identical(excluded$selection$rows_removed, 3L)

  ## The same record subset_rows() leaves, and the per-row columns ride along
  expect_identical(kept$selection, subset_rows(obj, ids[1:8])$selection)
  expect_identical(excluded$selection, subset_rows(obj, !ids %in% ids[c(3, 7, 10)])$selection)
  expect_identical(excluded$data$analysis$.drawn_by, obj$data$analysis$.drawn_by[-c(3, 7, 10)])

  ## Both still validate in full
  expect_no_error(validate_horizons_data(kept))
  expect_no_error(validate_horizons_data(excluded))

})


test_that("the configuration and validation are kept, and the result configures and validates again", {

  ## Arrange — a configured object with a validation verdict
  obj <- make_eval_object(n = 40, n_configs = 2)
  ids <- obj$data$analysis$sample_id

  ## Act
  kept     <- keep_samples(obj, ids[1:30])
  excluded <- exclude_samples(obj, ids[1:4], reason = "re-run in the lab")

  ## Assert — left as written
  expect_identical(kept$config, obj$config)
  expect_identical(kept$validation, obj$validation)
  expect_identical(excluded$config, obj$config)
  expect_identical(excluded$validation, obj$validation)
  expect_identical(class(kept), c("horizons_data", "list"))

  ## And the pipeline carries on from either
  expect_no_error(validate_horizons_data(kept))
  expect_no_error(suppressWarnings(validate(configure(kept, models = "rf", cv_folds = 3L))))
  expect_no_error(suppressWarnings(validate(excluded)))

})


test_that("the per-row columns ride along: .flag, responses and metadata", {

  ## Arrange — a response and a flag on the raw object
  x <- make_replicate_object()
  x <- add_columns(x, tibble::tibble(clay = as.numeric(x$data$analysis$scan) * 10), role = "response")
  x <- add_columns(x, tibble::tibble(.flag = c(NA, "standardize", rep(NA, 7))), role = "meta")

  ## Act
  out <- exclude_samples(x, "A")

  ## Assert
  expect_identical(out$data$analysis$clay, c(20, 40, 50, 70, 80, 90))
  expect_identical(out$data$analysis$.flag, c("standardize", rep(NA, 5)))
  expect_identical(out$data$n_responses, 1L)

})


## =============================================================================
## Refusals
## =============================================================================

test_that("an object that is not a horizons_data is refused", {

  expect_error(keep_samples(data.frame(sample_id = "A"), "A"),
               class = "horizons_error_input")
  expect_snapshot(exclude_samples(list(), "A"), error = TRUE, cnd_class = TRUE)

})


test_that("an evaluated object is refused, with the remedy", {

  ## Arrange — the slot evaluate() writes
  x <- make_replicate_object()
  x$evaluation$split <- "an rsplit"

  ## Act & Assert — at the verb's door, as an input error naming the verb
  err <- expect_error(keep_samples(x, "A"), class = "horizons_error_input")
  expect_identical(rlang::call_name(err$call), "keep_samples")

  expect_snapshot(exclude_samples(x, "A"), error = TRUE, cnd_class = TRUE)

})


test_that("ids that are not text, or hold an NA, are refused", {

  x <- make_replicate_object()

  expect_error(keep_samples(x, 1:3), class = "horizons_error_input")
  expect_error(keep_samples(x, NULL), class = "horizons_error_input")
  expect_error(exclude_samples(x, list("A")), class = "horizons_error_input")

  expect_snapshot(keep_samples(x, 1:3), error = TRUE, cnd_class = TRUE)
  expect_snapshot(exclude_samples(x, c("A", NA, "B", NA)), error = TRUE, cnd_class = TRUE)

})


test_that("an id that is not a sample_id is refused, naming up to five", {

  x <- make_replicate_object()

  err <- expect_error(exclude_samples(x, c("A", "a", "B ")), class = "horizons_error_input")
  expect_match(conditionMessage(err), "\"a\", \"B \"", fixed = TRUE)

  expect_snapshot(exclude_samples(x, c("A", "a", "B ")), error = TRUE, cnd_class = TRUE)
  expect_snapshot(keep_samples(x, paste0("Z", 1:7)), error = TRUE, cnd_class = TRUE)

})


test_that("a call that would leave no rows is refused", {

  x <- make_replicate_object()

  expect_error(keep_samples(x, character(0)), class = "horizons_error_input")
  expect_error(exclude_samples(x, c("E", "D", "C", "B", "A")), class = "horizons_error_input")

  expect_snapshot(keep_samples(x, character(0)), error = TRUE, cnd_class = TRUE)
  expect_snapshot(exclude_samples(x, c("E", "D", "C", "B", "A")), error = TRUE, cnd_class = TRUE)

})


test_that("a reason that is not text, or not one per id, is refused", {

  x <- make_replicate_object()

  expect_error(exclude_samples(x, c("A", "B"), reason = 1), class = "horizons_error_input")
  expect_error(exclude_samples(x, c("A", "B", "A"), reason = c("a", "b")),
               class = "horizons_error_input")
  expect_error(exclude_samples(x, "A", reason = character(0)), class = "horizons_error_input")

  expect_snapshot(exclude_samples(x, c("A", "B"), reason = TRUE), error = TRUE, cnd_class = TRUE)
  expect_snapshot(exclude_samples(x, c("A", "B", "A"), reason = c("a", "b")),
                  error = TRUE, cnd_class = TRUE)

})


test_that("verbose must be TRUE or FALSE", {

  x <- make_replicate_object()

  expect_error(keep_samples(x, "A", verbose = NA), class = "horizons_error_input")
  expect_error(exclude_samples(x, "A", verbose = "yes"), class = "horizons_error_input")

})


## =============================================================================
## Verbose output
## =============================================================================

test_that("the verbs print what they kept and removed", {

  x  <- make_replicate_object()
  na <- make_replicate_object(ids = c("A", NA, "B", "A"))

  expect_snapshot({
    invisible(keep_samples(x, c("C", "A"), verbose = TRUE))
    invisible(keep_samples(na, "A", verbose = TRUE))
    invisible(exclude_samples(x, c("C", "A"), reason = "contaminated", verbose = TRUE))
  })

})
