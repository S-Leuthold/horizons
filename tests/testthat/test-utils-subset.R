# tests/testthat/test-utils-subset.R
# Tests for subset_rows(), set_analysis() (issue #43), add_columns() (#135)
# and reset_slots()


## =============================================================================
## subset_rows() — Row selection
## =============================================================================

test_that("subset_rows() keeps the named ids in the order given", {

  ## Arrange
  fx   <- select_fixture(n_pool = 40)
  keep <- c("P010", "P003", "P025")

  ## Act
  out <- subset_rows(fx$pool, keep)

  ## Assert
  expect_s3_class(out, "horizons_data")
  expect_identical(out$data$analysis$sample_id, keep)
  expect_identical(out$data$n_rows, 3L)
  expect_no_error(validate_horizons_data(out))

})


test_that("subset_rows() accepts a logical keep of length n_rows", {

  fx   <- select_fixture(n_pool = 40)
  keep <- fx$pool$data$analysis$family == 1L

  out <- subset_rows(fx$pool, keep)

  expect_identical(out$data$n_rows, sum(keep))
  expect_true(all(out$data$analysis$family == 1L))

})


test_that("subset_rows() leaves role_map and column counts untouched", {

  fx  <- select_fixture(n_pool = 40)
  out <- subset_rows(fx$pool, c("P001", "P002"))

  expect_identical(out$data$role_map,     fx$pool$data$role_map)
  expect_identical(out$data$n_predictors, fx$pool$data$n_predictors)
  expect_identical(out$data$n_responses,  fx$pool$data$n_responses)
  expect_identical(names(out$data$analysis), names(fx$pool$data$analysis))

})


test_that("subset_rows() keeps every scan of each id, ids in the order given and scans in table order", {

  ## Arrange — before average(), the scans of a sample share its id, and they
  ## need not sit together in the table: A is rows 1, 3 and 6, C rows 4 and 8
  x <- make_replicate_object()

  ## Act
  out <- subset_rows(x, c("C", "A", "E"))

  ## Assert — an id names a sample, so every scan of it is kept
  expect_identical(out$data$analysis$sample_id, c("C", "C", "A", "A", "A", "E"))
  expect_identical(out$data$analysis$scan, c(4L, 8L, 1L, 3L, 6L, 9L))
  expect_identical(out$data$n_rows, 6L)
  expect_identical(out$log, x$log)
  expect_no_error(validate_horizons_data(out, stage = "raw"))

})


test_that("subset_rows() selects the rows match() selects when each id has one row", {

  ## Arrange — the callers' case: select_training() passes the drawn ids of
  ## an averaged pool, whose order its per-row columns are attached in
  fx   <- select_fixture(n_pool = 40)
  ids  <- fx$pool$data$analysis$sample_id
  keep <- ids[c(31, 4, 17, 40, 1, 22)]

  ## Act
  out <- subset_rows(fx$pool, keep)

  ## Assert — row for row, and nothing else on the object moves
  expect_identical(out$data$analysis, fx$pool$data$analysis[match(keep, ids), , drop = FALSE])
  expect_identical(out[names(out) != "data"], fx$pool[names(fx$pool) != "data"])

})


## =============================================================================
## subset_rows() — Input validation
## =============================================================================

test_that("subset_rows() aborts on unknown ids and names them", {

  fx <- select_fixture(n_pool = 40)

  expect_error(subset_rows(fx$pool, c("P001", "nope", "also_nope")),
               regexp = "nope", class = "horizons_error_internal")

})


test_that("subset_rows() aborts on duplicated ids in keep", {

  fx <- select_fixture(n_pool = 40)

  expect_error(subset_rows(fx$pool, c("P001", "P001")),
               "`keep` contains duplicated ids.", fixed = TRUE,
               class = "horizons_error_internal")

})


test_that("subset_rows() aborts on a logical keep of the wrong length", {

  fx <- select_fixture(n_pool = 40)

  err <- expect_error(subset_rows(fx$pool, c(TRUE, FALSE)),
                      "A logical `keep` must have one entry per row.", fixed = TRUE,
                      class = "horizons_error_internal")
  expect_match(rlang::cnd_message(err), "Got 2 for 40 rows.", fixed = TRUE)

})


test_that("subset_rows() aborts when keep selects no rows", {

  fx <- select_fixture(n_pool = 40)

  expect_error(subset_rows(fx$pool, character(0)),
               "`keep` selects no rows.", fixed = TRUE,
               class = "horizons_error_internal")
  expect_error(subset_rows(fx$pool, rep(FALSE, 40)),
               "`keep` selects no rows.", fixed = TRUE,
               class = "horizons_error_internal")

})


## =============================================================================
## set_analysis() — Replace the analysis table and recompute counts
## =============================================================================

test_that("set_analysis() recomputes every count from the role_map", {

  fx <- select_fixture(n_pool = 40)

  ## Drop the family column and the oc response
  analysis <- fx$pool$data$analysis
  analysis <- analysis[1:5, setdiff(names(analysis), c("family", "oc"))]
  role_map <- fx$pool$data$role_map
  role_map <- role_map[!role_map$variable %in% c("family", "oc"), ]

  out <- set_analysis(fx$pool, analysis, role_map)

  expect_identical(out$data$n_rows,       5L)
  expect_identical(out$data$n_responses,  1L)
  expect_identical(out$data$n_predictors, sum(role_map$role == "predictor"))
  expect_no_error(validate_horizons_data(out))

})


test_that("set_analysis() keeps the existing role_map when none is given", {

  fx  <- select_fixture(n_pool = 40)
  out <- set_analysis(fx$pool, fx$pool$data$analysis[1:3, ])

  expect_identical(out$data$role_map, fx$pool$data$role_map)
  expect_identical(out$data$n_rows, 3L)

})


test_that("set_analysis() aborts when analysis columns and role_map disagree, naming them", {

  fx       <- select_fixture(n_pool = 40)
  analysis <- fx$pool$data$analysis
  analysis$extra <- 1

  expect_error(set_analysis(fx$pool, analysis),
               "Columns without a role: extra", fixed = TRUE,
               class = "horizons_error_internal")

  ## And the other way round: a role whose column is gone
  no_family <- fx$pool$data$analysis
  no_family$family <- NULL

  expect_error(set_analysis(fx$pool, no_family),
               "Roles without a column: family", fixed = TRUE,
               class = "horizons_error_internal")

})


## =============================================================================
## Promoted objects — both primitives refuse, as a bug behind the verbs' doors
## =============================================================================

test_that("subset_rows() aborts on an object carrying an ensemble", {

  fx <- select_fixture(n_pool = 40)
  en <- fx$pool
  en$ensemble$method <- "weighted"

  err <- expect_error(subset_rows(en, c("P001", "P002")),
                      regexp = "ensemble",
                      class  = "horizons_error_internal")

  ## Behind the verbs' doors this is a bug, reported by the helper that
  ## caught it
  expect_identical(rlang::call_name(err$call), "subset_rows")

})


test_that("subset_rows() aborts on a stored split", {

  ## The slot the verbs actually write: evaluate() fills evaluation$split.

  fx <- select_fixture(n_pool = 40)

  ev <- fx$pool
  ev$evaluation$split <- "an rsplit"

  expect_error(subset_rows(ev, c("P001", "P002")),
               regexp = "evaluation split",
               class  = "horizons_error_internal")

})


test_that("promoted_state() reads models$workflows, not a stray row_index (#131)", {

  fx <- select_fixture(n_pool = 40)

  ## A row_index left on an otherwise plain object marks nothing
  ri <- fx$pool
  ri$models$row_index <- tibble::tibble(.row = 1L, sample_id = "P001")

  expect_identical(promoted_state(ri), character())
  expect_no_error(subset_rows(ri, c("P001", "P002")))

  ## Fitted workflows do
  wf <- fx$pool
  wf$models$workflows <- list(cfg_a = "a fitted workflow")

  expect_identical(promoted_state(wf), "fitted models")
  expect_error(subset_rows(wf, c("P001", "P002")),
               regexp = "fitted models",
               class  = "horizons_error_internal")

})


test_that("subset_rows() refuses an object whose class claims a promotion", {

  ## Arrange — the class alone, with every slot this function knows about
  ## left empty. The claim is enough.
  fx <- select_fixture(n_pool = 40)
  ev <- fx$pool
  class(ev) <- c("horizons_eval", "horizons_data", "list")

  ## Act & Assert
  expect_error(subset_rows(ev, c("P001", "P002")),
               regexp = "horizons_eval",
               class  = "horizons_error_internal")

})


test_that("subset_rows() names every promoted state it found", {

  fx <- select_fixture(n_pool = 40)
  pr <- fx$pool
  pr$evaluation$results <- tibble::tibble(config_id = "cfg_a")
  pr$models$workflows   <- list(cfg_a = "a fitted workflow")

  err <- expect_error(subset_rows(pr, "P001"), class = "horizons_error_internal")

  expect_match(conditionMessage(err), "evaluation results")
  expect_match(conditionMessage(err), "fitted models")

})


test_that("set_analysis() aborts on a promoted object", {

  fx <- select_fixture(n_pool = 40)
  ft <- fx$pool
  ft$models$workflows <- list(cfg_a = "a fitted workflow")

  err <- expect_error(set_analysis(ft, ft$data$analysis[1:3, ]),
                      "must not be evaluated, fitted or ensembled", fixed = TRUE,
                      class = "horizons_error_internal")
  expect_identical(rlang::call_name(err$call), "set_analysis")

})


test_that("a freshly loaded object is not treated as promoted", {

  ## Arrange — the constructor's defaults must not read as promotion
  fx <- select_fixture(n_pool = 40)

  ## Act & Assert
  expect_identical(promoted_state(fx$pool), character())
  expect_identical(promoted_state(new_horizons_data()), character())
  expect_no_error(subset_rows(fx$pool, c("P001", "P002")))

})


## =============================================================================
## subset_rows() — Maintaining the selection record
## =============================================================================

test_that("subset_rows() filters selection membership to surviving rows", {

  ## Arrange
  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:8]

  ## Act
  out <- subset_rows(obj, keep)

  ## Assert
  expect_setequal(unique(out$selection$membership$pool_id), keep)
  expect_true(all(out$selection$membership$pool_id %in% out$data$analysis$sample_id))

  ## The record's tables are data frames, not necessarily tibbles: a plain
  ## data frame is filtered to the same rows
  obj$selection$membership <- as.data.frame(obj$selection$membership)
  plain <- subset_rows(obj, keep)

  expect_s3_class(plain$selection$membership, "data.frame")
  expect_identical(plain$selection$membership$pool_id, out$selection$membership$pool_id)
  expect_identical(plain$selection$membership$property, out$selection$membership$property)

})


test_that("subset_rows() refilters each group and recounts n_rows", {

  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:8]

  out <- subset_rows(obj, keep)

  ## Every group's ids survive, and the count matches what is left of them
  for (i in seq_len(nrow(out$selection$groups))) {

    ids <- out$selection$groups$pool_ids[[i]]

    expect_true(all(ids %in% keep))
    expect_identical(out$selection$groups$n_rows[i], length(ids))

  }

  expect_identical(sum(out$selection$groups$n_rows), 8L)

})


test_that("subset_rows() recounts pool_sizes$drawn per property", {

  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:5]

  ## oc was drawn for two fewer of the surviving rows than clay, so each
  ## property's count is its own
  m <- obj$selection$membership
  obj$selection$membership <- m[!(m$property == "oc" & m$pool_id %in% keep[1:2]), ]

  out <- subset_rows(obj, keep)

  expect_identical(out$selection$pool_sizes$property, c("clay", "oc"))
  expect_identical(out$selection$pool_sizes$drawn, c(5L, 3L))

  ## available describes the source pool and does not move
  expect_identical(out$selection$pool_sizes$available,
                   obj$selection$pool_sizes$available)

})


test_that("subset_rows() leaves the draw's own record alone", {

  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:6]

  out <- subset_rows(obj, keep)

  expect_identical(out$selection$exclusions,       obj$selection$exclusions)
  expect_identical(out$selection$resemblance,      obj$selection$resemblance)
  expect_identical(out$selection$target_distances, obj$selection$target_distances)
  expect_identical(out$selection$settings,         obj$selection$settings)
  expect_identical(out$selection$clustering,       obj$selection$clustering)
  expect_identical(out$selection$pool,             obj$selection$pool)

})


test_that("subset_rows() records rows_removed and accumulates it", {

  obj <- selected_object(n_rows = 12L)

  out <- subset_rows(obj, obj$data$analysis$sample_id[1:9])
  expect_identical(out$selection$rows_removed, 3L)

  out <- subset_rows(out, out$data$analysis$sample_id[1:5])
  expect_identical(out$selection$rows_removed, 7L)

})


test_that("subset_rows() carries the per-row selection meta columns unchanged", {

  ## Arrange
  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[c(2, 5, 9)]

  ## Act
  out <- subset_rows(obj, keep)

  ## Assert — per-row facts, not aggregates, so they survive as they were
  expect_identical(out$data$analysis$.min_distance,
                   obj$data$analysis$.min_distance[c(2, 5, 9)])
  expect_identical(out$data$analysis$.group,
                   obj$data$analysis$.group[c(2, 5, 9)])
  expect_identical(out$data$analysis$.drawn_by,
                   obj$data$analysis$.drawn_by[c(2, 5, 9)])

})


test_that("subset_rows() leaves a recomputed record that still validates", {

  obj <- selected_object(n_rows = 12L)
  out <- subset_rows(obj, obj$data$analysis$sample_id[1:7])

  expect_no_error(validate_horizons_data(out))

})


test_that("subset_rows() recounts drawn for a global-scope record, per property, over the rows that carry it (#153)", {

  ## Arrange — scope = "global" leaves membership empty by construction, so
  ## the survivors are the draw; oc is measured on some of them only
  obj <- selected_object(n_rows = 12L)

  obj$selection$settings$scope <- "global"
  obj$selection$membership     <- obj$selection$membership[0, , drop = FALSE]

  keep  <- obj$data$analysis$sample_id[1:4]
  n_oc  <- sum(!is.na(obj$data$analysis$oc[1:4]))

  ## Act
  out <- subset_rows(obj, keep)

  ## Assert
  expect_lt(n_oc, 4L)
  expect_identical(out$selection$pool_sizes$property, c("clay", "oc"))
  expect_identical(out$selection$pool_sizes$drawn, c(4L, n_oc))
  expect_identical(nrow(out$selection$membership), 0L)

})


test_that("subset_rows() leaves an object without a record alone", {

  fx  <- select_fixture(n_pool = 40)
  out <- subset_rows(fx$pool, c("P001", "P002"))

  expect_null(out$selection)

})


test_that("a batch record whose rows have all left is not read as global", {

  ## Arrange — an empty membership is also what a batch draw looks like once
  ## its rows are gone, so scope has to come from settings
  obj <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:3]

  obj$selection$membership <- obj$selection$membership[0, , drop = FALSE]

  ## Act
  out <- subset_rows(obj, keep)

  ## Assert — nothing is drawn, rather than all three rows
  expect_identical(out$selection$settings$scope, "batch")
  expect_identical(out$selection$pool_sizes$drawn, c(0L, 0L))

})


test_that("subset_selection() keeps membership rows marked retained = FALSE", {

  ## Arrange — the union subtraction removed this neighbor, and the record
  ## keeps it on purpose; it was never a row of the analysis table
  obj <- selected_object(n_rows = 12L)
  ids <- obj$data$analysis$sample_id

  dropped <- obj$selection$membership[1, , drop = FALSE]
  dropped$pool_id  <- "P999"
  dropped$retained <- FALSE

  obj$selection$membership <- dplyr::bind_rows(obj$selection$membership, dropped)

  ## Act
  out <- subset_rows(obj, ids[1:6])

  ## Assert
  expect_true("P999" %in% out$selection$membership$pool_id)
  expect_false(any(out$selection$membership$retained &
                   !out$selection$membership$pool_id %in% ids[1:6]))

  ## drawn counts retained rows only, so the exempt row does not inflate it
  expect_identical(out$selection$pool_sizes$drawn, c(6L, 6L))

})


test_that("subset_selection() leaves a part the record lacks for the validator to name", {

  ## Arrange — a record damaged in four ways the validator refuses. The
  ## refilter recomputes only the parts it can, neither failing on nor
  ## repairing the rest, so the validator still names the damage.
  obj <- selected_object(n_rows = 12L)
  ids <- obj$data$analysis$sample_id
  rec <- obj$selection

  no_membership <- rec; no_membership$membership       <- NULL
  no_pool_ids   <- rec; no_pool_ids$groups$pool_ids     <- NULL
  no_drawn      <- rec; no_drawn$pool_sizes$drawn       <- NULL
  no_property   <- rec; no_property$pool_sizes$property <- NULL

  cases <- list(
    list(rec = no_membership, part = "pool_sizes", finding = "selection$membership is missing"),
    list(rec = no_pool_ids,   part = "groups",     finding = "selection$groups is missing column pool_ids"),
    list(rec = no_drawn,      part = "pool_sizes", finding = "selection$pool_sizes is missing column drawn"),
    list(rec = no_property,   part = "pool_sizes", finding = "selection$pool_sizes is missing column property")
  )

  for (case in cases) {

    ## Act
    out <- subset_selection(case$rec, keep_ids = ids[1:6], n_removed = 6L,
                            analysis = obj$data$analysis)

    ## Assert — the refilter ran, left the part as it was, and the damage is
    ## still there to be named
    expect_identical(out$rows_removed, 6L, info = case$finding)
    expect_identical(out[[case$part]], case$rec[[case$part]], info = case$finding)
    expect_match(check_selection_shape(out), case$finding, fixed = TRUE, all = FALSE,
                 info = case$finding)

  }

})


## =============================================================================
## set_analysis() — Maintaining the selection record
## =============================================================================

test_that("set_analysis() recomputes the record when the row set shrinks", {

  ## Arrange — collapsing rows outside subset_rows(), the way average() does
  obj  <- selected_object(n_rows = 12L)
  keep <- obj$data$analysis$sample_id[1:5]

  ## Act
  out <- set_analysis(obj, obj$data$analysis[1:5, , drop = FALSE])

  ## Assert
  expect_setequal(unique(out$selection$membership$pool_id), keep)
  expect_identical(out$selection$pool_sizes$drawn, c(5L, 5L))
  expect_identical(out$selection$rows_removed, 7L)
  expect_no_error(validate_horizons_data(out))

})


test_that("set_analysis() leaves the record alone when the row set is unchanged", {

  obj <- selected_object(n_rows = 12L)

  out <- set_analysis(obj, obj$data$analysis)

  expect_identical(out$selection, obj$selection)

})


test_that("set_analysis() refuses to carry a record onto renamed rows", {

  ## Arrange — new ids are not a subset of the drawn ids, so the record
  ## cannot be refiltered; it can only be wrong
  obj      <- selected_object(n_rows = 12L)
  analysis <- obj$data$analysis
  analysis$sample_id <- paste0("NEW_", seq_len(nrow(analysis)))

  ## Act & Assert
  expect_error(set_analysis(obj, analysis),
               regexp = "selection record",
               class  = "horizons_error_internal")

})


## =============================================================================
## add_columns() — New columns, rows unchanged
## =============================================================================

test_that("add_columns() appends columns with their roles and recounts", {

  ## Arrange
  fx  <- select_fixture(n_pool = 40)
  new <- tibble::tibble(site = rep("A", 40), ph = seq_len(40) / 10)

  ## Act
  out <- add_columns(fx$pool, new, role = "response")

  ## Assert — appended at the end, one response row each, counts recomputed
  n_old <- ncol(fx$pool$data$analysis)

  expect_identical(names(out$data$analysis)[n_old + 1:2], c("site", "ph"))
  expect_identical(out$data$role_map$role[out$data$role_map$variable %in% c("site", "ph")],
                   c("response", "response"))
  expect_identical(out$data$n_responses, fx$pool$data$n_responses + 2L)
  expect_identical(out$data$n_rows, fx$pool$data$n_rows)
  expect_identical(out$data$analysis$sample_id, fx$pool$data$analysis$sample_id)
  expect_no_error(validate_horizons_data(out))

})


test_that("add_columns() places the columns after a named column", {

  fx  <- select_fixture(n_pool = 40)
  out <- add_columns(fx$pool, tibble::tibble(site = rep("A", 40)),
                     role = "meta", after = "sample_id")

  expect_identical(names(out$data$analysis)[1:2], c("sample_id", "site"))
  expect_identical(out$data$role_map$role[out$data$role_map$variable == "site"], "meta")

})


test_that("add_columns() runs on a promoted object and leaves its state alone", {

  ## Arrange — new columns move no rows, so nothing a promotion earned is
  ## stranded
  fx <- select_fixture(n_pool = 40)
  ft <- fx$pool
  ft$models$workflows <- list(cfg_a = "a fitted workflow")
  class(ft) <- c("horizons_fit", "horizons_eval", "horizons_data", "list")

  ## Act
  out <- add_columns(ft, tibble::tibble(site = rep("A", 40)), role = "meta")

  ## Assert
  expect_true("site" %in% names(out$data$analysis))
  expect_identical(class(out), class(ft))
  expect_identical(out$models, ft$models)

})


test_that("add_columns() checks a sample_id key against the table and drops it", {

  fx  <- select_fixture(n_pool = 40)
  ids <- fx$pool$data$analysis$sample_id

  ## In order: accepted, and the key is not added as a column
  out <- add_columns(fx$pool, tibble::tibble(sample_id = ids, site = "A"), role = "meta")

  expect_identical(sum(names(out$data$analysis) == "sample_id"), 1L)
  expect_identical(out$data$analysis$sample_id, ids)

  ## Out of order: refused, so values never attach to the wrong samples
  expect_error(add_columns(fx$pool, tibble::tibble(sample_id = rev(ids), site = "A"),
                           role = "meta"),
               regexp = "row order",
               class  = "horizons_error_internal")

})


test_that("add_columns() refuses columns with the wrong row count", {

  fx <- select_fixture(n_pool = 40)

  expect_error(add_columns(fx$pool, tibble::tibble(site = rep("A", 39)), role = "meta"),
               regexp = "one row per row",
               class  = "horizons_error_internal")

})


test_that("add_columns() refuses roles that modeling reads, and anything but one role", {

  fx  <- select_fixture(n_pool = 40)
  new <- tibble::tibble(extra = rep(1, 40))

  ## And anything that is not one role named as a string
  for (role in list("predictor", "outcome", "id", "nonsense", c("response", "meta"), character(0), 1)) {

    expect_error(add_columns(fx$pool, new, role = role),
                 "`role` must be \"response\" or \"meta\"", fixed = TRUE,
                 class = "horizons_error_internal",
                 info  = paste(role, collapse = ", "))

  }

})


## =============================================================================
## reset_slots() — Return slots to the constructor's shape
## =============================================================================

test_that("reset_slots() refuses a slot the constructor does not have", {

  ## Arrange — a misspelt slot would otherwise be added as a new, empty key
  fx <- select_fixture(n_pool = 40)

  ## Act & Assert
  expect_error(reset_slots(fx$pool, c("models", "ensembel")),
               "does not know ensembel", fixed = TRUE,
               class = "horizons_error_internal")

})


test_that("the log survives a re-configure's reset, a slot reset and a row change", {

  ## Nothing resets the log: it is the object's whole history
  fx  <- select_fixture(n_pool = 40)
  obj <- fx$pool
  obj$log <- tibble::add_row(new_log(), verb = "spectra", type = "note", topic = NA_character_,
                             message = "a note", ids = list("P001"), n = 1L)

  expect_identical(reset_promotion(obj)$log, obj$log)
  expect_identical(reset_slots(obj, c("evaluation", "models", "ensemble"))$log, obj$log)
  expect_identical(subset_rows(obj, obj$data$analysis$sample_id[1:10])$log, obj$log)

})


## =============================================================================
## axis_columns(), masked_columns(), mask_ranges() — the axis and its mask
## =============================================================================

test_that("axis_columns() is the predictors and the masked columns between them, in role-map order", {

  role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "wn_3998", "wn_3996", "wn_3994", "SOC", "batch"),
    role     = c("id", "predictor", "masked", "masked", "predictor", "outcome", "meta")
  )

  expect_identical(axis_columns(role_map), c("wn_4000", "wn_3998", "wn_3996", "wn_3994"))
  expect_identical(masked_columns(role_map), c("wn_3998", "wn_3996"))

  ## No mask: the axis is the predictors, and nothing is masked
  role_map$role[role_map$role == "masked"] <- "predictor"

  expect_identical(axis_columns(role_map), role_map$variable[role_map$role == "predictor"])
  expect_identical(masked_columns(role_map), character(0))

})

test_that("mask_ranges() turns each run of masked columns into its range, low then high", {

  wn     <- seq(4000, 3980, by = -2)
  masked <- wn %in% c(3996, 3994, 3992, 3984)

  expect_identical(mask_ranges(wn, masked), rbind(c(3984, 3984), c(3992, 3996)))
  expect_null(mask_ranges(wn, rep(FALSE, length(wn))))

  ## The ranges select the same columns back on the same grid
  expect_identical(in_ranges(wn, mask_ranges(wn, masked)), masked)
  expect_identical(in_ranges(wn, NULL), rep(FALSE, length(wn)))

})

test_that("sort_axis_decreasing() sorts the axis across both roles, each column keeping its role", {

  obj <- mask_axis_columns(make_eval_object(n_wn = 6, n_configs = 1), c("wn_3996", "wn_3994"))

  ## Put the axis in increasing order, in the table and the role map alike
  axis <- axis_columns(obj$data$role_map)
  rows <- match(axis, obj$data$role_map$variable)
  obj$data$role_map[rows, ] <- obj$data$role_map[rev(rows), ]
  obj$data$analysis <- obj$data$analysis[, c(rev(axis), "sample_id", "SOC")]

  sorted <- sort_axis_decreasing(obj)

  expect_true(sorted$sorted)
  expect_identical(axis_columns(sorted$x$data$role_map), axis)
  expect_identical(masked_columns(sorted$x$data$role_map), c("wn_3996", "wn_3994"))
  expect_identical(names(sorted$x$data$analysis)[seq_along(axis)], axis)
  expect_identical(validate_horizons_data(sorted$x), sorted$x)

})
