## ---------------------------------------------------------------------------
## Tests for class-core.R: S3 class constructors
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## new_horizons_data() — Internal Constructor
## ---------------------------------------------------------------------------

test_that("new_horizons_data creates object with correct class", {

  obj <- new_horizons_data()

  expect_s3_class(obj, "horizons_data")
  expect_s3_class(obj, "list")
  expect_equal(class(obj), c("horizons_data", "list"))

})

test_that("new_horizons_data creates object with all 8 sections, the log among them and no provenance", {

  obj <- new_horizons_data()

  expected_sections <- c(
    "data",
    "config",
    "validation",
    "evaluation",
    "models",
    "ensemble",
    "selection",
    "log"
  )

  expect_identical(names(obj), expected_sections)
  expect_null(obj$selection)
  expect_identical(obj$log, new_log())

  ## The standardization record is declared on data, empty until
  ## standardize() writes it
  expect_true("standardization" %in% names(obj$data))
  expect_null(obj$data$standardization)

})

test_that("new_horizons_data carries no artifacts slot, row_index or schema_version (#130, #131)", {

  obj <- new_horizons_data()

  expect_false("artifacts" %in% names(obj))
  expect_false("row_index" %in% names(obj$models))
  expect_false("schema_version" %in% c(names(obj), names(obj$data)))

})

test_that("new_horizons_data accepts data argument", {

  # Create minimal test data
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B", "C"),
    `4000` = c(0.1, 0.2, 0.3),
    `3998` = c(0.2, 0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "3998"),
    role = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  expect_equal(obj$data$analysis, test_analysis)
  expect_equal(obj$data$role_map, test_role_map)
  expect_equal(obj$data$n_rows, 3L)
  expect_equal(obj$data$n_predictors, 2L)

})

## ---------------------------------------------------------------------------
## validate_horizons_data() — Structural Validator
## ---------------------------------------------------------------------------

## ---------------------------------------------------------------------------
## Valid objects should pass
## ---------------------------------------------------------------------------

test_that("validate_horizons_data passes for an empty object and for a valid object with data", {

  ## Arrange
  obj <- new_horizons_data()

  ## Act
  result <- validate_horizons_data(obj)

  ## Assert
  expect_identical(result, obj)

  ## Arrange
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B", "C"),
    `4000` = c(0.1, 0.2, 0.3),
    `3998` = c(0.2, 0.3, 0.4),
    `3996` = c(0.3, 0.4, 0.5)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "3998", "3996"),
    role = c("id", "predictor", "predictor", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act
  result <- validate_horizons_data(obj)

  ## Assert
  expect_identical(result, obj)

})

## ---------------------------------------------------------------------------
## analysis and role_map must be paired
## ---------------------------------------------------------------------------

test_that("validate_horizons_data errors when analysis exists but role_map missing", {

  ## Arrange
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    `4000` = c(0.1, 0.2)
  )

  obj <- new_horizons_data(analysis = test_analysis)

  ## Act & Assert. The gate carries the class the other failures do (#129).
  ## The checks after it also name role_map, with the same class, so the
  ## gate's own message is matched.
  expect_error(
    validate_horizons_data(obj),
    "Object has analysis but no role_map",
    fixed = TRUE,
    class = "horizons_error_validation"
  )

})

test_that("validate_horizons_data errors when role_map exists but analysis missing", {

  ## Arrange
  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role = c("id", "predictor")
  )

  obj <- new_horizons_data(role_map = test_role_map)

  ## Act & Assert. The checks after the gate also name analysis, with the
  ## same class, so the gate's own message is matched.
  expect_error(
    validate_horizons_data(obj),
    "Object has role_map but no analysis", fixed = TRUE,
    class = "horizons_error_validation"
  )

})

## ---------------------------------------------------------------------------
## Zero rows: one input refusal, at every verb's door
## ---------------------------------------------------------------------------

## A horizons_data object with its rows gone, as a filter upstream leaves it
without_rows <- function(obj) {

  obj$data$analysis <- obj$data$analysis[0, ]
  obj$data$n_rows   <- 0L
  obj

}

## The refusal, from the verb named, its first line naming `what` had no rows
expect_no_rows <- function(expr, verb, what = "The data") {

  err <- expect_error(expr, class = "horizons_error_input", info = verb)
  msg <- conditionMessage(err)

  expect_match(msg, paste(what, "has no rows."), fixed = TRUE, info = verb)
  expect_match(msg, "Check the filter, join or source that left it empty.", fixed = TRUE, info = verb)
  expect_identical(rlang::call_name(err$call), verb, info = verb)

}

test_that("validate_horizons_data refuses an analysis table with no rows at either stage, as an input error", {

  obj <- new_horizons_data(
    analysis = tibble::tibble(sample_id = character(0), `4000` = numeric(0), `3998` = numeric(0)),
    role_map = tibble::tibble(variable = c("sample_id", "4000", "3998"),
                              role     = c("id", "predictor", "predictor"))
  )

  check <- function(stage) validate_horizons_data(obj, stage = stage)

  for (stage in c("full", "raw")) expect_no_rows(check(stage), "check")

  ## An object with no data at all is still one being built, and passes
  expect_identical(validate_horizons_data(new_horizons_data()), new_horizons_data())

})

test_that("every verb that validates at its door refuses zero rows the same way, before any work", {

  set.seed(3)
  df <- tibble::tibble(sample_id = paste0("S", 1:6),
                       wn_4000 = stats::runif(6), wn_3998 = stats::runif(6), wn_3996 = stats::runif(6))

  ## The data verbs, from spectra() on
  expect_no_rows(spectra(df[0, ], verbose = FALSE), "spectra")

  raw <- without_rows(spectra(df, verbose = FALSE))

  expect_no_rows(parse_ids(raw, verbose = FALSE), "parse_ids")
  expect_no_rows(average(raw, verbose = FALSE), "average")
  expect_no_rows(add_response(raw, tibble::tibble(sample_id = "S1", SOC = 1), variable = "SOC",
                              verbose = FALSE), "add_response")
  expect_no_rows(standardize(raw, verbose = FALSE), "standardize")

  ## The modeling verbs; none tunes a configuration
  local_mocked_bindings(evaluate_single_config = function(...) stop("a configuration ran"),
                        fit_single_config      = function(...) stop("a member was fitted"))

  configured <- without_rows(make_eval_object(n = 20, n_configs = 1))

  expect_no_rows(configure(configured, verbose = FALSE), "configure")
  expect_no_rows(validate(configured, verbose = FALSE), "validate")
  expect_no_rows(evaluate(configured), "evaluate")
  expect_no_rows(fit(configured), "fit")

  fitted <- without_rows(readRDS(test_path("fixtures", "ensemble_fit.rds")))
  expect_no_rows(ensemble(fitted), "ensemble")

  ## select_training(): no targets, refused before the library resolves, and
  ## no library rows, each naming the argument that had none
  targets <- make_axis_object(seq(4000, 600, by = -8), n = 6L)

  with_mocked_bindings(
    expect_no_rows(select_training(without_rows(targets), "kssl", k = 5), "select_training",
                   what = "`x`, the targets,"),
    resolve_source = function(...) stop("the library was resolved")
  )

  expect_no_rows(select_training(targets, without_rows(targets), k = 5), "select_training",
                 what = "`library`, the pool,")

})

test_that("predict() takes zero rows of new_data, as a data frame or an object, and gives zero rows", {

  fx <- readRDS(test_path("fixtures", "ensemble_fit.rds"))

  role_map <- fx$data$role_map
  keep     <- role_map$variable[role_map$role %in% c("id", "predictor")]
  frame    <- fx$data$analysis[0, keep]

  from_frame <- predict(fx, new_data = frame)
  expect_s3_class(from_frame, "data.frame")
  expect_identical(nrow(from_frame), 0L)

  ## A horizons_data with no rows is never validated as new_data
  as_object <- new_horizons_data(analysis = frame, role_map = role_map[role_map$variable %in% keep, ])
  from_object <- predict(fx, new_data = as_object)

  expect_identical(nrow(from_object), 0L)
  expect_identical(names(from_object), names(from_frame))

})

## ---------------------------------------------------------------------------
## sample_id checks
## ---------------------------------------------------------------------------

test_that("validate_horizons_data errors when sample_id column missing", {

  ## Arrange
  test_analysis <- tibble::tibble(
    id = c("A", "B", "C"),
    `4000` = c(0.1, 0.2, 0.3)
  )

  test_role_map <- tibble::tibble(
    variable = c("id", "4000"),
    role = c("id", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act & Assert. The id role on `id` is also reported ("it must be on
  ## sample_id"), so the pattern names the presence finding itself.
  expect_error(
    validate_horizons_data(obj),
    "Column sample_id missing from analysis",
    fixed = TRUE,
    class = "horizons_error_validation"
  )

})

test_that("validate_horizons_data lists up to 5 duplicate sample_ids in full and truncates a longer list to 5 and a count (#24)", {

  ## Arrange — 8 duplicated ids; at library scale (thousands of replicate
  ## groups) the full list is unreadable, so the message names the first 5
  ## and counts the rest.
  dup_letters <- LETTERS[1:8]
  test_analysis <- tibble::tibble(
    sample_id = c(rep(dup_letters, each = 2), "Z"),
    `4000`    = seq_len(length(dup_letters) * 2 + 1) / 10
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role     = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  msg <- conditionMessage(err)

  ## First 5 named, the remaining 3 counted rather than listed
  expect_match(msg, paste(dup_letters[1:5], collapse = ", "), fixed = TRUE)
  expect_match(msg, "and 3 more", fixed = TRUE)
  expect_false(grepl(dup_letters[6], msg, fixed = TRUE))

  ## Exactly 5 duplicated ids, the most listed in full: all named, no count
  five <- new_horizons_data(
    analysis = tibble::tibble(sample_id = c(rep(dup_letters[1:5], each = 2), "Z"),
                              `4000`    = seq_len(11) / 10),
    role_map = test_role_map
  )

  expect_error(validate_horizons_data(five),
               "Duplicate sample_id values: A, B, C, D, E.",
               fixed = TRUE, class = "horizons_error_validation")

})

## ---------------------------------------------------------------------------
## stage = "raw" vs "full" (#24 rework)
## ---------------------------------------------------------------------------
## Duplicate or NA sample ids are the normal state before average() collapses
## replicate scans, so spectra(), parse_ids() and standardize() validate at
## stage = "raw", where the same conditions pass silently. Every
## other caller (average() onward) keeps the default stage = "full".

test_that("stage = \"raw\" passes a duplicate sample_id silently, rather than aborting", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", "A", "B"),
    `4000` = c(0.1, 0.2, 0.3)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Replicates share an id until average(): silent at the raw stage
  expect_no_warning(result <- validate_horizons_data(obj, stage = "raw"))

  ## Object is returned unchanged, duplicates and all
  expect_identical(result$data$analysis$sample_id, c("A", "A", "B"))

})

test_that("NA sample_id passes at stage = \"raw\", aborts at stage = \"full\"", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", NA_character_, "C"),
    `4000` = c(0.1, 0.2, 0.3)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_no_warning(raw_result <- validate_horizons_data(obj, stage = "raw"))
  expect_true(anyNA(raw_result$data$analysis$sample_id))

  expect_error(
    validate_horizons_data(obj),
    "1 NA sample_id value",
    fixed = TRUE,
    class = "horizons_error_validation"
  )

})

test_that("an NA sample_id is not also reported as a duplicate of itself", {

  ## Two NA ids plus one real duplicate: the NA check and the duplicate
  ## check should each fire once, not have the NAs double-counted as a
  ## "duplicate" pair on top of being individually NA.
  test_analysis <- tibble::tibble(
    sample_id = c("A", "A", NA_character_, NA_character_, "C"),
    `4000` = c(0.1, 0.2, 0.3, 0.4, 0.5)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "2 NA", fixed = TRUE)
  expect_match(conditionMessage(err), "Duplicate.*A", perl = TRUE)
  expect_no_match(conditionMessage(err), "NA.*NA", perl = TRUE)

})

test_that("stage must be \"full\" or \"raw\"", {

  obj <- new_horizons_data()

  expect_error(validate_horizons_data(obj, stage = "partial"), "should be one of")

})

## ---------------------------------------------------------------------------
## Wavelength column checks
## ---------------------------------------------------------------------------

test_that("validate_horizons_data errors when wavelength columns contain NA", {

  ## Arrange
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B", "C"),
    `4000` = c(0.1, NA, 0.3),
    `3998` = c(0.2, 0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "3998"),
    role = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act & Assert
  expect_error(
    validate_horizons_data(obj),
    "NA|missing"
  )

})

test_that("stage = \"raw\" does not check predictor NA or Inf at all", {

  ## Arrange — same fixture as the NA-predictor test above, but a value
  ## outside standardize()'s eventual trim range is legitimately still NA
  ## before spectra()/parse_ids()/standardize() run (#24 rework); raw stage
  ## skips the check entirely rather than downgrading it to a warning.
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B", "C"),
    `4000` = c(0.1, NA, 0.3),
    `3998` = c(0.2, 0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "3998"),
    role = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_no_warning(expect_no_error(validate_horizons_data(obj, stage = "raw")))

  ## Inf is treated the same as NA at raw stage: a non-finite value outside
  ## standardize()'s eventual trim range is legitimately still there before
  ## the trim runs, and standardize() itself aborts on any non-finite value
  ## that survives trimming and resampling, so this is only enforced from
  ## average() on (#24 rework).
  test_analysis$`4000` <- c(0.1, Inf, 0.3)
  obj_inf <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_no_warning(expect_no_error(validate_horizons_data(obj_inf, stage = "raw")))

  ## Full stage (the default) still catches it.
  expect_error(validate_horizons_data(obj_inf), "Inf|infinite")

})

test_that("validate_horizons_data errors when wavelength columns not decreasing", {

  ## Arrange — wavelengths in increasing order (wrong)
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B", "C"),
    `3996` = c(0.1, 0.2, 0.3),
    `3998` = c(0.2, 0.3, 0.4),
    `4000` = c(0.3, 0.4, 0.5)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "3996", "3998", "4000"),
    role = c("id", "predictor", "predictor", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act & Assert
  expect_error(
    validate_horizons_data(obj),
    "decreasing|order"
  )

})

test_that("validate_horizons_data refuses a predictor whose name is not a wavenumber, naming the first five (#121)", {

  ## Arrange — one predictor named like a wavenumber with a letter in it
  test_analysis <- tibble::tibble(sample_id = c("A", "B"), wn_4000 = c(0.1, 0.2),
                                  wn_X3998 = c(0.3, 0.4))
  test_role_map <- tibble::tibble(variable = names(test_analysis),
                                  role     = c("id", "predictor", "predictor"))

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Act & Assert — at both stages
  for (stage in c("raw", "full")) {

    err <- expect_error(validate_horizons_data(obj, stage = stage), class = "horizons_error_validation")
    expect_true(any(grepl("does not parse as a wavenumber: wn_X3998", err$findings, fixed = TRUE)),
                info = stage)

  }

  ## A single such predictor is checked too, and a long list is counted
  one <- new_horizons_data(analysis = test_analysis[, c("sample_id", "wn_X3998")],
                           role_map = test_role_map[c(1, 3), ])
  err <- expect_error(validate_horizons_data(one), class = "horizons_error_validation")
  expect_true(any(grepl("does not parse as a wavenumber: wn_X3998", err$findings, fixed = TRUE)))

  wide     <- tibble::as_tibble(stats::setNames(as.list(1:7), paste0("band", 1:7)))
  wide_obj <- new_horizons_data(analysis = dplyr::bind_cols(tibble::tibble(sample_id = "A"), wide),
                                role_map = tibble::tibble(variable = c("sample_id", names(wide)),
                                                          role     = c("id", rep("predictor", 7))))
  err <- expect_error(validate_horizons_data(wide_obj), class = "horizons_error_validation")
  expect_true(any(grepl("band1, band2, band3, band4, band5, and 2 more", err$findings, fixed = TRUE)))

})

test_that("validate_horizons_data names duplicate wavenumber columns rather than a generic order failure (#24)", {

  ## Arrange — "600" and "600.0" both parse to the same wavenumber; sorted,
  ## they trivially fail strict decrease, but the message should name them
  ## rather than just saying "must be strictly decreasing".
  test_analysis <- tibble::tibble(
    sample_id  = c("A", "B"),
    `4000`     = c(0.1, 0.2),
    `600`      = c(0.3, 0.4),
    `600.0`    = c(0.5, 0.6)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "600", "600.0"),
    role     = c("id", "predictor", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "Duplicate wavenumber", fixed = TRUE)

  ## Both columns of the pair are named, not just the later occurrence
  ## duplicated() flags — "600" alone would also match as a substring of
  ## "600.0", so check the exact paired listing rather than each in
  ## isolation.
  expect_match(conditionMessage(err), "\"600\", \"600.0\"", fixed = TRUE)

})

test_that("validate_horizons_data names an unparseable wavenumber column rather than crashing (#24)", {

  ## Arrange — "600.600.1" matches the wn_<digits and dots> pattern but does
  ## not parse as a number. Before this check existed, `as.numeric()` on the
  ## whole vector produced an NA, and `diff()`/`all()` on that NA raised the
  ## raw R error "missing value where TRUE/FALSE needed" instead of a
  ## validator message.
  test_analysis <- tibble::tibble(
    sample_id     = c("A", "B"),
    `4000`        = c(0.1, 0.2),
    `600.600.1`   = c(0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "600.600.1"),
    role     = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  ## Singular subject, singular verb: one unparseable column reads "does not
  ## parse", not "do not parse" (#24 grammar fix).
  expect_match(conditionMessage(err), "does not parse", fixed = TRUE)
  expect_match(conditionMessage(err), "600.600.1", fixed = TRUE)

})

## ---------------------------------------------------------------------------
## role_map checks
## ---------------------------------------------------------------------------

test_that("validate_horizons_data errors when no id role in role_map", {

  ## Arrange
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    `4000` = c(0.1, 0.2)
  )

  ## No "id" role
  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role = c("meta", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act & Assert
  expect_error(
    validate_horizons_data(obj),
    "id.*role|role.*id"
  )

})

test_that("validate_horizons_data errors when multiple id roles", {

  ## Arrange
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    other_id = c("X", "Y"),
    `4000` = c(0.1, 0.2)
  )

  ## Two "id" roles
  test_role_map <- tibble::tibble(
    variable = c("sample_id", "other_id", "4000"),
    role = c("id", "id", "predictor")
  )

  obj <- new_horizons_data(
    analysis = test_analysis,
    role_map = test_role_map
  )

  ## Act & Assert
  expect_error(
    validate_horizons_data(obj),
    "(?i)multiple.*id|one.*id|exactly.*id"
  )

})

test_that("validate_horizons_data refuses an id role on a column other than sample_id (#129)", {

  ## Arrange — sample_id is present and unique, so the by-name checks pass,
  ## but the role the recipe, fit() and predict() read points at lab_code.
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    lab_code  = c("X", "Y"),
    `4000`    = c(0.1, 0.2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "lab_code", "4000"),
    role     = c("meta", "id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Act
  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  ## Assert — at both stages, naming the column
  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "on lab_code; it must be on sample_id", fixed = TRUE)

  expect_error(validate_horizons_data(obj, stage = "raw"),
               "must be on sample_id",
               class = "horizons_error_validation")

})

test_that("validate_horizons_data refuses a column with more than one role_map row, naming it", {

  ## Arrange — "elevation" has two role_map rows (meta and response). Every
  ## consumer that reads role_map$role[role_map$variable == "elevation"]
  ## expecting one value gets an ambiguous answer, and build_recipe()'s
  ## `outcome ~ .` would silently treat it as an unregistered predictor
  ## rather than failing loudly. Presence in role_map was already checked;
  ## this is about uniqueness.
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    `4000`    = c(0.1, 0.2),
    elevation = c(100, 200)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "elevation", "elevation"),
    role     = c("id", "predictor", "meta", "response")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "more than one", fixed = TRUE)
  expect_match(conditionMessage(err), "elevation", fixed = TRUE)

})

test_that("an unregistered analysis column is refused, naming it", {

  ## Arrange — "mystery_col" has zero role_map rows. This is the presence
  ## check (distinct from the uniqueness check above): a column omitted from
  ## role_map entirely falls through build_recipe()'s `outcome ~ .` as an
  ## unintended predictor.
  test_analysis <- tibble::tibble(
    sample_id   = c("A", "B"),
    `4000`      = c(0.1, 0.2),
    mystery_col = c(1, 2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000"),
    role     = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "mystery_col", fixed = TRUE)

})

test_that("a role_map row with no analysis column is refused, naming it, a predictor or any other role", {

  ## Arrange — the reverse of the presence check above: role_map registers
  ## an outcome and a meta column the table does not have, and a predictor,
  ## which has its own check. The validator collects both findings.
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    `4000`    = c(0.1, 0.2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "4000", "3998", "clay", "plot"),
    role     = c("id", "predictor", "predictor", "outcome", "meta")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Act & Assert
  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err),
               "Non-predictor columns in role_map missing from analysis: \"clay\", \"plot\"",
               fixed = TRUE)
  expect_match(conditionMessage(err),
               "Predictors in role_map missing from analysis: 3998",
               fixed = TRUE)

})


## ---------------------------------------------------------------------------
## Wavelength order, wn_ prefixed
## ---------------------------------------------------------------------------

test_that("validate_horizons_data catches out-of-order wn_ prefixed predictors", {

  ## Arrange — the naming every verb in the package actually mints
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_3996   = c(0.1, 0.2),
    wn_4000   = c(0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_3996", "wn_4000"),
    role     = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Act & Assert
  expect_error(validate_horizons_data(obj), "decreasing")

})


test_that("validate_horizons_data accepts wn_ prefixed predictors in decreasing order", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.3, 0.4),
    wn_3996   = c(0.1, 0.2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "wn_3996"),
    role     = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_no_error(validate_horizons_data(obj))

})


## ---------------------------------------------------------------------------
## Role vocabulary, outcome cardinality and stored counts
## ---------------------------------------------------------------------------

test_that("validate_horizons_data rejects a role outside the vocabulary, pointing a covariate at meta", {

  ## Arrange — a typo'd role would otherwise make the column invisible
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.1, 0.2),
    clay      = c(10, 20)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "clay"),
    role     = c("id", "predictor", "responce")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  ## Act & Assert
  expect_error(validate_horizons_data(obj),
               regexp = "responce",
               class  = "horizons_error_validation")

  ## horizons does not model covariates: the role gets its own finding,
  ## naming the column and the role that carries it, not the unknown-role one.
  obj$data$role_map$role[obj$data$role_map$variable == "clay"] <- "covariate"

  err <- tryCatch(validate_horizons_data(obj), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err),
               "Column with the covariate role, which horizons does not model: \"clay\". Give it the meta role",
               fixed = TRUE)
  expect_no_match(conditionMessage(err), "Unknown roles", fixed = TRUE)

})


test_that("validate_horizons_data accepts every role in the vocabulary", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.1, 0.2),
    clay      = c(10, 20),
    oc        = c(1.1, 1.2),
    plot      = c("p1", "p2")
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "clay", "oc", "plot"),
    role     = c("id", "predictor", "outcome", "response", "meta")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_no_error(validate_horizons_data(obj))

})


## ---------------------------------------------------------------------------
## The masked role: kept on the axis, never modeled
## ---------------------------------------------------------------------------

describe("validate_horizons_data() on an axis with masked columns", {

  ## Ten bands 2 cm-1 apart, the middle four masked
  masked_cols <- c("wn_3994", "wn_3992", "wn_3990", "wn_3988")
  obj         <- mask_axis_columns(make_eval_object(n_configs = 1), masked_cols)

  ## The validator's findings on an object, none when it passes
  findings <- function(x) {
    err <- tryCatch(validate_horizons_data(x), horizons_error_validation = function(e) e)
    if (inherits(err, "horizons_error_validation")) err$findings else character(0)
  }

  it("accepts the masked role, and still refuses one outside the vocabulary", {

    expect_identical(validate_horizons_data(obj), obj)

    typo <- obj
    typo$data$role_map$role[typo$data$role_map$variable == "wn_3994"] <- "maskd"

    expect_true(any(grepl("Unknown roles in role_map: maskd", findings(typo),
                          fixed = TRUE)))

  })

  it("holds the axis to decreasing order across the two roles", {

    ## A masked column moved past the end of the axis: the predictors alone
    ## are still in order, the axis is not
    moved <- obj
    row   <- match("wn_3994", moved$data$role_map$variable)
    last  <- match("wn_3982", moved$data$role_map$variable)
    moved$data$role_map <- moved$data$role_map[append(seq_len(nrow(moved$data$role_map))[-row], row, after = last - 1L), ]

    expect_identical(axis_columns(moved$data$role_map)[10], "wn_3994")
    expect_true(any(grepl("strictly decreasing order", findings(moved),
                          fixed = TRUE)))

  })

  it("refuses a value that is not finite in a masked column outside a flagged row, and admits it in a flagged one", {

    holed <- obj
    holed$data$analysis$wn_3990[3] <- NA_real_

    expect_true(any(grepl("NA values in masked columns: wn_3990", findings(holed),
                          fixed = TRUE)))

    holed$data$analysis$.flag <- c(NA, NA, "standardize", rep(NA, nrow(holed$data$analysis) - 3))
    holed$data$role_map <- dplyr::bind_rows(holed$data$role_map,
                                            tibble::tibble(variable = ".flag", role = "meta"))

    expect_identical(findings(holed), character(0))

  })

  it("judges a spectrum's spread over its predictors, and refuses masked columns with no predictor", {

    ## Flat over the predictors, varied only in the masked band: no spread
    flat <- obj
    pred <- flat$data$role_map$variable[flat$data$role_map$role == "predictor"]
    flat$data$analysis[2, pred] <- 0.5

    expect_true(any(grepl("1 spectrum with no spread", findings(flat),
                          fixed = TRUE)))

    every <- mask_axis_columns(obj, pred)

    expect_true(any(grepl("masks 10 spectral columns and has no predictor", findings(every),
                          fixed = TRUE)))

  })

  it("counts only the predictors in n_predictors", {

    expect_identical(obj$data$n_predictors, 6L)

    wrong <- obj
    wrong$data$n_predictors <- 10L

    expect_true(any(grepl("Stored n_predictors (10) does not match the data (6)",
                          findings(wrong), fixed = TRUE)))

  })

})


test_that("validate_horizons_data rejects more than one outcome role", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.1, 0.2),
    clay      = c(10, 20),
    oc        = c(1.1, 1.2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "clay", "oc"),
    role     = c("id", "predictor", "outcome", "outcome")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  expect_error(suppressMessages(validate_horizons_data(obj)),
               "Multiple outcome roles in role_map (at most one allowed): \"clay\", \"oc\"",
               fixed = TRUE,
               class = "horizons_error_validation")

})


test_that("validate_horizons_data catches stored counts that drifted from the data", {

  ## Arrange — the failure mode when a verb assigns counts by hand
  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.1, 0.2),
    wn_3996   = c(0.3, 0.4)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000", "wn_3996"),
    role     = c("id", "predictor", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  obj$data$n_predictors <- 426L
  obj$data$n_rows       <- 99L

  ## Act & Assert
  expect_error(validate_horizons_data(obj),
               regexp = "n_predictors",
               class  = "horizons_error_validation")

  expect_error(validate_horizons_data(obj), regexp = "n_rows")

})


test_that("validate_horizons_data tolerates absent stored counts", {

  test_analysis <- tibble::tibble(
    sample_id = c("A", "B"),
    wn_4000   = c(0.1, 0.2)
  )

  test_role_map <- tibble::tibble(
    variable = c("sample_id", "wn_4000"),
    role     = c("id", "predictor")
  )

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)

  obj$data$n_responses <- NULL

  expect_no_error(validate_horizons_data(obj))

})


## ---------------------------------------------------------------------------
## Selection record shape
## ---------------------------------------------------------------------------

test_that("validate_horizons_data accepts a well-formed selection record", {

  ## Arrange
  obj <- new_horizons_data()
  obj$selection <- make_selection_record()

  ## Act & Assert
  expect_no_error(validate_horizons_data(obj))

})


test_that("validate_horizons_data names every missing piece of a selection record", {

  ## Arrange
  obj <- new_horizons_data()
  obj$selection <- make_selection_record()

  obj$selection$membership <- NULL
  obj$selection$groups     <- NULL

  ## Act & Assert
  expect_error(validate_horizons_data(obj),
               regexp = "membership",
               class  = "horizons_error_validation")

  expect_error(validate_horizons_data(obj), regexp = "groups")

})


test_that("validate_horizons_data rejects a selection record of the wrong type", {

  obj <- new_horizons_data()
  obj$selection <- make_selection_record()
  obj$selection$settings   <- "batch"
  obj$selection$pool_sizes <- list(property = "clay")

  expect_error(validate_horizons_data(obj),
               regexp = "settings",
               class  = "horizons_error_validation")

  expect_error(validate_horizons_data(obj), regexp = "pool_sizes")

})


test_that("validate_horizons_data names each required column a selection table lacks", {

  ## Every consumer of the record indexes these columns by name. One column
  ## dropped at a time, each must be named as missing from its own table.
  required <- list(
    membership       = c("target_id", "property", "pool_id", "distance", "rank",
                         "space", "retained"),
    groups           = c("group", "n_targets", "n_rows", "target_ids", "pool_ids"),
    pool_sizes       = c("property", "available", "drawn"),
    target_distances = c("target_id", "property", "nearest", "mean_k", "space"),
    exclusions       = c("property", "target_id", "pool_id", "distance", "rank",
                         "reference_distance", "reason")
  )

  for (table in names(required)) {
    for (column in required[[table]]) {

      obj <- new_horizons_data()
      obj$selection <- make_selection_record()
      obj$selection[[table]][[column]] <- NULL

      err <- expect_error(validate_horizons_data(obj),
                          class = "horizons_error_validation")
      expect_match(conditionMessage(err),
                   paste0("selection$", table, " is missing column ", column),
                   fixed = TRUE, label = paste0(table, "$", column))

    }
  }

})


test_that("validate_horizons_data refuses a selection that is not a list, or has no settings", {

  ## A selection of the wrong type is a finding, not an error from reading it
  obj <- new_horizons_data()
  obj$selection <- "batch"

  err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
  expect_match(conditionMessage(err), "selection must be a list, not <character>",
               fixed = TRUE)

  obj$selection <- make_selection_record()
  obj$selection$settings <- NULL

  err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
  expect_match(conditionMessage(err), "selection$settings is missing", fixed = TRUE)

})


test_that("validate_horizons_data refuses a selection record without the run's seed and its rule, or with either malformed", {

  ## select_training() records both on every call, so a record without
  ## them was made before they were recorded
  for (key in c("seed", "seed_rule")) {

    obj <- new_horizons_data()
    obj$selection <- make_selection_record()
    obj$selection$settings[[key]] <- NULL

    err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation", info = key)
    expect_match(conditionMessage(err), paste0("selection$settings records no ", key), fixed = TRUE, info = key)

  }

  obj <- new_horizons_data()
  obj$selection <- make_selection_record()
  obj$selection$settings$seed      <- 1.5
  obj$selection$settings$seed_rule <- 0L

  err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
  expect_match(conditionMessage(err), "selection$settings$seed must be", fixed = TRUE)
  expect_match(conditionMessage(err), "selection$settings$seed_rule must be", fixed = TRUE)

})


test_that("validate_horizons_data enforces I4b containment on membership", {

  ## Arrange — a record naming a pool id the analysis table does not have
  ids      <- sprintf("P%03d", 1:4)
  analysis <- tibble::tibble(sample_id = ids, wn_4000 = seq(0.1, 0.4, by = 0.1))
  role_map <- tibble::tibble(variable = c("sample_id", "wn_4000"),
                             role     = c("id", "predictor"))

  obj <- new_horizons_data(analysis = analysis, role_map = role_map)
  obj$selection <- make_selection_record(pool_ids = ids)

  expect_no_error(validate_horizons_data(obj))

  obj$selection$membership$pool_id[1] <- "P999"

  ## Act & Assert
  expect_error(validate_horizons_data(obj),
               regexp = "P999",
               class  = "horizons_error_validation")

})


test_that("I4b exempts membership rows marked retained = FALSE", {

  ## Arrange — the union subtraction keeps the row in the record, and it was
  ## never in the analysis table
  ids      <- sprintf("P%03d", 1:4)
  analysis <- tibble::tibble(sample_id = ids, wn_4000 = seq(0.1, 0.4, by = 0.1))
  role_map <- tibble::tibble(variable = c("sample_id", "wn_4000"),
                             role     = c("id", "predictor"))

  obj <- new_horizons_data(analysis = analysis, role_map = role_map)
  obj$selection <- make_selection_record(pool_ids = ids)

  obj$selection$membership$pool_id[1]  <- "P999"
  obj$selection$membership$retained[1] <- FALSE

  ## Act & Assert
  expect_no_error(validate_horizons_data(obj))

})


test_that("a membership without retained is refused, not read as all retained (#130)", {

  ## Arrange — a foreign pool id that would be a containment finding if the
  ## rows were read as retained
  ids      <- sprintf("P%03d", 1:4)
  analysis <- tibble::tibble(sample_id = ids, wn_4000 = seq(0.1, 0.4, by = 0.1))
  role_map <- tibble::tibble(variable = c("sample_id", "wn_4000"),
                             role     = c("id", "predictor"))

  obj <- new_horizons_data(analysis = analysis, role_map = role_map)
  obj$selection <- make_selection_record(pool_ids = ids)

  obj$selection$membership$pool_id[1] <- "P999"
  obj$selection$membership$retained   <- NULL

  ## Act
  msgs <- check_selection_shape(obj$selection, sample_ids = ids)

  ## Assert — the missing column is the one finding
  expect_length(msgs, 1L)
  expect_match(msgs, "retained")
  expect_error(suppressMessages(validate_horizons_data(obj)),
               regexp = "retained",
               class  = "horizons_error_validation")

})


test_that("validate_horizons_data enforces I4b containment on groups$pool_ids", {

  ids      <- sprintf("P%03d", 1:4)
  analysis <- tibble::tibble(sample_id = ids, wn_4000 = seq(0.1, 0.4, by = 0.1))
  role_map <- tibble::tibble(variable = c("sample_id", "wn_4000"),
                             role     = c("id", "predictor"))

  obj <- new_horizons_data(analysis = analysis, role_map = role_map)
  obj$selection <- make_selection_record(pool_ids = ids)

  obj$selection$groups$pool_ids[[1]] <- c(obj$selection$groups$pool_ids[[1]], "P999")

  expect_error(validate_horizons_data(obj),
               regexp = "P999",
               class  = "horizons_error_validation")

})


test_that("the synthetic selection record matches the real one", {

  ## A synthetic record that has drifted from the verb's output is not
  ## evidence about anything, so the two are compared directly.

  skip_on_cran()

  ## Arrange
  fx  <- make_select_fixture()
  out <- suppressWarnings(select_training(fx$targets, fx$pool, k = 5))

  ## Act
  synthetic <- make_selection_record()

  ## Assert
  expect_identical(check_selection_shape(synthetic), character())
  expect_identical(names(synthetic), names(out$selection))

})


test_that("validate_horizons_data checks the selection record alongside the data", {

  ## Arrange — a data problem and a selection problem in one object
  test_analysis <- tibble::tibble(sample_id = c("A", "A"), wn_4000 = c(0.1, 0.2))
  test_role_map <- tibble::tibble(variable = c("sample_id", "wn_4000"),
                                  role     = c("id", "predictor"))

  obj <- new_horizons_data(analysis = test_analysis, role_map = test_role_map)
  obj$selection <- make_selection_record()
  obj$selection$exclusions <- NULL

  ## Act & Assert
  expect_error(validate_horizons_data(obj), regexp = "exclusions")
  expect_error(validate_horizons_data(obj), regexp = "Duplicate")

})


## ---------------------------------------------------------------------------
## print.horizons_data() — Print Method
## ---------------------------------------------------------------------------

## A small populated object for the print() and summary() snapshots: four
## samples, so summary()'s preview is cut short, three wavenumbers, an
## outcome, and a log with a note and a warning. Validated, so the snapshots
## show a well-formed object.
console_object <- function() {

  analysis <- tibble::tibble(
    sample_id = c("SAMPLE_001", "SAMPLE_002", "SAMPLE_003", "SAMPLE_004"),
    `4000`    = c(0.1, 0.2, 0.3, 0.4),
    `3998`    = c(0.2, 0.3, 0.4, 0.5),
    `3996`    = c(0.3, 0.4, 0.5, 0.6),
    SOC       = c(1.5, 2.5, 3.5, 4.5)
  )

  role_map <- tibble::tibble(
    variable = names(analysis),
    role     = c("id", "predictor", "predictor", "predictor", "outcome")
  )

  obj <- new_horizons_data(analysis = analysis,
                           role_map = role_map)

  obj$log <- tibble::add_row(
    new_log(),
    verb    = c("spectra", "add_response"),
    type    = c("note", "warning"),
    topic   = c(NA, "coverage"),
    message = c("Read 1 OPUS file from 1 path: 4 scans and 3 predictors, with horizons 0.12.0.",
                "2 of 4 samples matched the source, so 2 have no response values."),
    ids     = list("/path/to/spectra", c("SAMPLE_003", "SAMPLE_004")),
    n       = c(1L, 2L),
    time    = as.POSIXct(c("2026-10-21 08:00:00", "2026-10-21 08:00:05"))
  )

  validate_horizons_data(obj)

}

## summary()'s snapshots replace the values that change between runs with
## scrub_summary() (helper-expectations.R).

test_that("print.horizons_data shows the empty state and the spectra() hint, and an object with only a log as not empty", {

  obj    <- new_horizons_data()
  logged <- obj
  logged$log <- console_object()$log

  expect_snapshot({
    print(obj)
    print(logged)
  })

})

test_that("print.horizons_data shows the counts, the outcome and the log's warnings and notes", {

  obj <- console_object()

  expect_snapshot(print(obj))

})

test_that("print() and summary() of an object without a log show no Log section, and do not abort", {

  ## An object saved before objects carried a log; neither method validates
  obj <- console_object()
  obj$log <- NULL

  printed <- capture.output(print(obj))
  summed  <- capture.output(summary(obj))

  expect_true(any(grepl("^Data", printed)))
  expect_false(any(grepl("^Log", printed)))
  expect_true(any(grepl("^Data", summed)))
  expect_false(any(grepl("^Log", summed)))

})

test_that("print() and summary() count the masked columns beside the predictors, over the axis's range", {

  ## Ten bands from 4000 to 3982 cm-1, the first two masked
  obj <- mask_axis_columns(make_eval_object(n_configs = 1), c("wn_4000", "wn_3998"))

  printed <- capture.output(print(obj))
  summed  <- capture.output(summary(obj))

  expect_true(any(grepl("8 predictors (4000 to 3982 cm-1, 2 masked)", printed, fixed = TRUE)))
  expect_true(any(grepl("8 predictors (4000 to 3982 cm-1, 2 masked)", summed, fixed = TRUE)))
  expect_true(any(grepl("range: 4000.0 to 3982.0 cm-1", summed, fixed = TRUE)))

})

test_that("print() and summary() give the axis's range for wavenumbers named in scientific notation, as the validator reads them (#307)", {

  d <- data.frame(sample_id = c("a", "b", "c"),
                  `4e3` = c(0.1, 0.2, 0.3), `3.998e3` = c(0.2, 0.3, 0.4), `3.996e3` = c(0.3, 0.4, 0.5),
                  check.names = FALSE)
  obj <- spectra(d, wavelength_cols = c("4e3", "3.998e3", "3.996e3"), verbose = FALSE)

  printed <- capture.output(print(obj))
  summed  <- capture.output(summary(obj))

  expect_true(any(grepl("3 predictors (4000 to 3996 cm-1)", printed, fixed = TRUE)))
  expect_true(any(grepl("range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1", summed, fixed = TRUE)))

})

test_that("summary() gives the axis's spacing, the median step, not the step between its first two columns", {

  ## A 4 cm-1 step at the top of the axis, then 2 cm-1 down to 3900
  obj <- make_axis_object(c(4000, seq(3996, 3900, by = -2)), n = 6L)
  out <- capture.output(summary(obj))

  expect_true(any(grepl("step: 2.00 cm-1", out, fixed = TRUE)))
  expect_false(any(grepl("step: 4.00 cm-1", out, fixed = TRUE)))

})

test_that("summary.horizons_data shows no time for a log row without one, as on a log saved before the column", {

  obj <- console_object()
  obj$log$time <- NULL

  out <- capture.output(summary(obj))

  expect_true(any(startsWith(out, printed_field("", "spectra(): Read 1 OPUS file from 1 path"))))
  expect_false(any(grepl("2026-10-21", out, fixed = TRUE)))

})

test_that("print.horizons_data returns object invisibly", {

  ## Arrange
  obj <- new_horizons_data()

  ## Act
  result <- withVisible(print(obj))

  ## Assert
  expect_false(result$visible)
  expect_identical(result$value, obj)

})


## ---------------------------------------------------------------------------
## summary.horizons_data() — Summary Method
## ---------------------------------------------------------------------------

test_that("summary.horizons_data of an empty object shows the tuning defaults, validate() not run and an empty log", {

  obj <- new_horizons_data()

  expect_snapshot(summary(obj), transform = scrub_summary)

})

test_that("summary.horizons_data returns a horizons_summary, visibly", {

  ## Arrange
  obj <- new_horizons_data()

  ## Act
  result <- withVisible(summary(obj))

  ## Assert
  expect_true(result$visible)
  expect_s3_class(result$value, "horizons_summary")

})

test_that("summary.horizons_data shows the data, configuration, checks and log sections", {

  obj <- console_object()

  expect_snapshot(summary(obj), transform = scrub_summary)

})

test_that("summary.horizons_data shows no schema version or provenance, even on an object carrying them (#130)", {

  ## Arrange: the keys older objects carried
  obj <- new_horizons_data()
  obj$provenance$schema_version <- 1L

  ## Act
  output <- capture.output(summary(obj))

  ## Assert: nothing of either, and the log's section in their place
  expect_false(any(grepl("(?i)schema", output)))
  expect_false(any(grepl("(?i)provenance", output)))
  expect_true(any(grepl("^Log", output)))

})

## ----------------------------------------------------------------------------
## Promoted-class fixtures
## ----------------------------------------------------------------------------
## Each class validator runs its parent's first (ensemble -> fit -> eval ->
## data), so each fixture is built on the one above it. Each carries the
## small table valid_data_slot() returns, as every object a verb promotes
## carries its data: a configured object with no data is refused (#257).

## valid_config_grid(), make_valid_eval() and valid_data_slot() are in
## helper-fixtures.R, which test-accessors.R builds on too.

## A minimal valid horizons_fit built on top of make_valid_eval() — a fit is
## also an eval, so it carries a valid evaluation slot (the validator delegates
## to validate_horizons_eval first). Workflows are structural stubs: the fit
## validator checks names + list-ness, not workflow-trained-ness.
make_valid_fit <- function() {

  obj <- make_valid_eval()

  ## The split the members were scored on, over the data slot's two
  ## samples: A trains, B is the test row each member predicted
  obj$evaluation$split <- structure(list(data   = tibble::tibble(sample_id = c("A", "B"), SOC = c(1.0, 2.0)),
                                         in_id  = 1L,
                                         out_id = NA),
                                    class = c("rsplit", "list"))

  ## The members' tables: two members that kept evaluate()'s point, with
  ## their test-set and cross-validated value of each metric
  metrics <- function(values) stats::setNames(values, names(METRICS))
  members <- list(
    mock_member("cfg_a", test = metrics(c(1.0, 0.1, 0.9, 0.9, 2.0, 0.8)),
                cv = metrics(c(1.1, 0.11, 0.88, 0.88, 1.9, 0.9)), cv_se = metrics(rep(0.05, 6))),
    mock_member("cfg_b", test = metrics(c(2.0, 0.2, 0.8, 0.8, 1.5, 1.1)),
                cv = metrics(c(2.1, 0.21, 0.78, 0.78, 1.4, 1.2)), cv_se = metrics(rep(0.05, 6)))
  )

  obj$models <- c(list(
    workflows         = list(cfg_a = structure(list(), class = "workflow"),
                             cfg_b = structure(list(), class = "workflow")),
    n_models          = 2L,
    best_config       = "cfg_a",
    metric            = "rpd",
    predictor_schema  = c("4000", "3999", "3998"),
    response_bound    = 45.2,
    cv_predictions    = tibble::tibble(),
    test_predictions  = tibble::tibble(sample_id = c("B", "B"), config_id = c("cfg_a", "cfg_b"),
                                       truth = c(2, 2), .pred = c(2.1, 2.3), .pred_unbounded = c(2.1, 2.3))
  ), bind_slices(lapply(members, `[[`, "slice"), "models"), list(
    uq                = list(cfg_a = list(quantile_model = 1, scores = seq(-1, 1, length.out = 10),
                                          level_default = 0.9)),
    ad                = list(cfg_a = list(form = "full", centroid = c(f1 = 0), cov_matrix = matrix(1),
                                          ad_thresholds = c(1, 2, 3, 4))),
    selection_present = FALSE,
    seed              = 42L,
    seed_rule         = SEED_RULE,
    workers           = 1L,
    layout            = NULL,
    control           = NULL,
    timestamp         = Sys.time(),
    runtime_secs      = 30.1
  ))

  class(obj) <- c("horizons_fit", "horizons_eval", "horizons_data", "list")
  obj

}


## ----------------------------------------------------------------------------
## validate_horizons_ensemble()
## ----------------------------------------------------------------------------

## Minimal valid weighted contract on top of make_valid_fit() — an ensemble is
## also a fit, so it carries valid models and evaluation slots (the validator
## delegates to validate_horizons_fit first). A tiny trained workflow for the
## metamodel checks is fit once below.
make_valid_ensemble <- function() {

  weights <- tibble::tibble(
    member = c("cfg_a", "cfg_b"),
    coef   = c(0.6, 0.4)
  )

  obj <- make_valid_fit()

  obj$ensemble <- list(
    method          = "weighted",
    model           = weights,
    weights         = weights,
    predictions     = tibble::tibble(sample_id       = c("S1", "S2"),
                                     .pred           = c(1.1, 2.2),
                                     .pred_unbounded = c(1.1, 2.2),
                                     truth           = c(1.0, 2.0)),
    metrics         = tibble::tibble(.metric    = "rmse",
                                     .estimator = "standard",
                                     .estimate  = 0.15,
                                     n_bounded  = 0L),
    member_metrics  = tibble::tibble(.metric   = c("rmse", "rmse"),
                                     .estimate = c(0.2, 0.3),
                                     config_id = c("cfg_a", "cfg_b"),
                                     n_bounded = c(0L, 0L)),
    improvement     = 0.05,
    oof_predictions = tibble::tibble(.row  = 1:2,
                                     .pred = c(1.2, 2.1),
                                     truth = c(1.0, 2.0)),
    optimize        = TRUE,
    seed            = 42L,
    seed_rule       = SEED_RULE,
    uq              = NULL,
    control         = NULL,
    warnings        = NULL,
    timestamp       = Sys.time(),
    runtime_secs    = 1.5
  )

  class(obj) <- c("horizons_ensemble", "horizons_fit", "horizons_eval",
                  "horizons_data", "list")
  obj

}

## One tiny trained workflow, reused by the metamodel-typed checks.
make_tiny_workflow <- function() {

  df <- tibble::tibble(.truth   = c(1, 2, 3, 4),
                       member_a = c(1.1, 1.9, 3.2, 3.8))

  parsnip::fit(
    workflows::workflow() %>%
      workflows::add_model(parsnip::linear_reg() %>%
                             parsnip::set_engine("lm")) %>%
      workflows::add_formula(.truth ~ .),
    data = df
  )

}

test_that("validate_horizons_ensemble passes a well-formed weighted contract", {

  ## Arrange
  obj <- make_valid_ensemble()

  ## Act & Assert
  expect_identical(validate_horizons_ensemble(obj), obj)

})

test_that("validate_horizons_ensemble refuses predictions without the value before the bound, and readings without their count", {

  obj <- make_valid_ensemble()

  no_unbounded <- obj
  no_unbounded$ensemble$predictions$.pred_unbounded <- NULL
  err <- expect_error(validate_horizons_ensemble(no_unbounded), class = "horizons_error_validation")
  expect_true(any(grepl("predictions must be a data frame with sample_id, .pred, .pred_unbounded, truth",
                        err$findings, fixed = TRUE)))

  no_count <- obj
  no_count$ensemble$metrics$n_bounded <- NULL
  err <- expect_error(validate_horizons_ensemble(no_count), class = "horizons_error_validation")
  expect_true(any(grepl("metrics must be a data frame with .metric, .estimator, .estimate, n_bounded",
                        err$findings, fixed = TRUE)))

  no_member_count <- obj
  no_member_count$ensemble$member_metrics$n_bounded <- NULL
  err <- expect_error(validate_horizons_ensemble(no_member_count), class = "horizons_error_validation")
  expect_true(any(grepl("member_metrics must be a data frame with .metric, .estimate, config_id, n_bounded",
                        err$findings, fixed = TRUE)))

  ## A count that is not a whole number
  double_count <- obj
  double_count$ensemble$metrics$n_bounded <- 0.5
  err <- expect_error(validate_horizons_ensemble(double_count), class = "horizons_error_validation")
  expect_true(any(grepl("metrics$n_bounded must be integer", err$findings, fixed = TRUE)))

})

test_that("validate_horizons_ensemble holds its counts to the results tables' rule, under the fit's setting", {

  obj <- make_valid_ensemble()

  findings_of <- function(x) {
    err <- tryCatch(validate_horizons_ensemble(x), horizons_error_validation = function(e) e)
    if (inherits(err, "horizons_error_validation")) err$findings else character(0)
  }
  has <- function(x, text) any(grepl(text, findings_of(x), fixed = TRUE))

  ## Never negative
  negative <- obj
  negative$ensemble$member_metrics$n_bounded[1] <- -1L
  expect_true(has(negative, "member_metrics holds a negative count n_bounded"))

  ## One value on the rows of a reading: the ensemble's, and each member's
  two <- obj
  two$ensemble$metrics <- dplyr::bind_rows(obj$ensemble$metrics, tibble::tibble(
    .metric = "rpd", .estimator = "standard", .estimate = 2, n_bounded = 1L))
  expect_true(has(two, "metrics holds counts n_bounded that differ within one reading (by the ensemble)"))

  two <- obj
  two$ensemble$member_metrics <- dplyr::bind_rows(obj$ensemble$member_metrics, tibble::tibble(
    .metric = "rpd", .estimate = 2, config_id = "cfg_a", n_bounded = 1L))
  expect_true(has(two, "member_metrics holds counts n_bounded that differ within one reading (by member)"))

  ## The fit applied the bound, so every reading is counted
  uncounted <- obj
  uncounted$ensemble$metrics$n_bounded <- NA_integer_
  expect_true(has(uncounted, "metrics must count on every test-set and training-set row the predictions the response bound changed (n_bounded), since the bound was applied"))

  ## A fit made with it off: its own readings and the ensemble's uncounted
  off <- obj
  off$models$control <- control_horizons(response_bound = FALSE)
  off$models$metrics$n_bounded[off$models$metrics$set != "cv"] <- NA_integer_
  expect_true(has(off, "metrics holds a count n_bounded, though the response bound was not applied"))
  expect_true(has(off, "member_metrics holds a count n_bounded, though the response bound was not applied"))

  off$ensemble$metrics$n_bounded        <- NA_integer_
  off$ensemble$member_metrics$n_bounded <- NA_integer_
  expect_identical(findings_of(off), character(0))

})

test_that("validate_horizons_fit holds the members' counts to the fit's setting: counted with the bound applied, NA with it off", {

  obj <- make_valid_fit()

  findings_of <- function(x) {
    err <- tryCatch(validate_horizons_fit(x), horizons_error_validation = function(e) e)
    if (inherits(err, "horizons_error_validation")) err$findings else character(0)
  }

  ## Turned off after the members were scored under it
  off <- obj
  off$models$control <- control_horizons(response_bound = FALSE)
  expect_identical(findings_of(off),
                   "metrics holds a count n_bounded, though the response bound was not applied (`control_horizons(response_bound = FALSE)`)")

  ## Scored with it off, as fit() writes them
  off$models$metrics$n_bounded[off$models$metrics$set != "cv"] <- NA_integer_
  expect_identical(findings_of(off), character(0))

  ## Applied, a reading left uncounted
  on <- obj
  on$models$metrics$n_bounded[on$models$metrics$set == "train"] <- NA_integer_
  expect_identical(findings_of(on),
                   "metrics must count on every test-set and training-set row the predictions the response bound changed (n_bounded), since the bound was applied")

})

test_that("validate_horizons_ensemble passes a trained workflow for penalized", {

  ## Arrange
  obj                  <- make_valid_ensemble()
  obj$ensemble$method  <- "penalized"
  obj$ensemble$model   <- make_tiny_workflow()

  ## Act & Assert
  expect_identical(validate_horizons_ensemble(obj)$ensemble$method, "penalized")

})

test_that("validate_horizons_ensemble accepts an improvement of NA, which no rank metric to compare leaves", {

  ## build_ensemble_contract() writes NA when the ensemble or every member
  ## has no value of the rank metric
  obj <- make_valid_ensemble()
  obj$ensemble$improvement <- NA_real_

  expect_identical(validate_horizons_ensemble(obj), obj)

})

test_that("validate_horizons_ensemble refuses warnings that are not character, or a contract without the key", {

  obj <- make_valid_ensemble()

  bad <- obj
  bad$ensemble$warnings <- 1
  err <- expect_error(validate_horizons_ensemble(bad), class = "horizons_error_validation")
  expect_true(any(grepl("ensemble$warnings must be NULL or character", err$findings, fixed = TRUE)))

  gone <- obj
  gone$ensemble$warnings <- NULL
  err <- expect_error(validate_horizons_ensemble(gone), class = "horizons_error_validation")
  expect_true(any(grepl("warnings", err$findings, fixed = TRUE)))

  ## Character is accepted
  kept <- obj
  kept$ensemble["warnings"] <- list("A line of the ensemble's own.")
  expect_identical(validate_horizons_ensemble(kept), kept)

})

test_that("validate_horizons_ensemble tolerates NULL oof_predictions and uq", {

  ## Arrange. `[<-` with list(NULL) sets the value to NULL while KEEPING the
  ## key ($<- NULL would remove it and trip the completeness check) — this is
  ## exactly how build_ensemble_contract() constructs NULL-valued keys.
  obj <- make_valid_ensemble()
  obj$ensemble["oof_predictions"] <- list(NULL)
  obj$ensemble["uq"]              <- list(NULL)

  ## Act & Assert
  expect_identical(validate_horizons_ensemble(obj), obj)

})

test_that("validate_horizons_ensemble refuses an optimize or seed that is NULL or not one value of its type (#130)", {

  ## ensemble() always records both, and fit_ensemble_uq() rebuilds the fold
  ## models from them, so neither may be NULL, the wrong type or more than
  ## one value.
  bad <- list(optimize = list(NULL, "yes", c(TRUE, FALSE)),
              seed     = list(NULL, "307", c(307, 308)))

  for (key in names(bad)) {

    for (value in bad[[key]]) {

      obj <- make_valid_ensemble()
      obj$ensemble[key] <- list(value)

      expect_error(suppressMessages(validate_horizons_ensemble(obj)),
                   paste(key, "must be a single"), fixed = TRUE,
                   class = "horizons_error_validation",
                   info = paste(key, paste(deparse(value), collapse = "")))

    }

  }

})

test_that("validate_horizons_ensemble accepts a well-formed CV+ uq bundle", {

  ## Arrange
  obj <- make_valid_ensemble()
  ## 20 calibration rows, enough for intervals at 0.90 (n >= 19)
  obj$ensemble$uq <- list(
    method        = "cv_plus",
    members       = obj$ensemble$weights$member,
    fold_models   = list(tibble::tibble(member = "cfg_a", coef = 1)),
    calib         = tibble::tibble(.row = 1:20, fold = 1L, .pred_oof = 1,
                                   truth = 1, residual = 0),
    n_calib       = 20L,
    level_default = 0.90
  )

  ## Act & Assert
  expect_identical(validate_horizons_ensemble(obj), obj)

})

test_that("validate_horizons_ensemble gates on class and slot presence", {

  ## Every gate aborts with the class the accumulated checks use (#129).

  ## Not a horizons_ensemble
  expect_error(validate_horizons_ensemble(list()), "horizons_ensemble",
               class = "horizons_error_validation")

  ## Classed but no ensemble slot
  hollow <- structure(list(), class = c("horizons_ensemble", "list"))
  expect_error(validate_horizons_ensemble(hollow), "ensemble",
               class = "horizons_error_validation")

  ## Slot without a method
  no_method <- make_valid_ensemble()
  no_method$ensemble$method <- NULL
  expect_error(validate_horizons_ensemble(no_method), "method",
               class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble runs the fit validator first (#129)", {

  ## A broken models slot used to pass: the ensemble validator checked only
  ## its own slot.
  no_ad <- make_valid_ensemble()
  no_ad$models$ad <- NULL

  expect_error(suppressMessages(validate_horizons_ensemble(no_ad)),
               "missing from models: ad",
               class = "horizons_error_validation")

  ## A class vector that claims horizons_ensemble without the fit layer
  ## below it is refused by the fit validator's gate.
  hollow_fit <- make_valid_ensemble()
  hollow_fit$models <- NULL

  expect_error(validate_horizons_ensemble(hollow_fit), "models",
               class = "horizons_error_validation")

  ## And through the fit validator, the evaluation and base contracts.
  bad_eval <- make_valid_ensemble()
  bad_eval$evaluation$best_config <- "cfg_ghost"

  expect_error(suppressMessages(validate_horizons_ensemble(bad_eval)),
               "cfg_ghost",
               class = "horizons_error_validation")

  bad_data      <- make_valid_ensemble()
  bad_data$data <- valid_data_slot()
  bad_data$data$analysis$sample_id <- c("A", "A")

  expect_error(suppressMessages(validate_horizons_ensemble(bad_data)),
               "Duplicate sample_id",
               class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble names a missing contract key", {

  ## Arrange
  obj <- make_valid_ensemble()
  obj$ensemble$weights <- NULL   # NULL removes the key from the list

  ## Act & Assert. A missing weights key also fails the weights checks, so
  ## the pattern names the completeness finding.
  expect_error(
    suppressMessages(validate_horizons_ensemble(obj)),
    "missing from ensemble: weights",
    fixed = TRUE,
    class = "horizons_error_validation"
  )

})

test_that("validate_horizons_ensemble rejects an unknown method", {

  obj <- make_valid_ensemble()
  obj$ensemble$method <- "bogus"

  expect_error(validate_horizons_ensemble(obj),
               "method must be one of: weighted, penalized, xgb", fixed = TRUE,
               class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble enforces per-method model typing", {

  ## weighted carrying a workflow
  wrong_weighted <- make_valid_ensemble()
  wrong_weighted$ensemble$model <- make_tiny_workflow()
  expect_error(validate_horizons_ensemble(wrong_weighted),
               "must be the weights tibble", fixed = TRUE,
               class = "horizons_error_validation")

  ## weighted carrying a tibble of coefficients without member names
  no_member <- make_valid_ensemble()
  no_member$ensemble$model <- no_member$ensemble$weights["coef"]
  expect_error(validate_horizons_ensemble(no_member),
               "must be the weights tibble", fixed = TRUE,
               class = "horizons_error_validation")

  ## penalized carrying a tibble
  wrong_penalized <- make_valid_ensemble()
  wrong_penalized$ensemble$method <- "penalized"
  expect_error(validate_horizons_ensemble(wrong_penalized),
               "must be a trained <workflow>", fixed = TRUE,
               class = "horizons_error_validation")

  ## penalized carrying an untrained workflow
  untrained <- make_valid_ensemble()
  untrained$ensemble$method <- "penalized"
  untrained$ensemble$model  <- workflows::workflow() %>%
    workflows::add_model(parsnip::linear_reg() %>%
                           parsnip::set_engine("lm")) %>%
    workflows::add_formula(.truth ~ .)
  expect_error(validate_horizons_ensemble(untrained),
               "must be a trained <workflow>", fixed = TRUE,
               class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble rejects malformed weights", {

  ## For the weighted method model and weights are the same object, so each
  ## case edits both; otherwise "model and weights must be identical" fires
  ## as well. Each pattern names the weights finding the case targets.

  ## Missing coef column (the model-typing check also refuses this model)
  no_coef <- make_valid_ensemble()
  no_coef$ensemble$weights <- tibble::tibble(member = c("a", "b"))
  no_coef$ensemble$model   <- no_coef$ensemble$weights
  expect_error(validate_horizons_ensemble(no_coef),
               "weights must be a data frame with member and coef columns",
               fixed = TRUE, class = "horizons_error_validation")

  ## Single member, with member_metrics kept to that member
  one_row <- make_valid_ensemble()
  one_row$ensemble$weights <- tibble::tibble(member = "cfg_a", coef = 1)
  one_row$ensemble$model   <- one_row$ensemble$weights
  one_row$ensemble$member_metrics <- one_row$ensemble$member_metrics[1, ]
  expect_error(validate_horizons_ensemble(one_row),
               "weights needs at least 2 members; found 1",
               fixed = TRUE, class = "horizons_error_validation")

  ## NA coefficient
  na_coef <- make_valid_ensemble()
  na_coef$ensemble$weights$coef[1] <- NA_real_
  na_coef$ensemble$model <- na_coef$ensemble$weights
  expect_error(validate_horizons_ensemble(na_coef),
               "weights$coef must be numeric with no NAs",
               fixed = TRUE, class = "horizons_error_validation")

  ## Duplicate members
  dup <- make_valid_ensemble()
  dup$ensemble$weights$member <- c("a", "a")
  dup$ensemble$model <- dup$ensemble$weights
  dup$ensemble$member_metrics$config_id <- c("a", "a")
  expect_error(validate_horizons_ensemble(dup),
               "Duplicate members in weights",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble rejects malformed data-frame slots", {

  ## predictions missing truth
  no_truth <- make_valid_ensemble()
  no_truth$ensemble$predictions <- tibble::tibble(sample_id = "S1", .pred = 1)
  expect_error(validate_horizons_ensemble(no_truth),
               "predictions must be a data frame with sample_id, .pred, .pred_unbounded, truth",
               fixed = TRUE, class = "horizons_error_validation")

  ## predictions carrying the out-of-fold column in place of .pred, as a
  ## data frame, where `$.pred` would partially match it
  no_pred <- make_valid_ensemble()
  no_pred$ensemble$predictions <- data.frame(sample_id = "S1", .pred_oof = 1, truth = 1)
  expect_error(validate_horizons_ensemble(no_pred),
               "predictions must be a data frame with sample_id, .pred, .pred_unbounded, truth",
               fixed = TRUE, class = "horizons_error_validation")

  ## predictions with every column, one of them not numeric
  char_pred <- make_valid_ensemble()
  char_pred$ensemble$predictions$.pred <- as.character(char_pred$ensemble$predictions$.pred)
  expect_error(validate_horizons_ensemble(char_pred),
               "predictions columns .pred, .pred_unbounded and truth must be numeric",
               fixed = TRUE, class = "horizons_error_validation")

  ## oof_predictions missing .row
  no_row <- make_valid_ensemble()
  no_row$ensemble$oof_predictions <- tibble::tibble(.pred = 1, truth = 1)
  expect_error(validate_horizons_ensemble(no_row),
               "oof_predictions must be NULL or a data frame with .row, .pred, truth",
               fixed = TRUE, class = "horizons_error_validation")

  ## oof_predictions missing truth
  no_oof_truth <- make_valid_ensemble()
  no_oof_truth$ensemble$oof_predictions <- tibble::tibble(.row = 1:2, .pred = c(1.2, 2.1))
  expect_error(validate_horizons_ensemble(no_oof_truth),
               "oof_predictions must be NULL or a data frame with .row, .pred, truth",
               fixed = TRUE, class = "horizons_error_validation")

  ## member_metrics referencing a non-member
  stranger <- make_valid_ensemble()
  stranger$ensemble$member_metrics$config_id[1] <- "cfg_zz"
  expect_error(validate_horizons_ensemble(stranger),
               "member_metrics references non-member config_ids: cfg_zz",
               fixed = TRUE, class = "horizons_error_validation")

  ## metrics missing each of its columns, and member_metrics the metric name
  for (col in c(".metric", ".estimator", ".estimate")) {

    no_col <- make_valid_ensemble()
    no_col$ensemble$metrics[[col]] <- NULL
    expect_error(validate_horizons_ensemble(no_col),
                 "metrics must be a data frame with .metric, .estimator, .estimate",
                 fixed = TRUE, class = "horizons_error_validation", info = col)

  }

  no_member_metric <- make_valid_ensemble()
  no_member_metric$ensemble$member_metrics$.metric <- NULL
  expect_error(validate_horizons_ensemble(no_member_metric),
               "member_metrics must be a data frame with .metric, .estimate, config_id",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_ensemble rejects a malformed uq bundle", {

  ## Not a list
  not_list <- make_valid_ensemble()
  not_list$ensemble$uq <- "not a list"
  expect_error(validate_horizons_ensemble(not_list),
               "uq must be NULL or a CV+ bundle", fixed = TRUE,
               class = "horizons_error_validation")

  ## Wrong discriminator
  wrong_method <- make_valid_ensemble()
  wrong_method$ensemble$uq <- list(method = "split_conformal",
                                   fold_models = list(), calib = NULL,
                                   n_calib = 0L, level_default = 0.9)
  expect_error(validate_horizons_ensemble(wrong_method),
               "uq must be NULL or a CV+ bundle", fixed = TRUE,
               class = "horizons_error_validation")

  ## Missing core fields
  hollow_uq <- make_valid_ensemble()
  hollow_uq$ensemble$uq <- list(method = "cv_plus")
  expect_error(validate_horizons_ensemble(hollow_uq),
               "uq must be NULL or a CV+ bundle", fixed = TRUE,
               class = "horizons_error_validation")

  ## A well-formed bundle (as accepted above) less one piece at a time
  bundle <- list(
    method        = "cv_plus",
    fold_models   = list(tibble::tibble(member = "cfg_a", coef = 1)),
    calib         = tibble::tibble(.row = 1L, fold = 1L, .pred_oof = 1,
                                   truth = 1, residual = 0),
    n_calib       = 1L,
    level_default = 0.90
  )

  for (key in c("fold_models", "calib", "n_calib", "level_default")) {

    obj <- make_valid_ensemble()
    obj$ensemble$uq <- bundle[setdiff(names(bundle), key)]
    expect_error(validate_horizons_ensemble(obj),
                 "uq must be NULL or a CV+ bundle", fixed = TRUE,
                 class = "horizons_error_validation", info = key)

  }

  no_pred_oof <- make_valid_ensemble()
  no_pred_oof$ensemble$uq <- bundle
  no_pred_oof$ensemble$uq$calib$.pred_oof <- NULL
  expect_error(validate_horizons_ensemble(no_pred_oof),
               "uq$calib must be a data frame with .row, fold, .pred_oof, truth, residual",
               fixed = TRUE, class = "horizons_error_validation")

  ## A members list naming another member set: stale or foreign
  foreign <- make_valid_ensemble()
  foreign$ensemble$uq <- c(bundle, list(members = c("cfg_a", "cfg_c")))
  expect_error(validate_horizons_ensemble(foreign),
               "uq$members does not match weights$member", fixed = TRUE,
               class = "horizons_error_validation")

})


test_that("the fit and ensemble validators refuse a runtime that is not a single non-negative number", {

  for (runtime in list(-1, NA_real_, "1.5", c(1, 2))) {

    label <- paste(deparse(runtime), collapse = "")

    fit_obj <- make_valid_fit()
    fit_obj$models$runtime_secs <- runtime
    expect_error(suppressMessages(validate_horizons_fit(fit_obj)),
                 "runtime_secs must be a single non-negative numeric", fixed = TRUE,
                 class = "horizons_error_validation", info = paste("models", label))

    ens_obj <- make_valid_ensemble()
    ens_obj$ensemble$runtime_secs <- runtime
    expect_error(suppressMessages(validate_horizons_ensemble(ens_obj)),
                 "runtime_secs must be a single non-negative numeric", fixed = TRUE,
                 class = "horizons_error_validation", info = paste("ensemble", label))

  }

})


## ----------------------------------------------------------------------------
## validate_horizons_eval()
## ----------------------------------------------------------------------------

test_that("validate_horizons_eval passes a well-formed evaluation slot", {

  ## Arrange
  obj <- make_valid_eval()

  ## Act & Assert
  expect_identical(validate_horizons_eval(obj), obj)

})

test_that("validate_horizons_eval gates on class and slot presence", {

  ## Not a horizons_eval: the gate's own finding, since the header names the
  ## class on every refusal
  err <- expect_error(validate_horizons_eval(list()), class = "horizons_error_validation")
  expect_true(any(grepl("is not a <horizons_eval> object", err$findings, fixed = TRUE)))

  ## Classed but no evaluation slot: refused by the gate itself, before the
  ## key checks below it, which would name evaluation too
  hollow <- structure(list(), class = c("horizons_eval", "list"))
  expect_error(validate_horizons_eval(hollow),
               "Object has no evaluation slot to validate", fixed = TRUE,
               class = "horizons_error_validation")

})

test_that("validate_horizons_eval runs the base validator at the full stage (#129)", {

  ## A valid table passes through the chain.
  obj      <- make_valid_eval()
  obj$data <- valid_data_slot()

  ## The split keeps the id and the outcome the role map names
  obj$evaluation$split$data <- tibble::tibble(sample_id = character(), SOC = numeric())

  expect_identical(validate_horizons_eval(obj), obj)

  ## A duplicate sample_id, which only warns at the raw stage, aborts.
  dup <- obj
  dup$data$analysis$sample_id <- c("A", "A")

  expect_error(suppressMessages(validate_horizons_eval(dup)),
               "Duplicate sample_id",
               class = "horizons_error_validation")

  ## An analysis table without a role map fails the base validator's gate.
  unpaired <- obj
  unpaired$data$role_map <- NULL

  expect_error(validate_horizons_eval(unpaired), "role_map",
               class = "horizons_error_validation")

})

test_that("validate_horizons_eval requires results to cover the config table exactly (#129)", {

  ## A config with no row: failed, pruned and not-evaluated configs keep
  ## theirs, so a missing one was lost.
  lost <- make_valid_eval()
  lost$config$configs <- valid_config_grid(c("cfg_a", "cfg_b", "cfg_c"))

  err <- tryCatch(suppressMessages(capture.output(validate_horizons_eval(lost))),
                  error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "results has no row for a configuration of config$configs: cfg_c", fixed = TRUE)

  ## A row with no config.
  foreign <- make_valid_eval()
  foreign$config$configs <- valid_config_grid("cfg_a")

  err <- tryCatch(suppressMessages(capture.output(validate_horizons_eval(foreign))),
                  error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_match(conditionMessage(err), "results has a row for a configuration not in config$configs: cfg_b", fixed = TRUE)

  ## A large loss names five and counts the rest.
  many <- make_valid_eval()
  many$config$configs <- valid_config_grid(c("cfg_a", "cfg_b", sprintf("cfg_%02d", 1:8)))

  err <- tryCatch(suppressMessages(capture.output(validate_horizons_eval(many))),
                  error = function(e) e)

  expect_match(conditionMessage(err),
               "cfg_01, cfg_02, cfg_03, cfg_04, cfg_05, and 3 more", fixed = TRUE)

  ## Without a config table there is nothing to cover: the missing table is
  ## the one finding (#212).
  no_configs <- make_valid_eval()
  no_configs$config <- NULL

  err <- tryCatch(validate_horizons_eval(no_configs), error = function(e) e)

  expect_s3_class(err, "horizons_error_validation")
  expect_identical(err$findings,
                   "config$configs must be the configuration grid `configure()` wrote (a data frame)")

})

test_that("validate_horizons_eval checks workers without layout (#129)", {

  ## workers was checked only inside the axis's branch, so a malformed
  ## count passed on an object without the axis.
  obj <- make_valid_eval()
  obj$evaluation$layout  <- NULL
  obj$evaluation$workers <- -2

  expect_error(suppressMessages(validate_horizons_eval(obj)),
               "workers",
               class = "horizons_error_validation")

  obj$evaluation$workers <- c(2L, 4L)

  expect_error(suppressMessages(validate_horizons_eval(obj)),
               "workers",
               class = "horizons_error_validation")

})

test_that("validate_horizons_eval enforces I5: best_config names a real config", {

  ## best_config absent from results (and from the config catalog, which is
  ## reported too)
  ghost_result <- make_valid_eval()
  ghost_result$evaluation$best_config <- "cfg_ghost"
  expect_error(
    suppressMessages(validate_horizons_eval(ghost_result)),
    "best_config (cfg_ghost) is not present in results$config_id",
    fixed = TRUE,
    class = "horizons_error_validation"
  )

  ## best_config present in the tables but not in the config catalog: the
  ## coverage check reports the same mismatch, and the catalog check names
  ## best_config
  ghost_config <- make_valid_eval()
  ghost_config$evaluation[RESULTS_TABLES] <- relabel_configs(ghost_config$evaluation[RESULTS_TABLES],
                                                                c("cfg_a", "cfg_b"), c("cfg_x", "cfg_b"))
  ghost_config$evaluation$best_config <- "cfg_x"

  err <- expect_error(suppressMessages(validate_horizons_eval(ghost_config)), class = "horizons_error_validation")
  expect_true(any(grepl("best_config (cfg_x) is not present in config$configs$config_id", err$findings, fixed = TRUE)))
  expect_true(any(grepl("results has no row for a configuration of config$configs: cfg_a", err$findings,
                        fixed = TRUE)))

})

test_that("validate_horizons_eval rejects a malformed results table", {

  ## Missing a column
  no_status <- make_valid_eval()
  no_status$evaluation$results$status <- NULL
  expect_error(suppressMessages(validate_horizons_eval(no_status)),
               "results must have exactly the columns config_id <character>, outcome <character>, status <character>",
               fixed = TRUE, class = "horizons_error_validation")

  ## Zero rows. An empty table also leaves the configs and best_config
  ## without a row, which is reported too.
  empty <- make_valid_eval()
  empty$evaluation$results <- empty$evaluation$results[0, ]
  empty$evaluation$best_config <- "cfg_a"
  expect_error(suppressMessages(validate_horizons_eval(empty)),
               "results has no rows",
               fixed = TRUE, class = "horizons_error_validation")

  ## Duplicate config_id, against a one-config grid so the rows still cover
  ## it
  dup <- make_valid_eval()
  dup$evaluation$results$config_id <- c("cfg_a", "cfg_a")
  dup$config$configs <- valid_config_grid("cfg_a")
  err <- expect_error(suppressMessages(validate_horizons_eval(dup)), class = "horizons_error_validation")
  expect_true(any(grepl("results holds a configuration more than once", err$findings, fixed = TRUE)))

})

test_that("validate_horizons_eval refuses a broken table through table_findings(), and accepts evaluate()'s", {

  ## The rules themselves are table_findings()' (test-utils-tables.R); one
  ## broken table shows the validator reaches them
  short <- make_valid_eval()
  short$evaluation$metrics <- short$evaluation$metrics[short$evaluation$metrics$config_id == "cfg_a", ]

  err <- expect_error(suppressMessages(validate_horizons_eval(short)), class = "horizons_error_validation")
  expect_true(any(grepl("metrics must hold 18 pooled rows for each scored configuration", err$findings, fixed = TRUE)))
  expect_identical(err$findings, table_findings(short$evaluation, c("cfg_a", "cfg_b"), "SOC", slot = "evaluation"))

  valid <- make_valid_eval()
  expect_identical(validate_horizons_eval(valid), valid)

})

test_that("both validators require metric and reject an unknown one in the same words", {

  ## The message of the validation error each raises, or what it did instead
  refusal <- function(validate, obj) {
    tryCatch({ suppressMessages(validate(obj)); "no error" },
             horizons_error_validation = function(e) conditionMessage(e))
  }

  ev  <- make_valid_eval()
  fit <- make_valid_fit()
  ev$evaluation$metric <- "banana"
  fit$models$metric    <- "banana"

  expect_match(refusal(validate_horizons_eval, ev),
               "metric must be one of: rmse, rrmse, rsq_trad, ccc, rpd, mae", fixed = TRUE)
  expect_match(refusal(validate_horizons_fit, fit),
               "metric must be one of: rmse, rrmse, rsq_trad, ccc, rpd, mae", fixed = TRUE)

  ## The field under its earlier name, rank_metric, does not stand in for it
  renamed <- function(slot) {
    names(slot)[names(slot) == "metric"] <- "rank_metric"
    slot
  }

  ev  <- make_valid_eval()
  fit <- make_valid_fit()
  ev$evaluation <- renamed(ev$evaluation)
  fit$models    <- renamed(fit$models)

  for (msg in c(refusal(validate_horizons_eval, ev), refusal(validate_horizons_fit, fit))) {
    expect_match(msg, "keys missing from (evaluation|models): metric")
    expect_match(msg, "metric must be one of", fixed = TRUE)
  }

})

test_that("both validators refuse results holding rsq in place of rsq_trad, and a metric of rsq, and take rsq_trad", {

  ## Readings of the squared correlation where R² as 1 - SSE/SST now is
  old_eval <- make_valid_eval()
  old_eval$evaluation$metrics$.metric[old_eval$evaluation$metrics$.metric == "rsq_trad"] <- "rsq"
  err <- expect_error(suppressMessages(validate_horizons_eval(old_eval)), class = "horizons_error_validation")
  expect_true(any(grepl(".metric holds \"rsq\"", err$findings, fixed = TRUE)))

  old_fit <- make_valid_fit()
  old_fit$models$metrics$.metric[old_fit$models$metrics$.metric == "rsq_trad"] <- "rsq"
  err <- expect_error(suppressMessages(validate_horizons_fit(old_fit)), class = "horizons_error_validation")
  expect_true(any(grepl(".metric holds \"rsq\"", err$findings, fixed = TRUE)))

  ## rsq is no metric of the set; rsq_trad ranks like any other
  ev  <- make_valid_eval()
  fit <- make_valid_fit()

  ev$evaluation$metric <- "rsq"
  fit$models$metric    <- "rsq"
  expect_error(suppressMessages(validate_horizons_eval(ev)), "metric must be one of",
               fixed = TRUE, class = "horizons_error_validation")
  expect_error(suppressMessages(validate_horizons_fit(fit)), "metric must be one of",
               fixed = TRUE, class = "horizons_error_validation")

  ev$evaluation$metric                  <- "rsq_trad"
  ev$evaluation$scoring$settings$metric <- "rsq_trad"
  fit$models$metric                     <- "rsq_trad"
  expect_no_error(validate_horizons_eval(ev))
  expect_no_error(validate_horizons_fit(fit))

})

test_that("validate_horizons_eval rejects a non-rsplit split", {

  obj <- make_valid_eval()
  obj$evaluation$split <- list()
  expect_error(suppressMessages(validate_horizons_eval(obj)),
               "split must be an <rsplit> object",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_eval rejects fractional or negative sample counts", {

  frac <- make_valid_eval()
  frac$evaluation$n_train <- 80.5
  expect_error(suppressMessages(validate_horizons_eval(frac)),
               "n_train must be a single non-negative whole number",
               fixed = TRUE, class = "horizons_error_validation")

  neg <- make_valid_eval()
  neg$evaluation$n_test <- -1L
  expect_error(suppressMessages(validate_horizons_eval(neg)),
               "n_test must be a single non-negative whole number",
               fixed = TRUE, class = "horizons_error_validation")

})


## ----------------------------------------------------------------------------
## validate_horizons_fit()
## ----------------------------------------------------------------------------

test_that("validate_horizons_fit passes a well-formed models slot", {

  obj <- make_valid_fit()
  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("validate_horizons_fit refuses a broken members table through table_findings(), and a workflow whose member did not succeed", {

  ## A column of another type than the members' tables hold, named by the
  ## same check the evaluation's tables are held to
  obj <- make_valid_fit()
  obj$models$results$cv_above_test   <- c(FALSE, NA_integer_)
  obj$models$search$start_grid_size <- c(9, NA_real_)

  err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")

  role_map <- obj$data$role_map
  expect_identical(err$findings, table_findings(obj$models, obj$config$configs$config_id,
                                                role_map$variable[role_map$role == "outcome"], slot = "models"))
  expect_true(any(startsWith(err$findings, "results must have exactly the columns")))
  expect_true(any(startsWith(err$findings, "search must have exactly the columns")))

  ## A member's own rule: a status the members do not take
  obj <- make_valid_fit()
  obj$models$results$status[2] <- "search_skipped"
  err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")
  expect_true(any(grepl("status holds \"search_skipped\"", err$findings, fixed = TRUE)))

  ## A fitted workflow is a member that succeeded
  obj <- make_valid_fit()
  failed <- mock_member("cfg_b", status = "failed")$slice
  for (name in RESULTS_TABLES) {
    obj$models[[name]] <- dplyr::bind_rows(obj$models[[name]][obj$models[[name]]$config_id != "cfg_b", ],
                                           failed[[name]])
  }
  err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")
  expect_identical(err$findings,
                   "workflows holds a member without status \"success\" in results: \"cfg_b\"")

  ## The tables fit() writes pass
  obj <- make_valid_fit()
  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("validate_horizons_eval holds a screened evaluation's response bound to the outcome's range, and an unscreened one's to NULL", {

  obj <- make_valid_eval()
  expect_identical(validate_horizons_eval(obj), obj)

  for (bad in list(NULL, Inf, c(1, 2), "45", -1)) {
    edited <- obj
    edited$evaluation["response_bound"] <- list(bad)
    err <- expect_error(suppressMessages(validate_horizons_eval(edited)), class = "horizons_error_validation",
                        label = deparse1(bad))
    expect_true(any(startsWith(err$findings, "response_bound must be a single finite numeric")),
                label = deparse1(bad))
  }

  ## The cold start's record scored nothing, so it has none
  cold <- obj
  cold$evaluation$screened <- FALSE
  cold$evaluation["scoring"] <- list(NULL)
  err <- expect_error(suppressMessages(validate_horizons_eval(cold)), class = "horizons_error_validation")
  expect_true("response_bound must be NULL on an evaluation nothing was scored in" %in% err$findings)

  ## A missing key is a missing key
  gone <- obj
  gone$evaluation$response_bound <- NULL
  err <- expect_error(suppressMessages(validate_horizons_eval(gone)), class = "horizons_error_validation")
  expect_true(any(grepl("missing from evaluation: response_bound", err$findings, fixed = TRUE)))

})

test_that("validate_horizons_fit refuses test predictions without their columns, with a member's sample twice, or of a member with no workflow", {

  rule <- "test_predictions must be a data frame of exactly"

  obj <- make_valid_fit()
  obj$models$test_predictions$.pred_unbounded <- NULL
  err <- tryCatch(validate_horizons_fit(obj), horizons_error_validation = function(e) e)
  expect_s3_class(err, "horizons_error_validation")
  expect_true(any(startsWith(as.character(err$findings), rule)))

  obj <- make_valid_fit()
  obj$models$test_predictions <- obj$models$test_predictions[c(1, 1:2), ]
  err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")
  expect_identical(err$findings, "test_predictions holds a member's prediction of a sample more than once")

  obj <- make_valid_fit()
  stray <- obj$models$test_predictions[1, ]
  stray$config_id <- "cfg_z"
  obj$models$test_predictions <- dplyr::bind_rows(obj$models$test_predictions, stray)
  err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")
  expect_identical(err$findings, "test_predictions holds a member with no fitted workflow: \"cfg_z\"")

  obj <- make_valid_fit()
  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("validate_horizons_fit refuses test predictions that leave out a member's test row, or hold a sample the split does not test", {

  rule <- paste("test_predictions must hold each member's prediction of every test row of evaluation$split and",
                "of no other sample;")

  ## cfg_b's prediction of the test row left out
  obj <- make_valid_fit()
  obj$models$test_predictions <- obj$models$test_predictions[obj$models$test_predictions$config_id != "cfg_b", ]
  err <- tryCatch(validate_horizons_fit(obj), horizons_error_validation = function(e) e)
  expect_s3_class(err, "horizons_error_validation")
  expect_identical(err$findings, paste(rule, "member \"cfg_b\" does not"))

  ## cfg_a's row moved onto the training sample
  obj <- make_valid_fit()
  obj$models$test_predictions$sample_id[obj$models$test_predictions$config_id == "cfg_a"] <- "A"
  err <- tryCatch(validate_horizons_fit(obj), horizons_error_validation = function(e) e)
  expect_s3_class(err, "horizons_error_validation")
  expect_identical(err$findings, paste(rule, "member \"cfg_a\" does not"))

  ## A member with no rows at all
  obj <- make_valid_fit()
  obj$models$test_predictions <- obj$models$test_predictions[0, ]
  err <- tryCatch(validate_horizons_fit(obj), horizons_error_validation = function(e) e)
  expect_s3_class(err, "horizons_error_validation")
  expect_identical(err$findings, paste(rule, "members \"cfg_a\" and \"cfg_b\" do not"))

})

test_that("validate_horizons_fit refuses a missing response_bound or selection_present, or a selection_present that is not TRUE or FALSE (#130)", {

  ## fit() writes both on every path, so neither is optional.
  for (key in c("response_bound", "selection_present")) {

    gone <- make_valid_fit()
    gone$models[[key]] <- NULL   # NULL removes the key

    expect_error(suppressMessages(validate_horizons_fit(gone)),
                 paste0("missing from models: ", key),
                 class = "horizons_error_validation", info = key)

    ## Kept as a key but NULL is as good as missing. `[<-` with list(NULL)
    ## keeps the key, so the completeness check passes and the value check
    ## has to catch it.
    null_value <- make_valid_fit()
    null_value$models[key] <- list(NULL)

    expect_error(suppressMessages(validate_horizons_fit(null_value)), key,
                 class = "horizons_error_validation", info = key)

  }

  obj <- make_valid_fit()
  obj$models$selection_present <- NA

  expect_error(suppressMessages(validate_horizons_fit(obj)), "selection_present",
               class = "horizons_error_validation")

  obj$models$selection_present <- TRUE
  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("the validators refuse a slot without the run's seed and its rule, with the remedy, or with either malformed", {

  ## Every modeling verb records both, so a slot without them was made
  ## before they were recorded, and is re-run
  cases <- list(
    evaluation = list(obj = make_valid_eval(),     check = validate_horizons_eval,     remedy = EVAL_REMEDY),
    models     = list(obj = make_valid_fit(),      check = validate_horizons_fit,      remedy = FIT_REMEDY),
    ensemble   = list(obj = make_valid_ensemble(), check = validate_horizons_ensemble, remedy = ENSEMBLE_REMEDY)
  )

  for (slot in names(cases)) {

    case <- cases[[slot]]

    expect_identical(case$check(case$obj), case$obj)

    for (key in c("seed", "seed_rule")) {

      gone <- case$obj
      gone[[slot]][[key]] <- NULL

      err <- expect_error(suppressMessages(case$check(gone)), paste0("missing from ", slot, ": ", key),
                          class = "horizons_error_validation", info = paste(slot, key))
      expect_match(conditionMessage(err), case$remedy, fixed = TRUE, info = paste(slot, key))

    }

    for (bad in list(NULL, NA_integer_, 1.5, c(1L, 2L), "42", 2^31)) {

      broken <- case$obj
      broken[[slot]]["seed"] <- list(bad)

      expect_error(suppressMessages(case$check(broken)), paste0(slot, "$seed must be"), fixed = TRUE,
                   class = "horizons_error_validation", info = paste(slot, deparse(bad)))

    }

    for (bad in list(NULL, 0L, 1.5, NA_integer_)) {

      broken <- case$obj
      broken[[slot]]["seed_rule"] <- list(bad)

      expect_error(suppressMessages(case$check(broken)), paste0(slot, "$seed_rule must be"), fixed = TRUE,
                   class = "horizons_error_validation", info = paste(slot, deparse(bad)))

    }

  }

})

test_that("validate_horizons_fit takes its required keys from the constructor", {

  ## Every key new_horizons_data() declares for the slot is required, ad
  ## included: fit() writes them all.
  no_ad <- make_valid_fit()
  no_ad$models$ad <- NULL

  expect_error(suppressMessages(validate_horizons_fit(no_ad)),
               "missing from models: ad",
               class = "horizons_error_validation")

  expect_identical(contract_keys("models"), names(new_horizons_data()$models))
  expect_identical(contract_keys("evaluation"),
                   setdiff(names(new_horizons_data()$evaluation),
                           c("workers", "layout")))
  expect_identical(contract_keys("ensemble"), names(new_horizons_data()$ensemble))

})

test_that("an object without row_index is a valid fit, and a stray one is not read (#131)", {

  obj <- make_valid_fit()

  expect_false("row_index" %in% names(obj$models))
  expect_identical(validate_horizons_fit(obj), obj)

  ## A malformed row_index left on an object is not checked: nothing reads it.
  obj$models$row_index <- "not a map"
  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("validate_horizons_fit tolerates a NULL uq or ad slot (compute_uq or compute_ad = FALSE)", {

  obj <- make_valid_fit()
  obj$models["uq"] <- list(NULL)

  expect_identical(validate_horizons_fit(obj), obj)

  obj <- make_valid_fit()
  obj$models["ad"] <- list(NULL)

  expect_identical(validate_horizons_fit(obj), obj)

})

test_that("validate_horizons_fit gates on class and slot presence", {

  ## Not a horizons_fit: the gate's own finding, since the header names the
  ## class on every refusal
  err <- expect_error(validate_horizons_fit(list()), class = "horizons_error_validation")
  expect_true(any(grepl("is not a <horizons_fit> object", err$findings, fixed = TRUE)))

  ## Classed but no models slot
  hollow <- structure(list(), class = c("horizons_fit", "list"))
  expect_error(validate_horizons_fit(hollow), "models",
               class = "horizons_error_validation")

})

test_that("validate_horizons_fit reaches the base contract through the eval validator (#129)", {

  obj      <- make_valid_fit()
  obj$data <- valid_data_slot()

  ## The split keeps the id and the outcome the role map names
  obj$evaluation$split$data <- tibble::tibble(sample_id = c("A", "B"), SOC = c(1.0, 2.0))

  expect_identical(validate_horizons_fit(obj), obj)

  ## An id role off sample_id, a base-contract failure, surfaces here.
  obj$data$role_map$role <- c("meta", "predictor", "predictor", "predictor", "id")

  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "must be on sample_id",
               class = "horizons_error_validation")

})

test_that("validate_horizons_fit enforces the response_bound guardrail contract", {

  ## Negative bound: the clamp would compare predictions against a nonsense
  ## threshold, silently winsorizing everything.
  neg <- make_valid_fit()
  neg$models$response_bound <- -5
  expect_error(suppressMessages(validate_horizons_fit(neg)),
               "above the lower bound of outcome_range (0)",
               fixed = TRUE, class = "horizons_error_validation")

  ## Non-finite bound. The range finding above starts with the same words,
  ## so the pattern is anchored to the end of the finding's line.
  inf <- make_valid_fit()
  inf$models$response_bound <- Inf
  expect_error(suppressMessages(validate_horizons_fit(inf)),
               "(?m)response_bound must be a single finite numeric$",
               perl = TRUE, class = "horizons_error_validation")

  ## Length > 1
  vec <- make_valid_fit()
  vec$models$response_bound <- c(45.2, 90.4)
  expect_error(suppressMessages(validate_horizons_fit(vec)),
               "(?m)response_bound must be a single finite numeric$",
               perl = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit enforces I6: workflow keys are a subset of config ids", {

  obj <- make_valid_fit()
  names(obj$models$workflows) <- c("cfg_a", "cfg_ghost")
  obj$models$n_models <- 2L
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "workflows keys not present in config$configs$config_id: cfg_ghost",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit enforces I7: uq keys are a subset of workflow keys", {

  ## A UQ bundle keyed by a config with no fitted workflow would be unreachable
  ## at predict time.
  obj <- make_valid_fit()
  obj$models$uq <- list(cfg_ghost = list(quantile_model = 1))
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "uq keys not present in workflows: cfg_ghost",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit enforces the AD-subset invariant", {

  ## AD metadata keyed by a config with no fitted workflow is unreachable at
  ## predict time — same contract as uq.
  obj <- make_valid_fit()
  obj$models$ad <- list(cfg_ghost = list(form = "full", centroid = 1, cov_matrix = 1,
                                         ad_thresholds = 1:4))
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "ad keys not present in workflows: cfg_ghost",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit rejects a uq or ad slot that is not a named list", {

  for (slot in c("uq", "ad")) {

    for (value in list("not a list", list(1))) {

      obj <- make_valid_fit()
      obj$models[[slot]] <- value
      expect_error(suppressMessages(validate_horizons_fit(obj)),
                   paste0(slot, " must be NULL or a named list keyed by config_id"),
                   fixed = TRUE, class = "horizons_error_validation",
                   info = paste(slot, class(value)))

    }

  }

})

test_that("validate_horizons_fit requires every metric of each member in metrics and an rsplit split", {

  ## The fit slot's own copies, not the evaluation's: a broken models slot
  ## must not pass while evaluation stays clean
  for (metric in names(METRICS)) {

    obj <- make_valid_fit()
    obj$models$metrics <- obj$models$metrics[!(obj$models$metrics$config_id == "cfg_a" &
                                                 obj$models$metrics$.metric == metric), ]
    expect_error(suppressMessages(validate_horizons_fit(obj)),
                 "metrics must hold 18 pooled rows for each scored configuration",
                 fixed = TRUE, class = "horizons_error_validation", info = metric)

  }

  obj <- make_valid_fit()
  obj$evaluation$split <- list()
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "split must be an <rsplit> object",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit rejects an n_models that is not the one number of workflows", {

  ## Two workflows: a different count, the count as text, more than one
  ## value and NA are each refused
  for (n_models in list(5L, "2", c(2, 2), NA_real_)) {

    obj <- make_valid_fit()
    obj$models$n_models <- n_models
    expect_error(suppressMessages(validate_horizons_fit(obj)),
                 "n_models must equal",
                 fixed = TRUE, class = "horizons_error_validation",
                 info = paste(deparse(n_models), collapse = ""))

  }

})

test_that("validate_horizons_fit rejects an empty predictor_schema", {

  obj <- make_valid_fit()
  obj$models$predictor_schema <- character(0)
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "predictor_schema must be a non-empty character vector",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit rejects a best_config not among workflows", {

  ## One fitted workflow, cfg_a, which uq and ad are keyed by and the config
  ## table holds, so best_config is the only thing wrong.
  obj <- make_valid_fit()
  obj$models$workflows <- obj$models$workflows["cfg_a"]
  obj$models$n_models  <- 1L
  obj$models$best_config <- "cfg_b"
  expect_error(suppressMessages(validate_horizons_fit(obj)),
               "best_config (cfg_b) is not among the fitted workflows",
               fixed = TRUE, class = "horizons_error_validation")

})

test_that("validate_horizons_fit refuses a best_config that is not the first by the members' own CV, as a fit made before that rule holds", {

  ## The stored fixture's two rankings disagree (fixtures/README.md): a fit
  ## made before the rule kept the evaluation's first as its default
  fx  <- ens_fitted()
  old <- fx
  old$models$best_config <- fx$evaluation$best_config

  expect_true(old$models$best_config %in% names(old$models$workflows))
  expect_false(identical(old$models$best_config, show_best(fx, n = 1)$config_id))

  err <- tryCatch(validate_horizons_fit(old), horizons_error_validation = function(e) e)
  msg <- gsub("\\s+", " ", if (inherits(err, "condition")) conditionMessage(err) else "")

  expect_s3_class(err, "horizons_error_validation")

  expect_match(msg, paste0("best_config (", fx$evaluation$best_config, ") is not the member `predict()` uses by default, ",
                           show_best(fx, n = 1)$config_id, ": the first by the members' own cross-validated RMSE"),
               fixed = TRUE)
  expect_match(msg, FIT_REMEDY, fixed = TRUE)

  ## predict() refuses it rather than serve the evaluation's first
  expect_error(predict(old, ens_test_set(), interval = FALSE), class = "horizons_error_validation")

  ## With no member holding a value of the metric, the default is the
  ## first workflow, and no other
  none <- fx
  none$models <- set_cv_value(none$models, "rmse", NA_real_)
  none$models$best_config <- names(none$models$workflows)[1]

  expect_no_error(validate_horizons_fit(none))

  none$models$best_config <- names(none$models$workflows)[2]

  expect_error(validate_horizons_fit(none), class = "horizons_error_validation")

})

test_that("each class validator puts its findings in the condition, with the remedy", {

  ## Two findings each, so both branch glyphs show
  eval_obj <- make_valid_eval()
  eval_obj$evaluation$metric <- "banana"
  eval_obj$evaluation$n_train     <- 80.5

  fit_obj <- make_valid_fit()
  fit_obj$models$n_models         <- 5L
  fit_obj$models$predictor_schema <- character(0)

  ens_obj <- make_valid_ensemble()
  ens_obj$ensemble$improvement  <- "high"
  ens_obj$ensemble$runtime_secs <- -1

  expect_snapshot(validate_horizons_eval(eval_obj), error = TRUE)
  expect_snapshot(validate_horizons_fit(fit_obj), error = TRUE)
  expect_snapshot(validate_horizons_ensemble(ens_obj), error = TRUE)

})

test_that("a refusal shows five findings, counts the rest, and keeps every one verbatim in the field", {

  ## A column name with braces reaches the findings as text; it must print as
  ## written rather than be read as a cli expression
  findings <- c("Columns missing from role_map: {x}", paste("finding", 2:6))

  err <- expect_error(abort_validation(findings), class = "horizons_error_validation")
  expect_identical(err$findings, findings)
  expect_match(conditionMessage(err), "1 more finding not shown", fixed = TRUE)
  expect_false(grepl("finding 6", conditionMessage(err), fixed = TRUE))
  expect_snapshot(abort_validation(findings), error = TRUE)

  ## The same through the validator, from a real column
  obj <- make_valid_eval()
  obj$data <- valid_data_slot()
  obj$data$analysis[["{x}"]] <- 1
  err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
  expect_true(any(grepl("{x}", err$findings, fixed = TRUE)))

  ## Plain text in a color session, where cli styles the findings
  withr::local_options(cli.num_colors = 256)
  err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
  expect_false(any(grepl("\033[", err$findings, fixed = TRUE)))
  expect_true(any(grepl("Columns missing from role_map: \"{x}\"", err$findings, fixed = TRUE)))

})


## ----------------------------------------------------------------------------
## Stage predicates + has_uq()
## ----------------------------------------------------------------------------

test_that("stage predicates track the class hierarchy and are safe on non-horizons objects", {

  data <- structure(list(),
                    class = c("horizons_data", "list"))
  eval <- structure(list(),
                    class = c("horizons_eval", "horizons_data", "list"))
  fit  <- structure(list(),
                    class = c("horizons_fit", "horizons_eval",
                              "horizons_data", "list"))
  ens  <- structure(list(),
                    class = c("horizons_ensemble", "horizons_fit",
                              "horizons_eval", "horizons_data", "list"))

  ## is_evaluated: TRUE from horizons_eval down
  expect_false(is_evaluated(data))
  expect_true(is_evaluated(eval))
  expect_true(is_evaluated(fit))
  expect_true(is_evaluated(ens))

  ## is_fitted: TRUE from horizons_fit down
  expect_false(is_fitted(eval))
  expect_true(is_fitted(fit))
  expect_true(is_fitted(ens))

  ## is_ensembled: TRUE only for horizons_ensemble
  expect_false(is_ensembled(fit))
  expect_true(is_ensembled(ens))

  expect_false(is_evaluated(42))
  expect_false(is_fitted("x"))
  expect_false(is_ensembled(list()))

})

test_that("has_uq reflects the fitted UQ slot, independently of the AD slot", {

  with_uq <- structure(list(models = list(uq = list(cfg_a = 1))),
                       class = c("horizons_fit", "horizons_eval",
                                 "horizons_data", "list"))
  expect_true(has_uq(with_uq))

  ## NULL uq (compute_uq = FALSE)
  no_uq <- structure(list(models = list(uq = NULL)),
                     class = c("horizons_fit", "horizons_eval",
                               "horizons_data", "list"))
  expect_false(has_uq(no_uq))

  ## empty-list uq
  empty_uq <- structure(list(models = list(uq = list())),
                        class = c("horizons_fit", "horizons_eval",
                                  "horizons_data", "list"))
  expect_false(has_uq(empty_uq))

  ## AD present, UQ absent
  ad_only <- structure(list(models = list(ad = list(cfg_a = 1), uq = NULL)),
                       class = c("horizons_fit", "horizons_eval",
                                 "horizons_data", "list"))
  expect_true(has_ad(ad_only))
  expect_false(has_uq(ad_only))

})

test_that("has_uq is safe on atomic inputs and on objects without a models slot", {

  ## `$` errors on atomic vectors, so the is.list() guard is what keeps the
  ## "safe on any object" contract honest.
  expect_false(has_uq(42))
  expect_false(has_uq("x"))
  expect_false(has_uq(TRUE))
  expect_false(has_uq(NULL))

  expect_false(has_uq(list()))
  expect_false(has_uq(structure(list(), class = c("horizons_data", "list"))))

})

test_that("has_ad reflects the fitted AD slot and is safe on atomic and model-less inputs", {

  with_ad <- structure(list(models = list(ad = list(cfg_a = 1))),
                       class = c("horizons_fit", "horizons_eval",
                                 "horizons_data", "list"))
  expect_true(has_ad(with_ad))

  ## NULL ad (compute_ad = FALSE)
  no_ad <- structure(list(models = list(ad = NULL)),
                     class = c("horizons_fit", "horizons_eval",
                               "horizons_data", "list"))
  expect_false(has_ad(no_ad))

  ## empty-list ad
  empty_ad <- structure(list(models = list(ad = list())),
                        class = c("horizons_fit", "horizons_eval",
                                  "horizons_data", "list"))
  expect_false(has_ad(empty_ad))

  expect_false(has_ad(42))
  expect_false(has_ad(NULL))
  expect_false(has_ad(list()))
  expect_false(has_ad(structure(list(), class = c("horizons_data", "list"))))

})


## =========================================================================
## Run-provenance slots: tolerated when absent, validated when present
## (I7c, 2026-09-15)
## =========================================================================

test_that("validate_horizons_eval tolerates workers and layout being absent, alone or together (fit()'s cold start)", {

  ## `workers` is not a required contract key — its absence must not fail.
  obj <- make_valid_eval()
  obj$evaluation$workers <- NULL

  expect_identical(validate_horizons_eval(obj), obj)

  obj <- make_valid_eval()
  obj$evaluation$layout  <- NULL
  obj$evaluation$workers <- NULL

  expect_identical(validate_horizons_eval(obj), obj)

})

test_that("validate_horizons_eval takes a NULL layout, a run in this session, and a valid one, and refuses each malformed field by its finding", {

  obj <- make_valid_eval()
  expect_identical(validate_horizons_eval(obj), obj)

  obj$evaluation["layout"] <- list(NULL)
  expect_identical(validate_horizons_eval(obj), obj)

  good <- make_valid_eval()$evaluation$layout

  bad <- list(
    list(what = "not a list", layout = "configs",
         finding = "layout must be `NULL` or a list of workers_per_config, width, groups, unused, order, and reruns"),
    list(what = "a field missing", layout = good[-6],
         finding = "layout must be `NULL` or a list of"),
    list(what = "an extra field", layout = c(good, list(axis = "configs")),
         finding = "layout must be `NULL` or a list of"),
    list(what = "a width of 0", layout = utils::modifyList(good, list(width = 0L)),
         finding = "layout$width must be a single whole number of at least 1"),
    list(what = "a width above the one asked", layout = utils::modifyList(good, list(width = 2L)),
         finding = "layout$width must be at most layout$workers_per_config"),
    list(what = "groups of 1.5", layout = utils::modifyList(good, list(groups = 1.5)),
         finding = "layout$groups must be a single whole number of at least 1"),
    list(what = "a width asked of NA", layout = utils::modifyList(good, list(workers_per_config = NA_integer_)),
         finding = "layout$workers_per_config must be a single whole number of at least 1"),
    list(what = "unused below 0", layout = utils::modifyList(good, list(unused = -1L)),
         finding = "layout$unused must be a single whole number of at least 0"),
    list(what = "reruns not a count", layout = utils::modifyList(good, list(reruns = "one")),
         finding = "layout$reruns must be a single whole number of at least 0"),
    list(what = "an unknown order", layout = utils::modifyList(good, list(order = "random")),
         finding = "layout$order must be one of \"longest first\" and \"grid\"")
  )

  for (case in bad) {
    obj <- make_valid_eval()
    obj$evaluation$layout <- case$layout
    err <- expect_error(validate_horizons_eval(obj), class = "horizons_error_validation", label = case$what)
    expect_match(gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))), case$finding, fixed = TRUE, label = case$what)
  }

  ## A count is read as the number it is, as the seed is, never coerced to an
  ## integer it cannot be
  obj <- make_valid_eval()
  obj$evaluation$layout$workers_per_config <- 3e9
  expect_no_error(validate_horizons_eval(obj))

})

test_that("validate_horizons_eval validates workers under the new meaning when layout is present", {

  obj <- make_valid_eval()

  obj$evaluation$workers <- 0L
  expect_error(validate_horizons_eval(obj), "workers")

  obj$evaluation$workers <- 2.5
  expect_error(validate_horizons_eval(obj), "workers")

  ## No backend reports an unbounded count any more
  obj$evaluation$workers <- NA_integer_
  expect_error(validate_horizons_eval(obj), "workers")

})

test_that("validate_horizons_eval requires screened and checks its value (#45, #130)", {

  obj <- make_valid_eval()

  expect_true("screened" %in% contract_keys("evaluation"))

  gone <- obj
  gone$evaluation$screened <- NULL
  expect_error(suppressMessages(validate_horizons_eval(gone)),
               "missing from evaluation: screened",
               class = "horizons_error_validation")

  ## fit()'s cold start writes FALSE, with no scoring record and no response
  ## bound; evaluate() TRUE, with both
  expect_identical(validate_horizons_eval(obj), obj)

  cold <- obj
  cold$evaluation$screened  <- FALSE
  cold$evaluation["scoring"] <- list(NULL)
  cold$evaluation["response_bound"] <- list(NULL)
  expect_identical(validate_horizons_eval(cold), cold)

  obj$evaluation$screened <- NA
  expect_error(suppressMessages(validate_horizons_eval(obj)), "screened",
               class = "horizons_error_validation")

  obj$evaluation$screened <- c(TRUE, FALSE)
  expect_error(suppressMessages(validate_horizons_eval(obj)), "screened",
               class = "horizons_error_validation")

})

test_that("validate_horizons_eval requires evaluation$recipe and accepts a well-formed one (#62, #130)", {

  ## evaluate() and the cold start both write it, so it is not optional, and
  ## neither writes NULL.
  gone <- make_valid_eval()
  gone$evaluation$recipe <- NULL
  expect_error(suppressMessages(validate_horizons_eval(gone)),
               "missing from evaluation: recipe",
               class = "horizons_error_validation")

  null_value <- make_valid_eval()
  null_value$evaluation["recipe"] <- list(NULL)
  expect_error(suppressMessages(validate_horizons_eval(null_value)), "recipe",
               class = "horizons_error_validation")

  obj <- make_valid_eval()
  obj$evaluation$recipe <- list(sg_window = 9L, sg_window_cm = 18, pca_threshold = 0.995)
  expect_identical(validate_horizons_eval(obj), obj)

  ## The width is NA when the axis carries no wavenumbers
  obj$evaluation$recipe$sg_window_cm <- NA_real_
  expect_identical(validate_horizons_eval(obj), obj)

})

test_that("validate_horizons_eval requires response_trim, allows NULL, and checks a record (#77, #130)", {

  ## evaluate() and the cold start both write the key; it is NULL when no
  ## trim was requested.
  obj <- make_valid_eval()
  expect_true("response_trim" %in% contract_keys("evaluation"))

  gone <- obj
  gone$evaluation$response_trim <- NULL
  expect_error(suppressMessages(validate_horizons_eval(gone)),
               "missing from evaluation: response_trim",
               class = "horizons_error_validation")

  ## No trim requested
  obj$evaluation["response_trim"] <- list(NULL)
  expect_identical(validate_horizons_eval(obj), obj)

  record <- list(outcome = "SOC", method = "iqr", threshold = 1.5,
                 fences_from = "training", lower = 0.2, upper = 4.1,
                 n_training = 48L, trimmed_ids = c("S001", "S002"),
                 skipped = NA_character_)

  obj$evaluation$response_trim <- record
  expect_identical(validate_horizons_eval(obj), obj)

  ## No fences drawn: nothing trimmed, NA fences, a reason
  skipped <- utils::modifyList(record, list(lower = NA_real_, upper = NA_real_,
                                            trimmed_ids = character(0),
                                            skipped = "zero_iqr"))
  obj$evaluation$response_trim <- skipped
  expect_identical(validate_horizons_eval(obj), obj)

  ## fit() drops the recorded rows, reads the fences for its CV-above-test
  ## check and the rest for its tree, so a record missing any is refused
  ## rather than read as "nothing trimmed" or crashing the tree
  broken <- list(
    ids_not_character = utils::modifyList(record, list(trimmed_ids = 1:2)),
    no_skipped        = record[setdiff(names(record), "skipped")],
    no_n_training     = record[setdiff(names(record), "n_training")],
    fractional_rows   = utils::modifyList(record, list(n_training = 47.5)),
    no_fences         = record[setdiff(names(record), c("lower", "upper"))],
    na_fences_trimmed = utils::modifyList(record, list(lower = NA_real_)),
    skipped_but_trimmed = utils::modifyList(record, list(skipped = "too_few")),
    no_threshold      = record[setdiff(names(record), "threshold")],
    not_a_list        = "S001"
  )

  for (nm in names(broken)) {

    obj$evaluation$response_trim <- broken[[nm]]

    expect_error(suppressMessages(utils::capture.output(validate_horizons_eval(obj))),
                 "response_trim", class = "horizons_error_validation", info = nm)

  }

})

test_that("validate_horizons_eval rejects a malformed evaluation$recipe", {

  obj <- make_valid_eval()

  obj$evaluation$recipe <- list(sg_window = 9.5, pca_threshold = 0.995)
  expect_error(suppressMessages(validate_horizons_eval(obj)), "recipe")

  obj$evaluation$recipe <- list(sg_window = 9L)
  expect_error(suppressMessages(validate_horizons_eval(obj)), "recipe")

  obj$evaluation$recipe <- "sg9"
  expect_error(suppressMessages(validate_horizons_eval(obj)), "recipe")

})

test_that("the committed ensemble fixture carries the current contract and validates", {

  ## ensemble() runs the fit validator on entry (#129), so the fixture must
  ## carry every required key and none of the removed ones (#130, #131).
  fx <- readRDS(test_path("fixtures", "ensemble_fit.rds"))

  expect_true(all(c("screened", "recipe", "response_trim") %in% names(fx$evaluation)))
  expect_true(all(c("response_bound", "selection_present") %in% names(fx$models)))
  expect_false("row_index" %in% names(fx$models))
  expect_false("artifacts" %in% names(fx))
  expect_false("schema_version" %in% names(fx))
  expect_false("provenance" %in% names(fx))
  expect_true(all(c("time", "detail") %in% names(fx$log)))
  expect_true("sample_id" %in% names(fx$models$cv_predictions))

  expect_identical(validate_horizons_eval(fx), fx)
  expect_identical(validate_horizons_fit(fx), fx)

})


## ---------------------------------------------------------------------------
## Selection section in print() and summary()
## ---------------------------------------------------------------------------

test_that("print.horizons_data shows the selection section", {

  obj <- make_selected_object()

  expect_snapshot(print(obj))

})


test_that("print.horizons_data survives a partially-formed selection record", {

  ## Arrange — a record missing everything print() dereferences
  obj <- make_selected_object()
  obj$selection <- list(settings = list())

  ## Act
  output <- capture.output(expect_no_error(print(obj)))

  ## Assert
  expect_true(any(grepl("Selection", output)))
  expect_true(any(grepl("unknown", output)))

})


test_that("summary.horizons_data shows the selection record in full", {

  obj <- make_selected_object()

  ## Targets read from many files: the targets line shows the first and
  ## counts the rest
  paths <- c("scans/T01.0", "scans/T02.0", "scans/T03.0")
  obj$selection$targets$source <- paths

  ## The log's messages wrap, so the version spectra()'s note names is fixed
  ## here rather than scrubbed (scrub_summary())
  obj$log$message <- sub("with horizons [0-9.]+[0-9]\\.$", "with horizons 0.12.0.", obj$log$message)

  expect_snapshot(summary(obj), transform = scrub_summary)

})


test_that("summary.horizons_data reports rows removed since the draw", {

  ## Arrange — drop two rows, which routes through subset_rows()
  obj  <- make_selected_object()
  keep <- obj$data$analysis$sample_id[1:10]

  ## Act
  out    <- subset_rows(obj, keep)
  output <- capture.output(summary(out))

  ## Assert
  expect_true(any(grepl("rows removed since the draw: 2", output, fixed = TRUE)))

})


test_that("summary() reads the rows removed since the draw once, as a count, whatever the record holds", {

  obj <- make_selected_object()
  out <- subset_rows(obj, obj$data$analysis$sample_id[1:10])

  s <- summary(out)

  expect_equal(s$selection$rows_removed, 2)
  expect_false("removed_suffix" %in% names(s$selection))

  ## A count that is not a single number reads as none, and never stops
  ## summary()
  out$selection$rows_removed <- c(2L, 3L)

  s     <- tryCatch(summary(out), error = function(e) e)
  lines <- tryCatch(format(s), error = function(e) character(0))

  expect_s3_class(s, "horizons_summary")
  expect_equal(s$selection$rows_removed, 0)
  expect_true(any(startsWith(lines, "Selection")))
  expect_false(any(grepl("rows removed", lines, fixed = TRUE)))

})


test_that("print() and summary() give k per property when the draw had one for each", {

  obj <- make_selected_object()
  obj$selection$settings$k <- c(clay = 3L, oc = 5L)

  printed <- format(obj, width = Inf)
  summed  <- summary_lines(obj)

  expect_true(any(grepl("), k per property: clay 3, oc 5; ", printed, fixed = TRUE)))
  expect_true(any(grepl("; k per property: clay 3, oc 5", summed, fixed = TRUE)))
  expect_false(any(grepl("k = clay", c(printed, summed), fixed = TRUE)))

  ## One k for every property
  obj$selection$settings$k <- c(clay = 4L, oc = 4L)

  expect_true(any(grepl("), k = 4; ", format(obj, width = Inf), fixed = TRUE)))

})


test_that("summary() says which library was drawn from and the rows eligible under what restricted the draw", {

  obj <- make_selected_object()

  ## An object library with nothing restricting the draw
  expect_true(printed_field("", "library: an object in memory; eligible: 12 of 12 rows") %in% summary_lines(obj))

  ## A registered library with depth, a filter and the carbonate convention
  obj$selection$library <- list(form = "registered", name = "kssl", version = "v1.2", path = NULL,
                                citation = NULL, license = NULL, built_at = NULL, build = 3L,
                                options = list(filters = list(quote(oc < 7)), missing_carbonate = "zero"),
                                n_filled = 30L)
  obj$selection$eligible <- list(n_library = 12L, n_eligible = 5L,
                                 rules = tibble::tibble(source = c("depth", "filter"),
                                                        rule   = c("upper_depth_cm < 30", "oc < 7"),
                                                        n_pass = c(8L, 9L)))

  expect_true(printed_field("", paste0("library: kssl v1.2, build 3, missing carbonate set to 0 on 30 rows; ",
                                       "eligible: 5 of 12 rows (topsoil; oc < 7)")) %in% summary_lines(obj))

  ## Without the convention, the library's name, version and build alone
  obj$selection$library$options$missing_carbonate <- "na"
  obj$selection$library$n_filled <- 0L

  expect_true(printed_field("", "library: kssl v1.2, build 3; eligible: 5 of 12 rows (topsoil; oc < 7)") %in%
                summary_lines(obj))

  ## A library file is named by its path
  obj$selection$library <- list(form = "path", path = "/data/pool.qs2")

  expect_true(any(startsWith(summary_lines(obj), printed_field("", "library: file /data/pool.qs2; "))))

  ## print() is unchanged
  expect_false(any(grepl("eligible:", format(obj, width = Inf), fixed = TRUE)))

})


test_that("a record from before the eligible rows were kept validates, and summary() reads its parts as unknown", {

  obj <- make_selected_object()
  obj$selection$eligible <- NULL
  obj$selection$library$options  <- NULL
  obj$selection$library$n_filled <- NULL

  expect_no_error(validate_horizons_data(obj))
  expect_true(printed_field("", "library: an object in memory; eligible: unknown") %in% summary_lines(obj))

  ## Parts set by hand to what they never hold read as unknown, and never
  ## stop summary()
  obj$selection$library  <- "kssl"
  obj$selection$eligible <- list(n_library = "60", n_eligible = 5L, rules = "upper_depth_cm < 30")

  expect_no_error(lines <- summary_lines(obj))
  expect_true(printed_field("", "library: unknown; eligible: unknown") %in% lines)

  obj$selection$library  <- list(form = "registered", name = "kssl", options = "zero")
  obj$selection$eligible <- list(n_library = 60L, n_eligible = 5L, rules = "upper_depth_cm < 30")

  expect_no_error(lines <- summary_lines(obj))
  expect_true(printed_field("", "library: kssl unknown, build unknown; eligible: 5 of 60 rows") %in% lines)

})


test_that("summary.horizons_data has no selection block without a record", {

  obj    <- make_selected_object()
  obj$selection <- NULL
  output <- capture.output(summary(obj))

  expect_false(any(grepl("Selection", output)))
  expect_false(any(grepl("drawn from a pool", output)))

})


## ---------------------------------------------------------------------------
## The member predict() uses, in print() and summary() (#136)
## ---------------------------------------------------------------------------

## The members block of print() or summary(): from its heading up to the
## blank line that ends it, or the end of the output.
members_block <- function(out) {

  start <- which(startsWith(out, "Members, ranked by"))[1]
  end   <- c(which(out == "" & seq_along(out) > start), length(out) + 1L)[1]
  out[start:(end - 1)]

}

## Each row of a printed members table: its rank, its id and its columns.
## A row with no rank (a failed member) has an empty rank.
member_table_rows <- function(block) {

  rows <- grep("^ *([0-9]+ )?[a-z][a-z0-9_]* {2,}", block[-(1:2)], value = TRUE)

  lapply(strsplit(sub("^ +", "", rows), " {2,}"), function(cols) {
    first <- strsplit(cols[1], " ", fixed = TRUE)[[1]]
    if (length(first) == 1) first <- c("", first)
    c(rank = first[1], id = first[2], cols[-1])
  })

}

## The fitted fixture, with a member other than models$best_config given the
## lowest test RMSE, so a best-of-N on the test rows would name it instead.
make_fit_with_lower_test_rival <- function() {

  ## No intervals, which the tests that read them add (with_two_uq_bundles())
  fx    <- make_valid_fit()
  fx$models$uq <- NULL
  rival <- setdiff(fx$models$results$config_id, fx$models$best_config)[1]
  test  <- fx$models$metrics$set == "test" & fx$models$metrics$.metric == "rmse"

  fx$models$metrics$.estimate[test & fx$models$metrics$config_id == rival] <-
    min(fx$models$metrics$.estimate[test]) - 0.5

  list(fit = fx, rival = rival)

}

## The selected member's value of a metric in a set of `models$metrics`, or
## its standard error
best_value <- function(fx, metric, set = "test", column = ".estimate") {

  unname(metric_values(fx$models, set, metric, column)[fx$models$best_config])

}


test_that("print() numbers the members by their own CV and names models$best_config as predict()'s, not the lowest test RMSE", {

  ## Arrange
  case <- make_fit_with_lower_test_rival()
  fx   <- case$fit

  ## Act
  block <- members_block(format(fx))
  rows  <- member_table_rows(block)

  ## Assert: ranked by CV RPD, the fit's metric, so the rival's lower test
  ## RMSE does not move it; the test RMSE is the fourth column, as RPD, the
  ## rank metric, is the second and third
  expect_identical(block[1], "Members, ranked by CV RPD")
  expect_match(block[2], "^ +CV RPD +Test RPD +Test R2 +Test RMSE$")
  expect_identical(vapply(rows, `[[`, "", "id"), c(fx$models$best_config, case$rival))
  expect_identical(rows[[1]][["rank"]], "1")
  expect_identical(rows[[1]][[6]], fmt_num(best_value(fx, "rmse"), 3))
  expect_identical(rows[[1]][[4]], fmt_num(best_value(fx, "rpd"), 2))
  expect_true("predict() uses member 1." %in% block)
  expect_false(any(grepl("Best test", block, fixed = TRUE)))

})


## UQ bundles for the fixture's selected member and its rival, the rival's
## listed first, so the coverage shown is the selected member's and not
## simply the first bundle's
with_two_uq_bundles <- function(case) {

  fx <- case$fit

  fx$models$uq <- stats::setNames(
    list(list(level_default = 0.9, test_coverage = 0.5, test_mean_width = 1.2, n_test = 40L),
         list(level_default = 0.9, test_coverage = 0.915, test_mean_width = 3.04, n_test = 40L)),
    c(case$rival, fx$models$best_config)
  )

  fx

}

test_that("summary() gives models$best_config's test and CV metrics and every member's interval coverage", {

  ## Arrange
  case <- make_fit_with_lower_test_rival()
  fx   <- with_two_uq_bundles(case)

  ## Act
  out <- summary_lines(fx)

  ## Assert: member 1 is models$best_config, with its test and CV readings
  ## in the sets' tables
  table_row <- function(corner) {
    at <- which(startsWith(out, corner))[1]
    strsplit(out[at + 1], " {2,}")[[1]]
  }

  expect_identical(table_row("Test")[1], paste("1", fx$models$best_config))
  expect_identical(table_row("Test")[c(2, 4, 6)],
                   c(fmt_num(best_value(fx, "rmse"), 3), fmt_num(best_value(fx, "rsq_trad"), 3),
                     fmt_num(best_value(fx, "rpd"), 2)))
  expect_identical(table_row("CV")[c(2, 6)],
                   c(fmt_num(best_value(fx, "rmse", "cv"), 3), fmt_num(best_value(fx, "rpd", "cv"), 2)))
  expect_true(any(startsWith(out, paste0("1 ", fx$models$best_config, " ")) &
                    grepl(paste0(fmt_num(best_value(fx, "rpd", "cv"), 2), " +/- ",
                                 fmt_num(best_value(fx, "rpd", "cv", "std_err"), 2)), out, fixed = TRUE)))

  ## Measured coverage beside nominal, every member's, through the one
  ## formatter every place that reports intervals uses (its wording is
  ## tested with it)
  at <- which(startsWith(out, "Intervals "))

  expect_identical(out[at + 0:1],
                   c(paste0(printed_field("Intervals", "member 1: "), format_test_coverage(fx$models$uq[[fx$models$best_config]])),
                     paste0(printed_field("", "member 2: "), format_test_coverage(fx$models$uq[[case$rival]]))))

})

test_that("print() reports the measured interval coverage of the member predict() uses", {

  case <- make_fit_with_lower_test_rival()
  fx   <- with_two_uq_bundles(case)

  lines <- format(fx, width = Inf)

  expect_true(paste0(printed_field("Intervals", "member 1: "), format_test_coverage(fx$models$uq[[fx$models$best_config]])) %in% lines)
  expect_false(any(grepl(format_test_coverage(fx$models$uq[[case$rival]]), lines, fixed = TRUE)))

  ## A bundle made before coverage was measured says so, with nominal
  fx$models$uq[[fx$models$best_config]][c("test_coverage", "test_mean_width", "n_test")] <- NULL

  expect_true(printed_field("Intervals", "member 1: 90% intervals, not measured on the test values") %in% format(fx, width = Inf))

})


test_that("print() and summary() report the first member with a bundle when the one predict() uses has none, and name those without", {

  ## The selected member's UQ failed and the rival's ran: the coverage shown
  ## is the rival's, named, rather than an unmeasured line for a bundle that
  ## does not exist
  case <- make_fit_with_lower_test_rival()
  fx   <- with_two_uq_bundles(case)
  fx$models$uq[[fx$models$best_config]] <- NULL

  expected <- c(paste0(printed_field("Intervals", "member 2: "), format_test_coverage(fx$models$uq[[case$rival]])),
                printed_field("", "member 1 has no intervals"))

  for (out in list(format(fx, width = Inf), summary_lines(fx))) {

    at <- which(startsWith(out, "Intervals "))
    expect_identical(out[at + 0:1], expected)

  }

  ## No member with intervals: no line in print(), and summary() says so
  fx$models$uq <- NULL

  expect_false(any(startsWith(format(fx), "Intervals")))
  expect_true(printed_field("Intervals", "no member has intervals") %in% format(summary(fx)))

})


test_that("print() and summary() head a cold-started fit as one fit() ran without a prior evaluate()", {

  ## fit()'s cold start ranks nothing in evaluate(), so its header says so
  ## and there is no search to show
  fx <- make_fit_with_lower_test_rival()$fit
  fx$evaluation$screened <- FALSE

  expect_match(format(fx)[1], "horizons_fit: 2 members; fit() ran without a prior evaluate()", fixed = TRUE)
  expect_match(format(summary(fx))[1], "horizons_fit summary: 2 members; fit() ran without a prior evaluate()",
               fixed = TRUE)
  expect_false(any(startsWith(format(summary(fx)), "Search")))

})


test_that("print() and summary() name no member predict() uses when best_config has no fitted member, or no single one", {

  ## Nothing to report is reported as nothing, never as the lowest test RMSE,
  ## and a partly formed fit prints rather than erroring
  case <- make_fit_with_lower_test_rival()
  ids  <- case$fit$models$results$config_id

  edits <- list(
    no_row     = function(fx) { fx$models$best_config <- "cfg_not_fitted"; fx },
    unset      = function(fx) { fx$models["best_config"] <- list(NULL); fx },
    two_ids    = function(fx) { fx$models$best_config <- ids[1:2]; fx },
    no_results = function(fx) { fx$models["results"] <- list(NULL); fx }
  )

  for (edit in names(edits)) {

    fx <- edits[[edit]](case$fit)

    expect_no_error(printed <- format(fx))
    expect_no_error(summed <- format(summary(fx)))

    for (out in list(printed, summed)) {

      expect_match(out[1], "horizons_fit", fixed = TRUE, info = edit)
      expect_false(any(grepl("predict() uses", out, fixed = TRUE)), info = edit)
      expect_false(any(grepl("Best test", out, fixed = TRUE)), info = edit)

    }

  }

})


## ---------------------------------------------------------------------------
## The header, the search and the members' flags
## ---------------------------------------------------------------------------

test_that("print() heads a fitted object with its class and its members, and summary() gives the search's ranking", {

  ## A fit is also an eval, so the header names the most derived class
  fx      <- readRDS(test_path("fixtures", "ensemble_fit.rds"))
  ev      <- fx$evaluation
  best_of <- function(m, set = "test") metric_of(ev, m, set, ev$best_config)
  expect_identical(class(fx)[1], "horizons_fit")

  out <- format(fx)

  expect_match(out[1], "^-- horizons_fit: 3 members, the top 3 of 9 configurations, refit -+$")

  ## The search shows at summary length only, its first row evaluate()'s
  ## best with its CV value of the rank metric and its test value
  expect_false(any(startsWith(out, "Search")))

  summed <- format(summary(fx))
  top    <- summed[which(startsWith(summed, "Configurations, ranked by CV RMSE")) + 2]
  se     <- metric_values(ev, "cv", "rmse", "std_err")[[ev$best_config]]

  expect_identical(strsplit(top, " {2,}")[[1]][1:3],
                   c(paste("1", ev$best_config),
                     paste(fmt_num(best_of("rmse", "cv"), 3), "+/-", fmt_num(se, 3)),
                     fmt_num(best_of("rmse"), 3)))

})

test_that("summary()'s search follows the rank metric, and the members' flags fire only where they apply", {

  fx      <- readRDS(test_path("fixtures", "ensemble_fit.rds"))
  ranked  <- ranked_ids(fx$models, fx$models$metric)
  expect_identical(fx$models$results$status, rep("success", 3))
  expect_identical(fx$evaluation$metric, "rmse")

  ## Ranked on a metric outside RMSE and RPD, the rank metric's CV and test
  ## columns are shown, then the test RPD
  fx$evaluation$metric <- "mae"
  summed <- format(summary(fx))

  expect_true(printed_field("Search", "9 succeeded, 0 failed; ranked by CV MAE") %in% summed)
  expect_match(summed[which(startsWith(summed, "Configurations, ranked by CV MAE")) + 1], "^ +CV MAE +Test MAE +Test RPD$")
  fx$evaluation$metric <- "rmse"

  ## Every member succeeded and none is flagged: no flag lines
  printed <- format(fx, width = Inf)

  expect_false(any(grepl("CV above test|failed;", printed)))

  ## A member flagged CV above test is named, with the RPDs the check
  ## compares; one whose check could not run (NA) is not
  fx$models$results$cv_above_test <- c(TRUE, NA, FALSE)
  flagged <- fx$models$results$config_id[1]
  rank    <- match(flagged, ranked)
  rpd_of  <- function(set) fmt_num(metric_values(fx$models, set, "rpd")[[flagged]], 2)

  expect_true(paste0("CV above test: member ", rank, " (test RPD ", rpd_of("test"), ", CV RPD ", rpd_of("cv"), ")")
              %in% format(fx, width = Inf))
  expect_length(grep("CV above test", format(fx, width = Inf)), 1)
  fx$models$results$cv_above_test <- FALSE

  ## A failed member: a row reading failed after the ranked ones, and counted
  fx$models$results$status[fx$models$results$config_id == ranked[3]] <- "failed"
  block <- members_block(format(fx, width = Inf))
  rows  <- member_table_rows(block)

  expect_identical(vapply(rows, `[[`, "", "id"), ranked)
  expect_identical(rows[[3]][-2], c(rank = "", "failed"))
  expect_true("1 member failed; collect_notes(x, type = \"error\")" %in% block)

  ## No configuration succeeded in evaluate(): the configurations whose
  ## search was skipped are ranked, as fit() ranks them
  fx$evaluation$results$status <- "search_skipped"
  summed <- format(summary(fx))

  expect_true(printed_field("Search", "0 succeeded, 9 search skipped, 0 failed; ranked by CV RMSE") %in% summed)
  expect_true("Configurations, ranked by CV RMSE" %in% summed)

})


## ----------------------------------------------------------------------------
## The checks every verb's door makes (#234)
## ----------------------------------------------------------------------------
## Each was a check downstream, at the point a value was used; the validator
## now refuses it at every verb's door, so predict() included. Each test
## matches the finding's own text, since one condition carries every finding.

## A configured horizons_data that passes the base validator
configured_object <- function() {

  obj <- make_valid_eval()
  obj$data <- valid_data_slot()
  class(obj) <- c("horizons_data", "list")
  obj$evaluation <- NULL
  obj

}

finding_of <- function(expr) {

  err <- tryCatch(expr, horizons_error_validation = function(e) e)
  if (!inherits(err, "horizons_error_validation")) return(character(0))
  err$findings

}

describe("config_findings() at every verb's door", {

  it("passes a configuration configure() could have written", {

    obj <- configured_object()
    expect_identical(validate_horizons_data(obj), obj)

  })

  it("refuses a model, transformation, preprocessing or feature selection it does not know (#199, #234)", {

    for (column in c("model", "transformation", "preprocessing", "feature_selection")) {

      obj <- configured_object()
      obj$config$configs[[column]][1] <- "bogus"

      expect_true(any(grepl(paste0("unknown ", column, " value \"bogus\""),
                            finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                  label = column)

    }

    obj <- configured_object()
    obj$config$configs$preprocessing <- NULL
    expect_true(any(grepl("has no preprocessing column", finding_of(validate_horizons_data(obj)),
                          fixed = TRUE)))

  })

  it("refuses a duplicate configuration id, which every later verb looks up", {

    obj <- configured_object()
    expect_gte(nrow(obj$config$configs), 2)
    obj$config$configs$config_id[2] <- obj$config$configs$config_id[1]

    expect_true(any(grepl(paste0("a duplicate config_id \"", obj$config$configs$config_id[1], "\""),
                          finding_of(validate_horizons_data(obj)), fixed = TRUE)))

  })

  it("refuses an unusable outcome range and a fold count that is not a whole number of at least 2", {

    obj <- configured_object()
    obj$config$outcome_range <- c(5, 1)
    expect_true(any(grepl("config$outcome_range is not a usable range",
                          finding_of(validate_horizons_data(obj)), fixed = TRUE)))

    for (bad in list(1, 2.5, NA_real_, "5", NULL, Inf)) {

      obj <- configured_object()
      obj$config$tuning["cv_folds"] <- list(bad)
      expect_true(any(grepl("cv_folds must be a whole number of at least 2",
                            finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                  label = deparse(bad))

    }

  })

  it("refuses a configured object with no outcome role", {

    obj <- configured_object()
    obj$data$role_map$role[obj$data$role_map$role == "outcome"] <- "response"

    expect_true(any(grepl("configured but has no outcome role",
                          finding_of(validate_horizons_data(obj)), fixed = TRUE)))

  })

  it("refuses a missing outcome range, recipe settings configure() would refuse, and a tuning budget or weight budget below configure()'s minimum, with the remedy (#212)", {

    refusal <- function(obj) {
      tryCatch(validate_horizons_data(obj), horizons_error_validation = function(e) e)
    }

    obj <- configured_object()
    obj$config["outcome_range"] <- list(NULL)
    err <- refusal(obj)
    expect_s3_class(err, "horizons_error_validation")
    expect_true(any(grepl("config$outcome_range is not a usable range (two numbers, lower below upper): it is `NULL`",
                          err$findings, fixed = TRUE)))
    expect_match(conditionMessage(err), "rebuild it with the verbs that wrote it", fixed = TRUE)

    minimums <- c(grid_size = 1, bayesian_iter = 0, final_bayesian_iter = 0)

    for (field in names(minimums)) {

      for (bad in list(minimums[[field]] - 1, 1.5, NA_real_, "5", NULL, Inf)) {

        obj <- configured_object()
        obj$config$tuning[field] <- list(bad)
        expect_true(any(grepl(paste0("config$tuning$", field, " must be a whole number of at least ",
                                     minimums[[field]]),
                              finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                    label = paste(field, deparse(bad)))

      }

    }

    ## The weight budget: a whole number of at least 1, or Inf for none
    for (bad in list(0, 1.5, -Inf, NA_real_, "5", NULL, c(10, 20))) {

      obj <- configured_object()
      obj$config$tuning["max_weights"] <- list(bad)
      expect_true(any(grepl("config$tuning$max_weights must be a whole number of at least 1, or `Inf`",
                            finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                  label = paste("max_weights", deparse(bad)))

    }

    obj <- configured_object()
    obj$config$tuning$max_weights <- Inf
    expect_identical(validate_horizons_data(obj), obj)

    recipes <- list(NULL, c(9, 0.995),
                    list(pca_threshold = 0.995),
                    list(sg_window = 8L, pca_threshold = 0.995),
                    list(sg_window = 3L, pca_threshold = 0.995),
                    list(sg_window = 9L),
                    list(sg_window = 9L, pca_threshold = 0),
                    list(sg_window = 9L, pca_threshold = 1.5),
                    list(sg_window = 9L, pca_threshold = NA_real_))

    for (recipe in recipes) {

      obj <- configured_object()
      obj$config["recipe"] <- list(recipe)
      expect_true(any(grepl("config$recipe must be a list with an odd whole sg_window of at least 5 and a pca_threshold in (0, 1]",
                            finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                  label = deparse(recipe))

    }

  })

  it("refuses a grid of one point while either Bayesian search runs, as configure() does (#209)", {

    finding <- "config$tuning$grid_size must be at least 2 while bayesian_iter or final_bayesian_iter is above 0, not `1L`"

    for (searches in list(c(2L, 0L), c(0L, 3L), c(2L, 3L))) {

      obj <- configured_object()
      obj$config$tuning$grid_size           <- 1L
      obj$config$tuning$bayesian_iter       <- searches[1]
      obj$config$tuning$final_bayesian_iter <- searches[2]
      expect_identical(finding_of(validate_horizons_data(obj)), finding,
                       label = paste(searches, collapse = ", "))

    }

    ## With both searches off, a grid of one is configure()'s own boundary
    obj <- configured_object()
    obj$config$tuning[c("grid_size", "bayesian_iter", "final_bayesian_iter")] <- list(1L, 0L, 0L)
    expect_identical(validate_horizons_data(obj), obj)

  })

  it("refuses a ranges record that is not a set of ranges, and leaves each range's type to the verbs that search it", {

    cases <- list(
      list(record = NULL,                                         finding = "must be a named list of ranges, not NULL"),
      list(record = c(1, 25),                                     finding = "must be a named list of ranges"),
      list(record = list(c(1, 25)),                               finding = "must be named by the parameter it sets"),
      list(record = list(committees = c(25, 1)),                  finding = "committees must be two finite numbers, the lower below the upper, not `c(25, 1)`"),
      list(record = list(committees = c(1, 25), committees = c(2, 9)), finding = "names committees more than once"),
      list(record = list(mtry = c(0, 200)),                      finding = "mtry must start at 1 or more, not 0")
    )

    for (case in cases) {

      obj <- configured_object()
      obj$config$tuning["ranges"] <- list(case$record)
      expect_true(any(grepl(case$finding, finding_of(validate_horizons_data(obj)), fixed = TRUE)),
                  label = deparse1(case$record))

    }

    ## The record at its defaults, and one the models do not all tune, pass
    obj <- configured_object()
    obj$config$tuning$ranges <- merge_ranges(list(mtry = c(1, 200)))
    expect_identical(validate_horizons_data(obj), obj)

    ## So does a fractional bound on a whole-number parameter: typing it
    ## builds the model's engine, which evaluate() and fit() do at their
    ## doors once they have checked it is installed (check_range_types())
    obj$config$tuning$ranges <- merge_ranges(list(num_comp = c(1.5, 30)))
    expect_identical(validate_horizons_data(obj), obj)

  })

  it("refuses an evaluated object without its configuration grid, which would leave the configuration unchecked (#212)", {

    ## The stored fit, as a verb wrote it. Without the grid the base
    ## validator skips the configuration's findings, so a fit without its
    ## outcome range too reached the response bound's check, which reads it
    fx      <- readRDS(test_path("fixtures", "ensemble_fit.rds"))
    finding <- "config$configs must be the configuration grid `configure()` wrote (a data frame)"

    for (keys in list("configs", c("configs", "outcome_range"))) {

      obj <- fx
      obj$config[keys] <- list(NULL)
      err <- tryCatch(validate_horizons_fit(obj), error = function(e) e)

      expect_s3_class(err, "horizons_error_validation")
      expect_identical(err$findings, finding, label = paste(keys, collapse = ", "))

    }

    ## The evaluation it carries, refused the same way
    ev <- reset_slots(fx, c("models", "ensemble"))
    class(ev) <- c("horizons_eval", "horizons_data", "list")
    ev$config["configs"] <- list(NULL)
    expect_identical(finding_of(validate_horizons_eval(ev)), finding)

  })

  it("leaves the configuration to configure(), which is the remedy for a bad one", {

    obj <- configured_object()
    obj$config$configs$model[1] <- "bogus"

    expect_identical(validate_horizons_data(obj, config = FALSE), obj)

  })

})

describe("the validators on an object edited by hand into the wrong shape", {

  ## Each is refused as a finding naming the field, never an error from
  ## inside the validator

  it("report a configuration grid that is not a data frame", {

    obj <- configured_object()
    obj$config$configs <- c("rf", "plsr")

    expect_identical(finding_of(validate_horizons_data(obj)),
                     "config$configs must be the configuration grid `configure()` wrote (a data frame)")

  })

  it("report tuning settings that are not a list", {

    obj <- configured_object()
    obj$config$tuning <- c(cv_folds = 5, grid_size = 10)

    expect_identical(finding_of(validate_horizons_data(obj)),
                     "config$tuning must be the list of tuning settings `configure()` wrote, not a double vector")

  })

  it("report a role map row with no role, naming its column", {

    obj <- configured_object()
    obj$data$role_map$role[obj$data$role_map$variable == "3998"] <- NA

    expect_identical(finding_of(validate_horizons_data(obj)),
                     "Column with an `NA` role in role_map: \"3998\"")

  })

  it("report an AD bundle that is not a list as one naming no covariance form", {

    obj <- make_valid_fit()
    obj$models$ad$cfg_a <- 1

    err <- expect_error(suppressMessages(validate_horizons_fit(obj)), class = "horizons_error_validation")
    expect_identical(err$findings,
                     "ad bundle \"cfg_a\" does not name its covariance's form, \"full\" or \"low_rank\"")

  })

  it("name the first five of a long list of columns and count the rest", {

    obj   <- configured_object()
    extra <- paste0("extra_", 1:30)
    obj$data$analysis[extra] <- 0

    expect_identical(finding_of(validate_horizons_data(obj)),
                     paste0("Columns missing from role_map: \"extra_1\", \"extra_2\", \"extra_3\", ",
                            "\"extra_4\", \"extra_5\" and 25 more"))

  })

})

describe("a configured object whose data was removed (#257)", {

  ## No verb returns one: it takes a modeled object with its data removed
  ## by hand. It is checked as a configured object, not passed as an empty one.
  strip_data <- function(obj) {
    obj$data$analysis <- NULL
    obj$data$role_map <- NULL
    obj
  }

  it("refuses an evaluation, a fit and an ensemble whose grid has no model column, naming it", {

    cases <- list(eval     = list(make_valid_eval(),     validate_horizons_eval),
                  fit      = list(make_valid_fit(),      validate_horizons_fit),
                  ensemble = list(make_valid_ensemble(), validate_horizons_ensemble))

    for (kind in names(cases)) {

      obj <- strip_data(cases[[kind]][[1]])
      obj$config$configs$model <- NULL

      findings <- finding_of(cases[[kind]][[2]](obj))

      expect_true("config$configs has no model column" %in% findings, label = kind)

    }

  })

  it("refuses one whose configuration is otherwise sound, for the outcome role it lacks", {

    findings <- finding_of(validate_horizons_fit(strip_data(make_valid_fit())))

    expect_identical(findings, "The object is configured but has no outcome role")

  })

  it("refuses a configured horizons_data with no data, at the base validator", {

    findings <- finding_of(validate_horizons_data(strip_data(configured_object())))

    expect_identical(findings, "The object is configured but has no outcome role")

  })

  it("still passes an object nothing has been done to, and checks its selection record", {

    blank <- new_horizons_data()
    expect_identical(validate_horizons_data(blank), blank)

    blank$selection <- "batch"
    expect_true(any(grepl("selection must be a list, not <character>",
                          finding_of(validate_horizons_data(blank)), fixed = TRUE)))

  })

  it("leaves a configured object with no data to configure(), as it leaves any configuration", {

    obj <- strip_data(configured_object())

    expect_identical(validate_horizons_data(obj, config = FALSE), obj)

  })

})

describe("the class validators' new checks (#234)", {

  it("require the cross-validated readings fit() ranks by, and allow an NA best_config", {

    obj <- make_valid_eval()
    m   <- obj$evaluation$metrics
    obj$evaluation$metrics <- m[!(m$config_id == "cfg_b" & m$set == "cv" & m$.metric == "rpd"), ]
    expect_true(any(grepl("metrics must hold 18 pooled rows for each scored configuration",
                          finding_of(validate_horizons_eval(obj)), fixed = TRUE)))

    ## No configuration has the ranking metric: the evaluation is returned,
    ## and it prints and summarizes without a best configuration
    obj <- make_valid_eval()
    obj$evaluation$best_config <- NA_character_
    expect_identical(validate_horizons_eval(obj), obj)
    expect_no_error(utils::capture.output(print(obj), summary(obj)))

  })

  it("refuse a fit whose rank metric, split ids, UQ level or AD bundle predict() cannot use", {

    obj <- make_valid_fit()
    obj$models$metric <- "rpiq"
    expect_true(any(grepl("metric must be one of", finding_of(validate_horizons_fit(obj)),
                          fixed = TRUE)))

    for (bad in list(0, 1, NA_real_, NULL, "0.9")) {
      obj <- make_valid_fit()
      obj$models$uq$cfg_a["level_default"] <- list(bad)
      expect_true(any(grepl("has no level_default in (0, 1)", finding_of(validate_horizons_fit(obj)),
                            fixed = TRUE)), label = deparse(bad))
    }

    ## The conformal margin needs 9 finite scores at 0.9: NA and Inf are not
    ## scores, and a bundle without them has none
    for (bad in list(c(seq_len(8), NA, Inf), NULL, "1")) {
      obj <- make_valid_fit()
      obj$models$uq$cfg_a["scores"] <- list(bad)
      expect_true(any(grepl("has fewer finite scores than its level_default needs",
                            finding_of(validate_horizons_fit(obj)), fixed = TRUE)),
                  label = deparse(bad))
    }

    obj <- make_valid_fit()
    obj$models$uq$cfg_a$scores <- c(seq_len(9), NA)
    expect_no_error(validate_horizons_fit(obj))

    ## Members' out-of-fold predictions that do not line up, which ensemble()
    ## would read as one matrix
    oof <- function(rows, ids) tibble::tibble(.row = rows, config_id = ids, .pred = 1, truth = 1)

    obj <- make_valid_fit()
    obj$models$cv_predictions <- oof(c(1:3, 1:3), rep(c("cfg_a", "cfg_b"), each = 3))
    expect_no_error(validate_horizons_fit(obj))

    obj$models$cv_predictions <- oof(c(1:3, 1:2), rep(c("cfg_a", "cfg_b"), c(3, 2)))
    expect_true(any(grepl("for member \"cfg_b\" does not cover every .row the other members do",
                          finding_of(validate_horizons_fit(obj)), fixed = TRUE)))

    obj$models$cv_predictions <- oof(c(1:3, 1, 2, 3, 3), rep(c("cfg_a", "cfg_b"), c(3, 4)))
    expect_true(any(grepl("for member \"cfg_b\" has a .row more than once",
                          finding_of(validate_horizons_fit(obj)), fixed = TRUE)))

    shapes <- list(
      short_centroid = function(b) { b$centroid <- numeric(0); b },
      cov_mismatch   = function(b) { b$cov_matrix <- diag(2); b },
      three_thresh   = function(b) { b$ad_thresholds <- c(1, 2, 3); b },
      na_centroid    = function(b) { b$centroid[1] <- NA; b },
      unsorted       = function(b) { b$ad_thresholds <- c(1, 3, 2, 4); b }
    )

    for (name in names(shapes)) {
      obj <- make_valid_fit()
      obj$models$ad$cfg_a <- shapes[[name]](obj$models$ad$cfg_a)
      expect_true(any(grepl("four non-decreasing ad_thresholds", finding_of(validate_horizons_fit(obj)),
                            fixed = TRUE)), label = name)
    }

    ## Ties are allowed: quartiles of calibration distances can coincide
    obj <- make_valid_fit()
    obj$models$ad$cfg_a$ad_thresholds <- c(1, 2, 2, 4)
    expect_identical(validate_horizons_fit(obj), obj)

    ## The low-rank form: a scale of the centroid's length, a basis with that
    ## many rows and fewer columns, one value per basis column, lambda in (0, 1]
    low_rank <- list(form = "low_rank", centroid = c(f1 = 0, f2 = 0, f3 = 0),
                     scale = c(1, 1, 1), lambda = 0.5, basis = matrix(c(1, 0, 0), 3),
                     values = 2, ad_thresholds = c(1, 2, 3, 4))
    obj <- make_valid_fit()
    obj$models$ad$cfg_a <- low_rank
    expect_identical(validate_horizons_fit(obj), obj)

    low_shapes <- list(
      basis_rows = function(b) { b$basis <- matrix(1, 2, 1); b },
      basis_cols = function(b) { b$basis <- diag(3); b$values <- 1:3; b },
      values     = function(b) { b$values <- c(2, 1); b },
      scale      = function(b) { b$scale <- 1; b },
      lambda     = function(b) { b$lambda <- 0; b }
    )

    for (name in names(low_shapes)) {
      obj <- make_valid_fit()
      obj$models$ad$cfg_a <- low_shapes[[name]](low_rank)
      expect_true(any(grepl("(the low-rank form) does not carry", finding_of(validate_horizons_fit(obj)),
                            fixed = TRUE)), label = name)
    }

    ## A bundle that names no form is refused for that
    obj <- make_valid_fit()
    obj$models$ad$cfg_a$form <- NULL
    expect_true(any(grepl("does not name its covariance's form", finding_of(validate_horizons_fit(obj)),
                          fixed = TRUE)))

    ## and so is one that names a form there is none of
    obj <- make_valid_fit()
    obj$models$ad$cfg_a$form <- "diag"
    expect_true(any(grepl("does not name its covariance's form", finding_of(validate_horizons_fit(obj)),
                          fixed = TRUE)))

  })

  it("refuse a split whose rows do not carry unique sample_ids", {

    obj <- make_valid_fit()
    obj$evaluation$split$data <- tibble::tibble(sample_id = c("A", "A"), SOC = c(1, 1))

    expect_true(any(grepl("do not carry unique sample_ids", finding_of(validate_horizons_fit(obj)),
                          fixed = TRUE)))

  })

  it("refuse a split naming samples the analysis table does not hold", {

    obj      <- make_valid_fit()
    obj$data <- valid_data_slot()
    obj$evaluation$split$data <- tibble::tibble(sample_id = c("A", "Z"), SOC = c(1, 2))

    expect_true(any(grepl("evaluation$split names 1 sample the analysis table does not hold",
                          finding_of(validate_horizons_fit(obj)), fixed = TRUE)))

    ## Every id held passes
    obj$evaluation$split$data$sample_id <- c("A", "B")
    expect_identical(validate_horizons_fit(obj), obj)

  })

  it("refuse an evaluation split stored with its modeling rows, as an earlier version stored it", {

    obj      <- make_valid_eval()
    obj$data <- valid_data_slot()
    obj$evaluation$split$data <- obj$data$analysis

    expect_true(any(grepl("it was stored by an earlier version", finding_of(validate_horizons_eval(obj)),
                          fixed = TRUE)))

    ## The id and the outcome alone, in the other order, are refused for that
    obj$evaluation$split$data <- obj$data$analysis[c("SOC", "sample_id")]
    expect_true(any(grepl("in that order", finding_of(validate_horizons_eval(obj)), fixed = TRUE)))

  })

  it("refuse an earlier version's fit at fit()'s and ensemble()'s doors", {

    old <- ens_fitted()
    old$evaluation$split <- rebuild_split(old)$split

    expect_error(fit(old), "stored by an earlier version", class = "horizons_error_validation")
    expect_error(ensemble(old), "stored by an earlier version", class = "horizons_error_validation")

  })

  it("require the prune gate's reading on every evaluation, and the scoring record on a screened one, with the remedy (#212)", {

    obj <- make_valid_eval()
    obj$evaluation$search$below_prune_threshold <- NULL
    err <- tryCatch(validate_horizons_eval(obj), horizons_error_validation = function(e) e)

    expect_true(any(grepl("search must have exactly the columns", err$findings, fixed = TRUE)))
    expect_match(conditionMessage(err), "Re-run evaluate() on the object", fixed = TRUE)

    obj <- make_valid_eval()
    obj$evaluation$search$below_prune_threshold <- "no"
    expect_true(any(grepl("below_prune_threshold <logical>", finding_of(validate_horizons_eval(obj)), fixed = TRUE)))

    screened <- make_valid_eval()
    screened$evaluation$scoring$settings <- NULL
    expect_true(any(grepl("scoring must record the scoring schema (a whole number), the settings and the data",
                          finding_of(validate_horizons_eval(screened)), fixed = TRUE)))

    ## fit()'s cold start scores nothing, so its unscreened evaluation has
    ## no scoring record, and one that has one is refused
    cold <- make_valid_eval()
    cold$evaluation$screened <- FALSE
    cold$evaluation["scoring"] <- list(NULL)
    cold$evaluation["response_bound"] <- list(NULL)
    expect_identical(validate_horizons_eval(cold), cold)

    cold$evaluation$scoring <- make_valid_eval()$evaluation$scoring
    expect_true(any(grepl("scoring must be NULL on an evaluation nothing was scored in",
                          finding_of(validate_horizons_eval(cold)), fixed = TRUE)))

  })

  it("require the Bayesian search's record on every evaluation, of its type", {

    for (column in c("bayes_iter", "bayes_stop")) {

      obj <- make_valid_eval()
      obj$evaluation$search[[column]] <- NULL
      expect_true(any(grepl("search must have exactly the columns", finding_of(validate_horizons_eval(obj)),
                            fixed = TRUE)), label = column)

    }

    obj <- make_valid_eval()
    obj$evaluation$search$bayes_iter <- 3
    expect_true(any(grepl("bayes_iter <integer>", finding_of(validate_horizons_eval(obj)), fixed = TRUE)))

    obj <- make_valid_eval()
    obj$evaluation$search$bayes_stop <- NA
    expect_true(any(grepl("bayes_stop <character>", finding_of(validate_horizons_eval(obj)), fixed = TRUE)))

  })

  it("refuse a status or a bayes_stop outside its values, naming the values each takes", {

    obj <- make_valid_eval()
    obj$evaluation$results$status[1]    <- "pruned"
    obj$evaluation$search$bayes_stop[1] <- "budget"
    findings <- finding_of(validate_horizons_eval(obj))
    expect_true(any(grepl(
      "status holds \"pruned\"; it takes \"success\", \"search_skipped\", \"failed\", or \"not_evaluated\"",
      findings, fixed = TRUE)))
    expect_true(any(grepl(
      "bayes_stop holds \"budget\"; it takes \"no_improve\", \"stopped_on_error\", \"completed\", or NA",
      findings, fixed = TRUE)))

    obj <- make_valid_fit()
    obj$models$results$status[1]    <- "search_skipped"
    obj$models$search$bayes_stop[1] <- "failed"
    findings <- finding_of(validate_horizons_fit(obj))
    expect_true(any(grepl("status holds \"search_skipped\"; it takes \"success\" or \"failed\"", findings,
                          fixed = TRUE)))
    expect_true(any(grepl("bayes_stop holds \"failed\"; it takes", findings, fixed = TRUE)))

    ## Every value each takes passes
    for (value in c(BAYES_STOPS, NA)) {
      obj <- make_valid_eval()
      obj$evaluation$search$bayes_stop <- value
      expect_identical(validate_horizons_eval(obj), obj, label = format(value))
    }

  })

  it("require the failure class column on the evaluation's notes and the members' notes", {

    obj <- make_valid_fit()
    obj$evaluation$notes$class <- NULL
    expect_true(any(grepl("notes must have exactly the columns", finding_of(validate_horizons_eval(obj)),
                          fixed = TRUE)))

    obj <- make_valid_fit()
    obj$models$notes$class <- NULL
    expect_true(any(grepl("notes must have exactly the columns",
                          finding_of(validate_horizons_fit(obj)), fixed = TRUE)))

  })

  it("take a recorded control only as NULL or a horizons_control", {

    control <- structure(list(), class = "horizons_control")

    obj <- make_valid_ensemble()
    obj$evaluation$control <- control
    obj$models$control     <- control
    obj$ensemble$control   <- control
    expect_identical(validate_horizons_ensemble(obj), obj)

    for (slot in c("evaluation", "models", "ensemble")) {
      obj <- make_valid_ensemble()
      obj[[slot]]$control <- list(verbose = TRUE)
      expect_true(any(grepl(paste0(slot, "$control must be NULL or a <horizons_control>"),
                            finding_of(validate_horizons_ensemble(obj)), fixed = TRUE)), label = slot)
    }

  })

  it("take a recorded selection control only as NULL or a horizons_control", {

    obj <- selected_object(n_rows = 12L)
    obj$selection$settings$control <- list(chunk_size = 500L)

    expect_true(any(grepl("selection$settings$control must be NULL or a <horizons_control>",
                          finding_of(validate_horizons_data(obj)), fixed = TRUE)))

  })

  it("refuse an ensemble UQ bundle whose n_calib is not its calibration rows", {

    obj <- make_valid_ensemble()
    obj$ensemble$uq <- list(method = "cv_plus", members = obj$ensemble$weights$member,
                            fold_models = list(tibble::tibble(member = "cfg_a", coef = 1)),
                            calib = tibble::tibble(.row = 1:20, fold = 1L, .pred_oof = 1, truth = 1, residual = 0),
                            n_calib = 19L, level_default = 0.9)

    expect_true(any(grepl("uq$n_calib (19) does not match the rows of uq$calib (20)",
                          finding_of(validate_horizons_ensemble(obj)), fixed = TRUE)))

  })

  it("refuse an ensemble UQ bundle whose default level is not a single number inside (0, 1)", {

    ## 20 calibration rows support intervals at 0.90, so only the level is
    ## wrong; a level at or below 0 still yields order-statistic indices
    for (level in list(0, -0.1, 1, NA_real_)) {

      obj <- make_valid_ensemble()
      obj$ensemble$uq <- list(method = "cv_plus", members = obj$ensemble$weights$member,
                              fold_models = list(tibble::tibble(member = "cfg_a", coef = 1)),
                              calib = tibble::tibble(.row = 1:20, fold = 1L, .pred_oof = 1, truth = 1, residual = 0),
                              n_calib = 20L, level_default = level)

      findings <- finding_of(validate_horizons_ensemble(obj))

      expect_true(any(grepl("uq has no level_default in (0, 1)", findings, fixed = TRUE)),
                  label = paste("level_default", level))
      expect_false(any(grepl("cannot support intervals", findings, fixed = TRUE)),
                   label = paste("level_default", level))

    }

  })

})


describe("the log and flagged rows in the base validator", {

  it("requires the log every verb appends to", {

    obj <- configured_object()
    obj$log <- NULL
    expect_true(any(grepl("has no log", finding_of(validate_horizons_data(obj)), fixed = TRUE)))

    obj <- configured_object()
    obj$log <- tibble::tibble(verb = character(0))
    expect_true(any(grepl("has no log", finding_of(validate_horizons_data(obj)), fixed = TRUE)))

  })

  it("refuses a log saved before its detail column, with the remedy of rebuilding the object", {

    obj <- configured_object()
    expect_true("detail" %in% names(obj$log))

    obj$log$detail <- NULL
    err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")

    expect_true(any(grepl("its log is not the table the verbs write", err$findings, fixed = TRUE)))
    expect_match(cli::ansi_strip(conditionMessage(err)), "rebuild it with the verbs that wrote it", fixed = TRUE)

  })

  it("refuses an object made before provenance was retired, at every door, with the remedy", {

    ## The slot as an earlier version wrote it
    old_slot <- list(spectra_source = "scans", spectra_type = "opus",
                     standardization = list(baseline = TRUE))

    obj <- configured_object()
    obj$provenance <- old_slot
    err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
    expect_true(any(grepl("carries a provenance slot, which horizons no longer writes",
                          finding_of(validate_horizons_data(obj)), fixed = TRUE)))
    expect_match(cli::ansi_strip(conditionMessage(err)), "Re-run the pipeline from `spectra()`", fixed = TRUE)

    ## A data verb's door, predict()'s and select_training()'s
    raw <- spectra(tibble::tibble(sample_id = c("a", "b"), `4000` = c(0.1, 0.2), `3998` = c(0.2, 0.3)),
                   verbose = FALSE)
    raw$provenance <- old_slot
    expect_error(standardize(raw, verbose = FALSE), "provenance slot", class = "horizons_error_validation")

    fx <- readRDS(test_path("fixtures", "ensemble_fit.rds"))
    fx$provenance <- old_slot
    expect_error(predict(fx, fx$data$analysis), "provenance slot", class = "horizons_error_validation")

    sel <- select_fixture(n_pool = 40)
    sel$targets$provenance <- old_slot
    expect_error(select_training(sel$targets, sel$pool, k = 5), "provenance slot",
                 class = "horizons_error_validation")

  })

  it("admits non-finite predictors only in flagged rows, and only a meta .flag", {

    obj <- configured_object()
    obj$data$analysis$`4000`[1] <- NA

    expect_true(any(grepl("NA values in predictor columns", finding_of(validate_horizons_data(obj)),
                          fixed = TRUE)))

    ## The same row, flagged by the step that could not use it
    obj$data$analysis$.flag <- c("standardize", NA)
    obj$data$role_map <- rbind(obj$data$role_map, tibble::tibble(variable = ".flag", role = "meta"))
    expect_identical(validate_horizons_data(obj), obj)

    ## A .flag that is not a meta column is not a flag
    not_meta <- obj
    not_meta$data$role_map$role[not_meta$data$role_map$variable == ".flag"] <- "response"
    expect_true(any(grepl(".flag must be a character column with the meta role",
                          finding_of(validate_horizons_data(not_meta)), fixed = TRUE)))

  })

  it("refuses a spectrum with no spread unless it is flagged, by the rule standardize() flags by", {

    obj <- spectra(tibble::tibble(Sample_ID = c("A", "B"), `4000` = c(0.5, 0.1), `3998` = c(0.5, 0.3)),
                   verbose = FALSE)

    finding <- finding_of(validate_horizons_data(obj))
    expect_true(any(grepl('1 spectrum with no spread (every value equal): "A"; `standardize()` flags it',
                          finding, fixed = TRUE)))

    ## One wavenumber has no spread to judge: the verbs that need more say so
    one <- spectra(tibble::tibble(Sample_ID = c("A", "B"), `4000` = c(0.5, 0.1)), verbose = FALSE)
    expect_identical(validate_horizons_data(one), one)

    ## Not at the raw stage, where standardize() has yet to run
    expect_identical(validate_horizons_data(obj, stage = "raw"), obj)

    ## Flagged, it passes, as a non-finite one does
    obj$data$analysis$.flag <- c("standardize", NA)
    obj$data$role_map <- rbind(obj$data$role_map, tibble::tibble(variable = ".flag", role = "meta"))
    expect_identical(validate_horizons_data(obj), obj)

  })

})
