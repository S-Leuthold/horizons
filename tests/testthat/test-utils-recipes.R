## ---------------------------------------------------------------------------
## Tests: build_recipe()
## ---------------------------------------------------------------------------

## Helper: create minimal test data + role_map for recipe testing
##
## `meta` and `responses` add columns carrying the role map's non-predictor
## roles: meta from select_training()'s provenance or spectra()'s user
## metadata, and responses from add_response() properties that configure()
## did not promote to outcome.
make_test_data <- function(n         = 20,
                           n_wn      = 50,
                           meta      = NULL,
                           responses = NULL) {

  ## Fake spectral data: n samples x n_wn wavelengths
  wn_names <- paste0("wn_", seq(4000, by = -2, length.out = n_wn))
  spec_mat <- matrix(rnorm(n * n_wn), nrow = n)
  colnames(spec_mat) <- wn_names

  df <- tibble::as_tibble(spec_mat)
  df$sample_id <- paste0("S", sprintf("%03d", seq_len(n)))
  df$SOC       <- runif(n, 0.5, 10)

  ## Build role_map
  roles <- tibble::tibble(
    variable = c("sample_id", wn_names, "SOC"),
    role     = c("id", rep("predictor", n_wn), "outcome")
  )

  ## Optionally add meta (training-only provenance / user metadata)
  if (!is.null(meta)) {

    for (m in meta) {
      df[[m]] <- paste0("m", seq_len(n))
      roles <- rbind(roles, tibble::tibble(variable = m, role = "meta"))
    }

  }

  ## Optionally add sibling lab responses (role "response", never the outcome)
  if (!is.null(responses)) {

    for (r in responses) {
      df[[r]] <- runif(n, 0.5, 10)
      roles <- rbind(roles, tibble::tibble(variable = r, role = "response"))
    }

  }

  list(data = df, role_map = roles)

}

## Helper: the role a built recipe assigns to a column, via summary()
recipe_role <- function(rec, variable) {

  info <- summary(rec)
  info$role[info$variable == variable]

}

## Helper: create a config row
make_config_row <- function(model             = "rf",
                            transformation    = "none",
                            preprocessing     = "raw",
                            feature_selection = "none") {

  tibble::tibble(
    model             = model,
    transformation    = transformation,
    preprocessing     = preprocessing,
    feature_selection = feature_selection
  )

}

## =========================================================================
## build_recipe()
## =========================================================================

describe("build_recipe()", {

  it("returns a recipe object, with SOC as its only outcome and sample_id as its only id", {

    td <- make_test_data()
    config <- make_config_row()

    rec <- build_recipe(config, td$data, td$role_map)

    expect_s3_class(rec, "recipe")

    ## Check that SOC is the outcome
    var_info <- rec$var_info
    outcome_vars <- var_info$variable[var_info$role == "outcome"]
    expect_equal(outcome_vars, "SOC")

    id_vars <- var_info$variable[var_info$role == "id"]
    expect_equal(id_vars, "sample_id")

  })

  ## -----------------------------------------------------------------------
  ## Response transformation
  ## -----------------------------------------------------------------------
  ## step_log's presence for "log" is also asserted by the step-order and case
  ## tests below.

  it("trains log and log10 on the outcome plus one, and skips the step at bake", {

    withr::local_seed(1)
    td <- make_test_data()

    for (tr in c("log", "log10")) {

      base <- if (tr == "log10") 10 else exp(1)
      rec  <- build_recipe(make_config_row(transformation = tr), td$data, td$role_map)

      step <- rec$steps[[which(vapply(rec$steps, function(s) class(s)[1], character(1)) == "step_log")]]
      expect_identical(step$skip, TRUE)

      ## The training outcome is transformed; new data, which carries no
      ## outcome at predict time, passes through
      prepped <- recipes::prep(rec, training = td$data)
      expect_equal(recipes::bake(prepped, new_data = NULL)$SOC, log(td$data$SOC + 1, base = base))
      expect_equal(recipes::bake(prepped, new_data = td$data)$SOC, td$data$SOC)

    }

  })

  it("adds step_sqrt for sqrt transformation", {

    td <- make_test_data()
    config <- make_config_row(transformation = "sqrt")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_true("step_sqrt" %in% step_classes)

  })

  it("adds no transformation step for 'none'", {

    td <- make_test_data()
    config <- make_config_row(transformation = "none")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_false("step_log" %in% step_classes)
    expect_false("step_sqrt" %in% step_classes)

  })

  ## -----------------------------------------------------------------------
  ## Spectral preprocessing and feature selection
  ## -----------------------------------------------------------------------
  ## The transform step's presence for every method is asserted by the
  ## sg_window test (#62), which reads it as the first step; step_pca's by the
  ## step-order, case and pca_threshold tests.

  it("adds no feature selection step for 'none'", {

    td <- make_test_data()
    config <- make_config_row(feature_selection = "none")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_false("step_pca" %in% step_classes)

  })

  it("adds step_select_correlation for correlation feature selection", {

    td <- make_test_data()
    config <- make_config_row(feature_selection = "correlation")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_true("step_select_correlation" %in% step_classes)

  })

  it("adds step_select_boruta for boruta feature selection", {

    td <- make_test_data()
    config <- make_config_row(feature_selection = "boruta")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_true("step_select_boruta" %in% step_classes)

  })

  it("adds step_select_cars for cars feature selection", {

    td <- make_test_data()
    config <- make_config_row(feature_selection = "cars")

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_true("step_select_cars" %in% step_classes)

  })

  ## An unknown feature selection method is refused at every verb's door
  ## (config_findings(), test-class-core.R), before a recipe is built.

  ## -----------------------------------------------------------------------
  ## Step ordering
  ## -----------------------------------------------------------------------

  it("applies steps in correct order: transform → preprocess → feature_select", {

    td <- make_test_data()
    config <- make_config_row(
      transformation    = "log",
      preprocessing     = "raw",
      feature_selection = "pca"
    )

    rec <- build_recipe(config, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))

    log_pos     <- which(step_classes == "step_log")
    spectra_pos <- which(step_classes == "step_transform_spectra")
    pca_pos     <- which(step_classes == "step_pca")

    expect_true(log_pos < spectra_pos)
    expect_true(spectra_pos < pca_pos)

  })

  it("leaves the transform step out over spectra already transformed: the response step, then the selection", {

    td      <- make_test_data(meta = "batch", responses = "clay")
    config  <- make_config_row(transformation = "log", preprocessing = "snv",
                               feature_selection = "pca")
    hoisted <- hoist_spectra(td$data, config, td$role_map)

    rec <- build_recipe(config, hoisted, td$role_map, transformed = TRUE)

    expect_identical(vapply(rec$steps, function(s) class(s)[1], character(1)),
                     c("step_log", "step_pca"))

    ## The generated spectra are the predictors, and every other column keeps
    ## the role the whole recipe gives it
    info <- summary(rec)
    expect_setequal(info$variable[info$role == "predictor"],
                    grep("^spec[0-9]+$", names(hoisted), value = TRUE))
    expect_identical(info$role[match(c("sample_id", "SOC", "batch", "clay"), info$variable)],
                     c("id", "outcome", "meta", "response_hold"))

  })

  it("is not reached by an axis whose names are not wavenumbers: the object holding it is invalid (#121)", {

    ## build_recipe() reads the axis from the role map as given; every verb
    ## that builds a recipe validates its object first, and an axis named
    ## like wn_X4000 is refused there, whatever its order
    withr::local_seed(1)
    td   <- make_test_data(n_wn = 10)
    pred <- td$role_map$role == "predictor"
    olds <- td$role_map$variable[pred]
    news <- sub("^wn_", "wn_X", olds)
    names(td$data)[match(olds, names(td$data))] <- news
    td$role_map$variable[pred] <- sample(news)

    obj <- new_horizons_data(analysis = td$data, role_map = td$role_map)

    err <- expect_error(validate_horizons_data(obj), class = "horizons_error_validation")
    expect_true(any(grepl("do not parse as a wavenumber: wn_X", err$findings, fixed = TRUE)))

  })

  ## -----------------------------------------------------------------------
  ## Case insensitivity
  ## -----------------------------------------------------------------------

  it("is case-insensitive for transformation, preprocessing, feature_selection", {

    td <- make_test_data()

    config_upper <- make_config_row(
      transformation    = "LOG",
      preprocessing     = "RAW",
      feature_selection = "PCA"
    )

    rec <- build_recipe(config_upper, td$data, td$role_map)

    step_classes <- vapply(rec$steps, function(s) class(s)[1], character(1))
    expect_true("step_log" %in% step_classes)
    expect_true("step_pca" %in% step_classes)

  })

})

## =========================================================================
## Non-predictor roles: assignment, bake requirements, and step isolation
## =========================================================================
##
## Two failure modes live together here, because they share one cause: a
## column that the role map names but `build_recipe()` does not re-role falls
## through `outcome ~ .` to predictor.
##
## (1) A sibling lab response (clay measured on the same samples as the SOC
##     being modelled) becomes a predictor — target leakage the pool-internal
##     CV cannot see, and a column that can never exist for a real target.
## (2) A non-predictor role left required at bake aborts `predict()` on any
##     batch that does not carry it, which is every batch: meta and sibling
##     responses are training-table columns.

describe("build_recipe() non-predictor roles", {

  it("assigns an explicit role to every non-spectral column", {

    td <- make_test_data(n         = 30,
                         n_wn      = 40,
                         meta      = c(".drawn_by", ".group"),
                         responses = c("oc"))

    config <- make_config_row(preprocessing     = "snv",
                              feature_selection = "pca")

    rec <- build_recipe(config, td$data, td$role_map)

    expect_equal(recipe_role(rec, "SOC"),       "outcome")
    expect_equal(recipe_role(rec, "sample_id"), "id")
    expect_equal(recipe_role(rec, ".drawn_by"), "meta")
    expect_equal(recipe_role(rec, ".group"),    "meta")
    expect_equal(recipe_role(rec, "oc"),        "response_hold")

    ## The sibling response is the one that used to slip through silently:
    ## nothing outside the wavenumbers may be a predictor.
    info      <- summary(rec)
    preds     <- info$variable[info$role == "predictor"]
    unexpected <- setdiff(preds, grep("^wn_", preds, value = TRUE))

    expect_equal(unexpected, character(0))

  })

  it("does not require meta or sibling responses at bake", {

    td <- make_test_data(n         = 30,
                         n_wn      = 40,
                         meta      = c(".drawn_by"),
                         responses = c("oc"))

    config <- make_config_row(preprocessing     = "snv",
                              feature_selection = "pca")

    rec     <- build_recipe(config, td$data, td$role_map)
    prepped <- recipes::prep(rec)

    ## What predict() actually sees: identifier plus spectra, nothing else.
    wn_cols  <- grep("^wn_", names(td$data), value = TRUE)
    new_data <- td$data[, c("sample_id", wn_cols)]

    baked <- recipes::bake(prepped, new_data = new_data)

    expect_equal(nrow(baked), nrow(new_data))
    expect_true(any(grepl("^PC", names(baked))))
    expect_false("oc" %in% names(baked))

  })

  it("predicts through a workflow on new data lacking the held columns", {

    skip_if_not_installed("ranger")

    td <- make_test_data(n         = 40,
                         n_wn      = 40,
                         meta      = c(".drawn_by"),
                         responses = c("oc"))

    config <- make_config_row(preprocessing     = "snv",
                              feature_selection = "pca")

    rec <- build_recipe(config, td$data, td$role_map)

    ## The workflow path is the one that matters: hardhat::forge() shrinks new
    ## data to the blueprint's ptypes before recipes::bake() is reached, so a
    ## role still required at bake aborts before any step runs.
    wf <- workflows::workflow() |>
      workflows::add_recipe(rec) |>
      workflows::add_model(
        parsnip::set_engine(
          parsnip::set_mode(parsnip::rand_forest(trees = 20), "regression"),
          "ranger"
        )
      )

    fitted <- parsnip::fit(wf, td$data)

    wn_cols  <- grep("^wn_", names(td$data), value = TRUE)
    new_data <- td$data[, c("sample_id", wn_cols)]

    preds <- predict(fitted, new_data = new_data)

    expect_equal(nrow(preds), nrow(new_data))
    expect_false(anyNA(preds$.pred))

  })

  it("does not let a sibling response reach the model matrix", {

    td <- make_test_data(n = 30, n_wn = 40, responses = c("oc"))

    for (fs in c("none", "pca")) {

      config <- make_config_row(preprocessing     = "snv",
                                feature_selection = fs)

      rec  <- build_recipe(config, td$data, td$role_map)
      info <- summary(rec)

      expect_false("oc" %in% info$variable[info$role == "predictor"],
                   info = paste("feature_selection =", fs))

      ## And the blueprint agrees: `oc` is not a modelled predictor.
      molded <- hardhat::mold(rec, td$data)
      expect_false("oc" %in% names(molded$predictors))

    }

  })

})

## =========================================================================
## Serialization footprint — regression guard
## =========================================================================
##
## A recipe holds references to its training data: the template, and whatever
## the step selectors captured from build_recipe()'s calling frame. Those cost
## nothing in memory, because R shares the underlying object — but R's
## serializer does NOT deduplicate data frames, so every reference becomes a
## full copy the moment the recipe is sent to a parallel worker or written to
## disk.
##
## On 2026-09-14 this was measured at 5.01x on a 14,228 x 1,701 spectral
## matrix: a 186 MB recipe serialized to 928 MB, which exhausted memory during
## parallel tuning and tripped R's 2 GB long-vector limit. Two magrittr pipes
## and two enquos()-captured frame references. Neither object.size() nor
## lobstr::obj_size() reports it, which is why it survived undetected.
##
## The ratio is scale-invariant, so a small fixture catches it. Test at a size
## where the data dominates fixed recipe overhead.


describe("build_recipe() serialization footprint", {

  it("serializes within a small multiple of its training data", {

    ## ~2.4 MB of predictors: large enough that data dominates overhead.
    td     <- make_test_data(n = 400, n_wn = 750)
    config <- make_config_row(preprocessing = "snv", feature_selection = "pca")

    rec <- build_recipe(config, td$data, td$role_map)

    data_bytes <- serialized_size(td$data)
    rec_bytes  <- serialized_size(rec)
    ratio      <- rec_bytes / data_bytes

    ## One copy is expected and legitimate: the recipe's own template.
    ## Anything approaching two means a reference leaked back in.
    expect_lt(ratio, 1.5)

  })

  it("does not retain the training data in step selector environments", {

    td     <- make_test_data(n = 400, n_wn = 750)
    config <- make_config_row(preprocessing = "snv", feature_selection = "pca")

    rec <- build_recipe(config, td$data, td$role_map)

    data_bytes <- serialized_size(td$data)

    ## Guard against a vacuous pass if the recipe ever has no steps.
    expect_gt(length(rec$steps), 0)

    ## Each step, serialized on its own, should be negligible against the
    ## training data. Before the fix, a single step carried 2x the table.
    for (step in rec$steps) {

      expect_lt(serialized_size(step) / data_bytes, 0.1)

    }

  })

  it("selects the same columns as an unstripped build, on recipes whose selectors hold a frame", {

    ## The footprint tests prove the recipe is small and the functional tests
    ## prove it preps — but neither proves it selects the RIGHT columns. PCA
    ## hides a wrong `wn_` set entirely. Comparing baked output against a build
    ## whose selector environments were left heavy is the assertion that would
    ## catch a binding this function failed to harvest.
    ##
    ## The comparison means something only where the unstripped build does
    ## hold a frame: a selection step's selectors are made in build_recipe()'s
    ## frame and a response step's in its helper's, while a recipe with
    ## neither has nothing to strip. So each configuration below first shows
    ## its unstripped build carrying at least one more copy of the training
    ## data, which fails when both builds are stripped or neither is.
    strip <- horizons:::strip_selector_envs

    configs <- list(
      make_config_row(preprocessing = "snv", feature_selection = "pca"),
      make_config_row(preprocessing = "snv", feature_selection = "correlation"),
      make_config_row(preprocessing = "snv", transformation = "log")
    )

    for (config in configs) {

      label  <- paste(config$transformation, config$feature_selection)
      td     <- make_test_data(n = 60, n_wn = 40)

      stripped <- build_recipe(config, td$data, td$role_map)

      ## Rebuild with the strip neutered, by re-pointing every selector at an
      ## environment that still holds the caller's frame.
      unstripped <- local({
        on.exit(assignInNamespace("strip_selector_envs", strip,
                                  ns = "horizons"), add = TRUE)
        assignInNamespace("strip_selector_envs",
                          function(rec, frame) rec, ns = "horizons")
        build_recipe(config, td$data, td$role_map)
      })

      expect_gt(serialized_size(unstripped) - serialized_size(stripped),
                serialized_size(td$data), label = label)

      baked_stripped   <- recipes::bake(recipes::prep(stripped),   NULL)
      baked_unstripped <- recipes::bake(recipes::prep(unstripped), NULL)

      expect_equal(baked_stripped, baked_unstripped, info = label)

    }

  })

  it("carries nothing of its caller's frame, whatever it leaves unread", {

    ## A selection step's selectors are made in build_recipe()'s frame, whose
    ## arguments are promises on the caller's: a fold's recipe never reads
    ## `sg_window`, and only Boruta and CARS read `selection_seed`. If the
    ## frame stayed reachable from the recipe, every argument still a promise
    ## would carry its caller's frame with it, here 40 MB, in the verbs the
    ## folds and the training rows. Every selection method, since each one's
    ## selectors are made there.
    in_a_heavy_frame <- function(config, td) {
      heavy <- numeric(5e6)
      build_recipe(config,
                   td$data[seq_len(nrow(td$data)) + 0L * length(heavy), ],
                   td$role_map,
                   sg_window      = 9L + 0L * length(heavy),
                   pca_threshold  = 0.995 + 0 * heavy[1],
                   transformed    = length(heavy) < 0,
                   selection_seed = length(heavy[1]))
    }

    td <- make_test_data(n = 60, n_wn = 40)

    for (fs in setdiff(VALID_FEATURE_SELECTION, "none")) {

      config <- make_config_row(preprocessing = "snv", feature_selection = fs)

      expect_lt(serialized_size(in_a_heavy_frame(config, td)),
                serialized_size(td$data) + 1e6, label = fs)

    }

  })

})

## =========================================================================
## step_transform_spectra: failures are visible, not silent
## =========================================================================
##
## bake() substitutes an all-NA row when a spectrum cannot be processed, and the
## fallback is built to the expected length — so the length-consistency check
## below it cannot detect one. Without an explicit warning a malformed sample
## returns NA predictions at predict time, or injects NA rows into the model
## matrix at train time, with no signal either way. See #52.

describe("step_transform_spectra() surfaces unusable spectra", {

  it("returns a spectrum it cannot use as NA whatever the method, naming it by sample id", {

    td <- make_test_data(n = 30, n_wn = 40)

    ## Row 3 is flat, row 11 carries one missing value. Under SNV the flat
    ## row would otherwise come back as zeros, and under a derivative the
    ## missing value would leave the row only partly NA.
    bad <- td$data
    wn  <- grep("^wn_", names(bad), value = TRUE)
    bad[3, wn]       <- 0.5
    bad$wn_3990[11]  <- NA_real_

    for (pp in c("snv", "deriv1")) {

      prepped <- recipes::prep(build_recipe(make_config_row(preprocessing = pp), td$data, td$role_map))

      w <- expect_warning(baked <- recipes::bake(prepped, new_data = bad),
                          class = "horizons_warning_flagged")
      spec <- as.matrix(baked[, grep("^spec", names(baked))])

      expect_true(all(is.na(spec[c(3, 11), ])), info = pp)
      expect_false(anyNA(spec[-c(3, 11), ]), info = pp)

      msg <- conditionMessage(w)
      expect_match(msg, "2 spectra could not be used by `step_transform_spectra()`", fixed = TRUE, info = pp)
      expect_match(msg, 'not finite: "S011"', fixed = TRUE, info = pp)
      expect_match(msg, 'no spread (every value equal): "S003"', fixed = TRUE, info = pp)
      expect_identical(w$step, "step_transform_spectra")

    }

  })

  it("names the rows by position in a recipe with no id role", {

    td  <- make_test_data(n = 10, n_wn = 20)
    dat <- dplyr::select(td$data, -sample_id)

    prepped <- recipes::recipe(SOC ~ ., data = dat) |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "raw") |>
      recipes::prep()

    dat[4, grep("^wn_", names(dat))] <- NA_real_

    expect_warning(recipes::bake(prepped, new_data = dat), '"row 4"', fixed = TRUE,
                   class = "horizons_warning_flagged")

  })

  it("stays quiet when every spectrum processes", {

    td     <- make_test_data(n = 30, n_wn = 40)
    config <- make_config_row(preprocessing = "snv", feature_selection = "none")

    rec     <- build_recipe(config, td$data, td$role_map)
    prepped <- recipes::prep(rec)

    expect_no_warning(recipes::bake(prepped, new_data = td$data))

  })

})

describe("tidy() on step_transform_spectra() (#109)", {

  it("reports the selectors before prep, and each column with its method and window after", {

    td  <- make_test_data(n = 10, n_wn = 20)
    dat <- dplyr::select(td$data, -sample_id)
    rec <- recipes::recipe(SOC ~ ., data = dat) |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "deriv1", window_size = 7)

    before <- recipes::tidy(rec, number = 1)
    expect_identical(names(before), c("terms", "preprocessing", "window_size", "masked", "id"))
    expect_identical(before$terms, 'dplyr::starts_with("wn_")')
    expect_identical(before$masked, NA)

    after <- recipes::tidy(recipes::prep(rec), number = 1)
    expect_identical(after$terms, grep("^wn_", names(dat), value = TRUE))
    expect_identical(unique(after$preprocessing), "deriv1")
    expect_identical(unique(after$window_size), 7)
    expect_identical(after$masked, rep(FALSE, 20))
    expect_identical(unique(after$id), rec$steps[[1]]$id)

  })

  it("says which columns the step masks once it is prepped", {

    td  <- make_test_data(n = 10, n_wn = 20)
    dat <- dplyr::select(td$data, -sample_id)
    rec <- recipes::recipe(SOC ~ ., data = dat) |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "deriv1", window_size = 7,
                             masked = c("wn_3980", "wn_3978"))

    after <- recipes::tidy(recipes::prep(rec), number = 1)

    expect_identical(after$terms[after$masked], c("wn_3980", "wn_3978"))
    expect_output(print(recipes::prep(rec)$steps[[1]]), "2 masked columns dropped after it", fixed = TRUE)

  })

})

## =========================================================================
## transform_spectra_matrix: the matrix path equals the row-wise reference
## =========================================================================
##
## bake() used to loop process_spectra_row() over rows. The matrix call must
## give the same numbers for every method, the width prep() promises, and
## keep each row's fate independent of the others (2026-09-16).

describe("transform_spectra_matrix()", {

  methods <- c("raw", "sg", "snv", "deriv1", "deriv2", "snv_deriv1", "snv_deriv2")

  it("transforms each row as it transforms that row alone, for every method", {

    ## Every method is row-wise: a spectrum's result does not depend on the
    ## other rows of the matrix
    set.seed(11)
    X <- matrix(rnorm(25 * 41), nrow = 25)

    for (m in methods) {

      ref <- do.call(rbind, lapply(seq_len(nrow(X)), function(i) {
        horizons:::transform_spectra_matrix(X[i, , drop = FALSE], preprocessing = m, window_size = 9)
      }))
      got <- horizons:::transform_spectra_matrix(X, preprocessing = m, window_size = 9)

      expect_equal(unname(got), unname(ref), tolerance = 1e-12, label = m)
      expect_equal(ncol(got), ncol(X) - 8, label = m)
      expect_null(dimnames(got))

    }

  })

  it("honours window_size in the output width for every method", {

    X <- matrix(rnorm(5 * 41), nrow = 5)

    for (w in c(5, 7, 11)) {
      for (m in methods) {
        got <- horizons:::transform_spectra_matrix(X, preprocessing = m, window_size = w)
        expect_equal(ncol(got), ncol(X) - (w - 1), label = paste(m, w))
      }
    }

  })

  it("keeps rows independent: an all-NA row is NA, its neighbours are not", {

    set.seed(12)
    X      <- matrix(rnorm(10 * 41), nrow = 10)
    clean  <- horizons:::transform_spectra_matrix(X, "snv_deriv1")
    X[4, ] <- NA_real_
    got    <- horizons:::transform_spectra_matrix(X, "snv_deriv1")

    expect_true(all(is.na(got[4, ])))
    expect_equal(got[-4, ], clean[-4, ], tolerance = 1e-12)

  })

  it("confines a single NA to that row's convolution window", {

    set.seed(13)
    X        <- matrix(rnorm(6 * 41), nrow = 6)
    X[2, 20] <- NA_real_
    got      <- horizons:::transform_spectra_matrix(X, "deriv1", window_size = 9)

    na_per_row <- rowSums(is.na(got))
    expect_equal(na_per_row[-2], rep(0, 5))
    expect_equal(na_per_row[2], 9)              # 2 * half_window + 1

  })

  it("returns the right shape for zero rows", {

    got <- horizons:::transform_spectra_matrix(matrix(numeric(0), 0, 41), "snv")
    expect_equal(dim(got), c(0L, 33L))

  })

  it("is never given an unknown method, so one is a bug in its caller (#199)", {

    ## The step refuses an unknown method when it is added
    ## (test-step-transform-spectra.R); reaching here with one is internal
    expect_error(horizons:::transform_spectra_matrix(matrix(rnorm(41), 1), "nope"),
                 'Unknown preprocessing method "nope"', fixed = TRUE,
                 class = "horizons_error_internal")

  })

})


## =========================================================================
## transform_spectra_matrix: each method equals its direct prospectr call
## =========================================================================
##
## Each method is written out here as the prospectr call it is meant to be,
## derivative order and polynomial degree spelled out, so a changed parameter
## fails here. The length invariant is the arithmetic prep() uses to name the
## step's output. See #52.

describe("transform_spectra_matrix() against prospectr", {

  sg <- function(x, m, p, w) {
    as.vector(prospectr::savitzkyGolay(matrix(x, nrow = 1), m = m, p = p, w = w))
  }

  snv <- function(x) {
    as.vector(prospectr::standardNormalVariate(matrix(x, nrow = 1)))
  }

  trim <- function(x, w) {
    h <- (w - 1) / 2
    x[(1 + h):(length(x) - h)]
  }

  reference <- list(
    raw        = function(x, w) trim(x, w),
    sg         = function(x, w) sg(x, m = 0, p = 1, w = w),
    snv        = function(x, w) trim(snv(x), w),
    deriv1     = function(x, w) sg(x, m = 1, p = 1, w = w),
    deriv2     = function(x, w) sg(x, m = 2, p = 3, w = w),
    snv_deriv1 = function(x, w) sg(snv(x), m = 1, p = 1, w = w),
    snv_deriv2 = function(x, w) sg(snv(x), m = 2, p = 3, w = w)
  )

  it("returns length(in) - (w - 1) for every method across odd windows", {

    ## Windows start at 5: the second-derivative methods fit a cubic, which
    ## needs a window wider than the polynomial degree.
    set.seed(53)
    x <- cumsum(rnorm(41))

    for (w in c(5, 7, 9, 11, 15, 21)) {

      for (m in names(reference)) {

        out <- as.vector(horizons:::transform_spectra_matrix(matrix(x, nrow = 1),
                                                             preprocessing = m, window_size = w))

        expect_equal(length(out), length(x) - (w - 1), label = paste(m, w))
        expect_equal(out, reference[[m]](x, w), tolerance = 1e-12,
                     label = paste(m, w))

      }

    }

  })

  it("agrees with the width prep() promises for the step's output", {

    td  <- make_test_data(n = 10, n_wn = 41)
    dat <- dplyr::select(td$data, -sample_id)

    for (w in c(5, 7, 9, 11, 15, 21)) {

      prepped <- recipes::recipe(SOC ~ ., data = dat) |>
        step_transform_spectra(dplyr::starts_with("wn_"),
                               preprocessing = "deriv2",
                               window_size   = w) |>
        recipes::prep()

      expect_equal(length(prepped$steps[[1]]$trained_columns), 41 - (w - 1),
                   label = paste("window", w))

    }

  })

})


## =========================================================================
## transform_spectra_matrix() with masked columns: cut after the transform
## =========================================================================
##
## A masked band is transformed with the rest of the axis, so every window
## reads real neighbours, and dropped afterwards; SNV's statistics come from
## the unmasked columns. Deleting the band first, as standardize() used to,
## put a window across the cut at the columns beside it.

describe("transform_spectra_matrix() with masked columns", {

  window_methods <- c("sg", "deriv1", "deriv2", "snv_deriv1", "snv_deriv2")
  sg <- function(M, m, p, w) prospectr::savitzkyGolay(M, m = m, p = p, w = w)

  ## Smooth spectra over 61 columns, two masked bands inside them
  set.seed(31)
  X <- t(replicate(12, cumsum(rnorm(61, sd = 0.1)) + sin(seq(0, 3, length.out = 61))))
  masked <- seq_len(61) %in% c(20:27, 44:49)

  ## The full-axis transform, every column, SNV's statistics from the
  ## unmasked columns: what the masked result is cut from
  full_axis <- function(m, w) {
    s <- function(M) snv_unmasked(M, masked)
    switch(m,
           sg = sg(X, 0, 1, w), deriv1 = sg(X, 1, 1, w), deriv2 = sg(X, 2, 3, w),
           snv_deriv1 = sg(s(X), 1, 1, w), snv_deriv2 = sg(s(X), 2, 3, w))
  }

  it("is the full-axis transform's unmasked columns, and differs from the cut axis's beside each cut", {

    for (w in c(5, 9)) {

      h        <- (w - 1) / 2
      returned <- !masked[seq.int(1 + h, 61 - h)]

      ## The unmasked columns the edge trim leaves, and the first h of them on
      ## each side of each band
      kept_at <- which(!masked)[which(!masked) > h & which(!masked) <= 61 - h]
      beside  <- kept_at %in% c(20 - seq_len(h), 27 + seq_len(h), 44 - seq_len(h), 49 + seq_len(h))

      for (m in window_methods) {

        got <- transform_spectra_matrix(X, m, w, masked = masked)
        ref <- unname(as.matrix(full_axis(m, w)))[, returned, drop = FALSE]

        expect_identical(got, ref, label = paste(m, w))

        ## The band deleted before the method, as standardize() used to,
        ## gives another number at every column beside a cut, and the same
        ## number, to the bit, everywhere else
        cut <- transform_spectra_matrix(X[, !masked], m, w)

        expect_identical(ncol(cut), ncol(got), label = paste(m, w, "width"))
        expect_true(all(colSums(got[, beside] != cut[, beside]) > 0), label = paste(m, w, "beside"))
        expect_identical(got[, !beside], cut[, !beside], label = paste(m, w, "elsewhere"))

      }

    }

  })

  it("leaves raw and snv bit-identical to the cut axis's, since neither reads a neighbour", {

    for (m in c("raw", "snv")) {

      expect_identical(transform_spectra_matrix(X, m, 9, masked = masked),
                       transform_spectra_matrix(X[, !masked], m, 9), label = m)

    }

  })

  it("takes SNV's statistics from the unmasked columns alone", {

    ## A large bump in each band's interior, more than a window from its
    ## edges, reaches no returned column of an SNV method
    bumped <- X
    bumped[, c(24:23, 46:47)] <- bumped[, c(24:23, 46:47)] + 50

    for (m in c("snv", "snv_deriv1", "snv_deriv2")) {

      expect_identical(transform_spectra_matrix(bumped, m, 5, masked = masked),
                       transform_spectra_matrix(X, m, 5, masked = masked), label = m)

    }

    ## Taken over every column, the bump would rescale every spectrum
    expect_false(identical(prospectr::standardNormalVariate(bumped)[, !masked],
                           prospectr::standardNormalVariate(X)[, !masked]))

  })

  it("is prospectr's SNV to the bit with nothing masked, and on the unmasked columns with a mask, flat and missing rows included", {

    Y <- rbind(X, rep(0.5, 61), replace(X[1, ], 30, NA_real_), replace(X[2, ], 22, NA_real_))

    expect_identical(snv_unmasked(Y, rep(FALSE, 61)), prospectr::standardNormalVariate(Y))
    expect_identical(snv_unmasked(Y, masked)[, !masked], prospectr::standardNormalVariate(Y[, !masked]))

  })

  it("is the transform without a mask, to the bit, when nothing is masked", {

    for (m in VALID_PREPROCESSING) {

      expect_identical(transform_spectra_matrix(X, m, 9, masked = rep(FALSE, 61)),
                       transform_spectra_matrix(X, m, 9), label = m)

    }

    expect_identical(dim(transform_spectra_matrix(X[0, ], "deriv1", 9, masked = masked)),
                     c(0L, sum(!masked[5:57])))

  })

})


## =========================================================================
## step_transform_spectra() with masked columns
## =========================================================================

describe("step_transform_spectra() with masked columns", {

  td <- make_test_data(n = 12, n_wn = 40)
  masked_cols <- paste0("wn_", seq(3960, 3950, by = -2))

  bake_with <- function(masked, preprocessing = "deriv1", data = td$data) {
    rec <- recipes::recipe(SOC ~ ., data = data) |>
      recipes::update_role(sample_id, new_role = "id") |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = preprocessing, masked = masked)
    recipes::bake(recipes::prep(rec), new_data = NULL)
  }

  it("returns the unmasked columns the trim leaves, named in order, and none of the masked ones", {

    baked <- bake_with(masked_cols)
    spec  <- grep("^spec", names(baked), value = TRUE)

    ## 40 columns, 4 trimmed from each end by the default window, 6 masked
    expect_identical(spec, recipes::names0(26, "spec"))
    expect_false(any(masked_cols %in% names(baked)))

    X   <- as.matrix(td$data[, grep("^wn_", names(td$data))])
    ref <- transform_spectra_matrix(X, "deriv1", 9, masked = colnames(X) %in% masked_cols)

    expect_identical(unname(as.matrix(baked[, spec])), ref)

  })

  it("is the step without a mask, names included, when given none: NULL, nothing, or a step trained before the argument existed", {

    plain <- bake_with(NULL)

    expect_identical(bake_with(character(0)), plain)

    rec <- recipes::recipe(SOC ~ ., data = td$data) |>
      recipes::update_role(sample_id, new_role = "id") |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "deriv1")
    trained <- recipes::prep(rec)
    trained$steps[[1]]["masked"] <- NULL

    expect_false("masked" %in% names(trained$steps[[1]]))
    expect_identical(recipes::bake(trained, new_data = NULL), plain)

  })

  it("flags a spectrum missing a value in a masked column, which a window reads", {

    holed <- td$data
    holed$wn_3956[4] <- NA_real_

    rec <- recipes::recipe(SOC ~ ., data = td$data) |>
      recipes::update_role(sample_id, new_role = "id") |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "snv", masked = masked_cols)

    expect_warning(baked <- recipes::bake(recipes::prep(rec), new_data = holed),
                   'not finite: "S004"', fixed = TRUE, class = "horizons_warning_flagged")
    expect_true(all(is.na(unlist(baked[4, grep("^spec", names(baked))]))))

  })

  it("refuses a masked column it does not select, and a mask that leaves nothing", {

    expect_error(bake_with(c(masked_cols, "SOC")), "1 masked column it does not select",
                 fixed = TRUE, class = "horizons_error_input")

    everything <- paste0("wn_", seq(4000, by = -2, length.out = 40))

    expect_error(bake_with(everything[5:36]), "every column the window's edge trim leaves is masked",
                 fixed = TRUE, class = "horizons_error_input")

    expect_error(step_transform_spectra(recipes::recipe(SOC ~ ., data = td$data), dplyr::starts_with("wn_"),
                                        preprocessing = "raw", masked = 3),
                 "must be the names of the masked columns", fixed = TRUE, class = "horizons_error_input")

  })

  it("is what build_recipe() adds over an object's axis, its masked columns from the role map", {

    rm <- td$role_map
    rm$role[rm$variable %in% masked_cols] <- "masked"

    rec   <- build_recipe(make_config_row(preprocessing = "deriv1"), td$data, rm)
    baked <- recipes::bake(recipes::prep(rec), new_data = NULL)

    expect_identical(baked[, grep("^spec", names(baked))], bake_with(masked_cols)[, grep("^spec", names(baked))])
    expect_identical(rec$steps[[1]]$masked, masked_cols)

  })

})


## =========================================================================
## Selection steps: a selector that matches nothing is a configuration error
## =========================================================================
##
## build_recipe() selects the selection steps' inputs by the name pattern
## step_transform_spectra() gives its output. A zero match means that naming
## changed, and a selection step with nothing to select cannot train: the
## custom steps either error deep inside a modelling package or fall through
## their "retain everything" branch and become a silent no-op. Every branch
## now aborts at prep() instead.

describe("selection steps abort on a zero-column selector", {

  no_match <- "^nomatch[0-9]+$"

  base_recipe <- function() {

    td <- make_test_data(n = 20, n_wn = 20)
    recipes::recipe(SOC ~ ., data = dplyr::select(td$data, -sample_id))

  }

  it("step_select_correlation aborts naming itself, classed, as the step's prep()", {

    ## The three steps share one gate, check_selection_columns(), so this
    ## step's class and call checks stand for all of them.
    rec <- base_recipe() |>
      step_select_correlation(dplyr::matches(no_match), outcome = "SOC")

    err <- expect_error(recipes::prep(rec), "`step_select_correlation()` selected zero columns",
                        fixed = TRUE, class = "horizons_error_input")

    ## Reported as the step's prep(), not the helper that found it
    expect_identical(rlang::call_name(err$parent$call), "prep")

  })

  it("step_select_cars aborts naming itself", {

    rec <- base_recipe() |>
      step_select_cars(dplyr::matches(no_match), outcome = "SOC")

    ## The step's own headline: recipes' wrapper names the step anyway
    expect_error(recipes::prep(rec), "`step_select_cars()` selected zero columns", fixed = TRUE)

  })

  it("step_select_boruta aborts naming itself", {

    rec <- base_recipe() |>
      step_select_boruta(dplyr::matches(no_match), outcome = "SOC")

    expect_error(recipes::prep(rec), "`step_select_boruta()` selected zero columns", fixed = TRUE)

  })

  it("the pca branch aborts too, in the selector recipes::step_pca lacks", {

    ## step_pca() treats an empty selection as a pass-through no-op, so the
    ## gate lives in select_generated_spectra() rather than in a prep() this
    ## package owns. Without it a config asking for PCA would train on the
    ## untransformed spectral columns with nothing said.
    rec <- base_recipe() |>
      recipes::step_pca(select_generated_spectra(), threshold = 0.995)

    expect_error(recipes::prep(rec), "nothing to select", class = "horizons_error_internal")

  })

})


## =========================================================================
## step_transform_spectra(): generated names must not collide, window must fit
## =========================================================================
##
## bake() binds the pass-through block to the transformed matrix. Under default
## name repair a pass-through column named like a generated one (a meta
## column called spec01) is resolved positionally: at training a band is silently
## displaced from everything downstream, and at predict time the bind dies
## inside vctrs without naming the column at fault.

describe("step_transform_spectra() name collisions and window size", {

  it("aborts, naming the column, when it collides with a generated name", {

    ## n_wn = 50 with the default window leaves 42 columns, which names0()
    ## writes as spec01 ... spec42 — so a meta column called spec01 collides.
    td     <- make_test_data(n = 20, n_wn = 50, meta = "spec01")
    config <- make_config_row()

    rec <- build_recipe(config, td$data, td$role_map)

    expect_error(recipes::prep(rec), "spec01")
    err <- expect_error(recipes::prep(rec), class = "horizons_error_input")

    ## Reported as the step's prep(), not the helper that found it
    expect_identical(rlang::call_name(err$parent$call), "prep")

  })

  it("is quiet when no pass-through column uses the generated pattern", {

    td     <- make_test_data(n = 20, n_wn = 50, meta = "Clay")
    config <- make_config_row()

    rec <- build_recipe(config, td$data, td$role_map)

    expect_no_error(recipes::prep(rec))

  })

  it("aborts, naming both numbers, when the window is wider than the spectrum", {

    td <- make_test_data(n = 20, n_wn = 10)

    rec <- recipes::recipe(SOC ~ ., data = dplyr::select(td$data, -sample_id)) |>
      step_transform_spectra(dplyr::starts_with("wn_"),
                             preprocessing = "raw",
                             window_size   = 21)

    expect_error(recipes::prep(rec), "10 spectral columns")
    expect_error(recipes::prep(rec), "window_size = 21")

  })

  it("aborts at prep when the window is exactly as wide as the spectrum", {

    ## prospectr::savitzkyGolay() needs w < ncol. A window equal to the column
    ## count used to pass prep (it leaves one column after trimming) and then
    ## fail at bake, inside tune, as a "Grid search failed" naming nothing.
    td <- make_test_data(n = 20, n_wn = 9)

    for (pp in c("raw", "deriv1", "deriv2")) {

      rec <- recipes::recipe(SOC ~ ., data = dplyr::select(td$data, -sample_id)) |>
        step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = pp,
                               window_size = 9)

      expect_error(recipes::prep(rec), class = "horizons_error_input", label = pp)
      expect_error(recipes::prep(rec), "9 spectral columns", label = pp)

    }

    ## One column wider, and every method runs.
    td <- make_test_data(n = 20, n_wn = 11)

    rec <- recipes::recipe(SOC ~ ., data = dplyr::select(td$data, -sample_id)) |>
      step_transform_spectra(dplyr::starts_with("wn_"), preprocessing = "deriv2",
                             window_size = 9)

    expect_equal(ncol(recipes::bake(recipes::prep(rec), new_data = NULL)) - 1L, 3L)

  })

  it("refuses at construction a window that is even, under 5, fractional or not a scalar", {

    td   <- make_test_data(n = 20, n_wn = 30)
    base <- recipes::recipe(SOC ~ ., data = dplyr::select(td$data, -sample_id))

    for (bad in list(8, 10L, 3, 1L, 7.5, NA_real_, Inf, "9", c(9, 11))) {

      expect_error(
        step_transform_spectra(base, dplyr::starts_with("wn_"),
                               preprocessing = "raw", window_size = bad),
        "odd whole number of at least 5",
        class = "horizons_error_input",
        info  = paste("window_size =", deparse(bad))
      )

    }

    ## build_recipe() builds the step, so a direct caller is held to the same
    ## rule configure() applies.
    expect_error(build_recipe(make_config_row(), td$data, td$role_map, sg_window = 8L),
                 class = "horizons_error_input")

    expect_no_error(step_transform_spectra(base, dplyr::starts_with("wn_"),
                                           preprocessing = "deriv2", window_size = 5))

  })

})


## =========================================================================
## Round trip: a prepped recipe bakes the same predictor names on new data
## =========================================================================
##
## The predict path bakes new data through the recipe the model was fit with,
## so any divergence between the training-time and predict-time predictor
## names is a silent feature-space mismatch. Asserted for every preprocessing
## method without selection, and for every selection method on raw spectra,
## because the failure modes differ: the transform step renames, and each
## selection step subsets. The two are not crossed: the transform step names
## its output spec01, spec02, ... whatever the method, so the names a
## selection step sees do not depend on it.

describe("prepped recipes bake identical predictor names on train and new data", {

  selection_methods <- c("none", "pca", "correlation", "boruta", "cars")

  for (fs in selection_methods) {

    for (pp in if (fs == "none") c("raw", "snv", "deriv2") else "raw") {

      it(paste0("feature_selection = '", fs, "', preprocessing = '", pp, "'"), {

        if (fs == "boruta") skip_if_not_installed("Boruta")
        if (fs == "cars")   skip_if_not_installed("pls")

        set.seed(2026)
        train_td <- make_test_data(n = 40, n_wn = 60)
        new_td   <- make_test_data(n = 12, n_wn = 60)

        config  <- make_config_row(preprocessing     = pp,
                                   feature_selection = fs)

        rec     <- build_recipe(config, train_td$data, train_td$role_map)
        prepped <- suppressWarnings(
          recipes::prep(rec, training = train_td$data)
        )

        train_names <- names(recipes::bake(prepped,
                                           new_data = train_td$data,
                                           recipes::all_predictors()))

        new_names   <- names(recipes::bake(prepped,
                                           new_data = new_td$data,
                                           recipes::all_predictors()))

        expect_true(length(train_names) > 0)
        expect_identical(train_names, new_names)

      })

    }

  }

})


## =========================================================================
## Custom steps: selectors survive prep, bake reads the resolved names
## =========================================================================
##
## recipes' step contract keeps the selector quosures in `terms` for the life
## of the step and records the names they resolved to in `columns`, which is
## what bake() reads. The four custom steps used to overwrite their only copy
## of the selector with the resolved names at prep(), so a trained recipe could
## not be prepped a second time: `prep(fresh = TRUE)` handed the names back to
## recipes_eval_select() as if they were selectors, and it aborted. See #52.
##
## The other half of the contract is what keeps a stored model working.
## fit() keeps butchered workflows, and butcher re-points every step's `terms`
## at the base environment, so a butchered recipe cannot resolve its
## selectors again. That is expected of a butchered object, and harmless as
## long as bake() never needs them.
##
## The step under test is always the recipe's last step. The selection
## steps sit on the transform step's output, as build_recipe() puts them.
## The transform step here selects through dplyr::all_of() on a local
## vector, a selector that needs its environment, so a test can see whether
## that environment was cut loose. build_recipe() itself now injects the
## names as a literal vector, which needs none; the re-prep of its own
## recipe is tested after the loop below.
step_recipe <- function(step, data) {

  wn_cols <- grep("^wn_", names(data), value = TRUE)

  rec <- recipes::recipe(SOC ~ ., data = data) |>
    step_transform_spectra(dplyr::all_of(wn_cols), preprocessing = "snv")

  switch(step,
    transform   = rec,
    correlation = step_select_correlation(rec, dplyr::matches("^spec[0-9]+$"),
                                          outcome = "SOC"),
    boruta      = step_select_boruta(rec, dplyr::matches("^spec[0-9]+$"),
                                     outcome = "SOC"),
    cars        = step_select_cars(rec, dplyr::matches("^spec[0-9]+$"),
                                   outcome = "SOC")
  )

}

step_data <- function(n = 40) {

  dplyr::select(make_test_data(n = n, n_wn = 60)$data, -sample_id)

}

## A stand-in for Boruta::Boruta() whose decisions follow the outcome: it
## confirms the five attributes most correlated with `y` and rejects the
## rest. What the real engine keeps on these noise spectra is down to chance
## (on the first draw at seed 52 it rejects every attribute, so the step
## keeps every column), and the lifecycle tests should not rest on it. Under
## the stand-in every prep selects, and other rows select other columns, so
## a selection carried over from an earlier prep shows. The real engine runs
## in test-step-select-boruta.R and in the round trip above.
mock_boruta_by_y <- function(x, y, ...) {

  r    <- abs(stats::cor(x, y))[, 1]
  keep <- names(sort(r, decreasing = TRUE))[1:5]

  decision <- factor(ifelse(colnames(x) %in% keep, "Confirmed", "Rejected"),
                     levels = c("Tentative", "Confirmed", "Rejected"))
  names(decision) <- colnames(x)

  structure(list(finalDecision = decision), class = "Boruta")

}

## The step's engine for the lifecycle tests: the stand-in for Boruta, the
## real one for every other step. Local to `env`.
local_step_engine <- function(step, env = parent.frame()) {

  if (step == "boruta") {
    local_mocked_bindings(Boruta = mock_boruta_by_y, .package = "Boruta",
                          .env = env)
  }

  invisible(NULL)

}

## Fixtures: the prep and the fit the lifecycle tests read, built once per
## step (helper-memo.R). The prep is the step's recipe on step_data() drawn
## at seed 52, prepped at seed 1; the fit is a linear model through the
## recipe on 80 rows drawn at seed 52, fitted at seed 1, with the 10 rows
## drawn after them to predict. For CARS each takes most of a second.
build_step_prepped <- function(step) {

  local_step_engine(step)

  set.seed(52)
  d   <- step_data()
  rec <- step_recipe(step, d)

  ## A fixture's build must be quiet.
  set.seed(1)
  prepped <- suppressMessages(recipes::prep(rec, training = d))

  list(data = d, rec = rec, prepped = prepped)

}

step_prepped <- function(step) memo_fixture("step_prepped", build_step_prepped, step = step)

build_step_fitted <- function(step) {

  local_step_engine(step)

  set.seed(52)
  train <- step_data(n = 80)
  new   <- step_data(n = 10)

  wf <- workflows::workflow(step_recipe(step, train), parsnip::linear_reg())

  set.seed(1)
  fitted <- suppressMessages(parsnip::fit(wf, data = train))

  list(new = new, fitted = fitted)

}

step_fitted <- function(step) memo_fixture("step_fitted", build_step_fitted, step = step)

describe("custom steps keep their selectors through prep (#52)", {

  steps <- c("transform", "correlation", "boruta", "cars")

  skip_if_step_unavailable <- function(step) {

    if (step == "boruta") skip_if_not_installed("Boruta")
    if (step == "cars")   skip_if_not_installed("pls")

  }

  for (step in steps) {

    it(paste0(step, ": a trained recipe re-preps with fresh = TRUE"), {

      skip_if_step_unavailable(step)

      ## Prepped on d1, the first draw at seed 52
      trained <- step_prepped(step)$prepped
      local_step_engine(step)

      set.seed(52)
      d1 <- step_data()
      d2 <- step_data()

      rec <- step_recipe(step, d1)

      ## Re-prepped on other rows, the recipe has to land exactly where a
      ## first prep on those rows does: selectors re-resolved, state
      ## re-estimated, nothing carried over from d1.
      set.seed(2)
      refreshed <- recipes::prep(trained, training = d2, fresh = TRUE)

      set.seed(2)
      direct <- recipes::prep(rec, training = d2)

      expect_identical(recipes::bake(refreshed, new_data = NULL),
                       recipes::bake(direct,    new_data = NULL))

    })

    it(paste0(step, ": terms survive prep and columns hold the resolved names"), {

      skip_if_step_unavailable(step)

      fx   <- step_prepped(step)
      rec  <- fx$rec
      last <- length(rec$steps)

      untrained <- rec$steps[[last]]

      expect_true(rlang::is_quosures(untrained$terms))
      expect_null(untrained$columns)

      trained <- fx$prepped$steps[[last]]

      expect_identical(trained$terms, untrained$terms)
      expect_type(trained$columns, "character")
      expect_named(trained$columns, unname(trained$columns))

      pattern <- if (step == "transform") "^wn_" else "^spec[0-9]+$"
      expect_gt(length(trained$columns), 0)
      expect_true(all(grepl(pattern, trained$columns)))

    })

    it(paste0(step, ": prints untrained and trained"), {

      skip_if_step_unavailable(step)

      fx      <- step_prepped(step)
      rec     <- fx$rec
      prepped <- fx$prepped
      last    <- length(rec$steps)

      untrained_says <- if (step == "transform") "Spectral transformation" else "not yet trained"
      trained_says   <- if (step == "transform") "Spectral transformation" else "retained"

      expect_output(print(rec$steps[[last]]),     untrained_says)
      expect_output(print(prepped$steps[[last]]), trained_says)

      ## And inside the recipe's own print method, which calls the step's.
      expect_no_error(suppressMessages(utils::capture.output(print(rec))))
      expect_no_error(suppressMessages(utils::capture.output(print(prepped))))

    })

    it(paste0(step, ": a butchered workflow still predicts"), {

      skip_if_step_unavailable(step)

      fx       <- step_fitted(step)
      fitted   <- fx$fitted
      new      <- fx$new
      expected <- predict(fitted, new_data = new)

      butchered <- butcher::butcher(fitted)

      ## The premise: butcher really did cut the selectors loose. The
      ## transform step's selector names a local vector that its environment
      ## held before butchering and does not hold after.
      q_before <- workflows::extract_recipe(fitted)$steps[[1]]$terms[[1]]
      q_after  <- workflows::extract_recipe(butchered)$steps[[1]]$terms[[1]]

      expect_true(exists("wn_cols", envir = rlang::quo_get_env(q_before),
                         inherits = FALSE))
      expect_false(exists("wn_cols", envir = rlang::quo_get_env(q_after),
                          inherits = FALSE))

      expect_equal(predict(butchered, new_data = new), expected)

    })

  }

  it("boruta: the stand-in selects by the outcome, so a carried-over selection would show", {

    skip_if_step_unavailable("boruta")

    trained <- step_prepped("boruta")$prepped
    local_step_engine("boruta")

    set.seed(52)
    d1 <- step_data()
    d2 <- step_data()

    direct <- recipes::prep(step_recipe("boruta", d1), training = d2)

    on_d1 <- trained$steps[[2]]$selected_vars
    on_d2 <- direct$steps[[2]]$selected_vars

    ## A selection, not every column, and a different one on other rows
    expect_lt(length(on_d1), length(trained$steps[[2]]$columns))
    expect_false(setequal(on_d1, on_d2))

  })

  it("a recipe build_recipe() made, literal selector and all, re-preps with fresh = TRUE", {

    ## build_recipe() gives the transform step its columns as a literal name
    ## vector. That quosure has to survive prep, as the #52 contract requires
    ## of `terms`, and resolve again on a fresh re-prep to the same columns.
    set.seed(52)
    td <- make_test_data(n = 40, n_wn = 60)

    for (fs in c("none", "pca", "correlation")) {

      rec <- build_recipe(make_config_row(preprocessing = "snv_deriv1",
                                          feature_selection = fs),
                          td$data, td$role_map)

      prepped <- recipes::prep(rec, training = td$data)
      again   <- recipes::prep(prepped, training = td$data, fresh = TRUE)

      expect_identical(prepped$steps[[1]]$terms, rec$steps[[1]]$terms, label = fs)
      expect_identical(again$steps[[1]]$columns, prepped$steps[[1]]$columns, label = fs)
      expect_identical(recipes::bake(again, new_data = NULL),
                       recipes::bake(prepped, new_data = NULL), label = fs)

    }

  })

})


## =========================================================================
## Recipe settings: configure()'s sg_window and pca_threshold reach the steps
## =========================================================================
##
## Before #62 build_recipe() hardcoded both: step_transform_spectra() ran its
## own default window of 9 and step_pca() a threshold of 0.995, whatever
## configure() recorded. The settings are now arguments, threaded from
## config$recipe, with the old values as defaults.

describe("build_recipe() recipe settings (#62)", {

  methods <- c("raw", "sg", "snv", "deriv1", "deriv2", "snv_deriv1", "snv_deriv2")

  it("passes sg_window to the transform step: a window of 11 leaves p - 10 columns", {

    td <- make_test_data(n = 20, n_wn = 40)

    for (pp in methods) {

      config <- make_config_row(preprocessing = pp)
      rec    <- build_recipe(config, td$data, td$role_map, sg_window = 11L)

      expect_identical(rec$steps[[1]]$window_size, 11L, label = pp)

      baked <- recipes::bake(recipes::prep(rec), new_data = NULL)

      expect_equal(sum(grepl("^spec[0-9]+$", names(baked))), 40 - 10, label = pp)

    }

  })

  it("passes pca_threshold to step_pca, where it sets the component count", {

    set.seed(62)
    td     <- make_test_data(n = 40, n_wn = 40)
    config <- make_config_row(preprocessing = "snv", feature_selection = "pca")

    n_components <- function(threshold) {

      rec <- build_recipe(config, td$data, td$role_map, pca_threshold = threshold)
      pca <- rec$steps[[which(vapply(rec$steps, inherits, logical(1), "step_pca"))]]

      expect_identical(pca$threshold, threshold)

      sum(grepl("^PC", names(recipes::bake(recipes::prep(rec), new_data = NULL))))

    }

    ## Noise spectra spread their variance over many components, so a lower
    ## threshold keeps strictly fewer.
    expect_lt(n_components(0.5), n_components(0.995))

  })

  it("builds, at its defaults, the recipe the hardcoded values built", {

    ## The reference is the call build_recipe() made before the settings were
    ## arguments: step_transform_spectra() with no window_size, so the step's
    ## own default of 9, and step_pca() at 0.995. The baked output must be
    ## identical, so the default behaviour did not move.
    td <- make_test_data(n = 40, n_wn = 40)
    wn <- td$role_map$variable[td$role_map$role == "predictor"]

    for (pp in c("raw", "snv", "deriv2")) {

      for (fs in c("none", "pca")) {

        reference <- recipes::recipe(SOC ~ ., data = td$data) |>
          recipes::update_role(sample_id, new_role = "id") |>
          step_transform_spectra(dplyr::all_of(wn), preprocessing = pp)

        if (fs == "pca") {

          reference <- reference |>
            recipes::step_pca(select_generated_spectra(), threshold = 0.995,
                              options = list(scale. = TRUE, center = TRUE))

        }

        built <- build_recipe(make_config_row(preprocessing = pp, feature_selection = fs),
                              td$data, td$role_map)

        expect_identical(recipes::bake(recipes::prep(built), new_data = NULL),
                         recipes::bake(recipes::prep(reference), new_data = NULL),
                         label = paste(pp, fs))

      }

    }

  })

})


## =========================================================================
## tune reads the recipe without tidyselect's all_of() deprecation
## =========================================================================
##
## evaluate_single_config() and fit_single_config() call
## workflows::extract_parameter_set_dials(), which reaches every step argument
## through recipes:::find_tune_id(). That evaluates the selector quosures
## outside a selecting context, and the transform step's selector used to be
## dplyr::all_of(predictor_cols), so every config raised "Using `all_of()`
## outside of a selecting function" (about 26 warnings in the suite). The
## lifecycle verbosity is forced so the check does not depend on whether
## lifecycle has already warned once this session.

describe("build_recipe() under tune's parameter extraction", {

  it("raises no warning for any feature selection", {

    rlang::local_options(lifecycle_verbosity = "warning")

    td   <- make_test_data(n = 20, n_wn = 30)
    spec <- define_model_spec("rf")

    for (fs in c("none", "pca", "correlation", "boruta", "cars")) {

      rec <- build_recipe(make_config_row(preprocessing = "deriv1",
                                          feature_selection = fs),
                          td$data, td$role_map)

      wf <- workflows::workflow() |>
        workflows::add_recipe(rec) |>
        workflows::add_model(spec)

      expect_no_warning(workflows::extract_parameter_set_dials(wf),
                        message = "outside of a selecting function")

    }

  })

  it("still selects exactly the spectral columns, leaving a meta column alone", {

    td  <- make_test_data(n = 20, n_wn = 30, meta = "site")
    rec <- build_recipe(make_config_row(), td$data, td$role_map)

    prepped <- recipes::prep(rec)
    wn      <- td$role_map$variable[td$role_map$role == "predictor"]

    expect_identical(unname(prepped$steps[[1]]$columns), wn)
    expect_true("site" %in% names(recipes::bake(prepped, new_data = NULL)))

  })

})


## =========================================================================
## The one-recipe rule: only the selection steps' warnings are muffled
## =========================================================================

describe("quiet_selection_warnings()", {

  it("muffles the warnings a selection step raises, and lets every other warning through", {

    expect_no_warning(quiet_selection_warnings(
      warn_in_unit("substitution", "A step kept every band.", step = "step_select_cars")
    ))

    expect_warning(quiet_selection_warnings(warn_in_unit("quality", "Not a step's.")),
                   "Not a step's.", class = "horizons_warning_quality")
    expect_warning(quiet_selection_warnings(warning("a foreign warning")), "a foreign warning")
    expect_error(quiet_selection_warnings(stop("an error")), "an error")

    expect_identical(quiet_selection_warnings(1 + 1), 2)

  })

})


## =========================================================================
## cut_pca_rotation(): only the components a member uses
## =========================================================================

describe("cut_pca_rotation()", {

  ## A small fitted workflow with a PCA step that keeps `num_comp` of 6
  ## components
  pca_workflow <- function(num_comp = 2) {

    set.seed(3)
    df <- as.data.frame(matrix(rnorm(30 * 6), ncol = 6))
    df$y <- rowSums(df[, 1:2]) + rnorm(30, sd = 0.1)

    rec <- recipes::recipe(y ~ ., data = df) |>
      recipes::step_pca(recipes::all_predictors(), num_comp = num_comp)

    wf <- workflows::workflow() |>
      workflows::add_recipe(rec) |>
      workflows::add_model(parsnip::linear_reg())

    list(fitted = parsnip::fit(wf, data = df), data = df)

  }

  it("cuts the rotation the trained recipe holds and bakes the same numbers", {

    pw   <- pca_workflow()
    full <- workflows::extract_recipe(pw$fitted, estimated = TRUE)
    cut  <- cut_pca_rotation(pw$fitted)
    seen <- workflows::extract_recipe(cut, estimated = TRUE)

    expect_identical(ncol(full$steps[[1]]$res$rotation), 6L)
    expect_identical(ncol(seen$steps[[1]]$res$rotation), 2L)
    expect_identical(recipes::bake(seen, pw$data), recipes::bake(full, pw$data))
    expect_identical(stats::predict(cut, pw$data), stats::predict(pw$fitted, pw$data))

  })

  it("cuts to a one-column rotation when the step keeps one component", {

    pw   <- pca_workflow(num_comp = 1)
    full <- workflows::extract_recipe(pw$fitted, estimated = TRUE)
    cut  <- NULL

    expect_no_error(cut <- cut_pca_rotation(pw$fitted))

    seen <- workflows::extract_recipe(cut, estimated = TRUE)
    expect_identical(dim(seen$steps[[1]]$res$rotation), c(6L, 1L))
    expect_identical(recipes::bake(seen, pw$data), recipes::bake(full, pw$data))

  })

  it("leaves a workflow without a PCA step as it is", {

    pw  <- pca_workflow()
    rec <- recipes::recipe(y ~ ., data = pw$data)
    wf  <- parsnip::fit(workflows::add_model(workflows::add_recipe(workflows::workflow(), rec),
                                             parsnip::linear_reg()), data = pw$data)

    expect_identical(cut_pca_rotation(wf), wf)

  })

  it("raises an internal error when the read-back does not see the cut", {

    pw    <- pca_workflow()
    uncut <- workflows::extract_recipe(pw$fitted, estimated = TRUE)

    ## A workflows release that keeps the trained recipe somewhere else
    local_mocked_bindings(extract_recipe = function(x, ...) uncut, .package = "workflows")

    expect_error(cut_pca_rotation(pw$fitted), "does not show its PCA rotation cut",
                 class = "horizons_error_internal")

  })

})
