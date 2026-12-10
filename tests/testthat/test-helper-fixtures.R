## ---------------------------------------------------------------------------
## Tests: synthetic spectra with signal (helper-fixtures.R)
## ---------------------------------------------------------------------------
## make_signal_spectra() is what gives the models the suite fits something to
## find, so it is held to an outcome every preprocessing method keeps: put
## its signal back where a step trims it, or take away what SNV needs, and
## this fails.

describe("make_signal_spectra()", {

  ## The least-squares R² of the outcome on one method's columns at the
  ## default window, the columns a configuration's model is given
  kept_rsq <- function(d, preprocessing) {
    z <- transform_spectra_matrix(d$spectra, preprocessing, window_size = DEFAULT_SG_WINDOW)
    summary(stats::lm(d$outcome ~ z))$r.squared
  }

  it("carries its outcome through every preprocessing method at the fixtures' width and window", {

    for (n in c(40, 60, 200)) {

      d <- withr::with_seed(42, make_signal_spectra(n))

      for (method in VALID_PREPROCESSING) {
        expect_gt(kept_rsq(d, method), 0.6, label = sprintf("R² on %s's columns at %d rows", method, n))
      }

    }

  })

  it("gives an outcome inside the default outcome_range at every size the fixtures use", {

    for (n in c(40, 60, 200)) {

      y <- withr::with_seed(42, make_signal_spectra(n))$outcome

      expect_true(all(y > 0.6 & y < 3.4), label = sprintf("the outcome at %d rows within (0.6, 3.4)", n))
      expect_true(all(y >= DEFAULT_OUTCOME_RANGE[1] & y <= DEFAULT_OUTCOME_RANGE[2]))

    }

  })

  it("names its bands on the fixtures' wavenumber axis, one spectrum per outcome", {

    d <- withr::with_seed(1, make_signal_spectra(7, n_wn = 12))

    expect_identical(dim(d$spectra), c(7L, 12L))
    expect_identical(colnames(d$spectra), paste0("wn_", seq(4000, by = -2, length.out = 12)))
    expect_length(d$outcome, 7L)

  })

})


## ---------------------------------------------------------------------------
## Tests: grouped spectra (helper-fixtures.R)
## ---------------------------------------------------------------------------
## make_grouped_spectra() is the fixture grouped resampling and evaluation by
## group are tested on, so it is held to its promise, a random split scoring
## better than one that keeps sites whole, and to what the promise rests on:
## the shape it is asked for, effects no seed can cancel, and a within-site
## signal every preprocessing method keeps.

describe("make_grouped_spectra()", {

  default_sizes <- c(5, 6, 6, 7, 8, 8, 9, 10, 11, 12, 16, 24)

  ## The least-squares R² of the within-site signal on one method's columns
  ## at the default window
  within_rsq <- function(d, preprocessing) {
    z <- transform_spectra_matrix(d$spectra, preprocessing, window_size = DEFAULT_SG_WINDOW)
    summary(stats::lm(d$within ~ z))$r.squared
  }

  ## How many regions each site's rows fall in
  regions_per_site <- function(d) tapply(d$region, d$site, function(r) length(unique(r)))

  ## One draw of the fixture and four resample sets on it, from rsample
  ## alone, so the gap does not depend on horizons' own resampling
  draw <- function(seed, lone) {
    withr::with_seed(seed, {
      d     <- make_grouped_spectra(lone_site = lone)
      frame <- data.frame(row = seq_along(d$outcome), site = d$site, region = d$region)
      list(d = d,
           splits = list(random = rsample::vfold_cv(frame, v = 5),
                         site   = rsample::group_vfold_cv(frame, group = site, v = 5),
                         loso   = rsample::group_vfold_cv(frame, group = site),
                         region = rsample::group_vfold_cv(frame, group = region)))
    })
  }

  ## Whether any split of a resample set has a site on both sides
  splits_a_site <- function(resamples) {
    any(vapply(resamples$splits, function(s) {
      length(intersect(rsample::analysis(s)$site, rsample::assessment(s)$site)) > 0
    }, logical(1)))
  }

  ## The RMSE pooled over every held-out row of a resample set, fitting on
  ## the raw columns at the default window
  split_rmse <- function(d, resamples, model) {
    df  <- data.frame(y = d$outcome, transform_spectra_matrix(d$spectra, "raw", window_size = DEFAULT_SG_WINDOW))
    err <- unlist(lapply(resamples$splits, function(s) {
      train <- df[rsample::analysis(s)$row, ]
      test  <- df[rsample::assessment(s)$row, ]
      pred  <- if (model == "lm") {
        stats::predict(stats::lm(y ~ ., data = train), test)
      } else {
        stats::predict(ranger::ranger(y ~ ., data = train, num.trees = 200,
                                      num.threads = 1, seed = 1), test)$predictions
      }
      test$y - pred
    }))
    sqrt(mean(err^2))
  }

  ## The margin was measured on this generator over seeds 1 to 40, with and
  ## without the one-row site, for lm and ranger. The smallest gap of a
  ## grouped split over the random one was 0.340 RMSE (ranger, site-grouped
  ## five-fold), 0.100 above the margin of 0.24. With both effects set to
  ## zero the largest was 0.181 (lm, leave-region-out, the closest), 0.059
  ## below it. The random split's RMSE was at most 0.674 of the outcome's sd.
  it("scores a split that keeps sites whole worse than a random one, for a linear model and a forest", {

    for (lone in c(FALSE, TRUE)) {

      for (seed in 1:3) {

        x  <- draw(seed, lone)
        at <- sprintf("at seed %d (one-row site: %s)", seed, lone)

        ## The random folds split sites and the grouped ones keep them whole
        expect_true(splits_a_site(x$splits$random), label = paste("random folds splitting a site", at))
        for (scheme in c("site", "loso", "region")) {
          expect_false(splits_a_site(x$splits[[scheme]]), label = paste(scheme, "folds splitting a site", at))
        }

        for (model in c("lm", "ranger")) {

          rmse <- vapply(x$splits, split_rmse, numeric(1), d = x$d, model = model)

          expect_lt(rmse[["random"]] / stats::sd(x$d$outcome), 0.8,
                    label = sprintf("%s's random-split RMSE over the outcome's sd %s", model, at))
          for (scheme in c("site", "loso", "region")) {
            expect_gt(rmse[[scheme]] - rmse[["random"]], 0.24,
                      label = sprintf("%s's %s RMSE over its random-split RMSE %s", model, scheme, at))
          }

        }

      }

    }

  })

  ## The threshold was measured over seeds 1 to 20, with and without the
  ## one-row site, at this width and the default window: the smallest R²
  ## under any method was 0.82 (snv_deriv1), 0.22 above it.
  it("carries its within-site signal through every preprocessing method at its width and the default window", {

    for (lone in c(FALSE, TRUE)) {

      d <- withr::with_seed(42, make_grouped_spectra(lone_site = lone))

      for (method in VALID_PREPROCESSING) {
        expect_gt(within_rsq(d, method), 0.6,
                  label = sprintf("R² of the within-site signal on %s's columns (one-row site: %s)", method, lone))
      }

    }

  })

  it("has the shape it is asked for: sites in order and of the sizes asked, each in one region", {

    ## The defaults
    d <- withr::with_seed(1, make_grouped_spectra())
    n <- nrow(d$spectra)

    expect_length(d$site, n)
    expect_length(d$region, n)
    expect_length(d$outcome, n)
    expect_false(anyNA(d$site) || anyNA(d$region) || anyNA(d$outcome))

    expect_identical(rle(d$site)$values, sprintf("site_%02d", 1:12))
    expect_identical(rle(d$site)$lengths, as.integer(default_sizes))
    expect_true(all(regions_per_site(d) == 1))
    expect_false(any(table(d$site) == 1))

    expect_identical(dim(d$spectra), c(122L, 27L))
    expect_identical(colnames(d$spectra), paste0("wn_", seq(4000, by = -2, length.out = 27)))

    ## The default window keeps the peak's three bands, every region's band
    ## and every site's band
    expect_identical(ncol(transform_spectra_matrix(d$spectra, "raw", window_size = DEFAULT_SG_WINDOW)),
                     3L + 4L + 12L)

    ## With the one-row site, which shares its region with other sites
    d_lone <- withr::with_seed(1, make_grouped_spectra(lone_site = TRUE))
    single <- names(which(table(d_lone$site) == 1))

    expect_identical(dim(d_lone$spectra), c(123L, 28L))
    expect_length(single, 1L)
    expect_true(all(regions_per_site(d_lone) == 1))
    expect_gt(length(unique(d_lone$site[d_lone$region %in% d_lone$region[d_lone$site %in% single]])), 1L)

    ## Other sizes
    d_small <- withr::with_seed(1, make_grouped_spectra(site_sizes = c(3, 4, 5, 6), n_regions = 2))

    expect_identical(dim(d_small$spectra), c(18L, 17L))
    expect_identical(rle(d_small$site)$lengths, c(3L, 4L, 5L, 6L))
    expect_true(all(regions_per_site(d_small) == 1))

    ## An outcome inside (0.6, 7.4) by construction, and so inside the
    ## default outcome_range
    for (y in list(d$outcome, d_lone$outcome)) {
      expect_true(all(y > 0.6 & y < 7.4))
      expect_true(all(y >= DEFAULT_OUTCOME_RANGE[1] & y <= DEFAULT_OUTCOME_RANGE[2]))
    }

    ## An outcome made of its parts: the constant site_effect + region_effect
    ## (2 at the defaults), the within-site signal, and the site's and the
    ## region's shifts, so the within-site signal followed through every
    ## preprocessing method above is the outcome's
    for (x in list(d, d_lone)) {
      expect_equal(x$outcome, 2 + x$within + unname(x$site_effect[x$site] + x$region_effect[x$region]))
    }

  })

  it("gives every region a site above and a site below its level, at every seed", {

    for (lone in c(FALSE, TRUE)) {

      for (seed in 1:20) {

        d           <- withr::with_seed(seed, make_grouped_spectra(lone_site = lone))
        site_region <- d$region[match(names(d$site_effect), d$site)]
        at          <- sprintf("at seed %d (one-row site: %s)", seed, lone)

        expect_true(all(abs(d$site_effect) == 1),
                    label = paste("every site's effect of size site_effect", at))
        expect_true(all(tapply(d$site_effect, site_region, function(e) any(e > 0) && any(e < 0))),
                    label = paste("a site above and a site below in every region", at))
        expect_true(any(d$region_effect > 0) && any(d$region_effect < 0),
                    label = paste("regions above and below", at))

      }

    }

  })

})


## ---------------------------------------------------------------------------
## Tests: the grouped object ready for evaluate() (helper-fixtures.R)
## ---------------------------------------------------------------------------
## make_grouped_eval_object() is what evaluation by group runs on, so it is
## held to an object evaluate() accepts, with site and region carried as meta
## columns and never given to a model.

describe("make_grouped_eval_object()", {

  it("gives an object evaluate() accepts, with site and region carried and not modeled", {

    for (lone in c(FALSE, TRUE)) {

      obj   <- make_grouped_eval_object(lone_site = lone)
      roles <- obj$data$role_map
      at    <- sprintf("(one-row site: %s)", lone)

      expect_no_error(validate_horizons_data(obj))
      expect_identical(roles$role[match(c("site", "region"), roles$variable)], c("meta", "meta"),
                       label = paste("the roles of site and region", at))
      expect_type(obj$data$analysis$site, "character")
      expect_type(obj$data$analysis$region, "character")
      expect_identical(obj$data$n_predictors, if (lone) 28L else 27L,
                       label = paste("the predictor count", at))
      expect_identical(sum(table(obj$data$analysis$site) == 1), if (lone) 1L else 0L,
                       label = paste("the number of one-row sites", at))
      expect_identical(obj$config, make_eval_object()$config)

    }

    ## An object evaluate() refuses fails here, not as an error
    ev <- NULL
    expect_no_error(ev <- evaluate(make_grouped_eval_object(n_configs = 1), prune = FALSE, seed = 42))

    expect_identical(ev$evaluation$results$status, "success")
    expect_true(all(c("site", "region") %in% names(ev$data$analysis)))

  })

})
