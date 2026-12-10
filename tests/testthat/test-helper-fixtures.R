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
## group are tested on, so it is held to the shape it is asked for, to
## effects no seed can cancel, and to a within-site signal every
## preprocessing method keeps.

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
