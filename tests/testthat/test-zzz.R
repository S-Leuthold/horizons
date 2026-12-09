## ===========================================================================
## startup_message(): development builds say so and point at the release
## ===========================================================================

describe("startup_message()", {

  it("marks a development version and names the release install", {

    msg <- startup_message(package_version("0.10.0.9000"))

    expect_match(msg, "horizons 0.10.0.9000 (development version)", fixed = TRUE)
    expect_match(msg, "part way through the next release's changes, so for analysis install the latest release",
                 fixed = TRUE)
    expect_match(msg, 'remotes::install_github("S-Leuthold/horizons@main")', fixed = TRUE)
    expect_match(msg, "github.com/S-Leuthold/horizons/issues", fixed = TRUE)

  })

  it("keeps a release version short", {

    msg <- startup_message(package_version("0.11.0"))

    expect_match(msg, "^horizons 0.11.0\\. ")
    expect_no_match(msg, "development", fixed = TRUE)
    expect_no_match(msg, "@main", fixed = TRUE)

  })

  it("treats a fourth component below 9000 as a release", {

    expect_no_match(startup_message(package_version("0.11.0.1")), "development", fixed = TRUE)

  })

})


## ===========================================================================
## .onAttach(): the startup message, and the thread-control notice
## ===========================================================================

describe(".onAttach()", {

  it("announces the version, and says so when thread control is on", {

    withr::local_envvar(HORIZONS_THREAD_CONTROL = NA)

    msgs <- testthat::capture_messages(horizons:::.onAttach(NULL, "horizons"))

    expect_identical(msgs, paste0(startup_message(utils::packageVersion("horizons")), "\n"))

    withr::local_envvar(HORIZONS_THREAD_CONTROL = "TRUE")

    msgs <- testthat::capture_messages(horizons:::.onAttach(NULL, "horizons"))

    expect_length(msgs, 2L)
    expect_match(msgs[2], "thread control enabled via HORIZONS_THREAD_CONTROL", fixed = TRUE)

  })

})


## ===========================================================================
## .onLoad(): opt-in thread control, and the engines it loads
## ===========================================================================

describe(".onLoad()", {

  thread_vars <- c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")

  it("registers the pls engine for parsnip's pls() model, in regression", {

    ## Read what the load did: the registration is the plsr model's only one
    engines <- parsnip::show_engines("pls")
    expect_true(any(engines$engine == "pls" & engines$mode == "regression"))

  })

  it("sets one thread for workers when HORIZONS_THREAD_CONTROL is TRUE, and nothing otherwise", {

    ## A second engine's thread option, so a setting that names ranger's
    ## alone fails
    local_model_specs(list(xgboost = list(threads = list(option = "horizons.test.threads"))))

    withr::local_options(ranger.num.threads = NULL, horizons.test.threads = NULL)
    withr::local_envvar(HORIZONS_THREAD_CONTROL = "TRUE", OMP_NUM_THREADS = NA,
                        OPENBLAS_NUM_THREADS = NA, MKL_NUM_THREADS = NA)

    horizons:::.onLoad(NULL, "horizons")

    expect_identical(unname(Sys.getenv(thread_vars)), rep("1", 3))
    expect_identical(getOption("ranger.num.threads"), 1L)
    expect_identical(getOption("horizons.test.threads"), 1L)

    withr::local_envvar(HORIZONS_THREAD_CONTROL = NA, OMP_NUM_THREADS = NA,
                        OPENBLAS_NUM_THREADS = NA, MKL_NUM_THREADS = NA)
    options(ranger.num.threads = NULL, horizons.test.threads = NULL)

    horizons:::.onLoad(NULL, "horizons")

    expect_identical(unname(Sys.getenv(thread_vars, unset = NA)), rep(NA_character_, 3))
    expect_null(getOption("ranger.num.threads"))
    expect_null(getOption("horizons.test.threads"))

  })

  it("loads rules, so an installed horizons can fit a cubist config, and registers its engine's isolated twin", {

    ## load_all() loads every Import itself, so only an installed build
    ## shows a missing load
    skip_if_dev_package()
    skip_on_cran()
    skip_if_not_installed("callr")

    engines <- callr::r(function() {
      library(horizons)
      parsnip::show_engines("cubist_rules")$engine
    })

    ## rules' engine, and its isolated twin, which horizons registers from it
    expect_true(all(c("Cubist", "Cubist_isolated") %in% engines))

  })

})

describe("read_built()", {

  it("reads the Built stamp of an installed DESCRIPTION, NA when it has none", {

    dir <- withr::local_tempdir()

    writeLines(c("Package: horizons", "Version: 0.13.0", "Built: R 4.6.2; ; 2026-12-04 10:00:00 UTC; unix"),
               file.path(dir, "DESCRIPTION"))
    expect_identical(read_built(dir), "R 4.6.2; ; 2026-12-04 10:00:00 UTC; unix")

    writeLines(c("Package: horizons", "Version: 0.13.0"), file.path(dir, "DESCRIPTION"))
    expect_identical(read_built(dir), NA_character_)

  })

  it("reads NA, raising nothing, when the DESCRIPTION cannot be opened, as after the package is removed from its library (#308)", {

    dir <- withr::local_tempdir()

    expect_no_condition(built <- read_built(dir))
    expect_identical(built, NA_character_)

  })

})

