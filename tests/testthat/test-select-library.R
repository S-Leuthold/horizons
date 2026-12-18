# tests/testthat/test-select-library.R
# resolve_source(): the three forms of `library =`, and the registered path
# end to end against a miniature OSSL written to disk and served over
# file:// URLs, so nothing touches the network or the user's cache.

## The draws here run in this session: the tests replace functions inside the
## draw (the registry, the space's build, the search), which a process of its
## own would not see, and a process loads horizons for each draw. The draw's
## own process is tested with isolate = TRUE, in test-pipeline-select-training.R.
withr::local_options(horizons.isolate = FALSE)


## ---------------------------------------------------------------------------
## The three forms
## ---------------------------------------------------------------------------

test_that("a horizons_data passes through as the object form", {

  fx  <- select_fixture()
  res <- resolve_source(fx$pool)

  expect_identical(res$pool, fx$pool)
  expect_identical(res$record$form, "object")
  expect_null(res$record$name)

})

test_that("a saved horizons_data reads back through the path form", {

  fx   <- select_fixture()
  path <- withr::local_tempfile(fileext = ".qs2")
  qs2::qs_save(fx$pool, path)

  res <- resolve_source(path)

  expect_identical(res$record$form, "path")
  expect_equal(res$pool$data$analysis, fx$pool$data$analysis)

})

test_that("a file that is not a readable library is refused, saying which it is", {

  path <- withr::local_tempfile(fileext = ".qs2")
  qs2::qs_save(list(a = 1), path)

  err <- expect_error(resolve_source(path), class = "horizons_error_input", regexp = "not a horizons library")
  expect_match(conditionMessage(err), "a qs2 file holding a horizons_data", fixed = TRUE)

  ## A file qs2 cannot read at all is reported as unreadable, not as a
  ## library holding the reader's error, which is the parent
  unreadable <- withr::local_tempfile(fileext = ".qs2")
  writeLines("not a qs2 file", unreadable)

  err <- expect_error(resolve_source(unreadable), "Could not read", fixed = TRUE,
                      class = "horizons_error_input")
  expect_false(is.null(err$parent))

})


## ---------------------------------------------------------------------------
## Registered libraries
## ---------------------------------------------------------------------------

test_that("without consent a non-interactive session downloads nothing", {

  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = NULL)

  expect_error(suppressMessages(resolve_source("mini", ask = FALSE)),
               class = "horizons_error_consent", regexp = "horizons.library_download")

  ## Asked in an interactive session, a no or a dismissed prompt declines
  for (answer in list(FALSE, NA)) {

    local_mocked_bindings(askYesNo = function(...) answer, .package = "utils")

    expect_error(suppressMessages(resolve_source("mini", ask = TRUE)),
                 "Download of \"mini\" declined; nothing was written.", fixed = TRUE,
                 class = "horizons_error_consent")

  }

  expect_true(dir.exists(cache))
  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0L)

  ## A yes builds it
  local_mocked_bindings(askYesNo = function(...) TRUE, .package = "utils")
  res <- suppressMessages(resolve_source("mini", ask = TRUE, verbose = FALSE))
  expect_identical(res$record$form, "registered")
  expect_true(file.exists(file.path(cache, "mini_v0.qs2")))

})

test_that("the credit and the download's size are printed before any download", {

  entry <- make_mini_ossl(withr::local_tempdir())
  ## kssl's published source sizes, 436 MB together
  entry$sources$bytes <- c(420088016, 9597417, 6371319)
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = NULL)

  m <- expect_message(try(resolve_source("mini", ask = FALSE), silent = TRUE),
                      regexp = "Soil Spectroscopy for Global Good")

  expect_match(gsub("\\s+", " ", conditionMessage(m)),
               "horizons will download 436 MB of public source files", fixed = TRUE)

})

test_that("consent the option gives is said in the tree, silent under verbose = FALSE; a question asked always shows its notice", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  path  <- library_cache_path(entry)

  ## The option consents, so nothing is asked: the notice is tree lines like
  ## any other, printed under verbose and silent otherwise
  withr::local_options(horizons.library_download = TRUE)

  expect_silent(library_consent(entry, path, verbose = FALSE))

  expect_no_message(txt <- utils::capture.output(library_consent(entry, path, verbose = TRUE)))
  txt <- cli::ansi_strip(paste(txt, collapse = " "))
  expect_match(txt, "The \"mini\" library is not cached yet.", fixed = TRUE)
  expect_match(txt, "Soil Spectroscopy for Global Good", fixed = TRUE)
  expect_match(txt, "Please cite: Safanelli", fixed = TRUE)

  ## So a quiet first use builds the library without a word
  expect_silent(resolve_source("mini", verbose = FALSE))

  ## A question asked shows its notice whatever verbose is, and so does the
  ## refusal of a session that cannot ask
  withr::local_options(horizons.library_download = NULL)
  local_mocked_bindings(askYesNo = function(...) TRUE, .package = "utils")

  expect_message(library_consent(entry, path, ask = TRUE, verbose = FALSE),
                 "is not cached yet", fixed = TRUE)
  expect_message(
    expect_error(library_consent(entry, path, ask = FALSE, verbose = FALSE), class = "horizons_error_consent"),
    "is not cached yet", fixed = TRUE
  )

})

test_that("the download notice is one text: the tree says what the question says, on first use and on a rebuild", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  path  <- library_cache_path(entry)

  ## The words, without the tree's prefixes, the question's bullet or the
  ## message's wrapping
  words <- function(s) trimws(gsub("\\s+", " ", gsub("[\u251C\u2500\u2502]", " ", paste(cli::ansi_strip(s), collapse = " "))))

  for (rebuild in c(FALSE, TRUE)) {

    tree <- withr::with_options(list(horizons.library_download = TRUE),
                                utils::capture.output(library_consent(entry, path, rebuild = rebuild, verbose = TRUE)))

    m <- withr::with_options(list(horizons.library_download = NULL), expect_message(
      expect_error(library_consent(entry, path, ask = FALSE, rebuild = rebuild, verbose = FALSE),
                   class = "horizons_error_consent")
    ))
    asked <- sub("^\\S+\\s+", "", words(conditionMessage(m)))

    expect_identical(words(tree), asked)
    expect_match(asked, if (rebuild) "was built by an earlier version of horizons" else "is not cached yet", fixed = TRUE)
    ## A rebuild says what the build changed; a first use has nothing to compare
    expect_identical(grepl(entry$build_note, asked, fixed = TRUE), rebuild)
    expect_match(asked, paste0(entry$credit, " Please cite: ", entry$citation), fixed = TRUE)

  }

})

test_that("first use builds and caches; later uses read the cache", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)

  ## A cache directory that does not exist yet, two levels down
  cache <- file.path(withr::local_tempdir(), "a", "b")
  withr::local_options(horizons.library_download = TRUE, horizons.cache_dir = cache)

  ## Built quietly: the consent is a message, and nothing is printed
  expect_silent(res <- suppressMessages(resolve_source("mini", verbose = FALSE)))

  expect_true(file.exists(file.path(cache, "mini_v0.qs2")))
  ## The library and its default similarity space, and nothing left over
  files <- list.files(cache, all.files = TRUE, no.. = TRUE)
  expect_setequal(sub("space-[0-9a-f]+", "space-KEY", files), c("mini_v0.qs2", "mini_v0.space-KEY.qs2"))
  expect_identical(res$record$form, "registered")
  expect_identical(res$record$name, "mini")
  expect_identical(res$record$license, "CC-BY-4.0")

  ## The cache, not the network: a download now would fail.

  local_mocked_bindings(download_sources = function(...) stop("downloaded again"))
  again <- resolve_source("mini", verbose = FALSE)

  expect_equal(again$pool$data$analysis, res$pool$data$analysis)

  ## A cached read names the data and how to cite it; the miniature carries
  ## kssl's title and citation
  expect_output(resolve_source("mini", verbose = TRUE), paste0(
    "Library mini v0 (cached). ",
    "Data: USDA NRCS KSSL mid-infrared library, from the Open Soil Spectral Library v1.2. ",
    "Cite: Safanelli et al. 2025, CC-BY-4.0."), fixed = TRUE)

  ## The cached library records the files it was built from, where they came
  ## from and their checksums
  lib <- qs2::qs_read(file.path(cache, "mini_v0.qs2"))
  expect_s3_class(lib, "horizons_library")
  expect_named(lib$sources, c("file", "url", "bytes", "md5"))
  expect_identical(lib$sources$url, entry$sources$url)
  expect_identical(lib$sources$md5, entry$sources$md5)

  ## A cache file that holds another version of the library is refused, not read
  lib$record$version <- "v9"
  qs2::qs_save(lib, file.path(cache, "mini_v0.qs2"))

  expect_error(resolve_source("mini", verbose = FALSE),
               "is not \"mini\" v0", fixed = TRUE, class = "horizons_error_validation")

})

test_that("the recipe keeps every depth and filters dataset, instrument and completeness", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  pool <- suppressMessages(resolve_source("mini", verbose = FALSE))$pool
  a    <- pool$data$analysis
  rm   <- pool$data$role_map

  expect_setequal(a$sample_id, sprintf("id%02d", 1:8))
  expect_setequal(a$upper_depth_cm, c(0, 10, 20, 30, 45, 60, 0, 25))
  expect_identical(rm$role[rm$variable == "upper_depth_cm"], "meta")
  expect_setequal(rm$variable[rm$role == "response"], c("clay", "oc"))
  expect_length(grep("^wn_", names(a)), 51L)

})

test_that("kssl fetches OSSL v1.2's three tables from its public bucket, against their published sizes and MD5s", {

  ## Every other test here downloads the miniature release; this is the one
  ## that reads what the registered entry itself fetches and verifies
  files <- c("ossl_mir_L0_v1.2.csv.gz", "ossl_soillab_L1_v1.2.csv.gz", "ossl_soilsite_L0_v1.2.csv.gz")

  expect_identical(library_registry()$kssl$sources, data.frame(
    table = c("mir", "lab", "site"),
    file  = files,
    url   = paste0("https://storage.googleapis.com/soilspec4gg-public/", files),
    bytes = c(420088016, 9597417, 6371319),
    md5   = c("64f8cdfcc28d861f10b608671e4f0421",
              "e24b94605b0061add400cf3b617f1f18",
              "e8c640a9e7b6f15c2dec0a7d2e445716"),
    stringsAsFactors = FALSE
  ))

})

test_that("a source that fails its MD5 stops and caches nothing", {

  entry <- make_mini_ossl(withr::local_tempdir())
  entry$sources$md5[2] <- "00000000000000000000000000000000"
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  err <- expect_error(suppressMessages(resolve_source("mini", verbose = FALSE)),
                      class = "horizons_error_download", regexp = "checksum")
  expect_false(file.exists(file.path(cache, "mini_v0.qs2")))

  ## The lab table was the file checked, against the MD5 the entry publishes
  lab_md5 <- unname(tools::md5sum(sub("^file://", "", entry$sources$url[2])))
  expect_identical(err$body[["x"]],
                   paste0("MD5 ", lab_md5, ", expected 00000000000000000000000000000000."))

  ## That path is where the library would have gone, and the cache holds
  ## nothing at all: no library, no raw downloads
  expect_identical(library_cache_path(entry), file.path(cache, "mini_v0.qs2"))
  expect_true(dir.exists(cache))
  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0L)

})

test_that("a download that fails stops, classed, with its reason, and caches nothing", {

  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  ## The transport's own error, and a non-zero status without one
  fails <- list(
    list(download = function(...) stop("connection reset by peer"), why = "connection reset by peer"),
    list(download = function(...) 1L,                               why = "status 1")
  )

  ## The message names the cache as dirname() writes it, the parent of the
  ## download's directory: on Windows with forward slashes, the short name
  ## kept; elsewhere the cache's own path
  shown <- dirname(file.path(cache, "x"))

  for (f in fails) {

    local_mocked_bindings(download.file = f$download, .package = "utils")

    err <- expect_error(suppressMessages(resolve_source("mini", verbose = FALSE)),
                        "Could not download 'mir.csv.gz'", fixed = TRUE,
                        class = "horizons_error_download")
    expect_identical(err$body[["x"]], f$why)
    expect_match(gsub("\\s+", " ", conditionMessage(err)),
                 paste0("Check the connection, and that '", shown, "' is writable, then run the call again; nothing was cached."),
                 fixed = TRUE)

  }

  expect_true(dir.exists(cache))
  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0L)

})

test_that("downloads run under at least an hour's timeout, and the user's is restored", {

  ## The default 60 s cannot move OSSL's 400 MB MIR table
  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  ## The download records the timeout it ran under, then stops the build
  seen <- NULL
  local_mocked_bindings(download.file = function(...) {
    seen <<- getOption("timeout")
    stop("stopped after the first file")
  }, .package = "utils")

  for (case in list(c(user = 60, used = 3600), c(user = 7200, used = 7200))) {

    withr::local_options(timeout = case[["user"]])

    expect_error(suppressMessages(resolve_source("mini", verbose = FALSE)),
                 "stopped after the first file", fixed = TRUE,
                 class = "horizons_error_download")
    expect_identical(seen, case[["used"]])
    expect_identical(getOption("timeout"), case[["user"]])

  }

})

test_that("the cache is the user cache directory unless horizons.cache_dir names another", {

  withr::local_options(horizons.cache_dir = NULL)
  expect_identical(library_cache_dir(), tools::R_user_dir("horizons", which = "cache"))

  other <- withr::local_tempdir()
  withr::local_options(horizons.cache_dir = other)
  expect_identical(library_cache_dir(), other)

})

test_that("a cached library that no longer meets the object contract is built again, not refused", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  suppressMessages(resolve_source("mini", verbose = FALSE))

  ## As a library cached before the pool carried a log
  path <- library_cache_path(entry)
  lib  <- qs2::qs_read(path)
  lib$pool$log <- NULL
  qs2::qs_save(lib, path)

  collector <- log_open("select_training")
  rebuilt   <- suppressMessages(resolve_source("mini", verbose = FALSE, collector = collector))

  expect_no_error(validate_horizons_data(rebuilt$pool))
  expect_false(is.null(qs2::qs_read(path)$pool$log))
  expect_match(log_rows(collector)$message, "was built by an earlier version of horizons, so it was rebuilt", fixed = TRUE)

  ## As a library cached while a pool carried provenance
  lib <- qs2::qs_read(path)
  lib$pool$provenance <- list(spectra_source = "ossl", standardization = list(baseline = FALSE))
  qs2::qs_save(lib, path)

  rebuilt <- suppressMessages(resolve_source("mini", verbose = FALSE))

  expect_false("provenance" %in% names(rebuilt$pool))
  expect_false("provenance" %in% names(qs2::qs_read(path)$pool))

})

test_that("a cached library with no rows is built again, as one that fails the contract is, not refused", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  first <- suppressMessages(resolve_source("mini", verbose = FALSE))
  path  <- library_cache_path(entry)

  lib <- qs2::qs_read(path)
  lib$pool$data$analysis <- lib$pool$data$analysis[0, ]
  lib$pool$data$n_rows   <- 0L
  qs2::qs_save(lib, path)

  collector <- log_open("select_training")
  expect_no_error(rebuilt <- suppressMessages(resolve_source("mini", verbose = FALSE, collector = collector)))

  expect_identical(nrow(rebuilt$pool$data$analysis), nrow(first$pool$data$analysis))
  expect_identical(nrow(qs2::qs_read(path)$pool$data$analysis), nrow(first$pool$data$analysis))
  expect_match(log_rows(collector)$message, "was built by an earlier version of horizons, so it was rebuilt", fixed = TRUE)

})

test_that("a cached library from another build is built again, after asking why, with a note (#154)", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  first <- suppressMessages(resolve_source("mini", verbose = FALSE))
  path  <- library_cache_path(entry)

  expect_identical(first$record$build, 3L)
  expect_identical(nrow(first$pool$data$analysis), 8L)

  ## The issue's case: a release whose recipe keeps two rows, under the same
  ## name and version, and a raised build. The entry names its recipe, so
  ## the recipe it names is replaced
  newer       <- entry
  newer$build <- 4L
  real_build  <- build_ossl_library
  local_mocked_bindings(
    library_registry   = function() list(mini = newer),
    build_ossl_library = function(raw, entry, verbose = TRUE) {
      pool <- real_build(raw, entry, verbose = verbose)
      subset_rows(pool, pool$data$analysis$sample_id[1:2])
    }
  )

  collector <- log_open("select_training")

  ## The option consents, so the tree says why it is built again
  expect_output(
    rebuilt <- resolve_source("mini", verbose = TRUE, collector = collector),
    "The cached \"mini\" library was built by an earlier version of horizons, so it has to be built again.", fixed = TRUE
  )

  expect_identical(nrow(rebuilt$pool$data$analysis), 2L)
  expect_identical(rebuilt$record$build, 4L)
  expect_identical(qs2::qs_read(path)$record$build, 4L)
  expect_match(log_rows(collector)$message, "was built by an earlier version of horizons, so it was rebuilt", fixed = TRUE)

  ## A library cached before builds were recorded has none, and is built
  ## again too; consent governs as on first use
  lib <- qs2::qs_read(path)
  lib$record$build <- NULL
  qs2::qs_save(lib, path)
  withr::local_options(horizons.library_download = NULL)

  expect_error(suppressMessages(resolve_source("mini", ask = FALSE)), class = "horizons_error_consent")
  expect_null(qs2::qs_read(path)$record$build)

  withr::local_options(horizons.library_download = TRUE)
  again <- suppressMessages(resolve_source("mini", verbose = FALSE))
  expect_identical(again$record$build, 4L)

  ## And the next draw reads the current build, without building
  local_mocked_bindings(download_sources = function(...) stop("downloaded again"))
  expect_identical(nrow(resolve_source("mini", verbose = FALSE)$pool$data$analysis), 2L)

})

## A mini release whose `table` ("mir", "lab" or "site") has been through
## `edit`, a function of the table as a data frame, with the raw paths
## build_ossl_library() takes.
mini_release_with <- function(edit, table = "mir", env = parent.frame()) {

  dir   <- withr::local_tempdir(.local_envir = env)
  entry <- make_mini_ossl(dir)
  path  <- file.path(dir, paste0(table, ".csv.gz"))

  data.table::fwrite(edit(utils::read.csv(gzfile(path), check.names = FALSE)), path)

  list(entry = entry,
       raw   = c(mir  = file.path(dir, "mir.csv.gz"),
                 lab  = file.path(dir, "lab.csv.gz"),
                 site = file.path(dir, "site.csv.gz")))

}

test_that("a MIR table that is not on the entry's grid trips an internal check", {

  ## The files are MD5-verified against the entry, so only a release the
  ## entry does not pin can reach this
  rel <- mini_release_with(function(mir) mir[, names(mir) != "scan_mir.650_abs"])

  expect_error(build_ossl_library(rel$raw, rel$entry, verbose = FALSE),
               "The MIR table's grid is not 600 to 700 by 2 cm-1 (50 columns found)",
               fixed = TRUE, class = "horizons_error_internal")

})

test_that("a join that keeps no row trips an internal check rather than building an empty library", {

  ## A lab table whose ids match no spectrum
  rel <- mini_release_with(function(lab) {
    lab$id.layer_uuid_txt <- paste0("other-", lab$id.layer_uuid_txt)
    lab
  }, table = "lab")

  expect_error(build_ossl_library(rel$raw, rel$entry, verbose = FALSE),
               "No rows survive the filters and the join", fixed = TRUE,
               class = "horizons_error_internal")

})

test_that("the library's rows are in radix order of their ids, so a build is the same in every locale", {

  ## Every other id upper case, in all three tables, which a collation that
  ## folds case orders apart from radix
  upper_every_other <- function(x) ifelse(seq_along(x) %% 2 == 0, toupper(x), x)
  ids <- NULL

  dir   <- withr::local_tempdir()
  entry <- make_mini_ossl(dir)
  raw   <- c(mir  = file.path(dir, "mir.csv.gz"),
             lab  = file.path(dir, "lab.csv.gz"),
             site = file.path(dir, "site.csv.gz"))

  for (path in raw) {
    tab <- utils::read.csv(gzfile(path), check.names = FALSE)
    tab$id.layer_uuid_txt <- upper_every_other(tab$id.layer_uuid_txt)
    ids <- tab$id.layer_uuid_txt
    data.table::fwrite(tab, path)
  }

  suppressWarnings(withr::local_collate("en_US.UTF-8"))
  skip_if(identical(sort(ids), sort(ids, method = "radix")),
          "no locale here that collates case apart from radix order")

  pool <- build_ossl_library(raw, entry, verbose = FALSE)
  kept <- pool$data$analysis$sample_id

  expect_gt(length(kept), 1L)
  expect_identical(kept, sort(kept, method = "radix"))

})

test_that("a chunk of the MIR table read back out of order trips an internal check", {

  ## Spectra paired with the wrong lab rows would be silent, so the chunked
  ## read checks each chunk's ids against the first pass's
  rel  <- mini_release_with(identity)
  csv  <- decompress_gz(rel$raw[["mir"]])
  hdr  <- names(data.table::fread(csv, nrows = 0))
  full <- as.data.frame(data.table::fread(csv))
  spec <- grep("^scan_mir", hdr, value = TRUE)
  rows <- c(1L, 4L, 5L)

  real_chunk <- read_mir_chunk
  local_mocked_bindings(read_mir_chunk = function(...) {
    x <- real_chunk(...)
    x[rev(seq_len(nrow(x))), , drop = FALSE]
  })

  expect_error(read_mir_rows(csv, hdr, rows, full$id.layer_uuid_txt[rows], "id.layer_uuid_txt", spec),
               "did not read back in the order the first pass saw", fixed = TRUE,
               class = "horizons_error_internal")

})

test_that("the recipe maps every registered property from its own column, decompressing beside its sources", {

  ## A lab table carrying every property the registry maps, each column its
  ## own values, so a property read from the wrong column or dropped shows
  props <- library_registry()$kssl$properties
  vals  <- NULL

  rel <- mini_release_with(function(lab) {
    vals <<- withr::with_seed(4, stats::setNames(
      as.data.frame(matrix(round(stats::runif(nrow(lab) * nrow(props), 0, 50), 2), nrow(lab))),
      props$source))
    cbind(lab["id.layer_uuid_txt"], vals)
  }, table = "lab")
  lab_ids <- utils::read.csv(gzfile(rel$raw[["lab"]]))$id.layer_uuid_txt
  md5     <- tools::md5sum(rel$raw)

  pool <- build_ossl_library(rel$raw, rel$entry, verbose = FALSE)
  a    <- pool$data$analysis
  rm   <- pool$data$role_map

  expect_setequal(rm$variable[rm$role == "response"], props$property)

  for (i in seq_len(nrow(props))) {

    expect_equal(a[[props$property[i]]], vals[[props$source[i]]][match(a$sample_id, lab_ids)],
                 info = props$property[i])

  }

  ## The sources were decompressed beside the downloads, in the cache's raw
  ## directory rather than the session's temporary one, and each source is
  ## still there, unchanged: a build pointed at a directory of published
  ## files must not consume them
  expect_true(all(file.exists(sub("\\.gz$", "", rel$raw))))
  expect_identical(tools::md5sum(rel$raw), md5)

})


## ---------------------------------------------------------------------------
## The site columns
## ---------------------------------------------------------------------------

test_that("the build's ids, spectra, upper depth and responses are the fixture's, with the site columns beside them", {

  dir   <- withr::local_tempdir()
  entry <- make_mini_ossl(dir)
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  a <- suppressMessages(resolve_source("mini", verbose = FALSE))$pool$data$analysis

  ## The fixture's tables as written, read back as the build reads them:
  ## decompressed with base R, since fread() needs R.utils for a .gz
  read <- function(table) as.data.frame(data.table::fread(decompress_gz(file.path(dir, paste0(table, ".csv.gz")))))
  mir  <- read("mir")
  lab  <- read("lab")
  site <- read("site")

  ## The rows the recipe keeps (KSSL, the Vertex 70, a complete spectrum), in
  ## radix order of their ids
  kept <- mir$id.layer_uuid_txt[mir$dataset.code_ascii_txt == "KSSL.SSL" &
                                  mir$scan.mir.model.name_utf8_txt == "Bruker Vertex 70 with HTS-XT accessory" &
                                  stats::complete.cases(mir)]
  expect_identical(a$sample_id, sort(kept, method = "radix"))

  wn   <- as.integer(sub("^wn_", "", grep("^wn_", names(a), value = TRUE)))
  spec <- as.matrix(mir[match(a$sample_id, mir$id.layer_uuid_txt), sprintf("scan_mir.%d_abs", wn)])
  expect_identical(unname(as.matrix(a[, paste0("wn_", wn)])), unname(spec))

  expect_identical(a$upper_depth_cm,
                   as.numeric(site$layer.upper.depth_usda_cm[match(a$sample_id, site$id.layer_uuid_txt)]))
  expect_identical(a$clay, lab$clay.tot_usda.a334_w.pct[match(a$sample_id, lab$id.layer_uuid_txt)])
  expect_identical(a$oc, lab$oc_usda.c729_w.pct[match(a$sample_id, lab$id.layer_uuid_txt)])

  ## The site columns sit between the id and the spectra, in the registry's
  ## order, and nothing the registry does not name is kept
  expect_identical(names(a)[!grepl("^wn_", names(a))],
                   c("sample_id", entry$site$column, "clay", "oc"))

})

test_that("the recipe keeps every registered site column as meta, in its type, with empty text missing", {

  dir   <- withr::local_tempdir()
  entry <- make_mini_ossl(dir)
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  pool <- suppressMessages(resolve_source("mini", verbose = FALSE))$pool
  a    <- pool$data$analysis
  rm   <- pool$data$role_map
  st   <- entry$site

  expect_identical(rm$role[match(st$column, rm$variable)], rep("meta", nrow(st)))

  for (i in seq_len(nrow(st))) {

    expect_type(a[[st$column[i]]], c(numeric = "double", integer = "integer", character = "character")[[st$type[i]]])

  }

  ## The fixture's site table, row for row with the library: its numbers as
  ## fread() parses them, its text as written
  path <- file.path(dir, "site.csv.gz")
  n    <- as.data.frame(data.table::fread(decompress_gz(path)))
  n    <- n[match(a$sample_id, n$id.layer_uuid_txt), ]
  site <- utils::read.csv(gzfile(path), colClasses = "character", check.names = FALSE)
  s    <- site[match(a$sample_id, site$id.layer_uuid_txt), ]
  txt  <- function(x) ifelse(nzchar(x), x, NA_character_)
  look <- function(x, map) unname(map[match(x, names(map))])

  expect_identical(a$lower_depth_cm,   as.numeric(n$layer.lower.depth_usda_cm))
  expect_identical(a$longitude,        as.numeric(n$longitude.point_wgs84_dd))
  expect_identical(a$latitude,         as.numeric(n$latitude.point_wgs84_dd))
  expect_identical(a$county_longitude, as.numeric(n$longitude.county_wgs84_dd))
  expect_identical(a$county_latitude,  as.numeric(n$latitude.county_wgs84_dd))
  expect_identical(a$project,          txt(s$id.project_ascii_txt))
  expect_identical(a$layer_id,         s$id.layer_local_c)
  expect_true(anyNA(a$lower_depth_cm))
  expect_true(anyNA(a$longitude))

  ## Identifiers are text as published, leading zeros kept
  expect_identical(a$site_id, s$id.dataset.site_ascii_txt)
  expect_true("0421" %in% a$site_id)

  ## The year of the begin date
  expect_identical(a$observation_year, as.integer(substr(s$observation.date.begin_iso.8601_yyyy.mm.dd, 1, 4)))

  ## The categories read from the text; empty text and text no rule reads
  ## are missing
  expect_identical(a$soil_order, look(s$pedon.taxa_usda_txt, c(
    "Fine-loamy, mixed, superactive, mesic Typic Argiustolls" = "Mollisols",
    "Mixed, thermic Lamellic Ustipsamment"                    = "Entisols",
    "Very-fine, kaolinitic, isohyperthermic Typic Hapludox"   = "Oxisols")))
  expect_identical(a$great_group, look(s$pedon.taxa_usda_txt, c(
    "Fine-loamy, mixed, superactive, mesic Typic Argiustolls" = "Argiustolls",
    "Mixed, thermic Lamellic Ustipsamment"                    = "Ustipsamments",
    "Very-fine, kaolinitic, isohyperthermic Typic Hapludox"   = "Hapludox")))
  expect_identical(a$master_horizon, look(s$horizon.designation_usda_txt, c(
    A = "A", Ap = "A", "2Bt1" = "B", AB = "A", Oi = "O", Bw = "B")))
  expect_identical(a$texture_class, look(s$layer.texture_usda_txt, c(
    "Silt loam" = "silt loam", "Gravelly Sandy clay loam" = "sandy clay loam",
    "Very fine sandy loam" = "sandy loam", Clay = "clay")))

  ## The fixture holds each kind of text the rules leave missing
  expect_true(all(c("", "Coarse-silty, mixed, mesic") %in% s$pedon.taxa_usda_txt))
  expect_true(all(c("", "control sect") %in% s$horizon.designation_usda_txt))
  expect_true(all(c("", "Muck") %in% s$layer.texture_usda_txt))

})

test_that("a site column the release lacks is left out of the build, as a property the lab table lacks is", {

  dropped <- c("layer.lower.depth_usda_cm", "pedon.taxa_usda_txt")
  rel     <- mini_release_with(function(site) site[, !names(site) %in% dropped], table = "site")

  a <- build_ossl_library(rel$raw, rel$entry, verbose = FALSE)$data$analysis

  expect_false(any(c("lower_depth_cm", "soil_order", "great_group") %in% names(a)))
  expect_true(all(setdiff(rel$entry$site$column, c("lower_depth_cm", "soil_order", "great_group")) %in% names(a)))

  ## A site table holding only the ids builds a library with no site column,
  ## so no depth to restrict by
  rel <- mini_release_with(function(site) site["id.layer_uuid_txt"], table = "site")
  a   <- build_ossl_library(rel$raw, rel$entry, verbose = FALSE)$data$analysis

  expect_identical(names(a)[!grepl("^wn_", names(a))], c("sample_id", "clay", "oc"))
  expect_identical(nrow(a), 8L)

})

test_that("the derived site columns read OSSL's text by the published rules", {

  ## One great group of each order, in the classifications' forms: a family
  ## and subgroup, a subgroup alone, plural or singular
  tax <- c(
    "Fine, mixed, active, mesic Typic Hapludalfs"             = "Alfisols|Hapludalfs",
    "Ashy, glassy, frigid Typic Udivitrands"                  = "Andisols|Udivitrands",
    "Loamy, mixed, superactive, thermic Typic Haplargids"     = "Aridisols|Haplargids",
    "Loamy, mixed, hypergelic Typic Histoturbels"             = "Gelisols|Histoturbels",
    "Mixed, thermic Lamellic Ustipsamment"                    = "Entisols|Ustipsamments",
    "Fine-loamy, mixed, active, mesic Typic Dystrudepts"      = "Inceptisols|Dystrudepts",
    "Euic, frigid Typic Haplosaprists"                        = "Histosols|Haplosaprists",
    "Typic Argiustoll"                                        = "Mollisols|Argiustolls",
    "Sandy, isotic, frigid Typic Haplorthods"                 = "Spodosols|Haplorthods",
    "Very-fine, kaolinitic, isohyperthermic Typic Hapludox"   = "Oxisols|Hapludox",
    "Fine, kaolinitic, thermic Typic Paleudults"              = "Ultisols|Paleudults",
    "Fine, smectitic, thermic Typic Haplusterts"              = "Vertisols|Haplusterts",
    ## No great group: a family alone
    "Coarse-silty, mixed, mesic"                              = "NA|NA",
    "Mixed"                                                   = "NA|NA"
  )
  want <- strsplit(unname(tax), "|", fixed = TRUE)
  na   <- function(x) ifelse(x == "NA", NA_character_, x)

  expect_identical(soil_order_of(names(tax)),  na(vapply(want, `[`, "", 1L)))
  expect_identical(great_group_of(names(tax)), na(vapply(want, `[`, "", 2L)))
  expect_identical(soil_order_of(NA_character_), NA_character_)
  expect_identical(great_group_of(NA_character_), NA_character_)

  ## A great group is read only from a subgroup, two words or more after
  ## the last comma: a classification ending in a family class has none,
  ## though "frigid" ends in an Aridisol's element, and neither has a great
  ## group named alone
  no_group <- c("Frigid", "Isotic, frigid", "Coarse-loamy, mixed, superactive, frigid",
                "Fine-loamy, mixed, superactive, frigid", "Argiustolls")
  expect_identical(soil_order_of(no_group),  rep(NA_character_, 5))
  expect_identical(great_group_of(no_group), rep(NA_character_, 5))
  expect_identical(soil_order_of(c("frigid Typic Haplocryid", "Isotic, frigid Typic Haplocryids")),
                   c("Aridisols", "Aridisols"))

  ## The master horizon: discontinuity digits dropped, with the caret of
  ## human-transported material after them, a transitional horizon's first
  ## letter, anything else missing
  hz <- c("2Bt" = "B", AB = "A", Ap = "A", Oi = "O", E = "E", Cr = "C", R = "R", "3Bk2" = "B",
          "E/B" = "E", "^A" = "A", "^Au" = "A", "^C1" = "C", "2^C1" = "C",
          Ha = NA, "control sect" = NA, "^" = NA, "2(E/B)" = NA)
  expect_identical(master_horizon_of(names(hz)), unname(hz))
  expect_identical(master_horizon_of(NA_character_), NA_character_)

  ## The texture class: every USDA texture modifier and the sand sizes
  ## removed, then one of the twelve; a term used in lieu of texture, a range
  ## and a stratified texture have none
  tx <- c("Silt loam" = "silt loam", "Gravelly Sandy clay loam" = "sandy clay loam",
          "Very fine sandy loam" = "sandy loam", "Loamy fine sand" = "loamy sand",
          "Extremely cobbly Loam" = "loam", "Ashy Silt loam" = "silt loam",
          "Very gravelly Coarse sand" = "sand", "Medium gravelly Loam" = "loam",
          "Extremely paracobbly Clay loam" = "clay loam", "Parastony Loam" = "loam",
          "Very shelly Very fine sandy loam" = "sandy loam", "Highly organic Silt loam" = "silt loam",
          "Permanently frozen Silt loam" = "silt loam", "Diatomaceous Silt" = "silt",
          "Marly Silt loam" = "silt loam", "Coprogenous Silt" = "silt", "Cemented Loam" = "loam",
          "Woody Sandy loam" = "sandy loam", "Gravelly-artifactual Loam" = "loam",
          "Mucky* Fine sand" = "sand", "Cherty Silt loam" = "silt loam",
          "Mucky peat" = NA, "Muck" = NA, "Bedrock" = NA, "Slightly decomposed plant material" = NA,
          "Highly decomposed plant material" = NA, "Cemented material" = NA,
          "Silt loam to Loam" = NA, "Stratified Silt loam" = NA, "Stratified Sand to Loamy sand" = NA)
  expect_identical(texture_class_of(names(tx)), unname(tx))
  expect_identical(texture_class_of(tools::toTitleCase(TEXTURE_CLASSES)), TEXTURE_CLASSES)
  expect_identical(texture_class_of(NA_character_), NA_character_)

  ## The year of an ISO date written as text
  expect_identical(year_of(c("2004-01-01", "2022-12-31", "not a date", NA)), c(2004L, 2022L, NA, NA))

  ## Empty text is missing before any rule, and the type is the registry's
  expect_identical(site_value(c("A", "", " "), "character", "master_horizon"), c("A", NA, NA))
  expect_identical(site_value(c("KSSL: Sand Hills", ""), "character"), c("KSSL: Sand Hills", NA))
  expect_identical(site_value(c(10L, NA), "numeric"), c(10, NA))
  expect_identical(site_value(c("2004-01-01", ""), "integer", "year"), c(2004L, NA))
  expect_error(site_value("A", "character", "horizon"), class = "horizons_error_internal")
  expect_error(site_value("A", "logical"), class = "horizons_error_internal")

})

test_that("library_columns() names the id, the site columns and the properties with their types, from the entry alone", {

  entry <- library_registry()$kssl
  cols  <- library_columns(entry)

  expect_named(cols, c("column", "type", "unit", "kind", "derive"))
  expect_identical(cols$derive[match(c("soil_order", "great_group", "master_horizon", "texture_class",
                                       "observation_year", "sample_id", "oc"), cols$column)],
                   c("soil_order", "great_group", "master_horizon", "texture_class", "year", NA, NA))
  expect_identical(cols$column, c("sample_id", entry$site$column, entry$properties$property))
  expect_identical(cols$kind, c("id", rep("site", nrow(entry$site)), rep("property", nrow(entry$properties))))
  expect_false(anyDuplicated(cols$column) > 0L)

  expect_identical(entry$site$column, c(
    "upper_depth_cm", "lower_depth_cm", "longitude", "latitude", "county_longitude",
    "county_latitude", "soil_order", "great_group", "master_horizon", "texture_class",
    "observation_year", "project", "site_id", "layer_id"))

  type_of <- stats::setNames(cols$type, cols$column)
  expect_identical(unname(type_of[c("sample_id", "soil_order", "great_group", "master_horizon",
                                    "texture_class", "project", "site_id", "layer_id")]),
                   rep("character", 8))
  expect_identical(unname(type_of[c("upper_depth_cm", "lower_depth_cm", "longitude", "latitude",
                                    "county_longitude", "county_latitude")]),
                   rep("numeric", 6))
  expect_identical(unname(type_of["observation_year"]), "integer")
  expect_true(all(cols$type[cols$kind == "property"] == "numeric"))
  expect_identical(cols$unit[cols$column %in% c("upper_depth_cm", "lower_depth_cm")], c("cm", "cm"))

  ## The library built from an entry holds these columns, in these types,
  ## besides its spectra: the miniature's lab table maps clay and oc
  mini <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(mini)
  withr::local_options(horizons.library_download = TRUE)

  a     <- suppressMessages(resolve_source("mini", verbose = FALSE))$pool$data$analysis
  built <- names(a)[!grepl("^wn_", names(a))]
  mc    <- library_columns(mini)

  expect_identical(built, mc$column[mc$kind != "property" | mc$column %in% c("clay", "oc")])

  for (col in built) {

    expect_type(a[[col]], c(numeric = "double", integer = "integer", character = "character")[[type_of[[col]]]])

  }

})

test_that("a library cached at build 2 is built again at build 3, and the question and the log say why", {

  entry <- make_mini_ossl(withr::local_tempdir())
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  expect_identical(library_registry()$mini$build, 3L)

  suppressMessages(resolve_source("mini", verbose = FALSE))
  path <- library_cache_path(entry)

  as_build_2 <- function() {
    lib <- qs2::qs_read(path)
    lib$record$build <- 2L
    qs2::qs_save(lib, path)
  }

  words <- function(s) trimws(gsub("\\s+", " ", gsub("[\u251C\u2500\u2502]", " ", paste(cli::ansi_strip(s), collapse = " "))))

  ## Consented by the option: the tree says why, and so does the log
  as_build_2()
  collector <- log_open("select_training")
  tree <- utils::capture.output(suppressMessages(
    rebuilt <- resolve_source("mini", verbose = TRUE, collector = collector)
  ))

  expect_match(words(tree), paste("so it has to be built again.", entry$build_note), fixed = TRUE)
  expect_match(log_rows(collector)$message, paste("so it was rebuilt.", entry$build_note), fixed = TRUE)
  expect_identical(rebuilt$record$build, 3L)
  expect_true("soil_order" %in% names(rebuilt$pool$data$analysis))

  ## Asked in a session: the question says it before anything is downloaded
  as_build_2()
  withr::local_options(horizons.library_download = NULL)
  local_mocked_bindings(askYesNo = function(...) FALSE, .package = "utils")

  m <- expect_message(
    expect_error(resolve_source("mini", ask = TRUE, verbose = FALSE), class = "horizons_error_consent"),
    "has to be built again", fixed = TRUE)
  expect_match(words(conditionMessage(m)), entry$build_note, fixed = TRUE)
  expect_identical(qs2::qs_read(path)$record$build, 2L)

})

test_that("the cache file also resolves through the path form", {

  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)
  suppressMessages(resolve_source("mini", verbose = FALSE))

  res <- resolve_source(file.path(cache, "mini_v0.qs2"))

  expect_identical(res$record$form, "path")
  expect_identical(res$record$name, "mini")

})


## ---------------------------------------------------------------------------
## Through the verb
## ---------------------------------------------------------------------------

test_that("select_training() resolves a library name before anything else", {

  expect_error(select_training(select_fixture()$targets, "ksl"),
               class = "horizons_error_input", regexp = "not a registered library")

  ## Two names are refused as a library form, before R's own error for a
  ## condition of length two
  expect_error(select_training(select_fixture()$targets, c("kssl", "kssl")),
               class = "horizons_error_input", regexp = "a single name or path")

})

test_that("targets on kssl's native grid reach its first-use consent, which credits and cites the source", {

  ## The registered entry, not the miniature, in a cache that holds nothing:
  ## targets on 600 to 4000 cm-1 pass the checks made against its grid before
  ## the download, and the first use stops at consent, having said what it
  ## would download and whose data it is
  withr::local_options(horizons.cache_dir = withr::local_tempdir(),
                       horizons.library_download = NULL)
  ## A non-interactive run is refused without asking; an interactive one
  ## declines rather than prompting. Should consent ever pass by mistake, the
  ## download fails at once rather than fetching the 436 MB
  local_mocked_bindings(askYesNo = function(...) FALSE, .package = "utils")
  local_mocked_bindings(download_sources = function(...) stop("consent was passed: the download would start"))

  m <- expect_message(
    expect_error(select_training(select_fixture()$targets, "kssl", k = 5),
                 "\"kssl\"", fixed = TRUE, class = "horizons_error_consent"),
    "is not cached yet", fixed = TRUE)
  msg <- gsub("\\s+", " ", conditionMessage(m))

  expect_match(msg, "The \"kssl\" library is not cached yet.", fixed = TRUE)
  expect_match(msg, "horizons will download 436 MB of public source files", fixed = TRUE)

  ## The credit, as approved, and the citation with its license
  expect_match(msg, paste0(
    "horizons builds the kssl library from the Open Soil Spectral Library (OSSL v1.2). ",
    "This is only possible because of the hard work of the team at Soil Spectroscopy ",
    "for Global Good: Jos\u00e9 L. Safanelli, Tomislav Hengl, Leandro L. Parente, ",
    "Robert Minarik, Dellena E. Bloom, Katherine Todd-Brown, Asa Gholizadeh, ",
    "Wanderson de Sousa Mendes and Jonathan Sanderman. The KSSL spectra and lab data ",
    "were measured and shared by Rich Ferguson and the team at the USDA NRCS Kellogg ",
    "Soil Survey Laboratory."), fixed = TRUE)
  expect_match(msg, paste0(
    "Please cite: Safanelli, J.L., Hengl, T., Parente, L.L., Minarik, R., Bloom, D.E., ",
    "Todd-Brown, K., Gholizadeh, A., Mendes, W. de S., Sanderman, J. (2025). ",
    "Open Soil Spectral Library (OSSL): Building reproducible soil calibration ",
    "models through open development and community engagement. ",
    "PLOS ONE 20(1): e0296545. https://doi.org/10.1371/journal.pone.0296545 (CC-BY-4.0)."),
    fixed = TRUE)

})


## ---------------------------------------------------------------------------
## The depth lever
## ---------------------------------------------------------------------------

#' The select fixture's pool with an upper depth on every row: two thirds
#' topsoil, the rest deep, and a few with no recorded depth
#' @noRd
with_depth <- function(fx) {

  n     <- nrow(fx$pool$data$analysis)
  upper <- rep(c(0, 15, 60), length.out = n)
  upper[c(4, 5)] <- NA

  fx$pool$data$analysis$upper_depth_cm <- upper
  fx$pool$data$role_map <- rbind(fx$pool$data$role_map,
                                 tibble::tibble(variable = "upper_depth_cm", role = "meta"))
  fx

}

test_that("topsoil, the default, draws only rows under 30 cm and records it", {

  fx  <- with_depth(select_fixture())
  out <- select_training(fx$targets, fx$pool, k = 20L)

  upper <- fx$pool$data$analysis$upper_depth_cm
  top   <- fx$pool$data$analysis$sample_id[!is.na(upper) & upper < 30]

  expect_true(all(out$data$analysis$sample_id %in% top))
  expect_identical(out$selection$settings$depth, "topsoil")
  expect_identical(out$selection$depth, list(requested = "topsoil", recorded = TRUE))
  expect_identical(out$selection$eligible$rules,
                   tibble::tibble(source = "depth", rule = paste0("upper_depth_cm < ", SELECT_TOPSOIL_MAX_CM),
                                  n_pass = length(top)))
  expect_identical(out$selection$eligible$n_eligible, length(top))

})

test_that("depth = 'all' can draw deep rows", {

  fx  <- with_depth(select_fixture())
  out <- select_training(fx$targets, fx$pool, k = 60L, depth = "all")

  upper <- fx$pool$data$analysis$upper_depth_cm[match(out$data$analysis$sample_id,
                                                     fx$pool$data$analysis$sample_id)]

  expect_true(any(upper >= 30, na.rm = TRUE))
  expect_identical(out$selection$depth, list(requested = "all", recorded = TRUE))
  expect_identical(nrow(out$selection$eligible$rules), 0L)

})

test_that("a library with no depth column draws from every row and says so", {

  fx  <- select_fixture()
  out <- select_training(fx$targets, fx$pool, k = 20L)

  expect_false(out$selection$depth$recorded)
  expect_identical(nrow(out$selection$eligible$rules), 0L)
  expect_identical(out$selection$eligible$n_eligible, nrow(fx$pool$data$analysis))

  ## The record says which library the draw came from
  expect_identical(out$selection$library$form, "object")

})

test_that("global under topsoil returns the eligible rows, not the whole pool", {

  fx  <- with_depth(select_fixture())
  out <- select_training(fx$targets, fx$pool, k = 20L, scope = "global")

  expect_identical(nrow(out$data$analysis), out$selection$eligible$n_eligible)

})

test_that("depth rejects anything but topsoil or all", {

  fx <- select_fixture()

  expect_error(suppressMessages(capture.output(
    select_training(fx$targets, fx$pool, depth = "subsoil"))),
    class = "horizons_error_input", regexp = "depth")

})

test_that("the chunked MIR read returns the chosen rows whatever the chunk size", {

  entry <- make_mini_ossl(withr::local_tempdir())
  gz    <- sub("^file://", "", entry$sources$url[entry$sources$table == "mir"])
  csv   <- decompress_gz(gz)

  hdr  <- names(data.table::fread(csv, nrows = 0))
  full <- as.data.frame(data.table::fread(csv))
  spec <- grep("^scan_mir", hdr, value = TRUE)
  rows <- c(1L, 4L, 5L, 9L, 11L)

  for (chunk in c(1L, 2L, 3L, 5000L)) {

    got <- read_mir_rows(csv, hdr, rows, full$id.layer_uuid_txt[rows],
                         "id.layer_uuid_txt", spec, chunk = chunk)

    expect_equal(unname(got), unname(as.matrix(full[rows, spec])))

  }

})


## ---------------------------------------------------------------------------
## The window in cm-1
## ---------------------------------------------------------------------------

test_that("the default window is 11 points at 4 cm-1 and 21 at 2 cm-1", {

  expect_identical(window_to_points(SELECT_SG_WINDOW_CM, 4), 11L)
  expect_identical(window_to_points(SELECT_SG_WINDOW_CM, 2), 21L)

  ## Nearest odd count, ties up: 40 at 8 cm-1 is 2.5 half-widths, so 7
  expect_identical(window_to_points(40, 8), 7L)
  expect_identical(window_to_points(80, 8), 11L)

})

test_that("a window too narrow for the polynomial stops in cm-1 terms", {

  fx <- select_fixture()

  ## 2 cm-1 on the fixture pool's 4 cm-1 grid rounds to 1 point
  expect_error(select_training(fx$targets, fx$pool, k = 20L, window = 2),
               class = "horizons_error_input", regexp = "too few for a polynomial")
  expect_error(suppressMessages(capture.output(
    select_training(fx$targets, fx$pool, k = 20L, window = -1))),
    class = "horizons_error_input", regexp = "positive width")

})


## ---------------------------------------------------------------------------
## Review fixes (2026-09-30)
## ---------------------------------------------------------------------------

test_that("a horizons_library in memory passes through with its record", {

  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)
  suppressMessages(resolve_source("mini", verbose = FALSE))

  lib <- qs2::qs_read(file.path(cache, "mini_v0.qs2"))
  res <- resolve_source(lib)

  expect_identical(res$record$name, "mini")
  expect_identical(res$record$form, "object")
  expect_equal(res$pool$data$analysis, lib$pool$data$analysis)

})

#' The select fixture with one spectral family entirely subsoil
#' @noRd
with_family_depth <- function(fx, deep_family) {

  fam   <- fx$pool$data$analysis$family
  upper <- ifelse(fam == deep_family, 60, 0)

  fx$pool$data$analysis$upper_depth_cm <- upper
  fx$pool$data$role_map <- rbind(fx$pool$data$role_map,
                                 tibble::tibble(variable = "upper_depth_cm", role = "meta"))
  fx

}

test_that("resemblance is measured against the rows the draw can reach", {

  fx   <- select_fixture()
  deep <- fx$family_of_target[[1]]
  fx   <- with_family_depth(fx, deep)
  from_deep <- names(fx$family_of_target)[fx$family_of_target == deep]

  warned <- list()
  top <- withCallingHandlers(
    select_training(fx$targets, fx$pool, k = 20L),
    warning = function(w) {
      warned[[length(warned) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  all <- suppressWarnings(select_training(fx$targets, fx$pool, k = 20L, depth = "all"))

  ## The deep-family targets resemble rows topsoil cannot draw. Measured
  ## against the whole library none of them was named; against the drawable
  ## rows they are (all but a target that happens to sit near the other
  ## family, on this fixture).
  flagged <- intersect(top$selection$resemblance$beyond$target_id, from_deep)
  expect_gte(length(flagged), length(from_deep) - 1L)
  expect_true(all(top$selection$resemblance$beyond$target_id %in% from_deep))
  expect_length(intersect(all$selection$resemblance$beyond$target_id, from_deep), 0L)

  ## The warning says how many targets and names the first five
  beyond   <- top$selection$resemblance$beyond
  beyond_w <- Filter(function(w) grepl("beyond the pool", conditionMessage(w)), warned)

  expect_length(beyond_w, 1L)
  expect_s3_class(beyond_w[[1]], "horizons_warning_applicability")
  expect_identical(beyond_w[[1]]$log$ids[[1]], beyond$target_id)

  msg <- gsub("\\s+", " ", conditionMessage(beyond_w[[1]]))
  expect_match(msg, sprintf("%d targets sit beyond", nrow(beyond)), fixed = TRUE)
  for (id in utils::head(beyond$target_id, 5)) expect_match(msg, id, fixed = TRUE)

})

test_that("a k beyond the topsoil rows says depth = 'all' would reach more", {

  fx <- with_depth(select_fixture())

  expect_error(select_training(fx$targets, fx$pool, k = 250L, properties = "clay"),
               class = "horizons_error_input", regexp = "depth = \"all\"")

})


## ---------------------------------------------------------------------------
## Re-review fixes (2026-09-30)
## ---------------------------------------------------------------------------

test_that("the resemblance check is skipped, not failed, when too few rows can be drawn", {

  fx <- select_fixture(n_pool = 60)
  n  <- nrow(fx$pool$data$analysis)

  fx$pool$data$analysis$upper_depth_cm <- c(0, rep(60, n - 1L))
  fx$pool$data$role_map <- rbind(fx$pool$data$role_map,
                                 tibble::tibble(variable = "upper_depth_cm", role = "meta"))

  out <- suppressWarnings(select_training(fx$targets, fx$pool, k = 5L, scope = "global",
                                          properties = "clay"))

  ## The threshold is a number whether or not the check ran
  r <- out$selection$resemblance
  expect_identical(r$threshold, NA_real_)
  expect_identical(nrow(r$beyond), 0L)
  expect_identical(r$skipped, "only 1 row the draw can reach; the check needs 30")

  all <- suppressWarnings(select_training(fx$targets, fx$pool, k = 5L, depth = "all",
                                          properties = "clay"))
  expect_null(all$selection$resemblance$skipped)

})

test_that("a bad argument is reported before a registered library is fetched", {

  fx    <- select_fixture()
  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  ## Each case is one mistake, and its refusal must name the argument. A case
  ## may name its own targets; the rest draw for the fixture's targets. depth
  ## is reported even when the targets are wrong too.
  bad <- list(
    list(targets = "not data", args = list(depth = "subsoil"), regexp = "depth"),
    list(targets = "not data", args = list(), regexp = "`x`"),
    ## the verb's choices
    list(args = list(scope = "nope"), regexp = "`scope`"),
    list(args = list(space = "nope"), regexp = "`space`"),
    list(args = list(metric = "nope"), regexp = "`metric`"),
    list(args = list(k = 0), regexp = "`k`"),
    list(args = list(k = numeric(0)), regexp = "`k`"),
    list(args = list(k = TRUE), regexp = "`k`"),
    list(args = list(k = Inf), regexp = "`k`"),
    list(args = list(sdev_floor = FALSE), regexp = "`sdev_floor`"),
    list(args = list(clusters = 0), regexp = "`clusters`"),
    list(args = list(cluster_min = TRUE), regexp = "`cluster_min`"),
    ## the space's levers
    list(args = list(snv = "yes"), regexp = "`snv`"),
    list(args = list(derivative = NA), regexp = "`derivative`"),
    list(args = list(poly = -1), regexp = "`poly`"),
    list(args = list(derivative = 2, poly = 1), regexp = "at least `derivative`"),
    list(args = list(window = 1), regexp = "`window`"),
    list(args = list(window = c(40, 40)), regexp = "`window`"),
    list(args = list(mask = "bad"), regexp = "`mask`"),
    list(args = list(mask = c(2200, 2400)), regexp = "`mask`"),
    list(args = list(mask = rbind(c(2400, 2200))), regexp = "`mask`"),
    list(args = list(ncomp = -1), regexp = "`ncomp`"),
    list(args = list(ncomp = TRUE), regexp = "`ncomp`"),
    list(args = list(ncomp = NA_real_), regexp = "`ncomp`"),
    ## seed and PLS mistakes
    list(args = list(seed = 2^31), regexp = "`seed`"),
    list(args = list(space = "pls", properties = "clay"), regexp = "whole-number `ncomp`"),
    list(args = list(space = "pls", ncomp = 3L, properties = c("clay", "oc")),
         regexp = "one property")
  )

  for (case in bad) {

    targets <- if (is.null(case$targets)) fx$targets else case$targets
    args    <- case$args

    expect_error(suppressMessages(capture.output(
      do.call(select_training, c(list(targets, "mini"), args)))),
      class = "horizons_error_input", regexp = case$regexp, fixed = TRUE,
      info = paste(names(case$args), collapse = ", "))

  }

  ## The control object is checked before the library is fetched too
  expect_error(select_training(fx$targets, "mini", control = "yes"),
               class = "horizons_error_input", regexp = "control_horizons", fixed = TRUE)
  expect_error(select_training(fx$targets, "mini", control = control_horizons(allow_par = TRUE)),
               class = "horizons_error_input", regexp = "allow_par: evaluate(), fit(), ensemble()", fixed = TRUE)

  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0L)

})

test_that("properties, a named k and a PLS space's one property are checked against a registered library before it is fetched", {

  fx    <- select_fixture()
  entry <- make_mini_ossl(withr::local_tempdir())
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  ## The registry's property map names every response the library can hold,
  ## so each mistake is refused at the door, the library never resolved
  local_mocked_bindings(resolve_registered = function(...) stop("the library was resolved"))

  cases <- list(
    list(args    = list(properties = "caly"),
         finding = "`properties` not in the mini library's properties: \"caly\" (available: \"clay\", \"sand\""),
    list(args    = list(properties = 1),
         finding = "`properties` must be NULL or a character vector of property names"),
    list(args    = list(properties = character(0)),
         finding = "`properties` must be NULL or a character vector of property names"),
    list(args    = list(k = c(clay = 5, snad = 5), properties = c("clay", "sand")),
         finding = "A named `k` needs an entry for every property; missing \"sand\""),
    ## properties = NULL draws for every property the map names
    list(args    = list(k = c(clay = 5, oc = 5)),
         finding = "A named `k` needs an entry for every property; missing \"sand\", \"silt\""),
    list(args    = list(space = "pls", ncomp = 3L),
         finding = "`space = \"pls\"` selects against one property; name exactly one in `properties`")
  )

  for (case in cases) {

    err <- expect_error(do.call(select_training, c(list(fx$targets, "mini"), case$args)),
                        class = "horizons_error_input", inherit = FALSE)

    expect_length(err$findings, 1L)
    expect_match(err$findings, case$finding, fixed = TRUE, info = case$finding)

  }

  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0L)

})

test_that("a build clears what a killed build left, and only when it is old", {

  entry <- make_mini_ossl(withr::local_tempdir())
  dir   <- withr::local_tempdir()

  old_raw <- file.path(dir, ".raw-mini-v0-dead"); dir.create(old_raw)
  old_tmp <- file.path(dir, ".mini-dead.qs2.tmp"); file.create(old_tmp)
  new_raw <- file.path(dir, ".raw-mini-v0-live"); dir.create(new_raw)
  keep    <- file.path(dir, "mini_v0.qs2");        file.create(keep)

  day_ago <- Sys.time() - 3 * 24 * 3600
  Sys.setFileTime(c(old_raw, old_tmp, keep), day_ago)

  clear_stale_builds(entry, dir)

  expect_false(dir.exists(old_raw))
  expect_false(file.exists(old_tmp))
  expect_true(dir.exists(new_raw))
  expect_true(file.exists(keep))

  ## The temporary file a build writes the library through is one a later
  ## build clears, should the write be killed: named by the prefix a
  ## successful build writes under
  built_in <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  prefixes   <- character()
  real_write <- write_cache_file
  local_mocked_bindings(write_cache_file = function(value, path, tmp_prefix) {
    prefixes <<- c(prefixes, tmp_prefix)
    real_write(value, path, tmp_prefix)
  })

  suppressMessages(resolve_source("mini", verbose = FALSE))
  expect_gt(length(prefixes), 0L)

  left <- file.path(built_in, basename(tempfile(prefixes[1], fileext = ".qs2.tmp")))
  file.create(left)
  Sys.setFileTime(left, day_ago)

  clear_stale_builds(entry, built_in)
  expect_false(file.exists(left))

  ## The directory a build downloads into is one a later build clears: the
  ## download stops this build, and its directory is put back, old, as a
  ## killed build would leave it
  cache <- local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  raw_dir <- NULL
  local_mocked_bindings(download_sources = function(entry, dir, ...) {
    raw_dir <<- dir
    stop("killed during the download")
  })

  expect_error(suppressMessages(resolve_source("mini", verbose = FALSE)),
               "killed during the download", fixed = TRUE)
  expect_false(dir.exists(raw_dir))

  dir.create(raw_dir)
  Sys.setFileTime(raw_dir, day_ago)

  expect_identical(basename(clear_stale_builds(entry, cache)), basename(raw_dir))
  expect_false(dir.exists(raw_dir))

})

test_that("decompressing a source closes the connections it opened", {

  entry <- make_mini_ossl(withr::local_tempdir())
  gz    <- sub("^file://", "", entry$sources$url[entry$sources$table == "site"])

  open <- getAllConnections()
  csv  <- decompress_gz(gz)

  expect_identical(getAllConnections(), open)
  expect_identical(csv, sub("\\.gz$", "", gz))
  expect_true(file.exists(csv))

})


## ---------------------------------------------------------------------------
## Pre-merge fixes (2026-09-30)
## ---------------------------------------------------------------------------

test_that("a skipped resemblance check warns and never reports zero targets out", {

  fx <- select_fixture(n_pool = 60)
  n  <- nrow(fx$pool$data$analysis)
  fx$pool$data$analysis$upper_depth_cm <- c(rep(0, 20), rep(60, n - 20L))
  fx$pool$data$role_map <- rbind(fx$pool$data$role_map,
                                 tibble::tibble(variable = "upper_depth_cm", role = "meta"))

  expect_warning(
    printed <- capture.output(out <- select_training(fx$targets, fx$pool, k = 5L, properties = "clay",
                                                     control = control_horizons(verbose = TRUE))),
    "resemblance check did not run", class = "horizons_warning_skipped"
  )
  expect_identical(out$selection$resemblance$skipped,
                   "only 20 rows the draw can reach; the check needs 30")
  expect_true(any(grepl("not checked", printed)))
  expect_false(any(grepl("spread: 0", printed)))

})

test_that("a character depth column is refused rather than compared as text", {

  fx <- with_depth(select_fixture())
  fx$pool$data$analysis$upper_depth_cm <- as.character(fx$pool$data$analysis$upper_depth_cm)

  expect_error(select_training(fx$targets, fx$pool, k = 20L),
               class = "horizons_error_input", regexp = "must be numeric")
  expect_no_error(suppressWarnings(
    select_training(fx$targets, fx$pool, k = 20L, depth = "all")))

})

test_that("the window's point count does not flip with floating-point noise at a tie", {

  expect_identical(window_to_points(40, 8), window_to_points(40, 8 + 1e-12))
  expect_identical(window_to_points(40, 8), window_to_points(40, 8 - 1e-12))

})


## ---------------------------------------------------------------------------
## Options on a registered library: kssl()
## ---------------------------------------------------------------------------
## The miniature registered as "kssl" (local_mini_kssl()), so kssl() names
## it. The pool is read by sample_id, never by position.

#' A draw from the miniature, k = 5, its warnings muffled
#' @noRd
draw_kssl <- function(m, library, ...) {
  suppressWarnings(select_training(m$targets, library, k = 5L, ...))
}

#' Which of the pool's ids a condition on its columns keeps, NA dropped
#' @noRd
ids_where <- function(pool, keep) {
  a <- pool$data$analysis
  a$sample_id[!is.na(keep) & keep]
}

test_that("a filter's rows are never drawn, under every scope, and global returns the rows that pass", {

  m    <- local_mini_kssl()
  a    <- m$pool$data$analysis
  pass <- ids_where(m$pool, a$master_horizon == "A")

  ## Some rows fail, and some of those for a missing value
  expect_lt(length(pass), nrow(a))
  expect_true(anyNA(a$master_horizon))

  for (scope in c("batch", "cluster", "sample", "global")) {

    out <- draw_kssl(m, kssl(master_horizon == "A"), scope = scope, depth = "all")

    expect_true(all(out$data$analysis$sample_id %in% pass), info = scope)
    expect_true(all(out$selection$membership$pool_id %in% pass), info = scope)
    expect_identical(out$selection$eligible$n_eligible, length(pass), info = scope)

  }

  expect_setequal(out$data$analysis$sample_id, pass)

})

test_that("a filter leaves the similarity space and its cache as an unfiltered draw has them", {

  m <- local_mini_kssl()

  plain    <- draw_kssl(m, "kssl", properties = "clay")
  filtered <- draw_kssl(m, kssl(master_horizon == "A"), properties = "clay")

  ## The same cached space, read from the one file the build wrote
  expect_true(filtered$selection$search$cache$hit)
  expect_identical(filtered$selection$search$cache$key, plain$selection$search$cache$key)
  expect_identical(filtered$selection$search$cache$path, plain$selection$search$cache$path)
  expect_length(list.files(m$cache, pattern = "\\.space-", all.files = TRUE), 1L)
  expect_identical(filtered$selection$settings$ncomp_retained, plain$selection$settings$ncomp_retained)

  ## A row both drew is as far from its target in either: one space
  both <- merge(plain$selection$membership, filtered$selection$membership,
                by = c("target_id", "property", "pool_id"))
  expect_gt(nrow(both), 0L)
  expect_equal(both$distance.x, both$distance.y, tolerance = 1e-12)

})

test_that("a filter and depth combine, and a filter on upper_depth_cm under depth = 'all' draws what topsoil does", {

  m   <- local_mini_kssl()
  a   <- m$pool$data$analysis
  top <- !is.na(a$upper_depth_cm) & a$upper_depth_cm < 30
  isA <- !is.na(a$master_horizon) & a$master_horizon == "A"

  out <- draw_kssl(m, kssl(master_horizon == "A"), properties = "clay", scope = "global")

  expect_setequal(out$data$analysis$sample_id, a$sample_id[top & isA])

  ## Depth's record is what was asked and whether the library records it;
  ## every count, depth's among them, is the eligible record's, and a global
  ## draw returns the rows it says are eligible
  expect_identical(out$selection$depth, list(requested = "topsoil", recorded = TRUE))
  expect_identical(nrow(out$data$analysis), out$selection$eligible$n_eligible)
  expect_identical(out$selection$eligible$n_library, nrow(a))
  expect_identical(out$selection$eligible$n_eligible, sum(top & isA))
  expect_identical(out$selection$eligible$rules,
                   tibble::tibble(source = c("depth", "filter"),
                                  rule   = c("upper_depth_cm < 30", "master_horizon == \"A\""),
                                  n_pass = c(sum(top), sum(isA))))

  ## The filter saying what depth says draws what depth draws
  by_filter <- draw_kssl(m, kssl(upper_depth_cm < 30), depth = "all")
  by_depth  <- draw_kssl(m, "kssl")

  expect_identical(by_filter$data, by_depth$data)
  for (part in c("membership", "groups", "pool_sizes", "target_distances", "exclusions", "resemblance")) {
    expect_identical(by_filter$selection[[part]], by_depth$selection[[part]], info = part)
  }
  expect_identical(by_filter$selection$eligible$n_eligible, by_depth$selection$eligible$n_eligible)

})

test_that("a row where a filtered column is missing is not drawn, and is.na() keeps it", {

  m   <- local_mini_kssl()
  lat <- m$pool$data$analysis$latitude

  expect_true(anyNA(lat))

  north <- draw_kssl(m, kssl(latitude > 40), depth = "all", scope = "global")
  or_na <- draw_kssl(m, kssl(is.na(latitude) | latitude > 41), depth = "all", scope = "global")

  expect_setequal(north$data$analysis$sample_id, ids_where(m$pool, lat > 40))
  expect_setequal(or_na$data$analysis$sample_id, ids_where(m$pool, is.na(lat) | lat > 41))
  expect_true(all(is.na(or_na$data$analysis$latitude) | or_na$data$analysis$latitude > 41))

})

test_that("kssl() with no options returns what \"kssl\" returns, record and all", {

  m <- local_mini_kssl()

  by_name    <- draw_kssl(m, "kssl")
  by_options <- draw_kssl(m, kssl())

  same <- function(x) {
    x$selection$timestamp <- NULL
    x$log$time <- NULL
    x
  }

  expect_identical(same(by_options), same(by_name))

  ## The record says what was asked of the library: nothing
  expect_identical(by_name$selection$library$options, list(filters = list(), missing_carbonate = "na"))
  expect_identical(by_name$selection$library$n_filled, 0L)
  expect_identical(by_name$selection$library$form, "registered")

})

test_that("the training set carries every site column the library holds, as meta", {

  m    <- local_mini_kssl()
  out  <- draw_kssl(m, kssl(master_horizon == "A"))
  cols <- library_columns(library_registry()$kssl)
  site <- cols$column[cols$kind == "site"]

  ## The miniature's site table holds every registered site column
  expect_true(all(site %in% names(m$pool$data$analysis)))

  expect_true(all(site %in% names(out$data$analysis)))
  expect_setequal(out$data$role_map$variable[out$data$role_map$variable %in% site], site)
  expect_true(all(out$data$role_map$role[out$data$role_map$variable %in% site] == "meta"))

  ## Each drawn row's values are its own row's in the library
  at <- match(out$data$analysis$sample_id, m$pool$data$analysis$sample_id)
  for (col in site) {
    expect_identical(out$data$analysis[[col]], m$pool$data$analysis[[col]][at], info = col)
  }

})

test_that("the carbonate convention lets a draw for carbonate reach the rows it fills, which hold its zeros", {

  m <- local_mini_kssl()
  a <- m$pool$data$analysis

  filled   <- ids_where(m$pool, is.na(a$carbonate) & !is.na(a$total_carbon) & !is.na(a$oc))
  measured <- ids_where(m$pool, !is.na(a$carbonate))
  neither  <- setdiff(a$sample_id, c(filled, measured))

  ## The miniature has rows of all three kinds
  expect_gt(length(filled), 0L)
  expect_gt(length(neither), 0L)

  off <- draw_kssl(m, kssl(), properties = "carbonate", depth = "all", scope = "global")
  on  <- draw_kssl(m, kssl(missing_carbonate = "zero"), properties = "carbonate", depth = "all", scope = "global")

  ## Off, the library as published
  expect_identical(off$selection$pool_sizes$available, length(measured))
  expect_identical(off$selection$library$n_filled, 0L)
  expect_false(any(grepl("missing_carbonate", off$log$message, fixed = TRUE)))

  ## On: the filled rows join the draw, at 0; the measured keep their
  ## values; the rest stay missing
  expect_identical(on$selection$pool_sizes$available, length(measured) + length(filled))
  expect_identical(on$selection$library$n_filled, length(filled))
  expect_identical(on$selection$library$options$missing_carbonate, "zero")

  got <- stats::setNames(on$data$analysis$carbonate, on$data$analysis$sample_id)
  expect_true(all(got[filled] == 0))
  expect_identical(unname(got[measured]), a$carbonate[match(measured, a$sample_id)])
  expect_true(all(is.na(got[neither])))

  ## One note, with the count
  note <- on$log$message[grepl("missing_carbonate", on$log$message, fixed = TRUE)]
  expect_length(note, 1L)
  expect_match(note, paste0("set a missing carbonate to 0 on ", length(filled), " rows"), fixed = TRUE)

  ## A batch draw for carbonate reaches the filled rows too
  batch <- draw_kssl(m, kssl(missing_carbonate = "zero"), properties = "carbonate", depth = "all")
  expect_true(any(batch$data$analysis$sample_id %in% filled))

})

test_that("the filters read the carbonate the convention filled", {

  m <- local_mini_kssl()
  a <- m$pool$data$analysis

  filled <- ids_where(m$pool, is.na(a$carbonate) & !is.na(a$total_carbon) & !is.na(a$oc))
  low    <- ids_where(m$pool, a$carbonate < 1)

  out <- draw_kssl(m, kssl(carbonate < 1, missing_carbonate = "zero"), properties = "clay",
                   depth = "all", scope = "global")

  expect_setequal(out$data$analysis$sample_id, c(filled, low))

})

test_that("a named property with too few eligible rows is refused naming the filters, and skipped when not named", {

  m   <- local_mini_kssl()
  a   <- m$pool$data$analysis
  el  <- !is.na(a$upper_depth_cm) & a$upper_depth_cm < 30 & !is.na(a$master_horizon) & a$master_horizon == "A"
  top <- sum(!is.na(a$upper_depth_cm) & a$upper_depth_cm < 30)
  isA <- sum(!is.na(a$master_horizon) & a$master_horizon == "A")

  hint <- sprintf(paste0("%d of the library's %d rows are eligible under `depth = \"topsoil\"` (upper depth < 30 cm) ",
                         "and `kssl()`'s filter `master_horizon == \"A\"` (each alone: topsoil %d rows, ",
                         "`master_horizon == \"A\"` %d). `depth = \"all\"` draws from every depth, and fewer or ",
                         "looser filters draw from more."),
                  sum(el), nrow(a), top, isA)

  err <- expect_error(select_training(m$targets, kssl(master_horizon == "A"), k = sum(el) + 1L, properties = "clay"),
                      class = "horizons_error_input")
  expect_match(gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err))), hint, fixed = TRUE)

  ## Not named: a property short of k under the filter is skipped with the
  ## same hint, and the others drawn
  n_carb <- sum(el & !is.na(a$carbonate))
  expect_lt(n_carb, sum(el))

  run <- collect_warnings(select_training(m$targets, kssl(master_horizon == "A"), k = n_carb + 1L),
                          class = "horizons_warning_skipped")
  skipped <- Filter(function(w) "carbonate" %in% w$log$ids[[1]], run$warnings)

  expect_length(skipped, 1L)
  expect_match(gsub("\\s+", " ", cli::ansi_strip(conditionMessage(skipped[[1]]))), hint, fixed = TRUE)
  expect_true("clay" %in% run$value$selection$settings$properties)
  expect_false("carbonate" %in% run$value$selection$settings$properties)

})

test_that("a skipped resemblance check says what restricted the draw, in the hint a thin property's refusal gives", {

  m   <- local_mini_kssl()
  a   <- m$pool$data$analysis
  top <- ids_where(m$pool, a$upper_depth_cm < 30)
  isA <- ids_where(m$pool, a$master_horizon == "A")
  el  <- intersect(top, isA)

  ## Fewer eligible rows than the check needs, under the filter alone too
  expect_lt(length(isA), SELECT_RESEMBLANCE_MIN_ROWS)

  ## The call's one skipped warning about the resemblance check, as plain text
  skip_text <- function(library, ...) {
    run <- collect_warnings(select_training(m$targets, library, k = 5L, properties = "clay", ...),
                            pattern = "resemblance check did not run", class = "horizons_warning_skipped")
    expect_length(run$warnings, 1L)
    list(out  = run$value,
         text = gsub("[[:space:]\u00a0]+", " ", cli::ansi_strip(conditionMessage(run$warnings[[1]]))))
  }

  ## Depth and a filter: both named, with what reaches more
  both <- skip_text(kssl(master_horizon == "A"))

  expect_identical(both$out$selection$resemblance$skipped,
                   sprintf("only %d rows the draw can reach; the check needs %d", length(el), SELECT_RESEMBLANCE_MIN_ROWS))
  expect_match(both$text, sprintf(paste0(
    "%d of the library's %d rows are eligible under `depth = \"topsoil\"` (upper depth < 30 cm) ",
    "and `kssl()`'s filter `master_horizon == \"A\"` (each alone: topsoil %d rows, `master_horizon == \"A\"` %d). ",
    "`depth = \"all\"` draws from every depth, and fewer or looser filters draw from more."),
    length(el), nrow(a), length(top), length(isA)), fixed = TRUE)
  expect_match(both$text, "`control_horizons(min_resemblance_rows = )` sets how many it needs.", fixed = TRUE)
  expect_false(grepl("gives it more rows", both$text, fixed = TRUE))

  ## A filter alone, under depth = "all": the filters are the way to more
  only <- skip_text(kssl(master_horizon == "A"), depth = "all")

  expect_match(only$text, sprintf(paste0(
    "%d of the library's %d rows are eligible under `kssl()`'s filter `master_horizon == \"A\"`. ",
    "Fewer or looser filters draw from more."), length(isA), nrow(a)), fixed = TRUE)
  expect_false(grepl("depth = \"all\"", only$text, fixed = TRUE))

  ## Depth alone: the same hint, depth's way to more and no filters'
  plain <- skip_text("kssl", control = control_horizons(min_resemblance_rows = length(top) + 1L))

  expect_match(plain$text, paste0(
    "Nothing says whether the targets resemble the rows they were drawn from; ",
    "`control_horizons(min_resemblance_rows = )` sets how many it needs."), fixed = TRUE)
  expect_match(plain$text, sprintf(paste0(
    "%d of the library's %d rows are eligible under `depth = \"topsoil\"` (upper depth < 30 cm). ",
    "`depth = \"all\"` draws from every depth."), length(top), nrow(a)), fixed = TRUE)
  expect_false(grepl("filters", plain$text, fixed = TRUE))

  ## Nothing restricted the draw: no hint, and no word of depth, which would
  ## reach no more rows
  open <- skip_text("kssl", depth = "all", control = control_horizons(min_resemblance_rows = nrow(a) + 1L))

  expect_match(open$text, paste0(
    "Nothing says whether the targets resemble the rows they were drawn from; ",
    "`control_horizons(min_resemblance_rows = )` sets how many it needs."), fixed = TRUE)
  expect_false(grepl("depth", open$text, fixed = TRUE))
  expect_false(grepl("eligible under", open$text, fixed = TRUE))

})

test_that("the tree says what the options did: the filters with the rows eligible, and the rows the convention filled", {

  m   <- local_mini_kssl()
  a   <- m$pool$data$analysis
  top <- !is.na(a$upper_depth_cm) & a$upper_depth_cm < 30
  isA <- !is.na(a$master_horizon) & a$master_horizon == "A"
  n   <- sum(is.na(a$carbonate) & !is.na(a$total_carbon) & !is.na(a$oc))

  printed <- capture.output(suppressWarnings(
    select_training(m$targets, kssl(master_horizon == "A", missing_carbonate = "zero"), k = 5L,
                    properties = "clay", control = control_horizons(verbose = TRUE))
  ))

  ## Depth's line keeps depth's own count; the filters' line counts both
  expect_true(any(grepl(sprintf("Depth: topsoil (upper depth < 30 cm), %d of %d rows eligible", sum(top), nrow(a)),
                        printed, fixed = TRUE)))
  expect_true(any(grepl(sprintf("Filters: master_horizon == \"A\"; %d of %d rows eligible with depth", sum(top & isA), nrow(a)),
                        printed, fixed = TRUE)))
  expect_true(any(grepl(sprintf("Carbonate: %d missing values set to 0", n), printed, fixed = TRUE)))

  ## Neither line without options
  plain <- capture.output(suppressWarnings(
    select_training(m$targets, "kssl", k = 5L, properties = "clay", control = control_horizons(verbose = TRUE))
  ))

  expect_false(any(grepl("Filters:|Carbonate:", plain)))

})
