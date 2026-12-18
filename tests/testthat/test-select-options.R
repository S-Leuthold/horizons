# tests/testthat/test-select-options.R
# kssl() and the options on a registered library: a filter's translation to
# its stored form, the one checker the constructor and select_training()'s
# door share, the refusals, the filters' evaluation in the draw, and KSSL's
# carbonate convention. The draw with options is tested in
# test-pipeline-select-training.R and test-select-library.R.


## Nothing in these tests can download or build a library: a refusal comes
## before the registry's library is resolved
local_no_download <- function(env = parent.frame()) {
  cache <- withr::local_tempdir(.local_envir = env)
  withr::local_options(horizons.cache_dir = cache, horizons.library_download = FALSE, .local_envir = env)
  local_mocked_bindings(download_sources   = function(...) stop("downloaded"),
                        resolve_registered = function(...) stop("resolved"),
                        .env = env)
  cache
}

## The leaves of a stored filter: column names and values
filter_leaves <- function(e) {
  if (is.call(e)) return(unlist(lapply(as.list(e)[-1], filter_leaves), recursive = FALSE))
  list(e)
}

## The kssl help page, parsed: from the source tree under load_all, else
## from the installed package; NULL when neither has it
kssl_help_page <- function() {
  src <- test_path("..", "..", "man", "kssl.Rd")
  if (file.exists(src)) return(tools::parse_Rd(src))
  db <- tryCatch(tools::Rd_db("horizons"), error = function(e) list())
  db[["kssl.Rd"]]
}

## The first cell of each row of every table on a page, where it is code
rd_table_columns <- function(rd) {
  out  <- character()
  walk <- function(x) {
    if (identical(attr(x, "Rd_tag"), "\\tabular")) {
      first <- TRUE
      for (el in x[[2]]) {
        tag <- attr(el, "Rd_tag")
        if (identical(tag, "\\cr")) first <- TRUE
        else if (identical(tag, "\\tab")) first <- FALSE
        else if (first && identical(tag, "\\code")) out <<- c(out, paste(unlist(el), collapse = ""))
      }
    } else if (is.list(x)) {
      for (el in x) walk(el)
    }
  }
  walk(rd)
  out
}

## A few rows of the library's columns, with missing values among them
filter_rows <- function() {
  data.frame(
    oc             = c(1, 5, NA, 9),
    clay           = c(10, 20, 30, NA),
    master_horizon = c("A", "B", NA, "A"),
    upper_depth_cm = c(0, 10, 30, 45),
    lower_depth_cm = c(10, 30, 45, 40),
    stringsAsFactors = FALSE
  )
}


## ---------------------------------------------------------------------------
## The object
## ---------------------------------------------------------------------------

test_that("kssl() with no arguments names the library and nothing else, as library_options('kssl') does", {

  local_no_download()

  x <- kssl()

  expect_s3_class(x, "horizons_library_options")
  expect_identical(unclass(x), list(name = "kssl", filters = list(), missing_carbonate = "na"))
  expect_identical(x, library_options("kssl"))
  expect_identical(check_library_options(x), character())

  expect_identical(kssl(missing_carbonate = "zero")$missing_carbonate, "zero")
  expect_identical(kssl(missing_carbonate = "na")$missing_carbonate, "na")

})

test_that("library_options() is only asked for a registered library", {

  expect_error(library_options("nope"), class = "horizons_error_internal")

})


## ---------------------------------------------------------------------------
## Translation
## ---------------------------------------------------------------------------

test_that("each function of the subset is stored as written and evaluates as R does, NA failing the filter", {

  local_no_download()

  x <- kssl(oc < 5, oc <= 5, oc > 5, oc >= 5, oc == 5, oc != 5,
            master_horizon %in% "A", between(upper_depth_cm, 10, 30), is.na(oc),
            oc < 5 & clay < 25, oc < 5 | clay > 25, !(oc < 5), lower_depth_cm > upper_depth_cm)

  expect_identical(x$filters, list(
    quote(oc < 5), quote(oc <= 5), quote(oc > 5), quote(oc >= 5), quote(oc == 5), quote(oc != 5),
    quote(master_horizon %in% "A"), quote(between(upper_depth_cm, 10, 30)), quote(is.na(oc)),
    quote(oc < 5 & clay < 25), quote(oc < 5 | clay > 25), quote(!oc < 5),
    quote(lower_depth_cm > upper_depth_cm)
  ))

  ## A row where a filter is NA (oc missing in row 3, clay in row 4) does not
  ## pass; %in% is FALSE on a missing value, as in R
  expect_identical(filter_pass(x$filters, filter_rows()), list(
    c(TRUE, FALSE, FALSE, FALSE), c(TRUE, TRUE, FALSE, FALSE), c(FALSE, FALSE, FALSE, TRUE),
    c(FALSE, TRUE, FALSE, TRUE), c(FALSE, TRUE, FALSE, FALSE), c(TRUE, FALSE, FALSE, TRUE),
    c(TRUE, FALSE, FALSE, TRUE), c(FALSE, TRUE, TRUE, FALSE), c(FALSE, FALSE, TRUE, FALSE),
    c(TRUE, FALSE, FALSE, FALSE), c(TRUE, FALSE, TRUE, FALSE), c(FALSE, TRUE, FALSE, TRUE),
    c(TRUE, TRUE, TRUE, FALSE)
  ))

  ## is.na() keeps the missing rows a comparison drops
  keep_missing <- kssl(is.na(oc) | oc < 5)
  expect_identical(filter_pass(keep_missing$filters, filter_rows()), list(c(TRUE, FALSE, TRUE, FALSE)))

})

test_that("what names no column is stored as its value when kssl() is called", {

  local_no_download()

  limit  <- 7
  hz     <- c("A", "E")
  orders <- factor(c("Mollisols", "Alfisols"))

  x <- kssl(oc < limit, master_horizon %in% hz, longitude > -100, upper_depth_cm < 60 / 2,
            project == paste0("A", "p"), soil_order %in% orders, observation_year >= 2010L,
            dplyr::between(lower_depth_cm, right = 50, left = 10), base::is.na(oc))

  expect_identical(x$filters, list(
    quote(oc < 7),
    call("%in%", quote(master_horizon), c("A", "E")),
    call(">", quote(longitude), -100),
    quote(upper_depth_cm < 30),
    quote(project == "Ap"),
    call("%in%", quote(soil_order), c("Mollisols", "Alfisols")),
    quote(observation_year >= 2010L),
    quote(between(lower_depth_cm, 10, 50)),
    quote(is.na(oc))
  ))

  ## A later change to the variable changes nothing stored
  limit <- 1
  expect_identical(x$filters[[1]], quote(oc < 7))

  ## Every leaf is a column name or a plain value: no class (the factor is
  ## its text), no names, no environment
  leaves <- unlist(lapply(x$filters, filter_leaves), recursive = FALSE)
  expect_true(all(vapply(leaves, function(v) is.symbol(v) || (is.atomic(v) && is.null(attributes(v))), logical(1))))

})

test_that("a column wins over a variable of the same name; .env and .data read as dplyr reads them", {

  local_no_download()

  oc   <- 99
  clay <- 30
  col  <- "oc"

  x <- kssl(oc < 7, clay < .env$clay, .data$oc < 2, .data[[col]] < 3, .env$oc > clay, .env[["clay"]] < oc)

  expect_identical(x$filters, list(
    quote(oc < 7), quote(clay < 30), quote(oc < 2), quote(oc < 3), quote(99 > clay), quote(30 < oc)
  ))

})

test_that("the stored options hold no environment, whatever the frame they were made in holds", {

  local_no_download()

  x <- local({
    junk  <- stats::rnorm(5e5)
    limit <- 7
    kssl(oc < limit, master_horizon %in% c("A", "B"))
  })

  expect_length(walk_frames(x), 0)
  expect_lt(serialized_size(x), 2000)

})


## ---------------------------------------------------------------------------
## Refusals
## ---------------------------------------------------------------------------

test_that("kssl() refuses names, functions and values it cannot store, all at once, before anything is resolved", {

  cache <- local_no_download()

  cnd <- expect_error(
    kssl(oc = 7, missing_carbonat = "zero", mean(oc) > 2, oc < nope, grepl("^A", master_horizon)),
    class = "horizons_error_input"
  )
  expect_length(cnd$findings, 5)
  expect_snapshot(error = TRUE,
    kssl(oc = 7, missing_carbonat = "zero", mean(oc) > 2, oc < nope, grepl("^A", master_horizon))
  )

  expect_snapshot(error = TRUE,
    kssl(oc < NA, oc < Sys.Date(), .data$zzz > 1, oc < c(1, 2), oc + clay > 3)
  )

  expect_snapshot(error = TRUE,
    kssl(oc, layer_id == 25001, oc < "7", "A" %in% master_horizon, between(oc, 1))
  )

  expect_snapshot(error = TRUE, kssl(TRUE, missing_carbonate = "yes"))

  ## The text functions are outside the subset, as is anything else
  for (f in rlang::exprs(startsWith(master_horizon, "A"), endsWith(great_group, "olls"),
                         log(oc) < 1, oc %in% NULL, oc < function(x) x, is.na(oc) == FALSE,
                         soil_order == oc, oc < log("a"), oc && clay < 3)) {
    expect_error(rlang::inject(kssl(!!f)), class = "horizons_error_input")
  }

  expect_error(kssl(missing_carbonate = NA), class = "horizons_error_input")
  expect_error(kssl(missing_carbonate = 1), class = "horizons_error_input")

  ## Nothing was resolved, downloaded or cached
  expect_length(list.files(cache, all.files = TRUE, no.. = TRUE), 0)

})

test_that("a name in ... is a mistyped == when it is a column, else an argument kssl() lacks", {

  local_no_download()

  cnd <- expect_error(kssl(oc = 7), class = "horizons_error_input")
  expect_match(cnd$findings, "did you mean `oc == 7`", fixed = TRUE)

  cnd <- expect_error(kssl(missing_carbonat = "zero"), class = "horizons_error_input")
  expect_match(cnd$findings, "has no argument `missing_carbonat`", fixed = TRUE)
  expect_no_match(cnd$findings, "did you mean", fixed = TRUE)

})

test_that("a call with named arguments is refused, %in% as every other, by kssl() and at the door", {

  local_no_download()

  ## Whether a refusal holds a finding with this text
  says <- function(findings, text) any(grepl(text, findings, fixed = TRUE))

  ## A named %in% swaps its sides as written: kssl() refuses it rather than
  ## storing it for the draw
  cnd <- rlang::catch_cnd(kssl(`%in%`(table = oc, x = c(1, 2))), classes = "horizons_error_input")
  expect_s3_class(cnd, "horizons_error_input")
  expect_true(says(cnd$findings, "names its arguments"))
  expect_true(says(cnd$findings, "table = oc, x = c(1, 2)"))

  ## An operator's names, which it prints without, are shown
  cnd <- rlang::catch_cnd(kssl(`<`(e1 = oc, e2 = 7)), classes = "horizons_error_input")
  expect_true(says(cnd$findings, "names its arguments, as"))
  expect_true(says(cnd$findings, "e1 = oc, e2 = 7"))

  ## between()'s named arguments are put in order and stored without names
  expect_identical(kssl(between(oc, right = 5, left = 1))$filters, list(quote(between(oc, 1, 5))))

  ## The door refuses the same call built by hand
  x <- kssl(oc < 7)
  x$filters <- list(call("%in%", table = quote(oc), x = c(1, 2)))
  expect_true(says(check_library_options(x), "names its arguments"))

})

test_that("a column of text is matched and never ordered, so a quoted number is refused against an id", {

  local_no_download()

  says  <- function(findings, text) any(grepl(text, findings, fixed = TRUE))
  input <- function(expr) rlang::catch_cnd(expr, classes = "horizons_error_input")

  ## An id written as text, ordered by a quoted number, would compare as
  ## text ("9" after "25000")
  cnd <- input(kssl(layer_id < "25001"))
  expect_s3_class(cnd, "horizons_error_input")
  expect_true(says(cnd$findings, "orders layer_id, which holds text; a filter orders numbers"))

  ## between() on text, and a text column ordered by another
  cnd <- input(kssl(between(soil_order, "A", "M"), soil_order < great_group))
  expect_identical(length(cnd$findings), 2L)
  expect_true(says(cnd$findings[1], "orders soil_order, which holds text"))
  expect_true(says(cnd$findings[2], "orders soil_order, which holds text"))

  ## Ordered by a number: the same refusal, without the advice to quote
  ## the number, which is given only where text is matched
  cnd <- input(kssl(layer_id > 25000, between(site_id, 1, 9)))
  expect_identical(length(cnd$findings), 2L)
  expect_true(says(cnd$findings[1], "orders layer_id"))
  expect_true(says(cnd$findings[2], "orders site_id"))
  expect_false(says(cnd$findings, "write the value in quotes"))
  expect_true(says(input(kssl(layer_id == 25001))$findings, "write the value in quotes"))

  ## Text matched is accepted
  expect_length(kssl(layer_id == "25001", project != "x", site_id %in% c("1", "2"), is.na(soil_order))$filters, 4L)

  ## The door refuses the same ordering built by hand
  x <- kssl(oc < 7)
  x$filters <- list(call(">=", quote(site_id), "100"))
  expect_true(says(check_library_options(x), "orders site_id, which holds text"))

})

test_that("a category is matched ignoring case, stored as it writes its values, and an unknown value refused", {

  local_no_download()

  says  <- function(findings, text) any(grepl(text, findings, fixed = TRUE))
  input <- function(expr) rlang::catch_cnd(expr, classes = "horizons_error_input")

  ## A value in another case is stored as the category writes it, on either
  ## side of a comparison and in a set
  x <- kssl(soil_order == "mollisols", master_horizon %in% c("a", "B"), texture_class != "Silt Loam",
            "o" == master_horizon)

  expect_identical(x$filters, list(
    quote(soil_order == "Mollisols"),
    call("%in%", quote(master_horizon), c("A", "B")),
    quote(texture_class != "silt loam"),
    quote("O" == master_horizon)
  ))

  ## Stored so, the filter matches the rows the published value is on
  rows <- data.frame(soil_order = c("Mollisols", "Alfisols", NA), stringsAsFactors = FALSE)
  expect_identical(filter_pass(x$filters[1], rows), list(c(TRUE, FALSE, FALSE)))

  ## A value the category does not hold in any case is refused, with the
  ## values it holds
  cnd <- input(kssl(soil_order == "Molisols", texture_class %in% c("loam", "loamy clay"), master_horizon != "Ap"))
  expect_s3_class(cnd, "horizons_error_input")
  expect_identical(length(cnd$findings), 3L)
  expect_true(says(cnd$findings[1], "matches soil_order with \"Molisols\", which is not among its values"))
  expect_true(says(cnd$findings[1], "\"Mollisols\""))
  expect_true(says(cnd$findings[2], "with \"loamy clay\", which is not among its values"))
  expect_true(says(cnd$findings[2], "\"silty clay loam\""))
  expect_true(says(cnd$findings[3], "with \"Ap\", which is not among its values"))

  ## A great group has no fixed list: its values are written as great groups
  ## are, and none is refused
  gg <- kssl(great_group %in% c("argiustolls", "HAPLUDOX", "Notagroups"))
  expect_identical(gg$filters, list(call("%in%", quote(great_group), c("Argiustolls", "Hapludox", "Notagroups"))))

  ## The door checks the stored form, which kssl() writes as the category does
  edited <- kssl(oc < 7)
  edited$filters <- list(quote(soil_order == "mollisols"))
  expect_true(says(check_library_options(edited), "is not among its values"))

})

test_that("the checker refuses an object edited or built by hand, as the door will", {

  x <- kssl(oc < 7)

  edited <- x
  edited$filters <- list(quote(zz < 3), quote(oc < log(2)), 7, ~ oc < 3, quote(between(oc, clay, 3)))
  expect_snapshot(writeLines(check_library_options(edited)))

  renamed <- x
  renamed$name <- "nope"
  expect_match(check_library_options(renamed), "not a registered library", fixed = TRUE)

  expect_match(check_library_options(structure(list(1), class = "horizons_library_options")),
               "not the fields", fixed = TRUE)
  expect_match(check_library_options(structure(1, class = "horizons_library_options")),
               "not the fields", fixed = TRUE)

  bad_filters <- x
  bad_filters$filters <- "oc < 7"
  expect_match(check_library_options(bad_filters), "must be a list of conditions", fixed = TRUE)

  bad_carbonate <- x
  bad_carbonate$missing_carbonate <- c("na", "zero")
  expect_match(check_library_options(bad_carbonate), "must be \"na\" or \"zero\"", fixed = TRUE)

  ## A call of the subset in another form, or with named arguments
  odd <- x
  odd$filters <- list(call("<", quote(oc), 3, 4), quote(is.na(x = oc)))
  found <- check_library_options(odd)
  expect_match(found[1], "must be a condition on a column", fixed = TRUE)
  expect_match(found[2], "`is.na(x = oc)` names its arguments", fixed = TRUE)

  ## A stored value with a class or names is not one the constructor wrote
  classed <- x
  classed$filters <- list(call("%in%", quote(soil_order), factor("Mollisols")),
                          call("<", quote(oc), c(a = 7)))
  expect_length(check_library_options(classed), 2)

})


## ---------------------------------------------------------------------------
## In the draw
## ---------------------------------------------------------------------------

test_that("a filter can reach no function outside the subset when it is evaluated", {

  smuggled <- list(quote(nchar(master_horizon) > 0))

  ## The checker refuses it, and evaluated anyway it finds nothing to call
  x <- kssl(oc < 7)
  x$filters <- smuggled
  expect_match(check_library_options(x), "uses `nchar()`", fixed = TRUE)
  expect_error(filter_pass(smuggled, filter_rows()), "could not find function \"nchar\"")

  expect_identical(parent.env(filter_env()), emptyenv())
  expect_setequal(ls(filter_env(), all.names = TRUE), FILTER_FUNCTIONS)

})

test_that("a filter naming a column the rows lack, or giving other than one logical per row, trips an internal check", {

  expect_error(filter_pass(list(quote(sand < 3)), filter_rows()), class = "horizons_error_internal")
  expect_error(filter_pass(list(quote(1 < 2)), filter_rows()), class = "horizons_error_internal")

})

test_that("the carbonate convention sets a missing carbonate to 0 only where total and organic carbon were both measured", {

  entry <- make_mini_ossl(withr::local_tempdir(), carbon = TRUE)
  local_mini_registry(entry)
  withr::local_options(horizons.library_download = TRUE)

  pool <- suppressMessages(resolve_source("mini", verbose = FALSE))$pool
  a    <- pool$data$analysis

  ## The miniature's rows: carbonate measured (id01, id05), missing with
  ## total and organic carbon measured (id02, id03, id06, id07), and missing
  ## with total carbon missing too (id04, id08). Organic carbon missing on
  ## id03 makes the third case.
  pool$data$analysis$oc[a$sample_id == "id03"] <- NA

  filled <- fill_missing_carbonate(pool)
  out    <- filled$pool$data$analysis

  expect_identical(filled$n_filled, 3L)
  expect_identical(out$carbonate[out$sample_id %in% c("id02", "id06", "id07")], c(0, 0, 0))
  expect_identical(out$carbonate[out$sample_id %in% c("id01", "id05")],
                   a$carbonate[a$sample_id %in% c("id01", "id05")])
  expect_true(all(is.na(out$carbonate[out$sample_id %in% c("id03", "id04", "id08")])))

  ## Only the carbonate column changes, and the pool is still valid
  expect_identical(out[names(out) != "carbonate"], pool$data$analysis[names(out) != "carbonate"])
  expect_no_error(validate_horizons_data(filled$pool))

  ## A pool without one of the three columns trips an internal check
  pool$data$analysis$total_carbon <- NULL
  expect_error(fill_missing_carbonate(pool), class = "horizons_error_internal")

})


## ---------------------------------------------------------------------------
## Print and help
## ---------------------------------------------------------------------------

test_that("print() shows the library, each filter as stored and the carbonate setting", {

  local_no_download()

  limit <- 7
  expect_snapshot(print(kssl(oc < limit, master_horizon %in% c("A", "B"), missing_carbonate = "zero")))
  expect_snapshot(print(kssl()))

})

test_that("the help page's tables name every column a filter can name, in the registry's order", {

  rd <- kssl_help_page()
  skip_if(is.null(rd), "the kssl help page is not installed")

  expect_identical(rd_table_columns(rd), library_columns(library_registry()$kssl)$column)

})
