# tests/testthat/helper-mini-library.R
# A miniature OSSL release written to disk and served over file:// URLs, and
# a registry pointing at it, so the registered-library path runs end to end
# with no network and a cache in a tempdir. Shared by test-select-library.R
# and test-select-cache.R.


## ---------------------------------------------------------------------------
## make_mini_ossl() — write an OSSL-shaped release and return its entry
## ---------------------------------------------------------------------------

#' Write a three-table OSSL-shaped release and return its registry entry
#'
#' @description
#' With `extras = TRUE` (the default), eight KSSL Vertex 70 rows at mixed
#' depths, plus one row from another dataset, one from another instrument and
#' one with a missing absorbance, which the recipe must drop. With
#' `extras = FALSE`, `n_kssl` clean KSSL rows, all topsoil, for tests that
#' need a pool large enough to draw from, at the upper depths `depth` gives
#' them. The grid is 600 to 700 cm-1 at 2 cm-1.
#'
#' The site table carries the source of every registered site column
#' (`mini_site()`), with empty text and missing values among them, and one
#' column the registry does not name. With `carbon = TRUE` the lab table
#' also carries total carbon and carbonate, in three patterns over the rows:
#' carbonate measured; carbonate missing with total carbon and organic carbon
#' both measured; and carbonate and total carbon both missing.
#'
#' @param dir [Character.] Directory to write the tables into.
#' @param seed [Integer.] Default: `1`.
#' @param extras [Logical.] Default: `TRUE`.
#' @param n_kssl [Integer.] KSSL rows when `extras = FALSE`. Default: `60`.
#' @param name [Character.] The entry's name. Default: `"mini"`.
#' @param carbon [Logical.] Add total carbon and carbonate. Default: `FALSE`.
#' @param depth [Numeric.] The upper depths of the rows when
#'   `extras = FALSE`, recycled over them. Default: `0`, all topsoil.
#' @return [List.] A registry entry named `name`, version `"v0"`.
#' @noRd
make_mini_ossl <- function(dir, seed = 1, extras = TRUE, n_kssl = 60L, name = "mini",
                           carbon = FALSE, depth = 0) {

  set.seed(seed)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  wn <- seq(700L, 600L, by = -2L)

  if (extras) {

    ids <- sprintf("id%02d", 1:11)
    n   <- length(ids)

    spec <- matrix(stats::runif(n * length(wn), 0.2, 1.2), nrow = n)
    spec[11, 5] <- NA

    dataset    <- c(rep("KSSL.SSL", 8), "AFSIS1.SSL", "KSSL.SSL", "KSSL.SSL")
    instrument <- c(rep("Bruker Vertex 70 with HTS-XT accessory", 9),
                    "Bruker Tensor 27", "Bruker Vertex 70 with HTS-XT accessory")
    clay       <- stats::runif(n, 5, 50)
    oc         <- c(stats::runif(n - 3, 0.2, 4), NA, NA, NA)
    depth      <- c(0, 10, 20, 30, 45, 60, 0, 25, 0, 0, 0)

  } else {

    ids <- sprintf("id%03d", seq_len(n_kssl))
    n   <- n_kssl

    spec       <- matrix(stats::runif(n * length(wn), 0.2, 1.2), nrow = n)
    dataset    <- "KSSL.SSL"
    instrument <- "Bruker Vertex 70 with HTS-XT accessory"
    clay       <- stats::runif(n, 5, 50)
    oc         <- stats::runif(n, 0.2, 4)

  }

  colnames(spec) <- sprintf("scan_mir.%d_abs", wn)

  mir  <- data.frame(id.layer_uuid_txt = ids, dataset.code_ascii_txt = dataset,
                     scan.mir.model.name_utf8_txt = instrument, spec,
                     check.names = FALSE, stringsAsFactors = FALSE)
  lab  <- data.frame(id.layer_uuid_txt = ids,
                     clay.tot_usda.a334_w.pct = clay,
                     oc_usda.c729_w.pct = oc)
  site <- data.frame(id.layer_uuid_txt = ids, mini_site(n, depth),
                     check.names = FALSE, stringsAsFactors = FALSE)

  ## Total carbon is organic carbon plus carbonate's carbon (0.12 of it),
  ## and organic carbon alone where carbonate was not measured
  if (carbon) {

    pattern   <- rep_len(c("measured", "missing", "missing", "unknown"), n)
    carbonate <- ifelse(pattern == "measured", round(seq(0.5, 8, length.out = n), 2), NA_real_)

    lab$c.tot_usda.a622_w.pct <- ifelse(pattern == "unknown", NA_real_,
                                        oc + 0.12 * ifelse(is.na(carbonate), 0, carbonate))
    lab$caco3_usda.a54_w.pct  <- carbonate

  }

  paths <- c(mir  = file.path(dir, "mir.csv.gz"),
             lab  = file.path(dir, "lab.csv.gz"),
             site = file.path(dir, "site.csv.gz"))

  data.table::fwrite(mir,  paths[["mir"]])
  data.table::fwrite(lab,  paths[["lab"]])
  data.table::fwrite(site, paths[["site"]])

  entry <- library_registry()$kssl
  entry$name    <- name
  entry$version <- "v0"
  entry$filters$wn_max <- 700L
  entry$sources <- data.frame(
    table = names(paths),
    file  = basename(paths),
    url   = paste0("file://", normalizePath(paths)),
    bytes = unname(file.size(paths)),
    md5   = unname(tools::md5sum(paths)),
    stringsAsFactors = FALSE
  )

  entry

}


#' The miniature's site columns, by their OSSL names
#'
#' @description
#' The source of every registered site column, in values OSSL's site table
#' holds, recycled over `n` rows with no random draw, so the rest of the
#' miniature is the same with or without them. Text includes empty strings
#' and text the derived columns' rules cannot read; the coordinates, the
#' lower depth and the ids include missing values or a leading zero. The
#' country is a column the registry does not name.
#'
#' @param n [Integer.] Rows.
#' @param depth [Numeric.] The upper depth of each row.
#' @return [data.frame.] `n` rows.
#' @noRd
mini_site <- function(n, depth) {

  depth <- rep_len(depth, n)
  lower <- depth + 10
  lower[seq_len(n) %% 4L == 3L] <- NA

  data.frame(
    layer.upper.depth_usda_cm  = depth,
    layer.lower.depth_usda_cm  = lower,
    longitude.point_wgs84_dd   = rep_len(c(-96.51, NA, -101.16, NA), n),
    latitude.point_wgs84_dd    = rep_len(c(40.12, NA, 41.42, NA), n),
    longitude.county_wgs84_dd  = rep_len(c(-96.43, -110.97, -101.06, NA), n),
    latitude.county_wgs84_dd   = rep_len(c(40.25, 46.64, 41.57, NA), n),
    pedon.taxa_usda_txt        = rep_len(c(
      "Fine-loamy, mixed, superactive, mesic Typic Argiustolls",
      "",
      "Coarse-silty, mixed, mesic",
      "Mixed, thermic Lamellic Ustipsamment",
      "Very-fine, kaolinitic, isohyperthermic Typic Hapludox"
    ), n),
    horizon.designation_usda_txt = rep_len(c("A", "Ap", "2Bt1", "", "AB", "Oi", "control sect", "Bw"), n),
    layer.texture_usda_txt     = rep_len(c("Silt loam", "Gravelly Sandy clay loam", "",
                                           "Very fine sandy loam", "Muck", "Clay"), n),
    observation.date.begin_iso.8601_yyyy.mm.dd = rep_len(c("2004-01-01", "2016-01-01", "2009-01-01"), n),
    id.project_ascii_txt       = rep_len(c("KSSL: Sand Hills", "KSSL: Meagher Co, Montana"), n),
    id.dataset.site_ascii_txt  = rep_len(c("0421", "0421", "6990", "6990", "8784"), n),
    id.layer_local_c           = as.character(25000L + seq_len(n)),
    location.country_iso.3166_txt = "USA",
    check.names = FALSE, stringsAsFactors = FALSE
  )

}


## ---------------------------------------------------------------------------
## local_mini_registry() — point the registry and the cache at a tempdir
## ---------------------------------------------------------------------------

#' Point the registry at `entry`, under its name, and the cache at a
#' temporary directory
#' @return [Character.] The cache directory.
#' @noRd
local_mini_registry <- function(entry, env = parent.frame()) {

  cache <- withr::local_tempdir(.local_envir = env)
  withr::local_options(horizons.cache_dir = cache, .local_envir = env)
  local_mocked_bindings(library_registry = function() stats::setNames(list(entry), entry$name),
                        .env = env)
  cache

}


## ---------------------------------------------------------------------------
## local_mini_kssl() — the miniature registered as "kssl", built, with targets
## ---------------------------------------------------------------------------

#' The miniature registered as `"kssl"`, so `kssl()` names it, built in a
#' temporary cache, with targets on its grid
#'
#' @description
#' Sixty KSSL rows with total carbon and carbonate (`carbon = TRUE`) at upper
#' depths of 0, 10 and 40 cm, so two thirds are topsoil. The targets are
#' five pool rows with a little noise, renamed; the tests read the pool by
#' `sample_id`, never by position.
#'
#' @param env The frame the registry, the cache and the options are local to.
#' @return [List.] `cache`, the cache directory; `pool`, the built library
#'   as `resolve_source()` gives it; `targets`, a `horizons_data`.
#' @noRd
local_mini_kssl <- function(env = parent.frame()) {

  entry <- make_mini_ossl(withr::local_tempdir(.local_envir = env), seed = 3, extras = FALSE,
                          n_kssl = 60L, name = "kssl", carbon = TRUE, depth = c(0, 10, 40))
  cache <- local_mini_registry(entry, env = env)
  withr::local_options(horizons.library_download = TRUE, .local_envir = env)

  pool <- suppressMessages(resolve_source("kssl", verbose = FALSE))$pool

  withr::local_seed(11)

  a    <- pool$data$analysis
  wn   <- grep("^wn_", names(a), value = TRUE)
  rows <- a[1:5, c("sample_id", wn)]
  rows[wn] <- rows[wn] + matrix(stats::rnorm(5 * length(wn), sd = 0.002), 5)
  rows$sample_id <- paste0("T", 1:5)

  list(cache = cache, pool = pool, targets = spectra(rows, id_col = "sample_id"))

}
