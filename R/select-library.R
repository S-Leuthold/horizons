# R/select-library.R
# What `library =` in select_training() resolves to. A library is a pool of
# reference spectra with lab values attached, and it arrives in one of three
# forms: a horizons_data the user built (`spectra() |> standardize() |>
# add_response()`), a path to a saved library file, or the name of a
# registered library. resolve_source() turns any of the three into the same
# thing, the pool plus a record of where it came from, so the verb never
# branches on the form.
#
# A registered library is never hosted by horizons. The registry pins the
# public source files, their sizes and their MD5s, and the recipe that builds
# the library from them. First use downloads the sources, verifies them,
# builds the library on the user's machine and caches it as qs2 under
# tools::R_user_dir("horizons", "cache"). Every later use reads the cache.
# The data are the source's, credited as such at download and at every draw.


## ---------------------------------------------------------------------------
## The registry
## ---------------------------------------------------------------------------

#' The registered libraries
#'
#' @description
#' One entry per registered library name. An entry carries everything needed
#' to fetch, verify, build and credit the library, and no data. It is a
#' function rather than a constant so tests can substitute a small registry.
#'
#' @return `list.` Named by library name. Each entry has `name`, `version`,
#'   `title`, `build` and `build_note` (see the entry), `sources` (a
#'   data.frame of `table`, `file`, `url`, `bytes`, `md5`), `filters`,
#'   `site` (a data.frame of `column`, `source`, `type`, `unit`, `label`,
#'   `derive`: the site columns the build keeps), `properties` (short name,
#'   source column, unit), `license`, `short_cite`, `citation`, `credit`,
#'   and `recipe`, the name of the horizons function that builds the library
#'   from the verified source files. [library_columns()] lists the columns of
#'   the library an entry builds.
#' @noRd
library_registry <- function() {

  ossl_base <- "https://storage.googleapis.com/soilspec4gg-public/"
  ossl_files <- c(mir  = "ossl_mir_L0_v1.2.csv.gz",
                  lab  = "ossl_soillab_L1_v1.2.csv.gz",
                  site = "ossl_soilsite_L0_v1.2.csv.gz")

  list(

    kssl = list(

      name    = "kssl",
      version = "v1.2",
      title   = "USDA NRCS KSSL mid-infrared library, from the Open Soil Spectral Library v1.2",

      ## The build of the library this version of horizons makes, recorded
      ## on every built library. Raise it whenever build_ossl_library(), the
      ## filters, the site table or the property map change what is built: a
      ## library cached from another build is then rebuilt rather than read
      ## (#154). `build_note` says what this build changed; the question
      ## before a rebuild and the log's note after it give it as the reason.
      build      = 3L,
      build_note = paste(
        "This build keeps OSSL's site columns: lower depth, coordinates, soil order and great group,",
        "master horizon, texture class, year, project, and site and layer ids.",
        "The library's similarity space is fitted again, once."
      ),

      ## Sizes and MD5s as published, verified by HTTP HEAD on 2026-09-11.
      ## OSSL's KSSL MIR data is the laboratory's July 2022 snapshot.

      sources = data.frame(
        table = names(ossl_files),
        file  = unname(ossl_files),
        url   = paste0(ossl_base, unname(ossl_files)),
        bytes = c(420088016, 9597417, 6371319),
        md5   = c("64f8cdfcc28d861f10b608671e4f0421",
                  "e24b94605b0061add400cf3b617f1f18",
                  "e8c640a9e7b6f15c2dec0a7d2e445716"),
        stringsAsFactors = FALSE
      ),

      ## The subset that defines "kssl": KSSL rows scanned on the Vertex 70
      ## with the HTS-XT accessory, every depth, complete spectra on the
      ## native 600 to 4000 cm-1 grid at 2 cm-1.

      filters = list(
        id_col           = "id.layer_uuid_txt",
        dataset_col      = "dataset.code_ascii_txt",
        dataset_value    = "KSSL.SSL",
        instrument_col   = "scan.mir.model.name_utf8_txt",
        instrument_value = "Bruker Vertex 70 with HTS-XT accessory",
        spectral_pattern = "^scan_mir\\.([0-9]+)_abs$",
        wn_min           = 600L,
        wn_max           = 4000L,
        wn_step          = 2L,
        ## Not hull-corrected. select_training() reads this before the
        ## download to refuse hull-corrected targets (#107), and the build
        ## standardizes with it, so the two cannot disagree.
        baseline         = FALSE
      ),

      ## Site column -> OSSL v1.2 soilsite L0 column, kept as `meta`. Values
      ## are OSSL's, in the type given, with empty text missing; `derive`
      ## names the rule of site_value() that reads a column from OSSL's text
      ## (`NA`: the value as published). `upper_depth_cm` is what `depth`
      ## restricts by. Left out as constant or empty over the library's rows:
      ## country, layer sequence, point error, the open location code, the
      ## end date (31 December of the begin date's year) and the dataset and
      ## surveyor columns.

      site = data.frame(
        column = c("upper_depth_cm", "lower_depth_cm", "longitude", "latitude",
                   "county_longitude", "county_latitude", "soil_order", "great_group",
                   "master_horizon", "texture_class", "observation_year", "project",
                   "site_id", "layer_id"),
        source = c("layer.upper.depth_usda_cm", "layer.lower.depth_usda_cm",
                   "longitude.point_wgs84_dd", "latitude.point_wgs84_dd",
                   "longitude.county_wgs84_dd", "latitude.county_wgs84_dd",
                   "pedon.taxa_usda_txt", "pedon.taxa_usda_txt",
                   "horizon.designation_usda_txt", "layer.texture_usda_txt",
                   "observation.date.begin_iso.8601_yyyy.mm.dd", "id.project_ascii_txt",
                   "id.dataset.site_ascii_txt", "id.layer_local_c"),
        type   = c(rep("numeric", 6), rep("character", 4), "integer", rep("character", 3)),
        unit   = c("cm", "cm", rep("decimal degrees, WGS84", 4), rep(NA, 4), "year",
                   rep(NA, 3)),
        label  = c("Upper depth of the layer",
                   "Lower depth of the layer",
                   "Longitude of the sampling point",
                   "Latitude of the sampling point",
                   "Longitude of the county's centroid",
                   "Latitude of the county's centroid",
                   "Soil order (Soil Taxonomy), read from the pedon's classification",
                   "Great group (Soil Taxonomy), read from the pedon's classification",
                   "Master horizon, read from the horizon designation",
                   "USDA texture class, read from the layer's texture",
                   "Year of the observation",
                   "KSSL project",
                   "OSSL site identifier, shared by a pedon's layers",
                   "KSSL layer number"),
        derive = c(rep(NA, 6), "soil_order", "great_group", "master_horizon", "texture_class",
                   "year", rep(NA, 3)),
        stringsAsFactors = FALSE
      ),

      ## Short property name -> OSSL v1.2 soillab L1 column. Units are OSSL's
      ## own and nothing is converted.

      properties = data.frame(
        property = c("clay", "sand", "silt", "total_carbon", "oc", "carbonate",
                     "total_nitrogen", "ph", "cec", "calcium", "magnesium",
                     "potassium", "sodium", "iron_total", "aluminum_total"),
        source   = c("clay.tot_usda.a334_w.pct", "sand.tot_usda.c60_w.pct",
                     "silt.tot_usda.c62_w.pct", "c.tot_usda.a622_w.pct",
                     "oc_usda.c729_w.pct", "caco3_usda.a54_w.pct",
                     "n.tot_usda.a623_w.pct", "ph.h2o_usda.a268_index",
                     "cec_usda.a723_cmolc.kg", "ca.ext_usda.a722_cmolc.kg",
                     "mg.ext_usda.a724_cmolc.kg", "k.ext_usda.a725_cmolc.kg",
                     "na.ext_usda.a726_cmolc.kg", "fe.dith_usda.a66_w.pct",
                     "al.dith_usda.a65_w.pct"),
        unit     = c(rep("% w/w", 7), "pH", rep("cmolc/kg", 5), "% w/w", "% w/w"),
        stringsAsFactors = FALSE
      ),

      license    = "CC-BY-4.0",
      short_cite = "Safanelli et al. 2025",
      citation   = paste0(
        "Safanelli, J.L., Hengl, T., Parente, L.L., Minarik, R., Bloom, D.E., ",
        "Todd-Brown, K., Gholizadeh, A., Mendes, W. de S., Sanderman, J. (2025). ",
        "Open Soil Spectral Library (OSSL): Building reproducible soil calibration ",
        "models through open development and community engagement. ",
        "PLOS ONE 20(1): e0296545. https://doi.org/10.1371/journal.pone.0296545"
      ),

      ## Wording approved by Sam, 2026-09-30.
      credit = paste0(
        "horizons builds the kssl library from the Open Soil Spectral Library (OSSL v1.2). ",
        "This is only possible because of the hard work of the team at Soil Spectroscopy ",
        "for Global Good: Jos\u00e9 L. Safanelli, Tomislav Hengl, Leandro L. Parente, ",
        "Robert Minarik, Dellena E. Bloom, Katherine Todd-Brown, Asa Gholizadeh, ",
        "Wanderson de Sousa Mendes and Jonathan Sanderman. The KSSL spectra and lab data ",
        "were measured and shared by Rich Ferguson and the team at the USDA NRCS Kellogg ",
        "Soil Survey Laboratory."
      ),

      ## By name, found in the namespace that builds the library: an entry
      ## is sent to the draw's process, where a function would load horizons
      ## before the process has set its library paths
      recipe = "build_ossl_library"

    )

  )

}


#' The columns of a registered library, from its registry entry
#'
#' @description
#' Every non-spectral column the library an entry builds can hold, known
#' without building or loading it: the id, the site columns and the
#' properties. A column the published release lacks is left out of the build
#' (see [build_ossl_library()]), so a built library holds these or fewer.
#'
#' @param entry A registry entry.
#'
#' @return `data.frame` with one row per column: `column` (its name in the
#'   library), `type` (`"character"`, `"numeric"` or `"integer"`), `unit`
#'   (`NA` where it has none), `kind` (`"id"`, `"site"` or `"property"`), in
#'   that order of kind, and `derive` (the site table's rule for a column
#'   read from OSSL's text, such as `"soil_order"`; `NA` for the rest).
#' @noRd
library_columns <- function(entry) {

  site  <- entry$site
  props <- entry$properties

  data.frame(
    column = c("sample_id", site$column, props$property),
    type   = c("character", site$type, rep("numeric", nrow(props))),
    unit   = c(NA_character_, site$unit, props$unit),
    kind   = c("id", rep("site", nrow(site)), rep("property", nrow(props))),
    derive = c(NA_character_, site$derive, rep(NA_character_, nrow(props))),
    stringsAsFactors = FALSE
  )

}


## ---------------------------------------------------------------------------
## resolve_source()
## ---------------------------------------------------------------------------

#' Resolve `library =` to a pool
#'
#' @description
#' Dispatches on the form of `library`. A `horizons_data` is the user's own
#' pool and passes through, as does a `horizons_library` already in
#' memory. A character string that names a registered
#' library resolves through the registry to the local cache, building the
#' library on first use. Any other string is a path to a saved library file.
#' `select_training()` has checked the form at its door: one of these, a
#' library object holding a `horizons_data`, a single string, and a path
#' that exists.
#'
#' @param library `horizons_data`, `horizons_library` or `character(1)`.
#' @param ask `logical.` Whether a registered library that is not yet cached
#'   may ask before downloading. Default: `interactive()`.
#' @param verbose `logical.` Print progress and the credit line.
#' @param collector `select_training()`'s collector ([log_open()]): building
#'   a registered library reports to it.
#' @param debug `logical.` Passed to the first-use space's unit
#'   ([prime_library_space()]).
#' @param call The frame a refusal reports: the verb's.
#'
#' @return `list` with `pool` (a `horizons_data`) and `record`, the library's
#'   provenance: `form` (`"object"`, `"path"` or `"registered"`), `name`,
#'   `version`, `path`, `citation` and `license` (`NULL` where they do not
#'   apply), and `built_at` for a built library.
#' @noRd
resolve_source <- function(library, ask = interactive(), verbose = TRUE,
                           collector = log_open("select_training"), debug = FALSE,
                           call = rlang::caller_env()) {

  UseMethod("resolve_source")

}


#' @exportS3Method
#' @noRd
resolve_source.horizons_library <- function(library, ask = interactive(), verbose = TRUE,
                                            collector = log_open("select_training"), debug = FALSE,
                                            call = rlang::caller_env()) {

  list(pool = library$pool, record = utils::modifyList(library$record, list(form = "object")))

}


#' @exportS3Method
#' @noRd
resolve_source.horizons_data <- function(library, ask = interactive(), verbose = TRUE,
                                         collector = log_open("select_training"), debug = FALSE,
                                         call = rlang::caller_env()) {

  list(pool = library, record = library_record("object"))

}


#' @exportS3Method
#' @noRd
resolve_source.character <- function(library, ask = interactive(), verbose = TRUE,
                                     collector = log_open("select_training"), debug = FALSE,
                                     call = rlang::caller_env()) {

  registry <- library_registry()

  if (library %in% names(registry)) {

    return(resolve_registered(registry[[library]], ask = ask, verbose = verbose,
                              collector = collector, debug = debug, call = call))

  }

  lib <- read_library_file(library, call = call)

  record <- utils::modifyList(lib$record, list(form = "path", path = normalizePath(library)))

  list(pool = lib$pool, record = record)

}


#' Build a library provenance record
#'
#' @description
#' `build` is the registry entry's build number for a registered library, so
#' a cached library from another build is rebuilt (#154); `NULL` otherwise.
#' @noRd
library_record <- function(form, name = NULL, version = NULL, path = NULL,
                           citation = NULL, license = NULL, built_at = NULL,
                           build = NULL) {

  list(form = form, name = name, version = version, path = path,
       citation = citation, license = license, built_at = built_at,
       build = build)

}


## ---------------------------------------------------------------------------
## Library files
## ---------------------------------------------------------------------------

#' Read a saved library file
#'
#' @description
#' A library file is qs2. It holds either a `horizons_library` (the pool plus
#' its record, as the cache writes it) or a bare `horizons_data`, which is a
#' user's own pool saved with `qs2::qs_save()`.
#'
#' @param path [Character.] The file.
#' @param call The frame a refusal reports: the verb's.
#'
#' @return `list` with `pool` and `record`.
#' @noRd
read_library_file <- function(path, call = rlang::caller_env()) {

  obj <- rlang::try_fetch(
    qs2::qs_read(path),
    error = function(e) {
      abort_horizons(c(
        "Could not read {.path {path}} as a library file.",
        "i" = "A library file is written by qs2. If this is a cached registered library, delete it and the next draw rebuilds it."
      ), kind = "input", parent = e, call = call)
    }
  )

  if (inherits(obj, "horizons_data")) {

    return(list(pool = obj, record = library_record("path")))

  }

  if (!inherits(obj, "horizons_library") || !inherits(obj$pool, "horizons_data")) {

    abort_horizons(c(
      "{.path {path}} is not a horizons library.",
      "x" = "It holds {.obj_type_friendly {obj}}.",
      "i" = "A library file is a qs2 file holding a horizons_data, saved with {.code qs2::qs_save()}, or a library horizons wrote."
    ), kind = "input", call = call)

  }

  list(pool = obj$pool, record = obj$record)

}


#' Where registered libraries are cached
#'
#' @description
#' `tools::R_user_dir("horizons", "cache")`, unless the option
#' `horizons.cache_dir` names another directory.
#' @noRd
library_cache_dir <- function() {

  getOption("horizons.cache_dir", tools::R_user_dir("horizons", which = "cache"))

}


#' The cache file for a registry entry
#' @noRd
library_cache_path <- function(entry) {

  file.path(library_cache_dir(), paste0(entry$name, "_", entry$version, ".qs2"))

}


## ---------------------------------------------------------------------------
## Registered libraries: cache, consent, download, build
## ---------------------------------------------------------------------------

#' Resolve a registered library
#'
#' @description
#' Reads the cached library when it exists and was built by this version
#' of horizons (the entry's `build`, and the object contract). Otherwise,
#' for a library not cached yet or cached from an earlier build, asks (or
#' checks the `horizons.library_download` option), downloads the sources
#' into the cache directory, verifies every MD5, runs the recipe, writes the
#' library and removes the raw downloads; a rebuild is a note on the verb's
#' log. A cached file that holds another library is refused.
#'
#' A library built but not cached ([write_cache_file()] failing to save or
#' rename it: a full disk, a locked or network filesystem) is still
#' returned, with its record's
#' `path` `NULL` and one `skipped` warning, since every later draw downloads
#' and builds it again until the cache directory is fixed; its first-use
#' space is not built.
#'
#' @param entry A registry entry.
#' @param ask,verbose,collector,debug As for [resolve_source()].
#' @param consent `character(1).` How the download is consented to
#'   ([library_consent()]): `"ask"`, `"defer"` or `"given"`.
#' @param call The frame a refusal reports: the verb's.
#'
#' @return `list` with `pool` and `record`.
#' @noRd
resolve_registered <- function(entry, ask = interactive(), verbose = TRUE,
                               collector = log_open("select_training"), debug = FALSE,
                               consent = "ask", call = rlang::caller_env()) {

  path <- library_cache_path(entry)

  if (file.exists(path)) {

    lib <- read_library_file(path, call = call)

    if (!identical(lib$record$name, entry$name) || !identical(lib$record$version, entry$version)) {

      abort_horizons(c(
        "The cached library at {.path {path}} is not {.val {entry$name}} {entry$version}.",
        "i" = "Delete it; the next draw rebuilds it."
      ), kind = "validation", call = call)

    }

    ## A library cached by an earlier version of horizons was built by an
    ## earlier recipe (another build number, or none, from before #154), or
    ## lacks a field the object contract now requires, or kept no rows. The
    ## cache file is named by the library's name and version only, so it is
    ## rebuilt here.

    meets_contract <- rlang::try_fetch(
      { validate_horizons_data(lib$pool); TRUE },
      horizons_error_validation = function(e) FALSE,
      horizons_error_input      = function(e) FALSE
    )

    if (identical(lib$record$build, entry$build) && meets_contract) {

      if (verbose) {

        cat(paste0("\u251C\u2500 Library ", cli::style_bold(entry$name), " ", entry$version,
                   " (cached). Data: ", entry$title, ". Cite: ",
                   entry$short_cite, ", ", entry$license, ".\n"))

      }

      return(lib)

    }

    library_consent(entry, path, ask = ask, rebuild = TRUE, consent = consent, verbose = verbose, call = call)

    log_note(collector, paste(c(
      "The cached {.val {entry$name}} library at {.path {path}} was built by an earlier version of horizons, so it was rebuilt.",
      if (!is.null(entry$build_note)) "{entry$build_note}"
    ), collapse = " "))

  } else {

    library_consent(entry, path, ask = ask, consent = consent, verbose = verbose, call = call)

  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  clear_stale_builds(entry, dirname(path))

  ## A new build is a new library (its build time is part of every cached
  ## space's key), so spaces cached for an earlier build of this name and
  ## version can never be read again.

  unlink(list.files(dirname(path), full.names = TRUE,
                    pattern = paste0("^", gsub(".", "\\.", paste0(entry$name, "_", entry$version), fixed = TRUE),
                                     "\\.space-[0-9a-f]+\\.qs2$")))

  ## Per-process names, so two sessions building at once never share or
  ## delete each other's files.

  raw_dir <- tempfile(paste0(".raw-", entry$name, "-", entry$version, "-"), tmpdir = dirname(path))
  on.exit(unlink(raw_dir, recursive = TRUE), add = TRUE)

  raw  <- download_sources(entry, raw_dir, verbose = verbose, call = call)
  recipe <- get(entry$recipe, envir = asNamespace("horizons"), mode = "function")
  pool   <- recipe(raw, entry, verbose = verbose)

  record <- library_record(
    "registered",
    name     = entry$name,
    version  = entry$version,
    path     = path,
    citation = entry$citation,
    license  = entry$license,
    built_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    build    = entry$build
  )

  lib <- structure(list(pool    = pool,
                        record  = record,
                        sources = entry$sources[, c("file", "url", "bytes", "md5")]),
                   class = "horizons_library")

  ## Written whole or not at all, so an interrupted write never leaves a
  ## file the next draw would mistake for a finished library, and a failed
  ## one never leaves half a gigabyte behind. A library that cannot be
  ## cached (a full disk, a locked or network filesystem) is still this
  ## draw's.

  not_written <- write_cache_file(lib, path, tmp_prefix = paste0(".", entry$name, "-"))

  if (!is.null(not_written)) {

    log_warning(collector, "skipped", c(
      "The {.val {entry$name}} library was built but could not be cached, so every later draw downloads and builds it again.",
      "x" = "Writing {.path {path}} failed: {not_written}",
      "i" = "Check that {.path {dirname(path)}} is writable and has room for the library, or set {.code options(horizons.cache_dir = )} to a directory that is."
    ))

    if (verbose) cat(paste0("\u251C\u2500 Library ", cli::style_bold(entry$name), " ", entry$version,
                            " built, but not cached\n"))

    lib$record["path"] <- list(NULL)

    return(list(pool = lib$pool, record = lib$record))

  }

  if (verbose) {

    cat(paste0("\u251C\u2500 Library ", cli::style_bold(entry$name), " ", entry$version,
               " built and cached at ", path, " (",
               format(round(file.size(path) / 1e6)), " MB).\n"))

  }

  prime_library_space(lib$pool, lib$record, verbose = verbose, collector = collector, debug = debug)

  list(pool = lib$pool, record = lib$record)

}



#' Remove what a killed build left behind
#'
#' @description
#' A build writes its raw downloads and its output under per-process names
#' and removes them on exit, but a process killed outright (out of memory,
#' most likely, during the build) never runs its exit handlers. Those leave
#' about 0.9 GB each, and every retry would add another set. Anything of this
#' entry's with a build name that is over a day old is removed before a new
#' build starts; a build running in another session is younger than that.
#'
#' @return The removed paths, invisibly.
#' @noRd
clear_stale_builds <- function(entry, dir, max_age_hours = 24) {

  esc     <- function(v) gsub("([.])", "\\\\\\1", v)
  pattern <- paste0("^\\.(raw-", esc(entry$name), "-", esc(entry$version), "-|",
                    esc(entry$name), "-.*\\.qs2\\.tmp$)")
  found   <- list.files(dir, pattern = pattern, all.files = TRUE, full.names = TRUE)

  age   <- difftime(Sys.time(), file.mtime(found), units = "hours")
  stale <- found[!is.na(age) & age > max_age_hours]

  unlink(stale, recursive = TRUE)
  invisible(stale)

}

#' Ask before a registered library's first download
#'
#' @description
#' Says what is about to happen, its size and where it goes, and the credit.
#' Proceeds without asking when `horizons.library_download` is `TRUE`, and
#' then nothing is being asked, so the notice is lines of the verb's tree
#' like any other, silent under `verbose = FALSE`. Otherwise it asks in an
#' interactive session and stops in a non-interactive one, naming the
#' option; there the notice is the question's context, a message shown
#' whatever `verbose` is.
#'
#' The draw in a process of its own cannot ask, so it is given `consent =
#' "defer"`, and stops here with a `horizons_consent_needed` condition
#' carrying `path` and `rebuild`: the session asks, as above, and sends the
#' draw again with `consent = "given"`, which proceeds without a word, since
#' the session has said it (`run_draw()`).
#'
#' @param rebuild `logical.` Whether a cached library from an earlier
#'   build is being replaced, which the message says instead of "not cached
#'   yet", followed by the entry's `build_note`.
#' @param consent `character(1).` `"ask"` (the above), `"defer"` or
#'   `"given"`.
#' @param verbose `logical.` Print the notice as tree lines when the option
#'   has consented.
#' @param call The frame a refusal reports: the verb's.
#' @return `NULL`, invisibly, once consent is given; aborts with
#'   `horizons_error_consent` otherwise.
#' @noRd
library_consent <- function(entry, path, ask = interactive(), rebuild = FALSE,
                            consent = "ask", verbose = TRUE, call = rlang::caller_env()) {

  if (identical(consent, "given")) return(invisible(NULL))

  if (identical(consent, "defer")) {

    rlang::abort("The library's download needs consent, which the session asks for.",
                 class = "horizons_consent_needed", path = path, rebuild = rebuild)

  }

  ## The notice, written once: why the library is built, the download, the
  ## credit and the citation, one line each, for the tree or the question

  mb     <- round(sum(entry$sources$bytes) / 1e6)
  notice <- c(
    if (rebuild) {
      paste(c(cli::format_inline("The cached {.val {entry$name}} library was built by an earlier version of horizons, so it has to be built again."),
              entry$build_note), collapse = " ")
    } else {
      cli::format_inline("The {.val {entry$name}} library is not cached yet.")
    },
    cli::format_inline("horizons will download {mb} MB of public source files, verify them, and build the library in {.path {dirname(path)}}. The raw downloads are removed once it is built."),
    entry$credit,
    cli::format_inline("Please cite: {entry$citation} ({entry$license}).")
  )

  ## Consented by the option: nothing is asked, so the notice is the tree's

  if (isTRUE(getOption("horizons.library_download"))) {

    if (isTRUE(verbose)) {

      cat(paste0(c("\u251C\u2500 ", rep("\u2502  ", length(notice) - 1L)), notice, "\n"), sep = "")

    }

    return(invisible(NULL))

  }

  ### Interpolated as values, so nothing in the credit is read as markup
  cli::cli_inform(c(
    "i" = "{notice[1]}",
    " " = "{notice[2]}",
    " " = "",
    " " = "{notice[3]}",
    " " = "",
    " " = "{notice[4]}",
    " " = ""
  ))

  if (!isTRUE(ask)) {

    abort_horizons(c(
      "Not downloading {.val {entry$name}} without consent.",
      "i" = "Set {.code options(horizons.library_download = TRUE)} to allow it in a non-interactive session."
    ), kind = "input", class = "horizons_error_consent", call = call)

  }

  answer <- utils::askYesNo("Download and build it now?", default = FALSE)

  if (!isTRUE(answer)) {

    abort_horizons("Download of {.val {entry$name}} declined; nothing was written.",
                   kind = "input", class = "horizons_error_consent", call = call)

  }

  invisible(NULL)

}


#' Download and verify a registry entry's source files
#'
#' @param dir [Character.] The directory to download into, inside the cache
#'   directory [resolve_registered()] has made.
#' @param call The frame a refusal reports: the verb's.
#'
#' @return Named character vector of local paths, named by `table`.
#' @noRd
download_sources <- function(entry, dir, verbose = TRUE, call = rlang::caller_env()) {

  dir.create(dir, showWarnings = FALSE)

  ## The default 60 s timeout cannot move 400 MB.

  old <- options(timeout = max(3600, getOption("timeout")))
  on.exit(options(old), add = TRUE)

  src   <- entry$sources
  paths <- stats::setNames(file.path(dir, src$file), src$table)

  for (i in seq_len(nrow(src))) {

    if (verbose) cat(paste0("\u251C\u2500 Downloading ", src$file[i], "...\n"))

    failed <- function(why, parent = NULL) {
      abort_horizons(c(
        "Could not download {.file {src$file[i]}}.",
        "x" = "{why}",
        "i" = "Source: {.url {src$url[i]}}.",
        "i" = "Check the connection, and that {.path {dirname(dir)}} is writable, then run the call again; nothing was cached."
      ), kind = "run", class = "horizons_error_download", parent = parent, call = call)
    }

    status <- rlang::try_fetch(
      utils::download.file(src$url[i], paths[[i]], mode = "wb", quiet = TRUE),
      error = function(e) failed(conditionMessage(e), parent = e)
    )

    if (!identical(as.integer(status), 0L)) failed(paste("status", status))

    md5 <- unname(tools::md5sum(paths[[i]]))

    if (!identical(md5, src$md5[i])) {

      abort_horizons(c(
        "{.file {src$file[i]}} does not match its published checksum.",
        "x" = "MD5 {md5}, expected {src$md5[i]}.",
        "i" = "The source may have changed or the download was corrupted; nothing was cached."
      ), kind = "run", class = "horizons_error_download", call = call)

    }

  }

  paths

}


## ---------------------------------------------------------------------------
## The recipe
## ---------------------------------------------------------------------------

#' Build a library from OSSL's published tables
#'
#' @description
#' The operational definition of an OSSL-derived library, with the
#' surface-only filter removed: every depth is kept, and the site columns of
#' the entry's `site` table are carried as `meta` columns, among them
#' `upper_depth_cm`, so the draw can restrict to topsoil. Rows are the
#' entry's dataset and instrument with a complete spectrum on the entry's
#' grid, a matching lab row and a matching site row.
#'
#' @param raw Named paths: `mir`, `lab`, `site`, already MD5-verified.
#' @param entry A registry entry.
#'
#' @return `horizons_data` with `sample_id`, one `meta` column per site
#'   column whose source the site table holds ([site_value()]), the spectra
#'   on the entry's grid and one response per mapped property present in the
#'   lab table.
#' @noRd
build_ossl_library <- function(raw, entry, verbose = TRUE) {

  f <- entry$filters

  if (verbose) cat("\u251C\u2500 Building the library from the verified sources...\n")

  ## OSSL publishes gzipped CSV. fread() reads .gz only when R.utils is
  ## installed, which horizons does not depend on, so decompress with base R
  ## into the raw directory (the cache's volume, not the session tempdir).

  raw <- vapply(raw, decompress_gz, character(1))

  ## Site: the registered site columns present in this release ---------------

  ## fread() for speed, then plain data.frames: the package is not
  ## data.table-aware, so `[` must not be data.table's. Text is read as text,
  ## so an identifier keeps its digits as published and a date is read by
  ## site_value() rather than by fread().

  site_hdr <- names(data.table::fread(raw[["site"]], nrows = 0))
  sc       <- entry$site[entry$site$source %in% site_hdr, , drop = FALSE]
  text     <- unique(sc$source[sc$type == "character" | !is.na(sc$derive)])

  site     <- read_ossl_table(raw[["site"]], unique(c(f$id_col, sc$source)), character = text)
  site     <- site[!duplicated(site[[f$id_col]]), , drop = FALSE]
  site_ids <- site[[f$id_col]]
  site     <- stats::setNames(
    lapply(seq_len(nrow(sc)), function(i) site_value(site[[sc$source[i]]], sc$type[i], sc$derive[i])),
    sc$column
  )

  ## MIR: check the grid on the header before reading the body ---------------

  hdr       <- names(data.table::fread(raw[["mir"]], nrows = 0))
  spec_cols <- grep(f$spectral_pattern, hdr, value = TRUE)
  need      <- c(f$id_col, f$dataset_col, f$instrument_col)

  wn        <- as.integer(sub(f$spectral_pattern, "\\1", spec_cols))
  keep      <- wn >= f$wn_min & wn <= f$wn_max
  spec_cols <- spec_cols[keep][order(wn[keep])]
  wn        <- sort(wn[keep])

  ## The files are MD5-verified against the registry, so this holds for the
  ## release the entry pins; a column missing from the grid would otherwise
  ## shift every wavenumber name past it.

  if (!identical(wn, seq.int(f$wn_min, f$wn_max, by = f$wn_step))) {

    abort_horizons(
      "The MIR table's grid is not {f$wn_min} to {f$wn_max} by {f$wn_step} cm-1 ({length(wn)} columns found).",
      kind = "internal"
    )

  }

  ## The MIR table holds every OSSL dataset. Reading it whole peaked near
  ## 7 GB, so choose the rows from the three filter columns first, then read
  ## the spectra in chunks and keep only those rows.

  meta <- read_ossl_table(raw[["mir"]], need)
  rows <- which(meta[[f$dataset_col]] %in% f$dataset_value &
                meta[[f$instrument_col]] %in% f$instrument_value)
  rows <- rows[!duplicated(meta[[f$id_col]][rows])]

  spec    <- read_mir_rows(raw[["mir"]], hdr, rows, meta[[f$id_col]][rows], f$id_col, spec_cols)
  mir_ids <- meta[[f$id_col]][rows]
  rm(meta)

  complete <- rowSums(!is.finite(spec)) == 0L
  mir_ids  <- mir_ids[complete]
  spec     <- spec[complete, , drop = FALSE]

  ## Lab: the mapped properties present in this release ----------------------

  lab_hdr <- names(data.table::fread(raw[["lab"]], nrows = 0))
  pm      <- entry$properties[entry$properties$source %in% lab_hdr, , drop = FALSE]
  lab     <- read_ossl_table(raw[["lab"]], c(f$id_col, pm$source))
  lab     <- lab[!duplicated(lab[[f$id_col]]), , drop = FALSE]
  names(lab) <- c("sample_id", pm$property)

  ## Join on id: spectra with a lab row and a site row -----------------------
  ## In radix order, which no locale changes, so a library's rows are in the
  ## same order wherever it is built, as the record's id hashes sort

  ids <- sort(Reduce(intersect, list(mir_ids, lab$sample_id, site_ids)), method = "radix")

  ## The registry's filters select the rows the release it pins holds; an
  ## empty join would otherwise build a library of no rows.

  if (!length(ids)) {

    abort_horizons("No rows survive the filters and the join.", kind = "internal")

  }

  at   <- match(ids, mir_ids)
  spec <- spec[at, , drop = FALSE]
  colnames(spec) <- paste0("wn_", wn)

  at_site <- match(ids, site_ids)

  df <- data.frame(sample_id = ids,
                   list2DF(lapply(site, `[`, at_site), nrow = length(ids)),
                   spec, check.names = FALSE, stringsAsFactors = FALSE)
  rm(spec)

  lab <- lab[match(ids, lab$sample_id), , drop = FALSE]

  ## standardize() on the native grid moves no values; it records the axis
  ## and how it was standardized, which the draw compares with the targets'.

  build <- function() {

    pool <- spectra(df, id_col = "sample_id")
    pool <- standardize(pool, resample = f$wn_step, trim = c(f$wn_min, f$wn_max),
                        baseline = isTRUE(f$baseline))
    add_response(pool, lab, variable = pm$property)

  }

  if (verbose) return(build())

  utils::capture.output(pool <- build())
  pool

}


#' Read selected columns of an OSSL table as a plain data.frame
#'
#' @param cols [Character.] The columns to read.
#' @param character [Character.] Those of `cols` to read as text whatever
#'   they hold; the rest take the type fread() finds.
#' @noRd
read_ossl_table <- function(path, cols, character = NULL) {

  classes <- if (length(character)) list(character = character)

  as.data.frame(data.table::fread(path, select = cols, colClasses = classes, showProgress = FALSE))

}


## ---------------------------------------------------------------------------
## Site columns
## ---------------------------------------------------------------------------

#' A site column's values, in the registry's type
#'
#' @description
#' Empty text is missing. A column with a `derive` rule is read from OSSL's
#' text by that rule: `"year"` takes the year of an ISO date, and
#' `"soil_order"`, `"great_group"`, `"master_horizon"` and
#' `"texture_class"` read a category from the free text by the published
#' rules (see [soil_order_of()], [master_horizon_of()],
#' [texture_class_of()]); text a rule cannot read is missing.
#'
#' @param x The source column as read.
#' @param type `character(1).` `"numeric"`, `"integer"` or `"character"`.
#' @param derive `character(1).` A rule, or `NA` for the value as read.
#'
#' @return A vector of `type`, as long as `x`.
#' @noRd
site_value <- function(x, type, derive = NA_character_) {

  if (is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_

  if (!is.na(derive)) {

    x <- switch(derive,
      year           = year_of(x),
      soil_order     = soil_order_of(x),
      great_group    = great_group_of(x),
      master_horizon = master_horizon_of(x),
      texture_class  = texture_class_of(x),
      abort_horizons("The registry names a site rule horizons does not have: {.val {derive}}.",
                     kind = "internal")
    )

  }

  switch(type,
    numeric   = as.numeric(x),
    integer   = as.integer(x),
    character = as.character(x),
    abort_horizons("The registry names a site column type horizons does not have: {.val {type}}.",
                   kind = "internal")
  )

}


#' The year of an ISO 8601 date written as text
#' @return `integer`; `NA` where `x` does not start with a date.
#' @noRd
year_of <- function(x) {

  x   <- as.character(x)
  out <- rep(NA_integer_, length(x))
  ok  <- !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)

  out[ok] <- as.integer(substr(x[ok], 1L, 4L))
  out

}


## The soil orders by the formative element that ends their great groups'
## names (Soil Survey Staff, Keys to Soil Taxonomy), longest element first,
## so an ending is matched by the longest element it carries.
SOIL_ORDER_ELEMENTS <- c(
  alf = "Alfisols", and = "Andisols", ent = "Entisols", ept = "Inceptisols",
  ist = "Histosols", oll = "Mollisols", ult = "Ultisols", ert = "Vertisols",
  id  = "Aridisols", el = "Gelisols", od = "Spodosols", ox = "Oxisols"
)

#' The great group a USDA classification names, as one lower-case word
#'
#' @description
#' The last word of the classification ("Fine-loamy, mixed, mesic Typic
#' Argiustolls" gives "argiustoll"), lower-cased, with a plural "s" dropped.
#' A classification names a great group only in its subgroup, which is two
#' words or more after the family's last comma ("mesic Typic Argiustolls",
#' or "Typic Argiustoll" alone), so one whose last comma-separated part is a
#' single word ends in a family class ("Isotic, frigid") and gives `NA`.
#' Whether the word is a great group is for [soil_order_of()] to say.
#' @noRd
great_group_word <- function(taxonomy) {

  last <- trimws(sub(".*,", "", trimws(taxonomy)))
  word <- sub("s$", "", tolower(sub(".*\\s", "", last)))

  ifelse(grepl("\\s", last), word, NA_character_)

}

#' The soil order of a USDA classification
#'
#' @description
#' From the great group, the classification's last word, by the formative
#' element of its order that ends it (`SOIL_ORDER_ELEMENTS`). A
#' classification with no subgroup ([great_group_word()]), or whose last
#' word ends in no order's element, names no great group ("Coarse-silty,
#' mixed, mesic", "Isotic, frigid") and has no order.
#'
#' @param taxonomy `character.` OSSL's `pedon.taxa_usda_txt`.
#' @return `character`: the order as Soil Taxonomy writes it ("Mollisols"),
#'   or `NA`.
#' @noRd
soil_order_of <- function(taxonomy) {

  word  <- great_group_word(taxonomy)
  order <- rep(NA_character_, length(word))

  for (element in names(SOIL_ORDER_ELEMENTS)) {

    hit <- is.na(order) & !is.na(word) & endsWith(word, element)
    order[hit] <- SOIL_ORDER_ELEMENTS[[element]]

  }

  order

}

#' The great group of a USDA classification
#'
#' @description
#' The classification's last word, named as Soil Taxonomy names a great
#' group: capitalized and plural ("Typic Argiustoll" gives "Argiustolls"),
#' and an Oxisol's great group unchanged in the plural ("Hapludox"). `NA`
#' where [soil_order_of()] finds no order.
#' @noRd
great_group_of <- function(taxonomy) {

  word   <- great_group_word(taxonomy)
  order  <- soil_order_of(taxonomy)
  plural <- ifelse(order %in% "Oxisols", "", "s")
  name   <- paste0(toupper(substr(word, 1L, 1L)), substr(word, 2L, nchar(word)), plural)

  ifelse(is.na(order), NA_character_, name)

}


## The master horizons (Soil Survey Staff, Keys to Soil Taxonomy).
MASTER_HORIZONS <- c("O", "A", "E", "B", "C", "R", "L", "W", "M")

#' The master horizon of a horizon designation
#'
#' @description
#' The designation's first letter once any discontinuity number is dropped
#' ("2Bt" gives "B"), with the caret that marks human-transported material
#' after it ("^Au" and "2^C1" give "A" and "C"), when it is a master
#' horizon. A transitional horizon takes its first letter ("AB" gives "A").
#' Anything else is `NA`.
#'
#' @param designation `character.` OSSL's `horizon.designation_usda_txt`.
#' @return `character`, one of `MASTER_HORIZONS` or `NA`.
#' @noRd
master_horizon_of <- function(designation) {

  first <- substr(sub("^[0-9]*\\^?", "", trimws(designation)), 1L, 1L)

  ifelse(first %in% MASTER_HORIZONS, first, NA_character_)

}


## The twelve USDA texture classes (Soil Survey Staff, Soil Survey Manual),
## and the words that modify a class without changing it: every texture
## modifier on USDA's list (NASIS's texture modifiers, which are the Field
## Book's tables with shelly besides), and the ones USDA has retired, which
## older descriptions use, except "stratified", which describes a layer of
## several textures. A composite modifier ("gravelly-artifactual") is two of
## them, and a retired one may carry an asterisk ("mucky*"). "fine",
## "medium" and "coarse" name the size of the gravel, and "fine" and
## "coarse" the sand sizes too, a subclass of the class.
TEXTURE_CLASSES <- c(
  "sand", "loamy sand", "sandy loam", "loam", "silt loam", "silt", "sandy clay loam",
  "clay loam", "silty clay loam", "sandy clay", "silty clay", "clay"
)
TEXTURE_MODIFIERS <- c(
  ## Degrees, and sizes
  "very", "extremely", "fine", "medium", "coarse",
  ## Rock and pararock fragments, shells and artifacts
  "gravelly", "cobbly", "stony", "bouldery", "channery", "flaggy",
  "paragravelly", "paracobbly", "parastony", "parabouldery", "parachannery", "paraflaggy",
  "shelly", "artifactual",
  ## Compositional: volcanic, organic, highly organic, limnic and other
  "ashy", "hydrous", "medial", "grassy", "herbaceous", "mossy", "woody",
  "highly organic", "mucky", "peaty", "coprogenous", "diatomaceous", "marly",
  "cemented", "gypsiferous", "permanently frozen",
  ## Retired
  "angular", "cherty", "cindery", "gritty", "hemic", "indurated", "shaly", "slaty"
)

#' The USDA texture class of a layer's texture
#'
#' @description
#' Lower-cased, with `TEXTURE_MODIFIERS` removed ("Very gravelly Fine sandy
#' loam" gives "sandy loam", "Gravelly-artifactual Loam" gives "loam"), then
#' one of `TEXTURE_CLASSES`. A term used in lieu of texture ("Muck", "Peat",
#' "Bedrock"), a range of classes ("Silt loam to loam") and a stratified
#' texture are no texture class and are `NA`.
#'
#' @param texture `character.` OSSL's `layer.texture_usda_txt`.
#' @return `character`, one of `TEXTURE_CLASSES` or `NA`.
#' @noRd
texture_class_of <- function(texture) {

  words <- paste0("\\b(", paste(TEXTURE_MODIFIERS, collapse = "|"), ")\\b")
  class <- gsub(words, "", gsub("[*-]", " ", tolower(trimws(texture))))
  class <- gsub("\\s+", " ", trimws(class))

  ifelse(class %in% TEXTURE_CLASSES, class, NA_character_)

}


#' Decompress a .gz file next to itself with base R
#'
#' @description
#' The source is left as it is. A registered library's build decompresses
#' into the per-process raw directory under the cache, which is removed
#' whole when the build ends, so nothing is left behind.
#'
#' @return The path to read: the decompressed file, or `path` unchanged when
#'   it is not gzipped.
#' @noRd
decompress_gz <- function(path) {

  if (!grepl("\\.gz$", path)) return(path)

  out <- sub("\\.gz$", "", path)
  inp <- gzfile(path, "rb")
  on.exit(close(inp), add = TRUE)
  con <- file(out, "wb")
  on.exit(close(con), add = TRUE)

  repeat {

    chunk <- readBin(inp, what = "raw", n = 16L * 1024L^2)
    if (!length(chunk)) break
    writeBin(chunk, con)

  }

  out

}


#' Read the spectra of chosen rows of the MIR table, a chunk at a time
#'
#' @param rows Integer data-row numbers (1 is the first row after the
#'   header), increasing.
#' @param ids The id of each chosen row, as the first pass read it; every
#'   chunk's ids are checked against it, so a misaligned read stops rather
#'   than pairing spectra with the wrong lab rows.
#'
#' @return Numeric matrix, `length(rows)` by `length(spec_cols)`, columns in
#'   `spec_cols` order.
#' @noRd
read_mir_rows <- function(path, hdr, rows, ids, id_col, spec_cols, chunk = 5000L) {

  cols <- sort(match(c(id_col, spec_cols), hdr))
  out  <- matrix(NA_real_, nrow = length(rows), ncol = length(spec_cols))

  n_rows <- max(rows)
  starts <- seq.int(1L, n_rows, by = chunk)

  for (a in starts) {

    b    <- min(a + chunk - 1L, n_rows)
    want <- which(rows >= a & rows <= b)

    if (!length(want)) next

    x  <- read_mir_chunk(path, a, b, hdr, cols)
    at <- rows[want] - a + 1L

    ## A chunk read out of order would pair spectra with the wrong lab rows,
    ## silently

    if (!identical(as.character(x[[id_col]][at]), as.character(ids[want]))) {

      abort_horizons("The MIR table's rows {a} to {b} did not read back in the order the first pass saw.",
                     kind = "internal")

    }

    out[want, ] <- as.matrix(x[at, spec_cols, drop = FALSE])

  }

  out

}


#' Read one chunk of the MIR table's data rows
#'
#' @description
#' The one place the chunked read calls `data.table::fread()`, so a test can
#' rebind it and reach the row-order check in [read_mir_rows()].
#'
#' @param a,b [Integer.] The first and last data rows (1 is the first row
#'   after the header).
#' @param hdr [Character.] The table's header.
#' @param cols [Integer.] The columns to read, by position.
#'
#' @return `data.frame` of rows `a` to `b`, named by `hdr[cols]`.
#' @noRd
read_mir_chunk <- function(path, a, b, hdr, cols) {

  x <- as.data.frame(data.table::fread(path, skip = a, nrows = b - a + 1L, header = FALSE,
                                       select = cols, showProgress = FALSE))
  names(x) <- hdr[cols]
  x

}
