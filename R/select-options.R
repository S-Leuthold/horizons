# R/select-options.R
# Options on a registered library. `library = kssl(...)` in select_training()
# names the same registered library as `library = "kssl"` and carries what is
# asked of it: filters on its columns, which limit the rows a draw can take,
# and KSSL's carbonate convention. The object holds no data and no
# environment, so it costs nothing to send to the draw's process or to keep
# on a training set's record.
#
# A filter is captured as dplyr::filter() captures one and stored as data: a
# call whose leaves are the library's column names and plain values, every
# other part of what the user wrote evaluated when the constructor is called.
# One checker, check_library_options(), reads that stored form, so the
# constructor and select_training()'s door refuse the same things; the draw
# evaluates the filters with filter_pass(), where only the subset's functions
# can be found.


## ---------------------------------------------------------------------------
## The subset
## ---------------------------------------------------------------------------

## The functions a filter can use on a column, and nothing else: comparisons,
## a set, a closed range, a missing value, and the logical operators.
## Parentheses are dropped as a filter is stored, so a stored filter holds
## none, but one built by hand may.
FILTER_COMPARISONS <- c("<", "<=", ">", ">=", "==", "!=")
FILTER_ORDERINGS   <- c("<", "<=", ">", ">=")
FILTER_FUNCTIONS   <- c(FILTER_COMPARISONS, "%in%", "between", "is.na", "&", "|", "!", "(")

## The same list, as a refusal says it
FILTER_FUNCTIONS_TEXT <- "<, <=, >, >=, ==, !=, %in%, between(), is.na(), &, |, ! and parentheses"

## The values of `missing_carbonate`, the default first
MISSING_CARBONATE <- c("na", "zero")

## The values a category read from OSSL's text can hold, by the site table's
## rule for it, where the rule's values are a fixed list: the soil orders,
## the master horizons and the texture classes, as the build writes them. A
## great group has no fixed list.
CATEGORY_VALUES <- list(
  soil_order     = sort(unique(unname(SOIL_ORDER_ELEMENTS)), method = "radix"),
  master_horizon = MASTER_HORIZONS,
  texture_class  = TEXTURE_CLASSES
)


## ---------------------------------------------------------------------------
## kssl()
## ---------------------------------------------------------------------------

#' Options on the KSSL library
#'
#' @description
#' `kssl()` names the registered KSSL library, as `library = "kssl"` does in
#' [select_training()], and carries options for the draw: filters on the
#' library's columns, which limit the rows a training set can be drawn from,
#' and KSSL's carbonate convention. It returns a small object naming the
#' library and its options. The object holds no data, downloads nothing and
#' does nothing until `select_training()` receives it, which reads or builds
#' the library as it does for `"kssl"`. `kssl()` with no arguments draws
#' exactly what `"kssl"` draws.
#'
#' @details
#' **Filters.** Each argument in `...` is a condition on the library's
#' columns, written as in `dplyr::filter()`, and a row can be drawn only
#' where every condition is `TRUE`. A condition compares a column with a
#' value or with another column (`==`, `!=`, and for numbers `<`, `<=`, `>`,
#' `>=`), tests a column against a set of values (`column %in% values`) or
#' a column of numbers against a range (`between(column, low, high)`, both
#' ends included), or asks whether it is missing (`is.na(column)`), and
#' conditions combine with `&`, `|`, `!` and parentheses. Text is matched,
#' never ordered: a column of text takes `==`, `!=`, `%in%` and `is.na()`,
#' since text orders as text (`layer_id`, a number written as text, would
#' put "9" after "25000"). Nothing else can be used on a column: no
#' arithmetic, no other function and no matching of part of a text, so the
#' categories below are matched whole, as in
#' `soil_order %in% c("Mollisols", "Alfisols")`. A
#' row where a condition is `NA`, because the column is missing there, is
#' not drawn, as in `filter()`. `%in%` is `FALSE` on a missing value, as in
#' R, and `is.na(oc) | oc < 7` keeps the rows with no organic carbon.
#'
#' **Columns and values.** A name in a filter that is a column of the
#' library is that column, even when a variable has the same name;
#' `.env$name` reads the variable and `.data$name` the column, as in dplyr.
#' Every part of a filter that names no column is evaluated when `kssl()` is
#' called, in the caller's environment, and stored as its value: with
#' `limit <- 7`, `kssl(oc < limit)` stores `oc < 7`. So the options hold
#' nothing of the session, and they print, apply and are recorded on the
#' training set as stored. A value is numbers or text (a factor is read as
#' its text) with no missing value, and a comparison takes one value. Text
#' is compared with a column of text, and numbers with a column of numbers.
#'
#' **Checked before anything is downloaded.** `kssl()` checks every filter
#' against the columns horizons records of the library, and refuses a name
#' that is neither a column nor a variable, a function outside those above,
#' a value that is not numbers or text, text compared with numbers, a column
#' of text ordered, a value a category does not hold (below), and a named
#' argument in `...` (`oc = 7` for `oc == 7`), with one
#' `horizons_error_input` that lists each. `select_training()` checks the
#' object again at its door.
#'
#' **Filters limit the draw, not the similarity space.** A filter works as
#' `depth` does in `select_training()`: the similarity space is fitted on the
#' whole library, the population that defines what similar soil means, and
#' a filter says which of its rows may be drawn. The space and its cache are
#' the ones an unfiltered draw uses; the draw, the twin reference and the
#' resemblance check see only the rows that pass, and `scope = "global"`
#' returns them. A filter combines with `depth`: a row can be drawn when it
#' passes the depth rule and every filter, so `kssl(upper_depth_cm < 30)`
#' under `depth = "all"` draws what `depth = "topsoil"` draws. A filter on a
#' property being drawn (`kssl(oc < 7)` for `oc`) limits the training set's
#' range of that property too. On 300 KSSL topsoil targets drawing 100
#' neighbors each for organic carbon, filters that left out a fifth and two
#' fifths of the library drew a median of 87% per target of the neighbors a
#' space fitted on the remaining rows alone would have drawn.
#'
#' **The columns a filter can name.** The library's id, the site columns
#' horizons keeps from OSSL's site table, and its properties, with the rows
#' of the library's 76,813 that hold a value:
#'
#' | Column | What it holds | Type | Unit | Rows |
#' |:---|:---|:---|:---|---:|
#' | `sample_id` | OSSL's layer id, the library's sample id | character | | 76,813 |
#' | `upper_depth_cm` | Upper depth of the layer | numeric | cm | 76,392 |
#' | `lower_depth_cm` | Lower depth of the layer | numeric | cm | 73,731 |
#' | `longitude` | Longitude of the sampling point | numeric | decimal degrees, WGS84 | 38,559 |
#' | `latitude` | Latitude of the sampling point | numeric | decimal degrees, WGS84 | 38,559 |
#' | `county_longitude` | Longitude of the county's centroid | numeric | decimal degrees, WGS84 | 73,513 |
#' | `county_latitude` | Latitude of the county's centroid | numeric | decimal degrees, WGS84 | 73,513 |
#' | `soil_order` | Soil order of the pedon (below) | character | | 36,429 |
#' | `great_group` | Great group of the pedon (below) | character | | 36,429 |
#' | `master_horizon` | Master horizon of the layer (below) | character | | 59,011 |
#' | `texture_class` | USDA texture class of the layer (below) | character | | 31,125 |
#' | `observation_year` | Year OSSL records for the observation | integer | year | 76,813 |
#' | `project` | KSSL project | character | | 76,813 |
#' | `site_id` | OSSL's site id, shared by a pedon's layers | character | | 76,813 |
#' | `layer_id` | KSSL's layer number | character | | 76,813 |
#'
#' The point and the county's centroid are two pairs, and 3,300 rows have
#' neither. A filter chooses between them: the point where there is one,
#' else the centroid, is `between(latitude, 35, 45) | (is.na(latitude) &
#' between(county_latitude, 35, 45))`.
#'
#' The properties are OSSL's laboratory columns, in OSSL's units:
#'
#' | Column | OSSL column | Unit | Rows |
#' |:---|:---|:---|---:|
#' | `clay` | `clay.tot_usda.a334_w.pct` | % w/w | 50,007 |
#' | `sand` | `sand.tot_usda.c60_w.pct` | % w/w | 50,012 |
#' | `silt` | `silt.tot_usda.c62_w.pct` | % w/w | 50,013 |
#' | `total_carbon` | `c.tot_usda.a622_w.pct` | % w/w | 76,595 |
#' | `oc` | `oc_usda.c729_w.pct` | % w/w | 75,929 |
#' | `carbonate` | `caco3_usda.a54_w.pct` | % w/w | 27,476 |
#' | `total_nitrogen` | `n.tot_usda.a623_w.pct` | % w/w | 76,594 |
#' | `ph` | `ph.h2o_usda.a268_index` | pH | 52,867 |
#' | `cec` | `cec_usda.a723_cmolc.kg` | cmolc/kg | 53,227 |
#' | `calcium` | `ca.ext_usda.a722_cmolc.kg` | cmolc/kg | 53,232 |
#' | `magnesium` | `mg.ext_usda.a724_cmolc.kg` | cmolc/kg | 53,232 |
#' | `potassium` | `k.ext_usda.a725_cmolc.kg` | cmolc/kg | 53,230 |
#' | `sodium` | `na.ext_usda.a726_cmolc.kg` | cmolc/kg | 53,230 |
#' | `iron_total` | `fe.dith_usda.a66_w.pct` | % w/w | 31,138 |
#' | `aluminum_total` | `al.dith_usda.a65_w.pct` | % w/w | 31,135 |
#'
#' **The four categories.** OSSL publishes the pedon's classification, the
#' horizon designation and the texture as free text (3,375, 2,749 and 1,007
#' distinct strings on the library's rows). When it builds the library,
#' horizons reads a category from each by the published rules (Soil Survey
#' Staff 2022; Soil Science Division Staff 2017; Schoeneberger et al. 2012)
#' and keeps the categories in place of the text. Text a rule cannot read is
#' `NA`.
#'
#' * `soil_order`: the great group is the classification's last word, in a
#'   subgroup of two words or more after the family's last comma
#'   ("Fine-loamy, mixed, mesic Typic Argiustolls" gives Argiustolls), and
#'   its order is the one whose formative element ends it, the longest
#'   first: alf Alfisols, and Andisols, id Aridisols, el Gelisols, ent
#'   Entisols, ept Inceptisols, ist Histosols, oll Mollisols, od Spodosols,
#'   ox Oxisols, ult Ultisols, ert Vertisols. The values are the orders'
#'   names as Soil Taxonomy writes them ("Mollisols"). A classification with
#'   no great group, a family alone ("Coarse-silty, mixed, mesic", "Isotic,
#'   frigid"), has none: 36,429 of the 36,487 rows with a classification
#'   have an order.
#' * `great_group`: that last word as Soil Taxonomy names a great group,
#'   capitalized and plural ("Typic Argiustoll" gives "Argiustolls"; an
#'   Oxisol's is the same in the plural, "Hapludox"), on the rows with an
#'   order.
#' * `master_horizon`: the designation's first letter once a discontinuity
#'   number, and the caret that marks human-transported material, are
#'   dropped ("2Bt" gives "B", "^Au" gives "A"), when it is one of O, A, E,
#'   B, C, R, L, W and M, so a transitional horizon takes its first letter
#'   ("AB" gives "A"): 59,011 of the 59,077 rows with a designation.
#' * `texture_class`: the texture lower-cased, with every USDA texture
#'   modifier removed, the words that modify a class without changing it
#'   (rock and pararock fragment modifiers such as gravelly and very
#'   paracobbly, compositional ones such as mucky, highly organic and
#'   gypsiferous, the ones USDA has retired, and the sand sizes fine and
#'   coarse), when what is left is one of the twelve USDA classes, as USDA
#'   writes them ("silt loam"): 31,125 of the 33,773 rows with a texture. Of
#'   the 2,648 without a class, 1,917 hold a term used in lieu of texture
#'   ("muck", "peat", "slightly decomposed plant material", "bedrock"), 586 a
#'   range of classes ("silt loam to loam"), 128 a stratified texture, and
#'   17 something else, most of them abbreviations ("sil").
#'
#' A filter matches a category whole, ignoring case. A value it matches
#' `soil_order`, `master_horizon` or `texture_class` with is stored as the
#' category writes it, so `kssl(soil_order == "mollisols")` stores
#' `soil_order == "Mollisols"`, and a value the category does not hold in
#' any case ("Molisols", "Ap") is refused when `kssl()` is called, with the
#' values it holds. The great groups are not a fixed list, so a `great_group`
#' value is not checked; it is stored as the great groups are written, with
#' a capital first letter and the rest in lower case ("argiustolls" is
#' stored "Argiustolls"). The columns hold the categories as published.
#'
#' A user who needs the text itself, a horizon's suffixes or the taxonomic
#' family can join it from KSSL's own data, or from OSSL's site table, by
#' `layer_id`, KSSL's layer number, which a drawn training set carries.
#'
#' **KSSL's carbonate convention.** KSSL measures carbonate (as calcium
#' carbonate) only on calcareous samples, so a missing carbonate usually
#' means a soil with none. The library holds carbonate on 27,476 of its
#' 76,813 rows, never as 0. `missing_carbonate = "zero"` applies the
#' convention: a missing carbonate is set to 0 where total carbon and
#' organic carbon were both measured, and stays missing otherwise. It fills
#' 49,253 rows, and a draw for `carbonate` then reaches 76,729 rows in place
#' of 27,476 (45,928 topsoil rows in place of 13,590). The training set's
#' `carbonate` holds the zeros, and the draw's log notes how many rows were
#' filled. The data bear the convention out on nearly every row it fills:
#' on 99.8% of them total carbon exceeds organic carbon by 0.005% w/w or
#' less, so organic carbon accounts for the carbon measured. On 81 of them
#' (0.16%), total carbon exceeds organic carbon by more than 0.6% w/w, the
#' carbon in 5% calcium carbonate, which suggests carbonate that was present
#' but not measured; none of the 81 has a measured pH above 7.8, and the
#' convention sets them to 0 as well. Filters read the filled values, so
#' `kssl(carbonate < 1, missing_carbonate = "zero")` keeps the soils with
#' none, and a PLS similarity space fitted against `carbonate` reads them
#' too. Inorganic carbon is 0.12 times calcium carbonate (the carbon
#' fraction of CaCO3), so a model of `carbonate` predicts inorganic carbon
#' once its predictions are multiplied by 0.12.
#'
#' @param ... Filters: conditions on the library's columns, as in
#'   `dplyr::filter()` (see "Filters" and "The columns a filter can name").
#'   A row is drawn only where every one is `TRUE`. Each is checked, and
#'   stored with its values in place, when `kssl()` is called. Named
#'   arguments are refused.
#' @param missing_carbonate `character.` `"na"` leaves a missing carbonate
#'   missing, as KSSL publishes it; `"zero"` sets it to 0 where total carbon
#'   and organic carbon were both measured (see "KSSL's carbonate
#'   convention"). Default: `"na"`.
#'
#' @return A `horizons_library_options` object, to pass as
#'   `select_training()`'s `library`: a list of the library's `name`
#'   (`"kssl"`), its `filters` (each a call on the library's columns with
#'   its values in place) and `missing_carbonate`. It prints the library and
#'   its options as they will be applied.
#'
#' @references
#' Safanelli, J. L., Hengl, T., Parente, L. L., Minarik, R., Bloom, D. E.,
#' Todd-Brown, K., Gholizadeh, A., Mendes, W. de S., & Sanderman, J. (2025).
#' Open Soil Spectral Library (OSSL): Building reproducible soil calibration
#' models through open development and community engagement. *PLOS ONE*,
#' 20(1), e0296545. \doi{10.1371/journal.pone.0296545}
#'
#' Schoeneberger, P. J., Wysocki, D. A., Benham, E. C., & Soil Survey Staff
#' (2012). *Field Book for Describing and Sampling Soils*, version 3.0.
#' USDA Natural Resources Conservation Service, National Soil Survey Center,
#' Lincoln, NE.
#'
#' Soil Science Division Staff (2017). *Soil Survey Manual*. C. Ditzler, K.
#' Scheffe and H. C. Monger (eds.). USDA Handbook 18. Government Printing
#' Office, Washington, D.C.
#'
#' Soil Survey Staff (2022). *Keys to Soil Taxonomy*, 13th edition. USDA
#' Natural Resources Conservation Service.
#'
#' @seealso [select_training()], whose `library` takes the object, and its
#'   `depth`, which a filter combines with.
#'
#' @examples
#' # Checked and stored here; nothing is downloaded until select_training()
#' kssl(oc < 7, master_horizon == "A")
#'
#' # A variable is stored as its value
#' orders <- c("Mollisols", "Alfisols")
#' kssl(soil_order %in% orders, upper_depth_cm < 30)
#'
#' # A latitude band: the sampling point where there is one, else the
#' # county's centroid
#' kssl(between(latitude, 35, 45) | (is.na(latitude) & between(county_latitude, 35, 45)))
#'
#' # KSSL's carbonate convention, so a draw for carbonate reaches soils
#' # with none
#' kssl(missing_carbonate = "zero")
#'
#' \dontrun{
#' # The first draw downloads and builds the library (about 436 MB)
#' training <- targets |>
#'   select_training(kssl(missing_carbonate = "zero"), properties = "carbonate")
#'
#' mollisols <- targets |>
#'   select_training(kssl(soil_order == "Mollisols"), properties = "oc")
#' }
#'
#' @export
kssl <- function(..., missing_carbonate = c("na", "zero")) {

  library_options("kssl", rlang::enquos(...), missing_carbonate = missing_carbonate)

}


## ---------------------------------------------------------------------------
## The options object
## ---------------------------------------------------------------------------

#' Options on a registered library
#'
#' @description
#' What each registered library's constructor calls: translates the filters
#' to their stored form ([translate_filter()]), writes the values they match
#' a category with as the category writes them ([category_forms()]),
#' resolves `missing_carbonate`
#' as `select_training()` resolves `depth` (a value of the choices, or the
#' first of several), and checks the object it builds with the checker the
#' door uses ([check_library_options()]). Every problem with the filters and
#' the options is one input error. A second registered library needs its
#' constructor and its registry entry, and nothing here.
#'
#' `select_training()`'s door makes a registered library given by name into
#' `library_options(name)`, so the draw sees one form of a registered
#' library.
#'
#' @param name `character(1).` A registered library's name.
#' @param filters `list.` The filters as quosures ([rlang::enquos()]), or an
#'   empty list.
#' @param missing_carbonate `character.` As [kssl()] takes it.
#' @param call The frame a refusal reports: the constructor's.
#'
#' @return A `horizons_library_options`: `list(name, filters,
#'   missing_carbonate)`, `filters` a list of calls whose leaves are the
#'   library's column names and plain values.
#' @noRd
library_options <- function(name, filters = list(), missing_carbonate = "na",
                            call = rlang::caller_env()) {

  registry <- library_registry()
  entry    <- registry[[name]]

  if (is.null(entry)) {

    abort_horizons("Options were asked for {.val {name}}, which is not a registered library.",
                   kind = "internal")

  }

  cols    <- library_columns(entry)
  columns <- cols$column

  ## A named filter is a mistyped `==` or an argument the constructor does
  ## not have; the rest are translated to their stored form

  given    <- names(filters) %||% rep("", length(filters))
  named    <- nzchar(given)
  findings <- vapply(which(named), function(i) named_filter_finding(given[i], filters[[i]], columns, name),
                     character(1))

  translated <- lapply(filters[!named], translate_filter, columns = columns, library = name)
  findings   <- c(findings, unlist(lapply(translated, `[[`, "findings")))
  stored     <- Filter(Negate(is.null), lapply(translated, `[[`, "filter"))
  stored     <- lapply(stored, category_forms, cols = cols)

  if (is.character(missing_carbonate) && length(missing_carbonate) >= 1L &&
      all(missing_carbonate %in% MISSING_CARBONATE)) {

    missing_carbonate <- missing_carbonate[1]

  }

  x <- structure(list(name = name, filters = unname(stored), missing_carbonate = missing_carbonate),
                 class = "horizons_library_options")

  findings <- c(findings, check_library_options(x, registry))

  if (length(findings)) {

    abort_findings(findings, "The options failed {length(findings)} check{?s}.",
                   kind = "input", call = call)

  }

  x

}


#' Check a library's options as stored
#'
#' @description
#' The one checker of a `horizons_library_options`, run by the constructor on
#' the object it builds and by `select_training()`'s door on the object it
#' receives, so an object built by hand, edited, or saved by another version
#' of horizons is refused before anything is downloaded and never reaches
#' the draw. It checks the fields, that the name is a registered library,
#' that each filter is a condition of the subset on the library's columns
#' with plain values of the columns' types ([filter_findings()]), and the
#' carbonate setting.
#'
#' @param x A `horizons_library_options`.
#' @param registry The registry, [library_registry()].
#'
#' @return `character`: one finding per problem, rendered, none when `x`
#'   passes.
#' @noRd
check_library_options <- function(x, registry = library_registry()) {

  fields <- c("name", "filters", "missing_carbonate")

  if (!is.list(x) || !identical(names(x), fields)) {

    held <- if (is.list(x) && length(names(x))) {
      cli::format_inline("the fields {.field {names(x)}}")
    } else {
      cli::format_inline("{.obj_type_friendly {unclass(x)}}")
    }

    return(cli::format_inline(
      "{.arg library} holds {held}, not the fields {.field {fields}}; make it again with its library's constructor, such as {.fn kssl}"
    ))

  }

  if (!rlang::is_string(x$name) || !x$name %in% names(registry)) {

    named <- if (rlang::is_string(x$name)) cli::format_inline("{.val {x$name}}") else
      cli::format_inline("{.obj_type_friendly {x$name}}")

    return(cli::format_inline(
      "{.arg library} holds options for {named}, which is not a registered library ({.val {names(registry)}})"
    ))

  }

  findings <- character()

  if (!is.list(x$filters) || is.object(x$filters)) {

    findings <- c(findings, cli::format_inline(
      "{.arg library}'s filters must be a list of conditions, not {.obj_type_friendly {x$filters}}; make it again with {.fn {x$name}}"
    ))

  } else {

    cols <- library_columns(registry[[x$name]])

    for (f in x$filters) findings <- c(findings, filter_findings(f, cols, x$name))

  }

  mc <- x$missing_carbonate

  if (!rlang::is_string(mc) || !mc %in% MISSING_CARBONATE) {

    given <- if (rlang::is_string(mc)) cli::format_inline("{.val {mc}}") else cli::format_inline("{.obj_type_friendly {mc}}")

    findings <- c(findings, cli::format_inline(
      "{.arg missing_carbonate} must be {.or {.val {MISSING_CARBONATE}}}, not {given}"
    ))

  }

  findings

}


## ---------------------------------------------------------------------------
## Translating a filter to its stored form
## ---------------------------------------------------------------------------

#' Translate one filter to its stored form
#'
#' @description
#' Walks the expression once, as `dplyr::filter()` would read it against the
#' library. A name that is a library column stays a symbol, whatever the
#' caller's environment binds (the column wins, as in dplyr); `.data$x` and
#' `.data[["x"]]` are the column `x`. A part that names no column is
#' evaluated in the quosure's environment, where `.env$x` is the caller's
#' `x`, and replaced by its value, which must be numbers or text with no
#' `NA` ([value_problem()]); text is stored without its class. Parentheses
#' are dropped, `dplyr::between` and `base::` calls of the subset lose their
#' namespace, and `between()`'s named arguments are put in order. A call to
#' a function outside the subset is left as written, for
#' [filter_findings()] to name.
#'
#' @param quo A quosure, one argument of the constructor's `...`.
#' @param columns `character.` The library's columns ([library_columns()]).
#' @param library `character(1).` The library's name, for the messages.
#'
#' @return `list` with `filter`, the stored call, or `NULL` when a part of it
#'   could not be read, and `findings`, why.
#' @noRd
translate_filter <- function(quo, columns, library) {

  expr     <- rlang::quo_get_expr(quo)
  whole    <- short_label(expr)
  findings <- character()
  listed   <- paste(columns, collapse = ", ")

  ## A finding names the part it is about, inside the whole filter when the
  ## part is not the whole, as filter_findings() does
  refuse <- function(part, what) {
    label   <- short_label(part)
    finding <- if (identical(label, whole)) {
      cli::format_inline("{.code {label}} {what}")
    } else {
      cli::format_inline("In {.code {whole}}, {.code {label}} {what}")
    }
    findings <<- c(findings, finding)
    NULL
  }

  is_pronoun <- function(e, pronoun) {
    rlang::is_call(e, c("$", "[["), n = 2) && rlang::is_symbol(e[[2]], pronoun)
  }

  ## Whether a part names a library column, and so is read against the
  ## library rather than evaluated now. The name after `$` or `@` and the
  ## parts of `pkg::name` are not looked up, so they name nothing.

  touches <- function(e) {
    if (rlang::is_quosure(e))                 return(touches(rlang::quo_get_expr(e)))
    if (is.symbol(e))                         return(as.character(e) %in% columns)
    if (is_pronoun(e, ".data"))               return(TRUE)
    if (is_pronoun(e, ".env"))                return(FALSE)
    if (rlang::is_call(e, c("$", "@")))       return(touches(e[[2]]))
    if (rlang::is_call(e, c("::", ":::")))    return(FALSE)
    if (is.call(e))                           return(any(vapply(as.list(e)[-1], touches, logical(1))))
    FALSE
  }

  value_of <- function(e, env) {

    v <- rlang::try_fetch(rlang::eval_tidy(e, data = list(), env = env), error = function(err) err)

    if (inherits(v, "error")) {

      if (is.symbol(e)) {

        return(refuse(e, cli::format_inline(
          "is neither a column of the {.val {library}} library nor a variable. Its columns: {listed}"
        )))

      }

      why <- gsub("\\s*\n\\s*", " ", cli::ansi_strip(conditionMessage(v)))

      return(refuse(e, cli::format_inline("names no column and could not be evaluated: {why}")))

    }

    problem <- value_problem(v)

    if (!is.null(problem)) return(refuse(e, problem))

    plain_value(v)

  }

  walk <- function(e, env) {

    if (rlang::is_quosure(e)) return(walk(rlang::quo_get_expr(e), rlang::quo_get_env(e)))

    if (!touches(e)) return(value_of(e, env))

    if (is.symbol(e)) return(e)

    if (is_pronoun(e, ".data")) {

      col <- if (identical(e[[1]], quote(`$`))) as.character(e[[3]]) else
        rlang::try_fetch(rlang::eval_tidy(e[[3]], data = list(), env = env), error = function(err) NULL)

      if (!rlang::is_string(col) || !col %in% columns) {

        return(refuse(e, cli::format_inline(
          "names no column of the {.val {library}} library. Its columns: {listed}"
        )))

      }

      return(as.symbol(col))

    }

    if (rlang::is_call(e, "(", n = 1)) return(walk(e[[2]], env))

    name <- filter_function_name(e[[1]])

    if (is.null(name)) return(e)

    if (identical(name, "between")) e <- between_in_order(e)

    args <- lapply(as.list(e)[-1], walk, env = env)

    if (any(vapply(args, is.null, logical(1)))) return(NULL)

    rlang::call2(name, !!!args)

  }

  if (!touches(expr)) {

    refuse(expr, cli::format_inline("names no column of the {.val {library}} library; a filter is a condition on its columns"))

    return(list(filter = NULL, findings = findings))

  }

  filter <- walk(expr, rlang::quo_get_env(quo))

  list(filter = if (length(findings)) NULL else filter, findings = findings)

}


#' The name of a function a filter may call
#'
#' @description
#' A bare name, or a namespaced one where the namespace is the function's
#' home (`dplyr::between`, `base::is.na`), read as the bare name. `NULL` for
#' anything else, including a function outside the subset.
#' @noRd
filter_function_name <- function(fn) {

  name <- NULL

  if (is.symbol(fn)) {

    name <- as.character(fn)

  } else if (rlang::is_call(fn, "::", n = 2) && is.symbol(fn[[2]]) && is.symbol(fn[[3]])) {

    home <- if (identical(as.character(fn[[3]]), "between")) "dplyr" else "base"
    if (identical(as.character(fn[[2]]), home)) name <- as.character(fn[[3]])

  }

  if (!is.null(name) && name %in% FILTER_FUNCTIONS) name else NULL

}


#' `between()`'s arguments in order
#'
#' @description
#' `dplyr::between(x, left, right)` takes its arguments by name too. Matched
#' and written in order, so the stored call is `between(column, low, high)`
#' however it was written; a call that does not match is left as written,
#' for [filter_findings()] to refuse.
#' @noRd
between_in_order <- function(e) {

  matched <- tryCatch(rlang::call_match(e, function(x, left, right) NULL), error = function(err) NULL)
  args    <- if (!is.null(matched)) as.list(matched)[-1]

  if (!setequal(names(args), c("x", "left", "right"))) return(e)

  as.call(list(e[[1]], args$x, args$left, args$right))

}


#' What is wrong with a value a filter compares with
#'
#' @description
#' The one rule for a filter's values, read by the translator on what the
#' caller's expression gave and by [filter_findings()] on what is stored: a
#' value is numbers or text, with no missing value. Text of any class is
#' read as the text it holds ([plain_text()]), as every door reads text; a
#' number carrying a class is refused, as every door refuses one
#' ([check_plain_numbers()]).
#'
#' @param v The value.
#' @return `NULL` when `v` is a value a filter can hold; otherwise what is
#'   wrong, rendered, to follow the value's label.
#' @noRd
value_problem <- function(v) {

  if (is_text(v)) v <- plain_text(v)

  if (is.atomic(v) && anyNA(v)) {

    return(cli::format_inline("holds a missing value; a filter compares with values, and {.code is.na()} keeps or drops the missing ones"))

  }

  if (is.numeric(v) && is.object(v)) {

    return(cli::format_inline("is a number carrying the class {.cls {class(v)[1]}}; convert it to plain numbers first"))

  }

  if (!is.character(v) && !is.numeric(v)) {

    return(cli::format_inline("is {.obj_type_friendly {v}}, not numbers or text"))

  }

  NULL

}


#' A value as a filter stores it
#' @return A character, double or integer vector with no attributes.
#' @noRd
plain_value <- function(v) if (is_text(v)) plain_text(v) else as.vector(unclass(v))


#' A part of a filter as a message names it
#' @noRd
short_label <- function(e, width = 60L) {

  label <- deparse1(e)
  if (nchar(label) > width) paste0(substr(label, 1L, width - 3L), "...") else label

}


#' The finding for a named filter
#'
#' @description
#' A name in `...` is a mistyped `==` when it names a column, as
#' `dplyr::filter()` reads it, and otherwise an argument the constructor
#' does not have.
#' @noRd
named_filter_finding <- function(name, quo, columns, library) {

  value <- short_label(rlang::quo_get_expr(quo))

  if (name %in% columns) {

    cli::format_inline("{.code {name} = {value}} is named, and a filter is a condition: did you mean {.code {name} == {value}}?")

  } else {

    cli::format_inline("{.fn {library}} has no argument {.arg {name}}; its filters are conditions, without names")

  }

}


#' A filter's category values, as the categories write them
#'
#' @description
#' The values a stored filter matches a category with (`==`, `!=`,
#' `%in%`), written as the category writes them ([category_form()]), so
#' `soil_order == "mollisols"` is stored `soil_order == "Mollisols"`. A
#' value a category with a fixed list does not hold, in any case, is left as
#' written for [filter_findings()] to refuse.
#'
#' @param filter A stored filter.
#' @param cols The library's columns, [library_columns()].
#' @return The filter, its category values rewritten.
#' @noRd
category_forms <- function(filter, cols) {

  if (!is.call(filter) || !is.symbol(filter[[1]])) return(filter)

  name <- as.character(filter[[1]])

  if (name %in% c("&", "|", "!")) {

    for (i in seq_along(filter)[-1]) filter[[i]] <- category_forms(filter[[i]], cols)

  } else if (name %in% c("==", "!=", "%in%") && length(filter) == 3L) {

    for (side in 2:3) {

      column <- filter[[side]]
      value  <- filter[[5L - side]]
      rule   <- if (is.symbol(column)) cols$derive[match(as.character(column), cols$column)] else NA

      if (!is.na(rule) && is.character(value)) filter[[5L - side]] <- category_form(value, rule)

    }

  }

  filter

}


#' Values as a category writes them
#'
#' @description
#' A category with a fixed list of values (`CATEGORY_VALUES`) takes the
#' list's value each one matches ignoring case, and a value that matches
#' none stays as written. A great group, which has no fixed list, is written
#' with a capital first letter and the rest in lower case ("Argiustolls"),
#' as the build writes great groups. Another rule leaves the values alone.
#'
#' @param value `character.` The values.
#' @param rule `character(1).` The column's rule, the site table's `derive`.
#' @return `character`, as long as `value`.
#' @noRd
category_form <- function(value, rule) {

  if (identical(rule, "great_group")) {

    return(paste0(toupper(substr(value, 1L, 1L)), tolower(substring(value, 2L))))

  }

  known <- CATEGORY_VALUES[[rule]]

  if (is.null(known)) return(value)

  hit <- match(tolower(value), tolower(known))
  value[!is.na(hit)] <- known[hit[!is.na(hit)]]

  value

}


## ---------------------------------------------------------------------------
## Checking a stored filter
## ---------------------------------------------------------------------------

#' Check one stored filter
#'
#' @description
#' The grammar of a stored filter: a condition is `&` or `|` of two
#' conditions, `!` or `(` of one, a comparison of a column with a value or
#' another column, `column %in% values`, `between(column, low, high)` or
#' `is.na(column)`, with no named arguments. A column is a symbol naming a
#' column of the library; a value is a plain vector of numbers or text with
#' no `NA` and no attributes, one value in a comparison and at each end of
#' `between()`. Text is compared with a text column and numbers with a
#' numeric one, by the column types the registry lists, since R compares
#' text with a number as text without a word; and only numbers are ordered
#' (`<`, `<=`, `>`, `>=`, `between()`), since text orders as text ("9" after
#' "25000") and by the session's collation. Anything else, an environment, a
#' quosure or a function among them, is a finding.
#'
#' @param filter A stored filter.
#' @param cols The library's columns, [library_columns()].
#' @param library `character(1).` The library's name, for the messages.
#'
#' @return `character`: one finding per problem, none when it passes.
#' @noRd
filter_findings <- function(filter, cols, library) {

  whole    <- short_label(filter)
  findings <- character()

  ## Each finding names the part it is about, inside the whole filter when
  ## the part is not the whole
  say <- function(part, what) {
    label <- short_label(part)
    finding <- if (identical(part, filter)) {
      cli::format_inline("{.code {label}} {what}")
    } else {
      cli::format_inline("In {.code {whole}}, {.code {label}} {what}")
    }
    findings <<- c(findings, finding)
    invisible(NULL)
  }

  kind_of_column <- function(name) {
    if (cols$type[match(name, cols$column)] == "character") "text" else "numbers"
  }

  is_column <- function(e) is.symbol(e) && as.character(e) %in% cols$column

  fn_label <- function(fn) {
    name <- if (is.symbol(fn)) as.character(fn) else deparse1(fn)
    if (identical(make.names(name), name) || grepl("::", name, fixed = TRUE)) paste0(name, "()") else name
  }

  unnamed <- function(e) is.null(names(e)) || all(!nzchar(names(e)[-1]))

  ## A call as written with its argument names, which deparse() drops from an
  ## operator: `<`(e1 = oc, e2 = 7)
  with_names <- function(e) {
    fn   <- as.character(e[[1]])
    args <- vapply(as.list(e)[-1], deparse1, character(1))
    tags <- ifelse(nzchar(names(e)[-1]), paste0(names(e)[-1], " = "), "")
    paste0(if (identical(make.names(fn), fn)) fn else paste0("`", fn, "`"), "(", paste0(tags, args, collapse = ", "), ")")
  }

  ## An operand of a comparison, %in% or between(): its kind, "text" or
  ## "numbers", with the column's name when it is one, or NULL once said
  operand <- function(e, part) {

    if (is_column(e)) return(list(kind = kind_of_column(as.character(e)), column = as.character(e)))

    if (is.symbol(e)) {
      say(part, cli::format_inline("names {.field {as.character(e)}}, which is not a column of the {.val {library}} library"))
      return(NULL)
    }

    if (is.call(e)) {
      if (is.symbol(e[[1]]) && as.character(e[[1]]) %in% FILTER_FUNCTIONS) {
        say(part, cli::format_inline("compares {.code {short_label(e)}}, a condition; compare a column with a value"))
      } else {
        say(e, cli::format_inline("uses {.code {fn_label(e[[1]])}}, which a filter can't; it can use {FILTER_FUNCTIONS_TEXT}"))
      }
      return(NULL)
    }

    problem <- value_problem(e)
    if (is.null(problem) && !is.null(attributes(e))) problem <- "carries attributes, which a stored value never does"

    if (!is.null(problem)) {
      say(part, cli::format_inline("compares with {.code {short_label(e)}}, which {problem}"))
      return(NULL)
    }

    list(kind = if (is.character(e)) "text" else "numbers", column = NULL, n = length(e))

  }

  ## An ordering takes numbers: a text column, whatever it is ordered by, is
  ## matched with ==, != or %in%
  orders_numbers <- function(operands, part) {

    text <- Filter(function(o) !is.null(o$column) && identical(o$kind, "text"), operands)

    if (!length(text)) return(TRUE)

    say(part, cli::format_inline(
      "orders {.field {text[[1]]$column}}, which holds text; a filter orders numbers, and matches text with {.code ==}, {.code !=} and {.code %in%}"
    ))

    FALSE

  }

  ## A category with a fixed list holds only its values, so a value a
  ## filter matches it with is one of them, as category_forms() writes it
  known_values <- function(column, value, part) {

    rule    <- cols$derive[match(as.character(column), cols$column)]
    known   <- if (!is.na(rule)) CATEGORY_VALUES[[rule]]
    unknown <- if (is.character(value)) setdiff(value, known) else character()

    if (is.null(known) || !length(unknown)) return(invisible(NULL))

    say(part, cli::format_inline(
      "matches {.field {as.character(column)}} with {.val {unknown}}, which {?is/are} not among its values: {.val {known}}"
    ))

  }

  ## A column's kind against a value's, or another column's
  agree <- function(a, b, part) {

    if (identical(a$kind, b$kind)) return(TRUE)

    col   <- if (!is.null(a$column)) a else b
    other <- if (identical(col, a)) b else a

    if (!is.null(other$column)) {
      say(part, cli::format_inline("compares {.field {col$column}}, which holds {col$kind}, with {.field {other$column}}, which holds {other$kind}"))
    } else if (identical(col$kind, "text")) {
      say(part, cli::format_inline("compares {.field {col$column}}, which holds text, with a number; write the value in quotes"))
    } else {
      say(part, cli::format_inline("compares {.field {col$column}}, which holds numbers, with text; write the value as a number"))
    }

    FALSE

  }

  condition <- function(e) {

    if (!is.call(e)) {
      say(e, cli::format_inline(
        "is not a condition: a filter compares a column with a value, as in {.code oc < 7}, or uses {.code %in%}, {.code between()} or {.code is.na()} on a column, joined by {.code &}, {.code |} and {.code !}"
      ))
      return(invisible(NULL))
    }

    name <- if (is.symbol(e[[1]])) as.character(e[[1]]) else ""
    args <- as.list(e)[-1]

    if (!name %in% FILTER_FUNCTIONS) {
      say(e, cli::format_inline("uses {.code {fn_label(e[[1]])}}, which a filter can't; it can use {FILTER_FUNCTIONS_TEXT}"))
      return(invisible(NULL))
    }

    ## Every function of the subset takes its arguments in order, unnamed;
    ## the names are shown where the call prints without them
    if (!unnamed(e)) {
      shown <- with_names(e)
      as    <- if (identical(deparse1(e), shown)) "" else cli::format_inline(", as {.code {shown}}")
      say(e, paste0("names its arguments", as, "; a filter's functions take them in order, unnamed"))
      return(invisible(NULL))
    }

    if (name %in% c("&", "|") && length(args) == 2L) {
      condition(args[[1]])
      condition(args[[2]])
    } else if (name %in% c("!", "(") && length(args) == 1L) {
      condition(args[[1]])
    } else if (name %in% FILTER_COMPARISONS && length(args) == 2L) {
      a <- operand(args[[1]], e)
      b <- operand(args[[2]], e)
      if (is.null(a) || is.null(b)) return(invisible(NULL))
      if (is.null(a$column) && is.null(b$column)) {
        say(e, cli::format_inline("names no column of the {.val {library}} library"))
      } else if (name %in% FILTER_ORDERINGS && !orders_numbers(list(a, b), e)) {
        NULL
      } else if (agree(a, b, e)) {
        n <- c(a$n, b$n)
        if (length(n) && n != 1L) {
          say(e, cli::format_inline("compares with {n} values; a comparison takes one, and {.code %in%} several"))
        } else if (xor(is_column(args[[1]]), is_column(args[[2]]))) {
          column <- if (is_column(args[[1]])) 1L else 2L
          known_values(args[[column]], args[[3L - column]], e)
        }
      }
    } else if (identical(name, "%in%") && length(args) == 2L && is_column(args[[1]]) && !is.symbol(args[[2]]) && !is.call(args[[2]])) {
      a <- operand(args[[1]], e)
      b <- operand(args[[2]], e)
      if (!is.null(b) && agree(a, b, e)) known_values(args[[1]], args[[2]], e)
    } else if (identical(name, "between") && length(args) == 3L && is_column(args[[1]]) &&
               !is.symbol(args[[2]]) && !is.symbol(args[[3]])) {
      a     <- operand(args[[1]], e)
      ends  <- lapply(args[2:3], operand, part = e)
      if (any(vapply(ends, is.null, logical(1)))) return(invisible(NULL))
      if (!orders_numbers(list(a), e)) {
        NULL
      } else if (any(vapply(ends, function(b) b$n != 1L, logical(1)))) {
        say(e, cli::format_inline("must be written {.code between(column, low, high)}, with one value at each end"))
      } else if (agree(a, ends[[1]], e)) {
        agree(a, ends[[2]], e)
      }
    } else if (identical(name, "is.na") && length(args) == 1L && is_column(args[[1]])) {
      NULL
    } else {
      form <- switch(name,
        "%in%"  = "must be written {.code column %in% values}",
        between = "must be written {.code between(column, low, high)}",
        is.na   = "must be written {.code is.na(column)}",
        "must be a condition on a column"
      )
      say(e, cli::format_inline(form))
    }

    invisible(NULL)

  }

  condition(filter)

  findings

}


## ---------------------------------------------------------------------------
## In the draw
## ---------------------------------------------------------------------------

#' Which rows pass each filter
#'
#' @description
#' Evaluates each stored filter against the columns it names, in an
#' environment that holds only the subset's functions and has the empty
#' environment as its parent, so a stored filter can call nothing else
#' (the door has checked it; this makes it impossible besides). `NA` is read
#' as `FALSE`, as `dplyr::filter()` reads it: a row where a filter is `NA`
#' is not drawn.
#'
#' A filter naming a column `data` lacks, or giving anything but one logical
#' per row, trips an internal check: the door checked the filters against
#' the registry, and the build keeps every registered column of the release
#' it pins.
#'
#' @param filters `list.` Stored filters, as `library_options()` writes them.
#' @param data `data.frame.` The rows the filters are applied to, holding
#'   every column they name.
#'
#' @return `list` of logical vectors, one per filter, each `nrow(data)` long
#'   with no `NA`.
#' @noRd
filter_pass <- function(filters, data) {

  env <- filter_env()

  lapply(filters, function(f) {

    cols    <- all.vars(f)
    missing <- setdiff(cols, names(data))

    if (length(missing)) {

      abort_horizons("A filter names {.field {missing}}, which the library does not hold.", kind = "internal")

    }

    pass <- eval(f, data[cols], env)

    if (!is.logical(pass) || length(pass) != nrow(data)) {

      abort_horizons("A filter gave {.obj_type_friendly {pass}} of length {length(pass)}, not one logical per row ({nrow(data)}).",
                     kind = "internal")

    }

    !is.na(pass) & pass

  })

}


#' The environment a filter is evaluated in
#' @return An environment binding the subset's functions, whose parent is
#'   the empty environment.
#' @noRd
filter_env <- function() {

  base_fns <- setdiff(FILTER_FUNCTIONS, "between")

  rlang::new_environment(c(mget(base_fns, envir = baseenv()), list(between = dplyr::between)),
                         parent = emptyenv())

}


#' Apply KSSL's carbonate convention to a resolved pool
#'
#' @description
#' KSSL measures carbonate only on calcareous samples, so a missing
#' carbonate where total carbon and organic carbon were both measured is set
#' to 0; any other missing carbonate stays missing (#297's rule). Only the
#' carbonate column is rewritten, so the spectra are not copied.
#'
#' The three columns are the registry's mapped properties, which the build
#' keeps from the release it pins, so a pool without one trips an internal
#' check rather than filling nothing while saying the convention applied.
#'
#' @param pool `horizons_data.` A registered library's pool.
#'
#' @return `list` with `pool`, the pool filled, and `n_filled`, the rows set
#'   to 0 (`integer`).
#' @noRd
fill_missing_carbonate <- function(pool) {

  a       <- pool$data$analysis
  needed  <- c("carbonate", "total_carbon", "oc")
  missing <- setdiff(needed, names(a))

  if (length(missing)) {

    abort_horizons("The carbonate convention reads {.field {missing}}, which the library does not hold.",
                   kind = "internal")

  }

  fill <- is.na(a$carbonate) & !is.na(a$total_carbon) & !is.na(a$oc)

  pool$data$analysis$carbonate[fill] <- 0

  list(pool = pool, n_filled = sum(fill))

}


#' The filters as text
#'
#' @description
#' Each stored filter as R would print it, with the caller's variables
#' shown as their values: what `print()` shows and the record keeps.
#'
#' @param filters `list.` Stored filters.
#' @return `character`, one per filter.
#' @noRd
filter_text <- function(filters) vapply(filters, deparse1, character(1))


#' @export
print.horizons_library_options <- function(x, ...) {

  entry <- if (rlang::is_string(x$name)) library_registry()[[x$name]]

  cat("<horizons_library_options>\n")
  cat("  library: ", format(x$name), if (!is.null(entry)) paste0(" ", entry$version), "\n", sep = "")

  if (is.list(x$filters) && length(x$filters)) {

    text <- filter_text(x$filters)
    cat("  filters: ", paste(text, collapse = "\n           "), "\n", sep = "")

  } else {

    cat("  filters: none\n")

  }

  cat("  missing_carbonate: ", format(x$missing_carbonate), "\n", sep = "")

  invisible(x)

}
