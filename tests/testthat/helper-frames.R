## ---------------------------------------------------------------------------
## Test helper: walk an object for the execution frames it keeps alive
## ---------------------------------------------------------------------------
## A closure, formula, quosure, recipe selector or model argument keeps the
## frame it was made in, and with it whatever that frame binds: storing the
## object, or serializing it to a daemon, carries that data along, and an
## unforced promise in the frame carries its own caller's frame too. No
## static check sees it, so test-frame-walker.R walks what the package
## returns and ships. The walk starts from any object and follows lists,
## attributes, language, function environments and their parents, stopping
## at shared environments (a namespace, the global, base or empty
## environment, or any named one).
##
## A frame is reported when it holds an unforced promise, holds more than
## FRAME_MAX_BYTES directly (utils::object.size() of its bindings), or binds
## a data frame or matrix of FRAME_MAX_ROWS rows or more.

FRAME_MAX_BYTES <- 5e5
FRAME_MAX_ROWS  <- 100

## Environments every object shares, never a captured frame
is_shared_env <- function(e) {
  isNamespace(e) || nzchar(environmentName(e)) || identical(e, globalenv()) ||
    identical(e, emptyenv()) || identical(e, baseenv())
}

## Every frame `x` keeps alive, each with what it binds: its path from `x`,
## its bindings, those that are unforced promises, the bytes its bindings
## hold directly, and the tables of FRAME_MAX_ROWS rows or more it binds
walk_frames <- function(x, max_nodes = 2e5) {

  seen  <- new.env(hash = TRUE)
  found <- list()
  n     <- 0L

  visit <- function(x, path) {

    n <<- n + 1L
    if (n > max_nodes) return(invisible())

    if (is.environment(x)) {

      if (is_shared_env(x)) return(invisible())
      key <- format(x)
      if (!is.null(seen[[key]])) return(invisible())
      seen[[key]] <- TRUE

      nms    <- ls(x, all.names = TRUE, sorted = TRUE)
      lazy   <- if (length(nms)) rlang::env_binding_are_lazy(x, nms) else logical()
      active <- if (length(nms)) rlang::env_binding_are_active(x, nms) else logical()
      plain  <- nms[!lazy & !active]
      vals   <- lapply(plain, function(nm) get(nm, envir = x, inherits = FALSE))
      rows   <- vapply(vals, function(v) if (is.data.frame(v) || is.matrix(v)) NROW(v) else 0, numeric(1))
      names(rows) <- plain

      found[[length(found) + 1L]] <<- list(
        path     = path,
        bindings = nms,
        lazy     = nms[lazy],
        bytes    = sum(vapply(vals, function(v) as.numeric(utils::object.size(v)), numeric(1))),
        tables   = rows[rows >= FRAME_MAX_ROWS]
      )

      for (i in seq_along(plain)) visit(vals[[i]], paste0(path, "$", plain[i]))
      visit(parent.env(x), paste0(path, "<parent>"))
      return(invisible())

    }

    if (is.function(x)) {
      if (!is.primitive(x)) visit(environment(x), paste0(path, "<fn env>"))
      return(invisible())
    }

    a <- attributes(x)
    for (an in setdiff(names(a), c("srcref", "srcfile", "wholeSrcref", "names", "row.names",
                                   "class", "dim", "dimnames", "levels"))) {
      visit(a[[an]], paste0(path, "@", an))
    }

    if (is.list(x) || is.pairlist(x) || (is.language(x) && !is.symbol(x))) {
      xs <- if (is.language(x)) as.list(x) else x
      nm <- names(xs)
      for (i in seq_along(xs)) {
        el <- tryCatch(xs[[i]], error = function(e) NULL)
        if (!is.null(el)) visit(el, paste0(path, "[[", if (!is.null(nm) && nzchar(nm[i])) nm[i] else i, "]]"))
      }
    }

    invisible()

  }

  visit(x, "x")
  found

}

## The frames of a walk that are reported
frame_reported <- function(frame) {
  length(frame$lazy) > 0 || frame$bytes > FRAME_MAX_BYTES || length(frame$tables) > 0
}

reported_frames <- function(x) Filter(frame_reported, walk_frames(x))

## One line naming a reported frame: where it is, what it binds, and why
describe_frame <- function(frame) {
  sprintf("at %s | binds %s | unforced: %s | holds %.2f MB | tables: %s",
          substr(frame$path, 1, 120), paste(utils::head(frame$bindings, 10), collapse = ", "),
          if (length(frame$lazy)) paste(frame$lazy, collapse = ", ") else "none",
          frame$bytes / 1e6,
          if (length(frame$tables)) paste(sprintf("%s (%d rows)", names(frame$tables), as.integer(frame$tables)), collapse = ", ") else "none")
}

## The kinds of object that can carry a frame
FRAME_CARRIERS <- c("formula", "quosure", "quosures", "recipe", "workflow", "model_spec", "metric_set")

is_frame_carrier <- function(x) is.function(x) || inherits(x, FRAME_CARRIERS)
