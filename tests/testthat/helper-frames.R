## ---------------------------------------------------------------------------
## Test helper: walk an object for the execution frames it keeps alive
## ---------------------------------------------------------------------------
## A closure, formula, quosure, recipe selector or model argument keeps the
## frame it was made in, and with it whatever that frame binds: storing the
## object, or serializing it to a daemon, carries that data along, and an
## unforced promise in the frame carries its own caller's frame too. No
## static check sees it, so test-frame-walker.R walks what the package
## returns and ships. The walk starts from any object and follows lists,
## attributes (a function's too), language, function environments and their
## parents, stopping at shared environments (a namespace, the global, base
## or empty environment, or any named one). Lists and calls are read without their
## class's methods, and each environment is visited once, by its address.
##
## A frame is reported when it holds an unforced promise (a named argument,
## or one in `...`), holds more than FRAME_MAX_BYTES of data directly
## (utils::object.size() of its bindings, less their functions' code:
## data_bytes()), or binds a data frame or matrix of FRAME_MAX_ROWS rows or
## more. A walk that reaches `max_nodes` stops, and the stop is itself
## reported, since what lies beyond it is unseen.

FRAME_MAX_BYTES <- 5e5
FRAME_MAX_ROWS  <- 100

## Environments every object shares, never a captured frame
is_shared_env <- function(e) {
  isNamespace(e) || nzchar(environmentName(e)) || identical(e, globalenv()) ||
    identical(e, emptyenv()) || identical(e, baseenv())
}

## A formal the call left out binds the empty symbol, which get() refuses;
## it holds nothing
is_missing_binding <- function(env, nm) {
  identical(eval(call("substitute", as.name(nm), env)), quote(expr = ))
}

## Whether the `...` of a function's frame holds an unforced promise: a
## forced one, or a value passed as it is, keeps no environment
dots_hold_promise <- function(env) {
  dots <- eval(quote(rlang::enquos(...)), env)
  any(vapply(dots, function(q) !identical(rlang::quo_get_env(q), emptyenv()), logical(1)))
}

## The bytes a value holds as data. A function's code (its formals and body,
## with their byte code and source references) is shared, not captured, and
## its size depends on how the package was installed (byte-compiled, source
## kept), so a function, whether the value itself or one in a list or in
## another function's attributes, counts only the attributes it carries but
## its source reference; its environment is a frame the walk visits on its
## own. A function held anywhere else (in a call, or in a non-function's
## attribute) still counts in full, which can only report more.
data_bytes <- function(v) as.numeric(utils::object.size(without_code(v)))

without_code <- function(v) {
  if (is.function(v)) {
    carried <- attributes(v)
    carried <- carried[setdiff(names(carried), "srcref")]
    return(if (length(carried)) without_code(carried) else NULL)
  }
  if (!is.list(v)) return(v)
  v <- unclass(v)
  for (i in seq_along(v)) {
    if (is.function(v[[i]]) || is.list(v[[i]])) v[i] <- list(without_code(v[[i]]))
  }
  v
}

## Every frame `x` keeps alive, each with what it binds: its path from `x`,
## its bindings, those that are unforced promises, the bytes of data its
## bindings hold directly, and the tables of FRAME_MAX_ROWS rows or more it
## binds.
## A walk cut short at `max_nodes` ends with an entry marked `cut`. The
## attribute `nodes` counts what the walk visited.
walk_frames <- function(x, max_nodes = 2e5) {

  seen  <- new.env(hash = TRUE)
  found <- list()
  n     <- 0L

  visit <- function(x, path) {

    n <<- n + 1L
    if (n > max_nodes) return(invisible())

    if (is.environment(x)) {

      if (is_shared_env(x)) return(invisible())
      key <- rlang::obj_address(x)
      if (!is.null(seen[[key]])) return(invisible())
      seen[[key]] <- TRUE

      nms    <- ls(x, all.names = TRUE, sorted = TRUE)
      lazy   <- if (length(nms)) rlang::env_binding_are_lazy(x, nms) else logical()
      active <- if (length(nms)) rlang::env_binding_are_active(x, nms) else logical()
      dots   <- nms == "..."
      plain  <- nms[!lazy & !active & !dots]
      plain  <- plain[!vapply(plain, is_missing_binding, logical(1), env = x)]
      vals   <- lapply(plain, function(nm) get(nm, envir = x, inherits = FALSE))
      rows   <- vapply(vals, function(v) if (is.data.frame(v) || is.matrix(v)) NROW(v) else 0, numeric(1))
      names(rows) <- plain

      found[[length(found) + 1L]] <<- list(
        path     = path,
        bindings = nms,
        lazy     = c(nms[lazy], if (any(dots) && dots_hold_promise(x)) "..."),
        bytes    = sum(vapply(vals, data_bytes, numeric(1))),
        tables   = rows[rows >= FRAME_MAX_ROWS]
      )

      for (i in seq_along(plain)) visit(vals[[i]], paste0(path, "$", plain[i]))
      visit(parent.env(x), paste0(path, "<parent>"))
      return(invisible())

    }

    ## A function's environment, and then its attributes, as any object's: a
    ## metric set holds its metrics there
    if (is.function(x) && !is.primitive(x)) visit(environment(x), paste0(path, "<fn env>"))

    a <- attributes(x)
    for (an in setdiff(names(a), c("srcref", "srcfile", "wholeSrcref", "names", "row.names",
                                   "class", "dim", "dimnames", "levels"))) {
      visit(a[[an]], paste0(path, "@", an))
    }

    if (is.list(x) || is.pairlist(x) || (is.language(x) && !is.symbol(x))) {
      ## An argument left empty in a call, or a formal with no default, is
      ## the empty symbol, which holds nothing
      xs <- if (is.language(x)) as.list(unclass(x)) else unclass(x)
      nm <- names(xs)
      for (i in seq_along(xs)) {
        if (identical(xs[[i]], quote(expr = ))) next
        visit(xs[[i]], paste0(path, "[[", if (!is.null(nm) && nzchar(nm[i])) nm[i] else i, "]]"))
      }
    }

    invisible()

  }

  visit(x, "x")

  if (n > max_nodes) {
    found[[length(found) + 1L]] <- list(path = "x", bindings = character(0), lazy = character(0),
                                        bytes = 0, tables = numeric(0), cut = max_nodes)
  }

  structure(found, nodes = n)

}

## The frames of a walk that are reported, and a walk cut short
frame_reported <- function(frame) {
  !is.null(frame$cut) || length(frame$lazy) > 0 || frame$bytes > FRAME_MAX_BYTES || length(frame$tables) > 0
}

reported_frames <- function(x, ...) Filter(frame_reported, walk_frames(x, ...))

## One line naming a reported frame: where it is, what it binds, and why
describe_frame <- function(frame) {
  if (!is.null(frame$cut)) {
    return(sprintf("the walk stopped after %d nodes, so what lies beyond them is unseen", as.integer(frame$cut)))
  }
  tables <- sprintf("%s (%d rows)", names(frame$tables), as.integer(frame$tables))
  sprintf("at %s | binds %s | unforced: %s | holds %.2f MB | tables: %s",
          substr(frame$path, 1, 120), paste(utils::head(frame$bindings, 10), collapse = ", "),
          if (length(frame$lazy)) paste(frame$lazy, collapse = ", ") else "none",
          frame$bytes / 1e6,
          if (length(tables)) paste(tables, collapse = ", ") else "none")
}

## The kinds of object that can carry a frame, and a return worth walking:
## one of them, or a list holding one, as an element or in a list column
## (two levels down; deeper is not looked for)
FRAME_CARRIERS <- c("formula", "quosure", "quosures", "recipe", "workflow", "model_spec", "model_fit",
                    "metric_set")

is_frame_carrier <- function(x) is.function(x) || inherits(x, FRAME_CARRIERS)

holds_frame_carrier <- function(x) {
  if (is_frame_carrier(x)) return(TRUE)
  if (!is.list(x)) return(FALSE)
  any(vapply(unclass(x), function(el) {
    is_frame_carrier(el) || (is.list(el) && !is.object(el) && any(vapply(el, is_frame_carrier, logical(1))))
  }, logical(1)))
}
