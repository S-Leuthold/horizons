## ---------------------------------------------------------------------------
## Tests: the frame walker (helper-frames.R)
## ---------------------------------------------------------------------------
## The walker is what test-frame-walker.R's assertions rest on, so it is
## shown here to report each kind of frame it is meant to, and nothing for
## objects that keep none. Each object is made in a frame whose parent is
## the global environment, where a walk stops, so the test's own frames are
## not walked with it.

made_apart <- function(expr) eval(substitute(expr), new.env(parent = globalenv()))

describe("walk_frames()", {

  it("reports a closure over a table of 100 rows, naming the table", {

    closure <- made_apart({
      rows <- data.frame(x = seq_len(100))
      function() nrow(rows)
    })

    found <- reported_frames(closure)

    expect_length(found, 1)
    expect_identical(names(found[[1]]$tables), "rows")
    expect_match(describe_frame(found[[1]]), "rows (100 rows)", fixed = TRUE)

  })

  it("reports a closure whose frame holds more than half a megabyte, but not one with 99 rows and little data", {

    big   <- made_apart({ values <- numeric(1e5); function() length(values) })
    small <- made_apart({ rows <- data.frame(x = seq_len(99)); function() nrow(rows) })

    expect_gt(as.numeric(utils::object.size(numeric(1e5))), FRAME_MAX_BYTES)
    expect_length(reported_frames(big), 1)
    expect_length(walk_frames(small), 1)
    expect_length(reported_frames(small), 0)

  })

  it("reports a closure whose frame holds an unforced promise, naming it", {

    make  <- made_apart(function(arg) function() TRUE)
    found <- reported_frames(make(stop("never forced")))

    expect_length(found, 1)
    expect_identical(found[[1]]$lazy, "arg")

  })

  it("reports a formula made in a frame holding a table, and a recipe whose selector holds one", {

    made <- made_apart({
      rows <- data.frame(y = seq_len(100), x = seq_len(100))
      list(formula = y ~ x,
           recipe  = recipes::recipe(rows) |> recipes::step_center(dplyr::all_of("x")))
    })

    expect_length(reported_frames(made$formula), 1)
    expect_gt(length(reported_frames(made$recipe)), 0)

  })

  it("reports nothing for a function in a namespace, a closure over an empty frame, or plain data", {

    empty <- made_apart(function() 1)

    expect_length(reported_frames(stats::lm), 0)
    expect_length(reported_frames(list(a = data.frame(x = seq_len(500)), b = "text")), 0)

    ## The closure's frame is walked, not skipped: it is found, and holds
    ## nothing to report
    expect_length(walk_frames(empty), 1)
    expect_length(reported_frames(empty), 0)

  })

})
