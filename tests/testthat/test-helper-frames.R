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

    ## Read without the class's methods, so with no deprecation warning,
    ## which expect_no_warning() would let pass
    warned <- character(0)
    found  <- withCallingHandlers(reported_frames(made$recipe), warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_identical(warned, character(0))
    expect_gt(length(found), 0)

  })

  it("reports an unforced promise in `...`, and walks a frame whose formals the call left out", {

    make_dots <- made_apart(function(...) function() TRUE)
    found     <- reported_frames(make_dots(stop("never forced")))

    expect_length(found, 1)
    expect_identical(found[[1]]$lazy, "...")

    ## Forced, the promise keeps nothing
    forced <- made_apart(function(...) { list(...); function() TRUE })
    expect_length(reported_frames(forced(1 + 1)), 0)

    ## `b` was not supplied: it holds nothing, and the promise `a` is reported
    make_ab <- made_apart(function(a, b) function() a)
    expect_no_error(found <- reported_frames(make_ab(stop("never forced"))))
    expect_length(found, 1)
    expect_identical(found[[1]]$lazy, "a")

  })

  it("reports a table one environment up from a closure's own", {

    closure <- made_apart({
      rows <- data.frame(x = seq_len(100))
      local(function() 1)
    })

    found <- reported_frames(closure)

    expect_length(walk_frames(closure), 2)
    expect_length(found, 1)
    expect_identical(names(found[[1]]$tables), "rows")
    expect_match(found[[1]]$path, "<parent>", fixed = TRUE)

  })

  it("reports a closure held in a function's attributes, as a metric set holds its metrics", {

    closure <- made_apart({
      rows <- data.frame(x = seq_len(100))
      function() nrow(rows)
    })
    holder <- structure(function(x) x, metrics = list(closure))
    environment(holder) <- globalenv()

    found <- reported_frames(holder)

    expect_length(found, 1)
    expect_identical(names(found[[1]]$tables), "rows")

  })

  it("counts a frame's data, not its functions' code: large closures alone are not reported, a large table beside them is", {

    ## A closure whose code alone holds more than FRAME_MAX_BYTES, made in the
    ## global environment
    heavy <- eval(call("function", as.pairlist(alist(x = )),
                       as.call(c(as.name("{"), rep(list(quote(x <- x + 1)), 1000)))), globalenv())
    expect_gt(as.numeric(utils::object.size(heavy)), FRAME_MAX_BYTES)

    ## As a metric set's frame holds its metrics: in a list it binds, and in
    ## the attributes of the function it returns
    frame <- new.env(parent = globalenv())
    frame$fns <- list(a = heavy, b = heavy)
    frame$set <- structure(function(x) x, metrics = frame$fns)
    environment(frame$set) <- frame

    expect_length(walk_frames(frame$set), 1)
    expect_length(reported_frames(frame$set), 0)

    ## A table of 99 rows beside the closures, in the function's attributes,
    ## holds more than FRAME_MAX_BYTES: the frame is reported for its size,
    ## and the closures' code is not counted with it
    rows <- as.data.frame(matrix(0, nrow = 99, ncol = 700))
    frame$set <- structure(function(x) x, metrics = list(a = heavy, b = heavy, rows = rows))
    environment(frame$set) <- frame

    found <- reported_frames(frame$set)

    expect_length(found, 1)
    expect_length(found[[1]]$tables, 0)
    expect_gt(found[[1]]$bytes, FRAME_MAX_BYTES)
    expect_lt(found[[1]]$bytes, as.numeric(utils::object.size(rows)) + 1e4)

  })

  it("reports a closure held inside a call", {

    closure <- made_apart({
      rows <- data.frame(x = seq_len(100))
      function() nrow(rows)
    })

    found <- reported_frames(as.call(list(quote(identity), closure)))

    expect_length(found, 1)
    expect_identical(names(found[[1]]$tables), "rows")

  })

  it("walks two environments that format alike as two, by address", {

    ## An environment with a class formats by its class's method, as an R6
    ## object does; two such frames, each holding a table
    local_mocked_s3_method("format", "summary_env", function(x, ...) "<summary_env>")
    frame_with_rows <- function() {
      e <- new.env(parent = globalenv())
      e$rows <- data.frame(x = seq_len(100))
      class(e) <- "summary_env"
      e
    }
    pair <- list(a = frame_with_rows(), b = frame_with_rows())

    expect_identical(format(pair$a), format(pair$b))
    expect_length(reported_frames(pair), 2)

  })

  it("reports a walk cut short at its node limit", {

    made <- made_apart({
      rows <- data.frame(x = seq_len(100))
      list(values = as.list(seq_len(50)), closure = function() nrow(rows))
    })

    expect_length(reported_frames(made), 1)

    cut <- reported_frames(made, max_nodes = 20)
    expect_length(cut, 1)
    expect_identical(cut[[1]]$cut, 20)
    expect_match(describe_frame(cut[[1]]), "stopped after 20 nodes", fixed = TRUE)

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

describe("holds_frame_carrier()", {

  it("takes a carrier, or a list holding one as an element or in a list column, and nothing else", {

    fitted_model <- structure(list(fit = NULL), class = "model_fit")

    expect_true(holds_frame_carrier(function() 1))
    expect_true(holds_frame_carrier(fitted_model))
    expect_true(holds_frame_carrier(list(n = 1, model = fitted_model)))
    expect_true(holds_frame_carrier(tibble::tibble(id = 1:2, formula = list(y ~ x, y ~ z))))

    expect_false(holds_frame_carrier(list(n = 1, nested = list(2, "a"))))
    expect_false(holds_frame_carrier(data.frame(x = 1:3)))
    expect_false(holds_frame_carrier("text"))

  })

})
