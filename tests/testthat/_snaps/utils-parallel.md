# parallel_tree_lines() / words the plan line for each case of the layout, for configurations and for members

    Code
      writeLines(plan(1L, 16L, 40L))
    Output
      Parallel: 16 configurations at a time, one worker each (16 daemons); longest first.
    Code
      writeLines(plan(5L, 16L, 40L))
    Output
      Parallel: 3 configurations at a time on 5 workers each (16 daemons, 1 unused); longest first.
    Code
      writeLines(plan(8L, 8L, 12L))
    Output
      Parallel: one configuration at a time on all 8 daemons (3 unused); longest first.
    Code
      writeLines(plan(12L, 8L, 12L, longest_first = FALSE))
    Output
      Parallel: one configuration at a time on all 8 daemons (workers_per_config = 12, clamped to 8, 3 unused); grid order (optimize_order = FALSE).
    Code
      writeLines(plan(2L, 16L, 40L))
    Output
      Parallel: 8 configurations at a time on 2 workers each (16 daemons); longest first. 5 folds on 2 workers run in 3 rounds per tune call.
    Code
      writeLines(plan(2L, 2L, 4L, folds = 3L))
    Output
      Parallel: one configuration at a time on all 2 daemons; longest first. 3 folds on 2 workers run in 2 rounds per tune call.
    Code
      writeLines(plan(1L, 16L, 3L, unit = "member"))
    Output
      Parallel: 3 members at a time, one worker each (16 daemons, 13 unused); longest first. workers_per_config = 5 would use 15.
    Code
      writeLines(plan(1L, 16L, 3L, folds = 2L, unit = "member"))
    Output
      Parallel: 3 members at a time, one worker each (16 daemons, 13 unused); longest first. workers_per_config = 2 would use 6.
    Code
      writeLines(plan(4L, 8L, 1L, folds = 3L, unit = "member"))
    Output
      Parallel: one member at a time on 4 workers (8 daemons, 5 unused); longest first.
    Code
      writeLines(plan(1L, 4L, 4L, longest_first = FALSE, unit = "member"))
    Output
      Parallel: 4 members at a time, one worker each (4 daemons); rank order (optimize_order = FALSE).
    Code
      writeLines(plan(1L, 4L, 1L, folds = 2L, unit = "member"))
    Output
      Parallel: one member at a time, one worker (4 daemons, 3 unused); longest first. workers_per_config = 2 would use 2.
    Code
      writeLines(plan(1L, 4L, 8L, no_dispatcher = TRUE))
    Output
      Parallel: 4 configurations at a time, one worker each (4 daemons, no dispatcher); longest first.
    Code
      writeLines(plan(4L, 4L, 8L, no_dispatcher = TRUE))
    Output
      Parallel: one configuration at a time on all 4 daemons (no dispatcher); longest first. 5 folds on 4 workers run in 2 rounds per tune call.

