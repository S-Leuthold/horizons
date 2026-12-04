# average() errors when all samples dropped

    Code
      average(hd, quality_check = TRUE, on_all_outliers = "drop", verbose = FALSE)
    Condition <horizons_error_qc>
      Error in `average()`:
      ! Every sample failed quality control on every replicate, and `on_all_outliers = "drop"` dropped them all.
      i Keep them with `on_all_outliers = "warn"` or `"keep_best"`, or lower `correlation_threshold`.
      i The samples, one row each, are on this condition as results: `rlang::last_error()$results`.

# average()'s QC sub-tree has a line for every group, a sample kept flagged among them

    Code
      invisible(average(hd, verbose = TRUE))
    Output
      ├─ Averaging replicates...
      │  ├─ 3 groups from 9 scans (3 reps/group)
      │  ├─ Flagged (.flag): 1 replicate left out, 1 sample kept flagged
      │  ├─ QC (r > 0.996)
      │  │  ├─ 2/3 groups clean
      │  │  ├─ 1 group flagged on every replicate (not QC'd)
      │  │  └─ 3 samples retained
      │  └─ 3 samples × 10 predictors
      │

