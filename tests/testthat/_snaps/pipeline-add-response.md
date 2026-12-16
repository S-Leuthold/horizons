# add_response() detects case mismatch pattern

    Code
      add_response(hd, lab, variable = "SOC")
    Condition <horizons_error_input>
      Error in `add_response()`:
      ! No sample in the horizons data matches the source.
      x 0 of 3 samples matched on sample_id.
      i Horizons IDs: "S001", "S002", "S003".
      i Source IDs: "s001", "s002", "s003".
      i This looks like a case mismatch: try `mutate(source, sample_id = tolower(sample_id))`.

# add_response() reports and records non-missing counts, not only key matches (#39)

    Code
      invisible(add_response(hd, lab, variable = c("clay", "oc"), verbose = TRUE))
    Output
      ├─ Adding response data...
      │  ├─ Source: tibble
      │  ├─ Matched: 4/4 samples
      │  └─ Variables:
      │     ├─ clay: 2/4 non-missing
      │     └─ oc: 4/4 non-missing
      │

# add_response() refuses a variable of numbers carrying a class, naming the column and its class

    Code
      add_response(hd, lab, variable = c("SOC", "roots", "clay"), verbose = FALSE)
    Condition
      Error in `add_response()`:
      ! Response variables must hold plain numbers, not numbers carrying a class.
      x Carrying a class: SOC (measurement) and roots (count).
      i Convert them to plain numbers first, as `as.numeric()` does for most classes, and check the values they give.

# add_response() refuses a by that names no column as an input error

    Code
      add_response(hd, lab, variable = "SOC", by = NULL)
    Condition <horizons_error_input>
      Error in `add_response()`:
      ! `by` must be a single string, not `NULL`.

