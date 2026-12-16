# score_predictions() - grouped data / refuses a grouping column the output names its own

    Code
      score_predictions(grouped, truth = SOC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `data` is grouped by a column the output names its own.
      x Grouped by: group.
      i Rename it before grouping, as `dplyr::rename()` does.

# score_predictions() - refusals / refuses data that is not a data frame, or has no rows

    Code
      score_predictions(list(.pred = 1, SOC = 1), truth = SOC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `data` must be a data frame, not a list.

---

    Code
      score_predictions(score_pairs()[0, ], truth = SOC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `data`, the predictions, has no rows.
      i Check the filter, join or source that left it empty.

# score_predictions() - refusals / refuses a missing truth, a column not there, and a name that selects more than one

    Code
      score_predictions(pairs)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` is absent but must be supplied.

---

    Code
      score_predictions(pairs, truth = OC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` must name one column of the prediction data.
      x `OC` is not one of its columns.
      i Its columns: sample_id, .pred, SOC, and layer.

---

    Code
      score_predictions(pairs[, c("sample_id", "SOC")], truth = SOC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `estimate` must name one column of the prediction data.
      x `".pred"` is not one of its columns.
      i Its columns: sample_id and SOC.

---

    Code
      score_predictions(score_predicted(), truth = OC, source = score_lab())
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` must name one column of the source data.
      x `OC` is not one of its columns.
      i Its columns: sample_id, SOC, and layer.

---

    Code
      score_predictions(pairs, truth = c(SOC, .pred))
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` must name one column of the prediction data.
      x `c(SOC, .pred)` selects 2 columns.
      i Its columns: sample_id, .pred, SOC, and layer.

# score_predictions() - refusals / refuses a column that does not hold plain numbers

    Code
      score_predictions(pairs, truth = layer)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` must name a column of numbers.
      x layer is a character vector.

---

    Code
      score_predictions(pairs, truth = SOC)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! Scored columns must hold plain numbers, not numbers carrying a class.
      x Carrying a class: SOC (measurement).
      i Convert it to plain numbers first, as `as.numeric()` does for most classes, and check the values it gives.

# score_predictions() - refusals / refuses a truth column in both tables, and a group column in neither or both

    Code
      score_predictions(score_pairs(), truth = SOC, source = score_lab())
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `truth` names a column of both the prediction data and the source data.
      x Both hold SOC.
      i Rename or drop it in `data` to score the source's, or leave `source` `NULL` to score the one `data` holds.

---

    Code
      score_predictions(score_pairs(), truth = SOC, group = "depth")
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `group` must name a column of the prediction data.
      x depth is not one of its columns.

---

    Code
      score_predictions(score_predicted(), truth = SOC, source = score_lab(), group = "depth")
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `group` must name a column of the prediction data or the source data.
      x depth is not one of their columns.

---

    Code
      score_predictions(predicted, truth = SOC, source = score_lab(), group = "layer")
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `group` names a column of both the prediction data and the source data.
      x Both hold layer.
      i Rename or drop it in one of them.

# score_predictions() - refusals / refuses a truth or group naming the source's key column under a named by

    Code
      score_predictions(predicted, truth = SOC, source = lab, by = key, group = "Lab_ID")
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `group` names Lab_ID, the source's join column, which the join does not keep.
      i The join matches Lab_ID to sample_id in the prediction data and keeps only that column.
      i Copy Lab_ID to a column of its own in `source`, and name that column.

# score_predictions() - refusals / refuses a by that names no column as an input error

    Code
      score_predictions(predicted, truth = SOC, source = lab, by = character(0))
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! `by` must be a single string, not an empty character vector.

# score_predictions() - refusals / refuses NA keys on either side

    Code
      score_predictions(predicted, truth = SOC, source = lab)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! NA values in join key: 1 in prediction data ('sample_id'), 2 in source ('sample_id').
      i An NA key identifies no sample, so it cannot be joined.
      i Drop the rows without a key, or fill their keys in, then join.

# score_predictions() - refusals / refuses a key repeated in the source

    Code
      score_predictions(score_predicted(), truth = SOC, source = lab)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! Duplicate values in source join key sample_id.
      x Duplicated: "S1" (2x).
      i Each sample must appear exactly once in the source data.

# score_predictions() - refusals / refuses keys of types that cannot join, and a join that matches nothing

    Code
      score_predictions(score_predicted(), truth = SOC, source = lab)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! The join keys hold different types, so no key can match exactly.
      x sample_id is a character vector in the prediction data and sample_id is an integer vector in the source.
      i Read the source's sample_id as text, as `readr::read_csv(file, col_types = readr::cols(sample_id = "c"))` does, so each key is kept as written.

---

    Code
      score_predictions(score_predicted(), truth = SOC, source = lab)
    Condition <horizons_error_input>
      Error in `score_predictions()`:
      ! No sample in the prediction data matches the source.
      x 0 of 8 samples matched on sample_id.
      i Prediction IDs: "S1", "S2", "S3", ....
      i Source IDs: "s1", "s2", "s3", ....
      i This looks like a case mismatch: try `mutate(source, sample_id = toupper(sample_id))`.

