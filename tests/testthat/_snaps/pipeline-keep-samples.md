# an object that is not a horizons_data is refused

    Code
      exclude_samples(list(), "A")
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `x` must be a horizons_data object, not an empty list.

# an evaluated object is refused, with the remedy

    Code
      exclude_samples(x, "A")
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `x` must not be evaluated, fitted or ensembled, as this changes its data.
      x It carries an evaluation split.
      i Changing the data now would leave that state keyed to data the object no longer has.
      i Change the data before `evaluate()`, or start again from the object you evaluated.

# ids that are not text, or hold an NA, are refused

    Code
      keep_samples(x, 1:3)
    Condition <horizons_error_input>
      Error in `keep_samples()`:
      ! `ids` must be a character vector of sample ids, not an integer vector.

---

    Code
      exclude_samples(x, c("A", NA, "B", NA))
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `ids` must not hold `NA`, which names no sample.
      x It holds 2 `NA` entries.
      i Drop the `NA` entries.

# an id that is not a sample_id is refused, naming up to five

    Code
      exclude_samples(x, c("A", "a", "B "))
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! 2 ids in `ids` name no sample in the data.
      x Not a sample_id: "a", "B ".
      i Ids are matched exactly, as text, so check their case and spacing.

---

    Code
      keep_samples(x, paste0("Z", 1:7))
    Condition <horizons_error_input>
      Error in `keep_samples()`:
      ! 7 ids in `ids` name no sample in the data.
      x Not a sample_id: "Z1", "Z2", "Z3", "Z4", "Z5" and 2 more.
      i Ids are matched exactly, as text, so check their case and spacing.

# a call that would leave no rows is refused

    Code
      keep_samples(x, character(0))
    Condition <horizons_error_input>
      Error in `keep_samples()`:
      ! `ids` is empty, so all 5 samples would be removed and no rows left.
      i Name the samples to keep.

---

    Code
      exclude_samples(x, c("E", "D", "C", "B", "A"))
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `ids` names every sample in the data, so all 5 samples would be removed and no rows left.
      i Name only the samples to remove.

# a reason that is not text, or not one per id, is refused

    Code
      exclude_samples(x, c("A", "B"), reason = TRUE)
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `reason` must be `NULL` or a character vector, not `TRUE`.

---

    Code
      exclude_samples(x, c("A", "B", "A"), reason = c("a", "b"))
    Condition <horizons_error_input>
      Error in `exclude_samples()`:
      ! `reason` must hold one reason for every sample, or one per id in `ids`.
      x It holds 2, for 3 ids.

# the verbs print what they kept and removed

    Code
      invisible(keep_samples(x, c("C", "A"), verbose = TRUE))
    Output
      ├─ Keeping samples...
      │  └─ Kept 2 of 5 samples (5 of 9 rows)
      │
    Code
      invisible(keep_samples(na, "A", verbose = TRUE))
    Output
      ├─ Keeping samples...
      │  ├─ Kept 1 of 2 samples (2 of 4 rows)
      │  └─ 1 row without a sample_id removed
      │
    Code
      invisible(exclude_samples(x, c("C", "A"), reason = "contaminated", verbose = TRUE))
    Output
      ├─ Excluding samples...
      │  ├─ Excluded 2 of 5 samples (5 of 9 rows)
      │  └─ 3 samples remaining (4 rows)
      │

