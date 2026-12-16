# print.horizons_data shows the empty state and the spectra() hint, and an object with only a log as not empty

    Code
      print(obj)
    Output
      -- horizons_data: empty --------------------------------------------------------
      Use spectra() to load data.
    Code
      print(logged)
    Output
      -- horizons_data: 0 samples ----------------------------------------------------
      Log            1 warning, 1 note; summary() for the full record

# print.horizons_data shows the counts, the outcome and the log's warnings and notes

    Code
      print(obj)
    Output
      -- horizons_data: 4 samples ----------------------------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Log            1 warning, 1 note; summary() for the full record

# summary.horizons_data of an empty object shows the tuning defaults, validate() not run and an empty log

    Code
      summary(obj)
    Output
      -- horizons_data summary: empty ------------------------------------------------
      Use spectra() to load data.
      Configuration  0 configurations
                     tuning defaults: grid size 10, Bayesian iterations 15, CV folds
                     5
      Checks         validate() not run
      Log            (empty)

# summary.horizons_data shows the data, configuration, checks and log sections

    Code
      summary(obj)
    Output
      -- horizons_data summary: 4 samples --------------------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
                     sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                     range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                     memory: <size>
      Configuration  0 configurations
                     tuning defaults: grid size 10, Bayesian iterations 15, CV folds
                     5
      Checks         validate() not run
      Log            1 warning, 1 note
                     <time> spectra(): Read 1 OPUS file from 1 path: 4
                       scans and 3 predictors, with horizons <version>.
                     <time> add_response() warning (coverage): 2 of 4
                       samples matched the source, so 2 have no response values.

# each class validator puts its findings in the condition, with the remedy

    Code
      validate_horizons_eval(eval_obj)
    Condition
      Error:
      ! The <horizons_eval> object failed validation.
      x metric must be one of: rmse, rrmse, rsq_trad, ccc, rpd, mae
      x n_train must be a single non-negative whole number
      i Re-run evaluate() on the object, which rewrites its evaluation record.

---

    Code
      validate_horizons_fit(fit_obj)
    Condition
      Error:
      ! The <horizons_fit> object failed validation.
      x n_models must equal `length(workflows)` (2)
      x predictor_schema must be a non-empty character vector of training-axis columns
      i Re-run fit() on the object, which rewrites its fitted models.

---

    Code
      validate_horizons_ensemble(ens_obj)
    Condition
      Error:
      ! The <horizons_ensemble> object failed validation.
      x improvement must be a single numeric
      x runtime_secs must be a single non-negative numeric
      i Re-run ensemble() on the fitted object, which rebuilds the ensemble.

# a refusal shows five findings, counts the rest, and keeps every one verbatim in the field

    Code
      abort_validation(findings)
    Condition
      Error:
      ! The <horizons_data> object failed validation.
      x Columns missing from role_map: {x}
      x finding 2
      x finding 3
      x finding 4
      x finding 5
      i 1 more finding not shown; all are in the error's `findings` field.
      i If the object was edited by hand or saved by an older version of horizons, rebuild it with the verbs that wrote it: it cannot be repaired in place.

# print.horizons_data shows the selection section

    Code
      print(obj)
    Output
      -- horizons_data: 12 samples ---------------------------------------------------
      Data           12 samples, 851 predictors (4000 to 600 cm-1), responses: clay,
                     oc
      Selection      batch scope (2 groups), k = 3; 4 target rows, 12 pool rows
                     drawn per property: clay 12/12, oc 12/12
                     space: PCA 12 components, mahalanobis; twins: 0 flagged, 0
                     removed
      Log            0 warnings, 2 notes; summary() for the full record

# summary.horizons_data shows the selection record in full

    Code
      summary(obj)
    Output
      -- horizons_data summary: 12 samples -------------------------------------------
      Data           12 samples, 851 predictors (4000 to 600 cm-1), responses: clay,
                     oc
                     sample ids: P001, P002, P003, ...
                     range: 4000.0 to 600.0 cm-1; step: 4.00 cm-1
                     memory: <size>
      Selection      batch scope (2 groups); properties: clay, oc; k = 3
                     targets: 4 rows (source: scans/T01.0 and 2 more)
                     pool: 12 rows, 24 membership rows
                     drawn per property: clay 12/12, oc 12/12
                     space: PCA 12 components, mahalanobis
                     twins excluded: 0 flagged, 0 removed
      Configuration  0 configurations
                     tuning defaults: grid size 10, Bayesian iterations 15, CV folds
                     5
      Checks         validate() not run
      Log            0 warnings, 2 notes
                     <time> spectra(): Read a data frame: 40 rows and
                       851 predictors, with horizons <version>.
                     <time> add_response(): Joined clay and oc from a
                       data frame on sample_id: 40 of 40 samples matched, with
                       measured values per variable: clay 40, oc 20.

