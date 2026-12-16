# print() and summary() of a data object show its data and its log

    Code
      print(x)
    Output
      -- horizons_data: 4 samples ----------------------------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), responses: SOC,
                     POM_C
      Log            1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples --------------------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), responses: SOC,
                     POM_C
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

# print() and summary() of a configured object add the configurations

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configuration  6 configurations: cubist, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
      Log            1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples, 6 configurations --------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
                     sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                     range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                     responses: POM_C
                     memory: <size>
      Configuration  6 configurations: cubist, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: SOC
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 10, Bayesian iterations 15, CV folds 5
      Checks         validate() not run
      Log            1 warning, 1 note
                     <time> spectra(): Read 1 OPUS file from 1 path: 4
                       scans and 3 predictors, with horizons <version>.
                     <time> add_response() warning (coverage): 2 of 4
                       samples matched the source, so 2 have no response values.

# print() and summary() of a validated object add validate()'s checks

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configuration  6 configurations: cubist, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
      Checks         validate(): 0 errors, 1 warning
      Log            1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples, 6 configurations --------------------------
      Data           4 samples, 3 predictors (4000 to 3996 cm-1), SOC
                     sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                     range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                     responses: POM_C
                     memory: <size>
      Configuration  6 configurations: cubist, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: SOC
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 10, Bayesian iterations 15, CV folds 5
      Checks         validate(): 0 errors, 1 warning
                     failed: Sample size (warning)
                     outliers flagged: 1 spectral, 0 response; 0 removed
                     response trim requested: 1.5 x IQR, on evaluate()'s training
                     rows
      Log            1 warning, 1 note
                     <time> spectra(): Read 1 OPUS file from 1 path: 4
                       scans and 3 predictors, with horizons <version>.
                     <time> add_response() warning (coverage): 2 of 4
                       samples matched the source, so 2 have no response values.

# print() and summary() of an evaluated object add how it was validated and the search

    Code
      print(x)
    Output
      -- horizons_eval: 9 configurations ---------------------------------------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
      Search         9 succeeded, 0 failed; ranked by CV RMSE
      
      Configurations, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test RPD
      1 plsr_raw_sqrt_none_8af1ca  2.131 +/- 0.175  2.135      1.13
      2 plsr_raw_log_none_f34a30   2.133 +/- 0.178  2.121      1.14
      3 plsr_raw_none_none_2ce313  2.133 +/- 0.173  2.155      1.12
      4 rf_raw_sqrt_none_fdd808    2.187 +/- 0.268  2.124      1.14
      5 rf_raw_log_none_c79f1d     2.189 +/- 0.265  2.124      1.14
      4 more: show_best(x, n = Inf)
      
      Log            1 warning, 2 notes; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_eval summary: 9 configurations -------------------------------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
                     sample ids: sample_001, sample_002, sample_003, ...
                     range: 7480.4 to 615.2 cm-1; step: 19.28 cm-1
                     memory: <size>
      Configuration  9 configurations: cubist, plsr, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: Bulk_C
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 5, Bayesian iterations 0, CV folds 5
      Checks         validate() not run
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
                     response bound: 40.2; seed: 42
      Search         9 succeeded, 0 failed; ranked by CV RMSE
                     Bayesian search: 9 not run
                     runtime: <runtime>
      
      Configurations, ranked by CV RMSE
                                     CV RMSE          Test RMSE  Test RPD
      1 plsr_raw_sqrt_none_8af1ca    2.131 +/- 0.175  2.135      1.13
      2 plsr_raw_log_none_f34a30     2.133 +/- 0.178  2.121      1.14
      3 plsr_raw_none_none_2ce313    2.133 +/- 0.173  2.155      1.12
      4 rf_raw_sqrt_none_fdd808      2.187 +/- 0.268  2.124      1.14
      5 rf_raw_log_none_c79f1d       2.189 +/- 0.265  2.124      1.14
      6 rf_raw_none_none_b0d475      2.223 +/- 0.271  2.086      1.16
      7 cubist_raw_log_none_ad3e74   2.238 +/- 0.279  2.084      1.16
      8 cubist_raw_sqrt_none_508a5f  2.331 +/- 0.321  2.016      1.20
      9 cubist_raw_none_none_6d96cc  2.341 +/- 0.319  2.064      1.17
      
      Log            1 warning, 2 notes
                     <time> evaluate(): The stratified draw of the
                       train/test split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> evaluate(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> evaluate() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.

# print() and summary() of a fitted object show its members, ranked by their own CV

    Code
      print(x)
    Output
      -- horizons_fit: 3 members, the top 3 of 9 configurations, refit ---------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
      
      Members, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test R2  Test RPD
      1 plsr_raw_log_none_f34a30   2.347 +/- 0.221  2.121      0.163    1.14
      2 plsr_raw_sqrt_none_8af1ca  2.353 +/- 0.221  2.135      0.153    1.13
      3 plsr_raw_none_none_2ce313  2.361 +/- 0.220  2.155      0.136    1.12
      predict() uses member 1.
      
      Log            3 warnings, 5 notes; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_fit summary: 3 members, the top 3 of 9 configurations, refit -------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
                     sample ids: sample_001, sample_002, sample_003, ...
                     range: 7480.4 to 615.2 cm-1; step: 19.28 cm-1
                     memory: <size>
      Configuration  9 configurations: cubist, plsr, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: Bulk_C
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 5, Bayesian iterations 0, CV folds 5
      Checks         validate() not run
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
                     response bound: 40.2; seed: 42
      Search         9 succeeded, 0 failed; ranked by CV RMSE
                     Bayesian search: 9 not run
                     runtime: <runtime>
      
      Configurations, ranked by CV RMSE
                                     CV RMSE          Test RMSE  Test RPD
      1 plsr_raw_sqrt_none_8af1ca    2.131 +/- 0.175  2.135      1.13
      2 plsr_raw_log_none_f34a30     2.133 +/- 0.178  2.121      1.14
      3 plsr_raw_none_none_2ce313    2.133 +/- 0.173  2.155      1.12
      4 rf_raw_sqrt_none_fdd808      2.187 +/- 0.268  2.124      1.14
      5 rf_raw_log_none_c79f1d       2.189 +/- 0.265  2.124      1.14
      6 rf_raw_none_none_b0d475      2.223 +/- 0.271  2.086      1.16
      7 cubist_raw_log_none_ad3e74   2.238 +/- 0.279  2.084      1.16
      8 cubist_raw_sqrt_none_508a5f  2.331 +/- 0.321  2.016      1.20
      9 cubist_raw_none_none_6d96cc  2.341 +/- 0.319  2.064      1.17
      
      Members, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test R2  Test RPD
      1 plsr_raw_log_none_f34a30   2.347 +/- 0.221  2.121      0.163    1.14
      2 plsr_raw_sqrt_none_8af1ca  2.353 +/- 0.221  2.135      0.153    1.13
      3 plsr_raw_none_none_2ce313  2.361 +/- 0.220  2.155      0.136    1.12
      predict() uses member 1.
      Intervals      no member has intervals
      
      CV                           RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.347  12.7   0.077  0.552  1.27  1.924
      2 plsr_raw_sqrt_none_8af1ca  2.353  12.7   0.074  0.553  1.26  1.919
      3 plsr_raw_none_none_2ce313  2.361  12.8   0.068  0.553  1.26  1.919
      Test                         RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.121  11.7   0.163  0.398  1.14  1.775
      2 plsr_raw_sqrt_none_8af1ca  2.135  11.8   0.153  0.399  1.13  1.781
      3 plsr_raw_none_none_2ce313  2.155  11.9   0.136  0.400  1.12  1.787
      Training                     RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   1.701  9.2    0.643  0.779  1.69  1.389
      2 plsr_raw_sqrt_none_8af1ca  1.710  9.3    0.639  0.778  1.68  1.388
      3 plsr_raw_none_none_2ce313  1.723  9.3    0.634  0.776  1.67  1.388
      
      Members        re-tune: off; each member keeps evaluate()'s hyperparameters
                     applicability domain: none
                     runtime: <runtime>
      Log            3 warnings, 5 notes
                     <time> evaluate(): The stratified draw of the
                       train/test split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> evaluate(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> evaluate() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit() warning (skipped): The applicability
                       domain (AD) was not computed for any member: the calibration
                       set has 9 rows, fewer than `min_calib_rows` (30). Fit on more
                       rows, or lower `control_horizons(min_calib_rows = )` to 9 or
                       fewer; the calibration set needs at least 9 rows.
                     <time> fit(): The stratified draw of the
                       calibration split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> fit(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> fit() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit(): The re-tune is off
                       (`final_bayesian_iter = 0`, the default), so each member keeps
                       evaluate()'s hyperparameters; `configure(final_bayesian_iter =
                       )` above 0 turns it on.

# print() and summary() of a fitted object give each flag's line where it fires

    Code
      print(x)
    Output
      -- horizons_fit: 3 members, the top 3 of 9 configurations, refit ---------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
      
      Members, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test R2  Test RPD
      1 plsr_raw_log_none_f34a30   2.347 +/- 0.221  2.121      0.163    1.14
      2 plsr_raw_sqrt_none_8af1ca  2.353 +/- 0.221  2.135      0.153    1.13
        plsr_raw_none_none_2ce313  failed
      predict() uses member 1.
      CV above test: member 2 (test RPD 1.13, CV RPD 1.26)
      Member 1: 2 test predictions fell outside the response bound and were bound to
        prevent runaway metrics.
      1 member failed; collect_notes(x, type = "error")
      Intervals      member 1: 9 of 12 test values (75%) fell inside their 90%
                       intervals; mean width 7.5
      
      Log            3 warnings, 5 notes; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_fit summary: 3 members, the top 3 of 9 configurations, refit -------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
                     sample ids: sample_001, sample_002, sample_003, ...
                     range: 7480.4 to 615.2 cm-1; step: 19.28 cm-1
                     memory: <size>
      Configuration  9 configurations: cubist, plsr, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: Bulk_C
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 5, Bayesian iterations 0, CV folds 5
      Checks         validate() not run
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
                     response bound: 40.2; seed: 42
      Search         9 succeeded, 0 failed; ranked by CV RMSE
                     Bayesian search: 9 not run
                     runtime: <runtime>
      
      Configurations, ranked by CV RMSE
                                     CV RMSE          Test RMSE  Test RPD
      1 plsr_raw_sqrt_none_8af1ca    2.131 +/- 0.175  2.135      1.13
      2 plsr_raw_log_none_f34a30     2.133 +/- 0.178  2.121      1.14
      3 plsr_raw_none_none_2ce313    2.133 +/- 0.173  2.155      1.12
      4 rf_raw_sqrt_none_fdd808      2.187 +/- 0.268  2.124      1.14
      5 rf_raw_log_none_c79f1d       2.189 +/- 0.265  2.124      1.14
      6 rf_raw_none_none_b0d475      2.223 +/- 0.271  2.086      1.16
      7 cubist_raw_log_none_ad3e74   2.238 +/- 0.279  2.084      1.16
      8 cubist_raw_sqrt_none_508a5f  2.331 +/- 0.321  2.016      1.20
      9 cubist_raw_none_none_6d96cc  2.341 +/- 0.319  2.064      1.17
      
      Members, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test R2  Test RPD
      1 plsr_raw_log_none_f34a30   2.347 +/- 0.221  2.121      0.163    1.14
      2 plsr_raw_sqrt_none_8af1ca  2.353 +/- 0.221  2.135      0.153    1.13
        plsr_raw_none_none_2ce313  failed
      predict() uses member 1.
      CV above test: member 2, test RPD 1.130 (95% bootstrap interval [0.812, 1.302],
        12 test rows) is below the CV mean RPD 1.410
      Member 1: 2 test predictions fell outside the response bound and were bound to
        prevent runaway metrics.
      1 member failed; collect_notes(x, type = "error")
      Intervals      member 1: 9 of 12 test values (75%) fell inside their 90%
                       intervals; mean width 7.5
                     member 2: 11 of 12 test values (92%) fell inside their 90%
                       intervals; mean width 9.29
      
      CV                           RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.347  12.7   0.077  0.552  1.27  1.924
      2 plsr_raw_sqrt_none_8af1ca  2.353  12.7   0.074  0.553  1.26  1.919
      Test                         RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.121  11.7   0.163  0.398  1.14  1.775
      2 plsr_raw_sqrt_none_8af1ca  2.135  11.8   0.153  0.399  1.13  1.781
      Training                     RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   1.701  9.2    0.643  0.779  1.69  1.389
      2 plsr_raw_sqrt_none_8af1ca  1.710  9.3    0.639  0.778  1.68  1.388
      
      Members        re-tune: off; each member keeps evaluate()'s hyperparameters
                     applicability domain: none
                     runtime: <runtime>
      Log            3 warnings, 5 notes
                     <time> evaluate(): The stratified draw of the
                       train/test split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> evaluate(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> evaluate() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit() warning (skipped): The applicability
                       domain (AD) was not computed for any member: the calibration
                       set has 9 rows, fewer than `min_calib_rows` (30). Fit on more
                       rows, or lower `control_horizons(min_calib_rows = )` to 9 or
                       fewer; the calibration set needs at least 9 rows.
                     <time> fit(): The stratified draw of the
                       calibration split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> fit(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> fit() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit(): The re-tune is off
                       (`final_bayesian_iter = 0`, the default), so each member keeps
                       evaluate()'s hyperparameters; `configure(final_bayesian_iter =
                       )` above 0 turns it on.

# print() and summary() of an ensembled object show the ensemble against its best member, and its members' weights

    Code
      print(x)
    Output
      -- horizons_ensemble: weighted, 3 members --------------------------------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
      
      Ensemble       test RMSE 2.100, R2 0.200, RPD 1.15
                     best member 2.121, so the ensemble is 0.021 better
      Intervals      11 of 12 test values (92%) fell inside their 90% intervals; mean
                       width 9.29
      
      Members, ranked by CV RMSE
                                   Weight  CV RMSE          Test RMSE
      1 plsr_raw_log_none_f34a30   0.400   2.347 +/- 0.221  2.121
      2 plsr_raw_sqrt_none_8af1ca  0.350   2.353 +/- 0.221  2.135
      3 plsr_raw_none_none_2ce313  0.250   2.361 +/- 0.220  2.155
      Ensemble: 1 test prediction fell outside the response bound and was bound to
        prevent runaway metrics.
      
      Log            3 warnings, 5 notes; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_ensemble summary: weighted, 3 members ------------------------------
      Data           55 samples, 357 predictors (7480 to 615 cm-1), Bulk_C
                     sample ids: sample_001, sample_002, sample_003, ...
                     range: 7480.4 to 615.2 cm-1; step: 19.28 cm-1
                     memory: <size>
      Configuration  9 configurations: cubist, plsr, rf; 3 transformations, 1
                     preprocessing, 1 feature selection
                     outcome: Bulk_C
                     transformations: log, none, sqrt
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 5, Bayesian iterations 0, CV folds 5
      Checks         validate() not run
      Validation     test set of 12 samples (random split);
                     CV of 5 folds on 43
                     response bound: 40.2; seed: 42
      Search         9 succeeded, 0 failed; ranked by CV RMSE
                     Bayesian search: 9 not run
                     runtime: <runtime>
      
      Configurations, ranked by CV RMSE
                                     CV RMSE          Test RMSE  Test RPD
      1 plsr_raw_sqrt_none_8af1ca    2.131 +/- 0.175  2.135      1.13
      2 plsr_raw_log_none_f34a30     2.133 +/- 0.178  2.121      1.14
      3 plsr_raw_none_none_2ce313    2.133 +/- 0.173  2.155      1.12
      4 rf_raw_sqrt_none_fdd808      2.187 +/- 0.268  2.124      1.14
      5 rf_raw_log_none_c79f1d       2.189 +/- 0.265  2.124      1.14
      6 rf_raw_none_none_b0d475      2.223 +/- 0.271  2.086      1.16
      7 cubist_raw_log_none_ad3e74   2.238 +/- 0.279  2.084      1.16
      8 cubist_raw_sqrt_none_508a5f  2.331 +/- 0.321  2.016      1.20
      9 cubist_raw_none_none_6d96cc  2.341 +/- 0.319  2.064      1.17
      
      Members, ranked by CV RMSE
                                   CV RMSE          Test RMSE  Test R2  Test RPD
      1 plsr_raw_log_none_f34a30   2.347 +/- 0.221  2.121      0.163    1.14
      2 plsr_raw_sqrt_none_8af1ca  2.353 +/- 0.221  2.135      0.153    1.13
      3 plsr_raw_none_none_2ce313  2.361 +/- 0.220  2.155      0.136    1.12
      Intervals      no member has intervals
      
      CV                           RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.347  12.7   0.077  0.552  1.27  1.924
      2 plsr_raw_sqrt_none_8af1ca  2.353  12.7   0.074  0.553  1.26  1.919
      3 plsr_raw_none_none_2ce313  2.361  12.8   0.068  0.553  1.26  1.919
      Test                         RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   2.121  11.7   0.163  0.398  1.14  1.775
      2 plsr_raw_sqrt_none_8af1ca  2.135  11.8   0.153  0.399  1.13  1.781
      3 plsr_raw_none_none_2ce313  2.155  11.9   0.136  0.400  1.12  1.787
      Training                     RMSE   RRMSE  R2     CCC    RPD   MAE
      1 plsr_raw_log_none_f34a30   1.701  9.2    0.643  0.779  1.69  1.389
      2 plsr_raw_sqrt_none_8af1ca  1.710  9.3    0.639  0.778  1.68  1.388
      3 plsr_raw_none_none_2ce313  1.723  9.3    0.634  0.776  1.67  1.388
      
      Members        re-tune: off; each member keeps evaluate()'s hyperparameters
                     applicability domain: none
                     runtime: <runtime>
      
      Ensemble       test RMSE 2.100, R2 0.200, RPD 1.15
                     best member 2.121, so the ensemble is 0.021 better
                     method: weighted; weights: inverse out-of-fold RMSE; seed: 42
                     runtime: <runtime>
                     warning: The ensemble's own warning, as ensemble() records it.
      Intervals      11 of 12 test values (92%) fell inside their 90% intervals; mean
                       width 9.29
      
      Test                         Weight  RMSE   RRMSE  R2     CCC    RPD   MAE
        ensemble                           2.100  11.5   0.200  0.450  1.15  1.750
      1 plsr_raw_log_none_f34a30   0.400   2.121  11.7   0.163  0.398  1.14  1.775
      2 plsr_raw_sqrt_none_8af1ca  0.350   2.135  11.8   0.153  0.399  1.13  1.781
      3 plsr_raw_none_none_2ce313  0.250   2.155  11.9   0.136  0.400  1.12  1.787
      Ensemble: 1 test prediction fell outside the response bound and was bound to
        prevent runaway metrics.
      
      Log            3 warnings, 5 notes
                     <time> evaluate(): The stratified draw of the
                       train/test split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> evaluate(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> evaluate() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit() warning (skipped): The applicability
                       domain (AD) was not computed for any member: the calibration
                       set has 9 rows, fewer than `min_calib_rows` (30). Fit on more
                       rows, or lower `control_horizons(min_calib_rows = )` to 9 or
                       fewer; the calibration set needs at least 9 rows.
                     <time> fit(): The stratified draw of the
                       calibration split had too little data for 4 strata, so rsample
                       drew it on fewer. The number of observations in each quantile
                       is below the recommended threshold of 20. Stratification will
                       use 2 breaks instead.
                     <time> fit(): The stratified draw of the
                       cross-validation folds had too little data for 4 strata, so
                       rsample drew it on fewer. The number of observations in each
                       quantile is below the recommended threshold of 20.
                       Stratification will use 2 breaks instead.
                     <time> fit() warning (quality): The smallest
                       cross-validation fold has 8 rows to assess, so the
                       cross-validated metrics rest on few rows. 43 training rows in
                       5 folds; a metric undefined on a fold is NA.
                     <time> fit(): The re-tune is off
                       (`final_bayesian_iter = 0`, the default), so each member keeps
                       evaluate()'s hyperparameters; `configure(final_bayesian_iter =
                       )` above 0 turns it on.

