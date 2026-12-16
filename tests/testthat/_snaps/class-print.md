# print() and summary() of a data object show its data and its log

    Code
      print(x)
    Output
      -- horizons_data: 4 samples ----------------------------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), responses: SOC, POM_C
      Log         1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples --------------------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), responses: SOC, POM_C
                  sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                  range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                  memory: <size>
      Configured  0 configurations
                  tuning defaults: grid size 10, Bayesian iterations 15, CV folds 5
      Checks      validate() not run
      Log         1 warning, 1 note
                  <time> spectra(): Read 1 OPUS file from 1 path: 4
                    scans and 3 predictors, with horizons <version>.
                  <time> add_response() warning (coverage): 2 of 4
                    samples matched the source, so 2 have no response values.

# print() and summary() of a configured object add the configurations

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
      Log         1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples, 6 configurations --------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
                  sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                  range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                  responses: POM_C
                  memory: <size>
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
                  outcome: SOC
                  transformations: log, none, sqrt
                  preprocessing: raw
                  feature selection: none
                  tuning: grid size 10, Bayesian iterations 15, CV folds 5
      Checks      validate() not run
      Log         1 warning, 1 note
                  <time> spectra(): Read 1 OPUS file from 1 path: 4
                    scans and 3 predictors, with horizons <version>.
                  <time> add_response() warning (coverage): 2 of 4
                    samples matched the source, so 2 have no response values.

# print() and summary() of a validated object add validate()'s checks

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
      Checks      validate(): 0 errors, 1 warning
      Log         1 warning, 1 note; summary() for the full record
    Code
      summary(x)
    Output
      -- horizons_data summary: 4 samples, 6 configurations --------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
                  sample ids: SAMPLE_001, SAMPLE_002, SAMPLE_003, ...
                  range: 4000.0 to 3996.0 cm-1; step: 2.00 cm-1
                  responses: POM_C
                  memory: <size>
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
                  outcome: SOC
                  transformations: log, none, sqrt
                  preprocessing: raw
                  feature selection: none
                  tuning: grid size 10, Bayesian iterations 15, CV folds 5
      Checks      validate(): 0 errors, 1 warning
                  failed: Sample size (warning)
                  outliers flagged: 1 spectral, 0 response; 0 removed
                  response trim requested: 1.5 x IQR, on evaluate()'s training rows
      Log         1 warning, 1 note
                  <time> spectra(): Read 1 OPUS file from 1 path: 4
                    scans and 3 predictors, with horizons <version>.
                  <time> add_response() warning (coverage): 2 of 4
                    samples matched the source, so 2 have no response values.

