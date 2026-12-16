# a d13C-like outcome with outcome_range = c(-Inf, Inf) / summary() shows the range when it is not the default

    Code
      summary(cfg)
    Output
      -- horizons_data summary: 250 samples, 1 configuration -------------------------
      Data           250 samples, 10 predictors (4000 to 3982 cm-1), SOC
                     sample ids: S001, S002, S003, ...
                     range: 4000.0 to 3982.0 cm-1; step: 2.00 cm-1
                     memory: <size>
      Configuration  1 configuration: rf; 1 transformation, 1 preprocessing, 1
                     feature selection
                     outcome: SOC; outcome range: c(-Inf, Inf)
                     transformations: none
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 2, Bayesian iterations 0, CV folds 3
      Checks         validate(): 0 errors
                     outliers flagged: 0 spectral, 0 response; 0 removed
      Log            (empty)
    Code
      summary(plain)
    Output
      -- horizons_data summary: 60 samples, 1 configuration --------------------------
      Data           60 samples, 10 predictors (4000 to 3982 cm-1), SOC
                     sample ids: S001, S002, S003, ...
                     range: 4000.0 to 3982.0 cm-1; step: 2.00 cm-1
                     memory: <size>
      Configuration  1 configuration: rf; 1 transformation, 1 preprocessing, 1
                     feature selection
                     outcome: SOC
                     transformations: none
                     preprocessing: raw
                     feature selection: none
                     tuning: grid size 2, Bayesian iterations 0, CV folds 3
      Checks         validate(): 0 errors
                     outliers flagged: 0 spectral, 0 response; 0 removed
      Log            (empty)

# the remedy text / points at the property's physical bounds, not the data's

    Code
      check_outcome_range(obj, verb = "evaluate")
    Condition
      Error:
      ! SOC lies outside `outcome_range`, c(0, Inf), so `evaluate()` would score it against predictions clamped to that range.
      x 60 of 60 values below the lower bound 0 (minimum -25.64)
      i `outcome_range` is the outcome's physical range, set by `configure()`. The default, `c(0, Inf)`, is for non-negative properties.
      i Re-run `configure()` with the property's physical bounds as `outcome_range`: `c(-Inf, Inf)` for a signed property.

