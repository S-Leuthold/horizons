# print() of a data object shows its data and its log

    Code
      print(x)
    Output
      -- horizons_data: 4 samples ----------------------------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), responses: SOC, POM_C
      Log         1 warning, 1 note; summary() for the full record

# print() of a configured object adds the configurations

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
      Log         1 warning, 1 note; summary() for the full record

# print() of a validated object adds validate()'s checks

    Code
      print(x)
    Output
      -- horizons_data: 4 samples, 6 configurations ----------------------------------
      Data        4 samples, 3 predictors (4000 to 3996 cm-1), SOC
      Configured  6 configurations: cubist, rf; 3 transformations, 1 preprocessing, 1
                  feature selection
      Checks      validate(): 0 errors, 1 warning
      Log         1 warning, 1 note; summary() for the full record

