# validate() passed logic and CLI output / passed=TRUE with only WARNINGs (no ERRORs)

    Code
      validate(make_configured_hd(n_samples = 40, cv_folds = 2L), verbose = TRUE)
    Output
      ├─ Validating...
      │  ├─ ⚠ Samples: 40 (≥ 50)
      │  ├─ ✓ CV feasibility: 32 training rows for 2 folds (need > 2)
      │  ├─ ✓ Outcome variance: 23.64
      │  ├─ ✓ Missing: 0/40 (0%)
      │  ├─ ✓ Near-zero variance: 0
      │  ├─ ✓ Cubist feasibility: 40 x 50 cells, 0 config(s) flagged
      │  ├─ ✓ Window across a gap: none
      │  ├─ ℹ Spectral outliers: 1
      │  ├─ ℹ Response outliers: 0
      │  └─ Status: PASSED with warnings
      │

# validate() passed logic and CLI output / CLI output shows PASSED when all clean

    Code
      validate(hd, verbose = TRUE)
    Output
      ├─ Validating...
      │  ├─ ✓ Samples: 100 (≥ 50)
      │  ├─ ✓ CV feasibility: 80 training rows for 5 folds (need > 5)
      │  ├─ ✓ Outcome variance: 26.61
      │  ├─ ✓ Missing: 0/100 (0%)
      │  ├─ ✓ Near-zero variance: 0
      │  ├─ ✓ Cubist feasibility: 100 x 50 cells, 0 config(s) flagged
      │  ├─ ✓ Window across a gap: none
      │  ├─ ℹ Spectral outliers: 2
      │  ├─ ℹ Response outliers: 1
      │  └─ Status: PASSED
      │

# validate() passed logic and CLI output / CLI output shows FAILED when ERROR present

    Code
      validate(hd, verbose = TRUE)
    Output
      ├─ Validating...
      │  ├─ ✓ Samples: 100 (≥ 50)
      │  ├─ ✓ CV feasibility: 80 training rows for 5 folds (need > 5)
      │  ├─ ✗ Outcome variance: 0
      │  ├─ ✓ Missing: 0/100 (0%)
      │  ├─ ✓ Near-zero variance: 0
      │  ├─ ✓ Cubist feasibility: 100 x 50 cells, 0 config(s) flagged
      │  ├─ ✓ Window across a gap: none
      │  ├─ ℹ Spectral outliers: 2
      │  ├─ ℹ Response outliers: not run
      │  └─ Status: FAILED
      │
    Condition
      Warning:
      Response outlier detection did not run: the outcome's IQR is zero.

# validate() passed logic and CLI output / CLI output shows outlier removal summary when removal happens

    Code
      validate(hd, remove_outliers = TRUE, verbose = TRUE)
    Output
      ├─ Validating...
      │  ├─ ✓ Samples: 97 (≥ 50)
      │  ├─ ✓ CV feasibility: 77 training rows for 5 folds (need > 5)
      │  ├─ ✓ Outcome variance: 27.09
      │  ├─ ✓ Missing: 0/97 (0%)
      │  ├─ ✓ Near-zero variance: 0
      │  ├─ ✓ Cubist feasibility: 97 x 50 cells, 0 config(s) flagged
      │  ├─ ✓ Window across a gap: none
      │  ├─ ℹ Spectral outliers: 3
      │  ├─ ℹ Response outliers: 1 on the whole table, not removed
      │  │  └─ Trim requested: evaluate() fences its training partition (1.5 x IQR) and trims training rows only; test rows untouched
      │  ├─ Removed 3 spectral outliers before any split
      │  ├─ 97 samples remaining, which a later test set is drawn from
      │  └─ Status: PASSED
      │

