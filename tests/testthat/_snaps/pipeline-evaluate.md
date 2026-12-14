# evaluate() - the progress tree / prints each config's result, the counts and the best config, fresh and resumed, and nothing when quiet

    Code
      invisible(run())
    Output
      
      ┌ Evaluation ──────────────────────────────────────────────────
      │
      │  Dropped 2 rows with NA outcome
      │  Split: 46 train / 12 test (80/20, stratified)
      │  Stratified split on fewer strata: too little data for 4
      │  Tuning: 3-fold CV (stratified), grid = 2, bayesian = 0
      │  Stratified CV on fewer strata: too little data for 4
      │  Configs: 3 total
      │  Isolated fits: cubist, each fit in a process of its own (control_horizons(isolate = FALSE) turns it off)
      │
      │  ├─ [1/3] Random Forest + none + raw + none
      │  │  ├─ Test metrics: RPD = 2.12, R² = 0.6, RMSE = 0.5
      │  │  └─ ✓ 3.2s
      │  ├─ [2/3] Cubist + none + raw + none
      │  │  ├─ Search skipped (grid RPD below the prune threshold)
      │  │  ├─ Test metrics: RPD = 0.88, R² = 0.6, RMSE = 0.5
      │  │  ├─ Search-skipped config warned
      │  │  └─ ✓ 0.5s
      │  └─ [3/3] Random Forest + none + raw + none
      │     ├─ FAILED: Grid search failed: mocked
      │     ├─ Failed config warned
      │     └─ ✗ 0.1s
      │
      │  Results: 1 success, 1 search skipped, 1 failed
      └─ Best: cfg_001 (Random Forest) — CV RMSE = 0.75 (test RMSE = 0.5)
      ──────────────────────────────────────────────────────────────

---

    Code
      invisible(run())
    Output
      
      ┌ Evaluation ──────────────────────────────────────────────────
      │
      │  Dropped 2 rows with NA outcome
      │  Split: 46 train / 12 test (80/20, stratified)
      │  Stratified split on fewer strata: too little data for 4
      │  Tuning: 3-fold CV (stratified), grid = 2, bayesian = 0
      │  Stratified CV on fewer strata: too little data for 4
      │  Configs: 3 total (2 from checkpoint)
      │  Isolated fits: cubist, each fit in a process of its own (control_horizons(isolate = FALSE) turns it off)
      │
      │  ├─ [1/3] Random Forest + none + raw + none
      │  │  └─ loaded from checkpoint
      │  ├─ [2/3] Cubist + none + raw + none
      │  │  └─ loaded from checkpoint
      │  └─ [3/3] Random Forest + none + raw + none
      │     ├─ FAILED: Grid search failed: mocked
      │     ├─ Failed config warned
      │     └─ ✗ 0.1s
      │
      │  Results: 1 success, 1 search skipped, 1 failed
      └─ Best: cfg_001 (Random Forest) — CV RMSE = 0.75 (test RMSE = 0.5)
      ──────────────────────────────────────────────────────────────

