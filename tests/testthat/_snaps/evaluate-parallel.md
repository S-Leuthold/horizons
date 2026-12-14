# monitor_evaluate() / renders every line of its display

    Code
      .render_monitor(stats, manifest)
    Output
      ──────────────────────────────────────────────────
        evaluate() monitor — <time>
        Parallel:  4 configurations at a time, one worker each (4 daemons); longest first.
        Data:      120 training and 30 test rows of SOC, hash 0123456789ab
        Settings:  grid_size = 10, outcome_range = -Inf, Inf
      ──────────────────────────────────────────────────
      
        Progress:  3 / 4 (75%)
        Ignored:   7 checkpoints (3 earlier checkpoint format, 1 other data, 1 other tuning settings, 2 earlier schema)
        Unreadable: cfg_009.rds
        Rate:      12.3 models/hr
        ETA:       5 min
        Best:      cfg_002 — RPD = 2.346
      
        Recent completions:
          • cfg_002 RPD = 2.346
          • cfg_003 failed
      
      ──────────────────────────────────────────────────

