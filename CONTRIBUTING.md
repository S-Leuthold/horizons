# Contributing to horizons

Contributions to horizons are more than welcome. If you work with mid-infrared spectra, I'd encourage you to try these methods on your own data and tell me where they break, what doesn't make sense, or which methods might be better suited to a given step. Feel free to open an issue, ask a question or open a pull request, or email me at sam.leuthold@colostate.edu.

## Issues

[Open an issue](https://github.com/S-Leuthold/horizons/issues) to report a bug, ask a question or suggest an idea. For a bug, it helps to include what you ran, what you expected and what happened, plus `sessionInfo()`. A small reproducible example also helps (using [reprex](https://reprex.tidyverse.org) is great, but not required).

## Pull requests

Open them against the `development` branch; `main` holds releases. For something large, a quick issue first saves us both from surprises. A few practical notes:

- Add a line to `NEWS.md` for anything a user would notice, and tests for what you changed.
- New files in `R/` need adding to the `Collate` field in `DESCRIPTION`, or they are left out of the installed package.
- Run the tests with `NOT_CRAN` set, as CI does: `Sys.setenv(NOT_CRAN = "true"); devtools::test()`.
- Style follows the existing code: explicit `pkg::` namespaces, roxygen2 for every function, and `cli` for messages.

CI runs the tests on Linux. A second check, the `cross-platform` workflow, runs the parallel code end to end on Windows and macOS, where processes, signals and library paths behave differently: `evaluate()`, `fit()` and `predict()` on mirai daemons at each `workers_per_config` width, each compared with the same run made sequentially, an interrupted run and its resume, and the engine contract tests (`tests/testthat/test-engine-contract.R`). It takes between half an hour and two and a half hours, so it runs only on a pull request that changes the check itself or the engine contract tests, and on each push to `development` that changes a file listed in `.github/slow-tier-paths.txt`. In a fork with Actions enabled, you can start it by hand from the Actions tab (Run workflow), choosing the branch and the runner. You can also run it locally: install the package's suggested packages, which the check needs (for example with `pak::local_install_dev_deps()`), and the package from your checkout with `R CMD INSTALL .`, then run `Rscript .github/scripts/parallel-end-to-end.R` from the repository root. The first run downloads the public KSSL library from OSSL into horizons' cache, where later runs find it. Each run writes its summary and logs to a new `horizons-e2e-` directory in the system's temporary directory, named at the top of its output; set `HORIZONS_E2E_OUT` to choose another.

Don't worry about getting all of that right. I'm happy to help get a pull request over the line.

## Conduct

Be kind.
