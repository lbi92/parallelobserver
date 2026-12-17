# dev/ - scripts for developing and testing the package

Not part of the package (excluded in `.Rbuildignore`). Run every script
from the package folder, e.g. `Rscript dev/run_unit_tests.R`. They load the
package from its source with `pkgload::load_all()`, so the package need
not be installed (`pkgload` must be).

## Automatic checks

| script | what it does | needs |
|---|---|---|
| `run_unit_tests.R` | Runs all unit tests in `tests/` (a few seconds). | pkgload |
| `test_stop_markers.R` | How a run ends with real worker processes: `stopCluster()` during and after the chains, a spare worker, Esc / the Stop button, normal end. No window. | pkgload |
| `test_code_version.R` | The warning when an R session runs older package code than the files on disk. Works on a temporary copy of the package. No window. | pkgload |
| `test_nimble_parallel.R` | `nimbleMCMC_parallel()` against nimble's own `nimbleMCMC()` / `runMCMC()` with real models: identical chains, summary, WAIC, own distributions and samplers, error cases, no worker processes left behind. Compiles; a few minutes. No window. | nimble, coda, a C++ compiler |

## Manual checks (they open a window or a pop-up)

| script | what it does |
|---|---|
| `fake_run.R` | A fake run with 2 workers and no sampler: `Rscript dev/fake_run.R <log_dir> <main_pid>`. Opens the monitor; write lines to the worker logs by hand to see how it reacts. |
| `popup_test.R` | Shows one test pop-up of `notify_popup()`. |

## Other

| script | what it does |
|---|---|
| `make_logo.R` | Draws the hexagon logo (an owl in front of the moon, perched on a trace plot of four chains) and saves it as `man/figures/logo.png`. Uses only R's own grid package (R 4.2 or newer) and the Georgia font. Change the colours at the top of the script and run it again to change the logo. |

## scenarios/ - test runs with real samplers and the monitor

| file | what it is |
|---|---|
| `scenario.R` | A tiny nimble model, 3 chains in 2 pieces each, with `monitored_cluster()`. `Rscript dev/scenarios/scenario.R <case>` with case `normal`, `worker_error`, `kill_main`, `close_monitor`, `foreach_error` or `stall`. |
| `engine_scenario.R` | A logistic regression with `monitored_run()`: `Rscript dev/scenarios/engine_scenario.R <case>` with case `jags_normal`, `jags_error`, `jags_kill`, `stan_normal`, `stan_more` (3 chains on 2 cores) or `r2jags_normal`. Needs the sampler package (and JAGS for the JAGS cases). |
| `logistic.stan` | The Stan model of `engine_scenario.R`. |
| `logistic.rds` | rstan's compiled copy of that model (made automatically, ignored by git). |
| `out/` | The log folders of the test runs (ignored by git). |

The part of each scenario between the "user code" lines is what a normal
user would write; the only change is the package's function. The cases
`kill_main`, `close_monitor` and `stall` are the same run as `normal`: the
tester kills the main R process, closes the monitor or freezes a worker by
hand while it runs, and checks what the monitor shows.

## Building and checking the package

From the package folder:

```sh
R CMD build .                                       # makes parallelobserver_<version>.tar.gz
R CMD check --no-manual parallelobserver_*.tar.gz
```

`.Rbuildignore` keeps `dev/`, `tests/`, the folder READMEs and test logs
out of the built package, so `R CMD check` does not run the unit tests;
run `Rscript dev/run_unit_tests.R` for those. The `.tar.gz` and
`.Rcheck/` results are ignored by git. Test runs write their logs to
`monitor_logs/` and `dev/scenarios/out/`, also ignored by git.
