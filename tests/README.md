# tests/ - automatic tests

Unit tests that need no sampler package and start no worker processes and
no windows. They use fake log folders and the real sample logs in
`fixtures/`. All of them together take a few seconds.

Run them all from the package folder:

```
Rscript dev/run_unit_tests.R
```

Each file prints `<file>: all passed`; the first check that fails stops
with an error. The tests use `stopifnot()` (no test framework needed).

Run them yourself before a commit: `R CMD check` does not run them,
because `tests/` is left out of the built package (`.Rbuildignore`). Most
of them test internal functions, which `dev/run_unit_tests.R` makes
available by loading the package from its source folder.

## Files

| file | what it tests |
|---|---|
| `test_readers.R` | The nimble reader on a real nimble log and on made-up pieces (half a bar, other output inside a bar, Windows line ends), the `[observer]` error / warning lines, and the reader registry. |
| `test_readers_stan_jags.R` | The rstan and JAGS readers on real logs, cut at many points of a run (before, during and between chains, JAGS adaptation). |
| `test_status.R` | `run_status()`: progress and time left, stalled workers, errors, the end markers and which one wins, several bars per worker, 40 workers, workers started by rstan / jagsUI (`monitored_run()`), logs that cannot be read for a moment or hold odd bytes, that each notification is sent once (and a failing notify function is shown), and that a reader added with `register_reader()` reaches the monitor. |
| `test_messages.R` | The workers' messages on screen (each shown once, notes on / off, at most `max_messages`), the run's chain numbers in the labels, and short runs without a progress bar. |
| `test_open_monitor.R` | Where the monitor opens (RStudio Terminal tab or own window, the option `parallelobserver.window`), the command line that starts it (also paths with characters such as `&`), the quoting of text for PowerShell (`ps_quote()`, `base64_encode()`) and the screen file (`write_utf16()`). Nothing is opened. |
| `test_unix.R` | The Mac / Linux parts that can be tested on any system: is there a screen, which terminal program, reading `ps`, the Mac script file, the background monitor. |
| `test_nimble_parallel_parts.R` | The parts of `nimbleMCMC_parallel()` that need no workers: initial values and seed of each chain, putting results together, finding what the workers need, re-defining nimbleFunctions (this last part only when nimble is installed). |
| `test_worker_logging.R` | How a worker's errors and warnings reach its log: the wrapper around every call (result unchanged, at most 20 warnings, errors returned as a value), the method that wraps calls to monitored workers, and the command line that makes `monitored_run()` workers run their setup (paths with spaces and quotes). |
| `test_notify_push.R` | The push messages of `notify_push()`: the checks of its arguments, the message as JSON (escaped text, priority) and curl's settings. Nothing is sent. |
| `test_settings.R` | What is checked before a run starts: `refresh` and `stall_minutes`, `notify` and `notify_on`, `nchains`, the bar counts, the number of workers, and the log folder (new, holding files of an earlier run, cannot be created). |
| `test_requirements.R` | The message for a missing package (with the install command), which package each sampler needs, and that `monitored_run()` stops before starting anything when it is missing. Installs nothing. |

## fixtures/

Real worker logs, used by the reader tests:

| file | from |
|---|---|
| `nimble_bars.log` | nimble 1.4.1, 10 progress bars |
| `stan_two_chains.log` | rstan 2.32.7, one worker that ran chains 2 and 3 |
| `jags_two_chains.log` | jagsUI 1.6.3 in parallel, one worker that ran 2 chains |
| `jags_adapt.log` | rjags 4-17 with adaptation, burn-in and sampling |

Longer tests with real samplers and worker processes are in `dev/` (see
`dev/README.md`).
