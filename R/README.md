# R/ - the package code

All the code of the package. Each file covers one topic. Every file starts
with a header (date, author, what is inside), every function has a comment
above it that explains what it does, its arguments and what it returns,
and the exported functions also have roxygen documentation (`#'` lines)
with examples. roxygen2 turns these `#'` lines into the help pages in
`man/` and into `NAMESPACE` (`roxygen2::roxygenise()`, see the main
README).

## The scripts

### What users call

| file | what it does |
|---|---|
| `monitored_cluster.R` | `monitored_cluster()`: the replacement for `parallel::makeCluster()`. Makes the workers, gives each one a log file, writes the run's settings and opens the monitor. Also `run_with_monitor()` (records how your code ended: done, error, Esc) and the `stopCluster()` method that records the end of the run. Holds helpers shared with `monitored_run()`. |
| `monitored_run.R` | `monitored_run()`: monitors samplers that start their own workers (rstan, jagsUI, R2jags). While the wrapped call runs, every new worker sets up its own log (see `worker_setup.R`). |
| `nimble_parallel.R` | `nimbleMCMC_parallel()`: the same as `nimble::nimbleMCMC()`, but the chains run in parallel monitored workers. Splits the chains over the workers, runs nimble's steps in each worker, and puts the results together in the form `nimbleMCMC()` returns. |
| `status.R` | `run_status()`: reads a run's log folder and works out the status of each worker: progress, time left, stalled or not, errors, and how the run ended. Used by the monitor and by users. |
| `readers.R` | The reader system (`register_reader()`, `get_reader()`): a reader turns the text of one worker log into progress bars. Also the nimble reader `read_nimble()`, nimble's notes / warnings, and the `[observer]` lines this package writes. |
| `readers_stan_jags.R` | The readers for rstan (`read_stan()`) and for rjags / jagsUI / R2jags (`read_jags()`). |
| `monitor.R` | The monitor: where it opens (RStudio Terminal tab, own window, background), drawing the screen, the update loop, `attach_monitor()` and the notification `notify_popup()`. |

### Behind the scenes

| file | what it does |
|---|---|
| `format.R` | The text of the monitor screen: bars, times, the message list (`format_status()`, also how a status is printed). |
| `monitor_unix.R` | Opening the monitor on Mac (Terminal app) and Linux (a terminal program), or in the background when there is no screen. |
| `worker_logging.R` | How a worker's output goes into its log file, and how errors and warnings of every call sent to a worker are written to the log as `[observer]` lines. |
| `worker_setup.R` | The small setup that workers started by rstan / jagsUI / R2jags run first: take a worker number, open the log, log errors, switch on the JAGS progress bar. |
| `nimble_functions_transfer.R` | Finds what the workers of `nimbleMCMC_parallel()` need (your nimbleFunctions, model switches, objects, packages) and defines your nimbleFunctions again inside each worker. |
| `run_info.R` | The files of a run's log folder: writing and reading the run's settings (`run_info.dcf`), the end markers (`done`, `error`, `interrupted`) and reading logs. |
| `process.R` | Checks whether processes are still running (`tasklist` on Windows, `ps` on Mac / Linux). Only reads; never stops anything. |
| `code_version.R` | Notices when an R session runs an older version of the package code than the files on disk, and warns. |
| `parallelobserver-package.R` | The text of the package's overview help page (`?parallelobserver`), the package-wide import of `parallel::stopCluster()`, and `.onLoad()` (what happens when the package is loaded). |
| `requirements.R` | The clear message when a needed sampler package is missing (`need_package()`): what is missing and the command to install it, plus advice for software R cannot install (JAGS, a C++ compiler). Used by `nimbleMCMC_parallel()` and `monitored_run()`. |

## How the pieces fit together

```
your R session                         worker processes
--------------                         ----------------
monitored_cluster() / monitored_run()  print to worker_<k>.log
  (monitored_cluster.R,                  (worker_logging.R,
   monitored_run.R, nimble_parallel.R)    worker_setup.R)
        |                                        |
        | writes run_info.dcf, end markers       | logs
        v  (run_info.R)                          v
                    the run's log folder
                            |
                            | reads (only)
                            v
            monitor process (inst/scripts/monitor_main.R)
            monitor_loop() in monitor.R / monitor_unix.R
              -> run_status() (status.R, readers*.R, process.R)
              -> format_status() (format.R)
              -> screen, status.txt, notifications
```

## Some details

- **Workers started by a sampler package** (`monitored_run()`): while the
  wrapped call runs, parallel's default `rscript_args` is set so that every
  new worker first runs a small setup (`worker_setup.R`); it is put back
  afterwards. The setup takes the next free worker number (a file in
  `slots/`), opens its log and logs errors as in `worker_logging.R`.
- **Drawing on Windows:** the screen is drawn with one `cmd` call per
  update, because R's own console output was very slow while the run kept
  the computer busy.
- **The own window on Windows** is started through Windows' process
  service (WMI, via PowerShell), so that it survives the R session. In
  RStudio the Terminal tab is used instead and no PowerShell is involved.

## Exported functions

`monitored_cluster()`, `run_with_monitor()`, `monitored_run()`,
`nimbleMCMC_parallel()`, `attach_monitor()`, `run_status()`,
`format_status()`, `register_reader()`, `get_reader()`, `read_nimble()`,
`read_stan()`, `read_jags()`, `notify_popup()` (see `NAMESPACE`). All
other functions are internal.
