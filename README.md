# parallelobserver

Live progress, time left and a watchdog for MCMC chains that run in parallel
R worker processes. The progress bars that workers print normally go
nowhere; this package gives every worker its own log file and shows them in a
separate window, refreshed every 30 s.

Status: step 1 of the plan, **nimble on Windows**. Stan, JAGS, Mac and Linux
come next.

## Use

The only change to your code is `makeCluster()` → `monitored_cluster()`:

```r
pkgload::load_all("path/to/parallelobserver")   # or library(parallelobserver) once installed
library(parallel)

cl <- monitored_cluster(3, run_name = "set1")   # opens the monitor window
res <- parLapply(cl, 1:3, run_chain)            # your code, unchanged
stopCluster(cl)                                 # the window shows "done"
```

Optional:

```r
cl <- monitored_cluster(
  3, run_name = "set1",
  log_dir = "monitor_logs/set1",  # default: monitor_logs/<run_name>
  refresh = 30,                   # seconds between updates
  stall_minutes = 60,             # warn when no progress for this long
  bars_per_worker = 3,            # if each chain runs mcmc$run() in 3 chunks
  notify = notify_popup()         # pop-up on error / stop / stall / done (off by default)
)

# record an error that ends your code, and stop the cluster at the end:
res <- run_with_monitor(cl, parLapply(cl, 1:3, run_chain))

attach_monitor("monitor_logs/set1")   # reopen a closed window
run_status("monitor_logs/set1")       # print the status in any R session
```

`notify` can be any `function(event)`; `event` has `type`, `message`,
`run_name`, `time` and `log_dir`. It runs in the monitor's own R process.

## What the window shows

```
run: set1   engine: nimble   started 07 Dec 11:41
worker 1    ███████████████░░░░░░░░░  65%  bar 2/2   sampling
worker 2    ████████████████░░░░░░░░  65%  bar 2/2   sampling
worker 3    ░░░░░░░░░░░░░░░░░░░░░░░░   0%  bar 1/2   ERROR (see below)
overall 66%   elapsed 3 min   left ~2 min   last log change 0 s ago
STATUS: running
```

Watchdog: main R session gone ("STOPPED at 29%"), a worker process gone,
errors and warnings from workers (with time), no progress for
`stall_minutes`, a run stopped with Esc / the Stop button ("STOPPED BEFORE
THE CHAINS FINISHED"; also when `stopCluster()` is called while a bar is
still running), and "done" with the total time. The window stays open at
the end. Closing it never affects the run.

## How it works

- Each worker writes its output to `worker_<k>.log` (`sink(split = TRUE)`, so
  a `makeCluster(outfile = ...)` log keeps working).
- Every call sent to a worker is wrapped so that errors and warnings are
  written to that worker's log as `[observer] <time> ERROR: ...` lines; the
  results and the errors your code sees are unchanged.
- The monitor is a plain `Rscript` (`inst/scripts/monitor_main.R`) that only
  reads files. On Windows it is started through Windows' process service
  (WMI), because a window started with `start` from R is closed when that R
  session ends.
- Readers turn a log into progress, one per engine (`R/readers.R`). Add one
  with `register_reader("engine", fun)`.

## Files in a run's log folder

| file | written by | content |
|---|---|---|
| `run_info.dcf` | main session | run name, engine, process ids, settings |
| `worker_<k>.log` | worker k | everything the worker prints |
| `done` / `error` / `interrupted` | main session | end markers |
| `status.txt` | monitor | the latest screen as text |
| `monitor_state.rds` | monitor | timing memory (for time left) |

## Development

```
Rscript dev/run_unit_tests.R                 # unit tests (no nimble needed)
Rscript dev/scenarios/scenario.R normal      # tiny nimble model, 3 chains
```

Scenarios: `normal`, `worker_error`, `kill_main`, `close_monitor`,
`foreach_error`, `stall`. `Rscript dev/test_stop_markers.R` checks how runs
end (done / stopped early) with real worker processes;
`Rscript dev/test_code_version.R` checks the warning when an R session runs
an older version of the code than the files on disk.

After changing the code, reload it in an open R session
(`pkgload::load_all()`) before the next run. Otherwise the session keeps the
old version; `monitored_cluster()` warns about this and the monitor window
shows a note.
