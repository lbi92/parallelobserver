# parallelobserver

Live progress, time left and a watchdog for MCMC chains that run in parallel
R worker processes. The progress bars that workers print normally go
nowhere; this package gives every worker its own log file and shows them,
refreshed every 30 s, in a tab of RStudio's Terminal pane (when you work in
RStudio) or else in a separate window.

Status: **nimble, rstan and rjags / jagsUI / R2jags, tested on Windows**.
Mac and Linux are built but **not tested yet** (see "How it works" below).

## Use

The only change to your code is `makeCluster()` → `monitored_cluster()`:

```r
pkgload::load_all("path/to/parallelobserver")   # or library(parallelobserver) once installed
library(parallel)

cl <- monitored_cluster(3, run_name = "set1")   # opens the monitor (RStudio Terminal tab or window)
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
  # bars_total = 6,               # or: bars of the whole run (6 chains on 3 workers)
  notify = notify_popup(),        # pop-up on error / stop / stall / done (off by default)
  show_notes = FALSE,             # also show nimble's [Note] lines (warnings are always shown)
  max_messages = 30               # at most this many message lines on screen (Inf: all)
)

# record an error that ends your code, and stop the cluster at the end:
res <- run_with_monitor(cl, parLapply(cl, 1:3, run_chain))

attach_monitor("monitor_logs/set1")   # reopen a closed monitor
run_status("monitor_logs/set1")       # print the status in any R session
run_status("monitor_logs/set1", show_notes = TRUE, max_messages = Inf)   # with all messages
```

`notify` can be any `function(event)`; `event` has `type`, `message`,
`run_name`, `time` and `log_dir`. It runs in the monitor's own R process.

### nimble: `nimbleMCMC_parallel()` (the whole parallel run in one call)

Same arguments and same result as `nimble::nimbleMCMC()`, but the chains run
in parallel worker processes, with the monitor:

```r
samples <- nimbleMCMC_parallel(
  code = code, constants = constants, data = data, inits = inits,
  monitors = c("mu", "sigma"), niter = 10000, nburnin = 2000, nchains = 4,
  setSeed = 1:4, samplesAsCodaMCMC = TRUE,
  run_name = "model1")                       # optional: name in the monitor
```

- It is a wrapper around nimble's own steps (`nimbleModel()`,
  `configureMCMC()`, `buildMCMC()`, `compileNimble()`, `runMCMC()`), run in
  each worker for its share of the chains. Each worker compiles once.
  Updating nimble updates what runs.
- Same chains as `nimbleMCMC()`: with `setSeed` and initial values for all
  stochastic nodes (or an `inits` function), every chain is identical
  (tested).
- Sent to the workers automatically: your own nimbleFunctions used in the
  model or in `configure` (distributions, functions, samplers; they are
  defined again in each worker from their definition), switches used in
  `if()` in the model code, objects used by an `inits` function, and
  attached packages whose functions the model uses.
- Your own MCMC configuration: `configure = function(conf) { conf$addSampler(...) }`
  runs in every worker between `configureMCMC()` and `buildMCMC()`;
  arguments of `configureMCMC()` (e.g. `monitors2`, `thin2`) can be given
  directly.
- If something is not found: `export = c("name")`, or
  `worker_setup = function() source("R/my_functions.R")` (also for
  distributions registered by hand with `registerDistributions()`).
- `ncores` (default: one per chain, at most the cores minus one); more
  chains than workers are dealt out in turn.
- `summary = TRUE` and `WAIC = TRUE` use all chains together. WAIC is
  computed after sampling from the saved samples (nimble's
  `calculateWAIC()`), so `monitors` must include the stochastic nodes the
  data depend on; this is checked before sampling starts. `nimbleMCMC()`
  computes WAIC while sampling instead, so with `thin > 1` the values can
  differ slightly.
- Esc / Stop or an error also stops the worker processes.
- `show_notes` and `max_messages` work as in `monitored_cluster()` (see
  "What the window shows").
- Not supported: a `model` object instead of `code` (it cannot be moved to
  another process).

`dev/examples/impala_run_everything_monitored.R` uses it for a real model.
`dev/examples/VR_run_monitored.R` (wild dog vital rates) uses it with the
project's own samplers (`configure`) and distributions registered by hand
(`worker_setup` sources the project's `R/` folder); its chains were
identical to those of the project's own parallel chain runner (tested).

### Moving a nimble run from one session to workers yourself

`nimbleMCMC_parallel()` does this for you. If you write your own worker
code instead: workers start as empty R sessions. Two things that work in
your own session then need to be sent along:

- **Your own nimbleFunctions** (e.g. a custom distribution): `source()` their
  file inside the worker function, before the model is built.
- **Toggles used in `if()` in the model code**: nimble looks a name up in
  `constants` first and then in the global environment. A toggle that is only
  in your global environment (e.g. `fix_sa <- FALSE` left out of `constants`)
  gives in a worker "Cannot evaluate condition of 'if' statement". Put it into
  `constants`, or put the values into the worker's global environment (e.g.
  `list2env(toggles, envir = globalenv())` inside the worker function).

### rstan, jagsUI and R2jags (they start their own workers)

`rstan::sampling(..., cores = 4)`, `jagsUI::jags(..., parallel = TRUE)` and
`R2jags::jags.parallel()` make their own cluster, so there is no `makeCluster()` to replace. Wrap the
call in `monitored_run()` instead; the call itself stays as it is:

```r
fit <- monitored_run(
  sampling(model, data = d, chains = 4, cores = 4),
  engine = "stan", run_name = "model1",
  bars_total = 4)                         # optional: number of chains

out <- monitored_run(
  jags(data, inits, params, "model.txt", n.chains = 3, n.burnin = 1000,
       n.iter = 5000, parallel = TRUE),
  engine = "jags", run_name = "model2",
  bars_total = 6)                         # optional: chains x 2 (burn-in + sampling)
```

The same options as `monitored_cluster()` work (`log_dir`, `refresh`,
`stall_minutes`, `notify`, ...). Without `bars_total` the window shows each
worker's current bar; with it, overall progress and time left, also when
there are more chains than cores (then a worker runs several chains one
after the other, and the window counts them all).

- rstan: one bar per chain, from rstan's iteration lines (keep `refresh`
  above 0; the default prints every 10%).
- JAGS: rjags draws a text bar only in interactive sessions, and jagsUI
  turns it off for parallel chains. In the monitored workers (only there)
  it is switched on and written straight to the worker log. One bar for
  burn-in (if `n.burnin > 0`) and one for sampling per chain; adaptation is
  shown as "adapting 40%" but not counted, because whether JAGS adapts
  depends on the model.
- Only workers started with `parallel::makeCluster()` while the code runs
  are monitored. Chains run in the main session (`cores = 1`,
  `parallel = FALSE`) are not.
- rjags used in your own cluster code: `monitored_cluster(engine = "jags")`.
  rstan in your own cluster code: `monitored_cluster(engine = "stan")`.
- R2jags `jags.parallel()`: always runs a burn-in, so `bars_total` = chains
  x 2. (R2jags itself evaluates `n.iter`, `n.burnin` etc. inside the
  workers: pass plain numbers, or objects listed in `export_obj_names`.)
- Not covered: cmdstanr (it runs CmdStan programs, not R workers).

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

Messages from the workers are listed under the bars, each text once with
the workers that printed it:

```
Messages from workers (notes hidden; show_notes = TRUE shows them):
  workers 1-4          WARNING  package 'nimble' was built under R version 4.5.3
  worker 3   11:52:07  ERROR    object 'N' not found
```

- Errors and warnings are always shown: those the workers print and
  nimble's own (`[Warning] ...`, warnings from compiled code).
- nimble's `[Note] ...` lines only with `show_notes = TRUE` (default
  `FALSE`; notes that run over several lines are joined).
- At most `max_messages` lines (default 30): errors first, then the newest
  warnings, then the newest notes. Long lines are cut at the window edge.
  `status.txt` in the log folder always has all of them, uncut.

Short runs: nimble prints no progress bar for fewer than 55 iterations. A
worker then shows "chain k - sampling (no progress bar)" while it samples,
and every worker that finished without an error shows 100% when the run is
done ("overall 100% (all finished)").

## How it works

- Each worker writes its output to `worker_<k>.log` (`sink(split = TRUE)`, so
  a `makeCluster(outfile = ...)` log keeps working).
- Every call sent to a worker is wrapped so that errors and warnings are
  written to that worker's log as `[observer] <time> ERROR: ...` lines; the
  results and the errors your code sees are unchanged.
- The monitor is a plain `Rscript` (`inst/scripts/monitor_main.R`) that only
  reads files. On Windows it draws each screen with one `cmd` call that
  prints a prepared file: R's own console output waits on the console for
  every small piece and took up to 8 s while the run kept the computer
  busy. Updates come every `refresh` seconds, counted from the start of
  the previous one.
- Where the monitor is shown, `options(parallelobserver.window = ...)`:
  `"auto"` (default) = a new tab in RStudio's Terminal pane when the run
  starts from the RStudio console (`rstudioapi::terminalExecute()`; the same
  on Windows, Mac and Linux, no PowerShell), otherwise its own window;
  `"rstudio"`, `"window"`, or `"minimized"` (own window, started
  minimized). If the Terminal pane can't be used, a window opens instead.
  The RStudio tab lives as long as RStudio: if RStudio itself closes or
  crashes, the tab goes too (the run's logs stay; `attach_monitor()` shows
  them again). In the tab the screen is redrawn in place with terminal
  codes (RStudio's terminal ignores `cls`), and at the end the tab keeps
  the last screen until you close it (it takes no input, so no "Press
  Enter"). A separate window is started on Windows through Windows'
  process service (WMI, via PowerShell), because a window started with
  `start` from R is closed when that R session ends; it survives the R
  session.
- Mac and Linux outside RStudio (`R/monitor_unix.R`, not tested yet):
  - Mac: the monitor command goes into `monitor.command` in the log folder,
    opened with `open -a Terminal` (no permission prompt). Another app:
    `options(parallelobserver.terminal = "iTerm")`.
  - Linux: the first terminal program found among `x-terminal-emulator`,
    `gnome-terminal`, `konsole`, `xfce4-terminal`, `mate-terminal`,
    `kitty`, `alacritty`, `wezterm`, `foot`, `xterm` (the `TERMINAL`
    environment variable first, if it names one of them), started with
    `setsid` so it does not depend on the R session. Another program:
    `options(parallelobserver.terminal = c("tilix", "-e"))` (the program
    and the words before the command).
  - No screen (a server over SSH, no `DISPLAY`), or no terminal program:
    the monitor runs in the background (`nohup`) and draws nothing. It
    still writes `status.txt` at every update, sends notifications, and ends
    by itself with the run. Look with `run_status(log_dir)`, or in a shell
    `watch -n 30 cat <log_dir>/status.txt`. If it fails, the reason is in
    `monitor_problem.txt`.
  - The screen is cleared with terminal codes; process checks use `ps`
    (finished "zombie" processes count as gone); `notify_popup()` shows an
    alert on Mac and a `notify-send` notification on Linux.
  - Worth checking on these machines: the window opens and survives the R
    session, the bars look right, Enter closes it, the watchdog notices a
    killed R session, and the background mode on a server.
- `monitored_run()`: while the code runs, every new worker started with
  `makeCluster()` first runs a small setup (`worker_setup.rds`, passed on
  its command line through parallel's `rscript_args` default, which is put
  back afterwards). It takes the next free number (`slots/<k>`), opens
  `worker_<k>.log` and logs errors and warnings like above
  (`R/worker_setup.R`). The monitor counts the logs, so the number of
  workers need not be known in advance.
- Readers turn a log into progress, one per engine (`R/readers.R`,
  `R/readers_stan_jags.R`). Add one with `register_reader("engine", fun)`.

## Files in a run's log folder

| file | written by | content |
|---|---|---|
| `run_info.dcf` | main session | run name, engine, process ids, settings |
| `worker_<k>.log` | worker k | everything the worker prints |
| `done` / `error` / `interrupted` | main session | end markers |
| `status.txt` | monitor | the latest screen as text, with all messages |
| `monitor.command` | main session (Mac) | the script Terminal runs |
| `monitor_problem.txt` | background monitor (Mac / Linux) | why it stopped, if it failed |
| `monitor_state.rds` | monitor | timing memory (for time left) |
| `worker_setup.rds`, `slots/` | `monitored_run()` | setup for new workers, worker numbers |

## Development

```
Rscript dev/run_unit_tests.R                 # unit tests (no nimble needed)
Rscript dev/scenarios/scenario.R normal      # tiny nimble model, 3 chains
Rscript dev/scenarios/engine_scenario.R jags_normal   # jagsUI, 3 chains on 2 cores
Rscript dev/scenarios/engine_scenario.R stan_normal   # rstan, 2 chains
Rscript dev/scenarios/engine_scenario.R r2jags_normal # R2jags, 3 chains on 2 workers
Rscript dev/test_nimble_parallel.R            # nimbleMCMC_parallel() vs nimbleMCMC() (compiles, a few min)
```

Scenarios: `normal`, `worker_error`, `kill_main`, `close_monitor`,
`foreach_error`, `stall`; for rstan / jagsUI: `jags_normal`, `jags_error`,
`jags_kill`, `stan_normal`, `stan_more` (3 chains on 2 cores),
`r2jags_normal`.
`Rscript dev/test_stop_markers.R` checks how runs
end (done / stopped early) with real worker processes;
`Rscript dev/test_code_version.R` checks the warning when an R session runs
an older version of the code than the files on disk.

After changing the code, reload it in an open R session
(`pkgload::load_all()`) before the next run. Otherwise the session keeps the
old version; `monitored_cluster()` warns about this and the monitor window
shows a note.
