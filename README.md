# parallelobserver <img src="man/figures/logo.png" align="right" height="200" alt="parallelobserver logo" />

**See how your parallel MCMC chains are doing while they run.**

When you run MCMC chains in parallel R worker processes (for example with
`parallel::makeCluster()` and `parLapply()`), the progress bars the
workers print go nowhere. You wait for hours without knowing how far the
chains are, whether one has crashed, or whether the main R session is
still alive.

`parallelobserver` fixes that with one small change to your code. It gives
every worker its own log file and shows all of them in a live **monitor**:

- a progress bar per worker, overall progress, and an estimate of the time left;
- a **watchdog** that warns when a worker stops with an error, a worker
  process disappears, the main R session is gone, or a chain makes no
  progress for too long;
- errors, warnings (and, if you want, notes) that the workers print;
- optional **notifications** (for example a pop-up) when the run fails,
  stalls or finishes.

The monitor runs in its own R process (in RStudio as a tab in the Terminal
pane, otherwise in its own window). It only reads log files, so it never
slows down or stops your run, and closing it does no harm.

Supported samplers: **nimble**, **rstan**, **rjags / jagsUI / R2jags**, and
any other sampler that prints progress, through your own small "reader"
(see use case 6).

**Status:** tested on Windows. Mac and Linux support is written but not
tested yet (see "Mac, Linux and servers" below).

> The package is at a very early stage of development. Suggestions for
> improvement and contributions of code are very welcome.

---

## Contents

1. [Install and load](#install-and-load)
2. [Use cases with examples](#use-cases-with-examples)
3. [What the monitor shows](#what-the-monitor-shows)
4. [All settings](#all-settings)
5. [Mac, Linux and servers](#mac-linux-and-servers)
6. [How it works](#how-it-works)
7. [Where to find what in this folder](#where-to-find-what-in-this-folder)
8. [For developers: tests](#for-developers-tests)

---

## Install and load

The package is not on CRAN. Install it from GitHub, or use it from a copy
of its folder:

```r
# Option A: install it from GitHub (needs the remotes package)
remotes::install_github("lbi92/parallelobserver")
library(parallelobserver)

# Option B: install it from a copy of the folder
install.packages("path/to/parallelobserver", repos = NULL, type = "source")
library(parallelobserver)

# Option C: load it straight from the folder, without installing
# (needs the pkgload package; handy while changing the code)
pkgload::load_all("path/to/parallelobserver")
```

Once loaded, `?parallelobserver` opens the package's overview page, and
every function has its own help page, e.g. `?monitored_cluster` or
`?nimbleMCMC_parallel`.

### Requirements

Installing the package also installs the one extra package it always
needs: `rstudioapi` (it opens the monitor in RStudio's Terminal pane). The
rest comes with R (4.0 or newer).

The samplers are **not** installed with it, because each user needs only
the one they use. Install the one for your use case yourself:

| you use | R packages to install | other software (install separately) |
|---|---|---|
| nimble (`nimbleMCMC_parallel()`, or your own nimble code) | `install.packages("nimble")` (and `coda` for `samplesAsCodaMCMC = TRUE`) | a C++ compiler (see below) |
| rstan | `install.packages("rstan")` | a C++ compiler (see below) |
| jagsUI | `install.packages(c("rjags", "jagsUI"))` | the JAGS program, version 4: <https://mcmc-jags.sourceforge.io> |
| R2jags | `install.packages(c("rjags", "R2jags"))` | the JAGS program, version 4 |
| rjags in your own cluster code | `install.packages("rjags")` | the JAGS program, version 4 |
| another sampler (your own reader) | that sampler's packages | - |

C++ compiler (nimble and Stan compile every model): on Windows
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) (the version that
matches your R), on a Mac the Xcode command line tools
(`xcode-select --install` in the Terminal), on Linux the build tools (e.g.
`sudo apt install build-essential`).

If the sampler's R package (nimble, rstan or rjags) is missing,
`nimbleMCMC_parallel()` and `monitored_run()` stop before anything starts
and say how to install it. JAGS itself and the C++ compiler are not
checked in advance. Nothing is installed automatically.

If you change the package code while an R session has it loaded, load it
again (`pkgload::load_all()`) before the next run. Otherwise the session
keeps running the old version; `monitored_cluster()` warns about this and
the monitor shows a note.

---

## Use cases with examples

Pick the one that matches how you run your chains today.

| You use ... | Use this | Change to your code |
|---|---|---|
| `makeCluster()` + `parLapply()` / `clusterApply()` / `foreach` | `monitored_cluster()` | replace `makeCluster()` |
| `nimble::nimbleMCMC()` | `nimbleMCMC_parallel()` | rename the function |
| `rstan::sampling(cores = ...)`, `jagsUI::jags(parallel = TRUE)`, `R2jags::jags.parallel()` | `monitored_run()` | wrap the call |
| another sampler | `register_reader()` + one of the above | write a short reader |

### 1. Your own parallel code (`makeCluster()` → `monitored_cluster()`)

The only change is the line that makes the cluster:

```r
library(parallel)
library(parallelobserver)

run_chain <- function(chain) {
  library(nimble)
  # ... build, compile and run your model for this chain ...
}

cl <- monitored_cluster(3, run_name = "set1")   # instead of makeCluster(3); opens the monitor
res <- parLapply(cl, 1:3, run_chain)            # your code, unchanged
stopCluster(cl)                                 # the monitor shows "done"
```

`foreach` with `doParallel` works the same way
(`doParallel::registerDoParallel(cl)` after `monitored_cluster()`).

To make sure the monitor also learns about an error that ends your code,
and that the cluster is always stopped at the end, wrap your code in
`run_with_monitor()`:

```r
cl  <- monitored_cluster(3, run_name = "set1")
res <- run_with_monitor(cl, parLapply(cl, 1:3, run_chain))   # stops the cluster at the end
```

If each chain runs in several pieces (e.g. `mcmc$run()` called 3 times),
tell the monitor, so it can compute overall progress and time left:
`monitored_cluster(3, bars_per_worker = 3)`. If chains are not spread
evenly (e.g. 6 chains on 3 workers), give the total instead:
`bars_total = 6`.

For rjags or rstan inside your own cluster code, name the sampler:
`monitored_cluster(3, engine = "jags")` or `engine = "stan"`.

### 2. nimble in one call (`nimbleMCMC()` → `nimbleMCMC_parallel()`)

`nimbleMCMC_parallel()` takes the same arguments as `nimble::nimbleMCMC()`
and returns the same result, but runs the chains in parallel worker
processes with the monitor:

```r
library(nimble)
library(parallelobserver)

samples <- nimbleMCMC_parallel(
  code = code, constants = constants, data = data, inits = inits,
  monitors = c("mu", "sigma"), niter = 10000, nburnin = 2000, nchains = 4,
  setSeed = 1:4, samplesAsCodaMCMC = TRUE,
  run_name = "model1")                       # optional: the name in the monitor
```

What it does for you:

- It runs nimble's own steps (`nimbleModel()`, `configureMCMC()`,
  `buildMCMC()`, `compileNimble()`, `runMCMC()`) in each worker for its
  share of the chains. Each worker compiles once.
- **Same chains as `nimbleMCMC()`**: with `setSeed` and initial values for
  all stochastic nodes (or an `inits` function), every chain is identical.
- It sends your own things to the workers automatically: your own
  nimbleFunctions used in the model or in `configure` (distributions,
  functions, samplers), switches used in `if()` in the model code, objects
  used by an `inits` function, and attached packages whose functions the
  model uses.
- `ncores`: number of worker processes (default: one per chain, at most the
  number of cores minus one). More chains than workers are dealt out in
  turn.
- `summary = TRUE` and `WAIC = TRUE` use all chains together. WAIC is
  computed after sampling from the saved samples (nimble's
  `calculateWAIC()`), so `monitors` must include the stochastic nodes the
  data depend on; this is checked before sampling starts. (`nimbleMCMC()`
  computes WAIC while sampling, so with `thin > 1` the values can differ
  slightly.)
- Esc / the Stop button also stops the worker processes. An error in one
  chain shows up in the monitor at once, but reaches your R session only
  when the other workers have finished their chains (parallel waits for
  all of them); press Esc / Stop if you do not want to wait.

Your own MCMC configuration (samplers etc.):

```r
samples <- nimbleMCMC_parallel(
  code = code, constants = constants, data = data, inits = inits,
  nchains = 4, niter = 10000,
  configure = function(conf) {             # runs in every worker, between
    conf$removeSamplers("mu")              # configureMCMC() and buildMCMC()
    conf$addSampler("mu", type = "slice")
  },
  monitors2 = "z", thin2 = 10)             # configureMCMC() arguments can be given directly
```

`configure` may also take the model as a second argument:
`configure = function(conf, model) { ... }`.

If something your model needs is not found in the workers:

```r
nimbleMCMC_parallel(..., export = c("my_object"))                 # send these objects
nimbleMCMC_parallel(..., worker_setup = function() {              # run this first in each worker
  source("R/my_functions.R")   # e.g. distributions registered with registerDistributions()
})
```

Not supported: a compiled `model` object instead of `code` (it cannot be
moved to another process).

### 3. rstan, jagsUI and R2jags (they start their own workers)

These packages make their own cluster, so there is no `makeCluster()` to
replace. Wrap the call in `monitored_run()`; the call itself stays as it
is:

```r
# rstan: one bar per chain
fit <- monitored_run(
  sampling(model, data = d, chains = 4, cores = 4),
  engine = "stan", run_name = "model1",
  bars_total = 4)                          # optional: number of chains

# jagsUI: per chain one bar for burn-in and one for sampling
out <- monitored_run(
  jags(data, inits, params, "model.txt", n.chains = 3, n.burnin = 1000,
       n.iter = 5000, parallel = TRUE),
  engine = "jags", run_name = "model2",
  bars_total = 6)                          # optional: chains x 2

# R2jags: always runs a burn-in, so also chains x 2
out <- monitored_run(
  jags.parallel(data, inits, params, "model.txt", n.chains = 3,
                n.iter = 5000, n.burnin = 1000),
  engine = "jags", run_name = "model3", bars_total = 6)
```

Without `bars_total` the monitor shows each worker's current bar; with it,
also overall progress and time left, even when there are more chains than
cores.

Good to know:

- rstan: keep rstan's `refresh` above 0 (its default prints every 10%).
- JAGS normally draws no progress bar in parallel chains. In the monitored
  workers (only there) it is switched on. Adaptation is shown as
  "adapting 40%" but not counted as a bar, because whether JAGS adapts
  depends on the model.
- R2jags evaluates `n.iter`, `n.burnin` etc. inside the workers: pass
  plain numbers, or list the objects in `export_obj_names`.
- Only workers started while the code runs are monitored. Chains run in
  the main session (`cores = 1`, `parallel = FALSE`) are not.
- Not covered: cmdstanr (it runs CmdStan programs, not R workers).

### 4. Looking at a run later, or from another R session

```r
run_status("monitor_logs/set1")          # prints the same screen as the monitor
s <- run_status("monitor_logs/set1")
s$state                                  # "running", "done", "error", "interrupted", "stopped"
s$workers                                # one row per worker: progress, time left, ...
run_status("monitor_logs/set1", show_notes = TRUE, max_messages = Inf)   # with all messages

attach_monitor("monitor_logs/set1")      # reopen a monitor you closed
```

This works from any R session, also on a server without a screen.
`monitored_cluster(..., open_window = FALSE)` starts no monitor at all; you
can then look with `run_status()` whenever you like.

### 5. Notifications

Off by default. A pop-up when the run fails, stops, stalls or finishes:

```r
cl <- monitored_cluster(3, notify = notify_popup())
```

Choose which events: `notify_on = c("error", "stopped", "stalled", "done")`.
Any function can be used; it gets one `event` (a list with `type`,
`message`, `run_name`, `time` and `log_dir`) and runs in the monitor's own
R process, so it must not use objects from your session:

```r
to_file <- function(event) {
  cat(format(event$time), event$type, event$message, "\n",
      file = file.path(event$log_dir, "notifications.txt"), append = TRUE)
}
cl <- monitored_cluster(3, notify = to_file)
```

### 6. Another sampler: your own reader

A reader turns the text of one worker log into progress. For a sampler
that prints lines like `iteration 120 of 1000`:

```r
read_mine <- function(text) {
  m <- regmatches(text, gregexpr("iteration [0-9]+ of [0-9]+", text))[[1]]
  if (!length(m)) {
    return(list(phase = "preparing",
                bars = data.frame(label = character(0), marks = integer(0),
                                  total = integer(0), done = logical(0))))
  }
  n <- as.integer(strsplit(sub("iteration ", "", m[length(m)]), " of ")[[1]])
  list(phase = if (n[1] < n[2]) "sampling" else "between",
       bars = data.frame(label = "", marks = n[1], total = n[2], done = n[1] >= n[2]))
}
register_reader("mine", read_mine)
cl <- monitored_cluster(3, engine = "mine")
```

`phase` is one of `"starting"`, `"preparing"`, `"sampling"`, `"between"`;
`bars` has one row per progress bar seen so far. The built-in readers
`read_nimble()`, `read_stan()` and `read_jags()` are examples.

### Writing your own nimble worker code: two things to send along

`nimbleMCMC_parallel()` does this for you. If you write the worker code
yourself (use case 1), remember that workers start as empty R sessions:

- **Your own nimbleFunctions** (e.g. a custom distribution): `source()`
  their file inside the worker function, before the model is built.
- **Switches used in `if()` in the model code**: nimble looks a name up in
  `constants` first and then in the global environment. A switch that is
  only in your global environment gives in a worker "Cannot evaluate
  condition of 'if' statement". Put it into `constants`, or put it into
  the worker's global environment (e.g.
  `list2env(switches, envir = globalenv())` inside the worker function).

---

## What the monitor shows

A run with 3 workers and 2 bars per worker (`bars_per_worker = 2`), in
which worker 3 stopped with an error:

```
run: set1   engine: nimble   started 07 Dec 11:41
----------------------------------------------------------------
worker 1    [###############---------]  65%  bar 2/2   sampling
worker 2    [################--------]  66%  bar 2/2   sampling
worker 3    [------------------------]   0%  bar 1/2   ERROR (see below)
----------------------------------------------------------------
overall 44%   elapsed 4 min   left estimating...   last log change 0 s ago
STATUS: running

! 1 error(s) in worker logs (see below).

Messages from workers:
  worker 3      11:42:07  ERROR   object 'N' not found
  workers 1, 2  11:41:02  WARNING package 'nimble' was built under R version 4.5.3
```

In consoles that can show them (RStudio's Terminal pane, Windows
Terminal, most Mac and Linux terminals) the bars and lines are drawn with
solid block characters instead of `#` and `-`. The time left says
"estimating..." until every unfinished worker has shown enough progress;
here worker 3 never will, because it stopped.

- **Updates** every `refresh` seconds (default 30). Time left is an
  estimate; early on it is marked as rough.
- **Chain numbers**: with `nimbleMCMC_parallel()` each worker shows the
  run's own chain numbers (e.g. "chain 3").
- **Watchdog**: the status line and warnings say when the main R session
  is gone ("STOPPED - main R session is gone (at 29%)"), a worker process is gone, a worker had an
  error, there was no progress for `stall_minutes`, or the run was stopped
  with Esc / the Stop button ("STOPPED BEFORE THE CHAINS FINISHED"; also
  when `stopCluster()` is called while a chain is still running). At the
  end it shows "done" with the total time. The monitor stays open until
  you close it.
- **Messages**: each text is shown once, with the workers that printed it.
  Errors and warnings are always shown (also nimble's own `[Warning]`
  lines). nimble's `[Note]` lines only with `show_notes = TRUE`. At most
  `max_messages` lines (default 30): errors first, then the newest
  warnings, then the newest notes. `status.txt` in the log folder always
  has all of them.
- **Short runs**: nimble prints no progress bar for fewer than 55
  iterations. A worker then shows "chain k - sampling (no progress bar)",
  and 100% once the run is done.

---

## All settings

`monitored_cluster()`, `monitored_run()` and `nimbleMCMC_parallel()` share
these settings (all optional):

| setting | default | meaning |
|---|---|---|
| `run_name` | date and time (e.g. `20261207_114100`) | name shown in the monitor; each run needs its own (see below) |
| `log_dir` | `monitor_logs/<run_name>` | folder for the logs (in the working directory) |
| `refresh` | `30` | seconds between monitor updates |
| `stall_minutes` | `60` | warn when no progress for this long |
| `bars_per_worker` | unknown | progress bars each worker will show (not in `nimbleMCMC_parallel()`) |
| `bars_total` | unknown | progress bars of the whole run (instead of `bars_per_worker`; not in `nimbleMCMC_parallel()`) |
| `notify` | none | function called on events, e.g. `notify_popup()` |
| `notify_on` | all four | events for `notify`: `"error"`, `"stopped"`, `"stalled"`, `"done"` |
| `show_notes` | `FALSE` | also show the sampler's notes |
| `max_messages` | `30` | message lines on screen (`Inf`: all) |
| `open_window` | `TRUE` | `FALSE`: start no monitor |

Each run needs its own log folder: a folder that already holds the files
of an earlier run is refused ("The log folder already contains files from
another run"). Leave `run_name` empty (a new date and time each time),
change it per run, or delete the old folder first.

`monitored_cluster()` also has `engine` (`"nimble"`, `"stan"`, `"jags"` or
your own) and passes everything else (e.g. `outfile`) on to
`parallel::makeCluster()`. `monitored_run()` needs `engine`.
`nimbleMCMC_parallel()` works out the number of bars itself.

Where the monitor opens, for the whole R session:

```r
options(parallelobserver.window = "auto")       # default: RStudio Terminal tab, else own window
options(parallelobserver.window = "window")     # always its own window
options(parallelobserver.window = "minimized")  # own window, started minimized
options(parallelobserver.window = "rstudio")    # RStudio Terminal tab
```

The RStudio tab lives as long as RStudio does; if RStudio closes, the tab
goes too (the logs stay; `attach_monitor()` shows them again). A separate
window survives the R session. On Windows, if a path (log folder, R or
the package) has a space, a non-English letter or a character such as
`&` and no short name without it, the monitor opens in its own window
instead of the RStudio tab.

---

## Mac, Linux and servers

Written, but **not tested yet** on these systems.

- **Mac**: the monitor opens in the Terminal app. Another app:
  `options(parallelobserver.terminal = "iTerm")`.
- **Linux desktop**: the first terminal program found
  (`x-terminal-emulator`, `gnome-terminal`, `konsole`, `xfce4-terminal`,
  `mate-terminal`, `kitty`, `alacritty`, `wezterm`, `foot`, `xterm`; the
  `TERMINAL` environment variable first). Another one:
  `options(parallelobserver.terminal = c("tilix", "-e"))`.
- **No screen** (a server over SSH), or no terminal program: the monitor
  runs in the background and draws nothing. It still writes `status.txt`
  at every update, sends notifications, and ends with the run. Look with
  `run_status(log_dir)`, or in a shell with
  `watch -n 30 cat <log_dir>/status.txt`. If it fails, the reason is in
  `monitor_problem.txt`.
- **RStudio (also RStudio Server)**: the monitor opens in the Terminal
  pane, the same as on Windows.

Worth checking on these machines: the window opens and survives the R
session, the bars look right, Enter closes it, the watchdog notices a
killed R session, and the background mode on a server.

---

## How it works

1. **Logs.** Each worker sends everything it prints to its own file
   `worker_<k>.log` in the log folder. Printed output also still goes to
   a `makeCluster(outfile = ...)` file of your own (`sink(split = TRUE)`);
   messages and warnings go only to the worker log, because R cannot
   split them.
2. **Errors.** Every call sent to a worker is wrapped so that its errors
   and warnings are also written to the log, as lines starting with
   `[observer]`. Your results, and the errors your code sees, are
   unchanged.
3. **Monitor.** A separate `Rscript` (`inst/scripts/monitor_main.R`) reads
   the logs every `refresh` seconds, turns them into progress with a
   reader per sampler, checks whether the R processes are still alive, and
   draws the screen. It remembers when it saw each progress mark, which
   gives the time left.
4. **Samplers with their own workers** (`monitored_run()`): while the call
   runs, every new worker first runs a small setup (passed on its command
   line through parallel's `rscript_args` default, which is put back
   afterwards). The setup takes the next free worker number, opens its log
   and logs errors like above. The monitor counts the logs, so the number
   of workers need not be known in advance.
5. **Windows details.** The screen is drawn with one `cmd` call per update
   (R's own console output was very slow while the run kept the computer
   busy). A separate window is started through Windows' process service
   (WMI, via PowerShell), so that it survives the R session; in RStudio
   the Terminal tab is used instead and no PowerShell is involved.

### Files in a run's log folder

| file | written by | content |
|---|---|---|
| `run_info.dcf` | main session | run name, sampler, process ids, settings |
| `worker_<k>.log` | worker k | everything the worker prints |
| `done` / `error` / `interrupted` | main session | end markers (time and reason) |
| `status.txt` | monitor | the latest screen as text, with all messages |
| `monitor_state.rds` | monitor | its memory (for the time left) |
| `notify.rds` | main session | the notification function, if any |
| `slots/` | `monitored_run()` | the worker numbers new workers have taken |
| `monitor.command` | main session (Mac) | the script the Terminal app runs |
| `monitor_problem.txt` | background monitor | why it stopped, if it failed |
| `monitor_timing.log` | monitor (only with `options(parallelobserver.debug = TRUE)`) | how long each update took |

All of them are plain text except the `.rds` files, so you can open the
logs with any editor.

Keep the log folder in a place only you can write to (the default,
`monitor_logs/` in your working directory, usually is). The monitor runs
the notification function saved in `notify.rds`, and `run_info.dcf` says
which package code it uses, so someone who could change these files could
make the monitor run their code. For the same reason, only use
`attach_monitor()` and `run_status()` on log folders you trust.

---

## Where to find what in this folder

```
parallelobserver/
|-- README.md        this file
|-- DESCRIPTION      package name, version, dependencies
|-- NAMESPACE        which functions the package makes available (made by roxygen2)
|-- LICENSE          MIT license, in the short form R packages use
|-- LICENSE.md       the full MIT license text (shown on GitHub)
|-- R/               the package code (one topic per file; see R/README.md)
|-- man/             the help pages (made by roxygen2 from the #' lines in R/)
|                    and figures/logo.png, the logo
|-- inst/scripts/    monitor_main.R: the program the monitor runs
|-- tests/           automatic tests and the sample logs they use
`-- dev/             scripts for developers: run the tests, test runs with
                     real samplers, manual checks (not part of the package)
```

Each of `R/`, `man/`, `inst/`, `tests/` and `dev/` has its own README with more
detail. Every R file starts with a short header (date, author, what is
inside), and every function has a comment above it that explains what it
does, its arguments and what it returns. The exported functions also have
roxygen documentation (`#'` lines) with examples; these become the help
pages in `man/`.

Where to start reading:

- How to use a function: its help page (e.g. `?monitored_cluster`), or the
  same text as `#'` lines above the function, in
  `R/monitored_cluster.R` (`monitored_cluster()`, `run_with_monitor()`),
  `R/monitored_run.R`, `R/nimble_parallel.R`, `R/status.R`
  (`run_status()`), `R/monitor.R` (`attach_monitor()`, `notify_popup()`)
  and `R/readers.R` (`register_reader()`).
- How the monitor decides what to show: `R/status.R` and `R/format.R`.
- How the logs are written: `R/worker_logging.R` and `R/worker_setup.R`.

Test runs write their logs to `monitor_logs/` and `dev/scenarios/out/`;
both are ignored by git.

---

## For developers: tests

Run from the package folder:

```
Rscript dev/run_unit_tests.R                          # unit tests (no sampler needed, a few seconds)
Rscript dev/test_stop_markers.R                       # how runs end, with real worker processes
Rscript dev/test_code_version.R                       # the "old code version" warning
Rscript dev/test_nimble_parallel.R                    # nimbleMCMC_parallel() vs nimbleMCMC() (compiles, a few min)
Rscript dev/scenarios/scenario.R normal               # tiny nimble run with the monitor window
Rscript dev/scenarios/engine_scenario.R jags_normal   # jagsUI, 3 chains on 2 cores
```

`dev/README.md` lists all scripts and test runs (scenarios).

### Help pages and NAMESPACE

`man/` and `NAMESPACE` are made by roxygen2 from the `#'` lines in `R/`;
don't edit them by hand. After changing `#'` lines (or adding, renaming or
exporting a function), run from the package folder:

```r
roxygen2::roxygenise()
```

and commit the changed files in `man/` and `NAMESPACE` too: installing from
GitHub uses them as they are in the repository.

### Building and checking the package

```
R CMD build .                                  # makes parallelobserver_<version>.tar.gz
R CMD check --no-manual parallelobserver_*.tar.gz
```

`.Rbuildignore` keeps `dev/`, `tests/`, the folder READMEs and test logs
out of the built package. So `R CMD check` does not run the unit tests;
run them with `Rscript dev/run_unit_tests.R` (see `tests/README.md`).
