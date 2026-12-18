# parallelobserver <img src="man/figures/logo.png" align="right" height="200" alt="parallelobserver logo" />

**See how your parallel MCMC chains are doing while they run.**

When you run MCMC chains in parallel R worker processes, the progress bars
the workers print go nowhere. You wait for hours without knowing how far
the chains are, whether one has crashed, or whether R is still alive.

`parallelobserver` fixes that with one small change to your code. Every
worker gets its own log file, and a live **monitor** shows:

- a progress bar per worker, overall progress and the **time left**;
- a **watchdog**: it warns when a worker stops with an error, a worker
  process disappears, your R session is gone, or a chain makes no progress
  for too long;
- the **errors and warnings** the workers print;
- optional **notifications** (e.g. a pop-up) when the run fails, stalls or
  finishes.

The monitor runs in its own R process: in RStudio as a tab in the Terminal
pane, otherwise in its own window. It only reads log files, so it never
slows down or stops your run, and closing it does no harm.

Works with **nimble**, **rstan**, **rjags / jagsUI / R2jags**, and any other
sampler that prints its progress (through a small "reader" you write).

> **Early stage.** Tested on Windows; Mac and Linux support is written but
> not tested yet. Suggestions for improvement and contributions of code are
> very welcome.

---

## Contents

1. [Quick start](#quick-start)
2. [Install](#install)
3. [Choose your setup](#choose-your-setup)
4. [What the monitor shows](#what-the-monitor-shows)
5. [Looking at a run later](#looking-at-a-run-later)
6. [Notifications](#notifications)
7. [Settings](#settings)
8. [Troubleshooting and FAQ](#troubleshooting-and-faq)
9. [Mac, Linux and servers](#mac-linux-and-servers)
10. [Another sampler: your own reader](#another-sampler-your-own-reader)
11. [How it works](#how-it-works)
12. [For developers](#for-developers)
13. [License and contributing](#license-and-contributing)

## Quick start

A complete example you can copy and run (it needs nimble and a C++
compiler, see [Install](#install)). Three chains of a small model run in
three worker processes, and the monitor opens on its own:

```r
library(nimble)
library(parallelobserver)

code <- nimbleCode({
  mu ~ dnorm(0, sd = 10)
  sigma ~ dunif(0, 10)
  for (i in 1:N) y[i] ~ dnorm(mu, sd = sigma)
})
inits <- function() list(mu = rnorm(1), sigma = runif(1, 0.5, 2))

samples <- nimbleMCMC_parallel(code, constants = list(N = 50),
                               data = list(y = rnorm(50, 2)), inits = inits,
                               niter = 20000, nburnin = 5000, nchains = 3,
                               setSeed = TRUE, samplesAsCodaMCMC = TRUE)
```

Your R console waits until the chains are done, as with `nimbleMCMC()`,
and the monitor shows how they are doing. `nimbleMCMC_parallel()` takes
the same arguments as nimble's `nimbleMCMC()` and returns the same result.
When the run starts, R prints where the logs are: a folder like
`monitor_logs/20261207_114100` in your working directory. If you do not use
`nimbleMCMC()`, see [Choose your setup](#choose-your-setup).

## Install

The package is not on CRAN. Install it from GitHub, or from a copy of its
folder:

```r
# from GitHub (needs the remotes package)
remotes::install_github("lbi92/parallelobserver")

# or from a copy of the folder
install.packages("path/to/parallelobserver", repos = NULL, type = "source")

library(parallelobserver)
```

`?parallelobserver` opens the package's overview page, and every function
has its own help page, e.g. `?monitored_cluster`.

### Requirements

Installing the package also installs `rstudioapi` (to open the monitor in
RStudio's Terminal pane); the rest comes with R (4.0 or newer).

The samplers are **not** installed with it, because each user needs only
their own. Install the one you use:

| you use | R packages | other software (install separately) |
|---|---|---|
| nimble | `install.packages("nimble")` | a C++ compiler |
| rstan | `install.packages("rstan")` | a C++ compiler |
| jagsUI | `install.packages(c("rjags", "jagsUI"))` | [JAGS](https://mcmc-jags.sourceforge.io) version 4 |
| R2jags | `install.packages(c("rjags", "R2jags"))` | JAGS version 4 |
| rjags in your own cluster code | `install.packages("rjags")` | JAGS version 4 |
| another sampler | that sampler's packages | - |

**C++ compiler** (nimble and Stan compile every model): on Windows
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) (the version that
matches your R); on a Mac the Xcode command line tools
(`xcode-select --install`); on Linux the build tools (e.g.
`sudo apt install build-essential`).

If the sampler's R package (nimble, rstan or rjags) is missing,
`nimbleMCMC_parallel()` and `monitored_run()` stop before anything starts
and say how to install it. JAGS itself and the C++ compiler are not checked
in advance. Nothing is installed automatically.

## Choose your setup

Pick the row that matches how you run your chains today:

| you use ... | use this | change to your code |
|---|---|---|
| `nimble::nimbleMCMC()` | [`nimbleMCMC_parallel()`](#a-nimble-in-one-call-nimblemcmc_parallel) | rename the function |
| `makeCluster()` + `parLapply()` / `clusterApply()` / `foreach` | [`monitored_cluster()`](#b-your-own-parallel-code-monitored_cluster) | replace `makeCluster()` |
| `rstan::sampling(cores = ...)`, `jagsUI::jags(parallel = TRUE)`, `R2jags::jags.parallel()` | [`monitored_run()`](#c-rstan-jagsui-and-r2jags-monitored_run) | wrap the call |
| another sampler | [`register_reader()`](#another-sampler-your-own-reader) + one of the above | write a short reader |

### A. nimble in one call: `nimbleMCMC_parallel()`

Use it like `nimbleMCMC()` (see the [Quick start](#quick-start)). It has
nimble's arguments plus the monitor's [settings](#settings) and `ncores`,
the number of worker processes. By default there is one worker per chain,
but at most one fewer than your computer's cores.

**More chains than workers** (e.g. 8 chains, `ncores = 4`): the chains are
handed out one at a time. A worker that has finished a chain takes the
next one that has not started yet, so no worker sits idle while chains are
still waiting, even when some chains sample much faster than others.

What it does for you:

- **Runs nimble's own steps** (`nimbleModel()`, `configureMCMC()`,
  `buildMCMC()`, `compileNimble()`, `runMCMC()`) in each worker. Each
  worker compiles once, on its first chain.
- **Same chains as `nimbleMCMC()`**: with `setSeed` and initial values for
  all stochastic nodes (or an `inits` function), every chain is identical.
- **Sends your own things to the workers**: your nimbleFunctions used in
  the model or in `configure` (distributions, functions, samplers),
  switches used in `if()` in the model code, objects used by an `inits`
  function, and attached packages whose functions the model uses.
- **`summary = TRUE` and `WAIC = TRUE`** use all chains together. WAIC is
  computed after sampling from the saved samples (nimble's
  `calculateWAIC()`), so `monitors` must include the stochastic nodes the
  data depend on; this is checked before sampling starts. (`nimbleMCMC()`
  computes WAIC while sampling, so with `thin > 1` the values can differ
  slightly.)

Your own MCMC configuration (samplers etc.):

```r
samples <- nimbleMCMC_parallel(
  code, constants = constants, data = data, inits = inits,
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
nimbleMCMC_parallel(..., export = c("my_object"))      # send these objects too
nimbleMCMC_parallel(..., worker_setup = function() {   # run this first in each worker
  source("R/my_functions.R")   # e.g. distributions registered with registerDistributions()
})
```

Not supported: a compiled `model` object instead of `code` (it cannot be
moved to another process).

### B. Your own parallel code: `monitored_cluster()`

The only change is the line that makes the cluster:

```r
library(parallel)
library(parallelobserver)

run_chain <- function(chain) {
  library(nimble)
  # ... build, compile and run your model for this chain ...
}

cl  <- monitored_cluster(3)                  # instead of makeCluster(3); opens the monitor
res <- parLapply(cl, 1:3, run_chain)         # your code, unchanged
stopCluster(cl)                              # the monitor shows "done"
```

`foreach` works the same way: call `doParallel::registerDoParallel(cl)`
after `monitored_cluster()`.

**Recommended:** wrap your code in `run_with_monitor()`. Then the monitor
also learns about an error that ends your code, and the cluster is always
stopped at the end:

```r
cl  <- monitored_cluster(3)
res <- run_with_monitor(cl, parLapply(cl, 1:3, run_chain))
```

**More chains than workers:** use `parLapplyLB(cl, 1:6, run_chain,
chunk.size = 1)` instead of `parLapply()`. It gives each free worker the
next chain, so no worker sits idle while chains are still waiting
(`parLapply()` splits the chains up in advance). The monitor works the
same with both.

**Overall progress and time left** need the number of progress bars. If
each chain runs in several pieces (e.g. `mcmc$run()` called 3 times), say
`monitored_cluster(3, bars_per_worker = 3)`. If chains are not spread
evenly (e.g. 6 chains on 3 workers), give the total instead:
`bars_total = 6`.

**Other samplers** in your own cluster code: name them, e.g.
`monitored_cluster(3, engine = "jags")` for rjags or `engine = "stan"`.

**Two things to send along with your own nimble code.** Workers start as
empty R sessions (`nimbleMCMC_parallel()` handles both for you):

- *Your own nimbleFunctions* (e.g. a custom distribution): `source()` their
  file inside the worker function, before the model is built.
- *Switches used in `if()` in the model code*: nimble looks them up in
  `constants`, then in the global environment. A switch that is only in
  your own session gives "Cannot evaluate condition of 'if' statement" in
  a worker. Put it into `constants`, or into the worker's global
  environment (e.g. `list2env(switches, envir = globalenv())` inside the
  worker function).

### C. rstan, jagsUI and R2jags: `monitored_run()`

These packages start their own workers, so there is no `makeCluster()` to
replace. Wrap the call in `monitored_run()` and name the sampler; the call
itself stays as it is:

```r
# rstan: one bar per chain
fit <- monitored_run(
  sampling(model, data = d, chains = 4, cores = 4),
  engine = "stan", bars_total = 4)

# jagsUI: per chain one bar for burn-in and one for sampling
out <- monitored_run(
  jags(data, inits, params, "model.txt", n.chains = 3, n.burnin = 1000,
       n.iter = 5000, parallel = TRUE),
  engine = "jags", bars_total = 6)

# R2jags: always runs a burn-in, so also chains x 2
out <- monitored_run(
  jags.parallel(data, inits, params, "model.txt", n.chains = 3,
                n.iter = 5000, n.burnin = 1000),
  engine = "jags", bars_total = 6)
```

`bars_total` is optional. Without it the monitor shows each worker's
current bar; with it, also overall progress and time left, even when there
are more chains than cores.

Good to know:

- rstan: keep rstan's `refresh` above 0 (its default prints every 10%).
- JAGS normally draws no progress bar in parallel chains; in the monitored
  workers it is switched on. Adaptation is shown as "adapting 40%" but not
  counted as a bar, because whether JAGS adapts depends on the model.
- R2jags evaluates `n.iter`, `n.burnin` etc. inside the workers: pass plain
  numbers, or list the objects in `export_obj_names`.
- Only workers started while the call runs are monitored. Chains run in
  your own session (`cores = 1`, `parallel = FALSE`) are not.
- Not covered: cmdstanr (it runs CmdStan programs, not R workers).

## What the monitor shows

A run with 3 workers and 2 bars per worker, in which worker 3 stopped with
an error:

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

In RStudio's Terminal pane, Windows Terminal and most Mac and Linux
terminals the bars are drawn with solid blocks instead of `#` and `-`. The
screen updates every `refresh` seconds (default 30).

**Words used on the screen:**

| word | meaning |
|---|---|
| worker | one background R process; it can run one or more chains |
| chain | one MCMC chain (`nimbleMCMC_parallel()` shows the run's own chain numbers, e.g. "chain 3") |
| bar | one progress bar the sampler prints: one `mcmc$run()` in nimble, one chain in Stan, burn-in or sampling in JAGS |
| engine | which sampler's output is read: `"nimble"`, `"stan"`, `"jags"` or your own |
| % | the worker's progress over all its bars when `bars_per_worker` is known (above: 2 bars), otherwise of its current bar |

**The end of each worker line** says what the worker is doing:
`preparing (e.g. compiling)` (nimble and Stan compile the model first,
which can take minutes), `sampling`, `bar finished`, `finished`, or a
problem: `ERROR (see below)`, `PROCESS GONE`, `... - no progress 61 min`.

**Time left** says "estimating..." until every unfinished worker has shown
enough progress (worker 3 above never will, because it stopped), and is
marked as rough early on.

**The status line** tells how the run is going or how it ended:

| status line | what happened |
|---|---|
| `STATUS: running` | the run is going on |
| `STATUS: all chains finished, waiting for the main R session` | the workers are done; your R session is still putting the results together |
| `STATUS: DONE (total time ...)` | all chains finished |
| `STATUS: DONE - with errors in worker logs (total time ...)` | finished, but a worker printed an error on the way (see the messages) |
| `STATUS: ENDED WITH AN ERROR` | your code stopped with an error |
| `STATUS: STOPPED BEFORE THE CHAINS FINISHED (at 40%)` | Esc / the Stop button, or `stopCluster()` while a chain was still running |
| `STATUS: STOPPED - main R session is gone (at 40%)` | your R session closed or crashed |

An error or Esc in your own code is recorded by `nimbleMCMC_parallel()`,
`monitored_run()` and `run_with_monitor()`. With plain
`monitored_cluster()` code, only `stopCluster()` ends the run on the
screen.

Warnings below the status line also say when a worker process is gone, a worker had an
error, or there was no progress for `stall_minutes`. The monitor stays open
after the end until you close it.

**Messages:** each text is shown once, with the workers that printed it.
Errors and warnings are always shown (also nimble's own `[Warning]` lines);
nimble's `[Note]` lines only with `show_notes = TRUE`. At most
`max_messages` lines (default 30): errors first, then the newest warnings,
then the newest notes. `status.txt` in the log folder always has all of
them.

**Short runs:** nimble prints no progress bar for fewer than 55 iterations.
A worker then shows "chain k - sampling (no progress bar)", and 100% once
it is done.

## Looking at a run later

From any R session, also on a server without a screen. Use your run's log
folder (R prints it when the run starts); here it is `monitor_logs/set1`,
a run started with `run_name = "set1"`:

```r
run_status("monitor_logs/set1")          # prints the same screen as the monitor
s <- run_status("monitor_logs/set1")
s$state                                  # "running", "done", "error", "interrupted", "stopped"
s$workers                                # one row per worker: progress, time left, ...
run_status("monitor_logs/set1", show_notes = TRUE, max_messages = Inf)   # all messages

attach_monitor("monitor_logs/set1")                       # reopen a monitor you closed
attach_monitor("monitor_logs/set1", new_window = FALSE)   # run it in this R session (e.g. over SSH)
```

With `open_window = FALSE` no monitor is started at all (so no
notifications are sent until you start one with `attach_monitor()`); you
can still look with `run_status()` whenever you like.

## Notifications

Off by default. A pop-up when the run fails, stops, stalls or finishes:

```r
cl <- monitored_cluster(3, notify = notify_popup())
```

**Push messages to your phone**, e.g. for runs on a server or while you
are away: install the [ntfy](https://ntfy.sh) app, subscribe to a topic
name of your choice, and pass the same name:

```r
cl <- monitored_cluster(3, notify = notify_push("my-runs-x7f3k9q2"))
```

On the public server ntfy.sh anyone who knows the topic name can read the
messages (they contain the run name and error texts), so choose a name
that is hard to guess, or use your own ntfy server
(`notify_push(topic, server = ..., token = ...)`). The messages are sent
with the `curl` program, which Windows 10 and later, Mac and Linux have.
The token is saved in the log folder, so do not share that folder.

Several runs can use the same topic at the same time. Give each a
`run_name` (e.g. `run_name = "model_A"`): it is in the message title, so
you can tell the runs apart.

**What you get:** one message per event, never repeated (no regular
progress updates). The title is "parallelobserver: " and the run name;
the text says what happened, when, and on which computer.

| event | when |
|---|---|
| `"done"` | the run has finished |
| `"error"` | the run ended with an error, or a worker reported one |
| `"stopped"` | a worker process is gone (killed, crashed, out of memory), or you stopped the run |
| `"stalled"` | a worker has shown no progress for `stall_minutes` (default 60) |

Choose the events with `notify_on` (default: all four), and how long
counts as stalled with `stall_minutes`, e.g. only bad news, and a stall
warning after 2 hours:

```r
cl <- monitored_cluster(3, notify = notify_push("my-runs-x7f3k9q2"),
                        notify_on = c("error", "stopped", "stalled"),
                        stall_minutes = 120)
```

The monitor looks every `refresh` seconds (default 30), so a message can
come up to that long after the event.

**Your own notification:** any function can be used. It gets one
`event` (a list with `type`, `message`, `run_name`, `time` and `log_dir`)
and runs in the monitor's own R process, so it must not use objects from
your session:

```r
to_file <- function(event) {
  cat(format(event$time), event$type, event$message, "\n",
      file = file.path(event$log_dir, "notifications.txt"), append = TRUE)
}
cl <- monitored_cluster(3, notify = to_file)
```

## Settings

`monitored_cluster()`, `monitored_run()` and `nimbleMCMC_parallel()` share
these settings (all optional unless marked):

| setting | default | meaning |
|---|---|---|
| `run_name` | date and time (e.g. `20261207_114100`) | name shown in the monitor; each run needs its own |
| `log_dir` | `monitor_logs/<run_name>` | folder for the logs (in the working directory) |
| `engine` | `"nimble"`; **required** in `monitored_run()` | which sampler's output to read (not in `nimbleMCMC_parallel()`) |
| `refresh` | `30` | seconds between monitor updates |
| `stall_minutes` | `60` | warn when there is no progress for this long |
| `bars_per_worker` | unknown | progress bars each worker will show (not in `nimbleMCMC_parallel()`, which sets `bars_total` itself) |
| `bars_total` | unknown | progress bars of the whole run, instead of `bars_per_worker` (not in `nimbleMCMC_parallel()`, which sets it itself) |
| `notify` | none | function called on events, e.g. `notify_popup()` |
| `notify_on` | all four | events for `notify`: `"error"`, `"stopped"`, `"stalled"`, `"done"` |
| `show_notes` | `FALSE` | also show the sampler's notes |
| `max_messages` | `30` | message lines on the screen (`Inf`: all) |
| `open_window` | `TRUE` | `FALSE`: start no monitor |

`monitored_cluster()` passes any other argument (e.g. `outfile`) on to
`parallel::makeCluster()`.

**Where the monitor opens**, for the whole R session:

```r
options(parallelobserver.window = "auto")       # default: RStudio Terminal tab, else own window
options(parallelobserver.window = "window")     # always its own window
options(parallelobserver.window = "minimized")  # own window, started minimized
options(parallelobserver.window = "rstudio")    # RStudio Terminal tab
```

The RStudio tab closes with RStudio (the logs stay; `attach_monitor()`
shows them again). A separate window survives the R session.

## Troubleshooting and FAQ

**"The log folder already contains files from another run".** Each run
needs its own log folder. Leave `run_name` empty (a new date and time each
time), change it per run, or delete the old folder.

**A worker had an error, but my R session still waits.** The monitor shows
the error at once, but R's `parallel` package reports it only when the
other workers have finished their chains. Press Esc / the Stop button if
you do not want to wait; with `nimbleMCMC_parallel()` this also stops the
worker processes.

**The monitor opened in its own window, not in RStudio.** On Windows this
happens when a path (log folder, R or the package) has a space, a
non-English letter or a character such as `&` and Windows has no short
name for it without them. The monitor works the same in the window.

**I closed the monitor.** Nothing happens to the run. Reopen it with
`attach_monitor(log_dir)`. If the old monitor is still open, close it first,
or each notification comes twice.

**An object or function is not found in the workers.** Workers start as
empty R sessions. With `nimbleMCMC_parallel()` use `export = ...` or
`worker_setup = ...` (see [A](#a-nimble-in-one-call-nimblemcmc_parallel));
with your own code see "Two things to send along" in
[B](#b-your-own-parallel-code-monitored_cluster).

**"The main R session runs an OLDER version of parallelobserver".** You
changed the package code while R had it loaded. Load it again
(`pkgload::load_all()`) or restart R before the next run.

**Is the log folder safe?** Keep it in a place only you can write to (the
default, `monitor_logs/` in your working directory, usually is). The
monitor runs the functions saved there (`notify.rds`, `reader.rds`), and
`run_info.dcf` says which package code it uses, so someone who could change
these files could make the monitor run their code. For the same reason,
only use `attach_monitor()` and `run_status()` on log folders you trust.

## Mac, Linux and servers

Written, but **not tested yet** on these systems.

- **RStudio (also RStudio Server):** the monitor opens in the Terminal
  pane, as on Windows.
- **Mac:** the Terminal app. Another app:
  `options(parallelobserver.terminal = "iTerm")`.
- **Linux desktop:** the first terminal program found (`TERMINAL`
  environment variable, then `x-terminal-emulator`, `gnome-terminal`,
  `konsole`, `xfce4-terminal`, `mate-terminal`, `kitty`, `alacritty`,
  `wezterm`, `foot`, `xterm`). Another one:
  `options(parallelobserver.terminal = c("tilix", "-e"))`.
- **Pop-ups** (`notify_popup()`): on a Mac an alert, on Linux a desktop
  notification (needs `notify-send`).
- **No screen** (a server over SSH) or no terminal program: the monitor
  runs in the background and draws nothing. It still writes `status.txt`
  at every update, sends notifications, and ends with the run. Look with
  `run_status(log_dir)`, `attach_monitor(log_dir, new_window = FALSE)`, or
  in a shell with `watch -n 30 cat <log_dir>/status.txt`. If it fails, the
  reason is in `monitor_problem.txt`.
- **Batch jobs** (e.g. SLURM `sbatch` with `Rscript`): the same as "no
  screen"; the monitor ends with the job. Use `notify_push()` to hear about
  errors, stalls and the end. Set `ncores` to the cores the job asked for
  (e.g. `ncores = as.integer(Sys.getenv("SLURM_CPUS_PER_TASK", "4"))`): the
  default counts all cores of the machine, not only the job's. At the end,
  R waits up to about a minute (two `refresh` intervals) so the monitor
  can send its last message before the job ends. If the scheduler ends the
  job (time or memory limit), the monitor ends with it and cannot send
  anything; the scheduler's own e-mail (`#SBATCH --mail-type=FAIL`) covers
  that.
- **Workers on several machines** (`makeCluster()` with host names, MPI)
  are not supported yet: the watchdog only sees processes on its own
  machine, and the logs must be on a shared disk.

If you use a Mac or Linux, please tell us in an
[issue](https://github.com/lbi92/parallelobserver/issues) whether the
window opens and stays open after R closes, the bars look right, Enter
closes it, and the watchdog notices a killed R session.

## Another sampler: your own reader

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
`bars` has one row per progress bar seen so far. The same replaces a
built-in reader, e.g. `register_reader("nimble", my_reader)`. Register the reader before
the run starts. The run saves it in its log folder, because the monitor
runs it in its own R process; so, like a notification function, it may use
only base R and its own argument. The built-in readers
`read_nimble()`, `read_stan()` and `read_jags()` are examples.

## How it works

1. **Logs.** Each worker sends everything it prints to its own file
   `worker_<k>.log` in the log folder. Printed output also still goes to a
   `makeCluster(outfile = ...)` file of your own; messages and warnings go
   only to the worker log, because R cannot split them.
2. **Errors.** Every call sent to a worker is wrapped so that its errors
   and warnings are also written to the log, as lines starting with
   `[observer]`. Your results, and the errors your code sees, are
   unchanged.
3. **Monitor.** A separate R process (`inst/scripts/monitor_main.R`) reads
   the logs every `refresh` seconds, turns them into progress with a reader
   per sampler, checks whether the R processes are still alive, and draws
   the screen. It remembers when it saw each progress mark, which gives the
   time left.
4. **Samplers with their own workers** (`monitored_run()`): while the call
   runs, every new worker first runs a small setup that opens its log. The
   monitor counts the logs, so the number of workers need not be known in
   advance.

More detail, e.g. how this is done on Windows, is in
[`R/README.md`](R/README.md).

### Files in a run's log folder

All are plain text except the `.rds` files, so you can open them with any
editor.

| file | written by | content |
|---|---|---|
| `run_info.dcf` | your R session | run name, sampler, process ids, settings |
| `worker_<k>.log` | worker k | everything the worker prints |
| `done` / `error` / `interrupted` | your R session | end markers (time and reason) |
| `status.txt` | monitor | the latest screen as text, with all messages |
| `monitor_state.rds` | monitor | its memory (for the time left) |
| `notify.rds` | your R session | the notification function, if any |
| `reader.rds` | your R session | your own reader (`register_reader()`), if any |
| `slots/` | `monitored_run()` | the worker numbers new workers have taken |
| `monitor.command` | your R session (Mac) | the script the Terminal app runs |
| `monitor_problem.txt` | background monitor | why it stopped, if it failed |
| `monitor_timing.log` | monitor (only with `options(parallelobserver.debug = TRUE)`) | how long each update took |

## For developers

Load the package from its folder while you change the code
(`pkgload::load_all("path/to/parallelobserver")`), and run
`Rscript dev/run_unit_tests.R` before a commit. Every folder has its own
README:

- [`R/README.md`](R/README.md): which file does what, and how the pieces
  fit together (start here);
- [`tests/README.md`](tests/README.md): the unit tests;
- [`dev/README.md`](dev/README.md): tests with real samplers, manual checks,
  building and checking the package;
- [`man/README.md`](man/README.md): the help pages (made by roxygen2) and
  the logo;
- [`inst/README.md`](inst/README.md): the program the monitor runs.

## License and contributing

MIT license (see [`LICENSE.md`](LICENSE.md)). Questions, bug reports and
ideas are welcome as [issues on GitHub](https://github.com/lbi92/parallelobserver/issues).
