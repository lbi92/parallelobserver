# =============================================================================
# scenario.R - test runs with nimble and monitored_cluster()
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Test runs with a tiny nimble model, 3 chains, 2 chunks per chain.
#
#   Rscript dev/scenarios/scenario.R <case> [out_dir] [n_iter per chunk]
#
# case: normal         - everything finishes
#       worker_error   - chain 2 fails after compiling
#       kill_main      - same as normal; the test kills this process mid-run
#       close_monitor  - same as normal; the test closes the monitor window
#       foreach_error  - foreach/doParallel instead of parLapply, chain 2
#                        fails; also uses makeCluster's own outfile
#       stall          - same as normal with stall_minutes = 0.5; the test
#                        freezes one worker for a while
#
# The user code part (between the two lines) is what a normal nimble user
# would write; the only change is monitored_cluster() instead of
# makeCluster().
#
# Can also be sourced from an interactive session (e.g. RStudio) after
# setting `case` (and optionally `out_dir`, `n_iter`) first.
#
# What is inside: settings, then the user code (run_chain(), the cluster,
# the run). Opens the monitor window. Logs go to dev/scenarios/out/<case>
# (ignored by git).
# =============================================================================
# args: the command line; case / out_dir / n_iter: see above
# log_dir: this case's log folder (emptied first)
args <- commandArgs(trailingOnly = TRUE)
if (!exists("case")) case <- if (length(args)) args[1] else "normal"
if (!exists("out_dir")) out_dir <- if (length(args) > 1) args[2] else file.path("dev", "scenarios", "out")
if (!exists("n_iter")) n_iter <- if (length(args) > 2) as.numeric(args[3]) else 200000  # per chunk
# always (re)load: an R session that loaded the package earlier would
# otherwise keep running the old code
pkgload::load_all(".", quiet = TRUE)
options(parallelobserver.debug = TRUE)   # monitor writes monitor_timing.log

log_dir <- file.path(out_dir, case)
unlink(log_dir, recursive = TRUE)

## ---- user code ---------------------------------------------------------
library(parallel)
# Run one chain on a worker: build and compile a tiny model, then sample
# two chunks of n_iter iterations. chain: the chain number (also its seed);
# fail_chain: the chain that stops with an error after compiling (0: none).
# m / cm: the model and its compiled version; mcmc / cmcmc: the MCMC and
# its compiled version. Returns the mean of mu.
run_chain <- function(chain, n_iter, fail_chain) {
  library(nimble)
  set.seed(chain)
  code <- nimbleCode({
    mu ~ dnorm(0, sd = 10)
    for (i in 1:N) y[i] ~ dnorm(mu, sd = 1)
  })
  m <- nimbleModel(code, constants = list(N = 2000), data = list(y = rnorm(2000)),
                   inits = list(mu = 0))
  cm <- compileNimble(m)
  mcmc <- buildMCMC(configureMCMC(m, monitors = "mu"))
  cmcmc <- compileNimble(mcmc, project = m)
  if (chain == fail_chain) stop("simulated failure in chain ", chain)
  cmcmc$run(n_iter)                 # chunk 1
  cmcmc$run(n_iter, reset = FALSE)  # chunk 2
  mean(as.matrix(cmcmc$mvSamples)[, "mu"])
}

# test notification (opt-in): writes each event to notifications.txt
note_to_file <- function(event) {
  cat(format(event$time, "%H:%M:%S"), event$type, event$message, "\n",
      file = file.path(event$log_dir, "notifications.txt"), append = TRUE)
}
environment(note_to_file) <- globalenv()
# use_notify: send notifications in this case; fail_chain: see run_chain()
# cl: the monitored cluster; res: the chains' results
use_notify <- case %in% c("worker_error", "foreach_error", "stall")
fail_chain <- if (case %in% c("worker_error", "foreach_error")) 2 else 0

if (case == "foreach_error") {
  # a user who already logs to one shared file and uses foreach
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  cl <- monitored_cluster(3, log_dir = log_dir, run_name = case, refresh = 5,
                          stall_minutes = 10, bars_per_worker = 2,
                          notify = note_to_file,
                          outfile = file.path(log_dir, "users_own_shared.log"))
  doParallel::registerDoParallel(cl)
  `%dopar%` <- foreach::`%dopar%`
  res <- run_with_monitor(cl, {
    foreach::foreach(chain = 1:3) %dopar% run_chain(chain, n_iter, fail_chain)
  })
} else {
  cl <- monitored_cluster(3, log_dir = log_dir, run_name = case, refresh = 5,
                          stall_minutes = if (case == "stall") 0.5 else 10,
                          bars_per_worker = 2,
                          notify = if (use_notify) note_to_file)
  res <- run_with_monitor(cl, {
    parLapply(cl, 1:3, run_chain, n_iter = n_iter, fail_chain = fail_chain)
  })
}
## ---- end of user code --------------------------------------------------
print(unlist(res))
cat("main session finished normally\n")
