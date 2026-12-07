# Test runs with a tiny nimble model, 3 chains, 2 chunks per chain.
#
#   Rscript dev/scenarios/scenario.R <case> [out_dir] [n_iter per chunk]
#
# case: normal         - everything finishes
#       worker_error   - chain 2 fails after compiling
#       kill_main      - same as normal; the test kills this process mid-run
#       close_monitor  - same as normal; the test closes the monitor window
#
# The user code part (between the two lines) is what a normal nimble user
# would write; the only change is monitored_cluster() instead of
# makeCluster().

args <- commandArgs(trailingOnly = TRUE)
case <- if (length(args)) args[1] else "normal"
out_dir <- if (length(args) > 1) args[2] else file.path("dev", "scenarios", "out")
pkgload::load_all(".", quiet = TRUE)
options(parallelobserver.debug = TRUE)   # monitor writes monitor_timing.log

log_dir <- file.path(out_dir, case)
unlink(log_dir, recursive = TRUE)

n_iter <- if (length(args) > 2) as.numeric(args[3]) else 200000  # per chunk

## ---- user code ---------------------------------------------------------
library(parallel)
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
cl <- monitored_cluster(3, log_dir = log_dir, run_name = case, refresh = 5,
                        stall_minutes = 10, bars_per_worker = 2,
                        notify = if (case == "worker_error") note_to_file)
fail_chain <- if (case == "worker_error") 2 else 0
res <- run_with_monitor(cl, {
  parLapply(cl, 1:3, run_chain, n_iter = n_iter, fail_chain = fail_chain)
})
## ---- end of user code --------------------------------------------------
print(unlist(res))
cat("main session finished normally\n")
