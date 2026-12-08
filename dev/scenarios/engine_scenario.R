# =============================================================================
# engine_scenario.R - test runs with rstan, jagsUI and R2jags
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Test runs for samplers that start their own workers (rstan, jagsUI, R2jags).
#
#   Rscript dev/scenarios/engine_scenario.R <case> [out_dir] [size]
#
# case: jags_normal  - jagsUI, 3 chains on 2 cores (worker 1 runs 2 chains)
#       jags_error   - jagsUI, chain 2 gets impossible initial values
#       jags_kill    - same as jags_normal; the test kills this process
#       stan_normal  - rstan, 2 chains on 2 cores
#       stan_more    - rstan, 3 chains on 2 cores (one worker runs 2 chains)
#       r2jags_normal - R2jags jags.parallel(), 3 chains on 2 workers
# size: multiplies the number of iterations (default 1)
#
# The user code part (between the two lines) is what a normal user would
# write; the only change is wrapping the sampler call in monitored_run().
#
# Can also be sourced from an interactive session (e.g. RStudio) after
# setting `case` (and optionally `out_dir`, `size`) first.
#
# What is inside: settings, simulated data for a logistic regression, then
# one user code block per sampler package. Opens the monitor window. Logs go
# to dev/scenarios/out/<case> (ignored by git). Needs the sampler package of
# the case (and JAGS itself for the JAGS cases).
# =============================================================================
# args: the command line; case / out_dir / size: see above
# log_dir: this case's log folder (emptied first)
args <- commandArgs(trailingOnly = TRUE)
if (!exists("case")) case <- if (length(args)) args[1] else "jags_normal"
if (!exists("out_dir")) out_dir <- if (length(args) > 1) args[2] else file.path("dev", "scenarios", "out")
if (!exists("size")) size <- if (length(args) > 2) as.numeric(args[3]) else 1
# always (re)load: an R session that loaded the package earlier would
# otherwise keep running the old code
pkgload::load_all(".", quiet = TRUE)
options(parallelobserver.debug = TRUE)   # monitor writes monitor_timing.log

log_dir <- file.path(out_dir, case)
unlink(log_dir, recursive = TRUE)

# test notification (opt-in): writes each event to notifications.txt
note_to_file <- function(event) {
  cat(format(event$time, "%H:%M:%S"), event$type, event$message, "\n",
      file = file.path(event$log_dir, "notifications.txt"), append = TRUE)
}
environment(note_to_file) <- globalenv()

# N: number of data points; x / y: simulated data (y is 0 or 1)
# model_file: the JAGS model; jdata: the data for JAGS
# out / fit: the sampler's result; inits: initial values
set.seed(1)
N <- 1000
x <- rnorm(N)
y <- rbinom(N, 1, plogis(-0.5 + 1.2 * x))

model_file <- file.path(tempdir(), "logistic.txt")
writeLines(c(
  "model {",
  "  for (i in 1:N) {",
  "    logit(p[i]) <- a + b * x[i]",
  "    y[i] ~ dbern(p[i])",
  "  }",
  "  a ~ dnorm(0, 0.01)",
  "  b ~ dnorm(0, 0.01)",
  "}"), model_file)
jdata <- list(y = y, x = x, N = N)

if (case == "r2jags_normal") {
  ## ---- user code (R2jags) ------------------------------------------------
  library(R2jags)
  # R2jags always runs a burn-in: 2 bars per chain (burn-in + sampling).
  # jags.parallel() evaluates n.iter etc. inside the workers: give values,
  # not expressions that use other objects.
  n_iter <- round(24000 * size)
  n_burnin <- round(4000 * size)
  out <- monitored_run(
    jags.parallel(jdata, function() list(a = 0, b = 0), c("a", "b"), model_file,
                  n.chains = 3, n.iter = n_iter, n.burnin = n_burnin,
                  n.thin = 5, n.cluster = 2, export_obj_names = c("n_iter", "n_burnin")),
    engine = "jags", log_dir = log_dir, run_name = case, refresh = 5,
    stall_minutes = 10, bars_total = 6)
  ## ---- end of user code ---------------------------------------------------
  print(out$BUGSoutput$summary[, c("mean", "sd", "Rhat")])
} else if (startsWith(case, "jags")) {
  ## ---- user code (JAGS) --------------------------------------------------
  library(jagsUI)
  inits <- function() list(a = 0, b = 0)
  if (case == "jags_error") {
    # chain 2 gets an initial value for the data: JAGS stops with an error
    inits <- list(list(a = 0, b = 0), list(a = 0, b = 0, y = rep(0, N)))
  }
  out <- monitored_run(
    jags(jdata, inits, c("a", "b"), model_file,
         n.chains = if (case == "jags_error") 2 else 3, n.adapt = 1000,
         n.burnin = round(4000 * size), n.iter = round(24000 * size), n.thin = 5,
         parallel = TRUE, n.cores = 2, verbose = FALSE),
    engine = "jags", log_dir = log_dir, run_name = case, refresh = 5,
    stall_minutes = 10, notify = if (case == "jags_error") note_to_file,
    bars_total = if (case == "jags_error") 4 else 6)  # chains x (burn-in + sampling)
  ## ---- end of user code ---------------------------------------------------
  print(out$summary[, c("mean", "sd", "Rhat")])
} else {
  ## ---- user code (Stan) --------------------------------------------------
  library(rstan)
  rstan_options(auto_write = TRUE)   # compile once, reuse later
  model_file <- file.path("dev", "scenarios", "logistic.stan")
  model <- stan_model(model_file)    # compiling runs in this session
  chains <- if (case == "stan_more") 3 else 2
  fit <- monitored_run(
    sampling(model, data = list(N = N, x = x, y = y), chains = chains, cores = 2,
             iter = round(4000 * size), seed = 1),
    engine = "stan", log_dir = log_dir, run_name = case, refresh = 5,
    stall_minutes = 10, bars_total = chains)
  ## ---- end of user code ---------------------------------------------------
  print(summary(fit, pars = c("a", "b"))$summary[, c("mean", "sd", "Rhat")])
}
cat("main session finished normally\n")
