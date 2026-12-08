# =============================================================================
# test_nimble_parallel.R - test: nimbleMCMC_parallel() against nimble itself
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# nimbleMCMC_parallel() against nimble's own nimbleMCMC() / runMCMC(), with
# real nimble models (compiles; a few minutes). Opens no monitor window.
#   Rscript dev/test_nimble_parallel.R            (from the package folder)
# Checks: identical chains / summary / WAIC, own distributions (also one
# that uses another nimbleFunction), own sampler via configure, model
# switches, inits as list / function / single list, setSeed TRUE / numbers,
# nchains = 1, more chains than workers, monitors2 / thin2 / mean via ...,
# worker_setup, and the error cases (WAIC monitors, missing function), and
# that no worker processes are left behind.
#
# What is inside: helpers (say, ok, log_for, workers_gone,
# fresh_nimbleMCMC, strip), a small model with the user's own nimbleFunctions,
# then cases 1 to 8 (each "##" block). Prints PASS / FAIL per check and a
# summary at the end. Needs nimble, coda and pkgload, and a C++ compiler.
# =============================================================================
suppressPackageStartupMessages({ library(nimble); library(parallel) })
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)
nimbleOptions(verbose = FALSE)
# t0: when the test started
# say(...): print a line with the time
# ok(cond, what): print PASS / FAIL for one check (what: its description);
#   a failure is added to `failures` (the list printed at the end)
# base_log: folder of all log folders; log_for(name): the log folder of a case
# workers_gone(name): TRUE when none of the case's worker processes is alive
t0 <- Sys.time()
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
ok <- function(cond, what) {
  cat(if (isTRUE(cond)) "  PASS " else "  FAIL ", what, "\n", sep = "")
  if (!isTRUE(cond)) failures <<- c(failures, what)
}
failures <- character(0)
base_log <- file.path(tempdir(), "po_nimble_parallel_test")
log_for <- function(name) file.path(base_log, name)
workers_gone <- function(name) {
  pids <- read_run_info(log_for(name))$worker_pids
  !any(pids_alive(pids) %in% TRUE)
}

## --- the user's own things -----------------------------------------------------
# nf_file: a file with the user's own nimbleFunctions, sourced here as a
# user would: sd_of (used inside dmynorm), dmynorm / rmynorm (a
# distribution) and my_RW (a sampler)
nf_file <- file.path(tempdir(), "po_my_nimble_functions.R")
writeLines(c(
'sd_of <- nimbleFunction(run = function(s = double(0)) { returnType(double(0)); return(s * 1) })',
'dmynorm <- nimbleFunction(run = function(x = double(0), mean = double(0), sd = double(0),',
'                                        log = integer(0, default = 0)) {',
'  returnType(double(0))',
'  lp <- dnorm(x, mean, sd_of(sd), log = TRUE)',
'  if (log) return(lp) else return(exp(lp))',
'})',
'rmynorm <- nimbleFunction(run = function(n = integer(0), mean = double(0), sd = double(0)) {',
'  returnType(double(0))',
'  return(rnorm(1, mean, sd))',
'})',
'my_RW <- nimbleFunction(',
'  contains = sampler_BASE,',
'  setup = function(model, mvSaved, target, control) {',
'    scale <- if (!is.null(control$scale)) control$scale else 1',
'    calcNodes <- model$getDependencies(target)',
'  },',
'  run = function() {',
'    currentLogProb <- model$getLogProb(calcNodes)',
'    model[[target]] <<- rnorm(1, mean = model[[target]], sd = scale)',
'    proposalLogProb <- model$calculate(calcNodes)',
'    if (decide(proposalLogProb - currentLogProb)) {',
'      nimCopy(from = model, to = mvSaved, row = 1, nodes = calcNodes, logProb = TRUE)',
'    } else {',
'      nimCopy(from = mvSaved, to = model, row = 1, nodes = calcNodes, logProb = TRUE)',
'    }',
'  },',
'  methods = list(reset = function() {})',
')'), nf_file)
source(nf_file)

use_sigma_prior <- TRUE                     # model switch, not a constant
code <- nimbleCode({
  mu ~ dnorm(0, sd = 10)
  if (use_sigma_prior) {
    sigma ~ dunif(0, 10)
  } else {
    sigma <- 1
  }
  for (i in 1:N) y[i] ~ dmynorm(mu, sigma)
})
# code: the model (y ~ dmynorm, with a switch); constants / data: its data
# inits4: inits for 4 chains; mu_start / inits_fun: an inits function that
#   uses another function of the user
# configure(conf): puts the own sampler my_RW on mu
# niter / nburnin: the length of each chain
set.seed(1)
constants <- list(N = 40)
data <- list(y = rnorm(40, 2, 1.5))
inits4 <- lapply(1:4, function(i) list(mu = i - 2, sigma = 0.5 + i / 2))
mu_start <- function() rnorm(1, 0, 2)       # used by the inits function below
inits_fun <- function() list(mu = mu_start(), sigma = runif(1, 0.5, 3))
configure <- function(conf) {
  conf$removeSamplers("mu")
  conf$addSampler("mu", type = my_RW, control = list(scale = 0.5))
}
niter <- 3000; nburnin <- 1000
# The nimbleMCMC() references run in a fresh R process each: in a session
# that has already compiled models (cases 1, 2, ...) nimbleMCMC() itself
# returned a few NA values in testing, which a fresh session does not.
# fresh_nimbleMCMC(...): nimbleMCMC() with these arguments in a new worker
# process (args: the arguments; cl: that process)
fresh_nimbleMCMC <- function(...) {
  args <- list(...)
  cl <- makeCluster(1); on.exit(stopCluster(cl))
  clusterCall(cl, function(nf_file, args, sw, mu_start, inits_fun) {
    suppressPackageStartupMessages(library(nimble)); nimbleOptions(verbose = FALSE)
    source(nf_file)
    assign("use_sigma_prior", sw, envir = globalenv())
    assign("mu_start", mu_start, envir = globalenv())
    do.call(nimbleMCMC, c(args, progressBar = FALSE), quote = TRUE)
  }, nf_file, args, use_sigma_prior, mu_start, inits_fun)[[1]]
}
# strip(x): the chains as plain matrices without names (to compare
# results that differ only in their form)
strip <- function(x) { if (coda::is.mcmc.list(x)) x <- lapply(x, as.matrix); lapply(x, unname) }

## 1: own sampler (configure), 4 chains on 2 workers, coda + summary + WAIC +
##    monitors2 / thin2 / mean (via ...) -> against nimble's steps run serially
# p1..p8: results of nimbleMCMC_parallel(); r1..r4: nimble's own results
# (m / conf / cm / cmc: the model and MCMC built by hand for case 1;
# w1: its WAIC); st / st8: the monitor's status; e4 / e5 / e6: an empty
# user environment, and error messages; txt8: the status screen
say("case 1: configure, 4 chains / 2 workers, summary, WAIC, monitors2, mean")
p1 <- nimbleMCMC_parallel(code, constants, data, inits = inits4, monitors = c("mu", "sigma"),
                          niter = niter, nburnin = nburnin, thin = 2, nchains = 4,
                          setSeed = c(11, 12, 13, 14), samplesAsCodaMCMC = TRUE, summary = TRUE,
                          WAIC = TRUE, mean = TRUE, monitors2 = "sigma", thin2 = 5,
                          ncores = 2, configure = configure, run_name = "case1",
                          log_dir = log_for("case1"), open_window = FALSE)
m <- nimbleModel(code, constants, data, inits4[[1]])
conf <- configureMCMC(m, monitors = c("mu", "sigma"), thin = 2, mean = TRUE,
                      monitors2 = "sigma", thin2 = 5, print = FALSE)
configure(conf)
cm <- compileNimble(m); cmc <- compileNimble(buildMCMC(conf), project = m)
r1 <- runMCMC(cmc, niter = niter, nburnin = nburnin, nchains = 4, inits = inits4,
              setSeed = c(11, 12, 13, 14), samplesAsCodaMCMC = TRUE, summary = TRUE)
w1 <- calculateWAIC(do.call(rbind, lapply(r1$samples, as.matrix)), cm)
# (runMCMC's order: samples, samples2, summary, WAIC, derived)
ok(identical(names(p1), c("samples", "samples2", "summary", "WAIC", "derived")),
   "case 1: result has samples, samples2, summary, WAIC, derived (runMCMC's order)")
ok(coda::is.mcmc.list(p1$samples) && identical(strip(p1$samples), strip(r1$samples)),
   "case 1: all 4 chains identical to the serial run (own sampler via configure)")
ok(identical(strip(p1$samples2), strip(r1$samples2)), "case 1: samples2 (monitors2, thin2) identical")
ok(identical(p1$summary, r1$summary), "case 1: summary identical (per chain and all.chains)")
ok(isTRUE(all.equal(p1$WAIC$WAIC, w1$WAIC)) && isTRUE(all.equal(p1$WAIC$pWAIC, w1$pWAIC)),
   "case 1: WAIC = calculateWAIC() on all chains")
ok(isTRUE(all.equal(unname(p1$derived), unname(r1$derived))), "case 1: derived (mean) identical")
st <- run_status(log_for("case1"))
ok(st$state == "done" && sum(st$workers$bars_done) == 4, "case 1: monitor says done, 4 of 4 bars")
ok(workers_gone("case1"), "case 1: no worker processes left")

## 2: against nimbleMCMC() itself: inits function (uses mu_start), setSeed = TRUE,
##    3 chains on 2 workers, own distribution using another nimbleFunction
say("case 2: against nimbleMCMC(), inits function, setSeed = TRUE, 3 chains / 2 workers")
p2 <- nimbleMCMC_parallel(code, constants, data, inits = inits_fun, monitors = c("mu", "sigma"),
                          niter = niter, nburnin = nburnin, nchains = 3, setSeed = TRUE,
                          ncores = 2, log_dir = log_for("case2"), open_window = FALSE)
r2 <- fresh_nimbleMCMC(code = code, constants = constants, data = data, inits = inits_fun,
                       monitors = c("mu", "sigma"), niter = niter, nburnin = nburnin, nchains = 3,
                       setSeed = TRUE)
ok(is.list(p2) && length(p2) == 3 && identical(names(p2), names(r2)), "case 2: list of 3 chains, same names")
ok(identical(strip(p2), strip(r2)), "case 2: identical to nimbleMCMC()")
if (!identical(strip(p2), strip(r2))) print(all.equal(strip(p2), strip(r2)))
ok(workers_gone("case2"), "case 2: no worker processes left")

## 3: one chain, one list of inits, setSeed = one number, summary
say("case 3: nchains = 1, one inits list, setSeed = 5, summary")
p3 <- nimbleMCMC_parallel(code, constants, data, inits = inits4[[2]], niter = niter,
                          nburnin = nburnin, nchains = 1, setSeed = 5, summary = TRUE,
                          log_dir = log_for("case3"), open_window = FALSE)
r3 <- fresh_nimbleMCMC(code = code, constants = constants, data = data, inits = inits4[[2]],
                       niter = niter, nburnin = nburnin, nchains = 1, setSeed = 5, summary = TRUE)
ok(is.matrix(p3$samples) && identical(p3$samples, r3$samples) && identical(p3$summary, r3$summary),
   "case 3: one chain (matrix) and summary identical to nimbleMCMC()")
if (!identical(p3, r3)) { print(all.equal(p3$samples, r3$samples)); print(all.equal(p3$summary, r3$summary)) }
ok(workers_gone("case3"), "case 3: no worker processes left")

## 4: worker_setup instead of automatic transfer (functions not in userEnv)
say("case 4: worker_setup = source(file); nothing found automatically")
e4 <- new.env(parent = emptyenv()); e4$use_sigma_prior <- TRUE
setup_fun <- eval(bquote(function() source(.(nf_file))))
p4 <- nimbleMCMC_parallel(code, constants, data, inits = inits4[1:2], niter = niter,
                          nburnin = nburnin, nchains = 2, setSeed = c(11, 12),
                          worker_setup = setup_fun, userEnv = e4,
                          log_dir = log_for("case4"), open_window = FALSE)
r4 <- fresh_nimbleMCMC(code = code, constants = constants, data = data, inits = inits4[1:2],
                       niter = niter, nburnin = nburnin, nchains = 2, setSeed = c(11, 12))
ok(identical(strip(p4), strip(r4)), "case 4: worker_setup route identical to nimbleMCMC()")
if (!identical(strip(p4), strip(r4))) print(all.equal(strip(p4), strip(r4)))

## 5: WAIC without the needed monitors: stops before sampling, with the reason
say("case 5: WAIC = TRUE but sigma not monitored (should stop early)")
t5 <- Sys.time()
e5 <- tryCatch(nimbleMCMC_parallel(code, constants, data, inits = inits4[1:2], monitors = "mu",
                                   niter = 200000, nchains = 2, WAIC = TRUE,
                                   log_dir = log_for("case5"), open_window = FALSE),
               error = function(e) conditionMessage(e))
ok(is.character(e5) && grepl("Missing: sigma", e5), paste("case 5: clear error:", substr(e5, 1, 120)))
ok(as.numeric(difftime(Sys.time(), t5, units = "secs")) < 120, "case 5: stopped before sampling 200000 iterations")
ok(workers_gone("case5"), "case 5: no worker processes left")
ok(file.exists(file.path(log_for("case5"), "error")), "case 5: monitor marker 'error' written")

## 6: a missing function (nothing found, no worker_setup): error with a hint
say("case 6: function missing in the workers (should fail with a hint)")
e6 <- tryCatch(nimbleMCMC_parallel(code, constants, data, inits = inits4[1:2], niter = 500,
                                   nchains = 2, userEnv = e4, log_dir = log_for("case6"),
                                   open_window = FALSE),
               error = function(e) conditionMessage(e))
ok(is.character(e6) && grepl("dmynorm", e6) && grepl("Hint", e6), paste("case 6:", substr(e6, 1, 140)))
ok(workers_gone("case6"), "case 6: no worker processes left")

## 7: switch off -> other model (the switch really reaches the workers)
say("case 7: use_sigma_prior = FALSE reaches the workers")
use_sigma_prior <- FALSE
p7 <- nimbleMCMC_parallel(code, constants, data, inits = list(mu = 0), niter = 500, nchains = 2,
                          setSeed = TRUE, log_dir = log_for("case7"), open_window = FALSE)
ok(identical(colnames(p7[[1]]), "mu"), "case 7: model without sigma node (switch FALSE used)")

## 8: a run so short that nimble prints no progress bar (niter < 55), with
##    show_notes = TRUE: done at 100%, not "interrupted"; notes once per text
say("case 8: short run without progress bar, show_notes = TRUE")
use_sigma_prior <- TRUE
p8 <- nimbleMCMC_parallel(code, c(constants, unused_constant = 1), data, inits = inits4,
                          niter = 50, nchains = 4, ncores = 2, setSeed = TRUE, show_notes = TRUE,
                          run_name = "case8", log_dir = log_for("case8"), open_window = FALSE)
ok(is.list(p8) && length(p8) == 4 && all(sapply(p8, nrow) == 50), "case 8: 4 chains of 50 draws")
st8 <- run_status(log_for("case8"))
txt8 <- format_status(st8, ascii = TRUE)
ok(st8$state == "done" && all(st8$workers$fraction == 1) && st8$overall == 1,
   paste("case 8: state", st8$state, "- all workers at 100%"))
ok(any(grepl("overall 100%  \\(all finished\\)", txt8)), "case 8: 'overall 100% (all finished)'")
ok(sum(grepl("workers 1, 2 +NOTE .*unused_constant", txt8)) == 1,
   "case 8: the note about unused_constant shown once, for workers 1, 2")
ok(!any(grepl("NOTE", format_status(run_status(log_for("case8"), show_notes = FALSE), ascii = TRUE))),
   "case 8: run_status(show_notes = FALSE) hides the notes")
monitor_loop(log_for("case8"), max_cycles = 1, background = TRUE)   # one monitor cycle, no window
ok(any(grepl("unused_constant", readLines(file.path(log_for("case8"), "status.txt")))),
   "case 8: status.txt has the notes")
ok(workers_gone("case8"), "case 8: no worker processes left")
if (st8$state != "done" || st8$overall != 1) cat(txt8, sep = "\n")

cat("\n", if (length(failures)) paste(length(failures), "FAILED:\n ", paste(failures, collapse = "\n  "))
    else "all passed", "\n")
say("total", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min")
