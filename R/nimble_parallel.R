# =============================================================================
# nimble_parallel.R - nimbleMCMC() with the chains in parallel, monitored
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# What is inside:
#   nimbleMCMC_parallel()     the user's function (exported): checks the
#                             arguments, finds what the workers need, starts
#                             a monitored cluster, runs the chains, returns
#                             the result in the form of nimbleMCMC()
#   Helpers in the main session:
#     choose_ncores()           how many workers
#     chain_seeds()             the seed of each chain
#     combine_chain_results()   the workers' chains back in chain order
#     assemble_nimble_result()  the result as runMCMC() gives it
#     stop_workers()            stop the workers after Esc or an error
#     explain_worker_error()    a clearer error message, with a hint
#   Run in the worker processes:
#     nimble_worker_job()       run one chain (building and compiling the
#                               model on the worker's first chain)
#     chain_inits()             the initial values of one chain
#     nimble_worker_compile()   build, configure and compile the model
#     nimble_worker_waic()      WAIC from all chains
# =============================================================================

#' Run nimbleMCMC() with the chains in parallel, with the progress monitor
#'
#' Takes the same arguments as [nimble::nimbleMCMC()] and returns the same
#' result, but runs the chains in parallel worker processes and shows their
#' progress, time left and errors in the monitor (see [monitored_cluster()]).
#'
#' ```r
#' samples <- nimbleMCMC_parallel(code = code, constants = constants, data = data,
#'                                inits = inits, monitors = c("mu", "sigma"),
#'                                niter = 10000, nburnin = 2000, nchains = 4,
#'                                setSeed = 1:4, samplesAsCodaMCMC = TRUE)
#' ```
#'
#' It is a wrapper: every worker runs nimble's own steps, as `nimbleMCMC()`
#' does: `nimbleModel()`, `configureMCMC()`, `buildMCMC()`, `compileNimble()`
#' and `runMCMC()`. Each worker compiles the model once, on its first chain.
#'
#' **Load balancing.** The chains are handed out one at a time: a worker
#' that has finished a chain takes the next one that has not started yet.
#' So with more chains than workers no worker sits idle while chains are
#' still waiting, even when some chains sample much faster than others.
#' Which worker runs which chain therefore depends on their speed; the
#' monitor shows the run's chain numbers.
#'
#' **Same results as `nimbleMCMC()`.** With `setSeed` (`TRUE` or one number
#' per chain) and initial values for every stochastic node (or `inits` as a
#' function), every chain is exactly the chain `nimbleMCMC()` gives. Nodes
#' without initial values start from wherever the worker's previous chain
#' left them (in `nimbleMCMC()`: the previous chain), so with incomplete
#' initial values the chains start from different, equally valid points
#' (and, as the chains are handed out by speed, not always the same ones).
#'
#' **What the workers get automatically**, looked up where the function is
#' called (`userEnv`):
#' * values the model code uses that are not constants or data, e.g.
#'   switches in `if ()` conditions of the model code;
#' * your own nimbleFunctions used in the model code or in `configure`
#'   (distributions with their `r...` partner, functions, samplers, and the
#'   nimbleFunctions those use): they are defined again in each worker from
#'   their definition;
#' * attached packages whose functions are used (e.g. distributions from
#'   nimbleEcology);
#' * objects used by an `inits` function.
#'
#' If something is missed, name it in `export` or define it in the workers
#' with `worker_setup`, e.g. `worker_setup = function() source("R/dHN.R")`.
#' Distributions registered by hand with `registerDistributions()` (e.g.
#' discrete ones) need `worker_setup`, because only the function is found
#' automatically, not its registration.
#'
#' **Your own MCMC configuration** (samplers, monitors2, ...): give the steps
#' you would run between `configureMCMC()` and `buildMCMC()` as a function of
#' the configuration (and optionally the model); it runs in every worker:
#' ```r
#' configure = function(conf) {
#'   conf$removeSamplers("beta")
#'   conf$addSampler("beta", type = "slice")
#' }
#' ```
#' Arguments of `configureMCMC()` can also be given directly (`...`).
#'
#' **WAIC** (`WAIC = TRUE`) is computed from all chains together after
#' sampling, with nimble's `calculateWAIC()` on the saved samples (in one of
#' the workers, which still has the compiled model). For that, `monitors`
#' must include all stochastic nodes the data depend on; this is checked
#' before sampling starts. `nimbleMCMC()` computes WAIC while sampling
#' instead (from every iteration after burn-in, not only the saved ones), so
#' with `thin > 1` the values can differ slightly.
#'
#' **Stopping**: with Esc / the Stop button the worker processes are stopped
#' too. An error in one chain shows up in the monitor at once, but it
#' reaches your R session only when the other workers have finished their
#' chains (parallel waits for all of them); press Esc / Stop if you do not
#' want to wait. The chains are returned together at the end; a run that
#' stops part-way returns nothing.
#'
#' Memory: every worker holds the data and the compiled model.
#'
#' Requirements: the nimble package and a C++ compiler (on Windows Rtools).
#' If nimble is missing, the function stops before anything starts and says
#' how to install it.
#'
#' @param code,constants,data,inits,dimensions,monitors,thin,niter,nburnin,nchains,check,setSeed,samples,samplesAsCodaMCMC,summary,mean,variance,logProb,WAIC
#'   As in [nimble::nimbleMCMC()]. `mean`, `variance` and `logProb` need a
#'   nimble version that has them.
#' @param model Not supported (a model object cannot be moved to another R
#'   process); give `code`, `constants`, `data` and `inits` instead.
#' @param progressBar Ignored: the progress bars are always on in the
#'   workers, where they go to the monitor.
#' @param ncores Number of worker processes. Default: one per chain, at most
#'   the number of logical CPU cores minus one. With more chains than
#'   workers, each worker takes the next chain when it is free.
#' @param configure Optional function(conf) or function(conf, model) run in
#'   every worker after `configureMCMC()` (e.g. to change samplers).
#' @param worker_setup Optional function run in every worker before the
#'   model is built (e.g. `function() source("R/my_functions.R")`).
#' @param export Optional character vector: names of further objects (in
#'   `userEnv`) to send to the workers.
#' @param run_name,log_dir,refresh,stall_minutes,notify,notify_on,open_window,show_notes,max_messages
#'   For the monitor, as in [monitored_cluster()]. `show_notes = TRUE`
#'   shows nimble's `[Note]` lines in the monitor (off by default; nimble's
#'   warnings are always shown); `max_messages` (default 30) limits how many
#'   messages it shows.
#' @param userEnv Where the model's other objects are looked up (as in
#'   `nimbleMCMC()`).
#' @param ... Further arguments for [nimble::configureMCMC()] (e.g.
#'   `monitors2`, `thin2`, `useConjugacy`).
#' @return As [nimble::nimbleMCMC()]: the samples, or a list with `samples`
#'   (and `samples2`), `summary`, `WAIC` and `derived`, depending on the
#'   arguments.
#' @examples
#' \dontrun{
#' library(nimble)
#' code <- nimbleCode({
#'   mu ~ dnorm(0, sd = 10)
#'   sigma ~ dunif(0, 10)
#'   for (i in 1:N) y[i] ~ dnorm(mu, sd = sigma)
#' })
#' inits <- function() list(mu = rnorm(1), sigma = runif(1, 0.5, 2))
#' samples <- nimbleMCMC_parallel(code, constants = list(N = 50),
#'                                data = list(y = rnorm(50, 2)), inits = inits,
#'                                niter = 20000, nburnin = 5000, nchains = 3,
#'                                setSeed = TRUE, samplesAsCodaMCMC = TRUE,
#'                                run_name = "normal_model")
#' }
#' @export
nimbleMCMC_parallel <- function(code, constants = list(), data = list(), inits,
                                dimensions = list(), model, monitors, thin = 1,
                                niter = 10000, nburnin = 0, nchains = 1, check = TRUE,
                                setSeed = FALSE, progressBar = TRUE, samples = TRUE,
                                samplesAsCodaMCMC = FALSE, summary = FALSE, mean = FALSE,
                                variance = FALSE, logProb = FALSE, WAIC = FALSE,
                                ncores = NULL, configure = NULL, worker_setup = NULL,
                                export = NULL, run_name = NULL, log_dir = NULL, refresh = 30,
                                stall_minutes = 60, notify = NULL,
                                notify_on = c("error", "stopped", "stalled", "done"),
                                show_notes = FALSE, max_messages = 30,
                                open_window = TRUE, userEnv = parent.frame(), ...) {
  # nimble is optional for this package: stop with a clear message if it is
  # missing (requirements.R)
  need_package("nimble", "nimbleMCMC_parallel()", compiler_note)
  # --- the same checks as nimbleMCMC() / runMCMC(), before anything starts
  if (!missing(model) || (!missing(code) && inherits(code, "modelBaseClass"))) {
    stop("nimbleMCMC_parallel() cannot use a model object (it cannot be moved to the worker ",
         "processes). Give code, constants, data and inits instead.", call. = FALSE)
  }
  if (missing(code)) stop("must provide the code argument", call. = FALSE)
  if (!samples && !summary && !WAIC) {
    stop("no output specified, use samples = TRUE, summary = TRUE, or WAIC = TRUE", call. = FALSE)
  }
  if (!is.numeric(nchains) || length(nchains) != 1 || is.na(nchains) || nchains < 1 ||
      nchains != floor(nchains)) {
    stop("nchains must be a whole number > 0", call. = FALSE)
  }
  if (!missing(inits)) {
    if (!is.function(inits) && !is.list(inits)) {
      stop("inits must be a function, a list of initial values, or a list (of length nchains) of lists of initial values", call. = FALSE)
    }
    if (is.list(inits) && length(inits) > 0 && is.list(inits[[1]]) && length(inits) != nchains) {
      stop("inits must be a function, a list of initial values, or a list (of length nchains) of lists of initial values", call. = FALSE)
    }
  }
  if (is.numeric(setSeed) && length(setSeed) != nchains) {
    stop("setSeed argument has different length from nchains.", call. = FALSE)
  }
  if (!is.null(configure) && !is.function(configure)) stop("configure must be a function(conf)", call. = FALSE)
  if (!is.null(worker_setup) && !is.function(worker_setup)) stop("worker_setup must be a function()", call. = FALSE)
  if (!is.null(export) && !is.character(export)) stop("export must be a character vector of names", call. = FALSE)
  check_timing(refresh, stall_minutes)
  check_notify(notify, notify_on)
  check_message_settings(show_notes, max_messages)
  # conf_args: the arguments in ... (for configureMCMC())
  conf_args <- list(...)
  if (length(conf_args) && (is.null(names(conf_args)) || any(!nzchar(names(conf_args))))) {
    stop("arguments in ... (for configureMCMC) must be named", call. = FALSE)
  }

  # ncores: number of workers; seeds: the seed of each chain (NULL: none);
  # inits_given: the user gave initial values
  ncores <- choose_ncores(ncores, nchains)
  seeds <- chain_seeds(setSeed, nchains)
  inits_given <- !missing(inits)

  # --- what the workers need from this session (found: values, nimble_fns,
  # packages, unreadable; see collect_worker_objects())
  found <- collect_worker_objects(code, list(if (inits_given && is.function(inits)) inits, configure,
                                              worker_setup),
                                  env = userEnv, skip = c(names(constants), names(data)),
                                  export = export %||% character(0))
  if (length(found$unreadable)) {
    stop("Could not read the definition of the nimbleFunction(s) ",
         paste(found$unreadable, collapse = ", "), ", so they cannot be defined in the workers ",
         "automatically. Define them there with worker_setup, e.g. ",
         "worker_setup = function() source(\"file with their definitions.R\")", call. = FALSE)
  }

  # shared: everything a worker needs, sent with each chain (see
  # nimble_worker_job()): the model's parts, the MCMC settings, the user's
  # functions and objects, and the helpers the workers run (they have no
  # copy of this package): rebuilding nimbleFunctions, compiling, the
  # initial values of a chain
  shared <- list(
    code = code, constants = constants, data = data, dimensions = dimensions, check = check,
    inits = if (inits_given) inits else NULL, inits_given = inits_given,
    monitors = if (!missing(monitors)) monitors else NULL, thin = thin,
    niter = niter, nburnin = nburnin, seeds = seeds,
    derived_args = Filter(isTRUE, list(mean = mean, variance = variance, logProb = logProb)),
    conf_args = conf_args, configure = configure, worker_setup = worker_setup,
    values = found$values, nimble_fns = found$nimble_fns, packages = found$packages,
    rebuild = portable_fun(rebuild_nimble_functions), check_waic = isTRUE(WAIC),
    compile = portable_fun(nimble_worker_compile), chain_inits = portable_fun(chain_inits))
  # (the user's own functions are sent as they are: one defined in the global
  # environment finds the objects above in the worker's global environment)

  # cl: the monitored cluster; one bar per chain
  cl <- monitored_cluster(ncores, log_dir = log_dir, engine = "nimble", run_name = run_name,
                          refresh = refresh, stall_minutes = stall_minutes, bars_total = nchains,
                          notify = notify, notify_on = notify_on, show_notes = show_notes,
                          max_messages = max_messages, open_window = open_window)
  # log_dir: the run's log folder; run_info: its settings, with the workers'
  # process ids and program name (to stop them after Esc or an error)
  log_dir <- attr(cl, "log_dir")
  run_info <- tryCatch(read_run_info(log_dir), error = function(e) list())
  message("parallelobserver: ", nchains, " chain", if (nchains > 1) "s", " on ", ncores,
          " worker", if (ncores > 1) "s",
          if (nchains > ncores) " (each worker takes the next chain when it is free)")

  # finished: the run got through; otherwise (Esc, error) the workers are
  # stopped on the way out, so they do not keep sampling
  finished <- FALSE
  on.exit(if (!finished) stop_workers(run_info$worker_pids, run_info$worker_name), add = TRUE)
  # res: list(chains = each chain's result, waic = WAIC or NULL);
  # out: the chains' results; all_samples: all chains' samples in one
  # matrix (for WAIC). clusterApplyLB() hands out one chain at a time to
  # whichever worker is free (load balancing); worker 1 always gets a chain
  # first, so it has the compiled model for WAIC.
  res <- tryCatch(
    run_with_monitor(cl, {
      out <- parallel::clusterApplyLB(cl, seq_len(nchains), portable_fun(nimble_worker_job),
                                      shared = shared)
      waic <- NULL
      if (WAIC) {
        all_samples <- do.call(rbind, combine_chain_results(out, nchains)$samples)
        waic <- parallel::clusterCall(cl[1], portable_fun(nimble_worker_waic), all_samples)[[1]]
      }
      list(chains = out, waic = waic)
    }),
    error = function(e) stop(explain_worker_error(conditionMessage(e)), call. = FALSE))
  finished <- TRUE

  assemble_nimble_result(combine_chain_results(res$chains, nchains), nchains = nchains,
                         samples = samples, samplesAsCodaMCMC = samplesAsCodaMCMC,
                         summary = summary, waic = res$waic, WAIC = WAIC)
}

# --- helpers (main session) ----------------------------------------------------

# How many workers: ncores as given, or (NULL) the number of logical CPU
# cores minus one; never more than there are chains. Returns a whole number.
choose_ncores <- function(ncores, nchains) {
  if (is.null(ncores)) {
    # cores: logical CPU cores of this computer (2 if unknown)
    cores <- tryCatch(parallel::detectCores(), error = function(e) NA)
    if (is.na(cores)) cores <- 2
    ncores <- max(1, cores - 1)
  }
  if (!is.numeric(ncores) || length(ncores) != 1 || is.na(ncores) || ncores < 1) {
    stop("ncores must be a number >= 1", call. = FALSE)
  }
  as.integer(min(floor(ncores), nchains))
}

# The seed of each chain, as runMCMC() sets it: TRUE = the chain number,
# numbers = one per chain, FALSE = none (NULL).
chain_seeds <- function(setSeed, nchains) {
  if (is.numeric(setSeed)) return(as.numeric(setSeed))
  if (isTRUE(setSeed)) return(as.numeric(seq_len(nchains)))
  NULL
}

# Put the chains back in chain order.
# out: the chains' results (nimble_worker_job()), each with its chain
# number; nchains: number of chains. Returns list(samples, samples2,
# derived), each a list with one element per chain (named chain1, ...)
# or NULL when the workers returned none.
combine_chain_results <- function(out, nchains) {
  # pick(field): that field of all workers, in chain order; x: the result
  pick <- function(field) {
    if (all(vapply(out, function(o) is.null(o[[field]]), logical(1)))) return(NULL)
    x <- vector("list", nchains)
    for (o in out) x[o$chains] <- o[[field]]
    names(x) <- paste0("chain", seq_len(nchains))
    x
  }
  list(samples = pick("samples"), samples2 = pick("samples2"), derived = pick("derived"))
}

# The result in the form runMCMC() gives it (see nimble's runMCMC(); the
# variable names follow nimble's code there).
# chains: combine_chain_results(); the other arguments as in
# nimbleMCMC_parallel(); waic: the WAIC result or NULL.
assemble_nimble_result <- function(chains, nchains, samples, samplesAsCodaMCMC, summary, waic, WAIC) {
  # samplesList, samplesList2: the samples of monitors and monitors2 (one
  # matrix per chain); derived: the derived quantities (mean, ...);
  # hasMonitors2: there are samples of monitors2
  samplesList <- chains$samples
  samplesList2 <- chains$samples2
  derived <- chains$derived
  hasMonitors2 <- !is.null(samplesList2)
  if (samplesAsCodaMCMC) {
    samplesList <- coda::as.mcmc.list(lapply(samplesList, coda::as.mcmc))
    if (hasMonitors2) samplesList2 <- coda::as.mcmc.list(lapply(samplesList2, coda::as.mcmc))
  }
  # one chain: without the list around it
  if (nchains == 1) {
    samplesList <- samplesList[[1]]
    if (hasMonitors2) samplesList2 <- samplesList2[[1]]
    if (!is.null(derived)) derived <- derived[[1]]
  }
  # retList: the result list
  retList <- list()
  if (samples) {
    retList$samples <- samplesList
    if (hasMonitors2) retList$samples2 <- samplesList2
  }
  if (summary) {
    # sumfun: nimble's summary of one matrix of samples; s: the summary (per
    # chain and of all chains together); mats, mats2: the chains as
    # matrices; s2: the summary of monitors2
    sumfun <- nimble::samplesSummary
    if (nchains == 1) {
      s <- sumfun(as.matrix(samplesList))
      if (hasMonitors2) s <- rbind(s, sumfun(as.matrix(samplesList2)))
    } else {
      mats <- lapply(chains$samples, as.matrix)
      s <- lapply(mats, sumfun)
      names(s) <- paste0("chain", seq_len(nchains))
      s$all.chains <- sumfun(do.call(rbind, mats))
      if (hasMonitors2) {
        mats2 <- lapply(chains$samples2, as.matrix)
        s2 <- lapply(mats2, sumfun)
        s2$all.chains <- sumfun(do.call(rbind, mats2))
        s <- mapply(rbind, s, s2, SIMPLIFY = FALSE)
      }
    }
    retList$summary <- s
  }
  if (WAIC) retList$WAIC <- waic
  if (!is.null(derived)) retList$derived <- derived
  # only one part: that part itself, without the list (as runMCMC())
  if (length(retList) == 1) retList <- retList[[1]]
  retList
}

# Stop the worker processes of this run (after Esc / Stop or an error):
# otherwise they would keep sampling until their chains are done. Only
# processes that are still the run's workers: the same process id AND the
# program name recorded when the workers started (process ids get reused,
# so a process with only the same id may be an unrelated program). Without
# a recorded name nothing is stopped.
# pids: the workers' process ids; name: their program name from
# run_info.dcf (e.g. "Rscript.exe"); table: a process table (process.R),
# read here if not given; kill: the function that stops one process (only
# replaced in tests).
# Returns the process ids that were stopped (invisibly).
stop_workers <- function(pids, name, table = NULL, kill = tools::pskill) {
  pids <- pids[!is.na(pids)]
  if (!length(pids) || is.null(name) || is.na(name) || !nzchar(name)) return(invisible(integer(0)))
  # alive: TRUE where the process still runs and has the recorded name
  alive <- pids_alive(pids, names = rep(name, length(pids)), table = table)
  stopped <- pids[alive %in% TRUE]
  for (p in stopped) try(kill(p), silent = TRUE)
  invisible(stopped)
}

# A clearer error message from the workers, with a hint when something the
# model needs is missing there. msg: the error message. Returns the text.
explain_worker_error <- function(msg) {
  # parLapply's "2 nodes produced errors; first error: ..." -> the error itself
  if (grepl("^[0-9]+ nodes? produced (an )?errors?; first error: ", msg) ||
        grepl("^one node produced an error: ", msg)) {
    msg <- paste0("In the worker processes: ",
                  sub("^([0-9]+ nodes? produced (an )?errors?; first error: |one node produced an error: )", "", msg))
  }
  # hint: added for messages that mean "not found in the worker"
  hint <- NULL
  if (grepl("is not available|could not find function|not a defined class|object '.*' not found|There is no function",
            msg)) {
    hint <- paste0("\nHint: something the model needs is missing in the worker processes. ",
                   "Name objects in export = c(...), or define them with worker_setup = function() ",
                   "{ ... } (e.g. source() your nimbleFunctions, library() a package, ",
                   "registerDistributions()).")
  }
  paste0(msg, hint)
}

# --- runs ON THE WORKERS (sent by clusterApplyLB(); base R and nimble only) ---

# One chain, on whichever worker is free (clusterApplyLB()). On the
# worker's first chain the model is built, configured and compiled; the
# compiled MCMC is kept in the worker (.parallelobserver_nimble in its
# global environment) for its later chains.
# chain: the run's number of this chain; shared: see nimbleMCMC_parallel().
# Returns list(chains, samples, samples2, derived), each of the last three a
# list with this chain's result (or NULL).
nimble_worker_job <- function(chain, shared) {
  s <- shared
  # a line in the log before each chain: the run's number of the chain (the
  # monitor shows it instead of runMCMC()'s own count, see status.R)
  cat("[observer] this worker runs chain ", chain, "\n", sep = "")
  # compiled: the worker's compiled model and MCMC (NULL before its first
  # chain)
  compiled <- get0(".parallelobserver_nimble", envir = globalenv())
  if (is.null(compiled)) {
    compiled <- s$compile(chain, s)
    assign(".parallelobserver_nimble", compiled, envir = globalenv())
  }

  # run_args: the arguments of runMCMC() for this chain (its seed and
  # initial values); r: its result
  run_args <- list(compiled$cmcmc, niter = s$niter, nburnin = s$nburnin, nchains = 1,
                   progressBar = TRUE, samples = TRUE, samplesAsCodaMCMC = FALSE,
                   summary = FALSE, WAIC = FALSE)
  if (!is.null(s$seeds)) run_args$setSeed <- s$seeds[chain]
  if (s$inits_given) run_args$inits <- s$chain_inits(s$inits, chain)
  r <- do.call(nimble::runMCMC, run_args, quote = TRUE)
  # runMCMC returns only the samples when there is nothing else
  if (!is.list(r) || !"samples" %in% names(r)) r <- list(samples = r)
  # wrap(x): x as a list with one chain (NULL stays NULL)
  wrap <- function(x) if (is.null(x)) NULL else list(x)
  list(chains = chain, samples = wrap(r$samples), samples2 = wrap(r$samples2),
       derived = wrap(r$derived))
}

# The initial values of one chain, as runMCMC() picks them: inits is a
# function (returned as it is; runMCMC() calls it after setting the
# chain's seed), one list for all chains, or a list with one list per chain.
# inits: the user's inits; chain: the chain's number. Returns that.
chain_inits <- function(inits, chain) {
  if (!is.function(inits) && length(inits) > 0 && is.list(inits[[1]])) inits[[chain]] else inits
}

# A worker's model and MCMC, built, configured and compiled (on its first
# chain). chain: the number of that chain (the model is built with its
# initial values, as nimbleMCMC() builds it with the first chain's);
# s: shared, see nimbleMCMC_parallel(). Returns list(cmodel, cmcmc).
nimble_worker_compile <- function(chain, s) {
  # what the model needs: nimble, the user's packages, values and
  # nimbleFunctions, then the user's own setup
  suppressPackageStartupMessages(library(nimble))
  for (p in s$packages) suppressPackageStartupMessages(library(p, character.only = TRUE))
  list2env(s$values, envir = globalenv())
  if (length(s$nimble_fns)) {
    rebuild <- s$rebuild
    rebuild(s$nimble_fns)
  }
  if (!is.null(s$worker_setup)) s$worker_setup()

  # model_inits: the chain's initial values (an inits function is called
  # after setting the chain's seed, as runMCMC() does)
  model_inits <- s$chain_inits(s$inits, chain)
  if (s$inits_given && is.function(model_inits)) {
    if (!is.null(s$seeds)) set.seed(s$seeds[chain])
    model_inits <- model_inits()
  }
  # model_args: the arguments of nimbleModel()
  model_args <- list(code = s$code, constants = s$constants, data = s$data,
                     dimensions = s$dimensions, check = s$check, userEnv = globalenv())
  if (s$inits_given) model_args$inits <- model_inits
  # quote = TRUE: the model code must reach nimbleModel() as code, not be
  # evaluated by do.call() (that gave "object 'N' not found")
  model <- do.call(nimble::nimbleModel, model_args, quote = TRUE)

  # conf: the MCMC configuration (configureMCMC() with the user's
  # arguments, then the user's configure function)
  conf_args <- c(list(model, thin = s$thin, print = FALSE), s$derived_args, s$conf_args)
  if (!is.null(s$monitors)) conf_args$monitors <- s$monitors
  conf <- do.call(nimble::configureMCMC, conf_args, quote = TRUE)
  if (!is.null(s$configure)) {
    if (length(formals(s$configure)) >= 2) s$configure(conf, model) else s$configure(conf)
  }
  if (s$check_waic) {
    # WAIC is computed afterwards from the saved samples: every stochastic
    # node the data depend on must be monitored. Check now, not after hours.
    # data_nodes: the data; parents: the stochastic nodes they depend on;
    # monitored: the monitored nodes; missing_nodes: parents not monitored
    data_nodes <- model$getNodeNames(dataOnly = TRUE)
    parents <- model$getParents(data_nodes, stochOnly = TRUE)
    parents <- setdiff(parents, data_nodes)
    monitored <- model$expandNodeNames(conf$getMonitors(), returnScalarComponents = TRUE)
    missing_nodes <- setdiff(model$expandNodeNames(parents, returnScalarComponents = TRUE), monitored)
    if (length(missing_nodes)) {
      stop("WAIC = TRUE needs all stochastic nodes that the data depend on in 'monitors'. ",
           "Missing: ", paste(utils::head(missing_nodes, 20), collapse = ", "),
           if (length(missing_nodes) > 20) ", ...", call. = FALSE)
    }
  }
  # mcmc: the MCMC; cmodel, cmcmc: model and MCMC compiled to C++
  mcmc <- nimble::buildMCMC(conf)
  cmodel <- nimble::compileNimble(model)
  cmcmc <- nimble::compileNimble(mcmc, project = model)
  list(cmodel = cmodel, cmcmc = cmcmc)
}

# WAIC from all chains' samples, on a worker that has the compiled model.
# all_samples: one matrix with the samples of all chains.
nimble_worker_waic <- function(all_samples) {
  nimble::calculateWAIC(all_samples, get(".parallelobserver_nimble", envir = globalenv())$cmodel)
}
