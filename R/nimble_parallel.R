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
#' and `runMCMC()` for its share of the chains. Each worker compiles the
#' model once and runs its chains one after the other.
#'
#' **Same results as `nimbleMCMC()`.** With `setSeed` (`TRUE` or one number
#' per chain) and initial values for every stochastic node (or `inits` as a
#' function), every chain is exactly the chain `nimbleMCMC()` gives. Nodes
#' without initial values start from wherever the worker's previous chain
#' left them (in `nimbleMCMC()`: the previous chain), so with incomplete
#' initial values the chains start from different, equally valid points.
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
#' **Stopping**: with Esc / the Stop button or after an error, the worker
#' processes are stopped too.
#'
#' Memory: every worker holds the data and the compiled model.
#'
#' @param code,constants,data,inits,dimensions,monitors,thin,niter,nburnin,nchains,check,setSeed,samples,samplesAsCodaMCMC,summary,mean,variance,logProb,WAIC
#'   As in [nimble::nimbleMCMC()]. `mean`, `variance` and `logProb` need a
#'   nimble version that has them.
#' @param model Not supported (a model object cannot be moved to another R
#'   process); give `code`, `constants`, `data` and `inits` instead.
#' @param progressBar Ignored: the progress bars are always on in the
#'   workers, where they go to the monitor.
#' @param ncores Number of worker processes. Default: one per chain, at most
#'   the number of logical CPU cores minus one.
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
  if (!requireNamespace("nimble", quietly = TRUE)) stop("nimbleMCMC_parallel() needs the nimble package", call. = FALSE)
  # --- the same checks as nimbleMCMC() / runMCMC(), before anything starts
  if (!missing(model) || (!missing(code) && inherits(code, "modelBaseClass"))) {
    stop("nimbleMCMC_parallel() cannot use a model object (it cannot be moved to the worker ",
         "processes). Give code, constants, data and inits instead.", call. = FALSE)
  }
  if (missing(code)) stop("must provide the code argument", call. = FALSE)
  if (!samples && !summary && !WAIC) {
    stop("no output specified, use samples = TRUE, summary = TRUE, or WAIC = TRUE", call. = FALSE)
  }
  if (!is.numeric(nchains) || length(nchains) != 1 || nchains < 1 || nchains != floor(nchains)) {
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
  check_message_settings(show_notes, max_messages)
  conf_args <- list(...)
  if (length(conf_args) && (is.null(names(conf_args)) || any(!nzchar(names(conf_args))))) {
    stop("arguments in ... (for configureMCMC) must be named", call. = FALSE)
  }

  ncores <- choose_ncores(ncores, nchains)
  jobs <- split_chains(nchains, ncores)
  seeds <- chain_seeds(setSeed, nchains)
  inits_given <- !missing(inits)

  # --- what the workers need from this session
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

  shared <- list(
    code = code, constants = constants, data = data, dimensions = dimensions, check = check,
    inits = if (inits_given) inits else NULL, inits_given = inits_given,
    monitors = if (!missing(monitors)) monitors else NULL, thin = thin,
    niter = niter, nburnin = nburnin, seeds = seeds,
    derived_args = Filter(isTRUE, list(mean = mean, variance = variance, logProb = logProb)),
    conf_args = conf_args, configure = configure, worker_setup = worker_setup,
    values = found$values, nimble_fns = found$nimble_fns, packages = found$packages,
    rebuild = portable_fun(rebuild_nimble_functions), check_waic = isTRUE(WAIC))
  # (the user's own functions are sent as they are: one defined in the global
  # environment finds the objects above in the worker's global environment)

  cl <- monitored_cluster(length(jobs), log_dir = log_dir, engine = "nimble", run_name = run_name,
                          refresh = refresh, stall_minutes = stall_minutes, bars_total = nchains,
                          notify = notify, notify_on = notify_on, show_notes = show_notes,
                          max_messages = max_messages, open_window = open_window)
  log_dir <- attr(cl, "log_dir")
  worker_pids <- tryCatch(read_run_info(log_dir)$worker_pids, error = function(e) integer(0))
  message("parallelobserver: ", nchains, " chain", if (nchains > 1) "s", " on ", length(jobs),
          " worker", if (length(jobs) > 1) "s", " (",
          paste(vapply(seq_along(jobs), function(w) paste0("worker ", w, ": chain",
                       if (length(jobs[[w]]) > 1) "s", " ", paste(jobs[[w]], collapse = ", ")), ""),
                collapse = "; "), ")")

  finished <- FALSE
  on.exit(if (!finished) stop_workers(worker_pids), add = TRUE)
  res <- tryCatch(
    run_with_monitor(cl, {
      out <- parallel::parLapply(cl, jobs, portable_fun(nimble_worker_job), shared = shared)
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

choose_ncores <- function(ncores, nchains) {
  if (is.null(ncores)) {
    cores <- tryCatch(parallel::detectCores(), error = function(e) NA)
    if (is.na(cores)) cores <- 2
    ncores <- max(1, cores - 1)
  }
  if (!is.numeric(ncores) || length(ncores) != 1 || ncores < 1) stop("ncores must be a number >= 1", call. = FALSE)
  as.integer(min(floor(ncores), nchains))
}

# Chains for each worker: 1..nchains dealt out in turn (worker 1 gets 1,
# 1 + ncores, ...), so the workers get equal shares.
split_chains <- function(nchains, ncores) {
  w <- ((seq_len(nchains) - 1) %% ncores) + 1
  unname(split(seq_len(nchains), w))
}

# The seed of each chain, as runMCMC() sets it: TRUE = the chain number,
# numbers = one per chain, FALSE = none (NULL).
chain_seeds <- function(setSeed, nchains) {
  if (is.numeric(setSeed)) return(as.numeric(setSeed))
  if (isTRUE(setSeed)) return(as.numeric(seq_len(nchains)))
  NULL
}

# Put the workers' chains back in chain order.
combine_chain_results <- function(out, nchains) {
  pick <- function(field) {
    if (all(vapply(out, function(o) is.null(o[[field]]), logical(1)))) return(NULL)
    x <- vector("list", nchains)
    for (o in out) x[o$chains] <- o[[field]]
    names(x) <- paste0("chain", seq_len(nchains))
    x
  }
  list(samples = pick("samples"), samples2 = pick("samples2"), derived = pick("derived"))
}

# The result in the form runMCMC() gives it (see nimble's runMCMC()).
assemble_nimble_result <- function(chains, nchains, samples, samplesAsCodaMCMC, summary, waic, WAIC) {
  samplesList <- chains$samples
  samplesList2 <- chains$samples2
  derived <- chains$derived
  hasMonitors2 <- !is.null(samplesList2)
  if (samplesAsCodaMCMC) {
    samplesList <- coda::as.mcmc.list(lapply(samplesList, coda::as.mcmc))
    if (hasMonitors2) samplesList2 <- coda::as.mcmc.list(lapply(samplesList2, coda::as.mcmc))
  }
  if (nchains == 1) {
    samplesList <- samplesList[[1]]
    if (hasMonitors2) samplesList2 <- samplesList2[[1]]
    if (!is.null(derived)) derived <- derived[[1]]
  }
  retList <- list()
  if (samples) {
    retList$samples <- samplesList
    if (hasMonitors2) retList$samples2 <- samplesList2
  }
  if (summary) {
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
  if (length(retList) == 1) retList <- retList[[1]]
  retList
}

# Stop the worker processes of this run (after Esc / Stop or an error):
# otherwise they would keep sampling until their chains are done. Only
# processes that are still the run's workers (same id and program name).
stop_workers <- function(pids) {
  pids <- pids[!is.na(pids)]
  if (!length(pids)) return(invisible(FALSE))
  names <- process_names(pids)
  alive <- pids_alive(pids, names = names)
  for (p in pids[alive %in% TRUE]) try(tools::pskill(p), silent = TRUE)
  invisible(TRUE)
}

# Add a hint to errors that come from missing objects in the workers.
explain_worker_error <- function(msg) {
  # parLapply's "2 nodes produced errors; first error: ..." -> the error itself
  if (grepl("^[0-9]+ nodes? produced (an )?errors?; first error: ", msg) ||
        grepl("^one node produced an error: ", msg)) {
    msg <- paste0("In the worker processes: ",
                  sub("^([0-9]+ nodes? produced (an )?errors?; first error: |one node produced an error: )", "", msg))
  }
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

# --- runs ON THE WORKERS (sent by parLapply; base R and nimble only) -----------

# One worker: build and compile the model once, run its chains.
nimble_worker_job <- function(chains, shared) {
  s <- shared
  cat("[observer] this worker runs chain", if (length(chains) > 1) "s", " ",
      paste(chains, collapse = ", "), "\n", sep = "")
  suppressPackageStartupMessages(library(nimble))
  for (p in s$packages) suppressPackageStartupMessages(library(p, character.only = TRUE))
  list2env(s$values, envir = globalenv())
  if (length(s$nimble_fns)) {
    rebuild <- s$rebuild
    rebuild(s$nimble_fns)
  }
  if (!is.null(s$worker_setup)) s$worker_setup()

  # the model, built with the initial values of this worker's first chain
  # (as nimbleMCMC() does with the first chain's)
  first <- chains[1]
  model_inits <- NULL
  if (s$inits_given) {
    if (is.function(s$inits)) {
      if (!is.null(s$seeds)) set.seed(s$seeds[first])
      model_inits <- s$inits()
    } else if (length(s$inits) > 0 && is.list(s$inits[[1]])) {
      model_inits <- s$inits[[first]]
    } else model_inits <- s$inits
  }
  model_args <- list(code = s$code, constants = s$constants, data = s$data,
                     dimensions = s$dimensions, check = s$check, userEnv = globalenv())
  if (s$inits_given) model_args$inits <- model_inits
  # quote = TRUE: the model code must reach nimbleModel() as code, not be
  # evaluated by do.call() (that gave "object 'N' not found")
  model <- do.call(nimble::nimbleModel, model_args, quote = TRUE)

  conf_args <- c(list(model, thin = s$thin, print = FALSE), s$derived_args, s$conf_args)
  if (!is.null(s$monitors)) conf_args$monitors <- s$monitors
  conf <- do.call(nimble::configureMCMC, conf_args, quote = TRUE)
  if (!is.null(s$configure)) {
    if (length(formals(s$configure)) >= 2) s$configure(conf, model) else s$configure(conf)
  }
  if (s$check_waic) {
    # WAIC is computed afterwards from the saved samples: every stochastic
    # node the data depend on must be monitored. Check now, not after hours.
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
  mcmc <- nimble::buildMCMC(conf)
  cmodel <- nimble::compileNimble(model)
  cmcmc <- nimble::compileNimble(mcmc, project = model)
  assign(".parallelobserver_cmodel", cmodel, envir = globalenv())   # for WAIC

  run_args <- list(cmcmc, niter = s$niter, nburnin = s$nburnin, nchains = length(chains),
                   progressBar = TRUE, samples = TRUE, samplesAsCodaMCMC = FALSE,
                   summary = FALSE, WAIC = FALSE)
  if (!is.null(s$seeds)) run_args$setSeed <- s$seeds[chains]
  if (s$inits_given) {
    run_args$inits <- if (!is.function(s$inits) && length(s$inits) > 0 && is.list(s$inits[[1]]))
      s$inits[chains] else s$inits
  }
  r <- do.call(nimble::runMCMC, run_args, quote = TRUE)
  # runMCMC returns only the samples when there is nothing else; one
  # chain without the list around it
  if (!is.list(r) || !"samples" %in% names(r)) r <- list(samples = r)
  one <- length(chains) == 1
  wrap <- function(x) if (is.null(x)) NULL else if (one) list(x) else unname(x)
  list(chains = chains, samples = wrap(r$samples), samples2 = wrap(r$samples2),
       derived = wrap(r$derived))
}

# WAIC from all chains' samples, on a worker that has the compiled model.
nimble_worker_waic <- function(all_samples) {
  nimble::calculateWAIC(all_samples, get(".parallelobserver_cmodel", envir = globalenv()))
}
