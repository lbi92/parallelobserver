# =============================================================================
# monitored_run.R - monitor samplers that start their own workers
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# rstan, jagsUI and R2jags make their own cluster when they run chains in
# parallel, so monitored_cluster() cannot be used there. monitored_run()
# wraps such a call: while it runs, every worker that parallel::makeCluster()
# starts first runs a small setup (worker_setup.R) that gives it a log file.
#
# What is inside:
#   monitored_run()                 wrap a sampler call (exported)
#   parallel_default_options()      parallel's defaults for makeCluster()
#   parallel_cluster_option()       one of those defaults
#   set_parallel_cluster_option()   change one, with a way to undo it
# =============================================================================

#' Monitor a sampler that starts its own parallel workers (rstan, jagsUI, R2jags)
#'
#' Some packages make their own cluster when they run chains in parallel:
#' `rstan::sampling(..., cores = 4)` / `rstan::stan(...)` and
#' `jagsUI::jags(..., parallel = TRUE)`, `R2jags::jags.parallel()`. Wrap that call (or a whole block of
#' code) in `monitored_run()`; nothing else changes:
#'
#' ```r
#' fit <- monitored_run(sampling(model, data = d, chains = 4, cores = 4),
#'                      engine = "stan", run_name = "model1")
#' out <- monitored_run(jags(data, inits, params, "model.txt", n.chains = 3,
#'                           n.iter = 5000, parallel = TRUE),
#'                      engine = "jags")
#' ```
#'
#' While the code runs, every worker process that is started with
#' `parallel::makeCluster()` gets its own log (`worker_1.log`, ... in the
#' order the workers start) and the monitor window shows its progress. For
#' JAGS the text progress bar of rjags is switched on in these workers (only
#' there; jagsUI switches it off for parallel chains). The result of the
#' code is returned unchanged; errors and Esc / Stop work as usual and are
#' recorded for the monitor.
#'
#' Notes:
#' * Only workers started by `parallel::makeCluster()` / `makePSOCKcluster()`
#'   while the code runs are monitored (that is how rstan and jagsUI start
#'   them). Chains run in the main R session (e.g. `cores = 1`) are not.
#' * rstan: progress comes from its iteration lines, so keep `refresh`
#'   above 0 (the default prints every 10%).
#' * Without `bars_total` the window shows each worker's current bar. With
#'   it (rstan: the number of chains; jagsUI: the number of chains, times 2
#'   if `n.burnin > 0`) it also shows overall progress and time left, also
#'   when there are more chains than cores.
#' * Requirements: the sampler's R package must be installed (`rstan` for
#'   `engine = "stan"`; `rjags` for `"jags"`, which also needs the JAGS
#'   program). If it is missing, `monitored_run()` stops before anything
#'   starts and says how to install it.
#'
#' @param expr The code that runs the sampler.
#' @param engine `"stan"` (rstan) or `"jags"` (jagsUI, R2jags, rjags); `"nimble"`
#'   also works for nimble code run in clusters made by other packages.
#' @inheritParams monitored_cluster
#' @return The value of `expr`.
#' @examples
#' \dontrun{
#' # rstan, 4 chains on 4 cores: one bar per chain
#' fit <- monitored_run(rstan::sampling(model, data = d, chains = 4, cores = 4),
#'                      engine = "stan", run_name = "model1", bars_total = 4)
#' # jagsUI, 3 chains with burn-in: two bars per chain
#' out <- monitored_run(jagsUI::jags(data, inits, params, "model.txt", n.chains = 3,
#'                                   n.iter = 5000, n.burnin = 1000, parallel = TRUE),
#'                      engine = "jags", bars_total = 6)
#' }
#' @export
monitored_run <- function(expr, engine, log_dir = NULL, run_name = NULL,
                          refresh = 30, stall_minutes = 60,
                          bars_total = NA, bars_per_worker = NA,
                          notify = NULL,
                          notify_on = c("error", "stopped", "stalled", "done"),
                          show_notes = FALSE, max_messages = 30,
                          open_window = TRUE) {
  # check the settings before anything is started
  get_reader(engine)  # fail early on an unknown engine
  # the sampler's R package must be there (rstan for "stan", rjags for
  # "jags", nimble for "nimble"); else a clear message (requirements.R).
  # need: list(pkg, note), NULL for an engine added with register_reader()
  need <- engine_package(engine)
  if (!is.null(need)) need_package(need$pkg, sprintf("monitored_run(engine = \"%s\")", engine), need$note)
  check_timing(refresh, stall_minutes)
  check_bar_counts(bars_per_worker, bars_total)
  check_message_settings(show_notes, max_messages)
  warn_if_outdated()
  if (is.null(run_name)) run_name <- default_run_name()
  log_dir <- prepare_log_dir(log_dir, run_name)
  # slots/: where the workers claim their numbers (worker 1, 2, ... in the
  # order they start); setup_file: the setup each new worker runs. It is R
  # code the workers run, so it is kept in this session's own temporary
  # folder (not in the log folder, which may be shared) and deleted at the
  # end.
  dir.create(file.path(log_dir, "slots"), showWarnings = FALSE)
  setup_file <- tempfile("parallelobserver_worker_setup_", fileext = ".rds")
  saveRDS(make_engine_worker_setup(log_dir, engine), setup_file)
  on.exit(unlink(setup_file), add = TRUE)

  # info: the run's settings; the workers are not known yet (they start
  # with the sampler), so the monitor counts their logs (dynamic_workers)
  info <- new_run_info(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                       bars_total, notify_on, show_notes = show_notes, max_messages = max_messages)
  info$dynamic_workers <- "TRUE"
  start_monitor(info, notify, open_window)

  # Workers made while `expr` runs first run the setup (see worker_setup.R).
  # parallel's default cluster options are restored afterwards in every case.
  # restore(): puts the old option back
  restore <- set_parallel_cluster_option(
    "rscript_args", c(parallel_cluster_option("rscript_args"), engine_rscript_args(setup_file)))
  on.exit(restore(), add = TRUE)
  message("parallelobserver: monitoring the workers started by this code; logs in ", log_dir)

  # result: the value of the user's code. An error is recorded for the
  # monitor and passed on; Esc / Stop is recorded and carries on as usual
  result <- tryCatch(
    withCallingHandlers(expr, interrupt = function(i) {
      write_marker(log_dir, "interrupted", "stopped by the user (Esc / Stop button)")
    }),
    error = function(e) {
      write_marker(log_dir, "error", conditionMessage(e))
      stop(e)
    })
  # the code ended normally: record "done" (unless already recorded)
  if (!any(file.exists(marker_file(log_dir, c("done", "error", "interrupted"))))) {
    write_marker(log_dir, "done", "finished")
  }
  if (!length(list.files(log_dir, pattern = "^worker_[0-9]+\\.log$"))) {
    message("parallelobserver: no parallel workers were started by this code ",
            "(e.g. cores = 1 or parallel = FALSE), so there was nothing to monitor.")
  }
  result
}

# parallel keeps the defaults for makeCluster() in an environment
# (defaultClusterOptions; its setter setDefaultClusterOptions() is not
# exported). Returns that environment.
parallel_default_options <- function() {
  get("defaultClusterOptions", envir = asNamespace("parallel"))
}

# Current default of one of parallel's cluster options (NULL if not set).
# name: the option, e.g. "rscript_args".
parallel_cluster_option <- function(name) {
  # opts: parallel's defaults
  opts <- parallel_default_options()
  if (exists(name, envir = opts, inherits = FALSE)) get(name, envir = opts) else NULL
}

# Set a default cluster option; returns a function that puts back exactly
# what was there before. name: the option; value: its new value.
set_parallel_cluster_option <- function(name, value) {
  # opts: parallel's defaults; had: the option was set before; old: its
  # value then
  opts <- parallel_default_options()
  had <- exists(name, envir = opts, inherits = FALSE)
  old <- if (had) get(name, envir = opts) else NULL
  assign(name, value, envir = opts)
  function() {
    if (had) assign(name, old, envir = opts)
    else if (exists(name, envir = opts, inherits = FALSE)) rm(list = name, envir = opts)
    invisible(NULL)
  }
}
