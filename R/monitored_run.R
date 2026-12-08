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
#'
#' @param expr The code that runs the sampler.
#' @param engine `"stan"` (rstan) or `"jags"` (jagsUI, R2jags, rjags); `"nimble"`
#'   also works for nimble code run in clusters made by other packages.
#' @inheritParams monitored_cluster
#' @return The value of `expr`.
#' @export
monitored_run <- function(expr, engine, log_dir = NULL, run_name = NULL,
                          refresh = 30, stall_minutes = 60,
                          bars_total = NA, bars_per_worker = NA,
                          notify = NULL,
                          notify_on = c("error", "stopped", "stalled", "done"),
                          show_notes = FALSE, max_messages = 30,
                          open_window = TRUE) {
  get_reader(engine)  # fail early on an unknown engine
  check_bar_counts(bars_per_worker, bars_total)
  check_message_settings(show_notes, max_messages)
  warn_if_outdated()
  if (is.null(run_name)) run_name <- default_run_name()
  log_dir <- prepare_log_dir(log_dir, run_name)
  dir.create(file.path(log_dir, "slots"), showWarnings = FALSE)
  setup_file <- file.path(log_dir, "worker_setup.rds")
  saveRDS(make_engine_worker_setup(log_dir, engine), setup_file)

  info <- new_run_info(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                       bars_total, notify_on, show_notes = show_notes, max_messages = max_messages)
  info$dynamic_workers <- "TRUE"
  start_monitor(info, notify, open_window)

  # Workers made while `expr` runs first run the setup (see worker_setup.R).
  # parallel's default cluster options are restored afterwards in every case.
  restore <- set_parallel_cluster_option(
    "rscript_args", c(parallel_cluster_option("rscript_args"), engine_rscript_args(setup_file)))
  on.exit(restore(), add = TRUE)
  message("parallelobserver: monitoring the workers started by this code; logs in ", log_dir)

  result <- tryCatch(
    withCallingHandlers(expr, interrupt = function(i) {
      write_marker(log_dir, "interrupted", "stopped by the user (Esc / Stop button)")
    }),
    error = function(e) {
      write_marker(log_dir, "error", conditionMessage(e))
      stop(e)
    })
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
# exported).
parallel_default_options <- function() {
  get("defaultClusterOptions", envir = asNamespace("parallel"))
}

# Current default of one of parallel's cluster options (NULL if not set).
parallel_cluster_option <- function(name) {
  opts <- parallel_default_options()
  if (exists(name, envir = opts, inherits = FALSE)) get(name, envir = opts) else NULL
}

# Set a default cluster option; returns a function that puts back exactly
# what was there before.
set_parallel_cluster_option <- function(name, value) {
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
