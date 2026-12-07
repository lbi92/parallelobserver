#' Start a cluster whose progress is shown live in a separate window
#'
#' Drop-in replacement for `parallel::makeCluster()`. It starts the workers,
#' gives each worker its own log file, opens the monitor window (without
#' waiting for it) and returns the cluster, so the rest of your code stays
#' as it is.
#'
#' @param n Number of workers (any number).
#' @param log_dir Folder for the logs. Default: `monitor_logs/<run_name>` in
#'   the working directory.
#' @param engine Which sampler prints the progress: `"nimble"` for now.
#' @param run_name Name shown in the window. Default: date and time.
#' @param refresh Seconds between monitor updates.
#' @param stall_minutes Warn when no progress has been seen for this long.
#' @param bars_per_worker Optional. How many progress bars each worker will
#'   print in total (e.g. 3 if every worker runs `mcmc$run()` three times in
#'   chunks). With it the monitor can show overall progress and time left;
#'   without it, it shows the current bar.
#' @param notify Optional function called by the monitor when something
#'   happens (see [notify_popup()]). `NULL` (default) = no notifications.
#' @param notify_on Which events trigger `notify`.
#' @param open_window `FALSE` to start no window (use `attach_monitor()` or
#'   `run_status()` later).
#' @param ... Passed on to `parallel::makeCluster()` (e.g. `outfile`).
#' @return The cluster object (class `observed_cluster` added).
#' @export
monitored_cluster <- function(n, log_dir = NULL, engine = "nimble", run_name = NULL,
                              refresh = 30, stall_minutes = 60,
                              bars_per_worker = NA,
                              notify = NULL,
                              notify_on = c("error", "stopped", "stalled", "done"),
                              open_window = TRUE, ...) {
  get_reader(engine)  # fail early on an unknown engine
  outdated <- outdated_code_message()
  if (!is.null(outdated)) warning(outdated, call. = FALSE, immediate. = TRUE)
  if (is.null(run_name)) run_name <- format(Sys.time(), "%Y%m%d_%H%M%S")
  if (is.null(log_dir)) log_dir <- file.path(getwd(), "monitor_logs", run_name)
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log_dir <- normalizePath(log_dir, winslash = "/")
  # a log folder from an earlier run would confuse the monitor
  old <- list.files(log_dir, pattern = "^(worker_[0-9]+\\.log|done|error|interrupted|run_info\\.dcf|monitor_state\\.rds|status\\.txt|notify\\.rds)$",
                    full.names = TRUE)
  if (length(old)) {
    stop("The log folder already contains files from another run: ", log_dir,
         "\nUse a new run_name / log_dir, or delete those files first.", call. = FALSE)
  }

  split <- TRUE  # keep the user's own outfile (if any) working

  cl <- parallel::makeCluster(n, ...)
  # From here on, nothing may break the user's run: problems with the
  # monitor only give warnings.
  pids <- tryCatch({
    logs <- vapply(seq_along(cl), function(k) worker_log_file(log_dir, k), character(1))
    # (argument names must not clash with clusterApply's own: x, fun)
    unlist(parallel::clusterApply(cl, seq_along(cl), function(k, log_files, use_split, opener) {
      opener(k, log_files[k], use_split)
    }, log_files = logs, use_split = split, opener = worker_open_log_portable()))
  }, error = function(e) {
    warning("parallelobserver: could not set up worker logs: ", conditionMessage(e), call. = FALSE)
    integer(0)
  })

  register_sendData_method()
  for (k in seq_along(cl)) class(cl[[k]]) <- unique(c("observer_node", class(cl[[k]])))
  class(cl) <- unique(c("observed_cluster", class(cl)))
  attr(cl, "log_dir") <- log_dir

  tab <- process_table(pids = c(Sys.getpid(), pids))
  info <- list(
    run_name = run_name, engine = engine, log_dir = log_dir,
    n_workers = length(cl), start_time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    main_pid = Sys.getpid(), main_name = process_names(Sys.getpid(), tab),
    worker_pids = pids,
    worker_name = if (length(pids)) process_names(pids[1], tab) else "",
    refresh = refresh, stall_minutes = stall_minutes,
    bars_per_worker = bars_per_worker,
    notify_on = paste(notify_on, collapse = " "),
    code_dir = package_code_dir(),
    # version of the code this session runs (see code_version.R)
    code_fingerprint = .code_state$fingerprint %||% "",
    monitor_pid = "",
    # development aid: options(parallelobserver.debug = TRUE) makes the
    # monitor write its cycle timings to monitor_timing.log
    debug = if (isTRUE(getOption("parallelobserver.debug"))) "TRUE" else "FALSE"
  )
  write_run_info(log_dir, info)
  if (!is.null(notify)) {
    if (!is.function(notify)) warning("parallelobserver: 'notify' must be a function; ignored.", call. = FALSE)
    else tryCatch(saveRDS(notify, file.path(log_dir, "notify.rds")),
                  error = function(e) warning("parallelobserver: could not save notify: ",
                                              conditionMessage(e), call. = FALSE))
  }
  if (isTRUE(open_window)) {
    mpid <- tryCatch(launch_monitor(log_dir), error = function(e) {
      warning("parallelobserver: could not open the monitor window: ", conditionMessage(e),
              "\nThe run is not affected. Try attach_monitor(\"", log_dir, "\").", call. = FALSE)
      NA_integer_
    })
    if (!is.na(mpid)) { info$monitor_pid <- mpid; write_run_info(log_dir, info) }
  }
  message("parallelobserver: ", length(cl), " workers, logs in ", log_dir)
  cl
}

# worker_open_log with an environment the worker can use without this
# package installed.
worker_open_log_portable <- function() {
  f <- worker_open_log
  environment(f) <- globalenv()
  f
}

#' @export
stopCluster.observed_cluster <- function(cl = NULL) {
  log_dir <- attr(cl, "log_dir")
  # only the full cluster ends the run (not a subset like cl[1:2])
  if (!is.null(log_dir) && file.exists(run_info_file(log_dir))) {
    n <- tryCatch(read_run_info(log_dir)$n_workers, error = function(e) NA)
    no_marker <- !any(file.exists(marker_file(log_dir, c("done", "error", "interrupted"))))
    if (identical(as.integer(n), length(cl)) && no_marker) {
      # Stopped while chains were still sampling (e.g. after pressing Esc /
      # the Stop button and then calling stopCluster): that is not "done".
      busy <- tryCatch(unfinished_workers(log_dir), error = function(e) integer(0))
      if (length(busy)) {
        write_marker(log_dir, "interrupted", sprintf(
          "cluster stopped while worker %s had not finished", paste(busy, collapse = ", ")))
      } else {
        write_marker(log_dir, "done", "cluster stopped")
      }
    }
  }
  NextMethod()
}

# Workers whose chains have not finished, judged from their logs: a progress
# bar still running, or (with bars_per_worker) fewer bars than expected.
# Workers that never printed a bar (e.g. spare workers) and workers that
# stopped with an error do not count.
unfinished_workers <- function(log_dir) {
  st <- run_status(log_dir, check_processes = FALSE)
  w <- st$workers
  B <- st$info$bars_per_worker
  busy <- w$phase == "sampling"
  if (!is.na(B)) busy <- busy | (w$bar > 0 & w$bars_done < B)
  w$worker[busy & !w$failed]
}

#' Run code and record how it ended
#'
#' Optional. Wrap the code that uses a monitored cluster. If it fails, the
#' error message is written to the log folder and the monitor shows it; the
#' error is then passed on as usual. If you stop it (Esc / the Stop button),
#' the monitor shows "stopped by the user". If `stop_cluster = TRUE` the
#' cluster is stopped at the end in every case.
#'
#' @param cl A cluster from [monitored_cluster()].
#' @param expr Your code.
#' @param stop_cluster Stop the cluster when done (also after an error).
#' @export
run_with_monitor <- function(cl, expr, stop_cluster = TRUE) {
  log_dir <- attr(cl, "log_dir")
  if (is.null(log_dir)) stop("cl must come from monitored_cluster()", call. = FALSE)
  if (stop_cluster) on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  # Errors: tryCatch (not withCallingHandlers), so only errors that really
  # end `expr` count, not ones the code catches itself.
  # Esc / Stop button: an "interrupt" condition. withCallingHandlers only
  # notes it and lets it carry on, so stopping works exactly as before.
  tryCatch(
    withCallingHandlers(expr, interrupt = function(i) {
      write_marker(log_dir, "interrupted", "stopped by the user (Esc / Stop button)")
    }),
    error = function(e) {
      write_marker(log_dir, "error", conditionMessage(e))
      stop(e)
    })
}

# Where the monitor window can find this package's code:
# "" = installed package (library(parallelobserver) works);
# otherwise the source folder (when loaded with pkgload::load_all()).
package_code_dir <- function() {
  path <- tryCatch(getNamespaceInfo(asNamespace("parallelobserver"), "path"),
                   error = function(e) "")
  if (nzchar(path) && dir.exists(file.path(path, "R")) &&
      length(list.files(file.path(path, "R"), pattern = "\\.[Rr]$"))) {
    normalizePath(path, winslash = "/")
  } else ""
}
