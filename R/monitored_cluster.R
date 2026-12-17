# =============================================================================
# monitored_cluster.R - a parallel cluster with a live progress monitor
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# What is inside:
#   monitored_cluster()        drop-in replacement for parallel::makeCluster()
#                              that logs each worker and opens the monitor
#                              (exported)
#   run_with_monitor()         runs your code and records how it ended:
#                              error, stopped with Esc, done (exported)
#   stopCluster.observed_cluster()  stopCluster() of such a cluster also
#                              records the end of the run (exported method)
#   Shared by monitored_cluster() and monitored_run() (monitored_run.R):
#     warn_if_outdated(), default_run_name(), prepare_log_dir(),
#     new_run_info(), start_monitor(), check_timing(), check_notify(),
#     check_message_settings(), check_bar_counts(), portable_fun(),
#     unfinished_workers(), record_end(), package_code_dir()
# =============================================================================

#' Start a cluster whose progress is shown live in a monitor
#'
#' Drop-in replacement for `parallel::makeCluster()`. It starts the workers,
#' gives each worker its own log file, opens the monitor (without waiting
#' for it) and returns the cluster, so the rest of your code stays as it is.
#' Everything a worker prints (progress bars, messages, warnings, errors)
#' goes to its log file; the monitor reads the logs and shows each worker's
#' progress, the time left, and errors and warnings.
#'
#' @param n Number of workers (any number).
#' @param log_dir Folder for the logs. Default: `monitor_logs/<run_name>` in
#'   the working directory. It must not hold the files of an earlier run.
#' @param engine Which sampler prints the progress: `"nimble"`, `"stan"`
#'   (rstan run inside your own cluster code) or `"jags"` (rjags run inside
#'   your own cluster code; its progress bar is switched on in the workers).
#'   For rstan / jagsUI that start their own workers use [monitored_run()].
#' @param run_name Name shown in the monitor. Default: date and time.
#' @param refresh Seconds between monitor updates (at least 1).
#' @param stall_minutes Warn when no progress has been seen for this long
#'   (a number > 0; `Inf`: never warn).
#' @param bars_per_worker Optional. How many progress bars each worker will
#'   print in total (e.g. 3 if every worker runs `mcmc$run()` three times in
#'   chunks). With it the monitor can show overall progress and time left;
#'   without it, it shows the current bar.
#' @param bars_total Optional, instead of `bars_per_worker`: how many
#'   progress bars the whole run prints, however they are spread over the
#'   workers. Use it when there are more chains than workers (the chains are
#'   handed to whichever worker is free). E.g. rstan: the number of chains;
#'   jagsUI: the number of chains, times 2 if there is a burn-in
#'   (`n.burnin > 0`); nimble: chains x chunks per chain.
#' @param notify Optional function called by the monitor when something
#'   happens (see [notify_popup()]). `NULL` (default) = no notifications.
#' @param notify_on Which events trigger `notify`: `"error"`, `"stopped"`,
#'   `"stalled"`, `"done"`.
#' @param show_notes Also show the sampler's notes in the monitor (e.g.
#'   nimble's `[Note]` lines: unused constants, model not fully
#'   initialized, ...). Errors and warnings are always shown. Each message
#'   is shown once, with the workers that printed it.
#' @param max_messages How many messages from the workers the monitor shows
#'   at most (errors first, then warnings, then notes; the newest of each).
#'   All of them are in `status.txt` in the log folder.
#' @param open_window `FALSE` to start no monitor (use `attach_monitor()` or
#'   `run_status()` later). Where the monitor is shown: in RStudio a tab in
#'   the Terminal pane, otherwise its own window; change it with
#'   `options(parallelobserver.window = "rstudio" / "window" / "minimized")`
#'   (default `"auto"`).
#' @param ... Passed on to `parallel::makeCluster()` (e.g. `outfile`).
#' @return The cluster object (class `observed_cluster` added; the log
#'   folder is in `attr(cl, "log_dir")`).
#' @examples
#' \dontrun{
#' library(parallel)
#' cl <- monitored_cluster(3, run_name = "set1")   # opens the monitor
#' res <- parLapply(cl, 1:3, run_chain)            # your code, unchanged
#' stopCluster(cl)                                 # the monitor shows "done"
#'
#' # more chains than workers: each free worker takes the next chain
#' cl <- monitored_cluster(3, bars_total = 6)
#' res <- parLapplyLB(cl, 1:6, run_chain, chunk.size = 1)
#' stopCluster(cl)
#' }
#' @export
monitored_cluster <- function(n, log_dir = NULL, engine = "nimble", run_name = NULL,
                              refresh = 30, stall_minutes = 60,
                              bars_per_worker = NA, bars_total = NA,
                              notify = NULL,
                              notify_on = c("error", "stopped", "stalled", "done"),
                              show_notes = FALSE, max_messages = 30,
                              open_window = TRUE, ...) {
  # check the settings before anything is started
  get_reader(engine)  # fail early on an unknown engine
  check_timing(refresh, stall_minutes)
  check_notify(notify, notify_on)
  check_bar_counts(bars_per_worker, bars_total)
  check_message_settings(show_notes, max_messages)
  warn_if_outdated()
  if (is.null(run_name)) run_name <- default_run_name()
  log_dir <- prepare_log_dir(log_dir, run_name)

  # cl: the workers, started by parallel as usual
  cl <- parallel::makeCluster(n, ...)
  # From here on, nothing may break the user's run: problems with the
  # monitor only give warnings. If the setup below still fails with an
  # error (e.g. run_info.dcf cannot be written), the workers are stopped
  # again, so no processes are left behind. setup_ok: the setup got through
  setup_ok <- FALSE
  on.exit(if (!setup_ok) try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  # pids: the workers' process ids (each worker opens its log and reports
  # its id); logs: the log file of each worker
  pids <- tryCatch({
    logs <- vapply(seq_along(cl), function(k) worker_log_file(log_dir, k), character(1))
    # split = TRUE: a worker's printed output goes to its own log AND on to
    # where it went before (e.g. the user's own outfile of makeCluster());
    # see worker_open_log(), worker_logging.R
    # (argument names must not clash with clusterApply's own: x, fun)
    unlist(parallel::clusterApply(cl, seq_along(cl), function(k, log_files, opener) {
      opener(k, log_files[k], split = TRUE)
    }, log_files = logs, opener = portable_fun(worker_open_log)))
  }, error = function(e) {
    warning("parallelobserver: could not set up worker logs: ", conditionMessage(e), call. = FALSE)
    integer(0)
  })
  if (identical(engine, "jags")) {
    # rjags draws no progress bar in worker processes unless switched on
    tryCatch(parallel::clusterCall(cl, portable_fun(worker_force_jags_bar)),
             error = function(e) warning("parallelobserver: could not switch on the JAGS progress bar: ",
                                         conditionMessage(e), call. = FALSE))
  }

  # mark the cluster as monitored: errors in worker calls are logged
  # (sendData method, worker_logging.R, registered when the package is
  # loaded), and stopCluster() records the end
  for (k in seq_along(cl)) class(cl[[k]]) <- unique(c("observer_node", class(cl[[k]])))
  class(cl) <- unique(c("observed_cluster", class(cl)))
  attr(cl, "log_dir") <- log_dir

  # tab: the main session and the first worker (to know their program
  # names; on Windows each process looked up is one `tasklist` call, so not
  # all workers); info: the run's settings, written to run_info.dcf
  tab <- process_table(pids = c(Sys.getpid(), pids[1]))
  info <- new_run_info(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                       bars_total, notify_on, tab = tab, show_notes = show_notes,
                       max_messages = max_messages)
  info$n_workers <- length(cl)
  info$worker_pids <- pids
  info$worker_name <- if (length(pids)) process_names(pids[1], tab) else ""
  start_monitor(info, notify, open_window)
  setup_ok <- TRUE
  message("parallelobserver: ", length(cl), " workers, logs in ", log_dir)
  cl
}

# --- shared by monitored_cluster() and monitored_run() ----------------------

# Warn (at once, not at the end) when this session runs older package code
# than the files on disk (code_version.R).
warn_if_outdated <- function() {
  # outdated: the warning text, or NULL when all is well
  outdated <- outdated_code_message()
  if (!is.null(outdated)) warning(outdated, call. = FALSE, immediate. = TRUE)
}

# The default run name: date and time, e.g. "20261208_143015".
default_run_name <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

# Create the log folder; refuse one that holds files of an earlier run
# (they would confuse the monitor).
# log_dir: the folder, or NULL for monitor_logs/<run_name> in the working
# directory. Returns the folder's full path.
prepare_log_dir <- function(log_dir, run_name) {
  if (is.null(log_dir)) log_dir <- file.path(getwd(), "monitor_logs", run_name)
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(log_dir)) {
    stop("Could not create the log folder ", log_dir, " (no permission to write there, ",
         "or a character the file system does not allow in run_name / log_dir).", call. = FALSE)
  }
  log_dir <- normalizePath(log_dir, winslash = "/")
  # old: files a run of this package writes, already there
  old <- list.files(log_dir, pattern = paste0(
    "^(worker_[0-9]+\\.log|done|error|interrupted|run_info\\.dcf|monitor_state\\.rds|",
    "status\\.txt|notify\\.rds|reader\\.rds|slots|",
    "monitor\\.command|monitor_problem\\.txt|monitor_timing\\.log|monitor_running|monitor_ended)$"),
    full.names = TRUE)
  if (length(old)) {
    stop("The log folder already contains files from another run: ", log_dir,
         "\nUse a new run_name / log_dir, or delete those files first.", call. = FALSE)
  }
  log_dir
}

# Fields of run_info.dcf that do not depend on how the workers are made.
# The arguments are those of monitored_cluster(); tab: the process table
# (process_table(), to find the main session's process name).
# Returns a named list (written with write_run_info(), run_info.R). The
# worker fields (n_workers, worker_pids, worker_name) are filled in by the
# caller.
new_run_info <- function(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                         bars_total, notify_on, tab = process_table(pids = Sys.getpid()),
                         show_notes = FALSE, max_messages = 30) {
  list(
    run_name = run_name, engine = engine, log_dir = log_dir,
    n_workers = NA, start_time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    # main_pid, main_name: this R session's process (the watchdog checks
    # that it is still there)
    main_pid = Sys.getpid(), main_name = process_names(Sys.getpid(), tab),
    worker_pids = "", worker_name = "",
    # TRUE: workers are started later by the sampler package; the monitor
    # counts their logs (see monitored_run())
    dynamic_workers = "FALSE",
    refresh = refresh, stall_minutes = stall_minutes,
    bars_per_worker = bars_per_worker, bars_total = bars_total,
    notify_on = paste(notify_on, collapse = " "),
    show_notes = if (isTRUE(show_notes)) "TRUE" else "FALSE",
    max_messages = max_messages,
    # code_dir: where the monitor finds this package's code ("" = installed)
    code_dir = package_code_dir(),
    # version of the code this session runs (see code_version.R)
    code_fingerprint = .code_state$fingerprint %||% "",
    # development aid: options(parallelobserver.debug = TRUE) makes the
    # monitor write its cycle timings to monitor_timing.log
    debug = if (isTRUE(getOption("parallelobserver.debug"))) "TRUE" else "FALSE"
  )
}

# Write run_info.dcf (and notify.rds, reader.rds) and open the monitor.
# info: from new_run_info(); notify: the notification function or NULL;
# open_window: FALSE = start no monitor. Returns info (invisibly).
start_monitor <- function(info, notify, open_window) {
  log_dir <- info$log_dir
  write_run_info(log_dir, info)
  if (!is.null(notify)) {
    # the monitor runs in its own process: the function is saved to a file
    # it reads (notify.rds); check_notify() made sure it is a function
    # (it may hold a token, e.g. notify_push(): readable only by the user;
    # Sys.chmod() does nothing on Windows)
    tryCatch({
      saveRDS(notify, file.path(log_dir, "notify.rds"))
      Sys.chmod(file.path(log_dir, "notify.rds"), "0600")
    }, error = function(e) warning("parallelobserver: could not save notify: ",
                                   conditionMessage(e), call. = FALSE))
  }
  # reader: the run's reader
  reader <- get_reader(info$engine)
  if (!is_builtin_reader(info$engine, reader)) {
    # a reader added (or replaced) with register_reader() exists only in
    # this session: saved to a file (reader.rds) so the monitor's process
    # can use it
    tryCatch(saveRDS(reader, file.path(log_dir, "reader.rds")),
             error = function(e) warning("parallelobserver: could not save the reader: ",
                                         conditionMessage(e), call. = FALSE))
  }
  if (isTRUE(open_window)) {
    # (run_info.dcf is not written again after this: the monitor may be
    # reading it already)
    tryCatch(open_monitor(log_dir), error = function(e) {
      warning("parallelobserver: could not open the monitor: ", conditionMessage(e),
              "\nThe run is not affected. Try attach_monitor(\"", log_dir, "\"), or if ",
              "that fails too, attach_monitor(\"", log_dir, "\", new_window = FALSE) ",
              "in another R session.", call. = FALSE)
    })
  }
  invisible(info)
}

# Check refresh (seconds between updates, a number >= 1: a smaller one
# would make the monitor read all logs without a pause and take a whole CPU
# core from the run) and stall_minutes (a number > 0, Inf allowed). Stops
# with a clear message otherwise. Returns TRUE (invisibly).
check_timing <- function(refresh, stall_minutes) {
  if (!is.numeric(refresh) || length(refresh) != 1 || is.na(refresh) || refresh < 1 ||
      !is.finite(refresh)) {
    stop("refresh must be a number of seconds >= 1", call. = FALSE)
  }
  if (!is.numeric(stall_minutes) || length(stall_minutes) != 1 || is.na(stall_minutes) ||
      stall_minutes <= 0) {
    stop("stall_minutes must be a number > 0 (Inf: never warn)", call. = FALSE)
  }
  invisible(TRUE)
}

# Check notify (NULL or a function) and notify_on (some of the event types
# "error", "stopped", "stalled", "done"; a misspelled one would silently
# switch notifications off). Stops with a clear message otherwise. Returns
# TRUE (invisibly).
check_notify <- function(notify, notify_on) {
  if (!is.null(notify) && !is.function(notify)) {
    stop("notify must be NULL or a function(event), e.g. notify_popup()", call. = FALSE)
  }
  # types: the allowed event types
  types <- c("error", "stopped", "stalled", "done")
  if (!is.character(notify_on) || anyNA(notify_on) || !all(notify_on %in% types)) {
    stop("notify_on must be some of ", paste0('"', types, '"', collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}

# Check show_notes (TRUE or FALSE) and max_messages (a number >= 0, Inf
# allowed); stops with a clear message otherwise. Returns TRUE (invisibly).
check_message_settings <- function(show_notes, max_messages) {
  if (!is.logical(show_notes) || length(show_notes) != 1 || is.na(show_notes)) {
    stop("show_notes must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(max_messages) || length(max_messages) != 1 || is.na(max_messages) || max_messages < 0) {
    stop("max_messages must be a number >= 0 (Inf: all)", call. = FALSE)
  }
  invisible(TRUE)
}

# Check bars_per_worker and bars_total: each NA or a whole number >= 1, and
# not both given. Stops with a clear message otherwise. Returns TRUE
# (invisibly).
check_bar_counts <- function(bars_per_worker, bars_total) {
  # ok(x): one value, NA or a whole number >= 1
  ok <- function(x) length(x) == 1 && (is.na(x) || (is.numeric(x) && x >= 1 && x == floor(x)))
  if (!ok(bars_per_worker) || !ok(bars_total)) {
    stop("bars_per_worker and bars_total must be NA or a whole number >= 1", call. = FALSE)
  }
  if (!is.na(bars_per_worker) && !is.na(bars_total)) {
    stop("Give either bars_per_worker or bars_total, not both.", call. = FALSE)
  }
  invisible(TRUE)
}

# A copy of a function that can be sent to a worker without this package:
# its environment becomes the global environment, so sending it does not
# send (or need) this package's namespace. f: a function that uses only
# base R (and its own arguments).
portable_fun <- function(f) {
  environment(f) <- globalenv()
  f
}

#' Stop a monitored cluster and record the end of the run
#'
#' `parallel::stopCluster()` on a cluster from [monitored_cluster()] also
#' tells the monitor how the run ended: "done" when all chains had
#' finished, "interrupted" when a chain was still running (e.g. after Esc
#' and then `stopCluster()`). Then the workers are stopped as usual.
#'
#' @param cl A cluster from [monitored_cluster()].
#' @export
stopCluster.observed_cluster <- function(cl = NULL) {
  # log_dir: the run's log folder
  log_dir <- attr(cl, "log_dir")
  # only the full cluster ends the run (not a subset like cl[1:2])
  if (!is.null(log_dir) && file.exists(run_info_file(log_dir))) {
    # n: the run's number of workers; no_marker: the end is not recorded yet
    n <- tryCatch(read_run_info(log_dir)$n_workers, error = function(e) NA)
    no_marker <- !any(file.exists(marker_file(log_dir, c("done", "error", "interrupted"))))
    if (identical(as.integer(n), length(cl)) && no_marker) {
      # Stopped while chains were still sampling (e.g. after pressing Esc /
      # the Stop button and then calling stopCluster): that is not "done".
      # busy: workers whose chains have not finished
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
# log_dir: the run's log folder. Returns the worker numbers.
unfinished_workers <- function(log_dir) {
  # st: the status now; w: one row per worker; B, Tb: bars per worker and
  # bars of the whole run, if known
  st <- run_status(log_dir, check_processes = FALSE)
  w <- st$workers
  B <- st$info$bars_per_worker
  Tb <- st$info$bars_total %||% NA
  # a worker sampling without any bar (nimble prints none for short runs)
  # cannot be judged from its log: not counted as busy
  busy <- w$phase == "sampling" & w$bar > 0
  if (!is.na(Tb)) {
    # bars still missing somewhere: every worker that took part counts
    if (sum(w$bars_done) < Tb) busy <- busy | w$bar > 0
  } else if (!is.na(B)) {
    busy <- busy | (w$bar > 0 & w$bars_done < B)
  }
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
#' @return The value of `expr`.
#' @examples
#' \dontrun{
#' cl <- monitored_cluster(3, run_name = "set1")
#' res <- run_with_monitor(cl, parallel::parLapply(cl, 1:3, run_chain))
#' }
#' @export
run_with_monitor <- function(cl, expr, stop_cluster = TRUE) {
  # log_dir: where the end of the run is recorded
  log_dir <- attr(cl, "log_dir")
  if (is.null(log_dir)) stop("cl must come from monitored_cluster()", call. = FALSE)
  if (stop_cluster) on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
  record_end(log_dir, expr)
}

# Run expr and record for the monitor how it ended badly: an error is
# written to the "error" marker and passed on; Esc / the Stop button is
# written to the "interrupted" marker. Used by run_with_monitor() and
# monitored_run().
# Errors: tryCatch (not withCallingHandlers), so only errors that really
# end `expr` count, not ones the code catches itself.
# Esc / Stop button: an "interrupt" condition. withCallingHandlers only
# notes it and lets it carry on, so stopping works exactly as before.
# log_dir: the run's log folder; expr: the code (evaluated here).
# Returns the value of expr.
record_end <- function(log_dir, expr) {
  tryCatch(
    withCallingHandlers(expr, interrupt = function(i) {
      write_marker(log_dir, "interrupted", "stopped by the user (Esc / Stop button)")
    }),
    error = function(e) {
      write_marker(log_dir, "error", conditionMessage(e))
      stop(e)
    })
}

# Where the monitor can find this package's code:
# "" = installed package (library(parallelobserver) works);
# otherwise the source folder (when loaded with pkgload::load_all()).
package_code_dir <- function() {
  # path: the folder this package was loaded from
  path <- tryCatch(getNamespaceInfo(asNamespace("parallelobserver"), "path"),
                   error = function(e) "")
  if (nzchar(path) && dir.exists(file.path(path, "R")) &&
      length(list.files(file.path(path, "R"), pattern = "\\.[Rr]$"))) {
    normalizePath(path, winslash = "/")
  } else ""
}
