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
#' @param engine Which sampler prints the progress: `"nimble"`, `"stan"`
#'   (rstan run inside your own cluster code) or `"jags"` (rjags run inside
#'   your own cluster code; its progress bar is switched on in the workers).
#'   For rstan / jagsUI that start their own workers use [monitored_run()].
#' @param run_name Name shown in the window. Default: date and time.
#' @param refresh Seconds between monitor updates.
#' @param stall_minutes Warn when no progress has been seen for this long.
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
#' @param notify_on Which events trigger `notify`.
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
#' @return The cluster object (class `observed_cluster` added).
#' @export
monitored_cluster <- function(n, log_dir = NULL, engine = "nimble", run_name = NULL,
                              refresh = 30, stall_minutes = 60,
                              bars_per_worker = NA, bars_total = NA,
                              notify = NULL,
                              notify_on = c("error", "stopped", "stalled", "done"),
                              show_notes = FALSE, max_messages = 30,
                              open_window = TRUE, ...) {
  get_reader(engine)  # fail early on an unknown engine
  check_bar_counts(bars_per_worker, bars_total)
  check_message_settings(show_notes, max_messages)
  warn_if_outdated()
  if (is.null(run_name)) run_name <- default_run_name()
  log_dir <- prepare_log_dir(log_dir, run_name)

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
  if (identical(engine, "jags")) {
    # rjags draws no progress bar in worker processes unless switched on
    tryCatch(parallel::clusterCall(cl, portable_fun(worker_force_jags_bar)),
             error = function(e) warning("parallelobserver: could not switch on the JAGS progress bar: ",
                                         conditionMessage(e), call. = FALSE))
  }

  register_sendData_method()
  for (k in seq_along(cl)) class(cl[[k]]) <- unique(c("observer_node", class(cl[[k]])))
  class(cl) <- unique(c("observed_cluster", class(cl)))
  attr(cl, "log_dir") <- log_dir

  tab <- process_table(pids = c(Sys.getpid(), pids))
  info <- new_run_info(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                       bars_total, notify_on, tab = tab, show_notes = show_notes,
                       max_messages = max_messages)
  info$n_workers <- length(cl)
  info$worker_pids <- pids
  info$worker_name <- if (length(pids)) process_names(pids[1], tab) else ""
  start_monitor(info, notify, open_window)
  message("parallelobserver: ", length(cl), " workers, logs in ", log_dir)
  cl
}

# --- shared by monitored_cluster() and monitored_run() ----------------------

warn_if_outdated <- function() {
  outdated <- outdated_code_message()
  if (!is.null(outdated)) warning(outdated, call. = FALSE, immediate. = TRUE)
}

default_run_name <- function() format(Sys.time(), "%Y%m%d_%H%M%S")

# Create the log folder; refuse one that holds files of an earlier run
# (they would confuse the monitor).
prepare_log_dir <- function(log_dir, run_name) {
  if (is.null(log_dir)) log_dir <- file.path(getwd(), "monitor_logs", run_name)
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log_dir <- normalizePath(log_dir, winslash = "/")
  old <- list.files(log_dir, pattern = paste0(
    "^(worker_[0-9]+\\.log|done|error|interrupted|run_info\\.dcf|monitor_state\\.rds|",
    "status\\.txt|notify\\.rds|worker_setup\\.rds|slots)$"),
    full.names = TRUE)
  if (length(old)) {
    stop("The log folder already contains files from another run: ", log_dir,
         "\nUse a new run_name / log_dir, or delete those files first.", call. = FALSE)
  }
  log_dir
}

# Fields of run_info.dcf that do not depend on how the workers are made.
new_run_info <- function(run_name, engine, log_dir, refresh, stall_minutes, bars_per_worker,
                         bars_total, notify_on, tab = process_table(pids = Sys.getpid()),
                         show_notes = FALSE, max_messages = 30) {
  list(
    run_name = run_name, engine = engine, log_dir = log_dir,
    n_workers = NA, start_time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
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
    code_dir = package_code_dir(),
    # version of the code this session runs (see code_version.R)
    code_fingerprint = .code_state$fingerprint %||% "",
    monitor_pid = "",
    # development aid: options(parallelobserver.debug = TRUE) makes the
    # monitor write its cycle timings to monitor_timing.log
    debug = if (isTRUE(getOption("parallelobserver.debug"))) "TRUE" else "FALSE"
  )
}

# Write run_info.dcf (and notify.rds) and open the monitor window.
start_monitor <- function(info, notify, open_window) {
  log_dir <- info$log_dir
  write_run_info(log_dir, info)
  if (!is.null(notify)) {
    if (!is.function(notify)) warning("parallelobserver: 'notify' must be a function; ignored.", call. = FALSE)
    else tryCatch(saveRDS(notify, file.path(log_dir, "notify.rds")),
                  error = function(e) warning("parallelobserver: could not save notify: ",
                                              conditionMessage(e), call. = FALSE))
  }
  if (isTRUE(open_window)) {
    mpid <- tryCatch(open_monitor(log_dir)$pid, error = function(e) {
      warning("parallelobserver: could not open the monitor: ", conditionMessage(e),
              "\nThe run is not affected. Try attach_monitor(\"", log_dir, "\").", call. = FALSE)
      NA_integer_
    })
    if (!is.na(mpid)) { info$monitor_pid <- mpid; write_run_info(log_dir, info) }
  }
  invisible(info)
}

check_message_settings <- function(show_notes, max_messages) {
  if (!is.logical(show_notes) || length(show_notes) != 1 || is.na(show_notes)) {
    stop("show_notes must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(max_messages) || length(max_messages) != 1 || is.na(max_messages) || max_messages < 0) {
    stop("max_messages must be a number >= 0 (Inf: all)", call. = FALSE)
  }
  invisible(TRUE)
}

check_bar_counts <- function(bars_per_worker, bars_total) {
  ok <- function(x) length(x) == 1 && (is.na(x) || (is.numeric(x) && x >= 1))
  if (!ok(bars_per_worker) || !ok(bars_total)) {
    stop("bars_per_worker and bars_total must be NA or a number >= 1", call. = FALSE)
  }
  if (!is.na(bars_per_worker) && !is.na(bars_total)) {
    stop("Give either bars_per_worker or bars_total, not both.", call. = FALSE)
  }
  invisible(TRUE)
}

# A copy of a function that can be sent to a worker without this package.
portable_fun <- function(f) {
  environment(f) <- globalenv()
  f
}

# worker_open_log with an environment the worker can use without this
# package installed.
worker_open_log_portable <- function() portable_fun(worker_open_log)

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
