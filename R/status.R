# Status of a run: progress per worker, time left, and the watchdog checks.
#
# The logs carry no time stamps for the progress marks, so timing comes from
# watching: the monitor remembers when it first saw each bar and when the
# number of marks last changed ("state", saved in monitor_state.rds so a
# reopened window or another R session can use it).

#' Current status of a monitored run
#'
#' Can be called from any R session (also on a server without a window),
#' e.g. `run_status("monitor_logs/set1")`.
#'
#' @param log_dir The run's log folder.
#' @param state Monitor memory; default: what the monitor window saved.
#' @param now Current time (for testing).
#' @param check_processes Check whether main and worker processes still run.
#' @return An object of class `observer_status`; print it to see the screen.
#' @export
run_status <- function(log_dir, state = NULL, now = Sys.time(), check_processes = TRUE) {
  info <- read_run_info(log_dir)
  if (is.null(state)) {
    f <- file.path(log_dir, "monitor_state.rds")
    state <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  }
  if (is.null(state)) state <- new_state(info)
  reader <- get_reader(info$engine)
  stall_secs <- info$stall_minutes * 60
  B <- info$bars_per_worker

  # Order matters: processes and end markers first, logs last. Then a run
  # that is marked done is always shown with its complete logs.
  main_alive <- NA
  worker_alive <- rep(NA, info$n_workers)
  if (check_processes) {
    tab <- process_table(names = c(info$main_name, info$worker_name),
                         pids = c(if (is.na(info$main_name) || !nzchar(info$main_name %||% "")) info$main_pid,
                                  if (is.na(info$worker_name) || !nzchar(info$worker_name %||% "")) info$worker_pids))
    main_alive <- pids_alive(info$main_pid, info$main_name, tab)
    if (length(info$worker_pids) == info$n_workers) {
      worker_alive <- pids_alive(info$worker_pids, rep(info$worker_name, info$n_workers), tab)
    }
  }
  done <- read_marker(log_dir, "done")
  err <- read_marker(log_dir, "error")
  intr <- read_marker(log_dir, "interrupted")
  if (is.null(done) && is.null(err) && is.null(intr) && isFALSE(main_alive)) {
    # the main session may have written a marker just before ending
    done <- read_marker(log_dir, "done")
    err <- read_marker(log_dir, "error")
    intr <- read_marker(log_dir, "interrupted")
  }

  workers <- vector("list", info$n_workers)
  events <- list()
  for (k in seq_len(info$n_workers)) {
    ws <- state$workers[[k]] %||% new_worker_state()
    text <- read_text(worker_log_file(log_dir, k))
    if (is.null(text)) {
      text <- ws$last_text %||% ""      # could not read now: use last version
    } else {
      size <- nchar(text, type = "bytes")
      if (!identical(size, ws$log_size)) {
        ws$log_size <- size
        ws$log_change_time <- now
      }
      ws$last_text <- text
    }
    ev <- observer_events(text)
    if (nrow(ev)) events[[length(events) + 1]] <- cbind(worker = k, ev)
    parsed <- tryCatch(reader(strip_observer_lines(text)),
                       error = function(e) list(phase = "unknown", bars = empty_bars()))
    bars <- parsed$bars
    nb <- nrow(bars)
    cur <- if (nb) bars[nb, ] else NULL

    # timing memory
    if (nb > ws$n_bars) {
      if (ws$n_bars > 0 && isTRUE(ws$start_exact) && !is.na(ws$bar_start)) {
        ws$bar_durations <- c(ws$bar_durations, as.numeric(difftime(now, ws$bar_start, units = "secs")))
      }
      ws$n_bars <- nb
      ws$bar_start <- now
      # bar seen with 0 marks: its start is known to within one refresh
      ws$start_exact <- !is.null(cur) && cur$marks == 0
      ws$first_obs_time <- now
      ws$first_obs_marks <- if (is.null(cur)) 0L else cur$marks
      ws$last_marks <- ws$first_obs_marks
      ws$last_mark_time <- now
    } else if (!is.null(cur) && cur$marks != ws$last_marks) {
      ws$last_marks <- cur$marks
      ws$last_mark_time <- now
    }
    ws$seen_before <- TRUE

    # progress and time left
    marks <- if (is.null(cur)) 0L else cur$marks
    total <- if (is.null(cur)) NA_integer_ else cur$total
    cur_done <- !is.null(cur) && cur$done
    rate <- NA_real_   # seconds per mark
    if (!is.null(cur) && marks > 0) {
      if (isTRUE(ws$start_exact)) {
        rate <- as.numeric(difftime(ws$last_mark_time, ws$bar_start, units = "secs")) / marks
      } else if (marks > ws$first_obs_marks) {
        rate <- as.numeric(difftime(ws$last_mark_time, ws$first_obs_time, units = "secs")) /
          (marks - ws$first_obs_marks)
      }
    }
    since_mark <- as.numeric(difftime(now, ws$last_mark_time %||% now, units = "secs"))
    left_bar <- if (cur_done) 0 else if (!is.na(rate)) {
      max(0, (total - marks) * rate - since_mark)
    } else if (length(ws$bar_durations) && !is.null(cur)) {
      # new bar, no speed yet: assume it takes as long as the earlier ones
      max(0, mean(ws$bar_durations) - as.numeric(difftime(now, ws$bar_start, units = "secs")))
    } else NA_real_
    n_done <- sum(bars$done)
    if (!is.na(B) && B > 0) {
      frac <- min(1, (n_done + if (!is.null(cur) && !cur_done) marks / total else 0) / B)
      bars_left <- max(0, B - n_done - if (!is.null(cur) && !cur_done) 1 else 0)
      bar_secs <- if (length(ws$bar_durations)) mean(ws$bar_durations) else if (!is.na(rate)) rate * total else NA_real_
      left <- if (frac >= 1) 0 else if (bars_left == 0) left_bar else left_bar + bars_left * bar_secs
    } else {
      frac <- if (is.null(cur)) 0 else marks / total
      left <- left_bar
    }
    # early estimates are rough: few marks seen, and adaptation / burn-in may
    # run at a different speed than the rest
    rough <- !is.na(left) && left > 0 && marks < 3

    # stalled? only while a bar is running or while preparing
    stalled <- FALSE
    if (parsed$phase == "sampling") {
      stalled <- since_mark > stall_secs
    } else if (parsed$phase == "preparing") {
      stalled <- as.numeric(difftime(now, ws$log_change_time %||% now, units = "secs")) > stall_secs
    }

    workers[[k]] <- data.frame(
      worker = k, label = if (is.null(cur)) "" else cur$label, phase = parsed$phase,
      bar = nb, bars_done = n_done, marks = marks, total = total, fraction = frac,
      left_secs = left, rough = rough, stalled = stalled,
      since_mark_secs = since_mark,
      last_log_change = ws$log_change_time %||% as.POSIXct(NA),
      stringsAsFactors = FALSE)
    state$workers[[k]] <- ws
  }
  workers <- do.call(rbind, workers)
  events <- if (length(events)) do.call(rbind, events) else
    data.frame(worker = integer(0), time = character(0), type = character(0), message = character(0))

  workers$alive <- worker_alive
  errors <- events[events$type == "ERROR", , drop = FALSE]
  # a worker with an error that is not sampling any more has stopped because of it
  workers$failed <- workers$worker %in% errors$worker & workers$phase != "sampling" &
    !(workers$phase == "between" & !is.na(B) & workers$bars_done >= B)

  # error wins over interrupted, and both win over done (the cluster is
  # still stopped after an error or after pressing Stop)
  if (!is.null(err)) {
    run_state <- "error"
    state$end_time <- state$end_time %||% err$time
  } else if (!is.null(intr)) {
    run_state <- "interrupted"
    state$end_time <- state$end_time %||% intr$time
  } else if (!is.null(done)) {
    run_state <- "done"
    state$end_time <- state$end_time %||% done$time
  } else if (isFALSE(main_alive)) {
    run_state <- "stopped"
    state$end_time <- state$end_time %||% now
  } else {
    run_state <- "running"
  }

  all_finished <- !is.na(B) && all(workers$bars_done >= B)
  overall <- mean(workers$fraction)
  running <- run_state == "running"
  left_all <- if (running && !all_finished && all(!is.na(workers$left_secs[workers$fraction < 1])))
    max(c(0, workers$left_secs), na.rm = TRUE) else NA_real_
  last_change <- suppressWarnings(max(workers$last_log_change, na.rm = TRUE))
  if (!is.finite(last_change)) last_change <- as.POSIXct(NA)

  alerts <- character(0)
  if (run_state == "stopped") {
    alerts <- c(alerts, sprintf("Main R session is gone: run stopped at %d%% (noticed %s).",
                                round(100 * overall), format(state$end_time, "%d %b %H:%M")))
  }
  if (run_state == "error") alerts <- c(alerts, paste("Run ended with an error:", err$message))
  if (run_state == "interrupted") {
    alerts <- c(alerts, sprintf("Run stopped before the chains finished (at %d%%): %s.",
                                round(100 * overall), intr$message),
                "Workers may keep computing their current chain until it ends or this R session is closed.")
  }
  dead <- which(isFALSE_vec(worker_alive))
  if (run_state == "running" && length(dead)) {
    alerts <- c(alerts, sprintf("Worker %s stopped (process gone).", paste(dead, collapse = ", ")))
  }
  if (running && any(workers$stalled)) {
    alerts <- c(alerts, sprintf("No progress for over %s min on worker %s: may be stuck.",
                                format(info$stall_minutes), paste(which(workers$stalled), collapse = ", ")))
  }
  if (nrow(errors)) alerts <- c(alerts, sprintf("%d error(s) in worker logs (see below).", nrow(errors)))

  state$last_update <- now
  structure(list(info = info, now = now, state = run_state, workers = workers,
                 overall = overall, left_secs = left_all, rough = any(workers$rough),
                 all_finished = all_finished, last_log_change = last_change,
                 main_alive = main_alive, events = events, errors = errors,
                 alerts = alerts, done = done, error = err, interrupted = intr,
                 memory = state),
            class = "observer_status")
}

isFALSE_vec <- function(x) !is.na(x) & !x

new_state <- function(info) {
  list(run_name = info$run_name, workers = vector("list", info$n_workers),
       end_time = NULL, notified = character(0), last_update = NULL)
}

new_worker_state <- function() {
  list(n_bars = 0L, bar_start = as.POSIXct(NA), start_exact = FALSE,
       first_obs_time = as.POSIXct(NA), first_obs_marks = 0L,
       last_marks = 0L, last_mark_time = NULL, log_size = NULL,
       log_change_time = NULL, bar_durations = numeric(0), seen_before = FALSE)
}
