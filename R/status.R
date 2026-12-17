# =============================================================================
# status.R - the status of a run (progress, time left, watchdog checks)
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Status of a run: progress per worker, time left, and the watchdog checks.
#
# The logs carry no time stamps for the progress marks, so timing comes from
# watching: the monitor remembers when it first saw each bar and when the
# number of marks last changed ("state", saved in monitor_state.rds so a
# reopened window or another R session can use it).
#
# Words used here:
#   bar     one progress bar in a worker log (one chain, or one phase of a
#           chain such as warmup)
#   marks   how far a bar has got (e.g. the "-" of nimble's bar, or the
#           iteration of rstan)
#   state   the monitor's memory (see new_state(), new_worker_state())
#
# What is inside:
#   run_status()          the status of a run (exported)
#   run_reader()          the run's reader (also one saved in reader.rds)
#   isFALSE_vec(), isTRUE_vec()   TRUE/FALSE tests for vectors with NAs
#   state_for_file()      the monitor's memory as saved (without log texts)
#   worker_memory()       the monitor's memory of one worker
#   empty_workers()       the per-worker table with no rows
#   new_state(), new_worker_state()   a fresh monitor memory
#   worker_chain_ids()    the run's chain numbers of one worker
#   relabel_chains()      "chain 1" -> the run's chain number
# =============================================================================

#' Current status of a monitored run
#'
#' Can be called from any R session (also on a server without a window),
#' e.g. `run_status("monitor_logs/set1")`. Only use it on log folders you
#' trust: it runs the reader saved there (`reader.rds`), if there is one.
#'
#' @param log_dir The run's log folder.
#' @param state Monitor memory; default: what the monitor window saved.
#' @param now Current time (for testing).
#' @param check_processes Check whether main and worker processes still run.
#' @param show_notes,max_messages Override the run's settings for showing
#'   the workers' messages (see [monitored_cluster()]), e.g.
#'   `run_status(log_dir, show_notes = TRUE, max_messages = Inf)`.
#' @return An object of class `observer_status`; print it to see the screen.
#'   It is a list with, among others: `state` ("running", "done", "error",
#'   "interrupted" or "stopped"), `workers` (one row per worker: phase,
#'   progress, time left, stalled, ...), `overall` (0 to 1), `left_secs`
#'   (estimated seconds left), `alerts` (watchdog warnings), `errors` and
#'   `sampler_messages`.
#' @examples
#' \dontrun{
#' s <- run_status("monitor_logs/set1")
#' s                       # prints the same screen as the monitor window
#' s$workers               # the per-worker table
#' run_status("monitor_logs/set1", show_notes = TRUE, max_messages = Inf)
#' }
#' @export
run_status <- function(log_dir, state = NULL, now = Sys.time(), check_processes = TRUE,
                       show_notes = NULL, max_messages = NULL) {
  # info: the run's settings (run_info.dcf), with the overrides applied
  info <- read_run_info(log_dir)
  if (!is.null(show_notes) || !is.null(max_messages)) {
    check_message_settings(show_notes %||% FALSE, max_messages %||% 30)
    if (!is.null(show_notes)) info$show_notes <- show_notes
    if (!is.null(max_messages)) info$max_messages <- max_messages
  }
  # state: the monitor's memory; read from monitor_state.rds when not given
  if (is.null(state)) {
    f <- file.path(log_dir, "monitor_state.rds")
    state <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  }
  if (is.null(state)) state <- new_state()
  # reader: turns a worker log into bars (readers.R; run_reader() below)
  # stall_secs: no progress for this long counts as "may be stuck"
  # B: number of bars each worker will show (NA: unknown)
  reader <- run_reader(log_dir, info$engine)
  stall_secs <- info$stall_minutes * 60
  B <- info$bars_per_worker
  # bars_total: number of bars of the whole run, however they are spread
  # over the workers (e.g. rstan / jagsUI hand chains to whichever worker is
  # free). Used instead of bars_per_worker.
  Tb <- info$bars_total %||% NA_integer_
  if (!is.na(Tb)) B <- NA_integer_

  # Workers started later by a sampler package (monitored_run): their
  # number is the number of logs so far, their process ids are read from
  # the first line of each log (kept in the monitor's memory).
  # dynamic: TRUE for such workers; logs: the worker logs found so far
  dynamic <- identical(info$dynamic_workers, "TRUE")
  if (dynamic) {
    logs <- list.files(log_dir, pattern = "^worker_[0-9]+\\.log$")
    info$n_workers <- if (length(logs)) max(as.integer(gsub("[^0-9]", "", logs))) else 0L
    info$worker_pids <- vapply(seq_len(info$n_workers), function(k)
      worker_memory(state, k)$pid %||% NA_integer_, integer(1))
    info$worker_name <- state$worker_name %||% ""
  }
  n_workers <- info$n_workers

  # Order matters: processes and end markers first, logs last. Then a run
  # that is marked done is always shown with its complete logs.
  # main_alive / worker_alive: TRUE, FALSE, or NA (not checked / unknown)
  main_alive <- NA
  worker_alive <- rep(NA, n_workers)
  if (check_processes) {
    # no_name(x): TRUE when no program name is known (then look up by pid)
    # wp: the workers' process ids; tab: the running processes (process.R)
    # known: workers whose process id is known
    no_name <- function(x) is.na(x) || !nzchar(x %||% "")
    wp <- info$worker_pids
    tab <- process_table(names = c(info$main_name, info$worker_name),
                         pids = c(if (no_name(info$main_name)) info$main_pid,
                                  if (no_name(info$worker_name)) wp))
    main_alive <- pids_alive(info$main_pid, info$main_name, tab)
    if (length(wp) == n_workers && n_workers > 0) {
      known <- !is.na(wp)
      worker_alive[known] <- pids_alive(wp[known], rep(info$worker_name, sum(known)), tab)
      if (dynamic && no_name(info$worker_name) && any(isTRUE_vec(worker_alive))) {
        # remember the program name, so later checks can use it (faster)
        state$worker_name <- process_names(wp[which(isTRUE_vec(worker_alive))[1]], tab)
      }
    }
  }
  # done / err / intr: the end markers (NULL when not there)
  done <- read_marker(log_dir, "done")
  err <- read_marker(log_dir, "error")
  intr <- read_marker(log_dir, "interrupted")
  if (is.null(done) && is.null(err) && is.null(intr) && isFALSE(main_alive)) {
    # the main session may have written a marker just before ending
    done <- read_marker(log_dir, "done")
    err <- read_marker(log_dir, "error")
    intr <- read_marker(log_dir, "interrupted")
  }

  # workers: one row per worker (filled below)
  # events: the [observer] lines of all logs (errors, warnings, ...)
  workers <- vector("list", n_workers)
  events <- list()
  sampler_msgs <- list()   # the sampler's own notes / warnings (e.g. nimble's [Note])
  for (k in seq_len(n_workers)) {
    # ws: the monitor's memory of worker k; text: its whole log
    ws <- worker_memory(state, k) %||% new_worker_state()
    text <- read_text(worker_log_file(log_dir, k))
    if (is.null(text)) {
      # could not read now: use the last version (in the monitor's memory;
      # not kept in monitor_state.rds, see state_for_file())
      text <- ws$last_text %||% ""
    } else {
      # size: the log's size; a change means the worker is still writing
      size <- nchar(text, type = "bytes")
      if (!identical(size, ws$log_size)) {
        ws$log_size <- size
        ws$log_change_time <- now
      }
      ws$last_text <- text
      if (is.null(ws$pid)) {
        # pid: the worker's process id from the log's first [observer] line
        pid <- regmatches(text, regexec("\\[observer\\] [^\n]* pid ([0-9]+) log started", text))[[1]]
        if (length(pid)) ws$pid <- as.integer(pid[2])
      }
    }
    # ev: this worker's [observer] events; parsed: the reader's result
    # (phase, bars, note, messages)
    ev <- observer_events(text)
    if (nrow(ev)) events[[length(events) + 1]] <- cbind(worker = k, ev)
    parsed <- tryCatch(reader(strip_observer_lines(text)),
                       error = function(e) list(phase = "unknown", bars = empty_bars()))
    # the run's chain numbers instead of the sampler's own count (from the
    # [observer] line nimbleMCMC_parallel() writes; the reader does not see it)
    parsed <- relabel_chains(parsed, worker_chain_ids(text))
    msgs <- parsed$messages
    if (is.data.frame(msgs) && nrow(msgs)) {
      sampler_msgs[[length(sampler_msgs) + 1]] <-
        data.frame(worker = k, type = msgs$type, message = msgs$message, stringsAsFactors = FALSE)
    }
    # bars: all bars seen in the log; nb: how many; cur: the latest one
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
      # bar seen at (almost) 0 marks: its start is known to within one
      # refresh (rstan's first line is iteration 1, not 0)
      ws$start_exact <- !is.null(cur) && cur$marks <= max(0, cur$total %/% 100)
      ws$first_obs_time <- now
      ws$first_obs_marks <- if (is.null(cur)) 0L else cur$marks
      ws$last_marks <- ws$first_obs_marks
      ws$last_mark_time <- now
    } else if (!is.null(cur) && cur$marks != ws$last_marks) {
      ws$last_marks <- cur$marks
      ws$last_mark_time <- now
    }

    # progress and time left
    # marks / total: how far the current bar is, out of how many
    # cur_done: the current bar is complete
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
    # since_mark: seconds since the last progress; left_bar: seconds left
    # in the current bar
    since_mark <- as.numeric(difftime(now, ws$last_mark_time %||% now, units = "secs"))
    left_bar <- if (cur_done) 0 else if (!is.na(rate)) {
      max(0, (total - marks) * rate - since_mark)
    } else if (length(ws$bar_durations) && !is.null(cur)) {
      # new bar, no speed yet: assume it takes as long as the earlier ones
      max(0, mean(ws$bar_durations) - as.numeric(difftime(now, ws$bar_start, units = "secs")))
    } else NA_real_
    # n_done: finished bars; bar_secs: seconds one bar takes (estimate)
    n_done <- sum(bars$done)
    bar_secs <- if (length(ws$bar_durations)) mean(ws$bar_durations) else
      if (!is.na(rate)) rate * total else NA_real_
    # frac: this worker's progress (0 to 1); bars_left: bars not started;
    # left: seconds left for this worker
    if (!is.na(B) && B > 0) {
      frac <- min(1, (n_done + if (!is.null(cur) && !cur_done) marks / total else 0) / B)
      bars_left <- max(0, B - n_done - if (!is.null(cur) && !cur_done) 1 else 0)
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
    if (parsed$phase == "sampling" && nb > 0) {
      stalled <- since_mark > stall_secs
    } else if (parsed$phase %in% c("preparing", "sampling")) {
      # no bar to watch (e.g. nimble prints none for short runs): the log itself
      stalled <- as.numeric(difftime(now, ws$log_change_time %||% now, units = "secs")) > stall_secs
    }

    workers[[k]] <- data.frame(
      worker = k, label = if (is.null(cur)) "" else cur$label, phase = parsed$phase,
      note = parsed$note %||% "",
      bar = nb, bars_done = n_done, marks = marks, total = total, fraction = frac,
      left_secs = left, bar_secs = bar_secs,
      bar_age = if (is.null(cur)) NA_real_ else as.numeric(difftime(now, ws$bar_start, units = "secs")),
      rough = rough, stalled = stalled,
      since_mark_secs = since_mark,
      last_log_change = ws$log_change_time %||% as.POSIXct(NA),
      stringsAsFactors = FALSE)
    state$workers[[k]] <- ws
  }
  workers <- if (n_workers) do.call(rbind, workers) else empty_workers()
  events <- if (length(events)) do.call(rbind, events) else
    data.frame(worker = integer(0), time = character(0), type = character(0), message = character(0))
  sampler_msgs <- if (length(sampler_msgs)) do.call(rbind, sampler_msgs) else
    data.frame(worker = integer(0), type = character(0), message = character(0))

  workers$alive <- worker_alive
  # Process gone while it still had work. Workers made by a sampler package
  # (dynamic) end normally when it finishes, so only count unfinished ones.
  workers$gone <- isFALSE_vec(worker_alive) &
    (!dynamic | workers$phase %in% c("sampling", "preparing"))
  # errors: the ERROR events of all workers
  errors <- events[events$type == "ERROR", , drop = FALSE]
  # a worker with an error that is not sampling any more has stopped because of it
  # all_finished: every bar of the run is done
  all_finished <- n_workers > 0 &&
    if (!is.na(Tb)) sum(workers$bars_done) >= Tb else !is.na(B) && all(workers$bars_done >= B)
  workers$failed <- workers$worker %in% errors$worker & workers$phase != "sampling" &
    !(workers$phase == "between" & ((!is.na(B) & workers$bars_done >= B) | all_finished))

  # error wins over interrupted, and both win over done (the cluster is
  # still stopped after an error or after pressing Stop)
  # run_state: "error", "interrupted", "done", "stopped" or "running"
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

  # A run that ended normally ("done") has finished all its work, also
  # where no progress bar was seen (e.g. nimble prints none for short runs,
  # or a run so quick that no update caught the bar): every worker that
  # took part and had no error is shown as finished.
  # fin: the workers shown as finished
  if (run_state == "done" && n_workers > 0) {
    fin <- workers$phase != "starting" & !workers$worker %in% errors$worker
    workers$fraction[fin] <- 1
    workers$phase[fin] <- "between"
    workers$left_secs[fin] <- 0
    workers$stalled[fin] <- FALSE
    if (all(fin | workers$phase == "starting")) all_finished <- TRUE
  }

  # overall: the whole run's progress (0 to 1); left_all: seconds left for
  # the whole run (NA: unknown or finished)
  running <- run_state == "running"
  if (run_state == "done" && all_finished) {
    overall <- 1
    left_all <- NA_real_
  } else if (!is.na(Tb) && Tb > 0) {
    # whole run: finished bars plus the running parts, out of bars_total
    # busy: workers in a bar right now; not_started: bars nobody began yet
    busy <- workers$phase == "sampling"
    overall <- min(1, (sum(workers$bars_done) + sum(workers$fraction[busy])) / Tb)
    not_started <- max(0, Tb - sum(workers$bar))
    bar_secs <- if (any(!is.na(workers$bar_secs))) mean(workers$bar_secs, na.rm = TRUE) else NA_real_
    # a bar that just started (no speed yet): as long as the bars so far
    left_b <- ifelse(is.na(workers$left_secs), pmax(0, bar_secs - workers$bar_age), workers$left_secs)
    left_busy <- if (any(busy)) max(left_b[busy]) else 0
    left_all <- if (!running || all_finished) NA_real_ else
      left_busy + if (not_started > 0) ceiling(not_started / n_workers) * bar_secs else 0
  } else {
    overall <- if (n_workers) mean(workers$fraction) else 0
    left_all <- if (running && n_workers > 0 && !all_finished && all(!is.na(workers$left_secs[workers$fraction < 1])))
      max(c(0, workers$left_secs), na.rm = TRUE) else NA_real_
  }
  # last_change: the last time any worker log changed
  last_change <- suppressWarnings(max(workers$last_log_change, na.rm = TRUE))
  if (!is.finite(last_change)) last_change <- as.POSIXct(NA)

  # alerts: the watchdog's warnings, shown at the top of the screen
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
  # dead: workers whose process is gone while they still had work
  dead <- which(workers$gone)
  if (run_state == "running" && length(dead)) {
    alerts <- c(alerts, sprintf("Worker %s stopped (process gone).", paste(dead, collapse = ", ")))
  }
  if (running && any(workers$stalled)) {
    alerts <- c(alerts, sprintf("No progress for over %s min on worker %s: may be stuck.",
                                format(info$stall_minutes), paste(which(workers$stalled), collapse = ", ")))
  }
  if (nrow(errors)) alerts <- c(alerts, sprintf("%d error(s) in worker logs (see below).", nrow(errors)))

  structure(list(info = info, now = now, state = run_state, workers = workers,
                 overall = overall, left_secs = left_all, rough = any(workers$rough),
                 all_finished = all_finished, last_log_change = last_change,
                 main_alive = main_alive, events = events, errors = errors,
                 sampler_messages = sampler_msgs,
                 alerts = alerts, done = done, error = err, interrupted = intr,
                 memory = state),
            class = "observer_status")
}

# TRUE where x is FALSE (isFALSE_vec) or TRUE (isTRUE_vec); NA counts as
# neither. x: logical vector, may contain NA.
isFALSE_vec <- function(x) !is.na(x) & !x
isTRUE_vec <- function(x) !is.na(x) & x

# The monitor's memory as it is saved in monitor_state.rds: without the
# last text of each log (kept in memory only, as a fallback for a moment
# when a log cannot be read), so the file stays small however long the
# logs get. state: the monitor's memory (new_state()). Returns it.
state_for_file <- function(state) {
  state$workers <- lapply(state$workers, function(ws) { ws$last_text <- NULL; ws })
  state
}

# The monitor's memory for worker k (NULL if there is none yet)
# state: the monitor's memory (new_state()); k: worker number
worker_memory <- function(state, k) {
  if (k <= length(state$workers)) state$workers[[k]] else NULL
}

# The per-worker table of run_status() with no rows (a run with no workers
# yet), so the columns are always the same.
empty_workers <- function() {
  data.frame(worker = integer(0), label = character(0), phase = character(0),
             note = character(0),
             bar = integer(0), bars_done = integer(0), marks = integer(0),
             total = integer(0), fraction = numeric(0), left_secs = numeric(0),
             bar_secs = numeric(0), bar_age = numeric(0),
             rough = logical(0), stalled = logical(0), since_mark_secs = numeric(0),
             last_log_change = as.POSIXct(character(0)), stringsAsFactors = FALSE)
}

# The reader of a run: the one saved with the run (reader.rds: a reader
# added or replaced with register_reader() in the run's own session, which
# the monitor's process does not have), else the registered one.
# log_dir: the log folder; engine: the run's engine. Returns the reader
# function.
run_reader <- function(log_dir, engine) {
  f <- file.path(log_dir, "reader.rds")
  if (file.exists(f)) {
    fun <- readRDS(f)
    if (is.function(fun)) return(fun)
  }
  get_reader(engine)   # stops if there is no reader for this engine
}

# A fresh monitor memory for a run:
#   workers      one memory per worker (new_worker_state())
#   worker_name  program name of the workers (dynamic workers, see above)
#   end_time     when the run ended (NULL while running)
#   notified     which notifications were already sent (monitor.R)
new_state <- function() {
  list(workers = list(), worker_name = NULL, end_time = NULL, notified = character(0))
}

# A fresh memory for one worker:
#   n_bars           bars seen so far
#   bar_start        when the current bar was first seen
#   start_exact      the bar was seen at (almost) 0 marks, so bar_start is
#                    its real start
#   first_obs_time,  when / at how many marks the current bar was first
#   first_obs_marks  seen
#   last_marks,      marks at the last change, and when that was
#   last_mark_time
#   log_size,        the log's size, and when it last changed
#   log_change_time
#   bar_durations    seconds each finished bar took
#   pid              the worker's process id (from its log)
#   last_text        the log's text at the last update (in memory only)
new_worker_state <- function() {
  list(n_bars = 0L, bar_start = as.POSIXct(NA), start_exact = FALSE,
       first_obs_time = as.POSIXct(NA), first_obs_marks = 0L,
       last_marks = 0L, last_mark_time = NULL, log_size = NULL,
       log_change_time = NULL, bar_durations = numeric(0), pid = NULL)
}

# The run's chain numbers of one worker, from the line nimbleMCMC_parallel()
# writes at the start of each worker log ("[observer] this worker runs chain 2"
# or "... runs chains 1, 3"); NULL when there is none (the user's own code)
# text: the worker's whole log. m: the matched line part; ids: the numbers.
worker_chain_ids <- function(text) {
  m <- regmatches(text, regexpr("this worker runs chains? [0-9][0-9, ]*", text))
  if (!length(m)) return(NULL)
  ids <- suppressWarnings(as.integer(strsplit(trimws(sub(".*runs chains? ", "", m)), ",[[:space:]]*")[[1]]))
  if (anyNA(ids)) NULL else ids
}

# A reader's "chain k" (label of a bar, or in the note) counts the chains of
# one sampler call in one worker from 1 (nimble's runMCMC(): every worker says
# "chain 1"). With the worker's chain numbers known (chain_ids), "chain k"
# becomes "chain <k-th of them>"; without, the reader's result is unchanged
# parsed: the reader's result; chain_ids: from worker_chain_ids().
# fix(x): relabels a character vector; m: the matches; k: the reader's number
relabel_chains <- function(parsed, chain_ids) {
  if (is.null(chain_ids)) return(parsed)
  fix <- function(x) {
    m <- regmatches(x, regexec("^chain ([0-9]+)", x))
    vapply(seq_along(x), function(i) {
      if (length(m[[i]]) < 2) return(x[i])
      k <- as.integer(m[[i]][2])
      if (k < 1 || k > length(chain_ids)) return(x[i])
      sub("^chain [0-9]+", paste("chain", chain_ids[k]), x[i])
    }, "")
  }
  if (is.data.frame(parsed$bars) && nrow(parsed$bars)) parsed$bars$label <- fix(parsed$bars$label)
  if (is.character(parsed$note) && length(parsed$note) == 1) parsed$note <- fix(parsed$note)
  parsed
}
