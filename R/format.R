# =============================================================================
# format.R - the text of the monitor screen
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# What is inside: turning a status (run_status(), status.R) into the lines
# the monitor shows and writes to status.txt.
#   fmt_dur()            seconds -> "45 s", "12 min", "3.5 h", "1.2 d"
#   text_bar()           one progress bar as text
#   use_ascii()          plain characters when the console has no UTF-8
#   format_status()      the whole screen (exported)
#   worker_label()       "workers 1-4", "workers 1, 3", "worker 2"
#   format_messages()    the "Messages from workers" block under the bars
#   print.observer_status()  printing a status = showing its screen
# =============================================================================

# A duration in seconds as short text: seconds below 90 s, minutes below
# 90 min, hours below 48 h, days above. secs: number (NA gives "?").
fmt_dur <- function(secs) {
  if (is.na(secs)) return("?")
  if (secs < 90) return(sprintf("%.0f s", secs))
  if (secs < 90 * 60) return(sprintf("%.0f min", secs / 60))
  if (secs < 48 * 3600) return(sprintf("%.1f h", secs / 3600))
  sprintf("%.1f d", secs / 86400)
}

# One progress bar as text, e.g. a row of block characters, or "[######----]".
# fraction: share done, 0 to 1 (NA counts as 0); width: number of
# characters of the bar; ascii: TRUE for "#" and "-" instead of blocks.
text_bar <- function(fraction, width = 24, ascii = FALSE) {
  fraction <- if (is.na(fraction)) 0 else max(0, min(1, fraction))
  # full: how many of the width characters are filled
  full <- round(fraction * width)
  if (ascii) {
    paste0("[", strrep("#", full), strrep("-", width - full), "]")
  } else {
    # blocks: full block (U+2588) and light shade (U+2591), written as escape
    # codes so the code itself stays plain ASCII, as R packages should
    paste0(strrep("\u2588", full), strrep("\u2591", width - full))
  }
}

# TRUE when the console cannot show UTF-8 block characters (then the bars
# and rules are drawn with plain "#" and "-").
use_ascii <- function() {
  !isTRUE(l10n_info()[["UTF-8"]])
}

#' Text of the monitor screen
#'
#' Turns a status into the lines the monitor shows: a head line (run name,
#' engine, start time), one bar per worker, the overall progress with time
#' elapsed and time left, the state of the run, alerts, and the messages
#' from the workers. `print()` of a status shows the same text.
#'
#' @param x An `observer_status` from [run_status()].
#' @param ascii Use plain `#`/`-` bars instead of block characters.
#' @param bar_width Width of each bar in characters.
#' @param show_notes Show the sampler's notes (e.g. nimble's `[Note]`
#'   lines). Default: the run's setting (`monitored_cluster(show_notes =)`).
#' @param max_messages How many messages from the workers to show at most
#'   (errors first, then warnings, then notes; the newest when there are
#'   more). Default: the run's setting. `Inf` shows all.
#' @param width Longest message shown (characters); longer ones are cut.
#'   `Inf`: not cut.
#' @return A character vector, one element per screen line.
#' @export
format_status <- function(x, ascii = use_ascii(), bar_width = 24,
                          show_notes = x$info$show_notes %||% FALSE,
                          max_messages = x$info$max_messages %||% 30, width = 160) {
  # info: the run's settings; w: one row per worker (status.R);
  # B: bars per worker if known (several mcmc$run() calls per chain), else NA
  info <- x$info
  w <- x$workers
  B <- info$bars_per_worker
  # head: first line; rule: the line above and below the bars
  # (the rule's character is U+2500, a horizontal line, written as an escape code)
  head <- sprintf("run: %s   engine: %s   started %s", info$run_name, info$engine,
                  format(info$start_time, "%d %b %H:%M"))
  rule <- strrep(if (ascii) "-" else "\u2500", 64)

  # one line per worker: number, label (e.g. "chain 2"), bar, percent,
  # which bar ("bar 2/3"), and what it is doing (phase)
  # label_w: width of the label column (the longest label)
  label_w <- max(nchar(w$label), 0)
  lines <- character(nrow(w))
  for (i in seq_len(nrow(w))) {
    # r: this worker's row; phase: the text at the end of its line
    r <- w[i, ]
    phase <- switch(r$phase,
      starting  = "starting",
      preparing = if (nzchar(r$note %||% "")) r$note else "preparing (e.g. compiling)",
      sampling  = if (nzchar(r$note %||% "")) r$note else "sampling",
      between   = if ((!is.na(B) && r$bars_done >= B) || x$state == "done") "finished" else "bar finished",
      r$phase)
    # a run that ended early: workers that were still busy are "stopped"
    if (x$state %in% c("stopped", "error", "interrupted") && r$phase %in% c("sampling", "preparing", "starting")) {
      phase <- "stopped"
    }
    if (isTRUE(r$failed)) phase <- "ERROR (see below)"
    if (isTRUE(r$gone) && x$state == "running") phase <- "PROCESS GONE"
    if (r$stalled && x$state == "running") phase <- paste(phase, "- no progress", fmt_dur(r$since_mark_secs))
    # which_bar: "bar 2/3" when the bars per worker are known, "bar 2" from
    # the second bar on, else nothing
    which_bar <- if (!is.na(B)) sprintf("bar %d/%d", max(r$bar, 1L), B) else
      if (r$bar > 1) sprintf("bar %d", r$bar) else ""
    lines[i] <- sprintf("worker %-3d %-*s %s %3.0f%%  %-9s %s",
                        r$worker, label_w, r$label, text_bar(r$fraction, bar_width, ascii),
                        100 * r$fraction, which_bar, phase)
  }

  # foot line: overall progress, time elapsed, time left, last log change
  # elapsed_end: now while running, else the time the end was noticed;
  # elapsed: seconds since the start; left: text for the time left
  elapsed_end <- if (x$state == "running") x$now else (x$memory$end_time %||% x$now)
  elapsed <- as.numeric(difftime(elapsed_end, info$start_time, units = "secs"))
  left <- if (x$state != "running") "-" else if (x$all_finished) "0" else
    if (is.na(x$left_secs)) "estimating..." else
      paste0("~", fmt_dur(x$left_secs), if (x$rough) " (rough)" else "")
  # last: how long ago any worker log last changed
  last <- if (is.na(x$last_log_change)) "?" else
    paste(fmt_dur(as.numeric(difftime(x$now, x$last_log_change, units = "secs"))), "ago")
  # Tb: bars of the whole run, if known; progress_note: what "overall" is
  # based on ("2 of 4 bars done"; "all finished" for a finished run whose
  # bars were not all seen, e.g. a short nimble run without bars)
  Tb <- info$bars_total %||% NA
  progress_note <- if (x$state == "done" && isTRUE(x$all_finished) && !is.na(Tb) &&
                         sum(w$bars_done) < Tb) "  (all finished)" else
    if (!is.na(Tb)) sprintf("  (%d of %d bars done)", sum(w$bars_done), Tb) else
    if (is.na(B)) "  (progress = current bar)" else ""
  foot <- sprintf("overall %.0f%%%s   elapsed %s   left %s   last log change %s",
                  100 * x$overall, progress_note, fmt_dur(elapsed), left, last)

  # state_line: the state of the run in capitals
  state_line <- switch(x$state,
    running = if (x$all_finished) "STATUS: all chains finished, waiting for the main R session" else "STATUS: running",
    done    = sprintf("STATUS: DONE%s  (total time %s)",
                      if (nrow(x$errors)) " - with errors in worker logs" else "", fmt_dur(elapsed)),
    error   = "STATUS: ENDED WITH AN ERROR",
    interrupted = sprintf("STATUS: STOPPED BEFORE THE CHAINS FINISHED (at %.0f%%)", 100 * x$overall),
    stopped = sprintf("STATUS: STOPPED - main R session is gone (at %.0f%%)", 100 * x$overall))

  # no workers yet (rstan / jagsUI start theirs later) or none at all
  if (!nrow(w)) {
    lines <- if (x$state == "running") "waiting for the sampler to start its worker processes ..." else
      "no worker processes were started"
  }
  # out: all lines of the screen, then the alerts ("! ...") and messages
  out <- c(head, rule, lines, rule, foot, state_line)
  if (length(x$alerts)) out <- c(out, "", paste("!", x$alerts))
  out <- c(out, format_messages(x, show_notes, max_messages, width))
  out
}

# Short text for a set of worker numbers: "workers 1-4", "workers 1, 3",
# "worker 2". Three or more numbers in a row become a range.
# k: worker numbers (repeats and any order allowed).
worker_label <- function(k) {
  k <- sort(unique(k))
  if (length(k) == 1) return(paste("worker", k))
  # runs: the numbers split into runs of consecutive numbers
  runs <- split(k, cumsum(c(1, diff(k) != 1)))
  paste("workers", paste(vapply(runs, function(r) if (length(r) > 2) paste0(r[1], "-", r[length(r)])
                                 else paste(r, collapse = ", "), ""), collapse = ", "))
}

# The "Messages from workers" block of the screen. Each message once, with
# the workers that printed it: errors and warnings this package logged
# (x$events, with their time), and the sampler's own warnings and (with
# show_notes) notes (x$sampler_messages, e.g. nimble's [Warning] / [Note]).
# At most max_messages lines: errors first, then warnings, then notes; of
# each, the newest. Messages longer than width characters are cut ("...").
# x: a status (run_status()). Returns the lines (nothing when there are no
# messages).
format_messages <- function(x, show_notes = FALSE, max_messages = 30, width = 160) {
  # ev: events logged by this package (worker, time, type, message);
  # sm: the sampler's own messages (worker, type, message; no time)
  ev <- x$events
  sm <- x$sampler_messages
  if (is.null(sm)) sm <- data.frame(worker = integer(0), type = character(0), message = character(0))
  # all: both together, one row per message and worker; time as HH:MM:SS
  all <- data.frame(
    worker = c(ev$worker, sm$worker),
    time = c(substr(ev$time, 12, 19), rep("", nrow(sm))),
    type = c(ev$type, sm$type),
    message = c(ev$message, sm$message),
    stringsAsFactors = FALSE)
  # notes_hidden: there are notes, but they are not shown
  notes_hidden <- !isTRUE(show_notes) && any(all$type == "NOTE")
  if (!isTRUE(show_notes)) all <- all[all$type != "NOTE", , drop = FALSE]
  if (!nrow(all)) {
    return(if (notes_hidden) c("", "Messages from workers: only notes (hidden; show_notes = TRUE shows them)")
           else character(0))
  }
  # order: position of first appearance; key: the same type and text =
  # the same message; groups: the rows of each message
  all$order <- seq_len(nrow(all))
  key <- paste(all$type, all$message, sep = "\r")
  groups <- split(seq_len(nrow(all)), factor(key, levels = unique(key)))
  # g: one row per message: type, text, time of the first, the workers
  # that printed it, and when it first appeared
  g <- data.frame(
    type = vapply(groups, function(i) all$type[i[1]], ""),
    message = vapply(groups, function(i) all$message[i[1]], ""),
    time = vapply(groups, function(i) all$time[i[1]], ""),
    workers = vapply(groups, function(i) worker_label(all$worker[i]), ""),
    order = vapply(groups, function(i) all$order[i[1]], 0L),
    stringsAsFactors = FALSE)
  # sorted: errors, warnings, notes; within each in order of appearance
  rank <- match(g$type, c("ERROR", "WARNING", "NOTE"))
  g <- g[order(rank, g$order), , drop = FALSE]
  # n_total: number of different messages; with more than max_messages,
  # keep (row numbers kept) takes all errors that fit, then the newest
  # warnings, then the newest notes (room: lines still free)
  n_total <- nrow(g)
  if (is.finite(max_messages) && n_total > max_messages) {
    keep <- integer(0)
    for (t in c("ERROR", "WARNING", "NOTE")) {
      room <- max_messages - length(keep)
      if (room <= 0) break
      keep <- c(keep, utils::tail(which(g$type == t), room))
    }
    g <- g[sort(keep), , drop = FALSE]
  }
  # msg: the texts, long ones cut; lab_w, time_w: column widths
  msg <- g$message
  if (is.finite(width)) {
    long <- nchar(msg) > width
    msg[long] <- paste0(substr(msg[long], 1, width - 3), "...")
  }
  lab_w <- max(nchar(g$workers), 0)
  time_w <- max(nchar(g$time), 0)
  lines <- sprintf("  %-*s  %-*s  %-7s %s", lab_w, g$workers, time_w, g$time, g$type, msg)
  head <- if (notes_hidden) "Messages from workers (notes hidden; show_notes = TRUE shows them):" else
    "Messages from workers:"
  c("", head, lines,
    if (nrow(g) < n_total)
      sprintf("  (%d more not shown; all of them: status.txt in the log folder)", n_total - nrow(g)))
}

#' Print the monitor screen of a status
#'
#' @param x An `observer_status` from [run_status()].
#' @param ... Passed to [format_status()] (e.g. `show_notes = TRUE`).
#' @return `x`, invisibly.
#' @export
print.observer_status <- function(x, ...) {
  cat(format_status(x, ...), sep = "\n")
  invisible(x)
}
