# Turning a status into the text shown in the window (and in status.txt)

fmt_dur <- function(secs) {
  if (is.na(secs)) return("?")
  if (secs < 90) return(sprintf("%.0f s", secs))
  if (secs < 90 * 60) return(sprintf("%.0f min", secs / 60))
  if (secs < 48 * 3600) return(sprintf("%.1f h", secs / 3600))
  sprintf("%.1f d", secs / 86400)
}

text_bar <- function(fraction, width = 24, ascii = FALSE) {
  fraction <- if (is.na(fraction)) 0 else max(0, min(1, fraction))
  full <- round(fraction * width)
  if (ascii) {
    paste0("[", strrep("#", full), strrep("-", width - full), "]")
  } else {
    paste0(strrep("█", full), strrep("░", width - full))
  }
}

use_ascii <- function() {
  !isTRUE(l10n_info()[["UTF-8"]])
}

#' Text of the monitor screen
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
#' @export
format_status <- function(x, ascii = use_ascii(), bar_width = 24,
                          show_notes = x$info$show_notes %||% FALSE,
                          max_messages = x$info$max_messages %||% 30, width = 160) {
  info <- x$info
  w <- x$workers
  B <- info$bars_per_worker
  head <- sprintf("run: %s   engine: %s   started %s", info$run_name, info$engine,
                  format(info$start_time, "%d %b %H:%M"))
  rule <- strrep(if (ascii) "-" else "─", 64)

  label_w <- max(nchar(w$label), 0)
  lines <- character(nrow(w))
  for (i in seq_len(nrow(w))) {
    r <- w[i, ]
    phase <- switch(r$phase,
      starting  = "starting",
      preparing = if (nzchar(r$note %||% "")) r$note else "preparing (e.g. compiling)",
      sampling  = if (nzchar(r$note %||% "")) r$note else "sampling",
      between   = if ((!is.na(B) && r$bars_done >= B) || x$state == "done") "finished" else "bar finished",
      r$phase)
    if (x$state %in% c("stopped", "error", "interrupted") && r$phase %in% c("sampling", "preparing", "starting")) {
      phase <- "stopped"
    }
    if (isTRUE(r$failed)) phase <- "ERROR (see below)"
    if (isTRUE(r$gone) && x$state == "running") phase <- "PROCESS GONE"
    if (r$stalled && x$state == "running") phase <- paste(phase, "- no progress", fmt_dur(r$since_mark_secs))
    which_bar <- if (!is.na(B)) sprintf("bar %d/%d", max(r$bar, 1L), B) else
      if (r$bar > 1) sprintf("bar %d", r$bar) else ""
    lines[i] <- sprintf("worker %-3d %-*s %s %3.0f%%  %-9s %s",
                        r$worker, label_w, r$label, text_bar(r$fraction, bar_width, ascii),
                        100 * r$fraction, which_bar, phase)
  }

  elapsed_end <- if (x$state == "running") x$now else (x$memory$end_time %||% x$now)
  elapsed <- as.numeric(difftime(elapsed_end, info$start_time, units = "secs"))
  left <- if (x$state != "running") "-" else if (x$all_finished) "0" else
    if (is.na(x$left_secs)) "estimating..." else
      paste0("~", fmt_dur(x$left_secs), if (x$rough) " (rough)" else "")
  last <- if (is.na(x$last_log_change)) "?" else
    paste(fmt_dur(as.numeric(difftime(x$now, x$last_log_change, units = "secs"))), "ago")
  Tb <- info$bars_total %||% NA
  progress_note <- if (x$state == "done" && isTRUE(x$all_finished) && !is.na(Tb) &&
                         sum(w$bars_done) < Tb) "  (all finished)" else
    if (!is.na(Tb)) sprintf("  (%d of %d bars done)", sum(w$bars_done), Tb) else
    if (is.na(B)) "  (progress = current bar)" else ""
  foot <- sprintf("overall %.0f%%%s   elapsed %s   left %s   last log change %s",
                  100 * x$overall, progress_note, fmt_dur(elapsed), left, last)

  state_line <- switch(x$state,
    running = if (x$all_finished) "STATUS: all chains finished, waiting for the main R session" else "STATUS: running",
    done    = sprintf("STATUS: DONE%s  (total time %s)",
                      if (nrow(x$errors)) " - with errors in worker logs" else "", fmt_dur(elapsed)),
    error   = "STATUS: ENDED WITH AN ERROR",
    interrupted = sprintf("STATUS: STOPPED BEFORE THE CHAINS FINISHED (at %.0f%%)", 100 * x$overall),
    stopped = sprintf("STATUS: STOPPED - main R session is gone (at %.0f%%)", 100 * x$overall))

  if (!nrow(w)) {
    lines <- if (x$state == "running") "waiting for the sampler to start its worker processes ..." else
      "no worker processes were started"
  }
  out <- c(head, rule, lines, rule, foot, state_line)
  if (length(x$alerts)) out <- c(out, "", paste("!", x$alerts))
  out <- c(out, format_messages(x, show_notes, max_messages, width))
  out
}

# "workers 1-4", "workers 1, 3", "worker 2"
worker_label <- function(k) {
  k <- sort(unique(k))
  if (length(k) == 1) return(paste("worker", k))
  runs <- split(k, cumsum(c(1, diff(k) != 1)))
  paste("workers", paste(vapply(runs, function(r) if (length(r) > 2) paste0(r[1], "-", r[length(r)])
                                 else paste(r, collapse = ", "), ""), collapse = ", "))
}

# The messages from the workers, each one once (with the workers that
# printed it): errors and warnings this package logged, and the sampler's
# own warnings and (with show_notes) notes. At most max_messages lines:
# errors first, then warnings, then notes; of each, the newest.
format_messages <- function(x, show_notes = FALSE, max_messages = 30, width = 160) {
  ev <- x$events
  sm <- x$sampler_messages
  if (is.null(sm)) sm <- data.frame(worker = integer(0), type = character(0), message = character(0))
  all <- data.frame(
    worker = c(ev$worker, sm$worker),
    time = c(substr(ev$time, 12, 19), rep("", nrow(sm))),
    type = c(ev$type, sm$type),
    message = c(ev$message, sm$message),
    stringsAsFactors = FALSE)
  notes_hidden <- !isTRUE(show_notes) && any(all$type == "NOTE")
  if (!isTRUE(show_notes)) all <- all[all$type != "NOTE", , drop = FALSE]
  if (!nrow(all)) {
    return(if (notes_hidden) c("", "Messages from workers: only notes (hidden; show_notes = TRUE shows them)")
           else character(0))
  }
  all$order <- seq_len(nrow(all))
  key <- paste(all$type, all$message, sep = "\r")
  groups <- split(seq_len(nrow(all)), factor(key, levels = unique(key)))
  g <- data.frame(
    type = vapply(groups, function(i) all$type[i[1]], ""),
    message = vapply(groups, function(i) all$message[i[1]], ""),
    time = vapply(groups, function(i) all$time[i[1]], ""),
    workers = vapply(groups, function(i) worker_label(all$worker[i]), ""),
    order = vapply(groups, function(i) all$order[i[1]], 0L),
    stringsAsFactors = FALSE)
  rank <- match(g$type, c("ERROR", "WARNING", "NOTE"))
  g <- g[order(rank, g$order), , drop = FALSE]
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

#' @export
print.observer_status <- function(x, ...) {
  cat(format_status(x, ...), sep = "\n")
  invisible(x)
}
