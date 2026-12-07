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
#' @export
format_status <- function(x, ascii = use_ascii(), bar_width = 24) {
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
      sampling  = "sampling",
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
  progress_note <- if (!is.na(Tb)) sprintf("  (%d of %d bars done)", sum(w$bars_done), Tb) else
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
  if (nrow(x$events)) {
    ev <- x$events
    shown <- utils::tail(ev, 8)
    out <- c(out, "", "Messages from workers:",
             sprintf("  worker %d  %s  %-7s %s", shown$worker, shown$time, shown$type,
                     substr(shown$message, 1, 120)))
    if (nrow(ev) > nrow(shown)) out <- c(out, sprintf("  (%d older not shown, see worker logs)", nrow(ev) - nrow(shown)))
  }
  out
}

#' @export
print.observer_status <- function(x, ...) {
  cat(format_status(x, ...), sep = "\n")
  invisible(x)
}
