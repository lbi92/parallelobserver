# =============================================================================
# run_info.R - the files in a run's log folder
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Files in the log folder
#
#   run_info.dcf      written once by the main session: who/what/when
#   worker_<k>.log    one per worker: everything the worker prints
#   done / error /    marker files written by the main session at the end
#   interrupted       (interrupted = stopped before the chains finished)
#   notify.rds        optional notification function (see notify_popup())
#   monitor_running,  written by the monitor when it starts and when it has
#   monitor_ended     handled the end of the run (see wait_for_monitor())
#   reader.rds        the reader, if added or replaced with register_reader()
#   monitor_state.rds the monitor's own memory (progress history)
#   status.txt        the monitor's latest screen as plain text (with all
#                     messages)
#   (monitored_run() also writes the folder slots/, see worker_setup.R;
#   on a Mac the monitor's window runs monitor.command, see
#   monitor_unix.R)
#
# Everything is plain text (except the .rds files) so people can look
# at it with any editor.
#
# The monitor trusts this folder: it runs the functions in notify.rds and
# reader.rds and the package code named in run_info.dcf (code_dir). So a
# log folder must be writable only by its owner (the README says so too).
#
# What is inside:
#   run_info_file(), worker_log_file(), marker_file()   the file paths
#   write_run_info(), read_run_info()   the run's settings
#   write_marker(), read_marker()       the end markers
#   wait_for_monitor()                  in a script: wait for the last notification
#   read_text()                         read a whole log
#   %||%                                "a, or b when a is NULL"
# =============================================================================

# Paths of the files. log_dir: the run's log folder; k: worker number;
# what: "done", "error" or "interrupted".
run_info_file <- function(log_dir) file.path(log_dir, "run_info.dcf")
worker_log_file <- function(log_dir, k) file.path(log_dir, sprintf("worker_%d.log", k))
marker_file <- function(log_dir, what) {
  stopifnot(all(what %in% c("done", "error", "interrupted")))
  file.path(log_dir, what)
}

# Write the run's settings to run_info.dcf (a plain text file of
# "field: value" lines, R's DCF format). info: named list (new_run_info()).
# Returns info (invisibly).
write_run_info <- function(log_dir, info) {
  # one value per field; vectors are stored space separated (vals)
  vals <- lapply(info, function(x) paste(as.character(x), collapse = " "))
  write.dcf(as.data.frame(vals, stringsAsFactors = FALSE, optional = TRUE),
            run_info_file(log_dir))
  invisible(info)
}

# Read run_info.dcf back, with the right types (numbers, process ids, time,
# TRUE/FALSE). Settings that runs of older versions did not write get their
# defaults. Returns a named list.
read_run_info <- function(log_dir) {
  # f: the file; d: its content as a matrix; info: one field per element
  # ("NA" -> NA)
  f <- run_info_file(log_dir)
  if (!file.exists(f)) stop("No run_info.dcf in ", log_dir, call. = FALSE)
  d <- read.dcf(f, all = TRUE)
  info <- as.list(d[1, , drop = TRUE])
  info <- lapply(info, function(x) if (identical(x, "NA")) NA_character_ else x)
  # num(x): space separated numbers -> integer vector (empty -> none)
  num <- function(x) if (is.null(x) || !nzchar(x)) integer(0) else as.integer(strsplit(x, " ")[[1]])
  info$n_workers      <- as.integer(info$n_workers)
  info$main_pid       <- as.integer(info$main_pid)
  info$worker_pids    <- num(info$worker_pids)
  info$refresh        <- as.numeric(info$refresh)
  info$stall_minutes  <- as.numeric(info$stall_minutes)
  # count(x): a bar count, NA when not given
  count <- function(x) if (is.null(x) || is.na(x) || x %in% c("", "NA")) NA_integer_ else as.integer(x)
  info$bars_per_worker <- count(info$bars_per_worker)
  info$bars_total     <- count(info$bars_total)
  info$start_time     <- as.POSIXct(info$start_time, tz = "")
  # message settings (runs from older versions have none: the defaults)
  # mm: max_messages as a number
  info$show_notes     <- identical(info$show_notes, "TRUE")
  mm <- suppressWarnings(as.numeric(info$max_messages %||% NA))
  info$max_messages   <- if (length(mm) == 1 && !is.na(mm) && mm >= 0) mm else 30
  info
}

# Small helper: write a marker file (done / error / interrupted) with a
# time stamp and an optional message, then give the monitor time to send
# its last notification (wait_for_monitor()). Never fails: a problem here
# must not stop the user's run. Returns TRUE if it was written.
write_marker <- function(log_dir, what, message = "") {
  ok <- tryCatch({
    writeLines(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), message),
               marker_file(log_dir, what))
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) try(wait_for_monitor(log_dir), silent = TRUE)
  ok
}

# In a script (e.g. a SLURM batch job) R ends right after the run, and with
# it often the whole job, the background monitor included, before the
# monitor has seen the end (it looks every `refresh` seconds). So when the
# session is not interactive, notifications are on and a monitor is
# running (monitor_running), wait until it says it has handled the end
# (monitor_ended), at most two refresh intervals and 15 seconds.
# log_dir: the run's log folder. Returns TRUE if the monitor was done.
wait_for_monitor <- function(log_dir) {
  if (interactive() || !file.exists(file.path(log_dir, "notify.rds")) ||
      !file.exists(file.path(log_dir, "monitor_running"))) return(FALSE)
  # limit: the latest time to wait for
  limit <- Sys.time() + 2 * read_run_info(log_dir)$refresh + 15
  message("parallelobserver: waiting for the monitor to send the last notification ...")
  while (!file.exists(file.path(log_dir, "monitor_ended")) && Sys.time() < limit) Sys.sleep(1)
  file.exists(file.path(log_dir, "monitor_ended"))
}

# Read a marker file. Returns list(time, message), or NULL when there is
# no such marker. A marker that exists but is still empty (the main
# session is writing it right now) or cannot be read counts as not there
# yet: the next update sees it complete.
read_marker <- function(log_dir, what) {
  # f: the file; x: its lines (1: time, the rest: the message)
  f <- marker_file(log_dir, what)
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(0))
  if (!length(x)) return(NULL)
  list(time = as.POSIXct(x[1], tz = ""), message = paste(x[-1], collapse = "\n"))
}

# Read a whole text file. Another process or a virus scanner may hold it
# for a moment, so a failed read is tried again (tries times in all, 0.2 s
# apart); NULL if it still can't be read (the monitor then uses the last
# version it read, see run_status()). A file that does not exist (yet)
# gives "".
# The file is read as bytes: zero bytes (left e.g. by a crash) are
# dropped, as R strings cannot hold them. Bytes that are not valid in the
# session's encoding (e.g. a UTF-8 character cut in two because the worker
# was writing it right then) are shown as <xx>: one invalid byte would
# otherwise make every regular expression on the text fail, and with it
# the status of the whole run. (In a single-byte encoding such as
# Latin-1 every byte is valid, and the text stays as it is.)
read_text <- function(f, tries = 3) {
  if (!file.exists(f)) return("")
  for (i in seq_len(tries)) {
    # x: the text (NULL when reading failed); n: the file's size in bytes;
    # b: its bytes
    x <- tryCatch({
      n <- file.size(f)
      if (is.na(n) || n == 0) "" else {
        b <- readBin(f, "raw", n)
        x <- rawToChar(b[b != as.raw(0)])
        if (!validEnc(x)) x <- iconv(x, "", "", sub = "byte")
        x
      }
    }, error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(x)) return(x)
    if (i < tries) Sys.sleep(0.2)
  }
  NULL
}

# a %||% b: a, or b when a is NULL (used for settings that may be missing).
`%||%` <- function(a, b) if (is.null(a)) b else a
