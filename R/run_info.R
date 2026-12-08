# Files in the log folder
#
#   run_info.dcf      written once by the main session: who/what/when
#   worker_<k>.log    one per worker: everything the worker prints
#   done / error /    marker files written by the main session at the end
#   interrupted       (interrupted = stopped before the chains finished)
#   notify.rds        optional notification function (see notify_popup())
#   monitor_state.rds the monitor's own memory (progress history)
#   status.txt        the monitor's latest screen as plain text
#
# Everything is plain text (except the two .rds files) so people can look
# at it with any editor.

run_info_file <- function(log_dir) file.path(log_dir, "run_info.dcf")
worker_log_file <- function(log_dir, k) file.path(log_dir, sprintf("worker_%d.log", k))
marker_file <- function(log_dir, what) {
  stopifnot(all(what %in% c("done", "error", "interrupted")))
  file.path(log_dir, what)
}

write_run_info <- function(log_dir, info) {
  # one value per field; vectors are stored space separated
  vals <- lapply(info, function(x) paste(as.character(x), collapse = " "))
  write.dcf(as.data.frame(vals, stringsAsFactors = FALSE, optional = TRUE),
            run_info_file(log_dir))
  invisible(info)
}

read_run_info <- function(log_dir) {
  f <- run_info_file(log_dir)
  if (!file.exists(f)) stop("No run_info.dcf in ", log_dir, call. = FALSE)
  d <- read.dcf(f, all = TRUE)
  info <- as.list(d[1, , drop = TRUE])
  info <- lapply(info, function(x) if (identical(x, "NA")) NA_character_ else x)
  num <- function(x) if (is.null(x) || !nzchar(x)) integer(0) else as.integer(strsplit(x, " ")[[1]])
  info$n_workers      <- as.integer(info$n_workers)
  info$main_pid       <- as.integer(info$main_pid)
  info$worker_pids    <- num(info$worker_pids)
  info$monitor_pid    <- num(info$monitor_pid)
  info$refresh        <- as.numeric(info$refresh)
  info$stall_minutes  <- as.numeric(info$stall_minutes)
  count <- function(x) if (is.null(x) || is.na(x) || x %in% c("", "NA")) NA_integer_ else as.integer(x)
  info$bars_per_worker <- count(info$bars_per_worker)
  info$bars_total     <- count(info$bars_total)
  info$start_time     <- as.POSIXct(info$start_time, tz = "")
  # message settings (runs from older versions have none: the defaults)
  info$show_notes     <- identical(info$show_notes, "TRUE")
  mm <- suppressWarnings(as.numeric(info$max_messages %||% NA))
  info$max_messages   <- if (length(mm) == 1 && !is.na(mm) && mm >= 0) mm else 30
  info
}

# Small helper: write a marker file (done / error) with a time stamp and an
# optional message. Never fails: a problem here must not stop the user's run.
write_marker <- function(log_dir, what, message = "") {
  tryCatch({
    writeLines(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), message),
               marker_file(log_dir, what))
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
}

read_marker <- function(log_dir, what) {
  f <- marker_file(log_dir, what)
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(0))
  list(time = if (length(x)) as.POSIXct(x[1], tz = "") else NA,
       message = paste(x[-1], collapse = "\n"))
}

# Read a whole text file; NULL if it can't be read right now (another
# process or a virus scanner may hold it for a moment - try next cycle).
read_text <- function(f) {
  if (!file.exists(f)) return("")
  tryCatch({
    n <- file.size(f)
    if (is.na(n) || n == 0) "" else readChar(f, n, useBytes = TRUE)
  }, error = function(e) NULL, warning = function(w) NULL)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
