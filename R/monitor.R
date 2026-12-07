# The monitor: a plain R loop that runs in its own window (its own Rscript
# process). It only reads the run's files and writes its own three files
# (status.txt, monitor_state.rds, and nothing else), so it can never block
# or stop the run. Closing its window does not affect the run.

monitor_script_path <- function(code_dir = package_code_dir()) {
  p <- if (nzchar(code_dir)) file.path(code_dir, "inst", "scripts", "monitor_main.R") else
    system.file("scripts", "monitor_main.R", package = "parallelobserver")
  if (!nzchar(p) || !file.exists(p)) stop("monitor_main.R not found", call. = FALSE)
  normalizePath(p, winslash = "/")
}

# base64 for PowerShell's -EncodedCommand (no quoting problems with paths
# that contain spaces or quotes; not blocked by execution policy, which only
# applies to script files)
base64_encode <- function(bytes) {
  chars <- c(LETTERS, letters, 0:9, "+", "/")
  n <- length(bytes)
  pad <- (3 - n %% 3) %% 3
  b <- as.integer(c(bytes, as.raw(rep(0, pad))))
  m <- matrix(b, nrow = 3)
  v <- m[1, ] * 65536L + m[2, ] * 256L + m[3, ]
  idx <- rbind(v %/% 262144L, (v %/% 4096L) %% 64L, (v %/% 64L) %% 64L, v %% 64L)
  out <- chars[as.vector(idx) + 1L]
  if (pad) out[(length(out) - pad + 1):length(out)] <- "="
  paste(out, collapse = "")
}

powershell_encoded <- function(script) {
  enc <- base64_encode(iconv(script, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])
  c("-NoProfile", "-NonInteractive", "-EncodedCommand", enc)
}

# Start the monitor window. Returns the process id of the new window's
# process (NA if unknown).
#
# Windows: the window is created through Windows' process service (WMI,
# Win32_Process.Create). A window started with `start` from R is closed
# when that R session exits (tested); one created this way is not.
launch_monitor <- function(log_dir) {
  log_dir <- normalizePath(log_dir, winslash = "/")
  info <- read_run_info(log_dir)
  script <- monitor_script_path(info$code_dir %||% "")
  if (.Platform$OS.type == "windows") {
    rscript <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\")
    cmdline <- sprintf('"%s" "%s" "%s"', rscript, normalizePath(script, winslash = "\\"),
                       normalizePath(log_dir, winslash = "\\"))
    q <- function(x) gsub("'", "''", x, fixed = TRUE)
    # options(parallelobserver.window = "minimized"): start the window
    # minimized (it still shows up in the task bar)
    minimized <- identical(getOption("parallelobserver.window"), "minimized")
    ps <- sprintf(paste0(
      "$ProgressPreference = 'SilentlyContinue'; ",
      if (minimized) paste0("$si = New-CimInstance -ClassName Win32_ProcessStartup -ClientOnly ",
                            "-Property @{ShowWindow=[uint16]7}; ") else "",
      "$r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create ",
      "-Arguments @{CommandLine='%s'; CurrentDirectory='%s'",
      if (minimized) "; ProcessStartupInformation=$si" else "", "}; ",
      "Write-Output $r.ReturnValue; Write-Output $r.ProcessId"),
      q(cmdline), q(normalizePath(log_dir, winslash = "\\")))
    out <- tryCatch(suppressWarnings(system2("powershell", powershell_encoded(ps),
                                             stdout = TRUE, stderr = FALSE)),
                    error = function(e) character(0))
    out <- trimws(out)
    out <- out[grepl("^[0-9]+$", out)]   # only the two numbers we asked for
    if (length(out) >= 2 && out[1] == "0") return(as.integer(out[2]))
    # fallback: works, but this window closes when the R session ends
    warning("parallelobserver: could not start the monitor window the usual way (",
            paste(out, collapse = " "), "). Using a window that closes when ",
            "this R session ends.", call. = FALSE)
    shell(sprintf('start "parallel observer" %s', cmdline), wait = FALSE)
    return(NA_integer_)
  }
  # Mac / Linux: not done yet (step 3 of the plan)
  message("parallelobserver: opening a window is not supported on this system yet.\n",
          "In another terminal run:  Rscript \"", script, "\" \"", log_dir, "\"\n",
          "or in any R session: parallelobserver::run_status(\"", log_dir, "\")")
  NA_integer_
}

#' Reopen the monitor for a run
#'
#' E.g. after closing its window by accident.
#' @param log_dir The run's log folder.
#' @param new_window `TRUE`: open a new window. `FALSE`: run the monitor in
#'   this R session (it blocks this session; useful over SSH).
#' @export
attach_monitor <- function(log_dir, new_window = TRUE) {
  if (new_window) {
    pid <- launch_monitor(log_dir)
    invisible(pid)
  } else {
    monitor_loop(log_dir)
  }
}

clear_screen <- function() {
  if (.Platform$OS.type == "windows") {
    # works in both Windows Terminal and the old console
    system("cmd /c cls")
  } else {
    cat("\033[H\033[2J\033[3J")
  }
}

# Show the whole screen. On Windows, R writes to the console in many small
# pieces, and each has to wait for the console program; when the computer
# is busy with the run, drawing took 1-8 s that way (blank window
# meanwhile). Instead, write the screen to a file and let one `cmd` call
# clear the window and print the file (0.05-0.2 s also under load, tested).
# The file is UTF-16 (with byte order mark): `type` then shows the bar
# characters correctly whatever the console's code page (a UTF-8 file could
# have a character cut in two between `type`'s writes).
draw_screen <- function(lines) {
  if (.Platform$OS.type == "windows") {
    ok <- tryCatch({
      f <- file.path(tempdir(), "parallelobserver_screen.txt")
      text <- paste0(paste(enc2utf8(lines), collapse = "\r\n"), "\r\n")
      con <- file(f, open = "wb")
      writeBin(as.raw(c(0xFF, 0xFE)), con)
      writeBin(iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
      close(con)
      path <- shortPathName(normalizePath(f, winslash = "\\"))
      identical(system(paste0('cmd /c "cls & type "', path, '""')), 0L)
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(invisible(TRUE))
  }
  clear_screen()
  cat(lines, sep = "\n")
  invisible(TRUE)
}

set_window_title <- function(title) {
  if (.Platform$OS.type == "windows") {
    title <- gsub("[&|<>^\"]", " ", title)
    system(paste("cmd /c title", title))
  } else {
    cat("\033]0;", title, "\007", sep = "")
  }
}

# Write one of the monitor's own files; a failure is ignored (next cycle
# tries again). Written directly, not "write to .tmp then rename": on
# Windows such a rename took 20 s per file in testing (another program
# holding the new file), which froze the window.
write_quietly <- function(writer, file) {
  ok <- tryCatch({ writer(file); TRUE }, error = function(e) FALSE,
                 warning = function(w) FALSE)
  invisible(ok)
}

# Which events are there now (for notifications)? Each gets a key so it is
# sent only once.
current_events <- function(st) {
  ev <- list()
  add <- function(key, type, msg) ev[[key]] <<- list(type = type, message = msg)
  if (st$state == "done") add("done", "done", sprintf("Run %s finished.", st$info$run_name))
  if (st$state == "stopped") add("stopped", "stopped", st$alerts[1])
  if (st$state == "error") add("error_main", "error", paste("Run ended with an error:", st$error$message))
  if (st$state == "interrupted") add("interrupted", "stopped", st$alerts[1])
  if (nrow(st$errors)) {
    for (i in seq_len(nrow(st$errors))) {
      e <- st$errors[i, ]
      add(paste("error", e$worker, e$time, e$message), "error",
          sprintf("Worker %d: %s", e$worker, e$message))
    }
  }
  dead <- which(st$workers$gone)
  if (st$state == "running" && length(dead)) {
    add(paste("worker_gone", paste(dead, collapse = ",")), "stopped",
        sprintf("Worker %s stopped (process gone).", paste(dead, collapse = ", ")))
  }
  if (st$state == "running" && any(st$workers$stalled)) {
    add(paste("stalled", paste(which(st$workers$stalled), collapse = ",")), "stalled",
        sprintf("No progress for over %s min on worker %s.", st$info$stall_minutes,
                paste(which(st$workers$stalled), collapse = ", ")))
  }
  ev
}

# The loop that runs in the window
monitor_loop <- function(log_dir, max_cycles = Inf) {
  info <- read_run_info(log_dir)
  set_window_title(paste("parallel observer:", info$run_name))
  state_file <- file.path(log_dir, "monitor_state.rds")
  state <- if (file.exists(state_file)) tryCatch(readRDS(state_file), error = function(e) NULL) else NULL
  notify <- NULL
  nf <- file.path(log_dir, "notify.rds")
  if (file.exists(nf)) notify <- tryCatch(readRDS(nf), error = function(e) {
    message("Could not load the notify function: ", conditionMessage(e)); NULL })
  notify_on <- strsplit(info$notify_on %||% "", " ")[[1]]
  ascii <- use_ascii()
  version_note <- code_version_note(info)
  # development aid: run_info field "debug: TRUE" writes cycle timings
  debug_file <- if (identical(info$debug, "TRUE")) file.path(log_dir, "monitor_timing.log") else NULL
  tick <- function(label) if (!is.null(debug_file))
    cat(format(Sys.time(), "%H:%M:%OS2"), cycle, label, "\n", file = debug_file, append = TRUE)
  cycle <- 0
  repeat {
    cycle <- cycle + 1
    cycle_start <- Sys.time()
    tick("start")
    st <- tryCatch(run_status(log_dir, state = state), error = function(e) e)
    tick("status read")
    if (inherits(st, "error")) {
      clear_screen()
      cat("parallel observer: could not read the run (", conditionMessage(st), ")\n",
          "Trying again in ", info$refresh, " s. The run itself is not affected.\n", sep = "")
      Sys.sleep(info$refresh)
      next
    }
    state <- st$memory

    # notifications (opt-in)
    if (is.function(notify)) {
      for (key in setdiff(names(ev <- current_events(st)), state$notified)) {
        e <- ev[[key]]
        if (e$type %in% notify_on) {
          tryCatch(notify(list(type = e$type, message = e$message, run_name = info$run_name,
                               time = Sys.time(), log_dir = log_dir)),
                   error = function(err) NULL)
        }
        state$notified <- c(state$notified, key)
      }
    }

    txt <- c(format_status(st, ascii = ascii), version_note)
    finished <- st$state != "running"
    footer <- if (finished) "The run has ended. Press Enter to close this window." else
      sprintf("updated %s, next in %s s. Closing this window does not affect the run.",
              format(Sys.time(), "%H:%M:%S"), format(info$refresh))
    draw_screen(c(txt, "", footer))
    tick("drawn")
    write_quietly(function(f) writeLines(c(txt, "", paste("updated", format(Sys.time()))), f, useBytes = TRUE),
                  file.path(log_dir, "status.txt"))
    write_quietly(function(f) saveRDS(state, f), state_file)
    tick("files written")
    if (finished || cycle >= max_cycles) break
    # keep the rhythm: an update every `refresh` seconds, counted from the
    # start of this one (reading and drawing can take a few seconds when the
    # computer is busy). At least half a refresh of rest, so a slow cycle
    # never makes the monitor run without pause.
    used <- as.numeric(difftime(Sys.time(), cycle_start, units = "secs"))
    Sys.sleep(max(info$refresh - used, info$refresh / 2))
  }
  if (finished && interactive_console()) {
    tick("waiting for Enter")
    try(readLines(file("stdin"), n = 1L), silent = TRUE)
    tick("Enter pressed")
  }
  invisible(st)
}

interactive_console <- function() {
  # Rscript in a window: stdin is the console
  !identical(Sys.getenv("PARALLELOBSERVER_NO_WAIT"), "1")
}

#' Notification as a pop-up message (Windows)
#'
#' Pass the result to `monitored_cluster(notify = notify_popup())` to get a
#' pop-up when something happens (by default: an error, a stopped run, a
#' stalled chain, or the end of the run). Notifications are off unless you
#' ask for them. You can also pass your own function(event); `event` is a
#' list with `type`, `message`, `run_name`, `time` and `log_dir`. It runs in
#' the monitor's own R process, so it must not rely on objects from your
#' session.
#' @export
notify_popup <- function() {
  f <- function(event) {
    if (.Platform$OS.type != "windows") {
      message("[notify] ", event$message)
      return(invisible(FALSE))
    }
    clean <- function(x) gsub("'", "''", gsub("[\"\r\n]", " ", x))
    cmd <- sprintf(paste0("Add-Type -AssemblyName PresentationFramework; ",
                          "[System.Windows.MessageBox]::Show('%s', 'parallel observer: %s') | Out-Null"),
                   clean(event$message), clean(event$run_name))
    system2("powershell", c("-NoProfile", "-WindowStyle", "Hidden", "-Command", shQuote(cmd)),
            wait = FALSE)
    invisible(TRUE)
  }
  # self-contained: can be saved and used in the monitor's process even
  # when this package is not installed there
  environment(f) <- globalenv()
  f
}
