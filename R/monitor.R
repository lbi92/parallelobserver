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

# Where the monitor is shown: options(parallelobserver.window = ...)
#   "auto" (default): a tab in RStudio's Terminal pane when this R session
#                     runs in RStudio, otherwise its own window
#   "rstudio":   RStudio's Terminal pane (outside RStudio: its own window)
#   "window":    always its own window
#   "minimized": its own window, started minimized
window_mode <- function() {
  m <- getOption("parallelobserver.window", "auto")
  modes <- c("auto", "rstudio", "window", "minimized")
  if (!is.character(m) || length(m) != 1 || !m %in% modes) {
    warning("parallelobserver: option parallelobserver.window must be one of ",
            paste0('"', modes, '"', collapse = ", "), '; using "auto".', call. = FALSE)
    m <- "auto"
  }
  m
}

# Can this R session open a tab in RStudio's Terminal pane? Only the
# RStudio console itself can (not Rscript, not RStudio's background jobs).
rstudio_terminal_available <- function() {
  requireNamespace("rstudioapi", quietly = TRUE) &&
    isTRUE(tryCatch(rstudioapi::isAvailable() && rstudioapi::hasFun("terminalExecute"),
                    error = function(e) FALSE))
}

# One path as a word of a command line. RStudio runs the command with the
# terminal's shell, which can be cmd, PowerShell or Git Bash on Windows, so
# on Windows use the short (8.3) path with forward slashes: no spaces, no
# backslashes, no quotes needed, and the same text works in all three.
command_word <- function(path) {
  if (.Platform$OS.type == "windows") {
    p <- gsub("\\", "/", shortPathName(normalizePath(path, winslash = "\\")), fixed = TRUE)
    if (grepl("[[:space:]]", p)) p <- paste0('"', p, '"')  # short names switched off
    p
  } else {
    shQuote(normalizePath(path))
  }
}

# The command that runs the monitor: Rscript monitor_main.R <log_dir>
# [--rstudio]. --rstudio tells the monitor it runs in RStudio's Terminal pane
# (see draw_screen() and the end of monitor_loop()).
monitor_command <- function(log_dir, rstudio = FALSE) {
  info <- read_run_info(log_dir)
  script <- monitor_script_path(info$code_dir %||% "")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  paste(c(command_word(rscript), command_word(script), command_word(log_dir),
          if (rstudio) "--rstudio"), collapse = " ")
}

# Start the monitor in a new tab of RStudio's Terminal pane. Returns the
# terminal's id. No PowerShell involved; the same on Windows, Mac and Linux.
launch_monitor_rstudio <- function(log_dir) {
  rstudioapi::terminalExecute(monitor_command(log_dir, rstudio = TRUE),
                              workingDir = log_dir, show = TRUE)
}

# Open the monitor where window_mode() says. The arguments after log_dir
# are only there so the choice can be tested without opening anything.
# Returns list(where = "rstudio" / "window" / "background", pid = process
# id or NA).
#   Mac / Linux without a screen (e.g. a server over SSH), or when no
#   window could be opened there: the monitor runs in the background.
open_monitor <- function(log_dir, mode = window_mode(),
                         rstudio_ok = rstudio_terminal_available(),
                         open_rstudio = launch_monitor_rstudio,
                         open_window = launch_monitor,
                         unix = .Platform$OS.type != "windows",
                         display_ok = has_display(),
                         open_background = launch_monitor_background) {
  log_dir <- normalizePath(log_dir, winslash = "/")
  if (mode %in% c("auto", "rstudio")) {
    if (rstudio_ok) {
      ok <- tryCatch({ open_rstudio(log_dir); TRUE }, error = function(e) {
        message("parallelobserver: could not open the monitor in RStudio's Terminal pane (",
                conditionMessage(e), "); opening a separate window instead.")
        FALSE
      })
      if (ok) {
        message("parallelobserver: the monitor is in RStudio's Terminal pane.")
        return(list(where = "rstudio", pid = NA_integer_))
      }
    } else if (mode == "rstudio") {
      message("parallelobserver: RStudio's Terminal pane is not available in this R ",
              "session; opening a separate window instead.")
    }
  }
  if (!unix) return(list(where = "window", pid = open_window(log_dir)))
  if (display_ok) {
    pid <- tryCatch(open_window(log_dir), error = function(e) {
      message("parallelobserver: could not open a window for the monitor (",
              conditionMessage(e), ").")
      FALSE
    })
    if (!isFALSE(pid)) return(list(where = "window", pid = pid))
  }
  list(where = "background", pid = open_background(log_dir))
}

# Start the monitor in its own window. Returns the process id of the new
# window's process (NA if unknown).
#
# Mac / Linux: see launch_monitor_unix() in monitor_unix.R.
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
  # Mac / Linux: see monitor_unix.R
  launch_monitor_unix(log_dir)
}

#' Reopen the monitor for a run
#'
#' E.g. after closing its window by accident.
#' @param log_dir The run's log folder.
#' @param new_window `TRUE`: open the monitor again (in RStudio: a new tab in
#'   the Terminal pane; otherwise a new window; see
#'   `options(parallelobserver.window)`). `FALSE`: run the monitor in this R
#'   session (it blocks this session; useful over SSH).
#' @export
attach_monitor <- function(log_dir, new_window = TRUE) {
  if (new_window) {
    invisible(open_monitor(log_dir)$pid)
  } else {
    monitor_loop(log_dir)
  }
}

# Terminal codes: cursor to the top left, clear the screen, clear the
# scrolled-off lines. Understood by RStudio's Terminal pane and by the
# terminals of Mac and Linux.
ansi_clear <- "\033[H\033[2J\033[3J"

clear_screen <- function(rstudio = FALSE) {
  if (rstudio) {
    cat(ansi_clear)
  } else if (.Platform$OS.type == "windows") {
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
#
# rstudio = TRUE (the monitor runs in RStudio's Terminal pane): RStudio's
# terminal ignores `cls`, so every update was added below the last one.
# There the screen is cleared with terminal codes instead, written in front
# of the screen's text, so clearing and drawing come in one piece (no blank
# moment). On Windows `type` still prints it: cmd switches on the console's
# handling of terminal codes for its own output.
draw_screen <- function(lines, rstudio = FALSE) {
  if (.Platform$OS.type == "windows") {
    ok <- tryCatch({
      f <- file.path(tempdir(), "parallelobserver_screen.txt")
      text <- paste0(if (rstudio) ansi_clear,
                     paste(enc2utf8(lines), collapse = "\r\n"), "\r\n")
      con <- file(f, open = "wb")
      writeBin(as.raw(c(0xFF, 0xFE)), con)
      writeBin(iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
      close(con)
      path <- shortPathName(normalizePath(f, winslash = "\\"))
      identical(system(paste0('cmd /c "', if (!rstudio) "cls & ", 'type "', path, '""')), 0L)
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(invisible(TRUE))
  }
  if (rstudio || .Platform$OS.type != "windows") {
    # in one piece: clearing and drawing together, no blank moment
    cat(ansi_clear, paste(lines, collapse = "\n"), "\n", sep = "")
  } else {
    clear_screen()
    cat(lines, sep = "\n")
  }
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

# The loop that runs in the window (rstudio = TRUE: in RStudio's Terminal
# pane; background = TRUE: no window at all (Mac / Linux without a screen):
# nothing is drawn, status.txt and notifications as usual)
monitor_loop <- function(log_dir, max_cycles = Inf, rstudio = FALSE, background = FALSE) {
  info <- read_run_info(log_dir)
  if (!background) set_window_title(paste("parallel observer:", info$run_name))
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
      clear_screen(rstudio)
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
    # status.txt: the same, but with all messages, not cut
    txt_all <- c(format_status(st, ascii = ascii, max_messages = Inf, width = Inf), version_note)
    finished <- st$state != "running"
    # RStudio's Terminal pane takes no input from the monitor, so no "Press
    # Enter" there: the tab keeps the last screen until the user closes it
    footer <- if (finished) {
      if (rstudio) "The run has ended. You can close this tab." else
        "The run has ended. Press Enter to close the monitor."
    } else
      sprintf("updated %s, next in %s s. Closing the monitor does not affect the run.",
              format(Sys.time(), "%H:%M:%S"), format(info$refresh))
    if (!background) draw_screen(c(txt, "", footer), rstudio = rstudio)
    tick("drawn")
    write_quietly(function(f) writeLines(c(txt_all, "", paste("updated", format(Sys.time()))), f, useBytes = TRUE),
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
  if (finished && !rstudio && !background && interactive_console()) {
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

#' Notification as a pop-up message
#'
#' Pass the result to `monitored_cluster(notify = notify_popup())` to get a
#' pop-up when something happens (by default: an error, a stopped run, a
#' stalled chain, or the end of the run). Notifications are off unless you
#' ask for them. Windows: a message box; Mac: an alert; Linux: a desktop
#' notification (`notify-send`); without a screen only a message in the
#' monitor. You can also pass your own function(event); `event` is a
#' list with `type`, `message`, `run_name`, `time` and `log_dir`. It runs in
#' the monitor's own R process, so it must not rely on objects from your
#' session.
#' @export
notify_popup <- function() {
  f <- function(event) {
    if (.Platform$OS.type != "windows") {
      # Mac: an alert that stays until clicked; Linux: a desktop
      # notification (notify-send). Not tested on those machines yet.
      title <- paste("parallel observer:", event$run_name)
      if (identical(unname(Sys.info()["sysname"]), "Darwin")) {
        esc <- function(x) gsub('"', '\\\\"', gsub("\\\\", "\\\\\\\\", gsub("[\r\n]", " ", x)))
        script <- sprintf('display alert "%s" message "%s"', esc(title), esc(event$message))
        system2("osascript", c("-e", shQuote(script)), stdout = FALSE, stderr = FALSE, wait = FALSE)
        return(invisible(TRUE))
      }
      if (nzchar(Sys.which("notify-send")) &&
          (nzchar(Sys.getenv("DISPLAY")) || nzchar(Sys.getenv("WAYLAND_DISPLAY")))) {
        system2("notify-send", c("-u", "critical", shQuote(title), shQuote(event$message)),
                stdout = FALSE, stderr = FALSE, wait = FALSE)
        return(invisible(TRUE))
      }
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
