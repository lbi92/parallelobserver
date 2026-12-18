# =============================================================================
# monitor.R - the monitor: opening it, drawing it, and its update loop
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# The monitor is a plain R loop (monitor_loop()) that runs in its own Rscript
# process: a tab in RStudio's Terminal pane, or its own window, or (Mac /
# Linux without a screen) in the background. It only reads the run's files
# and writes its own files (status.txt, monitor_state.rds; monitor_timing.log
# when debugging), so it can never block or stop the run. Closing it does not
# affect the run.
#
# What is inside:
#   Opening the monitor
#     monitor_script_path()   where inst/scripts/monitor_main.R is
#     base64_encode(), powershell_encoded()  a PowerShell command without
#                             quoting problems (Windows window)
#     ps_quote()              text made safe inside PowerShell's '...'
#     window_mode()           where to show it (option parallelobserver.window)
#     rstudio_terminal_available()  can this session open an RStudio tab?
#     command_word(), monitor_command()  the command line that starts it
#     launch_monitor_rstudio()  a tab in RStudio's Terminal pane
#     open_monitor()          chooses tab / window / background and opens it
#     launch_monitor()        its own window (Windows here; Mac / Linux in
#                             monitor_unix.R)
#     attach_monitor()        reopen the monitor of a run (exported)
#   Drawing
#     ansi_clear, clear_screen(), draw_screen(), write_utf16(),
#     set_window_title()
#   The loop
#     write_quietly()         write a file, ignore failures
#     current_events()        what to notify about
#     monitor_loop()          read the status, draw, write, wait, repeat
#     interactive_console()   wait for Enter at the end?
#   Notifications
#     notify_popup()          a pop-up message (exported)
# =============================================================================

# The full path of the script the monitor process runs
# (inst/scripts/monitor_main.R).
# code_dir: the package's source folder (package_code_dir()); "" for an
# installed package, which has the script under scripts/ instead.
monitor_script_path <- function(code_dir = package_code_dir()) {
  # p: the script's path in the source folder or in the installed package
  p <- if (nzchar(code_dir)) file.path(code_dir, "inst", "scripts", "monitor_main.R") else
    system.file("scripts", "monitor_main.R", package = "parallelobserver")
  if (!nzchar(p) || !file.exists(p)) stop("monitor_main.R not found", call. = FALSE)
  normalizePath(p, winslash = "/")
}

# base64 for PowerShell's -EncodedCommand (no quoting problems with paths
# that contain spaces or quotes; not blocked by execution policy, which only
# applies to script files). Base R has no base64 function, so it is done
# here: every 3 bytes become 4 characters of the 64-character alphabet.
# bytes: raw vector. Returns one string.
base64_encode <- function(bytes) {
  # chars: the 64 characters; n: number of bytes; pad: bytes added to make
  # n a multiple of 3 (shown as "=" at the end)
  chars <- c(LETTERS, letters, 0:9, "+", "/")
  n <- length(bytes)
  pad <- (3 - n %% 3) %% 3
  # b: the bytes as numbers; m: one column per group of 3 bytes; v: each
  # group as one 24-bit number; idx: its four 6-bit parts (0-63)
  b <- as.integer(c(bytes, as.raw(rep(0, pad))))
  m <- matrix(b, nrow = 3)
  v <- m[1, ] * 65536L + m[2, ] * 256L + m[3, ]
  idx <- rbind(v %/% 262144L, (v %/% 4096L) %% 64L, (v %/% 64L) %% 64L, v %% 64L)
  # out: one character per 6-bit part
  out <- chars[as.vector(idx) + 1L]
  if (pad) out[(length(out) - pad + 1):length(out)] <- "="
  paste(out, collapse = "")
}

# The arguments for powershell to run a script given as text:
# -EncodedCommand with the script in UTF-16 and base64, as PowerShell wants.
# script: PowerShell code (one string). Returns the argument vector.
powershell_encoded <- function(script) {
  # enc: the script, encoded
  enc <- base64_encode(iconv(script, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]])
  c("-NoProfile", "-NonInteractive", "-EncodedCommand", enc)
}

# Text made safe inside a PowerShell '...' string: every single-quote
# character is doubled. PowerShell also treats the typographic quotes
# U+2018 to U+201B as single quotes, and R's own messages use them (e.g.
# there is no package called <U+2018>x<U+2019>), so those are doubled too;
# otherwise such a quote would end the string and the rest would run as
# PowerShell code. x: character vector. Returns it changed.
ps_quote <- function(x) gsub("(['\u2018\u2019\u201a\u201b])", "\\1\\1", x)

# Where the monitor is shown: options(parallelobserver.window = ...)
#   "auto" (default): a tab in RStudio's Terminal pane when this R session
#                     runs in RStudio, otherwise its own window
#   "rstudio":   RStudio's Terminal pane (outside RStudio: its own window)
#   "window":    always its own window
#   "minimized": its own window, started minimized
# Returns one of these four; anything else gives a warning and "auto".
window_mode <- function() {
  # m: the option's value; modes: the allowed values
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
# Mac / Linux: the full path in single quotes (shQuote).
# path: a file or folder that exists. Returns one string.
command_word <- function(path) {
  if (.Platform$OS.type == "windows") {
    # p: the short path with forward slashes
    p <- gsub("\\", "/", shortPathName(normalizePath(path, winslash = "\\")), fixed = TRUE)
    # a path with spaces (short names switched off) or with characters a
    # shell treats specially (a short name keeps them, e.g. R&D or fit(2)):
    # the path in quotes, so launch_monitor_rstudio() does not send it
    if (grepl("[^A-Za-z0-9_./:~+-]", p)) p <- paste0('"', p, '"')
    p
  } else {
    shQuote(normalizePath(path))
  }
}

# The command that runs the monitor: Rscript monitor_main.R <log_dir>
# [--rstudio]. --rstudio tells the monitor it runs in RStudio's Terminal pane
# (see draw_screen() and the end of monitor_loop()).
# log_dir: the run's log folder. Returns the command as one string.
monitor_command <- function(log_dir, rstudio = FALSE) {
  # info: the run's settings (code_dir: which package code the run uses);
  # script: monitor_main.R of that code; rscript: Rscript of this R version
  info <- read_run_info(log_dir)
  script <- monitor_script_path(info$code_dir %||% "")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  paste(c(command_word(rscript), command_word(script), command_word(log_dir),
          if (rstudio) "--rstudio"), collapse = " ")
}

# Start the monitor in a new tab of RStudio's Terminal pane. Returns the
# terminal's id. No PowerShell involved; the same on Windows, Mac and Linux.
# A command with a path in quotes (Windows: a space, a non-English letter
# or a character such as & ( ) ' % in a path, see command_word()) is not
# sent: the terminal's
# shell may be cmd, PowerShell or Git Bash, and no one way of quoting works
# in all three. The error makes open_monitor() use its own window instead.
# cmd: the command (only given in tests). Returns the terminal's id.
launch_monitor_rstudio <- function(log_dir, cmd = monitor_command(log_dir, rstudio = TRUE)) {
  if (grepl('"', cmd, fixed = TRUE)) {
    stop("a path for the monitor contains a space, a non-English letter or a character ",
         "such as & ( ) ' %", call. = FALSE)
  }
  rstudioapi::terminalExecute(cmd, workingDir = log_dir, show = TRUE)
}

# Open the monitor where window_mode() says. The arguments after log_dir
# are only there so the choice can be tested without opening anything
# (tests/test_open_monitor.R):
#   mode             where to show it (window_mode())
#   rstudio_ok       can an RStudio Terminal tab be opened?
#   open_rstudio, open_window, open_background  the functions that open it
#   unix             TRUE on Mac / Linux
#   display_ok       does Mac / Linux have a screen (has_display())?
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
      # ok: the RStudio tab was opened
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
    # pid: the window's process id, or FALSE when it could not be opened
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
# log_dir: the run's log folder.
launch_monitor <- function(log_dir) {
  log_dir <- normalizePath(log_dir, winslash = "/")
  # info: the run's settings; script: monitor_main.R of the run's code
  info <- read_run_info(log_dir)
  script <- monitor_script_path(info$code_dir %||% "")
  if (.Platform$OS.type == "windows") {
    # rscript: Rscript.exe of this R version; cmdline: the window's command
    # line; q(): makes text safe in PowerShell's '...' strings (ps_quote())
    rscript <- normalizePath(file.path(R.home("bin"), "Rscript.exe"), winslash = "\\")
    cmdline <- sprintf('"%s" "%s" "%s"', rscript, normalizePath(script, winslash = "\\"),
                       normalizePath(log_dir, winslash = "\\"))
    q <- ps_quote
    # options(parallelobserver.window = "minimized"): start the window
    # minimized (it still shows up in the task bar)
    minimized <- identical(getOption("parallelobserver.window"), "minimized")
    # ps: the PowerShell code: create the process, print the result code
    # (0 = success) and the new process id
    ps <- sprintf(paste0(
      "$ProgressPreference = 'SilentlyContinue'; ",
      if (minimized) paste0("$si = New-CimInstance -ClassName Win32_ProcessStartup -ClientOnly ",
                            "-Property @{ShowWindow=[uint16]7}; ") else "",
      "$r = Invoke-CimMethod -ClassName Win32_Process -MethodName Create ",
      "-Arguments @{CommandLine='%s'; CurrentDirectory='%s'",
      if (minimized) "; ProcessStartupInformation=$si" else "", "}; ",
      "Write-Output $r.ReturnValue; Write-Output $r.ProcessId"),
      q(cmdline), q(normalizePath(log_dir, winslash = "\\")))
    # out: what PowerShell printed (result code and process id)
    out <- tryCatch(suppressWarnings(system2("powershell", powershell_encoded(ps),
                                             stdout = TRUE, stderr = FALSE)),
                    error = function(e) character(0))
    out <- trimws(out)
    out <- out[grepl("^[0-9]+$", out)]   # only the two numbers we asked for
    if (length(out) >= 2 && out[1] == "0") return(as.integer(out[2]))
    # fallback: works, but this window closes when the R session ends. Not
    # for paths with % in them: cmd would replace %NAME% even inside quotes
    if (grepl("%", cmdline, fixed = TRUE)) {
      stop("could not start the monitor window (", paste(out, collapse = " "), ")", call. = FALSE)
    }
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
#' E.g. after closing its window by accident. If the run's monitor is still
#' open, this starts a second one; then each notification comes twice, so
#' close the old one first. Only use it on log folders you trust: the
#' monitor runs the functions saved there (`notify.rds`, `reader.rds`) and
#' the package code that `run_info.dcf` names.
#' @param log_dir The run's log folder.
#' @param new_window `TRUE`: open the monitor again (in RStudio: a new tab in
#'   the Terminal pane; otherwise a new window; see
#'   `options(parallelobserver.window)`). `FALSE`: run the monitor in this R
#'   session (it blocks this session; useful over SSH).
#' @return With `new_window = TRUE` the monitor's process id (invisibly; NA
#'   when unknown), otherwise the last status when the run has ended.
#' @examples
#' \dontrun{
#' attach_monitor("monitor_logs/set1")
#' }
#' @export
attach_monitor <- function(log_dir, new_window = TRUE) {
  if (new_window) {
    invisible(open_monitor(log_dir)$pid)
  } else {
    monitor_loop(log_dir, wait = FALSE)
  }
}

# Terminal codes: cursor to the top left, clear the screen, clear the
# scrolled-off lines. Understood by RStudio's Terminal pane and by the
# terminals of Mac and Linux.
ansi_clear <- "\033[H\033[2J\033[3J"

# Clear the monitor's screen. rstudio: TRUE in RStudio's Terminal pane
# (terminal codes); on Windows otherwise cmd's `cls`; Mac / Linux the
# terminal codes.
clear_screen <- function(rstudio = FALSE) {
  if (rstudio) {
    cat(ansi_clear)
  } else if (.Platform$OS.type == "windows") {
    # works in both Windows Terminal and the old console
    system("cmd /c cls")
  } else {
    cat(ansi_clear)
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
# lines: the screen's lines. Returns TRUE (invisibly).
draw_screen <- function(lines, rstudio = FALSE) {
  if (.Platform$OS.type == "windows") {
    # ok: the fast way worked (else the slow way below is used)
    ok <- tryCatch({
      # f: the screen file; text: the screen as one string; path: the
      # file's short path for cmd
      f <- file.path(tempdir(), "parallelobserver_screen.txt")
      text <- paste0(if (rstudio) ansi_clear,
                     paste(enc2utf8(lines), collapse = "\r\n"), "\r\n")
      write_utf16(f, text)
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

# Write text to file f as UTF-16 with a byte order mark (what cmd's
# `type` shows correctly). The file is closed also when writing fails.
# text: one string (UTF-8).
write_utf16 <- function(f, text) {
  # con: the file connection
  con <- file(f, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(0xFF, 0xFE)), con)
  writeBin(iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
  invisible(TRUE)
}

# The title of the monitor's window or tab. title: text (on Windows the
# characters cmd treats specially are replaced by spaces; % too, as cmd
# would replace %NAME% by the variable NAME).
set_window_title <- function(title) {
  if (.Platform$OS.type == "windows") {
    title <- gsub("[&|<>^\"%]", " ", title)
    system(paste("cmd /c title", title))
  } else {
    cat("\033]0;", title, "\007", sep = "")
  }
}

# Write one of the monitor's own files; a failure is ignored (next cycle
# tries again). Written directly, not "write to .tmp then rename": on
# Windows such a rename took 20 s per file in testing (another program
# holding the new file), which froze the window.
# writer: function(file) that writes; file: the path. Returns TRUE if it
# worked (invisibly).
write_quietly <- function(writer, file) {
  ok <- tryCatch({ writer(file); TRUE }, error = function(e) FALSE,
                 warning = function(w) FALSE)
  invisible(ok)
}

# Which events are there now (for notifications)? Each gets a key so it is
# sent only once (monitor_loop() remembers the keys already sent).
# st: a status (run_status()). Returns a named list (names = keys) of
# list(type, message); type is one of "done", "stopped", "error", "stalled"
# (the values of notify_on).
current_events <- function(st) {
  # ev: the events found; add(): adds one
  ev <- list()
  add <- function(key, type, msg) ev[[key]] <<- list(type = type, message = msg)
  if (st$state == "done") add("done", "done", sprintf("Run %s finished.", st$info$run_name))
  if (st$state == "stopped") add("stopped", "stopped", st$alerts[1])
  if (st$state == "error") add("error_main", "error", paste("Run ended with an error:", st$error$message))
  if (st$state == "interrupted") add("interrupted", "stopped", st$alerts[1])
  if (nrow(st$errors)) {
    for (i in seq_len(nrow(st$errors))) {
      # e: one error from a worker log
      e <- st$errors[i, ]
      add(paste("error", e$worker, e$time, e$message), "error",
          sprintf("Worker %d: %s", e$worker, e$message))
    }
  }
  # dead: workers whose process is gone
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
# nothing is drawn, status.txt and notifications as usual).
# Each cycle: read the status (run_status()), send new notifications, draw
# the screen, write status.txt and monitor_state.rds, wait `refresh`
# seconds. It ends when the run has ended, after max_cycles cycles (for
# tests), when the log folder is gone, or when the run could not be read
# max_failures times in a row (so a monitor in the background never keeps
# running for nothing). log_dir: the run's log folder; wait: at the end,
# wait for Enter before returning (in the monitor's own window, so the
# last screen stays; FALSE when it runs in the user's own R session).
# Returns the last status (invisibly; NULL when the run could not be read).
monitor_loop <- function(log_dir, max_cycles = Inf, rstudio = FALSE, background = FALSE,
                         max_failures = 20, wait = TRUE) {
  # info: the run's settings
  info <- read_run_info(log_dir)
  if (!background) set_window_title(paste("parallel observer:", info$run_name))
  # state: the monitor's memory between cycles (timings for the time left,
  # notifications sent); kept in monitor_state.rds so a reopened monitor
  # continues where the last one stopped
  state_file <- file.path(log_dir, "monitor_state.rds")
  state <- if (file.exists(state_file)) tryCatch(readRDS(state_file), error = function(e) NULL) else NULL
  # notify: the user's notification function (saved by the main session in
  # notify.rds), NULL when notifications are off; notify_on: the event
  # types to notify about; nf: the file
  notify <- NULL
  nf <- file.path(log_dir, "notify.rds")
  if (file.exists(nf)) notify <- tryCatch(readRDS(nf), error = function(e) {
    message("Could not load the notify function: ", conditionMessage(e)); NULL })
  notify_on <- strsplit(info$notify_on %||% "", " ")[[1]]
  # ascii: plain bars (no UTF-8); version_note: warning lines when the main
  # session runs older package code (code_version.R)
  ascii <- use_ascii()
  version_note <- code_version_note(info)
  # notify_note: a line on the screen and in status.txt when the user's
  # notify function failed (the last failure)
  notify_note <- character(0)
  # development aid: run_info field "debug: TRUE" writes cycle timings
  # (debug_file; tick(label) writes one time stamp there)
  debug_file <- if (identical(info$debug, "TRUE")) file.path(log_dir, "monitor_timing.log") else NULL
  tick <- function(label) if (!is.null(debug_file))
    cat(format(Sys.time(), "%H:%M:%OS2"), cycle, label, "\n", file = debug_file, append = TRUE)
  # cycle: number of the update; cycle_start: when it began; failures:
  # cycles in a row in which the run could not be read; finished: the run
  # has ended
  cycle <- 0
  failures <- 0
  finished <- FALSE
  # monitor_running / monitor_ended: tell a script that ends with the run
  # to wait for this monitor's last notification (wait_for_monitor())
  write_quietly(function(f) writeLines(format(Sys.time()), f), file.path(log_dir, "monitor_running"))
  repeat {
    cycle <- cycle + 1
    cycle_start <- Sys.time()
    tick("start")
    # st: the run's status now (or the error when it could not be read)
    st <- tryCatch(run_status(log_dir, state = state), error = function(e) e)
    tick("status read")
    if (inherits(st, "error")) {
      failures <- failures + 1
      # give_up: the log folder is gone, or reading failed too often
      give_up <- !dir.exists(log_dir) || failures >= max_failures
      if (!background) {
        clear_screen(rstudio)
        cat("parallel observer: could not read the run (", conditionMessage(st), ")\n",
            if (give_up) "The monitor stops here." else
              paste0("Trying again in ", info$refresh, " s."),
            " The run itself is not affected.\n", sep = "")
      }
      if (give_up || cycle >= max_cycles) {
        st <- NULL
        break
      }
      Sys.sleep(info$refresh)
      next
    }
    failures <- 0
    state <- st$memory

    # notifications (opt-in): every event not yet sent (key not in
    # state$notified) whose type is in notify_on; ev: the events now; e: one
    if (is.function(notify)) {
      for (key in setdiff(names(ev <- current_events(st)), state$notified)) {
        e <- ev[[key]]
        if (e$type %in% notify_on) {
          tryCatch(notify(list(type = e$type, message = e$message, run_name = info$run_name,
                               time = Sys.time(), log_dir = log_dir)),
                   error = function(err) notify_note <<- paste0("The notify function failed (",
                                                                e$type, "): ", conditionMessage(err)))
        }
        state$notified <- c(state$notified, key)
      }
    }

    # txt: the screen's text
    txt <- c(format_status(st, ascii = ascii), version_note, notify_note)
    # status.txt: the same, but with all messages, not cut (txt_all)
    txt_all <- c(format_status(st, ascii = ascii, max_messages = Inf, width = Inf), version_note,
                 notify_note)
    # finished: the run has ended (done, error, stopped, interrupted)
    finished <- st$state != "running"
    # RStudio's Terminal pane takes no input from the monitor, so no "Press
    # Enter" there: the tab keeps the last screen until the user closes it
    footer <- if (finished) {
      if (rstudio) "The run has ended. You can close this tab." else
        if (wait) "The run has ended. Press Enter to close the monitor." else "The run has ended."
    } else
      sprintf("updated %s, next in %s s. Closing the monitor does not affect the run.",
              format(Sys.time(), "%H:%M:%S"), format(info$refresh))
    if (!background) draw_screen(c(txt, "", footer), rstudio = rstudio)
    tick("drawn")
    write_quietly(function(f) writeLines(c(txt_all, "", paste("updated", format(Sys.time()))), f, useBytes = TRUE),
                  file.path(log_dir, "status.txt"))
    write_quietly(function(f) saveRDS(state_for_file(state), f), state_file)
    tick("files written")
    if (finished) {
      write_quietly(function(f) writeLines(format(Sys.time()), f), file.path(log_dir, "monitor_ended"))
    }
    if (finished || cycle >= max_cycles) break
    # keep the rhythm: an update every `refresh` seconds, counted from the
    # start of this one (reading and drawing can take a few seconds when the
    # computer is busy). At least half a refresh of rest, so a slow cycle
    # never makes the monitor run without pause. used: seconds this cycle took
    used <- as.numeric(difftime(Sys.time(), cycle_start, units = "secs"))
    Sys.sleep(max(info$refresh - used, info$refresh / 2))
  }
  if (wait && finished && !rstudio && !background && interactive_console()) {
    tick("waiting for Enter")
    try(readLines(file("stdin"), n = 1L), silent = TRUE)
    tick("Enter pressed")
  }
  invisible(st)
}

# Should the monitor wait for Enter at the end? Yes in its own window
# (Rscript in a window: stdin is the console); the environment variable
# PARALLELOBSERVER_NO_WAIT = "1" switches it off (used by tests).
interactive_console <- function() {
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
#' @return A function(event) to pass as `notify`.
#' @examples
#' \dontrun{
#' cl <- monitored_cluster(3, run_name = "set1", notify = notify_popup())
#' # only errors and stopped runs:
#' cl <- monitored_cluster(3, run_name = "set1", notify = notify_popup(),
#'                         notify_on = c("error", "stopped"))
#' }
#' @export
notify_popup <- function() {
  # f: the notification function; event: list(type, message, run_name,
  # time, log_dir) from the monitor
  f <- function(event) {
    if (.Platform$OS.type != "windows") {
      # Mac: an alert that stays until clicked; Linux: a desktop
      # notification (notify-send). Not tested on those machines yet.
      # title: the pop-up's title
      title <- paste("parallel observer:", event$run_name)
      if (identical(unname(Sys.info()["sysname"]), "Darwin")) {
        # esc(): makes text safe inside AppleScript's "..." (no line
        # breaks, backslashes and quotes escaped); script: the AppleScript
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
    # Windows: a message box from PowerShell. clean(): makes text safe inside
    # PowerShell's '...' (no line breaks or double quotes, single quotes
    # doubled by ps_quote()); cmd: the PowerShell code
    clean <- function(x) ps_quote(gsub("[\"\r\n]", " ", x))
    cmd <- sprintf(paste0("Add-Type -AssemblyName PresentationFramework; ",
                          "[System.Windows.MessageBox]::Show('%s', 'parallel observer: %s') | Out-Null"),
                   clean(event$message), clean(event$run_name))
    system2("powershell", c("-NoProfile", "-WindowStyle", "Hidden", "-Command", shQuote(cmd)),
            wait = FALSE)
    invisible(TRUE)
  }
  # self-contained: can be saved and used in the monitor's process even
  # when this package is not installed there (its environment holds only
  # a copy of ps_quote(), q, whose parent is the global environment; done
  # here, not with portable_fun(), so this file works on its own, see
  # dev/popup_test.R)
  q <- ps_quote
  environment(q) <- globalenv()
  environment(f) <- list2env(list(ps_quote = q), parent = globalenv())
  f
}
