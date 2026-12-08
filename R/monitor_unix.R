# =============================================================================
# monitor_unix.R - opening the monitor on Mac and Linux
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# How the monitor is shown on Mac and Linux outside RStudio (in RStudio the
# Terminal pane is used on every system, see open_monitor() in monitor.R).
#
# NOT TESTED YET on a Mac or Linux machine (written on Windows). The pieces
# that do not need such a machine are tested in tests/test_unix.R.
#
#   Mac:   a small script file `monitor.command` in the log folder, opened
#          with `open -a Terminal` (no permission prompt, unlike AppleScript).
#          The Terminal window does not depend on this R session.
#   Linux: the first terminal program found (see linux_terminal_command()),
#          started with `setsid` so it does not depend on this R session or
#          on the terminal R runs in.
#   No screen (e.g. a server reached over SSH): no window can be opened, so
#          the monitor runs in the background without drawing anything. It
#          still writes status.txt and sends notifications, and it ends by
#          itself when the run ends.
#
# What is inside:
#   unix_system()                "mac" or "linux"
#   has_display()                can a window be opened?
#   linux_terminals              known Linux terminal programs
#   linux_terminal_command()     the command that opens a Linux terminal
#   run_detached()               start a command independent of this session
#   monitor_words()              the monitor's command line as words
#   write_mac_command_file()     the script Terminal runs on a Mac
#   launch_monitor_unix()        open the monitor's window (Mac / Linux)
#   launch_monitor_background()  run the monitor without a window
# =============================================================================

# Which Unix system this is: "mac" (Darwin) or "linux" (anything else).
unix_system <- function() {
  if (identical(unname(Sys.info()["sysname"]), "Darwin")) "mac" else "linux"
}

# Can a window be opened? Windows: yes. Mac: yes, unless this R session was
# reached over SSH. Linux: only with a graphical session (X11 or Wayland).
# os: "windows", "mac" or "linux"; env: the environment variables (both
# arguments only so this can be tested on any system). Returns TRUE / FALSE.
has_display <- function(os = if (.Platform$OS.type == "windows") "windows" else unix_system(),
                        env = Sys.getenv()) {
  # get_env(name): TRUE when the environment variable is set and not empty
  get_env <- function(name) { v <- env[name]; !is.na(v) && nzchar(v) }
  switch(os,
         windows = TRUE,
         mac = !(get_env("SSH_CONNECTION") || get_env("SSH_TTY")),
         get_env("DISPLAY") || get_env("WAYLAND_DISPLAY"))
}

# Known terminal programs and the words that come between the program and
# the command it should run (tried in this order).
linux_terminals <- list(
  "x-terminal-emulator" = "-e",   # Debian / Ubuntu: the user's default terminal
  "gnome-terminal" = "--",
  "konsole" = "-e",
  "xfce4-terminal" = "-x",
  "mate-terminal" = "-x",
  "kitty" = character(0),
  "alacritty" = "-e",
  "wezterm" = c("start", "--"),
  "foot" = character(0),
  "xterm" = "-e"
)

# The words that open a terminal running `command` (a character vector:
# program, arguments), or NULL when no terminal program was found.
# options(parallelobserver.terminal = c("my-terminal", "-e")) sets the
# program and the words before the command; the TERMINAL environment
# variable is used when it names a known program.
# command: the words of the command to run; option, term_env, available:
# the option, the TERMINAL variable and a function telling whether a
# program is installed (arguments only so this can be tested anywhere).
linux_terminal_command <- function(command, option = getOption("parallelobserver.terminal"),
                                   term_env = Sys.getenv("TERMINAL"),
                                   available = function(p) nzchar(Sys.which(p))) {
  if (length(option) && is.character(option) && nzchar(option[1])) {
    return(c(option, command))
  }
  # candidates: the programs to try, the TERMINAL one first
  candidates <- names(linux_terminals)
  if (nzchar(term_env) && basename(term_env) %in% candidates) {
    candidates <- unique(c(basename(term_env), candidates))
  }
  for (p in candidates) {
    if (available(p)) return(c(p, linux_terminals[[p]], command))
  }
  NULL
}

# Run a command line in the background, detached from this R session, its
# output thrown away. Returns the process id of what was started (NA if
# unknown).
# words: the program and its arguments; use_setsid: start it in a session
# of its own (setsid), so closing this R session or its terminal does not
# end it.
run_detached <- function(words, use_setsid = nzchar(Sys.which("setsid"))) {
  # line: the shell command; out: what the shell printed (the last line is
  # the process id, from `echo $!`); pid: that id as a number
  line <- paste(c(if (use_setsid) "setsid", "nohup", shQuote(words, type = "sh")), collapse = " ")
  out <- tryCatch(suppressWarnings(system(
    paste(line, "</dev/null >/dev/null 2>&1 & echo $!"), intern = TRUE)),
    error = function(e) character(0))
  pid <- suppressWarnings(as.integer(trimws(out[length(out)])))
  if (length(pid) == 1) pid else NA_integer_
}

# The words of the monitor command (Rscript monitor_main.R <log_dir> [flag]).
# log_dir: the run's log folder; flag: e.g. "--background", or NULL.
monitor_words <- function(log_dir, flag = NULL) {
  # info: the run's settings (code_dir: which package code the run uses)
  info <- read_run_info(log_dir)
  c(file.path(R.home("bin"), "Rscript"), monitor_script_path(info$code_dir %||% ""),
    normalizePath(log_dir), flag)
}

# Mac: the script that Terminal runs (<log_dir>/monitor.command, made
# executable). words: the monitor command. Returns the file's path.
write_mac_command_file <- function(log_dir, words = monitor_words(log_dir)) {
  # f: the script file
  f <- file.path(log_dir, "monitor.command")
  writeLines(c("#!/bin/sh",
               "# Opened by parallelobserver: shows the progress of this run.",
               "# Closing this window does not affect the run.",
               paste("exec", paste(shQuote(words, type = "sh"), collapse = " "))), f)
  Sys.chmod(f, "755")
  f
}

# Open the monitor in a window on Mac / Linux. Returns NA (the window's
# process id is not known). Stops with an error when no window can be
# opened; open_monitor() then runs the monitor in the background.
# log_dir: the run's log folder; os: "mac" or "linux".
launch_monitor_unix <- function(log_dir, os = unix_system()) {
  # minimized: options(parallelobserver.window = "minimized")
  minimized <- identical(getOption("parallelobserver.window"), "minimized")
  if (os == "mac") {
    # f: the script file Terminal runs
    f <- write_mac_command_file(log_dir)
    # options(parallelobserver.terminal = "iTerm") opens it with another app
    app <- getOption("parallelobserver.terminal", "Terminal")
    # "minimized": -g opens it without bringing Terminal to the front;
    # status: the exit code of `open` (0 = opened)
    status <- system2("open", c(if (minimized) "-g", "-a", shQuote(app[1], type = "sh"), shQuote(f, type = "sh")),
                      stdout = FALSE, stderr = FALSE)
    if (!identical(as.integer(status), 0L)) {
      stop("could not open ", f, " with ", app[1], call. = FALSE)
    }
    return(NA_integer_)
  }
  # words: the terminal program with the monitor command
  words <- linux_terminal_command(monitor_words(log_dir))
  if (is.null(words)) {
    stop("no terminal program found (looked for ", paste(names(linux_terminals), collapse = ", "),
         "); choose one with options(parallelobserver.terminal = c(\"<program>\", \"-e\"))",
         call. = FALSE)
  }
  # "minimized" has no common meaning for Linux terminals: a normal window
  run_detached(words)
  NA_integer_
}

# No window possible: run the monitor in the background (no drawing; it
# writes status.txt, sends notifications and ends with the run). Tells the
# user how to look at the progress. log_dir: the run's log folder. Returns
# the monitor's process id (NA if unknown).
launch_monitor_background <- function(log_dir) {
  # pid: the background monitor's process; status: its status.txt
  pid <- run_detached(monitor_words(log_dir, "--background"))
  status <- file.path(log_dir, "status.txt")
  message("parallelobserver: no screen to open a window on, so the monitor runs in the ",
          "background", if (!is.na(pid)) paste0(" (process ", pid, ")"), ".\n",
          "It writes the progress to ", status, " every update and ends with the run.\n",
          "To look at it: run_status(\"", log_dir, "\") in R, ",
          "or in a shell: watch -n 30 cat ", shQuote(status))
  pid
}
