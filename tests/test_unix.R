# =============================================================================
# test_unix.R - tests: the Mac / Linux parts (they run on Windows too)
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# The Mac / Linux pieces that can be tested on any system: is there a
# screen, which terminal program, the Mac script file, reading `ps`, where
# the monitor goes, and the background monitor. Nothing is opened.
#
# What is inside (each "##" block is one group of checks):
#   has_display(); linux_terminal_command(); parse_ps_output()
#   write_mac_command_file() (read back by a POSIX shell when there is one)
#   open_monitor() on Mac / Linux: window, background, RStudio Terminal
#   monitor_loop() in the background, and stopping when it cannot read
#   the run; monitor_words(); run_detached()
#   (only on Mac / Linux)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("open_monitor")) library(parallelobserver)

## is there a screen?
stopifnot(has_display("windows", env = c(X = "")))
stopifnot(has_display("mac", env = c(HOME = "/Users/a")))
stopifnot(!has_display("mac", env = c(SSH_CONNECTION = "10.0.0.1 5000 10.0.0.2 22")))
stopifnot(!has_display("mac", env = c(SSH_TTY = "/dev/ttys001")))
stopifnot(has_display("linux", env = c(DISPLAY = ":0")))
stopifnot(has_display("linux", env = c(WAYLAND_DISPLAY = "wayland-0")))
stopifnot(!has_display("linux", env = c(HOME = "/home/a")))
stopifnot(!has_display("linux", env = c(DISPLAY = "")))

## which terminal program (Linux)
# cmd: a monitor command (three words)
# only(...): a stand-in "is this program installed?" that says yes only for
# the programs given
cmd <- c("/usr/lib/R/bin/Rscript", "/x/monitor_main.R", "/runs/a b")
only <- function(...) { have <- c(...); function(p) p %in% have }
stopifnot(identical(linux_terminal_command(cmd, NULL, "", only("xterm", "gnome-terminal")),
                    c("gnome-terminal", "--", cmd)))
stopifnot(identical(linux_terminal_command(cmd, NULL, "", only("x-terminal-emulator", "xterm")),
                    c("x-terminal-emulator", "-e", cmd)))
stopifnot(identical(linux_terminal_command(cmd, NULL, "", only("kitty")), c("kitty", cmd)))
stopifnot(identical(linux_terminal_command(cmd, NULL, "", only("xfce4-terminal")),
                    c("xfce4-terminal", "-x", cmd)))
# the TERMINAL variable comes first when it names a known program
stopifnot(identical(linux_terminal_command(cmd, NULL, "/usr/bin/alacritty", only("xterm", "alacritty")),
                    c("alacritty", "-e", cmd)))
# ... but not when that program is missing, or unknown
stopifnot(identical(linux_terminal_command(cmd, NULL, "alacritty", only("xterm")), c("xterm", "-e", cmd)))
stopifnot(identical(linux_terminal_command(cmd, NULL, "myterm", only("xterm")), c("xterm", "-e", cmd)))
# the user's own choice wins
stopifnot(identical(linux_terminal_command(cmd, c("tilix", "-e"), "", only("xterm")),
                    c("tilix", "-e", cmd)))
# none found
stopifnot(is.null(linux_terminal_command(cmd, NULL, "", only())))

## reading `ps -A -o pid=,stat=,comm=`
# linux / mac: lines as `ps` prints them there; p / tab: the table read
linux <- c("    1 Ss   systemd", "  812 Sl   rsession", " 9001 S    R", " 9002 Z    R",
           " 9003 R+   Rscript")
p <- parse_ps_output(linux)
stopifnot(identical(p$pid, c(1L, 812L, 9001L, 9003L)),          # 9002: zombie, gone
          identical(p$name, c("systemd", "rsession", "R", "Rscript")))
mac <- c("  501 S    /Applications/RStudio.app/Contents/Resources/app/bin/rsession-arm64",
         "  777 S    /Library/Frameworks/R.framework/Versions/4.4-arm64/Resources/bin/exec/R",
         "  778 S    /Applications/Some App.app/Contents/MacOS/Some App",
         "garbage line")
p <- parse_ps_output(mac)
stopifnot(identical(p$pid, c(501L, 777L, 778L)),
          identical(p$name, c("rsession-arm64", "R", "Some App")))
stopifnot(nrow(parse_ps_output(character(0))) == 0)
# alive / gone from such a table
tab <- parse_ps_output(linux)
stopifnot(identical(pids_alive(c(9001L, 9002L, 4L), names = c("R", "R", "R"), table = tab),
                    c(TRUE, FALSE, FALSE)))

## the Mac script file
d <- file.path(tempdir(), paste0("po_unix_", paste(sample(letters, 8), collapse = "")))
dir.create(d)
# d: a temporary folder; f: the script file; txt: its lines
# sh: a POSIX shell (if there is one); probe: a script that prints the
# words instead of running them; got: what it printed
f <- write_mac_command_file(d, words = c("/Library/R/bin/Rscript", "/x/monitor_main.R",
                                         "/Users/a/my runs/it's"))
txt <- readLines(f)
stopifnot(basename(f) == "monitor.command", txt[1] == "#!/bin/sh",
          startsWith(txt[length(txt)], "exec "), grepl("my runs/it's", txt[length(txt)], fixed = TRUE))
# a POSIX shell reads the three words back unchanged (space and ' in a folder name)
sh <- Sys.which("sh")
if (nzchar(sh)) {
  probe <- file.path(d, "probe.sh")
  writeLines(sub("^exec ", "printf '%s\\\\n' ", txt[length(txt)]), probe)
  got <- system2(sh, shQuote(probe), stdout = TRUE)
  stopifnot(identical(got, c("/Library/R/bin/Rscript", "/x/monitor_main.R", "/Users/a/my runs/it's")))
}

## where the monitor goes on Mac / Linux (stand-ins, nothing is opened)
# opened: which stand-in openers were called
# fake_window(), broken_window(), fake_bg(), fake_rstudio(): stand-ins for
# a terminal window, a missing terminal program, the background monitor
# and the RStudio Terminal pane
# go(): open_monitor() with these stand-ins (mode: the window setting;
# rstudio_ok / display_ok: is RStudio / a screen there; unix: Mac / Linux)
# r: open_monitor()'s result; msg: its messages
opened <- character(0)
fake_window <- function(log_dir) { opened <<- c(opened, "window"); NA_integer_ }
broken_window <- function(log_dir) stop("no terminal program found")
fake_bg <- function(log_dir) { opened <<- c(opened, "background"); 4321L }
fake_rstudio <- function(log_dir) { opened <<- c(opened, "rstudio"); "Terminal 1" }
go <- function(mode, rstudio_ok, open_window, display_ok, unix = TRUE) {
  opened <<- character(0)
  suppressMessages(open_monitor(d, mode, rstudio_ok, fake_rstudio, open_window,
                                unix = unix, display_ok = display_ok, open_background = fake_bg))
}
r <- go("auto", FALSE, fake_window, TRUE)           # desktop: a window
stopifnot(r$where == "window", identical(opened, "window"))
r <- go("auto", FALSE, fake_window, FALSE)          # server without screen: background
stopifnot(r$where == "background", r$pid == 4321L, identical(opened, "background"))
r <- go("auto", FALSE, broken_window, TRUE)         # no terminal program: background
stopifnot(r$where == "background", identical(opened, "background"))
r <- go("auto", TRUE, fake_window, FALSE)           # RStudio Server: its Terminal pane
stopifnot(r$where == "rstudio", identical(opened, "rstudio"))
r <- go("window", TRUE, fake_window, FALSE)         # "window" but no screen: background
stopifnot(r$where == "background")
# the window failing gives a message that says why
msg <- character(0)
withCallingHandlers(open_monitor(d, "auto", FALSE, fake_rstudio, broken_window, unix = TRUE,
                                 display_ok = TRUE, open_background = fake_bg),
                    message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
stopifnot(any(grepl("no terminal program", msg)))
# Windows is unchanged: the window, never the background
r <- go("auto", FALSE, function(log_dir) 99L, FALSE, unix = FALSE)
stopifnot(r$where == "window", r$pid == 99L)

## the background monitor draws nothing but still writes status.txt
write_run_info(d, list(run_name = "bg", engine = "nimble", log_dir = d, n_workers = 1,
                       start_time = "2026-12-07 10:00:00", main_pid = Sys.getpid(),
                       main_name = "", worker_pids = "", worker_name = "", refresh = 1,
                       stall_minutes = 60, bars_per_worker = NA, notify_on = "",
                       code_dir = "", monitor_pid = ""))
writeLines("[observer] log started", worker_log_file(d, 1))
write_marker(d, "done", "finished")
# out: what the monitor printed (must be nothing); st: its last status
out <- capture.output(st <- monitor_loop(d, max_cycles = 1, background = TRUE))
stopifnot(!length(out), file.exists(file.path(d, "status.txt")), st$state == "done")
# the saved memory has no copy of the logs (only the memory in the loop has)
saved <- readRDS(file.path(d, "monitor_state.rds"))
stopifnot(is.null(saved$workers[[1]]$last_text), !is.null(st$memory$workers[[1]]$last_text))

## a monitor that cannot read the run stops after max_failures tries
# (here: an engine without a reader, so every cycle fails)
d2 <- file.path(tempdir(), "unix_test_unreadable")
dir.create(d2, showWarnings = FALSE)
write_run_info(d2, list(run_name = "bad", engine = "no_such_engine", log_dir = d2, n_workers = 1,
                        start_time = "2026-12-07 10:00:00", main_pid = Sys.getpid(),
                        main_name = "", worker_pids = "", worker_name = "", refresh = 1,
                        stall_minutes = 60, bars_per_worker = NA, notify_on = "",
                        code_dir = "", monitor_pid = ""))
out <- capture.output(st <- monitor_loop(d2, background = TRUE, max_failures = 2))
stopifnot(is.null(st), !length(out))
unlink(d2, recursive = TRUE)

## the monitor command for the background (words, no shell quoting needed)
# w: the command's words
w <- monitor_words(d, "--background")
stopifnot(length(w) == 4, w[4] == "--background", basename(w[2]) == "monitor_main.R")

## run_detached really starts something (only where a POSIX shell is the system shell)
if (.Platform$OS.type != "windows") {
  # pid: the process id of the started program
  pid <- run_detached(c("sleep", "1"))
  stopifnot(!is.na(pid), isTRUE(pids_alive(pid)))
}

cat("test_unix.R: all passed\n")
