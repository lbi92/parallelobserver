# =============================================================================
# test_open_monitor.R - tests: where the monitor opens, and its command
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# Where the monitor opens (RStudio Terminal pane or own window) and the
# command it runs. Nothing is opened: the openers are replaced by stand-ins.
#
# What is inside (each "##" block is one group of checks):
#   open_monitor() with "auto", "rstudio", "window", "minimized"
#   the option parallelobserver.window (window_mode())
#   rstudio_terminal_available() outside RStudio
#   monitor_command(): one line that cmd, PowerShell and Git Bash can run;
#   a command with a quoted path is not sent to the RStudio tab
#   base64_encode() (for PowerShell's -EncodedCommand, Windows window) and
#   ps_quote() (text inside PowerShell's '...'; also in notify_popup())
#   write_utf16() (the screen file; closed also when writing fails)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("open_monitor")) library(parallelobserver)

# d: a fake log folder with a run_info.dcf
d <- file.path(tempdir(), paste0("po_open_", paste(sample(letters, 8), collapse = "")))
dir.create(d)
write_run_info(d, list(run_name = "test", engine = "nimble", log_dir = d, n_workers = 1,
                       start_time = "2026-12-07 10:00:00", main_pid = 1, main_name = "",
                       worker_pids = "", worker_name = "", refresh = 30,
                       stall_minutes = 60, bars_per_worker = NA, notify_on = "",
                       code_dir = package_code_dir()))

# These checks are about the choice between the RStudio tab and an own
# window, so they run as on Windows (unix = FALSE) on every system: on Mac /
# Linux without a screen the real background monitor would start otherwise.
# (The Mac / Linux choices are tested in test_unix.R.)
# opened: which stand-in openers were called, in order
# fake_rstudio() / fake_window(): stand-ins for opening the RStudio
# Terminal pane / an own window (they only note that they were called)
# broken_rstudio(): a Terminal pane that fails
# quiet(): run expr without its messages
# r: what open_monitor() returns (where, pid); msg: the messages it gave
opened <- character(0)
fake_rstudio <- function(log_dir) { opened <<- c(opened, "rstudio"); "Terminal 1" }
fake_window <- function(log_dir) { opened <<- c(opened, "window"); 1234L }
broken_rstudio <- function(log_dir) stop("no terminal")
quiet <- function(expr) suppressMessages(expr)

## "auto": RStudio Terminal pane when available, else own window
r <- quiet(open_monitor(d, "auto", rstudio_ok = TRUE, fake_rstudio, fake_window, unix = FALSE))
stopifnot(r$where == "rstudio", is.na(r$pid), identical(opened, "rstudio"))
opened <- character(0)
r <- quiet(open_monitor(d, "auto", rstudio_ok = FALSE, fake_rstudio, fake_window, unix = FALSE))
stopifnot(r$where == "window", r$pid == 1234L, identical(opened, "window"))

## the Terminal pane fails -> own window, with a message
opened <- character(0)
msg <- character(0)
r <- withCallingHandlers(open_monitor(d, "auto", rstudio_ok = TRUE, broken_rstudio, fake_window, unix = FALSE),
                         message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
stopifnot(r$where == "window", identical(opened, "window"), any(grepl("no terminal", msg)))

## "rstudio" outside RStudio -> own window, with a message
opened <- character(0)
msg <- character(0)
r <- withCallingHandlers(open_monitor(d, "rstudio", rstudio_ok = FALSE, fake_rstudio, fake_window, unix = FALSE),
                         message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
stopifnot(r$where == "window", any(grepl("not available", msg)))

## "window" / "minimized": own window even in RStudio
for (m in c("window", "minimized")) {
  opened <- character(0)
  r <- quiet(open_monitor(d, m, rstudio_ok = TRUE, fake_rstudio, fake_window, unix = FALSE))
  stopifnot(r$where == "window", identical(opened, "window"))
}

## option values
# old: the option's value before, set back at the end
old <- options(parallelobserver.window = NULL)
stopifnot(window_mode() == "auto")
options(parallelobserver.window = "minimized"); stopifnot(window_mode() == "minimized")
options(parallelobserver.window = "nonsense")
stopifnot(suppressWarnings(window_mode()) == "auto")
options(old)

## outside RStudio (Rscript) the Terminal pane is not available
if (!identical(Sys.getenv("RSTUDIO"), "1")) stopifnot(!rstudio_terminal_available())

## the command: Rscript monitor_main.R <log_dir>, readable by cmd, PowerShell
## and Git Bash on Windows (no spaces, no backslashes, no quotes)
# cmd: the command; words: its three words (scan() reads them like a shell,
# without the quotes Mac / Linux put around paths); long: the words as long
# paths
cmd <- monitor_command(d)
words <- scan(text = cmd, what = "", quiet = TRUE)
# (on Windows the words are short 8.3 names; normalizePath() gives the long ones)
long <- normalizePath(gsub('"', "", words), winslash = "/")
stopifnot(length(words) == 3, grepl("Rscript", basename(long[1]), ignore.case = TRUE),
          basename(long[2]) == "monitor_main.R", long[3] == normalizePath(d, winslash = "/"))
# the RStudio tab's command: the same plus --rstudio
cmd_rs <- monitor_command(d, rstudio = TRUE)
stopifnot(identical(cmd_rs, paste(cmd, "--rstudio")))
if (.Platform$OS.type == "windows") {
  # a word is in quotes only when its short path needs them (e.g. a
  # non-English letter in the user name without a short name); bare: the
  # words without quotes
  bare <- gsub('"', "", words)
  stopifnot(!grepl("\\", cmd, fixed = TRUE),
            !grepl('"', words) | grepl("[^A-Za-z0-9_./:~+-]", bare))
  stopifnot(file.exists(bare[1]), file.exists(bare[2]), dir.exists(bare[3]))
  # a folder with a space in its name still gives one word
  # sp: a folder with a space; w: its word in a command
  sp <- file.path(tempdir(), "with space")
  dir.create(sp, showWarnings = FALSE)
  w <- command_word(sp)
  stopifnot(dir.exists(gsub('"', "", w)), length(strsplit(w, " ")[[1]]) == 1 || grepl('^".*"$', w))
  # a folder with characters a shell treats specially keeps them in its
  # short name, so it is quoted (and then not sent to the RStudio tab)
  for (name in c("R&D", "fit(2)")) {
    sp <- file.path(tempdir(), name)
    dir.create(sp, showWarnings = FALSE)
    w <- command_word(sp)
    stopifnot(grepl('^".*"$', w), dir.exists(gsub('"', "", w)))
  }
}
# a command with a quoted path is not sent to the RStudio tab (PowerShell
# would not run it): an error, so open_monitor() uses its own window
msg <- tryCatch({ launch_monitor_rstudio(d, cmd = '"C:/Program Files/R/bin/Rscript.exe" x'); "" },
                error = conditionMessage)
stopifnot(grepl("contains a space, a non-English letter", msg))

## text inside PowerShell's '...': every kind of single quote is doubled
# (also the typographic ones R uses in messages, U+2018 to U+201B)
stopifnot(identical(ps_quote("it's"), "it''s"),
          identical(ps_quote("no package called \u2018x\u2019"),
                    "no package called \u2018\u2018x\u2019\u2019"),
          identical(ps_quote("\u201a\u201b"), "\u201a\u201a\u201b\u201b"),
          identical(ps_quote("plain"), "plain"))
# the pop-up function carries its own copy of ps_quote() (it runs in the
# monitor's process, maybe without this package)
f <- notify_popup()
stopifnot(is.function(get("ps_quote", envir = environment(f))),
          identical(parent.env(environment(f)), globalenv()))

## the screen file: UTF-16 with a byte order mark; the file is closed also
## when writing fails (f: a file; n: open connections before; bad: a file
## in a folder that does not exist)
f <- tempfile()
write_utf16(f, "a\u00e9")
stopifnot(identical(readBin(f, "raw", 10), as.raw(c(0xff, 0xfe, 0x61, 0x00, 0xe9, 0x00))))
n <- nrow(showConnections())
bad <- file.path(tempdir(), "po_no_such_folder", "x.txt")   # cannot be opened
stopifnot(inherits(try(suppressWarnings(write_utf16(bad, "a")), silent = TRUE), "try-error"))
stopifnot(nrow(showConnections()) == n)
# a failure while writing (not opening): the file is closed too
stopifnot(inherits(try(write_utf16(f, character(0)), silent = TRUE), "try-error"),
          nrow(showConnections()) == n)

## base64 for PowerShell
stopifnot(base64_encode(charToRaw("Man")) == "TWFu", base64_encode(charToRaw("Ma")) == "TWE=",
          base64_encode(charToRaw("M")) == "TQ==")

cat("test_open_monitor.R: all passed\n")
