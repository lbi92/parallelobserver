# Where the monitor opens (RStudio Terminal pane or own window) and the
# command it runs. Nothing is opened: the openers are replaced by stand-ins.
if (!exists("open_monitor")) library(parallelobserver)

d <- file.path(tempdir(), paste0("po_open_", paste(sample(letters, 8), collapse = "")))
dir.create(d)
write_run_info(d, list(run_name = "test", engine = "nimble", log_dir = d, n_workers = 1,
                       start_time = "2026-12-07 10:00:00", main_pid = 1, main_name = "",
                       worker_pids = "", worker_name = "", refresh = 30,
                       stall_minutes = 60, bars_per_worker = NA, notify_on = "",
                       code_dir = package_code_dir(), monitor_pid = ""))

opened <- character(0)
fake_rstudio <- function(log_dir) { opened <<- c(opened, "rstudio"); "Terminal 1" }
fake_window <- function(log_dir) { opened <<- c(opened, "window"); 1234L }
broken_rstudio <- function(log_dir) stop("no terminal")
quiet <- function(expr) suppressMessages(expr)

## "auto": RStudio Terminal pane when available, else own window
r <- quiet(open_monitor(d, "auto", rstudio_ok = TRUE, fake_rstudio, fake_window))
stopifnot(r$where == "rstudio", is.na(r$pid), identical(opened, "rstudio"))
opened <- character(0)
r <- quiet(open_monitor(d, "auto", rstudio_ok = FALSE, fake_rstudio, fake_window))
stopifnot(r$where == "window", r$pid == 1234L, identical(opened, "window"))

## the Terminal pane fails -> own window, with a message
opened <- character(0)
msg <- character(0)
r <- withCallingHandlers(open_monitor(d, "auto", rstudio_ok = TRUE, broken_rstudio, fake_window),
                         message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
stopifnot(r$where == "window", identical(opened, "window"), any(grepl("no terminal", msg)))

## "rstudio" outside RStudio -> own window, with a message
opened <- character(0)
msg <- character(0)
r <- withCallingHandlers(open_monitor(d, "rstudio", rstudio_ok = FALSE, fake_rstudio, fake_window),
                         message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
stopifnot(r$where == "window", any(grepl("not available", msg)))

## "window" / "minimized": own window even in RStudio
for (m in c("window", "minimized")) {
  opened <- character(0)
  r <- quiet(open_monitor(d, m, rstudio_ok = TRUE, fake_rstudio, fake_window))
  stopifnot(r$where == "window", identical(opened, "window"))
}

## option values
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
cmd <- monitor_command(d)
words <- strsplit(cmd, " ", fixed = TRUE)[[1]]
# (on Windows the words are short 8.3 names; normalizePath() gives the long ones)
long <- normalizePath(gsub('"', "", words), winslash = "/")
stopifnot(length(words) == 3, grepl("Rscript", basename(long[1]), ignore.case = TRUE),
          basename(long[2]) == "monitor_main.R", long[3] == normalizePath(d, winslash = "/"))
# the RStudio tab's command: the same plus --rstudio
cmd_rs <- monitor_command(d, rstudio = TRUE)
stopifnot(identical(cmd_rs, paste(cmd, "--rstudio")))
if (.Platform$OS.type == "windows") {
  stopifnot(!grepl("\\", cmd, fixed = TRUE), !grepl('"', cmd, fixed = TRUE))
  stopifnot(file.exists(words[1]), file.exists(words[2]), dir.exists(words[3]))
  # a folder with a space in its name still gives one word
  sp <- file.path(tempdir(), "with space")
  dir.create(sp, showWarnings = FALSE)
  w <- command_word(sp)
  stopifnot(dir.exists(gsub('"', "", w)), length(strsplit(w, " ")[[1]]) == 1 || grepl('^".*"$', w))
}

cat("test_open_monitor.R: all passed\n")
