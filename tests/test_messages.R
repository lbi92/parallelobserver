# =============================================================================
# test_messages.R - tests: the workers' messages, chain labels, short runs
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# nimble's notes and warnings in the monitor, and short runs without a
# progress bar. Fake logs in the format nimble writes (taken from a real
# run); no processes are started.
#
# What is inside (each "##" block is one group of checks):
#   reading nimble's messages (nimble_messages())
#   a short run without a progress bar
#   chain labels: the run's chain numbers instead of nimble's "chain 1"
#   the same message on several workers is shown once ("workers 1-4")
#   show_notes / max_messages, stored with the run and overridden
#   a run so short that no bar was seen is shown as finished
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("run_status")) library(parallelobserver)

# ruler: the first line of nimble's progress bar
ruler <- "|-------------|-------------|-------------|-------------|"
# Make a fake log folder with a run_info.dcf (no processes, no logs yet).
# n: number of workers; show_notes, max_messages: the run's message
# settings (NULL: not stored, as in older versions); bars_total: bars of
# the whole run (NA: unknown). Returns the folder (d).
fake_run <- function(n, show_notes = NULL, max_messages = NULL, bars_total = NA) {
  d <- file.path(tempdir(), paste0("po_msg_", paste(sample(letters, 8), collapse = "")))
  dir.create(d)
  info <- list(run_name = "msg", engine = "nimble", log_dir = d, n_workers = n,
               start_time = "2026-12-08 10:00:00", main_pid = 1, main_name = "",
               worker_pids = "", worker_name = "", refresh = 30, stall_minutes = 60,
               bars_per_worker = NA, bars_total = bars_total, notify_on = "", code_dir = "")
  if (!is.null(show_notes)) info$show_notes <- if (show_notes) "TRUE" else "FALSE"
  if (!is.null(max_messages)) info$max_messages <- max_messages
  write_run_info(d, info)
  d
}
# put(): write text txt as the whole log of worker k in folder d
put <- function(d, k, txt) writeLines(txt, worker_log_file(d, k), sep = "")
# at(): the time `min` minutes after the fake run's start
at <- function(min) as.POSIXct("2026-12-08 10:00:00") + min * 60
# head_lines(): the first lines a log of worker k has in a nimbleMCMC_parallel()
# run (log started, "this worker runs chain k", an R warning)
head_lines <- function(k) paste0(
  "[observer] 2026-12-08 10:00:01 worker ", k, " pid 1", k, " log started\n",
  "[observer] this worker runs chain ", k, "\n\n",
  "[observer] 2026-12-08 10:00:02 WARNING: package 'nimble' was built under R version 4.5.3\n")
# model_lines: what nimble prints while building and compiling a model
model_lines <- paste0(
  "Defining model\n",
  "  [Note] 'nspecies' is provided in 'constants' but not used in the model code and is being ignored.\n",
  "  [Note] Registering 'dHN' as a distribution based on its use in BUGS code.\n",
  "Building model\n",
  "  [Note] This model is not fully initialized. This is not an error.\n",
  "         To see which variables are not initialized, use model$initializeInfo().\n",
  "         For more information on model initialization, see help(modelInitialization).\n",
  "Checking model calculations\n",
  "  [Warning] Infinite values were detected in model variable: logProb_y.\n",
  "Compiling\n",
  "  [Note] This may take a minute.\n")

## reading nimble's messages
# m: the messages found (type and text); r: a reader's result
m <- nimble_messages(paste0(model_lines,
  "Run-time warning: matrix used in call to nimEigen() has a complex eigenvalue\n",
  "Warning message:\npackage 'nimble' was built under R version 4.5.3\n"))
stopifnot(identical(m$type, c("NOTE", "NOTE", "NOTE", "WARNING", "NOTE", "WARNING")))
stopifnot(m$message[3] == paste("This model is not fully initialized. This is not an error.",
                                "To see which variables are not initialized, use model$initializeInfo().",
                                "For more information on model initialization, see help(modelInitialization)."))
stopifnot(m$message[4] == "Infinite values were detected in model variable: logProb_y.",
          startsWith(m$message[6], "Run-time warning: matrix"))
stopifnot(nrow(nimble_messages("Compiling\nrunning chain 1...\n")) == 0)

## a short run: no progress bar, but "running chain 1..." shows sampling
r <- read_nimble(paste0(model_lines, "running chain 1...\n"))
stopifnot(r$phase == "sampling", !nrow(r$bars), grepl("chain 1 - sampling \\(no progress bar\\)", r$note))
stopifnot(read_nimble(model_lines)$phase == "preparing")

## nimble counts the chains of each runMCMC() call from 1; the line written by
## nimbleMCMC_parallel() gives the run's chain numbers of the worker
## (run_status() takes the [observer] lines out before the reader sees the
## text, so this is checked through run_status(), as the monitor uses it)
# bar_of(): nimble's progress bar with n marks so far
# d: the fake run's folder; s: its status; txt: the status screen as lines
bar_of <- function(n) paste0(ruler, "\n|", strrep("-", n))
d <- fake_run(4)
put(d, 1, paste0(head_lines(1), model_lines, "running chain 1...\n", bar_of(10)))
put(d, 2, paste0(head_lines(2), model_lines, "running chain 1...\n", bar_of(10)))   # worker 2 runs chain 2
# worker 3 ran chain 1, then took chain 3 (each chain its own runMCMC() call)
put(d, 3, paste0("[observer] this worker runs chain 1\n", "running chain 1...\n", bar_of(55), "|\n",
                 "[observer] this worker runs chain 3\n", "running chain 1...\n", bar_of(5)))
put(d, 4, paste0("[observer] this worker runs chain 4\r\nrunning chain 1...\r\n"))   # no bar; Windows line ends
s <- run_status(d, now = at(1), check_processes = FALSE)
txt <- format_status(s, ascii = TRUE)
stopifnot(any(grepl("^worker 1 +chain 1 ", txt)), any(grepl("^worker 2 +chain 2 ", txt)),
          any(grepl("^worker 3 +chain 3 ", txt)), any(grepl("chain 4 - sampling \\(no progress bar\\)", txt)))
# the user's own code (no [observer] chain line): as nimble says
stopifnot(identical(relabel_chains(read_nimble(paste0("running chain 2...\n", bar_of(3))), NULL)$bars$label,
                    "chain 2"),
          is.null(worker_chain_ids("running chain 1...\n")),
          identical(worker_chain_ids(paste0("[observer] this worker runs chain 2\n...\n",
                                            "[observer] this worker runs chain 5\n")), c(2L, 5L)))
# both bars of worker 3: chain 1, then chain 3
stopifnot(identical(s$workers$label[3], "chain 3"))

## 4 workers print the same notes: shown once, "workers 1-4"; notes hidden by default
d <- fake_run(4, bars_total = 4)
for (k in 1:4) put(d, k, paste0(head_lines(k), model_lines, "running chain 1...\n"))
s <- run_status(d, now = at(1), check_processes = FALSE)
txt <- format_status(s, ascii = TRUE)
stopifnot(all(s$workers$phase == "sampling"),
          all(sapply(1:4, function(k)         # each worker its own chain (head_lines: chain k)
            any(grepl(paste0("^worker ", k, " .*chain ", k, " - sampling \\(no progress bar\\)"), txt)))))
stopifnot(sum(grepl("built under R version", txt)) == 1,              # once, not 4 times
          any(grepl("workers 1-4 .*WARNING .*built under", txt)),
          any(grepl("workers 1-4 .*WARNING .*Infinite values", txt)),  # nimble warning: always shown
          !any(grepl("NOTE", txt)),                                    # notes off by default
          any(grepl("notes hidden; show_notes = TRUE shows them", txt)))
txt <- format_status(s, ascii = TRUE, show_notes = TRUE)
stopifnot(sum(grepl("NOTE", txt)) == 4, any(grepl("workers 1-4 .*NOTE .*not fully initialized", txt)))
# the setting stored with the run, and overriding it in run_status()
d2 <- fake_run(1, show_notes = TRUE)
put(d2, 1, paste0(head_lines(1), model_lines))
stopifnot(sum(grepl("NOTE", format_status(run_status(d2, check_processes = FALSE), ascii = TRUE))) == 4)
stopifnot(!any(grepl("NOTE", format_status(run_status(d2, check_processes = FALSE, show_notes = FALSE),
                                           ascii = TRUE))))
# a run from an older version (no settings stored): notes off, 30 messages
# info: the run's settings as read back
info <- read_run_info(d)
stopifnot(identical(info$show_notes, FALSE), info$max_messages == 30)

## different workers, different messages: "workers 1, 3"
d <- fake_run(3)
put(d, 1, "  [Warning] only on 1 and 3\n"); put(d, 2, "Compiling\n"); put(d, 3, "  [Warning] only on 1 and 3\n")
txt <- format_status(run_status(d, check_processes = FALSE), ascii = TRUE)
stopifnot(any(grepl("workers 1, 3 .*only on 1 and 3", txt)))

## at most max_messages lines: errors first, then warnings, then the newest notes
d <- fake_run(1, show_notes = TRUE, max_messages = 30)
# notes: 40 nimble notes; msg_lines: the message lines on the screen
notes <- paste0("  [Note] note number ", 1:40, "\n", collapse = "")
put(d, 1, paste0(notes, "  [Warning] a warning\n",
                 "\n[observer] 2026-12-08 10:05:00 ERROR: boom\n"))
txt <- format_status(run_status(d, now = at(6), check_processes = FALSE), ascii = TRUE)
msg_lines <- grep("^  worker 1 ", txt, value = TRUE)
stopifnot(length(msg_lines) == 30, grepl("ERROR +boom", msg_lines[1]), grepl("WARNING +a warning", msg_lines[2]),
          grepl("note number 13$", msg_lines[3]), grepl("note number 40$", msg_lines[30]),   # newest 28 notes
          any(grepl("12 more not shown; all of them: status.txt", txt)))
stopifnot(length(grep("^  worker 1 ", format_status(run_status(d, check_processes = FALSE), ascii = TRUE,
                                                     max_messages = Inf), value = TRUE)) == 42)
stopifnot(length(grep("^  worker 1 ", format_status(run_status(d, check_processes = FALSE, max_messages = 5),
                                                     ascii = TRUE), value = TRUE)) == 5)
# long messages are cut on screen, not in the full text
# long: a message of 300 characters
long <- paste(rep("x", 300), collapse = "")
put(d, 1, paste0("  [Warning] ", long, "\n"))
s <- run_status(d, check_processes = FALSE)
stopifnot(any(grepl("x\\.\\.\\.$", format_status(s, ascii = TRUE))),
          any(grepl(paste0(long, "$"), format_status(s, ascii = TRUE, width = Inf))))
stopifnot(inherits(try(check_message_settings("yes", 30), silent = TRUE), "try-error"),
          inherits(try(check_message_settings(TRUE, -1), silent = TRUE), "try-error"),
          isTRUE(check_message_settings(TRUE, Inf)))

## a run so short that no bar was ever seen: when it is done, all at 100%
d <- fake_run(4, bars_total = 4)
for (k in 1:4) put(d, k, paste0(head_lines(k), model_lines, "running chain 1...\n"))
# no bar, sampling: not "busy" for stopCluster (it cannot be judged), so a
# normal end is recorded as done, not as stopped early
stopifnot(length(unfinished_workers(d)) == 0)
write_marker(d, "done", "cluster stopped")
s <- run_status(d, now = at(2), check_processes = FALSE)
txt <- format_status(s, ascii = TRUE)
stopifnot(s$state == "done", all(s$workers$fraction == 1), s$overall == 1,
          sum(grepl("100%.*finished$", txt)) == 4, any(grepl("overall 100%  \\(all finished\\)", txt)),
          !any(grepl("preparing", txt)))
# ... but a worker with an error is not shown as finished
d <- fake_run(2, bars_total = 2)
put(d, 1, paste0(head_lines(1), "running chain 1...\n"))
put(d, 2, paste0(head_lines(2), "running chain 2...\n\n[observer] 2026-12-08 10:01:00 ERROR: boom\n"))
write_marker(d, "done", "cluster stopped")
s <- run_status(d, now = at(2), check_processes = FALSE)
stopifnot(s$workers$fraction[1] == 1, s$workers$fraction[2] == 0, s$overall < 1)
# a bar that was seen part-way and then the run ended normally: 100% too
d <- fake_run(1, bars_total = 1)
put(d, 1, paste0(head_lines(1), "running chain 1...\n", ruler, "\n|", strrep("-", 10)))
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(abs(s$overall - 10 / 55) < 1e-9)
write_marker(d, "done", "finished")
s <- run_status(d, state = s$memory, now = at(2), check_processes = FALSE)
stopifnot(s$overall == 1, s$workers$fraction == 1)

cat("test_messages.R: all passed\n")
