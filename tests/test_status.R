# =============================================================================
# test_status.R - tests: run_status() on fake log folders
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# run_status() on a fake log folder: timing, time left, bars per worker,
# errors, markers, and many workers. No processes are started.
#
# What is inside (each "##" block is one group of checks):
#   progress and time left of 3 workers; a stalled worker
#   errors in a log; the done / error / interrupted markers and which wins;
#   a marker file that is still empty
#   unfinished_workers(); a failed worker
#   several bars per worker ("chunks"); 40 workers
#   pids_alive(); a log that cannot be read; a log with a zero byte or
#   with invalid UTF-8
#   workers started by a sampler package (monitored_run, bars_total)
#   notifications: current_events(), each sent once (also after reopening)
#   a reader added with register_reader() reaches the monitor (reader.rds)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("run_status")) library(parallelobserver)

# ruler: the first line of nimble's progress bar
ruler <- "|-------------|-------------|-------------|-------------|"
# Make a fake log folder with a run_info.dcf (no processes, no logs yet).
# n: number of workers; B: bars per worker (NA: unknown).
# Returns the folder (d).
fake_run <- function(n, B = NA) {
  d <- file.path(tempdir(), paste0("po_test_", paste(sample(letters, 8), collapse = "")))
  dir.create(d)
  write_run_info(d, list(run_name = "test", engine = "nimble", log_dir = d, n_workers = n,
                         start_time = "2026-12-07 10:00:00", main_pid = 1, main_name = "",
                         worker_pids = "", worker_name = "", refresh = 30,
                         stall_minutes = 60, bars_per_worker = B, notify_on = "",
                         code_dir = ""))
  d
}
# put(): write text txt as the whole log of worker k in folder d
put <- function(d, k, txt) writeLines(txt, worker_log_file(d, k), sep = "")
# t0: the fake run's start; at(): the time `min` minutes after it
t0 <- as.POSIXct("2026-12-07 10:00:00")
at <- function(min) t0 + min * 60

## 3 workers, one bar each
# d: the fake run's folder; s / s2: its status (the next call gets the
# monitor's memory s$memory, as the monitor does); txt: the status screen
d <- fake_run(3)
for (k in 1:3) put(d, k, "Compiling\n")
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(all(s$workers$phase == "preparing"), s$state == "running", is.na(s$left_secs))

for (k in 1:3) put(d, k, paste0("Compiling\n", ruler, "\n|"))
s <- run_status(d, state = s$memory, now = at(10), check_processes = FALSE)
stopifnot(all(s$workers$phase == "sampling"), all(s$workers$marks == 0))

# after 11 more minutes: worker 1 has 11 marks (1 min/mark), worker 2: 5, worker 3: 11
put(d, 1, paste0("Compiling\n", ruler, "\n|", strrep("-", 11)))
put(d, 2, paste0("Compiling\n", ruler, "\n|", strrep("-", 5)))
put(d, 3, paste0("Compiling\n", ruler, "\n|", strrep("-", 11)))
s <- run_status(d, state = s$memory, now = at(21), check_processes = FALSE)
# worker 2: 11 min / 5 marks = 2.2 min per mark, 50 left -> 110 min
stopifnot(abs(s$workers$left_secs[2] - 110 * 60) < 1,
          abs(s$workers$left_secs[1] - 44 * 60) < 1,
          abs(s$left_secs - 110 * 60) < 1, !s$rough)
stopifnot(abs(s$overall - mean(c(11, 5, 11) / 55)) < 1e-9)

## stall: no change for 61 min on worker 2
s2 <- run_status(d, state = s$memory, now = at(21 + 61), check_processes = FALSE)
stopifnot(s2$workers$stalled[2], any(grepl("may be stuck", s2$alerts)))

## error line in a log, then done marker
put(d, 3, paste0("Compiling\n", ruler, "\n|", strrep("-", 11),
                 "\n[observer] 2026-12-07 10:22:00 ERROR: boom\n"))
s <- run_status(d, state = s$memory, now = at(22), check_processes = FALSE)
stopifnot(nrow(s$errors) == 1, s$errors$worker == 3, s$errors$message == "boom",
          s$workers$marks[3] == 11)
write_marker(d, "done", "cluster stopped")
s <- run_status(d, state = s$memory, now = at(23), check_processes = FALSE)
stopifnot(s$state == "done")
txt <- format_status(s, ascii = TRUE)
stopifnot(any(grepl("STATUS: DONE - with errors", txt)), any(grepl("boom", txt)))

## error marker from run_with_monitor
d <- fake_run(1)
write_marker(d, "error", "one node produced an error: boom")
s <- run_status(d, now = at(5), check_processes = FALSE)
stopifnot(s$state == "error", grepl("boom", s$alerts[1]))
# the cluster is stopped after the error too: error must still win
write_marker(d, "done", "cluster stopped")
s <- run_status(d, now = at(6), check_processes = FALSE)
stopifnot(s$state == "error")

## stopped before the chains finished (Esc / Stop button)
d <- fake_run(2)
put(d, 1, paste0(ruler, "\n|", strrep("-", 20)))
put(d, 2, paste0(ruler, "\n|", strrep("-", 30)))
stopifnot(identical(unfinished_workers(d), 1:2))
write_marker(d, "interrupted", "stopped by the user (Esc / Stop button)")
write_marker(d, "done", "cluster stopped")   # must not win
s <- run_status(d, now = at(9), check_processes = FALSE)
stopifnot(s$state == "interrupted", grepl("before the chains finished", s$alerts[1]))
txt <- format_status(s, ascii = TRUE)
stopifnot(any(grepl("STATUS: STOPPED BEFORE THE CHAINS FINISHED \\(at 45%\\)", txt)),
          any(grepl("worker 1 .* stopped$", txt)))
# ... but an error still wins over it
write_marker(d, "error", "boom")
stopifnot(run_status(d, now = at(10), check_processes = FALSE)$state == "error")
# a marker file that is still empty (being written) does not count yet
d <- fake_run(1)
file.create(marker_file(d, "error"))
stopifnot(is.null(read_marker(d, "error")),
          run_status(d, now = at(1), check_processes = FALSE)$state == "running")

## unfinished_workers: finished bars, spare workers, chunks
d <- fake_run(3)
put(d, 1, paste0(ruler, "\n|", strrep("-", 55), "|\n"))
put(d, 2, paste0(ruler, "\n|", strrep("-", 55), "|\n"))
put(d, 3, "[observer] 2026-12-07 10:00:00 worker 3 pid 1 log started\n")   # spare worker
stopifnot(length(unfinished_workers(d)) == 0)
d <- fake_run(2, B = 2)
put(d, 1, paste0(ruler, "\n|", strrep("-", 55), "|\n"))   # 1 of 2 chunks done
put(d, 2, paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|", strrep("-", 55), "|\n"))
stopifnot(identical(unfinished_workers(d), 1L))

## a worker that failed (error, no bar running) is marked as failed
d <- fake_run(2)
put(d, 1, paste0(ruler, "\n|", strrep("-", 5)))
put(d, 2, "Compiling\n\n[observer] 2026-12-07 10:01:00 ERROR: simulated failure\n")
s <- run_status(d, now = at(2), check_processes = FALSE)
stopifnot(identical(s$workers$failed, c(FALSE, TRUE)))
stopifnot(any(grepl("ERROR \\(see below\\)", format_status(s, ascii = TRUE))))

## chunks: 3 bars per worker
d <- fake_run(2, B = 3)
put(d, 1, paste0(ruler, "\n|")); put(d, 2, paste0(ruler, "\n|"))
s <- run_status(d, now = at(0), check_processes = FALSE)
put(d, 1, paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|"))
put(d, 2, paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|"))
s <- run_status(d, state = s$memory, now = at(55), check_processes = FALSE)
stopifnot(all(s$workers$bars_done == 1), abs(s$overall - 1/3) < 1e-9)
put(d, 1, paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|", strrep("-", 11)))
put(d, 2, paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|", strrep("-", 11)))
s <- run_status(d, state = s$memory, now = at(66), check_processes = FALSE)
# current bar: 44 left at 1 min = 44 min; plus one more bar of ~55 min
stopifnot(abs(s$left_secs - (44 + 55) * 60) < 1,
          abs(s$overall - (1 + 11/55) / 3) < 1e-9)
txt <- format_status(s, ascii = TRUE)
stopifnot(any(grepl("bar 2/3", txt)))

## many workers (no limit on the number of chains)
d <- fake_run(40)
for (k in 1:40) put(d, k, paste0(ruler, "\n|", strrep("-", k %% 56)))
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(nrow(s$workers) == 40, length(format_status(s, ascii = TRUE)) >= 44)

## process check: this process is alive, a made-up pid is not
# alive: TRUE / FALSE per process id
alive <- pids_alive(c(Sys.getpid(), 999999L))
stopifnot(identical(alive, c(TRUE, FALSE)))

## a log that cannot be read right now -> last version is used, no error
# ns: where run_status() finds read_text(); real_read_text: the real one,
# put back afterwards (meanwhile every read fails, so the 9 marks written
# now are not seen and the 7 from the last read are used)
d <- fake_run(1)
put(d, 1, paste0(ruler, "\n|", strrep("-", 7)))
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(s$workers$marks == 7)
ns <- environment(run_status)
real_read_text <- get("read_text", envir = ns)
if (bindingIsLocked("read_text", ns)) unlockBinding("read_text", ns)
put(d, 1, paste0(ruler, "\n|", strrep("-", 9)))
assign("read_text", function(f, tries = 3) NULL, envir = ns)
s2 <- tryCatch(run_status(d, state = s$memory, now = at(2), check_processes = FALSE),
               finally = assign("read_text", real_read_text, envir = ns))
stopifnot(s2$workers$marks == 7)

## a log with a zero byte in it (e.g. after a crash): read without it
d <- fake_run(1)
con <- file(worker_log_file(d, 1), "wb")
writeBin(c(charToRaw(ruler), as.raw(0), charToRaw(paste0("\n|", strrep("-", 4)))), con)
close(con)
stopifnot(run_status(d, now = at(1), check_processes = FALSE)$workers$marks == 4)

## a log ending in half a character (not valid UTF-8): read, no error
# con: the log file, written byte by byte
d <- fake_run(1)
con <- file(worker_log_file(d, 1), "wb")
writeBin(c(charToRaw(paste0(ruler, "\n|", strrep("-", 9))), as.raw(c(0xe2, 0x96))), con)
close(con)
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(s$workers$marks == 9)
stopifnot(validEnc(read_text(worker_log_file(d, 1))))

## workers started by a sampler package (monitored_run): counted from the
## logs, process ids read from the first log line; bars_total = 3 chains
## on 2 workers (worker 2 gets the third chain)
d <- file.path(tempdir(), paste0("po_test_", paste(sample(letters, 8), collapse = "")))
dir.create(d)
write_run_info(d, list(run_name = "dyn", engine = "stan", log_dir = d, n_workers = NA,
                       start_time = "2026-12-07 10:00:00", main_pid = 1, main_name = "",
                       worker_pids = "", worker_name = "", dynamic_workers = "TRUE",
                       refresh = 30, stall_minutes = 60, bars_per_worker = NA,
                       bars_total = 3, notify_on = "", code_dir = ""))
s <- run_status(d, now = at(0), check_processes = FALSE)
stopifnot(nrow(s$workers) == 0, s$overall == 0, is.na(s$left_secs))
stopifnot(any(grepl("waiting for the sampler", format_status(s, ascii = TRUE))))
# it(): rstan's line for iteration i of n of chain ch
# head_line(): the first line of the log of worker k with process id pid
# done_chain(): the last iteration of chain ch and its "(Total)" line
it <- function(ch, i, n = 1000) sprintf("Chain %d: Iteration: %d / %d [%3.0f%%]  (Warmup)\n", ch, i, n, 100 * i / n)
head_line <- function(k, pid) sprintf("[observer] 2026-12-07 10:00:00 worker %d pid %d log started\n", k, pid)
put(d, 1, paste0(head_line(1, 4242), "SAMPLING FOR MODEL 'm' NOW (CHAIN 1).\n", it(1, 1)))
put(d, 2, paste0(head_line(2, 4343), "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\n", it(2, 1)))
s <- run_status(d, state = s$memory, now = at(1), check_processes = FALSE)
stopifnot(nrow(s$workers) == 2, s$memory$workers[[1]]$pid == 4242,
          s$memory$workers[[2]]$pid == 4343, all(s$workers$label == c("chain 1", "chain 2")))
# 10 min later both at 500 / 1000 (1 iteration counted as 0 marks of 1000)
put(d, 1, paste0(head_line(1, 4242), "SAMPLING FOR MODEL 'm' NOW (CHAIN 1).\n", it(1, 1), it(1, 500)))
put(d, 2, paste0(head_line(2, 4343), "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\n", it(2, 1), it(2, 500)))
s <- run_status(d, state = s$memory, now = at(11), check_processes = FALSE)
# overall: 2 half chains of 3 chains; left: ~10 min for the running ones,
# plus the third chain (~20 min) on one of the 2 workers
stopifnot(abs(s$overall - 1 / 3) < 0.01, abs(s$left_secs - 30 * 60) < 30)
stopifnot(any(grepl("0 of 3 bars done", format_status(s, ascii = TRUE))))
# worker 2 finished chain 2 and started chain 3; worker 1 finished chain 1
done_chain <- function(ch) paste0(it(ch, 1000), sprintf("Chain %d:   20 seconds (Total)\n", ch))
put(d, 1, paste0(head_line(1, 4242), "SAMPLING FOR MODEL 'm' NOW (CHAIN 1).\n", it(1, 1), done_chain(1)))
put(d, 2, paste0(head_line(2, 4343), "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\n", it(2, 1), done_chain(2),
                 "SAMPLING FOR MODEL 'm' NOW (CHAIN 3).\n", it(3, 1), it(3, 250)))
s <- run_status(d, state = s$memory, now = at(21), check_processes = FALSE)
stopifnot(abs(s$overall - (2 + 0.25) / 3) < 0.01, !s$all_finished, s$workers$bar[2] == 2)
put(d, 2, paste0(head_line(2, 4343), "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\n", it(2, 1), done_chain(2),
                 "SAMPLING FOR MODEL 'm' NOW (CHAIN 3).\n", it(3, 1), done_chain(3)))
s <- run_status(d, state = s$memory, now = at(40), check_processes = FALSE)
stopifnot(s$overall == 1, s$all_finished)
stopifnot(identical(unfinished_workers(d), integer(0)))
# not all bars done -> interrupted is detected
put(d, 2, paste0(head_line(2, 4343), "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\n", it(2, 1), done_chain(2)))
stopifnot(length(unfinished_workers(d)) == 2)
## notifications: each event once, also after the monitor is reopened
# d: a finished run with an error in its log; notify.rds writes each
# event's type to sent.txt; ev: the events of the status now
d <- fake_run(1)
write_run_info(d, list(run_name = "test", engine = "nimble", log_dir = d, n_workers = 1,
                       start_time = "2026-12-07 10:00:00", main_pid = Sys.getpid(), main_name = "",
                       worker_pids = "", worker_name = "", refresh = 1, stall_minutes = 60,
                       bars_per_worker = NA, notify_on = "error stopped done", code_dir = ""))
put(d, 1, "[observer] 2026-12-07 10:00:00 worker 1 pid 1 log started\n\n[observer] 2026-12-07 10:01:00 ERROR: boom\n")
write_marker(d, "done", "finished")
ev <- current_events(run_status(d))
stopifnot(setequal(vapply(ev, `[[`, "", "type"), c("done", "error")),
          any(grepl("Worker 1: boom", vapply(ev, `[[`, "", "message"))))
saveRDS(function(event) cat(event$type, "\n", file = file.path(event$log_dir, "sent.txt"), append = TRUE),
        file.path(d, "notify.rds"))
invisible(monitor_loop(d, max_cycles = 1, background = TRUE))
invisible(monitor_loop(d, max_cycles = 1, background = TRUE))   # reopened: nothing new
stopifnot(setequal(trimws(readLines(file.path(d, "sent.txt"))), c("done", "error")),
          length(readLines(file.path(d, "sent.txt"))) == 2)
# a notify function that fails: the monitor goes on and says so in status.txt
unlink(file.path(d, "monitor_state.rds"))   # forget what was sent
saveRDS(function(event) stop("no mail server"), file.path(d, "notify.rds"))
invisible(monitor_loop(d, max_cycles = 1, background = TRUE))
stopifnot(any(grepl("notify function failed.*no mail server", readLines(file.path(d, "status.txt")))))

## a reader added with register_reader() reaches the monitor's process:
## the run saves it (reader.rds), and run_status() uses it when the
## engine is not registered in this session (as in the monitor)
# read_count: a reader that counts "step" lines (out of 4); info: the
# fake run's settings for start_monitor()
read_count <- function(text) {
  n <- lengths(regmatches(text, gregexpr("step", text)))
  list(phase = "sampling", bars = data.frame(label = "", marks = n, total = 4L, done = n >= 4))
}
register_reader("po_test_count", read_count)
d <- file.path(tempdir(), paste0("po_test_", paste(sample(letters, 8), collapse = "")))
dir.create(d)
info <- new_run_info("count", "po_test_count", d, refresh = 1, stall_minutes = 60,
                     bars_per_worker = NA, bars_total = NA, notify_on = character(0),
                     tab = data.frame(pid = integer(0), name = character(0)))
info$n_workers <- 1
info$worker_pids <- ""
info$worker_name <- ""
start_monitor(info, notify = NULL, open_window = FALSE)
stopifnot(file.exists(file.path(d, "reader.rds")))
rm("po_test_count", envir = .reader_registry)       # as in the monitor's process
put(d, 1, "step\nstep\n")
s <- run_status(d, now = at(1), check_processes = FALSE)
stopifnot(s$workers$marks == 2, abs(s$workers$fraction - 0.5) < 1e-9)
# replacing a built-in reader is saved too; the package's own is not
stopifnot(!is_builtin_reader("po_test_count", read_count), is_builtin_reader("nimble", read_nimble),
          !is_builtin_reader("nimble", read_count))

cat("test_status.R: all passed\n")
