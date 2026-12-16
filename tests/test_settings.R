# =============================================================================
# test_settings.R - tests: checking the settings and the log folder
# =============================================================================
# Created: 2026-12-16
# Author:  Lukas Bierhoff
#
# What monitored_cluster() / monitored_run() check before anything starts:
# the timing settings (check_timing()), the notifications, the bar counts,
# the number of workers and the log folder (prepare_log_dir()). Uses folders in tempdir(); starts no workers and
# opens no windows.
#
# What is inside (each "##" block is one group of checks):
#   check_timing(): refresh and stall_minutes
#   nchains of nimbleMCMC_parallel() (only when nimble is installed)
#   check_notify(): notify and notify_on
#   check_bar_counts() and choose_ncores(): bar counts, number of workers
#   prepare_log_dir(): a new folder, a folder with files of an earlier run,
#   a folder that cannot be created
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("prepare_log_dir")) library(parallelobserver)

## refresh and stall_minutes
# err(expr): the error message of expr ("" when there is none)
err <- function(expr) tryCatch({ expr; "" }, error = conditionMessage)
stopifnot(isTRUE(check_timing(30, 60)), isTRUE(check_timing(1, Inf)))
for (r in list(0, 0.5, -1, NA, Inf, "30", c(10, 20))) {
  stopifnot(grepl("refresh must be", err(check_timing(r, 60))))
}
for (s in list(0, -5, NA, "60", c(1, 2))) {
  stopifnot(grepl("stall_minutes must be", err(check_timing(30, s))))
}

## nimbleMCMC_parallel(): nchains (checked before anything starts; only
## when nimble is installed, the function needs it)
if (requireNamespace("nimble", quietly = TRUE)) {
  for (n in list(NA, NA_real_, 0, 1.5, c(1, 2), "2")) {
    stopifnot(grepl("nchains must be", err(nimbleMCMC_parallel(quote({ y ~ dnorm(0, 1) }), nchains = n))))
  }
}

## notify and notify_on
stopifnot(isTRUE(check_notify(NULL, c("error", "done"))), isTRUE(check_notify(print, "stalled")),
          isTRUE(check_notify(NULL, character(0))))
stopifnot(grepl("notify must be", err(check_notify("popup", "error"))),
          grepl("notify_on must be", err(check_notify(NULL, "errors"))),
          grepl("notify_on must be", err(check_notify(NULL, NA_character_))),
          grepl("notify_on must be", err(check_notify(NULL, 1))))

## bar counts and the number of workers
stopifnot(isTRUE(check_bar_counts(NA, NA)), isTRUE(check_bar_counts(3, NA)), isTRUE(check_bar_counts(NA, 6)))
for (b in list(0, 2.5, -1, "3", c(1, 2))) {
  stopifnot(grepl("whole number", err(check_bar_counts(b, NA))),
            grepl("whole number", err(check_bar_counts(NA, b))))
}
stopifnot(grepl("not both", err(check_bar_counts(2, 3))))
for (n in list(NA, NA_real_, 0, "2", c(1, 2))) {
  stopifnot(grepl("ncores must be", err(choose_ncores(n, 4))))
}

## the log folder
# base: an empty folder for these checks; d: a new log folder in it
base <- tempfile("settings_test_")
d <- prepare_log_dir(file.path(base, "run1"), "run1")
stopifnot(dir.exists(d))
# a folder with files of an earlier run is refused (msg: the error)
writeLines("x", file.path(d, "worker_1.log"))
msg <- tryCatch({ prepare_log_dir(d, "run1"); "" }, error = conditionMessage)
stopifnot(grepl("already contains files from another run", msg))
# ... also when only a file of an earlier run's monitor is left
d2 <- prepare_log_dir(file.path(base, "run3"), "run3")
writeLines("x", file.path(d2, "monitor_problem.txt"))
stopifnot(grepl("already contains", err(prepare_log_dir(d2, "run3"))))
# a folder that cannot be created (its parent is a file): a clear error
writeLines("x", file.path(base, "a_file"))
msg <- tryCatch({ prepare_log_dir(file.path(base, "a_file", "run2"), "run2"); "" },
                error = conditionMessage)
stopifnot(grepl("Could not create the log folder", msg))
unlink(base, recursive = TRUE)

cat("test_settings.R: all passed\n")
