# =============================================================================
# test_settings.R - tests: checking the settings and the log folder
# =============================================================================
# Created: 2026-12-16
# Author:  Lukas Bierhoff
#
# What monitored_cluster() / monitored_run() check before anything starts:
# the log folder (prepare_log_dir()). Uses folders in tempdir(); starts no
# workers and opens no windows.
#
# What is inside (each "##" block is one group of checks):
#   prepare_log_dir(): a new folder, a folder with files of an earlier run,
#   a folder that cannot be created
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("prepare_log_dir")) library(parallelobserver)

## the log folder
# base: an empty folder for these checks; d: a new log folder in it
base <- tempfile("settings_test_")
d <- prepare_log_dir(file.path(base, "run1"), "run1")
stopifnot(dir.exists(d))
# a folder with files of an earlier run is refused (msg: the error)
writeLines("x", file.path(d, "worker_1.log"))
msg <- tryCatch({ prepare_log_dir(d, "run1"); "" }, error = conditionMessage)
stopifnot(grepl("already contains files from another run", msg))
# a folder that cannot be created (its parent is a file): a clear error
writeLines("x", file.path(base, "a_file"))
msg <- tryCatch({ prepare_log_dir(file.path(base, "a_file", "run2"), "run2"); "" },
                error = conditionMessage)
stopifnot(grepl("Could not create the log folder", msg))
unlink(base, recursive = TRUE)

cat("test_settings.R: all passed\n")
