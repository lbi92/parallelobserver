# =============================================================================
# test_stop_markers.R - test: how a run ends (done / interrupted)
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# How a run ends, with real worker processes (no nimble, no window):
#   Rscript dev/test_stop_markers.R
# 1. stopCluster() while a bar is still running   -> "interrupted"
# 2. stopCluster() after all bars finished        -> "done"
# 3. a spare worker that never printed a bar      -> still "done"
# 4. run_with_monitor() and the Stop button       -> "interrupted"
#    (an "interrupt" condition is signalled, as Esc / the Stop button do)
# 5. run_with_monitor() normal end                -> "done"
# Starts 2 or 3 worker processes per case; they are stopped at its end.
# =============================================================================
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)
library(parallel)
# ruler: the first line of nimble's progress bar
# new_dir(): a new, unique log folder in the temporary folder
# marker(d): which end markers folder d has, e.g. "done" or "interrupted"
# bar(marks, close): prints a nimble-style bar with `marks` marks, closed
#   ("|" at the end) or not
# d: the log folder of each case; cl: its cluster; res: the result;
# interrupt: the condition Esc / the Stop button raise; s: the status
ruler <- "|-------------|-------------|-------------|-------------|"
new_dir <- function() file.path(tempdir(), paste0("po_stop_", paste(sample(letters, 8), collapse = "")))
marker <- function(d) paste(c("done", "error", "interrupted")[
  file.exists(file.path(d, c("done", "error", "interrupted")))], collapse = "+")
bar <- function(marks, close) {   # runs on a worker: prints a nimble-style bar
  cat("|-------------|-------------|-------------|-------------|\n|",
      strrep("-", marks), if (close) "|\n", sep = "")
}

# 1
d <- new_dir()
cl <- monitored_cluster(2, log_dir = d, open_window = FALSE)
invisible(clusterApply(cl, 1:2, function(k, bar) bar(10 * k, FALSE), bar = bar))
stopCluster(cl)
cat("1. unfinished bar, stopCluster():", marker(d), "-", readLines(file.path(d, "interrupted"))[2], "\n")
stopifnot(marker(d) == "interrupted")

# 2
d <- new_dir()
cl <- monitored_cluster(2, log_dir = d, open_window = FALSE)
invisible(clusterApply(cl, 1:2, function(k, bar) bar(55, TRUE), bar = bar))
stopCluster(cl)
cat("2. finished bars, stopCluster():", marker(d), "\n")
stopifnot(marker(d) == "done")

# 3
d <- new_dir()
cl <- monitored_cluster(3, log_dir = d, open_window = FALSE)
invisible(clusterApply(cl, 1:2, function(k, bar) bar(55, TRUE), bar = bar))
stopCluster(cl)
cat("3. spare worker, stopCluster():", marker(d), "\n")
stopifnot(marker(d) == "done")

# 4
d <- new_dir()
cl <- monitored_cluster(2, log_dir = d, open_window = FALSE)
interrupt <- structure(class = c("interrupt", "condition"), list(message = "", call = NULL))
res <- run_with_monitor(cl, {
  invisible(clusterApply(cl, 1:2, function(k, bar) bar(20, FALSE), bar = bar))
  signalCondition(interrupt)   # what Esc / the Stop button raise
  "continued"
})
cat("4. Stop button in run_with_monitor():", marker(d), "\n")
stopifnot(marker(d) == "interrupted")
s <- run_status(d, check_processes = FALSE)
print(s, ascii = TRUE)

# 5
d <- new_dir()
cl <- monitored_cluster(2, log_dir = d, open_window = FALSE)
res <- run_with_monitor(cl, unlist(clusterApply(cl, 1:2, function(k, bar) { bar(55, TRUE); k }, bar = bar)))
cat("5. normal end in run_with_monitor():", marker(d), " result:", res, "\n")
stopifnot(marker(d) == "done", identical(res, 1:2))

cat("test_stop_markers.R: all passed\n")
