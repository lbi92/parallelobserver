# =============================================================================
# monitor_main.R - the monitor program (runs in its own R process)
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Started by monitored_cluster() / attach_monitor() in a tab of RStudio's
# Terminal pane or in its own window:
#   Rscript monitor_main.R <log_dir> [--rstudio | --background]
# (--rstudio: it runs in RStudio's Terminal pane; --background: no window,
# e.g. on a server without a screen: nothing is drawn, status.txt only.)
# It only reads the run's files. Closing it does not affect the run.
#
# What is inside: reading the command line, run() and what to do when the
# monitor itself fails.
# =============================================================================
# args: the command line (the log folder, and the options)
# rstudio / background: the options given; log_dir: the run's log folder
args <- commandArgs(trailingOnly = TRUE)
rstudio <- "--rstudio" %in% args
background <- "--background" %in% args
args <- args[!startsWith(args, "--")]
if (!length(args)) stop("usage: Rscript monitor_main.R <log_dir> [--rstudio | --background]")
log_dir <- args[1]

# Start the monitor loop (monitor_loop() in R/monitor.R). When the run was
# started from the package's source folder (pkgload::load_all), code_dir in
# run_info.dcf names that folder, and its R files are used, so the monitor
# runs the same code as the run. Otherwise the installed package is used.
# d: run_info.dcf; code_dir: the source folder ("" when installed);
# env: holds the source folder's functions; f: one R file
run <- function() {
  d <- read.dcf(file.path(log_dir, "run_info.dcf"), all = TRUE)
  code_dir <- if ("code_dir" %in% names(d)) d$code_dir[1] else ""
  if (!is.na(code_dir) && nzchar(code_dir)) {
    # package loaded from its source folder (pkgload::load_all): use that code
    env <- new.env(parent = globalenv())
    for (f in sort(list.files(file.path(code_dir, "R"), pattern = "\\.[Rr]$", full.names = TRUE))) {
      sys.source(f, envir = env, keep.source = FALSE)
    }
    env$.onLoad(NULL, "parallelobserver")
    env$monitor_loop(log_dir, rstudio = rstudio, background = background)
  } else {
    loadNamespace("parallelobserver")
    get("monitor_loop", envir = asNamespace("parallelobserver"))(log_dir, rstudio = rstudio,
                                                                       background = background)
  }
}

# res: run()'s result, or the error that stopped the monitor
res <- tryCatch(run(), error = function(e) e)
if (inherits(res, "error")) {
  if (background) {
    # nobody sees the output: leave the reason next to status.txt
    try(writeLines(c(format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                     paste("The monitor stopped because of a problem:", conditionMessage(res)),
                     "The run itself is not affected."),
                   file.path(log_dir, "monitor_problem.txt")), silent = TRUE)
  }
  # RStudio's Terminal pane takes no input here: no "Press Enter"
  cat("\nThe monitor stopped because of a problem:\n  ", conditionMessage(res),
      "\nThe run itself is not affected.\n",
      if (rstudio) "You can close this tab.\n" else "Press Enter to close the monitor.\n", sep = "")
  if (!rstudio && !background && !identical(Sys.getenv("PARALLELOBSERVER_NO_WAIT"), "1")) {
    try(readLines(file("stdin"), n = 1L), silent = TRUE)
  }
}
