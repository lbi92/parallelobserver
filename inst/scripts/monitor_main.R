# Started by monitored_cluster() / attach_monitor() in its own window:
#   Rscript monitor_main.R <log_dir>
# It only reads the run's files. Closing this window does not affect the run.

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("usage: Rscript monitor_main.R <log_dir>")
log_dir <- args[1]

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
    env$monitor_loop(log_dir)
  } else {
    loadNamespace("parallelobserver")
    get("monitor_loop", envir = asNamespace("parallelobserver"))(log_dir)
  }
}

res <- tryCatch(run(), error = function(e) e)
if (inherits(res, "error")) {
  cat("\nThe monitor stopped because of a problem:\n  ", conditionMessage(res),
      "\nThe run itself is not affected.\nPress Enter to close this window.\n", sep = "")
  if (!identical(Sys.getenv("PARALLELOBSERVER_NO_WAIT"), "1")) {
    try(readLines(file("stdin"), n = 1L), silent = TRUE)
  }
}
