# =============================================================================
# test_requirements.R - tests: the messages for a missing package
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# need_package() and engine_package() (R/requirements.R): a missing package
# gives a clear message with the install command, and nothing is started.
# Uses a package name that does not exist; installs nothing.
#
# What is inside (each "##" block is one group of checks):
#   need_package() with a package that is there and one that is not
#   engine_package(): which package each engine needs
#   monitored_run() with an engine whose package is missing stops before
#   anything starts (no log folder)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("need_package")) library(parallelobserver)

## need_package()
# msg: the error message for a package that does not exist
stopifnot(isTRUE(need_package("parallel", "test()")))
msg <- tryCatch(need_package("no.such.package.xyz", "my_function()", note = "Extra advice."),
                error = function(e) conditionMessage(e))
stopifnot(grepl("my_function() needs the R package 'no.such.package.xyz'", msg, fixed = TRUE),
          grepl('install.packages("no.such.package.xyz")', msg, fixed = TRUE),
          grepl("Extra advice.", msg, fixed = TRUE))

## engine_package()
stopifnot(engine_package("nimble")$pkg == "nimble", engine_package("stan")$pkg == "rstan",
          engine_package("jags")$pkg == "rjags", grepl("JAGS program", engine_package("jags")$note),
          grepl("Rtools", engine_package("stan")$note), is.null(engine_package("my_own_engine")))

## monitored_run(): a missing sampler package stops before anything starts
# (a reader for a made-up engine "fakejags" that needs a missing package:
# engine_package() is replaced for this test only; d: the log folder that
# must not be created)
register_reader("fakejags", function(text) list(phase = "starting", bars = empty_bars()))
d <- file.path(tempdir(), paste0("po_req_", paste(sample(letters, 8), collapse = "")))
local({
  ns <- environment(monitored_run)
  old <- get("engine_package", envir = ns)
  fake <- function(engine) if (engine == "fakejags") list(pkg = "no.such.package.xyz", note = NULL) else old(engine)
  # locked: the namespace binding was locked (then lock it again at the end,
  # after the original function is back)
  locked <- bindingIsLocked("engine_package", ns)
  if (locked) unlockBinding("engine_package", ns)
  assign("engine_package", fake, envir = ns)
  on.exit({
    assign("engine_package", old, envir = ns)
    if (locked) lockBinding("engine_package", ns)
  }, add = TRUE)
  msg <- tryCatch(monitored_run(1 + 1, engine = "fakejags", log_dir = d, open_window = FALSE),
                  error = function(e) conditionMessage(e))
  stopifnot(grepl('monitored_run(engine = "fakejags") needs the R package', msg, fixed = TRUE),
            !dir.exists(d))
})

cat("test_requirements.R: all passed\n")
