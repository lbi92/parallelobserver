# =============================================================================
# popup_test.R - show one test pop-up
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Shows one test pop-up from notify_popup(). Run from the package folder:
#   Rscript dev/popup_test.R
#
# What is inside: a short script (no functions). Shows a pop-up on the
# screen (not for automatic tests).
# =============================================================================
# env: holds the functions of R/monitor.R (without loading the package)
# f: the pop-up function; it gets one notification (type, message, ...)
env <- new.env()
sys.source("R/monitor.R", envir = env)
f <- env$notify_popup()
f(list(type = "done", message = "Test pop-up from parallelobserver",
       run_name = "popup_test", time = Sys.time(), log_dir = "."))
Sys.sleep(20)   # the pop-up belongs to this R process; keep it alive a moment
