# Shows one test pop-up from notify_popup(). Run from the package folder:
#   Rscript dev/popup_test.R
env <- new.env()
sys.source("R/monitor.R", envir = env)
f <- env$notify_popup()
f(list(type = "done", message = "Test pop-up from parallelobserver",
       run_name = "popup_test", time = Sys.time(), log_dir = "."))
Sys.sleep(20)   # the pop-up belongs to this R process; keep it alive a moment
