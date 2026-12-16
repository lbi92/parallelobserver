# =============================================================================
# worker_logging.R - how worker output and errors get into worker_<k>.log
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# How worker output and errors get into worker_<k>.log
#
# 1. Each worker sends its printed output and its messages to its own log
#    file. Printed output also still goes to a user's own
#    makeCluster(outfile = ...) file (sink, split = TRUE); messages only go
#    to our log (R cannot split the message stream).
# 2. Errors in a worker are normally NOT printed: the worker catches them and
#    sends them back to the main session. So every call that the main session
#    sends to one of our workers is wrapped (on the main side, before sending)
#    with withCallingHandlers(), which writes errors and warnings to the log
#    and then lets them carry on exactly as before. The user's code and the
#    results are unchanged.
#
# Lines written by this package start with "[observer]" so readers can find
# them and skip them when counting progress marks.
#
# What is inside:
#   worker_open_log()            opens the log (runs on the worker)
#   wrap_for_logging()           wraps a function so its errors and warnings
#                                are logged
#   sendData.observer_node()     wraps every call sent to our workers
#   register_sendData_method()   makes parallel use that method
# =============================================================================

# Runs ON THE WORKER (sent by clusterApply). Must only use base R.
# k: worker number; file: the log file; split: TRUE to also keep printing to
# where the output went before (e.g. a makeCluster(outfile = ...) file; only
# printed output, not messages).
# con: the log's connection, kept in the worker's global environment as
# .parallelobserver_con (worker_setup.R writes the JAGS bar to it).
# Returns the worker's process id.
worker_open_log <- function(k, file, split) {
  con <- file(file, open = "wt")
  sink(con, split = split)
  sink(con, type = "message")
  assign(".parallelobserver_con", con, envir = globalenv())
  cat("[observer] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      " worker ", k, " pid ", Sys.getpid(), " log started\n", sep = "")
  Sys.getpid()
}

# Wrap a function so its errors and warnings are written to the worker log.
# The wrapper gets its own small environment whose parent is the global
# environment, so it can be sent to a worker that does not have this
# package installed.
# fun: the function to wrap; max_warnings: at most this many warnings are
# written per call (then one "more warnings, not shown" line).
# Returns the wrapper: same arguments and same result as fun.
wrap_for_logging <- function(fun, max_warnings = 20L) {
  wrapper <- function(...) {
    # stamp(): the time as text; one_line(x): x as one line of text
    # n_warn: warnings seen so far in this call; res: fun's result
    stamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    one_line <- function(x) gsub("[\r\n]+", " ", paste(x, collapse = " "))
    n_warn <- 0L
    res <- withCallingHandlers(
      .observer_fun(...),
      warning = function(w) {
        n_warn <<- n_warn + 1L
        if (n_warn <= .observer_max_warnings) {
          cat("\n[observer] ", stamp(), " WARNING: ", one_line(conditionMessage(w)), "\n", sep = "")
        } else if (n_warn == .observer_max_warnings + 1L) {
          cat("\n[observer] ", stamp(), " WARNING: more warnings, not shown\n", sep = "")
        }
      },
      error = function(e) {
        # call / where: the call that failed, as " (in ...)"
        call <- conditionCall(e)
        where <- if (is.null(call)) "" else paste0(" (in ", one_line(deparse(call, nlines = 1L)), ")")
        cat("\n[observer] ", stamp(), " ERROR: ", one_line(conditionMessage(e)), where, "\n", sep = "")
      })
    # foreach / doParallel catch errors themselves and return them as a
    # value, so the handler above never sees them. Log those too.
    if (inherits(res, "error") || inherits(res, "try-error")) {
      msg <- if (inherits(res, "error")) conditionMessage(res) else
        conditionMessage(attr(res, "condition") %||% simpleError(as.character(res)))
      cat("\n[observer] ", stamp(), " ERROR: ", one_line(msg), " (returned as result)\n", sep = "")
    } else if (is.list(res) && length(res) <= 1000L) {
      for (r in res) if (inherits(r, "error")) {
        cat("\n[observer] ", stamp(), " ERROR: ", one_line(conditionMessage(r)), " (returned as result)\n", sep = "")
      }
    }
    res
  }
  # the wrapper's environment: the wrapped function (.observer_fun), the
  # warning limit (.observer_max_warnings) and a copy of %||%
  environment(wrapper) <- list2env(
    list(.observer_fun = fun, .observer_max_warnings = as.integer(max_warnings),
         `%||%` = function(a, b) if (is.null(a)) b else a),
    parent = globalenv())
  wrapper
}

# S3 method for parallel's internal generic sendData(): our nodes get the
# extra class "observer_node". Only "EXEC" messages (a function call) are
# changed; everything else is passed on untouched.
# node: one worker of the cluster; data: the message sent to it.
sendData.observer_node <- function(node, data) {
  if (is.list(data) && identical(data$type, "EXEC") && is.function(data$data$fun)) {
    data$data$fun <- wrap_for_logging(data$data$fun)
  }
  NextMethod()
}

# Register sendData.observer_node() inside the parallel package, so that
# parallel's own functions (clusterApply, parLapply, ...) use it for our
# nodes. Called once when the package is loaded (.onLoad).
register_sendData_method <- function() {
  registerS3method("sendData", "observer_node", sendData.observer_node,
                   envir = asNamespace("parallel"))
}
