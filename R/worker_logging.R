# How worker output and errors get into worker_<k>.log
#
# 1. Each worker sends its printed output (sink, split = TRUE, so a user's own
#    makeCluster(outfile = ...) log keeps working) and its messages to its own
#    log file.
# 2. Errors in a worker are normally NOT printed: the worker catches them and
#    sends them back to the main session. So every call that the main session
#    sends to one of our workers is wrapped (on the main side, before sending)
#    with withCallingHandlers(), which writes errors and warnings to the log
#    and then lets them carry on exactly as before. The user's code and the
#    results are unchanged.
#
# Lines written by this package start with "[observer]" so readers can find
# them and skip them when counting progress marks.

# Runs ON THE WORKER (sent by clusterApply). Must only use base R.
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
wrap_for_logging <- function(fun, max_warnings = 20L) {
  wrapper <- function(...) {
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
  environment(wrapper) <- list2env(
    list(.observer_fun = fun, .observer_max_warnings = as.integer(max_warnings),
         `%||%` = function(a, b) if (is.null(a)) b else a),
    parent = globalenv())
  wrapper
}

# S3 method for parallel's internal generic sendData(): our nodes get the
# extra class "observer_node". Only "EXEC" messages (a function call) are
# changed; everything else is passed on untouched.
sendData.observer_node <- function(node, data) {
  if (is.list(data) && identical(data$type, "EXEC") && is.function(data$data$fun)) {
    data$data$fun <- wrap_for_logging(data$data$fun)
  }
  NextMethod()
}

register_sendData_method <- function() {
  registerS3method("sendData", "observer_node", sendData.observer_node,
                   envir = asNamespace("parallel"))
}
