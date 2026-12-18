# =============================================================================
# parallelobserver-package.R - the package's overview help page
# =============================================================================
# Created: 2026-12-08
# Author:  Lukas Bierhoff
#
# The overview page that ?parallelobserver and help(package =
# "parallelobserver") show, the package-wide import of
# parallel::stopCluster() (needed for the stopCluster() method of monitored
# clusters, see monitored_cluster.R), and what happens when the package is
# loaded. roxygen2 turns the #' lines below into
# man/parallelobserver-package.Rd and the importFrom() line of NAMESPACE.
#
# What is inside:
#   "_PACKAGE"   roxygen2's placeholder for the package's overview page
#                (no code; it only marks where the page's text belongs)
#   .onLoad()    what happens when the package is loaded
# =============================================================================

#' parallelobserver: live progress and a watchdog for parallel MCMC chains
#'
#' When MCMC chains run in parallel R worker processes, the progress bars
#' the workers print go nowhere. This package gives every worker its own log
#' file and shows all of them in a live monitor: a progress bar per worker,
#' overall progress, the estimated time left, errors and warnings from the
#' workers, and a watchdog that notices a crashed worker, a stopped main R
#' session or a chain that makes no progress. The monitor runs in its own R
#' process (in RStudio as a tab in the Terminal pane, otherwise in its own
#' window) and only reads log files, so it never slows down or stops the
#' run.
#'
#' The package is at a very early stage of development. Suggestions for
#' improvement and contributions of code are very welcome.
#'
#' @section Which function to use:
#' * Your own parallel code (`parallel::makeCluster()` with `parLapply()`,
#'   `clusterApply()` or `foreach`): replace `makeCluster()` with
#'   [monitored_cluster()]. [run_with_monitor()] also records an error that
#'   ends your code and stops the cluster at the end.
#' * `nimble::nimbleMCMC()`: use [nimbleMCMC_parallel()] with the same
#'   arguments; the chains run in parallel and the result is the same.
#' * Samplers that start their own workers (`rstan::sampling(cores = ...)`,
#'   `jagsUI::jags(parallel = TRUE)`, `R2jags::jags.parallel()`): wrap the
#'   call in [monitored_run()].
#' * Another sampler: write a reader and add it with [register_reader()].
#'
#' @section Looking at a run:
#' * [run_status()] prints the monitor's screen in any R session (also on a
#'   server without a screen) and returns the status as a list.
#' * [attach_monitor()] reopens the monitor of a run.
#' * [notify_popup()] gives a pop-up when a run fails, stalls or finishes
#'   (argument `notify` of the functions above).
#' * [notify_push()] sends such a notification as a push message to your
#'   phone instead (ntfy), e.g. for runs on a server.
#'
#' @section Settings:
#' `options(parallelobserver.window = "auto")` chooses where the monitor
#' opens: `"auto"` (RStudio Terminal tab, else its own window), `"rstudio"`,
#' `"window"` or `"minimized"`. On Linux,
#' `options(parallelobserver.terminal = c("xterm", "-e"))` chooses the
#' terminal program; on a Mac, e.g. `options(parallelobserver.terminal =
#' "iTerm")`.
#'
#' @section Requirements:
#' The samplers are not installed with this package; install the one you
#' use: `nimble`, `rstan`, or `rjags` with `jagsUI` or `R2jags`. nimble and
#' rstan also need a C++ compiler (on Windows Rtools, on a Mac the Xcode
#' command line tools); rjags also needs the JAGS program (version 4),
#' installed separately. [nimbleMCMC_parallel()] and [monitored_run()] stop
#' with a message that says what to install if something is missing.
#'
#' @section Status:
#' Tested on Windows with nimble, rstan, jagsUI and R2jags. Mac and Linux
#' support is written but not tested yet.
#'
#' @examples
#' \dontrun{
#' library(parallel)
#' cl <- monitored_cluster(3, run_name = "set1")   # opens the monitor
#' res <- parLapply(cl, 1:3, run_chain)            # your code, unchanged
#' stopCluster(cl)                                 # the monitor shows "done"
#'
#' run_status("monitor_logs/set1")                 # the status, from any R session
#' }
#'
#' @importFrom parallel stopCluster
#' @keywords package
"_PACKAGE"

# When the package is loaded: register the three readers, the method that
# logs errors in worker calls (worker_logging.R), and remember the code
# version (code_version.R).
.onLoad <- function(libname, pkgname) {
  register_reader("nimble", read_nimble)
  register_reader("stan", read_stan)
  register_reader("jags", read_jags)
  register_sendData_method()
  remember_code_version()
}
