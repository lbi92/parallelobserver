# =============================================================================
# worker_setup.R - setting up workers that a sampler package starts itself
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Setting up worker processes that a sampler package starts itself
# (rstan, jagsUI, ...), see monitored_run().
#
# Such workers are made with parallel::makeCluster() inside the package, so
# we cannot call anything on them after they start. Instead, while
# monitored_run() runs, every new worker first runs a small setup (passed
# on its command line through parallel's "rscript_args" option, see
# engine_rscript_args()). That setup:
#   1. takes the next free worker number (an atomic dir.create of
#      slots/<k>) and opens worker_<k>.log. parallel itself redirects the
#      worker's output when the worker starts (sinkWorkerOutput), so our log
#      is opened right after that, on top of it (split = TRUE keeps the
#      original destination, e.g. rstan's own progress file, working);
#   2. writes errors and warnings of every call the worker receives into
#      the log (like sendData.observer_node does for monitored_cluster);
#   3. for JAGS: switches on rjags' text progress bar.
# All of this changes only the worker processes, which end with the run.
# Every step is protected: if something fails, the worker runs as usual,
# only without (part of) the log.
#
# What is inside:
#   worker_replace_in_namespace()   replace a function in a package (worker)
#   worker_force_jags_bar()         switch on the JAGS progress bar (worker)
#   make_engine_worker_setup()      the setup function each new worker runs
#   engine_rscript_args()           the command line that runs it
# =============================================================================

# Replace a function inside a namespace of the worker process
# (utils::assignInNamespace refuses base packages like parallel when not
# called from the top level).
# name: the function's name; value: the new function; ns: the package name.
# env: the package's namespace; locked: was the name locked (then lock it
# again afterwards).
worker_replace_in_namespace <- function(name, value, ns) {
  env <- asNamespace(ns)
  locked <- bindingIsLocked(name, env)
  if (locked) get("unlockBinding", envir = baseenv())(name, env)
  assign(name, value, envir = env)
  if (locked) lockBinding(name, env)
  invisible(TRUE)
}

# Runs ON THE WORKER. rjags draws its progress bar only in interactive
# sessions, and jagsUI switches it off for parallel chains (and also runs
# them inside capture.output(), which would swallow any printed bar).
# So inside rjags' update function (used for adaptation, burn-in and
# sampling), in this worker process only:
#   - the text bar is switched on,
#   - interactive() counts as TRUE,
#   - the bar is written straight to the worker log (when there is one),
#     past any capture.output() / sink() of the calling code.
# R2jags keeps its own copy of that function (.update.jags, used for the
# burn-in), so the same is done there.
# switch_on(fun, pkg): adds the above to function fun of package pkg (with
#   trace()); writes an [observer] WARNING when that fails. res: TRUE, or
#   the error message.
# targets: the functions to change; if a package is not loaded yet, it is
#   done as soon as it loads (setHook).
worker_force_jags_bar <- function() {
  switch_on <- function(fun, pkg) {
    res <- tryCatch({
      ns <- asNamespace(pkg)
      if (exists(fun, envir = ns, inherits = FALSE)) {
        suppressMessages(suppressWarnings(
          trace(fun, where = ns, print = FALSE,
                tracer = quote({
                  progress.bar <- "text"
                  interactive <- function() TRUE
                  txtProgressBar <- function(...) {
                    con <- get0(".parallelobserver_con", envir = globalenv(), inherits = FALSE)
                    ok <- !is.null(con) && tryCatch(isOpen(con), error = function(e) FALSE)
                    utils::txtProgressBar(..., file = if (ok) con else "")
                  }
                }))))
      }
      TRUE
    }, error = function(e) conditionMessage(e))
    if (!isTRUE(res)) {
      cat("\n[observer] ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
          " WARNING: could not switch on the JAGS progress bar (", pkg, "): ", res,
          "\n", sep = "")
    }
    invisible(NULL)
  }
  targets <- list(c("update.jags", "rjags"), c(".update.jags", "R2jags"))
  for (t in targets) local({
    fun <- t[1]; pkg <- t[2]
    if (isNamespaceLoaded(pkg)) switch_on(fun, pkg) else
      setHook(packageEvent(pkg, "onLoad"), function(...) switch_on(fun, pkg))
  })
  invisible(TRUE)
}

# The setup function run by each new worker. Self-contained (its
# environment holds everything it needs, parent = global environment), so
# it can be saved to a file and run in a worker without this package.
# log_dir: the run's log folder; engine: "stan", "jags", ...
# Returns the setup function (monitored_run() saves it as worker_setup.rds).
# Inside the setup:
#   ns            the parallel package's namespace (in the worker)
#   claim_log()   takes the next free number k in slots/ and opens
#                 worker_<k>.log
#   parallel_sink parallel's own sinkWorkerOutput(), called first
#   wrap_receiver(receive)  wraps parallel's receive function so every
#                 received call is wrapped with wrap_for_logging()
#   portable(f)   f with the global environment, so it works without this
#                 package
make_engine_worker_setup <- function(log_dir, engine) {
  setup <- function() {
    ns <- asNamespace("parallel")
    claim_log <- function() {
      slots <- file.path(log_dir, "slots")
      if (!dir.exists(slots)) return(invisible(NULL))
      for (k in seq_len(10000L)) {
        if (dir.create(file.path(slots, k), showWarnings = FALSE)) {
          open_log(k, file.path(log_dir, sprintf("worker_%d.log", k)), TRUE)
          return(invisible(k))
        }
      }
      invisible(NULL)
    }
    # 1. log, opened right after parallel's own output redirection
    parallel_sink <- get("sinkWorkerOutput", envir = ns)
    replace_fun("sinkWorkerOutput", function(outfile) {
      parallel_sink(outfile)
      tryCatch(claim_log(), error = function(e) NULL)
      invisible(NULL)
    }, "parallel")
    # 2. errors and warnings of each received call into the log
    wrap_receiver <- function(receive) {
      force(receive)
      function(node) {
        msg <- receive(node)
        if (is.list(msg) && identical(msg$type, "EXEC") && is.function(msg$data$fun)) {
          msg$data$fun <- wrap(msg$data$fun)
        }
        msg
      }
    }
    # nm: parallel's receive functions for the two kinds of socket nodes
    for (nm in c("recvData.SOCK0node", "recvData.SOCKnode")) {
      if (exists(nm, envir = ns, inherits = FALSE)) {
        new_fun <- wrap_receiver(get(nm, envir = ns))
        replace_fun(nm, new_fun, "parallel")
        registerS3method("recvData", sub("recvData.", "", nm, fixed = TRUE), new_fun, envir = ns)
      }
    }
    # 3. JAGS progress bar
    if (identical(engine, "jags")) force_jags_bar()
    invisible(TRUE)
  }
  portable <- function(f) { environment(f) <- globalenv(); f }
  # the setup's environment: everything it uses, under short names
  environment(setup) <- list2env(list(
    log_dir = log_dir, engine = engine,
    open_log = portable(worker_open_log),
    wrap = portable(wrap_for_logging),
    force_jags_bar = portable(worker_force_jags_bar),
    replace_fun = portable(worker_replace_in_namespace)),
    parent = globalenv())
  setup
}

# Command line arguments that make each new worker run the setup saved in
# `setup_file` before it starts working. try(): a failing setup must never
# stop the worker.
# setup_file: the saved setup (worker_setup.rds); path: its full path,
# quoted for R code. Returns c("-e", "<R code>").
engine_rscript_args <- function(setup_file) {
  path <- encodeString(normalizePath(setup_file, winslash = "/"), quote = "'")
  c("-e", shQuote(sprintf("invisible(try(readRDS(%s)(), silent = TRUE))", path)))
}
