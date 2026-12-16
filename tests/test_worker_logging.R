# =============================================================================
# test_worker_logging.R - tests: how errors and warnings reach the worker log
# =============================================================================
# Created: 2026-12-16
# Author:  Lukas Bierhoff
#
# The parts of R/worker_logging.R and R/worker_setup.R that run on the main
# side or can run in this session: wrapping a function so its errors and
# warnings are written as [observer] lines, the sendData method that does
# this for every call to a monitored worker, and the command line that
# makes new workers of monitored_run() run their setup. No workers are
# started.
#
# What is inside (each "##" block is one group of checks):
#   wrap_for_logging(): result unchanged, warnings (at most max_warnings),
#   errors, errors returned as a value (foreach / try)
#   sendData.observer_node(): only function calls ("EXEC") are wrapped
#   engine_rscript_args(): paths with spaces and quotes
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("wrap_for_logging")) library(parallelobserver)

## wrap_for_logging(): the result is unchanged and nothing is written
# w: a wrapped function; out: what it printed
w <- wrap_for_logging(function(a, b) a + b)
out <- capture.output(r <- w(1, b = 2))
stopifnot(identical(r, 3), !length(out))

## warnings: each one as a line, at most max_warnings, then one note
w <- wrap_for_logging(function() { for (i in 1:5) warning("w", i); "ok" }, max_warnings = 3)
out <- capture.output(r <- suppressWarnings(w()))
out <- out[nzchar(out)]
stopifnot(identical(r, "ok"), length(out) == 4,
          all(grepl("^\\[observer\\] [0-9-]+ [0-9:]+ WARNING: ", out)),
          grepl("w1$", out[1]), grepl("more warnings, not shown", out[4]))
# the warnings still reach the caller (msgs: the warnings it saw)
msgs <- character(0)
invisible(capture.output(withCallingHandlers(w(), warning = function(x) {
  msgs <<- c(msgs, conditionMessage(x)); invokeRestart("muffleWarning") })))
stopifnot(length(msgs) == 5)

## errors: written as one line (also a message with line breaks), then passed on
w <- wrap_for_logging(function() stop("bad\nthing"))
out <- capture.output(e <- tryCatch(w(), error = function(e) e))
out <- out[nzchar(out)]
stopifnot(inherits(e, "error"), conditionMessage(e) == "bad\nthing", length(out) == 1,
          grepl("ERROR: bad thing", out))

## errors returned as a value (foreach / doParallel, try()) are written too
w <- wrap_for_logging(function() try(stop("caught"), silent = TRUE))
out <- capture.output(r <- w())
stopifnot(inherits(r, "try-error"), any(grepl("ERROR: caught (returned as result)", out, fixed = TRUE)))
w <- wrap_for_logging(function() list(1, simpleError("in a list")))
out <- capture.output(r <- w())
stopifnot(length(r) == 2, any(grepl("ERROR: in a list (returned as result)", out, fixed = TRUE)))

## sendData.observer_node(): only "EXEC" messages are changed
# sent: what the next method received; a fake node class catches it
sent <- NULL
sendData.fake_node <- function(node, data) sent <<- data
registerS3method("sendData", "fake_node", sendData.fake_node, envir = asNamespace("parallel"))
node <- structure(list(), class = c("observer_node", "fake_node"))
f <- function(x) x
get("sendData", envir = asNamespace("parallel"))(node, list(type = "EXEC", data = list(fun = f)))
stopifnot(is.function(sent$data$fun), !identical(sent$data$fun, f),
          identical(sent$data$fun(5), 5))
get("sendData", envir = asNamespace("parallel"))(node, list(type = "DONE", data = list(fun = f)))
stopifnot(identical(sent$data$fun, f))

## engine_rscript_args(): the setup file's path survives spaces and quotes
# dir: a folder with a space and a quote in its name; f: a setup file in it;
# a: the arguments; code: the R code they carry (before the shell quoting)
dir <- file.path(tempdir(), "with space o'quote")
dir.create(dir, showWarnings = FALSE)
f <- file.path(dir, "setup.rds")
saveRDS(function() "setup ran", f)
a <- engine_rscript_args(f)
code <- sprintf("invisible(try(readRDS(%s)(), silent = TRUE))",
                encodeString(normalizePath(f, winslash = "/"), quote = "'"))
stopifnot(length(a) == 2, a[1] == "-e", identical(a[2], shQuote(code)))
# the code is valid R, reads the file and runs it (inside try(), so a
# failing setup never stops the worker)
stopifnot(identical(eval(parse(text = sub("invisible\\((.*)\\)$", "\\1", code))), "setup ran"))
unlink(dir, recursive = TRUE)

cat("test_worker_logging.R: all passed\n")
