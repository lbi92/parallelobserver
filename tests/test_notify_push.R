# =============================================================================
# test_notify_push.R - unit tests for the push messages (notify_push())
# =============================================================================
# Created: 2026-12-17
# Author:  Lukas Bierhoff
#
# What is checked (nothing is sent):
#   the checks of topic, server and token
#   ntfy_payload(): the message as JSON (escaped text, priority, tag)
#   ntfy_config(): curl's settings (address, token, the message file)
#   the function is self-contained (it is saved with the run and runs in
#   the monitor's process)
#
# Run with dev/run_unit_tests.R (or source() after loading the package).
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("notify_push")) library(parallelobserver)

# err(): the error message of expr ("" if none)
err <- function(expr) tryCatch({ expr; "" }, error = conditionMessage)

## the checks of the arguments
stopifnot(grepl("topic must be", err(notify_push("my topic"))),
          grepl("topic must be", err(notify_push(c("a", "b")))),
          grepl("topic must be", err(notify_push(strrep("a", 65)))),
          grepl("server must be", err(notify_push("runs", server = "ntfy.sh"))),
          grepl("token must be", err(notify_push("runs", token = "a b"))),
          grepl("token must be", err(notify_push("runs", token = "a\"b"))))

## the message: valid JSON text with escaped quotes, backslashes and line
## breaks; high priority for an error, normal for the end of the run
# ev: an event as the monitor makes it; p: the JSON
ev <- list(type = "error", message = "Worker 2: object \"N\" not found\nin C:\\data",
           run_name = "set1", time = as.POSIXct("2026-12-17 10:30:00"), log_dir = tempdir())
p <- ntfy_payload(ev, "my-runs")
stopifnot(startsWith(p, "{\"topic\":\"my-runs\",\"title\":\"parallelobserver: set1\""),
          grepl("object \\\"N\\\" not found\\nin C:\\\\data\\n17 Dec 10:30 on ", p, fixed = TRUE),
          grepl("\"priority\":4", p, fixed = TRUE), grepl("[\"rotating_light\"]", p, fixed = TRUE),
          !grepl("[\r\n]", p))
ev$type <- "done"
stopifnot(grepl("\"priority\":3", ntfy_payload(ev, "my-runs"), fixed = TRUE),
          grepl("white_check_mark", ntfy_payload(ev, "my-runs"), fixed = TRUE))

## curl's settings: the address, the JSON header, the file for the answer,
## the message file and the token only when given
# f: a message file (must exist for normalizePath()); a: the answer's file
f <- tempfile(fileext = ".json"); writeLines("{}", f)
a <- tempfile(fileext = ".txt")
cfg <- ntfy_config("https://ntfy.example.org", NULL, f, a)
stopifnot(identical(cfg[1], "url = \"https://ntfy.example.org\""),
          any(grepl("Content-Type: application/json", cfg, fixed = TRUE)),
          !any(grepl("Authorization", cfg)),
          any(grepl(paste0("output = \"", normalizePath(a, winslash = "/", mustWork = FALSE), "\""),
                    cfg, fixed = TRUE)),
          identical(cfg[length(cfg)], paste0("data-binary = \"@", normalizePath(f, winslash = "/"), "\"")))
stopifnot(any(grepl("header = \"Authorization: Bearer tk_123\"",
                    ntfy_config("https://x.org", "tk_123", f, a), fixed = TRUE)))

## self-contained: its environment holds the settings and both helpers, and
## its parent is the global environment (only when curl is there)
if (nzchar(Sys.which("curl"))) {
  # g: the notification function; e: its environment
  g <- notify_push("my-runs", server = "https://ntfy.example.org/")
  e <- environment(g)
  stopifnot(identical(parent.env(e), globalenv()), identical(e$server, "https://ntfy.example.org"),
            is.function(e$ntfy_payload), is.function(e$ntfy_config),
            identical(environment(e$ntfy_payload), globalenv()))
}

cat("test_notify_push.R: all passed\n")
