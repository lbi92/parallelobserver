# =============================================================================
# test_code_version.R - test: outdated package code is noticed
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Outdated code in the R session is noticed:
#   Rscript dev/test_code_version.R
# Works on a temporary copy of the package, so the real files are not touched.
#
# What is inside: a script in three steps (no functions):
#   1. just loaded: no warning
#   2. a code file changes on disk: warning in R and a note in the window
#   3. after loading again: no warning
# Starts one worker process per step (no window).
# =============================================================================
# copy: the temporary copy of the package
# d1, d2: log folders; cl: a cluster; info: a run's settings
# msg / w / note: the warning text (directly, as an R warning, in the window)
copy <- file.path(tempdir(), "po_copy")
unlink(copy, recursive = TRUE); dir.create(copy)
file.copy(c("DESCRIPTION", "NAMESPACE", "R", "inst"), copy, recursive = TRUE)
pkgload::load_all(copy, quiet = TRUE, export_all = TRUE)

# 1. just loaded: no warning, fingerprint remembered
stopifnot(nzchar(.code_state$fingerprint), is.null(outdated_code_message()))
d1 <- file.path(tempdir(), "po_v1")
cl <- monitored_cluster(1, log_dir = d1, open_window = FALSE); parallel::stopCluster(cl)
info <- read_run_info(d1)
stopifnot(identical(info$code_fingerprint, .code_state$fingerprint),
          length(code_version_note(info)) == 0)
cat("1. same version: no warning, no note in the window\n")

# 2. a code file changes on disk while the session keeps the old version
cat("\n# changed\n", file = file.path(copy, "R", "format.R"), append = TRUE)
msg <- outdated_code_message()
stopifnot(!is.null(msg), grepl("OLD version", msg))
d2 <- file.path(tempdir(), "po_v2")
w <- NULL
cl <- withCallingHandlers(monitored_cluster(1, log_dir = d2, open_window = FALSE),
                          warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") })
parallel::stopCluster(cl)
stopifnot(!is.null(w), grepl("OLD version", w))
note <- code_version_note(read_run_info(d2))
stopifnot(length(note) > 0, any(grepl("OLDER version", note)))
cat("2. changed files: warning in R ->\n   ", w, "\n   and in the window:\n")
cat(note, sep = "\n"); cat("\n")

# 3. after reloading, all is well again
pkgload::load_all(copy, quiet = TRUE, export_all = TRUE)
stopifnot(is.null(outdated_code_message()))
cat("3. after pkgload::load_all(): no warning\n")
cat("test_code_version.R: all passed\n")
