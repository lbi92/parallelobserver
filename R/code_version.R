# =============================================================================
# code_version.R - is the code running in this R session the code on disk?
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# What is inside:
#   code_fingerprint()       one md5 "fingerprint" of all files in R/
#   remember_code_version()  stores the fingerprint when the package loads
#   code_version_note()      lines for the monitor screen when the main
#                            session runs older code than the files on disk
#   outdated_code_message()  the warning monitored_cluster() gives at the
#                            start of a run in that case
#
# Why: the monitor always reads the package code from disk when it starts.
# The main R session keeps whatever version it loaded, even when the files
# change later (e.g. after an update while RStudio stays open). Then the two
# sides silently run different versions. In testing this made a run stopped
# with the Stop button show "DONE": the session still had the old
# stopCluster(). So: remember a fingerprint of the code files when the
# package is loaded from its source folder, and warn at the start of a run
# if the files changed since.
# =============================================================================

# .code_state: where remember_code_version() keeps what it found, for this R
# session (an environment, so the functions below can change it):
#   dir          the package's source folder ("" when installed normally)
#   fingerprint  code_fingerprint(dir) at load time (NA when unknown)
.code_state <- new.env(parent = emptyenv())

# One fingerprint of the package code: the md5 checksums (a short code that
# changes whenever a file's content changes) of all files in <code_dir>/R,
# pasted together in file-name order.
# code_dir: the package's source folder. Returns one string, or NA when the
# folder has no R files (e.g. an installed package).
code_fingerprint <- function(code_dir) {
  # files: the package's R files, sorted so the order is always the same
  files <- sort(list.files(file.path(code_dir, "R"), pattern = "\\.[Rr]$", full.names = TRUE))
  if (!length(files)) return(NA_character_)
  paste(unname(tools::md5sum(files)), collapse = "")
}

# Called once when the package is loaded (.onLoad in parallelobserver-package.R): stores the
# source folder and its fingerprint in .code_state. Returns the fingerprint
# (invisibly).
remember_code_version <- function() {
  # dir: the package's source folder, "" if it cannot be found
  dir <- tryCatch(package_code_dir(), error = function(e) "")
  .code_state$dir <- dir
  .code_state$fingerprint <- if (nzchar(dir)) code_fingerprint(dir) else NA_character_
  invisible(.code_state$fingerprint)
}

# For the monitor: does the main session run the same code as the files on
# disk (which the monitor itself uses)?
# info: the run's settings (read_run_info()); code_dir and code_fingerprint
# there were written by the main session at the start of the run.
# Returns extra screen lines (a warning), or nothing when all is well or
# nothing can be compared.
code_version_note <- function(info) {
  # dir: the main session's source folder; main: its fingerprint at load time
  dir <- info$code_dir %||% ""
  main <- info$code_fingerprint %||% ""
  if (is.na(dir) || is.na(main) || !nzchar(dir) || !nzchar(main)) return(character(0))
  # now: the fingerprint of the files as they are now
  now <- tryCatch(code_fingerprint(dir), error = function(e) NA_character_)
  if (is.na(now) || identical(now, main)) return(character(0))
  c("", "! The main R session runs an OLDER version of parallelobserver than the",
    "  files on disk. Its end of run (done / stopped) may be reported wrongly.",
    "  Reload it with pkgload::load_all() (or restart R) before the next run.")
}

# For the main session, at the start of a run (monitored_cluster()): did the
# code files change since this session loaded them?
# Returns NULL if all is well, otherwise the warning text.
outdated_code_message <- function() {
  # dir, old: source folder and fingerprint remembered at load time;
  # now: the fingerprint of the files as they are now
  dir <- .code_state$dir %||% ""
  old <- .code_state$fingerprint %||% NA_character_
  if (!nzchar(dir) || is.na(old)) return(NULL)
  now <- tryCatch(code_fingerprint(dir), error = function(e) NA_character_)
  if (is.na(now) || identical(now, old)) return(NULL)
  paste0("parallelobserver: its code files in ", dir, " changed after this R ",
         "session loaded them, so this session is running the OLD version ",
         "(the monitor window would use the new one). Reload first with ",
         "pkgload::load_all(\"", dir, "\") or restart R.")
}
