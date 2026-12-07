# Is the code running in this R session the code on disk?
#
# The monitor window always reads the package code from disk when it starts.
# The main R session keeps whatever version it loaded, even when the files
# change later (e.g. after an update while RStudio stays open). Then the two
# sides silently run different versions. In testing this made a run stopped
# with the Stop button show "DONE": the session still had the old
# stopCluster(). So: remember a fingerprint of the code files when the
# package is loaded from its source folder, and warn at the start of a run
# if the files changed since.

.code_state <- new.env(parent = emptyenv())

code_fingerprint <- function(code_dir) {
  files <- sort(list.files(file.path(code_dir, "R"), pattern = "\\.[Rr]$", full.names = TRUE))
  if (!length(files)) return(NA_character_)
  paste(unname(tools::md5sum(files)), collapse = "")
}

remember_code_version <- function() {
  dir <- tryCatch(package_code_dir(), error = function(e) "")
  .code_state$dir <- dir
  .code_state$fingerprint <- if (nzchar(dir)) code_fingerprint(dir) else NA_character_
  invisible(.code_state$fingerprint)
}

# For the monitor window: does the main session run the same code as the
# files on disk (which the monitor itself uses)? Returns extra screen lines.
code_version_note <- function(info) {
  dir <- info$code_dir %||% ""
  main <- info$code_fingerprint %||% ""
  if (is.na(dir) || is.na(main) || !nzchar(dir) || !nzchar(main)) return(character(0))
  now <- tryCatch(code_fingerprint(dir), error = function(e) NA_character_)
  if (is.na(now) || identical(now, main)) return(character(0))
  c("", "! The main R session runs an OLDER version of parallelobserver than the",
    "  files on disk. Its end of run (done / stopped) may be reported wrongly.",
    "  Reload it with pkgload::load_all() (or restart R) before the next run.")
}

# NULL if all is well, otherwise the warning text
outdated_code_message <- function() {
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
