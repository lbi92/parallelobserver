# Is a process still running? Read-only checks only.
#
# Windows: `tasklist`. Do NOT use tools::pskill(pid, 0) here: on Windows it
# terminates the process instead of only checking it (tested).
# A full `tasklist` can take 10+ seconds on a busy machine, so we ask only
# for the program names we need (e.g. "Rscript.exe", "rsession.exe"), or
# for single process ids; each such call takes well under a second.
# Mac/Linux: `ps`.
#
# Process ids get reused, so we also compare the program name that was
# recorded at the start.

tasklist_rows <- function(filter = NULL) {
  args <- c("/FO", "CSV", "/NH")
  if (!is.null(filter)) args <- c(args, "/FI", shQuote(filter))
  out <- tryCatch(suppressWarnings(system2("tasklist", args, stdout = TRUE, stderr = FALSE)),
                  error = function(e) NULL)
  if (is.null(out)) return(NULL)                 # the check itself failed
  out <- out[startsWith(out, "\"")]              # "INFO: no tasks ..." -> no rows
  if (!length(out)) {
    return(data.frame(pid = integer(0), name = character(0), stringsAsFactors = FALSE))
  }
  tab <- tryCatch(utils::read.csv(text = out, header = FALSE, stringsAsFactors = FALSE,
                                  encoding = "UTF-8"),
                  error = function(e) NULL)
  if (is.null(tab) || ncol(tab) < 2) return(NULL)
  data.frame(pid = suppressWarnings(as.integer(tab[[2]])), name = tab[[1]],
             stringsAsFactors = FALSE)
}

# Table of running processes (pid, name). With `names` and/or `pids` only
# those are looked up (fast); without, everything is listed.
# Returns NULL when the check failed.
process_table <- function(names = NULL, pids = NULL) {
  names <- unique(names[!is.na(names) & nzchar(names)])
  pids <- unique(pids[!is.na(pids)])
  if (.Platform$OS.type == "windows") {
    if (!length(names) && !length(pids)) return(tasklist_rows())
    parts <- c(lapply(names, function(n) tasklist_rows(paste("IMAGENAME eq", n))),
               lapply(pids, function(p) tasklist_rows(paste("PID eq", p))))
    if (any(vapply(parts, is.null, logical(1)))) return(NULL)
    tab <- do.call(rbind, parts)
    return(tab[!duplicated(tab$pid), , drop = FALSE])
  }
  out <- tryCatch(suppressWarnings(system2("ps", c("-A", "-o", "pid=,comm="),
                                           stdout = TRUE, stderr = FALSE)),
                  error = function(e) NULL)
  if (is.null(out) || !length(out)) return(NULL)
  out <- trimws(out)
  data.frame(pid = suppressWarnings(as.integer(sub(" .*$", "", out))),
             name = basename(sub("^[0-9]+ +", "", out)), stringsAsFactors = FALSE)
}

# Returns TRUE / FALSE per pid, or NA when the check itself failed
# (then the watchdog must not claim that something stopped).
pids_alive <- function(pids, names = NULL, table = NULL) {
  if (!length(pids)) return(logical(0))
  if (is.null(table)) {
    by_pid <- if (is.null(names)) pids else pids[is.na(names) | !nzchar(names)]
    table <- process_table(names = names, pids = by_pid)
  }
  if (is.null(table)) return(rep(NA, length(pids)))
  alive <- pids %in% table$pid
  if (!is.null(names) && length(names) == length(pids)) {
    for (i in which(alive)) {
      if (!is.na(names[i]) && nzchar(names[i])) {
        alive[i] <- any(tolower(table$name[table$pid == pids[i]]) == tolower(names[i]))
      }
    }
  }
  alive
}

process_names <- function(pids, table = process_table(pids = pids)) {
  if (is.null(table)) return(rep(NA_character_, length(pids)))
  vapply(pids, function(p) {
    n <- table$name[table$pid == p]
    if (length(n)) n[1] else NA_character_
  }, character(1))
}
