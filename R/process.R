# =============================================================================
# process.R - is a process still running? (read-only checks)
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# The watchdog checks that the main R session and the workers still run.
# Only read-only checks are used here.
#
# Windows: `tasklist`. Do NOT use tools::pskill(pid, 0) here: on Windows it
# terminates the process instead of only checking it (tested).
# A full `tasklist` can take 10+ seconds on a busy machine, so we ask only
# for the program names we need (e.g. "Rscript.exe", "rsession.exe"), or
# for single process ids; each such call takes well under a second.
# Mac/Linux: `ps` (see parse_ps_output()).
#
# Process ids get reused, so we also compare the program name that was
# recorded at the start.
#
# What is inside:
#   tasklist_rows()     one `tasklist` call as a table (Windows)
#   process_table()     the running processes (pid, name)
#   parse_ps_output()   the output of `ps` as a table (Mac / Linux)
#   pids_alive()        are these processes still running?
#   process_names()     the program names of these processes
# =============================================================================

# One call of Windows' `tasklist` as a table.
# filter: a tasklist filter such as "IMAGENAME eq Rscript.exe" or
# "PID eq 1234"; NULL lists all processes.
# Returns data.frame(pid, name) (no rows when nothing matches), or NULL
# when the check itself failed.
tasklist_rows <- function(filter = NULL) {
  # args: CSV output without a header line; out: the lines printed
  args <- c("/FO", "CSV", "/NH")
  if (!is.null(filter)) args <- c(args, "/FI", shQuote(filter))
  out <- tryCatch(suppressWarnings(system2("tasklist", args, stdout = TRUE, stderr = FALSE)),
                  error = function(e) NULL)
  if (is.null(out)) return(NULL)                 # the check itself failed
  out <- out[startsWith(out, "\"")]              # "INFO: no tasks ..." -> no rows
  if (!length(out)) {
    return(data.frame(pid = integer(0), name = character(0), stringsAsFactors = FALSE))
  }
  # tab: the CSV lines read as a table (column 1 = program, 2 = pid)
  tab <- tryCatch(utils::read.csv(text = out, header = FALSE, stringsAsFactors = FALSE,
                                  encoding = "UTF-8"),
                  error = function(e) NULL)
  if (is.null(tab) || ncol(tab) < 2) return(NULL)
  data.frame(pid = suppressWarnings(as.integer(tab[[2]])), name = tab[[1]],
             stringsAsFactors = FALSE)
}

# Table of running processes (pid, name). With `names` and/or `pids` only
# those are looked up (fast); without, everything is listed.
# names: program names (e.g. "Rscript.exe"); pids: process ids.
# Returns NULL when the check failed.
process_table <- function(names = NULL, pids = NULL) {
  names <- unique(names[!is.na(names) & nzchar(names)])
  pids <- unique(pids[!is.na(pids)])
  if (.Platform$OS.type == "windows") {
    if (!length(names) && !length(pids)) return(tasklist_rows())
    # parts: one small table per name and per pid; tab: all together, each
    # process once
    parts <- c(lapply(names, function(n) tasklist_rows(paste("IMAGENAME eq", n))),
               lapply(pids, function(p) tasklist_rows(paste("PID eq", p))))
    if (any(vapply(parts, is.null, logical(1)))) return(NULL)
    tab <- do.call(rbind, parts)
    return(tab[!duplicated(tab$pid), , drop = FALSE])
  }
  # Mac / Linux (not tested on those machines yet); out: the lines of `ps`
  out <- tryCatch(suppressWarnings(system2("ps", c("-A", "-o", "pid=,stat=,comm="),
                                           stdout = TRUE, stderr = FALSE)),
                  error = function(e) NULL)
  if (is.null(out) || !length(out)) return(NULL)
  parse_ps_output(out)
}

# Lines of `ps -A -o pid=,stat=,comm=`: "  812 Ss   /usr/lib/R/bin/exec/R".
# Mac gives the full path of the program (which may contain spaces), Linux
# the program name (at most 15 characters); either way the name is the last
# part. A "zombie" (state Z) has ended and only waits to be collected by its
# parent: it does not count as running.
# lines: the output lines. Returns data.frame(pid, name).
parse_ps_output <- function(lines) {
  lines <- trimws(lines)
  # m: per line the parts pid, state, program (lines that do not fit are
  # dropped)
  m <- regmatches(lines, regexec("^([0-9]+)[[:space:]]+([^[:space:]]+)[[:space:]]+(.+)$", lines))
  m <- m[lengths(m) == 4]
  if (!length(m)) return(data.frame(pid = integer(0), name = character(0), stringsAsFactors = FALSE))
  # pid, stat, name: the three parts; keep: not a zombie
  pid <- as.integer(vapply(m, `[`, "", 2))
  stat <- vapply(m, `[`, "", 3)
  name <- basename(vapply(m, `[`, "", 4))
  keep <- !startsWith(stat, "Z")
  data.frame(pid = pid[keep], name = name[keep], stringsAsFactors = FALSE)
}

# Are these processes still running?
# pids: process ids; names: the program name recorded for each at the start
# (a pid whose program changed is a reused id: not alive); table: a process
# table already read (process_table()), else it is read here.
# Returns TRUE / FALSE per pid, or NA when the check itself failed
# (then the watchdog must not claim that something stopped).
pids_alive <- function(pids, names = NULL, table = NULL) {
  if (!length(pids)) return(logical(0))
  if (is.null(table)) {
    # by_pid: the pids without a recorded name (looked up by id; the others
    # are found by their program name)
    by_pid <- if (is.null(names)) pids else pids[is.na(names) | !nzchar(names)]
    table <- process_table(names = names, pids = by_pid)
  }
  if (is.null(table)) return(rep(NA, length(pids)))
  # alive: the pid is running (and still the same program)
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

# The program names of these processes (e.g. "Rscript.exe"), NA for those
# not found or when the check failed. pids: process ids; table: a process
# table (read here if not given).
process_names <- function(pids, table = process_table(pids = pids)) {
  if (is.null(table)) return(rep(NA_character_, length(pids)))
  vapply(pids, function(p) {
    # n: the name(s) listed for this pid
    n <- table$name[table$pid == p]
    if (length(n)) n[1] else NA_character_
  }, character(1))
}
