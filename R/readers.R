# Readers: one small function per engine that turns the text of ONE worker
# log into progress.
#
# A reader gets the log text (lines written by this package, starting with
# "[observer]", are already removed) and returns a list with
#   phase: "starting"  - nothing printed yet
#          "preparing" - output, but no progress bar yet (e.g. compiling)
#          "sampling"  - a progress bar is running
#          "between"   - the latest bar is finished (next chunk/chain may follow)
#   bars:  data.frame, one row per progress bar seen, in order, with columns
#          label (e.g. "chain 2" or ""), marks, total, done (TRUE/FALSE)
#   note:  optional short text shown instead of "preparing" / "sampling"
#          (e.g. "adapting 40%")
#   messages: optional data.frame(type, message) of the sampler's own notes
#          and warnings in the log, in order (type "NOTE" or "WARNING")
#
# New engines: write such a function and call register_reader("name", fun).
# Nothing else in the package needs to change.

.reader_registry <- new.env(parent = emptyenv())

#' Add or replace the reader for an engine
#' @param engine Name used in `monitored_cluster(engine = ...)`.
#' @param fun Function(text) returning `list(phase, bars)` (see readers.R).
#' @export
register_reader <- function(engine, fun) {
  stopifnot(is.character(engine), length(engine) == 1, is.function(fun))
  assign(engine, fun, envir = .reader_registry)
  invisible(fun)
}

#' Get the reader for an engine
#' @param engine Engine name.
#' @export
get_reader <- function(engine) {
  if (!exists(engine, envir = .reader_registry, inherits = FALSE)) {
    stop("No reader for engine '", engine, "'. Known: ",
         paste(ls(.reader_registry), collapse = ", "), call. = FALSE)
  }
  get(engine, envir = .reader_registry, inherits = FALSE)
}

empty_bars <- function() {
  data.frame(label = character(0), marks = integer(0), total = integer(0),
             done = logical(0), stringsAsFactors = FALSE)
}

# Remove our own "[observer] ..." lines. They start with a newline, so one
# written in the middle of a progress bar is removed together with that
# newline and the bar becomes one piece again.
strip_observer_lines <- function(text) {
  gsub("\n?\\[observer\\][^\n]*\n?", "\n", text, perl = TRUE)
}

#' Reader for nimble's MCMC progress bar
#'
#' nimble prints a ruler `|-------------|-------------|-------------|-------------|`
#' and then `|`, one `-` per step and a closing `|`. In nimble 1.4.1 the
#' bar has 55 steps (the ruler is 57 characters wide; total = width - 2), so
#' the total is taken from the ruler rather than fixed. With `niter` below
#' 55 nimble prints no bar at all; then `running chain k...` (printed by
#' `runMCMC()` before each chain) still shows that sampling has started.
#' `running chain k...` also becomes the bar's label (`run_status()` turns
#' it into the run's chain number, see `relabel_chains()`). nimble's own
#' notes and warnings (`[Note] ...`, `[Warning] ...`) are returned as
#' `messages`.
#'
#' @param text Text of one worker log.
#' @export
read_nimble <- function(text) {
  text <- gsub("\r\n?", "\n", text)
  messages <- nimble_messages(text)
  rulers <- gregexpr("\\|-+\\|-+\\|-+\\|-+\\|", text)[[1]]
  if (rulers[1] == -1) {
    has_output <- grepl("[^[:space:]]", text)
    chain <- regmatches(text, gregexpr("running chain [0-9]+", text))[[1]]
    if (length(chain)) {
      # sampling without a progress bar (a short run)
      return(list(phase = "sampling", bars = empty_bars(), messages = messages,
                  note = paste(sub("running ", "", chain[length(chain)]),
                               "- sampling (no progress bar)")))
    }
    return(list(phase = if (has_output) "preparing" else "starting", bars = empty_bars(),
                messages = messages))
  }
  starts <- as.integer(rulers)
  widths <- attr(rulers, "match.length")
  n <- length(starts)
  bars <- empty_bars()
  prev_end <- 0L
  for (i in seq_len(n)) {
    ruler_end <- starts[i] + widths[i] - 1L
    seg_end <- if (i < n) starts[i + 1] - 1L else nchar(text)
    total <- widths[i] - 2L
    before <- substr(text, prev_end + 1L, starts[i] - 1L)
    chain <- regmatches(before, gregexpr("running chain [0-9]+", before))[[1]]
    label <- if (length(chain)) sub("running ", "", chain[length(chain)]) else ""
    seg <- substr(text, ruler_end + 1L, seg_end)
    open <- regexpr("|", seg, fixed = TRUE)
    marks <- 0L
    done <- FALSE
    bar_end <- ruler_end   # where this bar's text ends (for the next label)
    if (open > 0) {
      rest <- substr(seg, open + 1L, nchar(seg))
      close <- regexpr("|", rest, fixed = TRUE)
      bar_end <- ruler_end + open
      if (close > 0) {
        done <- TRUE
        rest <- substr(rest, 1L, close - 1L)
        bar_end <- ruler_end + open + close
      }
      # count the leading run of '-' on each line: other output that lands
      # in the middle of a bar is ignored
      lines <- strsplit(rest, "\n", fixed = TRUE)[[1]]
      runs <- regmatches(lines, regexpr("^-*", lines))
      marks <- sum(nchar(runs))
      if (done) marks <- total
      marks <- min(marks, total)
    }
    bars <- rbind(bars, data.frame(label = label, marks = as.integer(marks),
                                   total = as.integer(total), done = done,
                                   stringsAsFactors = FALSE))
    prev_end <- bar_end
  }
  phase <- if (bars$done[n]) "between" else "sampling"
  list(phase = phase, bars = bars, messages = messages)
}

# nimble's own notes and warnings in a log, in order. nimble writes
#   "  [Note] ..." and "  [Warning] ..." (a long one goes on over indented
#   lines, e.g. "         To see which variables ..."), and from compiled
#   code "Warning: ...", "Run-time warning: ...", "Warning from C++: ...".
# R's "Warning message:" is not one of them (this package logs R warnings
# itself, see worker_logging.R).
nimble_messages <- function(text) {
  none <- data.frame(type = character(0), message = character(0), stringsAsFactors = FALSE)
  if (!grepl("[Note]", text, fixed = TRUE) && !grepl("arning", text, fixed = TRUE)) return(none)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  tag <- "^[[:space:]]*\\[(Note|Warning)\\][[:space:]]*"
  cpp <- "^[[:space:]]*(Run-time [Ww]arning|Warning from C\\+\\+|[Ww]arning):"
  is_tag <- grepl(tag, lines)
  is_cpp <- !is_tag & grepl(cpp, lines)
  starts <- which(is_tag | is_cpp)
  if (!length(starts)) return(none)
  type <- ifelse(grepl("^[[:space:]]*\\[Note\\]", lines[starts]), "NOTE", "WARNING")
  msg <- ifelse(is_tag[starts], sub(tag, "", lines[starts]), trimws(lines[starts]))
  # continuation lines: indented by 4 or more spaces, not a new message
  for (i in seq_along(starts)) {
    j <- starts[i] + 1L
    while (j <= length(lines) && grepl("^ {4,}[^[:space:]]", lines[j]) && !is_tag[j] && !is_cpp[j]) {
      msg[i] <- paste(msg[i], trimws(lines[j]))
      j <- j + 1L
    }
  }
  data.frame(type = type, message = trimws(msg), stringsAsFactors = FALSE)
}

# Lines this package wrote about errors / warnings, per worker log
observer_events <- function(text) {
  lines <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1]]
  ev <- grep("^\\[observer\\] [0-9-]+ [0-9:]+ (ERROR|WARNING):", lines, value = TRUE)
  if (!length(ev)) {
    return(data.frame(time = character(0), type = character(0), message = character(0),
                      stringsAsFactors = FALSE))
  }
  m <- regmatches(ev, regexec("^\\[observer\\] ([0-9-]+ [0-9:]+) (ERROR|WARNING): (.*)$", ev))
  data.frame(time = vapply(m, `[`, "", 2), type = vapply(m, `[`, "", 3),
             message = vapply(m, `[`, "", 4), stringsAsFactors = FALSE)
}

.onLoad <- function(libname, pkgname) {
  register_reader("nimble", read_nimble)
  register_reader("stan", read_stan)
  register_reader("jags", read_jags)
  register_sendData_method()
  remember_code_version()
}
