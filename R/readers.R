# =============================================================================
# readers.R - turning a worker log into progress (nimble; the reader system)
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Readers: one small function per engine that turns the text of ONE worker
# log into progress.
#
# A reader gets the log text (lines written by this package, starting with
# "[observer]", are already removed) and returns a list with
#   phase: "starting"  - nothing printed yet
#          "preparing" - output, but no progress bar yet (e.g. compiling)
#          "sampling"  - a progress bar is running (or, nimble, a short run
#                        without a bar is sampling)
#          "between"   - the latest bar is finished (next chunk/chain may follow)
#   bars:  data.frame, one row per progress bar seen, in order, with columns
#          label (e.g. "chain 2" or ""), marks, total, done (TRUE/FALSE)
#   note:  optional short text shown instead of "preparing" / "sampling"
#          (e.g. "adapting 40%", "chain 1 - sampling (no progress bar)")
#   messages: optional data.frame(type, message) of the sampler's own notes
#          and warnings in the log, in order (type "NOTE" or "WARNING")
#
# New engines: write such a function and call register_reader("name", fun).
# Nothing else in the package needs to change.
#
# What is inside:
#   .reader_registry, register_reader(), get_reader()   the readers by engine
#   is_builtin_reader()     is it the package's own reader for an engine?
#   empty_bars()            a bars table without rows
#   strip_observer_lines()  removes this package's own lines from a log
#   read_nimble()           the nimble reader (exported)
#   nimble_messages()       nimble's [Note] / [Warning] lines
#   observer_events()       the errors / warnings this package logged
# (The rstan and JAGS readers are in readers_stan_jags.R.)
# =============================================================================

# .reader_registry: the readers, one per engine name ("nimble", "stan",
# "jags", and any added with register_reader())
.reader_registry <- new.env(parent = emptyenv())
# Whether `fun` is the reader that comes with the package for `engine`
# (the monitor's process has those; any other reader, also one that
# replaces a built-in reader, is saved with the run as reader.rds).
# engine: engine name; fun: a reader function. Returns TRUE / FALSE.
is_builtin_reader <- function(engine, fun) {
  builtin <- switch(engine, nimble = read_nimble, stan = read_stan, jags = read_jags, NULL)
  !is.null(builtin) && identical(fun, builtin)
}

#' Add or replace the reader for an engine
#'
#' A reader turns the text of one worker log into progress. Use this to
#' monitor a sampler this package does not know yet. Register it before the
#' run starts: the run saves it in its log folder (`reader.rds`), so the
#' monitor's own R process can use it. Like a notification function, it
#' runs there, so it must use only base R and its own argument.
#'
#' @param engine Name used in `monitored_cluster(engine = ...)`.
#' @param fun Function(text) returning `list(phase, bars)`: `phase` one of
#'   `"starting"`, `"preparing"`, `"sampling"`, `"between"`; `bars` a
#'   data.frame with one row per progress bar seen (columns `label`,
#'   `marks`, `total`, `done`). Optional: `note` (short text shown instead of
#'   the phase) and `messages` (data.frame(type, message), type `"NOTE"` or
#'   `"WARNING"`). See [read_nimble()] for a reader of this package.
#' @return `fun`, invisibly.
#' @examples
#' \dontrun{
#' # a sampler that prints "iteration 120 of 1000"
#' read_mine <- function(text) {
#'   m <- regmatches(text, gregexpr("iteration [0-9]+ of [0-9]+", text))[[1]]
#'   if (!length(m)) {
#'     return(list(phase = "preparing",
#'                 bars = data.frame(label = character(0), marks = integer(0),
#'                                   total = integer(0), done = logical(0))))
#'   }
#'   n <- as.integer(strsplit(sub("iteration ", "", m[length(m)]), " of ")[[1]])
#'   list(phase = if (n[1] < n[2]) "sampling" else "between",
#'        bars = data.frame(label = "", marks = n[1], total = n[2], done = n[1] >= n[2]))
#' }
#' register_reader("mine", read_mine)
#' cl <- monitored_cluster(3, engine = "mine")
#' }
#' @export
register_reader <- function(engine, fun) {
  stopifnot(is.character(engine), length(engine) == 1, is.function(fun))
  assign(engine, fun, envir = .reader_registry)
  invisible(fun)
}

#' Get the reader for an engine
#'
#' @param engine Engine name (`"nimble"`, `"stan"`, `"jags"`, or one added
#'   with [register_reader()]).
#' @return The reader function; an error names the known engines when
#'   there is none.
#' @export
get_reader <- function(engine) {
  if (!exists(engine, envir = .reader_registry, inherits = FALSE)) {
    stop("No reader for engine '", engine, "'. Known: ",
         paste(ls(.reader_registry), collapse = ", "), call. = FALSE)
  }
  get(engine, envir = .reader_registry, inherits = FALSE)
}

# A bars table without rows (the columns a reader returns).
empty_bars <- function() {
  data.frame(label = character(0), marks = integer(0), total = integer(0),
             done = logical(0), stringsAsFactors = FALSE)
}

# Remove our own "[observer] ..." lines. They start with a newline, so one
# written in the middle of a progress bar is removed together with that
# newline and the bar becomes one piece again.
# text: a log's text. Returns the text without them.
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
#' @return A list with `phase`, `bars`, `messages` and (sometimes) `note`;
#'   see [register_reader()].
#' @export
read_nimble <- function(text) {
  # Windows line ends -> "\n"; messages: nimble's notes and warnings;
  # rulers: where each ruler (the line above a bar) starts
  text <- gsub("\r\n?", "\n", text)
  messages <- nimble_messages(text)
  rulers <- gregexpr("\\|-+\\|-+\\|-+\\|-+\\|", text)[[1]]
  if (rulers[1] == -1) {
    # no bar yet. has_output: anything printed; chain: the "running chain k"
    # lines (a short run without a bar)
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
  # starts, widths: position and width of each ruler; n: number of bars;
  # bars: the result table; prev_end: where the previous bar's text ended
  starts <- as.integer(rulers)
  widths <- attr(rulers, "match.length")
  n <- length(starts)
  bars <- empty_bars()
  prev_end <- 0L
  for (i in seq_len(n)) {
    # ruler_end: last character of this ruler; seg_end: end of this bar's
    # part of the text (up to the next ruler); total: steps of the bar;
    # before: the text between the previous bar and this ruler (where
    # "running chain k..." stands); label: e.g. "chain 2"
    ruler_end <- starts[i] + widths[i] - 1L
    seg_end <- if (i < n) starts[i + 1] - 1L else nchar(text)
    total <- widths[i] - 2L
    before <- substr(text, prev_end + 1L, starts[i] - 1L)
    chain <- regmatches(before, gregexpr("running chain [0-9]+", before))[[1]]
    label <- if (length(chain)) sub("running ", "", chain[length(chain)]) else ""
    # seg: the text after the ruler; open: the bar's opening "|";
    # marks: steps done; done: the closing "|" was printed
    seg <- substr(text, ruler_end + 1L, seg_end)
    open <- regexpr("|", seg, fixed = TRUE)
    marks <- 0L
    done <- FALSE
    bar_end <- ruler_end   # where this bar's text ends (for the next label)
    if (open > 0) {
      # rest: the bar's marks (up to the closing "|" if there is one)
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
  # phase: the last bar finished -> "between", else "sampling"
  phase <- if (bars$done[n]) "between" else "sampling"
  list(phase = phase, bars = bars, messages = messages)
}

# nimble's own notes and warnings in a log, in order. nimble writes
#   "  [Note] ..." and "  [Warning] ..." (a long one goes on over indented
#   lines, e.g. "         To see which variables ..."), and from compiled
#   code "Warning: ...", "Run-time warning: ...", "Warning from C++: ...".
# R's "Warning message:" is not one of them (this package logs R warnings
# itself, see worker_logging.R).
# text: a log's text. Returns data.frame(type, message), type "NOTE" or
# "WARNING"; a message that runs over several lines is one message.
nimble_messages <- function(text) {
  # none: the result when there is nothing (also the fast way out when the
  # text has no note or warning at all)
  none <- data.frame(type = character(0), message = character(0), stringsAsFactors = FALSE)
  if (!grepl("[Note]", text, fixed = TRUE) && !grepl("arning", text, fixed = TRUE)) return(none)
  # lines: the log's lines; tag: "[Note]" / "[Warning]" at the start of a
  # line; cpp: a warning from compiled code; is_tag, is_cpp: which lines
  # are such; starts: the lines where a message starts
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  tag <- "^[[:space:]]*\\[(Note|Warning)\\][[:space:]]*"
  cpp <- "^[[:space:]]*(Run-time [Ww]arning|Warning from C\\+\\+|[Ww]arning):"
  is_tag <- grepl(tag, lines)
  is_cpp <- !is_tag & grepl(cpp, lines)
  starts <- which(is_tag | is_cpp)
  if (!length(starts)) return(none)
  # type: NOTE or WARNING; msg: the message text (without the tag)
  type <- ifelse(grepl("^[[:space:]]*\\[Note\\]", lines[starts]), "NOTE", "WARNING")
  msg <- ifelse(is_tag[starts], sub(tag, "", lines[starts]), trimws(lines[starts]))
  # continuation lines: indented by 4 or more spaces, not a new message
  # (j: the line after the message's last line so far)
  for (i in seq_along(starts)) {
    j <- starts[i] + 1L
    while (j <= length(lines) && grepl("^ {4,}[^[:space:]]", lines[j]) && !is_tag[j] && !is_cpp[j]) {
      msg[i] <- paste(msg[i], trimws(lines[j]))
      j <- j + 1L
    }
  }
  data.frame(type = type, message = trimws(msg), stringsAsFactors = FALSE)
}

# Lines this package wrote about errors / warnings, per worker log:
# "[observer] 2026-12-08 13:46:10 ERROR: ..." (see worker_logging.R).
# text: a log's text. Returns data.frame(time, type, message), type
# "ERROR" or "WARNING".
observer_events <- function(text) {
  # lines: the log's lines; ev: those that are such events; m: their parts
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
