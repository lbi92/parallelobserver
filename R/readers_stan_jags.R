# =============================================================================
# readers_stan_jags.R - turning rstan and JAGS worker logs into progress
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Two readers (see the top of readers.R for what a reader returns):
#   read_stan()   rstan's "Chain k: Iteration: 200 / 2000" lines (exported)
#   read_jags()   rjags' text progress bar |*****   | 28% (exported; also
#                 used for jagsUI and R2jags, which run rjags)
# =============================================================================

#' Reader for rstan's progress lines
#'
#' rstan prints, per chain, `SAMPLING FOR MODEL '...' NOW (CHAIN k).` and
#' then lines like `Chain k: Iteration:  200 / 2000 [ 10%]  (Warmup)` (how
#' often is set by rstan's `refresh` argument; by default every 10%). Each
#' chain becomes one bar: marks = iteration, total = number of iterations.
#' A chain is finished when its last iteration or its
#' `Elapsed Time ... (Total)` line is seen. A worker that runs several chains
#' (more chains than cores) gets one bar per chain.
#'
#' With `refresh = 0` rstan prints no iterations, so no progress can be
#' shown.
#'
#' @param text Text of one worker log.
#' @return A list with `phase` and `bars`; see [register_reader()].
#' @export
read_stan <- function(text) {
  # lines: the log's lines; start_pat: a chain starts; iter_pat: an
  # iteration line (groups: chain number, iteration, total); total_pat: the
  # "... seconds (Total)" line at a chain's end
  lines <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1]]
  start_pat <- "SAMPLING FOR MODEL .* NOW \\(CHAIN [0-9]+\\)"
  iter_pat <- "^(Chain ([0-9]+): +)?Iteration: *([0-9]+) */ *([0-9]+)"
  total_pat <- "^(Chain ([0-9]+): +)?.*seconds \\(Total\\)"
  # only the lines that matter (a log can hold a lot of other output)
  rel <- lines[grepl(start_pat, lines) | grepl(iter_pat, lines) | grepl(total_pat, lines)]
  # one element per bar (chain): label ("chain 2"), chain (its number as
  # text), marks (iteration), total (iterations), done
  label <- character(0); chain <- character(0)
  marks <- integer(0); total <- integer(0); done <- logical(0)
  # new_chain_announced: a "SAMPLING FOR MODEL" line was seen, so the next
  # iteration line belongs to a new bar
  new_chain_announced <- FALSE
  for (ln in rel) {
    if (grepl(start_pat, ln)) {
      new_chain_announced <- TRUE
      next
    }
    # m: the parts of an iteration line (none for other lines); n: bars so far
    m <- regmatches(ln, regexec(iter_pat, ln))[[1]]
    n <- length(label)
    if (length(m)) {
      # ch: chain number (text, may be ""); i: iteration; N: total
      ch <- m[3]; i <- as.integer(m[4]); N <- as.integer(m[5])
      # a new bar: announced, the first, another chain, the last one done,
      # or the count started again
      if (new_chain_announced || n == 0 || chain[n] != ch || done[n] || i < marks[n]) {
        label <- c(label, if (nzchar(ch)) paste("chain", ch) else "")
        chain <- c(chain, ch)
        marks <- c(marks, 0L); total <- c(total, N); done <- c(done, FALSE)
        n <- n + 1L
        new_chain_announced <- FALSE
      }
      marks[n] <- min(i, N)
      total[n] <- N
      done[n] <- i >= N
    } else if (n > 0 && !done[n]) {
      # "Elapsed Time ... (Total)": the chain has ended (ch: its number)
      ch <- regmatches(ln, regexec(total_pat, ln))[[1]][3]
      if (!nzchar(ch) || identical(ch, chain[n])) {
        done[n] <- TRUE
        marks[n] <- total[n]
      }
    }
  }
  if (!length(label)) {
    # no iteration line yet. has_output: anything printed (e.g. compiling)
    has_output <- grepl("[^[:space:]]", text)
    return(list(phase = if (has_output) "preparing" else "starting", bars = empty_bars()))
  }
  bars <- data.frame(label = label, marks = as.integer(marks), total = as.integer(total),
                     done = done, stringsAsFactors = FALSE)
  list(phase = if (done[length(done)]) "between" else "sampling", bars = bars)
}

#' Reader for rjags' text progress bar
#'
#' rjags (also used by jagsUI and R2jags) draws a text bar of 50 steps:
#' `|**************                                    |  28%`, redrawn on
#' the same line (with `\r`). Adaptation uses `+`, burn-in and sampling use
#' `*`. Each bar becomes one bar here: marks = percent, total = 100.
#'
#' rjags draws this bar only in an interactive R session and when it is not
#' switched off (jagsUI switches it off when running chains in parallel).
#' In monitored workers this package switches it on (see
#' [monitored_run()]). rjags shows no bar for fewer than 100 iterations.
#'
#' @param text Text of one worker log.
#' @return A list with `phase`, `bars` and (while adapting) `note`; see
#'   [register_reader()].
#' @export
read_jags <- function(text) {
  # tokens: the pieces between line ends and carriage returns (each redraw
  # of the bar is one piece); m: the parts of each bar drawing (symbols,
  # percent)
  tokens <- strsplit(text, "[\r\n]+")[[1]]
  m <- regmatches(tokens, regexec("^ *\\|([*+]*) *\\| *([0-9]+)%", tokens))
  m <- m[lengths(m) > 0]
  if (!length(m)) {
    # no bar yet. has_output: anything printed
    has_output <- grepl("[^[:space:]]", text)
    return(list(phase = if (has_output) "preparing" else "starting", bars = empty_bars()))
  }
  # pct: the percent of each drawing; sym: its bar character
  pct <- as.integer(vapply(m, `[`, "", 3))
  sym <- substr(vapply(m, `[`, "", 2), 1, 1)   # "+", "*" or "" (at 0%)
  # a new bar starts at 0% (always drawn first), when the percentage goes
  # down, or when the bar character changes (adaptation -> burn-in)
  # n: drawings; id: the bar each drawing belongs to; cur: the current bar;
  # cur_sym: its character
  n <- length(pct)
  id <- integer(n)
  cur <- 0L
  cur_sym <- ""
  for (i in seq_len(n)) {
    if (i == 1L || pct[i] == 0L || pct[i] < pct[i - 1L] ||
        (nzchar(sym[i]) && nzchar(cur_sym) && sym[i] != cur_sym)) {
      cur <- cur + 1L
      cur_sym <- ""
    }
    if (nzchar(sym[i])) cur_sym <- sym[i]
    id[i] <- cur
  }
  # last: the last drawing of each bar; adapting: per bar, drawn with "+"
  last <- !duplicated(id, fromLast = TRUE)
  adapting <- as.vector(tapply(sym == "+", id, any))
  # a bar that has only drawn its 0% so far: not known yet which kind
  known <- as.vector(tapply(nzchar(sym), id, any))
  # all_bars: every bar; bars: the burn-in and sampling bars
  all_bars <- data.frame(label = "", marks = pct[last], total = 100L, done = pct[last] >= 100,
                         stringsAsFactors = FALSE)
  # Adaptation bars are shown as a note, not counted as bars: whether JAGS
  # adapts depends on the model, while burn-in and sampling bars follow
  # from the user's settings (so bars_total can be known in advance).
  bars <- all_bars[known & !adapting, , drop = FALSE]
  rownames(bars) <- NULL
  # k: the latest bar
  k <- nrow(all_bars)
  if (!known[k]) {
    return(list(phase = "preparing", bars = bars,
                note = if (nrow(bars)) "starting next bar" else "starting"))
  }
  if (adapting[k]) {
    note <- if (all_bars$done[k]) "adaptation finished" else sprintf("adapting %d%%", all_bars$marks[k])
    return(list(phase = "preparing", bars = bars, note = note))
  }
  list(phase = if (bars$done[nrow(bars)]) "between" else "sampling", bars = bars)
}
