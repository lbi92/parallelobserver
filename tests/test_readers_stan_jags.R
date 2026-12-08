# =============================================================================
# test_readers_stan_jags.R - tests: the rstan and JAGS readers
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Readers for rstan and rjags / jagsUI. Fixtures are real worker logs:
#   stan_two_chains.log  rstan 2.32.7, one worker that ran chains 2 and 3
#   jags_two_chains.log  jagsUI 1.6.3 parallel, one worker that ran 2 chains
#                        (burn-in + sampling bar each; model does not adapt)
#   jags_adapt.log       rjags 4-17 with adaptation, burn-in and sampling
#                        (run like jagsUI: inside capture.output)
# Run with dev/run_unit_tests.R
#
# What is inside:
#   Stan: read_stan() on the whole log and on the log cut at several points
#   (during a chain, between chains, before the first iteration), a second
#   sampling() call, lines without "Chain k:", Windows line ends
#   JAGS: read_jags() on the whole log and cut at several points; the
#   adaptation bar ("+") is a note, not a counted bar
#   [observer] lines in the middle of a bar
#
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("read_stan")) library(parallelobserver)
# Read a file of tests/fixtures as one text (works from the package folder
# and from tests/). name: the file name; p: its path.
fixture <- function(name) {
  p <- file.path("tests", "fixtures", name)
  if (!file.exists(p)) p <- file.path("fixtures", name)
  readChar(p, file.size(p), useBytes = TRUE)
}
# text up to (and including) the first line that contains `pattern`
# (a log as it looked at that moment). pos: where pattern starts; end:
# the end of that line, counted from pos.
cut_after <- function(text, pattern) {
  pos <- regexpr(pattern, text, fixed = TRUE)
  stopifnot(pos > 0)
  end <- regexpr("\n", substr(text, pos, nchar(text)), fixed = TRUE)
  substr(text, 1, pos + end - 1)
}

## ---- Stan ------------------------------------------------------------------
# stan: the Stan log without [observer] lines; r: a reader's result
stan <- strip_observer_lines(fixture("stan_two_chains.log"))
r <- read_stan(stan)
stopifnot(r$phase == "between", nrow(r$bars) == 2,
          identical(r$bars$label, c("chain 2", "chain 3")),
          all(r$bars$total == 20000), all(r$bars$done), all(r$bars$marks == 20000))

# during chain 3
r <- read_stan(cut_after(stan, "Chain 3: Iteration:  6000"))
stopifnot(r$phase == "sampling", nrow(r$bars) == 2, r$bars$done[1], !r$bars$done[2],
          r$bars$marks[2] == 6000, r$bars$label[2] == "chain 3")

# chain 3 announced, no iteration yet: chain 2 finished, nothing new counted
r <- read_stan(cut_after(stan, "NOW (CHAIN 3)"))
stopifnot(r$phase == "between", nrow(r$bars) == 1)

# before the first iteration line
r <- read_stan(cut_after(stan, "Gradient evaluation took"))
stopifnot(r$phase == "preparing", nrow(r$bars) == 0)
stopifnot(read_stan("")$phase == "starting")

# last iteration line seen, "(Total)" not yet: counts as finished
r <- read_stan(cut_after(stan, "Chain 2: Iteration: 20000 / 20000"))
stopifnot(r$phase == "between", r$bars$done)

# the same chain number again (a second sampling() call): a new bar
two_fits <- paste0(cut_after(stan, "Chain 2:                20.06 seconds (Total)"),
                   "SAMPLING FOR MODEL 'm' NOW (CHAIN 2).\nChain 2: Iteration:  1 / 1000 [  0%]  (Warmup)\n")
r <- read_stan(two_fits)
stopifnot(nrow(r$bars) == 2, r$bars$done[1], !r$bars$done[2], r$bars$total[2] == 1000)

# lines without the "Chain k:" prefix
r <- read_stan("Iteration:   1 / 400 [  0%]  (Warmup)\nIteration: 200 / 400 [ 50%]  (Warmup)\n")
stopifnot(r$phase == "sampling", r$bars$marks == 200, r$bars$total == 400, r$bars$label == "")

# Windows line ends
r <- read_stan(gsub("\n", "\r\n", cut_after(stan, "Chain 2: Iteration: 10001")))
stopifnot(r$bars$marks == 10001)

## ---- JAGS ------------------------------------------------------------------
# jags: the JAGS log without [observer] lines
jags <- strip_observer_lines(fixture("jags_two_chains.log"))
r <- read_jags(jags)
stopifnot(r$phase == "between", nrow(r$bars) == 4, all(r$bars$done),
          all(r$bars$total == 100), all(r$bars$marks == 100))

# during the third bar (burn-in of the second chain): cut after a "| 40%"
# pieces: the log split at each "\r" (each redraw of the bar);
# at40: the pieces where a bar is at 40%
pieces <- strsplit(jags, "\r", fixed = TRUE)[[1]]
at40 <- which(grepl("\\|  40%", pieces))
stopifnot(length(at40) == 4)
r <- read_jags(paste(pieces[1:at40[3]], collapse = "\r"))
stopifnot(r$phase == "sampling", nrow(r$bars) == 3, all(r$bars$done[1:2]),
          !r$bars$done[3], r$bars$marks[3] == 40)

# nothing printed / only compiling
stopifnot(read_jags("")$phase == "starting")
r <- read_jags("Compiling model graph\n   Resolving undeclared variables\n")
stopifnot(r$phase == "preparing", nrow(r$bars) == 0)

# with adaptation: the "+" bar is a note, not a counted bar
# adapt: the log with adaptation; plus40 / plus100: adaptation bar at 40% /
# 100%; zero: bars at 0%; star100 / star40: "*" bars at 100% / 40%;
# next0: the next bar's 0% after the first finished bar
adapt <- fixture("jags_adapt.log")
r <- read_jags(adapt)
stopifnot(r$phase == "between", nrow(r$bars) == 2, all(r$bars$done))
pieces <- strsplit(adapt, "\r", fixed = TRUE)[[1]]
plus40 <- which(grepl("^ *\\|\\++ *\\|  40%", pieces))
stopifnot(length(plus40) == 1)
r <- read_jags(paste(pieces[1:plus40], collapse = "\r"))
stopifnot(r$phase == "preparing", nrow(r$bars) == 0, r$note == "adapting 40%")
# first bar has only drawn its 0%: kind not known yet, nothing counted
zero <- which(grepl("\\|   0%", pieces))
r <- read_jags(paste(pieces[1:zero[1]], collapse = "\r"))
stopifnot(r$phase == "preparing", nrow(r$bars) == 0, r$note == "starting")
# next bar has only drawn its 0% after a finished bar
star100 <- which(grepl("^ *\\|\\*+\\| 100%", pieces))
next0 <- min(zero[zero > star100[1]])
r <- read_jags(paste(pieces[1:next0], collapse = "\r"))
stopifnot(r$phase == "preparing", nrow(r$bars) == 1, r$note == "starting next bar")
# right after the adaptation bar finished
plus100 <- which(grepl("^ *\\|\\++\\| 100%", pieces))
r <- read_jags(paste(pieces[1:plus100], collapse = "\r"))
stopifnot(r$phase == "preparing", r$note == "adaptation finished")
# second bar (burn-in) at 40%: one counted bar
star40 <- which(grepl("^ *\\|\\*+ *\\|  40%", pieces))
r <- read_jags(paste(pieces[1:star40[1]], collapse = "\r"))
stopifnot(r$phase == "sampling", nrow(r$bars) == 1, r$bars$marks == 40)

# our own [observer] line in the middle of a bar
txt <- paste0("\r  |**********                                        |  20%",
              "\n[observer] 2026-12-07 10:00:00 WARNING: something\n",
              "\r  |***************                                   |  30%")
r <- read_jags(strip_observer_lines(txt))
stopifnot(nrow(r$bars) == 1, r$bars$marks == 30)

cat("test_readers_stan_jags.R: all passed\n")
