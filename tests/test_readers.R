# =============================================================================
# test_readers.R - tests: the nimble reader, [observer] lines, the registry
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Unit tests without nimble or workers. Run with dev/run_unit_tests.R
# (or R CMD check once the package is installed).
#
# What is inside (each "##" block is one group of checks):
#   read_nimble() on a real nimble log (tests/fixtures/nimble_bars.log)
#   read_nimble() on made-up pieces: half a bar, other output inside a bar,
#   Windows line ends, another bar width
#   observer_events(): the [observer] WARNING / ERROR lines
#   the reader registry: get_reader(), register_reader()
#
# Stops with an error at the first check that fails.
# =============================================================================
if (!exists("read_nimble")) library(parallelobserver)
# Read a file of tests/fixtures as one text (works from the package folder
# and from tests/). name: the file name; p: its path.
fixture <- function(name) {
  p <- file.path("tests", "fixtures", name)
  if (!file.exists(p)) p <- file.path("fixtures", name)
  paste(readLines(p, warn = FALSE), collapse = "\n")
}

# ruler: the first line of nimble's progress bar
# r: a reader's result (phase, bars); txt: a made-up piece of log;
# ev: the [observer] events found
ruler <- "|-------------|-------------|-------------|-------------|"

## real nimble 1.4.1 log: 10 bars, all 55 marks, labels from runMCMC
r <- read_nimble(fixture("nimble_bars.log"))
stopifnot(r$phase == "between", nrow(r$bars) == 10, all(r$bars$total == 55),
          all(r$bars$done), all(r$bars$marks == 55))
stopifnot(identical(r$bars$label, c("chain 1", rep("", 7), "chain 1", "chain 2")))

## nothing yet / compiling
stopifnot(read_nimble("")$phase == "starting")
stopifnot(read_nimble("Defining model\nCompiling\n")$phase == "preparing")

## bar half way
r <- read_nimble(paste0("Compiling\nrunning chain 3...\n", ruler, "\n|", strrep("-", 20)))
stopifnot(r$phase == "sampling", r$bars$marks == 20, r$bars$total == 55,
          !r$bars$done, r$bars$label == "chain 3")

## other output in the middle of a bar is not counted
txt <- paste0(ruler, "\n|", strrep("-", 10), "warning: value -Inf here\n", strrep("-", 5))
stopifnot(read_nimble(txt)$bars$marks == 15)

## our own [observer] lines in the middle of a bar are removed
txt <- paste0(ruler, "\n|", strrep("-", 10),
              "\n[observer] 2026-12-07 10:00:00 WARNING: something\n", strrep("-", 7))
stopifnot(read_nimble(strip_observer_lines(txt))$bars$marks == 17)

## second chunk started, first done
txt <- paste0(ruler, "\n|", strrep("-", 55), "|\n", ruler, "\n|", strrep("-", 3))
r <- read_nimble(txt)
stopifnot(nrow(r$bars) == 2, r$bars$done[1], !r$bars$done[2], r$bars$marks[2] == 3,
          r$phase == "sampling")

## Windows line endings
txt <- paste0("running chain 2...\r\n", ruler, "\r\n|", strrep("-", 55), "|\r\n")
r <- read_nimble(txt)
stopifnot(r$bars$done, r$bars$label == "chain 2")

## a different ruler width gives a different total
r <- read_nimble(paste0("|---|---|---|---|\n|", strrep("-", 4)))
stopifnot(r$bars$total == 15, r$bars$marks == 4)

## observer events
ev <- observer_events(paste(
  "[observer] 2026-12-07 10:48:28 WARNING: a warning",
  "chain output",
  "[observer] 2026-12-07 10:48:29 ERROR: boom (in FUN(X[[i]], ...))", sep = "\n"))
stopifnot(nrow(ev) == 2, ev$type == c("WARNING", "ERROR"),
          ev$message[2] == "boom (in FUN(X[[i]], ...))")

## registry
stopifnot(identical(get_reader("nimble"), read_nimble))
register_reader("dummy", function(text) list(phase = "starting", bars = empty_bars()))
stopifnot(get_reader("dummy")("")$phase == "starting")
stopifnot(inherits(try(get_reader("nope"), silent = TRUE), "try-error"))

cat("test_readers.R: all passed\n")
