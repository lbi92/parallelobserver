# =============================================================================
# run_unit_tests.R - run all unit tests
# =============================================================================
# Created: 2026-12-07
# Author:  Lukas Bierhoff
#
# Run the unit tests from the source folder (no installation needed):
#   Rscript dev/run_unit_tests.R        (from the package folder)
#
# What is inside: loads the package from the source (pkgload, with the
# internal functions too) and runs every tests/test_*.R, each in its own
# environment. Each test file prints "...: all passed"; the first failing
# check stops with an error. Needs the package pkgload. Starts no worker
# processes and opens no windows.
# =============================================================================
# f: one test file
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)
for (f in sort(list.files("tests", pattern = "^test_.*\\.R$", full.names = TRUE))) {
  source(f, local = new.env())
}
