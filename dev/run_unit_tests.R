# Run the unit tests from the source folder (no installation needed):
#   Rscript dev/run_unit_tests.R        (from the package folder)
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)
for (f in sort(list.files("tests", pattern = "^test_.*\\.R$", full.names = TRUE))) {
  source(f, local = new.env())
}
