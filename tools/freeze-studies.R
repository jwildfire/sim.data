# Writes tests/testthat/fixtures/frozen_studies.csv: one digest per table of
# the studies in tests/testthat/helper-frozen.R. tests/testthat/
# test-frozen-studies.R fails when a study without a protocol gives other
# rows than these. Run it only after a change that is meant to move them, and
# say in NEWS.md what moved. Run from the repository root:
#
#   Rscript tools/freeze-studies.R

Sys.setenv(TZ = "UTC")
pkgload::load_all(".", quiet = TRUE, export_all = FALSE, helpers = FALSE)
source(file.path("tests", "testthat", "helper-frozen.R"))
out <- file.path("tests", "testthat", "fixtures", "frozen_studies.csv")
x <- frozen_digests()
utils::write.csv(x, out, row.names = FALSE)
message("wrote ", out, " (", nrow(x), " tables)")
