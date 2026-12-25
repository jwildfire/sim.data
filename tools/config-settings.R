# Writes what ds_config() reads from study files, and what ds_settings() lists
# of them, as JSON, in the form the JavaScript reader gives it, for
# tools/check-config.mjs.
#
#   Rscript tools/config-settings.R FILE...   prints a list, one per file
#   Rscript tools/config-settings.R --keep    writes what the study files of
#       the tests are read into: tests/testthat/fixtures/study_files.json
#
# Each is {file, document, settings, list} or {file, document, error}. `document` is
# the file as it was read, before any check: JavaScript has no YAML reader of
# its own here, so it is given that. Run from the repository root. Needs pkgload.

pkgload::load_all(".", quiet = TRUE, export_all = FALSE, helpers = FALSE)
source(file.path("tests", "testthat", "helper-config.R"))
files <- commandArgs(trailingOnly = TRUE)
if (identical(files, "--keep")) {
  dir <- file.path("tests", "testthat", "fixtures")
  writeLines(study_files_json(study_fixtures(dir), pretty = TRUE), file.path(dir, "study_files.json"), useBytes = TRUE)
} else {
  writeLines(study_files_json(files), stdout(), useBytes = TRUE)
}
