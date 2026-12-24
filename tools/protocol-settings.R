# Writes the settings ds_protocol() reads from protocol files as JSON, in the
# form the JavaScript reader gives them, for tools/check-protocol.mjs.
#
#   Rscript tools/protocol-settings.R FILE...   prints a list, one per file
#   Rscript tools/protocol-settings.R --keep    writes the kept settings of
#       the made-up protocols: tests/testthat/fixtures/protocol_*.settings.json
#
# Run from the repository root. Needs pkgload.

pkgload::load_all(".", quiet = TRUE, export_all = FALSE, helpers = FALSE)
source(file.path("tests", "testthat", "helper-protocol.R"))
files <- commandArgs(trailingOnly = TRUE)
workflows <- ds_workflows()
if (identical(files, "--keep")) {
  for (f in protocol_fixtures(file.path("tests", "testthat", "fixtures"))) {
    writeLines(protocol_json(ds_protocol(f, workflows), pretty = TRUE), protocol_settings_file(f), useBytes = TRUE)
  }
} else {
  one <- function(f) tryCatch(protocol_json(ds_protocol(f, workflows)), error = function(e) {
    jsonlite::toJSON(list(error = conditionMessage(e)), auto_unbox = TRUE)
  })
  out <- paste0("[", paste(vapply(files, function(f) as.character(one(f)), ""), collapse = ","), "]")
  writeLines(out, stdout(), useBytes = TRUE)
}
