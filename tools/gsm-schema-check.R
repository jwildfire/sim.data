# Local check: sim.data's raw tables against the schema of the raw tables
# gsm.datasim writes.
#
# The schema is tests/testthat/fixtures/gsm_datasim_schema.json (made by
# tools/gsm-schema-build.R from gsm.datasim; its note says how). This check
# runs sim.data's default study with the seeds the reference was built from
# (1 to 20), takes a snapshot during enrollment (2024-03-31), one mid-study
# (2024-06-30) and a final one (the last entry date, which holds every row) of
# each, and compares them with the schema: tables, column names, order and R
# types in every snapshot, missing values (never here and sometimes there, or
# the other way round), coded value sets (equal sets, the union over every
# seed and snapshot), dates, key columns and references to them.
#
# It prints one line per difference, grouped by table, then the tables
# sim.data makes that the reference does not and the columns it declares as
# its own (Raw_AE aeterm, Raw_Randomization arm, Raw_SDRGCOMP
# treatment_end_dt and Raw_STUDCOMP study_end_dt), then the columns whose
# values are not compared and why, then "N differences". It exits with status
# 1 when N > 0. It needs only sim.data and its dependencies; the test
# tests/testthat/test-gsm-schema.R runs the same comparison.
#
# Run from the repository root:
#
#   Rscript tools/gsm-schema-check.R

Sys.setenv(TZ = "UTC")
invisible(Sys.setlocale("LC_COLLATE", "C"))
suppressMessages({
  if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  } else {
    library(sim.data)
  }
})
source(file.path("tests", "testthat", "helper-gsm-schema.R"))

schema <- gsm_schema_read(file.path("tests", "testthat", "fixtures", "gsm_datasim_schema.json"))
cat("Reference:", schema$reference$package, schema$reference$version,
    "at", schema$reference$commit, "\n")
snaps <- gsm_schema_snapshots(gsm_schema_seeds(schema))
cat("sim.data snapshots:", paste(names(snaps), collapse = "; "), "\n\n")
res <- gsm_schema_compare(schema, snaps)

tb_of <- sub(":.*$", "", res$differences)
for (tb in unique(tb_of)) {
  cat("== ", tb, " (", sum(tb_of == tb), ")\n", sep = "")
  # Long value lists are cut here only; the comparison uses every value.
  for (d in res$short[tb_of == tb]) cat("  ", sub("^[^:]*: ", "", d), "\n", sep = "")
}
if (length(res$extras)) {
  cat("\nTables not in the reference (extras, not differences):\n")
  for (x in res$extras) cat("  ", x, "\n", sep = "")
}
if (length(res$extra_columns)) {
  cat("\nsim.data's own columns, declared in helper-gsm-schema.R (extras, not differences):\n")
  for (x in res$extra_columns) cat("  ", x, "\n", sep = "")
}
skipped <- gsm_schema_not_compared(schema)
cat("\nColumns whose values are not compared, by reason (names, order, types and missing",
    "values are; keys, references and dates are checked as such):\n", sep = "\n")
for (why in unique(skipped$reason)) {
  cat("  ", why, ": ", paste(skipped$column[skipped$reason == why], collapse = ", "), "\n", sep = "")
}
n <- length(res$differences)
cat("\n", n, " differences\n", sep = "")
quit(status = if (n > 0) 1L else 0L)
