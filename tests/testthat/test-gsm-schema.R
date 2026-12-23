# The raw tables against the schema of the raw tables gsm.datasim writes.
#
# fixtures/gsm_datasim_schema.json holds schema facts (tables, column names,
# order and types, missing values, coded value sets, date formats, keys)
# derived from gsm.datasim's dev branch by tools/gsm-schema-build.R; see its
# note and NOTICE. This test needs no gsm package: it runs sim.data's default
# study over the same seeds as the reference (1 to 20, each with a mid-study
# and a final snapshot) and compares it with that file, as
# tools/gsm-schema-check.R does. Coded value sets are compared as the union
# over all of them, so a rare value does not hang on one seed.
#
# Differences that remain are listed, one per line, in
# fixtures/gsm_schema_known_differences.txt. The test fails when a
# difference appears that is not listed, and when a listed difference is
# gone (remove its line). The list only shrinks; when it is empty this is a
# strict zero-difference test. The tables and columns sim.data adds on purpose
# (Raw_ConMeds, and gsm_schema_own_columns in helper-gsm-schema.R) are extras,
# not differences; any other added table or column fails.

test_that("the raw tables match the gsm.datasim schema, apart from the known differences", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  known <- readLines(test_path("fixtures", "gsm_schema_known_differences.txt"), warn = FALSE)
  known <- known[nzchar(known)]
  res <- gsm_schema_compare(schema, gsm_schema_snapshots(gsm_schema_seeds(schema)))

  new <- setdiff(res$differences, known)
  gone <- setdiff(known, res$differences)
  expect(length(new) == 0, paste0(
    "New differences from the gsm.datasim schema:\n", paste(new, collapse = "\n")
  ))
  expect(length(gone) == 0, paste0(
    "Differences now closed; remove them from fixtures/gsm_schema_known_differences.txt:\n",
    paste(gone, collapse = "\n")
  ))
  # Raw_ConMeds is a sim.data table the reference does not make.
  expect_identical(res$extras, "Raw_ConMeds")
  # The treatment arm is a sim.data column the reference does not have.
  expect_identical(res$extra_columns, "Raw_Randomization.arm")
})

test_that("only a declared extra column, after the reference's own, is accepted", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  schema$tables <- schema$tables["Raw_Randomization"]
  run <- ds_run(list(n_participants = 20, n_sites = 2), seed = 1)
  on.exit(ds_close(run))
  rand <- ds_snapshot(run, "2024-12-31", engine_columns = FALSE)$Raw_Randomization
  # A study this small need not draw every coded value (such as each country),
  # so the value-set lines are left out: this test is about columns.
  compare <- function(df, ...) {
    res <- gsm_schema_compare(schema, list(list(Raw_Randomization = df)), ...)
    res$differences <- grep("values differ", res$differences, invert = TRUE, value = TRUE)
    res
  }
  expect_identical(compare(rand)$differences, character())
  expect_identical(compare(rand)$extra_columns, "Raw_Randomization.arm")
  # Not declared: a difference.
  expect_identical(compare(rand, own_columns = character())$differences,
                   "Raw_Randomization: column arm not in the reference")
  expect_identical(compare(cbind(rand, other = 1L))$differences,
                   "Raw_Randomization: column other not in the reference")
  # Declared, but not last: a difference.
  expect_identical(compare(rand[c("arm", setdiff(names(rand), "arm"))])$differences,
                   "Raw_Randomization: own column arm comes before a column of the reference")
})

test_that("the schema fixture records its reference", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  expect_identical(schema$reference$package, "gsm.datasim")
  expect_true(nzchar(schema$reference$commit))
  expect_true(length(schema$tables) > 0)
})
