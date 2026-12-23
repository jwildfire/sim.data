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
# strict zero-difference test.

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
})

test_that("the schema fixture records its reference", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  expect_identical(schema$reference$package, "gsm.datasim")
  expect_true(nzchar(schema$reference$commit))
  expect_true(length(schema$tables) > 0)
})
