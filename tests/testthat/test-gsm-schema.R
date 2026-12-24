# The raw tables against the schema of the raw tables gsm.datasim writes.
#
# fixtures/gsm_datasim_schema.json holds schema facts (tables, column names,
# order and types, missing values, coded value sets, date formats, keys)
# derived from gsm.datasim's dev branch by tools/gsm-schema-build.R; see its
# note and NOTICE. This test needs no gsm package: it runs sim.data's default
# study over the same seeds as the reference (1 to 20, each with a snapshot
# during enrollment, one mid-study and a final one) and compares it with that
# file, as tools/gsm-schema-check.R does. Coded value sets are compared as the
# union over all of them, so a rare value does not hang on one seed. The
# columns whose values are not compared carry the reason in the fixture.
#
# Differences that remain are listed, one per line, in
# fixtures/gsm_schema_known_differences.txt. The test fails when a
# difference appears that is not listed, and when a listed difference is
# gone (remove its line). The list only shrinks; when it is empty this is a
# strict zero-difference test. The tables and columns sim.data adds on purpose
# (Raw_ConMeds, and gsm_schema_own_columns in helper-gsm-schema.R) are extras,
# not differences; any other added table or column fails.

# The studies of the reference's seeds, each with its three snapshots.
schema_snaps <- gsm_schema_snapshots(gsm_schema_seeds(gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))))

test_that("the raw tables match the gsm.datasim schema, apart from the known differences", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  known <- readLines(test_path("fixtures", "gsm_schema_known_differences.txt"), warn = FALSE)
  known <- known[nzchar(known)]
  # Value lists are written out in full, so a change in any value shows.
  expect_false(any(grepl(" more$", known)))
  res <- gsm_schema_compare(schema, schema_snaps)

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
  # The columns sim.data adds to tables the reference makes: the event as the
  # site reported it, the treatment arm and the two end dates.
  expect_identical(res$extra_columns, c(
    "Raw_AE.aeterm", "Raw_Randomization.arm", "Raw_SDRGCOMP.treatment_end_dt", "Raw_STUDCOMP.study_end_dt"
  ))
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

test_that("every column is compared by value or says why it is not", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  skipped <- gsm_schema_not_compared(schema)
  expect_false(anyNA(skipped$reason))
  text <- skipped$column[grepl("text", skipped$reason)]
  expect_setequal(text, c(
    "Raw_AE.mdrpt_nsv", "Raw_AE.mdrsoc_nsv", "Raw_DATACHG.field", "Raw_ENROLL.subjectid", "Raw_IE.ietest",
    "Raw_LB.lbtstnam", "Raw_SITE.pi_first_name", "Raw_SITE.pi_last_name", "Raw_SITE.city", "Raw_SITE.state",
    "Raw_STUDY.nickname", "Raw_STUDY.protocol_title", "Raw_STUDY.status", "Raw_STUDY.therapeutic_area",
    "Raw_STUDY.protocol_indication", "Raw_STUDY.phase", "Raw_STUDY.product", "Raw_SUBJ.rbqm_flags"
  ))
})

test_that("the comparison sees each kind of change", {
  schema <- gsm_schema_read(test_path("fixtures", "gsm_datasim_schema.json"))
  snaps <- schema_snaps[grepl("^seed [12] ", names(schema_snaps))]
  base <- gsm_schema_compare(schema, snaps)$differences
  # The lines a change adds. `last` changes the last snapshot only.
  new_lines <- function(change, last = FALSE) {
    i <- if (last) length(snaps) else seq_along(snaps)
    snaps[i] <- lapply(snaps[i], change)
    setdiff(gsm_schema_compare(schema, snaps)$differences, base)
  }
  expect_line <- function(lines, text) expect_true(any(grepl(text, lines, fixed = TRUE)), info = text)

  # A value anywhere in a long list, not only among the first eight.
  lines <- new_lines(function(s) {
    v <- s$Raw_SUBJ$drv_premature_discontinuation_reason
    s$Raw_SUBJ$drv_premature_discontinuation_reason[v %in% "Withdrawal by Subject"] <- "Protocol Deviation"
    s
  })
  expect_line(lines, "'Withdrawal by Subject'")
  # Never missing here, sometimes missing in the reference.
  expect_line(base, "Raw_STUDCOMP: column compyn is never missing; the reference sometimes is")
  expect_line(new_lines(function(s) { s$Raw_ENROLL$sfreas[is.na(s$Raw_ENROLL$sfreas)] <- "Other"; s }),
              "column sfreas is never missing; the reference sometimes is")
  # In the last snapshot only: columns, their order, and a whole table.
  where <- paste0("(in 1 of ", length(snaps), " snapshots)")
  expect_line(new_lines(function(s) { s$Raw_AE$other <- 1; s }, last = TRUE),
              paste("column other not in the reference", where))
  expect_line(new_lines(function(s) { s$Raw_AE$aeser <- NULL; s }, last = TRUE), "column aeser missing (position 3")
  expect_line(new_lines(function(s) { s$Raw_AE <- s$Raw_AE[rev(names(s$Raw_AE))]; s }, last = TRUE),
              "column order differs")
  expect_line(new_lines(function(s) { s$Raw_BURDEN <- NULL; s }, last = TRUE),
              paste("table missing from 1 of", length(snaps), "snapshots"))
  # Keys, references and dates.
  expect_line(new_lines(function(s) { s$Raw_SITE <- rbind(s$Raw_SITE, s$Raw_SITE); s }),
              "key column pi_number has duplicate or missing values")
  expect_line(new_lines(function(s) { s$Raw_LB$subjid[1] <- ""; s }), "column subjid has blank strings")
  expect_line(new_lines(function(s) { s$Raw_LB$subjid[1] <- "S9999"; s }),
              "column subjid values are not all in Raw_SUBJ.subjid")
  expect_line(new_lines(function(s) { s$Raw_VISIT$visit_dt[1] <- ""; s }), "column visit_dt has blank strings")
  expect_line(new_lines(function(s) { s$Raw_PK$pkdat[1] <- "2024-02-30"; s }),
              "column pkdat values are not dates in the format %Y-%m-%d, such as '2024-02-30'")
})
