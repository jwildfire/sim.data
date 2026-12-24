# ECGs (Raw_EG): at the visits asked for, and none unless asked.

at_visits <- c("Screening", "VISIT 1", "VISIT 3", "End of Treatment")
params <- list(n_participants = 150, n_sites = 6)
r <- ds_run(params, seed = 1, reference = list(visit_ecgs = data.frame(ecg_visit = at_visits)))
plain <- ds_run(params, seed = 1)
eg <- ds_table(r, "raw_eg")

test_that("a study with no ECG has no Raw_EG, and one with ECGs keeps every other row", {
  expect_equal(nrow(ds_table(plain, "raw_eg")), 0)
  expect_false("Raw_EG" %in% names(ds_snapshot(plain, "2024-12-31")))
  # In a study that has ECGs the table is there from the start, empty.
  early <- ds_snapshot(r, "2023-12-31")
  expect_identical(nrow(early$Raw_EG), 0L)
  expect_identical(setdiff(names(early), names(ds_snapshot(plain, "2023-12-31"))), "Raw_EG")
  for (t in setdiff(names(r$workflows$tables), "raw_eg")) expect_identical(ds_table(r, t), ds_table(plain, t), info = t)
})

test_that("each visit asked for has the three measures, on its day", {
  v <- ds_table(r, "raw_visit")
  v <- v[v$foldername %in% at_visits, ]
  expect_equal(nrow(eg), 3 * nrow(v))
  expect_setequal(paste(eg$subjid, eg$visnam), paste(v$subjid, v$foldername))
  expect_identical(eg$eg_dt, as.Date(v$visit_dt)[match(paste(eg$subjid, eg$visnam), paste(v$subjid, v$foldername))])
  expect_true(all(eg$entered_dt >= eg$eg_dt))
  expect_setequal(paste(eg$egtstnam, eg$egresu), c(
    "QTcF Interval, Aggregate msec", "QTcB Interval, Aggregate msec", "ECG Mean Heart Rate beats/min"
  ))
  # An ECG comes from its reader: no form, so no data entry.
  expect_false("EG" %in% ds_table(r, "raw_dataent")$form_domain)
  s <- ds_snapshot(r, "2024-06-30", engine_columns = FALSE)$Raw_EG
  expect_identical(names(s), c("studyid", "subjid", "visnam", "eg_dt", "egtstnam", "egresn", "egresu"))
  expect_true(nrow(s) > 0 && nrow(s) < nrow(eg))
})

test_that("the measures agree with each other and with the person", {
  wide <- function(m) eg[eg$egtstnam == m, ][order(eg$event_id[eg$egtstnam == m]), ]
  f <- wide("QTcF Interval, Aggregate")
  b <- wide("QTcB Interval, Aggregate")
  hr <- wide("ECG Mean Heart Rate")
  expect_identical(paste(f$subjid, f$visnam), paste(b$subjid, b$visnam))
  expect_true(all(abs(b$egresn - f$egresn * (hr$egresn / 60)^(1 / 6)) <= 0.5 + 1e-6))
  expect_true(all(eg$egresn == round(eg$egresn)))
  expect_equal(mean(f$egresn), 410, tolerance = 0.01)
  expect_equal(mean(hr$egresn), 70, tolerance = 0.04)
  # Most of the spread is between people: 15 against 8.
  within <- stats::ave(f$egresn, f$subjid)
  expect_gt(stats::sd(within), 11)
  expect_lt(stats::sd(f$egresn - within), 9)
})

test_that("a protocol's ECGs are taken where it has them", {
  p <- ds_protocol(test_path("fixtures", "protocol_small.json"))
  expect_identical(p$reference$visit_ecgs$ecg_visit, c("Screening", "Week 6"))
  expect_false(any(grepl("ECG", p$notes)))
  x <- ds_run(list(n_participants = 20, n_sites = 2), protocol = p)
  on.exit(ds_close(x))
  expect_setequal(ds_table(x, "raw_eg")$visnam, c("Screening", "Week 6"))
  none <- ds_run(list(n_participants = 20, n_sites = 2), protocol = p, reference = list(visit_ecgs = p$reference$visit_ecgs[0, , drop = FALSE]))
  on.exit(ds_close(none), add = TRUE)
  expect_false("Raw_EG" %in% names(ds_snapshot(none, "2099-12-31")))
})

test_that("the kept protocol study without its ECGs is what it was before there were any", {
  case <- frozen_cases$protocol
  run <- function(...) ds_run(case$params, seed = case$seed, protocol = test_path("fixtures", case$protocol), ...)
  without <- run(reference = list(visit_ecgs = ds_reference("visit_ecgs")))
  with <- run()
  on.exit({
    ds_close(without)
    ds_close(with)
  })
  # The digest of its event log as kept in 0.5.0.
  expect_identical(as.list(frozen_digest(without$con, "event_log")), list(rows = 9638L, digest = "79d94f00208efbc0c509bc99c4edbc2f"))
  # With them every row is there in the same order. seq, which counts the rows, moves on.
  log <- function(r, where = "") DBI::dbGetQuery(r$con, paste("SELECT * EXCLUDE (seq) FROM event_log", where, "ORDER BY seq"))
  expect_identical(log(with, "WHERE workflow <> 'raw_eg'"), log(without))
  expect_equal(nrow(log(with, "WHERE workflow = 'raw_eg'")), nrow(ds_table(with, "raw_eg")))
  for (t in setdiff(names(with$workflows$tables), "raw_eg")) expect_identical(ds_table(with, t), ds_table(without, t), info = t)
})

test_that("an ECG is known by the name of its activity", {
  kind <- function(name, domain = "") activity_kind(name, domain)
  yes <- c("ECG", "12-lead ECG (triplicate)", "Electrocardiogram", "Local EKG", "12-lead ECGs", "Triplicate ECGs",
           "Electrocardiograms", "EKGs", "ECGs review", "ECG 24 hours after dose", "ECG recording")
  expect_identical(kind(yes), rep("EG", length(yes)))
  # Worn, going on, or only the electrodes.
  no <- c("Ambulatory ECG placed", "Holter ECG", "24-hour ECG recorder worn at home", "24-h continuous ECG monitoring",
          "Telemetry ECG", "ECG electrodes removed", "48h ECG", "ECG patch", "ECG monitor", "Echocardiogram", "ECGi", "")
  expect_identical(kind(no), rep("", length(no)))
  expect_identical(kind(c("ECG", "Tracing"), c("LB", "EG")), c("LB", "EG"))
})

test_that("ECG visits that cannot be used stop the run with one sentence", {
  no <- function(visit, msg) {
    expect_error(ds_run(list(n_participants = 2, n_sites = 1), reference = list(visit_ecgs = data.frame(ecg_visit = visit))), msg)
  }
  no("Week 1", "^visit_ecgs names the visit Week 1, which visit_plan does not have\\.$")
  no(NA_character_, "^visit_ecgs names the visit \\(none\\), which visit_plan does not have\\.$")
  no(c("VISIT 1", "VISIT 1"), "^visit_ecgs lists the visit VISIT 1 more than once\\.$")
  no(1, "^Reference table visit_ecgs, row 1: ecg_visit must be text\\.$")
})

test_that("an optional table is one that snapshots have", {
  wf <- function(more) {
    leaf <- sub("  gsm: Raw_REC", paste0("  gsm: Raw_REC\n", more), rec_leaf, fixed = TRUE)
    if (identical(leaf, rec_leaf)) leaf <- sub("  name: rec\n", paste0("  name: rec\n", more, "\n"), rec_leaf, fixed = TRUE)
    ds_workflows(write_workflows(list("study/study.yaml" = study_yaml(
      "  - name: sim.data::Call\n    output: one\n    params:\n      workflow: rec\n", calls = "[rec]"
    ), "leaf/rec.yaml" = leaf)))
  }
  expect_true(wf("  optional: true")$tables$rec$optional)
  expect_error(wf("  optional: 'yes'"), "optional can only be true")
})

ds_close(r)
ds_close(plain)
