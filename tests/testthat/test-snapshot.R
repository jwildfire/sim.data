run <- ds_run()

test_that("a snapshot returns every declared table under its gsm name, but for optional ones with no row", {
  s <- ds_snapshot(run, "2024-12-31")
  tables <- Filter(function(t) !isTRUE(t$optional), run$workflows$tables)
  gsm <- vapply(tables, function(t) t$gsm, character(1))
  expect_setequal(names(s), unname(gsm))
  expect_true(all(c("Raw_STUDY", "Raw_SITE", "Raw_SUBJ", "Raw_ENROLL", "Raw_AE", "Raw_DATAENT") %in% names(s)))
  expect_false("end_dt" %in% names(s$Raw_SUBJ))
  expect_equal(tail(names(s$Raw_AE), 2), c("event_id", "entered_dt"))
  for (nm in names(s)) expect_true(all(s[[nm]]$entered_dt <= as.Date("2024-12-31")), info = nm)
  s2 <- ds_snapshot(run, "2024-12-31", engine_columns = FALSE)
  expect_false("event_id" %in% names(s2$Raw_AE))
})

test_that("an earlier snapshot is a subset of a later one", {
  ss <- ds_snapshots(run, c("2024-09-30", "2024-03-31", "2024-06-30"))
  expect_equal(names(ss), c("2024-03-31", "2024-06-30", "2024-09-30"))
  for (nm in names(ss[[1]])) {
    for (k in 1:2) {
      early <- ss[[k]][[nm]]
      late <- ss[[k + 1]][[nm]]
      expect_true(nrow(early) <= nrow(late), info = nm)
      expect_true(all(early$event_id %in% late$event_id), info = nm)
    }
  }
  # Rows without date-dependent columns are identical between snapshots.
  e <- ss[[1]]$Raw_ENROLL
  l <- ss[[3]]$Raw_ENROLL
  expect_equal(e, l[l$event_id %in% e$event_id, ], ignore_attr = TRUE)
  expect_lt(nrow(ss[[1]]$Raw_SUBJ), nrow(ss[[3]]$Raw_SUBJ))
})

test_that("a snapshot before the start is empty but has every table", {
  s <- ds_snapshot(run, "2023-12-31")
  expect_true(length(s) >= 7)
  for (nm in names(s)) {
    expect_equal(nrow(s[[nm]]), 0, info = nm)
    expect_true(ncol(s[[nm]]) > 2, info = nm)
  }
})

test_that("date-dependent columns are worked out for the snapshot date", {
  d <- as.Date("2024-05-31")
  s <- ds_snapshot(run, d)
  subj <- s$Raw_SUBJ
  y <- subj[subj$enrollyn == "Y", ]
  expect_true(all(y$timeonstudy <= as.integer(d - y$enrolldt)))
  expect_true(all(is.na(y$firstdosedate) | y$firstdosedate <= d))
  expect_true(all(is.na(subj$timeonstudy[subj$enrollyn == "N"])))
  ae <- s$Raw_AE
  expect_false(anyNA(ae$aeen_dt))
  expect_true(all(ae$aeen_dt <= d))
  expect_true(all(ae$aeongo %in% c("Y", "N")))
  expect_true(all(ae$aeout[ae$aeongo == "Y"] %in% c("Recovering/Resolving", "Not Recovered/Not Resolved")))
  expect_equal(s$Raw_STUDY$act_fpfv, min(subj$firstparticipantdate, na.rm = TRUE))
  expect_s3_class(subj$mincreated_dts, "POSIXct")
  expect_type(subj$timeonstudy, "integer")
})

ds_close(run)

test_that("snapshot row order does not depend on the thread count", {
  p <- list(n_participants = 1500, n_sites = 30, ae_rate = 2)
  snap <- function(threads) {
    r <- ds_run(p, seed = 7, con = test_con(threads = threads))
    on.exit(ds_close(r))
    ds_snapshot(r, "2024-06-15")
  }
  a <- snap(1)
  b <- snap(8)
  expect_identical(a, b)
})

test_that("rows that differ only in entered_dt come back in entered_dt order", {
  tie_leaf <- paste0(
    "meta:\n  Type: leaf\n  ID: tie\n  Description: Rows that tie on every visible column.\n",
    "  Reads: [ev]\n  Appends: [tie]\n  Calls: []\n",
    "table:\n  name: tie\n  columns:\n    - {name: note, type: VARCHAR}\n",
    "steps:\n  - name: sim.data::Sql\n    output: rows\n    params:\n      sql: |\n",
    "        INSERT INTO tie BY NAME\n",
    "        SELECT 'x' AS note, ev.event_id, ev.event_dt + (41 - ev.rep) AS entered_dt FROM ev\n"
  )
  study <- study_yaml(
    "  - name: sim.data::Call\n    output: go\n    params:\n      workflow: tie\n      repeat: 40\n",
    calls = "[tie]"
  )
  wf <- ds_workflows(write_workflows(list("study/study.yaml" = study, "leaf/tie.yaml" = tie_leaf)))
  r <- ds_run(workflows = wf, con = test_con(threads = 1))
  on.exit(ds_close(r))
  s <- ds_snapshot(r, "2024-12-31")$tie
  expect_equal(nrow(s), 40)
  expect_equal(s$entered_dt, sort(s$entered_dt))
})
