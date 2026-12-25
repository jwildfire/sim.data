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

test_that("with gsm's names a snapshot has the same rows, order and types, and the columns gsm reads", {
  d <- "2024-06-30"
  s <- ds_snapshot(run, d)
  g <- ds_snapshot(run, d, names = "gsm")
  expect_identical(ds_snapshot(run, d, names = "sim.data"), s)
  expect_identical(ds_snapshots(run, d, names = "gsm")[[1]], g)
  expect_identical(names(g), names(s))
  renamed <- list(
    Raw_BURDEN = c(edc_site_id = "invid"), Raw_DATACHG = c(subjectname = "subject_nsv"),
    Raw_DATAENT = c(subjectname = "subject_nsv"), Raw_ENROLL = c(sfreas = "sf_reason"),
    Raw_OverallResponse = c(foldername = "response_folder"),
    Raw_PD = c(subjectenrollmentnumber = "subjid", crocategory = "dvdecod", description = "dvterm", deviationdate = "dvdtm"),
    Raw_PK = c(foldername = "visit"), Raw_QUERY = c(subjectname = "subject_nsv"),
    Raw_SDRWORKLOAD = c(study_id = "studyid", site_id = "invid"),
    Raw_SITE = c(protocol = "studyid", pi_number = "invid", pi_first_name = "InvestigatorFirstName",
                 pi_last_name = "InvestigatorLastName", city = "City", state = "State", country = "Country"),
    Raw_STUDY = c(protocol_number = "studyid"), Raw_VISIT = c(foldername = "visit"),
    Raw_VS = c(project = "studyid", bsaentry = "bsa", foldername = "visit")
  )
  added <- list(Raw_SUBJ = "arm", Raw_LB = c("lbresn", "lbresu", "lbnrlo", "lbnrhi"))
  engine <- c("event_id", "entered_dt")
  for (nm in names(s)) {
    was <- s[[nm]]
    new <- renamed[[nm]]
    names(was)[match(names(new), names(was))] <- new
    if ("invid" %in% names(was)) {
      expect_true(all(grepl("^0X[0-9]{3}$", was$invid)), info = nm)
      was$invid <- sub("^0X", "SITE", was$invid)
    }
    expect_identical(names(g[[nm]]), c(setdiff(names(was), engine), added[[nm]], engine), info = nm)
    expect_identical(g[[nm]][names(was)], was, info = nm)
    # Every site id is one of Raw_SITE, as with the default names.
    if ("invid" %in% names(was)) expect_true(all(g[[nm]]$invid %in% g$Raw_SITE$invid), info = nm)
  }
  plain <- ds_snapshot(run, d, engine_columns = FALSE, names = "gsm")
  expect_identical(plain$Raw_LB, g$Raw_LB[setdiff(names(g$Raw_LB), engine)])
  for (bad in list("GSM", NA, NULL, c("sim.data", "gsm"))) {
    expect_error(ds_snapshot(run, d, names = bad), '`names` must be "sim.data" or "gsm".', fixed = TRUE)
  }
})

test_that("with gsm's names labs have their unit and range, and enrolled participants their arm", {
  lb <- ds_table(run, "raw_lb")
  arm <- ds_table(run, "raw_randomization")
  waiting <- 0
  for (d in c("2024-03-31", "2024-12-31")) {
    g <- ds_snapshot(run, d, names = "gsm")
    of <- lb[match(g$Raw_LB$event_id, lb$event_id), ]
    expect_identical(g$Raw_LB$lbresn, g$Raw_LB$rptresn)
    for (col in c("lbresu", "lbnrlo", "lbnrhi")) expect_identical(g$Raw_LB[[col]], of[[col]], info = col)
    expect_false(anyNA(g$Raw_LB$lbnrhi))
    subj <- g$Raw_SUBJ
    y <- subj$enrollyn == "Y"
    expect_true(all(is.na(subj$arm[!y])))
    expect_identical(subj$arm[y], arm$arm[match(subj$subjid[y], arm$subjid)])
    expect_false(anyNA(subj$arm[y]))
    # The arm shows before the randomization record is entered.
    waiting <- waiting + length(setdiff(subj$subjid[y], g$Raw_Randomization$subjid))
  }
  expect_gt(waiting, 0)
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

test_that("with gsm's names DuckDB gives each value the type its column says", {
  typed <- function(type, sql) {
    leaf <- sub("steps:\n", paste0("  only_gsm:\n    - {name: more, type: ", type, ", sql_gsm: \"", sql, "\"}\nsteps:\n"), rec_leaf, fixed = TRUE)
    study <- study_yaml("  - name: sim.data::Call\n    output: go\n    params:\n      workflow: rec\n      repeat: 3\n      with: {note: \"'x'\"}\n",
      calls = "[rec]")
    r <- ds_run(workflows = ds_workflows(write_workflows(list("study/study.yaml" = study, "leaf/rec.yaml" = leaf))))
    on.exit(ds_close(r))
    list(got = ds_snapshot(r, "2030-01-01", names = "gsm")$rec$more,
         cast = DBI::dbGetQuery(r$con, paste0("SELECT CAST(", sql, " AS ", type, ") AS x FROM rec ORDER BY event_id"))$x)
  }
  # DuckDB rounds where R would cut.
  whole <- typed("INTEGER", "rep * 0.9")
  expect_identical(whole$got, c(1L, 2L, 3L))
  expect_identical(whole$got, whole$cast)
  expect_identical(typed("VARCHAR", "rep")$got, c("1", "2", "3"))
  expect_error(typed("DATE", "'2024-01-05 x'"), "Conversion Error")
})

test_that("rows that only gsm's names tell apart come back in one order at any thread count", {
  leaf <- paste0(
    "meta:\n  Type: leaf\n  ID: tie\n  Description: Rows told apart only by a column with gsm's names.\n",
    "  Reads: [ev]\n  Appends: [tie]\n  Calls: []\n",
    "table:\n  name: tie\n  columns:\n    - {name: note, type: VARCHAR}\n",
    "    - {name: unit, type: INTEGER, internal: true}\n  only_gsm:\n    - {name: unit, type: INTEGER}\n",
    "steps:\n  - name: sim.data::Sql\n    output: rows\n    params:\n      sql: |\n",
    "        INSERT INTO tie BY NAME\n",
    "        SELECT 'x' AS note, CAST(200000 - k.i AS INTEGER) AS unit, ev.event_id, ev.event_dt AS entered_dt\n",
    "        FROM ev, range(200000) k(i)\n"
  )
  study <- study_yaml("  - name: sim.data::Call\n    output: go\n    params:\n      workflow: tie\n", calls = "[tie]")
  r <- ds_run(workflows = ds_workflows(write_workflows(list("study/study.yaml" = study, "leaf/tie.yaml" = leaf))))
  on.exit(ds_close(r))
  for (threads in c(1, 8)) {
    DBI::dbExecute(r$con, paste("SET threads =", threads))
    expect_identical(ds_snapshot(r, "2024-12-31", names = "gsm")$tie$unit, seq_len(200000L), info = paste(threads, "threads"))
  }
})
