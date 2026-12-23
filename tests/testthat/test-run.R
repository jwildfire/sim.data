# One default run shared by the tests in this file.
run <- ds_run()
tables <- names(run$workflows$tables)
all_rows <- lapply(setNames(tables, tables), function(t) ds_table(run, t))
log <- ds_event_log(run)

test_that("the default run makes sane row counts", {
  n <- vapply(all_rows, nrow, numeric(1))
  expect_equal(n[["raw_study"]], 1)
  expect_equal(n[["raw_site"]], 10)
  expect_equal(n[["raw_subj"]], 100)
  expect_equal(n[["raw_enroll"]], 100)
  enrolled <- sum(all_rows$raw_subj$enrollyn == "Y")
  expect_gt(enrolled, 55)
  expect_lt(enrolled, 95)
  # About ae_rate (0.5) per 30 days for about 6.5 months per enrolled participant.
  expect_gt(n[["raw_ae"]], enrolled * 1.5)
  expect_lt(n[["raw_ae"]], enrolled * 6)
  expect_equal(sum(all_rows$raw_dataent$form_domain == "AE"), n[["raw_ae"]])
  expect_gt(n[["raw_conmeds"]], 0)
  expect_output(print(run), "events")
})

test_that("keys are unique", {
  expect_equal(anyDuplicated(log$event_id), 0)
  expect_equal(anyDuplicated(log$seq), 0)
  expect_equal(anyDuplicated(all_rows$raw_subj$subjid), 0)
  expect_equal(anyDuplicated(all_rows$raw_site$pi_number), 0)
  # Every row of every table is its own event.
  for (t in tables) {
    expect_equal(anyDuplicated(all_rows[[t]]$event_id), 0, info = t)
  }
  # A conmed is a child of its adverse event.
  cm_parent <- sub("/conmed:[0-9]+$", "", all_rows$raw_conmeds$event_id)
  expect_true(all(cm_parent %in% all_rows$raw_ae$event_id))
})

test_that("every row has event_id and entered_dt, and its event is logged", {
  for (t in tables) {
    x <- all_rows[[t]]
    expect_false(anyNA(x$event_id), info = t)
    expect_false(anyNA(x$entered_dt), info = t)
    expect_true(all(x$event_id %in% log$event_id), info = t)
  }
})

test_that("rows are entered on or after their event's date", {
  for (t in tables) {
    x <- all_rows[[t]]
    dt <- log$event_dt[match(x$event_id, log$event_id)]
    expect_true(all(x$entered_dt >= dt), info = t)
  }
})

test_that("every event's parent exists and comes first", {
  kids <- log[!is.na(log$parent_id), ]
  expect_true(all(kids$parent_id %in% log$event_id))
  expect_true(all(log$seq[match(kids$parent_id, log$event_id)] < kids$seq))
  expect_equal(sum(is.na(log$parent_id)), 1)
  expect_true(all(startsWith(kids$event_id, paste0(kids$parent_id, "/"))))
})

test_that("rows across tables tie together", {
  subj <- all_rows$raw_subj
  expect_true(all(subj$invid %in% all_rows$raw_site$pi_number))
  expect_true(all(all_rows$raw_enroll$subjid %in% subj$subjid))
  expect_equal(sort(all_rows$raw_enroll$enrollyn), sort(subj$enrollyn))
  ae <- all_rows$raw_ae
  expect_true(all(ae$subjid %in% subj$subjid[subj$enrollyn == "Y"]))
  i <- match(ae$subjid, subj$subjid)
  start <- pmin(subj$firstdosedate[i], subj$enrolldt[i], na.rm = TRUE)
  expect_true(all(ae$aest_dt >= start))
  expect_true(all(ae$aest_dt <= subj$end_dt[i]))
  expect_true(all(all_rows$raw_conmeds$subjid %in% ae$subjid))
  # A conmed starts by the participant's last day and is entered no earlier
  # than the adverse event it treats.
  cm <- all_rows$raw_conmeds
  cm_ae <- ae[match(sub("/conmed:[0-9]+$", "", cm$event_id), ae$event_id), ]
  expect_true(all(cm$cmst_dt >= cm_ae$aest_dt))
  expect_true(all(cm$cmst_dt <= subj$end_dt[match(cm$subjid, subj$subjid)]))
  expect_true(all(cm$entered_dt >= cm_ae$entered_dt))
  expect_true(all(all_rows$raw_dataent$subjectname %in% subj$subject_nsv))
  expect_true(all(all_rows$raw_dataent$data_entry_lag >= 0))
  # A site's participants are screened after it opens.
  site <- all_rows$raw_site
  ev <- log[log$event_type == "participant", ]
  site_of <- sub("/participant:.*$", "", ev$event_id)
  act <- log$event_dt[match(site_of, log$event_id)]
  expect_true(all(ev$event_dt >= act))
})

test_that("values follow the declared lists", {
  expect_setequal(unique(all_rows$raw_subj$enrollyn), c("Y", "N"))
  # Grades 1 to 4, and 5 only for the fatal event of a death it caused;
  # grade 4 and 5 are always serious.
  expect_true(all(all_rows$raw_ae$aetoxgr %in% 1:5))
  expect_true(all(all_rows$raw_ae$aeser[all_rows$raw_ae$aetoxgr >= 4] == "Y"))
  expect_true(all(all_rows$raw_ae$aeser %in% c("Y", "N")))
  expect_true(all(all_rows$raw_subj$agerep >= 18 & all_rows$raw_subj$agerep <= 85))
  expect_true(all(all_rows$raw_site$country %in% c("US", "UK", "Japan")))
  expect_true(all(all_rows$raw_subj$enrolldt <= as.Date("2024-06-30"), na.rm = TRUE))
  expect_true(all(all_rows$raw_subj$end_dt <= as.Date("2024-12-31")))
})

test_that("the step trace records each step", {
  tr <- ds_trace(run)
  expect_true(all(c("seq", "workflow", "batch", "events", "step", "kind", "rows", "ms") %in% names(tr)))
  expect_setequal(unique(tr$kind), c("Sql", "Call"))
  leaf_rows <- tr$rows[tr$workflow == "raw_ae" & tr$kind == "Sql"]
  # One statement per batch: the adverse events, then any fatal ones.
  expect_equal(sum(leaf_rows), nrow(all_rows$raw_ae))
  expect_true(all(c("study", "site", "participant", "participant_record", "adverse_event") %in% tr$workflow))
})

test_that("the default run takes seconds", {
  expect_lt(run$elapsed, 30)
})

test_that("ds_run_workflow runs one leaf over a fixture", {
  ev <- data.frame(
    event_id = c("p1/ae:1", "p1/ae:2"), subjid = "S0001", study_id = "DS-X",
    event_dt = as.Date(c("2024-02-01", "2024-03-01")), entry_lag = c(2L, 5L), ae_term_n = c(1L, 2L),
    first_dose_dt = as.Date("2024-01-15"), end_dt = as.Date("2024-12-31"), end_reason = "completed"
  )
  r <- ds_run_workflow("raw_ae", ev, seed = 7)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_ae")
  expect_equal(nrow(x), 2)
  expect_equal(x$studyid, c("DS-X", "DS-X"))
  expect_equal(x$entered_dt, as.Date(c("2024-02-03", "2024-03-06")))
  expect_equal(x$mdrpt_nsv, c("Headache", "Nausea"))
  expect_equal(ds_event_log(r)$event_id, ev$event_id)
})

test_that("ds_run_workflow with no events runs nothing", {
  ev <- data.frame(event_id = character(0))
  r <- ds_run_workflow("raw_ae", ev)
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_ae")), 0)
  expect_equal(nrow(ds_event_log(r)), 0)
})

test_that("short studies never enroll or dose after the end", {
  for (m in list(c(1, 1), c(2, 2), c(2, 1))) {
    r <- ds_run(list(n_participants = 400, n_sites = 20, months = m[[1]], enroll_months = m[[2]]), seed = 3)
    s <- ds_table(r, "raw_subj")
    study_end <- seq(as.Date("2024-01-01"), by = paste(m[[1]], "months"), length.out = 2)[[2]] - 1
    enroll_end <- seq(as.Date("2024-01-01"), by = paste(m[[2]], "months"), length.out = 2)[[2]] - 1
    info <- paste(m, collapse = "/")
    expect_true(all(s$timeonstudy >= 0, na.rm = TRUE), info = info)
    expect_true(all(s$timeontreatment >= 0, na.rm = TRUE), info = info)
    expect_true(all(s$enrolldt <= enroll_end, na.rm = TRUE), info = info)
    expect_true(all(s$firstdosedate <= study_end, na.rm = TRUE), info = info)
    expect_true(all(s$end_dt <= study_end), info = info)
    e <- ds_table(r, "raw_enroll")
    expect_equal(sort(e$enroll_dt[e$enrollyn == "Y"]), sort(s$enrolldt[s$enrollyn == "Y"]), info = info)
    ds_close(r)
  }
})

ds_close(run)
