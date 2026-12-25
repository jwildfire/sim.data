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
  # A conmed, and its repeat course, is of an adverse event.
  cm_parent <- sub("/conmed:[0-9]+(/repeat:1)?$", "", all_rows$raw_conmeds$event_id)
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
  cm_ae <- ae[match(sub("/conmed:[0-9]+(/repeat:1)?$", "", cm$event_id), ae$event_id), ]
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

test_that("Raw_BURDEN has one active-protocol count per site on file", {
  b <- all_rows$raw_burden
  site <- all_rows$raw_site
  # At most one row per site, keyed by the site's pi_number, entered the day
  # the site is activated.
  expect_equal(anyDuplicated(b$edc_site_id), 0)
  expect_true(all(b$edc_site_id %in% site$pi_number))
  expect_equal(b$entered_dt, site$site_active_dt[match(b$edc_site_id, site$pi_number)])
  expect_true(is.integer(b$active_protocol_count))
  expect_true(all(b$active_protocol_count >= 1 & b$active_protocol_count <= 20))
  expect_equal(sub("/burden:1$", "", b$event_id), site$event_id[match(b$edc_site_id, site$pi_number)])
  # Over many sites about burden_missing_rate (0.08) have no row, and the
  # counts are right-skewed: about mean 3.5, most from 1 to 5.
  r <- ds_run(list(n_participants = 10, n_sites = 400), seed = 5)
  big <- ds_table(r, "raw_burden")
  ds_close(r)
  expect_gt(nrow(big), 400 * 0.86)
  expect_lt(nrow(big), 400 * 0.98)
  expect_gt(mean(big$active_protocol_count), 2.9)
  expect_lt(mean(big$active_protocol_count), 4.1)
  expect_gt(mean(big$active_protocol_count <= 5), 0.75)
  # The rate switches coverage fully on and off.
  r <- ds_run(list(n_participants = 10, n_sites = 6, burden_missing_rate = 0), seed = 5)
  expect_equal(nrow(ds_table(r, "raw_burden")), 6)
  ds_close(r)
  r <- ds_run(list(n_participants = 10, n_sites = 6, burden_missing_rate = 1), seed = 5)
  expect_equal(nrow(ds_table(r, "raw_burden")), 0)
  ds_close(r)
})

test_that("site_status_missing_rate leaves a share of site statuses blank", {
  # Over many sites about site_status_missing_rate (0.08) have a blank
  # status, drawn once: blank in the record and in every snapshot.
  r <- ds_run(list(n_participants = 10, n_sites = 400), seed = 5)
  site <- ds_table(r, "raw_site")
  expect_true(all(site$site_status %in% c("", "Closed")))
  expect_gt(mean(site$site_status == ""), 0.03)
  expect_lt(mean(site$site_status == ""), 0.14)
  blank <- site$pi_number[site$site_status == ""]
  for (d in c("2024-06-30", "2025-01-15")) {
    s <- ds_snapshot(r, d)$Raw_SITE
    expect_setequal(s$pi_number[s$site_status == ""], intersect(blank, s$pi_number))
  }
  ds_close(r)
  # The rate switches the blank status fully on and off.
  r <- ds_run(list(n_participants = 10, n_sites = 6, site_status_missing_rate = 0), seed = 5)
  expect_true(all(ds_snapshot(r, "2024-06-30")$Raw_SITE$site_status == "Active"))
  ds_close(r)
  r <- ds_run(list(n_participants = 10, n_sites = 6, site_status_missing_rate = 1), seed = 5)
  expect_true(all(ds_snapshot(r, "2024-06-30")$Raw_SITE$site_status == ""))
  ds_close(r)
})

test_that("Raw_SDRWORKLOAD follows each site's IMV plan and its visits", {
  w <- all_rows$raw_sdrworkload
  site <- all_rows$raw_site
  visit <- all_rows$raw_visit
  study_end <- as.Date("2024-12-31")
  # At most one row per site, keyed by the site's pi_number, entered the day
  # the site is activated, as a site event.
  expect_equal(anyDuplicated(w$site_id), 0)
  expect_true(all(w$site_id %in% site$pi_number))
  expect_equal(w$entered_dt, site$site_active_dt[match(w$site_id, site$pi_number)])
  expect_equal(sub("/sdr_workload:1$", "", w$event_id), site$event_id[match(w$site_id, site$pi_number)])
  # The plan: one IMV every 8 to 20 weeks, the first 4 weeks to one interval
  # after activation, the last on or before the study end.
  expect_true(all(w$imv_gap_days %% 7 == 0 & w$imv_gap_days >= 56 & w$imv_gap_days <= 140))
  lag <- as.integer(w$imv_first_dt - w$entered_dt)
  expect_true(all(lag >= 28 & lag <= w$imv_gap_days))
  has_last <- !is.na(w$imv_last_dt)
  expect_true(all(w$imv_last_dt[has_last] <= study_end))
  expect_true(all(w$imv_last_dt[has_last] + w$imv_gap_days[has_last] > study_end))
  expect_true(all(as.integer(w$imv_last_dt - w$imv_first_dt)[has_last] %% w$imv_gap_days[has_last] == 0))
  # The stored row is the workload on the day of activation.
  expect_equal(w$as_of_date, w$entered_dt)
  expect_true(all(w$pending_sdr_visit_count == 0L))
  # Each snapshot recomputes the workload from the plan and the visits on file.
  for (d in as.Date(c("2024-02-15", "2024-06-30", "2024-11-30", "2025-03-01"))) {
    d <- as.Date(d, origin = "1970-01-01")
    s <- ds_snapshot(run, d)$Raw_SDRWORKLOAD
    expect_equal(names(s)[1:6], c(
      "study_id", "site_id", "pending_sdr_visit_count", "upcoming_imv_flag",
      "next_imv_start_date", "as_of_date"
    ))
    expect_setequal(s$site_id, w$site_id[w$entered_dt <= d])
    expect_true(all(s$as_of_date == d))
    p <- w[match(s$site_id, w$site_id), ]
    imvs <- lapply(seq_len(nrow(p)), function(i) {
      if (is.na(p$imv_last_dt[i])) return(as.Date(character()))
      seq(p$imv_first_dt[i], p$imv_last_dt[i], by = p$imv_gap_days[i])
    })
    last_imv <- as.Date(vapply(imvs, function(x) {
      x <- x[x < d]
      if (length(x)) as.numeric(max(x)) else NA_real_
    }, numeric(1)), origin = "1970-01-01")
    next_imv <- as.Date(vapply(imvs, function(x) {
      x <- x[x >= d & x <= d + 41]
      if (length(x)) as.numeric(min(x)) else NA_real_
    }, numeric(1)), origin = "1970-01-01")
    pending <- vapply(seq_len(nrow(p)), function(i) {
      v <- visit[visit$invid == p$site_id[i] & visit$entered_dt <= d, ]
      sum(is.na(last_imv[i]) | v$entered_dt >= last_imv[i])
    }, integer(1))
    expect_equal(s$pending_sdr_visit_count, pending, info = format(d))
    expect_equal(s$next_imv_start_date, next_imv, info = format(d))
    expect_equal(s$upcoming_imv_flag, ifelse(is.na(next_imv), "No", "Yes"), info = format(d))
  }
  # The rate switches coverage fully on and off.
  r <- ds_run(list(n_participants = 10, n_sites = 6, sdr_missing_rate = 0), seed = 5)
  expect_equal(nrow(ds_table(r, "raw_sdrworkload")), 6)
  ds_close(r)
  r <- ds_run(list(n_participants = 10, n_sites = 6, sdr_missing_rate = 1), seed = 5)
  expect_equal(nrow(ds_table(r, "raw_sdrworkload")), 0)
  ds_close(r)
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
    event_dt = as.Date(c("2024-02-01", "2024-03-01")), entry_lag = c(2L, 5L), sae_entry_lag = c(0L, 1L),
    ae_term_n = c(1L, 2L),
    first_dose_dt = as.Date("2024-01-15"), end_dt = as.Date("2024-12-31"), end_reason = "completed"
  )
  r <- ds_run_workflow("raw_ae", ev, seed = 7)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_ae")
  expect_equal(nrow(x), 2)
  expect_equal(x$studyid, c("DS-X", "DS-X"))
  # A serious event is entered sae_entry_lag days after onset, others entry_lag.
  expect_equal(x$entered_dt, ev$event_dt + ifelse(x$aeser == "Y", ev$sae_entry_lag, ev$entry_lag))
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

test_that("ids keep every digit past 999 sites and 9,999 participants", {
  run <- ds_run(list(n_participants = 30, n_sites = 1100, months = 2, ae_rate = 0), seed = 1)
  site <- ds_table(run, "raw_site")
  ds_close(run)
  expect_equal(nrow(site), 1100)
  expect_setequal(site$pi_number, sprintf("0X%03d", 1:1100))
  # Everyone fails screening, so this large study stays small.
  run <- ds_run(list(n_participants = 10010, n_sites = 3, months = 1, screen_fail_rate = 1, query_rate = 0), seed = 1)
  subj <- ds_table(run, "raw_subj")
  ds_close(run)
  expect_equal(nrow(subj), 10010)
  expect_setequal(subj$subjid, sprintf("S%04d", 1:10010))
})

test_that("the estimated last participant's first visit is never past the study end", {
  for (p in list(list(months = 3), list(months = 9), list())) {
    run <- ds_run(c(list(n_participants = 5, n_sites = 2), p), seed = 1)
    study <- ds_table(run, "raw_study")
    end <- seq(as.Date("2024-01-01"), by = "month", length.out = 13) - 1
    m <- run$params$months
    ds_close(run)
    expect_equal(study$est_lpfv, end[[min(6, m) + 1]])
    expect_equal(study$est_lplv, end[[m + 1]])
  }
})

test_that("text that is not whole UTF-8 is refused, and wrong names are listed by code point", {
  expect_error(ds_run(list(study_title = "a\xffb")), "^Parameter study_title holds a character that cannot be stored\\.$")
  expect_error(ds_run(seed = "a\xffb"), "^`seed` holds a character that cannot be stored\\.$")
  expect_error(ds_run(list(zz = 1, Z = 1)), "^Unknown parameter\\(s\\): Z, zz\\.")
})

test_that("the database a run opens cannot reach files, other hosts or extensions, and stays so", {
  secret <- tempfile(fileext = ".csv")
  writeLines(c("a", "secret"), secret)
  r <- ds_run(list(n_participants = 5, n_sites = 2))
  on.exit(ds_close(r))
  for (sql in c(
    "SELECT * FROM read_csv('%s')", "SELECT s.a FROM params p, '%s' s", "SELECT s.a FROM params p, \"%s\" s", "SELECT s.a FROM (TABLE '%s') s",
    "SELECT * FROM query('SELECT * FROM read_csv(''%s'')')", "COPY params TO '%s.out'", "ATTACH '%s.db' AS other", "INSTALL httpfs", "LOAD httpfs",
    "SET enable_external_access = true"
  )) {
    sql <- gsub("%s", secret, sql, fixed = TRUE)
    expect_error(DBI::dbExecute(r$con, sql), "Permission Error|Cannot enable external access", info = sql)
  }
  expect_false(file.exists(paste0(secret, ".out")))
  w <- ds_run_workflow("raw_burden", data.frame(event_id = character()))
  on.exit(ds_close(w), add = TRUE)
  expect_error(DBI::dbGetQuery(w$con, paste0("SELECT * FROM '", secret, "'")), "Permission Error")
  # A connection of the caller's keeps its own settings.
  own <- ds_run(list(n_participants = 5, n_sites = 2), con = test_con())
  on.exit(ds_close(own), add = TRUE)
  expect_identical(DBI::dbGetQuery(own$con, paste0("SELECT * FROM read_csv('", secret, "')"))$a, "secret")
  expect_identical(ds_table(own, "raw_subj"), ds_table(r, "raw_subj"))
})

test_that("a sql_gsm that reads a file past the text check stops when the snapshot is taken", {
  secret <- tempfile(fileext = ".csv")
  writeLines(c("a", "secret"), secret)
  leaf <- sub("{name: note, type: VARCHAR}", paste0("{name: note, type: VARCHAR, sql_gsm: \"(SELECT max(s.a) FROM rec r, '", secret, "' s)\"}"), rec_leaf, fixed = TRUE)
  study <- study_yaml("  - name: sim.data::Call\n    output: go\n    params:\n      workflow: rec\n      with: {note: \"'x'\"}\n", calls = "[rec]")
  r <- ds_run(workflows = ds_workflows(write_workflows(list("study/study.yaml" = study, "leaf/rec.yaml" = leaf))))
  on.exit(ds_close(r))
  expect_identical(ds_snapshot(r, "2030-01-01")$rec$note, "x")
  expect_error(ds_snapshot(r, "2030-01-01", names = "gsm"), "Permission Error")
})
