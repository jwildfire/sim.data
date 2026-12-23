# Randomization, end of treatment, end of study, consent withdrawal, death
# and new anticancer therapy.

end_tables <- c(
  "raw_randomization", "raw_sdrgcomp", "raw_studcomp", "raw_consents", "raw_death", "raw_anticancer"
)

end_rows <- function(run) {
  lapply(setNames(end_tables, end_tables), function(t) ds_table(run, t))
}

# The default run, and a longer-tailed one where some participants are still
# on study when it ends (the study is 9 months, enrollment 6) and some die.
run <- ds_run()
rows <- end_rows(run)
subj <- ds_table(run, "raw_subj")
log <- ds_event_log(run)
visit <- ds_table(run, "raw_visit")
visit$visit_dt <- as.Date(visit$visit_dt)

run9 <- ds_run(list(n_participants = 400, n_sites = 20, months = 9), seed = 2)
rows9 <- end_rows(run9)
subj9 <- ds_table(run9, "raw_subj")
log9 <- ds_event_log(run9)
visit9 <- ds_table(run9, "raw_visit")
visit9$visit_dt <- as.Date(visit9$visit_dt)

end_reasons <- c("", "Death", "Withdrew Consent", "Lost to Follow-Up", "Study Terminated by Sponsor")

test_that("the default run makes sane row counts", {
  n <- vapply(rows, nrow, numeric(1))
  enrolled <- sum(subj$enrollyn == "Y")
  dosed <- sum(!is.na(subj$firstdosedate))
  expect_equal(n[["raw_randomization"]], enrolled)
  expect_gt(n[["raw_studcomp"]], 0)
  expect_lte(n[["raw_studcomp"]], enrolled)
  expect_gt(n[["raw_sdrgcomp"]], 0)
  expect_lte(n[["raw_sdrgcomp"]], dosed)
  expect_lte(n[["raw_consents"]], n[["raw_studcomp"]])
  expect_lte(n[["raw_death"]], n[["raw_studcomp"]])
  expect_lte(n[["raw_anticancer"]], 2 * dosed)
  # The larger run has every kind of row.
  for (t in end_tables) expect_gt(nrow(rows9[[t]]), 0, label = t)
  # Both arms are used, about half each.
  arm <- table(rows9$raw_randomization$arm)
  expect_setequal(names(arm), c("Arm A", "Arm B"))
  expect_gt(min(arm) / sum(arm), 0.4)
})

test_that("keys are unique and every row is its own logged event", {
  for (r in list(rows, rows9)) {
    for (t in end_tables) {
      x <- r[[t]]
      expect_equal(anyDuplicated(x$event_id), 0, info = t)
      if (t != "raw_anticancer") expect_equal(anyDuplicated(x$subjid), 0, info = t)
    }
  }
  for (k in 1:2) {
    r <- list(rows, rows9)[[k]]
    lg <- list(log, log9)[[k]]
    for (t in end_tables) {
      x <- r[[t]]
      expect_false(anyNA(x$event_id), info = t)
      expect_false(anyNA(x$entered_dt), info = t)
      expect_true(all(x$event_id %in% lg$event_id), info = t)
      dt <- lg$event_dt[match(x$event_id, lg$event_id)]
      expect_true(all(x$entered_dt >= dt), info = t)
    }
  }
})

test_that("rows belong to the right participants and stay inside their time on study", {
  for (k in 1:2) {
    r <- list(rows, rows9)[[k]]
    s <- list(subj, subj9)[[k]]
    yes <- s$subjid[s$enrollyn == "Y"]
    dosed <- s$subjid[!is.na(s$firstdosedate)]
    for (t in end_tables) expect_true(all(r[[t]]$subjid %in% yes), info = t)
    expect_setequal(r$raw_randomization$subjid, yes)
    expect_true(all(r$raw_sdrgcomp$subjid %in% dosed))
    expect_true(all(r$raw_anticancer$subjid %in% dosed))
    end_of <- function(id) s$end_dt[match(id, s$subjid)]
    rz <- r$raw_randomization
    expect_equal(rz$rgmn_dt, s$enrolldt[match(rz$subjid, s$subjid)])
    expect_true(all(rz$rgmn_dt <= end_of(rz$subjid)))
    expect_equal(r$raw_studcomp$compdt, end_of(r$raw_studcomp$subjid))
    # Treatment that ran its course ends on the End of Treatment visit;
    # treatment stopped early ends on the participant's last day.
    v <- list(visit, visit9)[[k]]
    eot <- v[v$foldername == "End of Treatment", ]
    dr <- r$raw_sdrgcomp
    y <- dr$sdrgyn == "Y"
    expect_gt(sum(y), 0)
    expect_true(all(dr$subjid[y] %in% eot$subjid))
    expect_equal(dr$sdrgend_dt[y], eot$visit_dt[match(dr$subjid[y], eot$subjid)])
    expect_equal(dr$sdrgend_dt[!y], end_of(dr$subjid[!y]))
    expect_true(all(dr$sdrgend_dt <= end_of(dr$subjid)))
    expect_equal(r$raw_consents$cons_dt, end_of(r$raw_consents$subjid))
    expect_equal(r$raw_death$death_dt, end_of(r$raw_death$subjid))
    ac <- r$raw_anticancer
    expect_true(all(ac$cmst_dt > s$firstdosedate[match(ac$subjid, s$subjid)]))
    expect_true(all(ac$cmst_dt <= end_of(ac$subjid)))
    expect_true(all(ac$cmtrt %in% c("RADIOTHERAPY", "OTHER CHEMOTHERAPY")))
  }
})

test_that("end of treatment, end of study, consent and death agree", {
  for (r in list(rows, rows9)) {
    sc <- r$raw_studcomp
    expect_true(all(sc$compreas %in% end_reasons))
    expect_equal(sc$compyn == "Y", sc$compreas == "")
    dr <- r$raw_sdrgcomp
    expect_true(all(dr$subjid %in% sc$subjid))
    expect_true(all(dr$sdrgreas %in% end_reasons))
    expect_equal(dr$sdrgyn == "Y", dr$sdrgreas == "")
    i <- match(dr$subjid, sc$subjid)
    # Treatment stopped early: same reason and day as the end of study.
    n <- dr$sdrgyn == "N"
    expect_equal(dr$sdrgreas[n], sc$compreas[i][n])
    expect_equal(dr$sdrgend_dt[n], sc$compdt[i][n])
    # A participant who completed the study completed treatment.
    expect_true(all(dr$sdrgyn[sc$compyn[i] == "Y"] == "Y"))
    expect_setequal(r$raw_consents$subjid, sc$subjid[sc$compreas == "Withdrew Consent"])
    expect_true(all(r$raw_consents$constype == "WITHDRAWAL OF CONSENT"))
    expect_true(all(r$raw_consents$conscat == "MAIN STUDY CONSENT"))
    expect_setequal(r$raw_death$subjid, sc$subjid[sc$compreas == "Death"])
    expect_true(all(r$raw_randomization$status == "Active"))
  }
  # A participant never dosed has no end of treatment and did not complete.
  never <- subj9$subjid[subj9$enrollyn == "Y" & is.na(subj9$firstdosedate)]
  expect_gt(length(never), 0)
  expect_false(any(rows9$raw_sdrgcomp$subjid %in% never))
  sc <- rows9$raw_studcomp
  expect_true(all(sc$compyn[sc$subjid %in% never] == "N"))
})

test_that("participants still on study when it ends are closed out on its last day", {
  study_end <- as.Date("2024-09-30")
  yes <- subj9[subj9$enrollyn == "Y", ]
  sc <- rows9$raw_studcomp
  # Every enrolled participant has an end of study record, and every dosed
  # one an end of treatment record.
  expect_setequal(sc$subjid, yes$subjid)
  expect_setequal(rows9$raw_sdrgcomp$subjid, yes$subjid[!is.na(yes$firstdosedate)])
  open <- sc[sc$compreas == "Study Terminated by Sponsor", ]
  expect_gt(nrow(open), 0)
  expect_true(all(open$compdt == study_end))
  expect_true(all(open$compyn == "N"))
  expect_true(all(yes$end_dt[match(open$subjid, yes$subjid)] == study_end))
  expect_false(any(rows9$raw_consents$subjid %in% open$subjid))
  expect_false(any(rows9$raw_death$subjid %in% open$subjid))
  # Their records are in a snapshot dated after database lock.
  s <- ds_snapshot(run9, "2024-12-31")
  expect_true(all(open$event_id %in% s$Raw_STUDCOMP$event_id))
})

test_that("nonstarters leave soon after enrollment and count inside dropout_rate", {
  for (k in 1:2) {
    s <- list(subj, subj9)[[k]]
    sc <- list(rows, rows9)[[k]]$raw_studcomp
    never <- s[s$enrollyn == "Y" & is.na(s$firstdosedate), ]
    expect_gt(nrow(never), 0)
    i <- match(never$subjid, sc$subjid)
    expect_true(all(sc$compreas[i] %in% c("Withdrew Consent", "Lost to Follow-Up")))
    expect_true(all(never$end_dt - never$enrolldt <= 35))
  }
  # Early leavers (death, withdrawal, lost) are about 0.02 + dropout_rate of
  # those enrolled.
  sc <- rows9$raw_studcomp
  share <- mean(sc$compreas %in% c("Death", "Withdrew Consent", "Lost to Follow-Up"))
  expect_gt(share, 0.10)
  expect_lt(share, 0.24)
})

test_that("an end after the snapshot date is not in the snapshot", {
  a <- ds_snapshot(run9, "2024-06-30")
  b <- ds_snapshot(run9, "2024-09-30")
  pairs <- c(
    Raw_STUDCOMP = "compdt", Raw_SDRGCOMP = "sdrgend_dt", Raw_Consents = "cons_dt",
    Raw_Death = "death_dt", Raw_AntiCancer = "cmst_dt", Raw_Randomization = "rgmn_dt"
  )
  for (nm in names(pairs)) {
    col <- pairs[[nm]]
    # The end dates of Raw_STUDCOMP and Raw_SDRGCOMP are internal columns
    # (not in snapshots): read them from the whole table by event.
    whole <- rows9[[tolower(nm)]]
    dt <- whole[[col]][match(a[[nm]]$event_id, whole$event_id)]
    expect_gt(length(dt), 0, label = nm)
    expect_false(anyNA(dt), info = nm)
    expect_true(all(dt <= as.Date("2024-06-30")), info = nm)
    expect_true(all(a[[nm]]$event_id %in% b[[nm]]$event_id), info = nm)
    expect_lte(nrow(a[[nm]]), nrow(b[[nm]]))
    # Rows do not change between snapshots.
    expect_equal(a[[nm]], b[[nm]][b[[nm]]$event_id %in% a[[nm]]$event_id, ], ignore_attr = TRUE, info = nm)
  }
  late <- rows9$raw_studcomp
  late <- late[late$compdt > as.Date("2024-06-30"), ]
  expect_gt(nrow(late), 0)
  expect_lt(nrow(a$Raw_STUDCOMP), nrow(b$Raw_STUDCOMP))
  expect_false(any(late$event_id %in% a$Raw_STUDCOMP$event_id))
})

ds_close(run)
ds_close(run9)

# One workflow at a time, over a fixture.

fixture_ev <- function(...) {
  data.frame(
    event_id = c("p1", "p2", "p3"), subjid = c("S0001", "S0002", "S0003"), study_id = "DS-X",
    invid = "0X001", country = "US", event_dt = as.Date(c("2024-05-01", "2024-06-01", "2024-07-01")),
    entry_lag = c(0L, 3L, 5L), site_lag_factor = 1, ...
  )
}

test_that("treatment_end writes one end of treatment row per event", {
  ev <- fixture_ev(end_detail = c("", "Death", "Lost to Follow-Up"))
  r <- ds_run_workflow("treatment_end", ev)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_sdrgcomp")
  expect_equal(x$subjid, ev$subjid)
  expect_equal(x$sdrgyn, c("Y", "N", "N"))
  expect_equal(x$sdrgreas, ev$end_detail)
  expect_equal(x$sdrgend_dt, ev$event_dt)
  # phase is a Date, as in gsm.datasim: the day treatment ended.
  expect_equal(x$phase, ev$event_dt)
  expect_equal(x$entered_dt, ev$event_dt + ev$entry_lag)
})

# Columns a death needs for its fatal adverse event and that event's form.
death_cols <- function(ev) {
  ev$end_dt <- ev$event_dt
  ev$enroll_dt <- ev$event_dt - 100L
  ev$first_dose_dt <- ev$event_dt - 95L
  ev$study_end_dt <- as.Date("2024-12-31")
  ev$sae_late_prob <- 0.5
  ev
}

test_that("study_end writes completion, consent and death rows", {
  ev <- death_cols(fixture_ev(
    end_detail = c("", "Withdrew Consent", "Death"),
    end_reason = c("completed", "dropout", "death")
  ))
  r <- ds_run_workflow("study_end", ev)
  on.exit(ds_close(r))
  sc <- ds_table(r, "raw_studcomp")
  expect_equal(sc$compyn, c("Y", "N", "N"))
  expect_equal(sc$compreas, ev$end_detail)
  cs <- ds_table(r, "raw_consents")
  expect_equal(cs$subjid, "S0002")
  expect_equal(cs$cons_dt, as.Date("2024-06-01"))
  expect_equal(cs$event_id, "p2/consent:1")
  d <- ds_table(r, "raw_death")
  expect_equal(d$subjid, "S0003")
  expect_equal(d$death_dt, as.Date("2024-07-01"))
  expect_equal(d$event_id, "p3/death:1")
  expect_true(all(d$entered_dt >= d$death_dt))
  # Consent and death rows are entered no earlier than their end of study row.
  expect_true(all(cs$entered_dt >= sc$entered_dt[match(cs$subjid, sc$subjid)]))
  expect_true(all(d$entered_dt >= sc$entered_dt[match(d$subjid, sc$subjid)]))
  expect_true(all(ds_event_log(r)$event_type %in% c("study_end", "consent", "death", "ae", "entry", "query")))
})

test_that("death writes one death record per event, and a fatal adverse event when that is the cause", {
  ev <- death_cols(fixture_ev(end_reason = "death"))
  ev <- ev[rep(1:3, 10), ]
  ev$event_id <- paste0("p", seq_len(nrow(ev)), "/death:1")
  ev$subjid <- sprintf("S%04d", seq_len(nrow(ev)))
  r <- ds_run_workflow("death", ev, seed = 3)
  on.exit(ds_close(r))
  d <- ds_table(r, "raw_death")
  expect_setequal(d$subjid, ev$subjid)
  expect_equal(d$death_dt, ev$event_dt[match(d$subjid, ev$subjid)])
  expect_true(all(nchar(d$deathcls) > 0))
  ae <- ds_table(r, "raw_ae")
  by_ae <- d$subjid[d$deathcls == "Adverse Event"]
  expect_gt(length(by_ae), 0)
  expect_setequal(ae$subjid, by_ae)
  expect_equal(anyDuplicated(ae$subjid), 0)
  i <- match(ae$subjid, d$subjid)
  expect_true(all(ae$aetoxgr == 5 & ae$aeser == "Y" & ae$aeongo == "N"))
  expect_equal(ae$aeen_dt, d$death_dt[i])
  expect_true(all(ae$aest_dt <= ae$aeen_dt & ae$aest_dt >= ae$aeen_dt - 14))
  expect_true(all(ae$mdrpt_nsv %in% c("Sepsis", "Pneumonia", "Febrile neutropenia")))
  # Its form is entered with it.
  de <- ds_table(r, "raw_dataent")
  expect_equal(sort(de$subjectname[de$form_domain == "AE"]), sort(paste0(ae$subjid, "-XXXX")))
  expect_equal(de$entered_dt[match(paste0(ae$subjid, "-XXXX"), de$subjectname)], ae$entered_dt)
})

test_that("anticancer starts one or two therapies after first dose and by the end", {
  ev <- fixture_ev(
    first_dose_dt = as.Date(c("2024-04-01", "2024-05-25", "2024-06-30")),
    end_dt = as.Date(c("2024-05-01", "2024-06-01", "2024-07-01"))
  )
  r <- ds_run_workflow("anticancer", ev)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_anticancer")
  n <- table(x$subjid)
  expect_setequal(names(n), ev$subjid)
  expect_true(all(n >= 1 & n <= 2))
  i <- match(x$subjid, ev$subjid)
  expect_true(all(x$cmst_dt > ev$first_dose_dt[i]))
  expect_true(all(x$cmst_dt <= ev$end_dt[i]))
  expect_true(all(x$cmst_dt >= ev$end_dt[i] - 30))
  expect_equal(x$cmst_dt[x$subjid == "S0003"], rep(as.Date("2024-07-01"), sum(x$subjid == "S0003")))
})

test_that("enrollment randomizes enrolled participants only", {
  ev <- fixture_ev(enrolled = c(TRUE, FALSE, TRUE), sfreas = c(NA, "Withdrew consent", NA))
  r <- ds_run_workflow("enrollment", ev)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_randomization")
  expect_equal(x$subjid, c("S0001", "S0003"))
  expect_equal(x$rgmn_dt, as.Date(c("2024-05-01", "2024-07-01")))
  expect_equal(x$event_id, c("p1/randomization:1", "p3/randomization:1"))
  e <- ds_table(r, "raw_enroll")
  expect_equal(nrow(e), 3)
  expect_equal(e$enrollyn, c("Y", "N", "Y"))
  expect_equal(e$sfreas, c(NA, "Withdrew consent", NA))
})
