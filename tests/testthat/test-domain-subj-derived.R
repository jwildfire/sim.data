# The derived Raw_SUBJ columns (drv_ and rbqm_flags): worked out by the
# snapshot from the records in it, so they agree with the other tables of
# the same date.

# A larger run, 9 months long, with more deaths, so every kind of end shows.
run_d <- ds_run(list(n_participants = 400, n_sites = 20, months = 9, death_rate = 0.15), seed = 4)
dates_d <- as.Date(c("2024-03-31", "2024-06-30", "2024-08-15", "2025-03-31"))
snaps_d <- lapply(dates_d, function(d) ds_snapshot(run_d, d))
# The end of treatment reason is an internal column (not in snapshots).
sdrg_d <- ds_table(run_d, "raw_sdrgcomp")
death_d <- ds_table(run_d, "raw_death")
fatal_d <- subset(ds_table(run_d, "raw_ae"), aetoxgr == 5)
# Every date from a fatal adverse event's entry to a week after its end, for
# the first three events entered before the death.
early_d <- utils::head(subset(fatal_d, entered_dt < ended_dt), 3)
fatal_dates_d <- as.Date(sort(unique(unlist(Map(seq, early_d$entered_dt, early_d$ended_dt + 7, by = 1)))),
                         origin = "1970-01-01")
fatal_snaps_d <- lapply(fatal_dates_d, function(d) ds_snapshot(run_d, d)$Raw_AE)
ds_close(run_d)

test_that("enrollment and dosing columns follow Raw_SUBJ", {
  for (k in seq_along(snaps_d)) {
    s <- snaps_d[[k]]$Raw_SUBJ
    d <- dates_d[[k]]
    y <- s$enrollyn == "Y"
    dosed <- y & !is.na(s$firstdosedate)
    expect_equal(s$drv_enrollment_dt[y], s$enrolldt[y], info = format(d))
    expect_true(all(is.na(s$drv_enrollment_dt[!y])), info = format(d))
    expect_equal(s$drv_ip_dosed, ifelse(y, ifelse(dosed, "Y", "N"), NA_character_), info = format(d))
    expect_equal(s$drv_ip_first_dose_dt[dosed], s$firstdosedate[dosed], info = format(d))
    expect_equal(s$drv_enrl_first_dose_days[dosed],
                 as.integer(s$firstdosedate[dosed] - s$enrolldt[dosed]) + 1L, info = format(d))
    und <- y & !dosed
    expect_equal(s$drv_days_lapsed_since_enrl[und], as.integer(d - s$enrolldt[und]) + 1L, info = format(d))
    expect_true(all(is.na(s$drv_days_lapsed_since_enrl[!und])), info = format(d))
    # Nonstarter status and kit.
    expect_true(all(s$drv_ip_nonstarter_status[dosed] == "Dosed"), info = format(d))
    expect_true(all(s$drv_ip_nonstarter_status[und] %in% c(
      "Confirmed Non-Starter", "Potential Non-Starter within window", "Potential Non-Starter outside window"
    )), info = format(d))
    within <- s$drv_ip_nonstarter_status %in% "Potential Non-Starter within window"
    outside <- s$drv_ip_nonstarter_status %in% "Potential Non-Starter outside window"
    expect_true(all(s$drv_days_lapsed_since_enrl[within] <= 30), info = format(d))
    expect_true(all(s$drv_days_lapsed_since_enrl[outside] > 30), info = format(d))
    conf <- s$subjid[s$drv_ip_nonstarter_status %in% "Confirmed Non-Starter"]
    expect_true(all(conf %in% snaps_d[[k]]$Raw_STUDCOMP$subjid), info = format(d))
    expect_true(all(s$drv_kit_assigned[dosed] == "Y"), info = format(d))
    expect_true(all(s$drv_kit_assigned[y] %in% c("Y", "N")), info = format(d))
    expect_true(all(is.na(s$drv_kit_assigned[!y]) & is.na(s$drv_ip_nonstarter_status[!y])), info = format(d))
  }
  # Over the dates, the site confirms some nonstarters and not others.
  st <- unlist(lapply(snaps_d, function(x) x$Raw_SUBJ$drv_ip_nonstarter_status))
  expect_true(all(c("Confirmed Non-Starter", "Potential Non-Starter outside window") %in% st))
  kit <- unlist(lapply(snaps_d, function(x) x$Raw_SUBJ$drv_kit_assigned))
  expect_true("N" %in% kit)
})

test_that("disposition follows the end of study, consent withdrawal and death records", {
  n_ahead <- 0
  for (k in seq_along(snaps_d)) {
    sn <- snaps_d[[k]]
    s <- sn$Raw_SUBJ
    d <- dates_d[[k]]
    expect_false(anyNA(s$drv_study_disposition), info = format(d))
    c <- sn$Raw_STUDCOMP[match(s$subjid, sn$Raw_STUDCOMP$subjid), ]
    dead <- s$subjid %in% sn$Raw_Death$subjid
    wd <- s$subjid %in% sn$Raw_Consents$subjid[sn$Raw_Consents$constype == "WITHDRAWAL OF CONSENT"]
    y <- s$enrollyn == "Y"
    # Not enrolled: a screen failure once Raw_ENROLL says so, in screening until then.
    failed <- s$subjid %in% sn$Raw_ENROLL$subjid[sn$Raw_ENROLL$enrollyn == "N"]
    expect_false(any(failed & y), info = format(d))
    expect_equal(s$drv_study_disposition[!y], ifelse(failed[!y], "Screen Failure", "In Screening"), info = format(d))
    expect_true(all(s$drv_study_disposition[y & wd] == "Withdrawal by Participant"), info = format(d))
    expect_true(all(s$drv_study_disposition[y & dead & !wd] == "Death"), info = format(d))
    open <- y & is.na(c$compyn) & !wd & !dead
    expect_true(all(s$drv_study_disposition[open] == "Ongoing"), info = format(d))
    comp <- y & c$compyn %in% "Y"
    expect_true(all(s$drv_study_disposition[comp] == "Study Completion"), info = format(d))
    ltfu <- y & c$compreas %in% "Lost to Follow-Up"
    expect_true(all(s$drv_study_disposition[ltfu] == "Lost to Follow-Up"), info = format(d))
    term <- y & c$compreas %in% "Study Terminated by Sponsor"
    expect_true(all(s$drv_study_disposition[term] == "Study Discontinuation: Other"), info = format(d))
    # Dates of withdrawal and death are the records' dates.
    expect_equal(s$drv_death_dt, sn$Raw_Death$death_dt[match(s$subjid, sn$Raw_Death$subjid)], info = format(d))
    cw <- sn$Raw_Consents[sn$Raw_Consents$constype == "WITHDRAWAL OF CONSENT", ]
    expect_equal(s$drv_withdrawn_dt, cw$cons_dt[match(s$subjid, cw$subjid)], info = format(d))
    # The fatal adverse event ends on the day of death. Its record can be in
    # before the death record: then only drv_ae_death_dt is known.
    fae <- s$subjid %in% sn$Raw_AE$subjid[sn$Raw_AE$aetoxgr == 5]
    expect_identical(!is.na(s$drv_ae_death_dt), fae, info = format(d))
    expect_equal(s$drv_ae_death_dt[fae & dead], s$drv_death_dt[fae & dead], info = format(d))
    ahead <- fae & !dead
    expect_true(all(is.na(s$drv_death_dt[ahead])), info = format(d))
    expect_equal(s$drv_ae_death_dt[ahead], death_d$death_dt[match(s$subjid[ahead], death_d$subjid)], info = format(d))
    expect_true(all(death_d$entered_dt[match(s$subjid[ahead], death_d$subjid)] > d), info = format(d))
    expect_true(all(s$drv_study_disposition[ahead & is.na(c$compyn)] == "Ongoing"), info = format(d))
    n_ahead <- n_ahead + sum(ahead & is.na(c$compyn))
    # Last contact: never blank, never after the snapshot date, never before screening.
    expect_false(anyNA(s$drv_last_contact_dt), info = format(d))
    expect_true(all(s$drv_last_contact_dt <= d), info = format(d))
    expect_true(all(s$drv_last_contact_dt >= as.Date(s$mincreated_dts)), info = format(d))
    # No performed pharmacokinetic sample is later than the last contact.
    pk <- sn$Raw_PK[sn$Raw_PK$pkperf == "Yes", ]
    expect_true(all(as.Date(pk$pkdat) <= s$drv_last_contact_dt[match(pk$subjid, s$subjid)]), info = format(d))
    # Time on study counts both ends of what timeonstudy counts.
    same <- y & (!is.na(c$compyn) | (!wd & !dead))
    expect_equal(s$drv_time_on_study[same], s$timeonstudy[same] + 1L, info = format(d))
    expect_true(all(is.na(s$drv_time_on_study[!y])), info = format(d))
    dosed <- !is.na(s$firstdosedate) & y
    expect_true(all(s$drv_time_on_treatment[dosed] >= 1), info = format(d))
    expect_true(all(s$drv_time_on_treatment[dosed] <= s$drv_time_on_study[dosed] -
                      as.integer(s$firstdosedate[dosed] - s$enrolldt[dosed])), info = format(d))
    # Exposure only for participants with a serious adverse event.
    sae <- s$subjid %in% sn$Raw_AE$subjid[sn$Raw_AE$aeser == "Y"]
    expect_true(all(is.na(s$drv_sae_exposure_period[!(sae & y)])), info = format(d))
    expect_true(all(s$drv_sae_exposure_period[sae & y] >= 1), info = format(d))
    # Screening ids are unique, so nothing is flagged.
    expect_true(all(is.na(s$rbqm_flags)), info = format(d))
  }
  # The dates include a death known only from its adverse event record.
  expect_gt(n_ahead, 0)
  disp <- unlist(lapply(snaps_d, function(x) x$Raw_SUBJ$drv_study_disposition))
  expect_true(all(c("Screen Failure", "In Screening", "Ongoing", "Study Completion", "Death", "Lost to Follow-Up",
                    "Withdrawal by Participant", "Study Discontinuation: Other") %in% disp))
})

test_that("treatment completion follows the end of treatment record", {
  for (k in seq_along(snaps_d)) {
    sn <- snaps_d[[k]]
    s <- sn$Raw_SUBJ
    d <- dates_d[[k]]
    expect_false(anyNA(s$drv_drg_completion), info = format(d))
    t <- sn$Raw_SDRGCOMP[match(s$subjid, sn$Raw_SDRGCOMP$subjid), ]
    has <- !is.na(t$sdrgyn)
    expect_equal(s$drv_drg_completion[has], t$sdrgyn[has], info = format(d))
    dosed <- !is.na(s$firstdosedate) & s$enrollyn == "Y"
    expect_true(all(s$drv_drg_completion[!dosed] == ""), info = format(d))
    expect_true(all(s$drv_drg_completion[dosed & !has] %in% c("", "Potential No")), info = format(d))
    disc <- has & t$sdrgyn == "N"
    # phase is the day treatment ended (a Date, as in gsm.datasim).
    expect_s3_class(t$phase, "Date")
    expect_equal(s$drv_treatment_discontinuation_dt[disc], t$phase[disc], info = format(d))
    expect_true(all(is.na(s$drv_treatment_discontinuation_dt[!disc])), info = format(d))
    expect_equal(s$drv_days_lapsed_enrl_discontinuation[disc],
                 as.integer(t$phase[disc] - s$enrolldt[disc]) + 1L, info = format(d))
    expect_true(all(is.na(s$drv_premature_discontinuation_reason[!disc])), info = format(d))
    r <- s$drv_premature_discontinuation_reason[disc]
    reas <- sdrg_d$sdrgreas[match(s$subjid[disc], sdrg_d$subjid)]
    expect_false(anyNA(reas), info = format(d))
    expect_true(all(r[reas == "Withdrew Consent"] == "Withdrawal by Subject"), info = format(d))
    expect_true(all(r[reas == "Lost to Follow-Up"] == "Lost to Follow-up"), info = format(d))
  }
})

test_that("premature death columns follow the death and adverse event records", {
  for (k in seq_along(snaps_d)) {
    sn <- snaps_d[[k]]
    s <- sn$Raw_SUBJ
    d <- dates_d[[k]]
    y <- s$enrollyn == "Y"
    dd <- as.integer(s$drv_death_dt - s$enrolldt) + 1L
    expect_equal(s$drv_days_lapsed_enrl_death[y], dd[y], info = format(d))
    st <- s$drv_premature_death_status
    expect_true(all(is.na(st[!y])), info = format(d))
    expect_true(all(st[y & dd %in% 1:30] == "Premature Death (1-30 days)"), info = format(d))
    expect_true(all(st[y & dd %in% 31:90] == "Premature Death (31-90 days)"), info = format(d))
    since <- as.integer(d - s$enrolldt) + 1L
    alive <- y & (is.na(dd) | dd > 90) & since > 90
    expect_true(all(st[alive] == "Alive at 90 Days"), info = format(d))
    expect_true(all(st[y & is.na(dd) & since <= 90] %in%
                      c("Ongoing", "Non-Death Study Completion <= 90 Days")), info = format(d))
    # Related deaths name the terms of the fatal related adverse events.
    rel <- !is.na(s$drv_treatment_related_death)
    expect_true(all(s$drv_treatment_related_death[rel] == "Y"), info = format(d))
    expect_true(all(!is.na(s$drv_death_dt[rel])), info = format(d))
    fatal <- sn$Raw_AE[sn$Raw_AE$aetoxgr == 5 & sn$Raw_AE$aerel == "Y", ]
    expect_setequal(s$subjid[rel], intersect(fatal$subjid, s$subjid[!is.na(s$drv_death_dt)]))
    for (i in which(rel)) {
      expect_setequal(strsplit(s$drv_ae_medra_coded_terms[[i]], ", ", fixed = TRUE)[[1]],
                      unique(fatal$mdrpt_nsv[fatal$subjid == s$subjid[[i]]]))
    }
    expect_true(all(is.na(s$drv_ae_medra_coded_terms[!rel])), info = format(d))
  }
  st <- unlist(lapply(snaps_d, function(x) x$Raw_SUBJ$drv_premature_death_status))
  expect_true(all(c("Premature Death (1-30 days)", "Premature Death (31-90 days)", "Alive at 90 Days",
                    "Ongoing") %in% st))
  expect_true(any(unlist(lapply(snaps_d, function(x) !is.na(x$Raw_SUBJ$drv_treatment_related_death)))))
})

test_that("an adverse event is grade 5 exactly when it has resulted in death", {
  expect_gt(nrow(early_d), 0)
  for (ae in c(lapply(snaps_d, `[[`, "Raw_AE"), fatal_snaps_d)) {
    expect_identical(ae$aetoxgr == 5, ae$aesdth == "Yes")
    expect_identical(ae$aetoxgr == 5, ae$aeout == "Fatal")
  }
  # Before the end, the event is there as an ongoing grade 4; after, grade 5.
  for (i in seq_len(nrow(early_d))) {
    id <- early_d$event_id[[i]]
    grade <- vapply(fatal_snaps_d, function(ae) c(ae$aetoxgr[ae$event_id == id], NA_integer_)[[1]], integer(1))
    due <- fatal_dates_d >= early_d$entered_dt[[i]]
    expect_equal(grade[due], ifelse(fatal_dates_d[due] < early_d$ended_dt[[i]], 4, 5))
  }
})
