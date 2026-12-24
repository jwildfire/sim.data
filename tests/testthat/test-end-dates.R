# The last day on study (Raw_STUDCOMP study_end_dt) and the last day of
# treatment (Raw_SDRGCOMP treatment_end_dt), as a reader of a snapshot sees
# them: never after the snapshot date, and the same story as the deaths, the
# visits, the consent withdrawals and the participant table's day counts.
# Several seeds, and snapshots during enrollment, mid-study, on the study's
# last day and after it.

end_cases <- list(
  default = list(params = list(), seed = 1),
  seed2 = list(params = list(), seed = 2),
  # Many leave or die early, and some are still on study when it ends.
  leavers = list(params = list(n_participants = 300, n_sites = 12, months = 9, death_rate = 0.2,
                               dropout_rate = 0.3), seed = 3),
  # Shorter than the treatment course, and records entered late.
  short = list(params = list(months = 4, enroll_months = 2, entry_lag_mean = 8), seed = "s4"),
  # One arm loses three times as many as the other.
  by_arm = list(params = list(n_participants = 200, dropout_rate = 0.2), seed = 5, reference = list(
    arm_effects = data.frame(effect_arm = "Arm B", effect_on = "dropout", effect_times = 3)
  ))
)
end_dates <- as.Date(c("2024-03-31", "2024-06-30", "2024-09-30", "2024-12-31", "2025-06-30"))

ends <- lapply(end_cases, function(cs) {
  r <- ds_run(cs$params, seed = cs$seed, reference = cs$reference %||% list())
  on.exit(ds_close(r))
  list(subj = ds_table(r, "raw_subj"),
       studcomp = ds_table(r, "raw_studcomp"), sdrgcomp = ds_table(r, "raw_sdrgcomp"),
       death = ds_table(r, "raw_death"),
       last_day = seq(as.Date("2024-01-01"), by = paste(r$params$months, "months"), length.out = 2)[2] - 1,
       snaps = ds_snapshots(r, end_dates))
})

# Run `f(snapshot, date, study, label)` on every snapshot of every study.
each_snapshot <- function(f) {
  for (nm in names(ends)) {
    for (d in names(ends[[nm]]$snaps)) f(ends[[nm]]$snaps[[d]], as.Date(d), ends[[nm]], paste(nm, d))
  }
}
at <- function(x, id, col) x[[col]][match(id, x$subjid)]

test_that("both end dates are in every snapshot, as dates, after the other raw columns", {
  each_snapshot(function(s, d, w, label) {
    expect_identical(names(s$Raw_STUDCOMP), c("studyid", "compyn", "compreas", "mincreated_dts", "subjid",
                                              "invid", "study_end_dt", "event_id", "entered_dt"), info = label)
    expect_identical(names(s$Raw_SDRGCOMP), c("studyid", "subjid", "sdrgyn", "phase", "mincreated_dts",
                                              "treatment_end_dt", "event_id", "entered_dt"), info = label)
    for (x in list(s$Raw_STUDCOMP$study_end_dt, s$Raw_SDRGCOMP$treatment_end_dt)) {
      expect_s3_class(x, "Date")
      expect_false(anyNA(x), info = label)
    }
  })
})

test_that("no end date is after the snapshot date or after the day it was entered", {
  each_snapshot(function(s, d, w, label) {
    expect_true(all(s$Raw_STUDCOMP$study_end_dt <= d), info = label)
    expect_true(all(s$Raw_SDRGCOMP$treatment_end_dt <= d), info = label)
    expect_true(all(s$Raw_STUDCOMP$study_end_dt <= s$Raw_STUDCOMP$entered_dt), info = label)
    expect_true(all(s$Raw_SDRGCOMP$treatment_end_dt <= s$Raw_SDRGCOMP$entered_dt), info = label)
  })
})

test_that("a participant has an end date once they have left, and it does not change", {
  open <- 0
  each_snapshot(function(s, d, w, label) {
    # Still on study, or on treatment, on the day: no row yet.
    on_study <- w$subj$subjid[w$subj$enrollyn == "Y" & w$subj$end_dt > d]
    expect_false(any(on_study %in% s$Raw_STUDCOMP$subjid), info = label)
    on_treatment <- w$sdrgcomp$subjid[w$sdrgcomp$treatment_end_dt > d]
    expect_false(any(on_treatment %in% s$Raw_SDRGCOMP$subjid), info = label)
    open <<- open + length(on_study)
    # Everyone whose record is in, with the same date as in the whole study.
    expect_setequal(s$Raw_STUDCOMP$subjid, w$studcomp$subjid[w$studcomp$entered_dt <= d])
    expect_equal(s$Raw_STUDCOMP$study_end_dt, at(w$studcomp, s$Raw_STUDCOMP$subjid, "study_end_dt"), info = label)
    expect_setequal(s$Raw_SDRGCOMP$subjid, w$sdrgcomp$subjid[w$sdrgcomp$entered_dt <= d])
    expect_equal(s$Raw_SDRGCOMP$treatment_end_dt,
                 at(w$sdrgcomp, s$Raw_SDRGCOMP$subjid, "treatment_end_dt"), info = label)
  })
  expect_gt(open, 0)
  for (nm in names(ends)) {
    w <- ends[[nm]]
    # In the end every enrolled participant has left, no later than the study:
    # exactly one end of study record each, and one end of treatment record for
    # each who was dosed, those who died included.
    expect_identical(sort(w$studcomp$subjid), sort(w$subj$subjid[w$subj$enrollyn == "Y"]), info = nm)
    expect_identical(sort(w$sdrgcomp$subjid), sort(w$subj$subjid[!is.na(w$subj$firstdosedate)]), info = nm)
    expect_equal(sum(w$death$subjid %in% w$studcomp$subjid), nrow(w$death), info = nm)
    expect_true(all(w$studcomp$study_end_dt <= w$last_day), info = nm)
    closed <- w$studcomp$compreas == "Study Terminated by Sponsor"
    expect_true(all(w$studcomp$study_end_dt[closed] == w$last_day), info = nm)
  }
})

test_that("the end dates agree with deaths, consent withdrawals and visits", {
  n <- c(death = 0, withdrawn = 0, completed = 0, closed = 0, early = 0, eot = 0)
  each_snapshot(function(s, d, w, label) {
    sc <- s$Raw_STUDCOMP
    dr <- s$Raw_SDRGCOMP
    expect_equal(s$Raw_Death$death_dt, at(sc, s$Raw_Death$subjid, "study_end_dt"), info = label)
    expect_equal(s$Raw_Consents$cons_dt, at(sc, s$Raw_Consents$subjid, "study_end_dt"), info = label)
    v <- s$Raw_VISIT
    v$visit_dt <- as.Date(v$visit_dt)
    # No visit after the last day on study.
    last <- at(sc, v$subjid, "study_end_dt")
    expect_true(all(is.na(last) | v$visit_dt <= last), info = label)
    # The End of Treatment visit is on the last day of treatment; only the
    # Follow-up visit comes after it.
    end <- at(dr, v$subjid, "treatment_end_dt")
    eot <- v$foldername == "End of Treatment"
    expect_equal(v$visit_dt[eot & !is.na(end)], end[eot & !is.na(end)], info = label)
    expect_true(all(is.na(end) | v$foldername == "Follow-up" | v$visit_dt <= end), info = label)
    # Treatment ends by the last day on study, and on it when it stopped early.
    end <- at(sc, dr$subjid, "study_end_dt")
    expect_true(all(is.na(end) | dr$treatment_end_dt <= end), info = label)
    early <- dr$sdrgyn == "N" & !is.na(end)
    expect_equal(dr$treatment_end_dt[early], end[early], info = label)
    # gsm.datasim's own date column holds the same day.
    expect_equal(dr$treatment_end_dt, dr$phase, info = label)
    n <<- n + c(nrow(s$Raw_Death), nrow(s$Raw_Consents), sum(sc$compyn == "Y"),
                sum(sc$compreas == "Study Terminated by Sponsor"), sum(early), sum(eot))
  })
  expect_true(all(n > 0))
})

test_that("the participant table counts its days to the same dates", {
  each_snapshot(function(s, d, w, label) {
    y <- s$Raw_SUBJ[s$Raw_SUBJ$enrollyn == "Y", ]
    end <- at(s$Raw_STUDCOMP, y$subjid, "study_end_dt")
    to <- end
    to[is.na(end)] <- d
    expect_equal(y$timeonstudy, as.integer(to - y$enrolldt), info = label)
    left <- !is.na(end)
    expect_equal(y$drv_time_on_study[left], as.integer(end - y$enrolldt)[left] + 1L, info = label)
    y <- y[!is.na(y$firstdosedate), ]
    end <- at(s$Raw_SDRGCOMP, y$subjid, "treatment_end_dt")
    to <- end
    to[is.na(end)] <- d
    expect_equal(y$timeontreatment, as.integer(to - y$firstdosedate), info = label)
    stopped <- at(s$Raw_SDRGCOMP, y$subjid, "sdrgyn") %in% "N"
    expect_equal(y$drv_treatment_discontinuation_dt[stopped], end[stopped], info = label)
    expect_true(all(is.na(y$drv_treatment_discontinuation_dt[!stopped])), info = label)
  })
})
