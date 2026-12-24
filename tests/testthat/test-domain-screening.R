# Screening (Raw_IE, Raw_Baseline) and protocol deviations (Raw_PD).

run <- ds_run()
subj <- ds_table(run, "raw_subj")
ie <- ds_table(run, "raw_ie")
bl <- ds_table(run, "raw_baseline")
pd <- ds_table(run, "raw_pd")
log <- ds_event_log(run)
crit <- ds_table(run, "ie_criteria")
enroll <- ds_table(run, "raw_enroll")
enrolled <- subj$subjid[subj$enrollyn == "Y"]
failed <- subj$subjid[subj$enrollyn == "N"]
# Screen failures for a failed eligibility criterion have no sfreas.
failed_ie <- enroll$subjid[enroll$enrollyn == "N" & is.na(enroll$sfreas)]
failed_other <- enroll$subjid[enroll$enrollyn == "N" & !is.na(enroll$sfreas)]

# TRUE where the row records a criterion not met.
ie_violation <- function(x) {
  (x$iecat == "Inclusion" & x$ieorres == "No") | (x$iecat == "Exclusion" & x$ieorres == "Yes")
}

event_dt_of <- function(x) log$event_dt[match(x$event_id, log$event_id)]

test_that("the default run makes sane row counts", {
  expect_equal(nrow(crit), 20)
  expect_equal(nrow(ie), nrow(subj) * nrow(crit))
  expect_equal(nrow(bl), nrow(subj))
  # About pd_rate (0.25) per 30 days for about 6.5 months per enrolled participant.
  expect_gt(nrow(pd), length(enrolled) * 0.8)
  expect_lt(nrow(pd), length(enrolled) * 3)
  expect_equal(sum(log$event_type == "ie"), nrow(ie))
  expect_equal(sum(log$event_type == "baseline"), nrow(bl))
  expect_equal(sum(log$event_type == "pd"), nrow(pd))
})

test_that("keys are unique and every row is its own logged event", {
  expect_equal(anyDuplicated(paste(ie$subjid, ie$ietestcd)), 0)
  expect_equal(anyDuplicated(bl$subjid), 0)
  for (x in list(ie, bl, pd)) {
    expect_equal(anyDuplicated(x$event_id), 0)
    expect_false(anyNA(x$event_id))
    expect_false(anyNA(x$entered_dt))
    expect_true(all(x$event_id %in% log$event_id))
    expect_true(all(x$entered_dt >= event_dt_of(x)))
  }
})

test_that("rows belong to the right participants and stay inside their time", {
  expect_setequal(unique(ie$subjid), subj$subjid)
  expect_setequal(bl$subjid, subj$subjid)
  expect_true(all(pd$subjectenrollmentnumber %in% enrolled))
  i <- match(ie$subjid, subj$subjid)
  screen_dt <- event_dt_of(ie)
  expect_true(all(screen_dt <= subj$end_dt[i]))
  j <- match(bl$subjid, subj$subjid)
  expect_true(all(bl$scan_dt <= subj$end_dt[j]))
  expect_true(all(bl$scan_dt >= event_dt_of(ie)[match(bl$subjid, ie$subjid)]))
  k <- match(pd$subjectenrollmentnumber, subj$subjid)
  pd_dt <- as.Date(pd$deviationdate)
  expect_true(all(pd_dt >= subj$enrolldt[k]))
  expect_true(all(pd_dt <= subj$end_dt[k]))
  expect_true(all(pd_dt <= as.Date("2024-12-31")))
})

test_that("criteria results match the enrollment decision", {
  n_bad <- tapply(ie_violation(ie), ie$subjid, sum)
  expect_gt(length(failed_ie), 0)
  expect_gt(length(failed_other), 0)
  expect_true(all(n_bad[failed_ie] >= 1))
  # A screen failure for another reason met every criterion.
  expect_true(all(n_bad[failed_other] == 0))
  expect_true(all(n_bad[enrolled] <= 1))
  # A small share of enrolled participants have one criterion not met.
  share <- mean(n_bad[enrolled] == 1)
  expect_gt(share, 0)
  expect_lt(share, 0.2)
  expect_true(all(ie$ieorres %in% c("Yes", "No")))
  expect_true(all(ie$iecat %in% c("Inclusion", "Exclusion")))
  expect_true(all(ie$tiver == "A1"))
  expect_true(all(grepl("^incl", ie$ietestcd) == (ie$iecat == "Inclusion")))
})

test_that("screen failure reasons follow the enrollment decision", {
  sfreas_values <- c(
    "Adverse event", "Investigator's discretion", "Lost to follow-up",
    "Other", "Outside of visit window", "Withdrew consent"
  )
  expect_setequal(enroll$subjid, subj$subjid)
  expect_equal(enroll$enrollyn, subj$enrollyn[match(enroll$subjid, subj$subjid)])
  expect_true(all(is.na(enroll$sfreas[enroll$enrollyn == "Y"])))
  expect_true(all(enroll$sfreas %in% c(NA, sfreas_values)))
  expect_setequal(c(failed_ie, failed_other), failed)
  # About half of the screen failures fail an eligibility criterion.
  share <- length(failed_ie) / length(failed)
  expect_gt(share, 0.2)
  expect_lt(share, 0.8)
})

test_that("deviations follow the declared lists, eligibility ones match a violation", {
  cats <- c(
    "Informed Consent", "Missing Data", "Study Procedures", "Inclusion Criteria",
    "Exclusion Criteria", "Stratification error"
  )
  expect_true(all(pd$crocategory %in% cats))
  expect_true(all(pd$deemedimportant %in% c("Yes", "No")))
  # description holds gsm.datasim's one value; the term is deviation_term.
  expect_true(all(pd$description == "Inclusion/Exclusion description"))
  expect_false(anyNA(pd$deviation_term))
  terms <- ds_table(run, "pd_terms")
  slot <- grepl("/pd:[0-9]+$", pd$event_id)
  expect_true(all(paste(pd$crocategory, pd$deviation_term)[slot] %in%
    paste(terms$category, terms$description)))
  elig <- pd[grepl("/pd:eligibility$", pd$event_id), ]
  expect_gt(nrow(elig), 0)
  expect_true(all(elig$deemedimportant == "Yes"))
  bad <- ie[ie_violation(ie) & ie$subjid %in% enrolled, ]
  expect_true(all(elig$subjectenrollmentnumber %in% bad$subjid))
  b <- bad[match(elig$subjectenrollmentnumber, bad$subjid), ]
  expect_equal(elig$crocategory, paste(b$iecat, "Criteria"))
  expect_true(all(mapply(grepl, paste0("criterion ", b$ietestcd, " "), elig$deviation_term, fixed = TRUE)))
  expect_equal(as.Date(elig$deviationdate), subj$enrolldt[match(elig$subjectenrollmentnumber, subj$subjid)])
})

test_that("stratification errors are dated the randomization day", {
  rand <- ds_table(run, "raw_randomization")
  st <- pd[pd$crocategory == "Stratification error", ]
  expect_gt(nrow(st), 0)
  expect_true(all(grepl("/pd:stratification$", st$event_id)))
  expect_true(all(pd$crocategory[grepl("/pd:stratification$", pd$event_id)] == "Stratification error"))
  expect_false(anyDuplicated(st$subjectenrollmentnumber) > 0)
  expect_true(all(st$subjectenrollmentnumber %in% rand$subjid))
  expect_equal(as.Date(st$deviationdate), rand$rgmn_dt[match(st$subjectenrollmentnumber, rand$subjid)])
  expect_true(all(st$entered_dt >= as.Date(st$deviationdate) + 7))
  expect_true(all(grepl("^Randomized in the wrong stratum", st$deviation_term)))
  # 0.4 * pd_rate (0.1) of enrolled participants.
  expect_lt(nrow(st), length(enrolled) * 0.3)
})

test_that("Raw_PD snapshots carry gsm.datasim's columns, not the term", {
  s <- ds_snapshot(run, "2026-12-31")$Raw_PD
  expect_equal(
    names(s),
    c(
      "studyid", "subjectenrollmentnumber", "deemedimportant", "crocategory", "description",
      "deviationdate", "event_id", "entered_dt"
    )
  )
  expect_equal(nrow(s), nrow(pd))
  expect_equal(unique(s$description), "Inclusion/Exclusion description")
})

test_that("zero rates turn the optional parts off", {
  r <- ds_run(list(pd_rate = 0, ie_violation_rate = 0))
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_pd")), 0)
  x <- ds_table(r, "raw_ie")
  s <- ds_table(r, "raw_subj")
  expect_false(any(ie_violation(x) & x$subjid %in% s$subjid[s$enrollyn == "Y"]))
})

test_that("screening runs over a fixture", {
  ev <- data.frame(
    event_id = c("p1", "p2"), subjid = c("S0001", "S0002"), study_id = "DS-X",
    event_dt = as.Date("2024-02-01"), screen_dt = as.Date("2024-02-01"),
    end_dt = as.Date(c("2024-08-01", "2024-02-10")), enrolled = c(TRUE, FALSE),
    enroll_dt = as.Date(c("2024-02-02", NA)),
    ie_failed_n = c(NA, 12L), site_lag_factor = 1
  )
  # A screen failure for another reason has no failed criterion.
  ev3 <- ev[2, ]
  ev3$event_id <- "p3"
  ev3$subjid <- "S0003"
  ev3$ie_failed_n <- NA_integer_
  ev <- rbind(ev, ev3)
  r <- ds_run_workflow("screening", ev, seed = 7)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_ie")
  expect_equal(nrow(x), 60)
  expect_false(any(ie_violation(x[x$subjid == "S0001", ])))
  expect_false(any(ie_violation(x[x$subjid == "S0003", ])))
  f <- x[x$subjid == "S0002", ]
  expect_equal(f$ieorres[f$ietestcd == "excl2"], "Yes")
  expect_true(all(x$entered_dt >= as.Date("2024-02-01")))
  b <- ds_table(r, "raw_baseline")
  expect_equal(nrow(b), 3)
  expect_true(all(b$scan_dt >= as.Date("2024-02-01") & b$scan_dt <= as.Date("2024-02-03")))
  # The scan comes no later than enrollment.
  expect_lte(b$scan_dt[b$subjid == "S0001"], as.Date("2024-02-02"))
  expect_setequal(ds_event_log(r)$event_type, c("screening", "ie", "baseline"))
})

test_that("deviations run over a fixture", {
  ev <- data.frame(
    event_id = c("p1", "p2"), subjid = c("S0001", "S0002"), study_id = "DS-X",
    event_dt = as.Date("2024-01-01"), enroll_dt = as.Date("2024-01-01"),
    end_dt = as.Date(c("2024-12-31", "2024-01-20")), ie_failed_n = c(NA, 2L),
    site_lag_factor = 1, lag_factor = 1, pd_factor = 1, pd_last_dt = as.Date("2024-12-31")
  )
  r <- ds_run_workflow("deviations", ev, params = list(pd_rate = 1), seed = 7)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_pd")
  # pd_rate 1 fills every slot: 12 for p1 (365 days), none for p2 (19 days).
  slot <- grepl("/pd:[0-9]+$", x$event_id)
  expect_equal(sum(slot & x$subjectenrollmentnumber == "S0001"), 12)
  expect_equal(sum(!slot & x$subjectenrollmentnumber == "S0002"), sum(x$subjectenrollmentnumber == "S0002"))
  expect_false(any(grepl("eligibility", x$event_id[x$subjectenrollmentnumber == "S0001"])))
  p2 <- x[grepl("/pd:eligibility$", x$event_id), ]
  expect_true(nrow(p2) <= 1)
  if (nrow(p2) == 1) {
    expect_equal(p2$subjectenrollmentnumber, "S0002")
    expect_equal(p2$crocategory, "Inclusion Criteria")
    expect_equal(as.Date(p2$deviationdate), as.Date("2024-01-01"))
  }
  # At most one stratification error each, on the randomization day.
  st <- x[grepl("/pd:stratification$", x$event_id), ]
  expect_false(anyDuplicated(st$subjectenrollmentnumber) > 0)
  expect_true(all(st$crocategory == "Stratification error"))
  expect_true(all(as.Date(st$deviationdate) == as.Date("2024-01-01")))
  expect_true(all(as.Date(x$deviationdate) <= as.Date("2024-12-31")))
  expect_true(all(x$entered_dt >= as.Date(x$deviationdate)))
})

ds_close(run)
