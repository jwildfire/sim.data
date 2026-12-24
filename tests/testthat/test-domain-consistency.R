# Clinical consistency across domains: rules a reader of the data would
# expect to hold, checked on one larger study (it has deaths, nonstarters,
# early leavers and participants still on study at the end).

run <- ds_run(list(n_participants = 300, n_sites = 20), seed = 7)
tb <- function(t) ds_table(run, t)
subj <- tb("raw_subj")
ae <- tb("raw_ae")
cm <- tb("raw_conmeds")
pd <- tb("raw_pd")
vs <- tb("raw_vs")
lb <- tb("raw_lb")
rs <- tb("raw_overallresponse")
death <- tb("raw_death")
studcomp <- tb("raw_studcomp")
lab_tests <- DBI::dbGetQuery(run$con, "SELECT * FROM lab_tests")
last_day <- function(id) subj$end_dt[match(id, subj$subjid)]

test_that("adverse events are fatal only for a death they caused, and none outlasts the participant", {
  expect_true(all(ae$aetoxgr %in% 1:5))
  expect_true(all(ae$aeser[ae$aetoxgr >= 4] == "Y"))
  # Grade 5 belongs only to a death whose cause is an adverse event: one per
  # such death, serious, ending on the day of death.
  by_ae <- death$subjid[death$deathcls == "Adverse Event"]
  expect_gt(length(by_ae), 0)
  g5 <- ae[ae$aetoxgr == 5, ]
  expect_setequal(g5$subjid, by_ae)
  expect_equal(anyDuplicated(g5$subjid), 0)
  expect_equal(g5$aeen_dt, death$death_dt[match(g5$subjid, death$subjid)])
  expect_false(anyNA(ae$aeen_dt))
  expect_true(all(ae$aest_dt <= ae$aeen_dt))
  expect_true(all(ae$aeen_dt <= last_day(ae$subjid)))
  # An event still open at the end (no ended_dt) is ongoing, and its end date
  # is the last day it was observed: the participant's last day.
  open <- is.na(ae$ended_dt)
  expect_gt(sum(open), 0)
  expect_true(all(ae$aeongo[open] == "Y"))
  expect_true(all(ae$aeongo[!open] == "N"))
  expect_equal(ae$aeen_dt[open], last_day(ae$subjid[open]))
  expect_equal(ae$aeen_dt[!open], ae$ended_dt[!open])
  # A participant who died has no ongoing event.
  expect_gt(nrow(death), 0)
  expect_false(any(ae$aeongo[ae$subjid %in% death$subjid] == "Y"))
  expect_true(all(cm$cmen_dt <= last_day(cm$subjid), na.rm = TRUE))
})

test_that("adverse event outcome, death, relatedness and late flag follow the event", {
  ongoing <- c("Recovering/Resolving", "Not Recovered/Not Resolved")
  resolved <- c("Recovered/Resolved", "Recovered/Resolved with Sequelae")
  fatal <- ae$aetoxgr == 5
  open <- is.na(ae$ended_dt)
  by_death <- !fatal & !open & ae$subjid %in% death$subjid &
    ae$ended_dt == death$death_dt[match(ae$subjid, death$subjid)]
  expect_true(all(ae$aeout[fatal] == "Fatal"))
  expect_true(all(ae$aeout[!fatal] != "Fatal"))
  expect_true(all(ae$aeout[open] %in% ongoing))
  expect_true(all(ae$aeout[!fatal & !open & !by_death] %in% resolved))
  expect_true(all(ae$aeout[by_death] %in% c("Not Recovered/Not Resolved", resolved)))
  expect_setequal(unique(ae$aeout), c("Fatal", ongoing, resolved))
  expect_equal(ae$aesdth, ifelse(ae$aeout == "Fatal", "Yes", "No"))
  expect_equal(ae$aereldrv, ifelse(ae$aerel == "Y", "Yes", "No"))
  ser <- ae$aeser == "Y"
  lag <- as.integer(as.Date(ae$mincreated_dts) - ae$aest_dt)
  expect_true(all(is.na(ae$drv_sae_late_flag[!ser])))
  expect_equal(ae$drv_sae_late_flag[ser], ifelse(lag[ser] > 1, "Y", "N"))
  expect_setequal(unique(ae$drv_sae_late_flag[ser]), c("N", "Y"))
  # Serious events are entered within 5 days, mostly within a day; the late
  # ones come from a minority of sites, so some sites report none late.
  expect_true(all(lag[ser] >= 0 & lag[ser] <= 5))
  late <- ae$drv_sae_late_flag[ser] == "Y"
  expect_gt(mean(late), 0.05)
  expect_lt(mean(late), 0.35)
  late_by_site <- tapply(late, subj$invid[match(ae$subjid[ser], subj$subjid)], any)
  expect_gt(sum(!late_by_site), 0)
  expect_gt(sum(late_by_site), 0)
})

test_that("a snapshot shows an open adverse event as ongoing, observed to its date", {
  d <- as.Date("2024-09-30")
  s <- ds_snapshot(run, d)$Raw_AE
  a <- ae[match(s$event_id, ae$event_id), ]
  open <- is.na(a$ended_dt) | a$ended_dt > d
  expect_gt(sum(open & !is.na(a$ended_dt)), 0)
  expect_false(anyNA(s$aeen_dt))
  expect_equal(s$aeongo == "Y", open)
  expect_equal(s$aeen_dt, pmin(a$aeen_dt, d))
  expect_true(all(s$aest_dt <= s$aeen_dt))
  expect_true(all(s$aeout[open] %in% c("Recovering/Resolving", "Not Recovered/Not Resolved")))
  expect_equal(s$aeout[!open], a$aeout[!open])
  expect_equal(s$aesdth, ifelse(s$aeout == "Fatal", "Yes", "No"))
  # Every row of the full run is in the last snapshot with the run's values.
  l <- ds_snapshot(run, "2026-12-31")$Raw_AE
  a <- ae[match(l$event_id, ae$event_id), ]
  expect_equal(nrow(l), nrow(ae))
  for (cn in c("aeongo", "aeout", "aesdth", "aeen_dt")) expect_equal(l[[cn]], a[[cn]], info = cn)
})

test_that("random deviations never use the eligibility categories", {
  elig <- pd$crocategory %in% c("Inclusion Criteria", "Exclusion Criteria")
  expect_true(all(grepl("/pd:eligibility$", pd$event_id[elig])))
  terms <- DBI::dbGetQuery(run$con, "SELECT DISTINCT category FROM pd_terms")$category
  expect_setequal(terms, c("Informed Consent", "Missing Data", "Study Procedures"))
})

test_that("no row of a participant is visible before the participant's record", {
  dates <- as.Date(c("2024-01-20", "2024-02-15", "2024-04-07", "2024-06-28"))
  for (d in dates) {
    s <- ds_snapshot(run, d)
    ids <- s$Raw_SUBJ$subjid
    for (dom in c("Raw_IE", "Raw_Baseline", "Raw_VISIT", "Raw_LB", "Raw_VS", "Raw_ENROLL", "Raw_AE")) {
      expect_true(all(s[[dom]]$subjid %in% ids), info = paste(d, dom))
    }
    nsv <- s$Raw_SUBJ$subject_nsv
    expect_true(all(s$Raw_DATAENT$subjectname %in% nsv), info = paste(d, "Raw_DATAENT"))
    # Randomization only with its enrollment record.
    expect_true(all(s$Raw_Randomization$subjid %in% s$Raw_ENROLL$subjid), info = paste(d, "rand"))
    # Before enrollment the participant shows as not enrolled.
    y <- s$Raw_SUBJ$enrollyn == "Y"
    expect_true(all(s$Raw_SUBJ$enrolldt[y] <= d), info = d)
    expect_true(all(is.na(s$Raw_SUBJ$enrolldt[!y])), info = d)
  }
})

test_that("visit tables are entered no earlier than the visit record", {
  v <- tb("raw_visit")
  vkey <- paste(v$subjid, v$foldername)
  ventered <- function(subjid, folder) v$entered_dt[match(paste(subjid, folder), vkey)]
  expect_true(all(lb$entered_dt >= ventered(lb$subjid, lb$visnam)))
  expect_true(all(vs$entered_dt >= ventered(vs$subjid, vs$foldername)))
  pk <- tb("raw_pk")
  expect_true(all(pk$entered_dt >= ventered(pk$subjid, pk$foldername)))
  expect_true(all(rs$entered_dt >= ventered(rs$subjid, rs$foldername)))
})

test_that("site and study status follow the dates", {
  # A site with no status on file is blank in every snapshot; every other
  # site is Active up to the study end and Closed after it.
  blank <- tb("raw_site")$pi_number[tb("raw_site")$site_status == ""]
  early <- ds_snapshot(run, "2024-03-01")
  on_file <- !early$Raw_SITE$pi_number %in% blank
  expect_true(all(early$Raw_SITE$site_status[on_file] == "Active"))
  expect_true(all(early$Raw_SITE$site_status[!on_file] == ""))
  expect_equal(early$Raw_STUDY$status, "Active")
  after_end <- ds_snapshot(run, "2025-01-15")
  on_file <- !after_end$Raw_SITE$pi_number %in% blank
  expect_true(all(after_end$Raw_SITE$site_status[on_file] == "Closed"))
  expect_true(all(after_end$Raw_SITE$site_status[!on_file] == ""))
  expect_equal(after_end$Raw_STUDY$status, "Active")
  after_lock <- ds_snapshot(run, "2025-02-15")
  expect_equal(after_lock$Raw_STUDY$status, "Closed")
})

test_that("study metadata matches the study", {
  st <- tb("raw_study")
  expect_equal(st$num_plan_subj, 225L)
  expect_equal(st$therapeutic_area, "Oncology")
  expect_true(st$protocol_indication %in% c("Non-Small Cell Lung Cancer", "Breast Cancer", "Colorectal Cancer"))
})

test_that("the study record holds the study facts it is given, and nothing else changes", {
  facts <- list(
    phase = "P2", therapeutic_area = "Neurology", indication = "Alzheimer's disease; mild",
    study_title = "A <b>title</b> with \"quotes\"", product = "Product -- X", n_planned = 300
  )
  small <- list(n_participants = 12, n_sites = 2)
  a <- ds_run(small, seed = 5)
  b <- ds_run(c(small, facts), seed = 5)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  st <- ds_table(b, "raw_study")
  expect_identical(st$phase, facts$phase)
  expect_identical(st$therapeutic_area, facts$therapeutic_area)
  expect_identical(st$protocol_indication, facts$indication)
  expect_identical(st$protocol_title, facts$study_title)
  expect_identical(st$product, facts$product)
  expect_identical(st$num_plan_subj, 300L)
  for (t in setdiff(names(a$workflows$tables), "raw_study")) expect_identical(ds_table(a, t), ds_table(b, t), info = t)
})

test_that("progression is final and a death from disease follows a progression", {
  o <- rs[order(rs$subjid, rs$rs_dt), ]
  after_pd <- ave(o$ovrlresp == "PD", o$subjid, FUN = function(x) c(FALSE, cumsum(x)[-length(x)] > 0))
  expect_gt(sum(o$ovrlresp == "PD"), 0)
  expect_true(all(o$ovrlresp[as.logical(after_pd)] == "PD"))
  disease <- death$deathcls %in% c("Progressive Disease", "Disease Recurrence")
  had_pd <- vapply(seq_len(nrow(death)), function(i) {
    any(rs$subjid == death$subjid[i] & rs$ovrlresp == "PD" & as.Date(rs$rs_dt) <= death$death_dt[i])
  }, logical(1))
  expect_true(all(had_pd[disease]))
})

test_that("vital signs and lab results stay within plausible limits", {
  d <- vs[vs$vsperf_std == "Y", ]
  expect_true(all(d$diabp < d$sysbp))
  expect_true(all(d$sysbp >= 85 & d$sysbp <= 200))
  expect_true(all(d$pulse >= 45 & d$pulse <= 150))
  expect_true(all(d$resp >= 10 & d$resp <= 30))
  i <- match(lb$lbtstnam, lab_tests$lbtstnam)
  expect_true(all(lb$rptresn >= lab_tests$lb_min[i] - 1e-9))
  expect_true(all(lb$rptresn <= lab_tests$lb_max[i] + 1e-9))
  expect_lte(max(lb$rptresn[lb$lbtstnam == "Potassium"]), 8)
  expect_true(all(lab_tests$lb_min < lab_tests$lb_lo & lab_tests$lb_max > lab_tests$lb_hi))
})

ds_close(run)
