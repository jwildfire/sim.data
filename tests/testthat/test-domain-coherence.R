# How the domains hold together for a reader of the data: time on treatment,
# deaths and their fatal adverse events, the Screening visit, snapshot end
# dates, related lab results, the order rows are entered in, and values that
# depend on the participant. Checked on the default study, a larger study
# (seed 7) and a study shorter than the treatment course.

coherence_cases <- list(
  default = list(params = list(), seed = 1),
  larger = list(params = list(n_participants = 300), seed = 7),
  short = list(params = list(months = 3, enroll_months = 1), seed = 1)
)

coherence <- lapply(coherence_cases, function(cs) {
  r <- ds_run(cs$params, seed = cs$seed)
  tabs <- names(r$workflows$tables)
  out <- lapply(setNames(tabs, tabs), function(t) ds_table(r, t))
  out$.run <- r
  out
})

month_ends <- as.Date(c("2024-01-31", "2024-03-31", "2024-06-30", "2024-09-30", "2024-12-31", "2025-03-31"))

test_that("time on treatment runs to the end of treatment record", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    m <- merge(w$raw_subj, w$raw_sdrgcomp, by = "subjid")
    expect_equal(nrow(m), sum(!is.na(w$raw_subj$firstdosedate)), info = nm)
    expect_equal(m$timeontreatment, as.integer(m$treatment_end_dt - m$firstdosedate), info = nm)
    s <- ds_snapshot(w$.run, "2030-01-01")$Raw_SUBJ
    m <- merge(s, w$raw_sdrgcomp, by = "subjid")
    expect_equal(m$timeontreatment, as.integer(m$treatment_end_dt - m$firstdosedate), info = nm)
  }
})

test_that("a snapshot counts time on study and treatment to its date until the end records are in", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    for (d in as.list(month_ends)) {
      s <- ds_snapshot(w$.run, d)
      sub <- s$Raw_SUBJ[!is.na(s$Raw_SUBJ$enrolldt), ]
      closed <- sub$subjid %in% s$Raw_STUDCOMP$subjid
      end <- w$raw_subj$end_dt[match(sub$subjid, w$raw_subj$subjid)]
      expect_equal(sub$timeonstudy[!closed], as.integer(d - sub$enrolldt[!closed]), info = paste(nm, d))
      expect_equal(sub$timeonstudy[closed], as.integer(pmin(d, end[closed]) - sub$enrolldt[closed]),
                   info = paste(nm, d))
      dosed <- sub[!is.na(sub$firstdosedate), ]
      stopped <- dosed$subjid %in% s$Raw_SDRGCOMP$subjid
      expect_equal(dosed$timeontreatment[!stopped], as.integer(d - dosed$firstdosedate[!stopped]),
                   info = paste(nm, d))
    }
  }
})

test_that("a death caused by an adverse event has its fatal adverse event, and no other death does", {
  n_by_ae <- 0
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    death <- w$raw_death
    by_ae <- death$subjid[death$deathcls == "Adverse Event"]
    n_by_ae <- n_by_ae + length(by_ae)
    g5 <- w$raw_ae[w$raw_ae$aetoxgr == 5, ]
    expect_setequal(g5$subjid, by_ae)
    expect_equal(anyDuplicated(g5$subjid), 0, info = nm)
    i <- match(g5$subjid, death$subjid)
    expect_equal(g5$aeen_dt, death$death_dt[i], info = nm)
    expect_true(all(g5$aeser == "Y"), info = nm)
    expect_true(all(g5$aest_dt <= g5$aeen_dt), info = nm)
    # The fatal event's form is entered like any other adverse event form.
    expect_equal(sum(w$raw_dataent$form_domain == "AE"), nrow(w$raw_ae), info = nm)
  }
  expect_gt(n_by_ae, 0)
})

test_that("the default study has a death, and death_rate sets how many", {
  expect_gt(nrow(coherence$default$raw_death), 0)
  expect_true("death_rate" %in% ds_params()$name)
  r <- ds_run(list(death_rate = 0), seed = 1)
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_death")), 0)
  expect_false(any(ds_table(r, "raw_studcomp")$compreas == "Death"))
})

test_that("every screened participant has the Screening visit with its forms", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    scr <- w$raw_visit[w$raw_visit$foldername == "Screening", ]
    expect_setequal(scr$subjid, w$raw_subj$subjid)
    expect_equal(as.Date(scr$visit_dt), as.Date(w$raw_subj$mincreated_dts[match(scr$subjid, w$raw_subj$subjid)]))
    for (f in c("VISIT", "DM", "IE", "VS", "LB")) {
      got <- w$raw_dataent$subjectname[w$raw_dataent$visnam == "Screening" & w$raw_dataent$form_domain == f]
      expect_setequal(got, w$raw_subj$subject_nsv)
    }
    expect_setequal(w$raw_vs$subjid[w$raw_vs$foldername == "Screening"], w$raw_subj$subjid)
    expect_setequal(w$raw_lb$subjid[w$raw_lb$visnam == "Screening"], w$raw_subj$subjid)
  }
})

test_that("a snapshot shows no medication end date after its date", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    for (d in as.list(month_ends)) {
      cm <- ds_snapshot(w$.run, d)$Raw_ConMeds
      expect_false(any(cm$cmen_dt > d, na.rm = TRUE), info = paste(nm, d))
    }
    # After the study every end date is back.
    cm <- ds_snapshot(w$.run, "2030-01-01")$Raw_ConMeds
    expect_equal(sum(!is.na(cm$cmen_dt)), sum(!is.na(w$raw_conmeds$cmen_dt)), info = nm)
  }
})

test_that("related lab results of one sample agree", {
  for (nm in names(coherence)) {
    lb <- coherence[[nm]]$raw_lb
    wide <- function(test) {
      x <- lb[lb$lbtstnam == test, ]
      setNames(x$rptresn, paste(x$subjid, x$visnam))
    }
    wbc <- wide("Leukocytes")
    k <- names(wbc)
    expect_true(all(wide("Neutrophils")[k] + wide("Lymphocytes")[k] < wbc), info = nm)
    hgb <- wide("Hemoglobin")
    expect_gt(cor(hgb, wide("Hematocrit")[names(hgb)]), 0.9)
    expect_gt(cor(hgb, wide("Erythrocytes")[names(hgb)]), 0.9)
    hct <- wide("Hematocrit")[names(hgb)]
    expect_true(all(abs(hct / hgb - 2.975) < 0.2), info = nm)
  }
})

test_that("end-of-study rows are entered after the rows they follow", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    sc <- w$raw_studcomp
    at <- function(x) sc$entered_dt[match(x$subjid, sc$subjid)]
    expect_true(all(w$raw_consents$entered_dt >= at(w$raw_consents)), info = nm)
    expect_true(all(w$raw_death$entered_dt >= at(w$raw_death)), info = nm)
    sd <- w$raw_sdrgcomp
    i <- match(sc$subjid, sd$subjid)
    expect_true(all(sc$entered_dt >= sd$entered_dt[i], na.rm = TRUE), info = nm)
    expect_equal(as.Date(sc$mincreated_dts), sc$entered_dt, info = nm)
  }
})

test_that("the baseline scan comes no later than enrollment", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    s <- w$raw_subj
    b <- w$raw_baseline
    e <- s$enrolldt[match(b$subjid, s$subjid)]
    expect_true(all(b$scan_dt <= e, na.rm = TRUE), info = nm)
  }
})

test_that("nonstarters leave within 28 days of enrollment", {
  r <- ds_run(list(n_participants = 1000, n_sites = 20), seed = 3)
  on.exit(ds_close(r))
  s <- ds_table(r, "raw_subj")
  ns <- s[s$enrollyn == "Y" & is.na(s$firstdosedate), ]
  expect_gt(nrow(ns), 20)
  expect_true(all(ns$end_dt - ns$enrolldt <= 28))
  expect_true(all(ns$end_dt - ns$enrolldt >= 1))
})

test_that("an adverse event before the first dose is not related to study drug", {
  for (nm in names(coherence)) {
    w <- coherence[[nm]]
    fd <- w$raw_subj$firstdosedate[match(w$raw_ae$subjid, w$raw_subj$subjid)]
    pre <- is.na(fd) | w$raw_ae$aest_dt < fd
    expect_true(all(w$raw_ae$aerel[pre] == "N"), info = nm)
  }
  # The larger study has adverse events of participants never dosed.
  w <- coherence$larger
  expect_gt(sum(is.na(w$raw_subj$firstdosedate[match(w$raw_ae$subjid, w$raw_subj$subjid)])), 0)
})

test_that("age, race and medications fit the participant", {
  w <- coherence$larger
  s <- w$raw_subj
  expect_true(all(s$agerep >= 18 & s$agerep <= 85))
  expect_gt(mean(s$agerep), 55)
  expect_lt(mean(s$agerep), 70)
  jp <- s$race[s$country == "Japan"]
  expect_gt(length(jp), 10)
  expect_gt(mean(jp == "Asian"), 0.9)
  terms <- DBI::dbGetQuery(w$.run$con, "SELECT * FROM ae_terms")
  cm <- w$raw_conmeds
  i <- match(cm$cmindc, terms$term)
  expect_false(anyNA(i))
  expect_true(all(cm$cmtrt == terms$cm1[i] | cm$cmtrt == terms$cm2[i]))
})

test_that("an enrollment period longer than the study ends with the study", {
  r <- ds_run(list(months = 2, screen_fail_rate = 0.9), seed = 1)
  on.exit(ds_close(r))
  log <- ds_event_log(r)
  end <- as.Date("2024-02-29")
  care <- c("site", "participant", "enrollment", "randomization", "visit", "ae", "pd", "lab")
  expect_true(all(log$event_dt[log$event_type %in% care] <= end))
  expect_true(all(ds_table(r, "raw_subj")$end_dt <= end))
})

for (w in coherence) ds_close(w$.run)
