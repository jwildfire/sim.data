# Scheduled visits and what is collected at them: Raw_VISIT, Raw_LB, Raw_VS,
# Raw_PK, Raw_OverallResponse and the visit forms of Raw_DATAENT.

run <- ds_run()
tb <- function(t) ds_table(run, t)
subj <- tb("raw_subj")
visit <- tb("raw_visit")
# visit_dt is text YYYY-MM-DD, as gsm.datasim writes it; compared as a date below.
test_that("visit_dt is text YYYY-MM-DD", {
  expect_true(is.character(visit$visit_dt))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", visit$visit_dt)))
  expect_false(anyNA(as.Date(visit$visit_dt)))
})
visit$visit_dt <- as.Date(visit$visit_dt)
lb <- tb("raw_lb")
vs <- tb("raw_vs")
pk <- tb("raw_pk")
rs <- tb("raw_overallresponse")
dataent <- tb("raw_dataent")
log <- ds_event_log(run)
plan <- DBI::dbGetQuery(run$con, "SELECT * FROM visit_plan ORDER BY visit_n")
forms <- DBI::dbGetQuery(run$con, "SELECT * FROM visit_forms")
lab_tests <- DBI::dbGetQuery(run$con, "SELECT * FROM lab_tests")
pk_samples <- DBI::dbGetQuery(run$con, "SELECT * FROM pk_samples")
dosed <- subj[!is.na(subj$firstdosedate), ]
undosed <- subj$subjid[is.na(subj$firstdosedate)]
study_end <- as.Date("2024-12-31")

# The visit event a row belongs to (visit rows, vital signs and responses
# share the visit's id; labs, samples and entries are its descendants).
visit_of <- function(id) sub("^(.*/visit:[0-9]+).*$", "\\1", id)
forms_of <- function(v, form) v %in% forms$form_visit[forms$form == form]

test_that("visit tables have sane row counts in the default run", {
  n_dosed <- nrow(dosed)
  expect_gt(n_dosed, 40)
  # Every dosed participant has at least screening and VISIT 1, at most 8;
  # every other screened participant has the Screening visit only.
  expect_gt(length(undosed), 0)
  expect_gte(nrow(visit), 2 * n_dosed + length(undosed))
  expect_lte(nrow(visit), nrow(plan) * n_dosed + length(undosed))
  expect_equal(nrow(vs), nrow(visit))
  lab_visits <- sum(forms_of(visit$foldername, "LB"))
  expect_equal(nrow(lb), lab_visits * nrow(lab_tests))
  expect_gt(nrow(lb), 5000)
  expect_lt(nrow(lb), 40000)
  # A sample is taken when its day of the cycle is on or before the
  # participant's last day and the study's end.
  pv <- merge(visit, pk_samples, by.x = "foldername", by.y = "pk_visit")
  pend <- pmin(subj$end_dt[match(pv$subjid, subj$subjid)], study_end)
  expect_equal(nrow(pk), sum(pv$visit_dt + (pv$pk_day - 1L) <= pend))
  expect_gt(nrow(pk), 0)
  expect_equal(nrow(rs), sum(forms_of(visit$foldername, "RS")))
  per_visit <- table(forms$form_visit)
  expect_equal(sum(dataent$form_domain != "AE"), sum(per_visit[visit$foldername]))
  expect_equal(sum(log$event_type == "visit"), nrow(visit))
  expect_equal(sum(log$event_type == "lab"), nrow(lb))
})

test_that("visit keys are unique", {
  expect_equal(anyDuplicated(paste(visit$subjid, visit$foldername)), 0)
  expect_equal(anyDuplicated(paste(lb$subjid, lb$visnam, lb$lbtstnam)), 0)
  expect_equal(anyDuplicated(paste(vs$subjid, vs$foldername)), 0)
  expect_equal(anyDuplicated(paste(pk$subjid, pk$foldername, pk$pktpt, pk$pk_time)), 0)
  expect_equal(anyDuplicated(paste(rs$subjid, rs$foldername)), 0)
  de <- dataent[dataent$form_domain != "AE", ]
  expect_equal(anyDuplicated(paste(de$subjectname, de$visnam, de$form_domain)), 0)
  for (x in list(visit, lb, vs, pk, rs)) expect_equal(anyDuplicated(x$event_id), 0)
})

test_that("every visit row has an event and is entered on or after it", {
  for (x in list(visit = visit, lb = lb, vs = vs, pk = pk, rs = rs)) {
    expect_false(anyNA(x$event_id))
    expect_false(anyNA(x$entered_dt))
    expect_true(all(x$event_id %in% log$event_id))
    dt <- log$event_dt[match(x$event_id, log$event_id)]
    expect_true(all(x$entered_dt >= dt))
  }
  # Visit-level rows share the visit's event and its date.
  expect_true(all(vs$event_id %in% visit$event_id))
  expect_true(all(rs$event_id %in% visit$event_id))
  expect_true(all(visit_of(lb$event_id) %in% visit$event_id))
  expect_true(all(visit_of(pk$event_id) %in% visit$event_id))
  i <- match(vs$event_id, visit$event_id)
  expect_equal(vs$vs_dt, visit$visit_dt[i])
  expect_equal(vs$foldername, visit$foldername[i])
  i <- match(visit_of(lb$event_id), visit$event_id)
  expect_equal(lb$lb_dt, visit$visit_dt[i])
  expect_equal(lb$visnam, visit$foldername[i])
  # A sample is dated its day of the cycle, day 1 being the visit's day,
  # never after the participant's last day; pkdat is text YYYY-MM-DD.
  i <- match(visit_of(pk$event_id), visit$event_id)
  expect_true(is.character(pk$pkdat))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", pk$pkdat)))
  pk_day <- pk_samples$pk_day[match(sub("^.*/pk:", "", pk$event_id), pk_samples$pk_n)]
  expect_equal(as.Date(pk$pkdat), visit$visit_dt[i] + (pk_day - 1L))
  expect_equal(pk$foldername, visit$foldername[i])
  expect_true(all(as.Date(pk$pkdat) <= subj$end_dt[match(pk$subjid, subj$subjid)]))
  expect_true(all(as.Date(pk$pkdat) <= study_end))
  # A response is dated its visit's day; rs_dt is text YYYY-MM-DD.
  i <- match(rs$event_id, visit$event_id)
  expect_true(is.character(rs$rs_dt))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", rs$rs_dt)))
  expect_equal(as.Date(rs$rs_dt), visit$visit_dt[i])
})

test_that("every screened participant has the Screening visit; later visits are for dosed participants", {
  after <- list(
    visit$subjid[visit$foldername != "Screening"], lb$subjid[lb$visnam != "Screening"],
    vs$subjid[vs$foldername != "Screening"], pk$subjid, rs$subjid
  )
  for (x in after) expect_true(all(x %in% dosed$subjid))
  # Screen failures and participants never dosed have the Screening visit only.
  expect_true(all(visit$foldername[visit$subjid %in% undosed] == "Screening"))
  expect_true(all(lb$visnam[lb$subjid %in% undosed] == "Screening"))
  expect_true(all(vs$foldername[vs$subjid %in% undosed] == "Screening"))
  # Every screened participant has a screening visit; every dosed one VISIT 1.
  expect_setequal(visit$subjid[visit$foldername == "Screening"], subj$subjid)
  expect_setequal(visit$subjid[visit$foldername == "VISIT 1"], dosed$subjid)
  i <- match(visit$subjid, subj$subjid)
  expect_true(all(visit$visit_dt <= subj$end_dt[i]))
  expect_true(all(visit$visit_dt <= study_end))
  sched <- visit$foldername != "Screening"
  expect_true(all(visit$visit_dt[sched] >= subj$firstdosedate[i][sched]))
  expect_true(all(visit$visit_dt[!sched] <= subj$firstdosedate[i][!sched], na.rm = TRUE))
  expect_equal(visit$visit_dt[!sched], as.Date(subj$mincreated_dts[i][!sched]))
  expect_true(all(visit$visit_dt[visit$foldername == "VISIT 1"] ==
                    subj$firstdosedate[i][visit$foldername == "VISIT 1"]))
  # Visits come in plan order, and a participant's kept visits are a prefix
  # of the plan, apart from the End of Treatment visit of a participant who
  # left early, which comes on the last day.
  o <- order(visit$subjid, match(visit$foldername, plan$visit_name))
  v <- visit[o, ]
  same <- v$subjid[-1] == v$subjid[-nrow(v)]
  expect_true(all(v$visit_dt[-1][same] >= v$visit_dt[-nrow(v)][same]))
  k <- match(v$foldername, plan$visit_name)
  eot <- match("End of Treatment", plan$visit_name)
  step_ok <- k[-1] == k[-nrow(v)] + 1 | k[-1] == eot
  expect_true(all(step_ok[same]))
  early <- v$foldername == "End of Treatment" &
    v$visit_dt == subj$end_dt[match(v$subjid, subj$subjid)]
  jumped <- c(FALSE, same & k[-1] == eot & k[-nrow(v)] + 1 != eot)
  expect_true(all(early[jumped]))
  # Participants who completed (end of study not reached) have all eight visits.
  done <- dosed$subjid[dosed$end_dt - dosed$firstdosedate == 7 * 28 & dosed$end_dt < study_end]
  expect_gt(length(done), 0)
  expect_true(all(table(visit$subjid)[done] == nrow(plan)))
})

test_that("visit values follow the declared lists", {
  expect_true(all(visit$foldername %in% plan$visit_name))
  expect_equal(visit$foldername, visit$instancename)
  expect_equal(visit$invid, subj$invid[match(visit$subjid, subj$subjid)])
  # A test with no grading scale has a blank grade; every other test 0 to 4.
  graded <- lb$lbtstnam %in% lab_tests$lab_name[lab_tests$lb_graded]
  expect_true(all(lb$toxgrg_nsv[!graded] == ""))
  expect_true(all(lb$toxgrg_nsv[graded] %in% as.character(0:4)))
  expect_gt(sum(!graded), 0)
  expect_gt(mean(lb$toxgrg_nsv[graded] == "0"), 0.9)
  expect_gt(sum(lb$toxgrg_nsv[graded] != "0"), 0)
  expect_false(anyNA(lb$rptresn))
  # A measured graded test: grade 0 inside the normal range, graded outside it.
  measured <- lb$lbtstnam %in% lab_tests$lab_name[is.na(lab_tests$lb_from)]
  g0 <- lb$toxgrg_nsv == "0"
  m0 <- graded & measured & g0
  m1 <- graded & measured & !g0
  expect_true(all(lb$rptresn[m0] >= lb$lbnrlo[m0] - 1e-9 & lb$rptresn[m0] <= lb$lbnrhi[m0] + 1e-9))
  expect_true(all(lb$rptresn[m1] > lb$lbnrhi[m1] | lb$rptresn[m1] < lb$lbnrlo[m1]))
  # A derived graded test is graded exactly when it lies beyond its abnormal side.
  side <- lab_tests$lb_side[match(lb$lbtstnam, lab_tests$lab_name)]
  beyond <- ifelse(side == "L", lb$rptresn < lb$lbnrlo, lb$rptresn > lb$lbnrhi)
  dg <- graded & !measured
  expect_equal(!g0[dg], beyond[dg])
  expect_true(all(lb$rptresn > 0))
  expect_true(all(lb$lbtstnam %in% lab_tests$lab_name))
  expect_true(all(vs$vsperf_std %in% c("Y", "N")))
  expect_equal(is.na(vs$sysbp), vs$vsperf_std == "N")
  done <- vs[vs$vsperf_std == "Y", ]
  expect_true(all(abs(mean(done$sysbp) - 125) < 5, abs(mean(done$pulse) - 72) < 5))
  expect_true(all(done$temp > 34 & done$temp < 40))
  # Height is one value per participant.
  expect_true(all(tapply(done$height, done$subjid, function(h) length(unique(h))) == 1))
  expect_true(all(pk$pkperf %in% c("Yes", "No")))
  expect_gt(mean(pk$pkperf == "Yes"), 0.85)
  expect_true(all(pk$pktpt %in% pk_samples$pk_name))
  expect_equal(pk$pk_time, pk_samples$pk_time[match(sub("^.*/pk:", "", pk$event_id), pk_samples$pk_n)])
  expect_equal(pk$pktpt, pk_samples$pk_name[match(sub("^.*/pk:", "", pk$event_id), pk_samples$pk_n)])
  expect_true(all(rs$ovrlresp %in% c("CR", "PR", "SD", "PD", "NE")))
})

test_that("visit forms are entered with the tables they record", {
  de <- dataent[dataent$form_domain != "AE", ]
  expect_true(all(de$subjectname %in% subj$subject_nsv))
  expect_true(all(de$visnam[de$subjectname %in% paste0(undosed, "-XXXX")] == "Screening"))
  # Every screened participant's screening forms are entered.
  for (f in forms$form[forms$form_visit == "Screening"]) {
    expect_setequal(de$subjectname[de$visnam == "Screening" & de$form_domain == f], subj$subject_nsv)
  }
  expect_true(all(de$data_entry_lag >= 0))
  key <- paste(sub("-XXXX$", "", de$subjectname), de$visnam)
  vkey <- paste(visit$subjid, visit$foldername)
  expect_true(all(key %in% vkey))
  expect_equal(de$visit_date, visit$visit_dt[match(key, vkey)])
  expect_true(all(de$visit_date <= study_end))
  # Each table is entered on the day its form is.
  entered <- function(form, subjid, visnam) {
    k <- de$form_domain == form
    de$entered_dt[k][match(paste(subjid, visnam), key[k])]
  }
  expect_equal(visit$entered_dt, entered("VISIT", visit$subjid, visit$foldername))
  expect_equal(vs$entered_dt, entered("VS", vs$subjid, vs$foldername))
  expect_equal(lb$entered_dt, entered("LB", lb$subjid, lb$visnam))
  # A sample is entered the PK form's lag after it is taken: the samples of
  # the visit's day with the form, later ones as many days after their day.
  pk_lag <- entered("PK", pk$subjid, pk$foldername) - visit$visit_dt[match(paste(pk$subjid, pk$foldername), vkey)]
  expect_equal(pk$entered_dt, as.Date(pk$pkdat) + pk_lag)
  expect_equal(rs$entered_dt, entered("RS", rs$subjid, rs$foldername))
})

ds_close(run)

test_that("vital signs stay a participant's own from visit to visit", {
  # Visits a day apart, so that most pairs of visits are within 2 days.
  r <- ds_run(list(n_participants = 200, visit_gap_days = 1), seed = 3)
  on.exit(ds_close(r))
  every <- ds_table(r, "raw_vs")
  x <- every[every$vsperf_std == "Y", ]
  x <- x[order(x$subjid, x$vs_dt, x$event_id), ]
  n <- nrow(x)
  same <- x$subjid[-1] == x$subjid[-n]
  least <- c(sysbp = 0.5, diabp = 0.5, pulse = 0.5, temp = 0.1, resp = 0.5)
  for (m in names(least)) {
    expect_gt(cor(x[[m]][-1][same], x[[m]][-n][same]), least[[m]], label = m)
  }
  expect_gt(cor(x$sysbp, x$diabp), 0.4)
  expect_true(all(x$sysbp - x$diabp >= 20))
  near <- same & x$vs_dt[-1] - x$vs_dt[-n] <= 2
  expect_gt(sum(near), 500)
  expect_lt(max(abs(diff(x$weight))[near]), 1.5)
  expect_true(all(tapply(x$height, x$subjid, function(h) length(unique(h))) == 1))
  # Over the months of the default study weight moves, up for some and down for others.
  d <- vs[vs$vsperf_std == "Y", ]
  d <- d[order(d$subjid, d$vs_dt), ]
  moved <- tapply(d$weight, d$subjid, function(w) w[length(w)] - w[1])
  expect_gt(max(moved), 1.5)
  expect_lt(min(moved), -1.5)
  expect_lt(max(abs(moved)), 15)
  # One visit on its own gives the row it has in the study.
  one <- every[grepl("/visit:5$", every$event_id) & every$vsperf_std == "Y", ][1, ]
  s <- ds_table(r, "raw_subj")
  ev <- data.frame(
    event_id = one$event_id, parent_id = sub("/visit:5$", "", one$event_id), subjid = one$subjid,
    invid = s$invid[s$subjid == one$subjid], study_id = one$project, visit_name = one$foldername, event_dt = one$vs_dt,
    first_dose_dt = s$firstdosedate[s$subjid == one$subjid], entry_lag = as.integer(one$entered_dt - one$vs_dt)
  )
  alone <- ds_run_workflow("raw_vs", ev, seed = 3)
  on.exit(ds_close(alone), add = TRUE)
  expect_equal(ds_table(alone, "raw_vs"), one, ignore_attr = "row.names")
})

test_that("a participant's pulse agrees with the heart rate of their ECGs", {
  visits <- c("Screening", paste("VISIT", 1:4))
  r <- ds_run(list(n_participants = 600, n_sites = 5), seed = 2, reference = list(visit_ecgs = data.frame(ecg_visit = visits)))
  on.exit(ds_close(r))
  e <- ds_table(r, "raw_eg")
  e <- e[e$egtstnam == "ECG Mean Heart Rate", ]
  x <- ds_table(r, "raw_vs")
  x$rate <- e$egresn[match(paste(x$subjid, x$foldername), paste(e$subjid, e$visnam))]
  x <- x[x$vsperf_std == "Y" & !is.na(x$rate), ]
  own <- aggregate(cbind(pulse, rate, n = 1) ~ subjid, x, sum)
  own <- own[own$n >= 4, ]
  expect_gt(nrow(own), 300)
  expect_gt(cor(own$pulse / own$n, own$rate / own$n), 0.85)
  expect_lt(mean(abs(own$pulse - own$rate) / own$n >= 20), 0.01)
})

test_that("weight goes with height, so hardly anyone has a body mass index under 16", {
  n <- 5000
  ev <- data.frame(
    event_id = sprintf("subject:S%04d/visit:1", 1:n), parent_id = sprintf("subject:S%04d", 1:n),
    subjid = sprintf("S%04d", 1:n), invid = "0X001", study_id = "S", visit_name = "Baseline",
    event_dt = as.Date("2024-01-01"), first_dose_dt = as.Date("2024-01-01"), entry_lag = 1L
  )
  r <- ds_run_workflow("raw_vs", ev, seed = 1)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_vs")
  x <- x[x$vsperf_std == "Y", ]
  bmi <- x$weight / (x$height / 100)^2
  expect_lt(mean(bmi < 16), 0.005)
  expect_lt(mean(bmi > 50), 0.001)
  expect_gt(mean(bmi >= 18 & bmi <= 40), 0.97)
  link <- lm(weight ~ height, x)
  expect_equal(unname(coef(link)[2]), 0.7, tolerance = 0.1)
  # People of one height still differ, and overall weight is spread as before.
  expect_equal(sd(resid(link)), 9.7, tolerance = 0.05)
  expect_equal(mean(x$weight), 75, tolerance = 0.01)
  expect_equal(sd(x$weight), 12, tolerance = 0.05)
})

test_that("nobody sits on a limit of a vital sign at visit after visit", {
  ev <- expand.grid(visit = 1:12, subjid = sprintf("S%04d", 1:2000))
  ev$parent_id <- paste0("subject:", ev$subjid)
  ev$event_id <- paste0(ev$parent_id, "/visit:", ev$visit)
  ev$invid <- "0X001"
  ev$study_id <- "S"
  ev$visit_name <- paste("Visit", ev$visit)
  ev$first_dose_dt <- as.Date("2024-01-01")
  ev$event_dt <- ev$first_dose_dt + 28 * (ev$visit - 1)
  ev$entry_lag <- 1L
  r <- ds_run_workflow("raw_vs", ev, seed = 1)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_vs")
  x <- x[x$vsperf_std == "Y", ]
  x <- x[order(x$subjid, x$vs_dt), ]
  x$between <- x$sysbp - x$diabp
  limits <- list(sysbp = c(85, 200), diabp = 45, between = 20, pulse = c(45, 150), temp = c(35.5, 39.5), resp = c(10, 30), weight = 40)
  for (m in names(limits)) {
    in_a_row <- tapply(x[[m]] %in% limits[[m]], x$subjid, function(on) with(rle(on), max(0, lengths[values])))
    expect_lt(max(in_a_row), 4, label = m)
  }
  # A fever comes and goes: hardly anyone has one on average over the study.
  expect_lt(mean(tapply(x$temp, x$subjid, mean) >= 37.5), 0.005)
  expect_equal(sd(x$temp), 0.4, tolerance = 0.05)
})

test_that("a short study keeps every visit inside it", {
  r <- ds_run(list(n_participants = 60, n_sites = 4, months = 3, enroll_months = 2, visit_gap_days = 14), seed = 5)
  on.exit(ds_close(r))
  s <- ds_table(r, "raw_subj")
  v <- ds_table(r, "raw_visit")
  v$visit_dt <- as.Date(v$visit_dt)
  expect_gt(nrow(v), 0)
  i <- match(v$subjid, s$subjid)
  expect_true(all(v$visit_dt <= s$end_dt[i]))
  expect_true(all(v$visit_dt <= as.Date("2024-03-31")))
  expect_true(all(v$subjid[v$foldername != "Screening"] %in% s$subjid[!is.na(s$firstdosedate)]))
  l <- ds_table(r, "raw_lb")
  expect_true(all(l$lb_dt <= as.Date("2024-03-31")))
})

test_that("ds_run_workflow: visit_schedule keeps the visits before the participant's end", {
  ev <- data.frame(
    event_id = c("p1", "p2", "p3"), subjid = c("S0001", "S0002", "S0003"), study_id = "DS-X",
    invid = "0X001", event_dt = as.Date("2024-01-10"), screen_dt = as.Date("2024-01-10"),
    first_dose_dt = as.Date("2024-02-01"),
    end_dt = as.Date("2024-02-01") + c(7L * 28L, 60L, 60L),
    end_reason = c("completed", "death", "dropout"),
    study_end_dt = as.Date("2024-12-31"), entry_lag = 3L, site_lag_factor = 1,
    enroll_lag = 20L, dose_lag = 2L, arm = "Arm A"
  )
  r <- ds_run_workflow("visit_schedule", ev, seed = 2)
  on.exit(ds_close(r))
  v <- ds_table(r, "raw_visit")
  v$visit_dt <- as.Date(v$visit_dt)
  expect_equal(sum(v$subjid == "S0001"), 8)
  # 60 days with 28-day gaps: screening, VISIT 1 (day 0), VISIT 2 (28), VISIT 3 (56).
  expect_equal(v$foldername[v$subjid == "S0002"], c("Screening", "VISIT 1", "VISIT 2", "VISIT 3"))
  # Leaving early other than by death adds the End of Treatment visit on the last day.
  expect_equal(
    v$foldername[v$subjid == "S0003"],
    c("Screening", "VISIT 1", "VISIT 2", "VISIT 3", "End of Treatment")
  )
  expect_equal(v$visit_dt[v$subjid == "S0003" & v$foldername == "End of Treatment"], ev$end_dt[3])
  expect_true(all(v$visit_dt <= ev$end_dt[match(v$subjid, ev$subjid)]))
  expect_equal(v$visit_dt[v$foldername == "Screening"], as.Date(rep("2024-01-10", 3)))
  expect_true(all(sub("/visit:.*$", "", v$event_id) %in% ev$event_id))
  # Only the visit of the participant whose treatment ran its course writes
  # an end of treatment record, dated that visit.
  d <- ds_table(r, "raw_sdrgcomp")
  expect_equal(d$subjid, "S0001")
  expect_equal(d$treatment_end_dt, v$visit_dt[v$subjid == "S0001" & v$foldername == "End of Treatment"])
  expect_equal(d$sdrgyn, "Y")
})

test_that("ds_run_workflow: visit writes what its forms list", {
  ev <- data.frame(
    event_id = "p1/visit:2", parent_id = "p1", subjid = "S0001", study_id = "DS-X", invid = "0X001",
    visit_name = "VISIT 1", visit_n = 2L, visit_gaps = 0L, visit_day = NA_integer_, ends_treatment = FALSE,
    event_dt = as.Date("2024-02-01"),
    first_dose_dt = as.Date("2024-02-01"), end_dt = as.Date("2024-08-20"), end_reason = "completed",
    entry_lag = 0L, site_lag_factor = 1, study_end_dt = as.Date("2024-12-31"), arm = "Arm A"
  )
  r <- ds_run_workflow("visit", ev, seed = 4)
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_visit")), 1)
  expect_equal(nrow(ds_table(r, "raw_vs")), 1)
  expect_equal(nrow(ds_table(r, "raw_lb")), nrow(lab_tests))
  expect_setequal(ds_table(r, "raw_pk")$pktpt, pk_samples$pk_name[pk_samples$pk_visit == "VISIT 1"])
  expect_equal(nrow(ds_table(r, "raw_overallresponse")), 0)
  de <- ds_table(r, "raw_dataent")
  expect_setequal(de$form_domain, forms$form[forms$form_visit == "VISIT 1"])
  expect_true(all(de$visit_date == as.Date("2024-02-01")))
})

test_that("ds_run_workflow: lab_panel writes one result per test", {
  ev <- data.frame(
    event_id = "p1/visit:1/lab_panel:LB", subjid = "S0001", study_id = "DS-X", visit_name = "Screening",
    event_dt = as.Date("2024-01-10"), entry_lag = 2L, first_dose_dt = as.Date("2024-02-01"), arm = "Arm A"
  )
  r <- ds_run_workflow("lab_panel", ev, seed = 9)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_lb")
  expect_equal(nrow(x), nrow(lab_tests))
  expect_setequal(x$lbtstnam, lab_tests$lab_name)
  expect_true(all(x$lb_dt == as.Date("2024-01-10")))
  expect_true(all(x$entered_dt == as.Date("2024-01-12")))
  expect_true(all(startsWith(x$event_id, "p1/visit:1/lab_panel:LB/lab:")))
})

