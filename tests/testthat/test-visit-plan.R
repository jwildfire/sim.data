# A visit plan by study day, with windows.
plan <- function(...) {
  p <- data.frame(...)
  list(
    visit_plan = p,
    visit_forms = merge(data.frame(form_visit = unique(p$visit_name)), data.frame(form = c("VISIT", "VS", "LB"))),
    pk_samples = ds_reference("pk_samples")[0, ]
  )
}
by_day <- plan(
  visit_name = c("Screen", "Run-in", "Day 1", "Same day", "Week 4", "Week 8", "Follow-up"),
  visit_day = c(-20, -3, 1, 1, 29, 57, 85), visit_before = c(5, 0, 0, 0, 2, 3, 3),
  visit_after = c(8, 0, 0, 0, 6, 3, 3), ends_treatment = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)
)

# Each visit's date in days from the participant's first dose, beside its plan.
visits_of <- function(r) {
  s <- ds_table(r, "raw_subj")
  v <- ds_table(r, "raw_visit")
  p <- ds_table(r, "visit_plan")
  i <- match(v$subjid, s$subjid)
  k <- match(v$foldername, p$visit_name)
  data.frame(
    subjid = v$subjid, visit = v$foldername, dt = as.Date(v$visit_dt), enrolled = s$enrollyn[i] == "Y",
    at = as.integer(as.Date(v$visit_dt) - s$firstdosedate[i]), n = p$visit_n[k],
    plan = p$visit_day[k] - (p$visit_day[k] > 0), before = p$visit_before[k], after = p$visit_after[k]
  )
}

test_that("visits fall on their study day, within their window", {
  r <- ds_run(list(n_participants = 150, n_sites = 6, study_end = "last_visit"), seed = 4, reference = by_day)
  on.exit(ds_close(r))
  v <- visits_of(r)
  dosed <- v[!is.na(v$at), ]
  expect_true(all(dosed$at >= dosed$plan - dosed$before & dosed$at <= dosed$plan + dosed$after))
  # The whole window is used.
  expect_setequal(dosed$at[dosed$visit == "Week 4"], 26:34)
  # A screen failure has the visits before day 1 and no others.
  expect_setequal(v$visit[!v$enrolled], c("Screen", "Run-in"))
  # Screening is the day the participant was screened, and the visits stay in order.
  s <- ds_table(r, "raw_subj")
  first <- v[v$visit == "Screen", ]
  expect_setequal(first$subjid, s$subjid)
  expect_equal(first$dt, as.Date(s$mincreated_dts)[match(first$subjid, s$subjid)])
  o <- v[order(v$subjid, v$n), ]
  expect_true(all(diff(as.integer(o$dt))[diff(as.integer(factor(o$subjid))) == 0] >= 0))
  # Everyone who completes has every visit, and treatment ends at Week 8.
  done <- ds_table(r, "raw_studcomp")
  done <- done$subjid[done$compyn == "Y"]
  expect_gt(length(done), 50)
  expect_true(all(table(factor(v$subjid[v$subjid %in% done])) == nrow(by_day$visit_plan)))
  d <- ds_table(r, "raw_sdrgcomp")
  d <- d[d$subjid %in% done, ]
  wk8 <- v[v$visit == "Week 8", ]
  expect_equal(d$treatment_end_dt, wk8$dt[match(d$subjid, wk8$subjid)])
})

test_that("a study ends by its months or at the last visit", {
  ended <- function(...) {
    r <- ds_run(list(n_participants = 120, n_sites = 5, ...), seed = 4, reference = by_day)
    on.exit(ds_close(r))
    x <- ds_table(r, "raw_studcomp")
    list(months = r$params$months, cut = sum(x$compreas == "Study Terminated by Sponsor"), last = max(visits_of(r)$dt))
  }
  whole <- ended(study_end = "last_visit")
  expect_equal(whole$cut, 0)
  # Six months of enrollment, then up to 87 days: nine months hold them.
  expect_equal(whole$months, 9L)
  short <- ended(months = 6)
  expect_equal(short$months, 6L)
  expect_gt(short$cut, 0)
  expect_lte(short$last, as.Date("2024-06-30"))
  # The same for a plan by visit gaps.
  r <- ds_run(list(n_participants = 80, n_sites = 5, study_end = "last_visit", start_dt = "2023-11-30"), seed = 4)
  on.exit(ds_close(r))
  expect_false("Study Terminated by Sponsor" %in% ds_table(r, "raw_studcomp")$compreas)
})

test_that("a plan with no visit before day 1 has no screening visit", {
  p <- plan(visit_name = c("Day 1", "Day 8"), visit_day = c(1, 8))
  r <- ds_run(list(n_participants = 30, n_sites = 3, study_end = "last_visit"), reference = p)
  on.exit(ds_close(r))
  v <- visits_of(r)
  expect_true(all(v$enrolled))
  expect_true(all(v$at == v$plan))
})

test_that("screening leaves room for every other visit before day 1", {
  # Screening could be up to 9 days before the first dose, but the call is 21
  # days before it, or up to 5 days later: screening is on day -16 at the latest.
  for (late in c(0, 5)) {
    p <- plan(visit_name = c("Screen", "Call", "Day 1"), visit_day = c(-42, -21, 1),
              visit_before = 0, visit_after = c(33, late, 0))
    r <- ds_run(list(n_participants = 150, n_sites = 3), reference = p)
    v <- visits_of(r)
    ds_close(r)
    call <- v[v$visit == "Call" & !is.na(v$at), ]
    screen <- v[v$visit == "Screen" & !is.na(v$at), ]
    expect_true(all(call$at >= -21 & call$at <= -21 + late))
    expect_equal(range(screen$at), c(-42, -21 + late), tolerance = 0.1)
    expect_true(all(v$dt[v$visit == "Call"] >= v$dt[v$visit == "Screen"][match(v$subjid[v$visit == "Call"], v$subjid[v$visit == "Screen"])]))
  }
})

test_that("a plan that ends on the day of first dose ends everyone then", {
  plans <- list(
    plan(visit_name = "Only", visit_day = 1),
    plan(visit_name = c("Screen", "Dose"), visit_day = c(-7, 1))
  )
  for (p in plans) {
    for (end in c("months", "last_visit")) {
      r <- ds_run(list(n_participants = 300, n_sites = 8, study_end = end, death_rate = 0.2, dropout_rate = 0.4),
                  reference = p)
      s <- ds_table(r, "raw_subj")
      s <- s[s$enrollyn == "Y", ]
      left <- ds_table(r, "raw_studcomp")
      ds_close(r)
      expect_true(all(c("Death", "Withdrew Consent", "Lost to Follow-Up") %in% left$compreas))
      expect_true(all(s$end_dt == ifelse(is.na(s$firstdosedate), s$enrolldt, s$firstdosedate)))
    }
  }
})

test_that("a plan that cannot be followed stops the run with one sentence", {
  bad <- function(says, ..., params = list()) expect_error(ds_run(params, reference = plan(...)), says)
  bad("^The visit B has no study day \\(visit_day\\)", visit_name = c("A", "B"), visit_day = c(1, NA))
  bad("^The visit B has no study day \\(visit_day\\)", visit_name = c("A", "B"))
  bad("^The visit A is on study day 0", visit_name = c("A", "B"), visit_day = 0:1)
  bad("visit_day must be a whole number\\.$", visit_name = "A", visit_day = 1.5)
  bad("^There is more than one visit called A\\.$", visit_name = c("A", "A"), visit_day = 1:2)
  bad("^The visits must be in the order of their days, but B is planned before A\\.$",
    visit_name = c("A", "B"), visit_day = 2:1)
  bad("on or after the day of first dose\\.$", visit_name = "A", visit_day = -1)
  bad("^Treatment must end at one visit", visit_name = c("A", "B"), visit_day = 1:2, ends_treatment = TRUE)
  bad("needs a window", visit_name = "A", visit_day = 1, visit_after = -1)
  bad("^Enrollment is too short for the screening in the visit plan: .* 42 days, but enrollment lasts 60 days",
    visit_name = c("A", "B"), visit_day = c(-42, 1), params = list(enroll_months = 2))
  # The forms still name the shipped visits.
  expect_error(
    ds_run(reference = list(visit_plan = data.frame(visit_name = "A", visit_day = 1))),
    "^visit_forms names the visit End of Treatment, which visit_plan does not have\\.$"
  )
})

test_that("a visit put in by study day leaves the rows of the others as they were", {
  more <- by_day
  more$visit_plan <- rbind(by_day$visit_plan[1:4, ], by_day$visit_plan[5, ], by_day$visit_plan[5:7, ])
  # A name that reads like the path of another event is still a visit of its own.
  more$visit_plan$visit_name[[5]] <- "Week 4/lab_panel:LB"
  more$visit_forms <- rbind(more$visit_forms, data.frame(form_visit = "Week 4/lab_panel:LB", form = c("VISIT", "VS", "LB")))
  p <- list(n_participants = 30, n_sites = 3, study_end = "last_visit")
  a <- ds_run(p, seed = 6, reference = by_day)
  b <- ds_run(p, seed = 6, reference = more)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  expect_true("Week 4/lab_panel:LB" %in% ds_table(b, "raw_visit")$foldername)
  expect_identical(anyDuplicated(ds_event_log(b)$event_id), 0L)
  for (t in c("raw_visit", "raw_vs", "raw_lb")) {
    x <- ds_table(a, t)
    y <- ds_table(b, t)
    visit <- if (t == "raw_lb") "visnam" else "foldername"
    y <- y[y[[visit]] != "Week 4/lab_panel:LB", ]
    rownames(y) <- NULL
    expect_gt(nrow(x), 100)
    expect_identical(y, x, info = t)
  }
})
