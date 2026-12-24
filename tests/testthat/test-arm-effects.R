# Differences between arms (the reference table arm_effects): each does what
# it says on its own arm, and nothing on any other.

arms <- data.frame(arm_name = c("Placebo", "Low", "High"), arm_weight = c(2L, 1L, 1L))
score <- data.frame(score_name = "Total", score_base = 24, score_sd = 6.5, score_change = 2.5)
params <- list(n_participants = 500, n_sites = 5, liver_rate = 0.1, query_rate = 0)
# The lab tests an effect or a liver course touches, and a few besides: a run
# with all thirty takes half as long again.
some_labs <- ds_reference("lab_tests")
some_labs <- some_labs[some_labs$lab_name %in% c(
  "Alanine Aminotransferase", "Aspartate Aminotransferase", "Total Bilirubin", "Creatinine", "Sodium", "Glucose",
  "Hemoglobin", "Hematocrit", "Erythrocytes", "Leukocytes", "Neutrophils", "Platelets"
), ]
effects <- function(on, of = NA_character_, times = NA_real_, add = NA_real_, arm = "High") {
  data.frame(effect_arm = arm, effect_on = on, effect_of = of, effect_times = times, effect_add = add)
}
study <- function(e = NULL, p = params, ...) {
  ref <- list(
    arms = arms, scores = score, lab_tests = some_labs, visit_ecgs = data.frame(ecg_visit = c("VISIT 1", "VISIT 4")),
    visit_scores = data.frame(score_visit = c("VISIT 1", "VISIT 4", "Follow-up"), score_name = "Total")
  )
  # Whole tables in place of these, not column by column.
  ref[names(list(...))] <- list(...)
  ds_run(p, seed = 1, reference = c(ref, if (!is.null(e)) list(arm_effects = e)))
}
every_table <- function(run) {
  t <- c(names(run$workflows$tables), "liver_course")
  lapply(stats::setNames(t, t), function(x) ds_table(run, x))
}
person <- function(x) ifelse(grepl("/participant:", x$event_id), sprintf("S%04d", as.integer(sub("^.*/participant:([0-9]+).*$", "\\1", x$event_id))), NA)

plain_run <- study()
plain <- every_table(plain_run)
arm_of <- function(subjid) plain$raw_randomization$arm[match(subjid, plain$raw_randomization$subjid)]
on_arm <- function(x, arm = "High") x[arm_of(person(x)) %in% arm, ]

# The rows of everyone who is not on the arm High. Rows of a site count over
# its participants (Raw_SDRWORKLOAD).
rest <- function(x) {
  who <- person(x)
  x <- x[!is.na(who) & !arm_of(who) %in% "High", ]
  rownames(x) <- NULL
  x
}
plain_rest <- lapply(plain, rest)

# The tables of a study with effects on the arm High, after checking that no
# one else has another row.
affected <- function(...) {
  r <- study(...)
  on.exit(ds_close(r))
  now <- every_table(r)
  for (t in names(plain)) expect_identical(rest(now[[t]]), plain_rest[[t]], info = t)
  now
}

test_that("every arm is alike unless told, and an effect of none is none", {
  same <- affected(rbind(
    effects("ae", times = 1), effects("dropout", times = 1), effects("liver", times = 1), effects("ae", "Rash", times = 1),
    effects("score", "Total", add = 0), effects("lab", "Creatinine", add = 0)
  ))
  expect_identical(same, plain)
  p <- ds_table(plain_run, "arm_profile")
  expect_identical(p$arm, arms$arm_name)
  expect_false(any(p$made_to_differ))
  expect_equal(p$dropout_rate, rep(0.15, 3))
})

test_that("an arm can have more adverse events, or fewer", {
  was <- on_arm(plain$raw_ae)
  more <- on_arm(affected(effects("ae", times = 2.4))$raw_ae)
  expect_true(all(was$event_id %in% more$event_id))
  expect_equal(nrow(more) / nrow(was), 2.4, tolerance = 0.2)
  fewer <- on_arm(affected(effects("ae", times = 0.4))$raw_ae)
  expect_true(all(fewer$event_id %in% was$event_id))
  # The events of a death or a liver course, and of people never dosed, are not touched.
  kept <- grepl("/ae:", was$event_id) & !is.na(plain$raw_subj$firstdosedate[match(was$subjid, plain$raw_subj$subjid)])
  expect_true(all(was$event_id[!kept] %in% fewer$event_id))
  expect_equal(sum(fewer$event_id %in% was$event_id[kept]) / sum(kept), 0.4, tolerance = 0.25)
  # After first dose only.
  new <- more[!more$event_id %in% was$event_id, ]
  expect_true(all(new$aest_dt >= plain$raw_subj$firstdosedate[match(new$subjid, plain$raw_subj$subjid)]))
})

test_that("an effect on one term leaves the others", {
  was <- on_arm(plain$raw_ae)
  now <- on_arm(affected(rbind(effects("ae", "Nausea", times = 3.5), effects("ae", "Rash", times = 0)))$raw_ae)
  others <- function(x) x[!x$mdrpt_nsv %in% c("Nausea", "Rash"), ]
  expect_identical(others(now), others(was), ignore_attr = TRUE)
  n <- function(x, term) sum(x$mdrpt_nsv == term)
  expect_gt(n(now, "Nausea"), 2.2 * n(was, "Nausea"))
  expect_lt(n(now, "Nausea"), 5 * n(was, "Nausea"))
  dosed <- now$subjid %in% plain$raw_subj$subjid[!is.na(plain$raw_subj$firstdosedate)]
  expect_equal(n(now[dosed, ], "Rash"), 0)
  # It weighs on top of the effect on all.
  both <- on_arm(affected(rbind(effects("ae", times = 0.5), effects("ae", "Nausea", times = 2)))$raw_ae)
  nausea <- function(x) sort(x$event_id[x$mdrpt_nsv == "Nausea" & grepl("/ae:", x$event_id)])
  expect_identical(nausea(both), nausea(was))
})

test_that("an arm can lose more participants, or fewer", {
  left <- function(x) sort(x$subjid[x$compreas %in% c("Lost to Follow-Up", "Withdrew Consent")])
  was <- on_arm(plain$raw_studcomp)
  now <- affected(effects("dropout", times = 3))
  more <- on_arm(now$raw_studcomp)
  expect_true(all(left(was) %in% left(more)))
  expect_equal(length(left(more)) / nrow(more), 0.45, tolerance = 0.3)
  expect_length(left(on_arm(affected(effects("dropout", times = 0))$raw_studcomp)), 0)
  # The dead are the same.
  dead <- function(x) sort(x$subjid[x$compreas %in% "Death"])
  expect_true(all(dead(more) %in% dead(was)))
})

test_that("an arm can have more liver courses, or none", {
  n <- function(x) sort(on_arm(x$liver_course)$subjid)
  expect_length(n(affected(effects("liver", times = 0))), 0)
  more <- n(affected(effects("liver", times = 5)))
  expect_true(all(n(plain) %in% more))
  expect_gt(length(more), 2 * length(n(plain)))
})

mean_at <- function(x, col, visit) mean(x[[col]][x$visnam == visit])

test_that("an arm's mean change in a score differs by what is added", {
  was <- on_arm(plain$raw_qs)
  now <- on_arm(affected(effects("score", "Total", add = -3))$raw_qs)
  expect_identical(now[c("event_id", "qs_dt")], was[c("event_id", "qs_dt")])
  gap <- now$qsresn - was$qsresn
  expect_true(all(gap[was$visnam == "VISIT 1"] == 0))
  # Part of the way (84 of 196 days, with rounding to whole numbers), then all
  # of it, but for a visit held a day or two early.
  expect_equal(mean(gap[was$visnam == "VISIT 4"]), -3 * 84 / 196, tolerance = 0.1)
  expect_equal(mean(gap[was$visnam == "Follow-up"]), -3, tolerance = 0.03)
})

test_that("an arm's labs can lie higher, with their grades and what is worked out from them", {
  was <- on_arm(plain$raw_lb)
  now <- on_arm(affected(rbind(effects("lab", "Hemoglobin", add = -4), effects("lab", "Creatinine", add = 0.5)))$raw_lb)
  test <- function(x, t, v = "VISIT 4") x[x$lbtstnam == t & x$visnam == v, ]
  gap <- test(now, "Hemoglobin")$rptresn - test(was, "Hemoglobin")$rptresn
  expect_true(all(abs(gap + 4) < 0.051 | test(now, "Hemoglobin")$rptresn == 4))
  expect_identical(test(now, "Hemoglobin", "VISIT 1"), test(was, "Hemoglobin", "VISIT 1"))
  # Hematocrit is three times hemoglobin, and stays so.
  ratio <- test(now, "Hematocrit")$rptresn / test(now, "Hemoglobin")$rptresn
  expect_true(all(ratio > 2.6 & ratio < 3.06))
  low <- test(now, "Hemoglobin")
  expect_identical(low$toxgrg_nsv != "0", low$rptresn < low$lbnrlo)
  expect_gt(mean(low$toxgrg_nsv != "0"), 0.9)
  # What the arm adds is graded by its distance from the range; only what a
  # liver course lifts has the scale in multiples of the upper limit.
  alt <- on_arm(affected(effects("lab", "Alanine Aminotransferase", add = 60))$raw_lb)
  ill <- alt$subjid %in% plain$liver_course$subjid
  alt <- alt[!ill & alt$lbtstnam == "Alanine Aminotransferase" & alt$visnam == "VISIT 4", ]
  beyond <- (alt$rptresn - alt$lbnrhi) / (alt$lbnrhi - alt$lbnrlo)
  expect_gt(sum(beyond > 0), 10)
  drawn <- alt$rptresn == 60 + was$rptresn[match(alt$event_id, was$event_id)]
  expect_true(all(drawn))
  expect_identical(as.integer(alt$toxgrg_nsv), as.integer(ifelse(beyond > 0, 1 + pmin(3, floor(pmax(0, beyond - 0.1) / 0.3)), 0)))
  others <- function(x) x[!x$lbtstnam %in% c("Hemoglobin", "Hematocrit", "Erythrocytes", "Creatinine"), ]
  expect_identical(others(now), others(was), ignore_attr = TRUE)
})

test_that("every grade can be reached where the plausible limit is near the range", {
  # Platelets end at 5 and leukocytes at 0.5, little more than half a range below normal.
  p <- list(n_participants = 500, n_sites = 5, lab_high_grade_rate = 0.05, query_rate = 0, ae_rate = 0)
  tests <- ds_reference("lab_tests")
  tests <- tests[tests$lab_name %in% c("Platelets", "Leukocytes", "Neutrophils", "Lymphocytes"), ]
  labs <- function(platelets = NULL, leukocytes = NULL) {
    e <- rbind(if (length(platelets)) effects("lab", "Platelets", add = platelets),
               if (length(leukocytes)) effects("lab", "Leukocytes", add = leukocytes))
    r <- study(e, p = p, lab_tests = tests)
    on.exit(ds_close(r))
    x <- ds_table(r, "raw_lb")
    a <- ds_table(r, "raw_randomization")
    x <- x[x$visnam == "VISIT 4" & a$arm[match(x$subjid, a$subjid)] %in% "High", ]
    x$grade <- as.integer(x$toxgrg_nsv)
    x
  }
  was <- labs()
  high <- function(x, test) mean(x$grade[x$lbtstnam == test] >= 3)
  down <- labs(-1, -0.1)
  up <- labs(1, 0.1)
  far <- labs(-150, -3)
  back <- labs(150, 3)
  for (t in c("Platelets", "Leukocytes")) {
    at <- was$lbtstnam == t
    expect_true(all(down$grade[at] >= was$grade[at]) && all(up$grade[at] <= was$grade[at]), info = t)
    # A small effect keeps the high grades, a strong one makes more or takes them away.
    expect_gt(high(was, t), 0.02)
    expect_gte(high(down, t), high(was, t))
    expect_gt(high(up, t), 0.5 * high(was, t))
    expect_gt(high(far, t), 1.5 * high(was, t))
    expect_equal(high(back, t), 0)
    # At the least plausible value the grade is 4.
    least <- if (t == "Platelets") 5 else 0.5
    expect_true(all(far$grade[at][far$rptresn[at] == least] == 4))
  }
  # What is worked out from leukocytes goes with them, and only so far as they do.
  for (t in c("Neutrophils", "Lymphocytes")) {
    at <- was$lbtstnam == t
    expect_true(all(far$grade[at] >= was$grade[at]) && all(back$grade[at] <= was$grade[at]), info = t)
    expect_gt(high(far, t), high(was, t))
  }
})

test_that("an arm's QTcF and heart rate can lie higher, and QTcB follows", {
  was <- on_arm(plain$raw_eg)
  now <- on_arm(affected(rbind(
    effects("ecg", "QTcF Interval, Aggregate", add = 20), effects("ecg", "ECG Mean Heart Rate", add = 10)
  ))$raw_eg)
  gap <- function(m, v = "VISIT 4") (now$egresn - was$egresn)[now$egtstnam == m & now$visnam == v]
  expect_true(all(gap("QTcF Interval, Aggregate") == 20))
  expect_true(all(gap("ECG Mean Heart Rate") == 10))
  expect_true(all(gap("QTcB Interval, Aggregate") > 20))
  expect_true(all(gap("QTcB Interval, Aggregate", "VISIT 1") == 0))
})

test_that("the run says how each arm was made", {
  r <- study(rbind(effects("dropout", times = 2), effects("ae", times = 1.5), effects("liver", times = 0, arm = "Placebo")))
  on.exit(ds_close(r))
  p <- ds_table(r, "arm_profile")
  expect_identical(p$made_to_differ, c(TRUE, FALSE, TRUE))
  expect_equal(p$dropout_rate, c(0.15, 0.15, 0.3))
  expect_equal(p$ae_times, c(1, 1, 1.5))
  expect_equal(p$liver_rate, c(0, 0.1, 0.1))
  expect_equal(p$weight_to, c(2, 3, 4))
  expect_false(any(grepl("arm_profile", names(ds_snapshot(r, "2024-12-31")), ignore.case = TRUE)))
})

test_that("weights with decimals leave no draw between two arms", {
  w <- c(0.1, 0.2, 0.3, 0.7, 1.1)
  # Sums of these are not exact: the end less the weight is not the end before.
  expect_false(identical(cumsum(w) - w, c(0, cumsum(w)[-5])))
  r <- ds_run(list(n_participants = 400, n_sites = 3), seed = 2, reference = list(
    arms = data.frame(arm_name = LETTERS[1:5], arm_weight = w),
    arm_effects = data.frame(effect_arm = LETTERS[1:5], effect_on = "dropout", effect_times = 1:5)
  ))
  on.exit(ds_close(r))
  p <- ds_table(r, "arm_profile")
  expect_identical(p$weight_from, c(0, p$weight_to[-5]))
  expect_identical(p$weight_to[[5]], p$weight_all[[5]])
  # Everyone is on the arm whose stretch holds their draw, the arm whose dropout_rate they have.
  z <- DBI::dbGetQuery(r$con, "
    SELECT z.arm, a.arm AS profile FROM raw_randomization z
    LEFT JOIN arm_profile a
      ON arm_draw(replace(z.event_id, '/enrollment:1/randomization:1', '')) * a.weight_all >= a.weight_from
     AND arm_draw(replace(z.event_id, '/enrollment:1/randomization:1', '')) * a.weight_all < a.weight_to")
  expect_identical(z$profile, z$arm)
  expect_setequal(z$arm, LETTERS[1:5])
  # Each edge itself belongs to one arm, by the rule that picks the arm and by the profile.
  e <- DBI::dbGetQuery(r$con, "
    SELECT x.arm_n,
      (SELECT count(*) FROM arm_profile a WHERE x.weight_from >= a.weight_from AND x.weight_from < a.weight_to) AS n,
      (SELECT min(a.arm_n) FROM arm_profile a WHERE x.weight_from < a.weight_to) AS picked
    FROM arm_profile x ORDER BY x.arm_n")
  expect_equal(e$n, rep(1, 5))
  expect_equal(e$picked, e$arm_n)
})

test_that("effects that cannot be used stop the run with one sentence", {
  small <- list(n_participants = 2, n_sites = 1, liver_rate = 0.1)
  no <- function(e, msg, p = small) expect_error(study(e, p = p), msg)
  no(effects("ae", times = 2, arm = "Medium"), 
    "^arm_effects names the arm Medium, but the study has no arm of that name\\. Its arms are in the table arms, or in its protocol\\.$")
  no(effects("visits", times = 2), "^In arm_effects, effect_on must be ae, dropout, liver, score, lab or ecg, not visits\\.$")
  no(effects("ae"), "^In arm_effects, the effect on ae of the arm High needs effect_times from 0 to 10, and no effect_add\\.$")
  no(effects("ae", times = 11), "effect_times from 0 to 10,")
  no(effects("dropout", times = 1, add = 1), "effect_times from 0 to 100, and no effect_add")
  no(effects("score", "Total", times = 2), "^In arm_effects, the effect on score of the arm High needs effect_add from -1,000,000 to")
  no(effects("dropout", "Death", times = 2), "^In arm_effects, the effect on dropout of the arm High takes no effect_of\\.$")
  no(effects("score", "ADAS", add = 1), "^arm_effects names the score ADAS, which scores does not have\\.$")
  no(effects("ae", "Sepsis", times = 1), "^arm_effects names the adverse event Sepsis, which is not one of the study terms of ae_terms\\.$")
  no(effects("lab", "Hematocrit", add = 1), "^arm_effects names the lab test Hematocrit, which lab_tests does not have with")
  no(effects("ecg", "QTcB Interval, Aggregate", add = 1), "which is not QTcF Interval, Aggregate or ECG Mean Heart Rate\\.$")
  no(rbind(effects("ae", "Rash", times = 1), effects("ae", "Rash", times = 2)),
     "^arm_effects has more than one effect on ae \\(Rash\\) for the arm High\\.$")
  no(effects("dropout", times = 7), "^On the arm High, death_rate and effect_times times dropout_rate add up to more than 1\\.$")
  no(effects("liver", times = 11), "^On the arm High, effect_times times liver_rate is more than 1\\.$")
  no(effects("liver", times = 2), "^arm_effects multiplies liver_rate for the arm High, but it is 0\\.$", p = list(n_participants = 2, n_sites = 1))
})

ds_close(plain_run)
