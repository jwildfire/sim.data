# Questionnaire and rating scores (Raw_QS) from the reference tables scores
# and visit_scores.

# Many participants and few other rows.
params <- list(n_participants = 1200, n_sites = 6, ae_rate = 0, query_rate = 0, death_rate = 0, dropout_rate = 0)
study <- function(scores, visits = NULL, p = params, ...) {
  ref <- list(lab_tests = ds_reference("lab_tests")[0, ], scores = scores)
  if (!is.null(visits)) ref$visit_scores <- visits
  ds_run(p, seed = 3, reference = ref, ...)
}
adas <- data.frame(
  score_name = "ADAS-Cog (11)", score_base = 24, score_sd = 6.5, score_change = 2.5, score_min = 0, score_max = 70
)
at <- function(score, visits) data.frame(score_visit = visits, score_name = score)

# Change from the result at the visit of first dose, by participant (rows) and visit.
changes <- function(qs, from = "VISIT 1") {
  w <- tapply(qs$qsresn, list(qs$subjid, qs$visnam), sum)
  w <- w[!is.na(w[, from]), ]
  w - w[, from]
}

test_that("a study with no scores has no Raw_QS, and one with scores keeps every other row", {
  p <- list(n_participants = 40, n_sites = 3)
  a <- ds_run(p, seed = 5)
  b <- ds_run(p, seed = 5, reference = list(scores = adas))
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  expect_false("Raw_QS" %in% names(ds_snapshot(a, "2099-12-31")))
  s <- ds_snapshot(b, "2099-12-31", engine_columns = FALSE)$Raw_QS
  expect_identical(names(s), c("studyid", "subjid", "visnam", "qs_dt", "qststnam", "qsresn"))
  for (t in setdiff(names(a$workflows$tables), "raw_qs")) expect_identical(ds_table(a, t), ds_table(b, t), info = t)
  # Every visit, when no visits are listed.
  v <- ds_table(b, "raw_visit")
  q <- ds_table(b, "raw_qs")
  expect_setequal(paste(q$subjid, q$visnam, q$qs_dt), paste(v$subjid, v$foldername, v$visit_dt))
  expect_true(all(q$entered_dt >= q$qs_dt))
  expect_false("QS" %in% ds_table(b, "raw_dataent")$form_domain)
})

test_that("scores have the baseline, change and spread asked for", {
  r <- study(adas, at("ADAS-Cog (11)", c("Screening", "VISIT 1", "VISIT 3", "Follow-up")))
  on.exit(ds_close(r))
  q <- ds_table(r, "raw_qs")
  expect_setequal(q$visnam, c("Screening", "VISIT 1", "VISIT 3", "Follow-up"))
  expect_true(all(q$qsresn == round(q$qsresn)) && min(q$qsresn) >= 0 && max(q$qsresn) <= 70)
  base <- q$qsresn[q$visnam == "VISIT 1"]
  expect_equal(mean(base), 24, tolerance = 0.03)
  expect_equal(stats::sd(base), 6.7, tolerance = 0.07)
  d <- changes(q)
  # The full change at the last visit measured, 196 days after first dose; VISIT 3 is at 56.
  expect_equal(mean(d[, "Follow-up"], na.rm = TRUE), 2.5, tolerance = 0.25)
  # (900 participants: a standard error of 0.22.)
  expect_lt(abs(mean(d[, "VISIT 3"], na.rm = TRUE) - 2.5 * 56 / 196), 0.8)
  expect_equal(stats::sd(d[, "Follow-up"], na.rm = TRUE), 6.5, tolerance = 0.07)
  expect_equal(stats::sd(d[, "VISIT 3"], na.rm = TRUE), 6.5, tolerance = 0.07)
  # Before treatment a score only wavers.
  expect_equal(mean(d[, "Screening"]), 0, tolerance = 0.3)
  expect_lt(stats::sd(d[, "Screening"]), 3)
  # Half of the spread of the change is the participant's own.
  expect_equal(stats::cor(d[, "VISIT 3"], d[, "Follow-up"], use = "complete.obs"), 0.5 * 15 / 16 + 1 / 16, tolerance = 0.15)
})

test_that("score_own says how a participant's changes hang together", {
  corr <- function(own) {
    r <- study(cbind(adas, score_own = own, score_dec = 3L), at("ADAS-Cog (11)", c("VISIT 1", "VISIT 3", "VISIT 5")))
    on.exit(ds_close(r))
    d <- changes(ds_table(r, "raw_qs"))
    stats::cor(d[, "VISIT 3"], d[, "VISIT 5"], use = "complete.obs")
  }
  expect_lt(abs(corr(0) - 1 / 16), 0.09)
  expect_gt(corr(1), 0.98)
})

test_that("the change is reached on score_day and kept, with the decimals asked for", {
  s <- data.frame(score_name = "Level", score_base = 10, score_sd = 0, score_change = -4, score_day = 57L, score_dec = 1L)
  p <- utils::modifyList(params, list(n_participants = 60))
  r <- study(s, p = p)
  on.exit(ds_close(r))
  q <- ds_table(r, "raw_qs")
  dose <- ds_table(r, "raw_subj")
  days <- as.integer(q$qs_dt - dose$firstdosedate[match(q$subjid, dose$subjid)])
  want <- 10 - 4 * ifelse(is.na(days), 0, pmin(1, pmax(0, days) / 56))
  expect_true(all(abs(q$qsresn - want) <= 0.05 + 1e-9))
  expect_true(any(abs(q$qsresn - 6) < 1e-9))
})

test_that("a score's results do not depend on the other scores", {
  p <- utils::modifyList(params, list(n_participants = 40))
  one <- study(adas, p = p)
  cibic <- data.frame(score_name = "CIBIC+", score_base = 4, score_sd = 1, score_change = 0.3, score_min = 1, score_max = 7)
  two <- study(rbind(cibic, adas), p = p)
  on.exit({
    ds_close(one)
    ds_close(two)
  })
  q <- ds_table(two, "raw_qs")
  first <- q[q$qststnam == "ADAS-Cog (11)", ]
  expect_identical(first, ds_table(one, "raw_qs"), ignore_attr = TRUE)
  expect_true(all(q$qsresn[q$qststnam == "CIBIC+"] %in% 1:7))
})

test_that("a protocol lists its scores, and one given settings is measured at its visits", {
  p <- jsonlite::read_json(test_path("fixtures", "protocol_small.json"))
  p$activities <- c(p$activities, list(
    list(id = "q1", name = "CIBIC+"), list(id = "q2", name = "TTS Acceptability Survey"), list(id = "q3", name = "Diary", domain = "QS")
  ))
  p$schedule$v2 <- c(p$schedule$v2, "q1", "q3")
  p$schedule$v4 <- c(p$schedule$v4, "q1", "q2")
  x <- ds_protocol(p)
  expect_identical(x$reference$visit_scores, data.frame(
    score_visit = c("Baseline", "Baseline", "Week 6", "Week 6"),
    score_name = c("CIBIC+", "Diary", "CIBIC+", "TTS Acceptability Survey")
  ))
  notes <- paste(x$notes, collapse = "\n")
  expect_match(notes, "Scores the protocol measures, .* a row for it \\(3\\): CIBIC\\+; Diary; TTS Acceptability Survey\\.")
  expect_match(notes, "not simulated (1): Informed consent.", fixed = TRUE)
  small <- list(n_participants = 20, n_sites = 2)
  none <- ds_run(small, protocol = x)
  on.exit(ds_close(none))
  expect_false("Raw_QS" %in% names(ds_snapshot(none, "2099-12-31")))
  r <- ds_run(small, protocol = x, reference = list(scores = data.frame(score_name = "CIBIC+", score_base = 4, score_sd = 1)))
  on.exit(ds_close(r), add = TRUE)
  expect_setequal(paste(ds_table(r, "raw_qs")$qststnam, ds_table(r, "raw_qs")$visnam), c("CIBIC+ Baseline", "CIBIC+ Week 6"))
  # A name that is not the protocol's has no visits.
  expect_error(
    ds_run(small, protocol = x, reference = list(scores = data.frame(score_name = "CIBIC", score_base = 4, score_sd = 1))),
    "^visit_scores has rows but no visit for the score CIBIC\\. List its visits"
  )
})

test_that("a score is known by the name of its activity", {
  expect_identical(activity_kind(c("ADAS-Cog", "CIBIC+", "DAD", "NPI-X", "MMSE", "Hachinski Ischemic Scale", "Pain score"), ""), rep("QS", 7))
  expect_identical(activity_kind(c("Questionnaires", "Pain scores", "Rating scales", "Surveys", "Symptom inventories"), ""), rep("QS", 5))
  expect_identical(activity_kind(c("Body mass index", "Underscored", "Dadaism", ""), ""), rep("", 4))
  expect_identical(activity_kind("Diary", "QS"), "QS")
})

test_that("a change or an arm effect that brings the mean near a limit is noted", {
  s <- data.frame(score_name = c("PASI", "Up", "Down", "Free"), score_base = c(20, 50, 20, 20), score_sd = c(6, 10, 5, 6),
                  score_change = c(-3, 0, -20, -20), score_min = c(0, 0, 0, NA), score_max = c(72, 100, NA, NA))
  noted <- function(..., arms = c("Placebo", "Drug"), scores = s) {
    r <- ds_run(list(n_participants = 4, n_sites = 1), reference = list(
      arms = data.frame(arm_name = arms, arm_weight = 1), scores = scores, arm_effects = data.frame(effect_on = "score", ...)
    ))
    on.exit(ds_close(r))
    r$notes
  }
  end <- ", where results are cut, so what comes out can differ from the change asked for."
  down <- paste0("The full change of the score Down would bring its mean within 2 standard deviations of its least value (score_min)", end)
  expect_identical(noted(effect_arm = "Drug", effect_of = c("PASI", "Up"), effect_add = c(-15, 45)), c(
    down,
    paste0("The full change of the score PASI on Drug would bring its mean within 2 standard deviations of its least value (score_min)", end),
    paste0("The full change of the score Up on Drug would bring its mean within 2 standard deviations of its largest value (score_max)", end)
  ))
  # 20 - 3 is 17, and 2 standard deviations are 2 * sqrt(6^2 + 6^2), just under 17.
  expect_identical(noted(effect_arm = "Drug", effect_of = c("PASI", "Up"), effect_add = c(-0.02, 1)), down)
  expect_length(noted(effect_arm = "Drug", effect_of = "PASI", effect_add = -0.1), 2)
  # A score that starts near a limit has its own note, and not this one.
  near <- noted(effect_arm = "Drug", effect_of = "Low", effect_add = -3,
    scores = data.frame(score_name = "Low", score_base = 12, score_sd = 9, score_min = 0))
  expect_length(near, 1)
  expect_match(near, "^The score Low starts within")
  # The arms are named up to five, and counted from there on.
  arms <- c(LETTERS[1:7], strrep("n", 3000))
  some <- function(k) grep("PASI", noted(effect_arm = arms[k], effect_of = "PASI", effect_add = -15, arms = arms), value = TRUE)
  expect_match(some(c(3, 1, 7)), "^The full change of the score PASI on A, C, G would bring")
  expect_match(some(2:7), "^The full change of the score PASI on 6 of the 8 arms would bring")
  expect_match(some(8), paste0("^The full change of the score PASI on n{200}\\.\\.\\. would bring"))
})

test_that("what the notes on a limit say of the mean is so", {
  # 12 is 1.3 standard deviations from 0, before first dose too.
  s <- data.frame(score_name = c("Low", "Slow"), score_base = c(12, 50), score_sd = c(9, 10), score_change = c(0, -40),
                  score_day = 1000L, score_min = 0)
  r <- study(s)
  on.exit(ds_close(r))
  expect_length(r$notes, 2)
  q <- ds_table(r, "raw_qs")
  at <- function(score, visit) mean(q$qsresn[q$qststnam == score & q$visnam == visit])
  expect_gt(at("Low", "Screening"), 12.15)
  expect_gt(at("Low", "VISIT 1"), 12.15)
  # The study ends long before day 1000, so nothing is lost: the note is of the full change.
  expect_match(r$notes[[2]], "^The full change of the score Slow would bring its mean within")
  expect_equal(at("Slow", "Follow-up"), 50 - 40 * 196 / 999, tolerance = 0.03)
})

test_that("the notes on a score cut a long name", {
  s <- data.frame(score_name = paste0(strrep("n", 3e5), 1:2), score_base = c(4, 9), score_sd = 1, score_change = c(0, -6), score_min = 3)
  r <- ds_run(list(n_participants = 4, n_sites = 1), reference = list(scores = s))
  on.exit(ds_close(r))
  expect_length(r$notes, 2)
  expect_true(all(nchar(r$notes) < 1000))
  expect_match(r$notes[[1]], "with no change asked for\\.$")
  expect_match(r$notes[[2]], "can differ from the change asked for\\.$")
})

test_that("a score near a limit is pushed away from it, and the run says so", {
  s <- data.frame(score_name = c("Low", "High", "Mid"), score_base = c(12, 65, 24), score_sd = c(9, 6, 6.5),
                  score_min = 0, score_max = c(144, 70, 70))
  r <- study(s, at(rep(s$score_name, each = 2), c("VISIT 1", "VISIT 2")))
  on.exit(ds_close(r))
  expect_length(r$notes, 2)
  expect_match(r$notes[[1]], "^The score High starts within 2 standard deviations of its largest value \\(score_max\\), .* can come out lower than asked for at any visit,")
  expect_match(r$notes[[2]], "^The score Low starts within 2 standard deviations of its least value \\(score_min\\), .* can come out higher than asked for at any visit,")
  q <- ds_table(r, "raw_qs")
  moved <- function(n) {
    x <- q[q$qststnam == n, ]
    mean(changes(x)[, "VISIT 2"], na.rm = TRUE)
  }
  expect_gt(moved("Low"), 0.2)
  expect_lt(moved("High"), -0.2)
  # A score with no limit, or no spread, has nothing to say.
  none <- study(data.frame(score_name = c("A", "B"), score_base = 1, score_sd = c(5, 0), score_min = c(NA, 1)),
                p = list(n_participants = 2, n_sites = 1))
  on.exit(ds_close(none), add = TRUE)
  expect_null(none$notes)
})

test_that("scores that cannot be used stop the run with one sentence", {
  no <- function(..., msg, visits = NULL) {
    s <- utils::modifyList(list(score_name = "A", score_base = 4, score_sd = 1), list(...))
    expect_error(study(as.data.frame(s), visits, p = list(n_participants = 2, n_sites = 1)), msg)
  }
  no(score_name = " ", msg = "^Every score needs a name \\(score_name\\)\\.$")
  no(score_sd = -1, msg = "^The score A needs standard deviations \\(score_sd, score_base_sd\\) of 0 or more\\.$")
  no(score_sd = NA_real_, msg = "^The score A needs a mean before treatment")
  no(score_change = 2e6, msg = "numbers too large to work with")
  no(score_own = 1.5, msg = "^The score A needs score_own from 0 to 1\\.$")
  no(score_day = 1L, msg = "^The score A needs a study day \\(score_day\\) from 2 to 36500")
  no(score_dec = 7L, msg = "^The score A needs decimals \\(score_dec\\) from 0 to 6\\.$")
  no(score_min = 5, msg = "^The score A needs score_min below score_max, and score_base between them\\.$")
  no(score_max = 7.5, msg = "^The score A needs score_min and score_max with no more decimals than its results")
  no(score_base = "4", msg = "^Reference table scores, row 1: score_base must be a number\\.$")
  no(visits = at("A", "Week 1"), msg = "^visit_scores names the visit Week 1, which visit_plan does not have\\.$")
  no(visits = at("A", c("VISIT 1", "VISIT 1")), msg = "^visit_scores lists the score A more than once at the visit VISIT 1\\.$")
  no(visits = at("B", "VISIT 1"), msg = "^visit_scores has rows but no visit for the score A\\.")
  no(visits = at(c("A", NA), "VISIT 1"), msg = "^visit_scores has a row with no score")
  two <- rbind(adas, adas)
  expect_error(study(two, p = list(n_participants = 2, n_sites = 1)), "^There is more than one score called ADAS-Cog \\(11\\)\\.$")
})
