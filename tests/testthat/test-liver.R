# The liver course (liver_rate): ALT, AST and bilirubin rise together after
# first dose in a share of the dosed participants, with a related event.

tests <- c("Alanine Aminotransferase", "Aspartate Aminotransferase", "Total Bilirubin")
p <- list(n_participants = 240, n_sites = 4, screen_fail_rate = 0.1)
r <- ds_run(utils::modifyList(p, list(liver_rate = 0.3)), seed = 6)
plain <- ds_run(p, seed = 6)
course <- ds_table(r, "liver_course")
s <- ds_table(r, "raw_subj")
s <- s[match(course$subjid, s$subjid), ]
lb <- ds_table(r, "raw_lb")
was <- ds_table(plain, "raw_lb")
ae <- ds_table(r, "raw_ae")
own <- ae[grepl("/liver_ae:", ae$event_id), ]

test_that("the default has none, and only those with a course change", {
  expect_equal(nrow(ds_table(plain, "liver_course")), 0)
  expect_null(plain$notes)
  expect_null(r$notes)
  expect_identical(lb$event_id, was$event_id)
  moved <- which(!mapply(identical, lb$rptresn, was$rptresn))
  expect_true(all(lb$subjid[moved] %in% course$subjid) && all(lb$lbtstnam[moved] %in% tests))
  expect_true(all(lb$rptresn[moved] > was$rptresn[moved]))
  expect_identical(lb[-moved, ], was[-moved, ])
  expect_identical(ae[!ae$event_id %in% own$event_id, ], ds_table(plain, "raw_ae"), ignore_attr = TRUE)
})

test_that("liver_rate is a share of those dosed", {
  dosed <- sum(!is.na(ds_table(r, "raw_subj")$firstdosedate))
  expect_false(anyNA(s$firstdosedate))
  expect_true(abs(nrow(course) - 0.3 * dosed) < 3.5 * sqrt(0.21 * dosed))
  q <- ds_run(list(n_participants = 20, n_sites = 2, liver_rate = 1), seed = 1)
  on.exit(ds_close(q))
  expect_equal(nrow(ds_table(q, "liver_course")), sum(!is.na(ds_table(q, "raw_subj")$firstdosedate)))
})

test_that("a course starts after first dose, and the peaks are where they should be", {
  expect_true(all(course$start_dt >= s$firstdosedate + 7 & course$start_dt <= s$firstdosedate + 56))
  rise <- as.integer(course$peak_dt - course$start_dt)
  later <- as.integer(course$tb_peak_dt - course$peak_dt)
  expect_true(all(rise >= 10 & rise <= 21) && all(later >= 5 & later <= 14))
  expect_true(all(course$alt_peak >= 4 & course$alt_peak <= 24) && all(course$ast_peak < course$alt_peak))
  hy <- mean(course$tb_peak >= 2)
  expect_true(hy > 0.35 && hy < 0.75)
  expect_true(mean(course$recovers) > 0.7 && !all(course$recovers))
})

test_that("the labs show the course: up together, most down again, some at Hy's law levels", {
  x <- lb[lb$subjid %in% course$subjid & lb$lbtstnam %in% tests, ]
  x$times <- x$rptresn / x$lbnrhi
  k <- course[match(x$subjid, course$subjid), ]
  expect_true(all(x$times[x$lb_dt < k$start_dt] < 3))
  peak <- function(t) tapply(x$times[x$lbtstnam == t], x$subjid[x$lbtstnam == t], max)
  alt <- peak(tests[1])
  ast <- peak(tests[2])
  tb <- peak(tests[3])
  hy <- (alt >= 3 | ast >= 3) & tb >= 2
  expect_true(sum(hy) >= 5 && mean(hy) < 0.7)
  # Nobody without a course gets there.
  y <- lb[!lb$subjid %in% course$subjid & lb$lbtstnam %in% tests, ]
  expect_lt(max(y$rptresn / y$lbnrhi), 3)
  # Eight weeks past its peak a recovering ALT is under a tenth of it, and one that does not is not.
  late <- x$lbtstnam == tests[1] & x$lb_dt >= k$peak_dt + 56 & x$rptresn > was$rptresn[match(x$event_id, was$event_id)]
  expect_true(any(late & k$recovers) && all((x$times / k$alt_peak)[late & k$recovers] < 0.1))
  expect_gt(min((x$times / k$alt_peak)[late & !k$recovers]), 0.25)
  # A raised result is graded by multiples of the limit, any other as ever.
  before <- was[match(x$event_id, was$event_id), ]
  up <- x$rptresn > before$rptresn
  expect_identical(x$toxgrg_nsv[!up], before$toxgrg_nsv[!up])
  grade <- function(v, hi, cuts) as.character((v > hi) + (v >= cuts[1] * hi) + (v >= cuts[2] * hi) + (v >= cuts[3] * hi))
  bili <- x$lbtstnam == tests[3]
  expect_identical(x$toxgrg_nsv[up & bili], grade(x$rptresn, x$lbnrhi, c(1.5, 3, 10))[up & bili])
  expect_identical(x$toxgrg_nsv[up & !bili], grade(x$rptresn, x$lbnrhi, c(3, 5, 20))[up & !bili])
  expect_setequal(x$toxgrg_nsv[up & !bili], as.character(0:4))
  # So no lab says grade 4 while the event of a course that peaks below 10 times is milder.
  expect_false(any(x$toxgrg_nsv[up] == "4" & k$alt_peak[up] < 10))
})

test_that("a test worked out from one of the three follows the course", {
  labs <- ds_reference("lab_tests")
  own <- labs[match(tests[c(3, 1)], labs$lab_name), ]
  own$lab_name <- c("Direct Bilirubin", "ALT, half")
  own$lb_from <- own$lb_test_n
  own$lb_test_n <- max(labs$lb_test_n) + 1:2
  own$lb_lo <- c(0.05, 3)
  own$lb_hi <- c(0.4, 28)
  own$lb_ratio_lo <- c(0.3, 0.5)
  own$lb_ratio_hi <- c(0.4, 0.5)
  a <- ds_run(utils::modifyList(p, list(liver_rate = 1)), seed = 6, reference = list(lab_tests = rbind(labs, own)))
  b <- ds_run(utils::modifyList(p, list(liver_rate = 1)), seed = 6)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  x <- ds_table(a, "raw_lb")
  of <- function(name) {
    y <- x[x$lbtstnam == name, ]
    stats::setNames(y$rptresn, sub("/lab:[0-9]+$", "", y$event_id))
  }
  total <- of(tests[3])
  direct <- of("Direct Bilirubin")[names(total)]
  expect_gt(max(total), 4)
  # Rounded down, so up to one step of 0.1 below.
  expect_true(all(direct <= 0.4 * total + 1e-9 & direct >= 0.3 * total - 0.1 - 1e-9))
  alt <- of(tests[1])
  expect_identical(of("ALT, half")[names(alt)], floor(alt / 2))
  # The three themselves, and all others, are what they are without it.
  expect_identical(x[!x$lbtstnam %in% own$lab_name, ], ds_table(b, "raw_lb"), ignore_attr = TRUE)
})

test_that("each course has one related adverse event, while the participant is on study", {
  expect_setequal(own$subjid, course$subjid[course$ae_dt <= s$end_dt])
  expect_equal(anyDuplicated(own$subjid), 0)
  k <- course[match(own$subjid, course$subjid), ]
  end <- s$end_dt[match(own$subjid, s$subjid)]
  expect_identical(own$aest_dt, k$ae_dt)
  expect_true(all(own$aest_dt >= k$start_dt & own$aest_dt <= k$peak_dt))
  expect_true(all(own$aerel == "Y") && all(own$aereldrv == "Yes"))
  expect_equal(own$aetoxgr, k$ae_grade)
  expect_equal(own$aeser, k$ae_serious)
  expect_true(all(own$aeser[k$tb_peak >= 2] == "Y") && any(own$aeser == "N"))
  expect_equal(own$mdrpt_nsv, ifelse(k$tb_peak >= 2, "Drug-induced liver injury", "Hepatic enzyme increased"))
  ended <- k$ae_dt + k$ae_days <= end
  expect_true(any(ended) && any(!ended))
  expect_equal(own$ended_dt[ended], (k$ae_dt + k$ae_days)[ended])
  # It lasts from the day ALT passes 3 times its limit to the day it is back below.
  level <- function(d) ifelse(d <= k$peak_dt, k$alt_peak^(as.integer(d - k$start_dt) / as.integer(k$peak_dt - k$start_dt)),
                              k$alt_peak * 0.5^(as.integer(d - k$peak_dt) / k$half_days))
  expect_true(all(level(k$ae_dt) >= 3 - 1e-6 & level(k$ae_dt - 1) < 3))
  expect_true(all(level(k$ae_dt + k$ae_days) <= 3 + 1e-6 & level(k$ae_dt + k$ae_days - 1) > 3))
})

test_that("snapshots hold the labs and the event, and not the course", {
  snap <- ds_snapshot(r, "2099-12-31")
  expect_equal(sum(grepl("/liver_ae:", snap$Raw_AE$event_id)), nrow(own))
  expect_setequal(names(snap), names(ds_snapshot(plain, "2099-12-31")))
})

test_that("labs that lack a liver test get a note, and the rest of the course", {
  labs <- ds_reference("lab_tests")
  run <- function(keep, ..., visits = NULL) {
    ref <- list(lab_tests = labs[keep, ])
    ref$visit_labs <- visits
    ds_run(list(n_participants = 60, n_sites = 2, liver_rate = 1, ...), seed = 2, reference = ref)
  }
  no_tb <- run(labs$lab_name != tests[3])
  expect_identical(no_tb$notes, "No visit a week or more after first dose draws Total Bilirubin (with a normal range), so the liver courses of liver_rate do not show there.")
  x <- ds_table(no_tb, "raw_lb")
  expect_gt(max((x$rptresn / x$lbnrhi)[x$lbtstnam == tests[1]]), 5)
  expect_true(any(grepl("/liver_ae:", ds_table(no_tb, "raw_ae")$event_id)))
  expect_output(print(no_tb), "notes: 1")
  ds_close(no_tb)
  none <- run(!labs$lab_name %in% tests)
  expect_match(none$notes, "^No visit a week or more after first dose draws .* or .* or .*, so .* show only as adverse events\\.$")
  ds_close(none)
  # Drawn before a course can start, at screening and first dose, is not enough.
  screening <- run(TRUE, visits = data.frame(lab_visit = c("Screening", "VISIT 1", "VISIT 1", "VISIT 2"), lab_name = tests[c(3, 3, 1, 1)]))
  expect_match(screening$notes, "^No visit a week or more after first dose draws Aspartate Aminotransferase or Total Bilirubin \\(")
  ds_close(screening)
})

test_that("a protocol's own notes come first", {
  small <- ds_protocol(test_path("fixtures", "protocol_small.json"))
  labs <- small$reference$lab_tests
  r <- ds_run(list(n_participants = 10, n_sites = 1, liver_rate = 1), protocol = small, reference = list(
    lab_tests = labs[labs$lab_name != tests[1], ],
    visit_labs = small$reference$visit_labs[small$reference$visit_labs$lab_name != tests[1], ]
  ))
  on.exit(ds_close(r))
  expect_identical(r$notes[seq_along(small$notes)], small$notes)
  # Last, after the errors planted on purpose.
  last <- tail(r$notes, 2)
  expect_match(last[1], "^Errors planted on purpose")
  expect_match(last[2], "^No visit a week or more after first dose draws Alanine Aminotransferase \\(")
})

test_that("the study's Notes are checked as other SQL is", {
  d <- file.path(tempfile("wf"))
  dir.create(d)
  file.copy(system.file("workflows", package = "sim.data"), d, recursive = TRUE)
  d <- file.path(d, "workflows")
  f <- file.path(d, "study", "study.yaml")
  writeLines(sub("^  Notes:", "  Notes:\n    - SELECT 'x' AS note FROM raw_ae\n    - DROP TABLE params", readLines(f)), f)
  e <- tryCatch(ds_workflows(d), error = conditionMessage)
  expect_match(e, "study: a note uses raw_ae", fixed = TRUE)
  expect_match(e, "study: a note uses something other than SELECT", fixed = TRUE)
  # What a note selects is one line, whatever the text in it.
  file.copy(system.file("workflows", "study", "study.yaml", package = "sim.data"), f, overwrite = TRUE)
  writeLines(sub("^  Notes:", "  Notes:\n    - SELECT 'x ' || study_title AS note FROM params", readLines(f)), f)
  r <- ds_run(list(n_participants = 2, n_sites = 1, study_title = "a\n\u001b[31mb"), workflows = ds_workflows(d))
  on.exit(ds_close(r))
  expect_identical(r$notes, "x a [31mb")
})

ds_close(r)
ds_close(plain)
