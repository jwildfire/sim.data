small <- test_path("fixtures", "protocol_small.json")
small_list <- function() jsonlite::read_json(small)

# The text of a file: the small protocol with one piece replaced.
small_text <- function(from = "", to = "") {
  text <- paste(readLines(small, encoding = "UTF-8"), collapse = "\n")
  if (nzchar(from)) stopifnot(grepl(from, text, fixed = TRUE))
  if (nzchar(from)) sub(from, to, text, fixed = TRUE) else text
}
json_file <- function(text) {
  f <- tempfile(fileext = ".json")
  writeLines(text, f, useBytes = TRUE)
  f
}

test_that("the settings read from each made-up protocol are the ones kept for both engines", {
  files <- protocol_fixtures(test_path("fixtures"))
  expect_length(files, 4)
  for (f in files) {
    kept <- jsonlite::read_json(protocol_settings_file(f))
    expect_equal(jsonlite::parse_json(protocol_json(ds_protocol(f))), kept, info = basename(f))
  }
})

test_that("a protocol's visits, labs, arms and facts are read", {
  p <- ds_protocol(small)
  expect_s3_class(p, "sim_data_protocol")
  plan <- p$reference$visit_plan
  expect_identical(plan$visit_name, c("Screening", "Baseline", "Baseline, after dose", "Week 2", "Week 6", "Week 10"))
  expect_identical(plan$visit_day, c(-21L, 1L, 1L, 15L, 43L, 71L))
  expect_identical(plan$visit_name[plan$ends_treatment], "Week 6")
  expect_identical(p$reference$arms$arm_name, c("Placebo", "Low dose", "High dose"))
  expect_identical(p$params$n_planned, 90L)
  expect_identical(p$params$study_end, "last_visit")
  expect_null(p$params$months)
  labs <- p$reference$lab_tests
  at <- function(v) p$reference$visit_labs$lab_name[p$reference$visit_labs$lab_visit == v]
  expect_setequal(at("Week 2"), c("Alanine Aminotransferase", "Uric Acid", "Sodium Concentration in Urine"))
  expect_setequal(at("Baseline, after dose"), c("Lymphocytes", "Mean Corpuscular Hemoglobin Concentration"))
  expect_true(all(c("Hemoglobin A1C", "Platelets", "Basophils") %in% at("Screening")))
  expect_true(all(c("Sodium", "Prothrombin Time") %in% at("Week 6")))
  # Lymphocytes are worked out from leukocytes, which are in the table for that.
  expect_true("Leukocytes" %in% labs$lab_name)
  odd <- labs[labs$lab_name == "Sodium Concentration in Urine", ]
  expect_true(is.na(odd$lb_lo) && is.na(odd$lb_unit))
  notes <- paste(p$notes, collapse = "\n")
  expect_match(notes, "no randomization ratio")
  expect_match(notes, "not a number (2): Glucose Presence in Urine; HIV.", fixed = TRUE)
  expect_match(notes, "no range for them (1): Sodium Concentration in Urine.", fixed = TRUE)
  expect_match(notes, "not say which tests they hold (1): Stored serum sample.", fixed = TRUE)
  expect_match(notes, "not simulated (1): Informed consent.", fixed = TRUE)
  expect_output(print(p), "sim_data_protocol")
})

test_that("a study follows its protocol, and what the caller gives wins", {
  r <- ds_run(list(n_participants = 60, n_sites = 4), seed = 2, protocol = small)
  on.exit(ds_close(r))
  expect_length(r$notes, 10)
  expect_output(print(r), "notes: 10")
  p <- ds_protocol(small)
  s <- ds_table(r, "raw_subj")
  v <- ds_table(r, "raw_visit")
  plan <- p$reference$visit_plan
  k <- match(v$foldername, plan$visit_name)
  off <- as.integer(as.Date(v$visit_dt) - s$firstdosedate[match(v$subjid, s$subjid)])
  at <- plan$visit_day - (plan$visit_day > 0)
  dosed <- !is.na(off)
  expect_true(all((off >= at[k] - plan$visit_before[k] & off <= at[k] + plan$visit_after[k])[dosed]))
  expect_false("Study Terminated by Sponsor" %in% ds_table(r, "raw_studcomp")$compreas)
  expect_setequal(ds_table(r, "raw_vs")$foldername, c("Screening", "Baseline", "Week 2", "Week 6", "Week 10"))
  expect_setequal(ds_table(r, "raw_randomization")$arm, c("Placebo", "Low dose", "High dose"))
  st <- ds_table(r, "raw_study")
  expect_identical(
    c(st$phase, st$protocol_indication, st$protocol_title, st$therapeutic_area, st$protocol_number),
    c("P2", "Gout", "A made-up protocol for tests", "", "Example-12")
  )
  expect_identical(st$num_plan_subj, 90L)

  own <- ds_run(
    list(n_participants = 30, n_sites = 3, months = 6, therapeutic_area = "Rheumatology"),
    protocol = p, reference = list(arms = data.frame(arm_name = "Drug", arm_weight = 1))
  )
  on.exit(ds_close(own), add = TRUE)
  expect_identical(own$params[c("study_end", "months")], list(study_end = "months", months = 6L))
  expect_setequal(ds_table(own, "raw_randomization")$arm, "Drug")
  expect_identical(ds_table(own, "raw_study")$therapeutic_area, "Rheumatology")
})

test_that("the format's own examples are read: facts, weighted arms, and what is left out", {
  p <- ds_protocol(test_path("fixtures", "protocol_full.json"))
  expect_identical(p$params$therapeutic_area, "Invented medicine")
  expect_identical(p$params$product, "Samplumab")
  expect_identical(p$reference$arms$arm_weight, c(1, 2))
  expect_match(p$notes, "^In the protocol and not simulated: acronym, short_title, age, eligibility\\.$", all = FALSE)
  expect_false(any(grepl("made up|therapeutic area|does not know", p$notes)))
  r <- ds_run(list(n_participants = 60, n_sites = 3), seed = 9, protocol = p)
  on.exit(ds_close(r))
  st <- ds_table(r, "raw_study")
  expect_identical(c(st$therapeutic_area, st$product, st$phase), c("Invented medicine", "Samplumab", "P2"))
  expect_setequal(ds_table(r, "raw_randomization")$arm, c("Placebo", "Samplumab"))
  # Only a format and two visits: it needs arms, and no more.
  bare <- test_path("fixtures", "protocol_minimal.json")
  expect_error(ds_run(protocol = bare), "^A study needs at least one arm\\.$")
  m <- ds_run(list(n_participants = 10, n_sites = 2), protocol = bare, reference = list(arms = data.frame(arm_name = "Drug", arm_weight = 1)))
  on.exit(ds_close(m), add = TRUE)
  expect_setequal(ds_table(m, "raw_visit")$foldername, c("v1", "v2"))
})

test_that("a protocol study with no number of its own screens enough to enroll those planned", {
  size <- function(..., file = small) {
    s <- study_settings(list(...), list(), file, ds_workflows())
    list(n = s$values$n_participants, notes = s$notes)
  }
  x <- size()
  expect_identical(x$n, 120L)
  expect_match(x$notes, "^90 participants are planned, and a share of 0.25 fails screening, so 120 are screened\\. That enrolls about the number planned: a few more or fewer, by chance\\.$", all = FALSE)
  expect_identical(size(screen_fail_rate = 0.1)$n, 100L)
  expect_identical(size(screen_fail_rate = 0)$n, 90L)
  expect_identical(size(screen_fail_rate = 0.3, n_planned = 100)$n, 143L)
  # A number given wins, and nothing is said of it.
  x <- size(n_participants = 40)
  expect_identical(x$n, 40L)
  expect_false(any(grepl("are screened", x$notes)))
  p <- small_list()
  p$participants <- NULL
  x <- size(file = p)
  expect_identical(x$n, 100L)
  expect_match(x$notes, "^The study has no planned number of participants, so 100 are screened\\.$", all = FALSE)
  expect_error(size(screen_fail_rate = 1),
               "^With a screen_fail_rate of 1 nobody is enrolled, so the 90 participants planned cannot be reached\\. Give n_participants")
  # A number that cannot be one is said, not passed over.
  for (n in list("300", 30.5, -5L, 0L, TRUE, list(90))) {
    p$participants <- n
    x <- size(file = p)
    expect_identical(x$n, 100L)
    expect_match(x$notes, "^The protocol's planned number of participants is not a whole number above 0, so it is not used\\.$", all = FALSE)
  }
  p$participants <- 3e9
  expect_error(size(file = p), "^Parameter n_planned must be a whole number")
  p$participants <- 100000L
  expect_error(size(file = p), "at a screen_fail_rate of 0.25, 133334 would have to be screened, and the most is 100000\\. Give n_participants")
  # A study without a protocol keeps its default, whatever is planned.
  expect_identical(study_settings(list(n_planned = 500), list(), NULL, ds_workflows())$values$n_participants, 100L)
  r <- ds_run(list(screen_fail_rate = 0.5, n_planned = 10, n_sites = 2), protocol = small)
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_subj")), 20)
})

test_that("the protocol file's own notes come back as its own words", {
  said <- function(notes) {
    p <- small_list()
    p$notes <- notes
    grep("own words", ds_protocol(p)$notes, value = TRUE)
  }
  words <- function(x) paste0("The protocol file's own words: \"", x, "\"")
  expect_identical(said(list("3 other timelines are not simulated.", " \nTwo\n\033[31mlines\a ", 5, "", "3 other timelines are not simulated.")),
                   words(c("3 other timelines are not simulated.", "Two [31mlines ")))
  expect_identical(said("One text."), words("One text."))
  expect_length(said(NULL), 0)
  expect_identical(said(list(strrep("x", 1500))), words(paste0(strrep("x", 1000), "...")))
  expect_error(said(list(strrep("x", 10001))), "^The protocol holds a text of more than 10,000 characters\\.$")
  expect_error(said(rep(list("x"), 5001)), "^The protocol's notes must be a list of at most 5,000\\.$")
  expect_error(said(list(a = "x")), "^The protocol's notes must be a list\\.$")
})

test_that("end dates and reported terms are right in a protocol study", {
  for (f in c("protocol_small.json", "protocol_full.json")) {
    r <- ds_run(list(n_participants = 150, n_sites = 6, death_rate = 0.15, dropout_rate = 0.3, ae_rate = 1), seed = 12, protocol = test_path("fixtures", f))
    s <- ds_table(r, "raw_subj")
    plan <- ds_table(r, "visit_plan")
    words <- merge(ds_table(r, "ae_reported_terms"), ds_table(r, "ae_terms"), by = "term_n")
    snaps <- ds_snapshots(r, c("2024-04-30", "2024-08-31", "2026-12-31"))
    ds_close(r)
    for (d in names(snaps)) {
      x <- snaps[[d]]
      sc <- x$Raw_STUDCOMP
      dr <- x$Raw_SDRGCOMP
      ae <- x$Raw_AE
      expect_true(all(sc$study_end_dt <= as.Date(d)) && all(dr$treatment_end_dt <= as.Date(d)), info = d)
      expect_identical(sc$study_end_dt, s$end_dt[match(sc$subjid, s$subjid)])
      expect_identical(x$Raw_Death$death_dt, sc$study_end_dt[match(x$Raw_Death$subjid, sc$subjid)])
      # Treatment that ran its course ends on the visit of the plan that ends
      # it; treatment stopped early ends on the last day on study.
      done <- dr$sdrgyn == "Y"
      v <- x$Raw_VISIT[x$Raw_VISIT$foldername == plan$visit_name[plan$ends_treatment], ]
      at <- match(dr$subjid, v$subjid)
      expect_equal(dr$treatment_end_dt[done & !is.na(at)], as.Date(v$visit_dt)[at][done & !is.na(at)])
      expect_equal(dr$treatment_end_dt[!done], s$end_dt[match(dr$subjid[!done], s$subjid)])
      expect_equal(dr$treatment_end_dt, dr$phase)
      expect_true(all(paste(ae$mdrpt_nsv, ae$aeterm) %in% paste(words$term, words$reported_term)))
    }
    # At the end every enrolled participant has one record, and every dosed one.
    expect_setequal(sc$subjid, s$subjid[s$enrollyn == "Y"])
    expect_setequal(dr$subjid, s$subjid[!is.na(s$firstdosedate)])
    expect_gt(sum(done), 20)
    expect_gt(sum(!done), 10)
    expect_gt(length(unique(ae$aeterm)), 20)
  }
})

test_that("a protocol study says which errors it plants, and none are added without one", {
  notes <- function(...) study_settings(list(...), list(), small, ds_workflows())$notes
  expect_match(notes(), "^Errors planted on purpose, each of which 0 turns off: ie_violation_rate 0.05, burden_missing_rate 0.08,", all = FALSE)
  expect_match(notes(ie_violation_rate = 0, conmed_dup_rate = 0.1),
               "turns off: conmed_dup_rate 0.1, burden_missing_rate 0.08, sdr_missing_rate 0.08, site_status_missing_rate 0.08\\.$", all = FALSE)
  none <- notes(ie_violation_rate = 0, burden_missing_rate = 0, sdr_missing_rate = 0, site_status_missing_rate = 0)
  expect_false(any(grepl("planted on purpose", none)))
  expect_null(study_settings(list(), list(), NULL, ds_workflows())$notes)
})

test_that("a field sim.data does not know is named in a note", {
  p <- small_list()
  p$colour <- "red"
  p$visits[[1]]$room <- 4
  p$visits[[2]]$room <- 5
  p$arms[[1]] <- list(name = "Placebo", weight = 1, dose = "0")
  expect_match(ds_protocol(p)$notes, "^Fields of the protocol that sim.data does not know \\(3\\): arms.dose; colour; visits.room\\.$", all = FALSE)
})

test_that("a USDM file is refused with what to do about it", {
  says <- "^This is a CDISC USDM file, which sim.data does not read\\. Open it in study.builder and save it as a protocol file"
  f <- json_file('{"study": {"id": null, "versions": []}, "usdmVersion": "4.0.0"}')
  expect_error(ds_protocol(f), says)
  expect_error(ds_run(protocol = f), says)
})

test_that("an activity with no name goes by its id, and one with no domain by its words", {
  p <- small_list()
  p$activities <- list(
    list(id = "Pulse"), list(id = "a2", name = "Bloods", collects = list("Serum albumin")),
    list(id = "a3", name = "Adverse events"), list(id = "a4", name = "Weight", domain = NULL), list(id = "a5", name = "ECG")
  )
  p$activities[[4]]["domain"] <- list(NULL)
  p$schedule <- list(v1 = list("Pulse", "a2"), v2 = list("a3", "a4", "a5"))
  got <- ds_protocol(p)
  at <- function(v) got$reference$visit_forms$form[got$reference$visit_forms$form_visit == v]
  expect_identical(at("Screening"), c("VISIT", "DM", "IE", "VS", "LB"))
  expect_false("VS" %in% at("Baseline"))
  expect_match(got$notes, "not simulated (1): Weight.", fixed = TRUE, all = FALSE)
  expect_identical(got$reference$visit_ecgs$ecg_visit, "Baseline")
})

test_that("an ECG or a score is one by its name, whatever it collects and with a domain of null", {
  read <- function(...) {
    p <- small_list()
    p$activities <- list(list(id = "a1", ...))
    p$schedule <- list(v1 = list("a1"))
    r <- ds_protocol(p)$reference
    list(ecg = r$visit_ecgs$ecg_visit, score = r$visit_scores$score_name, form = r$visit_forms$form[r$visit_forms$form_visit == "Screening"])
  }
  plain <- c("VISIT", "DM", "IE")
  for (x in list(
    read(name = "12-lead ECG", collects = list("Heart rate")),
    read(name = "12-lead ECG", collects = list("Heart rate"), domain = NULL)
  )) {
    expect_identical(x, list(ecg = "Screening", score = character(), form = plain))
  }
  weight <- "Impact of Weight questionnaire"
  for (x in list(read(name = weight), read(name = weight, domain = NULL), read(name = weight, domain = "QS"))) {
    expect_identical(x, list(ecg = character(), score = weight, form = plain))
  }
  # A name that says neither goes by the words, as before, and a domain given counts.
  vitals <- list(ecg = character(), score = character(), form = c(plain, "VS"))
  expect_identical(read(name = "Checks", collects = list("Heart rate")), vitals)
  expect_identical(read(name = "12-lead ECG", domain = "VS"), vitals)
  expect_identical(read(name = weight, domain = "VS"), vitals)
})

test_that("an ECG or a score whose words also name vital signs or labs is noted, at a visit that has none", {
  notes <- function(..., schedule = NULL) {
    p <- small_list()
    p$activities <- lapply(seq_along(list(...)), function(i) c(list(id = paste0("a", i)), list(...)[[i]]))
    p$schedule <- if (is.null(schedule)) list(v1 = lapply(p$activities, `[[`, "id")) else schedule
    grep("^Activities read as an ECG or a score", ds_protocol(p)$notes, value = TRUE)
  }
  says <- function(what, ...) {
    paste0("Activities read as an ECG or a score by their name, at a visit where no other activity gives the ", what,
           " that their words also name, so that visit has none unless you give it some (", ...length(), "): ",
           paste(c(...), collapse = "; "), ".")
  }
  a <- function(name, ...) list(name = name, collects = list(...))
  both <- a("Vital signs, chemistry and ECG")
  child <- a("Child-Pugh score", "Albumin", "Total Bilirubin")
  expect_identical(
    notes(a("Vital signs and 12-lead ECG"), both, child, a("ECG", "Heart rate", "Blood pressure"), a("Body weight (digital scale)")),
    c(says("vital signs", "Vital signs and 12-lead ECG", both$name, "ECG", "Body weight (digital scale)"),
      says("lab tests", both$name, child$name))
  )
  # Each kind for itself: what another activity gives at the visit is not lost.
  vitals <- list(name = "Vital signs")
  labs <- list(name = "Hematology")
  expect_identical(notes(both, child, vitals), says("lab tests", both$name, child$name))
  expect_identical(notes(both, child, labs), says("vital signs", both$name))
  expect_length(notes(both, child, labs, vitals), 0)
  # A lab activity that says no tests gives none.
  expect_identical(notes(child, list(name = "Laboratory")), says("lab tests", child$name))
  # One visit without is enough.
  expect_length(notes(both, vitals, labs, schedule = list(v1 = list("a1", "a2", "a3"), v2 = list("a2"))), 0)
  expect_identical(notes(both, vitals, labs, schedule = list(v1 = list("a1", "a2", "a3"), v2 = list("a1", "a3"))), says("vital signs", both$name))
  # Whole words that name a measurement.
  for (x in list(
    a("St. George's Respiratory Questionnaire (SGRQ)"), a("Chronic Respiratory Questionnaire"), a("SF-36", "Physical functioning", "Vitality"),
    a("Vitality scale"), a("Weighted pain score"), a("Impact of Weight questionnaire"), a("ECG prior to PK blood sample"), a("MMSE"),
    a("12-lead ECG", "Heart rate"), a("ECG at rest", "Heart-rate", "QTcF"), a("Mood score", "Blood", "Pressure"),
    # A domain that is given, also null, is the file's own word.
    list(name = "Vital signs and ECG", domain = NULL), list(name = "Pulse scale", domain = "QS")
  )) expect_length(notes(x), 0)
  for (x in list(a("Pulse and pain score"), a("Dyspnea scale", "Respiratory rate"), a("Pain score", "HEART-RATE"), a("ECG and vital sign"))) {
    expect_identical(notes(x), says("vital signs", x$name))
  }
  for (x in list(a("MELD score", "Total Bilirubin", "Creatinine", "INR"), a("Fatigue score", "Hemoglobin (g/dL)"), a("ECG and labs"))) {
    expect_identical(notes(x), says("lab tests", x$name))
  }
  long <- notes(list(name = paste("ECG and body weight", strrep("n", 3000))))
  expect_lt(nchar(long), 1300)
  # The rows are as they were: the ECG, and no vital signs.
  p <- small_list()
  p$activities <- list(list(id = "a1", name = "Vital signs and ECG"))
  p$schedule <- list(v1 = list("a1"))
  r <- ds_protocol(p)$reference
  expect_identical(list(r$visit_ecgs$ecg_visit, "VS" %in% r$visit_forms$form), list("Screening", FALSE))
})

test_that("a visit plan of your own needs its own ECG and score visits where the protocol has some", {
  p <- small_list()
  p$activities <- list(list(id = "a1", name = "Vital signs", domain = "VS"), list(id = "a2", name = "12-lead ECG"), list(id = "a3", name = "MMSE"))
  p$schedule <- list(v1 = list("a1"), v2 = list("a1", "a3"), v3 = list("a2"))
  own <- list(visit_plan = ds_reference("visit_plan"), visit_forms = ds_reference("visit_forms"),
              pk_samples = ds_reference("pk_samples"), visit_labs = data.frame())
  run <- function(...) ds_run(list(n_participants = 6, n_sites = 1), protocol = p, reference = c(own, list(...)))
  expect_error(run(), "^visit_ecgs names the visit Week 2, which visit_plan does not have\\.$")
  expect_error(run(visit_ecgs = data.frame()), "^visit_scores names the visit Baseline, which visit_plan does not have\\.$")
  r <- run(visit_ecgs = data.frame(), visit_scores = data.frame())
  on.exit(ds_close(r))
  expect_true(all(ds_table(r, "raw_visit")$foldername %in% own$visit_plan$visit_name))
  expect_equal(nrow(ds_table(r, "raw_eg")), 0)
})

test_that("an arm is a name, or a name and its weight", {
  with_arms <- function(...) {
    p <- small_list()
    p$arms <- list(...)
    ds_protocol(p)
  }
  p <- with_arms("Placebo", list(name = " Drug ", weight = 2), list(name = "Half", weight = 0.5), list(name = "Plain"))
  expect_identical(p$reference$arms, data.frame(
    arm_n = 1:4, arm_name = c("Placebo", "Drug", "Half", "Plain"), arm_weight = c(1, 2, 0.5, 1)
  ))
  expect_false(any(grepl("randomization ratio", p$notes)))
  expect_match(with_arms("A", list(name = "B"))$notes, "no randomization ratio", all = FALSE)
  for (w in list("2", TRUE, list(1))) {
    expect_error(with_arms("A", list(name = "B", weight = w)), "^The arm B needs a weight that is a number\\.$")
  }
  expect_error(ds_run(protocol = with_arms("A", list(name = "B", weight = 0))), "^The arm B needs a weight above 0")
})

test_that("YAML and JSON files and lists give the same settings", {
  y <- tempfile(fileext = ".yaml")
  yaml::write_yaml(small_list(), y)
  expect_identical(ds_protocol(y), ds_protocol(small))
  expect_identical(ds_protocol(small_list()), ds_protocol(small))
  # A YAML file never runs code.
  writeLines(c("format: study.builder/protocol/1", "visits:", "- id: v1", "  name: !expr stop('ran')", "  day: 1"), y)
  expect_error(ds_protocol(y), "^The protocol file could not be read: line 4 holds a tag \\(!\\); write the value without it, or put a text that starts with ! in quotes\\.$")
})

test_that("hostile names are stored as written and change nothing else", {
  bad <- test_path("fixtures", "protocol_hostile.json")
  given <- jsonlite::read_json(bad)
  a <- ds_run(list(n_participants = 40, n_sites = 3), seed = 5, protocol = bad)
  b <- ds_run(list(n_participants = 40, n_sites = 3), seed = 5, protocol = small)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  name <- vapply(given$visits, function(v) v$name, "")
  expect_setequal(ds_table(a, "raw_visit")$foldername, name)
  expect_setequal(ds_table(a, "raw_randomization")$arm, unlist(given$arms))
  st <- ds_table(a, "raw_study")
  expect_identical(c(st$protocol_title, st$protocol_indication, st$phase), c(given$title, given$indication, given$phase))
  expect_identical(DBI::dbListTables(a$con), DBI::dbListTables(b$con))
  # The same study under other names: a visit's draws follow its name, and
  # everything that is not of a visit is the same.
  of_visits <- c(
    "raw_visit", "raw_vs", "raw_lb", "raw_eg", "raw_qs", "raw_overallresponse", "raw_sdrgcomp", "raw_dataent", "raw_datachg", "raw_query"
  )
  expect_identical(nrow(ds_table(a, "raw_visit")), nrow(ds_table(b, "raw_visit")))
  for (t in setdiff(names(a$workflows$tables), of_visits)) {
    x <- ds_table(a, t)
    y <- ds_table(b, t)
    same <- setdiff(names(x), c(
      "studyid", "project", "protocol_number", "protocol", "study_id", "foldername", "instancename", "visnam", "arm",
      "subjectid", "phase", "protocol_title", "protocol_indication", "timeontreatment", "trt_end_dt"
    ))
    expect_identical(x[same], y[same], info = t)
  }
  shot <- ds_snapshot(a, "2024-12-31")
  expect_true(all(shot$Raw_VISIT$foldername %in% name))
})

test_that("a protocol that cannot be used says why in one sentence", {
  bad <- function(says, change) {
    p <- small_list()
    p <- change(p)
    expect_error(ds_run(protocol = p), says)
  }
  expect_error(ds_protocol("nowhere.json"), "^There is no protocol file called nowhere\\.json\\.$")
  expect_error(ds_protocol(list(a = 1)), "^This is not a protocol of the format study\\.builder/protocol/1\\.$")
  bad("^This is not a protocol", function(p) replace(p, "format", "study.builder/protocol/2"))
  bad("^The protocol has no visits\\.$", function(p) replace(p, "visits", list(list())))
  bad("^The visit Week 6 needs a study day, in whole days\\.$", function(p) {
    p$visits[[1]]$day <- NULL
    p
  })
  bad("^The visit Week 6 is on study day 0", function(p) {
    p$visits[[1]]$day <- 0
    p
  })
  bad("^There is more than one visit called Baseline\\.$", function(p) {
    p$visits[[1]]$name <- "Baseline"
    p
  })
  bad("^A study needs at least one arm\\.$", function(p) replace(p, "arms", list(list())))
  bad("^There is more than one arm called Placebo\\.$", function(p) replace(p, "arms", list(list("Placebo", "Placebo"))))
  bad("names the activity zz, which the protocol does not have\\.$", function(p) {
    p$schedule$v1 <- list("zz")
    p
  })
  bad("^The schedule names the visit id zz", function(p) {
    p$schedule$zz <- list("a1")
    p
  })
  bad("^Reference table visit_plan, row 5: visit_before must be a whole number\\.$", function(p) {
    p$visits[[1]]$before <- "3"
    p
  })
  bad("^The visit Week 6 needs a window", function(p) {
    p$visits[[1]]$before <- -3
    p
  })
  expect_error(ds_run(list(enroll_months = 1), protocol = small), "^Enrollment is too short for the screening")
})

test_that("a name given twice in a JSON file counts the last time, as in JavaScript", {
  p <- ds_protocol(json_file(small_text('"day": 71', '"day": 29, "day": 71')))
  expect_identical(p, ds_protocol(small))
  p <- ds_protocol(json_file(small_text('"v5": ["a2"]', '"v5": ["a2"], "v5": ["a6"]')))
  forms <- p$reference$visit_forms
  expect_identical(forms$form[forms$form_visit == "Week 10"], c("VISIT", "LB", "DS"))
  p <- ds_protocol(json_file(small_text('"visits": [', '"visits": [], "visits": [')))
  expect_identical(p, ds_protocol(small))
})

test_that("text that cannot be stored is refused", {
  says <- "^The protocol holds a character that cannot be stored\\.$"
  for (bad in c("\\u0000", "\\ud800", "\\udc00", "\\ud83d\\ud83d\\ude00", "\\ude00\\ud83d", "\\uffff")) {
    expect_error(ds_protocol(json_file(small_text('"Low dose"', paste0('"Low', bad, 'dose"')))), says, info = bad)
    expect_error(ds_protocol(json_file(small_text('"source"', paste0('"sou', bad, 'rce"')))), says, info = bad)
  }
  # A whole pair, and a backslash before the letters, are text like any other.
  arm <- function(text) ds_protocol(json_file(small_text('"Low dose"', text)))$reference$arms$arm_name[[2]]
  expect_identical(arm('"\\ud83d\\ude00"'), "\U0001F600")
  expect_identical(arm('"\\\\u0000 \\\\ud800"'), "\\u0000 \\ud800")
  f <- tempfile(fileext = ".json")
  writeBin(c(charToRaw(small_text()), as.raw(0)), f)
  expect_error(ds_protocol(f), "^The protocol file could not be read: it holds a NUL character\\.$")
  writeBin(c(charToRaw(small_text()), as.raw(0xff)), f)
  expect_error(ds_protocol(f), "^The protocol file could not be read: it is not UTF-8 text\\.$")
})

test_that("a very long text is refused, and a long one is read", {
  long <- function(n) paste0('"A', strrep(" ", n), 'B"')
  p <- ds_protocol(json_file(small_text('"A made-up protocol for tests"', long(9998))))
  expect_equal(nchar(p$params$study_title), 10000)
  expect_error(ds_protocol(json_file(small_text('"A made-up protocol for tests"', long(9999)))),
               "^The protocol holds a text of more than 10,000 characters\\.$")
  # A long name is cut short in a message, which keeps its end.
  expect_error(ds_protocol(json_file(small_text('"name": "Baseline", "epoch": "Treatment", "day": 1', paste0('"name": "', strrep("x", 9000), '"')))),
               "^The visit x{200}\\.\\.\\. needs a study day, in whole days\\.$")
})

test_that("a visit or an activity without an id is refused", {
  expect_error(ds_protocol(json_file(small_text('"id": "v2", "name"', '"name"'))), "^The visit Baseline has no id\\.$")
  expect_error(ds_protocol(json_file(small_text('"id": "v2", "name": "Baseline"', '"id": " "'))),
               "^A visit of the protocol has no id\\.$")
  expect_error(ds_protocol(json_file(small_text('"id": "a2", "name"', '"id": 2, "name"'))),
               "^The activity Vital signs has no id\\.$")
})

test_that("of several wrong names the first by code point is the one named", {
  expect_error(ds_protocol(json_file(small_text('"schedule": {', '"schedule": { "zz": [], "7": [], "Z": [],'))),
               "^The schedule names the visit id 7, which")
})

test_that("a protocol without arms says so, and runs once it is given some", {
  p <- ds_protocol(json_file(small_text('["Placebo", "Low dose", "High dose"]', "[]")))
  expect_match(p$notes, "^The protocol has no arms, so the study cannot run until", all = FALSE)
  expect_error(ds_run(protocol = p), "^A study needs at least one arm\\.$")
  r <- ds_run(list(n_participants = 5, n_sites = 1), protocol = p,
              reference = list(arms = data.frame(arm_name = "Drug", arm_weight = 1)))
  ds_close(r)
  expect_s3_class(r, "sim_data_run")
})

test_that("a plan too far away is refused with the sentence about it", {
  far <- "^The visit Week 10 is planned more than 100 years from first dose\\.$"
  expect_error(ds_run(protocol = json_file(small_text('"day": 71', '"day": 2147483647'))), far)
  expect_error(ds_run(protocol = json_file(small_text('"day": 71, "before": 7, "after": 7', '"day": 71, "after": 2147483647'))), far)
  expect_error(ds_run(protocol = json_file(small_text('"day": 71', '"day": 36500'))),
               "^To reach the last planned visit the study would have to run for more than 240 months\\.")
  expect_error(
    ds_run(list(study_end = "last_visit"), reference = list(visit_plan = within(ds_reference("visit_plan"), visit_gaps[8] <- 1e8))),
    "^The visit Follow-up is planned more than 100 years from first dose\\.$"
  )
})

test_that("lists have a limit, and long ones are read quickly", {
  p <- small_list()
  p$activities[[3]]$collects <- as.list(paste("Presence", 1:5000))
  took <- system.time(read <- ds_protocol(p))[["elapsed"]]
  expect_match(read$notes, "not a number \\(5000\\)", all = FALSE)
  expect_lt(took, 20)
  p$activities[[3]]$collects[[5001]] <- "HIV"
  expect_error(ds_protocol(p), "^What the activity Chemistry panel tests collects must be a list of at most 5,000\\.$")
  p <- small_list()
  p$activities <- c(p$activities, lapply(1:5, function(i) {
    list(id = paste0("b", i), name = "More", domain = "LB", collects = as.list(paste0("t", i, "x", 1:5000)))
  }))
  p$schedule$v5 <- as.list(paste0("b", 1:5))
  expect_error(ds_protocol(p), "^The protocol asks for more than 20,000 lab tests, counted at every visit\\.$")
  # Scores too: 5,000 at a visit, at five visits.
  p <- small_list()
  n <- 5000 - length(p$activities)
  p$activities <- c(p$activities, lapply(seq_len(n), function(i) list(id = paste0("s", i), name = paste("Score", i))))
  for (v in names(p$schedule)[1:4]) p$schedule[[v]] <- as.list(paste0("s", seq_len(n)))
  expect_equal(nrow(ds_protocol(p)$reference$visit_scores), 4 * n)
  p$schedule[[5]] <- as.list(paste0("s", seq_len(n)))
  expect_error(ds_protocol(p), "^The protocol asks for more than 20,000 scores, counted at every visit\\.$")
})

test_that("a NUL in a YAML file is refused too", {
  y <- function(name) {
    f <- tempfile(fileext = ".yaml")
    writeLines(c("format: study.builder/protocol/1", "arms: [Drug]", "visits:", "- id: v1", paste0("  name: ", name), "  day: 1"), f)
    f
  }
  for (nul in c("\\0", "\\x00", "\\u0000", "\\U00000000", "\\\\\\0")) {
    expect_error(ds_protocol(y(paste0('"Low', nul, 'dose"'))), "^The protocol holds a character that cannot be stored\\.$", info = nul)
  }
  expect_identical(ds_protocol(y('"Low\\\\0 \\x41"'))$reference$visit_plan$visit_name, "Low\\0 A")
})
