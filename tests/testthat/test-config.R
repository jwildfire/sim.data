fixture <- function(name) test_path("fixtures", name)
whole <- fixture("study_all-parts.yaml")
# Loaded once: that is most of the time a small file takes to read.
shared <- ds_workflows()
ds_config <- function(config) sim.data::ds_config(config, shared)

# A study file with the lines given after its head, in a folder of its own.
study_file <- function(..., name = "study.yaml", head = c("format: study.portfolio/study/1", "id: small-1", "origin: simulated", "seed: 5")) {
  f <- file.path(withr_dir(), name)
  writeLines(enc2utf8(c(head, ...)), f, useBytes = TRUE)
  f
}
withr_dir <- function() {
  d <- tempfile("study")
  dir.create(d)
  d
}
tables_of <- function(r) {
  nms <- setdiff(DBI::dbListTables(r$con), "event_log")
  stats::setNames(lapply(nms, function(t) {
    df <- DBI::dbReadTable(r$con, t)
    df[do.call(order, unname(as.list(df))), , drop = FALSE]
  }), nms)
}
expect_same_study <- function(a, b) {
  a <- tables_of(a)
  b <- tables_of(b)
  expect_identical(names(a), names(b))
  for (t in names(a)) expect_equal(a[[t]], b[[t]], ignore_attr = "row.names", tolerance = 0, info = t)
}

test_that("each study file of the tests is read as kept", {
  files <- study_fixtures(test_path("fixtures"))
  expect_length(files, 17)
  kept <- jsonlite::read_json(fixture("study_files.json"))
  expect_equal(jsonlite::parse_json(study_files_json(files)), kept)
})

test_that("the settings of a study file are one list, in the package's order", {
  x <- ds_settings(whole)
  p <- ds_params(shared)
  t <- ds_params(shared, tables = TRUE)
  expect_identical(names(x), c("name", "group", "kind", "label", "unit", "value", "start", "from", "planned", "departs"))
  expect_true(all(vapply(x, is.character, TRUE)))
  for (key in c("name", "group", "label")) expect_identical(x[[key]], c(p[[key]], t[[key]]))
  expect_identical(x$unit, c(p$unit, rep(NA, nrow(t))))
  expect_identical(x$kind, rep(c("setting", "table"), c(nrow(p), nrow(t))))
  expect_identical(ds_settings(ds_config(whole)), x)
  # A file that sets nothing: every value is the default, as ds_params() writes it.
  bare <- list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1)
  x <- ds_settings(bare, shared)
  expect_identical(x$value[-1], c(p$default[-1], vapply(ds_reference(workflows = shared), function(r) as.character(nrow(r)), "", USE.NAMES = FALSE)))
  expect_identical(x$start, x$value)
  expect_identical(x$from, c("study file", rep("default", nrow(x) - 1)))
  expect_true(all(is.na(x$planned)) && all(is.na(x$departs)))
  # What a run cannot use is refused with the same sentences.
  expect_error(ds_settings(utils::modifyList(bare, list(conduct = list(n_sites = 0)))), "^Parameter n_sites must be from 1 to 5000\\.$")
  expect_error(ds_settings(utils::modifyList(bare, list(protocol = list(file = jsonlite::read_json(fixture("protocol_small.json"))), conduct = list(screen_fail_rate = 1)))),
    "^With a screen_fail_rate of 1 nobody is enrolled")
})

test_that("the list says where a value comes from, what it was, and what it departs from", {
  row <- function(name, value, start, from, planned = NA, departs = NA) {
    got <- as.list(x[x$name == name, c("value", "start", "from", "planned", "departs")])
    expect_identical(got, lapply(list(value = value, start = start, from = from, planned = planned, departs = departs), as.character), info = name)
  }
  x <- ds_settings(fixture("study_changed-settings.yaml"))
  # Not a change: the study's own id, and values that the study has without the file's line.
  row("study_id", "changed-settings", "changed-settings", "study file")
  row("indication", "Gout", "Gout", "study file", "Gout")
  row("visit_gap_days", "28", "28", "study file")
  row("arms", 3, 3, "study file", 3)
  # The default, and without it enough are screened for the 90 planned.
  row("n_participants", "100", "120", "study file", NA, "default")
  row("phase", "P3", "P2", "study file", "P2", "protocol")
  row("visit_ecgs", 0, 2, "study file", 2, "protocol")
  # The protocol names no therapeutic area, and the study record then has none.
  row("therapeutic_area", "Rheumatology", "", "study file", NA, "default")
  row("study_title", "A made-up protocol for tests", "A made-up protocol for tests", "protocol", "A made-up protocol for tests")
  # Months in the file end the study by them, and not at the last visit.
  row("months", "3", NA, "study file", NA, "default")
  # That is no change of its own: no protocol says what ends the study.
  row("study_end", "months", "months", "default")
  row("enroll_months", "3", "3", "worked out")
  row("n_sites", "10", "10", "default")
  # The rows that the run adds for outliers are not the file's.
  row("outliers", "few", "none", "study file", NA, "default")
  row("site_traits", 0, 0, "default")

  # What is left without a setting need not be a study that runs.
  x <- ds_settings(fixture("study_settings-that-go-together.yaml"))
  row("months", "24", "12", "study file", NA, "default")
  row("dropout_rate", "0.96", "0.15", "study file", NA, "default")
  row("conmed_dup_rate", "0.0000001", "0", "study file", NA, "default")
  row("arms", 2, 2, "study file")

  # Other rows depart also when there are as many.
  p <- jsonlite::read_json(fixture("protocol_small.json"))
  file <- function(...) list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1, protocol = list(file = p, ...))
  arms <- lapply(c("Placebo", "Low dose", "Highest dose"), function(a) list(arm_name = a, arm_weight = 1))
  x <- ds_settings(file(arms = arms), shared)
  row("arms", 3, 3, "study file", 3, "protocol")
  row("months", NA, NA, "worked out")
  row("study_end", "last_visit", "last_visit", "protocol")
  row("pk_samples", 0, 0, "protocol")
  row("n_participants", "120", "120", "worked out")
  # Also when what is worked out is the default.
  p$participants <- 75
  x <- ds_settings(file(), shared)
  row("n_participants", "100", "100", "worked out")
  p$participants <- NULL
  x <- ds_settings(file(n_planned = 30), shared)
  row("n_participants", "40", "40", "worked out")
  row("n_planned", "30", "0", "study file", NA, "default")
  x <- ds_settings(file(), shared)
  row("n_participants", "100", "100", "default")
  # A protocol says nothing of PK samples, nor of arms when it names none.
  pk <- ds_reference("pk_samples", shared)
  x <- ds_settings(file(pk_samples = pk), shared)
  row("pk_samples", nrow(pk), 0, "study file", NA, "default")
  x <- ds_settings(file(pk_samples = pk[1:2, ]), shared)
  row("pk_samples", 2, 0, "study file", NA, "default")
  p$arms <- NULL
  x <- ds_settings(file(arms = arms), shared)
  row("arms", 3, 0, "study file", NA, "default")
  # Too many would have to be screened without the number in the file.
  p$participants <- 900000
  x <- ds_settings(c(file(), list(conduct = list(n_participants = 50))), shared)
  row("n_participants", "50", NA, "study file", NA, "default")
})

test_that("a default in the file departs where the study would have another value without it", {
  p <- jsonlite::read_json(fixture("protocol_small.json"))
  departs <- function(conduct = list(), ..., file = p, findings = list()) {
    x <- ds_settings(list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1,
      protocol = list(file = file, ...), conduct = conduct, findings = findings), shared)
    x <- x[!is.na(x$departs), ]
    stats::setNames(x$departs, x$name)
  }
  # A protocol alone, or none, changes nothing.
  expect_length(departs(), 0)
  expect_length(departs(file = NULL), 0)
  # The study would run to the last visit.
  expect_identical(departs(list(months = 12)), c(months = "default"))
  expect_identical(departs(list(study_end = "months")), c(study_end = "default"))
  # 90 are planned, which needs 120.
  expect_identical(departs(list(n_participants = 100)), c(n_participants = "default"))
  expect_length(departs(list(n_participants = 120)), 0)
  p$participants <- 900000
  expect_identical(departs(list(n_participants = 100)), c(n_participants = "default"))
  p$participants <- 90
  # The rows of the package over a protocol that says nothing of them, or something else.
  pk <- ds_reference("pk_samples", shared)
  expect_identical(departs(pk_samples = pk), c(pk_samples = "default"))
  expect_identical(departs(visit_plan = ds_reference("visit_plan", shared), visit_forms = list(), visit_labs = list(),
    visit_ecgs = list(), visit_scores = list()),
    c(visit_ecgs = "protocol", visit_forms = "protocol", visit_labs = "protocol", visit_plan = "protocol"))
  p$arms <- NULL
  expect_identical(departs(arms = ds_reference("arms", shared)), c(arms = "default"))
  # The protocol names no therapeutic area, and the study record then has none.
  expect_identical(departs(therapeutic_area = "Oncology"), c(therapeutic_area = "default"))
  # Defaults that the study has anyway, with a protocol and without one.
  expect_length(departs(list(dropout_rate = 0.15, screen_fail_rate = 0.25), visit_gap_days = 28, findings = list(ie_violation_rate = 0.05)), 0)
  expect_length(departs(list(months = 12, study_end = "months", n_participants = 100, enroll_months = 6), pk_samples = pk,
    therapeutic_area = "Oncology", findings = list(ie_violation_rate = 0.05), file = NULL), 0)
  # An enrollment that is cut to the length of the study, written out or not.
  expect_identical(departs(list(months = 3), file = NULL), c(months = "default"))
  expect_identical(departs(list(months = 3, enroll_months = 3), file = NULL), c(months = "default"))
})

test_that("a long number that R reads a little off is no change, and one that differs in 15 digits is", {
  departs <- function(protocol, study) {
    f <- study_file("protocol:", "  file: p.json", "  arms:", paste0("    - {arm_name: A, arm_weight: ", study, "}"))
    writeLines(paste0('{"format": "study.builder/protocol/1", "visits": [{"id": "v1", "day": 1}], "arms": [{"name": "A", "weight": ', protocol, "}]}"),
      file.path(dirname(f), "p.json"))
    x <- ds_settings(f, shared)
    x$departs[x$name == "arms"]
  }
  expect_identical(departs("0.9090909090909091", "0.9090909090909091"), NA_character_)
  expect_identical(departs("2.97", "2.9699999999999998"), NA_character_)
  expect_identical(departs("999999999999999", "999999999999998"), "protocol")
  expect_identical(departs("0.000100000000000001", "0.0001"), "protocol")
})

test_that("a study file holds a whole study", {
  x <- ds_config(whole)
  expect_s3_class(x, "sim_data_config")
  expect_identical(x$id, "demo-301")
  expect_identical(x$seed, "301")
  expect_identical(x$params$start_dt, "2023-02-01")
  expect_identical(x$params$dropout_rate, 0.1)
  expect_s3_class(x$protocol, "sim_data_protocol")
  expect_output(print(x), "demo-301, seed 301")
  expect_identical(ds_config(x), x)

  r <- ds_run(config = whole)
  by_hand <- ds_run(
    list(
      study_id = "demo-301", phase = "Phase 3", n_participants = 60, n_sites = 6, start_dt = "2023-02-01",
      enroll_months = 4, screen_fail_rate = 0.2, dropout_rate = 0.1, ie_violation_rate = 0.1, conmed_dup_rate = 0
    ),
    seed = 301, protocol = fixture("protocol_small.json"),
    reference = list(arms = data.frame(arm_name = c("Placebo", "Low dose"), arm_weight = c(1, 2.5)))
  )
  on.exit({
    ds_close(r)
    ds_close(by_hand)
  })
  expect_same_study(r, by_hand)
  st <- ds_table(r, "raw_study")
  expect_identical(st$protocol_number, "demo-301")
  # The file wins over the protocol, and the protocol over the defaults.
  expect_identical(st$phase, "Phase 3")
  expect_identical(st$protocol_title, x$protocol$params$study_title)
  expect_setequal(ds_table(r, "raw_randomization")$arm, c("Placebo", "Low dose"))
  # The arguments of the call win over the file.
  x <- study_settings(list(n_sites = 2, months = 9), list(arms = list(list(arm_name = "One", arm_weight = 1))), NULL, shared, x)
  expect_identical(x$values$n_sites, 2L)
  expect_identical(x$values$months, 9L)
  expect_identical(x$values$study_end, "months")
  expect_length(x$workflows$reference$arms$rows, 1)
})

test_that("the seed of the file is used unless the call gives one", {
  f <- study_file("conduct: {n_participants: 12, n_sites: 2}")
  quoted <- study_file("conduct: {n_participants: 12, n_sites: 2}",
    head = c("format: study.portfolio/study/1", "id: small-1", "origin: simulated", "seed: '5'"))
  a <- ds_run(config = f, workflows = shared)
  b <- ds_run(config = quoted, workflows = shared)
  one <- ds_run(config = f, seed = 1, workflows = shared)
  on.exit(lapply(list(a, b, one), ds_close))
  expect_same_study(a, b)
  expect_identical(a$seed, "5")
  expect_identical(one$seed, "1")
  expect_length(a$notes, 0)
})

test_that("a protocol given in the call stands in for the file's whole protocol part", {
  other <- fixture("protocol_full.json")
  p <- ds_protocol(other, shared)
  # One study by hand; one written in full, from another protocol; and one
  # that names a protocol file which is not there.
  r <- ds_run(list(study_id = "full-1", n_sites = 3, dropout_rate = 0.3, n_participants = 25, product = "Old"),
    seed = 6, protocol = fixture("protocol_small.json"), workflows = shared)
  full <- file.path(withr_dir(), "full-1.yaml")
  ds_write_config(r, full)
  ds_close(r)
  gone <- study_file("protocol: {file: gone.json, phase: P9, visit_gap_days: 7}", "conduct: {n_participants: 25, n_sites: 3, dropout_rate: 0.3}",
    "findings: {ie_violation_rate: 0.5}")
  expect_error(ds_config(gone), "a protocol file that is not there")
  said <- "^The protocol given in the call stands in for the study file's whole protocol part: the protocol file it names, and every setting and table there\\.$"
  for (f in list(whole, full, gone, ds_config(full))) {
    r <- ds_run(config = f, protocol = other, workflows = shared)
    id <- if (is.character(f)) read_document(f, "study")$id else f$id
    # Nothing of the protocol part is left, and the rest of the file is.
    expect_identical(r$params[names(p$params)], utils::modifyList(p$params, list(study_id = id)))
    expect_identical(r$params$visit_gap_days, 28L)
    for (t in names(p$reference)) {
      rows <- reference_df(r$workflows$reference[[t]])
      if (nrow(rows)) expect_equal(rows, p$reference[[t]], ignore_attr = TRUE, info = t) else expect_equal(nrow(p$reference[[t]]), 0, info = t)
    }
    expect_setequal(ds_table(r, "raw_visit")$foldername, p$reference$visit_plan$visit_name)
    expect_match(r$notes, said, all = FALSE)
    expect_true(all(p$notes %in% r$notes))
    # How many are screened is the file's, and so is the length, if it says one.
    expect_match(r$notes, if (identical(f, whole)) "^The study file sets n_participants, so 60 are screened\\.$" else
      "^The study file sets n_participants, so 25 are screened\\.$", all = FALSE)
    expect_false(any(grepl("sets months", r$notes)))
    expect_identical(r$params$n_sites, if (identical(f, whole)) 6L else 3L)
    expect_identical(r$params$dropout_rate, if (identical(f, whole)) 0.1 else 0.3)
    expect_identical(r$params$ie_violation_rate, if (identical(f, whole)) 0.1 else if (identical(f, gone)) 0.5 else 0.05)
    expect_identical(r$seed, if (identical(f, whole)) "301" else if (identical(f, gone)) "5" else "6")
    ds_close(r)
  }
  # What else is given in the call still wins over everything.
  s <- study_settings(list(phase = "P4", n_sites = 2), list(arms = data.frame(arm_name = "One", arm_weight = 1)), other, shared, ds_config(whole))
  expect_identical(s$values$phase, "P4")
  expect_identical(s$values$n_sites, 2L)
  expect_length(s$workflows$reference$arms$rows, 1)
  # Nothing is said when the file says nothing there.
  s <- study_settings(list(), list(), other, shared, ds_config(study_file("protocol: {study_id: small-1}", "conduct: {n_sites: 2}")))
  expect_false(any(grepl("stands in", s$notes)))
  expect_identical(s$values$study_id, "small-1")
})

test_that("a run says when the study file still sets the size or the length beside a protocol in the call", {
  protocol <- fixture("protocol_small.json")
  notes <- function(file, params = list(), protocol. = protocol) {
    n <- study_settings(params, list(), protocol., shared, ds_config(file))$notes
    n[startsWith(n %||% character(), "The study file sets")]
  }
  size <- "The study file sets n_participants, so 30 are screened."
  length <- "The study file sets months, so the study ends at 9 months, also when the protocol's last visit is later."
  f <- study_file("conduct: {n_participants: 30, months: 9}")
  expect_identical(notes(f), c(size, length))
  # Not what the call sets itself, nor what the file does not say.
  expect_identical(notes(f, list(n_participants = 40)), length)
  expect_identical(notes(f, list(months = 7)), size)
  expect_identical(notes(f, list(study_end = "last_visit")), size)
  expect_length(notes(study_file("conduct: {n_sites: 2}")), 0)
  expect_length(notes(study_file("conduct: {study_end: last_visit}")), 0)
  # Without a number, the study ends at the default one.
  g <- study_file("conduct: {study_end: months}")
  expect_identical(notes(g), "The study file sets study_end, so the study ends at 12 months, also when the protocol's last visit is later.")
  expect_length(notes(g, list(study_end = "last_visit")), 0)
  # A file that holds its own protocol, or none, is one study: nothing to say.
  expect_length(notes(f, protocol. = NULL), 0)
  # The file ds_write_config() writes holds every setting.
  g <- file.path(withr_dir(), "all.yaml")
  ds_write_config(f, g, shared)
  expect_identical(notes(g), c(size, length))
})

test_that("a protocol study in a file with no number screens enough for the number planned", {
  f <- study_file("protocol: {file: p.json}", "conduct: {screen_fail_rate: 0.1}")
  file.copy(fixture("protocol_small.json"), file.path(dirname(f), "p.json"))
  s <- study_settings(list(), list(), NULL, shared, ds_config(f))
  expect_identical(s$values$n_participants, 100L)
  expect_match(s$notes, "so 100 are screened\\. That enrolls about the number planned: a few more or fewer, by chance\\.$", all = FALSE)
})

test_that("a file that is not a study for sim.data stops with one sentence", {
  stops <- function(sentence, ...) expect_error(ds_config(study_file(...)), sentence, fixed = TRUE)
  stops("The setting ae_rate belongs under conduct in a study file, not under findings.", "findings: {ae_rate: 0.3}")
  stops("The setting arms belongs under protocol in a study file, not under conduct.", "conduct: {arms: []}")
  stops("The setting file belongs under protocol in a study file, not under conduct.", "conduct: {file: a.json}")
  stops("Reference table scores has no column named a.", "conduct: {scores: [{a: 1}]}")
  stops("Reference table arm_effects has no column named a.", "conduct: {arm_effects: [{a: 1}]}")
  stops("sim.data has no setting called n_people, which the study file gives under conduct.", "conduct: {n_people: 3}")
  stops("Parameter n_sites must be a whole number", "conduct: {n_sites: two}")
  stops("Parameter n_sites must be a whole number", "conduct: {n_sites: '2'}")
  stops("Parameter dropout_rate must be from 0 to 1.", "conduct: {dropout_rate: 1.5}")
  stops("Parameter enroll_months (9) must be at most months (8).", "conduct: {enroll_months: 9, months: 8}")
  stops("Reference table arms, row 1: arm_weight must be a number.", "protocol: {arms: [{arm_name: A, arm_weight: x}]}")
  stops("The study file's conduct must be a list of names and values.", "conduct: 5")
  stops("The study file's conduct must be a list of names and values.", "conduct: [1, 2]")
  stops("The study file holds a text of more than 10,000 characters.", paste0("protocol: {phase: ", strrep("x", 10001), "}"))
  for (f in list(1, "a", list(), list(format = "other"), NULL)[1:4]) expect_error(ds_config(f))
  expect_error(ds_config(c("a", "b")), "`config` must be the path of one study file.", fixed = TRUE)
  # Empty parts are nothing, and other tools' parts are not looked into.
  x <- ds_config(study_file("conduct:", "findings: {}", "protocol: []", "study: 5", "build: [1, {a: b}]", "source: yes"))
  expect_identical(x$params, list(study_id = "small-1"))
  # From a list, with dates as R knows them.
  x <- ds_config(list(
    format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1,
    protocol = list(file = jsonlite::read_json(fixture("protocol_small.json"))),
    conduct = list(start_dt = as.POSIXct("2024-03-01", tz = "UTC"))
  ))
  expect_identical(x$params$start_dt, "2024-03-01")
  expect_s3_class(x$protocol, "sim_data_protocol")
})

test_that("a protocol file named in a study file is in its folder, and errors name no folder", {
  f <- study_file("protocol: {file: p.json}")
  folder <- dirname(f)
  outside <- file.path(dirname(folder), "outside.json")
  file.copy(fixture("protocol_small.json"), outside)
  on.exit(unlink(outside))
  said <- function(path) {
    writeLines(c(readLines(f)[1:4], paste0("protocol: {file: ", jsonlite::toJSON(path, auto_unbox = TRUE), "}")), f)
    e <- tryCatch(ds_config(f), error = conditionMessage)
    expect_type(e, "character")
    expect_false(grepl(basename(folder), e, fixed = TRUE) || grepl(dirname(folder), e, fixed = TRUE), info = e)
    e
  }
  for (path in c("../outside.json", outside, "a/../../outside.json", "~/x.json", "https://example.com/p.json", "file:p.json",
                 "C:/p.json", "a\\p.json", "", " ", "a\nb")) {
    expect_match(said(path), "must name a file in the study file's own folder", info = path)
  }
  expect_match(said("p.json"), "names a protocol file that is not there: p.json.", fixed = TRUE)
  # A path too long for the system gets the same sentence, and no warning.
  for (n in c(400, 2400)) {
    expect_no_warning(e <- said(paste(rep("sub", n), collapse = "/")))
    expect_match(e, "names a protocol file that is not there: sub.", fixed = TRUE)
  }
  skip_on_os("windows")
  file.symlink(outside, file.path(folder, "link.json"))
  expect_match(said("link.json"), "must name a file in the study file's own folder")
  # One in a folder below is fine, and a USDM file says what to do.
  dir.create(file.path(folder, "below"))
  file.copy(outside, file.path(folder, "below", "p.json"))
  writeLines(sub("link.json", "below/p.json", readLines(f)), f)
  expect_s3_class(ds_config(f)$protocol, "sim_data_protocol")
  writeLines("{\"study\": {}, \"usdmVersion\": \"3.0.0\"}", file.path(folder, "usdm.json"))
  expect_match(said("usdm.json"), "This is a CDISC USDM file")
  writeLines("{", file.path(folder, "bad.json"))
  expect_match(said("bad.json"), "^The protocol file could not be read")
})

test_that("a link to a protocol file is followed first, and nothing outside the folder is asked about", {
  skip_on_os("windows")
  f <- study_file("protocol: {file: p.json}")
  folder <- dirname(f)
  out <- tempfile("outside")
  dir.create(out)
  on.exit(unlink(out, recursive = TRUE))
  file.copy(fixture("protocol_small.json"), file.path(out, "there.json"))
  link <- function(to, name) file.symlink(to, file.path(folder, name))
  read <- function(path) {
    writeLines(c(readLines(f)[1:4], paste0("protocol: {file: ", path, "}")), f)
    tryCatch(ds_config(f)$protocol, error = conditionMessage)
  }
  # Outside: the same sentence, whether or not there is a file.
  link(file.path(out, "there.json"), "there.json")
  link(file.path(out, "gone.json"), "gone.json")
  link(file.path("..", basename(out), "there.json"), "up.json")
  link(file.path("..", basename(out), "gone.json"), "up-gone.json")
  link(out, "folder")
  link("folder", "again")
  link("round.json", "round.json")
  # The folder's name with more behind it is another folder.
  beside <- paste0(folder, "-beside")
  dir.create(beside)
  on.exit(unlink(beside, recursive = TRUE), add = TRUE)
  file.copy(file.path(out, "there.json"), file.path(beside, "p.json"))
  link(file.path(beside, "p.json"), "beside.json")
  no <- read("there.json")
  expect_match(no, "^The study file's protocol\\.file must name a file in the study file's own folder")
  for (path in c("gone.json", "up.json", "up-gone.json", "folder/there.json", "folder/gone.json", "folder", "again/there.json",
                 "round.json", "beside.json")) {
    expect_identical(read(path), no, info = path)
  }
  # Inside, a link is followed and what it leads to is read.
  file.copy(file.path(out, "there.json"), file.path(folder, "p.json"))
  dir.create(file.path(folder, "below"))
  link("p.json", "relative.json")
  link(file.path(folder, "p.json"), "absolute.json")
  link(file.path("..", "p.json"), "below/up.json")
  link("below", "down")
  link("p.json", "Pr\u00fcfplan \u8a66\u9a13.json")
  for (path in c("p.json", "./p.json", "relative.json", "absolute.json", "below/up.json", "down/up.json", "Pr\u00fcfplan \u8a66\u9a13.json")) {
    expect_s3_class(read(path), "sim_data_protocol")
    # What is read is what was checked.
    expect_identical(file_inside(path, folder), normalizePath(file.path(folder, "p.json")), info = path)
  }
  file.copy(file.path(out, "there.json"), file.path(folder, "Pr\u00fcf.json"))
  expect_s3_class(read("Pr\u00fcf.json"), "sim_data_protocol")
  expect_identical(read("down/../p.json"), no)
  # Missing inside, itself or behind a link, and a folder in its place.
  link("missing.json", "to-missing.json")
  for (path in c("missing.json", "to-missing.json", "below/missing.json", "below", "down")) {
    expect_identical(read(path), paste0("The study file names a protocol file that is not there: ", basename(path), "."), info = path)
  }
})

test_that("a study file runs no code and is read within limits", {
  expect_error(ds_config(study_file("conduct: {n_sites: !expr stop('ran')}")), "^The study file could not be read: line 5 holds a tag \\(!\\)")
  expect_error(ds_config(study_file("conduct: {n_sites: 2, n_sites: 3}")), "Duplicate map key")
  expect_error(ds_config(study_file(paste0("conduct: ", strrep("[", 3e4)))), "nested too deeply")
  expect_error(ds_config(study_file(paste0("conduct: ", strrep("- ", 2e4)))), "nested too deeply")
  bomb <- c("study:", "  a0: &a0 [x,x,x,x,x,x,x,x,x,x]",
    sprintf("  a%d: &a%d [%s]", 1:9, 1:9, vapply(0:8, function(i) paste(rep(paste0("*a", i), 10), collapse = ","), "")))
  expect_error(ds_config(study_file(bomb)), "holds an anchor \\(&\\)")
  f <- study_file()
  writeBin(c(readBin(f, "raw", 1e4), as.raw(0)), f)
  expect_error(ds_config(f), "holds a NUL character")
  f <- study_file("protocol: {phase: \"a\\0b\"}")
  expect_error(ds_config(f), "holds a character that cannot be stored")
  expect_error(ds_config(study_file("protocol: {phase: \"a\u2028b\"}")), "holds a rare line break")
  expect_identical(ds_config(study_file("protocol: {phase: \"a\\u2028b\"}"))$params$phase, "a\u2028b")
  f <- study_file()
  writeBin(c(readBin(f, "raw", 1e4), charToRaw("study: "), as.raw(0xff)), f)
  expect_error(ds_config(f), "is not UTF-8 text")
  f <- file.path(dirname(f), "gone.yaml")
  expect_error(ds_config(f), "^There is no study file called gone.yaml\\.$")
})

test_that("the plain words of YAML are read by the rules of YAML 1.2", {
  p <- ds_config(study_file(
    "protocol: {phase: yes, study_title: 2024-01-01, product: 1:30, indication: off}",
    "conduct: {start_dt: 2024-02-29, n_sites: 12, n_participants: +20, dropout_rate: .25, ae_rate: 25e-2, months: 0o11}"
  ))$params
  expect_identical(p$ae_rate, 0.25)
  expect_equal(p$months, 9)
  expect_identical(p$phase, "yes")
  expect_identical(p$study_title, "2024-01-01")
  expect_identical(p$product, "1:30")
  expect_identical(p$indication, "off")
  expect_identical(p$start_dt, "2024-02-29")
  expect_equal(p$n_sites, 12)
  expect_equal(p$n_participants, 20)
  expect_equal(p$dropout_rate, 0.25)
  # Readers do not agree on a whole number that starts with a zero.
  expect_error(ds_config(study_file("conduct: {n_sites: 012}")), "^The study file could not be read: line 5 holds a whole number that starts with a zero")
  # A byte order mark in front is passed over.
  f <- study_file("conduct: {n_sites: 3}")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), readBin(f, "raw", 1e4)), f)
  expect_equal(ds_config(f)$params$n_sites, 3)
})

test_that("a study written to a file and read again is the same, row for row", {
  hostile <- ds_run(list(study_id = "hostile-1", n_participants = 30, n_sites = 3, dropout_rate = 1 / 3, indication = "a line\n",
      product = "a\"b\\c: {#} '\u2028\u00e9\U0001F600\n- x"),
    seed = "00012", protocol = fixture("protocol_hostile.json"))
  plain <- ds_run(list(study_id = "plain-1", n_participants = 25, n_sites = 2, enroll_months = 12), seed = 9)
  on.exit({
    ds_close(hostile)
    ds_close(plain)
  })
  dir <- withr_dir()
  for (r in list(hostile, plain)) {
    for (name in c("study.yaml", "study.json")) {
      f <- file.path(dir, paste0(r$params$study_id, "-", name))
      expect_identical(ds_write_config(r, f), f)
      again <- ds_run(config = f, workflows = shared)
      expect_same_study(r, again)
      expect_length(again$notes, 0)
      ds_close(again)
    }
  }
  # Every setting and every table is there.
  p <- ds_params()
  x <- yaml::read_yaml(file.path(dir, "plain-1-study.yaml"))
  expect_identical(names(x), c("format", "id", "origin", "seed", "protocol", "conduct", "findings"))
  expect_identical(x$seed, 9L)
  got <- c(names(x$protocol), names(x$conduct), names(x$findings))
  expect_setequal(got, c(setdiff(p$name, "study_id"), ds_params(tables = TRUE)$name))
  x <- yaml::read_yaml(file.path(dir, "hostile-1-study.yaml"))
  expect_identical(x$seed, "00012")
  expect_null(x$conduct$months)
  # Nothing but the files is left behind.
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 4)
  # A study read from a file is written in full too.
  f <- file.path(dir, "from-config.yaml")
  ds_write_config(whole, f)
  s <- function(config) study_settings(list(), list(), NULL, shared, ds_config(config))
  expect_equal(s(f)$values, s(whole)$values, tolerance = 0)
  expect_identical(s(f)$workflows, s(whole)$workflows)
})

# Sites made to differ, more high-grade labs, events before first dose and a
# liver course, in a study file and in a call.
unusual <- list(ae_screen_rate = 1.5, lab_high_grade_rate = 0.02, liver_rate = 0.25)
traits <- data.frame(trait_site = c(1, 3, 4), size = c(2.5, NA, NA), ae_factor = c(NA, 0.3, 1 / 3), pd_factor = c(2, NA, 0.5),
  pd_last_day = c(NA, NA, 90), lab_factor = c(NA, 4, NA))

test_that("the settings of unusual sites and planted signals stand under conduct", {
  x <- ds_config(fixture("study_unusual-sites.yaml"))
  expect_identical(x$params[names(unusual)], unusual)
  expect_null(x$protocol)
  r <- ds_run(config = x)
  by_hand <- ds_run(c(list(study_id = "unusual-sites", n_participants = 60, n_sites = 5), unusual), seed = 77,
    reference = list(site_traits = traits))
  plain <- ds_run(list(study_id = "unusual-sites", n_participants = 60, n_sites = 5), seed = 77)
  on.exit(lapply(list(r, by_hand, plain), ds_close))
  expect_same_study(r, by_hand)
  expect_identical(ds_table(r, "site_profile")$made_to_differ, c(TRUE, FALSE, TRUE, TRUE, FALSE))
  # Each of them is seen in the rows.
  ae <- ds_table(r, "raw_ae")
  expect_true(any(grepl("/screening_ae:", ae$event_id)) && any(grepl("/liver_ae:", ae$event_id)) && anyNA(ae$entered_dt))
  high <- function(run) mean(ds_table(run, "raw_lb")$toxgrg_nsv %in% c("3", "4"))
  expect_gt(high(r), 2 * high(plain))
  # The call wins over the file, a table as a whole.
  s <- study_settings(list(liver_rate = 0), list(site_traits = data.frame(trait_site = 2, size = 0)), NULL, shared, x)
  expect_identical(s$values$liver_rate, 0)
  expect_identical(s$values$ae_screen_rate, 1.5)
  expect_length(s$workflows$reference$site_traits$rows, 1)

  stops <- function(sentence, ...) expect_error(ds_config(study_file(...)), sentence, fixed = TRUE)
  stops("The setting site_traits belongs under conduct in a study file, not under protocol.", "protocol: {site_traits: []}")
  stops("The setting site_traits belongs under conduct in a study file, not under findings.", "findings: {site_traits: []}")
  for (nm in names(unusual)) {
    stops(paste("The setting", nm, "belongs under conduct in a study file, not under findings."), paste0("findings: {", nm, ": 0}"))
  }
  stops("Parameter ae_screen_rate must be from 0 to 3.", "conduct: {ae_screen_rate: 3.5}")
  stops("Parameter lab_high_grade_rate must be from 0 to 1.", "conduct: {lab_high_grade_rate: -0.1}")
  stops("Parameter liver_rate must be from 0 to 1.", "conduct: {liver_rate: 2}")
  stops("Reference table site_traits, row 1: trait_site must be a whole number.", "conduct: {site_traits: [{trait_site: '1'}]}")
  stops("Reference table site_traits has no column named speed.", "conduct: {site_traits: [{trait_site: 1, speed: 2}]}")
  # What the numbers of a table may be is checked with the rest of the study.
  expect_error(ds_run(config = study_file("conduct: {n_sites: 2, site_traits: [{trait_site: 3}]}")),
    "site_traits has a row for site 3, but the sites are numbered 1 to 2.", fixed = TRUE)
})

# Scores, effects by arm and sites picked at random, in a study file and in a call.
by_arm <- list(
  scores = data.frame(score_name = "Symptom score", score_base = 10.5, score_sd = 4, score_change = 1, score_min = 0, score_max = 30, score_dec = 1),
  arm_effects = data.frame(
    effect_arm = rep(c("Samplumab", "Placebo"), c(4, 1)), effect_on = c("score", "ae", "liver", "lab", "ecg"),
    effect_of = c("Symptom score", "Nausea", NA, "Creatinine", "QTcF Interval, Aggregate"),
    effect_times = c(NA, 2.5, 3, NA, NA), effect_add = c(-3, NA, NA, 1 / 3, 12)
  ),
  visit_ecgs = data.frame(ecg_visit = c("Baseline", "Week 4"))
)

test_that("scores, effects by arm and outliers in a study file are those of a call", {
  f <- fixture("study_results-by-arm.yaml")
  r <- ds_run(config = f)
  by_hand <- ds_run(list(study_id = "results-by-arm", n_participants = 80, n_sites = 12, liver_rate = 0.1, outliers = "few"),
    seed = "0410", protocol = fixture("protocol_full.json"), reference = by_arm)
  on.exit(lapply(list(r, by_hand), ds_close))
  expect_same_study(r, by_hand)
  # Each is seen: the score at the protocol's visits, the ECGs at the file's own.
  expect_setequal(ds_table(r, "raw_qs")$visnam, c("Baseline", "Week 4"))
  expect_setequal(ds_table(r, "raw_eg")$visnam, c("Baseline", "Week 4"))
  expect_true(all(ds_table(r, "arm_profile")$made_to_differ))
  expect_equal(sum(ds_table(r, "site_profile")$made_to_differ), 2)

  stops <- function(sentence, ...) expect_error(ds_config(study_file(...)), sentence, fixed = TRUE)
  for (nm in c("scores", "arm_effects", "outliers")) {
    stops(paste("The setting", nm, "belongs under conduct in a study file, not under protocol."), paste0("protocol: {", nm, ": []}"))
  }
  for (nm in c("visit_ecgs", "visit_scores")) {
    stops(paste("The setting", nm, "belongs under protocol in a study file, not under conduct."), paste0("conduct: {", nm, ": []}"))
  }
  stops("Parameter outliers must be none, few or many.", "conduct: {outliers: some}")
})

test_that("scores, effects by arm and outliers are written in full, and are the same again", {
  dir <- withr_dir()
  r <- ds_run(config = fixture("study_results-by-arm.yaml"), workflows = shared)
  on.exit(ds_close(r))
  for (name in c("a.yaml", "a.json")) {
    f <- file.path(dir, name)
    ds_write_config(r, f)
    x <- if (name == "a.json") jsonlite::read_json(f) else yaml::read_yaml(f)
    expect_length(x$conduct$scores, 1)
    expect_length(x$conduct$arm_effects, 5)
    expect_length(x$protocol$visit_ecgs, 2)
    expect_length(x$protocol$visit_scores, 2)
    # The setting, and not the sites it picked.
    expect_identical(x$conduct$outliers, "few")
    expect_length(x$conduct$site_traits, 0)
    again <- ds_run(config = f, workflows = shared)
    expect_same_study(r, again)
    expect_identical(ds_table(again, "site_profile"), ds_table(r, "site_profile"))
    ds_close(again)
  }
})

test_that("effects of arms that the protocol in the call does not have stop the run with a sentence", {
  # The protocol of the call has Placebo and two arms of other names.
  expect_error(
    ds_run(config = fixture("study_results-by-arm.yaml"), protocol = fixture("protocol_small.json")),
    "^arm_effects names the arm Samplumab, but the study has no arm of that name\\. Its arms are in the table arms, or in its protocol\\.$"
  )
})

test_that("a protocol given in the call leaves the unusual sites of the file", {
  r <- ds_run(list(n_participants = 20), config = fixture("study_unusual-sites.yaml"), protocol = fixture("protocol_small.json"))
  on.exit(ds_close(r))
  expect_identical(r$params[names(unusual)], unusual)
  expect_identical(ds_table(r, "site_profile")$made_to_differ, c(TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_false(any(grepl("stands in", r$notes)))
})

test_that("a study with unusual sites is written in full, and is the same again", {
  dir <- withr_dir()
  r <- ds_run(config = fixture("study_unusual-sites.yaml"), workflows = shared)
  on.exit(ds_close(r))
  for (name in c("a.yaml", "a.json")) {
    f <- file.path(dir, name)
    ds_write_config(r, f)
    x <- if (name == "a.json") jsonlite::read_json(f) else yaml::read_yaml(f)
    expect_true(all(c("site_traits", names(unusual)) %in% names(x$conduct)))
    # Only the rows given, and only the columns that hold something.
    expect_length(x$conduct$site_traits, 3)
    expect_identical(names(x$conduct$site_traits[[1]]), names(traits))
    again <- ds_run(config = f, workflows = shared)
    expect_same_study(r, again)
    ds_close(again)
  }
})

test_that("a seed too large for some readers is written as a text, and draws the same", {
  f <- study_file("conduct: {n_participants: 5, n_sites: 1}", head = c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 5"))
  seed <- function(given) {
    writeLines(sub("^seed: .*", paste("seed:", given), readLines(f)), f)
    ds_write_config(f, f, shared)
    list(line = grep("^seed:", readLines(f), value = TRUE), read = ds_config(f)$seed)
  }
  expect_identical(seed("2147483647"), list(line = "seed: 2147483647", read = 2147483647L + 0))
  for (x in c("2147483648", "\"3000000000\"", "-2147483648", "9007199254740991")) {
    text <- gsub("\"", "", x)
    expect_identical(seed(x), list(line = paste0("seed: \"", text, "\""), read = text))
  }
  small <- list(n_participants = 5, n_sites = 1)
  a <- ds_run(small, seed = "3000000000", workflows = shared)
  b <- ds_run(small, seed = 3e9, workflows = shared)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  expect_same_study(a, b)
})

test_that("writing over a study file keeps the parts of other tools", {
  f <- study_file("study:", "  title: 'Yes'  # a title", "  n: 00.5", "  big: 9007199254740993", "  e: 1e3", "  q: '1e4'", "  on: yes",
    "  none: ~", "  list: [1.0, {a b: 2024-01-01}]", "  empty: {}", "source: []",
    "conduct: {n_participants: 12, n_sites: 2}", "build: {snapshots: [2024-06-30]}")
  part <- function(x) x[c("study", "build", "source")]
  written <- part(read_document(f, "study", as_written = TRUE))
  ds_write_config(f, f)
  expect_identical(part(read_document(f, "study", as_written = TRUE)), written)
  expect_identical(names(read_document(f, "study")), c("format", "id", "origin", "seed", "study", "protocol", "conduct", "findings", "build", "source"))
  expect_match(readLines(f), "^  e: 1e3$", all = FALSE)
  expect_match(readLines(f), "^  q: \"1e4\"$", all = FALSE)
  # Twice gives the same file.
  text <- readLines(f)
  ds_write_config(f, f)
  expect_identical(readLines(f), text)
  # Another study's file, or a file that is no study, is left as it was.
  x <- ds_config(f)
  x$id <- x$params$study_id <- "other-1"
  expect_error(ds_write_config(x, f), "study.yaml is the file of another study, small-1. Give this one, other-1, a file of its own.", fixed = TRUE)
  expect_identical(readLines(f), text)
  g <- file.path(dirname(f), "notes.txt")
  writeLines("a: 1", g)
  expect_error(ds_write_config(x, g), "not a study file of the format")
  expect_identical(readLines(g), "a: 1")
})

test_that("a study whose id a study file cannot hold is not written", {
  r <- structure(list(params = list(study_id = "DS-001")), class = "sim_data_run")
  r$workflows <- shared
  f <- file.path(withr_dir(), "study.yaml")
  expect_error(ds_write_config(r, f), "this study's is DS-001. Run it with another study_id, such as ds-001.", fixed = TRUE)
  expect_false(file.exists(f))
  expect_error(ds_write_config(whole, dirname(f)), "must be the path of one file to write")
})
