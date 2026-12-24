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
  expect_length(files, 13)
  kept <- jsonlite::read_json(fixture("study_files.json"))
  expect_equal(jsonlite::parse_json(study_files_json(files)), kept)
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

test_that("a protocol given in the call takes the place of the file's", {
  s <- study_settings(list(), list(), fixture("protocol_full.json"), shared, ds_config(whole))
  expect_identical(s$values$study_title, ds_protocol(fixture("protocol_full.json"))$params$study_title)
  expect_identical(s$values$phase, "Phase 3")
  expect_identical(s$values$study_id, "demo-301")
})

test_that("a protocol study in a file with no number screens enough for the number planned", {
  f <- study_file("protocol: {file: p.json}", "conduct: {screen_fail_rate: 0.1}")
  file.copy(fixture("protocol_small.json"), file.path(dirname(f), "p.json"))
  s <- study_settings(list(), list(), NULL, shared, ds_config(f))
  expect_identical(s$values$n_participants, 100L)
  expect_match(s$notes, "so 100 are screened\\.$", all = FALSE)
})

test_that("a file that is not a study for sim.data stops with one sentence", {
  stops <- function(sentence, ...) expect_error(ds_config(study_file(...)), sentence, fixed = TRUE)
  stops("The setting ae_rate belongs under conduct in a study file, not under findings.", "findings: {ae_rate: 0.3}")
  stops("The setting arms belongs under protocol in a study file, not under conduct.", "conduct: {arms: []}")
  stops("The setting file belongs under protocol in a study file, not under conduct.", "conduct: {file: a.json}")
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

test_that("a study file runs no code and is read within limits", {
  expect_error(ds_config(study_file("conduct: {n_sites: !expr stop('ran')}")), "holds R code \\(a !expr tag\\), which is not run")
  expect_error(ds_config(study_file("conduct: !expr stop('ran')")), "holds R code")
  expect_error(ds_config(study_file("conduct: {n_sites: 2, n_sites: 3}")), "Duplicate map key")
  expect_error(ds_config(study_file(paste0("conduct: ", strrep("[", 2e5)))), "nested too deeply")
  expect_error(ds_config(study_file(paste0("conduct: ", strrep("- ", 2e4)))), "nested too deeply")
  bomb <- c("study:", "  a0: &a0 [x,x,x,x,x,x,x,x,x,x]",
    sprintf("  a%d: &a%d [%s]", 1:9, 1:9, vapply(0:8, function(i) paste(rep(paste0("*a", i), 10), collapse = ","), "")))
  # Not looked into under `study`, and refused where it is.
  expect_identical(ds_config(study_file(bomb))$id, "small-1")
  expect_error(ds_config(study_file(sub("^study", "conduct", bomb))), "more than 1,000,000 values|no setting called")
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
  f <- study_file()
  cat(strrep("#", 1e7 + 1), file = f, append = TRUE)
  expect_error(ds_config(f), "larger than 10 MB")
  f <- file.path(dirname(f), "gone.yaml")
  expect_error(ds_config(f), "^There is no study file called gone.yaml\\.$")
})

test_that("the plain words of YAML are read by the rules of YAML 1.2", {
  p <- ds_config(study_file(
    "protocol: {phase: yes, study_title: 2024-01-01, product: 1:30, indication: off}",
    "conduct: {start_dt: 2024-02-29, n_sites: 012, n_participants: +20, dropout_rate: .25, ae_rate: 25e-2, months: 0o11}"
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
  # A byte order mark in front is passed over.
  f <- study_file("conduct: {n_sites: 3}")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), readBin(f, "raw", 1e4)), f)
  expect_equal(ds_config(f)$params$n_sites, 3)
})

test_that("a study written to a file and read again is the same, row for row", {
  hostile <- ds_run(list(study_id = "hostile-1", n_participants = 30, n_sites = 3, dropout_rate = 1 / 3, product = "a\"b\\c: {#} '\u2028\u00e9\U0001F600\n- x"),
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

test_that("writing over a study file keeps the parts of other tools", {
  f <- study_file("study:", "  title: 'Yes'  # a title", "  n: 012", "  big: 9007199254740993", "  e: 1e3", "  q: '1e4'", "  on: yes",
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
