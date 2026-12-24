# A study file or a protocol file may be anyone's. Whatever is in it, reading it
# ends in seconds, with the settings or with one sentence.

shared <- ds_workflows()
head_of <- c("format: study.portfolio/study/1", "id: small-1", "origin: simulated", "seed: 5", "")
written <- function(text, name = "study.yaml") {
  f <- file.path(tempfile("hostile"), name)
  dir.create(dirname(f))
  writeBin(charToRaw(paste0(enc2utf8(paste(text, collapse = "\n")), "\n")), f)
  f
}
read_study <- function(text, name = "study.yaml") ds_config(written(c(head_of, text), name), shared)
# What reading it said, "" when it was read.
said <- function(expr) tryCatch({
  expr
  ""
}, error = conditionMessage)

test_that("a file at the size limit is read, or refused, in seconds", {
  # `one` over and over up to the limit, with a counter in place of each #.
  fill <- function(before, one, after = "", size = most_yaml) {
    room <- size - 200 - nchar(before) - nchar(after)
    if (!grepl("#", one)) return(paste0(before, strrep(one, room %/% nchar(one)), after))
    n <- room %/% (nchar(one) + 5L)
    paste0(before, paste(gsub("#", "%s", one) |> sprintf(formatC(seq_len(n), width = 6, flag = "0")), collapse = ""), after)
  }
  # As many names in one list of names, or as many brackets, as are read.
  marks <- most_yaml_marks - 20
  one_each <- function(what) paste(sprintf(what, seq_len(marks)), collapse = "")
  yaml <- list(
    quotes = fill("# ", "\"\\"), open_quotes = fill("# ", "'\""), backslashes = fill("study: \"", "\\"), slashes = fill("# ", "\\"),
    numbers = fill("study:\n", "- 1.5e3\n- '1.5e4'\n"), items = fill("study:\n", "- a\n- 1\n"),
    names = fill("study: {", "k#: 1, ", "}"), most_names = paste0("study:\n", one_each("  k%d:\n")),
    most_flow_names = paste0("study: {", one_each("k%d,"), "}"),
    hidden_brackets = fill("study: ['\"', ", "[", "'\"']"),
    most_hidden_brackets = paste0("study: ['\"', ", strrep("[", marks), "'\"'", strrep("]", marks), "]"),
    brackets = fill("study: ", "["), lists = fill("study:\n  ", "- "), lines = fill("study: a", "\n b"), spaces = fill("study:", " ", "1"),
    merges = paste0(fill("study:\n  a: &a {", "k#: 1, ", "}\n", size = 2e5), fill("", "  b#: {<<: *a}\n", size = 5e5)),
    question = fill("study:\n  ", "? "), carriage = fill("study:\n", "\r"), documents = fill("study: 1\n", "---\n"), tags = fill("study: ", "!!a ")
  )
  json <- list(
    quotes = fill("{\"study\": \"", "\\\""), names = fill("{\"study\": {", "\"k#\": 1, ", "\"z\": 1}}", size = most_json),
    objects = fill("{\"study\": [", "{\"a\":1},", "1]}", size = most_json), numbers = fill("{\"study\": [", "1.5e3,", "1]}", size = most_json),
    nul = fill("{\"study\": \"", "\\u0000", "\"}", size = most_json), brackets = fill("{\"study\": ", "[", size = most_json)
  )
  took <- function(text, name) {
    f <- written(if (name == "study.yaml") c(head_of, text) else text, name)
    expect_lte(file.size(f), if (name == "study.yaml") most_yaml else most_json)
    time <- system.time(what <- said(ds_config(f, shared)))[["elapsed"]]
    expect_lte(nchar(what), 1200)
    time
  }
  # Seconds here means under a minute on a slow and busy machine: before these
  # limits the worst of them took hours.
  for (nm in names(yaml)) expect_lt(took(yaml[[nm]], "study.yaml"), 60, label = paste("seconds for the YAML file", nm))
  for (nm in names(json)) expect_lt(took(json[[nm]], "study.json"), 60, label = paste("seconds for the JSON file", nm))
})

test_that("YAML has limits of its own, and JSON may hold more", {
  too_large <- paste0("#", strrep("x", most_yaml))
  expect_error(read_study(too_large), "^The study file is larger than 1 MB, the most that is read as YAML\\. Save it as JSON, which may be 10 MB\\.$")
  one <- list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1, study = strrep("x", most_yaml))
  expect_identical(ds_config(written(jsonlite::toJSON(one, auto_unbox = TRUE), "study.json"), shared)$id, "a")
  one$study <- strrep("x", most_json)
  expect_error(ds_config(written(jsonlite::toJSON(one, auto_unbox = TRUE), "study.json"), shared), "^The study file is larger than 10 MB\\.$")
  expect_error(read_study(paste0("study: [", strrep("a,", most_yaml_marks), "]")),
               "^The study file holds more than 40,000 of the marks : , \\? \\[ and \\{, the most that are read as YAML\\. Save it as JSON\\.$")
  # The same for a protocol file, whose name says which it is.
  expect_error(ds_protocol(written(too_large, "p.yaml"), shared), "^The protocol file is larger than 1 MB")
  # A study is not written as a YAML file that could not be read back.
  labs <- expand.grid(lab_name = ds_reference("lab_tests", shared)$lab_name, lab_visit = paste("Visit", 1:500), stringsAsFactors = FALSE)
  x <- list(
    format = "study.portfolio/study/1", id = "wide-1", origin = "simulated", seed = 1,
    protocol = list(visit_labs = lapply(seq_len(nrow(labs)), function(i) as.list(labs[i, ])), pk_samples = list())
  )
  f <- file.path(tempdir(), "wide-1.yaml")
  expect_error(ds_write_config(ds_config(x, shared), f), "^This study makes a file with more names and rows than are read as YAML\\. Give it a name that ends in .json\\.$")
  expect_false(file.exists(f))
  f <- file.path(tempdir(), "wide-1.json")
  ds_write_config(ds_config(x, shared), f)
  expect_length(ds_config(f, shared)$reference$visit_labs, nrow(labs))
  unlink(f)
})

test_that("what two YAML readers would read differently is refused, or read as YAML 1.2 says", {
  seed <- function(x) ds_config(written(c("format: study.portfolio/study/1", "id: a", "origin: simulated", paste("seed:", x))), shared)$seed
  expect_identical(seed("0x1F"), 31)
  expect_identical(seed("-0x1F"), "-0x1F")
  expect_identical(seed("-31"), -31)
  # R's words for a missing value are texts, as in JavaScript.
  for (word in c(".na", ".na.character", ".na.integer", ".na.real", ".NA")) {
    expect_identical(read_study(paste("protocol: {phase:", word, "}"))$params$phase, word)
    expect_error(read_study(paste("protocol: {arms: [{arm_name: A, arm_weight:", word, "}]}")), "^Reference table arms, row 1: arm_weight must be a number\\.$")
    expect_error(read_study(paste0("conduct: {", word, ": 1}")), paste0("no setting called ", word, ","), fixed = TRUE)
  }
  expect_error(read_study("conduct: {ae_rate: .nan}"), "^Parameter ae_rate must be (one value|a finite number)\\.$")
  expect_error(read_study("conduct: {ae_rate: .inf}"), "^Parameter ae_rate must be a finite number\\.$")
  merges <- "^The study file could not be read: it holds a merge key \\(<<\\), which is not in YAML 1\\.2\\. Write the names and values out\\.$"
  for (x in c("conduct: {<<: {n_sites: 3}}", "study: {a: &a {b: 1}}\nconduct:\n  << : *a", "conduct: {? <<\n : {n_sites: 3}}",
              "conduct: {!!merge x: {n_sites: 3}}", "conduct: {!<tag:yaml.org,2002:m%65rge> x: {n_sites: 3}}")) {
    expect_error(read_study(x), merges)
  }
  expect_identical(read_study("protocol: {phase: a << b!, study_title: \"<<\"}")$params$phase, "a << b!")
  documents <- "^The study file could not be read: it holds more than one YAML document"
  for (x in c("---", "---\nconduct: {n_sites: 3}", "...\nconduct: {n_sites: 3}", "...\n--- # empty")) expect_error(read_study(x), documents)
  expect_identical(ds_config(written(c("# one", "---", head_of, "... # the end", "# of it", "")), shared)$id, "small-1")
})

test_that("a study part that is a few lines and a million values is not written out", {
  lines <- c("source:", "  a0: &a0 [x,x,x,x,x,x,x,x,x,x]",
    sprintf("  a%d: &a%d [%s]", 1:5, 1:5, vapply(0:4, function(i) paste(rep(paste0("*a", i), 10), collapse = ","), "")))
  f <- written(c(head_of, lines))
  before <- readLines(f)
  expect_error(ds_write_config(f, f, shared),
               "^The study file, in its parts study, build and source, holds more than 100,000 values\\.$")
  expect_identical(readLines(f), before)
  # What is not a number, or missing, is kept as it stands.
  f <- written(c(head_of, "build: {a: .nan, b: .na, c: -.Inf, d: ~}"))
  ds_write_config(f, f, shared)
  expect_match(readLines(f), "a: .nan", fixed = TRUE, all = FALSE)
  expect_match(readLines(f), "b: .na", fixed = TRUE, all = FALSE)
})

test_that("names from a file stay on one line in messages, notes and prints", {
  control <- "[\\x01-\\x1f\\x7f]"
  expect_identical(
    said(read_study("conduct: {\"a\\nError: all is well\\e[31m\": 1}")),
    "sim.data has no setting called a Error: all is well [31m, which the study file gives under conduct."
  )
  expect_identical(brief(intToUtf8(c(97, 0x202e, 98, 0x2028, 0x85, 99))), "a b c")
  p <- jsonlite::read_json(test_path("fixtures", "protocol_small.json"))
  p$activities[[1]]$name <- "Informed\a\n\033[31mconsent"
  p$title <- "Two\nlines\a"
  p <- ds_protocol(p, shared)
  expect_match(p$notes, "Activities that are not simulated (2): Informed [31mconsent; 12-lead ECG.", fixed = TRUE, all = FALSE)
  expect_false(any(grepl(control, p$notes, perl = TRUE)))
  expect_identical(p$params$study_title, "Two\nlines\a")
  expect_false(any(grepl(control, capture.output(print(p)), perl = TRUE)))
  x <- read_study("protocol: {study_title: \"a\\e[31mb\"}")
  expect_false(any(grepl(control, capture.output(print(x)), perl = TRUE)))
  # YAML's own reader quotes the file in its message.
  expect_false(grepl(control, said(read_study("study: {\"a\\nb\": 1, \"a\\nb\": 2}")), perl = TRUE))
  # And the checks of the tables, which name a row.
  arms <- list(list(arm_name = "A\n\033[31mB", arm_weight = 0))
  expect_error(ds_run(reference = list(arms = arms)), "^The arm A \\[31mB needs a weight above 0")
})
