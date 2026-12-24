# A study file or a protocol file may be anyone's. The files here were made to be
# slow to read, among them every one that a review of this package found. Each is
# read, or refused with one sentence, within a minute.

shared <- ds_workflows()
head_of <- c("format: study.portfolio/study/1", "id: small-1", "origin: simulated", "seed: 5", "")
written <- function(text, name = "study.yaml") {
  f <- file.path(tempfile("hostile"), name)
  dir.create(dirname(f))
  writeBin(charToRaw(paste0(enc2utf8(paste(text, collapse = "\n")), "\n")), f)
  f
}
read_study <- function(text, name = "study.yaml") ds_config(written(c(head_of, text), name), shared)
# A few lines of YAML that stand for a list of ten to the power of `levels`.
aliases <- function(levels) {
  c("  a0: &a0 [x,x,x,x,x,x,x,x,x,x]", sprintf("  a%d: &a%d [%s]", seq_len(levels), seq_len(levels),
    vapply(seq_len(levels) - 1L, function(i) paste(rep(paste0("*a", i), 10), collapse = ","), "")))
}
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
    paste0(before, paste(gsub("#", "%s", gsub("%", "%%", one, fixed = TRUE)) |> sprintf(formatC(seq_len(n), width = 6, flag = "0")), collapse = ""), after)
  }
  # As many names in one mapping, or as many brackets, as are read.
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
    zeros = fill("study: ", "0", "x"), short_zeros = fill("study: a", " +00-00 0"), zero_names = fill("study:\n", "  a#: 00.5\n"),
    nulls = fill("study: [", "~ ,null,", "~ : 1]"),
    question = fill("study:\n  ", "? "), carriage = fill("study:\n", "\r"), documents = fill("study: 1\n", "---\n"), tags = fill("study: ", "!!a "),
    # This one held R for eleven minutes: a pattern began again at every !.
    comma_tags = paste0("# ", strrep(",!", 39000), strrep("x", 9e5)),
    # Of less than 500 bytes, and with no end in sight.
    list_as_name = c("study:", aliases(7), "  ? *a7", "  : 1"), list_as_flow_name = c("study:", aliases(7), "  b: {? *a7 : 1}"),
    list_as_number = c("study:", aliases(7), "  z: !!int [*a7]"),
    one_text_again = paste0("conduct:\n  a: &a ", strrep("x", 4.5e5), "\n  b: [", strrep("*a,", 6e4 / 2), "1]"),
    long_tag_name = paste0("study: !", strrep("a", 11000), "!b 1"), long_tag_line_name = paste0("%TAG !", strrep("a", 11000), "! x\n---"),
    # The yaml package itself takes long over these: they meet a limit first.
    lists_in_a_list = fill("study:\n", "- - a\n"),
    values_then_lists = paste0("study:\n", strrep("-\n", 3.9e5), strrep("- []\n", 39900)),
    names_with_lists = paste0("study:\n", one_each("  k%d:\n  - 1\n")),
    # And these are just within it.
    most_lists = paste0("study:\n", strrep("- - a\n", marks / 2)), most_items_and_lists = paste0("study:\n", strrep("- a\n", marks / 2), strrep("- - a\n", marks / 4)),
    most_names_with_lists = paste0("study:\n", paste(sprintf("  k%d:\n  - 1\n", seq_len(marks / 2)), collapse = "")),
    anchors = paste0("study:\n", paste(sprintf("- &%s\n", as.hexmode(seq_len(6e4))), collapse = ""), strrep("- *1\n", 6e4)),
    tag_lines = paste0(fill("", "%TAG !#! x\n", size = 9e5), "---\n"),
    long_tag_line = paste0("%TAG !a! ", strrep("!", 5e5), "\n---\nstudy:\n", fill("", "- !a!# b\n", size = 4e5))
  )
  json <- list(
    quotes = fill("{\"study\": \"", "\\\""), names = fill("{\"study\": {", "\"k#\": 1, ", "\"z\": 1}}", size = most_json),
    objects = fill("{\"study\": [", "{\"a\":1},", "1]}", size = most_json), numbers = fill("{\"study\": [", "1.5e3,", "1]}", size = most_json),
    nul = fill("{\"study\": \"", "\\u0000", "\"}", size = most_json),
    # With a letter outside ASCII, R counts the letters before each match.
    escapes = fill("{\"study\": \"\u00e9", "\\n\\u0000", "\"}", size = most_json),
    # A name of spaces, where trimws() would begin again at each.
    blank_name = fill("{\"a", " ", "a\": 1}", size = most_json), brackets = fill("{\"study\": ", "[", size = most_json),
    # Rows of one name after a full one.
    rows = paste0("{", paste0("\"", c("format", "id", "origin"), "\":\"", c("study.portfolio/study/1", "a", "simulated"), "\",", collapse = ""),
      "\"seed\":1,\"protocol\":{\"lab_tests\":[", jsonlite::toJSON(as.list(ds_reference("lab_tests", shared)[1, ]), auto_unbox = TRUE),
      strrep(",{\"lab_name\":\"a\"}", 4.8e5), "]}}")
  )
  took <- function(text, name) {
    text <- paste(text, collapse = "\n")
    lines <- startsWith(text, "%")
    f <- written(if (lines) c(sub("\n$", "", text), head_of) else if (name == "study.yaml") c(head_of, text) else text, name)
    expect_lte(file.size(f), if (name == "study.yaml") most_yaml else most_json)
    time <- system.time(what <- said(ds_config(f, shared)))[["elapsed"]]
    expect_lte(nchar(what), 1200)
    time
  }
  # Under a minute, on a slow and busy machine too.
  for (nm in names(yaml)) expect_lt(took(yaml[[nm]], "study.yaml"), 60, label = paste("seconds for the YAML file", nm))
  for (nm in names(json)) expect_lt(took(json[[nm]], "study.json"), 60, label = paste("seconds for the JSON file", nm))
  # The same for a protocol file, with long texts and long lists of names.
  p <- jsonlite::read_json(test_path("fixtures", "protocol_small.json"))
  labs <- function(n, collects) {
    p$activities <- lapply(seq_len(n), function(i) list(id = paste0("a", i), name = paste("Labs", i), collects = as.list(collects(i))))
    p$schedule <- lapply(p$visits, function(v) as.list(paste0("a", seq_len(n))))
    names(p$schedule) <- vapply(p$visits, `[[`, "", "id")
    p
  }
  protocols <- list(
    accents = labs(1, function(i) paste0(seq_len(450), strrep("\u00e9", 9990))), commas = labs(900, function(i) paste0(i, strrep(",", 9900))),
    same_names = labs(90, function(i) rep("a", 5000)), names = labs(400, function(i) paste0(i, "-", seq_len(1500)))
  )
  for (nm in names(protocols)) {
    f <- written(jsonlite::toJSON(protocols[[nm]], auto_unbox = TRUE), "p.json")
    expect_lt(system.time(said(ds_protocol(f, shared)))[["elapsed"]], 60, label = paste("seconds for the protocol", nm))
  }
  # One list of a long text, at 190 visits or for 190 activities: in YAML with
  # aliases, and as the lists that a caller may hand over.
  long <- strrep("A", 9990)
  day <- lapply(1:190, function(i) list(id = paste0("v", i), name = paste0("v", i), day = i))
  p$visits <- day
  p$activities <- list(list(id = long, name = "Labs"))
  p$schedule <- stats::setNames(rep(list(rep(list(long), 5000)), 190), paste0("v", 1:190))
  q <- p
  q$activities <- lapply(1:190, function(i) list(id = paste0("a", i), name = "Labs", collects = p$schedule[[1]]))
  q$schedule <- list(v1 = as.list(paste0("a", 1:190)))
  for (x in list(p, q)) {
    time <- system.time(expect_error(ds_protocol(x, shared), "^The protocol holds more than 10,000,000 characters, counting each text wherever it stands\\.$"))
    expect_lt(time[["elapsed"]], 60)
  }
  top <- c("format: study.builder/protocol/1", "visits:", sprintf("- {id: v%d, name: v%d, day: %d}", 1:190, 1:190, 1:190))
  again <- strrep("*a,", 4999)
  yaml <- list(
    schedule = c(top, "activities:", paste("- id: &a", long), "schedule:", paste0("  v1: &s [", again, "*a]"), sprintf("  v%d: *s", 2:190)),
    collects = c(top, "activities:", paste0("- {id: a1, collects: &s [&a ", long, ",", again, "]}"), sprintf("- {id: a%d, collects: *s}", 2:190)),
    list_as_name = c("format: study.builder/protocol/1", "notes:", aliases(7), "  ? *a7", "  : 1"),
    list_as_number = c("format: study.builder/protocol/1", "notes:", aliases(7), "  z: !!float [*a7]")
  )
  for (nm in names(yaml)) {
    time <- system.time(expect_error(ds_protocol(written(yaml[[nm]], "p.yaml"), shared), "^The protocol file could not be read: line [0-9]+ holds an anchor", info = nm))
    expect_lt(time[["elapsed"]], 60)
  }
  # The yaml package skips a byte order mark at the start of a line, so a quote or
  # an anchor behind one is not the plain text it looks like.
  hidden <- c("study: {", "\ufeff'x: \"': 1,", paste0(sub("^  ", "", aliases(8)), ","), "? *a8 : 1, z: \"'\"}")
  for (x in list(c(head_of, hidden), c(paste0("\ufeff\ufeff", head_of[1]), head_of[-1], "study:", aliases(8), "  ? *a8", "  : 1"))) {
    f <- written(x)
    before <- readBin(f, "raw", 1e4)
    time <- system.time({
      expect_error(ds_config(f, shared), "holds a byte order mark")
      expect_error(ds_write_config(f, f, shared), "holds a byte order mark")
      expect_error(ds_protocol(written(c("format: study.builder/protocol/1", hidden), "p.yaml"), shared), "holds a byte order mark")
    })
    expect_lt(time[["elapsed"]], 60)
    expect_identical(readBin(f, "raw", 1e4), before)
  }
  # Writing over a file with as many names as are read: it is read once.
  f <- written(c(head_of, paste0("study:\n", one_each("  k%d: 1\n"))))
  before <- readBin(f, "raw", 1e6)
  time <- system.time(expect_error(ds_write_config(f, f, shared), "^This study makes a file with more names and rows than are read as YAML"))
  expect_lt(time[["elapsed"]], 60)
  expect_identical(readBin(f, "raw", 1e6), before)
})

test_that("characters are counted at every use, up to ten million", {
  text <- strrep("\U0001F600", 10000)
  # The name `a` is one more.
  check_document(list(a = c(rep(list(text), 999), strrep("x", 9999))), "protocol", texts = 10000)
  expect_error(check_document(list(a = rep(list(text), 1000)), "protocol"), "^The protocol holds more than 10,000,000 characters")
  # What is too long is said first.
  expect_error(check_document(list(paste0(text, "\uffff")), "protocol", texts = 10000), "^The protocol holds a text of more than 10,000 characters\\.$")
  # The names of shared rows count too.
  row <- stats::setNames(list(1), strrep("n", 100))
  expect_error(ds_config(list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1, protocol = list(visit_labs = rep(list(row), 1.2e5))), shared),
               "^The study file holds more than 10,000,000 characters")
})

test_that("YAML has limits of its own, and JSON may hold more", {
  too_large <- paste0("#", strrep("x", most_yaml))
  expect_error(read_study(too_large), "^The study file is larger than 1 MB, the most that is read as YAML\\. Save it as JSON, which may be 10 MB\\.$")
  one <- list(format = "study.portfolio/study/1", id = "a", origin = "simulated", seed = 1, study = strrep("x", most_yaml))
  expect_identical(ds_config(written(jsonlite::toJSON(one, auto_unbox = TRUE), "study.json"), shared)$id, "a")
  # A million values at most, wherever they stand, as its reader makes them all.
  too_many <- paste0("{\"study\": [", strrep("1,", most_values), "1], \"id\": \"", strrep(",", 10), "\"}")
  expect_error(ds_config(written(too_many, "study.json"), shared), "^The study file holds more than 1,000,000 values\\.$")
  one$study <- strrep("x", most_json)
  expect_error(ds_config(written(jsonlite::toJSON(one, auto_unbox = TRUE), "study.json"), shared), "^The study file is larger than 10 MB\\.$")
  marks <- "^The study file holds more than 40,000 of the marks : , \\[ \\{ and - \\(with a space after it\\), the most that are read as YAML\\. Save it as JSON\\.$"
  expect_error(read_study(paste0("study: [", strrep("a,", most_yaml_marks), "]")), marks)
  expect_error(read_study(paste0("study:\n", strrep("- a\n", most_yaml_marks))), marks)
  # A - inside a word or a number is not one of them.
  expect_identical(read_study(paste0("study: ", strrep("a-", most_yaml_marks), "b"))$id, "small-1")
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
  documents <- "^The study file could not be read: line [0-9]+ holds the start of a second document"
  for (x in c("---", "---\nconduct: {n_sites: 3}", "...\nconduct: {n_sites: 3}", "...\n--- # empty")) expect_error(read_study(x), documents)
  expect_error(read_study("study: [a, ?b]"), "holds a \\? in front of a name or a text; .* or put the text in quotes\\.$")
  expect_identical(ds_config(written(c("# one", "---", head_of, "... # the end", "# of it", "")), shared)$id, "small-1")
})

test_that("a study part that is a few lines and stands for a million values is not written out", {
  f <- written(c(head_of, "source:", aliases(5)))
  before <- readLines(f)
  expect_error(ds_write_config(f, f, shared), "holds an anchor")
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
  p$activities <- c(p$activities, list(list(id = "q1", name = "Itch\n\033[31m score")))
  p$schedule$v1 <- c(p$schedule$v1, "q1")
  p$title <- "Two\nlines\a"
  p <- ds_protocol(p, shared)
  expect_match(p$notes, "Activities that are not simulated (1): Informed [31mconsent.", fixed = TRUE, all = FALSE)
  expect_match(p$notes, "row for it (1): Itch [31m score.", fixed = TRUE, all = FALSE)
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
