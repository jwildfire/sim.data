# A YAML file is plain YAML. scan_yaml() goes over it first and refuses anchors,
# aliases, tags, merge keys, names that are lists, lines of % and second
# documents. It must know a text in quotes, a block text, a comment and a plain
# text for what they are, where the same signs are only text.

shared <- ds_workflows()
yaml_file <- function(text, name = "study.yaml") {
  f <- file.path(tempfile("yaml"), name)
  dir.create(dirname(f))
  writeBin(charToRaw(enc2utf8(paste0(paste(text, collapse = "\n"), "\n"))), f)
  f
}
read_yaml <- function(..., as_written = FALSE) read_document(yaml_file(c(...)), "study", as_written)
study <- function(...) ds_config(yaml_file(c("format: study.portfolio/study/1", "id: small-1", "origin: simulated", "seed: 5", ...)), shared)

# What the sentence says of each thing that is refused.
merge <- "a merge key (<<); write the names and values out."
anchor <- "an anchor (&); write the value out at each place, or put a text that starts with & in quotes."
alias <- "an alias (*); write the value out, or put a text that starts with * in quotes."
tag <- "a tag (!); write the value without it, or put a text that starts with ! in quotes."
name <- "a name that is a list or a mapping; write a name as one text."
question <- "a ? in front of a name or a text; write it as name: value, or put the text in quotes."
null <- "a name that is null or ~; write another name, or put it in quotes."
zero <- "a whole number that starts with a zero, such as 012; put it in quotes, or write it without the zero."
after <- "a text or a list right after a closing ] or }; put a comma between the two."
percent <- "a % at its start; take the line out."
document <- "the start of a second document; keep one document in a file."
# Each of `texts` is refused with that sentence. It names the last line, or `line`.
expect_refused <- function(texts, what, line = NULL) {
  for (x in texts) {
    n <- if (is.null(line)) length(strsplit(x, "\r\n|\r|\n")[[1]]) else line
    said <- tryCatch(names(read_yaml(x)), error = conditionMessage)
    expect_identical(said, paste0("The study file could not be read: line ", n, " holds ", what), info = x)
  }
}
# The places where a value can stand, and a name, with `x` there.
as_value <- function(x) sub("X", x, fixed = TRUE, c(
  "X", "--- X", "---\na: X", "a: X", "a:\n  X", "a:\n- X", "- - X", "a: 1\n\nb:\n  - 1\n  -   X", "a: [X]", "a: [1,X]", "a: [1,\n X]", "a: [[1], X]",
  "a: {b: X}", "a: {b: 1, c:\n X}", "a: {\"b\":X}", "a: [b: X]", "a: |\n  x\nb: X", "a:\n- |\n x\n- X", "a: 'it''s' # it's\nb: X",
  "a: \"\\\"\"\nb: X", "a: C:\\\nb: X", "a: don't\r\nb: X", "a: x\n  y\nb: X"
))
as_name <- function(x) sub("X", x, fixed = TRUE, c(
  "X: 1", "a: 1\nX: 1", "a:\n  X : 1", "- X: 1", "- - X: 1", "a:\n- b: 1\n  X: 1", "a: |\n  x\nX: 1", "a: 'x' # it's\nX: 1",
  "a: {X: 1}", "a: {b: 1, X: 1}", "a: {b: 'x', # it's\n X: 1}", "a: [X: 1]", "a: [1, X : 1]", "a: [{X: 1}]"
))

test_that("an anchor, an alias or a tag is refused wherever YAML allows it", {
  for (x in c("&a 1", "&a", "&a [1]", "&1 'x'", "&\u00e9 !x 1", "&a |")) expect_refused(as_value(x), anchor)
  for (x in c("&a b", "&a 'b'")) expect_refused(as_name(x), anchor)
  for (x in c("*a", "*a # b", "*1")) expect_refused(as_value(x), alias)
  expect_refused(as_name("*a "), alias)
  for (x in c("!expr 1", "!!int 1", "!!str", "! 1", "!<x> 1", "!<tag:yaml.org,2002:str> 1", "!!m%65rge x", "!m!x 1", "!!binary >-", "!a [1]", "!a &b 1")) {
    expect_refused(as_value(x), tag)
  }
  for (x in c("!!merge b", "!<!merge> b", "!expr stop('ran')", "! b")) expect_refused(as_name(x), tag)
  # On a line of its own, and in front of a text of more lines.
  expect_refused("a:\n  &b\n  c: 1", anchor, 2)
  expect_refused("a: &b |\n  x\n  y", anchor, 1)
  expect_refused("a:\n  !b\n  c: 1", tag, 2)
  expect_refused("a: !!str >-\n  x\n  y", tag, 1)
  # The files that stand for more than memory holds, or that a number tag made slow.
  many <- c("a0: &a0 [x,x]", "a1: &a1 [*a0,*a0]")
  expect_refused(paste(c(many, "? *a1", ": 1"), collapse = "\n"), anchor, 1)
  expect_refused(paste(c(many, "z: !!int [*a1]"), collapse = "\n"), anchor, 1)
})

test_that("a merge key, and a name that is a list or a mapping, is refused wherever a name can stand", {
  expect_refused(c(as_name("<<"), as_name("<< "), "a: {<<: {b: 1}}", "a: {<<, b: 1}", "a: {b: 1, <<}"), merge)
  expect_refused(c("a: {<<\n: 1}", "a: [<< # c\n : 1]"), merge, 1)
  for (x in c("[b]", "[]", "[b, c] ", "{b: 1}", "{}", "[[b], c]", "{b: [1]} ")) expect_refused(as_name(x), name)
  expect_refused(c("a: {[b]}", "a: {b: 1, {c: 1}}"), name)
  for (x in c("? b", "? [b]", "?\tb", "? 'b'")) expect_refused(as_name(x), question)
  expect_refused(c("? b\n: 1", "- ? b\n  : 1", "a: {? b\n: 1}"), question, 1)
  expect_refused(c("a: [?b]", "a: [b, ?b]", "a: {?b: 1}", "a: [? ]"), question)
})

test_that("a whole number that starts with a zero is refused, as a value and as a name", {
  for (x in c("017", "012", "08", "-08", "+012", "00", "-00", "0000019", "08 # c", "017 ")) expect_refused(as_value(x), zero)
  for (x in c("017", "08", "-08", "+012", "00", "012 ")) expect_refused(as_name(x), zero)
  expect_refused(c("a: {08}", "a: {b: 1, 012}", "a: [08", "a: 08\t"), zero)
  # What is no such number, and a text in quotes, is what it was.
  same <- list("0" = 0L, "-0" = 0L, "0.5" = 0.5, "00.5" = 0.5, "-01.5" = -1.5, "01e1" = 10, "012." = 12, "1.0" = 1, "0x1F" = 31, "0o17" = 15L, "100" = 100L)
  for (x in names(same)) {
    expect_equal(read_yaml(paste("a:", x), paste0("b: [", x, "]"), "c: 1"), list(a = same[[x]], b = unname(same[x]), c = 1), info = x)
    expect_length(read_yaml(paste0(x, ": 1")), 1)
  }
  for (x in c("08:30", "2024-01-01", "01-02-2024", "012 a", "a 012", "0_12", "08x", "0-8", "+", "--08", "1.0.8", "v.08", "08/09", "10:08")) {
    expect_identical(read_yaml(paste("a:", x), paste0("b: [", x, "]"), paste0(x, ": 1")), stats::setNames(list(x, list(x), 1), c("a", "b", x)), info = x)
  }
  expect_identical(read_yaml("a: '08'", "\"012\": 1", "b: |-", "  012", "c: 3", "  08", "d: 08", "  3 # 08"), list(a = "08", "012" = 1, b = "012", c = "3 08", d = "08 3"))
  # In a study file, its other tools' parts too, and in a protocol file.
  expect_error(ds_config(yaml_file(c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 08"))), paste("line 4 holds", zero), fixed = TRUE)
  expect_error(study("study: {code: 0123}"), paste("line 5 holds", zero), fixed = TRUE)
  expect_error(ds_protocol(yaml_file("participants: 090", "p.yaml"), shared), paste("The protocol file could not be read: line 1 holds", zero), fixed = TRUE)
})

test_that("a name that is null is refused wherever a name can stand", {
  for (x in c("~", "null", "Null", "NULL", "~ ")) expect_refused(as_name(x), null)
  expect_refused(c("a: {~}", "a: {b: 1, null}", "a: {null, b: 1}", "~:", "null:"), null)
  # In quotes it is a name, and as a value it is none.
  expect_identical(names(read_yaml("\"null\": 1", "'~': 2", "nullx: 3", "~x: 4", "\"\": 5", "a: {'~': 1}")), c("null", "~", "nullx", "~x", "", "a"))
  expect_identical(read_yaml("a: [~, null]", "b:", "  - ~", "  - c: null # d", "e: {f: ~}", "g: ~"),
    list(a = list(NULL, NULL), b = list(NULL, list(c = NULL)), e = list(f = NULL), g = NULL))
})

test_that("a text or a list right after a closing bracket, inside another, is refused", {
  expect_refused(c("a: [{}b: 1]", "a: [[]b: 1]", "a: [{} b: 1]", "a: [{}'b': 1]", "a: [[1] [2]]", "a: {b: {}c: 1}", "a: [{},\n [] # c\n  b]", "[{}1]"), after)
  expect_identical(read_yaml("a: [{}, [], b]", "c: {d: [1], e: {}}", "f: [[1] # g", "  , 2]", "h: '[{}b: 1]'", "i: x [] b"),
    list(a = list(stats::setNames(list(), character()), list(), "b"), c = list(d = list(1), e = stats::setNames(list(), character())), f = list(list(1), 2), h = "[{}b: 1]", i = "x [] b"))
})

test_that("a line of % and a second document are refused", {
  expect_refused(c("%YAML 1.2\n---\na: 1", "%TAG !m! x\n---\na: 1", "%x"), percent, 1)
  expect_refused(c("a: 1\n%x", "# c\n%YAML 1.1", "a:\n- 1\n%x: 1"), percent)
  expect_refused(c("a: 1\n---", "a: 1\n--- # c", "a: 1\n--- b", "a: |\n  x\n---", "---\n---", "a: 1\n...\n---", "a: 1\n...\nb: 1", "a: 1\r\n...\r\n# c\r\n---"), document)
  for (x in c("---\na: 1", "# c\n---\na: 1\n...", "a: 1\n... # c\n# d\n", "--- # c\na: 1\n...\n...")) expect_identical(read_yaml(x), list(a = 1), info = x)
})

test_that("a byte order mark may only start the file", {
  bom <- "\ufeff"
  expect_identical(read_yaml(paste0(bom, "a: 1")), list(a = 1))
  said <- "The study file could not be read: it holds a byte order mark (U+FEFF) that is not at its start. Take it out, or write it as an escape in a quoted text: \"\\ufeff\"."
  # The yaml package skips the mark at the start of a line, so all of these reach it as YAML.
  after <- c("a: 1", "&a b: 1", "*a : 1", "!!str a: 1", "<<: {b: 1}", "? a", "[a]: 1", "%x", "---", "# it's", "\"a\\0b\": 1", "'x: \"': 1")
  for (x in c(paste0(bom, bom, after), paste0("a: {b: 1,\n", bom, after), paste0("a: 1\n", bom, after), paste0("a: 1\r", bom, after), paste0("a: 1\r\n", bom, after))) {
    expect_error(read_yaml(x), said, fixed = TRUE, info = x)
  }
  # Inside a line it is refused too: one rule, and nothing of a text is lost unseen.
  for (x in c("a: b\ufeffc", "a: \"\ufeff\"", "a: 1 # \ufeff", "a: |\n  \ufeffx")) expect_error(read_yaml(x), said, fixed = TRUE, info = x)
  expect_identical(read_yaml("a: \"\\ufeffb\""), list(a = "\ufeffb"))
  protocol <- yaml_file(paste0("format: study.builder/protocol/1\n", bom, "name: &a b"), "p.yaml")
  expect_error(ds_protocol(protocol, shared), sub("study", "protocol", said), fixed = TRUE)
})

test_that("the same signs inside a text or a comment are only text", {
  plain <- c(
    "R&D", "a & b", "a &b", "5 * 3", "a *b", "up !20%", "Now !merged", "x !!merge", "100% !m%65rge", "a <<, b", "a << b!", "a <<", "<<x", "<< x", "<<",
    "what? now", "a ?b", "?x", "50%", "x%y", "C:\\0dir", "it's <<", "a#b \"[[", "a--- b", "-x", "x ---", "x ..."
  )
  for (x in plain) {
    expect_identical(read_yaml(paste("a:", x))$a, x)
    expect_identical(read_yaml(paste("- ", x))[[1]], x)
    expect_identical(read_yaml("a: b", paste0("  ", x), "c: 1")$a, paste("b", x))
    if (x != "<<") expect_identical(names(read_yaml(paste0(x, ": 1"))), x)
    if (!grepl("[,\\[]|^\\?", x)) {
      expect_identical(read_yaml(paste0("a: [", x, ", b]"))$a[[1]], x)
      expect_identical(read_yaml(paste0("a: {b: ", x, "}"))$a$b, x)
    }
  }
  # Inside quotes, a block text or a comment, they may stand at the start too.
  for (x in c(plain, "&a b", "*a", "!expr stop('ran')", "! 1", "!!merge x: 1", "<<: {a: 1}", "<<: *a", "? b", "?b", "[a]: 1", "{a: 1}: 1", "%TAG !m! x", "a: &b 1", "[&a, *a, !b]")) {
    single <- gsub("'", "''", x)
    double <- gsub("([\"\\\\])", "\\\\\\1", x)
    for (style in c("|-", ">-", "|2-", "|- # &a")) expect_identical(read_yaml(paste("a:", style), paste0("  ", x), "b: 1")$a, x, info = x)
    expect_identical(read_yaml(paste0("a: '", single, "'"))$a, x)
    expect_identical(read_yaml(paste0("a: [\"", double, "\"] # ", x))$a[[1]], x)
    expect_identical(names(read_yaml(paste0("'", single, "': 1"), paste0("a: {\"", double, "\": 1}"))), c(x, "a"))
    expect_identical(read_yaml(paste("#", x), "a: 1", paste("  #", x), "b: [2, #", paste0("# ", x), "3]"), list(a = 1, b = list(2, 3)))
    # At the start of a line of a quoted text.
    expect_identical(read_yaml("a: 'b", paste0("  ", single, "'"))$a, paste("b", x))
  }
  expect_identical(read_yaml("a: \"b", "%x\"")$a, "b %x")
  # In a study file, in every part.
  x <- study("study: {title: Now !merged, b: 'C:\\0dir', c: \"a <<, b\"} # C:\\0dir <<: !!merge &a *a", "protocol: {phase: 'C:\\0', study_title: up !20% in R&D}")
  expect_identical(x$params$phase, "C:\\0")
  expect_identical(x$params$study_title, "up !20% in R&D")
})

test_that("a plain text that starts with <<, ~ or null and goes on with other letters is that text", {
  for (x in paste0(c("<<", "~", "null", "Null", "NULL"), rep(c("\u00e9", "\u00a0", "\u4e2d\u6587", "\U0001F600", "\u20ac50 per visit", "\u00c9tude>>"), each = 5))) {
    expect_identical(read_yaml(paste("a:", x))$a, x)
    expect_identical(read_yaml(paste("-", x))[[1]], x)
    expect_identical(read_yaml(paste0("a: [", x, "]"))$a[[1]], x)
    expect_identical(names(read_yaml(paste0(x, ": 1"))), x)
    expect_identical(names(read_yaml(paste0("a: {b: 1, ", x, ": 1}"))$a), c("b", x))
    expect_identical(read_yaml(paste("a:", x), "  more")$a, paste(x, "more"))
  }
  expect_identical(study("protocol: {study_title: <<\u00c9tude pilote>>}")$params$study_title, "<<\u00c9tude pilote>>")
  expect_error(study("conduct: {n_sites: 3, <<\u00e9: {n_participants: 5}}"), "no setting called <<\u00e9,")
  # Without them they are what they were.
  expect_identical(read_yaml("a: ~", "b: null", "c: NULL # \u00e9", "d: nullx", "e:"), list(a = NULL, b = NULL, c = NULL, d = "nullx", e = NULL))
  # Written over, the parts of other tools keep them.
  f <- yaml_file(c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 1", "study: {title: <<\u00c9tude>>}", "source: {a: ~\u00e9, b: ~}"))
  before <- read_document(f, "study")[c("study", "source")]
  ds_write_config(f, f, shared)
  expect_identical(read_document(f, "study")[c("study", "source")], before)
})

test_that("an escaped NUL is refused in double quotes only", {
  for (x in c("\"a\\0b\"", "\"\\x00\"", "\"\\u0000\"", "\"\\U00000000\"", "\"\\\\\\0\"", "[b,\"\\0\"]", "{\"\\0\": 1}", "\"b\n  \\0\"", "'\"' # \"\nb: \"\\0\"")) {
    expect_error(read_yaml(paste("a:", x)), "^The study file holds a character that cannot be stored\\.$", info = x)
  }
  expect_identical(read_yaml("a: \"\\\\0\"")$a, "\\0")
  expect_identical(read_yaml("a: \"\\u00e90\"")$a, "\u00e90")
})

test_that("each number and text is what YAML 1.2 says, beside others that look like it", {
  expect_identical(read_yaml("a: '1e3'", "b: 1e3", "c: \"0o17\"", "d: 0o17", "g: [1e3,-.5E-1, 1e3x]", "h: {1e1: 2}"),
    list(a = "1e3", b = 1000, c = "0o17", d = 15L, g = list(1000, -0.05, "1e3x"), h = list("10" = 2)))
  # A text over two lines, or in a block, is a text.
  expect_identical(read_yaml("a: 1e3", "  1e3", "b: |-", "  12", "c: >-", "  1e3", "d: |-", "  true", "f: |", "g: 1"),
    list(a = "1e3 1e3", b = "12", c = "1e3", d = "true", f = "", g = 1))
  expect_identical(study("protocol:", "  phase: |-", "    12", "  product: |", "conduct: {ae_rate: 5e-1}", "study: \"5e-1\"")$params[c("phase", "product", "ae_rate")],
    list(phase = "12", product = "", ae_rate = 0.5))
  expect_identical(as.vector(read_yaml("a: 1e3", as_written = TRUE)$a), "1e3")
  # Also in a file whose last line has no line break.
  f <- yaml_file("")
  writeBin(charToRaw("a: |\n  x"), f)
  expect_identical(read_document(f, "study")$a, "x\n")
})

test_that("no R code runs, and code is only text when it is written as text", {
  ran <- tempfile()
  code <- paste0("file.create('", ran, "')")
  for (x in c("!expr ", "!!expr ", "!<!expr> ", "!%65xpr ", "!expr |-\n  ")) expect_error(read_yaml(paste0("a: ", x, code)), tag, fixed = TRUE)
  f <- yaml_file(c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 1", "study:", "  a: |-", paste("    !expr", code)))
  ds_write_config(f, f, shared)
  expect_identical(read_document(f, "study")$study$a, paste("!expr", code))
  expect_false(file.exists(ran))
})

test_that("brackets and dashes count as levels only where they are marks", {
  deep <- "^The study file is nested too deeply to read: at most 100 levels\\.$"
  row <- strrep("- ", 150)
  open <- strrep("[", 150)
  for (x in c(paste("a:", open), paste0("a: {b: ", open), paste0("a:\n  ", row, "x"), paste(strrep(" ", 0:150), "a:", collapse = "\n", sep = ""), paste0("a: 'it''s' \n", "b: ", open))) {
    expect_error(read_yaml(x), deep, info = substr(x, 1, 20))
  }
  for (x in c(paste("a: 1 #", row, open), paste0("#", row, open, "\na: 1"), paste0("a: '", open, "'"), paste0("a: \"\\\"", open, "\""), paste0("a: |\n  ", row, open), paste0("a: x", open))) {
    expect_identical(names(read_yaml(x)), "a", info = substr(x, 1, 20))
  }
})

test_that("ds_read_document() gives a whole file as it stands, and lists stay lists", {
  f <- yaml_file(c("one: [1]", "value: 1", "rows: [{a: 1}]", "none: []", "empty: {}", "no: no", "day: 2014-12-31"))
  same <- list(one = list(1), value = 1, rows = list(list(a = 1)), none = list(), empty = stats::setNames(list(), character()),
    no = "no", day = "2014-12-31")
  j <- yaml_file('{"one": [1], "value": 1, "rows": [{"a": 1}], "none": [], "empty": {}, "no": "no", "day": "2014-12-31"}', "study.json")
  for (what in c("study", "protocol", "workflow")) {
    expect_identical(ds_read_document(f, what), same, info = what)
    expect_equal(ds_read_document(j, what), same, info = what)
  }
  expect_identical(ds_read_document(f), same)
  # YAML by its name for a protocol, JSON by its name for the others.
  plain <- yaml_file("a: 1", "file.txt")
  for (what in c("study", "workflow")) expect_identical(ds_read_document(plain, what), list(a = 1), info = what)
  expect_error(ds_read_document(plain, "protocol"), "^The protocol file could not be read: ")
  expect_identical(ds_read_document(yaml_file("[1]")), list(1))
  expect_identical(ds_read_document(yaml_file("{}")), stats::setNames(list(), character()))
  expect_null(ds_read_document(yaml_file("# nothing")))

  # A leaf with the keys for gsm's names.
  lab <- ds_read_document(system.file("workflows", "leaf", "raw_lb.yaml", package = "sim.data"), "workflow")$table
  expect_identical(vapply(lab$only_gsm, `[[`, "", "name"), c("lbresn", "lbresu", "lbnrlo", "lbnrhi"))
  expect_identical(lab$only_gsm[[1]]$sql_gsm, "rptresn")

  # It does not judge: public data, no seed, the parts of other tools, an unknown setting.
  public <- ds_read_document(test_path("fixtures", "study_public-pilot.yaml"))
  expect_identical(public$origin, "public")
  expect_identical(public$build$snapshots, list("2014-12-31"))
  whole <- ds_read_document(yaml_file(c("format: study.portfolio/study/1", "id: A B", "origin: simulated", "seed: 1.5",
    "study: {title: T, sites: [1]}", "conduct: {nowhere: 2}", "build: {snapshots: [2024-12-31]}", "source: {commit: \"012\"}")))
  expect_identical(names(whole), c("format", "id", "origin", "seed", "study", "conduct", "build", "source"))
  expect_identical(whole[c("study", "build", "source")],
    list(study = list(title = "T", sites = list(1)), build = list(snapshots = list("2024-12-31")), source = list(commit = "012")))
  flow <- ds_read_document(system.file("workflows", "study", "study.yaml", package = "sim.data"), "workflow")
  expect_identical(flow$meta$Appends, list("site_traits"))
})

test_that("ds_read_document() leaves long texts and what cannot be stored to its caller", {
  head <- c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 1")
  long <- yaml_file(c(head, paste("protocol: {study_title:", strrep("t", 10001), "}")))
  expect_identical(nchar(ds_read_document(long)$protocol$study_title), 10001L)
  expect_error(ds_config(long, shared), "^The study file holds a text of more than 10,000 characters\\.$")
  odd <- yaml_file('{"format": "study.portfolio/study/1", "id": "a", "origin": "simulated", "seed": 1,
    "protocol": {"study_title": "a\\ud800b\\u0000c"}}', "study.json")
  expect_identical(utf8ToInt(ds_read_document(odd)$protocol$study_title), c(97L, 0xffffL, 98L, 0xffffL, 99L))
  expect_error(ds_config(odd, shared), "^The study file holds a character that cannot be stored\\.$")
})

test_that("a file that is not read stops with one sentence and the class sim_data_unread", {
  said <- function(expr) {
    e <- expect_no_warning(tryCatch(expr, error = identity))
    expect_s3_class(e, c("sim_data_unread", "error", "condition"), exact = TRUE)
    expect_null(conditionCall(e))
    conditionMessage(e)
  }
  tagged <- yaml_file(c("a: 1", "b: !x 1"))
  for (what in c("study", "protocol", "workflow")) {
    expect_identical(said(ds_read_document(tagged, what)), paste0("The ", what, " file could not be read: line 2 holds ", tag))
    expect_identical(said(ds_read_document(yaml_file(paste("a:", strrep("[", 150))), what)),
      paste("The", what, "file is nested too deeply to read: at most 100 levels."))
    large <- yaml_file(strrep("a", 1e6))
    expect_identical(said(ds_read_document(large, what)),
      paste("The", what, "file is larger than 1 MB, the most that is read as YAML. Save it as JSON, which may be 10 MB."))
    # Not there, a folder, or not one path. No sentence says where it was looked for.
    folder <- tempfile("folder")
    expect_identical(said(ds_read_document(file.path(folder, "gone.yaml"), what)), paste("There is no", what, "file called gone.yaml."))
    dir.create(folder)
    expect_identical(said(ds_read_document(paste0(folder, "/"), what)), paste0("There is no ", what, " file called ", basename(folder), "."))
    long <- strrep("n", 5000)
    expect_identical(said(ds_read_document(file.path(folder, long), what)), paste0("There is no ", what, " file called ", strrep("n", 200), "...."))
    for (path in list(c(tagged, tagged), character(), NA_character_, NULL, 1, list(tagged))) {
      expect_identical(said(ds_read_document(path, what)), paste("`path` must be the path of one", what, "file."))
    }
  }
  expect_identical(said(ds_read_document("C:\\of\\someone\\gone\n1.yaml")), "There is no study file called gone 1.yaml.")
  expect_identical(said(ds_read_document("caf\xe9.yaml")), "There is no study file called caf<e9>.yaml.")
  expect_identical(said(ds_read_document("")), "There is no study file called \"\".")
  expect_identical(said(ds_read_document(yaml_file("a: \"\\0\""), "workflow")), "The workflow file holds a character that cannot be stored.")
  expect_match(said(ds_read_document(yaml_file("{", "p.json"), "protocol")), "^The protocol file could not be read: ")
  # What is not the file's fault has another class.
  for (what in list("other", c("study", "protocol"), NA, NULL, 1)) {
    e <- expect_error(ds_read_document(tagged, what), "^`what` must be study, protocol or workflow\\.$")
    expect_false(inherits(e, "sim_data_unread"))
  }

  e <- expect_error(ds_read_document(no_such_path), "no_such_path")
  expect_false(inherits(e, "sim_data_unread"))

  # The same from the functions that check what they read, and only for the file itself.
  expect_identical(said(ds_config(tagged, shared)), paste("The study file could not be read: line 2 holds", tag))
  expect_identical(said(ds_config("gone.yaml", shared)), "There is no study file called gone.yaml.")
  expect_identical(said(ds_settings("gone.yaml", shared)), "There is no study file called gone.yaml.")
  expect_identical(said(ds_run(workflows = shared, config = "gone.yaml")), "There is no study file called gone.yaml.")
  # A file that cannot be read is not written over.
  good <- c("format: study.portfolio/study/1", "id: a", "origin: simulated", "seed: 1")
  old <- yaml_file(c(good, "study: {code: 012}"))
  before <- readLines(old)
  expect_match(said(ds_write_config(yaml_file(good, "good.yaml"), old, shared)), "^The study file could not be read: line 5 holds a whole number that starts with a zero")
  expect_identical(readLines(old), before)
  expect_identical(said(ds_protocol(tagged, shared)), paste("The protocol file could not be read: line 2 holds", tag))
  expect_identical(said(ds_protocol("gone.json", shared)), "There is no protocol file called gone.json.")
  expect_identical(said(ds_protocol(file.path(folder, "gone.json"), shared)), "There is no protocol file called gone.json.")
  expect_identical(said(ds_run(workflows = shared, protocol = file.path(folder, "gone.json"))), "There is no protocol file called gone.json.")
  expect_identical(said(ds_protocol(folder, shared)), paste0("There is no protocol file called ", basename(folder), "."))
  expect_identical(said(ds_protocol(file.path(folder, long), shared)), paste0("There is no protocol file called ", strrep("n", 200), "...."))
  expect_identical(said(ds_protocol("", shared)), "There is no protocol file called \"\".")
  expect_identical(said(study("protocol: {file: gone.json}")), "The study file names a protocol file that is not there: gone.json.")
  for (file in c("../p.json", "https://x.example/p.json", "/etc/hosts", "")) {
    e <- expect_error(study(paste0("protocol: {file: \"", file, "\"}")), "^The study file's protocol\\.file must name a file in the study file's own folder")
    expect_false(inherits(e, "sim_data_unread"), info = file)
  }
  e <- expect_error(study("conduct: {nowhere: 2}"), "^sim.data has no setting called nowhere")
  expect_false(inherits(e, "sim_data_unread"))

  # A file that may not be opened.
  closed <- yaml_file("a: 1")
  Sys.chmod(closed, "000")
  skip_if(file.access(closed, 4) == 0, "every file can be read here")
  expect_identical(said(ds_read_document(closed)), "The study file could not be read: it cannot be opened.")
})
