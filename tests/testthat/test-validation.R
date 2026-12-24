ok_files <- function() {
  list(
    "study/study.yaml" = study_yaml(paste0(
      "  - name: sim.data::Call\n    output: go\n    params:\n      workflow: rec\n",
      "      with: {note: \"'x'\"}\n"
    ), calls = "[rec]"),
    "leaf/rec.yaml" = rec_leaf
  )
}

expect_invalid <- function(files, pattern) {
  expect_error(ds_workflows(write_workflows(files)), pattern)
}

test_that("a valid set loads", {
  wf <- ds_workflows(write_workflows(ok_files()))
  expect_s3_class(wf, "sim_data_workflows")
  expect_setequal(names(wf$workflows), c("study", "rec"))
  expect_equal(names(wf$tables), "rec")
})

test_that("the shipped workflows load", {
  wf <- ds_workflows()
  expect_true(all(c("study", "site", "participant", "raw_subj", "snapshot") %in% names(wf$workflows)))
  expect_output(print(wf), "workflows")
})

test_that("the shipped set is kept until a file changes, and another folder is read every time", {
  first <- ds_workflows()
  on.exit(shipped$files <- NULL)
  shipped$workflows$path <- "kept"
  expect_identical(ds_workflows()$path, "kept")
  # Another byte in one file, or a file more or less.
  for (change in list(function(x) { x[[2]][[1]] <- as.raw(1); x }, function(x) x[-3], function(x) c(x, new.yaml = list(raw())))) {
    shipped$workflows$path <- "kept"
    shipped$files <- change(shipped$files)
    expect_identical(ds_workflows(), first)
  }
  d <- tempfile("wf")
  dir.create(d)
  file.copy(first$path, d, recursive = TRUE)
  own <- file.path(d, "workflows")
  expect_identical(ds_workflows(own)$reference$arms$rows, first$reference$arms$rows)
  f <- file.path(own, "reference", "arms.yaml")
  writeLines(sub("Arm A", "Arm X", readLines(f)), f)
  expect_identical(ds_workflows(own)$reference$arms$rows[[1]][[2]], "Arm X")
  expect_identical(ds_workflows()$reference$arms$rows[[1]][[2]], "Arm A")
  # A change that keeps the size and the time of a file is seen too.
  was <- contents(f)
  at <- file.info(f)
  writeLines(sub("Arm X", "Arm Y", readLines(f)), f)
  Sys.setFileTime(f, at$mtime)
  expect_identical(file.info(f)[c("size", "mtime")], at[c("size", "mtime")])
  expect_false(identical(contents(f), was))
})

test_that("ids must be unique", {
  f <- ok_files()
  f[["event/rec.yaml"]] <- sub("Type: leaf", "Type: event", rec_leaf)
  expect_invalid(f, "id used by more than one file")
})

test_that("callees must exist", {
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("workflow: rec", "workflow: nowhere", f[["study/study.yaml"]])
  expect_invalid(f, "calls unknown workflow 'nowhere'")
})

test_that("declared Reads, Appends and Calls must match the steps", {
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("Calls: [rec]", "Calls: []", f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "meta\\$Calls declares \\[\\] but the steps call \\[rec\\]")
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("Reads: [ev]", "Reads: [ev, rec]", rec_leaf, fixed = TRUE)
  expect_invalid(f, "meta\\$Reads declares \\[ev, rec\\] but the steps read \\[ev\\]")
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("Appends: [rec]", "Appends: []", rec_leaf, fixed = TRUE)
  expect_invalid(f, "meta\\$Appends declares \\[\\] but the steps append to \\[rec\\]")
})

test_that("forbidden functions are refused", {
  for (bad in c("random()", "now()", "current_date", "uuid()", "setseed(0.5)",
                "row_number() OVER (PARTITION BY ev.event_id)")) {
    f <- ok_files()
    f[["leaf/rec.yaml"]] <- sub("CAST(ev.note AS VARCHAR)", paste0("CAST(", bad, " AS VARCHAR)"), rec_leaf, fixed = TRUE)
    expect_invalid(f, "draw with u\\(\\)")
  }
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("note: \"'x'\"", "note: \"CAST(random() AS VARCHAR)\"", f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "study/go: with note uses random")
})

test_that("parameters workr would rewrite are refused", {
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("workflow: rec\n", "workflow: rec\n      where: Description\n",
                                 f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "is a meta key or step output name")
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("workflow: rec\n", "workflow: rec\n      where: expr(1)\n",
                                 f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "may not start with expr")
})

test_that("only Sql and Call steps with known parameters are allowed", {
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("sim.data::Call", "base::print", f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "step must be sim.data::Sql or sim.data::Call")
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("workflow: rec\n", "workflow: rec\n      loop: 3\n",
                                 f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "unknown parameter\\(s\\) loop")
})

test_that("a leaf needs a table, and the folder must match Type", {
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("table:\n  name: rec\n", "nottable:\n  name: rec\n", rec_leaf, fixed = TRUE)
  expect_invalid(f, "a leaf declares the table it appends")
  f <- ok_files()
  f[["site/rec.yaml"]] <- f[["leaf/rec.yaml"]]
  f[["leaf/rec.yaml"]] <- NULL
  expect_invalid(f, "meta\\$Type is 'leaf' but the file is in folder 'site'")
})

test_that("unknown parameters and bad values are refused at run time", {
  wf <- ds_workflows(write_workflows(ok_files()))
  expect_error(ds_run(list(nope = 1), workflows = wf), "Unknown parameter")
  expect_error(ds_run(list(n_kids = 1.5), workflows = wf), "whole number")
  expect_error(ds_run(seed = 1.5, workflows = wf), "whole number")
})

test_that("only a table's leaf appends to it, and always BY NAME", {
  f <- ok_files()
  f[["study/study.yaml"]] <- study_yaml(paste0(
    "  - name: sim.data::Sql\n    output: go\n    params:\n",
    "      sql: INSERT INTO rec BY NAME SELECT ev.event_id, ev.event_dt AS entered_dt FROM ev\n"
  ), appends = "[rec]")
  expect_invalid(f, "study: appends to rec, which only its leaf rec may append to")
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("INSERT INTO rec BY NAME", "INSERT INTO rec", rec_leaf, fixed = TRUE)
  expect_invalid(f, "write INSERT INTO rec BY NAME")
})

test_that("quoted or schema-qualified reads count, and unknown tables are refused", {
  for (from in c("\"rec\"", "main.rec")) {
    f <- ok_files()
    f[["leaf/rec.yaml"]] <- sub("FROM (SELECT * FROM ev) ev", paste0("FROM (SELECT * FROM ev) ev CROSS JOIN ", from, " x"),
                               rec_leaf, fixed = TRUE)
    expect_invalid(f, "meta\\$Reads declares \\[ev\\] but the steps read \\[ev, rec\\]")
  }
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("FROM (SELECT * FROM ev) ev", "FROM (SELECT * FROM ev) ev CROSS JOIN nosuch",
                             rec_leaf, fixed = TRUE)
  expect_invalid(f, "rec: reads nosuch, which is not a declared table")
})

test_that("an E'' string does not hide the rest of the statement", {
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("CAST(ev.note AS VARCHAR)", "E'p\\';q'", rec_leaf, fixed = TRUE)
  wf <- ds_workflows(write_workflows(f))
  r <- ds_run(workflows = wf)
  on.exit(ds_close(r))
  expect_equal(ds_table(r, "rec")$note, "p';q")
})

test_that("file reads, session statements and quoted calls are refused", {
  for (bad in c("(SELECT count(*) FROM read_csv('probe.csv'))", "\"random\"()", "transaction_timestamp()")) {
    f <- ok_files()
    f[["leaf/rec.yaml"]] <- sub("CAST(ev.note AS VARCHAR)", paste0("CAST(", bad, " AS VARCHAR)"), rec_leaf, fixed = TRUE)
    expect_invalid(f, "draw with u\\(\\)")
  }
})

test_that("the limits of a parameter are checked when declared and when used", {
  with_params <- function(from, to) {
    f <- ok_files()
    f[["study/study.yaml"]] <- sub(from, to, f[["study/study.yaml"]], fixed = TRUE)
    f
  }
  n_kids <- "{type: integer, default: 3}"
  prob <- "{type: number, default: 0.5}"
  wf <- ds_workflows(write_workflows(with_params(n_kids, "{type: integer, default: 3, min: 1}")))
  expect_error(ds_run(list(n_kids = 0), workflows = wf), "Parameter n_kids must be at least 1.", fixed = TRUE)
  expect_equal(ds_params(wf)$min[[1]], "1")
  expect_true(is.na(ds_params(wf)$max[[1]]))
  wf <- ds_workflows(write_workflows(with_params(n_kids, "{type: integer, default: 3, max: 100000}")))
  expect_error(ds_run(list(n_kids = 1e6), workflows = wf), "Parameter n_kids must be at most 100000.", fixed = TRUE)

  expect_invalid(with_params(n_kids, "{type: integer, default: 3, min: 0.5}"), "n_kids has a min or max that is not of type integer")
  expect_invalid(with_params(n_kids, "{type: integer, default: 3, min: 4}"), "Parameter n_kids must be at least 4")
  expect_invalid(with_params(n_kids, "{type: string, default: a, min: 1}"), "n_kids is a string, so it takes no min or max")
  expect_invalid(with_params("{type: date, default: '2024-01-01'}", "{type: date, default: '2024-01-01', max: soon}"),
                 "start_dt has a min or max that is not of type date")
  sums <- function(entry) with_params("steps:\n", paste0("  ParamSums:\n    - ", entry, "\nsteps:\n"))
  expect_invalid(sums("{params: [prob, nope], max: 1}"), "each entry of meta\\$ParamSums needs params")
  two <- function(max) {
    f <- sums(paste0("{params: [prob, other], max: ", max, "}"))
    f[["study/study.yaml"]] <- sub(prob, paste0(prob, "\n    other: ", prob), f[["study/study.yaml"]], fixed = TRUE)
    f
  }
  expect_invalid(two(0.9), "the defaults are not allowed: Parameters prob and other must add up to at most 0.9")
  wf <- ds_workflows(write_workflows(two(1)))
  expect_error(ds_run(list(prob = 0.6), workflows = wf), "Parameters prob and other must add up to at most 1.", fixed = TRUE)
})

test_that("a parameter or a column with an unknown key is refused", {
  # YAML cuts a description without quotes at its comma.
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("default: 3}", "default: 3, description: Kids, all of them}", f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "study: parameter n_kids has an unknown key 'all of them'")
  f <- ok_files()
  f[["leaf/rec.yaml"]] <- sub("{name: note, type: VARCHAR}", "{name: note, type: VARCHAR, description: A note, or none}", rec_leaf, fixed = TRUE)
  expect_invalid(f, "rec: column note has an unknown key 'or none'")
})

test_that("the values, at_most and work_out of a parameter are checked when declared", {
  with_kids <- function(more) {
    f <- ok_files()
    f[["study/study.yaml"]] <- sub("n_kids: {type: integer, default: 3}", more, f[["study/study.yaml"]], fixed = TRUE)
    f
  }
  expect_invalid(with_kids("n_kids: {type: integer, default: 3, values: [3]}"), "n_kids lists values, so it must be a string")
  expect_invalid(with_kids("n_kids: {type: string, default: a, values: [b, c]}"), "n_kids lists values, so it must be a string")
  expect_invalid(with_kids("n_kids: {type: integer, default: 3, at_most: nope}"), "the at_most of parameter n_kids must be another number parameter")
  expect_invalid(with_kids("n_kids: {type: integer, default: 3, work_out: {sql: SELECT 1}}"), "the work_out of parameter n_kids needs sql, and when")
  end <- "end_by: {type: string, default: a, values: [a, b]}\n    n_kids: {type: integer, default: 3, work_out: {when: {end_by: b}, sql: %s}}"
  expect_invalid(with_kids(sprintf(end, "SELECT random()")), "the work_out of parameter n_kids uses random")
  wf <- ds_workflows(write_workflows(with_kids(sprintf(end, "SELECT 5"))))
  r <- ds_run(list(end_by = "b"), workflows = wf)
  on.exit(ds_close(r))
  expect_equal(r$params$n_kids, 5)
})

test_that("a label or unit that is not one short line of text is refused, and a set may have none", {
  bad <- c("3", "~", "[a, b]", "\"\"", "\" \"", "\"two\\nlines\"", "\"a\\u202eb\"", paste0("\"", strrep("x", 61), "\""))
  for (key in c("label", "unit")) {
    for (x in bad) {
      f <- ok_files()
      f[["study/study.yaml"]] <- sub("default: 3}", paste0("default: 3, ", key, ": ", x, "}"), f[["study/study.yaml"]], fixed = TRUE)
      expect_invalid(f, paste0("study: parameter n_kids needs a ", key, " that is one line of text, of at most 60 characters"))
    }
  }
  sizes <- function(table = "", column = "") {
    c(ok_files(), "reference/sizes.yaml" = paste0("meta: {Type: reference, ID: sizes, Description: Sizes.}\ntable:\n  name: sizes\n  replace: true\n", table,
      "  columns:\n    - {name: size, type: INTEGER", column, "}\nrows: [[1]]\n"))
  }
  expect_invalid(sizes("  label: [a, b]\n"), "sizes: table sizes needs a label that is one line")
  expect_invalid(sizes(column = ", label: 5"), "sizes: column size needs a label that is one line")
  expect_invalid(sizes(column = ", unit: true"), "sizes: column size needs a unit that is one line")
  wf <- ds_workflows(write_workflows(sizes()))
  expect_identical(ds_params(wf)$label, rep(NA_character_, 3))
  expect_identical(ds_params(wf)$unit, rep(NA_character_, 3))
  expect_identical(ds_params(wf, tables = TRUE)$label, NA_character_)
  wf <- ds_workflows(write_workflows(sizes("  label: Sizes of things\n", ", label: One size, unit: \u00b5m")))
  expect_identical(ds_params(wf, tables = TRUE)$label, "Sizes of things")
  expect_identical(wf$reference$sizes$columns[[1]]$unit, "\u00b5m")
})

test_that("a group that is no part of a study file is refused", {
  f <- ok_files()
  f[["study/study.yaml"]] <- sub("default: 3}", "default: 3, group: other}", f[["study/study.yaml"]], fixed = TRUE)
  expect_invalid(f, "study: parameter n_kids has the group 'other' \\(use one of protocol, conduct, findings\\)")
})

test_that("what a table declares for gsm's names is checked", {
  with <- function(from, to) {
    f <- ok_files()
    f[["leaf/rec.yaml"]] <- sub(from, to, rec_leaf, fixed = TRUE)
    f
  }
  note <- function(more) with("{name: note, type: VARCHAR}", paste0("{name: note, type: VARCHAR, ", more, "}"))
  expect_invalid(note("gsm: a b"), "rec: a gsm name is letters, digits and _")
  expect_invalid(note("gsm: 5"), "rec: a gsm name is letters, digits and _")
  expect_invalid(note("gsm: Parent"), "rec: two columns of a snapshot with gsm's names have one name")
  expect_invalid(note("gsm: Event_ID"), "rec: two columns of a snapshot with gsm's names have one name")
  expect_invalid(note("sql_gsm: 'note || random()'"), "rec: a sql_gsm uses random\\(\\)")
  expect_invalid(note("sql_gsm: (SELECT max(x) FROM gone)"), "rec: a sql_gsm uses gone")
  expect_invalid(note("sql_gsm: 'note; DROP TABLE rec'"), "rec: a sql_gsm uses something other than one expression")
  for (sql in c("rep, note", "*", "out_rec.*", "unnest([1, 2])", "note -- hi", "note AS y", "note;")) {
    expect_invalid(note(paste0("sql_gsm: '", sql, "'")), "rec: a sql_gsm uses something other than one expression")
  }
  expect_invalid(note("sql_gsm: 5"), "rec: a sql_gsm uses something other than one expression")
  only <- function(col) with("steps:\n", paste0("  only_gsm:\n    - ", col, "\nsteps:\n"))
  expect_invalid(only("{name: note, type: VARCHAR}"), "rec: two columns of a snapshot with gsm's names have one name")
  expect_invalid(only("{name: more, type: TEXT}"), "rec: column more has type 'TEXT'")
  gone <- function(x) paste0("rec: gsm's names take the column ", x, ", which the table does not have")
  expect_invalid(note("sql_gsm: ' Nota '"), gone("nota"))
  expect_invalid(only("{name: more, type: INTEGER}"), gone("more"))
  expect_invalid(only("{name: current_date, type: DATE}"), gone("current_date"))
  expect_invalid(only("{name: more, type: INTEGER, sql_gsm: rep, internal: true}"), "rec: a column of only_gsm is there to be shown, so it takes no internal")
  no_list <- "rec: the columns of table rec are not a list of \\{name, type\\}"
  expect_invalid(with("steps:\n", "  only_gsm: {name: more, type: INTEGER, sql_gsm: rep}\nsteps:\n"), no_list)
  expect_invalid(with("  columns:\n", "  columns: {name: more, type: INTEGER}\n  other:\n"), no_list)
  for (sql in c("REP", " rep ", "event_id", "'NULL'")) {
    expect_s3_class(ds_workflows(write_workflows(only(paste0("{name: more, type: VARCHAR, sql_gsm: ", sql, "}")))), "sim_data_workflows")
  }
  # A column without sql_gsm may have the name of the clock, and stays a column.
  f <- with("{name: note, type: VARCHAR}", "{name: note, type: VARCHAR}\n    - {name: current_date, type: VARCHAR}")
  dated <- ds_run(workflows = ds_workflows(write_workflows(f)))
  on.exit(ds_close(dated))
  for (names in c("sim.data", "gsm")) expect_identical(ds_snapshot(dated, "2030-01-01", names = names)$rec$current_date, NA_character_)
  # A name and a column that are fine; the default names do not show them.
  f <- only("{name: more, type: INTEGER, sql_gsm: rep + 1}")
  f[["leaf/rec.yaml"]] <- sub("{name: etype,", "{name: etype, gsm: Kind,", f[["leaf/rec.yaml"]], fixed = TRUE)
  r <- ds_run(workflows = ds_workflows(write_workflows(f)))
  on.exit(ds_close(r), add = TRUE)
  s <- ds_snapshot(r, "2030-01-01", engine_columns = FALSE)$rec
  g <- ds_snapshot(r, "2030-01-01", engine_columns = FALSE, names = "gsm")$rec
  expect_identical(names(s), c("parent", "etype", "rep", "note"))
  expect_identical(names(g), c("parent", "Kind", "rep", "note", "more"))
  expect_identical(g$more, s$rep + 1L)
  expect_gt(nrow(g), 0)
  # A key that only starts like only_gsm is not it.
  f <- with("steps:\n", "  only_gsm_x:\n    - {name: more, type: INTEGER, sql_gsm: rep}\nsteps:\n")
  x <- ds_run(workflows = ds_workflows(write_workflows(f)))
  on.exit(ds_close(x), add = TRUE)
  expect_identical(names(ds_snapshot(x, "2030-01-01", engine_columns = FALSE, names = "gsm")$rec), names(s))
})
