tiny <- list(n_participants = 8, n_sites = 2)
try_reference <- function(..., params = tiny) {
  r <- ds_run(params, reference = list(...))
  ds_close(r)
}

test_that("the shipped rows given back change nothing", {
  a <- ds_run(tiny, seed = 3)
  b <- ds_run(tiny, seed = 3, reference = ds_reference())
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  for (t in c(names(a$workflows$tables), "event_log", names(ds_reference()))) {
    expect_identical(ds_table(a, t), ds_table(b, t), info = t)
  }
})

test_that("a study uses the rows it is given, as a data frame or as a list of rows", {
  labs <- data.frame(
    battrnam = "PANEL", lbtstnam = c("First", "Second"), lb_unit = "U/L", lb_lo = c(1, 10), lb_hi = c(2, 20),
    lb_side = "H", lb_dec = 1, lb_min = 0, lb_max = 100, lb_graded = FALSE
  )
  rows <- lapply(1:2, function(i) as.list(labs[i, ]))
  a <- ds_run(tiny, reference = list(lab_tests = labs))
  b <- ds_run(tiny, reference = list(lab_tests = rows))
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  lb <- ds_table(a, "raw_lb")
  expect_setequal(lb$lbtstnam, c("First", "Second"))
  expect_true(all(lb$rptresn[lb$lbtstnam == "Second"] >= 10))
  # The numbering column was left out, so the tests are 1 and 2 in the order given.
  expect_identical(ds_table(a, "lab_tests")$lb_test_n, 1:2)
  expect_identical(lb, ds_table(b, "raw_lb"))
})

test_that("rows that cannot be used stop the run with one sentence", {
  forms <- ds_reference("visit_forms")
  expect_error(try_reference(nowhere = forms), "^There is no reference table named nowhere\\.$")
  expect_error(try_reference(geography = forms), "^The rows of reference table geography are fixed\\.")
  expect_error(try_reference(forms), "must be a named list")
  expect_error(try_reference(visit_forms = "VS"), "must be a data frame or a list of rows")
  # Rows under names are not a list of rows, in either engine.
  expect_error(try_reference(visit_forms = list(a = as.list(forms[1, ]))), "must be a data frame or a list of rows")
  # Of several wrong names, the first by code point.
  expect_error(try_reference(zz = forms, Z = forms), "^There is no reference table named Z\\.$")
  expect_error(try_reference(visit_forms = cbind(forms, zz = 1, Z = 1)), "has no column named Z\\.$")
  bad <- forms
  bad$form[1] <- "a\xffb"
  expect_error(try_reference(visit_forms = bad),
               "^Reference table visit_forms, row 1: form holds a character that cannot be stored\\.$")
  expect_error(try_reference(visit_forms = forms["form"]), "^Reference table visit_forms needs the column form_visit\\.$")
  expect_error(try_reference(visit_forms = cbind(forms, x = 1)), "has no column named x\\.$")
  forms$form[2] <- NA
  expect_error(try_reference(visit_forms = forms), "^visit_forms has a row with no visit or no form\\.$")
  pk <- ds_reference("pk_samples")
  pk$pk_day <- pk$pk_day + 0.5
  expect_error(try_reference(pk_samples = pk), "^Reference table pk_samples, row 1: pk_day must be a whole number\\.$")
  labs <- ds_reference("lab_tests")
  labs$lb_lo[3] <- Inf
  expect_error(try_reference(lab_tests = labs), "row 3: lb_lo must be a number\\.$")
  labs$lb_lo[3] <- 500
  expect_error(try_reference(lab_tests = labs), "^The lab test Alkaline Phosphatase needs lb_min, lb_lo")
  expect_error(ds_reference("nowhere"), "^There is no reference table named nowhere\\.$")
  for (x in list(c("arms", "visit_plan"), NA_character_, 1, character())) {
    expect_error(ds_reference(x), "^`table` must be the name of one reference table, such as \"arms\"\\.$")
  }
})

# Text that would do harm if it were pasted into SQL or a page.
hostile <- c(
  "'; DROP TABLE raw_visit; --", "a\"b'c", "<img src=x onerror=alert(1)>", "x' || (SELECT 1) || '",
  "{{seed}} \\ % $1 \u00e9\u4e2d", "expr(stop())"
)

test_that("given text is stored as it is and runs nothing", {
  labs <- data.frame(
    battrnam = hostile, lbtstnam = rev(hostile), lb_unit = hostile, lb_lo = 1, lb_hi = 2,
    lb_side = "H", lb_dec = 1, lb_min = 0, lb_max = 100, lb_graded = FALSE
  )
  r <- ds_run(tiny, reference = list(lab_tests = labs))
  on.exit(ds_close(r))
  lb <- ds_table(r, "raw_lb")
  expect_setequal(lb$lbtstnam, hostile)
  expect_setequal(lb$battrnam, hostile)
  plain <- ds_run(tiny)
  on.exit(ds_close(plain), add = TRUE)
  for (t in setdiff(names(r$workflows$tables), "raw_lb")) expect_identical(ds_table(r, t), ds_table(plain, t), info = t)
})

test_that("a check in a reference file is one SELECT over reference tables", {
  ref <- function(check) paste0(
    "meta: {Type: reference, ID: things, Description: Things.}\n",
    "table:\n  name: things\n  columns:\n    - {name: thing_n, type: INTEGER}\n",
    "rows:\n  - [1]\nchecks:\n  - ", check, "\n"
  )
  files <- function(check) list(
    "study/study.yaml" = study_yaml(paste0(
      "  - name: sim.data::Call\n    output: go\n    params:\n      workflow: rec\n",
      "      with: {note: \"'x'\"}\n"
    ), calls = "[rec]"),
    "leaf/rec.yaml" = rec_leaf, "reference/things.yaml" = ref(check)
  )
  load <- function(check) ds_workflows(write_workflows(files(check)))
  expect_error(load("DELETE FROM things"), "something other than SELECT")
  expect_error(load("SELECT 'x' AS problem FROM things; SELECT 1"), "more than one statement")
  expect_error(load("SELECT 'x' AS problem FROM rec"), "a check uses rec")
  expect_error(load("SELECT 'x' AS problem FROM things WHERE random() < 1"), "a check uses random")
  wf <- load("SELECT 'Too many kids.' AS problem FROM params WHERE n_kids > 5")
  ds_close(ds_run(workflows = wf))
  expect_error(ds_run(list(n_kids = 6), workflows = wf), "^Too many kids\\.$")
})
