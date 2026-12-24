labs_at <- function(r) {
  lb <- ds_table(r, "raw_lb")
  lapply(split(lb$lbtstnam, lb$visnam), function(x) sort(unique(x)))
}
p <- list(n_participants = 15, n_sites = 2)

test_that("visit_labs says which tests a visit draws, and keeps their values", {
  some <- data.frame(lab_visit = c("Screening", "VISIT 2", "VISIT 2"), lab_name = c("Alanine Aminotransferase", "Alanine Aminotransferase", "Hematocrit"))
  forms <- ds_reference("visit_forms")
  a <- ds_run(p, seed = 8)
  b <- ds_run(p, seed = 8, reference = list(visit_labs = some))
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  expect_identical(labs_at(b), list(
    Screening = "Alanine Aminotransferase", `VISIT 2` = c("Alanine Aminotransferase", "Hematocrit")
  ))
  # A result does not depend on which other tests are drawn; hematocrit
  # still follows the hemoglobin that was not reported.
  x <- ds_table(a, "raw_lb")
  y <- ds_table(b, "raw_lb")
  x <- x[match(y$event_id, x$event_id), ]
  rownames(x) <- NULL
  expect_identical(x, y)
})

test_that("a visit where no lab test is drawn has no lab form", {
  forms_at <- function(...) {
    r <- ds_run(p, seed = 8, ...)
    on.exit(ds_close(r))
    e <- ds_table(r, "raw_dataent")
    lb <- ds_table(r, "raw_lb")
    log <- ds_event_log(r)
    drawn <- unique(sub("/lab_panel:.*$", "", lb$event_id))
    # One lab form per visit with a result, and no lab event anywhere else.
    expect_setequal(sub("/entry:LB$", "", e$event_id[e$form_domain == "LB"]), drawn)
    expect_setequal(sub("/lab_panel:LB$", "", log$event_id[log$event_type == "lab_panel"]), drawn)
    list(lab = unique(e$visnam[e$form_domain == "LB"]), other = e[e$form_domain != "LB", c("event_id", "entered_dt")])
  }
  all <- forms_at()
  one <- forms_at(reference = list(visit_labs = data.frame(lab_visit = "Screening", lab_name = ds_reference("lab_tests")$lab_name[1:3])))
  none <- forms_at(reference = list(lab_tests = ds_reference("lab_tests")[0, ]))
  expect_identical(one$lab, "Screening")
  expect_length(none$lab, 0)
  expect_equal(one$other, all$other, ignore_attr = TRUE)
})

test_that("a test with no range has a record and no result", {
  labs <- rbind(ds_reference("lab_tests")[1, ], NA)
  labs[2, c("lb_test_n", "lab_panel", "lab_name")] <- list(2L, "PANEL", "Odd marker")
  r <- ds_run(p, reference = list(lab_tests = labs))
  on.exit(ds_close(r))
  lb <- ds_table(r, "raw_lb")
  odd <- lb[lb$lbtstnam == "Odd marker", ]
  expect_equal(nrow(odd), sum(lb$lbtstnam != "Odd marker"))
  expect_true(all(is.na(odd$rptresn)))
  expect_true(all(odd$toxgrg_nsv == ""))
  expect_false(anyNA(lb$rptresn[lb$lbtstnam != "Odd marker"]))
})

test_that("visit_labs that match nothing stop the run", {
  bad <- function(says, ...) expect_error(ds_run(p, reference = list(visit_labs = data.frame(...))), says)
  bad("^visit_labs names the lab test ALT, which lab_tests does not have\\.$", lab_visit = "Screening", lab_name = "ALT")
  bad("^visit_labs lists lab tests at the visit Nowhere, which has no LB form", lab_visit = "Nowhere", lab_name = "Sodium")
  bad("^visit_labs lists the lab test Sodium more than once at the visit Screening\\.$", lab_visit = "Screening", lab_name = c("Sodium", "Sodium"))
})

test_that("tables a caller fills keep no gsm names, and the raw tables do", {
  expect_true(all(c("visit_name") %in% names(ds_reference("visit_plan"))))
  expect_named(ds_reference("visit_labs"), c("lab_visit", "lab_name"))
  expect_true(all(c("lab_panel", "lab_name") %in% names(ds_reference("lab_tests"))))
  expect_false(any(c("visnam", "lbtstnam", "battrnam") %in% unlist(lapply(ds_reference(), names))))
  expect_error(ds_run(reference = list(visit_plan = data.frame(visnam = "A", visit_day = 1))),
               "^Reference table visit_plan has no column named visnam\\.$")
})

test_that("the lab catalog agrees with lab_tests and can be used as lab_tests", {
  cat <- ds_reference("lab_catalog")
  tests <- cat[cat$cat_kind == "test", ]
  own <- ds_reference("lab_tests")
  same <- setdiff(names(own), c("lb_test_n", "lb_ratio_lo", "lb_ratio_hi"))
  expect_equal(tests$cat_n[1:30], own$lb_test_n)
  expect_equal(tests[1:30, same], own[same], ignore_attr = TRUE)
  # The parts of the leukocytes add up to less than the whole.
  expect_lt(sum(tests$lb_ratio_hi[tests$lb_from %in% 27]), 1)
  # Its own name finds each test, so a test by another name is never called the same.
  expect_identical(read_labs(lapply(tests$lab_name, function(x) list(name = x, collects = character())), ds_workflows())$lab_tests$lab_name, tests$lab_name)
  # Every name belongs to one row, and is written the way names are looked up.
  nm <- unlist(strsplit(cat$lab_names, "|", fixed = TRUE))
  expect_false(anyDuplicated(nm) > 0)
  expect_true(all(grepl("^[a-z0-9%+]+( [a-z0-9%+]+)*$", nm)))
  tests$lb_test_n <- tests$cat_n
  r <- ds_run(p, reference = list(lab_tests = tests[names(own)]))
  on.exit(ds_close(r))
  lb <- ds_table(r, "raw_lb")
  expect_setequal(lb$lbtstnam, tests$lab_name)
  i <- match(lb$lbtstnam, tests$lab_name)
  expect_true(all(lb$rptresn >= tests$lb_min[i] & lb$rptresn <= tests$lb_max[i]))
  # A graded result lies outside the normal range, whatever the decimals.
  graded <- lb$toxgrg_nsv %in% c("1", "2", "3", "4")
  expect_true(all(lb$rptresn[graded] < tests$lb_lo[i[graded]] | lb$rptresn[graded] > tests$lb_hi[i[graded]]))
  measured <- tests[is.na(tests$lb_from), ]
  edge <- 0.1 * (measured$lb_hi - measured$lb_lo) + 1e-9
  high <- measured$lb_side == "H"
  expect_true(all(round(measured$lb_hi + edge, measured$lb_dec)[high] > measured$lb_hi[high]))
  expect_true(all(round(measured$lb_lo - edge, measured$lb_dec)[!high] < measured$lb_lo[!high]))
  w <- reshape(lb[lb$lbtstnam %in% c("Leukocytes", "Neutrophils", "Lymphocytes", "Monocytes", "Eosinophils", "Basophils"),
                  c("subjid", "visnam", "lbtstnam", "rptresn")],
               direction = "wide", idvar = c("subjid", "visnam"), timevar = "lbtstnam")
  parts <- rowSums(w[paste0("rptresn.", c("Neutrophils", "Lymphocytes", "Monocytes", "Eosinophils", "Basophils"))])
  expect_true(all(parts <= w$rptresn.Leukocytes + 1e-9))
})
