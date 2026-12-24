labs_at <- function(r) {
  lb <- ds_table(r, "raw_lb")
  lapply(split(lb$lbtstnam, lb$visnam), function(x) sort(unique(x)))
}
p <- list(n_participants = 15, n_sites = 2)

test_that("visit_labs says which tests a visit draws, and keeps their values", {
  some <- data.frame(lab_visit = c("Screening", "VISIT 2", "VISIT 2"), lab_n = c(1, 1, 24))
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

test_that("a test with no range has a record and no result", {
  labs <- rbind(ds_reference("lab_tests")[1, ], NA)
  labs[2, c("lb_test_n", "battrnam", "lbtstnam")] <- list(2L, "PANEL", "Odd marker")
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
  bad("^visit_labs names the lab test 99, which lab_tests does not have\\.$", lab_visit = "Screening", lab_n = 99)
  bad("^visit_labs lists lab tests at the visit Nowhere, which has no LB form", lab_visit = "Nowhere", lab_n = 1)
})

test_that("the lab catalogue agrees with lab_tests and can be used as lab_tests", {
  cat <- ds_reference("lab_catalog")
  tests <- cat[cat$cat_kind == "test", ]
  own <- ds_reference("lab_tests")
  same <- setdiff(names(own), c("lb_test_n", "lb_ratio_lo", "lb_ratio_hi"))
  expect_equal(tests$cat_n[1:30], own$lb_test_n)
  expect_equal(tests[1:30, same], own[same], ignore_attr = TRUE)
  # The parts of the leukocytes add up to less than the whole.
  expect_lt(sum(tests$lb_ratio_hi[tests$lb_from %in% 27]), 1)
  # Every name belongs to one row, and is written the way names are looked up.
  nm <- unlist(strsplit(cat$lab_names, "|", fixed = TRUE))
  expect_false(anyDuplicated(nm) > 0)
  expect_true(all(grepl("^[a-z0-9%+]+( [a-z0-9%+]+)*$", nm)))
  tests$lb_test_n <- tests$cat_n
  r <- ds_run(p, reference = list(lab_tests = tests[names(own)]))
  on.exit(ds_close(r))
  lb <- ds_table(r, "raw_lb")
  expect_setequal(lb$lbtstnam, tests$lbtstnam)
  i <- match(lb$lbtstnam, tests$lbtstnam)
  expect_true(all(lb$rptresn >= tests$lb_min[i] & lb$rptresn <= tests$lb_max[i]))
  w <- reshape(lb[lb$lbtstnam %in% c("Leukocytes", "Neutrophils", "Lymphocytes", "Monocytes", "Eosinophils", "Basophils"),
                  c("subjid", "visnam", "lbtstnam", "rptresn")],
               direction = "wide", idvar = c("subjid", "visnam"), timevar = "lbtstnam")
  parts <- rowSums(w[paste0("rptresn.", c("Neutrophils", "Lymphocytes", "Monocytes", "Eosinophils", "Basophils"))])
  expect_true(all(parts <= w$rptresn.Leukocytes + 1e-9))
})
