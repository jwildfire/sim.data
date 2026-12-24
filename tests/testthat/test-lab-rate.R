# The study-wide share of high-grade labs, lab_high_grade_rate.

p <- list(n_participants = 80, n_sites = 4, screen_fail_rate = 0, query_rate = 0)
labs <- function(...) {
  r <- ds_run(utils::modifyList(p, list(...)), seed = 5)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_lb")
  x[x$toxgrg_nsv != "" & !x$lbtstnam %in% c("Neutrophils", "Lymphocytes"), ]
}
share <- function(x, g) mean(x$toxgrg_nsv %in% g)

test_that("the default is the rate given out loud, and it is what the results have", {
  a <- labs()
  expect_identical(labs(lab_high_grade_rate = 0.005), a)
  expect_equal(share(a, c("3", "4")), 0.005, tolerance = 0.35)
})

test_that("a rate gives that share of grade 3 and 4, and leaves grades 1 and 2 theirs", {
  a <- labs()
  x <- labs(lab_high_grade_rate = 0.05)
  expect_identical(x$event_id, a$event_id)
  expect_equal(share(x, "3"), 0.04, tolerance = 0.12)
  expect_equal(share(x, "4"), 0.01, tolerance = 0.25)
  expect_equal(share(x, "2"), 0.01, tolerance = 0.25)
  expect_equal(share(x, "1"), 0.025, tolerance = 0.15)
  # Every graded result lies outside its normal range, and the others inside.
  out <- x$rptresn < x$lbnrlo | x$rptresn > x$lbnrhi
  expect_identical(out, x$toxgrg_nsv != "0")
  # Results the rate does not reach are as they were.
  same <- x$toxgrg_nsv == "0"
  expect_identical(x[same, ], a[same, ])
})

test_that("the ends of the range mean none and all", {
  expect_equal(share(labs(lab_high_grade_rate = 0), c("3", "4")), 0)
  expect_equal(share(labs(lab_high_grade_rate = 1), c("3", "4")), 1)
})
