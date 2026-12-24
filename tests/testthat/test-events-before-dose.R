# Adverse events between screening and first dose (ae_screen_rate).

p <- list(n_participants = 200, n_sites = 5, screen_fail_rate = 0.3, dropout_rate = 0.3)
r <- ds_run(utils::modifyList(p, list(ae_screen_rate = 2)), seed = 4)
plain <- ds_run(p, seed = 4)
ae <- ds_table(r, "raw_ae")
s <- ds_table(r, "raw_subj")
before <- ae[grepl("/screening_ae:", ae$event_id), ]
who <- s[match(before$subjid, s$subjid), ]
screened <- as.Date(s$mincreated_dts)
until <- pmin(s$firstdosedate, s$enrolldt, s$end_dt, na.rm = TRUE)
until[!is.na(s$firstdosedate)] <- s$firstdosedate[!is.na(s$firstdosedate)]

test_that("the default has none, and the others stay as they are", {
  expect_false(any(grepl("/screening_ae:", ds_event_log(plain)$event_id)))
  was <- ds_table(plain, "raw_ae")
  expect_identical(ae[!grepl("/screening_ae:", ae$event_id), ], was, ignore_attr = TRUE)
  for (t in c("raw_lb", "raw_visit", "raw_pd", "raw_studcomp", "raw_enroll")) {
    expect_identical(ds_table(r, t), ds_table(plain, t), info = t)
  }
})

test_that("they come after screening and before first dose, or before the participant leaves", {
  expect_true(all(before$aest_dt >= as.Date(who$mincreated_dts)))
  end <- until[match(before$subjid, s$subjid)]
  expect_true(all(before$aest_dt < end))
  # Screen failures have some, and none on or after the day they leave.
  failed <- who$enrollyn == "N"
  expect_true(any(failed) && any(!failed & is.na(who$firstdosedate)) && any(!is.na(who$firstdosedate)))
  expect_true(all(before$aest_dt[failed] < who$end_dt[failed]))
  expect_true(all(before$aeen_dt <= who$end_dt))
})

test_that("ae_screen_rate is the expected number per 30 days", {
  want <- 2 * sum(as.integer(until - screened)) / 30
  expect_true(abs(nrow(before) - want) < 3.5 * sqrt(want))
})

test_that("they are mild, sometimes serious, and never related to study drug", {
  expect_true(all(before$aerel == "N") && all(before$aereldrv == "No"))
  expect_true(mean(before$aeser == "Y") > 0.03 && mean(before$aeser == "Y") < 0.2)
  expect_gt(mean(before$aetoxgr <= 2), 0.78)
  expect_false(any(before$aetoxgr == 5))
  terms <- ds_table(r, "ae_terms")
  expect_true(all(before$mdrpt_nsv %in% terms$term[!is.na(terms$screen_n)]))
  expect_setequal(ds_table(plain, "raw_ae")$mdrpt_nsv,
                  terms$term[!is.na(terms$study_n) | terms$term %in% ds_table(plain, "raw_ae")$mdrpt_nsv[ds_table(plain, "raw_ae")$aetoxgr == 5]])
})

test_that("their forms are filed under a visit that has taken place", {
  de <- ds_table(r, "raw_dataent")
  de <- de[grepl("/screening_ae:[0-9]+/entry:AE$", de$event_id), ]
  expect_equal(nrow(de), nrow(before))
  expect_true(all(de$visnam == "Screening"))
})

test_that("a site's ae_factor holds for them too", {
  p <- list(n_participants = 200, n_sites = 4, ae_screen_rate = 1)
  a <- ds_run(p, seed = 4)
  b <- ds_run(p, seed = 4, reference = list(site_traits = data.frame(trait_site = 1:2, ae_factor = c(5, 0.3))))
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  rows <- function(r, site) {
    x <- ds_table(r, "raw_ae")
    x <- x[grepl(paste0("^study/site:", site, "/.*/screening_ae:"), x$event_id), ]
    rownames(x) <- NULL
    x
  }
  # Five times as many, none lost; the same ones with some not written down; no change.
  expect_true(all(rows(a, 1)$event_id %in% rows(b, 1)$event_id))
  expect_equal(nrow(rows(b, 1)) / nrow(rows(a, 1)), 5, tolerance = 0.3)
  expect_false(anyNA(rows(b, 1)$entered_dt))
  expect_identical(rows(b, 2)$event_id, rows(a, 2)$event_id)
  expect_true(anyNA(rows(b, 2)$entered_dt) && !all(is.na(rows(b, 2)$entered_dt)))
  for (s in 3:4) expect_identical(rows(b, s), rows(a, s))
})

ds_close(r)
ds_close(plain)
