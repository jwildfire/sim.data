# Sites made to differ (the reference table site_traits): each trait does what
# it says at its own site, and nothing at any other.

params <- list(n_participants = 200, n_sites = 10, pd_rate = 0.5)
study <- function(..., p = params) {
  tr <- data.frame(...)
  ds_run(p, seed = 1, reference = if (nrow(tr)) list(site_traits = tr) else list())
}
every_table <- function(run) {
  t <- names(run$workflows$tables)
  lapply(stats::setNames(t, t), function(x) ds_table(run, x))
}
site_of <- function(x) sub("^study(/site:([0-9]+))?.*", "\\2", x$event_id)
person <- function(x) sub("^(study/site:[0-9]+/participant:[0-9]+).*", "\\1", x$event_id)
at <- function(tables, t, site) tables[[t]][site_of(tables[[t]]) %in% site, ]

plain_run <- study()
plain <- every_table(plain_run)

# The tables of a study with traits, after checking that every row that is not
# of the sites named, nor of a participant who moved, is as in the plain study.
traited <- function(..., keep = FALSE) {
  tr <- data.frame(...)
  run <- study(...)
  if (!keep) on.exit(ds_close(run))
  now <- every_table(run)
  moved <- c(setdiff(plain$raw_subj$event_id, now$raw_subj$event_id), setdiff(now$raw_subj$event_id, plain$raw_subj$event_id))
  rest <- function(x) {
    x <- x[!site_of(x) %in% tr$trait_site & !person(x) %in% moved, ]
    rownames(x) <- NULL
    x
  }
  for (t in names(plain)) expect_identical(rest(now[[t]]), rest(plain[[t]]), info = paste(names(tr)[-1], t))
  if (keep) list(run = run, tables = now, moved = moved) else c(now, list(moved = moved))
}

test_that("a site as usual is no trait at all", {
  same <- traited(trait_site = 1:10, size = 1, ae_factor = 1, pd_factor = NA_real_, lab_factor = 1, lag_factor = 1)
  expect_identical(same[names(plain)], plain)
  # Nor is one size for all.
  expect_identical(traited(trait_site = 1:10, size = 3)[names(plain)], plain)
})

test_that("a site that writes down few events keeps the others as never entered", {
  x <- traited(trait_site = 2L, ae_factor = 0.3, keep = TRUE)
  on.exit(ds_close(x$run))
  was <- at(plain, "raw_ae", 2)
  now <- at(x$tables, "raw_ae", 2)
  missed <- is.na(now$entered_dt)
  # The same events happen; about three in ten are written down.
  expect_identical(now$event_id, was$event_id)
  expect_identical(now[!missed, ], was[!missed, ], ignore_attr = TRUE)
  expect_identical(now[missed, c("mdrpt_nsv", "aetoxgr", "aeser", "aest_dt", "aeen_dt")],
                   was[missed, c("mdrpt_nsv", "aetoxgr", "aeser", "aest_dt", "aeen_dt")], ignore_attr = TRUE)
  expect_true(all(is.na(now$mincreated_dts[missed])) && all(is.na(now$drv_sae_late_flag[missed])))
  expect_true(sum(missed) >= 0.5 * nrow(now) && sum(missed) < nrow(now))
  # What was never written down has no form, and its medications are missed too.
  forms <- at(x$tables, "raw_dataent", 2)
  forms <- forms$event_id[forms$form_domain == "AE"]
  expect_false(any(paste0(now$event_id[missed], "/entry:AE") %in% forms))
  expect_true(all(paste0(now$event_id[!missed], "/entry:AE") %in% forms))
  cm <- at(x$tables, "raw_conmeds", 2)
  expect_identical(is.na(cm$entered_dt), sub("/conmed:.*", "", cm$event_id) %in% now$event_id[missed])
  # Snapshots hold what was entered, and nothing about the site.
  s <- ds_snapshot(x$run, "2099-12-31")
  expect_false(any(now$event_id[missed] %in% s$Raw_AE$event_id))
  expect_equal(nrow(s$Raw_AE), nrow(x$tables$raw_ae) - sum(missed))
  expect_setequal(names(s), names(ds_snapshot(plain_run, "2099-12-31")))
})

test_that("end dates and disposition stay whole at a site that writes little down", {
  x <- traited(trait_site = 2L, ae_factor = 0.2, keep = TRUE)
  on.exit(ds_close(x$run))
  expect_true(anyNA(at(x$tables, "raw_ae", 2)$entered_dt))
  for (t in c("raw_subj", "raw_studcomp", "raw_sdrgcomp", "raw_death", "raw_consents")) {
    expect_identical(x$tables[[t]], plain[[t]], info = t)
    expect_false(anyNA(x$tables[[t]]$entered_dt), info = t)
  }
  expect_false(anyNA(x$tables$raw_studcomp$study_end_dt) || anyNA(x$tables$raw_sdrgcomp$treatment_end_dt))
  for (d in c("2024-06-30", "2024-12-31")) {
    now <- ds_snapshot(x$run, d)
    was <- ds_snapshot(plain_run, d)
    expect_identical(now$Raw_STUDCOMP, was$Raw_STUDCOMP, info = d)
    expect_identical(now$Raw_SDRGCOMP, was$Raw_SDRGCOMP, info = d)
    # The site's own words are those of the events it did write down.
    expect_identical(now$Raw_AE$aeterm, was$Raw_AE$aeterm[match(now$Raw_AE$event_id, was$Raw_AE$event_id)], info = d)
  }
})

test_that("second courses and copies of a medication are missed with their event", {
  p <- utils::modifyList(params, list(conmed_prob = 1, conmed_repeat_prob = 1, conmed_dup_rate = 1))
  r <- study(trait_site = 1:10, ae_factor = 0.4, p = p)
  on.exit(ds_close(r))
  ae <- ds_table(r, "raw_ae")
  cm <- ds_table(r, "raw_conmeds")
  expect_true(any(grepl("/repeat:1", cm$event_id)) && any(grepl("/dup:1", cm$event_id)))
  missed <- ae$event_id[is.na(ae$entered_dt)]
  expect_identical(is.na(cm$entered_dt), sub("/conmed:.*", "", cm$event_id) %in% missed)
  expect_true(any(is.na(cm$entered_dt)) && !all(is.na(cm$entered_dt)))
})

test_that("a death stays on record, with the event that caused it", {
  p <- list(n_participants = 60, n_sites = 2, death_rate = 0.8, dropout_rate = 0)
  r <- study(trait_site = 1:2, ae_factor = 0, p = p)
  on.exit(ds_close(r))
  ae <- ds_table(r, "raw_ae")
  fatal <- ae$aeout == "Fatal"
  expect_gt(sum(fatal), 0)
  expect_identical(is.na(ae$entered_dt), !fatal)
  expect_false(anyNA(ds_table(r, "raw_death")$entered_dt))
})

test_that("a factor above 1 adds events of their own", {
  x <- traited(trait_site = 2L, ae_factor = 2.5)
  was <- at(plain, "raw_ae", 2)
  now <- at(x, "raw_ae", 2)
  expect_true(all(was$event_id %in% now$event_id))
  expect_gt(nrow(now), 1.7 * nrow(was))
  expect_lt(nrow(now), 3.3 * nrow(was))
  s <- x$raw_subj[match(now$subjid, x$raw_subj$subjid), ]
  expect_true(all(now$aest_dt >= s$enrolldt & now$aest_dt <= s$end_dt))
  # A higher factor keeps the events of a lower one.
  expect_true(all(now$event_id %in% at(traited(trait_site = 2L, ae_factor = 4.2), "raw_ae", 2)$event_id))
})

test_that("extra deviations pass the cap of one a month, and stop on the last day", {
  p <- utils::modifyList(params, list(pd_rate = 1))
  r <- study(trait_site = 2L, pd_factor = 4, pd_last_day = 150L, p = p)
  b <- study(p = p)
  on.exit({
    ds_close(r)
    ds_close(b)
  })
  pd <- ds_table(r, "raw_pd")
  was <- ds_table(b, "raw_pd")
  last <- as.Date("2024-01-01") + 149
  more <- pd[!pd$event_id %in% was$event_id, ]
  expect_true(all(site_of(more) == "2") && all(grepl("/pd:[0-9]+$", more$event_id)))
  expect_true(all(as.Date(more$deviationdate) <= last))
  expect_true(any(as.Date(more$deviationdate) > last - 15))
  expect_identical(pd[pd$event_id %in% was$event_id, ], was, ignore_attr = TRUE)
  # pd_rate 1 fills every slot, so four times as many is three more passes over them.
  slots <- was[grepl("/pd:[0-9]+$", was$event_id) & site_of(was) == "2", ]
  early <- as.Date(slots$deviationdate) <= last
  expect_equal(nrow(more) / sum(early), 3, tolerance = 0.25)
  expect_true(all(more$entered_dt >= as.Date(more$deviationdate)))
  # Only those: deviations on eligibility and stratification stay as many.
  other <- function(x) sum(site_of(x) == "2" & !grepl("/pd:[0-9]+$", x$event_id))
  expect_gt(other(was), 0)
  expect_identical(other(pd), other(was))
})

test_that("a site can leave its deviations unwritten up to a day", {
  x <- traited(trait_site = 2L, pd_factor = 0, pd_last_day = 150L)
  pd <- at(x, "raw_pd", 2)
  was <- at(plain, "raw_pd", 2)
  expect_identical(pd$event_id, was$event_id)
  expect_identical(is.na(pd$entered_dt), as.Date(pd$deviationdate) <= as.Date("2024-01-01") + 149)
  expect_true(any(is.na(pd$entered_dt)) && !all(is.na(pd$entered_dt)))
})

test_that("a slow site enters everything later, and changes nothing else", {
  x <- traited(trait_site = 2L, lag_factor = 4)
  was <- at(plain, "raw_dataent", 2)
  now <- at(x, "raw_dataent", 2)
  forms <- function(d) d[d$form_domain != "AE", ]
  expect_identical(forms(now)[c("visit_date", "form", "subjectname")], forms(was)[c("visit_date", "form", "subjectname")])
  expect_true(all(forms(now)$data_entry_lag >= forms(was)$data_entry_lag))
  expect_gt(mean(now$data_entry_lag), 3 * mean(was$data_entry_lag))
  expect_identical(at(x, "raw_ae", 2)$aest_dt, at(plain, "raw_ae", 2)$aest_dt)
  # Deviations found late, those on eligibility and stratification, too.
  late <- function(d) {
    d <- d[grepl("/pd:(eligibility|stratification)$", d$event_id), ]
    as.integer(d$entered_dt - as.Date(d$deviationdate))
  }
  p <- utils::modifyList(params, list(ie_violation_rate = 1))
  r <- lapply(c(1, 2.5), function(f) study(trait_site = 1:10, lag_factor = f, p = p))
  on.exit(lapply(r, ds_close))
  lag <- lapply(r, function(x) late(ds_table(x, "raw_pd")))
  expect_gt(length(lag[[1]]), 50)
  expect_true(all(lag[[1]] >= 7 & lag[[1]] <= 60))
  expect_equal(lag[[2]], floor(lag[[1]] * 2.5 + 0.5))
})

high <- function(x) x$toxgrg_nsv %in% c("3", "4")
measured <- function(x) x[!x$toxgrg_nsv %in% "" & !x$lbtstnam %in% c("Neutrophils", "Lymphocytes"), ]

test_that("a site can have more high-grade labs", {
  x <- traited(trait_site = 2L, lab_factor = 12)
  was <- at(plain, "raw_lb", 2)
  now <- at(x, "raw_lb", 2)
  expect_identical(now$event_id, was$event_id)
  expect_equal(mean(high(measured(now))), 0.06, tolerance = 0.2)
  # What was high stays high, and no grade goes down.
  expect_true(all(high(now)[high(was) & !was$lbtstnam %in% c("Neutrophils", "Lymphocytes")]))
  expect_true(all(as.integer(measured(now)$toxgrg_nsv) >= as.integer(measured(was)$toxgrg_nsv)))
  none <- at(traited(trait_site = 2L, lab_factor = 0), "raw_lb", 2)
  expect_equal(sum(high(measured(none))), 0)
})

test_that("a size moves participants to or from that site only", {
  n_at <- function(x) as.integer(table(factor(site_of(x$raw_subj), 1:10)))
  was <- n_at(plain)
  big <- traited(trait_site = 2L, size = 4)
  # Every site but the grown one can only lose, and the total stays.
  expect_true(all(n_at(big)[-2] <= was[-2]))
  expect_equal(sum(n_at(big)), 200)
  expect_gt(n_at(big)[2], 200 * 4 / 13 - 25)
  expect_lt(n_at(big)[2], 200 * 4 / 13 + 25)
  small <- traited(trait_site = 2L, size = 0)
  expect_equal(n_at(small)[2], 0)
  expect_true(all(n_at(small)[-2] >= was[-2]))
  expect_equal(sum(n_at(small)), 200)
  # The subject numbers stay one run; who moved is a new person at the new site.
  expect_setequal(big$raw_subj$subjid, plain$raw_subj$subjid)
})

test_that("the shares of several sizes come out as asked", {
  p <- list(n_participants = 4000, n_sites = 6, screen_fail_rate = 1, months = 1, query_rate = 0)
  r <- study(trait_site = c(1L, 2L, 5L), size = c(3, 0.5, 2.5), p = p)
  on.exit(ds_close(r))
  n <- as.integer(table(factor(site_of(ds_table(r, "raw_subj")), 1:6)))
  expect_equal(sum(n), 4000)
  want <- 4000 * c(3, 0.5, 1, 1, 2.5, 1) / 9
  expect_true(all(abs(n - want) < 4 * sqrt(want)))
  profile <- ds_table(r, "site_profile")
  expect_equal(profile$share, c(3, 0.5, 1, 1, 2.5, 1) / 9, tolerance = 1e-9)
  expect_identical(max(profile$join_to), 1)
})

test_that("only some of the sites can run, and each keeps the participants who chose it", {
  # The same workflows, with a `study` that leaves sites out: the numbers of
  # those that run are not their places in site_profile.
  d <- file.path(tempfile("wf"))
  dir.create(d)
  file.copy(system.file("workflows", package = "sim.data"), d, recursive = TRUE)
  d <- file.path(d, "workflows")
  f <- file.path(d, "study", "study.yaml")
  lines <- readLines(f)
  at <- grep("^      repeat: ev.n_sites$", lines)
  expect_length(at, 1)
  writeLines(append(lines, "      where: ev.rep IN (2, 5, 6)", at), f)
  r <- ds_run(list(n_participants = 600, n_sites = 7), seed = 4, workflows = ds_workflows(d),
    reference = list(site_traits = data.frame(trait_site = c(2, 3, 5), size = c(4, 9, 0.2))))
  on.exit(ds_close(r))
  profile <- ds_table(r, "site_profile")
  expect_identical(sort(profile$site_num), c(2L, 5L, 6L))
  expect_identical(sort(profile$leave_chance > 0), c(FALSE, TRUE, TRUE))
  # Slot by slot in plain R, from the draws and from site_profile alone.
  draws <- DBI::dbGetQuery(r$con, paste(
    "SELECT i, u_int(id, 'site', 1, 7) AS home, u(id, 'leaves_site') AS leaves, u(id, 'new_site') AS new_site",
    "FROM (SELECT i, 'participant:' || i AS id FROM range(1, 601) t(i)) ORDER BY i"
  ))
  want <- vapply(seq_len(nrow(draws)), function(k) {
    x <- draws[k, ]
    h <- profile[profile$site_num == x$home, ]
    if (nrow(h) && x$leaves < h$leave_chance) {
      profile$site_num[x$new_site >= profile$join_from & x$new_site < profile$join_to]
    } else if (nrow(h)) h$site_num else NA_integer_
  }, 1L)
  subj <- ds_table(r, "raw_subj")
  got <- rep(NA_integer_, 600)
  got[as.integer(sub(".*/participant:", "", subj$event_id))] <- as.integer(site_of(subj))
  expect_identical(got, want)
  expect_gt(sum(want != draws$home, na.rm = TRUE), 30)
})

test_that("many participants at many sites fit in 2 GB", {
  # Every pair of the two is weighed, which must not hold them all in memory.
  con <- test_con()
  spill <- tempfile("spill")
  on.exit({
    DBI::dbDisconnect(con, shutdown = TRUE)
    unlink(spill, recursive = TRUE)
  })
  for (set in c("memory_limit = '2GB'", paste0("temp_directory = '", spill, "'"), "max_temp_directory_size = '1GB'")) {
    DBI::dbExecute(con, paste("SET", set))
  }
  r <- ds_run(list(n_participants = 5000, n_sites = 1000, screen_fail_rate = 1, months = 1, query_rate = 0), seed = 3, con = con)
  expect_equal(nrow(ds_table(r, "raw_subj")), 5000)
})

test_that("the run says which sites were made to differ, and how", {
  r <- study(trait_site = c(3L, 7L), ae_factor = c(0.5, NA), pd_factor = c(NA, 2), pd_last_day = c(NA, 90L))
  on.exit(ds_close(r))
  x <- ds_table(r, "site_profile")
  x <- x[order(x$site_num), ]
  expect_identical(x$invid, ds_table(r, "raw_site")$pi_number[order(as.integer(site_of(ds_table(r, "raw_site"))))])
  expect_identical(x$site_num[x$made_to_differ], c(3L, 7L))
  expect_identical(x$ae_factor[c(3, 7)], c(0.5, 1))
  expect_identical(x$pd_factor[c(3, 7)], c(1, 2))
  expect_identical(x$pd_last_day[c(3, 7)], c(NA, 90L))
  expect_false("entered_dt" %in% names(x))
  expect_false(any(ds_table(plain_run, "site_profile")$made_to_differ))
  expect_false(any(grepl("profile", names(ds_snapshot(r, "2024-12-31")), ignore.case = TRUE)))
})

test_that("rows that cannot be used stop the run with one sentence", {
  no <- function(..., msg) expect_error(study(...), msg)
  no(trait_site = 11L, msg = "^site_traits has a row for site 11, but the sites are numbered 1 to 10\\.$")
  no(trait_site = NA_integer_, size = 2, msg = "^site_traits has a row for site \\(none\\), but")
  no(trait_site = c(3L, 3L), msg = "^site_traits has more than one row for site 3\\.$")
  no(trait_site = 3L, ae_factor = -0.1, msg = "^In site_traits, ae_factor of site 3 must be from 0 to 10\\.$")
  no(trait_site = 3L, pd_factor = 11, msg = "^In site_traits, pd_factor of site 3 must be from 0 to 10\\.$")
  no(trait_site = 3L, lab_factor = 101, msg = "^In site_traits, lab_factor of site 3 must be from 0 to 100\\.$")
  no(trait_site = 3L, lag_factor = 11, msg = "^In site_traits, lag_factor of site 3 must be from 0 to 10\\.$")
  no(trait_site = 3L, size = 101, msg = "^In site_traits, size of site 3 must be from 0 to 100\\.$")
  no(trait_site = 3L, pd_factor = 2, pd_last_day = 0L, msg = "^In site_traits, pd_last_day of site 3 must be from 1 to 36500\\.$")
  no(trait_site = 3L, pd_factor = 2, pd_last_day = 2147483647L, msg = "^In site_traits, pd_last_day of site 3 must be from 1 to 36500\\.$")
  no(trait_site = 3L, pd_last_day = 9L, msg = "needs a pd_factor to end\\.$")
  no(trait_site = 1:10, size = 0, msg = "every site has size 0")
  no(trait_site = 3L, factor = 2, msg = "^Reference table site_traits has no column named factor\\.$")
  no(trait_site = 3L, size = "2", msg = "^Reference table site_traits, row 1: size must be a number\\.$")
})

test_that("a run-only table is a leaf's own table with no gsm name", {
  d <- file.path(tempfile("wf"))
  dir.create(d)
  file.copy(system.file("workflows", package = "sim.data"), d, recursive = TRUE)
  d <- file.path(d, "workflows")
  f <- file.path(d, "leaf", "site_profile.yaml")
  writeLines(sub("  run_only: true", "  run_only: true\n  gsm: Raw_PROFILE", readLines(f)), f)
  expect_error(ds_workflows(d), "site_profile: run_only can only be true, for a table with no gsm name")
})

ds_close(plain_run)
