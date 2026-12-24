# Every parameter's limits: values outside them are refused, and at both ends
# of every range the study is still whole. The limits are declared in
# inst/workflows/study/study.yaml (min, max and ParamSums); the browser
# engine's half of the refusals is checked by tools/parity/parity.mjs.

wfs <- ds_workflows()
limits <- ds_params(wfs)
numeric_limits <- limits[limits$type %in% c("integer", "number"), ]

# A small study, so that every case is quick.
small <- list(n_participants = 20, n_sites = 3)

# What is wrong with a finished run: a line per broken rule, none when whole.
study_problems <- function(run) {
  out <- character()
  bad <- function(ok, what) if (!isTRUE(ok)) out <<- c(out, what)
  n <- function(sql) as.numeric(DBI::dbGetQuery(run$con, sql)[[1]])
  p <- run$params
  tables <- names(run$workflows$tables)
  columns <- function(t) DBI::dbListFields(run$con, t)

  bad(n("SELECT count(*) FROM raw_study") == 1, "not one study record")
  bad(n("SELECT count(*) FROM raw_site") == p$n_sites, "not every site has a record")
  bad(n("SELECT count(*) FROM raw_subj") == p$n_participants, "not every participant has a record")
  bad(n("SELECT count(*) FROM event_log WHERE event_dt IS NULL") == 0, "an event with no date")
  bad(n("SELECT count(*) FROM event_log e LEFT JOIN event_log p ON p.event_id = e.parent_id
         WHERE e.parent_id IS NOT NULL AND p.event_id IS NULL") == 0, "an event with no parent")
  for (t in tables) {
    bad(n(paste0("SELECT count(*) FROM ", t, " WHERE entered_dt IS NULL")) == 0, paste(t, "has a row never entered"))
    bad(n(paste0("SELECT count(*) FROM ", t, " t LEFT JOIN event_log e USING (event_id)
                  WHERE e.event_id IS NULL OR t.entered_dt < e.event_dt")) == 0,
        paste(t, "has a row before its event"))
    if ("subjid" %in% columns(t)) {
      bad(n(paste0("SELECT count(*) FROM ", t, " WHERE subjid IS NULL OR subjid NOT IN (SELECT subjid FROM raw_subj)")) == 0,
          paste(t, "has an orphan row"))
    }
    if ("invid" %in% columns(t)) {
      bad(n(paste0("SELECT count(*) FROM ", t, " WHERE invid IS NULL OR invid NOT IN (SELECT pi_number FROM raw_site)")) == 0,
          paste(t, "has a row of no site"))
    }
  }
  end <- "(SELECT CAST(start_dt + to_months(months) AS DATE) - 1 FROM params)"
  bad(n(paste0("SELECT count(*) FROM raw_site WHERE site_active_dt NOT BETWEEN (SELECT start_dt FROM params) AND ", end)) == 0,
      "a site opens outside the study")
  bad(n(paste0("SELECT count(*) FROM raw_enroll e JOIN raw_subj s USING (subjid)
                WHERE e.enroll_dt < CAST(s.mincreated_dts AS DATE) OR e.enroll_dt > ", end)) == 0,
      "an enrollment decision before screening or after the study")
  bad(n(paste0("SELECT count(*) FROM raw_subj
                WHERE firstdosedate < enrolldt OR firstdosedate > end_dt OR end_dt > ", end,
               " OR end_dt < CAST(mincreated_dts AS DATE)")) == 0, "a participant's dates out of order")
  bad(n(paste0("SELECT count(*) FROM raw_visit v JOIN raw_subj s USING (subjid)
                WHERE CAST(v.visit_dt AS DATE) NOT BETWEEN CAST(s.mincreated_dts AS DATE) AND s.end_dt")) == 0,
      "a visit outside the participant's time on study")
  bad(n("SELECT count(*) FROM raw_ae a JOIN raw_subj s USING (subjid)
         WHERE a.aest_dt < CAST(s.mincreated_dts AS DATE) OR a.aest_dt > s.end_dt
            OR ((a.aest_dt < s.enrolldt OR s.enrollyn <> 'Y') AND a.event_id NOT LIKE '%/screening_ae:%')
            OR (a.aest_dt >= coalesce(s.firstdosedate, s.enrolldt, s.end_dt) AND a.event_id LIKE '%/screening_ae:%')") == 0,
      "an adverse event outside the participant's time on study")
  # A snapshot of everything has every row; one on the first day works too.
  all_rows <- ds_snapshot(run, "2399-12-31")
  bad(sum(vapply(all_rows, nrow, 1L)) == sum(vapply(tables, function(t) n(paste("SELECT count(*) FROM", t)), 1)),
      "a snapshot loses rows")
  for (t in names(all_rows)) {
    x <- all_rows[[t]]
    if ("subjid" %in% names(x)) bad(all(x$subjid %in% all_rows$Raw_SUBJ$subjid), paste(t, "has an orphan row in a snapshot"))
  }
  ds_snapshot(run, p$start_dt)
  out
}

whole <- function(params, workflows = wfs) {
  run <- ds_run(utils::modifyList(small, params), seed = 3, workflows = workflows)
  on.exit(ds_close(run))
  study_problems(run)
}

# The value of a limit in its own type. The other of two parameters with a
# limit on their sum is 0 when one is at its maximum, and the longest
# enrollment goes with the longest study.
at_limit <- function(nm, which) {
  i <- match(nm, limits$name)
  v <- limits[[which]][[i]]
  p <- list(if (limits$type[[i]] == "date") v else as.numeric(v))
  names(p) <- nm
  if (which == "max" && nm == "death_rate") p$dropout_rate <- 0
  if (which == "max" && nm == "dropout_rate") p$death_rate <- 0
  if (which == "max" && nm == "enroll_months") p$months <- p$enroll_months
  p
}

test_that("every parameter but the texts has a minimum and a maximum", {
  expect_equal(is.na(limits$min) | is.na(limits$max), limits$type == "string")
})

test_that("every parameter and every table a caller may fill has its part of a study file", {
  declared <- wfs$workflows$study$meta$Params
  expect_true(all(vapply(declared, function(d) is.character(d$group), TRUE)))
  expect_true(all(nzchar(limits$description)))
  part <- function(group) limits$name[limits$group == group]
  expect_setequal(part("protocol"), c(
    "study_id", "study_title", "phase", "therapeutic_area", "indication", "product", "n_planned", "visit_gap_days"
  ))
  expect_setequal(part("findings"), c(
    "ie_violation_rate", "burden_missing_rate", "sdr_missing_rate", "site_status_missing_rate", "conmed_dup_rate"
  ))
  expect_setequal(limits$group, c("protocol", "conduct", "findings"))
  expect_identical(limits$values[limits$name == "study_end"], "months, last_visit")
  tables <- ds_params(wfs, tables = TRUE)
  expect_setequal(tables$name, names(ds_reference(workflows = wfs)))
  # What the protocol says, but for how the trial is assumed to go.
  expect_identical(tables$group, ifelse(tables$name %in% c("arm_effects", "scores", "site_traits"), "conduct", "protocol"))
  expect_true(all(nzchar(tables$description)))
  expect_match(tables$columns[tables$name == "visit_labs"], "lab_visit, lab_name")
})

test_that("every parameter, table and column of settings has a plain label, and a unit where one holds", {
  tables <- ds_params(wfs, tables = TRUE)
  expect_identical(names(limits), c("name", "group", "type", "default", "min", "max", "values", "description", "label", "unit"))
  expect_identical(names(tables), c("name", "group", "columns", "description", "label"))
  columns <- unlist(lapply(wfs$reference[tables$name], `[[`, "columns"), recursive = FALSE)
  in_columns <- function(key) vapply(columns, function(c) c[[key]] %||% NA_character_, "", USE.NAMES = FALSE)
  for (x in list(limits$label, tables$label, in_columns("label"))) {
    # Two to five words, the first with a capital, and no name of the code.
    expect_match(x, "^[A-Z][A-Za-z']*( [A-Za-z]+(-[a-z]+)?){1,4}$")
  }
  expect_false(anyDuplicated(c(limits$label, tables$label)) > 0)
  # A number has a unit, but for the chance of a query, which goes up to 2.
  expect_identical(limits$name[is.na(limits$unit)], limits$name[limits$type %in% c("string", "date") | limits$name == "query_rate"])
  share <- limits$type == "number" & limits$min == "0" & limits$max == "1" & limits$name != "pd_rate"
  expect_identical(limits$name[limits$unit %in% "share"], limits$name[share])
  expect_setequal(limits$unit, c(NA, "share", "participants", "sites", "months", "days", "per 30 days"))
  expect_setequal(in_columns("unit"), c(NA, "share", "times", "days", "visit gaps"))
})

test_that("a value just outside a limit is refused, with the limits in the message", {
  for (i in seq_len(nrow(numeric_limits))) {
    x <- numeric_limits[i, ]
    step <- if (x$type == "integer") 1 else 0.001
    msg <- paste0("Parameter ", x$name, " must be from ", x$min, " to ", x$max, ".")
    for (v in c(as.numeric(x$min) - step, as.numeric(x$max) + step)) {
      expect_error(ds_run(stats::setNames(list(v), x$name)), msg, fixed = TRUE)
    }
  }
  msg <- "Parameter start_dt must be from 1900-01-01 to 2100-12-31."
  expect_error(ds_run(list(start_dt = "1899-12-31")), msg, fixed = TRUE)
  expect_error(ds_run(list(start_dt = as.Date("2101-01-01"))), msg, fixed = TRUE)
  # The same check guards a single workflow run.
  expect_error(ds_run_workflow("raw_ae", data.frame(event_id = "a"), params = list(ae_rate = 4)),
               "Parameter ae_rate must be from 0 to 3.", fixed = TRUE)
})

test_that("death_rate and dropout_rate add up to at most 1", {
  msg <- "Parameters death_rate and dropout_rate must add up to at most 1."
  expect_error(ds_run(list(death_rate = 0.6, dropout_rate = 0.5)), msg, fixed = TRUE)
  # Counting the other one's default.
  expect_error(ds_run(list(death_rate = 0.9)), msg, fixed = TRUE)
  # Every pair of shares in hundredths that makes 1 is allowed, whatever the rounding.
  declared <- list(a = list(type = "number", default = 0), b = list(type = "number", default = 0))
  for (k in 0:100) {
    expect_length(resolve_params(list(a = k / 100, b = 1 - k / 100), declared, list(list(params = c("a", "b"), max = 1))), 2)
  }
})

test_that("without the limits, these values do break the study", {
  # So the check below can see the kinds of damage the limits prevent.
  open <- wfs
  open$workflows$study$meta$Params <- lapply(open$workflows$study$meta$Params, function(d) d[setdiff(names(d), c("min", "max"))])
  seen <- function(params, what) {
    expect_true(any(grepl(what, whole(params, open), fixed = TRUE)), info = paste(names(params), params))
  }
  seen(list(enroll_months = -1), "has an orphan row")
  seen(list(months = -1), "has an orphan row")
  seen(list(enroll_months = 0), "an enrollment decision before screening")
  seen(list(entry_lag_mean = -4), "has a row before its event")
  seen(list(n_sites = 0), "not every participant has a record")
})

test_that("the study is whole with each parameter at each of its limits", {
  # The two largest studies are too slow here: tools/param-limits-check.R runs them.
  slow <- c("n_participants max", "n_sites max")
  for (nm in limits$name[limits$type != "string"]) {
    for (which in c("min", "max")) {
      if (paste(nm, which) %in% slow) next
      expect_equal(whole(at_limit(nm, which)), character(), info = paste(nm, which))
    }
  }
})

test_that("the study is whole with many parameters at a limit together", {
  rates <- setdiff(numeric_limits$name[numeric_limits$type == "number"], c("death_rate", "dropout_rate", "entry_lag_mean"))
  all_at <- function(which) do.call(c, lapply(rates, at_limit, which = which))
  # Fates: nobody leaves, everybody dies, everybody leaves early, half and half.
  fates <- list(c(0, 0), c(1, 0), c(0, 1), c(0.5, 0.5))
  for (fate in fates) {
    f <- list(death_rate = fate[[1]], dropout_rate = fate[[2]])
    busy <- c(all_at("max"), f, list(screen_fail_rate = 0))
    # The shortest study with the longest gaps, lags and enrollment period,
    # and the other way round.
    short <- list(months = 1, visit_gap_days = 365, entry_lag_mean = 365)
    long <- list(months = 240, enroll_months = 1, visit_gap_days = 1, entry_lag_mean = 0)
    expect_equal(whole(utils::modifyList(busy, short)), character(), info = paste("short", fate[[1]], fate[[2]]))
    expect_equal(whole(utils::modifyList(busy, long)), character(), info = paste("long", fate[[1]], fate[[2]]))
  }
  expect_equal(whole(c(all_at("min"), list(death_rate = 0, dropout_rate = 0), short)), character(), info = "quiet")
  # The dates at both ends, in a leap February and at a month's end.
  for (d in c("1900-01-31", "2024-01-31", "2024-02-29")) {
    expect_equal(whole(list(start_dt = d, months = 1)), character(), info = d)
  }
  expect_equal(whole(list(start_dt = "2100-12-31", months = 240, enroll_months = 240)), character())
})

test_that("enrollment is no longer than the study", {
  p <- function(...) resolve_params(list(...), wfs$workflows$study$meta$Params)
  both <- "^Parameter enroll_months \\(9\\) must be at most months \\(8\\)\\.$"
  expect_error(p(months = 8, enroll_months = 9), both)
  expect_error(ds_run(list(months = 8, enroll_months = 9)), both)
  # A default is cut to the study; a value given never is, nor is it moved.
  expect_error(p(enroll_months = 13), "^Parameter enroll_months \\(13\\) must be at most months \\(12\\)\\.$")
  expect_identical(p(months = 3)$enroll_months, 3L)
  expect_identical(p(months = 9)$enroll_months, 6L)
  expect_identical(p(months = 8, enroll_months = 8)$enroll_months, 8L)
  # A study that runs to its last visit is as long as its enrollment needs.
  expect_identical(p(study_end = "last_visit", enroll_months = 20)$enroll_months, 20L)
})

test_that("study_end takes two values, and months goes with one of them", {
  expect_error(ds_run(list(study_end = "never")), "^Parameter study_end must be months or last_visit\\.$")
  expect_error(ds_run(list(outliers = "typical")), "^Parameter outliers must be none, few or many\\.$")
  expect_identical(vapply(list("a", c("a", "b"), c("a", "b", "c"), letters[1:4]), either, ""), c("a", "a or b", "a, b or c", "a, b, c or d"))
  expect_error(ds_run(list(months = 0)), "^Parameter months must be from 1 to 240\\.$")
  expect_error(ds_run(list(study_end = "last_visit", months = 9)),
               "^Parameter months is worked out when study_end is last_visit, so give one of the two, not both\\.$")
})
