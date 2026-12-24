# Data changes (raw_datachg) and data queries (data_query, raw_query) under
# data_entry.

run <- ds_run()
subj <- ds_table(run, "raw_subj")
dataent <- ds_table(run, "raw_dataent")
datachg <- ds_table(run, "raw_datachg")
query <- ds_table(run, "raw_query")
log <- ds_event_log(run)
study_end <- as.Date("2024-12-31")

parent_of <- function(id) sub("/[^/]+$", "", id)

test_that("the default run makes sane data change and query counts", {
  # One change record per field of each entered form: AE forms have 6 fields,
  # forms not listed in form_fields have the 4 fields of form "*".
  ff <- ds_table(run, "form_fields")
  n_fields <- table(ff$field_form)
  per_form <- ifelse(dataent$form_domain %in% names(n_fields), n_fields[dataent$form_domain], n_fields[["*"]])
  expect_equal(nrow(datachg), sum(per_form))
  expect_equal(sum(datachg$form_domain == "AE"), 6 * sum(dataent$form_domain == "AE"))
  expect_gt(nrow(query), 0.10 * nrow(dataent))
  expect_lt(nrow(query), 0.50 * nrow(dataent))
  expect_true(all(datachg$n_changes %in% 0:3))
  expect_gt(mean(datachg$n_changes == 0), 0.6)
  expect_lt(mean(datachg$n_changes == 0), 0.8)
  expect_true(all(query$query_seq %in% 1:3))
  expect_equal(sum(log$event_type == "datachg"), nrow(datachg))
  expect_equal(sum(log$event_type == "query"), nrow(query))
})

test_that("data change and query keys are unique and every row is logged", {
  for (x in list(datachg, query)) {
    expect_equal(anyDuplicated(x$event_id), 0)
    expect_false(anyNA(x$event_id))
    expect_false(anyNA(x$entered_dt))
    expect_true(all(x$event_id %in% log$event_id))
    dt <- log$event_dt[match(x$event_id, log$event_id)]
    expect_true(all(x$entered_dt >= dt))
  }
  # One change row per form and field.
  expect_equal(anyDuplicated(paste(parent_of(datachg$event_id), datachg$field)), 0)
})

test_that("data changes and queries belong to entered forms; screen failures have screening forms only", {
  enrolled <- subj$subject_nsv[subj$enrollyn == "Y"]
  expect_true(all(datachg$subjectname %in% subj$subject_nsv))
  expect_true(all(query$subjectname %in% subj$subject_nsv))
  expect_true(all(datachg$visnam[!datachg$subjectname %in% enrolled] == "Screening"))
  expect_true(all(query$visnam[!query$subjectname %in% enrolled] == "Screening"))
  # A change row hangs under a form's entry and shares its dates.
  i <- match(parent_of(datachg$event_id), dataent$event_id)
  expect_false(anyNA(i))
  expect_equal(datachg$entered_dt, dataent$entered_dt[i])
  expect_equal(datachg$visit_date, dataent$visit_date[i])
  expect_equal(datachg$form_domain, dataent$form_domain[i])
  # The record the form holds is from the participant's time on study.
  end <- subj$end_dt[match(datachg$subjectname, subj$subject_nsv)]
  expect_true(all(datachg$visit_date <= end))
  # Changes stop at the study end: the last one falls on or before it. A form
  # entered after the study end gets no changes.
  last <- datachg$entered_dt + datachg$n_changes * datachg$chg_gap
  expect_true(all(last[datachg$n_changes > 0] <= study_end))
  expect_true(all(datachg$n_changes[datachg$entered_dt > study_end] == 0))
})

test_that("an adverse event form is filed under the latest visit on or before onset", {
  visit <- ds_table(run, "raw_visit")
  visit$visit_dt <- as.Date(visit$visit_dt)
  plan <- ds_table(run, "visit_plan")
  ae_forms <- dataent[dataent$form_domain == "AE", ]
  expect_gt(nrow(ae_forms), 0)
  expect_true(all(ae_forms$visnam %in% plan$visit_name))
  subjid <- sub("-XXXX$", "", ae_forms$subjectname)
  for (k in seq_len(nrow(ae_forms))) {
    v <- visit[visit$subjid == subjid[[k]] & visit$visit_dt <= ae_forms$visit_date[[k]], ]
    o <- order(v$visit_dt, match(v$instancename, plan$visit_name), decreasing = TRUE)
    expect_equal(ae_forms$visnam[[k]], v$instancename[o[1]], info = ae_forms$event_id[[k]])
  }
  # Its changes and queries carry the same visit.
  ch <- datachg[datachg$form_domain == "AE", ]
  expect_equal(ch$visnam, dataent$visnam[match(parent_of(ch$event_id), dataent$event_id)])
  aq <- query[query$form == "AE", ]
  expect_gt(nrow(aq), 0)
  de_id <- sub("(/query:1)+$", "", aq$event_id)
  expect_equal(aq$visnam, dataent$visnam[match(de_id, dataent$event_id)])
})

test_that("data entry and data change records carry their form's code from form_codes", {
  fc <- ds_table(run, "form_codes")
  expect_equal(anyDuplicated(fc$code_form), 0)
  # gsm.datasim's vocabulary: form1 to form8, every code used.
  expect_setequal(fc$gsm_form, paste0("form", 1:8))
  expect_true(all(datachg$form_domain %in% fc$code_form))
  expect_equal(datachg$form, fc$gsm_form[match(datachg$form_domain, fc$code_form)])
  expect_setequal(unique(datachg$form), paste0("form", 1:8))
  # Raw_DATAENT carries the same codes, and a change row its entry row's code.
  expect_true(all(dataent$form_domain %in% fc$code_form))
  expect_equal(dataent$form, fc$gsm_form[match(dataent$form_domain, fc$code_form)])
  expect_setequal(unique(dataent$form), paste0("form", 1:8))
  expect_equal(datachg$form, dataent$form[match(parent_of(datachg$event_id), dataent$event_id)])
  # Two forms share a code only when no visit collects both.
  vf <- ds_table(run, "visit_forms")
  vf$code <- fc$gsm_form[match(vf$form, fc$code_form)]
  expect_false(anyNA(vf$code))
  expect_equal(anyDuplicated(paste(vf$form_visit, vf$code)), 0)
})

test_that("query dates follow the entry and each other", {
  # The first query is raised after its form is entered, by the study end.
  first <- query[query$query_seq == 1, ]
  i <- match(parent_of(first$event_id), dataent$event_id)
  expect_false(anyNA(i))
  expect_true(all(first$created > dataent$entered_dt[i]))
  expect_true(all(first$created - dataent$entered_dt[i] <= 14))
  expect_true(all(query$created <= study_end))
  expect_true(all(query$answered_dt > query$created))
  expect_true(all(query$closed_dt >= query$answered_dt))
  expect_equal(query$queryage, as.integer(query$closed_dt - query$created))
  expect_true(all(query$querystatus == "Closed"))
  # A re-query is raised after the query before it is answered, and counts on.
  re <- query[query$query_seq > 1, ]
  expect_gt(nrow(re), 0)
  j <- match(parent_of(re$event_id), query$event_id)
  expect_false(anyNA(j))
  expect_equal(re$query_seq, query$query_seq[j] + 1L)
  expect_true(all(re$created > query$answered_dt[j]))
  expect_equal(re$form, query$form[j])
})

test_that("query status, age and changes are worked out for the snapshot date", {
  dates <- as.Date(c("2024-06-30", "2024-09-30", "2024-12-31"))
  prev <- NULL
  for (k in seq_along(dates)) {
    d <- dates[[k]]
    s <- ds_snapshot(run, d)
    q <- s$Raw_QUERY
    full <- query[match(q$event_id, query$event_id), ]
    expect_true(all(q$created <= d))
    expect_equal(q$querystatus, ifelse(full$closed_dt <= d, "Closed",
      ifelse(full$answered_dt <= d, "Answered", "Open")
    ))
    expect_equal(q$queryage, as.integer(pmin(d, full$closed_dt) - full$created))
    expect_true(all(q$queryage >= 0))
    # gsm.datasim's columns in its order; the dates behind status and age,
    # the form and the query count are internal.
    expect_equal(names(q), c(
      "studyid", "querystatus", "queryage", "created", "subjectname", "visnam",
      "event_id", "entered_dt"
    ))
    expect_false("chg_gap" %in% names(s$Raw_DATACHG))
    # gsm.datasim's columns in its order; the form itself and the gap between
    # changes are internal.
    expect_equal(names(s$Raw_DATACHG), c(
      "studyid", "n_changes", "visit_date", "form", "field", "subjectname", "visnam",
      "event_id", "entered_dt"
    ))
    # Raw_DATAENT likewise: gsm.datasim's columns in its order, the form
    # itself internal.
    expect_equal(names(s$Raw_DATAENT), c(
      "studyid", "data_entry_lag", "visit_date", "form", "subjectname", "visnam",
      "event_id", "entered_dt"
    ))
    ch <- s$Raw_DATACHG
    stored <- datachg$n_changes[match(ch$event_id, datachg$event_id)]
    expect_true(all(ch$n_changes >= 0 & ch$n_changes <= stored))
    if (!is.null(prev)) {
      m <- match(prev$event_id, ch$event_id)
      expect_false(anyNA(m))
      expect_true(all(ch$n_changes[m] >= prev$n_changes))
    }
    prev <- ch
  }
  # Some queries are still open or answered in the middle of the study.
  mid <- ds_snapshot(run, "2024-09-30")$Raw_QUERY
  expect_true(any(mid$querystatus != "Closed"))
})

ds_close(run)

# Fixtures -------------------------------------------------------------------

entry_events <- function(forms) {
  n <- length(forms)
  data.frame(
    event_id = paste0("p", seq_len(n), "/entry:", forms),
    study_id = "DS-X", subjid = sprintf("S%04d", seq_len(n)),
    visit_name = "Visit 1", form = forms,
    activity_dt = as.Date("2024-03-01"), event_dt = as.Date("2024-03-05"),
    study_end_dt = as.Date("2024-12-31")
  )
}

test_that("data_entry writes one change row per field, with a fallback for unknown forms", {
  r <- ds_run_workflow("data_entry", entry_events(c("VS", "MYFORM", "AE")), params = list(query_rate = 0))
  on.exit(ds_close(r))
  ch <- ds_table(r, "raw_datachg")
  by_form <- table(ch$form_domain)
  expect_equal(as.integer(by_form[c("AE", "MYFORM", "VS")]), c(6L, 4L, 5L))
  expect_setequal(ch$field[ch$form_domain == "MYFORM"], c("VISDAT", "RESULT1", "RESULT2", "COMMENT"))
  expect_setequal(ch$field[ch$form_domain == "VS"], c("VSDAT", "SYSBP", "DIABP", "PULSE", "TEMP"))
  # Listed forms carry their code; a form form_codes does not list keeps its name.
  expect_setequal(unique(ch$form), c("form8", "MYFORM", "form4"))
  expect_true(all(ch$entered_dt == as.Date("2024-03-05")))
  expect_true(all(ch$visit_date == as.Date("2024-03-01")))
  expect_setequal(ch$subjectname, c("S0001-XXXX", "S0002-XXXX", "S0003-XXXX"))
  de <- ds_table(r, "raw_dataent")
  expect_equal(nrow(de), 3)
  expect_setequal(de$form, c("form8", "MYFORM", "form4"))
  expect_setequal(de$form_domain, c("AE", "MYFORM", "VS"))
  # query_rate 0: no queries.
  expect_equal(nrow(ds_table(r, "raw_query")), 0)
})

test_that("data_entry raises a query for every form when query_rate is 1", {
  r <- ds_run_workflow("data_entry", entry_events(rep(c("MYFORM", "AE"), 50)), params = list(query_rate = 1))
  on.exit(ds_close(r))
  q <- ds_table(r, "raw_query")
  first <- q[q$query_seq == 1, ]
  expect_equal(nrow(first), 100)
  expect_true(all(first$created >= as.Date("2024-03-06") & first$created <= as.Date("2024-03-19")))
})

query_events <- function(n, end = as.Date("2030-12-31")) {
  data.frame(
    event_id = paste0("e", seq_len(n), "/query:1"),
    study_id = "DS-X", subjid = "S0001", visit_name = "Visit 1", form = "MYFORM",
    event_dt = as.Date("2024-03-10"), study_end_dt = end,
    query_n = 1L, answer_days = 5L, close_days = 2L
  )
}

chain_lengths <- function(r) {
  q <- ds_table(r, "raw_query")
  root <- sub("/query:1.*$", "", q$event_id)
  as.vector(tapply(q$query_seq, root, max))
}

test_that("data_query's re-query chain has the expected length distribution", {
  # query_rate 1: each answer is re-queried with chance 0.5, up to 3 queries,
  # so chains of 1, 2 and 3 queries come at about 50/25/25%.
  n <- 2000
  r <- ds_run_workflow("data_query", query_events(n), params = list(query_rate = 1), seed = 11)
  on.exit(ds_close(r))
  len <- chain_lengths(r)
  expect_equal(length(len), n)
  share <- as.vector(table(factor(len, levels = 1:3))) / n
  expect_true(all(abs(share - c(0.5, 0.25, 0.25)) < 0.04))
  # Ids nest one level per re-query.
  q <- ds_table(r, "raw_query")
  expect_equal(lengths(regmatches(q$event_id, gregexpr("/query:1", q$event_id))), q$query_seq)
  # The first query of each chain keeps the dates it was given.
  first <- q[q$query_seq == 1, ]
  expect_true(all(first$created == as.Date("2024-03-10")))
  expect_true(all(first$answered_dt == as.Date("2024-03-15")))
  expect_true(all(first$closed_dt == as.Date("2024-03-17")))
  # A re-query is raised 1 to 14 days after the query before it is answered.
  re <- q[q$query_seq == 2, ]
  expect_true(all(re$created >= as.Date("2024-03-16") & re$created <= as.Date("2024-03-29")))
})

test_that("the query counter, not max_depth, ends the chain", {
  # With query_rate 2 every answer is re-queried, so only the counter stops
  # the chain: every chain has exactly 3 queries. data_query runs at depths
  # 1, 2 and 3 and raw_query at 2, 3 and 4, so max_depth 4 is enough.
  r <- ds_run_workflow("data_query", query_events(50), params = list(query_rate = 2), max_depth = 4)
  on.exit(ds_close(r))
  expect_true(all(chain_lengths(r) == 3))
  expect_equal(nrow(ds_table(r, "raw_query")), 150)
})

test_that("no query is raised after the study end", {
  r <- ds_run_workflow("data_query", query_events(200, end = as.Date("2024-03-20")),
    params = list(query_rate = 2)
  )
  on.exit(ds_close(r))
  q <- ds_table(r, "raw_query")
  expect_true(all(q$created <= as.Date("2024-03-20")))
  expect_true(any(q$query_seq == 2))
  expect_true(any(chain_lengths(r) == 1))
})
