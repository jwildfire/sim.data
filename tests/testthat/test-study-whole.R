# Checks across every domain of a whole study: the rules no single domain's
# tests can see. They run on the default study and two others: seed 4 with
# the defaults (it has deaths), and a larger, shorter study (seed 3) whose
# participants are still on study at its end.

whole_cases <- list(
  default = list(params = list(), seed = 1),
  seed4 = list(params = list(), seed = 4),
  short = list(params = list(n_participants = 200, n_sites = 8, months = 9, enroll_months = 5), seed = 3)
)

# The column that names the participant in each table, and whether it holds
# subjid or subject_nsv.
subject_col <- list(
  raw_ae = "subjid", raw_anticancer = "subjid", raw_baseline = "subjid",
  raw_conmeds = "subjid", raw_consents = "subjid", raw_death = "subjid",
  raw_enroll = "subjid", raw_ie = "subjid", raw_lb = "subjid",
  raw_overallresponse = "subjid", raw_pd = "subjectenrollmentnumber",
  raw_pk = "subjid", raw_randomization = "subjid", raw_sdrgcomp = "subjid",
  raw_studcomp = "subjid", raw_subj = "subjid", raw_visit = "subjid",
  raw_vs = "subjid", raw_dataent = "subjectname", raw_datachg = "subjectname",
  raw_query = "subjectname"
)

# The date of what each row records. It falls inside the participant's time
# in the study: on or before their last day.
activity_col <- list(
  raw_ae = "aest_dt", raw_anticancer = "cmst_dt", raw_baseline = "scan_dt",
  raw_conmeds = "cmst_dt", raw_consents = "cons_dt", raw_death = "death_dt",
  raw_enroll = "enroll_dt", raw_lb = "lb_dt", raw_overallresponse = "rs_dt",
  raw_pd = "deviationdate", raw_pk = "pkdat", raw_randomization = "rgmn_dt",
  raw_sdrgcomp = "treatment_end_dt", raw_studcomp = "study_end_dt", raw_visit = "visit_dt",
  raw_vs = "vs_dt", raw_dataent = "visit_date", raw_datachg = "visit_date"
)

# Tables whose events are data entry, not the activity itself: their event
# date is an entry date, which may come after the participant's last day.
entry_tables <- c("raw_dataent", "raw_datachg", "raw_query")

# Tables that only enrolled participants have rows in.
post_enrollment <- c(
  "raw_ae", "raw_anticancer", "raw_conmeds", "raw_consents", "raw_death",
  "raw_lb", "raw_overallresponse", "raw_pd", "raw_pk", "raw_randomization",
  "raw_sdrgcomp", "raw_studcomp", "raw_visit", "raw_vs", "raw_dataent",
  "raw_datachg", "raw_query"
)

whole_run <- function(case, con = NULL) {
  r <- ds_run(case$params, seed = case$seed, con = con)
  tabs <- c(names(r$workflows$tables), "event_log")
  out <- lapply(setNames(tabs, tabs), function(t) ds_table(r, t))
  p <- ds_table(r, "params")
  start <- as.Date(p$start_dt)
  out$.start <- start
  out$.end <- as.Date(seq(start, by = paste(p$months, "months"), length.out = 2)[2]) - 1
  out$.max_depth <- max(ds_trace(r)$depth)
  out$.run <- r
  out
}

whole <- lapply(whole_cases, whole_run)

subjid_of <- function(w, t) {
  x <- w[[t]][[subject_col[[t]]]]
  if (subject_col[[t]] == "subjectname") {
    x <- w$raw_subj$subjid[match(x, w$raw_subj$subject_nsv)]
  }
  x
}

raw_tables <- names(subject_col)

# A date column as a Date: a timestamp's day, or a text date YYYY-MM-DD (as
# gsm.datasim writes some dates, Raw_PK pkdat). Other columns as they are.
as_date_col <- function(v) {
  if (inherits(v, "POSIXct")) return(as.Date(v))
  if (is.character(v) && any(!is.na(v)) &&
      all(is.na(v) | grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v))) {
    return(as.Date(v, format = "%Y-%m-%d"))
  }
  v
}

test_that("every table names known participants and sites", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    for (t in raw_tables) {
      id <- subjid_of(w, t)
      expect_true(all(!is.na(id) & id %in% w$raw_subj$subjid), info = paste(nm, t))
      if ("invid" %in% names(w[[t]])) {
        expect_true(all(w[[t]]$invid %in% w$raw_site$pi_number), info = paste(nm, t))
      }
    }
    expect_equal(anyDuplicated(w$raw_subj$subjid), 0)
  }
})

test_that("every row is an event in the log, and every event's parent is too", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    log <- w$event_log
    expect_equal(anyDuplicated(log$event_id), 0, info = nm)
    expect_true(all(is.na(log$parent_id) == (log$event_id == "study")), info = nm)
    expect_true(all(log$parent_id[!is.na(log$parent_id)] %in% log$event_id), info = nm)
    for (t in c(raw_tables, "raw_site", "raw_burden", "raw_sdrworkload", "raw_study")) {
      x <- w[[t]]
      expect_false(anyNA(x$event_id), info = paste(nm, t))
      expect_true(all(x$event_id %in% log$event_id), info = paste(nm, t))
    }
  }
})

test_that("rows are entered on or after their event, and none is dated before the study", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    log <- w$event_log
    for (t in c(raw_tables, "raw_site", "raw_burden", "raw_sdrworkload", "raw_study")) {
      x <- w[[t]]
      dt <- log$event_dt[match(x$event_id, log$event_id)]
      expect_false(anyNA(x$entered_dt), info = paste(nm, t))
      expect_true(all(x$entered_dt >= dt), info = paste(nm, t))
      expect_true(all(dt >= w$.start), info = paste(nm, t))
      for (col in names(x)) {
        v <- as_date_col(x[[col]])
        if (!inherits(v, "Date")) next
        expect_true(all(v[!is.na(v)] >= w$.start), info = paste(nm, t, col))
      }
    }
    # Every event happens by the study end; only entries may come later.
    other <- !log$event_type %in% c("entry", "datachg", "query")
    expect_true(all(log$event_dt[other] <= w$.end), info = nm)
  }
})

test_that("nothing happens after a participant's last day", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    log <- w$event_log
    subj <- w$raw_subj
    expect_true(all(subj$end_dt <= w$.end), info = nm)
    for (t in raw_tables) {
      x <- w[[t]]
      end <- subj$end_dt[match(subjid_of(w, t), subj$subjid)]
      col <- activity_col[[t]]
      if (!is.null(col)) {
        v <- as_date_col(x[[col]])
        expect_true(inherits(v, "Date"), info = paste(nm, t, col))
        expect_true(all(v <= end), info = paste(nm, t, col))
      }
      if (!t %in% entry_tables) {
        dt <- log$event_dt[match(x$event_id, log$event_id)]
        expect_true(all(dt <= end), info = paste(nm, t, "event date"))
      }
    }
  }
})

# The Screening visit is part of screening: its rows (the visit, vital
# signs, labs and the screening forms with their changes and queries) are
# the only rows of these tables a screen failure has.
screening_visit_tables <- c("raw_visit", "raw_vs", "raw_lb", "raw_dataent", "raw_datachg", "raw_query")
visit_name_col <- list(
  raw_visit = "foldername", raw_vs = "foldername", raw_lb = "visnam",
  raw_dataent = "visnam", raw_datachg = "visnam", raw_query = "visnam"
)

test_that("screen failures have nothing after the enrollment decision", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    failed <- w$raw_subj$subjid[w$raw_subj$enrollyn == "N"]
    expect_gt(length(failed), 0)
    for (t in post_enrollment) {
      theirs <- subjid_of(w, t) %in% failed
      if (t %in% screening_visit_tables) {
        expect_true(all(w[[t]][[visit_name_col[[t]]]][theirs] == "Screening"), info = paste(nm, t))
      } else {
        expect_false(any(theirs), info = paste(nm, t))
      }
    }
    # Every one of them has the Screening visit.
    expect_true(all(failed %in% w$raw_visit$subjid[w$raw_visit$foldername == "Screening"]), info = nm)
    # They are screened: eligibility results and the enrollment record.
    expect_true(all(failed %in% w$raw_ie$subjid), info = nm)
    expect_true(all(failed %in% w$raw_enroll$subjid), info = nm)
  }
})

test_that("visit forms are entered, changed and queried like the adverse event form", {
  for (nm in names(whole)) {
    w <- whole[[nm]]
    de <- w$raw_dataent
    visit_forms <- setdiff(unique(de$form_domain), "AE")
    expect_true(all(c("VISIT", "VS", "LB") %in% visit_forms), info = nm)
    # Every entered form, visit form or not, has its data change rows.
    parent <- sub("/[^/]+$", "", w$raw_datachg$event_id)
    expect_true(all(de$event_id %in% parent), info = nm)
    expect_true(any(w$raw_datachg$form_domain %in% visit_forms), info = nm)
    expect_true(any(w$raw_query$form %in% visit_forms), info = nm)
    expect_true(any(w$raw_query$form == "AE"), info = nm)
    # Each visit record has its VISIT form, entered the same day as the row.
    key_de <- paste(de$subjectname, de$visnam, de$form_domain, de$entered_dt)
    v <- w$raw_visit
    nsv <- w$raw_subj$subject_nsv[match(v$subjid, w$raw_subj$subjid)]
    expect_true(all(paste(nsv, v$foldername, "VISIT", v$entered_dt) %in% key_de), info = nm)
    vs <- w$raw_vs
    nsv <- w$raw_subj$subject_nsv[match(vs$subjid, w$raw_subj$subjid)]
    expect_true(all(paste(nsv, vs$foldername, "VS", vs$entered_dt) %in% key_de), info = nm)
  }
})

test_that("a death is recorded the same way in every table", {
  n_deaths <- 0
  for (nm in names(whole)) {
    w <- whole[[nm]]
    d <- w$raw_death
    n_deaths <- n_deaths + nrow(d)
    sc <- w$raw_studcomp
    expect_setequal(d$subjid, sc$subjid[sc$compreas == "Death"])
    expect_equal(anyDuplicated(d$subjid), 0)
    i <- match(d$subjid, sc$subjid)
    expect_true(all(sc$compyn[i] == "N"), info = nm)
    expect_equal(d$death_dt, sc$study_end_dt[i], info = nm)
    expect_equal(d$death_dt, w$raw_subj$end_dt[match(d$subjid, w$raw_subj$subjid)], info = nm)
    # A participant who died on treatment ended treatment for the same
    # reason that day; one who died in follow-up had completed treatment
    # at an earlier End of Treatment visit.
    sd <- w$raw_sdrgcomp
    j <- match(d$subjid, sd$subjid)
    on_tx <- !is.na(j) & sd$sdrgyn[j] == "N"
    expect_true(all(sd$sdrgreas[j][on_tx] == "Death"), info = nm)
    expect_equal(sd$treatment_end_dt[j][on_tx], d$death_dt[on_tx], info = nm)
    done <- !is.na(j) & sd$sdrgyn[j] == "Y"
    expect_true(all(sd$treatment_end_dt[j][done] < d$death_dt[done]), info = nm)
    expect_true(all(sd$subjid[sd$sdrgreas %in% "Death"] %in% d$subjid))
    # No one withdraws consent after dying, and consent rows match the reason.
    expect_setequal(w$raw_consents$subjid, sc$subjid[sc$compreas == "Withdrew Consent"])
  }
  expect_gt(n_deaths, 0)
})

test_that("the deepest Call chain stays under max_depth", {
  for (nm in names(whole)) {
    expect_lte(whole[[nm]]$.max_depth, 11, label = nm)
  }
})

test_that("an earlier snapshot is part of a later one, and the study-end snapshot is complete", {
  for (nm in c("default", "short")) {
    w <- whole[[nm]]
    r <- w$.run
    dates <- c(w$.start + 60, w$.start + 150, w$.end - 30, w$.end)
    snaps <- lapply(dates, function(d) ds_snapshot(r, d))
    for (k in seq_along(snaps)[-1]) {
      for (dom in names(snaps[[k]])) {
        early <- snaps[[k - 1]][[dom]]$event_id
        late <- snaps[[k]][[dom]]$event_id
        expect_true(all(early %in% late), info = paste(nm, dom, dates[[k]]))
        expect_equal(anyDuplicated(late), 0, info = paste(nm, dom))
      }
    }
    at_end <- snaps[[length(snaps)]]
    for (t in c(raw_tables, "raw_site", "raw_burden", "raw_sdrworkload", "raw_study")) {
      dom <- r$workflows$tables[[t]]$gsm
      x <- w[[t]]
      expect_setequal(at_end[[dom]]$event_id, x$event_id[x$entered_dt <= w$.end])
    }
    # By the study end every enrolled participant who left has completion rows.
    left <- w$raw_subj$subjid[w$raw_subj$enrollyn == "Y" & w$raw_subj$end_dt < w$.end]
    sc <- at_end$Raw_STUDCOMP
    entered <- sc$subjid
    late <- w$raw_studcomp$subjid[w$raw_studcomp$entered_dt > w$.end]
    expect_true(all(left %in% c(entered, late)), info = nm)
  }
})

test_that("the same seed gives the same tables, in order, on 1 or 4 threads", {
  case <- whole_cases$short
  dump <- function(con) {
    w <- whole_run(case, con)
    ds_close(w$.run)
    w[!startsWith(names(w), ".")]
  }
  a <- dump(test_con(threads = 1))
  b <- dump(test_con(threads = 4))
  ref <- whole$short[!startsWith(names(whole$short), ".")]
  for (t in names(ref)) {
    expect_identical(a[[t]], b[[t]], info = t)
    expect_identical(a[[t]], ref[[t]], info = t)
  }
})

for (w in whole) ds_close(w$.run)
