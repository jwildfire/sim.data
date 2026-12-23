# Concomitant medications: the medications of one adverse event are different
# ones, apart from a repeat course (conmed_repeat_prob) and records entered
# twice (conmed_dup_rate). An id tells what a record is: <event>/conmed:1 or
# conmed:2, then /repeat:1 for a repeat course, then /dup:1 for a copy.

# Every column a copy shares with its original.
shown <- c("studyid", "subjid", "cmtrt", "cmindc", "cmst_dt", "cmen_dt")

conmeds <- function(x) {
  x$is_copy <- grepl("/dup:1$", x$event_id)
  x$of <- sub("/dup:1$", "", x$event_id)
  x$is_repeat <- grepl("/repeat:1$", x$of)
  x$first <- sub("/repeat:1$", "", x$of)
  x$ae <- sub("/conmed:[12]$", "", x$first)
  x
}

# One study: its medications, participants, events and settings.
study <- function(params, seed = 1) {
  run <- ds_run(params, seed = seed)
  on.exit(ds_close(run))
  list(cm = conmeds(ds_table(run, "raw_conmeds")), subj = ds_table(run, "raw_subj"),
       log = ds_event_log(run), ae = ds_table(run, "raw_ae"),
       died = ds_table(run, "raw_death")$subjid,
       left = subset(ds_table(run, "raw_studcomp"), compreas %in% c("Withdrew Consent", "Lost to Follow-Up"))$subjid)
}

exact_copies <- function(x) sum(duplicated(x[shown]))

# A large study with every event treated and leaving and dying common.
big <- list(n_participants = 600, n_sites = 20, ae_rate = 2, conmed_prob = 1, death_rate = 0.2, dropout_rate = 0.3)

test_that("the medications given for one adverse event are different ones", {
  drawn <- list()
  for (seed in 1:3) {
    run <- ds_run(list(n_participants = 150, n_sites = 5, ae_rate = 2, conmed_prob = 1), seed = seed)
    cm <- conmeds(ds_table(run, "raw_conmeds"))
    # What each event drew: how many, and which of the term's two each time.
    draws <- DBI::dbGetQuery(run$con, "
      SELECT a.event_id AS ae, t.cm1, t.cm2, u_int(a.event_id, 'n_conmed', 1, 3) AS n,
             u(a.event_id || '/conmed:1', 'cmtrt') < 0.5 AS d1,
             u(a.event_id || '/conmed:2', 'cmtrt') < 0.5 AS d2,
             u(a.event_id || '/conmed:3', 'cmtrt') < 0.5 AS d3
      FROM raw_ae a JOIN ae_terms t ON t.term = a.mdrpt_nsv WHERE t.fatal_n IS NULL")
    ds_close(run)
    # A repeat course is the same medication as the first; no copies by default.
    expect_false(any(cm$is_copy))
    rp <- cm[cm$is_repeat, ]
    expect_equal(rp$cmtrt, cm$cmtrt[match(rp$first, cm$event_id)])
    cm <- cm[!cm$is_repeat, ]
    expect_equal(anyDuplicated(cm[c("ae", "cmtrt")]), 0)
    given <- split(cm$cmtrt[order(cm$event_id)], cm$ae[order(cm$event_id)])[draws$ae]
    asked <- lapply(seq_len(nrow(draws)), function(i) {
      d <- draws[i, ]
      ifelse(c(d$d1, d$d2, d$d3), d$cm1, d$cm2)[seq_len(d$n)]
    })
    # As many as were drawn, up to the number the term has.
    expect_equal(lengths(given, use.names = FALSE), pmin(draws$n, ifelse(draws$cm1 == draws$cm2, 1, 2)))
    # A draw with no repeat is kept as it is; every medication drawn is given.
    kept <- !vapply(asked, anyDuplicated, 1L)
    expect_equal(unname(given[kept]), asked[kept])
    expect_true(all(mapply(function(a, g) all(a %in% g), asked, given)))
    drawn[[seed]] <- draws
  }
  drawn <- do.call(rbind, drawn)
  # The cases are there: one medication for the term, and three alike.
  expect_true(any(drawn$cm1 == drawn$cm2 & drawn$n > 1))
  expect_true(any(drawn$n == 3 & drawn$d1 == drawn$d2 & drawn$d2 == drawn$d3))
  expect_true(any(drawn$n == 3 & drawn$d1 == drawn$d2 & drawn$d2 != drawn$d3))
})

test_that("the settings add records and change no other row", {
  none <- study(c(big, conmed_repeat_prob = 0, conmed_dup_rate = 0))
  both <- study(c(big, conmed_repeat_prob = 0.3, conmed_dup_rate = 0.2))
  expect_false(any(none$cm$is_repeat | none$cm$is_copy))
  same <- both$cm[!both$cm$is_repeat & !both$cm$is_copy, ]
  expect_equal(same, none$cm, ignore_attr = "row.names")
  expect_identical(both$ae, none$ae)
  expect_identical(both$subj, none$subj)
  added <- both$log[!both$log$event_id %in% none$log$event_id, ]
  expect_setequal(added$event_id, both$cm$event_id[both$cm$is_repeat | both$cm$is_copy])
  expect_setequal(added$event_type, c("repeat", "dup"))
  # Each is a child of the record it follows or copies.
  expect_equal(added$parent_id, sub("/(repeat|dup):1$", "", added$event_id))
})

test_that("a repeat course starts 1 to 7 days after the first one ends", {
  for (prob in c(0.1, 1)) {
    s <- study(c(big, conmed_repeat_prob = prob), seed = 2)
    cm <- s$cm
    rp <- cm[cm$is_repeat, ]
    first <- cm[match(rp$first, cm$event_id), ]
    # Only the first medication of an event, at most once, and only after it ended.
    expect_true(all(grepl("/conmed:1$", rp$first)))
    expect_equal(anyDuplicated(rp$first), 0)
    expect_false(anyNA(first$cmen_dt))
    expect_true(all(as.integer(rp$cmst_dt - first$cmen_dt) %in% 1:7))
    expect_equal(rp[c("subjid", "cmtrt", "cmindc")], first[c("subjid", "cmtrt", "cmindc")], ignore_attr = "row.names")
    days <- as.integer(rp$cmen_dt - rp$cmst_dt)
    expect_true(all(days[!is.na(days)] %in% 0:14))
    # Never past the last day, for those who died or left early too.
    subj <- s$subj[match(rp$subjid, s$subj$subjid), ]
    expect_true(all(rp$cmst_dt <= subj$end_dt))
    expect_true(all(is.na(rp$cmen_dt) | rp$cmen_dt <= subj$end_dt))
    ae <- s$ae[match(rp$ae, s$ae$event_id), ]
    expect_true(all(rp$entered_dt >= rp$cmst_dt & rp$entered_dt >= ae$entered_dt))
    # The course of someone who died ends by the day of death.
    died <- rp$subjid %in% s$died
    expect_false(anyNA(rp$cmen_dt[died]))
    if (prob == 1) expect_true(any(died) && any(rp$subjid %in% s$left))
    # The share: prob of the treated events, less those with no time left.
    firsts <- cm[grepl("/conmed:1$", cm$event_id), ]
    share <- nrow(rp) / nrow(firsts)
    expect_lt(share, prob + 0.02)
    expect_gt(share, prob * 0.85)
    if (prob == 1) {
      # At 1, a first course with no repeat is one that ends within 7 days of
      # the last day, or is still going then.
      last <- s$subj$end_dt[match(firsts$subjid, s$subj$subjid)]
      lone <- !firsts$event_id %in% rp$first
      expect_true(all(is.na(firsts$cmen_dt[lone]) | last[lone] - firsts$cmen_dt[lone] < 7))
      expect_lt(share, 1)
    }
  }
})

test_that("a record entered twice has a copy that equals it, found by its id", {
  s <- study(c(big, conmed_repeat_prob = 0.2, conmed_dup_rate = 0.05), seed = 3)
  cm <- s$cm
  copy <- cm[cm$is_copy, ]
  orig <- cm[match(copy$of, cm$event_id), ]
  expect_equal(copy[shown], orig[shown], ignore_attr = "row.names")
  expect_true(all(as.integer(copy$entered_dt - orig$entered_dt) %in% 0:14))
  expect_equal(range(as.integer(copy$entered_dt - orig$entered_dt)), c(0L, 14L))
  # The share of records, repeat courses included.
  for (rows in list(!cm$is_copy, !cm$is_copy & cm$is_repeat)) {
    share <- mean(cm$event_id[rows] %in% copy$of)
    expect_gt(share, 0.03)
    expect_lt(share, 0.07)
  }
  # Every record at 1, and each only once.
  all_twice <- study(list(conmed_repeat_prob = 1, conmed_dup_rate = 1))$cm
  expect_equal(sum(all_twice$is_copy), sum(!all_twice$is_copy))
  expect_setequal(all_twice$of[all_twice$is_copy], all_twice$event_id[!all_twice$is_copy])
})

test_that("a copy equals its original in every snapshot that has both", {
  run <- ds_run(list(n_participants = 200, n_sites = 10, conmed_prob = 1, conmed_repeat_prob = 0.5, conmed_dup_rate = 0.5), seed = 5)
  on.exit(ds_close(run))
  full <- conmeds(ds_table(run, "raw_conmeds"))
  hidden <- 0
  alone <- 0
  for (d in as.list(seq(as.Date("2024-02-15"), as.Date("2025-02-15"), by = 30))) {
    cm <- conmeds(ds_snapshot(run, d)$Raw_ConMeds)
    # The copy shows from its own entry date on.
    expect_setequal(cm$event_id, full$event_id[full$entered_dt <= d])
    copy <- cm[cm$is_copy, ]
    orig <- cm[match(copy$of, cm$event_id), ]
    expect_equal(copy[shown], orig[shown], ignore_attr = "row.names", info = format(d))
    # End dates still hidden on that date, and originals whose copy is not in yet.
    hidden <- hidden + sum(is.na(copy$cmen_dt) & !is.na(full$cmen_dt[match(copy$event_id, full$event_id)]))
    alone <- alone + sum(!cm$is_copy & cm$event_id %in% setdiff(full$of[full$is_copy], copy$of))
  }
  expect_gt(hidden, 0)
  expect_gt(alone, 0)
})

test_that("no record is an exact copy unless copies are asked for", {
  # The studies of issue 7, at the defaults.
  for (seed in 1:6) {
    cm <- study(list(n_participants = 200, n_sites = 10), seed = seed)$cm
    expect_equal(exact_copies(cm), 0, info = paste("seed", seed))
    expect_true(any(cm$is_repeat), info = paste("seed", seed))
  }
  expect_gt(exact_copies(study(list(conmed_dup_rate = 0.2))$cm), 0)
})

test_that("the settings are declared, with small repeats and no copies by default", {
  p <- ds_params()
  expect_equal(p$default[p$name == "conmed_repeat_prob"], "0.1")
  expect_equal(p$default[p$name == "conmed_dup_rate"], "0")
})
