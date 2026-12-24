# Raw_AE aeterm: the adverse event in the site's own words, one of the
# wordings the reference table ae_reported_terms lists for the coded term.

run <- ds_run()
words <- ds_table(run, "ae_reported_terms")
terms <- ds_table(run, "ae_terms")

test_that("every coded term has its wordings, and each wording belongs to one term", {
  expect_setequal(words$term_n, terms$term_n)
  for (n in terms$term_n) expect_setequal(words$word_n[words$term_n == n], 1:6)
  expect_equal(anyDuplicated(words[c("term_n", "word_n")]), 0)
  # The first wording is the coded term itself.
  first <- words[words$word_n == 1, ]
  expect_equal(first$reported_term, terms$term[match(first$term_n, terms$term_n)])
  # No blank, and none used twice, for one term or for two, whatever the case.
  expect_false(anyNA(words$reported_term))
  expect_equal(words$reported_term, trimws(words$reported_term))
  expect_true(all(nzchar(words$reported_term)))
  expect_equal(anyDuplicated(tolower(words$reported_term)), 0)
})

# Does each reported term map back to the coded term beside it?
maps_back <- function(ae) {
  i <- match(ae$aeterm, words$reported_term)
  !is.na(i) & terms$term[match(words$term_n[i], terms$term_n)] == ae$mdrpt_nsv
}

test_that("the reported term is a wording of the coded term, in every study and snapshot", {
  fatal <- 0
  cases <- list(list(seed = 1), list(seed = 2), list(seed = "x'y"),
                list(seed = 4, params = list(n_participants = 200, death_rate = 0.4, ae_rate = 1.5)))
  for (cs in cases) {
    r <- ds_run(if (is.null(cs$params)) list() else cs$params, seed = cs$seed)
    ae <- ds_table(r, "raw_ae")
    snaps <- ds_snapshots(r, c("2024-04-30", "2024-08-31", "2025-06-30"))
    ds_close(r)
    expect_true(all(maps_back(ae)))
    fatal <- fatal + sum(ae$aetoxgr == 5)
    for (s in snaps) {
      a <- s$Raw_AE
      expect_gt(nrow(a), 0)
      # After gsm.datasim's own columns; the wording never changes.
      expect_identical(tail(names(a), 3), c("aeterm", "event_id", "entered_dt"))
      expect_equal(a$aeterm, ae$aeterm[match(a$event_id, ae$event_id)])
    }
  }
  expect_gt(fatal, 0)
})

test_that("every wording is used, the coded term most and the misspelling least", {
  r <- ds_run(list(n_participants = 1000, n_sites = 20, ae_rate = 2), seed = 5)
  on.exit(ds_close(r))
  ae <- ds_table(r, "raw_ae")
  expect_true(all(words$reported_term[words$term_n <= 10] %in% ae$aeterm))
  n <- words$word_n[match(ae$aeterm, words$reported_term)]
  share <- as.numeric(table(factor(n, 1:6))) / length(n)
  expect_gt(length(n), 5000)
  expect_true(all(abs(share - c(0.30, 0.25, 0.20, 0.12, 0.08, 0.05)) < 0.03))
})

test_that("events before first dose and of a liver course have wordings of their own terms", {
  r <- ds_run(list(n_participants = 600, n_sites = 6, ae_screen_rate = 3, liver_rate = 1, ae_rate = 0), seed = 6)
  on.exit(ds_close(r))
  ae <- ds_table(r, "raw_ae")
  expect_true(all(maps_back(ae)))
  own <- terms[terms$term_n >= 14, ]
  expect_equal(nrow(own), 5)
  expect_true(all(own$term %in% ae$mdrpt_nsv))
  # Every wording of a term comes up, and not always the coded term.
  expect_true(all(words$reported_term[words$term_n %in% own$term_n] %in% ae$aeterm))
  coded <- ae$aeterm == ae$mdrpt_nsv
  expect_true(abs(mean(coded) - 0.3) < 0.05)
})

test_that("the wording has a draw of its own: changing it changes no other column or table", {
  dir <- tempfile("wf")
  dir.create(dir)
  file.copy(list.files(system.file("workflows", package = "sim.data"), full.names = TRUE), dir, recursive = TRUE)
  f <- file.path(dir, "leaf", "raw_ae.yaml")
  yaml <- readLines(f)
  other <- gsub("u(ev.event_id, 'aeterm')", "u(ev.event_id, 'other_words')", yaml, fixed = TRUE)
  expect_equal(sum(yaml != other), 5)
  writeLines(other, f)
  r <- ds_run(workflows = ds_workflows(dir))
  on.exit(ds_close(r))
  for (t in names(run$workflows$tables)) {
    a <- ds_table(run, t)
    b <- ds_table(r, t)
    if (t == "raw_ae") {
      expect_false(identical(a$aeterm, b$aeterm))
      a$aeterm <- b$aeterm <- NULL
    }
    expect_identical(a, b, info = t)
  }
  expect_identical(ds_event_log(run), ds_event_log(r))
})

test_that("an event whose term has no wordings listed is kept, under its coded term", {
  dir <- tempfile("wf")
  dir.create(dir)
  file.copy(list.files(system.file("workflows", package = "sim.data"), full.names = TRUE), dir, recursive = TRUE)
  f <- file.path(dir, "reference", "ae_reported_terms.yaml")
  yaml <- readLines(f)
  writeLines(yaml[!grepl("^  - \\[1, ", yaml)], f)
  r <- ds_run(workflows = ds_workflows(dir))
  on.exit(ds_close(r))
  a <- ds_table(run, "raw_ae")
  b <- ds_table(r, "raw_ae")
  expect_identical(b$event_id, a$event_id)
  headache <- b$mdrpt_nsv == "Headache"
  expect_gt(sum(headache), 0)
  expect_true(all(b$aeterm[headache] == "Headache"))
  expect_identical(b$aeterm[!headache], a$aeterm[!headache])
})

ds_close(run)
