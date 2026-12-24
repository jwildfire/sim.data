# The parameter outliers: sites that stand out, picked at random.

traits <- c("size", "ae_factor", "pd_factor", "lab_factor", "lag_factor")
profile <- function(..., seed = 1, own = NULL) {
  r <- ds_run(list(n_participants = 10, ...), seed = seed, reference = if (is.null(own)) list() else list(site_traits = own))
  on.exit(ds_close(r))
  x <- ds_table(r, "site_profile")
  x[order(x$site_num), ]
}

test_that("none picks no site, few one in ten and many three in ten, rounded up", {
  picked <- function(o, n) sum(profile(n_sites = n, outliers = o)$made_to_differ)
  expect_equal(picked("none", 20), 0)
  expect_equal(c(picked("few", 1), picked("few", 10), picked("few", 25)), c(1, 1, 3))
  expect_equal(c(picked("many", 1), picked("many", 10), picked("many", 25)), c(1, 3, 8))
})

test_that("each site picked has one trait, and the traits take turns", {
  x <- profile(n_sites = 40, outliers = "many")
  x <- x[x$made_to_differ, ]
  expect_equal(nrow(x), 12)
  off <- x[traits] != 1
  expect_true(all(rowSums(off) == 1))
  kind <- paste(names(x[traits])[max.col(off * 1)], ifelse(x$ae_factor < 1 | x$pd_factor < 1, "low", "high"))
  expect_identical(as.integer(table(kind)), rep(2L, 6))
  expect_true(all(x$pd_factor >= 0.05 & x$pd_factor <= 4.5) && all(x$ae_factor >= 0.2 & x$ae_factor <= 3.5))
  # Another seed picks others.
  expect_false(identical(x$site_num, with(profile(n_sites = 40, outliers = "many", seed = 2), site_num[made_to_differ])))
})

test_that("the sites of few are among those of many, as they were", {
  few <- profile(n_sites = 30, outliers = "few")
  many <- profile(n_sites = 30, outliers = "many")
  at <- few$made_to_differ
  expect_equal(sum(at), 3)
  expect_identical(many[at, traits], few[at, traits])
})

test_that("a row of the caller wins", {
  was <- profile(n_sites = 10, outliers = "many")
  site <- was$site_num[was$made_to_differ][1]
  usual <- profile(n_sites = 10, outliers = "many", own = data.frame(trait_site = site))
  expect_false(usual$made_to_differ[site])
  # Another site takes its place.
  expect_equal(sum(usual$made_to_differ), 3)
  sized <- profile(n_sites = 10, outliers = "many", own = data.frame(trait_site = site, size = 2))
  expect_identical(unlist(sized[site, traits], use.names = FALSE), c(2, 1, 1, 1, 1))
})

test_that("a site picked changes no row at the others, and everyone stays at their site", {
  p <- list(n_participants = 80, n_sites = 10)
  a <- ds_run(p, seed = 4)
  b <- ds_run(c(p, outliers = "many"), seed = 4)
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  picked <- with(ds_table(b, "site_profile"), site_num[made_to_differ])
  site <- function(x) as.integer(sub("^study(/site:([0-9]+))?.*", "\\2", x$event_id))
  expect_identical(ds_table(a, "raw_subj")$event_id, ds_table(b, "raw_subj")$event_id)
  for (t in names(a$workflows$tables)) {
    rest <- function(r) {
      x <- ds_table(r, t)
      x <- x[!site(x) %in% picked, ]
      rownames(x) <- NULL
      x
    }
    expect_identical(rest(b), rest(a), info = t)
  }
})

test_that("anything else is refused", {
  expect_error(ds_run(list(outliers = "typical")), "^Parameter outliers must be none, few or many\\.$")
  expect_error(ds_run(list(outliers = "")), "^Parameter outliers must be none, few or many\\.$")
  expect_error(ds_run(list(outliers = 2)), "^Parameter outliers must be a string\\.$")
})

test_that("a study file holds the setting and not the sites picked, and gives the same sites again", {
  f <- tempfile(fileext = ".yaml")
  on.exit(unlink(f))
  made <- function(r) {
    on.exit(ds_close(r))
    ds_table(r, "site_profile")
  }
  r <- ds_run(list(study_id = "picked", n_participants = 40, n_sites = 20, outliers = "many"), seed = 9,
    reference = list(site_traits = data.frame(trait_site = 3, size = 2)))
  ds_write_config(r, f)
  was <- made(r)
  expect_equal(sum(was$made_to_differ), 7)
  x <- yaml::read_yaml(f)
  expect_identical(x$conduct$outliers, "many")
  expect_identical(vapply(x$conduct$site_traits, `[[`, 1, "trait_site"), 3)
  expect_identical(made(ds_run(config = f)), was)
  # A setting of the call wins, and the caller's own row stays.
  none <- made(ds_run(list(outliers = "none"), config = f))
  expect_equal(none$site_num[none$made_to_differ], 3)
})
