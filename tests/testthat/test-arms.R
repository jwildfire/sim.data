arms <- function(name, weight) data.frame(arm_name = name, arm_weight = weight)

test_that("by default two arms are drawn at even chances, as they always were", {
  r <- ds_run(list(n_participants = 60, n_sites = 4), seed = 6)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_randomization")
  drawn <- DBI::dbGetQuery(r$con, paste(
    "SELECT event_id, CASE WHEN u(event_id, 'arm') < 0.5 THEN 'Arm A' ELSE 'Arm B' END AS arm",
    "FROM raw_randomization ORDER BY event_id"
  ))
  expect_identical(x$arm, drawn$arm)
})

test_that("arms follow their weights and change nothing but the arm", {
  p <- list(n_participants = 1500, n_sites = 20, ae_rate = 0, screen_fail_rate = 0)
  a <- ds_run(p, seed = 2)
  b <- ds_run(p, seed = 2, reference = list(arms = arms(c("Placebo", "Low", "High"), c(2, 1, 1))))
  on.exit({
    ds_close(a)
    ds_close(b)
  })
  share <- prop.table(table(ds_table(b, "raw_randomization")$arm))
  expect_equal(share[["Placebo"]], 0.5, tolerance = 0.1)
  expect_equal(share[["Low"]], 0.25, tolerance = 0.2)
  for (t in setdiff(c(names(a$workflows$tables), "event_log"), "raw_randomization")) {
    expect_identical(ds_table(a, t), ds_table(b, t), info = t)
  }
  x <- ds_table(a, "raw_randomization")
  y <- ds_table(b, "raw_randomization")
  expect_identical(x[names(x) != "arm"], y[names(y) != "arm"])
  # Shown in snapshots, as the last of the table's own columns.
  s <- ds_snapshot(b, "2024-12-31", engine_columns = FALSE)$Raw_Randomization
  expect_identical(names(s)[ncol(s)], "arm")
  expect_false(anyNA(s$arm))
})

test_that("weights in fractions draw what the same ratio in whole numbers draws", {
  drawn <- function(weight) {
    r <- ds_run(list(n_participants = 300, n_sites = 5, ae_rate = 0), seed = 2,
                reference = list(arms = arms(c("A", "B", "C"), weight)))
    on.exit(ds_close(r))
    ds_table(r, "raw_randomization")$arm
  }
  a <- drawn(c(2, 1, 1))
  expect_identical(drawn(c(0.5, 0.25, 0.25)), a)
  expect_false(anyNA(drawn(c(0.1, 0.2, 0.7))))
  expect_setequal(a, c("A", "B", "C"))
})

test_that("one arm is enough", {
  r <- ds_run(list(n_participants = 10, n_sites = 2), reference = list(arms = arms("Only", 3)))
  on.exit(ds_close(r))
  expect_setequal(ds_table(r, "raw_randomization")$arm, "Only")
})

test_that("arms that cannot be drawn stop the run with one sentence", {
  bad <- function(a, says) expect_error(ds_run(reference = list(arms = a)), says)
  bad(arms(character(), integer()), "^A study needs at least one arm\\.$")
  bad(arms(c("A", "B"), c(1, 0)), "^The arm B needs a weight above 0 and no more than 1,000,000\\.$")
  bad(arms(c("A", "B"), c(1, -2)), "^The arm B needs a weight above 0 and no more than 1,000,000\\.$")
  bad(arms(c("A", "B"), c(1, NA)), "^The arm B needs a weight above 0 and no more than 1,000,000\\.$")
  bad(arms(c("A", "B"), c(1, 1e7)), "^The arm B needs a weight above 0 and no more than 1,000,000\\.$")
  bad(arms(c("A", "B"), c("1", "2")), "row 1: arm_weight must be a number\\.$")
  bad(arms(c("A", "A"), c(1, 1)), "^There is more than one arm called A\\.$")
  bad(arms(c("A", ""), c(1, 1)), "^Every arm needs a name\\.$")
  bad(data.frame(arm_name = "A"), "^Reference table arms needs the column arm_weight\\.$")
})
