macro_con <- function(seed, threads = NULL) {
  con <- test_con()
  if (!is.null(threads)) DBI::dbExecute(con, paste0("SET threads = ", threads))
  sim.data:::load_macros(con, seed)
  con
}

q <- function(con, sql) DBI::dbGetQuery(con, sql)

test_that("u() has the fixed known value for seed 'a'", {
  con <- macro_con("a")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  bits <- q(con, "SELECT CAST(md5_number_lower('a|b|c') >> 11 AS VARCHAR) AS x")$x
  expect_identical(bits, "8398655511308754")
  v <- q(con, "SELECT u('b', 'c') AS v")$v
  # 8398655511308754 / 2^53 is exact in doubles and prints as
  # 0.9324380724549945. (R's own parser reads that 16-digit literal one unit
  # in the last place low, so compare with the exact quotient instead.)
  expect_identical(v, 8398655511308754 / 2^53)
  expect_identical(sprintf("%.16g", v), "0.9324380724549945")
})

test_that("draws stay in range", {
  con <- macro_con("range")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- q(con, "
    SELECT u(CAST(i AS VARCHAR), 'x') AS u,
           u_int(CAST(i AS VARCHAR), 'k', 3, 7) AS k,
           u_date(CAST(i AS VARCHAR), 'd', DATE '2024-01-30', DATE '2024-02-02') AS d,
           u_norm(CAST(i AS VARCHAR), 'z', 10, 2) AS z
    FROM range(20000) t(i)")
  expect_true(all(d$u >= 0 & d$u < 1))
  expect_type(d$k, "integer")
  expect_setequal(unique(d$k), 3:7)
  expect_setequal(unique(d$d), seq(as.Date("2024-01-30"), as.Date("2024-02-02"), by = "day"))
  expect_true(all(d$z >= 10 - 12 & d$z <= 10 + 12))
  expect_lt(abs(mean(d$u) - 0.5), 0.01)
  expect_lt(abs(mean(d$z) - 10), 0.05)
  expect_lt(abs(sd(d$z) - 2), 0.05)
})

test_that("draws depend only on seed, id and draw name", {
  a1 <- macro_con("s1", threads = 1)
  a4 <- macro_con("s1", threads = 4)
  b <- macro_con("s2")
  on.exit({
    for (con in list(a1, a4, b)) DBI::dbDisconnect(con, shutdown = TRUE)
  })
  sql_fwd <- "SELECT i, u(CAST(i AS VARCHAR), 'x') AS u FROM range(50000) t(i) ORDER BY i"
  sql_rev <- paste(
    "SELECT i, u(CAST(i AS VARCHAR), 'x') AS u FROM",
    "(SELECT i FROM range(50000) t(i) ORDER BY i DESC) ORDER BY i"
  )
  x1 <- q(a1, sql_fwd)
  expect_identical(x1, q(a4, sql_fwd))
  expect_identical(x1, q(a1, sql_rev))
  expect_identical(x1, q(a1, sql_fwd))
  y <- q(b, sql_fwd)
  expect_false(identical(x1$u, y$u))
  # Another draw name is another stream.
  z <- q(a1, "SELECT i, u(CAST(i AS VARCHAR), 'y') AS u FROM range(50000) t(i) ORDER BY i")
  expect_false(identical(x1$u, z$u))
})

test_that("a quote in the seed is escaped", {
  con <- macro_con("it's")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  v <- q(con, "SELECT u('b', 'c') AS v, (md5_number_lower('it''s|b|c') >> 11) / 9007199254740992.0 AS w")
  expect_identical(v$v, v$w)
})

test_that("u_int and u_date give NULL when the range is empty", {
  con <- macro_con("empty")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- q(con, "
    SELECT count(u_int(CAST(i AS VARCHAR), 'd', 5, 2)) AS n_int,
           count(u_date(CAST(i AS VARCHAR), 'd', DATE '2024-02-02', DATE '2024-01-30')) AS n_date,
           count(u_int(CAST(i AS VARCHAR), 'd', 4, 4)) AS n_one
    FROM range(1000) t(i)")
  expect_equal(d$n_int, 0)
  expect_equal(d$n_date, 0)
  expect_equal(d$n_one, 1000)
})

test_that("a text seed has a length limit", {
  expect_error(ds_run(seed = strrep("x", 10001)), "^A text `seed` must be at most 10,000 characters long\\.$")
  r <- ds_run(list(n_participants = 2, n_sites = 1), seed = strrep("\u00e9", 10000))
  on.exit(ds_close(r))
  expect_equal(nrow(ds_table(r, "raw_subj")), 2)
})

test_that("a text seed is only ever text", {
  # In the file the token stands inside single quotes and nowhere else.
  sql <- paste(readLines(system.file("sql", "macros.sql", package = "sim.data")), collapse = "\n")
  n <- function(x) lengths(regmatches(sql, gregexpr(x, sql, fixed = TRUE)))
  expect_gt(n("{{seed}}"), 0)
  expect_equal(n("{{seed}}"), n("'{{seed}}'"))
  for (seed in c("a\nCREATE TABLE pwn AS SELECT 42 AS a; --", "'); CREATE TABLE pwn AS SELECT 42 AS a; --", "$`$&$'$$", "a\\1\\\\b")) {
    r <- ds_run(list(n_participants = 3, n_sites = 1), seed = seed)
    expect_false(DBI::dbExistsTable(r$con, "pwn"), info = seed)
    # The draw is the one the seed's text gives, worked out by hand.
    q <- DBI::dbGetQuery(r$con, "SELECT u('x', 'y') AS u, (md5_number_lower(? || '|x|y') >> 11) / 9007199254740992.0 AS v",
                         params = list(seed))
    expect_identical(q$u, q$v, info = seed)
    ds_close(r)
  }
})
