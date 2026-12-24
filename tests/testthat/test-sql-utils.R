test_that("statements split on semicolons outside literals and comments", {
  s <- sim.data:::sql_split("SELECT ';' AS a; -- a; comment\nSELECT 2 /* ; */ ;  ; ")
  expect_length(s, 2)
  expect_match(s[[1]], "';'", fixed = TRUE)
  expect_match(s[[2]], "^-- a; comment\nSELECT 2")
})

test_that("forbidden functions are found in code, not in literals", {
  f <- sim.data:::sql_forbidden
  expect_equal(f("SELECT random()"), "random()")
  expect_equal(f("SELECT 'random()' AS x -- now()"), character())
  expect_true("current_date" %in% f("SELECT current_date"))
  expect_true("now()" %in% f("SELECT NOW()"))
  expect_true("uuid()" %in% f("SELECT gen_random_uuid()"))
  expect_true("setseed()" %in% f("SELECT setseed(0.1)"))
  expect_true("hash()" %in% f("SELECT hash(x) FROM t"))
  expect_true("window without ORDER BY" %in% f("SELECT row_number() OVER (PARTITION BY a) FROM t"))
  expect_equal(f("SELECT row_number() OVER (PARTITION BY a ORDER BY b) FROM t"), character())
  expect_true("aggregate without ORDER BY" %in% f("SELECT string_agg(x, ',') FROM t"))
  expect_equal(f("SELECT string_agg(x, ',' ORDER BY x) FROM t"), character())
  expect_true("any_value()" %in% f("SELECT any_value(x) FROM t"))
  expect_true("sample" %in% f("SELECT * FROM t USING SAMPLE 10"))
  expect_equal(f("SELECT u(ev.event_id, 'x'), md5_number_lower('a'), list_first(l) FROM ev"), character())
})

test_that("reads, appends and creates are found", {
  known <- c("ev", "raw_ae", "ae_terms")
  sql <- "INSERT INTO raw_ae SELECT * FROM ev JOIN ae_terms t ON 1 = 1 -- FROM raw_x"
  expect_setequal(sim.data:::sql_reads(sql, known), c("ev", "ae_terms"))
  expect_equal(sim.data:::sql_appends(sql), "raw_ae")
  expect_equal(sim.data:::sql_creates("CREATE OR REPLACE TEMP VIEW out_x AS SELECT 1"), "out_x")
})

test_that("dollar-quoted and E'' strings are literals", {
  expect_equal(sim.data:::sql_split("SELECT $$p;q$$ AS a"), "SELECT $$p;q$$ AS a")
  expect_equal(sim.data:::sql_split("SELECT $t$p;q$t$ AS a; SELECT 2"), c("SELECT $t$p;q$t$ AS a", "SELECT 2"))
  expect_length(sim.data:::sql_split("SELECT E'p\\';q' AS b FROM ev; SELECT 2"), 2)
  expect_equal(sim.data:::sql_reads("SELECT E'p\\';q' AS b FROM ev", "ev"), "ev")
  expect_equal(sim.data:::sql_forbidden("SELECT $$now()$$"), character())
  # A positional parameter is not a dollar quote.
  expect_equal(sim.data:::sql_strip("SELECT $1, $2"), "SELECT $1, $2")
})

test_that("more clock, pick, file and session uses are forbidden", {
  f <- function(x) sim.data:::sql_forbidden(x)
  hit <- function(x) expect_true(length(f(x)) > 0, info = x)
  for (e in c(
    "transaction_timestamp()", "current_localtimestamp()", "get_current_timestamp()",
    "arg_max(a, b)", "arg_min(a, b)", "max_by(a, b)", "min_by(a, b)", "mode(a)", "txid_current()",
    "row_number() OVER (PARTITION BY coalesce(a, 1))", "row_number() OVER w",
    "string_agg(a, coalesce(',', ''))", "\"random\"()", "* FROM read_csv('x.csv')", "* FROM 'x.csv'",
    "getenv('HOME')", "a FROM t LIMIT 1", "DISTINCT ON (a) a, b FROM t"
  )) {
    hit(paste("SELECT", e))
  }
  for (st in c("COPY ev TO 'x.csv'", "ATTACH 'x.db'", "INSTALL httpfs", "LOAD httpfs",
               "PRAGMA threads = 1", "SELECT 1; SET threads = 1")) {
    expect_true("session statement" %in% f(st), info = st)
  }
  expect_equal(f("SELECT row_number() OVER (PARTITION BY coalesce(a, 1) ORDER BY b) FROM t"), character())
  expect_equal(f("SELECT string_agg(a, coalesce(',', '') ORDER BY a) FROM t"), character())
  expect_equal(f("SELECT a FROM t ORDER BY a LIMIT 1"), character())
  expect_equal(f("INSERT INTO \"t\" (a) SELECT md5('a'), min(b), median(c) FROM ev"), character())
})

test_that("quoted, schema-qualified and unknown table names are read", {
  known <- c("ev", "raw_site", "raw_ae")
  sql <- paste(
    "WITH c AS (SELECT 1) SELECT * FROM ev CROSS JOIN \"raw_site\" JOIN main.raw_ae a ON TRUE",
    "JOIN c ON TRUE, LATERAL (SELECT 1) x JOIN range(3) r ON TRUE JOIN nosuch n ON TRUE",
    "WHERE extract(year FROM ev.event_dt) > 2000"
  )
  expect_setequal(sim.data:::sql_reads(sql, known), c("ev", "raw_site", "raw_ae"))
  expect_setequal(sim.data:::sql_tables(sql), c("ev", "raw_site", "raw_ae", "nosuch"))
  expect_setequal(sim.data:::sql_appends("INSERT INTO \"raw_x\" BY NAME SELECT 1; INSERT INTO main.y SELECT 2"), c("raw_x", "y"))
  expect_equal(sim.data:::sql_appends_by_position("INSERT INTO raw_x BY NAME SELECT 1; INSERT INTO main.y SELECT 2"), "y")
})

test_that("one expression is told from a list, a star and what would take in the rest", {
  one <- sim.data:::sql_one_expression
  for (sql in c(
    "note", "replace(invid, '0X', 'SITE')", "rep * 2", "(rep + 1) * (rep - 1)", "'a, b -- c' || \"x, *\"", "[1, 2][1]",
    "{'a': 1, 'b': 2}.a", "CAST(rep AS VARCHAR)", "note /* why, and so */ || 'x'", "note -- why\n || 'x'", "note IS DISTINCT FROM 'x'",
    "CASE WHEN rep = 1 THEN (SELECT count(*) FROM raw_ae a WHERE a.subjid = out_rec.subjid) END"
  )) {
    expect_true(one(sql), info = sql)
  }
  for (sql in c(
    "", " ", "-- hi", "rep, note", "f(a, b), c", "*", "out_rec.*", "* EXCLUDE (rep)", "(*)", "COLUMNS('r.*')", "unnest([1, 2])",
    "1 + unlist([1, 2])", "(SELECT x FROM query('SELECT 1 AS x'))", "(SELECT note FROM QUERY_TABLE('rec'))",
    "regexp_split_to_table('a b', ' ')", "(SELECT * FROM json_execute_serialized_sql(note))",
    "note -- hi", "note /* hi", "note || 'x", "$$note", "note AS y", "(note) AS y", "note;", "note; DROP TABLE rec", "(note", "note)"
  )) {
    expect_false(one(sql), info = sql)
  }
})
