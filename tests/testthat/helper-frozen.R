# The frozen rows of a few studies: five that set neither arms, nor a visit
# plan, nor a protocol, and one that follows a made-up protocol.
# frozen_digests() runs them and gives one digest per table;
# fixtures/frozen_studies.csv holds the digests as they were, and
# test-frozen-studies.R compares the two, so a change that moves a draw or a
# row of an existing study cannot pass unseen. tools/freeze-studies.R writes
# the fixture again after a change that is meant to move them.

# The studies of the parity check (tools/parity/parity.mjs), with one
# mid-study snapshot date each.
frozen_cases <- list(
  default = list(seed = 1, params = list(), as_of = "2024-06-30"),
  busy = list(
    seed = 7, as_of = "2024-09-30",
    params = list(n_participants = 60, n_sites = 4, ae_rate = 1.2, screen_fail_rate = 0.4, conmed_prob = 0.7)
  ),
  long = list(
    seed = "trial-b", as_of = "2024-01-31",
    params = list(
      n_participants = 250, n_sites = 15, start_dt = "2023-03-15", months = 18, enroll_months = 9,
      screen_fail_rate = 0.1, ae_rate = 0.3, dropout_rate = 0.3, visit_gap_days = 14, entry_lag_mean = 7.5
    )
  ),
  tiny = list(
    seed = 20261217, as_of = "2024-02-01",
    params = list(n_participants = 5, n_sites = 3, ae_rate = 0, conmed_prob = 0)
  ),
  other = list(
    seed = "x'y|z", as_of = "2024-10-31",
    params = list(
      study_id = "A'B|C", n_participants = 80, n_sites = 5, query_rate = 0.6, ie_violation_rate = 0.3,
      pd_rate = 0.9, consent_withdrawal_share = 0.8, anticancer_prob = 1, dropout_rate = 0.4, months = 10,
      burden_missing_rate = 0.5, sdr_missing_rate = 0.5, site_status_missing_rate = 0.5
    )
  ),
  protocol = list(
    seed = 41, as_of = "2024-06-30", protocol = "protocol_small.json",
    params = list(n_participants = 60, n_sites = 4)
  )
)

# The digest of a table: each value as text with its length in front (a NULL
# as NULL), the values of a row joined and hashed, the row hashes hashed in
# sorted order. Row order does not count; every value, row and column does.
# Doubles are rounded to 9 decimals, so a last-bit difference between
# platforms does not count either.
frozen_digest <- function(con, table) {
  info <- DBI::dbGetQuery(con, paste0("SELECT column_name AS n, column_type AS t FROM (DESCRIBE ", table, ")"))
  val <- ifelse(info$t == "DOUBLE", paste0("round(", info$n, ", 9)"), info$n)
  val <- paste0("CAST(", val, " AS VARCHAR)")
  val <- paste0("coalesce(CAST(length(", val, ") AS VARCHAR) || ':' || ", val, ", 'NULL')")
  DBI::dbGetQuery(con, paste0(
    "SELECT CAST(count(*) AS INTEGER) AS rows, ",
    "md5('", paste(info$n, info$t, collapse = ","), "' || coalesce(string_agg(h, ',' ORDER BY h), '')) AS digest ",
    "FROM (SELECT md5(concat_ws('|', ", paste(val, collapse = ", "), ")) AS h FROM ", table, ") x"
  ))
}

# fixtures: the folder of tests/testthat/fixtures, for the protocol.
frozen_digests <- function(fixtures, cases = frozen_cases) {
  one <- function(name) {
    case <- cases[[name]]
    r <- ds_run(case$params, seed = case$seed,
                protocol = if (!is.null(case$protocol)) file.path(fixtures, case$protocol))
    on.exit(ds_close(r))
    snap <- ds_snapshot(r, case$as_of)
    # An optional table (Raw_EG) counts only for a study that has rows of it.
    has <- vapply(r$workflows$tables, function(t) t$gsm %in% names(snap), logical(1))
    out <- lapply(c(names(has)[has], "event_log"), function(t) {
      data.frame(case = name, as_of = "", table = t, frozen_digest(r$con, t))
    })
    c(out, lapply(names(snap), function(t) {
      DBI::dbWriteTable(r$con, "_frozen", snap[[t]], temporary = TRUE, overwrite = TRUE)
      data.frame(case = name, as_of = case$as_of, table = t, frozen_digest(r$con, "_frozen"))
    }))
  }
  out <- do.call(rbind, unlist(lapply(names(cases), one), recursive = FALSE))
  rownames(out) <- NULL
  out
}
