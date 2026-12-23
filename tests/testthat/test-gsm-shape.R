# The raw tables carry the columns the 'gsm' mapping workflows read. The
# kept list of those columns (domain, column, type) in
# fixtures/gsm_raw_columns.csv is taken from the mapping specifications of
# gsm.mapping 1.1.6 (see NOTICE), except the derived Raw_SUBJ columns (drv_
# and rbqm_flags), taken from the SUBJ specification of gsm.mapping's dev
# branch (1.3.0.9000). This test reads only that file; the local
# script tools/gsm-mapping-check.R compares it with an installed gsm.mapping
# and runs the mapping workflows themselves.

fixture_columns <- function() {
  read.csv(test_path("fixtures", "gsm_raw_columns.csv"), stringsAsFactors = FALSE, na.strings = "")
}

# The raw domains read by the mapping workflows of gsm.mapping 1.1.6.
gsm_raw_domains <- c(
  "Raw_AE", "Raw_AntiCancer", "Raw_Baseline", "Raw_Consents", "Raw_DATACHG",
  "Raw_DATAENT", "Raw_Death", "Raw_ENROLL", "Raw_IE", "Raw_LB",
  "Raw_OverallResponse", "Raw_PD", "Raw_PK", "Raw_QUERY", "Raw_Randomization",
  "Raw_SDRGCOMP", "Raw_SITE", "Raw_STUDCOMP", "Raw_STUDY", "Raw_SUBJ", "Raw_VISIT"
)

test_that("snapshot tables have the kept raw columns and types", {
  spec <- fixture_columns()
  expect_true(nrow(spec) > 0)
  run <- ds_run(list(n_participants = 30, n_sites = 4))
  on.exit(ds_close(run))
  snap <- ds_snapshot(run, "2024-12-31")
  checked <- intersect(names(snap), unique(spec$domain))
  # Every domain in the kept list is made by the run.
  expect_setequal(checked, unique(spec$domain))
  # The kept list covers every raw domain the mapping workflows read.
  expect_setequal(unique(spec$domain), gsm_raw_domains)
  for (i in seq_len(nrow(spec))) {
    dom <- spec$domain[[i]]
    col <- spec$column[[i]]
    type <- spec$type[[i]]
    df <- snap[[dom]]
    expect_true(col %in% names(df), info = paste(dom, col))
    if (!col %in% names(df) || is.na(type)) next
    x <- df[[col]]
    ok <- switch(type,
      Date = inherits(x, "Date"),
      timestamp = inherits(x, "POSIXct"),
      integer = is.integer(x),
      numeric = is.numeric(x),
      character = is.character(x),
      NA
    )
    expect_true(isTRUE(ok), info = paste(dom, col, type))
  }
})
