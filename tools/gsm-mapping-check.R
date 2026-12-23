# Local check: gsm.mapping's mapping workflows on sim.data snapshots.
#
# What it does:
#   1. Compares the kept raw column lists in
#      tests/testthat/fixtures/gsm_raw_columns.csv with the mapping
#      specifications of the installed gsm.mapping.
#   2. Runs every mapping workflow of gsm.mapping (workflow/1_mappings) on
#      a full snapshot of the default study (seed 1) and of the default
#      study with seed 2, and on a mid-study snapshot of a larger study
#      (seed 2) in which some participants die or withdraw consent. It
#      checks that every raw domain the mappings read is made, that each
#      mapping returns its table, and that the mapped row counts agree with
#      the raw tables.
#
# It needs gsm.mapping from its dev branch, version 1.3.0.9000 (written
# against commit 60ed676), and its dependency gsm.core, installed locally. Neither is on CRAN, so this is not run in CI and the package's
# tests do not use them. The Consents mapping calls gsm.endpoints; when that
# is not installed the Consents mapping is reported as skipped.
#
# Run from the repository root:
#
#   Rscript tools/gsm-mapping-check.R
#
# Prints one line per check and exits with status 1 on any failure.

Sys.setenv(TZ = "UTC")
suppressMessages({
  if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  } else {
    library(sim.data)
  }
})

mapping_version <- "1.3.0.9000"
if (!requireNamespace("gsm.mapping", quietly = TRUE)) {
  cat("gsm.mapping is not installed; this check needs gsm.mapping", mapping_version,
      "(its dev branch).\n")
  quit(status = 1)
}
if (utils::packageVersion("gsm.mapping") != mapping_version) {
  cat("This check is written for gsm.mapping", mapping_version, "(its dev branch); installed:",
      as.character(utils::packageVersion("gsm.mapping")), "\n")
  quit(status = 1)
}
has_endpoints <- requireNamespace("gsm.endpoints", quietly = TRUE)

`%||%` <- function(a, b) if (is.null(a)) b else a

n_fail <- 0L
n_ok <- 0L
check <- function(ok, label) {
  ok <- isTRUE(ok)
  if (ok) n_ok <<- n_ok + 1L else n_fail <<- n_fail + 1L
  cat(if (ok) "ok    " else "FAIL  ", label, "\n", sep = "")
  invisible(ok)
}

# The raw domains read by the mapping workflows of gsm.mapping's dev branch
# (the same list as gsm_raw_domains in tests/testthat/test-gsm-shape.R).
gsm_raw_domains <- c(
  "Raw_AE", "Raw_AntiCancer", "Raw_Baseline", "Raw_BURDEN", "Raw_Consents", "Raw_DATACHG",
  "Raw_DATAENT", "Raw_Death", "Raw_ENROLL", "Raw_IE", "Raw_LB",
  "Raw_OverallResponse", "Raw_PD", "Raw_PK", "Raw_QUERY", "Raw_Randomization",
  "Raw_SDRGCOMP", "Raw_SDRWORKLOAD", "Raw_SITE", "Raw_STUDCOMP", "Raw_STUDY", "Raw_SUBJ",
  "Raw_VISIT", "Raw_VS"
)

all_wfs <- workr::MakeWorkflowList(strPath = "workflow/1_mappings", strPackage = "gsm.mapping")
# The parameters of the Death mapping's complete_death step.
death_params <- Filter(function(st) identical(st$name, "gsm.mapping::complete_death"),
                       all_wfs$Death$steps)[[1]]$params

# 1. The kept column lists ---------------------------------------------------

cat("== kept column lists against gsm.mapping", as.character(utils::packageVersion("gsm.mapping")), "\n")
fixture <- utils::read.csv(file.path("tests", "testthat", "fixtures", "gsm_raw_columns.csv"),
  stringsAsFactors = FALSE, na.strings = ""
)
spec <- gsm.mapping::CombineSpecs(all_wfs)
read <- grep("^Raw_", names(spec), value = TRUE)
check(setequal(read, gsm_raw_domains),
      paste("the mappings read exactly the", length(gsm_raw_domains), "listed raw domains"))
check(setequal(unique(fixture$domain), gsm_raw_domains),
      paste("the kept list covers the same", length(gsm_raw_domains), "domains"))
for (dom in sort(unique(fixture$domain))) {
  cols <- spec[[dom]]
  if (!check(!is.null(cols), paste(dom, "is in the mapping specifications"))) next
  got <- unique(vapply(names(cols), function(cn) {
    paste(cols[[cn]]$source_col %||% cn, cols[[cn]]$type %||% "NA")
  }, character(1)))
  kept <- fixture[fixture$domain == dom, ]
  kept <- paste(kept$column, ifelse(is.na(kept$type), "NA", kept$type))
  check(setequal(got, kept), paste(dom, "columns and types match the kept list"))
}

# 2. The mapping workflows on snapshots --------------------------------------

ie_violation <- function(x) {
  (x$iecat == "Inclusion" & x$ieorres == "No") | (x$iecat == "Exclusion" & x$ieorres == "Yes")
}

# The last entry date of any table: a snapshot on that date holds every row.
last_entry <- function(run) {
  q <- paste0("SELECT max(entered_dt) AS d FROM ", names(run$workflows$tables), collapse = " UNION ALL ")
  as.Date(DBI::dbGetQuery(run$con, paste0("SELECT CAST(max(d) AS VARCHAR) AS d FROM (", q, ")"))$d[[1]])
}

map_case <- function(label, params, seed, as_of = NULL) {
  run <- ds_run(params, seed = seed)
  on.exit(ds_close(run))
  full <- is.null(as_of)
  as_of <- as_of %||% last_entry(run)
  cat("== ", label, " (seed ", seed, "), snapshot on ", format(as_of),
      if (full) " (every row)" else "", "\n", sep = "")
  snap <- ds_snapshot(run, as_of)
  check(all(gsm_raw_domains %in% names(snap)), "the snapshot has every raw domain the mappings read")

  wfs <- all_wfs
  if (!has_endpoints) {
    cat("SKIP  Consents mapping: gsm.endpoints is not installed\n")
    wfs <- wfs[names(wfs) != "Consents"]
  }
  mapped <- tryCatch(
    suppressMessages({
      raw <- gsm.mapping::Ingest(snap, gsm.mapping::CombineSpecs(wfs))
      workr::RunWorkflows(wfs, raw)
    }),
    error = function(e) e
  )
  if (!check(!inherits(mapped, "error"), paste(length(wfs), "mapping workflows run without error"))) {
    cat("      ", conditionMessage(mapped), "\n")
    return(invisible())
  }
  check(setequal(names(mapped), paste0("Mapped_", names(wfs))), "every mapping returns its Mapped_ table")
  for (nm in sort(names(mapped))) {
    ok <- is.data.frame(mapped[[nm]]) && (!full || nrow(mapped[[nm]]) > 0)
    check(ok, paste0(nm, ": a data frame", if (full) " with rows" else "", " (", NROW(mapped[[nm]]), " rows)"))
  }

  same_rows <- function(m, r) {
    check(nrow(mapped[[m]]) == nrow(snap[[r]]),
          paste0(m, " has one row per ", r, " row (", nrow(mapped[[m]]), ", ", nrow(snap[[r]]), ")"))
  }
  enrolled <- snap$Raw_SUBJ$subjid[snap$Raw_SUBJ$enrollyn == "Y"]
  check(nrow(mapped$Mapped_SUBJ) == length(enrolled), "Mapped_SUBJ has one row per enrolled participant")
  for (d in c("AE", "VISIT", "LB", "PK", "OverallResponse", "PD", "Baseline", "DATACHG", "QUERY",
              "Randomization", "STUDCOMP", "SDRGCOMP", "VS")) {
    same_rows(paste0("Mapped_", d), paste0("Raw_", d))
  }
  # The site tables of the dev branch keep one row per site, with NA for a
  # site that has no row on file.
  for (m in c("Mapped_BURDEN", "Mapped_SDRWORKLOAD")) {
    check(nrow(mapped[[m]]) == nrow(snap$Raw_SITE),
          paste0(m, " has one row per site (", nrow(mapped[[m]]), ", ", nrow(snap$Raw_SITE), ")"))
  }
  check(nrow(mapped$Mapped_AntiCancer) == length(unique(snap$Raw_AntiCancer$subjid)),
        "Mapped_AntiCancer has one row per participant with anticancer therapy")
  check(nrow(mapped$Mapped_IE) == sum(ie_violation(snap$Raw_IE)),
        "Mapped_IE has one row per criterion not met")
  ex <- mapped$Mapped_EXCLUSION
  check(nrow(ex) == length(enrolled), "Mapped_EXCLUSION has one row per enrolled participant")
  check(all(ex$Source %in% c("EDC I/E only", "Eligibility PD only", "Ineligible, Both Criteria", "Neither")),
        "Mapped_EXCLUSION Source takes only the known values")
  if (full) check(any(ex$Source != "Neither"), "Mapped_EXCLUSION flags some participants")
  # Mapped_SUBJ holds enrolled participants only, so the forms of a screen
  # failure's Screening visit get no subjid; every other row has one.
  for (m in c("Mapped_DATAENT", "Mapped_DATACHG", "Mapped_QUERY")) {
    x <- mapped[[m]]
    na <- is.na(x$subjid)
    nsv_failed <- snap$Raw_SUBJ$subject_nsv[snap$Raw_SUBJ$enrollyn != "Y"]
    check(all(x$subject_nsv[na] %in% nsv_failed),
          paste0(m, ": every row of an enrolled participant has a subjid"))
    if ("visnam" %in% names(x)) {
      check(all(x$visnam[na] == "Screening"), paste0(m, ": rows without a subjid are screening forms"))
    }
  }
  check(all(mapped$Mapped_PD$subjid %in% enrolled), "Mapped_PD: every row is an enrolled participant")
  # Mapped_Death has a row for each participant who died or had a first
  # progression: an overall response equal to the Death mapping's
  # chrPDResponse. (In gsm.mapping's dev branch that is 'Progressive
  # Disease', which neither gsm.datasim nor sim.data writes, as both write
  # 'PD'; so there it holds the deaths only.)
  d <- mapped$Mapped_Death
  dead <- d[d$death %in% TRUE, , drop = FALSE]
  or <- snap$Raw_OverallResponse
  pd_value <- death_params$chrPDResponse %||% "PD"
  pd_subj <- unique(or$subjid[or$ovrlresp %in% pd_value & !is.na(or$rs_dt)])
  check(nrow(dead) == nrow(snap$Raw_Death),
        paste0("Mapped_Death has one death row per Raw_Death row (", nrow(dead), ", ", nrow(snap$Raw_Death), ")"))
  check(nrow(d) == length(union(dead$subjid, pd_subj)),
        paste0("Mapped_Death has one row per participant who died or progressed (", nrow(d), ")"))
  check(!anyNA(dead$death_dt) && all(dead$death_dy >= 0),
        "Mapped_Death: every death has a date on or after randomization")
  if (has_endpoints) check("Mapped_Consents" %in% names(mapped), "Mapped_Consents is made")
  invisible()
}

map_case("default study", list(), seed = 1)
map_case("default study", list(), seed = 2)
map_case("400 participants, 9 months", list(n_participants = 400, n_sites = 20, months = 9),
         seed = 2, as_of = as.Date("2024-09-30"))

cat("\n", n_ok, " passed, ", n_fail, " failed", if (!has_endpoints) ", Consents skipped (no gsm.endpoints)", "\n", sep = "")
quit(status = if (n_fail > 0) 1 else 0)
