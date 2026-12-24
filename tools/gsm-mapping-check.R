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
#   3. Gives the tables of ds_snapshot(names = "gsm") to the mapping workflows
#      as they are, with no Ingest() and no renaming. Mapped_Death then has the
#      deaths only, and the check says so: rs_dt is text, and with 1.3.0.9000
#      and 1.4.0 the word for a progression is another too. With a checkout of
#      study.builder it also runs study.builder's own layers on them: the
#      mapped tables, ADaM, the metrics of gsm.kri and gsm.qtl, its analysis
#      tables and gsm.reporting's tables, for a study without a protocol and
#      for the CDISC pilot. Of its SDTM layer only the columns are looked up.
#      gsm.kri and gsm.reporting are the installed ones when gsm.kri is
#      installed, else study.builder's copies.
#
# It needs gsm.mapping and its dependency gsm.core, installed locally. Parts 1
# and 2 are written for gsm.mapping's dev branch, version 1.3.0.9000 (commit
# 60ed676), and are skipped with the two others that part 3 takes: 1.1.6, which
# study.builder uses, and 1.4.0. None of these packages is on CRAN, so this is
# not run in CI and the package's tests do not use them. The Consents mapping
# calls gsm.endpoints; when that is not installed the Consents mapping is
# reported as skipped.
#
# Run from the repository root:
#
#   Rscript tools/gsm-mapping-check.R [folder of study.builder]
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

mapping_versions <- c("1.1.6", "1.3.0.9000", "1.4.0")
if (!requireNamespace("gsm.mapping", quietly = TRUE)) {
  cat("gsm.mapping is not installed; this check needs one of", mapping_versions, "\n")
  quit(status = 1)
}
mapping_version <- as.character(utils::packageVersion("gsm.mapping"))
if (!mapping_version %in% mapping_versions) {
  cat("This check is written for gsm.mapping", mapping_versions, "; installed:", mapping_version, "\n")
  quit(status = 1)
}
study_builder <- commandArgs(trailingOnly = TRUE)
if (length(study_builder) && !file.exists(file.path(study_builder[[1]], "r", "builder.R"))) {
  cat("No study.builder in", study_builder[[1]], "\n")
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
if (!has_endpoints) cat("SKIP  Consents mapping: gsm.endpoints is not installed\n")

# The response the Death mapping's complete_death step takes for a progression.
pd_value <- Filter(function(st) identical(st$name, "gsm.mapping::complete_death"),
                   all_wfs$Death$steps)[[1]]$params$chrPDResponse %||% "PD"

if (mapping_version == "1.3.0.9000") {

# 1. The kept column lists ---------------------------------------------------

cat("== kept column lists against gsm.mapping", mapping_version, "\n")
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
  if (!has_endpoints) wfs <- wfs[names(wfs) != "Consents"]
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
  # progression: an overall response equal to pd_value. (In gsm.mapping's dev
  # branch that is 'Progressive Disease', which neither gsm.datasim nor
  # sim.data writes, as both write 'PD'; so there it holds the deaths only.)
  d <- mapped$Mapped_Death
  dead <- d[d$death %in% TRUE, , drop = FALSE]
  or <- snap$Raw_OverallResponse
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

} else {
  cat("SKIP  kept column lists and Ingest(): they are for gsm.mapping 1.3.0.9000, installed:", mapping_version, "\n")
}

# 3. The tables with gsm's names, as they are --------------------------------

# What the workflows call without naming its package.
suppressPackageStartupMessages(for (p in c("dplyr", "gsm.core", "gsm.mapping")) library(p, character.only = TRUE))

# Not made, and why: the Consents mapping without gsm.endpoints and, in the
# pilot, which takes no PK samples, the two metrics that count them.
not_made <- if (!has_endpoints) "Mapped_Consents was not made"
no_pk <- c("Analysis_kri0013 was not made", "Analysis_cou0013 was not made")

gsm_case <- function(label, ..., known = character()) {
  run <- ds_run(...)
  on.exit(ds_close(run))
  as_of <- max(as.Date(vapply(names(run$workflows$tables), function(t) {
    format(max(as.Date(ds_table(run, t)$entered_dt), as.Date("1900-01-01"), na.rm = TRUE))
  }, "")))
  cat("== gsm's names, ", label, ", snapshot on ", format(as_of), " (every row)\n", sep = "")
  data <- ds_snapshot(run, as_of, engine_columns = FALSE, names = "gsm")
  own_ids <- vapply(data, function(d) any(vapply(d, function(x) is.character(x) && any(grepl("^0X[0-9]", x)), NA)), NA)
  check(!any(own_ids), "no table holds a site id that a CSV reader takes for a number")

  # What a layer's specs ask of the raw tables.
  has_columns <- function(wfs, layer) {
    lack <- unlist(lapply(wfs, function(w) lapply(grep("^Raw_", names(w$spec), value = TRUE), function(t) {
      paste0(t, ".", setdiff(names(w$spec[[t]]), c("_all", names(data[[t]]))), recycle0 = TRUE)
    })))
    check(!length(lack), paste0(layer, ": every raw column its workflows name is there", if (length(lack)) paste0(" but ", toString(unique(lack)))))
  }
  wfs <- if (has_endpoints) all_wfs else all_wfs[names(all_wfs) != "Consents"]
  run_mappings <- function(d) suppressWarnings(suppressMessages(workr::RunWorkflows(wfs, d)))
  has_columns(wfs, "mapped tables")
  mapped <- run_mappings(data)
  check(all(vapply(mapped, is.data.frame, NA)) && length(mapped) == length(wfs), paste(length(wfs), "mapping workflows make their table"))
  # Mapped_Death: a row for each death, and for each first progression found.
  death_is <- function(d, progressed, label) {
    dead <- data$Raw_Death$subjid
    check(setequal(d$subjid, union(dead, progressed)) && !anyDuplicated(d$subjid) && setequal(d$subjid[!is.na(d$pd_date)], progressed),
          paste0("Mapped_Death ", label, ": ", length(dead), " deaths, ", length(progressed), " progressions, ", nrow(d), " rows"))
  }
  death_is(mapped$Mapped_Death, character(), "as rs_dt is text")
  or <- data$Raw_OverallResponse
  dated <- data
  dated$Raw_OverallResponse$rs_dt <- as.Date(or$rs_dt)
  death_is(run_mappings(dated)$Mapped_Death, unique(or$subjid[or$ovrlresp == pd_value]), "with rs_dt made a date")

  if (!length(study_builder)) return(invisible())

  layer_of <- function(id) Filter(function(l) l$id == id, builder_layers)[[1]]
  workflows_in <- function(...) suppressMessages(workr::MakeWorkflowList(strPath = file.path(study_builder[[1]], ...), strPackage = NULL))
  made <- function(layer, tables, notes, more = character()) {
    notes <- sub(":? its workflow stopped.*", "", notes)
    check(length(tables) && !length(setdiff(notes, more)), paste0(layer, ": ", length(tables), " made",
      if (length(notes)) paste0(" (", toString(notes), ")")))
    for (t in tables) if (identical(t$rows, 0L)) cat("      ", t$table, "has no row\n")
  }
  run_layer <- function(id, wfs) {
    has_columns(wfs, id)
    b <- suppressWarnings(.builder_layer(layer_of(id), wfs, data))
    check(length(b$tables) + length(b$notes) == length(wfs), paste0(id, ": every table its ", length(wfs), " workflows read is there"))
    made(id, b$tables, b$notes, not_made)
    data[names(b$data)] <<- b$data
  }
  run_layer("raw.rbqm", c(all_wfs, if (is.null(all_wfs$VS)) workflows_in("vendor", "gsm.mapping-vitals", "workflow", "1_mappings")))
  run_layer("adam", workflows_in("workflows", "adam"))
  has_columns(workflows_in("workflows", "sdtm"), "sdtm (not run)")
  adsl <- data$ADaM_ADSL
  check(nrow(adsl) > 0 && !anyNA(adsl$ARM), "ADSL has an arm for every participant")
  check(!all(is.na(data$ADaM_ADLB$STNRHI)), "ADLB has normal ranges")
  metrics <- .builder_metrics(layer_of("analysis"), c(kri, file.path(study_builder[[1]], "vendor", "gsm.qtl")), data)
  made("metrics", metrics$ran, metrics$notes[nzchar(metrics$notes)], known)
  run_layer("analysis", workflows_in("workflows", "analysis"))
  reporting <- .builder_reporting(layer_of("reporting"), reports, data, metrics, as_of)
  made("reporting", reporting$tables, reporting$notes)
  check(all(paste0("Reporting_", c("Results", "Bounds", "Groups", "Metrics")) %in% vapply(reporting$tables, `[[`, "", "table")),
        "reporting has its results, bounds, groups and metrics")
  invisible()
}

if (length(study_builder)) {
  suppressPackageStartupMessages(for (p in c("purrr", "glue", "rlang", "stringr", "gsm.reporting")) library(p, character.only = TRUE))
  source(file.path(study_builder[[1]], "r", "builder.R"))
  for (f in list.files(file.path(study_builder[[1]], "workflows", "analysis"), "\\.R$", full.names = TRUE)) source(f)
  newest <- requireNamespace("gsm.kri", quietly = TRUE)
  if (newest) library(gsm.kri)
  kri <- if (newest) system.file(package = "gsm.kri") else file.path(study_builder[[1]], "vendor", "gsm.kri")
  reports <- if (newest) system.file(package = "gsm.reporting") else file.path(study_builder[[1]], "vendor", "gsm.reporting")
  cat("== study.builder's layers with", if (newest) paste("gsm.kri", packageVersion("gsm.kri")) else "its copies of gsm.kri", "and gsm.reporting", as.character(packageVersion("gsm.reporting")), "\n")
}
score <- function(name, base) data.frame(score_name = name, score_base = base, score_sd = 5, score_change = 1, score_min = 0, score_max = 70)
gsm_case("no protocol, with ECGs and a score", list(n_participants = 150, n_sites = 12), seed = 1, reference = list(
  visit_ecgs = data.frame(ecg_visit = c("Screening", "VISIT 2", "VISIT 4")), scores = score("Total", 20)
))
if (length(study_builder)) {
  gsm_case("the CDISC pilot", list(n_participants = 120, n_sites = 12, screen_fail_rate = 0.21), seed = 505,
           protocol = file.path(study_builder[[1]], "protocols", "cdisc-pilot.protocol.json"),
           reference = list(scores = score("ADAS-Cog", 24)), known = no_pk)
} else {
  cat("SKIP  study.builder's layers and the CDISC pilot: no folder of study.builder given\n")
}

cat("\n", n_ok, " passed, ", n_fail, " failed", if (!has_endpoints) ", Consents skipped (no gsm.endpoints)", "\n", sep = "")
quit(status = if (n_fail > 0) 1 else 0)
