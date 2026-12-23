# Local tool: write tests/testthat/fixtures/gsm_datasim_schema.json from an
# installed gsm.datasim.
#
# It generates gsm.datasim's default longitudinal study (the defaults of
# create_longitudinal_study(): participants, sites, snapshots and interval)
# with every raw domain of its registry (get_domain_registry()) plus the core
# domains it always adds, for seeds 1 to 20, and records schema facts only:
#
#   - every raw table it writes, and the snapshots and seeds it appears in;
#   - every column's name, position and R class;
#   - whether a column is ever missing (NA) over all snapshots and seeds;
#   - for coded columns, the union of their values over snapshots and seeds;
#   - the format of dates and date-times (an R class, or a pattern for text);
#   - key columns: which table and column each one points to.
#
# Twenty seeds, not two: one study draws some rare values only now and then
# (a death cause, a disposition), so the value set of a coded column is its
# union over many studies. Every coded column but one is saturated well
# before seed 20 (the same set over seeds 1 to 10 as over 1 to 20 and 21 to
# 40); the exception, Raw_SUBJ drv_premature_discontinuation_reason, holds
# comma-joined combinations of reasons and keeps growing.
#
# No data rows are written. The fixture records the reference's commit and
# version, read from the installed package's description (or, for a package
# installed from a local clone, from GSM_DATASIM_COMMIT).
#
# Keys: a column named in key_columns below whose values, in every run, are
# among the values of a column of Raw_STUDY, Raw_SITE or Raw_SUBJ that is
# unique there. Only such columns, and the columns they point to, count as
# keys.
#
# Coded columns: a character or logical column is coded when it is not a key
# and does not hold dates, it is not one of the free-text columns in
# free_text below (person and place names, criterion and test names, and
# adverse event terms), its table has more than one row in some snapshot
# (Raw_STUDY has one row, so its values are single draws, not a value set),
# and over every snapshot and seed it has at most 12 distinct non-missing
# values or is listed in coded_always below. Numeric columns are not treated
# as coded.
#
# Needs gsm.datasim (and its dependencies) installed. Not run in CI.
#
#   Rscript tools/gsm-schema-build.R [output.json]
#
# Columns whose values are not compared: every column that is not coded gets
# not_compared, the reason (see not_compared_reason below), so that the check
# can list them. To write only these marks into the existing fixture, without
# gsm.datasim and without any new study:
#
#   Rscript tools/gsm-schema-build.R --mark

Sys.setenv(TZ = "UTC")
invisible(Sys.setlocale("LC_COLLATE", "C"))

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && (is.na(a) || !nzchar(a)))) b else a

args <- commandArgs(trailingOnly = TRUE)
mark_only <- "--mark" %in% args
args <- setdiff(args, "--mark")
out_path <- if (length(args)) args[[1]] else
  file.path("tests", "testthat", "fixtures", "gsm_datasim_schema.json")

seeds <- 1:20
max_coded <- 12L
# Columns that may point to a key (checked against the key's values below).
key_columns <- c(
  "studyid", "study_id", "protocol", "project", "subjid", "subjectid",
  "subjectenrollmentnumber", "subjectname", "invid", "site_id", "edc_site_id"
)
# Free text, never coded: person and place names, criterion and test names,
# and adverse event terms.
free_text <- c(
  "pi_first_name", "pi_last_name", "city", "state", "subjectname",
  "ietest", "lbtstnam", "mdrpt_nsv", "mdrsoc_nsv"
)
# Coded although they have more than max_coded values: the 20 eligibility
# criterion codes, and the reasons for premature discontinuation (single
# reasons and their combinations).
coded_always <- c("Raw_IE.ietestcd", "Raw_SUBJ.drv_premature_discontinuation_reason")

# Why the values of a column are not compared. filled: whether it ever holds a
# value.
not_compared_reason <- function(entry, one_row, filled = TRUE) {
  if (isTRUE(entry$coded)) return(NULL)
  if (isTRUE(entry$key)) return("key")
  if (!is.null(entry$references)) return("reference to a key")
  if (!is.null(entry$format)) return("date")
  if (all(unlist(entry$type) %in% c("integer", "numeric"))) return("number")
  if (one_row) return("text, one row per study")
  if (entry$name %in% free_text) return("free text")
  if (!filled) return("text, never filled")
  paste("text, more than", max_coded, "values")
}
not_compared_note <- paste(
  "'not_compared' gives the reason for each column whose values are not listed",
  "(a key, a reference to a key, a date, a number, or text that is not coded)."
)

if (mark_only) {
  # Without gsm.datasim, whether a column is ever filled cannot be worked out
  # here: this one was blank in all twenty studies when the fixture was built
  # (gsm.datasim fills it only for duplicate screening ids).
  never_filled <- "Raw_SUBJ.rbqm_flags"
  schema <- jsonlite::read_json(out_path, simplifyVector = FALSE)
  if (!grepl("'not_compared'", schema$note, fixed = TRUE)) schema$note <- paste(schema$note, not_compared_note)
  for (tb in names(schema$tables)) {
    one_row <- isTRUE(schema$tables[[tb]]$one_row_per_study)
    schema$tables[[tb]]$columns <- lapply(schema$tables[[tb]]$columns, function(entry) {
      entry$not_compared <- not_compared_reason(entry, one_row, !paste(tb, entry$name, sep = ".") %in% never_filled)
      entry
    })
  }
  jsonlite::write_json(schema, out_path, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  cat("Marked", out_path, "\n")
  quit(status = 0)
}

suppressMessages(library(gsm.datasim))
fm <- formals(gsm.datasim::create_longitudinal_study)
design <- list(
  participants = eval(fm$participants),
  sites = eval(fm$sites),
  snapshots = eval(fm$snapshots),
  interval = eval(fm$interval)
)
registry <- names(gsm.datasim::get_domain_registry())
domains <- unique(c("STUDY", "SITE", "SUBJ", "ENROLL", sub("^Raw_", "", registry)))

desc <- utils::packageDescription("gsm.datasim")
ref <- list(
  package = "gsm.datasim",
  version = as.character(desc$Version),
  repository = "https://github.com/Gilead-Public/gsm.datasim",
  branch = "dev",
  # Installed from GitHub, the description holds the commit; installed from
  # a local clone, give it as GSM_DATASIM_COMMIT.
  commit = substr(Sys.getenv("GSM_DATASIM_COMMIT") %||% desc$RemoteSha %||% "unknown", 1, 7),
  license = "Apache License (>= 2)"
)

sort_c <- function(x) if (length(x)) sort(x, method = "radix") else x

# -- Generate ------------------------------------------------------------------

runs <- list()
for (seed in seeds) {
  set.seed(seed)
  t0 <- Sys.time()
  st <- suppressMessages(suppressWarnings(gsm.datasim::create_longitudinal_study(
    participants = design$participants, sites = design$sites,
    snapshots = design$snapshots, interval = design$interval,
    domains = domains
  )))
  cat("seed", seed, ":", length(st$raw_data), "snapshots in",
      format(round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)), "s\n")
  for (snap in names(st$raw_data)) {
    runs[[length(runs) + 1L]] <- list(seed = seed, snapshot = snap, data = st$raw_data[[snap]])
  }
}

# -- Describe ------------------------------------------------------------------

r_class <- function(x) {
  cl <- class(x)
  if (inherits(x, "POSIXct")) return("POSIXct")
  if (inherits(x, "Date")) return("Date")
  if (is.factor(x)) return("factor")
  if (is.integer(x)) return("integer")
  if (is.double(x)) return("numeric")
  cl[[1]]
}

date_patterns <- c(
  "%Y-%m-%d" = "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
  "%Y-%m-%d %H:%M:%S" = "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$",
  "%Y-%m-%dT%H:%M:%S" = "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}",
  "%Y-%m" = "^[0-9]{4}-[0-9]{2}$"
)
text_date_format <- function(v) {
  v <- v[!is.na(v) & nzchar(v)]
  if (!length(v)) return(NULL)
  for (f in names(date_patterns)) if (all(grepl(date_patterns[[f]], v))) return(f)
  NULL
}

tables <- sort_c(unique(unlist(lapply(runs, function(r) names(r$data)))))
tables <- tables[startsWith(tables, "Raw_")]

# Per table: column order seen in each run, and the pooled values.
info <- list()
for (tb in tables) {
  layouts <- list()
  appears <- character()
  vals <- list()
  classes <- list()
  tzs <- list()
  max_rows <- 0L
  for (r in runs) {
    df <- r$data[[tb]]
    if (is.null(df)) next
    df <- as.data.frame(df)
    appears <- c(appears, paste0("seed ", r$seed, " ", r$snapshot))
    layouts[[length(layouts) + 1L]] <- names(df)
    max_rows <- max(max_rows, nrow(df))
    for (cn in names(df)) {
      x <- df[[cn]]
      classes[[cn]] <- unique(c(classes[[cn]], r_class(x)))
      if (inherits(x, "POSIXct")) tzs[[cn]] <- unique(c(tzs[[cn]], attr(x, "tzone") %||% ""))
      vals[[cn]] <- c(vals[[cn]], if (inherits(x, c("Date", "POSIXct"))) format(x, "%Y-%m-%d %H:%M:%S") else as.character(x))
    }
  }
  info[[tb]] <- list(layouts = layouts, appears = appears, vals = vals, classes = classes,
                     tzs = tzs, max_rows = max_rows)
}

# Candidate keys: columns of Raw_STUDY, Raw_SITE and Raw_SUBJ whose values are
# unique within the table in every run.
key_tables <- intersect(c("Raw_STUDY", "Raw_SITE", "Raw_SUBJ"), tables)
candidates <- list()
for (kt in key_tables) {
  for (cn in unique(unlist(info[[kt]]$layouts))) {
    uniq <- all(vapply(runs, function(r) {
      df <- r$data[[kt]]
      if (is.null(df) || !cn %in% names(df)) return(TRUE)
      x <- df[[cn]]
      !anyNA(x) && !anyDuplicated(x)
    }, logical(1)))
    if (uniq) candidates[[paste(kt, cn, sep = ".")]] <- list(table = kt, column = cn)
  }
}
# A key column is named in key_columns and its values, in every run, are
# among one candidate key's values in the same run.
find_ref <- function(tb, cn) {
  if (!cn %in% key_columns) return(NULL)
  hits <- list()
  for (k in candidates) {
    if (k$table == tb && k$column == cn) next
    ok <- TRUE
    any_val <- FALSE
    for (r in runs) {
      df <- r$data[[tb]]
      pt <- r$data[[k$table]]
      if (is.null(df) || is.null(pt) || !cn %in% names(df) || !k$column %in% names(pt)) next
      v <- unique(as.character(df[[cn]]))
      v <- v[!is.na(v) & nzchar(v)]
      if (!length(v)) next
      any_val <- TRUE
      if (!all(v %in% as.character(pt[[k$column]]))) { ok <- FALSE; break }
    }
    if (ok && any_val) hits[[length(hits) + 1L]] <- k
  }
  if (!length(hits)) return(NULL)
  # Prefer a key of the same name, then the most specific table.
  same <- Filter(function(k) k$column == cn, hits)
  if (length(same)) hits <- same
  order_t <- c("Raw_SUBJ", "Raw_SITE", "Raw_STUDY")
  hits <- hits[order(match(vapply(hits, `[[`, "", "table"), order_t))]
  list(table = hits[[1]]$table, column = hits[[1]]$column)
}

# Which key each column points to, and which candidate keys are pointed to.
refs <- list()
for (tb in tables) {
  for (cn in unique(unlist(info[[tb]]$layouts))) {
    cls <- info[[tb]]$classes[[cn]]
    if (any(cls %in% c("character", "integer", "numeric", "factor"))) {
      k <- find_ref(tb, cn)
      if (!is.null(k)) refs[[paste(tb, cn, sep = ".")]] <- k
    }
  }
}
referenced <- unique(vapply(refs, function(k) paste(k$table, k$column, sep = "."), ""))

schema <- list()
for (tb in tables) {
  inf <- info[[tb]]
  lay <- unique(lapply(inf$layouts, identity))
  cols <- lay[[1]]
  cols_out <- list()
  for (i in seq_along(cols)) {
    cn <- cols[[i]]
    v <- inf$vals[[cn]]
    cls <- inf$classes[[cn]]
    entry <- list(name = cn, position = i, type = if (length(cls) == 1) cls else as.list(cls))
    entry$missing <- any(is.na(v))
    fmt <- NULL
    if ("Date" %in% cls) fmt <- "Date"
    if ("POSIXct" %in% cls) {
      fmt <- "POSIXct"
      entry$tz <- paste(inf$tzs[[cn]], collapse = "|")
    }
    if (is.null(fmt) && "character" %in% cls) fmt <- text_date_format(v)
    if (!is.null(fmt)) entry$format <- fmt
    ref_k <- refs[[paste(tb, cn, sep = ".")]]
    if (!is.null(ref_k)) entry$references <- ref_k
    is_key_self <- paste(tb, cn, sep = ".") %in% referenced
    if (is_key_self) entry$key <- TRUE
    distinct <- sort_c(unique(v[!is.na(v)]))
    if (any(cls %in% c("character", "logical", "factor")) && is.null(fmt) && is.null(ref_k) &&
        !is_key_self && !cn %in% free_text &&
        (length(distinct) <= max_coded || paste(tb, cn, sep = ".") %in% coded_always) &&
        length(distinct) > 0 && inf$max_rows > 1) {
      entry$coded <- TRUE
      entry$values <- as.list(distinct)
    }
    entry$not_compared <- not_compared_reason(entry, inf$max_rows <= 1, length(distinct) > 0)
    cols_out[[i]] <- entry
  }
  schema[[tb]] <- list(
    seen_in = length(inf$appears),
    of_runs = length(runs),
    layouts = length(lay),
    one_row_per_study = inf$max_rows <= 1,
    columns = cols_out
  )
  if (length(lay) > 1) {
    schema[[tb]]$other_layouts <- lapply(lay[-1], as.list)
  }
}

note <- paste(
  "Schema facts of the raw tables gsm.datasim writes, derived from gsm.datasim",
  ref$version, "at commit", ref$commit, "of its dev branch (Apache License).",
  "Made by tools/gsm-schema-build.R: create_longitudinal_study() with its default",
  "participants, sites, snapshots and interval, every raw domain of",
  "get_domain_registry() plus STUDY, SITE, SUBJ and ENROLL, seeds", min(seeds), "to",
  max(seeds), "(set.seed before each study), every snapshot. Types are R classes.",
  "'missing' is true when any value is NA in any snapshot or seed. A character or",
  "logical column is coded (values listed, the union over every snapshot and seed)",
  "when it is not a key, a date or a free-text column (",
  paste(free_text, collapse = ", "), "), its table has more than one row in a",
  "snapshot (the values of a one-row study table are single draws, not a value",
  "set), and it has at most", max_coded, "distinct non-missing values or is one of",
  paste(coded_always, collapse = ", "), ". 'references' names the column of",
  "Raw_STUDY, Raw_SITE or Raw_SUBJ whose values hold every value of a column named",
  paste(key_columns, collapse = ", "), "in every snapshot; 'key' marks a column so",
  "referenced. No data rows.", not_compared_note
)

out <- list(
  note = note,
  reference = ref,
  design = c(design, list(seeds = as.list(seeds), domains = as.list(domains),
                          snapshot_dates = as.list(unique(vapply(runs, `[[`, "", "snapshot"))))),
  coded_rule = list(types = list("character", "logical"), max_distinct = max_coded,
                    free_text = as.list(free_text), coded_always = as.list(coded_always),
                    key_columns = as.list(key_columns)),
  tables = schema
)
jsonlite::write_json(out, out_path, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
cat("Wrote", out_path, ":", length(schema), "tables\n")
