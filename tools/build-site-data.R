# Writes the data files the site reads:
#
#   site/data/graph.json     the workflow graph, exactly ds_graph_json()
#   site/data/engine.json    what the JavaScript engine needs to run the
#                            workflows: every workflow (meta and steps), the
#                            declared and reference tables, the draw macros,
#                            the root parameters and the package version
#   site/data/prebuilt.json  the default study (seed 1) as snapshot tables at
#                            the study end, for the Demo page's fallback; the
#                            event log keeps every event a kept row traces to
#
# Run from the repository root:
#
#   Rscript tools/build-site-data.R
#
# With --no-prebuilt it writes only graph.json and engine.json. CI runs it so
# and fails if either differs from the committed file; prebuilt.json is left
# out there because its floating point values may differ by platform.
#
# It loads the package from the source tree (pkgload) when it can, else the
# installed package. Output is deterministic: running it twice gives no diff,
# and names are sorted the same way in every locale.
# Nothing here lists workflows or tables by name; it reads them all.

args <- commandArgs(trailingOnly = TRUE)
unknown <- setdiff(args, "--no-prebuilt")
if (length(unknown)) stop("Unknown argument: ", paste(unknown, collapse = " "), call. = FALSE)
with_prebuilt <- !("--no-prebuilt" %in% args)

Sys.setenv(TZ = "UTC")
# Sort names by code point, so every platform and locale writes the same
# files (the workflow files and the names in each workflow's meta are sorted).
invisible(Sys.setlocale("LC_COLLATE", "C"))
if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
} else {
  library(sim.data)
}

out_dir <- file.path("site", "data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

write_json <- function(x, file, pretty = TRUE) {
  json <- jsonlite::toJSON(x,
    auto_unbox = TRUE, pretty = pretty, null = "null", na = "null", digits = NA
  )
  writeLines(json, file.path(out_dir, file), useBytes = TRUE)
  message("wrote ", file.path(out_dir, file), " (", file.size(file.path(out_dir, file)), " bytes)")
}

`%||%` <- function(a, b) if (is.null(a)) b else a
wfs <- ds_workflows()
version <- as.character(utils::packageVersion("sim.data"))

# 1. graph.json -------------------------------------------------------------
ds_graph_json(file.path(out_dir, "graph.json"), workflows = wfs)
message("wrote ", file.path(out_dir, "graph.json"))

# 2. engine.json ------------------------------------------------------------
source(file.path("tools", "engine-json.R"))
write_json(engine_json(wfs), "engine.json")

# 3. prebuilt.json ----------------------------------------------------------
if (with_prebuilt) {
  row_limit <- 3000L
  seed <- 1
  r <- ds_run(seed = seed, workflows = wfs)
  p <- r$params
  # The study end: the day before start_dt plus months, when the study has
  # those parameters; else the last entry date of any table.
  as_of <- tryCatch(
    as.Date(DBI::dbGetQuery(
      r$con, "SELECT CAST(CAST(start_dt + to_months(months) AS DATE) - 1 AS VARCHAR) AS d FROM params"
    )$d[[1]]),
    error = function(e) NULL
  )
  if (is.null(as_of)) {
    as_of <- max(do.call(c, lapply(names(wfs$tables), function(t) {
      as.Date(DBI::dbGetQuery(r$con, paste0("SELECT max(entered_dt) AS d FROM ", t))$d)
    })), na.rm = TRUE)
  }
  snap <- ds_snapshot(r, as_of)

  plain <- function(df) {
    for (nm in names(df)) {
      x <- df[[nm]]
      if (inherits(x, "POSIXct")) df[[nm]] <- format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
      if (inherits(x, "Date")) df[[nm]] <- format(x, "%Y-%m-%d")
    }
    df
  }

  trimmed <- character()
  # The tables the snapshot has: not an optional one the study has no row of.
  gsm_of <- vapply(names(wfs$tables), function(t) wfs$tables[[t]]$gsm %||% t, "")
  snap_tables <- lapply(names(wfs$tables)[gsm_of %in% names(snap)], function(t) {
    tb <- wfs$tables[[t]]
    gsm <- tb$gsm %||% t
    df <- snap[[gsm]]
    n <- nrow(df)
    if (n > row_limit) {
      trimmed <<- c(trimmed, gsm)
      df <- df[seq_len(row_limit), , drop = FALSE]
    }
    list(id = gsm, table = t, leaf = tb$leaf, rows_total = n, records = plain(df))
  })

  # The event log keeps exactly the events every kept row needs for tracing:
  # each row's own event and all its ancestors up to the study.
  ev <- ds_event_log(r)
  ev <- ev[is.na(ev$event_dt) | ev$event_dt <= as_of, , drop = FALSE]
  n_ev <- nrow(ev)
  need <- unique(unlist(lapply(snap_tables, function(x) x$records$event_id)))
  keep <- character()
  while (length(need)) {
    keep <- union(keep, need)
    parents <- ev$parent_id[match(need, ev$event_id)]
    need <- setdiff(parents[!is.na(parents)], keep)
  }
  if (length(keep) < n_ev) trimmed <- c(trimmed, "event_log")
  ev <- ev[ev$event_id %in% keep, , drop = FALSE]

  prebuilt <- list(
    format = "datasim-prebuilt/1",
    version = version,
    note = paste0(
      "The default study (seed 1) as it stood on ", format(as_of), ", built in R by ",
      "tools/build-site-data.R. Every table keeps at most ", row_limit,
      " rows, and the event log keeps the events of the kept rows and their ancestors; ",
      "trimmed lists any that were cut. All data is simulated."
    ),
    seed = seed,
    params = lapply(p, function(v) if (inherits(v, "Date")) format(v, "%Y-%m-%d") else v),
    as_of = format(as_of, "%Y-%m-%d"),
    row_limit = row_limit,
    trimmed = I(trimmed),
    tables = snap_tables,
    event_log = list(rows_total = n_ev, records = plain(ev))
  )
  ds_close(r)
  write_json(prebuilt, "prebuilt.json", pretty = FALSE)
}
