#' Raw tables as they stood on a date
#'
#' A snapshot never simulates anything new: it is a view of the one
#' simulated study. For every declared table the engine first makes the view
#' `out_<table>` of the rows entered on or before `as_of`. Then it runs the
#' snapshot workflow (id `snapshot`) over one event that carries `as_of` and
#' the run parameters; its steps replace the views of tables whose columns
#' depend on the date (time on study and on treatment, whether an adverse
#' event is still ongoing). Every snapshot of a run is therefore a subset of
#' every later one, apart from those date-dependent columns.
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @param as_of The snapshot date.
#' @param engine_columns Keep the engine's columns `event_id` (which event
#'   made the row) and `entered_dt` (when it was entered) as the last two
#'   columns of every table.
#'
#' @return A named list of data frames, one per declared table, named by the
#'   table's gsm name (`Raw_STUDY`, `Raw_SITE`, `Raw_SUBJ`, ...), with the raw
#'   column names and types. Internal columns are left out. A table the study
#'   does not collect (`Raw_EG` without ECGs) is left out too. Rows are ordered
#'   by `event_id`, then by every returned column, then by `entered_dt`, so
#'   the order does not depend on the thread count.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 20, n_sites = 3), seed = 1)
#' s <- ds_snapshot(r, "2024-06-30")
#' sapply(s, nrow)
#' ds_close(r)
ds_snapshot <- function(run, as_of, engine_columns = TRUE) {
  as_of <- as.Date(as_of)
  if (length(as_of) != 1L || is.na(as_of)) stop("`as_of` must be one date.", call. = FALSE)
  con <- run$con
  if (!DBI::dbIsValid(con)) stop("The run's database is closed.", call. = FALSE)
  wfs <- run$workflows
  lit <- paste0("CAST(", sql_quote(format(as_of, "%Y-%m-%d")), " AS DATE)")

  views <- paste0("out_", names(wfs$tables))
  on.exit(for (v in views) DBI::dbExecute(con, paste0("DROP VIEW IF EXISTS ", v)), add = TRUE)
  for (t in names(wfs$tables)) {
    DBI::dbExecute(con, paste0(
      "CREATE OR REPLACE TEMP VIEW out_", t, " AS SELECT * FROM ", t,
      " WHERE entered_dt <= ", lit
    ))
  }

  snap <- "snapshot"
  if (!is.null(wfs$workflows[[snap]])) {
    if (!identical(wfs$workflows[[snap]]$level, "snapshot")) {
      stop("Workflow 'snapshot' must be of Type snapshot.", call. = FALSE)
    }
    DBI::dbExecute(con, paste0(
      "CREATE OR REPLACE TEMP TABLE _ev_snapshot AS SELECT ",
      "'snapshot' AS event_id, CAST(NULL AS VARCHAR) AS parent_id, 'snapshot' AS event_type, ",
      "CAST(1 AS INTEGER) AS rep, ", lit, " AS event_dt, ", lit, " AS as_of, * FROM params"
    ))
    on.exit(DBI::dbExecute(con, "DROP TABLE IF EXISTS _ev_snapshot"), add = TRUE)
    # Snapshot event tables get their own counter range so they never clash
    # with a run's.
    saved <- run$ev_counter
    run$ev_counter <- 1000000L
    on.exit(run$ev_counter <- saved, add = TRUE)
    run_workflow_in(run, snap, "_ev_snapshot", depth = 1L, chain = snap, n_events = 1, trace = FALSE)
    # The views may read ev: keep it bound to the snapshot event.
    bind_ev(con, "_ev_snapshot")
  }

  out <- list()
  for (t in names(wfs$tables)) {
    tb <- wfs$tables[[t]]
    if (isTRUE(tb$optional) && !has_rows(con, t)) next
    cols <- Filter(function(c) !isTRUE(c$internal), tb$columns)
    nm <- vapply(cols, `[[`, character(1), "name")
    sel <- c(nm, if (engine_columns) c("event_id", "entered_dt"))
    df <- DBI::dbGetQuery(con, paste0(
      "SELECT ", paste(sel, collapse = ", "), " FROM out_", t,
      " ORDER BY event_id, ", paste(c(nm, "entered_dt"), collapse = ", ")
    ))
    for (c in cols) df[[c$name]] <- coerce_col(df[[c$name]], c$type)
    if (engine_columns) {
      df$event_id <- as.character(df$event_id)
      df$entered_dt <- as.Date(df$entered_dt)
    }
    out[[tb$gsm %||% t]] <- df
  }
  out
}

#' Snapshots at several dates
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @param dates Snapshot dates.
#' @inheritParams ds_snapshot
#' @return A list of snapshots (see [ds_snapshot()]) named by date, in date
#'   order.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 20, n_sites = 3), seed = 1)
#' s <- ds_snapshots(r, c("2024-03-31", "2024-06-30"))
#' sapply(s, function(x) nrow(x$Raw_SUBJ))
#' ds_close(r)
ds_snapshots <- function(run, dates, engine_columns = TRUE) {
  dates <- sort(as.Date(dates))
  out <- lapply(dates, function(d) ds_snapshot(run, d, engine_columns = engine_columns))
  names(out) <- format(dates, "%Y-%m-%d")
  out
}

has_rows <- function(con, table) nrow(DBI::dbGetQuery(con, paste("SELECT 1 AS x FROM", table, "LIMIT 1"))) > 0

coerce_col <- function(x, type) {
  switch(type,
    VARCHAR = as.character(x),
    INTEGER = as.integer(x),
    DOUBLE = as.numeric(x),
    DATE = as.Date(x),
    TIMESTAMP = if (inherits(x, "POSIXct")) x else as.POSIXct(x, tz = "UTC"),
    BOOLEAN = as.logical(x),
    x
  )
}
