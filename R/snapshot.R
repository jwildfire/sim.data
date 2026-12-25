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
#'   columns of every table. Leave them out (`FALSE`) for gsm's workflows, which
#'   take every column of the site and study tables for a fact about them.
#' @param names `"sim.data"` for the tables' own column names, or `"gsm"` for
#'   the names the workflows of gsm's packages read (see [ds_snapshot()]).
#'
#' @section Names for gsm:
#' With `names = "gsm"` and `engine_columns = FALSE` the tables can go straight
#' into the workflows of gsm.mapping (tried with 1.1.6 and 1.4.0), and the
#' tables those make into the metrics of gsm.kri. They have the same rows in the
#' same order, and the same columns with the same types, but for the differences
#' listed here.
#'
#' Raw_SUBJ then shows each enrolled participant's treatment arm, so a caller who
#' holds the treatment codes must hide its `arm`, as that of Raw_Randomization.
#'
#' `rs_dt` of Raw_OverallResponse, `visit_dt` of Raw_VISIT and `pkdat` of Raw_PK
#' stay text, as gsm.datasim writes them. As `rs_dt` is text, gsm.mapping's
#' Mapped_Death has the deaths but no progression (`pd_date` is blank), and there
#' is no error. For the progressions with 1.1.6, make `rs_dt` a date first, with
#' [as.Date()]; 1.4.0 finds none even then, as it looks for the response
#' `Progressive Disease` and these tables say `PD`.
#'
#' gsm.mapping's `Ingest()` renames columns itself, so give it the default names.
#'
#' @eval help_gsm_names()
#'
#' @return A named list of data frames, one per declared table, named by the
#'   table's gsm name (`Raw_STUDY`, `Raw_SITE`, `Raw_SUBJ`, ...), with the raw
#'   column names and types. Internal columns are left out. A table the study
#'   does not collect (`Raw_EG` without ECGs) is left out too. Rows are ordered
#'   by `event_id`, then by every column of the table, then by `entered_dt`,
#'   and with gsm's names last by the columns that differ there, so the order
#'   does not depend on the thread count.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 20, n_sites = 3), seed = 1)
#' s <- ds_snapshot(r, "2024-06-30")
#' sapply(s, nrow)
#' names(ds_snapshot(r, "2024-06-30", engine_columns = FALSE, names = "gsm")$Raw_LB)
#' ds_close(r)
ds_snapshot <- function(run, as_of, engine_columns = TRUE, names = "sim.data") {
  if (!isTRUE(names %in% c("sim.data", "gsm"))) stop("`names` must be \"sim.data\" or \"gsm\".", call. = FALSE)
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
    cols <- snapshot_columns(tb, names)
    # DuckDB, not R, turns a value into the type the column says, so that the
    # browser engine gives the same.
    typed <- function(c) if (names == "gsm") paste0("CAST(", c$sql, " AS ", c$type, ")") else c$sql
    sel <- c(vapply(cols, function(c) paste(typed(c), "AS", c$name), ""), if (engine_columns) c("event_id", "entered_dt"))
    # By the table's own columns, whatever they are called here, then by what
    # only this output shows (by its place): rows that tie before may differ there.
    own <- vapply(snapshot_columns(tb), `[[`, "", "name")
    more <- which(!vapply(cols, `[[`, "", "sql") %in% own)
    df <- DBI::dbGetQuery(con, paste0(
      "SELECT ", paste(sel, collapse = ", "), " FROM out_", t,
      " ORDER BY ", paste(c(paste0("out_", t, ".", c("event_id", own, "entered_dt")), more), collapse = ", ")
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
ds_snapshots <- function(run, dates, engine_columns = TRUE, names = "sim.data") {
  dates <- sort(as.Date(dates))
  out <- lapply(dates, function(d) ds_snapshot(run, d, engine_columns = engine_columns, names = names))
  names(out) <- format(dates, "%Y-%m-%d")
  out
}

# The columns of a table in a snapshot: the name, the type and the SQL that
# gives each.
snapshot_columns <- function(tb, names = "sim.data") {
  cols <- Filter(function(c) !isTRUE(c$internal), tb$columns)
  if (names != "gsm") return(lapply(cols, function(c) list(name = c$name, type = c$type, sql = c$name)))
  lapply(c(cols, tb[["only_gsm"]]), function(c) {
    list(name = c$gsm %||% c$name, type = c$type, sql = c$sql_gsm %||% c$name)
  })
}

# The list in the help of ds_snapshot(), from the workflow files.
help_gsm_names <- function() {
  lines <- function(tb) {
    was <- vapply(snapshot_columns(tb), `[[`, "", "name")
    now <- vapply(snapshot_columns(tb, "gsm"), `[[`, "", "name")[seq_along(was)]
    new <- was != now
    c(if (any(new)) paste0("* ", tb$gsm, ": ", paste0("`", was[new], "` is `", now[new], "`", collapse = ", "), "."),
      vapply(tb[["only_gsm"]], function(c) paste0("* ", tb$gsm, " also has `", c$name, "`. ", c$description), ""))
  }
  c("@section What differs with gsm's names:",
    unlist(lapply(ds_workflows()$tables, lines)),
    "* Site ids, in every table that has one, start with `SITE` and not with `0X` (`SITE001`), so that a CSV file keeps them as text.")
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
