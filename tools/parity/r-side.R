# R side of the parity check (called by tools/parity/parity.mjs, which
# passes the cases and the digest SQL as JSON on standard input). For each
# case it runs the study with ds_run() (on the case's own workflow folder
# when it names one, on a connection with the settings in db_settings), runs each digest statement on the run's database and
# returns the results and the step trace as JSON on standard output; or,
# when the run stops with an error, the error message. Snapshot tables come
# from ds_snapshot() and are written to the table _parity_snap first, in the
# order ds_snapshot() returns them; the digest SQL reads that table.

Sys.setenv(TZ = "UTC")
suppressMessages({
  if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  } else {
    library(sim.data)
  }
})

input <- jsonlite::fromJSON(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n"),
  simplifyVector = FALSE
)

# The DuckDB settings the Demo page and the JavaScript side of this check
# run on their connection before any workflow SQL.
db_settings <- c(
  "SET autoinstall_known_extensions = false",
  "SET autoload_known_extensions = false",
  "SET enable_external_access = false",
  "SET lock_configuration = true"
)

open_con <- function() {
  con <- if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  } else {
    DBI::dbConnect(duckdb::duckdb())
  }
  for (s in db_settings) DBI::dbExecute(con, s)
  con
}

one_case <- function(c) {
  params <- c$params
  if (length(params) == 0) params <- list()
  wfs <- if (is.null(c$workflows)) ds_workflows() else ds_workflows(c$workflows)
  con <- open_con()
  args <- list(
    params = params, seed = c$seed, workflows = wfs, con = con, max_depth = c$max_depth %||% 12,
    reference = c$reference, protocol = c$protocol, config = c$config
  )
  # Without a seed of its own, a case takes the one in its study file.
  if (is.null(c$seed)) args$seed <- NULL
  r <- tryCatch(
    suppressMessages(do.call(ds_run, args)),
    error = function(e) e
  )
  if (inherits(r, "error")) {
    DBI::dbDisconnect(con, shutdown = TRUE)
    return(list(name = c$name, error = conditionMessage(r)))
  }
  on.exit(ds_close(r))
  con <- r$con
  snaps <- list()
  out <- list()
  for (d in c$digests) {
    if (!is.null(d$snapshot)) {
      key <- paste(d$snapshot$as_of, d$snapshot$names)
      if (is.null(snaps[[key]])) snaps[[key]] <- ds_snapshot(r, d$snapshot$as_of, names = d$snapshot$names)
      snap <- snaps[[key]]
      if (is.null(d$snapshot$gsm)) {
        # The tables the snapshot has, each with its columns.
        cols <- vapply(snap, function(x) paste(names(x), collapse = ","), "")
        out[[d$name]] <- list(n = length(snap), d = paste0(names(snap), "(", cols, ")", collapse = ","))
        next
      }
      df <- snap[[d$snapshot$gsm]]
      DBI::dbWriteTable(con, "_parity_snap", df, temporary = TRUE, overwrite = TRUE)
    }
    res <- DBI::dbGetQuery(con, d$sql)
    out[[d$name]] <- list(
      n = as.numeric(res$n[[1]]), d = res$d[[1]],
      o = if ("o" %in% names(res)) res$o[[1]] else NULL
    )
  }
  tr <- ds_trace(r)
  trace <- lapply(seq_len(nrow(tr)), function(i) {
    list(
      workflow = tr$workflow[[i]], batch = tr$batch[[i]], events = tr$events[[i]],
      depth = tr$depth[[i]], step = tr$step[[i]], kind = tr$kind[[i]],
      target = if (is.na(tr$target[[i]])) NULL else tr$target[[i]],
      statement = tr$statement[[i]], rows = tr$rows[[i]]
    )
  })
  list(name = c$name, digests = out, notes = I(as.character(r$notes)), trace = trace)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
cases <- lapply(input$cases, one_case)
con <- DBI::dbConnect(duckdb::duckdb())
ver <- DBI::dbGetQuery(con, "SELECT version() AS v")$v[[1]]
DBI::dbDisconnect(con, shutdown = TRUE)
cat(jsonlite::toJSON(list(duckdb = ver, cases = cases),
  auto_unbox = TRUE, null = "null", na = "null", digits = NA
))
