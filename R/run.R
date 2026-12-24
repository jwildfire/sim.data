#' Simulate a study
#'
#' Opens an in-memory DuckDB database, loads the random-draw macros with the
#' seed, creates every declared table and reference table, builds the root
#' event (one row carrying the run parameters) and runs the study workflow
#' with 'workr'. Everything a run makes stays in its database until
#' [ds_close()].
#'
#' @param params Named list of study parameters; see [ds_params()] for the
#'   names, defaults and limits. Parameters not given take their defaults; a
#'   value outside its limits is an error.
#' @param seed The seed: one number or one string. Left out, it is the one in
#'   `config`, or 1 without a study file. Every random draw is a
#'   pure function of the seed, an event id and a draw name, so the same seed
#'   gives the same rows. A string is at most 10,000 characters long.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#' @param con Optional DuckDB connection to use instead of a new in-memory
#'   database. It must not already hold the run's tables. The run's own database
#'   cannot read or write files, reach another host or load an extension, and
#'   that cannot be turned on again. A connection given here keeps its own
#'   settings, so the SQL of the workflows can then do what they allow.
#' @param max_depth Maximum depth of nested calls (the study workflow is
#'   depth 1). A workflow that keeps calling itself stops with an error at
#'   this depth.
#' @param verbose Show the log messages of 'workr'.
#' @param reference Named list of data frames: rows for the reference tables
#'   named, in place of the ones shipped. See [ds_reference()].
#' @param protocol Optional protocol for the study to follow: a path to a file
#'   of the format `study.builder/protocol/1`, or what [ds_protocol()] returns.
#'   It sets the visits, arms, labs and study record, and a study length that
#'   reaches the last visit. Without `n_participants` the study screens
#'   `n_planned / (1 - screen_fail_rate)` participants, rounded up, which enrolls
#'   about the number planned: a few more or fewer, by chance. When the protocol
#'   plans no number, 100 are screened.
#' @param config Optional study file: a path to a study.yaml, or what
#'   [ds_config()] returns. It holds a whole study: its id, seed, protocol and
#'   settings.
#'
#' @section What wins:
#' From the last to the first:
#' 1. `params`, `reference` and `seed`, given here;
#' 2. the settings and tables of the study file;
#' 3. the protocol;
#' 4. the defaults.
#'
#' A `protocol` given here stands in for the study file's whole protocol part:
#' the protocol file it names, and every setting and table under `protocol`. The
#' file's id, seed, `conduct` and `findings` stay. A note of the run says so, and
#' another says when the file still sets how many are screened or how long the
#' study runs.
#'
#' @return A `sim_data_run` object: an environment holding the connection
#'   (`con`), the seed, the resolved parameters, the workflows, the step
#'   trace, the elapsed seconds and any `notes`. With a protocol they say what
#'   it asks for that is not simulated, the protocol file's own notes, how
#'   many are screened when you did not say, and the errors planted on purpose (the findings of [ds_params()]),
#'   with their values. What the notes say of the protocol is about it as it was
#'   read, before anything in `params` or `reference` replaced it. In any study
#'   one more says so when `liver_rate` is set and no visit draws the liver tests.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 20, n_sites = 3), seed = 1)
#' r
#' head(ds_table(r, "raw_subj"))
#' ds_close(r)
ds_run <- function(params = list(), seed = 1, workflows = ds_workflows(), con = NULL,
                   max_depth = 12, verbose = FALSE, reference = list(), protocol = NULL, config = NULL) {
  if (!is.null(config)) {
    config <- read_config(config, workflows, with_protocol = is.null(protocol))
    if (missing(seed)) seed <- config$seed
  }
  study <- study_settings(params, reference, protocol, workflows, config)
  run <- new_run(study$values, seed, study$workflows, con, max_depth, verbose)
  run$notes <- c(study$notes, study_notes(run))
  root <- run$root
  DBI::dbExecute(run$con, paste0(
    "CREATE TEMP TABLE _ev_root AS SELECT ",
    sql_quote(root), " AS event_id, CAST(NULL AS VARCHAR) AS parent_id, ",
    sql_quote(root), " AS event_type, CAST(1 AS INTEGER) AS rep, ",
    root_event_dt(run), " AS event_dt, * FROM params"
  ))
  DBI::dbExecute(run$con, paste0(
    "INSERT INTO event_log SELECT 1, event_id, parent_id, event_type, ",
    sql_quote(root), ", event_dt FROM _ev_root"
  ))
  t0 <- Sys.time()
  run_workflow_in(run, root, "_ev_root", depth = 1L, chain = root, n_events = 1)
  run$elapsed <- elapsed_ms(t0) / 1000
  run
}

#' Run one workflow over a table of events
#'
#' For testing a workflow on its own, usually a leaf or an event workflow
#' against a small fixture. Sets up a run as [ds_run()] does (macros, tables,
#' reference tables, the `params` table), then runs workflow `id` once over
#' `events` instead of running the study workflow.
#'
#' Columns of `events`: `event_id` is required. `parent_id`, `event_type` and
#' `rep` are added when missing (`NULL`, the workflow id, and 1). Every run
#' parameter that is not a column of `events` is added as a column, so
#' expressions such as `ev.ae_rate` work as they do in a full run. The
#' events are written to `event_log`. When `events` has no rows the workflow
#' does not run, as with a Call whose event table is empty.
#'
#' @param id Id of the workflow to run.
#' @param events A data frame of events.
#' @inheritParams ds_run
#'
#' @return A `sim_data_run` object.
#' @export
#' @examples
#' ev <- data.frame(
#'   event_id = "p1/ae:1", subjid = "S0001",
#'   event_dt = as.Date("2024-02-01"), entry_lag = 3L, sae_entry_lag = 1L, ae_term_n = 2L,
#'   first_dose_dt = as.Date("2024-01-15"), end_dt = as.Date("2024-12-31"),
#'   end_reason = "completed"
#' )
#' r <- ds_run_workflow("raw_ae", ev)
#' ds_table(r, "raw_ae")
#' ds_close(r)
ds_run_workflow <- function(id, events, params = list(), seed = 1, workflows = ds_workflows(),
                            con = NULL, max_depth = 12, verbose = FALSE) {
  if (!inherits(workflows, "sim_data_workflows")) stop(not_workflows, call. = FALSE)
  if (!id %in% names(workflows$workflows)) {
    stop("Unknown workflow: ", id, call. = FALSE)
  }
  if (!is.data.frame(events) || !"event_id" %in% names(events)) {
    stop("`events` must be a data frame with an event_id column.", call. = FALSE)
  }
  meta <- workflows$workflows[[root_id(workflows)]]$meta
  values <- resolve_params(params, meta$Params %||% list(), meta$ParamSums %||% list())
  run <- new_run(values, seed, workflows, con, max_depth, verbose)
  con <- run$con
  n <- nrow(events)
  if (!"parent_id" %in% names(events)) events$parent_id <- rep(NA_character_, n)
  if (!"event_type" %in% names(events)) events$event_type <- rep(id, n)
  if (!"rep" %in% names(events)) events$rep <- rep(1L, n)
  events$event_id <- as.character(events$event_id)
  events$parent_id <- as.character(events$parent_id)
  events$event_type <- as.character(events$event_type)
  events$rep <- as.integer(events$rep)
  DBI::dbWriteTable(con, "_ev_input_raw", events, temporary = TRUE)
  extra <- setdiff(DBI::dbListFields(con, "params"), names(events))
  DBI::dbExecute(con, paste0(
    "CREATE TEMP TABLE _ev_input AS SELECT e.*",
    if (length(extra)) paste0(", ", paste0("p.", extra, collapse = ", ")) else "",
    " FROM _ev_input_raw e, params p"
  ))
  dt <- if ("event_dt" %in% names(events)) "CAST(event_dt AS DATE)" else "CAST(NULL AS DATE)"
  DBI::dbExecute(con, paste0(
    "INSERT INTO event_log SELECT row_number() OVER (ORDER BY event_id), event_id, parent_id, ",
    "event_type, ", sql_quote(id), ", ", dt, " FROM _ev_input"
  ))
  t0 <- Sys.time()
  # As with a Call, a workflow does not run over an empty event table.
  if (n > 0) run_workflow_in(run, id, "_ev_input", depth = 1L, chain = id, n_events = n)
  run$elapsed <- elapsed_ms(t0) / 1000
  run
}

not_workflows <- "`workflows` must come from ds_workflows()."

# The settings of a study from what it is given, the last to speak winning:
# the defaults, the protocol, the study file (`config`), then `params` and
# `reference`. A protocol given beside a study file stands in for the file's
# whole protocol part: the protocol, settings and tables there. Gives `values`, every parameter, checked; `workflows`, with
# the rows of its reference tables; and `notes`, for a study with a protocol.
# `sized` is FALSE to leave the number of participants as it is.
study_settings <- function(params, reference, protocol, workflows, config = NULL, sized = TRUE) {
  if (!inherits(workflows, "sim_data_workflows")) stop(not_workflows, call. = FALSE)
  notes <- NULL
  stands_in <- !is.null(protocol) && !is.null(config)
  said <- names(params)
  if (stands_in) {
    without <- without_protocol_part(config, workflows)
    if (without$said) {
      notes <- paste(
        "The protocol given in the call stands in for the study file's whole protocol part:",
        "the protocol file it names, and every setting and table there."
      )
    }
    config <- without$config
  }
  protocol <- protocol %||% config$protocol
  if (!is.null(config)) {
    params <- over_params(config$params, params, workflows)
    reference <- over(config$reference, reference %||% list(), "`reference` must be a named list.")
  }
  if (!is.null(protocol)) {
    if (!inherits(protocol, "sim_data_protocol")) protocol <- ds_protocol(protocol, workflows)
    params <- over_params(protocol$params, params, workflows)
    reference <- over(protocol$reference, reference %||% list(), "`reference` must be a named list.")
    notes <- c(notes, protocol$notes)
  }
  workflows <- set_reference(workflows, reference)
  meta <- workflows$workflows[[root_id(workflows)]]$meta
  declared <- meta$Params %||% list()
  values <- resolve_params(params, declared, meta$ParamSums %||% list())
  if (!is.null(protocol)) {
    if (sized && !"n_participants" %in% names(params)) {
      size <- planned_size(values, declared$n_participants$max)
      values$n_participants <- size$n
      notes <- c(notes, size$note)
    }
    if (stands_in) {
      # What the file says of the size and the length still holds, and the
      # protocol's own notes say otherwise.
      from_file <- setdiff(intersect(names(config$params), names(params)), said)
      if ("n_participants" %in% from_file) {
        notes <- c(notes, paste0("The study file sets n_participants, so ", limit_text(values$n_participants), " are screened."))
      }
      set <- intersect(c("months", "study_end"), from_file)
      if (length(set) && !"months" %in% said && identical(values$study_end, "months")) {
        notes <- c(notes, paste0("The study file sets ", set[1L], ", so the study ends at ", limit_text(values$months),
          " months, also when the protocol's last visit is later."))
      }
    }
    notes <- c(notes, planted_errors(values, declared))
  }
  list(values = values, workflows = workflows, notes = notes)
}

# How many a study with a protocol screens when it is not told: as many as
# enroll the number planned, on average.
planned_size <- function(values, most) {
  planned <- limit_text(values$n_planned)
  rate <- values$screen_fail_rate
  if (values$n_planned == 0) {
    return(list(n = values$n_participants, note = paste0(
      "The study has no planned number of participants, so ", limit_text(values$n_participants), " are screened."
    )))
  }
  own <- " Give n_participants, the number to screen."
  if (rate == 1) {
    stop("With a screen_fail_rate of 1 nobody is enrolled, so the ", planned, " participants planned cannot be reached.", own,
      call. = FALSE
    )
  }
  # The margin keeps 90 / (1 - 0.1) at 100 whatever the rounding.
  n <- ceiling(values$n_planned / (1 - rate) * (1 - 1e-9))
  if (n > most) {
    stop("To enroll the ", planned, " participants planned at a screen_fail_rate of ", limit_text(rate), ", ", limit_text(n),
      " would have to be screened, and the most is ", limit_text(most), ".", own,
      call. = FALSE
    )
  }
  list(n = as.integer(n), note = paste0(
    planned, " participants are planned, and a share of ", limit_text(rate), " fails screening, so ", limit_text(n), " are screened. ",
    "That enrolls about the number planned: a few more or fewer, by chance."
  ))
}

# A note on the errors a study plants on purpose, with their values.
planted_errors <- function(values, declared) {
  on <- Filter(function(nm) param_group(declared[[nm]]) == "findings" && is.numeric(values[[nm]]) && values[[nm]] > 0, names(values))
  if (!length(on)) return(NULL)
  said <- paste0(on, " ", vapply(values[on], limit_text, ""), collapse = ", ")
  paste0("Errors planted on purpose, each of which 0 turns off: ", said, ".")
}

# The settings `given` over those of `base`, name by name.
over <- function(base, given, not_named) {
  if (!is.list(given) || is.data.frame(given) || (length(given) && is.null(names(given)))) stop(not_named, call. = FALSE)
  for (nm in names(given)) base[nm] <- given[nm]
  base
}

# The parameters `given` over those of `base`. The last one to speak of the
# study's length decides it: `months` given over a protocol, which asks for
# study_end last_visit, ends the study by months.
over_params <- function(base, given, workflows) {
  out <- over(base, given, "`params` must be a named list.")
  declared <- workflows$workflows[[root_id(workflows)]]$meta$Params
  for (nm in names(declared)) {
    when <- declared[[nm]]$work_out$when
    if (is.null(when)) next
    other <- names(when)
    if (nm %in% names(given) && !other %in% names(given)) out[[other]] <- NULL
    if (!nm %in% names(given) && identical(given[[other]], when[[1]])) out[[nm]] <- NULL
  }
  out
}

# A run ready to start: `values` are the parameters as resolve_params() gives them.
new_run <- function(values, seed, workflows, con, max_depth, verbose) {
  if (length(seed) != 1L || is.na(seed) || !(is.numeric(seed) || is.character(seed))) {
    stop("`seed` must be one number or one string.", call. = FALSE)
  }
  if (is.character(seed) && !storable(seed)) stop("`seed` holds a character that cannot be stored.", call. = FALSE)
  if (is.character(seed) && nchar(seed) > 10000L) {
    stop("A text `seed` must be at most 10,000 characters long.", call. = FALSE)
  }
  if (is.numeric(seed) && seed != round(seed)) {
    stop("A numeric `seed` must be a whole number.", call. = FALSE)
  }
  # Larger numbers are not all exact as doubles, so the same written seed
  # could name different studies in R and in JavaScript.
  if (is.numeric(seed) && abs(seed) > 2^53) {
    stop("A numeric `seed` must be at most 2^53 in size; give a larger seed as a string.", call. = FALSE)
  }
  root <- root_id(workflows)

  if (is.null(con)) {
    con <- if ("shared_home" %in% names(formals(duckdb::duckdb))) {
      DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
    } else {
      DBI::dbConnect(duckdb::duckdb())
    }
    # A run that does not start leaves no database open.
    started <- FALSE
    on.exit(if (!started) DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    # Before any SQL of a workflow: no file, no other host, no extension fetched.
    # The database cannot turn this on again. The Demo page does the same.
    DBI::dbExecute(con, "SET enable_external_access = false")
  }

  run <- new.env(parent = emptyenv())
  run$con <- con
  run$seed <- if (is.numeric(seed)) format(seed, scientific = FALSE, trim = TRUE) else seed
  run$params <- values
  run$workflows <- workflows
  run$root <- root
  run$max_depth <- as.integer(max_depth)
  run$verbose <- isTRUE(verbose)
  run$trace <- list()
  run$n_trace <- 0L
  run$ev_counter <- 0L
  class(run) <- "sim_data_run"

  load_macros(con, run$seed)
  create_tables(con, workflows)
  lit <- vapply(names(values), function(nm) param_literal(values[[nm]]), character(1))
  DBI::dbExecute(con, paste0(
    "CREATE TABLE params AS SELECT ",
    if (length(lit)) paste(lit, "AS", names(lit), collapse = ", ") else "1 AS no_params"
  ))
  # The checks come first: they are what says that a plan cannot be followed.
  check_reference(con, workflows)
  work_out_params(run, workflows$workflows[[root]]$meta$Params)
  started <- TRUE
  run
}

# The root event's date: the start_dt parameter when there is one.
root_event_dt <- function(run) {
  if ("start_dt" %in% names(run$params)) "CAST(start_dt AS DATE)" else "CAST(NULL AS DATE)"
}

resolve_params <- function(params, declared, sums = list()) {
  if (!is.list(params) || (length(params) && is.null(names(params)))) {
    stop("`params` must be a named list.", call. = FALSE)
  }
  unknown <- sort_c(setdiff(names(params), names(declared)))
  if (length(unknown)) {
    stop("Unknown parameter(s): ", brief(paste(unknown, collapse = ", "), 1000L),
      ". See ds_params().",
      call. = FALSE
    )
  }
  out <- list()
  for (nm in names(declared)) {
    d <- declared[[nm]]
    v <- if (nm %in% names(params)) params[[nm]] else d$default
    type <- d$type %||% "string"
    if (length(v) != 1L || is.na(v)) {
      stop("Parameter ", nm, " must be one value.", call. = FALSE)
    }
    # The JavaScript engine (resolveParams) accepts and rejects the same
    # values with the same messages.
    v <- switch(type,
      integer = {
        if (!is.numeric(v) || !is.finite(v) || v != round(v) || abs(v) > .Machine$integer.max) {
          stop("Parameter ", nm, " must be a whole number (at most 2147483647 in size).", call. = FALSE)
        }
        as.integer(v)
      },
      number = {
        if (!is.numeric(v) || !is.finite(v)) stop("Parameter ", nm, " must be a finite number.", call. = FALSE)
        as.numeric(v)
      },
      date = parse_date_param(v, nm),
      string = {
        if (!is.character(v)) stop("Parameter ", nm, " must be a string.", call. = FALSE)
        if (!storable(v)) stop("Parameter ", nm, " holds a character that cannot be stored.", call. = FALSE)
        if (length(d$values) && !v %in% d$values) {
          stop("Parameter ", nm, " must be ", either(d$values), ".", call. = FALSE)
        }
        v
      },
      stop("Parameter ", nm, " has unknown type '", type, "'.", call. = FALSE)
    )
    problem <- range_problem(v, d$min, d$max)
    if (!is.null(problem)) stop("Parameter ", nm, " ", problem, call. = FALSE)
    out[[nm]] <- v
  }
  for (nm in names(declared)) {
    if (nm %in% names(params) && is_worked_out(declared[[nm]], out)) {
      when <- declared[[nm]]$work_out$when
      stop("Parameter ", nm, " is worked out when ", names(when), " is ", when[[1]], ", so give one of the two, not both.",
        call. = FALSE
      )
    }
    # A default is cut to the other parameter; a value given is not moved.
    most <- declared[[nm]]$at_most
    if (is.null(most) || is.null(out[[most]]) || is_worked_out(declared[[most]], out) || out[[nm]] <= out[[most]]) next
    if (nm %in% names(params)) {
      stop("Parameter ", nm, " (", limit_text(out[[nm]]), ") must be at most ", most, " (", limit_text(out[[most]]), ").",
        call. = FALSE
      )
    }
    out[[nm]] <- out[[most]]
  }
  for (s in sums) {
    nms <- as.character(unlist(s$params))
    # The margin keeps shares such as 0.7 and 0.3 from failing on rounding.
    if (sum(unlist(out[nms])) > s$max + 1e-9) {
      stop("Parameters ", paste(nms, collapse = " and "), " must add up to at most ",
        limit_text(s$max), ".", call. = FALSE)
    }
  }
  out
}

# Whether the parameter declared as `d` is worked out by its SELECT, given the
# values of the others (see work_out_params()).
is_worked_out <- function(d, values) {
  when <- d$work_out$when
  !is.null(when) && identical(values[[names(when)]], when[[1]])
}

# The texts a parameter may be, in words: "a or b", "a, b or c".
either <- function(x) {
  last <- length(x)
  if (last < 3L) paste(x, collapse = " or ") else paste(paste(x[-last], collapse = ", "), "or", x[[last]])
}

# What is wrong with a value outside its declared limits (either may be
# missing), or NULL when it is within them. A value is refused, never moved
# to the nearest limit.
range_problem <- function(v, min = NULL, max = NULL) {
  as_v <- function(x) if (inherits(v, "Date")) as.Date(x) else x
  if ((is.null(min) || v >= as_v(min)) && (is.null(max) || v <= as_v(max))) {
    return(NULL)
  }
  if (is.null(max)) {
    paste0("must be at least ", limit_text(min), ".")
  } else if (is.null(min)) {
    paste0("must be at most ", limit_text(max), ".")
  } else {
    paste0("must be from ", limit_text(min), " to ", limit_text(max), ".")
  }
}

# A limit as JavaScript writes the same number (100000, not 1e+05).
limit_text <- function(x) if (is.numeric(x)) format(x, scientific = FALSE, trim = TRUE, digits = 15) else as.character(x)

# A date parameter: a Date, or text written YYYY-MM-DD that names a real day.
parse_date_param <- function(v, nm) {
  if (inherits(v, "Date")) {
    return(v)
  }
  ok <- is.character(v) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)
  x <- if (ok) as.Date(v, format = "%Y-%m-%d") else NA
  if (is.na(x) || format(x, "%Y-%m-%d") != v) {
    stop("Parameter ", nm, " must be a date (YYYY-MM-DD).", call. = FALSE)
  }
  x
}

param_literal <- function(v) {
  if (inherits(v, "Date")) {
    paste0("CAST(", sql_quote(format(v, "%Y-%m-%d")), " AS DATE)")
  } else if (is.integer(v)) {
    paste0("CAST(", v, " AS INTEGER)")
  } else if (is.numeric(v)) {
    paste0("CAST(", format(v, digits = 17, scientific = FALSE), " AS DOUBLE)")
  } else {
    sql_quote(v)
  }
}

# A parameter that declares `work_out` is worked out by its SELECT, from the
# other parameters and the reference tables, when the parameter named in
# `when` has the value given there.
work_out_params <- function(run, declared) {
  for (nm in names(declared)) {
    if (!is_worked_out(declared[[nm]], run$params)) next
    type <- if (declared[[nm]]$type == "integer") "INTEGER" else "DOUBLE"
    DBI::dbExecute(run$con, paste0("UPDATE params SET ", nm, " = CAST((", trimws(declared[[nm]]$work_out$sql), ") AS ", type, ")"))
    run$params[[nm]] <- DBI::dbGetQuery(run$con, paste0("SELECT ", nm, " AS v FROM params"))$v[[1]]
  }
  invisible(NULL)
}

# What the study says about its settings: the sentences its `Notes` select.
study_notes <- function(run) {
  sql <- run$workflows$workflows[[run$root]]$meta$Notes
  notes <- unlist(lapply(sql, function(s) DBI::dbGetQuery(run$con, s)[[1]]))
  if (length(notes)) one_line(notes)
}

load_macros <- function(con, seed) {
  f <- system.file("sql", "macros.sql", package = "sim.data")
  sql <- paste(readLines(f, warn = FALSE), collapse = "\n")
  sql <- gsub("{{seed}}", gsub("'", "''", seed, fixed = TRUE), sql, fixed = TRUE)
  for (s in sql_split(sql)) DBI::dbExecute(con, s)
  invisible(NULL)
}

create_tables <- function(con, workflows) {
  DBI::dbExecute(con, paste(
    "CREATE TABLE event_log (seq BIGINT, event_id VARCHAR, parent_id VARCHAR,",
    "event_type VARCHAR, workflow VARCHAR, event_dt DATE)"
  ))
  for (tb in c(workflows$tables, workflows$run_tables)) {
    cols <- vapply(tb$columns, function(c) paste(c$name, c$type), character(1))
    DBI::dbExecute(con, paste0(
      "CREATE TABLE ", tb$name, " (",
      paste(c(cols, "event_id VARCHAR", if (!isTRUE(tb$run_only)) "entered_dt DATE"), collapse = ", "), ")"
    ))
  }
  for (ref in workflows$reference) {
    cols <- vapply(ref$columns, function(c) paste(c$name, c$type), character(1))
    DBI::dbExecute(con, paste0("CREATE TABLE ", ref$name, " (", paste(cols, collapse = ", "), ")"))
    if (length(ref$rows)) {
      rows <- vapply(ref$rows, function(r) {
        v <- vapply(seq_along(r), function(i) {
          x <- r[[i]]
          if (is.null(x)) "NULL" else paste0("CAST(", sql_quote(x), " AS ", ref$columns[[i]]$type, ")")
        }, character(1))
        paste0("(", paste(v, collapse = ", "), ")")
      }, character(1))
      DBI::dbExecute(con, paste0("INSERT INTO ", ref$name, " VALUES ", paste(rows, collapse = ", ")))
    }
  }
  invisible(NULL)
}

#' @export
print.sim_data_run <- function(x, ...) {
  if (!DBI::dbIsValid(x$con)) {
    cat("<sim_data_run> (closed)\n")
    return(invisible(x))
  }
  cat("<sim_data_run> seed", one_line(x$seed), "\n")
  p <- vapply(x$params, function(v) format(v), character(1))
  cat(" params:", paste0(names(p), " = ", one_line(p), collapse = ", "), "\n")
  counts <- vapply(names(x$workflows$tables), function(t) {
    as.numeric(DBI::dbGetQuery(x$con, paste0("SELECT count(*) AS n FROM ", t))$n[[1]])
  }, numeric(1))
  n_ev <- DBI::dbGetQuery(x$con, "SELECT count(*) AS n FROM event_log")$n[[1]]
  cat(" events:", n_ev, "\n")
  cat(" tables:", paste0(names(counts), " ", counts, collapse = ", "), "\n")
  if (!is.null(x$elapsed)) {
    cat(sprintf(" ran in %.2f s, %d traced statements\n", x$elapsed, x$n_trace))
  }
  if (length(x$notes)) cat(" notes:", length(x$notes), "(see $notes)\n")
  invisible(x)
}

#' Close a run's database
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @return `NULL`, invisibly.
#' @export
ds_close <- function(run) {
  if (DBI::dbIsValid(run$con)) DBI::dbDisconnect(run$con, shutdown = TRUE)
  invisible(NULL)
}

#' Read a whole table from a run
#'
#' Returns every row a run made in one table, including the engine's columns
#' `event_id` and `entered_dt` and any internal columns. Use [ds_snapshot()]
#' for the raw tables as they stood on a date. A row with no `entered_dt` was
#' never entered: it happened at a site that does not write everything down
#' (see `site_traits` in [ds_reference()]), and no snapshot has it. Three
#' tables belong to the run and are in no snapshot either: `site_profile`, how
#' each site was made; `arm_profile`, each arm's share of the randomization,
#' what `arm_effects` makes of its rates (all adverse events, leaving early,
#' liver signal), and which arms have any effect; and `liver_course`, the participants
#' given a liver signal. Effects on a score, a lab test, an ECG measure or one
#' event term are the rows of `arm_effects` themselves.
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @param table Table name, for example `"raw_ae"`, `"event_log"`,
#'   `"site_profile"` or a reference table.
#' @return A data frame ordered by `event_id` and then every column.
#' @export
ds_table <- function(run, table) {
  known <- c(
    names(run$workflows$tables), names(run$workflows$run_tables), "event_log", "params",
    vapply(run$workflows$reference, function(r) r$name, character(1))
  )
  if (!table %in% known) stop("Unknown table: ", table, call. = FALSE)
  cols <- DBI::dbListFields(run$con, table)
  order <- if (table == "event_log") "seq" else paste(unique(c(intersect("event_id", cols), cols)), collapse = ", ")
  DBI::dbGetQuery(run$con, paste0("SELECT * FROM ", table, " ORDER BY ", order))
}

#' The event log of a run
#'
#' One row per event (the study, each site, participant, enrollment, adverse
#' event, ...): its id, its parent's id, its type, the workflow that ran over
#' it and its date. `seq` orders the events: by batch, and within a batch by
#' event id.
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @return A data frame.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 5, n_sites = 2), seed = 1)
#' head(ds_event_log(r))
#' ds_close(r)
ds_event_log <- function(run) {
  DBI::dbGetQuery(run$con, "SELECT * FROM event_log ORDER BY seq")
}

#' The step trace of a run
#'
#' One row per statement the run executed: the workflow, the event batch it
#' ran over (`batch`, the event table, and `events`, its rows), the call
#' depth, the step, the step kind (`Sql` or `Call`), the called workflow (for
#' a Call), the statement, the rows it changed (for a Call: the events the
#' callee ran over) and how long it took in milliseconds.
#'
#' @param run A `sim_data_run` from [ds_run()].
#' @return A data frame.
#' @export
#' @examples
#' r <- ds_run(list(n_participants = 5, n_sites = 2), seed = 1)
#' tr <- ds_trace(r)
#' tr[, c("workflow", "step", "kind", "rows")]
#' ds_close(r)
ds_trace <- function(run) {
  tr <- run$trace[seq_len(run$n_trace)]
  empty <- data.frame(
    seq = integer(), workflow = character(), batch = character(), events = numeric(),
    depth = integer(), step = character(), kind = character(), target = character(),
    statement = character(), rows = numeric(), ms = numeric(), stringsAsFactors = FALSE
  )
  if (!length(tr)) {
    return(empty)
  }
  out <- lapply(names(empty), function(nm) {
    v <- lapply(tr, `[[`, nm)
    unlist(v, use.names = FALSE)
  })
  names(out) <- names(empty)
  as.data.frame(out, stringsAsFactors = FALSE)
}
