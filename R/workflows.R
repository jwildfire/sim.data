#' Load and validate the workflow files
#'
#' Reads every YAML file under `path`, one folder per level
#' (`study`, `site`, `participant`, `event`, `leaf`, `snapshot`, and
#' `reference` for plain reference rows), and checks them before anything
#' runs:
#'
#' * workflow ids are unique and equal the file names;
#' * every step is `sim.data::Sql` or `sim.data::Call` with known parameters
#'   (the names of datasim 0.1.x, `datasim::Sql` and `datasim::Call`, are
#'   still accepted in this release: they are rewritten to the new names with
#'   a deprecation warning);
#' * every called workflow exists;
#' * the declared `Reads`, `Appends`, `Calls` (and, for snapshot
#'   workflows, `Creates`) in `meta` equal
#'   what the SQL and the steps actually do, so the declared graph cannot
#'   drift from the code, and every table read is a known one;
#' * a table marked `run_only: true` has no gsm name: it is kept with the run
#'   and is in no snapshot;
#' * the names and SQL a table declares for snapshots with gsm's names (`gsm`,
#'   `sql_gsm` and `only_gsm`, see [ds_snapshot()]) are names, each once in the
#'   table, and SQL that is one expression over known tables. One that is only a
#'   name is a column of the table; a column that a longer one misspells is found
#'   when the snapshot is taken, and so is a value that is not of the column's type;
#' * a table marked `optional: true` is left out of the snapshots of a run that
#'   has no row of it, at any date;
#' * only a leaf appends to its own table, always with
#'   `INSERT INTO <table> BY NAME`;
#' * a Call's `from` does not use a name the Call itself uses (`ev`, `rep`,
#'   `parent_rep` or a name starting with `_`);
#' * no SQL uses the common sources of results that depend on anything
#'   other than the seed, the event ids and the draw names: random numbers
#'   (`random()`, `setseed()`), the clock (`now()`, `current_date`,
#'   `transaction_timestamp()`, ...), `uuid()`, sequences, `hash()`,
#'   unordered picks (`any_value()`, `first()`, `arg_max()`, `mode()`, ...),
#'   samples, approximate aggregates, window functions or list and string
#'   aggregates without `ORDER BY`, named windows, `LIMIT` or `DISTINCT ON`
#'   without `ORDER BY`, file reads, session statements (`COPY`, `ATTACH`,
#'   `SET`, ...) and functions called by a quoted name. The check reads the
#'   text, so it is not a proof: of the tables after `FROM` or `JOIN` it sees
#'   the first only, not one after a comma. What reads a file past it stops in
#'   the database [ds_run()] opens, which cannot reach files;
#' * workr would not rewrite a parameter: no parameter text equals a meta
#'   key, a step output, `lMeta`, `lData` or `lSpec`, or starts with
#'   `expr(`.
#'
#' @param path Folder holding the workflow files. Defaults to the workflows
#'   shipped with the package, which are read once a session and again when a
#'   file changes. Any other folder is read at every call.
#'
#' @return A `sim_data_workflows` object: a list with `workflows` (named list
#'   of workflows), `tables` (declared leaf tables), `reference` (reference
#'   tables with their rows) and `path`.
#' @export
#' @examples
#' wf <- ds_workflows()
#' names(wf$workflows)
ds_workflows <- function(path = system.file("workflows", package = "sim.data")) {
  if (!nzchar(path) || !dir.exists(path)) {
    stop("Workflow folder not found: ", path, call. = FALSE)
  }
  files <- list.files(path, pattern = "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
  files <- sort_c(files)
  if (length(files) == 0L) {
    stop("No workflow files found in ", path, call. = FALSE)
  }
  # The package's own folder is read once a session, and again when one of its
  # files changes. A folder of the caller's is read every time.
  own <- identical(normalizePath(path), normalizePath(system.file("workflows", package = "sim.data"), mustWork = FALSE))
  now <- if (own) contents(files)
  if (own && identical(shipped$files, now)) return(shipped$workflows)

  problems <- character()
  workflows <- list()
  reference <- list()
  tables <- list()
  run_tables <- list()
  renamed <- list()

  for (f in files) {
    id <- sub("\\.ya?ml$", "", basename(f))
    level <- basename(dirname(f))
    text <- paste(readLines(f, warn = FALSE), collapse = "\n")
    wf <- tryCatch(yaml::yaml.load(text), error = function(e) e)
    if (inherits(wf, "error")) {
      problems <- c(problems, sprintf("%s: not valid YAML (%s)", id, conditionMessage(wf)))
      next
    }
    meta <- wf$meta
    if (is.null(meta) || is.null(meta$ID) || is.null(meta$Type)) {
      problems <- c(problems, sprintf("%s: meta needs ID and Type", id))
      next
    }
    if (!identical(meta$ID, id)) {
      problems <- c(problems, sprintf("%s: meta$ID is '%s' but the file is %s", id, meta$ID, basename(f)))
    }
    if (!level %in% c(workflow_levels, "reference")) {
      problems <- c(problems, sprintf(
        "%s: folder '%s' is not a level (use one of %s, reference)", id, level,
        paste(workflow_levels, collapse = ", ")
      ))
      next
    }
    if (!identical(meta$Type, level)) {
      problems <- c(problems, sprintf("%s: meta$Type is '%s' but the file is in folder '%s'", id, meta$Type, level))
    }
    if (!is_ident(id)) {
      problems <- c(problems, sprintf("%s: ids are lower case letters, digits and _", id))
    }
    if (!is.null(workflows[[id]]) || !is.null(reference[[id]])) {
      problems <- c(problems, sprintf("%s: id used by more than one file", id))
      next
    }
    wf$level <- level
    wf$file <- f
    wf$yaml <- text
    up <- upgrade_step_names(wf$steps)
    wf$steps <- up$steps
    if (length(up$old)) renamed[[id]] <- up$old

    if (level == "reference") {
      tb <- check_table(wf$table, id, reference = TRUE)
      problems <- c(problems, tb$problems)
      ref <- tb$table
      ref$rows <- wf$rows
      if (!is.null(ref$name)) {
        bad <- vapply(wf$rows, function(r) length(r) != length(ref$columns), logical(1))
        if (any(bad)) {
          problems <- c(problems, sprintf("%s: every row needs %d values", id, length(ref$columns)))
        }
      }
      ref$id <- id
      ref$description <- meta$Description
      ref$checks <- vapply(wf$checks, function(x) if (is.character(x)) trimws(x)[[1]] else "", character(1))
      reference[[id]] <- ref
      next
    }

    if (level == "leaf" && is.null(wf$table)) {
      problems <- c(problems, sprintf("%s: a leaf declares the table it appends in a `table:` block", id))
    }
    if (level != "leaf" && !is.null(wf$table)) {
      problems <- c(problems, sprintf("%s: only a leaf declares a `table:` block", id))
    }
    if (!is.null(wf$table)) {
      tb <- check_table(wf$table, id, reference = FALSE)
      problems <- c(problems, tb$problems)
      if (!is.null(tb$table$name)) {
        tb$table$leaf <- id
        if (!is.null(tb$table$optional) && (!isTRUE(tb$table$optional) || !is.null(tb$table$run_only))) {
          problems <- c(problems, sprintf("%s: optional can only be true, for a table that snapshots have", id))
        }
        if (is.null(tb$table$run_only)) {
          tables[[tb$table$name]] <- tb$table
        } else {
          # A table of the run, not of the study: no snapshot has it.
          if (!isTRUE(tb$table$run_only) || !is.null(tb$table$gsm)) {
            problems <- c(problems, sprintf("%s: run_only can only be true, for a table with no gsm name", id))
          }
          run_tables[[tb$table$name]] <- tb$table
        }
      }
    }
    workflows[[id]] <- wf
  }

  ref_names <- vapply(reference, function(r) r$name %||% "", character(1))
  created <- unique(unlist(lapply(workflows, function(w) {
    unlist(lapply(step_sql(w), function(x) sql_creates(x$sql)))
  })))
  known <- unique(c(
    names(tables), names(run_tables), paste0("out_", names(tables)), ref_names, created, "ev", "event_log", "params"
  ))

  for (id in names(workflows)) {
    problems <- c(problems, check_workflow(workflows[[id]], id, names(workflows), known, c(tables, run_tables)))
  }
  for (tb in tables) problems <- c(problems, check_gsm(tb, known))
  # SQL that runs before the workflows: the checks of reference tables, the
  # `work_out` of parameters and the study's `Notes`.
  bad_select <- function(sql) {
    c(
      if (!grepl("^\\s*(select|with)\\b", sql, ignore.case = TRUE)) "something other than SELECT",
      if (length(sql_split(sql)) > 1L) "more than one statement",
      sql_forbidden(sql), setdiff(sql_tables(sql), c(ref_names, "params"))
    )
  }
  for (id in names(reference)) {
    for (sql in reference[[id]]$checks) {
      bad <- bad_select(sql)
      if (length(bad)) problems <- c(problems, sprintf("%s: a check uses %s", id, paste(bad, collapse = ", ")))
    }
  }
  dup <- names(which(table(c(names(tables), names(run_tables), ref_names)) > 1))
  if (length(dup)) {
    problems <- c(problems, sprintf("table '%s' is declared more than once", dup))
  }
  lv <- vapply(workflows, function(w) w$level, character(1))
  if (sum(lv == "study") != 1L) {
    problems <- c(problems, sprintf("expected exactly one workflow of Type study, found %d", sum(lv == "study")))
  } else {
    study_meta <- workflows[[names(lv)[lv == "study"]]]$meta
    problems <- c(problems, check_params(study_meta$Params), check_param_sums(study_meta$ParamSums, study_meta$Params))
    for (sql in study_meta$Notes) {
      bad <- if (is.character(sql)) bad_select(sql) else "something other than SELECT"
      if (length(bad)) problems <- c(problems, sprintf("study: a note uses %s", paste(bad, collapse = ", ")))
    }
    declared <- study_meta$Params
    for (nm in names(declared)) {
      rule <- if (is.list(declared[[nm]])) declared[[nm]]$work_out
      if (is.null(rule)) next
      other <- names(rule$when)
      if (length(other) != 1L || !is.character(rule$sql) || !isTRUE(rule$when[[1]] %in% declared[[other]]$values)) {
        problems <- c(problems, sprintf(
          "study: the work_out of parameter %s needs sql, and when: the one value of another parameter that turns it on", nm
        ))
        next
      }
      bad <- c(if (!isTRUE(declared[[nm]]$type %in% c("integer", "number"))) "a type other than integer or number",
               bad_select(rule$sql))
      if (length(bad)) {
        problems <- c(problems, sprintf("study: the work_out of parameter %s uses %s", nm, paste(bad, collapse = ", ")))
      }
    }
  }

  warn_step_names(renamed)

  if (length(problems)) {
    stop(
      "Workflow validation failed:\n",
      paste0("  - ", problems, collapse = "\n"),
      call. = FALSE
    )
  }

  out <- structure(
    list(workflows = workflows, tables = tables, run_tables = run_tables, reference = reference, path = path),
    class = "sim_data_workflows"
  )
  if (own) {
    shipped$workflows <- out
    shipped$files <- now
  }
  out
}

# The package's own workflows as last read, with what their files held
# (ds_workflows()).
shipped <- new.env(parent = emptyenv())
# Not the sizes and times of the files: some file systems count whole seconds,
# and an edit may keep both.
contents <- function(files) sapply(files, function(f) readBin(f, "raw", file.size(f)), simplify = FALSE)

#' @export
print.sim_data_workflows <- function(x, ...) {
  lv <- vapply(x$workflows, function(w) w$level, character(1))
  cat("<sim_data_workflows>", length(x$workflows), "workflows,",
      length(x$tables), "tables,", length(x$reference),
      if (length(x$run_tables)) paste("reference tables,", length(x$run_tables), "tables of the run only\n") else "reference tables\n")
  for (l in unique(lv)) {
    cat(sprintf("  %-12s %s\n", l, paste(names(lv)[lv == l], collapse = ", ")))
  }
  invisible(x)
}

workflow_levels <- c("study", "site", "participant", "event", "leaf", "snapshot")

param_types <- c("integer", "number", "date", "string")
param_keys <- c("group", "type", "default", "min", "max", "values", "at_most", "work_out", "label", "unit", "description")
# The parts of a study file that a setting can be in (see ds_config()): what
# the protocol says, how the trial is assumed to go, and problems planted on
# purpose.
setting_groups <- c("protocol", "conduct", "findings")
param_group <- function(d) d$group %||% "conduct"
table_group <- function(ref) ref$group %||% "protocol"
bad_group <- function(group, what) {
  if (is.null(group) || isTRUE(group %in% setting_groups)) return(character())
  sprintf("%s has the group '%s' (use one of %s)", what, paste(group, collapse = " "), paste(setting_groups, collapse = ", "))
}
# What a setting is called where people read it, and what its numbers count.
bad_words <- function(d, what) {
  problems <- character()
  for (key in intersect(c("label", "unit"), names(d))) {
    x <- d[[key]]
    if (is.character(x) && length(x) == 1L && !is.na(x) && nchar(x) <= 60L && !is_blank(x) && identical(x, one_line(x))) next
    problems <- c(problems, sprintf("%s needs a %s that is one line of text, of at most 60 characters", what, key))
  }
  problems
}
column_keys <- c("name", "type", "gsm", "sql_gsm", "internal", "description")
reference_column_keys <- c("name", "type", "optional", "number_rows", "label", "unit", "description")

# A key a map does not take. Mostly this is the end of a description: YAML
# cuts text without quotes at a comma inside { }.
unknown_keys <- function(x, known, what) {
  extra <- setdiff(names(x), known)
  if (!is.list(x) || !length(extra)) return(character())
  sprintf("%s has an unknown key '%s' (put a description that has a comma in quotes)", what, extra)
}

check_params <- function(p) {
  problems <- character()
  if (is.null(p)) {
    return(problems)
  }
  if (!is.list(p) || is.null(names(p))) {
    return("study: meta$Params must be a map of name: {type, default, description}")
  }
  for (nm in names(p)) {
    d <- p[[nm]]
    if (!is_ident(nm)) problems <- c(problems, sprintf("study: parameter name '%s' is not lower case", nm))
    problems <- c(problems, unknown_keys(d, param_keys, paste0("study: parameter ", nm)))
    if (is.list(d)) problems <- c(problems, bad_group(d$group, paste0("study: parameter ", nm)), bad_words(d, paste0("study: parameter ", nm)))
    if (!is.list(d) || is.null(d$default)) {
      problems <- c(problems, sprintf("study: parameter %s needs a default", nm))
      next
    }
    if (!(d$type %||% "string") %in% param_types) {
      problems <- c(problems, sprintf("study: parameter %s has type '%s' (use one of %s)", nm,
                                      d$type, paste(param_types, collapse = ", ")))
      next
    }
    problems <- c(problems, check_limits(nm, d))
    if (!is.null(d$values) && !(identical(d$type %||% "string", "string") && isTRUE(d$default %in% d$values))) {
      problems <- c(problems, sprintf("study: parameter %s lists values, so it must be a string with its default among them", nm))
    }
    if (!is.null(d$at_most) && !(isTRUE(d$at_most %in% names(p)) && d$type %in% c("integer", "number") &&
                                 identical(p[[d$at_most]]$type, d$type) && isTRUE(d$default <= p[[d$at_most]]$default))) {
      problems <- c(problems, sprintf(
        "study: the at_most of parameter %s must be another number parameter of its type, with a default no smaller", nm
      ))
    }
  }
  if (any(names(p) %in% c(event_cols, "event_dt", "no_params"))) {
    problems <- c(problems, "study: parameters may not be named event_id, parent_id, event_type, rep or event_dt")
  }
  problems
}

# The optional min and max of a parameter: of its own type, in order, with
# the default between them.
check_limits <- function(nm, d) {
  limits <- d[intersect(c("min", "max"), names(d))]
  if (!length(limits)) {
    return(character())
  }
  type <- d$type %||% "string"
  if (type == "string") {
    return(sprintf("study: parameter %s is a string, so it takes no min or max", nm))
  }
  ok <- vapply(limits, function(x) {
    !is.null(tryCatch(resolve_params(list(), list(limit = list(type = type, default = x))), error = function(e) NULL))
  }, logical(1))
  if (!all(ok)) {
    return(sprintf("study: parameter %s has a min or max that is not of type %s", nm, type))
  }
  declared <- list(d)
  names(declared) <- nm
  bad <- tryCatch({
    resolve_params(list(), declared)
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(bad)) sprintf("study: the default of a parameter is not allowed: %s", bad) else character()
}

# meta$ParamSums: groups of number parameters whose sum has a max.
check_param_sums <- function(sums, p) {
  if (is.null(sums)) {
    return(character())
  }
  number <- names(p)[vapply(p, function(d) is.list(d) && identical(d$type, "number"), logical(1))]
  ok <- is.list(sums) && all(vapply(sums, function(s) {
    nms <- if (is.list(s)) as.character(unlist(s$params)) else character()
    length(nms) > 1L && all(nms %in% number) && is.numeric(s$max) && length(s$max) == 1L
  }, logical(1)))
  if (!ok) {
    return("study: each entry of meta$ParamSums needs params (two or more declared number parameters) and a max")
  }
  bad <- tryCatch({
    resolve_params(list(), p, sums)
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(bad) && grepl("add up", bad)) paste("study: the defaults are not allowed:", bad) else character()
}

column_types <- c("VARCHAR", "INTEGER", "DOUBLE", "DATE", "TIMESTAMP", "BOOLEAN")

check_table <- function(tb, id, reference) {
  problems <- character()
  if (is.null(tb) || is.null(tb$name) || !is_ident(tb$name)) {
    return(list(problems = sprintf("%s: table needs a lower case name", id), table = list()))
  }
  cols <- tb$columns
  if (length(cols) && !(is.list(cols) && all(vapply(cols, is.list, logical(1))))) {
    return(list(problems = sprintf("%s: the columns of table %s are not a list of {name, type}", id, tb$name), table = list()))
  }
  if (!length(cols)) {
    problems <- c(problems, sprintf("%s: table %s has no columns", id, tb$name))
  }
  nm <- vapply(cols, function(c) c$name %||% "", character(1))
  ty <- vapply(cols, function(c) toupper(c$type %||% ""), character(1))
  if (!all(vapply(nm, is_ident, logical(1)))) {
    problems <- c(problems, sprintf("%s: column names are lower case letters, digits and _", id))
  }
  if (anyDuplicated(nm)) {
    problems <- c(problems, sprintf("%s: duplicate column names", id))
  }
  for (i in seq_along(cols)) {
    problems <- c(problems, unknown_keys(cols[[i]], if (reference) reference_column_keys else column_keys,
                                         sprintf("%s: column %s", id, nm[[i]])), bad_words(cols[[i]], sprintf("%s: column %s", id, nm[[i]])))
  }
  bad <- !ty %in% column_types
  if (any(bad)) {
    problems <- c(problems, sprintf("%s: column %s has type '%s' (use one of %s)", id, nm[bad],
                                    ty[bad], paste(column_types, collapse = ", ")))
  }
  problems <- c(problems, bad_group(tb$group, sprintf("%s: table %s", id, tb$name)), bad_words(tb, sprintf("%s: table %s", id, tb$name)))
  if (!reference && any(nm %in% c("event_id", "entered_dt"))) {
    problems <- c(problems, sprintf("%s: event_id and entered_dt are added by the engine", id))
  }
  for (i in seq_along(cols)) cols[[i]]$type <- ty[[i]]
  tb$columns <- cols
  # By [[ ]]: `$` would also take a key that only starts like this one.
  if (!reference && !is.null(tb[["only_gsm"]])) {
    more <- check_table(list(name = tb$name, columns = tb[["only_gsm"]]), id, reference)
    problems <- c(problems, more$problems)
    tb[["only_gsm"]] <- more$table$columns
    if (any(vapply(tb[["only_gsm"]], function(c) !is.null(c$internal), logical(1)))) {
      problems <- c(problems, sprintf("%s: a column of only_gsm is there to be shown, so it takes no internal", id))
    }
  }
  list(problems = problems, table = tb)
}

# What a table declares for ds_snapshot(names = "gsm").
check_gsm <- function(tb, known) {
  problems <- character()
  nm <- lapply(snapshot_columns(tb, "gsm"), `[[`, "name")
  ok <- vapply(nm, function(x) is.character(x) && is_ident(tolower(x)), logical(1))
  if (!all(ok)) problems <- sprintf("%s: a gsm name is letters, digits and _", tb$leaf)
  taken <- tolower(unlist(nm[ok]))
  if (anyDuplicated(taken) || any(taken %in% c("event_id", "entered_dt"))) {
    problems <- c(problems, sprintf("%s: two columns of a snapshot with gsm's names have one name", tb$leaf))
  }
  for (sql in lapply(c(tb$columns, tb[["only_gsm"]]), `[[`, "sql_gsm")) {
    if (is.null(sql)) next
    bad <- if (!is.character(sql) || length(sql) != 1L || !sql_one_expression(sql)) {
      "something other than one expression"
    } else {
      c(sql_forbidden(sql), setdiff(sql_tables(sql), known))
    }
    if (length(bad)) problems <- c(problems, sprintf("%s: a sql_gsm uses %s", tb$leaf, paste(bad, collapse = ", ")))
  }
  # What is a name and nothing more has to be a column of the table.
  from <- Filter(is_ident, lapply(snapshot_columns(tb, "gsm"), function(c) if (is.character(c$sql)) tolower(trimws(c$sql))))
  own <- c(unlist(lapply(tb$columns, `[[`, "name")), "event_id", "entered_dt", "null", "true", "false")
  c(problems, sprintf("%s: gsm's names take the column %s, which the table does not have", tb$leaf, setdiff(unlist(from), own)))
}

step_params <- list(
  "sim.data::Sql" = c("sql", "when"),
  "sim.data::Call" = c("workflow", "as", "where", "repeat", "with", "from", "key", "when")
)

# The step names of datasim 0.1.x. sim.data still accepts them:
# ds_workflows() rewrites them to the new names and gives one deprecation
# warning. They will be refused in a later release.
deprecated_step_names <- c(
  "datasim::Sql" = "sim.data::Sql",
  "datasim::Call" = "sim.data::Call"
)

# Rewrite deprecated step names in a list of steps. Returns the steps and the
# old names found (one per rewritten step).
upgrade_step_names <- function(steps) {
  old <- character()
  if (!is.list(steps)) {
    return(list(steps = steps, old = old))
  }
  for (i in seq_along(steps)) {
    st <- steps[[i]]
    if (!is.list(st)) next
    nm <- st$name
    if (is.character(nm) && length(nm) == 1L && nm %in% names(deprecated_step_names)) {
      old <- c(old, nm)
      steps[[i]]$name <- unname(deprecated_step_names[[nm]])
    }
  }
  list(steps = steps, old = old)
}

# One warning for all deprecated step names found in one load. `renamed` is a
# named list: workflow id -> old names found in it.
warn_step_names <- function(renamed) {
  if (!length(renamed)) {
    return(invisible(NULL))
  }
  old <- sort_c(unique(unlist(renamed, use.names = FALSE)))
  new <- unname(deprecated_step_names[old])
  ids <- sort_c(names(renamed))
  warning(
    sprintf(
      "%s %s %s deprecated; use %s. Rewritten in %d step(s) of workflow(s): %s.",
      if (length(old) > 1L) "step names" else "step name",
      paste(old, collapse = " and "),
      if (length(old) > 1L) "are" else "is",
      paste(new, collapse = " and "),
      length(unlist(renamed, use.names = FALSE)), paste(ids, collapse = ", ")
    ),
    call. = FALSE
  )
  invisible(NULL)
}

# Every piece of SQL text in a workflow, labelled by step.
step_sql <- function(wf) {
  out <- list()
  for (i in seq_along(wf$steps)) {
    st <- wf$steps[[i]]
    p <- st$params
    lab <- st$output %||% paste0("step", i)
    if (identical(st$name, "sim.data::Sql")) {
      if (is.character(p$sql)) out[[length(out) + 1L]] <- list(step = lab, sql = p$sql, kind = "sql")
      if (is.character(p$when)) out[[length(out) + 1L]] <- list(step = lab, sql = p$when, kind = "when")
    } else if (identical(st$name, "sim.data::Call")) {
      for (k in c("where", "repeat", "key", "when")) {
        if (!is.null(p[[k]])) out[[length(out) + 1L]] <- list(step = lab, sql = sql_text(p[[k]]), kind = k)
      }
      if (is.character(p$from)) {
        out[[length(out) + 1L]] <- list(step = lab, sql = paste("FROM", p$from), kind = "from")
      }
      for (w in names(p$with)) {
        out[[length(out) + 1L]] <- list(step = lab, sql = sql_text(p$with[[w]]), kind = paste0("with ", w))
      }
    }
  }
  out
}

check_workflow <- function(wf, id, ids, known, tables = list()) {
  problems <- character()
  meta <- wf$meta
  steps <- wf$steps %||% list()
  outputs <- vapply(steps, function(s) s$output %||% "", character(1))
  if (any(!nzchar(outputs))) problems <- c(problems, sprintf("%s: every step needs an output", id))
  if (anyDuplicated(outputs[nzchar(outputs)])) {
    problems <- c(problems, sprintf("%s: step outputs must be unique", id))
  }
  # workr replaces a parameter whose whole value is a meta key, a step output
  # or lMeta/lData/lSpec, and evaluates one that starts with expr(. Refuse
  # those values so a parameter always reaches the step as written.
  reserved <- c(names(meta), outputs, "lMeta", "lData", "lSpec")

  calls <- character()
  for (i in seq_along(steps)) {
    st <- steps[[i]]
    lab <- outputs[[i]]
    if (!is.character(st$name) || length(st$name) != 1L || !st$name %in% names(step_params)) {
      problems <- c(problems, sprintf("%s/%s: step must be sim.data::Sql or sim.data::Call, not '%s'",
                                      id, lab, st$name %||% ""))
      next
    }
    p <- st$params %||% list()
    extra <- setdiff(names(p), step_params[[st$name]])
    if (length(extra)) {
      problems <- c(problems, sprintf("%s/%s: unknown parameter(s) %s", id, lab, paste(extra, collapse = ", ")))
    }
    for (k in names(p)) {
      v <- p[[k]]
      if (is.character(v) && length(v) == 1L) {
        if (trimws(v) %in% reserved) {
          problems <- c(problems, sprintf("%s/%s: parameter %s = '%s' is a meta key or step output name",
                                          id, lab, k, v))
        }
        if (grepl("^\\s*(rlang::)?exprs?\\(", v)) {
          problems <- c(problems, sprintf("%s/%s: parameter %s may not start with expr(", id, lab, k))
        }
      }
    }
    if (st$name == "sim.data::Sql") {
      if (!is.character(p$sql) || length(p$sql) != 1L) {
        problems <- c(problems, sprintf("%s/%s: Sql needs one sql text", id, lab))
      }
    } else {
      callee <- p$workflow
      if (!is.character(callee) || length(callee) != 1L) {
        problems <- c(problems, sprintf("%s/%s: Call needs a workflow id", id, lab))
        next
      }
      calls <- c(calls, callee)
      if (!callee %in% ids) {
        problems <- c(problems, sprintf("%s/%s: calls unknown workflow '%s'", id, lab, callee))
      }
      if (!is.null(p$as) && !is_ident(p$as)) {
        problems <- c(problems, sprintf("%s/%s: as must be a lower case name", id, lab))
      }
      if (!is.null(p$with)) {
        if (!is.list(p$with) || is.null(names(p$with))) {
          problems <- c(problems, sprintf("%s/%s: with must be a map of column: expression", id, lab))
        } else {
          bad <- !vapply(names(p$with), is_ident, logical(1)) |
            names(p$with) %in% call_reserved
          if (any(bad)) {
            problems <- c(problems, sprintf("%s/%s: with may not set column '%s'", id, lab, names(p$with)[bad]))
          }
        }
      }
      if (!is.null(p$from)) {
        if (!grepl("^\\s*[a-z_][a-z0-9_]*(\\s+(as\\s+)?[a-z_][a-z0-9_]*)?\\s*$", p$from, ignore.case = TRUE)) {
          problems <- c(problems, sprintf("%s/%s: from must be 'table' or 'table alias'", id, lab))
        } else {
          parts <- tolower(strsplit(trimws(p$from), "\\s+")[[1]])
          parts <- parts[parts != "as"]
          if (any(parts %in% call_reserved) || any(startsWith(parts, "_"))) {
            problems <- c(problems, sprintf(
              "%s/%s: from may not use the names ev, rep, parent_rep or a name starting with _ (the Call uses them)",
              id, lab
            ))
          }
        }
        if (!is.null(p$as) && is.null(p$key)) {
          problems <- c(problems, sprintf("%s/%s: a Call with from and as needs a key", id, lab))
        }
      }
    }
  }

  pieces <- step_sql(wf)
  for (pc in pieces) {
    bad <- sql_forbidden(pc$sql)
    if (length(bad)) {
      problems <- c(problems, sprintf("%s/%s: %s uses %s; draw with u(), u_int(), u_norm() or u_date()",
                                      id, pc$step, pc$kind, paste(bad, collapse = ", ")))
    }
  }
  sql_only <- Filter(function(x) x$kind == "sql", pieces)
  read_names <- unique(unlist(lapply(pieces, function(x) sql_tables(x$sql))))
  unknown <- setdiff(read_names, known)
  if (length(unknown)) {
    problems <- c(problems, sprintf(
      "%s: reads %s, which is not a declared table, reference table, created view, ev, event_log or params",
      id, paste(sort_c(unknown), collapse = ", ")
    ))
  }
  appended <- unique(unlist(lapply(sql_only, function(x) sql_appends(x$sql))))
  owned <- intersect(appended, names(tables))
  for (t in owned) {
    if (!identical(tables[[t]]$leaf, id)) {
      problems <- c(problems, sprintf(
        "%s: appends to %s, which only its leaf %s may append to", id, t, tables[[t]]$leaf
      ))
    }
  }
  positional <- intersect(unique(unlist(lapply(sql_only, function(x) sql_appends_by_position(x$sql)))), names(tables))
  if (length(positional)) {
    problems <- c(problems, sprintf(
      "%s: write INSERT INTO %s BY NAME, so columns are matched by name and not by position",
      id, positional
    ))
  }
  # A Call reads the events it runs over, so a workflow with a Call reads ev.
  actual <- list(
    Reads = sort_c(unique(c(
      unlist(lapply(pieces, function(x) sql_reads(x$sql, known))),
      if (length(calls)) "ev"
    ))),
    Appends = sort_c(unique(unlist(lapply(sql_only, function(x) sql_appends(x$sql))))),
    Creates = sort_c(unique(unlist(lapply(sql_only, function(x) sql_creates(x$sql))))),
    Calls = sort_c(unique(calls))
  )
  for (k in names(actual)) {
    declared <- sort_c(unique(unlist(meta[[k]])))
    a <- actual[[k]] %||% character()
    if (!identical(as.character(declared), as.character(a))) {
      problems <- c(problems, sprintf(
        "%s: meta$%s declares [%s] but the steps %s [%s]", id, k,
        paste(declared, collapse = ", "),
        c(Reads = "read", Appends = "append to", Creates = "create", Calls = "call")[[k]],
        paste(a, collapse = ", ")
      ))
    }
  }
  if (!is.null(wf$table)) {
    if (!identical(actual$Appends, wf$table$name)) {
      problems <- c(problems, sprintf("%s: a leaf appends only its own table %s", id, wf$table$name))
    }
  }
  problems
}

# The root workflow: the one workflow of Type study.
root_id <- function(workflows) {
  lv <- vapply(workflows$workflows, function(w) w$level, character(1))
  ids <- names(lv)[lv == "study"]
  if (length(ids) != 1L) {
    stop("Expected exactly one workflow of Type study, found ", length(ids), call. = FALSE)
  }
  ids
}

#' List the study parameters
#'
#' The parameters of a run are declared in the root (study) workflow under
#' `meta$Params`, each with a default, a type, a description and, where it has
#' them, its smallest and largest allowed values. [ds_run()] refuses a value
#' outside them. `meta$ParamSums` limits sums of parameters: `death_rate` plus
#' `dropout_rate` is at most 1.
#'
#' Every parameter, and every reference table you can fill, belongs to one
#' part of a study file (`group`; see [ds_config()]): `protocol`, what the
#' protocol says; `conduct`, how the trial is assumed to go; `findings`,
#' problems planted on purpose.
#'
#' `label` names it in a few plain words, for a page that shows the settings, and
#' `unit` says what its number counts. The columns of a table have a label too, and
#' a unit where one holds: `ds_workflows()$reference$visit_plan$columns`.
#'
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#' @param tables `TRUE` lists the reference tables you can fill instead (see
#'   [ds_reference()]).
#' @return A data frame with columns `name`, `group`, `type`, `default`, `min`,
#'   `max` (as text, `NA` for no limit), `values` (those allowed, for a text
#'   that takes only some), `description`, `label` and `unit` (`NA` where there
#'   is none; a share from 0 to 1 has the unit `share`); with `tables`, the columns
#'   `name`, `group`, `columns`, `description` and `label`.
#' @export
#' @examples
#' ds_params()
#' ds_params(tables = TRUE)[, c("name", "group", "columns")]
ds_params <- function(workflows = ds_workflows(), tables = FALSE) {
  words <- function(x, key) vapply(x, function(d) d[[key]] %||% NA_character_, "", USE.NAMES = FALSE)
  if (isTRUE(tables)) {
    open <- unname(Filter(function(r) isTRUE(r$replace), workflows$reference))
    return(data.frame(
      name = vapply(open, `[[`, "", "id"),
      group = vapply(open, table_group, ""),
      columns = vapply(open, function(r) paste(vapply(r$columns, `[[`, "", "name"), collapse = ", "), ""),
      description = vapply(open, function(r) r$description %||% "", ""),
      label = words(open, "label"),
      stringsAsFactors = FALSE
    ))
  }
  p <- workflows$workflows[[root_id(workflows)]]$meta$Params %||% list()
  data.frame(
    name = names(p),
    group = vapply(p, param_group, character(1), USE.NAMES = FALSE),
    type = vapply(p, function(x) x$type %||% "string", character(1), USE.NAMES = FALSE),
    default = vapply(p, function(x) as.character(x$default %||% NA), character(1), USE.NAMES = FALSE),
    min = vapply(p, function(x) limit_text(x$min %||% NA_character_), character(1), USE.NAMES = FALSE),
    max = vapply(p, function(x) limit_text(x$max %||% NA_character_), character(1), USE.NAMES = FALSE),
    values = vapply(p, function(x) if (length(x$values)) paste(x$values, collapse = ", ") else NA_character_, "", USE.NAMES = FALSE),
    description = vapply(p, function(x) x$description %||% "", character(1), USE.NAMES = FALSE),
    label = words(p, "label"),
    unit = words(p, "unit"),
    stringsAsFactors = FALSE
  )
}

# Sort by code point (C order) in every locale, so the order of workflows
# and of the names in messages is the same on every platform, and matches
# the site data that tools/build-site-data.R writes under the C collation.
sort_c <- function(x) if (length(x)) sort(x, method = "radix") else x
