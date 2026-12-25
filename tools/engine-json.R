# engine_json(wfs): what the JavaScript engine (site/engine/sim.data-engine.mjs)
# needs to run a workflow set: every workflow (meta and steps), the declared
# and reference tables, the draw macros, the root parameters and the package
# version. Used by tools/build-site-data.R (for site/data/engine.json) and by
# the parity check (for its fixture workflows). Needs the sim.data package
# loaded.

engine_json <- function(wfs) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
  # The text conversion and the SQL splitter of the R engine itself, so the
  # JavaScript engine runs exactly the same text.
  sql_text <- getFromNamespace("sql_text", "sim.data")
  sql_split <- getFromNamespace("sql_split", "sim.data")
  param_group <- getFromNamespace("param_group", "sim.data")
  table_group <- getFromNamespace("table_group", "sim.data")

  words <- function(d) d[intersect(c("label", "unit"), names(d))]
  list_field <- function(x) I(as.character(unlist(x)))
  meta_json <- function(m) {
    for (k in c("Reads", "Appends", "Calls", "Creates")) {
      if (!is.null(m[[k]])) m[[k]] <- list_field(m[[k]])
    }
    m
  }
  step_json <- function(st, i) {
    p <- st$params %||% list()
    out <- list(name = st$name, output = st$output %||% paste0("step", i))
    params <- list()
    for (nm in names(p)) {
      if (nm == "with") {
        params$with <- lapply(p$with, sql_text)
      } else {
        params[[nm]] <- sql_text(p[[nm]])
      }
    }
    out$params <- params
    if (identical(st$name, "sim.data::Sql")) {
      # The statements exactly as the R engine splits them, so the
      # JavaScript engine needs no SQL splitter.
      out$statements <- I(sql_split(sql_text(p$sql)))
    }
    out
  }

  workflows <- lapply(names(wfs$workflows), function(id) {
    w <- wfs$workflows[[id]]
    list(
      id = id,
      level = w$level,
      file = paste("inst", "workflows", w$level, basename(w$file), sep = "/"),
      meta = meta_json(w$meta),
      steps = lapply(seq_along(w$steps), function(i) step_json(w$steps[[i]], i))
    )
  })
  names(workflows) <- names(wfs$workflows)

  col_json <- function(c) {
    c(list(name = c$name, type = c$type, gsm = c$gsm %||% NA_character_, internal = isTRUE(c$internal)),
      c[intersect("sql_gsm", names(c))])
  }
  tables <- unname(lapply(wfs$tables, function(tb) {
    c(list(name = tb$name, gsm = tb$gsm %||% tb$name, leaf = tb$leaf), if (isTRUE(tb$optional)) list(optional = TRUE),
      list(columns = lapply(tb$columns, col_json)), if (length(tb[["only_gsm"]])) list(only_gsm = lapply(tb[["only_gsm"]], col_json)))
  }))
  run_tables <- unname(lapply(wfs$run_tables, function(tb) {
    list(name = tb$name, leaf = tb$leaf, columns = lapply(tb$columns, function(c) list(name = c$name, type = c$type)))
  }))
  reference <- unname(lapply(wfs$reference, function(r) {
    list(
      id = r$id, name = r$name,
      replace = isTRUE(r$replace),
      # What a page needs to offer the table: its part of a study file, and words.
      group = if (isTRUE(r$replace)) table_group(r) else NA_character_,
      description = r$description %||% "",
      label = r$label %||% NA_character_,
      columns = lapply(r$columns, function(c) {
        c(list(name = c$name, type = c$type), if (isTRUE(c$optional)) list(optional = TRUE),
          if (isTRUE(c$number_rows)) list(number_rows = TRUE), words(c))
      }),
      checks = I(as.character(r$checks)),
      # Values as the text the R engine casts (as.character of the YAML value).
      rows = lapply(r$rows, function(row) lapply(row, function(x) if (is.null(x)) NULL else as.character(x)))
    )
  }))

  macros_file <- system.file("sql", "macros.sql", package = "sim.data")
  macros <- paste(readLines(macros_file, warn = FALSE), collapse = "\n")

  root <- names(wfs$workflows)[vapply(wfs$workflows, function(w) identical(w$level, "study"), logical(1))]
  pdecl <- wfs$workflows[[root]]$meta$Params %||% list()
  params <- lapply(pdecl, function(d) {
    c(
      list(group = param_group(d), type = d$type %||% "string", default = d$default),
      d[intersect(c("min", "max"), names(d))],
      if (!is.null(d$values)) list(values = list_field(d$values)),
      if (!is.null(d$at_most)) list(at_most = d$at_most),
      if (!is.null(d$work_out)) list(work_out = list(when = d$work_out$when, sql = trimws(d$work_out$sql))),
      words(d),
      list(description = if (is.character(d$description)) d$description else "")
    )
  })
  param_sums <- lapply(wfs$workflows[[root]]$meta$ParamSums %||% list(), function(s) {
    list(params = list_field(s$params), max = s$max)
  })

  list(
    format = "datasim-engine/1",
    version = as.character(utils::packageVersion("sim.data")),
    root = root,
    params = params,
    param_sums = param_sums,
    notes = I(trimws(as.character(unlist(wfs$workflows[[root]]$meta$Notes)))),
    macros = macros,
    macro_statements = I(sql_split(macros)),
    tables = tables,
    run_tables = run_tables,
    reference = reference,
    workflows = workflows
  )
}
