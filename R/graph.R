#' The workflow call graph as data
#'
#' Describes every workflow in a form that converts directly to JSON, for a
#' page that draws the workflows and how they fit together.
#'
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#' @return A list with
#'   * `nodes`: one entry per workflow: `id`, `level`, `description`,
#'     `reads`, `appends`, `creates`, `calls` (the ids), `table` (for a leaf:
#'     its name, gsm name, whether it is kept with the run and in no snapshot
#'     (`run_only`), whether only a study that has rows of it has it in its
#'     snapshots (`optional`), its columns, and those that only snapshots with
#'     gsm's names have (`only_gsm`)), `steps` (each step's `name` (its
#'     output), `kind` (`Sql` or `Call`), `when`, and for an Sql step its
#'     `sql`, for a Call step its parameters) and `yaml` (the file text);
#'   * `edges`: one entry per Call step: `from`, `to`, `step` and the Call
#'     parameters (the Call's own `from`, a table to join, as `from_table`);
#'   * `reference`: the reference tables with their columns and row counts.
#' @export
#' @examples
#' g <- ds_graph()
#' vapply(g$nodes, function(n) n$id, "")
ds_graph <- function(workflows = ds_workflows()) {
  nodes <- lapply(names(workflows$workflows), function(id) {
    w <- workflows$workflows[[id]]
    m <- w$meta
    steps <- lapply(seq_along(w$steps), function(i) {
      st <- w$steps[[i]]
      p <- st$params %||% list()
      kind <- sub("^sim\\.data::", "", st$name)
      out <- list(name = st$output %||% paste0("step", i), kind = kind, when = sql_text(p$when) %||% NA_character_)
      if (kind == "Sql") {
        out$sql <- sql_text(p$sql)
      } else {
        out$call <- call_params(p)
      }
      out
    })
    list(
      id = id,
      level = w$level,
      description = m$Description %||% "",
      reads = I(as.character(unlist(m$Reads))),
      appends = I(as.character(unlist(m$Appends))),
      creates = I(as.character(unlist(m$Creates))),
      calls = I(as.character(unlist(m$Calls))),
      table = if (is.null(w$table)) NULL else list(
        name = w$table$name,
        gsm = w$table$gsm %||% NA_character_,
        run_only = isTRUE(w$table$run_only),
        optional = isTRUE(w$table$optional),
        columns = lapply(w$table$columns, graph_column),
        only_gsm = lapply(w$table[["only_gsm"]], graph_column)
      ),
      steps = steps,
      yaml = w$yaml
    )
  })
  edges <- list()
  for (id in names(workflows$workflows)) {
    w <- workflows$workflows[[id]]
    for (st in w$steps) {
      if (!identical(st$name, "sim.data::Call")) next
      cp <- call_params(st$params)
      # The Call's own `from` (a table to join) would clash with the edge's `from`.
      names(cp)[names(cp) == "from"] <- "from_table"
      edges[[length(edges) + 1L]] <- c(
        list(from = id, to = st$params$workflow, step = st$output),
        cp
      )
    }
  }
  reference <- lapply(workflows$reference, function(r) {
    list(
      id = r$id, table = r$name,
      columns = I(vapply(r$columns, `[[`, character(1), "name")),
      rows = length(r$rows)
    )
  })
  list(nodes = nodes, edges = edges, reference = unname(reference))
}

graph_column <- function(c) {
  list(name = c$name, type = c$type, gsm = c$gsm %||% NA_character_, internal = isTRUE(c$internal))
}

call_params <- function(p) {
  list(
    workflow = p$workflow,
    as = sql_text(p$as) %||% NA_character_,
    where = sql_text(p$where) %||% NA_character_,
    `repeat` = sql_text(p[["repeat"]]) %||% NA_character_,
    from = sql_text(p$from) %||% NA_character_,
    key = sql_text(p$key) %||% NA_character_,
    when = sql_text(p$when) %||% NA_character_,
    with = lapply(p$with %||% list(), sql_text)
  )
}

#' The workflow call graph as JSON
#'
#' Writes the graph from [ds_graph()] as JSON, for pages that draw the
#' workflows.
#'
#' @param path File to write. With `NULL` nothing is written.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#' @return The JSON text, invisibly.
#' @export
#' @examples
#' json <- ds_graph_json()
#' substr(json, 1, 60)
ds_graph_json <- function(path = NULL, workflows = ds_workflows()) {
  json <- jsonlite::toJSON(ds_graph(workflows),
    auto_unbox = TRUE, pretty = TRUE,
    null = "null", na = "null"
  )
  if (!is.null(path)) writeLines(json, path)
  invisible(json)
}
