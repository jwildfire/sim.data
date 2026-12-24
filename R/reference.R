#' Reference tables: the lists a study is built from
#'
#' A setting that is a list, such as the lab tests or the forms of each
#' visit, is a reference table. `ds_reference()` returns its rows as shipped.
#' Change them and hand them to [ds_run()] as `reference` to run a study with
#' your own.
#'
#' Rows given to [ds_run()] replace all the rows of their table. Each table is
#' a data frame, or a list of rows (each a named list, as YAML and JSON files
#' give them). A numbering column left out, such as `pk_n`, is numbered 1, 2,
#' 3 in the order given. A wrong table name, column, type or value stops the
#' run with one sentence that says what is wrong.
#'
#' @param table Name of one reference table, or `NULL` for a list of all that
#'   can be replaced.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#'
#' @return A data frame, or a named list of data frames.
#' @export
#' @examples
#' names(ds_reference())
#' ds_reference("visit_forms")
#'
#' # The default study without pharmacokinetic samples
#' forms <- ds_reference("visit_forms")
#' r <- ds_run(list(n_participants = 10, n_sites = 2), reference = list(
#'   visit_forms = forms[forms$form != "PK", ],
#'   pk_samples = ds_reference("pk_samples")[0, ]
#' ))
#' ds_close(r)
ds_reference <- function(table = NULL, workflows = ds_workflows()) {
  open <- Filter(function(r) isTRUE(r$replace), workflows$reference)
  if (is.null(table)) return(lapply(open, reference_df))
  if (!is.character(table) || length(table) != 1L || !table %in% names(workflows$reference)) {
    stop("There is no reference table named ", format(table), ".", call. = FALSE)
  }
  reference_df(workflows$reference[[table]])
}

# A reference table's rows as a data frame with the types it declares.
reference_df <- function(ref) {
  cols <- lapply(seq_along(ref$columns), function(i) {
    x <- vapply(ref$rows, function(r) if (is.null(r[[i]])) NA_character_ else as.character(r[[i]]), character(1))
    switch(ref$columns[[i]]$type,
      INTEGER = as.integer(x), DOUBLE = as.numeric(x), BOOLEAN = as.logical(toupper(x)), DATE = as.Date(x), x
    )
  })
  names(cols) <- vapply(ref$columns, `[[`, character(1), "name")
  as.data.frame(cols, stringsAsFactors = FALSE)
}

# The workflow set with other rows in the reference tables named. The
# JavaScript engine (setReference) accepts and rejects the same rows with the
# same messages. What the rows say is checked by the tables' own `checks`,
# once they are loaded (check_reference).
set_reference <- function(workflows, reference) {
  if (!length(reference)) return(workflows)
  if (!is.list(reference) || is.data.frame(reference) || is.null(names(reference)) || any(!nzchar(names(reference)))) {
    stop("`reference` must be a named list.", call. = FALSE)
  }
  open <- names(Filter(function(r) isTRUE(r$replace), workflows$reference))
  for (id in names(reference)) {
    ref <- workflows$reference[[id]]
    if (is.null(ref)) stop("There is no reference table named ", id, ".", call. = FALSE)
    if (!id %in% open) {
      stop("The rows of reference table ", id, " are fixed. You can replace: ", paste(open, collapse = ", "), ".",
        call. = FALSE
      )
    }
    workflows$reference[[id]]$rows <- reference_rows(reference[[id]], ref)
  }
  workflows
}

# Rows as given (a data frame or a list of named lists) to rows of text in
# the table's column order, NULL where a value is missing.
reference_rows <- function(given, ref) {
  where <- paste0("Reference table ", ref$id)
  if (is.data.frame(given)) {
    given <- lapply(seq_len(nrow(given)), function(i) {
      lapply(given, function(x) if (is.factor(x)) as.character(x[[i]]) else x[[i]])
    })
  }
  named <- function(r) is.list(r) && length(r) && !is.null(names(r)) && all(nzchar(names(r)))
  if (!is.list(given) || !all(vapply(given, named, logical(1)))) {
    stop(where, " must be a data frame or a list of rows, each with named values.", call. = FALSE)
  }
  if (!length(given)) return(list())
  cols <- vapply(ref$columns, `[[`, character(1), "name")
  have <- unique(unlist(lapply(given, names)))
  unknown <- setdiff(have, cols)
  if (length(unknown)) stop(where, " has no column named ", unknown[[1]], ".", call. = FALSE)
  for (c in ref$columns) {
    if (!c$name %in% have && !isTRUE(c$optional) && !isTRUE(c$number_rows)) {
      stop(where, " needs the column ", c$name, ".", call. = FALSE)
    }
  }
  lapply(seq_along(given), function(i) {
    lapply(ref$columns, function(c) {
      if (isTRUE(c$number_rows) && !c$name %in% have) return(as.character(i))
      reference_value(given[[i]][[c$name]], c, paste0(where, ", row ", i, ": "))
    })
  })
}

reference_value <- function(v, col, where) {
  if (is.null(v) || (is.atomic(v) && length(v) == 1L && is.na(v) && !is.nan(v))) return(NULL)
  bad <- function(what) stop(where, col$name, " must be ", what, ".", call. = FALSE)
  one <- is.atomic(v) && length(v) == 1L
  switch(col$type,
    INTEGER = {
      if (!one || !is.numeric(v) || !is.finite(v) || v != round(v) || abs(v) > .Machine$integer.max) {
        bad("a whole number")
      }
      format(as.integer(v), scientific = FALSE)
    },
    DOUBLE = {
      if (!one || !is.numeric(v) || !is.finite(v)) bad("a number")
      format(v, digits = 17, scientific = FALSE)
    },
    BOOLEAN = {
      if (!one || !is.logical(v)) bad("true or false")
      if (v) "true" else "false"
    },
    DATE = format(tryCatch(parse_date_param(v, col$name), error = function(e) bad("a date (YYYY-MM-DD)")), "%Y-%m-%d"),
    VARCHAR = {
      if (!one || !is.character(v)) bad("text")
      enc2utf8(v)
    },
    bad(paste0("left out: columns of type ", col$type, " cannot be set"))
  )
}

# Run the checks the reference tables declare, on the loaded rows and the
# run's parameters. Each check is a SELECT that returns one sentence per
# problem; the first one stops the run.
check_reference <- function(con, workflows) {
  for (ref in workflows$reference) {
    for (sql in ref$checks) {
      found <- DBI::dbGetQuery(con, sql)
      if (nrow(found)) stop(found[[1]][[1]], call. = FALSE)
    }
  }
  invisible(NULL)
}
