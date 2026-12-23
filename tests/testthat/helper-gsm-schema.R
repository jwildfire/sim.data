# Compare sim.data snapshots with the schema of the raw tables gsm.datasim
# writes, as recorded in fixtures/gsm_datasim_schema.json (made by
# tools/gsm-schema-build.R; see its note). Used by test-gsm-schema.R and by
# tools/gsm-schema-check.R, which sources this file.

gsm_schema_read <- function(path) {
  jsonlite::read_json(path, simplifyVector = FALSE)
}

# The seeds the fixture's reference was built from (seeds 1 to 20), so both
# sides pool the same number of studies.
gsm_schema_seeds <- function(schema) {
  as.integer(unlist(schema$design$seeds))
}

# The default study, for each seed, at a date during enrollment (when some
# participants are still in screening), at a mid-study date and at its last
# entry date (a snapshot that holds every row).
gsm_schema_snapshots <- function(seeds = 1:20, early = c("2024-03-31", "2024-06-30")) {
  out <- list()
  for (seed in seeds) {
    run <- ds_run(list(), seed = seed)
    q <- paste0("SELECT max(entered_dt) AS d FROM ", names(run$workflows$tables),
                collapse = " UNION ALL ")
    last <- as.Date(DBI::dbGetQuery(run$con, paste0(
      "SELECT CAST(max(d) AS VARCHAR) AS d FROM (", q, ")"
    ))$d[[1]])
    for (d in c(as.Date(early), last)) {
      d <- as.Date(d, origin = "1970-01-01")
      out[[paste0("seed ", seed, " ", format(d))]] <- ds_snapshot(run, d, engine_columns = FALSE)
    }
    ds_close(run)
  }
  out
}

gsm_schema_class <- function(x) {
  if (inherits(x, "POSIXct")) return("POSIXct")
  if (inherits(x, "Date")) return("Date")
  if (is.factor(x)) return("factor")
  if (is.integer(x)) return("integer")
  if (is.double(x)) return("numeric")
  class(x)[[1]]
}

gsm_schema_date_patterns <- c(
  "%Y-%m-%d" = "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",
  "%Y-%m-%d %H:%M:%S" = "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$",
  "%Y-%m-%dT%H:%M:%S" = "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}",
  "%Y-%m" = "^[0-9]{4}-[0-9]{2}$"
)

# Text dates that are not real dates in the format (2024-13-01 is not).
gsm_schema_bad_dates <- function(v, format) {
  shaped <- grepl(gsm_schema_date_patterns[[format]], v)
  day <- if (format == "%Y-%m") paste0(v, "-01") else v
  real <- !is.na(strptime(day, if (format == "%Y-%m") "%Y-%m-%d" else format, tz = "UTC"))
  v[!(shaped & real)]
}

gsm_schema_list <- function(x, n = Inf) {
  x <- sort(unique(x), method = "radix")
  more <- length(x) - n
  if (more > 0) x <- x[seq_len(n)]
  paste0(paste0("'", x, "'", collapse = ", "), if (more > 0) paste0(" and ", more, " more") else "")
}

# Columns sim.data adds on purpose to a table the reference makes, as
# "Raw_X.column". They are extras, not differences, as long as they come after
# all of the reference's columns; any other added column is a difference.
gsm_schema_own_columns <- c(
  "Raw_AE.aeterm", "Raw_Randomization.arm", "Raw_SDRGCOMP.treatment_end_dt", "Raw_STUDCOMP.study_end_dt"
)

# The columns whose values the comparison does not check, with the reason the
# fixture gives. Their names, order, types and missing values are checked, and
# keys and dates are checked as such.
gsm_schema_not_compared <- function(schema) {
  out <- lapply(names(schema$tables), function(tb) {
    do.call(rbind, lapply(schema$tables[[tb]]$columns, function(cl) {
      if (isTRUE(cl$coded)) return(NULL)
      data.frame(column = paste(tb, cl$name, sep = "."),
                 reason = if (is.null(cl$not_compared)) NA_character_ else cl$not_compared)
    }))
  })
  do.call(rbind, out)
}

# Compare a list of snapshots (as from gsm_schema_snapshots()) with the
# schema. Every snapshot is looked at, not only the first. Returns
# list(differences = <lines "Raw_X: ...", with every value written out>,
# short = <the same lines, long value lists cut, for printing>, extras =
# <table names>, extra_columns = <the own columns found, "Raw_X.column">),
# all sorted.
gsm_schema_compare <- function(schema, snaps, own_columns = gsm_schema_own_columns) {
  diffs <- character()
  short <- character()
  extra_columns <- character()
  add <- function(tb, msg, brief = msg) {
    diffs <<- c(diffs, paste0(tb, ": ", msg))
    short <<- c(short, paste0(tb, ": ", brief))
  }
  made <- sort(unique(unlist(lapply(snaps, names))), method = "radix")
  want <- names(schema$tables)
  extras <- setdiff(made, want)

  for (tb in want) {
    spec <- schema$tables[[tb]]
    cols <- spec$columns
    dfs <- Filter(Negate(is.null), lapply(snaps, `[[`, tb))
    if (!length(dfs)) {
      add(tb, paste0("table missing (", length(cols), " columns)"))
      next
    }
    if (length(dfs) < length(snaps)) {
      add(tb, sprintf("table missing from %d of %d snapshots", length(snaps) - length(dfs), length(snaps)))
    }
    want_cols <- vapply(cols, `[[`, "", "name")

    # Every distinct column layout, with where it occurs when there are several.
    layouts <- lapply(dfs, names)
    for (got in unique(layouts)) {
      n_with <- sum(vapply(layouts, identical, logical(1), got))
      where <- if (n_with < length(dfs)) sprintf(" (in %d of %d snapshots)", n_with, length(dfs)) else ""
      for (cl in cols) {
        if (!cl$name %in% got) {
          add(tb, sprintf("column %s missing (position %d, %s)%s", cl$name, cl$position,
                          paste(unlist(cl$type), collapse = "|"), where))
        }
      }
      for (cn in setdiff(got, want_cols)) {
        if (!paste(tb, cn, sep = ".") %in% own_columns) {
          add(tb, sprintf("column %s not in the reference%s", cn, where))
          next
        }
        extra_columns <- union(extra_columns, paste(tb, cn, sep = "."))
        if (any(match(intersect(want_cols, got), got) > match(cn, got))) {
          add(tb, sprintf("own column %s comes before a column of the reference%s", cn, where))
        }
      }
      common_want <- want_cols[want_cols %in% got]
      common_got <- got[got %in% want_cols]
      if (!identical(common_want, common_got)) {
        add(tb, paste0("column order differs: reference ", paste(common_want, collapse = ", "),
                       "; sim.data ", paste(common_got, collapse = ", "), where))
      }
    }

    for (cl in cols) {
      cn <- cl$name
      xs <- Filter(Negate(is.null), lapply(dfs, `[[`, cn))
      if (!length(xs)) next
      type <- paste(unlist(cl$type), collapse = "|")
      gtype <- paste(unique(vapply(xs, gsm_schema_class, "")), collapse = "|")
      if (!identical(type, gtype)) {
        add(tb, sprintf("column %s type %s, reference %s", cn, gtype, type))
      }
      if (!is.null(cl$tz) && identical(gtype, "POSIXct")) {
        tz <- paste(unique(vapply(xs, function(x) if (is.null(attr(x, "tzone"))) "" else attr(x, "tzone"), "")), collapse = "|")
        if (!identical(tz, cl$tz)) add(tb, sprintf("column %s time zone '%s', reference '%s'", cn, tz, cl$tz))
      }
      has_na <- any(vapply(xs, anyNA, logical(1)))
      if (!isTRUE(cl$missing) && has_na) {
        add(tb, sprintf("column %s has missing values; the reference never does", cn))
      }
      if (isTRUE(cl$missing) && !has_na) {
        add(tb, sprintf("column %s is never missing; the reference sometimes is", cn))
      }
      is_id <- isTRUE(cl$key) || !is.null(cl$references)
      if (is_id || !is.null(cl$format)) {
        blank <- vapply(xs, function(x) is.character(x) && any(!nzchar(trimws(x)), na.rm = TRUE), logical(1))
        if (any(blank)) add(tb, sprintf("column %s has blank strings", cn))
      }
      if (!is.null(cl$format) && cl$format %in% names(gsm_schema_date_patterns) &&
          identical(gtype, "character")) {
        v <- unique(unlist(xs))
        v <- v[!is.na(v) & nzchar(trimws(v))]
        bad <- gsm_schema_bad_dates(v, cl$format)
        if (length(bad)) add(tb, sprintf("column %s values are not dates in the format %s, such as %s",
                                         cn, cl$format, gsm_schema_list(bad, 2L)))
      }
      if (isTRUE(cl$coded)) {
        ref_vals <- unlist(cl$values)
        v <- unlist(lapply(xs, function(x) as.character(x)))
        v <- unique(v[!is.na(v)])
        lack <- setdiff(ref_vals, v)
        extra <- setdiff(v, ref_vals)
        if (length(lack) || length(extra)) {
          line <- function(n) paste0(
            "column ", cn, " values differ:",
            if (length(lack)) paste0(" missing ", gsm_schema_list(lack, n)) else "",
            if (length(lack) && length(extra)) ";" else "",
            if (length(extra)) paste0(" not in the reference ", gsm_schema_list(extra, n)) else ""
          )
          add(tb, line(Inf), line(8L))
        }
      }
      if (isTRUE(cl$key) && any(vapply(xs, function(x) anyNA(x) || anyDuplicated(x) > 0, logical(1)))) {
        add(tb, sprintf("key column %s has duplicate or missing values", cn))
      }
      if (!is.null(cl$references)) {
        pt <- cl$references$table
        pc <- cl$references$column
        ok <- vapply(snaps, function(s) {
          d <- s[[tb]]
          p <- s[[pt]]
          if (is.null(d) || is.null(p) || !cn %in% names(d) || !pc %in% names(p)) return(TRUE)
          v <- unique(as.character(d[[cn]]))
          v <- v[!is.na(v) & nzchar(trimws(v))]
          all(v %in% as.character(p[[pc]]))
        }, logical(1))
        if (!all(ok)) add(tb, sprintf("column %s values are not all in %s.%s", cn, pt, pc))
      }
    }
  }
  o <- order(diffs, method = "radix")
  list(differences = diffs[o], short = short[o], extras = extras,
       extra_columns = sort(extra_columns, method = "radix"))
}
