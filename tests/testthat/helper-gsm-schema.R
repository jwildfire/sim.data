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

# The default study, for each seed, at a mid-study date and at its last
# entry date (a snapshot that holds every row).
gsm_schema_snapshots <- function(seeds = 1:20, mid = "2024-06-30") {
  out <- list()
  for (seed in seeds) {
    run <- ds_run(list(), seed = seed)
    q <- paste0("SELECT max(entered_dt) AS d FROM ", names(run$workflows$tables),
                collapse = " UNION ALL ")
    last <- as.Date(DBI::dbGetQuery(run$con, paste0(
      "SELECT CAST(max(d) AS VARCHAR) AS d FROM (", q, ")"
    ))$d[[1]])
    for (d in c(as.Date(mid), last)) {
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

gsm_schema_list <- function(x, n = 8L) {
  x <- sort(unique(x), method = "radix")
  more <- length(x) - n
  x <- paste0("'", utils::head(x, n), "'")
  paste0(paste(x, collapse = ", "), if (more > 0) paste0(" and ", more, " more") else "")
}

# Columns sim.data adds on purpose to a table the reference makes, as
# "Raw_X.column". They are extras, not differences, as long as they come after
# all of the reference's columns; any other added column is a difference.
gsm_schema_own_columns <- c("Raw_Randomization.arm")

# Compare a list of snapshots (as from gsm_schema_snapshots()) with the
# schema. Returns list(differences = <lines "Raw_X: ...">, extras = <table
# names>, extra_columns = <the own columns found, "Raw_X.column">), all sorted.
gsm_schema_compare <- function(schema, snaps, own_columns = gsm_schema_own_columns) {
  diffs <- character()
  extra_columns <- character()
  add <- function(tb, msg) diffs <<- c(diffs, paste0(tb, ": ", msg))
  made <- sort(unique(unlist(lapply(snaps, names))), method = "radix")
  want <- names(schema$tables)
  extras <- setdiff(made, want)

  for (tb in want) {
    spec <- schema$tables[[tb]]
    cols <- spec$columns
    if (!tb %in% made) {
      add(tb, paste0("table missing (", length(cols), " columns)"))
      next
    }
    dfs <- Filter(Negate(is.null), lapply(snaps, `[[`, tb))
    got <- names(dfs[[1]])
    want_cols <- vapply(cols, `[[`, "", "name")

    for (cl in cols) {
      if (!cl$name %in% got) {
        add(tb, sprintf("column %s missing (position %d, %s)", cl$name, cl$position,
                        paste(unlist(cl$type), collapse = "|")))
      }
    }
    for (cn in setdiff(got, want_cols)) {
      if (!paste(tb, cn, sep = ".") %in% own_columns) {
        add(tb, sprintf("column %s not in the reference", cn))
        next
      }
      extra_columns <- c(extra_columns, paste(tb, cn, sep = "."))
      if (any(match(intersect(want_cols, got), got) > match(cn, got))) {
        add(tb, sprintf("own column %s comes before a column of the reference", cn))
      }
    }
    common_want <- want_cols[want_cols %in% got]
    common_got <- got[got %in% want_cols]
    if (!identical(common_want, common_got)) {
      add(tb, paste0("column order differs: reference ", paste(common_want, collapse = ", "),
                     "; sim.data ", paste(common_got, collapse = ", ")))
    }

    for (cl in cols) {
      cn <- cl$name
      if (!cn %in% got) next
      xs <- lapply(dfs, `[[`, cn)
      type <- paste(unlist(cl$type), collapse = "|")
      gtype <- paste(unique(vapply(xs, gsm_schema_class, "")), collapse = "|")
      if (!identical(type, gtype)) {
        add(tb, sprintf("column %s type %s, reference %s", cn, gtype, type))
      }
      if (!is.null(cl$tz) && identical(gtype, "POSIXct")) {
        tz <- paste(unique(vapply(xs, function(x) if (is.null(attr(x, "tzone"))) "" else attr(x, "tzone"), "")), collapse = "|")
        if (!identical(tz, cl$tz)) add(tb, sprintf("column %s time zone '%s', reference '%s'", cn, tz, cl$tz))
      }
      if (!isTRUE(cl$missing) && any(vapply(xs, anyNA, logical(1)))) {
        add(tb, sprintf("column %s has missing values; the reference never does", cn))
      }
      if (!is.null(cl$format) && cl$format %in% names(gsm_schema_date_patterns) &&
          identical(gtype, "character")) {
        v <- unlist(xs)
        v <- v[!is.na(v) & nzchar(v)]
        bad <- v[!grepl(gsm_schema_date_patterns[[cl$format]], v)]
        if (length(bad)) add(tb, sprintf("column %s values not in the format %s, such as %s",
                                         cn, cl$format, gsm_schema_list(bad, 2L)))
      }
      if (isTRUE(cl$coded)) {
        ref_vals <- unlist(cl$values)
        v <- unlist(lapply(xs, function(x) as.character(x)))
        v <- unique(v[!is.na(v)])
        lack <- setdiff(ref_vals, v)
        extra <- setdiff(v, ref_vals)
        if (length(lack) || length(extra)) {
          add(tb, paste0(
            "column ", cn, " values differ:",
            if (length(lack)) paste0(" missing ", gsm_schema_list(lack)) else "",
            if (length(lack) && length(extra)) ";" else "",
            if (length(extra)) paste0(" not in the reference ", gsm_schema_list(extra)) else ""
          ))
        }
      }
      if (!is.null(cl$references)) {
        pt <- cl$references$table
        pc <- cl$references$column
        ok <- TRUE
        checked <- FALSE
        for (s in snaps) {
          d <- s[[tb]]
          p <- s[[pt]]
          if (is.null(d) || is.null(p) || !pc %in% names(p)) next
          checked <- TRUE
          v <- unique(as.character(d[[cn]]))
          v <- v[!is.na(v) & nzchar(v)]
          if (!all(v %in% as.character(p[[pc]]))) ok <- FALSE
        }
        if (checked && !ok) add(tb, sprintf("column %s values are not all in %s.%s", cn, pt, pc))
      }
    }
  }
  list(differences = sort(diffs, method = "radix"), extras = extras,
       extra_columns = sort(extra_columns, method = "radix"))
}
