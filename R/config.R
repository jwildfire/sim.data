#' Read a study file, study.yaml
#'
#' A study file holds one study in one place: what the protocol says, how the
#' trial is assumed to go, and the errors planted on purpose. It is YAML (or
#' JSON) of the format `study.portfolio/study/1`, and other packages read their
#' own parts of the same file. [ds_run()] takes the path in `config`; call
#' `ds_config()` to look at the settings first.
#'
#' ```yaml
#' format: study.portfolio/study/1
#' id: demo-301
#' origin: simulated
#' seed: 301
#'
#' protocol:                    # what the protocol says
#'   file: demo-301.protocol.json
#'   visit_gap_days: 28
#' conduct:                     # how the trial is assumed to go
#'   n_participants: 400
#'   n_sites: 40
#' findings:                    # errors planted on purpose
#'   ie_violation_rate: 0.05
#' ```
#'
#' * `format`, `id` and `origin` must be there, and a simulated study needs a
#'   `seed`: a whole number, or a text. A number and the same number in quotes
#'   give the same study. A study of `public` data has nothing to simulate and
#'   is refused.
#' * `id` is the study's id in every raw table (the parameter `study_id`). A
#'   protocol file's own name never takes its place. `study_id` may be given
#'   under `protocol` too, and must then be the same.
#' * `protocol`, `conduct` and `findings` hold the settings of [ds_params()] and
#'   the reference tables of [ds_reference()], each in the part that
#'   `ds_params()` names as its `group`. A table is a list of rows. A setting in
#'   another part, or one with an unknown name, stops with one sentence.
#' * `file`, under `protocol`, names a protocol file (see [ds_protocol()]). The
#'   path starts from the study file's folder and stays inside it.
#' * `study`, `build` and `source` belong to other tools. sim.data passes over
#'   them, whatever they hold, and refuses any other name at the top.
#'
#' What wins, from the last to the first: `params`, `reference` and `seed` given
#' to [ds_run()]; the settings and tables of the study file; its protocol file;
#' the defaults. A `protocol` given to [ds_run()] stands in for the study file's
#' whole protocol part: the protocol file it names, and every setting and table
#' under `protocol`.
#'
#' A study file is read as data. It runs no code. As YAML it is at most 1 MB,
#' with at most 40,000 of the marks `:`, `,`, `[`, `{` and `-` (with a space after
#' it); as JSON it is at most 10 MB. Both hold at most 100 levels, a million values
#' and ten million characters, and texts of at most 10,000 characters. A file
#' near these limits can take up to half a minute to read or to write over.
#'
#' A YAML file is plain YAML: names, lists, texts, numbers, true, false, null and
#' comments, in one document. Anchors, aliases, tags, merge keys and names that
#' are lists or null are refused, with a sentence that says on which line. So is a
#' whole number that starts with a zero, such as `012`, which readers do not read
#' alike. In quotes, all of these are only text. Plain words are read by the rules
#' of YAML 1.2: `yes` and `no` are texts. Three rare line breaks (U+0085, U+2028,
#' U+2029) and a byte order mark (U+FEFF) that is not at the start of the file are
#' refused too.
#' The browser engine takes the file already read, so it cannot see how it was
#' written.
#'
#' @param config A path to a YAML or JSON file, or the file already read into a
#'   list. In a list `protocol$file` may hold the protocol itself.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#'
#' @return A `sim_data_config` object: a list with `id`, `seed`, `params` (named
#'   list, of the settings the file gives), `reference` (named list of tables)
#'   and `protocol` (what [ds_protocol()] returns, or `NULL`).
#' @seealso [ds_settings()] lists what the file sets, and [ds_write_config()]
#'   writes such a file.
#' @export
#' @examples
#' f <- file.path(tempdir(), "study.yaml")
#' writeLines(c(
#'   "format: study.portfolio/study/1", "id: demo-1", "origin: simulated", "seed: 7",
#'   "conduct:", "  n_participants: 20", "  n_sites: 2"
#' ), f)
#' ds_config(f)
#' r <- ds_run(config = f)
#' ds_table(r, "raw_study")$protocol_number
#' ds_close(r)
ds_config <- function(config, workflows = ds_workflows()) read_config(config, workflows)

# ds_config(). Without `with_protocol` the file's protocol part is not used, so
# its protocol file is not read, nor are the values of that part checked.
# `folder` is where a protocol file is looked for when `config` is a list.
read_config <- function(config, workflows, with_protocol = TRUE, folder = ".") {
  # The browser engine (site/engine/config.mjs) accepts and refuses the same
  # files with the same sentences. Change both, and run
  # tools/check-config.mjs.
  if (inherits(config, "sim_data_config")) return(config)
  if (is.character(config)) {
    if (length(config) != 1L || is.na(config)) stop("`config` must be the path of one study file.", call. = FALSE)
    if (!file.exists(config) || dir.exists(config)) stop("There is no study file called ", basename(config), ".", call. = FALSE)
    folder <- dirname(config)
    config <- read_document(config, "study")
  }
  head <- config_head(config)
  declared <- workflows$workflows[[root_id(workflows)]]$meta$Params %||% list()
  tables <- Filter(function(r) isTRUE(r$replace), workflows$reference)
  group <- c(file = "protocol", vapply(declared, param_group, ""), vapply(tables, table_group, ""))
  given <- list()
  for (part in setting_groups) {
    x <- config[[part]]
    if (is.null(x)) next
    if (!is.list(x) || (length(x) && is.null(names(x)))) {
      stop("The study file's ", part, " must be a list of names and values.", call. = FALSE)
    }
    for (nm in sort_c(names(x))) {
      if (!nm %in% names(group)) {
        stop("sim.data has no setting called ", called(nm), ", which the study file gives under ", part, ".", call. = FALSE)
      }
      if (group[[nm]] != part) {
        stop("The setting ", nm, " belongs under ", group[[nm]], " in a study file, not under ", part, ".", call. = FALSE)
      }
    }
    given <- c(given, x)
  }
  own <- plain_date(given[["study_id"]])
  if (!is.null(own) && !identical(own, head$id)) {
    stop("The study file's id is ", brief(head$id), ", but its protocol.study_id is ",
      if (is.character(own)) brief(own) else "not a text", ". They must be the same.",
      call. = FALSE
    )
  }
  given["study_id"] <- head$id
  left_out <- setdiff(names(given)[group[names(given)] == "protocol"], "study_id")
  if (is.null(given[["file"]])) left_out <- setdiff(left_out, "file")
  if (!with_protocol) given <- given[!names(given) %in% c("file", left_out)]
  protocol <- given[["file"]]
  if (!is.null(protocol)) {
    if (is.character(protocol)) protocol <- read_document(file_inside(protocol, folder), "protocol")
    protocol <- ds_protocol(protocol, workflows)
  }
  out <- structure(list(
    id = head$id, seed = head$seed, params = lapply(given[names(given) %in% names(declared)], plain_date),
    reference = lapply(given[names(given) %in% names(tables)], plain_rows), protocol = protocol
  ), class = "sim_data_config")
  # Every value is checked now, so that a file is refused when it is read.
  # Without its protocol part it is not a whole study, and ds_run() checks it.
  if (with_protocol) study_settings(list(), list(), NULL, workflows, out, sized = FALSE)
  if (!with_protocol) attr(out, "left_out") <- length(left_out) > 0L
  out
}

# A study without its protocol part, and whether it `said` anything there. The
# study's id stays.
without_protocol_part <- function(config, workflows) {
  declared <- workflows$workflows[[root_id(workflows)]]$meta$Params
  own <- names(config$params)[vapply(declared[names(config$params)], param_group, "") == "protocol"]
  own <- setdiff(own, "study_id")
  rows <- names(config$reference)[vapply(workflows$reference[names(config$reference)], table_group, "") == "protocol"]
  said <- isTRUE(attr(config, "left_out")) || length(own) || length(rows) || !is.null(config$protocol)
  config$params[own] <- NULL
  config$reference[rows] <- NULL
  config["protocol"] <- list(NULL)
  list(config = config, said = said)
}

#' @export
print.sim_data_config <- function(x, ...) {
  cat("<sim_data_config> ", x$id, ", seed ", one_line(format(x$seed, scientific = FALSE)), "\n", sep = "")
  p <- vapply(x$params, function(v) one_line(format(v)), character(1))
  cat(" params:", paste0(names(p), " = ", p, collapse = ", "), "\n")
  if (length(x$reference)) cat(" rows given:", paste(names(x$reference), collapse = ", "), "\n")
  if (!is.null(x$protocol)) cat(" protocol:", nrow(x$protocol$reference$visit_plan), "visits,", nrow(x$protocol$reference$arms), "arms\n")
  invisible(x)
}

study_format <- "study.portfolio/study/1"
study_parts <- c("format", "id", "origin", "seed", "study", "protocol", "conduct", "findings", "build", "source")
# The parts that belong to other tools: never looked into, and kept as they
# are when ds_write_config() writes over a file.
other_parts <- c("study", "build", "source")
most_seed <- 2^53 - 1

# What every study file says of itself, checked: its id and its seed.
config_head <- function(config) {
  if (!is.list(config) || !identical(config[["format"]], study_format)) {
    stop("This is not a study file of the format ", study_format, ".", call. = FALSE)
  }
  unknown <- sort_c(setdiff(names(config), study_parts))
  if (length(unknown)) {
    stop("A study file has no part called ", called(unknown[[1]]), ". Its parts are: ", paste(study_parts, collapse = ", "), ".",
      call. = FALSE
    )
  }
  check_document(config[setdiff(names(config), other_parts)], "study file", texts = 10000L)
  origin <- config[["origin"]]
  if (identical(origin, "public")) {
    stop("sim.data makes simulated data, and this study uses public data.", call. = FALSE)
  }
  if (!identical(origin, "simulated")) stop("The study file must say its origin: simulated or public.", call. = FALSE)
  id <- plain_date(config[["id"]])
  if (!is.character(id) || length(id) != 1L || !grepl("^[a-z0-9][a-z0-9-]*\\z", id, perl = TRUE)) {
    stop("The study file needs an id of lower-case letters, digits and hyphens that starts with a letter or a digit.", call. = FALSE)
  }
  seed <- plain_date(config[["seed"]])
  if (is.null(seed) || identical(seed, "")) stop("A simulated study needs a seed: a whole number or a text.", call. = FALSE)
  text <- is.character(seed) && length(seed) == 1L
  if (!text && !(is.numeric(seed) && length(seed) == 1L && is.finite(seed) && seed == round(seed) && abs(seed) <= most_seed)) {
    stop("The study file's seed must be a whole number or a text. Put a number above ", limit_text(most_seed), " in quotes.", call. = FALSE)
  }
  list(id = id, seed = seed)
}

called <- function(name) if (is_blank(name)) "\"\"" else brief(name)

# A date object, which some YAML readers make of an unquoted date, as text.
plain_date <- function(x) {
  if (inherits(x, "POSIXt") && length(x) == 1L && !is.na(x)) {
    at <- format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    return(sub("T00:00:00Z$", "", at))
  }
  if (inherits(x, "Date") && length(x) == 1L && !is.na(x)) format(x, "%Y-%m-%d") else x
}

# The same in the rows of a table.
plain_rows <- function(rows) {
  if (!is.list(rows) || is.data.frame(rows)) return(rows)
  lapply(rows, function(r) if (is.list(r)) lapply(r, plain_date) else r)
}

# The path of a file that a study file names. The study file may be anyone's,
# so the path stays in its folder: no address, no way up, and no link out.
file_inside <- function(file, folder) {
  outside <- function() {
    stop("The study file's protocol.file must name a file in the study file's own folder, such as trial.protocol.json: ",
      "not an address, and nothing outside the folder.",
      call. = FALSE
    )
  }
  if (length(file) != 1L || is.na(file) || is_blank(file) || grepl("[[:cntrl:]:\\\\]", file) || grepl("^[/~]", file) ||
      ".." %in% strsplit(file, "/", fixed = TRUE)[[1]]) {
    outside()
  }
  # Where it lies comes first: whether a file outside the folder exists is
  # nobody's business, so it is not looked for and the sentence is the same.
  folder <- normalizePath(folder, winslash = "/")
  inside <- function(path) startsWith(path, paste0(sub("/$", "", folder), "/"))
  # A path too long for the system makes R warn at every part, with the path in
  # each warning. The sentences below say enough.
  path <- tryCatch(suppressWarnings(follow_links(file, folder)), error = function(e) NULL)
  if (is.null(path) || !inside(path)) outside()
  # Once more as the system sees it: on Windows a folder can lead elsewhere
  # without being a link to R.
  path <- suppressWarnings(normalizePath(path, winslash = "/", mustWork = FALSE))
  if (!inside(path)) outside()
  if (!suppressWarnings(file.exists(path)) || dir.exists(path)) {
    # Not basename(): on Linux it stops at a path that is too long.
    name <- sub("^.*/", "", sub("/+$", "", file))
    stop("The study file names a protocol file that is not there: ", brief(name), ".", call. = FALSE)
  }
  path
}

# The path `file` leads to from `folder`, a path without links in it, with every
# link followed and nothing else asked: neither the file nor what a link points
# to need exist. NULL when the links go round in circles.
follow_links <- function(file, folder) {
  parts <- function(path) strsplit(path, "/", fixed = TRUE)[[1]]
  at <- sub("/$", "", folder)
  to_go <- parts(file)
  links <- 0L
  while (length(to_go)) {
    part <- to_go[[1]]
    to_go <- to_go[-1]
    if (part %in% c("", ".")) next
    if (part == "..") {
      at <- sub("/[^/]*$", "", at)
      next
    }
    link <- Sys.readlink(paste0(at, "/", part))
    if (is.na(link) || !nzchar(link)) {
      at <- paste0(at, "/", part)
      next
    }
    links <- links + 1L
    if (links > 40L) return(NULL)
    if (startsWith(link, "/")) at <- ""
    to_go <- c(parts(link), to_go)
  }
  at
}

#' What a study file sets, setting by setting
#'
#' One row for each parameter of [ds_params()] and then for each table you can
#' fill, in the package's order: what a run of the study file uses, where that
#' comes from, what the protocol says, and what the file changes. Nothing is
#' simulated.
#'
#' @param config A study file as [ds_config()] takes it: a path, the file already
#'   read into a list, or what `ds_config()` returned.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()].
#'
#' @return A data frame of texts, `NA` where there is nothing to say:
#' * `name`, `group`, `label` and `unit`, as in [ds_params()];
#' * `kind`: `setting` or `table`. The value of a table is its number of rows;
#' * `value`: what the run is given. What it makes of that by itself is not here:
#'   a `months` that only the run can work out is `NA`; the rows that `outliers`
#'   adds to `site_traits` are not counted; and an `n_planned` of 0, or an empty
#'   `phase`, `indication`, `study_title` or `product`, is one that the run fills
#'   in on the study record;
#' * `start`: the same with this one setting taken out of the file: what the
#'   protocol says, else the default, or what is worked out then;
#' * `from`: where `value` comes from: `study file`, `protocol`, `default`, or
#'   `worked out`, from the other settings;
#' * `planned`: what the protocol says, when it says it. No protocol file says what
#'   ends the study or which PK samples are taken, and its name is not the study's
#'   id, so `study_end`, `pk_samples` and `study_id` have none. Nor has `arms` when
#'   the protocol names no arms;
#' * `departs`: `protocol` when the value is not the planned one; `default` when
#'   nothing is planned and the file sets a value that is not the default. Tables
#'   are compared row by row. A value written in the file that is the same anyway
#'   does not depart, nor does one that is worked out.
#' @seealso [ds_config()], which reads and checks the file.
#' @export
#' @examples
#' x <- ds_settings(list(
#'   format = "study.portfolio/study/1", id = "demo-1", origin = "simulated", seed = 7,
#'   conduct = list(n_participants = 20, n_sites = 10)
#' ))
#' x[x$from == "study file", c("label", "value", "start", "departs")]
ds_settings <- function(config, workflows = ds_workflows()) {
  # settingsOf() of the browser engine gives the same rows. Change both, and run
  # tools/check-config.mjs.
  config <- ds_config(config, workflows)
  study <- study_settings(list(), list(), NULL, workflows, config)
  protocol <- config$protocol
  meta <- workflows$workflows[[root_id(workflows)]]$meta
  declared <- meta$Params %||% list()
  over_protocol <- function(params) over_params(protocol$params %||% list(), params, workflows)
  given <- over_protocol(config$params)
  same <- function(a, b) !is.null(a) && !is.null(b) && same_values(a, b)
  text <- function(x) if (is.null(x)) NA_character_ else limit_text(x)

  without <- function(nm) {
    given <- over_protocol(config$params[names(config$params) != nm])
    # What is left may not go together, such as an enrollment longer than the study.
    values <- tryCatch(resolve_params(given, declared, meta$ParamSums %||% list()), error = function(e) NULL)
    if (is.null(values)) return(given[[nm]] %||% declared[[nm]]$default)
    if (is_worked_out(declared[[nm]], values)) return(NULL)
    if (nm != "n_participants" || is.null(protocol)) return(values[[nm]])
    tryCatch(planned_size(values, declared[[nm]]$max)$n, error = function(e) NULL)
  }
  settings <- lapply(names(declared), function(nm) {
    d <- declared[[nm]]
    set <- nm %in% names(config$params)
    value <- if (!is_worked_out(d, study$values)) study$values[[nm]]
    # A study file cannot do without its id.
    start <- if (set && nm != "study_id") without(nm) else value
    planned <- if (!nm %in% c("study_id", "study_end") && !identical(protocol$params[[nm]], "")) protocol$params[[nm]]
    sized <- nm == "n_participants" && !is.null(protocol) && study$values$n_planned > 0
    from <- if (set) "study file" else if (nm %in% names(given)) "protocol" else
      if (same(value, d$default) && !sized) "default" else "worked out"
    changed <- !is.null(value) && !same(value, planned %||% d$default) && (!is.null(planned) || !same(value, start))
    list(value = text(value), start = text(start), from = from, planned = text(planned),
      departs = if (!changed) NA_character_ else if (is.null(planned)) "default" else "protocol")
  })
  by_protocol <- set_reference(workflows, protocol$reference)
  open <- ds_params(workflows, tables = TRUE)
  tables <- lapply(open$name, function(id) {
    rows <- function(set) reference_df(set$reference[[id]])
    value <- rows(study$workflows)
    start <- rows(by_protocol)
    by_plan <- id %in% names(protocol$reference)
    # A protocol without arms says nothing of them, and none has PK samples.
    planned <- by_plan && (nrow(start) > 0L || !id %in% c("arms", "pk_samples"))
    changed <- !same_rows(value, start) && (planned || !same_rows(value, rows(workflows)))
    list(
      value = text(nrow(value)), start = text(nrow(start)),
      from = if (id %in% names(config$reference)) "study file" else if (by_plan) "protocol" else "default",
      planned = if (planned) text(nrow(start)) else NA_character_,
      departs = if (!changed) NA_character_ else if (planned) "protocol" else "default"
    )
  })
  about <- ds_params(workflows)
  all <- c(settings, tables)
  each <- function(key) vapply(all, `[[`, "", key)
  data.frame(
    name = c(about$name, open$name), group = c(about$group, open$group),
    kind = rep(c("setting", "table"), c(length(settings), length(tables))),
    label = c(about$label, open$label), unit = c(about$unit, rep(NA_character_, length(tables))),
    value = each("value"), start = each("start"), from = each("from"), planned = each("planned"), departs = each("departs"),
    stringsAsFactors = FALSE
  )
}

# Whether two values, or two columns of them, are the same. R reads a number of
# 16 or 17 digits up to 4 parts in 10^16 off, so less than 1 in 10^15 is none.
same_values <- function(a, b) {
  near <- if (is.numeric(a) && is.numeric(b)) abs(a - b) <= 1e-15 * abs(b) else a == b
  identical(is.na(a), is.na(b)) && all(near, na.rm = TRUE)
}
same_rows <- function(a, b) nrow(a) == nrow(b) && all(mapply(same_values, a, b))

#' Write a study file, study.yaml
#'
#' Writes a study as a study file that [ds_config()] and [ds_run()] read:
#' `format`, `id`, `origin`, `seed`, and every setting and every table you can
#' fill in full, under `protocol`, `conduct` and `findings`. Running the file
#' gives the same study, row for row, also in a later version whose defaults
#' or protocol reader have changed (README says what is promised between
#' versions).
#'
#' * A protocol is written as the settings and tables it was read into, so the
#'   file no longer names a protocol file. It has no notes on the protocol.
#' * With `study_end: last_visit` the length is worked out again on each run, so
#'   `months` is left out.
#' * The study's id is its `study_id`, which a study file wants in lower-case
#'   letters, digits and hyphens. Another one is refused.
#'
#' A new file lacks two parts that the format asks for and sim.data does not
#' know: `study`, with at least a `title`, and `build`. Add them by hand; sim.data
#' reads the file without them. When there is a file already, of the same study,
#' its `study`, `build` and `source` parts are kept with everything in them.
#' Its comments are not kept, nor is the way it was laid out.
#'
#' @param x A run from [ds_run()], or a study from [ds_config()] (or the path of
#'   its file).
#' @param file The file to write: JSON when its name ends in `.json`, else YAML.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()]; a run
#'   brings its own.
#'
#' @return `file`, invisibly.
#' @export
#' @examples
#' f <- file.path(tempdir(), "demo-2.yaml")
#' r <- ds_run(list(study_id = "demo-2", n_participants = 20, n_sites = 2), seed = 3)
#' ds_write_config(r, f)
#' again <- ds_run(config = f)
#' identical(ds_table(r, "raw_ae"), ds_table(again, "raw_ae"))
#' ds_close(r)
#' ds_close(again)
ds_write_config <- function(x, file, workflows = ds_workflows()) {
  if (!is.character(file) || length(file) != 1L || is.na(file) || dir.exists(file)) {
    stop("`file` must be the path of one file to write.", call. = FALSE)
  }
  there <- file.exists(file)
  old <- if (there) read_document(file, "study", as_written = TRUE)
  if (inherits(x, "sim_data_run")) {
    values <- x$params
    workflows <- x$workflows
    seed <- x$seed
  } else {
    # The file itself, as when a study is written again in full, is read once.
    itself <- there && is.character(x) && length(x) == 1L && identical(normalizePath(x, mustWork = FALSE), normalizePath(file))
    x <- if (itself) read_config(values_of(old), workflows, folder = dirname(file)) else ds_config(x, workflows)
    study <- study_settings(list(), list(), NULL, workflows, x)
    values <- study$values
    workflows <- study$workflows
    seed <- x$seed
  }
  id <- values$study_id
  if (is.null(id) || !grepl("^[a-z0-9][a-z0-9-]*\\z", id, perl = TRUE)) {
    like <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower_ascii(id %||% "")))
    stop("A study file's id has only lower-case letters, digits and hyphens, and this study's is ", brief(id %||% "missing"),
      ". Run it with another study_id", if (nzchar(like)) paste0(", such as ", brief(like)), ".",
      call. = FALSE
    )
  }
  is_json <- is_json_name(file)
  kept <- list()
  if (there) {
    was <- config_head(values_of(old[setdiff(names(old), other_parts)]))$id
    if (was != id) {
      stop(basename(file), " is the file of another study, ", was, ". Give this one, ", id, ", a file of its own.", call. = FALSE)
    }
    kept <- old[intersect(other_parts, names(old))]
    check_document(kept, "study file, in its parts study, build and source,")
  }
  declared <- workflows$workflows[[root_id(workflows)]]$meta$Params
  tables <- Filter(function(r) isTRUE(r$replace), workflows$reference)
  # A seed that is a number is written as one, unless it is too large for some
  # readers to have it exactly; as text it draws the same.
  if (is.character(seed) && grepl("^(0|-?[1-9][0-9]{0,9})$", seed)) seed <- as.numeric(seed)
  if (is.numeric(seed) && abs(seed) > .Machine$integer.max) seed <- format(seed, scientific = FALSE, trim = TRUE)
  settings <- lapply(stats::setNames(nm = setting_groups), function(part) {
    nms <- Filter(function(nm) {
      nm != "study_id" && param_group(declared[[nm]]) == part && !is_worked_out(declared[[nm]], values)
    }, names(declared))
    rows <- Filter(function(r) table_group(r) == part, tables)
    c(values[nms], lapply(rows, table_rows))
  })
  parts <- c(list(format = study_format, id = id, origin = "simulated", seed = seed), kept, settings)
  parts <- parts[intersect(study_parts, names(parts))]
  text <- if (is_json) config_json(parts) else config_yaml(parts)
  bytes <- charToRaw(paste(c(enc2utf8(text), ""), collapse = "\n"))
  if (length(bytes) > if (is_json) most_json else most_yaml) {
    stop("This study makes a file larger than ", if (is_json) "10 MB, the most that is read." else
      "1 MB, the most that is read as YAML. Give it a name that ends in .json.", call. = FALSE)
  }
  if (!is_json && yaml_marks(as.integer(bytes)) > most_yaml_marks) {
    stop("This study makes a file with more names and rows than are read as YAML. Give it a name that ends in .json.", call. = FALSE)
  }
  # Written beside the file and moved over it, so a failure leaves it whole.
  part <- tempfile(paste0(".", basename(file), "-"), tmpdir = dirname(file))
  on.exit(unlink(part))
  writeBin(bytes, part)
  if (!file.rename(part, file)) stop("Could not write ", basename(file), ".", call. = FALSE)
  invisible(file)
}

# The rows of a reference table for a study file, each as config_flow() writes
# it: every column, but the optional ones that no row fills.
table_rows <- function(ref) {
  df <- reference_df(ref)
  full <- vapply(ref$columns, function(c) !isTRUE(c$optional) || !all(is.na(df[[c$name]])), TRUE)
  df <- df[full]
  if (!nrow(df)) return(list())
  cells <- Map(function(nm, x) paste0(config_text(nm), ": ", config_values(x)), names(df), df)
  structure(paste0("{", do.call(paste, c(unname(cells), sep = ", ")), "}"), class = "ds_rows")
}

# A value as JSON on one line, which is YAML too. `written` are the numbers and
# words of a kept part as they stood in the file (see read_document()).
config_flow <- function(x) {
  if (inherits(x, "written")) return(as.vector(x))
  if (is.null(x)) return("null")
  if (inherits(x, "Date")) x <- format(x, "%Y-%m-%d")
  if (is.list(x)) {
    v <- vapply(x, config_flow, "")
    if (is.null(names(x))) return(paste0("[", paste(v, collapse = ", "), "]"))
    return(paste0("{", paste0(config_text(names(x)), ": ", v, collapse = ", ")[length(v) > 0L], "}"))
  }
  if (is.character(x)) return(config_text(x))
  if (is.logical(x)) return(if (x) "true" else "false")
  if (x == round(x) && abs(x) < 1e15) return(sprintf("%.0f", x + 0)) # not -0
  short <- format(x, digits = 15, scientific = FALSE, trim = TRUE)
  if (as.numeric(short) == x) short else format(x, digits = 17, scientific = FALSE, trim = TRUE)
}

# The same for each value of a column, NA for null.
config_values <- function(x) {
  each <- unique(x[!is.na(x)])
  ifelse(is.na(x), "null", vapply(as.list(each), config_flow, "")[match(x, each)])
}

# Texts in double quotes, with every character escaped that JSON or YAML
# does not take as it is.
config_text <- function(x) {
  if (all(grepl("^[ !#-\\[\\]-~]*\\z", x, perl = TRUE))) return(paste0("\"", x, "\""))
  x <- gsub("\"", "\\\"", gsub("\\", "\\\\", enc2utf8(x), fixed = TRUE), fixed = TRUE)
  other <- !grepl("^[ -~]*\\z", x, perl = TRUE)
  x[other] <- vapply(x[other], function(one) {
    code <- utf8ToInt(one)
    odd <- code < 0x20 | (code >= 0x7f & code < 0xa0) | code %in% c(0x2028, 0x2029, 0xfeff, 0xfffe, 0xffff)
    ch <- intToUtf8(code, multiple = TRUE)
    ch[odd] <- sprintf("\\u%04x", code[odd])
    paste(ch, collapse = "")
  }, "")
  paste0("\"", x, "\"")
}

config_json <- function(parts) {
  one <- function(nm) {
    x <- parts[[nm]]
    # The parts of a study over several lines, a table's rows one to a line.
    if (is.list(x) && !is.null(names(x)) && length(x)) {
      v <- vapply(x, function(y) {
        if (inherits(y, "ds_rows")) paste0("[\n", paste0("      ", y, collapse = ",\n"), "\n    ]")
        else config_flow(y)
      }, "")
      x <- paste0("{\n", paste0("    ", config_text(names(x)), ": ", v, collapse = ",\n"), "\n  }")
    } else {
      x <- config_flow(x)
    }
    paste0("  ", config_text(nm), ": ", x)
  }
  c("{", paste(vapply(names(parts), one, ""), collapse = ",\n"), "}")
}

config_yaml <- function(parts) {
  key <- function(nm) {
    plain <- grepl("^[A-Za-z_][A-Za-z0-9_.-]*$", nm) &
      !tolower(nm) %in% c("y", "n", "yes", "no", "on", "off", "true", "false", "null")
    ifelse(plain, nm, config_text(nm))
  }
  block <- function(x, indent) {
    pad <- strrep(" ", indent)
    unlist(Map(function(nm, v) {
      if (inherits(v, "ds_rows")) c(nm, paste0(pad, "  - ", v))
      else if (is.list(v) && !is.null(names(v)) && length(v)) c(nm, block(v, indent + 2L))
      else paste(nm, config_flow(v))
    }, paste0(pad, key(names(x)), ":"), x), use.names = FALSE)
  }
  says <- list(
    protocol = "# What the protocol says.", conduct = "# How the trial is assumed to go.",
    findings = "# Errors planted on purpose."
  )
  out <- c("# A study for sim.data. All of its data is simulated.", "")
  for (nm in names(parts)) {
    if (is.list(parts[[nm]])) out <- c(out, "", says[[nm]])
    out <- c(out, block(parts[nm], 0L))
  }
  out
}
