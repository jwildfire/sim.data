#' Read a protocol into the settings of a study
#'
#' Turns a protocol into what [ds_run()] takes: study parameters, rows for the
#' reference tables, and notes on what the protocol asks for that is not
#' simulated. [ds_run()] does this itself when it is given `protocol`; call
#' `ds_protocol()` to look at the settings, or change them, before a run.
#'
#' The protocol is a document of the format `study.builder/protocol/1`, which
#' study.builder reads from a CDISC USDM study definition and saves. What is
#' used of it:
#'
#' * its visits, each with a study day and a window (`visit_plan`). The visit
#'   that ends treatment is the last one in a treatment epoch;
#' * its schedule: vital signs and lab tests are taken at the visits whose
#'   activities stand for them (`visit_forms`, `visit_labs`, `lab_tests`).
#'   Lab tests are matched by name to the reference table `lab_catalog`,
#'   whose units and ranges are generic adult values written for simulation:
#'   one range for every participant, not from a cited source or a
#'   laboratory, and not for clinical use;
#' * its arms, at equal weights, since the format holds no ratio (`arms`);
#' * its name, phase, indication, title and planned number of participants,
#'   for the study record.
#'
#' The notes describe the protocol itself, not what a caller of [ds_run()]
#' puts in its place. In a JSON file that gives a name twice, the last one
#' counts.
#'
#' The study runs until the last participant enrolled has had the last planned
#' visit. Give `months` in `params` to stop it earlier.
#'
#' @param protocol A path to a JSON or YAML file, or the protocol already read
#'   into a list.
#' @param workflows A `sim_data_workflows` object from [ds_workflows()], for
#'   its lab catalog.
#'
#' @return A `sim_data_protocol` object: a list with `params` (named list),
#'   `reference` (named list of data frames) and `notes` (character).
#' @export
#' @examples
#' p <- ds_protocol(list(
#'   format = "study.builder/protocol/1", name = "Example 1", arms = list("Placebo", "Drug"),
#'   visits = list(
#'     list(id = "v1", name = "Screening", day = -14),
#'     list(id = "v2", name = "Baseline", day = 1),
#'     list(id = "v3", name = "Week 4", day = 29, before = 3, after = 3)
#'   ),
#'   activities = list(
#'     list(id = "a1", name = "Vital signs", domain = "VS"),
#'     list(id = "a2", name = "Chemistry", domain = "LB")
#'   ),
#'   schedule = list(v1 = list("a1", "a2"), v2 = list("a1"), v3 = list("a1", "a2"))
#' ))
#' p
#' r <- ds_run(list(n_participants = 20, n_sites = 2), protocol = p)
#' table(ds_table(r, "raw_visit")$foldername)
#' ds_close(r)
ds_protocol <- function(protocol, workflows = ds_workflows()) {
  # The JavaScript reader (site/engine/protocol.mjs) gives the same settings
  # and the same messages. Change both, and run tools/check-protocol.mjs.
  p <- read_protocol_file(protocol)
  items <- function(key) items_of(p[[key]], paste0("The protocol's ", key))
  notes <- character()
  listed <- function(x) paste(x, collapse = "; ")

  visits <- lapply(items("visits"), function(v) {
    id <- protocol_text(v, "id")
    name <- protocol_text(v, "name")
    if (!nzchar(id)) stop(if (nzchar(name)) paste("The visit", brief(name)) else "A visit of the protocol", " has no id.", call. = FALSE)
    if (!nzchar(name)) name <- id
    day <- field(v, "day")
    if (!is_whole(day)) stop("The visit ", brief(name), " needs a study day, in whole days.", call. = FALSE)
    if (day == 0) {
      stop("The visit ", brief(name), " is on study day 0, which does not exist: day 1 is the day of first dose ",
        "and day -1 the day before it.",
        call. = FALSE
      )
    }
    list(
      id = id, name = name, epoch = protocol_text(v, "epoch"), day = day,
      before = field(v, "before") %||% 0, after = field(v, "after") %||% 0
    )
  })
  if (!length(visits)) stop("The protocol has no visits.", call. = FALSE)
  visits <- visits[order(vapply(visits, function(v) as.numeric(v$day), 0))]
  name <- vapply(visits, `[[`, "", "name")
  id <- vapply(visits, `[[`, "", "id")
  if (anyDuplicated(name)) stop("There is more than one visit called ", brief(name[duplicated(name)][[1]]), ".", call. = FALSE)
  if (anyDuplicated(id)) stop("The protocol has more than one visit with the id ", brief(id[duplicated(id)][[1]]), ".", call. = FALSE)
  day <- vapply(visits, function(v) as.numeric(v$day), 0)

  # The last visit of a treatment epoch ends treatment.
  epochs <- items_of(field(field(p, "design"), "epochs"), "The protocol's list of epochs")
  treats <- unlist(lapply(epochs, function(e) {
    if (tolower_ascii(protocol_text(e, "type")) %in% c("treatment", "treatment epoch")) protocol_text(e, "name")
  }))
  ends <- which(vapply(visits, `[[`, "", "epoch") %in% treats & day > 0)
  if (!length(ends)) {
    ends <- length(visits)
    notes <- c(notes, "The protocol does not say which visits are treatment, so treatment ends at the last visit.")
  }
  ends <- max(ends)
  plan <- list(
    visit_n = seq_along(visits), visnam = name, visit_day = day,
    visit_before = lapply(visits, `[[`, "before"), visit_after = lapply(visits, `[[`, "after"),
    ends_treatment = seq_along(visits) == ends
  )

  # The activities, and the lab tests each stands for.
  activities <- lapply(items("activities"), function(a) {
    id <- protocol_text(a, "id")
    name <- protocol_text(a, "name")
    if (!nzchar(id)) {
      stop(if (nzchar(name)) paste("The activity", brief(name)) else "An activity of the protocol", " has no id.", call. = FALSE)
    }
    list(
      id = id, name = name, domain = protocol_text(a, "domain"),
      collects = Filter(nzchar, vapply(items_of(field(a, "collects"), paste("What the activity", brief(name), "collects")), clean_text, ""))
    )
  })
  act_id <- vapply(activities, `[[`, "", "id")
  labs <- lab_reader(workflows)
  schedule <- p[["schedule"]]
  if (!is.null(schedule) && (!is.list(schedule) || is.null(names(schedule)))) {
    stop("The protocol's schedule must list activities by visit id.", call. = FALSE)
  }
  unused <- character()
  forms <- list()
  drawn <- list()
  for (i in seq_along(visits)) {
    here <- vapply(items_of(field(schedule, id[[i]]), paste("The schedule of the visit", brief(name[[i]]))), clean_text, "")
    k <- match(here, act_id)
    if (anyNA(k)) {
      stop("The schedule of the visit ", brief(name[[i]]), " names the activity ", brief(here[is.na(k)][[1]]),
        ", which the protocol does not have.",
        call. = FALSE
      )
    }
    here <- activities[sort(unique(k))]
    domain <- vapply(here, `[[`, "", "domain")
    unused <- union(unused, vapply(here[!domain %in% c("VS", "LB", "AE")], `[[`, "", "name"))
    tests <- sort(unique(unlist(lapply(here[domain == "LB"], labs$tests_of))))
    form <- c(
      "VISIT", if (i == 1L) c("DM", "IE"), if ("VS" %in% domain) "VS", if (length(tests)) "LB",
      if (i == ends || i == length(visits)) "DS"
    )
    forms[[i]] <- data.frame(form_visit = name[[i]], form = form)
    if (length(tests)) drawn[[i]] <- data.frame(lab_visit = name[[i]], lab_n = tests)
  }
  lost <- sort_c(setdiff(names(schedule), id))
  if (length(lost)) stop("The schedule names the visit id ", brief(lost[[1]]), ", which the protocol does not have.", call. = FALSE)

  arms <- vapply(items("arms"), clean_text, "")
  if (!length(arms)) {
    notes <- c(notes, "The protocol has no arms, so the study cannot run until it is given arms (the reference table arms).")
  }
  if (length(arms) > 1L) {
    notes <- c(notes, "The protocol gives no randomization ratio, so every arm has the same weight.")
  }

  # The study record.
  params <- list(therapeutic_area = "", months = 0L)
  study_id <- gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", protocol_text(p, "name")))
  if (nzchar(study_id)) params$study_id <- study_id
  facts <- c(phase = "phase", indication = "indication", study_title = "title")
  for (nm in names(facts)) {
    v <- protocol_text(p, facts[[nm]])
    if (nzchar(v)) params[[nm]] <- v
  }
  missing <- c(facts[setdiff(names(facts), names(params))], "product")
  notes <- c(
    notes, "The protocol names no therapeutic area, so the study record leaves it empty.",
    paste0("Not in the protocol, so made up on the study record: ", paste(missing, collapse = ", "), ".")
  )
  planned <- p[["participants"]]
  if (is_whole(planned) && planned > 0) {
    params$n_planned <- as.integer(planned)
    notes <- c(notes, paste0(
      "The protocol plans ", params$n_planned, " participants; the setting n_participants says how many are screened."
    ))
  }

  if (length(unused)) {
    notes <- c(notes, paste0("Activities that are not simulated (", length(unused), "): ", listed(unused), "."))
  }
  catalog <- labs$tables()
  if (length(catalog$yes_no)) {
    notes <- c(notes, paste0(
      "Lab tests left out, since their result is not a number (", length(catalog$yes_no), "): ",
      listed(catalog$yes_no), "."
    ))
  }
  if (length(catalog$no_range)) {
    notes <- c(notes, paste0(
      "Lab tests recorded without a result, since the lab catalog has no range for them (",
      length(catalog$no_range), "): ", listed(catalog$no_range), "."
    ))
  }
  if (length(catalog$no_tests)) {
    notes <- c(notes, paste0(
      "Lab activities left out, since the protocol does not say which tests they hold (",
      length(catalog$no_tests), "): ", listed(catalog$no_tests), "."
    ))
  }

  # Checks the types of the plan, whose windows come straight from the file.
  plan_rows <- lapply(seq_along(visits), function(i) lapply(plan, function(x) x[[i]]))
  ref <- workflows$reference$visit_plan
  ref$rows <- reference_rows(plan_rows, ref)
  none <- function(cols) as.data.frame(stats::setNames(rep(list(character()), length(cols)), cols))
  structure(list(
    params = params,
    reference = list(
      arms = data.frame(arm_n = seq_along(arms), arm_name = arms, arm_weight = rep(1L, length(arms))),
      lab_tests = catalog$lab_tests,
      pk_samples = none(c("pk_n", "pk_visit", "pk_day", "pktpt", "pk_time")),
      visit_forms = do.call(rbind, forms),
      visit_labs = if (length(drawn)) do.call(rbind, drawn) else none(c("lab_visit", "lab_n")),
      visit_plan = reference_df(ref)
    ),
    notes = notes
  ), class = "sim_data_protocol")
}

#' @export
print.sim_data_protocol <- function(x, ...) {
  p <- vapply(x$params, format, character(1))
  cat("<sim_data_protocol>\n params:", paste0(names(p), " = ", p, collapse = ", "), "\n")
  cat(" rows:", paste0(names(x$reference), " ", vapply(x$reference, nrow, 1L), collapse = ", "), "\n")
  if (length(x$notes)) cat(paste0(" - ", x$notes, "\n"), sep = "")
  invisible(x)
}

# The protocol as a list, from a file or as given. JSON is read as
# JavaScript reads it, so that a file gives the same study in both engines.
read_protocol_file <- function(protocol) {
  if (is.character(protocol) && length(protocol) == 1L && !is.na(protocol)) {
    if (!file.exists(protocol) || dir.exists(protocol)) stop("There is no protocol file at ", protocol, ".", call. = FALSE)
    unread <- "The protocol file could not be read: "
    bytes <- readBin(protocol, "raw", file.size(protocol))
    if (any(bytes == as.raw(0))) stop(unread, "it holds a NUL character.", call. = FALSE)
    text <- rawToChar(bytes)
    if (!validUTF8(text)) stop(unread, "it is not UTF-8 text.", call. = FALSE)
    Encoding(text) <- "UTF-8"
    text <- sub("^\ufeff", "", text)
    protocol <- tryCatch(
      if (grepl("\\.ya?ml$", protocol, ignore.case = TRUE)) {
        # Never run R code that a file holds.
        yaml::yaml.load(text, eval.expr = FALSE, handlers = list(seq = as.list))
      } else {
        last_of_each_name(jsonlite::parse_json(mark_unstorable(text)))
      },
      error = function(e) stop(unread, conditionMessage(e), call. = FALSE)
    )
  }
  if (!is.list(protocol) || !identical(protocol[["format"]], "study.builder/protocol/1")) {
    stop("This is not a protocol of the format study.builder/protocol/1.", call. = FALSE)
  }
  if (!all_storable(protocol)) stop("The protocol holds a character that cannot be stored.", call. = FALSE)
  protocol
}

# JSON may escape two things that are no text a database can hold: a NUL and
# half of a surrogate pair. jsonlite would cut the text there or fail. They
# are read as U+FFFF, which stands for no character, and refused after.
mark_unstorable <- function(json) {
  at <- gregexpr("\\\\(u[0-9A-Fa-f]{4}|.)", json, perl = TRUE)
  esc <- regmatches(json, at)[[1]]
  code <- rep(-1L, length(esc))
  u <- nchar(esc) == 6L
  code[u] <- strtoi(substring(esc[u], 3L), 16L)
  if (!any(code == 0L | (code >= 0xD800 & code <= 0xDFFF))) return(json)
  n <- length(esc)
  pos <- as.integer(at[[1]])
  touches <- c(pos[-1] == pos[-n] + 6L, FALSE)[seq_len(n)]
  high <- code >= 0xD800 & code <= 0xDBFF
  low <- code >= 0xDC00 & code <= 0xDFFF
  pair <- high & touches & c(low[-1], FALSE)[seq_len(n)]
  bad <- code == 0L | (high & !pair) | (low & !c(FALSE, pair[-n])[seq_len(n)])
  esc[bad] <- "\\uffff"
  regmatches(json, at) <- list(esc)
  json
}

# JSON.parse() keeps the last value of a name given twice, in the place of
# the first. jsonlite keeps both.
last_of_each_name <- function(x) {
  if (!is.list(x)) return(x)
  nm <- names(x)
  if (anyDuplicated(nm)) {
    one <- unique(nm)
    x <- x[length(nm) + 1L - match(one, rev(nm))]
  }
  lapply(x, last_of_each_name)
}

all_storable <- function(x) {
  if (is.list(x)) return(all(storable(names(x))) && all(vapply(x, all_storable, TRUE)))
  !is.character(x) || all(storable(x))
}

is_whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x == round(x) && abs(x) <= .Machine$integer.max

# Text of a protocol: without space at its ends; "" for anything but text.
clean_text <- function(x) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) return("")
  if (nchar(x) > 10000L) stop("The protocol holds a text of more than 10,000 characters.", call. = FALSE)
  gsub("^[ \t\r\n]+|[ \t\r\n]+$", "", enc2utf8(x))
}
# A list of a protocol: an unnamed list, or nothing.
items_of <- function(x, what) {
  if (is.null(x)) return(list())
  if (!is.list(x) || !is.null(names(x))) stop(what, " must be a list.", call. = FALSE)
  x
}
field <- function(x, key) if (is.list(x) && nzchar(key)) x[[key]]
protocol_text <- function(x, key) clean_text(field(x, key))

# Lower case for A to Z only, the same in every locale and in JavaScript.
tolower_ascii <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)

# Looks lab tests up in lab_catalog by name and collects what a protocol asks
# for: tests_of(activity) gives the numbers of its tests, tables() the rows of
# lab_tests they need and the names set aside.
lab_reader <- function(workflows) {
  catalog <- reference_df(workflows$reference$lab_catalog)
  names_of <- strsplit(catalog$lab_names, "|", fixed = TRUE)
  known <- stats::setNames(rep(seq_along(names_of), lengths(names_of)), unlist(names_of))
  used <- integer()
  own <- list()
  aside <- list(yes_no = character(), no_range = character(), no_tests = character())

  plain <- function(x) {
    x <- gsub("\\([^()]*\\)", " ", tolower_ascii(x))
    gsub("^ | $", "", gsub("[^a-z0-9%+]+", " ", x))
  }
  look_up <- function(x, kind) {
    x <- plain(x)
    short <- gsub("( concentration| count| of blood| in blood| in serum or plasma| in serum plasma| in serum| in plasma)+$", "", x)
    for (key in c(x, short)) {
      i <- if (nzchar(key) && key %in% names(known)) known[[key]] else NA
      if (!is.na(i) && catalog$cat_kind[[i]] %in% kind) return(i)
    }
    NA
  }
  test_number <- function(test, panel) {
    i <- look_up(test, c("test", "yes_no"))
    if (is.na(i) && !grepl("(^| )presence( |$)", plain(test))) {
      # Not in the catalog: a test of its own with no range.
      if (is.null(own[[test]])) {
        own[[test]] <<- list(n = 1001L + length(own), battery = panel)
        aside$no_range <<- c(aside$no_range, test)
      }
      return(own[[test]]$n)
    }
    if (is.na(i) || catalog$cat_kind[[i]] == "yes_no") {
      aside$yes_no <<- union(aside$yes_no, test)
      return(integer())
    }
    used <<- union(used, i)
    catalog$cat_n[[i]]
  }
  tests_of <- function(activity) {
    if (length(activity$collects)) return(unlist(lapply(activity$collects, test_number, panel = activity$name)))
    # No tests listed: the activity is one test, or names one or more panels.
    i <- look_up(activity$name, c("test", "yes_no"))
    if (!is.na(i)) return(test_number(activity$name, activity$name))
    parts <- strsplit(activity$name, "[,;&/]| and ")[[1]]
    i <- unlist(lapply(parts, look_up, kind = "panel"))
    battery <- catalog$battrnam[i[!is.na(i)]]
    if (!length(battery)) {
      aside$no_tests <<- union(aside$no_tests, activity$name)
      return(integer())
    }
    i <- which(catalog$cat_kind == "test" & catalog$battrnam %in% battery)
    used <<- union(used, i)
    catalog$cat_n[i]
  }
  tables <- function() {
    # A test worked out from another needs that one in the table too.
    from <- catalog$lb_from[used]
    rows <- sort(union(used, match(from[!is.na(from)], catalog$cat_n)))
    cols <- vapply(workflows$reference$lab_tests$columns, `[[`, "", "name")
    out <- catalog[rows, c("cat_n", setdiff(cols, "lb_test_n"))]
    names(out)[[1]] <- "lb_test_n"
    if (length(own)) {
      add <- out[rep(NA_integer_, length(own)), ]
      add$lb_test_n <- vapply(own, `[[`, 1L, "n")
      add$battrnam <- toupper_ascii(vapply(own, `[[`, "", "battery"))
      add$lbtstnam <- names(own)
      add$lb_graded <- FALSE
      out <- rbind(out, add)
    }
    rownames(out) <- NULL
    c(list(lab_tests = out), aside)
  }
  list(tests_of = tests_of, tables = tables)
}

toupper_ascii <- function(x) chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x)
