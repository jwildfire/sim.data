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
#'   laboratory, and not for clinical use. ECGs and scores are known by the
#'   names of their activities: an ECG is taken where one is scheduled
#'   (`visit_ecgs`), and a score, such as MMSE, is listed with its visits
#'   (`visit_scores`) and simulated when you give it settings (`scores`) under
#'   the name it has in the protocol;
#' * its arms (`arms`), each a name, or a name and a weight; a name alone has
#'   weight 1;
#' * its name, phase, indication, title, therapeutic area, product and planned
#'   number of participants, for the study record.
#'
#' What an activity stands for is its `domain`: `VS` for vital signs, `LB` for
#' lab tests, `AE` for adverse events. Where a file leaves the domain out, the
#' activity's name says it, and what it collects. An activity with a domain of
#' `null` is not simulated, but for an ECG or a score: the format has no domain
#' for them, so they are known by their names.
#'
#' `acronym`, `short_title`, `age` and `eligibility` are known and not
#' simulated. The file's own `notes`, such as those on what a study design holds
#' that is not in the protocol file, come back among the notes, marked as the
#' file's own words: each on one line, cut at 1,000 characters. A USDM file itself is refused: study.builder reads it and saves
#' it as a protocol file.
#'
#' The notes describe the protocol itself, not what a caller of [ds_run()]
#' puts in its place. In a JSON file that gives a name twice, the last one
#' counts.
#'
#' The study runs until the last participant enrolled has had the last planned
#' visit (`study_end` is `last_visit`). Give `months` to end it by its length.
#'
#' @param protocol A path to a JSON or YAML file, or the protocol already read
#'   into a list. A YAML file is plain YAML, with the limits of [ds_config()].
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
    visit_n = seq_along(visits), visit_name = name, visit_day = day,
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
    if (!nzchar(name)) name <- id
    collects <- Filter(nzchar, clean_texts(items_of(field(a, "collects"), paste("What the activity", brief(name), "collects"))))
    # A domain that is left out is worked out: first by what the name says the
    # activity is, then by the words of its name and of what it collects. One
    # of null says that it is not simulated, but for an ECG or a score: see
    # activity_kind().
    domain <- if ("domain" %in% names(a)) protocol_text(a, "domain") else activity_kind(name, "")
    said <- c(name, collects)
    if (!nzchar(domain) && !"domain" %in% names(a)) domain <- domain_of(said)
    # One activity stands for one thing. What the words of an ECG or a score
    # also name is not simulated for it: see also_names().
    also <- if (!"domain" %in% names(a) && domain %in% c("EG", "QS")) also_names(said, domain)
    list(id = id, name = name, domain = domain, collects = collects, also = also)
  })
  act_id <- vapply(activities, `[[`, "", "id")
  schedule <- p[["schedule"]]
  if (!is.null(schedule) && (!is.list(schedule) || is.null(names(schedule)))) {
    stop("The protocol's schedule must list activities by visit id.", call. = FALSE)
  }
  # The places of each visit's activities in the list of activities.
  row <- match(id, names(schedule))
  here <- lapply(seq_along(visits), function(i) {
    ids <- clean_texts(items_of(if (!is.na(row[[i]])) schedule[[row[[i]]]], paste("The schedule of the visit", brief(name[[i]]))))
    k <- match(ids, act_id)
    if (anyNA(k)) {
      stop("The schedule of the visit ", brief(name[[i]]), " names the activity ", brief(ids[is.na(k)][[1]]),
        ", which the protocol does not have.",
        call. = FALSE
      )
    }
    sort(unique(k))
  })
  lost <- sort_c(setdiff(names(schedule), id))
  if (length(lost)) stop("The schedule names the visit id ", brief(lost[[1]]), ", which the protocol does not have.", call. = FALSE)

  # What each visit collects.
  domain <- vapply(activities, `[[`, "", "domain")
  kind <- activity_kind(vapply(activities, `[[`, "", "name"), domain)
  used <- unique(unlist(here))
  unused <- unique(vapply(activities[used[!kind[used] %in% c("VS", "LB", "AE", "EG", "QS")]], `[[`, "", "name"))
  lab <- used[domain[used] == "LB"]
  catalog <- read_labs(activities[lab], workflows)
  drawn <- list()
  for (i in seq_along(visits)) {
    drawn[[i]] <- sort(unique(as.integer(unlist(catalog$tests[match(intersect(here[[i]], lab), lab)]))))
    if (sum(lengths(drawn)) > 20000L) {
      stop("The protocol asks for more than 20,000 lab tests, counted at every visit.", call. = FALSE)
    }
  }
  scores <- list()
  for (i in seq_along(visits)) {
    scores[[i]] <- unique(vapply(activities[here[[i]][kind[here[[i]]] == "QS"]], `[[`, "", "name"))
    if (sum(lengths(scores)) > 20000L) stop("The protocol asks for more than 20,000 scores, counted at every visit.", call. = FALSE)
  }
  form <- lapply(seq_along(visits), function(i) {
    c(
      "VISIT", if (i == 1L) c("DM", "IE"), if ("VS" %in% domain[here[[i]]]) "VS", if (length(drawn[[i]])) "LB",
      if (i == ends || i == length(visits)) "DS"
    )
  })

  # An arm is a name, or a name and its weight.
  arms <- lapply(items("arms"), function(a) {
    if (!is.list(a)) return(list(name = clean_text(a), weight = 1, weighed = FALSE))
    name <- protocol_text(a, "name")
    weight <- field(a, "weight")
    if (!is.null(weight) && !(is.numeric(weight) && length(weight) == 1L && is.finite(weight))) {
      stop("The arm ", brief(name), " needs a weight that is a number.", call. = FALSE)
    }
    list(name = name, weight = as.numeric(weight %||% 1), weighed = !is.null(weight))
  })
  ecg <- name[vapply(here, function(k) "EG" %in% kind[k], logical(1))]

  # The ECGs and scores whose words also name vital signs or lab tests, at a
  # visit that has none from any other activity.
  by_name <- which(lengths(lapply(activities, `[[`, "also")) > 0L)
  collected <- lapply(activities[by_name], `[[`, "collects")
  tests <- unique(as.character(unlist(collected)))
  tests <- tests[!is.na(lab_finder(workflows)$look_up(tests, "test"))]
  vitals <- by_name[vapply(activities[by_name], function(a) a$also[["vitals"]], TRUE)]
  labs <- by_name[vapply(activities[by_name], function(a) a$also[["labs"]] || any(a$collects %in% tests), TRUE)]
  without <- function(k, has) {
    at <- unlist(lapply(here[!has], function(x) x[x %in% k]))
    unique(vapply(activities[at], `[[`, "", "name"))
  }
  bare <- list(
    "vital signs" = without(vitals, vapply(here, function(k) "VS" %in% domain[k], TRUE)),
    "lab tests" = without(labs, lengths(drawn) > 0L)
  )

  if (!length(arms)) {
    notes <- c(notes, "The protocol has no arms, so the study cannot run until it is given arms (the reference table arms).")
  }
  if (length(arms) > 1L && !any(vapply(arms, `[[`, TRUE, "weighed"))) {
    notes <- c(notes, "The protocol gives no randomization ratio, so every arm has the same weight.")
  }

  # The study record.
  params <- list(study_end = "last_visit")
  study_id <- gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", protocol_text(p, "name")))
  if (nzchar(study_id)) params$study_id <- study_id
  facts <- c(phase = "phase", indication = "indication", study_title = "title", product = "product", therapeutic_area = "therapeutic_area")
  for (nm in names(facts)) {
    v <- protocol_text(p, facts[[nm]])
    if (nzchar(v)) params[[nm]] <- v
  }
  missing <- facts[setdiff(names(facts), names(params))]
  if ("therapeutic_area" %in% missing) {
    # Its default is an area, Oncology, which this protocol does not name.
    params$therapeutic_area <- ""
    notes <- c(notes, "The protocol names no therapeutic area, so the study record leaves it empty.")
    missing <- setdiff(missing, "therapeutic_area")
  }
  if (length(missing)) {
    notes <- c(notes, paste0("Not in the protocol, so made up on the study record: ", paste(missing, collapse = ", "), "."))
  }
  planned <- p[["participants"]]
  if (is.numeric(planned) && length(planned) == 1L && is.finite(planned) && planned == round(planned) && planned > 0) {
    params$n_planned <- if (is_whole(planned)) as.integer(planned) else planned
    notes <- c(notes, paste0(
      "The protocol plans ", limit_text(planned), " participants. Unless it is given n_participants, a run screens enough to ",
      "enroll about the number planned: a few more or fewer, by chance."
    ))
  } else if (!is.null(planned)) {
    notes <- c(notes, "The protocol's planned number of participants is not a whole number above 0, so it is not used.")
  }

  shown <- Filter(function(key) !is.null(p[[key]]) && !identical(p[[key]], ""), c("acronym", "short_title", "age", "eligibility"))
  if (length(shown)) notes <- c(notes, paste0("In the protocol and not simulated: ", paste(shown, collapse = ", "), "."))
  unknown <- unknown_fields(p)
  if (length(unknown)) {
    notes <- c(notes, paste0(
      "Fields of the protocol that sim.data does not know (", length(unknown), "): ", brief(listed(unknown), 1000L), "."
    ))
  }
  if (length(unused)) {
    notes <- c(notes, paste0("Activities that are not simulated (", length(unused), "): ", listed(unused), "."))
  }
  if (length(unlist(scores))) {
    rated <- unique(vapply(activities[used[kind[used] == "QS"]], `[[`, "", "name"))
    notes <- c(notes, paste0(
      "Scores the protocol measures, each simulated only when the reference table scores has a row for it (",
      length(rated), "): ", listed(rated), "."
    ))
  }
  for (what in names(bare)) if (length(bare[[what]])) {
    notes <- c(notes, paste0(
      "Activities read as an ECG or a score by their name, at a visit where no other activity gives the ", what,
      " that their words also name, so that visit has none unless you give it some (", length(bare[[what]]), "): ",
      brief(listed(bare[[what]]), 1000L), "."
    ))
  }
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

  # What the file says of itself, such as what a study design held that a
  # protocol file has no place for: its own words, marked as such.
  own <- p[["notes"]]
  own <- clean_texts(if (is.character(own) && length(own) == 1L) list(own) else items("notes"))
  own <- unique(own[nzchar(own)])
  if (length(own)) notes <- c(notes, paste0("The protocol file's own words: \"", brief(own, 1000L), "\""))

  # Checks the types of the plan, whose windows come straight from the file.
  plan_rows <- lapply(seq_along(visits), function(i) lapply(plan, function(x) x[[i]]))
  ref <- workflows$reference$visit_plan
  ref$rows <- reference_rows(plan_rows, ref)
  none <- function(cols) as.data.frame(stats::setNames(rep(list(character()), length(cols)), cols))
  structure(list(
    params = params,
    reference = list(
      arms = data.frame(
        arm_n = seq_along(arms), arm_name = vapply(arms, `[[`, "", "name"), arm_weight = vapply(arms, `[[`, 0, "weight")
      ),
      lab_tests = catalog$lab_tests,
      pk_samples = none(c("pk_n", "pk_visit", "pk_day", "pk_name", "pk_time")),
      visit_ecgs = data.frame(ecg_visit = ecg),
      visit_forms = data.frame(form_visit = rep(name, lengths(form)), form = unlist(form)),
      visit_labs = data.frame(lab_visit = rep(name, lengths(drawn)), lab_name = catalog$lab_tests$lab_name[match(unlist(drawn), catalog$lab_tests$lb_test_n)]),
      visit_plan = reference_df(ref),
      visit_scores = data.frame(score_visit = rep(name, lengths(scores)), score_name = as.character(unlist(scores)))
    ),
    notes = one_line(notes)
  ), class = "sim_data_protocol")
}

#' @export
print.sim_data_protocol <- function(x, ...) {
  p <- one_line(vapply(x$params, format, character(1)))
  cat("<sim_data_protocol>\n params:", paste0(names(x$params), " = ", p, collapse = ", "), "\n")
  cat(" rows:", paste0(names(x$reference), " ", vapply(x$reference, nrow, 1L), collapse = ", "), "\n")
  if (length(x$notes)) cat(paste0(" - ", x$notes, "\n"), sep = "")
  invisible(x)
}

# The fields of the format study.builder/protocol/1, for those that this
# reader does not know: of the protocol itself, and of what its lists hold.
protocol_fields <- c(
  "format", "name", "title", "acronym", "short_title", "source", "phase", "indication", "therapeutic_area", "product",
  "participants", "age", "arms", "epochs", "visits", "activities", "schedule", "design", "eligibility", "notes"
)
item_fields <- list(
  arms = c("name", "weight"), visits = c("id", "name", "epoch", "day", "before", "after"),
  activities = c("id", "name", "domain", "collects")
)
unknown_fields <- function(p) {
  within <- lapply(names(item_fields), function(key) {
    extra <- setdiff(unlist(lapply(p[[key]], function(x) if (is.list(x)) names(x))), item_fields[[key]])
    if (length(extra)) paste0(key, ".", extra)
  })
  sort_c(c(setdiff(names(p), protocol_fields), unlist(within)))
}

# The domain an activity stands for, by its name and what it collects, in
# words the format's own package uses; "" for none.
domain_of <- function(words) {
  said <- tolower_ascii(paste(words, collapse = " "))
  known <- c(
    VS = "vital|blood pressure|temperature|weight|height|pulse|heart rate|respirat",
    LB = paste0("hematolog|haematolog|chemistry|urinalysis|uninalysis|laborator|\\blabs?\\b|a1c|serolog|coagulation|",
                "specimen|blood sample|serum|plasma"),
    AE = "adverse"
  )
  for (domain in names(known)) if (grepl(known[[domain]], said, perl = TRUE)) return(domain)
  ""
}

# Whether the words of an ECG or a score also name vital signs, or lab tests:
# whole words that name a measurement, since "Vitality" and "Respiratory
# Questionnaire" name none. What it collects is looked up in lab_catalog
# besides. An ECG has a heart rate of its own. domain_of() is looser, and says
# what an activity is that is neither.
also_names <- function(words, domain) {
  said <- gsub("[^a-z0-9|]+", " ", tolower_ascii(paste(words, collapse = " | ")))
  vitals <- paste0(
    "vital signs?|vitals|blood pressure|body weight|height|pulse|temperature|respiratory rate|respiration rate",
    if (domain != "EG") "|heart rate"
  )
  labs <- paste0("hematolog|haematolog|chemistry|urinalysis|uninalysis|laborator|(^| )labs?( |$)|a1c|serolog|coagulation|",
                 "specimen|serum|plasma")
  c(vitals = grepl(paste0("(^| )(", vitals, ")( |$)"), said), labs = grepl(labs, said))
}

# The protocol as a list, from a file or as given.
read_protocol_file <- function(protocol) {
  if (is.character(protocol) && length(protocol) == 1L && !is.na(protocol)) {
    protocol <- read_document(protocol, "protocol")
  }
  if (is.list(protocol) && is.null(protocol[["format"]]) && is.list(protocol[["study"]]) &&
      any(c("usdmVersion", "systemName") %in% names(protocol))) {
    stop("This is a CDISC USDM file, which sim.data does not read. Open it in study.builder and save it as a protocol file, ",
      "of the format study.builder/protocol/1; then use that file.",
      call. = FALSE
    )
  }
  if (!is.list(protocol) || !identical(protocol[["format"]], "study.builder/protocol/1")) {
    stop("This is not a protocol of the format study.builder/protocol/1.", call. = FALSE)
  }
  check_document(protocol, "protocol")
  protocol
}

#' Read a study file, a protocol file or a workflow file as it stands
#'
#' Gives the whole file as a list, and judges nothing in it: not its format, its
#' id, its seed or its settings, nor whether its data is public. The parts `study`,
#' `build` and `source` of a study file are there too. For other packages that
#' read the same files; [ds_config()] and [ds_protocol()] read with it and check
#' what they read.
#'
#' * A list stays a list: `[1]` gives `list(1)`, `1` gives `1`, `[]` gives `list()`
#'   and `{}` an empty list with names. No list becomes a vector or a data frame.
#' * The values of a YAML file are those of YAML 1.2: `yes` and `no` are texts, and
#'   so is a date. A YAML file is plain YAML; what is refused, and how large a file
#'   may be, is in [ds_config()]. The file runs no code.
#' * How long a text is, is not checked: [ds_config()] refuses one of more than
#'   10,000 characters in the parts it uses. A JSON text may escape a NUL or half
#'   of a surrogate pair, which cannot be stored. Each comes back as U+FFFF, which
#'   stands for no character and is refused by the functions that check.
#' * The file is JSON when its name ends in `.json`, else YAML. A protocol file is
#'   YAML when its name ends in `.yaml` or `.yml`, else JSON.
#' * Another reader can give other values, or vectors for lists. So a caller who
#'   runs a workflow file as another reader reads it can use this one only as a
#'   check of the file.
#'
#' @param path The path of one file.
#' @param what What the file is: `study`, `protocol` or `workflow`. It says how
#'   YAML is told from JSON, and what a message calls the file.
#'
#' @return What the file holds: a list, or one value or `NULL` when it holds no
#'   more. A file that is not there or cannot be read stops with one sentence, which
#'   names no folder, in an error of the class `sim_data_unread`. [ds_config()],
#'   [ds_protocol()], [ds_settings()] and [ds_run()] stop with the same class then,
#'   and so does [ds_write_config()] for the file it would write over.
#' @seealso [ds_config()], which reads a study file and checks its settings.
#' @export
#' @examples
#' f <- file.path(tempdir(), "public.yaml")
#' writeLines(c(
#'   "format: study.portfolio/study/1", "id: public-1", "origin: public",
#'   "study: {title: A public study}", "build: {snapshots: [2014-12-31]}"
#' ), f)
#' str(ds_read_document(f))
#' writeLines("study: {title: ", f)
#' tryCatch(ds_read_document(f), sim_data_unread = function(e) conditionMessage(e))
ds_read_document <- function(path, what = "study") {
  if (!is.character(what) || length(what) != 1L || !what %in% c("study", "protocol", "workflow")) {
    stop("`what` must be study, protocol or workflow.", call. = FALSE)
  }
  read_document(path, what)
}

# A file that is not there or cannot be read: an error that a caller can tell
# from what is wrong with a study.
stop_unread <- function(...) stop(errorCondition(paste0(...), class = "sim_data_unread"))

# The last part of a path, for messages. Not basename(): on Linux it stops at a
# path that is too long.
file_name <- function(path) {
  path <- iconv(enc2utf8(path), "UTF-8", "UTF-8", sub = "byte")
  called(sub("^.*[/\\\\]", "", sub("[/\\\\]+$", "", path)))
}

read_document <- function(path, what, as_written = FALSE) {
  # Outside the tryCatch(): what goes wrong in finding the path is not the file's fault.
  force(path)
  tryCatch(read_file(path, what, as_written), error = function(e) stop_unread(conditionMessage(e)))
}

# A file as a list: YAML by its name, or JSON. `what` is the protocol, the study
# or a workflow, for messages, which name no path. The file may be anyone's. It
# runs no code. Its size, its depth and how many values it holds have limits, which
# hold down the time that jsonlite and yaml take; what is done here goes over
# the bytes a set number of times. JSON is read as JavaScript reads it, and
# YAML by the rules of YAML 1.2, as JavaScript's readers do, so that a file
# gives the same study in both engines. With `as_written`, a number, a date or
# a word such as true comes as it stands in a YAML file, for config_yaml() to
# write back; values_of() gives what it stands for.
read_file <- function(path, what, as_written) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) stop("`path` must be the path of one ", what, " file.")
  if (!suppressWarnings(file.exists(path)) || dir.exists(path)) stop("There is no ", what, " file called ", file_name(path), ".")
  unread <- paste0("The ", what, " file could not be read: ")
  is_yaml <- if (what == "protocol") grepl("\\.ya?ml$", path, ignore.case = TRUE) else !is_json_name(path)
  if (is_yaml && file.size(path) > most_yaml) {
    stop("The ", what, " file is larger than 1 MB, the most that is read as YAML. Save it as JSON, which may be 10 MB.", call. = FALSE)
  }
  if (file.size(path) > most_json) stop("The ", what, " file is larger than 10 MB.", call. = FALSE)
  fail <- function(e) stop(unread, brief(trim_ends(conditionMessage(e)), 1000L), call. = FALSE)
  # R says why in the language of the session.
  bytes <- tryCatch(suppressWarnings(readBin(path, "raw", file.size(path))), error = function(e) {
    stop(unread, "it cannot be opened.", call. = FALSE)
  })
  if (any(bytes == as.raw(0))) stop(unread, "it holds a NUL character.", call. = FALSE)
  if (!validUTF8(rawToChar(bytes))) stop(unread, "it is not UTF-8 text.", call. = FALSE)
  # A mark some editors put in front of UTF-8 text.
  if (identical(utils::head(bytes, 3L), as.raw(c(0xef, 0xbb, 0xbf)))) bytes <- bytes[-(1:3)]
  if (!is_yaml) {
    size <- json_size(bytes)
    if (size$depth > max_depth_read) too_deep(paste(what, "file"))
    if (size$values > most_values) too_many(paste(what, "file"))
    return(tryCatch(last_of_each_name(jsonlite::parse_json(as_utf8(mark_unstorable(bytes)))), error = fail))
  }
  text <- checked_yaml(bytes, what, unread)
  tryCatch(yaml::yaml.load(text, eval.expr = FALSE, handlers = yaml_words(as_written)), error = fail, warning = fail)
}

most_json <- 1e7
most_values <- 1e6
most_characters <- 1e7
is_json_name <- function(path) grepl("\\.json$", path, ignore.case = TRUE)

max_depth_read <- 100L
too_deep <- function(what) {
  stop("The ", what, " is nested too deeply to read: at most ", max_depth_read, " levels.", call. = FALSE)
}

too_many <- function(what) stop("The ", what, " holds more than 1,000,000 values.", call. = FALSE)

# Whether what was read, or given as a list, can be worked with: not nested too
# deeply, not more than a million values or ten million characters, and no text
# that is longer than `texts` or cannot be stored. A list or text that stands
# in many places counts at each, as others go over it at each; here each
# different text is looked at once. Goes level by level, so its own work has the
# same limits.
check_document <- function(x, what, texts = Inf) {
  level <- list(x)
  count <- characters <- 0
  for (depth in 0:(max_depth_read + 1L)) {
    lists <- vapply(level, is.list, TRUE)
    # Counted before anything is made of them: one list may stand here many times.
    count <- count + sum(lengths(level[lists]))
    if (count > most_values) too_many(what)
    words <- as.character(unlist(c(lapply(level[lists], names), Filter(is.character, level[!lists])), use.names = FALSE))
    each <- unique(words)
    size <- nchar(each, allowNA = TRUE)
    if (any(size > texts, na.rm = TRUE)) {
      stop("The ", what, " holds a text of more than ", format(texts, big.mark = ","), " characters.", call. = FALSE)
    }
    characters <- characters + sum(as.numeric(size[match(words, each)]), na.rm = TRUE)
    if (characters > most_characters) {
      stop("The ", what, " holds more than 10,000,000 characters, counting each text wherever it stands.", call. = FALSE)
    }
    if (!all(storable(each))) stop("The ", what, " holds a character that cannot be stored.", call. = FALSE)
    level <- level[lists]
    if (!length(level)) return(invisible(NULL))
    level <- unlist(lapply(level, unclass), recursive = FALSE, use.names = FALSE)
    if (!is.list(level)) level <- as.list(level)
  }
  too_deep(what)
}

# How many levels of brackets a JSON text has, and how many values at least:
# one more than its commas. Both outside its quoted texts. Its reader fails on a
# deep file and needs a hundred bytes and more for each value, so this is asked first.
json_size <- function(bytes) {
  b <- as.integer(bytes)
  quote <- b == 34L & c(0L, backslashes(b)[-length(b)]) %% 2L == 0L
  outside <- cumsum(quote) %% 2L == 0L
  step <- (b == 91L | b == 123L) - (b == 93L | b == 125L)
  list(depth = max(0L, cumsum(step * outside)), values = 1 + sum(b == 44L & outside))
}

# The value of each byte as a digit of a hexadecimal number, NA for others.
hex_value <- function(b) {
  value <- rep(NA_integer_, 256L)
  value[c(49:58, 66:71, 98:103)] <- c(0:9, 10:15, 10:15)
  value[b + 1L]
}

# JSON may escape two things that are no text a database can hold: a NUL and
# half of a surrogate pair. jsonlite would cut the text there or fail. They
# are read as U+FFFF, which stands for no character, and refused after.
mark_unstorable <- function(bytes) {
  b <- as.integer(bytes)
  at <- which(b == 92L & backslashes(b) %% 2L == 1L)
  at <- at[at + 5L <= length(b)]
  at <- at[b[at + 1L] == 117L]
  if (!length(at)) return(bytes)
  digit <- function(j) hex_value(b[at + j])
  code <- 4096L * digit(2L) + 256L * digit(3L) + 16L * digit(4L) + digit(5L)
  code[is.na(code)] <- -1L
  high <- code >= 0xD800L & code <= 0xDBFFL
  low <- code >= 0xDC00L & code <= 0xDFFFL
  pair <- high & c(low[-1L], FALSE) & c(at[-1L] == at[-length(at)] + 6L, FALSE)
  bad <- code == 0L | (high & !pair) | (low & !c(FALSE, pair[-length(at)]))
  for (j in 2:5) bytes[at[bad] + j] <- charToRaw("f")
  bytes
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

is_whole <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x == round(x) && abs(x) <= .Machine$integer.max

# Texts of a protocol, a list: each without space at its ends; "" for anything
# but text.
clean_texts <- function(x) {
  is_text <- lengths(x) == 1L & vapply(x, is.character, TRUE)
  out <- rep("", length(x))
  out[is_text] <- enc2utf8(as.character(unlist(x[is_text], use.names = FALSE)))
  out[is.na(out)] <- ""
  each <- unique(out)
  if (any(nchar(each) > 10000L)) stop("The protocol holds a text of more than 10,000 characters.", call. = FALSE)
  trim_ends(each)[match(out, each)]
}
# trimws() begins again at every space of a long run, so its time grows with the square.
trim_ends <- function(x) gsub("^[ \t\r\n]+|[ \t\r\n]+$", "", x)
is_blank <- function(x) !grepl("[^ \t\r\n]", x)
clean_text <- function(x) clean_texts(list(x))
# A list of a protocol: an unnamed list, or nothing.
items_of <- function(x, what) {
  if (is.null(x)) return(list())
  if (!is.list(x) || !is.null(names(x))) stop(what, " must be a list.", call. = FALSE)
  if (length(x) > 5000L) stop(what, " must be a list of at most 5,000.", call. = FALSE)
  x
}
field <- function(x, key) if (is.list(x) && nzchar(key)) x[[key]]
protocol_text <- function(x, key) clean_text(field(x, key))

# What each activity stands for: its domain, or what its name says when it has
# none. So an ECG or a score is simulated by its name also where the file gives
# it a domain of null, as study.builder does: the format has no domain for
# them. A recording that is worn or goes on, and putting on or taking off its
# electrodes, is no ECG of a visit. The scales are those named most often; one
# it does not know is noted as not simulated.
activity_kind <- function(name, domain) {
  words <- gsub("[^a-z0-9+]+", " ", tolower_ascii(name))
  has <- function(x) grepl(paste0("(^| )(", x, ")( |$)"), words)
  worn <- has("ambulatory|holter|telemetry|continuous|monitor|monitors|monitoring|recorder|recorders|patch|patches|worn|wearable") |
    has("electrode|electrodes|placed|placement|removed|removal") |
    (has("(24|48|72) ?(h|hr|hrs|hour|hours)") & !has("after|post|postdose"))
  ecg <- has("(ecg|ekg|electrocardiogram)s?") & !worn
  score <- has("adas|cibic[+]?|cibis|dad|npi|mmse|moca|cdr|hachinski|madrs|hamd|panss|updrs|edss|womac|haq|phq|sf 36|eq 5d") |
    has("(questionnaire|scale|score|survey)s?|inventory|inventories")
  domain <- rep_len(domain, length(name))
  ifelse(nzchar(domain), domain, ifelse(ecg, "EG", ifelse(score, "QS", "")))
}

# Lower case for A to Z only, the same in every locale and in JavaScript.
# chartr() counts its way to every letter once one is outside ASCII, so its time
# grows with the square of the text.
tolower_ascii <- function(x) gsub("([A-Z]+)", "\\L\\1", x, perl = TRUE)

# lab_catalog, and how a name is looked up in it.
lab_finder <- function(workflows) {
  catalog <- reference_df(workflows$reference$lab_catalog)
  names_of <- strsplit(catalog$lab_names, "|", fixed = TRUE)
  known <- unlist(names_of)
  row_of <- rep(seq_along(names_of), lengths(names_of))
  plain <- function(x) {
    x <- gsub("\\([^()]*\\)", " ", tolower_ascii(x))
    gsub("^ | $", "", gsub("[^a-z0-9%+]+", " ", x))
  }
  # The catalog row of each name, among the kinds given; NA when there is none.
  look_up <- function(x, kinds) {
    row <- function(key) {
      i <- row_of[match(key, known)]
      ifelse(catalog$cat_kind[i] %in% kinds, i, NA_integer_)
    }
    name <- plain(x)
    i <- row(name)
    lost <- is.na(i)
    short <- gsub("( concentration| count| of blood| in blood| in serum or plasma| in serum plasma| in serum| in plasma)+$", "", name[lost])
    i[lost] <- row(short)
    i
  }
  list(catalog = catalog, plain = plain, look_up = look_up)
}

# Looks the lab tests of the given activities up in lab_catalog by name.
# Gives `tests`, the test numbers of each activity; `lab_tests`, the rows of
# that table they need; and the names set aside: `yes_no`, `no_range` and
# `no_tests`. Names are taken in the order they are first met.
read_labs <- function(activities, workflows) {
  finder <- lab_finder(workflows)
  catalog <- finder$catalog
  plain <- finder$plain
  look_up <- finder$look_up
  panel <- vapply(activities, `[[`, "", "name")
  asked <- lapply(activities, `[[`, "collects")
  # No tests listed: the activity is one test, or names one or more panels.
  open <- lengths(asked) == 0L
  one <- open
  one[open] <- !is.na(look_up(panel[open], c("test", "yes_no")))
  asked[one] <- as.list(panel[one])
  panels <- which(open & !one)
  batteries <- lapply(strsplit(panel[panels], "[,;&/]| and "), function(part) {
    catalog$lab_panel[stats::na.omit(look_up(unique(part), "panel"))]
  })

  every <- as.character(unlist(asked))
  test <- unique(every)
  row <- look_up(test, c("test", "yes_no"))
  yes_no <- ifelse(is.na(row), grepl("(^| )presence( |$)", plain(test)), catalog$cat_kind[row] == "yes_no")
  # Not in the catalog: a test of its own with no range.
  own <- is.na(row) & !yes_no
  number <- ifelse(own, 1000L + cumsum(own), catalog$cat_n[row])
  number[yes_no] <- NA

  # All looked up at once, and each test once for an activity: one may list a
  # test a thousand times, at every visit.
  tests <- split(as.integer(number[match(every, test)]), factor(rep(seq_along(asked), lengths(asked)), seq_along(asked)))
  tests <- unname(lapply(tests, function(n) unique(n[!is.na(n)])))
  whole <- lapply(batteries, function(b) which(catalog$cat_kind == "test" & catalog$lab_panel %in% b))
  tests[panels] <- lapply(whole, function(i) catalog$cat_n[i])

  # A test worked out from another needs that one in the table too.
  rows <- unique(c(row[!own & !yes_no], unlist(whole)))
  from <- stats::na.omit(catalog$lb_from[rows])
  rows <- sort(unique(c(rows, match(from, catalog$cat_n))))
  cols <- vapply(workflows$reference$lab_tests$columns, `[[`, "", "name")
  table <- catalog[rows, c("cat_n", setdiff(cols, "lb_test_n"))]
  names(table)[[1]] <- "lb_test_n"
  if (any(own)) {
    add <- table[rep(NA_integer_, sum(own)), ]
    add$lb_test_n <- number[own]
    add$lab_panel <- toupper_ascii(rep(panel, lengths(asked))[match(test[own], every)])
    add$lab_name <- test[own]
    add$lb_graded <- FALSE
    table <- rbind(table, add)
  }
  rownames(table) <- NULL
  list(
    tests = tests, lab_tests = table, yes_no = test[yes_no], no_range = test[own],
    no_tests = unique(panel[panels][lengths(batteries) == 0L])
  )
}

toupper_ascii <- function(x) gsub("([a-z]+)", "\\U\\1", x, perl = TRUE)
