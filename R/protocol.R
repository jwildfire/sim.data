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
#' * its arms (`arms`), each a name, or a name and a weight; a name alone has
#'   weight 1;
#' * its name, phase, indication, title, therapeutic area, product and planned
#'   number of participants, for the study record.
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
    collects <- Filter(nzchar, vapply(items_of(field(a, "collects"), paste("What the activity", brief(name), "collects")), clean_text, ""))
    # A domain of null says that it is not simulated; one left out is worked out.
    domain <- if ("domain" %in% names(a)) protocol_text(a, "domain") else domain_of(c(name, collects))
    list(id = id, name = name, domain = domain, collects = collects)
  })
  act_id <- vapply(activities, `[[`, "", "id")
  schedule <- p[["schedule"]]
  if (!is.null(schedule) && (!is.list(schedule) || is.null(names(schedule)))) {
    stop("The protocol's schedule must list activities by visit id.", call. = FALSE)
  }
  # The places of each visit's activities in the list of activities.
  row <- match(id, names(schedule))
  here <- lapply(seq_along(visits), function(i) {
    ids <- vapply(items_of(if (!is.na(row[[i]])) schedule[[row[[i]]]], paste("The schedule of the visit", brief(name[[i]]))), clean_text, "")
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
  used <- unique(unlist(here))
  unused <- unique(vapply(activities[used[!domain[used] %in% c("VS", "LB", "AE")]], `[[`, "", "name"))
  lab <- used[domain[used] == "LB"]
  catalog <- read_labs(activities[lab], workflows)
  drawn <- list()
  for (i in seq_along(visits)) {
    drawn[[i]] <- sort(unique(as.integer(unlist(catalog$tests[match(intersect(here[[i]], lab), lab)]))))
    if (sum(lengths(drawn)) > 20000L) {
      stop("The protocol asks for more than 20,000 lab tests, counted at every visit.", call. = FALSE)
    }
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
  own <- vapply(if (is.character(own) && length(own) == 1L) list(own) else items("notes"), clean_text, "")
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
      visit_forms = data.frame(form_visit = rep(name, lengths(form)), form = unlist(form)),
      visit_labs = data.frame(lab_visit = rep(name, lengths(drawn)), lab_name = catalog$lab_tests$lab_name[match(unlist(drawn), catalog$lab_tests$lb_test_n)]),
      visit_plan = reference_df(ref)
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

# The protocol as a list, from a file or as given.
read_protocol_file <- function(protocol) {
  if (is.character(protocol) && length(protocol) == 1L && !is.na(protocol)) {
    if (!file.exists(protocol) || dir.exists(protocol)) stop("There is no protocol file at ", protocol, ".", call. = FALSE)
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

# A file as a list: YAML by its name, or JSON. `what` is the protocol or the
# study, for messages, which name no path. The file may be anyone's: it runs
# no code, and has a limit on its size and depth, so that reading one takes
# seconds at the most, whatever is in it. JSON is read as JavaScript
# reads it, and YAML by the rules of YAML 1.2, as JavaScript's readers do, so
# that a file gives the same study in both engines. With `as_written`, a
# number, a date or a word such as true comes as it stands in a YAML file, for
# config_yaml() to write back.
read_document <- function(path, what, as_written = FALSE) {
  unread <- paste0("The ", what, " file could not be read: ")
  is_yaml <- if (what == "study") !is_json_name(path) else grepl("\\.ya?ml$", path, ignore.case = TRUE)
  if (is_yaml && file.size(path) > most_yaml) {
    stop("The ", what, " file is larger than 1 MB, the most that is read as YAML. Save it as JSON, which may be 10 MB.", call. = FALSE)
  }
  if (file.size(path) > most_json) stop("The ", what, " file is larger than 10 MB.", call. = FALSE)
  bytes <- readBin(path, "raw", file.size(path))
  if (any(bytes == as.raw(0))) stop(unread, "it holds a NUL character.", call. = FALSE)
  text <- rawToChar(bytes)
  if (!validUTF8(text)) stop(unread, "it is not UTF-8 text.", call. = FALSE)
  Encoding(text) <- "UTF-8"
  text <- sub("^\ufeff", "", text)
  # Counted first: the readers themselves are slow, or fail, on a deep file. A
  # quoted text ends at its quote, or with the file.
  open <- charToRaw(gsub("(?s)\"(?:[^\"\\\\]++|\\\\.?+)*+(?:\"|\\z)", "", text, perl = TRUE))
  step <- (open == as.raw(0x5b) | open == as.raw(0x7b)) - (open == as.raw(0x5d) | open == as.raw(0x7d))
  if (max(0L, cumsum(step)) > max_depth_read) too_deep(paste(what, "file"))
  fail <- function(e) stop(unread, brief(trimws(conditionMessage(e)), 1000L), call. = FALSE)
  if (!is_yaml) return(tryCatch(last_of_each_name(jsonlite::parse_json(mark_unstorable(text))), error = fail))
  check_yaml(text, bytes, what, unread)
  code <- FALSE
  handlers <- yaml_words(as_written)
  # 1e3 and 0o17 are numbers in YAML 1.2, but the yaml package gives them as
  # texts, as it gives "1e3". One that has quotes somewhere in the file is a
  # text. Those are looked for once: a file may hold many such numbers.
  odd_number <- "([-+]?(?:\\.[0-9]+|[0-9]+(?:\\.[0-9]*)?)[eE][-+]?[0-9]+|0o[0-7]+)"
  quoted <- regmatches(text, gregexpr(paste0("(?<=\")", odd_number, "(?=\")|(?<=')", odd_number, "(?=')"), text, perl = TRUE))[[1]]
  quoted <- list2env(stats::setNames(rep(list(TRUE), length(quoted)), quoted), envir = new.env(parent = emptyenv()))
  odd_number <- paste0("^", odd_number, "$")
  handlers$str <- function(x) {
    if (!grepl(odd_number, x, perl = TRUE) || !is.null(quoted[[x]])) return(x)
    if (as_written) structure(x, class = "written") else if (startsWith(x, "0o")) strtoi(substring(x, 3), 8L) else as.numeric(x)
  }
  handlers$expr <- function(x) {
    code <<- TRUE
    x
  }
  x <- tryCatch(yaml::yaml.load(text, eval.expr = FALSE, handlers = handlers), error = fail, warning = fail)
  if (code) stop("The ", what, " file holds R code (a !expr tag), which is not run. Write the value itself.", call. = FALSE)
  x
}

most_yaml <- 1e6
most_json <- 1e7
is_json_name <- function(path) grepl("\\.json$", path, ignore.case = TRUE)

# What makes a YAML file one that is not read, found before the yaml package
# sees it: what it would read otherwise than a reader of YAML 1.2, and what it
# would take minutes over.
check_yaml <- function(text, bytes, what, unread) {
  has <- function(pattern) grepl(pattern, text, perl = TRUE)
  if (has("(?:[-?][ \t]++){100}")) too_deep(paste(what, "file"))
  # Every name, and every level of brackets, takes one of these marks. The time
  # the yaml package needs grows with the square of either, and at this many it
  # is seconds.
  marks <- sum(bytes %in% charToRaw(yaml_marks))
  if (marks > most_yaml_marks) {
    stop("The ", what, " file holds more than ", format(most_yaml_marks, big.mark = ","),
      " of the marks : , ? [ and {, the most that are read as YAML. Save it as JSON.",
      call. = FALSE
    )
  }
  # Line breaks in YAML 1.1 and not in 1.2, so readers disagree on where a text ends.
  if (grepl("[\u0085\u2028\u2029]", text)) {
    stop(unread, "it holds a rare line break (U+0085, U+2028 or U+2029). Write it as an escape in a quoted text, such as \"\\u2028\".",
      call. = FALSE
    )
  }
  # YAML may escape a NUL too, and its reader would cut the text there. The
  # same letters without quotes are refused with it.
  if (has("(?<!\\\\)(?:\\\\\\\\)*+\\\\(?:0|x00|u0000|U00000000)")) {
    stop("The ", if (what == "study") "study file" else what, " holds a character that cannot be stored.", call. = FALSE)
  }
  # YAML 1.2 has no merge key. The tag that asks for one may be spelled in parts.
  if (has("<<[ \t]*+(?:[:#,}\\]\r\n]|\\z)|(?<![^ \t\r\n,?:[{])![^ \t\r\n]*(?:merge|%)|(?:^|[\r\n])%TAG")) {
    stop(unread, "it holds a merge key (<<), which is not in YAML 1.2. Write the names and values out.", call. = FALSE)
  }
  # A line of three hyphens starts a document, and one of three dots ends it.
  at <- gregexpr("(?:\\A|(?<=[\r\n]))(?:---|\\.\\.\\.)(?=[ \t\r\n]|\\z)", text, perl = TRUE)
  is_start <- regmatches(text, at)[[1]] == "---"
  if (!length(is_start)) return(invisible(NULL))
  start <- at[[1]][is_start]
  end <- at[[1]][!is_start]
  holds <- function(from, to) grepl("(?:\\A|[\r\n])[ \t]*+[^ \t\r\n#]", gsub("(?:\\A|(?<=[\r\n]))%[^\r\n]*+", "", substr(text, from, to), perl = TRUE), perl = TRUE)
  if (length(start) > 1L || (length(start) && holds(1L, start[[1]] - 1L)) ||
    (length(end) && (any(start > end[[1]]) || holds(end[[1]] + 3L, nchar(text))))) {
    stop(unread, "it holds more than one YAML document (a line of --- starts one). Give each study a file of its own.", call. = FALSE)
  }
}
yaml_marks <- ":,?[{"
most_yaml_marks <- 40000L

# What the plain words of a YAML file stand for: the core schema of YAML 1.2,
# where `yes` is a text, 012 is twelve and only a decimal number has a sign.
yaml_words <- function(as_written) {
  keep <- function(as) function(x) if (as_written && !grepl(",", x, fixed = TRUE)) structure(x, class = "written") else as(x)
  number <- keep(function(x) if (grepl("^([-+]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)|0x[0-9A-Fa-f]+)$", x)) as.numeric(x) else x)
  word <- keep(function(x) if (x %in% c("true", "True", "TRUE")) TRUE else if (x %in% c("false", "False", "FALSE")) FALSE else x)
  no_number <- keep(function(x) switch(tolower(x), .nan = NaN, .inf = , "+.inf" = Inf, "-.inf" = -Inf, x))
  text <- keep(function(x) x)
  named <- function(as, kinds) stats::setNames(rep(list(as), length(kinds)), kinds)
  c(
    list(seq = as.list),
    named(number, c("int", "int#hex", "int#oct", "float", "float#fix")),
    named(word, c("bool#yes", "bool#no")),
    named(no_number, c("float#nan", "float#inf", "float#neginf")),
    named(text, c(
      "int#base60", "float#base60", "timestamp#ymd", "timestamp#iso8601", "timestamp#spaced",
      "na", "int#na", "float#na", "str#na", "bool#na"
    ))
  )
}

max_depth_read <- 100L
too_deep <- function(what) {
  stop("The ", what, " is nested too deeply to read: at most ", max_depth_read, " levels.", call. = FALSE)
}

# Whether what was read can be worked with: not nested too deeply, not more
# than `most` values (a few lines of YAML can stand for more than memory
# holds), and no text that cannot be stored, or is longer than `texts`. Goes
# level by level, so its own work has the same limits.
check_document <- function(x, what, texts = Inf, most = 1e6) {
  level <- list(x)
  count <- 0
  for (depth in 0:(max_depth_read + 1L)) {
    lists <- vapply(level, is.list, TRUE)
    words <- unlist(c(lapply(level[lists], names), Filter(is.character, level[!lists])), use.names = FALSE)
    if (!all(storable(words))) stop("The ", what, " holds a character that cannot be stored.", call. = FALSE)
    if (is.finite(texts) && any(nchar(words) > texts)) {
      stop("The ", what, " holds a text of more than ", format(texts, big.mark = ","), " characters.", call. = FALSE)
    }
    level <- level[lists]
    if (!length(level)) return(invisible(NULL))
    count <- count + sum(lengths(level))
    if (count > most) stop("The ", what, " holds more than ", format(most, big.mark = ",", scientific = FALSE), " values.", call. = FALSE)
    level <- unlist(lapply(level, unclass), recursive = FALSE, use.names = FALSE)
    if (!is.list(level)) level <- as.list(level)
  }
  too_deep(what)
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
  if (length(x) > 5000L) stop(what, " must be a list of at most 5,000.", call. = FALSE)
  x
}
field <- function(x, key) if (is.list(x) && nzchar(key)) x[[key]]
protocol_text <- function(x, key) clean_text(field(x, key))

# Lower case for A to Z only, the same in every locale and in JavaScript.
tolower_ascii <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)

# Looks the lab tests of the given activities up in lab_catalog by name.
# Gives `tests`, the test numbers of each activity; `lab_tests`, the rows of
# that table they need; and the names set aside: `yes_no`, `no_range` and
# `no_tests`. Names are taken in the order they are first met.
read_labs <- function(activities, workflows) {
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
    full <- plain(x)
    short <- gsub("( concentration| count| of blood| in blood| in serum or plasma| in serum plasma| in serum| in plasma)+$", "", full)
    row <- function(key) {
      i <- row_of[match(key, known)]
      ifelse(catalog$cat_kind[i] %in% kinds, i, NA_integer_)
    }
    ifelse(is.na(row(full)), row(short), row(full))
  }

  panel <- vapply(activities, `[[`, "", "name")
  asked <- lapply(activities, `[[`, "collects")
  # No tests listed: the activity is one test, or names one or more panels.
  open <- lengths(asked) == 0L
  one <- open
  one[open] <- !is.na(look_up(panel[open], c("test", "yes_no")))
  asked[one] <- as.list(panel[one])
  panels <- which(open & !one)
  batteries <- lapply(strsplit(panel[panels], "[,;&/]| and "), function(part) {
    catalog$lab_panel[stats::na.omit(look_up(part, "panel"))]
  })

  every <- as.character(unlist(asked))
  test <- unique(every)
  row <- look_up(test, c("test", "yes_no"))
  yes_no <- ifelse(is.na(row), grepl("(^| )presence( |$)", plain(test)), catalog$cat_kind[row] == "yes_no")
  # Not in the catalog: a test of its own with no range.
  own <- is.na(row) & !yes_no
  number <- ifelse(own, 1000L + cumsum(own), catalog$cat_n[row])
  number[yes_no] <- NA

  tests <- lapply(asked, function(x) as.integer(stats::na.omit(number[match(x, test)])))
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

toupper_ascii <- function(x) chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x)
