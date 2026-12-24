test_that("ds_graph covers every workflow", {
  wf <- ds_workflows()
  g <- ds_graph(wf)
  ids <- vapply(g$nodes, function(n) n$id, character(1))
  expect_setequal(ids, names(wf$workflows))
  for (n in g$nodes) {
    expect_true(n$level %in% c("study", "site", "participant", "event", "leaf", "snapshot"), info = n$id)
    expect_true(nzchar(n$description), info = n$id)
    expect_true(length(n$steps) >= 1, info = n$id)
    for (st in n$steps) {
      expect_true(st$kind %in% c("Sql", "Call"), info = n$id)
      if (st$kind == "Sql") expect_true(nzchar(st$sql), info = n$id)
      if (st$kind == "Call") expect_true(st$call$workflow %in% ids, info = n$id)
    }
    expect_setequal(n$calls, as.character(unique(unlist(lapply(n$steps, function(s) s$call$workflow)))))
  }
  edges <- vapply(g$edges, function(e) paste(e$from, e$to), character(1))
  expect_true("study site" %in% edges)
  expect_true("adverse_event conmed" %in% edges)
  conmed <- g$edges[[which(edges == "adverse_event conmed")]]
  expect_equal(conmed$`repeat`, "u_int(ev.event_id, 'n_conmed', 1, 3)")
  for (e in g$edges) {
    expect_equal(sum(names(e) == "from"), 1L, info = paste(e$from, e$to))
    expect_true("from_table" %in% names(e), info = paste(e$from, e$to))
  }
  json_edges <- jsonlite::fromJSON(ds_graph_json(workflows = wf), simplifyVector = FALSE)$edges
  for (e in json_edges) expect_false(any(grepl("^from\\.", names(e))))
  leaf <- g$nodes[[which(ids == "raw_ae")]]
  expect_equal(leaf$table$gsm, "Raw_AE")
  expect_identical(leaf$table$only_gsm, list())
  lab <- g$nodes[[which(ids == "raw_lb")]]$table
  expect_identical(vapply(lab$only_gsm, `[[`, "", "name"), c("lbresn", "lbresu", "lbnrlo", "lbnrhi"))
  flagged <- function(key) ids[vapply(g$nodes, function(n) isTRUE(n$table[[key]]), logical(1))]
  expect_setequal(flagged("optional"), c("raw_eg", "raw_qs"))
  expect_setequal(flagged("run_only"), c("arm_profile", "liver_course", "site_profile"))
  expect_true(all(c("geography", "ae_terms") %in% vapply(g$reference, function(r) r$table, "")))
})

test_that("the graph converts to JSON", {
  f <- tempfile(fileext = ".json")
  json <- ds_graph_json(f)
  expect_true(file.exists(f))
  back <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  expect_equal(length(back$nodes), length(ds_workflows()$workflows))
  expect_true(jsonlite::validate(json))
})

test_that("workflows are listed in code point order whatever the locale", {
  # A copy, since the package's own folder is read only once.
  d <- tempfile("wf")
  dir.create(d)
  file.copy(system.file("workflows", package = "sim.data"), d, recursive = TRUE)
  ids_in <- function(collate) {
    old <- Sys.getlocale("LC_COLLATE")
    on.exit(Sys.setlocale("LC_COLLATE", old), add = TRUE)
    ok <- suppressWarnings(Sys.setlocale("LC_COLLATE", collate))
    if (!nzchar(ok)) return(NULL)
    names(ds_workflows(file.path(d, "workflows"))$workflows)
  }
  c_ids <- ids_in("C")
  # In C order "visit.yaml" comes before "visit_schedule.yaml"; a locale that
  # ignores punctuation puts them the other way round.
  expect_lt(match("visit", c_ids), match("visit_schedule", c_ids))
  for (loc in c("en_US.UTF-8", "en_US.utf8", "de_DE.UTF-8")) {
    ids <- ids_in(loc)
    if (!is.null(ids)) expect_identical(ids, c_ids, info = loc)
  }
})
