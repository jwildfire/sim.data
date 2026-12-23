# The step names of datasim 0.1.x (datasim::Sql, datasim::Call) are still
# accepted: ds_workflows() rewrites them to sim.data::Sql
# and sim.data::Call and gives one deprecation warning per load.

old_files <- function() {
  list(
    "study/study.yaml" = study_yaml(paste0(
      "  - name: datasim::Call\n    output: go\n    params:\n      workflow: rec\n",
      "      with: {note: \"'x'\"}\n"
    ), calls = "[rec]"),
    "leaf/rec.yaml" = sub("sim.data::Sql", "datasim::Sql", rec_leaf, fixed = TRUE)
  )
}

new_files <- function() {
  list(
    "study/study.yaml" = study_yaml(paste0(
      "  - name: sim.data::Call\n    output: go\n    params:\n      workflow: rec\n",
      "      with: {note: \"'x'\"}\n"
    ), calls = "[rec]"),
    "leaf/rec.yaml" = rec_leaf
  )
}

step_names <- function(wf) {
  unlist(lapply(wf$workflows, function(w) vapply(w$steps, function(s) s$name, character(1))))
}

test_that("the old step names load with one deprecation warning", {
  dir <- write_workflows(old_files())
  w <- testthat::capture_warnings(wf <- ds_workflows(dir))
  expect_length(w, 1L)
  expect_match(w, "step names datasim::Call and datasim::Sql are deprecated", fixed = TRUE)
  expect_match(w, "use sim.data::Call and sim.data::Sql", fixed = TRUE)
  expect_match(w, "workflow(s): rec, study", fixed = TRUE)
  expect_s3_class(wf, "sim_data_workflows")
  expect_setequal(step_names(wf), c("sim.data::Call", "sim.data::Sql"))
})

test_that("one old name gives a warning that names only it", {
  f <- new_files()
  f[["leaf/rec.yaml"]] <- sub("sim.data::Sql", "datasim::Sql", rec_leaf, fixed = TRUE)
  w <- testthat::capture_warnings(wf <- ds_workflows(write_workflows(f)))
  expect_length(w, 1L)
  expect_match(w, "step name datasim::Sql is deprecated; use sim.data::Sql", fixed = TRUE)
  expect_match(w, "1 step(s) of workflow(s): rec.", fixed = TRUE)
  expect_true(all(step_names(wf) %in% c("sim.data::Call", "sim.data::Sql")))
})

test_that("the new step names load without a warning", {
  expect_no_warning(ds_workflows(write_workflows(new_files())))
  expect_no_warning(ds_workflows())
})

test_that("old and new names give the same rows", {
  wf_old <- suppressWarnings(ds_workflows(write_workflows(old_files())))
  wf_new <- ds_workflows(write_workflows(new_files()))
  run_old <- ds_run(seed = 1, workflows = wf_old)
  on.exit(ds_close(run_old), add = TRUE)
  run_new <- ds_run(seed = 1, workflows = wf_new)
  on.exit(ds_close(run_new), add = TRUE)
  expect_identical(rec_rows(run_old), rec_rows(run_new))
  expect_gt(nrow(rec_rows(run_new)), 0L)
  # The graph reads the rewritten names: same step kinds and edges.
  g_old <- ds_graph(wf_old)
  g_new <- ds_graph(wf_new)
  no_yaml <- function(nodes) lapply(nodes, function(n) n[setdiff(names(n), "yaml")])
  expect_identical(no_yaml(g_old$nodes), no_yaml(g_new$nodes))
  expect_identical(g_old$edges, g_new$edges)
})

test_that("a name that is neither old nor new is still refused", {
  f <- new_files()
  f[["leaf/rec.yaml"]] <- sub("sim.data::Sql", "datasim::Query", rec_leaf, fixed = TRUE)
  expect_error(ds_workflows(write_workflows(f)), "step must be sim.data::Sql or sim.data::Call, not 'datasim::Query'")
})
