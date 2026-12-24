#' sim.data: simulate clinical trial raw data with YAML workflows and SQL
#'
#' sim.data simulates a whole study once, on one timeline, and returns
#' snapshots of it at any date. The simulation is a tree of small YAML
#' workflows (study, site, participant, event and leaf levels) run by
#' 'workr'. Each step is one of two functions, [Sql()] or [Call()], and
#' executes SQL in an in-memory 'DuckDB' database. Every random draw is a
#' pure function of the seed, an event id and a draw name.
#'
#' Main entry points:
#' * [ds_run()] runs the simulation and returns a `sim_data_run`.
#' * [ds_snapshot()] and [ds_snapshots()] return the raw tables as of a date.
#' * [ds_params()] lists the study parameters and their defaults;
#'   [ds_reference()] the reference tables you can replace.
#' * [ds_protocol()] reads a protocol into the settings of a study.
#' * [ds_workflows()] loads and validates the workflow files.
#' * [ds_graph()] and [ds_graph_json()] describe the workflows for a design
#'   page.
#' * [ds_table()], [ds_event_log()] and [ds_trace()] look inside a run;
#'   [ds_run_workflow()] runs one workflow over a fixture, for tests.
#'
#' The guide to writing workflows is installed with the package:
#' `system.file("workflows", "README.md", package = "sim.data")`.
#'
#' @keywords internal
"_PACKAGE"
