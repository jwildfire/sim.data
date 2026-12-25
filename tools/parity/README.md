# Parity check: JavaScript engine against R engine

The Demo page runs the workflows in the browser with `site/engine/sim.data-engine.mjs`
on DuckDB-Wasm. This check shows that it makes exactly the rows the R package makes.
It is local only: CI does not run it, and nothing here is part of the site or the R
package.

## What it compares

For each study case (the default study with seed 1, five others with other
seeds, a string seed, a study id with quotes, and other parameters, including one
with no adverse events, one that sets every parameter the others leave at its
default and one at the limits of many parameters, a few text seeds made to break
SQL, studies with their own arms, visits, labs or protocol, some with names
made to break SQL or a page, and studies with sites made to differ, events before
first dose, more high-grade labs, a liver signal, ECGs, scores and arms that
differ), it runs the study in both engines and compares:

- every declared table (those of the run only as well), every reference table, `params` and `event_log`, with all
  their columns, and the names and types of those columns;
- the snapshot tables, as `ds_snapshot()` returns them, at two or three dates per
  case, including the order of their rows, and for some cases also with
  `names = "gsm"`;
- the notes of the run;
- the step trace: every statement each engine ran (the exact SQL text of each Call,
  each Sql statement), in order, with the event batch, depth and rows changed.

It also runs the small workflow set in `fixture/` (not a study): a Call skipped by a
false `when`, one skipped by a NULL `when`, a Sql statement run or skipped by `when`,
and the error paths (a NULL key behind a `where` that reads the event id, a duplicate
key, a chain that passes `max_depth`), plus parameter values, seeds and reference rows
each engine must accept or reject alike, one of them just outside each declared
limit, and study files: those of the tests and many with one thing wrong. Each study
read from a file is also written by `configOf()` and read again by both engines, and
must have the same rows as before. A case that stops with an error must stop in both
engines with the same message, and the cases meant to stop must stop.

Tables are compared by row count and by a digest that both engines compute with the
same SQL text: each value is cast to text and written with its length in front (a
NULL as a bare `NULL`), a row's values are joined and hashed with `md5`, and the row
hashes are joined in sorted order and hashed again. Sorting the row hashes gives a
total order, so this digest does not depend on the order rows come back in, but any
changed value or extra or missing row changes it. For snapshot tables a second
digest joins the row hashes in the order the snapshot returned the rows. Snapshot
columns are cast to their declared types first, because R reads snapshots into data
frames.

Both engines run with the DuckDB settings the Demo page uses (`DB_SETTINGS` in
`site/demo/demo.js`): extension auto-install and auto-load off,
`enable_external_access` off and the configuration locked, set on the connection
before any workflow SQL (`DB_SETTINGS` in `parity.mjs`, `db_settings` in
`r-side.R`).

It prints one line per table (rows in R, rows in JavaScript, equal or DIFFERENT) and
exits with status 1 on any difference.

## How to run

Needs Node.js (last run with Node.js 26.13.1; older versions are not tested), R with the package's dependencies (DBI, duckdb, jsonlite,
yaml, workr 1.1.1) and pkgload, run from the repository root.

```sh
# once: DuckDB-Wasm 1.32.0 from the npm registry, into tools/parity/node_modules
# (git ignores it)
npm install --prefix tools/parity

# rebuild the engine data from the workflow files
Rscript tools/build-site-data.R

# compare
node tools/parity/parity.mjs
```

To add your own protocol files, name them:
`node tools/parity/parity.mjs my-study.protocol.json`.

The fixture's engine data is built on the fly by `fixture-engine.R` with the same
code (`tools/engine-json.R`) that writes `site/data/engine.json`.

If R finds its packages in a library of your own, set `R_LIBS` for both commands.

## Step names

`node tools/parity/step-names.mjs` needs no packages and no R. It checks that the
JavaScript engine runs a step named `sim.data::Sql` or `sim.data::Call`, still runs
the datasim 0.1.x names `datasim::Sql` and `datasim::Call` the same way, and stops
with an error on any other step name instead of skipping the step.

## When it fails

- A table or snapshot differs and the trace is equal: the same SQL gave other rows,
  so the two DuckDB versions disagree (the browser uses DuckDB 1.4.3; R uses whatever
  the duckdb package ships). Find the expression and write it so both agree.
- The trace differs: the JavaScript engine no longer mirrors `R/steps.R`, `R/run.R`
  or `R/snapshot.R`. The first differing statement is printed.
- `site/data/engine.json` is older than the workflow files: rerun
  `tools/build-site-data.R`.
