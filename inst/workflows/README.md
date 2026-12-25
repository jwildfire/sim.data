# Writing sim.data workflows

This folder holds the workflows that simulate a study. This guide is for
someone adding a domain: what a file looks like, what the engine does with
it, and how to test it.

## Files

```
workflows/
  study/        the root: one workflow, `study`, which declares the parameters
  site/         a site
  participant/  a participant
  event/        anything that happens to a participant (an enrollment, an adverse event, a form entry)
  leaf/         one table each: appends rows, calls nothing
  snapshot/     views of the tables as of a date
  reference/    plain lookup rows (not workflows)
```

- One workflow per file. The file name is the workflow id: `event/adverse_event.yaml`
  has `ID: adverse_event`. Ids are lower case letters, digits and `_`, and unique
  across all folders.
- The folder is the level, and `meta: Type` must equal it.
- Every workflow file is a valid 'workr' workflow (`meta`, then `steps`, each step
  with `name`, `output` and `params`), and 'workr' runs it. The steps are sim.data's.

## meta

| Field | Meaning |
|---|---|
| `Type` | The level (folder name). |
| `ID` | The id (file name). |
| `Description` | One or two plain sentences; shown on the design page. |
| `Reads` | Tables the workflow reads: every name after `FROM` or `JOIN` in its SQL and Call expressions (quoted or schema-qualified names count too), plus `ev` if it has a Call. A name that is not a declared table, a reference table, a created view, `ev`, `event_log`, `params` or a common table expression is an error. Comma joins are not seen: write `CROSS JOIN`. |
| `Appends` | Tables it inserts into (`INSERT INTO`). A leaf appends exactly its own table, and no other workflow appends to a leaf's table. |
| `Calls` | Workflows its Call steps run. |
| `Creates` | Snapshot workflows only: the views they create. |
| `Params` | `study` only: the run parameters, each `{group, type, default, min, max, values, label, unit, description}`; types `integer`, `number`, `date`, `string`. `min` and `max` are optional (not for a string): a value outside them stops the run with a message, in R and in the browser. `group` is `protocol`, `conduct` or `findings`, the part of a study file it is written under. `values` lists the only texts a string may be. `label` names the parameter in 2 to 5 plain words, for a page that shows the settings, and `unit` says what its number counts, where it counts something (`participants`, `days`; `share` for a share from 0 to 1). Each is one line of at most 60 characters. `at_most` names another parameter it may not be above (`enroll_months`). `work_out` is `{when: {parameter: value}, sql}`: a `SELECT` over `params` and reference tables that works the value out in that case (`months` when `study_end` is `last_visit`). |
| `Notes` | `study` only, optional: `SELECT` statements over `params` and reference tables. Each row one returns is a sentence added to the run's `notes`: something its settings ask for that it cannot do. Both engines run them before the study starts. |
| `ParamSums` | `study` only, optional: limits on sums of number parameters, each `{params: [a, b], max: 1}`. |

`ds_workflows()` checks all of these against the steps and refuses the set if any
list is wrong, so the declared graph always matches what runs. Write lists in
sorted order or any order; they are compared as sets.

## The two step kinds

There are no other steps and no R code in a workflow.

Files written for datasim 0.1.x name the steps `datasim::Sql` and `datasim::Call`.
This release still loads them: `ds_workflows()` rewrites them to the names below
with a deprecation warning. A later release will refuse them.

### `sim.data::Sql`

```yaml
- name: sim.data::Sql
  output: rows
  params:
    sql: |
      INSERT INTO raw_x BY NAME
      SELECT ... FROM ev
    when: ae_rate > 0        # optional
```

- `sql`: one or more DuckDB statements separated by `;`. Each runs on its own and is
  traced with the rows it changed.
- `when`: optional boolean, evaluated once against the run parameters (bare names,
  for example `ae_rate > 0`). False skips the step.

### `sim.data::Call`

```yaml
- name: sim.data::Call
  output: conmed_records
  params:
    workflow: conmed                               # required: the callee's id
    as: conmed                                     # optional: make new events of this type
    repeat: "u_int(ev.event_id, 'n_conmed', 1, 3)" # optional: rows per parent event
    from: lab_tests t                              # optional: a table to join
    key: "t.lab_name || CAST(rep AS VARCHAR)"      # optional: names each child (default rep)
    where: "u(ev.parent_id, 'conmed') < ev.conmed_prob"  # optional filter (shortened here)
    with:                                          # optional new or replaced columns
      form: "'AE'"
    when: conmed_prob > 0                          # optional: the whole step on or off
```

| Param | Evaluated on | Meaning |
|---|---|---|
| `workflow` | | Id of the workflow to run over the new event table. |
| `as` | | Event type. Each row becomes a new event with id `<parent id>/<as>:<key>`, the parent's id as `parent_id`, and a row in `event_log`. Without `as` the rows keep the parent's ids (the callee runs over the same events). |
| `repeat` | the parent row | Integer. The row is repeated n times with `rep` = 1..n; n <= 0 or NULL drops it. Without `repeat`, `rep` is 1. The parent's own rep is `ev.parent_rep` here. |
| `from` | | `table` or `table alias`. Each parent row is joined with every row of the table and the table's columns are added to the new rows. A column name the event already has is an error. The Call uses the names `ev`, `rep`, `parent_rep` and names starting with `_`, so they cannot be the table or its alias. |
| `key` | the parent row, with `rep` and the `from` alias | SQL naming the child within its parent. Default `rep`. A bare `rep` is the new rep; the parent's rep is `ev.parent_rep`. Needed when `from` and `as` are both given. Ids that are not unique are an error, and so is a key that is NULL on any row the Call builds: that check runs before `where`, so a row that `where` would drop must still have a key. |
| `where` | the new row, before `with` | Boolean filter. It sees `rep`, the new `event_id`, `parent_id` (the parent's id) and the `from` columns, so it can decide per repeat. It does not see `with`: a column that `with` replaces still holds the inherited value, and a column that `with` adds does not exist yet. To filter on a value set in `with`, filter in the callee or in a second Call. |
| `with` | the new row | Map of column name to SQL. Adds a column, or replaces one with the same name. The entries do not see each other: each is computed from the new row as it was before `with`. |
| `when` | the run parameters | Boolean. False skips the step. |

A Call runs its callee to the end (depth first) before the caller's next step, so a
later step can read rows an earlier one appended. If the new event table is empty the
callee does not run: this is how a branch stops. A workflow may call itself; the run
stops with an error naming the chain when a Call that selects rows would nest deeper
than `max_depth` (default 12, the study is depth 1). A Call that selects no rows
never counts, so a chain whose `where` has run out ends cleanly at any depth.

### The SQL a Call runs

For

```yaml
workflow: data_entry
as: entry
key: "'AE'"
with:
  form: "'AE'"
  activity_dt: ev.event_dt
  event_dt: ev.event_dt + ev.entry_lag
```

the engine runs

```sql
CREATE TEMP TABLE _ev_13 AS
SELECT ev.* REPLACE ((ev.event_dt + ev.entry_lag) AS event_dt),
       ('AE') AS form,
       (ev.event_dt) AS activity_dt
FROM (
  SELECT ev.* EXCLUDE (event_id, parent_id, event_type, parent_rep),
         ev.event_id || '/' || 'entry' || ':' || CAST(('AE') AS VARCHAR) AS event_id,
         ev.event_id AS parent_id,
         'entry' AS event_type,
         CAST(_ds_rep.rep AS INTEGER) AS rep
  FROM (SELECT * EXCLUDE (rep), rep AS parent_rep FROM ev) ev,
       (SELECT 1 AS rep) _ds_rep
) ev
```

In general:

```sql
CREATE TEMP TABLE _ev_<n> AS
SELECT ev.* [REPLACE ((<with expr>) AS <existing column>, ...)]
       [, (<with expr>) AS <new column>, ...]
FROM (
  SELECT ev.* EXCLUDE (event_id, parent_id, event_type, parent_rep)  -- every inherited column
         [, <alias>.*]                                     -- with from
         , <id> AS event_id, <parent> AS parent_id, <type> AS event_type,
         CAST(_ds_rep.rep AS INTEGER) AS rep
  FROM (SELECT * EXCLUDE (rep), rep AS parent_rep FROM ev) ev
       [, <from>]
       , LATERAL (SELECT unnest(range(1, CAST((<repeat>) AS BIGINT) + 1)) AS rep) _ds_rep
         -- or, without repeat: (SELECT 1 AS rep) _ds_rep
) ev
[WHERE <where>]
```

- With `as`: `<id>` is `ev.event_id || '/' || '<as>' || ':' || CAST((<key>) AS VARCHAR)`,
  where `<key>` defaults to `_ds_rep.rep`; `<parent>` is `ev.event_id`, `<type>` is
  `'<as>'`. Without: `ev.event_id`, `ev.parent_id`, `ev.event_type`.
- The inner `ev` is the parent with its `rep` renamed `parent_rep`, so in `repeat` and
  `key` a bare `rep` is the new rep and `ev.parent_rep` the parent's. `parent_rep` is
  not passed on to the new events.
- With `as`, the new rows are then logged:
  `INSERT INTO event_log SELECT <next seq> + row_number() OVER (ORDER BY event_id), event_id, parent_id, event_type, '<workflow>', CAST(event_dt AS DATE) FROM _ev_<n>`.
- Then `ev` is rebound (`CREATE OR REPLACE TEMP VIEW ev AS SELECT * FROM _ev_<n>`),
  the callee runs, `ev` is bound back to the caller's table and `_ev_<n>` is dropped.

## Names visible in expressions

- `ev`: the events the workflow runs over. Every SQL statement reads it as a table
  (`FROM ev`). In Call expressions `ev` is the parent row (`repeat`, `key`; there its
  rep is `ev.parent_rep`) or the new row before `with` (`where`, `with`).
- Always qualify event columns as `ev.<column>`. Inside a subquery an unqualified
  name binds to the inner table first, and every table has `event_id`, so
  `(SELECT ... FROM raw_site s WHERE s.event_id = event_id)` silently compares a
  column with itself.
- Event columns are inherited: a new event has every column of its parent. The root
  event (id `study`) carries every run parameter, so `ev.ae_rate` works at any depth.
  Every event row also has `event_id`, `parent_id`, `event_type`, `rep` and
  `event_dt`.
- `params`: a one-row table of the run parameters. `when` is evaluated against it.
- Any declared table or reference table, and `event_log`.
- The draw macros: `u`, `u_int`, `u_norm`, `u_date` (below).

## Drawing

Never use `random()`, `setseed()`, the clock (`now()`, `current_date`,
`transaction_timestamp()`, ...), `uuid()`, sequences, `hash()`, unordered picks
(`any_value()`, `first()`, `arg_max()`, `max_by()`, `mode()`, ...), samples,
approximate aggregates, window functions and list or string aggregates without
`ORDER BY`, named windows, `LIMIT` or `DISTINCT ON` without `ORDER BY`, file reads
(`read_csv()`, `FROM 'file'`, ...), session statements (`COPY`, `ATTACH`, `INSTALL`,
`LOAD`, `PRAGMA`, `SET`, ...) or a function called by a quoted name. `ds_workflows()`
refuses them. The check reads the text of the SQL, so it catches these common cases,
not every possible one. In R, the database a run opens for itself, like that of the Demo
page, also cannot read or write a file, reach another host or load an extension: such SQL
stops with DuckDB's "Permission Error". A connection given to `ds_run()` as `con` keeps
its own settings. Draw with the macros instead; each is a pure function of the
run seed, an id and a draw name:

| Macro | Gives |
|---|---|
| `u(id, draw)` | a double in [0, 1) |
| `u_int(id, draw, lo, hi)` | an INTEGER from lo to hi, both included; NULL when hi < lo |
| `u_norm(id, draw, mean, sd)` | about normal (sum of twelve uniforms minus six), within 6 sd |
| `u_date(id, draw, d0, d1)` | a DATE from d0 to d1, both included; NULL when d1 < d0 |
| `arm_draw(id)` | the draw that picks the arm of the participant with that event id |

`ramp(days, full)` draws nothing: it goes from 0 on day 0 to 1 after `full` days.

- The id is normally `ev.event_id`. The draw name says what is drawn: `'grade'`,
  `'onset_day'`. One name per quantity per event: a given id and name yield one
  fixed number whatever the row order or thread count, in R or in the browser.
- Draw names may be reused on purpose: writing `u(ev.event_id, 'fate')` in two
  places gives the same value in both.
- Rows that share an event id (a Call with `repeat` but no `as`) need the rep in the
  name: `'cm_start_' || CAST(ev.rep AS VARCHAR)`.
- `visit_key(day, n, name)` gives what a visit's event id ends in: its name in a
  plan by study day, its number in a plan by visit gaps.
- Weighted choices are a CASE over one draw:
  `CASE WHEN u(ev.event_id, 'grade') < 0.45 THEN 1 WHEN u(ev.event_id, 'grade') < 0.75 THEN 2 ... END`.
- Counts over time are slots with a chance each (see `adverse_events`), never an
  open-ended loop.

## How dates chain

- Every event Call sets `event_dt` (the day it happened) in `with`; otherwise the
  event inherits its parent's.
- `with` entries cannot see each other. When one value depends on another, either
  repeat the draw inline (the same id and draw name give the same number), or chain
  two Calls: the first draws the amounts as columns, the second adds dates computed
  from them. `site` and `participant` do the second: `site` creates each
  participant with its draws (`enroll_lag`, `dose_lag`, `end_day`, ...);
  `participant` calls `participant_record` with the dates (`screen_dt`, `enroll_dt`,
  `first_dose_dt`, `end_dt`, `end_reason`) built from those columns. A participant who
  never enrolled has no `enroll_dt`, and one who never started treatment has no
  `first_dose_dt`; `end_reason` is `screen failure`, `ongoing` or the drawn fate
  (`completed`, `dropout`, `death`). A screen failure also has `sfreas`, its
  reason when it is not a failed eligibility criterion (blank for those and for
  anyone enrolled). Guard on these in a `where`, for example
  `ev.enrolled` or `ev.first_dose_dt IS NOT NULL`.
- A participant's fate is drawn once at the participant level. Everything below
  conforms to it: draw start dates inside `[first_dose_dt or enroll_dt, end_dt]`
  (cap them with `least(ev.end_dt, ...)`), or filter with `where: ev.event_dt <= ev.end_dt`
  in the callee or a later Call (a `where` does not see the `event_dt` that its own
  Call sets in `with`). Nothing is undone later.
- Start dates stay inside the time on study, and so do end dates: a
  medication that would end after the participant's last day has no end date
  (it is still ongoing); an adverse event that would has `aeongo` Y and the
  participant's last day as its end date (the last day it was observed).
  A participant who died has every event end on the day of death.
- Screening ends by the end of enrollment, and the first dose comes by the end of the
  study (`participant` caps both), so a short study never enrolls or doses anyone
  after it ends.
- DuckDB details: `DATE + INTEGER` is a date but `DATE + BIGINT` is an error
  (`u_int` returns INTEGER); `DATE - DATE` is a BIGINT, so wrap it in
  `CAST(... AS INTEGER)`; `CAST(2.7 AS INTEGER)` rounds, so use `floor()` first; add
  calendar months with `CAST(d + to_months(n) AS DATE)`.

## Leaves and tables

A leaf declares its table and appends to it in one statement:

```yaml
table:
  name: raw_x            # lower case
  gsm: Raw_X             # the name ds_snapshot() returns it under
  columns:
    - {name: studyid, type: VARCHAR}
    - {name: subject_nsv_src, type: VARCHAR, gsm: subject_nsv}   # gsm name where it differs
    - {name: end_dt, type: DATE, internal: true}                 # kept out of snapshots
  only_gsm:                                                      # added with gsm's names
    - {name: end, type: DATE, sql_gsm: end_dt}
steps:
  - name: sim.data::Sql
    output: rows
    params:
      sql: |
        INSERT INTO raw_x BY NAME
        SELECT ..., ev.event_id, <entry date> AS entered_dt
        FROM ev
```

- Types: VARCHAR, INTEGER, DOUBLE, DATE, TIMESTAMP, BOOLEAN. The engine creates every
  table before the run and adds `event_id VARCHAR` and `entered_dt DATE`.
- `ds_snapshot(names = "gsm")` reads three keys, and so does the browser engine: `gsm`
  (a column's name there), `sql_gsm` (an expression for its value there; without one it
  is the column itself) and the table's `only_gsm` (columns only that snapshot has;
  without `sql_gsm` each is the internal column of its name). The default snapshot reads
  none of the three. A `sql_gsm` is one expression, with one value for a row, over
  `out_<table>`, and may read other tables. `raw_x` has every row of the run, also those
  entered after the snapshot's date; read `out_raw_x` for the rows entered by then. The
  value is cast to the column's type, and one that cannot be cast stops the snapshot. A
  `sql_gsm` that is only a name has to be a column of the table, or the workflows are
  refused. A column that a longer expression misspells is found when that snapshot is
  taken, with DuckDB's own words. It may use nothing that "Drawing" above refuses, nor
  `query()`. A column of `only_gsm` takes no `internal`.
  Every column that holds a site id needs the `sql_gsm` of `invid` in `raw_visit`.
- Every row must set `event_id` (normally `ev.event_id`) and `entered_dt`, the day
  the row reached the database, on or after the event's `event_dt`. Events carry
  `entry_lag` for this: `ev.event_dt + ev.entry_lag`.
- An empty `entered_dt` means that the row was never entered: it happened, and
  the study does not know. It is in `ds_table()` and in no snapshot. Only a site
  that writes down less than it should makes such rows (`ae_factor` and
  `pd_factor` of `site_traits`): `raw_ae`, `raw_conmeds` and `raw_pd` leave the
  date empty, and a form is entered only for an event that has one.
- Make each row its own event: a Call with `as` gives every row its own `event_id`,
  so snapshots and row-by-row comparisons never meet ties. `conmed` is called
  `as: conmed` for this.
- A second record of the same thing is an event of its own under the first one.
  `conmed` shows both kinds: a repeat course (`as: repeat`) draws its own dates, and
  a record entered twice (`as: dup`) takes every column of the event it copies and
  changes only the entry date. So a leaf that may be copied takes its draws as
  columns from the caller (`cm_days`) instead of drawing them from `ev.event_id`,
  which differs between the two.
- A table with `run_only: true` belongs to the run and not to the study: it says
  how something came about (`site_profile`, `arm_profile`, `liver_course`). It has
  no `gsm` name
  and no `entered_dt` column, `ds_table()` reads it, and no snapshot has it; the
  homepage tree leaves it out. Put
  the truth behind a planted signal in one, and let other workflows read it.
- A table with `optional: true` is for something only some studies collect
  (`raw_eg`). A run with no row of it has no such table in its snapshots, at any
  date; `ds_table()` always has it.
- Write `INSERT INTO <table> BY NAME`: it matches columns by name, and columns left
  out are NULL. `ds_workflows()` refuses a positional insert into a declared table,
  and an insert into a leaf's table from any other workflow.
- A raw table that follows gsm.datasim's may have extra columns of sim.data's own,
  such as `aeterm` in `raw_ae` or `study_end_dt` in `raw_studcomp`. Put them after
  gsm.datasim's columns, say so in the column's description, and add them to
  `gsm_schema_own_columns` in `tests/testthat/helper-gsm-schema.R`: the schema test
  fails on an extra column that is not listed there. Give a new draw its own name
  (`u(ev.event_id, 'aeterm')`), so that no other value changes.

## Reference tables

```yaml
meta: {Type: reference, ID: lab_tests, Description: ...}
table:
  name: lab_tests
  columns:
    - {name: test_n, type: INTEGER}
    - {name: lab_name, type: VARCHAR}
rows:
  - [1, ALT]
  - [2, AST]
```

Loaded before the run. Pick a row with a draw (`WHERE t.test_n = u_int(...)`) or
join all rows with `from`.

A reference table can hang off another one: `ae_reported_terms` lists six wordings
(`word_n`) for each term (`term_n`) of `ae_terms`. A new term there needs its six rows
here. Without them its events are reported under the coded term alone, and a test fails.

A table with `replace: true` under `table:` takes other rows from the caller
(`ds_run(reference = ...)`). Give such a table the checks its rows need, since
the rows are then no longer yours:

```yaml
table:
  name: lab_tests
  replace: true
  label: Lab tests
  columns:
    - {name: test_n, type: INTEGER, number_rows: true}  # left out by the caller: numbered 1, 2, 3
    - {name: lab_name, type: VARCHAR}                    # needed
    - {name: note, type: VARCHAR, optional: true}        # left out by the caller: NULL
rows: [...]
checks:
  - SELECT 'The test ' || t.lab_name || ' is listed twice.' AS problem FROM lab_tests t
    GROUP BY t.lab_name HAVING count(*) > 1 ORDER BY 1
```

- `group:` says which part of a study file (`ds_config()`) the table is set in:
  `protocol` (the default for a table), `conduct` or `findings`. A parameter has
  a `group` too, `conduct` by default. `site_traits`, `scores` and `arm_effects`
  say how the trial goes, not what the protocol asks for, so they have
  `group: conduct`.
- The table and each of its columns have a `label`, and a column a `unit` where one
  holds, by the rules for a parameter.
- A check is one `SELECT` over reference tables and `params` that returns one plain
  sentence per problem and no row when all is well. Both engines run the same text,
  before any workflow runs, and stop with the first sentence found.
- Text a caller gives reaches SQL only as a quoted value. Use it as a value; never
  build a statement from it.

### Traits of sites

`site_traits` is such a table, empty as shipped. `study` reads a site's row and
puts its factors on the site's event (`ae_factor`, `pd_factor`, `pd_last_dt`,
`lag_factor`),
or into a column that is there already (`site_lag_factor`,
`lab_high_grade_rate`), so they reach everything below the site. When the
parameter `outliers` asks for it, `study` first adds rows for sites the caller
gave none: the one place where a workflow inserts into a reference table. To add
a trait:

1. Add an optional column to `site_traits` and its limits to the checks.
2. Add it to `site_profile`, so that the run records it.
3. Read it in `study` with `coalesce(..., 1)`, and weigh it where the event is
   made, against a draw of that event.

Weigh a factor per event and by the event's own day and draws, never by a count
or by a draw of the site: then a trait at one site moves nothing at another, and
one that changes on some day moves nothing before that day.

### Effects of arms

`arm_effects` is the same for arms: one row per effect, empty as shipped, read
where the thing it changes is drawn. The arm of a participant is `ev.arm` from
`participant_record` down; before that, `arm_draw()` and `arm_profile` give it
(see `site`). To add an effect:

1. Add its name to the checks of `arm_effects`, with what `effect_of` may be.
2. Read it where the value is made, with `coalesce(..., 0)` for something added
   or `coalesce(..., 1)` for something multiplied, by `ev.arm`.
3. For a result that changes over time, multiply what is added by
   `ramp(ev.event_dt - ev.first_dose_dt, <days>)`, which is 0 up to first dose.

Keep the draws as they are, and change only what they are compared with or added
to: then an effect on one arm moves nothing on another, and a larger effect keeps
the events of a smaller one.

## YAML pitfalls

- 'workr' replaces a parameter whose whole text is a meta key, a step output name,
  `lMeta`, `lData` or `lSpec`, and evaluates one starting with `expr(`.
  `ds_workflows()` refuses these.
- YAML reads `y`, `n`, `yes`, `no`, `on`, `off` (any case) as booleans. Quote them as
  values (`["Y"]`) and do not use them as names.
- Quote a description that has a comma inside `{ }`: YAML ends the text there and
  reads the rest as a key. `ds_workflows()` refuses a parameter or a column with a
  key it does not know.
- Quote expressions that contain `: `, `#` or start with a quote; use `>-` or `|`
  blocks for long ones.

## Snapshots

`ds_snapshot(run, as_of)` first makes, for every table, the view `out_<table>` of the
rows with `entered_dt <= as_of`, then runs `snapshot/snapshot.yaml` over one event
that has `as_of` and the run parameters. A table whose columns depend on the date
gets its own snapshot workflow that replaces its view, for example:

```sql
CREATE OR REPLACE TEMP VIEW out_raw_ae AS
SELECT a.* REPLACE (CASE WHEN a.ended_dt <= ev.as_of THEN 'N' ELSE 'Y' END AS aeongo)
FROM raw_ae a
CROSS JOIN ev
WHERE a.entered_dt <= ev.as_of
```

Write `CROSS JOIN ev`, not a comma, so the read of `ev` is seen.

## Adding a domain

1. Add the leaf (`leaf/raw_<x>.yaml`) with its table.
2. Add any event workflow it needs (`event/<x>.yaml`).
3. Add one Call step to the parent: `participant_record` for a participant-level
   domain (visits, deviations, treatment and study end, screening), `enrollment` for
   randomization, `data_entry` for data changes and queries, `adverse_event` for
   anything per adverse event. Add the callee to the parent's `Calls`.
4. If a column depends on the snapshot date, add `snapshot/snapshot_<x>.yaml` and a
   Call to it in `snapshot.yaml`.
5. Add tests for the new table under `tests/testthat/`. The kept list
   `tests/testthat/fixtures/gsm_raw_columns.csv` is only for the raw tables the
   gsm mapping workflows read (`gsm_raw_domains` in `test-gsm-shape.R`); add a
   table there only if a gsm mapping reads it, and add its name to
   `gsm_raw_domains` in the same change.

Run `ds_workflows()` first: it names every mismatch. Keep an eye on nesting: the
deepest chain today is 11 Calls under `max_depth` 12 (a third query under a form
entered from a visit), so a domain that hangs below `data_entry` or `data_query`
needs `max_depth` raised in both engines.

## Testing one workflow

`ds_run_workflow()` runs one workflow over a data frame of events, with the macros,
tables, reference tables and parameters set up as in a full run:

```r
test_that("raw_ae writes one row per adverse event", {
  ev <- data.frame(
    event_id = c("p1/ae:1", "p1/ae:2"), subjid = "S0001", study_id = "DS-X",
    event_dt = as.Date(c("2024-02-01", "2024-03-01")), entry_lag = c(2L, 5L),
    sae_entry_lag = c(0L, 1L), ae_term_n = c(1L, 2L), first_dose_dt = as.Date("2024-01-15"),
    end_dt = as.Date("2024-12-31"), end_reason = "completed"
  )
  r <- ds_run_workflow("raw_ae", ev, seed = 7)
  on.exit(ds_close(r))
  x <- ds_table(r, "raw_ae")
  # A serious event is entered sae_entry_lag days after onset, others entry_lag.
  expect_equal(x$entered_dt, ev$event_dt + ifelse(x$aeser == "Y", ev$sae_entry_lag, ev$entry_lag))
})
```

Every parameter that is not a column of `events` is added with its default. With no
rows in `events` the workflow does not run, as with a Call that selects no rows. For
a workflow set of your own, pass `workflows = ds_workflows("<folder>")`.

## Worked example: deviations

The real files are `event/deviations.yaml` and `leaf/raw_pd.yaml`; this is the
core of them, without what an unusual site adds. Protocol deviations per enrolled participant, about `pd_rate` per
30 days on study. First declare the rate in `study/study.yaml` under `Params`:

```yaml
    pd_rate: {type: number, default: 0.25, min: 0, max: 1, label: Protocol deviations per participant, unit: per 30 days, description: Protocol deviations per enrolled participant per 30 days on study (at most 1).}
```

`event/deviations.yaml` (the first Call; the real file adds a second, keyed
`'eligibility'`, for participants enrolled despite a failed criterion, and a
third, keyed `'stratification'`, for a randomization in the wrong stratum):

```yaml
meta:
  Type: event
  ID: deviations
  Description: Protocol deviations of one enrolled participant, in 30-day slots.
  Reads: [ev, pd_terms]
  Appends: []
  Calls: [raw_pd]
steps:
  - name: sim.data::Call
    output: deviation_slots
    params:
      workflow: raw_pd
      as: pd
      repeat: "CAST(floor((ev.end_dt - ev.enroll_dt) / 30) AS INTEGER)"
      where: "u(ev.event_id, 'occurs') < ev.pd_rate"
      with:
        event_dt: "ev.enroll_dt + (ev.rep - 1) * 30 + u_int(ev.event_id, 'day', 0, 29)"
        pd_category: >-
          (SELECT t.category FROM pd_terms t
           WHERE t.term_n = u_int(ev.event_id, 'term', 1, (SELECT count(*) FROM pd_terms)))
        pd_description: >-
          (SELECT t.description FROM pd_terms t
           WHERE t.term_n = u_int(ev.event_id, 'term', 1, (SELECT count(*) FROM pd_terms)))
        entry_lag: >-
          CAST(floor(u(ev.event_id, 'entry_lag') * (2 * ev.entry_lag_mean * ev.site_lag_factor + 1)) AS INTEGER)
```

- `pd_terms` is a reference table (`reference/pd_terms.yaml`) of categories and
  descriptions. The category and description are drawn once, with the same draw
  name, so both come from the same row. The leaf keeps the term in the internal
  column `deviation_term` and writes gsm.datasim's one value in `description`.
- The entry lag uses the site's factor, as every other domain does.

`leaf/raw_pd.yaml`:

```yaml
meta:
  Type: leaf
  ID: raw_pd
  Description: One protocol deviation (Raw_PD) with its category and description.
  Reads: [ev]
  Appends: [raw_pd]
  Calls: []
table:
  name: raw_pd
  gsm: Raw_PD
  columns:
    - {name: studyid, type: VARCHAR}
    - {name: subjectenrollmentnumber, type: VARCHAR, gsm: subjid}
    - {name: deemedimportant, type: VARCHAR}
    - {name: crocategory, type: VARCHAR, gsm: dvdecod}
    - {name: description, type: VARCHAR, gsm: dvterm}
    - {name: deviationdate, type: TIMESTAMP, gsm: dvdtm}
    - {name: deviation_term, type: VARCHAR, internal: true}   # kept out of snapshots
steps:
  - name: sim.data::Sql
    output: rows
    params:
      sql: |
        INSERT INTO raw_pd BY NAME
        SELECT
          ev.study_id AS studyid,
          ev.subjid AS subjectenrollmentnumber,
          CASE WHEN ev.pd_category IN ('Inclusion Criteria', 'Exclusion Criteria') THEN 'Yes'
               WHEN u(ev.event_id, 'important') < 0.5 THEN 'Yes'
               ELSE 'No' END AS deemedimportant,
          ev.pd_category AS crocategory,
          'Inclusion/Exclusion description' AS description,
          CAST(ev.event_dt AS TIMESTAMP) AS deviationdate,
          ev.pd_description AS deviation_term,
          ev.event_id,
          ev.event_dt + ev.entry_lag AS entered_dt
        FROM ev
```

And in `participant/participant_record.yaml`, `deviations` in its `Calls` and one
step. The real step also passes `ie_failed_n` in `with`, which the eligibility
Call reads; a simple domain needs only the `where`:

```yaml
  - name: sim.data::Call
    output: protocol_deviations
    params:
      workflow: deviations
      where: ev.enrolled
```
