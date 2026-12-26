# sim.data 0.10.0

The vital signs of a participant now belong to that participant. Each visit varies a
little around a level of their own. Before, blood pressure, pulse, temperature and
breathing were drawn at every visit as if it were another person's. Weight now goes
with height. All data is still simulated. Only Raw_VS changed: every other table, the
event log and the number of rows are those of 0.9.0.

## Breaking changes

- The same settings and seed give other vital signs than in 0.9.0. The values in
  Raw_VS (`weight`, `sysbp`, `diabp`, `pulse`, `temp`, `resp` and `bsaentry`)
  change in every study. `height`, the visits, their dates and which vital signs
  were not done stay the same. No setting brings the old values back.
- `raw_vs` run on its own with `ds_run_workflow()` needs two more event columns,
  `first_dose_dt` and `invid`, the participant's site. Without them the run stops. It
  needs `parent_id`, the event id of the participant, as before: without it the run
  does not stop, and the values are not usable. In 0.9.0 that was so for weight and
  height only, now it is so for every measure but pulse.

## Vital signs that stay a person's own

- Each participant has a blood pressure, pulse, temperature and breathing rate of
  their own. Across participants the mean and spread stay about as they were.
- A participant's own level stays a little above the lowest value a measure can have,
  so hardly anyone sits on that value at visit after visit.
- Systolic and diastolic pressure go up and down together. Diastolic is at least 20 mmHg
  below systolic at every visit, as before. A participant's own levels are at least 28
  mmHg apart, so nobody has a gap of exactly 20 at visit after visit.
- Temperature moves more from visit to visit than between participants, so its
  correlation from a visit to the next is low, and hardly anyone has a fever at every
  visit.
- A participant's own pulse comes from the draw that gives their own heart rate in
  Raw_EG, so in a study with ECGs the two tables agree. Before, they had nothing to do
  with each other. An arm's effect on the ECG heart rate does not reach the pulse.
- Weight varies by a few tenths of a kilogram from one day to the next, where it
  could jump by several. From first dose on it also gains or loses slowly, by a
  few kilograms over six months, in a direction of the participant's own.
- Taller participants weigh more, by 0.7 kg for each centimeter on average. Before,
  weight and height had nothing to do with each other, so about 2 in 100 participants
  had a body mass index under 16 at some visit, one as low as 11 in the study below.
  People of one height still differ.
- Body surface area follows from height and weight, as before.
- The sizes are written for simulation, not taken from a source. The description of
  `raw_vs` gives them.

In a study of 1,000 participants, 20 sites and seed 1, with most visits 28 days apart:

| Measure | 0.9.0 | 0.10.0 |
|---|---|---|
| Correlation of a visit with the next: systolic | 0.02 | 0.81 |
| The same: diastolic | -0.01 | 0.76 |
| The same: pulse | 0.01 | 0.74 |
| The same: temperature | 0.02 | 0.23 |
| The same: breathing | 0.01 | 0.59 |
| Change in systolic from a visit to the next, median | 14 mmHg | 6 mmHg |
| The same, 95 in 100 are at most | 41 mmHg | 18 mmHg |
| Change in weight from a visit to the next, median | 1.5 kg | 0.4 kg |
| The same, 95 in 100 are at most | 4.2 kg | 1.2 kg |
| Correlation of systolic with diastolic | 0.11 | 0.62 |
| Correlation of weight with height, first visit | 0.01 | 0.58 |
| Participants with a body mass index under 16 at any visit | 1.9% | 0.1% |
| Weight, mean and standard deviation | 75.1 and 12.2 kg | 75.1 and 12.2 kg |
| Systolic, mean and standard deviation | 125 and 15 mmHg | 124 and 15 mmHg |

## Not in this release

- Lab results that hang together over time. A lab test is still drawn afresh at each
  visit. Only the results of a liver course follow each other.
- Vital signs that follow age, sex, race or country, and effects by arm on them.
- A page that shows the settings of a study file.
- A protocol's planned age and eligibility criteria. Ages and criteria are the same
  in every study, whatever its protocol.

## Fixed

- The Demo page could not start its database engine inside a locked frame, one that
  gives the page no origin, and showed the pre-built study in place of a live run. It
  now runs there too.

# sim.data 0.9.0

A snapshot can now have the names the workflows of gsm's packages read, so its tables
go straight into gsm.mapping. It is a choice you make in the call. All data is still
simulated, and no simulated row changed: the same settings and seed give the same rows
as in 0.8.0, and a snapshot without the new argument is the same as before.

## Breaking changes

- The database that `ds_run()` and `ds_run_workflow()` open can no longer read or write
  files, reach another host or load an extension of DuckDB. Your own SQL on `run$con`,
  such as `COPY ... TO` or `read_csv()`, now stops with a "Permission Error", and this
  cannot be turned back on. So does a step of your own workflows that reads a file by a
  way that `ds_workflows()` does not see. Write files from R, or open the connection
  yourself and give it as `con`: it keeps its own settings.
- For anyone who writes workflows: `ds_workflows()` now reads the `gsm` name of a
  column. It refuses one that is not letters, digits and `_`, one that is `event_id` or
  `entered_dt`, and two columns of a table that would have one name there, in upper or
  lower case. 0.8.0 took any.
- For code that reads the list of columns in `ds_graph()`, `ds_workflows()`,
  `graph.json` or `engine.json`: four more columns have a `gsm` name. They are
  `sfreas` of Raw_ENROLL, `edc_site_id` of Raw_BURDEN, and `study_id` and `site_id` of
  Raw_SDRWORKLOAD. The default snapshot still has them under their own names.

## Tables for gsm's packages

- New argument `names` of `ds_snapshot()` and `ds_snapshots()`. `names = "gsm"` gives
  the same rows in the same order, with these differences:
  - Columns have the names gsm.mapping's workflows read, such as `invid` for
    `pi_number` in Raw_SITE. The help of `ds_snapshot()` lists every one.
  - Raw_SUBJ also has `arm`, the treatment arm of each enrolled participant. If you
    hold the treatment codes, hide it as you hide that of Raw_Randomization. It shows
    from the day of enrollment, which can be before Raw_Randomization has the record.
  - Raw_LB also has the unit (`lbresu`) and the normal range (`lbnrlo`, `lbnrhi`) of
    each result, and `lbresn`, the same number as `rptresn`.
  - Site ids start with `SITE` and not with `0X`, in every table that has one:
    `SITE001`. A reader of CSV files can take `0X001` for a number. `ds_table()` and
    the default snapshot keep `0X001`.
- Leave out the engine's own columns for gsm's workflows, with `engine_columns = FALSE`.
  gsm.mapping takes every column of the site and study tables for a fact about them.
- Do not use gsm.mapping's `Ingest()` on these tables: it renames columns itself. Give
  it the default names.
- The browser engine gives the same tables: `snapshotColumns()` and `snapshotSql()`
  take `"gsm"` as a third argument. They always end with the engine's own two columns.
- For anyone who writes workflows: a column can have `sql_gsm`, an SQL expression for
  its value in these tables, and a table can have `only_gsm`, columns that only they
  have. Each value is cast to the type its column says. `ds_workflows()` checks both. The guide to the workflow files has the rules.
- `ds_graph()` has these added columns as `only_gsm`, and the Design page shows each
  column's name for gsm next to its own.

## Not in this release

- Dates in place of text. `rs_dt` of Raw_OverallResponse stays text, as gsm.datasim
  writes it, so gsm.mapping's Mapped_Death has the deaths but no progression, with no
  error. The help of `ds_snapshot()` says what to do.
- A page that shows the settings of a study file.
- A protocol's planned age and eligibility criteria. Ages and criteria are the same
  in every study, whatever its protocol.
- Effects by arm on vital signs, and effects that differ from person to person.

## Fixed

- A workflow file could make DuckDB in R read a file or fetch an extension by ways that
  the check of its text does not see, such as a file name after a comma in `FROM`. 0.8.0
  did this too, in its steps, and the versions before it have the same check. See
  "Breaking changes".
- `ds_workflows()` names the file and the table when `columns` is not a list. It stopped
  with R's own words.
- The Design page called the unit and the normal range of a lab result left out of
  snapshots, and gave the name for gsm as the name in every snapshot.

# sim.data 0.8.0

You can now see everything a study file sets in one list, next to what its protocol
says and what the study would have without each line. Every setting has a plain
label. This is what a settings page needs to draw itself. All data is still
simulated, and no simulated row changed: the same settings and seed give the same
rows as in 0.7.0. R now refuses a few YAML files that 0.7.0 read, as the first
point below says.

## Breaking changes

- In a YAML study or protocol file, a whole number that starts with a zero is
  refused in R, such as `012`, `08`, `-08` or `00`, as a value and as a name, also
  in the parts of other tools. Readers do not read it alike: 0.7.0 took `012` for
  the number 12 and `08` for a text. To keep your study, write what 0.7.0 made of
  it: without the zero when all its digits are 0 to 7 (`seed: 12` for `seed: 012`),
  and in quotes when it has an 8 or a 9 (`seed: "08"` for `seed: 08`). An id such as
  `007` needs quotes. `0`, `0.5`, `08:30` and dates are read as before, and so is
  JSON. A file that `ds_write_config()` made has the quotes already. One that it
  wrote over still has such a number where you wrote one in the parts of other
  tools. `ds_write_config()` also stops now when the file it would write over has
  such a number, and leaves that file as it is.
- Error sentences that your code may have matched:
  - `ds_protocol()` and `ds_run()` say "There is no protocol file called
    trial.json." and no longer "There is no protocol file at" with the whole path.
  - A name in a YAML file that is null or `~` was refused before too, with R's own
    words ("Empty character vector used as a list name"). Now the sentence names
    the line. Write another name, or put it in quotes: `"null"`.
  - So does a new sentence for a text or a list that stands right after a closing
    `]` or `}`, inside another list. Put a comma between the two.
  - A file that may not be opened gives "The study file could not be read: it
    cannot be opened." Before, it gave R's own words and a warning with the path.
- An error for a file that is not there or cannot be read now has the class
  `sim_data_unread`, and no longer `simpleError`. It is still an `error`, so
  `tryCatch(error = )` and `try()` work as before.

## The settings of a study file

README's "One file for a study" shows these, in R and in the browser.

- New function `ds_settings()`, and `settingsOf()` in the browser engine: one row for
  each setting and each table you can fill, in the package's order, for a study file.
  Nothing is simulated. Both give the same rows; in R every value is a text. Each row
  has the name, group, kind (`setting` or `table`), label and unit, and:
  - `value`: what the run is given. For a table it is the number of rows. It is empty
    where only the run can work it out, such as `months` up to the last visit.
  - `start`: the value the study would have without this line of the file.
  - `from`: where the value comes from: `study file`, `protocol`, `default`, or
    `worked out` from the other settings.
  - `planned`: what the protocol says, when it says it.
  - `departs`: whether the file changes the value, so that it is not `start`.
    `protocol` when the protocol says another value, `default` when nothing is
    planned. A default written in the file does not depart when the study has it
    anyway. It does when the study would have another value without it, such as
    `months: 12` over a protocol that runs to its last visit.
- `ds_params()` has two more columns, `label` and `unit`, and `ds_params(tables =
  TRUE)` has `label`. They come last. The columns of a table have a label too, and
  a unit where one holds: `ds_workflows()$reference$visit_plan$columns`. The
  browser's `engine.json` has them too.
- For anyone who writes workflows: a parameter, a reference table and its columns can
  have a `label`, and a parameter and a column a `unit`. Each is one line of at most
  60 characters. Workflows without them still load.

## Reading a file

- New function `ds_read_document()`: a whole study, protocol or workflow file as a
  list, with the parts of other tools, for packages that read the same files. It
  checks nothing in it, so it reads a study of public data too. A list stays a list:
  `[1]` is `list(1)`.
- New class `sim_data_unread` for the error of a file that is not there or cannot be
  read, from `ds_read_document()`, `ds_config()`, `ds_protocol()`, `ds_settings()`
  and `ds_run()`, and from `ds_write_config()` for the file it would write over. A
  caller can so tell it from a study file with a wrong setting in it.

## Not in this release

- A page that shows the settings. This version has the list such a page reads.
- A protocol's planned age and eligibility criteria. Ages and criteria are the same
  in every study, whatever its protocol.
- Effects by arm on vital signs, and effects that differ from person to person.

## Fixed

- `seed: 08` in a YAML file was the text "08" in R and could be the number 8 in the
  browser, which is another study. R refuses it now, as the first point says. The
  browser engine takes a file that your own reader has read, so it cannot: put such
  a seed in quotes.
- An error for a protocol file that is not there no longer shows the folder it was
  looked for in.

# sim.data 0.7.0

A study can now have ECGs and questionnaire scores, arms that differ, and sites
that are picked to stand out. All data is still simulated. The same settings and
seed give the same rows as in 0.6.0, but for some studies with a protocol: the
first three points below say which.

## Breaking changes

- A study with a protocol that schedules ECGs is not the same study as in 0.6.0. It
  has the new table Raw_EG, and the event log has one more row for each ECG result.
  So `seq`, the running number of the event log, moves on for the rows after them.
  Those rows are otherwise the same and in the same order, and no other table
  changes. If you stored `seq`, do not match it with 0.6.0.
- An activity of a protocol with no domain is first looked at for an ECG or a
  score, by its name. Before, "12-lead ECG" that collects "Heart rate" was read as
  vital signs. An activity can lose vital signs or lab tests this way: if nothing
  else asks for them at that visit, the visit has none now, and the rows that
  follow from them change too. One activity stands for one thing, so "Vital signs
  and ECG" is now an ECG only. `run$notes` names each ECG or score with no domain
  whose words also name vital signs or lab tests, at a visit where no other
  activity gives any. It goes by a list of words, such as "blood pressure" or
  "serum", and by the lab tests of `lab_catalog`. It does not name an ECG that
  names only a heart rate, since Raw_EG has one: such a visit then has no vital
  signs at all if nothing else asks for them. List two activities to have both. A
  domain that is given still counts.
- A study that gives its own `visit_plan` in place of a protocol's now needs its
  own `visit_ecgs` when the protocol has an ECG at a visit that this plan does not
  have, and its own `visit_scores` when it has a score at one. Tables with no rows
  will do (`data.frame()` in R, `[]` in a study file). Without them the run stops
  and names the visit, as it already did for `visit_labs`. A study file that 0.6.0
  wrote with `ds_write_config()` still runs.
- Some workflows run on their own with `ds_run_workflow()` need more event
  columns: `visit_schedule`, `visit`, `lab_panel` and `raw_lb` need `arm`, and
  the last two `first_dose_dt`; `adverse_events` needs `arm`, `arm_ae_times` and
  `arm_term_times`.

## Results by arm

README shows each of these, in R and in the browser.

- New raw table Raw_EG: QTcF, QTcB and heart rate at the visits named in the new
  reference table `visit_ecgs`, which stands under `protocol` in a study file. A
  protocol that schedules ECGs now gets them, and `run$notes` no longer lists an
  ECG as not simulated.
- New raw table Raw_QS: questionnaire and rating scores from the new reference
  tables `scores` (mean, change over time, spread, limits, decimals), under
  `conduct` in a study file, and `visit_scores` (which visits), under `protocol`.
  A protocol's scores are listed in a note of their own, and are simulated once
  `scores` has settings for them. A protocol may ask for up to 20,000 scores,
  counted at every visit, as for lab tests. Raw_EG and Raw_QS are sim.data's own:
  the gsm.datasim schema it follows has neither.
- New reference table `arm_effects`, under `conduct` in a study file: what one arm
  changes in the adverse events after first dose (all, or one term), in who
  leaves early, in the liver courses of `liver_rate`, and in the mean of a score,
  a lab test, QTcF or heart rate. No row of a participant on another arm changes.
  The fatal event of a death and the event of a liver course are not among those
  that an effect on adverse events changes. The run-only table `arm_profile` has
  each arm's share of the randomization and what the effects make of its rates
  (all adverse events, leaving early, liver signal), and marks the arms that have
  any effect. The other effects are the rows of `arm_effects` themselves.
- `run$notes` names each score whose mean starts within 2 standard deviations of
  its least or largest value, or would come there by its full change or an arm's
  effect. A mean there is pushed away from the limit at every visit, also before
  first dose, so a change can come out smaller than asked for.
- New parameter `outliers` (`none`, `few` or `many`; default `none`), under
  `conduct` in a study file: picks sites at random and fills `site_traits` for
  them. A row of your own there wins. A study file holds the setting and not the
  sites picked.
- The sentence for a setting with a list of values reads "must be none, few or
  many" when there are three or more.
- A study file with `conduct.scores` or `conduct.arm_effects`, which study.builder
  can write, is no longer refused.
- An ECG or a score of a protocol is known by the name of its activity, also
  where the file gives it a domain of `null`.
- `ds_workflows()` reads the package's own workflow files once a session, and again
  when one changes. A folder of your own is read every time, as before.
- For anyone who writes workflows: a leaf's table can be `optional: true`, which
  leaves it out of the snapshots of a study that has no row of it. In the browser
  `snapshot()` returns the names of the tables a snapshot has.

## Not in this release

- A protocol's planned age and eligibility criteria. Ages and criteria are the same
  in every study, whatever its protocol.
- Effects by arm on vital signs, and effects that differ from person to person.

# sim.data 0.6.0

You can make single sites stand out and plant a few known signals, to see whether
a monitoring report finds them. All data is still simulated. Everything new is off
by default: the same settings and seed give the same rows as in 0.5.0.

## Breaking changes

- Some workflows run on their own with `ds_run_workflow()` need new event
  columns: `site`, `participant`, `participant_record`, `adverse_events` and
  `adverse_event` need `ae_factor`; `site`, `participant`, `participant_record`,
  `deviations` and `raw_pd` need `pd_factor` and `pd_last_dt`; all of these but
  `raw_pd` need `lag_factor`, for deviations. `adverse_event` also needs
  `sae_late_prob`: it now draws `entry_lag` and `sae_entry_lag` itself, and does
  not use values its events carry.
- `raw_conmeds` run on its own leaves `entered_dt` empty when `ae_entered_dt` is
  empty. Before, it used the medication's own lag.
- A data frame or a row for a reference table that has the same column twice is
  refused. Before, the second one was dropped without a word.

## Unusual sites and planted signals

README's "Unusual sites and planted signals" shows these, in R and in the browser.

- New reference table `site_traits`: one row per site made to differ, by its
  size, the adverse events and protocol deviations it writes down or has more
  of (deviations up to a day, if you like), its high-grade labs and its data
  entry lag. A trait at one site changes no row at another, except that a size
  moves participants in or out of it.
- An event such a site does not write down is kept in `ds_table()` with an empty
  `entered_dt`, and is in no snapshot. No row has an empty `entered_dt`
  otherwise.
- New parameter `lab_high_grade_rate` (default 0.005): the share of results
  of grade 3 or higher, among lab tests that have a grade and a result of their
  own.
- New parameter `ae_screen_rate` (default 0): adverse events between screening
  and first dose, never after a screen failure leaves.
- New parameter `liver_rate` (default 0): the share of dosed participants whose
  ALT, AST and total bilirubin rise together, some to the levels of Hy's law,
  with a related adverse event.
- New tables of the run, which `ds_table()` reads and no snapshot has:
  `site_profile` says how each site was made, `liver_course` who has a liver
  course and how far it goes.
- In a study file, study.yaml, the new table and the three parameters stand under
  `conduct`. `ds_write_config()` and, in the browser, `configOf()` write them.
- `ae_terms` has five more terms, three for events before first dose and two for
  the event of a liver course. `ae_reported_terms` has six wordings for each.
- `run$notes` can also hold a note about the settings: that no visit draws a
  test the liver course needs. A run without a protocol can so have notes too.
- For anyone who writes workflows: a table can be `run_only: true`, the study
  workflow can have `Notes`, and `ae_terms` has numbers for the terms of each
  use (`study_n`, `screen_n`, `liver_n`).

## Not in this release

- Scores, ECGs, and effects by arm. A study file with `conduct.scores` or
  `conduct.arm_effects` is still refused with a sentence that says so.
- Sites made to differ in screen failures, early departures or opening day.

## Fixed

- A study file whose `protocol.file` leads out of the file's own folder through a
  link was refused with one sentence when a file was there, and with another when
  none was. Now links are followed first, the sentence is the same, and nothing
  outside the folder is looked for.

# sim.data 0.5.0

A study can now follow a protocol, or your own arms, visits and labs, and a whole
study fits in one file. All data is still simulated. A study that sets none of
this has the same rows as in 0.4.0.

## Breaking changes

Settings:

- `ds_run()` refuses a parameter outside its range
  ([#8](https://github.com/jwildfire/sim.data/issues/8)). Most of these ran
  before, and gave a broken study or were moved to the nearest limit unasked.
- `enroll_months` above `months` is refused when you give `enroll_months`, also
  when `months` is left at its default of 12. Before, it counted as `months`. The
  default of 6 still gives way to a shorter study.
- A text seed is at most 10,000 characters long.

Your own workflows, and code that reads the reference tables:

- The reference tables name a visit `visit_name`, a lab test `lab_name`, its
  battery `lab_panel` and a sample `pk_name` (before: `visnam`, `lbtstnam`,
  `battrnam` and `pktpt`), and so do the events that carry them. The raw tables
  keep gsm's names.
- `ds_workflows()` refuses a parameter or a column with a key it does not know.
  Most often that is the end of a description cut at a comma: put it in quotes.
- Some workflows run on their own with `ds_run_workflow()` need new event
  columns: `site` needs `screen_max`, `screen_min` and `course_days`;
  `participant_record`, `enrollment` and `raw_randomization` need `arm`; `visit`
  needs `ends_treatment`.

## Settings, arms and protocols

README's "Settings, arms and protocols" shows how.

- `ds_run(protocol = )` and `ds_protocol()` read a protocol file of the format
  `study.builder/protocol/1` (JSON or YAML): its visits with study days and
  windows, arms with their weights, vital signs and lab tests by visit, and facts
  for the study record. A CDISC USDM file is refused: study.builder reads it and
  saves it as a protocol file.
- `run$notes` says what the protocol asks for that is not simulated, names any
  field sim.data does not know, and gives the protocol file's own notes, marked as
  the file's own words.
- A protocol study that is not told `n_participants` screens
  `n_planned / (1 - screen_fail_rate)` participants, rounded up. That enrolls about
  the number planned: a few more or fewer, by chance. When none is planned, or the
  number is not a whole number above 0, it screens 100. `run$notes` says so.
- The small errors sim.data plants on purpose stay on in a protocol study.
  `run$notes` lists them with their values.
- `ds_run(reference = )` takes your own rows for the reference tables `arms`,
  `visit_plan`, `visit_forms`, `visit_labs`, `lab_tests` and `pk_samples`;
  `ds_reference()` returns the shipped ones. Rows that cannot be used stop the
  run with one sentence.
- New reference tables: `arms` (names and weights), `visit_labs` (the lab tests of
  each visit, by name) and `lab_catalog` (units and usual ranges for the tests a
  protocol may name).
- `visit_plan` takes a study day and a window for each visit, or visit gaps as
  before, and marks the visit that ends treatment. By study day, a visit's draws
  follow its name. A visit put in or moved between the first and the last leaves
  the other visits' rows alone; a new first or last visit changes the time on
  study, and so other rows.
- New parameters `phase`, `therapeutic_area`, `indication`, `study_title` and
  `product`, for the study record only, and `n_planned`, which also sets the size
  of a protocol study as above.
- New parameter `study_end`. `last_visit` runs a study until the last participant
  enrolled has had the last planned visit; `months`, the default, runs it for
  `months`. With a protocol the default is `last_visit`, unless you give `months`.
- `ds_params()` says which part of a study each setting belongs to (`group`):
  `protocol`, `conduct` or `findings`. `ds_params(tables = TRUE)` lists the
  reference tables you can fill, with theirs. `site/data/engine.json` holds both.
- The browser engine takes the same: `runStudy(db, engine, { params, reference,
  protocol, seed })`, with the reader in `site/engine/protocol.mjs`.

## One file for a study: study.yaml

- `ds_run(config = "study.yaml")` runs a study written in one YAML or JSON file of
  the format `study.portfolio/study/1`: its id, its seed, and the settings in
  three parts, `protocol`, `conduct` and `findings`. The file may name a protocol
  file beside it.
- What wins, from first to last: `params`, `reference` and `seed` in the call; the
  settings and tables of the study file; the protocol; the defaults. A `protocol`
  in the call stands in for the file's whole protocol part. `run$notes` says so,
  and says when the file still sets how many are screened or how long the study
  runs.
- `ds_config()` reads such a file and shows its settings. A setting in the wrong
  part, an unknown name or a wrong value stops with one sentence. A study of
  public data is refused.
- `ds_write_config()` writes a run, or a study read from a file, with every
  setting and table in full. Running the file gives the same rows. Writing over a
  file keeps the parts that belong to other tools.
- A file may come from anyone. It runs no code, and has limits. As YAML: 1 MB and
  40,000 of the marks `:`, `,`, `[`, `{` and `-` (with a space after it). As JSON:
  10 MB. In both: a million values and ten million characters.
- A YAML file is plain YAML: no anchors, aliases, tags or merge keys. A file with
  one is refused, with a sentence that says on which line.
- In the browser engine: `runStudy(db, engine, { config })` with the parsed file,
  `readConfig()` and `configOf()`.

## Not in this release

- Scores, and effects by arm. A study file with `conduct.scores` or
  `conduct.arm_effects` is refused with a sentence that says so.
- A protocol's planned age and eligibility criteria. Ages and criteria are the same
  in every study, whatever its protocol.

## Fixed

- `ds_run()` accepted parameters outside any sensible range, such as a negative
  number of months, and gave studies with orphan rows, or enrollment before
  screening. Every number and date parameter now has a minimum and a maximum
  (`ds_params()` and the README list them), `death_rate` and `dropout_rate` must
  add up to at most 1, and the R and browser engines refuse anything else with
  the same message. The Demo page names the setting to change instead of changing
  it. Workflow files declare limits with `min`, `max` and `ParamSums`
  ([#8](https://github.com/jwildfire/sim.data/issues/8); thank you, elong0527).
- A text seed holding $ signs gave another study in the browser than in R, and
  could change the SQL that runs. A text seed holding a line break could do that
  in R as well. Both engines now use a seed only as text. Number seeds, the only
  kind the Demo page takes, were never affected.

## Checks

- `tests/testthat/test-frozen-studies.R` compares five studies without a protocol
  and one with a made-up protocol with kept digests, so a change to their rows
  cannot pass unseen.
- `tests/testthat/test-hostile-files.R` makes files that are built to be slow, most
  of them at the size limit, and holds each to a minute.
- `tests/testthat/test-yaml.R` checks what is refused in a YAML file, and what is
  only text there: in quotes, in a comment, in a block or in a plain text.

# sim.data 0.4.0

## Breaking changes

Only for anyone who reads the internal columns with `ds_table()`, or keeps
workflows of their own that name them. Snapshots lose nothing.

- Raw_STUDCOMP `compdt` is now `study_end_dt`.
- Raw_SDRGCOMP `sdrgend_dt` is now `treatment_end_dt`.

## End dates and reported terms

Three more columns in snapshots, all sim.data's own. Each comes after
gsm.datasim's columns. No other column, row or table changes: the same seed gives
the same values as 0.3.0 everywhere else.

- Raw_STUDCOMP `study_end_dt`: the participant's last day on study.
- Raw_SDRGCOMP `treatment_end_dt`: the last day of treatment. `phase` holds the
  same day, because gsm.datasim's table has a date there.
- A snapshot has these records only once they are entered. So neither date is
  after the snapshot date, and a participant still on study or on treatment has
  none. The dates agree with Raw_Death, Raw_Consents, Raw_VISIT and the day
  counts of Raw_SUBJ.
- By the end of the data every enrolled participant has one row in Raw_STUDCOMP,
  and every dosed participant one in Raw_SDRGCOMP, deaths included. An enrolled
  participant who was never dosed has no row in Raw_SDRGCOMP.
- Raw_AE `aeterm`: the event in the site's own words, beside the coded term
  `mdrpt_nsv`. For example, 'joint pain' for Arthralgia.
- The new reference table `ae_reported_terms` lists six wordings for each of the
  13 coded terms: the coded term itself (about 3 events in 10), four others, and
  a misspelling (about 1 in 20). The other five were written for sim.data,
  without a coding dictionary or any real record. The coded term stays the true
  event, and each wording belongs to one coded term.

## Checks

- The schema check lists the three columns as sim.data's own. The 9 known
  differences from gsm.datasim are the same as in 0.3.0.

# sim.data 0.3.0

## Breaking changes

For anyone who reads snapshots or `site/data/prebuilt.json` from 0.2.0. The
same seed gives different rows in the tables named here.

Columns gone from snapshots (still in `ds_table()`):

- Raw_STUDCOMP `compdt`.
- Raw_SDRGCOMP `sdrgreas` and `sdrgend_dt`; `phase` now holds the end date.
- Raw_LB `lbresu`, `lbnrlo` and `lbnrhi`.
- Raw_QUERY `form`, `query_seq`, `answered_dt` and `closed_dt`.

Renamed:

- Raw_LB `lbresn` is now `rptresn`.

Order:

- Many tables have their columns in a new order. Read columns by name.

Different types or values:

- Raw_VISIT `visit_dt`, Raw_OverallResponse `rs_dt` and Raw_PK `pkdat`: text as
  YYYY-MM-DD in R, not dates. In `prebuilt.json` they look the same as before.
- Raw_SDRGCOMP `phase`: the date treatment ended, not the text 'Treatment'.
- Raw_AE `aeen_dt`: never blank. Use `aeongo` to find ongoing events.
- Raw_AE `aetoxgr`: a fatal event is grade 4, not 5, until the day of death.
- Raw_AE `entered_dt`: most serious events are entered within a day of onset.
- Raw_Randomization `status`: 'Active', not 'Randomized'.
- Raw_SITE `site_status`: can be blank.
- Raw_DATAENT and Raw_DATACHG `form`: codes form1 to form8, not form names.
- Raw_DATAENT, Raw_DATACHG and Raw_QUERY `visnam`: a visit name for adverse
  event forms, not 'Adverse Events'.
- Raw_IE `ietestcd`: codes incl1 to incl10 and excl1 to excl10; 20 rows per
  participant, not 10.
- Raw_IE results: a screen failure can meet every criterion. Its reason is then
  in Raw_ENROLL `sfreas`.
- Raw_LB `battrnam` and `lbtstnam`: two batteries and 30 tests, not 34;
  `toxgrg_nsv` is blank for seven tests.
- Raw_PK `pktpt` and `foldername`: seven cycle 1 samples, all under VISIT 1.
- Raw_PD `description`: one fixed text for every deviation; `crocategory` can
  be 'Stratification error'.
- Raw_ConMeds: fewer rows (122, not 150, in the default study), and some name the
  other medication listed for the event. See "Medications" below.
- The event log, also in `prebuilt.json`: two new event types, `repeat` for a
  second course and `dup` for a copy (only when asked for). A second course's id
  ends in `/repeat:1` and its parent is the first course, not the adverse event.

New inputs, only for `ds_run_workflow()` and workflows of your own that call one
of these. The events need a new column; without it the run stops with an error
that names the column.

- `raw_ae` and `adverse_event`: `sae_entry_lag`, the days from onset until a
  serious event is entered.
- `raw_conmeds`: `cm_n`, which of the term's two medications (1 or 2); `cm_days`,
  the days from start to end; and `cm_copy_lag`, the days a copy is entered after
  its original (0 for a record that is not a copy). To get second courses and
  copies too, call the new workflow `conmed`, which also needs `cm_repeats`: 1 if
  the medication may be given again, else 0.
- `raw_enroll`, `enrollment` and `participant_record`: `sfreas`, the reason for a
  screen failure, or blank.
- `raw_lb`: `lb_graded`, whether the test has a toxicity grade.
- `raw_pk`: `pk_time`, when the sample is due, such as 'Pre-dose'.
- A Call with `from: lab_tests` or `from: pk_samples` has those two already.
- `visit`: `study_end_dt`, the last day of the study.
- `site`, `participant`, `participant_record`, `adverse_events` and `death`:
  `sae_late_prob`, the chance that a serious event is entered late (0 for never).
  `site` also needs `event_dt`, the day it starts.

## Medications

- The medications given for one adverse event are different ones. Before, the
  same one could come up two or three times for one event, now and then with the
  same dates, so that whole rows of Raw_ConMeds were repeated. An event now has
  one or two medications, never three. Events without a repeat keep their rows,
  and no other table changes. Reported in
  [issue 7](https://github.com/jwildfire/sim.data/issues/7); thank you,
  elong0527.
- Repeats are common in real data, so they are now made on purpose, and you
  choose how many:
  - `conmed_repeat_prob`, 0.1 by default: the chance that the first medication of
    a treated event is given again, 1 to 7 days after the first course ends. In
    the default study 9 of 72 treated events have a second course.
  - `conmed_dup_rate`, 0 by default: the share of medication records entered
    twice, to try out a check for duplicates. The copy differs from its original
    only in `event_id`, which ends in `/dup:1`, and in the date it was entered.
- A new workflow, `conmed`, makes the record, the second course and the copy. The
  event log names it as the workflow of a record and of a second course; a copy
  still names `raw_conmeds`.

## Raw tables follow gsm.datasim's schema

The raw tables now have the column names, order, types and coded values of
the raw tables gsm.datasim writes (its dev branch, 2.2.0.9000 at commit
284398e): 9 known differences remain. Rows still come from sim.data's one
timeline. README's "Differences from gsm.datasim" describes each table.
Raw_Randomization keeps `arm`, the treatment arm: it is sim.data's own extra
column, after gsm.datasim's columns.

New tables, each with its own workflow called by `site`:

- Raw_BURDEN: the number of protocols each site's investigator runs, one row
  per site. New parameter `burden_missing_rate` (default 0.08), the share of
  sites with no row.
- Raw_SDRWORKLOAD: each site's visits waiting for source data review and its
  next interim monitoring visit, worked out for the snapshot date by the new
  workflow `snapshot_sdrworkload`. New parameter `sdr_missing_rate` (default
  0.08).

New columns:

- Raw_SUBJ: the 23 derived `drv_` columns and `rbqm_flags`, worked out for the
  snapshot date from the other tables of the same snapshot.
- Raw_AE: `aeout`, `aereldrv`, `aesdth` and `drv_sae_late_flag`.
- Raw_ENROLL: `sfreas`, the screen failure reason. Half of the screen failures
  fail an eligibility criterion and have a blank reason; the rest meet every
  criterion in Raw_IE.

Changed values and rows:

- Raw_LB: 30 tests in two batteries (was 34; the coagulation and urinalysis
  tests are gone), a blank toxicity grade for the seven tests with no grading
  scale, and a panel at the Follow-up visit.
- Raw_PK: the cycle 1 schedule, seven samples on Days 1, 2, 4, 8 and 15, all
  filed under VISIT 1 (was five samples over three visits).
- Raw_PD: a new category, Stratification error, for some enrolled
  participants; `description` is gsm.datasim's one value, and the deviation's
  own term is the internal column `deviation_term`.
- Raw_AE: a serious event is entered 0 or 1 days after onset at most sites;
  four sites in ten enter some late. About 15 to 20% of serious events are
  late.
- Raw_DATAENT and Raw_DATACHG: `form` holds the codes form1 to form8, from the
  new reference table `form_codes`; the form itself is the internal column
  `form_domain`.
- Adverse event forms in Raw_DATAENT, Raw_DATACHG and Raw_QUERY are filed under
  the participant's latest visit on or before onset, not 'Adverse Events'.
- Raw_SITE: `site_status` is blank for sites with no status on file. New
  parameter `site_status_missing_rate` (default 0.08).

Fixed:

- Site ids past 999 sites and participant ids past 9,999 participants keep
  every digit; before, two sites or participants could share one id.
- Raw_STUDY `est_lpfv` is never after the study end when `enroll_months` is
  longer than `months`.

Checks:

- `tests/testthat/test-gsm-schema.R` and the local tool
  `tools/gsm-schema-check.R` compare the default study over seeds 1 to 20 with
  `tests/testthat/fixtures/gsm_datasim_schema.json` (schema facts only, no data
  rows; made by the local tool `tools/gsm-schema-build.R`). The test fails on
  any difference that is not in
  `tests/testthat/fixtures/gsm_schema_known_differences.txt`, and on a listed
  one that is gone. Raw_ConMeds and Raw_Randomization `arm` are declared as
  sim.data's own; any other extra table or column fails.
- The 9 known differences, eight of them coded value sets:
  - Raw_OverallResponse `foldername` holds the response visit; gsm.datasim
    writes 'final response' in every row.
  - Raw_PK `foldername` is VISIT 1 for every sample; gsm.datasim files samples
    under all eight visits.
  - Raw_STUDCOMP `compreas` has 'Study Terminated by Sponsor' and no 'Physician
    Decision'.
  - Raw_SUBJ `drv_premature_discontinuation_reason` lacks the reasons that need
    treatment to stop while the participant stays on study, which sim.data does
    not model.
  - Raw_SUBJ `drv_ae_medra_coded_terms` holds the terms of sim.data's own fatal
    related adverse events.
  - Raw_SUBJ `drv_drg_completion` has no 'Potential No' in the snapshots
    compared.
  - Raw_SUBJ `drv_premature_death_status` also has 'Premature Death (31-90
    days)'.
  - Raw_SUBJ `drv_study_disposition` also has 'In Screening', for a participant
    whose enrollment decision is not in yet.
  - Raw_STUDCOMP `compyn` is never blank; gsm.datasim leaves some blank.
- The comparison looks at every snapshot, writes every differing value out,
  and lists the columns whose values it does not compare, with the reason.
- The kept column list (`tests/testthat/fixtures/gsm_raw_columns.csv`) and
  `tools/gsm-mapping-check.R` follow gsm.mapping's dev branch (1.3.0.9000,
  commit 60ed676): 24 raw tables.

## Site

- The homepage shows the workflow tree: every workflow, call and raw table
  of one study, drawn in the browser from the package's own workflow graph
  (`site/data/graph.json`), so it stays current with the workflow files. A
  new check, `node tools/check-workflow-tree.mjs`, runs in CI and fails if
  the drawing misses or doubles a workflow, call or raw table.
- The site takes the rainbow-hex style (version 1.1, copied into
  `site/vendor/rainbow-hex/`): paper and graphite, plum links, Instrument
  Sans, Instrument Serif and IBM Plex Mono (served from `site/vendor/fonts/`),
  and a faded honeycomb band in the shared header. Light and dark follow the
  system.
- The homepage opens on the workflow tree: one short title row (what
  sim.data makes, in one sentence, and the two ways in), then the whole tree
  on the first screen of a laptop or desktop, sized to the window. On a phone
  the tree scrolls sideways and opens at `participant_record`. Below it, "How
  it works" is six cards, then "Try it in R" and "Status".
- The rainbow hex mark is the site's logo and tab icon on every page, the
  header has one width on every page, and the link-share image
  (`site/assets/share.png`, made by `tools/make-share.sh`) shows the new look
  and the tree.

# sim.data 0.2.0

- Renamed from datasim to sim.data: the package (`library(sim.data)`,
  `pak::pak("jwildfire/sim.data")`), its classes (`sim_data_run`,
  `sim_data_workflows`) and the workflow step names (`sim.data::Sql`,
  `sim.data::Call`). The exported functions keep their names.
- The old step names `datasim::Sql` and `datasim::Call` are still accepted
  in this release: `ds_workflows()` rewrites them to the new names with one
  deprecation warning. They will be refused in a later release.
- Outputs are unchanged: the same seed and parameters give the same rows as
  datasim 0.1.0.
- The site moved to <https://jwildfire.github.io/sim.data/> and the source
  to <https://github.com/jwildfire/sim.data>.

# datasim 0.1.1

- Every page of the site now has a GitHub icon at the right of its header,
  linking to the repository.

# datasim 0.1.0

First release.

## Engine

- Workflows are YAML files in 'workr' format with two step kinds,
  `datasim::Sql` and `datasim::Call`. 'workr' runs every workflow; DuckDB
  executes all SQL.
- `Call` builds a table of events from the current ones (`as`, `repeat`,
  `from`, `key`, `where`, `with`, `when`) and runs the callee over it, depth
  first. Event ids are paths (`study/site:3/participant:17/ae:4`); every event
  is in `event_log`. An empty event table stops a branch; `max_depth` stops a
  chain that never ends.
- Random draws (`u`, `u_int`, `u_norm`, `u_date`) are pure functions of the
  seed, the event id and the draw name, so a run gives the same rows in any
  row order and at any thread count.
- `ds_workflows()` checks ids, callees, declared reads, appends and calls, that
  only a leaf appends to its table (by name), and refuses the common sources of
  results that depend on anything but the seed: random and clock functions,
  unordered picks, file reads and session statements. The check reads the SQL
  text, so it catches common cases rather than proving a workflow safe.
- `ds_run()`, `ds_run_workflow()`, `ds_snapshot()`, `ds_snapshots()`,
  `ds_table()`, `ds_event_log()`, `ds_trace()`, `ds_params()`, `ds_graph()`,
  `ds_graph_json()` and `ds_close()`.

## Domains

- 23 raw tables with the column names the 'gsm' mapping workflows read:
  Raw_STUDY, Raw_SITE, Raw_SUBJ, Raw_ENROLL, Raw_Randomization, Raw_IE,
  Raw_Baseline, Raw_VISIT, Raw_VS, Raw_LB, Raw_PK, Raw_OverallResponse,
  Raw_AE, Raw_ConMeds, Raw_PD, Raw_AntiCancer, Raw_SDRGCOMP, Raw_STUDCOMP,
  Raw_Consents, Raw_Death, Raw_DATAENT, Raw_DATACHG and Raw_QUERY.
- 49 workflows (study, site, 2 participant, 14 event, 23 leaf and 8
  snapshot), plus 9 reference tables (adverse event terms, geography,
  eligibility criteria, deviation terms, visit plan, visit forms, lab tests,
  PK samples and form fields).
- Every participant has a fate drawn once (completed, dropout, death or still
  ongoing); screening, enrollment, visits, adverse events, deviations, new
  therapy, treatment end and study end all follow it. Deaths are the share
  `death_rate` (default 5%) of fates; a death that would fall after the study
  end is not recorded, as the participant is still on study then. A third of
  the dropouts leave before their first dose, within four weeks of
  enrollment. Participants still on study when it ends get end-of-treatment
  and end-of-study records on the study's last day, with the reason 'Study
  Terminated by Sponsor', so a study shorter than the treatment course shows
  most participants discontinued.
- Values hold together within a participant: adverse event grades run 1 to 4
  (grade 4 is always serious, lower grades less often), a death caused by an
  adverse event has its fatal (grade 5) adverse event ending that day, an
  event before the first dose is not related to study drug, adverse event and
  medication end dates stay within the participant's time on study,
  medications fit the event they treat, progressive disease is not followed
  by a response, a death from disease follows progression, time on treatment
  runs to the end of treatment record, the baseline scan comes by
  enrollment, diastolic pressure stays below systolic, hematocrit and
  erythrocytes follow hemoglobin, the white cell differential never exceeds
  the total, and lab and vital sign values stay within plausible limits. Age
  (18 to 85) and race (by the site's country) fit an oncology study.
- Every screened participant has the Screening visit; later visits are for
  dosed participants only.
- Visit forms (the screening forms included) and adverse event forms are
  entered into Raw_DATAENT, get field-level changes in Raw_DATACHG, and may
  raise queries in Raw_QUERY, with up to three queries per form.
- Study parameters: `study_id`, `n_participants`, `n_sites`, `start_dt`,
  `months`, `enroll_months`, `screen_fail_rate`, `ae_rate`, `conmed_prob`,
  `visit_gap_days`, `entry_lag_mean`, `query_rate`, `death_rate`,
  `dropout_rate`, `ie_violation_rate`, `pd_rate`, `consent_withdrawal_share`
  and `anticancer_prob`. An `enroll_months` above `months` counts as
  `months`, so enrollment never runs past the study end.

## Snapshots

- A snapshot is the rows entered by its date. Tables whose columns depend on
  the date have their own snapshot workflow: adverse event ongoing flags and
  end dates, medication end dates, the subject table (enrollment shows from
  its date; time on study and on treatment), the site and
  study tables (status Active until close), the data changes made by the date,
  and query status and age.
- No row shows before the rows it depends on: a participant's screening, lab,
  visit and data entry rows wait for the subject row, randomization waits for
  enrollment, visit results wait for the visit row, the end of study record
  waits for the end of treatment record, and consent withdrawal and death
  wait for the end of study record.
- Time on study counts to the snapshot date until the end of study record is
  in the snapshot, and time on treatment until the end of treatment record
  is. Medication end dates after the snapshot date are blank, as adverse
  event end dates are.

## Browser engine and site

- The site has Home, Demo and Design pages. It loads only its own files; the
  browser engine and the table viewer are vendored.
- The Demo's DuckDB connection turns off extension auto-install and
  auto-load and external access (`enable_external_access`), then locks its
  settings, before any workflow SQL runs, so DuckDB reads no file or URL. The
  page's content security policy may not bind DuckDB's worker, so this is set
  in DuckDB itself. `tools/check-site.sh` fails if a connection is opened
  without these settings.
- The Demo runs the same workflow SQL in a JavaScript engine on DuckDB-Wasm,
  with a viewer, an as-of slider and row tracing back to the step that made
  the row. If DuckDB cannot start it shows a pre-built study instead.
- The Design page has the written design, a clickable map of all workflows,
  and a view of each table's chain of events.
- `tools/parity` runs five studies in both engines and compares every table,
  the snapshots with their row order and every statement run, then checks
  skipped steps, error messages and the handling of parameters and seeds
  (local only), with the Demo's DuckDB settings on both sides. Both engines check parameters the same way and refuse a
  numeric seed larger than 2^53.
- A `Call` whose `key` is NULL on any row it builds stops with an error. The
  check runs before `where`, so it also stops when `where` would drop that
  row, and when `where` reads the event id.

## Checks

- Tests cover the engine, every domain, a whole-study check of dates and
  links across tables, how the domains hold together clinically, determinism
  on one and four threads, and the 21 raw tables the 'gsm' mapping workflows
  read against a kept list of the columns and types they read.
- `tools/gsm-mapping-check.R` (local only; needs gsm.mapping 1.1.6, which is
  not on CRAN) runs every gsm.mapping mapping workflow on full snapshots of
  the default study with two seeds and on a mid-study snapshot (the Consents
  mapping needs `gsm.endpoints` and is reported as skipped when it is
  missing). CI installs only CRAN packages and workr.
- CI rebuilds `site/data/engine.json` and `site/data/graph.json` and fails if
  either differs from the committed file.
- `R CMD check` passes. `tools/check-site.sh` checks the site pages, their
  content security policies, share tags, and code that would write HTML from
  strings, run strings as code, use browser storage, load from elsewhere or
  set a property on the global object, outside addresses in the notes served
  with the vendored files, and DuckDB connections without the settings above
  (also in the unserved early check page in `tools/dev-check/`).
- License: Apache License 2.0 only (`Apache License (== 2.0)`). `NOTICE`
  names every borrowed source, including flatbuffers and tslib, which are
  inlined in the DuckDB-Wasm bundle with apache-arrow; the bundle script
  installs every inlined package at an exact version.

## Known gaps

- Treatment and visits go on as planned after progression: each
  participant's fate and last day are drawn once, before any visit.
- Lab, vital sign and response values are drawn afresh at each visit, with
  no trend from one visit to the next (within one lab sample, hematocrit, red
  cells, neutrophils and lymphocytes follow hemoglobin and white cells).
- Raw_DATAENT has rows only for the forms of visits and adverse events;
  records made outside a visit (enrollment, randomization, deviations,
  medications, new therapy, consent withdrawal, death) have none.
- Call depth reaches 11 of 12, so new work under data entry may need
  `max_depth` raised in both engines.

## Changes from gsm.datasim

- One timeline instead of a random delta per snapshot: a snapshot is the rows
  entered by its date, so no row disappears from a later snapshot. Columns
  that depend on the date (ongoing flags, end dates, time on study, site and
  study status, data changes, query status and age) are worked out again for
  each snapshot.
- Dates are real: enrollments, the onsets of adverse events, the starts of
  medications and entries fall inside each participant's time on study, and
  every row records when it was entered. End dates of adverse events and
  medications stay within the participant's time on study.
- Raw_ENROLL keeps screen failures (`enrollyn` N) and Raw_SUBJ matches it.
- Adverse events belong to enrolled participants only.
- Visits, labs, vital signs, PK samples and response are dated from each
  participant's own dates; after the Screening visit, for dosed participants
  only.
- Data changes and queries follow the entered forms and their entry dates, and
  query status is worked out as of the snapshot.
- Screening, deviations, randomization and the end of treatment and study
  follow each participant's own fate.
