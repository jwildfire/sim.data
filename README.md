# sim.data

sim.data simulates the raw data of a clinical trial. The simulation is a set of
composable YAML workflows whose steps are SQL, run by
[workr](https://github.com/Gilead-Public/workr) with [DuckDB](https://duckdb.org)
in R. The same workflow files also run in the browser, on DuckDB-Wasm, and every
value is a pure function of a seed, so the same seed gives the same data in both.
All data is simulated; no real study, site or person is involved.
sim.data was released as datasim 0.1.0.

Site: <https://jwildfire.github.io/sim.data/>

- [Home](https://jwildfire.github.io/sim.data/): what sim.data is.
- [Demo](https://jwildfire.github.io/sim.data/demo/): run a study in your browser and trace any row back to the step that made it.
- [Design](https://jwildfire.github.io/sim.data/design/): how the workflows fit together, with a map you can click.

The study is simulated once, on one timeline: sites open, participants are
screened, enrolled, dosed and visited, adverse events and deviations happen,
participants finish or leave, and forms are entered, queried and changed. Every
row records the event that made it and the day it reached the database, so a
snapshot at any date is the rows entered by that date. The columns have the
names gsm.datasim writes; a snapshot can have the names the 'gsm' mapping workflows
read instead.

## Install

```r
# install.packages("pak")
pak::pak("jwildfire/sim.data")
```

workr is not on CRAN. It comes from its public repository, pinned to tag
v1.1.1, through the `Remotes` line in `DESCRIPTION`, so `pak` installs it for
you. Every other dependency is on CRAN.

## Example

```r
library(sim.data)

run <- ds_run(list(n_participants = 100, n_sites = 10), seed = 1)
snap <- ds_snapshot(run, "2024-12-31")
sapply(snap, nrow)
head(snap$Raw_AE[, c("subjid", "mdrpt_nsv", "aeterm", "aetoxgr", "aest_dt", "aeongo")], 3)

# Monthly snapshots, as a list of raw data by date
snaps <- ds_snapshots(run, seq(as.Date("2024-02-01"), by = "month", length.out = 11) - 1)
sapply(snaps, function(s) nrow(s$Raw_AE))

ds_close(run)
```

- `ds_params()` lists the study parameters with a plain label, a unit, the default and the limits (see "Parameters" below).
- `ds_snapshot(run, "2024-12-31", engine_columns = FALSE, names = "gsm")` gives the tables with the names the workflows of gsm.mapping read, each lab result's unit and limits, and site ids that start with `SITE`. Raw_SUBJ then also shows each enrolled participant's arm, so hide that column where nobody may see the arms. The help lists what differs. In the browser engine, `snapshotSql(engine, "raw_subj", "gsm")` is the query for such a table once `snapshot(run, "2024-12-31")` has run; its last two columns are the engine's own, to be left out for gsm's workflows.
- `ds_event_log(run)` lists every event, and `ds_trace(run)` shows which step made what.
- `ds_graph()` describes every workflow, for drawing.
- `ds_reference()` lists the rows of the tables you can replace, and `ds_protocol()` reads a protocol.
- `ds_run(config = "study.yaml")` runs a study written in one file, and `ds_write_config()` writes one (see "One file for a study" below).
- `ds_settings("study.yaml")` lists what such a file sets, next to what its protocol says and what the study would have without each line.
- A default run takes about two seconds.

## Parameters

`ds_run()` takes these as a named list; `ds_params()` gives the same table in R.
A value outside its range stops the run with a message that names the range, in R
and in the browser; nothing is moved to the nearest limit. `death_rate` and
`dropout_rate` must add up to at most 1. The largest values of `n_participants`,
`n_sites`, `months`, `visit_gap_days` and `entry_lag_mean`, and the range of
`start_dt`, are ceilings, each tried out on its own, not limits of the method: the
largest `n_participants` takes minutes and gigabytes of memory.

| Parameter | Default | Range | What it is |
|---|---|---|---|
| `study_id` | DS-001 | any text | Study identifier, the `studyid` of every table |
| `n_participants` | 100 | 0 to 100,000 | Participants screened |
| `n_sites` | 10 | 1 to 5,000 | Sites |
| `start_dt` | 2024-01-01 | 1900-01-01 to 2100-12-31 | First day of the study |
| `months` | 12 | 1 to 240 | Length of the study in calendar months, when `study_end` is `months` |
| `study_end` | months | `months` or `last_visit` | What ends the study: its `months`, or the last planned visit of the last participant enrolled. With a protocol and no `months` the default is `last_visit` |
| `enroll_months` | 6 | 1 to 240 | Length of the enrollment period in calendar months; at most `months`. The default gives way to a shorter study |
| `screen_fail_rate` | 0.25 | 0 to 1 | Share of screened participants who fail screening |
| `ae_rate` | 0.5 | 0 to 3 | Adverse events per participant per 30 days on study |
| `ae_screen_rate` | 0 | 0 to 3 | Adverse events per screened participant per 30 days between screening and first dose |
| `conmed_prob` | 0.4 | 0 to 1 | Chance that an adverse event is treated with medication |
| `conmed_repeat_prob` | 0.1 | 0 to 1 | Chance that the first medication of a treated adverse event is given a second time |
| `conmed_dup_rate` | 0 | 0 to 1 | Share of medication records entered twice |
| `visit_gap_days` | 28 | 1 to 365 | Days between scheduled visits |
| `entry_lag_mean` | 4 | 0 to 365 | Mean days from an activity to its data entry, before the site's own factor |
| `query_rate` | 0.25 | 0 to 2 | Chance that an entered form raises a query (from 1 up, every form does); half of it is the chance of a re-query |
| `death_rate` | 0.05 | 0 to 1 | Share of enrolled participants whose fate is death on study |
| `dropout_rate` | 0.15 | 0 to 1 | Share of enrolled participants who leave early |
| `ie_violation_rate` | 0.05 | 0 to 1 | Share of enrolled participants enrolled despite a criterion not met |
| `pd_rate` | 0.25 | 0 to 1 | Protocol deviations per enrolled participant per 30 days on study |
| `lab_high_grade_rate` | 0.005 | 0 to 1 | Share of lab results of grade 3 or higher, of tests with a grade and a result of their own |
| `liver_rate` | 0 | 0 to 1 | Share of dosed participants whose ALT, AST and bilirubin rise together |
| `outliers` | none | `none`, `few` or `many` | Sites that stand out, picked at random (see "Unusual sites") |
| `consent_withdrawal_share` | 0.4 | 0 to 1 | Share of those leaving early who withdraw consent; the rest are lost to follow-up |
| `anticancer_prob` | 0.5 | 0 to 1 | Chance of new anticancer therapy before leaving early or dying |
| `burden_missing_rate` | 0.08 | 0 to 1 | Share of sites with no Raw_BURDEN row |
| `sdr_missing_rate` | 0.08 | 0 to 1 | Share of sites with no Raw_SDRWORKLOAD row |
| `site_status_missing_rate` | 0.08 | 0 to 1 | Share of sites with a blank `site_status` |
| `phase` | drawn | any text | Phase on the study record |
| `therapeutic_area` | Oncology | any text | Therapeutic area on the study record; it changes no rate |
| `indication` | drawn | any text | Indication on the study record |
| `study_title` | drawn | any text | Protocol title on the study record |
| `product` | drawn | any text | Product name on the study record |
| `n_planned` | 0 | 0 to 1,000,000 | Planned enrollment on the study record; 0 works it out from `n_participants` and `screen_fail_rate` |

## Settings, arms and protocols

A study is described in three ways, from the simplest to the fullest. All three
work the same in R and in the browser engine, and all three fit in one file (see
"One file for a study" below).

Single values are parameters. Six of them only fill in the study record
(Raw_STUDY): `phase`, `therapeutic_area`, `indication`, `study_title`,
`product` and `n_planned`. They change no rate and no other table. The one
exception: in a study with a protocol, `n_planned` also sets how many are
screened when you do not say.

```r
ds_run(list(n_participants = 120, phase = "P2", therapeutic_area = "Neurology"))
```

Lists are reference tables, and you can hand over your own rows for them:

| Table | What it holds |
|---|---|
| `arms` | the treatment arms and their randomization weights |
| `visit_plan` | the visits, by study day and window or by visit gaps, and the visit that ends treatment |
| `visit_forms` | the forms of each visit: vital signs (VS), labs (LB), and so on |
| `visit_labs` | which lab tests are drawn at which visit, by the test's name |
| `lab_tests` | the lab tests, with unit and normal range |
| `pk_samples` | the pharmacokinetic samples |
| `visit_ecgs` | the visits at which an ECG is taken; empty unless you fill it |
| `scores` | the questionnaire and rating scores, with what they look like; empty unless you fill it |
| `visit_scores` | which score is measured at which visit; empty means every score at every visit |
| `arm_effects` | what an arm changes; empty means that every arm is alike |
| `site_traits` | the sites made to differ from the others; empty unless you fill it |

```r
# Three arms, 2:1:1
ds_run(reference = list(
  arms = data.frame(arm_name = c("Placebo", "Low", "High"), arm_weight = c(2, 1, 1))
))
```

Rows you give replace all the rows of their table. An arm's chance is its weight
over the sum of the weights: any weight above 0, up to 1,000,000. A new `visit_plan`
needs its own `visit_forms` and `pk_samples` too, since those name the visits,
and in place of a protocol's plan also `visit_labs`, `visit_ecgs` and
`visit_scores` where the protocol has labs, ECGs or scores. A table with no rows
will do: `data.frame()` in R, `[]` in a study file.
Rows that do not fit together stop the run with one sentence that says what is
wrong.

A protocol fills in both. sim.data reads files of the format
`study.builder/protocol/1`, which study.builder makes from a CDISC USDM study
definition. It does not read USDM itself.

```r
p <- ds_protocol("my-study.protocol.json")
p                    # the settings, and notes on what is not simulated
run <- ds_run(list(n_sites = 12), protocol = p)
run$notes            # the same notes, how many are screened, and the errors planted
```

In the browser engine (`site/engine/sim.data-engine.mjs`), with rows as objects
and the protocol as parsed JSON:

```js
const run = await runStudy(db, engine, {
  params: { n_participants: 120 },
  reference: { arms: [{ arm_name: "Placebo", arm_weight: 1 }, { arm_name: "Drug", arm_weight: 2 }] },
  protocol,
  seed: 1,
});
```

- Used: the visits with their study days and windows, the arms, the vital signs
  and lab tests of each visit, the visits with an ECG or a score, and the
  study's name, title, phase, indication, therapeutic area, product and planned size.
- An arm is a name, or a name and a weight: `{"name": "Drug", "weight": 2}`. A
  plain name counts as weight 1, so arms without weights are equal.
- What wins, from first to last: `params`, `reference` and `seed` in the call; the
  settings and tables of a study file; the protocol; the defaults.
- How many: without `n_participants`, a protocol study screens
  `n_planned / (1 - screen_fail_rate)` participants, rounded up. That enrolls
  about the number planned: a few more or fewer, by chance. A protocol that plans
  300 screens 400 at the default rate. One with no planned size, or with one that
  is not a whole number above 0, screens 100.
- Study length: a protocol study runs until the last participant enrolled has
  had the last planned visit. To stop it at a set length, give one argument:
  `ds_run(list(months = 7), protocol = p)`. A study without a protocol runs for
  `months` (default 12); `study_end = "last_visit"` runs it to the last visit too.
- The errors sim.data plants on purpose (the `findings` of `ds_params()`) stay on
  in a protocol study. `run$notes` lists each with its value. Set them to 0 for a
  study without them.
- Lab tests are matched by name to the reference table `lab_catalog`. A test
  with a usual range gets results; a test without one is recorded with no
  result; a test whose answer is not a number, such as an HIV test, is left out.
- The units and normal ranges in `lab_tests` and `lab_catalog` are generic adult
  values written for simulation: one range for every participant, whatever their
  sex or age, not from a cited source or a laboratory. They are not for clinical use.
- A score the protocol schedules, such as MMSE, is simulated once you give it
  settings ("Scores" below).
- Not simulated: procedures, any difference between arms that you do not give
  (`arm_effects`), and the protocol's planned age and eligibility
  criteria. `run$notes` lists what the protocol asked for and did not get, and any
  field of the file that sim.data does not know. One activity stands for one
  thing: "Vital signs and ECG" with no domain is an ECG only, and a note names
  it. To have both, list two activities. `run$notes` also gives the protocol
  file's own notes, marked as the file's own words. The notes describe the
  protocol as it was read, before anything you gave in `params` or `reference`
  replaced it.
- With visits before day 1, a participant is enrolled and randomized on the day
  of first dose. Screening leaves room for every other visit before day 1. Each
  visit moves in its own window, so visits whose windows overlap can fall out of
  order.
- A protocol file is someone else's text. Its names are stored as text and never
  run. A text it uses of more than 10,000 characters is refused, and so are a list
  of more than 5,000, more than 20,000 lab tests or scores counted at every
  visit, and any text that holds a NUL or half of a surrogate pair. The limits on
  the file are those of a study file, below.
- Tumor scans, oncology eligibility criteria and new anticancer therapy stay in
  every study, whatever its indication.

## ECG

A study has ECGs at the visits you name in `visit_ecgs`, or that its protocol
schedules: an activity whose name says ECG, EKG or electrocardiogram. One that is
worn or goes on (Holter, telemetry, 24-hour, a patch) or that puts on or takes off
electrodes is left out, and listed in `run$notes`. But if the file gives it no
domain, and its words name a vital sign or a lab test, such as a heart rate, it is
read as vital signs or lab tests, as before, and not listed. A study has no ECG
otherwise.

```r
run <- ds_run(reference = list(visit_ecgs = data.frame(ecg_visit = c("Screening", "VISIT 1", "VISIT 3"))))
ds_snapshot(run, "2024-12-31")$Raw_EG
```

```js
await runStudy(db, engine, { reference: { visit_ecgs: [{ ecg_visit: "Screening" }, { ecg_visit: "VISIT 1" }] }, seed: 1 });
```

- `Raw_EG` has three rows per visit: `QTcF Interval, Aggregate`, `QTcB Interval,
  Aggregate` (both msec) and `ECG Mean Heart Rate` (beats/min), one ECG a visit
  even where a protocol says triplicate.
- A participant has a heart rate and a QTcF of their own, and visits vary around
  them. QTcB follows from the two. The pulse in Raw_VS goes with the participant's own
  heart rate, but not with an arm's effect on it. The numbers are written for
  simulation.
- An ECG comes from its reader, not through a form: it adds no row to
  Raw_DATAENT, Raw_DATACHG or Raw_QUERY.
- A study without ECGs has no `Raw_EG` in its snapshots, not an empty one.

## Scores

A questionnaire or rating score is a row of `scores`. This is ADAS-Cog (11) as
the CDISC pilot measures it: a mean of 24, 2.5 points worse by week 24, a
standard deviation of the change of 6.5.

```r
run <- ds_run(
  list(n_participants = 120, n_sites = 12), protocol = "cdisc-pilot.protocol.json",
  reference = list(
    scores = data.frame(score_name = "ADAS-Cog (11)", score_base = 24, score_sd = 6.5,
                        score_change = 2.5, score_min = 0, score_max = 70),
    visit_scores = data.frame(score_visit = c("Baseline", "Week 8", "Week 16", "Week 24"),
                              score_name = "ADAS-Cog (11)")
  )
)
ds_snapshot(run, "2024-12-31")$Raw_QS
```

```js
await runStudy(db, engine, {
  params: { n_participants: 120, n_sites: 12 }, protocol,
  reference: {
    scores: [{ score_name: "CIBIC+", score_base: 4, score_sd: 1, score_change: 0.3, score_min: 1, score_max: 7 },
             { score_name: "NPI-X", score_base: 12, score_sd: 9, score_min: 0, score_max: 144 }],
  },
  seed: 1,
});
```

| Column | Left out | Meaning |
|---|---|---|
| `score_name` | needed | its name in Raw_QS (`qststnam`) |
| `score_base`, `score_base_sd` | needed, `score_sd` | mean before treatment, before results are cut at a limit, and its spread between participants |
| `score_change` | 0 | mean change from there |
| `score_day` | the last visit it is measured at | study day on which the change is complete: a straight line from first dose, then flat |
| `score_sd` | needed | standard deviation of a participant's change |
| `score_own` | 0.5 | how a participant's results hang together: the share of that spread (its variance) that is their own at every visit; 1 is a steady difference, 0 is new at each visit |
| `score_min`, `score_max` | no limit | least and largest result |
| `score_dec` | 0 | decimals; 0 is whole numbers |

- A protocol lists the visits of its scores by the names it gives them. Use
  that name, as the second example does, and you need no `visit_scores`; use
  another, as the first does, and you give your own. Rows of a score with no
  settings are not used, and `run$notes` lists the scores a protocol measures.
- Everyone who has the visit has the score, people who fail screening too.
- Results are cut at `score_min` and `score_max`, when you give them. So near the
  least value the mean is pushed up, and near the largest it is pushed down, at
  every visit: also before first dose, where it is then not `score_base` itself,
  and when no change is asked for. The spread grows with the first visit after
  first dose, so more results are cut from then on. NPI-X above rises by a little
  under a point for that reason.
- A change, or an effect of an arm, that brings the mean near a limit is cut the
  same way, so it can come out smaller than asked for. CIBIC+ above does this, by
  very little. From 20 points down to 2, with a standard deviation of 6 and a
  least value of 0, about 2.5 of the 18 points are lost.
- `run$notes` names each score whose mean starts near a limit, and each whose
  full change, with an arm's effect, would bring it near one, with the arms. It
  goes by the full change, also when the study ends before that. Near is within 2
  standard deviations, `score_base_sd` and `score_sd` taken together.
- Scores come from the rater, not through a form: they add no row to
  Raw_DATAENT, Raw_DATACHG or Raw_QUERY. A study with none has no `Raw_QS`.

## Differences between arms

Every arm is alike unless `arm_effects` says otherwise, one row per effect.

```r
run <- ds_run(
  list(liver_rate = 0.02),
  reference = list(
    arms = data.frame(arm_name = c("Placebo", "Drug"), arm_weight = c(1, 1)),
    scores = data.frame(score_name = "ADAS-Cog (11)", score_base = 24, score_sd = 6.5,
                        score_change = 2.5, score_min = 0, score_max = 70),
    arm_effects = data.frame(
      effect_arm   = "Drug",
      effect_on    = c("score", "ae", "ae", "dropout", "liver"),
      effect_of    = c("ADAS-Cog (11)", NA, "Nausea", NA, NA),
      effect_add   = c(-3, NA, NA, NA, NA),      # 3 points less of a rise
      effect_times = c(NA, 1.2, 2, 1.5, 5)       # times as often
    )
  )
)
ds_table(run, "arm_profile")   # each arm's share and rates, and which arms have an effect
```

```js
await runStudy(db, engine, {
  reference: { arm_effects: [
    { effect_arm: "Arm B", effect_on: "ae", effect_of: "Nausea", effect_times: 2 },
    { effect_arm: "Arm B", effect_on: "lab", effect_of: "Creatinine", effect_add: 0.2 },
  ] },
  seed: 1,
});
```

| `effect_on` | `effect_of` | Size | What it changes on the arm |
|---|---|---|---|
| `ae` | left out, or one term | `effect_times`, 0 to 10 | adverse events after first dose, all or those of one term (one of the ten terms of `ae_terms` drawn on study); one term's is on top of that of all |
| `dropout` | | `effect_times`, 0 to 100 | the share who leave early (`dropout_rate`) |
| `liver` | | `effect_times`, 0 to 100 | the share with a liver course (`liver_rate`) |
| `score` | a score | `effect_add` | the mean change, in points, reached as the score's own change is |
| `lab` | a lab test with a result of its own | `effect_add` | the mean result, in its unit, reached in a straight line over 28 days from first dose |
| `ecg` | `QTcF Interval, Aggregate` or `ECG Mean Heart Rate` | `effect_add` | the same |

- An effect on one arm changes no row of a participant on another. What is
  counted over people follows: the visits waiting for review at a site
  (Raw_SDRWORKLOAD).
- On its own arm, more events are added to the ones there and fewer are taken
  away from them; the same people leave early, and more, or some of them stay.
- Someone never dosed has no effect but that on `dropout`.
- An effect on `ae` does not change the fatal adverse event of a death
  (`death_rate`) or the event of a liver course (`liver_rate`), so `effect_times`
  of 0 leaves those.
- `arm_profile` has each arm's stretch of the randomization weights and what
  `arm_effects` makes of its rates: all adverse events (`ae_times`), leaving early
  (`dropout_rate`) and the liver signal (`liver_rate`). `made_to_differ` marks the
  arms with any effect. An effect on a score, a lab test, an ECG measure or one
  event term is not in it: read those in `arm_effects`, with
  `ds_table(run, "arm_effects")`.
- An effect is the same for everyone on the arm. Vital signs have none.
- An effect on a rate that is 0 is refused: there is nothing to multiply.

## Unusual sites and planted signals

By default every site has the same rates and no arm has a drug effect,
so any site or person that stands out does so by chance. These settings plant
something to find. All are off by default.

### Sites made to differ

`site_traits` takes one row per unusual site. Leave out a column, or a cell,
that is as usual.

```r
run <- ds_run(
  list(n_participants = 120, n_sites = 12, pd_rate = 1),
  reference = list(site_traits = data.frame(
    trait_site  = c(1, 2, 4),        # 0X001, 0X002 and 0X004
    size        = c(3.5, NA, NA),    # expects 3.5 times an ordinary site's participants
    ae_factor   = c(NA, 0.3, NA),    # writes down three adverse events in ten
    pd_factor   = c(3, 0.1, NA),     # three times the monthly deviations; one in ten written down
    pd_last_day = c(100, NA, NA),    # until study day 100
    lab_factor  = c(NA, NA, 3)       # three times the high-grade labs
  ))
)
ds_table(run, "site_profile")        # how every site was made
```

```js
const run = await runStudy(db, engine, {
  params: { n_participants: 120, n_sites: 12, pd_rate: 1 },
  reference: { site_traits: [
    { trait_site: 1, size: 3.5, pd_factor: 3, pd_last_day: 100 },
    { trait_site: 2, ae_factor: 0.3, pd_factor: 0.1 },
    { trait_site: 4, lab_factor: 3 },
  ] },
  seed: 1,
});
```

| Column | Range | Below 1 | Above 1 |
|---|---|---|---|
| `size` | 0 to 100 | fewer participants | more participants |
| `ae_factor` | 0 to 10 | the site writes down that share of its adverse events | that many times as many events |
| `pd_factor` | 0 to 10 | the site writes down that share of its deviations | that many times as many of the deviations drawn month by month |
| `lab_factor` | 0 to 100 | fewer results of grade 3 or higher | more of them (up to all) |
| `lag_factor` | 0 to 10 | forms entered sooner | forms entered later |

- `pd_last_day` (1 to 36500) is the last study day on which `pd_factor` holds;
  day 1 is the first day of the study. Without it the factor holds throughout.
- Above 1, `pd_factor` leaves deviations on eligibility and stratification as
  they are. Below 1 it covers all of them.
- An event a site does not write down still happened. It stays in the run's
  tables with no entry date: `ds_table(run, "raw_ae")` has it with an empty
  `entered_dt`. Its medications are kept in `raw_conmeds` the same way, and it
  has no data entry form. No snapshot shows any of them, since a snapshot is what
  was entered. A death and the event that caused
  it are always written down.
- `site_profile` says how each site was made. It belongs to the run, not to the
  study: `ds_table()` reads it and no snapshot has it.
- A trait at one site changes no row at any other, except `size`. A size moves
  participants: into a site that grows, out of one that shrinks, and never
  between two others. Everyone who does not move keeps every row. Someone who
  moves keeps the subject number and is a new person at the new site, with other
  draws. The total stays `n_participants`.
  What is counted over people follows: the visits waiting for review at a site
  that lost some (Raw_SDRWORKLOAD), and the study's first enrollment.
- `size` sets an expected share, so the number at a site still varies by chance:
  of 12 sites, one of size 3.5 expects 3.5 / 14.5 of the participants.
- `lag_factor` does not touch serious adverse events, which have their own days
  from onset to entry. A high factor (from about 3) can have a site still
  entering data after database lock, when Raw_STUDY already says Closed. A high
  `entry_lag_mean` does the same.

### Sites that stand out, picked for you

`outliers = "few"` makes one site in ten stand out and `"many"` three in ten,
rounded up; `"none"` is the default. It is a short way to fill `site_traits`.

```r
run <- ds_run(list(n_sites = 20, outliers = "many"))
subset(ds_table(run, "site_profile"), made_to_differ)
```

```js
await runStudy(db, engine, { params: { n_sites: 20, outliers: "many" }, seed: 1 });
```

- Each site picked gets one trait, in turn from a random one on: 20 to 40% of its
  adverse events written down, 3 to 4.5 times the deviations, 2.5 to 4 times the
  days to data entry, 2.5 to 3.5 times the adverse events, 5 to 9 times the
  high-grade labs, or 5 to 25% of its deviations written down.
- The sites of `few` are among those of `many`, with the same trait and size.
- A row of your own in `site_traits` wins: that site is not picked, even if the
  row leaves everything as usual.
- `site_profile` has what each site got.
- A study file holds the setting, not the sites it picks. `ds_write_config()`
  and `configOf()` write it so, and the same seed picks the same sites again.
- A trait shows only as far as the study has events to count: with few
  participants a site, a metric may miss a site picked, or flag another.

### Events before first dose

`ae_screen_rate` is the expected number of adverse events per screened
participant per 30 days from screening to first dose, or to the day before a
screen failure leaves. They are mostly mild, about one in ten is serious, and
none is related to study drug. They are drawn apart from the reason for a screen
failure: a participant who fails screening for an 'Adverse event' (`sfreas`) need
not have one on record.

### High-grade labs

`lab_high_grade_rate` is the share of results of grade 3 or higher, one in five
of them grade 4, among tests that have a grade and a result of their own.
`lab_factor` multiplies it at one site.

- Neutrophils and lymphocytes follow leukocytes in value, but their own grade
  never passes 1.
- Grades 1 and 2 keep their shares up to a rate of 0.965 (times `lab_factor`).
  Above that there is less room for them.

### A liver signal

`liver_rate` is the share of dosed participants with a liver course:

- ALT and AST rise to 4 to 24 (ALT) times the upper limit of normal, some weeks
  after first dose, and total bilirubin follows a week or two later.
- Most fall back to normal within two months; about one in seven does not.
- About a third show the levels of Hy's law at a visit: ALT or AST 3 times the
  limit and bilirubin 2 times. Alkaline phosphatase is not raised.
- Each has one adverse event related to study drug, if still on study when ALT
  passes 3 times its limit; its grade follows the peak, and it is serious at
  Hy's law levels.
- A result the course has raised is graded by multiples of the upper limit, as
  the event is: ALT and AST grade 2, 3 and 4 from 3, 5 and 20 times, bilirubin
  from 1.5, 3 and 10. Every other result keeps the usual scale, by its distance
  from the normal range, on which 2 times the limit of ALT is already grade 4.
- A test of your own that `lab_tests` works out from one of the three (`lb_from`)
  follows the course too.
- The run-only table `liver_course` says who has one, with days and peaks.
- The course is made for simulation, not taken from a source. It does not depend
  on the arm, unless `arm_effects` says so, or change whether a participant
  stays on treatment.

It needs the three tests under the names of `lab_tests`. When no visit a week or
more after first dose draws one of them, as in a protocol that lists no bilirubin,
`run$notes` says so and the run does the rest.

```r
run <- ds_run(list(ae_screen_rate = 2, lab_high_grade_rate = 0.014, liver_rate = 0.08))
```

```js
const run = await runStudy(db, engine, {
  params: { ae_screen_rate: 2, lab_high_grade_rate: 0.014, liver_rate: 0.08 }, seed: 1,
});
```

### In a study file

All of these stand under `conduct` in a study file (see "One file for a study"
below). So they stay when a `protocol` in the call takes the place of the file's
own.

```yaml
conduct:
  ae_screen_rate: 2
  lab_high_grade_rate: 0.014
  liver_rate: 0.08
  site_traits:
    - {trait_site: 1, size: 3.5}
    - {trait_site: 2, ae_factor: 0.3}
```

## One file for a study

A whole study fits in one YAML or JSON file, study.yaml: its id, its seed, what
the protocol says, how the trial is assumed to go, and the errors planted on
purpose. Other packages read their own parts of the same file. Its format is
named `study.portfolio/study/1`.

```yaml
format: study.portfolio/study/1
id: demo-1                    # the study id in every table
origin: simulated
seed: 301

protocol:                     # what the protocol says
  file: demo-1.protocol.json  # a protocol file beside this one, if there is one
  arms:
    - {arm_name: Placebo, arm_weight: 1}
    - {arm_name: Drug, arm_weight: 2}
conduct:                      # how the trial is assumed to go
  n_sites: 40
  screen_fail_rate: 0.2
findings:                     # errors planted on purpose
  ie_violation_rate: 0.1
```

```r
run <- ds_run(config = "study.yaml")                     # with the file
run <- ds_run(list(n_sites = 40), seed = 301)            # without one
ds_write_config(ds_run(list(study_id = "demo-2")), "demo-2.yaml")
ds_settings("study.yaml")                                # every setting, and where it comes from
```

```js
const run = await runStudy(db, engine, { config });      // the file, already parsed
const file = configOf(run);                              // an object to save as JSON or YAML
const list = settingsOf(config, engine);                 // every setting, and where it comes from
```

- The names under the three parts are the parameters and reference tables above.
  `ds_params()` and `ds_params(tables = TRUE)` say which part each belongs to, as
  its `group`. A name in the wrong part, a name sim.data does not know, or a
  wrong value stops with one sentence.
- `ds_settings()` and `settingsOf()` give one row for each setting and each table:
  its label and unit, the value a run is given, where it comes from, what the
  protocol says (`planned`), and whether the file changes it (`departs`): from the
  `protocol`, or, where nothing is planned, from what the study would have without
  that line (`default`). What a run adds by itself is not in it, such as the sites
  that `outliers` picks.
- What wins, from first to last: `params`, `reference` and `seed` in the call; the
  settings and tables of the file; the protocol file it names; the defaults.
- A `protocol` in the call stands in for the file's whole protocol part: the
  protocol file it names, and every setting and table there. The file's `id`,
  `seed`, `conduct` and `findings` stay, and `run$notes` says so. It also says
  when the file still sets how many are screened or how long the study runs.
- `scores` and `arm_effects` stand under `conduct`, `visit_ecgs` and
  `visit_scores` under `protocol`. An effect names an arm. So a file with
  `arm_effects` does not go with a protocol in the call that has other arms: the
  run stops with a sentence that names the arm it does not find.
- `format`, `id`, `origin` and a `seed` must be there. The seed is a whole number
  or a text. A study whose `origin` is `public` uses real public data, so sim.data
  has nothing to make and says so.
- The parts `study`, `build` and `source` belong to other tools. sim.data passes
  over them. `ds_read_document("study.yaml")` gives the whole file as a list, with
  those parts, and checks nothing in it: also a study of public data, a protocol
  file or a workflow file (`what`). A file that is not there or cannot be read stops
  with an error of the class `sim_data_unread`, here and in `ds_config()`,
  `ds_protocol()`, `ds_settings()` and `ds_run()`, and in `ds_write_config()` for
  the file it would write over.
- The protocol file's path starts from the study file's folder and stays inside
  it. The browser engine opens no files: put the parsed protocol itself in
  `protocol.file`.
- `ds_write_config()` writes every setting and table in full. Running the file
  gives the same study, row for row. It keeps the parts of other tools when it
  writes over a file. In a new file, add `study` (with a `title`) and `build`
  before other tools read it.
- A study file is someone else's text: it runs no code. It may be 1 MB as YAML or
  10 MB as JSON, with at most 100 levels, a million values and ten million
  characters. A YAML file may hold 40,000 of the marks `:`, `,`, `[`, `{` and `-`
  (with a space after it). Save a larger one as JSON. A file near these limits
  can take up to half a minute to read or to write over.
- A YAML file is plain YAML: no anchors, aliases, tags or merge keys, no name that
  is a list or null, and one document. A whole number does not start with a zero
  (`012`): readers do not read it alike. A file with one of these is refused, with a
  sentence that says on which line. In quotes, they are only text. By the
  rules of YAML 1.2, `yes` and `no` are texts too. A few invisible characters that
  readers do not agree on are refused as well.
- The browser engine takes the file already read by your own YAML or JSON reader,
  so it cannot see how the file was written.

## The same rows later

- The same settings and seed give the same rows, in the same version of sim.data.
- A new version may change rows. NEWS says which tables, and why.
- A study with a protocol can also change when sim.data learns to read more of
  the protocol, such as a kind of assessment it leaves out today. That is an
  improvement, not a fault.
- To freeze a protocol study against that, keep what the protocol was read into,
  not only the protocol. Write the study with `ds_write_config()`:

  ```r
  p <- ds_protocol("my-study.protocol.json")
  run <- ds_run(list(study_id = "my-study-1"), protocol = p)
  ds_write_config(run, "my-study-1.yaml")
  ```

  Give a `study_id` first. A protocol's own is often in capitals, and a study file
  takes lower-case letters, digits and hyphens only. Another id changes nothing
  but the id itself, wherever a table holds it.
- `saveRDS()` on `ds_protocol()`'s result, handed to `ds_run(protocol = )` later,
  does the same.
- To keep the rows themselves whatever happens, save the tables.

## Raw domains

Row counts are from the example above (seed 1, 100 participants screened, 10
sites) in the snapshot at 2024-12-31. "Made by" is the leaf workflow that
appends the rows and the event workflow that calls it.

| Table | Made by | Rows |
|---|---|---|
| Raw_STUDY | `raw_study`, from `study` | 1 |
| Raw_SITE | `raw_site`, from `site` | 10 |
| Raw_BURDEN | `raw_burden`, from `site` | 9 |
| Raw_SDRWORKLOAD | `raw_sdrworkload`, from `site` | 9 |
| Raw_SUBJ | `raw_subj`, from `participant_record` | 100 |
| Raw_ENROLL | `raw_enroll`, from `enrollment` | 100 |
| Raw_Randomization | `raw_randomization`, from `enrollment` | 68 |
| Raw_IE | `raw_ie`, from `screening` | 2000 |
| Raw_Baseline | `raw_baseline`, from `screening` | 100 |
| Raw_VISIT | `raw_visit`, from `visit` | 538 |
| Raw_VS | `raw_vs`, from `visit` | 537 |
| Raw_LB | `raw_lb`, from `lab_panel` | 16140 |
| Raw_PK | `raw_pk`, from `visit` | 448 |
| Raw_OverallResponse | `raw_overallresponse`, from `visit` | 189 |
| Raw_EG | `raw_eg`, from `visit` | only with ECGs |
| Raw_QS | `raw_qs`, from `visit` | only with scores |
| Raw_AE | `raw_ae`, from `adverse_event` | 204 |
| Raw_ConMeds | `raw_conmeds`, from `conmed` | 122 |
| Raw_PD | `raw_pd`, from `deviations` | 113 |
| Raw_AntiCancer | `raw_anticancer`, from `anticancer` | 7 |
| Raw_SDRGCOMP | `raw_sdrgcomp`, from `treatment_end` | 64 |
| Raw_STUDCOMP | `raw_studcomp`, from `study_end` | 67 |
| Raw_Consents | `raw_consents`, from `study_end` | 5 |
| Raw_Death | `raw_death`, from `death` | 1 |
| Raw_DATAENT | `raw_dataent`, from `data_entry` | 2707 |
| Raw_DATACHG | `raw_datachg`, from `data_entry` | 11235 |
| Raw_QUERY | `raw_query`, from `data_query` | 787 |

- Deaths are the share `death_rate` (default 5%) of enrolled participants'
  fates. A participant whose death would come after the study end is still
  on study then and is closed out alive, so fewer deaths are recorded than
  the share suggests; this study has one.
- Raw_AE grades run from 1 to 4; a grade 4 event is always serious, and a
  lower grade is serious less often (grade 3 30%, grade 2 10%, grade 1 3%).
  A death whose cause is an adverse event also has its fatal adverse event:
  grade 5, serious, ending on the day of death, outcome Fatal; a snapshot
  dated before the death shows it as an ongoing grade 4 event. A serious
  event is entered 0 or 1 days after onset at most sites; four sites in ten
  (drawn once per site) enter some late, 2 to 5 days after onset, each with
  its own chance from 0.2 to 0.7, so about 15 to 20% of serious events are
  late (`drv_sae_late_flag` Y) and most sites have none.
- Raw_AE also has the event as the site reported it, `aeterm`, beside the
  coded term `mdrpt_nsv`: 'joint pain' or 'athralgia' for Arthralgia. The
  wordings come from the reference table `ae_reported_terms`, six per term,
  the coded term itself among them. The other five were written for sim.data,
  without a coding dictionary or any real record. The coded term is the true event,
  and every wording belongs to one coded term, so the coding can be checked.
- Two columns say when a participant finished: `study_end_dt` in Raw_STUDCOMP,
  the last day on study, and `treatment_end_dt` in Raw_SDRGCOMP, the last day
  of treatment. A snapshot has the row, and so the date, once the participant
  has finished and the record is entered; until then there is none, so neither
  date is ever after the snapshot date. By the end of the data every enrolled
  participant has one row in Raw_STUDCOMP, and every dosed participant one in
  Raw_SDRGCOMP, deaths included. An enrolled participant who was never dosed
  has no row in Raw_SDRGCOMP.
- The medications given for one adverse event are different ones, one or two
  of them. Repeats within one event are there on purpose, and two settings of
  `ds_run()` say how many:
  - `conmed_repeat_prob` (default 0.1) is the chance that the first medication
    of a treated event is given a second time, starting 1 to 7 days after the
    first course ends. Its `event_id` ends in `/repeat:1`. There is no second
    course when no time on study is left for it, so a little fewer are given
    again: 96 of every 100 drawn, in studies at the default settings.
  - `conmed_dup_rate` (default 0) is the share of records entered twice, to
    try out a check for duplicates. The copy equals its original in every
    column but `event_id`, which ends in `/dup:1`, and `entered_dt`, 0 to 14
    days later.
- The tests check the 24 raw tables that the 'gsm' mapping workflows read
  against a kept list of the columns and types they read
  (`tests/testthat/fixtures/gsm_raw_columns.csv`, taken from the mapping
  specifications of gsm.mapping's dev branch, 1.3.0.9000 at commit
  60ed676, Raw_VS included). No mapping reads Raw_ConMeds. gsm.mapping is
  not on CRAN, so the package does not use it and CI does not install it.
  `tools/gsm-mapping-check.R` is a local check for a machine that has
  gsm.mapping. With 1.3.0.9000, from its dev branch, it compares the kept list
  with it and runs all its mapping workflows on full snapshots of the default study with seeds 1 and
  2 and on a mid-study snapshot of a larger study. Of the 27 mappings, 26
  run there; the Consents mapping needs `gsm.endpoints`, and is reported as
  skipped when that is not installed. Mapped_SUBJ holds enrolled
  participants only, so the screening forms of a screen failure come out of
  the Mapped_DATAENT, Mapped_DATACHG and Mapped_QUERY mappings without a
  subjid; the check allows that and nothing else. The dev branch's Death
  mapping counts a progression only for the response 'Progressive Disease'
  and a death in Raw_STUDCOMP only for 'DEATH'; gsm.datasim and sim.data
  write 'PD' and 'Death', so there Mapped_Death holds the deaths of
  Raw_Death only, and the check expects that. With that version, 1.1.6 or
  1.4.0 it also gives the tables of `ds_snapshot(names = "gsm")` straight to
  the mapping workflows. There Mapped_Death holds the deaths only with 1.1.6
  too, as `rs_dt` is text; made a date, 1.1.6 finds the progressions, and the
  check expects both. With the folder of a study.builder checkout it also
  runs study.builder's own layers on them. It stops with any other version.
- The raw tables follow the schema of the raw tables gsm.datasim writes (its
  dev branch, 2.2.0.9000 at commit 284398e): every table, column name, order
  and type, coded value set, date format and key.
  `tests/testthat/fixtures/gsm_datasim_schema.json` holds those schema facts
  (no data rows), made by the local tool `tools/gsm-schema-build.R` from an
  installed gsm.datasim, over its default study with seeds 1 to 20, so a
  coded value set is the union over twenty studies. Keys and free-text
  columns are named lists in that tool. `tools/gsm-schema-check.R` compares
  sim.data's default study over the same seeds (each with a snapshot during
  enrollment, one mid-study and a final one) with it and prints every
  difference;
  `tests/testthat/test-gsm-schema.R` does the same from the fixture alone (it
  takes about a minute), and fails on any difference that is not in
  `tests/testthat/fixtures/gsm_schema_known_differences.txt`. Nine known
  differences remain. Eight are coded value sets: `foldername` in
  Raw_OverallResponse and in Raw_PK, `compreas` in Raw_STUDCOMP, and five
  derived Raw_SUBJ columns (`drv_ae_medra_coded_terms`, `drv_drg_completion`,
  `drv_premature_death_status`, `drv_premature_discontinuation_reason`,
  `drv_study_disposition`). The ninth is Raw_STUDCOMP `compyn`, which is
  never blank here and sometimes is there.
  Beyond numbers, dates and keys (checked by type, format and reference), the
  values of these text columns are not compared, only their names, order and
  types: Raw_AE `mdrpt_nsv` and `mdrsoc_nsv`, Raw_DATACHG `field`, Raw_ENROLL
  `subjectid`, Raw_IE `ietest`, Raw_LB `lbtstnam`, Raw_SITE `pi_first_name`,
  `pi_last_name`, `city` and `state`, Raw_SUBJ `rbqm_flags`, and Raw_STUDY
  `nickname`, `protocol_title`, `status`, `therapeutic_area`,
  `protocol_indication`, `phase` and `product`.
  Raw_ConMeds is a sim.data table the reference does not make (as are Raw_EG
  and Raw_QS, in a study that has them), and four columns
  are sim.data's own: Raw_AE `aeterm`, Raw_Randomization `arm`,
  Raw_SDRGCOMP `treatment_end_dt` and Raw_STUDCOMP `study_end_dt`. The check lists
  them apart, and fails on any other extra table or column.

## Not in 0.10.0

- A protocol's planned age and eligibility criteria: ages and criteria are the same
  in every study.
- Analysis results, such as a table of outcomes by arm: sim.data makes raw data.
- Lab result modeling beyond simple draws (each result is one draw with a
  grade share, and the related results of a sample follow it; no trends, and
  no drug effect but the liver course and `arm_effects` above).
- Sites made to differ in screen failures, early departures or opening day.
- Injected runs of identical vital signs.
- Dates in place of text: Raw_OverallResponse `rs_dt`, Raw_VISIT `visit_dt` and
  Raw_PK `pkdat` are text, as gsm.datasim writes them, also with gsm's names.
- Data entry rows for records made outside a visit: Raw_DATAENT holds the
  forms of every visit (screening forms included) and of adverse events;
  enrollment, randomization, deviations, medications, new anticancer
  therapy, consent withdrawal, death and the end-of-study records of a
  participant with no closing visit have no entry row.
- Prior therapy: Raw_AntiCancer holds only new therapy started after first dose.
- Follow-up as its own phase: a participant who finishes treatment has the
  Follow-up visit two visit gaps after End of Treatment and leaves the study
  on the last day on study; there are no further follow-up contacts.
- Treatment that stops on progression: once a response visit records
  progressive disease, every later response is progressive disease, but
  treatment and visits go on as planned. Each participant's fate and last
  day are drawn once, before any visit, and every domain conforms to them;
  ending treatment at progression means drawing the response before the
  fate, a change to how every domain is driven that 0.10.0 does not make.
- Lab and response values that hang together over time: each value is drawn on its
  own at each visit, kept within plausible limits. Only the results of a liver
  course follow each other, and only `arm_effects` moves the mean of a lab test over
  time.
- A TypeScript engine (planned for a later release). The browser engine in 0.10.0 is
  JavaScript on DuckDB-Wasm.

## Differences from gsm.datasim

- One timeline with snapshots as views, instead of regenerating the data for each snapshot.
- Adverse event terms come from a reference table.
- Subject ids are sequential (`S0001`, `S0002`, ...).
- Deaths are the share `death_rate` (default 5%) of participant fates, drawn once per participant; a participant whose death would fall after the study end is still on study then, and is closed out alive.
- A third of the participants who leave early leave before their first dose:
  they end within four weeks of enrollment, with no visits.
- Participants still on study when the study ends get end-of-treatment and
  end-of-study records dated the study's last day, with the reason 'Study
  Terminated by Sponsor': the study closes at its planned end, and they did
  not finish their course. This is on purpose. In a study shorter than the
  treatment course (seven visit gaps after first dose, plus enrollment) most
  participants end this way and every site shows a high discontinuation
  rate; make `months` at least `enroll_months` plus about seven months for
  default rates.
- A participant who finishes treatment has an End of Treatment visit on the
  day treatment ends; one who stops treatment early but stays on study has it
  on the last day on study.
- Raw_BURDEN has gsm.datasim's two columns (`edc_site_id`, the site's `pi_number`, and the integer `active_protocol_count`): one count per site, on file from the day the site is activated, drawn once from a right-skewed spread (1 plus a negative binomial count, size 1.5 and mean 2.5, cut at 20, from the reference table `protocol_counts`). A share `burden_missing_rate` (default 8%) of sites has no row, as in gsm.datasim. gsm.datasim carries each count from snapshot to snapshot and moves one in ten by one up or down at each; sim.data keeps a site's count for the whole study.
- Raw_SDRWORKLOAD has gsm.datasim's six columns in its order (`study_id`, `site_id`, the site's `pi_number`, the integer `pending_sdr_visit_count`, `upcoming_imv_flag` Yes or No, `next_imv_start_date`, set only when the flag is Yes, and `as_of_date`): one row per site, on file from the day the site is activated, worked out by the snapshot for its date. Each site has an interim monitoring visit (IMV) plan drawn once: the first visit 4 weeks to one interval after activation, then one every 8 to 20 weeks up to the study end (the internal columns `imv_first_dt`, `imv_gap_days` and `imv_last_dt`, in `ds_table()` but not in snapshots). The visits pending source data review are the site's Raw_VISIT records entered by the snapshot date and not before its last IMV; the flag is Yes when the next IMV falls on or before the study end and within six weeks (41 days) of the snapshot date. A share `sdr_missing_rate` (default 8%) of sites has no row, as in gsm.datasim. gsm.datasim draws the counts and the flag apart from any visit (a fresh flag at each snapshot) and sets its first eight sites to the gsm threshold boundaries (counts 15, 16, 20 and 21, with and without an upcoming IMV); sim.data does neither, so its counts follow the visits and IMVs of its own timeline and a site's flag follows its plan.
- Raw_SITE `site_status` and Raw_STUDY `status` follow the snapshot date:
  Active until the site closes or the database locks, then Closed. A share
  `site_status_missing_rate` (default 8%) of sites has no status on file,
  drawn once per site: their `site_status` is blank ('') in every snapshot,
  as gsm.datasim writes for some sites. gsm.datasim draws each site's
  status (Active, blank or Closed) apart from any date.
- Deviations that cite an eligibility criterion come only from the criteria
  the participant failed; the general deviation slots draw other terms.
- End dates and ongoing flags are derived from the snapshot date.
- Dates are real: each row falls inside the participant's own time on study, and nothing after enrollment exists for screen failures.
- Raw_ENROLL keeps screen failures, and Raw_SUBJ matches it.
- Visits are dated from each participant's own screening and first-dose dates, not one shared chain of dates per batch.
- Every screened participant has the Screening visit (vital signs, labs and the screening forms); only dosed participants get later visits (in a visit plan by study day, everyone screened has the visits planned before day 1), and a visit is kept only if its planned day is on or before the participant's end.
- Raw_LB has 30 tests written fresh, in gsm.datasim's two batteries (CHEMISTRY PANEL and HEMATOLOGY&DIFFERENTIAL PANEL), drawn at every visit including follow-up. Each has a numeric result (`rptresn`) and a toxicity grade that follow the test's own normal range and plausible limits; the unit and normal range are kept as internal columns (`lbresu`, `lbnrlo`, `lbnrhi`, in `ds_table()` but not in snapshots). A test with no toxicity grading scale (total protein, blood urea nitrogen, chloride, lactate dehydrogenase, hematocrit, erythrocytes, mean corpuscular volume) has a blank grade (''), as about half of gsm.datasim's results do. gsm.datasim draws its grades, blank included, apart from any result and test. Hematocrit and erythrocytes follow hemoglobin, and neutrophils and lymphocytes follow (and never add up to more than) leukocytes.
- Raw_VISIT has gsm.datasim's columns in its order (studyid, visit_dt, foldername, instancename, subjid, invid), with `visit_dt` as text YYYY-MM-DD, as gsm.datasim writes it. Its rows keep the one timeline described above (each participant's own dates, later visits only for dosed participants, none after the participant's end).
- Raw_OverallResponse has gsm.datasim's columns in its order (studyid, foldername, ovrlresp, subjid, rs_dt), with `rs_dt` as text YYYY-MM-DD, as gsm.datasim writes it. It has one row per response visit, dated the visit's day, with a different response mix, and progression is final; gsm.datasim draws each response and its visit date apart from the others. `foldername` is the response visit (VISIT 3, VISIT 5, End of Treatment); gsm.datasim writes 'final response' in every row, so this value set is a known difference.
- Raw_PK has gsm.datasim's columns in its order and its cycle 1 schedule: three samples on Cycle 1 Day 1 and one each on Days 2, 4, 8 and 15, filed under VISIT 1, each dated its own day (`pkdat` as text YYYY-MM-DD, as gsm.datasim writes it) and taken only while the participant is on study. gsm.datasim files each sample under a visit and date drawn at random from the participant's visits, so its `foldername` holds all eight visits (Screening and Follow-up included) while sim.data's holds VISIT 1 only; this value set is a known difference. The nominal time of a sample (Pre-dose, 1 Hour Post-dose, ...) is the internal column `pk_time`, in `ds_table()` but not in snapshots.
- Raw_Randomization has gsm.datasim's columns in its order, with status 'Active' as gsm.datasim writes it; there is one record per enrolled participant, dated the day of enrollment (gsm.datasim dates every record the study's start date). The last column, `arm`, is the treatment arm (Arm A or Arm B, half each, unless you give other `arms`): sim.data's own extra column, which gsm.datasim's table does not have.
- Raw_SDRGCOMP has gsm.datasim's columns in its order (studyid, subjid, sdrgyn, phase, mincreated_dts), with one record per dosed participant once treatment has ended. `phase` is a Date, as gsm.datasim writes it: here the day treatment ended (gsm.datasim writes there the start date of the snapshot that first holds the record). The last column, `treatment_end_dt`, is the same day under a clear name, the last day of treatment: sim.data's own extra column, which gsm.datasim's table does not have. The reason treatment ended early is the internal column `sdrgreas`, in `ds_table()` but not in snapshots.
- Raw_STUDCOMP has gsm.datasim's columns in its order (studyid, compyn, compreas, mincreated_dts, subjid, invid), with one record per enrolled participant whose time on study has ended, dated by the participant's own last day; gsm.datasim samples participants from Raw_SUBJ apart from any record. The reason follows the participant's fate: Death, Withdrew Consent, Lost to Follow-Up, or 'Study Terminated by Sponsor' for a participant still on study at the study's end (see above); gsm.datasim draws Lost to Follow-Up, Death, Withdrew Consent or Physician Decision. The last column, `study_end_dt`, is the last day on study: sim.data's own extra column, which gsm.datasim's table does not have.
- Raw_VS has gsm.datasim's columns in its order (project, vs_dt, vsperf_std, weight, height, sysbp, diabp, pulse, temp, resp, bsaentry, subjid, foldername), with one row per visit on the one timeline. Each measure is a level of the participant's own plus a small change at each visit, systolic and diastolic pressure go together, and the pulse goes with the participant's own heart rate in Raw_EG. Height is one value per participant. Weight goes with height, and after first dose it moves slowly in a direction of the participant's own. Body surface area is computed.
- Raw_DATAENT also holds visit forms, each entered the day its table is. It has gsm.datasim's columns in its order (studyid, data_entry_lag, visit_date, form, subjectname, visnam); `form` carries the same codes from `form_codes` as Raw_DATACHG (form1 to form8), and the form itself (AE, DM, ... VS) is the internal column `form_domain`, in `ds_table()` but not in snapshots. gsm.datasim writes the eight placeholder forms for every visit of a sample of participants.
- Raw_SUBJ time on treatment runs from first dose to the end of treatment date in Raw_SDRGCOMP; age (18 to 85, mean about 62) and race (by the site's country) fit an oncology study.
- Raw_SUBJ's `drv_study_disposition` is 'Screen Failure' once Raw_ENROLL says the participant was not enrolled, and 'In Screening' while no decision is in.
- Records of one death arrive on their own days, as at a real site: the fatal adverse event can be entered before the death record. Until the death record is in, `drv_ae_death_dt` is filled while `drv_death_dt` is blank and `drv_study_disposition` can still be 'Ongoing'.
- Raw_SUBJ's derived columns (`drv_study_disposition`, the nonstarter, treatment discontinuation and premature death columns, last contact, exposure days, `rbqm_flags`) are worked out by the snapshot from the records in it, so they agree with Raw_STUDCOMP, Raw_SDRGCOMP, Raw_Consents, Raw_Death and Raw_AE of the same date; gsm.datasim draws most of them from the subject id. Treatment ends only at the end of treatment record, so the discontinuation reason is one of the reasons sim.data has (withdrawal, lost to follow-up, a death from an adverse event or progressive disease); a nonstarter is confirmed by the site (40% of them) with the end of study record; a kit is assigned to everyone dosed and to half of the nonstarters.
- Raw_AE has gsm.datasim's columns in its order. Outcome (`aeout`), death (`aesdth`), relatedness in words (`aereldrv`) and the late flag of a serious event (`drv_sae_late_flag`) follow each event: Fatal only for the fatal adverse event of a death, Recovering/Resolving or Not Recovered/Not Resolved while the event is ongoing, Recovered/Resolved (sometimes with sequelae) once it ends, Not Recovered/Not Resolved when the participant died with it ongoing; `aereldrv` says what `aerel` says; a serious event is late when entered more than one day after onset. gsm.datasim draws relatedness and outcome apart from each other and from the dates. An ongoing event has `aeongo` Y and, as in gsm.datasim, an end date: the last day it was observed (the snapshot date, or the participant's last day if earlier). The day it really ended is the internal column `ended_dt` (in `ds_table()`, not in snapshots). The last column, `aeterm`, is the event in the site's own words: sim.data's own extra column, which gsm.datasim's table does not have.
- Raw_ConMeds draws the medications of an adverse event from the two listed for its term, each at most once apart from a repeat course and the copies described above, and a snapshot blanks end dates after its date.
- Raw_DATACHG has gsm.datasim's columns in its order (studyid, n_changes, visit_date, form, field, subjectname, visnam), with one row per field of each entered form; its changes stop at the study end, and a snapshot counts only the changes made by its date. gsm.datasim writes 32 fields in eight placeholder forms (form1 to form8) for every visit of a sample of participants. `form` carries gsm.datasim's codes from the reference table `form_codes`: the ten forms share the eight codes, and two forms share one only when no visit collects both (EX and DS, PK and RS). The form itself (AE, DM, ... VS) is the internal column `form_domain`, in `ds_table()` but not in snapshots.
- Raw_QUERY has one row per query, with re-queries up to three per form; status and age are worked out from the open, answer and close dates as of the snapshot (the answer and close dates, the form and the query count are internal columns, in `ds_table()` but not in snapshots). gsm.datasim draws status and age apart from any dates.
- An adverse event form (in Raw_DATAENT, Raw_DATACHG and Raw_QUERY) is filed under the participant's latest visit on or before the event's onset.
- Raw_IE has one row per criterion for every screened participant, and the results follow the enrollment decision. The 20 criteria carry gsm.datasim's codes, incl1 to incl10 and excl1 to excl10, each with its own wording; gsm.datasim draws a code at random for each row, with the code as its wording.
- Raw_ENROLL has gsm.datasim's columns in its order and its screen failure reasons (`sfreas`), drawn once per participant: half of the screen failures fail an eligibility criterion (blank `sfreas`, the failed criterion in Raw_IE), the rest have one of gsm.datasim's six reasons and meet every criterion in Raw_IE. gsm.datasim buckets the reason from the subject id, apart from its Raw_IE rows.
- Raw_Baseline has one row per screened participant, dated after the participant's own screening.
- Raw_PD belongs to enrolled participants only, with a real term from a reference table; some deviations come from a criterion the participant did not meet, and some (0.4 × `pd_rate` of enrolled participants, 0.1 at the default) are a Stratification error dated the randomization day. gsm.datasim relabels every fifth Study Procedures deviation, dated at random, as a Stratification error. `description` is 'Inclusion/Exclusion description' for every deviation, gsm.datasim's one value; the deviation's own term is the internal column `deviation_term`, in `ds_table()` but not in snapshots.
- Randomization, end of treatment, end of study, consent withdrawal, death and new anticancer therapy follow each participant's own fate and dates.

## Adding a domain

1. Add a leaf workflow, `inst/workflows/leaf/raw_<x>.yaml`, that declares its table and appends rows with one SQL statement.
2. Add an event workflow if it needs one, and one `Call` step to the parent workflow (for example `participant_record`).
3. Run `ds_workflows()`: it checks every workflow and names any mismatch.

The full guide, with a worked example, is
[`inst/workflows/README.md`](inst/workflows/README.md).

## The browser engine and the parity check

The Demo page runs the same SQL in `site/engine/sim.data-engine.mjs`, a small
JavaScript engine over DuckDB-Wasm. `tools/parity/` checks that it makes
exactly the rows the R package makes: it runs a set of studies in both engines, with
and without a protocol, and compares every table, the snapshots (with their row order) and the order of
every statement, then runs a small set of test workflows that skip steps by
`when` and stop with errors, and checks that both engines accept or reject the
same parameters, seeds and reference rows alike. Both engines run with the same DuckDB
settings as the Demo page (no extensions, no file or network access, settings
locked). The check
runs on your machine only (`npm install --prefix tools/parity`, then
`Rscript tools/build-site-data.R` and `node tools/parity/parity.mjs`); CI does
not run it. See `tools/parity/README.md`.

`node tools/check-protocol.mjs` checks that the protocol reader in
`site/engine/protocol.mjs` gives the same settings as `ds_protocol()`: from kept
settings for the made-up protocols of the tests, or, given your own protocol
files or a folder of them, by running both readers. `node tools/check-config.mjs`
does the same for study files.

CI does check that `site/data/engine.json` and `site/data/graph.json` match
the workflow files: it rebuilds them with
`Rscript tools/build-site-data.R --no-prebuilt` and fails on any difference.

The Demo page's DuckDB never reads a file or a URL: before any workflow SQL it
turns off extension auto-install and auto-load and DuckDB's external access,
then locks the settings. See `hosts.md` for every outside host the project
uses.

## License

Apache License 2.0 (`Apache License (== 2.0)` in `DESCRIPTION`). See
`LICENSE.md`, and `NOTICE` for what follows gsm.datasim, where the kept column
list comes from, and the vendored files the site serves.
sim.data is not affiliated with or endorsed by anyone.
