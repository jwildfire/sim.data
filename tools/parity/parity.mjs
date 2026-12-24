// Parity check: the JavaScript engine (site/engine/sim.data-engine.mjs on
// DuckDB-Wasm in Node) and the R engine (the sim.data package on DuckDB in R)
// must make the same rows, and stop with the same errors.
//
// For each study case below it runs the study in both engines and compares,
// by row count and digest:
//   - every declared table, every reference table, params and event_log,
//     with all their columns, and the column names and types of each;
//   - the snapshot tables (as ds_snapshot() returns them) at a few dates,
//     including the order of their rows, and for a case marked gsm the same
//     with names "gsm";
//   - the notes of a study with a protocol;
//   - for a study read from a study file, the same study written by
//     configOf() and read again by both engines: it must have the same rows;
//   - the step trace (every statement each engine ran, its text and rows).
// The fixture cases run the small workflow set in tools/parity/fixture,
// which takes the engine's `when` and error paths, and a set of parameter
// and seed values each engine must accept or reject alike. A case that stops
// with an error must stop in both engines, with the same message, and the
// cases marked error must stop.
//
// The digest is computed by the same SQL text in both engines: each value
// cast to text and written with its length in front (NULL as a bare NULL),
// the values of a row joined, md5 of that, then md5 of all row hashes in
// sorted order (so row order inside a table does not matter but every value
// and every duplicate does). For snapshot tables a second digest takes the
// row hashes in the order the rows were returned.
//
// Prints one line per table and exits 1 on any difference.
// Run from the repository root:  node tools/parity/parity.mjs
// See tools/parity/README.md.

import { createRequire } from "node:module";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const repo = path.resolve(here, "..", "..");
const require = createRequire(path.join(here, "package.json"));

const { configOf, runStudy, snapshot, snapshotColumns, snapshotSql, tableNames } = await import(
  path.join(repo, "site", "engine", "sim.data-engine.mjs")
);
const { wrapConnection } = await import(path.join(repo, "site", "engine", "duckdb-db.mjs"));

// A row for the reference table lab_tests.
const lab = (lab_name, more = {}) => ({
  lb_test_n: 1, lab_panel: "PANEL", lab_name, lb_unit: "U/L", lb_lo: 7, lb_hi: 56, lb_side: "H", lb_dec: 0,
  lb_min: 1, lb_max: 2000, lb_graded: true, ...more,
});

// A visit plan with one form and no samples at each of its visits.
const byDay = (visit_plan) => ({
  visit_plan,
  visit_forms: [...new Set(visit_plan.map((v) => v.visit_name || "A"))]
    .flatMap((form_visit) => ["VISIT", "VS", "LB"].map((form) => ({ form_visit, form }))),
  pk_samples: [],
});

// Protocol files made from the small one of the tests by replacing a piece of
// its text, so that they can hold what no object can: a name given twice.
const smallText = fs.readFileSync(path.join(repo, "tests", "testthat", "fixtures", "protocol_small.json"), "utf8");
const madeDir = fs.mkdtempSync(path.join(os.tmpdir(), "parity-"));
process.on("exit", () => fs.rmSync(madeDir, { recursive: true, force: true }));
const made = (i, from, to) => {
  if (!smallText.includes(from)) throw new Error("The small protocol does not hold " + from);
  const file = path.join(madeDir, "protocol-" + i + ".json");
  fs.writeFileSync(file, smallText.replace(from, () => to));
  return file;
};
const madeAgain = (i, from, to) => {
  const file = path.join(madeDir, "protocol-" + i + ".json");
  fs.writeFileSync(file, fs.readFileSync(file, "utf8").replace(from, () => to));
  return file;
};
const SMALL = "tests/testthat/fixtures/protocol_small.json";
const smallStudy = { n_participants: 12, n_sites: 2 };

// The made-up protocols of the tests, and any files named on the command
// line; each engine reads the file with its own reader.
const protocolFiles = [
  ...["protocol_small.json", "protocol_hostile.json", "protocol_full.json"].map((f) => path.join(repo, "tests", "testthat", "fixtures", f)),
  ...process.argv.slice(2).map((f) => path.resolve(f)),
];

const CASES = [
  { name: "default", seed: 1, params: {}, gsm: true, as_of: ["2024-04-15", "2024-12-31", "2099-12-31"] },
  {
    name: "seed7-busy",
    seed: 7,
    params: {
      n_participants: 60, n_sites: 4, ae_rate: 1.2, screen_fail_rate: 0.4, conmed_prob: 0.7,
      conmed_repeat_prob: 0.5, conmed_dup_rate: 0.3,
    },
    as_of: ["2024-03-01", "2024-09-30"],
  },
  {
    name: "string-seed-long",
    seed: "trial-b",
    params: {
      n_participants: 250, n_sites: 15, start_dt: "2023-03-15", months: 18, enroll_months: 9,
      screen_fail_rate: 0.1, ae_rate: 0.3, dropout_rate: 0.3, visit_gap_days: 14, entry_lag_mean: 7.5,
    },
    as_of: ["2023-06-01", "2024-01-31", "2024-09-14"],
  },
  {
    name: "tiny-no-ae",
    seed: 20261217,
    params: { n_participants: 5, n_sites: 3, ae_rate: 0, conmed_prob: 0, conmed_repeat_prob: 0 },
    as_of: ["2024-02-01", "2024-12-31"],
  },
  {
    // The parameters the cases above leave at their defaults.
    name: "other-params",
    seed: "x'y|z",
    params: {
      study_id: "A'B|C", n_participants: 80, n_sites: 5, query_rate: 0.6, ie_violation_rate: 0.3,
      pd_rate: 0.9, consent_withdrawal_share: 0.8, anticancer_prob: 1, dropout_rate: 0.4, months: 10,
      burden_missing_rate: 0.5, sdr_missing_rate: 0.5, site_status_missing_rate: 0.5,
      conmed_repeat_prob: 1, conmed_dup_rate: 1,
    },
    as_of: ["2024-05-31", "2024-10-31", "2025-03-01"], gsm: true,
  },
  // Text seeds that hold what a JavaScript replacement text would expand, then
  // two that try to go on as SQL, and one with backslashes and the seed's token.
  ...["a$$b", "$&", "$'", "$`", "$`) >> 11) / 9007199254740992.0; CREATE TABLE pwn AS SELECT 42 AS a; SELECT 1 --",
    "a\nCREATE TABLE pwn AS SELECT 42 AS a; --", "a\\1\\\\b{{seed}}"].map(
    (seed, i) => ({ name: "seed-text-" + (i + 1), seed, params: { n_participants: 8, n_sites: 2 }, as_of: ["2024-06-30"] })
  ),
  // Adverse events all treated, the entry lag at its largest and the visit
  // gap at its smallest, in the shortest study.
  {
    name: "at-limits",
    seed: 5,
    params: {
      n_participants: 30, n_sites: 1, months: 1, visit_gap_days: 1, entry_lag_mean: 365,
      ae_rate: 3, conmed_prob: 1, query_rate: 2, pd_rate: 1, death_rate: 0.5, dropout_rate: 0.5,
    },
    as_of: ["2024-01-31", "2099-12-31"],
  },
  // Rows given for reference tables.
  {
    name: "own-reference-rows",
    seed: 11,
    params: { n_participants: 30, n_sites: 3 },
    reference: {
      lab_tests: [
        lab("ALT; DROP TABLE raw_lb; --", { lb_side: "H", lb_dec: 1 }),
        lab("It's \"<b>quoted</b>\"", { lb_test_n: 2, lb_dec: 3, lb_lo: 0.1, lb_hi: 0.30000000000000004, lb_min: 0, lb_max: 1e-7 + 5 }),
      ],
      pk_samples: [],
    },
    as_of: ["2024-06-30"],
  },
  {
    name: "three-arms",
    seed: 12,
    params: { n_participants: 40, n_sites: 3, phase: "P3", study_title: "It's; a \"title\" -- <i>x</i>" },
    reference: { arms: [
      { arm_name: "Placebo", arm_weight: 2 }, { arm_name: "Low 'n' slow; --", arm_weight: 1 },
      { arm_name: "<b>High</b>", arm_weight: 1 },
    ] },
    as_of: ["2024-09-30"],
  },
  {
    name: "visits-by-day",
    seed: 13,
    params: { n_participants: 50, n_sites: 3, study_end: "last_visit", enroll_months: 3 },
    reference: byDay([
      { visit_name: "Screen's", visit_day: -20, visit_before: 5, visit_after: 8 }, { visit_name: "Run-in; -- 50%/x:1", visit_day: -3, visit_after: 9 },
      { visit_name: "Day 1", visit_day: 1 }, { visit_name: "Also day 1", visit_day: 1 },
      { visit_name: "Week 4", visit_day: 29, visit_before: 2, visit_after: 6 },
      { visit_name: "<i>Last</i>", visit_day: 57, visit_before: 3, visit_after: 3, ends_treatment: true, if_left_early: true },
    ]),
    as_of: ["2024-05-31"],
  },
  { name: "to-the-last-visit", seed: 14, params: { n_participants: 20, n_sites: 2, study_end: "last_visit", visit_gap_days: 21 }, as_of: ["2024-12-31"] },
  ...protocolFiles.map((protocol) => ({
    name: path.basename(protocol), seed: 601, params: { n_participants: 40, n_sites: 4 }, protocol, as_of: ["2024-06-30"],
  })),
  {
    name: "protocol-with-own-settings",
    seed: 15,
    params: { n_participants: 30, n_sites: 3, months: 5, phase: "P1" },
    protocol: protocolFiles[0],
    reference: { arms: [{ arm_name: "Drug", arm_weight: 2 }, { arm_name: "None", arm_weight: 1 }] },
    as_of: ["2024-05-31"],
  },
  // Lab tests at the ends of what the checks allow, and one worked out from
  // another whose range is next to nothing wide.
  {
    name: "lab-limits", seed: 18, params: { n_participants: 40, n_sites: 2 }, as_of: ["2024-06-30"],
    reference: { lab_tests: [
      lab("Wide", { lb_lo: -1, lb_hi: 1, lb_min: -1e9, lb_max: 1e9, lb_dec: 6 }),
      lab("Thin", { lb_test_n: 2, lb_from: 1, lb_ratio_lo: 1e-300, lb_ratio_hi: 1000, lb_lo: 0, lb_hi: 1e-300, lb_min: -1e9, lb_max: 1e9 }),
    ] },
  },
  // Texts and lists at their limit, and one past it.
  { name: "seed-at-limit", seed: "\u{1F600}'".repeat(5000), params: { n_participants: 3, n_sites: 1 } },
  { name: "seed-too-long", seed: "x".repeat(10001), params: {}, error: true },
  {
    name: "long-list", seed: 19, params: { n_participants: 2, n_sites: 1 },
    protocol: made("list", '"collects": ["Pulse"]', '"collects": ' + JSON.stringify(Array.from({ length: 5000 }, (_, i) => "p" + i))),
  },
  {
    name: "list-too-long", seed: 19, params: {}, error: true,
    protocol: made("list2", '"collects": ["Pulse"]', '"collects": ' + JSON.stringify(Array.from({ length: 5001 }, (_, i) => "p" + i))),
  },
  {
    name: "too-many-labs", seed: 19, params: {}, error: true,
    protocol: made("labs", '"activities": [\n    { "id": "a1", "name": "Informed consent", "domain": null, "collects": [] }',
      '"activities": [\n    ' + ["a1", ...Array.from({ length: 4 }, (_, i) => "b" + i)].map((id, k) => JSON.stringify(
        { id, name: id, domain: "LB", collects: Array.from({ length: 5000 }, (_, i) => "t" + k + "x" + i) })).join(", "))
      && madeAgain("labs", '"v1": ["a1"', '"v1": ["b0", "b1", "b2", "b3", "a1"'),
  },
  // Sites made to differ, events before first dose, high-grade labs and a
  // liver signal: each alone at first, then all together on a protocol.
  {
    name: "site-traits",
    seed: 21,
    params: { n_participants: 90, n_sites: 7, pd_rate: 0.9, ae_rate: 1.5 },
    reference: { site_traits: [
      { trait_site: 1, size: 3.3, pd_factor: 3.6, pd_last_day: 120 }, { trait_site: 2, ae_factor: 0.35, pd_factor: 0.1 },
      { trait_site: 4, size: 0.4, lab_factor: 40 }, { trait_site: 5, lag_factor: 2.5, ae_factor: 2.7 }, { trait_site: 7, size: 0 },
    ] },
    as_of: ["2024-04-30", "2024-12-31"],
  },
  {
    name: "before-first-dose",
    seed: 22,
    params: { n_participants: 60, n_sites: 3, ae_screen_rate: 3, dropout_rate: 0.4 },
    as_of: ["2024-03-31", "2024-12-31"],
  },
  ...[0, 0.03, 1].map((lab_high_grade_rate, i) => ({
    name: "high-grade-labs-" + (i + 1), seed: 26, params: { n_participants: 30, n_sites: 3, lab_high_grade_rate },
    reference: { site_traits: [{ trait_site: 2, lab_factor: 5 }] }, as_of: ["2024-12-31"],
  })),
  { name: "liver-signal", seed: 23, params: { n_participants: 80, n_sites: 3, liver_rate: 0.7 }, as_of: ["2024-06-30", "2024-12-31"] },
  {
    name: "liver-signal-no-bilirubin",
    seed: 24,
    params: { n_participants: 20, n_sites: 2, liver_rate: 1 },
    reference: { lab_tests: [lab("Alanine Aminotransferase"), lab("Aspartate Aminotransferase", { lb_test_n: 2, lb_hi: 40 })] },
    as_of: ["2024-12-31"],
  },
  // Tests of one's own worked out from the three follow the course.
  {
    name: "liver-signal-derived-tests",
    seed: 27,
    params: { n_participants: 40, n_sites: 2, liver_rate: 1 },
    reference: { lab_tests: [
      lab("Total Bilirubin", { lb_unit: "mg/dL", lb_lo: 0.1, lb_hi: 1.2, lb_dec: 1, lb_min: 0.1, lb_max: 30 }),
      lab("Direct Bilirubin", { lb_test_n: 2, lb_unit: "mg/dL", lb_lo: 0.05, lb_hi: 0.4, lb_dec: 1, lb_min: 0, lb_max: 20, lb_from: 1, lb_ratio_lo: 0.3, lb_ratio_hi: 0.4 }),
      lab("Alanine Aminotransferase", { lb_test_n: 3 }),
      lab("ALT over its limit", { lb_test_n: 4, lb_unit: "1", lb_lo: 0.1, lb_hi: 1, lb_dec: 2, lb_min: 0, lb_max: 100, lb_from: 3, lb_ratio_lo: 1 / 56, lb_ratio_hi: 1 / 56 }),
    ] },
    as_of: ["2024-12-31"],
  },
  // Every pair of a site and a participant is weighed: 5 million here, which
  // must not all be held in memory at once.
  {
    name: "many-sites-and-participants",
    seed: 3,
    params: { n_participants: 5000, n_sites: 1000, screen_fail_rate: 1, months: 1, query_rate: 0 },
    reference: { site_traits: [{ trait_site: 2, size: 40 }, { trait_site: 998, size: 0 }] },
  },
  {
    name: "traits-on-a-protocol",
    seed: 25,
    params: { n_participants: 60, n_sites: 5, liver_rate: 0.5, ae_screen_rate: 1.5, lab_high_grade_rate: 0.014, pd_rate: 1 },
    protocol: protocolFiles[0],
    reference: { site_traits: [
      { trait_site: 3, size: 2.5, ae_factor: 0.5, pd_factor: 4, pd_last_day: 60, lab_factor: 3, lag_factor: 0.5 },
      { trait_site: 5, ae_factor: 0 },
    ] },
    as_of: ["2024-03-31", "2024-08-31"],
  },
  // ECGs at some visits; without them no snapshot has the table.
  {
    name: "ecg", seed: 26, params: { n_participants: 60, n_sites: 4 }, gsm: true, as_of: ["2024-01-05", "2024-09-30"],
    reference: { visit_ecgs: ["Screening", "VISIT 2", "Follow-up"].map((ecg_visit) => ({ ecg_visit })) },
  },
  // Scores at every visit; at some, with limits, decimals and halves that a
  // rounding must take the same way; and those a protocol schedules.
  {
    name: "scores", seed: 27, gsm: true, params: { n_participants: 50, n_sites: 3, dropout_rate: 0.4 }, as_of: ["2024-07-31"],
    reference: { scores: [
      { score_name: "Total; DROP TABLE raw_qs; --", score_base: 24, score_sd: 6.5, score_change: 2.5, score_min: 0, score_max: 70 },
      { score_name: "It's \"mean\"", score_base: 1.5, score_base_sd: 0.4, score_sd: 0, score_change: -0.35, score_day: 40, score_dec: 2 },
    ] },
  },
  {
    name: "scores-at-visits", seed: 28, params: { n_participants: 50, n_sites: 3 }, as_of: ["2024-07-31"],
    reference: {
      scores: [
        { score_name: "Still", score_base: 24.5, score_sd: 0 }, { score_name: "Moves", score_base: 0.5, score_sd: 0, score_change: 1, score_day: 2 },
        { score_name: "Own", score_base: -3, score_sd: 1e6, score_own: 1, score_min: -1e6, score_max: 1e6, score_dec: 6 },
        { score_name: "New", score_base: 4, score_sd: 1, score_own: 0, score_min: 1, score_max: 7 },
      ],
      visit_scores: ["Still", "Moves", "Own", "New", "Not used"].flatMap((score_name) =>
        ["Screening", "VISIT 1", "VISIT 4", "Follow-up"].map((score_visit) => ({ score_visit, score_name }))),
    },
  },
  {
    name: "protocol-with-scores", seed: 29, params: { n_participants: 30, n_sites: 3 }, as_of: ["2024-07-31"],
    protocol: (
      made("scores", '"schedule": {', '"schedule": { "v9": ["q1", "q2", "q3", "q4"],'),
      madeAgain("scores", '"activities": [', '"activities": [ { "id": "q1", "name": "CIBIC+" }, { "id": "q2", "name": "Itch survey, by phone" }, { "id": "q3", "name": "Diary", "domain": "QS" }, { "id": "q4", "name": "", "domain": "QS" },'),
      madeAgain("scores", '"visits": [', '"visits": [ { "id": "v9", "name": "Week 4", "epoch": "Treatment", "day": 29 },')),
    reference: { scores: [{ score_name: "CIBIC+", score_base: 4, score_sd: 1, score_min: 1, score_max: 7 }] },
  },
  // The notes on scores: a mean that starts near a limit, and one that its
  // change or an arm brings there, with names too long to repeat.
  {
    name: "scores-near-a-limit", seed: 37, params: { n_participants: 30, n_sites: 2 }, as_of: ["2024-07-31"],
    reference: {
      arms: ["Placebo", "It's \"high\"; --", "a".repeat(3000), "D", "E", "F", "G"].map((arm_name) => ({ arm_name, arm_weight: 1 })),
      scores: [
        { score_name: "PASI", score_base: 20, score_sd: 6, score_change: -3, score_min: 0, score_max: 72, score_dec: 1 },
        { score_name: "Up", score_base: 50, score_sd: 10, score_min: 0, score_max: 100 },
        { score_name: "Down", score_base: 20, score_sd: 5, score_change: -20, score_min: 0 },
        { score_name: "\u{1F600}n\n".repeat(20000), score_base: 12, score_sd: 9, score_min: 0, score_max: 25 },
      ],
      arm_effects: [
        { effect_arm: "It's \"high\"; --", effect_on: "score", effect_of: "PASI", effect_add: -15 },
        { effect_arm: "a".repeat(3000), effect_on: "score", effect_of: "PASI", effect_add: -12 },
        ...["Placebo", "a".repeat(3000), "D", "E", "F", "G"].map((effect_arm) => ({ effect_arm, effect_on: "score", effect_of: "Up", effect_add: 45 })),
      ],
    },
  },
  // Arms that differ, each effect at once, alone and on a protocol.
  {
    name: "arm-effects", seed: 30, gsm: true, params: { n_participants: 90, n_sites: 4, liver_rate: 0.2, ae_rate: 1.1 }, as_of: ["2024-08-31"],
    reference: {
      arms: [{ arm_name: "Pla'cebo", arm_weight: 2 }, { arm_name: "Low", arm_weight: 1 }, { arm_name: "High; --", arm_weight: 3 }],
      visit_ecgs: [{ ecg_visit: "VISIT 1" }, { ecg_visit: "VISIT 3" }],
      scores: [{ score_name: "It's", score_base: 24.5, score_sd: 0, score_change: 1 }],
      arm_effects: [
        { effect_arm: "High; --", effect_on: "ae", effect_times: 1.7 }, { effect_arm: "High; --", effect_on: "ae", effect_of: "Rash", effect_times: 3.3 },
        { effect_arm: "High; --", effect_on: "dropout", effect_times: 2.5 }, { effect_arm: "Pla'cebo", effect_on: "liver", effect_times: 0 },
        { effect_arm: "Pla'cebo", effect_on: "ae", effect_times: 0.3 }, { effect_arm: "Low", effect_on: "score", effect_of: "It's", effect_add: -0.5 },
        { effect_arm: "Low", effect_on: "lab", effect_of: "Leukocytes", effect_add: -2.25 }, { effect_arm: "High; --", effect_on: "lab", effect_of: "Creatinine", effect_add: 0.125 },
        { effect_arm: "Low", effect_on: "ecg", effect_of: "QTcF Interval, Aggregate", effect_add: 12.5 },
        { effect_arm: "High; --", effect_on: "ecg", effect_of: "ECG Mean Heart Rate", effect_add: 7 },
      ],
    },
  },
  {
    name: "arm-effects-on-a-protocol", seed: 31, gsm: true, params: { n_participants: 60, n_sites: 4 }, protocol: protocolFiles[0], as_of: ["2024-06-30"],
    reference: { site_traits: [{ trait_site: 2, ae_factor: 2.2 }, { trait_site: 3, ae_factor: 0.4 }], arm_effects: [
      { effect_arm: "High dose", effect_on: "ae", effect_times: 1.4 }, { effect_arm: "Low dose", effect_on: "ae", effect_of: "Nausea", effect_times: 0 },
      { effect_arm: "Placebo", effect_on: "dropout", effect_times: 0 },
    ] },
  },
  ...[["few", 1, []], ["many", 13, [{ trait_site: 2 }, { trait_site: 5, size: 3 }]], ["many", 2, [{ trait_site: 1 }, { trait_site: 2 }]]].map(
    ([outliers, n_sites, site_traits], i) => ({
      name: "outliers-" + (i + 1), seed: 32 + i, params: { n_participants: 60, n_sites, outliers }, reference: { site_traits }, as_of: ["2024-08-31"],
    })),
  { name: "outliers-other", seed: 1, params: { outliers: "Many" }, error: true },
  { name: "outliers-number", seed: 1, params: { outliers: 1 }, error: true },
  // Results an arm effect moves to and from a plausible limit near the range,
  // and activities whose names say an ECG, a score, or neither.
  {
    name: "arm-effects-on-labs", seed: 35, params: { n_participants: 90, n_sites: 3, lab_high_grade_rate: 0.2, liver_rate: 0.3 }, as_of: ["2024-09-30"],
    reference: { arm_effects: [["Arm A", "Platelets", -150], ["Arm B", "Platelets", 1], ["Arm A", "Leukocytes", 0.1], ["Arm B", "Leukocytes", -3],
      ["Arm A", "Total Bilirubin", 0.4], ["Arm B", "Alanine Aminotransferase", -10]]
      .map(([effect_arm, effect_of, effect_add]) => ({ effect_arm, effect_on: "lab", effect_of, effect_add })) },
  },
  ...["12-lead ECGs", "24-hour ECG recorder worn at home", "ECG electrodes removed", "Telemetry ECG", "ECG 24 hours after dose", "48h EKG", "Pain scores",
    "Rating scales", "Questionnaires"].map((name, i) => ({
    name: "protocol-names-" + (i + 1), seed: 36, params: { n_participants: 4, n_sites: 1 }, protocol: made("name" + i, '"12-lead ECG"', JSON.stringify(name)),
  })),
  // The same on tests worked out from others, with a liver course.
  {
    name: "arm-effects-on-derived-labs", seed: 38, params: { n_participants: 60, n_sites: 2, liver_rate: 0.6, lab_high_grade_rate: 0.1 }, as_of: ["2024-09-30"],
    reference: {
      lab_tests: [
        lab("Total Bilirubin", { lb_unit: "mg/dL", lb_lo: 0.1, lb_hi: 1.2, lb_dec: 1, lb_min: 0.1, lb_max: 30 }),
        lab("Direct Bilirubin", { lb_test_n: 2, lb_unit: "mg/dL", lb_lo: 0.05, lb_hi: 0.4, lb_dec: 1, lb_min: 0, lb_max: 20, lb_from: 1, lb_ratio_lo: 0.3, lb_ratio_hi: 0.4 }),
        lab("Aspartate Aminotransferase", { lb_test_n: 3 }),
      ],
      arm_effects: [["Arm A", "Total Bilirubin", 0.6], ["Arm B", "Total Bilirubin", -0.2], ["Arm B", "Aspartate Aminotransferase", 30]]
        .map(([effect_arm, effect_of, effect_add]) => ({ effect_arm, effect_on: "lab", effect_of, effect_add })),
    },
  },
  // An activity with no domain that names an ECG or a score and more than that.
  ...['"name": "Vital signs and ECG"', '"name": "12-lead ECG", "collects": ["Heart Rate"]', '"name": "ECG", "collects": ["Heart rate", "Blood pressure"]',
    '"name": "Child-Pugh score", "collects": ["Albumin", "Total Bilirubin"]', '"name": "Body weight (digital scale)"',
    '"name": "Vital signs and ECG", "domain": null', '"name": "' + "ECG and body weight ".repeat(300) + '"',
    '"name": "MELD score", "collects": ["Total Bilirubin", "Creatinine", "INR"]', '"name": "SF-36", "collects": ["Physical functioning", "Vitality"]',
    '"name": "St. George\'s Respiratory Questionnaire (SGRQ)"', '"name": "Weighted pain score"', '"name": "Impact of Weight questionnaire"',
    '"name": "Vital signs, chemistry and ECG"'].map((words, i) => ({
    name: "protocol-two-things-" + (i + 1), seed: 36, params: { n_participants: 6, n_sites: 1 },
    // At a visit with vital signs and no lab test, and at one the other way round, besides its own two.
    protocol: (made("things" + i, '"id": "a9", "name": "12-lead ECG", "domain": null, "collects": []', '"id": "a9", ' + words),
      madeAgain("things" + i, '"v2": ["a2", "a7", "a8"]', '"v2": ["a2", "a7", "a8", "a9"]'),
      madeAgain("things" + i, '"v2b": ["a10"]', '"v2b": ["a10", "a9"]')),
  })),
  // A visit plan of one's own over a protocol with ECGs and scores: refused
  // until the visits of those are given too, also as no rows.
  ...[{}, { visit_ecgs: [] }, { visit_ecgs: [], visit_scores: [] }].map((more, i) => ({
    name: "own-plan-on-a-protocol-" + (i + 1), seed: 39, params: { n_participants: 12, n_sites: 1 }, error: i < 2,
    protocol: made("own" + i, '"id": "a8", "name": "Adverse events", "domain": "AE", "collects": []', '"id": "a8", "name": "MMSE"'),
    reference: { ...byDay([{ visit_name: "First", visit_day: 1 }, { visit_name: "Last", visit_day: 29, ends_treatment: true }]), visit_labs: [], ...more },
  })),
  // A file whose own keys look like settings already read, and names twice.
  ...[
    ['"visits": [', '"params": { "n_participants": 7 }, "reference": {}, "visits": ['],
    ['"day": 71', '"day": 29, "day": 71'],
    ['"name": "Example 12"', '"name": "First", "name": "Second"'],
    ['"v5": ["a2"]', '"v5": ["a2"], "v5": ["a6"]'],
    ['"arms": ["Placebo", "Low dose", "High dose"]', '"arms": ["\\ud83d\\ude00", "\\\\u0000"]'],
    ['"visits": [', '"\u{1F600}": 1, "zz": null, "__proto__": 1, "age": null, "acronym": "", "visits": ['],
    ['"id": "a2", "name": "Vital signs", "domain": "VS"', '"id": "a2", "name": "VITAL \u017Figns"'],
    // Sizes that are not a whole number above 0, and the file's own notes.
    ...['"90"', "30.5", "-5", "0", "true", "[90]"].map((n) => ['"participants": 90', '"participants": ' + n]),
    ['"participants": 90', '"participants": null'],
    ['"notes": [', '"notes": ["One\\n\\u001b[31mtwo \\u202e", "", " One\\n\\u001b[31mtwo \\u202e ", 5, null, "' + "\u{1F600}y".repeat(501) + '", '],
    ['"name": "Informed consent"', '"name": "Informed\\u0007\\nconsent"'],
  ].map(([from, to], i) => ({ name: "made-protocol-" + (i + 1), seed: 16, params: smallStudy, protocol: made("ok" + i, from, to) })),
  {
    name: "protocol-weighted-arms", seed: 16, params: smallStudy,
    protocol: made("weights", '"Low dose", "High dose"', '{ "name": "Low", "weight": 0.1 }, { "name": "High", "weight": 1.7 }, { "name": "Plain" }'),
  },
  // No number of participants given: worked out from the number planned.
  { name: "protocol-planned-size", seed: 20, params: { n_planned: 20, screen_fail_rate: 0.3, n_sites: 2, conmed_dup_rate: 0.1 }, protocol: protocolFiles[2] },
  { name: "protocol-nobody-enrolled", seed: 20, params: { screen_fail_rate: 1 }, protocol: protocolFiles[2], error: true },
  { name: "protocol-too-many", seed: 20, params: { n_planned: 1000000, screen_fail_rate: 0.30000000000000004 }, protocol: protocolFiles[2], error: true },
  // Protocols both engines refuse, with the same sentence.
  ...[
    ['"Low dose"', '{ "name": "Low dose", "weight": "2" }'], ['"Low dose"', '{ "name": "Low dose", "weight": 0 }'], ['"Low dose"', '{ "weight": 2 }'],
    ['"format": "study.builder/protocol/1"', '"format": "nonsense", "params": {}, "reference": {}'],
    ['"format": "study.builder/protocol/1"', '"study": { "versions": [] }, "usdmVersion": "4.0.0"'],
    ['"Low dose"', '"Low\\u0000dose"'], ['"Low dose"', '"Low\\udc00dose"'], ['"source"', '"sou\\ud800rce"'],
    ['"id": "v2", "name"', '"name"'], ['"schedule": {', '"schedule": { "zz": [], "7": [],'],
    ['"schedule": {', '"schedule": { "": ["a1"],'], ['"A made-up protocol for tests"', '"' + "a".repeat(10001) + '"'],
    ['"arms": ["Placebo", "Low dose", "High dose"]', '"arms": []'],
    ['"day": 71', '"day": 2147483647'], ['"day": 71', '"day": 36500'], ['"participants": 90', '"participants": 3000000000'], ['"participants": 90', '"participants": 1000001'],
    ['"notes": [', '"notes": { "a": 1 }, "more": ['], ['"notes": [', '"notes": ["' + "a".repeat(10001) + '", '],
    ['"notes": [', '"notes": [' + '"n", '.repeat(5000)],
    ['"Low dose"', '"Low\\u001b[31m\\ndose", "Low\\u001b[31m\\ndose"'], ['"after": 7', '"after": 2147483647'],
  ].map(([from, to], i) => ({
    name: "bad-protocol-" + (i + 1), seed: 16, params: smallStudy, protocol: made("bad" + i, from, to), error: true,
  })),
  // Study files, as both engines are given them once read. R opens the
  // protocol file itself; JavaScript is given what is in it. `write` adds the
  // case of the same study written by configOf().
  ...keptStudies().map(({ file, document, error }) => ({ name: file, params: {}, config: document, error: !!error, write: !error })),
  {
    name: "config-under-a-call", seed: 8, params: { n_participants: 15, months: 7 }, write: true, protocol: protocolFiles[2],
    reference: { arms: [{ arm_name: "One", arm_weight: 0.1 }, { arm_name: "Two", arm_weight: 1 / 3 }] },
    config: study({
      protocol: { file: SMALL, therapeutic_area: "Test \u2028 area", arms: [{ arm_name: "Lost", arm_weight: 1 }] },
      conduct: { n_sites: 2, dropout_rate: 0.1 + 0.2, ae_rate: 0.9 },
    }),
  },
  // A protocol in the call stands in for the file's protocol part: one written
  // in full, one that names a file, and one with nothing there.
  ...["protocol_small.json", "protocol_full.json"].map((file) => ({
    name: "config-other-" + file, params: { n_participants: 20 }, protocol: path.join(repo, "tests", "testthat", "fixtures", file), write: true,
    config: keptStudies().find((s) => s.file === "study_all-parts.yaml").document, as_of: ["2024-03-31"],
  })),
  {
    name: "config-nothing-to-stand-in-for", params: {}, protocol: protocolFiles[2],
    config: study({ protocol: { study_id: "case-1" }, conduct: { n_sites: 2, n_participants: 12, screen_fail_rate: 0.1 } }),
  },
  // The settings of unusual sites and planted signals in a study file, each
  // alone; the study file study_unusual-sites.yaml, above, has them together.
  ...[
    { ae_screen_rate: 2 }, { lab_high_grade_rate: 0.1 + 0.2 }, { liver_rate: 1 / 3 }, { site_traits: [] },
    { site_traits: [{ trait_site: 2, size: 1 / 3, ae_factor: 0.1 + 0.2, pd_factor: 2.5, pd_last_day: 100 }, { trait_site: 1, lab_factor: null, lag_factor: 3 }] },
  ].map((conduct, i) => ({
    name: "config-unusual-" + (i + 1), params: {}, config: study({ conduct: { n_sites: 3, n_participants: 40, ...conduct } }), as_of: ["2024-06-30"], write: true,
  })),
  // The settings of results by arm, each as alone as it can be; the study file
  // study_results-by-arm.yaml, above, has them together.
  ...[
    { protocol: { visit_ecgs: [{ ecg_visit: "VISIT 1" }, { ecg_visit: "VISIT 3" }] } },
    { conduct: { scores: [{ score_name: "It's", score_base: 1 / 3, score_sd: 0.1 + 0.2, score_dec: 6, score_change: null }] } },
    { protocol: { visit_scores: [{ score_visit: "VISIT 2", score_name: "A" }, { score_visit: "VISIT 2", score_name: "Not used" }] },
      conduct: { scores: [{ score_name: "A", score_base: 4, score_sd: 1, score_min: 1 }] } },
    { conduct: { arm_effects: [{ effect_arm: "Arm B", effect_on: "dropout", effect_times: 1 / 3 }, { effect_arm: "Arm A", effect_on: "lab", effect_of: "Platelets", effect_add: -20 }] } },
    { protocol: { arms: [0.1, 0.2, 0.3, 0.7, 1.1].map((arm_weight, i) => ({ arm_name: "A" + i, arm_weight })) },
      conduct: { arm_effects: [0, 1, 2, 3, 4].map((i) => ({ effect_arm: "A" + i, effect_on: "dropout", effect_times: i })) } },
    { conduct: { outliers: "many" } }, { conduct: { outliers: "few", site_traits: [{ trait_site: 2, size: 2 }] } },
    { conduct: { outliers: "none", scores: [], arm_effects: [] } },
  ].map(({ protocol = {}, conduct = {} }, i) => ({
    name: "config-by-arm-" + (i + 1), params: {}, config: study({ protocol, conduct: { n_sites: 4, n_participants: 40, ...conduct } }), as_of: ["2024-06-30"], write: true,
  })),
  // Effects of arms that the protocol in the call does not have.
  {
    name: "config-arms-of-another-protocol", params: {}, protocol: protocolFiles[0], error: true,
    config: study({ conduct: { n_sites: 2, n_participants: 10, arm_effects: [{ effect_arm: "Arm B", effect_on: "dropout", effect_times: 2 }] } }),
  },
  // Unusual sites stay when a protocol in the call stands in for the file's.
  // This one is without a bilirubin after first dose, and the note says so.
  {
    name: "config-unusual-beside-a-protocol", params: {}, protocol: protocolFiles[0], write: true, as_of: ["2024-03-31"],
    reference: { visit_labs: [{ lab_visit: "Screening", lab_name: "Total Bilirubin" }] },
    config: study({
      protocol: { phase: "P9" },
      conduct: { n_sites: 3, n_participants: 25, liver_rate: 1, ae_screen_rate: 1, site_traits: [{ trait_site: 3, ae_factor: 0.2 }] },
    }),
  },
  // What the file still sets of the size and the length is said in the notes.
  ...[[{}, { months: 9 }], [{ study_end: "last_visit" }, { months: 9 }], [{ months: 7 }, { months: 9 }], [{}, { study_end: "months" }],
    [{ n_participants: 9 }, { study_end: "last_visit" }]].map(([params, conduct], i) => ({
    name: "config-size-and-length-" + (i + 1), params, protocol: protocolFiles[2],
    config: study({ conduct: { n_sites: 2, n_participants: 12, ...conduct } }),
  })),
  {
    name: "config-names-a-lost-file", params: {}, protocol: protocolFiles[2],
    config: study({ protocol: { file: "gone.json", phase: "P9" }, conduct: { n_sites: 2, n_participants: 12 } }),
  },
  { name: "config-planned-size", params: {}, config: study({ protocol: { file: SMALL, n_planned: 9 }, conduct: { n_sites: 2 } }), write: true },
  ...[
    { findings: { ae_rate: 0.3 } }, { conduct: { arms: [] } }, { conduct: { file: SMALL } }, { conduct: { n_people: 3, 7: 1 } },
    { conduct: { n_sites: "2" } }, { conduct: { dropout_rate: 1.5 } }, { conduct: { enroll_months: 9, months: 8 } }, { conduct: { n_sites: null } },
    { conduct: { study_end: "last_visit", months: 8 } }, { protocol: { arms: null } }, { protocol: { arms: [{ arm_name: "A", arm_weight: "x" }] } },
    { protocol: { study_id: "other" } }, { protocol: { study_id: 5 } }, { protocol: { phase: "x".repeat(10001) } }, { protocol: { phase: "x\uffff" } },
    { protocol: { phase: { a: 1 } } }, { conduct: 5 }, { conduct: [1] }, { conduct: "x" }, { conduct: { "": 1 } }, { extra: 1, Z: 1 }, { constructor: 1 },
    { id: "a b" }, { id: 5 }, { id: "a\n" }, { id: "-a" }, { seed: 1.5 }, { seed: true }, { seed: "" }, { seed: [1] }, { seed: 2 ** 53 }, { seed: "a\uffff" },
    { origin: "public" }, { origin: null }, { origin: ["public"] }, { format: null }, { format: "study.portfolio/study/2" },
    { conduct: JSON.parse("[".repeat(150) + "]".repeat(150)) }, { protocol: { file: 5 } }, { protocol: { file: { format: "nonsense" } } },
    { protocol: { file: { study: {}, usdmVersion: "3.0.0" } } }, { protocol: { arms: { a: 1 } } },
    { conduct: { scores: [{ score_name: "A" }] } }, { conduct: { scores: null } }, { protocol: { scores: [] } }, { findings: { arm_effects: null } },
    { protocol: { arm_effects: [] } }, { protocol: { outliers: "few" } }, { conduct: { visit_ecgs: [] } }, { conduct: { visit_scores: [] } },
    { conduct: { outliers: "some" } }, { conduct: { outliers: null } }, { conduct: { outliers: ["few"] } },
    { conduct: { arm_effects: [{ effect_arm: "Gone", effect_on: "ae", effect_times: 2 }] } },
    { conduct: { arm_effects: [{ effect_arm: "Arm A", effect_on: "score", effect_of: "A", effect_add: 2 }] } },
    { protocol: { visit_ecgs: [{ ecg_visit: "Gone" }] } }, { protocol: { visit_scores: [{ score_visit: "Gone", score_name: "A" }] } },
    { protocol: { site_traits: [] } }, { findings: { site_traits: [] } }, { findings: { liver_rate: 0.1 } }, { protocol: { ae_screen_rate: 1 } },
    { conduct: { liver_rate: 1.01 } }, { conduct: { lab_high_grade_rate: "0.1" } }, { conduct: { ae_screen_rate: null } }, { conduct: { site_traits: null } },
    { conduct: { site_traits: { a: 1 } } }, { conduct: { site_traits: [{ trait_site: 11 }] } }, { conduct: { site_traits: [{ trait_site: 1, size: "2" }] } },
    { conduct: { site_traits: [{ trait_site: 1, "sp\u001b[31m\need": 2 }] } },
    { conduct: { "a\u001b[31m\nError: \u202eb\u2028": 1 } }, { "x\r\ny": 1 },
    { conduct: JSON.parse('{"__proto__": 1}') }, { conduct: { toString: 1 } }, JSON.parse('{"__proto__": 1}'),
  ].map((more, i) => ({ name: "bad-config-" + (i + 1), params: {}, config: study(more), error: true })),
  ...[5, [], [1], {}].map((config, i) => ({ name: "no-config-" + (i + 1), params: {}, config, error: true })),
  // Empty lists are nothing given; the other shapes are refused alike.
  { name: "empty-lists", seed: 17, params: [], reference: [], as_of: ["2024-06-30"] },
  { name: "bad-params-list", seed: 1, params: [5], error: true },
  { name: "bad-reference-list", seed: 1, params: {}, reference: [5], error: true },
  { name: "bad-params-text", seed: 1, params: { study_title: "x\uffff" }, error: true },
  { name: "bad-params-names", seed: 1, params: { zz: 1, 7: 1, Z: 1 }, error: true },
  // Rows both engines refuse, with the same sentence.
  ...[
    { visit_plan: [] }, byDay([{ visit_name: "A" }, { visit_name: "B" }]), byDay([{ visit_name: "A", visit_day: 1 }, { visit_name: "B" }]),
    byDay([{ visit_name: "A", visit_day: 0 }]), byDay([{ visit_name: "A", visit_day: "1" }]), byDay([{ visit_name: "A", visit_day: -1 }]),
    byDay([{ visit_name: "A", visit_day: 1 }, { visit_name: "A", visit_day: 2 }]), byDay([{ visit_name: "A", visit_day: 1, visit_gaps: 0 }]),
    byDay([{ visit_name: "A", visit_day: 5 }, { visit_name: "B", visit_day: 2 }]), byDay([{ visit_name: "", visit_day: 1 }]),
    byDay([{ visit_name: "A", visit_day: 1, visit_before: -1 }]), byDay([{ visit_name: "A", visit_day: 40000 }]),
    byDay([{ visit_name: "A", visit_day: -100 }, { visit_name: "B", visit_day: 1 }]),
    byDay([{ visit_name: "A", visit_day: 1, ends_treatment: true }, { visit_name: "B", visit_day: 2, ends_treatment: true }]),
    byDay([{ visit_name: "A", visit_day: -2, if_left_early: true }, { visit_name: "B", visit_day: 2 }]),
    { visit_plan: [{ visit_name: "A", visit_day: 1 }] },
    { arms: [] }, { arms: [{ arm_name: "A" }] },
    ...[0, -1, 1000001, "2", null, true].map((w) => ({ arms: [{ arm_name: "A", arm_weight: 1 }, { arm_name: "B", arm_weight: w }] })),
    { arms: [{ arm_name: "A", arm_weight: 1 }, { arm_name: "A", arm_weight: 1 }] }, { arms: [{ arm_name: " ", arm_weight: 1 }] },
    { arms: [{ arm_n: 1, arm_name: "A", arm_weight: 1 }, { arm_n: 1, arm_name: "B", arm_weight: 1 }] },
    { arms: { a: { arm_name: "A", arm_weight: 1 } } }, { arms: {} }, { "": [] }, { zz: [], 7: [] },
    { arms: [{ zz: 1, 7: 1 }] }, { arms: [{ arm_name: "x\uffff", arm_weight: 1 }] },
    { visit_plan: [{ visit_name: "A", visit_day: 2147483647, visit_after: 3 }] },
    { lab_tests: [lab("INR", { lb_lo: 0.8, lb_hi: 1.1, lb_dec: 1, lb_min: 0.5, lb_max: 15 })] },
    { lab_tests: [lab("Low", { lb_lo: 0.8, lb_hi: 1.1, lb_dec: 1, lb_min: 0.5, lb_max: 15, lb_side: "L" })] },
    { lab_tests: [lab("No room", { lb_max: 56 })] },
    { lab_tests: [lab("Huge", { lb_max: 1.7e308 })] }, { lab_tests: [lab("Huge", { lb_min: -1.7e308, lb_hi: 1.7e308, lb_max: 1.7e308 })] },
    { lab_tests: [lab("A"), lab("B", { lb_test_n: 2, lb_from: 1, lb_ratio_lo: 1, lb_ratio_hi: 1e300 })] },
    { pk_samples: [{ pk_visit: "VISIT 1", pk_day: 36501, pk_name: "A", pk_time: "B" }] },
    { pk_samples: [{ pk_visit: "VISIT 1", pk_day: 2147483647, pk_name: "A", pk_time: "B" }] },
    ...[[{ trait_site: 11 }], [{ trait_site: 0 }], [{ trait_site: null, size: 2 }], [{ size: 2 }], [{ trait_site: 3 }, { trait_site: 3 }],
      [{ trait_site: 3, ae_factor: -0.1 }], [{ trait_site: 3, pd_factor: 10.01 }], [{ trait_site: 3, lab_factor: 101 }],
      [{ trait_site: 3, lag_factor: 11 }], [{ trait_site: 4, size: 100.5 }, { trait_site: 2, size: -1 }],
      [{ trait_site: 3, pd_last_day: 9 }], [{ trait_site: 3, pd_factor: 2, pd_last_day: 0 }], [{ trait_site: 3, pd_factor: 2, pd_last_day: 9.5 }],
      [{ trait_site: 3, pd_factor: 2, pd_last_day: 36501 }], [{ trait_site: 3, pd_factor: 2, pd_last_day: 2147483647 }],
      [{ trait_site: 3, size: "2" }], [{ trait_site: 3, zz: 1 }], Array.from({ length: 10 }, (_, i) => ({ trait_site: i + 1, size: 0 })),
    ].map((site_traits) => ({ site_traits })),
    ...[[{ ecg_visit: "Week 1" }], [{ ecg_visit: null }], [{ ecg_visit: 1 }], [{ ecg_visit: "VISIT 1" }, { ecg_visit: "VISIT 1" }]]
      .map((visit_ecgs) => ({ visit_ecgs })),
    ...[[{ score_name: "" }], [{}], [{ score_name: 4 }], [{ score_name: null, score_base: 1, score_sd: 1 }], [{ score_name: "A", score_base: 1 }],
      [{ score_name: "A", score_base: null, score_sd: 1 }], [{ score_name: "A", score_base: 1, score_sd: 1 }, { score_name: "A", score_base: 1, score_sd: 1 }],
      ...[{ score_sd: -1 }, { score_base_sd: -0.5 }, { score_sd: 1000001 }, { score_base: "4" }, { score_own: 1.01 }, { score_own: -0.1 }, { score_day: 1 },
        { score_day: 40000 }, { score_day: 2.5 }, { score_dec: 7 }, { score_dec: -1 }, { score_min: 5 }, { score_max: 3 }, { score_min: 4, score_max: 4 },
        { score_min: 0.5 }, { score_max: 7.25, score_dec: 1 }, { score_change: -2e6 }, { zz: 1 }].map((x) => [{ score_name: "A", score_base: 4, score_sd: 1, ...x }]),
    ].map((scores) => ({ scores })),
    ...[[{ score_visit: "Week 1", score_name: "A" }], [{ score_visit: "Screening", score_name: "B" }], [{ score_visit: null, score_name: "A" }],
      [{ score_visit: "Screening", score_name: null }], [{ score_visit: "Screening", score_name: "A" }, { score_visit: "Screening", score_name: "A" }],
    ].map((visit_scores) => ({ scores: [{ score_name: "A", score_base: 4, score_sd: 1 }], visit_scores })),
    ...[{ effect_arm: "Arm C" }, { effect_arm: null }, { effect_on: "visits" }, { effect_on: null }, { effect_times: null }, { effect_times: 10.5 },
      { effect_times: -1 }, { effect_add: 1 }, { effect_on: "score", effect_add: 1 }, { effect_on: "lab", effect_times: null, effect_add: 1 },
      { effect_on: "lab", effect_of: "Hematocrit", effect_times: null, effect_add: 1 }, { effect_on: "dropout", effect_of: "x" }, { effect_of: "Sepsis" },
      { effect_on: "score", effect_of: "A", effect_times: null, effect_add: 1 }, { effect_on: "ecg", effect_of: "QTcB Interval, Aggregate", effect_times: null, effect_add: 1 },
      { effect_on: "score", effect_of: "A", effect_times: null, effect_add: 2e6 }, { effect_on: "dropout", effect_times: 6.5 }, { effect_on: "liver" }, { effect_times: "2" }, { zz: 1 },
    ].map((x) => ({ arm_effects: [{ effect_arm: "Arm B", effect_on: "ae", effect_times: 2, ...x }] })),
    { arm_effects: ["ae", "ae"].map((effect_on) => ({ effect_arm: "Arm B", effect_on, effect_times: 2 })) },
    { nowhere: [] }, { geography: [] }, { visit_forms: 5 }, { visit_forms: [5] }, { visit_forms: [{}] },
    { visit_forms: [{ form_visit: "Screening", form: "VS", extra: 1 }] }, { visit_forms: [{ form_visit: "Screening" }] },
    { visit_forms: [{ form_visit: "Screening", form: 7 }] }, { visit_forms: [{ form_visit: "Nowhere's", form: "VS" }] },
    { visit_forms: [{ form_visit: "Screening", form: null }] },
    { visit_forms: [{ form_visit: "Screening", form: "VS" }, { form_visit: "Screening", form: "VS" }] },
    { pk_samples: [{ pk_visit: "VISIT 1", pk_day: 1.5, pk_name: "A", pk_time: "B" }] },
    { pk_samples: [{ pk_visit: "VISIT 1", pk_day: 0, pk_name: "A\u001b[31m\nB", pk_time: "B" }] },
    { pk_samples: [{ pk_visit: "VISIT 1", pk_day: 1, pktpt: "A", pk_time: "B" }] },
    { lab_tests: [lab("A", { lb_lo: "7" })] }, { lab_tests: [lab("A", { lb_lo: 60 })] },
    { lab_tests: [lab("A", { lb_graded: "yes" })] }, { lab_tests: [lab("A"), lab("A", { lb_test_n: 2 })] },
    { lab_tests: [lab("A", { lb_from: 9, lb_ratio_lo: 1, lb_ratio_hi: 2 })] },
  ].map((reference, i) => ({ name: "bad-reference-" + (i + 1), seed: 1, params: {}, reference, error: true })),
  // The fixture: `when` true, false and NULL, and rows that only gsm's names
  // tell apart, then the error paths.
  { name: "fixture", fixture: true, seed: 3, params: {}, gsm: true, as_of: ["2024-01-03", "2024-12-31"] },
  { name: "fixture-no-when", fixture: true, seed: 3, params: { prob: 0.2, n_kids: 0 }, as_of: ["2024-12-31"] },
  { name: "fixture-null-key", fixture: true, seed: 3, params: { mode: 1 }, error: true },
  { name: "fixture-duplicate-key", fixture: true, seed: 3, params: { mode: 2 }, error: true },
  { name: "fixture-max-depth", fixture: true, seed: 3, params: { mode: 3 }, max_depth: 6, error: true },
  // Parameter and seed values: both engines accept or reject each alike.
  ...[
    [{ n_kids: "60" }, true], [{ n_kids: "" }, true], [{ n_kids: true }, true], [{ n_kids: [2] }, true], [{ n_kids: [] }, true], [{ prob: [1, 2] }, true], [{ label: {} }, true], [{ label: { a: 1 } }, true],
    [{ n_kids: 2.5 }, true], [{ n_kids: 3000000000 }, true], [{ prob: "0.5" }, true],
    [{ start_dt: "2024-02-30" }, true], [{ start_dt: "2024/01/05" }, true], [{ start_dt: "2024-1-5" }, true],
    [{ start_dt: 20240105 }, true], [{ label: 5 }, true], [{ label: "ok" }, false], [{ nope: 1 }, true],
    // Names on every JavaScript object, which are not parameters.
    [{ constructor: 1 }, true], [{ toString: 1 }, true], [{ hasOwnProperty: 1 }, true],
  ].map(([params, error], i) => ({ name: "params-" + (i + 1), fixture: true, seed: 1, params, error })),
  // The declared limits of the package's own study: one step outside each, the
  // limit on a sum, and the values of issue 8.
  ...rangeCases(),
  ...[[2 ** 53, false], [2 ** 53 + 2, true], [-(2 ** 53) - 2, true], [1.5, true], ["123456789012345678", false]].map(
    ([seed, error], i) => ({ name: "seed-" + (i + 1), fixture: true, seed, params: {}, error })
  ),
];

// A study file with these parts, and the small protocol as it is named there.
function study(more) {
  return Object.assign(Object.create(null), { format: "study.portfolio/study/1", id: "case-1", origin: "simulated", seed: 3 }, more);
}

// The study files of the tests, already read (tools/config-settings.R).
function keptStudies() {
  const dir = path.join(repo, "tests", "testthat", "fixtures");
  return JSON.parse(fs.readFileSync(path.join(dir, "study_files.json"), "utf8")).map((s) => {
    if (typeof s.document.protocol?.file === "string") s.document.protocol.file = "tests/testthat/fixtures/" + s.document.protocol.file;
    return s;
  });
}

// One case per limit in site/data/engine.json, built from the file so that a
// new parameter is covered. A function, so it can stand above its use.
function rangeCases() {
  const engine = JSON.parse(fs.readFileSync(path.join(repo, "site", "data", "engine.json"), "utf8"));
  const bad = [];
  for (const [nm, d] of Object.entries(engine.params)) {
    if (d.type === "date") bad.push({ [nm]: "1899-12-31" }, { [nm]: "2101-01-01" });
    if (d.type !== "integer" && d.type !== "number") continue;
    const step = d.type === "integer" ? 1 : 0.001;
    bad.push({ [nm]: d.min - step }, { [nm]: d.max + step });
  }
  bad.push({ death_rate: 0.6, dropout_rate: 0.5 }, { death_rate: 0.9 });
  bad.push({ months: 8, enroll_months: 9 }, { enroll_months: 13 }, { study_end: "never" }, { study_end: "last_visit", months: 9 });
  return bad.map((params, i) => ({ name: "range-" + (i + 1), seed: 1, params, error: true }));
}

// --- DuckDB-Wasm in Node --------------------------------------------------
const duckdb = require("@duckdb/duckdb-wasm/blocking");
const dist = path.dirname(require.resolve("@duckdb/duckdb-wasm/dist/duckdb-mvp.wasm"));
const bundles = {
  mvp: { mainModule: path.join(dist, "duckdb-mvp.wasm"), mainWorker: path.join(dist, "duckdb-node-mvp.worker.cjs") },
  eh: { mainModule: path.join(dist, "duckdb-eh.wasm"), mainWorker: path.join(dist, "duckdb-node-eh.worker.cjs") },
};

// The settings the Demo page runs on its connection (site/demo/demo.js,
// DB_SETTINGS) before any workflow SQL, so the engine is checked under them:
// no extension auto-install or auto-load, no file or network access, and the
// configuration locked. r-side.R runs the same statements on the R side.
const DB_SETTINGS = [
  "SET autoinstall_known_extensions = false",
  "SET autoload_known_extensions = false",
  "SET enable_external_access = false",
  "SET lock_configuration = true",
];

async function openDb() {
  const db = await duckdb.createDuckDB(bundles, new duckdb.VoidLogger(), duckdb.NODE_RUNTIME);
  await db.instantiate();
  const conn = db.connect();
  for (const sql of DB_SETTINGS) conn.query(sql);
  return { db, conn, api: wrapConnection(conn) };
}

// --- The digest, the same SQL text on both sides ---------------------------
function quoteIdent(c) {
  return '"' + c.replaceAll('"', '""') + '"';
}

// cols: [{ name, type }]; with a type, each value is cast to it first (used
// for snapshot tables, which R reads into data frames and writes back).
// Each value is written as <length>:<text>, NULL as NULL, so no two rows of
// different values hash alike. With ordered, o is the digest of the row
// hashes in the table's own row order (rowid).
function digestSql(src, cols, ordered = false) {
  const vals = cols.map((c) => {
    const v = c.type ? "CAST(" + quoteIdent(c.name) + " AS " + c.type + ")" : quoteIdent(c.name);
    const t = "CAST(" + v + " AS VARCHAR)";
    return "coalesce(CAST(length(" + t + ") AS VARCHAR) || ':' || " + t + ", 'NULL')";
  });
  return (
    "SELECT count(*) AS n, coalesce(md5(string_agg(h, ',' ORDER BY h)), '-') AS d" +
    (ordered ? ", coalesce(md5(string_agg(h, ',' ORDER BY rid)), '-') AS o" : "") +
    " FROM (SELECT md5(concat_ws('|', " + vals.join(", ") + "))" + " AS h" +
    (ordered ? ", rowid AS rid" : "") + " FROM " + src + ") x"
  );
}

// The column names and types of a table, in order.
function schemaSql(table) {
  return (
    "SELECT count(*) AS n, coalesce(md5(string_agg(column_name || ' ' || data_type, ',' " +
    "ORDER BY ordinal_position)), '-') AS d FROM information_schema.columns WHERE table_name = " +
    "'" + table.replaceAll("'", "''") + "'"
  );
}

// --- JavaScript side ---------------------------------------------------------
const siteEngine = JSON.parse(fs.readFileSync(path.join(repo, "site", "data", "engine.json"), "utf8"));
const fixtureDir = path.join("tools", "parity", "fixture");
const fixtureEngine = JSON.parse(rScript("fixture-engine.R", ""));

// The tables of a snapshot, each with its columns.
const tablesOf = (engine, has, names) =>
  engine.tables.filter((t) => has.includes(t.name)).map((t) => t.gsm + "(" + snapshotColumns(engine, t.name, names) + ")").join(",");

async function jsCase(c) {
  const engine = c.fixture ? fixtureEngine : siteEngine;
  const { conn, api } = await openDb();
  let run;
  let config = c.config;
  const file = config?.protocol?.file;
  // A file that is not there is not read: a protocol in the call stands in for it.
  if (typeof file === "string" && fs.existsSync(path.join(repo, file))) {
    config = { ...config, protocol: { ...config.protocol, file: JSON.parse(fs.readFileSync(path.join(repo, file), "utf8")) } };
  }
  try {
    run = await runStudy(api, engine, { params: c.params, seed: c.seed, maxDepth: c.max_depth ?? 12, reference: c.reference, config,
      protocol: c.protocol ? JSON.parse(fs.readFileSync(c.protocol, "utf8")) : undefined });
  } catch (e) {
    conn.close();
    return { error: e && e.message ? e.message : String(e) };
  }
  const items = [];
  const full = [...tableNames(engine), ...(engine.run_tables || []).map((t) => t.name), ...engine.reference.map((r) => r.name), "params", "event_log"];
  for (const t of full) {
    const cols = (await api.query("SELECT * FROM " + t + " LIMIT 0")).columns.map((name) => ({ name }));
    items.push({ name: t, sql: digestSql(t, cols) });
    items.push({ name: t + " (columns)", sql: schemaSql(t) });
  }
  for (const d of c.as_of || []) {
    const has = await snapshot(run, d);
    for (const names of c.gsm ? ["sim.data", "gsm"] : ["sim.data"]) {
      const label = "snapshot " + d + (names === "gsm" ? " gsm" : "");
      items.push({ name: label + " tables", snapshot: { as_of: d, names }, js: { n: has.length, d: tablesOf(engine, has, names) } });
      for (const tb of engine.tables) {
        if (!has.includes(tb.name)) continue;
        const types = [...tb.columns.filter((x) => !x.internal), ...(names === "gsm" ? tb.only_gsm ?? [] : [])].map((x) => x.type);
        types.push("VARCHAR", "DATE"); // event_id and entered_dt
        const cols = snapshotColumns(engine, tb.name, names).map((name, k) => ({ name, type: types[k] }));
        // The rows in the order the snapshot returns them, as R's data frame.
        await api.exec("CREATE OR REPLACE TEMP TABLE _parity_snap AS " + snapshotSql(engine, tb.name, names));
        const sql = digestSql("_parity_snap", cols, true);
        const r = (await api.query(sql)).rows[0];
        items.push({ name: label + " " + tb.gsm, snapshot: { as_of: d, names, gsm: tb.gsm }, sql, js: r });
      }
    }
  }
  for (const it of items) {
    if (!it.js) it.js = (await api.query(it.sql)).rows[0];
  }
  const trace = run.trace.map((t) => ({
    workflow: t.workflow, batch: t.batch, events: t.events, depth: t.depth, step: t.step,
    kind: t.kind, target: t.target, statement: t.statement, rows: t.rows,
  }));
  const written = c.write ? JSON.parse(JSON.stringify(configOf(run))) : null;
  conn.close();
  return { items, written, trace, notes: run.notes ?? [], elapsed: run.elapsed };
}

// --- R side ------------------------------------------------------------------
function rScript(file, input) {
  const res = spawnSync("Rscript", [path.join(here, file)], {
    cwd: repo,
    input,
    encoding: "utf8",
    maxBuffer: 256 * 1024 * 1024,
  });
  if (res.status !== 0) {
    process.stderr.write(res.stderr || "");
    throw new Error("Rscript " + file + " failed with status " + res.status);
  }
  return res.stdout;
}

function rSide(payload) {
  return JSON.parse(rScript("r-side.R", JSON.stringify(payload)));
}

// --- Compare -------------------------------------------------------------
function same(a, b) {
  return JSON.stringify(a) === JSON.stringify(b);
}

let bad = 0;
const js = [];
for (const c of CASES) js.push(await jsCase(c));
for (const [i, c] of [...CASES.entries()].filter(([, c]) => c.write && c.error !== true)) {
  if (js[i].error) continue;
  CASES.push({ name: c.name + " written and read", params: {}, config: js[i].written, like: i });
  js.push(await jsCase(CASES.at(-1)));
}
const payload = {
  cases: CASES.map((c, i) => ({
    name: c.name, seed: c.seed, params: c.params, max_depth: c.max_depth ?? 12, reference: c.reference ?? {}, protocol: c.protocol ?? null,
    config: c.config ?? null,
    workflows: c.fixture ? fixtureDir : null,
    digests: (js[i].items || []).map((it) => ({ name: it.name, sql: it.sql, snapshot: it.snapshot || null })),
  })),
};
const r = rSide(payload);

const w = Math.max(...js.flatMap((x) => (x.items || []).map((it) => it.name.length)), 24);
for (let i = 0; i < CASES.length; i++) {
  const c = CASES[i];
  const rc = r.cases[i];
  console.log("\ncase " + c.name + " (seed " + JSON.stringify(c.seed) + ", params " + JSON.stringify(c.params) + ")");
  if (!!c.error !== !!(js[i].error || rc.error)) {
    bad++;
    console.log("  " + (c.error ? "should stop with an error but did not" : "stopped with an error") + "  DIFFERENT");
  }
  if (js[i].error || rc.error) {
    // Both must stop, with the same message.
    const ok = !!js[i].error && !!rc.error && rc.error === js[i].error;
    if (!ok) bad++;
    console.log("  " + "stops with an error".padEnd(w) + "  " + (ok ? "equal" : "DIFFERENT"));
    console.log("    R  " + (rc.error ? JSON.stringify(rc.error).slice(0, 300) : "(no error)"));
    console.log("    JS " + (js[i].error ? JSON.stringify(js[i].error).slice(0, 300) : "(no error)"));
    continue;
  }
  console.log("  " + "table".padEnd(w) + "  " + "rows R".padStart(7) + "  " + "rows JS".padStart(7) + "  result");
  for (const it of js[i].items) {
    const rr = rc.digests[it.name];
    const ok = rr && Number(rr.n) === Number(it.js.n) && rr.d === it.js.d && (it.js.o === undefined || rr.o === it.js.o);
    if (!ok) bad++;
    console.log(
      "  " + it.name.padEnd(w) + "  " + String(rr ? rr.n : "-").padStart(7) + "  " +
        String(it.js.n).padStart(7) + "  " + (ok ? "equal" : "DIFFERENT")
    );
  }
  if (c.like !== undefined) {
    const lost = js[i].items.filter((it, k) => !same(it.js, js[c.like].items[k].js));
    bad += lost.length;
    console.log("  " + "rows as before writing".padEnd(w) + "  " + (lost.length ? "DIFFERENT: " + lost.map((it) => it.name).join(", ") : "equal"));
  }
  const nOk = same(rc.notes, js[i].notes);
  if (!nOk) bad++;
  console.log("  " + "notes".padEnd(w) + "  " + String(rc.notes.length).padStart(7) + "  " + String(js[i].notes.length).padStart(7) + "  " + (nOk ? "equal" : "DIFFERENT"));
  const rt = rc.trace;
  const jt = js[i].trace;
  let tOk = rt.length === jt.length;
  let firstDiff = -1;
  for (let k = 0; k < Math.min(rt.length, jt.length); k++) {
    if (!same(rt[k], jt[k])) {
      tOk = false;
      firstDiff = k;
      break;
    }
  }
  if (!tOk) bad++;
  console.log(
    "  " + "trace (statements run)".padEnd(w) + "  " + String(rt.length).padStart(7) + "  " +
      String(jt.length).padStart(7) + "  " + (tOk ? "equal" : "DIFFERENT")
  );
  if (firstDiff >= 0) {
    const a = rt[firstDiff];
    const b = jt[firstDiff];
    const keys = Object.keys(a).filter((k) => !same(a[k], b[k]));
    console.log("    first difference at statement " + (firstDiff + 1) + " (" + a.workflow + ", step " + a.step + "): " + keys.join(", "));
    for (const k of keys) {
      console.log("    R  " + k + ": " + JSON.stringify(a[k]).slice(0, 300));
      console.log("    JS " + k + ": " + JSON.stringify(b[k]).slice(0, 300));
    }
  }
}
console.log("\n" + (r.duckdb ? "R: DuckDB " + r.duckdb + "; " : "") + "JS: DuckDB-Wasm " + (await wasmVersion()));
console.log(bad ? "parity: " + bad + " difference(s)" : "parity: all equal");
process.exit(bad ? 1 : 0);

async function wasmVersion() {
  const { conn, api } = await openDb();
  const v = (await api.query("SELECT version() AS v")).rows[0].v;
  conn.close();
  return v;
}
