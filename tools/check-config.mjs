// Check that the two readers of a study file, study.yaml, agree:
// readConfig() (site/engine) and ds_config() (R/config.R), and so do the lists
// of its settings, settingsOf() and ds_settings(). Node 22 or later, no installs.
//
//   node tools/check-config.mjs            the study files in
//       tests/testthat/fixtures: the JavaScript reader must give what is kept
//       in study_files.json. The package's tests hold the R reader to the same
//       file, so this needs no R.
//   node tools/check-config.mjs FILE...    your own study files, YAML or JSON:
//       both readers read each, and must give the same settings or stop with
//       the same message. Needs R and pkgload. JSON is read here; YAML is read
//       by R and handed over, since there is no YAML reader here.
//
// site/data/engine.json must be current (tools/build-site-data.R). Exits 1 on
// any difference.

import fs from "node:fs";
import path from "node:path";
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";
import { configOf, formatDouble, readConfig, referenceTable, resolveParams, setReference, settingsOf } from "../site/engine/sim.data-engine.mjs";
import { readProtocol } from "../site/engine/protocol.mjs";

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), "..");
const FIXTURES = path.join(ROOT, "tests/testthat/fixtures");
const engine = JSON.parse(fs.readFileSync(path.join(ROOT, "site/data/engine.json"), "utf8"));

// A value as R writes it: R's list holds texts, and null for what is absent.
const text = (x) => (typeof x === "number" ? formatDouble(x, 15) : x ?? null);
function listed(document) {
  try {
    return settingsOf(document, engine).map((x) => ({ ...x, value: text(x.value), start: text(x.start), planned: text(x.planned) }));
  } catch (e) {
    return { error: e.message };
  }
}

function read(document, folder) {
  try {
    const file = document?.protocol?.file;
    if (typeof file === "string" && fs.existsSync(path.join(folder, file))) {
      document.protocol.file = JSON.parse(fs.readFileSync(path.join(folder, file), "utf8"));
    }
    return { settings: JSON.parse(JSON.stringify(readConfig(document, engine))), list: listed(document) };
  } catch (e) {
    return { error: e.message };
  }
}

const given = process.argv.slice(2);
let files;
if (given.length) {
  const res = spawnSync("Rscript", [path.join(ROOT, "tools/config-settings.R"), ...given.map((f) => path.resolve(f))], {
    cwd: ROOT, encoding: "utf8", maxBuffer: 256 * 1024 * 1024,
  });
  if (res.status !== 0) throw new Error("Rscript failed: " + res.stderr);
  files = JSON.parse(res.stdout).map((f, i) => ({ ...f, path: path.resolve(given[i]) }));
} else {
  files = JSON.parse(fs.readFileSync(path.join(FIXTURES, "study_files.json"), "utf8"))
    .map((f) => ({ ...f, path: path.join(FIXTURES, f.file) }));
}
if (!files.length) throw new Error("No study files found.");

let bad = 0;
for (const f of files) {
  if (f.path.endsWith(".json")) {
    try {
      f.document = JSON.parse(fs.readFileSync(f.path, "utf8"));
    } catch {
      // R says why, in its own words.
      console.log("not JSON  " + f.file + ": " + f.error);
      continue;
    }
  }
  const js = read(f.document, path.dirname(f.path));
  const r = f.error === undefined ? { settings: f.settings, list: f.list } : { error: f.error };
  const same = isDeepStrictEqual(js, r);
  if (!same) bad++;
  console.log((same ? "equal     " : "DIFFERENT ") + f.file + ": " + (js.error ?? Object.keys(js.settings.params).length + " settings"));
  if (!same && js.list && r.list) {
    for (const [i, x] of Object.entries(js.list)) {
      if (!isDeepStrictEqual(x, r.list[i])) console.log("  " + JSON.stringify(x) + "\n  " + JSON.stringify(r.list[i]));
    }
  }
  if (!same) console.log("  JavaScript " + JSON.stringify(js).slice(0, 600) + "\n  R          " + JSON.stringify(r).slice(0, 600));
}
if (!given.length) {
  // What only a JavaScript caller can hand over: a Map, a Set or bytes, which
  // some YAML readers make, would pass for empty if they were not refused.
  const refused = (what, read, sentence) => {
    let said = "read without a word";
    try {
      read();
    } catch (e) {
      said = e.message;
    }
    if (!sentence.test(said)) bad++;
    console.log((sentence.test(said) ? "refused   " : "DIFFERENT ") + what + ": " + said);
  };
  const study = (more) => ({ format: "study.portfolio/study/1", id: "a", origin: "simulated", seed: 1, ...more });
  const protocol = (more) => ({ format: "study.builder/protocol/1", visits: [{ id: "v1", name: "A", day: 1 }], ...more });
  const odd = /^The (study file|protocol) holds something that is not text, a number, true or false, a list, or names and values, such as a Map or a Set\.$/;
  const map = new Map([["n_sites", 3]]);
  refused("a Map for a part", () => readConfig(study({ conduct: map }), engine), odd);
  refused("a Set for a part", () => readConfig(study({ findings: new Set(["n_sites"]) }), engine), odd);
  refused("a Map for a row", () => readConfig(study({ protocol: { arms: [new Map([["arm_name", "A"]])] } }), engine), odd);
  refused("bytes for a value", () => readConfig(study({ protocol: { phase: new Uint8Array(2) } }), engine), odd);
  refused("a Map in a protocol", () => readProtocol(protocol({ design: new Map([["epochs", []]]) }), engine), odd);
  // One text or one row in many places, as a YAML reader makes of aliases,
  // counts at each.
  const long = Array(5000).fill("A".repeat(9990));
  const activities = Array.from({ length: 190 }, (_, i) => ({ id: "a" + i, name: "Labs", collects: long }));
  const much = /^The (study file|protocol) holds more than 10,000,000 characters, counting each text wherever it stands\.$/;
  refused("a long list in a protocol 190 times", () => readProtocol(protocol({ activities }), engine), much);
  refused("a row with a long name 120,000 times", () => readConfig(study({ protocol: { visit_labs: Array(1.2e5).fill({ ["n".repeat(100)]: 1 }) } }), engine), much);
  refused("a Map for params", () => resolveParams(map, engine.params), /^`params` must be a named list\.$/);
  refused("a Map for reference", () => setReference(engine, map), /^`reference` must be a named list\.$/);
  // Which part of a study file each table and setting stands in.
  const parts = {
    conduct: ["arm_effects", "scores", "site_traits"],
    protocol: ["arms", "lab_tests", "pk_samples", "visit_ecgs", "visit_forms", "visit_labs", "visit_plan", "visit_scores"],
  };
  for (const [part, names] of Object.entries(parts)) {
    const has = engine.reference.filter((r) => r.replace && r.group === part).map((r) => r.id).sort();
    if (!isDeepStrictEqual(has, names)) bad++;
    console.log((isDeepStrictEqual(has, names) ? "equal     " : "DIFFERENT ") + "tables under " + part + ": " + has.join(", "));
  }
  // In JavaScript the list holds numbers as numbers, planned is absent when the
  // protocol does not say it, and the file is left as it was.
  const document = study({ protocol: { file: protocol({ participants: 30 }), phase: "P3" }, conduct: { ae_rate: 0.7 } });
  const before = JSON.stringify(document);
  const list = settingsOf(document, engine);
  const rows = Object.fromEntries(list.map((x) => [x.name, x]));
  const listIs = [
    isDeepStrictEqual(rows.ae_rate, {
      name: "ae_rate", group: "conduct", kind: "setting", label: "Adverse events per participant", unit: "per 30 days",
      value: 0.7, start: 0.5, from: "study file", departs: "default",
    }),
    rows.n_planned.planned === 30, rows.n_participants.value === 40, rows.months.value === null, rows.visit_plan.planned === 1,
    JSON.stringify(document) === before, isDeepStrictEqual(settingsOf(readConfig(document, engine), engine), list),
  ];
  // Numbers that R may read as the same are the same here too.
  for (const [weight, departs] of [[0.9090909090909092, null], [0.909090909090911, "protocol"]]) {
    const x = settingsOf(study({ protocol: { file: protocol({ arms: [{ name: "A", weight: 0.9090909090909091 }] }), arms: [{ arm_name: "A", arm_weight: weight }] } }), engine);
    listIs.push(x.find((r) => r.name === "arms").departs === departs);
  }
  // A protocol says nothing of PK samples, nor of arms when it names none.
  const silent = settingsOf(study({ protocol: { file: protocol({}), arms: [{ arm_name: "A", arm_weight: 1 }], pk_samples: referenceTable(engine, "pk_samples") } }), engine);
  for (const name of ["arms", "pk_samples"]) {
    const x = silent.find((r) => r.name === name);
    listIs.push(x.start === 0 && !("planned" in x) && x.departs === "default");
  }
  if (listIs.includes(false)) bad++;
  console.log((listIs.includes(false) ? "DIFFERENT " : "equal     ") + "the list of settings in JavaScript: " + listIs.join(", "));
  // What departs, by the same cases as in tests/testthat/test-config.R.
  const small = (more) => ({ ...JSON.parse(fs.readFileSync(path.join(FIXTURES, "protocol_small.json"), "utf8")), ...more });
  const rowsOf = (id) => referenceTable(engine, id);
  const none = { visit_forms: [], visit_labs: [], visit_ecgs: [], visit_scores: [] };
  const planned = { visit_plan: "protocol", visit_forms: "protocol", visit_labs: "protocol", visit_ecgs: "protocol" };
  const rate = { ie_violation_rate: 0.05 };
  for (const [what, file, conduct, more, findings, want] of [
    ["a protocol alone", small(), {}, {}, {}, {}],
    ["nothing", null, {}, {}, {}, {}],
    ["the default months over a protocol", small(), { months: 12 }, {}, {}, { months: "default" }],
    ["study_end over a protocol", small(), { study_end: "months" }, {}, {}, { study_end: "default" }],
    ["the default n_participants over a plan", small(), { n_participants: 100 }, {}, {}, { n_participants: "default" }],
    ["the n_participants that a plan needs", small(), { n_participants: 120 }, {}, {}, {}],
    ["n_participants over a plan for too many", small({ participants: 900000 }), { n_participants: 100 }, {}, {}, { n_participants: "default" }],
    ["the default PK samples over a protocol", small(), {}, { pk_samples: rowsOf("pk_samples") }, {}, { pk_samples: "default" }],
    ["the default visits over a protocol", small(), {}, { visit_plan: rowsOf("visit_plan"), ...none }, {}, planned],
    ["the default arms over a protocol without arms", small({ arms: undefined }), {}, { arms: rowsOf("arms") }, {}, { arms: "default" }],
    ["the default area over a protocol without one", small(), {}, { therapeutic_area: "Oncology" }, {}, { therapeutic_area: "default" }],
    ["defaults over a protocol", small(), { dropout_rate: 0.15, screen_fail_rate: 0.25 }, { visit_gap_days: 28 }, rate, {}],
    ["defaults without a protocol", null, { months: 12, study_end: "months", n_participants: 100, enroll_months: 6 },
      { pk_samples: rowsOf("pk_samples"), therapeutic_area: "Oncology" }, rate, {}],
    ["an enrollment cut to the study", null, { months: 3 }, {}, {}, { months: "default" }],
    ["the same enrollment written out", null, { months: 3, enroll_months: 3 }, {}, {}, { months: "default" }],
  ]) {
    const list = settingsOf(study({ protocol: { file, ...more }, conduct, findings }), engine);
    const got = Object.fromEntries(list.filter((x) => x.departs !== null).map((x) => [x.name, x.departs]));
    if (!isDeepStrictEqual(got, want)) bad++;
    console.log((isDeepStrictEqual(got, want) ? "equal     " : "DIFFERENT ") + "what departs with " + what + ": " + JSON.stringify(got));
  }
  // Rows are written there with only the columns that hold something. The
  // sites that outliers picks are in the run's tables, never in a file.
  const given = {
    site_traits: [{ trait_site: 2, ae_factor: 0.3 }, { trait_site: 3, ae_factor: null }],
    scores: [{ score_name: "A", score_base: 4, score_sd: 1 }],
    arm_effects: [{ effect_arm: "Arm A", effect_on: "score", effect_of: "A", effect_add: -1.5 }],
    visit_ecgs: [{ ecg_visit: "VISIT 1" }],
    visit_scores: [{ score_visit: "VISIT 1", score_name: "A" }],
  };
  const written = configOf({
    engine: setReference(engine, given), seed: "1",
    params: { ...Object.fromEntries(Object.entries(engine.params).map(([name, d]) => [name, d.default])), study_id: "a", liver_rate: 0.1, outliers: "many" },
  });
  const read = readConfig(written, engine);
  for (const [name, rows] of Object.entries(given)) {
    const part = name.startsWith("visit_") ? "protocol" : "conduct";
    const kept = isDeepStrictEqual(written[part][name], rows) && isDeepStrictEqual(read.reference[name], rows);
    if (!kept) bad++;
    console.log((kept ? "equal     " : "DIFFERENT ") + name + " written under " + part + " and read again");
  }
  const set = written.conduct.liver_rate === 0.1 && written.conduct.outliers === "many" && read.params.outliers === "many";
  if (!set) bad++;
  console.log((set ? "equal     " : "DIFFERENT ") + "outliers written as the setting");
  // A seed that some readers would not have exactly is written as a text.
  const params = Object.fromEntries(Object.entries(engine.params).map(([name, d]) => [name, d.default]));
  for (const [seed, want] of [["2147483647", 2147483647], ["2147483648", "2147483648"], ["-3000000000", "-3000000000"], ["007", "007"]]) {
    const got = configOf({ engine, seed, params: { ...params, study_id: "a" } }).seed;
    if (got !== want) bad++;
    console.log((got === want ? "equal     " : "DIFFERENT ") + "the seed " + seed + " is written as " + JSON.stringify(got));
  }
}
console.log(bad ? "study file check: " + bad + " different" : "study file check: ok");
process.exit(bad ? 1 : 0);
