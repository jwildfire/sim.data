// Check that the two readers of a study file, study.yaml, agree:
// readConfig() (site/engine) and ds_config() (R/config.R). Node 22 or later,
// no installs.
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
import { readConfig } from "../site/engine/sim.data-engine.mjs";

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), "..");
const FIXTURES = path.join(ROOT, "tests/testthat/fixtures");
const engine = JSON.parse(fs.readFileSync(path.join(ROOT, "site/data/engine.json"), "utf8"));

function read(document, folder) {
  try {
    const file = document?.protocol?.file;
    if (typeof file === "string" && fs.existsSync(path.join(folder, file))) {
      document.protocol.file = JSON.parse(fs.readFileSync(path.join(folder, file), "utf8"));
    }
    return { settings: JSON.parse(JSON.stringify(readConfig(document, engine))) };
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
  const r = f.error === undefined ? { settings: f.settings } : { error: f.error };
  const same = isDeepStrictEqual(js, r);
  if (!same) bad++;
  console.log((same ? "equal     " : "DIFFERENT ") + f.file + ": " + (js.error ?? Object.keys(js.settings.params).length + " settings"));
  if (!same) console.log("  JavaScript " + JSON.stringify(js).slice(0, 600) + "\n  R          " + JSON.stringify(r).slice(0, 600));
}
console.log(bad ? "study file check: " + bad + " different" : "study file check: ok");
process.exit(bad ? 1 : 0);
