// Check that the two protocol readers agree: site/engine/protocol.mjs
// (JavaScript) and ds_protocol() (R/protocol.R). Node 22 or later, no installs.
//
//   node tools/check-protocol.mjs                    the made-up protocols in
//       tests/testthat/fixtures: the JavaScript reader must give the settings
//       kept beside each (protocol_<name>.settings.json). The package's tests
//       hold the R reader to the same files, so this needs no R.
//   node tools/check-protocol.mjs FILE_OR_FOLDER...  your own protocol files
//       (*.protocol.json in a folder): both readers read each, and must give
//       the same settings or stop with the same message. Needs R and pkgload.
//
// site/data/engine.json must be current (tools/build-site-data.R). Exits 1 on
// any difference.

import fs from "node:fs";
import path from "node:path";
import { spawnSync } from "node:child_process";
import { fileURLToPath } from "node:url";
import { isDeepStrictEqual } from "node:util";
import { readProtocol } from "../site/engine/protocol.mjs";

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), "..");
const engine = JSON.parse(fs.readFileSync(path.join(ROOT, "site/data/engine.json"), "utf8"));
const read = (file) => JSON.parse(fs.readFileSync(file, "utf8"));
const settings = (protocol) => {
  try {
    return readProtocol(protocol, engine);
  } catch (e) {
    return { error: e.message };
  }
};

let bad = 0;
function compare(file, js, other, said) {
  const differs = [];
  const walk = (a, b, at) => {
    if (isDeepStrictEqual(a, b)) return;
    if (a && b && typeof a === "object" && typeof b === "object") {
      for (const k of new Set([...Object.keys(a), ...Object.keys(b)])) walk(a[k], b[k], at + "/" + k);
    } else differs.push(at + ": " + JSON.stringify(a) + " in JavaScript, " + JSON.stringify(b) + " " + said);
  };
  walk(js, other, "");
  if (differs.length) bad++;
  const r = js.reference;
  console.log(
    (differs.length ? "DIFFERENT " : "equal     ") + path.basename(file) + ": " +
      (r ? r.visit_plan.length + " visits, " + r.arms.length + " arms, " + r.lab_tests.length + " lab tests, " + js.notes.length + " notes"
        : js.error)
  );
  for (const d of differs.slice(0, 10)) console.log("  " + d);
}

const given = process.argv.slice(2);
if (!given.length) {
  const dir = path.join(ROOT, "tests/testthat/fixtures");
  const files = fs.readdirSync(dir).filter((f) => /^protocol_[a-z]+\.json$/.test(f)).sort();
  if (!files.length) throw new Error("No protocol fixtures found.");
  for (const f of files) {
    const file = path.join(dir, f);
    compare(file, settings(read(file)), read(file.replace(/\.json$/, ".settings.json")), "in the kept settings");
  }
} else {
  const files = given.flatMap((f) =>
    fs.statSync(f).isDirectory()
      ? fs.readdirSync(f).filter((x) => x.endsWith(".protocol.json")).sort().map((x) => path.resolve(f, x))
      : [path.resolve(f)]
  );
  if (!files.length) throw new Error("No protocol files found.");
  const res = spawnSync("Rscript", [path.join(ROOT, "tools/protocol-settings.R"), ...files], {
    cwd: ROOT, encoding: "utf8", maxBuffer: 256 * 1024 * 1024,
  });
  if (res.status !== 0) throw new Error("Rscript failed: " + res.stderr);
  const r = JSON.parse(res.stdout);
  files.forEach((f, i) => compare(f, settings(read(f)), r[i], "in R"));
}
console.log(bad ? "protocol check: " + bad + " different" : "protocol check: ok");
process.exit(bad ? 1 : 0);
