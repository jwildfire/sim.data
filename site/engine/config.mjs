// Reads a study file, study.yaml (study.portfolio/study/1), into the settings
// of a study:
//
//   const { id, seed, params, reference, protocol } = configParts(document, engine);
//
// document is the file already read by a YAML or JSON reader, engine the
// parsed engine.json. Use readConfig() of sim.data-engine.mjs, which checks
// the values too, or runStudy(db, engine, { config: document }). R refuses what
// is not plain YAML, such as anchors and tags. This engine gets no YAML and
// cannot see them.
//
// This is ds_config() of R/config.R in JavaScript: it accepts and refuses the
// same files with the same sentences. Change both, and run
// tools/check-config.mjs. One thing differs: this engine opens no files, so
// protocol.file holds the protocol document itself, not a path.
//
// No dependencies.

import { brief, byCodePoint, checkDocument, isReadProtocol, own, isRecord, readProtocol } from "./protocol.mjs";

export const STUDY_FORMAT = "study.portfolio/study/1";
const PARTS = ["format", "id", "origin", "seed", "study", "protocol", "conduct", "findings", "build", "source"];
// The parts that belong to other tools: never looked into.
const OTHERS = ["study", "build", "source"];
export const GROUPS = ["protocol", "conduct", "findings"];

// Settings that study.builder writes and this version cannot follow.
const NOT_YET = ["scores", "arm_effects"];

const called = (name) => (/[^ \t\r\n]/.test(name) ? brief(name) : '""');

// R: plain_date(). A date object, which some YAML readers make of an unquoted
// date, as text.
function plainDate(x) {
  if (!(x instanceof Date) || Number.isNaN(x.getTime())) return x;
  return x.toISOString().replace(".000Z", "Z").replace("T00:00:00Z", "");
}
const plainRow = (row) => {
  if (!isRecord(row)) return row;
  return Object.fromEntries(Object.entries(row).map(([key, x]) => [key, plainDate(x)]));
};

// R: config_head(). What every study file says of itself, checked.
function configHead(config) {
  if (own(config, "format") !== STUDY_FORMAT) throw new Error("This is not a study file of the format " + STUDY_FORMAT + ".");
  const [unknown] = Object.keys(config).filter((key) => !PARTS.includes(key)).sort(byCodePoint);
  if (unknown !== undefined) {
    throw new Error("A study file has no part called " + called(unknown) + ". Its parts are: " + PARTS.join(", ") + ".");
  }
  checkDocument(Object.fromEntries(Object.entries(config).filter(([key]) => !OTHERS.includes(key))), "study file", 10000);
  const origin = own(config, "origin");
  if (origin === "public") throw new Error("sim.data makes simulated data, and this study uses public data.");
  if (origin !== "simulated") throw new Error("The study file must say its origin: simulated or public.");
  const id = plainDate(own(config, "id"));
  if (typeof id !== "string" || !/^[a-z0-9][a-z0-9-]*$/.test(id)) {
    throw new Error("The study file needs an id of lower-case letters, digits and hyphens that starts with a letter or a digit.");
  }
  const seed = plainDate(own(config, "seed") ?? "");
  if (seed === "") throw new Error("A simulated study needs a seed: a whole number or a text.");
  if (typeof seed !== "string" && !Number.isSafeInteger(seed)) {
    throw new Error("The study file's seed must be a whole number or a text. Put a number above " + Number.MAX_SAFE_INTEGER + " in quotes.");
  }
  return { id, seed };
}

// Without `withProtocol` the file's protocol part is not used: its protocol is
// not read, nor are the values of that part.
export function configParts(config, engine, withProtocol = true) {
  const { id, seed } = configHead(config);
  const params = {};
  const reference = {};
  let protocol = null;
  const tables = engine.reference.filter((r) => r.replace);
  const groupOf = (name) => {
    if (name === "file") return "protocol";
    if (Object.hasOwn(engine.params, name)) return engine.params[name].group;
    return tables.find((r) => r.id === name)?.group;
  };
  const given = [];
  for (const part of GROUPS) {
    const x = plainDate(own(config, part) ?? null);
    if (x === null || (Array.isArray(x) && !x.length)) continue;
    if (!isRecord(x)) throw new Error("The study file's " + part + " must be a list of names and values.");
    for (const name of Object.keys(x).sort(byCodePoint)) {
      if (NOT_YET.includes(name)) {
        throw new Error("This version of sim.data does not simulate scores or effects by arm yet, so it cannot run a study file with " +
          part + "." + name + ".");
      }
      const group = groupOf(name);
      if (group === undefined) {
        throw new Error("sim.data has no setting called " + called(name) + ", which the study file gives under " + part + ".");
      }
      if (group !== part) {
        throw new Error("The setting " + name + " belongs under " + group + " in a study file, not under " + part + ".");
      }
    }
    given.push(...Object.entries(x));
  }
  let file = null;
  for (const [name, x] of given) {
    if (name === "file") file = x ?? null;
    else if (Object.hasOwn(engine.params, name)) params[name] = plainDate(x);
    else reference[name] = Array.isArray(x) ? x.map(plainRow) : x;
  }
  const said = params.study_id ?? null;
  if (said !== null && said !== id) {
    throw new Error("The study file's id is " + brief(id) + ", but its protocol.study_id is " +
      (typeof said === "string" ? brief(said) : "not a text") + ". They must be the same.");
  }
  params.study_id = id;
  if (!withProtocol) return withoutProtocolPart({ id, seed, params, reference, protocol: file }, engine);
  if (typeof file === "string") {
    throw new Error("This engine opens no files: give the protocol document itself in protocol.file, already read.");
  }
  if (file !== null) protocol = isReadProtocol(file) ? file : readProtocol(file, engine);
  return { id, seed, params, reference, protocol };
}

// R: without_protocol_part(). A study without its protocol part, with `leftOut`
// when it said anything there. The study's id stays.
export function withoutProtocolPart(config, engine) {
  const isOurs = (name) => name !== "study_id" && engine.params[name].group === "protocol";
  const isTable = (name) => engine.reference.find((r) => r.id === name).group === "protocol";
  const params = Object.fromEntries(Object.entries(config.params).filter(([name]) => !isOurs(name)));
  const reference = Object.fromEntries(Object.entries(config.reference).filter(([name]) => !isTable(name)));
  const leftOut = config.leftOut || config.protocol !== null || Object.keys(params).length < Object.keys(config.params).length ||
    Object.keys(reference).length < Object.keys(config.reference).length;
  return { ...config, params, reference, protocol: null, leftOut };
}
