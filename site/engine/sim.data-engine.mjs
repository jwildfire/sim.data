// sim.data engine for JavaScript.
//
// Runs the sim.data workflows on DuckDB, the same way the R package does, so a
// seed and a set of parameters give the same rows in R and in the browser.
// It knows the two step kinds only (Sql and Call). It reads engine.json,
// which tools/build-site-data.R writes from the workflow files; it has no
// YAML parser and no SQL splitter (engine.json carries each Sql step's
// statements already split, exactly as the R engine splits them).
//
// The database is any object with two async methods:
//   query(sql) -> { columns: string[], rows: object[] }
//   exec(sql)  -> number of rows the statement changed (0 when none)
// duckdb-db.mjs gives one for DuckDB-Wasm, in the browser and in Node.
//
// Comments name the R function each part mirrors (R/run.R, R/steps.R,
// R/context.R, R/snapshot.R). When the R side changes, change this too and
// run the parity check in tools/parity/.
//
// No dependencies. All data is simulated.

import { configParts, GROUPS, STUDY_FORMAT, withoutProtocolPart } from "./config.mjs";
import { brief, byCodePoint, isReadProtocol, isRecord, oneLine, readProtocol, storable } from "./protocol.mjs";

const EVENT_COLS = ["event_id", "parent_id", "event_type", "rep"];

// R: step_params and deprecated_step_names in R/workflows.R. The step names
// of datasim 0.1.x (datasim::Sql, datasim::Call) are still accepted;
// the R side rewrites them when it loads the workflows, so
// engine.json normally holds only the new names.
const STEP_KINDS = {
  "sim.data::Sql": "Sql",
  "sim.data::Call": "Call",
  "datasim::Sql": "Sql",
  "datasim::Call": "Call",
};

// "Sql" or "Call" for a step name, or null for a name that is neither.
export function stepKind(name) {
  return Object.hasOwn(STEP_KINDS, name) ? STEP_KINDS[name] : null;
}

// R: sql_quote()
export function sqlQuote(x) {
  return "'" + String(x).replaceAll("'", "''") + "'";
}

// R: format(v, digits = 17, scientific = FALSE) as used by param_literal().
// Up to 17 significant digits, trailing zeros dropped, never in e-notation.
export function formatDouble(v, digits = 17) {
  if (!Number.isFinite(v)) throw new Error("A number parameter must be finite.");
  let s = v.toPrecision(digits);
  if (s.includes("e")) s = expandExponent(s);
  if (s.includes(".")) s = s.replace(/0+$/, "").replace(/\.$/, "");
  return s;
}

function expandExponent(s) {
  const m = /^(-?)(\d)(?:\.(\d+))?e([+-]\d+)$/.exec(s);
  if (!m) return s;
  const [, sign, d0, rest = "", e] = m;
  const digits = d0 + rest;
  const exp = Number(e);
  if (exp >= 0) {
    const whole = digits.padEnd(exp + 1, "0");
    return sign + whole.slice(0, exp + 1) + (whole.length > exp + 1 ? "." + whole.slice(exp + 1) : "");
  }
  return sign + "0." + "0".repeat(-exp - 1) + digits;
}

// R: the seed as text, run$seed in new_run().
export function seedText(seed) {
  if (typeof seed === "number") {
    if (!Number.isInteger(seed)) throw new Error("A numeric `seed` must be a whole number.");
    // Larger numbers are not all exact as doubles, so the same written seed
    // could name different studies in R and in JavaScript.
    if (Math.abs(seed) > 2 ** 53) {
      throw new Error("A numeric `seed` must be at most 2^53 in size; give a larger seed as a string.");
    }
    return formatDouble(seed);
  }
  if (typeof seed === "string") {
    if (!storable(seed)) throw new Error("`seed` holds a character that cannot be stored.");
    if (seed.length > 10000 && [...seed].length > 10000) throw new Error("A text `seed` must be at most 10,000 characters long.");
    return seed;
  }
  throw new Error("`seed` must be one number or one string.");
}

// The params or the reference given to a run. An empty array counts as
// nothing given, as an empty list does in R, where the two are one thing.
function namedList(x, what) {
  if (Array.isArray(x) && !x.length) return {};
  if (!isRecord(x)) throw new Error("`" + what + "` must be a named list.");
  return x;
}

// R: either(). The texts a parameter may be, in words: "a or b", "a, b or c".
function either(x) {
  return x.length < 3 ? x.join(" or ") : x.slice(0, -1).join(", ") + " or " + x.at(-1);
}

// R: resolve_params(). Returns { name: { type, value } } in declared order.
// Accepts and rejects the same values as R, with the same messages: numbers
// must be numbers (not text), finite, and whole for integers; dates must be
// text written YYYY-MM-DD that names a real day; strings must be text. A
// value outside its declared min and max is refused, never moved to the
// nearest limit, and so is a sum of parameters above its max (sums).
export function resolveParams(params, declared, sums = []) {
  params = namedList(params, "params");
  // Own names only: `in` would also find names such as "constructor" or
  // "toString" on the object prototype, which R does not know.
  const unknown = Object.keys(params).filter((k) => !Object.hasOwn(declared, k)).sort(byCodePoint);
  if (unknown.length) throw new Error("Unknown parameter(s): " + brief(unknown.join(", "), 1000) + ". See ds_params().");
  const out = {};
  for (const [nm, d] of Object.entries(declared)) {
    const type = d.type || "string";
    let v = Object.hasOwn(params, nm) ? params[nm] : d.default;
    const none = v === null || v === undefined || (typeof v === "number" && Number.isNaN(v));
    if (none || (typeof v === "object" && !(v instanceof Date) && Object.keys(v).length !== 1)) {
      throw new Error("Parameter " + nm + " must be one value.");
    }
    if (type === "integer") {
      if (typeof v !== "number" || !Number.isInteger(v) || Math.abs(v) > 2147483647) {
        throw new Error("Parameter " + nm + " must be a whole number (at most 2147483647 in size).");
      }
    } else if (type === "number") {
      if (typeof v !== "number" || !Number.isFinite(v)) {
        throw new Error("Parameter " + nm + " must be a finite number.");
      }
    } else if (type === "date") {
      if (!isIsoDate(v)) throw new Error("Parameter " + nm + " must be a date (YYYY-MM-DD).");
    } else if (type === "string") {
      if (typeof v !== "string") throw new Error("Parameter " + nm + " must be a string.");
      if (!storable(v)) throw new Error("Parameter " + nm + " holds a character that cannot be stored.");
      if (d.values && !d.values.includes(v)) throw new Error("Parameter " + nm + " must be " + either(d.values) + ".");
    } else {
      throw new Error("Parameter " + nm + " has unknown type '" + type + "'.");
    }
    const problem = rangeProblem(v, d.min, d.max);
    if (problem) throw new Error("Parameter " + nm + " " + problem);
    out[nm] = { type, value: v };
  }
  const isGiven = (nm) => Object.hasOwn(params, nm);
  const isWorkedOut = (nm) => workedOut(declared[nm], (other) => out[other].value);
  for (const [nm, d] of Object.entries(declared)) {
    if (isGiven(nm) && isWorkedOut(nm)) {
      const [[other, value]] = Object.entries(d.work_out.when);
      throw new Error("Parameter " + nm + " is worked out when " + other + " is " + value + ", so give one of the two, not both.");
    }
    // A default is cut to the other parameter; a value given is not moved.
    const most = d.at_most;
    if (!most || !out[most] || isWorkedOut(most) || out[nm].value <= out[most].value) continue;
    if (isGiven(nm)) {
      throw new Error("Parameter " + nm + " (" + out[nm].value + ") must be at most " + most + " (" + out[most].value + ").");
    }
    out[nm].value = out[most].value;
  }
  for (const s of sums) {
    // The margin keeps shares such as 0.7 and 0.3 from failing on rounding.
    if (s.params.reduce((a, nm) => a + out[nm].value, 0) > s.max + 1e-9) {
      throw new Error("Parameters " + s.params.join(" and ") + " must add up to at most " + s.max + ".");
    }
  }
  return out;
}

// R: is_worked_out(). Whether the parameter declared as `d` is worked out by
// its SELECT, given the values of the others (valueOf).
function workedOut(d, valueOf) {
  if (!d.work_out) return false;
  const [[other, value]] = Object.entries(d.work_out.when);
  return valueOf(other) === value;
}

// R: over_params(). The parameters `given` over those of `base`. The last one
// to speak of the study's length decides it.
function overParams(base, given, declared) {
  const out = { ...base, ...given };
  for (const [nm, d] of Object.entries(declared)) {
    if (!d.work_out) continue;
    const [[other, value]] = Object.entries(d.work_out.when);
    if (Object.hasOwn(given, nm) && !Object.hasOwn(given, other)) delete out[other];
    if (!Object.hasOwn(given, nm) && Object.hasOwn(given, other) && given[other] === value) delete out[nm];
  }
  return out;
}

// R: range_problem(). What is wrong with a value outside its limits (either
// may be missing), or null. Dates are text YYYY-MM-DD, which sorts by day.
export function rangeProblem(v, min, max) {
  const lo = min !== null && min !== undefined;
  const hi = max !== null && max !== undefined;
  if ((!lo || v >= min) && (!hi || v <= max)) return null;
  if (!hi) return "must be at least " + min + ".";
  if (!lo) return "must be at most " + max + ".";
  return "must be from " + min + " to " + max + ".";
}

// R: parse_date_param(). Text YYYY-MM-DD that names a real day.
function isIsoDate(v) {
  if (typeof v !== "string" || !/^\d{4}-\d{2}-\d{2}$/.test(v)) return false;
  const t = Date.parse(v + "T00:00:00Z");
  return !Number.isNaN(t) && new Date(t).toISOString().slice(0, 10) === v;
}

// R: param_literal()
function paramLiteral({ type, value }) {
  if (type === "date") return "CAST(" + sqlQuote(value) + " AS DATE)";
  if (type === "integer") return "CAST(" + value + " AS INTEGER)";
  if (type === "number") return "CAST(" + formatDouble(value) + " AS DOUBLE)";
  return sqlQuote(value);
}

// R: bind_ev() in R/context.R
async function bindEv(db, table) {
  await db.exec("CREATE OR REPLACE TEMP VIEW ev AS SELECT * FROM " + table);
}

async function columnsOf(db, from) {
  return (await db.query("SELECT * FROM " + from + " LIMIT 0")).columns;
}

// R: load_macros()
async function loadMacros(db, engine, seed) {
  const s = seed.replaceAll("'", "''");
  // A function, so that $ signs in the seed are not read as a pattern.
  for (const st of engine.macro_statements) await db.exec(st.replaceAll("{{seed}}", () => s));
}

// R: set_reference() and reference_rows() in R/reference.R. The engine data
// with other rows in the reference tables named:
//   { visit_forms: [{ form_visit: "Screening", form: "VISIT" }, ...], ... }
// Accepts and rejects the same rows as R, with the same messages.
export function setReference(engine, reference) {
  if (reference === null || reference === undefined) return engine;
  reference = namedList(reference, "reference");
  if (Object.hasOwn(reference, "")) throw new Error("`reference` must be a named list.");
  const all = engine.reference.map((r) => r.id);
  const open = engine.reference.filter((r) => r.replace).map((r) => r.id);
  // Names in one order and tables in the package's, so that both engines name
  // the same one when several are wrong.
  const given = Object.keys(reference).sort(byCodePoint);
  const lost = given.find((id) => !all.includes(id));
  if (lost !== undefined) throw new Error("There is no reference table named " + brief(lost) + ".");
  const fixed = given.find((id) => !open.includes(id));
  if (fixed !== undefined) {
    throw new Error("The rows of reference table " + fixed + " are fixed. You can replace: " + open.join(", ") + ".");
  }
  const rows = new Map();
  for (const ref of engine.reference) {
    if (Object.hasOwn(reference, ref.id)) rows.set(ref.id, referenceRows(reference[ref.id], ref));
  }
  if (!rows.size) return engine;
  return {
    ...engine,
    reference: engine.reference.map((r) => (rows.has(r.id) ? { ...r, rows: rows.get(r.id) } : r)),
  };
}

function referenceRows(given, ref) {
  const where = "Reference table " + ref.id;
  const named = (r) => isRecord(r) && Object.keys(r).length > 0 && !Object.hasOwn(r, "");
  if (!Array.isArray(given) || !given.every(named)) {
    throw new Error(where + " must be a data frame or a list of rows, each with named values.");
  }
  if (!given.length) return [];
  const cols = ref.columns.map((c) => c.name);
  const have = [...new Set(given.flatMap((r) => Object.keys(r)))];
  const [unknown] = have.filter((c) => !cols.includes(c)).sort(byCodePoint);
  if (unknown !== undefined) throw new Error(where + " has no column named " + brief(unknown) + ".");
  for (const c of ref.columns) {
    if (!have.includes(c.name) && !c.optional && !c.number_rows) {
      throw new Error(where + " needs the column " + c.name + ".");
    }
  }
  return given.map((r, i) =>
    ref.columns.map((c) => {
      if (c.number_rows && !have.includes(c.name)) return String(i + 1);
      return referenceValue(Object.hasOwn(r, c.name) ? r[c.name] : null, c, where + ", row " + (i + 1) + ": ");
    })
  );
}

function referenceValue(v, col, where) {
  if (v === null || v === undefined) return null;
  const bad = (what) => {
    throw new Error(where + col.name + " must be " + what + ".");
  };
  switch (col.type) {
    case "INTEGER":
      if (typeof v !== "number" || !Number.isInteger(v) || Math.abs(v) > 2147483647) bad("a whole number");
      return String(v);
    case "DOUBLE":
      if (typeof v !== "number" || !Number.isFinite(v)) bad("a number");
      return formatDouble(v);
    case "BOOLEAN":
      if (typeof v !== "boolean") bad("true or false");
      return v ? "true" : "false";
    case "DATE":
      if (!isIsoDate(v)) bad("a date (YYYY-MM-DD)");
      return v;
    case "VARCHAR":
      if (typeof v !== "string") bad("text");
      if (!storable(v)) throw new Error(where + col.name + " holds a character that cannot be stored.");
      return v;
    default:
      return bad("left out: columns of type " + col.type + " cannot be set");
  }
}

// R: ds_reference(). The rows of one reference table, as objects that
// runStudy() takes back in `reference`.
export function referenceTable(engine, id) {
  const ref = engine.reference.find((r) => r.id === id);
  if (!ref) throw new Error("There is no reference table named " + id + ".");
  const value = (x, type) => {
    if (x === null) return null;
    if (type === "INTEGER" || type === "DOUBLE") return Number(x);
    return type === "BOOLEAN" ? String(x).toLowerCase() === "true" : x;
  };
  return ref.rows.map((r) => Object.fromEntries(ref.columns.map((c, i) => [c.name, value(r[i], c.type)])));
}

// R: work_out_params(). A parameter that declares `work_out` is worked out
// by its SELECT when the parameter named in `when` has the value given there.
async function workOutParams(run, declared) {
  for (const [nm, d] of Object.entries(declared)) {
    if (!workedOut(d, (other) => run.params[other])) continue;
    const type = d.type === "integer" ? "INTEGER" : "DOUBLE";
    await run.db.exec("UPDATE params SET " + nm + " = CAST((" + d.work_out.sql + ") AS " + type + ")");
    run.params[nm] = (await run.db.query("SELECT " + nm + " AS v FROM params")).rows[0].v;
  }
}

// R: check_reference(). The first problem the tables' checks find stops the run.
async function checkReference(db, engine) {
  for (const ref of engine.reference) {
    for (const sql of ref.checks || []) {
      const { columns, rows } = await db.query(sql);
      if (rows.length) throw new Error(brief(rows[0][columns[0]], 1000));
    }
  }
}

// R: study_notes(). What the study says about its settings.
async function studyNotes(db, engine) {
  const out = [];
  for (const sql of engine.notes || []) {
    const { columns, rows } = await db.query(sql);
    out.push(...rows.map((r) => oneLine(r[columns[0]])));
  }
  return out;
}

// R: create_tables()
async function createTables(db, engine) {
  await db.exec(
    "CREATE TABLE event_log (seq BIGINT, event_id VARCHAR, parent_id VARCHAR, " +
      "event_type VARCHAR, workflow VARCHAR, event_dt DATE)"
  );
  for (const tb of engine.tables) {
    const cols = tb.columns.map((c) => c.name + " " + c.type);
    await db.exec(
      "CREATE TABLE " + tb.name + " (" + [...cols, "event_id VARCHAR", "entered_dt DATE"].join(", ") + ")"
    );
  }
  // Tables of the run, not of the study: no snapshot has them.
  for (const tb of engine.run_tables || []) {
    const cols = tb.columns.map((c) => c.name + " " + c.type);
    await db.exec("CREATE TABLE " + tb.name + " (" + [...cols, "event_id VARCHAR"].join(", ") + ")");
  }
  for (const ref of engine.reference) {
    const cols = ref.columns.map((c) => c.name + " " + c.type);
    await db.exec("CREATE TABLE " + ref.name + " (" + cols.join(", ") + ")");
    if (ref.rows.length) {
      const rows = ref.rows.map(
        (r) =>
          "(" +
          r
            .map((x, i) => (x === null ? "NULL" : "CAST(" + sqlQuote(x) + " AS " + ref.columns[i].type + ")"))
            .join(", ") +
          ")"
      );
      await db.exec("INSERT INTO " + ref.name + " VALUES " + rows.join(", "));
    }
  }
}

// R: new_run(). The database must be empty of the run's tables.
// values: the parameters as resolveParams() gives them.
async function newRun(db, engine, values, { seed = 1, maxDepth = 12, onProgress = null } = {}) {
  const root = engine.root;
  const run = {
    db,
    engine,
    root,
    seed: seedText(seed),
    params: Object.fromEntries(Object.entries(values).map(([k, v]) => [k, v.value])),
    maxDepth,
    trace: [],
    evCounter: 0,
    events: 0,
    rows: 0,
    onProgress,
    t0: now(),
    elapsed: null,
  };
  await loadMacros(db, engine, run.seed);
  await createTables(db, engine);
  const lit = Object.entries(values).map(([nm, v]) => paramLiteral(v) + " AS " + nm);
  await db.exec("CREATE TABLE params AS SELECT " + (lit.length ? lit.join(", ") : "1 AS no_params"));
  // The checks come first: they are what says that a plan cannot be followed.
  await checkReference(db, engine);
  await workOutParams(run, engine.params || {});
  return run;
}

function now() {
  return typeof performance !== "undefined" ? performance.now() : Date.now();
}

function progress(run, workflow, depth) {
  if (typeof run.onProgress !== "function") return;
  run.onProgress({
    workflow,
    depth,
    events: run.events,
    rows: run.rows,
    seconds: (now() - run.t0) / 1000,
  });
}

// R: ds_config(). A study file, study.yaml, as a parsed document, read into
// { id, seed, params, reference, protocol } and checked. runStudy() does it by
// itself for its option `config`.
const readHere = new WeakSet();
export function readConfig(document, engine) {
  if (typeof document === "object" && document !== null && readHere.has(document)) return document;
  const config = configParts(document, engine);
  // Every value is checked now, so that a file is refused when it is read.
  studySettings(engine, { config }, false);
  readHere.add(config);
  return config;
}

// R: ds_settings(). What a study file sets, as one list: a row for each
// parameter of engine.params, then for each table of settings in
// engine.reference:
//   name, group, label, unit; kind: "setting" or "table";
//   value: what a run is given, null for a `months` that only the run works out,
//     the number of rows for a table, without those that `outliers` adds;
//     where n_planned is 0 or a text such as phase is empty, the run fills it in;
//   start: the same with this one setting taken out of the file;
//   from: "study file", "protocol", "default" or "worked out";
//   planned: what the protocol says; absent when it does not say it, as always
//     for study_id, study_end and pk_samples;
//   departs: null when value is start; else "protocol" when the protocol says
//     another value, "default" when nothing is planned, whatever the default is.
// document is a parsed study file, or what readConfig() returned.
export function settingsOf(document, engine) {
  const config = readConfig(document, engine);
  const { protocol } = config;
  const declared = engine.params || {};
  const study = studySettings(engine, { config });
  const overProtocol = (params) => overParams(protocol?.params ?? {}, params, declared);
  const given = overProtocol(config.params);
  const isWorkedOut = (name, values) => workedOut(declared[name], (other) => values[other].value);

  const without = (name) => {
    const { [name]: _, ...rest } = config.params;
    const left = overProtocol(rest);
    let values;
    try {
      values = resolveParams(left, declared, engine.param_sums || []);
    } catch {
      // What is left may not go together, such as an enrollment longer than the study.
      return left[name] ?? declared[name].default;
    }
    if (isWorkedOut(name, values)) return null;
    if (name !== "n_participants" || protocol === null) return values[name].value;
    try {
      return plannedSize(values, declared[name].max).n;
    } catch {
      return null;
    }
  };
  const settings = Object.entries(declared).map(([name, d]) => {
    const set = Object.hasOwn(config.params, name);
    const value = isWorkedOut(name, study.values) ? null : study.values[name].value;
    // A study file cannot do without its id.
    const start = set && name !== "study_id" ? without(name) : value;
    // The name of a protocol is not the study's id, it does not say what ends the
    // study, and an empty text says nothing.
    const planned = name === "study_id" || name === "study_end" ? undefined : protocol?.params[name] || undefined;
    const sized = name === "n_participants" && protocol !== null && study.values.n_planned.value > 0;
    const from = set ? "study file" : Object.hasOwn(given, name) ? "protocol" : same(value, d.default) && !sized ? "default" : "worked out";
    const changed = value !== null && !same(value, start);
    return {
      name, group: d.group, kind: "setting", label: d.label ?? null, unit: d.unit ?? null, value, start, from,
      ...(planned !== undefined && { planned }), departs: !changed ? null : planned === undefined ? "default" : "protocol",
    };
  });
  const byProtocol = setReference(engine, protocol?.reference);
  const tables = engine.reference.filter((r) => r.replace).map((r) => {
    const value = referenceTable(study.engine, r.id);
    const start = referenceTable(byProtocol, r.id);
    const byPlan = protocol !== null && Object.hasOwn(protocol.reference, r.id);
    // A protocol without arms says nothing of them, and none has PK samples.
    const planned = byPlan && (start.length > 0 || (r.id !== "arms" && r.id !== "pk_samples"));
    const changed = !sameRows(value, start);
    return {
      name: r.id, group: r.group, kind: "table", label: r.label ?? null, unit: null, value: value.length, start: start.length,
      from: Object.hasOwn(config.reference, r.id) ? "study file" : byPlan ? "protocol" : "default",
      ...(planned && { planned: start.length }),
      departs: !changed ? null : planned ? "protocol" : "default",
    };
  });
  return [...settings, ...tables];
}

// R: same_values() and same_rows(). R reads a long number a little off.
const same = (a, b) => (typeof a === "number" && typeof b === "number" ? Math.abs(a - b) <= 1e-15 * Math.abs(b) : a === b);
const sameRows = (a, b) => a.length === b.length && a.every((row, i) => Object.keys(row).every((name) => same(row[name], b[i][name])));

// R: ds_write_config(). The study of a run as a study file: a plain object, to
// be written as JSON or YAML, with every setting and every table in full.
// Running it gives the same study. It lacks the parts `study` and `build`,
// which other tools ask for. `months` is left out when study_end works it out.
export function configOf(run) {
  const { engine, params } = run;
  const id = params.study_id;
  if (typeof id !== "string" || !/^[a-z0-9][a-z0-9-]*$/.test(id)) {
    const like = String(id ?? "").replace(/[A-Z]/g, (c) => c.toLowerCase()).replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "");
    throw new Error("A study file's id has only lower-case letters, digits and hyphens, and this study's is " + brief(id ?? "missing") +
      ". Run it with another study_id" + (like ? ", such as " + brief(like) : "") + ".");
  }
  // A larger number stays a text, which some readers need to have it exactly;
  // it draws the same.
  const seed = /^(0|-?[1-9]\d{0,9})$/.test(run.seed) && Math.abs(Number(run.seed)) <= 2147483647 ? Number(run.seed) : run.seed;
  const document = { format: STUDY_FORMAT, id, origin: "simulated", seed };
  for (const part of GROUPS) {
    document[part] = {};
    for (const [nm, d] of Object.entries(engine.params)) {
      if (nm !== "study_id" && d.group === part && !workedOut(d, (other) => params[other])) document[part][nm] = params[nm];
    }
    for (const ref of engine.reference.filter((r) => r.replace && r.group === part)) {
      const rows = referenceTable(engine, ref.id);
      const empty = ref.columns.filter((c) => c.optional && rows.every((r) => r[c.name] === null)).map((c) => c.name);
      for (const r of rows) for (const name of empty) delete r[name];
      document[part][ref.id] = rows;
    }
  }
  return document;
}

// R: study_settings(). The settings of a study from what it is given, the
// last to speak winning: the defaults, the protocol, the study file (config),
// then params and reference. A protocol given beside a study file stands in for
// the file's whole protocol part: the protocol, settings and tables there.
function studySettings(shipped, { params = {}, reference = {}, protocol = null, config = null }, sized = true) {
  const declared = shipped.params || {};
  const notes = [];
  const standsIn = config !== null && protocol !== null;
  const said = params;
  if (standsIn) {
    config = withoutProtocolPart(config, shipped);
    if (config.leftOut) {
      notes.push("The protocol given in the call stands in for the study file's whole protocol part: " +
        "the protocol file it names, and every setting and table there.");
    }
  }
  if (config !== null) {
    protocol ??= config.protocol;
    params = overParams(config.params, namedList(params, "params"), declared);
    reference = { ...config.reference, ...namedList(reference ?? {}, "reference") };
  }
  if (protocol !== null) {
    const p = isReadProtocol(protocol) ? protocol : readProtocol(protocol, shipped);
    params = overParams(p.params, namedList(params, "params"), declared);
    reference = { ...p.reference, ...namedList(reference ?? {}, "reference") };
    notes.push(...p.notes);
  }
  const engine = setReference(shipped, reference);
  const values = resolveParams(params, declared, engine.param_sums || []);
  if (protocol !== null) {
    if (sized && !Object.hasOwn(params, "n_participants")) {
      const size = plannedSize(values, declared.n_participants.max);
      values.n_participants.value = size.n;
      notes.push(size.note);
    }
    if (standsIn) {
      // What the file says of the size and the length still holds, and the
      // protocol's own notes say otherwise.
      const fromFile = (nm) => [config.params, params].every((x) => Object.hasOwn(x, nm)) && !Object.hasOwn(said, nm);
      if (fromFile("n_participants")) notes.push("The study file sets n_participants, so " + values.n_participants.value + " are screened.");
      const set = ["months", "study_end"].find(fromFile);
      if (set && !Object.hasOwn(said, "months") && values.study_end.value === "months") {
        notes.push("The study file sets " + set + ", so the study ends at " + values.months.value +
          " months, also when the protocol's last visit is later.");
      }
    }
    const on = Object.entries(values).filter(([nm, v]) => declared[nm].group === "findings" && typeof v.value === "number" && v.value > 0);
    if (on.length) {
      notes.push("Errors planted on purpose, each of which 0 turns off: " +
        on.map(([nm, v]) => nm + " " + formatDouble(v.value, 15)).join(", ") + ".");
    }
  }
  return { engine, values, notes };
}

// R: planned_size(). How many a study with a protocol screens when it is not
// told: as many as enroll the number planned, on average.
function plannedSize(values, most) {
  const planned = values.n_planned.value;
  const rate = values.screen_fail_rate.value;
  if (planned === 0) {
    const n = values.n_participants.value;
    return { n, note: "The study has no planned number of participants, so " + n + " are screened." };
  }
  const own = " Give n_participants, the number to screen.";
  if (rate === 1) {
    throw new Error("With a screen_fail_rate of 1 nobody is enrolled, so the " + planned + " participants planned cannot be reached." + own);
  }
  // The margin keeps 90 / (1 - 0.1) at 100 whatever the rounding.
  const n = Math.ceil((planned / (1 - rate)) * (1 - 1e-9));
  const share = formatDouble(rate, 15);
  if (n > most) {
    throw new Error("To enroll the " + planned + " participants planned at a screen_fail_rate of " + share + ", " + formatDouble(n, 15) +
      " would have to be screened, and the most is " + most + "." + own);
  }
  return { n, note: planned + " participants are planned, and a share of " + share + " fails screening, so " + n + " are screened. " +
    "That enrolls about the number planned: a few more or fewer, by chance." };
}

// R: ds_run(). Simulates a study and returns the run (keep it for snapshot()).
// options: params, seed, reference (rows for reference tables, as for
// setReference), protocol (a parsed protocol file, or the very object that
// readProtocol() returned, not a copy of it), config (a parsed study file,
// study.yaml, or what readConfig() returned: a whole study, its seed
// included), maxDepth, onProgress.
// What wins, from the last to the first: params, reference and seed; the
// settings and tables of the study file; the protocol; the defaults. A
// protocol given here stands in for the study file's whole protocol part: its
// protocol.file, and every setting and table there.
export async function runStudy(db, engine, options = {}) {
  const protocol = options.protocol ?? null;
  let config = options.config ?? null;
  // Beside a protocol the file's own is not read, so it may be missing.
  if (config !== null && !readHere.has(config)) {
    config = protocol === null ? readConfig(config, engine) : configParts(config, engine, false);
  }
  const study = studySettings(engine, { ...options, protocol, config });
  const run = await newRun(db, study.engine, study.values, { ...options, seed: options.seed === undefined ? config?.seed : options.seed });
  run.notes = [...study.notes, ...(await studyNotes(db, study.engine))];
  const root = run.root;
  const dt = "start_dt" in run.params ? "CAST(start_dt AS DATE)" : "CAST(NULL AS DATE)";
  await db.exec(
    "CREATE TEMP TABLE _ev_root AS SELECT " +
      sqlQuote(root) + " AS event_id, CAST(NULL AS VARCHAR) AS parent_id, " +
      sqlQuote(root) + " AS event_type, CAST(1 AS INTEGER) AS rep, " +
      dt + " AS event_dt, * FROM params"
  );
  await db.exec(
    "INSERT INTO event_log SELECT 1, event_id, parent_id, event_type, " +
      sqlQuote(root) + ", event_dt FROM _ev_root"
  );
  run.events = 1;
  run.t0 = now();
  await runWorkflowIn(run, root, "_ev_root", 1, [root], 1, true);
  run.elapsed = (now() - run.t0) / 1000;
  progress(run, null, 0);
  return run;
}

// R: run_workflow_in() in R/context.R. workr runs the steps in file order;
// here a plain loop does.
async function runWorkflowIn(run, id, evTable, depth, chain, nEvents, trace) {
  const wf = run.engine.workflows[id];
  if (!wf) throw new Error("Unknown workflow: " + id);
  const frame = { run, wf, workflow: id, evTable, nEvents, depth, chain, trace };
  await bindEv(run.db, evTable);
  if (trace) progress(run, id, depth);
  for (const st of wf.steps || []) {
    const kind = stepKind(st.name);
    if (kind === "Sql") await sqlStep(frame, st);
    else if (kind === "Call") await callStep(frame, st);
    else throw new Error("Workflow '" + id + "': unknown step " + st.name);
  }
}

function addTrace(frame, step, kind, target, statement, rows) {
  if (!frame.trace) return;
  const run = frame.run;
  run.trace.push({
    seq: run.trace.length + 1,
    workflow: frame.workflow,
    batch: frame.evTable,
    events: frame.nEvents,
    depth: frame.depth,
    step,
    kind,
    target: target ?? null,
    statement,
    rows,
  });
}

// R: eval_when()
async function evalWhen(run, when, frame, step) {
  let res;
  try {
    res = await run.db.query("SELECT CAST((" + when + ") AS BOOLEAN) AS v FROM params");
  } catch (e) {
    throw new Error("`when` failed in workflow '" + frame.workflow + "', step '" + step + "': " + msg(e));
  }
  return res.rows.length > 0 && res.rows[0].v === true;
}

function msg(e) {
  return e && e.message ? e.message : String(e);
}

// R: Sql() in R/steps.R
async function sqlStep(frame, st) {
  const run = frame.run;
  const step = st.output;
  const p = st.params || {};
  if (p.when != null && !(await evalWhen(run, p.when, frame, step))) {
    addTrace(frame, step, "Sql", null, "-- skipped: when " + p.when, 0);
    return 0;
  }
  let total = 0;
  for (const s of st.statements || []) {
    let n;
    try {
      n = await run.db.exec(s);
    } catch (e) {
      throw new Error(
        "SQL failed in workflow '" + frame.workflow + "', step '" + step + "' (chain " +
          frame.chain.join(" > ") + "):\n" + msg(e) + "\n\nStatement:\n" + s
      );
    }
    addTrace(frame, step, "Sql", null, s, n);
    total += n;
  }
  // The rows of the study: a table kept with the run does not count, nor do
  // the rows of site_traits that outliers adds.
  if (frame.trace && run.engine.tables.some((t) => t.leaf === frame.workflow)) run.rows += total;
  return total;
}

// R: call_sql() in R/steps.R. Builds the statement that makes the callee's
// event table; the text is the same as the R engine's.
async function callSql(db, tbl, { as = null, where = null, rep = null, with: withMap = null, from = null, key = null }) {
  const parentCols = await columnsOf(db, "ev");
  const inherited = parentCols.filter((c) => !EVENT_COLS.includes(c));

  let fromCols = [];
  let fromSel = null;
  if (from != null) {
    const parts = from.trim().split(/\s+/).filter((x) => x.toLowerCase() !== "as");
    fromCols = await columnsOf(db, parts[0]);
    const taken = [...parentCols, ...EVENT_COLS, "parent_rep"];
    const clash = [...new Set(fromCols.filter((c) => taken.includes(c)))];
    if (clash.length) {
      throw new Error("columns of `from` (" + from + ") clash with event columns: " + clash.join(", "));
    }
    fromSel = parts[parts.length - 1] + ".*";
  }

  let idSql, parentSql, typeSql;
  if (as == null) {
    idSql = "ev.event_id";
    parentSql = "ev.parent_id";
    typeSql = "ev.event_type";
  } else {
    idSql = "ev.event_id || '/' || " + sqlQuote(as) + " || ':' || CAST((" + (key ?? "_ds_rep.rep") + ") AS VARCHAR)";
    parentSql = "ev.event_id";
    typeSql = sqlQuote(as);
  }
  const repSql =
    rep == null
      ? "(SELECT 1 AS rep) _ds_rep"
      : "LATERAL (SELECT unnest(range(1, CAST((" + rep + ") AS BIGINT) + 1)) AS rep) _ds_rep";
  const innerSel = [
    ...(inherited.length ? ["ev.* EXCLUDE (event_id, parent_id, event_type, parent_rep)"] : []),
    ...(fromSel ? [fromSel] : []),
    idSql + " AS event_id",
    parentSql + " AS parent_id",
    typeSql + " AS event_type",
    "CAST(_ds_rep.rep AS INTEGER) AS rep",
  ];
  const inner =
    "  SELECT " + innerSel.join(",\n         ") +
    "\n  FROM (SELECT * EXCLUDE (rep), rep AS parent_rep FROM ev) ev" +
    (from != null ? ",\n       " + from : "") +
    ",\n       " + repSql;

  const cols = [...inherited, ...fromCols, ...EVENT_COLS];
  const replace = [];
  const added = [];
  for (const [nm, expr] of Object.entries(withMap || {})) {
    (cols.includes(nm) ? replace : added).push("(" + expr + ") AS " + nm);
  }
  let outerSel = "ev.*" + (replace.length ? " REPLACE (" + replace.join(", ") + ")" : "");
  outerSel = [outerSel, ...added].join(",\n       ");
  const sql =
    "CREATE TEMP TABLE " + tbl + " AS\n" +
    "SELECT " + outerSel + "\n" +
    "FROM (\n" + inner + "\n) ev" +
    (where != null ? "\nWHERE " + where : "");
  // The inner select (one row per new event, before `where`), for the NULL
  // key check.
  return { sql, inner };
}

// R: null_key_sql()
function nullKeySql(inner) {
  return (
    "SELECT count(*) FILTER (WHERE event_id IS NULL) AS nul, count(*) AS n FROM (\n" +
    inner + "\n) ev"
  );
}

// R: Call() in R/steps.R
async function callStep(frame, st) {
  const run = frame.run;
  const db = run.db;
  const step = st.output;
  const p = st.params || {};
  const workflow = p.workflow;
  if (p.when != null && !(await evalWhen(run, p.when, frame, step))) {
    addTrace(frame, step, "Call", workflow, "-- skipped: when " + p.when, 0);
    return 0;
  }
  const depth = frame.depth + 1;
  const chain = [...frame.chain, workflow];

  run.evCounter += 1;
  const tbl = "_ev_" + run.evCounter;
  let sql, inner;
  try {
    ({ sql, inner } = await callSql(db, tbl, {
      as: p.as ?? null, where: p.where ?? null, rep: p.repeat ?? null,
      with: p.with ?? null, from: p.from ?? null, key: p.key ?? null,
    }));
  } catch (e) {
    throw new Error("Call of '" + workflow + "' in workflow '" + frame.workflow + "', step '" + step + "': " + msg(e));
  }
  const failed = (e) =>
    new Error(
      "Call of '" + workflow + "' failed in workflow '" + frame.workflow + "', step '" + step +
        "' (chain " + frame.chain.join(" > ") + "):\n" + msg(e) + "\n\nStatement:\n" + sql
    );

  // A NULL key gives a NULL event id. Look for one before `where` runs: a
  // `where` that reads ev.event_id would drop such rows without a word.
  if (p.as != null && p.key != null) {
    let nk;
    try {
      nk = (await db.query(nullKeySql(inner))).rows[0];
    } catch (e) {
      throw failed(e);
    }
    if (Number(nk.nul) > 0) {
      throw new Error(
        "Call of '" + workflow + "' as '" + p.as + "' in workflow '" + frame.workflow + "', step '" + step +
          "': the `key` is NULL for " + Number(nk.nul) + " of " + Number(nk.n) +
          " new events, so they have no event id; give a `key` that is never NULL."
      );
    }
  }
  try {
    await db.exec(sql);
  } catch (e) {
    throw failed(e);
  }
  try {
    const n = Number((await db.query("SELECT count(*) AS n FROM " + tbl)).rows[0].n);

    // Only a Call that would run its callee counts towards the depth.
    if (n > 0 && depth > run.maxDepth) {
      throw new Error(
        "Call depth " + depth + " exceeds max_depth = " + run.maxDepth + ". Chain: " + chain.join(" > ") +
          ". A workflow that calls itself needs a `where` that eventually leaves no rows."
      );
    }

    if (p.as != null && n > 0) {
      const check = (
        await db.query(
          "SELECT (SELECT count(*) FILTER (WHERE event_id IS NULL) FROM " + tbl + ") AS nul, " +
            "(SELECT count(event_id) - count(DISTINCT event_id) FROM " + tbl + ") AS dup, " +
            "(SELECT count(*) FROM " + tbl + " t JOIN event_log l ON t.event_id = l.event_id) AS seen"
        )
      ).rows[0];
      if (Number(check.nul) > 0) {
        throw new Error(
          "Call of '" + workflow + "' as '" + p.as + "' in workflow '" + frame.workflow + "', step '" + step +
            "': the `key` is NULL for " + Number(check.nul) + " of " + n +
            " new events, so they have no event id; give a `key` that is never NULL."
        );
      }
      if (Number(check.dup) > 0 || Number(check.seen) > 0) {
        throw new Error(
          "Call of '" + workflow + "' as '" + p.as + "' in workflow '" + frame.workflow + "', step '" + step +
            "' makes event ids that are not unique; give a `key` that names each child."
        );
      }
      const cols = await columnsOf(db, tbl);
      const dt = cols.includes("event_dt") ? "CAST(event_dt AS DATE)" : "CAST(NULL AS DATE)";
      await db.exec(
        "INSERT INTO event_log SELECT (SELECT coalesce(max(seq), 0) FROM event_log) + " +
          "row_number() OVER (ORDER BY event_id), event_id, parent_id, event_type, " +
          sqlQuote(workflow) + ", " + dt + " FROM " + tbl
      );
      if (frame.trace) run.events += n;
    }
    addTrace(frame, step, "Call", workflow, sql, n);

    if (n === 0) return 0;
    try {
      await runWorkflowIn(run, workflow, tbl, depth, chain, n, frame.trace);
    } finally {
      // R: on.exit(bind_ev(con, frame$ev_table)) runs before the table drop.
      await bindEv(db, frame.evTable);
    }
    return n;
  } finally {
    await db.exec("DROP TABLE IF EXISTS " + tbl);
  }
}

// The study's declared tables, in the order the R engine keeps them.
export function tableNames(engine) {
  return engine.tables.map((t) => t.name);
}

// R: ds_snapshot(), the part that builds the views. Makes out_<table> for
// every table as it stood on asOf (YYYY-MM-DD), then runs the snapshot
// workflow. The views stay until the next snapshot; read them with
// snapshotSql(). Returns the names of the tables the snapshot has: all but an
// optional table (engine.tables) of which the run has no row.
export async function snapshot(run, asOf) {
  if (!/^\d{4}-\d{2}-\d{2}$/.test(String(asOf))) throw new Error("as_of must be one date (YYYY-MM-DD).");
  const db = run.db;
  const lit = "CAST(" + sqlQuote(asOf) + " AS DATE)";
  for (const t of tableNames(run.engine)) {
    await db.exec("CREATE OR REPLACE TEMP VIEW out_" + t + " AS SELECT * FROM " + t + " WHERE entered_dt <= " + lit);
  }
  const snap = "snapshot";
  const wf = run.engine.workflows[snap];
  if (wf) {
    if (wf.level !== "snapshot") throw new Error("Workflow 'snapshot' must be of Type snapshot.");
    await db.exec(
      "CREATE OR REPLACE TEMP TABLE _ev_snapshot AS SELECT " +
        "'snapshot' AS event_id, CAST(NULL AS VARCHAR) AS parent_id, 'snapshot' AS event_type, " +
        "CAST(1 AS INTEGER) AS rep, " + lit + " AS event_dt, " + lit + " AS as_of, * FROM params"
    );
    // Snapshot event tables get their own counter range, as in R.
    const saved = run.evCounter;
    run.evCounter = 1000000;
    try {
      await runWorkflowIn(run, snap, "_ev_snapshot", 1, [snap], 1, false);
    } finally {
      run.evCounter = saved;
    }
    // The views may read ev: keep it bound to the snapshot event.
    await bindEv(db, "_ev_snapshot");
  }
  const has = [];
  for (const t of run.engine.tables) {
    if (!t.optional || (await db.query("SELECT 1 AS x FROM " + t.name + " LIMIT 1")).rows.length) has.push(t.name);
  }
  return has;
}

// R: snapshot_columns(). The columns of a table in a snapshot: the name and the
// SQL that gives each.
function snapshotCols(engine, table, names) {
  const tb = engine.tables.find((t) => t.name === table);
  if (!tb) throw new Error("Unknown table: " + table);
  if (names !== "sim.data" && names !== "gsm") throw new Error('`names` must be "sim.data" or "gsm".');
  const cols = tb.columns.filter((c) => !c.internal);
  if (names === "sim.data") return cols.map((c) => ({ name: c.name, sql: c.name }));
  return [...cols, ...(tb.only_gsm ?? [])].map((c) => ({ name: c.gsm ?? c.name, type: c.type, sql: c.sql_gsm ?? c.name }));
}

// The columns ds_snapshot() returns for a table: the non-internal columns,
// then event_id and entered_dt. With names "gsm", under the names gsm's
// packages read; Raw_SUBJ then shows the treatment arm (see ds_snapshot()).
// gsm's workflows are to be given the tables without the last two.
export function snapshotColumns(engine, table, names = "sim.data") {
  return [...snapshotCols(engine, table, names).map((c) => c.name), "event_id", "entered_dt"];
}

// R: the read in ds_snapshot(): same columns, same order.
export function snapshotSql(engine, table, names = "sim.data") {
  const cols = snapshotCols(engine, table, names);
  // DuckDB turns a value into the type the column says, as in R.
  const typed = (c) => (names === "gsm" ? "CAST(" + c.sql + " AS " + c.type + ")" : c.sql);
  const own = snapshotCols(engine, table, "sim.data").map((c) => c.name);
  // By the table's own columns, whatever they are called here, then by what
  // only this output shows (by its place): rows that tie before may differ there.
  const more = cols.flatMap((c, i) => (own.includes(c.sql) ? [] : [i + 1]));
  return (
    "SELECT " + [...cols.map((c) => typed(c) + " AS " + c.name), "event_id", "entered_dt"].join(", ") + " FROM out_" + table +
    " ORDER BY " + [...["event_id", ...own, "entered_dt"].map((c) => "out_" + table + "." + c), ...more].join(", ")
  );
}
