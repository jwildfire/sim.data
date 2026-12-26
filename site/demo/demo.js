// The Demo page: runs the sim.data workflows in the browser on DuckDB-Wasm,
// shows the study in the table viewer, lets the visitor move the as-of date
// and traces any row back to the events and workflows that made it.
//
// Everything loads from this site; nothing typed leaves the browser.
// If WebAssembly, the database engine or the run fails, the page says so in
// one plain line (the technical detail folded below it) and shows a study
// pre-built in R (../data/prebuilt.json), and says that too.

// The database bundle and the engine load on the first Run, so that a file
// that fails to load ends in the fallback rather than a page that does
// nothing.
let duckdb = null;
let engineApi = null;
let dbApi = null;
async function loadModules() {
  if (engineApi) return;
  const [d, e, w] = await Promise.all([
    import("../vendor/duckdb-wasm/duckdb-browser.bundle.mjs"),
    import("../engine/sim.data-engine.mjs"),
    import("../engine/duckdb-db.mjs"),
  ]);
  duckdb = d;
  dbApi = w;
  engineApi = e;
}

// How long the database engine may take to start before the page gives up
// (it is about 35 MB on a first visit).
const START_TIMEOUT_MS = 120000;

const $ = (id) => document.getElementById(id);
const url = (rel) => new URL(rel, import.meta.url).href;

// The controls, with the limits that keep a phone responsive.
const CONTROLS = [
  { param: "n_participants", id: "p-n_participants", min: 1, max: 500, integer: true },
  { param: "n_sites", id: "p-n_sites", min: 1, max: 50, integer: true },
  { param: "ae_rate", id: "p-ae_rate", min: 0, max: 3, integer: false },
  { param: "screen_fail_rate", id: "p-screen_fail_rate", min: 0, max: 0.95, integer: false },
];
const SEED_MAX = 2147483647;

// Viewer groups, by the level of the workflow that calls a table's leaf.
const GROUPS = {
  study: "Study and sites",
  site: "Study and sites",
  participant: "Participants",
  event: "Events",
};
const LOG_GROUP = "How the data was made";
const LOG_ID = "event_log";

const state = {
  engine: null,
  mode: null, // "live" or "prebuilt"
  db: null, // { duck, worker, conn, api }
  run: null,
  tables: [], // [{ id, name, leaf, group, records }]
  eventLog: [], // all events
  logTotal: null, // events in the whole log, when the pre-built one is trimmed
  events: new Map(), // event_id -> event
  asOf: null,
  start: null,
  end: null,
  last: null,
  viewer: null,
  busy: false,
  pendingAsOf: null,
  viewerTable: null,
  running: false, // a run (or the fallback) is in progress
  token: 0, // bumped by every run and fallback; stale snapshot reads check it
  draining: null, // the promise of the as-of loop, while it runs
};

// ---- small helpers --------------------------------------------------------

function el(tag, cls, text) {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text !== undefined && text !== null) e.textContent = text;
  return e;
}

function setStatus(text) {
  $("status").textContent = text;
}

function fmt(n) {
  return Number(n).toLocaleString("en-US");
}

function msg(e) {
  return e && e.message ? e.message : String(e);
}

function addDays(iso, n) {
  const d = new Date(iso + "T00:00:00Z");
  d.setUTCDate(d.getUTCDate() + n);
  return d.toISOString().slice(0, 10);
}

function daysBetween(a, b) {
  return Math.round((Date.parse(b + "T00:00:00Z") - Date.parse(a + "T00:00:00Z")) / 86400000);
}

// parts: lines of text; detail: optional technical text, folded away.
function showNotice(parts, isError, detail) {
  const box = $("notice");
  const kids = parts.map((t) => el("p", null, t));
  if (detail) {
    const d = el("details");
    d.append(el("summary", null, "Technical details"), el("pre", null, detail));
    kids.push(d);
  }
  box.replaceChildren(...kids);
  box.classList.toggle("error", !!isError);
  box.hidden = false;
}

// One plain line for a visitor; the full error goes to the details and the
// console.
function plainReason(err) {
  const m = msg(err);
  if (/WebAssembly/i.test(m) && /support/i.test(m)) return "This browser does not support WebAssembly, which the live engine needs.";
  if (err && err.stage === "load") return "The database engine did not load.";
  if (err && err.stage === "start") return "The database engine did not start.";
  return "The live run stopped with an error.";
}

function staged(stage, e) {
  const err = e instanceof Error ? e : new Error(String(e));
  if (!err.stage) err.stage = stage;
  return err;
}

function hideNotice() {
  $("notice").hidden = true;
}

async function fetchJson(rel) {
  const res = await fetch(url(rel));
  if (!res.ok) throw new Error("Could not load " + rel + " (" + res.status + ")");
  return res.json();
}

// ---- reading the controls ---------------------------------------------------

// The limits of a control: the page's own, never wider than the parameter's
// declared min and max (site/data/engine.json).
function limitsOf(c) {
  const d = state.engine.params[c.param] || {};
  return { min: Math.max(c.min, d.min ?? c.min), max: Math.min(c.max, d.max ?? c.max) };
}

// Reads one number box. An empty box takes the default, and used says so. A
// value the study cannot take is not moved to one it can: it is listed in
// problems, worded as the engines word it, and the study is not run.
function readNumber(input, label, { min, max, integer, fallback }, used, problems) {
  const raw = String(input.value).trim();
  let problem = null;
  let v = Number(raw);
  if (input.validity.badInput || Number.isNaN(v)) {
    problem = "must be a number.";
  } else if (raw === "") {
    v = fallback;
    input.value = String(v);
    used.push(label + " was empty, so the default " + v + " was used");
  } else if (v < min || v > max) {
    problem = "must be from " + min + " to " + max + ".";
  } else if (integer && !Number.isInteger(v)) {
    problem = "must be a whole number.";
  }
  if (problem) {
    input.setAttribute("aria-invalid", "true");
    problems.push({ input, text: label + " " + problem });
  } else {
    input.removeAttribute("aria-invalid");
  }
  return v;
}

function labelOf(id) {
  return $(id).closest(".field").querySelector("label").textContent;
}

function readSettings() {
  const params = {};
  const used = [];
  const problems = [];
  for (const c of CONTROLS) {
    const d = state.engine.params[c.param];
    if (!d) continue;
    params[c.param] = readNumber($(c.id), labelOf(c.id), { ...c, ...limitsOf(c), fallback: Number(d.default) }, used, problems);
  }
  const seed = readNumber($("seed"), labelOf("seed"), { min: 0, max: SEED_MAX, integer: true, fallback: 1 }, used, problems);
  return { params, seed, used, problems };
}

function setDefaults() {
  for (const c of CONTROLS) {
    const d = state.engine.params[c.param];
    const field = $(c.id).closest(".field");
    if (!d) {
      field.hidden = true;
      continue;
    }
    const { min, max } = limitsOf(c);
    $(c.id).min = String(min);
    $(c.id).max = String(max);
    $(c.id).value = String(d.default);
  }
}

// ---- DuckDB-Wasm --------------------------------------------------------

// Waits for a promise, but fails when the worker reports an error or the
// time runs out: a wasm file that fails to load inside the worker never
// rejects the promise itself.
function guarded(promise, worker, ms, what) {
  let timer = null;
  let onError = null;
  const stop = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error(what + " did not finish within " + ms / 1000 + " s.")), ms);
    onError = (ev) => reject(new Error(what + " failed in the worker: " + ((ev && ev.message) || "error")));
    worker.addEventListener("error", onError);
  });
  return Promise.race([promise, stop]).finally(() => {
    clearTimeout(timer);
    worker.removeEventListener("error", onError);
  });
}

// Settings run on the demo's DuckDB connection before anything else. The
// page's content security policy may not bind the database worker (a
// dedicated worker loaded from this site takes its policy from its own
// response headers, and GitHub Pages sends none), and DuckDB-Wasm can read
// https URLs by itself, without any extension. So DuckDB is told directly:
// no extension auto-install or auto-load, no file or network access
// (enable_external_access), and then the configuration is locked, so no
// later statement can change these settings back.
const DB_SETTINGS = [
  "SET autoinstall_known_extensions = false",
  "SET autoload_known_extensions = false",
  "SET enable_external_access = false",
  "SET lock_configuration = true",
];

// A browser lets a page without an origin (one in a locked frame) start no
// worker from an address, only from a copy in the page's memory. The copy is
// of the same file, and it fetches the engine from this site as before.
async function copyInMemory(address) {
  const res = await fetch(address);
  if (!res.ok) throw staged("load", new Error("Could not load " + address + " (" + res.status + ")"));
  return URL.createObjectURL(new Blob([await res.arrayBuffer()], { type: "text/javascript" }));
}

async function openDuckDb() {
  if (typeof WebAssembly !== "object") throw new Error("This browser does not support WebAssembly.");
  const bundles = {
    mvp: {
      mainModule: url("../vendor/duckdb-wasm/duckdb-mvp.wasm"),
      mainWorker: url("../vendor/duckdb-wasm/duckdb-browser-mvp.worker.js"),
    },
    eh: {
      mainModule: url("../vendor/duckdb-wasm/duckdb-eh.wasm"),
      mainWorker: url("../vendor/duckdb-wasm/duckdb-browser-eh.worker.js"),
    },
  };
  const bundle = await duckdb.selectBundle(bundles);
  // A missing wasm file shows up here, before the worker swallows it.
  for (const f of [bundle.mainModule, bundle.mainWorker]) {
    const res = await fetch(f, { method: "HEAD" });
    if (!res.ok) throw staged("load", new Error("Could not load " + f + " (" + res.status + ")"));
  }
  const locked = self.origin === "null";
  const script = locked ? await copyInMemory(bundle.mainWorker) : bundle.mainWorker;
  let worker = null;
  try {
    worker = new Worker(script);
    const duck = new duckdb.AsyncDuckDB(new duckdb.VoidLogger(), worker);
    await guarded(duck.instantiate(bundle.mainModule, bundle.pthreadWorker), worker, START_TIMEOUT_MS, "Starting DuckDB");
    const conn = await guarded(duck.connect(), worker, START_TIMEOUT_MS, "Connecting to DuckDB");
    // Before any workflow SQL runs, DuckDB itself is told never to reach
    // outside the page's memory (see DB_SETTINGS).
    await guarded(conn.query(DB_SETTINGS[0]), worker, START_TIMEOUT_MS, "The first query");
    for (const sql of DB_SETTINGS.slice(1)) await conn.query(sql);
    return { duck, worker, conn, api: dbApi.wrapConnection(conn) };
  } catch (e) {
    if (worker) worker.terminate();
    throw staged("start", e);
  } finally {
    if (locked) URL.revokeObjectURL(script);
  }
}

// Empties the database before another run: views first, then tables.
async function resetDatabase(api) {
  const views = await api.query(
    "SELECT database_name AS d, schema_name AS s, view_name AS n FROM duckdb_views() WHERE NOT internal"
  );
  for (const v of views.rows) await api.exec("DROP VIEW IF EXISTS " + qname(v));
  const tables = await api.query(
    "SELECT database_name AS d, schema_name AS s, table_name AS n FROM duckdb_tables() WHERE NOT internal"
  );
  for (const t of tables.rows) await api.exec("DROP TABLE IF EXISTS " + qname(t));
}

function qname(r) {
  return [r.d, r.s, r.n].map((x) => '"' + String(x).replaceAll('"', '""') + '"').join(".");
}

// ---- tables and groups ------------------------------------------------------

// Whether a step is a Sql or a Call step. The step names of datasim 0.1.x
// are accepted too, as the engine accepts them (stepKind() in
// ../engine/sim.data-engine.mjs).
const STEP_KINDS = {
  "sim.data::Sql": "Sql",
  "sim.data::Call": "Call",
  "datasim::Sql": "Sql",
  "datasim::Call": "Call",
};
function stepIs(st, kind) {
  return Object.hasOwn(STEP_KINDS, st.name) && STEP_KINDS[st.name] === kind;
}

function leafCallerLevel(leaf) {
  for (const wf of Object.values(state.engine.workflows)) {
    for (const st of wf.steps || []) {
      if (stepIs(st, "Call") && st.params && st.params.workflow === leaf) return wf.level;
    }
  }
  return null;
}

function tableMeta() {
  return state.engine.tables.map((t) => ({
    id: t.gsm || t.name,
    name: t.name,
    leaf: t.leaf,
    group: GROUPS[leafCallerLevel(t.leaf)] || "Other tables",
  }));
}

// ---- the live run -----------------------------------------------------------

// While a run is in progress nothing else may use the database: the
// slider, the as-of loop and the trace controls wait.
function setRunning(on) {
  state.running = on;
  $("run").disabled = on;
  $("trace-go").disabled = on;
  if (on) $("asof").disabled = true;
}

async function liveRun() {
  if (state.running) return;
  const { params, seed, used, problems } = readSettings();
  if (problems.length) {
    showNotice(problems.map((p) => p.text), true);
    setStatus("Not run: change the " + (problems.length > 1 ? "settings" : "setting") + " named below and press Run again.");
    problems[0].input.focus();
    return;
  }
  setRunning(true);
  const token = ++state.token;
  hideNotice();
  const t0 = performance.now();
  let ok = false;
  try {
    // An as-of read still in flight finishes before the run starts.
    if (state.draining) await state.draining.catch(() => {});
    state.pendingAsOf = null;
    try {
      if (!engineApi) setStatus("Loading the database engine...");
      await loadModules();
    } catch (e) {
      throw staged("load", e);
    }
    if (!state.db) {
      setStatus("Loading the database engine...");
      state.db = await openDuckDb();
    } else {
      await resetDatabase(state.db.api);
    }
    const api = state.db.api;
    setStatus("Running...");
    const run = await engineApi.runStudy(api, state.engine, {
      params,
      seed,
      onProgress: (p) => {
        if (!p.workflow) return;
        setStatus(
          "Running " + p.workflow + ": " + fmt(p.events) + " events, " + fmt(p.rows) + " rows, " +
            p.seconds.toFixed(1) + " s"
        );
      },
    });
    state.run = run;
    state.mode = "live";
    state.logTotal = null;

    // The study's dates: start, planned end and the last entry of any row.
    const names = state.engine.tables.map((t) => t.name);
    const lastQ = names.map((n) => "SELECT max(entered_dt) AS d FROM " + n).join(" UNION ALL ");
    const last = (await api.query("SELECT max(d) AS d FROM (" + lastQ + ")")).rows[0].d;
    state.start = run.params.start_dt || null;
    state.end = await studyEnd(api);
    state.last = last;
    if (!state.start) state.start = (await api.query("SELECT min(event_dt) AS d FROM event_log")).rows[0].d;
    if (!state.end) state.end = last || state.start;

    state.eventLog = (await api.query("SELECT * FROM event_log ORDER BY seq")).rows;
    state.events = new Map(state.eventLog.map((e) => [e.event_id, e]));

    await showAsOf(state.end, true, token);
    const secs = ((performance.now() - t0) / 1000).toFixed(1);
    setStatus(
      "Done in " + secs + " s: " + fmt(state.eventLog.length) + " events, " + fmt(run.rows) +
        " rows (seed " + seed + ")." + (used.length ? " " + used.join("; ") + "." : "")
    );
    ok = true;
  } catch (e) {
    console.error(e);
    await fallback(e);
  } finally {
    setRunning(false);
    if (ok && token === state.token) setupAsOf(true);
  }
}

async function studyEnd(api) {
  try {
    const r = await api.query("SELECT CAST(start_dt + to_months(months) AS DATE) - 1 AS d FROM params");
    return r.rows[0].d;
  } catch (e) {
    return null;
  }
}

async function readSnapshot(asOf) {
  const api = state.db.api;
  const has = await engineApi.snapshot(state.run, asOf);
  const out = [];
  for (const m of tableMeta()) {
    if (!has.includes(m.name)) continue;
    const rows = (await api.query(engineApi.snapshotSql(state.engine, m.name))).rows;
    out.push({ ...m, records: rows });
  }
  return out;
}

// Shows the live database on asOf, unless another run or the fallback has
// started since token was taken.
async function showAsOf(asOf, first, token) {
  const tables = await readSnapshot(asOf);
  if (token !== state.token) return;
  state.asOf = asOf;
  state.tables = tables;
  render(first);
}

// ---- the as-of slider ---------------------------------------------------------

function setupAsOf(enabled) {
  const panel = $("asof-panel");
  const range = $("asof");
  panel.hidden = false;
  if (!enabled) {
    // The pre-built study is shown on its last day: put the thumb at the end.
    range.min = "0";
    range.max = "1";
    range.value = "1";
    range.disabled = true;
    $("asof-range").textContent = "Moving the date needs the live engine; this pre-built study is shown as it stood on its last day.";
    return;
  }
  range.disabled = false;
  const max = Math.max(daysBetween(state.start, state.end), daysBetween(state.start, state.last || state.end));
  range.min = "0";
  range.max = String(max);
  range.value = String(daysBetween(state.start, state.end));
  $("asof-range").textContent =
    "The study runs from " + state.start + " to " + state.end + "." +
    (state.last && state.last > state.end ? " The last rows reach the database on " + state.last + "." : "");
}

function onAsOfInput() {
  if (state.running || state.mode !== "live") return;
  const d = addDays(state.start, Number($("asof").value));
  $("asof-out").textContent = d;
  state.pendingAsOf = d;
  if (!state.busy) state.draining = drainAsOf(state.token);
}

async function drainAsOf(token) {
  state.busy = true;
  try {
    while (!state.running && token === state.token && state.pendingAsOf && state.pendingAsOf !== state.asOf) {
      const d = state.pendingAsOf;
      await showAsOf(d, false, token);
    }
  } catch (e) {
    console.error(e);
    if (token === state.token) setStatus("Could not read the tables on that date: " + msg(e));
  } finally {
    state.busy = false;
    state.draining = null;
  }
}

// ---- rendering --------------------------------------------------------------

function visibleEvents() {
  if (!state.asOf) return state.eventLog;
  return state.eventLog.filter((e) => e.event_dt === null || e.event_dt <= state.asOf);
}

function viewerStudy() {
  const tables = state.tables.map((t) => ({
    id: t.id,
    label: t.id + " (" + fmt(t.records.length) + ")",
    group: t.group,
    about: "Made by the workflow " + t.leaf + ".",
    records: t.records,
  }));
  const ev = visibleEvents();
  tables.push({
    id: LOG_ID,
    label: "Event log (" + fmt(ev.length) + (state.logTotal ? ", trimmed" : "") + ")",
    group: LOG_GROUP,
    about: "One row per event: the study, each site, participant, enrollment, adverse event and so on.",
    records: ev,
  });
  const name =
    state.mode === "live" ? "Simulated study, live run" : "Simulated study, pre-built (not a live run)";
  return { name, kind: "Simulated", tables };
}

function render(first) {
  $("asof-out").textContent = state.asOf || "";
  const counts = $("counts");
  counts.replaceChildren(
    ...state.tables.map((t) => el("li", null, t.id + " " + fmt(t.records.length))),
    el("li", null, "events " + fmt(visibleEvents().length) + (state.logTotal ? " (trimmed from " + fmt(state.logTotal) + ")" : ""))
  );
  const study = viewerStudy();
  if (typeof StudyViewer === "undefined") {
    $("tables-note").textContent = "The table viewer did not load.";
  } else if (!state.viewer) {
    state.viewer = StudyViewer.mount("#viewer", {
      study,
      onChange: (s) => {
        if (s && s.table) {
          state.viewerTable = s.table;
          syncTraceTable(s.table);
        }
      },
    });
  } else {
    state.viewer.setStudy(study, { keep: !first });
  }
  fillTraceTables();
  $("trace-panel").hidden = false;
}

// ---- tracing a row ----------------------------------------------------------

function fillTraceTables() {
  const sel = $("trace-table");
  const keep = sel.value;
  sel.replaceChildren(
    ...state.tables.map((t) => {
      const o = el("option", null, t.id + " (" + fmt(t.records.length) + " rows)");
      o.value = t.id;
      return o;
    })
  );
  if (keep && state.tables.some((t) => t.id === keep)) sel.value = keep;
}

function syncTraceTable(id) {
  if (state.tables.some((t) => t.id === id)) $("trace-table").value = id;
}

// The Call steps that make events of a type in a workflow. With the parent
// event's workflow, only the Calls that can run over the parent: those in
// that workflow or in one it reaches through Calls without `as` (they run
// over the same event). With the event's id, a Call whose key is a quoted
// text, or that has no key (so the key is the rep, a whole number), is kept
// only if the last part of the id fits it.
function makers(workflow, type, parentWorkflow, eventId) {
  const callers = parentWorkflow == null ? null : sameEventWorkflows(parentWorkflow);
  const out = [];
  for (const wf of Object.values(state.engine.workflows)) {
    if (callers && !callers.has(wf.id)) continue;
    for (const st of wf.steps || []) {
      const p = st.params || {};
      if (stepIs(st, "Call") && p.workflow === workflow && p.as === type) out.push({ wf, st });
    }
  }
  if (out.length < 2 || eventId == null) return out;
  const key = eventId.slice(eventId.lastIndexOf(":") + 1);
  const fits = out.filter(({ st }) => {
    const k = st.params.key;
    if (k == null) return /^[0-9]+$/.test(key);
    const lit = /^'((?:[^']|'')*)'$/.exec(String(k).trim());
    return lit ? lit[1].replace(/''/g, "'") === key : true;
  });
  return fits.length ? fits : out;
}

// The workflows that run over the same event as `from`: itself and those it
// reaches through Calls without `as`.
function sameEventWorkflows(from) {
  const seen = new Set([from]);
  const queue = [from];
  while (queue.length) {
    const wf = state.engine.workflows[queue.shift()];
    for (const st of (wf && wf.steps) || []) {
      const p = st.params || {};
      if (!stepIs(st, "Call") || p.as != null || seen.has(p.workflow)) continue;
      seen.add(p.workflow);
      queue.push(p.workflow);
    }
  }
  return seen;
}

// From a workflow down to a leaf through Calls without `as` (they run over
// the same event). Returns the list of workflow ids, or null.
function pathToLeaf(from, leaf) {
  const seen = new Set([from]);
  const queue = [[from]];
  while (queue.length) {
    const path = queue.shift();
    const id = path[path.length - 1];
    if (id === leaf) return path;
    const wf = state.engine.workflows[id];
    for (const st of (wf && wf.steps) || []) {
      const p = st.params || {};
      if (!stepIs(st, "Call") || p.as != null || seen.has(p.workflow)) continue;
      seen.add(p.workflow);
      queue.push([...path, p.workflow]);
    }
  }
  return null;
}

function chainOf(eventId) {
  const chain = [];
  let e = state.events.get(eventId);
  const guard = new Set();
  while (e && !guard.has(e.event_id)) {
    guard.add(e.event_id);
    chain.unshift(e);
    e = e.parent_id === null ? null : state.events.get(e.parent_id);
  }
  return chain;
}

function traceTarget() {
  const id = $("trace-id").value.trim();
  if (id) {
    // The table open in the viewer first: several tables may share an event.
    const open = state.tables.filter((t) => t.id === state.viewerTable);
    for (const t of [...open, ...state.tables]) {
      const i = t.records.findIndex((r) => r.event_id === id);
      if (i >= 0) return { eventId: id, table: t, row: i + 1, record: t.records[i] };
    }
    return { eventId: id, table: null, row: null, record: null };
  }
  const t = state.tables.find((x) => x.id === $("trace-table").value);
  if (!t) return { error: "Choose a table." };
  const n = Math.round(Number($("trace-row").value));
  if (!t.records.length) return { error: t.id + " has no rows on " + state.asOf + "." };
  if (!(n >= 1 && n <= t.records.length)) return { error: "Choose a row from 1 to " + t.records.length + "." };
  return { eventId: t.records[n - 1].event_id, table: t, row: n, record: t.records[n - 1] };
}

function traceNow(target) {
  if (state.running) return;
  const out = $("trace-out");
  out.className = "trace-out";
  const tg = target || traceTarget();
  if (tg.error) {
    out.replaceChildren(el("p", "status", tg.error));
    return;
  }
  const parts = [];
  if (tg.record) {
    parts.push(el("h3", null, tg.table.id + ", row " + tg.row));
    const dl = el("dl", "trace-row");
    for (const [k, v] of Object.entries(tg.record)) {
      dl.append(el("dt", null, k), el("dd", null, v === null ? "(blank)" : String(v)));
    }
    parts.push(dl);
  }

  const chain = chainOf(tg.eventId);
  if (!chain.length) {
    parts.push(
      el(
        "p",
        "status",
        state.mode === "prebuilt"
          ? "No event " + tg.eventId + " in the pre-built event log. It keeps only the events of the rows it holds and their ancestors."
          : "No event " + tg.eventId + " in the event log" + (state.asOf ? " up to " + state.asOf : "") + "."
      )
    );
    out.replaceChildren(...parts);
    return;
  }
  parts.push(el("h3", null, "The chain of events, from the study down"));
  const ol = el("ol", "trace-chain");
  for (const e of chain) {
    const li = el("li");
    li.append(el("strong", null, e.event_type), document.createTextNode(" "), el("code", null, e.event_id));
    const parent = e.parent_id === null ? null : state.events.get(e.parent_id);
    const by = makers(e.workflow, e.event_type, parent ? parent.workflow : null, e.event_id);
    const how =
      e.parent_id === null
        ? "the root event; it carries the run's settings"
        : by.length
          ? "made by the Call step " + by.map((m) => m.st.output + " in " + m.wf.id).join(" or ")
          : "";
    li.append(
      el("div", "meta", "on " + (e.event_dt || "(no date)") + "; the workflow " + e.workflow + " ran over it" + (how ? "; " + how : ""))
    );
    ol.append(li);
  }
  parts.push(ol);

  if (tg.table) {
    const last = chain[chain.length - 1];
    const leafId = tg.table.leaf;
    const path = pathToLeaf(last.workflow, leafId);
    if (path && path.length > 1) {
      parts.push(el("p", null, "Over that same event, the workflows " + path.join(" > ") + " ran; the last of them appended the row."));
    }
    const leaf = state.engine.workflows[leafId];
    parts.push(el("h3", null, "The workflow that appended it: " + leafId));
    if (leaf) {
      const p = el("p");
      p.append(document.createTextNode("File "), el("code", null, leaf.file), document.createTextNode(". " + ((leaf.meta && leaf.meta.Description) || "")));
      parts.push(p);
      for (const st of leaf.steps || []) {
        if (!stepIs(st, "Sql")) continue;
        for (const s of st.statements || []) {
          const pre = el("pre");
          pre.append(el("code", null, s));
          parts.push(pre);
        }
      }
    }
  } else {
    const made = state.tables
      .map((t) => [t.id, t.records.filter((r) => r.event_id === tg.eventId).length])
      .filter(([, n]) => n > 0);
    parts.push(
      el(
        "p",
        null,
        made.length
          ? "Rows made by this event: " + made.map(([id, n]) => id + " " + n).join(", ") + "."
          : "This event made no rows in the tables shown" + (state.asOf ? " on " + state.asOf : "") + "."
      )
    );
  }
  out.replaceChildren(...parts);
}

// A click on a viewer cell traces that row, when the row shows its event_id.
function onViewerClick(ev) {
  const cell = ev.target.closest("td");
  if (!cell) return;
  const row = cell.closest("tr");
  const table = row && row.closest("table");
  if (!table) return;
  const heads = [...table.querySelectorAll("thead th")].map((th) => th.textContent.trim().toLowerCase());
  let idx = heads.findIndex((h) => h === "event_id" || h.startsWith("event_id"));
  if (idx < 0) return;
  const cells = row.querySelectorAll("td");
  if (cells.length !== heads.length) idx = idx - (heads.length - cells.length);
  const id = cells[idx] ? cells[idx].textContent.trim() : "";
  if (!id || !state.events.has(id)) return;
  if (state.viewer && typeof state.viewer.state === "function") {
    const vs = state.viewer.state();
    if (vs && vs.table) state.viewerTable = vs.table;
  }
  $("trace-id").value = id;
  traceNow();
  $("trace-panel").scrollIntoView({ behavior: "smooth", block: "start" });
}

// ---- the fallback -------------------------------------------------------------

async function fallback(err) {
  const token = ++state.token;
  state.pendingAsOf = null;
  setStatus("The live engine did not run.");
  const reason = plainReason(err);
  const detail = msg(err);
  try {
    const pre = await fetchJson("../data/prebuilt.json");
    if (token !== state.token) return;
    state.mode = "prebuilt";
    const byName = new Map(tableMeta().map((m) => [m.name, m]));
    state.tables = pre.tables.map((t) => ({
      ...(byName.get(t.table) || { id: t.id, name: t.table, leaf: t.leaf, group: "Other tables" }),
      records: t.records,
    }));
    state.eventLog = pre.event_log.records;
    state.events = new Map(state.eventLog.map((e) => [e.event_id, e]));
    state.asOf = pre.as_of;
    const cut = (pre.trimmed || []).filter((t) => t !== "event_log");
    const logCut = (pre.trimmed || []).includes("event_log");
    state.logTotal = logCut ? pre.event_log.rows_total : null;
    showNotice(
      [
        reason,
        "Shown instead: a pre-built study, not a live run. It is the default study (seed " + pre.seed +
          "), built in R, as it stood on " + pre.as_of + "." +
          (cut.length ? " Some tables are cut to " + pre.row_limit + " rows: " + cut.join(", ") + "." : "") +
          (logCut
            ? " The event log keeps only the events of the rows shown and their ancestors: " +
              fmt(pre.event_log.records.length) + " of " + fmt(pre.event_log.rows_total) + " events."
            : ""),
      ],
      true,
      detail
    );
    setupAsOf(false);
    render(true);
  } catch (e2) {
    console.error(e2);
    showNotice([reason, "The pre-built study did not load either."], true, detail + "\n\n" + msg(e2));
  }
}

// ---- start ----------------------------------------------------------------

async function main() {
  try {
    state.engine = await fetchJson("../data/engine.json");
  } catch (e) {
    showNotice(["The workflow data did not load: " + msg(e)], true);
    $("run").disabled = true;
    return;
  }
  setDefaults();
  $("run").addEventListener("click", liveRun);
  $("asof").addEventListener("input", onAsOfInput);
  $("trace-go").addEventListener("click", () => traceNow());
  $("trace-id").addEventListener("keydown", (e) => {
    if (e.key === "Enter") traceNow();
  });
  $("trace-row").addEventListener("keydown", (e) => {
    if (e.key === "Enter") {
      $("trace-id").value = "";
      traceNow();
    }
  });
  $("trace-table").addEventListener("change", () => {
    $("trace-id").value = "";
  });
  $("trace-row").addEventListener("input", () => {
    $("trace-id").value = "";
  });
  $("viewer").addEventListener("click", onViewerClick);
  if (typeof WebAssembly !== "object") {
    $("run").disabled = true;
    await fallback(new Error("This browser does not support WebAssembly."));
    $("run").disabled = true;
  }
}

main();
