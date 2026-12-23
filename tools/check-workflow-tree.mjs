// Check the homepage workflow tree against the workflow graph.
// Run from anywhere: node tools/check-workflow-tree.mjs   (Node 18 or later, no installs)
//
// It runs the layout (site/home/workflow-tree-layout.mjs) on site/data/graph.json
// and fails unless:
//  - every workflow in the graph is drawn exactly once, as a box or a chip, but
//    for the leaves whose table is kept with the run (run_only), which are not
//    drawn or counted (nor are the calls to them);
//  - every Call edge is routed exactly once, from its caller's box to its
//    callee's box, and every stretch of its route is drawn;
//  - every raw table a leaf appends is shown on a chip;
//  - the counts in the picture equal the graph's;
//  - no two boxes or chips overlap, and the snapshot card holds only its own;
//  - no line (a call's route, a drawn stretch of line, or a self-call loop)
//    passes through a box or chip that is not its own caller or callee;
//  - no text overlaps a box, a chip or another text, and no two identical
//    texts sit at the same point;
//  - every call leaves its caller from the right, the top or the bottom (a line
//    on a box's left means "this box is called"), never from a point where
//    another call ends;
//  - no two calls from different callers end at the same point;
//  - no line passes through a text (a label, a note, the key), or through the
//    snapshot card unless the call starts or ends in the card;
//  - no self-call loop is crossed by a line, overlaps a text other than its own
//    label, or overlaps another loop;
//  - everything is inside the drawing's size;
//  - the layout reports no problems.
// It then runs the same checks on altered copies of the graph that hold
// workflows, calls and raw tables the layout's row order does not know
// (new rows and columns, upward calls, cycles, self-calls, repeated calls),
// to prove they are placed, clear of each other, rather than dropped.

import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { dirname, join } from "node:path";
import { layoutWorkflowTree, textBox, crossesBox, rectsMeet } from "../site/home/workflow-tree-layout.mjs";

const ROOT = join(dirname(fileURLToPath(import.meta.url)), "..");
const graph = JSON.parse(readFileSync(join(ROOT, "site/data/graph.json"), "utf8"));

const uniq = (a) => [...new Set(a)];
const polyLen = (p) => { let s = 0; for (let i = 1; i < p.length; i++) s += Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]); return s; };
const overlap = (a, b) => a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h;
const onEdge = (pt, b, tol = 0.6) => {
  const [x, y] = pt;
  const inX = x >= b.x - tol && x <= b.x + b.w + tol, inY = y >= b.y - tol && y <= b.y + b.h + tol;
  return (inY && (Math.abs(x - b.x) <= tol || Math.abs(x - (b.x + b.w)) <= tol)) || (inX && (Math.abs(y - b.y) <= tol || Math.abs(y - (b.y + b.h)) <= tol));
};

function check(name, whole) {
  const fails = [];
  const fail = (s) => fails.push(s);
  const kept = new Set(whole.nodes.filter((n) => n.table && n.table.run_only).map((n) => n.id));
  const g = { ...whole, nodes: whole.nodes.filter((n) => !kept.has(n.id)), edges: whole.edges.filter((e) => !kept.has(e.from) && !kept.has(e.to)) };
  let L;
  try { L = layoutWorkflowTree(whole); } catch (err) { return [`${name}: the layout threw: ${err.message}`]; }
  const W = L.width, H = L.height;

  for (const p of L.problems) fail(`layout problem: ${p}`);

  // workflows: each exactly once, leaves as chips
  const seen = {};
  for (const b of L.boxes) seen[b.id] = (seen[b.id] || 0) + 1;
  for (const n of g.nodes) {
    const k = seen[n.id] || 0;
    if (k !== 1) fail(`workflow ${n.id} is drawn ${k} times`);
  }
  const nodeIds = new Set(g.nodes.map((n) => n.id));
  for (const b of L.boxes) if (!nodeIds.has(b.id)) fail(`drawn box ${b.id} is not a workflow in the graph`);
  const byId = new Map(L.boxes.map((b) => [b.id, b]));
  for (const n of g.nodes) {
    const b = byId.get(n.id);
    if (!b) continue;
    if ((n.level === "leaf") !== (b.kind === "chip")) fail(`workflow ${n.id} (${n.level}) is drawn as a ${b.kind}`);
    if (b.level !== n.level) fail(`workflow ${n.id} is drawn with level ${b.level}, not ${n.level}`);
  }

  // calls: each routed exactly once, end to end, and fully drawn
  const routed = {};
  for (const r of L.routes) routed[r.i] = (routed[r.i] || 0) + 1;
  for (const l of L.loops) routed[l.i] = (routed[l.i] || 0) + 1;
  const runLen = {};
  for (const run of L.runs) for (const i of run.ids) runLen[i] = (runLen[i] || 0) + polyLen(run.pts);
  g.edges.forEach((e, i) => {
    const what = `call ${i} (${e.from} -> ${e.to}, step ${e.step})`;
    const k = routed[i] || 0;
    if (k !== 1) { fail(`${what} is drawn ${k} times`); return; }
    if (e.from === e.to) {
      if (!L.loops.some((l) => l.i === i)) fail(`${what} calls itself but has no loop`);
      return;
    }
    const r = L.routes.find((x) => x.i === i);
    if (!r) { fail(`${what} is drawn as a loop but is not a self-call`); return; }
    if (r.from !== e.from || r.to !== e.to) fail(`${what} is routed between ${r.from} and ${r.to}`);
    const f = byId.get(e.from), t = byId.get(e.to);
    if (f && !onEdge(r.pts[0], f)) fail(`${what} does not start on the edge of ${e.from}`);
    if (t && !onEdge(r.pts[r.pts.length - 1], t)) fail(`${what} does not end on the edge of ${e.to}`);
    const want = polyLen(r.pts), got = runLen[i] || 0;
    if (Math.abs(want - got) > 1) fail(`${what}: ${got.toFixed(1)} of ${want.toFixed(1)} units of its line are drawn`);
  });
  const nEdges = g.edges.length;
  for (const run of L.runs) for (const i of run.ids) if (!(i >= 0 && i < nEdges)) fail(`a drawn line belongs to no call (${i})`);

  // raw tables: every table a leaf appends is on a chip
  const shown = new Set(L.boxes.filter((b) => b.kind === "chip").flatMap((b) => b.tables));
  const tables = uniq(g.nodes.filter((n) => n.level === "leaf").flatMap((n) => [...(n.appends || []), n.table && n.table.name].filter(Boolean)));
  for (const t of tables) if (!shown.has(t)) fail(`raw table ${t} is not shown`);
  for (const b of L.boxes) if (b.kind === "chip" && !b.tables.every((t) => b.label.includes(t))) fail(`chip ${b.id} does not name its tables`);

  // counts: computed from the graph, and printed
  const levels = {};
  for (const n of g.nodes) levels[n.level] = (levels[n.level] || 0) + 1;
  const c = L.counts;
  if (c.workflows !== g.nodes.length) fail(`count of workflows ${c.workflows}, graph has ${g.nodes.length}`);
  if (c.calls !== nEdges) fail(`count of calls ${c.calls}, graph has ${nEdges}`);
  if (c.rawTables !== tables.length) fail(`count of raw tables ${c.rawTables}, graph has ${tables.length}`);
  for (const lv of uniq(Object.keys(levels).concat(Object.keys(c.levels)))) if (levels[lv] !== c.levels[lv]) fail(`count of ${lv} workflows ${c.levels[lv]}, graph has ${levels[lv]}`);
  const countLine = `${g.nodes.length} workflows · ${nEdges} calls · ${tables.length} raw tables`;
  if (!L.texts.some((t) => t.text === countLine)) fail(`the picture does not print "${countLine}"`);
  for (const s of [`${g.nodes.length} workflows and ${nEdges} calls`, `${tables.length} raw tables`]) if (!L.desc.includes(s)) fail(`the description does not say "${s}"`);
  if (!L.ariaLabel.includes(countLine.replace(/ ·/g, ","))) fail("the label does not carry the counts");

  // no overlaps
  const rects = L.boxes.map((b) => ({ ...b, h: b.h }));
  for (let a = 0; a < rects.length; a++) for (let b = a + 1; b < rects.length; b++) {
    if (overlap(rects[a], rects[b])) fail(`${rects[a].id} and ${rects[b].id} overlap`);
  }
  if (L.card) {
    for (const b of L.boxes) {
      const inside = b.x >= L.card.x && b.y >= L.card.y && b.x + b.w <= L.card.x + L.card.w && b.y + b.h <= L.card.y + L.card.h;
      if (b.level === "snapshot" && !inside) fail(`snapshot workflow ${b.id} is outside the snapshot card`);
      if (b.level !== "snapshot" && overlap(b, L.card)) fail(`${b.id} overlaps the snapshot card`);
    }
  }

  // no line through a box that is not its own end
  for (const r of L.routes) if (crossesBox(r.pts, L.boxes, [r.from, r.to])) fail(`the line of ${r.from} -> ${r.to} passes through a box`);
  for (const run of L.runs) {
    const ends = uniq(run.ids.flatMap((i) => (g.edges[i] ? [g.edges[i].from, g.edges[i].to] : [])));
    if (crossesBox(run.pts, L.boxes, ends)) fail(`a drawn line of ${run.ids.map((i) => g.edges[i] ? g.edges[i].from + " -> " + g.edges[i].to : i).join(", ")} passes through a box`);
  }
  for (const l of L.loops) for (const b of L.boxes) if (b.id !== l.from && rectsMeet(l.box, b)) fail(`the loop on ${l.from} overlaps ${b.id}`);

  // texts: clear of boxes and of each other, never two identical ones on one spot
  const inset = (r, m) => ({ x: r.x + m, y: r.y + m, w: r.w - 2 * m, h: r.h - 2 * m });
  const tbs = L.texts.map(textBox);
  L.texts.forEach((t, a) => {
    for (const b of L.boxes) if (rectsMeet(inset(tbs[a], 1), b)) fail(`text "${t.text}" overlaps ${b.id}`);
    for (let c = a + 1; c < L.texts.length; c++) {
      const u = L.texts[c];
      if (t.text === u.text && Math.abs(t.x - u.x) < 1 && Math.abs(t.y - u.y) < 1) fail(`two texts "${t.text}" sit at the same point`);
      else if (rectsMeet(inset(tbs[a], 1), inset(tbs[c], 1))) fail(`text "${t.text}" overlaps text "${u.text}"`);
    }
  });

  // where calls leave and arrive
  const seg = (a, b) => ({ x: Math.min(a[0], b[0]), y: Math.min(a[1], b[1]), w: Math.abs(b[0] - a[0]) || 0.01, h: Math.abs(b[1] - a[1]) || 0.01 });
  const same = (p, q) => Math.abs(p[0] - q[0]) < 0.6 && Math.abs(p[1] - q[1]) < 0.6;
  for (const r of L.routes) {
    const f = byId.get(r.from);
    if (!f) continue;
    const [x, y] = r.pts[0];
    if (Math.abs(x - f.x) < 0.6 && y > f.y + 0.6 && y < f.y + f.h - 0.6) fail(`the call ${r.from} -> ${r.to} leaves ${r.from} from its left side`);
    for (const q of L.routes) if (q !== r && same(r.pts[0], q.pts[q.pts.length - 1])) fail(`the call ${r.from} -> ${r.to} leaves from the point where ${q.from} -> ${q.to} arrives`);
  }
  const arrivals = new Map();
  for (const r of L.routes) {
    const k = r.to + "@" + r.pts[r.pts.length - 1].map((v) => Math.round(v * 2) / 2).join(",");
    if (!arrivals.has(k)) arrivals.set(k, new Set());
    arrivals.get(k).add(r.from);
  }
  for (const [k, from] of arrivals) if (from.size > 1) fail(`the calls from ${[...from].join(" and ")} arrive at one point on ${k.split("@")[0]}`);

  // lines clear of texts, of the card, and of loops that are not theirs
  const runName = (run) => run.ids.map((i) => (g.edges[i] ? g.edges[i].from + " -> " + g.edges[i].to : i)).join(", ");
  const cardIds = new Set(g.nodes.filter((n) => n.level === "snapshot").map((n) => n.id));
  for (const run of L.runs) {
    const touchesCard = run.ids.some((i) => g.edges[i] && (cardIds.has(g.edges[i].from) || cardIds.has(g.edges[i].to)));
    let hitText = null, hitCard = false;
    const hitLoops = new Set();
    for (let k = 1; k < run.pts.length; k++) {
      const sr = seg(run.pts[k - 1], run.pts[k]);
      L.texts.forEach((t, a) => { if (!hitText && rectsMeet(sr, inset(tbs[a], 2))) hitText = t.text; });
      if (L.card && !touchesCard && rectsMeet(sr, inset(L.card, 1))) hitCard = true;
      for (const l of L.loops) if (!run.ids.includes(l.i) && rectsMeet(sr, inset(l.box, 2))) hitLoops.add(l.from);
    }
    if (hitText) fail(`the line of ${runName(run)} passes through the text "${hitText}"`);
    if (hitCard) fail(`the line of ${runName(run)} passes through the snapshot card`);
    for (const id of hitLoops) fail(`the line of ${runName(run)} crosses the self-call loop on ${id}`);
  }
  for (const l of L.loops) {
    L.texts.forEach((t, a) => { if (t.text !== l.label && rectsMeet(inset(l.box, 1), tbs[a])) fail(`the loop on ${l.from} overlaps the text "${t.text}"`); });
    for (const l2 of L.loops) if (l2.i > l.i && rectsMeet(l.box, l2.box)) fail(`the loop on ${l.from} overlaps the loop on ${l2.from}`);
  }

  // inside the drawing
  const inside = (r, what) => { if (r.x < 0 || r.y < 0 || r.x + r.w > W || r.y + r.h > H) fail(`${what} is outside the ${W} x ${H} drawing`); };
  for (const b of L.boxes) inside(b, `box ${b.id}`);
  if (L.card) inside(L.card, "the snapshot card");
  for (const t of L.texts) inside(textBox(t), `text "${t.text}"`);
  for (const s of L.swatches) inside(s, `key swatch ${s.level}`);
  for (const k of L.keyLines) inside({ x: k.x1, y: k.y1, w: k.x2 - k.x1, h: 0 }, `key line ${k.kind}`);
  for (const r of L.routes) for (const [x, y] of r.pts) if (x < 0 || y < 0 || x > W || y > H) { fail(`the line of ${r.from} -> ${r.to} leaves the drawing`); break; }
  for (const l of L.loops) inside(l.box, `the loop on ${l.from}`);

  return fails.map((f) => `${name}: ${f}`);
}

// ---------- altered copies: things the row order does not know ----------
const clone = (x) => JSON.parse(JSON.stringify(x));
const node = (id, level, extra) => ({ id, level, description: `${id} (made up for the check)`, reads: [], appends: [], creates: [], calls: [], table: null, steps: [], ...extra });
const edge = (from, to, step, as) => ({ from, to, step, workflow: to, as, where: null, repeat: null, from_table: null, key: null, when: null, with: [] });

// 1. one extra event workflow, called by visit, calling one extra leaf with a new raw table
const g1 = clone(graph);
g1.nodes.push(node("extra_event", "event", { calls: ["raw_extra"] }));
g1.nodes.push(node("raw_extra", "leaf", { appends: ["raw_extra"], table: { name: "raw_extra" } }));
g1.edges.push(edge("visit", "extra_event", "extra_events", "extra"));
g1.edges.push(edge("extra_event", "raw_extra", "extra_record", null));

// 2. a deeper chain, a new participant-level workflow, a second caller of a known
//    leaf, a leaf nobody calls and one more snapshot view
const g2 = clone(g1);
g2.nodes.push(node("extra_followup", "event"));
g2.nodes.push(node("participant_extra", "participant"));
g2.nodes.push(node("raw_orphan", "leaf", { appends: ["raw_orphan"], table: { name: "raw_orphan" } }));
g2.nodes.push(node("snapshot_extra", "snapshot"));
g2.edges.push(edge("extra_event", "extra_followup", "followups", "followup"));
g2.edges.push(edge("extra_followup", "raw_ae", "followup_ae", "ae"));
g2.edges.push(edge("participant_record", "participant_extra", "extra_record", null));
g2.edges.push(edge("participant_extra", "raw_subj", "extra_subj", null));
g2.edges.push(edge("snapshot", "snapshot_extra", "extra_view", null));

// 3. cases found in review, each on its own copy of the graph
const cases = [];
const variant = (name, change, base = graph) => { const g = clone(base); change(g); cases.push([name, g]); };
const leafNode = (id, table) => node(id, "leaf", { appends: [table || id], table: { name: table || id } });
variant("A: visit calls raw_vs twice and raw_pk twice", (g) => g.edges.push(edge("visit", "raw_vs", "vs2", null), edge("visit", "raw_pk", "pk2", "pk")));
variant("B: visit calls itself", (g) => g.edges.push(edge("visit", "visit", "revisit", "visit")));
variant("C: upward call visit -> participant_record", (g) => g.edges.push(edge("visit", "participant_record", "back", null)));
variant("D: a cycle between two new events", (g) => {
  g.nodes.push(node("ev_a", "event"), node("ev_b", "event"));
  g.edges.push(edge("visit", "ev_a", "a", "a"), edge("ev_a", "ev_b", "b", "b"), edge("ev_b", "ev_a", "c", "a"));
});
variant("E: a cycle of new events nobody calls", (g) => {
  g.nodes.push(node("ev_a", "event"), node("ev_b", "event"));
  g.edges.push(edge("ev_a", "ev_b", "b", "b"), edge("ev_b", "ev_a", "c", "a"));
});
variant("F: a new leaf with callers in two rows", (g) => {
  g.nodes.push(leafNode("raw_x"));
  g.edges.push(edge("screening", "raw_x", "x1", null), edge("study_end", "raw_x", "x2", null));
});
variant("G: a leaf appending two tables of other names", (g) => { const n = g.nodes.find((x) => x.id === "raw_vs"); n.appends = ["vitals", "vitals_extra"]; n.table = { name: "vitals" }; });
variant("H: a leaf with a long table name", (g) => { g.nodes.push(leafNode("raw_long", "raw_concomitant_procedures_long")); g.edges.push(edge("adverse_event", "raw_long", "p", null)); });
variant("I: a tree workflow calling a snapshot workflow", (g) => g.edges.push(edge("study_end", "snapshot_ae", "snap", null)));
variant("J: upward call death -> enrollment", (g) => g.edges.push(edge("death", "enrollment", "x", null)));
variant("K: site calls itself", (g) => g.edges.push(edge("site", "site", "more", "site")));
variant("L: six new events under participant_record", (g) => {
  for (let i = 0; i < 6; i++) {
    g.nodes.push(node("new_ev" + i, "event"), leafNode("raw_new" + i));
    g.edges.push(edge("participant_record", "new_ev" + i, "s" + i, null), edge("new_ev" + i, "raw_new" + i, "r" + i, null));
  }
});
variant("M: lab_panel -> data_entry", (g) => g.edges.push(edge("lab_panel", "data_entry", "lab_entry", "entry")));
variant("N: a chain one column deeper", (g) => { g.nodes.push(node("lab_sub", "event")); g.edges.push(edge("lab_panel", "lab_sub", "sub", "sub"), edge("lab_sub", "raw_lb", "r", null)); });

// 4. cases from the third review: upward calls, cycles, self-calls everywhere
//    (in the card, on a chip), many callers of one leaf, new roots, long names,
//    empty and minimal graphs, and many cross calls at once
const long40 = "a_really_long_event_workflow_name_for_xx";
variant("R01: four upward calls", (g) => g.edges.push(
  edge("death", "enrollment", "u1", null), edge("lab_panel", "visit_schedule", "u2", null),
  edge("data_query", "participant_record", "u3", null), edge("treatment_end", "screening", "u4", null)));
variant("R02: a cycle of three new events", (g) => {
  g.nodes.push(node("ev_a", "event"), node("ev_b", "event"), node("ev_c", "event"));
  g.edges.push(edge("visit", "ev_a", "a", null), edge("ev_a", "ev_b", "b", null), edge("ev_b", "ev_c", "c", null), edge("ev_c", "ev_a", "d", null));
});
variant("R03: a cycle visit -> lab_panel -> data_entry -> visit", (g) => g.edges.push(edge("lab_panel", "data_entry", "x", "entry"), edge("data_entry", "visit", "y", null)));
variant("R04: self-calls on study, participant_record and snapshot_ae", (g) => g.edges.push(
  edge("study", "study", "again", null), edge("participant_record", "participant_record", "rerecord", null), edge("snapshot_ae", "snapshot_ae", "refresh", null)));
variant("R05: a self-call on the snapshot root", (g) => g.edges.push(edge("snapshot", "snapshot", "rerun", null)));
variant("R06: three repeated pairs from visit", (g) => g.edges.push(edge("visit", "raw_vs", "vs2", null), edge("visit", "raw_pk", "pk2", "pk"), edge("visit", "lab_panel", "lab2", null)));
variant("R07: a new leaf with four callers in different rows", (g) => {
  g.nodes.push(leafNode("raw_multi"));
  g.edges.push(edge("screening", "raw_multi", "m1", null), edge("visit", "raw_multi", "m2", null), edge("adverse_event", "raw_multi", "m3", null), edge("study_end", "raw_multi", "m4", null));
});
variant("R08: raw_ae with four more callers", (g) => g.edges.push(
  edge("site", "raw_ae", "m1", null), edge("screening", "raw_ae", "m2", null), edge("data_query", "raw_ae", "m3", null), edge("lab_panel", "raw_ae", "m4", null)));
variant("R09: a new site-level root nobody calls", (g) => {
  g.nodes.push(node("monitoring", "site"), node("monitor_visit", "event"), leafNode("raw_monitor"));
  g.edges.push(edge("monitoring", "monitor_visit", "mv", null), edge("monitor_visit", "raw_monitor", "r", null), edge("monitoring", "raw_site", "s", null));
});
variant("R10: a new participant-level root nobody calls", (g) => {
  g.nodes.push(node("screen_fail", "participant"), leafNode("raw_sf"));
  g.edges.push(edge("screen_fail", "raw_sf", "r", null), edge("screen_fail", "screening", "s", null));
});
variant("R11: ten more event workflows", (g) => {
  const callers = ["participant_record", "participant_record", "participant_record", "participant_record", "participant_record", "visit", "visit", "visit", "adverse_event", "adverse_event"];
  callers.forEach((c, i) => { g.nodes.push(node("xev" + i, "event"), leafNode("raw_xev" + i)); g.edges.push(edge(c, "xev" + i, "s" + i, null), edge("xev" + i, "raw_xev" + i, "r" + i, null)); });
});
variant("R12: an event with a 40-character id", (g) => {
  g.nodes.push(node(long40, "event"), leafNode("raw_long40"));
  g.edges.push(edge("participant_record", long40, "l", null), edge(long40, "raw_long40", "r", null), edge(long40, "raw_ae", "r2", null));
});
variant("R13: a 40-character id under visit that calls itself", (g) => {
  g.nodes.push(node(long40, "event"));
  g.edges.push(edge("visit", long40, "l", null), edge(long40, long40, "again", null), edge(long40, "raw_vs", "r", null));
});
variant("R14: no calls at all", (g) => { g.edges = []; });
variant("R15: no snapshot workflows", (g) => {
  const snap = new Set(g.nodes.filter((n) => n.level === "snapshot").map((n) => n.id));
  g.nodes = g.nodes.filter((n) => !snap.has(n.id)); g.edges = g.edges.filter((e) => !snap.has(e.from) && !snap.has(e.to));
});
variant("R16: study alone", (g) => { g.nodes = g.nodes.filter((n) => n.id === "study"); g.edges = []; });
variant("R17: a leaf calls a leaf, and a leaf calls itself", (g) => g.edges.push(edge("raw_ae", "raw_conmeds", "c", null), edge("raw_vs", "raw_vs", "again", null)));
variant("R18: snapshot_ae -> raw_ae and visit -> snapshot_query", (g) => g.edges.push(edge("snapshot_ae", "raw_ae", "x", null), edge("visit", "snapshot_query", "y", null)));
variant("R19: an upward call made twice", (g) => g.edges.push(edge("data_query", "participant_record", "u1", null), edge("data_query", "participant_record", "u2", null)));
const everything = (g) => {
  g.edges.push(edge("death", "enrollment", "u1", null), edge("lab_panel", "visit_schedule", "u2", null), edge("data_query", "participant_record", "u3", null));
  g.nodes.push(node("ev_a", "event"), node("ev_b", "event"), node("ev_c", "event"));
  g.edges.push(edge("visit", "ev_a", "a", null), edge("ev_a", "ev_b", "b", null), edge("ev_b", "ev_c", "c", null), edge("ev_c", "ev_a", "d", null));
  g.edges.push(edge("study", "study", "again", null), edge("participant_record", "participant_record", "rerecord", null), edge("snapshot_ae", "snapshot_ae", "refresh", null));
  g.edges.push(edge("visit", "raw_vs", "vs2", null), edge("visit", "raw_pk", "pk2", "pk"), edge("visit", "lab_panel", "lab2", null));
  g.nodes.push(leafNode("raw_multi"));
  g.edges.push(edge("screening", "raw_multi", "m1", null), edge("visit", "raw_multi", "m2", null), edge("adverse_event", "raw_multi", "m3", null), edge("study_end", "raw_multi", "m4", null));
  g.nodes.push(node("monitoring", "site"), node("monitor_visit", "event"), leafNode("raw_monitor"));
  g.edges.push(edge("monitoring", "monitor_visit", "mv", null), edge("monitor_visit", "raw_monitor", "r", null));
  for (let i = 0; i < 10; i++) { g.nodes.push(node("xev" + i, "event"), leafNode("raw_xev" + i)); g.edges.push(edge(i < 5 ? "participant_record" : "visit", "xev" + i, "s" + i, null), edge("xev" + i, "raw_xev" + i, "r" + i, null)); }
  g.nodes.push(node(long40, "event")); g.edges.push(edge("participant_record", long40, "l", null), edge(long40, "raw_ae", "r2", null));
};
variant("R20: everything at once", everything);
variant("R21: ten self-calls on events", (g) => { for (const id of ["screening", "enrollment", "deviations", "visit_schedule", "visit", "lab_panel", "adverse_events", "adverse_event", "treatment_end", "study_end"]) g.edges.push(edge(id, id, "again", null)); });
variant("R22: participant_record calls every leaf", (g) => { for (const n of graph.nodes) if (n.level === "leaf" && n.id !== "raw_subj") g.edges.push(edge("participant_record", n.id, "d_" + n.id, null)); });
variant("X1: study calls itself", (g) => g.edges.push(edge("study", "study", "again", null)));
variant("X2: enrollment calls itself", (g) => g.edges.push(edge("enrollment", "enrollment", "again", null)));
variant("X3: snapshot_ae calls itself", (g) => g.edges.push(edge("snapshot_ae", "snapshot_ae", "refresh", null)));
variant("X4: raw_vs calls itself", (g) => g.edges.push(edge("raw_vs", "raw_vs", "again", null)));
// R20 plus n calls between its event workflows, many of them upward, some repeated
const crossCalls = (n) => (g) => {
  everything(g);
  const ev = g.nodes.filter((x) => x.level === "event").map((x) => x.id);
  for (let i = 0; i < n; i++) { const a = ev[(i * 7 + 3) % ev.length], b = ev[(i * 3 + 1) % ev.length]; if (a !== b) g.edges.push(edge(a, b, "up" + i, null)); }
};
// These crowd the picture far past the real one, so they run on a kept graph:
// on the real graph they would fail each time a workflow is added.
const stressGraph = JSON.parse(readFileSync(join(ROOT, "tools/fixtures/stress-graph.json"), "utf8"));
for (const n of [10, 20, 30, 40]) variant(`S${n}: everything at once plus ${n} cross calls`, crossCalls(n), stressGraph);

const all = [
  ...check("site/data/graph.json", graph),
  ...check("graph + one new event, leaf and raw table", g1),
  ...check("graph + new chain, participant workflow, orphan leaf, snapshot view", g2),
  ...cases.flatMap(([name, g]) => check(name, g)),
];
if (all.length) {
  for (const f of all) console.log("FAIL: " + f);
  console.log(`workflow tree check: ${all.length} failure(s)`);
  process.exit(1);
}
const L = layoutWorkflowTree(graph);
console.log(`workflow tree check: ok (${L.counts.workflows} workflows, ${L.counts.calls} calls, ${L.counts.rawTables} raw tables; ${L.width} x ${L.height}; and ${2 + cases.length} altered graphs)`);
