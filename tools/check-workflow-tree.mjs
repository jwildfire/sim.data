// Check the homepage workflow tree against the workflow graph.
// Run from anywhere: node tools/check-workflow-tree.mjs   (Node 18 or later, no installs)
//
// It runs the layout (site/home/workflow-tree-layout.mjs) on site/data/graph.json
// and fails unless:
//  - every workflow in the graph is drawn exactly once, as a box or a chip;
//  - every Call edge is routed exactly once, from its caller's box to its
//    callee's box, and every stretch of its route is drawn;
//  - every raw table a leaf appends is shown on a chip;
//  - the counts in the picture equal the graph's;
//  - no two boxes or chips overlap, and the snapshot card holds only its own;
//  - no line (a call's route, a drawn stretch of line, or a self-call loop)
//    passes through a box or chip that is not its own caller or callee;
//  - no text overlaps a box, a chip or another text, and no two identical
//    texts sit at the same point;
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

function check(name, g) {
  const fails = [];
  const fail = (s) => fails.push(s);
  let L;
  try { L = layoutWorkflowTree(g); } catch (err) { return [`${name}: the layout threw: ${err.message}`]; }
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

// 3. cases found in review (14 altered graphs), each on its own copy of the graph
const cases = [];
const variant = (name, change) => { const g = clone(graph); change(g); cases.push([name, g]); };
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
