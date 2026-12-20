// Homepage workflow tree: the layout. Pure: graph in, positions out. No DOM.
//
// Input: the object in site/data/graph.json ({ nodes, edges }).
// Output: every box, chip, line, label and count of the picture, and its size.
// The drawing module (workflow-tree.mjs) only turns this into SVG, and
// tools/check-workflow-tree.mjs checks it against the graph in CI.
//
// The row order below is a reading order for the current workflows. A
// workflow, call or raw table it does not know is still placed: a new
// workflow gets its own row under the workflow that calls it, one column to
// the right; a new leaf joins the row of its caller. Anything that cannot be
// placed is listed in `problems`, and the check fails on it.

export const TREE_TITLE = "sim.data: one study as a tree of workflows";

// Rows, top to bottom, in the order of a participant's life. Each raw table
// chip sits in the row of the workflow that calls its leaf.
const ROW_HINTS = [
  { boxes: [["study", "c0"]], chips: ["raw_study"] },
  { boxes: [["site", "c1"]], chips: ["raw_site"] },
  { boxes: [["participant", "c2"]], chips: [], after: 20 },
  { boxes: [["participant_record", "c2"]], chips: ["raw_subj"] },
  { boxes: [["screening", "e1"]], chips: ["raw_ie", "raw_baseline"] },
  { boxes: [["enrollment", "e1"]], chips: ["raw_enroll", "raw_randomization"] },
  { boxes: [["deviations", "e1"]], chips: ["raw_pd"] },
  { boxes: [["visit_schedule", "e1"], ["visit", "e2"]], chips: ["raw_visit", "raw_vs", "raw_pk", "raw_overallresponse"] },
  { boxes: [["lab_panel", "e3"]], chips: ["raw_lb"] },
  { boxes: [["adverse_events", "e1"], ["adverse_event", "e2"]], chips: ["raw_conmeds", "raw_ae"] },
  { boxes: [["treatment_end", "e3"]], chips: ["raw_sdrgcomp"] },
  { boxes: [["anticancer", "e1"]], chips: ["raw_anticancer"] },
  { boxes: [["study_end", "e1"]], chips: ["raw_studcomp", "raw_consents"] },
  { boxes: [["death", "e2"]], chips: ["raw_death"] },
  { boxes: [["data_entry", "e3"]], chips: ["raw_dataent", "raw_datachg"] },
  { boxes: [["data_query", "e3"]], chips: ["raw_query"] },
];

// Column of a new workflow by its level; events go one column right of their caller.
const LEVEL_COL = { study: "c0", site: "c1", participant: "c2" };
export const LEVELS = ["study", "site", "participant", "event", "leaf", "snapshot"];
const LEVEL_KEY_LABEL = { leaf: "raw table (leaf)" };

const FS = 22, CW = 0.6, PADX = 12, CHIP_PADX = 14, BH = 32, CH = 28, CG = 4, RG = 8;
const Y0 = 112, XL = 22, MIN_W = 1600, MIN_H = 1000, RMARGIN = 20;
const KID_H = 28, KID_GAP = 6;

const rnd = (v) => Math.round(v * 100) / 100;
const uniq = (a) => a.filter((x, i) => a.indexOf(x) === i);
const monoW = (s) => s.length * FS * CW;
const boxW = (s) => Math.ceil(monoW(s) + 2 * PADX);
const chipW = (s) => Math.ceil(monoW(s) + 2 * CHIP_PADX);

// Width of system sans text, estimated from Helvetica-like advance widths.
const NARROW = { i: 0.222, j: 0.222, l: 0.222, f: 0.278, t: 0.278, r: 0.333, " ": 0.278, ".": 0.278, ",": 0.278,
  ":": 0.278, ";": 0.278, "'": 0.191, "’": 0.222, "(": 0.333, ")": 0.333, "-": 0.333, "·": 0.333, I: 0.278, "/": 0.278 };
const WIDE = { m: 0.833, w: 0.722, M: 0.833, W: 0.944, "×": 0.584, _: 0.556 };
export function sansWidth(s, fs, weight) {
  let em = 0;
  for (const ch of String(s)) {
    if (NARROW[ch] !== undefined) em += NARROW[ch];
    else if (WIDE[ch] !== undefined) em += WIDE[ch];
    else if (/[cksvxyz]/.test(ch)) em += 0.5;
    else if (/[A-Z]/.test(ch)) em += 0.667;
    else em += 0.556;
  }
  return em * fs * ((weight || 400) >= 600 ? 1.04 : 1.0);
}
function wrap(s, fs, width) {
  const words = s.split(" "), lines = [];
  let cur = "";
  for (const w of words) {
    const t = cur ? cur + " " + w : w;
    if (sansWidth(t, fs) > width && cur) { lines.push(cur); cur = w; } else cur = t;
  }
  if (cur) lines.push(cur);
  return lines;
}

// ---------- geometry helpers ----------
function polyLen(p) { let s = 0; for (let i = 1; i < p.length; i++) s += Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]); return s; }
function pointAt(p, d) {
  for (let i = 1; i < p.length; i++) {
    const l = Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]);
    if (d <= l || i === p.length - 1) { const f = l ? Math.min(1, d / l) : 0; return [p[i - 1][0] + (p[i][0] - p[i - 1][0]) * f, p[i - 1][1] + (p[i][1] - p[i - 1][1]) * f]; }
    d -= l;
  }
  return p[p.length - 1];
}
function trim(p, a, b) {
  const L = polyLen(p);
  if (L < a + b + 6) return null;
  const out = [pointAt(p, a)];
  let acc = 0;
  for (let i = 1; i < p.length; i++) {
    acc += Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]);
    if (acc > a && acc < L - b) out.push(p[i]);
  }
  out.push(pointAt(p, L - b));
  return out;
}
function roundPath(p, r) {
  let d = `M${rnd(p[0][0])},${rnd(p[0][1])}`;
  for (let i = 1; i < p.length - 1; i++) {
    const [x0, y0] = p[i - 1], [x1, y1] = p[i], [x2, y2] = p[i + 1];
    const l1 = Math.hypot(x1 - x0, y1 - y0), l2 = Math.hypot(x2 - x1, y2 - y1);
    if (!l1 || !l2) continue;
    const rr = Math.min(r, l1 / 2, l2 / 2);
    const ax = x1 - (x1 - x0) / l1 * rr, ay = y1 - (y1 - y0) / l1 * rr;
    const bx = x1 + (x2 - x1) / l2 * rr, by = y1 + (y2 - y1) / l2 * rr;
    d += ` L${rnd(ax)},${rnd(ay)} Q${rnd(x1)},${rnd(y1)} ${rnd(bx)},${rnd(by)}`;
  }
  const z = p[p.length - 1];
  return d + ` L${rnd(z[0])},${rnd(z[1])}`;
}
// Drop repeated points and points in the middle of a straight run.
function clean(pts) {
  const p = [];
  for (const q of pts) { const r = [rnd(q[0]), rnd(q[1])]; const l = p[p.length - 1]; if (!l || l[0] !== r[0] || l[1] !== r[1]) p.push(r); }
  const out = [p[0]];
  for (let i = 1; i < p.length; i++) {
    const a = out[out.length - 1], b = p[i], c = p[i + 1];
    if (c && ((a[0] === b[0] && b[0] === c[0]) || (a[1] === b[1] && b[1] === c[1]))) continue;
    out.push(b);
  }
  return out;
}

// Split routes into runs that share the same set of edges, so a shared trunk is drawn once.
function decompose(list, problems) {
  const H = new Map(), V = new Map();
  const add = (m, k, v) => { if (!m.has(k)) m.set(k, []); m.get(k).push(v); };
  const ok = [];
  for (const r of list) {
    let good = true;
    for (let i = 0; i < r.pts.length - 1; i++) {
      const [x1, y1] = r.pts[i], [x2, y2] = r.pts[i + 1];
      if (y1 !== y2 && x1 !== x2) { good = false; problems.push(`diagonal line in the call ${r.from} -> ${r.to}`); break; }
    }
    if (!good || r.pts.length < 2) continue;
    ok.push(r);
    for (let i = 0; i < r.pts.length - 1; i++) {
      const [x1, y1] = r.pts[i], [x2, y2] = r.pts[i + 1];
      if (y1 === y2) add(H, y1, { a: Math.min(x1, x2), b: Math.max(x1, x2), id: r.i });
      else add(V, x1, { a: Math.min(y1, y2), b: Math.max(y1, y2), id: r.i });
    }
  }
  const cover = (m, k, u, v) => {
    const lo = Math.min(u, v), hi = Math.max(u, v);
    return uniq(m.get(k).filter((s) => s.a <= lo + 1e-6 && s.b >= hi - 1e-6).map((s) => s.id)).sort((p, q) => p - q);
  };
  const breaks = (m, k, u, v) => {
    const lo = Math.min(u, v), hi = Math.max(u, v);
    const set = new Set([u, v]);
    for (const s of m.get(k)) for (const z of [s.a, s.b]) if (z > lo + 1e-6 && z < hi - 1e-6) set.add(z);
    return [...set].sort((p, q) => (u <= v ? p - q : q - p));
  };
  const runs = new Map();
  for (const r of ok) {
    let cur = null;
    const store = (c) => {
      const lo = c.pts[0].join(","), hi = c.pts[c.pts.length - 1].join(",");
      const sig = c.key + "|" + (lo < hi ? lo + "|" + hi : hi + "|" + lo);
      if (!runs.has(sig)) runs.set(sig, { ids: c.key.split(",").map(Number), pts: c.pts });
    };
    const piece = (p, q, key) => {
      if (cur && cur.key === key) cur.pts.push(q);
      else { if (cur) store(cur); cur = { key, pts: [p, q] }; }
    };
    for (let i = 0; i < r.pts.length - 1; i++) {
      const [x1, y1] = r.pts[i], [x2, y2] = r.pts[i + 1];
      if (y1 === y2) {
        const b = breaks(H, y1, x1, x2);
        for (let j = 0; j < b.length - 1; j++) piece([b[j], y1], [b[j + 1], y1], cover(H, y1, b[j], b[j + 1]).join(","));
      } else {
        const b = breaks(V, x1, y1, y2);
        for (let j = 0; j < b.length - 1; j++) piece([x1, b[j]], [x1, b[j + 1]], cover(V, x1, b[j], b[j + 1]).join(","));
      }
    }
    if (cur) store(cur);
  }
  return [...runs.values()].map((run) => ({ ids: run.ids, pts: clean(run.pts) }));
}

// ---------- the layout ----------
export function layoutWorkflowTree(graph) {
  const problems = [];
  const nodes = graph && Array.isArray(graph.nodes) ? graph.nodes : [];
  const rawEdges = graph && Array.isArray(graph.edges) ? graph.edges : [];
  const byId = new Map();
  for (const n of nodes) {
    if (!n || typeof n.id !== "string") { problems.push("a workflow without an id"); continue; }
    if (byId.has(n.id)) problems.push("workflow listed twice: " + n.id);
    else byId.set(n.id, n);
  }
  const ids = [...byId.keys()];
  const edges = rawEdges.map((e, i) => ({ i, from: e.from, to: e.to, step: e.step, as: e.as === undefined ? null : e.as, dashed: e.as === null || e.as === undefined }));
  const drawable = [];
  for (const e of edges) {
    if (byId.has(e.from) && byId.has(e.to)) drawable.push(e);
    else problems.push(`call to or from a workflow not in the graph: ${e.from} -> ${e.to}`);
  }
  const level = (id) => byId.get(id).level;
  const isLeaf = (id) => level(id) === "leaf";
  const isSnap = (id) => level(id) === "snapshot";
  const isTree = (id) => !isLeaf(id) && !isSnap(id);
  const tablesOf = (n) => uniq([...(Array.isArray(n.appends) ? n.appends : []), n.table && n.table.name].filter((t) => typeof t === "string" && t));

  // ----- counts, from the graph -----
  const levelCounts = {};
  for (const n of byId.values()) levelCounts[n.level] = (levelCounts[n.level] || 0) + 1;
  const leafTables = uniq(ids.filter(isLeaf).flatMap((id) => tablesOf(byId.get(id))));
  const counts = {
    workflows: byId.size,
    calls: edges.length,
    rawTables: leafTables.length,
    solid: edges.filter((e) => !e.dashed).length,
    dashed: edges.filter((e) => e.dashed).length,
    levels: levelCounts,
  };
  const otherLevels = Object.keys(levelCounts).filter((l) => !LEVELS.includes(l)).sort();

  // ----- rows: the known order first -----
  const rows = ROW_HINTS.map((h) => ({ boxes: h.boxes.filter(([id]) => byId.has(id) && isTree(id)), chips: [], hintChips: h.chips, after: h.after || 0 }));
  const rowOf = new Map(), colOf = new Map();
  for (const r of rows) for (const [id, c] of r.boxes) { rowOf.set(id, r); colOf.set(id, c); }

  // ----- workflows the order does not know: a row under their first caller -----
  const treeCallers = (id) => uniq(drawable.filter((e) => e.to === id && e.from !== id && isTree(e.from)).map((e) => e.from));
  const insertAfter = (home, row) => {
    let k = rows.indexOf(home) + 1;
    while (k < rows.length && rows[k].extra) k++;
    rows.splice(k, 0, row);
  };
  const placeNew = (id, home) => {
    let col = LEVEL_COL[level(id)];
    if (!col) {
      const hc = home ? colOf.get(home) : null;
      col = !hc || hc[0] === "c" ? "e1" : "e" + (Number(hc.slice(1)) + 1);
    }
    const row = { boxes: [[id, col]], chips: [], extra: true, after: 0 };
    if (home) insertAfter(rowOf.get(home), row); else rows.push(row);
    rowOf.set(id, row); colOf.set(id, col);
  };
  let pending = ids.filter((id) => isTree(id) && !rowOf.has(id));
  while (pending.length) {
    const still = [];
    let moved = false;
    for (const id of pending) {
      const callers = treeCallers(id);
      const placed = callers.filter((c) => rowOf.has(c));
      if (callers.length && !placed.length) { still.push(id); continue; }
      const home = placed.sort((a, b) => rows.indexOf(rowOf.get(a)) - rows.indexOf(rowOf.get(b)))[0] || null;
      placeNew(id, home);
      moved = true;
    }
    if (!moved) { for (const id of still) placeNew(id, null); break; }
    pending = still;
  }

  // ----- raw-table chips: in the row of the workflow that calls the leaf -----
  const chipRow = new Map();
  for (const r of rows) for (const id of r.hintChips || []) {
    if (!byId.has(id) || !isLeaf(id) || chipRow.has(id)) continue;
    if (drawable.some((e) => e.to === id && r.boxes.some(([b]) => b === e.from))) { r.chips.push(id); chipRow.set(id, r); }
  }
  let orphanRow = null;
  for (const id of ids.filter(isLeaf)) {
    if (chipRow.has(id)) continue;
    const homes = uniq(drawable.filter((e) => e.to === id && rowOf.has(e.from)).map((e) => rowOf.get(e.from)));
    let r = homes.sort((a, b) => rows.indexOf(a) - rows.indexOf(b))[0];
    if (!r) { if (!orphanRow) orphanRow = { boxes: [], chips: [], extra: true, after: 0 }; r = orphanRow; }
    r.chips.push(id); chipRow.set(id, r);
  }
  if (orphanRow) rows.push(orphanRow);
  const liveRows = rows.filter((r) => r.boxes.length || r.chips.length);

  // ----- columns -----
  const colRank = (c) => (c[0] === "c" ? 0 : 10) + Number(c.slice(1));
  const cols = uniq(liveRows.flatMap((r) => r.boxes.map((b) => b[1]))).sort((a, b) => colRank(a) - colRank(b));
  const colW = {};
  for (const r of liveRows) for (const [id, c] of r.boxes) colW[c] = Math.max(colW[c] || 0, boxW(id));
  const chipLabel = new Map();
  for (const id of ids.filter(isLeaf)) { const t = tablesOf(byId.get(id)); chipLabel.set(id, t.length ? t.join(" + ") : id); }
  let chipWidth = 0;
  for (const r of liveRows) for (const id of r.chips) chipWidth = Math.max(chipWidth, chipW(chipLabel.get(id)));
  const lastCol = cols[cols.length - 1];
  const gap = {};
  for (const c of cols) gap[c] = c === lastCol ? 80 : ({ c0: 22, c1: 22, c2: 34, e1: 30 }[c] ?? 56);
  const placeCols = () => {
    const colX = {};
    let x = XL;
    for (const c of cols) { colX[c] = x; x += colW[c] + gap[c]; }
    return { colX, chipsX: x };
  };
  let { colX, chipsX } = placeCols();
  const spare = MIN_W - RMARGIN - (chipsX + chipWidth);
  if (spare > 0 && cols.length) {
    const mids = cols.filter((c) => c[0] === "e" && c !== "e1" && c !== lastCol);
    let used = 0;
    const give = (c, w) => { gap[c] += spare * w; used += w; };
    if (cols.includes("c2") && lastCol !== "c2") give("c2", 0.2);
    if (cols.includes("e1") && lastCol !== "e1") give("e1", 0.15);
    for (const c of mids) give(c, 0.2 / mids.length);
    give(lastCol, 1 - used);
    ({ colX, chipsX } = placeCols());
  }
  if (!cols.length) chipsX = XL + 400;
  const W = Math.max(MIN_W, Math.ceil(chipsX + chipWidth + RMARGIN));
  const XR = W - RMARGIN;

  // ----- rows top to bottom -----
  const P = new Map(); // id -> box
  let y = Y0;
  liveRows.forEach((r, ri) => {
    const n = r.chips.length;
    const stack = n ? n * CH + (n - 1) * CG : 0;
    const h = Math.max(stack, CH);
    const cy = y + h / 2;
    for (const [id, c] of r.boxes) P.set(id, { id, kind: "box", x: colX[c], y: cy - BH / 2, w: boxW(id), h: BH, cy, col: c, row: ri });
    let cyy = cy - stack / 2 + CH / 2;
    for (const id of r.chips) { P.set(id, { id, kind: "chip", x: chipsX, y: cyy - CH / 2, w: chipWidth, h: CH, cy: cyy, col: "shelf", row: ri }); cyy += CH + CG; }
    y += h + RG + (r.after || 0);
  });
  const treeBottom = y - RG;
  const treeBoxes = [...P.values()];

  // ----- routing: every call becomes an orthogonal polyline -----
  const Rt = (b, dy = 0) => [b.x + b.w, b.cy + dy];
  const Lt = (b, dy = 0) => [b.x, b.cy + dy];
  const hits = (b, skip) => !skip.includes(b.id);
  const blockedV = (x, y1, y2, skip) => treeBoxes.some((b) => hits(b, skip) && x > b.x - 2 && x < b.x + b.w + 2 && Math.max(y1, y2) > b.y - 2 && Math.min(y1, y2) < b.y + b.h + 2);
  const blockedH = (yy, x1, x2, skip) => treeBoxes.some((b) => hits(b, skip) && yy > b.y - 2 && yy < b.y + b.h + 2 && Math.max(x1, x2) > b.x - 2 && Math.min(x1, x2) < b.x + b.w + 2);
  const colRight = (c) => colX[c] + colW[c];
  const xS = chipsX - 52; // where a group of chips splits
  const plans = [];
  const loops = [];
  const later = []; // calls into or out of the snapshot card, routed once the card is placed
  for (const e of drawable) {
    if (isSnap(e.from) || isSnap(e.to)) { later.push(e); continue; }
    if (e.from === e.to) { loops.push(e); continue; }
    const f = P.get(e.from), t = P.get(e.to);
    if (!f || !t) { problems.push(`call not placed: ${e.from} -> ${e.to}`); continue; }
    const skip = [f.id, t.id];
    if (t.kind === "chip") {
      if (t.row === f.row) plans.push({ e, f, t, shape: liveRows[t.row].chips.length === 1 ? "leafStraight" : "leafSplit" });
      else plans.push({ e, f, t, shape: "leafLane" });
    } else if (t.row === f.row && t.x > f.x + f.w) plans.push({ e, f, t, shape: "side" });
    else if (t.col === f.col && t.row > f.row && !blockedV(f.x + 28, f.y + f.h, t.y, skip)) plans.push({ e, f, t, shape: "down" });
    else plans.push({ e, f, t, shape: "tbd" });
  }
  // bottom route: down from the source's bottom, then right into the target
  const trunkX = (f, t) => (f.col[0] === "c" && t.col[0] === "e" ? f.x + f.w - 22 : f.x + 26);
  const bottomOK = (p) => {
    const bx = trunkX(p.f, p.t), skip = [p.f.id, p.t.id];
    return p.t.row > p.f.row && p.t.x > bx + 10 && !blockedV(bx, p.f.y + p.f.h, p.t.cy, skip) && !blockedH(p.t.cy, bx, p.t.x, skip);
  };
  const tbdBySrc = new Map();
  for (const p of plans) if (p.shape === "tbd") { if (!tbdBySrc.has(p.f.id)) tbdBySrc.set(p.f.id, []); tbdBySrc.get(p.f.id).push(p); }
  const laneSrc = [];
  for (const [src, list] of tbdBySrc) {
    if (list.every(bottomOK)) for (const p of list) { p.shape = "bottom"; p.vx = trunkX(p.f, p.t); }
    else laneSrc.push(src);
  }
  // a lane in the gap right of the source's column; earlier rows take the outer lanes
  const laneOf = new Map();
  for (const c of cols) {
    const list = laneSrc.filter((s) => P.get(s).col === c).sort((a, b) => P.get(a).row - P.get(b).row);
    list.forEach((s, i) => laneOf.set(s, colRight(c) + 18 + 12 * (list.length - 1 - i)));
  }
  let gutters = 0;
  const gutterX = (f, t) => Math.max(4, Math.min(f.x, t.x) - 14 - 8 * gutters++);
  for (const src of laneSrc) {
    const lx = laneOf.get(src);
    for (const p of tbdBySrc.get(src)) {
      const skip = [p.f.id, p.t.id];
      const laneOK = lx < p.t.x - 10 && !blockedH(p.f.cy, p.f.x + p.f.w, lx, skip) && !blockedV(lx, p.f.cy, p.t.cy, skip) && !blockedH(p.t.cy, lx, p.t.x, skip);
      if (laneOK) { p.shape = "lane"; p.vx = lx; }
      else if (bottomOK(p)) { p.shape = "bottom"; p.vx = trunkX(p.f, p.t); }
      else { p.shape = "gutter"; p.vx = gutterX(p.f, p.t); }
    }
  }
  // lanes into chips from another row; one per source
  const leafLaneOf = new Map();
  for (const p of plans) if (p.shape === "leafLane" && !leafLaneOf.has(p.f.id)) leafLaneOf.set(p.f.id, chipsX - 74 - 12 * leafLaneOf.size);
  for (const p of plans) if (p.shape === "leafLane") p.vx = leafLaneOf.get(p.f.id);

  // ----- where each call arrives: spread the arrivals on a box's left side -----
  const spread = (n, sp) => [...Array(n)].map((_, i) => (i - (n - 1) / 2) * sp);
  const arrive = new Map();
  for (const p of plans) {
    if (p.shape === "down") continue;
    if (!arrive.has(p.t.id)) arrive.set(p.t.id, []);
    arrive.get(p.t.id).push(p);
  }
  for (const [tid, list] of arrive) {
    const t = P.get(tid);
    let dys;
    if (t.kind === "chip") {
      const same = list.filter((p) => p.f.row === t.row), cross = list.filter((p) => p.f.row !== t.row);
      const ord = same.concat(cross);
      const n = ord.length;
      if (uniq(ord.map((p) => p.f.id)).length === 1) dys = spread(n, 6);
      else if (n === 2) dys = [-4, 6];
      else dys = spread(n, Math.min(10, (CH - 8) / Math.max(1, n - 1)));
      ord.forEach((p, i) => (p.dy = dys[i]));
    } else {
      const above = list.filter((p) => p.f.cy < t.cy).sort((a, b) => (b.vx ?? 0) - (a.vx ?? 0));
      const side = list.filter((p) => p.f.cy === t.cy);
      const below = list.filter((p) => p.f.cy > t.cy).sort((a, b) => (a.vx ?? 0) - (b.vx ?? 0));
      const ord = above.concat(side, below);
      const n = ord.length;
      dys = n === 1 ? [0] : n === 2 ? [-7, 7] : spread(n, Math.min(8, 24 / (n - 1)));
      ord.forEach((p, i) => (p.dy = dys[i]));
    }
  }
  const routes = [];
  for (const p of plans) {
    const { f, t, e } = p, dy = p.dy || 0;
    let pts;
    switch (p.shape) {
      case "leafStraight": case "side": pts = [Rt(f, dy), [t.x, t.cy + dy]]; break;
      case "leafSplit": pts = [Rt(f), [xS, f.cy], [xS, t.cy + dy], [t.x, t.cy + dy]]; break;
      case "leafLane": case "lane": pts = [Rt(f), [p.vx, f.cy], [p.vx, t.cy + dy], [t.x, t.cy + dy]]; break;
      case "down": pts = [[f.x + 28, f.y + f.h], [f.x + 28, t.y]]; break;
      case "bottom": pts = [[p.vx, f.y + f.h], [p.vx, t.cy + dy], [t.x, t.cy + dy]]; break;
      default: pts = [Lt(f), [p.vx, f.cy], [p.vx, t.cy + dy], [t.x, t.cy + dy]];
    }
    routes.push({ i: e.i, from: e.from, to: e.to, shape: p.shape, pts: clean(pts) });
  }

  // ----- the left block: notes, then the snapshot card -----
  const bx0 = XL;
  const leftBoxesBottom = Math.max(Y0, ...treeBoxes.filter((b) => b.col[0] === "c").map((b) => b.y + b.h));
  let notesTop = leftBoxesBottom + 62;
  const lowerXs = [];
  for (const b of treeBoxes) if (b.y + b.h > notesTop - 40) lowerXs.push(b.x);
  for (const r of routes) for (let k = 1; k < r.pts.length; k++) {
    const [x1, y1] = r.pts[k - 1], [x2, y2] = r.pts[k];
    if (x1 === x2 && Math.max(y1, y2) > notesTop - 40) lowerXs.push(x1);
  }
  let bx1 = Math.min(XR, ...lowerXs) - 30;
  if (bx1 - bx0 < 320) { notesTop = treeBottom + 60; bx1 = Math.min(XR, bx0 + 560); }
  const texts = [];
  const text = (x, yy, s, cls, fs, weight, anchor) => texts.push({ x: rnd(x), y: rnd(yy), text: s, cls, fs, weight: weight || 400, anchor: anchor || "start" });
  let ny = notesTop;
  const note = (s, fs, cls) => { for (const line of wrap(s, fs, bx1 - bx0 - 4)) { text(bx0, ny, line, cls, fs); ny += fs * 1.38; } };
  const leaves = ids.filter(isLeaf);
  const sameName = leaves.every((id) => { const t = tablesOf(byId.get(id)); return t.length === 1 && t[0] === id; });
  note("Top to bottom: one participant’s life, from screening to the end of study, then the data entry it causes.", 21, "wt-t-note");
  ny += 10;
  note(sameName
    ? `The ${leaves.length} leaf workflows each append one raw table of the same name, so each is drawn as that table: the green chips on the right.`
    : `The ${leaves.length} leaf workflows are each drawn as the raw tables they append: the green chips on the right.`, 20, "wt-t-muted");
  ny += 10;
  const levelList = LEVELS.concat(otherLevels).filter((l) => levelCounts[l]).map((l) => `${levelCounts[l]} ${l}`).join(", ");
  note(`${counts.workflows} workflows: ${levelList}.`, 20, "wt-t-muted");
  const notesBottom = ny - 20 * 1.38 + 8;

  // snapshot card: each root with the snapshot workflows it calls
  const snaps = ids.filter(isSnap);
  const snapRoots = snaps.filter((id) => !drawable.some((e) => e.to === id && e.from !== id && isSnap(e.from)));
  if (snaps.length && !snapRoots.length) snapRoots.push(snaps[0]);
  const groups = [];
  const inCard = new Set();
  for (const r of snapRoots) { inCard.add(r); groups.push({ root: r, kids: [] }); }
  for (const g of groups) for (const e of drawable) if (e.from === g.root && isSnap(e.to) && !inCard.has(e.to)) { g.kids.push(e.to); inCard.add(e.to); }
  for (const id of snaps) if (!inCard.has(id)) { groups[0].kids.push(id); inCard.add(id); }
  let card = null;
  let H = Math.max(MIN_H, Math.ceil(treeBottom + 16));
  if (groups.length) {
    const groupsH = groups.reduce((s, g) => s + BH + 14 + g.kids.length * (KID_H + KID_GAP) - (g.kids.length ? KID_GAP : 14), 0) + (groups.length - 1) * 14;
    const cardH = 22 + 26 + 26 + 18 + groupsH + 20;
    if (H - 16 - cardH < notesBottom + 20) H = Math.ceil(notesBottom + 20 + cardH + 16);
    const cardY = H - 16 - cardH;
    card = { x: bx0 - 2, y: cardY, w: bx1 - bx0 + 4, h: cardH };
    text(bx0 + 16, cardY + 34, groups.length === 1 ? "Run afterward, as a second root" : `Run afterward, as ${groups.length} more roots`, "wt-t-card", 21, 650);
    text(bx0 + 16, cardY + 62, "the tables as they stood on one date", "wt-t-muted", 20);
    const sx = bx0 + 16;
    let sy = cardY + 84;
    for (const g of groups) {
      P.set(g.root, { id: g.root, kind: "box", x: sx, y: sy, w: boxW(g.root), h: BH, cy: sy + BH / 2, col: "card", row: -1 });
      let ky = sy + BH + 14;
      for (const id of g.kids) { P.set(id, { id, kind: "box", x: sx + 58, y: ky, w: boxW(id), h: KID_H, cy: ky + KID_H / 2, col: "card", row: -1 }); ky += KID_H + KID_GAP; }
      sy = (g.kids.length ? ky - KID_GAP : sy + BH) + 14;
    }
  }
  for (const e of later) {
    const f = P.get(e.from), t = P.get(e.to);
    if (!f || !t) { problems.push(`call not placed: ${e.from} -> ${e.to}`); continue; }
    if (e.from === e.to) { loops.push(e); continue; }
    const g = groups.find((x) => x.root === e.from);
    let pts;
    if (g && g.kids.includes(e.to)) pts = [[f.x + 26, f.y + f.h], [f.x + 26, t.cy], [t.x, t.cy]];
    else { const gx = gutterX(f, t); pts = [Lt(f), [gx, f.cy], [gx, t.cy], [t.x, t.cy]]; }
    routes.push({ i: e.i, from: e.from, to: e.to, shape: g ? "card" : "gutter", pts: clean(pts) });
  }

  // ----- lines: shared stretches drawn once -----
  const runs = decompose(routes, problems).map((run) => {
    const styles = uniq(run.ids.map((i) => edges[i].dashed));
    const kind = run.ids.length > 1 && styles.length > 1 ? "rail" : edges[run.ids[0]].dashed ? "dashed" : "solid";
    let vert = 0;
    for (let k = 1; k < run.pts.length; k++) vert += Math.abs(run.pts[k][1] - run.pts[k - 1][1]);
    const tp = trim(run.pts, 8, 8);
    return { ids: run.ids, kind, pts: run.pts, d: roundPath(run.pts, 10), knock: tp ? roundPath(tp, 10) : null, vert };
  }).sort((a, b) => (b.vert > 30) - (a.vert > 30));
  const loopOut = [];
  for (const e of loops) {
    const f = P.get(e.from);
    const d = `M${rnd(f.x)},${rnd(f.cy - 6)} C${rnd(f.x - 46)},${rnd(f.cy - 30)} ${rnd(f.x - 46)},${rnd(f.cy + 30)} ${rnd(f.x)},${rnd(f.cy + 6)}`;
    loopOut.push({ i: e.i, from: e.from, to: e.to, dashed: e.dashed, d, box: { x: f.x - 36, y: f.cy - 24, w: 36, h: 48 } });
    const label = e.step === "requery" ? "re-query" : String(e.step || "calls itself").replace(/_/g, " ");
    text(f.x - 46, f.cy + 7, label, "wt-t-muted", 20, 400, "end");
  }
  // label a call made more than once between the same two workflows
  const pairCount = {};
  for (const e of drawable) if (e.from !== e.to) pairCount[e.from + ">" + e.to] = (pairCount[e.from + ">" + e.to] || 0) + 1;
  for (const [k, c] of Object.entries(pairCount)) {
    if (c < 2) continue;
    const f = P.get(k.split(">")[0]);
    if (!f) continue;
    const lx = f.col[0] === "e" || f.col[0] === "c" ? Math.max(f.x + f.w + 20, (colX[lastCol] ?? f.x) + 30) : f.x + f.w + 20;
    text(lx, f.cy - 9, `×${c} calls`, "wt-t-muted", 20);
  }

  // ----- title band: title, level key, line key, counts -----
  text(XL, 50, TREE_TITLE, "wt-t-title", 34, 650);
  const swatches = [];
  let lx = XR;
  const keyLevels = LEVELS.filter((l) => levelCounts[l]).concat(otherLevels);
  for (const lv of keyLevels.slice().reverse()) {
    const label = LEVEL_KEY_LABEL[lv] || lv;
    text(lx, 51, label, "wt-t-key", 21, 400, "end");
    lx -= sansWidth(label, 21) + 10;
    swatches.push({ level: lv, x: rnd(lx - 18), y: 35, w: 18, h: 18, rx: lv === "leaf" ? 9 : 4 });
    lx -= 18 + 30;
  }
  const keyLines = [];
  const ky = 88;
  let kx = XL;
  const kinds = new Set(runs.map((r) => r.kind));
  for (const l of loopOut) kinds.add(l.dashed ? "dashed" : "solid");
  for (const [kind, label] of [["solid", "call that makes new events"], ["dashed", "call that runs on the same events"], ["rail", "trunk shared by both kinds"]]) {
    if (!kinds.has(kind)) continue;
    keyLines.push({ kind, x1: kx, y1: ky - 6, x2: kx + 40, y2: ky - 6 });
    text(kx + 50, ky, label, "wt-t-key", 21);
    kx += 50 + sansWidth(label, 21) + 44;
  }
  text(XR, ky, `${counts.workflows} workflows · ${counts.calls} calls · ${counts.rawTables} raw tables`, "wt-t-count", 21, 400, "end");

  // ----- boxes and chips, one per workflow -----
  const boxes = [];
  for (const id of ids) {
    const b = P.get(id);
    if (!b) { problems.push("workflow not placed: " + id); continue; }
    const n = byId.get(id);
    const chip = b.kind === "chip";
    boxes.push({
      id, level: n.level, kind: b.kind, x: rnd(b.x), y: rnd(b.y), w: b.w, h: b.h, cy: rnd(b.cy),
      rx: chip ? b.h / 2 : 7, hub: id === "participant_record",
      label: chip ? chipLabel.get(id) : id, labelX: rnd(b.x + (chip ? CHIP_PADX : PADX)), labelY: rnd(b.cy + FS * 0.35),
      tables: chip ? tablesOf(n) : [],
      tooltip: `${id} (${n.level})${n.description ? ": " + n.description : ""}`,
    });
  }

  const desc = `${counts.workflows} workflows and ${counts.calls} calls from sim.data's workflow graph. Left to right: study, site, participant, the events of one participant's life, and the ${counts.rawTables} raw tables the leaf workflows append. The snapshot workflows are shown apart.`;
  return {
    width: W, height: H, title: TREE_TITLE, desc,
    ariaLabel: `${TREE_TITLE}: ${counts.workflows} workflows, ${counts.calls} calls, ${counts.rawTables} raw tables.`,
    counts, boxes, routes, runs, loops: loopOut, texts, keyLines, swatches, card, problems,
    fontSize: FS,
  };
}

// Rough box of a text item, for bounds checks.
export function textBox(t) {
  const w = sansWidth(t.text, t.fs, t.weight);
  const x = t.anchor === "end" ? t.x - w : t.anchor === "middle" ? t.x - w / 2 : t.x;
  return { x, y: t.y - t.fs * 0.8, w, h: t.fs * 1.05 };
}
