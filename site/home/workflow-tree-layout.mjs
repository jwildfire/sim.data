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
  { boxes: [["adverse_events", "e1"], ["adverse_event", "e2"]], chips: ["raw_ae"] },
  { boxes: [["conmed", "e3"]], chips: ["raw_conmeds"] },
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

// ---------- boxes and lines meeting ----------
export function rectsMeet(a, b) { return a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h; }
export function segRect(a, b) {
  return { x: Math.min(a[0], b[0]), y: Math.min(a[1], b[1]), w: Math.abs(b[0] - a[0]) || 0.01, h: Math.abs(b[1] - a[1]) || 0.01 };
}
// Does a polyline pass through a box (inset by 1) other than the ones named in skip?
export function crossesBox(pts, boxes, skip) {
  for (let k = 1; k < pts.length; k++) {
    const s = segRect(pts[k - 1], pts[k]);
    for (const b of boxes) if (!skip.includes(b.id) && rectsMeet(s, { x: b.x + 1, y: b.y + 1, w: b.w - 2, h: b.h - 2 })) return true;
  }
  return false;
}

// Orthogonal router on a grid built from the obstacles' edges. The grid and
// what is blocked on it are worked out once; each call is then an A* search
// (Manhattan distance as the heuristic), where bends and running along other
// lines cost extra. route() returns null when there is no way through.
function makeRouter(obstacles, otherLines, bounds, extraX, extraY) {
  const X = new Set([bounds.x0]), Y = new Set();
  const addX = (x) => { if (x >= bounds.x0 && x <= bounds.x1) X.add(rnd(x)); };
  const addY = (y) => { if (y >= bounds.y0 && y <= bounds.y1) Y.add(rnd(y)); };
  for (const o of obstacles) { addX(o.x - 5); addX(o.x + o.w + 5); addY(o.y - 4); addY(o.y + o.h + 4); }
  for (const x of extraX) addX(x);
  for (const y of extraY) addY(y);
  const xs = [...X].sort((a, b) => a - b), ys = [...Y].sort((a, b) => a - b);
  const NX = xs.length, NY = ys.length, N = NX * NY;
  const xi = new Map(xs.map((x, i) => [x, i])), yi = new Map(ys.map((y, i) => [y, i]));
  const lb = (arr, v) => { let lo = 0, hi = arr.length; while (lo < hi) { const m = (lo + hi) >> 1; if (arr[m] < v) lo = m + 1; else hi = m; } return lo; };
  const nodeBad = new Uint8Array(N), hBad = new Uint8Array(N), vBad = new Uint8Array(N);
  for (const o of obstacles) {
    const x0 = o.x, x1 = o.x + o.w, y0 = o.y, y1 = o.y + o.h;
    const ia = lb(xs, x0), ja = lb(ys, y0);
    for (let j = ja; j < NY && ys[j] <= y1; j++) {
      for (let i = ia; i < NX && xs[i] <= x1; i++) nodeBad[j * NX + i] = 1;
      for (let i = Math.max(0, ia - 1); i < NX - 1 && xs[i] < x1; i++) if (xs[i + 1] > x0) hBad[j * NX + i] = 1;
    }
    for (let i = ia; i < NX && xs[i] <= x1; i++) for (let j = Math.max(0, ja - 1); j < NY - 1 && ys[j] < y1; j++) if (ys[j + 1] > y0) vBad[j * NX + i] = 1;
  }
  // running along another line: the length shared, per grid step
  const hAl = new Float32Array(N), vAl = new Float32Array(N);
  for (const p of otherLines) for (let k = 1; k < p.length; k++) {
    const [a, b] = [p[k - 1], p[k]];
    if (a[1] === b[1]) {
      const lo = Math.min(a[0], b[0]), hi = Math.max(a[0], b[0]);
      for (let j = lb(ys, a[1] - 4); j < NY && ys[j] < a[1] + 4; j++) for (let i = Math.max(0, lb(xs, lo) - 1); i < NX - 1 && xs[i] < hi; i++) {
        const ov = Math.min(hi, xs[i + 1]) - Math.max(lo, xs[i]);
        if (ov > 0) hAl[j * NX + i] += ov;
      }
    } else {
      const lo = Math.min(a[1], b[1]), hi = Math.max(a[1], b[1]);
      for (let i = lb(xs, a[0] - 4); i < NX && xs[i] < a[0] + 4; i++) for (let j = Math.max(0, lb(ys, lo) - 1); j < NY - 1 && ys[j] < hi; j++) {
        const ov = Math.min(hi, ys[j + 1]) - Math.max(lo, ys[j]);
        if (ov > 0) vAl[j * NX + i] += ov;
      }
    }
  }
  const DX = [1, 0, -1, 0], DY = [0, 1, 0, -1], BEND = 40;
  // ports: [{ p: point on the box, s: grid point just outside it, dir, cost }]; end: point on the
  // target's left side, entered heading right from endS (a grid point just left of it).
  function route(ports, end, endS) {
    const ei = xi.get(rnd(endS[0])), ej = yi.get(rnd(endS[1]));
    if (ei === undefined || ej === undefined || nodeBad[ej * NX + ei]) return null;
    const ex = xs[ei], ey = ys[ej];
    const g = new Float64Array(N * 4).fill(Infinity), prev = new Int32Array(N * 4).fill(-1), portOf = new Map();
    const heap = [];
    const push = (f, k) => {
      heap.push([f, k]);
      let n = heap.length - 1;
      while (n > 0) { const m = (n - 1) >> 1; if (heap[m][0] <= heap[n][0]) break; [heap[m], heap[n]] = [heap[n], heap[m]]; n = m; }
    };
    const pop = () => {
      const top = heap[0], last = heap.pop();
      if (heap.length) {
        heap[0] = last;
        let n = 0;
        for (;;) {
          const l = 2 * n + 1, r = l + 1;
          let m = n;
          if (l < heap.length && heap[l][0] < heap[m][0]) m = l;
          if (r < heap.length && heap[r][0] < heap[m][0]) m = r;
          if (m === n) break;
          [heap[m], heap[n]] = [heap[n], heap[m]]; n = m;
        }
      }
      return top;
    };
    const hst = (i, j) => Math.abs(xs[i] - ex) + Math.abs(ys[j] - ey);
    for (const q of ports) {
      const i = xi.get(rnd(q.s[0])), j = yi.get(rnd(q.s[1]));
      if (i === undefined || j === undefined || nodeBad[j * NX + i]) continue;
      const k = (j * NX + i) * 4 + q.dir;
      if (q.cost < g[k]) { g[k] = q.cost; portOf.set(k, q); push(q.cost + hst(i, j), k); }
    }
    let goal = -1;
    while (heap.length) {
      const [f, k] = pop();
      const d = k & 3, cell = k >> 2, i = cell % NX, j = (cell - i) / NX;
      if (f - hst(i, j) > g[k] + 1e-9) continue;
      if (i === ei && j === ej) { goal = k; break; }
      for (let nd = 0; nd < 4; nd++) {
        if (nd === ((d + 2) & 3)) continue;
        const ni = i + DX[nd], nj = j + DY[nd];
        if (ni < 0 || nj < 0 || ni >= NX || nj >= NY || nodeBad[nj * NX + ni]) continue;
        let step, al;
        if (nd === 0) { step = j * NX + i; if (hBad[step]) continue; al = hAl[step]; }
        else if (nd === 2) { step = j * NX + ni; if (hBad[step]) continue; al = hAl[step]; }
        else if (nd === 1) { step = j * NX + i; if (vBad[step]) continue; al = vAl[step]; }
        else { step = nj * NX + i; if (vBad[step]) continue; al = vAl[step]; }
        const len = Math.abs(xs[ni] - xs[i]) + Math.abs(ys[nj] - ys[j]);
        let nc = g[k] + len + (nd !== d ? BEND : 0) + 3 * al;
        if (ni === ei && nj === ej && nd !== 0) nc += BEND; // must end heading right, into the target
        const nk = (nj * NX + ni) * 4 + nd;
        if (nc < g[nk]) { g[nk] = nc; prev[nk] = k; push(nc + hst(ni, nj), nk); }
      }
    }
    if (goal < 0) return null;
    const pts = [end, endS];
    let k = goal;
    for (;;) {
      const cell = k >> 2, i = cell % NX, j = (cell - i) / NX;
      pts.push([xs[i], ys[j]]);
      if (prev[k] < 0) { pts.push(portOf.get(k).p); break; }
      k = prev[k];
    }
    return clean(pts.reverse());
  }
  return { route };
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
// A self-call loop that finds no free side asks for room above (then below)
// its row; a repeated call whose "×N" label finds no free stretch of line asks
// for a path of its own. The layout is then run again with that. Today's graph
// needs neither.
export function layoutWorkflowTree(whole) {
  const graph = treeGraph(whole);
  const room = { above: new Set(), below: new Set(), ownPath: new Set() };
  let L = layoutOnce(graph, room);
  for (let k = 0; k < 6 && (L.needRoom.length || L.needPath.length); k++) {
    let grew = false;
    for (const key of L.needRoom) {
      if (!room.above.has(key)) { room.above.add(key); grew = true; } else if (!room.below.has(key)) { room.below.add(key); grew = true; }
    }
    for (const key of L.needPath) if (!room.ownPath.has(key)) { room.ownPath.add(key); grew = true; }
    if (!grew) break;
    L = layoutOnce(graph, room);
  }
  delete L.needRoom;
  delete L.needPath;
  return L;
}

const loopLabelOf = (e) => (e.step === "requery" ? "re-query" : String(e.step || "calls itself").replace(/_/g, " "));

// The graph without the leaves whose table is kept with the run (run_only),
// and without the calls to them: such a table is no raw table of the study.
export function treeGraph(graph) {
  const nodes = graph && Array.isArray(graph.nodes) ? graph.nodes : [];
  const edges = graph && Array.isArray(graph.edges) ? graph.edges : [];
  const out = new Set(nodes.filter((n) => n && n.table && n.table.run_only).map((n) => n.id));
  return out.size ? { ...graph, nodes: nodes.filter((n) => !n || !out.has(n.id)), edges: edges.filter((e) => !out.has(e.from) && !out.has(e.to)) } : graph;
}

function layoutOnce(graph, room) {
  const problems = [];
  const needRoom = [];
  const needPath = [];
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
  // a self-call on a leaf gets its loop and label right of the chip
  const leafLoops = drawable.filter((e) => e.from === e.to && isLeaf(e.from));
  const leafPad = leafLoops.length ? Math.ceil(44 + Math.max(...leafLoops.map((e) => sansWidth(loopLabelOf(e), 20))) + 10) : 0;
  const W = Math.max(MIN_W, Math.ceil(chipsX + chipWidth + RMARGIN)) + leafPad;
  const XR = W - RMARGIN;

  // ----- rows top to bottom -----
  const P = new Map(); // id -> box
  let y = Y0;
  const rowKey = (r) => (r.boxes.length ? r.boxes[0][0] : r.chips[0] || "");
  liveRows.forEach((r, ri) => {
    if (room.above.has(rowKey(r))) y += 44;
    const n = r.chips.length;
    const stack = n ? n * CH + (n - 1) * CG : 0;
    const h = Math.max(stack, CH);
    const cy = y + h / 2;
    for (const [id, c] of r.boxes) P.set(id, { id, kind: "box", x: colX[c], y: cy - BH / 2, w: boxW(id), h: BH, cy, col: c, row: ri });
    let cyy = cy - stack / 2 + CH / 2;
    for (const id of r.chips) { P.set(id, { id, kind: "chip", x: chipsX, y: cyy - CH / 2, w: chipWidth, h: CH, cy: cyy, col: "shelf", row: ri }); cyy += CH + CG; }
    y += h + RG + (r.after || 0) + (room.below.has(rowKey(r)) ? 44 : 0);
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
    if (f.kind === "chip") plans.push({ e, f, t, shape: "gutter" });
    else if (t.kind === "chip") {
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
  const gutterX = (f, t) => Math.max(4, Math.min(f.x, t.x) - 14 - 8 * gutters++); // first guess only; see reroute below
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
  // lanes into chips from another row; one per source, shifted until it runs clear of boxes
  const leafLaneOf = new Map();
  const leafLaneClear = (lx, list) => list.every((p) => {
    const skip = [p.f.id, p.t.id];
    return lx > p.f.x + p.f.w + 4 && !blockedH(p.f.cy, p.f.x + p.f.w, lx, skip) && !blockedV(lx, p.f.cy, p.t.cy, skip) && !blockedH(p.t.cy, lx, p.t.x, skip);
  });
  for (const p of plans) {
    if (p.shape !== "leafLane" || leafLaneOf.has(p.f.id)) continue;
    const list = plans.filter((q) => q.shape === "leafLane" && q.f.id === p.f.id);
    const base = chipsX - 74 - 12 * leafLaneOf.size, taken = [...leafLaneOf.values()];
    const cands = [base];
    for (let k = 1; k <= 40; k++) cands.push(base + 6 * k, base - 6 * k);
    const ok = cands.find((lx) => lx < xS - 8 && lx > XL && !taken.some((t) => Math.abs(t - lx) < 6) && leafLaneClear(lx, list));
    leafLaneOf.set(p.f.id, ok ?? base);
  }
  for (const p of plans) if (p.shape === "leafLane") p.vx = leafLaneOf.get(p.f.id);

  for (const p of plans) if (p.shape === "gutter" && p.vx === undefined) p.vx = gutterX(p.f, p.t);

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
    const r = { i: e.i, from: e.from, to: e.to, shape: p.shape, pts: clean(pts), dy };
    if (p.shape === "gutter" || crossesBox(r.pts, treeBoxes, [f.id, t.id])) r.reroute = true;
    routes.push(r);
  }

  // ----- the left block: notes, then the snapshot card -----
  const bx0 = XL;
  const leftBoxesBottom = Math.max(Y0, ...treeBoxes.filter((b) => b.col[0] === "c").map((b) => b.y + b.h));
  let notesTop = leftBoxesBottom + 62;
  const lowerXs = [];
  for (const b of treeBoxes) if (b.y + b.h > notesTop - 40) lowerXs.push(b.x);
  for (const r of routes) if (!r.reroute) for (let k = 1; k < r.pts.length; k++) {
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
    if (g && g.kids.includes(e.to)) routes.push({ i: e.i, from: e.from, to: e.to, shape: "card", pts: clean([[f.x + 26, f.y + f.h], [f.x + 26, t.cy], [t.x, t.cy]]) });
    else { const gx = gutterX(f, t); routes.push({ i: e.i, from: e.from, to: e.to, shape: "gutter", pts: clean([Lt(f), [gx, f.cy], [gx, t.cy], [t.x, t.cy]]), dy: 0, reroute: true }); }
  }

  for (const r of routes) if (room.ownPath.has(r.from + ">" + r.to)) { r.reroute = true; r.ownPath = true; }

  // ----- every call arrives at a point of its own -----
  // (calls repeated between the same two workflows share theirs: they are drawn as one line with "×N calls")
  const byTarget = new Map();
  for (const r of routes) { if (!byTarget.has(r.to)) byTarget.set(r.to, []); byTarget.get(r.to).push(r); }
  for (const [tid, list] of byTarget) {
    const t = P.get(tid);
    const used = []; // [y or x, from, onTop]
    const clash = (v, from, onTop, tol) => used.some(([u, src, top]) => top === onTop && src !== from && Math.abs(u - v) < tol);
    const moved = [];
    for (const r of list.filter((q) => !q.reroute).concat(list.filter((q) => q.reroute))) {
      const z = r.pts[r.pts.length - 1];
      const onTop = !r.reroute && Math.abs(z[0] - t.x) >= 0.6;
      const v = onTop ? z[0] : r.reroute ? t.cy + (r.dy || 0) : z[1];
      if (clash(v, r.from, onTop, 0.6)) moved.push(r); else used.push([v, r.from, onTop]);
    }
    for (const r of moved) {
      // the same source's other call already has a point: share it
      const mate = used.find(([, src, top]) => src === r.from && !top);
      let dy = mate ? mate[0] - t.cy : null;
      if (dy === null) {
        const lim = t.h / 2 - 3;
        for (const gap of [6, 4, 2]) {
          for (let a = 0; a <= lim && dy === null; a += 1) for (const c of a ? [a, -a] : [0]) if (dy === null && !clash(t.cy + c, null, false, gap)) dy = c;
          if (dy !== null) break;
        }
      }
      if (dy === null) { problems.push(`no free point on ${tid} for the call ${r.from} -> ${r.to}`); continue; }
      if (!mate) used.push([t.cy + dy, r.from, false]);
      const n = r.pts.length, a = r.pts[n - 2], z = r.pts[n - 1];
      const horizontalEnd = !r.reroute && a && a[1] === z[1] && Math.abs(z[0] - t.x) < 0.6;
      if (horizontalEnd && n > 2 && r.pts[n - 3][0] === a[0]) {
        r.pts[n - 2] = [a[0], rnd(t.cy + dy)]; r.pts[n - 1] = [z[0], rnd(t.cy + dy)];
        r.pts = clean(r.pts);
        if (crossesBox(r.pts, [...P.values()], [r.from, r.to])) r.reroute = true;
      } else r.reroute = true;
      r.dy = dy;
    }
  }

  // ----- calls whose first route crosses a box: route them around every box -----
  // A call leaves its caller from the right, the top or the bottom (a line on a
  // box's left means "this box is called"), never from a point where another line
  // ends, and enters its callee from the left at its own point.
  const allBoxes = [...P.values()];
  const rerouted = routes.filter((r) => r.reroute);
  if (rerouted.length) {
    const ends = routes.filter((q) => !q.reroute).flatMap((q) => [q.pts[0], q.pts[q.pts.length - 1]]);
    const portXs = (f, yEdge) => {
      const out = [], mid = f.x + f.w / 2;
      for (let k = 0; k < 12 && out.length < 3; k++) for (const x of k ? [mid + 14 * k, mid - 14 * k] : [mid]) {
        if (x < f.x + 10 || x > f.x + f.w - 10 || out.length >= 3) continue;
        if (!ends.some((z) => Math.abs(z[1] - yEdge) < 0.6 && Math.abs(z[0] - x) < 8)) out.push(rnd(x));
      }
      return out;
    };
    const plan = rerouted.map((r) => {
      const f = P.get(r.from), t = P.get(r.to);
      // a repeated call that needs a stretch of line of its own for its label leaves from the top or bottom
      const ports = r.ownPath ? [] : [{ p: [f.x + f.w, f.cy], s: [f.x + f.w + 8, f.cy], dir: 0, cost: 0 }];
      for (const x of portXs(f, f.y + f.h)) ports.push({ p: [x, f.y + f.h], s: [x, f.y + f.h + 7], dir: 1, cost: 15 });
      for (const x of portXs(f, f.y)) ports.push({ p: [x, f.y], s: [x, f.y - 7], dir: 3, cost: 15 });
      const end = [t.x, rnd(t.cy + (r.dy || 0))];
      return { r, f, t, ports, end, endS: [t.x - 8, end[1]], card: f.col === "card" || t.col === "card" };
    });
    const extraX = plan.flatMap((q) => q.ports.map((p) => p.s[0]).concat(q.endS[0]));
    const extraY = plan.flatMap((q) => q.ports.map((p) => p.s[1]).concat(q.endS[1]));
    const fixedLines = routes.filter((q) => !q.reroute).map((q) => q.pts);
    const boxObs = allBoxes.map((b) => ({ x: b.x - 3, y: b.y - 3, w: b.w + 6, h: b.h + 6 }));
    const bounds = { x0: 6, x1: W - 6, y0: Y0 - 8, y1: Math.max(H, treeBottom + 40) - 6 };
    const routers = {};
    // keep clear of the notes and of the card, unless the call starts or ends in the card
    const textObs = texts.map((tx) => { const b = textBox(tx); return { x: b.x - 2, y: b.y - 2, w: b.w + 4, h: b.h + 4 }; });
    const routerFor = (card) => routers[card] || (routers[card] = makeRouter(card ? boxObs.concat(textObs) : boxObs.concat({ x: -50, y: notesTop - 30, w: bx1 + 58, h: 1e5 }), fixedLines, bounds, extraX, extraY));
    for (const q of plan) {
      const pts = routerFor(q.card).route(q.ports, q.end, q.endS);
      if (pts) { q.r.pts = pts; q.r.shape = "around"; delete q.r.ownPath; }
      else problems.push(`no route clear of the boxes for the call ${q.r.from} -> ${q.r.to}`);
      delete q.r.reroute;
    }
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
  for (const e of loops) kinds.add(e.dashed ? "dashed" : "solid");
  for (const [kind, label] of [["solid", "call that makes new events"], ["dashed", "call that runs on the same events"], ["rail", "trunk shared by both kinds"]]) {
    if (!kinds.has(kind)) continue;
    keyLines.push({ kind, x1: kx, y1: ky - 6, x2: kx + 40, y2: ky - 6 });
    text(kx + 50, ky, label, "wt-t-key", 21);
    kx += 50 + sansWidth(label, 21) + 44;
  }
  text(XR, ky, `${counts.workflows} workflows · ${counts.calls} calls · ${counts.rawTables} raw tables`, "wt-t-count", 21, 400, "end");


  // ----- self-calls: a loop on a free side of the box, clear of every line, box and text -----
  const placedBoxes = [...P.values()];
  const routeSegs = [];
  for (const r of routes) for (let k = 1; k < r.pts.length; k++) routeSegs.push([r.pts[k - 1], r.pts[k]]);
  const segHits = (rect) => routeSegs.some(([a, b]) => rectsMeet(segRect(a, b), rect));
  const boxHit = (rect, skip) => placedBoxes.some((b) => b.id !== skip && rectsMeet(rect, { x: b.x - 1, y: b.y - 1, w: b.w + 2, h: b.h + 2 }));
  const textHit = (rect) => texts.some((t) => rectsMeet(rect, textBox(t)));
  const inBounds = (rect) => rect.x >= 0 && rect.y >= Y0 - 12 && rect.x + rect.w <= W && rect.y + rect.h <= H;
  const routeEnds = routes.flatMap((r) => [r.pts[0], r.pts[r.pts.length - 1]]);
  const bezBox = (q) => {
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    for (let k = 0; k <= 32; k++) {
      const t = k / 32, u = 1 - t;
      const x = u * u * u * q[0][0] + 3 * u * u * t * q[1][0] + 3 * u * t * t * q[2][0] + t * t * t * q[3][0];
      const yy = u * u * u * q[0][1] + 3 * u * u * t * q[1][1] + 3 * u * t * t * q[2][1] + t * t * t * q[3][1];
      x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, yy); y1 = Math.max(y1, yy);
    }
    return { x: x0 - 1, y: y0 - 1, w: x1 - x0 + 2, h: y1 - y0 + 2 };
  };
  const loopOut = [];
  const loopBoxes = [];
  for (const e of loops) {
    const f = P.get(e.from);
    const label = loopLabelOf(e);
    const x2 = f.x + f.w, top = f.y, bot = f.y + f.h, cy = f.cy;
    const cands = [];
    // side: 0 left, 1 right, 2 top, 3 bottom; big loops first (today's look), then small ones
    const add = (side, ax, ay, reach, spread, ends) => {
      let q;
      if (side === 0) q = [[ax, ay - ends], [ax - reach, ay - spread], [ax - reach, ay + spread], [ax, ay + ends]];
      else if (side === 1) q = [[ax, ay - ends], [ax + reach, ay - spread], [ax + reach, ay + spread], [ax, ay + ends]];
      else if (side === 2) q = [[ax - ends, ay], [ax - spread, ay - reach], [ax + spread, ay - reach], [ax + ends, ay]];
      else q = [[ax - ends, ay], [ax - spread, ay + reach], [ax + spread, ay + reach], [ax + ends, ay]];
      const big = reach === 46;
      const box = big ? [{ x: ax - 36, y: ay - 24, w: 36, h: 48 }, { x: ax, y: ay - 24, w: 36, h: 48 }, { x: ax - 24, y: ay - 36, w: 48, h: 36 }, { x: ax - 24, y: ay, w: 48, h: 36 }][side] : bezBox(q);
      const d = `M${rnd(q[0][0])},${rnd(q[0][1])} C${rnd(q[1][0])},${rnd(q[1][1])} ${rnd(q[2][0])},${rnd(q[2][1])} ${rnd(q[3][0])},${rnd(q[3][1])}`;
      const labels = side === 0 ? [[box.x - 10, cy + 7, "end"]] : side === 1 ? [[box.x + box.w + 10, cy + 7, "start"]]
        : side === 2 ? [[box.x + box.w + 6, top - 10, "start"], [box.x - 6, top - 10, "end"]]
        : [[box.x + box.w + 6, bot + 24, "start"], [box.x - 6, bot + 24, "end"]];
      const anchorSpan = side < 2 ? { x: ax - 1, y: ay - ends - 2, w: 2, h: 2 * ends + 4 } : { x: ax - ends - 2, y: ay - 1, w: 2 * ends + 4, h: 2 };
      for (const [tx, ty, anchor] of labels) cands.push({ d, box, tx, ty, anchor, anchorSpan });
    };
    const axs = [];
    for (let ax = x2 - 30; ax >= f.x + 30; ax -= 14) axs.push(ax);
    axs.push(f.x + f.w / 2);
    for (const [reach, spread, ends] of [[46, 30, 6], [30, 14, 4]]) {
      add(0, f.x, cy, reach, spread, ends);
      add(1, x2, cy, reach, spread, ends);
      for (const ax of axs) add(2, ax, top, reach, spread, ends);
      for (const ax of axs) add(3, ax, bot, reach, spread, ends);
    }
    let best = null;
    for (const c of cands) {
      const tb = textBox({ x: c.tx, y: c.ty, text: label, fs: 20, weight: 400, anchor: c.anchor });
      if (boxHit(c.box, f.id) || boxHit(tb, null) || textHit(c.box) || textHit(tb) || segHits(c.box) || segHits(tb)) continue;
      if (loopBoxes.some((lb) => rectsMeet(lb, c.box) || rectsMeet(lb, tb))) continue;
      if (!inBounds(c.box) || !inBounds(tb)) continue;
      if (routeEnds.some(([x, yy]) => x >= c.anchorSpan.x && x <= c.anchorSpan.x + c.anchorSpan.w && yy >= c.anchorSpan.y && yy <= c.anchorSpan.y + c.anchorSpan.h)) continue;
      best = c; break;
    }
    if (!best) {
      if (f.row >= 0 && f.kind === "box") needRoom.push(rowKey(liveRows[f.row]));
      problems.push(`no free place for the loop on ${e.from}`);
      best = cands[0];
    }
    loopOut.push({ i: e.i, from: e.from, to: e.to, dashed: e.dashed, d: best.d, box: { x: rnd(best.box.x), y: rnd(best.box.y), w: rnd(best.box.w), h: rnd(best.box.h) }, label });
    loopBoxes.push(best.box);
    loopBoxes.push(textBox({ x: best.tx, y: best.ty, text: label, fs: 20, weight: 400, anchor: best.anchor }));
    text(best.tx, best.ty, label, "wt-t-muted", 20, 400, best.anchor);
  }

  // ----- a call made more than once between the same two workflows: "×N calls" on its own line -----
  const pairs = new Map();
  for (const e of drawable) if (e.from !== e.to) { const k = e.from + ">" + e.to; if (!pairs.has(k)) pairs.set(k, []); pairs.get(k).push(e.i); }
  const dupBySrc = new Map();
  for (const [k, list] of pairs) if (list.length > 1) { const src = k.split(">")[0]; if (!dupBySrc.has(src)) dupBySrc.set(src, []); dupBySrc.get(src).push({ k, list }); }
  const routeOf = new Map(routes.map((r) => [r.i, r]));
  // A stretch of line is the pair's own when no other call runs along it.
  const sharedV = (x, ya, yb, own) => routes.some((q) => !own.includes(q) && q.pts.some((c, j) => {
    const d = q.pts[j + 1];
    return d && c[0] === d[0] && Math.abs(c[0] - x) < 1 && Math.min(c[1], d[1]) < yb - 1 && Math.max(c[1], d[1]) > ya + 1;
  }));
  const sharedH = (y, xa, xb, own) => routes.some((q) => !own.includes(q) && q.pts.some((c, j) => {
    const d = q.pts[j + 1];
    return d && c[1] === d[1] && Math.abs(c[1] - y) < 1 && Math.min(c[0], d[0]) < xb - 1 && Math.max(c[0], d[0]) > xa + 1;
  }));
  const placeLabel = (label, pairList, f, ownOnly) => {
    const lw = sansWidth(label, 20);
    const want = Math.max(f.x + f.w + 20, (colX[lastCol] ?? f.x) + 30);
    const own = pairList.flatMap((pr) => pr.list.map((i) => routeOf.get(i)).filter(Boolean));
    let best = null;
    const tryAt = (x, yy, anchor, score) => {
      if (best && score >= best.score) return;
      const tb = textBox({ x, y: yy, text: label, fs: 20, weight: 400, anchor });
      if (boxHit(tb, null) || textHit(tb) || segHits(tb) || loopBoxes.some((lb) => rectsMeet(lb, tb)) || !inBounds(tb)) return;
      best = { x, y: yy, anchor, score };
    };
    for (const r of own) for (let k = 1; k < r.pts.length; k++) {
      const [a, b] = [r.pts[k - 1], r.pts[k]];
      if (a[1] !== b[1]) {
        // a vertical stretch of the pair's own: the label just right (or left) of it
        if (a[0] !== b[0]) continue;
        const ya = Math.min(a[1], b[1]), yb = Math.max(a[1], b[1]);
        if (yb - ya < 36 || (ownOnly && sharedV(a[0], ya, yb, own))) continue;
        for (let yy = ya + 26; yy <= yb - 8; yy += 10) {
          tryAt(a[0] + 8, yy, "start", 5000 + Math.abs(yy - f.cy));
          tryAt(a[0] - 8, yy, "end", 5000 + Math.abs(yy - f.cy) + 1);
        }
        continue;
      }
      const xa = Math.min(a[0], b[0]), xb = Math.max(a[0], b[0]);
      if (xb - xa < lw + 24) continue;
      if (ownOnly && sharedH(a[1], xa, xb, own)) continue;
      // the topmost and lowest of this pair's lines along this stretch
      let topY = a[1], botY = a[1];
      for (const q of own) for (let j = 1; j < q.pts.length; j++) {
        const [c, d] = [q.pts[j - 1], q.pts[j]];
        if (c[1] === d[1] && Math.abs(c[1] - a[1]) <= 6 && Math.min(c[0], d[0]) < xb && Math.max(c[0], d[0]) > xa) { topY = Math.min(topY, c[1]); botY = Math.max(botY, c[1]); }
      }
      const xs = [Math.min(Math.max(want, xa + 20), xb - 10 - lw)];
      for (let x = xa + 14; x <= xb - 10 - lw; x += 10) xs.push(x);
      for (const x of xs) {
        tryAt(x, topY - 6, "start", Math.abs(x - want));
        tryAt(x, botY + 21, "start", 2000 + Math.abs(x - want));
        // squeezed between this line and the next one
        for (let d = 1; d <= 4; d++) { tryAt(x, topY - 6 + d, "start", 3000 + d + Math.abs(x - want)); tryAt(x, botY + 21 - d, "start", 3000 + d + Math.abs(x - want)); }
      }
    }
    return best;
  };
  const nameOf = (pr) => `${chipLabel.get(pr.k.split(">")[1]) || pr.k.split(">")[1]} \u00d7${pr.list.length}`;
  for (const [src, list] of dupBySrc) {
    const f = P.get(src);
    // first: "×N calls" on a stretch of line that is that pair's own
    const left = [];
    for (const pr of list) {
      const label = `\u00d7${pr.list.length} calls`;
      const spot = placeLabel(label, [pr], f, true);
      if (spot) text(spot.x, spot.y, label, "wt-t-muted", 20, 400, spot.anchor); else left.push(pr);
    }
    if (!left.length) continue;
    // then: the rest named in one label, "raw_vs ×2, raw_pk ×2", on a line they share
    const label = left.map(nameOf).join(", ");
    const spot = placeLabel(label, left, f, false);
    if (spot) { text(spot.x, spot.y, label, "wt-t-muted", 20, 400, spot.anchor); continue; }
    // last: each on its own, "×N" short on its own stretch, else named on a shared one
    for (const pr of left) {
      const short = `\u00d7${pr.list.length}`;
      const a = placeLabel(short, [pr], f, true);
      if (a) { text(a.x, a.y, short, "wt-t-muted", 20, 400, a.anchor); continue; }
      const one = placeLabel(nameOf(pr), [pr], f, false);
      if (one) text(one.x, one.y, nameOf(pr), "wt-t-muted", 20, 400, one.anchor);
      else { problems.push(`no free place for the label of the repeated calls ${src} -> ${pr.k.split(">")[1]}`); needPath.push(pr.k); }
    }
  }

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
    counts, boxes, routes, runs, loops: loopOut, texts, keyLines, swatches, card, problems, needRoom, needPath,
    fontSize: FS,
  };
}

// Rough box of a text item, for bounds checks.
export function textBox(t) {
  const w = sansWidth(t.text, t.fs, t.weight);
  const x = t.anchor === "end" ? t.x - w : t.anchor === "middle" ? t.x - w / 2 : t.x;
  return { x, y: t.y - t.fs * 0.8, w, h: t.fs * 1.05 };
}
