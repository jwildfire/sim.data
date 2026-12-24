// Design page: reads ../data/graph.json and draws the workflow map, the
// workflow details, the tables view and the live examples in the text.
// Everything taken from the graph is placed with textContent or as an SVG
// attribute; nothing goes through innerHTML.

const LEVELS = ["study", "site", "participant", "event", "leaf", "snapshot", "reference"];
const PARAM_ORDER = ["workflow", "as", "repeat", "from", "key", "where", "with", "when"];
const PARAM_NOTE = {
  workflow: "the workflow it runs",
  as: "event type of each new row; without it the callee runs over the same events",
  repeat: "how many children each parent gets",
  from: "a table joined in: one child per row of it",
  key: "names each child within its parent",
  where: "keeps a child only when true",
  with: "columns set or replaced on each child",
  when: "runs the step only when true for the run parameters",
};
const HASH_PREFIX = "workflow=";

// The SVG namespace, read from the parser rather than written out.
let svgNs = null;
function SVG_NS() {
  if (!svgNs) {
    const doc = new DOMParser().parseFromString("<svg></svg>", "text/html");
    svgNs = doc.body.firstChild.namespaceURI;
  }
  return svgNs;
}

// ---------- small DOM helpers ----------

function el(tag, props, ...kids) {
  const e = document.createElement(tag);
  if (props) {
    for (const [k, v] of Object.entries(props)) {
      if (v === undefined || v === null || v === false) continue;
      if (k === "class") e.className = v;
      else if (k === "text") e.textContent = v;
      else e.setAttribute(k, v === true ? "" : String(v));
    }
  }
  for (const k of kids.flat()) {
    if (k === null || k === undefined || k === false) continue;
    e.appendChild(typeof k === "string" ? document.createTextNode(k) : k);
  }
  return e;
}

function svg(tag, attrs, ...kids) {
  const e = document.createElementNS(SVG_NS(), tag);
  if (attrs) {
    for (const [k, v] of Object.entries(attrs)) {
      if (v === undefined || v === null) continue;
      if (k === "class") e.setAttribute("class", v);
      else if (k === "text") e.textContent = v;
      else e.setAttribute(k, String(v));
    }
  }
  for (const k of kids.flat()) if (k) e.appendChild(k);
  return e;
}

function code(text) {
  return el("code", { text });
}

function lvlBadge(level) {
  return el("span", { class: "lvl lvl-" + (LEVELS.includes(level) ? level : "reference"), text: level });
}

function wfLink(id) {
  return el("a", { href: "#" + HASH_PREFIX + encodeURIComponent(id) }, code(id));
}

function isSet(v) {
  if (v === null || v === undefined) return false;
  if (typeof v === "string") return v.length > 0;
  if (Array.isArray(v)) return v.length > 0;
  if (typeof v === "object") return Object.keys(v).length > 0;
  return true;
}

function arr(v) {
  if (Array.isArray(v)) return v;
  if (v === null || v === undefined) return [];
  return [v];
}

// ---------- the model ----------

export function buildModel(g) {
  const nodes = new Map();
  for (const n of g.nodes || []) {
    nodes.set(n.id, {
      ...n,
      reads: arr(n.reads),
      appends: arr(n.appends),
      creates: arr(n.creates),
      calls: arr(n.calls),
      steps: arr(n.steps),
      callers: [],
      out: [],
    });
  }
  const edges = [];
  for (const e of g.edges || []) {
    if (!nodes.has(e.from) || !nodes.has(e.to)) continue;
    const edge = { from: e.from, to: e.to, step: e.step, as: e.as || null, kind: e.as ? "new" : "same" };
    edges.push(edge);
    nodes.get(e.from).out.push(edge);
    const callers = nodes.get(e.to).callers;
    if (!callers.includes(e.from)) callers.push(e.from);
  }
  const levelIndex = (l) => {
    const i = LEVELS.indexOf(l);
    return i < 0 ? LEVELS.length : i;
  };
  // Roots: no caller other than itself. The study comes first.
  const roots = [...nodes.values()]
    .filter((n) => n.callers.every((c) => c === n.id))
    .sort((a, b) => levelIndex(a.level) - levelIndex(b.level) || a.id.localeCompare(b.id));
  // Depth-first order from the roots, following Calls in step order.
  const order = new Map();
  const visit = (id) => {
    if (order.has(id)) return;
    order.set(id, order.size);
    for (const e of nodes.get(id).out) visit(e.to);
  };
  for (const r of roots) visit(r.id);
  const rest = [...nodes.keys()].filter((id) => !order.has(id)).sort();
  for (const id of rest) visit(id);

  const tableToLeaf = new Map();
  for (const n of nodes.values()) {
    if (n.table && n.table.name) tableToLeaf.set(n.table.name, n.id);
    else for (const t of n.appends) if (!tableToLeaf.has(t)) tableToLeaf.set(t, n.id);
  }
  const reference = arr(g.reference);
  const refNames = new Set(reference.map((r) => r.table));
  const levels = LEVELS.filter((l) => l !== "reference" && [...nodes.values()].some((n) => n.level === l));
  // Unknown levels (none today) go after the known ones.
  for (const n of nodes.values()) if (!LEVELS.includes(n.level) && !levels.includes(n.level)) levels.push(n.level);
  return { nodes, edges, roots, order, tableToLeaf, reference, refNames, levels, levelIndex };
}

function reach(model, start, dir) {
  const seen = new Set();
  const stack = [start];
  while (stack.length) {
    const id = stack.pop();
    const n = model.nodes.get(id);
    if (!n) continue;
    const next = dir === "down" ? n.out.map((e) => e.to) : n.callers;
    for (const m of next) {
      if (!seen.has(m)) {
        seen.add(m);
        stack.push(m);
      }
    }
  }
  return seen;
}

// Shortest chain of Calls from a root to id: a list of {id, as}.
export function chainTo(model, id) {
  const starts = model.roots.length ? model.roots.map((r) => r.id) : [id];
  for (const root of starts) {
    const prev = new Map([[root, null]]);
    const queue = [root];
    while (queue.length) {
      const cur = queue.shift();
      if (cur === id) {
        const chain = [];
        let c = cur;
        while (c !== null) {
          const p = prev.get(c);
          chain.unshift({ id: c, as: p ? p.as : null });
          c = p ? p.from : null;
        }
        return chain;
      }
      for (const e of model.nodes.get(cur).out) {
        if (!prev.has(e.to)) {
          prev.set(e.to, { from: cur, as: e.as });
          queue.push(e.to);
        }
      }
    }
  }
  return [{ id, as: null }];
}

// ---------- layout ----------

const BOX_W = 176;
const BOX_H = 30;
const BOX_H2 = 44;
const COL_W = 224;
const GAP = 12;
const TOP = 44;
const LEFT = 16;

export function layout(model, shownLevels) {
  const cols = model.levels.filter((l) => shownLevels.has(l));
  const pos = new Map();
  let height = TOP;
  cols.forEach((level, ci) => {
    const colNodes = [...model.nodes.values()]
      .filter((n) => n.level === level)
      .sort((a, b) => model.order.get(a.id) - model.order.get(b.id));
    let y = TOP;
    for (const n of colNodes) {
      const folded = shownLevels.has("leaf") ? 0 : n.out.filter((e) => model.nodes.get(e.to).level === "leaf").length;
      const h = folded ? BOX_H2 : BOX_H;
      const ys = n.callers.filter((c) => c !== n.id && pos.has(c)).map((c) => pos.get(c).y + pos.get(c).h / 2);
      const want = ys.length ? ys.reduce((a, b) => a + b, 0) / ys.length - h / 2 : y;
      const top = Math.max(y, Math.round(want));
      pos.set(n.id, { x: LEFT + ci * COL_W, y: top, w: BOX_W, h, col: ci, folded });
      y = top + h + GAP;
    }
    height = Math.max(height, y);
  });
  return { cols, pos, width: LEFT * 2 + Math.max(1, cols.length) * COL_W - (COL_W - BOX_W) + 40, height: height + 16 };
}

function edgePath(a, b) {
  if (a === b) {
    const x = a.x + a.w;
    return `M${x},${a.y + 7} C${x + 34},${a.y - 14} ${x + 34},${a.y + a.h + 14} ${x},${a.y + a.h - 7}`;
  }
  const ay = a.y + a.h / 2;
  const by = b.y + b.h / 2;
  if (b.col > a.col) {
    const x1 = a.x + a.w;
    const x2 = b.x;
    const mx = (x1 + x2) / 2;
    return `M${x1},${ay} C${mx},${ay} ${mx},${by} ${x2 - 2},${by}`;
  }
  if (b.col === a.col) {
    const x = a.x + a.w;
    const bulge = 22 + Math.min(40, Math.abs(by - ay) / 5);
    return `M${x},${ay} C${x + bulge},${ay} ${x + bulge},${by} ${x + 2},${by}`;
  }
  const x1 = a.x;
  const x2 = b.x + b.w;
  const mx = (x1 + x2) / 2;
  return `M${x1},${ay} C${mx},${ay} ${mx},${by} ${x2 + 2},${by}`;
}

function shortLabel(id, max) {
  return id.length > max ? id.slice(0, max - 1) + "…" : id;
}

// ---------- the page ----------

const state = {
  model: null,
  shown: new Set(),
  selected: null,
  query: "",
  source: null, // "map" or "list" when the selection came from there
};

const refs = {};

function mapView() {
  const { model } = state;
  const box = refs.mapBox;
  box.replaceChildren();
  const lay = layout(model, state.shown);
  if (!lay.cols.length) {
    box.appendChild(el("p", { class: "map-empty", text: "No level is selected. Tick a level above to draw it." }));
    refs.svg = null;
    return;
  }
  const s = svg("svg", {
    width: lay.width,
    height: lay.height,
    viewBox: `0 0 ${lay.width} ${lay.height}`,
    role: "group",
    "aria-label": "Workflow map: workflows in columns by level, with Call lines between them",
  });
  const defs = svg(
    "defs",
    null,
    svg("marker", { id: "arr", viewBox: "0 0 10 10", refX: 9, refY: 5, markerWidth: 7, markerHeight: 7, orient: "auto" },
      svg("path", { d: "M0,0 L10,5 L0,10 z", class: "arrow" })),
    svg("marker", { id: "arr-lit", viewBox: "0 0 10 10", refX: 9, refY: 5, markerWidth: 7, markerHeight: 7, orient: "auto" },
      svg("path", { d: "M0,0 L10,5 L0,10 z", class: "arrow-lit" })),
  );
  s.appendChild(defs);
  lay.cols.forEach((level, ci) => {
    const x = LEFT + ci * COL_W - 8;
    s.appendChild(svg("rect", { class: "band", x, y: 6, width: BOX_W + 16, height: lay.height - 12, rx: 8 }));
    s.appendChild(svg("text", { class: "band-label", x: x + 10, y: 28, text: level }));
  });
  const edgeLayer = svg("g", { "aria-hidden": "true" });
  const nodeLayer = svg("g");
  s.appendChild(edgeLayer);
  s.appendChild(nodeLayer);
  refs.edgeEls = [];
  for (const e of model.edges) {
    const a = lay.pos.get(e.from);
    const b = lay.pos.get(e.to);
    if (!a || !b) continue;
    const p = svg("path", { class: "edge" + (e.kind === "same" ? " same" : ""), d: edgePath(a, b), "marker-end": "url(#arr)" });
    p.appendChild(svg("title", { text: `${e.from} calls ${e.to}` + (e.as ? ` as ${e.as} events` : " over the same events") + ` (step ${e.step})` }));
    edgeLayer.appendChild(p);
    refs.edgeEls.push({ e, p });
  }
  refs.nodeEls = new Map();
  for (const [id, p] of lay.pos) {
    const n = model.nodes.get(id);
    const g = svg("g", {
      class: "node",
      tabindex: 0,
      role: "button",
      "data-id": id,
      transform: `translate(${p.x},${p.y})`,
      "aria-label": `${id}, ${n.level} workflow. Open details.`,
    });
    g.appendChild(svg("title", { text: `${id}: ${n.description || ""}` }));
    g.appendChild(svg("rect", { class: "box ls-" + (LEVELS.includes(n.level) ? n.level : "reference"), width: p.w, height: p.h, rx: 6 }));
    g.appendChild(svg("text", { x: 10, y: 19, text: shortLabel(id, 22) }));
    if (p.folded) g.appendChild(svg("text", { class: "extra", x: 10, y: 35, text: `+ ${p.folded} leaf call${p.folded > 1 ? "s" : ""}` }));
    g.addEventListener("click", () => select(id, "map"));
    g.addEventListener("keydown", (ev) => {
      if (ev.key === "Enter" || ev.key === " ") {
        ev.preventDefault();
        select(id, "map");
      }
    });
    nodeLayer.appendChild(g);
    refs.nodeEls.set(id, { g, p });
  }
  box.appendChild(s);
  refs.svg = s;
  paintSelection();
}

function paintSelection() {
  const s = refs.svg;
  if (!s) return;
  const id = state.selected;
  const has = id && state.model.nodes.has(id);
  s.classList.toggle("has-sel", Boolean(has));
  const up = has ? reach(state.model, id, "up") : new Set();
  const down = has ? reach(state.model, id, "down") : new Set();
  const lit = new Set([...up, ...down]);
  if (has) lit.add(id);
  for (const [nid, { g }] of refs.nodeEls) {
    g.classList.toggle("selected", nid === id);
    g.classList.toggle("dim", Boolean(has) && !lit.has(nid));
  }
  for (const { e, p } of refs.edgeEls) {
    const onPathUp = up.has(e.from) && (up.has(e.to) || e.to === id);
    const onPathDown = (e.from === id || down.has(e.from)) && down.has(e.to);
    const on = Boolean(has) && (onPathUp || onPathDown);
    p.classList.toggle("lit", on);
    p.classList.toggle("dim", Boolean(has) && !on);
    p.setAttribute("marker-end", on ? "url(#arr-lit)" : "url(#arr)");
  }
}

function scrollNodeIntoMap(id) {
  const hit = refs.nodeEls && refs.nodeEls.get(id);
  if (!hit) return;
  const box = refs.mapBox;
  const { p } = hit;
  if (p.x < box.scrollLeft || p.x + p.w > box.scrollLeft + box.clientWidth) box.scrollLeft = Math.max(0, p.x - 40);
  if (p.y < box.scrollTop || p.y + p.h > box.scrollTop + box.clientHeight) box.scrollTop = Math.max(0, p.y - 40);
}

function listView() {
  const { model } = state;
  const q = state.query.trim().toLowerCase();
  const ul = refs.list;
  ul.replaceChildren();
  let count = 0;
  for (const level of model.levels) {
    const items = [...model.nodes.values()]
      .filter((n) => n.level === level)
      .filter((n) => !q || n.id.toLowerCase().includes(q) || (n.description || "").toLowerCase().includes(q))
      .sort((a, b) => a.id.localeCompare(b.id));
    if (!items.length) continue;
    ul.appendChild(el("li", { class: "group", text: level }));
    for (const n of items) {
      const a = el("a", { href: "#" + HASH_PREFIX + encodeURIComponent(n.id), text: n.id, title: n.description || null });
      if (n.id === state.selected) a.setAttribute("aria-current", "true");
      a.addEventListener("click", () => {
        state.source = "list";
      });
      ul.appendChild(el("li", null, a));
      count++;
    }
  }
  if (!count) ul.appendChild(el("li", { class: "none", text: "No workflow matches." }));
  refs.listCount.textContent = q ? `${count} of ${model.nodes.size} workflows match.` : "";
}

function chipList(items, make) {
  const ul = el("ul", { class: "chips" });
  if (!items.length) {
    ul.appendChild(el("li", { class: "empty", text: "none" }));
    return ul;
  }
  for (const it of items) ul.appendChild(el("li", null, make(it)));
  return ul;
}

function tableChip(name) {
  const { model } = state;
  if (name === "ev") return el("span", { title: "the events this workflow runs over" }, code("ev"));
  if (model.refNames.has(name)) return el("a", { href: "#ref-" + name, title: "reference table" }, code(name));
  const leaf = model.tableToLeaf.get(name);
  if (leaf) return el("a", { href: "#table-" + name, title: `output table, appended by ${leaf}` }, code(name));
  return code(name);
}

export function callParams(c) {
  const dl = el("dl", { class: "params" });
  for (const k of PARAM_ORDER) {
    const v = c[k];
    if (!isSet(v)) continue;
    const dt = el("dt", { text: k });
    let dd;
    if (k === "workflow") {
      dd = el("dd", null, wfLink(v));
    } else if (k === "with") {
      const inner = el("dl", { class: "params" });
      for (const [col, expr] of Object.entries(v)) {
        inner.appendChild(el("dt", { text: col }));
        inner.appendChild(el("dd", null, el("pre", null, code(String(expr)))));
      }
      dd = el("dd", null, inner);
    } else {
      const text = String(v);
      dd = el("dd", null, text.includes("\n") || text.length > 60 ? el("pre", null, code(text)) : code(text));
    }
    dd.appendChild(el("span", { class: "pdesc", text: PARAM_NOTE[k] || "" }));
    dl.appendChild(dt);
    dl.appendChild(dd);
  }
  return dl;
}

function sourceLink(n) {
  const base = document.getElementById("wf-files");
  if (!base) return null;
  // The page links the workflows folder; a file is the same address with blob in place of tree.
  const href = base.href.replace("/tree/", "/blob/").replace(/\/$/, "") + "/" + encodeURIComponent(n.level) + "/" + encodeURIComponent(n.id) + ".yaml";
  return el("a", { href }, `inst/workflows/${n.level}/${n.id}.yaml`);
}

function detailView() {
  const { model } = state;
  const d = refs.detail;
  d.replaceChildren();
  const id = state.selected;
  const n = id && model.nodes.get(id);
  if (!n) {
    d.appendChild(el("h3", { text: "Workflow details" }));
    d.appendChild(
      el("p", { class: "hint", text: id ? `There is no workflow called ${id}.` : "Choose a workflow in the map or the list to see what it reads, writes and calls, step by step." }),
    );
    return;
  }
  d.appendChild(el("h3", { id: "workflow-title", tabindex: -1 }, n.id, " ", lvlBadge(n.level)));
  if (!state.shown.has(n.level)) d.appendChild(el("p", { class: "hint", text: `The ${n.level} level is hidden in the map.` }));
  d.appendChild(el("p", { text: n.description || "" }));
  const facts = el("dl", { class: "facts" });
  const add = (label, node) => {
    facts.appendChild(el("dt", { text: label }));
    facts.appendChild(el("dd", null, node));
  };
  add("Reads", chipList(n.reads, tableChip));
  if (n.appends.length || n.level === "leaf") add("Appends", chipList(n.appends, tableChip));
  if (n.creates.length) add("Creates", chipList(n.creates, code));
  add("Called by", chipList([...n.callers].sort(), wfLink));
  add("Calls", chipList(n.calls, wfLink));
  const chain = chainTo(model, n.id);
  if (chain.length > 1) add("From the root", chainList(chain));
  const src = sourceLink(n);
  if (src) add("File", src);
  d.appendChild(facts);

  if (n.table && arr(n.table.columns).length) {
    d.appendChild(el("h4", { text: `Table ${n.table.name}` + (n.table.gsm ? `, returned as ${n.table.gsm}` : n.table.run_only ? ", kept with the run" : "") }));
    if (n.table.optional) d.appendChild(el("p", { text: ONLY_SOME }));
    const t = el("table", { class: "cols" });
    t.appendChild(el("thead", null, el("tr", null, el("th", { text: "Column" }), el("th", { text: "Type" }), el("th", { text: "Name for gsm" }), el("th", { text: "Note" }))));
    const tb = el("tbody");
    // The default snapshot has the columns under their own names; one with gsm's
    // names has them under the third column's, and those of only_gsm as well.
    const own = arr(n.table.columns);
    const added = arr(n.table.only_gsm);
    const row = (c, gsm, note) => tb.appendChild(
      el("tr", null, el("td", null, code(c.name)), el("td", { text: c.type || "" }), el("td", null, gsm ? code(gsm) : ""), el("td", { text: note })),
    );
    for (const c of own) {
      const x = c.internal && added.find((a) => a.name === c.name);
      if (x) row(c, x.gsm || x.name, "internal, only in snapshots with gsm's names");
      else if (c.internal) row(c, "", "internal, left out of snapshots");
      else row(c, n.table.run_only ? "" : c.gsm || c.name, "");
    }
    for (const c of added) if (!own.some((o) => o.name === c.name)) row(c, c.gsm || c.name, "made for snapshots with gsm's names");
    t.appendChild(tb);
    d.appendChild(el("div", { class: "table-wrap" }, t));
    d.appendChild(el("p", { class: "hint", text: n.table.run_only
      ? "This table is kept with the run and is in no snapshot. The engine adds event_id to it."
      : "The engine adds event_id and entered_dt to every table. A snapshot has the columns under their own names. With names = \"gsm\" it has them under the names for gsm, and site ids start with SITE and not with 0X." }));
  }

  d.appendChild(el("h4", { text: `Steps (${n.steps.length})` }));
  const ol = el("ol", { class: "steps" });
  for (const st of n.steps) {
    const head = el("div", { class: "step-head" }, el("span", { class: "kind", text: st.kind }), code(st.name || ""));
    const li = el("li", null, head);
    if (isSet(st.when)) li.appendChild(el("p", null, "Runs only when ", code(st.when), "."));
    if (st.kind === "Sql") li.appendChild(el("pre", null, code(st.sql || "")));
    else if (st.call) li.appendChild(callParams({ ...st.call, when: null }));
    ol.appendChild(li);
  }
  d.appendChild(ol);
  if (n.yaml) {
    d.appendChild(el("details", { class: "yaml" }, el("summary", { text: "The whole file" }), el("pre", null, code(n.yaml))));
  }
  d.appendChild(el("p", null, el("a", { href: "#map" }, "Back to the map")));
}

function chainList(chain) {
  const ol = el("ol", { class: "chain" });
  chain.forEach((c, i) => {
    if (i > 0) ol.appendChild(el("li", { class: "via", "aria-hidden": "true", text: c.as ? `→ new ${c.as} events →` : "→" }));
    ol.appendChild(el("li", null, wfLink(c.id)));
  });
  return ol;
}

const ONLY_SOME = "Only in the snapshots of a study that has rows of it; the default study has none.";

function tablesView() {
  const { model } = state;
  const root = document.getElementById("tables-app");
  if (!root) return;
  root.replaceChildren();
  const all = [...model.nodes.values()]
    .filter((n) => n.table && n.table.name)
    .sort((a, b) => model.order.get(a.id) - model.order.get(b.id));
  const snapFor = new Map();
  for (const n of model.nodes.values()) for (const v of n.creates) snapFor.set(v, n.id);
  // One list of tables: those of the study, then those kept with the run.
  const list = (leaves) => {
    const ul = el("ul", { class: "tbl-list" });
    for (const n of leaves) {
      const t = n.table;
      const li = el("li", { id: "table-" + t.name });
      li.appendChild(el("h3", null, t.name, " ", t.gsm ? el("span", { class: "sub", text: `returned as ${t.gsm}` }) : null));
      // Internal columns are kept out of the output, so they are counted apart.
      const cols = arr(t.columns);
      const internal = cols.filter((c) => c.internal).length;
      const colText =
        `${cols.length - internal} columns` +
        (internal ? ` (and ${internal} internal, kept out of the default snapshots)` : "") +
        ", appended by ";
      li.appendChild(el("p", null, colText, wfLink(n.id), "."));
      if (t.optional) li.appendChild(el("p", { text: ONLY_SOME }));
      li.appendChild(chainList(chainTo(model, n.id)));
      const snap = snapFor.get("out_" + t.name);
      if (snap) li.appendChild(el("p", null, "Its snapshot view is reshaped for the date by ", wfLink(snap), "."));
      ul.appendChild(li);
    }
    return ul;
  };
  const study = all.filter((n) => !n.table.run_only);
  const kept = all.filter((n) => n.table.run_only);
  root.appendChild(el("h3", { text: `Output tables (${study.length})` }));
  root.appendChild(list(study));
  if (kept.length) {
    root.appendChild(el("h3", { text: `Tables kept with the run (${kept.length})` }));
    root.appendChild(el("p", { text: "They say how the study was made, such as which sites were made to differ. They are not data of the study, and no snapshot has them." }));
    root.appendChild(list(kept));
  }
  root.appendChild(el("h3", { text: `Reference tables (${model.reference.length})` }));
  const ur = el("ul", { class: "tbl-list" });
  for (const r of model.reference) {
    const readers = [...model.nodes.values()].filter((n) => n.reads.includes(r.table)).map((n) => n.id).sort();
    const li = el("li", { id: "ref-" + r.table });
    li.appendChild(el("h3", null, r.table, " ", el("span", { class: "sub", text: `${r.rows} rows` })));
    li.appendChild(el("p", null, "Columns: ", ...arr(r.columns).flatMap((c, i) => (i ? [", ", code(c)] : [code(c)]))));
    li.appendChild(el("p", null, "Read by ", ...(readers.length ? readers.flatMap((id, i) => (i ? [", ", wfLink(id)] : [wfLink(id)])) : ["no workflow"]), "."));
    ur.appendChild(li);
  }
  root.appendChild(ur);
}

// ---------- examples in the written design ----------

function examples() {
  const { model } = state;
  const counts = document.getElementById("design-counts");
  if (counts) {
    const parts = model.levels.map((l) => `${[...model.nodes.values()].filter((n) => n.level === l).length} ${l}`);
    const tables = [...model.nodes.values()].filter((n) => n.table && !n.table.run_only).length;
    const kept = [...model.nodes.values()].filter((n) => n.table && n.table.run_only).length;
    counts.className = "";
    counts.textContent = `Today there are ${model.nodes.size} workflows (${parts.join(", ")}), writing ${tables} output tables${kept ? ` and ${kept} kept with the run` : ""}, with ${model.reference.length} reference tables.`;
  }

  const sqlBox = document.getElementById("example-sql");
  if (sqlBox) {
    let best = null;
    for (const n of model.nodes.values()) {
      if (n.level !== "leaf") continue;
      for (const st of n.steps) if (st.kind === "Sql" && st.sql && (!best || st.sql.length < best.st.sql.length)) best = { n, st };
    }
    if (best) {
      sqlBox.replaceChildren(
        el("p", { class: "cap" }, "The shortest Sql step today, from the leaf ", wfLink(best.n.id), ":"),
        el("pre", null, code(best.st.sql)),
      );
    }
  }

  const callBox = document.getElementById("example-call");
  if (callBox) {
    let best = null;
    const score = (c) => (c.as ? 4 : 0) + (isSet(c.repeat) ? 2 : 0) + (isSet(c.where) ? 2 : 0) + (isSet(c.with) ? 1 : 0) - Object.keys(c.with || {}).length * 0.5;
    for (const n of [...model.nodes.values()].sort((a, b) => model.order.get(a.id) - model.order.get(b.id))) {
      for (const st of n.steps) {
        if (st.kind !== "Call" || !st.call) continue;
        const sc = score(st.call);
        if (!best || sc > best.sc) best = { n, st, sc };
      }
    }
    if (best) {
      callBox.replaceChildren(
        el("p", { class: "cap" }, "The step ", code(best.st.name || ""), " of ", wfLink(best.n.id), ":"),
        callParams(best.st.call),
      );
    }
  }

  const idBox = document.getElementById("example-id");
  if (idBox) idBox.textContent = exampleId(model);
}

// The shape of an event id the workflows make: walk down from the root,
// preferring Calls that make new events, and add a part for each of those.
// A key made by repeat or from is shown as 1 at every level; the real
// numbers depend on the run (participants, for one, are numbered across the
// whole study), so the page calls this the shape of an id, not an id.
export function exampleId(model) {
  const root = model.roots[0];
  if (!root) return "";
  let cur = root.id;
  let id = root.id;
  const seen = new Set([cur]);
  for (;;) {
    const out = model.nodes.get(cur).out.filter((x) => !seen.has(x.to));
    const e = out.find((x) => x.as) || out.find((x) => model.nodes.get(x.to).level !== "leaf");
    if (!e) break;
    if (e.as) {
      const step = model.nodes.get(cur).steps.find((s) => s.name === e.step);
      const k = step && step.call ? step.call.key : null;
      let key;
      if (!isSet(k)) key = "1";
      else if (/^'[^']*'$/.test(k)) key = k.slice(1, -1);
      else key = "<key>";
      id += `/${e.as}:${key}`;
    }
    cur = e.to;
    seen.add(cur);
  }
  return id;
}

// ---------- selection and the URL hash ----------

function select(id, source) {
  state.source = source || null;
  const want = "#" + HASH_PREFIX + encodeURIComponent(id);
  if (location.hash === want) onHash();
  else location.hash = want;
}

function hashId() {
  const h = location.hash.slice(1);
  if (!h.startsWith(HASH_PREFIX)) return undefined;
  try {
    return decodeURIComponent(h.slice(HASH_PREFIX.length));
  } catch {
    return h.slice(HASH_PREFIX.length);
  }
}

function onHash() {
  const id = hashId();
  if (id === undefined) return; // an ordinary in-page anchor; keep the selection
  const source = state.source;
  state.source = null;
  state.selected = id;
  paintSelection();
  listView();
  detailView();
  if (source !== "map") scrollNodeIntoMap(id);
  if (source === "map") {
    const g = refs.nodeEls && refs.nodeEls.get(id);
    if (g && document.activeElement !== g.g) g.g.focus({ preventScroll: true });
  } else if (source === "list") {
    // listView() rebuilt the list, so the link that was chosen is gone: give
    // focus to its new copy, so the next Tab goes on from there.
    const a = refs.list.querySelector('a[aria-current="true"]');
    if (a) a.focus({ preventScroll: true });
  } else {
    refs.detail.scrollIntoView({ block: "start" });
    const t = document.getElementById("workflow-title");
    if (t) t.focus({ preventScroll: true });
  }
}

// ---------- build the controls ----------

function controls(mount) {
  const { model } = state;
  const bar = el("div", { class: "toolbar" });
  const fs = el("fieldset", null, el("legend", { text: "Levels shown" }));
  refs.boxes = new Map();
  for (const l of model.levels) {
    const cb = el("input", { type: "checkbox", checked: true, value: l });
    cb.addEventListener("change", () => {
      if (cb.checked) state.shown.add(l);
      else state.shown.delete(l);
      syncFoldButton();
      mapView();
      detailView();
    });
    refs.boxes.set(l, cb);
    fs.appendChild(el("label", null, cb, " ", lvlBadge(l)));
  }
  bar.appendChild(fs);
  const leafBtn = el("button", { type: "button", text: "Fold the leaves" });
  leafBtn.addEventListener("click", () => {
    const cb = refs.boxes.get("leaf");
    if (!cb) return;
    cb.checked = !cb.checked;
    cb.dispatchEvent(new Event("change"));
  });
  const allBtn = el("button", { type: "button", text: "Show all levels" });
  allBtn.addEventListener("click", () => {
    for (const [l, cb] of refs.boxes) {
      cb.checked = true;
      state.shown.add(l);
    }
    syncFoldButton();
    mapView();
    detailView();
  });
  const clearBtn = el("button", { type: "button", text: "Clear selection" });
  clearBtn.addEventListener("click", () => {
    state.selected = null;
    history.replaceState(null, "", location.pathname + location.search + "#map");
    paintSelection();
    listView();
    detailView();
  });
  refs.leafBtn = leafBtn;
  if (refs.boxes.has("leaf")) bar.appendChild(leafBtn);
  bar.appendChild(allBtn);
  bar.appendChild(clearBtn);
  mount.appendChild(bar);

  const legend = el("p", { class: "legend" });
  legend.appendChild(el("span", null, legendLine(false), " Call that makes new events"));
  legend.appendChild(el("span", null, legendLine(true), " Call over the same events"));
  legend.appendChild(el("span", { text: "Folding the leaves hides them and counts them on the workflow that calls them." }));
  mount.appendChild(legend);

  const search = el("input", { type: "search", placeholder: "Search workflows", "aria-label": "Search workflows by id or description", id: "wf-search" });
  search.addEventListener("input", () => {
    state.query = search.value;
    listView();
  });
  refs.list = el("ul", { class: "wf-list", "aria-label": "Workflows by level" });
  refs.listCount = el("p", { class: "hint", "aria-live": "polite" });
  const listBox = el("div", { class: "wf-list-box" }, search, refs.listCount, refs.list);
  refs.mapBox = el("div", { class: "map-box", tabindex: -1 });
  mount.appendChild(el("div", { class: "explorer" }, listBox, refs.mapBox));
  refs.detail = el("div", { class: "detail", id: "workflow-detail", "aria-live": "polite" });
  mount.appendChild(refs.detail);
}

function syncFoldButton() {
  if (refs.leafBtn) refs.leafBtn.textContent = state.shown.has("leaf") ? "Fold the leaves" : "Show the leaves";
}

function legendLine(dashed) {
  return svg("svg", { width: 34, height: 10, "aria-hidden": "true" }, svg("path", { class: "edge" + (dashed ? " same" : ""), d: "M2,5 L32,5" }));
}

async function main() {
  const mount = document.getElementById("design-app");
  if (!mount) return;
  const status = el("p", { class: "status", text: "Loading the workflows..." });
  mount.replaceChildren(status);
  let g;
  try {
    const res = await fetch("../data/graph.json", { credentials: "same-origin" });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    g = await res.json();
  } catch (err) {
    status.textContent = `Could not load the workflow graph (${err.message}).`;
    return;
  }
  state.model = buildModel(g);
  state.shown = new Set(state.model.levels);
  mount.replaceChildren();
  controls(mount);
  examples();
  tablesView();
  mapView();
  listView();
  const id = hashId();
  if (id !== undefined) onHash();
  else detailView();
  window.addEventListener("hashchange", onHash);
}

if (typeof document !== "undefined" && typeof window !== "undefined" && !globalThis.__DESIGN_TEST__) main();
