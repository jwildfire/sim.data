// Homepage workflow tree: draws the layout from workflow-tree-layout.mjs as SVG.
// The graph is read at view time from data/graph.json, which CI rebuilds from
// the workflow files, so the picture is always the package's own graph.
// Static: no animation, no timers. Built with createElementNS and textContent;
// all colors come from home/workflow-tree.css.

import { layoutWorkflowTree } from "./workflow-tree-layout.mjs";

function draw(svgEl, L) {
  const NS = svgEl.namespaceURI;
  const el = (tag, attrs, parent, text) => {
    const n = document.createElementNS(NS, tag);
    if (attrs) for (const [k, v] of Object.entries(attrs)) if (v !== undefined && v !== null) n.setAttribute(k, String(v));
    if (text !== undefined) n.textContent = text;
    if (parent) parent.appendChild(n);
    return n;
  };

  const title = svgEl.querySelector("title");
  const desc = svgEl.querySelector("desc");
  if (title) title.textContent = L.title;
  if (desc) desc.textContent = L.desc;
  svgEl.setAttribute("viewBox", `0 0 ${L.width} ${L.height}`);
  svgEl.setAttribute("aria-label", L.ariaLabel);
  for (const n of [...svgEl.childNodes]) if (n !== title && n !== desc) svgEl.removeChild(n);

  el("rect", { class: "wt-bg", x: 0, y: 0, width: L.width, height: L.height }, svgEl);

  const gKey = el("g", { class: "wt-key" }, svgEl);
  for (const s of L.swatches) el("rect", { class: `wt-swatch wt-lv-${s.level}`, x: s.x, y: s.y, width: s.w, height: s.h, rx: s.rx }, gKey);
  for (const k of L.keyLines) el("line", { class: `wt-key-line wt-${k.kind}`, x1: k.x1, y1: k.y1, x2: k.x2, y2: k.y2 }, gKey);

  if (L.card) el("rect", { class: "wt-card", x: L.card.x, y: L.card.y, width: L.card.w, height: L.card.h, rx: 12 }, svgEl);

  const gE = el("g", { class: "wt-edges" }, svgEl);
  for (const run of L.runs) {
    const g = el("g", { class: "wt-run" }, gE);
    if (run.knock) el("path", { class: "wt-knock", d: run.knock }, g);
    el("path", { class: `wt-line wt-${run.kind}`, d: run.d }, g);
  }
  for (const lp of L.loops) {
    const g = el("g", { class: "wt-run" }, gE);
    el("path", { class: `wt-line wt-${lp.dashed ? "dashed" : "solid"}`, d: lp.d }, g);
  }

  const gT = el("g", { class: "wt-texts" }, svgEl);
  for (const t of L.texts) el("text", { class: t.cls, x: t.x, y: t.y, "text-anchor": t.anchor === "start" ? null : t.anchor }, gT, t.text);

  const gN = el("g", { class: "wt-nodes" }, svgEl);
  for (const b of L.boxes) {
    const g = el("g", null, gN);
    el("title", null, g, b.tooltip);
    el("rect", { class: `wt-node wt-lv-${b.level}${b.kind === "chip" ? " wt-chip" : ""}${b.hub ? " wt-hub" : ""}`, x: b.x, y: b.y, width: b.w, height: b.h, rx: b.rx }, g);
    el("text", { class: `wt-label${b.hub ? " wt-hub" : ""}`, x: b.labelX, y: b.labelY }, g, b.label);
  }
}

// On a narrow screen the drawing scrolls sideways. Open it at the hub,
// participant_record, so the first view is the spine (participant, events,
// raw tables) rather than the notes on the left. Plain DOM: scrollLeft only.
function openAtHub(box, svgEl, L) {
  if (box.scrollWidth <= box.clientWidth + 1) return;
  const hub = L.boxes.find((b) => b.hub);
  const w = svgEl.getBoundingClientRect().width;
  if (!hub || !w) return;
  box.scrollLeft = Math.max(0, Math.round(hub.x * (w / L.width)) - 12);
}

async function main() {
  const svgEl = document.getElementById("workflow-tree-svg");
  const box = document.getElementById("workflow-tree-box");
  const status = document.getElementById("workflow-tree-status");
  const swipe = document.getElementById("workflow-tree-swipe");
  if (!svgEl || !box) return;
  // Shown only when this script runs; without it the <noscript> line speaks.
  if (status) status.hidden = false;
  let L;
  try {
    const res = await fetch(new URL("../data/graph.json", import.meta.url), { credentials: "same-origin" });
    if (!res.ok) throw new Error(`HTTP ${res.status}`);
    const graph = await res.json();
    L = layoutWorkflowTree(graph);
    draw(svgEl, L);
    if (L.problems.length) console.error("workflow tree:", L.problems);
  } catch (err) {
    box.hidden = true;
    if (swipe) swipe.hidden = true;
    if (status) status.textContent = `Could not draw the workflow tree (${err && err.message ? err.message : err}). The Design page lists every workflow and call.`;
    return;
  }
  box.hidden = false;
  if (status) status.hidden = true;
  if (swipe) {
    if (L.counts && L.counts.rawTables) swipe.textContent = `\u2190 Scroll to see all ${L.counts.rawTables} tables \u2192`;
    swipe.hidden = false;
  }
  openAtHub(box, svgEl, L);
}

main();
