import 'katex/dist/katex.min.css';
import './style.css';
import renderMathInElement from 'katex/contrib/auto-render';
import { Camera, View } from './camera';
import { Xf, clamp, compose, toLocal } from './geometry';
import type { FocusMsg, PNode, State } from './types';
import { createOrgEditor, OrgEditor } from './editor';
import { flipPdf, mountPdf, pdfUrl } from './pdf';

// ---------------------------------------------------------------- DOM

const $ = <T extends Element = HTMLElement>(sel: string) => document.querySelector(sel) as T;
const viewport = $('#viewport');
const world = $('#world');
const edgeLayer = $<SVGGElement>('#edge-layer');
const notesPanel = $('#notes');
const statusEl = $('#status');
const stepEl = $('#step');

// ---------------------------------------------------------------- state

type Mode = 'edit' | 'present';
interface Override {
  xf: Partial<Xf>;
  /** Sequence number of the op carrying it; Infinity while still being edited. */
  seq: number;
}

const clientId = Math.random().toString(36).slice(2, 10);
let seq = 0;
let firstState = true;
let mode: Mode = 'edit';
/** State embedded by M-x org-prezi-export: no Emacs, presentation only. */
const embedded = (window as unknown as { PREZI_STATE?: State }).PREZI_STATE;
const isStatic = !!embedded;
const opts = { links: true, cables: true, follow: true, notes: false };

const nodes = new Map<string, PNode>();
const els = new Map<string, HTMLElement>();
const sizes = new Map<string, { w: number; h: number }>();
const worldXf = new Map<string, Xf>();
const overrides = new Map<string, Override>();
/** Sizes set with the resize handles and not yet confirmed by Emacs. */
const sizeOverrides = new Map<string, { w: number; h: number | null; seq: number }>();
let auto = new Map<string, { x: number; y: number }>();
let path: string[] = [];
let step = -1;
let selected: string | null = null;

interface Editing {
  id: string;
  ed: OrgEditor;
  baseBody: string;
  baseTitle: string;
  titleEl: HTMLElement;
  saving: boolean;
}
let editing: Editing | null = null;
/** Nodes created here and not yet confirmed by Emacs: id -> op seq. */
const pendingCreates = new Map<string, number>();

const cam = new Camera(viewport, world, () => updateLOD());

// ---------------------------------------------------------------- geometry

const defaultWidth = (n: PNode) => n.w ?? (n.type === 'frame' ? 1600 : n.media ? 480 : 360);

/** Positions for nodes that have no PZ_X / PZ_Y yet. */
function autoPositions(list: PNode[]) {
  const groups = new Map<string | null, PNode[]>();
  for (const n of list) {
    const key = n.parent && list.some((m) => m.id === n.parent) ? n.parent : null;
    if (!groups.has(key)) groups.set(key, []);
    groups.get(key)!.push(n);
  }
  const res = new Map<string, { x: number; y: number }>();
  for (const [parent, kids] of groups) {
    kids.forEach((n, i) => {
      const off = i - (kids.length - 1) / 2;
      res.set(n.id, parent === null ? { x: off * 1400, y: 0 } : { x: off * 440, y: 440 });
    });
  }
  return res;
}

function localXf(n: PNode): Xf {
  const o = overrides.get(n.id)?.xf ?? {};
  const a = auto.get(n.id) ?? { x: 0, y: 0 };
  return {
    x: o.x ?? n.x ?? a.x,
    y: o.y ?? n.y ?? a.y,
    s: o.s ?? n.scale ?? 1,
    r: o.r ?? n.rot ?? 0,
  };
}

function computeWorld() {
  worldXf.clear();
  const visit = (n: PNode): Xf => {
    const known = worldXf.get(n.id);
    if (known) return known;
    const p = n.parent ? nodes.get(n.parent) : undefined;
    const xf = p ? compose(visit(p), localXf(n)) : localXf(n);
    worldXf.set(n.id, xf);
    return xf;
  };
  nodes.forEach(visit);
}

function parentXf(n: PNode): Xf {
  return (n.parent && worldXf.get(n.parent)) || { x: 0, y: 0, s: 1, r: 0 };
}

/** Half size of a node in world units (rotation ignored). */
function halfSize(id: string) {
  let sz = sizes.get(id);
  const el = els.get(id);
  if (!sz && el && el.offsetWidth) {
    sz = { w: el.offsetWidth, h: el.offsetHeight };
    sizes.set(id, sz);
  }
  sz ??= { w: 360, h: 200 };
  const s = worldXf.get(id)!.s;
  return { w: (sz.w * s) / 2, h: (sz.h * s) / 2 };
}

// ---------------------------------------------------------------- rendering

const esc = (s: string) =>
  s.replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]!);

function mediaHtml(n: PNode): string | null {
  const m = n.media;
  if (!m) return null;
  const src = esc(m.src);
  switch (m.kind) {
    case 'image':
      return `<img src="${src}" alt="${esc(n.title)}" draggable="false">`;
    case 'video':
      return `<video src="${src}" controls preload="metadata"></video>`;
    case 'youtube':
      return `<div class="embed" data-kind="youtube" data-src="${src}"
        style="background-image:url(https://img.youtube.com/vi/${src}/hqdefault.jpg)">
        <button class="play" aria-label="Prehrať">▶</button></div>`;
    case 'vimeo':
      return `<div class="embed" data-kind="vimeo" data-src="${src}"
        style="background-image:url(https://vumbnail.com/${src}.jpg)">
        <button class="play" aria-label="Prehrať">▶</button></div>`;
    case 'web': {
      let host = m.src;
      try {
        host = new URL(m.src).host;
      } catch {
        /* keep the raw URL */
      }
      const inner = m.thumb
        ? `<img src="${esc(m.thumb)}" alt="${esc(host)}" draggable="false">`
        : `<span class="webshot-msg">${m.status === 'failed' ? 'Náhľad sa nepodaril' : 'Načítavam náhľad…'}<br>${esc(host)}</span>`;
      return `<div class="webshot${m.thumb ? '' : ' empty'}" data-href="${src}" title="${src}">${inner}
        <button class="webshot-open" data-href="${src}" title="Otvoriť stránku">↗</button></div>`;
    }
    case 'pdf':
      return `<div class="pdf" data-src="${src}" data-data="${esc(m.data ?? '')}"><canvas></canvas>
        <div class="pdf-bar">
          <button data-pdf="prev" title="Predchádzajúca strana (↑)">‹</button>
          <span class="pdf-page">…</span>
          <button data-pdf="next" title="Ďalšia strana (↓)">›</button>
          <button data-pdf="full" title="Celá obrazovka s prehliadačom PDF">⛶</button>
        </div></div>`;
  }
  return null;
}

const resizeObserver = new ResizeObserver((entries) => {
  let changed = false;
  for (const e of entries) {
    const el = e.target as HTMLElement;
    const id = el.dataset.id!;
    const w = el.offsetWidth;
    const h = el.offsetHeight;
    const old = sizes.get(id);
    if (!old || old.w !== w || old.h !== h) {
      sizes.set(id, { w, h });
      changed = true;
    }
  }
  if (changed) {
    drawEdges();
    placeLinkHandle();
  }
});

function renderNode(n: PNode) {
  if (editing?.id === n.id) return;
  let el = els.get(n.id);
  if (!el) {
    el = document.createElement('div');
    el.dataset.id = n.id;
    el.innerHTML = '<div class="title"></div><div class="body"></div>';
    world.appendChild(el);
    els.set(n.id, el);
    resizeObserver.observe(el);
  }
  const so = sizeOverrides.get(n.id);
  const key = JSON.stringify([n.title, n.type, n.media, n.html, n.tags, n.w, n.h, so?.w, so?.h]);
  if (el.dataset.key === key) return;
  el.dataset.key = key;
  el.dataset.base = ['node', `type-${n.type}`, ...n.tags.map((t) => `tag-${t}`)].join(' ');
  el.className = el.dataset.base;
  setNodeSize(el, so?.w ?? defaultWidth(n), so ? so.h : n.h);
  el.querySelector('.title')!.textContent = n.title;
  const body = el.querySelector('.body') as HTMLElement;
  body.innerHTML = mediaHtml(n) ?? n.html;
  const pdf = body.querySelector<HTMLElement>('.pdf');
  if (pdf) mountPdf(pdf, n.id);
  renderMath(body);
}

/** Width and (minimum) height of a node, i.e. PZ_W / PZ_H. */
function setNodeSize(el: HTMLElement, w: number, h: number | null) {
  el.style.width = `${w}px`;
  el.style.minHeight = h ? `${h}px` : '';
}

function renderMath(el: HTMLElement) {
  renderMathInElement(el, {
    delimiters: [
      { left: '\\[', right: '\\]', display: true },
      { left: '$$', right: '$$', display: true },
      { left: '\\(', right: '\\)', display: false },
    ],
    throwOnError: false,
  });
}

function layout() {
  computeWorld();
  for (const [id, el] of els) {
    const xf = worldXf.get(id);
    if (!xf) continue;
    el.style.transform = `translate(${xf.x}px, ${xf.y}px) rotate(${xf.r}deg) scale(${xf.s}) translate(-50%, -50%)`;
    el.style.zIndex = String(nodes.get(id)!.level);
  }
  placeTitle();
  drawEdges();
  updateLOD();
}

// ---------------------------------------------------------------- canvas settings

const titleEl = $('#pz-title');
let settings: Record<string, string> = {};
/** Centre and half size of the canvas title in world units, when shown. */
let titleBox: { x: number; y: number; w: number; h: number } | null = null;

const num = (v: string | undefined, d: number) => {
  const n = parseFloat(v ?? '');
  return Number.isFinite(n) ? n : d;
};
const isOff = (v: string | undefined) => /^(no|nil|none|off|hide|false)$/i.test((v ?? '').trim());
/** Keep a setting from breaking out of a CSS / SVG attribute value. */
const cssSafe = (v: string | undefined) => (v ?? '').replace(/["'<>;{}\\]/g, '').trim();

/**
 * Background colour, a grid of "pixels" and the canvas title, from the
 * #+PROPERTY: PZ_… lines of the Org file.
 */
function applySettings(s: State) {
  settings = s.settings ?? {};
  const html = document.documentElement;
  const root = html.style;
  // PZ_THEME picks one of the :root[data-theme=…] blocks in style.css.
  const theme = cssSafe(settings.PZ_THEME).toLowerCase();
  if (theme && theme !== 'paper' && theme !== 'default') html.dataset.theme = theme;
  else delete html.dataset.theme;
  const set = (name: string, v: string) => (v ? root.setProperty(name, v) : root.removeProperty(name));
  const bg = cssSafe(settings.PZ_BG);
  const fg = cssSafe(settings.PZ_FG);
  set('--bg', bg);
  set('--dot', fg);
  // PZ_RADIUS: corner rounding of the nodes in px (0 = square corners).
  const radius = num(settings.PZ_RADIUS, NaN);
  set('--radius', Number.isFinite(radius) ? `${Math.max(0, radius)}px` : '');

  // Grid defaults come from the theme (--grid, --dot-size, --dot-shape).
  const css = getComputedStyle(html);
  const cssVar = (name: string) => css.getPropertyValue(name).trim();
  // PZ_GRID: "22" or "40 20" (horizontal, vertical spacing in px); "none" hides it.
  const [gx, gy] = (settings.PZ_GRID ?? '').trim().split(/\s+/).map((v) => num(v, NaN));
  const sx = Number.isFinite(gx) ? gx : num(cssVar('--grid'), 22);
  const sy = Number.isFinite(gy) ? gy : sx;
  // A dot larger than the spacing would fill the whole canvas.
  const dot = Math.min(num(settings.PZ_DOT, num(cssVar('--dot-size'), 2)), sx, sy);
  if (isOff(settings.PZ_GRID) || sx <= 0 || sy <= 0 || dot <= 0) {
    viewport.style.backgroundImage = 'none';
  } else {
    const color = cssSafe(fg || cssVar('--dot'));
    const square = /^(square|pixel|rect)/i.test(settings.PZ_DOT_SHAPE || cssVar('--dot-shape'));
    const mark = square
      ? `<rect x="${sx / 2 - dot / 2}" y="${sy / 2 - dot / 2}" width="${dot}" height="${dot}" shape-rendering="crispEdges"/>`
      : `<circle cx="${sx / 2}" cy="${sy / 2}" r="${dot / 2}"/>`;
    const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="${sx}" height="${sy}" fill="${color}">${mark}</svg>`;
    viewport.style.backgroundImage = `url("data:image/svg+xml,${encodeURIComponent(svg)}")`;
    viewport.style.backgroundSize = `${sx}px ${sy}px`;
  }

  // PZ_TITLE: hide it with "no", or give a different text than #+TITLE.
  const custom = settings.PZ_TITLE?.trim();
  const text = isOff(custom) ? '' : custom || s.docTitle || '';
  titleEl.hidden = !text;
  titleEl.textContent = text;
  titleEl.style.fontSize = `${num(settings.PZ_TITLE_SIZE, 160)}px`;
  titleEl.style.color = cssSafe(settings.PZ_TITLE_COLOR);
  titleEl.style.fontFamily = cssSafe(settings.PZ_TITLE_FONT);
}

/** Put the title at PZ_TITLE_X/Y, or centred above all nodes. */
function placeTitle() {
  if (titleEl.hidden) {
    titleBox = null;
    return;
  }
  const w = titleEl.offsetWidth / 2;
  const h = titleEl.offsetHeight / 2;
  let x = num(settings.PZ_TITLE_X, NaN);
  let y = num(settings.PZ_TITLE_Y, NaN);
  if (Number.isNaN(x) || Number.isNaN(y)) {
    const b = nodesBounds();
    if (Number.isNaN(x)) x = b ? (b.x0 + b.x1) / 2 : 0;
    if (Number.isNaN(y)) y = b ? b.y0 - h * 1.6 : 0;
  }
  titleBox = { x, y, w, h };
  titleEl.style.transform = `translate(${x}px, ${y}px) translate(-50%, -50%)`;
}

/** Semantic zoom: show detail according to the on-screen size of each node. */
function updateLOD() {
  for (const [id, el] of els) {
    const xf = worldXf.get(id);
    if (!xf) continue;
    const px = (sizes.get(id)?.w ?? 360) * xf.s * cam.k;
    const base = el.dataset.base ?? 'node';
    let cls = base;
    if (editing?.id === id) {
      // the node being edited always shows its full content
    } else if (px < 14) cls += ' tiny';
    else if (px < 200) cls += ' far';
    if (mode === 'edit' && id === selected) cls += ' selected';
    if (id === dropTarget) cls += ' drop-target';
    if (mode === 'present' && path[step] === id) cls += ' current';
    if (el.className !== cls) el.className = cls;
  }
  placeLinkHandle();
}

/** The link handle lives in screen space so it keeps its size at any zoom. */
const linkHandle = $('#link-handle');
function placeLinkHandle() {
  const id = selected;
  const xf = id ? worldXf.get(id) : undefined;
  const el = id ? els.get(id) : undefined;
  const show = mode === 'edit' && !!xf && !!el && !editing && !el.classList.contains('tiny') && !drag?.linkFrom;
  linkHandle.hidden = !show;
  placeResizeHandles(show ? id : null);
  if (!show) return;
  const h = halfSize(id!);
  const r = (xf!.r * Math.PI) / 180;
  const p = cam.worldToScreen(xf!.x + h.w * Math.cos(r), xf!.y + h.w * Math.sin(r));
  linkHandle.style.transform = `translate(${p.x + 26}px, ${p.y}px) translate(-50%, -50%)`;
}

/** Handles on the right edge, bottom edge and bottom-right corner. */
const resizeHandles = [...document.querySelectorAll<HTMLElement>('.rz-handle')];
function placeResizeHandles(id: string | null) {
  const xf = id ? worldXf.get(id) : undefined;
  for (const el of resizeHandles) {
    el.hidden = !xf;
    if (!xf) continue;
    const h = halfSize(id!);
    const dir = el.dataset.rz!;
    const lx = dir.includes('e') ? h.w : 0;
    const ly = dir.includes('s') ? h.h : 0;
    const r = (xf.r * Math.PI) / 180;
    const p = cam.worldToScreen(
      xf.x + lx * Math.cos(r) - ly * Math.sin(r),
      xf.y + lx * Math.sin(r) + ly * Math.cos(r),
    );
    el.style.transform = `translate(${p.x}px, ${p.y}px) translate(-50%, -50%)`;
  }
}

/** Write a size set with the resize handles to Org (PZ_W / PZ_H). */
async function commitSize(id: string, keys: ('w' | 'h')[]) {
  const o = sizeOverrides.get(id);
  if (!o) return;
  const mine = ++seq;
  o.seq = mine;
  const op: Record<string, unknown> = { op: 'transform', id, seq: mine };
  for (const k of keys) if (o[k] != null) op[k] = Math.round(o[k]!);
  if (!(await sendOp(op)) && sizeOverrides.get(id) === o) {
    sizeOverrides.delete(id);
    const n = nodes.get(id);
    const el = els.get(id);
    if (n && el) {
      el.dataset.key = '';
      renderNode(n);
    }
  }
}

// ---------------------------------------------------------------- edges

function clipToBox(c: Xf, tx: number, ty: number, h: { w: number; h: number }) {
  const dx = tx - c.x;
  const dy = ty - c.y;
  const f = Math.min(dx ? h.w / Math.abs(dx) : Infinity, dy ? h.h / Math.abs(dy) : Infinity);
  return f >= 1 ? { x: c.x, y: c.y } : { x: c.x + dx * f, y: c.y + dy * f };
}

function edgePath(from: string, to: string, style: string, kind: 'cable' | 'link') {
  const A = worldXf.get(from)!;
  const B = worldXf.get(to)!;
  const ha = halfSize(from);
  const hb = halfSize(to);
  const width = Math.max(0.3, 2.5 * Math.min(A.s, B.s));
  let d: string;
  if (kind === 'cable') {
    // Leave the parent and enter the child through the facing sides.
    const dx = B.x - A.x;
    const dy = B.y - A.y;
    const vertical = Math.abs(dy) * (ha.w + hb.w) >= Math.abs(dx) * (ha.h + hb.h);
    let p1, p2, c1, c2;
    if (vertical) {
      const sy = Math.sign(dy) || 1;
      p1 = { x: A.x, y: A.y + sy * ha.h };
      p2 = { x: B.x, y: B.y - sy * hb.h };
      const m = (p2.y - p1.y) / 2;
      c1 = { x: p1.x, y: p1.y + m };
      c2 = { x: p2.x, y: p2.y - m };
    } else {
      const sx = Math.sign(dx) || 1;
      p1 = { x: A.x + sx * ha.w, y: A.y };
      p2 = { x: B.x - sx * hb.w, y: B.y };
      const m = (p2.x - p1.x) / 2;
      c1 = { x: p1.x + m, y: p1.y };
      c2 = { x: p2.x - m, y: p2.y };
    }
    d = `M${p1.x},${p1.y} C${c1.x},${c1.y} ${c2.x},${c2.y} ${p2.x},${p2.y}`;
  } else {
    const p1 = clipToBox(A, B.x, B.y, ha);
    const p2 = clipToBox(B, A.x, A.y, hb);
    if (style === 'line') {
      d = `M${p1.x},${p1.y} L${p2.x},${p2.y}`;
    } else {
      const mx = (p1.x + p2.x) / 2;
      const my = (p1.y + p2.y) / 2;
      const k = 0.18;
      d = `M${p1.x},${p1.y} Q${mx - (p2.y - p1.y) * k},${my + (p2.x - p1.x) * k} ${p2.x},${p2.y}`;
    }
  }
  const arrow = kind === 'link' && style !== 'line' && style !== 'curve';
  return (
    `<path class="edge ${kind} style-${esc(style)}" d="${d}" style="stroke-width:${width}px"${
      arrow ? ' marker-end="url(#arrow)"' : ''
    }/>` +
    `<path class="edge-hit" d="${d}" data-kind="${kind}" data-from="${esc(from)}" data-to="${esc(to)}"/>`
  );
}

/** A child placed inside its parent's box (e.g. in a frame) needs no cable. */
function insideParent(n: PNode) {
  const p = worldXf.get(n.parent!)!;
  const c = worldXf.get(n.id)!;
  const h = halfSize(n.parent!);
  return Math.abs(c.x - p.x) < h.w && Math.abs(c.y - p.y) < h.h;
}

function drawEdges() {
  const parts: string[] = [];
  for (const n of nodes.values()) {
    if (!worldXf.has(n.id)) continue;
    if (opts.cables && n.parent && nodes.has(n.parent) && !n.tags.includes('nocable') && !insideParent(n)) {
      parts.push(edgePath(n.parent, n.id, 'cable', 'cable'));
    }
    if (opts.links && !n.tags.includes('noedges')) {
      for (const t of n.links) {
        if (t !== n.id && nodes.has(t) && !n.noedge.includes(t)) {
          parts.push(edgePath(n.id, t, n.edgeStyle ?? 'arrow', 'link'));
        }
      }
    }
  }
  edgeLayer.innerHTML = parts.join('');
}

// ---------------------------------------------------------------- camera targets

function viewForNode(id: string, topInset = 0): View {
  const xf = worldXf.get(id)!;
  const h = halfSize(id);
  const k = Math.min((cam.W * 0.82) / (2 * h.w), ((cam.H - topInset) * 0.86) / (2 * h.h));
  // Shift the view up so the node sits below toolbars covering the top.
  const d = -topInset / 2 / k;
  const r = (xf.r * Math.PI) / 180;
  return { x: xf.x + d * -Math.sin(r), y: xf.y + d * Math.cos(r), k, r: xf.r };
}

/** World bounding box of the visible nodes, or null when there are none. */
function nodesBounds() {
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
  for (const id of worldXf.keys()) {
    if (mode === 'present' && nodes.get(id)!.tags.includes('hidden')) continue;
    const xf = worldXf.get(id)!;
    const h = halfSize(id);
    x0 = Math.min(x0, xf.x - h.w);
    x1 = Math.max(x1, xf.x + h.w);
    y0 = Math.min(y0, xf.y - h.h);
    y1 = Math.max(y1, xf.y + h.h);
  }
  return isFinite(x0) ? { x0, y0, x1, y1 } : null;
}

function overviewView(): View {
  const b = nodesBounds();
  let x0 = b?.x0 ?? Infinity, y0 = b?.y0 ?? Infinity, x1 = b?.x1 ?? -Infinity, y1 = b?.y1 ?? -Infinity;
  if (titleBox) {
    x0 = Math.min(x0, titleBox.x - titleBox.w);
    x1 = Math.max(x1, titleBox.x + titleBox.w);
    y0 = Math.min(y0, titleBox.y - titleBox.h);
    y1 = Math.max(y1, titleBox.y + titleBox.h);
  }
  if (!isFinite(x0)) return { x: 0, y: 0, k: 1, r: 0 };
  const k = Math.min((cam.W * 0.9) / (x1 - x0), (cam.H * 0.9) / (y1 - y0));
  return { x: (x0 + x1) / 2, y: (y0 + y1) / 2, k, r: 0 };
}

function focusNode(id: string, animate = true) {
  if (!worldXf.has(id)) return;
  const v = viewForNode(id, editing?.id === id ? 110 : 56);
  animate ? cam.flyTo(v) : cam.set(v);
}

function overview(animate = true) {
  animate ? cam.flyTo(overviewView()) : cam.set(overviewView());
}

// ---------------------------------------------------------------- presentation path

function goStep(i: number) {
  step = clamp(i, -1, path.length - 1);
  if (step < 0) overview();
  else {
    selected = path[step];
    focusNode(path[step]);
  }
  updateChrome();
}

function updateChrome() {
  stepEl.textContent = step < 0 ? `– / ${path.length}` : `${step + 1} / ${path.length}`;
  const modeBtn = $('[data-action="mode"]');
  modeBtn.textContent = mode === 'edit' ? 'Úpravy' : 'Prezentácia';
  document.body.className = `mode-${mode}`;
  for (const k of ['links', 'cables', 'follow', 'notes'] as const) {
    $(`[data-action="${k}"]`).classList.toggle('on', opts[k]);
  }
  const current = mode === 'present' && step >= 0 ? path[step] : selected;
  const n = current ? nodes.get(current) : undefined;
  notesPanel.hidden = !opts.notes;
  if (opts.notes) {
    notesPanel.innerHTML = n
      ? `<h3>${esc(n.title)}</h3>${n.notes || '<p class="muted">Bez poznámok.</p>'}`
      : '<p class="muted">Vyberte uzol.</p>';
    renderMath(notesPanel);
  }
  updateLOD();
}

function setMode(m: Mode) {
  mode = m;
  path = [...nodes.values()].filter((n) => !n.tags.includes('hidden')).map((n) => n.id);
  if (m === 'present') {
    const i = selected ? path.indexOf(selected) : -1;
    goStep(i);
  } else updateChrome();
}

// ---------------------------------------------------------------- server sync

function setStatus(text: string, error = false) {
  statusEl.textContent = text;
  statusEl.classList.toggle('error', error);
}

// Operations are sent one after another so Emacs applies them in order
// (e.g. a node is created before its text is written).
let opQueue: Promise<unknown> = Promise.resolve();
function sendOp(op: Record<string, unknown>): Promise<boolean> {
  const run = opQueue.then(() => postOp(op));
  opQueue = run;
  return run;
}

async function postOp(op: Record<string, unknown>) {
  try {
    const res = await fetch('/api/op', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify({ ...op, client: clientId }),
    });
    if (!res.ok) throw new Error(await res.text());
    return true;
  } catch (e) {
    setStatus(`Chyba: ${(e as Error).message}`, true);
    return false;
  }
}

/** Write the current override of a node to Org. */
async function commitTransform(id: string, keys: (keyof Xf)[]) {
  const o = overrides.get(id);
  const n = nodes.get(id);
  if (!o || !n) return;
  const mine = ++seq;
  o.seq = mine;
  const xf = localXf(n);
  const op: Record<string, unknown> = { op: 'transform', id, seq: mine };
  const names: Record<keyof Xf, string> = { x: 'x', y: 'y', s: 'scale', r: 'rot' };
  for (const k of keys) op[names[k]] = Math.round(xf[k] * 1000) / 1000;
  if (!(await sendOp(op)) && overrides.get(id) === o) {
    overrides.delete(id);
    layout();
  }
}

function applyState(s: State) {
  // Overrides already written by Emacs are no longer needed: this is what
  // stops our own edits from bouncing back while they are in flight.
  const ack = s.acks?.[clientId] ?? 0;
  for (const [id, o] of overrides) if (o.seq <= ack) overrides.delete(id);
  for (const [id, o] of sizeOverrides) if (o.seq <= ack) sizeOverrides.delete(id);

  for (const [id, seqNo] of pendingCreates) if (seqNo <= ack) pendingCreates.delete(id);
  const pending = [...pendingCreates.keys()].map((id) => nodes.get(id)).filter(Boolean) as PNode[];
  nodes.clear();
  for (const n of s.nodes) nodes.set(n.id, n);
  for (const n of pending) if (!nodes.has(n.id)) nodes.set(n.id, n);
  if (editing && !nodes.has(editing.id)) {
    setStatus('Upravovaný uzol bol v Emacse odstránený', true);
    finishEdit();
  }
  for (const [id, el] of els) {
    if (!nodes.has(id)) {
      resizeObserver.unobserve(el);
      el.remove();
      els.delete(id);
      sizes.delete(id);
    }
  }
  for (const n of s.nodes) renderNode(n);
  auto = autoPositions(s.nodes);
  path = s.nodes.filter((n) => !n.tags.includes('hidden')).map((n) => n.id);
  if (step >= path.length) step = path.length - 1;
  document.title = s.title;
  applySettings(s);
  layout();
  updateChrome();
  setStatus(`${s.file} · v${s.version}`);
  if (firstState) {
    firstState = false;
    requestAnimationFrame(() => overview(false));
  }
}

function onFocus(m: FocusMsg) {
  if (!opts.follow || !nodes.has(m.id)) return;
  selected = m.id;
  if (mode === 'present') {
    const i = path.indexOf(m.id);
    if (i >= 0) step = i;
  }
  focusNode(m.id);
  updateChrome();
}

function connect() {
  const es = new EventSource('/api/events');
  es.onopen = () => setStatus('Pripojené k Emacsu');
  es.onerror = () => setStatus('Odpojené od Emacsu – skúšam znova…', true);
  es.onmessage = (e) => {
    const msg = JSON.parse(e.data);
    if (msg.type === 'state') applyState(msg as State);
    else if (msg.type === 'focus') onFocus(msg as FocusMsg);
  };
}

// ---------------------------------------------------------------- pointer interaction

interface Drag {
  pointer: number;
  sx: number;
  sy: number;
  moved: boolean;
  nodeId: string | null;
  start: Xf | null; // world transform of the dragged node at start
  onTitle: boolean;
  /** Clicked edge (opens the edge menu on click). */
  edge: { kind: string; from: string; to: string } | null;
  /** Source node while drawing a new link. */
  linkFrom: string | null;
  /** Shift-drag: new parent under the pointer (null = top level, undefined = plain move). */
  reparent?: string | null;
  /** Dragging a resize handle of node `id`; w0/h0 is the size at the start. */
  resize?: { id: string; dir: string; w0: number; h0: number };
}
let dropTarget: string | null = null;
const linkPreview = document.getElementById('link-preview') as unknown as SVGPathElement;

function descendants(id: string, acc = new Set<string>()) {
  acc.add(id);
  for (const n of nodes.values()) if (n.parent === id && !acc.has(n.id)) descendants(n.id, acc);
  return acc;
}

/** Topmost node under a screen point, skipping `exclude`. */
function nodeAt(x: number, y: number, exclude: Set<string>) {
  for (const el of document.elementsFromPoint(x, y)) {
    const n = el.closest<HTMLElement>('.node');
    if (n && !exclude.has(n.dataset.id!)) return n.dataset.id!;
  }
  return null;
}

function setDropTarget(id: string | null) {
  if (dropTarget === id) return;
  dropTarget = id;
  updateLOD();
}
let drag: Drag | null = null;
/** The last press turned into a drag/pan, so its click must not open links. */
let draggedSinceDown = false;
let lastClick: { id: string; t: number } | null = null;

const interactive = (t: Element) =>
  !!t.closest('a, button, video, iframe, input, textarea, .embed, .node.editing');

viewport.addEventListener('pointerdown', (e) => {
  if (e.button !== 0) return;
  draggedSinceDown = false;
  const target = e.target as Element;
  if (editing && !target.closest('.node.editing')) saveEdit();
  if (interactive(target)) return;
  closeEdgeMenu();
  const handle = target.closest<HTMLElement>('.rz-handle');
  const handleEl = handle && selected ? els.get(selected) : undefined;
  if (handle && handleEl && mode === 'edit') {
    drag = {
      edge: null,
      linkFrom: null,
      pointer: e.pointerId,
      sx: e.clientX,
      sy: e.clientY,
      moved: false,
      nodeId: null,
      start: null,
      onTitle: false,
      resize: { id: selected!, dir: handle.dataset.rz!, w0: handleEl.offsetWidth, h0: handleEl.offsetHeight },
    };
    viewport.setPointerCapture(e.pointerId);
    return;
  }
  const nodeEl = target.closest<HTMLElement>('.node');
  const hit = target.closest<SVGPathElement>('.edge-hit');
  const linkFrom =
    mode === 'edit' && target.closest('#link-handle') && selected
      ? selected
      : mode === 'edit' && nodeEl && e.altKey
        ? nodeEl.dataset.id!
        : null;
  const nodeId = mode === 'edit' && nodeEl && !linkFrom ? nodeEl.dataset.id! : null;
  drag = {
    edge: hit ? { kind: hit.dataset.kind!, from: hit.dataset.from!, to: hit.dataset.to! } : null,
    linkFrom,
    pointer: e.pointerId,
    sx: e.clientX,
    sy: e.clientY,
    moved: false,
    nodeId: nodeEl?.dataset.id ?? null,
    start: nodeId ? { ...worldXf.get(nodeId)! } : null,
    onTitle: !!target.closest('.title'),
  };
  viewport.setPointerCapture(e.pointerId);
});

viewport.addEventListener('pointermove', (e) => {
  if (!drag || e.pointerId !== drag.pointer) return;
  const dx = e.clientX - drag.sx;
  const dy = e.clientY - drag.sy;
  if (!drag.moved && Math.hypot(dx, dy) < 4) return;
  drag.moved = true;
  draggedSinceDown = true;
  if (drag.resize) {
    // Grow symmetrically around the centre, so the node keeps its position
    // (and its children theirs); the dragged edge follows the pointer.
    const { id, dir, w0, h0 } = drag.resize;
    const n = nodes.get(id);
    const el = els.get(id);
    const xf = worldXf.get(id);
    if (!n || !el || !xf) return;
    const d = cam.screenDelta(dx, dy);
    const r = (xf.r * Math.PI) / 180;
    const lx = (d.x * Math.cos(r) + d.y * Math.sin(r)) / xf.s;
    const ly = (-d.x * Math.sin(r) + d.y * Math.cos(r)) / xf.s;
    const prev = sizeOverrides.get(id);
    const w = dir.includes('e') ? Math.max(60, w0 + 2 * lx) : prev?.w ?? defaultWidth(n);
    const h = dir.includes('s') ? Math.max(30, h0 + 2 * ly) : prev ? prev.h : n.h;
    sizeOverrides.set(id, { w, h, seq: Infinity });
    setNodeSize(el, w, h);
    setStatus(`Veľkosť: ${Math.round(w)} × ${Math.round(h ?? el.offsetHeight)}`);
    viewport.classList.add('dragging');
    layout();
    return;
  }
  if (drag.linkFrom) {
    // Rubber band from the source node to the pointer.
    const a = worldXf.get(drag.linkFrom)!;
    const p = cam.screenToWorld(e.clientX, e.clientY);
    linkPreview.setAttribute('d', `M${a.x},${a.y} L${p.x},${p.y}`);
    linkPreview.style.display = '';
    linkHandle.hidden = true;
    setDropTarget(nodeAt(e.clientX, e.clientY, new Set([drag.linkFrom])));
    return;
  }
  if (drag.start && drag.nodeId) {
    if (e.shiftKey) {
      const target = nodeAt(e.clientX, e.clientY, descendants(drag.nodeId));
      drag.reparent = target;
      setDropTarget(target);
      setStatus(target ? `Pustite: presunúť pod „${nodes.get(target)?.title}“` : 'Pustite: presunúť na najvyššiu úroveň');
    } else if (drag.reparent !== undefined) {
      drag.reparent = undefined;
      setDropTarget(null);
      setStatus('Presun bez zmeny rodiča (Shift: zmeniť rodiča)');
    }
    // Move the node (and with it its whole subtree) in world space.
    const n = nodes.get(drag.nodeId)!;
    const d = cam.screenDelta(dx, dy);
    const local = toLocal(parentXf(n), drag.start.x + d.x, drag.start.y + d.y);
    const o = overrides.get(n.id);
    overrides.set(n.id, { xf: { ...(o?.xf ?? {}), x: local.x, y: local.y }, seq: Infinity });
    viewport.classList.add('dragging');
    layout();
  } else {
    cam.panBy(e.movementX, e.movementY);
  }
});

viewport.addEventListener('pointerup', (e) => {
  if (!drag || e.pointerId !== drag.pointer) return;
  const d = drag;
  drag = null;
  viewport.classList.remove('dragging');
  const target = dropTarget;
  setDropTarget(null);
  if (d.resize) {
    if (d.moved) {
      const keys: ('w' | 'h')[] = [];
      if (d.resize.dir.includes('e')) keys.push('w');
      if (d.resize.dir.includes('s')) keys.push('h');
      commitSize(d.resize.id, keys);
    }
    placeLinkHandle();
    return;
  }
  if (d.linkFrom) {
    linkPreview.style.display = 'none';
    placeLinkHandle();
    if (d.moved && target) addLink(d.linkFrom, target);
    return;
  }
  if (d.moved) {
    // Write to Org only once the mouse is released.
    if (d.start && d.nodeId) {
      const n = nodes.get(d.nodeId);
      if (n && d.reparent !== undefined && d.reparent !== n.parent) moveNode(n.id, d.reparent);
      else commitTransform(d.nodeId, ['x', 'y']);
    }
    return;
  }
  if (d.edge && mode === 'edit') {
    openEdgeMenu(d.edge, e.clientX, e.clientY);
    return;
  }
  // A click.
  const now = performance.now();
  if (!d.nodeId) {
    if (mode === 'edit' && lastClick?.id === '' && now - lastClick.t < 350) {
      lastClick = null;
      createAt(cam.screenToWorld(e.clientX, e.clientY), null);
      return;
    }
    lastClick = { id: '', t: now };
    selected = null;
    updateChrome();
    return;
  }
  if (lastClick && lastClick.id === d.nodeId && now - lastClick.t < 350) {
    lastClick = null;
    const xf = worldXf.get(d.nodeId)!;
    const onScreen = (sizes.get(d.nodeId)?.w ?? 360) * xf.s * cam.k;
    const n = nodes.get(d.nodeId)!;
    if (mode === 'edit' && n.type === 'frame' && onScreen > cam.W * 0.4 && !d.onTitle) {
      createAt(cam.screenToWorld(e.clientX, e.clientY), d.nodeId);
    } else if (mode === 'edit' && onScreen > cam.W * 0.4) startEdit(d.nodeId);
    else focusNode(d.nodeId);
    return;
  }
  lastClick = { id: d.nodeId, t: now };
  selected = d.nodeId;
  if (mode === 'present') {
    const i = path.indexOf(d.nodeId);
    if (i >= 0) goStep(i);
  } else {
    if (opts.follow) sendOp({ op: 'goto', id: d.nodeId });
    updateChrome();
  }
});

viewport.addEventListener('pointercancel', () => {
  drag = null;
});


// Shift+wheel scales, Alt+wheel rotates the node under the pointer (edit mode).
const pendingWheel = new Map<string, { timer: number; keys: Set<keyof Xf> }>();
viewport.addEventListener(
  'wheel',
  (e) => {
    e.preventDefault();
    const delta = e.deltaY || e.deltaX;
    const nodeEl = (e.target as Element).closest<HTMLElement>('.node');
    if (mode === 'edit' && nodeEl && (e.shiftKey || e.altKey)) {
      const n = nodes.get(nodeEl.dataset.id!)!;
      const cur = localXf(n);
      const o = overrides.get(n.id);
      const xf = { ...(o?.xf ?? {}) };
      if (e.shiftKey) xf.s = clamp(cur.s * Math.exp(-delta * 0.0015), 0.01, 100);
      else xf.r = Math.round(cur.r + Math.sign(delta) * 2);
      overrides.set(n.id, { xf, seq: Infinity });
      layout();
      const pending = pendingWheel.get(n.id) ?? { timer: 0, keys: new Set<keyof Xf>() };
      pending.keys.add(e.shiftKey ? 's' : 'r');
      clearTimeout(pending.timer);
      pending.timer = window.setTimeout(() => {
        pendingWheel.delete(n.id);
        commitTransform(n.id, [...pending.keys]);
      }, 450);
      pendingWheel.set(n.id, pending);
      return;
    }
    const speed = e.ctrlKey ? 0.01 : 0.0015; // ctrlKey: trackpad pinch
    cam.zoomAt(e.clientX, e.clientY, Math.exp(-delta * speed));
  },
  { passive: false },
);

// Clicks inside node content: internal links and click-to-play embeds.
viewport.addEventListener('click', (e) => {
  const t = e.target as Element;
  if (t.closest('.node.editing')) {
    if (t.closest('a')) e.preventDefault();
    return;
  }
  const link = t.closest<HTMLElement>('a.pz-link');
  if (link) {
    e.preventDefault();
    const id = link.dataset.id!;
    if (nodes.has(id)) {
      selected = id;
      focusNode(id);
      updateChrome();
    }
    return;
  }
  // Web page screenshot: the ↗ button always, the picture itself in present mode.
  const shot = t.closest<HTMLElement>('.webshot-open') ??
    (mode === 'present' && !draggedSinceDown ? t.closest<HTMLElement>('.webshot') : null);
  if (shot) {
    window.open(shot.dataset.href!, '_blank', 'noopener');
    return;
  }
  const pdfBtn = t.closest<HTMLElement>('[data-pdf]');
  const pdfBox = pdfBtn?.closest<HTMLElement>('.pdf');
  if (pdfBtn && pdfBox) {
    const what = pdfBtn.dataset.pdf;
    if (what === 'full') openPdfOverlay(pdfUrl(pdfBox));
    else flipPdf(pdfBox, what === 'next' ? 1 : -1);
    return;
  }
  const embed = t.closest<HTMLElement>('.embed');
  if (embed && !embed.querySelector('iframe')) {
    const src = encodeURIComponent(embed.dataset.src!);
    const url =
      embed.dataset.kind === 'youtube'
        ? `https://www.youtube-nocookie.com/embed/${src}?autoplay=1&rel=0`
        : `https://player.vimeo.com/video/${src}?autoplay=1`;
    embed.innerHTML = `<iframe src="${url}" allow="autoplay; fullscreen; picture-in-picture" allowfullscreen></iframe>`;
  }
});

// ---------------------------------------------------------------- PDF viewer overlay

// The full-screen view uses the browser's own PDF viewer (search, outline,
// zoom, presentation mode) opened at the page shown in the node.
const pdfOverlay = $('#pdf-overlay');
const pdfFrame = pdfOverlay.querySelector('iframe') as HTMLIFrameElement;
function openPdfOverlay(url: string) {
  pdfFrame.src = url;
  pdfOverlay.hidden = false;
  pdfOverlay.requestFullscreen?.().catch(() => {});
}
function closePdfOverlay() {
  if (pdfOverlay.hidden) return;
  pdfOverlay.hidden = true;
  pdfFrame.src = 'about:blank';
  if (document.fullscreenElement) document.exitFullscreen().catch(() => {});
}
pdfOverlay.querySelector('.close')!.addEventListener('click', closePdfOverlay);
// Esc leaves browser full screen; take the overlay down with it.
document.addEventListener('fullscreenchange', () => {
  if (!document.fullscreenElement) closePdfOverlay();
});

/** The PDF box of the selected node (edit) or the current step (present). */
function activePdf() {
  const id = mode === 'present' ? path[step] : selected;
  return id ? els.get(id)?.querySelector<HTMLElement>('.pdf') ?? null : null;
}

// ---------------------------------------------------------------- toolbar & keys

function action(name: string) {
  switch (name) {
    case 'mode':
      if (!isStatic) setMode(mode === 'edit' ? 'present' : 'edit');
      break;
    case 'overview':
      step = -1;
      overview();
      updateChrome();
      break;
    case 'edit':
      if (selected) startEdit(selected);
      else setStatus('Najprv vyberte uzol', true);
      break;
    case 'child':
      createChild();
      break;
    case 'sibling':
      createSibling();
      break;
    case 'delete':
      deleteSelected();
      break;
    case 'next':
      goStep(step + 1);
      break;
    case 'prev':
      goStep(step - 1);
      break;
    case 'links':
    case 'cables':
    case 'follow':
    case 'notes':
      opts[name] = !opts[name];
      drawEdges();
      updateChrome();
      break;
  }
}

$('#toolbar').addEventListener('click', (e) => {
  const b = (e.target as Element).closest<HTMLElement>('button[data-action]');
  if (b) action(b.dataset.action!);
});

const keys: Record<string, string> = {
  ArrowRight: 'next', ' ': 'next', PageDown: 'next',
  ArrowLeft: 'prev', PageUp: 'prev',
  Home: 'overview', o: 'overview', Escape: 'overview',
  p: 'mode', l: 'links', c: 'cables', f: 'follow', n: 'notes', e: 'edit', Enter: 'edit',
};
// Capture phase: editor shortcuts must win over the editor's own keymap
// (Ctrl+Enter would otherwise insert a line break first).
window.addEventListener(
  'keydown',
  (e) => {
    if (!editing) return;
    const save = e.key === 'Enter' && (e.ctrlKey || e.metaKey);
    if (save || (e.key === 'Escape' && linkPop.hidden)) {
      e.preventDefault();
      e.stopPropagation();
      save ? saveEdit() : cancelEdit();
    }
  },
  true,
);
window.addEventListener('keydown', (e) => {
  if (editing) {
    if (e.key === 'Escape' && !linkPop.hidden) {
      closeLinkPop();
    } else if (e.key === 'Enter' && e.target === editing.titleEl) {
      // Move to the body synchronously so fast typing lands there.
      e.preventDefault();
      const ed = editing.ed.editor;
      ed.view.focus();
      ed.commands.setTextSelection(1);
    }
    return;
  }
  if ((e.target as Element).closest('input, textarea, [contenteditable]')) return;
  if (!edgeMenu.hidden && e.key === 'Escape') return closeEdgeMenu();
  if (!pdfOverlay.hidden && e.key === 'Escape') return closePdfOverlay();
  // ↑ / ↓ turn the pages of the selected / current PDF node.
  if ((e.key === 'ArrowDown' || e.key === 'ArrowUp') && !e.ctrlKey && !e.metaKey && !e.altKey) {
    const pdf = activePdf();
    if (pdf) {
      e.preventDefault();
      return flipPdf(pdf, e.key === 'ArrowDown' ? 1 : -1);
    }
  }
  if (mode === 'edit' && e.key === 'Tab' && !e.shiftKey) {
    e.preventDefault();
    return action('child');
  }
  if (mode === 'edit' && e.key === 'Enter' && e.shiftKey) {
    e.preventDefault();
    return action('sibling');
  }
  if (mode === 'edit' && (e.key === 'Delete' || e.key === 'Backspace') && selected) {
    e.preventDefault();
    return action('delete');
  }
  if (mode === 'present' && (e.key === 'Enter' || e.key === 'e')) return;
  if (e.ctrlKey || e.metaKey || e.altKey) return;
  const a = keys[e.key];
  if (a) {
    e.preventDefault();
    action(a);
  }
});

// ---------------------------------------------------------------- creating & deleting nodes

const NEW_TITLE = 'Nový uzol';
const round = (v: number) => Math.round(v * 100) / 100;
/** Scale that makes a new node look normal-sized at the current zoom. */
function niceScale(worldScale: number) {
  const s = 1 / (cam.k * worldScale);
  if (s > 0.8 && s < 1.25) return undefined;
  return Number(s.toPrecision(2));
}

/**
 * Move a planned position (local to `parent`) step by step until the new
 * node's box does not overlap other nodes (ancestors such as frames excepted).
 */
function freeSpot(parent: string | null, x: number, y: number, s: number, dir: 'x' | 'y') {
  const pXf = (parent && worldXf.get(parent)) || { x: 0, y: 0, s: 1, r: 0 };
  const ancestors = new Set<string>();
  for (let a = parent; a; a = nodes.get(a)?.parent ?? null) ancestors.add(a);
  const hw = 180 * s * pXf.s + 30 * pXf.s;
  const hh = 90 * s * pXf.s + 30 * pXf.s;
  const step = dir === 'x' ? 420 * s : 260 * s;
  for (let i = 0; i < 40; i++) {
    const c = compose(pXf, { x, y, s: 1, r: 0 });
    const hit = [...worldXf.keys()].some((id) => {
      if (ancestors.has(id)) return false;
      const o = worldXf.get(id)!;
      const h = halfSize(id);
      return Math.abs(o.x - c.x) < h.w + hw && Math.abs(o.y - c.y) < h.h + hh;
    });
    if (!hit) break;
    if (dir === 'x') x += step;
    else y += step;
  }
  return { x, y };
}

async function createNode(spec: { parent: string | null; after?: string; x: number; y: number; scale?: number }) {
  if (mode !== 'edit') return;
  if (editing) {
    await saveEdit();
    if (editing) return;
  }
  const id = crypto.randomUUID();
  const parent = spec.parent ? nodes.get(spec.parent) : undefined;
  const after = spec.after ? nodes.get(spec.after) : undefined;
  const n: PNode = {
    id,
    parent: spec.parent,
    level: parent ? parent.level + 1 : 1,
    order: (after ?? parent)?.order ?? nodes.size + 1,
    title: NEW_TITLE,
    tags: [],
    x: round(spec.x),
    y: round(spec.y),
    scale: spec.scale ?? null,
    rot: null,
    w: null,
    h: null,
    type: 'text',
    media: null,
    html: '',
    body: '',
    notes: '',
    links: [],
    noedge: [],
    edgeStyle: null,
    line: 0,
  };
  const mine = ++seq;
  pendingCreates.set(id, mine);
  nodes.set(id, n);
  renderNode(n);
  layout();
  selected = id;
  startEdit(id, true);
  const ok = await sendOp({
    op: 'create', id, seq: mine, title: NEW_TITLE,
    parent: spec.after ? undefined : spec.parent ?? undefined,
    after: spec.after, x: n.x, y: n.y, scale: spec.scale,
  });
  if (!ok) {
    pendingCreates.delete(id);
    if ((editing as Editing | null)?.id === id) finishEdit();
    nodes.delete(id);
    const el = els.get(id);
    if (el) {
      resizeObserver.unobserve(el);
      el.remove();
      els.delete(id);
    }
    layout();
  }
}

/** New child of the selected node, next to its existing children. */
function createChild() {
  const p = selected ? nodes.get(selected) : undefined;
  if (!p) return setStatus('Najprv vyberte uzol', true);
  const kids = [...nodes.values()].filter((n) => n.parent === p.id).map(localXf);
  if (kids.length) {
    const last = kids.reduce((a, b) => (b.x > a.x ? b : a));
    const pos = freeSpot(p.id, last.x + 440 * last.s, last.y, last.s, 'x');
    createNode({ parent: p.id, ...pos, scale: last.s !== 1 ? last.s : undefined });
  } else {
    const h = sizes.get(p.id)?.h ?? 200;
    createNode({ parent: p.id, ...freeSpot(p.id, 0, h / 2 + 260, 1, 'x') });
  }
}

/** New sibling right of the selected node. */
function createSibling() {
  const sib = selected ? nodes.get(selected) : undefined;
  if (!sib) return setStatus('Najprv vyberte uzol', true);
  const l = localXf(sib);
  const w = sizes.get(sib.id)?.w ?? 360;
  const pos = freeSpot(sib.parent, l.x + (w + 80) * l.s, l.y, l.s, 'x');
  createNode({ parent: sib.parent, after: sib.id, ...pos, scale: l.s !== 1 ? l.s : undefined });
}

/** New node at a world point: top-level, or inside a frame. */
function createAt(p: { x: number; y: number }, frameId: string | null) {
  if (frameId) {
    const f = worldXf.get(frameId)!;
    const local = toLocal(f, p.x, p.y);
    createNode({ parent: frameId, x: local.x, y: local.y, scale: niceScale(f.s) });
  } else {
    createNode({ parent: null, x: p.x, y: p.y, scale: niceScale(1) });
  }
}

async function deleteSelected() {
  const n = selected ? nodes.get(selected) : undefined;
  if (!n || mode !== 'edit' || editing) return;
  const count = (id: string): number =>
    [...nodes.values()].filter((m) => m.parent === id).reduce((a, m) => a + 1 + count(m.id), 0);
  const sub = count(n.id);
  const msg = sub
    ? `Zmazať „${n.title}“ aj s ${sub} podnadpismi? (V Emacse sa dá vrátiť cez undo.)`
    : `Zmazať „${n.title}“? (V Emacse sa dá vrátiť cez undo.)`;
  if (!confirm(msg)) return;
  if (await sendOp({ op: 'delete', id: n.id, base: n.title, seq: ++seq })) {
    selected = n.parent;
    setStatus(`Zmazané: ${n.title}`);
  }
}

// ---------------------------------------------------------------- links & re-parenting

async function addLink(from: string, to: string) {
  const src = nodes.get(from);
  const dst = nodes.get(to);
  if (!src || !dst) return;
  if (src.media) return setStatus('Do mediálneho uzla (obrázok, video) sa odkaz pridať nedá', true);
  const existing = src.links.includes(to);
  if (existing && !src.noedge.includes(to)) return setStatus('Tento odkaz už existuje');
  if (await sendOp({ op: 'link', id: from, target: to, seq: ++seq })) {
    setStatus(existing ? `Šípka na „${dst.title}“ je znova viditeľná` : `Odkaz „${src.title}“ → „${dst.title}“ pridaný do textu`);
  }
}

/** Move a subtree under a new parent, keeping it where it is on the canvas. */
async function moveNode(id: string, parent: string | null) {
  const n = nodes.get(id)!;
  const w = worldXf.get(id)!;
  const p = (parent && worldXf.get(parent)) || { x: 0, y: 0, s: 1, r: 0 };
  const local = toLocal(p, w.x, w.y);
  const sc = w.s / p.s;
  const rot = w.r - p.r;
  const mine = ++seq;
  const o = overrides.get(id);
  if (o) o.seq = mine;
  const ok = await sendOp({
    op: 'move', id, parent, base: n.title, seq: mine,
    x: round(local.x), y: round(local.y),
    scale: Math.abs(sc - 1) < 0.005 ? null : Number(sc.toPrecision(3)),
    rot: Math.abs(rot) < 0.05 ? null : round(rot),
  });
  if (ok) {
    setStatus(parent ? `„${n.title}“ presunutý pod „${nodes.get(parent)?.title}“` : `„${n.title}“ je teraz na najvyššej úrovni`);
  } else if (overrides.get(id) === o) {
    overrides.delete(id);
    layout();
  }
}

const edgeMenu = $('#edgemenu');

function closeEdgeMenu() {
  edgeMenu.hidden = true;
}

function openEdgeMenu(edge: { kind: string; from: string; to: string }, x: number, y: number) {
  const a = nodes.get(edge.from);
  const b = nodes.get(edge.to);
  if (!a || !b) return;
  const style = a.edgeStyle ?? 'arrow';
  const styles: [string, string][] = [['arrow', '→ šípka'], ['dashed', '⇢ čiarkovaná'], ['curve', '⌒ oblúk'], ['line', '— čiara']];
  edgeMenu.innerHTML =
    edge.kind === 'link'
      ? `<h4>${esc(a.title)} → ${esc(b.title)}</h4>
         <button data-do="goto">Prejsť na cieľ</button>
         <button data-do="hide" title="Odkaz ostane v texte, šípka sa skryje (PZ_NOEDGE)">Skryť šípku</button>
         <button data-do="remove" class="danger" title="Odkaz sa zmení na obyčajný text">Odstrániť odkaz z textu</button>
         <div class="label">Štýl šípok z „${esc(a.title)}“</div>
         <div class="row">${styles
           .map(([k, l]) => `<button data-do="style" data-style="${k}" class="${k === style ? 'on' : ''}">${l}</button>`)
           .join('')}</div>`
      : `<h4>Kábel: ${esc(a.title)} → ${esc(b.title)}</h4>
         <button data-do="goto">Prejsť na podnadpis</button>
         <button data-do="nocable" title="Pridá tag :nocable:">Skryť kábel</button>`;
  edgeMenu.style.left = `${Math.min(x, window.innerWidth - 280)}px`;
  edgeMenu.style.top = `${Math.min(y, window.innerHeight - 220)}px`;
  edgeMenu.hidden = false;
  edgeMenu.onclick = async (ev) => {
    const btn = (ev.target as Element).closest<HTMLElement>('button[data-do]');
    if (!btn) return;
    closeEdgeMenu();
    switch (btn.dataset.do) {
      case 'goto':
        selected = edge.to;
        focusNode(edge.to);
        updateChrome();
        break;
      case 'hide':
      case 'remove':
        if (await sendOp({ op: 'unlink', id: edge.from, target: edge.to, how: btn.dataset.do, seq: ++seq }))
          setStatus(btn.dataset.do === 'hide' ? 'Šípka skrytá (PZ_NOEDGE)' : 'Odkaz odstránený z textu');
        break;
      case 'style':
        await sendOp({ op: 'style', id: edge.from, style: btn.dataset.style, seq: ++seq });
        break;
      case 'nocable':
        if (await sendOp({ op: 'tag', id: edge.to, tag: 'nocable', on: true, seq: ++seq }))
          setStatus('Kábel skrytý (tag :nocable:)');
        break;
    }
  };
}

// ---------------------------------------------------------------- WYSIWYG editing

const formatBar = $('#format');
const linkPop = $<HTMLFormElement>('#linkpop');

function startEdit(id: string, selectTitle = false) {
  if (mode !== 'edit') return;
  if (editing) {
    if (editing.id === id) return;
    saveEdit();
    if (editing) return; // could not save: stay in the current editor
  }
  const n = nodes.get(id);
  const el = els.get(id);
  if (!n || !el) return;
  selected = id;
  const body = el.querySelector('.body') as HTMLElement;
  const titleEl = el.querySelector('.title') as HTMLElement;
  body.innerHTML = '';
  const ed = createOrgEditor(body, n.body ?? '', updateFormatBar);
  titleEl.contentEditable = 'plaintext-only';
  titleEl.spellcheck = false;
  el.classList.add('editing');
  el.dataset.base = `${el.dataset.base} editing`;
  editing = { id, ed, baseBody: n.body ?? '', baseTitle: n.title, titleEl, saving: false };
  formatBar.hidden = false;
  updateFormatBar();
  updateChrome();
  focusNode(id);
  requestAnimationFrame(() => {
    if (!selectTitle) return ed.editor.commands.focus('end');
    titleEl.focus();
    const range = document.createRange();
    range.selectNodeContents(titleEl);
    getSelection()?.removeAllRanges();
    getSelection()?.addRange(range);
  });
}

function finishEdit() {
  if (!editing) return;
  const { id, ed, titleEl } = editing;
  editing = null;
  ed.destroy();
  titleEl.contentEditable = 'false';
  formatBar.hidden = true;
  closeLinkPop();
  const el = els.get(id);
  if (el) {
    el.dataset.key = ''; // force a fresh render
    const n = nodes.get(id);
    if (n) renderNode(n);
  }
  layout();
}

function cancelEdit() {
  finishEdit();
  setStatus('Úprava zrušená');
}

let savePromise: Promise<void> = Promise.resolve();
/** Save the open editor; concurrent callers wait for the same save. */
function saveEdit(): Promise<void> {
  if (editing && !editing.saving) savePromise = doSave();
  return savePromise;
}

async function doSave() {
  const e = editing;
  if (!e) return;
  const title = (e.titleEl.textContent ?? '').replace(/\s+/g, ' ').trim();
  const bodyChanged = e.ed.dirty();
  const titleChanged = title !== e.baseTitle && title !== '';
  if (!bodyChanged && !titleChanged) {
    finishEdit();
    return;
  }
  e.saving = true;
  const body = e.ed.value();
  let ok = true;
  if (bodyChanged) ok = await sendOp({ op: 'text', id: e.id, base: e.baseBody, body, seq: ++seq });
  if (ok && titleChanged) {
    ok = await sendOp({ op: 'title', id: e.id, base: e.baseTitle, title, seq: ++seq });
    if (!ok && bodyChanged) e.baseBody = ''; // body already written; do not resend it blindly
  }
  e.saving = false;
  if (!ok) {
    setStatus(`${statusEl.textContent} – úpravu môžete zrušiť (Esc)`, true);
    return;
  }
  // Show the edited text until Emacs sends the freshly exported HTML.
  const el = els.get(e.id);
  const html = e.ed.editor.getHTML();
  finishEdit();
  if (el && editing === null) {
    (el.querySelector('.body') as HTMLElement).innerHTML = html;
    (el.querySelector('.title') as HTMLElement).textContent = title || e.baseTitle;
    el.dataset.key = '';
  }
  setStatus('Uložené do Emacsu (buffer)');
}

const commands: Record<string, () => void> = {
  bold: () => editing!.ed.editor.chain().focus().toggleBold().run(),
  italic: () => editing!.ed.editor.chain().focus().toggleItalic().run(),
  underline: () => editing!.ed.editor.chain().focus().toggleUnderline().run(),
  strike: () => editing!.ed.editor.chain().focus().toggleStrike().run(),
  code: () => editing!.ed.editor.chain().focus().toggleMark('code', { delim: '~' }).run(),
  verbatim: () => editing!.ed.editor.chain().focus().toggleMark('code', { delim: '=' }).run(),
  bulletList: () => editing!.ed.editor.chain().focus().toggleBulletList().run(),
  orderedList: () => editing!.ed.editor.chain().focus().toggleOrderedList().run(),
  taskList: () => editing!.ed.editor.chain().focus().toggleTaskList().run(),
  blockquote: () => editing!.ed.editor.chain().focus().toggleBlockquote().run(),
  undo: () => editing!.ed.editor.chain().focus().undo().run(),
  redo: () => editing!.ed.editor.chain().focus().redo().run(),
  math: () => insertMath(false),
  mathBlock: () => insertMath(true),
  raw: () =>
    editing!.ed.editor
      .chain()
      .focus()
      .insertContent({ type: 'orgRaw', attrs: { text: '#+begin_src \n\n#+end_src' } })
      .run(),
  link: () => openLinkPop(),
  save: () => saveEdit(),
  cancel: () => cancelEdit(),
};

function insertMath(display: boolean) {
  const latex = prompt(display ? 'Blokový vzorec (LaTeX)' : 'Vzorec (LaTeX)', '');
  if (!latex) return;
  editing!.ed.editor.chain().focus().insertContent({ type: 'mathInline', attrs: { latex, display } }).run();
}

function updateFormatBar() {
  if (!editing) return;
  const ed = editing.ed.editor;
  const active: Record<string, boolean> = {
    bold: ed.isActive('bold'),
    italic: ed.isActive('italic'),
    underline: ed.isActive('underline'),
    strike: ed.isActive('strike'),
    code: ed.isActive('code', { delim: '~' }),
    verbatim: ed.isActive('code', { delim: '=' }),
    link: ed.isActive('link'),
    bulletList: ed.isActive('bulletList'),
    orderedList: ed.isActive('orderedList'),
    taskList: ed.isActive('taskList'),
    blockquote: ed.isActive('blockquote'),
  };
  for (const b of formatBar.querySelectorAll<HTMLElement>('button[data-cmd]')) {
    b.classList.toggle('on', !!active[b.dataset.cmd!]);
  }
  (formatBar.querySelector('[data-cmd="undo"]') as HTMLButtonElement).disabled = !ed.can().undo();
  (formatBar.querySelector('[data-cmd="redo"]') as HTMLButtonElement).disabled = !ed.can().redo();
}

formatBar.addEventListener('mousedown', (e) => e.preventDefault()); // keep the editor selection
formatBar.addEventListener('click', (e) => {
  const b = (e.target as Element).closest<HTMLElement>('button[data-cmd]');
  if (b && editing) commands[b.dataset.cmd!]?.();
});

function openLinkPop() {
  if (!editing) return;
  const list = linkPop.querySelector('datalist')!;
  list.innerHTML = [...nodes.values()]
    .filter((n) => !n.id.startsWith('@'))
    .map((n) => `<option value="id:${esc(n.id)}">${esc(n.title)}</option>`)
    .join('');
  const input = linkPop.elements.namedItem('href') as HTMLInputElement;
  input.value = editing.ed.editor.getAttributes('link').href ?? '';
  const r = formatBar.querySelector('[data-cmd="link"]')!.getBoundingClientRect();
  linkPop.style.left = `${r.left}px`;
  linkPop.style.top = `${r.bottom + 6}px`;
  linkPop.hidden = false;
  input.focus();
}

function closeLinkPop() {
  linkPop.hidden = true;
}

linkPop.addEventListener('submit', (e) => {
  e.preventDefault();
  if (!editing) return;
  const href = (linkPop.elements.namedItem('href') as HTMLInputElement).value.trim();
  const chain = editing.ed.editor.chain().focus().extendMarkRange('link');
  if (!href) chain.unsetLink().run();
  else if (editing.ed.editor.state.selection.empty && !editing.ed.editor.isActive('link')) {
    const title = href.startsWith('id:') ? nodes.get(href.slice(3))?.title : undefined;
    chain.insertContent({ type: 'text', text: title ?? href, marks: [{ type: 'link', attrs: { href } }] }).run();
  } else chain.setLink({ href }).run();
  closeLinkPop();
});
linkPop.querySelector('[data-unlink]')!.addEventListener('click', () => {
  editing?.ed.editor.chain().focus().extendMarkRange('link').unsetLink().run();
  closeLinkPop();
});

// ---------------------------------------------------------------- start

cam.apply();
updateChrome();
// A static export embeds the state; otherwise talk to Emacs.
if (embedded) {
  document.body.classList.add('static');
  opts.follow = false;
  applyState(embedded);
  setMode('present');
  setStatus('');
} else connect();
