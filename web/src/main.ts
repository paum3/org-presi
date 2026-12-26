import 'katex/dist/katex.min.css';
import './style.css';
import renderMathInElement from 'katex/contrib/auto-render';
import { Camera, View } from './camera';
import { Xf, clamp, compose, rad, toLocal } from './geometry';
import type { BoardMsg, FocusMsg, PNode, State } from './types';
import { createOrgEditor, OrgEditor } from './editor';
import { flipPdf, mountPdf, pdfUrl } from './pdf';
import { layoutFrame, type LItem, type Opt } from './frame';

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
/** State embedded by M-x org-presi-export: no Emacs, presentation only. */
const embedded = (window as unknown as { PRESI_STATE?: State }).PRESI_STATE;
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
/** Local transform of nodes inside a frame, computed by the frame layout. */
const frameXf = new Map<string, Xf>();
/** CSS width chosen by the frame layout for nodes without PS_W. */
const layoutW = new Map<string, number>();
/** CSS size of frames, from their content. */
const frameSize = new Map<string, { w: number; h: number }>();
/** Previous arrangement of each frame (it stays unless a much better one appears). */
const frameSig = new Map<string, string>();
/** Size of a node at a CSS width, as seen up close (cache of measureNode). */
const measured = new Map<string, Map<string, { w: number; h: number }>>();
let framesDirty = true;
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
/** CSS width of a node: being resized, PS_W, from the frame layout, or the default. */
const nodeWidth = (n: PNode) =>
  sizeOverrides.get(n.id)?.w ?? n.w ?? frameSize.get(n.id)?.w ?? layoutW.get(n.id) ?? defaultWidth(n);

/** Positions for nodes that have no PS_X / PS_Y yet. */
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
  const f = frameXf.get(n.id);
  // Inside a frame the layout decides; a node being dragged follows the pointer.
  if (f) return drag?.nodeId === n.id ? { ...f, x: o.x ?? f.x, y: o.y ?? f.y } : f;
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

// ---------------------------------------------------------------- frames

const isFrame = (n: PNode | undefined) => n?.type === 'frame';
let frameOfMemo = { structure: -1, map: new Map<string, string | null>() };
/**
 * The outermost frame that contains node `id` (the node itself excluded),
 * or null. Everything inside a frame is laid out by it and shown with it
 * in one step.
 */
function frameOf(id: string): string | null {
  if (frameOfMemo.structure !== structure) frameOfMemo = { structure, map: new Map() };
  const memo = frameOfMemo.map;
  if (memo.has(id)) return memo.get(id)!;
  let f: string | null = null;
  const seen = new Set<string>();
  for (let p = nodes.get(id)?.parent ?? null; p && !seen.has(p); p = nodes.get(p)?.parent ?? null) {
    seen.add(p);
    if (isFrame(nodes.get(p))) f = p;
  }
  memo.set(id, f);
  return f;
}

/** Ask for a new frame layout on the next animation frame. */
let framesRaf = 0;
function relayoutFrames() {
  framesDirty = true;
  if (!framesRaf) framesRaf = requestAnimationFrame(() => { framesRaf = 0; layout(); });
}

/** Forget what was measured for a node (its content changed). */
function forgetSize(id: string) {
  measured.delete(id);
  framesDirty = true;
}

/**
 * Size of a node as seen up close (without the zoom classes), at CSS width
 * w. With `head`, the height of its title and text alone (a frame without
 * its minimum height).
 */
function measureNode(id: string, w: number, head = false) {
  const el = els.get(id)!;
  let c = measured.get(id);
  if (!c) measured.set(id, (c = new Map()));
  const key = `${head ? 'h' : ''}${w}`;
  const hit = c.get(key);
  if (hit) return hit;
  const cls = el.className, width = el.style.width, minH = el.style.minHeight;
  el.className = el.dataset.base ?? 'node';
  el.style.width = `${w}px`;
  if (head) el.style.minHeight = '';
  const r = { w: el.offsetWidth, h: el.offsetHeight };
  el.className = cls;
  el.style.width = width;
  el.style.minHeight = minH;
  c.set(key, r);
  return r;
}

/** Widths the layout may give a node without a fixed size (PS_W, PS_H). */
const TEXT_WIDTHS = [260, 360, 480, 640];
const MEDIA_WIDTHS = [360, 480, 640];

/**
 * Lay out the content of every frame (see frame.ts): the positions, scales
 * and widths of all nodes inside it and the size of the frame. Nothing is
 * written to the Org file.
 */
function layoutFrames() {
  framesDirty = false;
  const oldW = new Map([...layoutW, ...[...frameSize].map(([id, s]) => [id, s.w] as const)]);
  frameXf.clear();
  layoutW.clear();
  frameSize.clear();
  const kidsOf = new Map<string, PNode[]>();
  for (const n of nodes.values()) {
    if (!n.parent || !nodes.has(n.parent)) continue;
    // hidden nodes are left out of the layout in the presentation
    if (mode === 'present' && n.tags.includes('hidden')) continue;
    if (!kidsOf.has(n.parent)) kidsOf.set(n.parent, []);
    kidsOf.get(n.parent)!.push(n);
  }
  for (const list of kidsOf.values()) list.sort((a, b) => a.order - b.order);
  const screen = fitArea(56);

  const item = (n: PNode, top: boolean): LItem => {
    const el = els.get(n.id)!;
    const kids = (kidsOf.get(n.id) ?? []).filter((k) => els.has(k.id)).map((k) => item(k, false));
    const s = top ? 1 : overrides.get(n.id)?.xf.s ?? n.scale ?? 1;
    if (isFrame(n)) {
      const pad = parseFloat(getComputedStyle(el).paddingLeft) || 0;
      const so = sizeOverrides.get(n.id);
      const minW = (so ? so.w : n.w) ?? 0;
      return { id: n.id, s, opts: [], kids, box: { pad, minW, head: (w) => measureNode(n.id, Math.round(w), true).h } };
    }
    const so = sizeOverrides.get(n.id);
    const free = !so && n.w == null && n.h == null && editing?.id !== n.id && !n.tags.includes('circle');
    const widths = free ? (n.media ? MEDIA_WIDTHS : TEXT_WIDTHS) : [nodeWidth(n)];
    // the node being edited keeps the size it has now
    const opts: Opt[] = editing?.id === n.id
      ? [{ w: el.offsetWidth, h: el.offsetHeight, cw: nodeWidth(n) }]
      : widths.map((w) => ({ ...measureNode(n.id, w), cw: w }));
    return { id: n.id, s, opts, kids };
  };

  for (const f of nodes.values()) {
    if (!isFrame(f) || frameOf(f.id) || !els.has(f.id) || !kidsOf.get(f.id)?.length) continue;
    const so = sizeOverrides.get(f.id);
    const fw = so ? so.w : f.w;
    const fh = so ? so.h : f.h;
    const res = layoutFrame(item(f, true), screen, fw && fh ? { w: fw, h: fh } : null, frameSig.get(f.id));
    frameSig.set(f.id, res.sig);
    const self = { x: res.w / 2, y: res.h / 2, es: 1 };
    for (const [id, p] of res.nodes) {
      if (p.bh != null) frameSize.set(id, { w: p.cw, h: p.bh });
      else if (nodes.get(id)!.w == null && !sizeOverrides.has(id)) layoutW.set(id, p.cw);
      if (id === f.id) continue;
      const parent = nodes.get(id)!.parent!;
      const pp = parent === f.id ? self : res.nodes.get(parent)!;
      frameXf.set(id, { x: (p.x - pp.x) / pp.es, y: (p.y - pp.y) / pp.es, s: p.es / pp.es, r: 0 });
    }
  }
  // Apply the new widths (and the old ones that are no longer chosen).
  for (const id of new Set([...oldW.keys(), ...layoutW.keys(), ...frameSize.keys()])) {
    const n = nodes.get(id);
    const el = els.get(id);
    if (!n || !el || editing?.id === id) continue;
    const fs = frameSize.get(id);
    const so = sizeOverrides.get(id);
    setNodeSize(el, nodeWidth(n), so ? so.h : fs ? fs.h : n.h);
    sizes.set(id, fs ? { w: fs.w, h: fs.h } : measureNode(id, nodeWidth(n)));
  }
}

// ---------------------------------------------------------------- rendering

const esc = (s: string) =>
  s.replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]!);

/** The heading as HTML: Org emphasis, links and LaTeX rendered by Emacs. */
const titleHtml = (n: PNode) => n.titleHtml ?? esc(n.title);

/** The heading as plain text, without Org markup (for messages and lists). */
function plainTitle(n: PNode | undefined): string {
  if (!n) return '';
  if (!n.titleHtml) return n.title;
  const t = document.createElement('template');
  t.innerHTML = n.titleHtml;
  return (t.content.textContent ?? n.title).replace(/\s+/g, ' ').trim();
}

function mediaHtml(n: PNode): string | null {
  const m = n.media;
  if (!m) return null;
  const src = esc(m.src);
  switch (m.kind) {
    case 'image':
      return `<img src="${src}" alt="${esc(plainTitle(n))}" draggable="false">`;
    case 'video':
      return `<video src="${src}" controls preload="metadata"></video>`;
    case 'youtube':
      return `<div class="embed" data-kind="youtube" data-src="${src}"
        style="background-image:url(https://img.youtube.com/vi/${src}/hqdefault.jpg)">
        <button class="play" aria-label="Play">▶</button></div>`;
    case 'vimeo':
      return `<div class="embed" data-kind="vimeo" data-src="${src}"
        style="background-image:url(https://vumbnail.com/${src}.jpg)">
        <button class="play" aria-label="Play">▶</button></div>`;
    case 'web': {
      let host = m.src;
      try {
        host = new URL(m.src).host;
      } catch {
        /* keep the raw URL */
      }
      const inner = m.thumb
        ? `<img src="${esc(m.thumb)}" alt="${esc(host)}" draggable="false">`
        : `<span class="webshot-msg">${m.status === 'failed' ? 'Preview failed' : 'Loading preview…'}<br>${esc(host)}</span>`;
      return `<div class="webshot${m.thumb ? '' : ' empty'}" data-href="${src}" title="${src}">${inner}
        <button class="webshot-open" data-href="${src}" title="Open page">↗</button></div>`;
    }
    case 'pdf':
      return `<div class="pdf" data-src="${src}" data-data="${esc(m.data ?? '')}"><canvas></canvas>
        <div class="pdf-bar">
          <button data-pdf="prev" title="Previous page (↑)">‹</button>
          <span class="pdf-page">…</span>
          <button data-pdf="next" title="Next page (↓)">›</button>
          <button data-pdf="full" title="Full screen in the PDF viewer">⛶</button>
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
      // Inside a frame: when the node seen up close is no longer what was
      // measured (a picture loaded, a font arrived), lay the frame out again.
      const n = nodes.get(id);
      const known = measured.get(id)?.get(String(Math.round(parseFloat(el.style.width))));
      if (n && !isFrame(n) && frameOf(id) && known && editing?.id !== id && drag?.nodeId !== id &&
          !/\b(far|tiny)\b/.test(el.className) && (known.w !== w || known.h !== h)) {
        forgetSize(id);
        relayoutFrames();
      }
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
  const key = JSON.stringify([n.title, n.titleHtml, n.bg, n.fg, n.type, n.media, n.html, n.tags, n.w, n.h, so?.w, so?.h, n.ext, n.embed]);
  if (el.dataset.key === key) return;
  el.dataset.key = key;
  el.dataset.base = [
    'node',
    `type-${n.type}`,
    ...(n.ext ? ['ext'] : []),
    ...(n.bg ? ['custom-bg'] : []),
    ...(n.fg ? ['custom-fg'] : []),
    ...n.tags.map((t) => `tag-${t}`),
  ].join(' ');
  el.className = el.dataset.base;
  el.style.background = cssSafe(n.bg ?? '');
  el.style.color = cssSafe(n.fg ?? '');
  forgetSize(n.id);
  setNodeSize(el, nodeWidth(n), so ? so.h : frameSize.get(n.id)?.h ?? n.h);
  const titleEl = el.querySelector('.title') as HTMLElement;
  // one inline box: a zoomed-out title is a flexbox, which would drop the
  // spaces between text and <b>/<i> items
  titleEl.innerHTML = `<span>${titleHtml(n)}</span>`;
  renderMath(titleEl);
  const body = el.querySelector('.body') as HTMLElement;
  body.innerHTML = (mediaHtml(n) ?? n.html) + embedLabel(n);
  const pdf = body.querySelector<HTMLElement>('.pdf');
  if (pdf) mountPdf(pdf, n.id);
  renderMath(body);
  fitFont(n.id);
  // a picture inside the text changes what fits once it has loaded
  for (const img of body.querySelectorAll('img')) {
    if (!img.complete) img.addEventListener('load', () => loaded(n.id), { once: true });
  }
  for (const video of body.querySelectorAll('video')) {
    if (video.readyState < 1) video.addEventListener('loadedmetadata', () => loaded(n.id), { once: true });
  }
}

/** A picture or video in a node has loaded: its size has changed. */
function loaded(id: string) {
  fitFont(id);
  if (frameOf(id) || isFrame(nodes.get(id))) {
    forgetSize(id);
    relayoutFrames();
  }
}

/** Node types whose text grows to fill a box with a fixed size. */
const FIT_TYPES = new Set(['text', 'embed']);

/**
 * The smallest font a fitted node may get, relative to its width: a node is
 * presented zoomed to fill the screen, so what stays legible depends on the
 * text size relative to the node, not on the current zoom. The default
 * (17px in a 360px node) is about width / 21.
 */
const MIN_FONT_RATIO = 30;
/** Absolute minimum font of a fitted node (px); below it the node grows. */
const MIN_FONT_PX = 3;
/** An image in a fitted node is never squeezed below this height (px). */
const MIN_IMG_H = 40;

/**
 * A text node with a fixed width and height (PS_W + PS_H, e.g. set with the
 * resize handles) gets the largest font at which all its content still
 * fits the box. Title and text grow together (their sizes are in em).
 * The font never drops below width / MIN_FONT_RATIO: when the content does
 * not fit even then, the pictures in the text shrink instead of the text,
 * and if that is still not enough the node grows taller than PS_H.
 */
function fitFont(id: string) {
  const n = nodes.get(id);
  const el = els.get(id);
  if (!n || !el || editing?.id === id) return; // the editor keeps its size
  const imgs = [...el.querySelectorAll<HTMLElement>('.body img, .body video')];
  for (const img of imgs) {
    img.style.maxHeight = '';
    img.style.objectFit = '';
  }
  const so = sizeOverrides.get(id);
  const h = so ? so.h : n.h;
  if (!FIT_TYPES.has(n.type) || !h) {
    el.style.fontSize = '';
    return;
  }
  // Measure as seen up close: without the zoom classes and the minimum height.
  const cls = el.className;
  const minH = el.style.minHeight;
  el.className = el.dataset.base ?? 'node';
  el.style.minHeight = '';
  const fits = (px: number) => {
    el.style.fontSize = `${px}px`;
    return el.offsetHeight <= h + 0.5 && el.scrollWidth <= el.clientWidth + 1;
  };
  const w = nodeWidth(n);
  let lo = Math.max(6, w / MIN_FONT_RATIO);
  let hi = Math.max(lo, h);
  if (!fits(lo)) {
    // Too much content for the smallest legible font: give the pictures
    // whatever height the text leaves free at that font.
    if (imgs.length) {
      for (const img of imgs) img.style.display = 'none';
      const free = h - el.offsetHeight;
      for (const img of imgs) {
        img.style.display = '';
        img.style.maxHeight = `${Math.max(MIN_IMG_H, free / imgs.length)}px`;
        img.style.objectFit = 'contain';
      }
    }
    // The box (PS_W × PS_H) wins: if it still does not fit, the font goes
    // below the legibility limit rather than the node growing taller –
    // otherwise widening a node would make it taller too.
    if (!fits(lo)) {
      hi = lo;
      lo = MIN_FONT_PX;
      for (let i = 0; i < 14; i++) {
        const mid = (lo + hi) / 2;
        if (fits(mid)) lo = mid;
        else hi = mid;
      }
    }
  } else {
    for (let i = 0; i < 14; i++) {
      const mid = (lo + hi) / 2;
      if (fits(mid)) lo = mid;
      else hi = mid;
    }
  }
  el.style.fontSize = `${Math.floor(lo * 10) / 10}px`;
  el.style.minHeight = minH;
  el.className = cls;
}

/** Source of embedded content shown under an embed node (or its error). */
function embedLabel(n: PNode) {
  if (!n.embed) return '';
  return n.embed.error
    ? `<div class="embed-src error">⚠ ${esc(n.embed.error)}</div>`
    : `<div class="embed-src" title="Content embedded from another file">↪ ${esc(n.embed.src)}</div>`;
}

/** Node ids of content embedded from another file start with "@@". */
const isExt = (id: string | null | undefined) => !!id && !!nodes.get(id)?.ext;
const EXT_MSG = 'Embedded content (from another file) cannot be changed this way – edit it in its source file';

/** Width and (minimum) height of a node, i.e. PS_W / PS_H. */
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
  if (framesDirty) layoutFrames();
  computeWorld();
  for (const [id, el] of els) {
    const xf = worldXf.get(id);
    if (!xf) continue;
    el.style.transform = `translate(${xf.x}px, ${xf.y}px) rotate(${xf.r}deg) scale(${xf.s}) translate(-50%, -50%)`;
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
 * #+PROPERTY: PS_… lines of the Org file.
 */
function applySettings(s: State) {
  settings = s.settings ?? {};
  const html = document.documentElement;
  const root = html.style;
  // PS_THEME picks one of the :root[data-theme=…] blocks in style.css.
  const theme = cssSafe(settings.PS_THEME).toLowerCase();
  if (theme && theme !== 'paper' && theme !== 'default') html.dataset.theme = theme;
  else delete html.dataset.theme;
  const set = (name: string, v: string) => (v ? root.setProperty(name, v) : root.removeProperty(name));
  const bg = cssSafe(settings.PS_BG);
  const fg = cssSafe(settings.PS_FG);
  set('--bg', bg);
  set('--dot', fg);
  // PS_RADIUS: corner rounding of the nodes in px (0 = square corners).
  const radius = num(settings.PS_RADIUS, NaN);
  set('--radius', Number.isFinite(radius) ? `${Math.max(0, radius)}px` : '');

  // Grid defaults come from the theme (--grid, --dot-size, --dot-shape).
  const css = getComputedStyle(html);
  const cssVar = (name: string) => css.getPropertyValue(name).trim();
  // PS_GRID: "22" or "40 20" (horizontal, vertical spacing in px); "none" hides it.
  const [gx, gy] = (settings.PS_GRID ?? '').trim().split(/\s+/).map((v) => num(v, NaN));
  const sx = Number.isFinite(gx) ? gx : num(cssVar('--grid'), 22);
  const sy = Number.isFinite(gy) ? gy : sx;
  // A dot larger than the spacing would fill the whole canvas.
  const dot = Math.min(num(settings.PS_DOT, num(cssVar('--dot-size'), 2)), sx, sy);
  if (isOff(settings.PS_GRID) || sx <= 0 || sy <= 0 || dot <= 0) {
    viewport.style.backgroundImage = 'none';
  } else {
    const color = cssSafe(fg || cssVar('--dot'));
    const square = /^(square|pixel|rect)/i.test(settings.PS_DOT_SHAPE || cssVar('--dot-shape'));
    const mark = square
      ? `<rect x="${sx / 2 - dot / 2}" y="${sy / 2 - dot / 2}" width="${dot}" height="${dot}" shape-rendering="crispEdges"/>`
      : `<circle cx="${sx / 2}" cy="${sy / 2}" r="${dot / 2}"/>`;
    const svg = `<svg xmlns="http://www.w3.org/2000/svg" width="${sx}" height="${sy}" fill="${color}">${mark}</svg>`;
    viewport.style.backgroundImage = `url("data:image/svg+xml,${encodeURIComponent(svg)}")`;
    viewport.style.backgroundSize = `${sx}px ${sy}px`;
  }

  // PS_TITLE: hide it with "no", or give a different text than #+TITLE.
  const custom = settings.PS_TITLE?.trim();
  const text = isOff(custom) ? '' : custom || s.docTitle || '';
  titleEl.hidden = !text;
  titleEl.textContent = text;
  titleEl.style.fontSize = `${num(settings.PS_TITLE_SIZE, 160)}px`;
  titleEl.style.color = cssSafe(settings.PS_TITLE_COLOR);
  titleEl.style.fontFamily = cssSafe(settings.PS_TITLE_FONT);
}

/** Put the title at PS_TITLE_X/Y, or centred above all nodes. */
function placeTitle() {
  if (titleEl.hidden) {
    titleBox = null;
    return;
  }
  // As wide as the content of the presentation (all nodes), wrapped and
  // centred; at least a few letters wide so a narrow tree keeps words whole.
  const b = nodesBounds();
  const fontPx = parseFloat(titleEl.style.fontSize) || 160;
  if (b) {
    titleEl.style.width = `${Math.max(b.x1 - b.x0, fontPx * 4)}px`;
    titleEl.style.whiteSpace = 'normal';
    titleEl.style.textAlign = 'center';
  } else {
    titleEl.style.width = '';
    titleEl.style.whiteSpace = '';
  }
  const w = titleEl.offsetWidth / 2;
  const h = titleEl.offsetHeight / 2;
  let x = num(settings.PS_TITLE_X, NaN);
  let y = num(settings.PS_TITLE_Y, NaN);
  if (Number.isNaN(x) || Number.isNaN(y)) {
    if (Number.isNaN(x)) x = b ? (b.x0 + b.x1) / 2 : 0;
    if (Number.isNaN(y)) y = b ? b.y0 - h * 1.6 : 0;
  }
  titleBox = { x, y, w, h };
  titleEl.style.transform = `translate(${x}px, ${y}px) translate(-50%, -50%)`;
}

/** Bumped whenever the tree may have changed, to refresh `raisedZ`. */
let structure = 0;
let raised = { key: '', z: new Map<string, number>() };
/** Above every heading level: the content of an active frame. */
const RAISE = 1000;
/** Above that: the active node itself. */
const TOP = 2000;

/**
 * z-index of the active nodes – being edited, being dragged, the current
 * step (present) or the selected one (edit). The node itself goes on top
 * of everything, its own sub-headings included. An active frame is the
 * exception: it holds its children, so the whole subtree is raised and
 * the children stay above the frame.
 */
function raisedZ() {
  const active = [editing?.id, drag?.nodeId, mode === 'present' && step >= 0 ? path[step] : selected];
  const key = `${structure}|${active.join('|')}`;
  if (raised.key !== key) {
    const z = new Map<string, number>();
    for (const id of active) {
      const n = id ? nodes.get(id) : undefined;
      if (!n) continue;
      if (n.type === 'frame') {
        for (const d of descendants(n.id)) {
          const m = nodes.get(d)!;
          z.set(d, Math.max(z.get(d) ?? 0, RAISE + m.level));
        }
      } else z.set(n.id, TOP + n.level);
    }
    raised = { key, z };
  }
  return raised.z;
}

/** Semantic zoom: show detail according to the on-screen size of each node. */
function updateLOD() {
  const up = raisedZ();
  for (const [id, el] of els) {
    const xf = worldXf.get(id);
    const n = nodes.get(id);
    if (!xf || !n) continue;
    const z = String(up.get(id) ?? n.level);
    if (el.style.zIndex !== z) el.style.zIndex = z;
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
  placeMediaHandle();
  if (!show) return;
  const h = halfSize(id!);
  const r = (xf!.r * Math.PI) / 180;
  const p = cam.worldToScreen(xf!.x + h.w * Math.cos(r), xf!.y + h.w * Math.sin(r));
  linkHandle.style.transform = `translate(${p.x + 26}px, ${p.y}px) translate(-50%, -50%)`;
}

/**
 * Pictures and videos alone in their paragraph (data-pz-media, numbered by
 * Emacs) get a corner handle in edit mode; their width goes to #+ATTR_HTML.
 */
const mediaHandle = $('#media-handle');
let mediaHover: { id: string; el: HTMLElement } | null = null;

function setMediaHover(h: { id: string; el: HTMLElement } | null) {
  if (mediaHover?.el !== h?.el) {
    mediaHover?.el.classList.remove('media-hover');
    h?.el.classList.add('media-hover');
  }
  mediaHover = h;
  placeMediaHandle();
}

function placeMediaHandle() {
  const h = mediaHover;
  const show = !!h && mode === 'edit' && !editing && h.el.isConnected && !drag?.linkFrom;
  mediaHandle.hidden = !show;
  if (!show) return;
  const r = h!.el.getBoundingClientRect();
  const v = viewport.getBoundingClientRect();
  mediaHandle.style.transform = `translate(${r.right - v.left}px, ${r.bottom - v.top}px) translate(-50%, -50%)`;
}

/** Write the width of a picture or video set with its handle to Org. */
async function commitMediaSize(id: string, el: HTMLElement, index: number, width: number) {
  const ok = await sendOp({ op: 'media-size', id, index, width: Math.round(width), seq: ++seq });
  if (ok) {
    setStatus(`Picture width ${Math.round(width)} px saved (#+ATTR_HTML)`);
    return;
  }
  const n = nodes.get(id);
  const nodeEl = els.get(id);
  if (n && nodeEl) {
    nodeEl.dataset.key = '';
    renderNode(n);
  }
  el.style.width = '';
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

/** Write a size set with the resize handles to Org (PS_W / PS_H). */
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
  if (frameOf(n.id)) return true;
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

/**
 * Margin around a zoomed-in node on its tighter side, in screen px.
 * PS_MARGIN: pixels (40) or a percentage of the smaller window side (5%).
 */
function zoomMargin() {
  const v = (settings.PS_MARGIN ?? '').trim();
  const pc = /^(\d+(?:\.\d+)?)\s*%$/.exec(v);
  if (pc) return (Math.min(cam.W, cam.H) * Number(pc[1])) / 100;
  if (/^\d+(\.\d+)?(px)?$/.test(v)) return parseFloat(v);
  return Math.min(cam.W, cam.H) * 0.05;
}

/** Screen area a zoomed-in node fills (the window minus the margin and toolbars). */
function fitArea(topInset = 0) {
  const m = zoomMargin();
  return { w: Math.max(1, cam.W - 2 * m), h: Math.max(1, cam.H - topInset - 2 * m) };
}

/** What the camera was last sent to, so it can follow a change of the window size. */
let camTarget: string | null = null;
const OVERVIEW = '\u0000overview';

function viewForNode(id: string, topInset = 0): View {
  const xf = worldXf.get(id)!;
  const h = halfSize(id);
  const a = fitArea(topInset);
  const k = Math.min(a.w / (2 * h.w), a.h / (2 * h.h));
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
  camTarget = id;
  const v = viewForNode(id, editing?.id === id ? 110 : 56);
  animate ? cam.flyTo(v) : cam.set(v);
}

function overview(animate = true) {
  camTarget = OVERVIEW;
  animate ? cam.flyTo(overviewView()) : cam.set(overviewView());
}

// ---------------------------------------------------------------- presentation path

/**
 * The steps of the presentation: the headings in Org order, without
 * :hidden: ones and without the content of frames (shown with the frame).
 */
function presentationPath() {
  return [...nodes.values()].filter((n) => !n.tags.includes('hidden') && !frameOf(n.id)).map((n) => n.id);
}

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
  updateColorInputs();
  stepEl.textContent = step < 0 ? `– / ${path.length}` : `${step + 1} / ${path.length}`;
  const modeBtn = $('[data-action="mode"]');
  modeBtn.textContent = mode === 'edit' ? 'Edit' : 'Present';
  document.body.className = `mode-${mode}`;
  for (const k of ['links', 'cables', 'follow', 'notes'] as const) {
    $(`[data-action="${k}"]`).classList.toggle('on', opts[k]);
  }
  const current = mode === 'present' && step >= 0 ? path[step] : selected;
  const n = current ? nodes.get(current) : undefined;
  notesPanel.hidden = !opts.notes;
  if (opts.notes) {
    // a frame: its notes and those of everything inside it
    const inner = n && isFrame(n) && !frameOf(n.id)
      ? [...nodes.values()].filter((m) => m.notes && frameOf(m.id) === n.id).sort((a, b) => a.order - b.order)
      : [];
    const more = inner.map((m) => `<h4>${titleHtml(m)}</h4>${m.notes}`).join('');
    notesPanel.innerHTML = n
      ? `<h3>${titleHtml(n)}</h3>${n.notes || (more ? '' : '<p class="muted">No notes.</p>')}${more}`
      : '<p class="muted">Select a node.</p>';
    renderMath(notesPanel);
  }
  updateLOD();
}

function setMode(m: Mode) {
  mode = m;
  path = presentationPath();
  // hidden nodes inside frames are left out of the layout in the presentation
  framesDirty = true;
  layout();
  if (m === 'present') {
    if (selected && frameOf(selected)) selected = frameOf(selected);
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
    setStatus(`Error: ${(e as Error).message}`, true);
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

let lastSettingsKey = '';
function applyState(s: State) {
  // Overrides already written by Emacs are no longer needed: this is what
  // stops our own edits from bouncing back while they are in flight.
  const ack = s.acks?.[clientId] ?? 0;
  for (const [id, o] of overrides) if (o.seq <= ack) overrides.delete(id);
  for (const [id, o] of sizeOverrides) if (o.seq <= ack) sizeOverrides.delete(id);

  for (const [id, seqNo] of pendingCreates) if (seqNo <= ack) pendingCreates.delete(id);
  const pending = [...pendingCreates.keys()].map((id) => nodes.get(id)).filter(Boolean) as PNode[];
  nodes.clear();
  structure++;
  for (const n of s.nodes) nodes.set(n.id, n);
  for (const n of pending) if (!nodes.has(n.id)) nodes.set(n.id, n);
  if (editing && !nodes.has(editing.id)) {
    setStatus('The node being edited was deleted in Emacs', true);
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
  framesDirty = true;
  auto = autoPositions(s.nodes);
  path = presentationPath();
  if (step >= path.length) step = path.length - 1;
  document.title = s.title;
  const settingsKey = JSON.stringify(s.settings ?? {});
  applySettings(s);
  // A new theme (font) changes what fits into the boxes.
  const settingsChanged = settingsKey !== lastSettingsKey;
  if (settingsChanged) {
    lastSettingsKey = settingsKey;
    for (const id of els.keys()) fitFont(id);
    measured.clear();
    framesDirty = true;
  }
  layout();
  // e.g. a new PS_MARGIN: the node the camera is on fills the window anew
  if (settingsChanged && !firstState && camTarget && camTarget !== OVERVIEW && worldXf.has(camTarget)) {
    focusNode(camTarget);
  }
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
    const i = path.indexOf(frameOf(m.id) ?? m.id);
    if (i >= 0) step = i;
  }
  focusNode(m.id);
  updateChrome();
}

function connect() {
  const es = new EventSource('/api/events');
  es.onopen = () => setStatus('Connected to Emacs');
  es.onerror = () => setStatus('Disconnected from Emacs – retrying…', true);
  es.onmessage = (e) => {
    const msg = JSON.parse(e.data);
    if (msg.type === 'state') applyState(msg as State);
    else if (msg.type === 'focus') onFocus(msg as FocusMsg);
    else if (msg.type === 'arrange') arrange(false, msg.request); // M-x org-presi-arrange
    else if (msg.type === 'mode') {
      // M-x org-presi-toggle-view / org-presi-present / org-presi-edit
      const want: Mode = msg.mode === 'toggle' ? (mode === 'edit' ? 'present' : 'edit') : msg.mode;
      if (want !== mode && (want === 'edit' || want === 'present') && !isStatic) {
        // An open editor is saved first; it stays open if that fails.
        saveEdit().then(() => {
          if (!editing) setMode(want);
        });
      }
    } else if (msg.type === 'overview' && opts.follow) {
      // Emacs cursor in the file header (#+TITLE …): the whole presentation
      // (and a presentation started from here begins with the overview).
      step = -1;
      selected = null;
      overview();
      updateChrome();
    }
    else if (msg.type === 'board') {
      const b = msg as BoardMsg;
      showBoard(b.on, b.text, b.caret, b.blink);
    }
  };
}

// ---------------------------------------------------------------- board

// A second layer over the presentation: the background colour of the
// theme without the grid, with large text typed in Emacs. The canvas
// underneath is left untouched, so hiding the board continues the
// presentation exactly where it was.
const board = $('#board');
const boardText = board.querySelector('.board-text') as HTMLElement;
let boardOn = false;

function showBoard(on: boolean, text = '', caret: number | null = null, blink = 1.1) {
  boardOn = on;
  board.hidden = !on;
  if (!on) {
    boardText.textContent = '';
    return;
  }
  // org-presi-board-blink: period of one on + off cycle, 0 = steady.
  board.classList.toggle('steady', !(blink > 0));
  if (blink > 0) board.style.setProperty('--board-blink', `${blink}s`);
  // Emacs counts characters, JavaScript UTF-16 units: split by code points.
  const chars = Array.from(text);
  // The cursor shows up only once something has been typed.
  const at = caret == null || !chars.length ? -1 : clamp(caret, 0, chars.length);
  boardText.innerHTML =
    at < 0
      ? esc(text)
      : `${esc(chars.slice(0, at).join(''))}<span class="board-caret"></span>${esc(chars.slice(at).join(''))}`;
  fitBoard();
}

/** The largest font size at which the text fits on the screen. */
function fitBoard() {
  if (!boardOn) return;
  const maxH = window.innerHeight * 0.86;
  const fits = (px: number) => {
    boardText.style.fontSize = `${px}px`;
    return boardText.scrollHeight <= maxH && boardText.scrollWidth <= boardText.clientWidth + 1;
  };
  let lo = 12;
  let hi = Math.max(lo, window.innerHeight * 0.28);
  if (fits(hi)) return;
  for (let i = 0; i < 12; i++) {
    const mid = (lo + hi) / 2;
    if (fits(mid)) lo = mid;
    else hi = mid;
  }
  fits(lo);
}
window.addEventListener('resize', fitBoard);
// A new window size: frames are arranged for its shape and the node the
// camera is on (or the overview) fills the window again.
let resizeRaf = 0;
window.addEventListener('resize', () => {
  cancelAnimationFrame(resizeRaf);
  resizeRaf = requestAnimationFrame(() => {
    framesDirty = true;
    layout();
    if (camTarget === OVERVIEW) overview(false);
    else if (camTarget && worldXf.has(camTarget)) focusNode(camTarget, false);
  });
});
document.fonts?.ready.then(() => {
  measured.clear();
  relayoutFrames();
});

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
  /** Dragging the corner handle of picture/video `index` in node `id`. */
  media?: { id: string; el: HTMLElement; index: number; w0: number; h0: number; max: number };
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
  if (target.closest('#media-handle') && mediaHover && mode === 'edit') {
    const { id, el } = mediaHover;
    const body = el.closest<HTMLElement>('.body');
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
      media: {
        id,
        el,
        index: Number(el.dataset.pzMedia),
        w0: el.offsetWidth,
        h0: el.offsetHeight,
        max: body?.clientWidth || Infinity,
      },
    };
    viewport.setPointerCapture(e.pointerId);
    return;
  }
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
  if (!drag) {
    const t = e.target as Element;
    if (t.closest('#media-handle')) return;
    const m = mode === 'edit' && !editing ? t.closest<HTMLElement>('.node .body [data-pz-media]') : null;
    const id = m?.closest<HTMLElement>('.node')?.dataset.id;
    setMediaHover(m && id ? { id, el: m } : null);
    return;
  }
  if (e.pointerId !== drag.pointer) return;
  const dx = e.clientX - drag.sx;
  const dy = e.clientY - drag.sy;
  if (!drag.moved && Math.hypot(dx, dy) < 4) return;
  drag.moved = true;
  draggedSinceDown = true;
  if (drag.media) {
    // The corner follows the pointer; the aspect ratio stays.
    const { id, el, w0, h0, max } = drag.media;
    const xf = worldXf.get(id);
    if (!xf) return;
    const d = cam.screenDelta(dx, dy);
    const r = (xf.r * Math.PI) / 180;
    const lx = (d.x * Math.cos(r) + d.y * Math.sin(r)) / xf.s;
    const ly = (-d.x * Math.sin(r) + d.y * Math.cos(r)) / xf.s;
    const grow = h0 > 0 ? Math.max(lx, (ly * w0) / h0) : lx;
    const w = Math.round(Math.min(max, Math.max(24, w0 + grow)));
    el.style.width = `${w}px`;
    fitFont(id);
    setStatus(`Picture width: ${w} px`);
    viewport.classList.add('dragging');
    placeMediaHandle();
    return;
  }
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
    // A text node gets a fixed box (the current height when only the width
    // is dragged) and its font grows or shrinks to fill it, see fitFont.
    const keep = (prev ? prev.h : n.h) ?? (FIT_TYPES.has(n.type) ? h0 : null);
    const h = dir.includes('s') ? Math.max(30, h0 + 2 * ly) : keep;
    sizeOverrides.set(id, { w, h, seq: Infinity });
    setNodeSize(el, w, h);
    fitFont(id);
    setStatus(`Size: ${Math.round(w)} × ${Math.round(h ?? el.offsetHeight)}`);
    viewport.classList.add('dragging');
    if (frameOf(id) || isFrame(n)) forgetSize(id);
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
      setStatus(target ? `Release: move under “${plainTitle(nodes.get(target))}”` : 'Release: move to the top level');
    } else if (drag.reparent !== undefined) {
      drag.reparent = undefined;
      setDropTarget(null);
      setStatus('Moving without changing the parent (Shift: change parent)');
    }
    if (!e.shiftKey && frameOf(drag.nodeId)) {
      // Inside a frame the order decides the place: dropping on a sibling takes its place.
      const t = siblingAt(drag.nodeId, e.clientX, e.clientY);
      setDropTarget(t);
      setStatus(t ? `Release: put it in place of “${plainTitle(nodes.get(t))}”` : 'Inside a frame the order sets the place – drop it on a sibling (Shift: change parent)');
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
    camTarget = null;
  }
});

viewport.addEventListener('pointerup', (e) => {
  if (!drag || e.pointerId !== drag.pointer) return;
  const d = drag;
  drag = null;
  viewport.classList.remove('dragging');
  const target = dropTarget;
  setDropTarget(null);
  if (d.media) {
    const { id, el, index, w0 } = d.media;
    const w = parseFloat(el.style.width);
    if (d.moved && w && Math.round(w) !== Math.round(w0)) commitMediaSize(id, el, index, w);
    placeMediaHandle();
    return;
  }
  if (d.resize) {
    if (d.moved) {
      const keys: ('w' | 'h')[] = [];
      if (d.resize.dir.includes('e')) keys.push('w');
      if (d.resize.dir.includes('s') || sizeOverrides.get(d.resize.id)?.h != null) keys.push('h');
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
      // The moved node stays selected, and so on top where it was dropped.
      selected = d.nodeId;
      updateChrome();
      const n = nodes.get(d.nodeId);
      if (n && d.reparent !== undefined && d.reparent !== n.parent) moveNode(n.id, d.reparent);
      else if (n && frameOf(n.id)) reorder(n, target);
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
    const f = frameOf(d.nodeId);
    const i = path.indexOf(f ?? d.nodeId);
    if (f && i >= 0) {
      // A node inside a frame: a closer look; the step stays the frame.
      step = i;
      focusNode(d.nodeId);
      updateChrome();
    } else if (i >= 0) goStep(i);
  } else {
    if (opts.follow) sendOp({ op: 'goto', id: d.nodeId });
    updateChrome();
  }
});

viewport.addEventListener('pointercancel', () => {
  drag = null;
});
viewport.addEventListener('pointerleave', () => {
  if (!drag) setMediaHover(null);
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
      if (frameOf(n.id) || isFrame(n)) framesDirty = true;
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
    camTarget = null;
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
      else setStatus('Select a node first', true);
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
    case 'board':
      showBoard(!boardOn);
      break;
    case 'arrange':
      if (mode === 'edit') arrange();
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
  if (b?.dataset.action === 'colors-reset') setColors({ bg: '', fg: '' });
  else if (b) action(b.dataset.action!);
});

// ---------------------------------------------------------------- node colours

const colorInputs = [...document.querySelectorAll<HTMLInputElement>('#toolbar input[data-color]')];
const colorCtx = document.createElement('canvas').getContext('2d')!;

/** Any CSS colour as #rrggbb (what <input type="color"> accepts). */
function toHex(c: string | null | undefined, fallback: string) {
  if (!c) return fallback;
  colorCtx.fillStyle = fallback;
  colorCtx.fillStyle = c;
  const v = String(colorCtx.fillStyle);
  return /^#[0-9a-f]{6}$/i.test(v) ? v : fallback;
}

/** The colour pickers show the colours of the selected node. */
function updateColorInputs() {
  const n = selected ? nodes.get(selected) : undefined;
  const el = selected ? els.get(selected) : undefined;
  const style = el ? getComputedStyle(el) : null;
  for (const input of colorInputs) {
    input.disabled = !n;
    if (!n || document.activeElement === input) continue;
    const own = input.dataset.color === 'bg' ? n.bg : n.fg;
    const shown = own ?? (input.dataset.color === 'bg' ? style?.backgroundColor : style?.color);
    input.value = toHex(shown, input.dataset.color === 'bg' ? '#ffffff' : '#222222');
  }
}

/** Write PS_BG / PS_FG of the selected node ('' removes the colour). */
async function setColors(c: { bg?: string; fg?: string }) {
  const id = selected;
  const n = id ? nodes.get(id) : undefined;
  if (!id || !n) return setStatus('Select a node first', true);
  if (!(await sendOp({ op: 'colors', id, ...c, seq: ++seq }))) {
    const el = els.get(id);
    if (el) {
      el.dataset.key = '';
      renderNode(n);
    }
    return;
  }
  setStatus(c.bg === '' && c.fg === '' ? 'Default colours' : 'Colour saved (PS_BG / PS_FG)');
}

for (const input of colorInputs) {
  const k = input.dataset.color as 'bg' | 'fg';
  // live preview while picking; written to Org when the picker closes
  input.addEventListener('input', () => {
    const el = selected ? els.get(selected) : undefined;
    if (!el) return;
    if (k === 'bg') el.style.background = input.value;
    else {
      el.style.color = input.value;
      el.classList.add('custom-fg');
    }
  });
  input.addEventListener('change', () => setColors({ [k]: input.value }));
}

const keys: Record<string, string> = {
  ArrowRight: 'next', ' ': 'next', PageDown: 'next',
  ArrowLeft: 'prev', PageUp: 'prev',
  Home: 'overview', o: 'overview', Escape: 'overview',
  p: 'mode', l: 'links', c: 'cables', f: 'follow', n: 'notes', e: 'edit', Enter: 'edit',
  b: 'board', a: 'arrange',
};
// Capture phase: editor shortcuts must win over the editor's own keymap
// (Ctrl+Enter would otherwise insert a line break first).
window.addEventListener(
  'keydown',
  (e) => {
    if (!editing || boardOn) return;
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
  // The board hides the presentation: no key may move it unseen.
  if (boardOn) {
    if ((e.key === 'Escape' || e.key === 'b') && !e.ctrlKey && !e.metaKey && !e.altKey) {
      e.preventDefault();
      showBoard(false);
    }
    return;
  }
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

const NEW_TITLE = 'New node';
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

/** Without x / y the node goes into a frame, which places it itself. */
async function createNode(spec: { parent: string | null; after?: string; x?: number; y?: number; scale?: number }) {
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
    x: spec.x == null ? null : round(spec.x),
    y: spec.y == null ? null : round(spec.y),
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
  structure++;
  renderNode(n);
  layout();
  selected = id;
  startEdit(id, true);
  const ok = await sendOp({
    op: 'create', id, seq: mine, title: NEW_TITLE,
    parent: spec.after ? undefined : spec.parent ?? undefined,
    after: spec.after, x: n.x ?? undefined, y: n.y ?? undefined, scale: spec.scale,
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
  if (!p) return setStatus('Select a node first', true);
  if (p.ext) return setStatus(EXT_MSG, true);
  if (isFrame(p) || frameOf(p.id)) return createNode({ parent: p.id });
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
  if (!sib) return setStatus('Select a node first', true);
  if (sib.ext) return setStatus(EXT_MSG, true);
  if (frameOf(sib.id)) return createNode({ parent: sib.parent, after: sib.id });
  const l = localXf(sib);
  const w = sizes.get(sib.id)?.w ?? 360;
  const pos = freeSpot(sib.parent, l.x + (w + 80) * l.s, l.y, l.s, 'x');
  createNode({ parent: sib.parent, after: sib.id, ...pos, scale: l.s !== 1 ? l.s : undefined });
}

/** New node at a world point: top-level, or inside a frame. */
function createAt(p: { x: number; y: number }, frameId: string | null) {
  if (frameId) {
    // the frame places it (as its last child)
    createNode({ parent: frameId });
  } else {
    createNode({ parent: null, x: p.x, y: p.y, scale: niceScale(1) });
  }
}

async function deleteSelected() {
  const n = selected ? nodes.get(selected) : undefined;
  if (!n || mode !== 'edit' || editing) return;
  if (n.ext) return setStatus(EXT_MSG, true);
  const count = (id: string): number =>
    [...nodes.values()].filter((m) => m.parent === id).reduce((a, m) => a + 1 + count(m.id), 0);
  const sub = count(n.id);
  const msg = sub
    ? `Delete “${plainTitle(n)}” with its ${sub} sub-heading${sub === 1 ? '' : 's'}? (Undo in Emacs reverts it.)`
    : `Delete “${plainTitle(n)}”? (Undo in Emacs reverts it.)`;
  if (!confirm(msg)) return;
  if (await sendOp({ op: 'delete', id: n.id, base: n.title, seq: ++seq })) {
    selected = n.parent;
    setStatus(`Deleted: ${plainTitle(n)}`);
  }
}

// ---------------------------------------------------------------- links & re-parenting

async function addLink(from: string, to: string) {
  const src = nodes.get(from);
  const dst = nodes.get(to);
  if (!src || !dst) return;
  if (src.ext || dst.ext) return setStatus(EXT_MSG, true);
  const existing = src.links.includes(to);
  if (existing && !src.noedge.includes(to)) return setStatus('This link already exists');
  if (await sendOp({ op: 'link', id: from, target: to, seq: ++seq })) {
    // Media nodes keep their single link as text; Emacs stores the edge in PS_LINKS.
    const where = src.media ? 'to the PS_LINKS property' : 'to the text';
    setStatus(existing ? `The arrow to “${plainTitle(dst)}” is visible again` : `Link “${plainTitle(src)}” → “${plainTitle(dst)}” added ${where}`);
  }
}

// ---------------------------------------------------------------- automatic layout

/**
 * Lay out all nodes as a left-to-right tree: every node left of its
 * children, the children in a column right of it in Org order, each
 * subtree in its own horizontal band, so nothing overlaps. Scale and
 * rotation are kept. The content of a frame (children placed inside it)
 * moves with the frame as one block; children outside it go to its right.
 */
function arrangeTargets() {
  const kidsOf = new Map<string | null, PNode[]>();
  for (const n of nodes.values()) {
    const p = n.parent && nodes.has(n.parent) ? n.parent : null;
    if (!kidsOf.has(p)) kidsOf.set(p, []);
    kidsOf.get(p)!.push(n);
  }
  for (const list of kidsOf.values()) list.sort((a, b) => a.order - b.order);

  /** Half size of the axis-aligned box around a (possibly rotated) node. */
  const half = (id: string) => {
    const h = halfSize(id);
    const r = rad(worldXf.get(id)!.r);
    const c = Math.abs(Math.cos(r));
    const s = Math.abs(Math.sin(r));
    return { w: h.w * c + h.h * s, h: h.w * s + h.h * c };
  };

  interface Sub {
    id: string;
    /** Box of the node (with the content of a frame) relative to its centre. */
    l: number; r: number; t: number; b: number;
    kids: Sub[];
    /** Width and height of the whole subtree. */
    w: number;
    h: number;
    gapX: number;
    gapY: number;
  }

  const measure = (n: PNode): Sub => {
    const c = worldXf.get(n.id)!;
    const h0 = half(n.id);
    let l = -h0.w, r = h0.w, t = -h0.h, b = h0.h;
    let free = kidsOf.get(n.id) ?? [];
    if (n.type === 'frame') {
      // Children inside the frame (and all below them) keep their place in it.
      const inside = free.filter(insideParent);
      free = free.filter((k) => !inside.includes(k));
      for (const k of inside) {
        for (const d of descendants(k.id)) {
          const x = worldXf.get(d);
          if (!x) continue;
          const h = half(d);
          l = Math.min(l, x.x - h.w - c.x);
          r = Math.max(r, x.x + h.w - c.x);
          t = Math.min(t, x.y - h.h - c.y);
          b = Math.max(b, x.y + h.h - c.y);
        }
      }
    }
    const kids = free.map(measure);
    // Gaps grow with the size (scale) of the children.
    const ks = Math.max(0, ...free.map((k) => worldXf.get(k.id)!.s));
    const gapX = 180 * ks;
    const gapY = 50 * ks;
    const kidsH = kids.reduce((a, k) => a + k.h, 0) + gapY * Math.max(0, kids.length - 1);
    const kidsW = kids.length ? gapX + Math.max(...kids.map((k) => k.w)) : 0;
    return { id: n.id, l, r, t, b, kids, w: r - l + kidsW, h: Math.max(b - t, kidsH), gapX, gapY };
  };

  const target = new Map<string, { x: number; y: number }>();
  /** Place subtree `s` into the box with top-left corner (left, top). */
  const place = (s: Sub, left: number, top: number) => {
    // The node at the left, vertically centred on its subtree.
    target.set(s.id, { x: left - s.l, y: top + s.h / 2 - (s.t + s.b) / 2 });
    const kidsH = s.kids.reduce((a, k) => a + k.h, 0) + s.gapY * Math.max(0, s.kids.length - 1);
    let y = top + (s.h - kidsH) / 2;
    for (const k of s.kids) {
      place(k, left + (s.r - s.l) + s.gapX, y);
      y += k.h + s.gapY;
    }
  };

  // Several trees (top-level headings): in columns, chosen so that the
  // whole picture has about the shape of the screen and the overview
  // shows it as large as possible.
  const roots = (kidsOf.get(null) ?? []).map(measure);
  const gap = 260 * Math.max(1, ...roots.map((r) => worldXf.get(r.id)!.s));
  const columnsOf = (count: number) => {
    const totalH = roots.reduce((a, r) => a + r.h, 0) + gap * Math.max(0, roots.length - 1);
    const cols: Sub[][] = [[]];
    let h = 0;
    for (const r of roots) {
      // Org order is kept: a new column once this one is tall enough.
      if (cols[cols.length - 1].length && h + r.h / 2 > totalH / count && cols.length < count) {
        cols.push([]);
        h = 0;
      }
      cols[cols.length - 1].push(r);
      h += r.h + gap;
    }
    const size = (c: Sub[]) => ({
      w: Math.max(...c.map((r) => r.w)),
      h: c.reduce((a, r) => a + r.h, 0) + gap * (c.length - 1),
    });
    const W = cols.reduce((a, c) => a + size(c).w, 0) + gap * (cols.length - 1);
    const H = Math.max(...cols.map((c) => size(c).h));
    return { cols, size, W, H };
  };
  let best = columnsOf(1);
  const fit = (o: { W: number; H: number }) => Math.min(cam.W / o.W, cam.H / o.H);
  for (let c = 2; c <= roots.length; c++) {
    const o = columnsOf(c);
    if (fit(o) > fit(best)) best = o;
  }
  let x = -best.W / 2;
  for (const col of best.cols) {
    const sz = best.size(col);
    let y = -sz.h / 2;
    for (const r of col) {
      place(r, x, y);
      y += r.h + gap;
    }
    x += sz.w + gap;
  }

  // A canvas title at a fixed place (PS_TITLE_X / PS_TITLE_Y) must not be
  // covered: move the whole layout below it. A title without a fixed place
  // puts itself above the nodes anyway.
  const fixedX = Number.isFinite(num(settings.PS_TITLE_X, NaN));
  const fixedY = Number.isFinite(num(settings.PS_TITLE_Y, NaN));
  if (titleBox && (fixedX || fixedY)) {
    const dx = fixedX ? titleBox.x : 0;
    const dy = fixedY ? titleBox.y + titleBox.h + gap + best.H / 2 : 0;
    for (const p of target.values()) {
      p.x += dx;
      p.y += dy;
    }
  }

  // World centres -> local PS_X / PS_Y relative to the parent's new place.
  const local = new Map<string, { x: number; y: number }>();
  for (const [id, p] of target) {
    const n = nodes.get(id)!;
    const pt = n.parent ? target.get(n.parent) : undefined;
    const pw = n.parent ? worldXf.get(n.parent) : undefined;
    const l = pt && pw ? toLocal({ x: pt.x, y: pt.y, s: pw.s, r: pw.r }, p.x, p.y) : p;
    local.set(id, { x: Math.round(l.x), y: Math.round(l.y) });
  }
  return local;
}

let arranging = false;
/** `request`: number of an M-x org-presi-arrange request (Emacs applies it once). */
async function arrange(ask = true, request?: number) {
  if (isStatic || arranging || !nodes.size) return;
  if (editing) {
    await saveEdit();
    if (editing) return;
  }
  if (ask && !confirm('Arrange all nodes by hierarchy? This overwrites PS_X / PS_Y of every node (a single undo in Emacs reverts it).')) return;
  arranging = true;
  // Sizes must be those of the nodes seen up close: wait for images, and
  // measure without the zoom-dependent classes (a far node hides its
  // title and so looks lower than it is).
  await Promise.all([...world.querySelectorAll('img')].map((i) => i.decode().catch(() => {})));
  const classes = new Map([...els].map(([id, el]) => [id, el.className]));
  for (const el of els.values()) el.className = el.dataset.base ?? 'node';
  for (const [id, el] of els) sizes.set(id, { w: el.offsetWidth, h: el.offsetHeight });
  for (const [id, el] of els) el.className = classes.get(id)!;
  computeWorld();
  const to = arrangeTargets();
  const from = new Map([...to.keys()].map((id) => [id, localXf(nodes.get(id)!)]));
  // Animate: every node glides to its new place, edges follow.
  const t0 = performance.now();
  const dur = 700;
  await new Promise<void>((done) => {
    const frame = (now: number) => {
      const t = Math.min(1, (now - t0) / dur);
      const e = t < 0.5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2;
      for (const [id, p] of to) {
        const a = from.get(id)!;
        const o = overrides.get(id);
        overrides.set(id, { xf: { ...(o?.xf ?? {}), x: a.x + (p.x - a.x) * e, y: a.y + (p.y - a.y) * e }, seq: Infinity });
      }
      layout();
      if (t < 1) requestAnimationFrame(frame);
      else done();
    };
    requestAnimationFrame(frame);
  });
  const mine = ++seq;
  for (const id of to.keys()) overrides.get(id)!.seq = mine;
  const positions = [...to].map(([id, p]) => ({ id, x: p.x, y: p.y }));
  const ok = await sendOp({ op: 'layout', id: '*', positions, request, seq: mine });
  arranging = false;
  if (!ok) {
    for (const id of to.keys()) if (overrides.get(id)?.seq === mine) overrides.delete(id);
    layout();
    return;
  }
  setStatus(`Arranged ${to.size} nodes (undo in Emacs reverts it)`);
  overview();
}

/** The sibling of node `id` under a screen point (or the sibling a node there belongs to). */
function siblingAt(id: string, x: number, y: number) {
  const parent = nodes.get(id)?.parent;
  for (let t = nodeAt(x, y, descendants(id)); t; t = nodes.get(t)?.parent ?? null) {
    if (t === parent) return null;
    if (nodes.get(t)?.parent === parent) return t;
  }
  return null;
}

/**
 * A node inside a frame dropped on sibling `target`: it takes its place in
 * the Org order (and so in the frame). Elsewhere it goes back.
 */
async function reorder(n: PNode, target: string | null) {
  overrides.delete(n.id);
  layout();
  const t = target ? nodes.get(target) : undefined;
  if (!t || t.parent !== n.parent || t.id === n.id) return;
  if (n.ext || t.ext) return setStatus(EXT_MSG, true);
  const where = t.order < n.order ? { before: t.id } : { after: t.id };
  if (await sendOp({ op: 'move', id: n.id, parent: n.parent, base: n.title, seq: ++seq, ...where })) {
    setStatus(`“${plainTitle(n)}” moved ${'before' in where ? 'before' : 'after'} “${plainTitle(t)}”`);
  }
}

/** Move a subtree under a new parent, keeping it where it is on the canvas. */
async function moveNode(id: string, parent: string | null) {
  const n = nodes.get(id)!;
  if (n.ext || isExt(parent)) {
    setStatus(EXT_MSG, true);
    overrides.delete(id);
    layout();
    return;
  }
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
    setStatus(parent ? `“${plainTitle(n)}” moved under “${plainTitle(nodes.get(parent))}”` : `“${plainTitle(n)}” is now at the top level`);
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
  const styles: [string, string][] = [['arrow', '→ arrow'], ['dashed', '⇢ dashed'], ['curve', '⌒ curve'], ['line', '— line']];
  edgeMenu.innerHTML =
    edge.kind === 'link'
      ? `<h4>${esc(plainTitle(a))} → ${esc(plainTitle(b))}</h4>
         <button data-do="goto">Go to target</button>
         <button data-do="hide" title="The link stays in the text, the arrow is hidden (PS_NOEDGE)">Hide arrow</button>
         <button data-do="remove" class="danger" title="The link in the text becomes plain text and is removed from PS_LINKS">Remove link</button>
         <div class="label">Arrow style from “${esc(plainTitle(a))}”</div>
         <div class="row">${styles
           .map(([k, l]) => `<button data-do="style" data-style="${k}" class="${k === style ? 'on' : ''}">${l}</button>`)
           .join('')}</div>`
      : `<h4>Cable: ${esc(plainTitle(a))} → ${esc(plainTitle(b))}</h4>
         <button data-do="goto">Go to sub-heading</button>
         <button data-do="nocable" title="Adds the :nocable: tag">Hide cable</button>`;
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
          setStatus(btn.dataset.do === 'hide' ? 'Arrow hidden (PS_NOEDGE)' : 'Link removed');
        break;
      case 'style':
        await sendOp({ op: 'style', id: edge.from, style: btn.dataset.style, seq: ++seq });
        break;
      case 'nocable':
        if (await sendOp({ op: 'tag', id: edge.to, tag: 'nocable', on: true, seq: ++seq }))
          setStatus('Cable hidden (tag :nocable:)');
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
  titleEl.textContent = n.title; // edit the Org text, not the rendered HTML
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
  setStatus('Edit cancelled');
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
    setStatus(`${statusEl.textContent} – you can cancel the edit (Esc)`, true);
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
  setStatus('Saved to Emacs (buffer)');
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
  const latex = prompt(display ? 'Display formula (LaTeX)' : 'Formula (LaTeX)', '');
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
    .map((n) => `<option value="id:${esc(n.id)}">${esc(plainTitle(n))}</option>`)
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
    const title = href.startsWith('id:') ? plainTitle(nodes.get(href.slice(3))) || undefined : undefined;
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
