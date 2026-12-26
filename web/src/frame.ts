// Automatic layout of the content of a frame (:frame:).
//
// The whole subtree of a frame is shown at once. Its nodes are arranged
// without overlaps, in Org order (left to right, top to bottom), so that
// the frame – fitted to the screen – shows its content as large as
// possible. Nodes are never scaled against each other (the text keeps the
// same size everywhere); what changes is the arrangement and, for nodes
// without a fixed width, their width.
//
// Every list of siblings is cut recursively into consecutive parts placed
// side by side or one below the other (a guillotine layout), so both
// directions are decided at every level, e.g. "a big picture on the left,
// three short texts in a column on the right". For every part only the
// Pareto-optimal sizes are kept (no other variant is both narrower and
// lower), which keeps the search small.
//
// A node with sub-headings forms a group: the node itself above or left of
// the block of its children. A node that is itself a frame is a box that
// encloses its children below its title.
//
// Pure code without the DOM: sizes come in from the caller.

/** One possible size of a node: at CSS width `cw` it is w × h (CSS px). */
export interface Opt {
  w: number;
  h: number;
  cw: number;
}

export interface LItem {
  id: string;
  /** Scale relative to its parent (PS_SCALE). */
  s: number;
  /** Possible sizes of the node itself (unused for a box). */
  opts: Opt[];
  kids: LItem[];
  /** Set for a frame: a box enclosing its children below its title. */
  box?: {
    /** Padding of the box (CSS px). */
    pad: number;
    /** Height of the title and text of the box at CSS width w (padding included). */
    head: (w: number) => number;
    /** Minimum width of the box. */
    minW: number;
  };
}

/** Where a node goes, in units of the frame, relative to its top-left corner. */
export interface Placed {
  /** Centre of the node. */
  x: number;
  y: number;
  /** Frame units per CSS px of the node (its scale within the frame). */
  es: number;
  /** CSS width of the node. */
  cw: number;
  /** CSS height of a box (frames); null for other nodes. */
  bh: number | null;
}

export interface FrameResult {
  nodes: Map<string, Placed>;
  /** Signature of the chosen arrangement (for hysteresis). */
  sig: string;
  /** CSS size of the frame. */
  w: number;
  h: number;
}

type Plan =
  | { t: 'node'; it: LItem; o: Opt; w: number; h: number; sig: string }
  | { t: 'seq'; dir: 'row' | 'col'; a: Plan; b: Plan; g: number; w: number; h: number; sig: string }
  | { t: 'group'; side: 'top' | 'left'; head: Plan; block: Plan; g: number; w: number; h: number; sig: string }
  | { t: 'box'; it: LItem; cw: number; headH: number; block: Plan; k: number; w: number; h: number; sig: string }
  | { t: 'scaled'; s: number; p: Plan; w: number; h: number; sig: string };

/** Gap between top-level siblings of a frame (CSS px). */
export const GAP = 40;
/** Inside a group the gaps are smaller, so what belongs together stays together. */
const INNER = 0.6;
const HEAD_GAP = 0.45;
/** Variants kept per part (fewer in long lists, so the search stays fast). */
const keepFor = (n: number) => (n <= 10 ? 24 : n <= 20 ? 12 : 6);
/** A new arrangement replaces the previous one only when it is clearly better. */
const HYSTERESIS = 0.92;

/**
 * Among arrangements of the same size, reading by rows wins: a row made of
 * columns (a, b down, then c, d down) costs a point. "A picture and a
 * column of texts beside it" is still chosen when it is the smaller one.
 */
const penMemo = new WeakMap<Plan, number>();
function pen(p: Plan): number {
  let v = penMemo.get(p);
  if (v !== undefined) return v;
  const col = (q: Plan) => (q.t === 'seq' && q.dir === 'col' ? 1 : 0);
  if (p.t === 'seq') v = pen(p.a) + pen(p.b) + (p.dir === 'row' ? col(p.a) + col(p.b) : 0);
  else if (p.t === 'group') v = pen(p.head) + pen(p.block);
  else if (p.t === 'box') v = pen(p.block);
  else if (p.t === 'scaled') v = pen(p.p);
  else v = 0;
  penMemo.set(p, v);
  return v;
}

/** Pareto front (narrower or lower), thinned out evenly when it is too long. */
function prune(list: Plan[], keep = 24): Plan[] {
  list.sort((a, b) => a.w - b.w || a.h - b.h || pen(a) - pen(b));
  const front: Plan[] = [];
  for (const p of list) if (!front.length || p.h < front[front.length - 1].h - 1e-6) front.push(p);
  if (front.length <= keep) return front;
  // keep the extremes and an even spread of aspect ratios in between
  const out: Plan[] = [];
  const la = Math.log(front[0].w / front[0].h);
  const lb = Math.log(front[front.length - 1].w / front[front.length - 1].h);
  let j = 0;
  for (let i = 0; i < keep; i++) {
    const want = la + ((lb - la) * i) / (keep - 1);
    while (j < front.length - 1 && Math.log(front[j].w / front[j].h) < want) j++;
    if (out[out.length - 1] !== front[j]) out.push(front[j]);
  }
  return out;
}

const seq = (dir: 'row' | 'col', a: Plan, b: Plan, g: number): Plan => ({
  t: 'seq', dir, a, b, g,
  w: dir === 'row' ? a.w + g + b.w : Math.max(a.w, b.w),
  h: dir === 'row' ? Math.max(a.h, b.h) : a.h + g + b.h,
  sig: `${dir === 'row' ? 'R' : 'C'}(${a.sig},${b.sig})`,
});

/** All arrangements of a list of siblings (in this order) with gap g. */
function sequence(items: LItem[], g: number): Plan[] {
  const n = items.length;
  // best[i][j]: arrangements of items i..j
  const best: Plan[][][] = Array.from({ length: n }, () => new Array<Plan[]>(n));
  for (let i = 0; i < n; i++) best[i][i] = candidates(items[i]);
  for (let len = 2; len <= n; len++) {
    for (let i = 0; i + len - 1 < n; i++) {
      const j = i + len - 1;
      const all: Plan[] = [];
      for (let k = i; k < j; k++) {
        for (const a of best[i][k]) {
          for (const b of best[k + 1][j]) {
            all.push(seq('row', a, b, g), seq('col', a, b, g));
          }
        }
      }
      best[i][j] = prune(all, keepFor(n));
    }
  }
  return best[0][n - 1];
}

/** Arrangements of the block of children of a box (frame). */
function boxPlans(it: LItem, block: Plan[]): Plan[] {
  const b = it.box!;
  return block.map((bl) => {
    const cw = Math.max(b.minW, bl.w + 2 * b.pad);
    const headH = b.head(cw);
    return { t: 'box', it, cw, headH, block: bl, k: 1, w: cw, h: headH + bl.h + b.pad, sig: `B${it.id}[${bl.sig}]` } as Plan;
  });
}

/** All arrangements of a node with its subtree, in its parent's units. */
function candidates(it: LItem): Plan[] {
  let own: Plan[];
  const leaves = () =>
    prune(it.opts.map((o) => ({ t: 'node', it, o, w: o.w, h: o.h, sig: `${it.id}:${o.cw}` }) as Plan));
  if (!it.kids.length && !it.box) own = leaves();
  else if (it.box) own = prune(it.kids.length ? boxPlans(it, sequence(it.kids, GAP)) : boxPlans(it, [empty]));
  else {
    const g = GAP * INNER;
    const hg = GAP * HEAD_GAP;
    const block = sequence(it.kids, g);
    const all: Plan[] = [];
    for (const head of leaves()) {
      for (const bl of block) {
        all.push(
          { t: 'group', side: 'top', head, block: bl, g: hg, w: Math.max(head.w, bl.w), h: head.h + hg + bl.h, sig: `T(${head.sig},${bl.sig})` },
          { t: 'group', side: 'left', head, block: bl, g: hg, w: head.w + hg + bl.w, h: Math.max(head.h, bl.h), sig: `L(${head.sig},${bl.sig})` },
        );
      }
    }
    own = prune(all);
  }
  if (it.s === 1) return own;
  return own.map((p) => ({ t: 'scaled', s: it.s, p, w: p.w * it.s, h: p.h * it.s, sig: p.sig }) as Plan);
}

/** An empty block (a box without visible children). */
const empty: Plan = { t: 'node', it: { id: '', s: 1, opts: [], kids: [] }, o: { w: 0, h: 0, cw: 0 }, w: 0, h: 0, sig: '' };

/**
 * Lay out frame `frame` (its `box` must be set).
 * - `fixed`: the frame has a fixed CSS size (PS_W + PS_H); its content is
 *   scaled to fill it.
 * - otherwise the frame gets the size of its content, and the arrangement
 *   is the one that looks largest when the frame fills `screen`.
 * `prev`: signature of the previous arrangement, kept while it is nearly
 * as good as the best one, so the layout does not jump while editing.
 */
export function layoutFrame(
  frame: LItem,
  screen: { w: number; h: number },
  fixed: { w: number; h: number } | null,
  prev?: string,
): FrameResult {
  const box = frame.box!;
  let plans: Plan[];
  let score: (p: Plan) => number;
  if (fixed) {
    // The block of children is scaled into the free area of the box.
    const headH = box.head(fixed.w);
    const aw = Math.max(1, fixed.w - 2 * box.pad);
    const ah = Math.max(1, fixed.h - headH - box.pad);
    const blocks = frame.kids.length ? sequence(frame.kids, GAP) : [empty];
    plans = blocks.map((bl) => {
      const k = bl.w && bl.h ? Math.min(aw / bl.w, ah / bl.h) : 1;
      return { t: 'box', it: frame, cw: fixed.w, headH, block: bl, k, w: fixed.w, h: fixed.h, sig: `B${frame.id}[${bl.sig}]` } as Plan;
    });
    score = (p) => (p.t === 'box' ? p.k : 0);
  } else {
    plans = candidates({ ...frame, s: 1 });
    score = (p) => Math.min(screen.w / p.w, screen.h / p.h);
  }
  let best = plans[0];
  for (const p of plans) {
    const d = score(p) - score(best);
    if (d > 1e-9 || (d > -1e-9 && pen(p) < pen(best))) best = p;
  }
  const old = prev ? plans.find((p) => p.sig === prev) : undefined;
  if (old && score(old) >= score(best) * HYSTERESIS) best = old;

  const out = new Map<string, Placed>();
  place(best, 0, 0, { ox: 0, oy: 0, sc: 1 }, out);
  return { nodes: out, sig: best.sig, w: best.w, h: best.h };
}

interface Aff {
  ox: number;
  oy: number;
  sc: number;
}

/** Place plan p with its top-left corner at (x, y) in the units mapped to the frame by a. */
function place(p: Plan, x: number, y: number, a: Aff, out: Map<string, Placed>) {
  switch (p.t) {
    case 'node':
      if (!p.it.id) return;
      out.set(p.it.id, { x: a.ox + a.sc * (x + p.w / 2), y: a.oy + a.sc * (y + p.h / 2), es: a.sc, cw: p.o.cw, bh: null });
      return;
    case 'scaled':
      place(p.p, 0, 0, { ox: a.ox + a.sc * x, oy: a.oy + a.sc * y, sc: a.sc * p.s }, out);
      return;
    case 'seq':
      if (p.dir === 'row') {
        place(p.a, x, y + (p.h - p.a.h) / 2, a, out);
        place(p.b, x + p.a.w + p.g, y + (p.h - p.b.h) / 2, a, out);
      } else {
        place(p.a, x + (p.w - p.a.w) / 2, y, a, out);
        place(p.b, x + (p.w - p.b.w) / 2, y + p.a.h + p.g, a, out);
      }
      return;
    case 'group':
      // the node at the start of its block: above it left-aligned, or left of it top-aligned
      place(p.head, x, y, a, out);
      if (p.side === 'top') place(p.block, x, y + p.head.h + p.g, a, out);
      else place(p.block, x + p.head.w + p.g, y, a, out);
      return;
    case 'box': {
      out.set(p.it.id, { x: a.ox + a.sc * (x + p.w / 2), y: a.oy + a.sc * (y + p.h / 2), es: a.sc, cw: p.cw, bh: p.h });
      const pad = p.it.box!.pad;
      // the block centred in the area below the title
      const bw = p.block.w * p.k;
      const bh = p.block.h * p.k;
      const ah = p.h - p.headH - pad;
      const bx = x + (p.w - bw) / 2;
      const by = y + p.headH + Math.max(0, (ah - bh) / 2);
      place(p.block, 0, 0, { ox: a.ox + a.sc * bx, oy: a.oy + a.sc * by, sc: a.sc * p.k }, out);
      return;
    }
  }
}
