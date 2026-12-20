/** A similarity transform: translate, rotate (degrees), uniform scale. */
export interface Xf {
  x: number;
  y: number;
  s: number;
  r: number;
}

export const rad = (deg: number) => (deg * Math.PI) / 180;
export const clamp = (v: number, lo: number, hi: number) => Math.min(hi, Math.max(lo, v));

/** World transform of a child given the parent's world transform and the child's local one. */
export function compose(p: Xf, l: Xf): Xf {
  const c = Math.cos(rad(p.r));
  const s = Math.sin(rad(p.r));
  return {
    x: p.x + p.s * (l.x * c - l.y * s),
    y: p.y + p.s * (l.x * s + l.y * c),
    s: p.s * l.s,
    r: p.r + l.r,
  };
}

/** Convert a world point into the local coordinates of a parent with transform p. */
export function toLocal(p: Xf, wx: number, wy: number) {
  const dx = (wx - p.x) / p.s;
  const dy = (wy - p.y) / p.s;
  const c = Math.cos(rad(-p.r));
  const s = Math.sin(rad(-p.r));
  return { x: dx * c - dy * s, y: dx * s + dy * c };
}

/**
 * Smooth zoom & pan path (van Wijk & Nuij, "Smooth and efficient zooming
 * and panning"). Views are [centerX, centerY, visibleWidth].
 */
export function interpolateZoom(p0: number[], p1: number[]) {
  const rho = Math.SQRT2;
  const rho2 = 2;
  const rho4 = 4;
  const [ux0, uy0, w0] = p0;
  const [ux1, uy1, w1] = p1;
  const dx = ux1 - ux0;
  const dy = uy1 - uy0;
  const d2 = dx * dx + dy * dy;
  let S: number;
  let fn: (t: number) => number[];
  if (d2 < 1e-12 * w0 * w0) {
    S = Math.log(w1 / w0) / rho;
    fn = (t) => [ux0 + t * dx, uy0 + t * dy, w0 * Math.exp(rho * t * S)];
  } else {
    const d1 = Math.sqrt(d2);
    const b0 = (w1 * w1 - w0 * w0 + rho4 * d2) / (2 * w0 * rho2 * d1);
    const b1 = (w1 * w1 - w0 * w0 - rho4 * d2) / (2 * w1 * rho2 * d1);
    const r0 = Math.log(Math.sqrt(b0 * b0 + 1) - b0);
    const r1 = Math.log(Math.sqrt(b1 * b1 + 1) - b1);
    S = (r1 - r0) / rho;
    fn = (t) => {
      const s = t * S;
      const coshr0 = Math.cosh(r0);
      const u = (w0 / (rho2 * d1)) * (coshr0 * Math.tanh(rho * s + r0) - Math.sinh(r0));
      return [ux0 + u * dx, uy0 + u * dy, (w0 * coshr0) / Math.cosh(rho * s + r0)];
    };
  }
  return { fn, duration: Math.abs(S) * 1000 * rho / Math.SQRT2 };
}
