import { clamp, interpolateZoom, rad } from './geometry';

export interface View {
  x: number;
  y: number;
  k: number;
  r: number;
}

/**
 * The camera looks at world point (x, y) placed at the viewport centre,
 * with zoom k and rotation r (degrees).
 */
export class Camera implements View {
  x = 0;
  y = 0;
  k = 1;
  r = 0;
  private anim = 0;

  constructor(
    private viewport: HTMLElement,
    private world: HTMLElement,
    private onChange: () => void,
  ) {
    window.addEventListener('resize', () => this.apply());
  }

  get W() {
    return this.viewport.clientWidth;
  }
  get H() {
    return this.viewport.clientHeight;
  }
  get animating() {
    return this.anim !== 0;
  }

  apply() {
    this.world.style.transform =
      `translate(${this.W / 2}px, ${this.H / 2}px) scale(${this.k}) ` +
      `rotate(${-this.r}deg) translate(${-this.x}px, ${-this.y}px)`;
    this.onChange();
  }

  screenToWorld(sx: number, sy: number) {
    const rect = this.viewport.getBoundingClientRect();
    const dx = (sx - rect.left - this.W / 2) / this.k;
    const dy = (sy - rect.top - this.H / 2) / this.k;
    const c = Math.cos(rad(this.r));
    const s = Math.sin(rad(this.r));
    return { x: this.x + dx * c - dy * s, y: this.y + dx * s + dy * c };
  }

  /** World point -> viewport pixel coordinates. */
  worldToScreen(wx: number, wy: number) {
    const dx = wx - this.x;
    const dy = wy - this.y;
    const c = Math.cos(rad(-this.r));
    const s = Math.sin(rad(-this.r));
    return { x: this.W / 2 + this.k * (dx * c - dy * s), y: this.H / 2 + this.k * (dx * s + dy * c) };
  }

  /** Vector in screen pixels -> vector in world units. */
  screenDelta(dsx: number, dsy: number) {
    const c = Math.cos(rad(this.r));
    const s = Math.sin(rad(this.r));
    const dx = dsx / this.k;
    const dy = dsy / this.k;
    return { x: dx * c - dy * s, y: dx * s + dy * c };
  }

  panBy(dsx: number, dsy: number) {
    this.stop();
    const d = this.screenDelta(dsx, dsy);
    this.x -= d.x;
    this.y -= d.y;
    this.apply();
  }

  zoomAt(sx: number, sy: number, factor: number) {
    this.stop();
    const p = this.screenToWorld(sx, sy);
    const k2 = clamp(this.k * factor, 1e-4, 1e4);
    const f = this.k / k2;
    this.x = p.x - (p.x - this.x) * f;
    this.y = p.y - (p.y - this.y) * f;
    this.k = k2;
    this.apply();
  }

  set(v: View) {
    this.stop();
    Object.assign(this, { x: v.x, y: v.y, k: v.k, r: v.r });
    this.apply();
  }

  stop() {
    if (this.anim) cancelAnimationFrame(this.anim);
    this.anim = 0;
  }

  /** Prezi-like flight: zoom out, travel, zoom in. */
  flyTo(t: View) {
    this.stop();
    const W = this.W;
    const path = interpolateZoom([this.x, this.y, W / this.k], [t.x, t.y, W / t.k]);
    const duration = clamp(path.duration * 1.1, 600, 2200);
    const r0 = this.r;
    const dr = ((((t.r - r0) % 360) + 540) % 360) - 180;
    const start = performance.now();
    const tick = (now: number) => {
      const u = Math.min(1, (now - start) / duration);
      const e = u < 0.5 ? 2 * u * u : 1 - Math.pow(-2 * u + 2, 2) / 2;
      const [x, y, w] = path.fn(e);
      this.x = x;
      this.y = y;
      this.k = W / w;
      this.r = r0 + dr * e;
      this.anim = u < 1 ? requestAnimationFrame(tick) : 0;
      this.apply();
    };
    this.anim = requestAnimationFrame(tick);
  }
}
