// The schematics' shared strokes: the Viewer's look (black ground, sensor speckle, an outline in a cell's
// own colour, a dot with its fading trail) and a plot's bare axes. A poster's own drawings are built from
// these, in user-docs/posters/draw-<id>.ts, so all of them look like the app and like each other.
//
// Pure strings in a 200 × 160 box. Made-up cells explain an idea; a plot that reads as a result is a screen.

import PALETTES from '../../frontend/src/plots/palettes.json' with { type: 'json' }

export const W = 200, H = 160
/** Okabe-Ito, the app's plot colours, by name. */
const [orange, sky, green, yellow, blue, red, pink] = PALETTES.palettes['okabe-ito']
export const HUE = { orange, sky, green, yellow, blue, red, pink, grey: '#8d887e', ink: '#2a2a2a', dim: '#5c5751', line: '#8a847c' }
/** The app's colours for populations, states and clusters, in the order it hands them out. */
export const GROUPS = PALETTES.palettes.population

/** The same numbers every build. */
export function seeded(seed: number): () => number {
  let s = seed | 0
  return () => {
    s = (s + 0x6D2B79F5) | 0
    let t = Math.imul(s ^ (s >>> 15), 1 | s)
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

const f = (v: number) => v.toFixed(1)
export type Point = [number, number]

/** A Viewer image: fills its card, so keep what matters 20 units from the edge. */
export function image(body: string, opts: { speckle?: number; seed?: number } = {}): string {
  const r = seeded(opts.seed ?? 1)
  const dots = Array.from({ length: opts.speckle ?? 220 }, () => `<rect x="${f(r() * W)}" y="${f(r() * H)}" width="1" height="1" fill="${r() < 0.5 ? '#2c6a70' : '#5a5148'}" opacity="${f(0.25 + r() * 0.5)}"/>`).join('')
  return `<svg viewBox="0 0 ${W} ${H}" preserveAspectRatio="xMidYMid slice"><rect width="${W}" height="${H}" fill="#000"/>${dots}${body}</svg>`
}

/** A closed, slightly uneven cell shape. The same `seed` gives the same shape at any size. */
function shape(x: number, y: number, rx: number, ry: number, seed: number): string {
  const r = seeded(seed), a = r() * 6.283, b = r() * 6.283, n = 14
  const p = Array.from({ length: n }, (_, i): Point => {
    const t = i / n * 6.283, q = 1 + 0.07 * Math.sin(2 * t + a) + 0.05 * Math.sin(3 * t + b)
    return [x + rx * q * Math.cos(t), y + ry * q * Math.sin(t)]
  })
  const mid = (i: number): Point => [(p[i % n][0] + p[(i + 1) % n][0]) / 2, (p[i % n][1] + p[(i + 1) % n][1]) / 2]
  return `M${mid(n - 1).map(f)}` + p.map((q, i) => `Q${q.map(f)} ${mid(i).map(f)}`).join('') + 'Z'
}

export interface Cell { x: number; y: number; rx: number; ry?: number; seed?: number }

/** A cell as the microscope sees it: bright in the middle, `glow` 0–1 bright. */
export function glow(c: Cell, bright = 1, colour = '#e8e4da'): string {
  const id = `g${colour.slice(1)}`
  return `<defs><radialGradient id="${id}"><stop offset="0" stop-color="${colour}"/><stop offset=".6" stop-color="${colour}" stop-opacity=".62"/><stop offset="1" stop-color="${colour}" stop-opacity="0"/></radialGradient></defs>` +
    `<path d="${shape(c.x, c.y, c.rx * 1.15, (c.ry ?? c.rx) * 1.15, c.seed ?? 1)}" fill="url(#${id})" opacity="${bright}"/>`
}

/** The segmentation's outline round a cell. */
export const outline = (c: Cell, colour: string, width = 3): string =>
  `<path d="${shape(c.x, c.y, c.rx, c.ry ?? c.rx, c.seed ?? 1)}" fill="none" stroke="${colour}" stroke-width="${width}" stroke-linejoin="round"/>`

/** A labelled cell, filled in its population's colour as the Viewer fills a mask. */
export const filled = (c: Cell, colour: string, opacity = 0.85): string =>
  `<path d="${shape(c.x, c.y, c.rx, c.ry ?? c.rx, c.seed ?? 1)}" fill="${colour}" fill-opacity="${opacity}" stroke="${colour}" stroke-width=".8"/>`

/** A cell and where it came from: the trail fades towards its start. `steps` marks every timepoint. */
export function track(points: Point[], colour: string, opts: { width?: number; steps?: boolean; head?: boolean } = {}): string {
  const w = opts.width ?? 3.6, n = points.length - 1, [x, y] = points[n]
  return points.slice(1).map((p, i) => `<path d="M${points[i].map(f)}L${p.map(f)}" stroke="${colour}" stroke-width="${w}" stroke-linecap="round" opacity="${f(0.45 + 0.55 * (i + 1) / n)}"/>`).join('') +
    (opts.steps ? points.map(p => `<circle cx="${f(p[0])}" cy="${f(p[1])}" r="${f(w * 0.75)}" fill="${colour}"/>`).join('') : '') +
    (opts.head === false ? '' : `<circle cx="${f(x)}" cy="${f(y)}" r="${f(w * 1.5)}" fill="${colour}"/>`)
}

/** Bare axes for a plot that explains how to read one; `body` draws between x 24–194 and y 8–136. */
export const plot = (x: string, y: string, body: string): string =>
  `<svg viewBox="0 0 ${W} ${H}"><path d="M24,8V136H194" fill="none" stroke="${HUE.line}" stroke-width="1.2"/>${body}` +
  `<text x="109" y="153" font-size="11" text-anchor="middle" fill="${HUE.dim}">${x}</text><text x="14" y="72" font-size="11" text-anchor="middle" fill="${HUE.dim}" transform="rotate(-90 14 72)">${y}</text></svg>`

export const dist = (a: Point, b: Point) => Math.hypot(a[0] - b[0], a[1] - b[1])
export const line = (a: Point, b: Point, colour = '#fff', width = 1, opacity = 1, dash = '') =>
  `<path d="M${a.map(f)}L${b.map(f)}" stroke="${colour}" stroke-width="${width}" opacity="${opacity}" stroke-linecap="round"${dash ? ` stroke-dasharray="${dash}"` : ''}/>`
export const ring = (p: Point, r: number, colour = '#fff', width = 1, dash = '', fill = 'none') =>
  `<circle cx="${f(p[0])}" cy="${f(p[1])}" r="${f(r)}" fill="${fill}" stroke="${colour}" stroke-width="${width}"${dash ? ` stroke-dasharray="${dash}"` : ''}/>`

/** A drawing with words, in units a quarter the size: the shell reads a word's own size, so it is set large. */
const Z = 4
export const say = (x: number, y: number, t: string, colour: string = HUE.dim, anchor = 'middle', weight = 400, size = 12) =>
  `<text x="${x * Z}" y="${y * Z}" font-size="${size * Z}" font-weight="${weight}" text-anchor="${anchor}" fill="${colour}">${t}</text>`
export const chart = (w: number, h: number, body: string, words: string) => `<svg viewBox="0 0 ${w * Z} ${h * Z}"><g transform="scale(${Z})">${body}</g>${words}</svg>`

/** Cells scattered at random, none closer to another than `gap` at its place. */
export function scatter(seed: number, gap: (x: number, y: number) => number, tries = 9000): Point[] {
  const r = seeded(seed), out: Point[] = []
  for (let i = 0; i < tries; i++) {
    const p: Point = [r() * (W + 12) - 6, r() * (H + 12) - 6], g = gap(...p)
    if (out.every(q => dist(p, q) >= Math.min(g, gap(...q)))) out.push(p)
  }
  return out
}
