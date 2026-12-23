// The drawings of the poster "Which cells are these?" (gating.ts). Made-up tissues, a different one a
// card: every cell has a place and two marker values, so a gate drawn on the plot lights up exactly the
// cells it holds on the image. Rules as in the app (docs/POPULATION.md): a slice's ends run on to infinity, a quadrant makes four
// populations, a cut that follows the dip is found again on every image between the same two values.

import { pointInPoly } from '../../frontend/src/utils/drawGeometry.ts'
import { chart, dist, filled, glow, HUE, image, line, outline, ring, say, scatter, seeded, type Cell, type Point } from './drawings.ts'

const { blue, orange, green, sky, pink, yellow } = HUE
const OFF = '#c4beb4', DIM = '#4d4840'

/** 0 neither marker, 1 the first, 2 the second, 3 both. */
interface Made { at: Point; kind: number; m: Point }
/** Values on the plots' axes: x 24–194 to the right, y 8–186 down (so a high second marker is a low y). */
const LOW: Point = [62, 146], HIGH: Point = [146, 58]

/** A tissue: `kindAt` says what grows where (`u` is chance, 0–1), `gap` how far apart its cells are. */
function tissue(seed: number, gap: number, kindAt: (at: Point, u: number) => number): Made[] {
  const r = seeded(seed + 50), g = () => (r() + r() + r() + r() - 2) * 1.5
  return scatter(seed, () => gap).map(at => {
    const kind = kindAt(at, r())
    return { at, kind, m: [(kind & 1 ? HIGH[0] : LOW[0]) + g() * 13, (kind & 2 ? HIGH[1] : LOW[1]) + g() * 13] }
  })
}
const cell = (p: Point, i: number, rx = 5.5): Cell => ({ x: p[0], y: p[1], rx, ry: rx * 0.9, seed: i + 3 })
const onImage = (cells: Made[], colour: (c: Made, i: number) => string | null, rx = 5.5): string =>
  image(cells.map((c, i) => { const k = colour(c, i); return filled(cell(c.at, i, rx), k ?? DIM, k ? 1 : 0.55) }).join(''), { seed: 5 })

const PLOT = { w: 200, h: 222 }
const word = (x: number, y: number, t: string, colour: string = HUE.dim, weight = 400, anchor = 'middle') => say(x, y, t, colour, anchor, weight, 18)
const axes = (body: string, x: string, y: string, words = ''): string =>
  chart(PLOT.w, PLOT.h, `<path d="M24,8V190H196" fill="none" stroke="${HUE.line}" stroke-width="1.4"/>${body}`,
    word(110, 212, x) + (y && `<g transform="rotate(-90 52 396)">${word(13, 101, y)}</g>`) + words)
const dots = (cells: Made[], colour: (c: Made, i: number) => string | null, at: (c: Made) => Point = c => c.m, r = 2.7): string =>
  [false, true].flatMap(lit => cells.map((c, i) => { const k = colour(c, i), [x, y] = at(c); return !!k === lit ? `<circle cx="${x.toFixed(1)}" cy="${y.toFixed(1)}" r="${r}" fill="${k ?? OFF}"/>` : '' })).join('')
const gate = (points: Point[]): string => `<path d="M${points.map(p => p.join()).join('L')}Z" fill="none" stroke="${HUE.ink}" stroke-width="2.6" stroke-linejoin="round"/>`
const cut = (a: Point, b: Point): string => line(a, b, HUE.ink, 2.6)
/** A gate on the plot, and its cells on the image. */
const pair = (cells: Made[], colour: (c: Made) => string | null, shape: string, words = ''): string[] =>
  [axes(dots(cells, colour) + shape, 'marker A', 'marker B', words), onImage(cells, colour)]

/** One round nest of first-marker cells. */
const NEST = tissue(3, 13.2, (at, u) => (dist(at, [98, 84]) < 34 ? (u < 0.9 ? 1 : 0) : u < 0.3 ? 2 : u < 0.36 ? 3 : 0))

const ROUND: Point[] = [[112, 116], [150, 106], [186, 120], [188, 166], [150, 182], [112, 170]]
export const round = pair(NEST, c => (pointInPoly(c.m, ROUND) ? blue : null), gate(ROUND))

const X = 104, Y = 102
/** Two layers side by side, both markers where they meet. */
const LAYERS = tissue(21, 13.6, ([x, y], u) => {
  const edge = 100 + 12 * Math.sin(y / 22) - x
  return Math.abs(edge) < 11 ? (u < 0.75 ? 3 : 0) : edge > 0 ? (u < 0.62 ? 2 : 0) : u < 0.62 ? 1 : 0
})
export const four = pair(LAYERS, ({ m: [x, y] }) => (y < Y ? (x > X ? green : orange) : x > X ? blue : null), cut([X, 10], [X, 188]) + cut([26, Y], [194, Y]))

/** Marker B's light also shows in A: the clouds lie along a slope. An upright line takes some of each, a
 *  slanted one parts them. The colours are the two true groups. */
export const slice = (() => {
  const r = seeded(900)
  const cells = Array.from({ length: 150 }, (_, i): Made => {
    const on = i % 5 < 2, along = r(), off = (r() + r() - 1) * 15
    return { at: [0, 0], kind: on ? 1 : 0, m: [44 + along * 112 + (on ? 28 : -8) + off * 0.5, 158 - along * 112 + (on ? 20 : -14) + off] }
  })
  const both = dots(cells, c => (c.kind ? blue : orange))
  return [axes(both + cut([X, 10], [X, 188]), 'marker A', 'marker B'), axes(both + cut([42, 188], [194, 29]), 'marker A', 'marker B')]
})()

// ── one marker: a histogram ────────────────────────────────────────────────────────────────────────

const BIN = 7
const bars = (values: number[], cutAt: number): string => {
  const n = Array.from({ length: 24 }, (_, i) => values.filter(v => v >= 26 + i * BIN && v < 26 + (i + 1) * BIN).length), top = Math.max(...n)
  return n.map((k, i) => (k ? `<rect x="${26 + i * BIN}" y="${(188 - k / top * 160).toFixed(1)}" width="${BIN - 0.8}" height="${(k / top * 160).toFixed(1)}" fill="${26 + (i + 0.5) * BIN > cutAt ? blue : OFF}"/>` : '')).join('')
}
/** The marker as the microscope sees it: bright cells and dim ones, those above the cut outlined. */
const SIGNAL = tissue(37, 17.5, ([x, y], u) => (Math.abs(y - 80 - 26 * Math.sin(x / 24)) < 19 ? (u < 0.8 ? 1 : 0) : u < 0.1 ? 1 : 0))
export const histogram = [axes(bars(SIGNAL.map(c => c.m[0]), X) + cut([X, 10], [X, 188]), 'marker A', 'cells'),
  image(SIGNAL.map((c, i) => glow(cell(c.at, i, 7.4), 0.12 + 0.88 * Math.max(0, (c.m[0] - 40) / 130), '#7fc4ff') + (c.m[0] > X ? outline(cell(c.at, i, 8), '#fff', 1.4) : '')).join(''), { seed: 9 })]

/** The deepest dip between two values, by how far it lies under the lower of the peaks beside it: where
 *  the cut lands on an image. */
const dip = (values: number[], lo: number, hi: number): number => {
  const near = Array.from({ length: 200 }, (_, x) => values.reduce((s, v) => s + Math.exp(-(((v - x) / 9) ** 2)), 0))
  const depth = (x: number) => Math.min(Math.max(...near.slice(0, x)), Math.max(...near.slice(x + 1))) - near[x]
  return Array.from({ length: hi - lo + 1 }, (_, i) => lo + i).reduce((b, x) => (depth(x) > depth(b) ? x : b), lo)
}
const WINDOW: Point = [66, 158]
const follows = (values: number[], name: string): string => {
  const c = dip(values, ...WINDOW)
  return axes(`<rect x="${WINDOW[0]}" y="10" width="${WINDOW[1] - WINDOW[0]}" height="178" fill="#dcea9a" opacity=".6"/>` + bars(values, c) + cut([c, 10], [c, 188]), name, 'cells')
}
const A = NEST.map(c => c.m[0])
export const dipFollowed = [follows(A.map(v => 26 + (v - 26) * 0.76), 'dim image'), follows(A.map(v => 48 + (v - 26) * 0.94), 'bright image')]

// ── gates in gates, from the image, on every image ─────────────────────────────────────────────────

const FIRST: Point[] = [[30, 14], [190, 14], [190, Y - 4], [30, Y - 4]], THEN: Point[] = [[110, 14], [190, 14], [190, Y - 4], [110, Y - 4]]
const kept = LAYERS.filter(c => pointInPoly(c.m, FIRST))
export const nested = [axes(dots(LAYERS, c => (pointInPoly(c.m, FIRST) ? orange : null)) + gate(FIRST), 'marker A', 'marker B'),
  axes(dots(kept, c => (pointInPoly(c.m, THEN) ? green : orange)) + gate(THEN), 'marker A', 'marker B')]

/** Close up: large cells, a box round a few that sit together. */
const CLOSE = tissue(44, 27, ([x, y], u) => (x > 78 && y > 56 && x < 146 && y < 122 ? (u < 0.85 ? 1 : 0) : u < 0.35 ? 2 : u < 0.45 ? 3 : 0))
const BOX = { x: 74, y: 52, w: 54, h: 58 }
const picked = ({ at: [x, y] }: Made) => x > BOX.x && x < BOX.x + BOX.w && y > BOX.y && y < BOX.y + BOX.h
export const fromImage = [
  image(CLOSE.map((c, i) => glow(cell(c.at, i, 12), picked(c) ? 0.95 : 0.4) + outline(cell(c.at, i, 11.5), picked(c) ? sky : '#6a645b', picked(c) ? 2.6 : 1.2)).join('') +
    `<rect x="${BOX.x}" y="${BOX.y}" width="${BOX.w}" height="${BOX.h}" fill="none" stroke="#fff" stroke-width="1.8" stroke-dasharray="5 3"/>`, { seed: 12 }),
  axes(dots(CLOSE, c => (picked(c) ? sky : null), c => c.m, 4), 'marker A', 'marker B')]

/** The same type in three images: along a vessel, in two nests, scattered. */
const seen: ((at: Point) => boolean)[] = [([x, y]) => Math.abs(x - 100 - 16 * Math.sin(y / 26)) < 12, at => dist(at, [88, 42]) < 25 || dist(at, [112, 120]) < 28, () => false]
export const everyImage = seen.map((here, i) => onImage(tissue(8 + i * 6, 13.2, (at, u) => (here(at) ? (u < 0.9 ? 1 : 0) : u < (i === 2 ? 0.2 : 0.04) ? 1 : 0)), c => (pointInPoly(c.m, ROUND) ? blue : null)))

// ── clusters ───────────────────────────────────────────────────────────────────────────────────────

/** A lined edge, a follicle under it, two kinds between them. */
const GUT = tissue(52, 12.4, (at, u) => (at[1] < 40 + 9 * Math.sin(at[0] / 13) ? 0 : dist(at, [98, 108]) < 34 ? (u < 0.92 ? 1 : 2) : u < 0.68 ? 2 : 3))
const HOME: Point[] = [[66, 146], [150, 140], [70, 54], [154, 58]], TONE = [sky, blue, orange, green]
const onMap = (() => {
  const r = seeded(77), g = () => (r() + r() + r() - 1.5) * 1.3
  const at = new Map(GUT.map(c => [c, [HOME[c.kind][0] + g() * 20, HOME[c.kind][1] + g() * 22] as Point]))
  return (c: Made) => at.get(c)!
})()
/** Each group's number, on a white disc so the dots do not run through it. */
const discs = HOME.map((p, i) => ring(p, 15, TONE[i], 2.6, '', '#fff')).join('')
const numbers = HOME.map(([x, y], i) => say(x, y + 8.5, String(i), HUE.ink, 'middle', 700, 24)).join('')
export const groups = [axes(dots(GUT, c => TONE[c.kind], onMap, 3) + discs, 'UMAP 1', 'UMAP 2', numbers), onImage(GUT, c => TONE[c.kind])]

/** One group on its own: three parts the whole map did not show. */
const PART: Point[] = [[66, 62], [150, 74], [98, 150]], PARTS = [orange, pink, yellow]
export const further = (() => {
  const r = seeded(91), g = () => (r() + r() + r() - 1.5) * 1.3, two = GUT.filter(c => c.kind === 2)
  const at = new Map(two.map((c, i) => [c, [PART[i % 3][0] + g() * 17, PART[i % 3][1] + g() * 17] as Point]))
  return [axes(dots(GUT, c => (c.kind === 2 ? orange : null), onMap, 3) + `<circle cx="${HOME[2][0]}" cy="${HOME[2][1]}" r="42" fill="none" stroke="${HUE.ink}" stroke-width="2.6"/>`, 'UMAP 1', 'UMAP 2'),
    axes(dots(two, c => PARTS[two.indexOf(c) % 3], c => at.get(c)!, 4), 'its own UMAP', '')]
})()

/** Two images' histograms, each scaled to its own peak (the plot's "% of mode"), under one cut. */
export const compared = ((): string[] => {
  const smooth = (values: number[]): Point[] => {
    const y = Array.from({ length: 84 }, (_, i) => values.reduce((s, v) => s + Math.exp(-(((v - (26 + i * 2)) / 8) ** 2)), 0)), top = Math.max(...y)
    return y.map((v, i) => [26 + i * 2, 188 - v / top * 158])
  }
  const curve = (v: number[], colour: string) => `<path d="M${smooth(v).map(p => p.map(q => q.toFixed(1)).join()).join('L')}" fill="none" stroke="${colour}" stroke-width="3.4" stroke-linejoin="round"/>`
  const one = (v: number[], colour: string, name: string) => axes(curve(A, HUE.grey) + curve(v, colour) + cut([X, 10], [X, 188]), 'marker A', '% of peak', word(192, 28, name, colour, 700, 'end'))
  const b = tissue(8, 13.2, (_, u) => (u < 0.28 ? 1 : 0)).map(c => c.m[0])
  return [one(b, blue, 'holds'), one(A.map(v => 46 + (v - 26) * 0.98), HUE.red, 'moved')]
})()
