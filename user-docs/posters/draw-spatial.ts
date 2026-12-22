// The drawings of the poster "Who lives next to whom?" (spatial.ts). Made-up cells, but the geometry is
// computed: a real Delaunay triangulation cut at the radius, each cell's own k nearest, everything within
// the radius, regions clustered from what is around each cell. Rules as in the app: tasks/neighbourGraphVis.ts,
// python/cecelia/utils/spatial_utils.py.

import { delaunayEdges, nearest, radiusEdges, type Edge } from '../../frontend/src/tasks/neighbourGraphVis.ts'
import { chart, dist, filled, H, HUE, image, line, outline, ring, say, scatter, seeded, W, type Cell, type Point } from './drawings.ts'

const closest = (pts: Point[], to: Point) => pts.reduce((b, p, i) => (dist(p, to) < dist(pts[b], to) ? i : b), 0)
const cell = (p: Point, i: number, rx = 4.6): Cell => ({ x: p[0], y: p[1], rx, ry: rx * 0.9, seed: i + 3 })

// ── what is a neighbour: the same cells four times, packed on the left and sparse on the right ──────

/** The radius the Delaunay links are cut at, and the one of "Everyone this close". */
const RADIUS = 31
const TISSUE = scatter(11, x => (x < 98 ? 12.5 : 23))
const KIND = (() => { const r = seeded(4); return TISSUE.map(([x]) => (r() < (x < 98 ? 0.3 : 0.7) ? HUE.orange : HUE.blue)) })()
/** The two cells whose neighbours are shown. */
const ASKED = [closest(TISSUE, [48, 80]), closest(TISSUE, [148, 80])]

function neighbours(kept: number[], links: Edge[], under = ''): string {
  const lit = new Set([...kept, ...ASKED])
  return image(under + links.map(([a, b]) => line(TISSUE[a], TISSUE[b], '#cfcac0', 0.6, 0.35)).join('') +
    ASKED.flatMap(a => links.filter(e => e.includes(a)).map(([i, j]) => line(TISSUE[i], TISSUE[j], '#fff', 1.5))).join('') +
    TISSUE.map((p, i) => filled(cell(p, i), KIND[i], lit.has(i) ? 1 : 0.3)).join('') +
    ASKED.map(i => outline(cell(TISSUE[i], i, 6.4), '#fff', 1.6)).join(''), { seed: 5 })
}
const reached = (links: Edge[]) => ASKED.flatMap(a => links.filter(e => e.includes(a)).map(([i, j]) => (i === a ? j : i)))

const doors = delaunayEdges(TISSUE).filter(([a, b]) => dist(TISSUE[a], TISSUE[b]) <= RADIUS)
export const nextDoor = neighbours(reached(doors), doors)

const K = 5
const own: Edge[] = ASKED.flatMap(a => nearest(TISSUE, a, K).map((b): Edge => [a, b]))
export const nearestFew = neighbours(own.map(e => e[1]), own)

const close = radiusEdges(TISSUE, RADIUS).filter(e => ASKED.some(a => e.includes(a)))
export const thisClose = neighbours(reached(close), close, ASKED.map(a => ring(TISSUE[a], RADIUS, '#fff', 1.2, '3 2.4', 'rgba(255,255,255,.12)')).join(''))

/** Squares of side `SIDE` on a grid of half their side: every line is the edge of one. */
const SIDE = 54
export const inSquare = (() => {
  const step = SIDE / 2, x0 = 20, y0 = 53
  const grid = [...Array.from({ length: 12 }, (_, i) => line([x0 + (i - 2) * step, 0], [x0 + (i - 2) * step, H], '#cfcac0', 0.6, 0.35)),
    ...Array.from({ length: 9 }, (_, i) => line([0, y0 + (i - 3) * step], [W, y0 + (i - 3) * step], '#cfcac0', 0.6, 0.35))]
  const squares: Point[] = [[x0, y0], [x0 + 4 * step, y0]]
  const inside = TISSUE.map(([x, y]) => squares.some(([a, b]) => x >= a && x < a + SIDE && y >= b && y < b + SIDE))
  const box = ([a, b]: Point, dash: string, fill: string) => `<rect x="${a}" y="${b}" width="${SIDE}" height="${SIDE}" fill="${fill}" stroke="#fff" stroke-width="1.3"${dash ? ` stroke-dasharray="${dash}"` : ''}/>`
  return image(grid.join('') + squares.map(s => box(s, '', 'rgba(255,255,255,.14)')).join('') +
    TISSUE.map((p, i) => filled(cell(p, i), KIND[i], inside[i] ? 1 : 0.3)).join(''), { seed: 5 })
})()

// ── from neighbours to regions: the same cells by type, then by what is around them ─────────────────

const PATCH = scatter(23, () => 12)
const MID: Point = [70, 80]
/** A round nest of blue, green around it, orange to the right, each with some strangers in it. */
const TYPE = (() => {
  const r = seeded(9)
  return PATCH.map(p => {
    const home = dist(p, MID) < 33 ? 0 : p[0] > 128 ? 2 : 1, u = r()
    return u < 0.74 ? home : u < 0.87 ? (home + 1) % 3 : (home + 2) % 3
  })
})()
/** Each cell's mix (its share of each type among itself and its neighbours), grouped by k-means. */
const REGION = (() => {
  const links = delaunayEdges(PATCH).filter(([a, b]) => dist(PATCH[a], PATCH[b]) <= 24)
  const around = PATCH.map((_, i) => links.filter(e => e.includes(i)).map(([a, b]) => (a === i ? b : a)))
  const mix = around.map(js => [0, 1, 2].map(t => js.filter(j => TYPE[j] === t).length / Math.max(1, js.length)))
  let centres = [[1, 0, 0], [0, 1, 0], [0, 0, 1]], of: number[] = []
  for (let k = 0; k < 20; k++) {
    of = mix.map(m => centres.map(c => c.reduce((s, v, t) => s + (v - m[t]) ** 2, 0)).reduce((b, d, i, a) => (d < a[b] ? i : b), 0))
    centres = centres.map((c, i) => { const mine = mix.filter((_, j) => of[j] === i); return mine.length ? c.map((_, t) => mine.reduce((s, m) => s + m[t], 0) / mine.length) : c })
  }
  return of
})()
const patch = (colour: (i: number) => string) => image(PATCH.map((p, i) => filled(cell(p, i, 5), colour(i), 0.95)).join(''), { seed: 8 })
export const byType = patch(i => [HUE.blue, HUE.green, HUE.orange][TYPE[i]])
export const byRegion = patch(i => [HUE.pink, HUE.sky, HUE.yellow][REGION[i]])

// ── who meets whom ─────────────────────────────────────────────────────────────────────────────────

/** How to read the interaction matrix: its axes are cell types drawn as cells, its colours the app's
 *  (red above chance, blue below; plots/plot.ts). No numbers: it is not a result. */
export const matrix = (() => {
  const types = [HUE.blue, HUE.green, HUE.orange], s = 36, x0 = 40, y0 = 4
  const tone = [['#b2182b', '#f4a582', '#2166ac'], ['#f4a582', '#d6604d', '#92c5de'], ['#2166ac', '#92c5de', '#b2182b']]
  const cells = tone.flatMap((row, i) => row.map((c, j) => `<rect x="${x0 + j * s}" y="${y0 + i * s}" width="${s - 2}" height="${s - 2}" fill="${c}"/>`))
  const heads = types.flatMap((c, i) => [filled({ x: x0 - 12, y: y0 + i * s + s / 2, rx: 7, seed: i + 5 }, c, 1), filled({ x: x0 + i * s + s / 2, y: y0 + 3 * s + 11, rx: 7, seed: i + 5 }, c, 1)])
  const words = ['more', 'than', 'chance'].map((t, i) => say(152, 20 + i * 14, t, '#b2182b', 'start', 600)).join('') +
    ['less', 'than', 'chance'].map((t, i) => say(152, 84 + i * 14, t, '#2166ac', 'start', 600)).join('')
  return chart(200, 132, cells.join('') + heads.join(''), words)
})()

/** Every blue cell and its nearest orange one: joined, and ringed, when that is within the distance. */
const LOOSE = scatter(31, () => 13.5)
const PAIR = (() => { const r = seeded(12); return LOOSE.map(() => { const u = r(); return u < 0.22 ? 'a' : u < 0.42 ? 'b' : '' }) })()
export const touching = (() => {
  const REACH = 16, b = LOOSE.filter((_, i) => PAIR[i] === 'b')
  const met = LOOSE.map((p, i) => { const q = PAIR[i] === 'a' ? b[closest(b, p)] : null; return q && dist(p, q) <= REACH ? q : null })
  return image(met.map((q, i) => (q ? line(LOOSE[i], q, '#fff', 2.2) : '')).join('') +
    LOOSE.map((p, i) => (PAIR[i] ? filled(cell(p, i, 5.4), PAIR[i] === 'a' ? HUE.blue : HUE.orange, 1) : outline(cell(p, i, 5), '#5f5a52', 0.9))).join('') +
    met.map((q, i) => (q ? outline(cell(LOOSE[i], i, 7.2), '#fff', 1.5) : '')).join(''), { seed: 6 })
})()

/** One type's cells, linked when within the distance; groups of five or more are a clump. */
export const clumps = (() => {
  const REACH = 20, r = seeded(33), nests: Point[] = [[58, 82], [146, 76]]
  const mine = LOOSE.map(p => r() < (nests.some((c, i) => dist(p, c) < (i ? 24 : 27)) ? 1 : 0.08))
  const ids = LOOSE.map((_, i) => i).filter(i => mine[i]), group = new Map(ids.map(i => [i, i]))
  const links = radiusEdges(LOOSE, REACH).filter(([a, b]) => mine[a] && mine[b])
  for (let changed = true; changed;) {
    changed = false
    for (const [a, b] of links) { const m = Math.min(group.get(a)!, group.get(b)!); if (group.get(a) !== m || group.get(b) !== m) { group.set(a, m); group.set(b, m); changed = true } }
  }
  const big = (i: number) => ids.filter(j => group.get(j) === group.get(i)).length >= 5
  return image(links.filter(([a]) => big(a)).map(([a, b]) => line(LOOSE[a], LOOSE[b], '#fff', 1.8, 0.9)).join('') +
    LOOSE.map((p, i) => (mine[i] ? filled(cell(p, i, 5.4), HUE.blue, big(i) ? 1 : 0.45) : outline(cell(p, i, 5), '#5f5a52', 0.9))).join('') +
    ids.filter(big).map(i => outline(cell(LOOSE[i], i, 6.6), '#fff', 1.1)).join(''), { seed: 7 })
})()

/** How to read a plot across a region's edge: inside on the left, outside on the right (the app counts
 *  the distance inside as negative). Two made-up types, no numbers. */
export const fromEdge = chart(200, 160,
  `<rect x="8" y="24" width="93" height="112" fill="${HUE.grey}" opacity=".16"/><path d="M8,24V136H194" fill="none" stroke="${HUE.line}" stroke-width="1.2"/><path d="M101,24V136" stroke="${HUE.ink}" stroke-width="1.2" stroke-dasharray="4 3"/>` +
  `<path d="M10,40C56,40 78,46 101,80S144,122 192,126" fill="none" stroke="${HUE.blue}" stroke-width="3" stroke-linecap="round"/>` +
  `<path d="M10,126C60,124 84,110 101,80S126,50 146,56S178,86 192,94" fill="none" stroke="${HUE.orange}" stroke-width="3" stroke-linecap="round"/>`,
  say(8, 14, 'share of cells', HUE.dim, 'start') + say(56, 154, 'inside') + say(101, 154, 'edge', HUE.ink, 'middle', 600) + say(150, 154, 'outside'))
