// The drawings of "Find the cells, then follow them": what goes wrong with outlines and tracks, before
// and after. Each pair draws the same cells twice, so only the mistake differs; a wrong outline is red.

import { glow, HUE, image, outline, seeded, track, type Cell, type Point } from './drawings.ts'

const { orange, sky, green, yellow, red, pink } = HUE
const cells = (cs: Cell[], bright = 1) => cs.map(c => glow(c, bright)).join('')
const outlines = (cs: Cell[], colours: string[]) => cs.map((c, i) => outline(c, colours[i % colours.length])).join('')
/** The same scene twice: `under` in both, then the mistake, then the remedy. */
const pair = (seed: number, under: string, wrong: string, right: string): string[] => [wrong, right].map(b => image(under + b, { seed }))

/** One outline drawn round several cells. */
function around(cs: Cell[], colour: string): string {
  const p = cs.flatMap(c => Array.from({ length: 24 }, (_, i): Point => {
    const t = i / 24 * 6.283
    return [c.x + c.rx * 1.05 * Math.cos(t), c.y + (c.ry ?? c.rx) * 1.05 * Math.sin(t)]
  })).sort((a, b) => a[0] - b[0] || a[1] - b[1])
  const half = (q: Point[]) => q.reduce<Point[]>((h, c) => {
    while (h.length > 1) {
      const [a, b] = h.slice(-2)
      if ((b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]) > 0) break
      h.pop()
    }
    return [...h, c]
  }, []).slice(0, -1)
  const hull = [...half(p), ...half([...p].reverse())]
  return `<path d="M${hull.map(q => q.map(v => v.toFixed(1))).join('L')}Z" fill="none" stroke="${colour}" stroke-width="3" stroke-linejoin="round"/>`
}

/** What the one setting to get right measures. A wide strip: only the middle of the box shows. */
const SIZED: Cell = { x: 62, y: 80, rx: 25, ry: 23, seed: 5 }
export const DIAMETER = [image(cells([SIZED, { x: 14, y: 100, rx: 21, ry: 20, seed: 3 }]) + outline(SIZED, sky) +
  `<path d="M38,80H86M38,75V85M86,75V85" fill="none" stroke="#fff" stroke-width="1.8"/><g transform="translate(98 78) scale(.4)"><text font-size="27.5" fill="#fff">Cell diameter</text></g><g transform="translate(98 91) scale(.33)"><text font-size="27.5" fill="#cfcac0">one cell across, in µm</text></g>`, { seed: 19 })]

// ── finding them ─────────────────────────────────────────────────────────────────────────────────
const TOUCHING: Cell[] = [{ x: 83, y: 84, rx: 23, ry: 21, seed: 3 }, { x: 123, y: 78, rx: 20, ry: 22, seed: 8 }]
const APART: Cell[] = [{ x: 40, y: 36, rx: 15, ry: 13, seed: 5 }, { x: 160, y: 126, rx: 16, ry: 13, seed: 6 }]
const apart = outlines(APART, [green, pink])
export const MERGED = pair(11, cells([...TOUCHING, ...APART]) + apart, around(TOUCHING, red), outlines(TOUCHING, [yellow, sky]))

const LONG: Cell = { x: 100, y: 82, rx: 46, ry: 29, seed: 4 }
const PIECES: Cell[] = [{ x: 72, y: 84, rx: 17, ry: 21, seed: 2 }, { x: 108, y: 68, rx: 20, ry: 12, seed: 9 }, { x: 117, y: 95, rx: 24, ry: 12, seed: 7 }]
const SMALL: Cell[] = [{ x: 36, y: 32, rx: 14, ry: 12, seed: 6 }, { x: 166, y: 130, rx: 14, ry: 13, seed: 5 }]
export const PIECED = pair(12, cells([LONG, ...SMALL]) + outlines(SMALL, [green, pink]), outlines(PIECES, [red]), outline(LONG, sky))

const BRIGHT: Cell[] = [{ x: 42, y: 40, rx: 18, ry: 16, seed: 3 }, { x: 150, y: 44, rx: 17, ry: 19, seed: 5 }, { x: 132, y: 122, rx: 19, ry: 16, seed: 8 }]
const DIM: Cell[] = [{ x: 97, y: 74, rx: 17, ry: 15, seed: 6 }, { x: 52, y: 114, rx: 16, ry: 18, seed: 2 }]
export const DIMMED = pair(13, cells(BRIGHT) + cells(DIM, 0.38) + outlines(BRIGHT, [sky, green, pink]), '', outlines(DIM, [yellow, orange]))

const REAL: Cell[] = [{ x: 64, y: 62, rx: 20, ry: 18, seed: 5 }, { x: 138, y: 104, rx: 19, ry: 21, seed: 8 }]
const NOISE: Cell[] = [[28, 28], [112, 34], [164, 48], [34, 116], [94, 132], [172, 140], [108, 78]].map(([x, y], i) => ({ x, y, rx: 5.5 + i % 3, seed: i + 1 }))
export const NOTHING = pair(14, cells(REAL) + cells(NOISE, 0.3) + outlines(REAL, [sky, green]), NOISE.map(c => outline(c, red, 2.4)).join(''), '')

// ── following them ───────────────────────────────────────────────────────────────────────────────
const path = (from: Point, step: Point, n: number, seed: number, wobble = 6): Point[] => {
  const r = seeded(seed)
  return Array.from({ length: n }, (_, i): Point => [from[0] + step[0] * i + (r() - 0.5) * wobble, from[1] + step[1] * i + (r() - 0.5) * wobble])
}
const at = (p: Point, seed: number, colour?: string, bright = 0.8) => glow({ x: p[0], y: p[1], rx: 13, ry: 12, seed }, bright, colour)
/** A cell at every timepoint, bright where it is now. */
const ghosts = (p: Point[], colour?: string) => p.map((q, i) => at(q, 3, colour, i === p.length - 1 ? 0.95 : 0.2)).join('')
const walk = (points: Point[], colour: string) => track(points, colour, { steps: true })

// the cell is not found in frames 4 and 8: the track stops there, or carries on over the gap
const WHOLE = path([30, 128], [12.6, -8.4], 12, 5)
const seen = [WHOLE.slice(0, 4), WHOLE.slice(5, 8), WHOLE.slice(9)]
export const BROKEN = pair(15, ghosts(WHOLE), seen.map((s, i) => walk(s, [sky, orange, pink][i])).join(''), walk(seen.flat(), sky))

// two cells side by side, each in its own channel; the wrong track steps across to the other one
const UPPER = path([30, 44], [14.8, 2.5], 10, 7, 5), LOWER = path([30, 104], [14.8, 1.5], 10, 9, 5)
export const JUMPED = pair(16, ghosts(UPPER, '#2fb5a0') + ghosts(LOWER, '#d46fc0'),
  walk([...UPPER.slice(0, 5), ...LOWER.slice(5)], yellow) + walk([...LOWER.slice(0, 5), ...UPPER.slice(5)], sky),
  walk(UPPER, yellow) + walk(LOWER, sky))

const KEPT = [path([30, 46], [12, 3], 11, 3, 9), path([32, 108], [12, 2], 11, 4, 9)]
const STUBS = ([[52, 20], [120, 26], [158, 32], [30, 86], [94, 92], [166, 98], [64, 146], [130, 138], [142, 52]] as Point[])
  .map((p, i): Point[] => [p, [p[0] + 6 + i % 3 * 2, p[1] + (i % 2 ? 7 : -6)]])
const kept = KEPT.map((p, i) => at(p[10], i + 3) + walk(p, [sky, orange][i])).join('')
export const TINY = pair(17, STUBS.map(s => glow({ x: s[1][0], y: s[1][1], rx: 6 }, 0.35)).join('') + kept,
  STUBS.map((s, i) => track(s, [pink, green, yellow, red][i % 4], { width: 3, steps: true })).join(''), '')

// each cell ends on the same spot in both; on the left the whole field has also slid 7 right, 3 down a frame
const HEADS: Point[] = [[66, 44], [122, 38], [164, 56], [74, 94], [130, 90], [70, 138], [168, 108], [128, 138]]
const own = HEADS.map((h, i): Point[] => {
  const r = seeded(i + 31), out: Point[] = [h]
  let a = i * 2.4
  for (let k = 0; k < 6; k++) { const [x, y] = out[0]; a += (r() - 0.5) * 1.6; out.unshift([x + 4.6 * Math.cos(a), y + 4.6 * Math.sin(a)]) }
  return out
})
const field = (slide: number) => own.map((p, i) => walk(p.map(([x, y], k): Point => [x - slide * 7 * (6 - k), y - slide * 3 * (6 - k)]), [sky, orange, green, pink][i % 4])).join('')
export const DRIFTED = pair(18, HEADS.map((h, i) => at(h, i + 1, undefined, 0.6)).join(''), field(1), field(0))
