// The drawings of "Fix it by hand": each pair draws the same cells twice, so only the mistake differs; what is
// wrong is red. Tracks stay within x 40–160: a narrow card shows the middle of the box only.

import { glow, HUE, image, outline, seeded, track, type Cell, type Point } from './drawings.ts'

const { sky, green, yellow, red, pink, orange } = HUE
/** The same scene twice: `under` in both, then the mistake, then the fix. */
const pair = (seed: number, under: string, wrong: string, right: string): string[] => [wrong, right].map(b => image(under + b, { seed }))

// ── outlines ─────────────────────────────────────────────────────────────────────────────────────
const NEIGHBOURS: Cell[] = [{ x: 36, y: 34, rx: 14, ry: 12, seed: 6 }, { x: 166, y: 130, rx: 14, ry: 13, seed: 5 }]
const around = NEIGHBOURS.map((c, i) => glow(c) + outline(c, [green, pink][i])).join('')
const CELL: Cell = { x: 100, y: 82, rx: 40, ry: 27, seed: 4 }
export const HALF = pair(31, glow(CELL) + around, outline({ ...CELL, x: 84, rx: 21, ry: 22 }, red), outline(CELL, sky))
export const MISSED = pair(32, glow(CELL) + around, '', outline(CELL, sky))
const SPECK: Cell = { x: 104, y: 84, rx: 15, ry: 12, seed: 2 }
export const NOT_A_CELL = pair(33, glow(SPECK, 0.25) + around, outline(SPECK, red), '')

// ── tracks ───────────────────────────────────────────────────────────────────────────────────────
const N = 10, HALFWAY = N / 2
const path = (y0: number, rise: number, seed: number, wobble = 8): Point[] => {
  const r = seeded(seed)
  return Array.from({ length: N }, (_, i): Point => [44 + i * 12.2, y0 - i * rise + (r() - 0.5) * wobble])
}
const moved = (p: Point[], dx: number, dy: number): Point[] => p.map(([x, y]): Point => [x + dx, y + dy])
const at = (p: Point, now: boolean, colour?: string, size = 1) => glow({ x: p[0], y: p[1], rx: 13 * size, ry: 12 * size, seed: 3 }, now ? 0.95 : 0.2, colour)
/** A cell at every timepoint, bright where it is now. */
const ghosts = (p: Point[], colour?: string, size?: number) => p.map((q, i) => at(q, i === p.length - 1, colour, size)).join('')
const walk = (p: Point[], colour: string) => track(p, colour, { steps: true })

const WAY = path(98, 4, 11)
const first = WAY.slice(0, HALFWAY)
export const SKIPPED = pair(41, WAY.map((q, i) => (i === HALFWAY ? '' : at(q, i === N - 1))).join(''),
  walk(first, sky) + walk(WAY.slice(HALFWAY + 1), sky), walk(WAY, sky))
export const BLIP = pair(42, ghosts(WAY, undefined, 1.9), walk(WAY, sky) + walk(moved(WAY, 0, 16).slice(4, 6), red), walk(WAY, sky))
export const TWICE = pair(44, ghosts(WAY, undefined, 1.9), walk(moved(WAY, 0, -13), sky) + walk(moved(WAY, 0, 13), red), walk(WAY, sky))
export const BROKEN_OFF = pair(34, ghosts(WAY), walk(first, sky) + walk(WAY.slice(HALFWAY), orange), walk(WAY, sky))

const UPPER = path(44, -2, 7, 5), LOWER = path(104, -1.5, 9, 5)
export const SWAPPED = pair(16, ghosts(UPPER, '#2fb5a0') + ghosts(LOWER, '#d46fc0'),
  walk([...UPPER.slice(0, HALFWAY), ...LOWER.slice(HALFWAY)], yellow) + walk([...LOWER.slice(0, HALFWAY), ...UPPER.slice(HALFWAY)], sky),
  walk(UPPER, yellow) + walk(LOWER, sky))

const LEAP = WAY.map(([x, y], i): Point => (i < HALFWAY ? [x, y + 22] : [x, y - 40]))
const before = LEAP.slice(0, HALFWAY), after = LEAP.slice(HALFWAY)
export const LEAPT = pair(43, ghosts(before) + ghosts(after), walk(LEAP, red), walk(before, sky) + walk(after, orange))
