// The drawings of the poster "How do they behave?": how to read the HMM state count plot, which rises
// like the app's own (Log-likelihood by Number of states, plots/plot.ts → buildHmmElbow), and what
// separates a state from a cluster. The colours are the poster's keys (behaviour.ts).

import { glow, GROUPS, HUE, image, track, type Point } from './drawings.ts'
import { INK } from './shell.ts'

const FIT: Point[] = [[24, 122], [58, 72], [90, 46], [122, 37], [154, 32], [186, 30]]
const PICK = 2

/** Fit against the number of states: steep, then flat; the number to take is where it bends. */
export function stateCount(): string {
  const [x, y] = FIT[PICK]
  return `<svg viewBox="0 0 200 160"><path d="M10,22V136H194" fill="none" stroke="${HUE.line}" stroke-width="1.2"/>` +
    `<path d="M${x},${y + 9}V136" stroke="${INK.step}" stroke-width="1.6" stroke-dasharray="4 4"/>` +
    `<path d="M${FIT.map(p => p.join()).join('L')}" fill="none" stroke="${HUE.ink}" stroke-width="2.6" stroke-linejoin="round"/>` +
    FIT.map(([a, b], i) => `<circle cx="${a}" cy="${b}" r="${i === PICK ? 6.5 : 3.6}" fill="${i === PICK ? INK.step : HUE.ink}"/>`).join('') +
    `<text x="${x + 8}" y="${y + 38}" font-size="14" font-weight="700" fill="${INK.step}">stop here</text>` +
    `<text x="10" y="14" font-size="14" fill="${HUE.dim}">how well it fits</text><text x="102" y="154" font-size="14" text-anchor="middle" fill="${HUE.dim}">number of states</text></svg>`
}

const line = (points: Point[], colour: string): string =>
  `<path d="M${points.map(p => p.join()).join('L')}" fill="none" stroke="${colour}" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>`
const head = ([x, y]: Point, colour: string): string => `<circle cx="${x}" cy="${y}" r="7" fill="${colour}"/>`

/** The three movement states, and the three track clusters: long migrating, slow, directed. */
export const STATE_HUES = GROUPS.slice(0, 3), KIND_HUES = [GROUPS[7], GROUPS[10], GROUPS[9]]
const [slower, straight, turning] = STATE_HUES, [long, slow, directed] = KIND_HUES

/** One track that changes colour on its way, beside three tracks that each keep theirs. */
export function switchOrDiffer(): string {
  const kinds: [Point[], string][] = [
    [[[186, 22], [206, 30], [222, 20], [242, 30], [262, 22], [284, 28]], long],
    [[[188, 58], [196, 66], [204, 56], [200, 48], [212, 52]], slow],
    [[[190, 92], [238, 80], [286, 70]], directed],
  ]
  return `<svg viewBox="0 0 320 124">` +
    line([[14, 82], [22, 74], [14, 68], [26, 64]], slower) + line([[26, 64], [50, 48], [74, 34]], straight) +
    line([[74, 34], [88, 58], [106, 42]], turning) + line([[106, 42], [140, 60]], straight) + head([140, 60], straight) +
    `<path d="M164,8V116" stroke="${HUE.line}" stroke-width="1" stroke-dasharray="3 4"/>` +
    kinds.map(([p, c]) => line(p, c) + head(p[p.length - 1], c)).join('') +
    `<text x="78" y="116" font-size="13.5" text-anchor="middle" fill="${HUE.dim}">one cell switches</text>` +
    `<text x="242" y="116" font-size="13.5" text-anchor="middle" fill="${HUE.dim}">cells differ</text></svg>`
}

/** A typical cell of each state and each cluster, as the app's cell cards lay them out: a state is a
 *  stretch of a track (the rest of it grey), a cluster is the whole track. */
export function typicalCells(): string {
  const TILE = { w: 114, h: 62 }
  const tiles: { label: string; colour: string; before?: Point[]; path: Point[] }[] = [
    { label: '1 slower', colour: slower, before: [[34, 112], [62, 96], [88, 88]], path: [[88, 88], [98, 80], [92, 70], [106, 66], [112, 76], [122, 70]] },
    { label: '2 straight on', colour: straight, before: [[22, 92], [34, 106], [48, 104]], path: [[48, 104], [80, 92], [112, 78], [142, 68], [170, 56]] },
    { label: '3 fast, turning', colour: '#8fb52a', before: [[16, 66], [36, 70]], path: [[36, 70], [66, 108], [92, 54], [122, 106], [152, 60], [172, 92]] },
    { label: 'long migrating', colour: long, path: [[18, 60], [38, 74], [52, 98], [76, 104], [94, 86], [112, 64], [136, 60], [152, 78], [178, 92]] },
    { label: 'slow', colour: slow, path: [[86, 92], [96, 82], [86, 72], [100, 64], [110, 76], [102, 88], [116, 90]] },
    { label: 'directed', colour: directed, path: [[34, 108], [66, 98], [100, 82], [134, 70], [168, 52]] },
  ]
  return `<svg viewBox="0 0 358 176">` + tiles.map((t, i) => {
    const x = 2 + (i % 3) * 120, y = 2 + Math.floor(i / 3) * 90, [cx, cy] = t.path[t.path.length - 1]
    const others = [[28 + 23 * i, 40, 8], [184 - 19 * i, 122, 9]].map(([a, b, rx], k) => glow({ x: a, y: b, rx, seed: 7 * i + k }, 0.3, '#7fa8a8')).join('')
    const body = others + (t.before ? track(t.before, '#77726a', { head: false, width: 4 }) : '') + glow({ x: cx, y: cy, rx: 15, ry: 12, seed: i + 3 }, 0.75) + track(t.path, t.colour, { width: 5 })
    return image(body, { seed: i + 11, speckle: 150 }).replace('<svg ', `<svg x="${x}" y="${y}" width="${TILE.w}" height="${TILE.h}" `) +
      `<rect x="${x}" y="${y}" width="${TILE.w}" height="${TILE.h}" rx="3" fill="none" stroke="${t.colour}" stroke-width="2.4"/>` +
      `<text x="${x + TILE.w / 2}" y="${y + TILE.h + 16}" font-size="14" text-anchor="middle" fill="${HUE.ink}">${t.label}</text>`
  }).join('') + `</svg>`
}
