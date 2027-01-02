// What a "+ Plot…" card draws: the SUBJECT of a plot — the cell, track, image or states it measures —
// not its chart shape. The shape is the same for every plot of a kind (every "Compare groups" plot
// opens as a box plot), so the picker shows it once, on the kind's tile (PlotKindSketch.vue), and the
// cards use this to tell the plots of one kind apart.
//
// Built from a few shared SUBJECTS (cell, track, image, states, …) plus a modifier (× 2 images, ×
// frames, → card), so a new plot is usually a reuse, not a new drawing. Everything is plain shapes on
// a 96×60 box in theme classes; PlotSketch.vue only renders the list. Paths use absolute M/L/Q/C/Z
// only, so `placed` can move and scale a subject into a frame and a test can check nothing leaves
// the box.

export type SketchClass =
  | 'ink' | 'dim' | 'acc' | 'dash' | 'thick' | 'lane' | 'frame' | 'fill' | 'fill-dim' | 'fill-acc' | 'heat'

export type SketchShape =
  | { el: 'circle'; x: number; y: number; r: number; cls: string }
  | { el: 'ellipse'; x: number; y: number; rx: number; ry: number; cls: string }
  | { el: 'rect'; x: number; y: number; w: number; h: number; cls: string; op?: number }
  | { el: 'path'; d: string; cls: string }

export const SKETCH_W = 96
export const SKETCH_H = 60

export const PLOT_SKETCH_KINDS = [
  'cell', 'track', 'popImage', 'cellDistance', 'contactImages', 'spreadImages', 'popOverTime',
  'states', 'motif', 'movementPatterns', 'contacts', 'stateSignature', 'transitions', 'clusters', 'umap',
  'gate', 'image', 'tracksStar', 'trackLanes', 'trackCard', 'motifCard', 'statesCard', 'masks',
  'stateCount', 'trackCheck', 'planes', 'probability', 'curve', 'regions', 'popPositions',
  'proximityBands', 'proximityWaves', 'proximityOrder', 'proximityImages', 'edgeProfile', 'survival', 'contactEvents', 'generic',
  'filmstrip', 'figure', 'clusterStates', 'clusterTransitions', 'popTree', 'resultFiles', 'scratch',
] as const
export type PlotSketchKind = typeof PLOT_SKETCH_KINDS[number]
export const isPlotSketchKind = (v: unknown): v is PlotSketchKind =>
  typeof v === 'string' && (PLOT_SKETCH_KINDS as readonly string[]).includes(v)

// ---- primitives ----
const dot = (x: number, y: number, r: number, cls: string): SketchShape => ({ el: 'circle', x, y, r, cls })
const path = (cls: string, d: string): SketchShape => ({ el: 'path', d, cls })
const frame = (x: number, y: number, w: number, h: number): SketchShape => ({ el: 'rect', x, y, w, h, cls: 'frame' })
const group = (x: number, y: number, rx: number, ry: number): SketchShape => ({ el: 'ellipse', x, y, rx, ry, cls: 'acc dash' })
const dots = (pts: number[][], r: number, cls: string) => pts.map(([x, y]) => dot(x!, y!, r, cls))

/** An arrowhead at (x, y) pointing along (dx, dy). */
function head(x: number, y: number, dx: number, dy: number, cls: string): SketchShape {
  const a = Math.atan2(dy, dx), h = 5
  const p = (s: number) => `${(x - h * Math.cos(a + s)).toFixed(1)} ${(y - h * Math.sin(a + s)).toFixed(1)}`
  return path(cls, `M${p(-0.45)} L${x} ${y} L${p(0.45)}`)
}
const arrow = (x1: number, y1: number, x2: number, y2: number, cls = 'ink') =>
  [path(cls, `M${x1} ${y1} L${x2} ${y2}`), head(x2, y2, x2 - x1, y2 - y1, cls)]
const curvedArrow = (x1: number, y1: number, cx: number, cy: number, x2: number, y2: number, cls: string) =>
  [path(cls, `M${x1} ${y1} Q${cx} ${cy} ${x2} ${y2}`), head(x2, y2, x2 - cx, y2 - cy, cls)]

/** Move and scale shapes (a subject placed into a frame or a card). */
export function placed(shapes: SketchShape[], dx: number, dy: number, s: number): SketchShape[] {
  const X = (v: number) => +(dx + v * s).toFixed(2), Y = (v: number) => +(dy + v * s).toFixed(2)
  return shapes.map(sh => {
    switch (sh.el) {
      case 'circle': return { ...sh, x: X(sh.x), y: Y(sh.y), r: +(sh.r * s).toFixed(2) }
      case 'ellipse': return { ...sh, x: X(sh.x), y: Y(sh.y), rx: sh.rx * s, ry: sh.ry * s }
      case 'rect': return { ...sh, x: X(sh.x), y: Y(sh.y), w: sh.w * s, h: sh.h * s }
      case 'path': {
        let i = 0
        return { ...sh, d: sh.d.replace(/-?\d+(\.\d+)?/g, n => String(i++ % 2 ? Y(+n) : X(+n))) }
      }
    }
  })
}

// ---- subjects ----
const BLOB = 'M30 30 Q33 16 46 19 Q58 22 60 30 Q70 33 67 42 Q63 50 53 48 Q44 54 35 48 Q26 43 30 30 Z'
const TRACK = 'M8 50 L18 40 L24 45 L34 31 L44 36 L52 23 L64 28 L74 15 L88 11'

const cell = (): SketchShape[] => [
  ...placed([path('dim dash', BLOB)], -10, 4, 1), path('acc fill-acc', BLOB), ...arrow(46, 32, 84, 14)]

const track = (): SketchShape[] => [
  path('ink', TRACK), path('acc dash', 'M8 50 L88 11'), dot(8, 50, 2.5, 'dim fill'), dot(88, 11, 2.5, 'acc fill')]

const popImage = (): SketchShape[] => [frame(14, 6, 68, 48),
  ...dots([[28, 18], [52, 40], [66, 20], [36, 42]], 4, 'acc fill'),
  ...dots([[44, 16], [24, 32], [58, 30], [70, 42], [42, 29], [30, 46]], 4, 'fill-dim')]

const STATE_PARTS: [string, string][] = [
  ['acc', 'M6 46 L18 40 L30 42'], ['ink', 'M30 42 L38 28 L50 30'],
  ['dim', 'M50 30 L56 25 L62 31 L68 25'], ['acc', 'M68 25 L78 18 L90 12']]
const states = (): SketchShape[] => STATE_PARTS.map(([c, d]) => path(`${c} thick`, d))

const motif = (): SketchShape[] => [
  path('dim', 'M6 46 L18 40 L30 42 L38 28 L50 30 L56 25 L62 31 L68 25 L78 18 L90 12'),
  path('ink thick', 'M38 28 L50 30 L56 25 L62 31'), { el: 'rect', x: 34, y: 18, w: 32, h: 18, cls: 'acc dash' }]

const transitions = (): SketchShape[] => [
  dot(22, 32, 10, 'acc'), dot(74, 32, 10, 'ink'),
  ...curvedArrow(30, 25, 48, 12, 65, 25, 'ink'), ...curvedArrow(66, 39, 48, 52, 31, 39, 'dim'),
  path('acc', 'M15 24 C4 10 24 6 21 21'), head(21, 21, -1, 5, 'acc')]

const clusters = (): SketchShape[] => [
  ...dots([[12, 18], [20, 26], [14, 34], [24, 14]], 3, 'ink'),
  ...dots([[46, 40], [54, 48], [42, 50], [56, 36]], 3, 'dim'),
  ...dots([[76, 16], [86, 22], [80, 28]], 3, 'ink'),
  group(18, 24, 15, 16), group(49, 43, 14, 13), group(81, 22, 12, 12)]

const image = (): SketchShape[] => [frame(6, 6, 84, 48),
  ...placed([path('acc fill-acc', BLOB)], -14, -6, 0.8), ...placed([path('ink', BLOB)], 30, 8, 0.7)]

/** Two images side by side, a subject in each. */
const twoImages = (a: SketchShape[], b: SketchShape[]): SketchShape[] =>
  [frame(2, 6, 44, 48), ...a, frame(50, 6, 44, 48), ...b]

/** A stack of cards with the subject on the front one. */
const card = (inner: SketchShape[]): SketchShape[] =>
  [frame(20, 2, 70, 48), frame(15, 6, 70, 48), frame(10, 10, 70, 48), ...placed(inner, 12, 14, 0.66)]

/** Deterministic pseudo-random (a sketch must draw the same every time). */
function seeded(seed: number) {
  let s = seed
  return () => { s = (s * 16807) % 2147483647; return (s - 1) / 2147483646 }
}

function tracksStar(): SketchShape[] {
  const rnd = seeded(7), out: SketchShape[] = []
  for (let i = 0; i < 11; i++) {
    const a = (2 * Math.PI * i) / 11 + (rnd() - 0.5) * 0.4, len = 14 + rnd() * 12
    let x = 48, y = 30
    const pts = [[x, y]]
    for (let k = 0; k < 5; k++) {
      const aa = a + (rnd() - 0.5) * 1.2
      x += (len / 5) * Math.cos(aa) * 1.35; y += (len / 5) * Math.sin(aa); pts.push([x, y])
    }
    out.push(path(i % 2 ? 'acc' : 'ink', 'M' + pts.map(([px, py]) => `${px!.toFixed(1)} ${py!.toFixed(1)}`).join(' L')))
  }
  return [...out, dot(48, 30, 2, 'dim fill')]
}

/** One image of a proximity comparison: a structure, a dashed band round it, cells near it (accent)
 *  and away from it (accent `far`, else dim). `ox` = the image's left edge (2 or 50). */
const PROX_NEAR: number[][] = [[14, 28], [34, 31], [24, 20], [21, 39], [29, 39]]
const proximityImage = (ox: number, near: number, far: number[][]): SketchShape[] => [
  ...placed([path('ink fill-dim', BLOB)], ox + 7.6, 19.5, 0.3),
  { el: 'ellipse', x: ox + 22, y: 30, rx: 13, ry: 11, cls: 'dim dash' },
  ...dots(PROX_NEAR.slice(0, near).map(([x, y]) => [ox - 2 + x!, y!]), 2.2, 'acc fill'),
  ...dots(far.map(([x, y]) => [ox - 2 + x!, y!]), 2.2, 'acc fill'),
  ...dots([[7, 11], [40, 12], [8, 48], [41, 49]].filter(p => !far.some(f => f[0] === p[0])).map(([x, y]) => [ox - 2 + x!, y!]), 2.2, 'fill-dim')]
/** A short track in state colours, one segment per colour, starting at (x, y). */
const STATE_STEPS = [[8, -5], [7, 2], [7, -6]]
function stateTrack(x: number, y: number, cols: string[]): SketchShape[] {
  return cols.map((c, i) => {
    const [dx, dy] = STATE_STEPS[i % STATE_STEPS.length]!
    const d = `M${x} ${y} L${x + dx!} ${y + dy!}`
    x += dx!; y += dy!
    return path(`${c} thick`, d)
  })
}

/** Two states and the switches between them; `fwd` / `back` style each direction (thick = frequent). */
const stateGraph = (cx: number, fwd: string, back: string): SketchShape[] => [
  dot(cx - 10, 30, 5, 'acc'), dot(cx + 10, 30, 5, 'ink'),
  ...curvedArrow(cx - 7, 25, cx, 17, cx + 7, 25, fwd), ...curvedArrow(cx + 7, 35, cx, 43, cx - 7, 35, back)]

const lane = (cls: string, x1: number, x2: number, y: number) => path(`${cls} lane`, `M${x1} ${y} L${x2} ${y}`)
const MASKS: [number, number, number][] = [[26, 24, 8], [48, 38, 9], [70, 22, 8]]

const ART: Record<PlotSketchKind, () => SketchShape[]> = {
  // an image with two populations' cells in place, and a frame scrubber under it
  popPositions: () => [frame(14, 4, 68, 42),
    ...dots([[26, 14], [32, 20], [24, 24], [30, 28]], 2.6, 'acc fill'),
    ...dots([[60, 30], [66, 24], [70, 34], [62, 38]], 2.6, 'ink fill'),
    ...dots([[46, 12], [50, 36], [40, 30], [72, 12], [20, 38]], 2.6, 'fill-dim'),
    path('dim', 'M14 53 L82 53'), dot(38, 53, 2.6, 'acc fill')],
  cell,
  track,
  popImage,
  cellDistance: () => [dot(22, 36, 9, 'acc fill'), dot(76, 24, 9, 'fill-dim'),
    path('ink', 'M32 33 L66 27 M32 29 L32 37 M66 23 L66 31')],
  contactImages: () => twoImages(
    [dot(17, 30, 8, 'acc fill'), dot(32, 30, 7, 'ink'), path('acc thick', 'M24.5 23 L24.5 37')],
    [dot(62, 40, 8, 'acc fill'), dot(82, 18, 7, 'ink')]),
  spreadImages: () => twoImages(
    [...dots([[12, 18], [16, 15], [15, 21], [19, 19], [11, 23]], 2.4, 'acc fill'),
      ...dots([[34, 16], [30, 42], [12, 44], [38, 30], [24, 36]], 2.4, 'fill-dim')],
    [...dots([[58, 14], [86, 18], [70, 30], [58, 44], [86, 44]], 2.4, 'acc fill'),
      ...dots([[72, 16], [62, 30], [82, 32], [72, 46]], 2.4, 'fill-dim')]),
  popOverTime: () => [4, 35, 66].flatMap((ox, f) => [frame(ox, 8, 26, 44),
    ...[[8, 10], [20, 30], [12, 40], [22, 14], [16, 22]].map(([x, y], i) =>
      dot(ox + x!, 8 + y!, 3, i < [1, 3, 5][f]! ? 'acc fill' : 'fill-dim'))]),
  states,
  motif,
  movementPatterns: () => [group(16, 30, 13, 20), path('ink', 'M10 42 L22 18'),
    group(48, 30, 13, 20), path('ink', 'M38 38 L42 28 L46 38 L50 28 L54 38'),
    group(80, 30, 13, 20), path('ink', 'M72 46 C70 36 90 34 86 26 C82 18 72 22 76 30 C79 36 88 30 84 22 L82 14')],
  contacts: () => [dot(20, 20, 6, 'acc fill'), dot(32, 24, 6, 'ink'), dot(60, 16, 6, 'fill-dim'),
    dot(72, 40, 6, 'acc fill'), dot(62, 46, 6, 'ink'), dot(26, 46, 6, 'fill-dim'), dot(86, 20, 6, 'ink'),
    path('acc', 'M25.5 18 L25.5 26 M67 38 L67 46')],
  stateSignature: () => [path('dim', 'M6 52 L20 44 L30 46'), path('acc thick', 'M30 46 L40 34 L50 36'),
    path('dim', 'M50 36 L64 26 L76 24'), path('dim dash', 'M42 33 L60 18'),
    ...placed([path('acc fill-acc', BLOB)], 38, -8, 0.55)],
  transitions,
  clusters,
  umap: () => [path('dim', 'M4 4 L4 56 L92 56'),
    ...dots([[18, 18], [22, 14], [26, 20], [20, 24], [28, 15], [15, 22], [24, 26], [30, 21], [17, 13]], 1.8, 'acc fill'),
    ...dots([[52, 40], [58, 44], [56, 36], [62, 40], [50, 46], [60, 48], [64, 35], [55, 50], [48, 38]], 1.8, 'ink fill'),
    ...dots([[74, 14], [80, 18], [78, 10], [84, 14], [72, 20], [86, 22], [80, 24], [76, 26]], 1.8, 'dim fill')],
  gate: () => [...dots([[14, 44], [20, 40], [18, 48], [26, 46], [54, 20], [60, 26], [66, 18], [62, 22], [70, 28],
    [58, 14], [74, 20]], 2, 'dim fill'), { el: 'rect', x: 48, y: 8, w: 34, h: 26, cls: 'acc fill-acc' }],
  image,
  tracksStar,
  trackLanes: () => [lane('acc', 8, 44, 12), lane('ink', 28, 86, 24), lane('acc', 14, 40, 36),
    lane('ink', 46, 88, 36), lane('acc', 6, 64, 48)],
  trackCard: () => card(track()),
  motifCard: () => card(motif()),
  statesCard: () => card(states()),
  masks: () => [frame(6, 6, 84, 48),
    ...MASKS.map(([x, y, r]): SketchShape => ({ el: 'ellipse', x, y, rx: r, ry: r - 1, cls: 'fill-dim' })),
    ...MASKS.map(([x, y, r]): SketchShape => ({ el: 'ellipse', x, y, rx: r + 1, ry: r, cls: 'acc' }))],
  stateCount: () => [
    lane('acc', 8, 44, 14), lane('ink', 46, 86, 14),
    lane('acc', 8, 32, 30), lane('ink', 34, 60, 30), lane('dim', 62, 86, 30),
    lane('acc', 8, 26, 46), lane('ink', 28, 46, 46), lane('dim', 48, 66, 46), lane('acc', 68, 86, 46)],
  trackCheck: () => [...track(), path('acc thick', 'M58 48 L64 54 L78 40')],
  planes: () => [frame(18, 4, 60, 40), frame(12, 10, 60, 40), frame(6, 16, 60, 40)],
  probability: () => [frame(4, 10, 40, 40), ...placed(image(), 6, 12, 0.38), ...arrow(46, 30, 52, 30),
    frame(54, 10, 40, 40),
    ...Array.from({ length: 16 }, (_, k): SketchShape => {
      const r = Math.floor(k / 4), c = k % 4
      return { el: 'rect', x: 56 + c * 9, y: 12 + r * 9, w: 8.6, h: 8.6, cls: 'heat', op: 0.1 + (((r * 5 + c * 3) % 7) / 7) * 0.8 }
    })],
  curve: () => [path('dim', 'M6 6 L6 54 L90 54'), path('ink', 'M10 12 C20 40 40 46 88 48')],
  // a tissue split into two regions, each holding the two cell types in a different mix
  regions: () => [frame(6, 6, 84, 48), path('dim dash', 'M48 6 C40 22 58 38 50 54'),
    ...dots([[16, 16], [26, 26], [18, 38], [32, 44], [34, 14]], 3.2, 'acc fill'), dot(24, 48, 3.2, 'fill-dim'),
    ...dots([[62, 16], [78, 22], [66, 34], [82, 44], [70, 46]], 3.2, 'fill-dim'), dot(80, 12, 3.2, 'acc fill')],
  // proximity profile: a structure, distance bands round it, its cells crowding the first band
  proximityBands: () => [
    { el: 'ellipse', x: 48, y: 30, rx: 36, ry: 23, cls: 'dim dash' },
    { el: 'ellipse', x: 48, y: 30, rx: 20, ry: 14, cls: 'dim dash' },
    ...placed([path('ink fill-dim', BLOB)], 26.4, 14.25, 0.45),
    ...dots([[33, 26], [63, 34], [42, 18], [55, 42], [34, 36]], 2.4, 'acc fill'),
    ...dots([[7, 12], [89, 16], [10, 50], [86, 48]], 2.4, 'fill-dim')],
  // proximity waves: a region edge, the inside shaded, one population peaking inside and one outside
  proximityWaves: () => [{ el: 'rect', x: 6, y: 8, w: 42, h: 42, cls: 'fill-acc' },
    path('dim', 'M6 50 L90 50'), path('ink', 'M48 6 L48 54'),
    path('acc thick', 'M8 50 C22 50 24 16 30 16 C36 16 40 50 46 50'),
    path('ink thick', 'M50 50 C56 50 60 26 67 26 C74 26 78 50 88 50')],
  // proximity peak and order: from the edge outwards, each population's peak in turn
  proximityOrder: () => [path('ink', 'M8 8 L8 54'), ...arrow(8, 48, 90, 48, 'dim'),
    path('dim dash', 'M26 48 L26 20 M50 48 L50 28 M74 48 L74 36'),
    dot(26, 18, 4, 'acc fill'), dot(50, 26, 4, 'ink fill'), dot(74, 34, 4, 'dim fill')],
  // proximity across images: the same structure in two images, cells crowding its band in one only
  proximityImages: () => twoImages(proximityImage(2, 5, []), proximityImage(50, 1, [[7, 11], [41, 49]])),
  // measure along the edge: the edge upright, its inside shaded, a measure falling off across it
  edgeProfile: () => [{ el: 'rect', x: 6, y: 8, w: 42, h: 42, cls: 'fill-acc' },
    path('dim', 'M6 50 L90 50'), path('ink dash', 'M48 6 L48 54'),
    path('acc thick', 'M8 16 C30 16 40 20 48 30 C56 40 66 44 88 44')],
  // bout duration: two groups' shares still going, dropping in steps over time
  survival: () => [path('dim', 'M8 8 L8 50 L90 50'),
    path('acc thick', 'M8 12 L18 12 L18 24 L28 24 L28 36 L42 36 L42 45 L60 45'),
    path('ink thick', 'M8 12 L32 12 L32 19 L52 19 L52 27 L74 27 L74 33 L88 33')],
  // around a contact: a track reaching a target cell, staying, and leaving again
  contactEvents: () => [path('acc', 'M4 46 L14 38 L22 42 L32 31'), dot(4, 46, 2, 'acc fill'),
    dot(48, 22, 11, 'ink fill-dim'), dot(37, 30, 5, 'acc fill'),
    path('dim dash', 'M30 6 L30 56 M66 6 L66 56'), path('acc', 'M62 32 L72 38 L82 34 L92 44'), dot(92, 44, 2, 'acc fill')],
  // the image as a row of frames, the cell moving through them
  filmstrip: () => [3, 26, 49, 72].flatMap((fx, i) => [frame(fx, 12, 21, 32),
    ...placed([path('acc fill-acc', BLOB)], fx - 6 + i * 1.2, 16 - i * 2.5, 0.32)]),
  // a laid-out figure: an image panel beside a plot panel and a bar panel
  figure: () => [frame(4, 6, 46, 48), ...placed([path('acc fill-acc', BLOB)], -8, 3, 0.75),
    frame(54, 6, 38, 22), path('ink', 'M58 24 C64 12 72 22 78 14 C82 10 86 12 88 10'),
    frame(54, 32, 38, 22),
    ...[[60, 42], [69, 37], [78, 45]].map(([x, y], i): SketchShape =>
      ({ el: 'rect', x: x!, y: y!, w: 6, h: 50 - y!, cls: i === 1 ? 'acc fill-acc' : 'fill-dim' }))],
  // each track cluster's tracks in their states: the left cluster mostly one state, the right another
  clusterStates: () => [group(24, 30, 21, 22), group(72, 30, 21, 22),
    ...stateTrack(13, 26, ['acc', 'acc', 'ink']), ...stateTrack(13, 40, ['acc', 'ink', 'acc']),
    ...stateTrack(61, 26, ['dim', 'ink', 'dim']), ...stateTrack(61, 40, ['ink', 'dim', 'dim'])],
  // each track cluster's state switches: the left switches mostly one way, the right the other
  clusterTransitions: () => [group(24, 30, 21, 22), group(72, 30, 21, 22),
    ...stateGraph(24, 'acc thick', 'dim'), ...stateGraph(72, 'dim', 'acc thick')],
  // a population tree: a root, two children, one grandchild, each with a count bar
  popTree: () => [path('dim', 'M14 12 L14 48 M14 24 L28 24 M14 48 L28 48 M28 36 L42 36 M28 24 L28 36'),
    ...dots([[14, 12]], 3, 'ink fill'), ...dots([[28, 24], [28, 48]], 3, 'acc fill'), ...dots([[42, 36]], 3, 'acc fill'),
    ...[[54, 8, 34], [54, 20, 24], [54, 32, 10], [54, 44, 16]].map(([x, y, w], i): SketchShape =>
      ({ el: 'rect', x: x!, y: y!, w: w!, h: 7, cls: i === 0 ? 'fill-dim' : 'acc fill-acc' }))],
  // an analysis run's results: a small plot beside a table
  resultFiles: () => [frame(4, 6, 42, 48), path('ink', 'M10 44 C18 30 26 38 32 22 C36 14 40 16 42 12'),
    frame(52, 6, 40, 48), path('dim', 'M52 16 L92 16 M52 26 L92 26 M52 36 L92 36 M52 46 L92 46 M66 6 L66 54'),
    ...[[58, 21], [58, 31], [58, 41]].map(([x, y]) => dot(x!, y!, 1.6, 'acc fill'))],
  // the agent's draft: one plot in a dashed (not kept) frame
  scratch: () => [{ el: 'rect', x: 8, y: 6, w: 80, h: 48, cls: 'dim dash' }, path('dim', 'M16 46 L80 46'),
    path('ink', 'M18 42 C30 20 42 36 54 22 C62 14 70 18 78 12'), ...dots([[30, 30], [54, 22], [70, 17]], 2.2, 'acc fill')],
  // a plugin plot that names no sketch: deliberately plain, not a blank card
  generic: () => [path('dim', 'M6 6 L6 54 L90 54'), path('dim dash', 'M10 46 L86 14'),
    ...dots([[20, 40], [34, 34], [48, 30], [62, 24], [76, 20]], 2.6, 'acc fill')],
}

export const plotSketchArt = (kind: PlotSketchKind): SketchShape[] => ART[kind]()
