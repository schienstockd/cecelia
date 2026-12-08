/**
 * Where the Tile button puts each panel: how many columns, and the box each panel gets.
 *
 * TWO modes, because a canvas's panels either take the size they are given or insist on their own
 * shape:
 *
 *  • `fill`   — a near-square grid whose cells divide the workspace exactly, so free-form panels
 *               (summary, cluster, flow) cover it edge to edge. The historic behaviour.
 *  • `square` — for canvases whose panels snap themselves to 1:1 (`CanvasPanel :square` — both
 *               gating pages). There a cell wider than it is tall is a TRAP: the panel adopts the
 *               cell's width, then squares itself to width + chrome, and so overflows the row it was
 *               placed in. Three plots in a 1600x800 workspace tiled 2x2 (cell 788x388) came out
 *               ~878 tall — 2.3x their row, which is the "tile makes the plots super tall" report.
 *               So pick the column count that yields the largest SQUARE cell rather than assuming
 *               ceil(sqrt(n)): the same three plots go 3 across at side 522.
 *
 * `fitSquare` is the other half — the panel's own last word, once it can measure its chrome.
 *
 * NEITHER mode crams. When the cell would fall below the readable floor, the grid keeps the floor and
 * takes the columns from the WIDTH alone, so the extra rows flow DOWNWARD and the workspace grows to
 * hold them (`useCanvasWorkspace`) — 12 plots become 5 across x 3 down at 260px and you scroll,
 * rather than 6 across at 257 spilling out of the workspace on both axes. The box handed in is always
 * the VIEWPORT, never the grown workspace, which is what makes Tile idempotent: tiling twice cannot
 * give two different layouts.
 *
 * Distinct from `plots/facetGrid.ts` on purpose. That answers the same shape question for facets
 * INSIDE one plot, where there is no box to fit and the answer is always ceil(sqrt(n)); this one is
 * aspect-aware because a workspace has a shape. Don't inline a third copy of either.
 */

export interface TileGrid {
  cols: number
  rows: number
  /** the cell each panel is given — a BOX to fit into, not necessarily the size it will adopt */
  w: number
  h: number
  gap: number
  /** what the whole grid occupies — the workspace has to be at least this tall (it may exceed the
   *  viewport, which is the point: rows flow down instead of shrinking below the floor) */
  gridW: number
  gridH: number
}

/** Smallest cell worth tiling into. Match `CanvasPanel`'s own `min-width` / `min-height` (see
 *  frontend/src/components/canvas/CanvasPanel.vue → `.panel`): the panel refuses to be smaller anyway,
 *  so handing out a cell below its floor means the panel expands past its allotted row and eats the
 *  next one (the "plots overlap vertically" report). Keep these two in sync. */
export const MIN_TILE_W = 340
export const MIN_TILE_H = 320
/** Gap between tiled cells (px) — the default for `tileGrid` and `fixedGrid`. */
export const TILE_GAP = 8

const cellW = (W: number, cols: number, gap: number) => (W - gap * (cols + 1)) / cols
const cellH = (H: number, rows: number, gap: number) => (H - gap * (rows + 1)) / rows

/**
 * The grid for `n` panels in a `W x H` workspace.
 *
 * `square` mode searches the column counts (1..n) for the one whose cell has the largest side — the
 * standard fit-N-squares-in-a-rectangle answer, so a wide workspace lays them out in a row and a
 * tall one in a column instead of forcing both into ceil(sqrt(n)).
 */
/**
 * The standard fit-N-squares-in-a-rectangle search: try every column count 1..n and keep the one whose
 * square side is largest. `side(cols, rows)` is the caller's geometry (its gaps, padding, chrome) — the
 * ONE loop shared by Tile's square mode and the board's gate montage (`plots/montage.ts → fitGridCols`).
 * Strict `>` keeps the fewer columns on a tie, so a count that only adds empty columns never wins.
 */
export function largestSquareCols(
  n: number, side: (cols: number, rows: number) => number,
): { cols: number; rows: number; side: number } {
  let best = { cols: 1, rows: Math.max(1, n), side: -Infinity }
  for (let cols = 1; cols <= Math.max(1, n); cols++) {
    const rows = Math.ceil(n / cols)
    const s = side(cols, rows)
    if (s > best.side) best = { cols, rows, side: s }
  }
  return best
}

/** How many cells of width `w` fit across `W` — the column count once the floor is in charge. */
const colsAcross = (W: number, w: number, gap: number) =>
  Math.max(1, Math.floor((W - gap) / (w + gap)))

const finish = (cols: number, rows: number, w: number, h: number, gap: number): TileGrid =>
  ({ cols, rows, w, h, gap, gridW: gap + cols * (w + gap), gridH: gap + rows * (h + gap) })

export function tileGrid(
  n: number, W: number, H: number,
  // `cols`: pin the column count instead of picking it from the workspace. Escape hatch for the
  // narrow-workspace collapse — auto picks `ceil(sqrt(n))` then falls back to `colsAcross` when a cell
  // would go below the floor, and on a very narrow (or unmeasured) viewport that lands on 1. A pinned
  // value HONOURS the user's column count even when cells fall below the floor: the width floor still
  // applies (`.panel { min-width: 340px }` — a shorter stride would overlap panels), so the grid may
  // extend past the viewport and the canvas scrolls horizontally to reveal it. Clamped to [1, n].
  opts: { gap?: number; mode?: 'fill' | 'square'; cols?: number } = {},
): TileGrid {
  const gap = opts.gap ?? TILE_GAP
  const count = Math.max(1, Math.floor(n))
  const pinned = opts.cols && opts.cols > 0 ? Math.min(count, Math.floor(opts.cols)) : 0
  if (opts.mode === 'square') {
    if (pinned) {
      const rows = Math.ceil(count / pinned)
      const side = Math.max(MIN_TILE_H, Math.floor(Math.min(cellW(W, pinned, gap), cellH(H, rows, gap))))
      return finish(pinned, rows, side, side, gap)
    }
    const best = largestSquareCols(count, (cols, rows) => Math.min(cellW(W, cols, gap), cellH(H, rows, gap)))
    const side = Math.floor(best.side)
    // ONE floor for both edges — a square cell clamped per-axis would stop being square. Below it,
    // stop trying to fit the height: take the columns from the width and let the rows flow down.
    if (side >= MIN_TILE_H) return finish(best.cols, best.rows, side, side, gap)
    const cols = colsAcross(W, MIN_TILE_H, gap)
    return finish(cols, Math.ceil(count / cols), MIN_TILE_H, MIN_TILE_H, gap)
  }
  let cols = pinned || Math.ceil(Math.sqrt(count))
  let w = Math.floor(cellW(W, cols, gap))
  if (!pinned && w < MIN_TILE_W) {            // too narrow → fewer columns, more rows, and scroll
    w = MIN_TILE_W
    cols = colsAcross(W, w, gap)
  }
  // A pinned column count keeps the user's chosen columns even when cells fall below the floor — the
  // knob is the escape hatch, so honour it. The width floor still applies: `.panel { min-width:
  // 340px }` refuses to shrink below MIN_TILE_W anyway, so handing out a narrower stride only makes
  // adjacent panels overlap (the "4 columns pinned in a narrow workspace → plots overlap 112px"
  // report). The height floor still applies, so rows still flow down. When cells hit the width floor
  // the grid extends past the viewport and the canvas scrolls — see FloatingCanvasHost.
  if (pinned) w = Math.max(MIN_TILE_W, w)
  const rows = Math.ceil(count / cols)
  // Aspect cap: never taller than wide. Without it, a single-row layout (rows === 1, count ≤ cols)
  // stretched to the full workspace height — three plots pinned to 3 columns in a ~1080x700 workspace
  // came out ~350x684, the "Tile makes plots artificially tall" report. Multi-row grids already have
  // cellH ≤ w naturally (the near-square shape), so the cap is a no-op for them. Cap sits between the
  // floor (min-cell) and the computed cellH so a cramped viewport still uses the readable floor.
  const rawH = Math.floor(cellH(H, rows, gap))
  return finish(cols, rows, w, Math.max(MIN_TILE_H, Math.min(rawH, w)), gap)
}

/**
 * A grid of FIXED-size cells (`w x h`) — as many across `W` as fit, rows flowing down. For panels that
 * keep a size they already have instead of being handed one: "Show series" lays its copies out at the
 * source plot's size (`useCanvasPanels.duplicate`). Place each panel with `tileCell`, like Tile.
 */
export function fixedGrid(n: number, w: number, h: number, W: number, gap = TILE_GAP): TileGrid {
  const count = Math.max(1, Math.floor(n))
  const cols = Math.min(count, colsAcross(W, w, gap))
  return finish(cols, Math.ceil(count / cols), w, h, gap)
}

/** Top-left of panel `i`'s cell, row-major so the placement follows the panel order. */
export function tileCell(i: number, g: TileGrid): { x: number; y: number } {
  const c = i % g.cols, r = Math.floor(i / g.cols)
  return { x: g.gap + c * (g.w + g.gap), y: g.gap + r * (g.h + g.gap) }
}

/**
 * A `:square` panel's own last word on an arrange command: fit the square INSIDE the cell.
 *
 * The panel is the only thing that knows its chrome height (title row, plus the gate pages' in-flow
 * axis selectors), and chrome is exactly what makes "adopt the cell's width" wrong — the square is
 * the plot region, so the box needs `side + chromeH`. Fitting to the shorter edge means the panel
 * never exceeds the cell it was placed in, in either direction.
 */
export function fitSquare(
  box: { w: number; h: number }, chromeH: number, minSide = MIN_TILE_H,
): { w: number; h: number } {
  const side = Math.max(minSide, Math.min(box.w, box.h - Math.max(0, chromeH)))
  return { w: side, h: side + Math.max(0, chromeH) }
}

/**
 * Rows of panels, each row its own width share: the layout someone asked for by row ("speed and paths
 * on top, the shape measures below, the checks last" — MCP `arrange_plots`). Each row splits the
 * workspace width evenly; every row gets the same height, as Tile's would for that many rows, never
 * taller than the row's narrowest cell is wide (Tile's aspect cap). Floors as Tile's. Returns each
 * id's cell, in the order given.
 */
export function rowsLayout(rows: readonly (readonly number[])[], W: number, H: number, gap = TILE_GAP):
    { id: number; x: number; y: number; w: number; h: number }[] {
  const used = rows.filter(r => r.length)
  if (!used.length) return []
  const widths = used.map(r => Math.max(MIN_TILE_W, Math.floor(cellW(W, r.length, gap))))
  const h = Math.max(MIN_TILE_H, Math.min(Math.floor(cellH(H, used.length, gap)), Math.min(...widths)))
  const out: { id: number; x: number; y: number; w: number; h: number }[] = []
  used.forEach((r, ri) => r.forEach((id, ci) =>
    out.push({ id, x: gap + ci * (widths[ri] + gap), y: gap + ri * (h + gap), w: widths[ri], h })))
  return out
}

/**
 * The rows to lay out, from the rows asked for and the panels that exist: ids that are not open are
 * dropped (`unknown`), a repeat keeps its first place, and every open panel not named goes in rows
 * after them, as wide as the widest row asked for, so nothing is left under another panel.
 */
export function completeRows(asked: readonly (readonly number[])[], open: readonly number[]):
    { rows: number[][]; unknown: number[] } {
  const have = new Set(open), seen = new Set<number>(), unknown: number[] = []
  const rows = asked.map(r => r.filter(id => {
    if (!have.has(id)) { unknown.push(id); return false }
    if (seen.has(id)) return false
    seen.add(id); return true
  })).filter(r => r.length)
  const rest = open.filter(id => !seen.has(id))
  const per = Math.max(1, ...rows.map(r => r.length))
  for (let i = 0; i < rest.length; i += per) rows.push(rest.slice(i, i + per))
  return { rows, unknown }
}

/**
 * The rows a canvas's panels sit in, read off their boxes: top to bottom, each row left to right. A
 * panel joins the row above when its top is within half that row's shortest panel of the row's top,
 * so a Tile or an `arrange_plots` layout reads back as the rows it was laid out in, and a hand-placed
 * canvas as the rows the eye sees. The inverse of `rowsLayout`.
 */
export function rowsOf<T extends { geom: { x: number; y: number; w: number; h: number } }>(items: readonly T[]): T[][] {
  const rows: T[][] = []
  let top = 0, minH = 0
  for (const it of [...items].sort((a, b) => a.geom.y - b.geom.y || a.geom.x - b.geom.x)) {
    const row = rows[rows.length - 1]
    if (row && it.geom.y < top + minH / 2) { row.push(it); minH = Math.min(minH, it.geom.h) }
    else { rows.push([it]); top = it.geom.y; minH = it.geom.h }
  }
  return rows.map(r => r.sort((a, b) => a.geom.x - b.geom.x))
}
