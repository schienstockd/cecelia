// The canvas minimise tray's layout rules (`components/canvas/CanvasTray.vue`), kept out of the SFC so
// they are unit-tested. One row in the canvas toolbar: the user's own plots, then Claude's (✦), each
// most recently minimised first, and a "+N" for what doesn't fit.
import type { Rect } from './panelBounds'
import type { CanvasItem } from '../composables/useCanvasPanels'
import type { PanelGeom } from '../stores/canvasPanels'
import { matchesQuery } from './textQuery'
import { overlapArea } from './panelSelectionHit'
import { TILE_GAP } from './tileGrid'

export interface TrayItem { key: string; title: string; claude: boolean; at: number }

/** The leading "✦ " Claude sometimes writes into a plot's title: it counts as Claude's, and the
 *  group already says so, so the chip drops it. */
const AGENT_MARK = /^\s*✦\s*/
export function trayEntry<T extends TrayItem>(i: T): T {
  return AGENT_MARK.test(i.title) ? { ...i, title: i.title.replace(AGENT_MARK, ''), claude: true } : i
}

/** Yours first, then Claude's; within each, the one minimised last comes first. */
export function trayGroups<T extends TrayItem>(items: readonly T[]): { mine: T[]; agent: T[] } {
  const byRecent = (a: T, b: T) => b.at - a.at
  return {
    mine: items.filter(i => !i.claude).sort(byRecent),
    agent: items.filter(i => i.claude).sort(byRecent),
  }
}

/**
 * How many chips of each group go on the bar. `cap` is how many chips fit with no "+N";
 * `capWithMore` how many fit beside it. When both groups have plots, each keeps at least one chip on
 * the bar — filling left to right would push Claude's group off it entirely.
 */
export function fitTray(nMine: number, nAgent: number, cap: number, capWithMore: number): { mine: number; agent: number } {
  if (nMine + nAgent <= cap) return { mine: nMine, agent: nAgent }
  const c = Math.max(0, capWithMore)
  if (!nMine || !nAgent || c < 2) {
    const mine = Math.min(nMine, c)
    return { mine, agent: Math.min(nAgent, c - mine) }
  }
  const agent = Math.min(nAgent, Math.max(1, c - nMine))
  return { mine: Math.min(nMine, c - agent), agent }
}

/** The tray's search: the app's one list-filter rule (`matchesQuery`) over the title. */
export function searchTray<T extends { title: string }>(items: readonly T[], query: string): T[] {
  return items.filter(i => matchesQuery([i.title], query))
}

/**
 * Cut a title in the MIDDLE to `max` characters. Plot titles start with the subject and end with what
 * tells them apart ("Known bleb: nuc-GFP…", "Known bleb cell, frames 79-94…"), so an end cut makes
 * neighbouring chips read the same. The tail gets the larger share.
 */
export function middleTruncate(s: string, max: number): string {
  if (s.length <= max) return s
  if (max <= 1) return '…'
  const head = Math.floor((max - 1) * 0.4)
  const tail = max - 1 - head
  return `${s.slice(0, head).trimEnd()}…${s.slice(s.length - tail).trimStart()}`
}


/**
 * Where a plot coming back from the tray goes: its own spot when that is clear, else the nearest
 * clear spot beside or below a shown plot (within `maxW` when given), else below all of them.
 */
export function freeSpot(at: Rect, others: readonly Rect[], gap = 8, maxW = Infinity): { x: number; y: number } {
  const clear = (x: number, y: number) => x >= 0 && y >= 0 && x + at.w <= Math.max(maxW, at.w) &&
    !others.some(o => overlapArea({ x, y, w: at.w, h: at.h }, o) > 0)
  if (clear(at.x, at.y)) return { x: at.x, y: at.y }
  const cands: [number, number][] = [[gap, at.y]]
  for (const o of others) {
    const r = o.x + o.w + gap, b = o.y + o.h + gap
    cands.push([r, at.y], [at.x, b], [r, o.y], [o.x, b], [gap, b])
  }
  let best: { x: number; y: number } | null = null, bestD = Infinity
  for (const [x, y] of cands) {
    if (!clear(x, y)) continue
    const d = (x - at.x) ** 2 + (y - at.y) ** 2
    if (d < bestD) { bestD = d; best = { x, y } }
  }
  return best ?? { x: at.x, y: Math.max(0, ...others.map(o => o.y + o.h + gap)) }
}

/** A canvas's panels as the tray needs them: the list, and the Tile/Cascade counter a move bumps. */
interface TrayEntry { panels: CanvasItem<unknown>[]; arrangeSeq: number }

/** Into the tray: stamped for the tray's order, and noting the plots that overlap it now (a cascade). */
export function minimisePanel(e: TrayEntry, id: number, geomOf: (id: number) => PanelGeom | undefined) {
  const p = e.panels.find(q => q.id === id)
  if (!p) return
  const g = geomOf(id)
  p.minimised = true
  p.minimisedAt = Date.now()
  p.overlapped = g ? shownGeoms(e, id, geomOf).filter(o => overlapArea(g, o.g) > 0).map(o => o.id) : []
}

/**
 * Out of the tray — THE one way back, whoever asks (a tray chip, Kiwi's mark, a focus restore, a
 * redraw): to its own spot, or the nearest clear one if a plot was put there since. `maxW` keeps it
 * inside the workspace; a caller that doesn't know the width gets the width the plots already span.
 * No-op on a panel that isn't minimised.
 */
export function unminimisePanel(e: TrayEntry, id: number, geomOf: (id: number) => PanelGeom | undefined, maxW = Infinity) {
  const p = e.panels.find(q => q.id === id)
  if (!p?.minimised) return
  const g = geomOf(id)
  if (g) {
    const before = new Set(p.overlapped ?? [])
    const shown = shownGeoms(e, id, geomOf)
    const others = shown.filter(o => !before.has(o.id)).map(o => o.g)
    const w = Number.isFinite(maxW) ? maxW : Math.max(g.x + g.w, ...shown.map(o => o.g.x + o.g.w))
    const at = freeSpot(g, others, TILE_GAP, w)
    if (at.x !== g.x || at.y !== g.y) p.arrange = { x: at.x, y: at.y, w: g.w, h: g.h, seq: ++e.arrangeSeq }
  }
  p.minimised = false
  delete p.minimisedAt
  delete p.overlapped
}

const shownGeoms = (e: TrayEntry, id: number, geomOf: (id: number) => PanelGeom | undefined) =>
  e.panels.filter(q => q.id !== id && !q.minimised)
    .map(q => ({ id: q.id, g: geomOf(q.id) })).filter((o): o is { id: number; g: PanelGeom } => !!o.g)
