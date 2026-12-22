// Rebuild a canvas's `panels[]` from a capture envelope's `panels[]`.
//
// A plot capture's `panels[]` carries everything needed to reproduce what the user was looking
// at when they shared: each entry has a `plotRef {specId, ui}`, a `dataSlice {series, ...}` and
// a `position` in the composite's frame. That's the same shape `useCanvasPanelsStore` persists as
// its own `CanvasEntry.panels[]` and `geom[]`, so restoring is a straight translation — no fresh
// server calls, no re-derivation.
//
// The `position` in the envelope is **composite-relative** (top-left of the composite = 0,0). To
// restore at the SAME workspace pixels the user shared from, add back the capture's
// `workspaceOrigin` (the min-corner of the union bbox in workspace CSS px at share time). A
// legacy capture without `workspaceOrigin` restores at composite-relative coords — panels land
// clustered near the top-left, and the user drags from there.

import type { PanelGeom } from '../stores/canvasPanels'
import type { CanvasItem } from '../composables/useCanvasPanels'
import { unminimisePanel } from './canvasTray'

/** One panel entry from a capture envelope. Loose typing on purpose — the envelope is authored
 *  per-module (behaviourAnalysis today) and we don't want a strict schema fight. */
export interface CapturedPanel {
  panelId: string
  position: { x: number; y: number; w: number; h: number }
  plotRef?: { specId?: string; ui?: Record<string, unknown> }
  dataSlice?: { series?: unknown[]; imageUids?: unknown; setUid?: unknown; scope?: unknown }
}

/** Restore a canvas's persistence entry from a capture's `panels[]`.
 *  - `store` is the `useCanvasPanelsStore` instance (has `ensure` + `setGeom`).
 *  - `key` is the canvas key (`summary:behaviourAnalysis:none`) — the entry gets overwritten.
 *  - `panels` is the envelope's own panels array (composite-relative positions).
 *  - `workspaceOrigin` is the offset to add back so panels land at their original workspace
 *    pixels. Null / absent = restore at composite coords.
 *  Overwrites in place: no attempt to merge with a live layout, because the intent of "Zoom to
 *  source" is precisely "show me THIS shared configuration." */
export function restorePanelsFromCapture<S>(
  store: {
    ensure: (k: string) => { panels: CanvasItem<unknown>[]; activeId: number; nextId: number
                             arrangeSeq: number; shared: Record<string, unknown> }
    setGeom: (k: string, g: PanelGeom) => void
    delGeom: (k: string) => void
  },
  key: string,
  panels: CapturedPanel[],
  buildState: (p: CapturedPanel) => S,
  workspaceOrigin: { x: number; y: number } | null = null,
): number {
  const ox = workspaceOrigin?.x ?? 0
  const oy = workspaceOrigin?.y ?? 0
  const entry = store.ensure(key)
  // Drop any existing geoms under this key — a stale one would drag the restored panel back to
  // wherever it used to sit (the store's `getGeom` win over the mount-time position).
  const currentIds = entry.panels.map(p => p.id)
  for (const id of currentIds) store.delGeom(`${key}:${id}`)
  const rebuilt: CanvasItem<unknown>[] = []
  let nextId = 0
  for (const cp of panels) {
    const id = ++nextId
    rebuilt.push({ id, arrange: null, state: buildState(cp) as unknown })
    store.setGeom(`${key}:${id}`, {
      x: Math.max(0, cp.position.x + ox),
      y: Math.max(0, cp.position.y + oy),
      w: Math.max(80, cp.position.w),
      h: Math.max(80, cp.position.h),
    })
  }
  entry.panels = rebuilt
  entry.nextId = nextId
  entry.activeId = rebuilt.at(-1)?.id ?? 0
  entry.arrangeSeq = 0
  return rebuilt.length
}

// ── Merge (the Workbench) ─────────────────────────────────────────────────────────────────────────
// The Workbench's canvas holds more than the shared plots (the Images and Runs views, figures, and
// later the agent's units), so "Zoom to source" must not replace it. Per captured panel: if a panel
// with the same id still shows the same thing, focus it; otherwise add it beside the others at its
// captured position. Never removes or renumbers a panel. docs/todo/WORKBENCH_PLAN.md → P1.

/** Two panel states show the same thing: equal once `selUids` (a capture-only field) is dropped and
 *  keys are ordered. The caller normalises the captured state first (pops re-resolved, vis defaults). */
export function samePanelState(a: Record<string, unknown>, b: Record<string, unknown>): boolean {
  const norm = (v: unknown): unknown => {
    if (Array.isArray(v)) return v.map(norm)
    if (v && typeof v === 'object')
      return Object.fromEntries(Object.keys(v as object).filter(k => k !== 'selUids').sort()
        .map(k => [k, norm((v as Record<string, unknown>)[k])]))
    return v
  }
  return JSON.stringify(norm(a)) === JSON.stringify(norm(b))
}

/** Merge a capture's panels into a canvas entry. Returns the ids focused or added, in capture order. */
export function mergePanelsFromCapture<S extends Record<string, unknown>>(
  store: {
    ensure: (k: string) => { panels: CanvasItem<unknown>[]; activeId: number; nextId: number; arrangeSeq: number }
    getGeom: (k: string) => PanelGeom | undefined
    setGeom: (k: string, g: PanelGeom) => void
  },
  key: string,
  panels: CapturedPanel[],
  buildState: (p: CapturedPanel) => S,
  workspaceOrigin: { x: number; y: number } | null = null,
  // brings a LIVE panel's state to the shape `buildState` returns (e.g. defaults merged), so an
  // untouched panel compares equal to its own capture
  normalizeLive: (s: S) => S = s => s,
): number[] {
  const ox = workspaceOrigin?.x ?? 0
  const oy = workspaceOrigin?.y ?? 0
  const entry = store.ensure(key)
  const ids: number[] = []
  for (const cp of panels) {
    const state = buildState(cp)
    const live = entry.panels.find(p => String(p.id) === cp.panelId)
    // focusing a minimised panel brings it out of the tray — focus on a hidden plot shows nothing
    if (live && samePanelState(normalizeLive(live.state as S), state)) {
      unminimisePanel(entry, live.id, id => store.getGeom(`${key}:${id}`))
      ids.push(live.id); continue
    }
    const id = ++entry.nextId
    entry.panels.push({ id, arrange: null, state: state as unknown })
    store.setGeom(`${key}:${id}`, {
      x: Math.max(0, cp.position.x + ox), y: Math.max(0, cp.position.y + oy),
      w: Math.max(80, cp.position.w), h: Math.max(80, cp.position.h),
    })
    ids.push(id)
  }
  if (ids.length) entry.activeId = ids.at(-1)!
  return ids
}
