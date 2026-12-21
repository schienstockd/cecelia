// The Workbench page's two keys (docs/todo/WORKBENCH_PLAN.md → P1), in one place so the page, the
// canvas and the reopen route agree.
//
// - The canvas key is a SUMMARY key, `summary:workbench:<setUid>`: `canvasPanels` persists only the
//   `summary:` / `gate:` / `clust:` / `flow:` prefixes and files the entry under the third segment, so
//   this lands in the set's own `moduleCanvases.json` with no store change. A bare `workbench:<uid>`
//   would not be saved at all.
// - The capture tag is a fixed `workbench`: the reshow store and `moduleRouteFor` match it exactly, so
//   the set cannot ride in the tag. It rides beside it, in the capture's `plotSpec.params.setUid`.
import { userCopy } from './workbenchUnits'
import { capturePageTag, type CaptureEnvelope } from './kiwiCaptures'
import { scopeCopy } from './scopeSwitch'
import type { PanelGeom } from '../stores/canvasPanels'

export const WORKBENCH_TAG = 'workbench'

export const workbenchCanvasKey = (setUid: string | null | undefined): string =>
  `summary:workbench:${setUid ?? 'none'}`

/** The set a Workbench capture was shared from, or null (a capture from elsewhere, or a legacy one). */
export function workbenchCaptureSet(env: Pick<CaptureEnvelope, 'address'>): string | null {
  if (capturePageTag(env.address) !== WORKBENCH_TAG) return null
  const sid = (env.address?.plotSpec?.params as { setUid?: unknown } | undefined)?.setUid
  return typeof sid === 'string' && sid ? sid : null
}

/** A canvas entry as `stores/canvasPanels` holds it, as far as sending a plot needs it. */
export interface CanvasEntryLike {
  panels: { id: number; arrange: unknown; state: Record<string, unknown> }[]
  activeId: number; nextId: number; shared: Record<string, unknown>
}

/**
 * "Send to Workbench" from a module page's plot: the plot as a new panel on its set's Workbench canvas,
 * drawing what it draws now. `shown` is the populations and look the panel shows (on a global-scope
 * canvas, the canvas's, not its own stale copy). The Workbench takes it in local scope, so its other
 * plots keep theirs: a global Workbench is switched as the user's own scope switch does, every open
 * panel first getting a copy of the global selection. The copy sits under the lowest panel, at the
 * source's size. Returns the new panel's id and box (`null` when the source has no saved size).
 */
export function sendPanelToWorkbench(target: CanvasEntryLike, state: Record<string, unknown>,
                                     shown: { sel: unknown; vis: unknown }, size: PanelGeom | null,
                                     boxes: readonly PanelGeom[], gap = 8): { id: number; box: PanelGeom | null } {
  if (target.shared.scope !== 'local') {
    for (const p of target.panels) {
      p.state.sel = scopeCopy(target.shared.sel ?? [])
      if (target.shared.vis !== undefined) p.state.vis = scopeCopy(target.shared.vis)
    }
    target.shared.scope = 'local'
  }
  const id = ++target.nextId
  target.panels.push({ id, arrange: null, state: { ...userCopy(scopeCopy(state)), sel: scopeCopy(shown.sel ?? []), vis: scopeCopy(shown.vis) } })
  target.activeId = id
  const bottom = boxes.reduce((m, b) => Math.max(m, b.y + b.h), 0)
  return { id, box: size ? { x: gap, y: bottom + gap, w: size.w, h: size.h } : null }
}
