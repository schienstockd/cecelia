// The Workbench page's two keys (docs/todo/WORKBENCH_PLAN.md → P1), in one place so the page, the
// canvas and the reopen route agree.
//
// - The canvas key is a SUMMARY key, `summary:workbench:<setUid>`: `canvasPanels` persists only the
//   `summary:` / `gate:` / `clust:` / `flow:` prefixes and files the entry under the third segment, so
//   this lands in the set's own `moduleCanvases.json` with no store change. A bare `workbench:<uid>`
//   would not be saved at all.
// - The capture tag is a fixed `workbench`: the reshow store and `moduleRouteFor` match it exactly, so
//   the set cannot ride in the tag. It rides beside it, in the capture's `plotSpec.params.setUid`.
import { capturePageTag, type CaptureEnvelope } from './kiwiCaptures'

export const WORKBENCH_TAG = 'workbench'

export const workbenchCanvasKey = (setUid: string | null | undefined): string =>
  `summary:workbench:${setUid ?? 'none'}`

/** The set a Workbench capture was shared from, or null (a capture from elsewhere, or a legacy one). */
export function workbenchCaptureSet(env: Pick<CaptureEnvelope, 'address'>): string | null {
  if (capturePageTag(env.address) !== WORKBENCH_TAG) return null
  const sid = (env.address?.plotSpec?.params as { setUid?: unknown } | undefined)?.setUid
  return typeof sid === 'string' && sid ? sid : null
}
