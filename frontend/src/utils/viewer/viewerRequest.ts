// The viewer's side of an MCP "ask the open viewer" request (`api/src/viewer_request.jl`): the
// server broadcasts `viewer:request` {kind, requestId, args}; the window showing the image answers on
// `/api/viewer/reply`. `kind: 'screenshot'` → the Save-image composite; `kind: 'view'` → a partial
// view state merged onto the live one and applied through the keyframe restore. The pure parts live
// here; ViewerWindow wires them to its live state.

import type { ViewerViewState, ViewerLayerState } from './viewState'
import { postJsonOrNull } from '../blackboardApi'
import { channelColourHex, CHANNEL_COLORMAP_OPTIONS } from '../viewerColormap'

/** A partial view state as Claude sends it: any subset of camera / dims / layers, a layer naming a
 *  channel with any of its fields. */
export interface ViewStatePatch {
  camera?: Partial<ViewerViewState['camera']>
  dims?: Partial<ViewerViewState['dims']>
  layers?: Record<string, Partial<ViewerLayerState>>
}

const isObj = (v: unknown): v is Record<string, unknown> => !!v && typeof v === 'object' && !Array.isArray(v)

/** `patch` laid over `base`, field by field: a field the patch leaves out keeps the live value. A
 *  layer the image has no channel of is dropped (returned in `unknown`) rather than applied to nothing.
 *  A `colormap` the viewer cannot draw (not a channel colour name or a hex) is named in `errors`, one
 *  line per field — the caller refuses the whole view rather than apply the rest and drop it (#2946). */
export function mergeViewState(base: ViewerViewState, patch: unknown): { view: ViewerViewState; unknown: string[]; errors: string[] } {
  const p = isObj(patch) ? patch as ViewStatePatch : {}
  const layers: Record<string, ViewerLayerState> = {}
  for (const [name, l] of Object.entries(base.layers)) layers[name] = { ...l }
  const unknown: string[] = []
  const errors: string[] = []
  for (const [name, l] of Object.entries(isObj(p.layers) ? p.layers : {})) {
    if (!layers[name]) { unknown.push(name); continue }
    if (!isObj(l)) continue
    if ('colormap' in l && l.colormap != null && !channelColourHex(l.colormap))
      errors.push(`layers.${name}.colormap ${JSON.stringify(l.colormap)} is not a channel colour: use ${CHANNEL_COLORMAP_OPTIONS.map(o => `"${o.value}"`).join(', ')} or "#rrggbb"`)
    Object.assign(layers[name], l)
  }
  const dims = { ...base.dims, ...(isObj(p.dims) ? p.dims : {}) }
  // a new t or z given without the other: keep the live one in its slot of current_step
  const step = [...base.dims.current_step]
  const ps = isObj(p.dims) && Array.isArray(p.dims.current_step) ? p.dims.current_step : []
  ps.forEach((v, i) => { if (typeof v === 'number' && Number.isFinite(v)) step[i] = v })
  dims.current_step = step
  dims.point = [...step]
  return {
    view: { ...base, camera: { ...base.camera, ...(isObj(p.camera) ? p.camera : {}) }, dims, layers },
    unknown,
    errors,
  }
}

/** The size a `w`×`h` picture is scaled to so its long side is at most `maxSide` (never up). */
export function fitLongSide(w: number, h: number, maxSide?: number): { width: number; height: number } {
  const long = Math.max(w, h)
  if (!maxSide || maxSide <= 0 || long <= maxSide) return { width: w, height: h }
  const s = maxSide / long
  return { width: Math.max(1, Math.round(w * s)), height: Math.max(1, Math.round(h * s)) }
}

/** Answer a browser ask (`viewer:request` / `plot:request`) on `/api/viewer/reply`. Fire-and-forget: a
 *  failed post leaves the server's wait to time out into its "nobody answered" reason. */
export function replyToRequest(requestId: string, result: Record<string, unknown>): void {
  void postJsonOrNull('/api/viewer/reply', { requestId, result })
}
