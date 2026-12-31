// The viewer's side of an MCP "ask the open viewer" request (`api/src/viewer_request.jl`): the
// server broadcasts `viewer:request` {kind, requestId, args}; the window showing the image answers on
// `/api/viewer/reply`. `kind: 'screenshot'` → the Save-image composite; `kind: 'view'` → a partial
// view state merged onto the live one and applied through the keyframe restore, plus its `overlays`
// switched as the sections' own eyes switch them; `kind: 'roi'` → the ROI list's row selected. The
// pure parts live here; ViewerWindow wires them to its live state.

import type { ViewerViewState, ViewerLayerState } from './viewState'
import { postJsonOrNull } from '../blackboardApi'
import { channelColourHex, CHANNEL_COLORMAP_OPTIONS } from '../viewerColormap'
import { onImageSwitches } from '../overlayAutoShow'

/** A partial view state as Claude sends it: any subset of camera / dims / layers, a layer naming a
 *  channel with any of its fields. */
export interface ViewStatePatch {
  camera?: Partial<ViewerViewState['camera']>
  dims?: Partial<ViewerViewState['dims']>
  layers?: Record<string, Partial<ViewerLayerState>>
  overlays?: OverlayPatch
}

/** The overlays a view names: the segmentation's outlines on / off, a pop type's panel switch
 *  (`popTypes`, e.g. `{clust: true}`), and populations' points (`pops`) or track ribbons (`tracks`) by
 *  path or name. */
export interface OverlayPatch {
  segmentation?: boolean
  popTypes?: Record<string, boolean>
  populations?: Record<string, boolean>
  tracks?: Record<string, boolean>
}

/** One population row of the Populations or Tracks section, as the viewer reports it. */
export interface OverlayRow { vn: string; popType: string; path: string; name: string; on: boolean }

/** What the viewer draws over the channels, as `get_viewer_screenshot` / `set_viewer_view` report it. */
export interface OverlayReport {
  segmentation: { valueName: string; visible: boolean } | null
  populations: OverlayRow[]
  tracks: OverlayRow[]
  /** The pop-type switches the panel shows for this image, on or off: a type that is off lists no rows. */
  popTypes: Record<string, boolean>
}

/** The pop-type switches "On the image" shows (`onImageSwitches`: the cell pop types this image has
 *  pops of, and the track clusters), each with its panel state (`visible`, `settings.getPopVisible`). */
export function popTypeSwitches(present: { popTypes: readonly string[]; tracked: boolean } | null,
                                visible: Readonly<Record<string, boolean | undefined>>): Record<string, boolean> {
  const sw = onImageSwitches(present)
  const types: string[] = [...sw.popTypes, ...(sw.trackClusterRibbons ? ['trackclust'] : [])]
  return Object.fromEntries(types.map(pt => [pt, !!visible[pt]]))
}

/** The pop-type switches an `overlays.popTypes` patch asks for — only the ones that change. A type the
 *  image has no switch for, or a value that is not true / false, is named in `errors`. */
export function planPopTypes(patch: unknown, report: OverlayReport): { popTypes: { popType: string; on: boolean }[]; errors: string[] } {
  const out = { popTypes: [] as { popType: string; on: boolean }[], errors: [] as string[] }
  if (!isObj(patch) || !('popTypes' in patch)) return out
  const want = patch.popTypes
  if (!isObj(want)) { out.errors.push('overlays.popTypes must map a population type to true / false'); return out }
  for (const [pt, on] of Object.entries(want)) {
    if (!(pt in report.popTypes)) {
      out.errors.push(`overlays.popTypes: no population type ${JSON.stringify(pt)} on this image (there are ${Object.keys(report.popTypes).join(', ') || 'none'})`)
      continue
    }
    if (typeof on !== 'boolean') { out.errors.push(`overlays.popTypes.${pt} must be true or false`); continue }
    if (report.popTypes[pt] !== on) out.popTypes.push({ popType: pt, on })
  }
  return out
}

/** The switches an `overlays` patch asks for, as rows of `report` to turn on or off — only the ones
 *  that change. `popTypes` is `planPopTypes`' — switched first, then this plans against the report
 *  the switched types list. A key matches a row's `path`, else its `name`; every row it matches is switched. A key
 *  no row has, or a value that is not true / false, is named in `errors` (the caller then changes
 *  nothing), with the keys there are. */
export function planOverlays(patch: unknown, report: OverlayReport): {
  segmentation?: boolean
  populations: { row: OverlayRow; on: boolean }[]
  tracks: { row: OverlayRow; on: boolean }[]
  errors: string[]
} {
  const out = { populations: [] as { row: OverlayRow; on: boolean }[], tracks: [] as { row: OverlayRow; on: boolean }[],
                errors: [] as string[] } as ReturnType<typeof planOverlays>
  if (patch == null) return out
  if (!isObj(patch)) { out.errors.push('overlays must be an object: {segmentation?, popTypes?, populations?, tracks?}'); return out }
  for (const k of Object.keys(patch))
    if (!['segmentation', 'popTypes', 'populations', 'tracks'].includes(k)) out.errors.push(`overlays.${k} is not an overlay: use segmentation, popTypes, populations or tracks`)
  if ('segmentation' in patch) {
    const v = patch.segmentation
    if (typeof v !== 'boolean') out.errors.push('overlays.segmentation must be true or false')
    else if (!report.segmentation) out.errors.push('overlays.segmentation: this image draws no segmentation')
    else if (v !== report.segmentation.visible) out.segmentation = v
  }
  // a type that is off lists no rows: say which, so the agent knows to switch one on
  const off = Object.entries(report.popTypes ?? {}).filter(([, on]) => !on).map(([pt]) => pt)
  const offHint = off.length ? `population types off: ${off.join(', ')} — switch one on with overlays.popTypes` : ''
  for (const kind of ['populations', 'tracks'] as const) {
    if (!(kind in patch)) continue
    const want = patch[kind]
    if (!isObj(want)) { out.errors.push(`overlays.${kind} must map a population path or name to true / false`); continue }
    const rows = report[kind]
    for (const [key, on] of Object.entries(want)) {
      if (typeof on !== 'boolean') { out.errors.push(`overlays.${kind}.${key} must be true or false`); continue }
      const byPath = rows.filter(r => r.path === key)
      const hit = byPath.length ? byPath : rows.filter(r => r.name === key)
      if (!hit.length) {
        out.errors.push(`overlays.${kind}: no population ${JSON.stringify(key)} on the viewer` +
          ` (${[rows.length ? `there are ${[...new Set(rows.map(r => r.path))].join(', ')}` : 'none listed', offHint].filter(Boolean).join('; ')})`)
        continue
      }
      for (const row of hit) if (row.on !== on) out[kind].push({ row, on })
    }
  }
  return out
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
    if (l.colormap != null) layers[name].colormap_lut = null   // the ramp of the colour it replaces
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
