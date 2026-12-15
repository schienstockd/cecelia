// An agent's scratch layers in the viewer (docs/todo/SCRATCH_VIEWS_PLAN.md → S3, S4): the kernel's
// `show_layer` writes `scratch/<session>/layers/<imageUid>/<kind>/<name>.ome.zarr` and the backend's
// `viewer:scratchLayer` frame names it. The viewer keeps ONE per image and kind, in a bag keyed by both
// (`stores/viewer.ts` → `scratchLayers`), so a push for image B never touches image A's, and an image
// layer never touches the labels layer beside it. Shown, never kept: not in a recording, a still or a
// board (a draft, not a result — so neither kind is a `ViewerDrawSpec` field).

/** The kinds a scratch layer comes in: `labels` in the mask slot, `image` in place of one channel. */
export type ScratchLayerKind = 'labels' | 'image'

/** One scratch layer: its name (not a segmentation's), the session folder it sits in, and the stamp
 *  that makes a replacement under the same name refetch. */
export interface ScratchLayer {
  name: string
  session: string
  projectUid: string
  /** the image version whose geometry the layer was written on (`show_layer`'s `source`); '' unknown */
  valueName: string
  /** an image layer: the source channel (0-based) it is drawn in place of */
  channel?: number
  /** the timepoints / planes it was written on, `[lo, hi)` at level 0; absent = all */
  t?: [number, number]
  z?: [number, number]
  updateId: number
}

/** What the viewer shows: the timepoint, and the planes `[lo, hi]` inclusive (`zLoaded`). */
export interface ScratchView { t: number; z: [number, number] }

/** Whether `layer` holds anything on `view`: its timepoints hold `view.t` and its planes meet the
 *  planes shown. Off them the store reads 0 (sparse, full-image geometry), so the layer is not drawn
 *  there and the source channel or the ticked mask is. No view yet, or a layer naming no span: drawn. */
export function scratchLayerOnView(layer: ScratchLayer | null, view: ScratchView | null): boolean {
  if (!layer) return false
  if (!view) return true
  return scratchLayerOnT(layer, view.t) && scratchLayerOnZ(layer, view.z)
}
/** Whether `layer`'s timepoints hold `t` (a layer naming none holds every one). */
export function scratchLayerOnT(layer: ScratchLayer, t: number): boolean {
  return !layer.t || (layer.t[0] <= t && t < layer.t[1])
}
/** Whether `layer`'s planes meet the planes shown, `z` inclusive (a layer naming none meets all). */
export function scratchLayerOnZ(layer: ScratchLayer, z: [number, number]): boolean {
  return !layer.z || (layer.z[0] <= z[1] && z[0] < layer.z[1])
}

/** "t 0, z 6" — where a layer with a span can be seen, for its row; '' for a layer drawn everywhere. */
export function scratchSpanText(layer: ScratchLayer): string {
  const one = (ax: string, r?: [number, number]) => !r ? '' : r[1] - r[0] === 1 ? `${ax} ${r[0]}` : `${ax} ${r[0]}–${r[1] - 1}`
  return [one('t', layer.t), one('z', layer.z)].filter(Boolean).join(', ')
}

const spanOf = (v: unknown): [number, number] | undefined =>
  Array.isArray(v) && v.length === 2 && v.every(x => Number.isInteger(x) && x >= 0) && v[0] < v[1]
    ? [v[0], v[1]] : undefined

/** imageUid → kind → the layer. */
export type ScratchLayers = Record<string, Partial<Record<ScratchLayerKind, ScratchLayer>>>

/** The bag with `imageUid`'s `kind` set to `next` (a push, stamped by the caller) or removed (`null`:
 *  the user closed it). A new object; every other image and kind is left as it was. */
export function withScratchLayer(bag: ScratchLayers, imageUid: string, kind: ScratchLayerKind,
                                 next: ScratchLayer | null): ScratchLayers {
  const own = { ...(bag[imageUid] ?? {}) }
  if (next) own[kind] = next
  else delete own[kind]
  const out = { ...bag }
  if (Object.keys(own).length) out[imageUid] = own
  else delete out[imageUid]
  return out
}

/** `imageUid`'s layer of `kind`, or null. */
export function scratchLayerOf(bag: ScratchLayers | null | undefined, imageUid: string | null | undefined,
                               kind: ScratchLayerKind): ScratchLayer | null {
  return (imageUid && bag?.[imageUid]?.[kind]) || null
}

/** A `viewer:scratchLayer` frame as a push, or null when it names no image, kind or layer. */
export function scratchLayerFrame(data: Record<string, unknown>):
    { imageUid: string; kind: ScratchLayerKind; layer: Omit<ScratchLayer, 'updateId'> } | null {
  const imageUid = String(data.imageUid ?? ''), name = String(data.name ?? '')
  const session = String(data.session ?? ''), kind = String(data.kind ?? 'labels')
  if (!imageUid || !name || !session) return null
  const layer: Omit<ScratchLayer, 'updateId'> = { name, session, projectUid: String(data.projectUid ?? ''), valueName: String(data.valueName ?? '') }
  const t = spanOf(data.t), z = spanOf(data.z)
  if (t) layer.t = t
  if (z) layer.z = z
  if (kind === 'labels') return { imageUid, kind, layer }
  // an image layer is drawn in place of one channel, so a frame that names none is not drawable
  const ch = data.channel
  if (kind === 'image' && typeof ch === 'number' && Number.isInteger(ch) && ch >= 0)
    return { imageUid, kind, layer: { ...layer, channel: ch } }
  return null
}

/** `layer` if it may be drawn over the image version on screen: its levels and extent are that
 *  version's, so over another version (a padded drift-corrected one, a pyramid of another depth) its
 *  ids would land shifted or a zoom level would be missing. A layer naming no version is drawn. */
export function scratchLayerForVersion(layer: ScratchLayer | null, openVersion: string): ScratchLayer | null {
  if (!layer) return null
  return !layer.valueName || !openVersion || layer.valueName === openVersion ? layer : null
}

/** The channel `layer` (an image layer) is read in place of on screen, or null: not drawable over the
 *  open version (`scratchLayerForVersion`), holding nothing on the timepoint / planes shown
 *  (`scratchLayerOnView`), or that channel has an AF / smoothing preview — a task preview is the
 *  user's own action, so it wins over an agent's push (Decision 5's rank). */
export function scratchImageChannel(layer: ScratchLayer | null, openVersion: string,
                                    previewedChannels: Iterable<number>, view: ScratchView | null = null): number | null {
  const l = scratchLayerForVersion(layer, openVersion)
  if (!l || l.channel === undefined || !scratchLayerOnView(l, view)) return null
  for (const c of previewedChannels) if (c === l.channel) return null
  return l.channel
}
