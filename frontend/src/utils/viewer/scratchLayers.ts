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
  updateId: number
}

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
  const layer = { name, session, projectUid: String(data.projectUid ?? ''), valueName: String(data.valueName ?? '') }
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
 *  open version (`scratchLayerForVersion`), or that channel has an AF / smoothing preview — a task
 *  preview is the user's own action, so it wins over an agent's push (Decision 5's rank). */
export function scratchImageChannel(layer: ScratchLayer | null, openVersion: string,
                                    previewedChannels: Iterable<number>): number | null {
  const l = scratchLayerForVersion(layer, openVersion)
  if (!l || l.channel === undefined) return null
  for (const c of previewedChannels) if (c === l.channel) return null
  return l.channel
}
