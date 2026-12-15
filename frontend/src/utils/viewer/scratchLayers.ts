// An agent's scratch layers in the viewer (docs/todo/SCRATCH_VIEWS_PLAN.md → S3): the kernel's
// `show_layer` writes `scratch/<session>/layers/<imageUid>/<kind>/<name>.ome.zarr` and the backend's
// `viewer:scratchLayer` frame names it. The viewer keeps ONE per image and kind, in a bag keyed by both
// (`stores/viewer.ts` → `scratchLayers`), so a push for image B never touches image A's. Shown, never
// kept: not in a recording, a still or a board.

/** The kinds a scratch layer comes in; S4 adds `image`. */
export type ScratchLayerKind = 'labels'

/** One scratch layer: its name (not a segmentation's), the session folder it sits in, and the stamp
 *  that makes a replacement under the same name refetch. */
export interface ScratchLayer {
  name: string
  session: string
  projectUid: string
  /** the image version whose geometry the layer was written on (`show_layer`'s `source`); '' unknown */
  valueName: string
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
  if (!imageUid || !name || !session || kind !== 'labels') return null
  return { imageUid, kind, layer: { name, session, projectUid: String(data.projectUid ?? ''),
    valueName: String(data.valueName ?? '') } }
}

/** `layer` if it may be drawn over the image version on screen: its levels and extent are that
 *  version's, so over another version (a padded drift-corrected one, a pyramid of another depth) its
 *  ids would land shifted or a zoom level would be missing. A layer naming no version is drawn. */
export function scratchLayerForVersion(layer: ScratchLayer | null, openVersion: string): ScratchLayer | null {
  if (!layer) return null
  return !layer.valueName || !openVersion || layer.valueName === openVersion ? layer : null
}
