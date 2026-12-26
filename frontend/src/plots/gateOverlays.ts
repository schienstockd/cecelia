// Overlays on the gating plot: populations of another image and/or segmentation drawn on a gate plot's
// axes, in its transforms, under its gates (docs/POPULATION.md → *Overlays on a gating plot*;
// docs/todo/GATE_OVERLAYS_PLAN.md). A layer is a `MontageId` (image, segmentation, pop type) + a
// population, kept per plot in the gating page's `PlotState` (`overlays`) beside — not inside — the
// highlights (`hl`): highlights are this tree's backgating, overlays any tree's. Pure logic here; the
// panel (`GatePlotPanel.vue`) fetches and draws.
import type { ChipOption } from '../components/ChipSelect.vue'
import { idQ, plotQ, type MontageId, type RefIds } from './montage'
import { attrGroupOf } from './series'
import { fmtCount } from './plot'
import { seriesPopLabels, rootLabel } from '../utils/popName'
import type { TransformSpec } from '../stores/gating'

/** One layer as the plot saves it: where its cells come from, and the colour it is drawn in. */
export interface GateOverlay {
  imageUid: string; valueName: string; popType: string; pop: string; colour: string
  /** A POOLED layer: every image of the set whose attribute `name` is `value` (`imageUid` is then '') —
   *  pooling is a deliberate pick, never what drawing does by itself (decision 8). */
  attr?: { name: string; value: string }
  /** pooled only: each image capped at the smallest image's count (decision 7); `false` = all cells */
  equal?: boolean
}

/** The base plot a layer is compared against: the page's image + segmentation + pop type, and the
 *  population it shows. */
export interface OverlayBase { imageUid: string; valueName: string; popType: string; pop: string }

/** A layer's identity (its chip value): the same population of the same tree is one layer. */
export const overlayKey = (o: Pick<GateOverlay, 'imageUid' | 'valueName' | 'popType' | 'pop' | 'attr'>): string =>
  `${o.attr ? `${o.attr.name}=${o.attr.value}` : o.imageUid}|${o.valueName}|${o.popType}|${o.pop}`

/** Whether a layer lives on the base's own tree — the one the page's rename watcher knows about. */
export const sameTree = (o: GateOverlay, base: OverlayBase): boolean =>
  !o.attr && o.imageUid === base.imageUid && o.valueName === base.valueName && o.popType === base.popType

/** Whether a gate edit on the base's tree can change what a layer draws: a layer of that tree, or a pooled
 *  layer of the same segmentation and pop type, whose images may include the base's (its counts, and so
 *  the equal-cells cap, move with it). */
export const movesWithBase = (o: GateOverlay, base: OverlayBase): boolean =>
  sameTree(o, base) || (!!o.attr && o.valueName === base.valueName && o.popType === base.popType)

/** A chip names only what differs from the base (`new seg`, `movie B`, `new seg · /Kat-/cells`); the
 *  population alone when nothing else does. `popName`: how to name the population (default its path). */
export function overlayLabel(o: GateOverlay, base: OverlayBase, imageName: (uid: string) => string,
                             popName: string = o.pop): string {
  const parts: string[] = []
  if (o.attr) parts.push(o.attr.value)
  else if (o.imageUid !== base.imageUid) parts.push(imageName(o.imageUid))
  if (o.valueName !== base.valueName) parts.push(o.valueName)
  if (o.pop !== base.pop || !parts.length) parts.push(popName)
  return parts.join(' · ')
}

/** The full image · segmentation · population, for a chip's tooltip. */
export const overlayTip = (o: GateOverlay, imageName: (uid: string) => string): string =>
  `${o.attr ? `all images where ${o.attr.name} = ${o.attr.value}` : imageName(o.imageUid)} · ${o.valueName} · ${o.pop}`

/** What a pooled layer drew: how many images gave cells, the cap each was read at (`null` = all cells),
 *  and the cells in all. */
export interface PoolInfo { images: number; each: number | null; total: number }

/** `4 images × 1,203` (equal cells per image), or `4 images, 5,210 cells` (all cells). */
export const pooledLabel = (p: PoolInfo): string => {
  const imgs = `${p.images} image${p.images === 1 ? '' : 's'}`
  return p.each !== null ? `${imgs} × ${fmtCount(p.each)}` : `${imgs}, ${fmtCount(p.total)} cells`
}

/** The overlay chips, in draw order; a pooled layer's chip says what it drew once it has (`pooled`). The
 *  full labels are the CSV's population names; `short` ones are the plot's legend. */
export function overlayChips(list: readonly GateOverlay[], base: OverlayBase, imageName: (uid: string) => string,
                             pooled: (key: string) => PoolInfo | undefined = () => undefined,
                             opts: { short?: boolean; tracks?: boolean } = {}): ChipOption[] {
  // `short` (the plot's legend): a population by its name, climbing parents only where two layers clash —
  // the plots' legend labeller (`seriesPopLabels`: a track plot's `P/_tracked` reads P), the root by name
  const tracks = !!opts.tracks
  const names = opts.short ? seriesPopLabels(list.map(o => o.pop).filter(p => p !== 'root'), tracks) : null
  const popName = (p: string) => !names ? p : p === 'root' ? rootLabel(tracks) : names(p)
  return list.map(o => {
    const info = o.attr ? pooled(overlayKey(o)) : undefined
    return { value: overlayKey(o),
             label: overlayLabel(o, base, imageName, popName(o.pop)) + (info ? ` · ${pooledLabel(info)}` : ''),
             swatch: o.colour, tip: overlayTip(o, imageName) }
  })
}

/** A pooled layer's images: those of `images` in the attribute's group (`attrGroupOf`, the rule
 *  `image_attr_groups` applies), in their order. */
export const poolImages = (images: readonly { uid: string; attr?: Record<string, unknown> }[],
                           attr: { name: string; value: string }): string[] =>
  images.filter(im => attrGroupOf(im, [attr.name]) === attr.value).map(im => im.uid)

/** One pooled layer, read image by image: each image's population count first, then its cells capped
 *  at the smallest non-empty count (`equal`, decision 7: one big image must not drown the rest) or all
 *  of them, concatenated. An image that can't be read is left out and named in `failed`; an empty one
 *  gives nothing and does not set the cap (0 would mean no cap at all). */
export async function loadPooledLayer(
  uids: readonly string[], equal: boolean,
  io: { count: (uid: string) => Promise<number>; points: (uid: string, cap: number) => Promise<Float32Array> },
  why: (e: unknown) => string,
): Promise<{ points: Float32Array; info: PoolInfo; failed: { uid: string; reason: string }[] }> {
  const failed: { uid: string; reason: string }[] = []
  const counts = await Promise.allSettled(uids.map(u => io.count(u)))
  const live: string[] = [], ns: number[] = []
  counts.forEach((r, i) => {
    if (r.status === 'rejected') failed.push({ uid: uids[i], reason: why(r.reason) })
    else if (r.value > 0) { live.push(uids[i]); ns.push(r.value) }
  })
  const cap = equal && ns.length ? Math.min(...ns) : 0
  const read = await Promise.allSettled(live.map(u => io.points(u, cap)))
  const parts: Float32Array[] = []
  read.forEach((r, i) => {
    if (r.status === 'rejected') failed.push({ uid: live[i], reason: why(r.reason) })
    else parts.push(r.value)
  })
  const points = new Float32Array(parts.reduce((s, p) => s + p.length, 0))
  let at = 0
  for (const p of parts) { points.set(p, at); at += p.length }
  return { points, failed, info: { images: parts.length, each: equal ? cap : null, total: points.length / 2 } }
}

/** The population count query for one image of a pooled layer (`/api/gating/stats`). */
export const countQ = (projectUid: string, imageUid: string, o: GateOverlay): string =>
  `${idQ({ projectUid, imageUid, valueName: o.valueName, popType: o.popType })}&pop=${encodeURIComponent(o.pop)}`

/** The first palette colour no layer (nor a highlight, `taken`) uses yet; past the palette, round again. */
export function nextOverlayColour(list: readonly GateOverlay[], palette: readonly string[],
                                  taken: readonly string[] = []): string {
  const used = new Set([...list.map(o => o.colour.toLowerCase()), ...taken.map(c => c.toLowerCase())])
  return palette.find(c => !used.has(c.toLowerCase())) ?? palette[list.length % palette.length]
}

/** `list` with `o` added at the end (a layer already on the plot is not added twice). */
export function addOverlay(list: readonly GateOverlay[], o: GateOverlay): GateOverlay[] {
  return list.some(x => overlayKey(x) === overlayKey(o)) ? [...list] : [...list, o]
}

/** The layers in the chip strip's new order; a chip clicked off is gone. */
export function reorderOverlays(list: readonly GateOverlay[], keys: readonly string[]): GateOverlay[] {
  const by = new Map(list.map(o => [overlayKey(o), o]))
  return keys.flatMap(k => by.get(k) ?? [])
}

/** After a rename / delete on the BASE's tree: a same-tree layer follows its population (or goes with
 *  it); a layer of another tree is left alone — the watcher knows only the base tree, so a path match
 *  there would be a coincidence. Its own tree's rename shows as the layer's "not found" reason. */
export function remapOverlays(list: readonly GateOverlay[], base: OverlayBase,
                              remap: (path: string) => string | null): GateOverlay[] {
  return list.flatMap(o => {
    if (!sameTree(o, base) || o.pop === 'root') return [o]
    const p = remap(o.pop)
    return p === null ? [] : [p === o.pop ? o : { ...o, pop: p }]
  })
}

/** A layer's plotdata query: its own ids, the base plot's columns and EFFECTIVE transforms, and the
 *  base's ids as `ref`, with the panel's own flags (decision 2) — so base, highlights and layers are
 *  asked for the same way. */
export function layerQ(projectUid: string, base: RefIds, o: GateOverlay, xc: string, yc: string,
                       xs: TransformSpec, ys: TransformSpec, fromZero: boolean,
                       pool: { imageUid: string; cap: number } | null = null): string {
  // a pooled layer is read one image at a time (`pool.imageUid`), capped at `pool.cap` cells (> 0)
  const id: MontageId = { projectUid, imageUid: pool?.imageUid ?? o.imageUid, valueName: o.valueName, popType: o.popType }
  return plotQ(id, o.pop, xc, yc, xs, ys, fromZero, true, null, base) + (pool && pool.cap > 0 ? `&cap=${pool.cap}` : '')
}

/** The line under the chips naming each layer that could not be drawn, and why (the server's reason). */
export const skippedLine = (s: readonly { label: string; reason: string }[]): string =>
  s.map(x => `${x.label}: ${x.reason}`).join(' · ')
