/**
 * Card family registry — the config lookup `CardsPanelBase.vue` reads (BEHAVIOUR_CARDS_PLAN
 * Decision 2). Adding a new family (motifCards / hmmCards / …) later = one entry here plus a
 * ~30-line wrapper view that hands the family to `CardsPanelBase`.
 *
 * Every family shares filmstrip rendering, statScales, PDF export and the CanvasPanel wrap; the
 * config here supplies what varies — the endpoint, the request body shape, empty-state copy, the
 * footer stat-label transform. Detail-panel presentation (Cell / Motif / HMM), if any, is a slot
 * on the base — not part of the config.
 */

import type { CardFamily, CardFamilyContext } from './cardsPanel'
import { cardStatLabel } from '../../utils/measureGroups'

// Motif / HMM request shape for "show another example": `seeds: {cardPath: n}` (only non-zero
// entries; cell cards carry theirs per pop instead). Absent = every card on its medoid.
function seedsBody(ctx: CardFamilyContext): { seeds?: Record<string, number> } {
  const s = Object.fromEntries(Object.entries(ctx.seeds ?? {}).filter(([, v]) => v > 0))
  return Object.keys(s).length ? { seeds: s } : {}
}

// Cell cards — one card per trackclust pop the manager ticks. `valueName` is omitted so the server
// derives it from `cluster_run_anchor(suffix)` on the root image (cell_cards_api.jl). On a set view
// `setUid` + `imageUids` go too, so the server roots on the set-order first image — the heatmap and
// cluster map's anchor — and the cards read their run, not the view's first image's. The footer strips the `live.track.`
// prefix so the compact row reads "speed", "straightness" — not the fully-qualified name.
export const cellFamily: CardFamily = {
  id: 'cell',
  title: 'Cell cards',
  endpoint: '/api/cell_cards',
  buildRequestBody: ctx => ({
    projectUid: ctx.projectUid,
    rootUid: ctx.rootUid,
    ...(ctx.setUid ? { setUid: ctx.setUid, imageUids: ctx.imageUids ?? [] } : {}),
    suffix: ctx.suffix,
    pops: ctx.shownPops.map(p => ({ path: p.path, clusterIds: p.clusterIds,
                                    ...(ctx.seeds?.[p.path] ? { seed: ctx.seeds[p.path] } : {}) })),
    maxPx: ctx.maxPx,
    padPx: ctx.padPx,
  }),
  emptyNoRoot: 'Select an image.',
  emptyNoSuffix: 'No clustering run in context.',
  emptyNoShownPops: 'Tick one or more track clusters in the panel on the right.',
  footerStatLabel: cardStatLabel,
  reshuffle: true,
}

// Motif cards — one card per motif class discovered server-side in the image's cells h5ad. No rail
// picker today (BEHAVIOUR_CARDS_PLAN Decision 6 re-scoped 2026-09-20: motif classes are h5ad obs
// values, not populations). The panel exposes a segmentation picker whose options come back in
// `CardsResponse.availableValueNames`; the picked name is forwarded here as `ctx.valueName`, so a
// user with multiple motif-having segmentations (B, T on a co-imaged spleen) can switch.
// Footer stats: `live.cell.speed` / `live.cell.angle` medians + `motif.distance`, labelled by
// `cardStatLabel` (a cell measure in words: "Speed" / "Angle").
export const motifFamily: CardFamily = {
  id: 'motif',
  title: 'Motif cards',
  endpoint: '/api/motif_cards',
  requireSuffix: false,
  requireShownPops: false,
  buildRequestBody: ctx => ({
    projectUid: ctx.projectUid,
    rootUid: ctx.rootUid,
    ...(ctx.valueName ? { valueName: ctx.valueName } : {}),
    ...seedsBody(ctx),
    maxPx: ctx.maxPx,
    padPx: ctx.padPx,
  }),
  emptyNoRoot: 'Select an image.',
  footerStatLabel: cardStatLabel,
  reshuffle: true,
}

// HMM state cards — one card per HMM state value on a chosen `live.cell.hmm.state.<measure>`
// column of a chosen segmentation. Same server-discovery pattern as motif cards but with two
// pickers (segmentation + hmm column). Medoid = the state-run whose owning track spends the
// largest fraction of its life in this state (Fig 4c, BEHAVIOUR_CARDS_PLAN Decision 3).
export const hmmStateFamily: CardFamily = {
  id: 'hmm_state',
  title: 'HMM state cards',
  endpoint: '/api/hmm_state_cards',
  requireSuffix: false,
  requireShownPops: false,
  buildRequestBody: ctx => ({
    projectUid: ctx.projectUid,
    rootUid: ctx.rootUid,
    ...(ctx.valueName ? { valueName: ctx.valueName } : {}),
    ...(ctx.hmmCol   ? { hmmCol:    ctx.hmmCol   } : {}),
    ...seedsBody(ctx),
    maxPx: ctx.maxPx,
    padPx: ctx.padPx,
  }),
  emptyNoRoot: 'Select an image.',
  // Strip the well-known prefix so a compact footer row reads "speed" / "angle" — mirroring the
  // motif family's transform.
  footerStatLabel: cardStatLabel,
  reshuffle: true,
}

/** Every registered family, keyed by id. `CARD_FAMILIES.cell === cellFamily`. */
export const CARD_FAMILIES: Record<string, CardFamily> = {
  cell: cellFamily,
  motif: motifFamily,
  hmm_state: hmmStateFamily,
}
