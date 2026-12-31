/**
 * Cards panel payload contract — shared shape for `cellCards` / `motifCards` / `hmmCards`
 * (`docs/todo/BEHAVIOUR_CARDS_PLAN.md`). Mirror of `api/src/behaviour_cards.jl` +
 * `api/src/cell_cards_api.jl` (and, later, `motif_cards.jl` + `hmm_state_cards.jl`).
 *
 * A card is one entity (trackclust pop / motif class / HMM state) rendered as a filmstrip of that
 * entity's MEDOID over its frame range, with a stats footer. Cards are pool-shaped from day one
 * (`CELL_CARDS_PLAN` Decision 0): the run's pool = `partOf` (multi-image) × co-clustered
 * value_names (multi-segmentation). A pool of 1 is still a pool. The medoid resolves to a single
 * `(uid, value_name, track_id)` triple; the card's image comes from that image, its trace from
 * that value_name's `pop_df`.
 *
 * This file is TYPES ONLY — no runtime, no imports. The Julia side owns the encoding; the frontend
 * owns the rendering; both sides must move together when a field changes.
 */

/** One member of the clustering run's pool. `value_name` is a segmentation label (e.g. "B", "T"). */
export interface PoolMember {
  uid: string
  value_name: string
}

/** 5-number summary for one measure on one pop — the box + whiskers of a mini-boxplot. */
export interface CardStat {
  /** Canonical `live.track.*` name — e.g. `"speed"`, `"straightness"`. */
  name: string
  /** Raw min (whisker low), q25 (box low), median (line), q75 (box high), max (whisker high). */
  min: number
  q25: number
  median: number
  q75: number
  max: number
}

/** Reference to one PNG in the board-assets sidecar (served via `/api/board-assets/{asset_id}`). */
export interface CardFrame {
  /** Frame index in the medoid track's image. */
  t: number
  asset_id: string
  /**
   * Frame time in seconds (frame × TimeIncrement). Present only when the medoid's image RECORDS a
   * time increment; absent when only frame index is meaningful (the FE falls back to "t=N"). See
   * `img_physical_sizes` / `img_scale_axes` — the same discipline `pop_df(centroids=:physical)` uses.
   */
  t_s?: number
}

/** The medoid cell for one card. `frames = [t0, t1]` is the medoid track's inclusive frame span. */
export interface CardMedoid extends PoolMember {
  track_id: number
  frames: [number, number]
}

/** One card = one trackclust pop. `name`, `path`, `colour` come straight from the pop. */
export interface Card {
  /** Pop path — the population manager's tree address (e.g. `"/Population 1"`). */
  path: string
  /** Pop display name. Renames flow through unchanged. */
  name: string
  /** Pop colour, hex (`"#RRGGBB"`). Also the trace colour baked into the frames server-side. */
  colour: string
  /** Cluster-membership count over the FULL pool. Small pops (n<10) still render; the card notes n. */
  n: number
  medoid: CardMedoid
  filmstrip: CardFrame[]
  stats: CardStat[]
}

/** `POST /api/cell_cards` response. `pool` echoes what the backend expanded from the run's sidecar. */
export interface CardsResponse {
  pool: PoolMember[]
  cards: Card[]
  /**
   * Per-measure pool-wide `[globalMin, globalMax]` across EVERY card in this response — the shared
   * scale each measure's mini-boxplot draws against so a box's position is comparable card-to-card.
   * Absent for measures that appear on no card. Same ends the boxes use (raw min/max, no Tukey clip).
   */
  statScales: Record<string, [number, number]>
  /**
   * Present on families whose value_name is server-discovered (motifCards / hmmCards): every
   * segmentation on the image whose h5ad carries the family's marker column (`motif.class` /
   * `live.cell.hmm.state.*`). Feeds the panel's segmentation picker. Absent for cellCards (its
   * value_names come from the clustering-run sidecar, not from an obs-column scan).
   */
  availableValueNames?: string[]
  /**
   * The value_name the server actually rendered. Echoed back so the picker's state can converge on
   * whatever the server picked when the request omitted `valueName`.
   */
  valueName?: string
  /**
   * hmmCards-only: eligible HMM state columns on the resolved `valueName`, plus the one the server
   * actually rendered. Same echo-back discipline as `availableValueNames` / `valueName`.
   */
  availableHmmCols?: string[]
  hmmCol?: string
}

/** `POST /api/cell_cards` request. `root_uid` is the image the analysis board was opened from. */
export interface CardsRequest {
  root_uid: string
  value_name: string
  /** The clustering run's suffix — column is `clusters.{suffix}`. */
  cluster_col: string
  /** Which pops to render, and which cluster ids each maps to (usually one). */
  pops: Array<{ path: string; cluster_ids: number[] }>
  /** Same viewer state `ImageStripView` captures — channels, LUT, per-image resolution. */
  view_state: unknown
}

// ─────────────────────────────────────────────────────────────────────────────
// CardFamily — the family configuration `CardsPanelBase.vue` reads
// (`BEHAVIOUR_CARDS_PLAN.md` Decision 2).
//
// Every family is one entry in `cardFamilies.ts`. Adding a fourth family (region cards,
// spatial-neighbourhood cards, …) later = one entry there, not a new panel component.
// ─────────────────────────────────────────────────────────────────────────────

/** Shown-pop shape the panel is called with — one entry per ticked row on the rail. */
export interface ShownPop {
  path: string
  name: string
  colour: string
  clusterIds: number[]
  /** picked before its clustering was re-run (`shownPopsStale`) */
  stale?: boolean
}

/** Everything the family's `buildRequestBody` gets to see when composing the POST body. */
export interface CardFamilyContext {
  projectUid: string
  rootUid: string
  /**
   * A set view's set + its images. A family whose run is set-wide (cellCards) sends both so the
   * server roots on the set-order first image — the heatmap / cluster map's anchor — not `rootUid`
   * (the view's own first image). Null / absent on a single-image view.
   */
  setUid?: string | null
  imageUids?: string[]
  suffix: string
  shownPops: ShownPop[]
  maxPx: number
  padPx: number
  /**
   * The panel's picked segmentation for families that expose a picker (motifCards / hmmCards).
   * Empty string on first mount — the server auto-picks and echoes its choice back in
   * `CardsResponse.valueName`; the panel's picker then converges on that.
   */
  valueName?: string
  /**
   * hmmCards-only: the picked HMM state column (`live.cell.hmm.state.<measure>`). Same server-
   * discovery + echo dance as `valueName`.
   */
  hmmCol?: string
  /**
   * Reshuffle families only: per-card example seed, keyed by card `path`. 0 / absent = the medoid;
   * n > 0 = the n-th other near-centre example (`medoid_track` in app/src/cell_cards.jl).
   */
  seeds?: Record<string, number>
}

/** One card family's configuration. The base panel knows *nothing* family-specific. */
export interface CardFamily {
  /** Registry key — matches the view id in `interactiveViews.ts` / `clusterPanels.ts`. */
  id: 'cell' | 'motif' | 'hmm_state'
  /*
    Adding a new family: one entry in `cardFamilies.ts` + a ~20-line wrapper view (see
    MotifCardsView / HmmStateCardsView for the shape).
  */
  /** Panel title (`CanvasPanel`'s title prop). */
  title: string
  /** POST endpoint. Response shape is `CardsResponse` — same for every family. */
  endpoint: string
  /** Compose the POST body from the context. */
  buildRequestBody: (ctx: CardFamilyContext) => object
  /** Empty-state copy — surfaced when the panel can't render yet. */
  emptyNoRoot: string       // no image selected
  emptyNoSuffix?: string    // suffix absent — only meaningful for families that need one (cellCards)
  emptyNoShownPops?: string // rail has nothing ticked — only meaningful when `requireShownPops`
  /**
   * When true (default), the panel gates the fetch on non-empty `shownPops` — cellCards requires
   * the user to tick pops on the rail before it can render. When false (motif/HMM cards), the
   * server discovers what to render from the h5ad itself, so no rail selection is needed.
   */
  requireShownPops?: boolean
  /** When true (default), the panel gates the fetch on a non-empty `suffix` (clustering runs). */
  requireSuffix?: boolean
  /**
   * Optional: transform a stat name for display in the compact footer row (the ~6-row
   * mini-boxplot table on each card). Defaults to identity. cellCards strips `live.track.`.
   */
  footerStatLabel?: (name: string) => string
  /**
   * When true, cards offer "show another example": the panel keeps a per-card seed in its state and
   * `buildRequestBody` forwards it (`ctx.seeds`). Only families whose endpoint honours a seed.
   */
  reshuffle?: boolean
}
