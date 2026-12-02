// ── Brick atlas layout math ────────────────────────────────────────────────────────
//
// Concepts adapted from Kiln (github.com/mpanknin/kiln-render — MIT; ideas only, no imported
// code) — the atlas is one physical 3D texture partitioned into fixed-size brick slots. This
// module carries the LAYOUT half (sizing, capacity, budget checks); the residency policy lives
// in `pageTable.ts` and the WebGPU-side `writeTexture` / `createTexture` lands in P2
// (`lib/webgpu/brickAtlasTexture.ts`).
//
// See docs/todo/KILN_BRICK_PLAN.md → Decisions 2 (brick shape), 3 (r8uint / r16uint) and
// Atlas sizing table (SispLk / 35uedD, both nZ=4, uint8).
//
// Multi-atlas support (docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md): `pickAtlasLayout` now returns
// an array of up to `MAX_ATLASES` homogeneous layouts. See that plan's Decisions 1
// (MAX_ATLASES=4), 3 (homogeneous), 4 (sizer per atlas then divide).

/** Multi-atlas ceiling. Shader binds a fixed-size `binding_array<T, MAX_ATLASES>` in Phase 3;
 *  growing past 4 needs a WGSL change, not a config bump. See
 *  `docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md` → Decision 1. */
export const MAX_ATLASES = 4

/** Atlas dimensions: brick size in voxels + number of slots along each axis. VRAM budget is
 *  implied by the product of these two (times bytes-per-voxel × channels-per-brick). */
export interface AtlasLayout {
  /** Voxels along each brick edge. Cuboid, not necessarily a cube — a thin-Z store (SispLk,
   *  nZ=4) collapses brickSizeVox[2] to `nZ` (Decision 2), tiling only in XY at that level. */
  brickSizeVox: readonly [number, number, number]
  /** Number of slots along each atlas axis. `slotCount * brickSize` is the physical texture
   *  size — must satisfy `< maxTextureDimension3D` on every axis. */
  atlasSlotCounts: readonly [number, number, number]
  /** Bytes per voxel per channel — `1` for `r8uint`, `2` for `r16uint`. Locked by the store's
   *  dtype (Decision 3). */
  bytesPerVoxel: number
  /** Number of channels stacked into each brick's z-column (Decision 4, N-channel WGSL). */
  channelsPerBrick: number
}

/** Physical atlas dimensions in voxels — what `createTexture({ size: ... })` needs. */
export function atlasTextureSize(layout: AtlasLayout): [number, number, number] {
  const [bx, by, bz] = layout.brickSizeVox
  const [nx, ny, nz] = layout.atlasSlotCounts
  // Channels are stacked along Z inside a brick (Decision 4), so the physical texture's Z axis
  // is `brickZ * nc * atlasSlotZ`. Same convention as the flat-atlas 3D texture in
  // `volumeRenderer.ts` — the WGSL sampler reads `.r` at `(x, y, z + c*brickZ)`.
  return [bx * nx, by * ny, bz * layout.channelsPerBrick * nz]
}

/** Total VRAM this atlas will occupy — must be checked against `maxBufferSize` before creation.
 *  (WebGPU treats a texture's storage as a linear buffer for size-limit purposes.) */
export function atlasVramBytes(layout: AtlasLayout): number {
  const [dx, dy, dz] = atlasTextureSize(layout)
  return dx * dy * dz * layout.bytesPerVoxel
}

/** How many virtual bricks the atlas can hold at once — the ceiling the page table's `capacity`
 *  should equal. Product of the three slot counts. */
export function atlasSlotCapacity(layout: AtlasLayout): number {
  const [nx, ny, nz] = layout.atlasSlotCounts
  return nx * ny * nz
}

/** GPU limits observed on the device. `maxTextureDimension3D` and `maxBufferSize` are the two
 *  numbers that gate atlas geometry; both come from `device.limits`. */
export interface DeviceLimits {
  maxTextureDimension3D: number
  maxBufferSize: number
}

/**
 * Why a layout is unusable, or `null` if it fits. Never throws — this is the guard the atlas
 * constructor calls BEFORE `createTexture`, and it has to return a diagnostic string the caller
 * can surface (`ViewerWindow.vue`'s error toast), not a stack trace.
 *
 * Two failure modes:
 *   1. A texture axis exceeds `maxTextureDimension3D` → `createTexture` throws with a message
 *      the browser buries; catch it here.
 *   2. Total bytes exceed `maxBufferSize` → allocation fails silently on some drivers, or the
 *      page renders black with no error (measured on the flat atlas — WEB_VIEWER_PLAN.md
 *      Decision 3 exists for exactly this reason).
 */
export function validateAtlasLayout(
  layout: AtlasLayout,
  limits: DeviceLimits,
): string | null {
  const [dx, dy, dz] = atlasTextureSize(layout)
  const maxAxis = Math.max(dx, dy, dz)
  if (maxAxis > limits.maxTextureDimension3D) {
    return `atlas texture axis ${maxAxis} exceeds maxTextureDimension3D=${limits.maxTextureDimension3D}`
  }
  const bytes = atlasVramBytes(layout)
  if (bytes > limits.maxBufferSize) {
    return `atlas VRAM ${bytes} bytes exceeds maxBufferSize=${limits.maxBufferSize}`
  }
  if (layout.brickSizeVox.some(v => !Number.isInteger(v) || v <= 0)) {
    return `brickSizeVox must be positive integers, got ${JSON.stringify(layout.brickSizeVox)}`
  }
  if (layout.atlasSlotCounts.some(v => !Number.isInteger(v) || v <= 0)) {
    return `atlasSlotCounts must be positive integers, got ${JSON.stringify(layout.atlasSlotCounts)}`
  }
  if (layout.bytesPerVoxel !== 1 && layout.bytesPerVoxel !== 2) {
    return `bytesPerVoxel must be 1 (r8uint) or 2 (r16uint), got ${layout.bytesPerVoxel}`
  }
  if (!Number.isInteger(layout.channelsPerBrick) || layout.channelsPerBrick <= 0) {
    return `channelsPerBrick must be a positive integer, got ${layout.channelsPerBrick}`
  }
  return null
}

/**
 * Does an existing atlas satisfy a new layout request? True only if EVERY sizing decision
 * matches — brick shape, slot counts, dtype, channel count. Any mismatch (a level swap that
 * changes the channel count, a store swap that changes bpv) forces a fresh atlas.
 *
 * Same reuse-check discipline as `tileRenderer.ts:298-301`, plus the dtype guard from #684 —
 * the flat atlas caught a "byte length should be a multiple of 2" precisely because it
 * skipped this check.
 */
export function canReuseAtlas(current: AtlasLayout, next: AtlasLayout): boolean {
  return (
    current.brickSizeVox[0] === next.brickSizeVox[0] &&
    current.brickSizeVox[1] === next.brickSizeVox[1] &&
    current.brickSizeVox[2] === next.brickSizeVox[2] &&
    current.atlasSlotCounts[0] === next.atlasSlotCounts[0] &&
    current.atlasSlotCounts[1] === next.atlasSlotCounts[1] &&
    current.atlasSlotCounts[2] === next.atlasSlotCounts[2] &&
    current.bytesPerVoxel === next.bytesPerVoxel &&
    current.channelsPerBrick === next.channelsPerBrick
  )
}

/**
 * True iff two atlas ARRAYS can be reused for the same source — length must match AND every
 * paired layout must satisfy `canReuseAtlas`. Multi-atlas sizing (WEBGPU_MULTI_ATLAS_PLAN.md
 * Decision 3) requires homogeneity, so pairwise checking captures the whole contract.
 *
 * A level swap that changes N drops all atlases, same as a swap that changes any single field.
 */
export function canReuseAtlases(current: readonly AtlasLayout[], next: readonly AtlasLayout[]): boolean {
  if (current.length !== next.length) return false
  for (let i = 0; i < current.length; i++) {
    if (!canReuseAtlas(current[i], next[i])) return false
  }
  return true
}

/** How many atlases a budget splits into: `ceil(budget / maxBufferSize)`, except that a budget
 *  within 1 % over a multiple stays at that multiple — Chromium reports `maxBufferSize` as
 *  2³² − 4, and a "4 GB" pick must not become two 2 GB atlases. Shared with the cache chips'
 *  atlas-count label so the two can't disagree. */
export function atlasCountForBudget(budget: number, maxBufferSize: number): number {
  if (budget <= 0 || maxBufferSize <= 0) return 1
  return Math.max(1, Math.ceil(budget / maxBufferSize - 0.01))
}

/**
 * Pick an array of atlas layouts for a given store, targeting a total VRAM budget. See
 * `docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md` → Decisions 3 (homogeneous atlases) + 4 (sizer per
 * atlas, then divide).
 *
 * Multi-atlas: sizes ONE atlas at `vramBudgetBytes / ceil(vramBudgetBytes / maxBufferSize)` with
 * the existing per-atlas sizer, then divides the total budget by that atlas's byte size to compute N.
 * Capped at `min(maxAtlases, MAX_ATLASES)`. Homogeneous by construction — every returned layout
 * is the same per-atlas layout, so a single `perAtlasCapacity` fully describes the array
 * (Decision 3).
 *
 * `maxAtlases` is the RUNTIME cap the caller has authority over — the renderer passes `1` when
 * `probeBindingArraySupport(device)` returns false (Decision 6 fallback: shader can't sample past
 * `[0]`, so allocating more atlases would land bricks in unrendered textures). Defaults to
 * `MAX_ATLASES` for callers who don't care (tests, tooling).
 *
 * Returns `null` if even one atlas doesn't fit. The array is never empty on success.
 *
 * `maskBytesPerVoxel` reserves room for a label atlas beside every intensity atlas (`LABEL_BPV` when
 * the image has a mask, 0 otherwise). The label atlases share the intensity layout, so they cost
 * `maskBytesPerVoxel` per brick voxel on top, and the budget is the TOTAL — otherwise a mask adds half
 * again to a 4-channel u16 image's budget.
 */
export function pickAtlasLayout(
  brickSizeVox: readonly [number, number, number],
  bytesPerVoxel: number,
  channelsPerBrick: number,
  vramBudgetBytes: number,
  limits: DeviceLimits,
  maxAtlases: number = MAX_ATLASES,
  maskBytesPerVoxel = 0,
): AtlasLayout[] | null {
  const brickVox = brickSizeVox[0] * brickSizeVox[1] * brickSizeVox[2]
  const intensityBrickBytes = brickVox * channelsPerBrick * bytesPerVoxel
  const oneBrickBytes = intensityBrickBytes + brickVox * maskBytesPerVoxel
  if (oneBrickBytes > vramBudgetBytes) return null

  // One atlas is capped at maxBufferSize — Chromium/Dawn caps every texture's storage regardless
  // of card VRAM. Anything past that ceiling is what multi-atlas is FOR: the budget is split
  // evenly over as many atlases as it takes (WEBGPU_MULTI_ATLAS_PLAN.md → Decision 4). The cap is
  // per TEXTURE, so it bounds the intensity atlas alone; the mask atlas is smaller than it.
  const nCap = Math.max(1, Math.min(MAX_ATLASES, Math.floor(maxAtlases)))
  const nWanted = Math.min(nCap, atlasCountForBudget(vramBudgetBytes, limits.maxBufferSize))
  const perAtlasBudget = Math.floor(vramBudgetBytes / nWanted)
  const budgetSlots = Math.min(Math.floor(perAtlasBudget / oneBrickBytes),
                               Math.floor(limits.maxBufferSize / intensityBrickBytes))
  if (budgetSlots < 1) return null

  // Per-axis caps from `maxTextureDimension3D`. Bricks pack channels along Z inside the atlas
  // texture, so nz's cap divides through `channelsPerBrick` as well.
  const maxXperAxis = Math.floor(limits.maxTextureDimension3D / brickSizeVox[0])
  const maxYperAxis = Math.floor(limits.maxTextureDimension3D / brickSizeVox[1])
  const maxZperAxis = Math.floor(limits.maxTextureDimension3D /
                                  (brickSizeVox[2] * channelsPerBrick))
  if (maxXperAxis < 1 || maxYperAxis < 1 || maxZperAxis < 1) return null

  // Maximise slot count under budget + axis caps. Previously the sizer targeted a square nx×ny
  // and picked nz from the remainder — Dml3RG at cacheMB=2048 landed on 16×16×1=256 slots against
  // 442 budget-allowed (58%), causing the "wanted > atlas" thrash observed 2026-09-02. The
  // brute-force sweep here is cheap (worst case ~3300 candidates at maxDim=2048/brick=128) and
  // deterministic. Tie-break prefers the more-square nx×ny for readable residency maps.
  let best: { nx: number; ny: number; nz: number } | null = null
  let bestCount = 0
  let bestSquareDelta = Infinity
  for (let nz = 1; nz <= maxZperAxis; nz++) {
    if (nz > budgetSlots) break
    for (let ny = 1; ny <= maxYperAxis; ny++) {
      if (nz * ny > budgetSlots) break
      const nxCap = Math.min(maxXperAxis, Math.floor(budgetSlots / (nz * ny)))
      if (nxCap < 1) continue
      const nx = nxCap
      const slots = nx * ny * nz
      const squareDelta = Math.abs(nx - ny)
      // Tiebreak order: (1) more slots, (2) SMALLER nz — a thin-Z store's atlas texture stays
      // shallow, preserves cache-line-friendly xy walks (SispLk, KILN_BRICK_PLAN #635-#644),
      // and keeps `atlasTextureSize`'s z axis room to spare, (3) more-square nx×ny for readable
      // residency maps.
      const better = slots > bestCount
        || (slots === bestCount && best !== null && nz < best.nz)
        || (slots === bestCount && best !== null && nz === best.nz && squareDelta < bestSquareDelta)
      if (better) {
        best = { nx, ny, nz }
        bestCount = slots
        bestSquareDelta = squareDelta
      }
    }
  }
  if (best === null) return null

  const layout: AtlasLayout = {
    brickSizeVox,
    atlasSlotCounts: [best.nx, best.ny, best.nz] as const,
    bytesPerVoxel,
    channelsPerBrick,
  }
  if (validateAtlasLayout(layout, limits) !== null) return null
  // Multi-atlas: divide the caller's total budget by the per-atlas byte size. Cap at
  // MAX_ATLASES; a ragged tail rounds down (Decision 3 forbids heterogeneous sizes, so any
  // unused remainder is by design). When a caller asks for less than one atlas' worth of
  // budget past the first (`nAtlases = 1`), N=1 → behaviour identical to Phase 1.
  const perAtlasBytes = atlasVramBytes(layout) * oneBrickBytes / intensityBrickBytes
  const nAtlases = Math.max(1, Math.min(nCap, Math.floor(vramBudgetBytes / perAtlasBytes)))
  const layouts: AtlasLayout[] = []
  for (let i = 0; i < nAtlases; i++) layouts.push(layout)
  return layouts
}
