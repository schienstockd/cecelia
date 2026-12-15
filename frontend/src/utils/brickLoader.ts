// ── Brick loader — VirtualBrick → slab URL → shape guard → payload ──────────────────
//
// The brick-atlas viewer's data source is `/api/viewer/slab` with the P0.5 `cTo` extension —
// one request per brick returns ALL channels stacked along Z (KILN_BRICK_PLAN.md → Decision 7).
// This module is the pure-logic half: URL construction and the shape guard, both testable
// without a fetch. The runtime `fetchBrick` at the bottom is a thin wrapper the caller drives.
//
// See docs/todo/KILN_BRICK_PLAN.md → Phase P3.

import { slabUrl, type ViewerMeta, type SlabQuery } from './volumeViewer'
import type { VirtualBrick } from './pageTable'
import type { BrickPayloadRing, BrickPayloadLease } from './brickPayloadRing'
import { drainResponseIntoBuffer } from './brickPayloadRing'
import { maskStoreQuery, type MaskStore } from './viewerLabels'
import { apiFetch } from './api'

/** Shape of a `cTo`-carrying slab response, parsed from `X-Slab-Shape: nc,nz,ny,nx`. */
export interface BrickSlabShape {
  nc: number
  nz: number
  ny: number
  nx: number
}

/**
 * Parse the 4-tuple `X-Slab-Shape` header the server emits when `cTo` is present. Returns
 * `null` on any parse failure — an absent or malformed header means the request went to the
 * scalar-c code path (route bug on the caller's side), and the shape guard treats that as an
 * error rather than falling back to a 3-tuple parse silently.
 */
export function parseBrickSlabShape(header: string | null): BrickSlabShape | null {
  if (!header) return null
  const n = header.split(',').map(s => Number(s.trim()))
  if (n.length !== 4 || n.some(v => !Number.isFinite(v) || v <= 0)) return null
  return { nc: n[0], nz: n[1], ny: n[2], nx: n[3] }
}

/**
 * Voxel-space bounds of one brick at one level, given brick size in voxels. `bx`/`by`/`bz`
 * from `VirtualBrick` are in BRICK units — brick (2, 3, 0) at brick size [128, 128, 4] covers
 * voxels `x=256..383, y=384..511, z=0..3` at the LEVEL's resolution (not L0's).
 */
export interface BrickBounds {
  xLo: number
  xHi: number       // inclusive
  yLo: number
  yHi: number
  zLo: number
  zHi: number
}

export function brickBounds(
  brick: VirtualBrick,
  brickSizeVox: readonly [number, number, number],
): BrickBounds {
  const [bx, by, bz] = brickSizeVox
  return {
    xLo: brick.bx * bx,
    xHi: brick.bx * bx + bx - 1,
    yLo: brick.by * by,
    yHi: brick.by * by + by - 1,
    zLo: brick.bz * bz,
    zHi: brick.bz * bz + bz - 1,
  }
}

/**
 * Build a slab URL for one brick × all channels. `nC` comes from `meta.nC` — the caller passes
 * it explicitly because a store's channel count is fixed for the atlas's lifetime and passing
 * it every call catches a stale reference at the type level.
 *
 * The server clamps out-of-range bounds (e.g. an edge brick that hangs off the store), so an
 * atlas built for a padded grid still gets valid bytes back for the interior part of the edge
 * brick. The shape guard below then rejects a payload that came back smaller than expected —
 * which is the atlas's cue to write a shorter row and pad the rest with zeros.
 */
export function brickSlabQuery(
  base: { projectUid: string; imageUid: string; valueName?: string; enc?: 'identity' | 'zstd'; rev?: string },
  brick: VirtualBrick,
  nC: number,
  brickSizeVox: readonly [number, number, number],
  zOffset: number = 0,
): SlabQuery {
  const b = brickBounds(brick, brickSizeVox)
  return {
    projectUid: base.projectUid,
    imageUid: base.imageUid,
    valueName: base.valueName,
    enc: base.enc,
    t: brick.t,
    c: 0,
    cTo: nC - 1,
    x: b.xLo,
    xTo: b.xHi,
    y: b.yLo,
    yTo: b.yHi,
    // zOffset is the FIRST plane the viewer is looking at — 0 in an uncropped volume view, but
    // in plane mode it's the currently-shown plane (`zPlane.value`), and in a cropped 3D view
    // it's `zRange[0]`. The brick's `bz` is relative to that origin, so a brick at bz=0 with
    // brickZ=1 in plane mode fetches ONE plane, the user's plane — not plane 0 of the store.
    z: b.zLo + zOffset,
    zTo: b.zHi + zOffset,
    level: brick.level,
    // `rev` is BrickSource.rev — bumped on a same-store rewrite. Threads into the slab URL as `_r`
    // so the browser HTTP cache invalidates alongside the client-side atlas.
    rev: base.rev,
  }
}

export function brickSlabUrl(
  base: { projectUid: string; imageUid: string; valueName?: string; enc?: 'identity' | 'zstd'; rev?: string },
  brick: VirtualBrick,
  nC: number,
  brickSizeVox: readonly [number, number, number],
  zOffset: number = 0,
): string {
  return slabUrl(brickSlabQuery(base, brick, nC, brickSizeVox, zOffset))
}

/**
 * URL for one label brick — `/api/viewer/slab?labels=<name>` at the same (x, y, z, t) box the
 * image brick covers. Label stores have no channel axis, so the bytes come out the same whether
 * `cTo` is set or not — but the server's `X-Slab-Shape` header shape depends on it: scalar `c`
 * emits the 3-tuple `nz,ny,nx`, a range emits the 4-tuple `nc,nz,ny,nx`. `fetchLabelBrick` reuses
 * the brick-atlas parser (`parseBrickSlabShape`, 4-tuple only), so `cTo: 0` is what makes the
 * header parse — without it, every label brick silently drops on the shape guard.
 */
export function brickLabelSlabUrl(
  base: { projectUid: string; imageUid: string; enc?: 'identity' | 'zstd'; rev?: string; labelRev?: string
          labelStore?: MaskStore; labelStoreId?: number; liveSince?: string; scratchSession?: string
          labelFiles?: readonly string[] },
  labelName: string,
  brick: VirtualBrick,
  brickSizeVox: readonly [number, number, number],
  zOffset: number = 0,
): string {
  const b = brickBounds(brick, brickSizeVox)
  return slabUrl({
    projectUid: base.projectUid,
    imageUid: base.imageUid,
    labels: labelName,
    enc: base.enc,
    t: brick.t,
    c: 0,
    cTo: 0,
    x: b.xLo,
    xTo: b.xHi,
    y: b.yLo,
    yTo: b.yHi,
    z: b.zLo + zOffset,
    zTo: b.zHi + zOffset,
    level: brick.level,
    rev: base.labelRev ?? base.rev,   // the mask's own stamp: a mask rewrite busts only the mask
    ...maskStoreQuery(base.labelStore, base.labelStoreId, base.liveSince, base.scratchSession),
    labelFiles: base.labelFiles,
  })
}

/** Fetch one label brick. Shape guard: nc must be 1 (labels are single-plane), nz must match,
 *  nx/ny may be smaller when the server clamped an edge brick. Returns null on any failure so a
 *  missed label brick leaves the shader drawing intensity without labels rather than crashing.
 *
 *  Returns bytes as `Uint8Array` (view over a fresh ArrayBuffer) — same shape as `fetchBrick`
 *  so both paths hand `padBrickPayload` and `writeTexture` the same type. The label path does
 *  NOT use the U3 payload ring: label bricks are small (u32 × single channel), the write path
 *  is per-slot not per-tick, and one ring per atlas is simpler than two. */
export async function fetchLabelBrick(
  url: string,
  expectedBrickSize: readonly [number, number, number],
  signal?: AbortSignal,
): Promise<{ bytes: Uint8Array; shape: BrickSlabShape } | null> {
  let res: Response
  // `quiet`: a viewport loads hundreds of bricks; a failure is a missing brick, not a rail line each.
  try { res = await apiFetch(url, { signal, quiet: true }) } catch { return null }
  const header = res.headers.get('X-Slab-Shape')
  const shape = parseBrickSlabShape(header)
  if (!shape) return null
  // A body that fails mid-stream (abort, connection reset) is a failure like any other: `null`, never
  // a throw — the caller's bookkeeping lives in `.then`, so a rejection leaves its in-flight entry held.
  let buf: ArrayBuffer
  try { buf = await res.arrayBuffer() } catch { return null }
  // Labels are always u32 ids -- 4 bytes/voxel, nc=1. Skip brickShapeError (which is
  // channel-aware) and roll a smaller check inline.
  const [ebx, eby, ebz] = expectedBrickSize
  if (shape.nc !== 1) return null
  if (shape.nx > ebx || shape.ny > eby || shape.nz > ebz) return null
  const want = shape.nc * shape.nz * shape.ny * shape.nx * 4
  if (buf.byteLength !== want) return null
  return { bytes: new Uint8Array(buf), shape }
}

/**
 * Why a response cannot be uploaded to the atlas, or `null` when it can. Same shape as
 * `slabShapeError` in `volumeViewer.ts` — a truncated body or mis-shaped header uploads
 * without complaint and renders a plausible-looking image of the wrong thing.
 *
 * `expectedNC` = `channelsPerBrick` from the atlas layout. `expectedBrickSize` = the layout's
 * `brickSizeVox`. Edge bricks are shorter than the interior — pass the ACTUAL size the server
 * clamped to via `expectedBrickSize`, not the layout's full size, if the caller knows.
 */
export function brickShapeError(
  header: string | null,
  byteLength: number,
  bytesPerVoxel: number,
  expectedNC: number,
  expectedBrickSize: readonly [number, number, number],
): string | null {
  const shape = parseBrickSlabShape(header)
  if (!shape) return 'Brick response carried no 4-tuple X-Slab-Shape header (need nc,nz,ny,nx)'
  const [ebx, eby, ebz] = expectedBrickSize
  // Edge bricks: the server clamps `xTo`/`yTo`/`zTo` to the store's bounds, so an edge brick comes
  // back shorter than the interior on ANY of x, y, z. The caller pads the payload to full brick
  // size before writeTexture — the padded voxels are never sampled because the shader skips
  // `vi.x >= p.dims.x` (same guard for y and z). nc must still match exactly (the atlas has no way
  // to compensate for a wrong channel count). shape.nx/ny/nz must not EXCEED the expected — a
  // server that returns MORE than we asked for is either a route bug or a stale reply, both
  // silent-corruption risks.
  //
  // Z-edge matters for nZ > brickZ stores (SRPabw, nZ=193, brickZ=128 ⇒ last z-brick nz=65):
  // rejecting the short reply here turned into a constant refetch loop — 17.9 GB fetched, 0 writes.
  if (shape.nc !== expectedNC) {
    return `Brick is ${shape.nc}x${shape.nz}x${shape.ny}x${shape.nx} (c,z,y,x) but ` +
           `${expectedNC}x${ebz}x${eby}x${ebx} was asked for`
  }
  if (shape.nx > ebx || shape.ny > eby || shape.nz > ebz) {
    return `Brick nx/ny/nz exceeds expected: got ${shape.nx}x${shape.ny}x${shape.nz}, ` +
           `max ${ebx}x${eby}x${ebz}`
  }
  const want = shape.nc * shape.nz * shape.ny * shape.nx * bytesPerVoxel
  if (byteLength !== want) return `Brick is ${byteLength} bytes, expected ${want}`
  return null
}

/**
 * Copy a `(nc, nz, actual.ny, actual.nx)` buffer into a full-size `(nc, nz, ebx, eby)` output,
 * leaving the padded voxels as zero. The layout is x-fastest → y → z → c (column-major, the shape
 * the server writes). Used ONLY when the server clamped x or y at a store edge; interior bricks
 * skip this call and use the response bytes directly.
 *
 * `bytes` is `ArrayBufferView` because the U3 ring hands out a `Uint8Array` VIEW into a leased
 * buffer that may be larger than the payload's actual bytes — reading `.byteLength` off a
 * `.buffer` would drain the whole slot.
 */
export function padBrickPayload(
  bytes: ArrayBufferView,
  actual: BrickSlabShape,
  expectedBrickSize: readonly [number, number, number],
  bytesPerVoxel: number,
): ArrayBuffer {
  const [ebx, eby, ebz] = expectedBrickSize
  const total = actual.nc * ebz * eby * ebx * bytesPerVoxel
  const out = new Uint8Array(total)
  const src = new Uint8Array(bytes.buffer, bytes.byteOffset, bytes.byteLength)
  const rowBytes = actual.nx * bytesPerVoxel
  const dstRow = ebx * bytesPerVoxel
  // Per c → per z → per y: copy actual.nx*bpv bytes into the row's leading edge; the rest stays
  // zero, and the shader never samples there.
  for (let c = 0; c < actual.nc; c++) {
    for (let z = 0; z < actual.nz; z++) {
      for (let y = 0; y < actual.ny; y++) {
        const srcOff = ((c * actual.nz + z) * actual.ny + y) * rowBytes
        const dstOff = ((c * ebz + z) * eby + y) * dstRow
        out.set(src.subarray(srcOff, srcOff + rowBytes), dstOff)
      }
    }
  }
  return out.buffer
}

/** What `fetchBrick` returns on success — a Uint8Array VIEW of the payload plus, when the
 *  caller passed a `ring`, a `release()` to hand the buffer back once the bytes are done.
 *  `release` is a no-op when the ring wasn't used (fallback allocation path). */
export interface FetchedBrick {
  bytes: Uint8Array
  shape: BrickSlabShape
  release(): void
}

/**
 * Fetch one brick. When a `ring` is passed, streams the response body into a leased
 * ArrayBuffer via `body.getReader()` — no fresh allocation, no aggregating memcpy at the end.
 * When no `ring` is passed, falls back to `res.arrayBuffer()` for callers that don't want the
 * pool (tests, ad-hoc bench). See `docs/todo/WEBGPU_UPLOAD_PATH_PLAN.md` → U3.
 *
 * Returns `null` on any failure (HTTP error, shape mismatch, abort, ring destroyed mid-flight,
 * body overflows the leased buffer). The ring lease — if one was acquired — is always
 * released before returning null, so a failed fetch never leaks a slot.
 *
 * `signal` — the caller cancels an in-flight brick fetch when the atlas evicts the destination
 * slot or the viewport moves past the brick before it lands. `AbortController` on the caller
 * side; passed through to fetch verbatim.
 */
export async function fetchBrick(
  url: string,
  meta: ViewerMeta,
  expectedNC: number,
  expectedBrickSize: readonly [number, number, number],
  signal?: AbortSignal,
  ring?: BrickPayloadRing,
): Promise<FetchedBrick | null> {
  let res: Response
  try {
    res = await apiFetch(url, { signal, quiet: true })   // non-2xx throws; quiet as in fetchLabelBrick
  } catch {
    return null
  }
  const header = res.headers.get('X-Slab-Shape')
  const shape = parseBrickSlabShape(header)
  if (!shape) return null

  let lease: BrickPayloadLease | null = null
  let bytes: Uint8Array
  if (ring !== undefined && !ring.destroyed) {
    try {
      lease = await ring.lease()
    } catch {
      // Ring was destroyed while we waited (level swap, unmount). Drop.
      return null
    }
    // The lease goes back on EVERY way out. An abort while the body streams (a plane change aborts
    // every request in flight) makes the read reject; escaping here with the lease held loses one of
    // the ring's buffers for the atlas's lifetime, and once all are lost every fetch waits forever
    // for a lease while holding its in-flight slot — the atlas stops fetching ("Loading bricks…").
    let written: number | null
    try {
      written = await drainResponseIntoBuffer(res.body!, lease.buffer)
    } catch {
      lease.release()
      return null
    }
    if (written === null) {
      lease.release()
      return null
    }
    bytes = new Uint8Array(lease.buffer, 0, written)
  } else {
    // Same rule as the ring path: a body that fails mid-stream is `null`, not a throw.
    let buf: ArrayBuffer
    try { buf = await res.arrayBuffer() } catch { return null }
    bytes = new Uint8Array(buf)
  }

  const err = brickShapeError(
    header, bytes.byteLength, meta.bytesPerVoxel, expectedNC, expectedBrickSize,
  )
  if (err !== null) {
    lease?.release()
    return null
  }
  // Capture the lease so `release` closes over it; when there's no lease, release is a no-op.
  const heldLease = lease
  return {
    bytes,
    shape,
    release() { heldLease?.release() },
  }
}
