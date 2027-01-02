import type { useSettingsStore } from '../../stores/settings'
import { useViewerStore } from '../../stores/viewer'
import { useLogStore } from '../../stores/log'
import { openViewerWindow } from '../viewerWindow'
import { OVERLAY_TICK_KEY, encodeOverlayTick } from './overlayTick'
import { buildFocusViewState } from './focusOnCell'
import { getJson, tryApi, type ApiResult } from '../api'

/** The app state `showTracksInViewer` reads and writes. */
export interface ShowTracksDeps {
  /** the image the browser viewer has open (falsy = none) — read at call time, before any await */
  openImageUid: string | null | undefined
  /** the open project's uid, if any — the viewer is opened on it */
  currentProjectUid: string | null | undefined
  settings: Pick<ReturnType<typeof useSettingsStore>, 'getTrackVisibility' | 'setTrackVisibility'>
  /** publish these tracks as the shared linked selection (scope `tracks`), under `source` */
  publishTrackSelection: (imageUid: string, valueName: string, trackIds: number[], source: string) => void
}

/** Turn a segmentation's tracks on, on the image the viewer has open: a highlight only narrows what is drawn.
 *  The viewer is told (`cc.viewerOverlaysTick`) only when they were off. A tick each time loaded the tracks once more
 *  beside the highlight's own rebuild, and the two raced: the viewer drew the highlight before this one. */
export function turnOnTracks(settings: ShowTracksDeps['settings'], imageUid: string, valueName: string): void {
  const cur = settings.getTrackVisibility(imageUid, [valueName])
  if (cur[valueName]) return
  settings.setTrackVisibility(imageUid, { ...cur, [valueName]: true })
  if (typeof localStorage !== 'undefined') localStorage.setItem(OVERLAY_TICK_KEY, encodeOverlayTick({ imageUid, scope: 'all' }))
}

/**
 * Show tracks in the browser viewer, and fly the camera to the union bbox at the middle timepoint.
 *
 * Extracted from `TrackSchemeView.vue:showInViewer` so the correction cockpit and the timeline
 * both drive the viewer the same way — a second copy in the cockpit would drift immediately,
 * and the whole point of the cockpit is that "Show" means the same thing everywhere. Steps:
 *
 *   1. **Ensure the viewer's on this image.** No force-launch — that matches the canvas nav
 *      rule ("don't open the viewer just because a lane was clicked"). Logs a hint and returns
 *      false when no viewer is open.
 *   2. **Publish the highlight FIRST** via `viewerStore.setTrackHighlight` — the viewer's per-vn
 *      track source drops to just these ids via `filterPayloadByTracks`. Ordering matters: the
 *      popup viewer syncs on `cc.viewer.trackHighlight` via a storage listener, so publishing
 *      highlight AHEAD of the overlays tick ensures the popup's next rebuild uses the new ids
 *      rather than firing one rebuild's worth of the previous selection first (the "flash of
 *      the previous highlight" pattern in the 13:52:26 log — 132 cells kept then 167).
 *   3. **Enable the segmentation's track visibility** so the highlight has a source to narrow.
 *      Pokes `cc.viewerOverlaysTick` so the popup rebuilds its overlays immediately.
 *   4. **Fit + jump.** ONE fetch of paths (limited to the requested ids), ONE fetch of
 *      geometry (for voxelUm), compute the union bbox + middle-t, `buildFocusViewState` →
 *      `setPendingViewState`. Silent failure here is fine — the highlight is the primary
 *      effect and a missing focus just means the user pans themselves.
 *
 * The app state it reads and writes comes in as `deps` (the viewer engine imports no app store —
 * docs/architecture/README.md); `showTracksDeps()` in `utils/viewerAppDeps.ts` builds it from the stores.
 *
 * Returns true iff the highlight was published; false when there's no viewer open or no ids.
 */
export async function showTracksInViewer(
  deps: ShowTracksDeps,
  projectUid: string,
  imageUid: string,
  valueName: string,
  trackIds: readonly number[],
  source: string = 'tracks',
): Promise<boolean> {
  if (!trackIds.length || !projectUid || !imageUid || !valueName) return false

  const { settings } = deps
  const viewerStore = useViewerStore()
  const log = useLogStore()

  // 1. Ensure viewer is on this image (no force-launch)
  if (!deps.openImageUid) {
    log.info('Open this image in the viewer first.', { source })
    return false
  }
  if (deps.openImageUid !== imageUid) {
    openViewerWindow({
      projectUid: deps.currentProjectUid ?? projectUid,
      imageUid,
      valueName: valueName || undefined,
    })
  }

  // 2. Publish the highlight FIRST — see the note in the docstring above about the flash of
  // the previous highlight when the overlays tick landed at the popup ahead of the trackHighlight
  // update. `setTrackHighlight` writes both the Pinia ref (this window) and localStorage (the
  // popup viewer's storage listener syncs on it), so publishing here narrows every subsequent
  // rebuild — from step 3's ribbons, from step 4's camera fly — to the new ids.
  viewerStore.setTrackHighlight({ imageUid, valueName, trackIds: [...trackIds] })
  // Also mirror into the new shared linkedSelection bag (LINKED_BRUSHING_PLAN.md Decision 1:
  // MVP writes both bags; Follow-up 1 collapses TrackHighlight/PickHighlight into
  // linkedSelection with a compat shim). This makes every caller of showTracksInViewer a
  // linkedSelection('tracks') producer for free — cell cards, correction cockpit, and any
  // future "Show" surface — without touching the callers. `source` names the calling surface
  // so a page-level clear from a different surface leaves this alone.
  deps.publishTrackSelection(imageUid, valueName, [...trackIds], source)

  // 3. Enable this segmentation's ribbons (the highlight NARROWS; the source has to exist).
  if (deps.openImageUid) turnOnTracks(settings, deps.openImageUid, valueName)

  // 4. Fit + jump — best effort. See TSV showInViewer for the design notes; the bbox is over
  // every requested track's points and t goes to the middle of the union window so the most
  // tracks tend to be alive at the target frame. Any skip carries a reason in the log rail —
  // silent fits that didn't move the camera made this hard to notice, since the highlight
  // still lands and the user assumes the whole Show fired.
  const nTracks = trackIds.length
  let skipReason: string | null = null
  let t = 0
  try {
    // quiet: a failure is reported below, in the one rail line this Show writes (`camera skipped: …`)
    const [rPaths, rGeom] = await Promise.all([
      tryApi(getJson<{
        groups?: { imageUids?: string[]; paths?: Record<string, { t: number[]; x: number[]; y: number[]; z?: number[] }> }[]
      } | null>('/api/tracking/paths', {
        query: { projectUid, imageUid, ids: trackIds.join(','), valueName: valueName || undefined }, quiet: true })),
      // Geometry is per-IMAGE, not per-valueName — voxelUm is a property of the pixels, and a
      // tracked value name (e.g. "flowTom") has no `filepath` field of its own in the CCID (it
      // derives from a base segmentation). Passing a tracked valueName here always 404s the way
      // the handler is written ("No filepath registered"). Omitting valueName ⇒ the handler
      // resolves the ACTIVE image version, which is what we want for the camera fit anyway.
      tryApi(getJson<{ voxelUm?: number[] } | null>('/api/images/geometry', { query: { projectUid, imageUid }, quiet: true })),
    ])
    const st = (r: ApiResult<unknown>) => r.ok ? '200' : r.status ? String(r.status) : `0 (${r.error})`
    if (!rPaths.ok || !rGeom.ok) {
      skipReason = `paths ${st(rPaths)}, geom ${st(rGeom)}`
    } else {
      const dPaths = rPaths.data ?? {}
      const dGeom = rGeom.data ?? {}
      const grp = (dPaths.groups ?? []).find(g => (g.imageUids ?? []).includes(imageUid))
               ?? dPaths.groups?.[0]
      const vu = dGeom.voxelUm
      if (!grp?.paths) {
        skipReason = `paths response has no matching group for ${imageUid}`
      } else if (!vu || vu.length < 2) {
        skipReason = `voxelUm missing on ${imageUid}`
      } else {
        // Pass 1: union time range (for the target t) + union bbox (for the fit).
        let xmin = Infinity, xmax = -Infinity, ymin = Infinity, ymax = -Infinity
        let zmin = Infinity, zmax = -Infinity, tmin = Infinity, tmax = -Infinity
        let anyZ = false
        for (const id of trackIds) {
          const p = grp.paths[String(id)]
          if (!p?.t?.length) continue
          for (let i = 0; i < p.t.length; i++) {
            const x = p.x[i], y = p.y[i], tt = p.t[i]
            if (x < xmin) xmin = x; if (x > xmax) xmax = x
            if (y < ymin) ymin = y; if (y > ymax) ymax = y
            if (tt < tmin) tmin = tt; if (tt > tmax) tmax = tt
            if (p.z) {
              anyZ = true
              const z = p.z[i]
              if (z < zmin) zmin = z; if (z > zmax) zmax = z
            }
          }
        }
        if (!Number.isFinite(xmin)) {
          skipReason = `none of the ${nTracks} tracks are in the paths response`
        } else {
          t = Math.round((tmin + tmax) / 2)
          // Pass 2: centre on where the cells ACTUALLY ARE at t, not on the bbox centre. For each
          // track find its sample nearest to t; average across tracks. A track that had already
          // ended (or hadn't started) at t is silently dropped from the average — the alternative
          // (a stale sample from an earlier/later frame) would drag the camera off the cluster.
          // Was: bbox centre over all time — a track moving across the field of view then landed
          // the camera at its path midpoint, not on the cell at t.
          let sxUm = 0, syUm = 0, szUm = 0, nContrib = 0, nContribZ = 0
          for (const id of trackIds) {
            const p = grp.paths[String(id)]
            if (!p?.t?.length) continue
            let best = 0, bestDist = Infinity
            for (let i = 0; i < p.t.length; i++) {
              const d = Math.abs(p.t[i] - t)
              if (d < bestDist) { bestDist = d; best = i }
            }
            sxUm += p.x[best]; syUm += p.y[best]; nContrib++
            if (p.z) { szUm += p.z[best]; nContribZ++ }
          }
          const cxUm = nContrib ? sxUm / nContrib : (xmin + xmax) / 2
          const cyUm = nContrib ? syUm / nContrib : (ymin + ymax) / 2
          const czUm = nContribZ ? szUm / nContribZ : (anyZ ? (zmin + zmax) / 2 : null)
          const cx = cxUm / (vu[0] || 1)
          const cy = cyUm / (vu[1] || 1)
          const cz = czUm !== null ? czUm / (vu[2] || 1) : undefined
          const halfWpx = Math.max(1, (xmax - xmin) / 2 / (vu[0] || 1))
          const halfHpx = Math.max(1, (ymax - ymin) / 2 / (vu[1] || 1))
          if (!viewerStore.viewState) {
            skipReason = 'viewer viewState not published yet (is the popup open?)'
          } else {
            const focus = buildFocusViewState(viewerStore.viewState, { t, cx, cy, cz, halfWpx, halfHpx })
            if (focus) viewerStore.setPendingViewState(focus)
            else skipReason = 'buildFocusViewState returned null (viewer state incomplete)'
          }
        }
      }
    }
  } catch (e) {
    skipReason = `fit threw — ${e instanceof Error ? e.message : String(e)}`
  }

  const tracks = `${nTracks} track${nTracks === 1 ? '' : 's'}`
  // Ids are in the rail so a "Show highlighted different tracks than I picked" report can be
  // pinned to a hand-off: compare the ids logged here against the ids logged by `readTrackSelection`.
  const preview = trackIds.length <= 6 ? [...trackIds].join(', ')
                                       : `${[...trackIds].slice(0, 6).join(', ')}, …`
  const on = `on ${valueName || '(no vn)'}`
  if (skipReason) log.info(`Highlighting ${tracks} (${preview}) ${on} — camera skipped: ${skipReason}.`, { source })
  else log.info(`Highlighting ${tracks} (${preview}) ${on} — moved to t=${t}.`, { source })
  return true
}
