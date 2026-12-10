# Viewer split — phase 2 (the script)

**Status:** built, 2026-12-10 (S1–S6 in PRs). Follows [`GUI_LAYOUT_PLAN.md`](GUI_LAYOUT_PLAN.md) § Splitting the viewer,
whose V0 moved the sidebar sections, the time rows and the playback loop out. It deliberately left
the script alone, and two of its rows (`VwAdvanced.vue`, `useVwShare.ts`) never landed.

## Why now

`frontend/src/modules/ViewerWindow.vue` (origin/main `97116b23a`) has **7,982 lines**: script 29–6799,
template 6801–7678 and style 7681–7982. V0 left the file at 7,437 lines on 2026-11-12. Since then it
has had +2,485/−1,352 lines and 109 commits in a month. The extractions are being eaten by growth, so
this plan comes with a guard (below).

## Measured blocks

The ranges below cover every script line exactly once. For each block, *in* counts the names it reads
from the rest of the window, which is the size of the deps interface it would need. *Out* counts its
names that the rest of the script or the template read, which is what it must return. Both were
measured on `97116b23a` with a token scan, so they are upper bounds.

| Block | Lines (today) | Size | in | out | Verdict |
|---|---|---|---|---|---|
| Channels, colours, contrast | 600–679, 1651–1680, 2642–2737, 5354–5439 | 288 | 11 | 31 | **S1** |
| Box, crop, ruler | 1696–1698, 4383–4650 | 269 | 17 | 29 | **S2** |
| Overlay look: pop/track/mask layers, eyes, run filter, colour-by, legend, `specSource` | 791–1459 | 668 | 28 | 82 | **S3** |
| Renderer config and diagnostics: GPU probe, bench, crash hold, cache and brick tiers, debug readouts | 226–514, 679–791, 1718–1954, 4234–4383, 6096–6126 | 815 | 40 | 89 | **S4** (most of *out* is the Debug and Advanced template, which moves with it) |
| Overview thumbnail, hover readout | 4650–4967 | 317 | 50 | 18 | **S5** |
| Share, capture, screenshot, landscape, agent requests | 201–209, 6247–6734 | 495 | 36 | 22 | **S6** |
| Overlay data: `rebuildOverlays`, `loadOverlays`, skeletons, graphs, edges, tick handlers | 1954–2642, 6126–6166 | 728 | 85 | 19 | stays |
| Fetch and pump | 2737–3120 | 383 | 58 | 11 | stays |
| Tile mode | 3120–3760 | 640 | 54 | 17 | stays |
| Pointer, pick, z-window, wheel, keys | 3760–4234, 6061–6096 | 509 | 68 | 30 | stays |
| Renderer lifecycle (`ensureRenderer`, `reallocate`, `start`) | 4967–5354, 5961–6061 | 487 | 83 | 12 | stays |
| View-state sync and publish | 5439–5961 | 522 | 65 | 4 | stays |
| Hub: imports, route, `meta`/`t`/`cam`/z/modes, focus publish, cache clear (`applyCacheClear`), mount/unmount wiring | 29–201, 209–226, 514–600, 1459–1651, 1680–1696, 1698–1718, 6166–6247, 6734–6799 | 649 | 43 | 68 | stays |

**What stays and why.** A block stays when it drives the render path, meaning it fetches, uploads,
draws, reallocates or handles pointer input. In practice those are also the blocks with wide deps
interfaces (54 or more names in). Moving one puts the same coupling behind an interface and puts the
renderer at risk, which was V0's reason too.

S5 and S6 do change the view: the overview click-to-navigate writes `cam`, and an agent's view
request sets the pending view state. But they change it only through hub state and the
redraw/pump functions the hub hands them, and they never touch a renderer or its buffers. That fits
the pattern below, with `cam` as a writable `Ref` and the rest handed in as functions: `frame.redraw`, `scheduleTilePump`, `liveViewState`, `useVwLens`'s `placeLens`/`lensReport`, and `viewerStore.setPendingViewState`. The two parts of the old share range that do change it, `applyCacheClear`
(which reloads the overlays and reallocates) and the window's mount/unmount wiring (which registers
the ticks and destroys the renderers), are counted as hub. Overlay data writes the renderer's overlay
buffers, so it stays with the core, and only the look moves.

## Pattern

Follow `useVwPlayback.ts`. The window keeps owning the hub state: `meta`, `t`, `cam`, `renderer`,
`playing` and `mode`. A composable takes the writable state as `Ref`s and the rest as getters,
declared in a typed `Vw*Deps` interface. It never holds a second copy. Template-only pieces become
`components/viewerWindow/Vw*.vue`, with props down and events up, the same as the V0 sections.

## Slices

Each slice is its own PR and is **behaviour-neutral**. Proof for every slice:
`vue-tsc -b` + `vite build`, the full vitest suite, and a pixel-identical screenshot of the window
before and after on an isolated instance (`CECELIA_DEV_DIR`). S3 adds more (below).

| # | Becomes | Size | Tests that scan the moved code |
|---|---|---|---|
| S1 | `composables/useVwChannels.ts` | S | `utils/continuousControls.test.ts` |
| S2 | `composables/useVwBoxTools.ts` (preview box, crop pick, ruler state and handlers) | S | none known |
| S3 | `composables/useVwOverlayLook.ts` | M | `utils/viewerOverlays.test.ts`, `stores/settings.trackPopHidden.test.ts` |
| S4 | `composables/useVwRendererConfig.ts` + `components/viewerWindow/VwAdvanced.vue` (the Advanced popover) + `VwDebugSection.vue` (the Debug section's body; two components because the two sit in different places in the template). The crash hold (`heldAfterCrash`, `markViewerAttempt`) and the shader / probe readouts stay in the window: the render core writes them | M | `utils/brickAtlas.test.ts` |
| S5 | `composables/useVwOverview.ts`, `composables/useVwReadout.ts` | M | none known |
| S6 | `composables/useVwShare.ts` (the V0 row) | M | none known |

Every slice also re-points `utils/sfcParses.test.ts` and `utils/keepAlive.test.ts` wherever they
name moved code, and updates the `ViewerWindow` entry in `docs/inventory/FRONTEND.md`.

**S3 is the one that matters.** UI-state desyncs cluster in it: track ribbon eyes resetting on
refetch (#1766) and population colours in movies drifting from the live ones (#1767).
- *Recording parity:* recordings don't read the window's state. `readDrawSpec`
  (`utils/viewer/drawSpec.ts`) builds its own `DrawSpecSource` from the stores. Parity comes from
  both sides calling the same pure `drawSpecOf`, which `utils/viewer/drawSpecRead.test.ts` pins.
  So the composable keeps building the window's `specSource` and passes it to `drawSpecOf`
  unchanged, and `drawSpecRead.test.ts` must stay green.
- *Proof:* a static screenshot cannot catch either bug. Both fixes live outside the window:
  #1766's in `utils/viewer/popEyes.ts` and the settings store, and #1767's in `maskPopTable` and
  `viewerLook` (pinned on both sides by `maskPopTable.parity.json`). So the proof is that
  `popEyes.test.ts`, `settings.popEyes.test.ts`, `maskPopTable.test.ts`, `viewerLook.test.ts` and
  `drawSpecRead.test.ts` stay green. The PR also adds a plain vitest case on `useVwOverlayLook`:
  reconciling the eyes after a payload refetch keeps a hidden ribbon hidden. No browser test mounts
  `ViewerWindow.vue`, because it needs WebGPU, but the composable can be tested on its own.

**S6, reuse first:** `composables/useCanvasShare.ts` is the Share flow for canvas hosts, and its
toast already mirrors the viewer's `.vw-share-chip`. Before extracting, compare the viewer's
share-host registration and toast against it. Reuse whatever matches. Only what the viewer alone
has, such as landscape, screenshot and agent requests, goes into `useVwShare.ts`. It owns its own
setup and teardown, keeping today's timing. The `window.__cecelia*` capture globals are assigned in
the composable body, at setup time as now, because the opener reads them off the popup
(`stores/shareTarget.ts`). The `ws.on('viewer:request' | 'viewer:landscape-request')` calls move
inside its `onMounted`. The `ws.off` calls and the globals' `delete`s move inside its `onUnmounted`.
Those lines leave the hub's mount block with it.

**Order:** S1 → S2 (small, and they prove the pattern) → S3 → S4 → S5 → S6.

## Guard

Add a line-count ceiling as a vitest case in `utils/viewerWindow.test.ts`. It fails once
`ViewerWindow.vue` exceeds the ceiling. Each slice lowers the ceiling to its new size plus about 150
lines of headroom. When the test fails, the fix is to put the new code in the matching composable,
not to raise the ceiling.

Why vitest and not the maintainability lint's size rule: the lint covers task files and reports at
commit time, where a finding can ship with a tag. The vitest ceiling fails CI instead, which a
file that grew 2.5k lines in a month needs.

## Expected result

**Landed (2026-12-10):** 7,982 → 5,496 lines over S1–S6, ceiling 5,650. That is about 600 more than estimated, because S4 kept `benchSave`, the crash hold and the shader / canvas probes with the render core that writes them. The share toast became `composables/useShareToast.ts`, shared with `useCanvasShare`, and that is the one reuse S6 found.

S1–S6 move about 2,850 script lines and about 200 template lines. That leaves **about 4,900
lines**: a script of about 3,910 (the render core, overlay data and the hub), about 680 of template
and 300 of style. That is a cut of about 40%. The rest is the render core, which is out of scope here.
