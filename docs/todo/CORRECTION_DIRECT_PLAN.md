# Correction — direct manipulation (paint + vizsla, no queue)

**Status:** P1 shipped 2026-09-10 (PR #895); **P2 (drawing) redesigned 2026-12-24 and in progress**
(the slices table says which are built); P3–P6 planning.
Supersedes `COCKPIT_INTERACTIVITY_PLAN.md`. Retires the queue-and-apply half of
`CORRECTION_PLAN.md` §Phase 4. A companion `CORRECTION_BRUSH_PLAN.md` was drafted on
2026-09-09 for a queue-and-apply brush pipeline but never committed to `main` — the queue
itself is the problem, so that direction is discarded entirely.

**Origin:** the cockpit shipped as a queue-and-apply engine — pick labels → verb builds an
invisible op list → Apply runs a Julia composite → zarr rewrite → re-measure. The maintainer:
*"the queue is not visible, the operations are not visible, it's visually not clear what
will happen during the background task. paint had a better UX 20 years ago."* The fix is
direct manipulation on the viewer, with `Apply` split into (a) immediate autosave of the
edit and (b) a separate user-triggered *Recompute measurements*.

## Goal

One viewer, two toolstrips. Every correction is a **visible pixel or contour change on
the viewer at the moment of the action**. Nothing is queued, nothing is hidden. When the
user is happy with the edits, one button recomputes downstream measurements.

## Locked decisions

1. **Direct manipulation.** Every action produces an immediate on-viewer change. No op
   list, no Apply button, no chip strip. The viewer is the truth.
2. **Two toolstrips, one viewer.** *Draw* (Select / Draw / Paint / Erase / Split, with Merge,
   Delete and Fill planes between on the selected cell) mutates the label mask. *Track* (vizsla-parity: `l` link, `b` break) mutates
   the track graph. Both share pick, focus outline, undo, and keybinds.
3. **Every edit is saved at once, to an edit log in `corrections/`; the mask store is rewritten by
   *Update measures*.** (Revised 2026-12-24; was "autosave to zarr per slice".) The viewer draws the
   mask with the log applied. Why not write the store per stroke: a store is only ever replaced whole
   (`docs/SEGMENTATION.md` → *Stores are written staged, never in place*), and the server's chunk cache
   relies on it: it recognises a store by its level directory's inode and mtime. Measured on a copy of
   a 180 × 11 × 560 × 549 store: rewriting one plane takes 5 ms but leaves both unchanged, so the
   viewer would keep serving the old mask. It also keeps the mask on disk and its cell table in step.
   The cost: measuring, tracking and movies see an edit only after *Update measures*.
4. **Undo reads the same log, per `(image, valueName)`.** Survives plane and time changes, closing the
   window and a restart. `Ctrl+Z` / `Shift+Ctrl+Z`. It reaches back to the last *Update measures*.
5. **Measurement recompute is separate and user-triggered.** Not per-op, not on autosave.
   One button, one task (P2, D6), user's cadence.
6. **The staleness ledger IS the surface for recompute.** PR #852 already emits
   downstream-stale signals; repurpose as: viewer badge → panel of affected artefacts
   (this h5ad, that pop_df, these plots) → Recompute (scope: `affected` / `all`).
   Between edits and recompute, plots dim with a `stale` tag; the viewer stays truthful.
7. **Live-cell: mask edits infer track edits at the same t.** Paint that merges two ids
   at t → track auto-link at t. Erase/split that severs an id → track auto-break. Paint
   into a t where an id vanished → track auto-extend (`points.add`). Graph-only edits
   remain available via `l` / `b`. Auto-inference is *from the pixel diff*, not from
   op semantics — the diff is the ground truth.
8. **Vizsla outline layer is the shared prereq.** Labels + tracks + focus all render on
   `pickOutlineLayer`. Ships once, everything else lands on top.
9. **Letter keys, only while Edit is on.** (Revised 2026-12-24; was "napari mode keys, verbatim".)
   `V` select, `D` draw, `B` paint, `E` erase, `S` split, `M` merge, `F` fill planes between, `Delete`,
   `[` `]` brush size, `Esc` drops the stroke, then the selection. The napari list was already wrong
   (its docs give `3` to the polygon tool, not erase), and `1`–`9`, `A` `R` `F` `U` review ROIs while
   that section is open; Edit replaces the sidebar, so the two never listen together. Kept from the
   viewer: `Shift`+wheel steps the plane, `Shift`+drag pans, wheel zooms, `←` `→` step time, `Space`
   plays. The track strip (P3) has its own `l` / `b`, live only when that strip is the active one.

## Non-goals

- **No multiscale editing.** Edits are in full-resolution pixels; *Update measures* rebuilds the pyramid.
- **No 3D brush by default.** `n_edit_dims=3` behind a toggle only.
- **No click-point polygon tool.** Draw is freehand: drag round the cell, let go, it closes.
- **No SAM or other click-to-segment model for now.** See *Why not SAM*.
- **No mask preview of "post-recompute measurements".** Measurements are honestly stale
  until Recompute — don't fake a preview.
- **No op queue in any surface.** Every prior queue-and-apply UI is deleted, not replaced.

---

## Phases — small PRs, each independently useful

### P1 — Viewer outline layer. **SHIPPED 2026-09-10 (PR #895).**

The prereq for every subsequent phase. Ships a real "what did I pick" answer.

The label mask is already textured in the WebGPU viewer (`viewerLabels.ts` — rides
`/api/viewer/slab?labels=<vn>` as `r32uint`) and the mask shader already runs `labEdge` per
fragment, palette-coloured by `id % LABEL_PALETTE_N`. So the outline layer is a **shader-mode
extension on the existing labels layer**, not a new WebGPU line-strip layer.

Rejected the "client-side `find_contours` + line-strip" and the "`d3.contour` on a canvas above
the volume canvas" fallback — both duplicate contour code the shader already runs, and the
line-strip path adds a whole overlay pass for what is a two-line branch on an existing fragment
shader. Also rejected: an intermediate r8uint role-LUT texture (65 536 bytes, one role per id).
The shipped design uses a compact bitset in a storage buffer — 8 KiB total, one binding, no
`bytesPerRow` alignment gymnastics.

**As shipped:**
- `frontend/src/utils/viewerLabels.ts` — `PICK_BITSET_CAPACITY = 65 536` bits + a 4-word
  header (`focus`, `contour`, 2 × reserved). `packPickBuffer(labels, {focusId, contourPx})`
  packs a `Uint32Array` the shader reads verbatim. `pickBufferWgsl(binding)` returns the WGSL
  snippet included by both `mipShader.ts` (binding 5) and `brickShader.ts` (binding 7); helpers
  are `labInPick(id)`, `labIsFocus(id)`, `labPickContourPx()`. Nothing reads from the per-renderer
  `P`/`BU` uniform struct — uniform layout stays untouched (the wrong turn on 2026-09-09 was
  shifting the uniform struct to squeeze in a `pick` vec4, which broke CH0 in every reproducer).
- `volumeRenderer.ts` + `brickVolumeRenderer.ts` — always-bound storage buffer (all-zero at
  init, `writeBuffer` on change); `setPickSet(labels, focusId, contourPx)` packs + uploads.
- `stores/viewer.ts` — `pickHighlight` (Pinia ref + `cc.viewer.pickHighlight` localStorage) is
  the single source of truth. `bumpPickSelectionTick()` (Pinia + `cc.pickSelectionTick`) wakes
  same-window and cross-window subscribers on every pick.
- `CorrectionCockpit.vue` — the SOLE publisher of `pickHighlight`. Watches
  `[pickedLabels, reviewFocused, mode, imageUid, valueName]` and writes on change; clears on
  unmount. Reads `/Pick selection` regardless of cockpit mode so a pick belongs to the viewer.
- `ViewerWindow.vue` — reads `viewerStore.pickHighlight` in the frame loop, calls
  `r.setPickSet(labels, focusId, 2)` every draw (renderer short-circuits identical bytes). Scope
  match is `imageUid`-only; an id that doesn't exist in the visible mask silently draws nothing.
  Frame redraw kick on `pickHighlight.updateId`. Pick verbs (`pickCellAt` / `pickRectAt`) send
  `labelName.value || gc.valueName || undefined` explicitly, so server + downstream readers
  agree on the vn.
- `viewerPick.ts` — pan-sign fix (`wx = panX + ndcX·halfW`, `wy = -panY - ndcY·halfH`). The
  picker had inverted signs vs the shader that only surfaced on a panned image (picks landed on
  the diagonally-opposite cell) — the earlier "highlights labels off the selected area" report.

**Colour scheme:** pick = white, focus = cyan (+1 voxel of contour width for focus).

**Deferred to a later slice:** the alpha-ramp on `|currentT − focusT|` for live-scrubbing; the
two-state pick vs focus was enough to unblock P2–P5.

### P2 — Drawing. **In progress; slices S1–S7.**

#### What it does

The viewer's **Edit** mode (`composables/useVwEditMode.ts`, `useVwLabelEdit.ts`) holds the tools. All work
on the plane on screen; entering Edit from 3D switches to 2D.

| Tool | What happens | Reaches |
|---|---|---|
| Select | Click a cell; `Shift`+click adds another | – |
| Draw | Drag round a cell and let go | this plane |
| Paint / Erase | Brush; `Alt` held while painting erases | this plane |
| Fill planes between | Fills the planes missing between those the cell is on | those planes |
| Merge / Delete | Acts on the selected cells | all planes at this timepoint |
| Split | Drag a line across a cell | all planes at this timepoint |

- **Draw decides by overlap.** "Overlaps" means the shared area is at least half of the smaller of the two,
  measured before neighbours are protected, so grazing the selected cell while tracing one that touches
  it does nothing to it. The shape overlaps the selected cell on this plane → it replaces that outline.
  The cell is not on this plane, but the shape overlaps it on the nearest plane where it is → the shape is
  added to that cell. Otherwise → a new cell, which becomes the selected one. The panel says which one
  happened. The half is a starting value; the 20-cell check (below the slices) tries it on
  touching cells.
- **Neighbours are safe by default.** Draw, Paint and Fill never take a neighbour's pixels unless *Keep
  neighbours intact* is switched off.
- **Paint and Erase.** A round brush, sized in image pixels. Paint goes onto the one selected cell, wherever
  the stroke is, else it makes a new one, which the next stroke goes on with. Erase takes from the selected
  cells only, or from any cell when none is selected. A plain click is a dab, not a pick; `Shift`+click
  still adds a cell or takes it out. A cell erased whole leaves Erase on that cell until `Esc`, another pick
  or another timepoint, so the next stroke doesn't take from its neighbours.
- **Split** cuts the selected cell, or the one most under the line. The line goes on past the ends of the
  drag, since the cell may be wider on another plane; any other bend of the cell that this longer line meets
  stays with the part it is joined to; a piece joined to neither goes by the side it lies on. The larger
  part keeps the id, and with it the track and clusters. Both parts stay selected.
- **Ghost outline.** When the selected cell is not on this plane, its outline from the nearest plane is
  drawn dashed, to trace against.
- **Fill planes between** interpolates the shape (signed distance maps, Raya & Udupa 1990), with the two
  outlines where they are when they share half of the smaller one. Below that the cell is taken to have moved:
  they are laid where they share most, and it moves in between too. The button shows for a cell that skips a plane. A plane where other cells cover the whole shape is
  left out, and the note says so.
- **Existing code to build on:** `utils/drawGeometry.ts` has the freehand stroke handling.
- **On the image:** the tools at the middle left, and one hint line at the top (the corners belong to the
  other overlays). **In the strip above it:** *Saved*, Undo / Redo. **In the panel:** the selected cell's
  planes ("Planes 6, 8") and "N edits not in the measures yet → **Update measures**".

`docs/todo/correction-draw/mock.html` is a clickable mock-up on synthetic data. It is the layout spec
only: where it behaves differently from the rules here, or places the tools and the hint line elsewhere,
the text here holds.

#### Decisions for P2 (2026-12-24)

- **D1. The server does the geometry.** The browser sends the gesture (outline, brush path, cut line) in
  full-resolution pixels; the server works out the changed pixels on the mask-plus-log, appends them and
  answers with the log's new state and the cell. The viewer may be showing a coarser pyramid level, so its texture is not
  safe to edit. The browser draws the stroke itself while the pointer is down, then refetches the plane.
  Slabs are cached by the browser for an hour, so the log's last sequence number goes into the mask URL
  and the viewer's mask source id; `maskRev` alone moves only when a task finishes.
- **D2. The log holds pixels, not gestures.** One line per action (`append_jsonl!`), in `corrections/`
  beside the existing journal: sequence number, action, profile, time, timepoint, and per plane the
  changed pixels with their ids before and after (compressed). Every tool shares one replay and one
  undo, and applying a line twice changes nothing. Undo and Redo are lines too, so the file only grows.
  The journal `corrections/labels_{vn}.json` stays the record of what was applied: *Update measures* adds one entry
  per action, without the pixels.
- **D3. One place applies the log on reads.** The labels branch of `try_serve_slab`, `pick-cell`,
  `pick-rect` and `peek` go through one reader, so what is clicked is what is seen. A coarser level takes
  the same pixels the pyramid does (every nth from 0, `write_multiscale_pyramid`).
- **D4. The log knows its mask.** Its first line records the store it was drawn on: `store_rev`, and a
  checksum of the mask taken when it is first edited (a second pass over it finds the highest id, D5).
  *Update measures* writes the log's id and the last applied sequence number into the new store's
  `cecelia` attribute (`CECELIA_ATTR`, `zarr_utils.py`) inside the staged write, so both land together.
  A log that was never applied is this store's if `store_rev` matches or, when that moved (a copied
  project, a changed pixel size), the checksum does. Once applied, only the log's id in the store counts:
  re-running the same segmentation can bring back the original mask, checksum and all. For any other store (a re-segmentation) a log
  with nothing pending is restarted; pending edits are not applied, and the panel offers to remove them.
- **D5. New ids go above every id used by the segmentation**, at any timepoint and in any pending edit, as the
  existing split does (`correct_run.py`): ids are not reused between timepoints.
- **D6. Update measures is one task that swaps its results in last.** In a working folder it writes the
  corrected mask, measures it and carries the other columns over; then it swaps mask and table in
  together. Stopped before the swap, nothing has changed and every edit is still pending. It does not
  reuse the `segment.correct_measures` composite, which swaps the mask in step 2 of 5: a run killed after
  that leaves a new mask with the old table, or a table without its tracks. It reuses the parts.
  - **Same settings.** It measures with the settings and image version of the run that last measured this
    table, itself included: it records both in its own run entry. Not on record → the button asks for them
    (`uns['intensity_measure']` in the table already tells mean from median). Never a plain *Measure*
    first, which drops tracks and clusters, and never defaults, which would change every cell's columns.
  - **Only the edited timepoints are measured**, when the run log shows no run on the mask or the image
    since the last measure, and that measure used the same settings (`table_measured_as_is`), and the unedited cells there come out as before; else all
    of them. A full re-measure of 180 timepoints took over 3 minutes, too slow for correcting by hand. It is the
    core of `docs/TODO.md` → *Frame-scoped `segment.measureLabels`* and `MEASURE_TILING_PLAN.md` P4;
    the cockpit's composite doesn't use it and goes in S7.
  - **A table of another mask stops it.** After a re-segmentation without a measure the ids name other cells;
    carrying tracks over by id would put them on the wrong ones. So would a mask the cockpit rewrote in a run
    killed before it measured. The user then has to *Measure labels*, which drops tracks and clusters: they no
    longer match the mask. The cockpit case goes with S7. With every cell of the table edited there is nothing
    to compare, so the run log has to vouch for the mask, or it stops too.
  - **Everything the table had.** `obs` columns, the run records in `carry_over_sidecars.jl`, and the AF
    columns with the settings lookup of `af_cells_reapply!`, computed on the working table. Its run record
    and QC are written with the swap, not before it, and a failed AF step stops the update.
  - **The swap keeps four promises;** S3 picks the mechanism and proves each with a kill test:
    1. It neither starts nor swaps while another task that writes this segmentation is running (a table is
       saved whole, so one loaded before the swap would put the old rows back). If the mask or table
       changed since the start, it stops, says so, and leaves everything as it was.
    2. Killed at any point inside the swap (each file may then be old, new or missing), it can be finished:
       mask, table and journal end up matching, before anything else writes the table.
    3. Only one process swaps or finishes a swap at a time, across the server and the task runner
       (`with_transaction` is the existing cross-process lock; it drops a lock after 120 s, so slow
       deletes stay outside it). A viewer reading meanwhile never starts a second one.
    4. Its working folder is never exported and never cleaned up while an unfinished swap needs it. Export
       skips both folder names and finishes the swap first (`project_io.jl`); the cleanup looks for other
       names (`store_sweep.py`).
  - The log is not a task param, so a rerun or a chain can't apply the same edits twice (the open problem
    of #3369 for the cockpit's op lists).
- **D7. Tracks: nothing automatic in P2.** A cell that keeps its id keeps its track and cluster columns
  (the composite's carry-over). A merged-away or deleted cell leaves its track. A new cell has no track
  until tracking is re-run or P3 links it. Decision 7's automatic links belong to P3.
- **D8. Nucleus and halo masks follow on *Update measures* (S6), not on every edit.** The halo is grown again
  round what changed; its size is the logged one unless the halo in the store shows another; with no run on record it is read off
  the halo. Where the up to 16 timepoints looked at are all crowded the store can't settle it: a size read off it
  is too small, and a logged one that no longer holds isn't noticed. A nucleus stays
  with the cell that holds it (`docs/SEGMENTATION.md` → *Update measures*). Until the update the viewer draws
  both as they were, and the panel says so. In the maintainer's projects: 1 of 90 segmentations has one.

#### Slices

Each is one PR. Edit keeps its *Coming soon* badge until S3, because edits that can't reach the
measures are a dead end.

| | Slice | Done when |
|---|---|---|
| S1 (built) | Edit log + the server geometry for Draw, Merge, Delete, undo / redo; reads apply the log | Replaying a log from the original mask equals the viewer's mask, at every level; undoing everything gives back the original; neighbours unchanged; two windows can't interleave an edit; a re-segmented mask gets no edits |
| S2, built | Edit panel: Select, Draw, Merge, Delete, undo / redo, ghost outline, keys in the shortcuts table; the route saying where a cell is, plane by plane | Browser tests of each tool; a refetch after an edit never returns the old mask; a second window shows the edit; matches the mock side by side |
| S3, built | **Update measures**, badge off | The rewritten mask equals what was on screen; untouched cells keep every column and value, on a table measured with non-default settings, tracks, clusters and AF columns, also on a second press; the four promises of D6 |
| S4, built | Paint, Erase, Split. Split is written once, on the server and for all planes; the cockpit's one-plane split in `correct_run.py` goes in S7 | As S1 and S2, for these tools |
| S5, built | Fill planes between | Filled planes lie between their neighbours, but for the shapes listed under *Fill planes between, checked*; an existing plane is never changed |
| S6, built | Nucleus and halo masks follow a drawn edit | A redrawn cell's halo equals one grown from the new outline |
| S7 | Delete the label side of the cockpit: `labelOpsQueue.ts`, `labelOpsRun.ts`, `correctionSelections.ts` where unused, the Labels mode, and the label correction tasks (`segment.correct`, `segment.correct_measures`, its carry-over steps); their specs stay, hidden and not runnable, so old runs can still be read | Every label action it had works in Edit; a table the cockpit measured last still updates with its own settings |

Until S7, the cockpit's label Apply is refused while Edit has pending edits, and an edit is refused while
a task is writing that mask, checked again once the edit is saved (it is taken back if one has started),
so the two never rewrite the same mask.

**Check on a real movie (not done yet):** the maintainer corrects about 20 cells, some of them touching a neighbour, and counts the outlines that went to the wrong cell (the "half" rule of Draw). A few filled gaps are looked at too, on a bent or branched cell and next to a small end plane. If drawing is
slow or awkward there, that is fixed before anything else. It was planned before S4; the maintainer asked for the
slices to be built in one go, so S4 on is built ahead of it and it is due before S4 merges.

#### Fill planes between, checked (2026-12-25)

4,474 gaps of 1 to 3 planes in the 3D masks of the maintainer's projects (up to 60 cells at each of up to three
timepoints): the planes were hidden, filled again and compared with what had been there (shared / joined area,
averaged over the gap's planes). The rules differ only where the outlines share little, so by how much of the
smaller one is shared:

| Shared | Gaps | Left in place | Laid on each other |
|---|---|---|---|
| nothing | 285 | 0.01 | 0.05 |
| under a quarter | 95 | 0.33 | 0.44 |
| a quarter to half | 230 | 0.53 | 0.56 |
| half to three quarters | 766 | 0.64 | 0.65 |
| more | 3,098 | 0.74 | 0.74 |

So below half, moving is better (more often too: 280 gaps gained over 0.01, 75 lost); above, it makes no
difference worth moving a cell for. Laying by the centre or by the thickest part gave the same within 0.02.
Outlines that share nothing are mostly not one cell's shape in between, whatever the rule.

Known shapes it gets wrong, to be redrawn by hand (there may be more): a body that stays put under branches
larger than itself is taken for one that moved, so the filled plane can miss pixels both outlines have; a long
cell shifted along itself by just under half its length is filled too short, about half its area; and a long
cell that turns between the planes is filled as the part around the crossing only, a third to a half of its area.

#### What other tools do (looked at 2026-12-24)

| Tool | Taken | Left |
|---|---|---|
| [napari Labels](https://napari.org/stable/howtos/layers/labels.html) | Brush with `[` `]`-style sizing, preserve-labels | Click-point polygon; undo history lost on changing slice; preserve-labels off by default |
| [Cellpose GUI](https://cellpose.readthedocs.io/en/latest/gui.html) | Trace once round; neighbours never overwritten; fill between planes | Saves by itself in 2D only |
| [WEBKNOSSOS](https://docs.webknossos.org/webknossos/volume_annotation/tools.html) | Interpolate between two drawn planes | Version history browser |
| [QuPath](https://qupath.readthedocs.io/en/stable/docs/starting/annotating.html) | Closes when you let go; `Alt` subtracts | Intensity wand |
| [3D Slicer](https://slicer.readthedocs.io/en/latest/user_guide/modules/segmenteditor.html) | Fill between slices | Overwrites neighbours by default; 10-step undo |

Why *Fill planes between* is worth a slice: in 16 intravital images (6 timepoints each), 31–50% of cells
span three or more planes; the median is two.

#### Why not SAM

Parked, not rejected. On 50 cells of one movie, the maintainer drew an outline in 2.6 s (median). For the
20 outlined cells Cellpose had wrong (IoU < 0.7), the large μSAM model fixed 15 within two simulated clicks
and the small one 12, against a bar of 70% set beforehand; moving the click by about 1.5 px gave 13–16.
Cost: a 0.16–0.9 GB model plus about 6 MB of code at best, and the weights' licence was not found.
**Look again when** drawing has shipped and correcting is still slow, most likely on large cells
over many planes. Registry row: `docs/ai-assist/EXTERNAL_AUDITS.md`.

### P3 — Track direct mode. **~1.5 days.**

- `l` / `b` mounted on the viewer with the pick set as the operand. Tracks are the `track_id`
  column of the cell table (`tracking.correct`), not a store of their own, so where a pending link is
  kept is this phase's first decision; P2's edit log is the candidate.
- **Auto-infer track edits from mask edits** (Decision 7). After each edit, diff the ids before and
  after in the edit log (P2, D2) at t. Deterministic rules:
  - New id at t where none existed → extend the nearest-centroid existing track (or new
    track if none within threshold).
  - Two ids collapsed into one → link the two tracks at t.
  - One id split into two → break at t, assign the smaller centroid to a new tracklet.
- **Delete** the track-ops queue (`stores/trackOpsQueue.ts`). TrackSchemeView becomes a
  *view* over the current graph — no `setActions` producers, only cursor/focus consumers.

### P4 — Staleness ledger + Recompute button. **~1 day.**

- Viewer badge: `Measurements stale — 47 label edits, 3 track edits since last recompute`.
- Panel lists affected artefacts by name (h5ad, pop_df, cluster panels, spatial stats,
  track features). Data already emitted by PR #852.
- The button is P2 S3's *Update measures*; this phase adds the panel around it. Scope toggle
  (`affected` / `all`) — default `affected`; menu item for `all` if the affected set is
  wide enough to warrant a full pass.
- Stale plots dim + carry a `stale` tag until recompute completes.

### P5 — Worklist as a viewer companion. **~0.5 day.**

The NucleoSegment DNA (sort + `.`/`,` pager) becomes a small overlay on the viewer, not
a separate cockpit mode:

- Sort combobox (id, area, mean intensity, live.cell.speed, area_ratio, track length,
  gap count) over the current label set.
- `,` / `.` moves the review focus; the outline layer follows; the paint/track tools
  stay armed. No mode change.
- Inline sparkline of the sort's distribution with the cursor position ticked
  (Observable Plot; already in the stack).

### P6 — Retire the old surface. **~0.5 day.**

- Delete `CorrectionCockpit.vue` three-mode picker, chip strip, ✕-clear, WIP badge (its Labels mode
  goes earlier, in P2 S7).
- Rename `settings.correctionCockpitOpen` to `settings.correctionPanelOpen` — the
  panel remains as the *worklist + recompute* home. Delete `settings.correctionCockpitMode`.
- Update `docs/UI.md`, `docs/inventory/FRONTEND.md`, `docs/todo/README.md`.
- Promote the durable parts of this plan into `docs/CORRECTION.md` (new area doc) once
  P1–P4 have shipped.

**Net LoC:** ~500–700 deletion (queue infra, chip strip, correctionSelections, mode
picker). The additions were estimated for the old P2 and have not been redone.

---

## References

- `docs/todo/CORRECTION_PLAN.md` — parent plan; §Phase 4 raster brush retires here.
- `docs/todo/COCKPIT_INTERACTIVITY_PLAN.md` — **superseded**; Phase 1 (outline layer)
  survives as P1 here. Delete on merge of P6.
- napari-vizsla — https://github.com/tlnagy/napari-vizsla (Shapes-layer contour overlay,
  `l`/`b` keybinds, autosave). Reference for Track toolstrip.
- napari Labels layer — https://napari.org (Paint/Erase/Fill/Pick + preserve-labels).
  Reference for Paint toolstrip.
- NucleoSegment — `/media/dominik/QUACK2/LONDON/LAPTOP_FILES/PycharmProjects/NucleoSegment`
  (sort combobox + `,`/`.` pager). Reference for P5.
- Current code:
  - `frontend/src/components/correction/CorrectionCockpit.vue` (to be shrunk)
  - `frontend/src/composables/useVwEditMode.ts` — the viewer's Edit mode, where P2 lands
  - `frontend/src/lib/labelCorrection.ts`, `lib/trackCorrection.ts` — the cockpit's queue-side code
  - `app/src/tasks/segment/correct_run.py`, `measure_labels_run.py`, `carry_over_run.py` — the rewrite,
    re-measure and carry-over whose parts *Update measures* reuses (P2, D6)
  - `python/cecelia/utils/label_sibling_utils.py` — nucleus / halo carry-over (P2 S6)
  - `api/src/viewer_api.jl` — `try_serve_slab` (labels branch), `pick-cell`, `pick-rect`, `peek`: the
    reads that apply the edit log
