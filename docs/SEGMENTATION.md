# Segmentation

Design reference for the cellpose segmentation pipeline and the extension points for future algorithms (e.g. optical flow).

---

## Data flow

```
Julia (cellpose.jl)
  → resolves input zarr path from ccid.json "filepath"
  → converts channel names → 0-based indices
  → writes JSON params to {task_dir}/tasks/cellposeSegment.{id}.params.json
  → spawns  app/src/tasks/segment/cellpose.py as subprocess
  → reads [PROGRESS] n/total from stdout
  → on success: writes label file list to ccid.json "labels" field

Python (cellpose_run.py)
  → opens OME-ZARR via zarr_utils.open_as_zarr
  → constructs DimUtils from OME-XML metadata
  → constructs CellposeUtils(params, dim_utils)
  → calls predict_from_zarr(im_dat)

SegmentationUtils.predict_from_zarr
  → computes global norm params from im_dat[-1] (lowest-res level) if normaliseToWhole=true,
    otherwise one window per frame from the frame in RAM (`_frame_norm_params`)
  → outer loop: T timepoints × XY tiles
  → inner loop: one model per tile → predict_slice → crop → accumulate into label arrays
  → post-processing per label type
  → base-nuc matching (if both present)
  → writes zarr outputs
```

---

## Label type convention

| matchAs value | Meaning | Output file |
|---|---|---|
| `"base"` | Primary segmentation (cytoplasm, membrane, or any single-channel cell body) | `{outputValueName}.zarr` |
| `"nuc"` | Nucleus segmentation, matched to base IDs by nucleus coverage (`match_nuclei_to_cells`) | `{outputValueName}_nuc.zarr` |

**'base' is always the primary type.** It is written to `{outputValueName}.zarr` (no suffix). Non-base types are written as `{outputValueName}_{type}.zarr`. There is no `{outputValueName}_base.zarr`.

For a cyto-only run (one model, matchAs="base"):
- Output: `labels.zarr` only

For a cyto+nuc run (two models, matchAs="base" and matchAs="nuc"):
- Output: `labels.zarr`, `labels_nuc.zarr`
- Nuc label IDs are re-mapped to match base IDs (`match_nuclei_to_cells`), one nucleus per cell: a nucleus belongs only to its home cell — the one holding most of it — and is kept when its **coverage** there (the share of the nucleus inside the cell) reaches `matchThreshold` (default 0.5); a cell offered several keeps the one it shares most pixels with. A nucleus two cells hold equally is ambiguous and left unmatched. Not IoU: a nucleus is a fraction of its cell, so IoU reads low for any cell larger than its nucleus (a HeLa nucleus is ~15% of its cell)
- `removeUnmatched=true` removes base cells with no matching nucleus

### Halo — a grown outline from the same segmentation

Not a `matchAs` type: `haloSize` (µm, 0 = off) adds `{outputValueName}_halo.zarr`, **derived** from the
final primary labels rather than segmented — after post-processing and nuc matching, so it carries
exactly the surviving ids. Measure reads it like any secondary store and writes
`halo_{measure}_intensity_N` columns, paired with the base row by id.

- Default: a **ring** — each object grown by `haloSize` minus the object itself, so a membrane marker
  is read around a nucleus without the nuclear interior diluting it.
- `haloWholeCell=true`: the whole grown object.
- Growth is `skimage.segmentation.expand_labels`, so neighbours never overlap — they split the gap.
  XY-isotropic in pixels, the same as `labelExpansion`.
- An edit drawn in the viewer moves outlines, so the halo is grown again round the cells it changed
  (`follow_siblings`): see *Update measures*.

The use case is a nuclear-stain-only segmentation: gate on the nucleus (DAPI, shape) and on
`halo_<marker>` for membrane markers. With a real membrane channel, segment it as `base` + `nuc`
instead. Unlike `labelExpansion`, which grows the base labels **in place**, the halo keeps the
nucleus outline. Ported from the old R version's halo mode (its Python `SegmentationUtils`,
`haloSize` / `haloWholeCell`). The task preview shows the base labels only.

`segment.ridges` offers the same two params (Advanced section): a ring around each fibre component, to
read a marker next to collagen. Its runner is not a `SegmentationUtils` subclass, so both share the
module-level `halo_labels` / `px_radius` in `segmentation_utils.py`. On a per-Z 3D run the growth is in
voxels on all three axes — the same as the other segmenters — so with coarse Z it reaches further in Z
than the µm value says.

---

## ccid.json `labels` field

Stored as a `Dict{String, Vector{String}}` — value_name → list of zarr filenames:

```json
{
  "labels": {
    "default": ["default.zarr", "default_nuc.zarr"]
  }
}
```

- Set on task completion through `register_label_files!` (`segmentation.jl`) — by every segmenter (derived from the `matchAs` values in params, plus `_halo` when `haloSize > 0`) and by `segment.importLabels`
- Read by `_load_image` in `image.jl` as `CciaImage.labels`
- Exposed to the frontend via `_image_payload` in `routes.jl` as `labels: Record<string, string[]>`
- Backward-compatible: bare string values in old ccid.json are wrapped in a 1-element list

---

## Output zarr layout

```
{task_dir}/labels/
  {outputValueName}.zarr/       ← base (primary) labels, multiscale OME-ZARR v2
    .zattrs                     ← multiscales metadata, axes=[t,z,y,x] (no C), coordinateTransformations
    0/                          ← full resolution
    1/                          ← 2× downsampled (if im_dat has > 1 level)
  {outputValueName}_nuc.zarr/   ← nucleus labels (same layout, only written if nuc model present)
```

Shape = image shape without the C axis. dtype = uint32.

The OME-ZARR metadata includes `axes` (lowercase, no C) and per-level `coordinateTransformations` with physical scale from OME-XML (Y/X scale doubled at each pyramid level).

**Every label store has as many levels as its image** — segmentation, `segment.ridges`,
`segment.branching`, `segment.update_measures` and the task-preview stores alike. Levels are built by
`zarr_utils.write_label_pyramid` (strided, so ids stay ids). The viewer reads a mask at exactly the
level it draws the image at; a store with fewer levels answers 409 there (`label_level` in
`api/src/viewer_api.jl`), and the viewer skips it and flags the row. Reading full resolution and
shrinking instead is not an option on a large tilescan. Correction edits level 0 and rebuilds every
lower level from it, so no level can still show a cell that was merged or removed.

### A taken output name is refused unless "Overwrite existing" is ticked

Every label writer — `segment.cellpose`, `segment.coastal`, `segment.ridges`, `segment.importLabels`
(and so the `…Measure` composites) and `segment.branching` — first calls `assert_labels_free`
(`segmentation.jl`), before it reads or writes anything. When the image registers the output name in
that writer's registry, or a file a run would write already exists, the run fails with "Labels
'default' already exist — use 'default_2', or tick Overwrite existing to replace them" ("Branches
'…'" for branching). The suggested name is the first free `{vn}_N` (`free_label_name`, registry and
disk), named first on purpose: the toggle replaces the user's data, so the easy next step — for a
person or an agent — is the name that doesn't. The registries are one table, `LABEL_REGISTRIES`: `labels` (`labels/{vn}.zarr`,
`{vn}_nuc.zarr`) and `branch_labels` (`branchLabels/{vn}.zarr` + `labelProps/{vn}__branch.h5ad`,
which branch pops are built on); a new registry is a row there, not a second guard.
**Overwrite existing** (one shared spec fragment, `tasks/fragments/overwriteLabels.json`, default off) lets it replace the set as before. Why: the
output name defaults to `default`, which is the name an image's segmentation most likely already has,
and replacing it silently orphans the measures, gates and tracks built on it.

- **Per image.** The writers are image-scope, so the check runs at the start of each image's run; in
  a multi-image run an image with a free name still runs when another image is refused.
- **Rename too.** `rename_value_name!` refuses a target that `_label_name_taken` finds in any
  registry, on disk included, before anything moves.
- **Before Run, in the form.** The output-name field warns "Exists — use 'default_2', or tick
  Overwrite existing" from the label sets the form already holds (`labelsTakenAdvisory`,
  `paramAdvisors.ts`). An unregistered store left on disk is invisible there and is still refused at
  Run. It checks the registry the spec declares (`outputRegistry`, `branch_labels` on
  `segment.branching`), the same declaration the run reads through `output_registry`.
- **Agents.** The autonomous MCP server refuses `overwrite: true` unless every output name carries
  the session prefix, and refuses it outright with no prefix — an unattended run can only replace its
  own outputs (`output_name_violations`, `mcp/cecelia_mcp/autonomous.py`). The observer guidance tells
  an interactive session to take the suggested name and never set `overwrite` on a name it didn't
  create unless the user asked.
- **Not the preview.** The task preview never calls `_run_task` and writes no store under the real
  name, so it is unaffected.
- Pinned by `label writers refuse a taken output name` (`app/test/suite/label_import.jl`). Writers are
  found from the SPEC — any task whose output is a `valueNameInput` in the `labels`/`branches`
  namespace — and each must call the guard before its runner and offer the toggle, so a new writer
  cannot slip past however it registers its stores.

### Stores are written staged, never in place

A run does not write `{outputValueName}.zarr` directly. It streams into a `{outputValueName}.zarr.partial`
sibling and that is renamed onto the final path only once the pyramid is complete — the
`zarr_utils.staged_store` idiom, which every store writer in the codebase uses (see the *Image /
OME-ZARR access* rule in `CLAUDE.md`).

A label store is also written with a **different compressor from an image store** — plain zstd rather
than the image default of blosc+byte-shuffle. Not an oversight: label planes are >99% zero, so what
compresses them is a long-range match across the whole plane, and blosc's small blocks plus the byte
shuffle both break those runs up (measured 1273-2019x against 794-1145x on two real stores). Both
label writers therefore pass `kind='labels'` to `zarr_utils.store_compressor`; see the constants there
before "unifying" the two.

The reason is specific to re-running a value_name that is **already registered**. The writer used to
`rmtree` its target and then fill it over minutes, so cancelling that re-run left `ccid.json`
advertising a store with most of its frames missing. On a multi-level image the next read raised
`KeyError: '1'`; on a **single-level** one — drift/AF/cellpose-corrected output, i.e. the common case —
there was no error at all: the unwritten frames read as zeros and `segment.measureLabels` and tracking
produced numbers from a partial segmentation. Staging makes a cancelled run a no-op on the previous
data.

Cancellation is a SIGKILL, so nothing cleans up: the `.partial` directory survives. That is the
intended trade (the alternative is deleting the user's data to tidy up) and it is invisible — nothing
in `ccid.json` names it. Settings → Data patches → **Remove leftover stores** is the broom
(`cecelia.utils.store_sweep`), and Settings → Storage reports the bytes on Scan so it announces itself
rather than waiting to be found.

**The sweep detects structurally, not by name**, because a name list only ever covers the writers
someone remembered. `*.partial`/`*.superseded` catches everything that opted into `staged_store` — AF,
drift, cellpose-correct, crop. **Import does not opt in**: bioformats2raw writes straight to the
FINAL name and a cancel leaves a
half-written store called `ccidImage.ome.zarr` — which a name-based sweep actively *skipped* as a real
store — plus `_stage_src`, a full local copy of the source that is often larger than the store itself.
So on top of the name fast path:

| `why` | Test |
|---|---|
| `unregistered` | a store in a store location no `ccid.json` entry names (a cancelled import is unregistered *by construction* — registration is the last thing a successful run does) |
| `incomplete` | `.zattrs` declares levels 0..N, fewer exist on disk — catches a truncated store even at a registered path (the `KeyError: '1'` case) |
| `scratch` | import scratch (`_stage_src`) — neither a store nor suffixed |

Two guard rails, because a sweep that deletes the wrong directory is worse than the disk it reclaims:
the orphan check is scoped to **store locations only** (`0/`, `labels/`, `branchLabels/` — `data/`,
`qc/`, `gating/` and `labelProps/` are legitimately unregistered and deleting them would take the
user's analysis), and an unreadable `ccid.json` reports **nothing** rather than everything.

---

## Python class hierarchy

```
python/cecelia/utils/segmentation_utils.py        SegmentationUtils (base)
python/cecelia/utils/cellpose_utils.py            CellposeUtils(SegmentationUtils)
python/cecelia/utils/coastal_utils.py             CoastalUtils(SegmentationUtils)
app/src/tasks/segment/cellpose_run.py      entry point (named _run to avoid shadowing the cellpose package)
app/src/tasks/segment/coastal_run.py       entry point
```

Further algorithms subclass `SegmentationUtils` and implement `predict_slice`.

### The Julia half — `app/src/segmentation.jl`

Swapping the algorithm is a Python concern (one subclass, one `predict_slice`), but a new backend also
needs a Julia task handler, and most of what that handler does with its *output* is not specific to any
algorithm. Those pieces live in `app/src/segmentation.jl` (and its QC tail in `app/src/qc/segment.jl`, with the rest of the QC layer) so a second backend adds a `_run_task` and
its own param translation, and nothing else:

| Helper | What it owns |
|---|---|
| `segment_label_files(vn, models)` | the output filename convention — mirrors `_store_path` in `segmentation_utils.py` |
| `register_label_files!(img, vn, files)` | recording the finished set in `ccid.json` `labels` |
| `segment_live_outputs(params)` | the live-preview declaration (below) |
| `segment_qc_findings(counts)` | per-type counts → advisory QC findings (`app/src/qc/segment.jl`) |
| `seg_object_qc_findings(stats; diameter_um)` | object sizes + per-frame counts → the `seg.*` findings (*QC findings* below; `qc/segment.jl`) |
| `bank_segment_qc!(img, fun, vn, qc_out_path; …)` | the shared QC tail every segmenter calls: read the runner's file, bank, log (`qc/segment.jl`) |

What stays in the task's own `.jl`: resolving the input image, translating params for the backend, and
any model/checkpoint lookup (for cellpose: `BUILTIN_CELLPOSE_MODELS` + `cellpose_model_path`).

### `SegmentationUtils` responsibilities
- XY tiling with overlap (`blockSize`, `overlap`)
- Intensity window (`normaliseToWhole`). **On** (default): one window for the whole image, from the
  lowest-res level (or a streamed histogram on a single-level store). **Off**: one window per FRAME,
  over the whole frame (`_frame_norm_params`, the same `(100 - p, p)` percentiles of non-zero voxels),
  for a movie that bleaches or brightens. Never per tile: before this, Off fell through to each
  engine windowing its own tile, which gives every tile its own brightness on a tiled image. The
  preview does the same over the previewed timepoint's frame, at the lowest-res level.
  - **Cached per image** (`norm_cache`), because the range is a property of the image and the
    percentile, not of the run — it was recomputed from scratch every time, and two model groups over
    the same channel paid for it twice inside ONE run. Measured on `zolIMa/fXgbTl` (single level, so
    the streaming path): 4.65 s per channel, of a 608 s `segment.coastalMeasure` run — and gone on
    every rerun that changes a threshold. The key records WHICH derivation produced it (`pyr` for the
    lowest-res proxy, `stream` for the full-resolution histogram, `stream<N>` for the preview's
    subsampled read): those are different answers to the same question, and which one runs depends on
    how many levels the caller opened, so nothing about the store can distinguish them.
- Global label ID tracking — `max_labels[match_as]` incremented per tile so IDs are unique across tiles and timepoints
- Tile merge: a later pass fills only unlabelled pixels (`fill_unlabelled`)
- Tile seam stitching (`labelOverlap > 0`): both tiles beside a seam predict the overlap band, so a cell cut by the seam is matched by IoU of those two predictions and takes one id (`_stitch_tile_seams`). The written labels cannot be matched: two tiles never share a pixel
- Post-processing: erosion, expansion, min/max size filter, XY border clearing, Z depth clearing (per timepoint)
- Base-nuc matching by nucleus coverage (`match_nuclei_to_cells`)
- Writing multiscale OME-ZARR output

### `CellposeUtils` responsibilities
- GPU detection (CUDA → MPS → CPU)
- Model loading and caching (`_get_model`)
- Channel preparation: threshold → median/gaussian filter → percentile normalise
- Calling `cellpose.model.eval` with correct channel stacking; 3D stitching via `stitch_planes` (v4)
- Declaring its channels (`_model_channels`) and reading them through `tile_channel`
- Physical diameter conversion: `cell_diam_um / phys_size_x` → pixels
- Returns a single `uint32` label array per call

### `CoastalUtils` responsibilities — the temporal segmenter
- Declaring `TEMPORAL_RADIUS` so the base supplies a window of frames around each tile
- Reading the model's manifest for the metric set it was trained on
- Projecting the window to one channel at the *global* photometric scale
- Per-Z 2D + `match_masks_3d` for 3D stacks
- Returns a single `uint32` label array per call

### `predict_slice` signature (current implementation)
```python
def predict_slice(self, tile: np.ndarray, model_params: dict, norm_params: dict | None,
                  window: TemporalWindow | None = None) -> np.ndarray:
    """
    tile: [C, Z, Y, X] for 3D images, [C, Y, X] for 2D
    model_params: one entry from the 'models' JSON dict (with 0-based channel indices)
    norm_params: per-channel (norm_min, norm_max) from normaliseToWhole, or None
    window: the same tile through time (`window.frames` = [W, ...tile axes]); ONLY when
            TEMPORAL_RADIUS > 0
    Returns: uint32 label array [Z, Y, X] or [Y, X]
    """
```

Called once per model per tile in the outer loop. The outer loop in `segmentation_utils.py` handles multi-model iteration and accumulates results by `matchAs`.

**2D vs 3D is decided once, by the base, from `is_3D()`** — never by an engine from `tile.ndim`. A
single-plane image keeps a length-1 Z axis in its store whenever the source had one, so the base drops
that singleton Z at read time (`drop_z` in `predict_from_zarr`): the tile, the temporal window and the
frame buffer are all 2D, and only the store write puts the axis back. An engine may then branch on
`tile.ndim` safely. `check_rank` raises at the source if a tile or a returned mask has the wrong rank.
Handing an engine `[C, 1, Y, X]` used to send it down its 3D branch while the base cropped as 2D — a
crash on every single-plane image bigger than one tile (#1551). The task preview keeps the same
contract (`[C, Y, X]`, checked) at its two `predict_slice` call sites.

---

## Tiling

`_create_xy_tiles(H, W)` generates `(read_yx, write_yx, crop_yx)` tuples:
- `read_yx` — slice with overlap padding (what we read from the zarr)
- `write_yx` — slice without overlap (where we write to the label array)
- `crop_yx` — `(pad_top, pad_bottom, pad_left, pad_right)` amounts to trim from the prediction

After prediction, `_crop_masks` trims the overlap, then `_write_tile_to_arr` merges, filling only pixels an earlier model group left unlabelled.

**Only the channels the models use are read.** `predict_from_zarr` reads one whole frame and tiles
it in RAM, so the frame's channel count is the run's memory, whatever the tile size. An engine
declares its channels per model group (`_model_channels`: cellpose's cell + nucleus, coastal's
cell). The base reads their union (`_context_channels`) into both the frame and the temporal window,
and an engine that declares nothing still gets every channel. Narrowing renumbers the channel axis,
so a subclass reads a channel through `tile_channel(tile, ch)` (or `TemporalWindow.channels`), never
`tile[ch]`. On a 25-channel 16898 × 20329 tile scan segmented on one channel, the frame went from
17 GB to 0.7 GB, and the whole cellpose run peaked at 6.0 GB (measured 2026-10-29,
`4rNbMp/f8gzA2`). The window was narrowed first: on a 4-channel movie where coastal projects one
channel, the all-channel window read was 3.14 s of a 9.35 s timepoint (`zolIMa/fXgbTl`).

### Auto tile size and overlap

`blockSize` and `overlap` default to **Auto** (`tile_budget.py`). Nobody can pick a tile size from the
image alone: it depends on the engine, cellpose's rescaling, the number of planes, and how much RAM
and GPU memory is free **when the run starts**. A browser viewer on the same laptop can hold 6 of
8 GB of GPU memory, so the card's total memory is the wrong number to plan with.

- **Tile size.** Resolved in the Python runner (`SegmentationUtils.resolve_block_size`), so it reads
  the machine the run is on, an HPC node included. The rule is the whole frame if it fits, otherwise
  the largest tile that does, rounded down to 256 px, never below 256.
  - Each engine declares what a tile pixel costs (`_tile_cost` → `TileCost`). The budget is 70% of
    free RAM, minus the frame and label buffers the run already holds, and 80% of free VRAM, minus
    the engine's fixed GPU cost. A limit the machine cannot report (RAM on Windows, VRAM without
    CUDA) is skipped, not guessed.
  - An engine with no measured cost gets the whole frame.
  - A bigger tile is not faster per pixel (flat from 1024 px up, below), only seam-free, so the
    safety margin costs nothing but seams.
- **Overlap.** 1.5 × the object size (`_object_size_um`: cellpose's `cellDiameter`, coastal's
  `seedSize`), converted with the pixel size. The seam stitch matches each tile's prediction of a
  band `overlap` px either side of the seam (`_collect_seam_strips`), so a band narrower than a cell
  holds only fragments. At overlap 0 the stitch matches nothing.
- **The log says what Auto picked**, e.g. `>> tiling: auto: whole frame (2024 px fits in gpu memory);
  overlap 44 px`. The preview's "Run would tile this" warning resolves the size the same way
  (`_run_block_size`). The preview worker holds its own model on the GPU, so it errs towards
  predicting tiles.
- **Out of memory.** Auto plans with a margin, but another process can take memory mid-run. The run
  then stops (`predict_or_stop`) with one line: `Ran out of GPU memory at 4096 px tiles. Set Tile
  size to 2048 px (Image tiling), or close viewer tabs to free GPU memory, and run again.`
- **Naming the viewer.** There is no up-front "close the viewer" warning: Auto already plans around
  the viewer's GPU memory, and the only cost is more seams. The viewer is named only when GPU memory
  limited the tile (`… (limited by free gpu memory; close viewer tabs to free GPU memory for larger
  tiles)`) or stopped the run. Without CUDA (Apple MPS) free GPU memory can't be read, so only the
  out-of-memory line says it.

Cellpose's cost (`CellposeUtils._tile_cost`), measured on `cpsam_v2` on an RTX 2000 Ada (8 GB) and
33 GB RAM (2026-10-29), per pixel of the padded tile:

| | GPU | RAM |
|---|---|---|
| one plane | ~2.5 GB fixed + ~580 B per px **after** cellpose rescales to diameter 30 | ~70 B / px |
| stitched stack | the same per plane (planes go through one at a time) | ~35 B / px / plane |

Calibrated against these sweeps:

| `f8gzA2`, 2D, 8 µm at 0.16 µm/px (×0.36 rescale) | s | s/Mpx | RAM Δ GB | VRAM reserved GB |
|---|---|---|---|---|
| 1024 | 1.0 | 1.0 | 0.12 | 2.88 |
| 2048 | 5.4 | 1.3 | 0.36 | 3.04 |
| 4096 | 24.1 | 1.4 | 1.24 | 5.98 |
| 6144 | 63.0 | 1.7 | 2.63 | 7.48 of 8 |

The 3D figure is from the whole 2024 px `FtGoJO` frame (26 planes) after `stitch_planes`: 5.4 GB peak.
How the RAM term changes with the diameter has not been measured yet; the GPU term follows cellpose's
rescale by construction.

**Coastal declares no cost yet, so its Auto is the whole frame.** That is what every coastal run has
used: its intravital frames are a few hundred to ~1000 px. One measured point so far:
`zolIMa/fXgbTl` (420 × 441, 32 planes, 4 channels, ±8-frame window) peaked at 9.2 GB RAM and
0.8 GB GPU over 31 frames. Its memory is the temporal window and the flow caches, not the model.
A cost model needs a second frame size.

### Blank tiles are skipped

A tile is skipped (`_tile_is_blank`) when every channel its model group reads is at or below the low
end of that channel's intensity window: whole-image, or the frame's with `normaliseToWhole` off.
That is lossless, not a heuristic. The engine maps the low end to 0 and clips, and thresholds and
filters before that only lower or smooth, so such a tile would reach the model as all zeros.
- **Engines opt in** (`_blank_is_empty`) only if they find nothing in zeros. Cellpose does unless
  `invert` is on, since inverted zeros are ones; it returns no labels for all-zero 2D and stitched 3D
  input (checked on `cpsam_v2`).
- **Coastal does not opt in.** Its tile carries a temporal window that can bring in signal from
  other frames.
- **A channel without a window** (too empty to have one) is never skipped.

On a tile scan these are the tiles outside the tissue. `4rNbMp/f8gzA2` (16898 × 20329, 1024 px tiles):
- 70 of 340 tiles skipped;
- 459 s → 411 s;
- labels byte-identical to the run without the skip.

The other two lymphoid scans in that set have no blank tiles. Patchworks' empty-tile skip
thresholds by Otsu instead, which is lossy: a cell dimmer than the cut is dropped.

### Seam stitching rule and seam QC

**The rule stays IoU ≥ `labelOverlap`, greedy and one-to-one.** Patchworks' alternative was compared
on the same tile predictions: mutual best match where the overlap covers at least half of the smaller
piece. It made no difference.

| 512 px tiles vs the same crop segmented as one tile | splits | merges |
|---|---|---|
| `f8gzA2` 2048 px crop (2D), stitching off | 218 | 52 |
| IoU ≥ 0.25 (current) | 39 | 35 |
| overlap of the smaller ≥ 0.5, mutual best | 40 | 35 |
| `FtGoJO` 1024 px crop, 26 planes, stitching off | 1391 | 1355 |
| IoU ≥ 0.25 (current) | 1287 | 1284 |
| overlap of the smaller ≥ 0.5, mutual best | 1294 | 1292 |

In 2D the stitch repairs ~82% of the seam splits. In 3D most of the disagreement with the one-tile
reference is not at the seams at all (it is there with stitching off as well), so no seam rule can
remove it.

**One-to-one stays: a many-to-one repair was measured and guesses.** When one tile sees one cell and
its neighbour sees two pieces, one-to-one keeps the second piece apart. On synthetic discs that
leaves a cell cellpose split on one tile's crop as two labels (the golden test's overlap-24 case).
A repair was tried: join the leftover pair when one cell sits closer to the frame's median cell
area (log scale) than the two parts do. It fixed the synthetic case, but on the crops above, judged
against the one-tile reference:

| crop | joins the reference agrees with | joins it calls a merge |
|---|---|---|
| `f8gzA2` 2D | 4 | 5 |
| `FtGoJO` 3D | 2 | 2 |

The other tiebreakers tried offline on the same tile predictions were how much of the extra piece
the neighbour's cell contains, and trusting the tile where the cell sits further from its edge. None
did better than chance. These are cells where cellpose's call depends on the crop, and the labels
carry no more evidence than either tile had. Removing the disagreement needs the network outputs
blended across tiles before masks are drawn (cellpose's own tiling does this), which brings back
the whole-frame flow arrays the tiling exists to avoid.

**Seam QC (`seg.seam_cuts`, info).**
- **What is counted.** On a tiled run, `seam_contacts` counts, after the stitch, the pixels where two
  *different* labels touch across each seam line. It counts the same across control lines halfway
  through each tile. A joined seam looks like any other line through the tissue; an unjoined one
  leaves two ids touching along every cell it cuts.
- **Where the verdict lives.** The counts ride in `objectStats.seam`; Julia decides
  (`seg_seam_qc_findings`): at least 20 seam contacts, and a seam rate ≥ 10× the control rate.
- **Calibration.** On the 2D crop above, stitching off gave 6520 seam vs 52 control contacts (ratio
  ~167); stitched gave 72 vs 52 (~1.9). That is why the cut-off is 10, not patchworks' 2.

Z: each plane is segmented in 2D, then stitched across Z (`stitchThreshold`). No explicit Z tiling
is done. Cellpose's stitched eval runs three steps:
1. per-plane masks with the size filter off;
2. `stitch3D`;
3. holes filled and objects under 15 voxels removed on the stitched volume.

`CellposeUtils` runs the same three steps with its own stitch (`stitch_planes`). `stitch3D` builds
a dense overlap matrix of (labels on a plane) × (largest id so far), so its cost grows with the
square of the tile area. `stitch_planes` uses the same matching rule over only the label pairs
that share a pixel.

| 26-plane FtGoJO tile | `stitch3D` | `stitch_planes` |
|---|---|---|
| 1024 px | 77.7 s, 3.6 GB | 73.9 s, 3.2 GB (labels byte-identical) |
| 2024 px (whole frame) | 1242 s, 21.3 GB | 265 s, 5.4 GB |

At 2024 px the outputs differ, and both differences are `stitch3D` defects:
- **24 objects merged across the tile.** Each is a cell on the last plane that took the id of an
  unrelated cell about 1500 px away, which spans every plane. The id offset is the same (65,098) in
  every case, which points to a 16-bit id wrap inside `stitch3D` (not traced further). There is no Z
  gap between the two, so `split_z_gaps` cannot repair it.
- **29 fragments under 15 voxels kept.** They were one colliding id when the size filter ran, and
  only became separate objects in `split_z_gaps` afterwards.

`stitch_planes` produces neither.

`stitch3D` also reuses ids across an empty plane before its first match, so two cells several planes
apart can come back as ONE label whose centroid sits in the gap. `stitch_planes` gives every
unmatched label a fresh id instead. `split_z_gaps` (`cellpose_utils.py`) still runs after every
stitched call: a correct stitch passes through it unchanged. The cellpose 3 opt-in path runs the
same per-plane eval + `stitch_planes` — `stitch3D`'s defects are version-independent.

---

### Skipping the padding a drift correction added

A drift-corrected canvas holds each frame at its own offset and zeroes the rest, and the whole
z-stack goes to the model in **one** call (cellpose stitches across z internally) — so the padding
costs real GPU time and produces nothing. Measured 2026-08-12 across the stores on this machine that
carry a valid box: **24.0% fewer plane-frames** segmented overall, **55.6%** on the worst image
(8 valid planes in an 18-plane canvas, `kSUFux/PsD5Xc`).

Two qualifications on those numbers, both of which cost more than the difference between them:

- **They are per-store, and 8 of the 25 corrected stores here have no valid box** — every `4kS67f`
  one, all corrected before the box existed. `read_valid_box` returns `None` for them, so the skip
  is a no-op and 20,493 plane-frames are still segmented as padding. Across *all* corrected stores
  the saving is therefore **21.6%**, not 24.0%. A store gets the box by being re-corrected; there is
  no backfill (only one of the eight still has its `drift_shifts.json`, and recovering the rest
  would mean deriving the box from pixels).
- **They moved when the drift estimator improved, and will move again.** The figures above were
  28.2% / 63.6% before `multiLag` landed (#524) — a better trajectory needs less canvas, so the
  padding it leaves behind shrinks and the skip has less to skip. Padding fell on 14 of the 17
  boxed stores, held on 3, and rose on one 7-frame image. **Treat these as a snapshot of this
  machine's data, not a property of the feature.**

Per timepoint the frame is narrowed to that frame's valid span (`docs/ARCHITECTURE.md` → *The valid
box*) on **Z, Y and X**; tiling, inference, post-processing and nuc/cyto matching all run unchanged on
the reduced frame. Only the **write** puts it back at its offset, so the label store keeps its full
shape with the skipped region zero.

**XY was added later than Z, and only because it was measured.** Drift pads XY exactly as it pads Z,
but how much that is worth is entirely per-image and the two answers are far apart:

| image | drift | canvas | real frame | XY padding |
|---|---|---|---|---|
| `zolIMa/Dml3RG` | 5.8 px | 1039 × 1060 | 1036 × 1055 | **0.4%** — not worth a read |
| `WIaUjL/p6t4mC` | 139.9 px | 605 × 617 | 512 × 512 | **30% of the frame** |

On `p6t4mC` that measured **21.7% off the cellpose call** (17.3 s → 13.6 s per timepoint, idle GPU) —
less than the 30% area saving, because per-slice overhead does not shrink with the slice. It also
removed **6–7 labels per timepoint that cellpose was finding in pure padding**.

> **Unlike the z skip, the XY skip is NOT output-preserving.** The model is handed a
> differently-*sized* image, so its internal tiling lands differently and masks near the data edge
> shift: measured **99.62% foreground agreement** and **1.4–2.7% fewer cells** on `p6t4mC`. Some of
> that drop is the spurious padding labels above, which is a correction; the rest is edge effects,
> which is a change. Re-running an existing segmentation will therefore not reproduce its old cell
> count. The z skip has no such caveat — dropping all-zero leading/trailing planes cannot move a mask.

**This is a property of the base class, not of cellpose.** It lives in
`SegmentationUtils.predict_from_zarr` — the one entry point every backend goes through — so a
subclass gets the skip by implementing `predict_slice` and nothing else. `CellposeUtils` and
`CoastalUtils` both do; so does any custom module that subclasses the base.

- **A skip, never a crop.** Each frame sits at its own offset *because* the correction aligned them
  in a shared canvas; cropping per frame would put them back out of register.
- **Safe by construction.** A valid box is a contiguous `[start, stop)`, so narrowing an axis to it
  can only drop LEADING/TRAILING slices. Interior slices inside the span survive, and the dropped ones
  are all-zero — on z, no labels for `stitch_threshold` to link across, so the stitching semantics
  inside the span are unchanged rather than assumed to be.
- **Ambiguity widens, never narrows** (`_valid_span`, with `_valid_z_span` as the named z spelling
  that carries the z-specific rationale): no box, no entry for that axis, a degenerate range, or a
  span under two slices all fall back to the full extent. One plane is not meaningfully 3D. Missing
  cells is a real cost; doing the work anyway is only the status quo.
- **Tiles are cut over the narrowed frame**, so the tile count can differ per timepoint. Every span is
  therefore resolved up front rather than inside the loop — the progress total has to be known before
  the first tile is reported.
- **The label store records the span it segmented**, so a consumer knows those planes are zero
  because nothing *ran* there, not because nothing was *found*.
- **Every array for one `predict_slice` call is narrowed together.** A temporal backend
  (`TEMPORAL_RADIUS > 0`, i.e. coastal) is also handed the tile through time, and that window is read
  from the full store rather than from the timepoint already in RAM — so the narrowing has to be
  applied to it as well. It was not, at first: the tile arrived at the valid span and the window at
  full depth, and since coastal predicts *from the window*, its mask came back the wrong depth and
  the write raised a broadcast error. So coastal was broken on any drift-corrected 3D image between
  the skip landing and this fix. Pinned by `TemporalWindowMatchesTheTileTest`.
- **`clearDepth` changes meaning — deliberately.** It clears labels touching the first and last z
  slice of the array it is given. Before the skip that array was the whole padded canvas, so those
  faces were padding: all zero, nothing to clear, and `clearDepth` was a silent **no-op** on every
  drift-corrected image. With the skip it acts on the real top and bottom of the *acquired* stack,
  which is what the option means. Results therefore change for anyone running `clearDepth` on
  drift-corrected data — cells the padding used to shield are now cleared. Pinned by
  `ClearDepthMeetsTheSkipTest`.
- **`clearTouchingBorder` changes the same way, for the same reason.** Its Y/X edges used to be
  padding — all zero, so no label ever touched them and the option was a silent **no-op** on
  drift-corrected data. Under the XY skip it acts on the real acquired frame boundary, which is what
  it means. Pinned by `ClearTouchingBorderMeetsTheXYSkipTest`.
- **The temporal window needs the XY offset added back.** `read_yx` addresses the *narrowed* frame,
  but the window is read from the full store — so passing the index straight through reads the wrong
  part of the image. The same trap as the z one above, one axis over, and silent rather than a
  broadcast error. Pinned by `TemporalWindowMatchesTheTileInXYTest`.
- **Normalisation is unaffected.** `normaliseToWhole` computes its percentile once from the full
  store *before* the timepoint loop, and it already excludes background zeros — so the padding never
  contributed to it and narrowing the stack cannot move it.

Nothing changes for a store that never padded — `read_valid_box` returns `None` and the whole stack
is segmented, which is most images.

## Parameters (cellpose.json → cellpose.jl → cellpose.py)

| Param | Type | Default | Notes |
|---|---|---|---|
| `valueName` | valueNameSelection | "default" | Which image version to segment |
| `outputValueName` | text | "default" | Output subdirectory name |
| `models` | group (repeatable) | see below | One entry per model |
| `models[].model` | select | "cpsam_v2" | v4 model name (`cpsam_v2` / `cpsam`) or path to a v4 custom checkpoint |
| `models[].matchAs` | select | "base" | "base" = primary, "nuc" = nucleus |
| `models[].cellChannels` | channelSelection | [] | Channels for cell signal; merged via np.maximum |
| `models[].nucChannels` | channelSelection | [] | Channels for nucleus signal (passed to cellpose as second channel) |
| `models[].cellDiameter` | float (µm), 2–60 | 10 | Converted to pixels using OME-XML physical size |
| `models[].normalise` | float, 90–99.99 | 99.9 | Upper percentile for intensity clipping |
| `models[].medianFilter` | int | 0 | Median filter kernel (0=off) |
| `models[].gaussianFilter` | float | 0.0 | Gaussian sigma (0=off) |
| `models[].threshold` | int | 0 | Absolute intensity gate; pixels below set to 0 |
| `models[].stitchThreshold` | float | 0.2 | Z-stitch threshold (0=2D per slice, no stitch — see *Cellpose 4* below) |
| `models[].cellprobThreshold` | float, −6–6 | 0.0 | cellpose `cellprob_threshold`; lower grows masks into dimmer signal |
| `models[].flowThreshold` | float, 0–2 | 1.0 | cellpose `flow_threshold`; masks with flow error above it are dropped, 0 = keep all |
| `models[].invert` | bool | false | Invert the cell channel (dark cells) — done by us, see *Normalisation* below |
| `models[].augment` | bool | false | cellpose `augment` (flipped passes); ~3× slower on cpsam |
| `blockSize` | int (px) | 512 | XY tile size |
| `overlap` | int (px) | 64 | XY tile overlap; provides border context and seam zone for stitching |
| `labelOverlap` | float | 0.25 | Min IoU to join a cell cut by a tile seam; 0 = off |
| `matchThreshold` | float | 0.5 | Share of a nucleus that must lie inside its cell to be matched |
| `removeUnmatched` | bool | false | Remove base cells with no matching nucleus |
| `minCellSize` | int (px) | 0 | Remove labels smaller than N pixels |
| `cellSizeMax` | int (px) | 0 | Remove labels larger than N pixels (0 = off) |
| `labelExpansion` | int (px) | 0 | Expand label boundaries outward |
| `labelErosion` | int (px) | 0 | Erode label boundaries inward |
| `haloSize` | float (µm) | 0 | Also write `{vn}_halo.zarr`, grown from the base labels (see *Halo*) |
| `haloWholeCell` | bool | false | Halo is the whole grown object, not the ring |
| `clearTouchingBorder` | bool | false | Remove cells touching XY image border |
| `clearDepth` | bool | false | Remove cells touching first/last Z slice (3D only) |
| `normaliseToWhole` | bool | true | One intensity window for the whole image; false: one per frame (never per tile) |
| `useDask` | bool | false | Load image as Dask array |

The Julia handler converts channel names → 0-based indices before writing params JSON.

### Cellpose 4 (Cellpose-SAM)

cecelia runs **cellpose >= 4.2**. Four things about v4 are load-bearing here, all verified against
`4.2.1.1` (see `docs/todo/CELLPOSE_V4_PLAN.md` for the migration record):

1. **One model.** `cpsam_v2` (and `cpsam`, the v1 release, kept so an older run still resolves). The
   v3 zoo — `cyto3` / `cyto2` / `cyto` / `nuclei` — is gone. Weights (~1.2 GB) come from
   HuggingFace into `~/.cellpose/models` (`CELLPOSE_LOCAL_MODELS_PATH` relocates that), fetched by
   one visible job, never inside a request — see *Model weights* below.
2. **A v3 model name is rejected, not translated.** v4 answers an unknown `pretrained_model` with a
   log warning and loads `cpsam_v2` anyway, so a saved `cyto3` run would silently come back as a
   different segmentation. `cellpose_models_for_python` raises instead (`RETIRED_CELLPOSE_MODELS`).
   Old runs cannot be reproduced — there is no v4 path to a cyto3 result.
3. **v3 checkpoints cannot load.** cellpose itself raises *"This model does not appear to be a CP4
   model"*. A custom checkpoint has to be trained on v4.
4. **Cost tracks pixels, not cells.** cyto* rescaled the image to a canonical diameter; cpsam runs
   fixed 256 px tiles. Measured on an RTX 2000 Ada (8 GB): 0.28 s / 1.03 s / 4.14 s for
   256² / 512² / 1024², ~1.5 GiB peak VRAM. `diameter` is still honoured (it rescales to 30 px).

`stitchThreshold = 0` also takes a different call path: `eval(z_axis=…, stitch_threshold=0)` is a
`ValueError` in v4, so a Z stack with no stitching is passed plane-by-plane instead. Same result as
v3 — labels numbered independently per plane — see `test_cellpose_v4_callpath.py`.

**Against known truth.** `test_segmentation_golden.py` runs real cellpose on discs drawn at known places
(20 cells, 113 px each, a row and a column across the 64 px tile seams) at the app's default tiling and
seam settings: whole-frame, in 2 × 2 tiles, and as a Z stack in 2 × 2 tiles. It fails when a seam
splits a cell (30 labels with the seam stitch disabled), two discs share a label, or an area drifts
more than 20%. The discs are bright-centred like cells: flat-topped ones are ambiguous to cellpose,
which split one inside a single tile at some crops. Opt-in (`CECELIA_SEGMENTATION_GOLDEN=1`), it runs weekly and on segmentation or
dependency changes in `.github/workflows/verify-segmentation-golden.yml`.

### Normalisation — ours, never cellpose's

Every channel is windowed to [0, 1] in `_prepare_channel` (the `normalise` percentile, global when
`normaliseToWhole`), and `eval` gets `normalize=False`. Left at cellpose's default it re-stretches each
tile to that tile's own 1st–99th percentile: a dim background-only tile (mean 0.05) came back at the
same 0.50 as a full one, which undoes `normaliseToWhole`. On a single-tile image the effect is small
(foreground IoU 0.95–0.97 against the old call on a CART slice); it matters on tiled mosaics. Because
cellpose no longer normalises, its own `invert` is unavailable — `invert` flips the cell channel here.

**Which knob first.** On a dense CART intravital slice (512², 0.91 µm/px, `cpsam_v2`), the default
`flowThreshold = 0.4` dropped about half the cells (100 → 212 at 1.0 on a bright plane, 72 → 117 on a
dim one); 1.0, 2.0 and 0 gave identical masks, so past ~1 it is effectively off. `cellprobThreshold`
interacts with it: at −2 with the flow check still on, masks grow and then fail it (100 → 32); with
the flow check relaxed, −2 tiles the background. Raise `flowThreshold` first, then nudge cellprob.
That run is why the default is 1.0 rather than cellpose's 0.4 (outlines checked by eye on that slice).

### Cellpose v3 (Mac-only opt-in)

Cellpose 4 (Cellpose-SAM) is a ~300M-param transformer and runs slowly on Apple Silicon MPS — a
lot of its attention/norm ops either fall back to CPU or run on unoptimised Metal shaders. On
CUDA it's fine. The cellpose 3 CNN models (`cyto2`, `cyto3`) are ~10× faster on MPS, so on Mac
we offer them as a second pixi environment.

**Not enabled by default.** `[feature.cellpose-v3]` in `pixi.toml` is scoped
`platforms = ["osx-arm64"]` and the env is a **non-default** environment — `pixi install` does
NOT install it, and neither does a fresh app install. Users opt in from inside the app: pick a v4
model on Mac and the model dropdown shows an inline **Install cellpose-v3 (~500 MB)** button (the
`cellposeModelAdvisory` param advisor). Clicking it POSTs to `/api/system/envs/install`, which
runs `pixi install -e cellpose-v3` as a jobs.jl-tracked background job and pre-warms the cyto2 +
cyto3 weights so the first segmentation does not stall on cellpose's server.

**Which env runs the task.** `BUILTIN_CELLPOSE_MODELS` (in `app/src/config/models.jl`) tags each entry
with `backend :: :v3 | :v4 | :dino`. `cellpose.jl::_run_task` reads the picked model's backend and passes
`env = :cellpose_v3` to `run_py`, which resolves to `.pixi/envs/cellpose-v3/bin/python`. Mixed
v3+v4 in one task is refused up front — one task = one env. Missing v3 env fails LOUDLY with a
message pointing at the Install button (never a silent fallback to v4 that would return different
labels).

**Which call path runs inside the env.** `cellpose_utils.py` reads the installed cellpose's major
version from the package metadata (`importlib.metadata.version`; cellpose defines no
`__version__`) and branches `_get_model`/`predict_slice` on it. Nobody without a Mac can run the
v3 env, so `.github/workflows/verify-cellpose-v3.yml` runs real cyto3 through `predict_from_zarr`
on a macOS arm64 runner (CPU) whenever the cellpose code or the pixi env changes.
While [#3453](https://github.com/schienstockd/cecelia/issues/3453) is open it runs only by hand:
`gh workflow run verify-cellpose-v3.yml --ref <branch>`.

**Shipped v3 models.** Only `cyto2` and `cyto3`, the two built-ins. Both auto-download from
cellpose's own server (~25 MB each) into `~/.cellpose/models/`; the install job fetches both
(`cecelia.utils.model_weights`) right after the env, so the download happens once, up front. `nuclei` and the tissue-specifics are
deferred until someone asks. Custom v3 checkpoints are not on the drop path today — the
`<config_dir>/models/cellposeModels/` slot is for v4 files, per the resolver above.

**Model weights.** Cellpose loads a built-in model's weights on first use, and for `cpsam_v2`
that is ~1.2 GB — inside a preview request it outlasts the browser's timeout. So weights are
fetched by one background job, `model-weights:<model>` (`api/src/system_api.jl`, through `run_py`
→ `python/cecelia/utils/model_weights.py`), from three places: the installers (`install.sh` /
`install.ps1`, non-fatal); app start when missing (installed apps only, so a dev checkout or CI boot
never starts one); and a preview that needs them, which gets a coded `weights-downloading` reply
("Downloading model") and re-runs when the job ends. The job shows in the Task Manager and is
retried by previewing again. `CECELIA_SKIP_MODEL_WEIGHTS=1` turns off the installer and app-start
fetches. A system-scope install fetches into the installing account's home; other accounts get
theirs at app start. A segmentation *task* with no weights still downloads inside its own run —
that is a visible, cancellable task already.

**When v3 is NOT the answer.**
- On Linux / Windows with a CUDA GPU: v4 is already fast — the advisor does not fire and the v3
  env is not installable.
- On an Intel Mac: `osx-arm64` scoping rejects the env. If someone with an Intel Mac needs this,
  add `"osx-64"` to the feature's `platforms` and expect a slower run than on MPS.
- For image types v4 handles better (dense tissue): v4 stays selectable and produces better
  results even on MPS — the advisor is a *recommendation*, not a block.

Full plan: [`docs/todo/CELLPOSE_V3_OPTIN_PLAN.md`](todo/CELLPOSE_V3_OPTIN_PLAN.md). Partial
reversal of [`docs/todo/CELLPOSE_V4_PLAN.md`](todo/CELLPOSE_V4_PLAN.md).

### Cellpose-DINO models

`cpdino-vitb` and `cpdino` (ViT-L) are cellpose 4 models on Meta's DINOv3 backbone instead of SAM's.
Upstream's paper puts `cpdino` level with `cpsam_v2` and `cpdino-vitb` somewhat behind, at about half
the time and a quarter of the GPU memory. The default stays `cpsam_v2`; to choose, compare them on your
own image (docs/UI.md → *Comparing models in the preview*).

**Opt-in env.** They import `dinov3`, which is not on PyPI and carries its own licence (DINOv3 License,
`THIRD_PARTY.md`: publications that use it must acknowledge it). So it is never in the default env: the
picker lists both models as *not installed*, and picking one offers the install (`cellposeDinoAdvisory`
→ `/api/system/envs/install`), which also fetches the `cpdino-vitb` weights (344 MB). `cpdino`'s
(1.2 GB) come on first use. The env is the default one plus `dinov3`, in the same pixi `solve-group`, so
the other packages have identical versions. The in-app update re-installs it with the default env
(`app.py` `_reprovision_env`); in a dev checkout run `pixi install -e cellpose-dino` after a pull that
moves `pixi.lock`.

**Which env runs what.** `cellpose_py_env` sends a run to `cellpose-dino` when any pass uses a DINO
model; the env also runs `cpsam*` and custom checkpoints, so those may be mixed. Once installed it also
previews every cellpose 4 model, so comparing one with `cpsam_v2` keeps one worker. Without `dinov3`,
`_refuse_unknown_v4_model` raises, naming the env. On the cluster a DINO model is refused: only the
default env is installed there. A custom checkpoint trained from a DINO model is not supported (the
drop-in slot runs in the default env).

**Check it for real:** `CECELIA_CELLPOSE_SMOKE=1 CECELIA_SMOKE_MODEL=cpdino-vitb pixi run -e cellpose-dino
python -m unittest cecelia.tests.test_cellpose_smoke`.

### Custom cellpose checkpoints

Custom **cellpose 4** checkpoints live outside the code. There are two slots, in
**override → bundled** precedence (matches `bioformats2raw_bin()`):

| Slot | Path | Populated by | Purpose |
|---|---|---|---|
| User drop-in | `<config_dir>/models/cellposeModels/<name>` | You | Drop your own checkpoint here (same convention as [custom modules](CUSTOM_MODULES.md)) |
| Bundled | `<install root>/models/cellposeModels/<name>` | `pixi run models-fetch` | A distributed set. Empty today — see below |

A user-drop of the same filename **wins** over the bundled copy — so a fine-tuned checkpoint can
shadow a bundled one without touching the repo/install. **Nothing is bundled today:** the shared set
was a single v3 model (`ccia.fluo`, the fluorescence model for dendritic / SHG stroma upstream of
`segment.branching`), which cellpose 4 cannot load, so the installers stopped fetching it. Retraining
it on v4 is open work — see `docs/todo/CELLPOSE_V4_PLAN.md`.

#### Drop-in convention (no rebuild)

1. Copy the file into either slot. `<config_dir>` is `~/.cecelia` on an installed app; in dev
   it's whatever `.env`'s `CECELIA_DEV_DIR` points at.
2. Open the Segment page's Cellpose form. The **Model** dropdown enumerates the built-ins plus
   every file it finds in both slots — no restart, no code, no register call.
3. Select the model, hit Run. The task passes.

Under the hood: `list_cellpose_models()` (in `app/src/config.jl`) enumerates every option;
`_inject_dynamic_options!(::CellposeSegment)` (in `app/src/tasks/segment/cellpose.jl`)
rewrites `cellpose.json`'s Model select's `options` list at spec-load time (via a `_task_spec`
dispatch hook in `app/src/tasks/task.jl`). Because `validate_params` reads through the same
`_task_spec`, and `/api/tasks/definitions` re-runs the same hook on each request, **the picker
and the validator agree** — a dropped-in file is selectable AND accepted.

At run time the Julia handler resolves the selected name to an absolute path via
`cellpose_model_path(name)`, and `cellpose_utils.py::_get_model` picks it up through cellpose's
`pretrained_model=<path>` branch. Missing file → clear `[ERROR]` before dispatch.

#### Fetching the shared set

```bash
pixi run models-fetch     # schienstockd/ceceliaModels master → <repo>/models/cellposeModels/
```

Override the ref with `--ref v1.2` or the destination with `--dest /some/path`. Only
`cellposeModels/` is installed — the feijoa btrack task uses a vendored config beside its
runner, so `btrackModels/` from upstream is skipped. **The installers no longer run this** —
everything in that repo is a v3 checkpoint. The task stays because the mechanism is still the way to
distribute a v4 checkpoint once one exists.

#### Design notes

- **~26 MB per checkpoint** is too large for the app tarball (which is ~6 MB), so we borrow
  bioformats2raw's install-time-fetch shape. See `docs/SHIPPING.md`.
- The dropdown is **enumerated live** — adding a checkpoint after the server is running only
  takes a page reload of the Segment page; no restart needed. If you swap the file (same name,
  different bytes), the task picks up the new file on the next Run (cellpose caches per model
  path within a task-runner process, but that process is short-lived).
- Names are the **filename verbatim** — no `.pt` implied. Whatever cellpose can load
  (`.pt` weights, no-extension checkpoints, etc.) works.
- Dotfiles (`.DS_Store`) and subdirectories are ignored during enumeration.

---

## Optical flow (coastal) — `segment.coastal`

Segments by **motion** rather than appearance: a UNet is fed optical-flow metric planes derived from
a window of frames around the timepoint, and its embedding head drives region growing. Built for
intravital data where cellpose does not work — a cytoplasmic reporter in a photon-limited movie has
no consistent outline to find, but a cell that moves as a unit is visible in the flow field.

Everything structural is shared with cellpose: the same base class, tiling, streaming, seam
stitching, post-processing, label store and QC. Three things are specific.

**A window, not a frame.** `CoastalUtils` sets `TEMPORAL_RADIUS`, and the base reads that window per
TILE rather than per frame — widening the per-timepoint read would hold `2r+1` full frames in RAM
(~300 MB each on a 1036×1055×35×4ch uint16 movie) and destroy the property that peak memory is one
frame. Windows are **truncated** at the ends of a movie, never reflected: a mirrored frame invents
motion that was not imaged.

The radius is `max(temporal_scales)`, one MORE than the largest lag actually indexed. That extra
frame is not slack — coastal drops `mag_{scale}` when the window is shorter than `scale+1`, and a
missing plane does not leave a hole at its own channel: `predict_frame` stacks in `sorted(key)` order
and zero-fills the remainder, so every later metric shifts down a slot and the model silently reads
misaligned inputs. At `r = max(scales) - 1` the truncated window at `t=0` is exactly one frame short.
An image with fewer than `r+1` timepoints raises rather than segmenting.

**The metric set comes from the model, not the params.** A model is a pair — `<name>.pt` plus a
`<name>.json` manifest recording `temporalScales`, `cumulativeWindow`, `droppedMetrics`, the source
image and channel. Inference MUST use the set the model was trained on, and the failure above is why
that cannot be left to the user re-entering it. A checkpoint with no manifest still loads, with a
`[WARN]`, and falls back to coastal's training defaults.

**Global photometric scaling is required, not optional.** Training normalises by the whole movie's
min/max. `normaliseToWhole` supplies that statistic; the projection then pins coastal's own scaling
to the same range. With it off, every tile gets its own scale — the patchiness the option exists to
prevent, plus a train/inference mismatch on the structure-tensor planes.

**What carries between timepoints.** At radius 8, the windows for `t` and `t+1` share 16 of 17
frames, so three things are carried forward rather than recomputed. Each is keyed on everything that
decides its pixels besides the timepoint, and falls back to recomputing on any mismatch:

| Carried | By | Keyed on | Not carried when |
|---|---|---|---|
| raw window frames | base, `_window_frames` | tile, z span, channels read | more than one XY tile (only the last window is kept) |
| projected frames | `CoastalUtils._carried_projection` | region (tile, z span, channels) + group (channels, `normalise`), checked against the clip range | the clip range moved (`normaliseToWhole` off: it is the current frame's); preview windows (no `z_span`) |
| consecutive-frame flows | `CoastalUtils._flow_caches_for` | region + group, per z, checked against the clip range | the clip range moved |

The first two are bit-identical to recomputing: before they landed they were 14% and 13% of a
timepoint (zolIMa/UMq4v3, 3 groups). Memory stays at one window per group — the projection lives in a
fixed buffer that is shifted down a frame at a time, never reallocated beside the previous one. Storage
is per GROUP, not per clip range: when the range moves (every timepoint, with `normaliseToWhole` off)
the group's buffer is re-projected in place and its flows dropped, rather than a new entry added.

> The flow cache used to be keyed on the region alone. With several model groups projecting
> **different** channels, every later group read the first group's consecutive-frame flows — so
> `mag_1`, `cumulative_mag`, strain, divergence, vorticity and the rest were another channel's
> motion; only the lag-pair `mag_{2,4,8}` and `edge_strength` were the group's own. Two-pass runs on
> one channel at one clip range were unaffected. Pinned by
> `SharedFlowBetweenTimepointsTest.test_a_group_on_other_channels_computes_its_own_flow`.

**Training reads `zPlanes` planes per movie, and each is its own sequence.** Motion exists within one
recording of one plane; flow between plane *k* and plane *k+1* of the same timepoint is not motion,
so a (movie × plane) pair is a sequence and metrics are computed per sequence before pooling. The
planes are the centres of `zPlanes` equal bins, which puts `zPlanes = 1` on `n_z // 2` (the old
single-plane rule, unchanged) and keeps larger counts off plane 0 and `n_z - 1` — the top and bottom
of an intravital stack are usually outside the tissue, and `linspace` would spend two of five planes
there. Indices are resolved per movie, since depth is: the manifest records the count as `zPlanes`
and the actual indices per image as `zPlanesUsed`, because "3 planes" of a 31-deep stack and of a
9-deep one are different tissue.

**`zSpacing` sets how far apart those planes are, and the two COMBINE** — `zPlanes` planes,
`zSpacing` apart, centred on the stack. They answer different questions and neither derives from the
other: the count is how many sequences a movie contributes (the memory), the spacing is how much
*depth* they span — which without it is whatever the stack happens to be, since `zPlanes = 3` is 15
planes apart on a 45-deep stack and 12 on a 35-deep one. On zolIMa, `zPlanes = 10, zSpacing = 2`
gives planes 10–28 of a 38-deep stack and 13–31 of a 45-deep one: the same 20-plane block of tissue
either way, taken from the middle.

Centred rather than spread, because naming an interval is asking for a block at that interval and
the middle of the stack is where the tissue is. `zSpacing = 0` keeps the count rule above (spread
over the whole stack). The count is clamped to what fits at that interval (`n_z // zSpacing`, and
`MAX_Z_PLANES` for a REPL caller not bound by the form), so a stack too shallow yields fewer planes
rather than reading past the end — logged as a shortfall, never silent. The run logs the interval in
planes *and* in µm, since the µm is what compares across images acquired at different Z steps.

> An earlier cut had `zSpacing` **override** the count. On a real run (`zPlanes = 10, zSpacing = 2`,
> 38 planes) that gave every 2nd plane of the whole stack — 19 sequences where 10 were asked for,
> double the memory and the metric time, visible only as a long list of indices in the log.

**`cropSize` trains on a random square window of each plane rather than the whole frame.** It is the
only parameter that DIVIDES the whole cost instead of multiplying part of it — 512 of a 1046×1104
field is 22% of the pixels, so 22% of the metric memory *and* of the Farneback time — which is what
makes several Z planes affordable at all. What it costs is field of view per sequence.

- **Random position, unlike the two flow panels' centred crop** (`FLOW_INSPECT_MAX_PX`). A panel
  answers "do these metrics look like cells" about one picture, where the middle is the safe bet;
  training is fitted to whatever it is shown, so one fixed window would make the model's whole
  experience of every recording the same patch of field. Drawn per (movie × plane) from the run's
  seed — reproducible, different across runs, and different between the planes of one stack.
- **Padded off the border by `CROP_BORDER_FRAC`** (10% of each axis). The edge of an intravital frame
  is routinely outside the specimen, and Farneback has nothing beyond the boundary to match, so the
  outermost pixels carry the least reliable flow in the movie. The margin shrinks rather than fails
  when the window nearly fills the axis.
- **Normalised by the whole plane, cropped before the arithmetic.** The percentiles are still the
  whole plane's — otherwise the same structure would be scaled differently depending on where the
  window landed, and inference normalises over the whole frame. But the scale and the clip are
  elementwise, so they commute with slicing exactly: the crop is decided before the read and applied
  before the arithmetic, which is bit-identical and 50x less of it (~3.9 s to clip a 181-frame plane
  against ~0.07 s for the block that survives). The crop position depends only on the plane's shape
  and the run's seed, which is what lets it be known that early.
- **The percentile itself is taken on the raw integers, and that IS a small correction.**
  `np.percentile` interpolates at a virtual index of `(n-1)·q` in the input's own dtype, and at the
  ~5.7 M samples of one plane sequence float32's spacing is 0.5 — so a float32 copy quantised the
  interpolation weight to halves. Over ten planes × two channels of `zolIMa/fXgbTl` at 99.99,
  nineteen pairs agree exactly (equal neighbours, so no weight matters) and one does not: `hi` 150.818
  against 150.5, moving 3.8% of that plane's output by at most 0.53 of 255. Small, in the direction of
  correct, and not nothing — a model trained before differs slightly from one trained after.
- The window is a **copy**, not a slice view: a view keeps the whole uncropped stack alive, which is
  the allocation the parameter exists to avoid.

The manifest records `cropSize` and the positions as `cropWindows` (uID → `[y, x, h, w]` per plane,
in `zPlanesUsed` order). Size alone would not say what the model saw.

Pooled frames are movies × planes × timepoints and the metric stack is ~11–15 planes per frame, so
the plane count is a straight memory multiplier — the pooled metrics are by far the largest
allocation in the task, and the one that decides whether a whole-set run fits.

**Three things keep it down, all at the point of production** (`train_run.py`). Measured on zolIMa
frames (1046×1104-ish, 60 per movie): **1.55 GB held per movie**, and 12.4 GB peak RSS for three —
so a six-movie set is ~9.3 GB held and ~17 GB peak, against **~23 GB held** (≈30 GB peak) before,
which on a 31 GB workstation is the difference between a run and an OOM kill:

- **One sequence at a time.** `prepare_data_for_unet_batch` is a per-movie loop with no cross-movie
  state, so the runner calls it per sequence and reduces each before computing the next. Handing it
  the whole set keeps every movie's *full* float32 stack live at the peak. What is left above the
  held set is ~7 GB of transient (one movie's flow fields at four scales) and does not stack.
- **Drop `droppedMetrics` there, not after the split.** Dropping later built new dicts that shared
  the surviving arrays, so the dropped planes stayed alive through metric computation, the split and
  all of training — 3 of 15 held for nothing.
- **Hold them as float16** (`METRIC_DTYPE`, recorded in the manifest as `metricDtype`). Every
  consumer — coastal's dataset and its contrastive loss — does `torch.from_numpy(arr).float()`, so
  the model sees float32 either way and this halves only what is carried in between.

The run logs the figure (`~N GB of flow metrics held in memory`) and warns above `MEMORY_WARN_GB`.
It is linear in images, Z planes and `maxFrames` alike, so those are the knobs when it is still too
big — and dropping more metrics is a fourth, since each one is a full plane per frame.

**The movies need not be the same size, and are not cropped to match.** A set is usually different
crops of different fields (six from zolIMa spanned 1033×1037 to 1095×1106), so the pool cannot be one
array — `pool_frames` falls back to a flat list of frames, which is also what coastal's splitter
does. Nothing stacks two frames: coastal's dataset indexes one frame at a time and the runner leaves
`batch_size` at 1, and the UNet pads its decoder to the skip connection, so odd dimensions are fine
too. **The runner must therefore never pass a batch size** — that is what the fallback buys, and the
alternative would be cropping every movie to the smallest one. The run logs the pooled frame count
and, when they differ, the size *range*.

**`maxFrames` caps what each movie contributes, because pooling is otherwise weighted by recording
length.** A 200-frame movie contributes ~7× what a 30-frame one does, so without a cap the model is
mostly fitted to whichever image the microscope was left on longest — and nothing showed it, since
the frame count is a single pooled number. The window is **contiguous** (the metrics are temporal;
a random subset of frames is not a shorter movie, it is a movie with the motion taken out) and its
start is **derived from the seed and the movie index** — reproducible from the manifest, different
across runs, and stable when images are added or reordered. Always starting at frame 0 would sample
one part of every experiment, as often as not before the interesting event.

Two ordering constraints, both silent when broken:

- **Normalise over the whole movie, then cut.** The percentiles are the global statistic
  `normaliseToWhole` reproduces at inference. Cutting first would scale a 50-frame window by its own
  percentiles while inference scales the 200-frame movie by the movie's — the same structure at a
  different brightness. (Cutting before the *arithmetic* is fine and is what the code does; cutting
  before the *percentile* is the mistake.)
- **Check `max(scales) + 1` against the CAPPED length.** A 200-frame movie capped to 5 produces no
  `mag_8` plane, which corrupts the pooled channel layout exactly as a genuinely short movie would.

The manifest records `maxFrames` and `frameWindows` (uID → `[start, stop)`, only for the movies
actually cut).

**The percentiles are cached per image, because they are the only part that needs the whole movie.**
Preparation was ~30 minutes of a run on six 181-frame movies at ten planes and two channels, and
nearly all of it was this: reading a full plane sequence and taking two percentiles over it, 120
times, to keep a [60, 256, 256] block each time. The range does not depend on the frame window or the
crop — that is the point of taking it over everything — so it also does not depend on the epoch count
or a loss weight, which is what most reruns change. `norm_cache` keeps it in a `.normstats` sidecar
beside the store: measured on `zolIMa/VJy1Nx`, 10.8 s per plane-channel becomes 3.4 s on the first run
and 0.03 s on every one after.

**Staleness is handled by the key, not by a warning.** Everything that changes the number is in the
key (channel, plane, percentile, zero-handling) or the fingerprint (the store's shape, dtype and
level-0 metadata mtime), so changing a setting is a MISS and a recompute — there is no state in which
a user has to be told their cache is out of date, and none in which a stale range can reach a model.
Re-running the smoothing that produced the source rewrites the store staged-then-renamed, giving its
metadata a new mtime, which is the case a path-only key would get silently wrong.

**`trainRatio` holds part of every sequence back, and without it the loss curve cannot be read.** A
training loss is measured on the frames the weights were just fitted to, so it goes down whether the
model learned what a cell looks like or memorised these frames. With a split, coastal evaluates every
term on the held-out frames each epoch (no grad, no augmentation) and the manifest's `lossCurves`
gains a `val_<term>` beside each one; the **gap** between the pair is the reading.

The split is `train_test_split_per_movie`, which cuts *within* each sequence — so every movie and
every Z plane appears on both sides. Holding whole movies out would ask "does this transfer to
another recording", a different and much harder question. The held-out frames are the tail of each
sequence, a stretch the optimiser never saw.

One honest caveat: the metrics are computed over the full sequence *before* the split, so a held-out
frame's flow metrics derive partly from frames that ended up in training — roughly `max(scales)`
frames of overlap at the seam. That is not label leakage (coastal is unsupervised; there are no
labels) and the held-out frames themselves never reach the optimiser, which is what the comparison
rests on. Computing the metrics per side instead would change the metrics at *both* seams, which is
worse.

**Two canvas plots, one route.** `POST /api/optical-flow/inspect` answers with the metric planes
when no model is given and with the model's probability map when one is. Same window, same
projection, same metric build — one forward pass is the only difference — so they share the route and
the request machinery (`useFlowPlanes`) rather than getting a second copy of the geometry that could
drift from what a run is fed.

| Plot | Question | Model |
|---|---|---|
| **Flow metrics** | which of these look like cells, i.e. what should I train on | none, deliberately — the question predates any checkpoint |
| **Model probability** | did it learn to tell cell from background | the vault's selection, honouring global/local scope |

Both carry an **image-version selector**, and its default differs on purpose. The metric sheet has no
model, so it defaults to the image's ACTIVE version — what a task form resolves to and what the viewer
shows. The probability plot defaults to the version the MODEL was trained on, read from its manifest's
`sourceValueName`, because that is by definition the right input; pick another and the panel says
"not trained input". Both hardcoded `default` until 2026-08-07, which fed a model trained on a denoised
movie the raw import — a different photometric world, with nothing on screen saying so.

**Both show a CENTRED CROP of the frame, not the frame.** Default 512 px per axis, chips for
256/512/768, and a readout of the extent actually rendered beside them (a small image is shown whole,
so the chip and the picture can legitimately differ). Measured on `zolIMa/VJy1Nx` driftCorrected
(1044×1102), the 16-plane sheet costs **36.3 MB and 8.2 s for the whole frame against 9.2 MB and 2.4 s
at 512 px** — per scrub of the t slider, for a picture that lands in a ~180 px grid cell. The whole
frame also did not fit in one websocket frame, so until 2026-08-13 the panel died with
`websocket closed with status 1009: message too large` on every image except the 418×434 one it was
built against (see `docs/ARCHITECTURE.md` → *both ends of a resident-Python socket carry the same frame
cap*, which is the other half of that fix).

A crop rather than a downsample, and not a lower pyramid level: the panel's claim is that these are the
planes a run is fed, a run reads level 0, and a resampled plane would answer the question about pixels
no model ever sees. Photometry is unaffected either way — `normaliseToWhole` derives the percentiles
over the whole level and caches them per image, so a crop renders on the same scale the full frame
would. Centred rather than at the origin because the corner of an intravital frame is routinely outside
the specimen. The rationale and the numbers live on `FLOW_INSPECT_MAX_PX`
(`api/src/optical_flow_api.jl`); the offered sizes live in `frontend/src/utils/flowRegion.ts`, and their
top is bounded by the frame cap rather than by taste.

Neither shows instances: those are segmentation output, the Segment page previews them through the
normal path, and a threshold plus a growing step hides exactly what the probability map is for.
`predict_frame` returns `(prob_map, instances, props)` and a run discards the first
(`CoastalUtils._predict_plane`), so the worker's `opticalFlow.probability` backend is the only place
that value is looked at.

Progress is reported over one monotonic scale — a tick per movie prepared, one for the flow metrics,
then one per epoch through coastal's `on_epoch`. The phases are wildly unequal in wall-clock (metrics
is a single tick and minutes long) so the bar does not move smoothly; weighting them would be a guess
dressed up as a measurement. Before this the task emitted no `[PROGRESS]` at all, so a run of tens of
minutes was indistinguishable from a wedged one.

The convergence plot draws each `val_` curve dashed in the same colour as its term — the only thing
read off a validation curve is its distance from its own training line, and a second colour would
make that a legend lookup. QC banks `valFinalLoss`/`valLossDrop` and warns when the held-out loss
does not come down even though the training loss did.

### A BCE loss curve cannot be read without its floor

Every prob-head term (`foreground`, `intensity`, `confetti`) is `binary_cross_entropy_with_logits`
against a **soft** target that is a deterministic function of the frame. BCE against a soft target
cannot reach 0: its minimum is that target's own binary entropy, `mean H(target)`. That minimum is a
property of the DATA. A model at the floor and a model that never learned anything both draw a flat
line, and only one of them is finished.

Measured on `flow.cyto` (zolIMa, 6 images, 60 sequences, 2880 train frames, 100 epochs):

| | value |
|---|---|
| `foreground`, mean of last 10 epochs | 0.26508 |
| floor `H(target)` on the exact trained crops | **0.26499** |
| the model's entire remaining error | **+0.00009** |
| held-out `val_foreground` | 0.27641, against its own floor of 0.26449 → **+0.01193** |
| share of the plotted **total** that is the floor | **85%** |

So "the loss plateaus after 5 epochs and nothing is learned in the other 95" was a description of
convergence. 90% of the total's whole drop happens by epoch 5 and 96.6% by epoch 20 because there is
nothing left to take. The generalisation gap is 130× the training excess and is the only real
headroom in this objective — which answers to more images, not more epochs.

`coastal.loss.bce_floor` computes it, each loss's `with_floor` returns it from the SAME target build
(a separately constructed target is how a curve and the constant subtracted from it drift apart while
both stay plausible), `train_with_metrics` records `floor_<term>` per epoch, and the manifest carries
them as `lossFloors` — keyed exactly like `lossCurves` so the two join by term. The panel's
**`− floor`** toggle is on by default. The contrastive terms (`temporal`, `variance`, `warp`,
`boundary`) are hinges and cosine distances whose minimum genuinely is 0, so they get **no** floor
rather than a fabricated zero one.

`total`'s floor is derived in the frontend as `Σ weight × floor(term)`, not recorded: `total` IS that
weighted sum, so storing its floor separately would create a number that can disagree with the terms
it is made of.

**The floors arrive only with coastal's pin.** `pixi.toml` pins coastal to one commit and the env
installs a copy, so a cecelia checkout does *not* see a working-tree edit to a local coastal clone —
`bce_floor` / `with_floor` had to be merged into coastal's `main` and the rev bumped before any
manifest could gain `lossFloors`. A rollback past that rev is the quietest of the three things the
pin comment warns about: it simply writes `lossFloors: {}`, which the panel reads as "this model
predates floors" and greys the toggle out, so the feature disappears with no error anywhere. That
fallback was verified live before the bump.

**A floor is recorded per epoch but comes out CONSTANT** — verified end to end, `0.3202` on all five
epochs of a smoke run. That is not a bug: the target is a function of the data alone, and every epoch
is a full pass over the same frames, so the mean is identical to float precision. It stays an
array rather than a scalar because nothing guarantees that in general (a subsampling loader, or
augmentation that reached the target, would move it) and because an elementwise subtraction needs no
special case. A term whose loss is off records a floor of `0` for the same reason its curve is `0` —
`lossFloors.confetti` is a zero array in every run that does not use confetti.

**The corollary is a trap.** A wider `foregroundBlurSigma` makes the target softer, so the floor goes
UP — 0.262 at σ=1, 0.334 at σ=6 on real crops of `VJy1Nx`. The better-shaped target scores worse, so
**two runs at different blurs cannot be ranked by their loss curves at all**, and the manifest records
`foregroundBlurSigma` beside the weights for exactly that reason. Pinned by
`tests/test_loss_floor.py::test_the_foreground_floor_rises_with_the_blur` — note its `_blobs` fixture,
because on uniform noise the relationship inverts.

### The foreground blur was pinned at a no-op

`ForegroundLoss(blur_sigma=1.0)` is coastal's default and `opticalFlow.train` did not pass the
parameter until 2026-08-20, so **every model trained before then used 1.0 px** whatever the image
scale. At zolIMa's 0.331 µm/px that is a 0.33 µm blur. Measured on 9 crops of `VJy1Nx`, target
thresholded at 0.4:

| σ (px) | σ (µm) | floor | blobs/frame | median blob |
|---|---|---|---|---|
| **1.0** (shipped) | 0.33 | 0.262 | **70** | **8 px = 0.88 µm²** |
| 3.0 | 0.99 | 0.298 | 10 | 143 px = 15.7 µm² |
| 6.0 | 1.99 | 0.334 | 6 | 419 px = 46.0 µm² |
| 9.0 | 2.98 | 0.363 | 5 | 486 px = 53.3 µm² |

A lymphocyte cross-section is 28–79 µm². At the shipped blur 90% of the target's components are
under 100 px — the speckle objective `ForegroundLoss` was written to *replace* (`IntensityLoss`: 2535
components, median 3 px), one order milder. The docstrings attribute the whole win over
`IntensityLoss` to "the cell-scale blur and the p99 rescale", and the blur half of that was never in
effect.

This is **not** evidence that the blur does not help — it is evidence that it was never used.

### What σ=6 actually produced — a split verdict, so the default stands

`flow.cytoBlur6` is `flow.cyto` with `foregroundBlurSigma` 1.0 → 6.0 and nothing else changed — the
whole run is `flow.cyto`'s manifest replayed through `run_task` with that one param and `epochs` 30
(both are on their floor by ~10, so 100 would only re-prove the plateau). The REPL script that does
it lives in the machine-local `<CECELIA_DEV_DIR>/scripts/`, not in the repo. Prob-head
components at the 0.4 inference threshold, on the held-out tail of 4 trained (plane, crop) pairs of
`VJy1Nx` — no region growing, so this is the half the blur is supposed to change:

| | σ=1 (`flow.cyto`) | σ=6 (`flow.cytoBlur6`) |
|---|---|---|
| components / frame | 39.9 | **11.5** |
| median component | 0.99 µm² | **16.09 µm²** |
| under 11 µm² | 83.9% | **47.5%** |
| **cell-sized (28–79 µm²) / frame** | **3.1** | 2.4 |
| **field claimed as foreground** | **5.4%** | 9.2% |
| foreground loss, last epoch | 0.2651 (floor 0.2650, **+0.0001**) | 0.3571 (floor 0.3566, **+0.0006**) |

So the blur does what it was supposed to: **3.5× fewer components and a 16× larger median**, and the
prob map goes from speckle with ragged contours to rounded blobs. But it also claims **1.7× as much of
the field** and finds *fewer* cell-sized objects — at 2.5% coverage (the measured cell density) a
256 px crop should hold ~4 cells, and σ=1 is nearer that. That is `_blob_target`'s own recorded
limitation biting: the p99 rescale is purely relative and has no way to say "there is nothing here",
so a wider blur spreads the claim rather than sharpening it.

**Neither σ dominates, so the default stays at coastal's 1.0** and `foregroundBlurSigma` stays a
REPL/chain override rather than a form control. (`intensityWeight` now gets the same treatment, for
the opposite reason — see below.) Note both models land on their own floor to within
0.0006 — the loss says σ=1 is far better (0.265 vs 0.357) and it is simply measuring two different
objectives. Next probe and the coverage question: `docs/TODO.md`.

**A model's manifest records the scale it was trained at** (`physicalScales`, per source movie —
µm/px, the µm gap between the planes actually used, and s/frame; `physicalScaleSource` says whether
the images carried any). This is not decoration: `temporalScales` are FRAMES and `cropSize` is
PIXELS, so neither means anything without it, and a model is only applicable to a movie acquired at a
comparable scale. Values are kept in the unit OME gave them, unconverted. Models trained before
2026-08-21 have no such record and the vault shows the row as unknown. See
`docs/todo/MODEL_VAULT_PLAN.md`.

**The intensity loss is a merge/coverage dial, default 0.25.** `intensityWeight` weights a per-pixel
brightness/edge target against `foregroundWeight`'s cell-scale one. It was briefly set to 0 and taken
off the form, on coastal's `IntensityLoss` docstring ("prefer `ConfettiForegroundLoss`") plus its
measurement of that target ALONE — 2535 components per frame, median 3 px. An audit refuted the
inference from that to zero, and the evidence was already on disk:

`memTom` (intensity 1.0) and `flow.small` (intensity 0.0) are a controlled pair — same image, channel,
seed, epochs, 24 frames — and **memTom reaches the LOWER foreground loss** (0.32507 vs 0.32747). The
term the change was meant to protect is fit no better without it, so "it degrades the head it
supervises" does not hold. A sweep on `zolIMa/fXgbTl` z16 mem-TOM (4 frames, Otsu on the raw frame as a
common yardstick, not ground truth):

| `intensityWeight` | objects | field claimed | circularity | recall | precision | IoU |
|---|---|---|---|---|---|---|
| raw signal | 157 | 10.3% | 0.407 | — | — | — |
| 0.0 | 102 | 8.6% | 0.471 | 69.5% | 83.2% | 0.606 |
| **0.25** | 129 | 12.1% | 0.442 | 83.5% | 71.4% | **0.622** |
| 0.5 | 139 | 15.0% | 0.406 | 89.7% | 61.9% | 0.576 |
| 1.0 | 145 | 18.0% | 0.387 | 94.2% | 54.2% | 0.523 |

Monotonic in coverage: 1.0 over-claims (precision 54%), 0.0 under-claims (recall 70%, 30% of signal
unclaimed, circularity 16% above the data's own). IoU peaks at 0.25, which is the default; 0 stays
reachable because the comparison has to remain runnable. In scope: one image, one Z plane, four frames,
one channel, and it is the image both models were trained on — so in-domain, and it says nothing about
a six-image set.

**Which foreground loss is in play.** cecelia pins `confetti: 0.0`, so `foregroundWeight` selects
coastal's `ForegroundLoss` — brightness-only, explicitly "the colour-blind form of
`ConfettiForegroundLoss`". A caveat about `softmax_ch_*` and single-channel movies shipped with the
earlier change and was wrong for that reason: it described the confetti variant, which cecelia never
enables.

**The flow-boundary term is now reachable, and off by default.** `foregroundBoundaryWeight` was never
passed by `train_run.py`, so it sat at coastal's default 0 — and per `ForegroundLoss.target` it is *"the
ONLY path by which optical flow reaches the labels"*: everywhere else flow enters as an input channel
or through the contrastive embedding term, neither of which supervises mask geometry. It subtracts a
blob-scaled flow-discontinuity map from the foreground target, so the prob map pinches where the
velocity field tears rather than where it is merely fast.

Switching it on requires re-ticking two metrics, and the reason is a genuine collision:
`coastal.loss.flow_discontinuity` builds the signal from **|strain| + |vorticity| + |divergence|** — the
symmetric, antisymmetric and trace parts of the velocity gradient, which together span ‖∇v‖ — while
`divergence` and `vorticity` are in `FLAT_FLOW_METRICS` and dropped by default. They were dropped for
being flat *as input channels* (cell/background 1.00 and 0.99), which says nothing about their spatial
gradient. A plane can carry no contrast and still tear informatively at a boundary.

`flow_discontinuity` degrades **silently** on a partial set — it sums whichever of the three it finds
and normalises, so with `strain` alone it returns a plausible strain-only map. `validate_params`
therefore refuses a non-zero weight with the metrics missing, naming them, rather than warning: a
warning is read after the hour of training. Worth an experiment, on coastal's own measurement that
75.7% of 465 real touching different-colour pairs have relative motion above the flow noise floor.

**The vault.** `<config_dir>/models/coastalModels/`, same drop-in convention as `cellposeModels/`
above and the same live enumeration, with two differences: there is nothing built in and nothing
bundled (an empty vault means a picker with only "None"), and only `.pt` files are entries — the
`.json` manifests sit beside them. Config-dir models do **not** travel with a `.ccbundle` export, so
a shared project can name a model this machine lacks; the task fails with that message rather than
falling back to another model.

**The border is a coastline, and `labelSmoothing` is the right answer to it.** Region growing makes
per-pixel decisions on the affinity field, so the frontier comes out fractal — measured on real
output: median roughness 1.47, p90 1.96, worst 3.31, where roughness is perimeter over the perimeter
of a circle of equal area and a perfect disc on this pixel grid scores 1.01.

Two source-level fixes were tried and rejected on measurements, so do not re-try them without new
evidence:

* `probBlurSigma` does **nothing** to the border (1.44 → 1.43 → 1.49 → 1.55 at σ 0/1/2/3 — it gets
  worse). The coastline is not the thresholded probability mask being ragged.
* `embeddingBlurSigma` genuinely cleans it, by eating the dim periphery. Median object diameter goes
  10.3 µm → 8.9 → 7.7 at σ 1.5 → 3.0 → 5.0, against an expected cell of ~11 µm, and the whole-frame
  area roughly halves. A clean border on a cell too small to be a cell is a worse answer than an ugly
  border on the right one. Confirmed by eye in napari across four label versions.

So coastal defaults to `labelSmoothing` **0.5** — cosmetic, honest about being cosmetic, and it keeps
the size. (This paragraph read 1.5 until 2026-08-07. The shipped spec has always been 0.5 and 0.5 is
the intended value: the doc was wrong, not the spec.)

`embeddingBlurSigma` defaults to **0.5 µm** — the lowest σ in the table above and the one holding
cell size closest to the expected ~11 µm. That table, and coastal's own tuned `embedding_blur_sigma`,
are in **pixels** (1.5 px), measured before the params moved to microns; on its 0.3315 µm/px image
1.5 px is 0.5 µm. From 2026-08-07 to 2026-11-16 the default read 1.5 µm (~4.5 px, near the σ 5 arm
that shrinks cells), from taking the px value as µm. `probBlurSigma` stays at **0**: the same measurement shows it
makes the border *worse*, so its calibrated value is off.

Cellpose keeps `labelSmoothing` 0.0: it has no growing frontier and therefore not this failure mode,
and changing a shipped task's default would alter existing pipelines.

**Coastal's spatial params are in MICRONS, not pixels.** A seed window or a blur radius describes a
CELL, so the same number has to mean the same biology on every image of a set — a px value silently
means something different the moment the zoom changes, which defeats the one-value-per-set rule.
`SegmentationUtils.px_from_um` / `px_area_from_um2` are the single conversion point (they also back
cellpose's `cellDiameter`), and coastal's own API stays in pixels, correctly: it is an array library
and knows nothing about calibration.

`minCellSize`, `cellSizeMax`, `labelExpansion` and `labelErosion` followed (2026-08-07) — they are
base params shared with cellpose, so this **reinterprets any value an existing pipeline had saved**:
a `minCellSize` of 50 used to mean 50 px and now means 50 µm². Done deliberately rather than left as
a mixed-unit form. Sizes are AREAS (µm², converted by pixel area — dividing by the pixel *size*
instead is silently 2× off at 0.5 µm/px), and a radius the user set never rounds down to "off".

Still px, and correctly so: `blockSize` and `overlap`. Those describe the TILING, which is about
memory and array layout, not about cells.

**Temporal scale: `frames` (default) or `seconds`.** A model's `temporalScales` are FRAME offsets,
and a frame offset only means a displacement once you know the frame interval. Scale 4 on a 15 s/frame
movie is a 60 s displacement; run the same model on a 5 s/frame movie and scale 4 is 20 s — different
physical motion, fed to a network fitted on the first. Nothing detected that: the flow is computed,
normalised per plane, and comes out wrong-but-in-range, which is the failure mode hardest to notice.

`manifest_frame_interval` reads what the model was trained at from `physicalScales` (recorded by
`opticalFlow.train`; MODEL_VAULT_PLAN P0) and **refuses to guess** in three cases, each of which
returns `None` and leaves the scales untouched: no `physicalScales` (a pre-P0 model, or a hand-dropped
checkpoint), a `tUnit` that is not seconds (there is no unit converter here, and inventing one to run
over metadata is the error P0 avoided by recording units), and source movies that DISAGREE (a model
fitted across intervals has no single interval to convert from, and a mean is a number nobody chose).

- **`frames`** — the trained offsets, verbatim. Exactly the previous behaviour, and the default,
  because the alternative changes what the network is fed and so what a re-run of an existing
  pipeline produces. A mismatch is now **logged as a warning** either way: until this existed nothing
  told you the model in the picker was fitted at a different frame rate than the movie you aimed it at.
- **`seconds`** — each offset is re-expressed as the same DURATION on this movie. For a model that
  declared its spans (below) that is `round(span / dt_target)` directly; for one that did not, it is
  `round(scale × dt_model / dt_target)`. On a **faster** movie the offsets grow, and
  `TEMPORAL_RADIUS` grows with them — a 3× faster movie reads and holds a 3× deeper window per tile,
  and needs proportionally more timepoints (the "not enough timepoints" guard says so). On a movie
  **too coarse** for the model it **refuses**: see below.

**Two things this mode gets wrong if you build it the obvious way**, both found on 2026-08-24 in the
shipped inference-only version, and both about the CHANNEL LAYOUT rather than the arithmetic.

*Renaming.* Coastal names its per-scale planes `mag_{offset}` and stacks the metric dict by
`sorted(keys)` — a plain **string** sort, in `train.py::_stack_metrics` and `segment.py::predict_frame`
alike. So resolving `[1,2,4,8]` to `[2,4,8,16]` puts `mag_16` first, in the channel the model was
fitted to read `mag_1` in. The channel *count* is unchanged, so nothing raises and a plausible wrong
mask comes back. `mag_rename` / `apply_mag_rename` pair the resolved offsets to the trained ones **by
position** and rename the planes before the model sees them, which makes the sort reproduce the
training order exactly.

*Refusing.* The old code deduped a collapsed scale set and reported it in a note. Two declared
durations landing on one frame offset is not a shorter feature set — it shifts every channel after
the mag block and zero-fills the tail. Same for a duration shorter than one target frame, which
cannot be fixed because frames that were not acquired cannot be interpolated. Both now raise, naming
the ceiling and pointing back at `As trained`.

### Declaring the spans at training

`opticalFlow.train`'s own **Read other rates as**: `Same lags` (default) or `Same durations`. One chip
row of frame LAGS either way — the mode only decides what a movie at a *different* frame rate is read
at. Under `Same durations` each training movie is resolved onto its **own** frame offsets, so a set
mixing 5 s/frame and 15 s/frame contributes one motion timescale instead of three-fold different ones
under identical channel names, which is what `Same lags` silently does.

**The spans are derived from the lags, not typed in beside them.** They are `lag x the reference
interval`, and the chip labels carry both (`4 · 60s`). Two things fall out of that, and the second is
what keeps the change small:

- A span that is not a whole number of the reference movie's frames is **unrepresentable**, where the
  free-text box this replaced could ask for 20 s on a 15 s/frame movie and silently get 15 s. One
  control instead of two holding the same information in different units.
- `round(lag x ref / ref) == lag`, so the pooled channel names are the chips the user picked and
  `temporalScales` means the same thing in both modes. There is no reconciling step at all.

**The reference is the COARSEST usable interval, and that is the one non-obvious decision.** The spans
have to be representable on every movie in the set. Anchor on the coarsest and that is guaranteed: for
any movie with `dt <= dt_ref` the ratio `r = dt_ref / dt` is at least 1, so every lag scales UP
(`round(lag x r) >= lag >= 1`) and consecutive lags stay distinct because their gap scales by `r` too.
Anchor on the **finest** and the spans are as short as that one movie allows, so every coarser movie is
refused for a span below one of its frames — measured on lags `[1,2,4]` across 5/10/15 s/frame, the
finest anchor resolves **1 of 3** movies and the coarsest resolves **3 of 3**. The anchor needs no
rename of its own either way, since at its own rate its lags *are* the chips.

A candidate for the reference must have a T axis, an interval in seconds, and enough timepoints for the
largest lag — checked in a metadata-only pass before any pixels are read, so the reference cannot be
set by a movie the main loop then skips. Beyond that, a movie whose interval is unknown, in another
unit, or too coarse for the spans is **skipped** with a warning naming its rate. Not clamped onto its
closest frames: a clamped movie contributes different spans than the rest under the same channel names.

**The model stays an ordinary frame-offset model.** `temporalScales` means exactly what it always meant;
`temporalReferenceInterval` says which frame rate those offsets belong to, and
`manifest_frame_interval` returns it in preference to `physicalScales` — which for a mixed-rate model
correctly returns `None`. Nothing downstream needs a second shape.

The manifest gains `temporalScaleUnit`, `temporalScaleSeconds`, `cumulativeWindowSeconds`,
`temporalReferenceInterval`, `maxFrameInterval` and `temporalScalesPerMovie`, and only on a seconds
model — an absent key means "this model does not work that way", where a present null would read as a
measurement that went missing.

`maxFrameInterval` is the coarsest acquisition the model can be applied to — and specifically the
rate below which **everything** resolves, found by scanning up to the first failure rather than by a
closed form. **Resolving is not monotone in the frame interval**, which is the whole reason: spans of
10 s and 15 s collide at 6 s/frame (`[2, 2]`) and separate again at 7 (`[1, 2]`). So "the coarsest
rate that works" is not a threshold — there are holes above it — and a ceiling quoting one would
promise a rate while leaving a finer rate broken.

The obvious closed form (the shortest span, and the smallest gap between two of them) was tried first
and is **wrong in the direction that matters**: it gives 15 for spans 15/30/60/120, which resolve
perfectly well at 20. That is not a conservative ceiling, it is a model telling someone their data is
too coarse for it when it is not — found by running the end-to-end check on fXgbTl, which refused a
20 s/frame movie the resolver was happy with.

This is the temporal half of *"choosing the feature geometry in physical units"*
([`MODEL_VAULT_PLAN.md`](todo/MODEL_VAULT_PLAN.md) → *Would you train in physical units instead?*),
now on **both** sides. Existing models are untouched and still segment exactly as before — `frames`
is the default in both tasks. The spatial half is untouched: pixel sizes are still matched by the
user, not by the code.

**Run `segment.coastalMeasure`, not `segment.coastal`.** Same as cellpose: the bare segmenter writes
label stores and nothing else, so there is no `.h5ad` and therefore no gating, tracking or analysis
downstream. The composite (`segment.coastal` → `segment.measureLabels`) is what the Segment page is
for, and it is the entry a user should normally pick.

**Two passes = two model groups.** Not a coastal feature. The repeatable `models` group already is
the stacking UI, and `_write_tile_to_arr` fills only unlabelled pixels, so a second group picks up
what the first missed without overwriting it. Splitting cells from apoptotic bodies afterwards is a
**gating** decision, not a segmentation parameter.

The two primitives are `SegmentationUtils.offset_pass` (this pass's ids move above every earlier
pass's) and `fill_unlabelled` (`np.where(dst > 0, dst, src)`). They are extracted rather than inline
because the **preview** has to apply the same two, and for a long time it did not: it looped the
groups and reassigned its output block each time, so a two-group config previewed as the LAST group
alone — full-frame and unclipped, because nothing had claimed pixels ahead of it. The preview also
ignored the `<group>Order` chips entirely, since `preview_params_for_run` skipped
`_apply_group_order`; it neither reordered the passes nor dropped the ones the user had unticked.
Both are fixed and both are ratcheted (`the preview prepares params with every step run_task uses`;
`test_preview_tiling.PreviewMultiPassMergeTest`).

A third divergence lived in the same seam and is also fixed: the preview ran `post_process` — label
smoothing, erosion, expansion, `minCellSize`, border clearing — **inside** the group loop, while the
run merges every group into the frame and calls it once afterwards. Order matters because
`fill_unlabelled` clips the later pass: the run judges pass 2's objects at their clipped extent, the
preview judged them at their full one. So the preview kept slivers the run removes, and tuning
`minCellSize` against it was tuning against a number the run does not produce. Measured on
`zolIMa/fXgbTl` with a real two-pass config: 52 objects in run order against 53 in the preview's, with
non-identical foreground — and it diverged at `minCellSize` 0 as well, since `labelSmoothing` defaults
to 0.5 and is just as order-sensitive. Single-pass configs were never affected: with nothing to clip,
the two orders agree. `preview_worker._post_process_merged` now owns the composition, and re-counts each
pass's `objects` from its id range afterwards — `post_process` only ever zeroes or reshapes a label, it
never renumbers, so the ranges stay true. Ratcheted by
`test_preview_tiling.PreviewPostProcessRunsAfterTheMergeTest`, which includes a guard on its own
fixture: the three assertions are written against the new helper and so cannot fail against the old
code, and a fourth test pins that the two orders really did disagree.

**The merge manufactures sub-threshold objects, and `minCellSize` is what removes them.**
`minComponentSize` is spent INSIDE a pass, in coastal's `_remove_small_components`, before
`fill_unlabelled` has clipped anything — so a pass-2 object that mostly overlaps a pass-1 cell survives
its own size floor and then gets shaved to the sliver outside it. On `zolIMa/fXgbTl` at `minCellSize` 0
that puts 7.7% of objects under 1 µm², with a p10 of 1.22 µm² against a median cell of ~48; at
`minCellSize` 1.0 the sub-1 µm² fraction is 0% and p10 is 1.72. `minCellSize` runs after the merge, so
it is the only one of the two floors that sees the clipped size. A two-pass config wants it set.

**Which pass found an object reaches the measured table as `obs['pass']`** — a categorical naming
the pass by the number the form and the preview already show it under: `"1"`, `"2"`, one-based. The
group key is a zero-based position on the wire, so the column is stamped through
`zarr_utils.pass_display_name`, the Python half of the preview's `passLabel`; a gate offering *0* and
*1* for the run whose preview said *pass 1 / pass 2* is one fact under two numberings, and a reader
cannot tell which end is off by one. The two are held together by
`test_measure_pass_column.PassNumberingMatchesEverySurfaceTest`, which fails if either side stops
adding the one. The store has recorded the id ranges since two-pass shipped
(`zarr_utils.write_label_passes`) and nothing read them, which made a two-pass result
indistinguishable from a single-pass one everywhere downstream. Since the cells-vs-fragments split
is a gating decision on the `.h5ad`, a column is the only form of the fact that anything can act on;
a colour in the viewer would answer "which pass" for the eye and for nothing else. An id no range
covers reads `unknown` (a store written before recording existed), and a single-pass run adds **no**
column — an all-one-value category would be noise in every gate. The preview reports the same
breakdown live (`pass 1: 36, pass 2: 4`) and warns when a pass contributed nothing.

That warning is the common failure, and it is a config error rather than a bug: **the two passes
have to want opposite settings.** Coastal's own tuned pair (`two_pass_movie.py`, in pixels) against
the form, which is in µm — at 0.33 µm/px on `zolIMa/fXgbTl`. The pixel values are the script's;
`python/cecelia/tests/test_segmentation_two_pass_table.py` fails when the two drift:

| form control | pass 1 (cells) | pass 2 (fragments) |
|---|---|---|
| Seed window | 4.5 µm (14 px) | 2.5 µm (7 px) |
| Seed blur | 1.75 µm (5 px) | **0** |
| Seed / growth threshold | 0.3 | 0.3 |
| Growing threshold | 0.3 | 0.4 |
| Embedding blur | 0.5 µm (1.5 px) | 0.33 µm (1 px) |
| Min fragment | 6.5 µm² (60 px) | 0.65 µm² (6 px) |
| Merge threshold | 0.65 | 0.60 |

The two bolded-by-absence rows carry the whole idea. **Seed blur** must be heavy on pass 1 (so one
cell does not fragment into several) and **zero** on pass 2, which is looking *for* small objects and
must not have them blurred together. **Min fragment** must be high on pass 1 precisely so the small
objects survive to pass 2, and low on pass 2 so they are kept. Give both passes the same values and
pass 1 claims every foreground pixel, pass 2 adds nothing, and the run costs twice as much for one
pass's output. Keep `minCellSize`/`cellSizeMax` at 0 — those are top level, and a global floor would
delete pass 2's objects after the fact.

**Outline threshold (`outlineThreshold`, 0 = off).** "Seed / growth threshold" (`probThreshold`)
decides where seeds may sit, what may be grown into and, unless this is set, the outline. A snug
outline needs a high value, but then a dim cell touching a bright one gets no seed and is grown over.
Set the seed / growth threshold low and the outline threshold high instead: coastal trims each grown
cell to it before hole filling (coastal `outline_threshold`, schienstockd/coastal#38). **Use the same
value on every pass.** Pass 2 fills whatever pass 1 left unlabelled, and that includes the rim pass 1
trimmed off; a pass 2 without the trim fills that rim with slivers.

**Cell boundaries (`boundaryMode`, default "Follow growth").** Growth is a race between the seeds of
touching cells, and neighbouring cells look alike to the model, so where they split is decided by the
race and often runs straight through a bright cell. "Follow image valleys" (coastal
`boundary_mode='watershed'`, coastal#40) keeps the grown area and moves only the split, to the dark
gap between the cells; "Boundary smoothing" (µm) blurs the frame first. The merge step then mostly
joins two different cells, so set **Merge distance 0** with it. Measured on one dense B-cell movie
only (sliver pieces handed to a neighbour 76 → 1.75 per frame); evidence in coastal's
[segmentation boundaries summary](https://github.com/schienstockd/coastal/blob/main/docs/todo/SEG_BOUNDARIES_SESSION_SUMMARY.md).

**Z stitching (`stitchThreshold`, `stitchCover`, `stitchCoverMaxArea`).** Coastal joins each plane to
the plane below by best IoU, one-to-one (before coastal#40: the first object over the threshold). IoU
cannot join a cell's top or bottom slice to the next plane — a 10 µm² cap inside a 100 µm² section has
IoU 0.1 — so it came back as its own one-plane object, a fake fragment. "Z-stitch small pieces" > 0
joins a piece when that share of it lies inside the object next to it, it is at most a third of that
object, and at most "Small piece max" µm² (keep the cap: without it, separate cells stacked). A bleb
directly above or below a cell is absorbed too, so detect blebs in-plane. The cellpose path
(`cellpose_utils.stitch_planes`) keeps cellpose's own rule and has no small-piece option.

**This table, and not `coastal/docs/SEGMENTATION.md`'s.** Coastal carries two two-pass references
that disagree, and one of them fragments a run. Its own doc says seed 32/8 px, affinity 0.2/0.8,
merge 0.90, min 10 px² and seed blur **0 on both passes**; `two_pass_movie.py` says the table above.
Adopting the first on `zolIMa/fXgbTl` produced **60,014 objects of median 14 voxels** end to end
(`obs['pass']`, 2026-08-22) where the same movie had given ~200 per timepoint.

**Pass 1's seed blur is the parameter that decides both.** One variable at a time, `flow.small.pt`,
8 planes of t=15, per plane, pass 2 fixed at seed 2.65 µm / affinity 0.8 / blur 0 / min 1.1 µm²;
`diam` is the equivalent-circle diameter of the median object:

| pass 1 seed blur | pass 1 objects | pass 1 diam | pass 1 foreground | **pass 2 surviving the fill** |
|---|---|---|---|---|
| **0** | 752 | **2.56 µm** | 10.2% | **1** |
| 1.0 | 347 | 6.65 µm | 9.7% | 128 |
| 1.75 | 242 | 8.28 µm | 9.1% | 172 |
| **2.5** (the default) | 192 | **8.75 µm** | 8.6% | 209 |
| 4.0 | 96 | 10.45 µm | 6.5% | 349 |

At 0 every connected component of the thresholded prob map becomes its own object — coastal's
`predict_frame` docstring says so outright — and the result is speckle at 2.56 µm against an ~11 µm
cell. Past 2.5 the blur starts suppressing prob below threshold and real foreground goes with it
(8.6% → 6.5%), so more of pass 1's territory falls to pass 2 for the wrong reason.

**Pass 1's min fragment is NOT the lever**, contrary to the paragraph above: at blur 1.75, sweeping it
1.1 → 2.0 → 4.0 → 6.5 → 11.0 µm² moves pass 1 from 242 to 235 objects and pass 2 from 172 to 177. It
matters when pass 1 is producing sub-floor fragments, which is a symptom of the blur being wrong. Fix
the blur first; the floor is then almost inert.

`seedSize` and `minComponentSize` were typed `int` in the spec with a step of 0.5 until 2026-08-21,
and `ParamRenderer` runs `parseInt` on an int slider — so half the stops were dead and neither
column above was reachable. Both are `float` now, ratcheted by `an int param never declares a
fractional step`.

**Measured, first end-to-end run** (`zolIMa/fXgbTl`, 31 T × 32 Z × 420 × 441, mem-TOM, one tile):
training 67 s; segmentation **689 s**; 6220 objects, 175–222 per timepoint with no drift. On the
mid-plane that is 37/28/34 objects against an intensity watershed's 33/29/29 — within ~10%, with
visibly better separation of touching cells. Cost scales with pixels × planes, so the uncropped
`Dml3RG` (~5.9× the XY area) is over an hour for the same frame count: this is an overnight task,
which is what the preview is for. The size distribution is bimodal — mode 4–5 µm against an 11 µm
cell — i.e. the small-particle population dominates by COUNT; splitting those off is gating, not a
segmentation parameter. Reproduced by `docs/todo/flow-seg-experiments/first_task_run.py`.

Design record: [`docs/todo/COASTAL_SEGMENTATION_PLAN.md`](todo/COASTAL_SEGMENTATION_PLAN.md);
evidence and dead ends: [`docs/todo/SEGMENTATION_OPEN_PROBLEM.md`](todo/SEGMENTATION_OPEN_PROBLEM.md).

---

## QC findings

Cellpose and coastal bank `qc/segment.<backend>/<vn>.json` through `bank_segment_qc!` (`qc/segment.jl`):
the per-type count as `metrics.nCells`/`byType`, a `warn` `segment.no_cells` when the base count is 0,
and three `info` **`seg.*`** findings that point back a step
([`TASK_DISCOVERY_PLAN.md`](todo/TASK_DISCOVERY_PLAN.md) P4). They show wherever QC shows — the image's
QC dot, `get_qc_metrics`, and one `[QC] seg.<code>: …` line each in the task log.

**Inputs cost nothing extra.** The runner already ran `np.unique` per frame to count labels;
`label_sizes` keeps the counts it returns, and `object_stats` summarises them into `frameCounts`
(objects per timepoint) and `eqDiameterUm` (101 percentiles of each object's equivalent diameter —
the equal-area circle in 2D, the equal-volume sphere in 3D). Both ride in the runner's `qcOutPath`
JSON as `objectStats`, beside `labelCounts`. Thresholds live only in Julia.

| Code | Fires when (placeholder band) | Needs |
|---|---|---|
| `seg.diameter_mismatch` | 2D only: median equivalent diameter over 2× off the given diameter, either way; then nothing else about sizes is judged | a diameter, ≥ 20 objects |
| `seg.fragmented` | 2D (median within 2× of the given diameter): ≥ 40% of objects < 0.33 × the objects' own median. 3D: median < 0.5 × the given diameter, or ≥ 40% of objects < 0.33 × it | a diameter, ≥ 20 objects |
| `seg.merged` | 2D (median within 2× of the given diameter): ≥ 15% of objects > 1.6 × the objects' own median. 3D: ≥ 15% of objects > 1.6 × the given diameter | a diameter, ≥ 20 objects |
| `seg.counts_unstable` | median frame-to-frame change in the count ≥ 20% of it | ≥ 5 frames, ≥ 10 objects per frame on average |
| `seg.nuclei_unmatched` | fewer than half the cells got a nucleus (counted before `removeUnmatched`) | a `base` + `nuc` run or Import labels with matching on, ≥ 20 cells |
| `seg.nuclei_fill_cells` | matched nuclei's median area ≥ 0.9 × their cell's (swapped channels: HeLa nuclei sit at ~0.16, swapped at ~0.97) | a `base` + `nuc` run or Import labels with matching on, ≥ 20 matched pairs |

Why the split: cellpose-SAM segments well at a wrong diameter (the QC correctness eval, BIABench HeLa
and NPC counting, PR #2649): against the given diameter, a ÷3 or ×2 setting
flagged nearly every image as fragmented or merged while the result was unchanged. The sizes then
report the parameter, so they say that, and fragments and merges are judged within the population.
3D keeps the given diameter as the reference: z-stitching chains or slices whole populations (the
lateral-line runs, same eval), and the 2D rule would excuse exactly that as a wrong Diameter.

The "given diameter" is cellpose's `cellDiameter` for the `base` group. Coastal has no diameter
param, so only `seg.counts_unstable` can fire there; stacked `base` passes with different diameters,
or a diameter ≤ 0, skip the size findings, because "smaller than the diameter" is then the design.

Each finding's `long` names the **Cleanup** step to check before tuning the segmenter — smoothing and
AF correction for fragments and merges, temporal smoothing for unstable counts — because tuning the
segmenter on noisy input is the common trap. The copy is in `app/src/qc/text.jl`.

> **The bands are placeholders, not calibrations.** They come from geometry (a two-cell merge raises
> the equivalent diameter ×1.26 in 3D, ×1.41 in 2D) and counting noise, not from real data. They stay
> `info` until they have been looked at on real crops (`SEG_*` constants in `segmentation.jl`).

**Discovery toggle.** With `CECELIA_MCP_DISCOVERY=off` the observer MCP drops `seg.*` findings from
`get_qc_metrics`, `get_image_info`, `list_images` and the `[QC] seg.` lines of `get_task_log`, so a
guide run can be measured without them (TASK_DISCOVERY_PLAN Decision 9).

---

## Viewer integration

The WebGPU viewer draws ONE segmentation's mask at a time — the one ticked (eye) in the viewer panel's
segmentation list (`settings.getLabelVisibility`; several at once is parked in
`docs/todo/MULTI_MASK_PLAN.md`). The mask is the base file, `img_labels_path`, read through
`/api/viewer/slab?labels=<vn>` at the image's geometry (`docs/ARCHITECTURE.md` → *Mask vs channels*).

**A segmentation's derived files** — `{vn}_halo.zarr`, `{vn}_nuc.zarr`, any `{vn}_{matchAs}.zarr` — are
drawn WITH its mask, as outlines (`docs/todo/MASK_FILE_LAYERS_PLAN.md`). They carry the base's cell ids,
so the slab route packs each into the base mask as a flag bit (`files=halo,nuc`, `compose_label_files!`):
`LABEL_FILE_OUT_BIT` where the file reaches past the cell (a halo ring), `LABEL_FILE_IN_BIT` where it
overlaps it (a nucleus). The shaders (`shaders/label_layers.wgsl`) strip the flags for colour,
population table and pick, keep drawing the base region as before (filled or contoured), and outline
the file region — on the 2D plane view only; a 3D or z-window projection draws the cells as without
them (a 3D halo's cap would stack a rim per plane). All files show by default — the old R viewer's choice; the chips under the ticked
segmentation's row turn one off (`settings.getLabelFilesHidden`). A file is named by its suffix after
the base stem (`img_label_files`); `/api/viewer/meta` lists them in `labelFiles`. A task preview or a
live run draws its base store only. Movies and stills draw the same files: the viewer's look carries the
hidden ones (`labelFilesHidden`), `movie_mask` resolves the rest and the runner packs them per frame
(`wgpu_host.compose_label_files`, the slab route's rule).

### Previewing a running run

A segmentation's label store can be watched **while it is still being written**. That works because of
how `predict_from_zarr` streams: the store is created at its full final shape before the first frame,
then filled one timepoint at a time, and every per-frame step (seam stitching, size filters, nuc/base
matching) runs *before* the frame is written. So a completed frame in the preview is the **final** label
data, not a provisional pass.

Within a frame, each XY tile's **raw** labels go to the store as soon as the tile is done
(`_stream_tile`), so the frame fills in tile by tile — the only progress a single-plane image (a big
multiplex scan: one frame, minutes of tiles) has to show. Those are provisional: seams unstitched,
nothing filtered or matched, and the frame write overwrites every pixel of them. A frame of one tile
skips it (the frame write follows at once), and so does an empty tile. Measured on a 4280×6199 plane at
1280 px tiles: 20 tile writes, 174 ms in all, against a run of about two minutes.

What makes it discoverable is the task, not the image: `ccid.json` registers a label set only when the
run **succeeds**, so mid-run there is no `labels` entry to put in a picker. Instead the task declares
its in-flight output via the `live_outputs` trait (`app/src/tasks/task.jl`), the scheduler records that
on the `TaskRecord` at submit time, and `GET /api/tasks` publishes it. The frontend reads that
snapshot on every task lifecycle event (`liveLabelPreviews` in `utils/overlayAutoShow.ts`) and offers a
⚡ row per in-flight store in the viewer window's "On the image" overlay (`VwOnImageOverlay.vue`,
`composables/useLivePreview.ts`).

Declaring it is opt-in per task, because writing-as-you-go is a property of the backend:
`segment.cellpose` streams (`live_outputs(::CellposeSegment, params) = segment_live_outputs(params)`),
while `segment.branching` assembles its store in RAM and writes it once at the end, so it correctly
declares nothing.

The preview reads the run's **staging** store, not the final path — see *Stores are written staged*
above. This matters on a re-run: until the run completes the final path still holds the PREVIOUS
segmentation, so a preview aimed there would quietly show the old labels while the new ones are being
computed. `live_outputs` therefore declares the `.partial` filenames while carrying the plain
`value_name` alongside them, because the viewer names the layer from the value_name (`({vn})` is what
the recolour and layer-eviction logic match on), not from the file.

In the viewer window's "On the image" overlay the ⚡ toggle points the viewer at the store through
`viewerStore.liveLabels` (`syncLiveLabels` in `composables/useLivePreview.ts`), and the viewer reads
that vn's mask with `live=1` on the slab route (`live_labels_store_path`, `api/src/viewer_api.jl`). The
server derives the `{vn}.zarr.partial` path from the vn and never takes a path from the client. It
takes precedence over a ticked segmentation and gets the Segmentation section's opacity, outline and
show/hide controls. A few things differ from a normal mask:

- **Level 0 only on disk, every level served.** A label store declares its whole pyramid in `.zattrs`
  when created, but levels 1…N only exist once the run finalises it. A big scan at fit zoom asks for
  one of those, so the live read answers a declared-but-unwritten level by striding level 0
  (`live_level_stride` / `read_slab_strided`, `api/src/viewer_api.jl`) — level L of every label pyramid
  IS `level0[::2^L, ::2^L]`, so it is the level the run will write. It reads `4^L` times the bytes of a
  real level: ~95–115 ms for the whole 4280×6199 plane at L2–L3 against 3–7 ms, once per re-stamp.
  A durable mask still gets the 409 for a level it lacks (`label_level`).
- **Refetch on a re-stamp.** Progress ticks re-stamp `liveLabels` (at most one per 2 s, since cellpose
  emits a tick per XY tile). Each stamp reloads the frame on screen, and its `_lv` cache-buster
  misses the HTTP cache, because the same URL returns more filled frames each time.
- **A refresh may find the store gone.** The finishing run renames the staging store onto the final
  path, so a fetch can lose the race. The route answers 409 ("nothing to draw"), not an error. The
  task-finished snapshot then drops the row, and the viewer falls back to the ticked segmentation.
- **A task can outlive its store's promotion.** A composite (`segment.coastalMeasure`: segment, then
  measure) keeps running — and keeps declaring the store — for minutes after the segment step
  promoted it. The viewer sends the task's `started_at` as `liveSince`; with the staging store gone,
  the route serves the FINAL store if it was written at or after that (`store_written_at` — the newest
  mtime among the store's root metadata files, which the run wrote). An older final store is the
  previous segmentation a re-run has not replaced yet, so it stays a 409.

The toggle is deliberately **not** persisted: it describes a store that exists only while one task
runs, so restoring it later would produce a dead toggle.

### Previewing params BEFORE a run (the task preview)

A different thing from the section above, and the two are easy to confuse. *That* preview watches a run
that is already going. **This one runs no task at all**: it executes the segmentation's own compute over
the one region napari is showing, so params can be judged in under a second instead of by waiting out a
full run and looking at the result. Full design + every measured number:
[`docs/todo/TASK_PREVIEW_PLAN.md`](todo/TASK_PREVIEW_PLAN.md).

| | Live preview (above) | Task preview (here) |
|---|---|---|
| What it shows | a run in progress | what a run *would* produce |
| Runs when | a task is running | on demand, no task submitted |
| Viewer label | `{vn} · live` | `{vn} · preview` |
| Backed by | the run's staging store | nothing — an in-memory block |
| Scope | whole image, as it fills | ONE z-plane of the visible region, at most 1024² L0 px |

**The region budget.** The region is what is on screen, capped at `PREVIEW_REGION_MAX_SIDE` (1024) L0
pixels per axis and centred on the view (`frontend/src/utils/viewer/visibleRegion.ts`). 1024² is four
512² model tiles — ~17 s on Apple MPS with Cellpose-SAM, inside the browser's 90 s request timeout;
2048² (~70 s) is not.

**The preview box.** The first preview's region becomes a box on the image (dashed outline) that the
user owns: panning leaves it where it is, and a parameter change re-runs the same box, so settings are
compared on the same cells. Edges and corners resize it (clamped at the budget), the grip moves it, the
pencil draws a new one, and the refresh button drops it onto the current view. Switching the preview
off or opening another image discards it. The box is clipped to the canvas, its button bar kept
inside it (`placeBox`) when the corner is off-screen. An image within the budget on both axes has no box: it is
previewed whole (`previewBoxNeeded`). Geometry: `frontend/src/utils/viewer/previewBox.ts`; bridged
across windows as `viewerStore.previewBox`. 3D views ignore it.

**Several models at once.** *Compare in preview* runs the same params with other models on the same box
and shows their outlines side by side: [`UI.md`](UI.md) → *Comparing models in the preview*.

**Where the compute happens.** `preview/preview_worker.py`, a resident process on **:7656** (like the
legacy bridge and Pluto, on the un-pooled `jobs.jl` rail — a preview that queued behind a full
segmentation would not be a preview). Resident because a process that can segment costs **17.7 s** of
imports before it can answer: fatal per preview, irrelevant once. It calls `CellposeUtils.predict_slice`
— the same method the full run uses — so a preview cannot drift from the thing it previews.

The worker also renders **stills** — card filmstrips and keyframe thumbnails on the viewer's shader
(`render` command, `docs/todo/STILLS_WORKER_PLAN.md`) — because it already is the resident Python process
a still would otherwise pay ~1.9 s to start. Requests run off its event loop, renders and previews under
separate locks, so neither waits for the other.

**Nothing is written to disk.** The worker returns the mask block (`cecelia.utils.block_transfer`) and
the bridge builds a full-label-extent lazy array with that block placed in it, so the layer aligns with
the image by shape alone with no `translate`. An earlier design wrote a never-promoted scratch store;
it needed its own staging lifecycle and left debris the sweep's active-window heuristic then refused to
collect. A preview is a picture, not data.

**The params are prepared exactly as a RUN prepares them — `preview_params_for_run` is the one entry
point.** Two steps, and each has been a live bug:

1. **`section` sub-params are lifted flat** (`_flatten_sections`, what `run_task` does). A section is a
   UI grouping, so the form holds its params nested and every `_run_task` reads them flat.
2. **Then the task translates its own params** (`preview_params`) — cellpose resolves channel NAMES to
   0-based indices and a custom model name to a checkpoint path.

Sharing `predict_slice` does NOT make the params shared. Skipping (2) produced `ValueError: invalid
literal for int() with base 10: 'CH3'`. Skipping (1) produced nothing at all, which is worse: Python's
`params.get(k, default)` filled every gap silently, so `blockSize` fell back to 512 and the preview
reported a tile seam on a run configured for 4096, while `normaliseToWhole=false` was ignored and the
preview normalised differently from the run. **Design against the silent default** — one entry point,
not a fix per param. The frontend flattens too (`TaskRunner.previewParams`), because its own warnings
read the same params; the backend still flattens because the chain path persists them nested.

**Opt-in per task**, the `live_outputs` shape: `task_previewable(::CciaTask) = false` is the base, a task
overloads it beside its struct, and there is a `CompositeTask` overload because the module page runs
`segment.cellposeMeasure`. `GET /api/tasks/definitions` stamps it onto each spec as `previewable`.

**A whole-image preview** (`editImages.splitTissues`): a task whose answer depends on the whole image —
tissues are found and numbered slide-wide — ignores the region and says so in the reply
(`wholeImage: true`, plus `region` = the whole image and `countNoun: "tissue"` so the summary reads
"6 tissues"). The viewer then draws no preview box. It stays cheap by detecting on a ~10 µm/px pyramid
level and staging the mask full-image at every level (`_stage_detection_labels`).

**What it does NOT tell you** — all three surfaced in the UI rather than left to be discovered:
- **One z-plane.** A visible z-stack costs ~89 s with no shortcut (cellpose rescales to a canonical
  diameter, so cost tracks CELLS, not pixels — a coarser pyramid level buys only 2.5× for 16× fewer
  voxels). In 3D display mode it previews the current plane and says so: *"2D preview only — diameter,
  boundaries and splitting match the run; counts and z-extents will not (no z-stitching)"*.
- **Base model only.** The nucleus pass and `_match_nuc_cyto` don't run. With `removeUnmatched` the
  matching *deletes* base labels that found no nucleus, so the run finds **fewer** cells than the
  preview shows — the warning says which case you're in. Skipped when the overlap was quadratic in
  cell count (26.9 s at 400×400 labels against a 0.14–0.38 s preview); it is one histogram now
  (`overlap_counts`), so what a nucleus preview would cost is the second model's inference.
- **Not tiled like the run.** `SegmentationUtils` tiles at `blockSize` and re-stitches labels split
  across each seam; the preview segments the visible region as ONE tile. Where a seam would cross the
  region the run's mask is two inferences plus an IoU re-join and the preview's is one, so counts and
  boundaries near it differ — flagged as *"Run would tile this"*. The test is positional
  (`_run_tile_seams`): the grid is anchored at the image origin, so a 600 px region inside one 1024 px
  tile has no seam while a 300 px one straddling y=512 does.
- **"0 cells" is qualified.** A drift-padded plane returns 0 and otherwise looks exactly like too large
  a diameter, so the worker checks `zarr_utils.read_valid_box` and reports `hasSignal`/`noSignalWhy` →
  *"No image data here"* (padding) or *"Region is blank"*.

**The label modifications DO run** — `post_process` (erosion, expansion, the size filter, border
clearing) is applied to the previewed plane, so tuning `minCellSize` or `labelExpansion` changes what
you see. It is the run's own method, called with `la_t=None, T=1` (the whole-array branch the run uses
per frame), and the count is taken *after* it so the readout matches the mask.

It is **crop-aware**, which is the part that needed designing rather than plumbing. Two steps read the
array edge as the image edge, and on a visible region it usually isn't — both errors showing fewer
cells than the run produces: `clearTouchingBorder` would clear every cell at the crop edge (worse the
more you zoom in), and the size filter would judge a cell on its *clipped* pixel count. The worker
passes `real_border` (derived from the region bounds vs the axis lengths), so clearing happens only at
genuine image edges and clipped labels are exempt from the size filter. `real_border=None` — what the
run passes — is exactly the old behaviour, pinned by tests on both sides. Residuals: `labelExpansion`
stays approximate at a crop edge (fixing it needs a halo, which would change what the preview reads for
an edge-only cosmetic difference), and `clearDepth` needs a stack so a one-plane preview can never
apply it — covered by the 2D warning.

**It never guesses which image it is looking at.** `GET /api/preview/status` exposes the open image, and
`/api/preview/run` *checks* the caller's `imageUid` rather than using it to select — mismatches are 409s.
The region and the pixels come from the same store by construction, because a drift-corrected store is
padded larger than its source and pairing one's region with the other's pixels would silently preview
the wrong area.

A **mismatch refusal is amber, not muted text**: `version-mismatch` and `image-mismatch` are the two
states that look exactly like a working preview of the wrong pixels, so they go through the severity
model (`frontend/src/utils/taskPreview.ts` → `previewNotice`) alongside the four warnings above. The
backend owns the explanation — it knows which version is open and which the task reads, so its message
is the tooltip detail and the frontend supplies only the short label, keyed on `code`. What stays quiet
is setup the user can already see: no image open, no model chosen. Amber for those too would just teach
people to ignore amber.

**Two things the preview must never do: keep previewing forever, and look busy forever.** The re-preview
trigger is deduped at its source (the viewer's view-change events), the pin drops the queue the moment
it is set (`dropPending`, not `cancel` — the run in flight is the freshest and its mask is the one on
screen), and `/api/preview/run` is deadlined at `PREVIEW_RUN_TIMEOUT_MS` so a wedged worker or viewer
surfaces as *"Preview timed out"* instead of a permanent "Previewing…".

---

## Importing labels

`segment.importLabels` takes a label image made outside Cecelia — another tool, or a segmentation
run elsewhere — and writes it as a label set no different from one a segmenter wrote.
`segment.importLabelsMeasure` adds **Measure labels**, so the set arrives with its `label_props` and
is ready to gate. That is the one to run: labels alone give gating, tracking and plots nothing to read.
Handler `app/src/tasks/segment/import_labels.jl`; the streaming is
`python/cecelia/utils/label_import_utils.py`. Out of scope: importing a precomputed props table —
Measure labels is the canonical producer of `label_props`.

**Sources.** One path per role from the `matchAs` vocabulary: **Cell labels** (`base`, required)
becomes `{vn}.zarr` and the cell table; **Nucleus labels** (`nuc`, optional) becomes `{vn}_nuc.zarr`
and only adds `nuc_*` columns to it. Each is an OME-Zarr store (multiscales or a bare array — level 0
is read) or a TIFF (series 0, level 0). The form's picker is a `filePath` with `dirExtensions`, because
a store is a folder (`docs/MODULES.md` → *Param types*).

**A taken name is refused, not replaced** — the rule every label writer follows (*A taken output name is
refused unless "Overwrite existing" is ticked*, under *Output zarr layout*). The composite stops there too, so nothing is re-measured.

**What the import enforces** — every rule a segmenter's output already satisfies:

| Rule | How |
|---|---|
| Shape = image minus C | Checked for every source before anything is written. Only length-1 axes may differ (a 2D TIFF on a `(1, 1, Y, X)` image); any other mismatch fails naming both shapes. A store's NGFF axes must also agree, so a z-stack cannot be read as a time series. |
| uint32 | Each block is cast; negative ids, non-integer floats and ids past uint32 are refused rather than wrapped. A bool array is refused as a binary mask. |
| Ids unique across timepoints | A frame is renumbered (offset by the running maximum) only when its ids could collide with an earlier frame's. A movie already numbered uniquely keeps its ids; one numbered from 1 per frame, or with one id along a track, gets the segmenters' monotonic numbering. |
| Nucleus ids name their cell | **Match nucleus ids** off (default): ids are kept, and the share of nucleus pixels inside a cell whose ids disagree is banked as `idMismatchFrac`. Above 0.25 the run banks `segment.import_ids_unpaired` (warn). On: each frame is overlap-matched with the segmenters' rule (below), unmatched nuclei dropped. |
| The image's pyramid depth | `write_label_pyramid` with the image's level count. |

Output goes through `staged_store` + `open_multiscales_for_writing(kind='labels')`, then
`register_label_files!` and `bank_segment_qc!` under `segment.importLabels` (`segment_counts.json`,
`nCells` banked for the cohort), as every segmenter does.

**Matching is the segmenters' rule, computed sparsely.** `SegmentationUtils._match_nuc_cyto` needs
both whole frames in RAM and a dense cell × nucleus IoU matrix — on a 45k × 28k tilescan that is ~10 GB
of frames and a matrix of cells squared. The import accumulates per-block overlap counts instead and
applies the same rule (`match_nuclei_to_cells`) to the co-occurring pairs (`match_to_base`).
`test_label_import.py` pins the sparse counting against the segmenters' dense path.

**Memory is one block per source**, not a frame: blocks are chunk-aligned and up to 4096 px on a side,
never smaller than either store's chunk. A TIFF read through tifffile's zarr view decodes one strip or
tile per chunk, so a TIFF written as one uncompressed strip per page still costs a whole page per read
— that is the file's layout. The pyramid's level 1 is built by `write_label_pyramid` one timepoint at a
time, i.e. a quarter of a frame in RAM.


## Measure labels

`segment.measureLabels` reads label zarrs and the intensity image and writes per-cell measurements as an AnnData `.h5ad` file. It is a standalone task and also the second step of the `segment.cellposeMeasure` composite.

```
Julia (measure_labels.jl)
  → resolves intensity image path from ccid.json "filepath"
  → reads label zarr paths from ccid.json "labels[outputValueName]"
  → writes JSON params to {task_dir}/tasks/measureLabels.{id}.params.json
  → spawns  app/src/tasks/segment/measure_labels_run.py via run_py (nThreads = CPU-pool headroom, ≤ 8)
  → on success: writes {outputValueName} → "{outputValueName}.h5ad" to ccid.json "label_props"

Python (measure_labels_run.py)
  → opens each label zarr; derives label type from filename suffix
  → constructs MeasureUtils(params, dim_utils)
  → calls measure_from_zarr(label_zarrs, im_dat, log, n_workers=nThreads)

MeasureUtils.measure_from_zarr
  → pass 1, per timepoint (labels only, threads): scan_label_bboxes → every object's bbox,
    widened by its secondary (nuc/cyto/halo) objects
  → plan_regions: each object is OWNED by the 1024 px XY block holding its bbox start
  → pass 2, per block (worker processes): crop = union of the owned objects' bboxes (full Z)
      → zero everything not owned, relabel owned 1..k
      → regionprops_table for morphology (2D: full set; 3D: skimage subset)
      → if extendedMeasures=True: trimesh marching-cubes mesh per cell, crop origin added back
      → per channel: read (+ Gaussian halo, smooth, trim), mean (bincount) or median intensities
        for the base and each secondary type; on a channel in `clipCeilings`, each cell's voxels
        at the ceiling (raw values, before the smooth) → obs `clipped_voxels_<c>`
  → concat, sort by (t, label) → AnnData → write .h5ad
```

### Clipped cells

The import probe says a channel clipped, as a share of its voxels (`import.channel_saturated`). At
measure time the handler passes the probe's ceiling (`topValue`, from `intensity_utils.saturation_stats`)
for each flagged channel as `clipCeilings` (`measure_clip_ceilings`, `app/src/qc/clipped_cells.jl`), and
each cell's voxels at or above it land in obs `clipped_voxels_<c>` (`docs/DATAMODEL.md`). Only when the
intensities come from the `default` store — the one the probe measured; a derived image has other values,
so the run log says the count was skipped. QC then banks one `info` **`measure.cells_clipped`** per
channel with clipped cells ("17 of 2400 cells have clipped intensity in CD8", by channel name;
`nCellsClipped` + the column in `detail`) and the metric `maxClippedCellFrac` (the worst channel's share,
cohort-compared; 0 when the image was checked and nothing clipped). On a movie a "cell" is a cell-frame, as in `nCells`.

**No `warn` level.** There is no basis for one yet: the import's own `warn` level is an uncalibrated smoke
alarm (`_SATURATION_WARN_SIGNAL_FRAC`), and nobody has measured what share of clipped cells changes a
gate or a cluster. The relative signal is the cohort comparison of `maxClippedCellFrac`. Add a level,
with its basis, in `qc/clipped_cells.jl` once real sets show where the share starts to matter.

### Bounded memory: block ownership

A whole timepoint is never in RAM — a 25-channel 16898 × 20329 tile scan needs ~51 GB that way and
was OOM-killed. Peak is now one block per worker (measured on that scan: 1.8 GB total at 4 workers,
3.1 GB at 8; 23 s at 8 workers for 110k cells). Full design and measurements:
[`docs/todo/MEASURE_TILING_PLAN.md`](todo/MEASURE_TILING_PLAN.md).

- **Every object is measured exactly once, never dropped.** Ownership, not the old R
  `clear_border` + dedup, which silently lost any object wider than the overlap that straddled a seam.
  An object reaching more than `MARGIN_CAP` (512 px) past its block is measured from its own crop.
- **Identical to a whole-plane pass.** skimage runs unchanged on the crop, and every value depends
  only on the object's own pixels. The Gaussian halo is the kernel radius (`int(4σ + 0.5)`), so
  smoothed values match too. Pinned by `test_measure_block_ownership.py`.
- **No tiling params.** The block is `block_size_for(labels)`: 1024 px rounded up to whole chunks of
  the label store (`zarr_utils.store_xy_tile`), so reads never over-fetch. Measure has no
  `blockSize`/`overlap` in its form: inside `cellposeMeasure` a shared key would silently take
  cellpose's tile size.
- **Processes, not threads, for pass 2.** skimage's per-object props hold the GIL: threads stall at
  ~2 workers, processes scale ~5× at 8. Started with `spawn` on every OS, so a caller's `__main__`
  must be import-safe (`measure_labels_run.py` is).

### Update measures (edits drawn in the viewer)

`segment.update_measures` (`update_measures.jl`, hidden; the button in the viewer's Edit panel) writes the
edit log into a copy of the mask, measures it with the settings of the last measure (`last_measure_settings`),
carries over every column, embedding and run record only the old table has (`carry_table`), then swaps mask
and table in together (`app/src/label_update.jl`).

- **Only the edited timepoints are measured.** A cell's measures come from its own timepoint, so
  `splice_timepoints` (`measure_utils.py`) puts the new rows beside the old ones: 14 s instead of 190 s on
  180 timepoints and 47k cells. It needs a run log with nothing on the mask or image since the last measure
  (`table_measured_as_is`), and the unedited cells at those timepoints to come out as before. Otherwise
  (settings changed, a table from before the µm fix, no cell to compare) everything is measured again.
- **Nucleus and halo masks follow** (`label_sibling_utils.follow_siblings`), and are swapped in with the mask.
  The halo ends up as one grown from the new outlines; neighbours whose ring gave or got room are measured
  again too. Its size is the one the last run on record used (`last_halo_settings`) unless the store
  shows another: a halo that reaches further, or stops short with room left (`halo_settings`). Crowded cells
  hide the size, so with no run on record a cell drawn into free space can get too thin a halo there. A
  nucleus stays with its cell while it lies in it more than in any other, else goes to the cell holding at
  least half of it, else is removed. The viewer draws both as they were until the update.
- **New cells and their pass.** On a multi-pass mask a cell split off gets the pass of the cell it was cut
  from; one drawn or painted by hand reads `unknown` (`zarr_utils.with_new_cells`).
- **A table of another mask stops it.** An unedited cell that is gone, new or elsewhere means the ids name other
  cells now, so tracks can't be carried over by id: *Measure labels* first. The edits stay.
- **Waiting track edits are written too**, and measured tracks are measured again. With track edits alone the button
  starts `tracking.update_tracks` instead, which leaves the mask as it is (*Track edits in the update*, below).
- **Killed or refused, nothing is lost.** Before the swap the edits still wait; inside it, the next task,
  export or project open finishes it (`finish_label_updates!`).

#### Track edits in the update

The same for `tracking.update_tracks` and `segment.update_measures`; both swap in as above.

- The log is replayed over the tracks of the table **before** the edits, and the result is written to the new table by
  label (`write_track_frame!`, shared with `tracking.correct`). An edit made on other tracks, or one that no longer
  fits, stops the run.
- The tracks are measured with the `dims` and `windowMinutes` of the newest run that measured them, composites included
  (`last_track_measure_settings`). With none on record the run stops and the viewer asks. Tracks that were never
  measured are measured only when a track edit waits.
- When any track ended up with other cells, whichever edit did it, what was computed along the tracks (HMM states, motifs,
  track clusters) goes with its records. Otherwise it is carried over.
- With a track edit the cell table is first compared with the mask, ids and centres (`track_table_checked`). Every
  timepoint when the run log can't say they belong together, else those of the edits and 16 across the movie. A table
  of another mask stops the run and is noted (`table_of_other_mask`): the viewer can then take the track edits off
  (`track_retire`), so that *Measure labels* runs again. Outlines keep waiting.

### Output

| File | Contents |
|---|---|
| `{task_dir}/labelProps/{outputValueName}.h5ad` | AnnData: obs=cell labels, X=all features, obsm["spatial"]=centroids, obsm["temporal"]=timepoints |

### ccid.json `label_props` field

```json
{
  "label_props": {
    "default": "default.h5ad"
  }
}
```

Flat `Dict{String,String}` — value_name → h5ad filename. Written by `measure_labels.jl` on completion; read by `_load_image` into `CciaImage.label_props`.

### Morphology properties

The derived shape descriptors are ported from the old R `measure_utils.py` so the two versions agree
(`oblate`/`prolate` are **axis-length ratios**, not a circularity proxy). `bbox` is **not** saved — it's a
structural extent, not a QC measure, and nothing reads it.

**2D**: area, perimeter, eccentricity, orientation, major/minor axis, solidity, feret diameter, convex area, equivalent diameter, extent → derived: `oblate` (minor/major), `prolate` (major/minor), `aspect_ratio` (major/equivalent_diameter), `perimeter_to_area` (perimeter²/area), `fill` ((convex−area)/convex).

**3D basic** (skimage, no mesh): area (voxel count = volume), extent, `equivalent_diameter_area`, `euler_number`, and the inertia tensor → derived: major/interm/minor axis lengths **in µm** and the ellipticity ratios `ellipticity_oblate` (minor/major), `ellipticity_prolate` (major/minor), `ellipticity_interm_oblate` (minor/interm), `ellipticity_interm_prolate` (interm/minor). `solidity` is **not** available here (needs a convex hull → extended).

**3D extended** (`extendedMeasures=true`, requires trimesh): `surface_area`, `volume_mesh`, convex hull area/volume, `solidity` (mesh/hull volume), `sphericity`, `surface_to_volume`, `feret_diameter_max_mesh` — from a mesh built **in µm** — plus the same moments-based axes and `ellipticity_*` as the basic path (one fit for both).

**Why µm, not voxels.** A 3D voxel is rarely a cube (two-photon: ~0.5 µm in XY, 2–5 µm in Z), and an axis ratio or a surface area cannot be rescaled after the fact. On the voxel grid a cell stretched along Z by the PSF is *short* along Z, so the PSF axis lands in the minor slot and `ellipticity_interm_oblate` — which exists to leave the PSF axis out, as in old R — reports the stretch as flattening (zolIMa/fXgbTl, 2.0 × 0.33 µm voxels: median 0.13 on the voxel grid vs 0.71 in µm). The axes come from the second moments, taken to µm by the spacing; old R fitted an algebraic ellipsoid to the hull vertices, which on 40 rotated synthetic ellipsoids was ~7× less accurate (median ratio error 0.025 vs 0.004). Counts (`area`) and centroids stay in voxels. Tables measured in µm carry `uns["shape_units"] = "um"`; an image without a pixel size on every axis is measured on the voxel grid (`"px"`), never with a partial calibration.

### $include template system

The `imageTiling` param section in all task JSONs under `segment/` is shared via `{"$include": "imageTiling"}` which splices in `app/src/tasks/fragments/imageTiling.json` at spec load time (resolved in `_task_spec` via `_resolve_spec_includes`). Cellpose and Optical flow share the same `blockSize`, `overlap` definitions with no duplication. Measure labels has no tiling params (see *Bounded memory: block ownership*). There is no Z tiling: the whole stack goes to the segmenter in one call, which stitches across Z itself.

---

## Branching (skeleton analysis)

`segment.branching` skeletonises an existing segmentation into a **branch/path network** for fibrous
non-cell structures (SHG collagen, FRC networks, dendritic stroma, nerves). Task files:
`app/src/tasks/segment/branching.{jl,json,_run.py}`.

Pipeline:
1. Load the input labels zarr (from `img.labels[value_name]`).
2. **Optional** `refPops` mask: Julia resolves the selected population to a label-ID list via
   `resolve_pop_type` + `cells_in_pop` (Decision 7) and hands it to Python — no gate evaluation
   crosses the language boundary.
3. **Optional** T-collapse (`integrateTime` + `integrateTimeMode`), Z-MIP (`flattenBranching`)
   and/or label-boundary conversion (`useBorders`). `integrateTime` gives **one network for the
   whole movie** instead of one per frame — much cheaper, and the right input when you want a
   single spatial summary to correlate against tracks pooled over time. Neither mode is a default;
   both are scientifically valid. Note the label stack always collapses by MAX (a union of where
   structure existed) — the *average* of a label image is meaningless, so `integrateTimeMode`
   applies only to the raw channel.
4. Per timepoint: binary closing (`preDilationSize`) → `skimage.morphology.skeletonize` → optional
   dilation (`postDilationSize`) → `skan.Skeleton` + `skan.summarize(separator='-')`.
5. Write a skeleton labels zarr at `{proj}/1/{uid}/branchLabels/{value_name}.zarr` (a **separate**
   registry from `labels/` — see below).
6. Write a per-branch labelProps sidecar at `labelProps/{value_name}__branch.h5ad`: one row per
   skeleton path, `X` = skan's measurements (`branch-distance`, `branch-type`, endpoint indices,
   Euclidean distance, etc.), `obsm['spatial']` = median of the branch's two endpoint coordinates
   (Decision 8), `obsm['temporal']` = `centroid_t` on timeseries. Each branch's **path** rides along
   as a polyline — skan's voxel path thinned by Ramer–Douglas–Peucker to `pathTolerance` px (*Line
   simplify*, default 0.5): `uns['paths'] = {offsets, coords}` (one polyline per row, voxel index of
   its frame), axes in `uns['path_axes']` (`python/cecelia/utils/skeleton_paths.py`). This is what
   the viewer and every recording draw — the skeleton as **lines**, not a second mask texture, so it
   costs no GPU cache budget (`skeleton_segments`, `app/src/skeleton_lines.jl`;
   `/api/viewer/skeletons`; `docs/todo/DRAW_SPEC_PLAN.md` Phase 3). A segment crossing z planes is
   split one piece per plane, so a plane view shows a branch on every plane it passes through. Each
   line is coloured by its branch's skan `branch-type` (the branch-type pops' names — `palettes.json` →
   `branchTypeColours` / `branchTypeNames`, Okabe–Ito, read by the viewer and the movie alike), as
   the old R viewer coloured them; the viewer's "On the image" overlay switches each skeleton on or
   off and shows the key. On real
   SHG data: Y7oL9h (3D, 7 t, 2,642 branches) 2.4 points per branch, ~18.7k segments after the plane
   split, ~0.8 MB of GPU line buffer; EaMaVq (Z-flattened, 201 t, 66,834 branches) 1.8 points per
   branch, ~170k segments, ~7.5 MB for the whole movie.
7. **Optional** anisotropy (`calcAnisotropy`): local structure tensor via
   `skimage.feature.structure_tensor` at the `Smoothing scale`, aggregated over `Grid spacing`
   boxes, eigendecomposed (both params are µm — see below). All the maths lives in
   `cecelia.utils.anisotropy_utils`. Algorithmic ancestry: Li et al. 2023 (ILEE_CSK).

   Written into the branch sidecar's `uns`, all under one `orientation_` prefix (2D shapes shown;
   3D is the same family with an extra leading spatial axis):

   | key | shape | what |
   |---|---|---|
   | `orientation_coords` | `(T, ny, nx, 2)` | box centre `(y, x)`, in PIXELS |
   | `orientation_eigval` | `(T, ny, nx, 2)` | eigenvalues, **ascending** `[λmin, λmax]` |
   | `orientation_eigvec` | `(T, ny, nx, 2, 2)` | eigenvectors as ROWS — `[…, i, :]` ↔ `eigval[…, i]` |
   | `orientation_box_length` | `(T, ny, nx)` | skeleton pixels in the box (the length weight) |
   | `orientation_box_coherence` | `(T, ny, nx)` | `(λmax − λmin)/(λmax + λmin)` ∈ [0,1] |
   | `orientation_summary` | dataframe, one row per frame | occupancy, cv, skewness, `MF_full_length`, `branching_act`, `anisotropy` |
   | `orientation_meta` | dict | `box_size_px`, `sigma_px`, `source`, `scale_um_per_px`, `flattened`, `t_index`, `eigvec_layout`, `eigval_order`, `fibre_direction` |

   > **Renamed from `ilee_*` (2026-07-29).** The old names claimed an ILEE lineage the arrays do
   > not have — see the box below — and `ilee_box_anisotropy` was per-box *coherence*, not the
   > per-image `anisotropy` scalar, which made the two easy to confuse. Runs banked before the
   > rename keep the old keys; re-run the task to read them.

   `t_index` maps stack position → real timepoint (`[-1]` when `integrateTime` collapsed it).
   **Never infer the timepoint from the position** — the pass used to skip empty frames, which
   silently shifted the whole T axis.

   > **The fibre direction is the MINOR eigenvector.** The structure tensor measures intensity
   > *gradients*, which are largest ACROSS a fibre, so its dominant eigenvector points
   > perpendicular to the structure. Always read the direction through
   > `anisotropy_utils.fibre_orientation`; never index `orientation_eigvec` by hand. The old ILEE
   > tangent tensor used the OPPOSITE convention (major = fibre), so these arrays are shape-alike
   > but **not** index-compatible with the old R vignettes — `uns['orientation_meta']` records
   > `eigval_order`, `eigvec_layout` and `fibre_direction` so a reader never has to guess. A 90°
   > error here is silent: the arrows still look like a plausible field.

   `anisotropySource` picks what the tensor reads — `skeleton` (default), `mask`, or `channel`
   (needs `fibreChannels`). The segmentation-derived sources are denoised and measure closest to
   the legacy skeleton-only estimator; `channel` is the only one that survives a bad segmentation.

   **The two scales are in µm, and that is what you set.** `Smoothing scale` and `Grid spacing` are
   physical, converted to pixels by the Julia handler using the image's own `PhysicalSizeX`. A fibre
   is ~2 µm thick whatever objective took the picture, whereas "12 px" means something different on
   every image — and a cohort with mixed calibration was silently incomparable before. The pixel
   values actually used, the µm asked for, and the µm/px used to convert are all recorded in
   `uns['orientation_meta']` (`sigma_px` / `sigma_um` / `um_per_px`, likewise for the box).

   > On an image with **no pixel size**, `PhysicalSizeX` resolves to 1.0, so the µm numbers land as
   > pixels. That is a QC `warn` (`branching.uncalibrated`), not a silent substitution.

   **What to actually put there.** This is the question the params look easy to get wrong on:

   | | what it controls | how to pick it | what going too low does |
   |---|---|---|---|
   | **Smoothing scale** (σ) | the neighbourhood the orientation is measured over | start near the **fibre thickness**, raise for thicker or noisier structures | reads pixel noise as structure — the field goes incoherent and the arrows stop agreeing with their neighbours |
   | **Grid spacing** (box) | how finely the field is **sampled** | as fine as you want to *look* at, then check the logged size | nothing statistical, but the stored grid explodes: boxes scale as **1/box²**, so halving the spacing **quadruples** the file |

   Those two failure modes are different, which is why the params are separate. Measured on EaMaVq
   (0.596 µm/px, 201 frames), alignment is the median angle between the field and each branch's own
   direction — lower is better:

   | grid spacing | grid | alignment | stored grid |
   |---|---|---|---|
   | 27 µm | 12×12 | 24.3° | 1.2 MB |
   | 9 µm | 36×36 | 16.7° | 10 MB |
   | **5 µm** | **68×68** | **14.9°** | **37 MB** |
   | 3 µm | 108×109 | 14.8° | 95 MB |
   | 1.8 µm | 181×182 | 14.5° | 265 MB |

   So finer genuinely *is* better here, with no noise penalty — σ already did the smoothing, and the
   only cost is file size. Alignment flattens out below ~5 µm, which is why that is the default.
   **The run logs the resulting grid and its size**, and warns past 100 MB
   (`branching.aniso_grid_large`) — read that rather than guessing.

   **Defaults are measured, not guessed** (EaMaVq SHG, scan in
   `docs/todo/SPATIAL_ANISOTROPY_PLAN.md` Decision 4): `skeleton`, σ = 7 µm, box = 5 µm. Tune σ on
   *direction contrast* (`anisotropy_utils.direction_contrast` — near-vs-far agreement), never on
   coherence and never on neighbour agreement alone: both are trivially "improved" by blurring the
   field into uselessness.
8. QC: `nBranches` / `nSkeletons` / `meanBranchLength`, plus `anisotropy` when the pass ran;
   `branching.no_branches` warn for empty output. Cohort metrics: `nBranches`,
   `meanBranchLength`, `anisotropy`.

   `anisotropy` is the per-image structure readout — a **length-weighted** mean of per-box
   coherence (ILEE's `by_length`), 0 = uniform, 1 = non-uniform. Real fibrous tissue sits around
   **0.1–0.4**, so a low number is not a defect. Weighting matters: an unweighted mean counts
   empty background boxes equally and drifts with how much blank field an image contains.

**Reading it back.** There is **no anisotropy plot in the app** — it is figure-shaped, so it lives
in a notebook. Three package accessors (`app/src/anisotropy.jl`) return tidy DataFrames:
`quiver_df` (the arrows), `branch_segments` (the network), `anisotropy_df` (the per-image scalar,
across images). Tracks come from `pop_df` — there is no separate accessor. Recipe, and the three
traps: `docs/NOTEBOOKS.md` → *Structure anisotropy*.
9. Auto-create the branch-type pops as ONE hierarchy (`_ensure_branch_type_pops!`, `branching.jl`):
   a parent pop named after the skeleton (`/SHG` — every branch, no filter of its own) holding one
   `branch-type == code` filter pop per code present (`ensure_filter_pop!`), with semantic names
   (`/SHG/endpoint-to-endpoint`, `…/endpoint-to-junction`, `…/junction-to-junction`,
   `…/isolated-cycle`) so pickers show meaningful populations, not integer codes. Re-runs are
   idempotent; a root-level branch-type pop an earlier run created flat is moved under the parent
   (removed from the root only when it is exactly the auto-created filter and has no children).

**Per-branch channel intensities (`intensityChannels`, *Measure channels*).** Channels picked by NAME
(resolved with `channel_indices` like `fibreChannels`); each becomes a `mean_intensity_{i}` column in
the branch sidecar's `X`/`var` (`i` = the image's channel index, the cell tables' convention, so the
channel-name resolver labels it) with `uns['intensity_measure'] = "mean"` — the old R `saveProps`,
kept inside the sidecar rather than routing the skeleton through `measureLabels` (BRANCHING_PLAN
Decisions 5 + 6). The mean is over each path's pixels on the **thin** centreline — the same reduction
as skan's `Skeleton.path_means`, golden-tested against it (`_path_channel_means`) — never over the
post-dilated display labels, which would average in the background beside a thin fibre. The channel
goes through the same reductions as the skeleton: Z-MIP when `flattenBranching`, `integrateTimeMode`
over T when `integrateTime` (a running reduction, one frame in RAM). The columns are gateable/plottable
like any branch measure: `/api/gating/channels?popType=branch` lists them, and the Analysis board's
*Cell properties* plot offers **Branches** as a pop type (`docs/POPULATION.md` → `branch`).

**Skeleton labels are NOT registered in `img.labels`.** They live in a dedicated
`img.branch_labels` field (parallel shape: `Dict{String,Vector{String}}`) with
`img_branch_labels_dir` / `img_branch_labels_path` accessors, so the generic labels picker
(measure / track / segment dropdowns) never lists branch label sets. This is deliberate: skeleton
paths are a different granularity from cell regions (see `docs/POPULATION.md` → *Branch pop type*).

**The `__branch` suffix is reserved** — `is_reserved_value_name(name)` rejects user-created
segmentations ending in `__branch` (same rule as `__tracks`).

## Future: tracking and gating

**Gating** (FlowJo-style)
- Hierarchical population gating on measured features
- Populations stored in `ccid.json` or as separate AnnData metadata

**Tracking** (timecourse)
- Link cell IDs across timepoints
- Store track IDs in AnnData `obs["track_id"]` and spatial coordinates per timepoint

See `docs/DATAMODEL.md` for AnnData conventions.

---

## Image / OME-ZARR access — the full rule

> Moved here from `CLAUDE.md` (2026-08-20), which keeps the short form. This is the rationale half:
> the drifted private napari reader stack, why the compressor is a decision not a default, and why
> stores are staged rather than written in place.


**The same rule as H5AD above, for image data. Never hand-roll opening an image or reading its
geometry — no bare `zarr.open` / `da.from_zarr` / `tifffile.imread` on image or label stores, and
no reading NGFF `.zattrs` or OME-XML yourself.** There is ONE set of readers in
`python/cecelia/utils/zarr_utils.py` (+ `ome_xml_utils.py`); use them everywhere — the pipeline
tasks, the legacy bridge, and any external consumer (e.g. coastal).

| Need | Use |
|---|---|
| Open an OME-ZARR (image **or** labels) as a level list | `zarr_utils.open_as_zarr(path, as_dask=…)` / `open_zarr(path, multiscales=N, as_dask=…)` |
| **Write** a store (image version, label set) | `with zarr_utils.staged_store(final_path) as staging:` — then `create_multiscales`/`open_multiscales_for_writing` on `staging`, never on `final_path` |
| **Compression** for any array you create | `compressor=zarr_utils.store_compressor(kind)` — `kind='image'` or `'labels'`. NEVER omit it, never build a `Blosc`/`Zstd` yourself |
| Resolve the series wrapper (bioformats2raw `0/` vs flat root) | `zarr_utils.series_base(path)` — structural (checks the `multiscales` attr, not the `.ome.zarr` suffix), read-only |
| NGFF axes / per-axis scale | `zarr_utils.read_axes(path)` / `read_scale(path)` — NGFF-first, OME-XML fallback |
| A store's axis order in a `DimUtils` | `dim_utils.calc_image_dimensions(level0.shape, axes=zarr_utils.read_axes(path))` — the store's NGFF axes decide; the OME-XML `DimensionOrder` need not describe a bioformats2raw TCZYX store, and its sizes can't tell T from Z when they tie. Ratchet: `test_dim_utils_store_axes.py` |
| OME-XML parse / pixel unit / frame interval | `ome_xml_utils.load_ome_xml(path)` / `read_pixel_unit(path)` / `read_scale_from_ome_xml(path, axes)` / `read_time_increment(path)` |

- **Do not** copy these readers into a new module or re-open a store you already opened. The napari
  bridge did exactly that — a full private zarr/OME reader stack (`_open_zarr_multiscale`,
  `_read_axes`, `_read_scale`, `_load_ome_xml`, …) that silently **drifted** from the shared ones —
  and it has been consolidated back. One implementation; the second is the bug (see the divergent
  re-implementation warning above).
- **Reads are read-only.** `zarr_data_to_list` only ever mutates a store on a WRITE-mode open —
  never on `mode='r'`.
- **One sanctioned exception — file *creation*.** Writing a *new* multiscales store is the
  producing task's job, via `zarr_utils.create_multiscales` (or the segmentation writer), not a
  hand-rolled `zarr.open(..., 'w')`.
- **The compressor is a decision, not a default.** `create_array` without `compressor=` silently
  takes whatever the zarr version defaults to, which is how three different codecs ended up on disk
  with no intent behind any of them. `store_compressor` holds the one choice per store kind — and the
  two kinds need *opposite* settings (byte shuffle wins on 16-bit intensity data, and loses on
  >99%-zero label planes), so pass the right `kind` rather than assuming one is better. Selectable in
  Settings → Storage defaults (`[zarr].imageCompressor`), reaching Python via the `CECELIA_IMAGE_COMPRESSOR`
  env var `run_py` sets. Enforced by `test_store_compressor_convention.py`. The measured numbers live
  on the constants; why images are NOT reduced to 8-bit is a recorded non-goal in `docs/FUTURE.md`.
- **Never write a store at its final path — stage it.** `staged_store` is the store-level twin of
  `write_atomic`: a writer that opens the final path destroys the previous store up front and then
  fills it over minutes, so a cancelled re-run leaves `ccid.json` pointing at a truncated store — and
  on a single-level store the missing frames read as **zeros, with no error**, which downstream
  measurement and tracking consume happily. Enforced by the `store staging convention` tests
  (`python/cecelia/tests/test_store_staging_convention.py`); rationale in `docs/SEGMENTATION.md` →
  *Stores are written staged, never in place*.

---

