# Region windows without blocks: plan

**Status:** P1 built (2026-12-01); P2, the check on RFtn9f, not yet run. Extends [`SPATIAL_REGIONS_PLAN.md`](SPATIAL_REGIONS_PLAN.md)
Phase 8b B1 (fixed windows, on main). The decisions below were built as written but are not locked:
they stand or fall on P2's kill criteria. Plan review run three times (2026-11-30); its findings are folded in.

## Goal

Region maps from a fixed-window graph come out as rectangles on the tile grid. On the T cell movies
(RFtn9f: 16 movies, field ~266 µm; the maintainer's current window graph has 40 µm windows → 20 µm
tiles, columns through Z; Phase 8b's worked example used 50 µm / 25 µm on the same field) a region boundary is
a staircase of 20 µm steps, about 14 tiles across the field. CytoMAP's region maps of lymph node look
smooth at cell scale. Make each cell's region follow the tissue, not the grid, and keep what the window
regions are for: a fixed physical sample size, comparable across images; empty and sparse places as
regions; the density feature; pooling over the movie as a place.

## Why the maps are blocky (checked against the code, 2026-11-30)

The windows already overlap. A window is a square of side S on a grid of step S/2 (`window_grid`:
`tile = S/2`); the window centred on tile k spans tiles [k − 0.5, k + 1.5), so each cell is counted in
2^d windows (`window_counts`). The blocks come from the **assignment**, not the counting:

1. `image_region_rows` sets `own = window_tiles(coords, grid)`: every cell points at the window
   centred on its tile.
2. `pool_region_rows` maps `own` to `inverse`; `cluster_run.py` then writes `X = Xc[inverse]` (the
   cell's composition is its window's) and `broadcast_clusters(..., inverse)` (the cell's region is its
   window's). The density column is `density[inverse]`.

So every cell in a tile gets the same composition, density and region. The region map is constant on
each S/2 square. Regions are clustered per window, which is right; copying the window's label to
every cell of the tile is what draws the grid.

**CytoMAP does the same thing.** Its raster scan puts circular (spherical in 3D) neighbourhoods of
radius r on a grid of step r/2 (Stoltzfus et al. 2020, *Cell Rep* 31:107523,
doi:10.1016/j.celrep.2020.107523; wiki *Define Neighborhoods*). After clustering, each cell takes the
region of the **nearest** neighbourhood centre (`CytoMAP/Analysis.m`, the "Raster Scanned
Neighborhoods" branch: `min(abs(AllCells.X - x'))` per axis). That is our `window_tiles`. Two things
make its maps look smooth anyway:

- **The step is small next to the field.** r = 30–50 µm in the paper gives 15–25 µm steps, on lymph
  node and tumour sections drawn with 500 µm scale bars: 20–60+ steps across. RFtn9f has 14.
- **The step is a quarter of the window, not half.** A circle of radius r is 2r across with a step of
  r/2. A square of the same area as our S = 40 µm window has r ≈ 22.6 µm, so CytoMAP's step would be
  ≈ 11 µm against our 20 µm.

CytoMAP's cell-centred neighbourhoods also take the nearest centre, which on every cell is the cell
itself. That is the per-cell graph we already have.

## Options

| | What changes | Touchpoints | Cost on 1e5–1e6 cell-frames | Verdict |
|---|---|---|---|---|
| **(a) Cell-centred windows** | Each cell's own radius neighbourhood | Per frame: a `radius` graph + "Each frame" pooling gives the composition today, but no density column (`cluster_run.py` adds it only on window graphs) and no edge correction, so ~3 to add. Over the movie: new | Per frame: one row per cell-frame to cluster (Leiden on up to 1e6 rows); this is the setup Phase 8b left because a track's region churned frame to frame. Over the movie, a graph pooled over frames links every cell-frame to ~F × its per-frame degree: 1e6 × 12 × 180 ≈ 2e9 edges, too big to store. Counting without a graph would move the neighbourhood out of the graph task (Decision 17) | Composition exists per frame, density does not. For a place over the movie, no |
| **(b) Smaller raster step** | `window_grid` takes a step < S/2; every function that assumes 2 windows per axis generalises | ~9: `window_grid`, `window_counts`, `window_coverage`, `window_metrics`, the graph `uns`, `cellNeighbours.json` (+ methods text), `spatial_graph_lines.jl` (B2 would draw a 5 µm mesh), the Julia grid reader, the window tests | Rows to cluster × (S/2 / step)^d: at 5 µm on RFtn9f, 196 → ~2,800 windows per frame. Over the movie that is ~45k rows for 16 movies (fine); per frame, ~8M (no). Still blocks, now 5 µm ones | Shrinks the blocks; costs clustering rows |
| **(c) Blend nearby windows per cell** | A cell's counts are interpolated between the 2^d window centres around it; its region is classified from that blend against the clustered windows | ~7 (Phase 1 below) | Clustering unchanged. Measured on a synthetic field (14 × 14 windows, 40 frames): interpolation 0.2–0.3 s and distance-weighted kNN classification 4.4 s per 1e6 cell-frames against 196 window rows (over the movie), 5.7 s against 7,840 rows (per frame). Extra memory: one float32 row per cell, ~40 MB per 1e6 | **Recommended** |
| (d) Exact cell-centred square window | The window recentred on each cell (counts by a summed-area table on a fine raster) | (c) plus a raster per image and frame | Small, but a second counting path beside `window_counts` | Not worth it: (c) is already a cell-centred window, with tapered weights |

Notes on (c):

- **It is close to a cell-centred window.** Per axis, a cell a fraction t of the way from window k's
  centre to window k+1's weighs the cells around it by a step function: 1 over the S/2 the two windows
  share, 1 − t over the S/2 on window k's side, t over the S/2 on the other side (extent 3S/2, total
  weight S, the same as one window). It is symmetric about the cell only at t = 0 and t = ½; averaged
  over positions and taken relative to the cell it is a smooth piecewise-quadratic bell (in tile units
  u: 1 − u²/2 for |u| ≤ 1, (2 − |u|)²/2 out to 2; checked numerically). At a window centre (t = 0) it equals that window exactly.
- **The region definition does not move.** The rows that are clustered are still the windows: same
  count, same density column, same UMAP, same comparability across images. Only the cell's copy
  changes. SPATIAL_WAVES P2 (agreement across tiles between lines) reads window rows, so it is
  unaffected.
- **Synthetic check** (a disc and an oblique band, 25 % label noise, movie-pooled, S = 40 µm): today
  every tile holds one label; with the blend (distance-weighted vote) 45 of 196 tiles hold two, the
  boundaries follow the disc and the band, and 95.0 % of cell-frames keep their tile's label (the rest are within a tile of a
  boundary). The prototype and its figure are local, not committed.

## Proposed decisions

### Decision 1: windows are still what is clustered

The region of a window, its composition and its density stay as built. The blend changes only what
each cell carries.

### Decision 2: a cell's composition is the blend of the windows around it

Per cell, take the coverage-corrected, per-frame **counts** (the same numbers the window rows hold,
before normalising) of the 2^d window centres around it, weighted multilinearly by the cell's position
between them (bilinear on columns through Z, trilinear when Z is a grid axis), then normalise. Counts,
not fractions, for the reason `neighbourhood_counts` gives: a near-empty window must not pull as hard
as a full one. Outside the outermost centres (the outer half of an edge tile) the weights clamp to the
edge window. Per frame (`pooling = "frame"`) a cell-frame blends its own frame's windows; over the movie
it blends the movie-averaged windows at its position, so its region changes smoothly as it moves.
Every window a cell blends with non-zero weight contains that cell (it is counted in the 2^d windows
around its tile, `window_counts`), so none is empty and all are clustered and labelled.

### Decision 3: a cell's region is a distance-weighted kNN vote among the clustered windows

The cell's feature row is the blended composition plus the blended density, scaled by the **same**
maximum the window rows were scaled by. Its region = the inverse-distance-weighted vote of its 15
nearest window rows in that space (sklearn `KNeighborsClassifier(weights="distance")`, the windows' own
labels; an exact match takes its row's label). One rule for Leiden and k-means: Leiden has no
centroids, and its clusters need not be convex. The weighting is load-bearing: with an unweighted
majority, a window near a Leiden border is 1 vote of 15 and can lose to its neighbours, so a cell at
its centre would not get its region. The guarantee holds only at t = 0; a real cell off-centre can
still lose the vote near a border (Decision 5 counts the windows this leaves without a cell). The
exact match also needs the blend to pass through the same normalise → scale → float32 steps as the
window rows.

### Decision 4: the density column becomes per cell

`spatial.comp.cells_per_window.<suffix>` keeps its name and meaning (cells per full window per frame,
edge-corrected) but is the blended value at the cell, not its tile's. The composition columns are
the blended fractions, so the heatmap, Lens query signatures (`LENS_QUERY_PLAN.md`) and
`effective_types` all read the cell's own window.

### Decision 5: the window's UMAP point sits on a cell that agrees with it

Today the point goes on the first cell of the window's tile (`broadcast_clusters`). With the blend
that cell may carry another region, and the cluster map would colour the window wrongly. The point
goes on the first cell of the tile whose region equals the window's; a window with no such cell has no
point (as a window with no cell has none today). The QC counts those windows.

### Decision 6: nearest window stays as an option

`clustRegions` gets **Cell region** (window graphs only): *Blended* (default) / *Nearest window*.
Nearest window is today's behaviour and what CytoMAP's code does, so a CytoMAP comparison can be
reproduced exactly. The methods text names which one ran.

## Phases

**P0: the guard.** A test in `test_cluster_regions_runner.py` that fails on today's code: an oblique
two-population boundary on a window graph; assert that some tile holds cells of two regions, and that
a cell exactly at a window centre has that window's region (Decision 3's exact match). Small.

**P1: build (c).** ~7 files:
- `spatial_utils.py`: `window_blend(coords, counts, grid, groups)` (the interpolation, ~30 lines);
  `image_region_blend` (one image's basis cells, beside `image_region_rows`, which is unchanged);
  `blended_cell_regions` (pools the images' blends, votes each cell's region through `window_features`
  + `vote_regions`, and calls the QC below per image); `broadcast_clusters` takes per-cell labels
  (Decision 5);
  `region_blend_qc(coords, frames, own_rows, blend_rows, blend_weights, window_labels, blended)`, the
  per-image QC metrics helper (as `window_metrics` / `graph_metrics` are for the graph), computed from
  the same clustered windows (a second run may not reproduce Leiden's labels: `backend="auto"` can
  pick the GPU), for **both** labellings, blended and nearest window: speckle and the tile-border share
  of neighbour label changes (P2's measures); plus `blendChangedFrac` (blended label ≠ tile's),
  `interiorFlipFrac` (see the kill criteria) and the number of windows left without a UMAP point
  (Decision 5). So P2 needs one run.
- `cluster_run.py`: on a window graph with *Blended*, `X` = blended composition, labels by the kNN
  vote, density per cell. It computes no QC itself (the file is past the ~200-line split rule,
  `docs/MAINTAINABILITY.md` → *File responsibility*): it stores `region_blend_qc`'s per-image result
  next to `graphMetrics`, as it does `window_metrics` today.
- `cluster.jl` / `graph.jl` / `qc.jl`: bank those numbers as the run's QC metrics, so P2 and later runs
  can read them (`region_qc.json` is overwritten by the next run): `_region_blend_metrics` (`graph.jl`)
  reads `blendQc` and `cluster.jl` passes it to `write_cluster_qc!(…; image_metrics)` (`qc.jl`).
- `cluster.json` + `cluster.jl`: the *Cell region* param, shown with frame/movie pooling (the graph-kind
  advisory in `graph.jl` says *Not used* on a cell graph), passed to Python; methods text.
- Tests: P0, `window_blend` (equals the window at centres; continuous across a tile border; clamps at
  the edge; per-frame groups don't mix), golden values for every `region_blend_qc` metric, the existing
  window runner tests.
- `SPATIAL_REGIONS_PLAN.md` Phase 8b B1: "cells take their tile's region" → points here.

Frontend: none; the viewer already colours each cell by its own label.

**P2: check on RFtn9f.** One *Blended* run of its window region run (same graph, pooling and seed as
the blocky one); the nearest-window numbers come from the same clustered windows, through the QC. Per
movie: `blendChangedFrac`, `interiorFlipFrac`, windows without a UMAP point; the share of label changes between same-frame neighbours (6
nearest) that cross a tile border (100 % for nearest window by construction; a boundary that ignores
the grid gives about the border's share of neighbour pairs); speckle = the share of cell-frames that
disagree with most of their 6 nearest same-frame neighbours, for both labellings. Look at the maps.

**Kill criteria.** Drop the blend as default if on RFtn9f either holds:
- `interiorFlipFrac` above 5 %: of the **interior** cell-frames (the windows the cell blends with non-zero
  weight all carry one label), the share whose blended label differs. Flips there mean the vote is
  overriding the window clustering away from any boundary, not drawing the boundary. (`blendChangedFrac` itself is no criterion: with regions 2–3
  tiles wide most cells sit near a boundary, so a large share is what success looks like.)
- speckle with *Blended* above *Nearest window* by more than 2 percentage points in more than half the
  movies (paired per movie; nearest window's speckle is near zero by construction, so a bare "higher"
  would be decided by noise).

Whether the window clustering itself is stable (across seeds or subsamples) is a separate question
this plan does not test; the blend inherits whatever the windows say.

**Later, outside this plan.** B3's region-map fill (`SPATIAL_REGIONS_PLAN.md` Phase 8b) must sample the
same classifier on a fine lattice, not paint per tile, or the blocks come back in the fill.

## Not building

- (a) over the movie and (d): see the options table.
- (b) as part of this plan. If the maintainer wants CytoMAP's step ratio for a parity comparison, it is
  a separate, larger change to the graph task.

## Open questions for the maintainer

1. Answered (2026-11-30): *Blended* is the default; *Nearest window* stays as an option.
2. RFtn9f: which pooling did the blocky run use (movie or frame)? The default is `frame`, and
   `SPATIAL_WAVES_PLAN.md` records the same question as unchecked. P2 reruns the same one.
