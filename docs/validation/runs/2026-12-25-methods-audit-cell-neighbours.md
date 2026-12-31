# Methods audit · `spatialAnalysis.cellNeighbours` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `9ddd00eaa` (origin/main), with squidpy 1.8.4 installed; the hashes below are of the PR that
adds this entry.
**Verdict:** the three graph methods do what the text says, in µm and in 3D where the image is, and match their
definitions. The text had one drift: it called fixed windows a neighbour graph, and they link no cells. It also
left out what matters most on a movie: links stay within a frame, and a frame with few cells gets none at all.
For k nearest neighbours that is every frame of k cells or fewer (6 at the default), which is a defect, filed
as #3388 and not fixed here (Decision 6). The QC advice for a graph without links recommended Delaunay, which
can't help. No graph changes in this PR. Behaviour below Methods resolution is in
[`docs/SPATIAL.md`](../../SPATIAL.md) → *Neighbour graph*.

**Re-read after #3388 was fixed** (the text versioned at 0.2.16; the hashes are of that code): a frame with few cells
links the cells it has, and so does a still image or a pooled graph. Rows 18, 24 and 27 and H11 describe older runs;
the tests they name were replaced by the ones in `TestSmallAndDegenerateFrames`.

An audit runs nothing on real data, so there is no command, data or numbers section: the planted checks it ran
are named in the tables, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. The triangulation and the neighbour searches run in
squidpy, so its pin stands for `spatial_neighbors` and its builders. `CellNeighboursParams` counts under
`CellNeighbours`, the definition before it.

```methods-audit
task: spatialAnalysis.cellNeighbours
43ab32aedb46  app/src/tasks/spatialAnalysis/cellNeighbours.json#methodsText
be68ae7630a1  app/src/tasks/spatialAnalysis/cellNeighbours.json#purpose
ec773731d3f3  app/src/tasks/spatialAnalysis/cellNeighbours.json#useWhen
4f53cda18c2b  app/src/tasks/spatialAnalysis/cellNeighbours.json#notWhen
903c3ac8c04b  app/src/tasks/spatialAnalysis/cellNeighbours.json#citations
92d7043b33cc  app/src/tasks/spatialAnalysis/cellNeighbours.json#requires
7a5913fcba25  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.label
0b9116e75408  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.default
87a203262782  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.options
c3eab8eefc06  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.tip
4a4c62e5eb54  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.showIf
f4367037e944  app/src/tasks/spatialAnalysis/cellNeighbours.json#params.min
39dfd618b677  app/src/tasks/spatialAnalysis/cellNeighbours.jl:CellNeighbours
92f885ea02ea  app/src/tasks/spatialAnalysis/cellNeighbours.jl:parse_cell_neighbours_params
88508189f44b  app/src/tasks/spatialAnalysis/cellNeighbours.jl:_is_all_cells
df882794a410  app/src/tasks/spatialAnalysis/cellNeighbours.jl:_graph_segments
7916d0fa5432  app/src/tasks/spatialAnalysis/cellNeighbours.jl:_run_task
2d68d2c7def3  app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl:SPARSE_GRAPH_MEAN_DEGREE
cd2426992dbe  app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl:_neighbours_qc_findings
db2dce848a95  app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl:_edge_count_version
231fbeec1163  app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl:_window_graph_qc_findings
791e5ef02957  app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl:_write_window_graph_qc!
f3d28c1cdda3  app/src/tasks/spatialAnalysis/cell_neighbours_run.py:run
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
41d1548b7fa8  python/cecelia/utils/spatial_utils.py:_delaunay_links
1f565bb6be03  python/cecelia/utils/spatial_utils.py:build_spatial_graph
3ae4112280fc  python/cecelia/utils/spatial_utils.py:undirected_edges
e40c5c8611cd  python/cecelia/utils/spatial_utils.py:graph_metrics
09dd58e27608  python/cecelia/utils/spatial_utils.py:graph_edge_version
a2c0824168d7  python/cecelia/utils/spatial_utils.py:build_block_diagonal_graph
ee86ac01f4b8  python/cecelia/utils/spatial_utils.py:build_pooled_image_graph
6af30f055962  python/cecelia/utils/spatial_utils.py:window_grid
040d507398c8  python/cecelia/utils/spatial_utils.py:window_tiles
de92d042846f  python/cecelia/utils/spatial_utils.py:window_metrics
5924b1c22178  python/cecelia/utils/spatial_utils.py:save_graph
5f10d0122b1e  python/cecelia/utils/label_props_utils.py:scale_centroids
93389c300130  python/cecelia/utils/label_props_utils.py:physical_size_for_axis
fccfffa33fb4  pixi.toml#pypi-dependencies.squidpy
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `su` = `python/cecelia/utils/spatial_utils.py`,
`qc` = `app/src/tasks/spatialAnalysis/neighbour_graph_qc.jl`, `jl` = `cellNeighbours.jl` beside it, `sq` = the
`squidpy.gr.neighbors` module. New tests are in `test_neighbour_graph_definition.py` unless said otherwise.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | Text: a neighbour graph "of {pops} cells" | `jl:_graph_segments`: only the picked cells are nodes, each once | match | probed on the KDIeEm fixture: "all" plus a gated population gives every cell, once |
| 2 | Delaunay, "with edges longer than {neighbourRadius} removed" | `su:build_spatial_graph` over `sq:DelaunayBuilder`; a link of exactly the radius stays | match | **new:** `test_delaunay_links_no_longer_than_the_radius` (empty circumcircle, 2D and 3D) |
| 3 | Radius: "from cells within {neighbourRadius}" | `sq:RadiusBuilder`, limit included | match | **new:** `test_radius_links_every_pair_within_it_the_limit_included` |
| 4 | kNN: "from each cell's {nNeighbours} nearest neighbours" | `sq:KNNBuilder`; one-way, no distance limit | match where the frame has more than k cells, else row 18; read "1 nearest neighbours" at k = 1, reworded | **new:** `test_knn_links_each_cell_to_its_own_k_nearest_however_far` |
| 5 | Windows: "A neighbour graph … was built in {windowSize} windows" | `su:build_pooled_image_graph` stores an empty link matrix and a grid | **drift** | text rewritten; `methods_report.jl` (new testset) |
| 6 | "Radius (µm)", "Window size (µm)" | `su:scale_centroids`, each axis by its own pixel size | match | `test_prune_radius_is_in_microns`, `test_cells_sit_on_micron_tiles` |
| 7 | Window tip: "Side of each square window; windows overlap by half" | `su:window_grid`: step S/2; cubes once cells span two windows in Z | match on overlap, **drift** on "square" | two tips corrected; `test_window_grid_depth.py` |
| 8 | Radius tip: "also prunes Delaunay edges"; option "Delaunay (radius-pruned)" | as row 2 | match | row 2's test |
| 9 | Per timepoint: "Link cells only within the same frame; off = pool all frames" | `su:build_block_diagonal_graph`, `su:build_pooled_image_graph` | match; the tip now says a cell can then link to itself | `test_default_graph_has_no_cross_frame_edges`, `test_pooling_is_opt_in_and_does_cross_frames` |
| 10 | `useWhen`: "Before Interaction matrix or Cluster regions: both need this graph" | *Spatial pattern* reads it too; *Interaction matrix* refuses a window graph (`cell_neighbour_stats_run.py`) | **drift** for windows | two lines corrected |
| 11 | `purpose`; `useWhen` on live imaging | as rows 2–4, 9 | match | — |
| 12 | Defaults: Delaunay, 30 µm, k = 6, 50 µm, per timepoint on | the same in the spec, `CellNeighboursParams` and `cell_neighbours_run.py` | match | `spatial_neighbours.jl` (window size) |
| 13 | QC, no links: "Increase the radius or use a kNN / Delaunay graph" | Delaunay links are cut at the same radius, and a cell's nearest neighbour is always one of them | **drift** | text corrected, *Interaction matrix*'s copy too (`neighbourStats.jl`); **new:** `test_same_isolated_cells`, and `spatial_neighbours.jl` |
| 14 | QC, sparse graph: "or use a kNN graph" | also fires on a kNN graph of low k | **drift** | now says to raise k |
| 15 | Header, runner and `su` docstrings: the file holds link distances; every cell lies in two windows per axis | per timepoint (the default) stores no distances; one window in the grid's outer half tile (`su:window_counts`) | **drift** (comments) | corrected, with the copies in `su:window_counts` and `ARCHITECTURE.md`; nothing reads the distances |
| 16 | Citations: Squidpy for the graphs, CytoMAP for windows | squidpy 1.8.4 runs all three; `su:window_grid` | match | both DOIs checked against Crossref |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 17 | On a movie, links stay within a frame; with *Per timepoint* off a cell can neighbour itself in another frame | `su:build_pooled_image_graph` | unstated → text | row 9's tests |
| 18 | Frames with few cells get no links: under 3, under 4 for Delaunay in a stack, k or fewer for kNN | `su:build_block_diagonal_graph`: a size check, and `except Exception` around the method | unstated → text; **filed #3388** | **new:** `test_a_frame_under_three_cells_has_no_links`, `test_three_cells_link_except_delaunay_in_a_stack`, `test_a_knn_frame_of_k_cells_has_no_links_and_of_k_plus_one_has_all` |
| 19 | Distances are between centroids | `su:build_pooled_image_graph` | unstated → text | rows 2–4 |
| 20 | Windows step by half their side, and run through the full depth or are cubes | `su:window_grid` | unstated → text | `test_window_grid_depth.py`, `test_grid_covers_the_cells_and_drops_a_shallow_z` |

Which sentence each setting prints is pinned by *Methods report — the neighbour graph states what each method and
frame setting ran* in `app/test/suite/methods_report.jl`.

### Stated elsewhere (Decision 7) — all in `SPATIAL.md` → *Neighbour graph*

| # | Behaviour | Code |
|---|---|---|
| 21 | A stack with no Z spacing runs at 1 µm per plane; the import QC note is the only sign | `img_physical_sizes`; `requires.scale` is X and Y |
| 22 | A picked whole segmentation the image lacks is left out without a message | `jl:_graph_segments` |
| 23 | kNN links are one-way: regions read a cell's own k, contacts and QC count a pair once | `su:undirected_edges`, `su:neighbourhood_counts`; `test_spatial_knn_edges.py` |
| 24 | A stack frame with all cells in one Z-plane, or a 2D one with all on a line, has no Delaunay links (#3388) | `su:build_block_diagonal_graph`; **new:** `test_a_stack_frame_with_all_cells_in_one_plane_has_no_delaunay_links` |
| 25 | Of two cells at one position, Delaunay leaves one without links | `scipy.spatial.Delaunay`; **new:** `test_two_cells_at_one_position_link_by_radius_but_not_by_delaunay` |
| 26 | All frames are pooled if one picked segmentation has no frame numbers | `su:build_pooled_image_graph` |
| 27 | Too few cells on a still image, or with frames pooled, stop the run | `su:build_spatial_graph` has no guard |

**Counts.** C1, 16 claims: 10 match, 6 drift (rows 5, 7, 10, 13, 14, 15), one of them in the Methods sentence.
Unstated → text: 4. Stated elsewhere: 7. Filed: 1 (#3388). New tests: 9 in Python and 1 Julia testset, plus
assertions in another; the Python ones were each watched failing on changed code, bar row 25's, which pins the library.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Fixed windows are not a neighbour graph | audit | **held** — row 5 |
| H2 | Windows aren't always squares | audit | **held** — row 7 |
| H3 | `useWhen` promises *Interaction matrix* a graph it refuses | audit | **held** — row 10 |
| H4 | Delaunay can't rescue an edgeless radius graph | audit | **held** — test; row 13 |
| H5 | "Use a kNN graph" is shown on a kNN graph | audit | **held** — row 14 |
| H6 | The file has no link distances by default | audit | **held** — row 15 |
| H7 | "Exactly two windows per axis" fails at the grid's edge | audit | **held** — row 15 |
| H8 | squidpy's radius mode also applies its default k of 6 | audit | **dropped** — `RadiusBuilder` never sees it; row 3's test |
| H9 | `{nNeighbours}` prints its label's bracket, "6 neighbours nearest neighbours" | audit | **dropped** — only known units are added |
| H10 | "All" of a segmentation plus one of its populations narrows the graph to the population | audit | **dropped** — probed; row 1 |
| H11 | A kNN frame of k cells or fewer gets no links | audit | **held** — planted check + test; row 18, #3388. Unstated behaviour, not a drift call |
| H12 | A missing Z spacing passes with no sign | audit | **dropped** — the image carries `metadata.z_spacing_unknown`; row 21 |
| H13 | Copies of corrected claims: *Interaction matrix*'s QC advice, the `window_counts` docstring, the `/obsp` row of `ARCHITECTURE.md` (rows 13, 15) | commit fanout review (`fanout-d3503fa4`, `fanout-ffd72f28`, `fanout-4e88948f`, `fanout-dec25eca`) | **held; missed by the audit** — corrected |
