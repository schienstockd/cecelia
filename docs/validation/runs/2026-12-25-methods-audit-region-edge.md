# Methods audit · `spatialAnalysis.regionEdge` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `e81dfe45c` (origin/main); the hashes below are of the PR that adds this entry.
**Verdict:** the distance itself is right: in µm, in 3D where the image is, one outline per frame, and within one
to two grid steps of the planted value. The drift is about what counts as an edge. The Methods sentence said
"the image border was not counted as an edge". That holds only where the outline comes within about 20 µm of the
border, so sparse cells (#3432) and the padding of a drift-corrected movie (#3433) do give a false edge there.
*Fill holes* doesn't fill a tear that runs through a stack (#3434), and reusing a name on a second segmentation
pairs the first one's distances with the new outline (#3435). All four are filed and not fixed here, as a fix
changes results (Decision 6). No distance changes in this PR. Behaviour below Methods resolution is in
[`docs/SPATIAL.md`](../../SPATIAL.md) → *Distance to region edge*.

**Re-read after #3433, #3434 and #3435 were fixed** (the text versioned at 0.2.16; the hashes are of that code): the
border is that of each frame without its drift padding, holes in a stack are filled plane by plane, and each
segmentation keeps its own outline. Rows 4, 7, 17 and 26 describe older runs. One limit is new in the text: the
*Edit image* steps it names drop the record of the padding, so an image made by them still counts it. So do
the empty corners or strips a rigid or per-plane correction leaves inside a frame's box.

**Update (#3432):** gaps that sparse cells leave at the border by chance are now closed, so they rarely leave a
false edge there. The sentence says so for runs from 0.2.16 and keeps the old wording for
older ones. Rows 4 and 23 and H1 describe the code as audited. The changed inputs were re-read against the text and
hashed again.

An audit has no command, data or numbers section: the planted checks it ran are named in the tables, and the ones
worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `RegionEdgeParams` counts under `RegionEdge`, the
definition before it. The proximity steps read this step's output and are a later audit.

```methods-audit
task: spatialAnalysis.regionEdge
3116fa96fe83  app/src/tasks/spatialAnalysis/regionEdge.json#methodsText
10fa4c2596f0  app/src/tasks/spatialAnalysis/regionEdge.json#purpose
73065d031f44  app/src/tasks/spatialAnalysis/regionEdge.json#useWhen
a75f13a63cb1  app/src/tasks/spatialAnalysis/regionEdge.json#notWhen
4f53cda18c2b  app/src/tasks/spatialAnalysis/regionEdge.json#citations
92d7043b33cc  app/src/tasks/spatialAnalysis/regionEdge.json#requires
ef44d2234bc1  app/src/tasks/spatialAnalysis/regionEdge.json#params.label
f0d5ff2912b6  app/src/tasks/spatialAnalysis/regionEdge.json#params.default
bdb3e043e687  app/src/tasks/spatialAnalysis/regionEdge.json#params.options
86fc432822b5  app/src/tasks/spatialAnalysis/regionEdge.json#params.tip
b2ef2c8786c7  app/src/tasks/spatialAnalysis/regionEdge.json#params.min
b4935906d522  app/src/tasks/spatialAnalysis/regionEdge.json#params.max
d872e157384c  app/src/tasks/spatialAnalysis/regionEdge.jl:RegionEdge
ebeb40a283d1  app/src/tasks/spatialAnalysis/regionEdge.jl:parse_region_edge_params
51d6689a4c63  app/src/tasks/spatialAnalysis/regionEdge.jl:_fill_holes_choice
efd89517c4a7  app/src/tasks/spatialAnalysis/regionEdge.jl:region_edge_fill_holes
fad2d9ee727e  app/src/region_edge_lines.jl:region_edge_col
6d9fd5a12a68  app/src/region_edge_lines.jl:REGION_EDGE_COL_RE
8550d67344e6  app/src/tasks/spatialAnalysis/regionEdge.jl:region_edge_stale_cols
ea41f97f9027  app/src/tasks/spatialAnalysis/regionEdge.jl:REGION_EDGE_SCATTERED_FRAC
0f3445cf8d5f  app/src/tasks/spatialAnalysis/regionEdge.jl:region_edge_qc_findings
0cfc203b2056  app/src/tasks/spatialAnalysis/regionEdge.jl:region_edge_inputs
33d005baf716  app/src/tasks/spatialAnalysis/regionEdge.jl:preview_params
2f39ab1f11f8  app/src/tasks/spatialAnalysis/regionEdge.jl:_run_task
74a5ce004f78  app/src/tasks/spatialAnalysis/region_edge_axis.jl:signed_edge_distance
0bbf9f171e1e  app/src/tasks/spatialAnalysis/region_edge_run.py:_frame_extent
6b4296cafda7  app/src/tasks/spatialAnalysis/region_edge_run.py:_lines_for_frame
4bfa071bc0ec  app/src/tasks/spatialAnalysis/region_edge_run.py:_shape_file
8da39934a964  app/src/tasks/spatialAnalysis/region_edge_run.py:run
040f6252f356  python/cecelia/utils/region_edge_utils.py:GRID_PER_RADIUS
ee56cec7da3c  python/cecelia/utils/region_edge_utils.py:MIN_STEP_UM
fb259ab6dec9  python/cecelia/utils/region_edge_utils.py:grid_step
d4e52ed0429c  python/cecelia/utils/region_edge_utils.py:_grid_index
b2c1394b1a3b  python/cecelia/utils/region_edge_utils.py:grid_shape
f509113a1c9e  python/cecelia/utils/region_edge_utils.py:FRAME_SNAP_UM
ac7beb991ebf  python/cecelia/utils/region_edge_utils.py:_snap_to_frame
8ef4feb825dd  python/cecelia/utils/region_edge_utils.py:SPACING_CELLS
cdc27bcc57a1  python/cecelia/utils/region_edge_utils.py:SPACING_CELLS_WIDEST
ed551cb942af  python/cecelia/utils/region_edge_utils.py:GAP_MAX_EXPECTED
412b6878e6d7  python/cecelia/utils/region_edge_utils.py:LAYER_MIN_EXPECTED
eda75ebabfd4  python/cecelia/utils/region_edge_utils.py:MAX_SHARE
ee18b7b3e73d  python/cecelia/utils/region_edge_utils.py:_count
9361157ebddd  python/cecelia/utils/region_edge_utils.py:_share
8a2850b098ff  python/cecelia/utils/region_edge_utils.py:_other_layers
df4c755034d5  python/cecelia/utils/region_edge_utils.py:_spacing
59aceedd4a3d  python/cecelia/utils/region_edge_utils.py:_chance_gaps
4eef9f51d45e  python/cecelia/utils/region_edge_utils.py:_smooth
e5f441cef735  python/cecelia/utils/region_edge_utils.py:_local_density
f3d615f45219  python/cecelia/utils/region_edge_utils.py:_close
7833d020ce9e  python/cecelia/utils/region_edge_utils.py:_outline
34edc551f211  python/cecelia/utils/region_edge_utils.py:region_shape
58e6204e943f  python/cecelia/utils/region_edge_utils.py:_dilate
a87d7c4da82e  python/cecelia/utils/region_edge_utils.py:_erode
be8870dc5415  python/cecelia/utils/region_edge_utils.py:region_mask
5acd9cdcd237  python/cecelia/utils/region_edge_utils.py:SMALL_PIECE_CELLS
953a4068b170  python/cecelia/utils/region_edge_utils.py:frac_in_small_pieces
4bab4262b621  python/cecelia/utils/region_edge_utils.py:n_pieces
6d6ce01b90c1  python/cecelia/utils/region_edge_utils.py:edge_fields
612dc4f5cee7  python/cecelia/utils/region_edge_utils.py:sample_grid
e0ea2b04157c  python/cecelia/utils/region_edge_utils.py:edge_distances
177feca70ba6  python/cecelia/utils/region_edge_utils.py:edge_contours
88508189f44b  app/src/tasks/spatialAnalysis/cellNeighbours.jl:_is_all_cells
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
5f10d0122b1e  python/cecelia/utils/label_props_utils.py:scale_centroids
93389c300130  python/cecelia/utils/label_props_utils.py:physical_size_for_axis
0d9c02dc136a  preview/preview_worker.py:_preview_region_edge
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `reu` = `python/cecelia/utils/region_edge_utils.py`,
`jl` = `app/src/tasks/spatialAnalysis/regionEdge.jl`, `run` = `region_edge_run.py` beside it. New tests are in
`test_region_edge_definition.py` unless said otherwise.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | Text: "Each cell's distance to the edge of a region" | `reu:edge_fields`, `reu:sample_grid`; every cell of the region's segmentation | match | `test_square_of_cells_reads_distance_to_its_side`, `test_outside_cell_reads_distance_to_the_region` |
| 2 | "outlined from {regionPops} cells" | `run:run` passes only those cells' centroids to `reu:region_mask` | match | as row 1; the text now says centroids |
| 3 | "(closing radius {closeRadius})" | `reu:region_mask` | match | **new:** `test_inside_is_where_no_empty_circle_of_the_radius_reaches` (brute force) |
| 4 | "the image border was not counted as an edge" | `reu:edge_fields` pads the border as region, but `reu:_snap_to_frame` joins the outline to it only within 20 µm | **drift** | text corrected; filed #3432, #3433. **new:** `test_the_border_is_the_canvas_so_drift_padding_is_an_edge`; `test_region_edge_frame_snap.py` |
| 5 | `purpose`: "and whether it is inside" | `jl:region_edge_inputs`: no `inside` column for a whole segmentation, where every cell is inside | match | `region_edge.jl` |
| 6 | Radius tip: "Gaps between cells up to about twice this count as inside" | true for two solid blocks; two lone cells 1.6 radii apart stay apart | **drift** | tip corrected; **new:** `test_two_blocks_join_below_twice_the_radius_two_cells_do_not` |
| 7 | Holes tip: "Auto: filled for the tissue (tears), kept for a region" | `jl:region_edge_fill_holes`; `reu:region_mask` fills only a hole closed on every side in 3D | match in 2D, **drift** in a stack | tip corrected; filed #3434. **new:** `test_a_tear_through_a_stack_stays_open_a_cavity_is_filled` |
| 8 | "Closing radius (µm)" | `scale_centroids`, each axis by its own pixel size | match | `test_3d_ball`; `region_edge.jl` |
| 9 | Region tip: "the all-cells root = the tissue"; `useWhen` 1 | `_is_all_cells` | match | `region_edge.jl` |
| 10 | Name tip; `useWhen` 2; `notWhen` | `jl:region_edge_col`, `img_region_edge_path`; *Cell contacts* and *Proximity profile* do what they are named for | match | — |
| 11 | Defaults: tissue, 75 µm, auto | the same in the spec, `RegionEdgeParams` and `jl:parse_region_edge_params` | match | `region_edge.jl` |
| 12 | No citations | closing, hole filling and distance transform are SciPy's | match | none claimed |
| 13 | QC, no edge: "The region fills the whole image" | `jl:region_edge_qc_findings`: every cell without a distance | match | `test_no_visible_boundary_is_nan` |
| 14 | QC, scattered: "Most of its cells sit in small pieces" | `run:run` takes the worst frame; a piece under 10 cells is small, so a region of 9 always is | **drift** | text corrected; **new:** `test_a_region_of_few_cells_reads_as_scattered` |
| 15 | `reu` docstring: accuracy is about half a grid step | the outline sits one to two steps outside the outer centroids | **drift** (comment) | corrected; **new:** `test_the_outline_sits_one_to_two_steps_outside_the_outer_cells` |
| 16 | Log and docstring, unreadable image file: "every edge counts" | `run:_frame_extent` extends the far sides only; the near ones start at 0 | **drift** (log, comment) | corrected |
| 17 | `jl:region_edge_stale_cols`: "one name is one run" | drops columns on one segmentation only | **drift** (comment) | corrected; filed #3435 |
| 18 | Preview shows the shape the run measures from | `_preview_region_edge` calls the same `reu:region_mask` | match | `test_preview_region_edge.py` |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 19 | One outline per frame | `run:run` | unstated → text | **new:** `test_each_frame_has_its_own_outline` |
| 20 | 3D in a stack | `reu:region_mask` | unstated → text | `test_3d_ball`; **new:** `test_the_top_of_deep_tissue_is_an_edge_the_first_and_last_plane_are_not` |
| 21 | Holes are filled for a whole segmentation, kept for a population | `jl:region_edge_fill_holes` | unstated → text | `region_edge.jl`; `test_tear_is_filled_unless_asked_not_to` |
| 22 | The distance is taken from either side | `reu:edge_distances` | unstated → text | `test_sign_is_negative_inside_positive_outside` |
| 23 | Above a 300 µm radius the outline joins the border within one grid step, up to 67 µm | `reu:_snap_to_frame` | unstated → text | `test_coarse_grid_snaps_one_step_only`; **new:** `result_review_region_edge_text.jl` |

Which sentence each setting prints is pinned by *Methods report — distance to a region edge states the outline,
holes and border* in `app/test/suite/methods_report.jl`.

### Stated elsewhere (Decision 7) — all in `SPATIAL.md` → *Distance to region edge*

| # | Behaviour | Code |
|---|---|---|
| 24 | The outline sits one to two grid steps outside the outer cells (5 to 10 µm at the default) | `reu:region_mask`, `reu:grid_step`; row 15's test |
| 25 | Next to the border the distance is an upper limit | `reu:edge_fields` |
| 26 | A tear that reaches the border stays open | `reu:region_mask`; **new:** `test_a_tear_reaching_the_image_border_stays_open` |
| 27 | A frame without region cells, or filled by them, gives no distance, and no warning unless all do | `reu:edge_fields`, `jl:region_edge_qc_findings` |
| 28 | A stack with no Z spacing runs at 1 µm per plane; one plane is measured in 2D | `img_physical_sizes`; `run:run` |
| 29 | Piece numbers restart in every frame | `reu:edge_fields` |

**Counts.** C1, 18 claims: 11 match, 7 drift (rows 4, 6, 7, 14–17), one of them in the Methods sentence. Unstated
→ text: 5. Stated elsewhere: 6. Filed: 4. New tests: 9 in Python, each watched failing on changed code, and
2 Julia testsets.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Sparse cells leave a false edge at the image border | audit | **held** — cells placed at random over a whole image: a false edge in 0 of 20 layouts at 10 µm spacing, 13 at 20 µm, 20 at 30 µm; row 4, #3432 |
| H2 | Drift padding counts as an edge | audit | **held** — planted store with its valid box; row 4, #3433 |
| H3 | A tear through a stack is not filled | audit | **held** — row 7, #3434 |
| H4 | "Twice the radius" fails for lone cells | audit | **held** — row 6 |
| H5 | The accuracy note understates the offset | audit | **held** — row 15 |
| H6 | The scattered warning fires on one frame, and always for a region under 10 cells | audit | **held** — row 14 |
| H7 | Without the image file, not every border counts as an edge | audit | **held** — read from the code; row 16 |
| H8 | A name reused on a second segmentation mixes two outlines | audit | **held** — run on a copy of the KDIeEm test movie: a band's area fell 17-fold under unchanged counts; row 17, #3435 |
| H9 | Frames are pooled into one outline | audit | **dropped** — row 19 |
| H10 | Z is measured in planes, not µm | audit | **dropped** — `scale_centroids`; row 8 |
| H11 | The drawn line and the measured edge differ | audit | **dropped** — both come from one mask, `reu:edge_contours`; `test_contour_follows_the_square` |
| H12 | The preview outlines another shape than the run | audit | **dropped** — row 18 |
| H13 | The audit's new sentence said 20 µm at every radius; the drafted text put row 23 in `SPATIAL.md` only | commit result review (`result-d0d84b4d`) | **held; the audit's own error** — corrected |
| H14 | A run that holds *Fill holes* as a bool printed no holes clause | commit result review (`result-50c2d81d`) | **held; the audit's own error** — corrected |
| H15 | Copies of corrected claims: the `regionEdge` row of `SPATIAL_WAVES_PLAN.md`, the `jl:region_edge_fill_holes` docstring | commit fanout review (`fanout-a6cc0ace`, `fanout-1bdaa9b6`) | **held; missed by the audit** — corrected |
| H16 | *Proximity profile* density over the whole image counts drift padding as area | commit fanout review (`fanout-980ea374`) | **held** — read from the code; another step, filed #3436 |
