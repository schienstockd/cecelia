# Methods audit · `clustRegions.cluster` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (region clustering).
**Code:** read at `e81dfe45c` (origin/main); hashes and line numbers below are of the PR that adds this entry.
**Verdict:** the old Methods sentence had three small drifts (it said "per frame" of a still image, called a window's
contents neighbours, and left the cell number out of the window vote). It left out what the shares are of, other
cells, cells without neighbours, that each distinct neighbourhood counts once, the graph and the UMAP. It is rewritten
from the code. The citations named CytoMAP for a neighbourhood that is CODEX's. One defect is filed, not fixed: cells
without any neighbour land in the region of the most mixed neighbourhoods (#3431). No region changes in this
PR. Behaviour below Methods resolution is in [`docs/CLUSTERING.md`](../../CLUSTERING.md) → *Cluster regions*.

**Re-read after #3431 was fixed** (the text versioned at 0.2.16; the hashes are of that code): a cell or track without
counted neighbours now gets no region, and the text says so for new runs. Rows 25 and 31 describe older runs.
Everything else in the changed functions reads as audited.

The graph is `spatialAnalysis.cellNeighbours`' ([entry](2026-12-25-methods-audit-cell-neighbours.md)) and the Leiden engine is
shared with `clustPops.cluster` ([entry](2026-12-24-methods-audit-clust-pops.md)). Their claims are re-checked here only
where this step uses them differently. The planted checks this audit ran are named in the tables; the ones worth
keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `ClustRegionsParams` counts under `ClustRegions`, the
definition before it. k-means and the window vote run in scikit-learn (1.9.1 read), which `pixi.toml` doesn't list, so
it has no hash.

```methods-audit
task: clustRegions.cluster
8b35a3622549  app/src/tasks/clustRegions/cluster.json#methodsText
b9c9d4e7e021  app/src/tasks/clustRegions/cluster.json#purpose
0bfa6b455e09  app/src/tasks/clustRegions/cluster.json#useWhen
2f7399598267  app/src/tasks/clustRegions/cluster.json#notWhen
5b581a1094f6  app/src/tasks/clustRegions/cluster.json#citations
bc9378a8da60  app/src/tasks/clustRegions/cluster.json#params.label
28f9996bdb84  app/src/tasks/clustRegions/cluster.json#params.default
fca482ade4b3  app/src/tasks/clustRegions/cluster.json#params.options
0981de1a2c77  app/src/tasks/clustRegions/cluster.json#params.tip
cb6acb948c0d  app/src/tasks/clustRegions/cluster.json#params.showIf
251ab36ab871  app/src/tasks/clustRegions/cluster.json#params.min
2c19b5a2a041  app/src/tasks/clustRegions/cluster.json#params.max
771caa871c77  app/src/tasks/clustRegions/cluster.jl:ClustRegions
b99cb613ca8a  app/src/tasks/clustRegions/cluster.jl:parse_clust_regions_params
51154e27619d  app/src/tasks/clustRegions/cluster.jl:_region_owned_cols
fe3b7045412b  app/src/tasks/clustRegions/cluster.jl:_run_task
903dc961bba3  app/src/tasks/clustRegions/graph.jl:region_pooling_problem
80b38b874a3e  app/src/tasks/clustRegions/cluster_run.py:MAX_REGIONS
245760fd9404  app/src/tasks/clustRegions/cluster_run.py:run
3dbc93fc72f8  app/src/spatial.jl:_basis_segments
0ecfe21feadd  python/cecelia/utils/spatial_utils.py:pop_codes_for
7bb69e850727  python/cecelia/utils/spatial_utils.py:neighbourhood_counts
6fb5aa83cb06  python/cecelia/utils/spatial_utils.py:normalise_counts
d60a4651c79b  python/cecelia/utils/spatial_utils.py:effective_types
0f62f5d1896e  python/cecelia/utils/spatial_utils.py:sum_rows_by_group
5c265dedd9ad  python/cecelia/utils/spatial_utils.py:node_track_ids
beb3678bd3a8  python/cecelia/utils/spatial_utils.py:image_region_rows
3c7324fd44f1  python/cecelia/utils/spatial_utils.py:_pool_remap
39dea8454663  python/cecelia/utils/spatial_utils.py:pool_region_rows
6af30f055962  python/cecelia/utils/spatial_utils.py:window_grid
040d507398c8  python/cecelia/utils/spatial_utils.py:window_tiles
023809011ea1  python/cecelia/utils/spatial_utils.py:window_counts
68ff7ff0d9c1  python/cecelia/utils/spatial_utils.py:window_coverage
8d4dde0b0d16  python/cecelia/utils/spatial_utils.py:window_blend
74636e6591bf  python/cecelia/utils/spatial_utils.py:image_region_blend
cf54cd2ea1ff  python/cecelia/utils/spatial_utils.py:window_features
f4549a84762f  python/cecelia/utils/spatial_utils.py:window_density_scale
3e3045e54bbb  python/cecelia/utils/spatial_utils.py:BLEND_VOTE_K
29a5ca4b28b3  python/cecelia/utils/spatial_utils.py:vote_regions
42ad49e3cb0d  python/cecelia/utils/spatial_utils.py:blended_cell_regions
aa28244bccb9  python/cecelia/utils/spatial_utils.py:cluster_composition
c962cf716a98  python/cecelia/utils/spatial_utils.py:broadcast_clusters
9756d6e0073d  app/src/gating/popmanager/mixed_resolution.jl:resolve_pop_type
eadfccaea7ce  app/src/gating/popmanager/mixed_resolution.jl:_group_pops_by_type
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
ebed2c6b4c7e  app/src/gating/popmanager/pop_df.jl:_pop_df
513d03a0ef41  app/src/qc.jl:_CLUSTER_SEED
e1943fd7d4b2  app/src/qc.jl:unclustered_images
89b9b73edcb5  app/src/qc.jl:write_cluster_qc!
c0909785a35f  python/cecelia/utils/clustering_utils.py:gpu_available
bee1d7648d4d  python/cecelia/utils/clustering_utils.py:_detect_gpu
9ce1a75928f1  python/cecelia/utils/clustering_utils.py:_resolve_backend
488de87d1f17  python/cecelia/utils/clustering_utils.py:find_populations
f6267227168b  python/cecelia/utils/clustering_utils.py:_merge_fit_back
0fa16ba1ffbc  python/cecelia/utils/clustering_utils.py:_cluster_rows
6e239df7706f  python/cecelia/utils/clustering_utils.py:cluster_seg_stats
bc197e7dc547  python/cecelia/utils/clustering_utils.py:split_back_and_write
b9452931b138  python/cecelia/utils/clustering_utils.py:_find_gpu
68fadba5163d  python/cecelia/utils/clustering_utils.py:N_NEIGHBORS
608d04444e0d  python/cecelia/utils/clustering_utils.py:_MIN_GRAPH_ROWS
be1db0ccc735  python/cecelia/utils/clustering_utils.py:_repeated_rows
1c4db3b4f10b  python/cecelia/utils/clustering_utils.py:_cluster_distinct
c8178f55214d  pixi.toml#pypi-dependencies.scanpy
39562ba82407  pixi.toml#pypi-dependencies.leidenalg
3e0b680f9f8b  python/cecelia/utils/clustering_utils.py:find_populations_on_distinct_rows
aa391d1dcf01  python/cecelia/utils/clustering_utils.py:umap_rows
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `su` = `python/cecelia/utils/spatial_utils.py`,
`cu` = `clustering_utils.py` beside it, `cr` = `app/src/tasks/clustRegions/cluster.jl`. New tests are in
`python/cecelia/tests/test_clustering_methods_text.py` unless said otherwise.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | "by Leiden (resolution {resolution})" | `su` `cluster_composition`, `cu:364` | match | engine test `test_leiden_is_weighted_modularity_on_that_graph` |
| 2 | "by k-means ({numClusters} regions)" | `su` `cluster_composition` | match | `test_pooling_per_track_gives_every_cell_its_tracks_region` |
| 3 | "on the local composition of {basisPops} cells" | `su` `neighbourhood_counts`, `normalise_counts` | match | `test_two_populations_fractions`, `test_mixed_neighbourhood` |
| 4 | "per frame" | the default setting, printed for a still image too, where nothing is per frame | **drift** | dropped; the graph's own sentence says links stay within a frame |
| 5 | "pooled over each whole track" | `su` `image_region_rows`: counts are added, then divided | match | `test_counts_are_summed_before_normalising` |
| 6 | "pooled over the whole movie" | `su` `image_region_rows` | match | `test_window_graph_over_the_movie_gives_cells_their_places_region` |
| 7 | "interpolated between the windows around it" | `su:916` | match | `test_between_centres_the_weights_are_bilinear` |
| 8 | "voted from its 15 nearest windows by composition (inverse-distance weighted)" | `su:971`, `su:984`: by composition and cell number | **drift** | text rewritten; **new:** `test_a_blended_cell_is_voted_by_15_windows_weighted_by_inverse_distance` |
| 9 | "each cell took the region of its nearest window" | `su` `window_tiles` | match | `test_window_graph_over_the_movie_gives_cells_their_places_region` |
| 10 | Local diversity "among each cell's neighbours (Hill number of order 1)" | `su:796` on the shares above: on a window graph the window's cells, the cell itself included | match on the formula, **drift** on "neighbours" | "in each cell's neighbourhood"; `test_uneven_shares_follow_the_definition` |
| 11 | `purpose`, `useWhen` (niches; reads the Neighbour graph) | `cr` `_run_task` | match | — |
| 12 | `notWhen`: at least two populations | `cr:132` stops the run | match | — |
| 13 | Population basis and Count other cells tips | `su` `neighbourhood_counts` | match | `test_other_bin_distinguishes_unlabelled_neighbours` |
| 14 | Neighbourhood over: options and tip | `graph.jl` `region_pooling_problem` | match | `test_window_graph_refuses_track_pooling` |
| 15 | Cell region: options and tip | `su:916`, `su` `window_tiles` | match | rows 7–9 |
| 16 | Resolution, number of regions, graph and suffix tips | `cr`, `su` `cluster_composition` | match | — |
| 17 | UMAP tip: "of the composition vectors" | on a window graph the cell number is in it too | **drift**, minor | "of the neighbourhoods" |
| 18 | Defaults: other cells on, each frame, blended, Leiden at 1, 5 for k-means, UMAP on | same in `cluster.json`, `ClustRegionsParams` and `cluster_run.py` | match | `methods_report.jl` (a run from before *Cell region* reads as nearest window) |
| 19 | Citation: CytoMAP for every run | on a cell graph the neighbourhood is each cell's linked cells, CODEX's *i-niche*; `THIRD_PARTY.md` already said so | **drift** | CODEX (10.1016/j.cell.2018.07.010) for cell graphs, CytoMAP for windows; four comments corrected |

Citations: Hill 1973, Leiden and scanpy **match**. UMAP was **unstated**: its edge weights are in every Leiden run and it
draws the k-means UMAP; added. All DOIs checked on Crossref 2026-12-25, and both neighbourhood definitions against
the papers' full text. Local diversity and Hill 1973 are stated for runs since 0.2.14, the first release that wrote it.

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 20 | Cells are pooled from the images that have the populations | `cr:127`, `cluster_run.py` | unstated → text | `spatial_neighbours.jl` → *unclustered_images names the images a pooled clustering left out* |
| 21 | The shares count other cells too, as one more share; with *Count other cells* off they are ignored, also in the total | `su` `neighbourhood_counts` | unstated → text | row 13's test, `test_result_review_region_other_cells.py` |
| 22 | Each distinct neighbourhood enters Leiden once, however many cells have it | `cu:364` | unstated → text | **new:** `test_how_often_a_neighbourhood_occurs_does_not_change_its_region` |
| 23 | Leiden's graph: Euclidean, `n_neighbors` = 15, UMAP weights, modularity; no transform or rescale | `su` `cluster_composition` | unstated → text | engine test `test_the_graph_is_the_stated_one` |
| 24 | A window's cell number is clustered with its shares | `su:971` | unstated → text | row 8's test |
| 25 | A cell without neighbours enters with all shares at 0, and lands with evenly mixed neighbourhoods | `su:787` | unstated → text; **filed #3431** | `test_isolated_cell_all_zero`; **new:** `test_cells_without_neighbours_join_the_even_mix` |
| 26 | *Whole track*: each track enters once, only the frames in which its cell is in a picked population count, and a cell not on a track gets no region | `su` `image_region_rows` | unstated → text | row 2's test, `test_result_review_track_region_frames.py` |
| 27 | The UMAP | `cu` `_cluster_rows`, `umap_rows` | unstated → text | `test_kmeans_regions_umap_puts_identical_rows_together` |

Which words each setting prints, and which paper it cites: **new** testset *Methods report — region clustering states
what each setting ran*.

### Stated elsewhere (Decision 7) — all in `CLUSTERING.md` → *Cluster regions*

| # | Behaviour | Code |
|---|---|---|
| 28 | A picked cell that isn't in the graph gets no region, without a message | `su` `pop_codes_for`; `test_join_is_on_value_name_and_label` |
| 29 | A cell in several picked populations counts as the most deeply nested one | `pop_df.jl` `_pop_df` |
| 30 | A cell isn't in its own neighbourhood on a cell graph, and is in its window | `su:767`, `su:257`; **new:** `test_a_linked_neighbourhood_leaves_the_cell_itself_out`, and `test_each_cell_counts_in_the_windows_that_contain_it` |
| 31 | With other cells off, a cell with only other cells around it has every share at 0 | `su:767`; `test_other_bin_distinguishes_unlabelled_neighbours` |
| 32 | A large region can split into several (#2834) | `cu` `find_populations_on_distinct_rows` |
| 33 | k-means: best of 10 starts, seed 0; every cell, track or window counts | `su` `cluster_composition` |
| 34 | The cell number is per frame, corrected at the image edge, divided by the largest | `su:286`, `su:979`; `test_window_density_*.py` |
| 35 | A blended cell can take a region that no window around it has | `su:984`; banked in QC (`region_blend_qc`) |
| 36 | Over 200 regions, nothing is written | `cluster_run.py:169`; `test_too_many_regions_writes_nothing` |

**Counts.** C1, 19 claims: 14 match, 5 drift (rows 4, 8, 10, 17, 19), three of them in the Methods sentence. Unstated → text: 8,
plus 1 citation. Stated elsewhere: 9. Filed: #3431. New tests: 4 in Python, 1 testset in Julia. Each Python test was watched
failing on changed code.

On a cell graph (the default) the sentence still says what would hold on a window graph, because the report knows the
run's settings and not which kind of graph it read.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Cells without neighbours form a region of their own | audit | **dropped** — planted: 200 of them joined 286 cells of the mixed zone at the default resolution; row 25, #3431 |
| H2 | "Per frame" is untrue on a still image | audit | **held** — row 4 |
| H3 | The vote is not by composition alone | audit | **held** — row 8 |
| H4 | Diversity "among neighbours" doesn't hold for windows | audit | **held** — row 10 |
| H5 | The UMAP is not of the composition alone | audit | **held** — row 17 |
| H6 | CytoMAP is not the source of the linked-cell neighbourhood | audit | **held** — both papers' text; row 19 |
| H7 | A cell counts among its own neighbours | audit | **dropped** for cell graphs — test; row 30 |
