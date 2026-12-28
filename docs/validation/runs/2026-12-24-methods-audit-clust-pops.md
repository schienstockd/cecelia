# Methods audit · `clustPops.cluster` · 2026-12-24

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (cell clustering).
**Code:** read at `abe4c072c`, then re-read at `9ddd00eaa` (origin/main), because #3349 changed how
repeated cells are clustered in between; hashes and line numbers below are of the PR that adds this entry.
**Verdict:** the old Methods sentence was true but left out most of the method: joint pooling without batch
correction, the rescaling, the log transform, left-out cells, the neighbour graph, the weighting of repeated
cells and the UMAP. It is rewritten from the code. Three lines of the form were wrong: one said channels are
matched by position (they are matched by name), one offered a setting that does nothing, or harm (*Normalise to median*,
#3347), and one said *Max fraction* excludes a channel from the clustering (it only leaves it out of the sum).
Filed, not fixed (Decision 6): #3347, and #3387, where rare states can merge into one cluster beside common ones. No
cluster changes in this PR. Behaviour below Methods resolution is in [`docs/CLUSTERING.md`](../../CLUSTERING.md),
its *Shared engine* section written for the track and region audits to point at.

An audit runs nothing, so there is no command, data or numbers section: the planted checks it ran are
named in the tables, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `ClustPopsParams` counts under
`cluster_transform_cols`, the definition before it. The library calls were read in scanpy 1.12.6 and
leidenalg 0.12.0. `pixi.toml` sets only their lowest versions, so its two hashes don't move when the lock file does.

```methods-audit
task: clustPops.cluster
840085ed3c1f  app/src/tasks/clustPops/cluster.json#methodsText
b5f9a8577abc  app/src/tasks/clustPops/cluster.json#purpose
2a45754dc1df  app/src/tasks/clustPops/cluster.json#useWhen
27dd919cdfc9  app/src/tasks/clustPops/cluster.json#notWhen
f5798f22dacb  app/src/tasks/clustPops/cluster.json#citations
be4bad968085  app/src/tasks/clustPops/cluster.json#params.label
ce93eda00c0b  app/src/tasks/clustPops/cluster.json#params.default
c4f18d914b6b  app/src/tasks/clustPops/cluster.json#params.options
1161062e8826  app/src/tasks/clustPops/cluster.json#params.tip
17cf7fa11c01  app/src/tasks/clustPops/cluster.json#params.showIf
96e3d3e990e2  app/src/tasks/clustPops/cluster.json#params.min
197b8ae5bde4  app/src/tasks/clustPops/cluster.json#params.max
a6d9a8540634  app/src/tasks/clustPops/cluster.jl:_str_list
c9618d433355  app/src/tasks/clustPops/cluster.jl:_int_param
2a5ed997f922  app/src/tasks/clustPops/cluster.jl:cluster_transform_cols
afa037a2ba3a  app/src/tasks/clustPops/cluster.jl:parse_clust_pops_params
c3e9f5ab35c8  app/src/tasks/clustPops/cluster.jl:_cluster_segments
fc18b6226a99  app/src/tasks/clustPops/cluster.jl:_run_task
b056bf2226ff  app/src/qc.jl:_CLUSTER_DOMINANT_FRAC
69a787773495  app/src/qc.jl:cluster_qc_findings
513d03a0ef41  app/src/qc.jl:_CLUSTER_SEED
581b1bc29eba  app/src/qc.jl:_cluster_run_env
e1943fd7d4b2  app/src/qc.jl:unclustered_images
89b9b73edcb5  app/src/qc.jl:write_cluster_qc!
78b633df2b22  app/src/label_props.jl:resolve_segment_channel_columns
2df8b3cb9f5e  app/src/label_props.jl:resolve_channel_columns
73b97f8a8b48  app/src/label_props.jl:canonical_channel_columns
9756d6e0073d  app/src/gating/popmanager/mixed_resolution.jl:resolve_pop_type
eadfccaea7ce  app/src/gating/popmanager/mixed_resolution.jl:_group_pops_by_type
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
ebed2c6b4c7e  app/src/gating/popmanager/pop_df.jl:_pop_df
c8ed12c8f052  app/src/tasks/clustPops/cluster_run.py:run
c0909785a35f  python/cecelia/utils/clustering_utils.py:gpu_available
bee1d7648d4d  python/cecelia/utils/clustering_utils.py:_detect_gpu
9ce1a75928f1  python/cecelia/utils/clustering_utils.py:_resolve_backend
60e9891145d3  python/cecelia/utils/clustering_utils.py:_log_cols
2834737b6fd6  python/cecelia/utils/clustering_utils.py:apply_transform
1efd8d594cff  python/cecelia/utils/clustering_utils.py:normalise_per_channel
bf604f6e3b35  python/cecelia/utils/clustering_utils.py:normalise_adata
488de87d1f17  python/cecelia/utils/clustering_utils.py:find_populations
f6267227168b  python/cecelia/utils/clustering_utils.py:_merge_fit_back
0fa16ba1ffbc  python/cecelia/utils/clustering_utils.py:_cluster_rows
6e239df7706f  python/cecelia/utils/clustering_utils.py:cluster_seg_stats
bc197e7dc547  python/cecelia/utils/clustering_utils.py:split_back_and_write
b9452931b138  python/cecelia/utils/clustering_utils.py:_find_gpu
68fadba5163d  python/cecelia/utils/clustering_utils.py:N_NEIGHBORS
608d04444e0d  python/cecelia/utils/clustering_utils.py:_MIN_GRAPH_ROWS
91281870edf9  python/cecelia/utils/clustering_utils.py:_copy_weights
be1db0ccc735  python/cecelia/utils/clustering_utils.py:_repeated_rows
1c4db3b4f10b  python/cecelia/utils/clustering_utils.py:_cluster_distinct
c8178f55214d  pixi.toml#pypi-dependencies.scanpy
39562ba82407  pixi.toml#pypi-dependencies.leidenalg
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `cu` = `python/cecelia/utils/clustering_utils.py`,
`cl` = `app/src/tasks/clustPops/cluster.jl`. Tests without a path are in
`python/cecelia/tests/test_clustering_methods_text.py` when **new**, else in `test_clustering_utils.py`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | "{popsToCluster} cells were clustered" | `cl:140`, `mixed_resolution.jl:109`; a population an image lacks is skipped (`pop_df.jl:103`), a cell with a missing measure left out (`cu:193`) | match, for the cells that remain | text says which cells stayed (rows 19, 21) |
| 2 | "by Leiden" | `cu:284` | match | **new:** `test_leiden_is_weighted_modularity_on_that_graph` (equal to `leidenalg` called directly) |
| 3 | "(resolution {resolution})" | `cu:284` | match | same test |
| 4 | "on {clusterMeasures}" | `cl:99`, `cluster_run.py:61`: a measure missing anywhere stops the run, so none is dropped | match | `test_a_missing_feature_column_is_an_error_not_zeros`, `gate_manual.jl` → *clustPops — features by channel name* |
| 5 | `purpose`: phenotypes from many measures at once | `cu:146` | match | `harness_phenotypes.jl` (four planted types, four clusters) |
| 6 | `useWhen`: selected images are clustered together | `cluster_run.py:72` | match | `test_a_segment_with_another_channel_order_pools_by_name` |
| 7 | `notWhen`: "channels are matched by position" | `label_props.jl` `resolve_segment_channel_columns`: by name, ignoring case; a missing name stops the run | **drift** | line corrected; `gate_manual.jl`, as row 4 |
| 8 | Suffix tip: output `clusters.<suffix>` | `cu` `split_back_and_write` | match | `test_split_back_writes_no_code_for_an_unclustered_row` |
| 9 | Populations tip: every selection is clustered jointly | `cl:140` | match | row 6's test |
| 10 | Resolution tip: higher gives more, smaller clusters | `cu:284` (planted: 2, 7, 11, 16 clusters at 0.1, 0.5, 1, 2) | match, on repeated rows too since #3349 (3 flags: 1, 8, 8 clusters at 0.1, 1, 3) | row 2's test pins the setting reaching Leiden |
| 11 | UMAP tip: writes `obsm['X_umap.<suffix>']` | `cu` `split_back_and_write` | match | `test_embedding_written_per_segment` (same writer) |
| 12 | Axis options and tip: per-channel percentile to [0,1], per-cell total, none | `cu:101`, `cu:137` | match | **new:** `test_percentile_rescale_and_clip`, `test_per_cell_divides_by_the_sum`, `test_none_leaves_the_measures_as_they_are` |
| 13 | Normalise to median tip: divides by the median before the rescale | `cu:107`, cancelled at `cu:123` for a positive median; median 0 gives NaN and the run stops | **drift** (it reads as an effect) | tip corrected, here and in `clustTracks`; **new:** `test_a_positive_median_is_cancelled_by_the_percentile_rescale`, `test_result_review_cluster_median.py` (a negative median flips the measure; the sentence now names the step); **filed #3347** |
| 14 | Max fraction tip: "Exclude channels above this fraction of a cell's total" | `cu:137`, scanpy `normalize_total`: left out of the sum only, for every cell once one cell exceeds it | **drift** | tip corrected, here and in `clustTracks`; **new:** `test_max_fraction_leaves_a_measure_out_of_the_sum_only` |
| 15 | Percentile tips: top mapped to 1, bottom to 0 | `cu:109`–`125` | match; equal percentiles use min and max | row 12's test; `CLUSTERING.md` |
| 16 | Transform tips: before normalisation; Ln at 0; "Only these", empty = all | `cu:194`, `cu:66`, `cl:47` | match | **new:** `test_the_log_comes_before_the_scaling`, `test_reversed_log`; `test_only_the_named_columns_are_logged`, `test_no_columns_named_logs_every_column` |
| 17 | PAGA and threshold tips: start the UMAP from a thresholded PAGA graph | `cu:295`–`298` | match | `test_real_graph_umap_paga_and_axes_with_left_out_rows` |
| 18 | Defaults: resolution 1, UMAP on, channels, 99.8, 0, no transform, no PAGA, 0.1 | same in `cluster.json`, `ClustPopsParams`, `cluster_run.py` | match | `typed_params.jl` |

Citations: Wolf et al. 2018 (10.1186/s13059-017-1382-0) and Traag et al. 2019 (10.1038/s41598-019-41695-z)
**match** scanpy and Leiden. UMAP, whose edge weights every run uses, and PAGA were **unstated**: added as
10.21105/joss.00861 and 10.1186/s13059-019-1663-x (with PAGA on only). All four checked on Crossref 2026-12-24.

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 19 | Cells come from the images that have the populations | `cl:140`, `cl:154` | unstated → text | `spatial_neighbours.jl` → *unclustered_images names the images a pooled clustering left out* |
| 20 | One joint run over all images, no batch correction | `cluster_run.py:72`, `cu:146` (no such step) | unstated → text | row 6's test for the pooling |
| 21 | A cell missing any measure is left out | `cu:193` | unstated → text | `test_nan_row_gets_no_cluster_instead_of_the_zero_cluster` |
| 22 | Log or reversed log, on which measures, before scaling | `cu:66`, `cu:194` | unstated → text | row 16's tests |
| 23 | Rescaled between percentiles over all clustered cells, clipped to 0–1 | `cu:109`–`125` | unstated → text | row 12's test, `test_normalisation_range_ignores_the_left_out_rows` |
| 24 | Per cell: divided by the sum, with Max fraction | `cu:137` | unstated → text | rows 12 and 14's tests |
| 25 | Graph: Euclidean, `n_neighbors` = 15, UMAP weights | `cu:281` (metric and weights are scanpy defaults) | unstated → text | **new:** `test_the_graph_is_the_stated_one` (against brute-force distances) |
| 26 | Leiden maximises modularity | `cu:284`, scanpy's default partition | unstated → text | row 2's test |
| 27 | UMAP from the same graph, optionally started from PAGA | `cu:287` | unstated → text | row 17's test |
| 28 | From 15 identical cells, each distinct set of values enters the graph once, weighted by its cells | `cu:215`, `cu:306`, `cu:347` | unstated → text | `test_collapse_starts_at_the_neighbour_count`, `test_copy_weights_give_the_modularity_of_all_the_points`, `test_cells_with_the_same_flags_share_a_cluster` |

That each setting prints only its own words: **new** Julia testset *Methods report — cell clustering states
what each setting ran*.

### Stated elsewhere (Decision 7) — all in `CLUSTERING.md`

| # | Behaviour | Code |
|---|---|---|
| 29 | Seed 0 for graph, Leiden and UMAP; Leiden runs until it stops improving | `qc.jl` `_CLUSTER_SEED`, `cu:284` |
| 30 | scanpy counts the cell itself among the 15; fewer under 15 cells; approximate search from 8,192 cells; one to three cells are a cluster each, with no UMAP | `cu:281`, `cu:260` |
| 31 | A constant measure has no effect, except with *Per cell*, where it adds to every sum (`test_result_review_cluster_constant.py`); equal percentiles fall back to min and max | `cu:114`–`121` |
| 32 | Log base cancels under the percentile rescale | `cu:70`, `cu:123` |
| 33 | A measured value the log cannot map stops the run | `cu:195` |
| 34 | Rare sets of values (under 15 cells each) can merge beside common ones: **defect, filed #3387** | `cu:326` |
| 35 | Per cell: mixed units are summed, a zero sum is left as it is | `cu:137` |
| 36 | State and cluster codes picked as measures are read as numbers | `cluster_run.py:77` |
| 37 | A population missing on one image is skipped silently; a cell in several counts once, in two segmentations twice | `pop_df.jl:103`, `mixed_resolution.jl:109` |
| 38 | PAGA is left out on a GPU, with the UMAP off, with 15 or fewer distinct rows, and when no two clusters are linked | `cu:287`–`300`, `_find_gpu` |

**Counts.** C1, 18 claims plus 2 citations: 17 match, 3 drift (rows 7, 13, 14; none in the Methods
sentence). Unstated → text: 10, plus 2 citations. Stated elsewhere: 10. Filed: #3347, #3387 (and #3348, fixed by
#3349 before this merged). New tests: 15 (14 Python, 1 Julia testset). Each Python test was watched failing on
changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Channels are matched by name, not position | audit | **held** — row 7 |
| H2 | *Normalise to median* changes nothing | audit | **held** for positive medians — planted check + test; row 13, #3347 |
| H3 | *Max fraction* does not exclude a measure from the clustering | audit | **held** — scanpy source + test; row 14 |
| H4 | The Methods sentence can name a measure the run dropped | audit | **dropped** — a missing measure stops the run (row 4) |
| H5 | A constant measure distorts the result | audit | **dropped** for *Per channel* and *No normalisation* — planted check + test; it holds for *Per cell* (H11), row 31 |
| H6 | Identical cells are split over many clusters (#3293) | issue #3293, checked here | **held** at `abe4c072c`, from 8,192 cells only; **fixed** by #3349, re-measured at `9ddd00eaa` |
| H7 | The neighbour graph runs without the task's seed | audit | **dropped** — scanpy's default is 0, the seed in use |
| H8 | PAGA fails on a single cluster | audit | **held** at `abe4c072c` (#3348); **fixed** by #3349, re-measured, issue closed |
| H9 | Rare states merge beside common ones | #3349's review (`result-182f9064`), checked here | **held** — planted check; row 34, #3387 |
| H10 | The audit's own new tip and sentence: the percentile rescale cancels the median step | commit result review (`result-e0852d93`, reproduced) | **audit wrong** — not for a negative median; tip, sentence and doc corrected, row 13 |
| H11 | The audit's own row 31: a constant measure has no effect | commit result review (`result-cb329779`, reproduced) | **audit wrong** with *Per cell*; doc and row corrected |

The sentence says `n_neighbors` = 15 and leaves "fewer under 15 cells" to `CLUSTERING.md` (row 30) on
purpose: a clustering of under 15 cells isn't one a paper reports.

A run from before #3349 was described with today's sentence, which claims the weighting of repeated cells for it (#3224).
Fixed: that sentence now carries the version it applies from.
