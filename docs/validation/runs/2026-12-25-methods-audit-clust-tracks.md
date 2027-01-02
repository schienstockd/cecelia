# Methods audit · `clustTracks.cluster` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (track clustering).
**Code:** read at `e81dfe45c` (origin/main); hashes and line numbers below are of the PR that adds this entry.
**Verdict:** the old Methods sentence left out what a track is described by: any track with one cell in the
population, by all its cells, with six values for each per-cell measure and a share for each state. It also left
out what *Cluster cells* did (pooling, scaling, graph) and the diffusion axes and path every run writes. It is
rewritten from the code. One defect can make its list of measures untrue: the whole-track measures are dropped without a
message when the first image has no track table (filed, #3430; fixed 2026-12-27, the hashes below are of the fix). No cluster changes in this PR. Behaviour below
Methods resolution is in [`docs/CLUSTERING.md`](../../CLUSTERING.md) → *Cluster tracks*.

The clustering engine is shared with `clustPops.cluster`, audited in
[its own entry](2026-12-24-methods-audit-clust-pops.md). Its claims are re-checked here only where this step calls it
differently. The planted checks this audit ran are named in the tables; the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `ClustTracksParams` counts under `ClustTracks`, the
definition before it. scanpy 1.12.6 runs the diffusion map and the pseudotime.

```methods-audit
task: clustTracks.cluster
847d5c503f68  app/src/tasks/clustTracks/cluster.json#methodsText
03f88fc9e36d  app/src/tasks/clustTracks/cluster.json#purpose
7c43c6af8f15  app/src/tasks/clustTracks/cluster.json#useWhen
94433e82cb74  app/src/tasks/clustTracks/cluster.json#notWhen
a4535f7e07ea  app/src/tasks/clustTracks/cluster.json#citations
ffa7b2e3fbc0  app/src/tasks/clustTracks/cluster.json#params.label
df8b2257cc4a  app/src/tasks/clustTracks/cluster.json#params.default
3743a96c916e  app/src/tasks/clustTracks/cluster.json#params.options
afbe803a3abe  app/src/tasks/clustTracks/cluster.json#params.tip
17cf7fa11c01  app/src/tasks/clustTracks/cluster.json#params.showIf
105ca84722cf  app/src/tasks/clustTracks/cluster.json#params.min
e4ebeac63270  app/src/tasks/clustTracks/cluster.json#params.max
0f9745c2b80b  app/src/tasks/clustTracks/cluster.jl:ClustTracks
b3a0c3315973  app/src/tasks/clustTracks/cluster.jl:parse_clust_tracks_params
bf5f3cdb0bf0  app/src/tasks/clustTracks/cluster.jl:_run_task
e072c0782cb7  app/src/gating/popmanager/mixed_resolution.jl:pop_segments
724cefc7eb41  app/src/tasks/clustTracks/cluster_run.py:run
a6d9a8540634  app/src/tasks/clustPops/cluster.jl:_str_list
c9618d433355  app/src/tasks/clustPops/cluster.jl:_int_param
2a5ed997f922  app/src/tasks/clustPops/cluster.jl:cluster_transform_cols
c277516137ba  app/src/qc.jl:_CLUSTER_DOMINANT_FRAC
69a787773495  app/src/qc.jl:cluster_qc_findings
513d03a0ef41  app/src/qc.jl:_CLUSTER_SEED
581b1bc29eba  app/src/qc.jl:_cluster_run_env
e1943fd7d4b2  app/src/qc.jl:unclustered_images
89b9b73edcb5  app/src/qc.jl:write_cluster_qc!
78b633df2b22  app/src/label_props.jl:resolve_segment_channel_columns
9756d6e0073d  app/src/gating/popmanager/mixed_resolution.jl:resolve_pop_type
eadfccaea7ce  app/src/gating/popmanager/mixed_resolution.jl:_group_pops_by_type
cf4fd3fc0ab1  app/src/gating/popmanager/mixed_resolution.jl:pop_df_multi
ebed2c6b4c7e  app/src/gating/popmanager/pop_df.jl:_pop_df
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
0d43ce2ed1b4  app/src/tracking/track_props.jl:track_props
3ebec3a73374  app/src/tracking/track_props.jl:_is_categorical_col
ffffd06738fe  app/src/tracking/track_props.jl:_MAX_CATEGORICAL_LEVELS
037736a08029  app/src/tracking/track_props.jl:_SPATIAL_NUMERIC_MEASURE
aeb3f8187a57  app/src/tracking/track_props.jl:_is_var_measure
8e5f01b90d2e  app/src/tracking/track_props.jl:track_aggregate_base
143b397bc1be  app/src/tracking/track_props.jl:fill_absent_level_shares!
19668753804f  app/src/tracking/track_classes.jl:track_pop_fractions
ac9a9ef536d7  app/src/tracking/track_classes.jl:add_track_pop_fractions!
7c78d7164e27  app/src/gating/popmanager/pop_df.jl:_pop_df_tracks
6d4b6062711f  app/src/gating/popmanager/pop_df.jl:_pop_df_track_gating
68ec73896f0f  app/src/gating/popmanager/mixed_resolution.jl:pooled_channel_columns
59752d4bb383  python/cecelia/utils/clustering_utils.py:behaviour_axes
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `ct` = `app/src/tasks/clustTracks/cluster.jl`,
`tp` = `app/src/tracking/track_props.jl`, `cu` = `python/cecelia/utils/clustering_utils.py`. "Engine" = row of the
`clustPops` entry. The new Julia testset *a track is described by all its cells, whichever of them the population holds*
(`tracking_hmm.jl`) is called **whole track** below.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | "Tracks of {popsToCluster} cells" | `ct:118` | match | **new:** whole track |
| 2 | "with at least {minTracklength} timepoints" | `ct:125`, on `tp:130`, the track's cells | match | **new:** `harness_behaviour.jl`, a track of exactly that length stays and one shorter goes |
| 3 | "were clustered by Leiden (resolution {resolution})" | `cu` `find_populations`, same call as `clustPops` | match | engine 2, 3 |
| 4 | "on {clusterMeasures}" | `ct:109`: the list of whole-track measures comes from the first image's track table. Without one they are all dropped, and a per-cell measure no image has is too | **drift** | planted: 8 values clustered with the tracked image first, 6 with the untracked one first; **filed #3430**, fixed 2026-12-27: every pick is clustered on or the run stops (`harness_behaviour.jl`) |
| 5 | `purpose`: "Group whole tracks into behaviours by how they move" | `ct:118` | match | `harness_behaviour.jl` (three planted kinds of movement, three clusters) |
| 6 | `useWhen`: "motility plus per-track cell measures" | `ct:133`–`142` | match | `harness_behaviour.jl` (*mixed-log-subset*) |
| 7 | `useWhen`: "cluster on state and transition frequencies" | `tp:156` | match | **new:** whole track |
| 8 | `notWhen`: tracking comes first | an untracked image is skipped with a warning (`qc.jl` `unclustered_images`) | match | probed with row 4 |
| 9 | Suffix, resolution, UMAP and PAGA tips | engine | match | engine 8, 10, 11, 17 |
| 10 | Track populations tip: "every selection clustered jointly" | `ct:118` | match | `gate_manual.jl` (pooled by channel name) |
| 11 | "Cluster on" tip: cell measures "are aggregated per track automatically" | six values each | match, but silent on how many | tip says six values, a share for a state, and number and minutes for bouts |
| 12 | Minimum track length tip: "timepoints (cells)" | row 2 | match | row 2's test |
| 13 | Normalisation and transformation labels and tips | engine | match (corrected with `clustPops`) | engine 12–16 |
| 14 | Reverse path tip: "Start the behaviour path at the other end" | `cu:446` | match | `test_reverse_roots_at_the_other_end` |
| 15 | Defaults: length 5, resolution 1, UMAP on, per feature 0–99.8, no transform, no PAGA, path not reversed | same in `cluster.json`, `ClustTracksParams` and `cluster_run.py` | match | `typed_params.jl` |

Citations: scanpy, Leiden, UMAP and PAGA **match** (engine). The diffusion map and pseudotime were **unstated**: added as
10.1093/bioinformatics/btv325 (Haghverdi 2015) and 10.1038/nmeth.3971 (Haghverdi 2016), the variant scanpy
implements. Both checked on Crossref 2026-12-25, and stated for runs since 0.2.12, the first release that computed them.

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 16 | One cell in the population brings the track, described by all its cells | `pop_df.jl` `_pop_df_tracks`, `tp:130` | unstated → text | **new:** whole track |
| 17 | A per-cell measure enters as mean, median, sum, SD, 5th and 95th percentile | `tp:163`–`170` | unstated → text | **new:** whole track (closed forms) |
| 18 | A state or code enters as its share of all the track's cells | `tp:156` | unstated → text | **new:** whole track (cells without a state count) |
| 19 | A population share enters as the share of the track's cells in it; the report printed its stored token | `track_classes.jl` `track_pop_fractions` | unstated → text; the report now prints its name | `track_classes.jl` → *the definition, on a hand table*; **new:** `methods_report.jl` |
| 20 | A track missing any value is left out | `cu` `find_populations` | unstated → text | engine 21 |
| 21 | Pooling without batch correction, transform, rescale, graph, repeated values, UMAP | engine | unstated → text | engine 19–28 |
| 22 | Every run writes two diffusion components and a pseudotime from the low (or high) end of the first | `cu:446`–`448`, `cluster_run.py:92` | unstated → text | **new:** `test_the_path_is_the_diffusion_pseudotime_from_the_low_end` (against the definition) |
| 23 | Each component is oriented by the value it correlates with most | `cu:441` | unstated → text | `test_path_follows_the_continuum_from_the_slow_end` |

Which words each setting prints: **new** testset *Methods report — track clustering states what each setting ran*.

### Stated elsewhere (Decision 7) — all in `CLUSTERING.md` → *Cluster tracks*

| # | Behaviour | Code |
|---|---|---|
| 24 | A per-cell measure weighs as much as six whole-track ones, and its sum grows with track length | `tp:163`–`170` |
| 25 | A track of one cell has no SD, so it is left out with a per-cell measure | `tp` `_f_sd` |
| 26 | Which columns count as states is decided per image, from the values | `tp` `_is_categorical_col` |
| 27 | A state that never occurs on an image is a share of 0 there; a measure an image lacks leaves its tracks out | `tp` `fill_absent_level_shares!` |
| 28 | A population share stops the run when an image lacks the population | `ct:142`; `result_review_pop_share_missing.jl` |
| 29 | An image without the picked segmentation stops the run | probed; `pop_df` |
| 30 | Tracks not linked to the start of the path have none | `cu:450`; **new:** `test_tracks_not_linked_to_the_start_have_no_path` |
| 31 | No axes with 11 or fewer distinct tracks | `cu:427`; `test_too_small_or_no_graph_is_skipped` |

**Counts.** C1, 15 claims plus the citations: 14 match, 1 drift (row 4, a defect). Unstated → text: 8, plus 2 citations.
Stated elsewhere: 8. Filed: #3430. New tests: 2 in Python and 2 testsets in Julia, plus one check in `harness_behaviour.jl`.
The Python tests, *whole track* and the length check were each watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | A picked measure can be dropped without a message | audit | **held** — planted run; row 4, #3430 |
| H2 | "Timepoints" is wrong because the code counts cells | audit | **dropped** — a track has one cell per frame; frames it skips aren't timepoints it was seen at |
| H3 | A population narrows a track to the cells inside it | audit | **dropped** — planted: all 40 cells of each track; row 16 |
| H4 | The report names a population share by its stored token | audit | **held** — `popfrac:/qc/fast`; row 19, fixed |
| H5 | A state that is absent on an image reads as missing | audit | **dropped** — filled with 0; row 27 |
