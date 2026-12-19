# Spatial Analysis + Region Clustering — Parked Plan

**Status:** in-progress on branch `feat/spatial-regions` (Opus pass 2026-07-20; decisions confirmed
by the maintainer same day). Source prompt: `cecelia-feijoa/docs/archive/spatial-region-clustering-prompt.md`.

## Goal

Port the legacy Cecelia spatial-analysis suite and region clustering into new Cecelia
(Julia backend + Python analysis env + Vue frontend), with two additional ambitions the prompt sets:

1. **CytoMAP parity** — produce CytoMAP's analytical readouts *natively* so Gerner-lab users can
   transition off MATLAB without exporting to it.
2. **A genuinely new contribution** — extend region analysis into 4D (x,y,z,t) via **behaviour
   regions** for live imaging (regions defined on the spatial distribution of HMM behaviour clusters).

Two first-class module pages result: **Spatial Analysis** and **Region Clustering**. A new `region`
population type joins `flow`/`clust`/`trackclust`/`live`/`labels`. The headline feature is the
**cross-poptype containment query** ("which regions do my gated CD8+ cells end up in?").

---

## Findings that reshape the prompt's premises

The prompt was written before reading the legacy source, the current env, and the CytoMAP paper.
Three of its assumptions are wrong and the plan corrects them:

1. **"squidpy is already in the env."** It is **not** — `squidpy`/`minisom` are absent from
   `pixi.toml`/`pixi.lock`/`pyproject.toml`. BUT the *legacy* R version used squidpy
   (`cell_neighbours.py` → `sq.gr.spatial_neighbors`), so it is a *returning* dependency. Its
   **incremental weight is negligible**: the heavy transitive tree (numba, llvmlite, scikit-learn,
   statsmodels, networkx, umap-learn, pynndescent, dask) is **already present** — scanpy pulls all of
   it. Squidpy adds essentially itself + `xarray`. **Caveat (found during Phase 0):** adding squidpy
   from **conda-forge** bumps numpy to 2.4.x, which breaks the hard `cellpose==3.1.1.2` pin
   (numpy<2.1). It must be added via **`pixi add --pypi squidpy`** so the PyPI resolver honours the
   numpy ceiling (backtracking to a numpy<2.1-compatible squidpy).

2. **"CytoMAP HMRT/SOM clustering pipeline" + "permutation testing for spatial associations."**
   Neither exists in CytoMAP:
   - CytoMAP's region step is a **1-D SOM chain of NR neurons** (`selforgmap([NR 1])`), NR auto-chosen
     by minimizing the **Davies-Bouldin index** — each neuron *is* a region. There is **no** secondary
     hierarchical ("HMRT") node-clustering step.
   - CytoMAP has **no permutation test and no p-values**. Its "RDP" (Random Distributed Points) is a
     *reference population*, not a statistical test. The only formal statistic in the whole toolbox is
     Pearson's r (Student-t) for the co-localization heatmap.
   → We do **not** port RDP-as-a-test. We use **squidpy's** nulls (`nhood_enrichment` permutation
     z-scores, `co_occurrence`, `ripley`, `spatial_autocorr`/Moran's I), which are more rigorous than
     anything in CytoMAP. An optional uniform-in-mask reference population can be offered for visual
     parity, but it is not the significance mechanism.

3. **"Regions are per-cell."** Legacy Cecelia *and* the cross-poptype query are per-cell (region label
   keyed on segmentation `label`). CytoMAP is **per-window** (raster grid of overlapping circular
   windows, spacing R/2). These are different paradigms — see Decision 2.

Also confirmed: **region clustering *was* implemented** in legacy (`clustRegions/kmeansClust.R`, base-R
`kmeans`, k=`numClusters`) — not SOM. Legacy statistics/significance came from **SPIAT** (R;
`entropy_gradient_aggregated` via a `SpatialExperiment` bridge), which new Cecelia has no equivalent
for → replaced by squidpy.

---

## Locked decisions (2026-07-20)

Numbered so code and other docs can cite them (`Decision N`).

### Decision 1 — squidpy stays; no Julia spatial port

Add **squidpy** (`pixi add squidpy`, heavy tier) as the spatial-graph + spatial-statistics engine.
Rationale: it already backed the legacy version, it is built on AnnData (our dual-native format,
[[project_python_boundary_h5ad]]), all clustering/spatial-stats already live in Python (there is **no**
Julia clustering/NN/Distances dep in `app/Project.toml`), and its statistical layer is strictly better
than CytoMAP's. A Julia port buys nothing and cuts against the architecture. `squidpy` owns: spatial
graph (Delaunay / kNN / radius), `nhood_enrichment`, `co_occurrence`, `ripley`, `spatial_autocorr`.
**Julia owns** only what needs `pop_df`/gating membership: composition-vector assembly and the
cross-poptype query (Decision 6).

### Decision 17 — ONE persisted, pop-agnostic neighbour graph is the substrate (2026-07-30)

The maintainer: *"these neighbours could be used for regions. but also — neighbours alone could be used
independent of regions… you can extract cell interactions from neighbours without explicitly forming
regions. i'm a bit worried about parallel implementations here. we need to generalise."*

The interim build had **two incompatible graph paradigms**: `cellNeighbours` persisted a
single-segmentation `{vn}.spatial.h5ad` with no pop codes, which **nothing read**, while `neighbourStats`
and `clustRegions` each rebuilt their own basis-restricted graph in-process. The audit found
`{vn}.spatial.h5ad` had zero consumers anywhere in the codebase — Phase 2's "shared substrate" was a
dead end.

**Resolved (both calls the maintainer's):**

1. **The graph is pop-agnostic and persisted per run** → `spatialGraph/{suffix}.h5ad`, holding obs
   (`valueName`, `label`[, `_t`]), `obsm['spatial']` in µm, squidpy's obsp matrices, and the build
   parameters in `uns`. It stores **node identity only** — no population codes. Built over ALL cells of
   the selected segmentations, so one graph serves any later population question.
2. **Consumers REQUIRE a named graph** (`graphSuffix`), and load it. There is no build-inline fallback:
   a fallback would be the second code path this decision exists to remove. `neighbourStats` and
   `clustRegions` therefore **lost** `neighbourMethod`/`neighbourRadius`/`nNeighbours` — a neighbourhood
   is defined once — and `perTimepoint` moved to the graph too (so behaviour regions, Phase 8, come from
   choosing a per-timepoint graph rather than a per-task flag).
3. A labelling is attached at analysis time by `spatial_utils.pop_codes_for`, joining on
   `(valueName, label)`. Julia still resolves membership + codes via `pop_df` (Decision 6 unchanged).
4. **Nodes outside the basis are an explicit "other" bin**, not silently dropped
   (`neighbourhood_composition(include_other=True)`, `includeOther` param). This is correctness, not
   completeness: without it a cell ringed by unlabelled cells is indistinguishable from one ringed by
   basis cells. Validated on XcPcu8 — with the bin, one of three regions is *defined* by being
   "other"-rich. Composition is computed over the whole graph but **only basis cells are clustered and
   labelled**, so a non-basis cell never picks up a `regions.{suffix}` value.

**This restores legacy, it does not invent something.** Old-R `clustRegions/kmeansClust.R:45` read the
*persisted* neighbour table via `cciaObj$spatialDT(...)` and joined `popDT` onto it; `cellRegions.R`
stored `neighbour_value_name`/`neighbour_label` per edge, i.e. cross-segmentation and pop-agnostic.
The maintainer confirmed: *"the previous r version also required neighbours to be run before region
clustering."*

**Consequence for plots:** cell interactions are now just a labelling of the shared graph, so an
interaction heatmap needs no regions — which is what makes Decision 16's item 2 a first-class readout
rather than a by-product.

### Decision 18 — interactions carry a permutation test, with `n` as a parameter (2026-07-30)

The maintainer: *"we should implement an actual test whether the interactions you see are real. ie/ versus
random shuffling the pops 1000 times or so"* … *"can we make n a param. i don't know if 1000 is always
the best to choose."*

Decision 1 already committed to squidpy's nulls but only the hand-written CODEX log-odds had shipped, so
every interaction number was an effect size with no significance. Now `pairwise_contact_logodds`
returns **observed, expected, log-odds, z-score and a two-sided empirical p** from `nPermutations`
random relabellings (param, default 1000, `0` = skip → NaN z/p and a log line saying the log-odds are
descriptive only).

- **ONE shuffle implementation**, not squidpy's z *and* our own p from a second null. The scheme is
  squidpy `nhood_enrichment`'s (Palla 2022) — graph and label counts fixed, only the assignment
  shuffled — cited in the docstring.
- **Validated against the exact combinatorial null**, which is a stronger check than a squidpy
  cross-run: for two 4-cliques with 4+4 labels, zero cross-type contacts is reproduced by chance in
  exactly 2 of C(8,4)=70 assignments, so p must converge on 1/35. It does (asserted in
  `test_spatial_utils.py`).
- `p ≥ 1/(n+1)` by the +1 correction, so p is never 0 and the floor is not mistaken for certainty.
- **Only assigned nodes are shuffled, among themselves**: which cells fall outside the basis is a
  property of the segmentation, not of the biology under test, so it is conditioned on.
- **Per-timepoint graphs shuffle WITHIN a frame.** A global shuffle would migrate labels across frames
  and destroy the per-frame composition the null must preserve — tested both ways (the same data reads
  as significant under a global shuffle and not under a within-frame one).
- **Stated caveat:** this is a complete-spatial-randomness-of-labels null. It preserves the graph and
  label counts but not larger-scale tissue structure, so in strongly zoned tissue it can call weak
  associations significant. squidpy's `nhood_enrichment` shares this limitation. Mitigation since
  2026-11-29: "Keep position along" shuffles within bins of a per-cell column (the stratified null,
  `stratified_null.jl`; SPATIAL_PATTERN_PLAN *Out of scope* note).

Validated on XcPcu8/LUkCpP (1000 permutations, 9473-cell graph, 334 basis cells): B–B +0.58 (z=+13.0),
T–T +0.82 (z=+16.6), B–T −5.38 (z=−24.9, 1 observed contact vs 324 expected) — the follicle/PALS
segregation, all at the p floor.

### Decision 2 — per-cell neighbourhoods are primary; raster-window is a committed parity mode

The **region label is assigned per cell** (keyed on `label`), because that is what makes the
cross-poptype containment query work (join on `label`, Decision 6) and matches legacy. Per-cell
neighbourhoods come from the squidpy graph (radius / kNN / Delaunay — user-selectable, mirroring
legacy `cellNeighbours` modes).

CytoMAP's **raster-window** paradigm is a **committed mode** (Phase 6; the maintainer confirmed 2026-07-20),
sequenced after the per-cell path works end-to-end so it can't block static-image shipping. The two
paradigms differ in *what a neighbourhood is*:
- **Per-cell:** each cell centres its own neighbourhood (its graph neighbours); every cell gets a region
  label directly. Can't represent empty space (no cell to label there).
- **Raster-window (CytoMAP):** lay a regular grid of *overlapping* circular windows over the tissue
  (square grid, spacing = R/2 → ~50% overlap, deliberate smoothing). Each **window** — not each cell —
  is a sample; compute its composition, cluster the window×celltype matrix into regions. Windows are a
  fixed physical size, so region definitions are comparable across samples of different cell density,
  and empty/sparse windows are a real region type ("capsule/empty").

Reconciliation that keeps the per-cell contract: after clustering windows, **assign each cell the region
of the window it falls in** → the cell still carries a `regions.{suffix}` label keyed on `label`, so the
cross-poptype query is unaffected. Raster-window is therefore an added *composition source* on the same
region machinery, not a parallel system. `perTimepoint` (Decision 7) applies to windows too.

### Decision 3 — the composition vector

Per cell, the composition vector = **normalized frequency of each population/cluster among its graph
neighbours** (`freq = n_type / n_neighbours`), matching legacy `cellRegionsStats.R` (`freq = n/sum(n)`)
and CytoMAP's "composition" encoding. Numeric neighbour features use the neighbour **mean**. Also
offer CytoMAP's **z-scored counts** encoding (`(count − mean)/SD` across cells) as an option.
- **Population basis is user-configurable** — all pops, or a subset, across any poptype(s).
- `excludeSelfConnections` and `addSelf` options carried over from legacy.
- Temporal (Decision 7) decides whether composition is per-timepoint or aggregated.
- **Local diversity (built 2026-11-26).** Beside the composition, every region run writes
  `spatial.comp.effective_types.{suffix}`: the effective number of basis types around the cell (Hill
  number of order 1 = exp Shannon entropy, `spatial_utils.effective_types`). Basis columns only — "other"
  lumps unlabelled cells, so it is not a type; no typed neighbours = 0. A per-cell measure (gate, colour,
  plot, compare against HMM states), not a clustering feature: it is derived from the composition. From a
  movie it is per cell per frame only on a per-timepoint graph. Came from the ecology brief
  (`docs/archive/ECOLOGY_MULTIPLEX_PROMPT.md`).

### Decision 4 — region clustering method: Leiden default, k-means, SOM optional

- **Leiden** (default): reuse the existing `clustering_utils.find_populations` engine verbatim
  (`sc.pp.neighbors` on the composition matrix → `sc.tl.leiden` → `sc.tl.umap`). **Zero new deps**,
  consistent with cell/track clustering ([[project_clustering_design]], [[feedback_use_existing_framework]]).
- **k-means** (legacy parity): `sklearn.cluster.KMeans`, k=`numClusters`. sklearn arrives with squidpy.
- **SOM** (CytoMAP parity, opt-in): `minisom` (`pixi add --pypi minisom`) — 1-D chain of NR neurons,
  NR via Davies-Bouldin (`sklearn.metrics.davies_bouldin_score`). Only added if CytoMAP faithfulness is
  wanted; flagged, not default.

**No Julia SOM** (`SOM.jl` not needed — clustering stays in Python per Decision 1).

### Decision 5 — region labels reuse the cluster-pop machinery, in the labelProps h5ad

**This is not a divergence from legacy — it is faithful to it.** Legacy region was AnnData-backed
exactly like `clust` (via `adataUtils`), a first-class poptype distinguished *only* by its backing file
variable (`imRegionsFilepath` vs `imAnndataFilepath`), with region→pop mapping done by clicking a
region-id×population grid (`filterMeasure="regions"`, `fun="eq"`). A cell label already carried both a
cluster label *and* a region label simultaneously — which is the entire point. New Cecelia keeps that
mechanism.

The **only** change from legacy is *file location*: region labels are written as a
**`regions.{suffix}` obs column in the segmentation's existing labelProps h5ad** (via the canonical
`LabelPropsView.add_obs`/`add_obsm`) with a UMAP `X_umap.{suffix}` in obsm — instead of a separate
`{vn}.region.h5ad`. And that change is not a divergence either: it *aligns* region storage with the
decision already made for cell/track clustering in new Cecelia ([[project_clustering_design]]: unified
`clusters.{suffix}` column, no separate `clust.h5ad`). So region uses the identical write path as
clustering (`clustering_utils.split_back_and_write`). A `regions.*` categorical name-rule mirrors the
`clusters.*` rule (`track_props.jl`) so region and cluster labels coexist on the same cell without
colliding. Region **populations** are filter pops (`filterMeasure="regions.{suffix}"`, `fun="in"`),
resolved at query time by the gating engine — no rows written by the task. This reuses the whole cluster
sidecar + `co_clustered_value_names` auto-share machinery, and inherits per-run scoping
([[project_cluster_pop_scoping]]): a region plot MUST resolve its value_name from the run suffix, not
the active segmentation.

### Decision 6 — the cross-poptype query is a Julia `pop_df` join on `label`

`region_membership` / `region_enrichment` are **Julia** functions built on the existing `pop_df`
accessor. Because region labels live as `regions.{suffix}` obs on the same label-keyed table, "which
cells of poptype X are in region Y?" is a `pop_df(pop_type=X)` ⟕ region-column join on
`(uID, value_name, label)` — the "universal join contract" every legacy vignette used
(`spatialDT ⟕ popDT`, stamp `pop.from`/`pop.to`, group-by). This is why membership resolution is Julia,
not Python: it must compose with gating filters across poptypes. Signatures:

```julia
region_membership(img; query_pop=("flow","cd8+cd29+"), regions=("region", ["r1","r2"]))
region_enrichment(img; region=("region","arrest_zone"),
                  query_pops=[("clust","Arrested"),("flow","cd4+"),("live","tcells/tracked")])
```

Both return **flat, MCP-friendly tables** (Decision 9), not matrices.

**Built (2026-11-19) — the "how many of type X in region Y" readout.** Not a join: both labels sit on
the same cell row, so it is a crosstab of `pop` × `regions.{suffix}`. One count grid, read four ways
(CytoMAP region heatmap, Stoltzfus 2020 doi:10.1016/j.celrep.2020.107523; CN composition + enrichment,
Schürch 2020 doi:10.1016/j.cell.2020.07.005 and Hickey 2023 doi:10.1038/s41586-023-05915-x): % of region,
% of population, log2 enrichment, counts. It is the heatmap's `composition` matrix mode
(`_composition_matrix`, plot_data.jl) behind the **Region composition** plot (`region_composition.json`:
heatmap + stacked/box per image), and the SAME call fills `composition` on MCP `get_region_clusters`
(`ai/spatial.jl`). Margins are over the selected populations. Region density (cells per mm² of region) is built:
*Show* → cells per mm² of region, the area from a tissue outline run's Voronoi tiling
(`region_area.jl`, docs/PLOTS.md → *composition*). `region_membership`/`region_enrichment` stay REPL helpers.

### Decision 7 — temporal handling is a user parameter (`perTimepoint`)

Carried from legacy `cellRegions.json`: `perTimepoint` (default off). Off → aggregate all timepoints
into one graph (region defined across the timecourse). On → build a graph per timepoint, composition
per (cell, t). Behaviour regions (Phase 7) default to **aggregated-across-time** composition of the
behaviour-cluster distribution, since a "zone" is a persistent territory; per-timepoint offered for
transition analysis. `centroid_t` is excluded from the distance space either way.

**Amended — default is now ON** (`cellNeighbours` and `detectAggregates`). A graph (or DBSCAN) pooled
across frames is not a time-aggregated composition: it links a cell to where its neighbours were, and
to itself, in other frames, so a slow track reads as a neighbourhood or an aggregate. Pooling stays as
an explicit opt-in. A time-aggregated zone should aggregate per-frame compositions, not pool centroids.

### Decision 8 — storage of the four data objects

1. **Neighbour graph** → squidpy's native `obsp` (`spatial_connectivities`/`spatial_distances`) in a
   **new** per-image/value_name graph file `{vn}.spatial.h5ad` (file *creation* is the sanctioned
   Python-task exception; the graph is not appended to the cell table). Path registered like the
   legacy `imNeighboursFilepath`.
2. **Composition vectors** → **not persisted by default** (recomputed; cheap Julia assembly). Optionally
   cached in the spatial file's `obsm` when the user wants reuse.
3. **Region labels** → `regions.{suffix}` obs in the segmentation labelProps h5ad (Decision 5).
4. **Contact / distance / aggregate measures** → obs columns on the cell table, reproducing the legacy
   naming schema exactly: `<popType>.cell.contact#<targetPop>` (bool), `.min_distance#<targetPop>`,
   `.contact_id#<targetPop>`, and `<popType>.cell.is.aggregate` (Decision 10).

### Decision 9 — every readout is MCP-accessible as a flat table

New `GET /api/analysis/spatial` (backed by `app/src/ai/spatial.jl`) + two MCP tools splitting the
route's two slices — `get_region_clusters` (niches) + `get_contact_stats` (pairwise co-localisation);
mirror `get_cluster_summary` (route → `client.py` `ALLOWED_ROUTES` + method → `@_tool`). Output
format is **flat, interpretable rows** — `population_pair → mean_distance → z_score → p_value`,
`population × region → frequency`, `population_pair → pearson_r` — never raw matrices. This is a
from-the-start design constraint on every analysis function's stored output, not a retrofit.

### Decision 10 — "aggregate" terminology, not "cluster"

Spatially-grouped same-type cells are **aggregates**, to avoid collision with the `clust` poptype.
Functions `detect_aggregates` / `aggregate_size`; obs `<popType>.cell.is.aggregate`; pop names
`"aggregated"`/`"non-aggregated"`; module labels, QC and lab-log entries all use "aggregate."
Detection: DBSCAN on centroids (`sklearn.cluster.DBSCAN`, legacy `cellClusters`) + a mesh-proximity
variant (trimesh surface distance → connected components) for large objects (legacy `cellClustersMeshes`).

### Decision 11 — mesh contact keeps trimesh; generate on the fly; pre-filter with the neighbour graph

Mesh contact/containment (legacy `cell_contacts_mesh.py`, `cell_clusters_mesh.py`) stays on **trimesh**
— consistency with the existing 3D object-measurement step (same mesh objects), and geometry stays in
Python (the architecture boundary). The legacy's two pain points (slow collision sweep, required saving
meshes) are addressed by *how* it's used, not by switching engines (the maintainer raised this 2026-07-20):

1. **Do not persist meshes at segmentation.** Generate on the fly. Two tiers:
   - *Fast/default:* bbox / convex-hull approx meshes from the measure step's existing `bbox_*` columns
     (`morpho_utils.df_to_meshes`) — cheap, no disk.
   - *Accurate/opt-in:* true surface meshes (marching-cubes on the label submask) built **only for the
     candidate cells**, cached in the task-run dir (never the permanent object) if reused.
   Drop the legacy `saveMeshes` path — persisted per-cell surfaces are storage-heavy and go stale on
   re-segmentation.
2. **Candidate pre-filter is the real speedup.** Contacts need exact mesh distance only for pairs that
   are already spatial neighbours. Reuse the Phase 2 neighbour graph (or a centroid kNN) to get candidate
   pairs → O(edges), not O(N²) collision. This is orthogonal to trimesh-vs-Julia and does most of the work.
3. **Parallelise across timepoints** for live imaging (each frame independent; trimesh/fcl releases the
   GIL) — the second lever if the pre-filter isn't enough.

**ImplicitBVH.jl stays parked** (this decision is the record): a new Julia geometry dep against the
Python-owns-geometry boundary, justified only if — *after* the pre-filter — mesh distance is still the
measured bottleneck on large PhenoCycler volumes. Measure first.

### Decision 13 — cohort batch integration via Harmony — REMOVED (2026-07-21)

**Batch integration was tried and dropped.** It was briefly implemented as an optional `batch_key` in
the shared `find_populations` engine (Harmony via `harmonypy`, PCA→`run_harmony`), exposed on
`clustRegions` as an `integrateBatch` param. It has been **removed entirely** — the `batch_key` param,
the `integrateBatch` option, the `harmonypy` dependency and the test are all gone. Two reasons:

1. **It doesn't work on this modality.** Harmony is a scRNA-seq batch-correction method; we'd tried it
   on imaging-derived data before and it doesn't give useful cross-sample alignment here.
2. **It was the sole cause of a class of macOS crashes.** `harmonypy ≥0.2` is built on PyTorch, and it
   was the only thing pulling `torch` into the clustering subprocess. That put `torch` and `numba`
   (pynndescent, via `sc.pp.neighbors`) in one process → duplicate-OpenMP SIGSEGV on macOS-arm64
   (and a torch-MPS segfault before that). Removing Harmony removes `torch` from the clustering
   process and the whole problem — no env flags, no version pins.

Clustering now always runs over the raw feature matrix (`use_rep="X"`). If cross-cohort comparability
is revisited, use a method suited to protein-imaging composition, not Harmony.

**NicheCompass dismissed for direct import (2026-07-20):** its niche model is *signalling*-based
(ligand-receptor gene programs, a graph-attention VAE) and needs spatial *transcriptomics*; not
demonstrated on protein/antibody imaging (CODEX/IMC), which is Cecelia's core. Heavy deps (torch-geometric
+ gene-program DBs) cut against the Python-boundary stance. It benchmarks *against* the composition-based
camp (CellCharter/GraphST) — which is what Cecelia does, and the modality-appropriate choice here. Only
the cohort-integration idea was worth taking (this Decision). Revisit NicheCompass/CellCharter only if
Cecelia invests in spatial-transcriptomics niches (the `stomics` vignette).

### Decision 14 — clean population selection: `accepts` allow-list + grouped UI + aggregated pop (2026-07-20)

The `popSelection` widget muddles all poptypes into one flat chip strip (and discards the `popType` the
backend already sends). With flow/live/clust/trackclust/region now all live, this is confusing — and
region-clustering basis must accept BOTH cells and tracks (gated + clustered + region). Redesign
(the maintainer's calls):

1. **A function declares an explicit poptype allow-list** — `popSelection` params carry
   `accepts: [...]` (e.g. `["flow","live","clust","region"]`; region basis adds `"track","trackclust"`).
   The function states exactly what it takes; supersedes the coarse `popScope` (kept back-compatible).
   Matches the R per-widget popType / `showAll`.
2. **Grouped, labelled selection (universal)** — each population option gains `granularity` (cell/track)
   + `category` (gated / clustered / region / tracked / aggregated), derived backend-side from
   `pop_type`+`is_track_pop`. The chip UI groups under headers (*Cells · Gated*, *Cells · Clustered*,
   *Cells · Regions*, *Tracks · Gated*, *Tracks · Clustered*). Applies to every popSelection.
3. **Aggregated cells → a reusable population** — `detectAggregates`/`aggregatesMeshes` write the
   `<popType>.cell.is.aggregate` column AND auto-define an "aggregated" filtered pop (filter on that
   column, `> 0`) under the input pop, so it flows into any downstream `popSelection` — the R
   lazy-predicate model (`filterMeasure`/`filterFun`/`filterValues`, resolved at read by `pop_df`),
   auto-created from the cutoff rather than hand-defined.

Build: backend enumeration by explicit poptype list + category/granularity tags + API `accepts` param
(testable) → aggregated-pop auto-creation (testable) → frontend grouped renderer + `accepts` (typecheck)
→ migrate task JSONs to `accepts`. `popScope` stays working through the transition.

**BUILT** (commit 5297a75): `pop_category`, `population_accept_groups` (+ `population_scope_groups` shim),
`ensure_filter_pop!`, `AGGREGATED_POP_NAME`; detectAggregates/aggregatesMeshes auto-create `_aggregated`;
`/api/plots/populations?accepts=` + granularity/category on every path; frontend `popGroups.ts` grouped
picker. Julia 1464, vitest 255. `clustRegions` accepts cells only for now — the track basis lands with
behaviour regions (Phase 8 backend, when a track basis is verified).

### Decision 15 — filter populations live in the existing PopulationManager (no separate manager)

The maintainer's call after weighing a separate "Filter Manager": **one manager, not two.** If storage is
unified (a filter pop is just a `Population` in the per-poptype sidecar, resolved by `pop_df` like a
gate — `ensure_filter_pop!` is the programmatic primitive), a second manager is only a filtered *view*
behind an artificial boundary. So: add a **"New filter population"** affordance to the existing
per-poptype `PopulationManager` (reused CRUD: `pop/add`·`update`·`delete`), and make that manager
**embeddable** on other module pages for reach. Muddling (gates vs filters mixed for flow/track) is a
**presentation** concern — badge/group filters distinctly in the list — not an architecture one.
- **Compound filter** (the one model change): `Population` filter gains an optional AND-ed
  `conditions: [{measure, fun, values}]` (back-compatible with single measure/fun/values); `pop_df`
  evaluates all. Reproduces the old `populationUI.R` multi-condition-in-one-pop (up to 12 rows).
- **Colour + all pop attributes apply** (a filter pop is a Population): user-picked colour (palette
  default, not the old random), `show`, label overrides — nothing special-cased.
- Filter on ANY obs measure (cluster/region/aggregate/intensity/speed/HMM…) for ANY poptype — the R
  `filterMeasure/filterFun/filterValues` lazy-predicate model. The maintainer: "old app filtered TRUE/FALSE —
  reference not gospel"; kept measure-agnostic (`> 0` is just the flag case).
LAST priority (task #10). See CD8→aggregate→CD69 workflow: chain composes parent∩child, no muddle.

**BUILT** (branch feat/filter-pop-gui): `Population.filter_conditions` (AND-ed, back-compat) + recompute!
eval + to_tree/from_tree round-trip; `pop/add`·`pop/update` accept `filter.conditions`; gating store
`addFilterPop`/`updateFilterPop` + `obsColumns`; PopulationManager "New filter population" form (name,
parent, colour, N conditions on any obs/var measure) + a filter badge distinguishing filter pops from
hand-drawn gates. Pure form logic in `utils/filterPopForm.ts`. Julia 1478, vitest 268.

### Decision 16 — Spatial Analysis plots: CytoMAP parity for the Gerner lab

The maintainer: "take CytoMAP as inspiration; provide at least similar plots for Gerner people." The Spatial
Analysis + Region Clustering pages need a plot canvas (currently none). Plan, reusing the existing
registry + `SummaryCanvas`/cluster-heatmap framework (docs/PLOTS.md — NOT a bespoke panel):
1. **Region composition heatmap** (CytoMAP signature): region × basis-population mean composition —
   "what each region is made of." ENABLER: save the composition vectors as obs columns in clustRegions
   so the EXISTING cluster-heatmap plot (cluster/region × measures) renders it directly. (verifiable)
2. **Cell-type contact heatmap** (CODEX log-odds, `spatialStats/{suffix}.json`): pop × pop association/
   avoidance. Needs a small data route reading the sidecar → a matrix plot. This is the lean, clustered-
   adjacency form of the "round network connection plot" (CODEX Fig 6); a chord/network view is a
   deferred second option (propose).
3. **Region abundance + per-cell spatial measures** (composition, `is.aggregate`, region) via the
   existing summary family once the composition obs columns exist.
4. **Region UMAP** already produced (`obsm['X_umap.{suffix}']`) — reuse the cluster UMAP canvas.
Mount `SummaryCanvas` on both module pages. Task #6.

**AUDIT (2026-07-30) — what Decision 16 actually shipped.** Item 1 (composition heatmap) had its
ENABLER written but never rendered: the clustfeatures sidecar recorded the basis POP NAMES while the
Python runner wrote `spatial.comp.{sanitised}.{suffix}` columns, so the heatmap requested columns that
did not exist and 400'd. Fixed by making Julia the single namer (`_comp_col`, passed to Python as
`compCols` AND recorded in the sidecar) plus a `labels` map so rows still display as population names.
Item 4 (region UMAP) 500'd twice over: `api_plots_cluster_map` hardcoded `clusters.{suffix}` (so region codes
were never found) and its missing-column fallback called `nrow`, which is not imported in `api/src` at
all. Item 3 was never built — there was **no** `clustRegions` plot definition, so the region page's
summary canvas said "No plot types available for this module yet"; added
`population_summary_region.json`. The region run list + region-ID universe were empty for the same
hardcoded-prefix reason (`_cluster_suffixes`, `_cluster_ids`), which is why a run named `immune` showed
as `default` and no region population could be defined at all.

**STILL OPEN on item 2 (interaction heatmap) — hosting.** `SpatialContactHeatmap.vue` +
`GET /api/plots/contact_matrix` violate `docs/PLOTS.md` → *Hosting — ONE way* on both counts (a bespoke
component AND a bespoke route), so it cannot be duplicated, arranged, exported by the standard path, or
placed on the Analysis board. But the documented escape hatch — "a new data source is a new `popType` in
`pop_df`" — does not fit: `pop_df` returns per-cell/per-track rows and an interaction matrix is
per-population-PAIR. Needs a decision (see docs/TODO.md).

**BUILT — Phase 7 (napari region colouring, d4c8ab9):** region toggle in the viewer overlay row;
`resolve_pops`/`show_populations` were already generic over pop_type.
**BUILT — Phase 8 (behaviour regions, e4cc6da):** `clustRegions` `perTimepoint` → per-frame
block-diagonal neighbourhood graph (`build_block_diagonal_graph`); regions vary over time. test-py 97.

### Decision 17 — aggregate runs are NAMED, and find single cells and events too (2026-11-09)

The maintainer's ask: find dying-cell debris on a fragment segmentation inside the app, not in scripts —
a naked nucleus alone, a loose clump of 4–5 membrane fragments, a nucleus fragment with membrane
fragments around it — and compare those scenarios on one segmentation. Before this an aggregate run was
a singleton per (segmentation, pop type): a second run overwrote the first.

1. **Named runs.** Both routes take `aggregateName` (`valueNameInput`, namespace `obsCols`), so each
   run's params are banked and restored under its name like a cluster suffix (`task_params_name`,
   TaskRunner `onParamCommit`). Columns are `<pt>.cell.<kind>#<name>` — the contacts' `#` run separator,
   so `aggregate.id#…` / `aggregate.event_id#…` stay id-like to the measure picker. Columns without
   `#<name>` predate this and list/delete as the unnamed run. Pops are `_aggregated_<name>` /
   `_isolated_<name>`; QC is keyed `<vn>.<name>` as HMM's is. The runs list has one row per name.
2. **Points route only** gains the scenario options (the mesh route takes the name and nothing else —
   its grouping lives in Python, and nothing has asked for it there):
   - **Max cells** — a ceiling (0 = none), for loose clumps rather than big aggregates.
   - **Exclude near a population** — cells within *d* µm of it (an intact cell) join no group and are
     never isolated. They still count as company when judging isolation.
   - **Isolated** — `is.isolated#<name>`: no other selected cell within the neighbourhood, its own
     population. A single naked nucleus is `nuc` run beside `mem` + `nucmem`, read from `nuc/_isolated_<name>`.
   - **Link across frames** (opt-in) — aggregates (at their members' mean) and isolated cells become
     EVENTS linked frame to frame (greedy nearest, one event per track per frame, max gap / max step):
     `aggregate.event_id#`, `aggregate.frames#` (how long it lasted).
   - **Preceded by** — `aggregate.preceded#`: the share of the look-back frames in which the chosen
     population lay near where the event began ("an intact cell was here before the debris"). This was
     the discriminating test in the scripted analysis: it cut 345 persistent naked-nucleus tracks to 50.
3. **Into Find ROIs.** The run's populations feed *Find ROIs* with *Group by* =
   `aggregate.event_id#<name>` and *Rank by* = `aggregate.preceded#<name>`: one ROI per event, for
   review in the viewer (ROI_TRIAGE_PLAN Decision 11). The whole debris search is two GUI tasks.
4. **Defaults leave results as they were** except for the names: linking off, no exclusion, no cap.
   Pure steps live in `tasks/spatialAnalysis/aggregate_runs.jl`, unit-tested without an image.

Found while building it: `ensure_filter_pop!` compared the task's segmentation-prefixed pop refs
(`"T/qc"`) with map paths (`"/qc"`), so no run started from the app ever created its `_aggregated`
population. It now resolves the ref first.

### Decision 12 — two module pages, both REPL-runnable

**Spatial Analysis** and **Region Clustering** are separate first-class pages (like segment/track/gate),
each = `ModuleLayout` + `ImageTable` + `TaskRunner(useTaskDefs)` + registry-driven plot canvas. All
task `_run_task` functions run headless from the REPL/tests with no API/Vue (sink-agnostic callbacks).
Spatial Analysis population selectors show **all poptypes** (`flow`/`clust`/`live`/`region`/`branch`).

---

## CytoMAP parity assessment (per readout)

| CytoMAP readout | squidpy? | Plan |
|---|---|---|
| Per-cell / cell-centered neighbourhood | `sq.gr.spatial_neighbors` (radius/kNN/Delaunay) | **squidpy** (Phase 2) |
| Raster-window composition matrix | none | **custom** grid-bin + count (Phase 6, optional) |
| Neighbourhood composition vector | none | **Julia** assembly on squidpy edges (Phase 3, Decision 3) |
| SOM region definition (1-D chain, DB-index NR) | none | **minisom** opt-in; Leiden/k-means default (Phase 4, Decision 4) |
| Pearson-r density co-localization heatmap | no (different stat) | **custom** `np.corrcoef` over composition (Phase 5) |
| Spatial association / null | **stronger** (`nhood_enrichment`, `co_occurrence`, `ripley`, Moran's I) | **squidpy** (Phase 5); RDP not ported as a test |
| Positional remapping (region-colored dots) | `sq.pl.spatial_scatter` (trivial) | interactive **PositionalScatterView** + napari points (Phase 5/8) |
| Region adjacency (% shared-border force graph) | `interaction_matrix` approximates | **custom** border-% metric + network overlay (Phase 8) |
| Per-region population frequency | none (one-line groupby) | **Region composition** plot — heatmap `composition` mode (built 2026-11-19) |
| UMAP of composition colored by region | (scanpy umap) | reuse `X_umap.{suffix}` + `ClusterMapView` (Phase 4) |

---

## Canonical questions the module must answer natively (from vignettes)

Every one reduces to the **join contract** (squidpy edges ⟕ `pop_df`, group-by) + a stored measure:

1. Pairwise population/cluster spatial-interaction frequency ("who neighbours whom") — join + group-by.
2. Neighbourhood composition around a specific population ("what surrounds cell X") — per-source group-by.
3. Contact fraction between two pops with distance threshold — `cellContacts`/`cellContactsMeshes`.
4. Distance to a structure/region/border — leading-edge (spatstat→shapely/scikit-image), branch kNN, min-distance.
   **Composition around a structure: BUILT** — `spatialAnalysis.proximityProfile` (population share per
   distance band vs the image, from the nearest structure cell; idea from SPACEc's patch proximity
   analysis, Tan et al. 2025). Per-cell distance is `cellContacts`. A true border / leading-edge distance
   (outline geometry rather than nearest cell) is still open.
5. Region detection = neighbourhood-composition clustering ("i-niches") — the Region Clustering page.
6. Region membership ("what fraction of pop X lives in region R") — cross-poptype query (Decision 6).
7. Spatial-association significance ("≥1 B neighbour vs chance") — squidpy `nhood_enrichment` + binary test.
8. Spatial entropy/mixing gradient at increasing radii — squidpy `co_occurrence`/`ripley` (replaces SPIAT).
9. Population density per area/volume — **built**, not from a hull: per region, the Voronoi tiling of the
   cells cut to a tissue outline run (`region_areas`, `app/src/plotting/region_area.jl`); per distance band,
   `proximity_band_areas` (Proximity profile).

Contact-column naming schema to reproduce: `<popType>.cell.contact#<pop>`, `.min_distance#<pop>`,
`.contact_id#<pop>`. `branch` (structures) is a first-class cross-query poptype alongside flow/clust/live/region.

---

## `region` poptype — Julia touchpoints (from the integration map)

Add `"region"` at (all in `app/src/gating/population_manager.jl` unless noted):
1. `POP_TREE_SUFFIX` → `"region" => "__region"`.
2. `_is_cluster_pop_type` → include `"region"` (reuse cluster expansion / borrow / auto-share).
3. `is_track_pop` → `false` for region (per-cell), unless a track-scoped behaviour region.
4. `scope_pop_types` → add to the `"cells"` branch (feeds the module popSelection picker).
5. `pop_df` → handled by the cluster-filter branch once (2) applies; add a bespoke branch only if a
   distinct data source is needed.
6. `app/src/ai/observer_summary.jl` `_OBSERVER_POP_TYPES`, `ai/lineage.jl`, `ai/measures.jl` — add for MCP/summary coverage.
7. `lab_log_context.jl` `_category_of_pop_type` — categorize under "Spatial".
- **Frontend:** `popType` is a plain string (no strict union) — runtime keys work; extend the two local
  literals in `cluster/ClusterPlots.vue` + `clusterHeatmapBody.ts`, and `utils/overlayLayers.ts` points list.
- **API** (`api/src/gating_api.jl`, not Revise-tracked — restart): region resolves like `clust`, no change
  beyond confirming default fallbacks.

---

## Build order (phased, independently shippable)

**Phase 0 — Attribution + deps. ✅ DONE (2026-07-20).** THIRD_PARTY.md CytoMAP entry (MIT; Stoltzfus
et al. 2020, DOI 10.1016/j.celrep.2020.107523) + squidpy row added. `squidpy 1.8.3` added via
`pixi add --pypi squidpy` (numpy held at 2.0.2; conda route breaks the cellpose pin). sklearn/numba/
statsmodels/networkx confirmed already present via scanpy.

**Phase 1 — `region` poptype plumbing. ✅ DONE (2026-07-20).** Generalised the cluster-pop machinery so
`region` rides it with a `regions.{suffix}` prefix — **no duplicated logic** (new `_cluster_measure_prefix`
is the single prefix decision). Touched: `population_manager.jl` (`POP_TREE_SUFFIX`, `_is_cluster_pop_type`,
`_referenced_cluster_suffixes`, `_expand_cluster_pops`, `scope_pop_types`), `track_props.jl`
(`_is_categorical_col` name-rule), `plot_data.jl` (`_cluster_matrix_suffix`), `ai/observer_summary.jl`
(`_OBSERVER_POP_TYPES`), `lab_log_context.jl` (`_category_of_pop_type`). `lineage.jl`/`measures.jl` needed
**no** change (cluster-family already excluded / already generic — deliberately not adding region where
clust isn't). Tests added (region pop membership, round-trip, referenced-suffixes, categorical name-rule,
matrix-suffix, auto-share + expand across co-clustered vns); full `test-pkg` suite green (1268 pass).
Frontend literals (`ClusterPlots.vue`, `clusterHeatmapBody.ts`, `overlayLayers.ts`) deferred to the phases
that render region plots/napari (4/5/7). No central pop-type enum needed extending; gating engine filter
membership is already column-generic.

**Phase 2 — Neighbour graph (shared substrate). ✅ DONE + validated end-to-end (2026-07-30).**
REBUILT per Decision 17 — the graph is now pop-agnostic, persisted to `spatialGraph/{suffix}.h5ad`, and
is a REQUIRED input to `neighbourStats` + `clustRegions` (which no longer build graphs). Verified on
project 4kS67f (LUkCpP + k3Tx90): graphs over all B+T cells (9473 / 16239 nodes, mean degree ~14.6),
consumed by both downstream tasks. `img_spatial_graph_path`/`_suffixes` are the image-owned accessors;
`spatialGraphs` on the image payload feeds a `valueNameSelection` graph picker, so no new widget.
*Superseded description of the original attempt:* `spatialAnalysis.cellNeighbours` (image-scope): Julia handler `cellNeighbours.jl` (resolves
value_name + optional pop subset via `pop_df` + physical sizes) + `cell_neighbours_run.py` via `run_py`
(squidpy `spatial_neighbors` delaunay/knn/radius; scales pixel centroids → µm; writes `{vn}.spatial.h5ad`)
+ `cellNeighbours.json`. Registered (`Cecelia.jl` include, `task_registry.jl` `_spec_path`+`_fun_name_map`,
exported). QC: pure `_neighbours_qc_findings` (no-cells / no-edges / >50%-isolated) + metrics
(nCells/nEdges/meanDegree) + `COHORT_METRICS`. Reuses `_str_list` from clustPops (module-visible, not
re-defined). Tests: param validation (range enforcement — note `int` enforces min/max, `integer` does
NOT) + QC-helper unit tests; suite green (1278 pass). **Not yet run against real image data** (needs a
live squidpy run + fixture); frontend module page is Phase 5.

**Phase 3+4 — Composition vector + region clustering. ✅ DONE backend, validated end-to-end
(2026-07-20).** Unified into the `clustRegions.cluster` task (set-scope, like clustPops). The graph
obsp is Python-native, so composition is computed Python-side, but **membership stays Julia**: the
handler resolves the basis via `pop_df` and assigns each pooled cell a **(value_name, pop) basis code**
(keying on the pair, so B/qc vs T/qc are distinct across segmentations — found during validation).
`cluster_run.py` pools each image's basis cells across segmentations into **one combined graph** (a B
cell and a nearby T cell are neighbours across segmentations), computes composition via shared
`spatial_utils.neighbourhood_composition` (`freq = n/sum(n)`), pools across the set, clusters (Leiden
via `find_populations` with `axis="NONE"`, or k-means), and writes `regions.{suffix}` + `X_umap.{suffix}`
via `split_back_and_write(col_prefix="regions")` — **generalised, not forked** (the maintainer's ask). Shared
`spatial_utils.build_spatial_graph` used by both cellNeighbours and this (one squidpy entry point).
Registered + QC + COHORT_METRICS. Tests: Julia param/dispatch, Python composition unit tests (pure).
**Validated on XcPcu8** (project 4kS67f, images LUkCpP+k3Tx90, B/T basis): 1966 cells pooled →
`regions.btregions` written to all 4 segments, readable as categorical, UMAP present.
- ⚠️ **Over-segmentation with a tiny basis:** 2 basis pops → ~1-D composition → Leiden at res 1.0 made
  49 regions. Real usage has many cell types; small-basis runs want k-means (fixed k) or low resolution.
  Consider a QC finding for "regions ≫ basis dimensionality". *(Follow-up, not blocking.)*
- **Still deferred:** SOM method (minisom), `perTimepoint` temporal composition (Decision 7 — Phase 8),
  the Region Clustering **module page** (Vue) + route/nav (Phase 5 with the spatial page), region plots.

**Phase 5 — Spatial Analysis functions + stats + page.** Contacts (`cellContacts` kNN, `cellContactsMeshes`
trimesh), aggregate detection (Decision 10), distance-to-structure/leading-edge, squidpy stats
(`nhood_enrichment`/`co_occurrence`/`ripley`/Moran's I), Pearson-r co-localization. Spatial Analysis
module page (all poptypes as inputs). Summary/interactive/cluster-panel plots via registries
([[feedback_use_existing_framework]]): per-region frequency bar, composition heatmap, region UMAP,
positional scatter, co-localization heatmap.

**Phase 6 — Cross-poptype query + MCP.** `region_membership`/`region_enrichment` (Julia, flat tables).
`/api/analysis/spatial` + `ai/spatial.jl` + MCP `get_region_clusters` / `get_contact_stats`. (Optional: raster-window parity mode,
Decision 2.)

**Phase 7 — Viewer region visualization.** Region-colored points (reuse `show_populations`/`resolve_pops`,
scale+units), region-fill via `colour_labels` on `regions.{suffix}`, region-adjacency network overlay
(new; scope carefully). [[feedback_napari_layer_units]] applies.

**Phase 8 — Live-imaging behaviour regions.** Composition basis = spatial distribution of HMM behaviour
clusters (`clust`); aggregated-across-time default (Decision 7). Scoped separately so it never delays
static-image support (prompt constraint).

**Phase 8b — behaviour regions per track and in fixed windows (2026-11-19).** Why: on a T cell set
(16 movies, 6 behaviour groups, 50 µm per-frame radius graph, mean degree 12.4) per-frame regions came out
as one ball on the UMAP — each cell-frame is clustered separately, so a track's region churns frame to
frame, and nothing aggregates over time as Decision 7 asked. The maintainer's 2021 review (Schienstock &
Mueller, *Immunol Rev*, doi:10.1111/imr.13038, §4.5) names the two region definitions CytoMAP offers —
the image "tiled into overlapping squares", or a circle/sphere around each cell — and proposes defining
behaviour over time in different areas. Mockup: the *Behaviour Regions Plan* artifact.

- **The pooling follows the graph** (`clustRegions/graph.jl`): `region_graph_kind` reads the picked
  graph (window / cell per frame / cell over all frames); one rule, `region_pooling_problem`, names
  the kind on the form (re-asked when the graph changes) and refuses a mismatch at Run.
- **A — "Neighbourhood over: whole track"** (`clustRegions` `pooling = "track"`, default `"frame"`).
  Neighbour COUNTS are summed over a track's frames and only then normalised
  (`spatial_utils.neighbourhood_counts` → `sum_rows_by_group` → `normalise_counts`), so a frame with one
  neighbour doesn't weigh as much as one with twenty. Tracks are clustered (one UMAP point per track: the
  point sits on the track's first cell, the rest NaN, which the cluster map drops); every cell takes its
  track's region and composition. Untracked cells get no region. Refused on a graph pooled over frames.
  **BUILT** (`feat/behaviour-regions`).
- **B1 — "Fixed windows" graph method** (`cellNeighbours`). Overlapping SQUARE windows of side S on a
  grid of step S/2 over the field of view (CytoMAP raster scan, 50% overlap); a cell belongs to the tile
  (S/2 square) it sits in, i.e. the nearest window centre. Columns through Z unless the cells span two
  windows in Z (the T cell movies, 55 µm, are columns at S = 50); a set whose images disagree is refused. The graph file stores the grid (origin, tile, S)
  and each node's tile per frame, beside the cell-to-cell graphs, so the window definition stays in the
  one graph task (Decision 17). `clustRegions` on a window graph clusters WINDOWS — counted over the whole
  movie (default: a region is a place) or per frame — with the window's cell count as an extra density
  column so empty windows form their own region; cells take their tile's region (now *Nearest window*;
  the default *Blended* interpolates the windows around each cell and votes its region —
  [`REGION_WINDOWS_PLAN.md`](REGION_WINDOWS_PLAN.md)). Sizes: 50 µm windows on
  a 266 × 265 µm field = 25 µm tiles, 11 × 11 = 121 per frame. Contact stats refuse a window graph.
  **BUILT** (`feat/behaviour-regions`): grid from the cells' extent starting at 0 µm (not the image's
  field of view — empty margins past the last cell are not windows); empty windows are dropped from the
  clustering (no cell takes its region from one), so the "empty" region waits for the map in B3 (there:
  a lattice point whose surrounding windows hold no cells draws as empty, not as a voted region); a
  window's UMAP point sits on one cell of its tile, so windows with no cell of their own don't show on it
  (with *Blended* cell regions also a window none of whose tile cells voted for its region:
  `windowsWithoutPoint` in the run's QC).
  The density column is cells per window PER FRAME (so movie length doesn't scale it) and per FULL
  window: an edge window, part outside the field, is divided by its inside fraction (`window_coverage`).
  Caveat: pooling over the movie assumes the tissue holds still — a drifting field blurs its map.
- **B2 — window graph on the image.** The tile borders as static lines on the graph-line path
  (`spatial_graph_lines.jl` → skeleton segments), so viewer and movie draw them alike (recording parity).
- **B3 — region map fill + one shared tile model.** A `TileGrid` (geometry, A1 names, legend, palette,
  one JSON shape) shared by the landscape (viewport frame, on-screen aid, not recorded) and the region
  map (tissue frame, recorded). NOT one shared SVG overlay: the two live in different coordinate frames
  and only one is recorded. Region fill = a 2D region raster through the region colouring path in
  viewer AND movie — under *Blended* cell regions sampled from the same classifier on a fine lattice
  (`vote_regions`), not painted per tile, or it repaints the tile grid over cells that no longer follow
  it (`REGION_WINDOWS_PLAN.md`); per-tile only for *Nearest window*; `get_region_map` MCP tool returns the landscape's tile JSON so `mark_tile` works on it.
  Open: whether the viewer/movie can draw a Z-flattened coarse raster without a new primitive.

---

## Constraints (from the prompt) — carried

- `region` is a dedicated poptype, shown in the population manager (Phase 1).
- All module functions REPL-runnable without API/Vue (Decision 12).
- squidpy evaluation done (Decision 1) before any spatial code.
- CytoMAP attribution on every derived function (Phase 0).
- Region labels in the population tree, same mechanism as clusters (Decision 5).
- Cross-poptype query is first-class (Decision 6), not an afterthought.
- Live-imaging extension scoped separately (Phase 8).

## Resolved (the maintainer, 2026-07-20)

- **squidpy dep weight** — non-issue; incremental cost is negligible (heavy tree already present via
  scanpy). Added via `pixi add --pypi squidpy` (v1.8.3; conda route breaks the cellpose numpy pin).
  Happy to move CytoMAP functions onto squidpy/scanpy. Not behind an optional extra.
- **Raster-window parity mode** — build it (Decision 2, Phase 6), sequenced after per-cell.
- **`regions.{suffix}` namespace** — confirmed; matches legacy behaviour (a cell label carried both a
  cluster and a region assignment).
