# Population manager & gating

> Status: **in progress**. Implementation plan (step-by-step) lives outside the repo at
> `~/.claude/plans/read-gating-integration-prompt-md-thorou-distributed-tulip.md`.
> This doc is the durable design reference; keep it current as steps land.

The **population manager** is the central abstraction for *all* population types — not a
gating module. Gating is one way to *define* a population; the manager, the unified
`pop_df` accessor, and the storage model are shared across types.

## Population types

| type | membership defined by | data source | stored sidecar |
|------|----------------------|-------------|----------------|
| `flow` | gates (rectangle, polygon, slice, quadrant) on cell measurements | gate strategy + H5AD | `gating/{vn}.json` |
| `live` | tracking (btrack links cells across time) + optional track-measure filters | H5AD `.obs` (`track_id`) | none (derived off `flow`) |
| `track` | gates on **per-track** properties (one point per track) | `track_props` (motility + on-read aggregates) | `gating/{vn}__tracks.json` |
| `clust` | a filter on the **cell** cluster column (`filter_fun="in"` over `clusters.{suffix}`) | cell H5AD `.obs` column (clustPops) | `gating/{vn}__clust.json` |
| `trackclust` | a filter on the **track** cluster column (`filter_fun="in"` over `clusters.{suffix}`) | per-track table `.obs` column (clustTracks) | `gating/{vn}__trackclust.json` |
| `region` | a filter on the **spatial region** column (`filter_fun="in"` over `regions.{suffix}`) | cell H5AD `.obs` column (clustRegions) | `gating/{vn}__region.json` |
| `branch` | filters on **per-branch** properties (typically `branch-type`) | branch sidecar `labelProps/{vn}__branch.h5ad` | `gating/{vn}__branch.json` |

**One registry.** The table above lives in code as `POP_TYPE_REGISTRY`
(`app/src/gating/popmanager/registry.jl`): per type its label, sidecar suffix, the map its pops live
in (`live` → `flow`), whether it is hand-drawn gating, a cluster filter (and on which column family),
its grain (cell / track / branch), picker category and whether it is a board track family. Every list
of pop types derives from it — `STORED_POP_TYPES` (every walk of an image's gating maps),
`GATING_POP_TYPES`, `CLUSTER_POP_TYPES`, `TRACK_FAMILY_POP_TYPES`, `POP_TYPE_PROBE_ORDER`,
`POP_TREE_SUFFIX`. The frontend reads the same rows from `frontend/src/plots/popTypeRegistry.json`
(`write_pop_type_registry_json()`; a test fails when it is stale) through `plots/popTypeRegistry.ts`
— a static import, because the predicates run in render paths that can't wait on a fetch. A
hand-written list of pop-type literals fails the `pop-type registry ratchet` (Julia, `ratchets.jl`)
and `utils/popTypeRegistry.test.ts` (TS); a deliberate subset or priority order carries
`POP-TYPES-OK: <reason>` on its line. Adding a type = a `PopType` value + a registry row.

All types share: a population tree (name, colour, path, parent, show), a `pop_df`
accessor returning a filtered `DataFrame` regardless of type, and membership that is
**derived**, never duplicated into the H5AD.

### Colouring by a categorical measure — `category_colours`

The one colour-choice rule for colouring anything (viewer points/tracks/masks, the UMAP, legends,
movies, behaviour cards) by a categorical column (`category_colours`, pure): **every value takes the
palette slot of its position among ALL the values**, sorted numbers-first (`category_sort_key`:
cluster 10 after 9). **A population never repaints a value** — a cluster keeps its cluster colour
even when a population is defined on it, so a population's colour and a cluster's colour are never
mistaken for one another, and turning a pop on or off never repaints a cluster (maintainer decision
2026-11-15, reverting #2196's "a claimed cluster takes its population's colour"). A population
contributes only its **name** to a colour-by legend (`pop_label_overrides`). **One exception — the
viewer's *Colour* pick (and the movie / its legend):** a cluster column (`clusters.*`) with cluster
populations draws those populations' colours, an id in none as "no value" — the run's colours by
name, as its names are, and only the populations of the column's own grain and segmentation
(`cluster_run_colours` → `cluster_pop_colours`, the payload's `valueColours`), so the dots and ribbons match the track-cluster
ribbons and the population-coloured mask (maintainer, 2026-12-10). The UMAP, plots and cards keep the
slot rule. Clusters, HMM states,
regions and any categorical measure resolve identically. The frontend twin is
`plots/categoryColours.ts` (`categoryColours`) — the viewer's colour-by and the UMAP use it; both
sides are checked against `share/category_colour_cases.json`. `POPULATION_PALETTE` equals
`population` in `frontend/src/plots/palettes.json` (12 colours, colour-blind safe to 8; pinned by `utils/cvd.test.ts`).

## Language boundaries (per `ARCHITECTURE.md`)

- **Julia owns gating** — gate evaluation, logicle transform, tree recompute, `pop_df`.
  **No Rust / no fourth language** (`ARCHITECTURE.md:191`).
- **Read = Julia** (`HDF5.jl`, native; the fluent reader is `app/src/label_props.jl`).
  **Write is split** (see `DATAMODEL.md`): Julia writes **numeric `obs` columns** natively via
  `save!` (`HDF5.jl`), but **cannot write `X`** — the feature matrix, `var`, and any new file are
  Python's job (a subprocess via `python_bin_path()` → `anndata.write_h5ad`), as are **categorical/
  string `obs`** columns (`write_categorical_obs`). So: obs measures → Julia; `X`/`var`/new-file +
  categoricals → Python.
- **Frontend = UI only**: it never transforms or evaluates gates (see Transforms).
- **Python** is a *consumer* of membership, not an evaluator (see Membership access).

## Transforms (the key model)

Gating plots use **logicle / biexponential** axes. Logicle is nonlinear, so a polygon
drawn on a logicle plot is a curve in raw space — point-in-polygon is not invariant under
the transform. Therefore (FlowJo/OMIQ/FlowKit convention, `ARCHITECTURE.md:247`):

- **Raw H5AD data stays raw and singular** — there is no transformed copy on disk. (The
  old flowWorkspace `GatingSet` kept a transformed data copy; that duplication is gone.)
- **Display**: read raw, apply the transform on the fly to position points.
- **Gate**: drawn on the logicle display → vertices stored in **transformed coordinates**,
  with the transform spec attached to the gate.
- **Membership**: to test a raw cell, apply the same transform to its raw value, then
  point-in-polygon in transformed space.

Transforms (`linear`, `log`, `asinh`, **`logicle`** — Parks 2006) are implemented
**once, in Julia**. The API serves *already-transformed* `Float32` coordinates + axis
tick positions to the browser, so the frontend stays transform-free.

### Data-derived transform parameters

The fixed defaults are a flow cytometer's — logicle `T = 262144`, asinh cofactor 150 — and on imaging
intensities in the tens they squeeze every cell into a sliver (logicle) or leave the axis effectively
linear (asinh). So a plot axis whose transform arrives at `plotmeta` **without** its parameters takes them
from the channel's own whole-segmentation data (`_auto_params`, `gating_api.jl`): logicle `T` = the
channel maximum (W/M/A unchanged), asinh cofactor = 1 % of its 99th percentile. A parameter the caller
sends wins (the single plot's cofactor box; an opened gate's own cofactor). `plotmeta` reports the full
spec as `xSpec`/`ySpec`/`zSpec`; the clients send exactly that to `plotdata` and stamp it on a gate drawn
or moved there, so dots, outlines and stored gates share one transform. A gate keeps the parameters it
was stored with until it is moved on a plot, which re-stores it in that plot's transform (outline and
membership move together) — membership never depends on the display alone.

### Auto-linearisation (range-based)

A non-linear transform exists to spread a wide dynamic range; on a **bounded / small-range**
measure — morphology like `solidity` ∈ [0,1] — it does the opposite and collapses every value into a
sliver (logicle is calibrated to `T≈262144`, so `1.0` maps a hair above `logicle(0)` → an empty/clipped
axis). So `plotmeta` (when the client sends `autoLinear=1`) computes `effective_transform` from the
**whole-dataset** raw extent (stable across populations) and **substitutes `linear`** when the requested
transform would map the data into < `COERCE_MIN_FRAC` (5%) of its display span (`transforms.jl`). It
returns the transform it actually used as `usedX`/`usedY`; the client keeps the user's *preferred*
transform, displays the effective one, marks the axis **amber**, and reverts automatically on a
compatible measure. `plotmeta` and `plotdata` therefore agree by construction (the client fetches points
with the effective transform). Membership is untouched — gates keep their own stored transform. Both
the single flow plot and the channel-pairs / gating-strategy montage opt in (`autoLinear=1`); the montage
decides per canonical pair and amber-flags its shared transform control when any tile is coerced.

### Gate outlines projected for display

A gate's geometry is stored in the transform it was **drawn** in. If the axis is later shown in a
different transform (a switched/auto-linearised scale), drawing the stored coordinates as-is puts the
outline nowhere near the dots — and the client has **no** transform math to fix it. So `plotmeta`
returns each displayed population's child-gate outlines **re-projected into the effective display
transform** (`project_gate`: stored → raw via `invert_transform` → display via `apply_transform`, per
axis; a rectangle stays a rectangle, polygon vertices map pointwise). The client renders them as-is.
Drawing/editing stamps the **effective** transform on the gate (the space it was drawn in), so
membership stays correct.

## Storage

Gating is a **per-segmentation sidecar**, keyed by `value_name`, colocated with the
matching labels + labelProps — `ccid.json` stays lean:

```
{proj}/1/{uid}/
  labels/       B.zarr      ← segmentation "B"
  labelProps/   B.h5ad      ← cell measurements
  gating/       B.json      ← gating strategy for segmentation "B"
```

`gating/{value_name}.json` holds the population tree: `{name, gate, transform, children:[…]}`.
Plain JSON — readable by Julia and Python. (This supersedes the earlier
`ARCHITECTURE.md:248` "gating in ccid.json" plan.)

**Gate history + content hashes** (`gating/popmanager/history.jl`). The sidecar is the CURRENT
strategy and is overwritten in place; what a population or a run was made with is kept beside it:

- **One writer.** Every gating write — the GUI routes, the MCP `add_gate` / `set_gate` / `delete_gate`
  routes, gate copy, tasks, the REPL, a label-set rename — goes through `save_pop_tree!`. When a write
  changes any population's DEFINITION, it first appends the previous state to
  `gating/{vn}[__type].history.jsonl` (one JSON per line, append-only, `append_jsonl!`):
  `{at, author, valueName, popType, kind, changes:[{kind, path, previousPath?, hash?, previousHash?}], previous}`.
  `author` is `author_stamp()`; `kind` is `add` / `delete` / `change` / `move` (a rename or re-parent,
  matched by uid), `edit` for a mix, `rename` for a label-set rename; `previous` is the whole prior tree
  (`null` on the first write). Colour, show and a uid backfill change no definition and record nothing.
  GUI gate edits are not tasks, so this file — not the run log — is their record.
- **Content hash.** `pop_gate_hashes(m)` → 16 hex chars of a SHA-256 per population over its gate
  definition: its gate / filter / boolean record, its parent's hash (so moving a parent gate changes
  every hash below it), the hashes of a boolean's terms, for a "mostly <child>" population the hashes of
  the sub-populations its tracks are called among and the threshold, and — for a gate on a position axis — the map's
  `spatial_unit`. Name, path, uid, colour and author stamps are not in it — a rename keeps the hash, a
  copy of the gate onto another image has the same hash. It names the GATE, not the data: a
  re-segmentation or a corrected pixel size changes the cells under the same hash.
- **Runs record it.** The scheduler stamps the run-log entry's `gates` — `{valueName, path, hash,
  popType?}` for every gated population the run reads through any population picker (`run_gates`; a
  track analysis on `B/qc/_tracked` records the cell gate `/qc`, a track gate carries `popType:
  "track"`; a population whose share Cluster tracks uses, `popfrac:/qc/fast`, counts too) — so a run is tied to the exact gate. `gate_state_for_hash(task_dir, vn, hash)` finds that gate in the sidecar or
  its history.
- Absent history (projects from before it) = unknown; readers that list `gating/*.json` never see the
  `.jsonl`. No UI browses the history yet.

**`authored_labels_version` is always `v1` — not a bug.** `save_pop_tree!(m, img)` stamps
`resolve_version(img, :label_props, vn)`, the labels vN current at save. Segmentation and measurement
overwrite their label set in place by design (only the pixel writers mint a `vN` under
`keep_previous_version()`), so a label set never gets a `v2` and the breadcrumb (and its drift banner,
`docs/todo/VN_VERSIONING_PLAN.md` → P3b) never moves. It still works for a hand-versioned label set.
Which segmentation run a gate was drawn on is not recorded on the gate; the run log's `replaces` says
when a label set was overwritten.

**`createdBy` — a gate Claude proposed.** A population added through Claude (`add_gate` on either MCP
server → `POST /api/gating/pop/add-gate`, `add_boolean_pop` → `POST /api/gating/pop/add-boolean` for a
combination, `add_filter_pop` → `POST /api/gating/pop/add-filter` for a filter population, or
`add_cluster_pops` → `POST /api/gating/pop/add-cluster-pops` for a run's cluster populations) carries `createdBy` = `author_stamp()` (`{profile, via: "claude", model?, session?}`) on its node;
`Population.created_by` round-trips it, and the manager marks the row with ✦ (`claudeProposal`,
`utils/authorStamp.ts`). A GUI-drawn gate has no key, so a person's sidecar keeps its shape. Claude's
routes change only what it drew: `set-own-gate` / `delete-own` refuse (403 `not_claude_made`) unless the
population AND everything under it carries a Claude stamp — once the user gates under a proposal, that
subtree is theirs. `set-own-gate` also checks every combination built on the gate (wherever it sits) and
what is under it, for both the stamp and `used_by_runs`, since moving the gate moves their cells (a rename
likewise, since it rewrites the paths they go by; a colour-only change needs just the subtree's stamp);
`delete-own` refuses outright (409) while anything combines what it would remove. Editing a proposal (its gate, filter, colour, name or parent — not show/hide), or copying it to
other images, records `updatedBy` = that request's `author_stamp()` (`stamp_edit!`; only on stamped
populations, so a GUI gate keeps its shape). A person's edit makes it theirs: `createdBy` stays,
the ✦ tooltip adds "edited by …", and Claude's routes refuse it. Claude moving its own gate stamps
`updatedBy` too, with `via: claude`, and it stays Claude's.
A proposal a task has read (`run_pop_reads` over the image's run log — a clustering, tracking or
spatial run on it or anything under it) is refused too (403 `used_by_runs`, naming the tasks): the
run is a snapshot of the gate's cells, and moving the gate would leave it out of step. Only runs whose
result still stands count (`run_pop_reads(img; current = true)`): one `stale_outputs_for` lists
`out_of_step` — stale since (a re-measure under it, or its gate already moved), or its output gone —
is out of step already and guards nothing. `supersede: true` (the autonomous
server's `replace_gate`, offered only where the user approves each call, with an `expect_count` the dry
run must match) moves the user's gate, or one a run read, and lists what it overrode in the reply's
`superseded` (`userPopulations`, `populationsRead`, `tasks`); those runs go stale through the gate hash
they stamped. It cannot rename or move anything else, and never reaches the general `/pop/*` routes;
the user deletes or undoes a proposal. Each write takes `dryRun` (the counts, nothing written), and
`/api/gating/examples` shows the cells just inside and outside a gate — written or proposed — as
crops, so a cut is judged on the cells before it lands.

`live` populations span multiple value_names (their path prefix names the segmentation). They are
**derived populations** — membership from a column rule layered on the `flow` gates, not a stored
gate — so they need **no** pop-tree storage of their own: `pop_df` reads the `flow` gates and layers
the derived filter on at read time (see "Reserved namespace" under `pop_df` below). The canonical
case, a `live` **tracked** pop, is `flow gate ∩ track_id > 0`.

**`clust`/`trackclust` populations are *stored* filter pops**, not derived/transient ones: the user
names a population and ticks cluster IDs into it, so each is persisted in its own sidecar
(`gating/{vn}__clust.json` / `__trackclust.json`) as a `Population` carrying
`filter_measure="clusters.{suffix}"`, `filter_fun="in"`, `filter_values=[ids]` (no gate). Created via
`pop/add` with a `filter` dict and retoggled via `pop/update`'s `filter` (Decision 10 — no dedicated
endpoint). Membership is still **derived at read time** (`recompute!` applies the filter over the
cluster column), never written into the H5AD; only the *definition* (which IDs) is stored. `clust`
evaluates over the cell table (`:cell`), `trackclust` over `track_props` (`:track`, with
expand-to-cells for `:cell`) — exactly mirroring `flow` and `track` respectively.

**User-defined filter populations (compound).** The same stored-filter-pop mechanism is exposed to the
user for ANY obs/var measure via the PopulationManager "New filter population" form: name + parent +
colour + N conditions. Multiple conditions are stored on one `Population` as `filter_conditions` — a
list of AND-ed `(; measure, fun, values)` — with `conditions[1]` mirrored onto the single
`filter_measure/fun/values` for back-compat (absent `filter_conditions` = the plain single filter;
existing sidecars keep working). `recompute!` ANDs each condition; a missing column degrades the whole
pop to empty + a warning, never a crash. Created/edited via `pop/add`·`pop/update` `filter.conditions`.
Filter pops are badged in the manager to distinguish them from hand-drawn gates — one manager, not two
(SPATIAL_REGIONS_PLAN Decision 15).

**Boolean (combined) populations.** A population can also be defined by COMBINING others — the third
membership kind, beside a gate and a filter (Decision 16). The stored form is one spec,
`boolean: {op, pops, not}`, and it covers every case the manager offers:

| what the user wants | stored as |
|---|---|
| positive for nuc-GFP **or** mem-TOM | `op="or"`, `pops=[/GFP+, /TOM+]` |
| mem-TOM+ **and** nuc-GFP+ **but not** CD169+ | `op="and"`, `pops=[/TOM+, /GFP+]`, `not=[/CD169+]` |
| everything except CD169+ (a plain not-gate) | `op="and"`, `pops=[]`, `not=[/CD169+]` (also accepted as `op="not"`) |

Membership = the included terms combined with `op`, minus every excluded term, **∩ the parent** like any
other population — so an empty include list means "the parent's cells". Each referenced mask is that
population's OWN membership (its ancestors already applied), which is why combining two gates from
different branches means what it reads as. No gate and no column of its own: it links populations that
already exist, so a combination costs nothing to recompute and no single 2D shape has to be drawn for a
question that isn't one.

Three consequences follow from references being **paths**:

- **Order is a dependency, not depth.** A combination may reference a population *deeper* than itself, so
  `topo_order` is a real topological sort over (parent ⊕ reference) edges, not a sort by path depth. Left
  in a cycle (only reachable by hand-editing a sidecar), the affected pops are emitted as-is and degrade
  to empty + a warning rather than taking the map down — the same rule as a missing column.
- **Rename and move rewrite them.** `_repath!` rewrites every reference along with the path, so
  "GFP+ or TOM+" doesn't silently lose a term the moment either gate is renamed or re-parented.
- **Delete is refused, not silently orphaning.** Only delete can leave a reference dangling, so
  `pop/delete` 400s and names the combination that would break (`boolean_dependents`).

Loops are rejected at the mutation, not at recompute: a population cannot reference itself, one of its
own descendants, or anything that (transitively) depends on it (`boolean_cycle`).

Clustering is **set-scope**, so a cluster pop is written **set-wide**: the same filter pop lands in
every clustered image's sidecar (the filter is image-independent and cluster IDs are comparable
across the run). Membership of a run is recorded as `partOf` (the clustered uIDs) in the
`{props}.clustfeatures.json` manifest — a cluster pop is only meaningful for images in that set, so
the UI restricts writes to the selected `partOf` images. The frontend applies this by replaying the
per-image `pop/add`/`pop/update`/… calls across those images (the gating store's `mirrorUids`); the
old R `propagatePopMap` "populate to set" crutch is gone.

**Counts on a set-wide panel are pooled.** With `mirrorUids` set, the manager's count and % of parent
are over the primary image AND its mirrors — `GET /api/gating/stats` with `imageUids`, which sums each
image's count and parent count (`_summed_pop_stats`, shared with the cluster-pops replies), so % parent
reads the images as one cell table. The header names the scope (`3 images`). The mirror set arrives
just after `selectImage` loads the tree, so the store refetches the counts when it changes, and an edit
refetches its pops once the mirrors have it (the primary's broadcast refetched them before). An image
of the set that lacks the segmentation or the population is left out and listed in `skipped`.

**Cluster pops are GLOBAL to a run, across all its segmentations (docs/todo/CLUSTER_POOLING_PLAN.md).**
A single clustering run may span several segmentations (value_names) — e.g. `clustTracks` over
`B/qc/_tracked` + `T/qc/_tracked` writes ONE shared `clusters.{suffix}` column into *each* segment's
table (and a per-segment clustfeatures sidecar keyed by suffix). The *named* cluster pops, however,
are authored under one value_name (whichever was active). Two mechanisms make them behave as run-global
(matching old R `popDT(popType="clust", pops=c("A","B","C"))`, which returned those pops across every
clustered segmentation):
- **Auto-share** — `load_pop_tree(img; pop_type=clust|trackclust)` for a value_name with no OWN sidecar
  BORROWS a co-clustered sibling's named pops, relabeled to itself, so the picker and membership both
  surface them. Read-side only (save still writes a per-vn sidecar). Guarded per population: a pop is
  lent only when every run its filter conditions read (`cluster_pop_suffixes`) is a run this
  segmentation was in — the same run (`cluster_run_tables`), not just one of that name — so a
  segmentation never gets fabricated pops; any other pop is left out with its subtree and any boolean
  combining it, while the rest of the map still borrows.
- **Bare-pop pooling** — `pop_df(popType=clust|trackclust, pops=["/A", …])` expands a bare (root-
  relative) cluster-pop ref to EVERY co-clustered value_name, pooled and value_name-tagged; a
  value_name-prefixed ref (`"T/A"`) stays scoped to that one segmentation. `co_clustered_value_names`
  is the source of truth (the value_names whose clustfeatures sidecar carries the run's suffix; a pop whose filter conditions read several runs expands to the value_names in all of them).

**Per-RUN scoping (one sidecar, many runs).** A segmentation's `{vn}__{clust|trackclust}.json` holds
the pops for *every* clustering run on it — each pop is tagged by its run via
`filter_measure="clusters.{suffix}"`. The cluster page views **one run at a time** (the suffix
dropdown), so the population manager shows only the pops for the active suffix
(`PopulationManager.visiblePops`), new pops are created against the active suffix, and cluster-ID
assignment is exclusive *within* a run. Switching the run dropdown therefore swaps the visible pop
set — pops from a different run on the same segmentation are hidden, not shown.

**One population per cluster — enforced by the server.** `pop/add` and `pop/update` refuse (409
`cluster_taken`, naming the holder) a cluster id another population of the same run already holds
(`cluster_id_owners`, `_cluster_ids_taken` in `gating_api.jl`). Only ids the edit ADDS are checked, so a
legacy overlap never blocks an unrelated edit; the manager's tick moves a cluster off its holder first,
then onto the new population, and passes.

**Run stamp — a population picked on an earlier run is stale.** Every clustering run records when it ran
(`at` in its `.clustfeatures.json` entry, one value for all of the run's images; `cluster_run_at`). A
cluster population records the run it was picked on (`runAt` on its node, `Population.run_at`), stamped
by `stamp_cluster_run!` when it is made (`pop/add`, Claude's `add-cluster-pops`). Re-running clustering
under the same suffix renumbers the clusters; the run's `at` moves on (`clusterRunAt` on
`/api/gating/channels`), so the manager marks the population with a warning (`clusterPopStale`). A
compound population reads every run its filter conditions name (`cluster_pop_suffixes`), so it also
stamps each of them (`runAts` `{suffix: at}`, `Population.run_ats`) and a re-run of ANY of them — not
only condition 1's — makes it stale (`cluster_pop_stale` / `clusterPopRunsMoved`). A one-run pop writes
no `runAts`; a compound pop stamped before the field is checked on condition 1 alone (its one stamp
can't say which run it was). An edit stamps only the runs whose ids it re-picks: a condition added or
condition 1 moved to a new run (`pop/update`) stamps that run, Claude's regroup (`set-cluster-pops`) its own
run; every other run keeps its stamp (`stamp_cluster_run!(…; keep = cluster_pop_run_stamps(p))`, taken
before the edit), so a reorder or a regroup never clears a standing warning. The run a pop is LISTED under in the pickers stays condition 1's, with that
run's own time (`cluster_pop_run_at`). A tick
does NOT clear it — the population's other ids are still the old run's numbers — only clicking the
warning once its clusters are checked does (`pop/update` `runChecked: true`, a user edit). A population
with no stamp yet is stamped on its first edit; a population or run from before the stamp is never
shown stale. Claude's `add-cluster-pops`, `set-cluster-pops` and `delete-own` reach only images whose entry for the run lists
the anchor image and carries the same `at` (`same_cluster_run`) — an image re-clustered alone under the
same name is skipped. The cell cards pool the same way (`clustering_features_pooled`): such an image's
renumbered tracks never join the anchor run's cards — nor do the root image's other segmentations
re-clustered alone. An `eq` or fun-less (legacy) cluster population given an id list — a tick, a
regroup — becomes `in`: the engine compares an `eq` value as is (no cluster id equals a list) and holds
nothing (or everything, `default_all`) for no fun.

**Claude groups a run (`add_cluster_pops`).** `POST /api/gating/pop/add-cluster-pops` takes the whole
grouping of one run — `groups: [{name, clusters}]`, several clusters per population — and writes each as
the cluster population the manager's ticks write (at the root; under the source population for a refine
run), stamped `createdBy`, on EVERY image of the
run (`partOf`, the cluster page's set-wide replay done server-side). All or nothing: every image's map
is checked (names, `cluster_taken`, ids the run lacks, a cluster in two groups) before any is written.
The reply carries per-group counts summed over the run and the clusters still `unassigned`.
`delete-own` with the cluster `popType` removes one from every image of its run, and `set-cluster-pops`
(`set_cluster_pops`) changes Claude's own — each group's whole new cluster list, name or colour, the
grouping checked as it will be after the request (so a cluster moves between two of Claude's populations
in one call), set-wide and all or nothing, under set-own-gate's ownership rules. Re-picking the clusters
re-stamps the run, as the stale icon's click does.

**Refine runs — gating with clustering.** A coarse run gives the first populations; clustering ONE of
them again (usually at a higher resolution) gives its children. The refine run is an ordinary
`clusters.{suffix}` column, NaN outside the source population, with its own `X_umap.{suffix}` of just
those cells. What makes it a level of a tree is its manifest entry: every `clustPops` run records
`params` (resolution, normalisation, …) and, when its `popsToCluster` is one cell cluster population
(the same path on each segmentation picked), `refines: {pop, run, clusters, runAt}` — the source as it
was when the run ran (`refine_source`, `app/src/gating/popmanager/cluster_refine.jl`). Any other input
(several pops, a gate, a region) is a plain restricted run with no lineage: a cluster pop tree can only
nest cluster pops. A population added with no `parent` that picks from a refine run goes under the
source population (`refine_source_pop` — `pop/add` and `add-cluster-pops` alike; an explicit parent wins;
404 on an image without the source, so the run's images keep the same paths).
`cluster_refine_stale` says why a refine run no longer matches its source — the source population is
gone, picks other clusters or another run, or its run was deleted or re-run; and up the chain when the
run it refines is itself stale. `/api/gating/channels` reports all of it as `clusterRuns`; the cluster
page orders its run dropdown as the tree (`utils/clusterRefine.ts`), shows the source population above a
refine run's pops as read-only context rows, links a refined population to its runs, warns on a stale
run, and its pop-manager ⋯ → **Refine** fills Cluster cells (the run's saved params, the population as
input, double the resolution, a new suffix) through `paramHandoff` — it never starts the run. Deleting a
source run does not delete its refine runs (their columns stay valid); they read stale, and their
populations read empty — their parent filters a column that is gone — until moved (⋯ → Move under…). Design:
`docs/todo/CLUSTER_REFINE_PLAN.md`.

**Cluster plots resolve value_name from the RUN, not the active segmentation.** The UMAP endpoint
(`api_plots_cluster_map`) and the per-population cluster heatmap (`/api/plot_data`) both take a `suffix` and
resolve their value_name via `cluster_run_anchor(img, suffix)` — a segmentation that actually
took part in the run (the active one if it did, else the first — the rail's pick) — instead of the drifting
*active* value_name. Two segmentations clustered separately under one suffix are two runs: with no
`valueName` the plots (and the cell cards) show the anchor's run only (`cluster_run_vns`), and a
`valueName` picks the other. This is load-bearing: evaluating a
cluster pop against a segmentation not in its run means the `clusters.{suffix}` column is absent, which
otherwise 500'd the plot (`_cluster_pop_vn` in `plot_data.jl` does the resolution; the frontend always
sends `suffix`). As a backstop, `recompute!` treats a gate/filter column missing from the fetched frame
as **empty membership + a warning**, never a hard error — one absent column can't take down the whole map.

## `pop_df` — unified accessor

> **`pop_df` is THE accessor for population data; `label_props` is the escape hatch.** Any function
> that needs a population's cells or tracks goes through `pop_df` — including their **coordinates**
> (`centroids = :pixel | :physical`, below). A REPL or notebook user should never have to touch the
> label-props view to get population data: `pop_df` is what the data *is*.
>
> `label_props` stays the right tool for exactly three jobs, and nothing else:
> 1. **Writes** — `add_obs`/`save!`. `pop_df` is read-only.
> 2. **The Python boundary** — there is no `pop_df` in Python; a task hands Python a `propsPath` +
>    label ids, and it reads `LabelPropsView` (btrack, `spatial_utils`, the legacy bridge).
> 3. **Reads with no population** — every cell of a table regardless of membership
>    (`tracking.track_measures` wants every cell carrying a `track_id`), or a bespoke column set.
>
> There is **no performance reason** to prefer `label_props` for population data: with `pop_cols`
> (or `centroids`) the columns are pushed into the same narrow read, measured identical to a bare
> `view_centroid_cols` at 1.5M cells. Reading membership from `pop_df` and then re-reading the
> centroids off disk — which `detectAggregates`/`cellContacts` used to do — is two reads for one
> job and was measurably slower (953 ms → 458 ms at 1.5M cells).

> **Home:** `pop_df`/`_pop_df` live in `gating/population_manager.jl`, alongside the population-tree
> accessors (`load_pop_tree`/`save_pop_tree!`) — the generic, `pop_type`-neutral population layer.
> Deliberately **not** in `gating_engine.jl`: the accessor serves all `pop_type`s (`flow`, `live`,
> `clust`, transient) and gating is only one membership source. It builds on the gating engine's
> `recompute!`/`cells_in_pop` at call time.

```julia
pop_df(obj, pop_type, pops;
       value_name=nothing, pop_cols=nothing,
       include_x=false, include_obs=true,
       drop_na=false, unique_labels=true, flush_cache=false,
       raw_channel_names=false, granularity=:cell,
       cell_measures=String[], categorical=String[],
       centroids=false, labels_version=nothing, map_hook=nothing) -> DataFrame
```

Returns a `DataFrame` with a `pop` column (+ `value_name`, requested cols). Capabilities:

- **Coordinates, in the unit you want (`centroids`).** `false` (default) leaves today's behaviour
  alone; `:pixel` adds the segmentation's centroid columns **as stored** (pixels, and `centroid_t`
  in frames); `:physical` adds them with x/y/z converted to **µm**. The caller never names the
  columns — which axes exist differs per segmentation (no `centroid_z` on a 2D image), so the set is
  resolved **per value_name** and pushed into the same read.

  Three properties worth knowing:
  - **Conversion is `scale_centroids!`, the one shared helper** (`label_props.jl`, mirrored in Python
    as `label_props_utils.scale_centroids`) — each column scaled by *its own* axis resolution, by
    name, never by tail position. It is the same conversion `track_measures`, `cellContacts`,
    `detectAggregates`, `spatial_utils` and btrack use.
  - **Scaling happens per image, before pooling.** The set-level `pop_df(imgs, uids, …)` calls the
    single-image method per image, so pooling across images with *different pixel sizes* is correct
    by construction. Never scale a pooled frame afterwards — it has no single physical size.
  - **It fails loudly rather than lying.** An **uncalibrated** image warns and returns pixels
    (`img_physical_sizes` defaults a missing axis to `1.0`, which is indistinguishable from a real
    1 µm/px — see `img_is_calibrated`); a frame with no cell coordinates at all (a `:track`-grained
    or `branch` frame) warns too, instead of ignoring the argument.

  `centroid_t` is **never** scaled — it stays a frame index, the same choice btrack made (scaling
  time silently redefines every frame-counted parameter). Use `img_physical_sizes(img)[2]`
  (minutes/frame) if you need physical time.

- **Channel names resolved by default.** Intensity columns are returned under their channel
  names (`mean_intensity_0` → `"CD4"`, `nuc_mean_intensity_0` → `"nuc_CD4"`), mirroring R
  `popDT` / Python `change_channel_names`. Pass `raw_channel_names=true` for the raw
  `{measure}_intensity_{i}` names. Implementation: `label_props.rename_channels` is set on the
  **output** fetch only — gate evaluation always reads RAW columns (gates store raw intensity
  column names), so `_pop_df` takes a separate `membership_fetch`. Channel names are resolved
  via `channel_names(img; value_name)`, which falls back to the active version when a
  value_name (e.g. a labelProps name like `B`) has no own channel-name entry.

- **Pools across segmentations / value_names.** A pop path resolves its value_name two ways:
  a **prefix** names the value_name (`"A/qc"` → value_name `A`, path `/qc`), while a
  **leading-slash** path stays within the given/active value_name
  (`pop_df(img, "flow", ["/qc"]; value_name="A")`). So one call pools the same population across
  segmentations — `pop_df(img, "live", ["A/qc/_tracked", "B/qc/_tracked", "C/qc/_tracked"])`
  loads `A/B/C.h5ad`, resolves each value_name from the prefix, and `vcat`s into one DataFrame —
  but a leading-slash path *cannot* reach a different value_name than the one passed (so
  `["/A/qc", "/B/qc"]` with `value_name="A"` both resolve under `A`, not a mix).
- **Cell vs track grain (`granularity`).** `:cell` (default) → one row per cell. `:track` → one
  row per **track**: cell-level gate membership still drives selection, but the member cells'
  `track_id`s pick rows from the companion per-track table `{vn}__tracks.h5ad` (measures in
  `X`/`var`, lineage in obs; written by `tracking.track_measures`, see `docs/TRACKING.md` /
  `docs/DATAMODEL.md`). A track belongs to a pop if any of its cells are in it; the dedup/row key
  is `(value_name, track_id)`. This is the **one-point-per-track** view for track-property gating
  and per-track summary plots —
  `pop_df(img, "live", ["A/_tracked","B/_tracked","C/_tracked"]; granularity=:track)` returns one
  row per track pooled across A/B/C, ready to compare e.g. `live.track.speed` on one plot. The
  cache key folds in the track table's mtime so a re-run auto-invalidates.
- **`track` pop_type — gate DIRECTLY on per-track properties.** Distinct from `live`+`:track`
  above (which gates *cells* then aggregates): `pop_type="track"` evaluates the gate over the
  **per-track table** itself (one point per track), so a gate on *average track speed* / *mean
  turning angle* excludes whole tracks. The data source is **`track_props`** (`docs/TRACKING.md`):
  motility from `{vn}__tracks.h5ad` + on-read cell→track aggregates. The track gate map is a
  separate file `gating/{vn}__tracks.json` (loaded with `pop_type="track"`; `save_pop_tree!` routes
  there by `m.pop_type`). `granularity=:track` returns the gated track rows; `granularity=:cell`
  **expands** each gated track to its member cells (`label`/`track_id`/`pop`/`value_name`) — the
  "select a track, pull in all its cells" behaviour for napari / membership. `cell_measures` and
  `categorical` name the *base* cell columns to aggregate into gateable track properties (numeric →
  `.mean/.median/.sum/.qUp/.qLow/.sd`; categorical → per-category frequency `{m}.{cat}`); the common
  case (motility-only gating) needs neither, and an aggregate named in `pop_cols` (`area.mean`,
  `live.cell.hmm.state.movement.1`) is derived without them (`track_aggregate_measures`). In the GUI
  the track gating axes list the motility measures, then every cell measure once (Morphology /
  Channels); picking one adds a summary select beside it (median by default, also mean, sum, 95th / 5th
  percentile, SD) and the axis stores `<base>.<summary>` (`utils/trackAxis.ts`, `GatePlotPanel.vue`).
  **Numeric vs categorical is auto-detected** from the
  decoded type + values (strings like `hmm.transitions="1.3"` and integer code sets like
  `hmm.state∈{1,2,3}` → categorical; continuous floats like `speed=10.12` → numeric); no config map
  (replaces the old R `config.yml` `labelStats`). `categorical`/`numeric` are escape-hatch overrides
  on `track_props` when the heuristic misreads a column. The cache key folds the `{vn}__tracks.json`
  + track-table mtimes.
- **`branch` pop_type — a THIRD granularity for skeleton paths.** Distinct from cell / track:
  branches are the paths in a skeletonised segmentation (`segment.branching`, see
  `docs/SEGMENTATION.md`). `pop_df(img, "branch", pops)` reads the sidecar
  `labelProps/{vn}__branch.h5ad` (one row per skeleton path) via the same `_pop_df` core, and
  membership resolves through filter pops in `gating/{vn}__branch.json` (typically the task's
  auto-created hierarchy: a parent `/{vn}` holding one `branch-type` filter pop per code,
  `_ensure_branch_type_pops!`). `granularity` is ignored (a branch has no cell/track duality).
  `popSelection accepts: ["branch"]` surfaces these under a *"Branches · Gated"* header. The cache
  key folds the branch sidecar mtime.

  **Its value_names are the SKELETONS, not the measured segmentations.** A skeleton (`SHG`) usually
  has no cell table, so everything that enumerates or resolves a value_name for a branch-grained pop
  type (`is_branch_grained`) goes through `img_branch_value_names`: the picker's source list
  (`pop_value_names(img, pop_types)` — label_props keys, plus the skeletons only when a branch type is
  asked for; `/api/plots/populations`, whose all-cells `/` row is skipped on a skeleton with no cell
  table), the routes' `_resolve_vn(img, requested, popType)` (a branch request is never redirected to
  the active CELL segmentation), and `/api/gating/channels?popType=branch`, which answers from the
  branch table (skan measures + the per-branch `mean_intensity_{i}` columns, `docs/SEGMENTATION.md` →
  *Per-branch channel intensities*). The picker tags each pop's grain with `pop_granularity`
  (`cell`/`track`/`branch`). Branch intensities are matched across images by channel NAME, as on cell
  tables: every read opens the table with `branch_props` (the active channel names). The Analysis board's *Cell properties* plot offers
  **Branches**. No gating page draws gates on branches — they are plotted, not gated by hand.
- **Completion join**: membership + label-props columns per value_name; `include_x`
  pulls the intensity matrix, `include_obs` pulls obs columns (read via `label_props`).
- **Membership source by type**: `flow` → gate eval (recompute); `clust` → `.obs`
  cluster column; `live` (and future `clust`) → a parent + a **derived population**.
  A **derived population**'s membership is a column rule (a filter on an obs/measure column), not a
  hand-drawn gate. The canonical one is **tracked**: `filter_measure="track_id"`,
  `filter_fun="gt"`, `filter_values=0` — cells of the parent gate that received a `track_id > 0`.
  **Derived pops are not stored**: the gates live in the `flow` map, and a path whose leaf is a
  registered derived pop is injected as a *transient* filtered child at read time, then
  `recompute!` composes parent ∩ filter. There is **no** `live` gating file; `"A/qc/_tracked"`
  reads `gating/A.json` (the flow gates) + `A.h5ad`'s `track_id`.
- **Reserved namespace — leaf names beginning with `_`.** Derived pops own the `_` prefix
  (`_tracked` now, clustering pops later; registry `_DERIVED_POPS`, predicate
  `is_reserved_pop_name`). Hand-drawn gates **may not** use it: `add_pop!`/`rename_pop!` reject a
  `_`-leaf (→ 400), and the frontend hints against it while typing. This makes a derived name
  unambiguous and impossible to shadow with a real gate. (Deserialisation via `from_tree` bypasses
  the guard, and the derived injection itself passes `reserved_ok=true`.)
- **Naming pops shown side by side.** Every tracked pop is called `_tracked`, so a flat list of
  leaf names (plot-order chips, viewer rows, legends, cluster columns) can repeat one name. Such a
  list names its pops through `popDisplayLabels` (`frontend/src/utils/popName.ts`; row lists across
  segmentations `popRowLabels`) / Julia `pop_display_labels` (`gating/popmanager/types.jl`): the
  leaf, unless another pop in the SAME list shares it — then each climbs its path until they differ
  (`OTI/_tracked`, `gBT/_tracked`). A tree view (indented) shows the parent already and keeps leaves.
- **In a track family `_tracked` folds into its population.** A track belongs to a population if any of
  its cells do, so on a track plot `P` and `P/_tracked` are the same tracks, and a *Tracked* family
  (`isTrackFamily` — live / track / trackclust, whatever the plot's grain) means P's tracked cells. There
  the series picker shows ONE row named `P` that picks `P/_tracked` (`pickerRows`, `frontend/src/plots/series.ts`), greys
  a plain pop with no `_tracked` of its own, and names the root's `/_tracked` *All tracks*. Chips and
  legends follow (`popDisplayLabels(…, { tracks: true })` / `pop_display_labels(…; tracks = true)` →
  `OTI`, `gBT`; summary-plot axes and legends via `seriesPopLabels` in `dimsOf`, `plots/plot.ts`, so a figure
  says `gBT`, not `qc/non-OTI/gBT`; the CSV keeps the path). Selections stay stored
  as `…/_tracked` paths. On a cell-grain plot the fold applies too: the family switch reads
  *Tracked*, so a row named `P` there is P's tracked cells, not all of P. Phenotype offers that family
  on its cell plots (cell properties, proportion over time, population positions) beside Behaviour.
  The tracked set is chosen by the tracker, so per-cell readouts on it describe the cells it could
  follow, not the whole gate.
- **Gating under tracked cells.** `_tracked` is never stored, so nothing can be gated under it. A
  population's ⋯ menu offers **Add tracked cells** (flow map of a tracked segmentation): an ordinary
  filter child `tracked`, rule `track_id > 0` — `_tracked`'s rule, so the two hold the same cells — that
  follows re-tracking and takes gates like any population (`utils/trackedChild.ts`).
- **Track class — one sub-population per track.** A tracked cell flickers between sub-populations
  near a gate line, so a track gets one call: `track_classes(img; value_name, parent)`
  (`app/src/tracking/track_classes.jl`) gives each track of `parent` (any cell in it) the fraction of
  its cells in each sub-population and the one fraction **above** the threshold (default 0.5, a strict
  majority), else `mixed`; a tie is mixed. The denominator is every cell of the track, so a cell now
  outside every sub-population counts against purity; overlapping sub-populations are each counted.
  Sub-populations are the children `level` levels down (default 1; a leaf above stands for itself),
  minus the `tracked` child. `threshold` / `level` are stored on the parent (`trackClass`, set by
  `pop/update`), so a change re-stamps the map. `GET /api/gating/track-classes` answers the counts and
  `mixedPct`. The fraction moves with the gate: for a population near a line, a track gate on
  `<channel> median` (the track axis picker) is the steadier classifier.
- **"mostly <child>" populations.** A population's ⋯ menu offers **Add "mostly" populations** (flow
  map of a tracked segmentation, a sub-population without one): under the parent, one stored pop per
  sub-population, `trackClassOf` = that child's path. Its cells are the parent's cells whose track is
  classed as the child — every frame of the track, the flickered ones too, which is why it sits under
  the parent: under the child those frames would be dropped (parent ∩ rule). `recompute!` evaluates it
  after the sub-populations (`_pop_deps`, `_track_class_mask`); the parent's threshold and level are in
  the map digest, so a change re-evaluates every read. A rename of the child rewrites the reference;
  deleting the child is refused while its `mostly` pop exists (`boolean_dependents`, as a boolean's
  terms). Each reads the level its child sits on (`_class_level_for`), so changing the parent's level
  for the ribbons does not empty pops made at another. At track grain it is the tracks of that class (any
  cell). The `mostly` pops are not sub-populations themselves (`_class_kids` skips them).
- **Population shares as track features.** Cluster tracks' feature picker has a **Populations** group:
  one chip per flow population (`popfrac:<path>`), value = the share of the track's cells in it over all
  its cells (`track_pop_fractions`, `add_track_pop_fractions!`); the run labels it `<name> share`. The
  shares of sub-populations that tile their parent sum to 1 per track, so one of them is redundant;
  nothing drops it automatically — pick the ones that matter, as with any compositional features.
  The run saves the shares it clustered on (`popFractions` in its clustfeatures entry,
  `pop_fraction_record` / `run_pop_fractions`), and the run's heatmap and UMAP colour read those back
  (`freeze_run_pop_fractions!`; on a board plot of track cluster pops, each pop's own run; a track the
  run left out has none), so a gate
  edited after the run cannot change the numbers its clusters are described by. When today's gates give
  other shares the plot notes it (`popFractionsChanged`):
  the clusters are out of date, and only a re-run updates them. A run from before the save reads
  today's shares. Track plots of flow/live pops and the behaviour cards always read today's.
- **`_tracked` is offered only where it says something new.** The picker
  (`plot_population_groups`) can inject `/_tracked` at the root and under every stored pop
  (`/qc/_tracked` = qc's tracked subset), but the API's `derived_ok` predicate keeps only the paths
  `tracked_pop_parents(img; value_name)` returns: a population that holds tracks AND no
  sub-population of which holds *exactly the same* tracks. Membership is counted in TRACKS (a track
  is in a pop if any of its cells are), the unit the row plots. So tracking gated to `/qc/B` offers
  `/qc/B/_tracked` and the smaller subsets below it, not the identical copies at `/qc/_tracked` and
  the root; ungated tracking still offers the root; and an untracked segmentation offers none —
  gating a segmentation before tracking no longer lists a `_tracked` under every gate. This
  generalises the older root-only rule (`has_ungated_tracks`), which is gone. `is_tracked(img;
  value_name)` (cheap obs-column check) is the first exit, and gates track-grained plots too — an
  untracked segmentation shows "track first", not an error/empty plot. The answer is **cached on the
  gating sidecar's + h5ad's mtimes** (module-level, like `_MOTION_DIMS_CACHE`; `flush=true` overrides),
  because the picker asks on every load while a full gate evaluation per tracked segmentation is what
  it costs — measured 0.27 s → ~1 ms per repeat load on `zolIMa/fXgbTl`. A saved gate edit or a
  re-tracked segmentation changes a stamp and recomputes.
- **Hidden is not missing — every read resolves a `_tracked` path.** The rule above decides what a
  picker LISTS; it does not make the hidden copies unreadable. A task takes `P14/_tracked` as input
  (`pop_df_multi` → `resolve_pop_type` → `live`), so the read routes do too: `read_pop_type(img, vn,
  path, requested)` is the shared rule (`/api/gating/stats`, `/membership`, `/summary`, `/plotmeta`,
  `/plotdata`, `/density`, `/plot-image`, `/cells-image`) — no `popType` = discovered from the path, and a derived leaf asked for under its
  stored map (`flow`) reads as `live`. A board (`board_pop_ref`, `analysis_board_spec.jl`) resolves a
  hidden `…/_tracked` to the offered set it copies — the shallowest `_tracked` in its subtree, when
  there is exactly one (tracking on `/P14qc` makes `P14/_tracked` ≡ `P14/P14qc/_tracked`) — so the
  panel's picker can show it; the board-add reply reports each such substitution (`resolvedPops`); two candidates (tracking split across sibling gates) stays a rejection.

## Gating pop types & copy across images

`GATING_POP_TYPES = ("flow", "track")` — the hand-drawn *gating* pop types (`flow` gates cells,
`track` gates tracks), as opposed to the filter pop types (`clust`/`trackclust`) and derived `live`.
One abstraction (`is_gating_pop_type`) so gating features treat both uniformly, no flow special-casing.

**Copy gating → other images** (`POST /api/gating/copy` → the package's `copy_gating!`,
`app/src/gating/popmanager/copy.jl`, ports R "Propagate to Selected"; `replace = false` is the manual gate
chain step's prefill, which never overwrites an image's own gates; `POST /api/gating/pop/copy-own` is
Claude's, which stamps the copies `createdBy` and replaces only trees it made): because
gate geometry lives *in* the `gating/{vn}.json` sidecar (not a binary GatingSet like R) and membership
recomputes per image on read, copying a strategy is just writing the source sidecar to each target
(REPLACE) — no per-image gate recompute. Copies ONE pop type at a time (the page's). Targets lacking
the segmentation are skipped (`img_has_value_name`; the copy dialog prechecks via
`/api/images/value-name-check` and flags them). Intensity columns are named by channel INDEX
(`mean_intensity_1`), so a target whose channel ORDER differs gets its own copy of the map with each
gate/filter column pointed at its column for the same channel NAME — as the old R version, which gated
on names (`match_channel_columns` in `label_props.jl`, `rename_pop_columns` in `gating_engine.jl`;
case-insensitive; the reply's `remapped[uid]` lists each `(from, to, channel)` and the dialog notes
"channels matched by name"). Only a target lacking a gated channel, or holding its name on two channels,
is skipped. Images without registered names are copied as-is. With "Also copy plot layout", each
copied gate plot's axes are remapped the same way (`renamePanelColumns`, `utils/gatingCopyWarnings.ts`). Everything
else names channels by NAME, so it needs no re-indexing: task params, stored feature lists and heatmap rows
hold `CD4` / `CD4.mean`, and each image's reader resolves the name to its own column
(`resolve_channel_columns`, `label_props.jl`). Set-wide tasks (`clustPops`, `clustTracks`, `hmm_states`) and
multi-image heatmaps check every segmentation first (`pooled_channel_columns` /
`resolve_segment_channel_columns`; `_named_plot_cols`, `plot_data.jl`) and refuse only an image lacking the
channel or holding its name twice. A legacy raw pick is named against the first segmentation —
`docs/todo/CHANNEL_NAMES_PLAN.md`. The dialog lists
every refused target with its reason (`copySkippedLines` in `utils/gatingCopyWarnings.ts`). A target that HAS the segmentation but lacks a column a
gate or filter reads — typically `clusters.<run>` from a clustering run it wasn't in — is still copied,
but the reply's `warnings` names, per target, each absent column and the populations it leaves empty
(the ones reading it plus their descendants; `missing_gate_columns(m, available)` in
`gating/gating_engine.jl`, checked against the same `pop_membership_fetch` table `recompute!` reads).
A boolean pop combining an emptied pop is not listed — `not X` keeps members. The dialog stays open to
show them (#1737). Afterwards the Population Manager says why such a pop reads 0: every pop-tree
payload carries `missingColumns` (path → absent columns, the same `missing_gate_columns` against the
image itself), and the row shows a warning icon beside its count whose tooltip names the column
(`missingColumnsReason` in `utils/gatingCopyWarnings.ts`, #1769). That check reads column NAMES only (`pop_membership_cols` —
`selectable_cols`, `as_df`'s own resolution, on the cell/branch table; `track_table_cols` +
`track_aggregate_base` on the per-track one), so it is cheap enough for a route that computes no
membership. One limit on the track table: an aggregate whose base exists counts as present, so a
`.mean` of a categorical base or an absent category is not flagged. The canvas **plot layout** is separate frontend state
(the canvas store, loaded project-wide + autosaved), so it's copied client-side (`canvasPanels.copyEntry`),
not by the route.

### Position gates are stored in µm

Spatial gate axes (`centroid_x`/`_y`/`_z`) are the one gate kind whose meaning depends on the image's
pixel size. They are therefore stored in **µm**, not pixels — a pixel rectangle copied to an image with
a different pixel size would select a different *physical* region, silently. Full rationale and phasing:
[`docs/todo/SPATIAL_GATE_UNITS_PLAN.md`](todo/SPATIAL_GATE_UNITS_PLAN.md).

Four rules hold this together:

1. **The scale belongs to the IMAGE, not the gate.** `load_pop_tree(img; …)` stamps that image's µm/px
   onto the map (`PopulationTree.physical_sizes`, never persisted). So the same µm gate evaluated on two
   images uses each one's own resolution — which is exactly what makes copying it meaningful. Folding
   the scale into the stored transform spec would bake one image's pixel size into the gate; don't.
2. **`recompute!` applies it, and nothing else does.** It scales the fetched frame's centroid columns
   (`scale_centroids!`) before evaluating. `recompute!` has six call sites, five with their own fetch
   closure — converting per caller would drift and a population's members would depend on which path
   resolved it.
3. **A `spatial_unit` stamp on the gating file, and NO migration.** `"um"` or `"px"`; **absent ⇒
   `"px"`**, which is every file written before this. The stamp only constrains a file that *already
   holds position coordinates*: `load_pop_tree(img; …)` upgrades the map to `"um"` whenever the image is
   calibrated and the map has **no spatial gate** (`has_spatial_gate`) — nothing to reinterpret — so an
   existing intensity-only strategy adopts µm the next time it is saved and the first position gate
   anyone draws is already physical. Left alone: a map that *does* carry a position gate (its numbers
   were drawn in the stamped unit; re-stamping would silently move them), and an uncalibrated image
   (no µm to adopt).
4. **Uncalibrated ⇒ pixels, and copying a position gate onto such an image is refused.**
   `img_physical_sizes` defaults a missing axis to `1.0`, indistinguishable from a real 1 µm/px, so
   `img_is_calibrated` is the gate. `/api/gating/copy` skips a target with no pixel size when the
   strategy contains a position gate (`has_spatial_gate`), with a reason, rather than writing gates that
   would be read as px.

The display path agrees by construction: the gate-plot read (`pop_plot_cols`) scales spatial axes by
`gate_axis_scale`, which tests the same `gates_in_um` predicate `recompute!` evaluates with, so the dots, the whole-dataset extents that drive the ticks, and the projected gate outlines
are all in one unit — and the axis label carries it (`xUnit`/`yUnit` → `axisLabelWithUnit`), because a
bare `centroid_x` reading in pixels is what made this ambiguous in the first place. `centroid_t` is
**not** spatial (`is_spatial_axis`): it stays a frame index, labelled rather than converted.

**There is no migration, deliberately.** A converter was written and then dropped: position gating is
new enough that no project contains a pixel-space position gate, so it could only ever have been a
permanent Settings entry that did nothing (the same call as the retired centroid-axes patch — see
`docs/todo/CENTROID_AXES_PLAN.md` Phase 2). The lazy adoption in rule 3 covers every real case. The one
thing it does not: a position gate drawn *before* this change stays in px forever, and keeps evaluating
correctly as px. If one ever turns up, the converter (`spatial_gate_units.py`) is in git history on a
now-deleted work branch — note that it needed the stamp for idempotency, because
500 px and 500 µm are the same number on disk.

- **`value_name=nothing`** resolves to the image's **active** segmentation (same resolution
  as `label_props(img)`); pass a name to set the default value_name for unprefixed pops.
- **`pop_type="labels"`** is the raw segmentation output — every measured object, ungated, no
  gating map and no membership eval. It has no sub-populations, so a pop ref's *path* half carries
  nothing; its **value_name prefix still selects the segmentation** (`"Neutrophil/labels"`), exactly
  as for every other pop_type, so one call pools several label sets for a side-by-side comparison.
  A value_name absent on this image is **skipped**, not an error — a set-level call spans images that
  were not all segmented the same way (a cellpose run yielding zero objects writes no labelProps at
  all). With no pops, or a leading-slash ref, it falls back to the active segmentation.
  **It never dedups by `label`**: label ids are unique only *within* a segmentation, so the pooled
  frame repeats them across value_names and `(value_name, label)` is the real key — deduping by
  `label` alone would silently drop one segmentation's cells.
  > Until 2026-08-15 this branch ignored `pops` entirely and always read the **active** segmentation,
  > so the QC canvas returned the active label set's cells whichever one the picker asked for — the
  > wrong data under the right label, with no error. Pinned by *pop_df labels honours the value_name
  > prefix (KDIeEm)*.
- **`drop_na`** drops cells that are NA/NaN in any requested `pop_col` (mirrors R popDT
  `dropNA`; only the user-requested measure columns are considered, not bookkeeping columns).
- **Dedup / `unique_labels`**: when `true` (default), collapse to one row per cell with the
  **most-specific pop winning**, and at equal depth the pop listed first. The dedup key is the present-column subset of
  `(uID, value_name, label, track_id)` — mirroring R popDT's merge cols — so `uID` (set-level
  pooling) and `track_id` participate only when those columns exist; `pop` is the value being
  collapsed, not part of the key. With `unique_labels=false` rows are kept per pop.
- **Cache** — server-level (`_POP_DF_CACHE`, a `BoundedCache`): `init_object` builds a fresh image
  per request, so a cache on the image never survived one. One slot per request (image dir +
  pop_type/value_name/pops/pop_cols/flags) holding the frame and a **stamp** of what it was read from:
  `_gating_inputs_stamp` per involved value_name (every gating map's SHA-256, the `{vn}*.json`
  sidecars, the `{vn}.h5ad`'s mtime + size, the µm/px), the channel names, and the per-track /
  per-branch tables when the read touches them. A gate edit or a re-track changes the stamp and the
  slot is recomputed. Bounded to 64 frames and 1 GiB; a frame over the budget is returned, not kept.
  `flush_cache=true` is a manual override for in-memory edits never written to disk; a `map_hook`
  read bypasses the cache. The accessor returns a copy, so callers can mutate the result without
  corrupting the cache.
- **Set level** (later): pool across images, add a `uID` column — image results `vcat`. The
  dedup key picks up `uID` automatically once present.

- **`labels_version`** pins the cell-table reads — membership AND the returned columns — to a labels
  vN (`nothing` = `_latest`; the gating module's "Use pinned vN" drift-banner action). The per-track
  table has no labels-version axis, so track-table reads ignore it. Part of the cache key.
- **`map_hook(m)`** edits each freshly-loaded map before membership is evaluated. It exists for UI
  state the package does not own — the API's transient pick-selection pop — and a hooked read
  bypasses the cache (an in-memory edit has no on-disk stamp, a closure no stable key).
- **The root needs no gate evaluation.** A request for the root alone skips the map load and
  `recompute!` — every row of the table is the root — so a whole-dataset read costs its own columns
  only. `pop_cols = ["label"]` reads the labels alone (an empty selection would read every column).

### The gate-plot read — `pop_plot_cols`, `computed_pop_tree`, `pop_membership_fetch`

Every gating plot route (`plotdata`, `plotmeta`, `density`, `summary`, the MCP `plot-image`) reads its
values through ONE package function built on `pop_df`; the API (`_plot_cols_raw`, `_live_map` in
`api/src/gating_api.jl`) only adds the pick selection and applies the display transforms.

```julia
pop_plot_cols(img, pop_type, pop, cols; value_name, labels_version=nothing, map_hook=nothing)
    -> Vector{Vector{Float64}}          # one vector per requested column, all from one read
```

What it adds on top of `pop_df`, and why each is a plot concern:

- **One aligned read.** x, y, the colour-by z and the point labels come from the same frame, so
  `v[k][i]` is the same cell (or track) for every column — a separate read for z would align by luck.
- **Table order, no dedup** (`unique_labels=false`): one pop of one segmentation has nothing to
  collapse, and the dots draw in the order the table stores them.
- **Gate units, not calibration units.** Spatial columns are multiplied by `gate_axis_scale(map, col)`
  — µm only when the map is stamped `"um"` and the image calibrated (`gates_in_um`, the predicate
  `recompute!` uses), so dots, ticks and gate outlines share one unit. This is deliberately NOT
  `centroids=:physical`, which follows the image's calibration: a legacy px-stamped map on a
  calibrated image must still plot in px, or its gates would sit in the wrong place.
- **Missing is empty, per column**; an unknown or vanished pop (a cleared pick selection) is empty —
  never a throw. The route decides what empty means (x/y are all-or-nothing, a missing z is NaN).
- **Raw column names**; NaNs kept. Track-grained pop_types read one row per **track**
  (`granularity=:track`), aggregating exactly the cell measures the columns name.

**Membership has one data source**, `pop_membership_fetch(img, vn, pop_type; labels_version)` — the
`fetch_cols` closure `recompute!` takes: the per-track table for `track`/`trackclust` (aggregating the
cell measures the GATES name, so a track gate on `area.mean` evaluates even when nobody plots it), the
branch sidecar for `branch`, else the cell table at the pinned version. `pop_df`, `computed_pop_tree`,
`tracked_pop_parents` and the cell-grained `resolve_pops` all evaluate through it (`resolve_pops` hands
back CELL labels, so it always takes the cell-table branch; its track family goes through `pop_df`).
The branching task's `refPops` resolves through `pop_df(granularity=:cell)`, so a track or `_tracked`
ref yields its cells. `computed_pop_tree(img;
value_name, pop_type, labels_version, map_hook)` is the map itself, membership ready — for a caller
that needs counts, the parent or the tree (`/api/gating/stats`, `/membership`, `cells-image`) rather
than data.

**The one deliberate difference** between the plot read and a package read is the **pick selection**:
a viewer selection mirrored onto the plots as a transient explicit-label pop. It is UI state held by
the API (`_pick_sel`), so the API passes it in as a `map_hook` (`_pick_hook`) — on cell-grained maps
only, because its labels are cell labels and mean nothing on the per-track table.

### `resolve_pops` — cached per-pop membership + display attrs

`resolve_pops(img, pop_type; value_name) -> Vector{NamedTuple}` is the sibling accessor for per-pop
*consumers* (the napari Points overlay): one `(path, name, colour, show, is_track, labels)` per
**non-transient, non-empty** stored population of one segmentation — where `pop_df` returns a pooled
cell frame, this returns the populations themselves with their member IDs and display metadata. It
recomputes membership from the on-disk map + cell table and **caches at server level**
(`_RESOLVE_POPS_CACHE`, stamped by `_gating_inputs_stamp` like `pop_df`'s cache), so a caller
iterating every segmentation for a napari refresh only recomputes the one whose gate/h5ad changed. The
transient napari-selection pop is excluded (it's the selection *source*). Cell pop_types only
(`flow`/`clust`); track pops go through the Tracks overlay.

REPL contract (headless, no API/UI): `add_pop!`, `set_gate!`, `recompute!`,
`cells_in_pop`, `pop_df`, `pop_df_multi`, `resolve_pops`, `save_pop_tree!`/`load_pop_tree`.

### Membership cache — one evaluation per edit

`recompute_cached!(m, img, vn, pop_type, fetch_cols; labels_version)` is `recompute!` kept server-wide
(`_MEMBERSHIP_CACHE`, one slot per image × segmentation × pop type × labels pin). Its stamp is what the
evaluation read: the map's membership fields (paths, parents, gates, filters, booleans, explicit labels
in full, spatial unit, µm/px — not colour, uid, visibility or edit stamps) and the file stamp of the
table `pop_membership_fetch` reads. Digesting the map *as evaluated* is what lets the API's hooked reads
(the pick selection, injected in memory) cache too. One evaluation per slot runs at a time; requests
that arrive during it wait and take its result — after an edit the GUI asks for the changed pops'
stats, the plot refresh and the viewer overlays at once. `computed_pop_tree`, the cell `pop_df` path
and `resolve_pops` (cell-table pop types) evaluate through it.

`recompute!` itself transforms each (column, transform) once per evaluation (`transform_column`, shared
by sibling gates on the same axes; typed and threaded — the array methods of `apply_transform` /
`invert_transform` route through it and `invert_column`, so a rule gate's parent column, the gate-examples
edge distance and the gate-plot image pay the same, ~11 ms per logicle column of 608k cells at 8 threads) and tests a child only on its parent's rows (`inside_t`); a slice
gate is still tested on every row, since its half-plane is clipped to a box around the points given.
The parsed `obs/_index` label column is cached per h5ad file (`_OBS_LABELS_CACHE`, mtime + size).

Measured on a 608k-cell movie (KDIeEm scaled ×442, eight nested logicle gates, 8 threads): one
evaluation 2.4 s → ~0.25 s; the request burst after a gate edit 9.5–15.5 s → 0.6–1.4 s.

### `pop_df_multi` — mixed-type module-function inputs

A module function's `popSelection` can offer **any** pop type at once (cell gates, `clust`, `region`,
tracked cells, per-track gates/`trackclust`) — see `docs/MODULES.md` → *`accepts`*. But `pop_df` takes a
**single** `pop_type`, and a selected value is only a value-name-prefixed **path** (`"A/qc/_tracked"`) —
it does **not** carry the pop's type. So a consumer that wants "these cells, whatever type the user
picked" cannot call `pop_df` with one `pop_type`; that assumption (hardcoded `"flow"`) is exactly why the
spatial/cluster functions used to hide tracked cells and return empty for `region`/`clust` picks.

`pop_df_multi(img[, uids], pops; granularity=:cell, kwargs...)` is the one canonical mixed-type accessor:

- **`resolve_pop_type(img, value_name, path)`** discovers each pop's type from the stored maps — a
  reserved derived leaf (`_tracked`) → `live`; the all-cells root → `flow`; otherwise the first map in
  `("flow","clust","region","track","trackclust")` that contains the path. Unknown → `flow` (membership
  then resolves empty rather than erroring).

**Same-name guard (two layers).** Because discovery keys on the path alone, a name reused across pop
types in ONE segmentation would be ambiguous. Guarded at both ends:
- **Creation** — `pop_name_conflict(img, value_name, path; pop_type)` returns the conflicting pop_type
  (or nothing) by scanning the *other* types' maps for that path. The gating API (`pop add` / `pop rename`)
  rejects a colliding create/rename with a 400; the GUI (`utils/popName.ts` → `popNameError`) flags a
  reserved prefix or a same-list duplicate inline as the user types (gate naming, rename, filter-pop form),
  and surfaces the server's cross-type 400 as a toast. `flow`/`live` share one map (same type); the
  all-cells root and reserved `_`-leaves are exempt; the check is per-segmentation (cluster/region names
  legitimately repeat across co-clustered segmentations).
- **Resolution backstop** — if a colliding path somehow exists anyway (e.g. sidecars authored outside the
  API), `resolve_pop_type` picks by priority and **`@warn`s**, so it's never a silent mis-resolve.
- Refs are grouped by discovered type, `pop_df` is called **per type** at `granularity` (track/trackclust
  pops **expand to member cells** at `:cell`), and the frames are stacked. A cell/track that fell into
  pops of different types is deduped to one row (first-selected type wins).
- `granularity=:track` gives one row per track for every type — a `_tracked` set (cell membership →
  its tracks) and a per-track gate / `trackclust` (gated on the track table) return the same
  `track_props` columns, deduped on `(value_name, track_id)`. That is what `clustTracks` reads; the
  behaviour tasks (`hmm_*`, `motif_discovery`) read `:cell`, where a track pop's member cells carry the
  requested `pop_cols`. **The rule: a picker's `accepts` must be what its task resolves** — a task that
  reads `pop_df(…, "live", …)` resolves flow gates + `_tracked` only (a per-track gate comes back empty
  at `:cell` and throws at `:track`), so a picker offering track gates must read through `pop_df_multi`.
  Pinned on real data in `pop_df_multi_share.jl`; the declarations in `task_spec_ratchets.jl`.
- Set-level `pop_df_multi(imgs, uids, pops; …)` runs per image (each discovers its own pops' types, so a
  pop absent on an image is skipped there) and adds a `uID` column.

**`pop_namespace(img, pops)`** gives the output measure-namespace for a per-cell **annotation** task
(`<ns>.cell.contact#…`, `<ns>.cell.is.aggregate`): any tracked source → `"live"` (R parity), else
`"flow"`. Consumers: all `spatialAnalysis.*` + `clustPops`/`clustRegions` (membership) and
`cellContacts`/`contactsMeshes`/`detectAggregates`/`aggregatesMeshes` (namespace).

**Contact targets: one column set per target** (#1734, `tasks/spatialAnalysis/contact_targets.jl`). `cellContacts` /
`contactsMeshes` write `<ns>.cell.{contact,min_distance,contact_id}#<target>` once per target group,
from `_contact_target_groups(popsB)`: B refs grouped by population PATH with the segmentation prefix
stripped, so `B/T` + `B/DC` → `#flow.B_T` and `#flow.B_DC`, while one population picked from two
segmentations (`B/T` + `C/T`) stays one group and pools → `#flow.B_T+C_T`. `combineTargets` (default
off) makes every B ref one group — the nearest of any target, the pre-#1734 behaviour. Each group's
`<target>` is `_contact_target(pop_namespace(group), group)`; every reader (analysis runs, plots,
measure pickers, track aggregation, viewer colour-by) matches the `contact#` / `min_distance#` prefix,
so N column sets need no reader change. `contactsMeshes` surfaces are marching-cubes meshes in 3D and cell
OUTLINES on a 2D image (`mesh_utils.Outline`; `aggregatesMeshes` too). With A and B from two segmentations, an A
cell overlapping B cells is placed on the one it overlaps most at distance 0 (`mesh_utils.overlap_hosts`) — a
speck inside a nucleus has its outline inside the nucleus', so the nearest outline can be a neighbour's.
`contactsMeshes` with **Containment** on adds
`.contained_by#<target>` (0–1: the share of a 2-voxel shell (2-pixel in 2D) round the A cell that is a B cell —
how ENCLOSED it is) and `.contains_n#<target>` (B cells with ≥ 0.5 of their shell on this A cell) — on
the label voxels. A share, not "inside a sealed hole": an engulfed fragment's vacuole is open in some
planes, or the fragment's label spills past it, so a hole-filling test found almost nothing on real
intravital data. Gate the share (e.g. ≥ 0.6) to say "enclosed". Both are
quantities to the same readers (`_SPATIAL_NUMERIC_MEASURE`, `spatial_cell_properties.json`). QC `nContacts`/`fracInContact` count A cells in contact with
ANY target (= what the pooled column reported), plus `nTargets`; a target with no cells is skipped
with `contact.no_target_cells`, and what an earlier run
wrote for it is emptied (no distance, not in contact). A per-target re-run leaves an earlier combined set in place (it is a
different measure) and names it in the log; drop it under Analysis runs.

**`pops_value_name(pops; default)`** gives the **segmentation** a single-segmentation task operates on,
**derived from its picked populations** — every picker value is value_name-prefixed (`"B/qc"`, and the
all-cells root `"B/"`; `"B/root"` parses the same — `_split_pop_ref` is the one grammar), so the segmentation is already implied by the selection. The spatial-analysis
tasks use this instead of a separate `valueNameSelection` dropdown (R parity — legacy had no
segmentation dropdown for the point/aggregate tasks, and used the one on `cellNeighbours` only to name
the output). The picker params are `acrossSegmentations:false`, so all refs share one value_name (the
first decides it; a mismatch `@warn`s). This is why picking a population fully determines both which
cells are read **and** where any output/annotation is written.

## Gating QC

Gating has no task run, so its QC is a **set check** (`app/src/qc_gating.jl`), run where cohort QC
runs: the *Check cohort consistency* button on the Gating page (`gating.flow`) and the Tracking page
(`gating.track`), and the end of every chain run (`chain_cohort_qc!`, docs/SCHEDULER.md → *Cohort QC at
the end of a run*). Per included image and segmentation with a stored hand-drawn map, it evaluates the
map without the populations a task wrote into it (`_aggregated_…`; `is_user_made_pop`)
(`computed_pop_tree`, `pop_stats`, `missing_gate_columns`) and the pure `gating_qc_findings` flags:

| code | when |
|---|---|
| `gating.missing_column` | a gate/filter reads a column this image's table lacks — names the pops it empties (`recompute!` makes them empty with only a log warning) |
| `gating.empty_pop` | the pop has no cells here, its parent has cells here, and it has cells on another image — the copied-gate-misses-a-shifted-population case |
| `gating.pct_outlier` | its % of parent is a cohort outlier against the other images (`_cohort_outliers`, the cohort thresholds — no gating constants) |

Findings and `metrics` (`nPops`, `nEmptyPops`, `nMissingColumns`) are banked per image as
`qc/gating.{flow|track}/{vn}.json`, so they show wherever per-image QC shows. Advisory, like all QC: an
empty or odd population can be biology, which is what the `long` text says. **A GUI gate edit does not
re-run the check** — the docs stand as of the last check, as cohort findings do; press the button again
after fixing a gate. The GET cohort route computes the same answer without writing.

## Gating engine

- Lives in Julia; operates on H5AD read via `label_props`.
- Gate types: rectangle, polygon (`gates.jl`) and the split gates slice and quadrant
  (`split_gates.jl`, below). Vertices in transformed space.
- `recompute!`: walk the tree in topological order, child membership = parent ∩ child
  gate. Cache the measurement matrix per image. Synchronous, in-process (no task pool) —
  interactive latency.
- Cascade `rename_pop!` (rewrite child paths) and `del_pop!` (remove descendants). `del_children!`
  is `del_pop!`'s other half: prune everything BELOW a population and keep the population, for
  re-gating from a gate you want to keep.
- **A population can be RE-PARENTED without redrawing it** — `move_pop!(m, path, newparent)` rewrites
  the pop's path and its whole subtree's (the same cascade `rename_pop!` uses; both are one path
  rewrite, shared in `_repath!`). Name, colour, gate/filter and children survive; what changes is
  **membership**, because a pop's cells are its own gate ∩ its parent's — lifting `/qc/B` out to `/B`
  re-derives it against all cells instead of the QC-passing ones. That re-derivation IS the operation,
  not a side effect. Rejected: a move into the pop's own subtree (a cycle), and one whose target path
  is already taken. `order` keeps its parents-before-children invariant (the moved subtree is
  re-appended after its new parent). Exposed as `POST /api/gating/pop/move` and the population
  manager's ⋯ → *Move under…*; before it existed the only way to change a pop's parent was to delete
  the branch and redraw every gate in it.
- **Runs follow a renamed or moved population.** A run names a population by path (`B/qc/cd4`, or
  `/qc/cd4` on its own label set), so every route that changes a path — `pop/rename`, `pop/move`,
  set-own-gate and set-cluster-pops renames, undo/redo of any of them, and a gating copy onto a
  target that already holds the source's uids (`POST /api/gating/copy`; `copy_gating!` keeps uids) — diffs the tree's uid → path index
  before and after (`follow_pop_paths!`, `app/src/rename_value_name.jl`) and calls
  `rename_pop_refs!` with each moved population's uid: the run log's params and `gates` stamps
  (archive included) and the saved form params (`funParams`, `funParamsByName`) are rewritten, the
  same way a label-set rename rewrites them. Without it the task-history dialog and
  chain-from-history point at a path that no longer exists, and `run_pop_reads` (the `used_by_runs`
  guard) stops covering the population. **The run follows the population, not the path:** each
  `gates` stamp carries the `uid` the run read (`run_gates`), and a run stamped with a different uid
  at the old path stays put — rename `/qc` → `/live`, add a new `/qc`, run on it, undo twice and redo
  the rename, and that run still names the new `/qc`. A run stamped before uids were recorded, and
  the saved forms, follow by path. So does every run on a gating-copy target (`by_uid = false`): the
  copy replaces the target's whole tree, so what a target run read at a path is what now sits there.
- **A selection moves or deletes in one mutation** — `move_pops!(m, paths, newparent)` and
  `del_pops!(m, paths)` (the manager's multi-selection, `pop/move` / `pop/delete` with `paths`): one
  save, one broadcast, one undo step, not N requests each rewriting the sidecar. `selection_roots`
  drops a selected pop whose ancestor is also selected — it moves or goes with that ancestor. A move is
  all-or-nothing: a target inside any selected subtree (a cycle), a taken target path, or two selected
  pops with one name landing under one parent refuses the whole selection before anything moves.
- **Time-agnostic**: gate eval is identical on timecourse segmentations (gates pooled
  cell-instances across timepoints) — no special code.
- **A gate's SHAPE can be changed without deleting the population.** `set_gate!` takes any `Gate`
  on a live pop, so rectangle ⇄ polygon is an in-place edit: name, colour, children and tree
  position all survive, and `_invalidate!` re-derives membership for the pop and everything under
  it. The population manager exposes it as one icon per gated pop (`convertGateKind` in
  `frontend/src/plots/gateGeometry.ts` rewrites the geometry, then `pop/set-gate`). Rectangle →
  polygon is the four corners — **lossless**, same cells. Polygon → rectangle is the vertices'
  **bounding box** — lossy and widening (the pop can only gain cells), so that direction arms
  before it fires. Both keep the channels and per-axis transforms, since the stored coords are
  already in transformed space.

### Split gates — slice and quadrant

A rectangle or polygon encloses ONE population. A **split gate** divides the whole plane, and every region
is its own population — drawing one adds them all at once (`POST /api/gating/pop/add-split`, one undo step).

- **Slice** — a dividing line of 2+ vertices (it may bend). Both ends run on to infinity, so the line splits
  the plane in two: `side: 1` is the region LEFT of the line's direction, `side: -1` the right. The GUI
  draws it with the slice tool (click vertices, double-click to end) and names the regions `name+` / `name-`;
  `+` is the side toward higher values (above a line that runs more across than up, right of one that runs
  more up than across — `positiveSide`, `plots/splitGeometry.ts`).
- **Quadrant** — a centre and four arms listed counter-clockwise; region `quadrant: q` is the sector from
  arm q to arm q+1. One click with the quadrant tool places the centre with arms along the axes, so
  sectors 1–4 are `X+ Y+`, `X- Y+`, `X- Y-`, `X+ Y-` (named from the axis labels). Dragging an arm handle
  tilts it — FlowJo's "spider" quadrant. An arm cannot be swung past its neighbour (the constructor
  refuses arms that are not counter-clockwise; the editor holds the arm at its last good spot).

Each region's population stores the SAME divider plus its own region, and the populations of one split
share a `group` id. **`set_gate!` moves the whole group**: an edit of any member rewrites every sibling under
the same parent with that `group` to the new divider, each keeping its region. So the regions always tile the
plane: every cell with finite values on both axes is in exactly one; a NaN/Inf cell is in none (as for
rectangle/polygon). The negative side is computed as "finite and not on the left", never as a second
polygon, so the two sides of a slice are exact complements even when a bent line's extension crosses itself.

**Axis swap.** A gate shown with its axes swapped is a mirror image: left becomes right, and
counter-clockwise arms run clockwise. `project_gate` therefore reverses the arm list (to stay
counter-clockwise) and mirrors the region (`side → -side`, `q → 4 - q` mod 4) — `mirror_region`; the
client's `transposeSplit` and `orientGate` apply the same rule, and `set_gate!` carries a sibling's region
across a swapped edit. Each axis transform is increasing, so a transform change never mirrors.

Display: the divider is drawn once per group (in ink), each region's name at the centroid of its visible
part; a split gate is never selected by a click inside it (its regions cover the whole plot) — its line
moves it, its vertices / arm handles reshape it. A region is built by closing the divider round a box
(`slice_left_polygon` / `quadrant_polygon` in Julia, the same in `splitGeometry.ts`); membership uses a box
padded past every cell, display the view box. The MCP `add_gate` proposes one too: a split adds every region
(`name+` / `name-`, or `name++`, `name-+`, `name--`, `name+-` for a quadrant), all or none; its `parts`
(`[{part, name?, colour?}]`, `part` = the suffix) give any of them its own name and colour.

### 1D gates — range and bisector, on a histogram

Picking **histogram** at the top of a gate plot's Y picker makes it a 1D plot of the X channel: the
browser asks for x = y = that channel and bins the values itself (`plots/histGeometry.ts`); highlighted
populations are drawn as outlines in their colours on the same count scale (backgating on a histogram).
Two tools draw on it (`app/src/gating/hist_gates.jl`):

- **Range** — an interval `[lo, hi]`, one population (drag across the histogram).
- **Bisector** — one `cut` splitting the axis: `side: 1` above it (`name+`), `side: -1` at or below it
  (`name-`). The halves share a `group` like a slice's sides (added together through
  `POST /api/gating/pop/add-split`, moved together by `set_gate!`), so every finite cell is in exactly one.

A 1D gate stores its channel as both `x_channel` and `y_channel` (and its transform as both). The engine's
two-channel plumbing — the columns `recompute!` fetches, the missing-column guard, plotmeta matching a gate
to the plot — then carries it unchanged; it is shown only on its channel's histogram. `gate_from_spec`
refuses a 1D spec naming two different channels.

**Rule gating — the valley rule.** A bisector may carry `rule: {kind: "valley", lo, hi, adjust?}` instead
of a fixed position: its cut is the most prominent valley of the PARENT's density whose position lies in
`[lo, hi]` (gate coordinates), re-found on every image and whenever the parent's cells change — so a gate
copied to a brighter image follows that image's dip. `valley_cut` is openCyto's `mindensity` idea (Finak
et al. 2014, doi:10.1371/journal.pcbi.1003806), written from the paper (openCyto is AGPL): a binned
Gaussian KDE with Silverman's bandwidth × `adjust`, on a grid over the 0.1–99.9 % range of the values
∪ the window (one far outlier on a linear axis no longer coarsens it); valleys scored by prominence (the lower flanking peak
minus the dip), and counted only when both sides are a population — the lower peak at least 5 % of the
tallest and the dip at least 20 % below it. Without those two floors a lone population's sparse low tail
read as a valley and lost ~1 % of its cells (checked on 8 PhenoCycler tissue images, 12 markers: the
two-population markers — cytokeratin, a CD20+ tissue, CD68 in two tissues — cut in the dip; one-population
markers now get no cut). With no valley in the window the stored `cut` stands and the outline carries
`rule_ok: false` (drawn dashed). `recompute!` resolves the rule on `parent_mask` cells (`resolve_gate`);
plotmeta resolves it on the same parent's values for the outline (`_child_gate_outlines(…; parent_raw)`).
Both go through `resolve_rules` (the gate and its flags from one search per ruled end) with the search
memoised per parent and window, so a bisector group's two halves cost one valley search, not four.

The window matters: a whole-axis window treats the pile of zero-intensity cells at the axis floor as a
population. A new rule's window is a fifth of the view either side of the clicked cut
(`defaultRuleWindow`); its ends drag on the plot, the cut itself does not (the rule places it).
Double-clicking a bisector's cut switches it between a fixed cut and following the valley; off, the cut
stays where the rule last put it.

**A range's ends** may each follow their own valley (`lo_rule` / `hi_rule`, each a valley window): the
middle population between two dips. An end whose window holds no valley keeps its stored value and its
line is drawn dashed (`lo_rule_ok` / `hi_rule_ok` on the outline, from `rule_flags`). Double-clicking an
end switches that end; dragging the range moves its windows with it. Where the two windows overlap they split
the overlap at its middle, and one ruled end beside a fixed end searches only up to that end
(`end_window`), so both ends can't land in one dip and a ruled end can't cross the other. The plot shades
those same windows (`histWindows`).

Hovering a window edge or a ruled line writes what it is beside it on the plot (`histTip`): a search
window edge, a cut at its valley, or "no valley in window" when the stored position stands in.

A Claude-moved split region (MCP set-own-gate on one half / sector) keeps its region and group
(`with_divider`), so its siblings follow. A divider re-sent the other way round (reversed slice vertices,
quadrant arms from another start) is turned back so each name keeps its cells; another kind or swapped
axes is refused (`_keep_split_region`). Renamed or recoloured (set-own-gate `name` / `colour`), a region
changes alone: its siblings keep their names and colours, and the group still moves together.

### Rule gates in 2D — a rectangle or polygon that follows its cloud

A rectangle or polygon may carry `rule: {kind: "follow", anchor?, adjust?}` (`app/src/gating/follow_rule.jl`).
The drawn shape is a template: on each parent it moves by how far the cloud it was drawn on moved, so a
strategy copied across a set follows each image's clouds. Its shape and size are the user's; only its
position follows.

- **Anchor.** When a follow gate is saved without an `anchor` — drawn, switched on, dragged on the plot,
  or added by Claude — the save path anchors it on that image's parent cells: from the shape's centre
  (a rectangle's middle, a polygon's area centroid), climb the parent's 2D density to the nearest mode
  and store that mode (`_anchor_follow_rules!` → `recompute!(…; anchor = true)` → `anchor_rule`). With
  no cloud found there (too few cells, a rare population, a centre on empty space) it stays unanchored:
  it stays where it was drawn on every image, flagged, and is tried again at its next save — anchoring
  on the centre instead would snap it onto whatever mode a climb reached elsewhere, though nothing moved.
  A copy of an unanchored gate is anchored on each target image's own cells at that image's next save.
  The plot never receives the anchor (`_rule_disp`), so an
  edit sent back from it is a new template, anchored again where it is saved. A copy to other images
  carries the anchor.
- **Following.** `resolve_gate` climbs from the anchor on the current parent and translates the shape by
  (mode − anchor). On the image it was saved on the climb ends where it started, so it does not move.
- **Density.** A binned 2D Gaussian KDE on a grid over each axis's 0.1–99.9 % range, bandwidth per axis
  0.9·min(sd, IQR/1.34)·n^(-1/6) × `adjust` (Silverman's rule in two dimensions); steepest ascent over
  each grid point's eight neighbours (`follow_mode`). openCyto's per-sample idea (Finak et al. 2014,
  doi:10.1371/journal.pcbi.1003806) as plain mode-seeking; nothing copied.
- **Miss.** Fewer than 20 cells, a mode under 5 % of the tallest, or a mode further from the anchor than
  the shape's own width / height: the stored position stands, the outline carries `rule_ok: false` and is
  drawn dashed. A gate jumping to a neighbouring cloud would be worse than one that stayed put.

On the plot: the naming bar of a new rectangle / polygon has a **follow** switch, and a selected one shows
the same switch on the bar above the plot (GateOverlay reports its selection, `select`; the switch is
marked `data-keeps-gate-selection` so pressing it keeps the gate selected) — or a double-click inside it
switches it (`plots/followRule.ts`);
off, it stays where the rule last moved it. Hovering its body writes what it does beside the cursor
(`followTip`). Plotmeta resolves it on the displayed parent's (x, y) values, swapped when the gate's axes
are (`_gate_outline`), from one density pass (`resolve_with_flags`), and sends `rule_peak` — the peak it
found, in display coordinates (`project_point`) — which the selected gate marks with a cross: on the image
it was saved on that is its anchor, so a cross on the wrong cloud says it locked onto a neighbour.

**Check images** (beside the switch, once the gate follows) shows where it lands on every image of the set before it
is copied there (`modules/gate/RulePreviewDialog.vue` → `GET /api/gating/rule-preview`). Each image
evaluates the map the copy would write (`plan_gating_copy`, which `copy_gating!` writes): the source's
whole tree, anchor included, its columns pointed at that image's channels of the same name — so the gate
lands on the cells the source's parent gates select there, not on whatever that image has now. It is
drawn alone on the image's gate-plot picture, dashed where it found no cloud, the peak crossed where it
did; an image the copy would skip (no segmentation, channels that don't match, an uncalibrated image for
a µm position gate) says why. Nothing is written. Cell gating only — its pictures are cell plots, and a track gate's rule runs on per-track rows. The picture is `plot-image`'s (`_gate_plot_picture`), which also dashes a missed rule and crosses
a peak (white over dark, so it reads on the dense core), so the agent's `gate_plot` shows the same.

### The gating plot's controls

The controls sit on the plot, FlowJo-style, so the plot keeps the panel (`GatePlotPanel.vue`):

- **Axis names are menus.** Click an axis name (dashed, with its transform beside it) for that axis's
  measure, per-track summary, transform and asinh cofactor; the Y menu also offers `histogram`. The name
  goes amber-marked when the server used another transform than the one asked for.
- **The population is a breadcrumb** above the plot: each ancestor is a link up the tree, the last crumb
  opens the population picker. On its right: a histogram's **count / % mode** and **stagger**, a 2D
  plot's colour-by measure, or — while a rectangle / polygon is selected — its **follow** switch.
- **The overlays are the legend**, top-right on the plot: the shown population, each layer by population
  name (the full image · segmentation · path in its tooltip), and **+ overlay**.

**Every population dropdown is one tree picker** — this breadcrumb, the overlay picker, the pairs panel,
the manager's filter / combination parents and a combination's terms, the board's gating-strategy start
population and a task's population param: `SearchSelect` fed by `popPickGroups` (`utils/searchSelect.ts`),
indented by depth with each population's colour and count, a branch folding under its chevron (or ← / →).
While searching the indent goes and each match names its ancestors, so two `s2`s under different parents
tell apart.

### Overlays on a gating plot

A gate plot's **overlays** put populations of **another segmentation** of the image, or of
**another image** of the set, on the plot's axes and transforms with its gates on top — "where does my
cut fall on the new segmentation", "does this gate hold on the other movies". Design and phases:
`docs/todo/GATE_OVERLAYS_PLAN.md`.

- **A layer** is an image + segmentation + pop type + population (`plots/gateOverlays.ts` `GateOverlay`),
  saved with the plot (`PlotState.overlays`, local to the plot) beside the highlights (`hl`, this tree's
  backgating). The **+** opens `GateOverlayPicker.vue`: From (this image first, then the set's), the
  image's segmentations (the base's preselected), and its populations. A layer from another image is
  marked *different image*: a crop has a subset of the cells, so it is not the same population.
- **Columns by channel NAME.** Each layer is read from `/api/gating/plotdata` with the base's `x`/`y`,
  its effective transform specs and the base's ids (`refImageUid`/`refValueName`).
  `plan_overlay_columns` (`app/src/gating/popmanager/copy.jl`) points each column at the layer's channel
  of the same name (`match_channel_columns`, the copy's rule) — a layer from an image with another channel
  order plots the same marker, not the same index. Unlike a copy, a channel column across two images
  that either image has no name for is refused, not read by index. Position columns are read in the layer tree's unit and
  converted to the base plot's tree (its pop type's, `refPopType`); a µm↔px axis with no pixel size on the side that needs one is refused.
- **A layer that can't be drawn says why**: the server answers 4xx with the reason (population not on
  that tree, segmentation missing, channel missing or ambiguous, column not measured, no pixel size), and
  the plot names it on one line under the legend. An empty layer is 0 cells.
- **Drawing:** 2D — dots in the layer's colour over the dimmed base, after the highlights, in chip order;
  the chips are the plot's legend (drag to reorder, click to remove). 1D — an outline per layer
  (`histGeometry.ts` `histogramView`). The y axis is **counts** or **% of mode**, the default once any
  overlay is on: each source (the base, each overlay) is scaled to its own peak, a highlighted subset to
  its base's, so a backgated subset still reads as a share and overlays compare by shape. **stagger**
  lifts each overlay one axis unit above the last, filled at low alpha (a ridgeline).
- **Pooled layers** ("From: all images where `<attribute>` = `<value>`"): one layer over every image of
  that attribute group (`poolImages`, the `attrGroupsOf` / `image_attr_groups` rule), picked on purpose —
  drawing never pools by itself. By default **equal cells per image**: each image's population count
  first (`/api/gating/stats`), then each read capped at the smallest non-empty count (plotdata `cap`,
  the evenly strided `_downsample`), so one big image does not drown the rest; the picker's switch takes
  all cells instead. The chip says what it drew (`MERTK · 4 images × 1,203`); an image it couldn't read
  is named on the skipped line. A pooled layer is never the base's tree, so it doesn't follow renames;
  it is re-read after a gate edit on a tree of its segmentation and pop type, since the base image may be
  one of its images (`movesWithBase`).
- **Renames:** a layer of the base's own tree follows a rename or delete like a highlight
  (`remapOverlays` in `watchPopRenames`); a layer of another tree is left alone, and its own tree's rename
  shows as "not found".
- **MCP:** `gate_plot` takes `overlays: [{image_uid?, value_name?, pop}]` and `y="histogram"`; the
  picture route (`/api/gating/plot-image`) draws them with the same rules and lists `layers` / `skipped`.

## Undo / redo

**Server history is only for the hand-drawn pop types** — `flow` (cells) and `track` (tracks), i.e.
`is_gating_pop_type`. A `clust`/`trackclust`/`region` edit mirrors set-wide through the client's
`mirrorUids` (one user action, N image sidecars), so stepping one image's tree back is not a coherent
operation. A dragged gate or a deleted population *with its children* is work you cannot get back any
other way, which is what this is for.

**Cluster pops: client-side history of strip clicks** (`utils/clusterAssignHistory.ts`). One click in
the shared cluster strip — including a move off another population — is one step, holding only the
cluster lists of the populations it touched. Undo writes those lists back through the same set-wide
`updatePop`, drops before gains (the server refuses a cluster in two pops). A step whose populations
no longer hold what it left them with (Claude's `set_cluster_pops`, another window, a deleted pop) is
discarded with the rest of its stack instead of overwriting the later change. Keyed per (set,
value_name, pop_type, run), capped at 50, held for the page's lifetime. Adding, renaming, recolouring
and deleting cluster pops are not in it. Same buttons and shortcuts as gating.

The mechanism is small because the document is: every mutation here is load → mutate →
`save_pop_tree!` of the WHOLE tree, so "the state before this edit" is just `to_tree` of what is still
on disk when the handler is about to save. History is therefore a ring of snapshots, not a set of
hand-written inverse operations — there is nothing to invert and nothing to keep in sync when a new
mutation is added.

- Recorded in **`_persist_and_broadcast!`** (`api/src/gating_api.jl`) — the one choke point every
  mutating handler already goes through, so a new mutation cannot forget to be undoable. It runs
  under `_POP_TREE_LOCK`, which the handler holds across load→save, so what is on disk at that moment
  is exactly what the edit is about to replace.
- Snapshots use `to_tree(…; include_transient=false)`: the napari selection is ephemeral server state
  re-injected on every read, and restoring a stale one would resurrect a selection the user cleared.
- Keyed per `(project, image, value_name, pop_type)`, capped at 50 steps, **in process** — session
  scoped on purpose, rather than growing `gating/{vn}.json` with an edit log nobody asked to keep.
- A step writes back through the same save+broadcast path an edit uses, so every open client
  converges the same way; it deliberately does **not** go through `_persist_and_broadcast!`, or
  stepping through history would record itself as a new edit. A fresh edit clears the redo branch.
- An entry is a *list* of (image, tree). Today every entry holds exactly one image.
- **The user's gating copy (`api_gating_copy`) is not undoable**: it can move populations a target already holds
  to other paths, and that target's runs with them, two onto one path included, which no later step can tell
  apart. It drops the target's undo and redo steps: they lead to trees from before the one it replaced. Claude's copy (`copy-own`) is one entry on **each** target; it skips an image where a population
  would change path, so its Undo restores the tree and touches no run.
- `canUndo`/`canRedo` ride on every mutation response, the pop tree GET and the broadcast, so the
  buttons settle in the same frame the edit lands in. Frontend: `useGatingStore().undo/redo`, the two
  buttons in `PopulationManager`, and Ctrl/⌘+Z · Ctrl/⌘+Shift+Z (window-level while the page is
  visible — `useWindowListener` — and guarded by `isTypingTarget` so it doesn't fire while you're
  renaming a population).

## Gate↔track composition (replaces the old GatingSet-then-track hack)

In the old system, "live" gating was hacked by building a flow `GatingSet` and tracking
it. The new design unifies via one engine + one cell table:

1. Gate cells (time-agnostic) → a flow population.
2. **Track** that population: the `tracking.bayesian_tracking` task (btrack) tracks either
   the whole segmentation or a gated flow population. For the gated case, **Julia** (the
   sole gate evaluator) resolves membership in-process via `cells_in_pop` and hands the
   label-ID list to the Python btrack runner — no CSV, no HTTP callback. btrack writes the
   lineage columns into the segmentation's `labelProps/{value_name}.h5ad` `obs`:
   `track_id, track_parent, track_root, track_state, track_generation, cell_id` (cells not
   in a track get `NaN`). See `app/src/tasks/tracking/bayesian_tracking.jl` +
   `python/cecelia/utils/tracking_utils.py`.
3. The result is a **live** population (gated cells that now have tracks).
4. Gate again on **track properties** if desired (deferred — see below).

`pop_df` for a live pop composes: membership = gate ∩ `track_id` present, joins
`track_id`/`centroid_t`.

### Gating on track properties — deferred (next phase)

The user-facing goal is to exclude tracks that are too short / too jumpy by **gating** on
track-level measures (e.g. *average track speed*, *average turning angle*), replacing the
old celltrackR-based post-track filters. This is **not** done yet and is a dedicated phase
to design together, for one concrete reason: gating on a track-level measure must show
**one point per track** (a 20-timepoint track is a single dot; selecting it pulls in all
its cells), which needs a per-track aggregation table + per-track plotdata/membership +
expand-to-cells — not a per-cell broadcast (that would render 20 dots per track). Note the
gateability constraint: the gating "channels" endpoint exposes only `X`/`var` feature
columns (`col_names(lp; data_type=:vars)`), so track measures must ultimately live as
gateable columns. The tracking task above writes only `track_id`+lineage — exactly what a
later phase needs to derive track aggregates and build the per-track gating view.

## Membership access (no CSV, no Python engine)

Julia is the **sole evaluator**. Membership is never written to the H5AD and there is no
per-pop CSV.

- **The viewer** is a pure consumer — it never evaluates gates. Two linked directions:
  - *show populations*: Julia resolves the in-scope segmentation(s) via `resolve_pops` (per-pop
    `value_name` + label IDs + colours); the viewer paints centroid points per (segmentation, pop).
    A blank scope shows ALL segmentations; a live gate edit scopes to the edited segmentation so it
    stays cheap. `resolve_pops` is **cached** per `(image, value_name, pop_type)` under `_gating_inputs_stamp`
    — same auto-invalidation as `pop_df` (`_POP_DF_CACHE`), so an unchanged segmentation is free
    even on a full refresh. The transient "Pick selection" pop is **excluded** here (it's the selection
    *source*; rendering it back would loop through the picker).
  - *cell selection (linked brushing)*: user picks a cell / draws a rectangle in the viewer →
    `POST /api/viewer/pick-cell` or `/api/viewer/pick-rect` → Julia stores the label ids and broadcasts
    the tree with a **transient selection population** so the flow plots highlight exactly those cells.
- **Python tasks / notebooks** get membership via a thin HTTP client
  (`python/cecelia/cecelia_client.py`) → `GET /api/gating/membership` (label IDs only; the
  bulk measurement columns are read locally from the H5AD via `python/cecelia/utils/label_props_utils.py`).
  `PopUtils(client=cc).pop_df(…)` (`python/cecelia/utils/pop_utils.py`) keeps its old signature. Same
  code path in notebook dev and shipped modules (the API is running in both). No
  `flowutils`/`juliacall` dependency.

### Transient populations (explicit-label membership)

Besides gate (`flow`) and filter (`live`/`clust`) membership, a `Population` may carry
`explicit_labels` — its cells **are** that label set (∩ parent), bypassing any gate. This backs
the napari cell selection: `add_pop!(m, "Viewer selection"; explicit_labels=ids, transient=true)`.
`transient` pops are kept in the in-memory map and the `gating:pop-tree` broadcast (so every
client and `pop_df`/`plotdata`/`stats` treat them like any population) but are **excluded from
`save_pop_tree!`** — they never reach `gating/{value_name}.json`. The API keeps the selection in
an in-memory registry keyed by `(task_dir, value_name)` and re-injects it into every served/
broadcast map; an empty selection clears it (the manager exposes a trash button →
`store.clearViewerSelection`, since there's no persisted pop to delete). Because a transient pop
can vanish between renders, `_plot_xy` returns empty data for an unknown pop rather than throwing
— a stale plot/highlight pointing at a cleared "Viewer selection" no longer 500s.

`_node_dict` emits a **`membership_sig`** (hash of the sorted label set) for explicit-label pops.
They have no gate/filter for the client to diff, so without this a resized napari selection would
update the manager's cell count (stats always refetch) but **not** the plots — the client's
per-pop version (`gateSignatures` → `popVersion`) only bumps on a signature change. The signature
now includes `membership_sig`, so resizing the selection shape refreshes the highlighted overlay.

**Reconnect resync (server restart).** Because the selection lives only in the server's in-memory
registry, a backend restart wipes it — but the browser keeps the old tree AND the persisted highlight
that referenced it (`shared.hl` in `moduleCanvases.json`), so on the same image the plot stayed greyed
(highlight → `showPops` on, but the membership fetch returns 0 points). `GatingPlots` now resyncs on WS
**reconnect** (`ws.status` → `connected` after a drop, guarded so it skips the first connect): it
refetches the pop tree, the fresh tree drops the transient pop, and the existing stale-highlight prune
watch clears the dangling reference (which then autosaves the cleaned `hl` back). The fix is
client-side; the server persistence was already correct.

## API & frontend

- **Routes** (synchronous, in-process): `GET /api/gating/pop-tree`; `POST/PUT/DELETE
  /api/gating/pop`; `POST /api/gating/pop/rename`; `GET /api/gating/plotdata`
  (transformed `Float32`, binary + JSON sidecar with extents + axis ticks);
  `GET /api/gating/summary` (quantiles + 1D counts
  + the joint grid — `axis_summary`/`grid_summary` in `gating/density.jl`); `GET /api/gating/stats`;
  `GET /api/gating/membership` (label IDs; **binary `Int32`** for large pops).
- **WS**: `gating:pop-tree` broadcast after any mutation (reuses `broadcast_ws`).
- **Frontend**: a 2D-canvas dot plot + a `canvas2D` overlay for gate drawing; density heatmap fallback above a point threshold; **re-entrancy guard**
  (`listeningToGating`) so server pushes don't re-emit gate mutations; multiple
  simultaneous panels; hierarchical population tree (generic for all 3 types). **No
  Plotly** for gating.
- **Channel-pairs matrix (read-only)**: the gating page's `+ Pairs` button (`GatingPlots`) adds a
  `GatePairsPanel` — the single plot's X/Y generalised to a *list* of channels, rendered as a
  scatter-plot matrix (GGally `ggpairs` layout) for choosing the best two channels to gate a population
  on: **lower triangle** = the scatters, **diagonal** = each channel's name (labels its row + column, so
  per-tile axis labels are dropped), **upper triangle** = each pair's Pearson correlation (reused from
  the mirror scatter's points — no extra fetch, text scaled by |r|). Only the lower triangle fetches, so
  it's N(N-1)/2 point clouds, not N². It draws NO gates, but shows the displayed population's child gate
  outlines on the matching scatter tiles and honours the SAME highlight pipeline as a normal plot
  (manager "eye" pops + transient napari cell-selection light up every tile). Shared with both flow and
  track gating (one `GatingPlots` host, keyed by `popType`). It reuses the shared `GateMontage` renderer
  (see [`docs/UI.md`](UI.md) → *Gate scatters*); the pure helpers are `plots/pairsMatrix.ts`
  (`buildPairDefs` / `reconcileChannels` / `estimateMatrixLoad`) + `plots/montage.ts` (`pearson`), all
  unit-tested. It honours the manager's
  **Axis** toggle (whole-dataset origin-0 vs autoscale-to-population) — alignment holds because a tile's
  x-range depends only on (x-channel, pop) and its y-range only on (y-channel, pop). Channel count is
  capped (8 → 28 scatter plots); above an estimated point-load threshold (pairs × population cell-count) a
  brief amber warning shows, with the numbers + the fix in its tooltip. The selection is pruned to the
  current segmentation's columns on a value_name switch (reseeding defaults if it empties).

### Live updates and manual apply

One rule for every canvas: **a gate write refetches only what shows a changed population** —
the redrawn, added or deleted pop and everything under it (`utils/popChanges.ts`,
`changedPopPaths`). The gating plots bump per-pop versions with it (`stores/gating.ts`
`popVersion`); the edit's own reply refetches the manager's counts of exactly those pops
(`statsToFetch`), and the broadcast that follows, like a fresh tree read, refreshes every count — it
also carries writes this tab did not make, and the server answers them from its membership cache; the summary and layout canvases key each panel's refetch off the pops it plots
(`seriesReloadToken`, ancestors included so a derived `/_tracked` follows its parent). A new
gate is never ticked, so it refetches no plot. One exception: a panel reading a cluster column
(measure, heatmap category or group-by — Track cluster frequency) follows **every** pop write,
because the cluster pops name its categories server-side (`clusterAwareFetchToken`).

**Manual apply** (the clock toggle on every population manager, `usePopSelectionMode`) holds two
things until Apply: the eye toggles (`stagedSel`), and the refreshes gate writes trigger
(`deferUntilApply`, `utils/applyHold.ts`) —

- **gating + cluster pages**: the viewer reload. Build a hierarchy on a large image and the
  viewer draws none of it until Apply, as the old R app's viewer flag did. The gating plots stay
  live — they are where you draw. A per-pop viewer toggle reloads the viewer at once, and the
  reload shows every held pop with it.
- **summary + layout canvases**: the targeted panel refetch. The picker list itself stays live, so
  a new pop can be ticked.

Apply, or switching manual apply off, runs everything held; Discard leaves held refreshes alone
(they are server-side changes). The chip counts both.

**The viewer follows the same rule** — the pop-out has its own stores, so a write reaches it as the
`cc.viewerOverlaysTick` ping, and the ping names its scope (`utils/viewer/overlayTick.ts`):

- **a colour or show change** (no pop's membership changed) — `look`: the tick carries every pop's
  colour + show, patched onto the arrays the viewer holds. Nothing is fetched. The colours are the
  gating map's, as the server's reply has them, so a recording (which reads the map) draws the same.
- **a gate add / move / delete / rename** — `pops`: only the edited (segmentation, pop type) layer
  refetches, and only its populations (`/api/viewer/overlays?part=pops`): the cells did not move.
- **anything else** (a task rewrote the table, the document switched) — `all`, the whole payload,
  which is also what a bare `<imageUid>:<ts>` tick from an older pinger means.

A write the main window's gating store did not make — Claude's `set_gate`, a copy onto this image,
a cluster write mirrored here — sends no ping. The viewer also follows the server's `gating:pop-tree`
push and turns it into the same tick (`pushTick`): the look of the pops whose colour / show moved,
the populations when membership did, nothing for a pick. The store's own writes carry `viewerTickFor`
(the image whose viewer it pings), echoed on the push, so that viewer leaves them to the ping and a
held look stays held until Apply. A held membership edit does show early if another writer then moves
a gate: that refetch reads the populations as the server has them.

Held pings widen rather than replace (`widerScope`): a held gate move then a colour change still
refetches the populations at Apply. Measured on a 608k-cell × 100-frame movie: the payload a gate
ping fetched was the whole movie (42 MB, 0.12–0.3 s server, ~0.11 s to parse); a membership change
now fetches 15 MB (0.03–0.05 s, ~0.03 s to parse) and a colour change nothing.

## Scale

10⁶ cells is a real target (static large images; live ~1000 cells × 180 timepoints).
Implications: 2D-canvas rendering with a density fallback; binary `Float32`/`Int32` transfer;
per-image measurement + membership caching in Julia; lazy column reads in `label_props`.

## Out of scope (this phase)

Lasso/transient selection; compensation; FCS import/export; flowWorkspace/cytolib compat;
clustering UI; tracking UI/task. `pop_df` *reads* `live`/`clust`, but their creation UIs
are later phases; only `flow` is wired to the gating UI now.

---

## Gating plot — rendering & UX hacks

Deliberate shortcuts in the plot stack (`components/plots/{PlotLayers,GateOverlay}.vue`, composited by
`GateScatterCell`). Know them before changing those components. Both layers are **2D canvas** — the
WebGL/regl layer these notes originally described was removed; see `docs/PLOTS.md` §0.


- **Pseudocolour is computed client-side, per point.** `plots/density.ts` `pointDensities` bins the
  transformed points onto a `DOT_GRID` (160²) grid, box-blurs it (≈ KDE) and samples it back per point,
  so **each dot is coloured by its own local density** — that per-point colouring is the FlowJo/OMIQ
  look, and a binned raster instead showed visible rectangles. The **blue-heat ramp**
  (`plots/flowColors.ts` `BLUE_HEAT_ANCHORS`, from R `.flowColorRampBlueHeat`, `flowHelpers.R:775`) is
  interpolated to 256 stops so the gradient is smooth, with the low end lifted off pure black
  (`#0b1a4d`) so sparse points stay visible on the dark theme. No server density call.
- **Colour by a third measure ("z"), FlowJo-style.** The colour button on a gating plot's bar (🎨 *density*) picks a THIRD
  measure, painted onto the dots as colour instead of the local density (points mode only — a contour
  ring describes a distribution, so there is no per-cell value to colour). `plotdata?z=<col>` then
  answers **triples** `[x,y,z,…]`, read in ONE pass with x/y so `z[i]` is the same cell as
  `(x[i],y[i])`; `plotmeta` adds `zExtent`/`zTicks`/`zUnit`/`usedZ`. Decisions worth knowing:
  - **The ramp's range is the WHOLE dataset (root), not the displayed population** — selecting a child
    must not re-map the colours, or the same cell changes colour as you walk the tree and two plots of
    the same measure can't be compared. (Same reason the axis ticks are root-derived.)
  - **…and it is a 2–98 PERCENTILE of it, not min…max** (`_ramp_range`). Measured on a real 3P spleen
    dataset (4471 cells, `Bcells-ubiTom` on logicle): p2–p98 covered **28%** of the full range, so
    min…max spent ~70% of the colour scale on a handful of outlying cells and the whole cloud came out
    one flat orange. This is the same clip a viewer applies for contrast limits, and it is not hidden —
    the colour bar is labelled with the clipped numbers, and values outside clamp to the ramp's ends
    (they stay visible, at the extreme colour). An AXIS keeps min…max: a gate is drawn against an axis,
    so it may not lie about where a cell sits. Nothing is gated on a colour.
  - **`z` is an axis in everything but geometry**: same measure list, same per-measure transform default
    (logicle for a marker, linear for a centroid), same auto-linearisation + amber override marker. The
    labels on the colour bar are RAW values inverted server-side — the client has no transform math.
  - **Same ramp as the density pseudocolour** (`flowColors.ts` `heatCss`, one lookup for dots and bar),
    so the two modes look alike; the **colour bar is what distinguishes them**, and it is drawn on the
    plot canvas (top-right, inside the plot area — the gating chrome has no third gutter) so the PNG
    export gets it for free and the SVG export emits it as vector.
  - A cell with **no value** for the measure is drawn in the dim ink, NOT at the ramp's floor (which
    would read as a real low measurement).
  - **Two ways to draw it.** `points` gives each dot the ramp (FlowJo's colour-by-parameter); **`binned`**
    fills each grid cell with the MEAN of the measure there, which is what to reach for when the cloud is
    dense enough that overlapping dots read as speckle. Same ramp, same legend, same colour bar — see
    `docs/PLOTS.md` → *`binned`*. The mode chip only appears once a measure is picked.
  - **Available on every gate scatter, read-only ones included**: the single plot (the bar's colour button), the
    channel-pairs matrix (`colour` row — one measure for the whole matrix) and the board's read-only
    gating-strategy view (⚙ → colour), each persisting the measure + scale in its own view state. A
    MONTAGE draws **one** legend for the grid, not a bar per tile (`ColourBarLegend`): every tile shares
    the ramp, and a bar inside a 200px pairs tile would cost more of the tile than it explains. A
    single-tile montage keeps the bar inside the plot, like the gating page.
  - The montage fetches the colour column **whatever the render mode is** (the mode only decides whether
    the dots use it), because refetching every tile on a points↔contour toggle is a worse trade than
    carrying one extra column. The single plot, which refetches on far less, leaves it off the wire.
- **Contours are client-side too, on their own grid.** `plots/contour.ts` runs **d3-contour** over a
  separate, more heavily blurred `DENSITY_GRID` (128²) at `CONTOUR_LEVELS`
  (`[0.05, 0.12, 0.24, 0.42, 0.65, 0.88]`) — d3-contour gives clean connected rings where the earlier
  marching-squares pass gave broken ones. Dots and contours deliberately use different grids/blurs
  (`DOT_*` vs `CONTOUR_*`) because the dot pass wants detail and the ring pass wants smoothness.
- **Population overlay reuses `plotdata`, no new endpoint.** For each highlighted pop, the panel
  GETs `plotdata?pop=<path>` — Julia still owns membership; the client only colours the returned
  subset (dots in `points` mode, a contour in `contour` mode). Heavy for very large/low-
  selectivity pops (canvas2D dots) — acceptable for gated subpops.
- **Gate editing without swallowing clicks on the plot.** In edit (off) mode the
  overlay sets its own `pointer-events:'auto'` ONLY while the cursor is over a gate handle/body —
  detected via a *bubbled* `mousemove` on the parent container (events bubble up from the base
  canvas even though the overlay is `'none'`) — and `'none'` otherwise, so empty-space clicks
  reach the base canvas. During a drag it shows a local `draft` gate; on release it emits `edit` and keeps
  the draft until the authoritative tree arrives (a `gates`-prop watch clears it) → no snap-back
  flash.
- **Smooth cross-plot propagation via per-pop versions.** Editing pop A's gate in plot 1 must
  update plot 2 if it shows A — *without a full reload*. `stores/gating.ts` funnels every tree
  update through `setTree()`, which diffs gate/filter signatures vs the previous tree and bumps a
  per-path `popVersion` for changed pops **and their descendants** (parent∩child). Each panel
  watches the version of its displayed parent (→ refetch base points only, no `plotmeta`, so no
  axis flicker) and of its highlighted pops (→ refetch just those layers). A canvas redraw is
  instant, so it's smooth. `setTree` is the *single* tree-update entry (HTTP response **and** WS
  broadcast both call it) — the diff is idempotent, so the duplicate doesn't double-fire.
- **Scope governs ALL manager options.** A bottom-of-manager toggle — **icons only** (globe =
  **global**, default; pin = **local**), no "Scope" label, sitting below the Options box — decides
  whether every option — highlighted pops (the **eye**, not the old
  global `show` flag), gate labels, line width, axis mode — applies to **all plots** (global, one
  shared value) or **only the active plot** (local, the plot's own copy). `GatingPlots` keeps a
  global value and a per-`Plot` copy of each; `panelX(p)`/`activeX` computeds pick by scope, and
  edits route to the global value or the active plot. The manager's controls reflect the active
  scope, so they change as you switch the active plot in local mode (cf. the old per-box
  `popLeaves`). Each `GatePlotPanel` just consumes the resolved props (`highlight`,
  `gateLineWidth`, `gateLabels`, `axisFromZero`).
- **Gates show on the matching axis pair, either orientation.** A panel draws the child gates of
  its displayed population whose two channels are the plot's two channels — in **either order**
  (R `.flowMatchGatingParamsForPop`). `orientGate()` returns the gate as-is for the same
  orientation, or **transposed** (swap x/y coords + channels + transforms) when the axes are
  flipped, so changing X/Y to a combo that has a gate reveals it (reactively, via `currentGates`).
- <a id="hiding-a-gate"></a>**Hiding a gate.** The manager's ⋯ → **Hide gate** / **Show gate** (only on a
  population that has a gate; on a multi-selection it covers every selected gated pop) stops its
  OUTLINE being drawn on every gate plot of the page — single plots, "All gates" and the pairs matrix —
  so it can't be clicked, dragged or edited there either. Display only: cells, counts and children are
  unchanged, and it is independent of the colour **eye** — hiding a gate leaves the highlight as it
  was, and showing it again never turns the colour on. The row carries a muted eye-slash ("Gate hidden
  on plots") so it can be found again. Stored as view state, not data: `hiddenGates` in the gate
  canvas's `shared` bag (`GatingPlots` → `useViewState`, keyed `gate:<popType>:<image>:<valueName>`,
  beside the eye's `hl`), never in `gating/*.json`; a rename carries it, a delete drops it. Not scoped
  (global/local): a hidden gate is hidden on every plot. The filter is `utils/hiddenGates.ts`
  (`visibleGates`) — `GatePlotPanel.currentGates` and `GateMontage`'s painted gates (at paint, so it
  refetches nothing). The read-only **gating-strategy** view does NOT honour it: it is a registry plot
  (Analysis board, summary canvases) whose job is to show what defines each population, it has no
  access to the Gate page's canvas bag, and a figure silently missing a gate would misstate the strategy.
- **Gate display options** live in `GatingPlots` (apply to all plots) and are edited in the
  manager's collapsible **Options** box (the panel header's chevron folds the population list
  away and keeps Options and the footer — every canvas side panel does this, open by default, remembered per profile; grouped into `plot` / `viewer` sub-headings): a **gate-labels** toggle (subtle
  population name centred above each gate — bold with a dark halo for legibility, drawn on
  `GateOverlay`; **on by default**), a **line-width** slider (gate stroke thickness) and a **dot-size**
  slider — the PLOT twin of the manager's "Viewer dots", scaling every dot on the scatter (base speckle,
  population overlays and the outlier tail together, so their relative sizes hold). Its default is
  `plots/density.ts` `DOT_R` = 0.7, the FlowJo speckle that reads on a dense cloud; a sparse cloud, or one
  carrying a colour-by measure, wants more. Passed to
  `GateOverlay` as `showLabels` / `lineWidth`. An **Axis** toggle — **whole-dataset scale**
  (double-diagonal icon, default) vs **autoscale-to-pop** (single-diagonal) — adds `x0/y0=1` to
  the plot queries. With it on, `plotmeta` sets each axis to `[transformed(0), transformed(full-
  dataset max)]` (the max comes from *all* cells, not the displayed pop) so the axis stays fixed
  when you select a population (FlowJo behaviour); off = autoscale to the displayed pop's extent.
  Either way the served extent is then **padded 3% of the span on each side** (`AXIS_PAD`,
  `_display_extent`) so a cloud piled against an axis is inside the plot, not on its border; the
  ticks still label the data range. **Drawing reaches past the border:** a rectangle drag is tracked
  on the window, and a press / polygon vertex up to `EDGE_REACH_PX` (24 px) outside the plot counts —
  every such point is pinned to the border (`plots/gateGeometry.ts`). The border is the padded edge,
  so a gate drawn to it encloses the edge cells and does not make the axes regrow. Nothing rescales
  while drawing — the alternative (grow the axes as the cursor nears the edge) moves the dots under
  the cursor mid-gesture.
- **Naming a drawn gate.** A finished shape goes to the panel as `pending` and the naming bar
  (`modules/gate/GateNameBar.vue`) opens over the plot's top-left. While it is open the gate stays
  painted where it was drawn (in the drawing accent, via `GateOverlay`'s `pending` prop) and the armed
  tool is **paused**: no cursor-following preview, no new shape from a click — a crosshair still tracking
  the mouse read as "the gate I drew is gone". Add, × or Esc ends it; × and Esc leave the tool armed
  (Esc only disarms when nothing is pending). Shift-adjusting existing gates still works meanwhile. The
  bar is one row that never wraps — the tool's icon stands for the kind, a quadrant shows "4 populations" —
  and the name box shrinks first, so it fits a ~200 px plot (`GateNameBar.browser.test.ts`).
- **Gate names dodge each other.** Every label on a plot is placed together: each starts where
  `utils/gateLabel.ts` / the split / 1D rule puts it, then `plots/chipPlacement.ts` `placeChips` pushes
  overlapping ones apart (vertically, when two wide names side by side have no room sideways — a
  quadrant's long `X+ Y+` names). The canvas, the PNG export and the SVG export all read the one
  placement (`GateOverlay` `placedLabels`), and the server raster (`api/src/gate_plot_render.jl`, the
  MCP plot picture) runs the Julia port `_place_chips`.
- **Displayed parent is owned by `GatingPlots` (per panel), not the panel.** So the manager can
  highlight the active plot's parent row and switch the highlight when you change active plots.
  Clicking a population row sets it as the active plot's parent; clicking it **again resets to
  root** (toggle). The panel's `parent` is a writable computed over the `update:parent` event.
- **Channel-name labels in the UI.** The X/Y selects and axis titles show the resolved channel
  name (`store.colLabel` → `utils/channelNames.ts` `channelLabel`: by the column's channel INDEX,
  `nuc_mean_intensity_2` → `nuc_<ch2>`, never by its position in `channels` — a secondary label
  store interleaves its columns; others unchanged) while the API still receives the raw column name. Mirrors `pop_df`'s default resolution (POPULATION.md).
- **Axis ticks** are abbreviated client-side (`262144` → `262.1k`, k/M/G) so labels don't crowd,
  and rendered with real tick marks + baseline lines; the plot has generous margins so axis
  titles don't sit on the box edge.
- **Smoother pseudocolour**: see the density bullet above (160² grid, box-blurred, bilinear-
  sampled, 256-stop ramp, lifted low end).
- **Overlay alignment is by construction, not by fighting a camera.** Both the base dots and the gate
  overlay are 2D canvases that map data→pixel through the same `viewExtents`, so they cannot drift
  apart. This replaced a fragile WebGL arrangement where providing x/y scales made regl re-fit its
  camera and zoom in, sliding the dots off the gates so gating caught the wrong cells; the workaround
  was a fixed identity camera. That whole class of bug is gone with the GPU layer.
- **Still no interactive pan/zoom.** The layers redraw on any `viewExtents` change, so the plumbing is
  there, but no wheel/drag handler is wired to change the extents (the canvas-level zoom in
  `useCanvasZoom` is a CSS transform over the whole panel, a different thing). No zoom is a
  product decision (the maintainer, 2026-07-27). If it is ever wanted, the work is a wheel/drag handler that
  edits `viewExtents`; hit-testing needs no change, since `GateOverlay` maps through the same extents.
- **Active panel + manager link.** `GatingPlots` tracks an `activePanel` index (orange border
  via `.panel.active`); clicking a panel activates it; the active panel watches `selectedPop`
  and sets its parent so the manager selection "shows up on the plot".
- **PopulationManager drag is clamped** to its offset-parent (keeps a 24px grab strip on every
  edge, never above the top) so the floating window can't be dragged off-frame and lost.
- **Linked brushing.** The gating bar has `pi-mouse-pointer` *pick cell* and *pick rectangle* buttons
  that hand a click / drag off to the browser viewer's picker
  (`/api/viewer/pick-cell`, `/api/viewer/pick-rect`). The picked cells arrive back (via
  `gating:pop-tree`) as a **transient "Pick selection" population** (cyan `pi-map-marker` row, no
  rename) which `GatingPlots` auto-adds to the highlight set, so the spatially-selected cells light
  up in channel space. Its row has a **trash button** (`store.clearSelection` →
  `/api/viewer/pick-clear`) that clears the selection and prunes it from every plot's highlight set
  (so a plot with no other selection reverts from the dimmed backdrop to normal pseudocolour /
  contour). It is never persisted, so there is no pop to delete. The manager's per-pop `pi-images`
  column toggles a pop's viewer visibility (its `show` flag) and re-pushes via
  `store.refreshViewerPops` (silent). Its Options box is plot-only (gate labels, line width, dot
  size, axis; none in cluster mode): the viewer's point size (per-set `settings.get/setPointSize`)
  is set in the viewer's Populations section, not here. The *Show populations* preference
  re-pushes live on every `gating:pop-tree` while on, so the viewer overlay tracks gate edits / pop
  add-remove as you gate — driven by `handleGatingChange` in `composables/useViewerAutoShow`, which
  `App.vue` mounts app-level. The
  transient selection pop is **not** pushed back to the viewer as a population (it is the selection
  *source* — a round trip would loop through the picker). The viewer marks it itself instead
  (`composables/useViewerPickSelection` follows `gating:pop-tree` and reads the membership): every
  dot outside the selection dims to `PICK_DIM`, and the picked cells get the pick outline when their
  segmentation's mask is drawn. Transient UI state — movies and stills never show it.
