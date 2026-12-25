# Data Model

AnnData conventions and cell-level data storage for cecelia-feijoa.

---

## AnnData output (`.h5ad`)

Each measured label set produces one AnnData file:

```
{task_dir}/labelProps/{outputValueName}.h5ad
```

### Structure

| Slot | Content |
|---|---|
| `obs` | One row per cell. Index = cell label ID (string). No extra columns by default. The `tracking.bayesian_tracking` task adds lineage columns: `track_id`, `track_parent`, `track_root`, `track_state`, `track_generation`, `cell_id` (`NaN` for untracked cells). `tracking.track_measures` adds the **per-cell** motility columns `live.cell.speed`, `live.cell.angle`. See `docs/TRACKING.md`. |
| `var` | One row per feature. Index = feature name (see below). |
| `X` | Float32 feature matrix (cells × features). Contains all morphology and intensity columns. |
| `obsm["spatial"]` | Float32 `(n_cells, n_spatial_dims)` — centroid coordinates in array order (Z, Y, X for 3D; Y, X for 2D). |
| `obsm["temporal"]` | Float32 `(n_cells, 1)` — timepoint index (0-based). Present only for timecourse images. |
| `uns["spatial_cols"]` | Explicit axis names for `obsm["spatial"]` columns — `["centroid_z","centroid_y","centroid_x"]` (3D) or `["centroid_y","centroid_x"]` (2D — including a single plane stored with a length-1 Z, which is measured as 2D, the same `is_3D()` rule segmentation uses). NOT skimage's positional `centroid-N` (see below). |
| `uns["temporal_cols"]` | Name for `obsm["temporal"]` (always `["centroid_t"]`). |

> **Centroid axis names are explicit and read by name, never by position.** Columns are
> `centroid_x`/`centroid_y`/`centroid_z` (present axes only) + `centroid_t` — matching the old R
> convention. Consumers select the axis they want via `centroid_columns(lp; order=[:x,:y,:z])` and map
> physical resolution per axis (`physical_size_for_axis(img, axis_of(col))`); the positional
> `centroid-N` names skimage produces are renamed at measurement time and are **rejected on read**
> (the reader errors — run the converter, see `docs/todo/CENTROID_AXES_PLAN.md`). This avoids the
> silent 2D mis-scaling that trailing-position alignment invites (celltrackR wants x,y,z; skimage
> stores z,y,x).

> **Centroids on disk are ALWAYS in PIXELS — and `centroid_t` is always a FRAME index.** Nothing ever
> writes scaled coordinates back: the only writers are the producing tasks (`measure_utils._to_anndata`,
> `branching_run.py`, `legacy_migrate`), and every write-back path appends *derived* values that are
> already physical (`live.cell.speed` in µm/min, `…cell.min_distance#…` in µm, aggregate/cluster ids,
> HMM states, track lineage). So reads and writes cannot disagree about units.
>
> Conversion to µm therefore happens on **read**, in exactly one place per language —
> `scale_centroids!` (`app/src/label_props.jl`) and `label_props_utils.scale_centroids` (Python) —
> reached from `pop_df(…; centroids = :physical)`. Do not re-derive `[sz, sy, sx] × centroid`: five
> copies of that expression is how tracking ran in pixels while its own measures reported µm/min
> (PR #491). Physical sizes come from `img_physical_sizes`, which defaults a missing axis to `1.0`, so
> a consumer that *reports* µm must check `img_is_calibrated` first — "uncalibrated" and "calibrated at
> 1.0 µm/px" are otherwise the same number.
| `uns["intensity_measure"]` | `"mean"` or `"median"` — which statistic was used for channel intensities. |

### Companion per-track table — `{value_name}__tracks.h5ad`

A tracked segmentation gets a second AnnData file alongside the per-cell one, holding **one row
per track** (written by `tracking.track_measures`, see `docs/TRACKING.md`). Double-underscore
suffix keeps it distinct from a segmentation named `{x}_tracks` and is reserved
(`is_reserved_value_name`); path helper `img_track_props_path(img, value_name)`.

**This sidecar is how you ask "is this image tracked".** `img_track_value_names(img)` lists the
value_names that have one (a `readdir`, no HDF5 open — the twin of `img_branch_value_names`), and it
rides on the image payload as `trackValueNames` so the frontend can answer locally. Do **not** answer
it from the run log: a project migrated from the R version — or tracked before the run log existed —
has no `tracking.*` entry while its tracks sit on disk, which is exactly how the guide picker came to
tell a fully tracked project it "needs a tracked image". The run log records *which runs this app
executed*; the sidecar records *what the image has*. It is also stricter than `is_tracked` (which only
asks whether `track_id` reached the cell table's obs): the sidecar means the track MEASURES landed,
which is what `track_props`, `clustTracks.cluster` and the behaviour HMM actually consume.

| Slot | Content |
|---|---|
| `obs` | One row per track. Index = `track_id` (string). Per-track lineage: `track_root`, `track_parent`, `track_state`, `track_generation`. |
| `var` | The per-track measures (gateable): `live.track.speed`, `.duration`, `.trackLength`, `.displacement`, `.straightness`, `.displacementRatio`, `.outreachRatio`, `.meanTurningAngle`, `.overallAngle`, `.asphericity`. |
| `X` | Float32 `(n_tracks, n_measures)`. |
| `uns["cecelia_table"]` | `"tracks"` — marks the file as a per-track table. |

Read it through the same `LabelProps` chain (the reader is grain-agnostic — `label` = `track_id`
here). The unified accessor surfaces it as `pop_df(img, "live", pops; granularity=:track)` — see
`docs/POPULATION.md`.

### Clustering output — `clusters.{suffix}` obs + `obsm['X_umap.{suffix}']`

The Leiden clustering tasks write their result back through the `LabelProps` writer (no new files):

| Producer | Writes into | `clusters.{suffix}` | `obsm['X_umap.{suffix}']` |
|---|---|---|---|
| `clustPops.cluster` | the per-**cell** `{value_name}.h5ad` | one code per cell | per-cell 2-D embedding |
| `clustTracks.cluster` | the per-**track** `{value_name}__tracks.h5ad` | one code per track (`label`=`track_id`) | per-track 2-D embedding |

- **`clusters.{suffix}`** holds **integer cluster codes** (not strings) — the stack auto-detects
  integer obs as a categorical code set. A `clusters.*` **name-rule** in `_is_categorical_col`
  (`track_props.jl`) pins it categorical even when a high-resolution run exceeds the integer-level
  cap (codes are never a count). The `{suffix}` lets multiple resolutions / re-clusterings coexist.
- Both run **set-scope** (clustered jointly across the selected images), so codes are comparable
  across the set. They feed the `clust` / `trackclust` pop types (cluster membership = a `clusters.{suffix}`
  filter) — see `docs/POPULATION.md`.
- `obsm['X_umap.{suffix}']` is the plotting embedding (the UMAP chart reads it); written only when
  *Calculate UMAP* is on.
- Track runs also write the **behaviour axes** on every run (no toggle; computed from the same
  neighbour graph): `obsm['X_diffmap.{suffix}']` (DC1, DC2: diffusion components, each flipped so its
  strongest-correlated feature is positive) and `obs['path.{suffix}']` (diffusion pseudotime, 0..1,
  rooted at the low end of DC1, or the high end with *Reverse path*). `path.{suffix}` is an ordinary
  numeric track measure. Axis names (top features + Spearman ρ) and the root's cluster are recorded as
  `behaviourAxes` on the run's `.clustfeatures.json` entry. See `docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md`.

### HMM state output — `live.cell.hmm.state.{colName}` obs + `{props}.hmmfit.json`

`behaviour.hmm_states` (set-scope, one joint fit) writes integer state codes (as Float64; NaN = not
decoded) into every segmentation it read, and beside each table a **fit record** on the
`{props}.hmmfit.json` sidecar, keyed by `colName`:
`modelMeasurements, numStates, pops, preprocessing, logLik, nParams, nObs, aic, bic, iterations,
converged, partOf, at`. Only `modelMeasurements` drove the states — any other measure plotted
against them is a correlate. `logLik` is of the preprocessed observations, so two runs compare only
when pops, measures and preprocessing match. Read it with `hmm_fit_entry(props, colName)`; runs fitted
before the record existed have none. Deleting the run drops its key; so does a re-run under the
same `colName` that fits nothing. A re-measure, re-track, track correction or track-set delete
drops the state columns, so each one prunes every key whose state column the table no longer
carries (`prune_stale_hmmfit!`). A record never outlives its column. The HMM run delete, track-set delete, re-track and track correction also drop the gone runs' QC
(`prune_stale_hmm_qc!`: each `{vn}.{colName}` record whose columns are gone, and the legacy bare-`vn`
record with the last HMM column). So does a standalone re-measure; inside the correction composite
(its run id matches the snapshot's stamp, `_carryover_from_this_run`) the re-measure leaves the QC —
QC has no snapshot to restore from — and the composite's restore prunes it once it knows which columns
came back. Cluster QC follows the same rule on the same paths (`prune_stale_cluster_qc!`, beside
`prune_stale_clustfeatures!`; a track-measures rebuild, a re-track and a track-set delete prune the
per-track table's `clustTracks.cluster` QC). The re-measure and the restore prune every cell-table family's QC the same way — aggregates, contacts, lens scores and motifs too (`prune_stale_cell_run_qc!`). Both go through `prune_stale_run_qc!`
(`app/src/qc/run_qc_prune.jl`), which keeps a record another segmentation's live run files under the
same name — value names hold dots, so `B.x.json` is B's run `x` or segmentation `B.x`'s legacy
record. The aggregate, contact and cluster run deletes use it too. A re-measure prunes even inside
`segment.correct_measures`: that composite's snapshot phase keeps a copy of the `hmmfit` and
`clustfeatures` sidecars, and its restore puts back the records whose columns it brought back
(`app/src/tasks/segment/carry_over_sidecars.jl`) — only within the same composite run: the copies are
stamped with its run id, so an aborted run's leftovers are never restored. Why and how it's used:
`docs/todo/HMM_FIT_QUALITY_PLAN.md`.

All three per-run manifests — `clustfeatures`, `motiffeatures`, `hmmfit` — go through
`app/src/run_sidecars.jl` (`props_sidecar_path` / `read_props_sidecar` / `put_props_sidecar_entry!` /
`drop_props_sidecar_keys!`). A segmentation rename/copy carries them by the `{vn}.` prefix rule.

### Motif discovery output — `motif.*.{suffix}` obs

The `behaviour.motif_discovery` task (set-scope) writes sub-track motif discovery back through
the `LabelProps` writer, on the SAME segmentation the pops came from. Column names are
**unsuffixed** — matching the HMM convention (`live.cell.hmm.state.movement` in every
`{vn}.h5ad`) so that B and T pops co-plot on one axis. The per-run manifest (feature list,
`partOf`) lives on the `{props}.motiffeatures.json` sidecar, keyed by suffix.

| Column | Where | Type | Meaning |
|---|---|---|---|
| `motif.class` | `{value_name}.h5ad` per-cell obs | categorical string | e.g. `"Motif 1"` — span-broadcast over each instance's window; overlap resolved to the highest-confidence class (Decision 9) |
| `motif.distance` | same | Float32 | DTW distance from the instance's window to its class medoid (lower = more confident) |
| `motif.instance_id` | same | Int | per-run instance UID: the instance that labelled this cell. An overlapped instance leaves no other record |
| `motif.sequence` | `{value_name}__tracks.h5ad` per-track obs | categorical string | meant as `"A_B_A_C"`, one class per instance in time order; written with one entry per labelled **frame**, so an 8-frame motif repeats its class 8 times (#3402). An image a re-run finds no motif in keeps the old run's column (#3427) |

- **The h5ad file's own value_name is the pop namespace** — `T.h5ad` carries T-pop's motif
  columns, `B.h5ad` carries B's. A per-vn suffix on the column name would just repeat what the
  file path already says and would fork the column identity across pops, breaking co-plot.
- Task `pops` param requires all populations to come from a single segmentation
  (`acrossSegmentations: false`); a run therefore writes to exactly one `{vn}.h5ad`.
- **Cells outside any instance's window are left unset** (categorical missing / NaN Float32);
  they're not "unassigned" — they simply had no motif discovered under them. Coverage is
  intentionally sparse (P1 on `zolIMa/fXgbTl` covered ~3.6% of cells, cohort scale on `4kS67f`
  reached ~9% on T-cell pops).
- The per-run sidecar `{props}.motiffeatures.json` records feature list + partOf UIDs +
  `resolutionLockedAt` (Decision 8's advisory receipt). Family `"motifs"` to prevent clashing
  with a sibling `clustfeatures.json`/`regionfeatures.json` on the same suffix.
- **What a run compares.**
  - *Finding* runs within one track, on speed, turning angle and HMM state, each z-normalised per window.
    The three distances to the same other window are averaged. Any two windows with a constant state match
    on state, whichever states they are. The other window may overlap: its start must be more than a
    quarter window away, so 3 frames for an 8-frame window.
  - A window with a missing value is skipped. The turning angle is missing on a track's first two cells,
    next to a missing frame and where a cell didn't move, so no window spans a gap, and a track needs
    window + ¼ window + 3 frames (13 for 8) to have any match.
  - *Grouping* is DTW on the unscaled values, so the angle in degrees decides the class (#3401). Leiden runs
    on a neighbour graph of up to 15 windows, at resolution 0.5 and a fixed seed: the same input gives the
    same classes. *Target classes* and *Lock resolution* change nothing.
  - The top K windows are kept at any distance, neighbouring positions of one pattern included, so a run on
    tracks with nothing recurring still returns classes. The run log gives the range of the kept distances (`MP min`, `max`).
    A pattern each track shows once isn't found (#3052).
  - A cell in several windows takes the one nearest its class medoid. `Motif 1` is the class with the most
    windows of that run, so the numbers don't carry over to another run.
- See also: the `motifClassFrequency` plot (`app/src/plotDefinitions/motif_class_frequency.json`),
  which reads `motif.class` via the `obsMeasurePatterns` shape used by `hmm_state_frequency`
  — same three popTypes, same granularity, same measure-name shape.

### Feature names

**Morphology (2D)**

| Column | Meaning |
|---|---|
| `area` | Pixel count |
| `perimeter` | Perimeter length |
| `eccentricity` | 0 = circle, 1 = line |
| `orientation` | Angle of major axis (radians) |
| `major_axis_length`, `minor_axis_length` | Ellipse axis lengths |
| `solidity` | area / convex_area |
| `extent` | area / bbox area |
| `convex_area` | Convex hull pixel count |
| `equivalent_diameter` | Diameter of circle with same area |
| `feret_diameter_max` | Maximum Feret diameter |
| `aspect_ratio` | minor / major axis |
| `perimeter_to_area` | Compactness proxy |
| `oblate` | Circularity: 4π·area / perimeter² |
| `centroid_y`, `centroid_x` | Y, X centroids (lifted to `obsm["spatial"]`, not in `X`) |
| `bbox-0` … `bbox-3` | Bounding box rows/columns |

**Morphology (3D basic)**

Counts and positions are in voxels; axis lengths are in µm (`uns["shape_units"] = "um"`). An image
missing the pixel size on any axis is measured on the voxel grid instead (`"px"`, with a log
warning). A table without the key predates the µm fix: its 3D axis, ellipticity and mesh values were measured on the
voxel grid and are distorted whenever Z is sampled coarser than XY — re-measure.

| Column | Meaning |
|---|---|
| `area` | Voxel count (× voxel volume = µm³) |
| `extent` | area / bbox volume (unitless) |
| `equivalent_diameter_area` | Diameter of the sphere with the same voxel count (voxels) |
| `euler_number` | Topological Euler number |
| `major_axis_length`, `interm_axis_length`, `minor_axis_length` | Full ellipsoid axes from the second moments, µm (`2·√(5λ)` of the µm covariance) |
| `ellipticity_oblate`, `ellipticity_prolate` | minor/major, major/minor |
| `ellipticity_interm_oblate`, `ellipticity_interm_prolate` | minor/interm, interm/minor — leave the major (often PSF-stretched Z) axis out |
| `centroid_z`, `centroid_y`, `centroid_x` | Z, Y, X centroids in voxels (lifted to `obsm["spatial"]`, not in `X`) |

**Morphology (3D extended, `extendedMeasures=true`)**

Additional columns from a trimesh mesh built in µm (marching cubes at the image's voxel spacing). The
axis lengths and ellipticity are the SAME moments-based values as the basic path.

| Column | Meaning |
|---|---|
| `surface_area` | Mesh surface area, µm² |
| `volume_mesh` | Mesh volume, µm³ |
| `convex_hull_area`, `convex_hull_volume` | Convex hull, µm² / µm³ |
| `euler_number_mesh` | Mesh Euler number |
| `solidity` | `volume_mesh / convex_hull_volume` |
| `surface_to_volume` | `surface_area / volume_mesh`, µm⁻¹ |
| `sphericity` | Sphere area (same volume) / actual surface area |
| `feret_diameter_max_mesh` | Longest side of the mesh's axis-aligned bounding box, µm |

**Intensity**

| Column | Meaning |
|---|---|
| `mean_intensity_{c}` or `median_intensity_{c}` | Per-channel intensity for channel index `c` (base labels) |
| `{ltype}_mean_intensity_{c}` | Intensity within secondary label type (e.g. `nuc_mean_intensity_0`) |
| `af_{measure}_intensity_{c}` | Autofluorescence-corrected copy of channel `c` (`segment.afCells`), shown as `af_<channel>` — see below |

**Per-cell QC counts (obs, not X)**

| Column | Meaning |
|---|---|
| `clipped_voxels_{c}` | The cell's voxels at channel `c`'s detector ceiling (float64 count, 0 = none). Only for channels the import probe found clipped, and only when measured from the `default` image — absent otherwise (not checked, not 0). Kept out of X so it never joins a shape or clustering feature list; filter on it to leave clipped cells out. A gate copy or a gate-plot overlay matches it to the other image's channel by name, like an intensity column (`match_channel_columns`). `docs/SEGMENTATION.md` → *Clipped cells* |

### Autofluorescence-corrected intensities — `af_{measure}_intensity_{c}`

`segment.afCells` (Segment → Measure, *Correct autofluorescence (per cell)*) is for cyclic multiplex
panels (PhenoCycler, IBEX, CODEX). Every marker read through one fluorophore carries that cell's
autofluorescence in the fluorophore's band, so markers on one dye rise and fall together. The task
estimates each cell's background per dye from the lower quartile of its OTHER markers on that dye (the
minimum when there are two, so one co-expressed partner cannot set it) and writes a
corrected copy of every channel on a dye with ≥ 3 markers as a feature column. The measured columns stay.

- **Columns.** `af_` + the table's own measure (`af_mean_intensity_41`). The channel-name resolver treats
  `af` like any prefix, so pickers, task params and stored feature lists name it `af_CD4`. Pickers list
  them under their own heading, *AF-corrected channels* (`measureGroups.ts`). Gates store raw columns as
  always. Units are the measured intensity units and the correction is a linear subtraction (AF adds
  photons), so a positive keeps its specific signal whatever its cell's autofluorescence; only AF above
  the cleanest 2 % of cells is removed. The per-marker slope is fitted on the half of the cells nearest
  the fit, so up to half the table can be positive without flattening it.
- **Which channels share a dye.** `dye` (default) reads each channel's `dyePreset` from the acquisition
  record (else its emission filter) — the PhenoCycler reader records it per channel. `order` puts channel
  markers by position, the k-th with the k ± *Markers per cycle*-th, for a file with no record. *Nuclear
  stains* are taken out first, so a leading, per-cycle or mid-stack stain never shifts the cycle; leaving
  a marker as measured doesn't either. Empty, they are found by name (DAPI, Hoechst, DRAQn, SYTOX,
  nuc-/nuc_, `DNA_n`, also after a prefix like `Ch1_DAPI`) and the run log names what it picked. In `dye` mode a nuclear stain on its own dye has
  < 3 channels and is left alone.
- **Scanner AF subtraction does not cover it.** The validation data had `afSubtracted` on every channel
  and still carried it; unlike the image-level AF correction this task does not skip those channels.
- **Re-measuring re-applies it.** `segment.measureLabels` rebuilds the table, which drops the `af_`
  columns; when the old table had them, the re-measure re-runs this task on the new values with its last
  run's settings (`af_cells_reapply!`), logged as its own run so nothing reads as stale. A re-run clears
  every `af_` column first.
- **QC.** `sameDyeBefore` / `sameDyeAfter`: mean Spearman between markers on one dye. A warning when no
  dye has 3 markers, or when less than half of the shared signal went (the grouping is probably wrong).

**Validation** (HuBMAP intestine PhenoCycler, one image, 60 markers, 152,689 cells): same-dye correlation
0.41 → 0.09 (other-dye 0.24 → 0.06). Exclusive pairs stopped co-varying (CD4–MUC2 0.72 → 0.17, CD3–CDX2
0.36 → −0.44), and inside the cells a pooled clustering had called "Low signal", CD4–CD8 went 0.80 → 0.12.
It also takes some real co-expression with it — CYTOKERATIN–CDX2 0.88 → 0.82, CD38–CD138 0.63 → 0.24
— which is why the measured columns stay beside it. A first version subtracted in arcsinh space and
reached 0.02, but that divided at the bright end (the same positive read half as bright on a high-AF
cell); `test_result_review_af_units.py` pins it. Removing a spatial background instead (10th percentile
of the 300 nearest cells), or smoothing the per-cell estimate over 25 µm, left 0.42 / 0.32: the
autofluorescence follows cell types, not a field across the tissue.

**Across the set** (the same panel, 8 images, 808–171,845 cells; dye groups from the acquisition record):
same-dye 0.38–0.44 → 0.06–0.11 on seven, 0.17 on the eighth (a small, stroma-heavy image with a third of
the others' DAPI, other-dye 0.35 → 0.14). CD4–MUC2 0.69–0.91 → 0.14–0.66. What is left is cycle-ordered:
same-dye markers in ADJACENT cycles still correlate 0.16–0.29, markers ≥ 3 cycles apart 0.03–0.08. Part
of that is the panel (related markers sit in consecutive cycles: IgM–CD20, CD3–CD8), part looks like
carry-over on a few pairs (CD20 → CD3, FAP → CD163), but it has no consistent direction (59 % of
adjacent pairs lean forward). Three variants were tried and rejected: a second pass removing a component
shared across ALL dyes (no change — the residual is not cross-dye), and a background from the ±2 / ±4
nearest cycles only (same-dye 0.09 → 0.14, distant pairs rose, and it cut IgM–CD20 0.57 → 0.30).

---

## ccid.json `label_props` field

```json
{
  "label_props": {
    "default": "default.h5ad"
  }
}
```

Flat `Dict{String, String}` — value_name → h5ad filename (relative to `{task_dir}/labelProps/`).

Written by `measure_labels.jl` on task completion. Read by `_load_image` into `CciaImage.label_props`.

---

## Reading `.h5ad` — the `LabelProps` chain (the standard data-access idiom)

**All cell-level reads go through the `LabelProps` chain — use it everywhere, don't hand-roll
HDF5 access or read the whole table and filter afterwards.** Keeping one idiom means the access
pattern is consistent across the app and the read/transform logic can change in one place.

H5AD reads go through the **Julia-native** `LabelProps` reader (`app/src/label_props.jl`), which
reads HDF5 directly via `HDF5.jl` — pure Julia, no Python on the read path (writes go through a Python
subprocess; see `ARCHITECTURE.md`). It is
**lazy**: column selection, row filter, and sort are recorded as pending state; HDF5 I/O happens
only inside the terminal `as_df` (opened in a `do` block — no leaked handles), and only the
requested columns are read from `/X`.

Build a view with `label_props(...)`, refine it with chain verbs, finish with `as_df`. Use the
left-to-right `|>` pipe form; verbs that take an argument have a **curried one-argument form**
(below) so they compose without a `v -> verb(v, arg)` lambda:

```julia
# intensities + label
df = label_props(img; value_name="B") |> view_channel_cols |> as_df

# specific columns only (reads just these from /X)
df = label_props(img; value_name="B") |> select_cols(["area", "mean_intensity_0"]) |> as_df

# centroids from obsm/spatial + temporal
df = label_props(img; value_name="B") |> view_centroid_cols |> as_df

# row filter by label — push it INTO the reader, don't post-filter the DataFrame
df = label_props(img; value_name="B") |> select_cols(["x","y"]) |>
     filter_rows(label_ids; by=:label) |> as_df
```

**Chain verbs** (each takes the view first and returns it, so they compose):

| Verb | Effect |
|---|---|
| `select_cols(lp, cols)` (alias `view_cols`) | read only these var/obs/centroid columns; an intensity column may be named by its **channel name** (e.g. `"CD4"`, `"nuc_CD4"`) — the reader resolves it to the raw `{measure}_intensity_{i}` column and returns it under the requested name (raw names still match first, so gates are unaffected; names compare case-insensitively — except a `Ch<n>` spelling on either side, which matches only exactly (an old 0-based placeholder vs `CH<n>` / ZEN's `Ch<n>`: `_legacy_placeholder_shift`) — and a name on two channels throws — `resolve_channel_columns`). This resolution is the one central place; `pop_df`'s `pop_cols` inherits it, and task params / stored feature lists name channels this way (`docs/todo/CHANNEL_NAMES_PLAN.md`). Python `LabelPropsView` mirrors it (given the image's `channel_names`). |
| `view_channel_cols(lp)` | add the per-channel intensity columns |
| `view_centroid_cols(lp; order=…)` | add centroid columns from `obsm/spatial`+`temporal` |
| `filter_rows(lp, ids; by=:label)` | restrict rows to these label IDs (read-time; **intersection** — IDs absent from the file are silently skipped, result is `≤ len(ids)` rows in file order, never `NaN`/error). Python: `filter_by_label(ids)`. |
| `sort_by(lp, col; rev=false)` | sort the output |
| `rename_channels!(lp, on)` | map intensity var names → image channel names in the output |
| `add_obs(lp, df)` / `drop_obs(lp, names)` | stage obs columns to write / delete (numeric); flushed by `save!` |
| `as_df(lp; include_x, include_obs)` / `as_matrix(lp)` | **terminal (read)** — materialise the `DataFrame` |
| `save!(lp)` | **terminal (write)** — flush staged `add_obs`/`drop_obs` into the `.h5ad` |

**Curried one-argument forms.** The verbs that take a second argument also have a single-argument
form that captures the argument and returns `lp -> verb(lp, …)`, so they drop into a `|>` pipe
without a lambda (used in the examples above):

```julia
select_cols(cols)            = lp -> select_cols(lp, cols)
filter_rows(ids; by=:label)  = lp -> filter_rows(lp, ids; by=by)
sort_by(col; rev=false)      = lp -> sort_by(lp, col; rev=rev)
add_obs(df::DataFrame)       = lp -> add_obs(lp, df)
drop_obs(names)              = lp -> drop_obs(lp, names)
```

Arity disambiguates these from the two-argument methods (Julia never confuses `f(x)` with
`f(lp, x)`), and the captured argument is typed to exclude `LabelProps`. Terminal verbs (`as_df`,
`as_matrix`, `save!`) and the no-argument views (`view_channel_cols`, `view_centroid_cols`,
`view_label_col`) already pipe directly. **`rename_channels!` has no curried form** — it takes a
boolean toggle, and a one-argument `rename_channels!(true)` returning a closure reads ambiguously to
a human (it is not a *dispatch* ambiguity — `Bool` and `LabelProps` are disjoint — just a confusing
one); use the lambda form: `… |> v -> rename_channels!(v, !raw_channel_names)`.

Output is a `DataFrame` with a `label` column (obs `_index`, parsed to `Int`), plus the selected
var columns, centroid columns (`centroid_x`/`_y`/`_z`, `centroid_t`), and obs columns. The reader dispatches on
the AnnData `encoding-type` attribute: dense `array` + `string`/`string-array` (+ `categorical`
for obs) are handled; sparse (`csr/csc`) raises rather than misreads.

**Writes.** Numeric obs columns are written **natively** from Julia via the chain
(`label_props(path) |> add_obs(df) |> save!` — `save!` writes float64 `/obs` datasets directly through
`HDF5.jl`). Categorical/string obs columns (HMM states are written numeric, but transitions like
`"1_2"` and cluster ids are strings) need anndata's categorical encoding, so they go through
`write_categorical_obs(path, columns; drop=…)` — a Python subprocess
(`python/cecelia/writers/write_categorical_obs_run.py`), the same "new encodings are Python's job" split as
new-file creation. The reader decodes categoricals
transparently, so either write round-trips like any obs column.

**Python mirror**: the same surface exists for Python consumers (napari bridge, task modules) as
`python/cecelia/utils/label_props_utils.py` — `LabelPropsView(path).view_centroid_cols().filter_by_label(ids).as_df()`.
Use it rather than reading the H5AD ad hoc (see `POPULATION.md`). The Python file keeps the `_utils`
suffix (the convention for every file in `python/cecelia/utils/`); the Julia file is `label_props.jl` (Julia
has no such suffix). Different file names, same interface — the type/verb names are what match.

> **Two implementations, one spec — keep them in lock-step.** The Julia reader/writer
> (`app/src/label_props.jl`) and the Python `LabelPropsView` exist because both runtimes need cell
> data directly (the napari bridge and Python task modules can't proxy everything through Julia
> without worse coupling). They are **two implementations of one contract**, not one plus a copy, so
> they can drift — e.g. a new AnnData `encoding-type` handled on one side only. Rules:
> - **Any change to one reader/writer (new encoding type, new chain verb, changed semantics) must be
>   made on the other in the same change.**
> - The shared safety net is the **`LabelProps Julia/Python parity` testset** in `app/test/runtests.jl`:
>   it runs *both* readers against the same fixture (`test-data/.../B.h5ad`) and compares columns +
>   values. Extend the fixture and that test whenever you add an encoding type or column kind so drift
>   is caught in CI. (The test self-skips when the napari venv / `anndata` is unavailable.)
> - The contract both must satisfy: the encoding types listed below (dense `array`, `string`/
>   `string-array`, `categorical` for obs; sparse raises), the `label` column (obs `_index` → `Int`),
>   centroid/temporal split from `uns`, channel-name resolution, and `filter_rows` intersection
>   semantics.

**Deviation rule (read this before reaching for `h5open`/`h5py`).** The reader chain is the
default for *every* cell-level read; raw `HDF5.jl`/`h5py` access on `.h5ad` is a smell. Deviate
only when it is measurably more efficient to hit HDF5 directly — e.g. a single cheap metadata
attribute peek where spinning up the reader would be wasteful — and when you do, **add an inline
comment on that exact line** stating why the reader was bypassed. No silent raw access. The only
sanctioned home for raw `HDF5.jl` is `label_props.jl` itself; convenience metadata reads
(`col_names(lp; data_type=:obs)`, `centroid_columns(lp)`, `channel_columns(lp)`) already exist on
the reader, so prefer those over re-reading `obs`/`uns` by hand.

This is also a hard rule in `CLAUDE.md` (*H5AD / cell-data access*) so it survives outside this doc.

---

## Writing `.h5ad` — the same chain, terminal `save!`/`save()`

> **All of it is atomic.** `LabelPropsView.save()` and every other `.h5ad` write route through
> `write_h5ad_atomic` (`python/cecelia/utils/atomic_io.py`): serialise to a sibling temp, then
> `os.replace` onto the destination. Writing in place truncates the file first, and `task:cancel`
> kills the Python process by design — so cancelling a clustering run mid-save used to be able to
> leave a truncated cell table, with no previous content and no partial readability (HDF5, unlike
> JSON, gives you nothing). The temp is named `base.h5ad.tmp.<uid>` — suffix *after* the extension,
> because discovery is a directory listing filtered by `.h5ad` and a leftover must not match.
> Julia's counterpart is `write_atomic` (see `docs/OBJECTMODEL.md`).

Writing is the mirror image of reading: you read a label-keyed DataFrame (`as_df`), you write a
label-keyed DataFrame (`add_obs` then `save!`). One idiom, both languages, so there is a single
way to touch H5AD storage and nothing to guess. Mirrors the old R `cciaImage` idiom
(`labels$add_obs(...)` then `labels$save()`).

```julia
# Julia — append obs columns to an existing file (in place, batched, AnnData-correct)
df = DataFrame("label" => label_ids, "live.cell.speed" => speeds, "live.cell.angle" => angles)
label_props(path) |> add_obs(v, df) |> save!
```
```python
# Python — identical shape
LabelPropsView(path).add_obs(df).save()       # df has a `label` column + value columns
```

- **`add_obs(lp, df)`** stages obs columns; `df` needs a `label` column plus one column per obs
  field. Values are aligned to the file's obs index **by label** (labels absent from `df` get
  `NaN`). Repeated `add_obs` calls accumulate. Float columns (measures, lineage, …).
- **`drop_obs(lp, names)`** stages obs columns to delete (idempotent — names absent from the file
  are ignored). Use to invalidate derived columns whose source changed — the tracking task drops
  stale `live.cell.*` / `live.track.*` measures when it writes new `track_id`s, so a re-track
  doesn't leave measures computed against the previous tracking. Combine
  with `add_obs` in one chain; `save!` applies drops and adds together.
- **`save!(lp)`** (Julia) / **`save()`** (Python) is the terminal write — flush staged columns in
  one open/write/close. Julia writes each as a `/obs/<name>` float64 dataset with
  `encoding-type="array"`, `encoding-version="0.2.0"` and updates the `/obs` `column-order`
  attribute; **no whole-file rewrite**. Python flushes via `anndata.write_h5ad`. Verified
  bidirectional: Julia-written columns read cleanly under `anndata.read_h5ad` (no warnings), and
  vice-versa.
- **Crash-safety write order (Julia):** all column datasets are written *first*, the `column-order`
  attribute *last*. A crash mid-write leaves a readable file (data present, `column-order` stale or
  briefly absent — both the reader and `anndata` tolerate that) rather than a `column-order` naming
  a dataset that was never written. Don't reorder the writes in `save!`.

**Scope — obs append vs file creation.** This path appends 1-D `obs` columns to an **existing**
file. It does **not** create files or change `X`/`var` structure (appending a feature to the `X`
matrix is a full rewrite, not a cheap append). Building a new `.h5ad` from measurement arrays
(`X` + `var` + `obsm`) is the producing task's job and is done in Python via `anndata`
(`python/cecelia/utils/measure_utils.py`) — the "Python owns the files it produces" boundary. Gating
needs only `:vars` columns to be gateable today, so measures that must be gateable are deferred to
the phase that settles per-track storage, not force-written to `X` here.

This is also a hard rule in `CLAUDE.md` (*H5AD / cell-data access*).

---

## Mesh files

When `saveMeshes=true`, per-cell triangular surface meshes are written to:

```
{task_dir}/meshes/{outputValueName}/t{NNNN}/{label_id}.stl
```

These are watertight STL meshes generated by trimesh marching cubes from the binary label mask. They are the input to downstream spatial analysis (cell contact detection — equivalent of the original `cellContactsMeshes.R`).

---

## Populations / gating

Population definitions are **not** stored in the AnnData (membership is derived, never
duplicated). They live in a per-segmentation sidecar `{task_dir}/gating/{value_name}.json`,
name-matched to `labelProps/{value_name}.h5ad`. See [`POPULATION.md`](POPULATION.md) for the
population manager, the `pop_df` unified accessor (which pools across value_names), the
gating engine, and gate↔track composition.

## Future

**Tracking**: `obs["track_id"]` column linking cells across timepoints; spatial coordinates per timepoint in `obsm["spatial"]` with `t` in `obsm["temporal"]`. A tracking task will write `track_id` for the cells of a (gated) population — see gate↔track composition in [`POPULATION.md`](POPULATION.md).

---

## Reading and writing `.h5ad` — the full rule

> Moved here from `CLAUDE.md` (2026-08-20), which keeps the short form. This is the rationale half:
> the sanctioned exceptions, why raw HDF5 is banned, and why every write is atomic.


**Never touch `.h5ad` (or its HDF5 internals) directly. There are dedicated readers and writers
in both languages — use them. This applies to every cell-level read and write.** See
*Reading and writing `.h5ad` — the full rule* below for the full idiom.

The interface is the same chain in both languages — build a view, refine it, finish with a
terminal verb. `as_df` reads a label-keyed DataFrame; `add_obs(df).save!`/`.save()` writes one
back (aligned by `label`, correct AnnData encoding). You read a labeled DataFrame, you write a
labeled DataFrame — one idiom, no guessing.

| | Julia (`app/src/label_props.jl`) | Python (`python/cecelia/utils/label_props_utils.py`) |
|---|---|---|
| **Read**  | `label_props(img\|path) \|> select_cols/view_centroid_cols/filter_rows \|> as_df` | `LabelPropsView(path).view_centroid_cols().filter_by_label(ids).as_df()` |
| **Write** (append obs cols to an existing file) | `label_props(path) \|> v -> add_obs(v, df) \|> save!` | `LabelPropsView(path).add_obs(df).save()` |

- **Do not** call `h5open`/`HDF5.*` (Julia) or `h5py`/`anndata` (Python) on cell data, and **do
  not** read the whole table and filter in memory — push the column/row selection into the view.
- **Deviate only when it is measurably more efficient/faster** to hit HDF5 directly (e.g. a
  cheap one-attribute metadata peek). When you do, **add an inline comment on that exact line**
  explaining why the view was bypassed. No silent raw access.
- The only place raw `HDF5.jl` lives is the reader/writer itself (`label_props.jl`).
- **One sanctioned exception — file *creation*.** Building a *new* `.h5ad` from scratch (the `X`
  matrix + `var` + `obsm`, e.g. segmentation measurement output in `python/cecelia/utils/measure_utils.py`)
  is the producing task's job and uses `anndata` directly — the view wraps an *existing* file
  (read + obs-append), it does not create one. Structural changes to `X`/`var` likewise go through
  the producing Python task, not the view.
- **Every `.h5ad` write goes through `write_h5ad_atomic`** (`python/cecelia/utils/atomic_io.py`) —
  creating one *or* rewriting one. Never `adata.write_h5ad(final_path)`: that truncates the destination
  before the new bytes land, and `task:cancel` kills the Python process **by design**, so a cancelled
  clustering/tracking run could leave a truncated cell table. A truncated HDF5 is not partially
  readable and the previous content is gone. (A half-written *new* file is bad too — discovery is a
  directory listing, so it would be presented as a real segmentation.) The `no_bare_write_h5ad`
  detector in `python/cecelia/tests/test_atomic_io.py` fails on a new bare call. Same family for other
  durable output: `write_json_atomic`, `write_atomic`, `atomic_path`. This is the Python counterpart of
  Julia's `write_atomic` (#420); for a multiscales **store** the equivalent is `staged_store` (see the
  zarr section below) — a separate helper because replacing a directory has different atomic-rename
  mechanics than replacing a file.

---

