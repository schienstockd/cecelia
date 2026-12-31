# OBJECTMODEL.md — Image and set object model

The object hierarchy, disk layout, and persistence conventions for `CciaProject`, `CciaSet`, and `CciaImage`.

> Update this file in the same change whenever you modify object fields, ccid.json shape, versioned field conventions, or disk layout.

---

## Object hierarchy

```
CciaProject
  └── CciaSet  (one or more)
        └── CciaImage  (one or more)
```

Sets group images for processing. An image belongs to one set but lives independently on disk — the set holds only a UID reference list, not a nested directory. Because of this, **moving an image between sets is a manifest-only operation** — `move_image!(proj, image_uid, from_set_uid, to_set_uid)` (`project.jl`) just edits the two sets' `image_uids` lists; the image's `0/{uid}` and `1/{uid}` dirs are UID-keyed and never move on disk. (Contrast `delete_image!`, which *does* `rm` those dirs.)

---

## Disk layout

```
{projects_dir}/{proj_uid}/
  project.json              — project manifest (set_uids list)
  lab-log.md                — append-only AI+human analysis memory (see docs/ai-assist/LAB-LOG.md)
  moduleCode/{sha256}/      — a copy of the hand-dropped module code a run used (`bank_module_code!`, docs/CUSTOM_MODULES.md)
  analyses/{name}/{run}/    — a kept analysis's output files, one folder per run, never written over (`run_kept_analysis`, docs/CUSTOM_MODULES.md → Kept analyses)
  scratch/{session}/        — an agent's run_scratch folder; export skips it (`_SKIP_ROOT_DIRS`)
  project.json.lock         — naive write lock, derived from the state file (see Transactions)
  settings/                 — per-project UI config (persisted on Save project)
    chains/{name}.json      — chain/whiteboard templates (migrated from the legacy top-level chains/)
    analysisBoards.json     — Analysis-canvas tabs + grid layouts + captured screenshots
  leads/{run}.jsonl         — one append-only ledger per find-leads run: every comparison and check (docs/API.md → /api/leads)
  0/
    {image_uid}/            — image data (OME-ZARR, written by bioformats2raw or tasks)
  1/
    {set_uid}/
      ccid.json             — CciaSet fields + image_uids list
    {image_uid}/
      ccid.json             — CciaImage fields
      runlog.json           — per-run history, newest RUN_LOG_CAP (fun, valueName, params, status, format, by, author, ceceliaVersion, env?, inputs?, replaces?; `skipped` = dropped before dispatch) — see run_log.jl, docs/SCHEDULER.md → *a run is logged twice*
      runlog.archive.jsonl  — older run-log entries rotated out of runlog.json, one JSON per line, append-only (kept by an analysis reset)
      data/                 — layer-props sidecars ({zarr}.json), image sidecars
      labels/               — segmentation label zarrs, one per value_name
      labelProps/           — per-cell measurements, {value_name}.h5ad
      branchLabels/         — skeleton label zarrs (segment.branching)
      gating/               — {value_name}.json population definitions + {value_name}.history.jsonl, the append-only gate history (docs/POPULATION.md → Storage)
      spatialStats/ spatialGraph/  — spatial analysis output
      rois/                 — ROI sets, {suffix}.json (spatialAnalysis.roiDiscovery; docs/todo/ROI_TRIAGE_PLAN.md)
      roiReviews/           — reviews of those ROIs, {suffix}.json — user work, kept by an analysis reset
      tasks/                — each run's params JSON (`task_run_dir`)
      logs/                 — {fun_name}.log, CUMULATIVE across runs (scheduler `_wrap_log_with_file`)
      qc/                   — per-fun QC sidecars
```

**Nothing is pre-created. A subdirectory exists iff something has written to it**, so the contents of `1/{image_uid}/` are a readable summary of what has actually been run on that image. Every writer makes its own home: `mkpath` in the layer-props sidecar writer (`data/`) and `py_runner.jl` (`tasks/`), `os.makedirs` inside `atomic_path` (`labelProps/`), zarr's own store creation (`labels/`), and an explicit `mkpath` in the gating / spatial / branching writers.

This replaced a `[dirs.tasks]` table in `config.toml` whose values were `mkpath`ed for every new image at import (and mirrored by copy/crop). It was a knob that could not turn: every reader joined those names literally, so renaming one produced an empty directory beside the real one rather than moving anything — and only `tasks` was ever read back, by `task_run_dir`. Six of its entries (`populations`, `stats`, `shapes`, `models`, `out`, `cl`) had **no writer anywhere in the codebase**; they were inherited from the R version (`cciaImageCollection.R` created the same set) and every image had been carrying them empty ever since. `log/` and `mesh/` went the same way earlier, for the same reason.

`_load_image` removes all eight from images that still carry them, **if empty** — see `_DEAD_TASK_DIRS`. Live names are deliberately not on that list: an image imported before the change also has an empty `labels/`, `labelProps/`, `data/` and `tasks/`, and deleting one of those could race the task that just made it.

Sets and images live in the same flat `1/` namespace. They are distinguished only by the `"class"` field in their `ccid.json` (`"CciaSet"` vs `"CciaImage"`). `init_object(proj_uid, uid)` dispatches on that field — no need to know the type in advance.

Image data (`0/`) and metadata (`1/`) are always parallel: `0/{uid}/` holds the zarr, `1/{uid}/` holds everything else. Tasks write zarr outputs into `0/{uid}/` and update `1/{uid}/ccid.json`.

---

## project.json

```json
{
  "uid":      "NRUBxU",
  "name":     "My project",
  "kind":     "static",
  "set_uids": ["AbCdEf", "GhIjKl"],
  "meta":     {}
}
```

Written by `save!(proj::CciaProject)`. Runtime fields (`root`, `_sets`) are not serialised. Sets are loaded in `set_uids` order.

### Project identity = the directory name (never bake the uid into internal files)

A project's identity is its **directory name** under `projects_dir()`. `load_project(uid)` and
`init_object(proj_uid, uid)` build paths as `projects_dir()/<uid>/…` — they never read the path out of
`project.json`, so `project.json.uid` is a redundant copy that must equal the dirname. The invariant:

> **A project-internal file must not bake in its own project's uid — identity comes from location.**

This is what lets a project be imported under a new uid, copied, or renamed (`reidentify_project!` in
`project_io.jl`) with no stale references. Enforced in code:
- **Analysis boards** (`settings/analysisBoards.json`) store layout keys **project-relative**
  (`tab:<id>`, no uid); the frontend re-applies the current uid on load (`frontend/src/utils/boardKeys.ts`).
- **Chain runs** (`chains/runs/*/run.json`) resume against the project they're loaded from
  (`load_chain_run` uses `proj.uid`); the persisted `project_uid` is advisory.
- The one unavoidable exception is a **notebook's hardcoded `load_project("<uid>")`** (arbitrary user
  Julia) — `reidentify_project!` / import-copy best-effort rewrites that literal form; fancier user
  references are the user's to fix.

---

## ccid.json — CciaSet

```json
{
  "class":      "CciaSet",
  "uid":        "AbCdEf",
  "name":       "Experiment 1",
  "image_uids": ["KDIeEm", "XyZwVu"],
  "meta":       {}
}
```

(`kind` used to sit here — the project-wide static/live/flow distinction, dropped in favour of per-image
axis gating via `Cecelia.task_applies`. `save!(set)` has not written it for a long time and `_load_set`
silently ignores one left in a legacy file; the next save strips it.)

`image_uids` is the ordered membership list. `_images` (the loaded `CciaImage` vector) is runtime-only and not serialised. `save!(set)` also calls `save!` on every member image.

`name` is **display-only** — a set's identity is its `uid`, which is its directory name under `1/`. So
`rename_set!` (`app/src/model/project.jl`, behind `POST /api/sets/rename`) is a one-field
`commit_state!` with no directory move and no migration: the project manifest stores uids, images point
at their set by uid, and the per-set UI settings are uid-keyed. It uses `commit_state!` rather than
`save!(set)` deliberately — a full save writes the whole in-memory object back, which would clobber an
`image_uids` change another thread committed in between.

**A set's recipe** is `meta["recipe"]`: the id of the processing recipe it follows (the catalogue is the
frontend's `lib/guides/recipes.ts`). `set_recipe!(proj, set, id | nothing)` is a one-field
`commit_state!` behind `POST /api/sets/recipe`; the model checks only the id's shape. It lights pages and
names the next step in the GUI (`GUI_CLARITY_PLAN.md` Decision 13) and changes no result.

**A set's attribute rules** are `meta["attr_rules"]`: how its image attributes were derived (a regex over
the name or original path, or a pasted table keyed by name / path / ID), each with the image uids it has
`seen`. `set_attr_rules!(proj, set, rules)` is a one-field `commit_state!` behind `POST
/api/sets/attr-rules` (`[]` clears); the model checks each rule's `kind` and keeps the rest as given. The
frontend owns the shape and applies them (`utils/attrRules.ts`): an image that joins the set later gets its
blank attributes filled once (a derived image, `*_source_uid` in its meta, only those it never had: it
carries its source's, blanks included). Nothing is re-derived on the backend.

**A set's experiment design** is `meta["experiment_design"]`: the question, `mode` (designed |
exploratory), `status` (inferred | confirmed), and the image attribute names playing `group`, `unit`
(`[]` = the image) and `parents` (outermost first). One per set. `set_experiment_design!(proj, set,
design | nothing)` commits it and appends the new state to `experiment_design.history.jsonl` in the set's
metadata dir, with a content hash (`experiment_design_hash`); the version is the history's length. The
grid (`experiment_design_grid`) is computed from `img.attr` on each read and never stored, so editing
an attribute moves an image without touching the design. `docs/todo/EXPERIMENT_DESIGN_PLAN.md`.

**Where a set's images came from** is `meta["data_source"]` (citation, doi, url, licence, repository,
id, `by` import | user, `confirmed`), on the set and optionally on an image, where it overrides the
set's. `data_source(proj, img)` resolves it (the image's own, else its set's); empty = unknown. Import
pre-fills an unconfirmed one from a repository ID in the path (`suggest_data_source`). A derived image
keeps it: the image's own rides `SOURCE_META_KEYS`, and one landing in another set gets the set's
through `inherit_data_source!`; a moved image takes its new set's unless it has its own.
`docs/todo/DATA_SOURCE_PLAN.md`.

**The duplicate-name guard is in the model, not the UI.** `set_name_taken(proj, name; except)` is the
one answer to "does another set already have this name", and **both** `add_set!` and `rename_set!`
refuse unless `force = true`. It sits at this layer so it holds for a **REPL** caller — where a rename
is most likely to be scripted across a cohort and least likely to be checked by eye — and so that one
guard covers all three name→set creation paths: `POST /api/sets/create`, `newSetName` on
`POST /api/images/move`, and the `copyImage` task.

**A destination is resolved, not created blindly.** A caller that means "put this in a set called X"
looks for an existing set with that name and reuses it (`api_images_move` is the reference shape);
only a caller that means "make a new set" asks `add_set!` for one. `copyImage` used to skip that
lookup, so copying into a new set named after an existing one produced two indistinguishable sets.

```julia
proj = load_project("NRUBxU")
s    = sets(proj)[1]
rename_set!(proj, s, "day 3")                 # set object or uid; guarded
rename_set!(proj, s.uid, "day 3")             # renaming to its own name is a no-op, not a conflict
rename_set!(proj, other, "day 3"; force = true)   # deliberate duplicate
```

> **A long-lived project object goes stale, and `save!(proj)` writes over the difference.**
> `save!(proj)` cascades `save!` to every loaded set, so `add_set!`/`delete_set!` on a project object
> you loaded a while ago rewrites its siblings' `ccid.json` **from your stale memory** — reverting, for
> example, a rename the running app committed in between. Each API request loads the project fresh, so
> the app is safe; a REPL session is not. Re-`load_project` before mutating if the app has been running
> alongside you.

---

## ccid.json — CciaImage

```json
{
  "class":  "CciaImage",
  "uid":    "KDIeEm",
  "name":   "sample_01.czi",
  "kind":   "static",
  "status": "done",

  "filepath": {
    "default":        "ccidImage.ome.zarr",
    "_active":        "default",
    "driftCorrected": "ccidDriftCorrected.ome.zarr"
  },

  "imChannelNames": {
    "default":  ["DAPI", "CD4", "CD8"],
    "_active":  "default"
  },

  "labels":      {},
  "label_props": {},
  "attr":        { "condition": "treated" },
  "included":    true,
  "note":        "",
  "rating":      "",
  "meta":        { "SizeC": "3", "SizeZ": "12", "SizeX": "1024", "SizeY": "1024" }
}
```

### Fields

| Field | Type | Notes |
|---|---|---|
| `uid` | String | Random 6-char alphanumeric, globally unique within the project |
| `name` | String | Original filename or user label |
| `kind` | String | Always `"static"` for now |
| `status` | String | `pending` → `converting` → `done` \| `failed` |
| `filepath` | versioned dict | Relative filenames inside `0/{uid}/` |
| `imChannelNames` | versioned dict | Lists of channel name strings. A rename lives **only** here and survives a re-import — see *Channel names are not re-read* below |
| `labels` | versioned dict | Paths to label zarrs inside `1/{uid}/data/` |
| `label_props` | versioned dict | Paths to label property files |
| `attr` | flat dict | User-defined string metadata (used for filtering) |
| `included` | Bool | Whether the image is used in further processing/analysis (default `true`). Excluded images (`false`) are greyed — not hidden — in the GUI, can't be checkbox-selected for a run, and are hard-skipped by the task/chain runners even if selected (`_drop_excluded` in `api/src/sockets.jl`). The systematic successor to the old R app's `Include=Y/N` keyword. Ask the model via `image_included(img)`. Set through `POST /api/images/inclusion/set`. Absent in legacy files ⇒ included. |
| `note` | String | Optional free-text reason the user attaches to an image (e.g. why it was excluded); shown in the exclusion badge/tooltip. Set alongside `included` via `POST /api/images/inclusion/set`. |
| `rating` | `ImageRating` (string on disk) | The user's rating: `""` (not rated, default), `"good"` (the star — "I like this one") or `"caution"` (keep it, but read it with care — the step short of excluding). `@enum ImageRating` (`RATING_NONE`/`RATING_GOOD`/`RATING_CAUTION`), parsed by `parse_image_rating`; the route refuses anything else, and an unknown value on disk loads as not rated. **Any number of images can carry either** — it is not a nomination. Nothing downstream reads it: it drives the rating button and the Scored row filter (good only, or use-with-care only) in the image table (`frontend/src/utils/rowFilters.ts`) and has no effect on selection, runs, or processing. Set via `POST /api/images/inclusion/set`. Legacy files carry `starred` instead: `true` reads as `"good"`, absent or `false` as `""`. |
| `meta` | free dict | OME metadata extracted at import: `SizeC`, `SizeZ`, `SizeX`, `SizeY`, `PhysicalSizeX/Y/Z` (in `PhysicalSizeUnit`, usually µm/px — an axis whose source unit differs is converted into it at import; one with no known factor keeps its own value and names it in `PhysicalSize{X,Y,Z}Unit`, which `sync_zarr_calibration!` and the OME-TIFF export honour; a calibration edit that changes `PhysicalSizeUnit` pins each axis it doesn't send to its old unit there, so that axis's number is not relabelled), `PhysicalSizeUnit`, `TimeIncrement` (in `TimeIncrementUnit`, usually seconds/frame), `TimeIncrementUnit` — `img_physical_sizes` converts both to µm and minutes/frame (`length_unit_um`/`time_unit_seconds`; an unknown unit is used as-is and flagged by `metadata_qc_findings`), plus `ori_path` (the original source file location, before OME-Zarr conversion — surfaced to the frontend as `oriPath` and shown in the per-row image-metadata dialog; any other scalar meta not mapped to a first-class payload field is surfaced generically as `extraMeta`), etc. `oriFingerprint` = a cheap identity of the file the import read (`import_source_fingerprint` → `source_fingerprint`, `utils.jl`): `{path, method: "sha256-head-tail", sampleBytes, size, mtime, sample}` — SHA-256 of the first and last 1 MiB only, so at most 2 MiB is read whatever the size; a *fingerprint*, not a checksum (an edit confined to the unsampled middle at the same size is invisible, and `mtime` moves on a plain copy). A multi-file source (OIR) adds `companions: {count, bytes}` from `stat` alone. Re-written on each import (flat, like `ori_path`; not per version), absent on images imported before it existed, and carried with `ori_path` to derived images (`SOURCE_META_KEYS` / `copy_source_meta!`). Compared by `write_source_qc!` (`qc.jl`) on every metadata resync (`resync_ome_meta!`): it re-takes the fingerprint at `ori_path` with the recorded `sampleBytes` and banks `source.changed` (`warn`: size, sample or companions differ; `mtime` is ignored) or `source.missing` (`info`) under QC `source.importImages.omezarr`. Advisory only. Physical-size/timing keys are absent (not defaulted) when the source file carried no usable value — the API surfaces them raw/nullable so the frontend can tell "genuinely missing" apart from "confirmed 0/1"; see the metadata-editor warning icon in `docs/UI.md`. `PhysicalSizeZ_raw` is set alongside a corrected `PhysicalSizeZ` when the importer's ImageJ-TIFF Z-spacing auto-fix overrides bioformats2raw's value (see `app/src/tasks/importImages/omezarr.jl`). `PhysicalSizeUnitAssumed` (`PIXEL_UNIT_ASSUMED_KEY`) = `true` when the source TIFF's XY scale has no unit (ResolutionUnit NONE, no ImageJ or OME unit — `ome_xml_utils.tiff_xy_unitless`): Bio-Formats still writes the number as µm, so the value stays but `metadata_qc_findings` raises `metadata.pixel_size_no_unit` for x and y, and the µm gate (`img_is_calibrated` → `requires.scale`, `um_scale`; frontend `imageScales` / `calibratedPixelSizesUm`) counts the image as uncalibrated; a calibration edit (`apply_calibration_edit!`) clears it, a re-import re-derives it (`_OME_DERIVED_META_KEYS`), and every derived image (crop, copy, bin, projections, register, resample) inherits it through `CALIBRATION_UNIT_META_KEYS`. Images imported before these keys existed can be backfilled without a re-import via `resync_ome_meta!`/`POST /api/images/meta/resync`, which re-reads them from the `"default"` (original bioformats2raw) zarr — deliberately not whichever version is currently `active`, since processed variants (drift/cellpose-correct) carry no OME calibration metadata at all; see `docs/ARCHITECTURE.md` → *OME-ZARR dual-format*. Resync is **fill-only** — it adds missing keys but never overwrites one already present, so it can't revert a human correction or the ImageJ Z-spacing auto-fix (both ccid.json-only, not reproducible by re-reading the zarr). One exception: an axis an older reader stored as the store's raw number in another unit (z 2000 nm saved as `PhysicalSizeZ = 2000` under a shared µm) is replaced by the converted value (`_repair_unconverted_axes!`), since keeping it would also push it into the store. A time-lapse z-stack imported before per-axis units can't be repaired that way — its import already wrote the shared unit onto the store's z — so when its Z/X ratio is out of band by a factor of 1000 either way, QC raises `metadata.z_spacing_maybe_unconverted` (`detail.factor`, `detail.suggested`) instead of `metadata.z_spacing_unusual`, asking for a re-import or a re-entered Z step. An axis kept in its own unit with no known factor raises `metadata.pixel_size_unit_unknown` for that axis (`metadata.voxel_depth_unit_unknown` text for z), and the claim checks compare per-axis units across images. The metadata editor (`POST /api/images/meta/set`) keeps the default zarr's `.zattrs` scale + axis units and OME-XML `<Pixels>` in sync, so an *edited* value does survive a later resync. Import does the same for its own auto-corrections (ImageJ Z-spacing fix, per-plane DeltaT interval) — both the editor and the importer funnel through one translator, `sync_zarr_calibration!`, so the viewer renders the same calibration `img_physical_sizes` (analysis) computes with rather than the raw zarr value. `saturation` (`{channels: [{index, saturated, zeroFrac, signalFrac, …, profile}]}`, where `profile` = `{byZ, byT}` lists of per-depth / per-frame p50, p99, zero fraction and voxels at the channel ceiling — `intensity_utils.PlaneProfile`) is the import's clipping + sparsity probe (`data_path.measure_store`; each channel also carries `containerBits`, `range` = p1/p50/p99.9 of non-zero voxels + max + a 32-bin histogram, `floor` = what the exact zeros are (`photon-counted` with step and photons per voxel / `clipped` / `indeterminate` / `none`), and `noise` = background level, spread, SNR or `untestable`; a slide scan adds top-level `tissue` = `{fraction, level, patches}` (`tissue_utils`; the signal pass's patches sit on it); `photons` = the signal pass's photon fit + objects, or `notMeasured` (the reason) on a channel the scanner processed before writing; an entry missing any of `SATURATION_CURRENT_KEYS`, or with a fit on such a channel (`_saturation_is_current`, `saturation.jl`), is re-probed by `ensure_saturation_meta!`) (`_probe_saturation` → `saturation_run.py`, on the `"default"` store); an image imported before it existed gets it, fill-only, on its first denoise run (`ensure_saturation_meta!`, which also re-probes an entry that lacks any of those keys and replaces just that key); the MCP's `get_image_info` shows it per channel (`img_cleanup_facts` → the image payload's `cleanupFacts`; the GUI shows the profile in the metadata dialog's two-photon light-path diagram) — not on resync, which stays a metadata-only read. `acquisition` holds the microscope settings the SOURCE file records but Bio-Formats drops — lasers + transmission %, Bright Z (`enabled` + its (z, %) points), scanner type/zoom/dwell, averaging, auto HV, per-channel dye preset/laser/detector/HV — read by `_recover_acquisition_settings!` (`omezarr/acquisition.jl` → `read_acquisition_settings_run.py` → `oir_meta.py` / `czi_meta.py`) at import and, fill-only, on resync (the metadata dialog's ⟳ button, or the image table's for flagged images); `.oir` and `.czi` so far. Surfaced as the payload's `acquisition` (metadata dialog *Acquisition* section, MCP `get_image_info`). `acquisition` is per image, not per version: it describes the stack as acquired. `zFlippedStores` lists the image's stores (as `filepath` records them) whose planes run the other way — a Z flip (`editImages.flip`) and every version made from one; `versioned_filepath_write!` keeps it (`from` / `z_flip`), `store_z_flipped` reads it. A crop, copy, bin or tissue split of such a version mirrors the Bright Z ramp (`inherited_acquisition(...; z_flipped)`), and the new image carries `oriZReversed` (`copy_source_meta!`), so a later re-read of `ori_path` is mirrored too. A flip's store (`ccidFlipped.ome.zarr`) with no record is an X/Y flip or a Z flip made before the record existed; a version made from such a store (or from one of those) is listed in `zOrderUnknownStores` (`versioned_filepath_write!`) instead of being recorded either way. The derived-image tasks and Refresh ask `store_z_reversed`, which reads the image's logged flips: for a flip's store, all Z (none a flip of the flipped version) → mirrored, none Z → as is; for a `zOrderUnknownStores` entry, no Z flip ever → as is; anything else, or no flip logged → order unknown, so a ramp is not inherited (`other-stack`) and the new image's `oriZReversed` is `"unknown"`. `partialTimepoint` (`{t, emptyZ, sizeZ, trimmed}`; absent after a clean import) records a last timepoint the acquisition stopped before finishing — z-planes `emptyZ` never recorded, which Bio-Formats fills with zeros. The same probe detects it, and leaves that frame out of `saturation` and its `profile` (`intensity_utils.partial_last_timepoint`); import drops it from the store (`trimmed: true`; `SizeT` then counts the timepoints kept) unless *Keep incomplete last timepoint* is ticked, and `ensure_saturation_meta!` records it on an older image without trimming. QC: `partial_timepoint_qc_findings`; drift correction leaves a kept one out of its estimate and places it with the last complete frame (`kept_partial_timepoint` → `estimate_drift(measured_frames=)`). A re-import clears both `saturation` and `partialTimepoint` before merging (`_OME_DERIVED_META_KEYS`, `ccid_sync.jl`), so a probe that fails leaves neither rather than the previous store's records. |

`_dir` (the absolute path to `1/{uid}/`) is runtime-only and never written to disk.

### `meta["funParams"]` — remembered task params

`meta` also holds `funParams`: a `{ "<fun_name>": { …params… } }` map of the **last-used parameters
for each task**, mirroring the old R `moduleFunParams`. Stored on both the **image** and the **set**
(the shared last-used default), **at dispatch, whatever the run's outcome** — so after a failed run
the form comes back with what was tried. It is a **form default, not a record** of what produced an
output: the record is `runlog.json`'s latest `done` run for that output
(`run_log_params_for_output`, `app/src/run_params_lookup.jl`). A reader that reports what produced a result
(the claim checks' S0 params) reads the run log first and labels a funParams fallback as
"last requested, outcome not recorded" (`claim.params_outcome_unrecorded`, naming the images), and
never compares such an image with one read from the run log — different shapes, so a gap, not a
difference. The module-page form
populates from image → set → task-defaults (see `docs/MODULES.md` → *Remembering task params*).
Written via the dir-based `write_module_fun_params!(ccid_dir, fun, params)` / read via
`read_module_fun_params(ccid_dir, fun)` (writer in `app/src/model/image.jl`, readers in `app/src/run_params_lookup.jl`) — a targeted `ccid.json`
read-modify-write (same idiom a task uses to register its output `filepath`), **dir-based** so
remembering a param blob on the set never has to load all its images. `CciaSet.meta` carries the
same `funParams` key.

### `meta["funParamsByName"]` — remembered per OUTPUT name

`{ "<fun_name>": { "<output name>": { …params… } } }` — what was last *requested* under each output
name (written at dispatch like `funParams`, so possibly a failed run's — a form default, not a record), so
re-running a segmentation as `Tcell` restores Tcell's settings instead of whatever ran last. Written
alongside (never instead of) `funParams`, which keeps tracking the most recent run because that is
what a NEW name falls back to.

A **separate key** on purpose: nesting per-name blobs inside `funParams[fun]` would make that map
ambiguous about whether a key is a param or a name, and every existing entry would need migrating.
Nothing migrates — a task/name pair with nothing banked reads through to the flat blob, which is
exactly the pre-existing behaviour.

`read_module_fun_params(ccid_dir, fun; value_name)` takes that fallback;
`read_module_fun_params_by_name(ccid_dir, fun, value_name)` deliberately does NOT, because the caller
has to tell "nothing banked for this name" apart from "here is the last run" — only one of them is
safe to stamp over a form the user has been editing. See `docs/MODULES.md` → *Remembered PER OUTPUT
NAME, too*.

**A name with nothing banked is answered from the run log.** This key only ever fills from the run
that writes it, so on a project segmented before it existed *every* name read as "nothing banked" and
the form restored nothing — the feature was live and did nothing, and nobody re-runs six
segmentations to seed it. `runlog.json` has always recorded each run's params, and a run's output
name is recoverable from them (`task_params_name`: the spec's `namespace`, or the input a tracking
run writes into — see `docs/MODULES.md` → *Remembered PER OUTPUT NAME, too*), so
`run_log_params_for_output(ccid_dir, fun, value_name)` (`app/src/run_params_lookup.jl`) answers for the
history. This key stays because it is the exact answer and is the only one the **set** dir has (a set
keeps no run log) — an index over the log, not a second copy of the truth.

**Only a run that finished `"done"` counts**, so the two halves of the feature name the same set: the
picker offers what EXISTS in the namespace, and a failed or in-flight run wrote nothing there. The
reverse (a name in the picker with nothing to restore — written by another task, or before the run
log existed) is the harmless direction: `matched` is false and the form is left alone. A run older
than `RUN_LOG_CAP` is still found: it was rotated into `runlog.archive.jsonl`, which the lookup
searches when `runlog.json` has no answer.

---

## Versioned fields

Several fields (`filepath`, `imChannelNames`, `labels`, `label_props`) follow the versioned-variable pattern:

```json
{
  "default":     <value>,
  "_active":     "default",
  "otherVersion": <value>
}
```

- `_active` points to the name of the currently active entry.
- `"default"` is always the raw/imported version.
- Correction tasks add named entries (e.g. `"driftCorrected"`, `"afCorrected"`, `"smoothed"`).
- `_active` is updated to the new name after each correction.

### Inner version axis — per-value_name history (P1a + P1b landed, writers pending)

A second, orthogonal versioning axis lives **inside each entry**: multiple *versions* of a value_name's
output on disk, keyed `v1..vN` with a `_latest` pointer. Same shape as the outer axis, one level down:

```json
{
  "default": { "v1": "image.zarr", "v2": "image.zarr", "_latest": "v2" },
  "cropped": { "v1": "cropped.zarr", "_latest": "v1" },
  "_active": "default"
}
```

- **A bare scalar at the value_name key is implicit `v1`.** Old projects load unchanged; every existing
  reader keeps working.
- Helpers in `app/src/helpers.jl`: `version_latest` / `version_get` / `version_set!` / `version_keys` +
  `is_versioned_entry`, composer `versioned_get_field_at(raw, field, value_name; version=nothing)`
  that walks both axes, and one-argument `unversion_value(value, version=nothing)` for callers with
  the resolved inner value already in hand.
- Reader-side wiring (P1b): `img_filepath` / `img_label_props_path` / `img_labels_path` /
  `img_branch_labels_path` / `label_props(img; …)` accept an optional `version` kwarg and route
  through `unversion_value`. Companion `resolve_version(img, field, value_name=nothing)::String`
  returns the resolved version for pinning / logging.
- **Additive so far** — no writer produces new-shape entries yet. Writers migrate in P2 of
  `docs/todo/VN_VERSIONING_PLAN.md`; struct-type widening happens with the first writer.
- On-disk layout for a new version: `default/<vn>/vN/<contents>` — see the plan's Decision D4.

**Removing a version** — `remove_image_version!` (`storage.jl`) is the ONE path (used by the
`RemoveImage` task and the storage-reclaim API): it deletes the version's store, clears its
`filepath` entry and re-points `_active`. It only **un-imports** the image (also clears
`imChannelNames` + `SizeC/T/Z`, `status="pending"`) when the primary `default` is removed **and no
other version remains**. Removing `default` while a corrected variant is still present keeps the
channel names/dims that variant inherits from `default` via versioned fallback — this is what makes
"reclaim the original to free space, keep the corrected one" safe.

**Channel names are not re-read** — `_merge_channel_names!`
(`app/src/tasks/importImages/omezarr.jl`) is the one place that decides. An import's metadata merge is
otherwise authoritative, but bioformats2raw always writes the *vendor's* labels (`CH1`…`CHn`) into the
store's `omero.channels[].label`, so re-reading a store can never reproduce a rename. Taking the fresh
read verbatim on a **re**-import therefore reverted every renamed channel — silently, and worse than
cosmetically: saved task params reference channels **by name**
(`af_combinations_for_python`, `cellpose_models_for_python`), so a reset turned a live `"CD169-Kat"`
into a name no longer in the list, and every saved run naming it then stops on it (`channel_index`).
The rule: take the
fresh names only when there is nothing to preserve (first import, or an image un-imported by
`remove_image_version!`) or when the channel **count** changed — stored names cannot describe a store
with a different count. Keeping the stored list is logged, since the store and `ccid.json` then
disagree by design. Renaming stays `set_channel_names!`/`POST /api/images/channelnames`.

**Dropping the analysis instead** — `reset_image_analysis!` (`storage.jl`) is the mirror operation and
the two are strictly orthogonal: it deletes every child of `1/{uid}` **except `ANALYSIS_KEEP`**
(`ccid.json`, `runlog.json`, `gating/`) and clears the `labels` / `label_props` / `branch_labels` registrations,
while touching **no image store at all** — `filepath`, `imChannelNames`, `meta`, `attr`, the inclusion
flags and `status` are left exactly as they were. So an image can be re-run from clean without
re-importing or duplicating its zarr.

Two details worth knowing:

- It is a **keep-list, not a delete-list**. `ccid.json` is the only non-derived file in the dir, so a
  delete-list would silently leak whatever analysis dir is added next. The `analysis keep-list`
  assertion in `app/test/suite.jl` fails until a new sibling is deliberately classified.
- `runlog.json` (and its archive) **survives**, which means the image table's run tag then describes *history, not current
  state* — an image whose outputs are gone still shows its last successful run. Deliberate: losing the
  record of what was done is worse than a stale-looking tag. `qc/` does not survive, since its findings
  score outputs that no longer exist.
- **`gating/` survives.** Gate polygons are hand-drawn *user work*, not derived output: nothing
  regenerates them, and re-running a segmentation under the same value_name makes the existing strategy
  apply to the new cells. `/api/images/labels/delete` keeps them for the same reason, so the two delete
  scopes agree — neither destroys gates.

`analysis_bytes_of(img)` reports what a reset would free, and is what the Settings storage box shows as
**Analysis** — one accounting, so the box can't promise bytes the reset doesn't deliver.

### Julia API

```julia
# Read (returns the active entry when value_name is nothing)
versioned_get_field(raw_dict, "filepath", nothing)          # → active filename
versioned_get_field(raw_dict, "filepath", "driftCorrected") # → specific filename

# Write (sets value and updates _active)
versioned_set_field!(raw_dict, "filepath", "ccidDriftCorrected.ome.zarr", "driftCorrected")

# On the in-memory struct (filepath is Dict{String,String})
active(img.filepath)                          # → active filename string
set_active!(img.filepath, "file.zarr", "v1") # mutates in place
versioned_keys(img.filepath)                  # → ["default", "driftCorrected"] (no "_active")
```

### JSON3 gotchas

JSON3 yields `Symbol` keys (`:default`, `:_active`), not `String` keys. When building a working `Dict` from a JSON3 object always convert:

```julia
Dict{String,Any}(String(k) => v for (k, v) in json3_obj)
```

Without this, `get(dict, "default", nothing)` returns `nothing` even when the key exists.

`JSON3.Object <: AbstractDict` but `JSON3.Object isa Dict` is `false`. All type guards must use `isa AbstractDict`, not `isa Dict`. The versioned helpers already do this — don't add new `isa Dict` checks.

---

## `init_object` — type-agnostic loader

```julia
obj = init_object(proj_uid, uid)
# returns CciaSet or CciaImage depending on "class" in ccid.json
```

Used by the API when it knows a UID but not whether it's a set or an image.

---

## Transactions and locking

`with_transaction(f, obj)` serialises writes to ONE object's state file, and `commit_state!(f, obj)` is what tasks actually call: read `ccid.json`, mutate the raw dict, write it back — the whole read-modify-write inside the transaction.

The lock path is **derived from the object's state file**, as in the old R `reactivePersistentObject.R` (`lockFile = paste0(getStateFile(), ".lock")`). So it works for any persisted object: `with_transaction(f, img)` locks that one image and nothing else. (It used to hardcode one `{proj}/.cecelia.lock`, which could only ever be project-scoped — too coarse to be worth calling, which is why nothing called it.)

**Two layers, because there are two different collisions:**

| Layer | Guards against | Mechanism |
|---|---|---|
| in-process | two scheduler threads (`Threads.@spawn`) on one image — the collision we actually have | a `ReentrantLock` per state-file path |
| cross-process | a REPL session writing to a project the server also has open | the `.lock` file beside the state file |

The lockfile alone was not merely incomplete for the in-process case, it was **wrong**: `isfile` then `touch` is a time-of-check/time-of-use race, so two threads both see no file, both create it, and both proceed. The `ReentrantLock` closes that; a lockfile cannot, without an atomic create.

Reentrancy matters now that task commits take a transaction: only the **outermost** call touches the lockfile, so a commit reached from inside another transaction on the same object doesn't sit waiting on its own outer call's file. (It did, until the reentrancy test caught it.)

**Abandoned lockfiles are reclaimed** after `_LOCK_STALE_AFTER` (120s). That's safe only because a transaction wraps the short commit and never the computation — no legitimate holder is ever that old — and the alternative is worse: a process dying mid-commit would otherwise brick every later task on that image behind a hidden file. Locking the commit rather than the whole load→compute→save span is a deliberate departure from the R original, which could sit on a stale lock for minutes.

**Lock the commit, not the computation.** Long work (bf2raw, cellpose, a multi-GB delete) runs unlocked; only the final registration is serialised:

```julia
ok = run_py(...)            # unlocked: minutes
ok || return nothing
commit_state!(img) do raw   # locked: milliseconds
    versioned_set_field!(raw, "filepath", out_filename, out_value_name)
end
```

`write_json_atomic` and the transaction solve *different* halves and both are needed: atomicity stops a **torn file**, the transaction stops a **lost update** (two tasks both read the old dict; the second write drops the first's field — each write individually intact, just built on stale data).

## Writing state — always atomic

Every state file is written by `write_atomic` / `write_json_atomic` (`app/src/utils.jl`): serialise into a sibling temp file, then rename into place. Never `open(path, "w")` a state file — `open(..., "w")` truncates before the new bytes land, so a process death in that window (the Quit button SIGKILLs the tree, a task cancel, a crash) left a half-written file. That was unrecoverable for `ccid.json` and not confined to the image concerned: `_load_set` has no per-image guard, so **one** truncated image `ccid.json` made the whole project fail to open, every other image intact but unreachable. The `no hand-rolled state writes` testset fails on a new bare-open site.

Windows refuses to open a file while it is being replaced. Read a state file that can be rewritten while the app runs (`run.json`, `runlog.json`, `ccid.json`) with `read_state_json(path)`, which tries again there, not `JSON3.read(read(path, String))`; for text or TOML use `_read_state_text(path)`.

Locate the file with `state_file` rather than building the path — `state_file(obj)` for a loaded image/set/project, `state_file(meta_dir)` for a directory in hand, `state_file(proj_dir, obj_uid)` for the API layer answering from raw uids without loading the object (`obj_meta_dir` owns the `1/` segment, mirroring `img_zero_dir` for `0/`).

---

## Absolute path helpers

```julia
img_zero_dir(img)          # → "{proj}/0/{uid}/"   (image data root)
img_filepath(img)          # → "{proj}/0/{uid}/{active_filename}"
img_filepath(img, "driftCorrected")  # → "{proj}/0/{uid}/{filename_for_driftCorrected}"
```

These derive the path from `img._dir` (`1/{uid}/`) by walking up two levels and crossing to `0/`. Never construct these paths manually.

---

## Calibration — three copies, one stamp

Physical calibration (`PhysicalSize*`, `TimeIncrement`, and their units) is stored **three times**,
because three consumers need it in three formats. That is fine. What is not fine is writing them
from different sources — every calibration bug so far has been one copy landing and its partner
silently not.

| Copy | Consumer | Written by |
|---|---|---|
| `ccid.json` `meta` | all Julia analysis, via `img_physical_sizes` | `_merge_zarr_meta_into_ccid!`, `api_images_meta_set` |
| NGFF `.zattrs` scale + axis units | browser viewer, coastal (`read_scale`/`read_time_increment`) | `zarr_utils.write_calibration` |
| OME-XML `<Pixels>` | every Python task, via `DimUtils` | `zarr_utils.write_calibration` |

**Rules:**

1. **`ccid.json` is authoritative.** It holds the human corrections and the numbers analysis
   computes with. The two store copies are derived; when they disagree with ccid, they are wrong.
2. **One stamp writes both store copies.** `zarr_utils.write_calibration(store, dim_utils)` writes
   the NGFF `.zattrs` *and* the OME-XML `<Pixels>` from one derivation
   (`zarr_utils.calibration_for_axes`). Every task runner calls it after the pixels and the sidecar
   are in place. Never write one copy on its own.
3. **Julia mirrors it for values Python cannot see** — the per-plane DeltaT interval, the ImageJ Z
   fix. `sync_zarr_calibration!` is the same stamp against the same two copies, and
   `resync_ome_meta!` re-applies it from ccid, which is the repair path for a stale store (no
   re-import). The two implementations cannot call each other, so they each carry a unit table;
   `app/test/runtests.jl` → *"calibration writers agree across languages"* stamps one fixture with
   each and compares. **If you touch either stamp, that test is the contract.**
4. **A `unit` on the t axis means the interval is KNOWN.** Every writer falls the t scale back to
   1.0 when there is no `TimeIncrement`, so a unit-less t scale is a placeholder, not a reading.
   Writers must not stamp a unit on it, and readers must not trust one without it
   (`read_time_increment`, Julia `read_ome_metadata`) — otherwise "we don't know" silently becomes
   "1 second per frame".

---

