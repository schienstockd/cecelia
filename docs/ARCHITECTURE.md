# Cecelia Feijoa — Architecture Reference

---

## Layer boundary (Package / API / GUI)

The hard rule: **Cecelia.jl must be usable headless from the Julia REPL with zero knowledge of HTTP, WebSockets, or Vue.**

```
cecelia-feijoa/
  app/          Julia package — Cecelia.jl + each task's co-located Python runner
                (app/src/tasks/<cat>/<name>_run.py, run by path via run_py)
  api/          Julia API server — depends on Cecelia.jl as Pkg dependency
  frontend/     Vue 3 — unchanged
  python/       Installable Python package `cecelia` — IO LIBRARY only: analysis/IO helpers
                (cecelia.utils) + writers. NO task runners. Top-level sibling of app/.
```

**`python/` is the installable IO library; task runners live with their task in `app/`.** A task's
`_run.py` is run by file path (never imported), so it doesn't make `app/` an importable Python
package. The Python helpers (`cecelia.utils` + writers) are a
*separate*, pip-installable **IO library** at `python/cecelia/` (moved there from the old `app/py/`
in 2026-07 so external consumers can `pip install cecelia`), holding **no task runners**. `run_py`
(`app/src/py_runner.jl`) resolves `"tasks/…"` under `app/src/` (co-located runners) and other
scripts (e.g. `"writers/…"`) under `python/cecelia/`, and sets `PYTHONPATH=python/` so every runner
can `import cecelia.*`. Dependency split: light IO deps in `python/pyproject.toml`; heavy/conda/
per-platform deps in `pixi.toml`. See [`docs/todo/PY_PACKAGING_PLAN.md`](todo/PY_PACKAGING_PLAN.md).

### Every language boundary carries a version

Julia and Python meet at two places, and **each one can end up with the two halves running different
code**. One holds a long-lived Python process that is *adopted* rather than relaunched (it outlives a
backend crash or Ctrl-C on purpose); the other spawns Python fresh every run, so it is the **Julia**
half that goes stale — `app/src` is Revise-tracked and a branch switch or a merge under a live server
does not always reload it.

| Boundary | Julia | Python | Mismatch → |
|---|---|---|---|
| preview worker (:7656) | `PREVIEW_PROTOCOL` (`app/src/preview.jl`) | `PROTOCOL` (`preview/preview_worker.py`) | refuse to adopt, relaunch |
| task params (`run_py`) | `PY_CONTRACT_VERSION` (`app/src/py_runner.jl`) | `CONTRACT_VERSION` (`cecelia.utils.script_utils`) | the runner exits, naming the restart |

**Bump both sides together**, and add a row rather than a bespoke check. The pairs are asserted equal by
the `language boundaries agree on their protocol` testset — before it existed the preview pair had been
bumped by hand three times and the fourth was nearly missed.

**When to bump is BEHAVIOURAL, not structural: whenever an adopted older peer would answer
differently.** A changed message shape is the obvious case; a bug fixed *inside* an adopted process is
the one that gets missed, and it is the worse of the two. `PREVIEW_PROTOCOL` 5 is exactly that — the
reply shape is byte-identical to 4, and the only change is that AF preview no longer dies on an
`AttributeError`. Left unbumped, a backend carrying the fix adopts the broken worker and serves the bug,
which is how the fix appeared not to work at all. The version is the only thing that can refuse a
process we did not start, so anything we would not want served from the old code has to move it.

Why versions at all, rather than trusting the processes to match: a mismatch is **never a clean
failure**. A stale peer answers the handshake perfectly and then misreads the actual work. The three
real occurrences read as `unexpected keyword argument 'mask'`, a bare `Preview failed`, and
`invalid literal for int() with base 10: 'CH3'` — none of which named the cause. The params guard lives
in `script_params` (the one function every runner already calls) so a new runner is covered without
doing anything, and an ABSENT `CECELIA_PY_CONTRACT` is allowed through so replaying a saved params file
by hand still works.

### …and both ends of a resident-Python socket carry the same frame cap

Every message on the preview leg is **one JSON frame carrying a whole payload** — a set of AF-corrected
channels, a contact sheet of PNGs. Both ends cap the size of a frame they will accept, the two caps
are independent, and one number governs both:
`WS_MAX_FRAME_SIZE` (`app/src/utils.jl`) = `WS_MAX_SIZE` in `preview_worker.py`, asserted equal by the
`resident python legs agree on their frame cap` testset.

This is the protocol-version failure in a value nobody thought of as a version. The Python side had been
raised to 64 MiB with a comment saying the 1 MiB default "is not a graceful degradation — the server
rejects the frame and closes the connection, so the preview would fail on big images only". All of that
was equally true of the Julia side, which nobody set: HTTP.jl's client default is 16 MiB, so the
**backend was the narrow leg**. A whole-frame flow-metrics sheet on a 1044×1102 movie is 36.3 MB in one
frame, and it arrived as `websocket closed with status 1009: message too large` — on every image except
the 418×434 one the panel had been developed against.

A cap is a backstop, not a budget. A producer that can emit tens of MB still has to bound what it
sends — see `FLOW_INSPECT_MAX_PX` (`api/src/optical_flow_api.jl`), which crops the flow sheet rather
than relying on the transport to survive it.

### Layer ownership

| Concern | Layer | Notes |
|---------|-------|-------|
| Data model (project/image/set structs, ccid.json) | Package | `model/image.jl`, `model/set.jl`, `model/project.jl` |
| Config loading, path helpers | Package | `config.jl` |
| Versioned-variable helpers | Package | `helpers.jl` |
| Lockfile / `with_transaction` | Package | `model/project.jl` |
| Task abstract type + validation | Package | `tasks/task.jl` |
| Concrete task implementations | Package | `tasks/<category>/<name>.jl` |
| Task param specs (JSON) | Package | `tasks/<category>/<name>.json` — single source of truth |
| REST route handlers | API | `api/src/routes.jl` |
| WS task queue + status push | API | `api/src/sockets.jl` |
| HTTP/WS server entry point | API | `api/src/server.jl` |
| Serving task param specs to Vue | API | `GET /api/tasks/definitions?category=X` |
| UI rendering, param forms | GUI | Vue, Pinia — no param definitions duplicated here |

### REPL-runnable contract

```julia
using Cecelia
init_cecelia!()

# Load by UIDs
img = init_object("proj-uid", "img-uid")

# Type dispatch
run_task(ImportOmezarr(), img, Dict("pyramidLevels" => 2))

# String dispatch (ergonomic for notebooks/scripts)
run_task("proj-uid", "img-uid"; fun_name="importImages.omezarr", params=Dict("pyramidLevels" => 2))

# Batch
run_tasks("proj-uid", ["uid-1", "uid-2"]; fun_name="cleanupImages.smooth", params=params)
```

Both forms validate params against the co-located `.json` spec before running. Invalid params throw `ParamValidationError` with the constraint that was violated.

**Side channels are dependency-injected, not hard-wired.** `_run_task` takes `on_log`,
`on_progress`, and `on_process` callbacks (defaults: `println`, no-op, no-op). The task is
sink-agnostic — it never references the WebSocket. The API binds these to `ws_log`/`ws_progress`
and the process registry (`api/src/sockets.jl`); a REPL/test caller uses the defaults or injects
its own. This is the mechanism that keeps the package runnable headless — a task that called
`ws_progress` directly would break the contract and fail with no WS running.

### Audit table (post-cleanup)

| File | Classification | Reason |
|------|---------------|--------|
| `app/src/config.jl` | PACKAGE | Config loading, path helpers — no HTTP |
| `app/src/utils.jl` | PACKAGE | `gen_uid`, `_path_bytes` / `_dir_bytes` — pure utilities |
| `app/src/helpers.jl` | PACKAGE | Versioned-dict helpers — pure |
| `app/src/model/image.jl` | PACKAGE | CciaImage; round-trips every ccid.json field (status, attr, imChannelNames, filepath) |
| `app/src/model/set.jl` | PACKAGE | CciaSet, `init_object`, `delete_image!` |
| `app/src/model/project.jl` | PACKAGE | CciaProject, `delete_set!`, naive `with_transaction` lockfile |
| `app/src/tasks/task.jl` | PACKAGE | Abstract type, validation, REPL contract |
| `app/src/tasks/importImages/omezarr.jl` | PACKAGE | bf2raw via callbacks — no WS |
| `app/src/tasks/importImages/remove.jl` | PACKAGE | File deletion + ccid.json update — no WS |
| `app/src/tasks/cleanupImages/smooth.jl` | PACKAGE | Python subprocess via callbacks — no WS |
| `app/src/tasks/*/*.json` | PACKAGE | Param specs — served via API, not bundled in Vue |
| `app/src/gating/population_manager.jl` | PACKAGE | Gating engine + `pop_df` unified accessor (cell/track) — pure, no HTTP |
| `app/src/plotting/plot_data.jl` | PACKAGE | Summary-plot aggregation (`pop_df` → histogram bins / frequency counts) — pure `Dict`, no HTTP |
| `app/src/plotDefinitions/*.json` | PACKAGE | Plot-type specs (one plot per file) — served via API like task specs, not bundled in Vue |
| `api/src/server.jl` | API | HTTP+WS entry point, router |
| `api/src/routes.jl` | API | REST handlers — delegate to package; shape responses only |
| `api/src/gating_api.jl` | API | Gating/plot HTTP routes — delegate to `pop_df`/`plot_summary_data`; serve plot specs (`GET /api/plots/definitions`), aggregate (`POST /api/plot_data`) |
| `api/src/sockets.jl` | API | WS task queue, process registry, `_kill_tree`, status push |

The plotting canvas obeys the same boundary as everything else: **aggregation is a PACKAGE function**
(`plot_summary_data`, headless-testable, returns a plain data structure), the **route is a thin API
wrapper** (parse request → call package → serialise), **plot specs are PACKAGE JSON served over a GET
route** (Vue keeps no copy), and the **Vega-Lite rendering is frontend-only** (the package never emits
chart config, only aggregated numbers). A summary panel that needed bespoke Julia HTTP code, or a Vue
component that computed bins from raw cells, would be a boundary violation.

> **Cleanup (this audit):** the pre-separation monolith orphaned in `app/src/` —
> `server.jl`, `tasks.jl`, `projects.jl`, `metadata_handler.jl` — was deleted
> (none were loaded by `Cecelia.jl` or the live server; one even `include`d an already-deleted file).
> Task implementations were consolidated from flat `tasks/*.jl` into co-located
> `tasks/<category>/<name>.{jl,json}`, matching the module pattern.

---

## Data model ↔ ccid.json contract

See [`docs/OBJECTMODEL.md`](OBJECTMODEL.md) for the full schema, versioned field conventions, and disk layout.

**Invariants to enforce here:**

- `save!` must write back **every** persisted field; a field not in the struct is silently dropped on next save. When you add a field: update the struct, `save!`, `_load_image`/`_load_set`, and add a round-trip test in `app/test/runtests.jl`.
- `api/src/routes.jl` does **not** parse or mutate `ccid.json` directly. All mutations go through package functions (`delete_image!`, `init_object` → mutate → `save!`). The only exception is project discovery (`_scan_projects_raw`), which reads `project.json` directly as a lightweight listing.

---

## QC (quality-control) sidecars

A task can exit 0 yet produce output that's quietly wrong (e.g. drift correction on a reference channel
that didn't track → the canvas balloons). The **QC layer** (`app/src/qc.jl`, image-owned) lets any task
emit **advisory** findings about the output it produced.

- **Convention:** one JSON per (task, output) at `1/{uid}/qc/{funName}/{valueName}.json`
  (no-value_name tasks → `"default"`). Written via `write_qc(img, fun_name, value_name, findings; …)`,
  read via `read_qc` / `read_all_qc`.
- **Contract:** each file has a generic `findings` list — `{level ("info"|"warn"), code, short, long,
  detail?}`. `"error"` is reserved: **QC never fails or gates a task.**
- **Boundary:** the **backend computes** findings (thresholds live in Julia — one source of truth); the
  **GUI only renders** them (badge + tooltip). `api_images_meta`'s `_image_payload` exposes
  `qc = read_all_qc(img)`; `frontend/src/lib/qc.ts` aggregates into a badge (ImageTable; MetadataPanel +
  whiteboard are later phases).
- **First producer:** `cleanupImages.driftCorrect` — persists the applied per-frame drift and flags a
  registration whose own measurements contradict each other (`drift.unreliable`), frames it could not
  register at all (`drift.unregistered_frames`), fast motion the trajectory smoothing left in the
  movie (`drift.motion_smoothed`), a large inter-frame jump (`drift.jump`) or abnormal
  XY canvas growth (`drift.canvas_expansion`).
- **A finding is worth more when it can't be fooled by the thing it is checking.** The first three
  drift findings above read the *trajectory*, so they can only compare it against an expectation of
  how much drift is normal — which is why a movie that genuinely moves a lot looks like a broken one.
  `drift.unreliable` instead compares the registration against **itself** (`shift(a→b) + shift(b→c)`
  must equal `shift(a→c)`), needs no ground truth, and separated every movie on this machine that
  registered (0.13–0.39 px RMS) from the one that did not (24 px) by ~60×. Prefer a self-consistency
  check over a threshold on the answer whenever the task can produce one.

(Where the data *is*, as opposed to how good it is, is not a QC concern — see
*Valid box* below.)

Full design + phased plan: [`docs/todo/QC_PLAN.md`](todo/QC_PLAN.md).

---

## Project memory — Blackboard as the narrative store across sessions

Each project carries durable narrative memory Claude Code can lean on across sessions — a
profile of what the project *is* (subject, cohort, goal, key channels) plus the threads
currently on the table plus recently shared frames. The memory lives inside the project
directory so it travels with `.ccbundle` export; there is no per-workstation "memory" state
outside `<proj>/`.

**Store.** The [Blackboard](../docs/todo/BIDIR_CONTEXT_PLAN.md) — markdown entries at
`<proj>/blackboard/<bb-id>/{entry.md, meta.json, .snapshots/entry@v<N>.md}`, registered in
`<proj>/settings/blackboard.json`. Two additions layered on the base:

- A reserved entry with id `profile` — auto-created on first list, seeded with five suggested
  headings (`## Subject`, `## Goal`, `## Modality`, `## Cohort / groups`, `## Key channels`);
  Subject + Goal are what the briefing enforces before treating the project as authored.
- `meta.status: open | resolved | parked` on every entry (missing backfills as `open`). Status
  transitions travel through a dedicated `POST /api/blackboard/status` endpoint — additive,
  no snapshot fired — separate from content revisions.

**Retrieval.**
- `GET /api/blackboard` + `GET /api/blackboard/entry` — list + read, both MCP-visible.
- `POST /api/blackboard/search` — case-insensitive substring over titles + bodies, title
  hits ranked ahead of body hits, ±40-char snippet, optional status filter, limit ≤ 50.

**Session open.** `get_session_briefing` (MCP) returns the profile body in full, up to 8
open Blackboard entries (title + updated-at), and the last 5 captures. `newProject: true`
when the profile has no signal past its seeded placeholder — guidance instructs Claude to
greet + ask the user to fill Subject + Goal before proposing anything. The 7-day lab-log
slice is *not* in the default briefing — `read_lab_log` still serves the chronological
view when a specific question needs it.

**Portability.** Every byte lives under `<proj>/`; `.ccbundle` already carries
`blackboard/**`, `captures/**`, `settings/blackboard.json`, `lab-log.md`. No per-workstation
memory path exists.

Full design + phase log: [`docs/todo/PROJECT_MEMORY_PLAN.md`](todo/PROJECT_MEMORY_PLAN.md).

---

## Valid box — which part of a store is data

A task may write a canvas larger than its data. Drift correction expands the canvas to hold the
whole trajectory and drops each frame into a **zeroed** canvas at that frame's own offset, so the
rest is padding — 3–56% of the z planes on real movies here, one going from 8 to 18. NGFF has no way to
say where the data is, so without this a consumer either treats padding as background (it will skew
any background estimate, and it borders real signal) or pays to process it.

**One question, one answer, on the store.** `zarr_utils.write_valid_box` / `read_valid_box`, under a
namespaced `cecelia` attr next to the pixels:

```python
box = zarr_utils.read_valid_box(path)                  # None  → the whole store is valid
box = zarr_utils.read_valid_box(path, timepoint=t)     # {'Z': (5, 13), 'Y': …, 'X': …}
box = zarr_utils.read_valid_box(path, level=1)         # rescaled to that pyramid level
```

Design points, each of which was a candidate mistake:

- **On the store, not in the producer's QC sidecar.** QC is advisory and task-scoped; a consumer
  would have to know *which* task padded and where its JSON lives. This is a property of the data,
  so it travels with a copy or an export.
- **`None` means "all valid",** which is every store that never padded. That is what lets a
  consumer have one code path instead of special-casing drift output.
- **The producer passes the numbers it placed the pixels with** — for drift,
  `correction_utils.drift_frame_slices`, the call the writer itself uses. Not a second derivation
  that can disagree. (Same discipline as *Calibration — three copies, one stamp* in `CLAUDE.md`.)
- **Level-0 coordinates,** rescaled on read by the same `DOWNSAMPLED_AXES` rule the NGFF scale uses;
  start floors and stop ceils so a level never crops real data.
- **One producer, but every derived store must carry it.** Drift correction is the only task that
  *computes* a box. It is not the only one that has to think about one — see the propagation rule
  below.

**Two traps.** The box is per timepoint, and each frame sits at its own offset *because* the
correction aligned them in the shared canvas — cropping each frame to its own box puts them back out
of register. Crop to a common region or not at all. And the intersection across all timepoints can
be **empty**, which is not hypothetical: it is true for 4 of the 9 movies in `kSUFux`, where the
z-drift exceeded the 8-plane stack depth.

### Propagating it — the rule for anyone writing a derived store

**A box that does not survive the pipeline buys nothing.** Drift correction writes one; what people
then segment is a *smoothed* or *AF-corrected* version of that store. If the box stops there, every
consumer sees "all valid" and the padding is processed anyway — which is exactly what happened:
`af_correct` and the (since-removed) `cellpose_correct` dropped it silently, and `smooth` carried it via
`read_valid_box(path)`, which on a per-frame box returns the **union over frames** — nearly the whole
canvas once the window drifts. The box survived in name while losing the only thing that made it
useful.

So there is **one call**, and it is unconditional:

```python
zarr_utils.carry_valid_box(src, staging)      # after the store exists; returns whether it carried
```

Never `read_valid_box` + `write_valid_box` — that is the union bug. `carry_valid_box` preserves
per-frame boxes as per-frame, and **self-refuses when the geometry moved**: it compares only the
axes the box speaks about, so a label store that legitimately dropped C still carries, while a crop,
a resize or a Z-MIP does not. A per-frame box additionally needs T at the same length, or the frame
index it is keyed by means nothing. That is why the caller never branches on its own mode —
`segment.branching` makes the same call whether it keeps Z in 3D or flattens it, and gets the right
answer both times.

**Absent is safe for a consumer that skips padding.** It reads `None` as "all valid" and merely does more
work. One that measures the frame counts the padding as image: *Distance to region edge*, and *Proximity
profile* over the image (`docs/SPATIAL.md` → *Drift padding*). The failure mode this guards against is not danger, it is *silence* — so silence is
what is forbidden: a runner that opens a `staged_store` must call `carry_valid_box`/`write_valid_box`
or carry a `VALID-BOX-EXEMPT: <why>` comment. Enforced by
`python/cecelia/tests/test_valid_box_propagation.py`, which also fails the read-without-timepoint
union pattern outright.

### Consuming it

Narrowing to the box belongs at the boundary the work goes through, once, not in each algorithm
behind it — segmentation does it in `SegmentationUtils.predict_from_zarr`, so every backend gets it
by implementing nothing (`docs/SEGMENTATION.md` → *Skipping the padding a drift correction added*).
The rule that boundary has to hold: **if it hands out several arrays for the same unit of work, all
of them narrow together.** Segmentation hands a temporal backend both a tile and a window through
time, read from different places, and narrowing one of them was enough to break it.

---

## Viewer

The browser viewer (`frontend/src/lib/webgpu`) drives image display, overlays and recording. See
`docs/todo/WEB_VIEWER_PLAN.md` for the migration and the current architecture.

- **One shader source for the viewer and 3D movies.** The WGSL lives in
  `frontend/src/lib/webgpu/shaders/*.wgsl` (+ `constants.json`, `uniforms.json`). The browser expands
  it (`shaderSource.ts`); every movie, 2D and 3D, runs the same files headlessly through `wgpu-py`
  (`python/cecelia/utils/wgpu_host.py`, `writers/render_animation_run.py`). Uniform slots are written
  by lane name on both sides, and the CPU-side inputs (camera from a view state, LUT rows, label
  palette) are pinned by `shaders/golden.json` in both test suites. Stills (card filmstrips, keyframe
  thumbnails) are the same frames as PNGs, served by the resident preview worker so a still does not
  pay a renderer's start-up (`docs/todo/STILLS_WORKER_PLAN.md`). Julia's CPU compositor
  (`image_render.jl`) is left for the crop panel's preview. See `docs/todo/SHARED_RENDERER_PLAN.md`.
- **Recording parity — a viewer drawing feature ships with the recording path, in the same change.**
  A shared shader is not enough: what the viewer draws is also decided by its INPUTS (which store, which
  files, which pops, which settings), and those reach a movie / still by a separate route —
  `viewerLook.ts` (the look) → movie config → `_overlays_raw_from_config` → `movie_mask` / the overlay
  closure → `render_animation_run.py`. A feature that changes what is drawn adds its input there too, with
  a runner test that draws it. "Movies don't draw it yet" is not a *Not covered* line in a plan — it is
  unfinished work, and only the maintainer can decide to ship without it. The inputs are one record,
  `ViewerDrawSpec` (`utils/viewer/drawSpec.ts`), which `ViewerWindow` draws from too (`drawSpecOf`): `RECORDED` marks each field recorded or not, and
  `drawSpec.test.ts` + the Julia check of `lookKeys.parity.json` hold both ends to it
  (`docs/todo/DRAW_SPEC_PLAN.md`).

### Slab reads — server side

`/api/viewer/slab` serves every voxel the viewer draws: bricks, flat volumes, planes, tiles, masks.
Three rules keep it parallel and correct (`docs/todo/SLAB_READ_PERF_PLAN.md`):

- **`BLOSC_NOLOCK` is set at load, in-process.** c-blosc 1.x serialises every decompress on one global
  mutex otherwise — concurrent reads ran at 0.34–0.95x of serial. `enable_blosc_nolock!`
  (`image_render.jl`) sets it where blosc reads it (msvcrt's `_putenv` on Windows) and `blosc_nolock()`
  reads it back the same way; a dev server refuses to start without it, and `/api/diagnostics` reports
  `bloscNolock`. Every launcher loads that file, so no launcher sets it separately. A spike that
  measures the lock itself reads its arm through `blosc_lock_as_launched!()` — after that file loads,
  `ENV` always says "1".
- **A route dispatched before `handle_stream`'s pool hop must hop itself if it does blocking work.**
  `try_serve_slab` runs on HTTP.jl's single interactive thread; its read, encode AND response write go
  to the default pool (`Threads.@spawn`). Without the hop, one decode stalled every other request
  (`/api/version` 0.7 → 60 ms during a brick burst); with the write left behind, concurrent responses
  queued on that thread (a 16-in-flight scrub took twice as long). `handle_stream`'s own hop writes
  the router response from the pool task too (`_write_router_response!`), so binary gating bodies
  (plotdata/density/membership) don't queue there either, and it runs `try_serve_movie`,
  `try_serve_board_asset` and `try_serve_static` in one pool task, so a movie body (up to
  `MOVIE_RANGE_MAX` per 206, a whole file chunked for a 200) doesn't either. What still writes on the
  interactive thread is small and fixed-size, e.g. auth 401/302, 403 refusals, the bad-uid 400, the
  slab's 400/409 errors, OPTIONS 204.
- **A large response body goes to HTTP.jl as a `Vector{UInt8}`, never a `reinterpret` view** — HTTP.jl
  copies any non-`Vector` body into a fresh `Vector` first, and from a `ReinterpretArray` that copy is
  element by element. `with_slab_bytes` wraps the volume's memory without a copy.
- **Reads go through `read_native`, which reads through the decoded-chunk cache** (`chunk_cache.jl`).
  Only reads that use part of a chunk are cached; the key is the level directory's (path, inode,
  mtime), which is only sound because every writer stages and promotes — a writer that rewrote chunks
  in place would be served stale. `.partial` stores are never cached. The budget is a Settings choice
  (*Server read cache*, `auto` = RAM/16, 256 MiB–4 GiB), not to be confused with the browser's VRAM
  `viewerCacheMB`.

### Mask vs channels in the viewer — a mask change never drops the channels

Every viewer renderer keeps the mask's lifecycle apart from the image's, so ticking a segmentation off
or on, switching it, or a preview / live run re-stamping, refetches the mask alone and never the
channels already on the GPU. The mask on screen is one id (`tileMaskSourceId`: segmentation, store,
rewrite stamp); `ViewerWindow`'s `applyMaskSource` hands it to whichever renderer is up, never
`reallocate()`.

- **Tiles** (`tileRenderer`): each slot's mask layer is stamped with the id it came from
  (`setLabelSource` / `needsLabel` / `uploadLabel`); the tile pump refetches stale masks.
- **Flat** (`volumeRenderer`): the same three calls per timepoint slot; the prefetch walk counts a
  resident frame with a stale mask as incomplete and `fetchTimepoint` fetches its mask alone. Each
  timepoint is budgeted with room for a mask whenever the image has a segmentation (`maskRoom`), so a
  toggle never changes how many timepoints fit.
- **Bricks** (`brickVolumeRenderer`): `setBrickSource` splits image identity (`sameBrickImage`) from
  mask identity (`brickLabelSourceId`). A mask change swaps only the label atlases — freed when off,
  fresh zeroed ones for a new mask — and the tick loop backfills every resident brick's mask
  (`labelBackfill`, timepoint on screen first). A label-atlas OOM falls back to a joint `setImage`.
  The cache budget includes the mask: when the image has a segmentation, `pickAtlasLayout` sizes each
  image atlas with room for its label atlas beside it (`maskBytesPerVoxel`), so a 12 GB pick is 12 GB
  with the mask on. A mask on an image sized without that room (a first preview) reallocates both.

**The GPU is lent to a movie render.** An offline movie render (`render_animation_run.py`) needs VRAM
beside the viewer's cache, so `movie_render.jl` runs it inside `with_gpu_lent` (`api/src/gpu_lend.jl`):
WS `gpu:lend` → every viewer window destroys its renderer and shows "GPU lent to a movie render"
(`composables/useGpuLend.ts`), `gpu:return` after the last render → it rebuilds a few seconds later.
If the render still runs out, it says what holds the GPU instead of a traceback.

Design + decisions: `docs/todo/MASK_DECOUPLE_PLAN.md`. A segmentation's halo / nuc files ride the same
mask as flag bits (their file set is part of the mask id), so toggling one is a mask change like any
other — `docs/todo/MASK_FILE_LAYERS_PLAN.md`.

### Multi-atlas contract (WebGPU brick renderer)

The brick renderer allocates N ∈ 1..`MAX_ATLASES` (=4) atlas textures per image — where N is what
`pickAtlasLayout` returns for the user's `viewerCacheMB` budget on this device's
`maxBufferSize`. Chromium/Dawn's per-buffer ceiling (~4 GiB) is the reason N > 1 exists at all:
workstation-sized budgets can't fit in one atlas but can in several.

- **Shader variants, not `binding_array`.** `frontend/src/lib/webgpu/brickShader.ts::makeBrickShader({ nAtlases })`
  emits one WGSL variant per N. Each variant declares N `texture_3d<u32>` bindings for the
  intensity atlas + N for the label atlas, and reads through `switch(atlasIndex)` over
  compile-time-literal `textureLoad`s. Standard WGSL — no `binding_array` runtime, which
  Chromium doesn't ship. `brickVolumeRenderer.ts` builds all four variants at construction
  (measured in ms on Dawn) and picks the matching one at atlas creation via
  `AtlasState.variantN`.
- **Slot encoding.** The page table stores a GLOBAL slot ID that spans all N atlases;
  `atlasIndex = slot / perAtlasCapacity`, `localSlot = slot % perAtlasCapacity`. Both the
  intensity writer (`writeBrick`) and the label writer (`kickLabelFetch`) decode and route
  bytes to `textures[atlasIndex]` / `labelTextures[atlasIndex]` at the local coord; the shader
  does the same decode before its `switch`.
- **Binding-number shift formula** (uniform at every N; N=1 collapses to today's layout):
  `atlas[i] = 2 + i`, `prevPt = 2 + N`, `lut = 3 + N`, `labAtlas[i] = 4 + N + i`,
  `pal = 4 + 2N`, `pick = 5 + 2N`. Each variant has its own bind-group layout — WebGPU forbids
  absent slots, so N < 4 doesn't leave gaps.
- **User surface.** `viewerCacheMB` (Viewer Advanced popover) is the only knob; N is emergent.
  Chip labels annotate multi-atlas picks (`, N×`); the caption reads "X MB across N atlases";
  the Debug panel → Bricks → Atlas row shows the actual N + VRAM the renderer chose.
  `?maxAtlases=N` URL knob pins the picker for debugging.
- **`binding_array` migration hook.** If Chromium ever ships the `binding_array` runtime
  (probe `report.bindingArraySupported` flips true), add one more shader variant using it and
  select on that flag. The existing fan-out is retirable behind a release or two of the
  runtime variant being the default. `probeBindingArraySupport` stays wired as advisory.

Design record: `docs/todo/WEBGPU_MULTI_ATLAS_PLAN.md` (P1+P2) and
`docs/todo/WEBGPU_MULTI_ATLAS_SHADER_VARIANTS_PLAN.md` (S0–S4), both shipped 2026-09-17.

---

## Linked brushing (viewer → gating)

```
Draw a region on the viewer's cell-selection layer
  → viewer POSTs /api/viewer/pick-rect {labels:[…], zLo, zHi, …}
  → Julia stores as transient "Viewer selection" pop; broadcast_ws gating:pop-tree
  → frontend ws.ts → every gating store on that document: tree gains the transient pop → flow plots highlight those cells
```

Julia stays the sole gate evaluator; the viewer only draws regions and displays membership.
See `docs/POPULATION.md` for transient pops.

Components: `ws.on(...)` in `onMounted`, `ws.off(...)` in `onUnmounted`.
This replaces R/Shiny's pattern of writing files + `reactiveFileReader`. No polling.

---

## WS broadcast

`broadcast_ws(msg)` in `server.jl` sends JSON to all connected browser tabs.
Clients tracked in `_ws_clients::Set` guarded by `_ws_clients_lock`.
`handle_ws` registers on connect, deregisters on disconnect.

---

## The log rail — one record shape, one tee, one way to start a child

Everything the app can say about itself reaches the bottom console, and there is exactly **one** way to
get it there: **a component reports by LOGGING, and the sink decides where that goes.** The package
emits ordinary `@info`/`@warn`/`@error` (it must stay usable headless — see *Layer boundary*); a server
installs `Cecelia.TeeLogger` to forward each record to its transport. Record shape, tee, ring and
child-process capture all live in **`app/src/log_stream.jl`**, because two servers need the identical
four and a second copy is how the two consoles would drift.

| Producer | Carrier | `source` |
|---|---|---|
| API server's own logs | `TeeLogger` → `server:log` | `backend` |
| preview worker :7656, Pluto :7660 | `spawn_logged` → the same tee | `preview` · `notebooks` |
| detached task runner :7657 | its own tee → `runner:log` on `/events` → relayed into the API ring; raw stdio inherited → terminal | `runner` |
| a task's Python | `run_py` → `on_log` → `task:log` (the task drawer) | *n/a — per-task, not console* |

### `run(cmd; wait = false)` swallows stdio — use `spawn_logged`

Julia's non-blocking `run` does **not** inherit stdio; it sends both streams to devnull
(`spawn_opts_swallow`). Long-lived children started that way (e.g. the preview worker's
`traceback.print_exc()`, its `print(..., flush=True)` diagnostics) went **nowhere at all** — not to
the console, and not to the `pixi run dev` terminal either. Anyone looking for them reasonably
assumed the terminal had them.

So `spawn_logged(source, cmd)` is the only sanctioned way to start a long-lived child. It pipes both
streams into the logger a line at a time and reassembles a Python traceback into **one** record
(header + frames in `detail`) — split per line, the frames classify as `info`, which the default view
hides, and the console would show a bare `Traceback (most recent call last):` with nothing under it.
Pinned by the *"long-lived children are spawned onto the log rail, never swallowed"* testset.

**The runner is the one deliberate exception, and must stay one.** It is spawned `detach = true`
because it has to outlive the backend; a pipe this process owns becomes a broken pipe on exactly the
restart it exists to survive. So it splits its output across two carriers — `@info`/`@warn`/`@error`
over `runner:log` to the console, and raw `stdout`/`stderr` **inherited** so it reaches the calling
terminal. Inheriting is safe where a pipe is not: the fd belongs to the terminal, not to us, and a
detached child keeps writing to it after we exit. It is also the right home for a **segfault dump**,
which the C runtime writes while the process dies — a pipe read by that same process is the worst
possible destination for the one output you most need. Both carriers are asserted by the same testset,
so the exemption cannot quietly decay back into silence. Details: `docs/RUNNER.md`.

**Corollary — "not `spawn_logged`" never means "leave it at the default".** The default for a
non-blocking `run` is devnull, so any spawn that opts out of the rail must still name its streams
explicitly. `api/dev.jl` had both of its long-lived spawns in this position and got one of them wrong:
Vite was launched with a bare `run(cmd; wait = false)` under a comment reading *"inherits stdio → Vite
logs into this terminal"*, so its build errors were discarded — and the resulting absence of Vite's
"ready" banner was written up as output buffering rather than as the discard it was. Both spawns there
are now explicit and pinned by a test.

### An exception is formatted, never interpolated

`@error "…" exception = (e, catch_backtrace())` is the most valuable line the backend can produce, and
the previous tee flattened kwargs with `"$k = $v"` — which rendered it as **857 characters of raw
`Ptr{Nothing}`** in the collapsed row. A backtrace is a thing to format (`showerror(io, e, bt)`), and
the formatted form belongs in `detail`. `log_record` also promotes the exception's first line into the
message, because half the call sites read `@warn "show_labels failed" exception = e` and the one word
that matters (`BoundsError`, `KeyError`) was otherwise a click away.

### A log line carries a sequence, because the transport is lossy

`broadcast_ws` **drops** a frame for a client whose queue is full rather than block a worker thread.
Task frames survive that — `GET /api/tasks/recent` reconciles them. Log lines had no equivalent: a
dropped line was gone, and nothing anywhere could tell it had happened. Every record now gets a
monotonic `seq` from a `LogRing`, so a client that receives `n+2` after `n` knows it missed one and
asks for the gap (`GET /api/logs/recent?since=n`). The ring also carries a `ringId`: a restarted server
counts from 1 again, and a client holding the old cursor would otherwise treat the new ring's first N
records as ones it already had — a restart that silently ate its own startup.

---

## WS message type reference

| Direction | Type | Payload | Handler |
|-----------|------|---------|---------|
| S→C | `task:status` | `taskId`, `status`, `imageUid` | `ws.ts` → task store |
| S→C | `task:log` | `taskId`, `log` (string) | `ws.ts` → task store |
| S→C | `task:progress` | `taskId`, `progress` (0–1 float) | `ws.ts` → `setProgress` |
| S→C | `task:hpc` | `taskId`, `stage` (`sync`/`queued`/`running`/`pull`, `""` when over), `jobId` | `ws.ts` → `setHpc`; a cluster run's own queue (`docs/todo/HPC_PLAN.md` Q4). Relayed from the detached runner like `task:log` |
| S→C | `task:result` | `taskId`, `imageUid`, `meta` (Dict) | `ws.ts` → image/task store |
| C→S | `task:run` | `taskId`, `projectUid`, `imageUid`, `module`, `task`, `params`, `poolName`, `target?`, `hpc?` | `sockets.jl` → `handle_task_run`; `poolName` (string) overrides the task-spec `resource_pool` when non-empty — set by the pool dropdown in `TaskRunner.vue`. `target` `"hpc"` dispatches the task to the cluster (the env chip; `docs/todo/HPC_PLAN.md`), in the `hpc` pool; `hpc` = `{cpus, memGb, gpus, walltimeMin}` overrides over the spec's `"hpc"` block |
| C→S | `task:cancel` | `taskId` | `sockets.jl` → `handle_task_cancel` — asks the scheduler (`cancel_task!`, kills the process tree), background jobs (`cancel_job!`) and the runner, then answers with `task:cancel:ack` |
| S→C | `task:cancel:ack` | `taskId`, `found` | `ws.ts` → `cancelAcked`. `found: false` = nothing in this backend was running it; the row drops its "Cancelling…" and logs why. A hit needs no more — the task's own `cancelled` frame follows |
| C→S | `chain:run` | `projectUid`, `chain`, `imageUids`; or `runId` (+ `startNode`) to resume; or `fromRun` to replay a past run (`imageUids` optional); or `template` (an inline template doc, never saved) instead of `chain` — the runner's Queue after | `sockets.jl` → `handle_chain_run` — starts a chain run in a `Threads.@spawn`; does not block the WS thread. Replay: `docs/SCHEDULER.md` → *Replay*; inline: *Queue after* |
| C→S | `chain:cancel` | `runId` | `sockets.jl` → `cancel_chain_run!(runId)` — sets the cancelled flag; nodes check it between steps (does **not** kill currently-executing subprocesses — see `docs/TODO.md` → *Set-scope / incremental node subprocesses not killed on chain cancel*) |
| C→S | `chain:continue` | `projectUid`, `runId`, `nodeId`, `imageUids?` | `sockets.jl` → `handle_chain_continue` — continue a parked manual step: this process, then the runner, then (run not live) on disk + resume. Answers `chain:continue:result` (`continued`, `refused` uid→reason). See `docs/SCHEDULER.md` → *Manual steps* |
| S→C | `chain:run:started` | `runId`, `projectUid` | broadcast when a chain run begins |
| S→C | `chain:run:done` | `runId`, `projectUid` | broadcast when `run_chain` returns successfully |
| S→C | `chain:run:failed` | `runId`, `projectUid`, `error` | broadcast on unhandled error in `run_chain` |
| S→C | `chain:node:queued` | `runId`, `projectUid`, `imageUid`, `nodeId`, `fn`, `params` | `server.jl` event-bus subscriber → all clients; `ws.ts` → `taskStore.addFromChainEvent`. Node submitted to its pool, waiting for a worker slot (no `startedAt` yet) |
| S→C | `chain:node:running` | `runId`, `projectUid`, `imageUid`, `nodeId`, `fn`, `params` | Same path. Fired when a pool worker actually starts the job — this is when `startedAt`/elapsed begins |
| S→C | `chain:node:waiting` | `runId`, `projectUid`, `imageUid`, `nodeId`, `fn`, `params` | same path. A manual step finished prepare and is parked for the user (`chain:continue`) |
| S→C | `chain:node:done` | `runId`, `projectUid`, `imageUid`, `nodeId`, `fn`, `params`, `result` | same path as above |
| S→C | `chain:node:failed` | `runId`, `projectUid`, `imageUid`, `nodeId`, `fn`, `status` | same path; `status` is `failed`/`skipped`/`cancelled` (the frontend maps `cancelled` to a cancelled entry, not failed) |
| S→C | `server:log` | `seq`, `ts`, `level`, `source`, `message`, `detail?` | `ws.ts` → `log.pushServer`. Everything the backend side says — its own logs and every child process's output. `seq` lets a client detect a dropped frame and refetch it; see *The log rail* |

### `task:result` — mandatory fields for filepath-producing tasks

Tasks that write an image version **must** include `valueName` and `filename` in `meta`:
```json
{ "valueName": "default", "filename": "ccidImage.ome.zarr" }
```
`ws.ts` uses these to update `img.filepaths[valueName]` in the Pinia project store **in-memory**. Without this, `valueNameSelection` widgets (e.g. in cellpose correction) show nothing — the store is only refreshed from disk when the project is reloaded. The on-disk `ccid.json` is always written by the Julia task regardless; the `task:result` is the in-session live update.

Tasks that also write OME dimensions can merge both into one return:
```julia
merge(zarr_meta, Dict{String,Any}("valueName" => value_name, "filename" => basename(zarr_out)))
```
---

## REST endpoint reference

| Method | Path | Handler | Purpose |
|--------|------|---------|---------|
| `GET` | `/api/chains?projectUid=X` | `api_chains_list` | List chain template names for a project |
| `GET` | `/api/chains/get?projectUid=X&name=Y` | `api_chains_get` | Fetch a chain template JSON |
| `POST` | `/api/chains/save` | `api_chains_save` | Write a chain template JSON (`{projectUid, template}`) |
| `GET` | `/api/pools` | `api_pools_list` | Return initialized scheduler worker pools as `[{name, limit}]`. Used by `TaskRunner.vue` and `ChainModule.vue` to populate pool dropdowns. Returns only pools that have been explicitly initialized from the cecelia config `pools` section. |

For the full chain of existing project/image/task REST routes see `api/src/routes.jl`.

---

## Language boundaries

```
Vue 3 + Pinia   →  UI only; no analysis logic
Julia            →  task dispatch, gating, statistics, REST/WS API, HPC
Python           →  image I/O, PyTorch, Cellpose
```

The Julia half is one process in production and optionally **two in dev**: the API server, and a
detached **task runner** that owns the resource pools so a backend restart does not kill work in
flight. Same code, driven through the same sink-agnostic `execute_task`/`execute_chain`; the API server
relays its frames rather than translating them. Dev-only on purpose — see [`docs/RUNNER.md`](RUNNER.md).

**Never add Rust or a fourth language.** The rationale:
Python owns all image I/O and ML regardless of what orchestrates it. The remaining work (gating, HMM,
spatial stats, clustering) maps 1:1 from R to Julia's scientific ecosystem (StatsBase, Distributions,
Distances). There is no systems performance argument for Rust when the computation is iterative research
workflows over scientific data structures.

(The distribution shell does not change this: Cecelia ships via a conda `constructor` installer +
browser, with the Julia server serving the built frontend — no Rust, no Electron, no bundled browser.
See `docs/SHIPPING.md`.)

---

## H5AD / LabelProps layout

```
{proj}/1/{uid}/labelProps/{valueName}.h5ad
```

| HDF5 group | Content |
|------------|---------|
| `/obs` | Per-cell DataFrame (`label`, population assignments) |
| `/var` | Channel metadata (var names = intensity column names in `X`) |
| `/X` | float32 n_cells × n_channels intensity matrix |
| `/obsm` | Named arrays: `spatial` (centroids), `X_umap`, `temporal` |
| `/obsp` | Neighbour-graph files (`spatialGraph/`) only. Sparse: `spatial_connectivities`; `spatial_distances` only when the graph was not built per timepoint |
| `/uns` | Metadata: `intensity_measure`, `spatial_cols` |

Julia reads via HDF5.jl. Writes go through a **Python subprocess** (`python_bin_path()` running an
`anndata.write_h5ad` script) — anndata's encoding spec (categoricals, sparse CSR, encoding attrs) is
complex to reimplement and changes between versions, so we don't write H5AD from Julia directly.
(No in-process PythonCall — the package has no Python dependency; all Python is out-of-process.)

### LabelProps Julia reader (`app/src/label_props.jl`)

Fluent/pipeable lazy reader (`label_props(...) |> verb |> as_df`), mirrors Python `LabelPropsView`;
HDF5 opens inside `as_df` (in a `do` block) — no leaked handles. **This `LabelProps` chain is the
standard idiom for all cell-level data access** — see `docs/DATAMODEL.md` for the verbs and rules.

Intensity columns in `X`: `{measure}_intensity_{i}` where `i` is channel index and `measure` comes
from `uns.intensity_measure` (default `"mean"`).

---

## Gating engine (planned — replaces flowWorkspace/cytolib)

Lives in Julia, operates on H5AD files written by Python tasks.

- **Gate types**: rectangle, polygon, ellipse, quadrant, boolean combination
- **Population hierarchy**: tree; each node is a named population with a boolean mask over its parent
- **Gate coordinates**: always in transformed space (logicle/biex first, gates drawn on top — same convention as FlowJo)
- **Storage**: per-segmentation sidecar `gating/{value_name}.json` (NOT `ccid.json`); population tree = `{name, gate, children: [...]}`
- **Viewer integration**: *linked brushing*, not gate-drawing — the viewer draws an image region → POSTs the inside cells' label IDs to `/api/viewer/pick-rect` → Julia mirrors them as a transient population and broadcasts `gating:pop-tree` (see flow above + `docs/POPULATION.md`)
- **logicle transform**: port Logicle.cpp (Parks et al. 2006); Python implementations available as reference

---

## OME-ZARR dual-format

> Moved here from `CLAUDE.md` (2026-08-20).


Two layouts coexist — the reader handles both:

| Source | Layout | `multiscales` location |
|--------|--------|------------------------|
| bioformats2raw | Series wrapper: data at `zarr/0/[level]` | `zarr/0/.zattrs` |
| `create_multiscales()` | Flat: data at `zarr/[level]` | root `.zattrs` |

Detection is **structural** — does `path/0` carry a `multiscales` attr, not what the path ends in.
Both layouts have a `0/` child (a group in one, the level-0 *array* in the other), so the suffix
tells you nothing. One resolver per language, and everything goes through it:

| Language | Resolver |
|---|---|
| Python | `zarr_utils.py` → `series_base` (used by `zarr_data_to_list`/`open_as_zarr`/`open_zarr`) |
| Julia | `app/src/model/zarr_store.jl` → `series_base` (used by `read_ome_metadata`, `update_ome_scale!`, `qc.jl`, `store_rev`) |

Never assume one format, and never hand-roll the check — always go through the readers (see
*Image / OME-ZARR access — always go through `zarr_utils`* above).

**The trap this cost us twice:** hardcoding `zarr/0/.zattrs`. For a flat store that path *exists*
(the level-0 array's own, empty `.zattrs`), so the code doesn't error — it finds no `multiscales`
and returns silently. First it made `resync_ome_meta!` a no-op on any image with a processed
variant active; then it made `sync_zarr_calibration!` land only its OME-XML half on the 8-bit
import + crop outputs, leaving a store whose XML said `TimeIncrement="10.0"` while its NGFF t axis
said `scale: 1.0` — and the viewer, which prefers NGFF, rendered 1 s/frame.

Callers of `read_ome_metadata` should still resolve `img_filepath(img, VERSIONED_DEFAULT_VAL)` —
the `"default"` zarr, not the active one. That is no longer a layout limitation: physical size and
timing are acquisition properties, and the default is the store the importer syncs its corrections
into, so reading a processed variant would make the answer depend on what happens to be selected
for viewing.

---


---

## Repository layout

> Moved here from `CLAUDE.md` (2026-08-20) — CLAUDE.md keeps only the invariants that a session can violate.


```
cecelia-feijoa/
  app/          Julia package — Cecelia.jl (Revise-tracked) + each task's co-located Python
                runner (app/src/tasks/<cat>/<name>_run.py, run by path via run_py).
  api/          Julia API server scripts — NOT a package, NOT Revise-tracked
  frontend/     Vue 3 (Vite, TypeScript, Pinia)
  python/       Installable Python package `cecelia` (pyproject.toml here) — the IO LIBRARY only:
                analysis/IO helpers (cecelia.utils) + writers. NO task runners. Top-level, sibling
                to app/. This is what an external consumer (coastal) `pip install`s.
  preview/      Task-preview worker (preview_worker.py, :7656) — resident process that runs a task's
                real compute over the visible region. Runtime process, like mcp/.
  mcp/          Python MCP observer server (read-only Claude access to a running project) — separate infra
  pixi.toml     Python env + run templates (`pixi run dev|prod|frontend|stop`)
  docs/         Extended architecture and design reference
```

**What lives where.** `api/`/`frontend/` are single-ecosystem. `app/` is **the app** — Julia *plus*
each task's co-located Python runner; `python/` is the **installable IO library** (no task code):

| Dir | Language | What it is |
|---|---|---|
| `app/` | Julia (+ task Python) | The `Cecelia.jl` package: data model, scheduler, gating, and tasks. Each task is **three co-located files** — `app/src/tasks/<cat>/<name>.jl` + `.json` + (optional) `<name>_run.py`. The `_run.py` is run by path via `run_py` (never imported), so it doesn't make `app/` an importable Python package. `Project.toml`/`Manifest.toml`. |
| `api/` | Julia | HTTP/WS server scripts (`include`d, not a package). |
| `frontend/` | Vue/TS | The browser UI. |
| `python/` | Python | The installable **`cecelia`** IO library — **no task runners**: `python/cecelia/utils/*` (zarr/OME/dim/label-props/tracking/… helpers) + `python/cecelia/writers/*` (h5ad write-side). `python/pyproject.toml` ships only `cecelia` + `cecelia.utils`. This is what coastal `pip install`s. |
| `preview/` | Python | The task-preview worker (`:7656`): runs a task's own compute over one visible region so params can be judged before a full run. Resident (17.7 s of imports), un-pooled, returns the mask block rather than writing a store. Imports `cecelia`; not part of it. |
| `mcp/` | Python | The MCP observer server (`cecelia_mcp`): read-only Claude access to a running project over stdio, talking to the Julia API. Separate infra, not part of the `cecelia` package. `pixi run mcp` / `pixi run test-mcp`. See `mcp/README.md`, `docs/ai-assist/OBSERVER.md`. |

> **⚠️ Structural shifts.** (2026-07) The Python helpers moved `app/py/` → top-level `python/cecelia/`
> and were made a pip-installable package (import name `cecelia`) so external consumers — e.g. the
> sibling `coastal` project — can `pip install cecelia` and `import cecelia.utils.zarr_utils` with no
> `sys.path`/`PYTHONPATH` hack. (Later) The **task runners moved back out** of the package into
> `app/src/tasks/<cat>/`, co-located with their `.jl`, so `python/cecelia/` is the **IO library only**
> — coastal never pulls task code. `run_py` resolves `"tasks/…"` under `app/src/` and everything else
> (e.g. `"writers/…"`) under `python/cecelia/`, and sets `PYTHONPATH=python/` so runners still
> `import cecelia.*`. Dependency split:
> the light IO deps live in `python/pyproject.toml`; the heavy/conda/per-platform deps live in
> `pixi.toml` (each pin in exactly one file). Full design: [`docs/todo/PY_PACKAGING_PLAN.md`](todo/PY_PACKAGING_PLAN.md).

**Critical**: `api/src/*.jl` files are `include`d by the server script — they are **not** Revise-tracked. Changes to them require a server restart. Only changes to `app/src/` (the Cecelia package) are picked up by Revise.

**Adding a Julia dependency to `app/`**: `Cecelia` is path-sourced by **three** separate environments,
each with its own committed `Manifest.toml` that pins Cecelia's full dependency graph — so a new dep
must be re-resolved into **all three** and all three manifests committed together, or whichever env was
missed fails to precompile Cecelia (`ArgumentError: Package Cecelia does not have <Dep> in its
dependencies`). `Pkg.instantiate()` alone does NOT do this — it honours the existing (stale) manifest;
you need `Pkg.resolve()` (the `*-instantiate` tasks below now resolve-then-instantiate for exactly this
reason). After editing `app/Project.toml` (or `Pkg.add`-ing in `app/`):

| Env | Command | Manifest to commit |
|---|---|---|
| `app/` (package + `test-pkg`) | `pixi run julia-instantiate` | `app/Manifest.toml` |
| `api/` (WS server) | `cd api && julia --project -e 'using Pkg; Pkg.resolve()'` | `api/Manifest.toml` |
| `pixi run frontend`… `pluto/` (notebooks) | `pixi run notebooks-instantiate` | `pluto/Manifest.toml` |

Miss one and it precompiles fine everywhere else but dies in that one env — which is exactly how a
`Clustering`/`NearestNeighbors` add shipped a stale `pluto/Manifest.toml` and broke every notebook.

### Data layout
```
{proj}/0/{uid}/    image data (OME-ZARR, written by bioformats2raw)
{proj}/1/{uid}/    metadata (ccid.json, labels, labelProps/)
```

### Ports
Slot-0 numbers — the ones a single-user machine always sees:
- `8080` — Julia WS/HTTP server
- `5173` — Vite dev (proxies `/ws` → the backend port)
- `7656` — Task-preview worker WS (`preview/preview_worker.py`)
- `7657` — Detached task runner (`api/runner.jl`, dev only — see `docs/RUNNER.md`)
- `7660` — Pluto notebooks server

**Port slots — several users, one machine.** Each OS user runs their own Cecelia (own home → own
config dir → own single-instance lock), so the ports move as a set: port = base + 10 × slot
(`app/src/ports.jl`). Slot 1 is 8090/5183/7666/7667/7670, and so on up to slot 9. The stride is 10
because the child ports are adjacent; a stride of 1 would put slot 1's preview worker on slot 0's runner.
`service_port(:backend | :frontend | :preview | :runner | :notebooks)` is the one place a port is
computed — never hardcode a number.

- **Which slot:** `CECELIA_PORT_SLOT` when the launcher set it (`api/dev.jl` resolves it before starting
  Vite + the backend; children inherit it), else the user's **sticky** slot (`<config_dir>/port-slot`)
  while its backend + frontend ports are bindable, else the lowest slot whose five ports are all
  bindable. Sticky skips the runner port on purpose: our own runner outliving the backend is normal.
- **Persisted once the backend holds the lock** (`start()` in `api/src/server.jl`), so a refused second
  launch never moves it. Stable ports keep the URL and the observer MCP registration valid.
- **Who reads it back:** `app.py` reads the server-chosen port from `cecelia.lock`; `pixi run stop*`
  pass service names to `api/portkill.jl`, which maps them through the sticky slot, so a stop never
  aims at another user's Cecelia. Standalone `pixi run runner` / `preview` / `notebooks` bind the
  sticky slot's port too (`current_port_slot`; Python: `loopback.service_port`), so this user's
  backend finds them.
- **Per-service overrides still win:** `CECELIA_PORT`, `CECELIA_FRONTEND_PORT`,
  `CECELIA_PREVIEW_PORT`, `CECELIA_RUNNER_PORT`, `CECELIA_PLUTO_PORT`.
- **Ownership:** the sticky slot checks only backend + frontend, so another config dir's child can be
  on our child ports. Nothing adopts or kills one: the runner reports its config dir on `/ping`
  (`runner_launch!`, `runner_stop!`); Pluto 403s our session secret (`_notebook_server_probe`,
  `_free_notebooks_port!`); the preview worker 401s our API token (`_free_preview_port!`; `_ensure_preview!` raises
  `PreviewPortForeign`, a coded 409, instead of launching one that cannot bind). The dev
  supervisor's teardown and `pixi run stop*` ask the same questions through `PortKill.foreign_owner`.
- **Children die with their backend** (`spawn_logged(…; lifeline = true)`, `app/src/lifeline.jl`): the
  preview worker and the Pluto a backend launches exit when it dies by any route, so a crash leaves
  nothing on the ports. What can still be there is a live standalone run (`pixi run preview` /
  `notebooks`) — or the detached runner, which outlives the backend by design and idles out. *Access* is the API token's job (next section): slots stop collisions, the
  token stops another account from using your ports.

The runner's port **deliberately outlives the API server**, so two checkouts that share a
`CECELIA_DEV_DIR` (a worktree with a copied `.env`) share it too and cannot both run `pixi run dev`.
They also share the single-instance lock and the sticky slot. The second one's runner stands down with
a one-line message rather than a stack trace; override with `CECELIA_RUNNER_PORT` if you genuinely need
two.

### API token — only the launching user gets in
Loopback is shared by every account on the machine, and the backend answers
`Access-Control-Allow-Origin: *`. Without a gate, another user on a shared workstation, or any web page
open in your browser, could drive Cecelia as you: read and write projects, run tasks, use the debug
REPL. So every port answers only requests carrying the **API token** (`app/src/api_token.jl`):

- **The secret:** `<config_dir>/api-token`, 32 random bytes, mode 0600 (on Windows the per-user profile
  ACL). It is created by the first backend (or `pixi run dev`) and kept across restarts. Delete it to
  rotate; every browser then signs in again.
- **Programmatic clients** send `Authorization: Bearer <token>`. They all run as you and read the file,
  or get it from the env (Python: `loopback.api_token`, so a notebook's `CeceliaClient()` needs no token passed). The backend exports `CECELIA_API_TOKEN` to everything it spawns (runner,
  preview worker, task subprocesses). The observer MCP registration passes the file *path*
  (`CECELIA_API_TOKEN_FILE`), never the secret, because Claude's config is not owner-only.
- **The browser** signs in once through the launch link `/api/auth?token=…`, which `app.py` opens and
  `pixi run dev` prints. It sets an HttpOnly, `SameSite=Lax` cookie named per backend port
  (`cecelia_auth_<port>`), valid for a year. Lax keeps it off a cross-site page's fetch, but every
  `localhost` port is the same site, so `handle_stream` also refuses a browser request that did not
  come from its own page (`request_origin_ok`: `Sec-Fetch-Site`, else `Origin` vs `Host`; a plain
  navigation to the frontend passes). The link lives under `/api/` so Vite's dev proxy forwards it,
  with `Host` and `Origin` unchanged.
- **Gated everywhere:** the backend checks in `handle_stream` (router, static frontend, binary routes and
  WS upgrade alike). Only `/api/health` (launcher polling) and `/api/auth` are open. The runner gates
  every route but `/ping`, and refuses a POST with `ok = false`, so the task runs in-process. The
  preview worker refuses the WS handshake and fails closed with no token. Pluto keeps its own secret.
- **Refused:** a browser navigation gets a short "open Cecelia from its launcher" page. API calls get
  401 JSON. In dev, where Vite serves the page without the gate, the header chip reads *Not signed in*.

