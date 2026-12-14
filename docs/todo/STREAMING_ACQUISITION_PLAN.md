# Streaming acquisition — analysis and QC while the microscope acquires — plan

**Status:** **parked** (2026-12-10). This is a design only, and nothing is built. Triggers: P0 (watch
folder) stands alone and serves any microscope; P1–P4 run on replay and need no microscope; P5 waits for a
ZEISS ZEN-blue microscope. Hardware control is **out of scope** and waits for Anthropic's Model
Hardware Standard (MHS) (Decision 2).

Reopens one line of [`ACQUISITION_ADVISOR_PLAN.md`](ACQUISITION_ADVISOR_PLAN.md) → *Milestone 3*:
"ZEN API streaming … is **not adopted**" (2026-11-19). That decision was taken with no ZEN-blue
microscope in prospect. This plan keeps that plan's rule that the advisor advises and does not
drive hardware.

## Goal

While a movie is still being acquired, Cecelia shows it, checks it, and runs a light chain on the
frames that have arrived. The user learns that a setting is wrong after the first timepoint instead
of after the last one, and sees early results while still at the microscope.

The test-acquisition check ([`ACQUISITION_TEST_CHECK_PLAN.md`](ACQUISITION_TEST_CHECK_PLAN.md))
already answers "is this image OK before I acquire the rest?" for a saved file. This plan moves the
same check to the first frames of the run itself.

## Verified facts (2026-12-10)

ZEN API docs 2026.11.1 (`zeiss-microscopy.github.io/OAD/zenapi`), the OAD `ZEN-API` README and
`python_examples/zenapi_streaming.py` / `zenapi_guidedacq.py`, and the `sebi06/napari-zenapi-streaming` README:

- **Software:** ZEN (blue) and ZEN core **≥ 3.11**. Not ZEN black (LSM 780), not Evident. The docs list
  no specific microscopes.
- **Transport:** gRPC through the ZEN API Gateway (Windows, ZMI installer). TLS is on by default
  (a self-signed certificate if none is set), and every call carries a `control-token` header. The
  gateway "can run anywhere on the local network". The napari plugin calls a remote Linux client
  "experimental … has not been validated".
- **Client:** `zen_api` wheels come from OAD GitHub releases (not PyPI), Python ≥3.12,<3.16. Our pixi
  env is `python = "3.12.*"` (`pixi.toml`).
- **Frames:** `ExperimentStreamingService.MonitorExperiment(experiment_id, channel_index,
  enable_raw_data)` is server-streaming. Each `FrameData` carries `frame_position`
  (t, z, c, s, m, x, y), `frame_stage_position` (x, y, z in m), `scaling`, and `pixel_data` (GRAY8/GRAY16,
  row-major 2D). One frame can hold several channels when they are acquired in one scan. Frames can
  arrive out of order: the napari plugin buffers them and skips duplicates.
- **Monitoring calls are always allowed.** Controlling calls (run experiments, move hardware) need
  *Unsupervised API Mode* (Tools › Options › ZEN API).
- **Guided acquisition in the example** = Load → Clone the detail experiment → `TilesService` add
  regions → Save → `RunExperiment` (blocking). It changes things between runs and does not move the
  stage directly. What `UpdateRunningExperiment` can change is not documented.

Cecelia (origin/main 34824b9b0):

- **No watch folder exists.** The only mention is `ACQUISITION_ADVISOR_PLAN.md:425`. Grepped:
  watch folder/dir, auto-import, FileWatching.
- **Chain node scopes** (`docs/SCHEDULER.md` → *Node scopes*): `image` runs once per image, `set`
  runs once after all images arrive, and `incremental` re-fires, debounced, on upstream `node:done`
  (used for plots). No scope re-runs on a **growing** image.
- **Tasks take the whole image.** No general t-range input. Several tasks are **temporal**, not
  frame-local. `cleanupImages.smooth` has a centred window (`temporalFrames`, default 3, up to 9).
  `segment.coastal` is optical-flow segmentation over neighbouring frames, with `normaliseToWhole`
  on by default ("model was trained on whole-movie scaling"). `opticalFlow.trainFlowModel` needs T.
- **Stores are staged.** `zarr_utils.staged_store` writes to a staging path and swaps it in, and
  `test_store_staging_convention.py` enforces this. `zarr_utils.trim_timepoints` is the one helper
  that resizes T in place.
- **Cecelia already shows a store while it is written:** a running segmentation's `.partial` store
  reaches the viewer through `live_outputs` (`app/src/tasks/task.jl`), `useLivePreview.ts` and `live=1`
  on the slab route. That path refetches on each re-stamp, bypasses the chunk cache, and strides level 0
  for pyramid levels that are declared but not yet written (`docs/SEGMENTATION.md` → *Previewing a running run*).
- **Live QC row** (`docs/SCHEDULER.md` → *Live QC row*) already refills per image as images clear a stage.
- **Node scope is one enum**: `ChainScope` (`app/src/tasks/chain/types.jl`) = image / set / incremental.
- **Writes already go one timepoint at a time** ([`ZARR_STREAMING_PLAN.md`](ZARR_STREAMING_PLAN.md)
  Decision 1: granularity = one timepoint in RAM).
- **"Live image" is taken.** In Cecelia it means an intravital/time-lapse image (e.g.
  `contactsMeshes.jl`, "mostly for live images"). This plan says **growing image**.
- **Pilot timing** (`ACQUISITION_ADVISOR_PLAN.md` point 6): the real zolIMa chain on a crop was not
  real-time. Denoise and segmentation dominate.

**MHS** (news coverage of the 2026-08-27 launch, `modelhardwarestandard.com`, HHMI/TechXplore,
2026-08-28): Anthropic's Model Hardware Standard, built with HHMI Janelia. A device driver exposes
read/write state and machine-readable physical limits. Agents reach it through MCP, a CLI or code.
It is a research preview by application and not open source yet. **No ZEISS/ZEN driver and no
frame streaming are described.**

The arXiv paper 2608.05266 (ZEISS authors, Versa X-ray microscopes, NavX API) has its agent act only
through curated MCP tools ("it cannot bypass the instrument interface"), with limits and safety
checks enforced outside the LLM. Its least reliable step was analysis code the agent wrote mid-run;
fixed, calibrated tools were reproducible. Its benchmark did not predict performance on unseen tasks.
The agent itself stays in their loop, choosing tools and order on the hardware.

## Decisions (2026-12-10)

1. **Scope = analysis and QC on arriving frames.** This covers a growing image in the viewer, the
   acquisition check on the first timepoint, and a light chain on frame windows. No experiment
   changes, stage moves or tile proposals are executed.
2. **Hardware control waits for MHS.** We write no guard, actuation or receipt code of our own. Once
   MHS has a ZEN driver, a control adapter joins the bridge (*Later*). This avoids duplicating a
   standard that already carries device limits.
3. **Frame intake through the read-only ZEN API stream.** This does not duplicate MHS, which
   describes no frame streaming. It needs no Unsupervised mode, so a facility can allow it without
   handing over control.
4. **One bridge process, `cecelia-acquire` (Python 3.12), outside the Julia server.** Behind it is
   one adapter interface (frames in). The ZEN adapter is the only module that imports `zen_api`, and
   a Replay adapter is the other implementation. ZEN versions change in one place.
5. **A growing image = a growing intake store, then a normal image on close.** The bridge adds one
   complete timepoint (all z, c) at a time. **Invariant: a reader never sees a T whose chunks are not
   all written** (zarr returns fill-value zeros for missing chunks, with no error). On close, the import
   path builds the ordinary multiscale image through `staged_store`, so no second image type survives
   the close. The mechanism is open for P1, see *Open design (P1/P2)*.
6. **Responsive chains = a fourth `ChainScope` value, `stream`, not a new chain engine.** It is one
   enum, so there is no second field next to `scope`. A stream node re-runs on each new window, debounced
   like `incremental`:
   - *Frame-local* tasks (measure, AF correction, frame-wise segmentation models) get a **t-range input**
     and append.
   - *Temporal* tasks (smooth, coastal, drift, tracking) get the window **plus a lead-in margin** of
     earlier frames, and their newest (w−1)/2 frames are marked **provisional** until later frames
     arrive. Whole-movie normalisation is frozen from the first window(s) for the stream run.
   - `set` tasks never stream. They run after close, through the existing resume.
   - **Stream outputs are provisional.** They must not be registered in `ccid.json` as the image's
     results, so they never appear in pickers. The full chain after close is authoritative and never
     reads them. How they are declared to the viewer is open (*Open design*).
   - **Trigger: the server polls the intake store's commit signal** (about 1 s), the signal
     *Open design* item 1 defines (the array shape only if that option makes it the commit). The bridge stays unaware of Cecelia, and
     Replay and ZEN behave the same. Each newly committed T is a window event for the stream nodes.
7. **The time budget is the frame interval, and a late node skips to the latest window.** If a
   stream node is still busy when windows pile up, it processes only the newest window next (plus
   its lead-in margin). It records the skipped t-ranges and shows "behind" on the node, so its
   backlog never grows. Intake is never blocked. The t=0 acquisition check runs first and alone, so the
   Goal's "wrong after the first timepoint" answer never waits on a slow node. The pilot timing
   (denoise 407 s, segment+measure 244 s on 256²×41 t) says the default stream chain is likely
   measure + a light frame-wise segmentation, not denoise + coastal. P3 measures this before choosing.
8. **No model in the real-time loop.** Rules are chain nodes with fixed parameters. Claude helps
   design the chain beforehand and reviews results afterwards. Our decision: arXiv 2608.05266 backs
   the fixed-parameter nodes (agent-written analysis was its least reliable step), not keeping the
   model out; their agent drives the scope.
9. **The bridge is started by the user (a CLI), not by Cecelia, through P5.** If Cecelia ever starts
   it, that goes through `jobs.jl` / `run_py`, never a hand spawn.
10. **Build against replay first.** Every phase up to P4 runs on an existing movie streamed at its
   real interval, so a microscope is needed only for P5.

## Phases (each is shippable alone)

- **P0 — watch folder.** A saved file in a set's folder → import → test-acquisition check → the set's
  chain. Works on every microscope (LSM 780, Evident) and needs no ZEN. **It has its own trigger** (any
  user who wants import-on-save), independent of P1–P5.
- **P1 — replay bridge.** `cecelia-acquire replay <image>` emits an existing movie frame by frame at
  its recorded interval into a growing intake store (Decision 5). Test case: an RFtn9f or zolIMa
  movie.
- **P2 — growing image in Cecelia.** Register on the first timepoint, refresh the viewer on each new
  timepoint, and run the test-acquisition check on t=0 (and again on a later t, for fading).
  The viewer and the **Live QC row** need the pieces under *Open design (P1/P2)*.
- **P3 — stream nodes.** `CHAIN_STREAM`, a t-range input on frame-local tasks, a lead-in margin and
  provisional edge for temporal ones, skip-to-latest, and gates/pops recounted per window. Measure the window time against the frame interval
  on P1 replays before choosing the default stream chain.
- **P4 — tracking on a growing image.** Extend tracks, or re-run on a trailing window. Pick by
  measurement.
- **P5 — ZEN adapter.** `MonitorExperiment` → the same writer as P1. First microscope session:
  connection from the Linux box (TLS + token), frame throughput over the LAN, and out-of-order handling.

## Open design (P1/P2), from the plan review, 2026-12-10

1. **Commit ordering.** zarr won't write past an array's shape (`trim_timepoints` resizes through
   `arr.resize`), so "chunks first, shape last" can't go through zarr directly. The options are a
   separate commit marker that every reader honours, or chunks through a second handle and then `resize`.
   Either way: pin one zarr format and separator for the intake store, reuse `zarr_utils`'
   `chunk_key_encoding` / `_codec_kwargs`, add a round-trip test, and keep the helper in `zarr_utils`
   (already exempt from the staging ratchet).
2. **Viewer.** The existing live preview (`live=1`, `live_outputs`, `useLivePreview.ts`) is
   **labels-only**, keyed on `.partial` (which maintenance sweeps), and lives only as long as **one
   running task**. A stream node sits idle between windows. P2 needs an image-channel equivalent, a
   chunk-cache rule for the intake store (the cache skips only `.partial` paths), and a declaration
   that lives as long as the **intake session**, not one task.
3. **Every reader** (`zarr_utils`, and `image_render.jl` on Zarr.jl) honours the commit signal from
   item 1, not only a refreshed shape, and reopens or refreshes on each window.
4. **Live QC row** lists only label sets registered in `ccid.json`, one count per image. Per-window
   counts from undeclared stream outputs need the session declaration from item 2.

## Later (not planned here)

- **Control through MHS:** overview → pops → proposed detail regions on the viewer → a person
  approves → MHS executes. Device limits come from the MHS driver.
- **In-run changes:** depend on what MHS (or `UpdateRunningExperiment`) can change mid-run.

## Open

1. Which microscope and ZEN version, and is the gateway installed?
2. Does the exported experiment XML hold laser power, gain and pinhole? (Open since 2026-11-19.) It would let
   the sampling rules run before the first frame.
3. Where does the bridge run? On the Linux host (preferred, but unvalidated by ZEISS) or on the
   microscope PC, writing to a share?
4. Apply for MHS preview access? (Maintainer's call.)
