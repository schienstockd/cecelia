> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Nearest
> current designs: [`docs/todo/AGENT_OVERNIGHT_PLAN.md`](../todo/AGENT_OVERNIGHT_PLAN.md) (agent runs
> scored against ground truth), [`docs/todo/QC_CORRECTNESS_PLAN.md`](../todo/QC_CORRECTNESS_PLAN.md)
> (known-result data), [`docs/todo/CODRIVE_RECORD_PLAN.md`](../todo/CODRIVE_RECORD_PLAN.md) (a
> co-driving session written to the Blackboard) and
> [`docs/todo/BIDIR_CONTEXT_PLAN.md`](../todo/BIDIR_CONTEXT_PLAN.md) (the Blackboard).
>
> **Outcome:** not run as of archiving (2026-12-14, `origin/main` 7831acff7); no plan exists for it.

# Architectural Audit & Feasibility Brief: "Cold-Plunge" Co-Driving Mode in Cecelia

## Role & Objective
You are acting as a senior systems architect auditing a proposed **"20-Minute Cold-Plunge Mode"** against the live **Cecelia** codebase (`app/`, `python/cecelia/`, configuration files, Blackboard, Kiwi, and terminal agent workflows).

Do **not** implement code yet. First, inspect the actual repository structure, modules, conventions, and security/workspace boundaries, then produce a concrete **Fit, Friction & Integration Audit**.

---

## 1. Concept Summary: What We Want to Test
We want to study **human–agent co-driving** in microscopy analysis by running rapid, time-boxed (20-minute) analysis sessions on **unseen public bioimage crops**.

Instead of pre-downloading massive local microscopy repositories, Cecelia deals a random **"Cold Plunge"**:
1. **Bounded Remote Fetch:** Pulls a small, compute-friendly spatial/temporal crop (e.g., `512x512` XY, `16–24` Z-slices, or `30–50` T-frames) over HTTP/S3 from curated public OME-Zarr / NGFF endpoints (IDR S3, BioImage Archive, BBBC, Cell Tracking Challenge).
2. **Pyramid-Guided Foreground Sampling:** Reads the coarsest multiscale pyramid level first to avoid empty slide glass/background, maps coordinates back to full resolution (Level `0`) using NGFF `coordinateTransformations`, and downloads only the intersecting chunks.
3. **Partial-Context "Plunge Card" (`t = 0`):** Gives the human + agent pair just enough context to work (`TCZYX` shape, physical voxel size, generic channel hints like `Ch0: Membrane`, `Ch1: Nuclear`, and a specific 20-minute analytical mission), while **hiding** the source study DOI, experimental condition, and benchmark ground truth so LLM agents cannot recall published answers from memory.
4. **Co-Driving Sprint (`t = 0..20 min`):**
   - **Agent:** Inspects image statistics/anisotropy, configures segmentation/tracking chains, sweeps parameters, builds histo-cytometry plots/spatial neighborhood boards.
   - **Human:** Uses the WebGPU viewer and linked plots to catch visual failure modes (bleed-through, merged boundaries, Z-drift, ID-swap tracking jumps), logging `Good` / `Bad` / `Unsure` verdicts and reasons.
5. **Verdict & Reveal (`t = 20 min`):** After the human commits a biological verdict, Cecelia unlocks the sealed metadata (and optional ground-truth label crop from `labels_url`) and generates a **Co-Driving Scorecard** summarizing pipeline timing, visual overrides, and segmentation/gating accuracy.

---

## 2. Proposed Architecture to Audit Against the Codebase

### A. Plunge Pool Manifest (`plunge_pool.toml`)
A TOML manifest defining:
- `[defaults]`: Time budget (`20` min), max crop dimensions (`crop_xy_px`, `max_z_slices`, `max_t_frames`), and a foreground quantile threshold.
- `[[missions]]`: Reusable task archetypes filtered by dataset dimensionality/channel count:
  1. **Mixed-Morphology Merge** (2D/3D multi-channel segmentation merge + spatial adjacency test)
  2. **Blind Histo-Cytometry Triage** (3+ channels; population gating + visual bleed-through verification)
  3. **Motility Regime Split** (`T > 1`; live-cell tracking + speed/confinement split + ID-swap audit)
  4. **Degraded-Signal Rescue** (low SNR / crowding / Z-attenuation parameter recovery)
- `[[datasets]]`: Remote OME-Zarr URL, optional `labels_url` for held-out reference masks, `compatible_missions`, `[datasets.public_meta]` (revealed at `t = 0`), and `[datasets.sealed_reveal]` (locked until `t = 20`).

### B. Anti-Leak Split: In-Project Brief vs. Out-of-Project Vault
Because terminal agents (e.g., Claude Code) have filesystem read access inside the active project workspace, storing ground-truth study IDs or DOIs inside the project folder risks leaking the answer if the agent greps workspace files.
- **In-Project (`<project_dir>/plunge_brief.json`):** Contains `plunge_id`, start/deadline timestamps, local `.ome.zarr` store name, `shape_tczyx`, `voxel_size_um`, `modality`, `channel_hints`, and the mission prompt. Safe for UI, Kiwi, and terminal agents.
- **Out-of-Project (`~/.cecelia/plunge_vault/<plunge_id>.json`):** Stores `dataset_id`, `source_url`, `labels_url`, `crop_origin_level0`, and `sealed_reveal`. Read only when the Reveal step is triggered.

### C. Canonical Local OME-Zarr Creation (`zarr_utils.py` & `run_py`)
- Remote HTTP chunk reading happens in a dedicated Python sampler (`python/cecelia/plunge/sampler.py`), reading only the remote NGFF store.
- Writing the normalized `TCZYX` crop into the local Cecelia project workspace **must** route through Cecelia's canonical OME-Zarr creation/import utilities (e.g., `python/cecelia/utils/zarr_utils.py` invoked via `app/src/py_runner.jl` / `run_py`) so pyramid generation, chunking, channel metadata, and `.zattrs` match native imported datasets 100%.

### D. Blackboard, Kiwi & Agent Coordination (`app/src/plunge.jl`)
- **`start_plunge!`:** Calls the Python sampler via `run_py`, registers the cropped image in the project, and posts the opening **Blackboard** entry with the mission prompt, channel hints, and 20-minute deadline so both Kiwi and terminal Claude Code sessions immediately see the shared objective without custom prompt hacks.
- **`reveal_plunge!`:** Requires a committed human/team verdict string, reads the `~/.cecelia/plunge_vault/<plunge_id>.json` file, optionally pulls the matching `crop_origin_level0` slice from `labels_url` as a reference label layer, and appends a **Reveal Scorecard** to the Blackboard.

### E. Co-Driving Telemetry & Evaluation Signals
We want to extract collaboration metrics primarily from existing project/Blackboard state rather than inventing heavy new logging infrastructure:
- **Time to First Label Store** (raw pixels $\rightarrow$ first candidate segmentation).
- **Time to First Linked Plot / Gate** (labels $\rightarrow$ quantitative histo-cytometry / motility analysis).
- **Metric-vs-Eye Override Log:** Counts and reasons from Blackboard `Good` / `Bad` / `Unsure` tags (specifically where the human rejects an agent's pipeline output after inspecting the viewer overlay).
- **Optional Ground-Truth Agreement:** Fast cell-count delta or IoU/Dice comparison when `labels_url` is available at Reveal.

---

## 3. Specific Audit Questions for You to Answer

Please inspect the repository directly and verify every assumption above. Organize your response around the following questions:

### 1. OME-Zarr Ingestion & `zarr_utils.py` Compatibility
- What is the exact canonical entrypoint for importing or writing a new image store into a Cecelia project today?
- What exact directory structure, pyramid levels, chunk shapes, `.zattrs` / OMERO metadata, and project registration files does Cecelia expect for a newly added image?
- Does the Python environment already include everything needed for remote HTTP/S3 OME-Zarr v0.4 and v0.5 reads (`zarr`, `fsspec`, `aiohttp` / `s3fs`), or are there version mismatches (e.g., `zarr-python` v2 vs. v3)?

### 2. Project Lifecycle, Registration & UI State
- How are images, label layers, chains, analysis boards, and tracks registered and discovered inside a project?
- Could "Deal a Cold Plunge" run purely as a CLI/script or Julia helper first before adding any native GUI buttons, or does the viewer/project loader require live state notifications?
- At `t = 20` ("The Reveal"), how straightforward is it to dynamically inject a second "Reference Ground Truth" label layer (cropped from `labels_url` at the exact same `crop_origin_level0`) so the user can visually toggle between their segmentation and the benchmark mask?

### 3. Blackboard, Kiwi & Claude Code Integration
- Inspect how the **Blackboard** currently stores entries, timestamps, claims, and `Good` / `Bad` / `Unsure` evaluations. Does it already capture enough structured metadata to compute our Co-Driving Scorecard, or would minor schema additions help?
- How do **Kiwi** and **terminal Claude Code** currently read project context and Blackboard state?
- Verify the **anti-leak boundary**: if `~/.cecelia/plunge_vault/` holds the sealed ground truth, are there any existing agent tools, MCP servers, shell permissions, or config paths that would accidentally expose `~/.cecelia/` or let an agent identify the dataset prematurely (e.g., via leftover NGFF metadata attributes)?

### 4. Timing & Compute Realism (The 20-Minute Budget)
- Given Cecelia's actual chain execution overhead (`run_py` startup, GPU/CPU Cellpose/StarDist/watershed calls, feature extraction, tracking), are the proposed crop bounds (`512x512` XY, `24` Z, `40` T) realistic for **multiple** iterative runs inside 20 minutes?
- Recommend adjusted default crop bounds per modality (`2D multiplex`, `3D confocal`, `2D+t tracking`, `3D+t tracking`) based on how Cecelia's pipeline executors actually perform.

### 5. Minimal Viable Implementation Plan (MVP vs. Phase 2)
Propose the smallest, cleanest path to test this in real co-driving sessions without bloating Cecelia's core architecture:
- **Exact files to add or touch** (with filepaths and module boundaries).
- **Architectural red flags or mismatches** where our sketch fights Cecelia's design philosophy—and what idiomatic Cecelia pattern we should use instead.
- **A 3-step MVP rollout:**
  1. *Headless / Scripted Plunge Dealer* (zero UI changes, populates a fresh or existing project + Blackboard).
  2. *Reveal + Ground-Truth Label Overlay + Blackboard Scorecard*.
  3. *Optional lightweight UI hooks* (timer badge / Deal & Reveal controls) only if justified after initial trials.

---

## 4. Expected Output Format
1. **Executive Verdict:** High-level fit assessment (`Drop-in`, `Minor Adaptations Needed`, or `Requires Rethink`) with top 3 architectural findings.
2. **Codebase Verification Matrix:** Table mapping each assumption in Section 2 against what actually exists in the repo (exact filepaths, functions, schemas, dependencies).
3. **Leakage & Failure-Mode Risks:** Remote Zarr v0.4/v0.5 edge cases, metadata leaks, `run_py` bottlenecks, or viewer sync pitfalls.
4. **Recommended Idiomatic Design:** Concrete adjustments so Cold-Plunge Mode feels native to Cecelia rather than bolted on.
5. **Step-by-Step MVP Spec:** Ordered checklist ready to hand straight into an implementation pass.