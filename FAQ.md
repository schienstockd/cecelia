# FAQ — why is Cecelia built the way it is?

Short answers to the questions people actually ask about Cecelia Feijoa — why it's built the way
it is, and how the pieces fit. Deeper reasoning lives in [`docs/`](docs/); this is the quick version.

## Languages & architecture

**Why three languages — Julia, Python, and Vue?**
Each does a job the others can't do as well: Python for image I/O and ML (Cellpose, btrack,
PyTorch), Julia for orchestration, gating, and statistics (ported cleanly from the original R and
fast without a C extension layer), Vue for the interface. The split is a firm rule — see
[`docs/ARCHITECTURE.md`](docs/ARCHITECTURE.md).

**Why not Rust?**
Cecelia doesn't have a systems-performance problem to solve. The expensive work is imaging + ML
(already in Python) and research statistics (already in Julia, close to C speed); a fourth language
would add build and interop cost for performance the current stack already delivers.

**Why not port the remaining Python to Julia and drop a language?**
The Python that remains is there for *libraries* with no equivalent in another ecosystem — Cellpose,
btrack, scanpy/Leiden — so "porting" would mean reimplementing published algorithms. Full audit:
[`docs/archive/python-audit-report.md`](docs/archive/python-audit-report.md).

**Why keep all analysis out of the frontend?**
So the core package can run and be tested from the Julia REPL with no interface attached. The API is
a thin layer on top; the UI is just a view.

## Distribution

**Why is the app just a web browser instead of a desktop app?**
The Julia server serves its own frontend, and the window you see is your default browser pointed at
`localhost:8080`. No Electron, Tauri, or bundled Chromium — no second runtime to ship or maintain.
More in [`docs/SHIPPING.md`](docs/SHIPPING.md).

**Where did napari go?**
It's retired. The R version opened images in napari; Cecelia has its own WebGPU viewer in the
browser, covering 2D/3D, mask outlines, overlays, movie recording and linked brushing. There is no second app to
install.

**Why is there no traditional per-OS installer?**
The hard part is provisioning a multi-gigabyte Julia + Python + CUDA environment. A single bootstrap
command sets up Pixi and Juliaup and builds that environment reproducibly; only the install script
differs per platform.

**Do I have to choose GPU or CPU?**
No — it's detected at runtime (CUDA, Apple MPS, or CPU). Deliberately no checkbox: one less setting
to get wrong.

## Image processing

**Everyone says "use Dask" for out-of-memory images. Why doesn't Cecelia?**
Dask's default block layout over-fetches for the tiled/per-plane access Cecelia's hot paths use, and
going per-frame (one frame in memory, written straight to the output store) beats it on both speed
and peak RAM. Numbers and the `da.store` correctness edge case are in the completed plan, kept for its reasoning:
[`docs/todo/ZARR_STREAMING_PLAN.md`](docs/todo/ZARR_STREAMING_PLAN.md).

**Then how do live task previews work, if not by re-evaluating a lazy graph?**
Each task splits into a global part (normalisation window, background level — computed once and
cached) and a per-pixel part applied only to the visible region. A lazy graph over the crop would
recompute the statistic *from* the crop, so the preview would disagree with the real run. See
[`docs/SEGMENTATION.md`](docs/SEGMENTATION.md) → *Previewing params BEFORE a run*.

**Why does autofluorescence correction have almost no settings?**
Because a knob nobody can set by eye is a fossil, not a setting. You choose channels: which ones
compete for the same signal, which are autofluorescence-only references, and whether the competing
channels mark different cell types. The one other choice is the background method (triangle, Zack
et al. 1977, or Otsu); the background level itself is derived per channel from the image. Competing
channels split each voxel by `out = b × b²/Σbᵢ²`. There is no scale and no ceiling, and the output
stays in input counts.

## How it was built

**Was this really written by an AI?**
Almost all of the source, yes — by Claude Code under the maintainer's direction. Much of Cecelia is a
port of an existing peer-reviewed tool (the R/Shiny `cecelia`, *Nature Communications* 2025), and
for those parts the original's design and science were the reference. Other parts have no
predecessor: the WebGPU viewer, the offline renderer, the analysis board, notebooks and the chain
executor. Those were checked only here. See
[How this software was built](README.md#how-this-software-was-built).

**Then who verified the science?**
The maintainer. Claude works on real imaging data, reading projects and running tasks, but it
implements and doesn't judge: whether a segmentation caught the cells that matter, or a result holds,
was decided by the maintainer on the images. The per-part record is in
[`docs/PROVENANCE.md`](docs/PROVENANCE.md). Early releases haven't yet been independently tested by
other users — treat them accordingly.

## The record and AI

**What does Cecelia record, and why?**
Every step: its settings, version, who ran it and when, what it read and what it replaced. From that
record you can trace a number back to its settings, replay the steps on new images, see which
results an upstream re-run made stale, and draft a Methods section with its parameter table.

**What is a claim check?**
Before you write a result down, you state it as one sentence from its summary plot, with the
replicate. Cecelia checks it against the record, with no AI: were the compared images processed the
same way, how many replicates, are units calibrated. It warns and never blocks. See
[Checking a claim](user-docs/README.md#checking-a-claim).

**Why is AI off by default?**
Because what Claude reads is sent to Anthropic, and that is a decision for you and your institute.
Everything in Cecelia works without it. Turn it on in Preferences; a dialog first lists what is sent.
On a shared workstation, AI can be turned off for everyone. More in
[Using AI in Cecelia](user-docs/using-ai.md).

**Does the AI change my data?**
Kiwi, the in-app assistant, can't change anything in your project. A Claude Code session can add
things for you to review: chains, boards, notebooks, and proposed gates (marked ✦, undoable). It
can't delete images or projects or edit cell data, and it runs a task only when you approve the
call.

**What license is it under?**
GPL-3.0-or-later, inherited from the original `cecelia` R package rather than chosen fresh.
Third-party components are acknowledged in [`THIRD_PARTY.md`](THIRD_PARTY.md).
