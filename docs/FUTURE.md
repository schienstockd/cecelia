# Non-goals — don't rebuild these

Things that were **built, measured or decided against**, kept so nobody re-derives or rebuilds them.
Every entry carries a dated decision by the maintainer or a measurement on real data — that is the
bar for being here. Do not implement anything listed here without explicit instruction.

**What does NOT go here** (pruned 2026-12-19 because the file had become a place to park things nobody
picked up):
- **Work waiting on a trigger** ("revisit when someone asks", "when the ecosystem is ready") → the
  owning plan's *Decisions* section in `docs/todo/*_PLAN.md`, where the next person touching that area
  reads it. No plan? Then it is a `docs/TODO.md` item or nothing.
- **A real gap** (something the app computes but cannot show, a missing param) → `docs/TODO.md` or an
  issue. It is open work, not a deferral.
- **A library or optimisation idea with no measurement behind it** → nowhere. Profile first.
- **A pointer "for the record"** whenever a better alternative exists → nowhere. Only a decision
  someone actually took qualifies.

---

## Reducing image bit depth on import (8-bit conversion)

**What.** Convert images to 8-bit at import to shrink them, choosing an intensity window automatically.

**Why NOT — this is a non-goal, not a deferral.** It was built, measured and removed. Two findings
killed it, both on real data:

1. **The size win it was for is mostly available losslessly.** Measured whole-store on a real 16-bit
   acquisition: the codec alone (`blosc/zstd-3` + byte shuffle vs bioformats2raw's `blosc/lz4-5`) takes
   33% off with no pixel change and no extra write time. Discarding 8 bits then buys only a further
   27% — not the ~2x the design assumed.
2. **Every possible window is wrong in some way.** Per-channel skews the cross-channel ratio the
   analysis measures; one window per image leaves a dim channel with `its_max / brightest_max * 255`
   levels (measured: 87/255); a set-wide window needs a number nobody can produce without eyeballing a
   histogram, or a nominated reference that measurement showed spans 2.46x across nine movies. So the
   real choice was "low dynamic range **or** break the ratio" — and a reporter that is genuinely off
   must read as off.

**Revisit when.** Only if storage becomes a binding constraint that lossless compression cannot meet —
and then the honest form is a fixed divide by the detector's bit depth (data-independent, identical for
every channel/image/set, exactly invertible), not an automatic window. On the data measured, that puts
signal near 50/255.

**Also worth knowing:** 4 of 9 real movies had a channel **saturated at acquisition**. No window,
derived however cleverly, recovers those — there was always a ceiling on what this line of work could
buy.

**Five window designs were tried and removed**, which is the reason this is a non-goal rather than a
"needs more thought": two hand-tuned percentiles (a different gain per channel, and at the default of
100 one hot pixel setting the window); a typed absolute window (nobody can produce the number); a
set-wide window derived from a nominated reference image × a leeway multiplier (import ORDER became
load-bearing, and the nomination was a guess); a per-channel window (justified by a recorded window
that nothing downstream ever read); and one shared window per image (correct about the ratio, and the
dim-channel cost above is then unavoidable arithmetic).

**Reference:** `zarr_utils.store_compressor` (the measured codec table that replaced it);
`intensity_utils` retains the whole-stack histogram helpers the work produced, now used by AF
correction, segmentation normalisation and the import saturation check. `image_window` and
`rescale_stack_to_uint8` are gone (git history). `is_saturated` was removed with the feature and then
**brought back for its own sake**: clipping at acquisition is worth reporting whatever the bit depth,
and it is now a standard QC pass on every import (`saturation_run.py`, `qc.jl::saturation_qc_findings`).

---

## StarDist segmentation

**What.** StarDist (star-convex polygon/polyhedron detection) as a second segmentation backend next to
Cellpose and optical flow.

**Why NOT — a non-goal, decided 2026-11-02.** StarDist is built for nuclei, and we have no images with
a nuclear stain to build or validate it against. Shipping a backend we cannot check on real data is
the kind of surface the hardening audit exists to catch.

**Revisit when** someone brings a nuclear-stained dataset and wants nuclei segmented. The work is one
`SegmentationUtils` subclass implementing `predict_slice` plus a task, the same shape as
`CoastalUtils`.

**Reference.** [`docs/SEGMENTATION.md`](SEGMENTATION.md) → extension points;
[`docs/todo/HARDENING_AUDIT_PLAN.md`](todo/HARDENING_AUDIT_PLAN.md).

---

## Frame-interval check that sees cumulative drift

**What.** Flag a slow drift or a pause spread over unstamped frames, which the per-gap steady-interval
rule (`ims_meta.gap_timing` / Julia `_gap_timing`) misses: a 30 → 32 s slow-down with whole-second
stamps is flagged about 3 gaps late, and 14 s spread over 9 unstamped frames of a 60 s series (+2.6%
per frame) is not flagged.

**Why NOT — decided 2026-12-02 to keep the current rule.** Both limits share a cause: per-frame
tolerance can't see cumulative drift. Pinned as is by `app/test/golden/steady_interval.json`
(`KNOWN LIMIT` case) and the "pause spread over unstamped" tests in `test_ims_meta.py` /
`app/test/suite/steady_interval.jl`.

**Revisit when** a real series shows a drift or pause the rule missed. The work is a cumulative check
(elapsed time against steady interval × frames) in both `gap_timing` and its Julia port, with the
pinned cases flipped.

**Reference.** [`docs/inventory/DATA_ACCESS.md`](inventory/DATA_ACCESS.md) → Imaris `.ims` source metadata.

---

## Porting TissueMiner

**What.** A port of [TissueMiner](https://github.com/mpicbg-scicomp/tissue_miner) (Etournay et al.,
eLife 2015, doi:10.7554/eLife.07090; eLife 2016, doi:10.7554/eLife.14334): tissue-scale shear and
deformation from segmented, tracked epithelia.

**Why NOT — decided 2026-12-20 by the maintainer.** Deformation fields are outside the object model
(README → *Scope*). TissueMiner is unmaintained since May 2018 and is built on the archived Tissue
Analyzer; its datasets carry no stated licence. No user has brought data or a question for it.

**Revisit when** a user brings epithelial movies and a question that per-cell measures over imported
labels cannot answer. The work then is a plugin, not core.

**Reference.** [`docs/archive/DEVBIO_TEST_PROMPT.md`](archive/DEVBIO_TEST_PROMPT.md) (outcome note).

---

## Built-in epithelial developmental biology

**What.** Native support for epithelial devbio: surface projection of curved tissue, junction-network
segmentation and curation, shared-boundary neighbours, tissue-deformation tensors.

**Why NOT — decided 2026-12-20 by the maintainer.** None of it is a cell row (README → *Scope*), and
the field has a maintained stack: Cellpose or EPySeg for segmentation, EpiCure (napari, Institut
Pasteur; Development 2026, doi:10.1242/dev.205701) for curation and tracking. Cecelia reaches such data
only through import.

**Revisit when** a user brings EpiCure output and a question about per-cell measures over time. The
work then is an import smoke test: `segment.importLabels` renumbers a movie that keeps one id along a
track, so track identity needs the TrackMate track import plugin or a keep-ids option.

**Reference.** [`docs/SEGMENTATION.md`](SEGMENTATION.md) → *Importing labels*;
[`docs/archive/DEVBIO_TEST_PROMPT.md`](archive/DEVBIO_TEST_PROMPT.md).

---

## Adding entries

Only when the maintainer decides against something, or a measurement kills it. Each entry carries:
- **What** it is
- **Why NOT** — the dated decision, or the measurement (numbers, data)
- **Revisit when** — the concrete condition that would change the answer, plus what the work is now,
  so the next reader doesn't re-derive it
- A **reference** to the relevant doc
