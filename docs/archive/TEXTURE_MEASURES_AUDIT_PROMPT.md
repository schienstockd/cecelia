> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in `docs/<AREA>.md` and `docs/todo/*_PLAN.md`.
>
> **Outcome:** no plan was written from it, and the measures aren't built. The question came up again in the
> cellprofiler-fast audit (2026-12-24, `docs/ai-assist/EXTERNAL_AUDITS.md`): on four PhenoCycler sections texture
> gave no consistent gain over mean intensity. That row says when to look again.

# Opus audit: per-label texture measures

**Mode: audit and plan only. Do not implement. Output is `docs/todo/TEXTURE_MEASURES_PLAN.md`.**

## Goal

Cytoplasmic stains are homogeneous in some conditions and punctate in others. We want per-label texture features that separate these. Decide where and how they belong in Cecelia. Not every measure run needs them, so cost must be opt-in or cheap.

## Candidate features

Cheap, per-label pixel reductions:
- Coefficient of variation (std / mean), normalised per cell
- Top-percentile (e.g. p99) / median ratio
- Skewness, kurtosis

Need a filtered image first:
- Spot count and fraction of intensity in spots (white top-hat or LoG, radius ≈ puncta size)
- Std of residual after subtracting a heavy Gaussian blur (σ ≫ puncta)

Fallback only: Haralick/GLCM (quantisation, shape and pixel-size sensitive).

Known pitfalls: nucleus inflates variance for cytoplasmic stains; label edges and defocus blur bias CV (consider eroding labels 1-2 px); radius/σ depend on pixel size and puncta size, so they must be parameters; bit depth and background must be handled consistently across conditions.

## Phase 0: Discovery (required first)

Read `CLAUDE.md` and `INVENTORY.md`. Follow the discovery-first rule. Do not hand-roll anything a canonical abstraction already covers.

## Phase 1: Catalog what exists

Report with file paths and line refs:
1. The current measure-labels routine: entry point, how per-label reductions are computed (running sums vs per-label pixel collection vs histograms), per-channel handling, chunking/lazy loading, and where results are written (H5AD `obs`/`var`, `LabelProps`).
2. How `LabelProps` chain steps are defined and how new measures are registered.
3. How measure params are declared, including the typed `version` field on Params structs, and how param changes invalidate or version results.
4. Existing task functions that already compute any intensity statistics, filtering (top-hat, LoG, Gaussian) or spot detection. Flag duplicates and parallel implementation paths.
5. How downstream consumers discover new columns: Population Manager, gating, plots, cell cards, Vue param UI. Identify what, if anything, must be updated for a new measure column to appear.
6. Whether nucleus/cytoplasm masks are available per label, and how.

## Phase 2: Integration decision

Answer each, with evidence from Phase 1:
1. **Placement:** extend the normal measure routine, or a separate task function? Justify against the cost model below.
2. **Tiering:** which features are default-on (cheap reductions), which are opt-in (filtered-image features)? Propose param names and defaults.
3. **Cost:** does the routine currently hold per-label pixel values? If not, what is the minimal change to get percentiles/skew/kurtosis without a memory blow-up on large labels or chunked data? Estimate overhead on a representative image.
4. **Filtered image:** compute once per channel, then reduce per label. Where does it live (cached, transient)? Is there an existing filter path to reuse?
5. **Parameters:** radius, σ, erosion and normalisation as params. Should physical units (µm) be used instead of pixels, and does the existing pixel-to-physical conversion apply?
6. **Naming and schema:** column naming convention consistent with existing per-channel measures. Re-run and versioning behaviour.
7. **Nuclear exclusion:** how to apply when a nuclear mask exists; the fallback when it does not.
8. **UI/docs:** what the param UI needs, what docs/INVENTORY.md entries change.
9. **Validation:** a fixture-based check using real images (one homogeneous, one punctate) that shows the features separate them. Follow current testing philosophy: fixtures and real images, no new test infrastructure.

## Phase 3: Write the plan

`docs/todo/TEXTURE_MEASURES_PLAN.md` containing:
- Findings from Phase 1 (concise, with paths)
- Decisions from Phase 2, with rationale
- Phased implementation steps, each small enough for a Sonnet prompt
- Risks and open questions
- Add a row to the plan index

## Rules

- Re-read the relevant files before each phase; do not rely on earlier context.
- Stop and ask if Phase 1 shows the measure routine cannot support per-label pixel access without a structural change.
- Do not modify code outside `docs/`.
- Keep the plan terse. No restating of this prompt.
