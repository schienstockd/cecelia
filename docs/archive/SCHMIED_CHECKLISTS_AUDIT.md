> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> verdict is the QUAREP-LiMi checklists row in [`docs/ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*.
> **Outcome:** ideas 1–4 and 8 built in the Methods report (`app/src/ai/methods_sections.jl`,
> `methods_populations.jl` `_mr_pop_runs`; docs/ANALYSIS.md → *Methods report*). Ideas 5, 7, 9 and 10
> (image exports) went to a separate frontend change. 6, 11–14 not taken (below).

# QUAREP-LiMi publishing checklists — audit (2026-12-18)

Paper: Schmied C, Nelson MS, … Jambor HK. *Community-developed checklists for publishing images and
image analyses.* Nat Methods 21:170–181 (2024), doi:10.1038/s41592-023-01987-9; arXiv 2302.07005v2
(CC BY-SA 4.0 — the only licence checked; nature.com answered with a login redirect). Printable
checklists: doi:10.5281/zenodo.7642559.

**Mode:** Pull — the gap is what Cecelia's Methods report, board export and image stills say about an
analysis and its images. **Verdict: ideas.** A reporting standard, not a tool: nothing to run
head-to-head. The run was `get_methods_report` on MERTK set "MERTK" (7 images) and a code survey of
the four image outputs: the viewer's Save image, the board image strip, Figures, board/canvas export.

## The checklists (their Fig. 2 and Fig. 8)

Each item below is listed under the first tier that requires it.

- **Image format.** *Minimal:* crop, rotate or resize to the relevant content; separate the images;
  show an example image behind any quantification; mark where a zoom or inset sits in the full view;
  show the range of the phenotype.
- **Colours and channels.** *Minimal:*
  - make the channel annotation visible;
  - report brightness/contrast adjustments and use uniform colour scales;
  - apply the same adjustments to images that are compared;
  - make the colours accessible to colour-blind readers;
  - give each channel colour high visibility on the background.

  *Recommended:* a greyscale image per channel; a calibration bar for intensities. *Ideal:* a
  greyscale version beside any pseudo-colour image; a linear version beside any gamma-adjusted one.
- **Annotation.** *Minimal:* a scale bar or the image length; explain every annotation; keep
  annotations legible; don't hide key data under them. *Recommended:* image dimensions (pixel size,
  z step, frame interval). *Ideal:* imaging details such as exposure time.
- **Availability.** *Minimal:* share the images (lossless). *Recommended:* in a public database.
  *Ideal:* in an added-value archive.
- **Analysis workflows (established / novel / machine learning).**
  - *Minimal:*
    - cite the components and the platform; give the key settings;
    - provide example input and output, and code for novel workflows;
    - state manual ROIs and interventions;
    - give the sequence of steps and the exact versions (novel workflows);
    - for ML: cite the method, give access to the model, and use validation data that is not part of
      the training data.
  - *Recommended:* all settings, rationale and limitations. For ML: the training and test data,
    training metadata and training code.
  - *Ideal:* a screen recording, a container, a standard model format.

## Measured gaps and what happened to each

| # | Gap (evidence) | Tier | Decision |
|---|---|---|---|
| 1 | The set Methods described gates drawn on label set `mem`, but filed the segmentation that wrote `mem` and the denoising it read under *Also run* (MERTK, `_history_usage` seeded only cluster runs) | Minimal: sequence | **built**: `_mr_pop_runs` adds each label set holding a population |
| 2 | Run-log `env` held the engine version, device and seed (`cellpose_run.py`, `coastal_run.py`, cluster runners); `methods_report.jl` never read it | Minimal: exact versions | **built**: `methods_env_phrase` |
| 3 | 55 of 73 task specs had no `methodsText`. A hand correction read "Correct labels was run": its parameter is the op list | Minimal: manual interventions | **built**: edit counts from the ops; templates for crop, bin, resampleZ, z/t-projection |
| 4 | No voxel size, z step, frame interval or channels anywhere in the report | Recommended: dimensions | **built**: *Images* section |
| 5 | Display ranges: the board image strip keeps each frame's contrast and its legend says nothing about it. Figures already shares one range across tiles and says when it is set per tile | Minimal: report adjustments | **go**: strip legend line (frontend change) |
| 6 | Inset locator in Figures | Minimal | **no-go**: Figures has no zoom-tile kind; insets are drawn in Illustrator |
| 7 | Viewer Save image keeps only the scale bar and timestamp, with no channel key. A movie's title card already lists its channels | Minimal: channel annotation | **go**: Save image only |
| 8 | Models: no model access and no train-vs-applied statement | Minimal + Recommended (ML) | **built**: *Models* section |
| 9 | Default "Distinct" channel colours start at red then green (golden angle from 0°), the pair colour-blind readers confuse | Minimal: CVD | **go as a repair**: a CVD-safe default order, no warning |
| 10 | A track/cell colour-by measure has no colour scale on the strip | Recommended | **go**: colour bar for continuous colour-by |
| 11 | Sampling line in board Legends | Recommended | no-go: the *Images* section and the scale bars cover it |
| 12 | A computed checklist table at the end of Methods | — | no-go: box-ticking, mostly "author to supply" |
| 13 | Example data in the RO-Crate | Minimal | no-go: the crate deliberately carries no data; Crop + OME-TIFF export already make an example |
| 14 | Provenance on floating plot canvases | — | no-go: the board is the publication path and already carries it |

5–14 were decided by a fresh reviewer agent that saw the evidence but not the ranking. It corrected
three claims: the op counts already exist as QC metrics; Figures has no inset kind; movies already
name their channels.

## Already met (checked in code)

- The Methods report from the record cites tasks from Crossref, puts every changed setting in a CSV,
  stamps AI work with its model and hashes custom code.
- RO-Crate export and embedded board provenance.
- Panel letters and Legends.
- A scale bar on stills, Figures and movies, and no magnification statements.
- In Figures: a channel band in LUT colours, grey split rows, nearest-neighbour zoom, PNG only.
- Quarter-turn rotation only (no interpolation), and linear LUTs.
