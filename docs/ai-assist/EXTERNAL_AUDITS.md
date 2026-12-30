# External tools — how we audit them, and what we decided

Image-analysis tools now appear faster than anyone can read them, and AI-built ones all *look*
complete. This doc is the fixed procedure for looking at one, plus the record of every one we
looked at, so nothing is audited twice and every verdict says why.

**Start an audit:** `Audit <url> per docs/ai-assist/EXTERNAL_AUDITS.md` — in a window, or as an ask
brief once the ask queue lands (`pixi run ask --brief`; an audit brief stops after its report).
The session adds the tool's row to the [registry](#registry) in the same change as the report.

## The procedure

### 0. Which kind of audit is this?

| Mode | Starts from | Question | What it usually yields |
|---|---|---|---|
| **Pull** | A gap we already have (an open plan, bug or need) | Should we adopt this for that gap? | Every *adopt* in the registry so far |
| **Probe** | A link that arrived with no gap attached | Where do we disagree on our data? | Bugs in Cecelia: TACIT → per-cell AF correction, CoReg → drift fix, FastTIFF → OIR timepoint |
| **Position** | The pitch: measure, group, track and compare, with a record | Does Cecelia do the whole chain better than the stack of tools a user would otherwise combine? | Gaps in the chain and its record; a "Compared with" section for the README |

A probe goes on only if **we can run it head-to-head on our data**, or **it makes the opposite
assumption from ours on something we care about** (units, anisotropic z, the statistical unit, AF).
Neither → one-line registry row and stop. "Can we learn anything?" is not a question for either mode.
Say the mode in the row's *Question*.

**How a Probe is run.** One symmetric peer comparison per narrow mechanism (e.g. "per-cell
measurements → an experiment-level conclusion"); a Pull skips it. The other steps ask what Cecelia
can take, so they can never answer "they framed it better":

```bash
pixi run peer-audit --ext-path <clone> --ext-desc "<name, one line, url>" --mechanism "<question>"
```

One sandboxed `claude -p` on a `git archive` of `origin/main` with `CLAUDE.md` and `.claude/`
removed, so Cecelia's conventions don't grade the other tool (about $0.70). The brief
([`scripts/peer_audit/brief.md`](../../scripts/peer_audit/brief.md)): read their tool first and
write down its framing before opening Cecelia; judge the idea, not docs or maturity; every claim
about either tool cites code or a test, never a doc. Seven sections back: their framing, an
assumption each side refuses and what it costs, a case where theirs wins, **a question for their
author**, one for us, and a synthetic dataset with a known answer that would settle it (the
step-2 run). The deliverable is section 5: a ready-to-post question a human checks and sends, not
a backlog item. Check every Cecelia claim in the answer against the code first; one trial run cited
only our design docs.

**How a Position comparison is run.** A Pull or a Probe looks at one tool. A Position comparison
looks at the *chain*: the stack a user would combine to do what the pitch says, run end to end on
the same data as Cecelia. Each tool in the stack gets its triage row first (step 1). One comparison
per data type, since the stacks differ: 3D time-lapse (e.g. Fiji/TrackMate → CellTracksColab) and
fixed multiplex tissue (e.g. QuPath → CellProfiler).

- **Data:** public where possible (a comparison anyone can rerun can be published), plus a
  synthetic scenario with a known answer, so a disagreement says which side is wrong.
- **Same segmentation on both sides** (one label image, imported into each), so differences come
  from tracking, grouping, the joins and the record. Each tool's own segmentation is a second pass.
- **Their side runs on their settings:** tutorial defaults or a published example pipeline, scripted
  headless where the tool allows it. The maintainer looks at one of their outputs (a track overlay,
  a phenotype map) before anything is published, to confirm the run is fair.
- **The sheet**, filled per hand-off in the chain, for both stacks:

| Join | Scored as |
|---|---|
| Files | Files exported and re-imported by hand between steps |
| Identity | Object and track IDs survive the hand-off, or are remapped (and by what) |
| Units | µm, anisotropic z and the frame interval carry through, or are re-entered |
| Statistical unit | The comparison is made per replicate, and where that is declared |
| Record | The final number can be rebuilt from the record alone: settings, versions, inputs |
| Effort | Hands-on steps and wall time; only from a human GUI pass, otherwise left blank |

- **Triage rows** carry verdict *—* until the comparison runs; its findings then set the verdict.
- **What a finding becomes:** a different answer on the same data is a bug until shown otherwise
  (fixed or handed off, as in step 2); something they do that the pitch covers and we don't is a
  gap, with the grep or run that shows it and its cost in touchpoints; something outside
  [README → Scope](../../README.md#scope) is written down as out of scope, not as a gap. A break in
  our own record (an imported number that loses its trail) ranks above any missing feature.

### 1. Triage — about 10 minutes, answers four questions

| | Question | Stop here when |
|---|---|---|
| **Fit** | Does it handle our data: 3D, time-lapse, many channels, physical units (µm, anisotropic z)? | It is 2D-only, or screening-plate–shaped, and we'd learn nothing about our data. For a Probe, Fit picks what to run it on, not whether (Fiberpose, 2D-only: our SHG planes) |
| **Licence** | Can we use it as a dependency (GPL-3+ compatible), or only take ideas (NC, source-available)? | — (decides what step 3 may conclude) |
| **Maturity** | Authors, users, review on its changes, tests that compare with a reference | — (a single-author AI-built repo is read for ideas, not trusted for numbers) |
| **Overlap** | What does it do that Cecelia already does? Grep `origin/main` (`docs/inventory/*.md`, then the code, with synonyms) before saying Cecelia lacks something | Everything it does, Cecelia does |

Most tools stop here with a one-line registry entry. That is the point of the triage.

### 2. Is theirs the better approach? Measure, don't read

"Better" means: **on the same data, a better result, or the same result faster or simpler to run.**
A tool's own claims (speed, "matches ImageJ", coverage badges) are hypotheses until checked:

- Name the one task both tools do. Run it on one of our fixtures (`fixture_for`) or a project image,
  same input, and compare the outputs and the wall time. Ask before a costly run.
- Language is not evidence: our heavy steps already run compiled code (cellpose on the GPU, numpy,
  Julia). A Rust or C++ tool is faster only where a timing says so.
- Without the run, the verdict is at most **ideas**.
- **Run it even when the verdict will be reject.** Where outputs disagree, find out which tool is
  wrong before writing the verdict: a disagreement that is our bug gets fixed or handed off, and
  the row names the PR. Most of what audits have shipped came this way.
- A disagreement that is their bug may go to their tracker as a short note, once we have reproduced
  it and with his go-ahead. Mark it as written by Claude.

### 3. Verdict — one of four

| Verdict | Means |
|---|---|
| **adopt** | Use it as a dependency or replace ours with it. Needs a compatible licence and a step-2 run where it won |
| **ideas** | Ranked list of ideas, each with its cost (touchpoints) and the Cecelia file it would change; the user picks |
| **reject** | Nothing to take; one line why |
| **parked** | Worth taking, blocked on something named |

### 4. Report and record

- The report to the user: verdict first, then the ranked ideas, then what Cecelia does better,
  then where theirs does better, if a run showed it. Every "Cecelia lacks X" names the grep that
  showed it.
- Add a [registry](#registry) row in the same change. A long write-up goes in `docs/archive/`
  (frozen) and the row links it. Ideas that get built cite the row in their PR.

## Registry

One row per tool, newest first. *Verdict* uses the four words above; *Outcome* says what shipped or
why not. A reject or ideas row ends with **Better when:** and the case where a run showed theirs
doing better, so the row says when to look again. Leave it out when there is none; an unchecked
claim is not one.

| Tool | Looked at | Licence | Question | Verdict | Outcome |
|---|---|---|---|---|---|
| [OnKoLoop](https://github.com/pallavisurana1/OnKoLoop) ([bioRxiv](https://doi.org/10.64898/2026.12.27.777024); language models propose hypotheses from one oncology paper) | 2026-12-30 | not checked (code); CC-BY 4.0 (paper) | Probe: what does its evidence tracking say about Find leads? | ideas | Paper read, not run (text in, no images). Its hypotheses score 0.84 for falsifiability and 0.36 for support, and its AI judge gives the two that experts ranked last the same 0.69 as the third: we keep deciding in code. Support follows how many claims the first step extracts (r = 0.80, 12 models, one paper; hosted models are higher on both). Taken: show what a run compared and tell the next one ([`FIND_LEADS_PLAN.md`](../todo/FIND_LEADS_PLAN.md), Decision 11). Not taken: an AI score, several agents, literature lookup |
| [AnchorMap](https://github.com/jacobgil/anchormap) 0.4.0 ([bioRxiv](https://doi.org/10.64898/2026.12.20.775673); t-SNE plus terms that hold distances between groups) | 2026-12-30 | BSD-3 | Probe: is it a better cluster map than our UMAP? | parked | Run on CPU on two of our cluster runs, same matrix as the UMAP. **Tracks: no. Multiplex: parked** on false clumps. It scored higher on both: nearest 15 neighbours kept 48% against 25% (9,942 T cell tracks, motility + HMM) and 31% against 15% (649k PhenoCycler cells, scored on 20,000); rank correlation of map with data distances 0.78 against 0.49 and 0.87 against 0.58. 649k cells took 55 s. But it breaks continuous data into islands: epithelial cells fall into 26 pieces (UMAP 2, the marker data 1). On one round blob with no clusters, local evenness (about 0.95 = even) at 5 and 10 features was 0.72 and 0.85, against 0.91 and 0.95 for UMAP and 0.82 and 0.98 for t-SNE (one seed); at 3 features all three clump. Five to six other ways of scaling our data did not help; its attraction settings and `polish` cause part of it, and turning them off left our maps broken up. The paper reports no test on data without clusters. Needs 16 points or more, and takes every core unless capped. **Better when:** small multiplex populations sit on top of others: CD38 plasma cells recovered from map position 86% against 27%, endothelial 77% against 22% (populations from Leiden on the same markers) |
| [ProteomeFlow](https://github.com/yjzhng/ProteomeFlow) (desktop proteomics workflows) | 2026-12-28 | MIT | Probe: what do its plot and workflow interactions do that ours don't? | ideas | Read, not run (no images). Taken: board undo, clearing a plot selection on every page, dragging from a chain step to add the next one ([`PLOT_INTERACTIONS_PLAN.md`](../todo/PLOT_INTERACTIONS_PLAN.md)). Not taken: hover linked across plots, since our summary charts redraw to dim |
| [cellprofiler-fast](https://github.com/jedhubbsBCH/cellprofiler-fast) 0.3.0 (CellProfiler 4.2.8/4.2.9 with its slow steps rewritten in C, optional CUDA) | 2026-12-24 | MIT | Probe: is its 2D measuring faster than ours on large multiplex images, and are its texture features worth having? | reject | Tool not run: code and its benchmark files read. Two days old, one author. Its 17–24x is against stock CellProfiler split over 48 containers on the same machine, on many ~1 Mpx fields; the 3D steps checked go back to CellProfiler's code. Our block measuring took 23 s for 110k cells on a 25-channel 16,898 × 20,329 scan (shape and mean intensity; [`MEASURE_TILING_PLAN.md`](../todo/MEASURE_TILING_PLAN.md)). **Texture tested with our own code**, not theirs: spot fraction, CV and edge/centre ratio on ~56k cells, 60 channels, 0.51 µm/px, one 1 mm crop from each of four PhenoCycler sections on one slide. Predicting 8 held-out markers in an unseen section, all three together changed R² by a median of −0.007 to +0.031 over the mean intensities; the largest, CD68, ran from −0.021 to +0.047 between sections (shuffled texture: median +0.003). In the examples viewed at equal brightness, high spot fraction was mostly membranes, a neighbour's fibre or focus; CD68 and HLA-DR had real bright spots. Not tested: a stain that goes from smooth to punctate between conditions. Look again with images of one |
| [μSAM](https://github.com/computational-cell-analytics/micro-sam) (SAM2, 3D) | 2026-12-24 (first 2026-11-20) | MIT (code); weights' licence not found | True-3D segmentation of 2P T cells; then: click to correct a wrong cell? | parked | **Segmenting: no.** Found 83% of the cells Cellpose-SAM found, junk in padding. **Correcting: not now.** Of 20 hand-outlined cells Cellpose had wrong, the large model fixed 15 within 2 simulated clicks (small: 12), but drawing took 2.6 s a cell. Blocked on: drawing shipped and correcting still slow ([`CORRECTION_DIRECT_PLAN.md`](../todo/CORRECTION_DIRECT_PLAN.md) → *Why not SAM*) |
| [CompOmics/textmining](https://github.com/CompOmics/textmining) (HAMLET, grounded LLM extraction of proteomics metadata) | 2026-12-21 | Apache-2.0 | Probe: what does its extraction design say about mining papers for how people process images? | ideas | Not run (proteomics metadata, OpenAI-compatible endpoint, no images). Its own ablation (S0–S5, 3 models × 3 runs): splitting one prompt into three agents and adding per-field rules took F1 from ~0.3–0.65 to ~0.8; schema validation with retry and a self-critique round added nothing measurable. Taken: fixed fields, a verbatim quote per value checked by code, an `inferred:` marker, no critique loop, and used for a survey of 401 intravital and multiplex papers against our defaults: [`METHODS_PRACTICE_SURVEY.md`](../archive/METHODS_PRACTICE_SURVEY.md). One item met the pre-set rule (PhenoCycler: nuclear segmentation + ~5 µm expansion, 36/54), left for the maintainer; intravital tracking parameters are reported too rarely to judge (4–8 papers each) |
| [MuSpAn](https://doi.org/10.1038/s41467-026-75649-7) (Bull, Moore et al., Oxford, *Nat Commun* 2026; 100+ spatial statistics for 2D points and polygons) | 2026-12-24 | Academic, non-commercial | Probe: does its cross pair-correlation, tested against uniform points in a window, find what our contact test misses? | ideas | MuSpAn itself not run (the package installs only with credentials); its cross-PCF formula reimplemented on five PhenoCycler sections of one project (101k–170k cells). A random 5% of cells should read 1.0 at 90–105 µm: 0.90–1.10 against our real cells, section medians 1.20–1.96 against uniform points in a tissue outline, so we keep our random-labelling null. Of 376 population pairs, 32 had a 90–210 µm effect over 25% that contact missed or contradicted; shuffled within 500 µm tiles they kept a median 6–7% of it, against 60–86% for a planted signal, so it is mostly compartments. The A-vs-B distance curve is designed and parked: [`SPATIAL_PATTERN_PLAN.md`](../todo/SPATIAL_PATTERN_PLAN.md) Decision 10. Idea left, untested: region-to-region adjacency on merged patches (`neighbourStats` counts regions cell by cell). Not taken: persistent homology, KL/Wasserstein, network centralities. 2D only, no time |
| [No AI Slop manifesto](https://www.slopmanifesto.com/) (AIE Code Summit 2026) and the "No-Slop Cookbook" slide (Rafael Avigad, *Slop: A Deep Dive*, Perth AI, AI Disrupt Summit 2026; headings only seen) | 2026-12-23 | none stated | Probe: where does our process fall short of what they ask? | ideas | Values, not a tool, and no rubric, so not scored. Measured over 30 days instead: process tooling grew 59%, backend + frontend 13%, tests 33%, docs about a quarter. 236 of 608 merged PRs touched a result path; of 40 read at random, 19 could change a result and none records a person checking the numbers (unrecorded, not undone: the *Looks right* stamp exists but is off by default). All 236 trace to a prompt or a judge finding, so nothing to fix there. Taken: one number a week checked by the maintainer, and new process tooling replaces something or names its bug: [`WEEKLY_NUMBER_CHECK_PLAN.md`](../todo/WEEKLY_NUMBER_CHECK_PLAN.md). Not taken: longer human reviews of everything |
| Neutrophil tracking pipeline (Li 2026, [doi:10.3389/fbinf.2026.1748364](https://doi.org/10.3389/fbinf.2026.1748364)) | 2026-12-24 | no code link found | Probe: it lets two tracks share an object while cells touch, we end one | ideas | Method not run: 2D projections, needs hand-tracked training data, btrack not compared, and its merge step loses to its own plain version on HL60/HeLa. The question was measured on 16 of our T cell movies instead: 13% of mid-movie track ends, beyond chance, fall where a neighbour takes on the lost cell's volume. About half start the next track in the same frame, mostly one cell cut in two, which neither btrack's join nor our Flagged list can see. Both cases: [`TRACK_CUT_TOUCH_PLAN.md`](../todo/TRACK_CUT_TOUCH_PLAN.md) |
| [Imaris](https://imaris.oxinst.com/support/imaris-release-notes/) 11.1 (Oxford Instruments, commercial) | 2026-12-21 | Proprietary, perpetual + maintenance | Position triage: which stack, which data type | parked | Time-lapse rival in one app: Spots/Surfaces, trackers, ML filter, Vantage plots across groups (11.0 notes); Rebuild keeps creation parameters. Windows/macOS only, no licence here, so not run. The [Leukocyte Tracking Database](https://doi.org/10.1038/sdata.2018.129) (CC0) publishes two-photon videos with expert consensus tracks (drawn by hand in Imaris); its *automatic* Imaris tracks are shown only for one video (Fig. 2b, LTDB017a: shorter tracklets, speed and length differ from the experts at p ≤ 0.0001), not published as data. So Cecelia can be scored against the experts, Imaris cannot. Parked on a licence. |
| [Mastodon](https://github.com/mastodon-sc/mastodon) ([bioRxiv](https://doi.org/10.64898/2025.12.10.693416)) | 2026-12-21 | BSD-2 | Position triage: which stack, which data type | reject | Large 3D+t lineage tracking, still beta (README: "not released"). Measures, tags, CSV export; no comparison across datasets (docs: done "in MATLAB or Python"). Project file keeps units, no detector/linker settings found. Reads TrackMate XML, GEFF. Not in either stack: lineage, not the four verbs. Nothing to run it for: neither stack needs lineage editing. |
| [CellTracksColab](https://github.com/CellMigrationLab/CellTracksColab) ([doi:10.1371/journal.pbio.3002740](https://doi.org/10.1371/journal.pbio.3002740)) | 2026-12-21 | MIT | Position triage: which stack, which data type | reject | Time-lapse stack, after TrackMate: Condition/Repeat/FOV by folder, 3D track metrics, UMAP+HDBSCAN. Statistical unit differs by test: t-test on per-repeat means, randomisation test and Cohen's d pool tracks (`BoxPlots_Statistics.py` 270–370); Ripley's L and FMI 2D only. Every step an ipywidgets callback, no headless path: the run scripts the `celltracks` package. Record: filter and similarity settings to CSV, no versions or calibration. **Run 2026-12-25** on 3 videos: its default randomisation test on pooled tracks says p = 0.001 for speed where its own per-repeat t-test says 0.99 (experts' tracks, per video: 0.53). XML input merges same-named videos (`xml_loader.py:447`). [Write-up](../archive/POSITION_COMPARISON_2026_12.md). |
| [TrackMate](https://github.com/trackmate-sc/TrackMate) 7 ([doi:10.1038/s41592-022-01507-1](https://doi.org/10.1038/s41592-022-01507-1)) | 2026-12-21 | GPL-3 | Position triage: which stack, which data type | reject | Time-lapse stack, first step. Label-image detector has a 3D branch (`LabelImageDetector.java`), so it takes our labels. XML keeps version, calibration, frame interval, detector/tracker settings and the model. Jython scripting documented; headless Fiji not documented for TrackMate, test first. We already read its exports (`ccia-importTracks`). **Run 2026-12-25** (8.1.6; 7.14.0 in stable Fiji misplaces 3D label objects): links level with ours, identity held shorter in 5 of 6 video/population pairs. We already import its tracks. [Write-up](../archive/POSITION_COMPARISON_2026_12.md). **Better when:** points from a neighbouring cell matter more than long tracks: fewer in 5 of 6 pairs at its own 15 µm default, both 0 in the sixth |
| [CellProfiler](https://github.com/CellProfiler/CellProfiler) 4.2.9 ([doi:10.1186/s12859-021-04344-9](https://doi.org/10.1186/s12859-021-04344-9)) | 2026-12-21 | BSD-3 (modified text) | Position triage: which stack, which data type | reject | Tissue stack, measure step. TrackObjects 2D only and sizes in pixels (z spacing relative only), so out of the time-lapse stack. Headless `cellprofiler -c -r -p`. Record: whole pipeline, module revisions, version and timestamp written into every output (`Pipeline_Pipeline`). No multiplex example pipeline. **Run 2026-12-25** on 28,479 cells: same areas, means and positive cells; renumbers cells 1 to n where labels have gaps. [Write-up](../archive/POSITION_COMPARISON_2026_12.md). |
| [QuPath](https://github.com/qupath/qupath) 0.7.1 ([doi:10.1038/s41598-017-17204-5](https://doi.org/10.1038/s41598-017-17204-5)) | 2026-12-21 | GPL-3 | Position triage: which stack, which data type | reject | Tissue stack, first step: 2D only (every object on one z/t plane), no tracking, no clustering. Matched HALO at r > 0.89 on densities and distances ([Lab Invest 2025](https://doi.org/10.1016/j.labinv.2025.104246)). Headless `QuPath script`; classifier training is by clicking. Record: command history per image, "not fully exhaustive" (manual annotations missing). **Run 2026-12-25** on 28,479 cells: same areas, means and positive cells. [Write-up](../archive/POSITION_COMPARISON_2026_12.md). |
| [LangSlice](https://github.com/greenpolo/LangSlice) (atlas registration by coding agents: ~8 MCP tools, the rest in scripts on its library) | 2026-12-20 | BSD-3 | Probe: do our agents do better with the observer's data reads removed, reading through `run_scratch` instead? | reject | Claim test rerun with 24 reads removed: headline 3/3 and strict 1/3 in both arms; 6 of 93 numbers left unkept in scratch (0 of 67 with all tools), 0 misquotes (2), 10% cheaper. Agent `work/` made writable in the harness. Replies not trimmed: none too big for context: [`LANGSLICE_REDUCED_TOOLS_RESULTS.md`](../archive/LANGSLICE_REDUCED_TOOLS_RESULTS.md) |
| [idetik](https://github.com/Biohub/idetik) (CZ Biohub, WebGL2 OME-Zarr viewer library) | 2026-12-18 | MIT | Probe: does its browser-side chunk streaming beat our brick viewer? | reject | Not run. Every mechanism has ours on `origin/main`: pixel-matched LOD (`sseLod.ts`, ours with hysteresis), view halo (`brickScheduler.ts`, µm-sized for anisotropic z), 20-t playback prefetch (`volumeCache.ts` `prefetchWindow`, direction-aware and budget-capped), GPU budget + kept-until-needed eviction (page-table LRU), `settled()` (`awaitIdle` in `useVwShare.ts`). Real differences: it reads zarr in browser workers where we serve `/api/viewer/slab` from Julia; WebGL2 vs WebGPU; many viewports on one canvas, mesh/GLB layer, bloom. A head-to-head would vary all three at once. Look again if cold first-open becomes a complaint: time `/api/viewer/slab` against a browser zarr read of the same brick (one variable) |
| [napari-aft](https://github.com/DBI-INFRA/napari-aft) (AFT, Marcotti 2021, [doi:10.3389/fcomp.2021.745831](https://doi.org/10.3389/fcomp.2021.745831)) | 2026-12-18 | MIT | Probe: FFT-window orientation + neighbour order parameter vs our structure-tensor anisotropy (`segment.branching`) | reject | 2D-only napari plugin, one author, regression-tested. Synthetic fibres: same angle error clean (1.3–2.3°), ours better noisy (5–7° vs ~9°). EaMaVq SHG Z-MIP, 21 frames: angles agree at median 12–19° but p90 49–66°; their order parameter 0.09–0.34 (null ≤0.09) tracks our coherence only loosely (Spearman 0.51). The same order parameter on our σ=12 px field reads 0.38–0.62: it scores the smoothing, the blur bias SPATIAL_ANISOTROPY_PLAN Decision 4 rejected as an objective, so no cheap add-on; only a second estimator, unasked. **Better when:** direction rotates across the field: order parameter 0.997 → 0.66, our coherence 0.92 → 0.79; or a reviewer wants the published AFT number |
| [CAREamics](https://github.com/CAREamics/careamics) (N2V2) | 2026-12-18 | BSD-3 | Pull: denoise static z-stacks (SUPPORT needs a time axis), and drop the copied-in SUPPORT? | reject | Run on a photon-starved intravital mem-TOM movie (mid-Z, 256×256, 181 frames, ~0.25 photons/px/frame): each method denoised odd frames, scored on predicting the unseen even raw frame. Error above the photon floor: raw 188, gaussian σ=2 54, N2V2 2D 54, shipped SUPPORT 64 (53 once its scale is fitted). Static z-stack: N2V2 2D = 3D = 3D gaussian. ~50 s training each on an 8 GB laptop GPU. Found ours: SUPPORT output vs raw in cells is 0.05× at 1–5 counts, 0.42× at 5–10, 0.97× above 20 (a soft threshold), and its scale depends on the frame it is given (whole frame 0.77×, a bright crop 1.62×), while the measure form read intensities from the active (denoised) version. Fixed: the intensity picker now preselects the version a denoised one was made from (`intensityCalibrated: false` on `cleanupImages.denoise`, `_intensity_sources` in `api/src/routes/helpers.jl`) |
| [Pluot](https://github.com/keller-mark/pluot) ([arXiv 2605.14118](https://arxiv.org/abs/2605.14118)) | 2026-12-18 | Apache-2.0 | Pull: could it be the engine behind the agent's plot spec (S2, cap 20,000 rows), past the cap or straight from zarr/h5ad? | reject | Rust + wgpu, one author, v0.1, "experimental"; a layer list with camera matrices, not a grammar, and a second look beside Plot. Run headless here (iGPU and CPU lavapipe), same synthetic scatter: at 20k Plot in Chromium 0.10–0.14 s with a 1.6 MB SVG, Pluot SVG 0.18 s with 2.0 MB; Pluot SVG is one `<circle>` per point (1M = 101 MB), so past the cap only PNG helps. A `*.plot.json` has no headless renderer, and Pluot wouldn't fix that without the second look. [`PLUOT_AUDIT.md`](../archive/PLUOT_AUDIT.md). **Better when:** a static 200k–1M-point scatter with no browser: a 1M PNG took 0.59 s against matplotlib's 2.7 s |
| [QUAREP-LiMi publishing checklists](https://doi.org/10.1038/s41592-023-01987-9) (Schmied 2024) | 2026-12-18 | CC BY-SA 4.0 (arXiv) | Pull: what do our Methods report and image exports miss against the community checklists? | ideas | A standard, not a tool: measured on MERTK's Methods and the export code. The Methods dropped the segmentation a gated population lives on (fixed); built: engine versions from the run-log `env`, hand-correction edit counts, *Images* and *Models* sections. Image side to a frontend change: strip contrast line, Save-image channel key, CVD-safe default channel colours, colour-by colour bar. Not taken: inset locator, checklist table, example data in the crate. [`SCHMIED_CHECKLISTS_AUDIT.md`](../archive/SCHMIED_CHECKLISTS_AUDIT.md) |
| [Agentic-J](https://github.com/MMV-Lab/Agentic-J) ([arXiv 2606.02080](https://arxiv.org/abs/2606.02080)) | 2026-12-16 | Apache-2.0 | Probe: it takes the statistical unit from the agent's script, we require it on the claim | ideas | Fiji agent, no tests; not run (needs Docker + an OpenAI/OpenRouter key). Peer audit: their deterministic `summarize_deliverables` reads output bytes (empty, never labelled, 10x off a stated count, inputs copied through); the unit defaults to `image`, unchecked, so 3 mice × 4 images = n 12. Gap for us: the claim recital never reads the segmentation QC (`qc/segment.jl`) of the images it runs on, so a size-mismatch flag didn't reach the claim; built as the recital's `S0.segQc` check. [`AGENTIC_J_AUDIT.md`](../archive/AGENTIC_J_AUDIT.md) |
| Agent-to-GUI prior art: [napari-mcp](https://github.com/royerlab/napari-mcp), [magicgui](https://pyapp-kit.github.io/magicgui/), npe2, Fiji script parameters, [vizarr](https://github.com/hms-dbmi/vizarr)/Viv, [Neuroglancer](https://github.com/google/neuroglancer), [Vega-Lite](https://github.com/vega/vega-lite), [ECharts](https://github.com/apache/echarts), [Mosaic](https://github.com/uwdata/mosaic), [marimo](https://github.com/marimo-team/marimo), Vue Flow | 2026-12-14 | BSD-3 / MIT / ISC / Apache-2.0 | Pull: how should an agent show its own plot and layer in the GUI? | ideas | Docs read, nothing run. Taken into [`SCRATCH_VIEWS_PLAN.md`](../todo/SCRATCH_VIEWS_PLAN.md) → *Prior art*: push a store reference not pixels (vizarr), a schema-checked Plot subset in vgplot's shape, params from a signature (magicgui, Fiji `#@`) for S5; no second chart grammar, no code in the GUI process |
| [arXiv 2608.05266](https://arxiv.org/abs/2608.05266) (ZEISS, agentic X-ray microscope benchmarks; [code](https://github.com/natertott/agentic_microscopy_benchmarks_XRM)) | 2026-12-14 | arXiv non-exclusive; code MIT | Probe: what do agent benchmarks on a real scope say about our agent eval? | ideas | Materials X-ray tomography, 1 of 53 tests is image analysis: nothing to adopt. Holds: one agent matched two or three at fewer tokens; config models hit chance on held-out tasks (ROC-AUC 0.53/0.55); agent-written defect segmentation was the least reliable step, fixed tools reproducible. Weak: pruned RAG tuned and judged on the same 53 tests, no-RAG baseline "approximately as well", no test; validation 5 tasks x 3 repeats on one PLA cube; historical unbalanced design; ZEISS-funded (declared). Taken: corrected its citation in [`STREAMING_ACQUISITION_PLAN.md`](../todo/STREAMING_ACQUISITION_PLAN.md) decision 8. For the synthetic-scenarios eval: keep the chain arm as baseline, per-layer failures beside any composite, no cross-preset ranking, N = 1 qualifies but doesn't rank |
| AI-record repos Gemini named: [vc](https://github.com/steveyegge/vc), [aider](https://github.com/Aider-AI/aider), [claude-code-transcripts](https://github.com/simonw/claude-code-transcripts), [git-ai](https://github.com/git-ai-project/git-ai), [entire](https://github.com/entireio/cli), [ai-disclosure](https://github.com/ggfevans/ai-disclosure), [AI policies list](https://github.com/melissawm/open-source-ai-contribution-policies) | 2026-12-12 | Apache-2.0 / MIT / CC0; vc none | Probe: does anyone check where a solo maintainer's agent effort goes? | reject | No. Each repo records how a change was made, not where effort went. vc's harness-gravity lesson rests on its own `ISSUE_POLLUTION_ANALYSIS.md`: 74% of supervisor-filed open issues were test noise, and the repo stopped two days later (2025-11-25). Our judge already drops that kind of noise at verify (408 of 1357 findings dismissed before the queue). Aider's per-release blame share and benchmark exist, but benchmark files are ≤3% of what it touches each year. The Dev-process ceiling in `effort-ceiling.toml` came out of this |
| Peer comparison trial: [EVAnalyzer](https://github.com/evanalyzer/evanalyzer), [Tribus](https://github.com/farkkilab/tribus) again | 2026-12-11 | as below | Probe: does a symmetric brief find what the take-ideas audits missed? | — | Became "How a Probe is run". The brief did most of the work, with or without CLAUDE.md; removing CLAUDE.md won on EVAnalyzer, mixed on Tribus. Raised, not yet checked: Summary plots default `statUnit` to `individual` despite our own pseudoreplication checks; unimodal markers (CD11c, IBA1) may get no valley cut; Tribus-style declared marker rules |
| [biopb agent-napari](https://github.com/biopb/biopb) ([image.sc post](https://forum.image.sc/t/announcing-biopb-agent-napari/121352)) | 2026-12-06 | MIT | Check the agent scratch plan against theirs | ideas | Design matched; four gaps folded into [`AGENT_SCRATCH_PLAN.md`](../todo/AGENT_SCRATCH_PLAN.md) #2783: one worker per session, shared `scratch_env()` (from their `workflow_env()`), one call at a time per worker, audit hook as the write guard |
| [Fiberpose](https://github.com/vikba/Fiberpose) | 2026-12-05 | GPL-3.0-only | Adopt, or build our own, for SHG fibres? | reject | Trained on 2D electron-microscope nanofibre mats; on our SHG it found noise, not fibres. Run beside `segment.ridges` on 3 planes; a size cutoff for the remaining speckle was dropped, and no softer option cleared it |
| [Fig_Space](https://sites.imagej.net/Fig-Space/) (FigureJ successor, Fiji) | 2026-12-05 | none stated (source ships in the jar) | Figure-assembly ideas for the analysis board | ideas | 2D millimetre layout tool, nothing to measure. Taken: panel letters on the board and its export, matching the Legends. Not taken: free mm layout, multi-page, FigScript macros; Markdown text slot, linked image panels and a notebook slot only if asked |
| [Mycolab](https://mycolab.hypha.run) | 2026-12-05 | MIT app; hosted coordinator | Run and coordinate parked agents from a browser? | reject | Not image analysis: an agent workspace. Done-by-command already = merge on green CI. Measured 9 Nov–3 Dec: 84 conflicts agents fixed alone, 4 needed him, 9 relays; same-batch overlapping PRs built on each other (5 same-topic pairs read), so no area guard or agent messaging |
| [EVAnalyzer](https://github.com/evanalyzer/evanalyzer) | 2026-12-04 | PolyForm NC | Competitor? Rust desktop app, "complete" | ideas | 2D-only plate/slide tool, no speed comparison exists. Taken: a citation on every task, release provenance, this procedure |
| Published bio-agent systems | 2026-12-02 | mixed | How others set up their agents | — | No verdict recorded; only the brief: [`AGENT_APPROACHES_AUDIT_PROMPT.md`](../archive/AGENT_APPROACHES_AUDIT_PROMPT.md) |
| [BIABench](https://github.com/BIABench/BIABench) | 2026-12-01 | BSD-3 | Do agents score higher with Cecelia? | ideas | Too noisy for a leaderboard; used as known-result data: [`QC_CORRECTNESS_PLAN.md`](../todo/QC_CORRECTNESS_PLAN.md), #2649 #2658 #2663 #2667 |
| [superpowers](https://github.com/obra/superpowers) | 2026-11-25 | MIT | Agent-process lessons | reject | Already covered by the recital and skills |
| [Tribus](https://github.com/farkkilab/tribus) + SPACEMAP | 2026-11-24 | MIT / academic | Phenotyping from a marker table | reject | Relative scoring calls too many cells positive; SPACEMAP's RESOLVE parked |
| TACIT | 2026-11-24 | CC BY-NC | Automatic cell typing (PhenoCycler) | reject | Thresholds too permissive. Side finding shipped: per-cell AF correction #2485 #2539 |
| Harmony (harmonypy) | 2026-11-23 | MIT | Batch correction | adopt | Optional batch key in clustering; advised against for the PhenoCycler image split |
| openCyto + FlowJo gate types | 2026-11-23 | AGPL-3 | Gating ideas | ideas | Reimplemented from the paper: rule-storing 1D gate, slice and quadrant gates |
| [Galaxy](https://github.com/galaxyproject/galaxy) | 2026-11-21 | MIT | Platform lessons | ideas | [`GALAXY_LESSONS_PLAN.md`](../todo/GALAXY_LESSONS_PLAN.md), #2436–#2445; multi-user roles and containers rejected |
| SuperPlots (Lord 2020) | 2026-11-21 | paper | Experiment design | ideas | [`EXPERIMENT_DESIGN_PLAN.md`](../todo/EXPERIMENT_DESIGN_PLAN.md), #2414 |
| CytoMAP raster windows | 2026-11-19 | MIT | Region windows | ideas | Parity mode in [`REGION_WINDOWS_PLAN.md`](../todo/REGION_WINDOWS_PLAN.md) |
| napari-zenapi-streaming, smartmicroscopy | 2026-11-19 | BSD-3 / MIT | Advisor at the microscope | reject | ZEN API dropped; settings checked on imported files instead (#2372) |
| [Scope2Screen](https://github.com/labsyspharm/scope2screen) | 2026-11-18 | MIT | Presenting 60-plex images | ideas | Channel lens #2369, lens query #2392 #2394 |
| SPACEc | 2026-11-17 | Stanford NC | Spatial analysis for multiplex | ideas | Patch proximity #2318; spillover compensation tested, no gain; interaction stats rejected (pseudoreplication) |
| CopilotJ | 2026-11-17 | Apache-2.0 | Lessons from a Fiji multi-agent system | ideas | Thumbnail montage #2312 #2352; VLM verdict dropped |
| OpenReadout | 2026-11-17 | Apache-2.0 | Replace the Bio-Formats import? | reject | Credits gap fixed #2309 |
| radiatR | 2026-11-17 | GPL-3 | Circular heading statistics | ideas | Heading mode #2316 (port), celltrackR DOI fixed |
| wiv | 2026-11-17 | custom | Viewer and plot ideas | ideas | Cursor readout and ruler #2311 |
| CoReg | 2026-11-17 | NC (vendored CoTracker) | Motion correction | reject | 2D-only, NC; own drift fix instead #2303; non-rigid warp deferred. **Better when:** drift is non-rigid; its TPS warp beat rigid by 0.5–1.5 px on 5 images |
| VISTA-Z | 2026-11-11 | MIT | Ridge segmentation | reject | Backs `segment.ridges` as it is |
| ADeS | 2026-11-08 | none | Detecting dying / fragmenting cells | reject | In-vitro model, no licence |
| Immunemap | 2026-11-08 | open data | Public intravital demo data | adopt | Import task (`importImages.immunemap`) |
| Nature Protocols paper (validation) | 2026-11-06 | paper | Template for a protocols paper | — | No verdict recorded |
| CONFIRM + multiverse literature | 2026-11-06 | Apache-2.0 | Prior art for the claim recital | ideas | [`RECITAL_PRIOR_ART.md`](../todo/RECITAL_PRIOR_ART.md) |
| Acquisition-QC prior art (MetroloJ_QC, AutoMicTools, MyPiC) | 2026-11-04 | mixed | What exists for acquisition QC | ideas | [`ACQUISITION_ADVISOR_PRIOR_ART.md`](../todo/ACQUISITION_ADVISOR_PRIOR_ART.md) |
| FastTIFF | 2026-11-04 | GPL-3 | Does it expose import weaknesses? | ideas | Partial last OIR timepoint #1948, OME-XML calibration #1952 |
| BEHAV3D-Explorer | 2026-10-31 | Apache-2.0 | Closest intravital tool | ideas | #1858 #1861; behaviour bouts → motility plan |
| [patchworks](https://github.com/imcf/patchworks) | 2026-10-29 | GPL-3 | Tiled segmentation | ideas | Clean-room: [`PATCHWORKS_IDEAS_PLAN.md`](../todo/PATCHWORKS_IDEAS_PLAN.md), #1825 #1831; their seam rule no better |
| Diffusion map vs Leiden | 2026-10-28 | method | Layout for track clusters | adopt | [`DIFFMAP_TRACK_COMPARISON_RESULTS.md`](../archive/DIFFMAP_TRACK_COMPARISON_RESULTS.md) |
| [MicroClaw](https://github.com/Micro-Claw/microclaw) | 2026-10-19 | BSD-3 | Lessons for the Claude integration | ideas | [`MICROCLAW_LESSONS_PLAN.md`](../todo/MICROCLAW_LESSONS_PLAN.md) |
| cltop | 2026-10-10 | MIT | Use for the Claude console? | — | No verdict recorded: [`CLAUDE_CONSOLE_AUDIT_PROMPT.md`](../archive/CLAUDE_CONSOLE_AUDIT_PROMPT.md) |
| drift-analyzer, AgentSync, Revieko, Conclave | 2026-09-26 | MIT / mixed | Prior art for the reviewers | reject | [`DRIFT_DETECTION_PRIOR_ART.md`](DRIFT_DETECTION_PRIOR_ART.md) |
| spaCR | 2026-09-24 | BSD-3 + NC terms | Design patterns | ideas | `pixi run doctor`: [`SPACR_INSPIRED_PLAN.md`](../todo/SPACR_INSPIRED_PLAN.md) |
| Claim checkers (FActScore, SAFE, MiniCheck) | 2026-09-23 | papers | Verifying Kiwi's claims | ideas | One fact per claim, references checked in code; no checker model |
| Set-of-Mark, SCAFFOLD | 2026-09-18 | MIT | Anchoring Claude to image regions | ideas | [`landscape-anchor-prior-art-audit.md`](../archive/landscape-anchor-prior-art-audit.md) |
| STUMPY + dtaidistance (vs BCPA, EMbC) | 2026-09-18 | BSD-3 / Apache-2.0 | Sub-track motif discovery | adopt | [`MOTIF_DISCOVERY_PLAN.md`](../todo/MOTIF_DISCOVERY_PLAN.md), #1019 |
| napari-vizsla | 2026-09-10 | MIT | Track and label correction UX | ideas | [`TRACK_SCHEME_PLAN.md`](../todo/TRACK_SCHEME_PLAN.md), keys #830 |
| PatchWarp, elastix, RAFT | 2026-09-08 | GPL-2 / Apache-2.0 / BSD-3 | Non-rigid registration | reject | Farnebäck won every frame; elastix parked unprototyped: [`FLOW_REGISTER_ROBUSTNESS_PLAN.md`](../todo/FLOW_REGISTER_ROBUSTNESS_PLAN.md) |
| Galene / frame-aligner (Warren 2018) | 2026-09-07 | GPL-2 / none | Robust flow registration | ideas | Frame-correlation metric #848; rest parked (same plan) |
| SUPPORT vs DeepCAD-RT | 2026-09-05 | GPL-3 | Self-supervised denoising | adopt | SUPPORT for photon-limited channels only (`cleanupImages.denoise`) |
| SimpleITK | 2026-09-04 | Apache-2.0 | What else it could do for us | ideas | `sitkRigid` drift estimator; N4 not built: [`simpleitk-opportunities.md`](../audit/simpleitk-opportunities.md) |
| Octree rendering | 2026-08-31 | method | Beat the brick scheduler? | reject | [`octree-rendering-audit.md`](../archive/octree-rendering-audit.md) |
| Kiln | 2026-08-28 | Apache-2.0 | Level of detail in the 3D viewer | ideas | Brick atlas, LOD hysteresis #691–#704 |
| napari vs own WebGPU renderer | 2026-08-24 | BSD-3 | Keep napari? | reject | 3D rendering 6.2× faster in our own viewer; napari bridge dropped #771: [`napari-webgpu-audit.md`](../archive/napari-webgpu-audit.md) |
| LUMoS, NNLS unmixing | 2026-08-06 | paper | Better AF correction | reject | Can't help structurally: [`AF_CORRECTION_AUDIT.md`](../todo/AF_CORRECTION_AUDIT.md) |
| Leiden.jl and other Julia ports | 2026-07-28 | — | Replace scanpy in Julia? | reject | No mature port; Python + h5ad stay: [`python-audit-report.md`](../archive/python-audit-report.md) |
| Cellpose 4 (Cellpose-SAM) vs 3 | 2026-07-25 | BSD-3 | Migrate? | adopt | Lost the first intravital benchmark, adopted on the maintainer's call #610; v3 kept as a macOS option: [`CELLPOSE_V4_PLAN.md`](../todo/CELLPOSE_V4_PLAN.md) |
| Tauri / Electron | ≤ 2026-07 | — | How to ship the app | reject | pixi + juliaup + the browser: [`SHIPPING.md`](../SHIPPING.md) |
| Plotly, Vega-Lite, Observable Plot, regl-scatterplot | 2026-06 | ISC / MIT | Charting library | adopt | Plot for summaries, regl-scatterplot for large scatters: [`PLOTS.md`](../PLOTS.md) |

*—* = looked at, no verdict recorded. Rows before 2026-11 were rebuilt from plans, archived briefs and
notes, since the session logs before then are gone: an audit that left none of those is missing.
Licences are as GitHub or the plan reported them at the time; check again before lifting any code.
Never formally compared, only mentioned: StarDist, ilastik, Trackastra, Ultrack.
