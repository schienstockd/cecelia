> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. No
> `docs/todo/DEVBIO_TEST_PLAN.md` was written from it.
>
> **Outcome (as of archiving, 2026-12-20):** not run; parked as out of the narrow track. Epithelial
> devbio is a mature field with its own live stack: Cellpose/EPySeg segmentation, curation in
> EpiCure (napari, Institut Pasteur, Development 2026, doi:10.1242/dev.205701, still maintained), and
> TissueMiner for tissue-scale shear (unmaintained since 2018, built on the archived Tissue
> Analyzer). Cecelia has no surface projection, junction curation or tissue-deformation tensors, and
> porting TissueMiner was rejected. The pieces that could reach devbio data exist but were never
> run together: `segment.importLabels` (it renumbers a movie that keeps one id along a track, so
> track identity is lost), the TrackMate track import plugin, centroid-based neighbour graphs (not
> shared-boundary adjacency) and per-cell measures over time. Premise drift: the TissueMiner seed
> has no stated licence or confirmed raw images, and the Levayer pupal notum seed is the same lab as
> EpiCure, whose Zenodo examples (10.5281/zenodo.20607705) would be the better reference output.

# DEVBIO_TEST_PROMPT

## Purpose

Plan how to test Cecelia on **developmental biology images**, mostly epithelial tissue organisation over time, with several reporter systems. Cecelia has not been tested on this kind of data. The point is to find the gaps, not to show that it works.

Output: `docs/todo/DEVBIO_TEST_PLAN.md`. Plan only. Do not download datasets over about 500 MB, do not run analyses, and do not change app code in this task.

## Framing

- The maintainer runs an open working blog on Bluesky about building Cecelia with agents. It is a diary, not a campaign. A devbio test series would be real events written up as they happen: what was tried, what broke, what was fixed. Nothing is scripted.
- The devbio community is large and has no immediate reason to use Cecelia. The series is useful because it shows where Cecelia does and does not fit, and because their questions are more varied than tracking: tissue organisation, cell shape and neighbours, divisions and rearrangements, reporter levels per cell, and tissue-scale deformation. That variety stresses the framework.
- Never claim "Cecelia works on developmental biology" from a few datasets. Say what was tried.
- **A second worry: the framework may be boxed in** by its main path (segment, gate, track or phenotype), while real image analysis often needs freedom and creativity. Cecelia already has ways out (a custom analysis step, the Julia package from a REPL or notebook, the Workbench, Claude building analyses from existing knobs). The question is whether work done through them stays inside the record and claim checks, which is what makes Cecelia different. Leaving the box is fine. Leaving the record is the cost to avoid.
- **The deeper goal is to generalise the framework.** Cecelia grew up on intravital and PhenoCycler (multiplex tissue) images. If it is only tested on those, its assumptions stay hidden. Devbio data is a deliberately different test: different organisms, markers, questions and scales. Each gap is a chance to find out whether the problem is in the core framework, in a recipe, or out of scope.

## Principles

- **Real events only.** Log what actually happens. Do not stage failures or pick datasets because they will look good.
- **Questions first.** For each dataset, start from the question the authors asked, not from a Cecelia feature.
- **Check against something.** Prefer data with ground truth or with the authors' own segmentation and tracking, so results can be compared.
- **Credit and licence.** Cite the source and the paper. Check each licence before anything derived is published. Do not redistribute the data.
- **Agents' output is checked by a person.** If an agent classifies results or failures, a sample is checked by hand, and counts are marked approximate.
- Plain, terse writing. No hype.

## Seed datasets (verify each before relying on it)

These came from a quick search. Open and read each page. The summaries may be wrong or incomplete.

- Levayer lab, Drosophila epithelia, Zenodo: https://zenodo.org/records/4114074. Live pupal notum with E-cadherin::GFP on all cells and a clonal subpopulation with nuclear mCherry, plus fixed wing discs (E-cadherin with a clone marker, or E-cadherin with phospho-histone H3). About 555 MB, CC BY 4.0. The record does not state the paper's question.
- Zellige example, pupal wing and abdomen, Zenodo: https://zenodo.org/records/6376566. A z-stack with ground-truth height maps and Zellige's height maps, about 160 MB. Tests surface extraction from a 3D epithelial sheet. Licence not checked.
- Tsuboi et al., wing folding, SSBD: https://ssbd.riken.jp/database/dataset/12894. E-cadherin::GFP with mCD8::mCherry, confocal time-lapse in .czi, CC BY, about 20 GB. The paper (Sci Adv 2023) asks how extracellular matrix remodelling orients epithelial sheet folding.
- Wings_data, Cicolini et al., Zenodo: https://zenodo.org/records/7625645. E-cadherin wing movies, segmented and tracked, with DSRF level per cell over time, wild-type and Dumpy mutant, 3.5 GB, CC BY 4.0. The paper asks how signalling refines cell fate choice. Whether raw images are included is unclear.
- TissueMiner datasets (pupal wing movies and processed images): https://github.com/mpicbg-scicomp/tissue_miner#datasets. Question: how vein and inter-vein cells differ in morphogenesis. Raw data availability and licence not checked.
- Cell Tracking Challenge embryo datasets (Fluo-N3DH-CE, Fluo-N3DL-DRO, Fluo-N3DL-TRIF): http://celltrackingchallenge.net. CE has all tracks annotated. DRO and TRIF only have ground-truth tracks for a subset of cells. Licence not checked.
- **Not an input:** the Dryad wing disc time-lapse (https://datadryad.org/dataset/doi:10.5061/dryad.jsxksn06b) has only cell area and elongation tables, no images. It is useful only to compare measurements with the authors'.

## Tool landscape (verify, and extend)

What people appear to use for epithelial data: surface projection (MorphoGraphX, ImSAnE, Zellige), segmentation (Tissue Analyzer, EPySeg, Cellpose), tracking (Tissue Analyzer), quantification (TissueMiner), older or alternative toolkits (EpiTools, SEGGA). Tissue Analyzer outputs are often used as ground truth. Confirm this from sources, and add what is missing (for example, nuclear tracking tools and napari or Fiji plugins).

## Tasks

### 0. Verify and extend the dataset list
- Open every seed page. For each, confirm: raw images present or not, format, size, licence, the authors' question and the paper (with link), and what ground truth or reference analysis comes with it.
- Find 4 to 6 more datasets covering what the seeds miss: other reporter systems (for example cell cycle or signalling reporters), nuclear versus membrane markers, light-sheet and large 3D volumes, non-Drosophila tissues, and any with curated segmentation or tracking.
- Report only what you opened. Mark anything unverified. Say where you found nothing.

### 1. Question-to-framework map
For each candidate dataset, list the questions it can address, citing the paper where the authors state them. Then map each question to Cecelia: which recipes, tasks, populations, spatial or behaviour features would be used, with file paths and recipe names from the repo. Separate what exists from what is a guess. Specifically check these suspected gaps against the code: surface projection of curved 3D sheets, membrane or junction based segmentation, neighbour topology and rearrangement events, per-cell reporter traces over time, tissue-scale deformation, importing external segmentations and tracks (for example Tissue Analyzer output), and large light-sheet volumes. Do not assume they are gaps. Verify.

### 1b. Assumptions audit
Look in the code, recipes, defaults, docs and UI for assumptions that come from the intravital and PhenoCycler origins, and say which would break or mislead on devbio data. Examples to check: immune cell types and marker names baked into defaults or prompts, a nuclei-first view of segmentation, cells as the only analysis object (versus tissue regions, junctions or surfaces), channel naming and panel conventions, population and gating wording, time handling for long developmental movies, and the AI guidance text. List each assumption with a file path, and mark it confirmed or a guess.

### 1c. Extension points audit
List every way a user (or an agent) can do something Cecelia does not do out of the box: custom analysis steps, Python tasks, the Julia API, notebooks, the Workbench and custom plots, importing external results, Claude-built analyses. For each, from the code and docs: how much a user has to write, whether it is documented, whether it is sandboxed, whether the run is recorded (settings, version, inputs, who did it), whether the claim checks and staleness flags still work for its outputs, and whether Claude can create one safely. Mark anything unverified. Then say what would have to be true for a devbio user to do something unusual without leaving the record.

### 2. Choose a first set
Pick 3 or 4 datasets that each stress something different. Give the reason for each, the expected cost (download size, preparation, runtime), and the order. Include one that has ground truth or reference output.

### 3. Test protocol per chosen dataset
- The question to ask, and the steps to try in Cecelia (with and without the AI sidekicks)
- What to compare against (ground truth, authors' segmentation, published figures) and how
- What to record as it happens: time spent, what blocked, what was worked around, which issue or PR it became
- Where the data lives (outside the repo, with sizes) and how to keep large files out of git

### 4. Gap log
Define a short, fixed format for the log, for example: dataset, step, what happened, severity, size of fix, issue or PR link, and whether it is safe to write about. It is filled in during testing, not afterwards.

Add a triage column for where each gap belongs:
- **Core:** the framework itself has to change, in a way that helps other domains too
- **Recipe or preset:** a new or adjusted recipe, default or guide is enough
- **Extension point:** it should be doable with a custom step, a notebook or an agent-built analysis, but it was too hard or was not recorded. Say what was missing.
- **Out of scope:** another tool does this better. Say which, and whether Cecelia should import its output instead.

Do not plan new features for each dataset. The aim is to learn which gaps are general.

Also log every time the tester had to leave the main path (a script, an external tool, a hand-made step), how long it took, and whether the record still captured it.

### 5. Writing it up
Real events become posts when they happen. Say which kinds of event are likely to be worth a post (a clear failure, a surprise, a fix), and keep each post tied to one dataset and one finding. Credit the authors. State what was not tested. Do not script posts in advance.

### 6. Licence, etiquette, safety
- Per-dataset licence notes. Say explicitly where a licence limits publishing derived results (for example no-derivatives clauses).
- Whether to contact the dataset authors before posting about their data
- No private or lab data on screen, and no paths, usernames or session ids in screenshots

### 7. Risks and measures
Risks: scope creep, large data eating time, being read as a claim of coverage, being read as criticism of the original analyses, agents classifying results too confidently. Measures: not follower counts. Note gaps found, how many were core, recipe or out of scope, which assumptions turned out to be wrong, how often the main path was enough, how often a way out existed and stayed recorded, and what devbio people say when they reply.

## Output

- `docs/todo/DEVBIO_TEST_PLAN.md`, under about 250 lines
- Cite links for every dataset and paper claim, and file paths for every repo claim
- Mark each uncertain claim "unverified"
- Start with a short summary and the recommended first set
