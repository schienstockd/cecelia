> **ARCHIVED — not authoritative, do not act on this.** A frozen record of a literature survey run
> 2026-12-21 to 2026-12-24. It describes published practice, not how Cecelia works. Current verdict
> is the CompOmics/textmining row in [`docs/ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*.

# How published papers process intravital and multiplex images, against Cecelia's defaults

**Question (the maintainer's):** how do people process their images within the pitch-line scope
(measure, group, track and compare cells in tissue and time-lapse images), mostly for intravital and
PhenoCycler/multiplex data? A survey of practice, **not** a source of feature requests.

**Answer in one paragraph.** Under the decision rule fixed before the results were read, one item
qualifies: PhenoCycler papers segment nuclei and expand them (36 of 54 that say how, exactly 2/3;
95% CI 53–78%; 30 of 45 since 2024), typically by about 5 µm, where Cecelia's default is a whole-cell
model with 0 µm expansion. Everything else either matches Cecelia's defaults (clustering over gating;
neighbourhood distance median 30 µm = our prune), has no majority (asinh cofactor, kNN vs radius
neighbourhoods, batch correction), is reported too rarely to judge (every intravital tracking
parameter: 4–8 papers each), or holds only for data Cecelia does not read (asinh in IMC).

## Method

**Sample.** Europe PMC, open access with full text, 2019–2026, reviews excluded, three queries
(intravital two-photon tracking; multiplex IMC/CODEX/CyCIF/MIBI with segmentation and phenotyping;
a PhenoCycler/CODEX/Akoya re-query, because the first multiplex query was IMC-heavy). 886 unique
papers; full text and supplements from the PMC open-data S3 bucket (`pmc-oa-opendata`). Each paper
was sorted by platform from term counts in its text: 72 intravital, 144 PhenoCycler/CODEX, 168 IMC,
17 MIBI/CyCIF kept (401). 321 Opal/Vectra papers (low-plex immunofluorescence with vendor
thresholding) and 161 unclear ones were left out.

**Stage 1, no LLM** (`scripts/methods_survey/snippets.py`): per fixed question, a regex pulls up to
3 matching sentences from the methods sections and the supplements (PDF/Word only).

**Stage 2** (`BRIEF_STAGE2.md`): 8 subagents, ~50 papers each, read only the snippets and fill fixed
fields. Every value carries a verbatim quote; `aggregate.py` checked all 1,105 quotes against the
snippet text and none failed. Per-paper values with their quotes:
[`METHODS_PRACTICE_SURVEY_evidence.csv`](METHODS_PRACTICE_SURVEY_evidence.csv).

**Decision rule, written before any stage-2 output was read:** for a parameter, among papers that
state it, if ≥ 2/3 agree on one value (continuous: within ±25% of the median) and that value differs
from Cecelia's default, propose a change or an added option. Fewer than 10 papers stating it: report
only. A proposal is for the maintainer to decide, not a change.

**Validation** (`BRIEF_VALIDATE.md`): 16 random papers (8 intravital, 8 multiplex) re-read whole,
paper and supplements, by fresh agents that never saw the snippet output.

| Snippet pass vs whole paper | Fields |
|---|---|
| Both found a value, same value | 48 |
| Both found a value, different | 3 |
| Whole paper has it, snippets missed it | 39 |
| Snippets have it, whole-paper read did not | 1 |
| Neither | 98 |

So values that are found are right (48 of 51), but the snippet pass misses about 4 in 10 stated
values. Worst: the statistical unit (missed in 12 of 16; it sits in figure legends, which the
methods filter skips) and the intravital frame interval (5 of 8). Every share below is therefore
"among papers where the snippets found it", and the unit rows say nothing.

**Cost.** Pilot (6 full extractions, 21 Dec) ~0.6M subagent tokens; this run 8 snippet agents
~1.13M plus 4 validation agents ~0.36M. The plan's estimate was 0.3–0.5M: each agent's ~45k-token
batch costs ~140k once read and written back.

## Multiplex (323 papers in scope or unclear)

| Field | Stated | Distribution | Cecelia default (`app/src/tasks/`) | Rule |
|---|---|---|---|---|
| Phenotyping | 231 | clustering 156 (68%), gating 37, both 22, supervised 16 | Leiden clustering (gating also offered) | matches |
| Clustering algorithm | 175 | PhenoGraph 62, other 44, Leiden 34, FlowSOM 12 | Leiden res 1 | no majority (IMC: PhenoGraph 58%) |
| Segmentation mode | 111 | nuclear + expansion 73 (66%), whole-cell 30, nuclear only 8 | whole-cell `cpsam_v2`, expansion 0 µm | **PhenoCycler 36/54 = 2/3 → proposal** |
| Expansion (µm, PhenoCycler) | 14 | median 5; 9 of 14 within 3.75–6.25 (64%) | 0 µm | just under 2/3 |
| Segmentation tool | 231 | Mesmer/DeepCell 49, ilastik+CellProfiler 34, CellProfiler 32, StarDist 24, Cellpose 20 | Cellpose | no majority |
| Transform | 85 | asinh 51 (60%), log 20, other 14 | none (options: log, reversed log) | no; **IMC 43/58 = 74%**, but no IMC reader |
| asinh cofactor | 30 | 1 → 15, 5 → 10, 150 → 3 | — | no majority |
| Scaling after transform | 96 | percentile clip 35, z-score 32, both/min-max rest | 0–99.8th percentile | plurality matches |
| Neighbourhood | 152 | kNN 56 (37%), radius 54 (36%), other 30, Delaunay 9 (6%) | Delaunay pruned at 30 µm (kNN, radius offered) | no majority; ours is the rarest |
| Neighbourhood distance | 39 (µm) | median 30 µm, IQR 20–50 | 30 µm | matches |
| Neighbourhood k | 37 | 20 → 14, 10 → 11 | k 6 (kNN option) | no majority |
| Batch correction | 72 | Harmony 32, (fast)MNN ~11, ComBat 7, per-run z-score and others | none | no majority |
| Statistical unit | 72 | patient/sample 40, ROI 15, mixed model 15, cell 2 | cell, with a pseudoreplication warning | not measurable (see validation) |

PhenoCycler alone (139 papers): Mesmer 20, StarDist 19, Cellpose 13; Leiden is the top named
clustering algorithm (25); a transform is stated in only 24, with no majority.

## Intravital (54 papers in scope or unclear; 18 excluded: in vitro tracking, vessels, still cells)

| Field | Stated | Distribution | Cecelia default | Rule |
|---|---|---|---|---|
| Tool | 48 | Imaris 34 (71%), manual 5, TrackMate 4 | btrack | not a parameter |
| Frame interval | 36 | median 45 s, IQR 27 s–9 min; 30 s most common (8) | from metadata | — |
| Max linking distance | 8 | 20 µm in 4, then 4.6, 6, 30 µm | 80 µm/min × frame interval (40 µm at 30 s) | report only (< 10) |
| Gap | 4 | 3 frames in 2 | 1 min | report only |
| Minimum track | 8 | 5 frames 3, 5 min 2, 4/10/60 frames | 1 min | report only |
| Arrest | 3 | < 2–4 µm/min | dwell in a gated population (decided) | report only |
| Contact rule | 3 | pixel adjacency, object overlap, 16 µm for ≥ 150 s | 10 µm, per frame | report only |
| Drift correction | 26 | Imaris in 7, then Fiji/ImageJ plugins, NIS-Elements, Icy, custom scripts | phase cross-correlation | — |

Intravital papers rarely report tracking parameters: 29 of the 72 hits were out of scope or
unclear, and of the rest fewer than 1 in 6 give a linking distance.

## What this gives the maintainer

1. **Proposal (from the rule):** PhenoCycler practice is nuclear segmentation expanded by ~5 µm.
   Cecelia already has the parts (`labelExpansion` and nucleus matching in `segment/cellpose.json`);
   the choice is whether a PhenoCycler default or preset should use them. It is at the threshold
   exactly, and it is practice, not accuracy: a whole-cell model given a membrane channel may do
   better, which this survey cannot say.
2. **Not proposed, worth knowing:**
   - asinh is the IMC norm (74%) with cofactor split 1 vs 5; relevant only if IMC import arrives.
     The clustering transform has no asinh option today (gating has `AsinhTransform`).
   - Delaunay is the least used neighbourhood (6%), but the distance matches ours and kNN/radius are
     offered.
   - Our speed-based search radius gives 40 µm at 30 s frames; of the papers that state a linking
     distance with 30 s frames, two use 20 µm, one 30 µm and one 6 µm (8 papers state one at all).
     Report only.
3. **What the pilot showed and this run confirmed:** linked code holds parameters the paper does not
   (two unreported tracking thresholds in one pilot paper; spillover compensation only in code in
   another). A survey of the text undercounts what was done.

## Limitations

- Snippets miss ~40% of stated values (validation above); shares are among found values.
- Papers that report a parameter are a biased subset of those that set one.
- Platform sorting is by term counts; some papers mix imaging with scRNA-seq or CyTOF, and some of
  that leaked into the transform "other" bucket (SCTransform, CLR) despite the briefs.
- Supplementary spreadsheets and linked code were not read in this run (the pilot read code for 4).
- The run used an earlier `fetch_supp.py` that skipped a supplement whose download failed without
  saying so; the committed one keeps the paper for a retry. A few supplements may be missing.
- Open-access, Europe PMC-indexed papers only.

## Background

Started from the [CompOmics/textmining](https://github.com/CompOmics/textmining) repository (HAMLET,
proteomics metadata extraction). Its cumulative ablation (S0–S5, three models, three runs) showed the
gain came from splitting the task and from per-field rules (F1 ~0.3–0.65 → ~0.8), while schema
validation with retry and a self-critique round added nothing measurable. So this survey used fixed
fields, verbatim quotes checked by code, and no critique loop. A 6-paper pilot (4 eligible) and an
independent fresh-agent verdict (MODIFY: drop full per-paper extraction for this targeted pass)
preceded the run. The reporting side (Schmied et al. 2024, *Nat Methods*, 10.1038/s41592-023-01987-9;
Marqués et al. 2020, *eLife*, 10.7554/eLife.55133) is already known and was not re-measured.

## Rerun

From an empty work directory, with the files in `scripts/methods_survey/`: save the three Europe PMC
searches as `corpus/search_{iv,mx,pc}.json` (queries in this doc's *Sample*), then
`fetch_xml.py corpus` → `totext.py corpus/PMC*` → `classify.py` → `fetch_supp.py` → `totext.py` again
→ `snippets.py`, split `snippets/` into batches, run `BRIEF_STAGE2.md` per batch and
`BRIEF_VALIDATE.md` on a random sample, then `aggregate.py`. All scripts are stdlib Python 3
(`python3 -I`), run from the work directory.
