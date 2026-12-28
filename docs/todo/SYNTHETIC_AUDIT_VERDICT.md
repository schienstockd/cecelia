# Synthetic audit — verdict on the synthetic scenarios arc

**Status:** verdict (2026-12-16, revised the same day after §10), read-only audit of [`SYNTHETIC_SCENARIOS_PLAN.md`](SYNTHETIC_SCENARIOS_PLAN.md).
Brief: [`../archive/SYNTHETIC_AUDIT_VERDICT_PROMPT.md`](../archive/SYNTHETIC_AUDIT_VERDICT_PROMPT.md).
Base: `origin/main` b6e267b22.

## 1. Verdict

**BUILD REDUCED** (revised after the coverage audit in §10, the same day; the first pass said DON'T
BUILD from the bug history alone, which only sees intravital, the one technique in daily use):
- **Downstream of labels, every recipe:** fixtures of tables or labels in the CI goldens, through the
  `importLabelsMeasure` path that `pipeline_golden.jl` uses. No generator.
- **The generator survives for segmentation only**, where no table can stand in: photon-limited
  intravital, motion-based (flow) segmentation, membrane-only multiplex, dense true 3D. Each one is a
  preset with a chain and a floor, run weekly like `verify-segmentation-golden.yml`.
- **The per-release audit report becomes the coverage matrix** (§10): recipe × step, each cell
  pointing at its known-answer test, which is also what `maturityRecords.ts`' `testedOn` should cite.
- **Agent and co-driving arms: dropped** (§3, Tier B).

## 2. Confidence

**Medium.** The bug history (§3) only sees what is used daily; the coverage audit (§10) carries the
non-intravital half. The hit rate below was judged from PR bodies and file lists, not from the diffs. I checked
two verdicts (#2812, #2589) against their PRs, and both held. **The fact that would most change the
verdict:** a set of bugs from *simple workflows* that the weekly judge misses, found by users on real
data, which a generic chain on a generated set catches. In the sample only 2 of 45 were user-found,
so that population is too small to measure here.

## 3. Why

- **Bug-history hit rate (investigation 11).** I screened 212 fix PRs (2026-11-25 to 12-15); 61 qualified. In the 45 newest, a
  generic planted-answer chain would have caught **0**. **17 (38 %)** need a purpose-built fixture (5
  of them uncertain) and **28 (62 %)** cannot be caught this way: state/ordering 10/10, Methods and
  provenance text 7/8, legacy stores, GUI dialogs. By class: wrong output 9 of 14 fixture-only, units 4/7,
  bad default 2/2, reader 1/3. Across all 61: 3 yes (#2589 track axis order; #2667 and #2663, both
  already found by the BIABench known-result eval), 28 fixture-only, 30 no. #3001 also needs a fixture:
  a sub-µm band width, checking the labels and `n_reference`.
- **Most of the needed fixtures are tables and metadata, not images.** The repeat offenders:
  - cluster-run identity: 9 fixes, 5 covered by "two segmentations under one suffix";
  - per-axis units: 8 fixes, about half covered by "anisotropic, mixed nm/µm";
  - IMS/OME frame intervals: 5 fixes, all covered by "irregular, rounded or missing timestamps".

  The layered generator (placement, morphology, structures, dynamics and optics; about 2.7 k lines in
  `synth/` plus the scorer) is not needed for any of these. Only #2812 (anisotropic 3D ellipsoids),
  #2725 (debris specks) and #2671 (3D cellpose stitch fallback) need pixels.
- **Tier A already has the right home.** `pipeline_golden.jl` (#1913) runs a planted movie through
  `run_task`: import labels + measure → btrack → track measures → gate → clustPops, with mutation-checked
  assertions (swapped channels, dropped frame, s vs min, X/Y swap). Real cellpose is checked against
  known truth weekly and on dependency changes (`verify-segmentation-golden.yml`). These run per commit
  or per week with no manual effort. A per-release `pixi run audit` would duplicate them in a slower
  form that is not gated.
- **Tier B (investigation 12): the function-correctness half belongs in CI, the reasoning half in
  nothing yet.**
  - An oracle gate or cluster count on planted populations is deterministic. `pipeline_golden.jl`
    already asserts rectangle-gate membership and cluster purity. Add the HMM case (two-state tracks
    on a known schedule; `HARDENING_RESULT_CORRECTNESS.md` §5) and "two runs under one suffix" there.
    ARI and membership F1 are well defined only when the planted populations are separable by design.
  - Whether an agent picks good parameters is exactly what the guide runs measured and parked: n = 1
    behaviour differences, about $24 for 3 runs per arm, plus review time. Drop it.
- **Overnight post-mortem (investigation 1).** Cost was never the problem: $1.3–3.3 a run, about $19 in
  `guide-runs.jsonl`. The runs dead-ended because their yield fell from about 10 platform bugs in the
  first nights (navigation and visibility: #1405, #1426–#1428, #1452–#1460) to "behaviour differences
  n = 1 can't separate from noise" (`GUIDE_RUNS_PLAN.md` → Parked). The remaining limits were algorithm
  work. The same shape is here:
  - P0/P2's only filed defects, #2945–#2948, are all figure/MCP plumbing (closed).
  - P0's result "findings" were already known: the DC bleed is planted, the 3D nuclei gap was measured
    on BIABench (PQ ≤ 0.17), and straightness separating the two motility regimes is a readout note.
  - Chain-only scope removes the unscorable output. It does not remove "no new defects per run".
- **Reviewer value (investigation 3).** A synthetic report alone does not persuade. A sceptical
  reviewer asks for real data with known answers, baselines and independent annotation. That already
  exists in `QC_CORRECTNESS_PLAN.md`: HeLa nuclear PQ 0.66, counting 0.90, BBBC014 0.967, lateral line ≤ 0.17.
  A generator with a DOI adds little next to CI goldens cited from `docs/PROVENANCE.md`, which does not
  mention them yet.
- **Agent-written code (investigation 4).** Testing the function's claim is circular when one agent
  writes the function, the generator and the tolerance: the changelog rule records drift but does not
  prevent it. The independent checks are the real-data known results and goldens whose expected values
  come from a definition (celltrackR, logicle, a planted constant), which CI already holds.
- **Cost (investigation 5).** About 5.7 k lines in 2 days (#2942, #2956, #2959, #2964, #2970), with P3
  uncommitted in `cecelia-synth-p3` and generator 1.1 unstarted. Reaching P4's 4 recipes,
  claim-check sets, the driver, guides-as-written runs and a DOI is roughly 2–3 weeks of maintainer
  console time at this pace (inferred), plus the 7.5 min chain runs. Each CI fixture below is about one
  PR.

## 4. Dead-end risk (for the arc as proposed)

| Risk | P | Mitigation |
|---|---|---|
| The audit driver runs and finds nothing new: generic chains miss state and fixture bugs (0/45) | high | none inside the arc; this is the verdict |
| Generator realism work grows (1.1.0: replicate effects, nucleus packing, AF, distance fields) with no consumer | high | freeze the generator at 1.0 |
| The per-release report goes stale: new tasks, cellpose bumps, timing that depends on hardware | medium | gate it in CI, which means moving it into the goldens |

## 5. Minimal scope that is worth it

One PR per fixture, each in `pipeline_golden.jl` or a Python golden, expected values from the plant:
1. Two segmentations clustered under one suffix, with values that are truly different.
2. Anisotropic 3D voxels with mixed nm/µm axes; known ellipsoids for shape measures (#2812). Use the
   generator here, in a small preset.
3. Irregular, rounded and missing timestamps (IMS/OME interval readers).
4. A design with several movies per replicate (#2854).
5. A 3D tracked movie with motion along x only (#2589); two-state HMM tracks.
6. Debris specks and trace-clipped voxels (#2725, #2936).
7. A sub-µm proximity band width (#3001).

Effort: about 7 PRs, each sized like #1913. The first deliverable is fixture 1, which covers the largest
repeat offender. It becomes citable once `docs/PROVENANCE.md` lists the goldens next to the
QC_CORRECTNESS numbers.

## 6. Kill criteria

- If a fixture does not fail on its bug's pre-fix commit (`git show <fix>^:<file>`), drop it.
- If, after fixtures 1–4, the next 20 qualifying fix PRs include none that the extended goldens would
  have caught, stop adding fixtures.
- The generator gets a change only when a golden needs it. Never for realism alone.

## 7. What to cut from `SYNTHETIC_SCENARIOS_PLAN.md`

Park the plan as superseded by this verdict, and cut:
- P3's 5-seed ceiling;
- P4 (multiplex, few-marker, co-culture, claim-check sets);
- P5's N = 1 runs (the tooling stays merged but is not run);
- P6, P7;
- Decisions 3, 5, 8 and 11–12 (sets, nulls, shared patterns, the arm order, the verdict figures);
- the generator 1.1.0 queue.

Keep Decision 7 (acceptance tests: key vs pixels) for whatever preset a golden uses, and Decision 10
(real-data pairing).

## 8. Alternatives compared

| Route | Evidence strength | Cost | Risk |
|---|---|---|---|
| Arc as proposed (report + driver + DOI) | low–medium: synthetic, not gated, 0/45 generic | high (weeks) | stall, staleness |
| **Fixtures in CI goldens (recommended)** | medium–high: about 17 of the 45 recent bugs, gated per commit | low (about 7 PRs) | fixture list goes stale; re-mine at kill check |
| Real known-result sets + timing only (QC_CORRECTNESS) | high for reviewers, segmentation-heavy | low (exists) | no tracking/clustering truth |
| Behaviour-harness / Immunemap recall-only tracking | medium for motility | low–medium | no ground truth for links |
| Guides-as-written smoke test | low: catches crashes, which are already loud | low | none of the 45 |
| Citing existing benchmarks | low alone | ~0 | reviewers want own numbers |

## 9. Open questions

1. Are the bugs behind "simple workflows keep breaking" the ones in this sample (judge-found, mostly
   state), or ones you hit by hand that never became a fix PR? If the latter, list a few and re-score.
2. P3's chain arm is half-built and uncommitted: finish it as a one-off data point, or drop the branch?
3. Should `docs/PROVENANCE.md` cite the goldens and the QC_CORRECTNESS numbers now, as the reviewer
   evidence?
4. The 62 % that can't be caught this way are mostly state and staleness. Does that work go to
   `HARDENING_RESULT_CORRECTNESS.md` gap 4 (stale outputs) instead?

## 10. Second opinion: what the known-answer tests cover against the recipes

An independent read (no verdict given to it) of `recipes.ts`, the guides, the user docs, the task
registry and every test whose expected values come from a plant or a reference. Spot-checked:
`maturityRecords.ts` has no page at tier `tested` (14 beta, 11 experimental) and every `testedOn`
is intravital, synthetic or a fixture; `NEEDS.toml` has open requests for a multiplex still, a region
run and a 2D movie.

`pipeline_golden.jl` covers one shape: **2D, 2 channels, 8 cells on non-crossing lanes, labels
supplied**. It is strong there (mutation-checked, default CI). Several items in
`HARDENING_RESULT_CORRECTNESS.md` §4–6 are now stale: S1 channel identity and S2 units are fixed,
`app/test/distinct_segmentations.jl` exists, and region Leiden is checked by ARI.

E = end-to-end known answer in CI · H = helper level · R = real known-result set, run once · W = wiring only · — = none · ¹ = the downstream harness (§11), points import onward, no pixels

| Recipe | Segment | Gate | Cluster cells | Track | HMM / track clusters | Spatial / regions | Stats |
|---|---|---|---|---|---|---|---|
| Few-marker tissue (3D still) | H (1-ch discs); multi-model —; R HeLa 2D | E (2 ch) | E (2 ch) | n/a | n/a | H; CONTMESH; contacts, aggregate, interactions, pattern, region edge E¹ | H; claim checks E¹ |
| Multiplex (20–60 ch) | membrane-defined —; R closest | E (2 ch); E¹ (6 ch, 3 nested) | E¹ (20 ch, 4 types) | n/a | n/a | regions E¹ (planted halves) | E¹ (group effect per mouse, mouse-whole null, confounds) |
| Intravital (3D+t) | H weekly; flow — | E | E | **2D E¹ (planted speeds, frames); 3D —** | HMM E¹ (states, switch frames); track clusters E¹ | aggregates E¹ (still) | H; cohort QC E¹ (wrong interval) |
| Live + structures | 2 segmentations — | E | — | as above | — | static mesh H; distance over time E¹ (proximity bands, moving structure); surface distance over time — | — |
| In vitro migration (2D+t) | H | E | — | E (easy) | H / — | n/a | — |

Ranked gaps and the cheapest credible check (letters: a = committed table/labels, b = generated, c = public set):
1. **Multiplex cell typing and regions**: (a) a planted 20-channel table with K populations through
   `clustPops` / `clustRegions`, plus (c) a few-thousand-cell subset of the Schürch 2020 CRC CODEX
   table (doi:10.17632/mpjzbtfgfr, existence checked), ARI against the published labels (agreement, not truth).
2. **Segmentation as users run it** (task path, membrane, dense, 3D): (c) 2–3 BIABench HeLa images and
   the lateral line as weekly task-path floors; (b) for membrane-only multiplex.
3. **Tracking hard cases** (3D, crossings, divisions, gaps, density): (a) planted centroid tracks as
   labels; or (c) Cell Tracking Challenge Fluo-N3DH-SIM+ (BBBC035, existence checked).
   Added 2026-12-20, after reviewing CTC-VIII (ISBI 2027):
   - **Scope.** SIM+ is simulated. It gives division and link truth for this row. It does not close
     the real-image gap in `VALIDATION_RECORD_PLAN.md` (gap 1).
   - **Measures.** Report the score as CTC DET / TRA / LNK, plus branching correctness for divisions
     (<https://celltrackingchallenge.net/evaluation-methodology/>). The CTC evaluation software reads
     CTC-format results (mask TIFFs plus `res_track.txt`). Cecelia has no writer for that format, and
     `TRACK_SCHEME_PLAN.md` decided not to adopt it for editing. So scoring needs either an export
     for evaluation only, or the measures implemented again.
   - **Terms.** BBBC035 is licensed CC BY 3.0 "with permission", but its page also says CTC's dataset
     conditions apply. CTC forbids copying its datasets and needs permission for use outside the
     challenge. Download it per run, don't commit it, and ask the organisers before publishing
     scores. Its ground-truth zip hasn't been checked for lineage. The CTC page says simulated sets
     carry a full lineage.
   - CTC-VIII's own new track scores synthetic segmentation training data. That isn't this plan's
     claim, so nothing else is taken from it.
4. **Behaviour**: (a) planted state schedule and behaviour groups; assert switch times and track-cluster ARI.
5. **Groups × replicates → comparison**: (a) a per-image table with a planted effect and a planted null
   through the board stats path.
6. **"Any Bio-Formats file"**: (c) tiny public CZI / LIF / ND2 with known pixel size and interval (not checked).
7. **Live + structures, distance over time**: (a) CONTMESH extended to a few frames.
8. **Flow / coastal segmentation, denoise**: (b) only a generator gives truth here.

Gaps 1, 4 and 5 (what a methods-paper reviewer leans on) are table fixtures. The generator is needed
only for 2 (membrane), 8, and dense 3D. **Section 5's fixture list is extended by these eight; section 7's
cut list keeps the `intravital_ln_2p` preset and adds a membrane-multiplex preset to the generator's
remaining scope.**

## 11. Plan: downstream harness (phases 1–6 built)

Status: **built**, two task functions left (see Progress at the end of this section). Written after the question "should the golden pipeline be replaced by the
synthetic approach, for behaviour and every workflow downstream of labels?"

**Keep `pipeline_golden.jl`; don't replace it.** It is the end-to-end plumbing check: 8 hand-planted cells,
exact speeds and calibration, and a failure says which stage broke. A randomised generator cannot do that,
because its answers carry tolerances. Make it consistent by method, not by runner: every downstream test
starts from a table whose answer is **planted by construction**, as the golden test's is.

**Entry point: no image pixels needed.** Track import already works on a bare image record: the in-repo
example plugin `ccia-importTracks` (`docs/examples/plugins/`, loaded in app CI) has a "create" mode that
writes and registers a points-only segmentation from a track file, and `app/test/suite/plugins.jl:659`
runs it on an image with only `PhysicalSize*` in its meta and no zarr. Phases 1, 2, 4 and 5 below reuse
that path (or its `write_points_h5ad`): positions and `track_id` are all they need, and the plugin's
µm → pixel conversion is itself under test. Only the clustering phase needs marker columns, which the
points table lacks; there the fixture adds them to that same table through `LabelPropsView.add_obs`
rather than writing a second h5ad writer. Open: where the frame interval is read from on a stub image.

**Three kinds of test, per recipe step:**
1. **Planted effects.** One per recipe's main claim: arrested subpopulation, persistence change, speed
   change, state switch at a known frame, known cluster composition, distance to a structure. The motion
   blocks already exist in `scripts/agent_eval/synth/dynamics.py` (`persistent_walk`, `park`, `confined`,
   `switching_walk`), each with its labels. Optional realism: resample speeds and turning angles from real
   tracks (the idea of celltrackR's `bootstrapTrack`; ~20 lines of our own, no dependency).
2. **Planted nulls, including confound-only nulls.** Two groups split from one condition (each mouse kept
   whole) must give no claim. Groups differing only in global drift, imaging depth, or Z-cropping (a
   re-entering track gets a new `track_id`) must give no movement claim.
3. **Invariance checks.** No answer per combination needed, so they cover the option space cheaply:
   shuffling rows, rotating or translating the field leave results unchanged; rescaling µm/px scales speeds;
   swapping group labels flips the statistic's sign; duplicating an image leaves per-image means unchanged.
   Run across options pairwise (each pair of options at least once), not the full product.

**Rules fixed before any run.** Name the primary metric and test per scenario up front, so trying many
cannot pass by chance. Real-track resampling (e.g. Immunemap tracks, per mouse) is a one-off check of the
statistics' false-positive rate, not CI: reuse terms, mice per condition and runtime rule it out there.

**Taken from the behaviour-harness brief (not in repo):** mouse-whole null splits, a pre-named primary metric,
drift/depth/Z-crop nulls. **Dropped from it:** dependence on real tracks for CI, agent arms, leakage machinery
(already cut in section 7).

**Looked at, not used:** `andi_datasets` (Python, MIT) simulates anomalous diffusion of single molecules
(CTRW, fBm, Lévy walks), the wrong physics for migrating T cells. celltrackR (R) simulates cell migration
(Brownian, Beauchemin, bootstrap) but returns no state labels and cannot plant a switch; idea only.

**Phasing when unparked** (task functions; pages are covered through the data they read, not their
rendering, which stays with the GUI tests):

| Phase | Task functions | Pages |
|---|---|---|
| 1. Track measures | `tracking.track_measures`, `bayesian_track_measures`, plugin `tracking.importCsvTracks` (create) | Track, Behaviour |
| 2. Behaviour | `behaviour.hmm`, `hmm_states`, `hmm_transitions`, `motif_discovery` (planted repeated motif), `clustTracks.cluster` | Behaviour, Cluster tracks |
| 3. 20-channel clustering + gating | `clustPops.cluster`, `clustRegions.cluster`, `gate.manual_gate` on > 2 channels | Cluster cells, Cluster regions, Gate, Phenotype |
| 4. Groups × replicates | claim checks (`claim_checks.jl`), the board comparison path, `qc_cohort.jl` | Phenotype, Analysis board |
| 5. Structure distance over time | `spatialAnalysis.proximityProfile`, `contactsMeshes` | Spatial |
| 6. Cell interactions, aggregates, regions | `spatialAnalysis.cellContacts`, `cellNeighbours`, `neighbourStats`, `spatialPattern` (planted contact pairs, clustered vs random layout), `detectAggregates`, `aggregatesMeshes` (planted aggregate), `regionEdge`, `roiDiscovery`, `clustRegions.lensQuery` | Spatial, Cluster regions |

Out of scope by design: segmentation and its measure tasks (generator presets + segmentation golden),
track correction (`tracking.correct`, `correct_measures`: rewrites stored state, a different kind of
test), and pages that present rather than compute (Animation, Movies, Workbench, Blackboard, Notebooks,
Chains, Tasks, Manage images, Metadata).

Each phase is one PR adding rows to the recipe × step coverage matrix (section 10).

**Progress.** Phases 1–6 built (`app/test/suite/harness_*.jl`, run by `pixi run test-harness`, marked ¹ in §10). What they found:
- the example *Import tracks* plugin's frame-base default overrode the TrackMate template, so every
  TrackMate import started at frame −1 (fixed, phase 2); the same shape for `skipRows` on Imaris is #3053;
- motif discovery cannot find a pattern each track shows once (per-track self-join, #3052, pinned
  `@test_broken`); it also reports classes on a null field;
- a 2-state HMM splits a single-motion field with no QC finding (no test: a design question);
- cluster tracks on a linear scale squashes arrested and confined tracks together; Log separates them,
  and "Only these" now keeps the log to the heavy-tailed measures;
- cells with no neighbour inside the graph radius get an empty composition and still a region; the
  neighbour graph's QC flags the sparse graph (asserted in phase 3).
- phase 4 (groups × replicates) found nothing wrong: per mouse, the board's comparison recovers the planted
  effect and keeps the mouse-whole null; cells as replicates turn that null "significant" and the stats flag
  it; claim checks catch a date or pixel size that splits the groups; cohort QC singles out a wrong interval;
- phase 5 (structure distance) found nothing wrong: proximity bands measure each cell against the structure
  in its own frame, in µm. `contactsMeshes` meshes label masks, so it stays with CONTMESH (no points path);
- phase 6 (interactions) found nothing wrong: centroid contacts pair each T cell with its own DC, the
  aggregate is exactly the planted cells, T–DC is associated beyond chance, an aggregate reads as clustered
  and a uniform population as random, and region-edge distances match a block's sides to 10 µm. A dense
  random background forms a chance five-cell clump that DBSCAN rightly finds, so the plant spaces it.
Not covered yet: `roiDiscovery` and `clustRegions.lensQuery` (rankings with no single planted answer
designed yet); `aggregatesMeshes` and `contactsMeshes` mesh label masks (CONTMESH).
