# Validation record — the maturity registry, published like the agent record

**Status:** **parked** (2026-12-18), not started. Audit done (below). P0 can go at any time. P1 onward
waits for [`RELEASE_0_3_0_PLAN.md`](RELEASE_0_3_0_PLAN.md) G5 (every surface has a maturity record).

## Goal

A public `docs/VALIDATION.md`, linked from the README beside
[`AGENT_RECORD.md`](../ai-assist/AGENT_RECORD.md). For each feature it says **how the result is
checked, by what kind of check, on which image types, and what the last hand-run result was**,
including the failures. The agent record makes the *development* side inspectable. Nothing does the
same for the *science* side.

The data already exists: the feature maturity registry (`frontend/src/lib/guides/maturityRecords.ts`
+ `unguided.ts`, [`FEATURE_MATURITY_PLAN.md`](FEATURE_MATURITY_PLAN.md)). It carries
`evidence {path, test, failsIf}`, `testedOn`, `checkedBy`, `handCheck` and `next`, and
`utils/maturity.test.ts` already fails CI when an evidence test is missing or skipped. This plan
**renders that registry as a public page and fills the gaps in it**. It adds no second registry.

## Why now

- **Outside readers ask this first.** An image.sc thread (petunia, a Rust WSI reader, 2026-12-08/10)
  drew four critiques from community maintainers: too many lines in too little history, promising too
  much, reimplementing what already exists, and code that looks regurgitated. Cecelia would draw the
  same four. The answer to the regurgitation point is evidence of correctness. Today that evidence
  sits in the in-app maturity dialog, in `docs/todo/` plans (excluded from search), in
  `~/.cecelia-effectiveness/` (private), or nowhere.
- **The public text is stale and narrower than the registry.** [`PROVENANCE.md`](../PROVENANCE.md) →
  *Validation record* (last edited 2026-12-10) mentions none of the following:
  - BIABench (`QC_CORRECTNESS_PLAN.md`)
  - the six downstream harness phases (`app/test/suite/harness_*.jl`)
  - `pipeline_golden.jl` and the segmentation golden
  - per-cell AF on PhenoCycler

  Its AF line still says the audit is "in flight".
- **The guided records lag the built tests.** In `maturityRecords.ts`, multiplex appears only in
  `needs:` lines (250, 279, 310). The unguided records do cite PhenoCycler: `af-cells`
  (`unguided.ts:129`, one HuBMAP image) and the slide and section records (`:65`, `:83`). No guided
  record cites any `harness_*.jl`: `cluster-cells` has no evidence at all, although
  `harness_phenotypes.jl` plants 400 cells with 20 markers. `harness_behaviour.jl` (planted fast/arrested switching, no markers) and
  `harness_interactions.jl` (planted DC–T pairs and aggregates on a still, no marker panel) aren't
  cited either. Some `next` items ask for tests that now exist.

## Audit (2026-12-18, origin/main, read only)

Three read-only passes: CI checks, offline runs, and the AI layer plus image-type coverage. The
recipe × stage view is the existing matrix in
[`SYNTHETIC_AUDIT_VERDICT.md`](SYNTHETIC_AUDIT_VERDICT.md) §10. This plan doesn't repeat it, and P1
links it.

### Mechanisms: the vocabulary the page needs

The registry says *that* a test would catch a wrong result (`failsIf`), but not *what the test
compares against*. That second fact is what an outside reader needs:

| Mechanism | Independent of our code? | Examples on main |
|---|---|---|
| **`external`**: known answer from outside | yes | BIABench HeLa PQ/Dice, NPC counting, BBBC014, lateral line 3D (`scripts/agent_eval/qc_correctness/`); acquisition readers vs vendor XML (`test_acquisition_full_records.py`, incl. qptiff cyclic) |
| **`reference`**: reference implementation / R parity | yes | celltrackR (`labelprops.jl`, `tracking.jl`; goldens from `app/test/golden/celltrackr_golden.R`, run by hand), radiatR headings, Logicle vs FlowUtils (`gating.jl`, call recorded inline), paired stats vs R (`stats_paired.jl`, R calls inline) |
| **`analytic`**: derived from the definition | yes | spatial null → exact p (`test_spatial_utils.py`), heading critical R̄ by simulation, steady frame interval |
| **`planted`**: synthetic, answer planted by us | partly | `pipeline_golden.jl`; harness ×6; segmentation golden (20 discs); photon gain fit; synth scenarios |
| **`real-measured`**: a number measured on real data | partly | per-cell AF on PhenoCycler (`DATAMODEL.md` ~258–275, same-dye ρ 0.41→0.09, 8 images); AF audit on 2P; valley-gate floors (`POPULATION.md` ~1033, 8 PhenoCycler images) |
| **`by-eye`**: inspected on real data | no | PROVENANCE: smoothing choice, gating plausibility, renderer agreement |
| **`contract`**: the code agrees with itself | no | `chain_replay.jl`, the `result_review_*` invariants, MCP contract tests |
| **`snapshot`**: the output didn't change | **no** | `test_stratified_null.py` "unchanged default", `test_segmentation_streaming.py` |

### AI layer

- **Deterministic, every PR:**
  - `mcp/tests/`: allow-list, no tool starts work, refusals reach the model, and
    `test_guarantees.py` ties each guidance promise to an assertion
  - `api/test/suite/authorship.jl`: provenance stamps
  - the kiwi ref and turn suites
  - the claim-check planted-fault pairs
- **Agent runs, by hand only:**
  - agent runs 2026-10-04 to 10-09, intravital: 15 in `app-runs/`, 13 free briefs
    (`AGENT_OVERNIGHT_PLAN.md`) and 2 `intravital-timelapse` guide runs; about ten platform bugs
    (`GUIDE_RUNS_PLAN.md`, unsourced per bug)
  - scenario-set arm: 12-14/15, found #2945–#2948
  - **the claim test on mjphFQ PhenoCycler**: 2026-12-08, three rounds; strict pass 0/3, 0/3, 1/3
    (`AGENT_SCRATCH_PLAN.md` ~72–118)

  The nightly agent eval (`cron_night.sh`) was never enabled: on 2026-12-18 there was no timer on
  the dev machine and `agent-runs/` was empty. The recipe runs (#3057) ran on 2026-12-19 (`docs/validation/runs/`); their ROI, viewer
  and canvas tools moved to the co-driving runs (`docs/todo/CODRIVE_RUNS_PLAN.md`).
- Results live in `~/.cecelia-effectiveness/{app-runs,scenarios,claim-test}/` or in plan prose. The
  guide-run Blackboard records went with the deleted project `tSJpBI`.

### Gaps the page must state, not hide

1. No real image runs through segment → measure → track → gate and is compared against independent
   truth, in CI or anywhere else (also `HARDENING_RESULT_CORRECTNESS.md`, draft).
2. Multiplex has no known answer on pixels and no committed real fixture:
   - `af_cells.jl` end to end skips on `multiplex-cells-dyes`
   - `multiplex-structure-still` is still open
   - the CODEX ARI check (§10) isn't built
3. Dense true 3D fails: lateral line PQ ≤ 0.17.
4. The only agent check on result correctness, the claim test, failed its strict rule.
5. BIABench ran once (2026-12-01/02). Results exist only as summary tables in `QC_CORRECTNESS_PLAN.md`,
   with no per-image scores committed. The commit (`dc9cbaf6f`, `QC_CORRECTNESS_PLAN.md`) and the
   run and score scripts (`scripts/agent_eval/qc_correctness/`) are.
6. Some goldens are re-derivable only by hand. `celltrackr_golden.R`, the Logicle call and the R
   paired-stats calls are recorded, but no CI job reruns them against a pinned reference.
7. PROVENANCE is stale: its AF line still says the audit is "in flight", and drift correction says
   "believed output-equivalent" with no artifact behind it.
8. Four agent tools have never been driven by an unattended agent run. `replace_gate`,
   `run_scratch`, `promote_scratch` and `record_roi_movies` are offered only where a person approves
   each call (`user_approves_each_call()`, `mcp/cecelia_mcp/autonomous.py`), and the agent runner
   sets neither mode (`RECIPE_AGENT_RUNS_PLAN.md` Decision 6). The claim test drove the scratch pair
   in sessions a person approved; `replace_gate` and `record_roi_movies` have had no agent run at
   all.

## Decisions (2026-12-18, proposed; locked when the maintainer accepts)

1. **The maturity registry is the one source.** `docs/VALIDATION.md` is generated from
   `maturityRecords.ts` + `unguided.ts`, with a staleness test like `utils/userDocs.test.ts`.
   PROVENANCE's *Validation record* folds into the registry's `handCheck`/`checkedBy` entries, and
   PROVENANCE keeps a one-line pointer. The README links the page next to AGENT_RECORD. Tiers stay
   the maintainer's (FEATURE_MATURITY Decision 6).
2. **`Evidence` gains `mechanism`**, a closed union: `external | reference | analytic | planted |
   contract | snapshot`. `maturity.test.ts` requires it on every evidence entry. **A `contract` or
   `snapshot` entry can't count toward the `tested` tier**, so a green CI doesn't read as
   correctness. Hand attestations keep `CheckedBy`, which gains `mechanism: 'by-eye' |
   'real-measured'`.
3. **Hand-run evaluations leave a committed validation entry.** Each one writes
   `docs/validation/runs/<date>-<name>.md`: commit, command, data (a public dataset ID, or the project
   uid without pixels), numbers and verdict. Runs include BIABench, synthetic scenarios, the claim
   test, AF measurements and the recipe agent runs. `CheckedBy` gains an optional `entry:` path to
   it, and `maturity.test.ts` checks the path exists. "Run record" already names
   `scripts/agent_eval/run_record.py`'s Blackboard entry and the chain run records, so these files
   are *validation entries*. An agent run with an `app-runs/<stamp>` directory (`run.json` +
   `trace.jsonl`) gets its entry from `run_record.py`'s `render` text, not from a second writer. That
   text already carries the brief, the code sha, the model, the cost and the tool-call counts; the
   entry adds the tool checklist (each tool reached, not exercised, or out of scope, from
   `run_app.py` `summarise_trace`) and the findings with their issue numbers. It is a reduced form,
   not the `--dry-run` output: no pictures (they are lab data), and project, set and image
   identifiers only as the open question below allows. The claim test has no such directory and gets a
   hand-written entry. The page renders a tool × run coverage table
   from those entries. The release sweep shows the entry in **its own column**
   (`maturitySweep.ts` prefers a stamped run's `handChecked` over `checkedBy`, `:101-104`, so folding
   the entry into the hand-check column would hide it). No images of lab data go
   in the repo. Overlays of public data (BBBC, HeLa) may.
4. **Failures are published.** The lateral-line fail, the claim test's 1/3 and the chain executor's
   coverage gap appear like any other result. A feature with no check says "not checked".
5. **The AI layer gets a section, not a tier.** The kiwi and claim-check suites are `contract`
   evidence on `assist-with-kiwi`, which already cites kiwi_refs. The MCP tools have no record: the
   only nearby records are `turn-on-ai` (`EXEMPT`, which may carry no evidence) and `headless-chat`.
   P1 adds an unguided `ai-tools` record (experimental) that carries the `mcp/tests/` and
   `authorship.jl` suites as `contract` evidence. Agent runs leave validation entries
   (Decision 3). The page says plainly which parts are plumbing checks and which judge results, in
   layers:
   - **Contract tests on every PR: plumbing.** `mcp/tests/`, `authorship.jl`, the kiwi suites and
     the claim-check planted-fault pairs.
   - **Agent runs by hand: plumbing.** The 2026-10 runs (free briefs and guide runs), the scenario-set arm and the recipe runs
     (`RECIPE_AGENT_RUNS_PLAN.md`) find tool errors, refusals and dead ends; they don't score the
     analysis.
   - **The claim test: the one result check.** It checks whether the numbers an agent reports are
     kept, reproduce and are quoted right (1 of 3 under the strict rule).

   The downstream harness (`app/test/suite/harness_*.jl`, #3051–#3089) is `planted` evidence on the
   analysis steps, in the science tables, not in the AI section: it runs no agent.
6. **This plan records; it doesn't add evaluations.** New checks stay in their own plans and appear
   on the page as `next` items:
   - CODEX ARI and a weekly BIABench floor: §10 gaps
   - a real multiplex fixture: `NEEDS.toml`
   - the recipe runs: #3057

## Phases

- **P0: bring the records up to date (small, one PR, any time).**
  - Add `evidence` for every harness phase against its record:

    | Phase | Test | Records |
    |---|---|---|
    | 1 | `harness_track_measures.jl` | `track-measures` (imports linked tracks; btrack linking, `track-cells`, is not under test) |
    | 2 | `harness_behaviour.jl` | `behaviour-states`, `cluster-tracks` (planted walkers, arrested and confined cells; its `needs` asks for exactly this), `motif-discovery` (the motif step) |
    | 3 | `harness_phenotypes.jl` | `cluster-cells`, `cluster-regions`, `gate-populations` (nested gates select the planted cells) |
    | 4 | `harness_groups.jl` | `build-plots` (group comparison, mouse as replicate), `cohort-qc` (the cohort QC step) |
    | 5 | `harness_structure.jl` | `proximity-profile` (`spatialAnalysis.proximityProfile`) |
    | 6 | `harness_interactions.jl` | `spatial-analysis` (neighbour stats), `cell-contacts`, `aggregates`, `spatial-pattern`, `region-edge` |

    Also `import-images` → the qptiff reader tests. Each task has one owning record (nothing is
    tiered twice, `maturity.test.ts`), so evidence goes to the record that owns the task the step
    runs. P0 checks each target record against the test's asserts before adding it. A phase whose record doesn't fit is listed in the PR, not forced in.
  - The planted detail goes in `evidence.failsIf` (110 characters). `testedOn` gets at most a short
    tag, because of its 70-character cap.
  - Close satisfied `next` items by adding the `test:` ref and setting `done: true` in the same
    edit. `maturity.test.ts` fails when the two disagree, so it keeps them honest after that. Item by item:
    - satisfied: `behaviour-states` "two speed states on a known schedule" (phase 2);
      `cluster-regions` "planted regions" (phase 3)
    - not satisfied, left open:
      - the 2+-frame contact-mesh fixture (phase 6 is a still)
      - `spatial-analysis` "known-answer log-odds" (phase 6 asserts association and counts, not a
        log-odds value)
      - `cluster-cells` "3 planted clusters and two segmentations" (phase 3 is one points table)
  - Update `af-cells` (`unguided.ts:129`) from one HuBMAP image to the 8-image set.
  - Update PROVENANCE's AF line.

  Tier changes stay the maintainer's: P0 proposes them in the PR and doesn't make them.
- **P1: mechanism (after 0.3.0 G5).** Add `mechanism` to `Evidence` and `CheckedBy`, back-fill every
  entry, and add the `maturity.test.ts` rule (Decision 2). The PR lists every `tested` record the
  rule would fail (today only `copy-gating` is `tested`); the maintainer decides each before the
  rule turns on, so the back-fill never has to drop a tier or label evidence above what it is. Fold PROVENANCE's section in.
- **P2: the page.** Write a generator in the style of `userDocs`, built on `owners()` /
  `maturityGroups` (`utils/maturity.ts`), which already gather every record. The page groups the way
  the in-app map does, by picker group (`GROUP_ORDER`). Recipes aren't a grouping axis: one guide
  sits in several recipes, and unguided records belong to none. It leaves out the Coming soon rows,
  which have nothing checked yet (it could glob the task specs as `maturity.test.ts` does if they
  are wanted). Add `docs/VALIDATION.md` and its staleness test, and link it from the README. The page has:
  - one table per picker group: feature · tier · mechanism(s) · tested on · latest entry
  - the Gaps list above, kept by hand
  - a link to the §10 matrix
- **P3: bank the hand runs.** Write validation entries for what already exists, from plan docs and
  `~/.cecelia-effectiveness/`, and link them from `checkedBy.entry`:
  - BIABench
  - synth P0/P2
  - the claim test
  - the 2026-10-04 to 10-09 agent runs (13 free briefs, 2 guide runs): their run directories
    survive in `~/.cecelia-effectiveness/app-runs/` (only the Blackboard entries went with
    `tSJpBI`), so their entries come from `run_record.py` like any other. The three with no
    `codeSha` in `record.json` (the first three on 10-04) are not banked, and the page says so in
    one line, noting that bug lines may cite them. Each entry's errors come from its own `trace.jsonl` (`render()`
    already counts them). The bugs are named once, at bug level, from the judge record on main
    (`docs/ai-assist/judge-runs/2026-10-06.json`: "seen in N runs, latest X") with the fix commit
    beside it, not attributed run by run. The list says it holds the errors the 2026-10-06 judge pass
    filed because they repeated; every other error, before or after that pass (the two 10-09 guide
    runs), shows only in its run's entry
  - the 2026-12-14/15 scenario-set agent arm (#2945–#2948)
  - per-cell AF
  - the AF audit

  Where only a summary survives, the entry says *summary only* and gives no number it can't
  source. Nothing is re-run.
- **P4: keep it current.** The recipe runs (#3057) and later hand runs write their validation entry as the last
  step of their script.

## Kill / scope criteria

- If P1's `mechanism` back-fill can't classify an entry without reading the test's intent from its
  author, mark it `contract`. A wrong `external` is worse than a modest `contract`.
- Don't publish a number without the command and commit that produced it.

## Open for the maintainer

- Whether the public page names the failing results (Decision 4). Recommended: yes. The thread that
  prompted this shows that what readers distrust is a claim with no evidence, not a failure.
- Whether validation entries may name lab project uids (no pixels), or only public dataset IDs.
