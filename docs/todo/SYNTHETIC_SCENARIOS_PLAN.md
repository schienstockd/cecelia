# Synthetic scenarios — generated image sets with planted answers, to compare chains, agents and co-driving

**Status:** **parked** (2026-12-14) — P0 done: a prototype 3D + t, 4-channel phantom went through
import → 3 cellpose segmentations → tracking headless and was scored against its answer key. The
prototype scripts are kept locally, not committed: they read stores with bare `zarr` / `tifffile` /
`anndata`, against the reader conventions, and P1 rewrites them. Builds on
[`AGENT_OVERNIGHT_PLAN.md`](AGENT_OVERNIGHT_PLAN.md) (synthetic tier, `fixture.py`, `score.py`, the
human ceiling, `agent-eval-run`), [`AGENT_RUN_REVIEW_PLAN.md`](AGENT_RUN_REVIEW_PLAN.md) (run
records), [`CODRIVE_RECORD_PLAN.md`](CODRIVE_RECORD_PLAN.md) (co-driven sessions) and
[`QC_CORRECTNESS_PLAN.md`](QC_CORRECTNESS_PLAN.md) (real data with known results). Replaces the
remote-crop idea of the archived cold-plunge brief
(`docs/archive/COLD_PLUNGE_ARCHITECTURE_AUDIT_PROMPT.md`, archived by PR #2939)
and drops its time box.

**P2 done (2026-12-15):** the scorer per layer and the per-arm results figure (see P2). P3 next.

**P5 built (2026-12-15):** set briefs, the arm's own key in the vault, the synthetic-tier poster and the
comparison driver (`pixi run scenario-compare`); the N = 1 agent runs wait for P3's ceiling on the preset
(Decision 11), then are the maintainer's to start (see P5).

**Order (2026-12-14):** the chain and autonomous arms come first. Co-driving (P6) does not start
until those two arms run, score and are presented (Decision 11).

## Goal

The same question, asked three ways and scored the same way: **given an image set with a known
answer, how well does Cecelia get there with**

1. **a predefined chain** (no agent; the **ceiling**, i.e. the check that the scenario is solvable),
2. **an autonomous agent run** (the synthetic and app tiers of `AGENT_OVERNIGHT_PLAN.md`), and
3. **a co-driving session** (the maintainer and Claude in the GUI, recorded with `codrive-record`),
   deferred until arms 1 and 2 are sorted out?

Each arm is scored for accuracy against the planted answer and for cost: wall time, dollars and
**the maintainer's minutes**. Console time is the scarce resource
([`ASK_QUEUE_PLAN.md`](ASK_QUEUE_PLAN.md)), so co-driving has to beat an autonomous run by enough
to justify those minutes.

Public data (IDR and the like) was tried as the source and dropped. Formats, ages and access vary
too much, and most studies have no answer key that can be scored. Generated images give an answer
for every layer and an unlimited supply of fresh, unseen sets.

## What exists

- `scripts/agent_eval/fixture.py`: a seeded 2D + t, 1-channel generator. Round cells switch between
  migrating and arrested at known frames. The outputs are an OME-TIFF, `gt.json` and `labels.npz`
  (the ground-truth masks behind the prior-work canary).
- `score.py`: Hungarian centroid matching → detection P/R/F1, link recall/precision, state
  accuracy, plus the prior-work canary.
- `ceiling.jl` and `setup_project.jl`: an isolated dev dir, import, a chain run through
  `run_task`.
- `run_overnight.py` (`agent-eval-run`): a sandboxed `claude -p` on a fixture.
- `run_app.py`: the agent drives the running app through MCP only.
- `run_record.py` / `codrive_record.py`: Blackboard records with a verdict on each step.
- Real data with known answers: BIABench HeLa, counting and BBBC014, the 3D lateral line
  (`scripts/agent_eval/qc_correctness/`), and the real-crop tier (`crop.py`).

## What P0 found (2026-12-14)

The prototype generator (`gen.py`, local) generates 12 t × 4 ch (Hoechst,
CD8, CD11c, Collagen) × 16 z × 256², at 0.5 × 0.5 × 2 µm and 1 min/frame, in about 7 s. The scene:

- 1,100 packed tissue nuclei
- 8 dendritic cells (DCs) with processes
- 14 persistent walkers and 14 cells parked near a DC
- 6 true CD8⁺CD11c⁺ double positives (DPs)
- collagen fibres
- 18% CD8 → CD11c bleed-through
- attenuation with depth (z), an anisotropic PSF, Poisson + read noise

It was run headless into an isolated dev dir: import 58 s, then cellpose on CD8 / CD11c / Hoechst,
then `tracking.bayesian_track_measures`, 7.5 min in total. A local scoring script matched every
Cecelia object to the key by 3D IoU per frame.

| Step | Against the planted answer |
|---|---|
| Import | voxel size, frame interval and channel names all carried through |
| T cells (CD8) | recall 0.86, precision 0.78 (IoU ≥ 0.5, 3D, per frame) |
| DCs (CD11c) | recall 0.85, **precision 0.28**: 285 of 514 objects are T cells picked up through the planted bleed |
| Nuclei (Hoechst) | recall 0.13, mostly partial matches. This is the size of the BIABench 3D gap (PQ ≤ 0.17), but the generator bug below also contributes and the two are not yet separated |
| Tracks | 38 tracks for 34 CD8⁺ cells, purity 0.95, 21/28 movers ≥ 10/12 frames in one track, none lost |
| Motility | walkers 3.02 µm/min (truth 3.00). Parked cells 2.14 (truth 2.05), so **speed alone barely separates them**; straightness splits them (≈ 0.1 vs ≈ 0.9) |
| DP gate on Cecelia's own masks | still separable, but a few walkers reach CD11c 186, inside the DP range (161–238) |

The independent review of the prototype found these generator bugs, which P1 must fix:

- The planted "parked on a DC" contact is not in the key, and parked cells touch a DC in only 87/168
  frames.
- Movers paint over tissue cells: 147/168 walker frames carry a foreign nucleus.
- 7/8 DCs are split into several components because thin processes break on the 2 µm z grid.
- The key's label files carry no voxel size.
- The contact sheet's 2D Cellpose F1 (0.60) is meaningless: every "extra" detection is a real
  nucleus from z ± 1.
- No tracks enter or leave the field, there are no divisions, and there is no drift or bleaching.

## Decisions (2026-12-14)

1. **One generator, in layers, extending `fixture.py`; not a second tool.** The layers are:
   - placement (packed, rings, layers, exclusion zones, islands)
   - morphology (round, dendritic, polarised, epithelial with membranes)
   - structures (fibres, vessels, reticular networks)
   - dynamics (persistent, confined, switching, entering/leaving, contact-dependent arrest)
   - optics (PSF, bleed matrix, depth attenuation, drift, bleaching, noise)

   Each layer writes its own part of the key. A **scenario** is a TOML preset over the layers.
   `fixture.py`'s 2D migration movie becomes one preset.

   **A preset holds ranges, not answers.** The agent arm works in a checkout and can read the
   generator and the presets. So a preset gives a range for every effect size, slope, rate and
   contact rule, and the generator draws the actual values per set. The drawn values and the null
   pattern exist only in the vault (Decision 4). Reading the code tells an agent what *kind* of
   effect may be there, which a user also knows from their experiment, but not whether it is
   there or how large it is.
2. **Coverage comes from what Cecelia claims, not from what is easy to draw.** The README's four
   recipes plus the claim checks (design, groups, replicates) are the rows. Every claimed capability
   gets a scenario with a planted answer, and a capability with no scenario is a listed gap.
   Gemini-drawn references (`~/Downloads/prompts/images/`, local) set the layout of a scene, never
   its pixels or its target look.

   | Recipe | Scenario archetypes | What the key plants |
   |---|---|---|
   | Intravital time-lapse | lymph-node 2P movie (P0's phantom, fixed) | tracks, motility regimes, contacts and their durations, HMM states |
   | In vitro migration | 2D migration (`fixture.py`); co-culture killing (fluorescence; a transmitted-light channel only if open question 3 says so) | tracks, regime switches; T-cell–target contacts, target death/fragmentation frames |
   | Few-marker tissue | skin-like layers (epidermis / dermis, immune cells, collagen); epithelial organoid with membranes | layer masks, distance to boundary (`regionEdge`); membrane-defined cells |
   | Multiplex tissue | tumour islands + stroma + vessels + infiltrate; lymph node follicle / macrophage ring / FRC network | marker populations, regions, infiltration depth, neighbourhoods, distance to vessels |
   | Claim checks (any recipe) | a **set**: groups × replicates × images | a planted group effect of known size, or a planted null |

   Spot / smFISH images have no task in Cecelia. That is a row for
   [`CALL_FOR_DATASETS_PLAN.md`](CALL_FOR_DATASETS_PLAN.md), not for the generator.
3. **A scenario is a set, not one image, and the set is capped.** Design, replicates and claim
   checks only mean something across images. Each scenario generates groups × replicates, with a
   planted effect or a planted null, so a run can be scored on its conclusion and not only on its
   masks. The default set is 2 groups × 3 replicates × 1 image (6 images) at P0's size or smaller.
   A preset that needs more says so, and its chain-arm wall time is measured before any agent arm
   runs on it. Each comparison has a budget, written in the preset: chain wall time, agent dollars
   per run, and the maintainer's minutes per session. Reaching it stops the arm and is recorded,
   not extended.
4. **The answer key lives outside every project and outside every arm's reach**: `state_dir() /
   "scenarios" / <id>` (`python/cecelia/effectiveness/state.py`, beside `codrive/` and `app-runs/`).
   "Outside the project" alone hides nothing, because the `agent-eval-run` sandbox only denies reads
   to the paths in `agent_sandbox.py`'s `SANDBOX_SETTINGS`. So the vault goes on that deny list, and an
   acceptance test shows that a read from inside the sandbox fails. `SANDBOX_SETTINGS` has two lists:
   `sandbox.filesystem.denyRead` for Bash and `permissions.deny` `Read(…)` for the file tools. The
   vault joins both, the same way `_CECELIA_CONFIG` is expanded into both (`agent_sandbox.py`). In a co-driving session Claude has
   full home access, so the session brief names the vault as off-limits, and the transcript is checked
   for any read of it (P6). **The maintainer is blinded too**: the generator prints nothing about
   the null pattern or drawn values, the key is opened only by the scorer after the session's
   verdict is recorded, and someone other than the co-driver generates the set. In practice that is
   the chain-arm script or the agent runner. The project, set and image names an arm sees are
   neutral (no preset name, no scenario id). Results of the paired agent run on the same null
   pattern stay closed until the co-driving verdict is in. Today's runners don't allow that:
   `run_overnight.py` scores at the end of every run, prints the headline and writes it into
   `record.md`, and `run_app.py` posts its record to the source project's Blackboard. Running the arms in a fixed order does not fix this: a co-driving
   verdict posted first is readable by a later app-tier agent, whose observer can open any
   project's Blackboard. Closing the Blackboard is not enough either, because the
   observer is not pinned to one project: it can read another arm's populations, contacts and
   claims. Two rules close both directions:
   - **Every arm runs in its own isolated dev dir**, with its own projects dir and, for the two GUI
     arms, its own app instance on its own port slot. The agent's observer then has no other arm's
     project to list.
   - **Scoring is deferred**: every arm finishes unscored, with nothing posted, and scoring and the
     Blackboard posts run once, after the last arm's verdict. `run_overnight.py` writes an unscored
     record today only for a rate-limited run, so it needs a new switch to skip scoring and the
     headline, plus record wording for "deferred". The posting already runs on its own
     (`run_record.py`).

   Separate dev dirs remove the MCP route between arms but not the filesystem one. The synthetic
   agent has a sandboxed Bash, and co-driving Claude has full home access. So each comparison has
   **one off-limits set**: the vault, plus every other arm's dev dir and run root. The guards:
   - **The OS fence, for both agent arms and for co-driving Claude**: the set goes on both deny
     lists of the run's own sandbox settings. Co-driving Claude runs under the same sandbox,
     because a transcript check cannot catch a broad `grep -r ~` that reads the set without naming
     it.
   - **Per-comparison paths go in the per-run copy**, `run_overnight.sandbox_settings(root)`, never
     in the module constant `SANDBOX_SETTINGS`, which the weekly judge's verify agents share. Only
     the fixed vault path goes in the constant.
   - **`Read(…)` rules go through `permission_path`** (`agent_sandbox.py`): a bare absolute path
     outside `~` never matches, and run roots and dev dirs usually sit in `/tmp`.
   - **Backups**: the co-driving brief names the set as off-limits, and the transcript check (P6)
     catches named reads.

   No paired comparison runs before all of this exists (P5). The app tier (`run_app.py`) reaches
   files only through the observer / autonomous MCP tools, which serve projects. P1 checks that
   none of them can read the vault, and records the result here. **Checked (2026-12-14): one task
   param could read it, and a second could write anywhere.** The read routes resolve under the backend's projects dir: `projectUid` is validated at the
   door (`server.jl`, security audit F7), notebook names go through `_safe_nb_file`, and a task log is
   only `logs/<fun>.log` beside an image's `ccid.json`. `run_scratch` (a Python kernel outside any
   sandbox) and `register_images` (absolute paths) are not offered in `run_app.py`'s mode
   (`scratch_enabled`, `no_gui_enabled`). Task path params are now closed (#2955, #2957): a run Claude
   starts (`via: claude`) is refused any `filePath` / `dirPath` value outside its project or the export
   folder (`agent_path_fence`, `app/src/tasks/task/path_fence.jl`), for `run_task` and every
   `run_chain` node (incremental ones too); before that, `segment.import_labels` could read the key's
   labels and `exportImages.ome_tiff` could write into another arm's run root. Still open:
   `register_images` imports any file on disk (#2958). `run_scratch` is offered in GUI mode,
   so co-driving Claude has it: P6 turns it off or fences it before a session. The key records the generator version, the seed, a
   checksum of each image, and the units of every file. Images are generated and not committed
   (the `test-data/` cap stays). Only the generator, its tests and the presets are committed.
5. **Randomised nulls, so that no arm can learn the generator.** The generator takes **two
   inputs**: a *null pattern* (which planted effects are absent: no true DPs, so every candidate is
   bleed; arrest independent of DCs; no group difference) and a *pixel seed*. The pattern is drawn
   with a set probability per effect (default 0.3) and is shared across arms (Decision 8). The pixel
   seed is fresh per run. The pattern is a vector of named flags, one per effect the preset
   declares, stored in the vault with the set. A multi-image set's group effect is one more flag.
   Presets are fixed, and channel names stay real (anonymising them would test
   guessing, not analysis).
6. **The realism bar is behavioural.** Standard tools must behave on a scenario as they do on real
   data, with the same failure modes. The chain arm checks this: if a good chain cannot score well,
   the scenario is wrong (`AGENT_OVERNIGHT_PLAN.md` Decision 7). Photographic look is not a goal.
   **Against circularity**, a generator change after a chain failure is allowed only for two
   reasons: an acceptance test failed (the key disagrees with the pixels, Decision 7), or there is a
   stated realism reason with real data cited ("real CD11c never bleeds this much", with the
   image). "The chain scores better" is never a reason. Each change records its reason in the
   generator's changelog, so drift toward what the chain likes can be seen.
7. **The generator has acceptance tests that check the key against its own pixels.** Every object
   in the key is one connected component in its label. No object's label contains another object's
   nucleus. Planted contacts touch (≤ 1 voxel) in every frame the key says they do. Track
   coordinates sit within 0.5 µm of the label centroids. These are the P0 review's findings, turned
   into tests.
8. **The three arms share scenarios and null patterns, never images.** A human cannot co-drive
   blind on an image they have already seen, so pixels are fresh per arm. Which effects are present
   or null (Decision 5) is drawn once per comparison and **shared by all three arms**, so an arm
   difference is never a difference in which draw it got. Scores are reported separately for null
   and positive effects. The scorer is the same for all three, and the arms differ only in who
   decides.
9. **Scores are per layer, plus cost.** The layers are segmentation (centroid matching, as
   `score.py` does; mask overlap only where the answer depends on the mask, see P2), tracks (`score.py`),
   population membership, contacts, regions, and the set's conclusion (effect found / null
   respected). Cost is wall time, dollars (agent arms), the maintainer's minutes (co-driving arm),
   and the navigation counts from the run record.
10. **Guard against tuning Cecelia to its own generator.** A Cecelia change motivated only by a
    synthetic result needs a check on real known-result data (QC_CORRECTNESS sets, a real crop)
    before it merges. Synthetic scores are reported next to the real-data ones, never alone.
11. **Cost discipline is inherited** (`AGENT_OVERNIGHT_PLAN.md` Decision 8). The chain arm is free
    and runs first. The autonomous arm runs at N = 1 per brief with spend shown. The maintainer
    starts the agent runs (auto mode blocks assistant-side `claude -p`). Co-driving sessions come
    last in the phase order (after the chain and agent arms have been tried on a preset), are few
    and qualitative: where did the human catch what the agent missed, and was it
    worth the minutes? Presets for co-driving are **not** picked by where the agent failed: at
    N = 1 a failure is partly bad luck on one seed, and choosing on it favours co-driving through
    regression to the mean. Each co-driving session is paired with an agent run on the same null
    pattern. Co-driving starts only once the chain and agent arms have run, been scored and been
    presented (Decision 12), and it uses **fresh comparisons**: new null-pattern draws, each with its
    own chain run and paired agent run (Decision 8), never the ones already presented, so the maintainer can't know which effects are null
    (Decision 4).
12. **Results are shown the way a paper shows them: on the image, drawn by the app.** Numbers alone
    hide where an arm went wrong, and a look-alike drawn outside the app drifts from it. After deferred
    scoring (Decision 4), the scorer writes the key's verdicts into a **copy** of the arm's project as
    cell columns (through `LabelPropsView.add_obs`) and makes them filter populations (`add_filter_pop`).
    Misses have no cell of the arm's to colour, so the key's own labels go into the copy as a
    separate label set with a "missed" population (key cells no arm cell matched).
    Cecelia then draws everything, on an isolated instance (own dev dir and port slot), headless:
    - **the image panels** as figure specs rendered by `render_figure.py` (`figure_look_overlays`,
      `FIGURES_PLAN.md` → Overlays): each segmentation's masks outlined and coloured by verdict population
      (right / partial / wrong, the named failure such as a T cell segmented as a DC through bleed, and
      missed), a z slab drawn as a max projection at one frame; the tracks as ribbons coloured per step by
      a cell column the scorer writes from its own track matching, with verdict
      levels, not key ids: *stays on its key cell*, *switched cell* (the step where a link leaves it,
      so the panel shows the frame), *split* (the key cell's path also sits in another track: link
      recall) and *no key cell* (a false-positive cell); precedence *no key cell* > *switched* > *split*
      > *stays*. The look sets `colourBy` to that column and draws the `cell` ribbons of ONE pop
      covering every tracked cell (a stored filter pop on `track_id > 0`, made next to the verdict pops; the derived `_tracked` never reaches the figure renderer): the segmentation's own tracks ignore the column, and the verdict
      pops would cut each track where its verdict changes. Not the `class` ribbon mode: that calls a
      class by majority, so a switch between two T cells looks clean. P0 drove
      the live viewer in headed Chromium (`docshots/capture.mjs` args, `get_viewer_screenshot`) instead;
      that stays the fallback for anything the renderer can't draw yet, and the gap gets fixed there.
    - **an Analysis board** (`add_analysis_board`, rendered by `scripts/agent_eval/board_render.py`):
      verdict shares per segmentation, and the readouts the brief asks for (track speed, straightness)
      per true class.
    The outline verdicts are a **figure view**, not the score: right / partial / wrong is an IoU split
    (≥ 0.5 right, else partial), while the detection score matches by centroid (Decision 9). Both
    come from the same per-frame matching code, and the figure's legend says which rule it shows.
    Each arm × scenario gets the same layout, arms stacked in rows. The figure never runs during an
    arm's run, and stays local (`~/Downloads/TMP` or the run root); none go into a PR.

## Phases

### P0 — prototype + first headless run — **done** (2026-12-14)
See *What P0 found*. The prototype scripts (generator, contact sheet, run scorer) and the outputs are
local to the maintainer's machine and are inputs to P1, not code to keep.

### P1 — layered generator + intravital preset — **done** (2026-12-14)
Built in `scripts/agent_eval/synth/` (layers `placement` / `morphology` / `structures` / `dynamics` /
`optics`, presets `presets/intravital_ln_2p.toml` and `presets/migration_2d.toml`, key checks
`checks.py`, set writer `generate.py`, changelog `CHANGELOG.md`), run by `pixi run scenario-generate
--preset <name> --out DIR [--pattern-from <set id>]`. The vault is `scenario_vault_dir()`
(`python/cecelia/effectiveness/state.py`). Acceptance tests: `python/cecelia/tests/test_synth_scenarios.py`.
- Every review finding is fixed and has a check that the P0 key fails (a local scratch run on P0's local
  key): 7/8 DCs split, 147 walker frames covering a foreign nucleus, and 31 of 168 parked-cell frames
  out of touch with the nearest DC (each parked cell against its nearest DC, every frame; the check's
  "touching" allows one voxel between the labels, which is why it finds fewer than the review's 81 frames
  without direct contact). The label files now carry the voxel size, and the contact-sheet finding is
  `checks.objects_in_plane`. A set whose key fails a check is not written.
- `fixture.py` writes the same pixels, `gt.json` and `labels.npz` as before, through the layers.
- The default set (2 × 3 × 1, P0's size) takes about 50 s; one image about 8 s.
- **Vault reach from the app tier** (the MCP check above): no observer or autonomous tool in
  `run_app.py`'s config returns a file outside a project. `segment.importLabels`, through `run_task`, reads
  any TIFF or zarr path, so the vault holds JSON and `.npz` only (tested). `run_scratch` reads anything,
  and is registered only in GUI mode and no-GUI chat, never in the eval runner.
- Not in P1: the vault on the sandbox deny lists (the fixed path in `SANDBOX_SETTINGS`) and its
  sandboxed-read test go with the P5 groundwork (`agent_sandbox.py` / `run_overnight.py`), importing
  `scenario_vault_dir()`. `agent-eval-run` refuses a scenario set unless `--defer-scoring`
  (`refuse_scenario_set`). Divisions are not planted. P2 reads the key in `score_scenario.py`, reached
  through `run_overnight.score_outputs`; `score.py`'s own CLI keeps the canary tier's `gt.json`.
- `--pattern-from` refuses a set whose design (groups × replicates × images) differs from the one the
  pattern was drawn for: every arm of a comparison shares it. `score.py`'s CLI refuses a scenario set and
  names `score_scenario.py --run-root`.

Spec:
- Rewrite the prototype generator as the layered generator (Decision 1), with `fixture.py`'s
  movie as a second preset. That preset keeps all of `fixture.py`'s outputs, including
  `labels.npz`, so the canary tier keeps working.
- Fix every review finding, and record contact truth: partner, frames, duration.
- Fix the key schema before P3: the contact record (T-cell id, partner id, first and last frame,
  touching = ≤ 1 voxel between labels), the null-pattern flag vector, the drawn-value table, a
  per-cell `detectable` flag (true signal above the noise after attenuation, computed by the
  generator, never decided by the scorer afterwards), and units on every file.
- P0's numbers are **not** a baseline. They mix Cecelia's behaviour with generator bugs. The first
  baseline is P3's run on a generator that passes the acceptance tests.
- Add drift, bleaching, and tracks that enter and leave.
- Add randomised nulls (Decision 5), and write the key to the vault (Decision 4). ~~Add the vault to
  the sandbox deny list, with a test that a sandboxed read fails.~~ Moved to the P5 groundwork (see the
  done-note above).
- Acceptance tests (Decision 7) in `python/cecelia/tests/`.

### P2 — scorer per layer — **done** (2026-12-15)
Built: the layers in `scripts/agent_eval/score.py`, the run-root reader `score_scenario.py`
(`--run-root ROOT [--declared FILE]` → `scored.json`, deferred; `run_overnight.score_outputs` delegates a
scenario set to it), `pop_members.jl` (declared populations through `pop_df`), and the results figure
`results_figure.py` + `results_figure.jl`. Tests: `python/cecelia/tests/test_synth_scorer.py`.
- What an arm declares is its `RESULT {json}` line, grown with `segmentations` ({value name: marker}),
  `populations` ({valueName, popType, path, markers}), `contacts` (a contact column and its partner
  segmentation) and `conclusions` ({effect, direction, groups, statistic, value, n, nUnit, support}); the
  field list is in `score_scenario.py`'s docstring. A chain arm has no record and passes `--declared`. A
  segmentation with no declared marker is scored against the marker it fits best, marked `markerInferred`.
  P3's chain arm declares every segmentation, so the baseline has no inferred rows.
- Conclusion outcomes: right, right_unsupported (no row of the `support` file under the arm's project or
  run root holds the stated statistic for the stated comparison — its groups, or for a no-group effect
  its `measure`, and the stated measure where the row names one — and agrees with the stated direction:
  read from the row's own medians in its own group order, `none` above p 0.05; a no-group row's
  `direction`, else present / absent from its p), wrong, not_stated (no conclusion, or, since P5, a planted
  group effect's higher / lower that does not name two of the set's groups with one of them treated: it
  compares in no order the arm could know; on a null any higher / lower is wrong);
  summed apart for planted effects and planted nulls. Rows are read in `_stats_result_dict`'s shape
  (`plot_data.jl`), but Cecelia keeps no stats on disk (`stats.jl`: ephemeral), so P3 decides which
  saved output an arm names as `support`. An arm can still write its own supporting file for a guess:
  the score shows a consistent stated number exists, not that Cecelia computed it.
- The canary briefs (`briefs/guided.md`, `vague.md`) ask only for `valueName` / `stateColumn`; a scenario
  set gets the set briefs P5 built (`set_brief.py`), which ask for every field above.
- Membership matches the arm's objects to every key cell, not only the segmentation's marker cells, so a
  T cell in the DC segmentation called double positive is a false positive.
- `agent-eval-run` now runs on a scenario set only with `--defer-scoring` (`refuse_scenario_set`).
- First run (one chain on a 2 × 1 intravital set, CPU cellpose): T cells recall 0.98, precision 0.91–0.94,
  link recall 0.90; DCs recall 1.0, precision 0.37–0.41, and 197/474 and 226/520 DC objects are T cells
  through the bleed (the figure view's named failure). Not a baseline (P3 is).
- The results figure rendered end to end on that set: per segmentation, the missed layer and the tracks,
  drawn by `make_figure!`, plus the board. A mask coloured by populations draws cells outside them in the
  parent's pale grey, so the missed layer carries both levels (`missed`, `found`) as pops.
- Not built: no preset plants regions yet, so `score_regions` is tested on arrays only; `pq_3d` runs only
  with a BIABench checkout (`--biabench`, `$BIABENCH`); the null split (`qc_correctness/null_split.jl`)
  is for the chain arm's own stats and is wired in P3, which has the chain whose stats it reads.

Spec:
- Extend `score.py`, keeping centroid matching as the detection score (`AGENT_OVERNIGHT_PLAN.md`
  P1 chose it on purpose).
- Add mask overlap only for the layers whose answer lives in the mask:
  - intensity, and so population membership: bleed spills into a merged mask that a centroid
    still matches;
  - contacts (pairs × frames);
  - region labels.
- Read label stores through `zarr_utils.open_as_zarr`, and count overlaps with the module-level
  `overlap_counts` (`segmentation_utils.py`), not the private `_compute_iou_matrix`.
- For a 3D PQ that can stand next to the BIABench numbers, reuse the evaluator in
  `qc_correctness/score_ll.py`.
- A set-level verdict that scores **the conclusion the arm stated**: the agent's `RESULT` line, the
  co-driving session's committed verdict, or the chain's stats output. Was the planted effect
  found, and did a planted null stay null? The scorer never recomputes a conclusion from the arm's
  masks.
  - The agent's conclusion comes from the existing `RESULT {json}` line through
    `parse_result_line` (`run_overnight.py`), passed as `declared` into `score_outputs`. Its JSON
    grows conclusion fields (effect, direction, statistic, n and its unit); no second parser.
  - A second score asks whether the conclusion is **supported by the arm's own outputs**: the
    stated direction and statistic must match the arm's own stats table or claim check. A lucky
    guess with no supporting output scores right-but-unsupported, not right.
- Contact, membership and region match rules, fixed with P1's key schema:
  - **contacts**: same T-cell and partner, first and last frame within ± 1;
  - **membership**: a cell matched by centroid whose population agrees with its drawn
    **biological** expression, before bleed. A T cell that only looks CD11c⁺ through bleed is
    wrong if called DP. Bleed and attenuation only decide what is detectable: a cell the key
    marks not `detectable` is left out of the membership score, not counted against the arm;
  - **regions**: Dice per region label.
- `QC_CORRECTNESS_PLAN.md` part B's null split (`qc_correctness/null_split.jl`) is reused only on
  the chain arm, to say what a correct analysis concludes on that set (cells vs images as n,
  `stats.cells_as_replicates`).
- Unit tests in the style of `test_agent_eval.py`: 1.0 on the key, dropping on each injected fault.
- The per-arm results figure (Decision 12): verdict columns, the per-step track column and the missed layer
  from the scorer's own matching code, with the IoU split named as a figure view. A figure `look`
  draws one mask set on its first row, so each arm needs one figure per segmentation, one for the
  missed layer and one for the tracks, plus the board. A small compose step (P0's local `compose.py`
  is the reference, with `mark_verdicts.py`) lays those PNGs out, arms stacked in rows; every pixel
  inside a panel is still the app's.

### P3 — chain arm (the ceiling) for the intravital preset
- One predefined chain per preset (`create_chain`-shaped, runnable through `run_chain` / `run_tasks`).
- Report the scores over 5 pixel seeds, nulls included, with wall time per seed (the measurement
  that Decision 3's budget and open question 2 wait on).
- A preset that cannot reach a good ceiling goes back to P1.

### P4 — the other recipes
In order:
1. multiplex tissue (2D: a routine preset at 1024², 8 channels, and a heavy 2048², 12-channel
   preset run less often)
2. few-marker tissue (layers, membranes)
3. in vitro co-culture killing (fluorescence; transmitted light per open question 3)
4. claim-check sets for each

Each one comes with its acceptance tests, scorer layer and chain ceiling.

### P5 — autonomous arm — **built** (2026-12-15); the N = 1 runs wait for P3's ceiling, then the maintainer
- `agent-eval-run` (synthetic tier) and `run_app.py` (app tier) on the presets, with the vague and
  guided briefs.
- N = 1 each first, spend shown. Each run's record goes on the Blackboard after the last arm's
  verdict (deferred scoring), never at the end of its own run.
- **Built:** deferred scoring (Decision 4). `run_overnight.py --defer-scoring` records
  `scored: false`, `deferred: true`, no headline and no scores, and `record.md` says *scoring
  deferred*. `run_app.py` no longer posts: `guide_run.py` posts each guide run's record through
  `run_record.py` once the run is done. Scoring every arm afterwards calls the existing run-root scorer
  (`score_scenario.score_run_root` → `run_overnight.score_outputs`), not a second scorer.
- **Built:** the fence. The vault (`state.scenario_vault_dir()`) is on both lists of
  `SANDBOX_SETTINGS`; `run_overnight.py --off-limits PATH` (repeat) puts the comparison's other
  arms' dev dirs and run roots into `sandbox_settings(root, off_limits)`, Bash's `denyRead` and
  `Read(…)` through `permission_path`, and refuses a path that holds the run's own root. Tests
  (`test_agent_sandbox.py`, `test_agent_eval.py`) check that a Bash read and a `Read` of the vault,
  a dev dir in `/tmp` and a run root are denied by the generated settings. They read the settings
  the way Claude Code's rules match; no sandboxed agent is spawned.
- **Built:** the arm's own key. `setup.py` writes a fixture it generates (`fixture.py`) with its images
  under `--root` and its `gt.json` / `labels.npz` in the vault (`<vault>/fixture-<id>/`); the manifest's
  `gt` / `labels` paths point there. A scenario set's key was in the vault already (P1). Test: a `Read`
  and a Bash read of the arm's own key are denied by its run's `sandbox_settings(root)`
  (`test_agent_eval.py` → `TestOwnKeyIsOutOfReach`). The same holds for a fixture made outside
  `setup.py`: `fixture.py`'s CLI and `crop.py` (whose reference rows are the score's comparison point)
  write the key to `<vault>/fixture-<id>/` / `<vault>/crop-<id>/` by default (`--key-dir` picks another
  folder, usable for a run only if it is under the vault; `--key-beside` keeps it beside, for inspection
  only), and `setup.py --fixture DIR`
  refuses a manifest whose `gt` / `labels` are not under the vault, the only key location every
  agent's sandbox read-denies. Not yet closed for a crop: its reference rows are a copy of the user's
  tracks, still readable in the source project, which the public `fixture.json`'s `source` names; a crop
  run needs that project passed as `--off-limits` (or `source` kept out of the public manifest).
- **Built:** the briefs. `set_brief.py` renders `briefs/set_vague.md` / `set_guided.md` for either tier:
  one question per effect the preset declares (`briefs/set_questions.toml`), worded the same whether it
  is planted or a null, under a neutral id (`q1`, …), and the `RESULT` line with every field P2 reads
  (`segmentations`, `populations`, `contacts`, `conclusions` with effect / direction / groups / statistic
  / value / n + `nUnit` / `support`; `briefs/set_result.md`). No effect name, preset name or null word
  reaches a brief (tested); the id → effect map stays with the driver, which maps the answers back
  (`map_conclusions`) before scoring. The guided brief adds the steps (segment per channel, track, and a
  step per question that needs one: gate, contacts) and "images as replicates". `agent-eval-run` takes
  it as `--brief-file` (filling the project's name, uid and folder) and refuses a scenario set without
  one; `run_app.py` takes `--brief-file`, `--keep-attributes` (the copy keeps `group` / `replicate`,
  which `app_project.build` used to drop) and `--dev-dir` (the arm's instance's API token, for the MCP
  servers and its own calls).
- **Built:** the comparison driver, `compare.py` (`pixi run scenario-compare`). `setup` gives each arm a
  neutral folder `<dir>/armK` (images, run root, dev dir; an app arm's project imported ahead into
  `armK/setup`), its own set (fresh pixels, the first arm's null pattern), its own port slot (from
  `--first-slot`, never 0) and its brief, and puts the comparison's off-limits set (every other arm's
  folder and the driver's `<dir>/driver`; the vault is in the constant) on each synthetic arm's
  `--off-limits`. It refuses a folder under `~` (the sandbox write-denies home) and never starts an agent:
  it prints the commands. `--dry-run` writes nothing and prints every step. `score` refuses until every
  arm has its record, maps the answers, scores each arm (an app arm through a `run.json` shim over the
  copy it worked in) and writes `driver/scores.json`; `post` refuses until then, and posts each arm to
  its own project through the instance on its slot: `run_record.py` for an app arm, the new
  `synth_record.py` for a synthetic one (`record.md` + its scores; a deferred arm with no `scored.json` is
  refused). Tests: `test_synth_compare.py`.
- **Starting the N = 1 runs (the maintainer), once P3's chain has reached a good ceiling on the preset**
  (Decision 11: the free chain arm runs first, and a preset that fails it goes back to P1, which would
  leave paid agent runs on a preset that no longer exists). Default arms are synthetic × {vague, guided} and app ×
  {vague, guided}, each capped at the preset's `agent_usd` ($10 for `intravital_ln_2p`): **at most $40 for
  the four**. From the repo root:

  ```bash
  pixi run scenario-compare setup --preset intravital_ln_2p --dir /tmp/cmp-1 --dry-run   # read the plan
  pixi run scenario-compare setup --preset intravital_ln_2p --dir /tmp/cmp-1             # sets + imports
  ```

  `setup` prints the rest, with the real paths and uids: one `CECELIA_DEV_DIR=… CECELIA_PORT_SLOT=N pixi
  run prod` per app arm (own terminal), the four agent commands (`pixi run agent-eval-run … --brief-file …
  --defer-scoring --off-limits …` and `pixi run python scripts/agent_eval/run_app.py … --brief-file …
  --keep-attributes --dev-dir … --api-url …`), then, after the last arm, `pixi run scenario-compare score
  --dir /tmp/cmp-1`, an instance per synthetic arm and `pixi run scenario-compare post --dir /tmp/cmp-1`.
  `scenario-compare commands --dir /tmp/cmp-1` prints them again. Fewer arms: `--arm synthetic:vague`
  (repeat); a smaller cap: `--budget-usd`.
- Known gap: an app-tier arm cannot write a `support` file (it has no file tools, and Cecelia keeps no
  stats on disk: P2), so its right conclusions score `right_unsupported` until P3 settles which saved
  output names a statistic. Until then the right / right_unsupported split is compared within a tier
  only (P7), and across tiers the two count as one outcome. An app arm's scores sit in
  `armK/score/scored.json` and `driver/scores.json`; its Blackboard record (`run_record.py`) carries none.
- Co-driving Claude starts under the same per-run sandbox settings (Decision 4).
  Paired comparisons (P6) wait for both.
- MCP file reach (Decision 4), two routes settled so far: task path params fenced for
  agent-started runs — done (#2955); `register_images` reading any file — open (#2958), needed
  before a key holds an image. The P1 check of the remaining observer / autonomous tools stays open.

### P6 — co-driving arm — waits for P3 and P5 to be presented (Decision 11)
- Sessions on fresh pixels, with a fresh null pattern that also gets its own chain run and paired agent run (Decisions 8, 11),
  recorded with `codrive-record`, with the maintainer's minutes logged.
- Before the key is opened, check the session transcript (through `codrive_record.py`'s parser)
  for any read of the comparison's off-limits set (Decision 4). A session that read it is not scored.
- Pick presets up front, not by where the agent failed (Decision 11).

### P7 — comparison
- One table per preset: accuracy per layer × arm, plus cost, beside the stacked per-arm figures
  (Decision 12). First comparison: chain vs autonomous; co-driving joins after P6.
- Until P3 settles what an arm names as `support`, an app-tier arm cannot score `right` (P5's known gap):
  the table compares right / right_unsupported apart only between synthetic-tier arms, and counts them as
  one outcome in any comparison with an app-tier arm, the chain arm's included. `driver/scores.json` keeps the raw counts; the table does the merging.
- The corrections from P6 become checks in code, the same route as `CODRIVE_RECORD_PLAN.md`.

## Open questions

1. **Vault**: `state_dir() / "scenarios"`, under the same root as the agent-run and co-drive
   records. Is that right? (Default: yes.)
2. **Should the chain arm run nightly** as a regression suite, or on demand only? (Default: on demand
   until P3 shows the run time.)
3. **Transmitted light / DIC**: is it a claimed input for in vitro co-culture, or does the killing
   scenario stay fluorescence-only? (Default: fluorescence-only until a user dataset shows DIC.)
4. **Multiplex scale**: how many channels and how large a field should the multiplex preset have to
   behave like IBEX / PhenoCycler data? (Default: a routine 1024² × 8-channel preset, plus a heavy
   2048² × 12-channel one run less often.)
