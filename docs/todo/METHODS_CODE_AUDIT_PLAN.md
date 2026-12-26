# Methods ↔ code audit: does the text describing a step match the code that runs it?

**Status:** built (P0–P3, 2026-12-26). Every step P2 lists has an audit entry
([list](../validation/runs/README.md)), and the recital and the release sweep name an audit whose code has
changed. Not audited: *What is left*. The results are under *P2 results*, what each phase taught under *Lessons*.

## Goal

For each analysis step, check that **what Cecelia says the step does** matches **what its code
does**. This means the `methodsText` sentence a user pastes into a paper, the task spec's `purpose`
and parameter labels, and its citations. A step's `docs/<AREA>.md` prose is out of scope: it isn't
in the user's paper, and hashing free prose sections would be noisy. The audit checks
agreement only. Whether the step is scientifically right is a separate question for the known-answer
checks in [`VALIDATION_RECORD_PLAN.md`](VALIDATION_RECORD_PLAN.md) and
[`SYNTHETIC_SCENARIOS_PLAN.md`](SYNTHETIC_SCENARIOS_PLAN.md).

The idea comes from Erick Matsen's *bipartite* (matsen.fredhutch.org, 2026-06-06). Its
`/bip-ms-audit` skill reads a paper and the code side by side and flags drift in formulas,
algorithms, dimensions and complexity claims. He reports that it found bugs in human-written code.
Pachter lab's `span` is a more formal take on the same idea; it hasn't been read for this plan.
Cecelia's version of "the paper" is the text it generates for the user's paper.

## Why

- **A Methods section is a claim a user signs.** `methods_report.jl` assembles it deterministically
  from `methodsText` templates, so nothing in it is invented. Nothing checks, though, that a template
  still describes the code. A template edit and a code edit are separate changes. The existing test
  (`app/test/suite/methods_report.jl` → *every built-in methodsText names real params*) checks that the slots are
  real params. It doesn't check what the sentence says.
- **Most steps have no stated method.** Before P0, 23 of the 69 task specs carried `methodsText`. The rest
  appear in a report as a plain sentence built from changed parameters. `afCorrect` is one of those:
  its report line names the parameters and none of the behaviour the AF audit found. That behaviour
  includes zeroing voxels, eating the dim rim of cells, depending on detector gain, and choosing a
  bleedthrough estimator by experiment type
  ([`AF_CORRECTION_AUDIT.md`](AF_CORRECTION_AUDIT.md)).
- **What CI covers.** CI catches code that changes its output (snapshot tests). It doesn't catch
  code that does the same thing every time but something different from what the text says.

## The three checks

| | Check | How | Runs |
|---|---|---|---|
| **C1** | **Stated → code.** Every claim in the text has the code that implements it | agent reads text and code | when either side changes |
| **C2** | **Code → unstated.** Behaviour the text doesn't mention: clipping, zeroing, thresholds, fallbacks, edge-case branches, order of operations | agent reads code | when the code changes |
| **C3** | **Claimed properties, measured.** A sentence that implies behaviour gets a small numeric test, tried at the smallest input and lowest setting the form allows | a test in the suite | every CI run, once written |

What C1 compares:
- **Formula:** subtraction or division; multiplicative or additive weighting.
- **Order of operations:** for example, smoothing before or after weighting. The AF audit found that
  this order alone flips the result.
- **Defaults and units:** σ in µm or in voxels; a percentile taken per image or per channel; the
  units in a parameter label against the units the code uses.
- **Scope:** which channels, which populations, per timepoint or whole stack, 2D or 3D.
- **Citations:** the cited method is the one the code implements, and its variant matches. For
  example, `afCorrect` cites triangle and Otsu for background detection.

Each C2 finding resolves one of two ways: **state it** (edit the text, or record where it is stated:
see below) or **remove it** (an issue
against the code. A C3 test fails when the code stops doing what the text says. C3 tests go into the
step's maturity record as `evidence` rows. When VALIDATION_RECORD P1 lands, they also get
`mechanism: analytic | planted` (that plan's Decision 2; `mechanism` is a field on `Evidence`, not on
the test).

## Output

One **validation entry** per audit, `docs/validation/runs/<date>-methods-audit-<task>.md`. This is
the home VALIDATION_RECORD Decision 3 defines (`docs/validation/runs/README.md`), not a second
directory. Of that shape it keeps the commit and the verdict. It has no command, data or numbers:
an audit reads code and runs nothing. A C3 test it adds is cited by name instead. It adds two parts:
- the **inputs** it read, each hashed (Decision 1): every function, by `file:function`, **callees
  included**, and the task spec's `methodsText`, `purpose`, `citations`, param labels and defaults;
- a table of claim → code location (`file:line`) → **match / drift / unstated / stated elsewhere**
  → action taken (text edited, issue #, C3 test name, or the `docs/<AREA>.md` section or QC text that
  states it). A behaviour Decision 7 keeps out of `methodsText` is recorded as **stated elsewhere**
  with that pointer. A re-run re-reads the pointer's target and carries the row forward only if the
  target still states the behaviour. Otherwise the row goes back to unstated. The pointer isn't
  hashed (see Goal); the re-read replaces the hash.

Drift becomes an issue, or a fix in the same PR when it changes no output (Decision 6). Unstated behaviour becomes a text
edit or a stated-elsewhere pointer (Decision 7). A missing `methodsText` is written in the audit PR, from the code.

## Decisions (2026-12-20, locked: the maintainer approved running the plan autonomously)

1. **Triggered by change, not run on everything.** An audit goes stale when one of its hashed
   inputs changes: a function it read, or a spec field. It does not go stale on any edit to a file it
   read. The AF helpers sit in `correction_utils.py` (2878 lines, mostly drift and stack-alignment
   code, edited 10 times since 2026-09), so file hashes would mark the AF audit stale on every drift
   edit. Callees are listed because the formula often lives in one: `af_correct_frame` hands the
   subtraction to `_af_subtract`. Spec fields are listed because the text and the defaults live
   there, not in code.
   - **The script reuses the function spans `scripts/mutate_changed.py` already computes**
     (`py_spans`, which `py_funcs` now wraps, for Python; `jl_owners` for Julia). It doesn't add a third parser.
   - It **reports and doesn't fail** CI, because failing on every edit to an audited step would teach
     people to ignore it.
   - **The release sweep prints the stale audits as a section after its table** (P3). It doesn't
     use a per-record column. VALIDATION_RECORD Decision 3's entry column is fed only
     through `checkedBy.entry`, and an audit isn't a `checkedBy` (Decision 4). It is not the
     hand-check `STALE_AFTER` rule either: a hash change and a release count are different signals.
2. **The agent part runs in sessions, not in CI.** CI has no Anthropic API access. C1 and C2 are
   re-run by the session that changed the step, as part of that PR, when the stale script names it.
   The nightly judge may pick up leftover stale audits. C3 tests run in CI like any other test.
3. **Backfill by risk, not the whole list.** Audit first the steps that produce numbers users
   publish (P2 order). Bookkeeping steps (crop, bin, project, import) are audited only when they
   change, or never.
4. **Not a `checkedBy`.** `checkedBy` is one hand attestation per record (`by-eye` /
   `real-measured` under VALIDATION_RECORD), and an agent audit is neither. Linking an audit there
   would also overwrite the maintainer's own check. The entry stands alone under `docs/validation/runs/`
   and is found by task name, which is how the stale script finds it. That is the only link until
   VALIDATION_RECORD P2 builds the page; that phase decides whether the page shows audits.
5. **An agent's drift call is a hypothesis.** A C1 or C2 drift finding is confirmed by a C3 test or by
   pointing at the line, before it becomes an issue. "The text says X, the code at `file:line` does Y"
   is the minimum. **The entry records every hypothesis**, the ones dropped on checking and the audit's
   own claims a reviewer later overturned included (its *Hypotheses* table): that table, not the
   surviving rows, is what the reliability kill criterion counts.

6. **Drift that changes results is an issue, not an audit-PR fix.** When the code, not the text, is
   wrong and fixing it would change a number a user may already have published, the audit PR files
   it (`pixi run agent-found`) and states the current behaviour in the text. Text edits, new tests and
   fixes that change no output land in the audit PR.
7. **A limitation goes into `methodsText` only when it changes how a reader interprets the result**
   (for example, voxels zeroed at cell rims). Anything else goes into the step's `docs/<AREA>.md` or
   QC text. Decided 2026-12-20, on the maintainer's go-ahead to run the plan autonomously.
8. **A task with no `methodsText` stays allowed.** No ratchet test. Kept after P2.

## Phases

- **P0: pilot on `afCorrect` (one PR).** It has no `methodsText`, a measured audit to check against,
  and known unstated behaviour, so the answer is partly known in advance.
  - C2 first: write `methodsText` from the code that decides behaviour. That's
    `af_correct/{run,translate,qc}.jl` (`af_correct.jl` itself is a 21-line stub), `af_correct_run.py`,
    and the helpers in `correction_utils.py` (`af_bleedthrough_alphas`, `af_correct_frame`) and
    `coloc_utils.py`. `translate.jl` matters: a channel listed both as competitor and as AF reference
    is kept as reference. (This plan first said channel names that no longer exist are dropped without
    notice, after a docstring. P0 found the form prunes them before a run, with an advisory, or refuses the run when
    that would empty a picker (a corrected channel the image lacks), and a backend caller that sends one gets the run stopped by name, `channel_index`.) Include
    what the audit found, the zeroing and the `exclusive` estimator choice among them.
  - C1: check the `purpose` ("Remove autofluorescence and bleedthrough shared across channels"), the
    parameter labels and both citations against the code.
  - C3: **map each claim in the new text to an existing test first.** Several exist in
    `python/cecelia/tests/test_correction_utils.py`: α recovered on an injected leak, the exclusive
    estimator recovering the whole leak, a co-positive voxel kept, and co-labelling inflating the total
    slope. Two of these are already `af-correct` evidence. Write a new test only for a claim with none.
    Gain dependence (measured 2026-08-06) has none: re-measure it on current code before deciding
    whether the text states it or a fix removes it.
  - Write the audit entry and the function-hash stale script.
- **P1: second pilot, on a step whose `methodsText` makes checkable claims.** Recommended:
  `cleanupImages/drift_correct`. Its text states the method for each estimator (phase
  cross-correlation between frames up to N apart or between consecutive frames, or SimpleITK rigid
  registration with a rotation cap) and a smoothing σ. All of these can be checked against code, and
  the default for each can drift. This is the real test of C1, which P0 can't be: P0's drift is known
  in advance. (`measure_labels` was the first choice and is rejected: its text names no units,
  formula, scope or citation, so C1 has nothing to contradict.)
- **P2: backfill by risk.** In order:
  1. measures and tracks: `track_measures` / `bayesian_track_measures`, then the motility metrics;
  2. `smooth`, `denoise`;
  3. clustering: `clustPops`, `clustTracks`, `clustRegions`;
  4. spatial: `cellNeighbours`, `regionEdge`, then contacts and proximity;
  5. behaviour: HMM, motifs.

  One step per PR. Each one adds a `methodsText` where it's missing.
  Steps sharing one engine or one method went in one PR, with an entry per task (HMM, `clustTracks` with
  `clustRegions`, contacts with proximity). The per-step and per-track motility metrics are `track_measures`' own output, so they have no entry of their own.
- **P3: trigger.** `scripts/maturity_sweep.mjs` runs the stale script through `execFileSync`, the way
  it already runs `git tag` and `gh issue list`, and prints a *Stale methods audits* section after its
  table. Like `gh`, it falls back to printing nothing when the script can't run. That keeps one release
  command. Add a mechanical recital check
  beside the changelog check (`python/cecelia/effectiveness/changelog_check.py`): a staged diff that
  changes a function an audit lists prints "audit stale: <task>, re-run C1/C2". The check is advisory,
  like the licence check.

## Lessons from P0 (2026-12-21)

- **Docstrings drift too, and the plan inherited one.** Two of the three text drifts P0 found were in
  comments or docstrings, not in the Methods text: a stale-name claim this plan had copied from
  `translate.jl`, and an `envelope_slope` docstring telling callers to gate on R² when neither of its
  two callers does. C2 reads the code a docstring describes, not the docstring.
- **The text states numbers that live in constants.** The AF text names the 0.005 floor, 6–8 robust
  SD and the smoothing σ, all module constants. `mutate_changed.py`'s Python spans covered functions
  only, so `py_spans` now covers top-level assignments too, and an audit lists every constant its text
  states as an input.
- **Julia spans run to the next definition.** `jl_owners` gives a definition every line up to the next
  column-0 definition, so a docstring above the NEXT function counts as this one's, and a
  `Base.@kwdef struct` belongs to whatever precedes it (list that owner). Accepted noise; the script
  drops blank and comment-only lines, so a whole-line comment edit never makes an audit stale; a
  trailing comment or a docstring edit does (false stale, safe — the reader re-checks and re-hashes).
- **"Stated elsewhere" needs an area doc, and cleanup had none.** P0 opened `docs/CLEANUP.md` (one
  section per audited step); P1 adds `drift_correct` there.
- **The renderer had its own drift.** A template naming no param of a repeatable group still got "the
  run had N entries … the first is stated" appended; fixed in `methods_text.jl`, pinned in
  `methods_report.jl`. A step with per-entry structure (AF's channel roles) states the method, and the
  parameter table carries the entries.
- **The audit's own claims need the second reader.** Of 9 hypotheses P0 recorded, 5 held as drift,
  1 was dropped on checking (the "different cell types" flag, by design), and 3 were the audit's own
  wrong claims, overturned by the commit's reviewers: "a stale channel name is never skipped" (the form
  prunes it), a "match" on float images that was drift (no background is subtracted, #3221), and
  "sampled on a regular grid" for a fit that samples only the start of a 1–2× frame (#3246).
  Decision 5 now makes the entry record all of them, because a self-confirmed table can't fail the
  reliability criterion. By that criterion's two rates (below) P0 stands at 1 of 6 drift calls dropped
  and 3 of about 30 verdicts overturned. A spec-only audit PR does get a result review
  (`RESULT_REVIEW.md`'s result paths include `app/src/tasks/*`); whether that reviewer checks a Methods
  sentence against the code is what P1 watches.

## Lessons from P1 (2026-12-22)

- **A function's name isn't its method.** The text said "phase cross-correlation" after skimage's
  `phase_cross_correlation`, which runs plain cross-correlation unless told to normalise, and the task's
  default doesn't. The same goes for a parameter's name: `driftSmoothSigma` sets a Savitzky–Golay window.
  C1 checks the arguments of a library call, not the call's name.
- **Read the parameter tips as claims, and try the value they recommend.** The Methods sentence had four drifts
  and the tips five. Both defects filed (#3249, #3250) came from testing a tip ("keeps real drift", "for
  breathing shear") at the task's defaults. The unit tests miss them because they switch the
  smoothing or the solver's prior off, or use 8 frames, too few for #3250 to show.
- **A template needs to know when a number means "off".** `showIf` had no numeric comparison, so the text
  claimed a smoothing of σ = 0. It now has `above` (`docs/MODULES.md` → `showIf`).
- **Mapping a claim to an existing test means checking that the test can fail.** The one for Z-plane
  coupling passed with the coupling switched off.
- **An issue's explanation needs the same check as its finding.** The audit's first reason for why the
  tests miss #3250 (few frames) was a guess and only part of it: most of them switch the prior off.
- **The result reviewer does check a Methods sentence against the code** (P0's open question). It ran the
  code at the edges a form allows (4 frames, σ = 0.5, 2 planes) and found the new sentence untrue there.
  Both overturned verdicts are about text this audit wrote, not text it read, so C3 now says to try a
  new sentence at the smallest input and the lowest setting before review.
- **Neither rate counts what the audit misses.** The fanout review found one drift this audit had read past:
  comments saying the smoothing is "nearly transparent" to real motion, on a constant it lists as an input.

### P1 against the criteria

| Rate | P1 | P0 | Pooled | Limit |
|---|---|---|---|---|
| Drift calls that didn't hold up | 2 of 15 | 1 of 6 | 3 of 21 | about half |
| Verdicts a reviewer overturned | 2 of 40 (both in the new sentence) | 3 of about 30 | 5 of about 70 | about one in five |

The reading is reliable enough to judge P1. P1 found nine drifts in the spec, four of them in the sentence
a user pastes into a paper, seven unstated behaviours a reader needs, and two filed defects. That isn't
"no drift and nothing unstated", and it isn't one minor finding either.

## Lessons from P2 (2026-12-26)

- **Try a new sentence where it is most likely to be false.** Most overturned verdicts are about text the
  audit wrote. A number measured on one planted case (a steady cell, a dense layout) was written as general
  and was untrue for a random walk, a sparse layout or a thin stack. Vary motion, density, depth and the
  settings, on both sides of every `showIf`, before a number goes into a tip or a sentence.
- **A slot holds what the user picked, not what ran.** It already carries the label's unit, and the report
  adds some minimums itself (`_mr_frame_bounds`), so a sentence that repeats them says it twice.
- **"X is not counted" needs an awkward input.** Sparse cells, a canvas padded by drift correction, both
  populations the same, one population empty in one image, a cell without neighbours.
- **QC advice is a claim.** Several notes advised a fix that can't work for the method that raised them.
- **Correct every copy.** Reviewers kept finding a corrected claim still standing in a guide, a poster, a
  form note, a docstring or the MCP README. Grep for it, and for the DOI when a citation changes.
- **Look at what a re-run leaves behind.** Reused names, emptied targets and callers that re-run a step at
  its defaults all left old numbers beside new text (#3435, #3442, #3427, #3342).
- **Hash what the step owns.** A shared table (`QC_TEXT`) makes an audit stale on any task's edit. A
  pin written as a lower bound doesn't change when the lockfile does, so a behaviour test has to catch it.
- **Two sessions edited one sentence** (#3407 beside the tracking audit). Check open PRs for the spec first.

## P2 results

| Rate | P2 | P0 + P1 | Pooled | Limit |
|---|---|---|---|---|
| Drift calls the audit raised and dropped | 42 of 121 | 3 of 21 | 45 of 142 | about half |
| Verdicts a reviewer overturned | about 23 of 380 | 5 of 70 | about 28 of 450 | about one in five |

Counted from the entries' *Hypotheses* tables, and from the PR's findings where a table lacks one
(`clustTracks` and `clustRegions`: 2). Reviewers also found about 18 drifts the audits had read past, which neither rate counts.

The formulas and units the old sentences stated mostly held. What was missing was what a reader needs to
judge the result. The audits filed 45 issues. Among the open ones that can change a published number:

- **Tracking:** cells are lost well below the maximum speed (#3405), and in 2D after one missed frame (#3403).
  Speeds can read low when Z is dropped for cells moving at random (#3340).
  The same cells can give different tracks on a Mac than on Linux or Windows (#3462).
- **Behaviour:** HMM states depend on the order the measures are picked in (#3395); motif classes follow
  turning angle almost alone (#3401).
- **Clustering:** rare states can merge at the default resolution (#3387); cells without neighbours join the
  most mixed region (#3431); whole-track measures can be dropped without a word (#3430).
- **Spatial:** frames with few cells get no neighbours (#3388); the image border can count as a region edge
  (#3432, #3433); a rare population can read as enriched where it has no cell (#3441); a cell in both
  contact populations touches itself (#3440); padding from drift correction dilutes a
  proximity density (#3436, now tracked in #3433); a population that is empty in one image shifts the other's shares (#3447).
- **Cleanup:** drift correction can leave fast or reversing motion in (#3249, #3250); intensities on a
  smoothed version aren't comparable between images (#3265), and AF correction depends on detector gain (#3220) and caps floating-point images at 255 (#3221).

## What is left

Analysis steps with no `methodsText` and no audit: `neighbourStats`, `contactsMeshes`, `aggregatesMeshes`,
`detectAggregates`, `spatialPattern`, `roiDiscovery`, `clustRegions.lensQuery`, `flowRegister`, `stackAlign`,
`editImages.register`, `trainSupportDenoise`, and the segmentation steps `coastal`, `ridges`, `branching` and `afCells`. Other steps
have a sentence that was never audited (`cellpose`, `cellposeMeasure`, `measureLabels`, `omezarr` import, and `bin`,
`cropImage`, `resampleZ`, `tProject` and `zProject`). Also unaudited: the motility analyses
outside the measures task (`app/src/tracking/motility/ensemble.jl`): MSD, step autocorrelation, the angle to a
boundary plane, the drift test and the cell-pair analysis.

Decision 8 stands: no ratchet test. Audit one of these before someone publishes from it, or when it is next
changed. **Nothing prompts for that:** the recital and the release sweep compare hashes an entry recorded, so a
change to a step without an entry prints nothing.

## Kill / scope criteria

- **If the agent reading is unreliable, re-scope.** Checked first. Two rates, from each entry's claim
  rows and *Hypotheses* table (Decision 5), judged on P1 alone (P0's drift was mostly known in advance)
  and reported pooled with P0 beside it: drift calls that don't hold up (dropped on checking, or
  overturned) over all drift calls, and verdicts a reviewer overturned (a "match" that was drift
  counts) over all verdicts, claim rows included. If more than about half of the drift calls don't
  hold up, or more than about one verdict in five is overturned, the audit becomes C3 only: a human
  lists claims, and tests pin them. So an agent that calls everything a match and is overturned is
  recorded as an unreliable reader, not as clean code.
- **If P1 finds no drift and nothing unstated worth writing down, stop** (once the reading passed the
  check above). P0 doesn't count here, because its drift is known in advance. Keep the `methodsText`
  written in P0 and drop P2 and P3. If P1 is ambiguous (one minor finding, say), audit one more
  claim-rich step from P2 before deciding.
- **No audit file without its hashes.** An audit nobody can tell is stale is worse than none.

## Overlaps

- [`VALIDATION_RECORD_PLAN.md`](VALIDATION_RECORD_PLAN.md) records evaluations and adds none
  (its Decision 6). This plan is an evaluation. Its outputs land in that registry (Decision 4).
- [`METHODS_REPORT_PLAN.md`](METHODS_REPORT_PLAN.md) P1 said a missing template would be a test
  failure. On main, the test checks only the slots of the templates that exist. This plan fills
  templates step by step. Making a missing template fail is settled by Decision 8: no ratchet test, kept after P2.
- [`AF_CORRECTION_AUDIT.md`](AF_CORRECTION_AUDIT.md) is the measured input to P0.

## Open for the maintainer

None left: the two open questions are settled by Decisions 7 and 8.
