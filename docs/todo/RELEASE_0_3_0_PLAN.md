# 0.3.0 — what it means and what it waits for

**Status:** parked (2026-12-16). Nothing built. 0.2.x patches continue on the heartbeat in the meantime
(`docs/RELEASING.md`); this plan holds only the minor bump. **Time box:** revisit if the gate is not met
by 2027-02-28.

**Related:** [`HARDENING_AUDIT_PLAN.md`](HARDENING_AUDIT_PLAN.md) (the audit this narrows),
[`HARDENING_SURFACES.md`](HARDENING_SURFACES.md) and
[`HARDENING_RESULT_CORRECTNESS.md`](HARDENING_RESULT_CORRECTNESS.md) (its step 1 and 2a drafts),
[`DIRECTION_MAP_PLAN.md`](DIRECTION_MAP_PLAN.md) (the maturity registry as the matrix),
[`FEATURE_MATURITY_PLAN.md`](FEATURE_MATURITY_PLAN.md) (tiers, the release sweep),
[`SYNTHETIC_AUDIT_VERDICT.md`](SYNTHETIC_AUDIT_VERDICT.md) §11 (the downstream harness),
[`MOTILITY_REWRITE_PLAN.md`](MOTILITY_REWRITE_PLAN.md) (G8, the celltrackR rewrite),
[`../ai-assist/WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md) (the bug pipeline),
[`../RELEASING.md`](../RELEASING.md), [`../MILESTONES.md`](../MILESTONES.md), [`../ROADMAP.md`](../ROADMAP.md).

## Terms

- **Heartbeat:** the ~2-week patch release (`RELEASING.md`). **M-entry:** a numbered entry in
  `MILESTONES.md`; every minor gets one.
- **Read this first:** the CHANGELOG subsection of a release that lists changes to results or formats.
- **R, P, the tie:** R is the release a *Read this first* bullet sits under; P is the release before R.
  A run on `main` between P and R is still stamped P (Decision 4), so runs stamped P are the tie.
- **Judge:** the agent that turns test gaps and bug reports into issues (`WEEKLY_JUDGE.md`); its issues
  are prefixed `tv-` (untested line), `fanout-`, `result-` or `conv-`.
- **Golden spine:** the tasks `app/test/suite/pipeline_golden.jl` runs against planted truth: import labels
  → measure → track → track measures → gate → cluster.
- **Unaudited ceiling:** the most surfaces allowed to have no maturity record (DIRECTION_MAP Decision 4).

## Goal

Say what 0.3.0 is, and give it a gate someone else could check. Before this plan, four sources
disagreed:

| Source | What it said 0.3 is |
|---|---|
| `RELEASING.md` → *Versioning* | a minor = a milestone, "a new kind of work Cecelia can now do", with an M-entry |
| `HARDENING_AUDIT_PLAN.md` | "the 0.3.0 hardening phase"; its gate "an ambition, not a release condition" |
| `ROADMAP.md` | no 0.3 at all; the only phase ahead is Phase 3, "Freeze v1.0", hardening only |
| the maintainer, 2026-12-12 (#2916) | "before we cut 0.3.0 we need to be more on top of" the bug pipeline |

## What exists (read 2026-12-16, `origin/main` `0f4fbc18b`)

- **The ledger stops at M2.** `MILESTONES.md` has M1 (2026-06-27) and M2 (v0.1.0, 2026-08-05). There is
  no entry for 0.2.0 (browser viewer, napari removed, Cellpose 4), although `RELEASING.md` cites 0.2.0 as
  its example of a minor. Patches since added kinds of work that also go unrecorded: HPC dispatch and
  several users on one machine (0.2.11), multiplex slide scans (0.2.13), experiment design with claim
  checks and a Methods draft (0.2.14), and Claude working in the project (MCP tools, runs it starts).
- **`ROADMAP.md` → *Where we are*** still describes June: napari linked brushing, Cellpose only, and
  behaviour and clustering as the gap.
- **Hardening audit:** step 1 (175 surfaces) and step 2a (88-row wrong-result ledger, 10 ranked gaps) are
  drafts from 2026-11-02, never reviewed. Step 1 was read at v0.2.11, so the Workbench, scratch views,
  experiment design, ROI sets and the recipe rail are missing. Steps 2b, 2c, 3 and 5 have not started.
  Step 4 is done in effect: §5 became 8 `testAsk` entries in `frontend/src/lib/callForDatasets.ts`.
  Step 7 (tier badges) was built ahead of the matrix.
- **Ranked gaps from step 2a, now:** closed — channel identity by name (#2285, #2299, #2906), units at one
  accessor (`app/src/model/image.jl`), coastal `match_masks_3d` empty-plane ids (coastal #34); partly
  closed — gap 1, the end-to-end golden (golden spine on `main`; downstream harness phases 1 and 2 open
  as #3051, #3055); open — gap 4, below; not re-checked — gaps 5–7, 9, 10.
- **Gap 4, outputs that a later fix made wrong.** Every run stamps `ceceliaVersion` and `ceceliaCommit`
  (`app/src/run_log.jl`). `stale_outputs_for` (`app/src/correction_staleness.jl`) flags outputs when an
  upstream run re-ran or a gate moved (#2991), and the lineage reads it (`app/src/ai/lineage.jl`).
  Nothing compares a run's version with "this release changed what task X outputs". That list is
  written by hand every release, as *Read this first*: 5 lines in `[Unreleased]` today, and the v0.2.15
  changelog audit (2026-12-16) found about 10 more missing from it. Only `[Unreleased]` and 0.2.11–0.2.14
  have a `### Read this first` heading; 0.2.0–0.2.10 used other headings or none. Runs carry
  `ceceliaVersion` only since 2026-11-07 (first in v0.2.13); older entries have none
  (`app/src/run_log.jl`).
- **Upgrade contracts:** no test opens a project written by an older release and compares what it reads.
- **The matrix:** the maturity registry (`frontend/src/lib/guides/maturityRecords.ts` + `unguided.ts`) has
  62 records: 43 Experimental, 17 Beta, 1 Tested, 1 exempt.
- **Bug backlog (2026-12-16):** open wrong-result reports #2978, #3053, #3052, #3001, #2971, #2950;
  duplicate pairs #2988/#2977, #2986/#2974, #2985/#2973. `pixi run agent-found` labels new ones `wrong-result`
  since 2026-12-24.

## Decisions (2026-12-16, taken by Claude on a parked brief; the maintainer reviews at the PR)

1. **0.3.0 is the hardening milestone.** Its M-entry reads: *you can tell which results a later fix made
   stale, and how far each feature has been checked.* That is the "new kind of work" `RELEASING.md` asks
   of a minor. It does not promise that features are Tested: 43 of 62 are Experimental today, and moving
   them is the v1.0 freeze's job. Feature arcs do not hold 0.3.0: the Workbench and scratch views ship in
   0.2.x patches, marked Experimental.
2. **The gate below is a release condition**, replacing "an ambition" in `HARDENING_AUDIT_PLAN.md`. A gate
   that holds nothing did not move the audit in six weeks.
3. **This plan adopts DIRECTION_MAP Decisions 1 and 4** (registry = matrix, unaudited ceiling), so no 0–4
   scores. If the maintainer rejects them at this PR's review, G5 drops its ceiling (see G5).
4. **Stale on version uses the changelog.** A *Read this first* bullet ends with the task ids it affects,
   e.g. `[tasks: behaviour.hmm, clustTracks.cluster]`, or `[tasks: none]` when no run goes wrong (a plot
   render, a name read). The rules (built and tested in P2):
   - A run of a listed task is **stale** for a bullet in release R when its `ceceliaVersion` < P.
   - **The tie** (stamped P, because `cecelia_version()` is `pkgversion` and `main` keeps it until the
     bump): a release run (empty `ceceliaCommit`) is stale; a run with a commit is stale when any of the
     bullet's PR merges is not an ancestor of it. No git, an unknown commit, a commit not on `main`, or a
     bullet with no PR number gives **unknown** (the `release_unknown` list below). Accepted: runs from branches and worktrees stay unknown.
   - A run stamped R or later is never stale for it. `[Unreleased]` counts as R = the next release.
   - A bullet must sit under the first tag containing its PR's merge, or the version rule flags runs
     that ran fixed code. P2's placement check enforces it.
   - **Where it lands: two passes.** `out_of_step` is built from `chain` today and drops its runs from the
     own-gate guard (`run_pop_reads(current=true)`, `app/src/run_provenance.jl`); `chain` stops at the
     first reason it finds, so a release root could hide a moved gate or a replaced input. So the
     existing `chain` pass stays as it is and alone feeds `out_of_step`: an upgrade never switches a
     gate's guard off. A second pass adds release roots, with a new `because` link `{release, bullet}`,
     and follows the existing `madeBy` links to the runs that read their output (the 3D µm fix flags the
     gates that read the measure). `madeBy` is computed, not stored (`upstream` calls `chain`), so
     `upstream` takes the chain function as a parameter and each pass keeps its own memo.
   - **Merging the passes.** One row per output: stale beats unknown (as `chain` already orders them),
     and the `because` lists merge. Pass 2 feeds `stale` and a new `release_unknown` list, never
     `out_of_step`. Chain reuse (`app/src/tasks/chain/reuse.jl`) refuses `stale` runs, so after an
     upgrade a chain re-runs a release-stale task, which is the point. It does not refuse
     `release_unknown`: otherwise every unstamped and every worktree run of a listed task would stop
     being reused. The lineage shows `release_unknown` beside `staleUnknown`.
   - **Backfill from 0.2.14.** Runs carry a version only since 2026-11-07, so every v0.2.12 release run
     is unstamped and comes out in `release_unknown` ("made before versions were recorded"). A 0.2.13 bullet
     (P = 0.2.12) could reach only dev runs on `main` from 2026-11-07 to 2026-11-17, so the first bullets
     that reach installed-release runs are 0.2.14's. Fixes from before 0.2.14 are not flagged.
5. **The backlog gate counts wrong results, not issues.** Most open issues are `tv-` and `fanout-` items,
   and closing those does not make a result right.
6. **Out of scope:** the blocking recital check and the Experimental opt-in toggle (audit steps 8 and 9;
   still deferred), R parity, first-run observation by another user (no other user yet), promoting
   features to Tested.

## The gate

0.3.0 is cut when all of these hold. "Agent" means Claude does it unasked; "maintainer" means it waits on
the maintainer's judgement.

| # | Condition | Check | Who |
|---|---|---|---|
| G1 | `MILESTONES.md` has M3 (0.2.0) and one combined M-entry for what 0.2.11–0.2.14 added; `ROADMAP.md` *Where we are* no longer names napari and names the browser viewer, Cellpose 4, HPC and multiplex; 0.3.0 sits before Phase 3 | read the two files | agent; maintainer reviews the PR |
| G2 | Decision 4 is built; every `### Read this first` bullet in `[Unreleased]` and 0.2.14 onward ends with `[tasks: …]` | the P2 tests pass; `utils/changelogSection.test.ts` fails on an untagged bullet; the placement check passes on `main` | agent; maintainer approves the task lists |
| G3 | A project written by v0.2.15 reads the same on `main`, except where a *Read this first* bullet says it reads differently | P3's test: per image, the cell table, track measures, population membership and cluster ids read on `main` equal the expected files (ids exact, floats equal: same stored bytes). The expected files start as what v0.2.15 read; a PR that changes one must add a *Read this first* bullet, and the test's failure message says so | agent |
| G4 | Downstream harness phases 1–6 merged (track measures; behaviour; 20-channel clustering + gating; groups × replicates; structure distance over time; cell interactions, aggregates, regions) | each phase's rows filled in the recipe × step matrix (`SYNTHETIC_AUDIT_VERDICT.md` §10), by a merged PR whose tests are green on `main` | agent |
| G5 | Every route in `frontend/src/lib/navGroups.ts` and every built-in task has a registry record (the main check), and unaudited records (no `next` checklist and no evidence, DIRECTION_MAP Decision 4) ≤ K, K set in P6's PR. If Decision 3 is rejected: the records only, no K | `frontend/src/utils/maturity.test.ts` | agent; maintainer reviews the record list and K |
| G6 | No open `wrong-result` issue older than 14 days; each closed one cites a fix PR or the maintainer's not-a-bug comment; the three duplicate pairs closed | `gh issue list -l wrong-result`; the agent lists each closed issue with its fix PR | agent; maintainer for not-a-bug |
| G7 | The cut's sweep table has no `read #n first` or `demote?` row; every browser pass it lists is ticked | `node scripts/maturity_sweep.mjs <dirs> --cut 0.3.0`, table posted in the release PR | agent runs it; maintainer clears rows and does the passes |
| G8 | The celltrackR port is gone: `app/src/tracking/` holds no code derived from celltrackR (GPL-2 only), and `THIRD_PARTY.md` lists celltrackR as a method with no code reused | [`MOTILITY_REWRITE_PLAN.md`](MOTILITY_REWRITE_PLAN.md) P2 merged; its goldens and snapshot pass on `main` | agent (clean-room protocol, that plan's Decision 3) |

## Phases

Each is one PR unless noted. Order is cheapest first; P1–P4 do not depend on each other.

- **P1 — Ledger (G1).** M3 from the 0.2.0 CHANGELOG section; one entry for 0.2.11–0.2.14; rewrite
  ROADMAP's *Where we are*; put 0.3.0 ahead of Phase 3; point `HARDENING_AUDIT_PLAN.md`'s status here.
  Docs only.
- **P2 — Stale on version (G2).**
  - A Julia reader of `CHANGELOG.md` (the consumer is `stale_outputs_for` in the installed app;
    `scripts/changelogSection.mjs` is build-time Node). Add `CHANGELOG.md` to the `release.yml` tar list,
    which `scripts/bundle_check.sh` also reads; it is not there today.
  - PR number → merge commit on `main`: a squash subject matched on its **final** `(#N)` (titles can carry
    an issue number too, e.g. `… (#2946) (#2951)`), or `Merge pull request #N from …`. No match → unknown.
  - Version order reuses `_parse_ver` (`api/src/update_api.jl`), moved into `app/` so both layers share it.
    A missing or malformed stamp → unknown.
  - Git through a sibling of `git_probe` (`app/src/utils.jl`) that returns the exit status, so "not an
    ancestor" (exit 1) differs from "cannot tell".
  - **Placement check:** one script, same resolver, no `gh`: no bullet cites a PR whose merge is in an
    earlier tag; an unresolvable number fails. Runs before the tag beside `bundle_check.sh`
    (`RELEASING.md` step 6), in `release.yml` as backstop, as a blocking `fetch-depth: 0` CI job on the
    backfill PR, and as an advisory in `python/cecelia/effectiveness/changelog_check.py`.
  - Backfill `[Unreleased]`, 0.2.14 and 0.2.15 once v0.2.15 is tagged; the maintainer approves the task
    lists in the PR.
  - Tests: stamped older than P → stale with or without commit or git; stamped R → not; tie before/after
    the merge → stale/not; unresolvable → unknown; a branch run → unknown; `[Unreleased]` as R; two
    `(#N)` → the last; `0.2.10` > `0.2.9`; rc < its release; no stamp → unknown; a gate run that read a
    release-stale measure is stale through `madeBy`; neither enters `out_of_step`; a release-stale run
    whose gate also moved is still in `out_of_step`; an output stale in one pass and unknown in the
    other is one `stale` row; a `release_unknown` run is still reused by a chain.
- **P3 — Upgrade contract (G3).** Waits for the v0.2.15 tag (not cut yet). Check out v0.2.15, run the golden spine into a fixture project, and save
  what that release reads (the tables in G3) as expected files beside it; store both via `fixture_for`
  (`test-data/fixtures.toml`). A test opens the project on `main` and compares. Written once; each later
  minor adds its own fixture.
- **P4 — Backlog (G6).** Close the three duplicate pairs. Apply the `wrong-result` label (`agent-found`
  sets it on new issues since 2026-12-24) to the six reports above and to open `result-` issues. Add it to the intake label list in
  `docs/USER_REPORTS.md` → *File issues*, and have the judge apply it to `result-` issues and take them
  before `tv-` and `fanout-` items. Agent + one judge change.
- **P5 — Downstream harness (G4).** #3049 merged 2026-12-16. Land #3051 (phase 1) then #3055 (phase 2),
  then phases 3–6 from §11, one PR each.
- **P6 — Inventory against the registry (G5).** List the routes in `navGroups.ts` and the built-in tasks;
  output a diff against `HARDENING_SURFACES.md`'s 175 rows and a list of surfaces without a record. Add
  the records (Experimental, with a `next` checklist). Build the ceiling check in `maturity.test.ts` with
  K set to the count left after the records land. The maintainer reviews the record list, not the table.
- **P7 — Cut (G7).** Agent runs the sweep with `--cut 0.3.0` and posts the table in the release PR; the
  maintainer clears rows and does the browser passes; agent writes the M4 entry and follows
  `RELEASING.md` to the tag.

## Kill criteria

- If, in the next 2 tagged patches after P2, the placement check moves a bullet to another section or
  a task list is corrected after its tag, each time, drop Decision 4 and stamp a result-changing list in
  code beside each task instead. Adding missing PR numbers at the cut is routine today
  (`scripts/changelogSection.mjs` → `unmarkedBullets`) and does not count.
- If G6 is not met by 2027-02-28, compare wrong-result closes per week with the four weeks before P4.
  Closes rose but reports came in faster still: the 14-day limit is too tight; set a new one from the
  measured close time. Otherwise (closes fell or held while old reports sat): the pipeline is the
  problem, the 14-day limit stays, and the judge's priority change in P4 is revisited.
- If harness phases 3–6 (G4) are not merged by 2027-02-28, cut 0.3.0 with the phases that are and move
  the rest to the v1.0 freeze.
- If G8 is not met by 2027-02-28, cut 0.3.0 without it. The licence blocker in `docs/RELEASING.md`
  stays open and carries over, and the release notes say the port is still being replaced.
