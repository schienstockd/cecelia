# Direction map — focus list and maturity gaps, no chart

**Status:** planning (2026-12-07) · branch `docs/direction-map-prompt-archive`

**Brief:** [`../archive/DIRECTION_MAP_AUDIT_PROMPT.md`](../archive/DIRECTION_MAP_AUDIT_PROMPT.md). This plan
does not run the brief's audit. It answers the brief's question 4 ("is a cheaper version enough?") with
the cheaper version, and leaves out the chart, the area labels and the tag backfill.

**Changed since:** `judge-gaps` was removed on 24 December 2026 ([`JUDGE_BACKLOG_PLAN.md`](JUDGE_BACKLOG_PLAN.md) S7), so
P2 below needs another runner, or a person, to pick the items. Decide that before building it. Decision 5, the Goal's
"have the weekly judge work on what matters" and the kill criterion's third condition rest on the same removed job.

**Related:** [`FEATURE_MATURITY_PLAN.md`](FEATURE_MATURITY_PLAN.md) (the registry this builds on),
[`HARDENING_AUDIT_PLAN.md`](HARDENING_AUDIT_PLAN.md) (its step 3, "matrix + ranked gaps", is the same
idea with 0–4 scores; see *Open questions*), [`../architecture/README.md`](../architecture/README.md) (the gap
ratchet this copies).

## Goal

At each release, see where work went and what to work on next, and have the weekly judge work on
what matters rather than on what is easiest. Countable things only: no maturity scores, no radar.

## What exists (read 2026-12-07, `origin/main` `547e251b4`)

- **The architecture gap queue is empty.** Every kind in `scripts/architecture/gaps_baseline.json` is
  0. So `judge-gaps` (`scripts/judge/gaps_fix.py`) has nothing to take. It picks the easiest gaps first
  (`WEEKLY` = 3), with no importance input.
- **The maturity registry already holds a per-feature gap list.** `frontend/src/lib/guides/maturityRecords.ts`
  (`GUIDE_MATURITY`) and `unguided.ts` (`UNGUIDED`) give every page and task a tier. That is 61 records:
  42 Experimental, 17 Beta, 1 Tested, 1 exempt. Across both files, `evidence` appears 45 times, a
  `next` graduation checklist 56 times and `needs` 18 times. A `next` item (`NextItem`, `types.ts`) is
  free text, ticked by hand (`todo`/`done`), or tied to a test through its `test?: TestRef` field
  (the `byTest` helper, 6 items so far). Items have no stable id: `REVIEW` is one shared item.
- **The brief's ratchet candidates already show up as `next` items.** One example: "A calibration edit
  marks downstream µm and speed outputs stale" (`fix-metadata`) is candidate 5 (stale-on-change) for
  one feature.
- **The release sweep already makes the per-feature table.** `scripts/maturity_sweep.mjs` (`docs/RELEASING.md`
  step 4) lists tier, checklist met/total, last hand check and a suggestion for each feature.
- **Built-in runs already record their code.** The run log has `ceceliaVersion`/`ceceliaCommit`
  (`methods_report.jl`, `ro_crate.jl`), and #2723 added hand-dropped modules. So a per-task
  "code record" column would be all ticks. It was a column in the first mock, and it is dropped.
- **Candidate 7 is done.** `utils/api.ts` is the client, and `fetch-direct` has a ceiling of 0.

## Decisions (proposed 2026-12-07, not yet agreed)

1. **No new matrix.** The maturity registry is the matrix: its rows are the records and its gaps are
   the open `next` items. No `capabilities.md` and no second extractor.
2. **A `next` item says who can close it, and has an id.** `NextItem` gains
   `kind: 'code' | 'guide' | 'fixture' | 'hand'` (an item with `test` set is a test item, so there is
   no `'test'` kind to disagree with it) and a stable `id` (record id + a short slug;
   the shared `REVIEW` item becomes per record), so the weekly job's tried-once log does not reopen an
   item when its text is reworded. Test items, `code` and `guide` are things an
   agent can close. `fixture` (ground-truth data) and `hand` (a hand check, a maintainer review) are
   for the maintainer. `REVIEW` is `hand`. `frontend/src/utils/maturity.test.ts` fails on an item with neither `test` nor a kind.
   An open item that asks for a test becomes a `byTest` item naming the test up front (`types.ts`
   already asks for that), so landing the test ticks it.
3. **A *Focus* section in `docs/ROADMAP.md`, rewritten by the maintainer once per release.** ROADMAP
   is already the "direction sketch, rewritten as priorities shift"; `docs/todo/` holds only plans.
   The section ranks the registry's
   features, or groups of them, and lists the open decisions that cannot be ratcheted, each with a
   date (agent-vs-platform comparison, "what to focus on next"). It is the only new manual input.
4. **Ceiling on unaudited features.** "Unaudited" means non-exempt, below Tested, with no `next`
   checklist at all and no `evidence`. A record whose checklist is all done is "checklist met", not
   unaudited, so closing an item never raises the count. `frontend/src/utils/maturity.test.ts` fails
   when that count rises above a committed ceiling, so a new feature arrives with a checklist or
   evidence. The ceiling only goes down, as with `gaps_baseline.json`. Most records already have a
   checklist, so the first ceiling is likely small; it is measured when the check is built.
5. **The weekly pick follows the focus list.** Once the architecture gaps are empty (they are now),
   `judge-gaps` takes up to 3 open `next` items of an agent kind, in Focus order, one PR each.
   A test item ticks itself when its named test lands (`maturity.test.ts`); the agent ticks a `code`
   or `guide` item it closed. It never ticks `hand` or `fixture`
   items, never changes a tier, and never merges (Feature maturity Decision 6; `WEEKLY_JUDGE.md`).
6. **The release diff is the direction map.** `maturity_sweep.mjs --since <last tag>` adds, per
   feature in focus order: items closed, items added, the tier move and the unaudited count. It is a
   table in the release PR, with one image rendered from the same rows (green = closed,
   red = new gap). Effort is measured as gaps closed, not PRs merged, so no area label is needed.
7. **Not built:** the radar, stacked share bars, required PR area labels, the 0.2.12–0.2.14 tag
   backfill and a public README version.

## How the brief's candidates map

| Brief candidate | Here |
|---|---|
| 1 task capability matrix | the registry (Decision 1); known-result test = Tested evidence |
| 2 agent reachability | not now: `run_task` reaches every task, and "no MCP tool for a GUI action" has no exemption list, so most hits would be noise |
| 3 provenance | built-ins covered by the run log; any per-feature gap becomes a `code` item |
| 4 units | per-feature `test`/`code` items (as `fix-metadata` has); no static detector before one measured pass |
| 5 stale-on-change | per-feature `code` items (as above) |
| 6 measured rates | stays a floor in `QC_CORRECTNESS_PLAN.md`, not a ratchet |
| 7 frontend API client | done (`fetch-direct` = 0) |
| 8 PR area label | dropped (Decision 7) |

## Phases

- **P1 — kinds, focus list, ceiling.** Add `kind` and `id` to `NextItem` and classify the 56 existing lists,
  turning each open item that asks for a test (about 11) into a `byTest` item.
  Write the first Focus section in `docs/ROADMAP.md` (the maintainer ranks). Add the unaudited ceiling to `frontend/src/utils/maturity.test.ts`.
  Checkpoint: the count of agent-closeable items in the top three focus entries. If it is under 3, P2
  has nothing to take; stop and say so.
- **P2 — the weekly pick.** `gaps_fix.py` reads the Focus section and the registry when `gaps.md` is empty.
  The section has a fixed heading (`## Focus`) and one key per ranked line: a registry id, or a group
  key that expands to its records (a `GROUP_ORDER` name). Ranking is at the line's level; inside a
  group the pick takes the feature with the most open agent-kind items first. A key that matches nothing,
  or a missing section, fails the pick loudly rather than taking nothing. The section is rewritten
  in a PR merged after a release tag (a hyphenated tag is an rc and does not count; the pick filters
  them out), so `ROADMAP.md` at a tag holds the list
  that release ran on. P1 adds that step to the end of `docs/RELEASING.md`, and the pick warns
  when the section is older than the newest release tag.
  `--dry-run` shows the picks.
- **P3 — the release diff.** `maturity_sweep.mjs --since` and the image, run at the next release cut.

## Kill criterion

**Provisional: see open question 3.** The window is the first three Focus lists written after a release diff exists (P3), so the
first list, written in P1 before any diff, does not count.

Stop (keep the plain gap ratchet, drop the Focus section and the weekly pick) if, over that window, fewer
than 2 features **steered** the work. A group entry is expanded to its features first, and each
feature is judged on its own. A feature steered the work when all three hold:
- the previous release diff flagged it as changed: a new gap on a feature that existed before that
  release, or a tier drop. A feature created in that release does not count (its checklist arrives
  as new gaps by construction), and neither does a checklist that merely did not move;
- it was not named on its own line in the previous Focus list (`docs/ROADMAP.md` at the previous
  release tag), so it was not already intended. A listed group does not make its features count as
  intended;
- at least one of its items was closed during the release (the diff's "items closed"), by the
  maintainer or by `judge-gaps`.

This is the brief's test ("fewer than 2 findings changed what was worked on"): the diff found it, it
was new to the list, and work followed. Agent closures count as work followed: steering the weekly
job is half of what the list is for. All three conditions can be read off the two diffs and the two
lists, with no hand label and no attribution.

## Open questions

1. **Does this replace `HARDENING_AUDIT_PLAN.md` step 3** (matrix + ranked gaps, 0–4 scores)? The
   brief rules out maturity scores, and the registry's tiers already name evidence. If yes, step 3
   closes and points here.
2. **What does the Focus section rank: features, groups or a mix?** 61 features is too long to rank
   by hand. The groups already exist: every guide and unguided record carries a `group` from
   `GROUP_ORDER` (`frontend/src/lib/guides/index.ts`; six sidebar groups, enforced in
   `guides.test.ts`), so a group key needs no new source. To be decided with the first list.

3. **The kill criterion is not settled.** Four plan-review rounds (2026-12-07) each closed one
   loophole and found another. Two are still open. First, a new gap or a tier drop on an existing
   feature is usually the maintainer's own edit, so the diff hands back what they wrote. Second,
   since October such flags have been rare (registry edits on existing records added evidence, not
   gaps), so "fewer than 2" may fire while the weekly pick is steering usefully. Before fixing the
   threshold: run P3 against `v0.2.13`..`v0.2.14` and count the flags a past release would have
   produced. A flag that does not come from a maintainer edit is the better trigger, and the release
   sweep already computes two (`frontend/src/utils/maturitySweep.ts`): `check is from <version>` (the
   newest hand-check stamp is more than `STALE_AFTER` releases old) and `read #n first` / `demote?`
   (a user report filed since the last check). Count those in the dry run too. Adopting them changes
   Decision 6 (the diff gains those columns) and the first steering condition. A failing test is not
   such a flag: a test-tied item tracks whether its test exists and is not skipped, not whether it
   passes (`maturity.test.ts`). Maintainer's call.

## Not verified

- How many of the open `next` items are agent-closeable. That count is P1's checkpoint and is not
  known yet.
- Whether `judge-gaps`'s brief and sandbox can write a guide and a test unattended as well as they
  close a layer gap. It has only closed architecture gaps so far.
