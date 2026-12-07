> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/architecture/README.md`](../architecture/README.md) (rules and the gap
> ratchet), [`docs/ai-assist/WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md) (`judge-gaps`) and
> [`docs/todo/QC_CORRECTNESS_PLAN.md`](../todo/QC_CORRECTNESS_PLAN.md) (measured QC rates).
>
> **Outcome:** not run as of archiving (2026-12-07, `origin/main` `547e251b4`); no
> `docs/todo/DIRECTION_MAP_AUDIT.md` exists. Checked against main at archiving:
>
> - The gap queue is empty: every kind in `scripts/architecture/gaps_baseline.json` is 0.
>   `judge-gaps` still takes the easiest gaps first (`WEEKLY` = 3), with no importance input.
> - Candidate 7 is out of date. The frontend API client exists (`frontend/src/utils/api.ts`), the
>   `FUTURE.md` entry was deleted, and bare `fetch(` calls are already a ratchet (`fetch-direct`,
>   ceiling 0). "126 files" was an old caption in the generated `boundaries.md` (#2551) counting
>   files that call the backend at all. It never counted gaps.
> - `julia-upward` fell from 76 to 0 over several PRs (2026-11-28 to 12-01). #2648 made the last
>   step, 7 → 0.
> - "0 of 21" is the pooled sensitivity over the subtle error arms in `QC_CORRECTNESS_PLAN.md`.
>   #2658, #2663 and #2667 are the BIABench fixes.

# Direction map audit

Audit an idea, do not build it. Decide whether Cecelia should keep a release-to-release
direction map, and if so, the smallest useful version. **"Don't do this" is a valid
verdict.** Do not argue for the idea because it was proposed.

Output: `docs/todo/DIRECTION_MAP_AUDIT.md`, verdict first (do it / smaller version /
don't), then evidence. Add its row to `docs/todo/README.md`.

## Problem

Work clusters on one aspect for several releases. There is no cheap way at release time
to see where effort went, what is under-served, and what to do next. A chart alone
produces nothing. The question is what makes the map **tangible**.

## What already worked

Architecture views (#2542) became rules, a CI ratchet (`test_architecture_gaps.py`) and a
weekly `judge-gaps` job that closes the easiest 3 gaps as PRs, never merged (#2548).
`julia-upward` went 76 to 0 (#2648). Gaps were mechanically detectable, had a ceiling in
CI, and an agent closed them. The queue is now empty, so the next ratchet is open.
Caveat: `judge-gaps` takes the easiest gaps, so it needs an importance input to choose
areas.

## Decided

- No maturity scores. Countable things only: effort (PR counts), evidenced gaps, the
  maintainer's importance rank.
- Gaps are factual with evidence (PR, test, finding). An area with none is "unaudited".
- Effort comes from PRs (files touched, title, label), not the changelog. The changelog
  misses internal work such as the architecture gap closing. Add an "internal structure"
  axis.
- Radar for internal per-release direction. Stacked bars of share per release for history
  and any README version. Radar area misleads and zero spokes collapse.
- Proposed: a required area label on every PR from a fixed list of 10 to 12 areas.

## Main question: what can feed a ratchet?

Find gaps that can be extracted from code like the architecture ones, set a ceiling, and
close weekly. Candidates:

1. **Task capability matrix.** Per task: known-result test, QC check, claim check, guide,
   MCP tool, code record. Empty cells are gaps. Keep "known-result test" separate from
   "has any test".
2. **Agent reachability.** GUI actions or routes with no MCP tool.
3. **Provenance.** Outputs whose code or params are not recorded (as #2723 did for custom
   modules).
4. **Units.** Quantities (um, s, frames) stored or passed without a unit. Unit and
   frame-interval fixes recurred in 0.2.13 and 0.2.14.
5. **Stale-on-change.** Default changes that need a re-run but set no stale flag.
6. **Measured rates.** QC catch rate on injected errors (0 of 21 now); known-result
   benchmark score floor (BIABench found 4 silent bugs, #2667 #2658 #2663).
7. **Frontend API client.** 126 files call the backend directly (deferred in FUTURE.md).
8. **PR area label present.** A plain CI check.

For each: can it be extracted reliably, how many gaps now, what is the first ceiling, can
`judge-gaps` close them, and what would make it a false signal. Rank them. Say which
cannot be ratcheted (agent-vs-platform comparison, "what to focus on") and should only be
listed as dated open decisions.

## Other questions

1. **Tagging.** Backfill 0.2.12 to 0.2.14 from PRs. Hand-check about 20. Report the
   agent-vs-human disagreement rate; above about 1 in 5, redefine the areas.
2. **Decision test.** Name one decision in the last three releases the map would have
   changed, or say none. None points toward not doing it.
3. **Public README.** Does a public version help or hurt (trust vs gaming the shape, stale
   lists, "validation: 0" read as a claim)? Phrase gaps as "no benchmark run yet". Should
   it wait?
4. **Cost.** Real upkeep per release for a solo or near-solo maintainer. Is a cheaper
   version enough (area label plus importance input to `judge-gaps`, no chart)?

## Reference numbers (a mock to check, not trust)

From changelog wording for 0.2.12 / 0.2.13 / 0.2.14: import and calibration 1/14/14,
segmentation and tracking 9/6/11, spatial and behaviour 7/7/21, gating, plots, stats
5/4/34, viewer and movies 5/7/23, reproducibility 2/5/11, agents 7/4/5, other 9/11/8,
validation 0/0/0; totals 45/58/127. Item granularity differs by release, so use share.
Verify against PRs.

## Method and output

- Read PRs, issues and code. Mark measured vs reasoned. Every finding needs a PR number,
  path or command output. State what you could not verify.
- Output: verdict; ranked ratchet candidates with first ceilings; tagging disagreement
  rate and corrected area list; the decision the map would have changed (or none);
  public vs internal recommendation; kill criterion (for example, stop after three
  releases if fewer than 2 findings changed what was worked on); reservations.

## Wary of

Confirming the idea because the mock looked tidy. Counting what is easy and calling it
importance. Counts that reflect changelog style. Charts that invite gaming. Gap lists that
go stale. Detectors that give false alarms (as `_finite` did in #2648).
