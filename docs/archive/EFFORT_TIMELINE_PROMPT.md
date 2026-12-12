> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. The
> chart it builds on is `scripts/judge/week_chart.py` (described in
> [`docs/ai-assist/AGENT_RECORD.md`](../ai-assist/AGENT_RECORD.md)); the ledger is
> [`docs/requests/`](../requests/README.md).
>
> **Outcome:** run 2026-12-12 on `origin/main` 1fdde092c. `week-by-area.svg` is now the timeline
> (same path), with `effort-by-week-area.csv` beside it. Intended shares per area were replaced by one
> ceiling on Dev process's share (`docs/ai-assist/effort-ceiling.toml`, shipped unset): eleven self-set
> quotas test only whether a week matched the plan, and solo work comes in bursts.
> Two areas were added before backfilling (*Record & checks*, *Notebooks & HPC*). The ask tags stay local
> (`~/.cecelia-effectiveness/ask-tags.jsonl`), not in the repo. Read against main:
>
> 1. **Prompts and origins can't be backfilled before 9 Nov 2026.** The request store began then, and
>    older session transcripts are pruned, so those weeks are blank, not zero.
> 2. **Interrupts, redirects and auto-approve are barely recorded.** Auto mode was on for every ask,
>    there were 14 interrupts in 417 asks, and redirects aren't logged at all.
> 3. **No prompting habit stood out.** Bugs per changed line were the same for open, leading and
>    instruction asks, and the direction flipped within area and within week.

# Effort timeline and review candidates

My prompts steer Cecelia. Show where effort went over time, which areas deserve an audit, and which of my prompting habits go with trouble. The chart only says where to look; it is not a finding.

## First
Find what produces `judge-assets/week-by-area.svg`, the requests ledger (`docs/requests/`, PR #2896) and the recital data per PR. Reuse them; no parallel pipeline. Say briefly what exists, what is missing (dead ends, unmerged work, entries I cut) and what you will change, then continue.

## 1. History and chart
- CSV, one row per week and area: prompts, PRs merged by origin (my ask / judge brief / judge auto-fix / unrecorded), verified bugs.
- Backfill what you can. Missing is not zero. Recompute all weeks if areas change. The weekly run appends without duplicates.
- **Replace the current bar chart (`week-by-area.svg`) with a timeline** at the same path, so existing links still work. One small weekly panel per area: share of prompts and of PRs from my asks. Mark incomplete weeks.
- Reviewers use the current chart, so keep its PR origins and verified bugs readable in the new one.
- My intended shares go in a small file, drawn as flat lines. Create it empty; never fill or suggest values.

## 2. Candidates
Up to 2 low-focus and 2 high-focus areas. For each: numbers, evidence, strongest innocent explanation, and the one check that would settle it.

- **Low:** gap or just mature? Test a real workflow against a known answer. Untouched code gets no bug search, so zero bugs means nothing.
- **High:** repeated rewrites, reverts, quick follow-up fixes, no sign of use (say if use can't be measured).

List anything in the README, docs or issues that has no area or no work.

## 3. Prompting habits
1. Tag each ask before looking at outcomes, and save the tags: framing (open / leading / instruction), alternatives (allowed / closed).
2. Attach per PR: recital findings (count, severity, type), what the agent did with each, how the review ended, and later rework from git.
3. If session logs show it, also attach interrupts, redirects and auto-approve per ask, and show their trend over time. Redirects may reflect the ask or the agent; don't guess which. Say if it isn't recorded.
4. Note where the agent did more or less than asked, so its choices aren't counted as mine.
5. Compare within the same area and period, with findings scaled by diff size. Models and reviewers change, and few findings can mean a weak review.

Report patterns with counts, as hints rather than causes. Say when groups are too small. Give me 20 random tags to spot-check. Link to ledger entries; don't quote them.

## Limits
- Counts only in the CSV; prompt text stays in the ledger.
- Check claims against code and git, not docs.
- Don't audit or fix anything. I pick at most one low and one high per month.
- "Nothing worth auditing" is a valid result.
- Two pages at most.
