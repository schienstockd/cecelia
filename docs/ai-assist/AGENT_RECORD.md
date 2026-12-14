# How the agents are doing — the charts, and what they can't tell you

The README's *How this software was built* section links here. This page shows what the
agents did in the last week, where their pre-commit review findings go, and how those reviews go
week by week, then says what the charts
measure, where the numbers come from, and what they don't show. It is written by hand; the charts
are generated. Nothing rewrites this page.

## Week by week, by area

Every week, for each area of the code: its share of the prompts typed in the sessions behind its PRs
and of the PRs from the maintainer's asks, the PRs merged (by who started them) and the real bugs the
judge found in them. Before 9 November 2026 who started a PR and the prompts weren't recorded; bugs
are counted from when the pre-commit reviews began.

<p align="center"><img src="https://raw.githubusercontent.com/schienstockd/cecelia/judge-assets/week-by-area.svg" alt="Where the maintainer's prompts went, one row per area of the code, sorted by share of prompts: the area's share of each recorded week's prompts as a shaded table of the last eight weeks (faint where under five prompts), its share over the last four whole weeks (dev process against the maintainer's ceiling where set, marked when over), the PRs merged each of the last 26 weeks stacked by who started them (the maintainer's ask, a judge brief the maintainer launched, the judge's unattended auto-fix, no recorded ask, or before the request store began), and real bugs per 10 reviewed PRs in the weeks the judge has settled. The counts are in effort-by-week-area.csv and effectiveness.json on the judge-assets branch." width="100%"></p>

## Where the findings go

<p align="center"><img src="../../frontend/public/readme-findings.svg" alt="Where a reviewer finding goes. Fan-out plausible notes go to the weekly bug check unless tagged fixed in the commit (the tag is optional). Fan-out confirmed and convention should-reuse findings go to both the bug check and the rule count, and convention wrong-home findings to the rule count only, unless they were fixed in the commit: then they are caught and end there. Result-review reproduced findings go to the bug check unless fixed in the commit, and result-review inferred notes unless tagged fixed (the tag is optional). Plan-review wrong claim, already exists and design flaw findings go to the plan post-mortem unless fixed in the commit; it looks at later edits to the plan, and a pattern across 2+ plans becomes a proposal in the same rules PR. Convention potential duplicates, result-review display notes, plan-review scope, answered and unverified notes and the mechanical checks are only listed at commit and end there. A bug still on main becomes a GitHub issue after a verify agent has looked at it; the maintainer or the auto-fix agent opens a fix PR, and the issue is closed once the judge sees the bug gone. A rule broken in 3+ sessions becomes a proposal in a rules PR; the maintainer edits the rule or the reviewer prompt, or rejects it, in judge-review." width="100%"></p>

Lines into the bug check are vermillion, lines into the rule count blue, the line into the plan
post-mortem reddish purple. *Not fixed* includes
*false positive*: that's the agent's own call, so the judge re-checks it. The bug check also takes
errors from unattended agent runs, and runs the maintainer reviewed as bad.

The terms, in all three figures: *confirmed* and *plausible* are the fan-out reviewer's sure and
unsure calls; only a confirmed one has to be resolved before commit. The result review's
*reproduced* finding ran something that shows the wrong result and has to be resolved; *inferred*
was read from the code only. A reproduced one shipped unfixed goes to the maintainer, not to an agent. The plan post-mortem
counts a *vindicated* finding (tagged through, then fixed by a later edit after all), a *miss* (a
later edit corrects an error the review didn't flag) and *noise* (a false positive no edit has
proved wrong). *Gone*: the flagged code has
since changed and the problem isn't there. *Not a bug*: the judge or a verify agent read the code
and disagreed. *Parked*: real, but nothing in today's code reaches it. *Waiting*: not on `main` yet,
or not judged yet. Where the findings went so far:

<p align="center"><img src="https://raw.githubusercontent.com/schienstockd/cecelia/judge-assets/findings-flow.svg" alt="Where the reviewers' findings went since logging began, redrawn by the weekly judge, each column to its own scale. Recital: findings fixed in the commit, not fixed, and untagged plausible or inferred notes. Below it, the steps from the unfixed notes to the bug check's bugs: wrong-home notes feed only the rule count; notes already gone when the judge first read them aren't listed; notes logged since the last pass wait for the next; notes on one function merge into one bug; errors from unattended agent runs are added. Bug check: bugs already gone or not a bug, waiting, or sent to a verify agent. Verify agent: not a bug, parked as not live yet, not checked yet, or real. Real bugs: fixed, open with a GitHub issue, open and not filed yet, or won't fix. Plan-review findings aren't in it: they never reach the bug check. The counts are in effectiveness.json on the judge-assets branch." width="100%"></p>

<p align="center"><img src="https://raw.githubusercontent.com/schienstockd/cecelia/judge-assets/effectiveness.svg" alt="Chart of the agents' pre-commit reviews since the week of 28 September 2026, six panels: changes reviewed and PRs merged per week; the share of findings fixed before commit per week, for each reviewer (fan-out audit, convention check, result review and plan review); at each weekly judge pass from 10 November, every bug on the work list stacked by where it stands (verified to fix, waiting on the maintainer's decision, not verified, not judged yet), with how many were logged over two weeks before and how many that pass found fixed; the bugs fix sessions took per week, by outcome (fixed, handed back, not real or expired), with the share fixed; the median wait for each reviewer per week; and the tokens per week, each reviewer's and the weekly judge's, once a whole week is logged. Dotted rules mark three changes to the process, named in the footer. The week still running isn't drawn; a hollow point with an asterisk is a week only partly logged or under 10 sessions. Early data: no trend fitted; the numbers are in the image description and in effectiveness.json on the judge-assets branch." width="100%"></p>

Both charts are redrawn by the weekly judge; what they count and what they can't tell you follows.

## What is counted

Every change an agent commits here is first read by reviewer agents (`pixi run recital`): one
looks for a fix that missed its sibling call sites ([`FANOUT_AUDIT.md`](FANOUT_AUDIT.md)), one
for new code that duplicates an existing helper or skips a convention
([`CONVENTION_CHECK.md`](CONVENTION_CHECK.md)), and, when the change touches code that computes
results, one for a result made wrong without an error ([`RESULT_REVIEW.md`](RESULT_REVIEW.md)), and,
when the change adds to a parked plan, one for a plan whose claims or design don't hold
([`PLAN_REVIEW.md`](PLAN_REVIEW.md)). Each finding they raise has to be resolved in the
commit message, and a git hook blocks the commit until it is. All of it is logged to the
effectiveness log ([`EFFECTIVENESS_METHODOLOGY.md`](EFFECTIVENESS_METHODOLOGY.md)).

The weekly chart (`effectiveness.svg`) has six slots in two rows. Panels a, b, d, e and f have one point or bar per ISO week (Monday–Sunday,
UTC); c has one bar per weekly judge pass ([`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md)), its date on
the x axis. Numbered dotted rules on the week panels mark changes to the process (`chart.EVENTS`, a
closed list), the footer saying what each was:

- **a. Changes reviewed and PRs merged.** A change reviewed is one branch + parent commit a recital
  reviewed. Running recital again on the same change counts once; a reviewer that errored counts
  none. PRs merged counts merge and squash commits on `main` (`git log --first-parent`) beside it:
  a PR usually carries more than one reviewed change.
- **b. Findings fixed before commit**, one line per reviewer (fan-out audit, convention check, result review, plan review; the legends
  use the short names): the
  share of the week's findings whose latest logged outcome is *fixed before commit*. Each finding
  counts once, in the week it was first raised. The rest were shipped knowingly, called a false
  positive, dropped, or have no outcome logged (mostly from before the hook required one); that
  split is in `effectiveness.json` and the image's description, not drawn.
- **c. The work list at each judge pass.** Every bug the pass holds as `open` or `unjudged`, stacked
  by where it stands: `fix` (verify called it live, or a stranded commit), `decide` (the maintainer's
  call), `unverified` (open, no verdict yet: verify's budget ran out first) and `unjudged` (not judged
  yet). Parked guards, won't-fix and unmerged-branch bugs aren't on it. Above the bar, *N old*: those
  logged over two weeks before the pass; *N fixed*: bugs on the previous pass's list that this pass
  found gone (or dismissed with their fix landed). It starts at the pass of 10 November
  (`chart.WORK_LIST_FROM`): before it, verify didn't run across the open list and `open` meant
  something else, so earlier passes aren't comparable; they're in `effectiveness.json`, with each
  pass's real bugs by age as before.
- **d. Fix sessions**: the bugs `judge-review --auto` sessions took per week (`auto_fix.jsonl`), by
  outcome: fixed (a green PR, or the fix already on main), handed back to the maintainer (`left`), not
  real or expired. A failed session is tried again, so it isn't counted. Above the bar, the share fixed.
- **e. Pre-commit review wait**: per reviewer, the median `duration_s` of the week's clean runs (an
  errored run, mostly a timeout, isn't a wait anyone sat through to a result).
- **f. Tokens per week**: each reviewer's, from the `_run` rows (#1807 on; errored runs count: they
  spent the tokens); the `judge-review --auto` fix sessions', one keyless `auto_fix.jsonl` row per
  session with all its calls summed (fix, recap, recital rounds, CI rounds, resumes after a usage
  limit), in the week it ended; and the weekly judge's, its passes' stages summed into the week they
  ran. Cache reads included. Until a whole week of reviewer rows exists this slot says when logging
  began; weeks before it get a `*`, the week it began is drawn as outlines. The footer says when the
  fix sessions began logging; weeks before that lack their share. The `judge-gaps` and `judge-deps`
  sessions log none.
- **The week still running isn't drawn**, as c has no pass that hasn't run: a week
  appears once it ends on Sunday (the Monday timer redraws it then). It's in `effectiveness.json`.
  The header's *Since*, the footer's *Data through* and its session count cover the same drawn span.
- **Hollow points, dashed lines and a `*`** mark a week that is partial (logging began inside it)
  or had under 10 sessions: its numbers are drawn, but lean on few findings.
  Leading weeks under 10 sessions, from before logging got going, aren't drawn; they're in
  `effectiveness.json`.
- **Dots, not lines, under four weeks.** Until the chart has four weeks, the line panels draw each
  week's points with their values and don't join them: two joined points read as a trend.

## What it can't tell you

- **It starts on 2026-09-27.** A few weeks is not a trend, so none is drawn: no rolling average, no
  fitted line: the lines only join one week's point to the next.
- **The ruler moves.** The reviewer prompts and the rules they check against were edited most weeks
  so far (counted per week in `effectiveness.json`). A week with more findings may have a stricter
  reviewer, not a worse agent.
- **Fixed before commit is the agent's own word.** The hook checks that every finding got an
  outcome, not that the outcome is true. The weekly judge re-checks the ones that weren't fixed;
  nothing re-checks the ones marked fixed.
- **Silent misses aren't here.** A bug neither reviewer raised doesn't appear anywhere. A falling
  finding rate can mean cleaner code or blinder reviewers.
- **No causal claims.** A rule edited one week and fewer findings the next is a coincidence until
  shown otherwise; the chart puts them side by side and leaves it there.
- **One maintainer, one codebase.** These are this project's sessions, not a benchmark.

## What is published

Aggregates only: counts per week and per judge pass. No finding text, file path,
branch, session id or uid leaves the machine. Every label in the image is fixed text or a number.

## Where it lives

`pixi run effectiveness-chart` (`scripts/judge/chart.py`) renders the weekly SVG, the findings flow
(`findings-flow.svg`, `scripts/judge/flow_chart.py`), the effort timeline by area (`week-by-area.svg`,
`scripts/judge/week_chart.py`) and the numbers behind them (`effectiveness.json`)
from the local log and the judge's records. The weekly judge runs it after
each pass and force-pushes them, as the only commit, to the orphan
[`judge-assets`](https://github.com/schienstockd/cecelia/tree/judge-assets) branch. This page
embeds the SVGs from there, so `main` gets no weekly commits. Operator notes:
[`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md) → *The chart*.
