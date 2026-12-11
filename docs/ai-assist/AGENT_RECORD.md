# How the agents are doing — the README chart, and what it can't tell you

The README's *How this software was built* section shows a chart of how the agents' pre-commit
reviews go, week by week. This page says what it measures, where the numbers come from, and what
they don't show. It is written by hand; the chart is generated. Nothing rewrites this page.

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

Six slots in two rows. Panels a, b, e (and f) have one point or bar per ISO week (Monday–Sunday,
UTC); c and d have one bar per weekly judge pass ([`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md)), its date on
the x axis:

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
- **c. Real bugs still open at each judge pass, by age.** A *real bug* is one a verify agent called
  `fix` (live) or `decide` (the owner's call), or found already fixed (`record.verify_verdict`'s
  `fixed`, which also reads an older record's dismiss of a landed fix), or a `stranded` bug (commits
  pushed to a PR's branch after it merged). It is *flagged* at the first pass where that was true. Each
  bar stacks the real bugs whose status is `open` in that pass by how long since they were flagged:
  under 1 week, 1–2 weeks, over 2 weeks (14 days or more). Parked, won't-fix and unverified bugs
  aren't in it. Above the bar, *N fixed*: real bugs that pass found gone (or dismissed with their fix
  landed) for the first time.
- **d. Judge tokens per pass**, stacked by stage (verify, sweep, rules, from `run.spend.tokens`),
  cache reads included, the total in millions over the bar. A pass from before token counting gets a
  `*` at the baseline.
- **e. Pre-commit review wait**: per reviewer, the median `duration_s` of the week's clean runs (an
  errored run, mostly a timeout, isn't a wait anyone sat through to a result).
- **f. Reviewer tokens.** The reviewers log their tokens on every `_run` row from #1807 on. Until a
  whole week of those rows exists this slot says when logging began; then it plots the reviewers'
  tokens per week as stacked bars, cache reads included (errored runs count: they spent the tokens),
  with a `*` at the baseline for weeks before logging and the week it began drawn as outlines.
- **The week still running isn't drawn**, as c and d have no pass that hasn't run: a week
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
(`findings-flow.svg`, `scripts/judge/flow_chart.py`), the week by area (`week-by-area.svg`,
`scripts/judge/week_chart.py`) and the numbers behind them (`effectiveness.json`)
from the local log and the judge's records. The weekly judge runs it after
each pass and force-pushes them, as the only commit, to the orphan
[`judge-assets`](https://github.com/schienstockd/cecelia/tree/judge-assets) branch. The README
embeds the SVGs from there, so `main` gets no weekly commits. Operator notes:
[`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md) → *The chart*.
