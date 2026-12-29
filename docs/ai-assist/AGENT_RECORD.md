# How the agents are doing — the charts, and what they can't tell you

The README's *How this software was built* section links here. This page shows what the
agents did in the last week, where their pre-commit review findings go, and how those reviews go
week by week, then says what the charts
measure, where the numbers come from, and what they don't show. It is written by hand; the charts
are generated. Nothing rewrites this page.

## Week by week, by area

Every week, for each area of the code: its share of the prompts typed in the sessions behind its PRs
and of the PRs from the maintainer's asks, and the PRs merged (by who started them). Before 9 November
2026 who started a PR and the prompts weren't recorded.

<p align="center"><img src="https://raw.githubusercontent.com/schienstockd/cecelia/judge-assets/week-by-area.svg" alt="Where the maintainer's prompts went, one row per area of the code, sorted by share of prompts: the area's share of each recorded week's prompts as a shaded table of the last eight weeks (faint where under five prompts), its share over the last four whole weeks (dev process against the maintainer's ceiling where set, marked when over), the PRs merged each of the last 26 weeks stacked by who started them (the maintainer's ask, a judge brief the maintainer launched, the judge's unattended auto-fix, no recorded ask, or before the request store began). The counts are in effort-by-week-area.csv and effectiveness.json on the judge-assets branch." width="100%"></p>

## Where the findings go

<p align="center"><img src="../../frontend/public/readme-findings.svg" alt="Where a reviewer finding goes, in three stages. 1, at the commit: up to four reviewer agents (fan-out, convention, result, plan) read the change, and no commit lands until every finding has an answer: fixed, wrong, minor, or filed. The first three end there; filed is for a wrong result in a file the change doesn't touch. 2, on the list: a filed finding is a GitHub issue, beside wrong results ordinary use gives and defects a run hit. An agent verifies it once: closed with the reason, a question for the maintainer, or real. 3, at night: a session fixes a real one, recital reads the fix too, and merging its PR closes the issue. The maintainer answers the questions, takes over fixes the night gave up on, and merges those that change a result or the screen." width="100%"></p>

A finding answered *wrong* or *minor* ends there too: that is the agent's own call, and only a weekly
sample is checked again, until late January 2027.
The defects a real run hit include errors from their unattended runs, and runs the
maintainer reviewed as bad. Until 24 December 2026 a weekly bug check also re-read every finding that
wasn't fixed.

The terms: *confirmed* and *plausible* are the fan-out reviewer's sure and
unsure calls. The result review's *reproduced* finding ran something that shows the wrong result;
*inferred* was read from the code only. All four have to be answered before commit. The issue of a
reproduced one can only be closed by its fix or the maintainer, not by an agent.

Week by week, in the same stages:

<p align="center"><img src="https://raw.githubusercontent.com/schienstockd/cecelia/judge-assets/effectiveness.svg" alt="Weekly chart in the same stages, seven panels. At the commit: changes reviewed and PRs merged; how the findings were answered, as shares; the share fixed before commit, by reviewer; the median wait for each reviewer. On the list and at night: the issues opened and closed, with how many were still open; the bugs fix sessions took, by outcome, with the share fixed. What it costs: tokens, each reviewer's, the fix sessions' and the judge's. Dotted rules mark changes to the process, named beside the last panel. The week still running isn't drawn; a hollow point or bar with an asterisk is a week only partly logged or under 10 sessions. No trend fitted; the numbers are in the image description and in effectiveness.json on the judge-assets branch." width="100%"></p>

The chart is redrawn every week; what it counts and what it can't tell you follows.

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

The weekly chart (`effectiveness.svg`) has seven panels under the stages of the figure above it, with one point or bar per ISO week (Monday–Sunday,
UTC). Numbered dotted rules mark changes to the process (`chart.EVENTS`, a
closed list), the list beside panel g saying what each was; b has none:

- **a. Changes reviewed and PRs merged.** A change reviewed is one branch + parent commit a recital
  reviewed. Running recital again on the same change counts once; a reviewer that errored counts
  none. PRs merged counts merge and squash commits on `main` (`git log --first-parent`) beside it:
  a PR usually carries more than one reviewed change.
- **b. How the findings were answered**: the week's findings by their latest logged outcome, as shares, their number on
  top. Each finding counts once, in the week it was first raised. *Wrong or minor* sums false positives and dropped
  ones; *shipped* (knowingly) was an answer until 23 December 2026; *no answer* has no outcome logged: from before the
  hook required one, or on a change that hasn't been committed.
- **c. Fixed before commit, by reviewer**: *fixed*'s share in b, one line per reviewer (fan-out audit, convention check,
  result review, plan review; the legends use the short names).
- **d. Wait for a review**: per reviewer, the median `duration_s` of the week's clean runs (an
  errored run, mostly a timeout, isn't a wait anyone sat through to a result).
- **e. Issues opened and closed.** GitHub issues agents or the judge filed ([`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md)):
  opened in the week, and beside it closed, as fixed or without a fix. On top, how many were still open on
  Sunday. By today's labels and last close: one reopened since counts as open all along. Until 24 December
  2026 (rule 4) they mirrored the weekly judge's list, for most of that time at most 20 new ones a pass, so the two
  sides of the rule don't compare; many of the closings in its week were the clean-up of older issues. Issues labelled
  `test-gap` and the maintainer's own aren't in it.
- **f. Bugs the fix sessions took** (`judge-review --auto`, `auto_fix.jsonl`), each once a week, by its last outcome in
  it: fixed (a green PR, or the fix already on main), handed back to the maintainer (`left`), not
  real or expired. A failed session, or a stop a later night goes on from, isn't an outcome yet. On top, the share fixed.
- **g. Tokens**: each reviewer's, from the `_run` rows (#1807 on; errored runs count: they
  spent the tokens); the fix sessions', one keyless `auto_fix.jsonl` row per
  session with all its calls summed (fix, recap, recital rounds, CI rounds, resumes after a usage
  limit), in the week it ended; and the judge's: verify's each night (and the weekly pass's stages, until December 2026). Cache reads included. Until a whole week of reviewer rows exists this slot says when logging
  began; weeks before it get a `*`, the week it began is drawn as outlines. The note beside it says when the
  fix sessions began logging; weeks before that lack their share. The `judge-deps`
  sessions log none.
- **The week still running isn't drawn**: a week
  appears once it ends on Sunday (the Monday timer redraws it then). It's in `effectiveness.json`.
  The header's *Since*, *Data through* at the bottom and its session count cover the same drawn span.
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
  outcome, not that the outcome is true. Nothing re-checks an answer (until 24 December 2026 the weekly
  judge re-read the ones that weren't fixed).
- **Silent misses aren't here.** A bug neither reviewer raised doesn't appear anywhere. A falling
  finding rate can mean cleaner code or blinder reviewers.
- **No causal claims.** A rule edited one week and fewer findings the next is a coincidence until
  shown otherwise; the chart puts them side by side and leaves it there.
- **One maintainer, one codebase.** These are this project's sessions, not a benchmark.

## What is published

Aggregates only: counts per week. No finding text, file path,
branch, session id or uid leaves the machine. Every label in the image is fixed text or a number.

## Where it lives

`pixi run effectiveness-chart` (`scripts/judge/chart.py`) renders the weekly SVG, the effort timeline by area (`week-by-area.svg`,
`scripts/judge/week_chart.py`) and the numbers behind them (`effectiveness.json`)
from the local log and the judge's issues. A timer runs it every Monday
and force-pushes them, as the only commit, to the orphan
[`judge-assets`](https://github.com/schienstockd/cecelia/tree/judge-assets) branch. This page
embeds the SVGs from there, so `main` gets no weekly commits. Operator notes:
[`WEEKLY_JUDGE.md`](WEEKLY_JUDGE.md) → *The chart*.
