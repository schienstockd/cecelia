# Fewer, shorter issues — file what ordinary use hits, one issue per cause

**Status:** approved by the maintainer (2026-12-24). I1–I4 done; the *Check* below is left. As built: *The list* in
[`WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md). Comes after S5 of [`JUDGE_BACKLOG_PLAN.md`](JUDGE_BACKLOG_PLAN.md) and before its clean-up of the open issues.
**Changes there:** D3 (what may be filed), D4 (what verify closes), sentence 5, and what S6 reports.
**Picks up:** pooling by root cause, proposed in [`JUDGE_WORKFLOW_PLAN.md`](../archive/JUDGE_WORKFLOW_PLAN.md) Part 4 and not built.

## Goal

The list holds things worth fixing, each readable in ten seconds, and one session can clear a whole area.

![Before and after: how something found gets onto the list, and how the night picks from it](issue_filing_figures/before_after.svg)

## What the last 200 issues show

All judge and agent issues from #2975 to #3367, filed 15–23 December 2026. Five agents judged about 47 each against one
rubric; eight issues went to all five. On six of the eight they agreed whether it was worth filing; the other two were a
duplicate and a documented limit. They are the same model with the same rubric, so agreement is not proof.

| Filed by | Issues | Own issue | Belongs with others | Not worth filing |
|---|---|---|---|---|
| Weekly judge: reviewer leftovers and one repeated agent error | 59 | 3 | 23 | 33 |
| Weekly judge: missing tests | 33 | 0 | 0 | 33 |
| Agents, methods audits included | 108 | 44 | 35 | 27 (and 2 for the maintainer) |

- **93 of 200 should not have been filed.** 33 were missing tests for code that is right. The rest were mostly built
  cases (undo twice then redo twice, an axis in furlongs), repeats of an open issue, or details of our own tools.
- **22 were met in a real run.** 19 of those were worth it. But *met* can't be the test: 33 of the 47 that deserved
  their own issue were found by reading or testing the code, e.g. #3340 (default track measures read about 21% low).
  What separates them is whether ordinary use hits it.
- **The same bug is filed again.** #3246 = #3333; #3129 = #3327; #2973 = #2985 = #3313; #3282 = #3322 = #3329. The filing
  script matches an open issue by exact title only.
- **They are long.** Median 209 words. The 105 worth keeping were rewritten in 43 on average, from 199. What went:
  where it came from (126 issues), evidence listings (108), the quoted reviewer finding (91), the same thing said twice (74).

**What we got wrong**

1. Nothing asked "who would hit it?". The filing rule at the time didn't, and D3, which isn't live yet, doesn't either:
   it would have refused the 33 missing tests and some of the other 60 (not counted), but a built case with a wrong
   result passes it.
2. Every leftover became an issue of its own, and nobody looked for the one already there.
3. Audits and reviews were counted by what they found. Filing was free, so small things were filed instead of fixed.
4. The issue was used as the archive. The evidence belongs in the local log.

**Not the reviewers.** Since 24 November authors fixed 365 of 448 fanout findings and 157 of 194 result findings before
the commit. Reviewers keep their job; whether each of those fixes was worth making isn't measured.

## Decisions

1. **D1 — Ordinary use.** An issue is something a real run hit, or a wrong result that ordinary settings, data and steps
   give. The filer writes D3's evidence line, `Wrong result:` or `Hit: <the run>`, and with `Wrong result:` a second one,
   `Who hits it: <the setting, data and steps>`. A supported setting that isn't the default counts when its result is
   silently wrong. A chain of unlikely steps, a synthetic input nobody has, or a documented limit doesn't. Sentence 5
   becomes: *a wrong result that ordinary use hits never drops off the list.*
2. **D2 — Fix it before filing it.** A small defect that changes no result is fixed in the PR that found it, or dropped.
   Audits already do this (JUDGE_BACKLOG_PLAN D6). Filing is for what needs its own PR or the maintainer's answer.
3. **D3 — One issue per cause.** Before filing, the script prints the open issues on the same file or area. The filer
   either adds a site to one of them (`--add-to N`) or says it is a new cause (`--new-cause`). An added site goes in the
   issue's text, not a comment, and the issue is verified again. The fix PR closes it only when every site is fixed.
   *Exception (28 December): the older bugs one night fix sets aside go into one issue (JUDGE_BACKLOG_PLAN D2).*
4. **D4 — Sixty words.** Title: what goes wrong, in plain words. Then where, who hits it, and the fix if known. The script refuses
   more than 60 words, plus 20 for each added site. Evidence goes to the local log under the issue's number, where verify and the fixer read it.
   Verify's comment has the same limit.
   *Added 28 December:* a new filing links each place to its line at a commit on main: the one the filer's branch is based on,
   when the branch didn't add or change that line, or the one verify read, when its evidence names exactly that line. The number is
   the line's on main; for an older bug a night fix sets aside, it is taken from the diff the review read (`older.before_fix`),
   as the fix goes on changing its files, and one that only a review of another diff showed, with no check logged then, gets no link. A defect the fix agent reports itself gets a link only when its file is unchanged. Otherwise, and for any agent run's error, it stays plain and says `(line may differ on main)` (`agent_found.place`). A merged repeat
   keeps its links, and gains one where verify names the line. The open issues
   marked so were linked on 31 December; the older ones without a mark aren't yet: the maintainer reads the list of edits first.
5. **D5 — Areas are the pools.** The script sets one `area:` label from the issue's file, using the table the weekly chart
   already has (`RULES` in `cecelia.effectiveness.areas`, 11 areas), split finer where the open issues need it: AF
   correction, drift, tissue detection, spatial analysis. One table, so the two can't disagree. A file no rule matches gets `area: other`; today that
   includes `correction_utils.py` and `smooth_utils.py`, so those get rules first. A fix session takes one area, up to 8 issues,
   and looks for a shared cause first. Fixes that change results go in a PR of their own, so the others don't wait for the
   maintainer. No parent issues or checklists: a half-finished one can't be closed by a PR.
6. **D6 — Our own tools:** filed only when it broke a real night, commit or score. An agent run's call that a tool refused, naming
   the valid options, is the tool working: not filed unless a second run makes the same mistake (added 25 December).
7. **D7 — Verify asks the same question.** Real, but nobody would hit it: closed as `declined`, with the reason in one line.
8. **D8 — Reviewers say who hits it.** The result and fanout reviewers add the setting, data and steps to each finding.
   A finding without them may be dropped with *nobody hits this* as the reason. Missing tests stay a commit-time check
   and are never filed.

**Example** (#3333, 359 words today):

> **AF correction can miss bleedthrough in the later part of a frame**
> `python/cecelia/utils/correction_utils.py:2259`
> Wrong result: a leak in the part that isn't read stays in the image.
> Who hits it: any frame of one to two times the sample size, e.g. one 15×512×512 stack or a 10-frame 512×512 movie.
> Fix: spread the samples over the whole frame.

## Steps

- **I1 — Filing** (D1–D4, D6): `agent_found.py`, the filing rule in root `CLAUDE.md`, the fix brief, `WEEKLY_JUDGE.md`,
  the README figure and recital poster where they say what is filed. Every script
  that files (`agent_found.py` for agent-run errors and edited tests (the tests until 27 December, now asked locally), `rejections.py`, `backlog.py` for stranded commits,
  `auto_fix.py` `file_tags` and `file_found`) passes a title, the place and one sentence, and puts the full finding in the
  log. It may leave out `Who hits it:` and whether the cause is new: verify answers both, comparing with the open issues on
  the same file (the same area once I3 is in). It merges a repeat only into the older issue, after checking that one is
  still open. Stranded commits are exempt: verify never sees them. `file_tags` still stops the session when it can't file,
  so no wrong result is lost; its filings are never refused for wording or length.
- **I2 — Verify and reviewers** (D7, D8): `verify.py`'s question and comment; the two reviewer prompts; the answers
  scripts leave open. S6 keeps its
  definition and its kill criterion for all four weeks, and reports beside them how many ordinary use would hit.
- **I3 — Areas** (D5): the shared area table and labels, `review.bundles` by area instead of by file, `auto_fix.py` opening
  a second PR for result-changing fixes (it opens one per session today), one line per area in `judge-review`. The specific rules (AF, drift)
  come first in the table, since `cleanupImages/` matches *Images & import*. Before it merges, compare the table's areas
  with the audit's own groups for the 75 kept issues, and read every mismatch. An issue with no file gets `area: other`. The table
  outlives the weekly chart if S7 removes that. *As built:* a session still opens one PR. Issues whose PR would wait
  for the maintainer (`backlog.merges_alone`) get a session of their own instead. So a cause they share with others is
  looked for twice, and two PRs on one file can conflict. Before filing, the script lists the open issues on the same file
  or with a like title; verify compares with the whole area. Against the audit's groups: AF, drift, smoothing and tissue
  agree; two methods-text issues (#3260, #2980) and a few about agent tools go by their file to another area.
  *Spatial analysis* came with I4, for 11 of the kept issues; its files count as *Populations & clusters* on the weekly chart
  (most were *Plots & board* before), so past weeks are redrawn once.
- **I4 — Clean-up.** Replaces S5's. Of the 126 still open: close 51, relabel and shorten 75, merge those with one cause
  (about 60 left). The 11 open issues older than #2975 get the same rubric, and so does anything filed since. Nothing closes until the maintainer has approved the list.
  Then S5's cap of 25 issues that aren't wrong results goes on.
  A weekly-judge issue that gets a plain title keeps its key in the footer (`Judge key: …`), or the nights forget what they tried.
  Closed ones keep the label `declined`, so they can be found and reopened.
  *As done (26 December):* 159 open issues checked against the list the maintainer approved. 71 closed, 4 of them into the
  issue with the same cause. 92 kept, 4 of those
  reopened after an accidental closing, all shortened and labelled. That is more than the 60 expected, as only true
  repeats were merged: issues to fix together stay apart, and share an area. 65 are wrong results and 27 count towards
  the cap, so 25 would close two the maintainer had just chosen to keep. It never went on, and its unused code was
  removed on 29 December. Whether to have one is the maintainer's decision, on the number of open issues that aren't
  wrong results (27 here) at the two-week count, about 8 January 2027; it is built then if so. The kept ones are open to verify like any other: it
  reads the code, so it may still close one (JUDGE_BACKLOG_PLAN D4), and one it finds outside ordinary use (D7 here).

I1 and I2 are one PR: scripts leave questions open that only I2's verify answers. I3 follows. I4 needs both.

## Costs

- A wrong result that only unusual data hits is no longer tracked. 18 of the 51 to close are of that kind, by the
  agents' reading. The closed issues and the log keep them.
- "Ordinary" is a judgement. The filer makes it, verify checks it, and the check below measures it.
- **The rule alone may not be enough.** Of the 108 issues agents filed in these nine days, 79 pass it: about 60 a week, against about 40
  fixed. D2 and D3 have to bring that down. By how much isn't known.

## Check

Judge the first 40 issues agents file with `pixi run agent-found` after I1 merges (not the ones scripts file, which the
baseline leaves out) with the same rubric, blind to who filed them. Wait for all 40: with
fewer, the cut-offs below miss a rule that does nothing. Before the rule, 25% of agents' issues weren't worth filing and
32% belonged with others. If nothing changed, each cut-off is reached at least 95% of the time:

- **6 or more not worth filing:** no clear improvement from D1. That also happens in about 4 of 10 samples if the share
  only halved, so read who filed them and why before changing the rule.
- **8 or more that belonged with others:** the same for D3.

Separately, every two weeks from I1, count filed against closed **by a merged fix**. Clean-up, merged repeats and `declined` don't
count. More filed than fixed: filing is still too cheap, and audits pause until the list shrinks. The first count also
gives the maintainer the number of open issues that aren't wrong results (27 on 26 December), to decide on a cap (I4).
