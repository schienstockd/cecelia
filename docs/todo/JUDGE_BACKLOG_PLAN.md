# Judge redesign — answer findings at commit, keep one list, fix from the top

**Status:** in progress (2026-12-23), approved by the maintainer. Night repair merged (#3274); S1 (#3289), S2 (#3350),
S3 (#3351), S4 (#3353), S5, S6 and S7 built; the open issues cleaned up
([`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md) I4). The cap (D5) was never on and its code was removed on 29 December; whether to have one is the maintainer's decision. Left: S6's four weekly
samples (`judge-rejections`: the first on 31 December).
**Replaces:** this file's earlier plan (reserve a window, queue less, honest count), and the open parts of
[`JUDGE_WORKFLOW_PLAN.md`](../archive/JUDGE_WORKFLOW_PLAN.md) and [`JUDGE_DECIDE_TRIAGE_PLAN.md`](../archive/JUDGE_DECIDE_TRIAGE_PLAN.md).
**Changes:** [`NIGHT_SCHEDULER_PLAN.md`](NIGHT_SCHEDULER_PLAN.md) D2 and D9 (S2).

## Goal

The maintainer can explain the loop in five sentences, and the list of open bugs gets shorter:

1. Every reviewer finding gets an answer before merge: fixed, wrong, minor and dropped, or filed.
2. A commit may only file a wrong result in a file it didn't touch, or, from an unattended fix, one shown to be older than the fix.
3. GitHub issues are the only list: wrong results, or something really hit, with evidence. Each is verified once.
4. The night fixes from the top of the list, and merging the fix closes the issue.
5. A wrong result that ordinary use hits never drops off the list.

## Why (measured 2026-12-23)

Counted by two sessions and a fresh read-only agent from `judge-runs/*.json`, `events.jsonl`,
`auto_fix.jsonl` and GitHub.

- **More comes in than goes out.** About 410 bugs were first verified `fix` or `decide` in the records of
  10 Nov–15 Dec. Nights fixed 39 bugs over 8–21 Dec, about 19 a week; with daytime runs, about 40.
- **The loop feeds itself.** About 140 of them came from `fix-*` branches.
- **The leak is unanswered findings.** Of 77 real `result` bugs (92 with the older
  `result: true` flag, same picture), 54 had no outcome tag at commit, 21 were
  shipped knowingly, 1 dropped, 1 rejected (nothing to fix). The weekly sweep raises no fanout or result
  bug a commit reviewer hadn't raised already.
- **Wrong rejections are not shown to be a problem, nor ruled out.** Of about 200 `false_positive` tags,
  48 have a verdict; the live ones since 10 Nov are test gaps. Most were never fully checked, and D1
  raises the pressure to reject. Hence S6.
- **Agent-found issues can outrun the nights.** 69 were filed 16–23 Dec; by one agent's reading 36 pass D3.

Simulated on the 1, 8 and 15 Dec passes, D2 files 10, 3 and 1 bugs, where the current rule queues 44, 74
and 78. That assumes authors comply.

## Decisions

1. **D1 — Every finding is answered at commit**, `plausible` and `inferred` included:
   `fixed_pre_commit`; `false_positive: <reason citing the code>`; `dropped_no_action: <why it is minor>`;
   or the new `filed: #N`. `shipped_with_finding` is no longer accepted on new commits. Old log rows with
   it stay readable.
2. **D2 — `filed` is for a wrong result in a file the branch didn't touch.** The hook checks the file
   and that the issue number is there. Whether it is a wrong result is the author's claim, which D4 checks.
   A wrong result in a file the branch did touch, whose fix needs the maintainer's decision, is asked before
   the commit; a fix session hands the bug back to them. If they keep it, the tag is
   `dropped_no_action: the maintainer kept it, <why>`.
   *28 December: an unattended fix is limited to its own bug, in every round. It files a similar bug, in any file, once a check on the
   base commit shows it was there before; what isn't shown is its own. One that another open issue, or one declined as not ordinary, lists at that very
   place gets its number; all the others of a fix share one new issue, also with different causes: the exception to
   `ISSUE_FILING_PLAN.md` D3, and one whose issue was fixed is filed anew, not reopened (D7). Verify keeps such an issue while any place is live; when it repeats an
   older issue, all its places move there. See `docs/ai-assist/WEEKLY_JUDGE.md`, A night
   fix's own bug. Other commits keep D2.*
3. **D3 — One list, one admission rule, for every source.** An issue is a wrong result, or something a
   person or agent hit, with the run, log or report as evidence. A *wrong result* is a wrong value, plot,
   exported text or run record that someone would use, whether or not anyone has met it. *Hit* means met while
   using or running something; a case built to check the code is not a hit. `agent-found` refuses a filing with
   neither. Reviews of agent runs and repeated agent errors count as hit. The maintainer's own issues
   are always in. Test gaps are a commit-time check only.
   *Narrowed by [`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md) D1:* a wrong result must also be one that ordinary use hits.
4. **D4 — Verified once, before a fix is tried.** Verify says real or not, and the impact. Not real, or
   neither a wrong result nor hit: closed with the reason. `decide` still goes to the maintainer.
   *Widened by its D7 and D3:* also closed when ordinary use wouldn't hit it and no real run did, and when an older
   open issue on the same file has the same cause: its place goes on that one. The maintainer's own issue, or a
   finding a reviewer reproduced, isn't closed by either answer: not ordinary asks the maintainer, and a repeat stays
   open and names the older issue.
5. **D5 — At most 25 open issues that aren't wrong results.** Over that, the least important are closed
   with the label `declined`. The cap never closes a wrong result, the maintainer's own issue or a user's
   report. A filing that matches a declined issue is noted there and the issue stays closed, unless it now
   shows a wrong result. One declined because ordinary use doesn't hit it comes back only when a real run did.
   *The cap was never on, and its code was removed on 29 December (`ISSUE_FILING_PLAN.md` I4); whether to have one is the
   maintainer's decision. The rest, a filing that matches a declined issue, holds.*
6. **D6 — An audit fixes what it finds in its own PR**, and files only what D3 allows.
7. **D7 — The fix PR closes its issue.** No scheduled re-check. The night's fix of a wrong result is checked
   before it merges, by a test that fails without it and by the maintainer (D9). A session the maintainer
   parked or asked for merges its own PR: parking it is the approval. A bug seen again after its fix reopens
   its issue.
   Failed attempts are noted on the issue; after two it is the maintainer's.
   *Exception: the shared issue of a night fix's older neighbours (D2, 28 December) is always a new one.*
8. **D8 — The fix gets one reserved turn a night.** *Replaced on 2026-12-26 by
   [`NIGHT_SCHEDULER_PLAN.md`](NIGHT_SCHEDULER_PLAN.md) D10: parked work first on weeknights, the fix first from
   Saturday 20:00 to Monday 06:00. Verify's limits stand.* It started at the first limit reset after 20:00, or
   at 00:45 if no reset is known, and never while any session's 5-hour limit still holds. It ends when the fix is
   done, after 5 hours, or at 06:00. No parked session starts during it; running ones carry on, and so does
   a fix still going after its 5 hours, beside the parked work, to 06:00. The 5 hours count from the
   next reset when that comes within 2½ hours of the fix's start, and run out too when no fix can start. The turn is for
   fixing: verify runs in it only when fewer than 20 verified fix sessions wait, and then up to $5 ($15 until 14 January 2027; a night that also
   draws S6's weekly sample can then spend up to $30 on checks before the first fix, accepted for those two weeks).
9. **D9 — Unchanged:** the night's fixes that change results wait for the maintainer's merge; reproduced findings are
   committed as tests; agents act only on issues the maintainer's account wrote; the fence around CI and hooks.
10. **D10 — A scheduled task stays only if it fixes something itself or says something new.** S7 applies it
    to the rules tally, plan post-mortem, coherence counts, fixture requests, architecture gaps, dependency
    fixes and request ledger.

## Steps

One PR each, in this order. Each deletes what it replaces, with its tests, and corrects the docs it
makes wrong.

- **S1 — Commit rule** (D1, D2): `recital.py`, `check_commit_recital.py`, `log.py` (`HANDLED_OUTCOMES`: a filed
  finding isn't swept as a second bug), the charts' and console's outcome legends, the fix brief, root
  `CLAUDE.md`, `FANOUT_AUDIT.md`, `RESULT_REVIEW.md`, `CONVENTION_CHECK.md`.
- **S2 — Reserved turn** (D8): `night.py`, `cron_pass.sh --fix`, `verify.py`. *Which reset* and *how much verify* were
  settled on the night of 23–24 Dec (below). Nothing for pass reruns or re-check budgets. Until S7 removes it, a due
  weekly pass runs after the turn, if it can start by 02:00 (it takes about 4 h). A long turn leaves it no such
  night, so S7 should land before the pass of 29 December. The pass also carries the
  request ledger's recovery of missed PRs, which looks back 14 days: if S7 isn't in by 5 January, that step moves
  to the nightly window first. D8 holds parked sessions back on purpose, so S2 also closes the night
  scheduler plan's kill criterion, which counts how many of them finish by 06:00.
- **S3 — One admission rule** (D3): `agent_found.py`, the fix brief, the PR-description guard, root `CLAUDE.md`.
  The filer states which kind it is on a line of its own, `Wrong result: …` or `Hit: …`, and the issue gets the
  label `wrong-result` or `hit`. Verify's `result` tag is not the test: of the open issues on 24 December, nine
  it had tagged `user`, or not reached yet (#3260), give a wrong value, text or run record (#3135, #3215, #2980,
  #3260, #3309, #3076, #3319, #2971, #3328).
- **S4 — Stop the sweep.** Delete the sweep, the mutation reruns, and the parked, unjudged and unmerged
  states. Keep the stranded-commit check. What reaches the judge only through the sweep today is filed as issues
  instead, in the same change so that no row has two owners: agent-run errors and repeats (`run_findings.py`),
  reviews of runs (`run_reviews.py`) and edited repro tests (`result_review_test_edited`). `pr_leftovers.py` stops
  accepting a bare slug as a pointer, since nothing sweeps it any more. For the filed log rows:
  - The nightly intake files them, and scans for new run reviews itself, since S7 removes the pass that does.
  - One issue per log key, matched on the key: a repeated error's run count grows, so its title can't be the match.
  - A key whose issue was declined stays closed, except a repeated error whose count has doubled. One closed as
    fixed is reopened by a sighting later than the close (D7). An edited repro test is new each time. *Since 27 December
    it is no issue: once its branch merged, verify answers it locally, its answer goes in the local log, and only a wrong
    result that is back is filed. That one keeps D4's rule: only the maintainer closes it. The five filed before stay.*
  - Repeated errors and run reviews keep their own verify rules.
  - A key the newest record already carries as a live bug isn't filed.
  - *As built:* the pass takes the same intake (`agent_found.collect`) until S7 removes it. Verify's `guard` now
    closes the bug and its issue, with what would make it live; an agent run that hits it after that reopens it.
    The digest stays until S5: it keeps the mirror from filing `perf` and `hygiene` bugs. What the record of
    23 December held as unjudged, unmerged or parked isn't carried (98 parked, 67 unmerged, 29 unjudged).
- **S5 — The fixer reads issues** (D4, D5, D7). The cap and the match with declined issues came here from S3:
  until the mirror is gone it reopens its own issues when someone closes them. Then delete the bug records, the issue mirror, the digest and the re-checks.
  Before that, list every possible wrong result in the record of 23 December that has no issue, whatever its
  status there (parked with impact `result`, unmerged `reproduced`, unjudged), check each on main, and file the live ones:
  S4 stopped carrying them. The intake of log rows reads three things off the records, which need a new home: when
  the last sweep ran (a fixed date); which bugs verify closed as `guard` (a label on the issue); and what became
  of the log keys the sweep took in (open, declined, or dismissed at how many runs: written once to the log).
  Move the console, charts and `judge-review` to issues. Old records stay on disk as history. Then go through the open issues once: close the test gaps, the ones already
  fixed on main and the ones D3 refuses, each labelled so it can be found again.
  - *As built:* `scripts/judge/backlog.py` reads the open issues; what must stay off GitHub (verify's whole answer, the
    maintainer's, when a session started) is in `backlog.json` beside the log. Losing it costs verifying again, and the
    maintainer answering again.
  - 172 of the record's bugs that could be wrong results had no issue. Most were answered already, a duplicate, fixed
    on main or minor; 14 were filed (#3354–#3367).
  - The cap was in the code but off until the clean-up had labelled the older issues: before that it
    would close wrong results nobody labelled. It stayed off after it, and its code was removed on
    29 December ([`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md) I4).
  - *Held until the clean-up* (24 to 26 December, asked for with [`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md)): nothing
    unattended wrote to an issue opened before S5 merged, but for a merged fix PR closing its own. Removed after the
    maintainer went through them; every unattended step still goes through `issues.unattended()`.
  - *Only a PR's own `Fixes #N` closes an issue.* On 24 December the old mirror closed two bugs still open, because a
    commit's pasted review named their keys. No step matches keys or numbers in commits any more, and verify takes no
    mention as evidence of a fix. GitHub's own closing words are a second way in: they are taken out of the recital body
    and of what an unattended session writes (`public_text.quiet_closing`), not out of an interactive session's own text.
  - The nights skip missing tests (`tv-…`) and leave their issues as they are, for good (D3). One night before S5 they were 7 of the 12 bugs worked.
  - A question for the maintainer stays a label (`decide`). One of the maintainer's own issues joins with the label
    `bug`, and is never closed by an answer of verify's: it asks instead.
  - The findings-flow chart is gone: it was drawn from the bug records. The weekly chart's issue panel counts the
    issues instead.
  - A stranded commit is an issue labelled `decide`, not a bug record; it closes itself once landed or deleted. No
    agent verifies or fixes it.
  - *Departs from D8:* up to D8's nightly amount of issues labelled wrong results are verified whatever waits (since D10, several runs a weekend and none on a busy weeknight); only the others
    wait while 20 verified fix sessions do. On 24 December 54 waited, so a new wrong result would have waited for
    weeks, behind lesser fixes.
  - D4's *just before a fix* is the step before the fixes in the same turn, not one call per fix.
- **S6 — Check the rejections.** Weekly for four weeks from S1's merge, verify 15 random fanout and result
  findings tagged `false_positive` or `dropped_no_action` (test-value and plan findings aren't code bugs).
  Ones tagged *left out of this commit, waits for the maintainer* (what `park.RULES` tells a parked session to
  write) are open decisions: listed, neither sampled nor counted as rejections, unless
  the code they name reached `main`: then an ordinary rejection.
  Ones tagged *the maintainer kept it* are listed for the maintainer to confirm, not sampled; one they
  disown counts as a wrong rejection and is filed. What a night fix's script dropped as older by rule (a `base_check` row with
  `dropped`) is no author's rejection either: neither sampled nor counted (28 December); those rows are the place to check them. Build it with S1's merge in mind: it must run in the first
  week.
  It starts from the nightly fix window, not the weekly pass, which S7 removes. The script and its trigger go
  when the four weeks are over.
- **S7 — Fewer scheduled tasks** (D10), after S5:
  - *Rules tally:* 4 of the last 5 passes proposed tightening the discovery-step rule. Use those findings once
    to extend the write-time reuse check (`REUSE_RULES`), with the shapes that recur and match with few false
    hits; name the ones that can't be. Then stop the tally and its rules PR. The findings stay logged, so one
    on-demand command stays if it is little code.
  - *Plan post-mortem:* removed. Plan review stays, and `PLAN_REVIEW.md` stops saying the judge checks it later.
  - *Coherence counts:* monthly, and reported only when a count is up by at least 3 and 10% on the last month's.
  - *Fixture requests:* on demand. No scheduled matching or cutting; the manual commands and the cuts already
    staged stay.
  - *Architecture gaps* (`judge-gaps`): removed. The ratchet that stops the list growing stays.
  - *Dependency fixes* (`judge-deps`): stay in the fix window, silent when nothing is red.
  - *Request ledger:* monthly. Today a run offers at most 60 entries (`MAX_ENTRIES`) and the rest wait, so the
    cap must go. The recovery of PRs the guard missed becomes its own weekly step in
    the nightly window, run whether or not a ledger PR is open: it reads transcripts, which are deleted after
    30 days. A monthly PR is long (296 entries for November).
  - *The weekly pass:* nothing is left in it. Its service, its branch and overdue logic in `night.py`, the
    limit reruns and its console warnings go. The weekly chart goes too unless it still has something true to show.
  - *As built:* four shapes joined `REUSE_RULES` (`object_dir`, `path_containment`, `text_query`, `icon_button`);
    the ones a pattern can't catch are listed in [`MAINTAINABILITY_ENFORCEMENT_PLAN.md`](MAINTAINABILITY_ENFORCEMENT_PLAN.md).
    `pixi run judge-rules` is the on-demand tally. A coherence jump shows in `recital-console` for 7 days. The
    ledger step runs first in the fix window: plain code, one PR a calendar month, recovery every 7 days. The
    weekly chart stays: every panel still counts something that is logged, and it costs nothing. The figure's column of
    bugs the pass found per 10 PRs is gone from the images, and its numbers stay in the CSV to 23 December. The
    last pass's plan lessons are a `docs/TODO.md` item. Nothing opens a PR for
    `docs/ai-assist/EFFECTIVENESS.md` any more; `pixi run audit-rollup` writes it by hand.

**What the night of 23–24 Dec showed (S2).** Read from the night journal, the `cron/` logs and the limit
refusals in the transcripts (`quotaLimits.resetsAt`):

- One limit was refused before the night (at 16:14, lifting 19:10) and the next at 01:24, lifting 05:10. So
  the window between opened at 00:10, and nothing was refused in the four hours before it: a rule that waits
  to *see* a limit would have fallen back to 00:45. By then seven parked sessions, started at 00:15 and 00:30, were on
  the fresh window, and it was spent 40 minutes later.
- Resets follow each other every 5 hours while the seat is in use. Of the 56 pairs of consecutive resets since
  23 November that were about one window apart, 50 were exactly 5 h and 6 were 10 to 110 minutes more, never less. So the
  turn starts at the reset worked out from the last one known, up to two windows back (`night.turn_start`).
  When the seat was idle the real window opened later, so the fix starts partway into one. If less
  than half a turn was left in it, the 5 hours count from its reset (`night.turn_ends`).
- The fix window spent its first 29 minutes and $18.23 on verifying 76 bugs. 66 fix sessions then
  waited; it ran one, and hit the limit about 10 minutes into it. The most fix sessions one night
  has run since December began is 19 (5 Dec, counted by PR), hence *fewer than 20*. A new issue waits unverified until then, unless it is a wrong result (S5).

Not known until it has run: how many sessions a whole turn buys. The nearest case is 21 Dec, started at 02:15,
just after a limit lifted, with no parked session running: 5 sessions started, one after the other, in the
three hours until the limit hit. The kill criterion's report counts it.

**Order of merging.** The judge's checkout follows `main`, so S2–S7 merge only after the pass of 23–24 Dec has
written its record. That pass is the last full sweep, and its open issues are what S5 goes through.

**Docs.** `WEEKLY_JUDGE.md` is rewritten around the five sentences. Everything else that describes the loop
follows it: `DEV.md`, `GOVERNANCE_INDEX.md`, `EFFECTIVENESS_METHODOLOGY.md`, `PLAN_REVIEW.md`,
`inventory/PYTHON.md`, the plan index and sibling plans' status lines, README and its findings figure, `findings_flow.svg`, the recital
poster (#3277), `pixi.toml` task descriptions, the systemd README.

## Costs

- About 11–35 real but lesser bugs a pass, in files the change didn't touch, are dropped.
- Commits use more of the allocation: about 43 branches a week leave something unanswered today. Fewer fix
  sessions should make up for it. Not measured.

## Kill criterion

S6's four weeks, reviewed by 31 January 2027. **Two or more live wrong results (D3; verify's `wrong_result`) among the 60**
mean authors reject wrongly: a sweep that files only wrong results comes back. Fewer than 60 checked by then is itself a result:
extend, don't conclude.

Also reported then: open issues against 23 December, wrong results among them, recital rounds per branch
before and after S1 (median 2, 90th percentile 6, since 24 November), and what S2's turn buys: fix sessions a
night (rows with `tokens` in `auto_fix.jsonl`, 20:00 to 06:00, nights with none included) against 3, 0, 13, 0, 3, 5, 0, 0
and 0 on 15–23 Dec (17 Dec was a run started by hand that morning; on 22 Dec another pass held the lock all
night), and how many nights a parked session waited past 06:00. Since D10 (26 December)
count fix sessions a week instead, Sunday by day included: a weeknight without any is by design. Count the two weeks
from 31 December to 14 January 2027 apart, Thursday to Thursday: verify had three times its amount.
