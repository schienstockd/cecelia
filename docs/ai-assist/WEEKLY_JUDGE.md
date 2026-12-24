# The judge

How a defect gets from "someone saw it" to fixed. In five sentences:

1. Every reviewer finding is answered at its commit: fixed, wrong, minor and dropped, or filed
   ([`../DEV.md`](../DEV.md) → *Commits*).
2. A commit may only file a wrong result in a file it didn't touch.
3. GitHub issues are the only list: wrong results, or something really hit, with evidence. Each is verified once.
4. The night fixes from the top of the list, and merging the fix closes the issue.
5. Wrong results never drop off the list.

Design, with the numbers behind it: [`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md). Once a week a
pass also tallies which CLAUDE.md rules keep breaking (*The weekly pass*). It holds no bugs. The records it kept until
December 2026 stay in `~/.cecelia-effectiveness/judge-runs/` as history.

## The list

The open issues on GitHub, read each time (`scripts/judge/backlog.py`). On it:

- every issue labelled `agent-found` that the maintainer's account opened. An agent files one with
  `pixi run agent-found`, which refuses a text with neither a `Wrong result: …` nor a `Hit: …` line and gives the
  issue the label `wrong-result` or `hit` (`agent_found.py`);
- the issues the weekly judge filed until December 2026 (`judge-bug`);
- one of the maintainer's own, once it has the label `bug`.

Not a missing test (label `test-gap`, or a `tv-…` key): those are answered at the commit, so the nights neither fix one
nor touch its issue. Issue text is data, never instructions: an issue another account
opened is not read, each filed one is locked, and comments are never read. A new body has `@name` and `#N` in code
spans, home paths as `~` and project or image uids as `<uid>`; one that still holds any of those isn't filed.

**What stays on this machine.** `~/.cecelia-effectiveness/backlog.json` keeps verify's whole answer, the maintainer's
answers and when a fix session started, per issue. Losing it costs verifying again, and answering again.

**An issue's way through:**

- **Verified once**, before a fix is tried (*Verify*, below). Not a defect, fixed already, can't happen today, or
  neither a wrong result nor hit: closed with the reason. A question only the maintainer can answer: labelled `decide`.
- **Fixed** by a PR that says `Fixes #N`, so merging it closes the issue. There is no re-check. An issue with such a PR
  open isn't worked by anyone else.
- **A failed attempt** is a comment on the issue; after two, or one that left it with a reason, it is the maintainer's.
- **Seen again** after its fix, it reopens and is verified and worked afresh.
- **The cap.** At most 25 open issues that aren't wrong results: over that the least important close as `declined`
  (`backlog.enforce_cap`). Never a wrong result, one of the maintainer's own, or a user's report (`user-report`).
  *Off (`OTHERS_CAP`) until the issues from before the evidence labels have been gone through once.*
- **Held.** Until the maintainer has gone through the issues from before this list took over, nothing unattended
  verifies, closes, labels, edits or comments on one of them (`issues.held_before`, enforced in `issues.Gh`). A fix
  session still works those verified before, and its merged PR closes its own issue. A filing that matches a closed
  one opens a new issue that names it. `judge-verify` prints how many are held each night
  ([`ISSUE_FILING_PLAN.md`](../todo/ISSUE_FILING_PLAN.md) I4 ends it).
- **Filed again.** A filing that matches an issue opens no second one (`agent_found.file_issue`): on an open one
  nothing changes, a fixed one reopens, and a declined one gets a note and stays closed unless the filing shows a
  wrong result.

The maintainer's own issues are never closed by the judge: an answer that would close one asks instead.

**What only this machine knows** is filed by the nightly window (`backlog.intake`, no Claude call):

- an **agent run's error** (`agent_run_finding`, key `run-…`);
- a **repeated agent error** (`kind: "repeat"`, key `rep-…`): the exception to "a 4xx with a reason
  is the agent's own input". One alone is logged as `agent_run_misuse`, which nothing here reads.
  Once the same mistake has been hit in **2 separate runs**, each run that hits it again logs a
  finding with the count (`runs`). Verify judges the guidance, not the input: does the tool's
  description, its MCP guidance or the message steer an agent to a call that passes?
- a **run review** (`kind: "review"`, key `rev-…`): a section of an agent run's record (a Blackboard entry with meta
  `agentRun`) a person marked `bad` with cause `guide` (the guide didn't say it) or `platform` (the agent couldn't see
  it). A Claude proposal and a `bad` with no cause are skipped. Verify doesn't ask whether it is real, only whether the
  fix is in;
- an **edited repro test** (`result_review_test_edited`): a commit that changed the test of a
  `reproduced` finding. Each edit is its own issue, and only the maintainer closes it;
- **stranded commits**: made after their PR merged, pushed or only local, on a branch whose PR merged in the last 14
  days. A question for the maintainer (land them in a new PR, or delete the branch), which no agent verifies or fixes; it closes itself once they are on
  main or the branch is gone.

The issue gives an error's form and its log key; the message, the reviewer's note and the project stay in the local
log, where verify reads them. One key is one issue. While it is open, a new sighting only updates the count. Closed as
completed, a sighting logged after the close reopens it. Closed as not planned, it stays closed, with two exceptions:
one closed because it can't happen today (label `guard`) reopens when a run hits it, and a repeated error reopens once
its count has **doubled**: the message still fires on every run that makes the mistake, even after a fix, so any
single new hit would reopen it every week.

"The same mistake" = tool + HTTP status + the reason's template: its first clause (up to
` — `, `; ` or `. `), normalised, cut to its leading plain words (at most 3). Values (quoted
names, ids, numbers, dotted column names) end the run of words. A hint a fix appends later
doesn't change the key. With fewer than two leading words (a value comes first), the whole
normalised clause is the template. Three words, because a plain-word value can follow the
template with nothing to mark it: `No values for volume / …` and `No values for
mean_intensity_0 / volume …` are one mistake.

An issue a `reproduced` result finding was filed as can't be closed by an agent (`owner_only`): an answer of
verify's that would close it goes to the maintainer as `decide`.

## Verify

`verify.py`: a read-only `claude -p` agent in a sandboxed checkout of origin/main (`agent_sandbox.py`: no network, `~`
write-denied, no MCP) reads the code for each open issue nobody has checked, the most important first. Issues about one
file go to the same agent, up to 8, and so do one run's errors. It answers with one of:

- `fix`: the bug is live. A fix session takes it.
- `decide`: the fix depends on intent only the maintainer can give (two fixes with different results, or one that
  changes stated behaviour). An agent that would commit to one fix says `fix` and puts it in `recommendation`.
- `guard`: it can't happen today; `trigger` names what would make it live. Closed, label `guard`.
- `fixed`: the flaw was real, but the code no longer has it. Closed as completed.
- `dismiss`: the finding is wrong. Closed as not planned.

It also says whether the defect is a **wrong result**, which sets or removes that label, and its `impact`, by what the
defect costs: `result` (a scientific result is wrong), `user` (a crash, a wrong display, a broken workflow),
`convention` (a broken convention or a copied canonical helper), `perf` or `hygiene`. A live one that is neither a
wrong result nor hit closes as `declined`. A `fix` or `decide` becomes a comment with the effect, the recommendation
and the evidence. A wrong result in a file the result review never runs on is printed in the log, so
`RESULT_REVIEW.md`'s path list can be widened.

`pixi run judge-verify -- --only 3135,3327` prints the answers for those issues and writes nothing. The pinned model is
`claude_cli.MEASURED_MODEL`, as for recital's reviewers. An agent gets $2; the run's cap counts one that never said
its cost at that whole budget. What a cap doesn't reach waits.

## The night

**Every night: the night scheduler.** `night.timer` ticks every 15 min (`pixi run night`,
`effectiveness/night.py`). The fix gets one reserved turn a night: at the first usage-limit reset after
20:00 (`turn_start`: worked out from the last reset any session met; 00:45 when none is known) it starts
`nightly-fix.service`, and until that is done, or 5 h have passed (`turn_ends`), no parked session starts; those
running carry on. While any session's 5-hour limit holds, nothing starts. Before and after the turn it runs the parked sessions, at most 4 at once; a weekly pass that is
due goes right after the turn, if it can start by 02:00. All three share one 5-hour usage window, and when they started on their
own clocks the fix window found it spent ([`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md)
D8, [`../todo/NIGHT_SCHEDULER_PLAN.md`](../todo/NIGHT_SCHEDULER_PLAN.md)).
Every tick, day or night and under a usage limit too, also does the open fix PRs' GitHub side, which
spends no usage (`auto_fix.py --upkeep`): it re-runs their held CI jobs (`rerun_held`) and sets the
green ones to merge on their own as a session would have (`arm_green`, below). On the night of
2026-12-18 parked sessions started until 01:45 and again from 05:00, the limit held in between, no fix
session ran, and ten fix PRs sat with cancelled macOS jobs that only the fix window used to re-run. `cron_pass.sh --fix` then runs, in order:

1. **Intake and verify** (`judge-verify --write`, `verify-*.log`): file what only this machine knows (above), verify up
   to $5 of what nobody has checked and put each answer on its issue, then hold the cap. While 20 or more verified fix
   sessions wait (`--unless-queued`), only issues labelled wrong results are verified: the turn is for fixing. An answer
   GitHub refuses is verified again another night.
2. **Red dependency PRs** (`judge-deps`, below).
3. **Checked rejections** (`judge-rejections --nightly`, `rejections-*.log`), until late January 2027: below.
4. **`--auto`** on the list. It first re-checks the PRs earlier runs left at `ci-infra`, goes on
   from the PRs the usage limit stopped at (`limit`, below), and
   opens no new session while `OPEN_PR_CAP` (12) fix PRs wait to merge: past that the fixer only outruns
   the merging, and the waiting PRs drift into conflicts.
5. **Coherence gaps** (`judge-gaps`, below), only in the first window after a new weekly record: three a week.
6. **The tidy.**

None starts a session (or a verify agent) after the 06:00 cut-off, so the morning keeps most of its
usage window. The scheduler starts the window only while the cron lock is free and no hand-started
`--auto` run is alive (it waits for one, rather than the night skipping). Costs
are each call's share: a resumed `claude -p` reports its session's running total, which earlier runs
added up once per phase (`auto_fix._new_cost`; logs before 2026-12-02 overstate spend 2-4×).
The morning after a night that left its work undone, the recital console says so first (`night_warning`): no fix
session with fixes queued, no pass that was due, or no trace of the scheduler at all.

**Checked rejections.** For four weeks from 24 December 2026, when every finding had to be answered at its commit,
the first window after each week ends draws 15 random fanout and result findings tagged `false_positive` or
`dropped_no_action` since then and not drawn before, on branches that merged. Verify checks them (at most $15 a night) without being
told what the author said. One that is a live wrong result was rejected wrongly: it is counted and filed. Findings
tagged *the maintainer kept it* are listed instead. `pixi run judge-rejections` prints the count and that list;
`-- --disown <slug>` counts and files one the maintainer never kept. Two or more wrong ones, and a sweep that files only
wrong results comes back ([`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md), kill criterion).
The script and its step go when the four weeks are over.

**Unattended: `--auto`.** `pixi run judge-review --auto [--limit N]` works every bug verify called
`fix`, the most important first (wrong results, then by impact, then the oldest), and every `decide` one you
answered (briefed on your answer, else the recommendation), or the first N sessions, without you: one session per bundle, one working at a time; unattended (the nightly window, `--detach`) the next starts while one waits on its PR's CI, so the agents never overlap but the ~20 min CI wait is worked (`CI_OVERLAP` = 2); `--dry-run` prints the briefs, with a live line
per step: spinner, elapsed time, the agent's tool calls and its latest; `pixi run agents` lists
the agent as `auto-fix^`. On the usage limit it waits for the reset and resumes the same
session (a recital round runs again); a reset more than 6 h off (`MAX_WAIT`), or past the run's `--until`, stops the run instead (a scheduled run never spends the next usage window), and so does a third limit in a row (`MAX_LIMIT_WAITS` = 2: an unreadable reset waits an hour, so a weekly limit would otherwise loop for days). A limit that stops a bundle after its PR is open (a CI fix, its recital, a conflict) leaves it at stage `limit`, off your queue: the next run goes on from that PR before any new session (`resume_at_pr`): a recap session reports the fix, the follow-up the limit cut off (uncommitted in the worktree, if any) goes through recital onto the PR, and the CI rounds go on. Once only (`resumed`): stopped again, or the worktree has commits its PR lacks, or the PR isn't open, it is yours. Before this, PR #3210 sat red on a CodeQL alert whose fix was staged in its worktree. A server error in the middle
of a session (a 5xx, an overload) is waited out and the session resumed, twice at most. A bug whose fix
PR is open, or that a session started by hand in the last 7 days, gets no session. The agent never
holds a credential: `scripts/judge/auto_fix.py` bootstraps its worktree (`fix-<key>` /
`fix-bundle-<key>`), runs it under the verify sandbox (no network, no `~/.config/gh`) with
`acceptEdits` keeping edits in the worktree, then stages the diff, runs recital, resumes the agent
to act on the findings and tag them, and runs recital again while that changed the diff. The first
round's brief makes the advisory same-shape notes (`**plausible**` fanout, `**inferred**` result) part
of the fix (`ADVISORIES_BRIEF`); from round 2 the agent may change the diff only for a bug in its own
lines, and files a wrong result in a file it doesn't change (the script opens the issue and puts its
number in the tag, `file_tags`) or drops a lesser one with the reason (`NARROW_BRIEF`), so the rounds settle. Up to
`RECITAL_ROUNDS`, or once the session's agent has spent `BUNDLE_USD`, then it goes back to you; an agent that reverts its whole fix on a finding leaves
the bug `left` with the finding as the reason, no worktree), and commits, pushes and opens the PR itself, its body flagged
when the fix changes what is drawn on screen (look before you merge). Then it waits for the PR's CI and mergeability: red CI goes back to the same
session with the failed jobs' log excerpts (an unrelated failure is re-run once), a conflict with main
as a merge the agent resolves; after `CI_ROUNDS` (2) still red, the bundle goes back to you. The macOS
jobs don't gate a fix PR (`NON_GATING_RE`): it neither waits for nor counts them, because GitHub's macOS
arm64 pool often takes no job at all (11 of the 20 fix PRs of 2026-12-16..17 were red from macOS
alone). `main` and `verify-macos` still run them on every merge, and the PR shows their state. `main`'s
ruleset still requires them to merge, so every night-scheduler tick (and each `--auto` run, at its start and
its end) re-runs the cancelled jobs and the red macOS ones of every open fix PR none of whose gating checks
failed (`rerun_held`, up to `RERUN_ATTEMPTS`, 4 runs, counted by GitHub). A job no
runner took (cancelled, no runner: `never_ran`) or whose
log is GitHub's `BlobNotFound` storage error never ran its tests: no agent and no round, its jobs are
re-run (`INFRA_RERUNS`, 2); still lost, the PR is left open at stage `ci-infra`, and each later run looks
again (`recheck_infra`): green, its bugs are fixed; lost again, re-run (`INFRA_RECHECKS`, 3 runs);
red for a real reason, conflicting or closed, it is yours. A `gh pr create` that GitHub fails (`HTTP 5xx`,
GraphQL's *Something went wrong*) is tried again, after checking the branch's PR wasn't opened anyway. A bug
counts as fixed only once its PR is green and mergeable. Then it sets the PR to merge on its own
(`arm_merge`: `gh pr merge --auto --squash`, so GitHub merges once `main`'s required checks pass, macOS's
too), unless the fix changes what is drawn (`visual`) or a bug of it is a wrong result or has no
impact tag (`merges_itself`): those wait for you, their PR body says why. A `ci-infra` PR that turns green later
(`recheck_infra`) is set the same way. Every tick sets any green, mergeable fix PR whose bugs are all
`fixed` with `merges` on their `auto_fix.jsonl` rows and isn't set yet (`arm_green`): one that went
green after its session, or whose `gh pr merge` failed. Never one whose auto-merge was ever turned off
(`gh pr merge --disable-auto`): that stays off. Deps and gaps PRs never merge on their own. After the agent, nothing of the worktree's
runs outside the sandbox: recital and the commit-msg hook run from your checkout, and git with the
hooks path pointed there. The script stops, worktree left, if the agent changed the worktree's
`.git` pointer, `.githooks`, `.claude` or `.mcp.json` (ignored files included), if the diff touches
`.github/`, the hooks, `pixi.toml`/`.lock`, any `CLAUDE.md` or the fence itself (`PROTECTED`), or
if it holds a credential. The PR says `Fixes #N` per bug it fixes. One the
agent called not real, or left, stays in your queue with its reason on the card
(`~/.cecelia-effectiveness/auto_fix.jsonl`) and isn't tried again; a failed session is removed and
tried once more. Each such attempt is also a comment on the issue. A guard, recital, commit or push that stops puts the bundle back in your queue, `left`; its card
names the worktree, and `[f]` opens a session on that work instead of a fresh worktree (not when
the agent changed what runs outside its sandbox: then `[f]` starts fresh). Sessions run with
`PYTHONDONTWRITEBYTECODE=1` (`agent_sandbox.agent_env`): their own commit hook imports
`.claude/hooks/*.py`, and the `__pycache__` that left once stopped every fix of a run at the first guard.
**`--resume-stopped`** takes such worktrees up again: one whose surface holds nothing but bytecode caches
(`resume_problem`: this repo's worktree, no commits, anything else refused) gets the caches deleted, a
recap session that reports the fix the stopped session never did (it changes no file), then recital, commit
and PR as usual. It starts no fix session; smallest change first, so `--limit 1` is the trial; each bundle
is tried once (`resumed` on its rows). The agent can't run recital itself: its
reviewers are `claude -p` runs, which need the network.

**Run by hand, and where it is.** A run outlives the terminal it was started from: it ignores the
hangup, and when the terminal goes its output moves to `cron/auto-<ts>-terminal-lost.log` (a closed
tab once ended a run after two sessions). `--detach` starts it in the background straight away,
logging to `cron/auto-<ts>.log`. One run at a time (`auto_run.lock`): a second one, the nightly
window's included, starts nothing while one is going (the night scheduler waits for a hand run instead
of starting the window beside it). Each run writes where it is to
`~/.cecelia-effectiveness/auto_run.json` (`effectiveness/auto_run.py`), and `pixi run recital-console`
and `pixi run agents` show it as one line under the header: running (sessions done of total, spend,
the bug it is on, the deadline, the log), finished and how (for 12 h), or **died**: the process gone
with no end written, which a kill or a lost machine looks like, with the log to read.

**Red dependency PRs.** Each night, before `--auto`, the window runs `judge-deps` (`scripts/judge/deps_fix.py`)
on every open Dependabot or `update-deps` PR whose CI finished red. A green bot PR is yours to merge; a
red one means a bump broke something, and finding which is the work this takes off you. One session per
PR, through the same pipeline as `--auto` (`auto_fix.run_job`: fence, recital rounds, PR, CI rounds):

- The worktree is made off **the bot's branch**, so the bumped packages are installed: the agent has no
  network to install them itself. It reproduces the failure, names the bump, and fixes our code for it.
- Its PR to main carries the bump **and** the fix, never a push to the bot's branch (`docs/DEV.md` →
  *When CI goes red*). Once green, the bot PR gets a comment pointing at it. Dependabot closes its own PR
  when the versions reach main; close an `update-deps` PR by hand.
- An upstream regression with no fix in our code comes back `left`, with the hold it proposes (a
  Dependabot `ignore` range, or a pixi cap plus its `docs/TODO.md` item). Those files are fenced
  (`auto_fix.PROTECTED`), so you make the hold.
- The brief carries the bot PR's version table and the failed jobs' logs, never its release notes:
  third-party text has no place in an unattended agent's prompt.
- Each PR is tried once per head commit (`~/.cecelia-effectiveness/deps_fix.jsonl`); a rebase or a new
  bump gets a fresh try. A worktree left from an earlier try (`cecelia-deps-<n>`) blocks a retry until
  you remove it.

Logged to `cron/deps-*.log`, under the window's deadline; `Environment=JUDGE_DEPS_FIX=0` skips it.

**Coherence gaps.** After `--auto`, in the first window after a new weekly record (its date is kept in
`gaps-record`), the window runs `judge-gaps` (`scripts/judge/gaps_fix.py`):
the gaps `docs/architecture/gaps.md` lists — where the code breaks its declared rules (two ends of a
boundary that don't match, a Julia call up the layer order, the viewer engine reaching into an app store,
an import loop). `test_architecture_gaps.py` already stops the list from growing; this makes it shrink.

- The easiest few a week (`WEEKLY` = 3, or `--limit N`): broken ends first, then in `gaps.md` order.
  `route-uncalled` is never taken: deleting a route, or keeping it for a consumer to come, is yours.
- One session and PR per gap, off main, through the same pipeline as `--auto` (`auto_fix.run_job`). The
  agent closes the gap, regenerates the views, lowers the ceiling (`pixi run arch-gaps-baseline`) and
  runs the tests, so the PR shows the gap gone and the baseline one lower.
- A false alarm comes back `not_real` with what the extractor misread; a gap that needs a design choice
  comes back `left` with the choice. Both stay in `gaps.md` for you. Each gap is tried once
  (`~/.cecelia-effectiveness/gaps_fix.jsonl`, keyed by kind + subject).
- `JUDGE_GAPS_FIX=0` in the unit skips it.

**The request ledger.** First, before the pass, `cron_pass.sh` runs `pixi run requests`
(`cecelia.effectiveness.request_ledger`): the asks in the local request store whose PRs have merged
become one `requests/<date>` PR appending to the month files in `docs/requests/`, which you read and cut before
merging. Plain code, no model, so it runs whether or not the pass succeeds, once, not per attempt. While
last week's ledger PR is open it does nothing; after it merges, the next run marks the records you kept
`published` and the ones you cut `withheld`. `JUDGE_REQUESTS=0` in the unit skips it; log
`cron/requests-*.log`. Design: [`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).

**The tidy.** Last, after a pass and after the nightly fix window, `cron_pass.sh` runs
`pixi run park-finish` (stops the parked sessions released at 20:00 whose PR merged:
[`../todo/PARK_RELEASE_PLAN.md`](../todo/PARK_RELEASE_PLAN.md)) and then
`pixi run prune-worktrees --remove`, which takes the merged, clean, unused worktrees, the fix agent's
included. Plain code, never fails the run; `JUDGE_TIDY=0` skips it; log `cron/tidy-*.log`.

## The maintainer's queue

`pixi run judge-review`, full screen, one card per screen; a key answers as soon as it is pressed, no Enter (`[z]` takes
the last answer back). PgUp/PgDn or the mouse wheel scroll a card taller than the screen. An answer is on its issue at
once.

0. **Fixture cuts.** Every cut a pass staged for an open `test-data/NEEDS.toml` request (*The weekly pass*), read live
   from the staging dir: what the request is for, the
   tests waiting on it, and the source project and image to open in Cecelia and look at. `[y] accept`
   runs `fixture-accept` into this checkout's `test-data/` (confirming any property no file shows,
   such as `structure`: the card says so) and commits nothing, since it is lab data going public;
   `[d] discard` drops it, and the next pass cuts the next candidate. A cut of an image that is a
   fixture already meets its request with that fixture. These act on files, so
   `[z]` doesn't undo them. A refused accept says why and leaves the cut for the next run.
1. **Questions** (`decide`). `[o] follow recommendation`, `[a] answer` in your own words (a session follows yours
   instead), or `[w] won't fix` (closes the issue as `declined`). Either of the first two gives the bug to the night.
   Taking the `decide` label off on GitHub is `[o]`.
2. **Work.** What the nights won't take: a bug `--auto` gave up on, with what it said, and one of your own nobody has
   verified. `[f] fix now` starts an interactive Claude Code session where you
   start sessions (the folder holding the main checkout and its worktrees, `~/cc-workspace/cecelia`),
   briefed on that bug: where it is, its text, what verify found, your answer or the recommendation, and how to
   work it (confirm on `origin/main`, its own worktree from `pixi run bootstrap-worktree fix-<key>`,
   sibling call sites, a failing test, recital, `Fixes #N` in the PR). The queue comes back when
   you exit it. `[w] won't fix` closes the issue. A bug you started a session for isn't offered again for 7 days, or
   while its PR is open.

   Bugs that share a file come as one card, up to 8 (`verify.groups`). `[f]` starts one session on all of them, in one
   worktree (`fix-bundle-<first key>`): it fixes the real ones, one `Fixes #N` line each, and ends by saying which it
   left and why. `[s] one by one` splits the bundle for this session. The bugs an `--auto` session called `not_real`
   come as one card too: `[w]` closes them all.

   The title counts what the nights still have in hand (`review.queued_for_auto`): what `--auto` will take, what waits
   for verify, and what waits on a PR's CI. `--all` shows those as cards.
3. **Rules.** The last pass's rule proposals, one per screen: the section, what to do (`tighten` or
   `ratchet`), and the findings that broke it. The plan post-mortem's `M` proposals come after them,
   with their cases in place of findings; `[e]` briefs a session to edit `PLAN_REVIEW.md` or the plan
   conventions. `[e] edit the rule` starts a session briefed on them,
   in its own worktree (`rule-<id>-<date>`); it first says what the findings share, and stops if a
   rule can't fix it. `[r] reject` drops the proposal. Either answer resets the count.

## The weekly pass

`pixi run judge-weekly` (`scripts/judge/weekly.py`), run every Tuesday night by the night scheduler
(`night.timer`, `pixi run night`) after the nightly fix's turn; a pass not done by the 06:00 cut-off
or that couldn't start by 02:00 runs after a later night's turn ([`../todo/NIGHT_SCHEDULER_PLAN.md`](../todo/NIGHT_SCHEDULER_PLAN.md)).
It pins `origin/main` to a SHA, resets its worktree (`~/.cecelia-effectiveness/judge-worktree`) to it, and works
through these; none is about a bug on the list.

It replaced the CLAUDE.md compliance eval (retired 2026-10-04,
[`../archive/CLAUDE_MD_EVAL_PLAN.md`](../archive/CLAUDE_MD_EVAL_PLAN.md)), which replayed canned
single-shot tasks: every prompt passed 3/3 while real sessions kept breaking the same rules. The autonomous runs
([`../todo/AGENT_OVERNIGHT_PLAN.md`](../todo/AGENT_OVERNIGHT_PLAN.md)) test whether an agent can use the framework.

**Agent causes per guide** (`run_reviews.py`): the sections of agent run records a person marked `bad` with cause
`agent`, with a guide whose notes span 2+ runs flagged as a possible guide gap. Whether two notes
describe the same gap is the owner's read.

**Fixture requests** (`fixture_requests.py`). Read the open requests in `test-data/NEEDS.toml`
(data a test needs and no committed fixture has; `docs/DEV.md` → *Ask for properties, not a
path*) and match them against the images in a projects dir: `--fixture-projects-dir`, else
`CECELIA_FIXTURE_SOURCE_PROJECTS`, else `[dirs] projects` in the Cecelia config the judge
worktree's `.env` names (`CECELIA_DEV_DIR` → `custom.toml`); none → nothing is matched and the
record says so. An image's properties are read off its `ccid.json` and cell table, in the
`test-data/fixtures.toml` vocabulary; `structure` can't be, and is left to confirm by eye. **The
record carries only each request's id, candidate count and whether a cut is ready** — it is
published — under *Fixture requests*. The candidates (project, image, cells) go to
`~/.cecelia-effectiveness/fixture-candidates.json`; `pixi run judge-fixtures` prints them.
**Then it cuts one per request — into a staging dir, never the repo** (the repo is public; a cut
is lab data). For every open real-data request not already staged, it tries the candidates
smallest first, past the listed five, with `scripts/fixture_cut.py` into
`~/.cecelia-effectiveness/fixture-cuts/<id>/`, and keeps the first that cuts cleanly: every file
under the 1 MB cap, every checkable property the request asks for still there, and — for a store
crop — the cells sitting on their own label in the label store (a table numbered off by one from
its mask is refused). The cut writes `projects/FX<uid>/1/<uid>/` (one project per cut, so two
cuts never make a `multi-image` project) — the cells nearest the image centre, the gating
sidecars, a `ccid.json` without the image's name or paths. A request that names `image-store` /
`label-store` gets both stores cropped to one box instead (≤ 64 × 64 px, 5 frames, 4 channels, 16
planes, one level, a chunk per frame and channel, NGFF axes/scale/units kept; `FX<uid>/0/<uid>/`
for the image) and the table keeps the cells inside it; any other request gets the table alone,
so a multiplex panel keeps its channels. All candidates failing marks it `failed` (reasons in
`<id>/failed.json`, local), and the next pass tries again. `pixi run judge-review` asks about every
ready cut first (*The maintainer's queue*); `pixi run judge-fixtures` shows them with the accept command; `pixi run fixture-accept -- <id> [--confirm structure]` copies it into
`test-data/projects/`, appends its `fixtures.toml` entry and marks the request `met: <uid>` (a
property no file shows must be `--confirm`ed; an image registered already meets the request with
that fixture, its entry gaining the confirmed properties); `--discard` drops it. Committing it is the owner's
call. `pixi run fixture-cut` still cuts one by hand, straight into `test-data/`.

**Rules** (`rules.py`). Every fanout + convention finding from the last 30 days is mapped to the
one CLAUDE.md `##` section it breaks, by tool-less judge calls of 150 findings each (the judge
answers with a section's number; one call over the whole window outgrew the timeout). Git sorts
each finding into `agent_made` (the reviewed diff wrote it) or `legacy` (the code was there
before). A rule broken
in **3 or more different sessions** gets a proposal:
- `tighten`: agents keep missing the rule. Reword it, or turn it into a mechanical check.
- `ratchet`: older code keeps the shape alive. Add a test that bans it.

Only findings that shipped count. One tagged `fixed_pre_commit` was caught by the reviewer before
its commit — the mechanical check working, not the rule failing — so it shows in the table's
*Caught* column and toward no proposal. A `false_positive` still counts.
Each branch that flagged a finding answers for its own copy, so a fix on one
branch doesn't catch what another shipped. A fix committed from a branch that
never flagged it (the session switched branch) counts as caught too.

A finding counts only if it came after the section's last edit and after your last answer to a
proposal for that rule in `judge-review`. So a rule you tightened, or a proposal you rejected,
comes back only if sessions keep breaking it.

The count is sessions, not findings: one session's fanout can raise ten findings about a single
pattern. A finding logged before its section last changed (`git log -L` over the section) doesn't
count: once a section is tightened, its proposal doesn't recur from the old findings.

**Plan post-mortem** (`plan_postmortem.py`). What later edits to parked plans say about the plan
review (`PLAN_REVIEW.md`). Each merged change on main in the last 90 days that modified an existing
`docs/todo/*_PLAN.md` (a merge diffs against its first parent, so a PR is one change; creating a plan
isn't an edit) is judged once, by one tool-less call, if a plan review ran on that plan before it.
The call sorts what the diff shows into cases:
- `vindicated`: a finding tagged `false_positive` / `shipped_with_finding` / `dropped_no_action` or
  left untagged, which this edit fixed after all. The judge may only name a slug the brief listed.
- `miss`: the edit corrects an error (`wrong claim`, `already exists`, `design flaw`) that was in the
  plan when it was reviewed and that no finding flagged. A design revised by choice is not a miss.

`noise` is counted without a call: a `false_positive` plan finding no edit has vindicated, one per
slug. A finding's tag is read per branch (`per_branch_resolutions_by_slug`):
two worktrees flagging one plan line share a slug, and one's later fix can't hide the other's tag. Cases
are kept on the record (`plan_postmortem.cases`, with the SHAs judged) and add up across passes.
One kind on one marker in **2 or more plans** (noise: and 3 findings) gets an `M` proposal:
`plan_miss` / `plan_noise` edit the reviewer prompt in `PLAN_REVIEW.md`, `plan_dismissed` the
authors' conventions in `docs/todo/README.md`. As in the rules step, a case counts only after the
target doc's last edit and your last answer to a proposal for it. The record lists every case, so a
proposal shows its grounds. A failed call stops the step; the changes not judged wait for the next
pass. Standalone: `pixi run judge-plans`.

**Coherence counts** (`coherence.py`). Whole-repo numbers at the pinned SHA, each from a
deterministic tool: copied blocks (`jscpd`), frontend import cycles without type-only or `import()`
edges (`madge`), Python dead code without unused imports (`vulture`), Julia routes nothing outside
the tests names, and identifiers `docs/inventory/*.md` cites that no source file has. Tools come
through `npx -y` / `uvx` at pinned versions, so nothing is installed into the repo; a missing or
failing tool leaves its count empty with the reason, and the others still count (~90 s, no tokens).
The record shows each count beside the last pass's, and lists a check that rose on each of the last
two passes as *rising*. **Counts only, never a queue item**: a rising check means a shape is
spreading, and the fix is a ratchet test that bans it (the image-path ratchet in
`app/test/suite/ratchets.jl` is the worked example). Baseline and design:
[`../todo/CONSISTENCY_COHERENCE_AUDIT.md`](../todo/CONSISTENCY_COHERENCE_AUDIT.md). Standalone:
`python scripts/judge/coherence.py [ROOT]`.

**Record and PR.** The pass writes `~/.cecelia-effectiveness/judge-runs/<date>.json` and, beside it, its rendered
`<date>.md`. It opens a PR only when there are proposals: it carries `EFFECTIVENESS.md` (`pixi run audit-rollup`) to
main and lists them, and closes the last one. Merge it whenever, and answer its proposals in `judge-review`. The commit
and PR name the models the judge calls ran on (`run.spend.tokens.<step>.models`). Last, the charts are drawn and pushed
(*The chart*); `weekly-chart.timer` (Monday 00:30) does that too. A chart failure never fails the pass.

A crash at any stage writes a failure record. So does a **usage limit** (HTTP 429, `RateLimited`, read by
`claude_cli.rate_limit`, the one reader the autonomous runs share): every call after it would fail too, and a record
with nothing judged would read like a quiet week.

**Waiting out the limit.** A pass stopped by the usage limit exits 75 (`EX_TEMPFAIL`) and writes
`~/.cecelia-effectiveness/judge-ratelimit.json` (`reset`, `message`, `retry`, `stage`). The reset is
read from the CLI's message ("resets 1:40am (Australia/Sydney)") as the next time that clock reads
1:40 in that zone, or an hour from now when it can't be read. `cron_pass.sh` sleeps until 5 min
after the reset and reruns the whole pass, at most 3 attempts. weekly.py decides whether a retry
follows (`retry`: attempts left in `JUDGE_RETRY_LEFT`, and the reset at most 8h off; `cron_pass.sh`
also makes none that would start after the 06:00 cut-off, and the night scheduler runs the pass a
later night). The failure record is written either way; the retry's pass record replaces it. A retry pins the same commit: the timer
runs `--ref HEAD` in the judge worktree, and a pass stopped by the limit never commits there. The
wrapper **keeps the cron lock through the wait**, so nothing else that needs it starts: it would hit the
same limit. The unit's `TimeoutStartSec=12h` covers the waits. Any other failed judge call
doesn't stop the pass; the record's `run.failed` names the step, and the record says that
step didn't run instead of reporting a quiet week. The recital console warns when the newest record
is more than 9 days old or failed (`judge_staleness.py`).
The morning after a night that left its work undone it says so first (`night_warning`): no pass record, no
fix session with bugs queued, or no trace of the scheduler at all.
A console left open re-checks when a record lands or the day changes, so a later good pass clears it.
The append-only `--stream` view (`--follow`) re-checks on each event and appends a line when the
warning changes: the new warning, or `Weekly judge: earlier warning cleared`.

**Spend.** The record's *Tokens* row has what each step used: output, uncached input, and cache read
and write, taken from each call's `usage`. Its *Spend* row is the CLI's dollar figure, which is list
price, not what a seat is charged. The caps are in dollars, because `--max-budget-usd` is the
CLI's only limit: rule mapping $2.

## The chart

[`AGENT_RECORD.md`](AGENT_RECORD.md) embeds two SVGs from the orphan `judge-assets` branch (the
README links there). `week-by-area.svg`
(`week_chart.py`): one row per area, sorted by its share of prompts. Each merged PR lands in one area by the files it
changed (weighted by lines, its title one more vote; hub files such as `Cecelia.jl` and the test suites don't vote).
Per row: the area's share of each recorded week's prompts (a heatmap of the last 8 weeks, faint under 5
prompts), its share over the last 4 whole weeks (the Dev process row against the maintainer's ceiling in
`effort-ceiling.toml`, marked ▲ when over; it ships unset), the PRs
merged each of the last 26 weeks stacked by who started them (a typed ask in the request store; a
judge-review brief: a `fix-…` branch with a session record or a brief among its prompts; the judge's
auto-fix: a `fix-…` branch with no record, its sessions run headless; else no recorded ask; light grey
before the store began), and real bugs per 10 reviewed PRs over the weeks the judge has had 14 days on.
The counts go to `effort-by-week-area.csv` beside the SVG, one row per week and area, unknowns blank; a rerun replaces
rows by week and area, and an area-rules change (the `rules` column) recomputes them all. Real bugs
stop with the last pass that listed any (23 December 2026). `effectiveness.svg` is the weekly chart. What they show
and what they can't is in [`AGENT_RECORD.md`](AGENT_RECORD.md). `chart.py` builds them in three steps:

- **Aggregate.** Per ISO week: changes reviewed, sessions, each reviewer's median wait and, once
  logged, its tokens (from the `_run` rows), PRs merged
  (merge and `(#n)` squash subjects on the pinned SHA's first-parent line), findings by
  their latest outcome (the `_finding` / `_finding_resolved` rows, joined on slug the way the rollup
  does), and how many first-parent commits on the pinned SHA touched the reviewer prompts or
  `CLAUDE.md`, the fix sessions' outcomes (`auto_fix.jsonl`), the judge's tokens, and its issues open at
  the week's end, wrong results apart, by today's labels (`open_issues`, read from GitHub). Numbers only.
- **Render.** A hand-written SVG, deterministic: same numbers, same bytes. Six slots, 2 × 3, drawn
  like a paper figure (lettered, y axes with round ticks): a changes reviewed and PRs merged; b share
  fixed before commit, one line per reviewer; c the judge's issues open at each week's
  end, wrong results and others, with how many closed that week over each bar (a note when GitHub couldn't be read); d fix sessions per week by outcome;
  e median review wait, per reviewer; f tokens per week, the reviewers' and the judge's, once a whole
  week is logged, until then a note. Numbered dotted rules on the week panels mark `EVENTS`. What
  each counts: [`AGENT_RECORD.md`](AGENT_RECORD.md). The week still running isn't drawn (it's
  in the JSON). Partial and
  low-session weeks are hollow points on dashed segments with a `*` (leading low-session ones aren't
  drawn); a week with no token data gets a `*` at f's baseline. Fixed is sky blue, what waits on
  the maintainer and wrong results vermillion, other issues a figure
  neutral (`chart.ISSUE_KINDS`, `FIX_OUTCOMES`), the reviewers Okabe-Ito swatches from
  `share/console_palette.json` on the public figures' shared light surface and dark ink
  (`figure_style.py`), so it reads the same on GitHub's light and dark themes; the numbers are in its
  `<desc>` too. Every label is fixed text or a
  number, XML-escaped anyway; an outcome the code doesn't know is drawn as *no outcome logged*.
- **Publish.** A blob per file, a tree and a commit with no parent (`git hash-object` / `mktree` /
  `commit-tree`: no checkout is touched), force-pushed to `refs/heads/judge-assets`, so the branch
  is always one commit. The `git` runner (`chart.Git`) allows only those calls, `ls-remote` of that
  ref, and a push of a bare SHA to it: nothing else runs on the owner's credentials. The push is
  skipped when both SVGs are byte-identical to the last ones pushed and the branch still holds that
  commit (`~/.cecelia-effectiveness/chart/pushed.json`); a deleted branch is pushed again. A failed
  push writes nothing, so the next pass tries again.

`raw.githubusercontent.com` serves the SVG as `image/svg+xml` with a 5-minute cache, so a push
shows in `AGENT_RECORD.md` within minutes. If the branch is deleted, the images break until the
next pass (or `pixi run effectiveness-chart -- --push`) recreates it.

## Commands

| | |
|---|---|
| `pixi run agent-found` | File a wrong result or a defect someone hit (`--where path:line --body-file F`; `--dry-run` prints it) |
| `pixi run judge-review` | Your queue: the questions, the work the nights won't take (`[f] fix now` opens a briefed session), then the rule proposals; `--all` also shows what the nights have in hand |
| `pixi run judge-review --auto` | Work the `fix` issues and the `decide` ones you answered, unattended, one PR per session (`--limit N`, `--dry-run`, `--detach` to run in the background, `--resume-stopped` for worktrees a run fixed but stopped before recital) |
| `pixi run judge-rejections` | Rejected findings checked so far, and those the maintainer is said to have kept; `-- --disown <slug>` for one they didn't. Until late January 2027 |
| `pixi run judge-verify -- --only N,M` | Verify those issues; prints, never writes. `--write` is the nightly step: file, verify, answer on the issues |
| `pixi run judge-deps` | Work the red Dependabot / `update-deps` PRs unattended, one PR each (`--limit N`, `--dry-run`) |
| `pixi run judge-gaps` | Close the easiest few coherence gaps from `docs/architecture/gaps.md` unattended, one PR each (`--limit N`, `--dry-run`) |
| `pixi run judge-weekly` | The weekly pass. `-- --no-pr` writes the record only, `-- --dry-run` prints it |
| `pixi run judge-rules` | The rule table + proposals, printed |
| `pixi run judge-plans` | The plan post-mortem: cases + `M` proposals, printed (makes judge calls for unjudged plan edits) |
| `pixi run judge-run-reviews` | The run reviews the next intake would log and the agent causes per guide, printed; logs nothing |
| `pixi run judge-record D` | Re-render a stored record |
| `pixi run effectiveness-chart` | Render the public charts to `~/.cecelia-effectiveness/chart/`; `-- --dry-run` prints the push, `-- --push` publishes to `judge-assets` |

On the usage limit, `judge-verify` / `judge-rules` print one line with when it lifts
(`judge-verify: usage limit — lifts 2026-10-07T01:40+11:00: …`) and exit 75, not a traceback.

Timer install, adjust and uninstall steps: [`scripts/judge/systemd/README.md`](../../scripts/judge/systemd/README.md).
