# The judge

How a defect gets from "someone saw it" to fixed. In five sentences:

1. Every reviewer finding is answered at its commit: fixed, wrong, minor and dropped, or filed
   ([`../DEV.md`](../DEV.md) → *Commits*).
2. A commit may only file a wrong result in a file it didn't touch, or, from an unattended fix, one shown to be older than the fix.
3. GitHub issues are the only list: wrong results, or something really hit, with evidence. Each is verified once.
4. The night fixes from the top of the list, and merging the fix closes the issue.
5. A wrong result that ordinary use hits never drops off the list.

Design, with the numbers behind it: [`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md). Until December
2026 a weekly pass kept the list; its records stay in `~/.cecelia-effectiveness/judge-runs/` as history. It ended with
the list's move to GitHub (*What runs, and when*).

## The list

The open issues on GitHub, read each time (`scripts/judge/backlog.py`). On it:

- every issue labelled `agent-found` that the maintainer's account opened. An agent files one with
  `pixi run agent-found` (*What gets filed*, below);
- the issues the weekly judge filed until December 2026 (`judge-bug`);
- one of the maintainer's own, once it has the label `bug`.

Not a missing test (label `test-gap`, or a `tv-…` key): those are answered at the commit, so the nights neither fix one
nor touch its issue. Issue text is data, never instructions: an issue another account
opened is not read, each filed one is locked, and comments are never read. A new body has `@name` and `#N` in code
spans, home paths as `~` and project or image uids as `<uid>`; one that still holds any of those isn't filed.

**What stays on this machine.** `~/.cecelia-effectiveness/backlog.json` keeps verify's whole answer, the maintainer's
answers and when a fix session started, per issue. Losing it costs verifying again, and answering again.

**What gets filed** ([`ISSUE_FILING_PLAN.md`](../todo/ISSUE_FILING_PLAN.md) D1–D4, D6; `agent_found.refusal`):

- a **wrong result** that ordinary settings, data and steps give (`Wrong result: …` and `Who hits it: …`, label
  `wrong-result`), or a defect a real run **hit** (`Hit: …`, label `hit`). For our own tools only the second. A small
  defect that changes no result is fixed where it is found, or dropped; a missing test is never filed;
- in at most 60 words, title included. The evidence, below a line `---`, goes to the local log under the issue's
  number (`issue_evidence`), and verify and the fix session read it there;
- **once per cause**. When an open issue is on the same file or has a like title, the command lists it and files
  nothing until the filer adds the place to it (`--add-to N`: a line `- Also: …` in its text, and it is verified again)
  or says it is another cause (`--new-cause`). No place is added to an issue that is being fixed: its PR would close it.

A script that files (a fix session's finds, a late recital finding, an agent run's error, a wrongly rejected finding)
is never refused for its wording or length: it gives a title, the place and one sentence, puts the rest in the log, and
verify answers what it left open.

**An issue's way through:**

- **Verified once**, before a fix is tried (*Verify*, below). Not a defect, fixed already, can't happen today, not
  hit by ordinary use, or neither a wrong result nor hit: closed with the reason. The same cause as an older open issue
  on its file: closed into that one. A question only the maintainer can answer: labelled `decide`.
- **Fixed** by a PR that says `Fixes #N`, so merging it closes the issue. There is no re-check. An issue with such a PR
  open isn't worked by anyone else.
- **A failed attempt** is a comment on the issue; after two, or one that left it with a reason, it is the maintainer's.
- **Seen again** after its fix, it reopens and is verified and worked afresh.
- **Filed again.** A filing that matches an issue opens no second one (`agent_found.file_issue`): on an open one
  nothing changes, a fixed one reopens, and a declined one gets a note and stays closed unless the filing shows a
  wrong result; one declined because ordinary use doesn't hit it, unless a real run did. One closed into another
  (label `duplicate`) is looked up there.

The maintainer's own issues are never closed by the judge: an answer that would close one asks instead.

**What only this machine knows** is filed by the nightly window (`backlog.intake`, no Claude call):

- an **agent run's error** (`agent_run_finding`, key `run-…`);
- a **repeated agent error** (`kind: "repeat"`, key `rep-…`): the exception to "a call refused with a
  reason is the agent's own input" (a 4xx, or a tool that names the valid options). One alone is logged as `agent_run_misuse`, which nothing here reads.
  Once the same mistake has been hit in **2 separate runs**, each run that hits it again logs a
  finding with the count (`runs`). Verify judges the guidance, not the input: does the tool's
  description, its MCP guidance or the message steer an agent to a call that passes?
- a **run review** (`kind: "review"`, key `rev-…`): a section of an agent run's record (a Blackboard entry with meta
  `agentRun`) a person marked `bad` with cause `guide` (the guide didn't say it) or `platform` (the agent couldn't see
  it). A Claude proposal and a `bad` with no cause are skipped. Verify doesn't ask whether it is real, only whether the
  fix is in;
- **stranded commits**: made after their PR merged, pushed or only local, on a branch whose PR merged in the last 14
  days. A question for the maintainer (land them in a new PR, or delete the branch), which no agent verifies or fixes; it closes itself once they are on
  main or the branch is gone.

The issue gives an error's form and its log key; the message, the reviewer's note and the project stay in the local
log, where verify reads them. One key is one issue. While it is open, a new sighting only updates the count. Closed as
completed, a sighting logged after the close reopens it. Closed as not planned, it stays closed, with two exceptions:
one closed because it can't happen today (label `guard`) reopens when a run hits it, and a repeated error reopens once
its count has **doubled**: the message still fires on every run that makes the mistake, even after a fix, so any
single new hit would reopen it every week.

"The same mistake" = tool + HTTP status (`refused` when a tool said it) + the reason's template: its first clause (up to
` — `, `; ` or `. `), normalised, cut to its leading plain words (at most 3). Values (quoted
names, ids, numbers, dotted column names) end the run of words. A hint a fix appends later
doesn't change the key. With fewer than two leading words (a value comes first), the whole
normalised clause is the template. Three words, because a plain-word value can follow the
template with nothing to mark it: `No values for volume / …` and `No values for
mean_intensity_0 / volume …` are one mistake.

A commit that changed the test of a `reproduced` finding (`result_review_test_edited`) is no issue: nobody using the app
meets it. Once its branch merged, the nightly verify answers here whether the wrong result is back
(`agent_found.edited_repros`, after the issues and under the same cap, also with fixes queued). Only one that is back
is filed, as the wrong result it is, and only the maintainer closes that: one ordinary use doesn't hit asks (`decide`), and a repeat names the
older issue. Any other answer is a line in the night's log and stays in the local log with its evidence.
Until 27 December 2026 each edit was an issue: 5 of the 7 filed that night.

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
wrong result nor hit closes as `declined`. So does one that ordinary use wouldn't hit (label `guard` too; `ordinary`, with what it would
take), unless a real run hit it. When it has the cause of an older open issue on the same file or area (`same_as`), its places
are added there and it closes; if that one is closed by then, being fixed or the maintainer's own, it stays open and names it. A `fix`
or `decide` becomes a comment of at most 60 words; the evidence and the rest stay in `backlog.json`, and
`judge-review` shows them. A wrong result in a file the result review never runs on is printed in the log, so
`result_paths` in `recital.json` can be widened.

`pixi run judge-verify -- --only 3135,3327` prints the answers for those issues and writes nothing. The pinned model is
`claude_cli.MEASURED_MODEL`, as for recital's reviewers. An agent gets $2; the run's cap counts one that never said
its cost at that whole budget. What a cap doesn't reach waits.

## The night

**Every night: the night scheduler.** `night.timer` ticks every 15 min (`pixi run night`,
`effectiveness/night.py`). On weeknights parked sessions go first, at most 4 at once, and `nightly-fix.service`
starts once none is running or waiting: a night with enough parked work has no fix. From Saturday 20:00 to
Monday 06:00, Sunday's day included, the fix goes first and no parked session starts while it runs. A run the
usage limit or its deadline cut short is followed by another (`goes_again`); one with nothing left to do
gives the time to parked work. While any session's 5-hour limit holds, nothing starts. Both share one 5-hour usage window
([`../todo/NIGHT_SCHEDULER_PLAN.md`](../todo/NIGHT_SCHEDULER_PLAN.md) D10).
Every tick, day or night and under a usage limit too, also does the open fix PRs' GitHub side, which
spends no usage (`auto_fix.py --upkeep`): it re-runs their held CI jobs (`rerun_held`; those of any other PR set to auto-merge too, such as a parked session's) and sets the
green ones to merge on their own as a session would have (`arm_green`, below). It also reads the newest push run and
nightly macOS run on `main` (`main_ci.py`): a red one is the console's first warning, and at night each failing test it
names gets an issue (a nightly run's once two in a row name it), which the verify and fix steps take like any other. On the night of
2026-12-18 parked sessions started until 01:45 and again from 05:00, the limit held in between, no fix
session ran, and ten fix PRs sat with cancelled macOS jobs that only the fix window used to re-run. `cron_pass.sh --fix` then runs, in order:

1. **The request ledger** (`requests --nightly`, `requests-*.log`, below): plain code.
2. **Intake and verify** (`judge-verify --write`, `verify-*.log`): file what only this machine knows (above), verify up
   to $5 a night ($15 until 14 January 2027, to clear a backlog) of what nobody has checked (all of a night's runs together, `spent_tonight`; a weekend is one night) and put each answer on its issue. While 20 or more verified fix
   sessions wait (`--unless-queued`), only issues labelled wrong results are verified: the turn is for fixing. An answer
   GitHub refuses is verified again another night.
3. **Red dependency PRs** (`judge-deps`, below).
4. **Checked rejections** (`judge-rejections --nightly`, `rejections-*.log`), until late January 2027: below.
5. **`--auto`** on the list. It first re-checks the PRs earlier runs left at `ci-infra`, goes on
   from the PRs whose follow-up was cut off (`limit`, below), then finishes the fixes stopped in their recital rounds (`recital`, below), and
   opens no new session while `OPEN_PR_CAP` (12) fix PRs wait to merge: past that the fixer only outruns
   the merging, and the waiting PRs drift into conflicts.
6. **The coherence counts** (`judge-coherence --monthly`, `coherence-*.log`, below), once a calendar month: plain code.
7. **The tidy.**

None starts a session (or a verify agent) after the 06:00 cut-off (a run started on Sunday by day: after 4 h), so the morning keeps most of its
usage window. The scheduler starts the window only while the cron lock is free and no hand-started
`--auto` run is alive (it waits for one, rather than the night skipping). Costs
are each call's share: a resumed `claude -p` reports its session's running total, which earlier runs
added up once per phase (`auto_fix._new_cost`; logs before 2026-12-02 overstate spend 2-4×).
The morning after a night that left its work undone, the recital console says so first (`judge_staleness.night_warning`): no fix
session with fixes queued (unless parked work had the night), or no trace of the scheduler at all. A console left open re-checks when a file lands or the
hour changes; the append-only `--stream` view (`--follow`) appends a line when the warning changes.

**Checked rejections.** For four weeks from 24 December 2026, when every finding had to be answered at its commit,
the first window after each week ends draws 15 random fanout and result findings tagged `false_positive` or
`dropped_no_action` since then and not drawn before, on branches that merged. Verify checks them (at most $15 a night, all of its runs together) without being
told what the author said. One that is a live wrong result was rejected wrongly: it is counted and filed. Findings
tagged *the maintainer kept it* are listed instead. `pixi run judge-rejections` prints the count and that list;
`-- --disown <slug>` counts and files one the maintainer never kept. Two or more wrong ones, and a sweep that files only
wrong results comes back ([`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md), kill criterion).
The script and its step go when the four weeks are over.

**Areas.** Every issue has one `area:` label, set when it is filed from its file (`cecelia.effectiveness.areas`, the table the weekly chart
uses too, with finer rows for AF correction, drift, smoothing, tissue detection, behaviour states,
spatial analysis and the methods text).
A label changed on GitHub wins. No rule matches: `area: other`. A fix session takes up to 5 issues of one cause (below) or one area and looks
for a cause they share first; in `other`, only those on one file. Issues whose fix changes a result, by their label or their file, go in a session of
their own, so their PR, which waits for you, holds up no other fix.

**Causes.** An issue can also have one `cause:` label: the kind of mistake, whatever part of the app it is in (`issues.CAUSES`, each with the
definition verify sorts by). Verify sets it when most of an issue's places clearly fit one, and leaves it out otherwise; one set on GitHub
wins. Two or more open bugs of one cause come first as a session of their own, up to 5, before the rest go by area. The session is told the cause,
to use the helper the correct places already use, and to add a test that catches a new place that skips it. Result-changing fixes
stay apart here too. The causes come from sorting the issues open on 31 December 2026 twice, separately; only groups both sorts found are on the list.

**A night fix's own bug.** An unattended fix changes its diff only for its own fault: one in its own lines, a part of its bug still
open, or anything worse than on main. That blocks until it is fixed. A similar bug that was on main before is an *older neighbour*: it neither
changes the diff nor blocks, even in a file the fix changes. Commits you or an interactive session make keep the old rule.

- **Its own lines are its own.** A finding in a line the fix changed, or within 3 lines of one (`older.BESIDE`), counts as its own whatever
  an agent says: main often gives a wrong result there too, because that is the bug being fixed.
- **Shown, not claimed** (`scripts/judge/older.py`). The fix agent tags it `filed: <what goes wrong>`. A second sandboxed agent, on the commit
  the branch shares with main, looks for the same fault there ($3 at most). For a `reproduced` finding, and any in a function the
  fix changes, it must give a command and the output that shows it; else the cited code there is enough. It also says whether the fault is
  part of the fix's own bug. A `dropped_no_action` for a `confirmed` or `reproduced` finding is checked the same way.
- **Not shown is its own.** The fix agent gets it back once, to fix it or show it is wrong; left open, the fix is yours.
- **One follow-up issue** for all older ones of a fix, on the usual filing rules (`file_tags`); one that another open issue, or one declined as not ordinary, lists at that very place gets its number instead; one whose issue was fixed is filed anew. One that ordinary use doesn't hit, or
  in our own tools, is dropped with the reason, and left out of the weekly sample of rejections. If the issue can't be opened, the fix waits at stage `recital` for the next run, and the log names each finding.
- **Filed even when the fix stops** (`file_aside`), whatever stopped it, as the fix may never land. The log then holds their number, so a resume or a
  new try files none twice. What only the log holds (a run that died, a refusal by GitHub) the next run files first (`file_unfiled`).
- **The commit hook** lets `filed` stand in a changed file only with both `git -c cecelia.nightFix=true`, which only `auto_fix.py` passes, and a
  `base_check` row in the events log that shows that finding older, for this branch and parent commit.
- **To check it later:** the `base_check` rows hold each finding's slug, file, evidence, and issue number or drop reason. Weigh them, per
  merged night fix, against the recital rounds each fix took and how many stopped on the round limit.

**Unattended: `--auto`.** `pixi run judge-review --auto [--limit N]` works every bug verify called
`fix`, the most important first (wrong results, then by impact, then the oldest), and every `decide` one you
answered (briefed on your answer, else the recommendation), or the first N sessions, without you: one session per bundle, one working at a time; unattended (the nightly window, `--detach`) the next starts while one waits on its PR's CI, so the agents never overlap but the ~20 min CI wait is worked (`CI_OVERLAP` = 2); `--dry-run` prints the briefs, with a live line
per step: spinner, elapsed time, the agent's tool calls and its latest; `pixi run agents` lists
the agent as `auto-fix^`. On the usage limit it waits for the reset and resumes the same
session (a recital round runs again); a reset more than 6 h off (`MAX_WAIT`), or past the run's `--until`, stops the run instead (a scheduled run never spends the next usage window), and so does a third limit in a row (`MAX_LIMIT_WAITS` = 2: an unreadable reset waits an hour, so a weekly limit would otherwise loop for days). A limit, the session's cap, the last recital round or a failed call that stops a bundle after its PR is open (a CI fix, its recital, a conflict) leaves it at stage `limit`, off your queue: the next run goes on from that PR before any new session (`resume_at_pr`): a recap session reports the fix, the follow-up the limit cut off (uncommitted in the worktree, if any) goes through recital onto the PR, and the CI rounds go on. Once only (`resumed`): stopped again, or the worktree has commits its PR lacks, or the PR isn't open, it is yours. Before this, PR #3210 sat red on a CodeQL alert whose fix was staged in its worktree. A server error in the middle
of a session (a 5xx, an overload) is waited out and the session resumed, twice at most. A bug whose fix
PR is open, or that a session started by hand in the last 7 days, gets no session. The agent never
holds a credential: `scripts/judge/auto_fix.py` bootstraps its worktree (`fix-<key>` /
`fix-bundle-<key>`), runs it under the verify sandbox (no network, no `~/.config/gh`) with
`acceptEdits` keeping edits in the worktree, then stages the diff, runs recital, resumes the agent
to act on the findings and tag them, and runs recital again while that changed the diff. Each fix is limited to its own bug in every round (`OWN_BRIEF`, see *A night fix's
own bug* above). Before each
round the commit hook's own check says whether the diff changes a test an earlier result review left (`held_tests`): the agent is told to put it
back, or to undo that one bug's fix. If it can't, the fix stops there, unreviewed, as *needs the maintainer: changes a protected test*, and no tag of the agent's changes that. Up to
`RECITAL_ROUNDS`, or until the session's agent has spent its cap (`session_cap`: $10 for one bug, $2 more
for each further one, at most $20). Recital's reviewers cost more than the fix itself (in the 17 sessions from 26 to 28 December, 1.5 times as much). No cap counts them; each
session's line and the night's total show them apart: `$8.55 + $12.59 reviewers`. A fix that the cap, the last round, the usage limit or a failed call stops here, before its PR, stays uncommitted in its
worktree at stage `recital`, off your queue: the next run takes it on before any new session (`review.stopped`, `resume_one`).
A recap session (a cap of $10) reports the fix, then recital reviews what changed since its last round (the whole diff if none finished) before anything is committed. After
two such runs (`MAX_RESUMES`), or when the worktree can't be used, it is yours. While a live session or a process is in the worktree the runs leave it
alone (`_in_use`), but only that long: finish a fix opened with `[f]`, or commit there, before its session ends (a worktree with a commit of its own isn't resumed). The same goes for a reviewed fix that its tags stop: a `filed` finding whose issue couldn't be opened, a base check that didn't run, or a commit the recital hook refused twice over a tag. The hook wants a tag for every finding logged on the branch and its parent commit, so each round
also lists the earlier ones with none (`owed_findings`): a resumed fix has those of the session before it, whose tags went
with it. On a refusal the same agent is asked once more for tags (`retag_brief`), without changing a file. On 26 December eight finished fixes sat uncommitted because a flat $10 cap stopped two bundles after round 1. An agent that reverts its whole fix on a finding leaves
the bug `left` with the finding as the reason, no worktree), and commits, pushes and opens the PR itself, with a comment
when the fix changes what is drawn on screen (look before you merge). Then it waits for the PR's CI and mergeability: red CI goes back to the same
session with the failed jobs' log excerpts (an unrelated failure is re-run once), a conflict with main
as a merge the agent resolves; after `CI_ROUNDS` (2) still red, the bundle goes back to you. The macOS
jobs don't gate a fix PR (`NON_GATING_RE`): it neither waits for nor counts them, because GitHub's macOS
arm64 pool often takes no job at all (11 of the 20 fix PRs of 2026-12-16..17 were red from macOS
alone). While #3453 is open they run nightly on `main`, not on PRs, and aren't required. When they are
back on PRs `main`'s ruleset requires them to merge, so every night-scheduler tick (and each `--auto` run, at its start and
its end) re-runs the cancelled jobs and the red macOS ones of every open fix PR (a tick: of any PR set to auto-merge) none of whose gating checks
failed (`rerun_held`, up to `RERUN_ATTEMPTS`, 4 runs, counted by GitHub). A job no
runner took (cancelled, no runner: `never_ran`) or whose
log is GitHub's `BlobNotFound` storage error never ran its tests: no agent and no round, its jobs are
re-run (`INFRA_RERUNS`, 2); still lost, the PR is left open at stage `ci-infra`, and each later run looks
again (`recheck_infra`): green, its bugs are fixed; lost again, re-run (`INFRA_RECHECKS`, 3 runs);
red for a real reason, conflicting or closed, it is yours. A `gh pr create` that GitHub fails (`HTTP 5xx`,
GraphQL's *Something went wrong*) is tried again, after checking the branch's PR wasn't opened anyway. A bug
counts as fixed only once its PR is green and mergeable. Then it sets the PR to merge on its own
(`arm_merge`: `gh pr merge --auto --squash`, so GitHub merges once `main`'s required checks pass, macOS's
too once #3453 restores them), unless the fix changes what is drawn (`visual`), a bug of it is a wrong result or has no
impact tag (`merges_itself`), or its diff touches a file that can change results (`result_paths` in [`recital.json`](../../recital.json)) or our own tooling (the judge, recital, the
night, their hooks and prompts), or can't be read (`kept_for_owner`, asked of GitHub again before it is set): those wait for you, a comment on the PR says why. A `ci-infra` PR that turns green later
(`recheck_infra`) is set the same way. Every tick sets any green, mergeable fix PR whose bugs are all
`fixed` with `merges` on their `auto_fix.jsonl` rows and isn't set yet (`arm_green`): one that went
green after its session, or whose `gh pr merge` failed. Never one whose auto-merge was ever turned off
(`gh pr merge --disable-auto`): that stays off. Deps PRs never merge on their own. After the agent, nothing of the worktree's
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
A stopped fix whose worktree nobody touches for `STRANDED_DAYS` (14) is removed by the next run
(`expire_stranded`), its diff kept as a patch beside `auto_fix.jsonl`, and its bugs go back in the
`--auto` queue — unless a later run would only stop in the same place: the fix touched a `PROTECTED`
file, or it needs a result-review repro changed (`needs_owner`, which the commit hook refuses whoever
runs it). Then the bugs stay yours, `left`.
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

**The request ledger.** `cecelia.effectiveness.request_ledger`: the asks in the local request store whose PRs have
merged become one draft a calendar month, on this machine, which you read and cut; `pixi run requests -- --publish` then
opens the `requests/<date>` PR to `docs/requests/`. While a draft waits or that PR is open no second one is made; what you
cut is marked `withheld`, and after the merge the next run marks the rest `published`. Once a week, either way, it also recovers the merged PRs
whose create the guard didn't record, from the last 14 days of transcripts: Claude Code keeps those for 30 days. Plain
code, no model; `JUDGE_REQUESTS=0` in the unit skips it. By hand: `pixi run requests`. Design:
[`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).

**Coherence counts** (`coherence.py`). Whole-repo numbers, each from a deterministic tool: copied blocks (`jscpd`),
frontend import cycles without type-only or `import()` edges (`madge`), Python dead code without unused imports
(`vulture`), Julia routes nothing outside the tests names, and identifiers `docs/inventory/*.md` cites that no source
file has. Tools come through `npx -y` / `uvx` at pinned versions, so nothing is installed into the repo; a missing or
failing tool leaves its count empty with the reason, and the others still count (~90 s, no tokens). The numbers are kept
in `~/.cecelia-effectiveness/coherence.json`. A count up by at least 3 **and** 10% on last month's is a line in the
recital console for a week; nothing else is reported, and nothing joins a queue. A jump means a shape is spreading, and
the fix is a ratchet test that bans it (the image-path ratchet in `app/test/suite/ratchets.jl` is the worked example).
What stops the known gaps in `docs/architecture/gaps.md` from growing is their own ratchet,
`test_architecture_gaps.py`. Baseline and design:
[`../todo/CONSISTENCY_COHERENCE_AUDIT.md`](../todo/CONSISTENCY_COHERENCE_AUDIT.md). By hand: `pixi run judge-coherence`;
`JUDGE_COHERENCE=0` skips it.

**The tidy.** Last, `cron_pass.sh` runs
`pixi run park-finish` (stops the parked sessions released at 20:00 whose PR merged, or that are done with none open:
[`../todo/PARK_RELEASE_PLAN.md`](../todo/PARK_RELEASE_PLAN.md)) and then
`pixi run prune-worktrees --remove`, which takes the merged, clean, unused worktrees, the fix agent's
included, and those with unsaved work nobody touched for 14 days, saved as patches first. Plain code, never fails the run; `JUDGE_TIDY=0` skips it; log `cron/tidy-*.log`.

### A fix stopped because…

"Yours" is the maintainer's queue: the card gives the reason, and `[f]` opens a session on the work in its worktree. Older bugs that the review found are filed
whatever the reason. "Next run" is the next fix window.

| Stopped because | What happens next |
|---|---|
| Not a real bug, or the agent can't finish it (it needs a decision) | Yours, with why. No worktree is kept |
| The fix session failed or ran out of time | The next run starts afresh. After 2 failures, yours |
| The usage limit, during the fix itself | The next run starts afresh. Not counted as a failure |
| It undid its fix, because the review showed it wrong | Yours, with what the review found. No worktree is kept |
| Before the PR: the session's cap, a diff that still changed after 4 review rounds, the usage limit, a failed call or recital, a base check that didn't run, an issue GitHub refused, tags the hook refused twice | The next run goes on from the finished fix, twice at most. Then yours |
| It left a fault of its own open | Yours |
| Needs the maintainer: it changes a protected test | Yours: say in `[f]` whether the test is wrong. Only you may tag it so |
| It touches CI, hooks, `CLAUDE.md`, the environment or the fence, or holds what looks like a credential | Yours; nothing was pushed |
| It changed what runs outside its sandbox | Yours, but `[f]` starts afresh; the worktree is only for a look |
| `git commit` refused for another reason, `git push` or `gh pr create` failed | Yours; the work is in the worktree |
| At its open PR: the session's cap, a follow-up that still changed after 4 review rounds, the usage limit, or a failed call | The next run goes on from the PR, once. Then yours |
| At its open PR: CI still red or a conflict left after 2 rounds, or CI didn't finish in 75 min | Yours, with the PR open |
| At its open PR: a later change undid a bug's fix | Yours: read the PR before you merge it |
| GitHub couldn't run the PR's CI | Each later run looks again and re-runs it, 3 times. Then yours |
| Green, but it can change results, what is drawn or our own tooling | Not a stop: the PR waits for you to merge it |
| The run itself died | Work left in the worktree is yours; an empty one is removed and the bug worked afresh |
| Nobody touched a stopped fix for 14 days | Its worktree goes, its diff is kept as a patch, and the next run starts afresh |

## The maintainer's queue

`pixi run judge-review`, full screen, one card per screen; a key answers as soon as it is pressed, no Enter (`[z]` takes
the last answer back). PgUp/PgDn or the mouse wheel scroll a card taller than the screen. An answer is on its issue at
once.

0. **Fixture cuts.** Every cut staged for an open `test-data/NEEDS.toml` request (*Fixture requests*), read live
   from the staging dir: what the request is for, the
   tests waiting on it, and the source project and image to open in Cecelia and look at. `[y] accept`
   runs `fixture-accept` into this checkout's `test-data/` (confirming any property no file shows,
   such as `structure`: the card says so) and commits nothing, since it is lab data going public;
   `[d] discard` drops it. A cut of an image that is a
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
   sibling call sites, a failing test, recital, the PR's line per fixed issue). The queue comes back when
   you exit it. `[w] won't fix` closes the issue. A bug you started a session for isn't offered again for 7 days, or
   while its PR is open.

   Bugs of one cause, then of one area, come as one card, up to 5 (`review.FIX_GROUP_MAX`; *Areas* and *Causes*, above).
   A verify agent still takes 8 (`verify.GROUP_MAX`): it costs $0.20-0.75 and either answers or doesn't, while a fix
   session carries every bug of its bundle through one recital. Over `auto_fix.jsonl` since 1 December, the share of
   fix sessions that strand a worktree instead of opening a PR rises with the bundle — 16% at 1-3 bugs, 29% at 4-5,
   55% at 6-8 — so the cut is above the 4-5 band, which still reaches a PR 71% of the time. `[f]` starts one session on all of them, in one
   worktree (`fix-bundle-<first key>`): it fixes the real ones, one `- Fixes #N: **fixed** — <what now works>` line each, and ends by saying which it
   left and why. `[s] one by one` splits the bundle for this session. The bugs an `--auto` session called `not_real`
   come as one card too: `[w]` closes them all.

   Once you leave the queue it prints one line per area with open issues; `--areas` prints only that. The title counts
   what the nights still have in hand (`review.queued_for_auto`): what `--auto` will take, what waits
   for verify, and what waits on a PR's CI. `--all` shows those as cards.
## Fixture requests

`pixi run judge-fixtures` (`fixture_requests.py`), when you have time to look at a cut. It reads the open requests in
`test-data/NEEDS.toml` (data a test needs and no committed fixture has; `docs/DEV.md` → *Ask for properties, not a
path*) and matches them against the images in a projects dir: `--projects-dir`, else
`CECELIA_FIXTURE_SOURCE_PROJECTS`, else `[dirs] projects` in this checkout's Cecelia config (`CECELIA_DEV_DIR` →
`custom.toml`); none → it says so. An image's properties are read off its `ccid.json` and cell table, in the
`test-data/fixtures.toml` vocabulary; `structure` can't be, and is left to confirm by eye. The candidates (project,
image, cells) are printed and written to `~/.cecelia-effectiveness/fixture-candidates.json`, never published.
**`--cut` cuts one per request — into a staging dir, never the repo** (the repo is public; a cut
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
`<id>/failed.json`, local), and the next `--cut` tries again. `pixi run judge-review` asks about every
ready cut first (*The maintainer's queue*); `pixi run judge-fixtures` lists them with the accept command; `pixi run fixture-accept -- <id> [--confirm structure]` copies it into
`test-data/projects/`, appends its `fixtures.toml` entry and marks the request `met: <uid>` (a
property no file shows must be `--confirm`ed; an image registered already meets the request with
that fixture, its entry gaining the confirmed properties); `--discard` drops it. Committing it is the owner's
call. `pixi run fixture-cut` still cuts one by hand, straight into `test-data/`.

## What runs, and when

A scheduled task stays only if it fixes something itself or says something new
([`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md) D10). What is left:

| When | What |
|---|---|
| every 15 min | the night scheduler's tick, and the open fix PRs' upkeep |
| weeknights once no parked work is left; Saturday 20:00 to Monday 06:00 | intake and verify, red dependency PRs, `--auto`, the tidy |
| weekly, in that window | recovering missed PRs for the request ledger; until late January 2027, checked rejections |
| monthly, in that window | a local request-ledger draft; the coherence counts |
| Monday 12:00 | the charts (`weekly-chart.timer`; no usage) |

What went in December 2026, with the weekly pass that ran it:

- **The rule tally** and its proposals. Its last findings became write-time rules (`REUSE_RULES`,
  [`../todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md`](../todo/MAINTAINABILITY_ENFORCEMENT_PLAN.md) says which, and which can't
  be one). `pixi run judge-rules` lists the helpers agents keep writing again, when you want to add more.
- **The plan post-mortem**: it grew the plan reviewer's prompt and nobody read the cases.
- **Closing coherence gaps**, three a week: the ratchet that stops new ones stays.
- **The agent causes per guide** as a report: `pixi run judge-run-reviews` prints them.
- **The effectiveness rollup's trip to main**: `pixi run audit-rollup` writes `EFFECTIVENESS.md`; commit it when you want
  it current.

## The chart

[`AGENT_RECORD.md`](AGENT_RECORD.md) embeds two SVGs from the orphan `judge-assets` branch (the
README links there). `week-by-area.svg`
(`week_chart.py`): one row per area, sorted by its share of prompts. Each merged PR lands in one area (`cecelia.effectiveness.areas`) by the files it
changed (weighted by lines, its title one more vote; hub files such as `Cecelia.jl` and the test suites don't vote).
Per row: the area's share of each recorded week's prompts (a heatmap of the last 8 weeks, faint under 5
prompts), its share over the last 4 whole weeks (the Dev process row against the maintainer's ceiling in
`effort-ceiling.toml`, marked ▲ when over; it ships unset), the PRs
merged each of the last 26 weeks stacked by who started them (a typed ask in the request store; a
judge-review brief: a `fix-…` branch with a session record or a brief among its prompts; the judge's
auto-fix: a `fix-…` branch with no record, its sessions run headless; else no recorded ask; light grey
before the store began). The counts go to `effort-by-week-area.csv` beside the SVG, one row per week and area, unknowns blank; a rerun replaces
rows by week and area, and an area-rules change (the `rules` column) recomputes them all. Its real-bug column
stops with the last pass that listed any (23 December 2026) and isn't drawn. `effectiveness.svg` is the weekly chart. What they show
and what they can't is in [`AGENT_RECORD.md`](AGENT_RECORD.md). `chart.py` builds them in three steps:

- **Aggregate.** Per ISO week: changes reviewed, sessions, each reviewer's median wait and, once
  logged, its tokens (from the `_run` rows), PRs merged
  (merge and `(#n)` squash subjects on the pinned SHA's first-parent line), findings by
  their latest outcome (the `_finding` / `_finding_resolved` rows, joined on slug the way the rollup
  does), and how many first-parent commits on the pinned SHA touched the reviewer prompts or
  `CLAUDE.md`, the fix sessions' outcomes (`auto_fix.jsonl`), the judge's tokens, and its issues opened,
  fixed and closed without a fix in the week and open at its end, by today's labels (`open_issues`, read from GitHub). Numbers only.
- **Render.** A hand-written SVG, deterministic: same numbers, same bytes. Seven panels in two columns,
  under the stages of the findings figure, drawn like a paper figure (lettered, y axes with round ticks). At the commit:
  a changes reviewed and PRs merged; b how the findings were answered, as shares; c share fixed before commit, one line
  per reviewer; d median review wait, per reviewer. On the list and at night: e the judge's issues opened and closed, with
  how many were still open (a note when GitHub couldn't be read); f the bugs fix sessions took, by outcome. Cost: g
  tokens, the reviewers', the fix sessions' and the judge's, once a whole week is logged, until then a note. How to
  read it is listed beside g (`_key`). Numbered dotted rules on the week panels mark `EVENTS`. What
  each counts: [`AGENT_RECORD.md`](AGENT_RECORD.md). The week still running isn't drawn (it's
  in the JSON). Partial and
  low-session weeks are hollow points on dashed segments with a `*` (leading low-session ones aren't
  drawn); a week with no token data gets a `*` at g's baseline. Fixed is sky blue, what is filed,
  opened or handed back vermillion, what ended without a fix a figure
  neutral (`chart.ANSWERS`, `ISSUE_FLOW`, `FIX_OUTCOMES`), the reviewers Okabe-Ito swatches from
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
  push writes nothing, so the next run tries again.

`raw.githubusercontent.com` serves the SVG as `image/svg+xml` with a 5-minute cache, so a push
shows in `AGENT_RECORD.md` within minutes. If the branch is deleted, the images break until the
next Monday (or `pixi run effectiveness-chart -- --push`) recreates it.

## Commands

| | |
|---|---|
| `pixi run agent-found` | File a wrong result ordinary use hits, or a defect a real run hit (`--where path:line --body-file F`; `--add-to N` / `--new-cause`; `--dry-run` prints it) |
| `pixi run judge-review` | Your queue: the questions, the work the nights won't take (`[f] fix now` opens a briefed session), after any staged fixture cut; `--all` also shows what the nights have in hand |
| `pixi run judge-review --auto` | Work the `fix` issues and the `decide` ones you answered, unattended, one PR per session (`--limit N`, `--dry-run`, `--detach` to run in the background, `--resume-stopped` for worktrees a run fixed but stopped before recital) |
| `pixi run judge-rejections` | Rejected findings checked so far, and those the maintainer is said to have kept; `-- --disown <slug>` for one they didn't. Until late January 2027 |
| `pixi run judge-verify -- --only N,M` | Verify those issues; prints, never writes. `--write` is the nightly step: file, verify, answer on the issues |
| `pixi run judge-deps` | Work the red Dependabot / `update-deps` PRs unattended, one PR each (`--limit N`, `--dry-run`) |
| `pixi run judge-rules` | Helpers the recital said were written again, by sessions (`--days N`, `--sessions N`); no model call |
| `pixi run judge-coherence` | The whole-repo coherence counts, printed |
| `pixi run judge-fixtures` | Open fixture requests and the images that match; `-- --cut` stages a cut of each |
| `pixi run requests` | A local request-ledger draft now; `-- --publish` opens the PR with it once read; `-- --dry-run` prints it |
| `pixi run judge-run-reviews` | The run reviews the next intake would log and the agent causes per guide, printed; logs nothing |
| `pixi run effectiveness-chart` | Render the public charts to `~/.cecelia-effectiveness/chart/`; `-- --dry-run` prints the push, `-- --push` publishes to `judge-assets` |

On the usage limit, `judge-verify` prints one line with when it lifts
(`judge-verify: usage limit — lifts 2026-10-07T01:40+11:00: …`) and exit 75, not a traceback.

Timer install, adjust and uninstall steps: [`scripts/judge/systemd/README.md`](../../scripts/judge/systemd/README.md).
