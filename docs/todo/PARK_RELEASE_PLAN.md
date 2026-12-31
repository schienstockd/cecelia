# Park and release — hold a cleared session until evening, release them all with one command

**Status:** reviewed 2026-12-24 (*Review at three weeks*): kept, with fixes. Release and limit resume are now run by the night scheduler's tick, not their own timers ([`NIGHT_SCHEDULER_PLAN.md`](NIGHT_SCHEDULER_PLAN.md), 2026-12-18). P1 built (2026-12-03): `pixi run park / release / park-finish / parked`, the 20:00 timer, the end-of-night tidy. The 2026-12-04 and 12-05 timer runs failed before releasing anything (no `pixi` on the unit's PATH, fixed); the first release ran 2026-12-06 and hit the usage limit. P2 (limit resume) built 2026-12-07; P3 is designed in [`ASK_QUEUE_PLAN.md`](ASK_QUEUE_PLAN.md) (gate lifted 2026-12-04). **Brief:**
[`../archive/REQUIREMENTS_PIPELINE_PROMPT.md`](../archive/REQUIREMENTS_PIPELINE_PROMPT.md) (banner
point 4). **Sibling:** [`REQUEST_LEDGER_PLAN.md`](REQUEST_LEDGER_PLAN.md) records what was asked; this
plan changes how the asks are run. **Schematic:** `~/Downloads/TMP/park_release_workflow_mock.png`.

## Goal

The brief asked for "requirements in, PRs out" and fewer windows. The transcripts show the developer
already works that way by hand. The step that costs most is this one:

- **Evening release.** 10 releases in 3.5 weeks, nearly every working day between 14:30 and 18:40.
  Each release approves 6–14 sessions within 15 minutes, 94 sessions in all.
- **Windows kept open.** A cleared session sits idle a median 1.4–6 h before release, as an open window.
- **Typed approvals.** About 230 of the 1,021 follow-ups are the commit/CI/merge line. Many of them are
  these release prompts.
- **Why evening.** Released sessions work on for a median 3–14 h, and 78 of the 94 run past 20:00,
  outside the daytime usage limit.

This plan makes that one step a command: park the session when it is cleared, close the window, and
release them all in the evening with one action.

It is the smallest piece of the brief, and it stands alone. The dispatcher, question funnel and trust
tiers stay out of scope until this has run for a few weeks (see *Later*).

## What was checked (2026-12-03, Claude Code 2.1.335)

The test used a throwaway session (Haiku, two one-word turns).

- **A closed session resumes in the background with a message.**
  `claude --bg --resume <session-id> "<message>"` continues it under the same id, with its earlier
  context. It runs in the same permission mode (auto). It prints a short id for `claude attach`, `logs`
  and `stop`.
- **A window's model is not kept** (checked 2026-12-30, 2.1.358). A session started with `--model haiku` in a
  window went to the background as `opus`, the default. `claude --bg --resume <id> --model <full id>` keeps the id and
  sets the model, but only the first time: a session that was in the background before keeps the options it had, and any
  flag starts a copy (the CLI says so). So a release passes the model the first time
  (`park.model_flags`). The job folder keeps it (`respawnFlags`, seen
  after a normal start), so a retry after a crashed start should keep it too; that case was not tried. A session
  released before this fix keeps the default.
- **The session list shows it.** `claude agents --json` lists background sessions with
  `kind: "background"`, `status` (idle or busy) and `state` (e.g. `done`).
- **A session still open in a window is not resumed.** The help says `--bg --resume` on a running
  session "starts a copy and says so". Release must skip sessions whose window is still open.
- **Resume must start from a trusted folder.** In an untrusted folder it stops at the trust prompt. His
  sessions start in the workspace root, which is trusted. Resume from the session's launch `cwd`.
- **A release prompt looks typed.** The resumed prompt is stored with `origin.kind: "human"` and
  `entrypoint: "cli"`, the same as a prompt he types. Nothing in the transcript marks it as sent by
  release.
- **Merging needs no polling.** `gh pr merge --auto` waits for the required checks (the "Protect
  main" ruleset), so a session can set it once and stop. GitHub does the green-path wait, not a model.

## Decisions

1. **Park is a shell command, not a model turn.** `! pixi run park ["<message>"]` in the session:
   - It finds its own session with `claude_sessions.calling_session` (`$CLAUDE_CODE_SESSION_ID`, else
     the `/proc` parent walk), which already exists and is tested.
   - It writes `state_dir()/parked/<session-id>.json` (`effectiveness.state`, so tests get a temp
     dir). The record holds the session id, launch cwd, worktree (the newest folder in its transcript that is inside a git checkout, else the `pixi run` folder), branch,
     message, and the time it was parked.
   - Parking a session again updates those fields and keeps its `releases` list (decision 6).
   - Then it says "parked — close this window" (since 2026-12-31 it closes by itself after 3 idle hours: `close_done`).
   - It uses no tokens and needs no hook.
2. **Default message (decided 2026-12-03, autonomy added 2026-12-04):** "go ahead and work through
   the whole arc autonomously, I'm away: commit, open the PR, merge it when green with
   `gh pr merge --auto --squash`, fix CI failures and conflicts. no check-ins; stop when merged or when you
   need me."
   - It replaces his long line. The session already knows the recital and PR steps from `CLAUDE.md`.
     What it needs from the message is leave to run the whole arc alone (nobody answers a check-in
     at night), the three permissions `CLAUDE.md` withholds (commit, PR, merge), and the instruction
     to stop instead of polling CI. "Need me" is a design choice only he can make or a failing
     check the session can't fix; "no check-ins" rules out asking leave for steps the line already
     grants.
   - `! pixi run park "<message>"` overrides it for one session.
3. **Release resumes, it does not re-prompt.** `pixi run release` checks every parked record:
   - window still open (`claude agents --json` lists it, not as background): skipped and listed, never copied;
   - its PR already merged: resumed all the same (changed 2026-12-16). Sessions get parked right
     after a merge with more work queued, and a finished one costs one turn to say so. `merged` reads
     the checkout the session works in now (`session_checkout`: queued work goes on a fresh branch)
     and counts a PR merged since the release; `finish` also counts the earlier PR while the head is
     still its head (an idle session that committed nothing). Never a session whose last real turn
     the CLI stopped (limit or API error, `limit_stop`), merged or not: the stop may have cut off
     work after the merge, so `park-resume` gets that one. A resume that fails (a session that is gone)
     prints the reason and stays parked; `pixi run parked -- --drop <name>` takes it out;
   - otherwise: `claude --bg --resume <id> "<message>"` from the launch cwd, the first time with the window's `--model`.
   Release then appends `{message, time, short id}` to the record's `releases` list, and prints one line per session.
   `claude --bg` reports success before the session has started, so a start is watched for a few seconds
   first (`park.start_background`): one that crashes gets no `releases` entry, so it stays parked (a P2 resume:
   stalled, no resume counted) and the next tick that starts parked work tries it again. If Claude's background service refuses
   every start (seen on 2026-12-22, after an update replaced its program file), the pass stops there.
   Either way the reason shows in `pixi run agents`, with the command that restarts the service. While
   nothing parked starts, the weekly pass and the nightly fix don't wait for it
   ([`NIGHT_SCHEDULER_PLAN.md`](NIGHT_SCHEDULER_PLAN.md), the tick, step 5). The scheduler doesn't
   restart the service itself: the restart kept every running session the one time it was done by hand,
   too little to trust it with them unattended.
4. **When release runs (decided 2026-12-03): 20:00 by timer.**
   - It is a systemd user timer in `scripts/judge/systemd/` beside `weekly-judge.timer`, installed with
     the others by `pixi run install-timers` (links into the judge worktree; a `cp` step until 2026-12-07).
   - The service is `Type=oneshot`, so it sets `KillMode=process`. Otherwise systemd kills what is left
     in its cgroup when `ExecStart` returns, and that could include the background sessions it just
     started.
   - P1 checks that sessions survive a real timer run, and that they live in Claude Code's own
     background daemon rather than in the unit.
   - There is no evening step for him. `pixi run release` by hand stays available for an early start.
   - A day with nothing parked does nothing.
   - 20:00 leaves 4 h 45 min before the nightly fixer at 00:45.
5. **Morning is the existing console.** A released session is a live background session, so
   `pixi run agents` already shows it as a row marked background, with its PR, CI (merged, fail,
   conflict) and `asks` when its last reply is a question. Built: a dim *parked for 20:00* line under the
   rows names the sessions still waiting, and a yellow *stalled* line each released session the CLI
   stopped and nothing has resumed yet (`park.stalled`: waiting for its reset, or out of resumes; with why its last resume failed to start, if it did). A yellow
   *not started* line names each parked session whose last start failed (`park.failed_starts`). He answers with `claude attach <id>` (`pixi run parked` lists
   the ids) and can `! pixi run park` again. No new view.
6. **The ledger skips release prompts.** The released session's `gh pr create` still goes through the
   Bash guard. Release prompts look typed (see above), so the record's `releases` list is the marker.
   It is appended to and never overwritten, so a session parked and released twice before its PR
   keeps both. `request_block` drops a prompt whose session and text (whitespace-normalised) match an entry. It is then neither the ask nor one of his approvals. Without this, the boilerplate would be
   published as the ask of every released PR.
7. **Not in v1: starting sessions that were never opened** (the 48 fire-and-forget asks). They need a
   worktree and a first prompt, and they are the dispatcher question. That is P3.
8. **The night ends with a tidy (added 2026-12-03, his ask).** `cron_pass.sh` runs
   `pixi run park-finish` and then `pixi run prune-worktrees --remove` after the nightly fix window and
   after a weekly pass's fixers, and the 20:00 unit runs `prune-worktrees --remove` after releasing.
   - `park-finish` stops each released background session whose PR merged (`park.merged`, decision 3), or that is done with none of its PRs open (`park.settled`), unless it asks something (`park.asks_you`)
     and is idle, and marks its record `finished`. A stopped session keeps its conversation. Records are
     never deleted: their `releases` are the ledger's marker (decision 6) for any later rescan.
   - A live session keeps its worktree *in use*, so without the stop nothing a released session
     worked in could ever be pruned.
   - Of finished work `prune-worktrees` removes only SAFE worktrees (merged, clean, unused, older than 24 h), so a
     worktree made that day goes the next night. The fix agent's worktrees go the same way.

## Phases

- **P1: park, release, morning rows. Built 2026-12-03.**
  - Code: `python/cecelia/effectiveness/park.py`, `scripts/judge/systemd/park-release.{service,timer}`,
    the tidy in `scripts/judge/cron_pass.sh`, the parked line in `console.py`, and the drop in
    `request_block.scan`.
  - Tests: `test_park.py` (the fakes copy 2.1.335's real `claude agents --json` and `--bg` output),
    `test_judge_cron_pass.py` (tidy order, never fails the run), `test_request_block.py` (a released
    prompt is neither ask nor approval), `test_agents_pane.py`. No test reaches the real `claude` or `gh`.
  - Not yet checked on a real evening: that sessions survive a timer run (`KillMode=process`). The first
    two evenings failed before releasing anything (`pixi: command not found`: the login shell never
    reached the PATH line of `~/.bashrc`), so the unit now sets `PATH` itself, fnm's default Node included. To check: install the timer, park two sessions, and read
    `journalctl --user -u park-release.service` and `pixi run agents` at 20:05.
  - Done when: one evening release goes through with ≥5 parked sessions.
- **P2: usage limits. Built 2026-12-07.** The data: the first release (2026-12-06) sent 13 sessions at
  20:00 onto a spent five-hour window; all 13 got the CLI's limit refusal (reset 20:50) as their only
  turn and stopped, and as released records nothing sent them again. Re-armed by hand the next morning.
  - `pixi run park-resume` (`resume_limited`), on `park-resume.timer` every 15 min all day, at :05/:20/:35/:50 (not 20:00, so the release isn't
    held behind a resume pass: `release` and `finish` wait for the lock, a resume gives way): a
    released, unfinished record whose session's last turn is the CLI's `<synthetic>` limit refusal
    (`limit_stop` reads the transcript tail; `claude_cli.synthetic_limit`) is resumed with
    `CONTINUE_MESSAGE` once the limit has lifted (+2 min). The lift is the row's `quotaLimits.resetsAt`,
    else the message's clock time read as of when it was written (`parse_reset`).
  - Its background process is still alive, so a plain `--bg --resume` would copy it: `claude stop <id>`
    first (the conversation is kept), then resume. Busy or open-window sessions are skipped.
  - At most `MAX_LIMIT_RESUMES` (3) resumes per record in 24 h. A weekly limit waits for its own
    reset (its `resetsAt`, or its dated text); one whose reset can't be read is taken as an hour away
    (`RESET_FALLBACK`) and would otherwise be resumed every hour. Past that it prints `hold` and waits
    until a day has passed (the console lists it as stalled meanwhile); only the API-error cap below
    leaves a session for him.
  - **Stalled sessions (2026-12-20).** Three released sessions (19 Dec) ended on the org spend cap
    with a background task's notification after it; the newest user/assistant entry was the
    notification, so `limit_stop` saw no stop, and `finish` marked one finished on its merged PR
    while work its subagents started sat uncommitted in other worktrees. Another (16 Dec) ended on
    "API Error: The response stopped arriving", which nothing read as a stop. Now `limit_stop` reads
    the last *real* turn within the transcript's last `RECAP_TAIL_BYTES` (512 KB, about a thousand
    notifications; past that it sees none and the session reads as done, as before) and skips
    notifications, tool results, reminder-only meta and sidechain entries. It also stops on any
    `isApiErrorMessage` turn (`claude_cli.api_error`): an error has no reset, so it goes on
    `ERROR_BACKOFF` (10 min) after it with `ERROR_MESSAGE`, at most `MAX_ERROR_RESUMES` (5) times a run,
    i.e. until it is parked again (the day cap counts them too). Not "in a row": text written before a
    dropped stream is part of the failed turn, and a resumed turn's first tool calls come before it
    fails again, so no transcript entry marks progress well enough to reset a count on. Its
    backoff holds only its own session (the night's "limit holds" is the limit's alone) and counts as
    parked work still running, so the fix doesn't start early. `finish` leaves any stopped session
    open; past its cap it shows as stalled.
  - A timer, not one process waiting for the reset (the earlier design, `auto_fix.wait_for_reset`):
    it also catches a session the limit cuts off mid-night, needs no deadline, and keeps no process
    alive between passes. It ran 20:15–06:45 at first, so no resume started in his day. Dropped
    2026-12-07: three sessions re-armed by hand at 09:05 hit the five-hour limit at 10:00–10:44, it reset
    at 14:00, and nothing would have looked before 20:15 while their PRs went into conflict with main.
    A limit lifts at any hour once sessions run by day, and an open window is still never touched.
    The cost: a released session the limit stops near dawn is now resumed in the morning (≤ 3 times),
    on the same five-hour window his own windows use, which the evening release was meant to avoid.
    Read from `journalctl --user -u park-resume.service` in the first weeks: a morning `went` line
    on a day he hit the limit himself is the signal to bring a daytime gap back.
  - The units are installed as links into the judge worktree (`pixi run install-timers`), so a merged
    schedule change goes live at the next reset to main (`cron_pass.sh` reloads systemd after it)
    instead of waiting for a hand copy. That holds for units already linked: a unit added on main needs
    `install-timers` run again, and one removed leaves a dangling link and its timer enabled until
    disabled by hand.
  - Released sessions and the nightly fixer share the night's limit, and every limited record is
    resumed in the same pass a few minutes after the reset (the ~01:50 one falls in the fixer window).
    Whether the fixer is starved is read from its run log in the first weeks.
  - Each resume is a `releases` entry (`resume: true`): `waiting()` stays false (the 20:00 run never
    resends it) and the ledger drops the text like any release.
- **P3: park a new ask without opening a window.** `pixi run park-new "<ask>"` creates the worktree with
  `bootstrap-worktree` and parks a fresh session to start at release. Build only if P1's numbers show
  fire-and-forget asks still open windows. Gate lifted by the maintainer (2026-12-04): designed in
  [`ASK_QUEUE_PLAN.md`](ASK_QUEUE_PLAN.md) as `pixi run ask`.

## Review at three weeks (2026-12-24)

Counted from the 147 parked records, the transcripts and Claude Code's job files, 4–24 Dec.

- **What was and wasn't measured.** 117 sessions were released and 113 ended on their own; the usage limit held the
  other 4. Sessions with an approval typed between 14:00 and 20:00 fell from 6–8 a day to 0–4: a text match, wider than
  the *release prompts per evening* below, so it doesn't show whether ≤1 is met. Not measured: idle afternoon windows, and how
  many merged without the maintainer by morning.
- **The kill criterion's second clause was met as written, and parking is kept.** 6 of 215 sends started a copy of the
  session. The maintainer was told on 2026-12-24, with the advice to fix it rather than drop parking, and went ahead with the
  fix; the clause is restated below. In the one case read closely, both worked on the same PR and nothing was lost.
  All 6 were resumes. Reproduced with throwaway sessions the same day: Claude Code starts a copy when the session "is
  already running", and a stopped run's process outlives its place on the list by up to about a second. 2 of 13 resumes
  sent straight after a stop copied; 0 of 13 did once the process had ended or 3 s had passed. `_stop` now waits for
  the process too, up to `STOP_WAIT` in one call; 12 of 12 live stop-and-resumes with it kept their session (1–2 s each).
  A process that outlives that isn't checked again at the next pass: a copy it causes is stopped like any other.
  `_resume` stops a copy and tries again at the next pass, at most `MAX_COPIES` times in a row. While a stopped
  run or a copy is still listed, the session is neither resumed nor closed, and every scheduler tick stops a leftover copy again.
- **29 ended sessions were never marked finished:** `merged` needs their checkout, which was gone, or the record named
  the judge worktree. `settled` reads the PRs from the job file instead; on those records it closes 27, and the other 2
  opened no PR and are listed, unless the PRs they name are on `main` (`delivered`, `WORK_LIST_PLAN.md`).
- **The recital's rules changed under parked work** (#3289): each worktree runs its own hook, so a session parked before a
  rule change could commit under the old one. Hence `RULES`, sent rather than stored. Parked runs had left 70 `plausible`
  or `inferred` notes unanswered on 31 of 91 branches.
- **A session that stopped to ask could look done.** The console's `asks` sees only a live session whose reply ends in a
  question mark. Hence `NEEDS YOU:` and the *needs you* line, for a stop on a statement or a session no longer live.
- **Cancelled macOS jobs held parked PRs overnight** (#3341, #3345, #3346): the tick re-ran those of `fix-*` PRs only. It
  now covers every PR set to auto-merge.
- **Open: the queue.** 1–3 new sessions started a night on 21–23 Dec, and the oldest had waited three days. Since
  2026-12-26 the fix no longer takes weeknight time from it (`NIGHT_SCHEDULER_PLAN.md` D10).

## How we know it works

Measured from the transcripts and the ledger's approval counts, over the first 3 weeks against the
3.5 weeks before:

- **Release prompts typed per evening** (now 6–14): target ≤1. Release's own prompts don't count:
  they are dropped by the marker in decision 6.
- **Idle windows open in the afternoon** (sessions idle >1 h): target down by half.
- **Released sessions that merged without him by morning:** reported as-is. There is no baseline yet,
  so this one has no target.

**Kill criterion** (restated 2026-12-24, next look by 31 January 2027): he still types releases by hand on most
evenings, or a release loses a session's work, or a copy goes on working after `_resume` should have stopped it. If so,
drop it and keep the record. A record's `copied` lists each copy and when a tick saw it gone. The new
entries per resume sent, against 6 copies in 215 sends before, say whether the wait works.
Count the release prompts typed per evening from the transcripts by 20 January: Claude Code deletes them after 30
days. Until 2026-12-24 the clause was "a release copied or lost a session's work once".

## Later (not planned here)

These are the brief's dispatcher, question funnel and trust tiers. Decide after P1 data:

- **Released runs are short.** If most released sessions merge without him, the auto-merge tier is
  already there for parked work.
- **Released runs stall.** If they mostly stop on questions, that is the question funnel's case.

## Open questions

None. Both were answered on 2026-12-03: the timer is 20:00 (decision 4), and the line is shortened
(decision 2). Whether the short line is enough gets checked in P1: count how many released sessions
stop to ask for permission to commit or merge. Since 2026-12-04 the line says "no check-ins", which
suppresses exactly those stops, and a session told so tends to stop on a statement rather than a
question (`asks` in decision 5 only sees a trailing `?`). So count every morning row still unmerged,
whatever its last reply, split into `asks` / CI fail / conflict / other; the *Later* fork reads the
`asks` + other buckets, not the stop count.
