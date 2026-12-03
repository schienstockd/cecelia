# Park and release — hold a cleared session until evening, release them all with one command

**Status:** plan (2026-12-03), nothing built. **Brief:**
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
- **The session list shows it.** `claude agents --json` lists background sessions with
  `kind: "background"`, `status` (idle or busy) and `state` (e.g. `done`).
- **A session still open in a window is not resumed.** The help says `--bg --resume` on a running
  session "starts a copy and says so". Release must skip sessions whose window is still open.
- **Resume must start from a trusted folder.** In an untrusted folder it stops at the trust prompt. His
  sessions start in the workspace root, which is trusted. Resume from the session's launch `cwd`.
- **A release prompt looks typed.** The resumed prompt is stored with `origin.kind: "human"` and
  `entrypoint: "cli"`, the same as a prompt he types. Nothing in the transcript marks it as sent by
  release.
- **Merging needs no polling.** `gh pr merge --auto` waits for the 10 required checks (the "Protect
  main" ruleset), so a session can set it once and stop. GitHub does the green-path wait, not a model.

## Decisions

1. **Park is a shell command, not a model turn.** `! pixi run park ["<message>"]` in the session:
   - It finds its own session with `claude_sessions.calling_session` (`$CLAUDE_CODE_SESSION_ID`, else
     the `/proc` parent walk), which already exists and is tested.
   - It writes `state_dir()/parked/<session-id>.json` (`effectiveness.state`, so tests get a temp
     dir). The record holds the session id, launch cwd, worktree (the transcript's last cwd), branch,
     message, and the time it was parked.
   - Parking a session again updates those fields and keeps its `releases` list (decision 6).
   - Then it says "parked — close this window".
   - It uses no tokens and needs no hook.
2. **Default message (decided 2026-12-03):** "go ahead: commit, open the PR, merge it when green with
   `gh pr merge --auto`. fix CI failures and conflicts. stop when merged or when you need me."
   - It replaces his long line. The session already knows the recital and PR steps from `CLAUDE.md`.
     What it needs from the message is the three permissions `CLAUDE.md` withholds (commit, PR,
     merge), and the instruction to stop instead of polling CI.
   - `! pixi run park "<message>"` overrides it for one session.
3. **Release resumes, it does not re-prompt.** `pixi run release` checks every parked record:
   - window still open (live in `claude_sessions`): skipped and listed, never copied;
   - session already merged or gone: the record is cleared;
   - otherwise: `claude --bg --resume <id> "<message>"` from the launch cwd.
   Release then appends `{message, time, short id}` to the record's `releases` list, and prints one line per session.
4. **When release runs (decided 2026-12-03): 20:00 by timer.**
   - It is a systemd user timer in `scripts/judge/systemd/` beside `weekly-judge.timer`, installed by the
     same `cp` step its README documents.
   - The service is `Type=oneshot`, so it sets `KillMode=process`. Otherwise systemd kills what is left
     in its cgroup when `ExecStart` returns, and that could include the background sessions it just
     started.
   - P1 checks that sessions survive a real timer run, and that they live in Claude Code's own
     background daemon rather than in the unit.
   - There is no evening step for him. `pixi run release` by hand stays available for an early start.
   - A day with nothing parked does nothing.
   - 20:00 leaves 4 h 45 min before the nightly fixer at 00:45.
5. **Morning is the existing console.** `pixi run agents` gains a *released* section, one row per
   record: merged ✓, PR red ✗, or waiting on you ? (`claude_sessions.ends_with_question`), with the short
   id. He answers with `claude attach <id>` and can `! pixi run park` again. No new view.
6. **The ledger skips release prompts.** The released session's `gh pr create` still goes through the
   Bash guard. Release prompts look typed (see above), so the record's `releases` list is the marker.
   It is appended to and never overwritten, so a session parked and released twice before its PR
   keeps both. `request_block` drops a prompt whose session, text and time match an entry. It is then neither the ask nor one of his approvals. Without this, the boilerplate would be
   published as the ask of every released PR.
7. **Not in v1: starting sessions that were never opened** (the 48 fire-and-forget asks). They need a
   worktree and a first prompt, and they are the dispatcher question. That is P3.

## Phases

- **P1: park, release, morning rows.**
  - Code: `park.py` + `release.py`, the 20:00 timer, in `python/cecelia/effectiveness/`, `pixi run park` / `release`, and
    the *released* section in the agents pane.
  - The `request_block` drop of release prompts (decision 6).
  - Tests: skip-if-live, merged-record cleanup, release command lines, and a released prompt dropped
    from the ask and the approvals. No test reaches the real `claude` or `gh`.
  - Done when: one evening release goes through with ≥5 parked sessions.
- **P2: usage limits.**
  - A session stopped by the usage limit is resumed after the reset with "continue", once a night.
    - Its background process is still alive, so a plain `--bg --resume` would copy it.
      `claude stop <id>` first (the conversation is kept), then resume.
    - The limit message is read from the transcript's tail. `claude_cli.reset_at` gives the reset
      time.
    - The deadline passed to `auto_fix.wait_for_reset` is 04:45, the end of the fixer window
      (`cron_pass.sh` `FIX_UNTIL_SEC`). The window opened by the 20:00 release resets around 01:00.
      An earlier deadline would skip that reset, and that is the common case. Released sessions and
      the fixer then share the night's limit. Whether the fixer is starved is read from its run log in
      the first weeks. `wait_for_reset` lives in `scripts/judge/`, so it moves into the package or is
      called from a script.
- **P3: park a new ask without opening a window.** `pixi run park-new "<ask>"` creates the worktree with
  `bootstrap-worktree` and parks a fresh session to start at release. Build only if P1's numbers show
  fire-and-forget asks still open windows.

## How we know it works

Measured from the transcripts and the ledger's approval counts, over the first 3 weeks against the
3.5 weeks before:

- **Release prompts typed per evening** (now 6–14): target ≤1. Release's own prompts don't count:
  they are dropped by the marker in decision 6.
- **Idle windows open in the afternoon** (sessions idle >1 h): target down by half.
- **Released sessions that merged without him by morning:** reported as-is. There is no baseline yet,
  so this one has no target.

**Kill criterion:** after 3 weeks he still types releases by hand on most evenings, or a release copied
or lost a session's work once. If so, drop it and keep the record.

## Later (not planned here)

These are the brief's dispatcher, question funnel and trust tiers. Decide after P1 data:

- **Released runs are short.** If most released sessions merge without him, the auto-merge tier is
  already there for parked work.
- **Released runs stall.** If they mostly stop on questions, that is the question funnel's case.

## Open questions

None. Both were answered on 2026-12-03: the timer is 20:00 (decision 4), and the line is shortened
(decision 2). Whether the short line is enough gets checked in P1: count how many released sessions
stop to ask for permission to commit or merge.
