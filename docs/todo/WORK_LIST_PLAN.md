# Work list — the recital console as the front door to every piece of work

**Status:** parked (2026-12-29), nothing built, no decision locked. The maintainer revisits it on 2026-12-30, with the full
trial log of the coordinating session. Reviewed twice, then changed the same day after the maintainer opened agent view:
its list says which sessions run, not which work is finished. That version was reviewed once; the fixes from that review were not. **Extends:**
[`AGENTS_PANE_PLAN.md`](AGENTS_PANE_PLAN.md). **Next to:** [`PARK_RELEASE_PLAN.md`](PARK_RELEASE_PLAN.md),
[`ASK_QUEUE_PLAN.md`](ASK_QUEUE_PLAN.md).

## Goal

The maintainer works from one list of **pieces of work**, not 15 windows and not a list of sessions. Each row says where the
work stands, and `Enter` opens its conversation in the same terminal. A window stays for talking something through.

## What the trial and the transcripts show

A session coordinated the backlog from 26 December and logged each check (trial log, kept locally).

- **What the console missed was mostly readable by a script** (the log's own column 8): red or conflicting PRs of a
  session that had moved to another branch, PRs whose session had ended, sessions behind the usage-limit dialog shown as
  `waiting`, `needs you` lines for merged work, two open PRs that conflict with each other. There is no "on hold" state.
- **Judgement was needed for** merge order, a fix made pointless by another PR, and which question comes first.
- **The coordinating session's own faults:** its hand-kept list went stale within hours once it also did fix work; it
  passed on a wrong cause unchecked; it stops with every other session at the usage limit; a yes it relayed was refused,
  because the other session wanted it from the maintainer.
- **Answers, 15 to 29 December:** 693 typed prompts, without the 132 automatic release and resume messages stored as if
  typed. 194 (28%) open like an approval, 114 of them in six words or fewer; the rest add an instruction, a condition or a
  question. So a yes/no list could carry about one answer in six, and most need a place to type.
- **Windows:** a median of 10 sessions typed into per day; 15 windows open on 29 December, against 2 background sessions.
- **`Completed` in agent view means "not running"**: finished, failed and stopped sessions together. On 29 December it
  held 141 sessions after 39 test rows were removed: 122 with every linked PR merged, 15 with no PR linked, none with an open
  one. At least six named something left in their last summary. Looked up:
  #3053 is still open; for a rerun of six crops on the lab box, two draft questions and an HMM design question no later
  trace was found; three edited repro tests were not checked; the rest was filed, closed, dropped or a known limit.
- **Session names don't say what the work is**: `gh-pr-merge-auto-arc` appears for two unrelated ones.
- **The nearest tool is unused.** `pixi run ask` (2026-12-04) has no records; `park` has 151. Handing over a running
  conversation was taken up, starting work from a command line was not.

## What exists

| Want | Where |
|---|---|
| See which conversations need an answer, read the question, reply without opening them | Claude Code's agent view (`claude agents`): *Needs input*, `Space` to peek and reply |
| Move an open window there | `/bg`, or `←` on an empty prompt. Per its [docs](https://code.claude.com/docs/en/agent-view): running background commands and scheduled prompts carry over, a monitor stops, the session stays in its worktree |
| Open one in full, start a new one | `Enter` on a row, or the input at the bottom |
| The same from another program | `claude attach <id>` opens a conversation in the current terminal and `Ctrl+Z` returns to it; `claude --bg --name`; `claude agents --json --all`, the supported way to read session state |
| A worktree of ours plus a session in it | `ask.make_worktree`, `ask.new_ask` |
| Row per session with PR, CI against `main`, recital rounds | `agents.py`, `pixi run agents` |
| `needs you`, stalled and parked lines | `park.waiting_on_you`, `park.stalled`; `console.refresh_agents` |
| Merge when the required checks pass | `gh pr merge --auto` and the "Protect main" ruleset (no macOS check on PRs since #3454) |

Agent view shows background sessions only. It has no plans, no holds, no PR without a session, and no conflicts between PRs.

## Decisions (proposed)

1. **The console is the list, Claude Code runs the conversations.** `Enter` on a row runs `claude attach <id>`; `Ctrl+Z` comes
   back to the list. We build no reply box: a yes is typed into the conversation itself, so nothing is relayed. A closed or
   stopped session is resumed the same way; a PR with no session at all opens on GitHub, where it can be merged. A session
   in its own window can't be attached: its row says "in a window". Agent view stays available, nobody has to look at it.
2. **A row is a piece of work, not a session.** It is a PR, or a worktree before its PR, or else the session; the sessions
   are details under it. PRs share one row only when each changes exactly one `docs/todo/*_PLAN.md`, the same one, and that
   plan's header or index row names them: about a third of plan commits since 15 December touch several plans, so a changed plan
   alone proves nothing. The name is the plan's or PR's title. Everything is computed at each refresh, session state from
   `claude agents --json --all`. Stored in `state_dir()/work/<id>.json`: a hold, with its reason and an optional "until #N
   is merged", and the maintainer's "done", which counts only for the PRs and the last report it was given for.
3. **Section, first match wins for each PR and session;** a row with several stands under its most urgent one (needs you,
   stuck, moving, merged not finished, tonight, finished), so a red PR isn't hidden by a sibling that is running. A hold covers the row:
   - on hold: a hold whose condition isn't met;
   - needs you: an open question, or a session behind the usage-limit dialog in a window (only the maintainer can type there);
   - tonight: a parked record still waiting for its release, also when its last PR has merged (more work may be queued);
   - moving: a session mid-turn on it, a released session that resumes by itself (the time from the
     scheduler's own rule: by day only work started by day, else the next night), checks running, or auto-merge armed on
     a PR that is neither red nor conflicting;
   - needs you, too: a PR that is green, mergeable, based on `main` and without auto-merge;
   - merged, not finished: every PR merged or closed, but the plan's status in `docs/todo/README.md` isn't a
     finished one, or the last report names something left ("still open", "still yours", "for you", "on
     release I start"). The row quotes that line. Only the maintainer clears it, with `d` (done) or `h` (hold): a script
     can find the sentence, not judge whether it still matters;
   - finished: every PR merged or closed and nothing named as left. Folded into one count, opened with `→`;
   - stuck: everything else, with why (red, conflicting, out of resumes, no session on it, ended without a PR). Nothing
     unknown reads as moving or finished.
   The list starts with work that was live when it lands; the older sessions are not loaded as a backlog.
4. **Pairs of open PRs that conflict** (`git merge-tree`) get a note on both lines, a stacked pair included.
   **Work without a PR yet** is compared by file: a worktree with a live session, its commits since `main` plus its
   uncommitted changes, against the other such worktrees and the open PRs. A shared file gives "also changed by <session
   or PR>" on both lines. Files nearly every branch edits don't count: `areas._SKIP`, which lists them already.
5. **The coordinating session works on request only,** does no fixes and relays no yes. The scripts take over its rounds.
6. **No message board, and no sign-in for new agents.** A session is listed because it runs, and git shows what it
   changes; a board is right only while every agent keeps it up, and the coordinating session's own list went stale in
   hours. Sessions can already list and message each other (`ListAgents`, `SendMessage`), which is why the session bus was
   dropped on 2026-10-10 ([brief](../archive/CLAUDE_CONSOLE_BUS_AUDIT_PROMPT.md)); the Mycolab audit (#2787) found no need
   for agent messaging or an area guard either. The trial log has one clear case of wasted work: a stopped fix for
   #3342, in code that #3511 deletes.
7. **One rule in `CLAUDE.md` instead**, proposed wording: "Before starting a fix or feature, check the open PRs and
   `pixi run agents` (worktree, branch, PR) for the same issue or files. On an overlap, message that session
   (`ListAgents`, `SendMessage`) before you edit."
   Neither this nor decision 4 reliably catches two agents solving one problem in different files.

## Phases

- **The `CLAUDE.md` rule (decision 7)** needs no code and waits for no phase.
- **P0 — two checks before building, no code kept.** (a) A small script runs `claude attach`, on a running and on a stopped
  session, and gets its terminal back on `Ctrl+Z` in the maintainer's own terminal; also, where `←` leaves them (agent view, per its help).
  If it fails, `Enter` prints the command instead. (b) The "something left" phrases and the list of finished plan statuses
  (the index says built, done, shipped, closed, sometimes with "checks open" behind it) are written from the sessions of 29 December, then
  scored on the next 20 that end with everything merged, all read by hand. Each of the two rules is kept if at least half
  its hits are right and it misses at most one leftover in five. If neither is, merged work stays listed until `d`.
- **P1 — the list**, with row selection, `Enter`, `h` and `d`. Checked by replaying the trial's misses and the six leftovers as
  fixtures, each landing in the right section. The file comparison of decision 4 comes last
  and can be left out: the trial had one clear case. Needs a wider PR read than
  `recent_prs`: every open PR however old (it takes the newest 100 of any state), with title, body, auto-merge, base and
  head; and the owners of closed sessions, which `live_sessions` leaves out. On Windows the console reads no keys, so the
  list is read-only there.
- **P2 — `n` starts work from the list**: a line of text and a name, our own worktree through `ask.make_worktree`, then a
  background session. Making the worktree takes minutes, so it runs outside the console's loop, and a stored "starting"
  record gives it a row meanwhile. Built only once P1 is in use: `pixi run ask` starts work the
  same way and was never used.
- **Dropped: approving with a key.** With `Enter` the yes is typed into the conversation. A key would need a yes tied to the
  commit seen, and its own rules for sessions that closed or changed since.

## Did P1 work (three weeks after it lands)

The coordinating session does one unannounced round a week, as in the trial. **Keep it** if the list misses at most one
item per round that a script could have read, shows at most one wrong line, and
the maintainer says they acted on a line of it that week (asked at the round; a week with nothing to act on doesn't count). **Kill criterion:** it fails any of the three in two
of the three rounds: take the pane out. A list that is often wrong gets checked by hand anyway, and one nobody acts on is
another `ask`.

Also counted, the week after P1 lands: open windows at 10:00, 14:00 and 18:00 on working days (rows of `pixi run agents`
without `&` and `^`), 15 on 29 December. A median of 5 or fewer is the aim; above 8, the list didn't replace the windows, and
the maintainer's reason decides what changes.

## Open questions

1. Should a finished plan phase without a next one planned count as finished? [Yes; the plan's status line decides.]
2. Should a PR that changes results be marked in the list? [Yes, from the PR text's own words; it can miss one.]

## Mock

```text
── work ──────────── needs you 3 · stuck 1 · moving 2 · merged, not finished 2 · tonight 0 · on hold 1 ──
  NEEDS YOU
› Share plots                 #3523  green, not set to merge
  Remove unused judge code    #3521  green, not set to merge · conflicts with #3524
  Drawing tools                      asks: which colour for the outline?
  STUCK
  ! Worktree clean-up rules   #3524  1 check red, no session on it · conflicts with #3521
  MOVING
  ● Track flags and timeline  #3511  4 checks left
  ● Track strip               no PR  working · track_edits_api.jl also changed by #3473
  MERGED, NOT FINISHED
  ◐ Outline threshold         #3190  "rerun the 6 B-cell crops" · on the lab box
  ◐ Synthetic test phases     7 PRs  "Still open: #3053"
  TONIGHT                            nothing parked
  ON HOLD
  ‖ Re-measure after edits    #3342  until #3511 is merged
  finished 14 →
  ↑↓ move   Enter open   Ctrl+Z back   → details   h hold   d done
```
