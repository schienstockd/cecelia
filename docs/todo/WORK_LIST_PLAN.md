# Work list — the recital console as the front door to every piece of work

**Status:** P0 run and P1 built (2026-12-30), after the maintainer's go-ahead on the full trial log; P2 built (2026-12-31); P3 (`d` ends a session) built 2027-01-02. What
differs from the decisions below is under [As built](#as-built). **Extends:**
[`AGENTS_PANE_PLAN.md`](AGENTS_PANE_PLAN.md). **Next to:** [`PARK_RELEASE_PLAN.md`](PARK_RELEASE_PLAN.md),
[`ASK_QUEUE_PLAN.md`](ASK_QUEUE_PLAN.md).

## Goal

The maintainer works from one list of **pieces of work**, not 15 windows and not a list of sessions. Each row says where the
work stands, and `Enter` opens its conversation in the same terminal. Talking something through needs no window either: `n` starts a conversation there.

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
- **P3 — `d` ends a session** (2027-01-02). What a session leaves is read in several places, and each reading builds its
  row on its own: a process running it, an open park record, Claude Code's job file, and the record of what a reboot closed.
  `d` on a session's own row stops what runs it and closes its park record (`close_done.end_session`), then writes the end as
  a fact in the row's note (`work.FINISHED`) rather than as the stamp a "done" compares against — and it is the note, not the
  stopping, that takes the row off the readings nothing else touches: the reboot and job records stay where they are. Before
  it, a `d` there was answered against whichever reading had built the row that minute — a stamp that moved on its own — so
  the row came back, and the session stayed able to act. The row is the session's whatever built it, so `d` is routed by its
  key (`work.session_of`) and not by `session_id`, which a parked row leaves empty: such a session may never have run in the
  background, so there is nothing for `Enter` to open, and a `d` read as an ordinary "done" there would leave the record
  waiting for the night run to release again. A record that never had a session (`pixi run ask --park`) is keyed by its name
  instead, which `park.unpark` also matches; there is then no conversation, so none is offered. The note lasts until the
  session does something again: brought back with `claude --resume` it is work like any other, and `follow_ends` forgets the
  end at the next reading — were it only set aside while a process runs, the note would hide the session the moment it
  stopped again. What counts is weighed against the session itself, not against a row of its own: its transcript, a park
  record made since, the time a reboot closed it. A row is the wrong thing to weigh it on, because a session on an open PR
  is shown on that PR's row, parking is a command rather than a turn, and while the console is shut there are no readings at
  all. Nothing since the end means the process that was stopped, on its way out. The whole act is all or nothing — the
  record is closed and the end noted only once nothing runs the session, which includes not being able to read that at all
  (no `/proc`: macOS, Windows) — so a `d` that could not stop it leaves everything as it was, and the console can say its
  row stays. None of `close_done`'s rules hold the end back:
  those say what a script may decide alone, and the maintainer needs none of them. On a PR's row `d` keeps its old meaning:
  a PR is not theirs to end, and its stamp (the PR's state) does not move once merged, which is the only state `d` is
  allowed on.
- **Dropped: approving with a key.** With `Enter` the yes is typed into the conversation. A key would need a yes tied to the
  commit seen, and its own rules for sessions that closed or changed since.

## As built

**P0 (a), `claude attach` from another program: passed** on 2.1.358, in a pseudo-terminal. On a running and on a stopped
background session `Ctrl+Z` came back with exit code 0 and the terminal settings unchanged. `←` leads to agent view. A session
that never ran in the background is unknown to `attach`; `claude --bg --resume <id>` without a message puts it there, idle.

**P0 (b), telling leftovers from the last report: failed, both rules are out.** No next 20 sessions existed yet, so
the phrases came from the newest 20 reports and were scored on 20 older ones, labelled by hand first (7 with a leftover).
Phrases: 4 of 5 hits right, 3 of 7 leftovers missed (limit: 1 in 5). Plan statuses: 1 hit, wrong. So merged work
stayed listed until `d`, folded into one line because about 20 PRs merge per day; since 2026-12-30 it leaves after a day (table below).

**Open:** the `CLAUDE.md` rule of decision 7 is not added; it waits for the maintainer's yes. **Still to try:** `Enter` and `Ctrl+Z` once in the maintainer's own terminal, which P0 (a) asked for.

| Decided | Built |
|---|---|
| Session state from `claude agents --json --all` (2) | The session files and `jobs/*/state.json` the console reads already: they also name the PRs a session opened |
| PRs of one plan share a row (2) | One row per PR. A stacked PR names the one to merge first, and one merged into another PR's branch is named on that PR's row, not listed as merged |
| `Enter` resumes a closed session (1) | Background sessions, running or ended, and what a reboot closed (section *open before the reboot*, or its open PR's row): `open_sessions.reopen` puts it in the background first. A question in its last reply puts it under *waiting for you* only on an open PR's row. What Claude Code or a park record already lists (needs you, stalled, parked) keeps that row. Listed: what was open at the last save before the reboot, or closed after a `pixi run pause` less than 12 h before that save. `a` reopens all of them (the maintainer, 2026-12-30), but not those on hold, marked done, or in a park record that waits, is stalled or needs the maintainer. It tells only those whose transcript ends in the middle of a turn, or that had a command running at the last save, to go on: waking the idle ones would only use up the limit. One that ended on a question comes back idle; one stopped at a permission prompt can't be told from a cut-off turn by its transcript, so it is told to go on, and so is one at a question dialog with a command running beside it at the last save. The message says that it approves nothing |
| An idle session without an open PR is *stuck* (3) | Its own section, *idle*, with Claude Code's recap: most are windows that can be closed |
| The maintainer closes the windows | Since 2026-12-31 the night scheduler closes one they were done with after 3 idle hours (`close_done`): parked, or told to merge when green and merged. A background session told so is stopped too, without the keypress `d` asks for. The cost: a request in the last reply without a `?` or a `NEEDS YOU:` line leaves the list unread. Against it the `CLAUDE.md` rule has a session fix or file what is left before it sets the PR to merge; the conversation stays. On that day 6 of 14 open windows were like that, 5 of them idle for 40 hours or more |
| A merged PR's sessions stand under its row (2) | They keep their own row: one may ask something, or be on the next task |
| An open question (3) | Any line of the last reply that ends in `?`, quoted in the row. On the 40 reports above and the windows open on 2026-12-30 it flagged 8, 7 of them real. It misses a request put without a `?`: 2 of the 20 labelled reports ask for a decision that way, so such a session stands under *idle*. Since 2026-12-31 a `NEEDS YOU:` line counts too, with or without a `?`; the numbers are from before. Only live sessions, and those a reboot closed, are read this way: another background session that ended counts through its `needs` or its parked record, so one that ended on a question without either has no row, or its PR's row lacks the question |
| Parked is matched before a green PR (3) | A parked session whose PR is green stands under *waiting for you*: merging it needs no release |
| On Windows the list is read-only (P1) | Without keys the console draws the older dashboard; `-- --work` prints the list |
| The six leftovers as fixtures (P1) | None: P0 (b) took out the rule they would have tested. The trial's misses are tests |
| Section names *needs you*, *moving*, *tonight* (3) | *waiting for you*, *running*, *parked*, which the maintainer asked for: *moving* read as written by an AI |
| The list beside the findings dashboard | One screen (2026-12-30): the dashboard's parts are a pane under the list, `f` and `l`. Three layouts were drawn from the live sessions; side by side needs about 130 columns, and questions on a second line made the fullest screen. Gone: the log's path and the context bars (the percent stays) |
| `d` only marks a row done (P1, superseded by P3 for a session's own row) | On a PR merged into `main` or its idle session it also stops that background session, when it is idle, asks nothing and has no other PR or branch open. The nightly tidy (`park.finish`) stops released sessions only; any other stayed under *idle* until stopped in agent view. Not from the folded line: a request without a `?` isn't seen by the rule, so the pane shows the end of the session's last reply, and `d` stops it only while that is on screen (else it marks the PR alone, and leaves the session's own row). Later commits or edits on the merged branch aren't looked at: `prune-worktrees` keeps them as a branch or patch, and the conversation stays |
| A worktree before its PR is a row, and one with no session on it is *stuck* (2, 3) | Its own section, *nobody on it*: worktrees with unsaved or unmerged work but no session, parked record or open PR; one whose session a reboot closed shows on that row until its `d`. Two finished night fixes stood unseen on 2026-12-30. The survey is `prune-worktrees`' own. A process running in one, or no `/proc` (macOS, Windows), hides it. `Enter` starts a session that finishes one, and it asks before it commits. For a stopped night fix `judge-review`'s `[f]` does that too, with the bugs' full brief, but its queue hides a fix the night run can still resume; the night run does not go on in a worktree that someone is in (`auto_fix._in_use`). A hold on something without a worktree (a dated reminder, a park record moved out of the parked folder) still has no row |
| Work from before the list first opened is not loaded (3) | A released session that asks something is listed whatever its age; one that ended without a PR is folded under *to look over* |
| Merged work stays listed until `d` (P0 b) | It leaves a day after the merge (the maintainer, 2026-12-30: finished work was theirs to clear by hand). The cost: a leftover that only an ended session's last report names is gone from the list with it. A hold keeps the row, which then has a day from the end of the hold; a session that still runs has its own |
| *Ended without a PR* is any session that opened none (3) | One whose final result names only PRs on `main`, and whose last reply asks nothing, counts as merged work (`park.delivered`): it leaves a day after it ended or the last of them landed, whichever is later, and `pixi run parked` and the older dashboard no longer say it needs the maintainer. The cost is the one above, and a request put without a `?` or a `NEEDS YOU:` line goes with it. The first three such rows, 5 to 20 days old, had all finished others' PRs. Naming a PR is not finishing it, hence the day |
| `n` asks for a line of text and a name, and makes a worktree first (P2) | `n` opens an empty background session at once, in the folder that holds the checkouts, and it makes a worktree when it has something to change, as a window does. The maintainer asked for it on 2026-12-31: windows stayed because the list could not start a conversation. `ask`, which hands a job off, was the wrong comparison. While nothing was sent in it, `n` opens the same one again, so a draft is kept and empty ones don't pile up; a console restart forgets which one that was. Tried on 2.1.358 in a pseudo-terminal: `claude --bg` starts without a message, `attach` opens it, and unsent text is there after `Ctrl+Z` and a second `attach` |
| `d` acts at once (P1, superseded by P3 for a session's own row) | On a row that waits for the maintainer or is on hold, or whose session is open or was closed by a reboot, it wants a second `d` (the maintainer, 2026-12-31): no key brings a row back, though a live session returns once it says something new. Left at one press: a worktree nobody is on, and the folded line, which stops no session. Since P3 every session's own row wants a second `d` — an ended one that asks nothing and a parked record included — because the second press ends the session; that row then returns only if the session is resumed |
| Files shared by worktrees without a PR (4) | Left out, as the phase allows |

## Did P1 work (three weeks after it lands)

The coordinating session does one unannounced round a week, as in the trial. **Keep it** if the list misses at most one
item per round that a script could have read, shows at most one wrong line, and
the maintainer says they acted on a line of it that week (asked at the round; a week with nothing to act on doesn't count). **Kill criterion:** it fails any of the three in two
of the three rounds: take the list out: revert its PRs, which brings back the dashboard with its scroll keys. A list that is often wrong gets checked by hand anyway, and one nobody acts on is
another `ask`.

Not counted any more: open windows at 10:00, 14:00 and 18:00 (15 on 29 December). Since 2026-12-31 finished ones close by
themselves (`close_done`), so their number says nothing about the list.

## Open questions

1. Should a PR that changes results be marked in the list? [Yes, from the PR text's own words; it can miss one.]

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
