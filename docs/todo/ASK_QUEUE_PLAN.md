# Ask queue: hand work off without sitting at a console — bug asks and plan briefs

**Status:** P1 built (2026-12-04): `pixi run ask` (`ask.py`), ask records in `park.py`, the ledger's cut; not yet run on a real ask. P2 next. Decisions 1–11 agreed; no open questions. **Brief:** [`../archive/REQUIREMENTS_PIPELINE_PROMPT.md`](../archive/REQUIREMENTS_PIPELINE_PROMPT.md)
("requirements in, PRs out"). **Builds:** [`PARK_RELEASE_PLAN.md`](PARK_RELEASE_PLAN.md) P3
(`park-new`). Its gate ("only if P1's numbers show fire-and-forget asks still open windows") was
lifted by the maintainer on 2026-12-04. **Sibling:** [`REQUEST_LEDGER_PLAN.md`](REQUEST_LEDGER_PLAN.md)
records the ask.

## Goal

Less of the maintainer's time at a live console. In his words (2026-12-04), console work "takes all
of my work time at the moment", and keeping Cecelia running should not. Measured below: at least
3.4 h a day.

Two lanes hand work to a background session instead of a window:

- **A bug ask:** `pixi run ask "…"`, with a screenshot if there is one.
- **A plan brief:** `pixi run ask --brief <file.md>`, the prompt file he works out with a Sonnet
  session (which can't see the code) for an agent to build against the real code.

Both start a **parked session**, so the session carries park's release line (whole arc, merge when
green). Parking is the only place merge-when-green comes from. `CLAUDE.md` keeps asking before every
commit (his call, 2026-12-04), and a window he opens works as it does today. He hears back only when
a session has questions or gets stuck.

## Where his console time goes

Measured from the transcripts in `~/.claude/projects/…cecelia/`, 2026-11-02 to 12-04: 33 active
days, about 111 h at a console, 3.4 h a day.

- It is a lower bound. Each typed prompt counts the minutes since his previous prompt in any session,
  capped at 10. Compaction summaries are dropped. Looking at the app and talking to Sonnet are not
  counted.
- Each session's channel comes from one Haiku pass over the 311 opening prompts.

| Channel | Share | Here |
|---|---|---|
| Plan briefs (a Sonnet-made prompt `.md`) | 29% | lane 2 |
| A feature or design question started live | 21% | stays a window |
| Research, audits of external repos and papers | 18% | stays a window |
| Bugs he saw himself | 18% | lane 1 |
| Found by the system (judge, CI, user reports) | 6% | already automated |
| Chores (worktrees, timers, docs moves) | 5% | |
| Questions about his data | 3% | |

**Approvals** ("ok go ahead", "commit pr… merge when green") take about 21 h (19%), spread over every
channel. In both lanes the hand-off is the go-ahead.

**Bug asks.** 50 sessions open with a one-shot ask ending "… merge when green". Their median is one
typed prompt, so at least half never got a second one (the brief's earlier count: 38 of 48). Each
still cost a window. 33 of the 50 carry a screenshot or point at his data or the live app. That is why
an ask runs as a normal session (decision 2), not as the judge's sandboxed fixer: that agent has no
network and no Cecelia config, so it could see none of it.

**Briefs.** 29 sessions, median 15 typed prompts (p75 32). Every one opens the same way: "in a
separate worktree. move X_PROMPT.md from downloads/prompts to docs/archive. add the banner. read it
thoroughly. get back to me…". The follow-ups that aren't approvals are design calls ("let's do b, how
would the collapsed version look"), corrections where the Sonnet session drifted, and Sonnet's replies
pasted in. The "get back to me" stop is wanted. Lane 2 batches the live back-and-forth around it.

## What exists (read 2026-12-04)

- `park.py` (`PARK_RELEASE_PLAN.md` P1, built):
  - records in `state_dir()/parked/`;
  - the release line, `DEFAULT_MESSAGE`: run the whole arc alone, commit, PR, `gh pr merge --auto --squash`,
    no check-ins, stop when merged or when you need me;
  - `release`: `claude --bg --resume`, 20:00 by timer; it skips a session that is open or busy, and
    stops an idle background run first (a bare `--resume` would copy it);
  - `park-finish` + `prune-worktrees --remove` at night.
- `claude --bg -n <name> "<prompt>"` (2.1.336 `--help`) starts a new background session and prints the
  id `claude attach / logs / stop` take. `claude agents --json` lists it.
- `pixi run agents` shows a background session as a row with its worktree, PR, CI, and `asks` when its
  last reply ends on a question.
- The ledger captures at `gh pr create` in the Bash guard, which a background session's own
  `gh pr create` goes through like a window's.

## Decisions (agreed 2026-12-04)

### Shared by both lanes

1. **One command, no model turn:** `pixi run ask "<text>" [--image <file>…] [--clip] [--park]`,
   or `--brief <file.md>` instead of the text. `--clip` saves the clipboard image (`wl-paste`, else
   `xclip`), since he pastes screenshots today. Images go under `state_dir()/asks/<id>/`, outside every
   worktree, and the prompt names them by absolute path, as a pasted image is today. Nothing of an ask
   enters a repo except through the session's own work.
2. **A fresh background session in its own worktree**, not a sandboxed job.
   - `ask` makes the worktree first (`bootstrap-worktree ask-<id>`) and records its path and branch:
     `park.merged` reads the branch the session's checkout is on, and falls back to the recorded one.
   - Then `claude --bg -n ask-<id> "<prompt>"` in that worktree. P1 checks it starts there without the
     trust prompt; if not, it starts at the workspace root and the prompt names the worktree.
   - The prompt says "work on branch `ask-<id>` in this worktree; don't create another". It keeps a
     brief's phases on one branch (decision 10), and is the branch `park.merged` falls back to when
     the checkout is gone or detached (since 2026-12-16 it otherwise follows the checkout's branch).
   - Same permission mode, plugin and MCP as a window, so it can look at the live app and his projects,
     and the same `CLAUDE.md` rules (recital, tags, CI).
3. **The record is a parked record** (`park.py`), so release, the agents pane and the tidy already
   handle it. P1 adds three things to the store:
   - An ask's record file is named by the ask id for its whole life. `save()` names others by
     `session` and `load()` drops a record without one, so both learn the ask kind. One file, never a
     second.
   - The session's UUID, looked up in `claude agents --json` by the short id `--bg` prints (three
     looks, 2 s apart); if still missing, `release`, `finish` and `--answer` take it by the ask's
     session name from the list they read (`fill_session`), `park` finds the record by name, and the ledger by the live session's name at capture, saving the id for a later rescan.
     The ledger matches on the UUID.
   - The start written as the first `releases` entry, holding the instruction text appended to the
     ask (decisions 6 and 8). Then `waiting()` is false, and the 20:00 release never resumes a
     session that stopped on his question.
   - `ask_kind`: `ASK_BUG` or `ASK_BRIEF`, `#:` constants beside `UNPARKED` / `MERGED_FIRST`; absent on
     a plain parked record. (Not `kind`: Claude Code's `claude agents --json` uses that name for
     interactive / background, read in the same functions.) `park_record` keeps the ask fields
     (`ask_kind`, the ask id, the UUID) across a re-park, as it keeps `releases` today.
   - Whether a brief is answered is read, not stored: its `releases` hold an entry after the start
     with a non-empty message (the `- {""}` filter `released_texts` already applies: an unpark
     appends an empty one). `release` appends only after a successful send, so the 20:00 retry of a
     skipped `--answer` counts too. Its end is park's own `finished`.
   With `--park` the record waits, and `release` starts it with decision 2's command instead of
   `--resume`. No new timer.
4. **Answers go through park's path.** Questions show as the `asks` flag in `pixi run agents`. He
   answers with `pixi run ask --answer <id> "<text>"` (or `--file <answers.md>`): a one-record
   `release` with his text as the message, appended to `releases`. Or `claude attach <id>` to talk it
   through.
5. **The ledger gets one new match.** The first prompt is the ask plus the appended instruction text,
   stored as a typed prompt. `request_block` drops a prompt equal to a release; for the first prompt,
   `split_prompt`'s tail step (which already cuts a trailing go-ahead off an ask, `_APPROVAL_TAIL`)
   also cuts a recorded release text, so both cuts live in one place and the ask is what is left.
   (Built for every prompt, not just the first: a later prompt that ends in a release text is
   boilerplate too.)
   `split_prompt` sees only the content today, so `_scan` passes the session's released texts down,
   compared after the same whitespace normalising as the exact match; `ask` always puts the appended
   text last, after the image paths. For a brief, the ask is the archived brief, already public in
   `docs/archive/`.

### Lane 1: bug asks

6. **The appended text is park's `DEFAULT_MESSAGE`**, so a session started from an ask and one
   released at 20:00 are told the same.
7. **Limits and tidy:** no cap on concurrent sessions in v1 (he runs 5–8 windows today); usage limits
   as for released sessions (`PARK_RELEASE_PLAN.md` P2, not built). `park-finish` stops merged, idle
   ask sessions and marks them finished, so `prune-worktrees` can take their worktrees.

### Lane 2: plan briefs

8. **A brief is an ask whose first stop is planned.** `ask --brief` does his opening ritual without a
   model turn: the worktree (decision 2), and the move into `docs/archive/` with the banner
   (`docs/archive/README.md`'s convention). The appended text is not the release line but: "read it
   thoroughly, check it against the code, write the plan (`docs/todo/README.md`'s convention), run the
   plan review, and stop with every open design question in the plan's *Open questions*: the options,
   your pick, and why."
9. **One answering round.** The stop line names the file and the count, and ends on a question
   ("4 open questions in docs/todo/X_PLAN.md — answer them?"), so `pixi run agents` flags the row
   `asks` as it does any session whose last reply ends in `?` (`ends_with_question`). He reads the plan, not the chat, and
   answers all of them at once (decision 4). His answers go with the build line, and the two together
   are stored as the record's message, so a later release (a busy or attached session is skipped and
   retried at 20:00) never sends one without the other. The build line: build the plan one PR per phase, merge `origin/main` into the branch before
   each next phase (main squash-merges), merge when green, and stop again only on a question the
   answers don't cover.
   - An audit brief ("get back to me with the findings", no build) stops after the report. The build
     line is only sent with his answers.
   - Sonnet stays his hand-off. If he wants Sonnet's view on the questions, he pastes them to Sonnet
     and sends the reply back with `--answer`. Nothing here talks to Sonnet.
10. **A brief ends when he says so.** It merges one PR per phase on one branch, so a merged PR does
    not mean it is done. `finish`'s merged check skips brief records, which would otherwise mark a
    brief finished and drop his answer after phase 1 merged. (`release` had a merged-first skip too
    until 2026-12-16; it now resumes a merged record. `finish` still counts a PR merged before the
    release while the head is still its head, so the brief skip is still needed.) `pixi run ask --done <id>` ends it: `finish`'s per-record step without the
    merged gate. It marks the record `finished` and stops the idle background run; with a window open
    on it (he typed `--done` from the attached session) or a busy turn, it marks it and leaves the
    stop to the night tidy, and says so. `--done` then sets `stop_pending`, and `finish` gains one
    step, ahead of its skip of finished records: stop the idle background run of a record with
    `stop_pending`, and clear the flag once the stop went through or no run is listed (kept while
    the session is attached or busy) (today it skips
    finished records and nothing else stops a run, so the worktree would stay "in use" for
    `prune-worktrees` forever). Once, not every night: he may attach and keep talking afterwards. Then `prune-worktrees` can take the worktree. An audit brief,
    which opens no PR, ends the same way.
11. **A brief that needs talking stays talkable:** `claude attach <id>` opens the session as a window
    at any point. `! pixi run park` in that session updates its ask record (found by session UUID),
    never writes a second one. On a brief not yet answered it refuses and points at
    `ask --answer`, so the 20:00 release can't send the build line without them. Once answered it
    stores the build line alone (the session already holds his answers, and he may have changed one
    while attached), never `DEFAULT_MESSAGE`, which ends at the first merge.

## Phases

- **P1 — bug asks, now and tonight. Built 2026-12-04.** Checked on 2.1.336 with a throwaway session: `claude --bg -n` in a sibling worktree starts without the trust prompt, and `claude agents --json` lists it by the short id `--bg` prints, with its `sessionId`. An answer's `releases` entry carries `answer: true`, so the ledger keeps it as his words. `ask` (text, `--image`, `--clip`, `--park`, `--answer`), the
  ask record in `park.py` (`ask_kind`, kept by `park_record`), `release` starting never-run asks, the ledger's release-text cut, `agents` rows
  named `ask-<id>`. Tests in `test_park.py` style: the fakes copy 2.1.336's real `--bg` output, and no
  test reaches the real `claude` or `gh`. Touchpoints as built: `ask.py` (new, the command),
  `park.py` (+93/−28: the ask record, `release` starting never-run asks), `pixi.toml` (one task),
  `request_block.py` (the cut and its plumbing from `_scan`), `test_ask.py` (new), `test_request_block.py`. Done when: five real asks merged
  without a window.
- **P2 — briefs.** `--brief` (archive move and banner, the plan-first text), the stop line naming the
  plan's questions, `--answer --file`, the release line sent with the answers, `ASK_BRIEF`, `stop_pending` and its `finish` step,
  `--done`, `park` updating an ask record, `finish`'s merged check skipping briefs. Done when: two briefs
  went from file to merged PRs with one answering round each and no window.
- **P3 — after 3 weeks, from the data:** a notification if questions sit unanswered for hours; a
  concurrency cap if the daytime limit runs out; an `ask` from a `report_issue` draft,
  if he finds himself retyping drafts (designed then, including what the ledger keeps for one: a draft
  is unredacted and not his words).

## How we know it works (3 weeks after P1)

From the transcripts, measured as above:

- **His console time per day**, against 3.4 h, reported per channel. Reported, not decisive: reading a
  plan and writing an answer file happen outside the minutes it counts, so it falls even if those
  take as long as the chat did; and his workload moves it week to week.
- **One-shot asks started with `ask` rather than a window:** target at least half.
- **Typed prompts per brief**, against the median 15: target 5 or fewer (hand-off, one answering
  round, the odd stuck stop).
- **Asks merged with no further word from him:** reported, no target yet.
- **A follow-up fix within 48 h of a merge**, against the same rate for the 50 one-shot windows
  measured above. Before P1 is the baseline: after it he chooses which one-shots stay in windows,
  which skews a live comparison. This is the quality check: does a session nobody watches need more
  fixing than one in a window?

**Kill criterion:** after 3 weeks, per lane: briefs still take more than 5 typed prompts each, or he
judges a brief's answering round took about as long as the chat would have (asked at the review, one
line per brief); bug asks: he still opens windows for most one-shots; either lane: its PRs need
follow-up fixes clearly more often than window PRs. If so, remove `ask` and keep park/release as it
was. A lane can go alone: briefs if their PRs need rework, bug asks if he keeps opening windows for
them.

## Open questions (his)

None.

Answered 2026-12-04:

- **Desktop notification:** not until the base system runs (P1 and P2). He watches
  `pixi run recital-console`, which shows the same `── agents ──` pane as `pixi run agents`
  (`console.py`), so ask rows and their `asks` flag already reach it. Decided in P3 from the data.
- **Start now or park:** both, per ask. `pixi run ask "…"` starts it right away; `ask --park "…"`
  makes the worktree and parks it for the 20:00 release.
- **Where he types:** a terminal. A box in Cecelia's UI would mean the shipped app starts Claude Code
  sessions on the developer's machine (dev tooling inside a product other labs install), so not now.
  There is no in-app route to build on: `report_issue` drafts are written only by terminal MCP
  sessions (the in-app assistant is denied the tool, `kiwi_turn.jl:51`), so a UI box would be new
  work. Revisit if P1's data shows typing in a terminal is what keeps asks in windows.
