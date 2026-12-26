# Request ledger — what the maintainer asked for, recorded with the PR that did it

**Since 25 December 2026** the read comes before the PR, on the maintainer's machine, and the month pages are folded
and grouped by area (decision 7). Before that the maintainer read the open PR, whose text was public already: the
repo is. #3291 was closed unmerged for this. Where a passage below still says the ledger PR is what the maintainer
reads and cuts, decision 7 holds.

**Since 24 December 2026** ([`JUDGE_BACKLOG_PLAN.md`](JUDGE_BACKLOG_PLAN.md) S7) the nightly fix window runs it (`requests --nightly`), a ledger PR once a
calendar month with every waiting entry, and the recovery of missed PRs once a week whether or not one is open. *Weekly*,
and the ~60-entry cap below are how it ran before.

Status: **built** (P1a #2715, P1b #2716; recovery of missed creates and P2 links 2026-12-10). The
guard captures to the local store, and `pixi run requests` publishes it through a weekly ledger PR the
maintainer reads (before the judge pass, `cron_pass.sh`); the first one was #2826, closed unmerged
after the maintainer's read: judge-review's briefs read as typed asks, and entries headed by the
ask's time read as random prompts on a random day. Entries are now headed by their PR and ordered by
merge date, and code-written briefs are dropped (decisions 6, 7). The backfill ran on 2026-12-11
(547 records, 374 asks); its oldest ask is from 2026-11-09, so 2026-11-03 to 11-08 is lost. The
first 60 entries ride in #2891 itself, offered under its `fix/` branch; `generate` waits while any
offered branch is open or unsettled, so the weekly run can't offer them a second time. Revised after the maintainer read the P1a sample: capture stays
local, and a weekly ledger PR the maintainer reads is the only place an ask is published. A side
outcome of [`../archive/REQUIREMENTS_PIPELINE_PROMPT.md`](../archive/REQUIREMENTS_PIPELINE_PROMPT.md):
its banner holds the session-pattern numbers this plan starts from. The brief's own asks (window
inventory, dispatcher, trust tiers) are not answered here.

## Goal

A public history of what the maintainer asked Claude Code for, in their own words, and which merged
PRs answered each ask. It serves transparency about the dev process: the project is openly
AI-assisted, and the asking is part of how it was built (`docs/archive/README.md`). The briefs in
`docs/archive/` cover a few dozen big asks. The ~10–25 sessions a day that go from a screenshot to a
merged PR leave no record of the ask, only the agent's PR body.

Not a work queue, not triage, not a cockpit. Parking sessions for an overnight release is a separate
question (brief banner, point 4).

## Why capture at PR time, and publish later

Claude Code deletes transcripts after 30 days by default (`cleanupPeriodDays`). On 2026-12-03 the
oldest one left is from 2026-11-03. A ledger mined from transcripts afterwards keeps losing a day a
day, so the ask is copied out when the PR is opened.

It is not published then. The P1a sample (110 blocks from 11 sessions) showed what no scrubber can
catch: project and lab names, unpublished experiment details, and remarks about where data lives. A
PR body is public the moment the PR opens, and "merge when green" sessions merge before anyone reads
it. So capture writes to a local store, and the maintainer's read of a weekly ledger PR is the
publish gate.

## Decisions (2026-12-03, revised after the P1a sample)

1. **The record is merged PRs, grouped by ask.** An ask enters the ledger only when a PR that came
   from it merges. Asks that ended in an answer, or were dropped, are not recorded. One ask often
   yields several PRs (77 of the sample's 110 PRs had no new prompt since the session's previous
   PR). A PR with no new prompt belongs to the session's latest ask, and the ledger lists the ask
   once, with all its PRs merged by the draft under it (7).
2. **Captured by code, verbatim, into a local store.** The Bash guard
   (`.claude/hooks/claude_attribution.py`) computes the block at `gh pr create` and writes it to
   `requests/` under `state_dir()` (`cecelia.effectiveness.state`: `~/.cecelia-effectiveness/`,
   beside the judge's other local state, moved by `CECELIA_EFFECTIVENESS_LOG` for tests). Each
   record holds repo, branch, session id, the ask's first prompt time and a status (`pending`,
   `published`, `withheld`). It also keeps every approval in its window (`approvals`: time and
   clauses, both approval-only prompts and a cut trailing run), local data for a later approval
   or auto-merge tier, never published. It
   neither blocks the create nor touches the PR body. Not the
   worktree's git dir: `prune-worktrees` removes a worktree once its PR has merged, before the
   weekly run reads it.
   - **Matching a record to its PR.** The repo wires only `PreToolUse` hooks, so the guard never
     sees the result of the create it guards. The record keeps the branch (`--head`, or the
     worktree's current branch), and `pixi run requests` finds the merged PR for that branch with
     `gh`: the first one created after the record's time, since a branch name can be reused. It
     extends `git_context.merged_pr_heads()` (which already runs `gh pr list --head … --state
     merged`) to return creation time, title and merge time, rather than adding a new `gh` call. That
     needs no transcript, so it works after the 30 days too.
   - **Every create gets a record**, including one with no new prompt. It carries the session's
     latest ask, key and prompts, so the generator lists its PR under that ask, once (1),
     unless the ask was already published or cut (7).
   - **The ask key is the session id plus the ask's first prompt time,** never one per record. A
     failed create and its retry write two records with the same key and branch, and they resolve
     to one PR, so the ask appears once.
   - **Sessions on other machines** (the lab box) write to their own store, which the generator
     never reads. Their asks are not recorded. That is a stated non-goal, not a silent loss: the
     maintainer's sessions run on the dev machine.
   - The transcript is the main session's (the hook event's `transcript_path`), even when a
     subagent runs the create. A subagent's own transcript has no human prompts. The PR URL,
     though, is only in the subagent's transcript, so success is read from both.
   - Prompts are filtered with `claude_sessions.typed_by_a_person`, plus the builder's own checks
     for what that function lets through: headless (`sdk-cli`) prompts, `/compact`-style and `!`
     shell commands, and briefs code wrote (`request_block.is_generated`, decision 6).
   - The paste placeholder (`_PASTE_RE` → `[pasted]`) moves from `scripts/agent_eval/codrive_record.py`
     into `public_text`, and `codrive_record` imports it, as it already imports `claude_sessions`.
3. **Which prompts.** This session's human-typed prompts since its last successful `gh pr create`,
   or from session start for the first. Success is a non-error result holding `/pull/<digits>`.
   "already exists: …/pull/N" and `/pull/new/<branch>` are not success, and neither moves the
   window, so a retry gets the same block. A prompt that only approves (`ok`, `go ahead`,
   `commit pr`, `watch ci and merge conflicts`, `merge when green`, and so on) is dropped. A trailing
   run of those clauses at the end of a longer prompt is cut and the ask is kept. Each prompt keeps
   its date and time.
4. **Scrubbed, then checked.**
   - Images become `[screenshot]` and `<pasted_content>` becomes `[pasted]`.
   - Home, `~/` and absolute paths (`/mnt/…`, `/media/…`; a quoted one whole, spaces and all),
     links (`<link>`), project/set/image uids, session ids, `@name`, `#N` and bare PR numbers ("2625 ci is red") go
     through `defuse`. IP addresses become `<host>`.
   - `defuse`, `leaks` and `known_uids` live in `cecelia.effectiveness.public_text`, which
     `scripts/judge/issues.py` now imports. The guard checks uids against `local_uids`, the union of
     `known_uids` over the dev projects dir and the agent-app dir. The judge's issues still
     check the agent-app dir only. The dev dir is read by `configured_projects()`, which moves out of
     `scripts/judge/fixture_requests.py` into the package with it, rather than a second reader of
     `custom.toml` `[dirs] projects`. Uids of data only on the lab box are not in
     either and are caught only by pattern (strict `defuse` rewrites a uid-shaped token to `<uid>`),
     or by the maintainer's read.
   - `leaks` learns IPs, email addresses, absolute paths and links. A block it still flags is stored as
     `Request withheld: scrubber`.
   - The guard fails open, as the hook's own rule says, so an unattended session is never stuck.
5. **User reports stay private, as far as code can tell.** A prompt that mentions `user-reports/`
   or a user report becomes `[worked a user report]`, whole. Pasted report text is already
   `[pasted]` (4). A reporter's name typed in a prompt can't be detected by code. The maintainer's
   read is the check (7).
6. **Human asks only (v1).** PRs from the judge's scripts (`judge-review --auto`, `judge-deps`,
   `judge-gaps`, the judge pass), dependency bots, and headless sessions with no typed prompt
   are not in the ledger. The ledger is for the maintainer's asks, and the judge's PRs are
   already recorded in its own logs (`auto_fix.jsonl`, `deps_fix.jsonl`, `gaps_fix.jsonl`) and
   weekly records. Listing them would need its own matching (branch shapes that overlap old
   session branches, PR lookups by number, `gh` list limits), which cost most of this plan's
   review rounds for rows nobody needs to read. A later version can add them from those logs.
   The judge's scripts open their PRs from code, so the guard writes no record for them. A
   headless session's create does write one, with no ask and the `No human request` block, and the generator
   skips every record with no ask. So does a session whose typed prompts are all approvals: there
   is no ask to show, only the `approvals` it keeps. A brief code wrote and opened an interactive session on
   (`claude "<brief>"`: judge-review's bug, bundle and rule briefs) reads as typed in the transcript;
   `request_block.is_generated` drops it, with `!` shell commands and bare slash commands, at
   capture and again at generation (every rebuilt block), so a fix session's entry is
   only what the maintainer typed in it, or nothing.
7. **Published after a read on the maintainer's machine.** `pixi run requests` takes every
   `pending` record whose branch has a merged PR and groups them by ask (1): the first merged PR heads the
   entry, its other PRs follow, then its prompts, scrubbed and checked at generation. The status, not a date
   window, decides what is picked, so nothing falls between two runs. The entries go to a **local draft**
   (`requests-draft.md` beside the store); `pixi run requests -- --publish` opens the PR with what the
   maintainer left in it.
   - **Why not read in the PR.** The repo is public, so a PR's text is out when it opens, and a cut in a later
     commit stays in the history. The draft holds what must not go out, so no part of it (the list of entries
     to check, the dropped prompts) is in the PR.
   - **What to check comes first.** An entry is marked when it has a word on the maintainer's private list
     (`requests-private-terms.txt`, local: the list names what must not be public) or matches
     `request_page.CHECKS` (words beside a removed path, ID-like strings, data file names, IP addresses,
     access words, people and unpublished work), or has a likely person's name (`request_page.names`, from the
     system word list; one that is also a word, such as `mark`, isn't found). The draft says what it looked for: an unmarked entry isn't a cleared one.
   - **Noise is dropped, and shown.** A prompt that only moves the session on (`ok. build`, a bare paste, an
     interrupt marker; `request_page.is_noise`) isn't published, and is listed at the end of the draft, so a
     bad rule shows. An ask made only of those keeps them.
   - **The month page** (`docs/requests/YYYY-MM.md`, by the first PR's merge): one folded line per ask under
     the area of Cecelia its first PR changed (`areas.area_of`, the weekly chart's rules). `<` is escaped:
     GitHub drops an unknown tag, so `<path>` was invisible before.
   - **Checked again at publish.** `public_text.leaks` runs over the edited text, and an entry that lost its
     key line, has an unknown key or leaks stops the whole publish, with the draft kept.
   - **Each entry carries its record key** in an HTML comment (`<!-- request: <session>/<ask> -->`), which
     matches records to entries when the text was rewritten.
   - **One at a time, never rebuilt.** A waiting draft or an open ledger PR stops the run: a rebuild could bring
     back a cut entry or drop an edit. The consoles (`pixi run recital-console`, `pixi run agents`) say a draft waits.
   - **The PR's branch is `requests/<date>`,** committed from its own worktree, like the judge's fixers.
   - **What was cut** in the draft is `withheld` when the PR opens. After the merge the next run marks each
     record `published` if its key is in the merged file and `withheld` if it was cut in the PR. A cut entry
     never comes back: a later PR of the same ask adds a record, and `entries` skips an ask that is over.
     A published ask isn't offered again either, so its later PRs aren't listed.
   - **The months published before** go through the same draft and publish (`--reformat`, one-off): their
     published text, scrubbed again, never rebuilt from the raw prompts.

   Only the generator writes the file, so parallel PRs never conflict on it. That conflict is why
   `docs/TODO.md` dropped its hand-kept "Fixed" log.
8. **Run by the nightly fix window, first** (since 2026-12-24; before that, by the weekly judge). `cron_pass.sh --fix`
   runs `pixi run requests -- --nightly` on the machine that has the local store: one draft a calendar month, and missed
   PRs recovered every 7 days whether or not one is open. It is plain code, so no usage limit holds it. `JUDGE_REQUESTS=0` in the unit skips it, and it logs to
   `cron/requests-*.log`.
9. **Linked where a reader looks.** From `docs/PROVENANCE.md` and the README's *How this software
   was built*, beside `docs/archive/`.

## Phases

- **P1a, capture (built).** Built:
  - the block builder (`cecelia.effectiveness.request_block`, on `claude_sessions`);
  - the shared `public_text` module;
  - the guard writing the block at each `gh pr create`;
  - `pixi run request-block --session <id>` to preview a session.

  The guard writes one record per create to the local store (2), grouped by ask (1), with the
  approval tail cut (3). The strict scrubber replaces session ids, `~/` and absolute paths, links, IPs, PR numbers
  in PR context ("2625 ci is red", "pr 2159. it has") and uid-shaped tokens no projects dir knows (a lab-box or deleted
  project's, `<uid>`; until 2026-12-11 these withheld the block, 7 of the first 60 entries), and
  withholds a block with an email (4). Tests are transcript excerpts in the real line structure with made-up text. The
  re-run sample (11 sessions) gives 32 asks over 99 PRs, none empty and none withheld.
  Absolute paths outside home (`/mnt/staging/<lab>/…`, `/media/<user>/…`) passed until 2026-12-11;
  they are `<path>` now. Known gaps: a PR number with no PR word next to it ("add it to 1901")
  passes, so does a lab-box uid with a single case change and no digit, and so does an unquoted
  path with a space in it (the words after the space) a Windows drive path outside `X:\Users\`, or a
  link with no scheme on a TLD outside `public_text._TLD` (`mylab.science/protocols`).
  All are left to the maintainer's read.
- **P1b, the ledger PR (built).** `pixi run requests` (`cecelia.effectiveness.request_ledger`) and its
  `cron_pass.sh` step (7, 8); `--dry-run` prints the entries and writes nothing. The ledger PR's
  commit sets the hook's documented `CECELIA_SKIP_RECITAL_CHECK=1` (no recital: plain generated
  text, read in the PR); every other hook still runs. Keys offered per ledger PR live in
  `requests-offered.json` beside the store. The backfill (`--backfill`) takes the branch from the
  create's `--head`; most past creates have none and their transcript's `gitBranch` is `HEAD` (the
  sessions start outside a checkout), so those records carry the PR number from the create's result
  instead, and the generator looks that PR up by number. The backfill was a
  one-off import into the store (run 2026-12-11; the transcripts left reached back to 2026-11-09):
  the same builder over transcripts since 2026-11-03, one `pending`
  record per successful create, deduplicated on session, ask and branch (or PR number when the
  create had no `--head`). The weekly runs then publish it ~60 entries at a time (7). Merged PR
  bodies are never edited. PRs older than the transcripts get no entry.
  **Recovery (2026-12-09).** The guard missed 9 creates in its first week: 5 had a `;` in a quoted
  title, which cut the hook's segment so its directory never resolved (fixed: the segment patterns
  now skip separators inside quotes), and others `cd`'d into a shell variable (`cd $W && gh pr
  create`), which no text read can resolve. So each weekly run also replays the last 14 days of
  transcripts through the backfill builder and adds a `recovered` record for every merged PR that
  no record of that window resolves to. It never reaches back before the guard's first record
  (that past is `--backfill`'s) and never re-adds a published or cut ask.
  Accepted gap: a missed later PR of an ask already published is not added either (the ask's entry
  is on main and is never rebuilt).
  The generator never publishes raw `prompts` (kept unscrubbed for re-scrubbing): since
  2026-12-11 it rebuilds each entry's block from the newest record's prompts with today's
  scrubber and check (`request_ledger.typed_block`), so what the scrubber learns reaches every
  waiting record. The stored `block` is used only for a record with no prompts.
- **P2, links (built 2026-12-10).** PROVENANCE.md, the README's *How this software was built* and its
  workflow figure's *Ask* box. (`docs/DEV.md` → *The request ledger*, with the
  store, `--dry-run` and `JUDGE_REQUESTS=0`, shipped with P1b.)

## Kill criterion

Stop and fall back to the agent's one-line summary of each ask, marked as a summary, if any of
these holds over the first four ledger PRs, from #2891 (#2826 closed unmerged and settles nothing).
Backfilled entries count: the generator mixes them with new ones by merge date. The one-off `--reformat` PR
isn't one of the four (its entries were counted already), but something private found in that read is the
third case below:
- reading takes more than ~15 s an entry;
- more than 1 in 5 entries is cut or rewritten;
- something that shouldn't be public is found in a merged ledger after the read.

The cut-or-rewritten share is what `--publish` prints, and each settled ledger PR logs what was cut or
rewritten in the PR itself (`cron/requests-*.log`). #2891, #2896 and #2992: 445 entries, none cut or rewritten. Reading time is the maintainer's own
estimate; nothing records it.

When cuts are frequent but mostly one kind a pattern can match (an id format, a path), teach the
scrubber first and count again. Names and experiment details can't be matched, so they count
straight away.

A leak found after merge is removed from the file in a PR the same day. History is not rewritten:
the repo is public, so the text may already be cached or forked. That is why the read comes
before the PR opens (7).

## Open questions

1. Verbatim, typos included, as decision 2 assumes?
2. Should `cleanupPeriodDays` be raised in the maintainer's `~/.claude/settings.json`? Capture no
   longer depends on it, but the backfill and any later session audit do.
