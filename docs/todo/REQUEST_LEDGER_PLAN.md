# Request ledger — what the maintainer asked for, recorded with the PR that did it

Status: **P1a built** (2026-12-03, branch `feat/request-ledger`): the guard captures to the local
store; nothing is published yet. Revised after the maintainer read the P1a sample: capture stays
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
   once with all its PRs under it.
2. **Captured by code, verbatim, into a local store.** The Bash guard
   (`.claude/hooks/claude_attribution.py`) computes the block at `gh pr create` and writes it to
   `requests/` under `state_dir()` (`cecelia.effectiveness.state`: `~/.cecelia-effectiveness/`,
   beside the judge's other local state, moved by `CECELIA_EFFECTIVENESS_LOG` for tests). Each
   record holds repo, branch, session id, the ask's first prompt time and a status (`pending`,
   `published`, `withheld`). It neither blocks the create nor touches the PR body. Not the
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
     latest ask, key and prompts, so the generator lists its PR under that ask, once (1).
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
     for what that function lets through: headless (`sdk-cli`) prompts and `/compact`-style
     commands.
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
   - Home and `~/` paths, project/set/image uids, session ids, `@name`, `#N` and bare PR numbers
     ("2625 ci is red") go through `defuse`. IP addresses become `<host>`.
   - `defuse`, `leaks` and `known_uids` live in `cecelia.effectiveness.public_text`, which
     `scripts/judge/issues.py` now imports. The guard checks uids against `local_uids`, the union of
     `known_uids` over the dev projects dir and the agent-app dir. The judge's issue mirror still
     checks the agent-app dir only. The dev dir is read by `configured_projects()`, which moves out of
     `scripts/judge/fixture_requests.py` into the package with it, rather than a second reader of
     `custom.toml` `[dirs] projects`. Uids of data only on the lab box are not in
     either and are caught only by pattern, or by the maintainer's read.
   - `leaks` learns IPs and email addresses. A block it still flags is stored as
     `Request withheld: scrubber`.
   - The guard fails open, as the hook's own rule says, so an unattended session is never stuck.
5. **User reports stay private, as far as code can tell.** A prompt that mentions `user-reports/`
   or a user report becomes `[worked a user report]`, whole. Pasted report text is already
   `[pasted]` (4). A reporter's name typed in a prompt can't be detected by code. The maintainer's
   read is the check (7).
6. **Unattended PRs say so.** `judge-review --auto`, `judge-deps`, `judge-gaps` and the judge pass
   are scripts, not guarded sessions, so the guard writes no record for them. The generator writes
   one instead, the first time it sees such a PR merged, and from then on the same `pending` /
   `published` / `withheld` status as a session ask decides it, so a cut row never comes back.
   Its key is `bot/<pr number>`.
   It knows them from the judge's own logs, not from branch names: `auto_fix.jsonl`,
   `deps_fix.jsonl` and `gaps_fix.jsonl` (read through their own `review.auto_path()`, `deps_fix.deps_path()` and `gaps_fix.gaps_path()`) record the PR
   URL of every PR those scripts open. Branch names can't tell them apart: 69 session branches
   were named `fix-<slug>` before `fix/` became the convention, and bug keys come in several
   shapes (`<kind>-<8 hex>`, `run-<10 hex>`, `stranded-…`). The judge pass's own PR is the one
   prefix that is unique, `judge-run/`. It moves out of `weekly.py:323` and `:353` into a
   constant and a builder, and the generator imports both. Those PRs are listed by the prefix
   mode of (7) with state merged. Each logged PR number is checked merged, with title and merge
   time, by a new `git_context.pr_by_number()` (`gh pr view <n>`, None on failure like its
   siblings). `auto_fix.pr_state()` already runs that call in `scripts/`, which the package can't
   import, so it moves into `git_context` and `auto_fix` calls it there. Only PRs merged since 2026-11-03 get a row, as for session asks.
   - A `fix-*` merge missing from the logs is not a lost bot row. It is a stopped bundle the
     maintainer finished in a session (#2480), so the guard recorded it as a session ask.

   The generator lists them as `Requested by: weekly judge` with the bug key, dep PR or gap.
   Dependabot and `update-deps` PRs answer no ask and are left out, by `deps_fix.is_bot_branch()`.
   A headless session with no human prompt gets `No human request`. These rows go through the
   same read as the rest, and are quick to read.
7. **Published through a weekly ledger PR the maintainer reads.** `pixi run requests` takes every
   `pending` record whose branch has a merged PR, groups them by ask (1), and appends the entries to
   `docs/requests/YYYY-MM.md`. Each entry is the ask's time, its scrubbed `block`, and its PRs (number,
   title, merge date). The status, not a date window, decides what is picked, so nothing falls
   between two runs.
   - **The ledger PR's branch is `requests/<date>`,** from one builder and a `REQUESTS_PREFIX`
     constant in the generator. The "is one still open" check is one `gh pr list --state open
     --search head:requests/` call, through a prefix mode added to `merged_pr_heads()` (which
     already takes a `state`). It doesn't use `recent_prs()`: that returns the newest 100 PRs,
     which a ledger PR left open for a week falls out of.
   - **One ledger PR at a time, never rebuilt.** If last week's is still open, the run does
     nothing and new entries wait in the store. A rebuild could bring back a cut entry or drop the
     maintainer's edits, and a push after the read would publish unread text.
   - **Each entry carries its record keys** in an HTML comment (`<!-- request: <session>/<ask> -->`)
     so the after-merge step can match records to entries even when the text was rewritten.
   - **The generator commits from its own worktree,** like the judge's fixers, never in the
     checkout the pass resets.
   - **The read.** The maintainer reads the diff (~40 entries a week, about 10 minutes), cuts or
     rewrites what shouldn't be public (project, lab, microscope or collaborator names, experiment
     details, a reporter's name), and merges.
   - **After the merge**, the next run marks each record `published` if its key is in the merged
     file and `withheld` if the maintainer deleted the entry. It warns, rather than guessing, when
     the merged file has an entry with no key or a key it doesn't know (a comment edited away). A cut entry never comes back. A week left unread loses
     nothing: its records stay `pending`.
   - **At most ~60 entries per PR**, oldest first, so the backfill arrives as a few weekly-sized PRs
     rather than one big one.

   Only the generator writes the file, so parallel PRs never conflict on it. That conflict is why
   `docs/TODO.md` dropped its hand-kept "Fixed" log.
8. **Run by the weekly judge, before the pass.** `cron_pass.sh` runs `pixi run requests` first, on
   the same timer (`weekly-judge.timer`, Tuesday 23:59), lock and machine as the local store. The
   post-pass steps run only when the pass succeeds, after any usage-limit waits and behind
   `judge-review --auto`'s window. Plain code needs neither, so it does not wait on them, and a
   failed pass doesn't skip it. `JUDGE_REQUESTS=0` in the unit skips it, and it logs to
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
  approval tail cut (3). The strict scrubber replaces session ids, `~/` paths, IPs and PR numbers
  in PR context ("2625 ci is red"), and withholds a block with an email or an unknown uid-shaped
  token (4). Tests are transcript excerpts in the real line structure with made-up text. The
  re-run sample (11 sessions) gives 32 asks over 99 PRs, none empty and none withheld.
  Known gaps: a PR number with no PR word next to it ("add it to 1901") passes, and so does a
  lab-box uid with a single case change and no digit. Both are left to the maintainer's read.
- **P1b, the ledger PR.** `pixi run requests` and its `cron_pass.sh` step (7, 8). The backfill is a
  one-off import into the store: the same builder over transcripts since 2026-11-03, one `pending`
  record per session branch. The weekly runs then publish it ~60 entries at a time (7). Merged PR
  bodies are never edited. PRs older than the transcripts get no entry.
  The generator publishes a record's `block` (scrubbed), never its `prompts` (kept unscrubbed
  for re-scrubbing when the scrubber learns more). Records of one ask can differ in their block,
  since each capture scrubs with the uids and PR numbers known then, so it takes the newest.
- **P2, links.** PROVENANCE.md, the README, and `docs/DEV.md` (where the store lives, how to skip a
  week).

## Kill criterion

Stop and fall back to the agent's one-line summary of each ask, marked as a summary, if any of
these holds over the first four ordinary weekly PRs (after the backfill):
- reading takes more than ~15 s an entry;
- more than 1 in 5 entries is cut or rewritten;
- something that shouldn't be public is found in a merged ledger after the read.

When cuts are frequent but mostly one kind a pattern can match (an id format, a path), teach the
scrubber first and count again. Names and experiment details can't be matched, so they count
straight away.

A leak found after merge is removed from the file in a PR the same day. History is not rewritten:
the repo is public, so the text may already be cached or forked. That is why the read comes
before the merge.

## Open questions

1. Verbatim, typos included, as decision 2 assumes?
2. Should `cleanupPeriodDays` be raised in the maintainer's `~/.claude/settings.json`? Capture no
   longer depends on it, but the backfill and any later session audit do.
