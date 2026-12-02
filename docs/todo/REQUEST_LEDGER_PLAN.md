# Request ledger — what the maintainer asked for, recorded with the PR that did it

Status: **planning** (2026-12-03), branch `requirements-pipeline-archive`. A side outcome of
[`../archive/REQUIREMENTS_PIPELINE_PROMPT.md`](../archive/REQUIREMENTS_PIPELINE_PROMPT.md): its banner
holds the session-pattern numbers this plan starts from. The brief's own asks (window inventory,
dispatcher, trust tiers) are not answered here.

## Goal

A public history of what the maintainer asked Claude Code for, in their own words, and which merged
PR answered each ask. It serves transparency about the dev process: the project is openly
AI-assisted, and the asking is part of how it was built (`docs/archive/README.md`). The briefs in
`docs/archive/` cover a few dozen big asks. The ~10–25 sessions a day that go from a screenshot to a
merged PR leave no record of the ask, only the agent's PR body.

Not a work queue, not triage, not a cockpit. Parking sessions for an overnight release is a separate
question (brief banner, point 4).

## Why at PR time, not from transcripts later

Claude Code deletes transcripts after 30 days by default (`cleanupPeriodDays`). On 2026-12-03 the
oldest one left is from 2026-11-03. A ledger mined from transcripts afterwards has already lost
everything before that and keeps losing a day a day. Copying the ask into the PR body when the PR is
opened puts it in GitHub, where a merge keeps it.

## Decisions (2026-12-03, proposed)

1. **The record is merged PRs.** An ask enters the ledger only when a PR that came from it merges.
   Asks that ended in an answer, or were dropped, are not recorded. A session with three PRs gives
   three entries.
2. **Verbatim, copied by code, never paraphrased.** The body carries a `## Request` section, and the
   Bash guard (`.claude/hooks/claude_attribution.py`, which already checks the model footer) computes
   it from the calling session's transcript. On `gh pr create` only (not `edit` or `gh api`), it blocks
   a body without that exact block and prints the block to paste, the same pattern as the footer line.
   The agent copies it and never writes it. The transcript is the main session's (the hook event's
   `transcript_path`), even when a subagent runs the create: a subagent's own transcript has no
   human prompts, so `caller_transcript`'s subagent branch is not used. Its entries are filtered with
   `claude_sessions.typed_by_a_person` (which already skip meta, compaction,
   tool results and task notifications). The pasted-content placeholder follows
   `scripts/agent_eval/codrive_record.py` → `events`.
3. **Which prompts.** The human-typed prompts of this session since its last `gh pr create` that
   succeeded (a tool result holding a PR URL), or from session start for the first. A blocked or
   failed create doesn't move the window, so the retry gets the same block. A prompt that is only an approval (`ok`, `go ahead`, `commit pr`,
   `watch ci and merge conflicts`, `merge when green`, and so on) is dropped. A prompt that adds
   anything else is kept whole. Each prompt gets its date and time.
4. **Scrubbed, then checked.** Images become `[screenshot]`, `<pasted_content>` blocks become
   `[pasted: N lines]`, and home paths, project/set/image uids, `@name` and `#N` go through the
   judge issue filer's `defuse`. IP addresses become `<host>`. `defuse` and `leaks` (which take the uid set from the caller)
   and `known_uids` (which gains a projects-dir argument, so the guard passes the dev dir from
   `config_dir()`'s `.env` as well as the agent-app dir) move from `scripts/judge/issues.py` into a shared module both import, and `leaks` learns IPs and email addresses. A block `leaks` still
   flags becomes `Request withheld: scrubber` rather than blocking the PR. The guard fails open, as
   the hook's own rule says, so an unattended session is never stuck.
5. **User reports stay private, as far as code can tell.** A prompt that mentions `user-reports/` or
   a user report becomes `[worked a user report]`, whole, and pasted report text is already
   `[pasted: N lines]` (4). A reporter's name typed in a prompt can't be detected: the intake repo
   records no names (`index.md` has no reporter column). That risk stays, and it is open question 4.
   P1a's sample must include at least one report session.
6. **Unattended PRs say so.** `judge-review --auto`, `judge-deps` and `judge-gaps` write
   `Requested by: weekly judge, bug <key>` (or the dep PR / gap) into their own bodies. They are
   scripts, not guarded sessions. A headless session with no human prompt gets `No human request`.
7. **The ledger is generated, one file a month.** `pixi run requests` reads merged PRs' `## Request`
   sections (`gh`) and writes `docs/requests/YYYY-MM.md`: date, request, PR, title. Only the generator
   writes it, so parallel PRs never conflict on it. That conflict is why `docs/TODO.md` dropped its
   hand-kept "Fixed" log.
8. **Linked where a reader looks.** From `docs/PROVENANCE.md` and the README's *How this software was
   built*, beside `docs/archive/`.

## Phases

- **P1a, dry run.** The block builder (on `claude_sessions`), the shared `defuse`/`leaks`, and the
  guard computing the block at each `gh pr create` and writing it to a local file, without requiring
  anything. Nothing is published. Tests use a transcript excerpt copied from a real session, not one
  written to fit. Checkpoint: the maintainer reads ~10 local blocks. That is the kill-criterion
  sample, taken before anything goes public: "merge when green" sessions publish and merge without a
  read.
- **P1b, enforce.** The guard requires the block, plus a `## Request` heading in
  `.github/PULL_REQUEST_TEMPLATE.md` and `docs/DEV.md` → *Pull requests*.
- **P2, ledger + backfill.** `pixi run requests` builds `docs/requests/` from merged PRs' sections.
  The backfill is a second source of the same generator: transcripts since 2026-11-03, matched to
  merged PRs by the session's git branch, through the same block builder. Merged PR bodies are never
  edited, and a PR with its own `## Request` section is taken from that, never from the backfill. It lands as one PR the maintainer reads before merging, since it publishes hundreds of
  blocks at once. Older PRs have no transcript and get no entry.
- **P3, upkeep.** The weekly judge pass (or its chart unit) runs `pixi run requests` and opens the PR.

## Kill criterion

If, in P1a's ~10 local blocks, more than 1 in 5 is noise the maintainer would not publish
(even after a scrubber fix), or one leaks something `leaks` missed, stop. Fall back to the agent's
one-line summary of the ask, marked as a summary.

## Open questions

1. Verbatim (typos included), as decision 2 assumes?
2. Profile names (e.g. the admin profile), external lab and microscope names: keep or scrub?
3. Should `cleanupPeriodDays` be raised in the maintainer's `~/.claude/settings.json`? This plan no
   longer depends on it, but a backfill and any later audit of sessions do.
4. Accept that a reporter's name typed in a prompt can be published (decision 5), or withhold every
   prompt from a session that touched a report?
