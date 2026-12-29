> **ARCHIVED — not authoritative, do not act on this.** The weekly judge's bug sweep and its issue mirror, built in October 2026 and replaced in December 2026. Its trust rules (D7, D8, D14) still hold in `scripts/judge/`. Archived 29 December 2026.
> Current: [`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md) (the design) and
> [`../ai-assist/WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md) (how it works now).

# Weekly judge — draining the backlog, and bugs as GitHub issues

**Status:** decisions locked (2026-10-07, the maintainer); a concerns review folded in (2026-10-09: D14, D15
and amendments to D2, D4, D9, D11). P1 merged (#1513), P1b merged (#1515). P2–P4 built and on: the
2026-10-09 pass ran in the issue layout. P5 audited 2026-10-09; its fixes are in (see P5). Rule proposals are answered
in `judge-review` after the bugs (the maintainer, 2026-10-09: "I will probably forget otherwise"); the
rules-only PR only carries `EFFECTIVENESS.md`.
**Superseded 2026-12-23 by [`JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md): Part 4 (pooling by root cause,
D16–D18, P6) won't be built, its S4 removed the sweep and parking (D1, D2, D4), and its S5 replaced the issue mirror: the issues are the list now, and of D7–D14 only the trust rules hold. Its S7 ended the
weekly pass and the rules-only PR: nothing carries `EFFECTIVENESS.md` to main any more, `pixi run audit-rollup` writes it by hand. Part 5 (fix bundles in
`judge-review`, D19, P7) built 2026-10-11.**
Revises how [`../ai-assist/WEEKLY_JUDGE.md`](../ai-assist/WEEKLY_JUDGE.md) handles volume and where bugs
live. The brief behind the issues half:
[`../archive/JUDGE_GITHUB_ISSUES_PROMPT.md`](JUDGE_GITHUB_ISSUES_PROMPT.md). This plan
corrects one of that brief's premises (below). The concerns review:
[`../archive/JUDGE_PLAN_CONCERNS_PROMPT.md`](JUDGE_PLAN_CONCERNS_PROMPT.md).

## Goal

1. **Nothing stacks up.** Each pass judges everything new, so the "waiting for the judge" pile can't
   grow week after week.
2. **The owner's list is short and actionable.** It holds only what needs a person: a fix to make or a
   question to answer.
3. **Bugs are tracked where GitHub tracks work.** Each bug has an issue that opens and closes with it.
   Agents never read anything an outsider could write.

## What exists (measured 2026-10-07)

- **Inflow.** Recital logs about 50 fanout findings a day (37–88 on 2026-10-01…06). Most are tagged
  `fixed_pre_commit` at commit time (107 of 131 tagged). `plausible` findings are never tagged, so
  every one reaches the judge. In the 2026-10-06 record, 119 of the 130 candidates were `plausible`.
- **The cap.** The bug sweep judges at most 40 items per pass (`bugs.MAX_ITEMS`), in one tool-less
  call. That call cost **$0.78 for 40 items** (about $0.02 each). The cap is set by the size of one
  prompt, not by money.
- **The backlog.** After the 2026-10-06 pass, 64 were "waiting for the judge" (37 from 2026-10-05,
  27 from 2026-10-06). That is a few days of inflow, and the cap clears 40 a week. The pile grows by
  design.
- **Yield.** On a judged batch of ~40 (2026-10-04, 2026-10-06), 14 were already `gone` and 10–16 were
  `dismissed`. The remaining 7–12 were `open`, and verify split those into 2–5 `fix`, 3–6 `guard` and
  1–2 `decide`. So about **5 bugs a week need a fix**, out of 100+ candidates.
- **Verify isn't the bottleneck.** 24 bugs cost $4.21 of the $10 cap, with 0 waiting.
- **Where records live.** `~/.cecelia-effectiveness/judge-runs/*.json` is the store and the only
  copy that persists. The weekly PR commits a mirror of it, but **no judge record PR has ever
  merged**: each pass closes the previous one, and `docs/ai-assist/judge-runs/` doesn't exist on main.
  The PR is a notification, not a store.
- **Records are public anyway.** Every pass pushes the record to a public `judge-run/<date>` branch.
- **Finding text links and notifies.** Measured 2026-10-09 across the store: 9 bugs carry
  `@primeuix` (an npm scope, and a GitHub account an issue body would notify) and 12 carry `#2`
  (which GitHub would cross-link to issue #2). No absolute paths turned up.
- **Guard triggers name callers, not the bug's file.** Of the 6 open `guard` bugs on 2026-10-06, 5
  read "a future client, MCP tool or direct API call sends X". The code that would make them live
  doesn't exist yet, so no file or symbol can be watched for it.
- **`EFFECTIVENESS.md` is stale on main.** It was last updated 2026-10-03. Only the weekly PR runs
  `pixi run audit-rollup`, and those PRs never merge.

## Part 1 — limits that drain instead of cap

### D1. Batch the sweep until the queue is empty, under a dollar budget

The sweep judges 40 items per call, and calls again until nothing is left or `SWEEP_USD` is spent.
Default: **$4**. A call starts only while what's spent plus its whole $1.50 budget fits, so the cap
holds: four calls, 160 items, against a measured inflow of about 100 a week. Order:
1. bugs with a landed fix (shipped in #1490; since 2026-12-21 one verify hasn't answered for);
2. carried `open` bugs;
3. oldest first.

The per-call size stays at 40, because it bounds the prompt, not the spend. On 2026-10-06 this costs
about $2 instead of $0.78 and leaves nothing waiting.

### D2. Backlog is a reported number with a trend

The PR, or the status issue (D12), says "backlog N (last pass M)". The recital console warns when
the backlog grew two passes in a row: the budget no longer covers inflow, and a person should decide.
Nothing is silently dropped.

**Measured against** the last three *pass* records in the store, by date. A failure record in
between is skipped, not a reset. The console is where you see it at every commit, not in the timer's
log. The status-issue comment (D12) carries the same warning line, from the same function.

### D3. No age-out for now

Expiring old unjudged findings would throw away signal to hide a capacity problem. With D1 the queue
drains, so expiry isn't needed. Revisit only if D2's warning fires.

### D4. `guard` leaves the work list

Today `guard` ("can't happen yet") counts as `open`: 6 of the 12 open bugs on 2026-10-06. A new
status, `parked`, keeps such a bug and its `trigger`, off the owner's list and unfiled.
- **Free check each pass:** if a commit since the verify SHA touched the bug's file, it goes back to
  verify. Otherwise it stays parked.
- **The check is a proxy, on purpose.** It catches a change to the bug's own code. It misses what
  most triggers actually name: a future caller somewhere else (see "What exists"). Recording those
  dependencies in verify is rejected (below), so a parked bug that goes live elsewhere surfaces the
  normal way, as a new finding from the commit that wires the caller. A rename fires the check once:
  the rename commit touches the old path.
- **Re-verify cap (P1b):** at most `PARKED_RECHECK` parked bugs go back to verify per pass on the
  proxy, oldest parking first; every one a landed fix names goes back uncapped (since 2026-12-21: a
  landed commit verify hasn't answered for, `record.unchecked_landed`). The rest stay parked,
  with why "…changed; waiting for a re-check slot". Superseded in part: the cap was 3 on a whole-file
  proxy, and the slots drained slower than they filled (18 waiting), so the proxy is now the function
  the bug sits in (half of those 18 sat in untouched functions), the cap 10, and `judge-review --auto`
  adds each parked bug's guard, which is how one leaves (`docs/ai-assist/WEEKLY_JUDGE.md`).
- **What remains open:** `open` then means `fix` + `decide` + `stranded` + repeated agent errors
  being fixed. That is about 5–8 a week.

### D5. Keep the weekly cadence and the verify cap

The usage-limit retry (#1465) covers the night the limit is hit. Running nightly would collide with
the overnight agent runs, which share the lock, and gain little.

### D6. Leave inflow alone (reversed 23 December 2026)

**Reversed:** `plausible` and `inferred` notes need a tag. Of 77 real result bugs, 54 had
no tag at commit, and more bugs came in than were fixed (`JUDGE_BACKLOG_PLAN.md` → *Why*, D1).

Asking the committing agent to tag every `plausible` finding would cut the inflow. But it adds
friction to every commit to save about $0.02 per item. Judging is cheaper than tagging.

## Part 2 — bugs as GitHub issues

### The premise to correct

The brief says "committed JSON stays the source of truth". There is no committed JSON (above). The
truth is the local store, and it stays that way. Issues don't add a second store next to a committed
one. They replace the weekly PR as the notification and tracking surface. The local JSON is the only
input any agent or tool reads.

### D7. One issue per actionable bug, written one way only

**The one-line model:** the JSON is the only source. Issues give each bug an id and make it
visible, and no agent ever reads one (one exception: an `agent-found` issue's body, below). The judge alone touches issues, and reads back only their
numbers and open/closed state.

**What is filed:** a bug gets an issue once it is `open` after verify, with verdict `fix` or
`decide`. Stranded commits and repeated agent errors count too.

**What is not filed:** `unjudged`, `unmerged`, `parked` (guard), `dismissed` and `gone`-on-arrival
bugs. That is about 5–8 issues a week, not 100.

**Agent-found issues (2026-12-14), the one issue the judge reads.** (Since 2026-12-24 only a wrong result or a
defect someone hit: [`JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md) D3.) An agent that sees a defect and
doesn't fix it files it with `pixi run agent-found` (`scripts/judge/agent_found.py`): the owner's
`gh`, label `agent-found`, a fixed footer, locked at once. Each pass's intake reads the **body** of
open `agent-found` issues the owner authored (REST list, the D14 GET) and logs each once as a
`agent_found_issue` event; the sweep makes it bug `issue-<n>` (`kind: agent_found`), `open` straight
to verify, with the issue already mapped. The mirror then follows it like a judge issue (labels,
close when the bug ends, reopen one it closed itself) but never rewrites its title or body. Closed
on GitHub by anyone but the judge: not planned ends the bug (`wont_fix`); completed sends it back to
verify (`settle`), which confirms it (`gone`) or finds it live, and only then the mirror reopens
the issue; until verify answers, the bug is sent back each pass, and after it the bug keeps
verify's answer (a `guard` parks it like any bug). A fix says `Refs #n` like any judge bug (D9): the key in the commit closes the issue
the night it lands on main and sends the bug back to verify, which reopens it if the bug is still live
(since 2026-12-21; before, verify confirmed first). Trust holds by the D8 argument plus
one assumption: an outsider can't author as the owner, locking keeps comments to collaborators
(comments are still never read), and collaborators, who can still edit a body, are trusted, as they
are with the code. Why: agents listed what they left
unfixed only in PR descriptions (48 of 400 PRs, 2026-11-24 → 12-14), where nothing tracked it.

**Write-only mirror.** The judge writes the issues. Nothing reads issue text back (except the
`agent-found` intake above): no bodies, no
comments, no edits. The only things read back are each issue's **number and open/closed state**,
from the REST list endpoint. The list is filtered by label `judge-bug` and creator = owner, and must
match the number in the JSON mapping.

This closes most of the brief's trust questions by construction:
- **Forged issues:** they aren't in the mapping, so they're ignored.
- **Edited bodies:** never read, and rewritten when the bug changes, so the JSON wins. (An
  `agent-found` body is read once, at intake, and never rewritten: see D7's exception.)
- **Comments:** never read.

So the brief's body-hash check isn't needed: it only exists to tell whether text that will be read is
trustworthy, and none is read (`agent-found` bodies rest on D7's collaborator assumption instead). A human edit to an issue is simply overwritten at the next change. To
change a bug, answer it in `judge-review` (D11).

### D8. Identity: the owner's own `gh`

The pass runs from a local systemd timer with the maintainer's `gh` auth, so issues are authored by
`schienstockd`.

A bot or GitHub App identity is **rejected**. It needs a stored, rotated credential and buys nothing
when nothing is read back. The trust check is mapping + label + creator, and an outsider can't author
as the owner.

### D9. Lifecycle

| Bug state (JSON) | Issue |
|---|---|
| `open` (fix / decide) | open, labels `judge-bug` + `fix` or `decide` |
| fix landed (a commit names the key), not yet re-checked by verify | closed as completed (nightly, `--landed`), comment naming the commits and PRs; reopened the night verify finds it still live. Stranded commits excepted: verify doesn't take them. Since 2026-12-21; before, it stayed open (label `fix-landed`) until verify confirmed |
| judge confirms `gone` | closed as completed, with a comment saying which pass confirmed it |
| `gone`, then live again | reopened, with a comment |
| `wont_fix` (owner, in `judge-review`) | closed as not planned |
| `dismissed` by verify after it was filed | closed as not planned, with verify's one-line effect |
| `parked` after it was filed | closed as not planned, label `parked`; reopened if it's verified live again |

**Locked on creation.** Every judge-filed issue and the status issue is locked (`gh issue lock`) right after it is
created. Only the owner and collaborators can then comment, so an issue never holds outsider text
that a fix session might pull in with `gh issue view`. The judge posts as the owner, so its own D9 comments still work. Locking
doesn't stop reactions from collaborators or edits by the owner, and it doesn't need to. The fix
brief also says "don't read the issue; the brief is the whole task", as a second guard.

**Closing comes only from the judge.** Fix briefs say `Refs #N` and name the bug key, never
`fixes #N`. If a merge keyword closes the issue anyway, the next pass reopens it, unless the judge
confirms `gone` in that same pass or a commit naming the key landed and verify hasn't answered for it
yet (the row above). The state comes from the JSON. An `agent-found` issue closed
as completed by anyone but the judge sends its bug back to verify instead (`settle`), and the
mirror reopens it if verify finds it still live; closed as not planned, the bug is `wont_fix`.

### D10. Idempotency: intent first, then reconcile

1. The pass writes `issue: {"status": "pending"}` into the JSON.
2. It creates the issue, with the bug key in the title: `[fanout-81bf20cf] …`.
3. It records the number.

**Recovery:** if the pass dies between steps 2 and 3, the next pass finds the issue by key through the
**list** endpoint (consistent, unlike search, which lags) and adopts it.

**On a usage-limit retry:** the attempt that hit the limit files nothing. Filing happens after verify,
at publish time.

**Throttle:** every write (create, lock, label, comment, close) waits 1 s after the last, and at most
100 creates per mirror run (was 20 until 2026-12-16: it bound every pass from 11-10, up to 87
waiting). More than that is reported, not filed. The cap guards against a runaway pass; it is not a
pace. A secondary rate limit is retried after 60 s.

### D11. What an issue body says, and what never goes in

**Built from structured fields only:** the bug key, `file:line` on `origin/main`, the verdict, its
one-line effect, and evidence `file:line` references. The template places each; nothing is pasted
whole. The finding's free-text description is the one prose field. It sits in a quoted block marked
as reviewer output.

**Defused in every prose field:** `@name` and `#N` go inside a code span, where GitHub neither
notifies nor cross-links. Home paths (`/home/<user>`, `/Users/<user>`, `C:\Users\<user>`) become
`~`; a system path such as `/opt/homebrew/bin` stays, since it names no one and is often the point
of the finding. Project and image uids (the ones on this machine) become `<uid>`, and text from
agent transcripts is left out. Agent-run errors carry the tool + HTTP status + the error's template
(the repeat key's form), not the raw message.

**Backstop:** after the template is filled, a regex pass looks for a bare `@name`, a bare `#N`, an
home path or a uid. A hit means the bug is **not filed**; the status comment reports it. A
backstop that only logs would let the one it missed through.

**Transport:** bodies reach `gh` through `--body-file`, never argv.

This is new exposure. D12 stops the weekly record push, and the `judge-run/*` branches go with it,
so the issues become the only public copy of finding text. That is why the rules above are
load-bearing rather than tidy.

### D12. The weekly PR exists only for rule proposals

- **Rule proposals:** the PR is opened only when the pass has proposals. It holds those diffs and
  `EFFECTIVENESS.md`, so the rollup reaches main when the PR is merged.
- **Every pass:** one pinned **Judge status** issue gets a comment: bugs filed, closed and reopened,
  bugs held back by the D11 backstop, backlog and trend (with D2's warning line when it fires), and
  spend. That's one notification a week instead of a PR you close unread.
- **Failed passes:** a FAILED pass comments there too.

The rendered `.md` record stays, written next to the JSON in the store. `judge-review` and fix
sessions read the JSON. It is no longer committed.

### D13. Backfill once, then steady state

Only the bugs open at switch-over with verdict `fix` or `decide` are filed, about 7. They are filed
once and throttled. `unjudged` bugs are never backfilled. D1 judges them, and the ones that come out
`fix` or `decide` are filed then.

### D14. The `gh` runner allows a fixed list

The injectable runner (P2) passes through only `issue create`, `issue edit`, `issue close`,
`issue reopen`, `issue comment`, `issue lock`, `label create`, and a bare-path GET of `user` or this
repo's issue list (the REST list D7 reads; `gh issue list` with an author filter goes through
search, which lags). Anything else raises and fails the
pass's issue step, loudly, the same way a failed judge call is reported. The token is the owner's
full-scope one (D8), so the allowlist is what bounds what the pass can do.

### D15. The local store has no backup; this is how it recovers

The store is the only copy once D12 lands. It gets **no backup**:
- the issue mapping is rebuilt from the issues themselves, by key in the title (D10's reconcile);
- verdicts are re-earned: a fresh store judges everything again, at about $4 sweep + $4 verify;
- `review.jsonl` (owner answers) lives in `~/.cecelia-effectiveness/` beside it and has the same
  exposure. It's the one thing that can't be re-earned, and is small enough that a person who cares
  copies it.

Revisit if the store is ever lost for real.

## Part 3 — `judge-review` on the new layout

- **Queue:** built from the JSON, as now (#1417's order: `fix`, then answered `decide`, then the
  rest). Parked bugs are left out. Each bug shows its issue link. If its issue isn't in the mapping or
  isn't owner-authored, it is flagged as **issue missing**, never read.
- **Answers:** go to `review.jsonl` as now. The next pass mirrors them, so there is one writer to
  issues:
  - `wont_fix` closes the issue;
  - a decide answer becomes a comment;
  - `fix_session` adds label `in-progress`.
- **Fix brief:** from the JSON, as now, plus `Refs #N` (no closing keyword). It must still name the
  key in the commit, because landed-fix detection relies on it.
- **Rule proposals:** stay PRs, kept out of the bug queue, as now.

## Part 4 — pooling by root cause (proposed 2026-10-11)

**What the 2026-10-09 record shows.** 24 open rows hold about 17 bugs: B16/B19, B29/B31, B33/B58,
B56/B66 and B49/B51/B64/B67 each describe one defect. Each row gets its own issue (D7) and its own
`fix now` session. The sweep pools by `(file, enclosing function)`, else `(file, "line N")`, and
misses all of these for three reasons:
- **No name for the function.** `enclosing.py` doesn't recognise a property-assignment arrow
  (`;(window as …).__cceceliaViewerCapture = () => {`) or a callback (`onMounted(() => {`,
  `computed(() => {`). The key falls back to the exact line, so B16 (line 4562) and B19 (line
  4561), raised at the same commit, are two bugs.
- **No function at all.** B29/B31 are template lines 604/605 of `BatchMoviesPanel.vue`.
- **One cause, two sites.** A caller and its callee (B33/B58), the capture path and the landscape
  snapshot (the `labelName`→`maskName` four), the same default in two tasks (B56/B66). No positional
  key can join these.

Every pair shares a branch or a file, so `verify.groups` already gave each pair to one agent, with the
code. That agent is the cheapest place to decide that two rows are one bug.

### D16. Verify names duplicates

Verify's schema gains an optional `same_as: <key>`: this bug is the same as another BUG in the
prompt, so **one fix, or one answer, settles both**. A shared pattern that still needs a separate edit
at each site is not `same_as`. The pass merges each duplicate into its lead with the sweep's `_merge`
(`sources` + `also`). The duplicate's descriptions then travel in the fix brief and the issue body, and
its issue closes through the mirror's existing merged-row close (`issues.py`, "Merged into the
judge's bug"). The lead is the oldest row. A `same_as` that names a key
outside the group, names itself or forms a cycle is ignored. A merged bug stays open until verify
finds every pooled finding fixed: their descriptions are in its prompt already (`also raised:`).

**Cost:** no extra agent. Each prompt grows by one sentence of brief.

### D17. Carried open bugs join as context

A new finding often duplicates a bug that's already open: the fanout runs again on the next commit.
Each verify group also lists up to `CONTEXT_MAX` (8) carried `open` bugs that share its branch or
file. They're marked as already verified and are only targets for `same_as`. Verify gives them no
new verdict.

**Backfill:** once, `pixi run judge-verify --pool-open` sends today's open list through verify's
grouping, asking only for `same_as`. On the 2026-10-09 list that's about 8 groups, ~$2.5.

### D18. Name property-assignment arrows

`_BRACE` in `enclosing.py` learns `obj.prop = (…) =>` and `obj.prop = function`, and uses the last
property name as the symbol. Callbacks stay unnamed: there's no name to find at the next SHA. This is
for the excerpt, not the pooling (D16 covers that). With no symbol, the excerpt is a window around
the line instead of the whole function, and a moved line isn't followed.

## Part 5 — fix bundles in `judge-review` (built 2026-10-11)

**The ask (the maintainer, 2026-10-11):** working the list one bug per session is tedious, and some bugs
touch sites close enough that one agent could fix them together. Part 4 joins rows that are *one*
bug. This joins *different* bugs that one session should work together.

### D19. Bundle the work list by verify's grouping

`judge-review` joins work items that share a reviewed branch or a file into one card, using
`verify.groups` and its `GROUP_MAX` (8). That's the same grouping that already gave them to one
verify agent, so no agent call is spent on it. `[f] fix now` starts one session on `bundle_brief`:
- every bug's brief;
- confirm each one, and leave any that isn't real;
- one worktree, `fix-bundle-<first key>`;
- each fixed key named in the commit that fixes it, because landed-fix detection is per bug;
- end by listing which keys it fixed and which it left.

Each bug gets its own `fix_session` event, so the issue mirror labels each issue, and one undo takes
them all back. `[s] one by one` splits a bundle for the session. A bundle has no `[w]`: won't-fix is a
per-bug answer, made after splitting. A decide bug you answer joins its bundle at once, because the
queue is re-bundled after every answer.

**Kept as it was:** `pending()` and the record stay per bug. Bundling happens only in the terminal
queue (`bundles`), so the weekly pass, the issue mirror and the counts see no change.

**On the 2026-10-09 record:** 19 open work cards become 10. The bundles are:
- the 7 `ViewerWindow.vue` / seg-preview bugs;
- BatchMovies, B29/B31;
- notebooks install-scope, B33/B58;
- the `perTimepoint` default, B56/B66.

**What it misses:** bugs on one topic that share neither branch nor file. B2 (`_find_julia`) is an
install bug like B33/B58 but stays single.

## Phases

Each phase ships alone, P1 first, because it's the problem that bites now. Every phase also checks
that `pixi run judge-review` still offers the right work list on a real record and a `--no-judge`
pass, and extends it in the same PR if not.

### P1 — drain and park (Part 1)

D1 batched sweep under `SWEEP_USD`, D2 backlog trend + console warning, D4 `parked` with the
touched-file re-check.

**Checkpoint:** one real pass leaves 0 waiting, with spend in the record.

### P1b — cap parked re-checks (D4)

`PARKED_RECHECK` in `scripts/judge/bugs.py`, oldest parking first. Test: 5 parked bugs whose files
all changed send 3 to verify, keep 2 parked with the waiting-for-a-slot reason.

### P2 — the issue mirror (D7–D11, D13, D14)

`scripts/judge/issues.py`: create, update, close, reopen and lock, the key-in-title reconcile, body
template + redaction + backstop (D11). All of it goes through an injectable `gh` runner with the D14
allowlist, so tests use a fake.

**Tests:**
- a forged issue with a copied key;
- an issue the owner edited;
- a crash between create and record (adopted, not duplicated);
- a rerun (no duplicate);
- a merge-keyword close reopened;
- redaction: `@primeuix` and `#2` come out in code spans; an absolute path and a uid are stripped;
- the backstop: a template that leaks a bare `@name` files nothing and reports the bug;
- the body goes through `--body-file` (the fake runner sees no body in argv);
- lock: every create is followed by a lock;
- the allowlist: a `repo delete` or `pr merge` through the runner raises.

**Checkpoint:** a `--dry-run` that prints what it would file, against the real store. The maintainer reads it
before the first real filing.

### P3 — `judge-review` on issues (Part 3)

Extend `test_judge_review.py` with: an issue missing from the mapping, a forged issue, and an edited
issue (ignored).

### P4 — PR only for rules, status issue (D12)

`WEEKLY_JUDGE.md` is rewritten at this phase.

### P5 — audit the whole loop (the maintainer, 2026-10-09)

Once P1–P4 are in: one audit of the pass end to end, against real records and a real pass. It covers
sweep, verify, parking, the issue mirror, `judge-review` and the status issue. It looks for what the
phases broke between them, not inside any one.

**Outcome:** audited 2026-10-09 against the 2026-10-09 pass. Fixed: issue bodies link the bug's own
commit (the run SHA churned every body weekly and pointed 12 of 19 links at the wrong line); closing
follows the open judge issues GitHub lists, so a pass that skipped the mirror leaves nothing open; the
excerpt judge's `not_a_bug` sends a verified `fix`/`decide` bug back to verify instead of dismissing
it; a close comment names who dismissed; bugs held back by verify's cap are said in the status
comment, record and PR; answers given to an older record mid-pass apply; the issue layout is the
default; a failed mirror or status comment warns in the recital console; an over-cap bug says so and
gets its answer comment when filed; `in-progress` lasts one pass; a pass without proposals leaves the
open rules PR alone; a rule's findings count only after its section's last edit.
Left alone: `fix-landed` coming off a week later is intended (a re-verified open bug means the fix
didn't fix it); a key the sweep judge never answers stays `unjudged` with no repeat yet, revisited if
the same key goes unanswered twice.

### P6 — pooling by root cause (Part 4)

D16–D18. **Tests:**
- a `same_as` merges into the lead with `sources` + `also`, and the duplicate's issue closes
  through the existing merged-row close;
- a `same_as` outside the group, onto itself, or in a cycle is ignored;
- a context bug (D17) keeps its verdict, and its key gets no new verdict;
- `enclosing` names `;(window as X).foo = () => {` as `foo`.

**Checkpoint:** the backfill on the 2026-10-09 open list pools the five sets above and leaves B47 and
B50 on their own (24 rows → about 17). The maintainer reads the merges before the first pass that closes
issues.

### P7 — fix bundles (Part 5, D19)

Built. `scripts/judge/review.py`: `bundles`, `bundle_brief`, the bundle card, `[s]`, and undo of a
whole bundle. Tests: `BundleTest` in `test_judge_review.py` covers:
- a shared branch or file bundles, and the rest stay single;
- the `GROUP_MAX` split;
- one brief and a per-bug event each;
- one undo for all;
- split;
- skip.

## Rejected

- **A generated index instead of issues.** It would have to be committed to be seen, which needs
  the weekly PR this plan removes. It has no native close or notifications either.
- **Reading issue comments or bodies back** as owner answers: an outsider can write there.
  Answers come only through `judge-review`.
- **Filing every candidate:** 100+ a week, mostly gone or dismissed.
- **A bot identity:** see D8.
- **Age-out, nightly passes, tagging plausible findings:** see D3, D5, D6 (tagging was adopted later, see D6).
- **Verify records the files or symbols a trigger depends on** (concern 5): the triggers are prose
  about callers that don't exist yet, so there is nothing to record. The cap (D4) bounds the cost of
  the proxy instead.
- **Watching the bug's function instead of its file:** no trigger names the bug's own function, and
  it would miss callers in the same file.
- **A backup of the store** (concern 4): see D15.
- **Pooling by `(file, branch, commit)`** (2026-10-11): that groups by the fanout pass that raised
  the findings, not by bug. One diff on one big file raises distinct bugs (B47 and the
  `labelName` four are both in `ViewerWindow.vue`), and an over-merge hides one from the owner.
- **Bundling by topic with an agent** (2026-10-11): it would catch B2 with the install bugs, but a
  call per review session costs more than the cases it adds. Revisit if singles on one topic keep
  turning up.
- **A separate clustering call over the whole open list:** it would judge from descriptions without
  the code, and it costs a call. Verify's groups already put each observed pair in front of one agent
  with the code. Revisit if duplicates turn up that share neither branch nor file.

## Answered (the maintainer, 2026-10-07)

1. **Sweep budget (D1):** $4 a pass.
2. **Parking `guard` bugs (D4):** yes, off the list with no issue, re-checked when their file changes.
3. **Notifications:** about 5–8 issues a week plus the weekly Judge status comment is fine.
4. **`EFFECTIVENESS.md`:** the judge keeps generating it. It reaches main through the rules-only PR
   when there is one.

## What would change this plan

- **An over-merge in `judge-review`** (a pooled row that one fix didn't settle): add a `split`
  answer that un-merges the row and pins the pair apart.
- **D2's warning fires two weeks running:** inflow outgrew the budget. Raise `SWEEP_USD` or cut
  inflow (D6).
- **Outsiders start filing look-alike issues:** a GitHub App identity becomes worth its credential.
