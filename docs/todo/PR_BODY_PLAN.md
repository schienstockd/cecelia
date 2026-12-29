# Shorter PR descriptions that match their change

**Status:** approved by the maintainer (2026-12-25); P1 (#3416) and P2 (#3417) built, P3 done; checked after 40 PRs (28 December, *Result*).
Depends on: branch `judge/i3-areas` (worktree `cecelia-judge-i1-filing`) for P2. It also edits P1's files, in other
lines (messages in the hook, *Found, not fixed* in `CLAUDE.md`); whichever merges second takes both.
**Sibling:** [`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md) did the same for issues.

## Goal

A PR description says in under a minute what changes, whether results change, what to look at and what wasn't checked,
and it describes the change it is on. A PR holds one change.

## What the last 200 PRs show

#3065 to #3413, opened 16–24 December 2026. Two agents each read a different random sample (36 and 30 PRs); the second
drew its own and compared the text with the changed files, and for about half with the code too. Same model family, so their agreement is weak proof.

- **Long.** Median 282 words; 26 of 200 are within 150. The night's fix PRs are longest (median 501): `auto_fix.py`
  `pr_body` prints a summary and then each bug's full reason, so 32 of 39 tell the story twice.
- **What fills them:** test reports, function names, review rounds. Seventeen were rewritten without these; the longest
  came to 131 words. The branch's commit messages hold that detail, on the PR's Commits tab.
- **Four carry another PR's text:** #3122, #3124, #3152, #3153. A fifth, #3113, describes a design replaced during review.
- **About one in six mixes separate changes** (11 of the 66 read), some hiding one that changes results (#3223, #3381).
- **Some were cut too small:** #3123 and #3125 changed one function twice in a day; six test-only PRs could have been one.

**Causes**

1. **The Bash guard reads the wrong file.** It runs before the command. When one command writes the body file and opens
   the PR, the guard sees the previous file at that path, finds no model id and blocks everything, so the new text is
   never written. The agent adds the id to the old file and opens the PR with it (#3122, #3124, #3153). #3152 was two
   subagents sharing one file name.
2. **Mostly it reads nothing, and says nothing.** Replayed on 157 recorded commands: 80 of the 117 PRs without a model id
   gave the path as a shell variable, 24 wrote the file in the same command, 9 used `cd $VAR`. The check for unfiled
   leftovers uses the same reader, so it was skipped too.
3. **`docs/DEV.md` asks for "a complete PR body"** and sets no limit. No PR uses the template's checklist.
4. **The night's fix writes its text before the review**, and never again after the review changes the fix.

## Decisions (2026-12-25)

1. **D1 — The guard refuses what it can't read.** For a `gh pr create|edit` (or `gh api …/pulls`) that sets a body, the
   folder and the body file must be literal paths and the file must exist. Before it in the same command only `cd`, `git add|commit|push|fetch|status`
   and steps that only read or print (`git log`, `tail`, `grep`) may run, with no redirect, `--output` or `$(…)`, and none may name the file, since anything else could write the file.
   Stdin, an inline body the shell still expands (`$…` or a backtick outside single quotes) and `--fill` (which pastes the commit messages) are refused. Each refusal says what to do: write the file in its own step, then open the PR. So it doesn't judge a
   file the command is about to replace. `gh -R schienstockd/cecelia pr …` counts as this repo from any folder, in the
   request ledger too.
   Comments, reviews and issues are read the same way: their attribution check had the same hole.
   It catches slips, not every spelling: grouped short flags (`-cb"$(…)"`) or a script run inside a quoted `$(…)` that doesn't
   name the file still pass unread. No recorded command does either.
   *Not a wrapper script:* the ledger finds PRs by `gh pr create` in transcripts, so a wrapper would need a second path there.
2. **D2 — What a description says.** What changes for the user; then only the lines that apply: `Results:` (required when a value,
   a saved population or a default changes), `Look at:`, `Not checked:`, `Left:` (`#N`, or why it is minor). Each fixed issue gets one line first,
   `- Fixes #N: **fixed** — <what now works>`; the guard refuses a bare `Fixes #N` (added 2026-12-29). No test counts,
   function lists or review rounds, and nothing that is only true until the merge, except the order to merge in;
   "read before merging" goes in a comment on the PR.
3. **D3 — Aim for 120 words; the guard refuses more than 150.** The footer, code blocks and the first 40 words of each fixed issue's line
   (D5's cap) don't count, so a bundle of eight keeps room for `Not checked:`.
   PRs that scripts open don't pass the guard. The ledger, rule proposals and the dependency bot keep their form; night fixes, `judge-deps` ones included, follow D5.
4. **D4 — One change per PR.** A fix that changes results gets its own PR. A small extra gets one `Also:` line. Steps of one change
   opened the same day are one PR. It is a rule for the author; no script can check it.
5. **D5 — Night fixes: one sentence per bug, once.** The PR body drops the summary, which stays in the commit
   message on the PR, not on main, and each sentence is cut at 40 words. A lesser defect the agent saw is fixed or left out, no longer named in the summary.
   How the PR merges, and why it waits for the maintainer, is a comment on it (`merge_note`, since 29 December): in the body it stayed on main. When a review round changes the fix, the agent
   gives the report again, for the commit message and the PR.
6. **D6 — The text follows the change.** If the change differs after the PR is opened, its description is rewritten before the merge. The night's
   fix does so through `gh api` (`gh pr edit` fails on this repo) after any follow-up commit whose session says the sentences changed; the repair sessions'
   answer gets a field for them.
7. **D7 — Stacked PRs** merge parent first; a child gets no auto-merge while its parent is open. #3087 merged before its
   parent and put #3081's feature on main under its own title.
8. **D8 — Titles** say what changed, with no status words and no finding ids: the title is the line in main's history.

**Left out:** a check that two PRs don't share a text (D1 removes the cause of three of four; the rule to name the body file
after the branch covers the other; add it if one more turns up). Moving "minor, not fixed" notes to the commit message: nobody would
read them there.

## Steps

- **P1 — Guard and rules** (D1–D4, D6–D8), from main: `check_commit_recital.py`, `claude_attribution.py`, a small length check
  beside `pr_leftovers.py`; `docs/DEV.md`, `CLAUDE.md`, the PR template, and the lines in `MAINTAINABILITY.md` and
  `CONVENTION_CHECK.md` that send incident stories to the PR description. Before it merges, the 157 recorded
  commands are replayed through the new guard, each in a live checkout and with the same short, signed stand-in body, so only the
  command's shape is judged. The expected answer is written down first for each shape, and a pass counts only when the guard returns
  the stand-in it read. A literal path in its own step, alone or after `cd` and `git push`, must pass. The first, blocked
  attempts of #3122, #3124 and #3153 must be refused for writing the file.
  *Replayed 2026-12-25:* 134 refused and 23 passed, all as expected (118 wrote the file in the same command). Of 540 recorded
  commands that mention PRs, no search or document was refused. Of 556 recorded issue and
  comment commands 494 passed; the rest wrote or named their file in a way the guard can't read. Wrapped forms (`timeout`, `if …; then`, `for`) have unit tests.
- **P2 — Night fixes** (D5, D6), on `judge/i3-areas`, which changes the same functions: `auto_fix.py`, `deps_fix.py`.
  The `judge-deps` brief asks that its sentence names the bump and the fix. A review round on a follow-up refreshes the sentences too.
- **P3 — Correct the five wrong descriptions** (#3113, #3122, #3124, #3152, #3153). Other merged PRs stay as they are.

## Costs

- Most agents will be refused once, until they write the file first and give its full path.
- A limit can push out a reservation. `Not checked:` is a named line so that it goes last, not first.

## Check

The first 40 PRs opened by sessions after P1 merges, against the 200 above:

- **Another PR's text: none.** One is enough to add the check left out above. None proves little: at 4 in 200, 40 PRs
  would show none about 45% of the time anyway. The replay in P1 is the real test.
- **Model id missing: none** (127 of 200 before). Any is a command shape the guard still can't read: add it to the tests.
- **Over 150 words: none.** Read ten for something the maintainer needed and didn't get. Two or more: raise the limit.
- **A bare `Fixes #N`: none** in the next 20 PRs that fix an issue, from 2026-12-29 (8 of the 61 since P1, reworded that day). Any is a
  form the guard misses: add it to the tests. PRs opened before then were counted under the old rule.
- **Mixed changes:** count them, but 40 PRs can't show whether one in six has improved.

### Result (2026-12-28)

#3438 to #3498, all 40 read against their list of changed files, ten drawn at random against the main parts of their code.
One reader, the same model family, so the counts that need judgement are rough.

| | 200 before | 40 after |
|---|---|---|
| Median words | 282 | 134 |
| Over 150 words | 174 | 3 (168 at most) |
| Another PR's text | 4 | 0 |
| No model id | 127 | 16, and the request ledger |
| Mixed changes | about 1 in 6 | 9 |

- **Model id and length:** sessions started in the folder above the checkouts run the guard from `cecelia-feijoa`, which was
  153 commits behind main. All misses are from before it was updated on 28 December; the three PRs opened after it, by that evening,
  have none. That checkout has to be pulled when the guard changes (`docs/DEV.md`).
- **Mixed changes haven't improved.** Five of the nine are fix bundles, which take one area per session on purpose
  ([`ISSUE_FILING_PLAN.md`](ISSUE_FILING_PLAN.md) D5).
- **Something missing:** one of the ten. #3456 didn't say that the nightly check's $5 was per run, which #3478 then fixed. It had
  words to spare, so the limit stays at 150.
- **Notes for before the merge** ("please read before merging") were in about ten bodies and are now on main. They go in a comment (D2, D5).
- **Commits on main** have a median of 165 words, and none is a merge commit since those were turned off on 26 December.

## Commit messages

Commits on main had a median of about 1,400 words, about 80% of it pasted review output, because a squash merge joined every
branch commit's message. No script reads that text on main. Decided 2026-12-25: the repository's squash setting uses the PR title and description
instead. The commit hook and the recital don't change, and older history stays as it is.

- **What main loses:** the author's own longer text too (median about 250 words). An audit that greps main's messages, as
  `HARDENING_RESULT_CORRECTNESS.md` did, has to read the PR's commits instead. The local effectiveness log keeps each finding,
  not the reviewers' evidence.
- **Squash merges only.** `gh pr merge --merge` brought every branch commit to main (14 of 400). Since 26 December the repository refuses
  merge commits, and parked sessions are told to use `--squash`.
