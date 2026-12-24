# Weekly judge

Once a week, a pass reads the effectiveness log's reviewer findings and answers two questions:

- **Which findings nobody fixed are still bugs in shipped code?** The work list a session fixes from.
  Duplicates count too: code a convention check said copies an existing helper, still not reused.
- **Which CLAUDE.md rules keep breaking, across sessions?** The input for tightening a rule or making
  it a mechanical check.

It replaced the CLAUDE.md compliance eval (retired 2026-10-04,
[`../archive/CLAUDE_MD_EVAL_PLAN.md`](../archive/CLAUDE_MD_EVAL_PLAN.md)). That eval replayed canned
single-shot tasks. After three passes every prompt passed 3/3 while real sessions kept breaking the
same rules: in one week the discovery step was broken 27 times across 9 sessions, and its prompt
was green. The real signal is in the log. Recital catches a violation at commit time, the judge
counts them across sessions, and the autonomous runs ([`../todo/AGENT_OVERNIGHT_PLAN.md`](../todo/AGENT_OVERNIGHT_PLAN.md))
test whether an agent can actually use the framework.

## What a pass does

`pixi run judge-weekly` (`scripts/judge/weekly.py`), run every Tuesday night by the night scheduler
(`night.timer`, `pixi run night`) after the nightly fix's turn; a pass not done by the 06:00 cut-off
or that couldn't start by 02:00 runs after a later night's turn ([`../todo/NIGHT_SCHEDULER_PLAN.md`](../todo/NIGHT_SCHEDULER_PLAN.md)):

1. **Pin.** Fetch, resolve `origin/main` to a SHA, and reset the persistent worktree
   (`~/.cecelia-effectiveness/judge-worktree`) to it.
2. **Owner answers.** Fold `pixi run judge-review` answers into the earlier records, so a bug
   answered `wont_fix` is not carried. An answer given to an older record after the last pass
   started applies to the last record's bug with the same key: the latest answer per bug wins.
   **Run reviews** (`run_reviews.py`). Read the agent run records: Blackboard entries with meta
   `agentRun` in the projects dir (`CECELIA_AGENT_APP_PROJECTS`, else
   `~/cecelia-feijoa/projects`; `--projects-dir` overrides). Each section a person marked `bad` with
   cause `guide` (the guide didn't say it) or `platform` (the agent couldn't see it) is logged once as
   an `agent_run_finding` with `kind: "review"`, keyed by project + entry + section. It carries the
   run, the section, the cause, the note and the guide when the record names one (`agentRun.guide`).
   A Claude proposal and a `bad` with no cause (marked before causes existed) are skipped. `agent`
   causes stay on the run record; the pass's record lists them per guide under *Agent causes per
   guide*, and flags a guide whose `agent` notes span 2+ runs as a possible guide gap. Whether two
   notes describe the same gap is the owner's read: no judge step compares notes.
   **Fixture requests** (`fixture_requests.py`). Read the open requests in `test-data/NEEDS.toml`
   (data a test needs and no committed fixture has; `docs/DEV.md` → *Ask for properties, not a
   path*) and match them against the images in a projects dir: `--fixture-projects-dir`, else
   `CECELIA_FIXTURE_SOURCE_PROJECTS`, else `[dirs] projects` in the Cecelia config the judge
   worktree's `.env` names (`CECELIA_DEV_DIR` → `custom.toml`); none → nothing is matched and the
   record says so. An image's properties are read off its `ccid.json` and cell table, in the
   `test-data/fixtures.toml` vocabulary; `structure` can't be, and is left to confirm by eye. **The
   record carries only each request's id, candidate count and whether a cut is ready** — it is
   published — under *Fixture requests*. The candidates (project, image, cells) go to
   `~/.cecelia-effectiveness/fixture-candidates.json`; `pixi run judge-fixtures` prints them.
   **Then it cuts one per request — into a staging dir, never the repo** (the repo is public; a cut
   is lab data). For every open real-data request not already staged, it tries the candidates
   smallest first, past the listed five, with `scripts/fixture_cut.py` into
   `~/.cecelia-effectiveness/fixture-cuts/<id>/`, and keeps the first that cuts cleanly: every file
   under the 1 MB cap, every checkable property the request asks for still there, and — for a store
   crop — the cells sitting on their own label in the label store (a table numbered off by one from
   its mask is refused). The cut writes `projects/FX<uid>/1/<uid>/` (one project per cut, so two
   cuts never make a `multi-image` project) — the cells nearest the image centre, the gating
   sidecars, a `ccid.json` without the image's name or paths. A request that names `image-store` /
   `label-store` gets both stores cropped to one box instead (≤ 64 × 64 px, 5 frames, 4 channels, 16
   planes, one level, a chunk per frame and channel, NGFF axes/scale/units kept; `FX<uid>/0/<uid>/`
   for the image) and the table keeps the cells inside it; any other request gets the table alone,
   so a multiplex panel keeps its channels. All candidates failing marks it `failed` (reasons in
   `<id>/failed.json`, local), and the next pass tries again. `pixi run judge-review` asks about every
   ready cut first (*Working the record*); `pixi run judge-fixtures` shows them with the accept command; `pixi run fixture-accept -- <id> [--confirm structure]` copies it into
   `test-data/projects/`, appends its `fixtures.toml` entry and marks the request `met: <uid>` (a
   property no file shows must be `--confirm`ed; an image registered already meets the request with
   that fixture, its entry gaining the confirmed properties); `--discard` drops it. Committing it is the owner's
   call. `pixi run fixture-cut` still cuts one by hand, straight into `test-data/`.
3. **Bug sweep** (`bugs.py`). Candidates are fanout findings logged since the last pass that were
   never fixed or filed (`dropped_no_action`, `false_positive`, the older `shipped_with_finding`, and
   untagged ones from before `plausible` notes needed a tag; a finding's tag is the newest resolution on its own
   branch, since two worktrees flagging one `file:line` share a slug), plus the last record's `open` / `unjudged` / `unmerged` / `parked` bugs. Free checks
   come first:
   - findings on frozen paths (a judge record, `docs/archive/`) are dropped;
   - a finding whose branch hasn't reached the SHA is `unmerged` and waits. The change it was raised
     on is the first commit after the finding's `commit` on its branch; it has reached the SHA when
     the SHA contains it, or when a PR from that branch merged into the SHA with it in the PR's head.
     The second is how a squash or rebase merge lands: it copies the commits, so ancestry never sees
     them, and local branches are kept, so the deleted-branch rule never fires (on 2026-10-27, 76 of
     138 bugs sat `unmerged` this way; 64 land with the check). `gh pr list --head <branch> --state
     merged` is asked once per branch a pass, only for a branch ancestry doesn't place. No change
     commit (none yet, or the branch was rebased past it) lands only when the branch's whole tip
     merged in a PR: a finished branch, like a deleted one. A change whose patch the SHA already has
     (`git cherry`: picked over, or landed again in another PR) has landed too. A commit after the
     head the PR merged at, with no such patch on the SHA, never landed: its findings wait under that
     branch's `stranded` bug (`waiting`) instead of as their own `unmerged` rows, which never ended.
     When `gh` can't answer, those branches fall back to ancestry and the record's *Failed* row says
     so (`landed`);
   - the excerpt is the whole function around the line (`enclosing.py`), found at the finding's
     own commit, so a moved line still shows the right code. Outside any function, the line is
     carried through `git diff` to the pass's SHA (a rewritten line is found by its own text), and
     the window sits there, not at the old line number;
   - a function that no longer exists is `gone`;
   - findings on one file + function are merged into one bug;
   - a `parked` bug (verify said `guard`, step 4) skips the judge and stays parked, unless a commit
     verify hasn't answered for names its key (`record.unchecked_landed`; *Landed fixes* below: a guard added from `pixi run judge-review`, or one that went in elsewhere) or
     the function it sits in changed since its verify SHA (its file, when there is no function; an
     agent-run error with no file: unless a run hit it again after it was verified). A file or
     function that no longer exists then makes it `gone` for free, as for an open bug, without taking
     a re-check slot. Otherwise it goes back to `open` with its verdict cleared, and verify looks at it
     again: every one such a commit names, plus 10 a pass (`PARKED_RECHECK`) on the function proxy, the
     oldest parking first. The proxy was the whole file once, and a busy file sent its every parked bug
     back each week, half of them on code nobody had touched. The rest stay parked and go first next pass. A carried `open` bug whose verdict is `guard` (a record from before parking) is parked.

   **Result review** (key `result-…`): `reproduced` findings and `inferred` notes not tagged
   `fixed_pre_commit` or `filed`, judged like fanout findings. `display` notes are never swept
   ([`RESULT_REVIEW.md`](RESULT_REVIEW.md)). A `reproduced` one its author tagged anything but fixed or filed
   can't be closed by an agent (`record.shipped_reproduced`): the excerpt judge's `not_a_bug` sends it
   back to verify, and verify's `dismiss` or `guard` goes to the owner as `decide`. Verify's `fix`
   stays `fix`: its PR goes to the owner, and the fix brief carries the author's tag and reason. Verify also says per bug whether it makes a result wrong (`result`); the record lists real
   ones outside the result paths under *Result bugs outside the result paths* (`record.path_misses`).

   **Duplicates** (`kind: "duplicate"`, key `conv-…`): convention findings marked `should reuse` that
   were never fixed. New code copying a helper doesn't misbehave, so the judge's question for these is
   whether the copy is still there and does the job of the helper the finding names; when the
   finding gives that helper's `path:line`, the judge sees its code beside the copy's. Same verdicts
   and statuses; verify's `guard` doesn't apply. Issues get the `duplication` label, and the fix
   brief asks for the helper to be used and the copy deleted, not for a failing test. `wrong home`
   findings (comment placement) and the convention advisories stay rules-only (step 5). The pass
   records the sources it swept (`run.swept`); a source the previous pass didn't sweep is read from
   the start of the log, so the first pass that sweeps duplicates judges their whole backlog once.

   **Test gaps** (`kind: "untested"`, key `tv-…`): recital's *Test value* findings marked `untested`
   (mutants of a changed result function survived its tests), whatever their tag: a `fixed_pre_commit`
   is checked as hard as a `false_positive`. Before the judge, the pass mutates the function again in
   its worktree at the pinned SHA (`mutate_changed.py --at`, started within `RERUN_BUDGET_S` = 3 h a
   pass; 1 h fit 18 reruns on 2026-12-08 while 104 waited). A carried one is mutated again only when its file or a test file its last rerun ran changed
   since (`rerun.watch`); otherwise its survivors stand, free. So a test gap nobody fixes costs nothing
   each week and the time goes to new ones: the queue drains. Every mutant killed: `gone`, no call. Survivors: the judge sees them beside
   the code and says `live_bug` when one changes a value a caller would see, `not_a_bug` when all
   are equivalent; verify traces the callers. Not rerun (over the budget, or it failed): `unjudged`, or
   still `open`. Issues get the `test-gap` label; the fix brief asks for a test whose expected value
   comes from a definition. `passes on base` and `no browser test` findings aren't swept: once merged there is no base, and the browser test is the fix PR's to add.

   Errors the autonomous runs hit (`agent_run_finding`, one per error key, counting the runs that hit
   it) are candidates too. One with a `file:line` from a backend stacktrace goes through the checks
   above. One without has no code to excerpt: it is `open` straight away and goes to verify. A
   `wont_fix` one is carried, so a run that hits it again doesn't raise it as new.

   A **run review** (`kind: "review"`, key `rev-…`) has no code to excerpt either: it is `open`
   straight away and goes to verify. A person set its cause, so verify doesn't ask whether it is
   real: it checks whether the fix is in (the guide's text in `mcp/cecelia_mcp/guides.json`, or the
   tool or surface the note names). `fixed` means this code has it now. One run's reviews go
   to one agent. The rows are stamped a second before the pass started, so the next pass's window
   doesn't read them again.

   A **repeated agent error** (`kind: "repeat"`, key `rep-…`) is the exception to "a 4xx with a
   reason is the agent's own input". One alone never reaches the judge: the emitter logs it as an
   `agent_run_misuse` observation, which the judge doesn't read. Once the same mistake has been
   hit in **2 separate runs**, each run that hits it again logs a finding carrying the count
   (`runs`). The judge takes that count, not the number of rows, and keeps the newest message,
   because a fix often improves the message. Verify judges the guidance, not the input: does the
   tool's description, its MCP guidance or the error message steer an agent to a call that
   passes? A dismissed one is carried muted and re-opens, to be verified again, once its count
   reaches **twice** what it was dismissed at. The message still fires on every run that makes the
   mistake, even after a fix, so any single new hit would re-open it every week.

   "The same mistake" = tool + HTTP status + the reason's template: its first clause (up to
   ` — `, `; ` or `. `), normalised, cut to its leading plain words (at most 3). Values (quoted
   names, ids, numbers, dotted column names) end the run of words. A hint a fix appends later
   doesn't change the key. With fewer than two leading words (a value comes first), the whole
   normalised clause is the template. Three words, because a plain-word value can follow the
   template with nothing to mark it: `No values for volume / …` and `No values for
   mean_intensity_0 / volume …` are one mistake.

   On the 9 runs of 2026-10-04/05 this raised 4 repeats: the `+` in a chain name (5 runs),
   `get_cohort_qc` with no cohort metrics for a composite (3), `gate_plot` on a column the cell
   table doesn't have (3), and `get_cohort_qc` without a set uid (2, night 1's one-image copies).
   The first three were the ones fixed by hand (#1426–#1428); the fourth came from one-image
   copies with no set to name, which the multi-image copies replaced
   ([`../todo/AGENT_RUN_REVIEW_PLAN.md`](../todo/AGENT_RUN_REVIEW_PLAN.md) Decision 1). The one
   single-run 4xx (an unknown plot name) stayed out.

   **Landed fixes** (no Claude call). For each carried `open` / `unjudged` / `parked` bug, git looks for commits
   since the last pass (`previous run.sha..sha`) whose message names one of its keys (`fanout-…`,
   `rep-…`, `run-…`, `stranded-pr…`). They go on the bug as `fix_landed`, with the PR from `(#N)` in
   the subject or the `Merge pull request #N` that brought them in. That is evidence, not a verdict:
   the judge and verify prompts get it as a hint, and the judge still decides `gone`. The record says
   *Fix landed: … — awaiting re-check* until it does, or verify calls it `fixed`. So a fix you landed with `pixi run
   judge-review` shows up even on a pass whose judge failed. On 2026-10-05, 6 of the 7 carried open
   bugs had a fix commit naming their key on main; the judge never ran, so the record said "0 fixed".
   A bug with a landed fix that is still `open` after the judge (it said `live_bug`, failed, or the
   bug has no code to excerpt) and has a verify verdict goes back to verify this pass (`reverify`)
   when the verdict predates the fix: a commit verify hasn't answered for (`record.unchecked_landed`;
   a nightly top-up keeps the commits it answered for in `verify.landed`). The excerpt judge can't close it alone, because the excerpt can
   miss the fix: on 2026-10-13, 9 bugs whose fixes had merged stayed open, the judge saying the
   fixed code wasn't in its excerpt, and verify skipped them for already having a verdict. The old
   verdict stands until a new one replaces it.

   Then tool-less judge calls read the excerpts as data and mark each bug `live_bug` / `gone` /
   `not_a_bug`, 40 per call (`BATCH_ITEMS`: it bounds the prompt, not the spend). Calls continue until
   nothing is left or the next one could take the sweep past **$10** (`SWEEP_USD`): a call starts only
   while what's spent plus its whole $1.50 budget fits, and calls measure $0.70-1.30, so $10 is six
   calls, 240 bugs, against an inflow of 100-150 a week. It is a ceiling, not the throughput: at $4
   only two calls fit, and the backlog outgrew them. Bugs with a landed fix verify hasn't answered for go first, then carried `open` ones,
   then the rest oldest first. A failed call ends the sweep; what earlier calls judged stands.
   Commits pushed to a PR's branch after it merged are reported as `stranded` (`stranded-pr<N>`):
   by the scan of PRs merged since the last pass, and by any branch with findings waiting on it,
   however long ago its PR merged. Commits made on the local branch after its PR merged and never
   pushed are `stranded-local-<branch>`. The pass's checkout (`~/.cecelia-effectiveness/judge-worktree`)
   is a worktree of the main clone, so it sees every local branch. Its card lists the commits with
   subject and date and says to push them in a new PR or delete the branch. A stranded bug lists the
   findings waiting on it; each is checked for landing again every pass. Once the commits land, the
   findings are judged as usual and the bug is `gone`. A bug the judge gives
   no verdict for (a call failed, or the budget ran out before it) waits as `unjudged`, except one the
   last record had `open`: it stays `open`, with its verdict, because a missing check is no evidence
   it was fixed. A `not_a_bug` on a carried bug verify called `fix` or `decide` doesn't dismiss it:
   the excerpt judge has no tools, so the bug stays `open` with its verdict dropped and verify,
   which traced the code, checks it again in the same pass.

   The `unjudged` count is the **backlog**. The record's *Backlog* row and the PR say it against the
   last pass (`N waiting for the judge (last pass M)`), and the recital console warns when it grew
   two passes in a row: a budget no longer covers the inflow, and you decide whether to raise it.
   The warning names the one that held the newest pass's backlog, from each bug's `why`:
   `SWEEP_USD` (the sweep's dollars) or `RERUN_BUDGET_S` (the mutation reruns' time). Nothing ages out.
4. **Verify** (`verify.py`). Each open bug that no agent has checked yet, or checked before its fix
   landed (`reverify`, step 3), goes to a read-only
   `claude -p` agent in a sandboxed checkout at the SHA (`agent_sandbox.py`: no network, `~` is
   write-denied, no MCP). Bugs that share a branch or a file go to the same agent, and so do one
   run's errors. The verdict is
   one of:
   - `fix`: the bug is live;
   - `guard`: it can't happen today, and the agent names what would make it live. The bug becomes
     `parked`: off the work list, listed under *Parked*; no `--auto` session takes it, and it comes
     back to verify when a commit names it or its function changes;
   - `decide`: the fix depends on intent only you can give (two fixes with different results, or one
     that changes stated behaviour), so it goes on the owner queue with the agent's recommendation.
     An agent that would commit to one fix says `fix` and puts it in `recommendation`. A duplicate's
     `guard` becomes `fix`: the copy is there, so reuse is the fix;
   - `fixed`: the finding was right, but the code no longer has the defect (fixed since, or removed).
     The bug becomes `gone`, and counts as a real bug fixed in the charts. A repeated agent error
     becomes `dismissed` instead, which keeps it muted (step 3);
   - `dismiss`: the finding is wrong. The bug becomes `dismissed`, and counts against the reviewer
     in the record's `run.spend.verify.precision`. A `dismiss` on a bug with `fix_landed`, or whose
     issue carries the `fix-landed` label (a record drops `fix_landed` once the fix predates the
     previous pass), is taken as `fixed` (`record.verify_verdict`), in past records too: before
     `fixed` existed, verify answered `dismiss` for a fixed bug. Read that way, the findings-flow
     chart's history moves 10 bugs from *not a bug* to *fixed*.

   Every live verdict also carries an `impact`, judged by what the defect costs and not by which
   reviewer raised it: `result` (a scientific result is wrong), `user` (a crash, a wrong display, a
   broken workflow), `convention` (a broken convention or a copied canonical helper), `perf`, or
   `hygiene` (nothing a user or a later change would notice). A `fix` that is `perf` or `hygiene` is
   reported under the record's *Digest* and gets neither an issue nor an `--auto` session
   (`record.worth_fixing`); the rest are worked worst first. A verdict from before the tag gets one
   from a tool-less call over its stored evidence (`verify.tag_impacts`, about $0.01 a bug); until
   then it counts as worth fixing. `pixi run python scripts/judge/verify.py --date D --tag-impacts`
   prints the tags without writing the record.
5. **Rules** (`rules.py`). Every fanout + convention finding from the last 30 days is mapped to the
   one CLAUDE.md `##` section it breaks, by tool-less judge calls of 150 findings each (the judge
   answers with a section's number; one call over the whole window outgrew the timeout). Git sorts
   each finding into `agent_made` (the reviewed diff wrote it) or `legacy` (the code was there
   before). A rule broken
   in **3 or more different sessions** gets a proposal:
   - `tighten`: agents keep missing the rule. Reword it, or turn it into a mechanical check.
   - `ratchet`: older code keeps the shape alive. Add a test that bans it.

   Only findings that shipped count. One tagged `fixed_pre_commit` was caught by the reviewer before
   its commit — the mechanical check working, not the rule failing — so it shows in the table's
   *Caught* column and toward no proposal. A `false_positive` still counts, as in the bug sweep.
   As in the sweep, each branch that flagged a finding answers for its own copy, so a fix on one
   branch doesn't catch what another shipped. Unlike the sweep, a fix committed from a branch that
   never flagged it (the session switched branch) still counts as caught.

   A finding counts only if it came after the section's last edit and after your last answer to a
   proposal for that rule in `judge-review`. So a rule you tightened, or a proposal you rejected,
   comes back only if sessions keep breaking it.

   The count is sessions, not findings: one session's fanout can raise ten findings about a single
   pattern. A finding logged before its section last changed (`git log -L` over the section) doesn't
   count: once a section is tightened, its proposal doesn't recur from the old findings.

   **Plan post-mortem** (`plan_postmortem.py`). What later edits to parked plans say about the plan
   review (`PLAN_REVIEW.md`). Each merged change on main in the last 90 days that modified an existing
   `docs/todo/*_PLAN.md` (a merge diffs against its first parent, so a PR is one change; creating a plan
   isn't an edit) is judged once, by one tool-less call, if a plan review ran on that plan before it.
   The call sorts what the diff shows into cases:
   - `vindicated`: a finding tagged `false_positive` / `shipped_with_finding` / `dropped_no_action` or
     left untagged, which this edit fixed after all. The judge may only name a slug the brief listed.
   - `miss`: the edit corrects an error (`wrong claim`, `already exists`, `design flaw`) that was in the
     plan when it was reviewed and that no finding flagged. A design revised by choice is not a miss.

   `noise` is counted without a call: a `false_positive` plan finding no edit has vindicated, one per
   slug. A finding's tag is read per branch (`per_branch_resolutions_by_slug`, as the bug sweep does):
   two worktrees flagging one plan line share a slug, and one's later fix can't hide the other's tag. Cases
   are kept on the record (`plan_postmortem.cases`, with the SHAs judged) and add up across passes.
   One kind on one marker in **2 or more plans** (noise: and 3 findings) gets an `M` proposal:
   `plan_miss` / `plan_noise` edit the reviewer prompt in `PLAN_REVIEW.md`, `plan_dismissed` the
   authors' conventions in `docs/todo/README.md`. As in the rules step, a case counts only after the
   target doc's last edit and your last answer to a proposal for it. The record lists every case, so a
   proposal shows its grounds. A failed call stops the step; the changes not judged wait for the next
   pass. Standalone: `pixi run judge-plans`.

   **Coherence counts** (`coherence.py`). Whole-repo numbers at the pinned SHA, each from a
   deterministic tool: copied blocks (`jscpd`), frontend import cycles without type-only or `import()`
   edges (`madge`), Python dead code without unused imports (`vulture`), Julia routes nothing outside
   the tests names, and identifiers `docs/inventory/*.md` cites that no source file has. Tools come
   through `npx -y` / `uvx` at pinned versions, so nothing is installed into the repo; a missing or
   failing tool leaves its count empty with the reason, and the others still count (~90 s, no tokens).
   The record shows each count beside the last pass's, and lists a check that rose on each of the last
   two passes as *rising*. **Counts only, never a queue item**: a rising check means a shape is
   spreading, and the fix is a ratchet test that bans it (the image-path ratchet in
   `app/test/suite/ratchets.jl` is the worked example). Baseline and design:
   [`../todo/CONSISTENCY_COHERENCE_AUDIT.md`](../todo/CONSISTENCY_COHERENCE_AUDIT.md). Standalone:
   `python scripts/judge/coherence.py [ROOT]`.
6. **Record.** Write `~/.cecelia-effectiveness/judge-runs/<date>.json` and, beside it, its rendered
   `<date>.md`. The JSON is the only source; every reader (`judge-review`, fix sessions, the next
   pass) reads it.
7. **Publish**, one of two layouts:
   - **Issues** (the default). The bugs go to
     GitHub issues (step 8). The pinned **Judge status** issue (label `judge-status`, filed, locked
     and pinned by the first pass) gets one comment: the bugs filed, closed, reopened and held,
     the backlog and its warning, any step whose judge failed, the rules PR, and spend. A PR is
     opened only when there are rule proposals: it carries `EFFECTIVENESS.md` (`pixi run
     audit-rollup`) to main and lists the proposals, and supersedes the last one. A pass without
     proposals closes any record PR left from before the switch, and leaves an open rules PR alone.
     A failed pass comments on the status issue instead of opening a PR. A failed mirror or status
     comment is kept on the record (`run.issues.error`, `run.status_comment.error`) and the recital
     console warns about it.
   - **Record PR** (`--no-issues`, or `JUDGE_ISSUES=0` in the timer's unit: *Issues are the default*
     in [`scripts/judge/systemd/README.md`](../../scripts/judge/systemd/README.md)). Mirror the record with its markdown to
     `docs/ai-assist/judge-runs/`, commit it on `judge-run/<date>` with recital, and open the PR.
     Each new PR closes the previous one. A failure's PR closes none: the last pass's record is
     still the work list.
     The commit and PR name the models the pass's judge calls ran on: each call's `modelUsage` keys,
     kept in the meters as `run.spend.tokens.<step>.models` (`judge.usage`). A record without them,
     such as a failure, names a bare `Claude`.
     The judge and verify calls pin their model (`claude_cli.MEASURED_MODEL`, Opus), as recital's
     reviewers do, so a different default model never changes the record's history.
8. **Issues** (`issues.py`, issue layout only). Each open bug
   verify called `fix` or `decide`, stranded commits (not local ones: GitHub has nothing to link)
   and a repeated agent error get a GitHub issue,
   titled `[<key>] <verdict>: <where>` and locked as soon as it's filed. The issue follows its bug:
   - closed as completed when it is `gone` (the judge, or verify's `fixed`);
   - closed as completed when a commit on main names its key and verify hasn't re-checked it since
     (`awaiting_recheck`; the comment names the commits). The nightly window does this too
     (`judge-issues --landed --apply`, step 4 below), so an issue closes the night its fix merges, not at
     the next pass. Verify then re-checks the bug (`reverify`): `fixed` keeps it closed; still live
     reopens it;
   - closed as not planned when it's `dismissed` (the comment says by whom: the owner, verify or the
     judge), `wont_fix` or `parked`;
   - closed too when GitHub still lists it open but the record no longer has its bug live, whatever
     pass dropped it: the mirror reads the open judge issues, not just the last record;
   - reopened when it's live again, a `fixes #N` close included (a landed-fix close only once verify
     has answered since);
   - labelled `fix-landed`, with one comment, when a commit names its key.

   It is a write-only mirror. The record is the only source, and the one thing read back is each
   judge issue's number, title and open/closed state: labelled `judge-bug`, opened by the `gh`
   user, and mapped to that number in the record (`bug.issue`). A forged issue with a copied key is
   ignored; an edited one is rewritten at the bug's next change. Bodies come from the record's
   fields; in the prose ones `@name` and `#N` go inside code spans, home paths become `~` and
   project/image uids `<uid>`, and a body that still carries any of those isn't filed (*held*).
   `gh` is allowlisted to the issue subcommands this needs. At most 100 creates a mirror run,
   every write 1 s after the last; the rest wait. GitHub's own 5xx (a `502 Bad Gateway`) or a network
   failure (a TLS or connection timeout, a reset) is retried twice, 10 s apart (a secondary rate limit 60 s): reads and
   repeatable writes as they are, a create only after the list shows it didn't land anyway. A mirror
   that still fails says so on `run.issues` and leaves the pass standing. The publish step's own
   `gh pr list` / `create` / `close` calls get the same retry. Only the newest pass record is
   mirrored: `--date` older than a stored record writes it but leaves the issues alone, as
   `judge-issues --apply` does, and closes no open `judge-run/*` PR (the newest record's stays open).
   Design: [`docs/todo/JUDGE_WORKFLOW_PLAN.md`](../todo/JUDGE_WORKFLOW_PLAN.md) D7–D11, D14.
9. **Chart** (`chart.py`, best-effort, last). The public charts are rendered from the log and the
   store and pushed to the `judge-assets` branch; *The chart* below. Its own timer
   (`weekly-chart.timer`, Monday 00:30) draws it too, the night a week completes. With `--no-pr` it is rendered
   but not pushed. Whatever happens is kept on `run.chart` (`pushed`, `skipped`, or `error`) and
   printed; a chart failure never fails the pass.

The record PR's headline is **Bugs: N open** (K verified, X new): K counts the open bugs a verify agent has
a verdict on, so an agent-run error nobody has traced yet doesn't read like a checked bug (nor does a
verdict from before a landed fix that verify didn't reach). Then the
parked count (and how many of them are due a re-check), what was fixed since the last pass, and the backlog against the last pass.

A crash at any stage still writes a failure record and its PR. So does a **usage limit** (HTTP 429,
`RateLimited`, from the sweep, verify or rules — read by `claude_cli.rate_limit`, the one reader the
autonomous runs share; `judge.py` re-exports it): every call after it would fail too, and on
2026-10-05 a pass that hit one recorded a normal-looking week with nothing judged, none of the
fixes found, and $10 of "spend" for five agents that never started.

**Waiting out the limit.** A pass stopped by the usage limit exits 75 (`EX_TEMPFAIL`) and writes
`~/.cecelia-effectiveness/judge-ratelimit.json` (`reset`, `message`, `retry`, `stage`). The reset is
read from the CLI's message ("resets 1:40am (Australia/Sydney)") as the next time that clock reads
1:40 in that zone, or an hour from now when it can't be read. `cron_pass.sh` sleeps until 5 min
after the reset and reruns the whole pass, at most 3 attempts. weekly.py decides whether a retry
follows (`retry`: attempts left in `JUDGE_RETRY_LEFT`, and the reset at most 8h off; `cron_pass.sh`
also makes none that would start after the 06:00 cut-off, and the night scheduler runs the pass a
later night), and while one
does it opens no FAILED PR. The failure record is still written; the retry's pass record replaces
it. The attempt that gives up opens the FAILED PR as before. A retry pins the same commit: the timer
runs `--ref HEAD` in the judge worktree, and a pass stopped by the limit never commits there. The
wrapper **keeps the cron lock through the wait**, so nothing else that needs it starts: it would hit the
same limit. The unit's `TimeoutStartSec=12h` covers the waits. Any other failed judge call
doesn't stop the pass; the record's `run.failed` names the step, and the record and PR say that
step didn't run instead of reporting a quiet week. The recital console warns when the newest record
is more than 9 days old or failed, and when the backlog grew two passes in a row (`judge_staleness.py`).
The morning after a night that left its work undone it says so first (`night_warning`): no pass record, no
fix session with bugs queued, or no trace of the scheduler at all.
A console left open re-checks when a record lands or the day changes, so a later good pass clears it.
The append-only `--stream` view (`--follow`) re-checks on each event and appends a line when the
warning changes: the new warning, or `Weekly judge: earlier warning cleared`.

**Spend.** The record's *Tokens* row has what each step used: output, uncached input, and cache read
and write, taken from each call's `usage`. Its *Spend* row is the CLI's dollar figure, which is list
price, not what a seat is charged. The caps are in dollars, because `--max-budget-usd` is the
CLI's only limit: bug sweep $10 ($1.50 per call), verify $20 ($2 per group), rule mapping $2. They are ceilings, not the throughput: a pass that reaches one leaves a backlog that goes first next time. Verify's cap counts
a failed agent that never said its cost at its whole budget (`reserved_usd`); its spend (`usd`) is
only what the agents reported.

## Working the record

`pixi run judge-review` is where the record gets worked. It runs full screen, one bug per screen;
a key answers as soon as it is pressed, no Enter (`[z]` undoes a slip). PgUp/PgDn or the mouse wheel scroll a bug taller
than the screen, and a resize repaints it at once:

0. **Fixture cuts.** Every cut the pass staged for an open `test-data/NEEDS.toml` request (step 2,
   *Fixture requests*), read live from the staging dir, one per screen: what the request is for, the
   tests waiting on it, and the source project and image to open in Cecelia and look at. `[y] accept`
   runs `fixture-accept` into this checkout's `test-data/` (confirming any property no file shows,
   such as `structure`: the card says so) and commits nothing, since it is lab data going public;
   `[d] discard` drops it, and the next pass cuts the next candidate. A cut of an image that is a
   fixture already meets its request with that fixture. These act on files, not the review log, so
   `[z]` doesn't undo them. A refused accept says why and leaves the cut for the next run.
1. **Decide.** The bugs a verify agent sent to you. `[o] follow recommendation` (stays open; a
   session follows the agent's recommendation), `[a] answer` (in your own words; a session follows yours instead), or
   `[w] won't fix` (dropped, never carried again).
2. **Work.** Every other open bug: `fix` first, then the `decide` bugs you followed or answered
   (`--auto` takes these too, briefed on your answer), then the rest. A `guard` bug is parked, so it isn't offered. `[f] fix now` starts an interactive Claude Code session where you
   start sessions (the folder holding the main checkout and its worktrees, `~/cc-workspace/cecelia`),
   briefed on that bug: where it is, what verify found, your answer or the recommendation, and how to
   work it (confirm on `origin/main`, its own worktree from `pixi run bootstrap-worktree fix-<key>`,
   sibling call sites, a failing test, recital, the bug key in the commit). You're in that session as usual; the queue comes back when
   you exit it. `[w] won't fix` closes a bug you don't want.

   **Bundles.** Work bugs that share a reviewed branch or a file come as one card, up to 8 (verify's
   own grouping, `verify.groups`): each bug's card without its evidence. `[f] fix now` starts one
   session briefed on all of them, in one worktree (`fix-bundle-<first key>`). It confirms each on
   `origin/main`, fixes the real ones, names each fixed key in the commit that fixes it, and ends by
   saying which it left and why. Every bug in the bundle gets its own fix-session answer, and one `[z]`
   takes them all back. `[s] one by one` splits the bundle into single cards for this session. A
   decide bug you answer joins its file's or branch's bundle at once.

   **Nothing to do.** The queue doesn't offer a work bug that a commit on `origin/main` names, while
   verify hasn't answered for that commit: either the record's `fix_landed`, or a commit since the pass,
   as the main checkout last fetched it. That covers an `--auto` PR that merged after its run stopped on
   red CI. The title lists these bugs, and verify re-checks them (the nightly top-up, when it verifies). One verify then
   finds still live comes back, even after a `[f]` or an `--auto` session. The bugs an `--auto` session called `not_real` come as one card. `[w]`
   closes all of them as won't fix, one `[z]` takes them all back, and `[s]` shows them one by one.

   **Still `--auto`'s.** Nor does it offer a work bug `--auto` will take anyway (`review.queued_for_auto`):
   one in its queue that the nightly window hasn't reached yet, a `decide` bug you answered (it joins that
   queue), and one whose PR waits on a CI re-check (below). The title counts them; `--all` shows them as
   cards. What `--auto` gave up on (`left`, out of attempts) or never takes (unverified, *Digest*) stays yours.
3. **Rules.** The pass's rule proposals, one per screen: the section, what to do (`tighten` or
   `ratchet`), and the findings that broke it. The plan post-mortem's `M` proposals come after them,
   with their cases in place of findings; `[e]` briefs a session to edit `PLAN_REVIEW.md` or the plan
   conventions. `[e] edit the rule` starts a session briefed on them,
   in its own worktree (`rule-<id>-<date>`); it first says what the findings share, and stops if a
   rule can't fix it. `[r] reject` drops the proposal. Either answer resets the count (step 5).

**Issues.** Once the mirror runs (step 8), each card names the bug's issue under its title: the link,
*issue pending* (a pass stopped while filing it; the next adopts or files it), or *issue missing*
(the record maps it to a number that isn't a judge issue you opened). All of it comes from the
record; `judge-review` never calls GitHub. The fix brief names the issue, says not to read it, and
asks for `Refs #N` in the commit, never `fixes` / `closes`: the judge closes it once a commit
naming the key is on main, and reopens it if verify finds the bug still live after the fix. Your answers reach the issue at the next pass: `[w]` closes it as not planned, `[o]` / `[a]`
add one comment (your words, defused like a body; on a bug filed that pass, right after the
create), and `[f]` labels it `in-progress` for one pass. A bug over the pass's create cap says
*issue not filed yet*.

**Who does what.** The weekly pass finds and sorts: sweep, verify, impact tags, the issue mirror, the
rules, the request ledger. It opens no fix PR. Every fix session runs in the nightly window, so one
place opens PRs, and a pass that runs long or hits the usage limit never costs a night of fixing.

**Every night: the night scheduler.** `night.timer` ticks every 15 min (`pixi run night`,
`effectiveness/night.py`). The fix gets one reserved turn a night: at the first usage-limit reset after
20:00 (`turn_start`: worked out from the last reset any session met; 00:45 when none is known) it starts
`nightly-fix.service`, and until that is done, or 5 h have passed (`turn_ends`), no parked session starts; those
running carry on. While any session's 5-hour limit holds, nothing starts. Before and after the turn it runs the parked sessions, at most 4 at once; a weekly pass that is
due goes right after the turn, if it can start by 02:00. All three share one 5-hour usage window, and when they started on their
own clocks the fix window found it spent ([`../todo/JUDGE_BACKLOG_PLAN.md`](../todo/JUDGE_BACKLOG_PLAN.md)
D8, [`../todo/NIGHT_SCHEDULER_PLAN.md`](../todo/NIGHT_SCHEDULER_PLAN.md)).
Every tick, day or night and under a usage limit too, also does the open fix PRs' GitHub side, which
spends no usage (`auto_fix.py --upkeep`): it re-runs their held CI jobs (`rerun_held`; those of any other PR set to auto-merge too, such as a parked session's) and sets the
green ones to merge on their own as a session would have (`arm_green`, below). On the night of
2026-12-18 parked sessions started until 01:45 and again from 05:00, the limit held in between, no fix
session ran, and ten fix PRs sat with cancelled macOS jobs that only the fix window used to re-run. `cron_pass.sh --fix` then runs, in order:

1. **Intake and verify** (`judge-verify --write`, `verify-*.log`): the agent-found issues filed since the
   pass join the newest record as open bugs (`agent_found.take_in`), so one filed on a Thursday is fixable
   that night, not after the next pass. `agent-found` files only a wrong result or a defect someone hit, on the
   text's own `Wrong result: …` or `Hit: …` line, and labels the issue `wrong-result` or `hit`. Then, only when fewer than 20 verified fix sessions wait
   (`--unless-queued`), up to $5 of what is unverified is verified against origin/main: the turn is for
   fixing, and unverified bugs `--auto` can't take. A new `decide` joins your queue. By hand,
   `pixi run judge-verify -- --write` verifies up to $20 whatever waits.
2. **Red dependency PRs** (`judge-deps`, below).
3. **`--auto`** on the newest record. It first re-checks the PRs earlier runs left at `ci-infra`, goes on
   from the PRs the usage limit stopped at (`limit`, below), and
   opens no new session while `OPEN_PR_CAP` (12) fix PRs wait to merge: past that the fixer only outruns
   the merging, and the waiting PRs drift into conflicts.
4. **Settle the landed fixes** (`judge-issues --landed --apply`, into `fix-*.log`; no Claude call, so it
   runs on a spent usage window too): every live bug of the newest record whose key a commit on
   origin/main names gets the commits (`fix_landed`) and, if verify answered before them, a re-check
   (`reverify`), which the next verify top-up takes (it waits while 20 verified sessions do); its open issue closes as completed. Verify
   keeps the commits it answered for (`verify.landed`), so the same commit never sends a bug back twice:
   once verify finds it still live, this step reopens the issue, and `--auto` and `judge-review` take
   the bug again (`record.awaiting_recheck`, `record.unchecked_landed`). Filing and edits stay the
   weekly mirror's, which also leaves a bug unfiled while it waits. `JUDGE_CLOSE_LANDED=0` skips it. Before it, a fixed bug's issue stayed open until
   the next pass's verify confirmed it: on 2026-12-21, 41 of the 95 open judge issues had their fix on main.
5. **Coherence gaps** (`judge-gaps`, below), only in the first window after a new weekly record (the
   record's date kept in `gaps-record`): still three a week.
6. **The tidy.**

None starts a session (or a verify agent) after the 06:00 cut-off, so the morning keeps most of its
usage window. The scheduler starts the window only while the cron lock is free and no hand-started
`--auto` run is alive (it waits for one, rather than the night skipping). Costs
are each call's share: a resumed `claude -p` reports its session's running total, which earlier runs
added up once per phase (`auto_fix._new_cost`; logs before 2026-12-02 overstate spend 2-4×).

**Unattended: `--auto`.** `pixi run judge-review --auto [--limit N]` works every `fix` bug whose
impact is `result`, `user` or `convention` (worst first) and every `decide` bug you answered `open`
(briefed on your answer, else the recommendation), or the first N sessions, without you; `parked` bugs
and the *Digest* are left to you, one session per bundle, one working at a time; unattended (the nightly window, `--detach`) the next starts while one waits on its PR's CI, so the agents never overlap but the ~20 min CI wait is worked (`CI_OVERLAP` = 2); `--dry-run` prints the briefs, with a live line
per step: spinner, elapsed time, the agent's tool calls and its latest; `pixi run agents` lists
the agent as `auto-fix^`. On the usage limit it waits for the reset and resumes the same
session (a recital round runs again); a reset more than 6 h off (`MAX_WAIT`), or past the run's `--until`, stops the run instead (a scheduled run never spends the next usage window), and so does a third limit in a row (`MAX_LIMIT_WAITS` = 2: an unreadable reset waits an hour, so a weekly limit would otherwise loop for days). A limit that stops a bundle after its PR is open (a CI fix, its recital, a conflict) leaves it at stage `limit`, off your queue: the next run goes on from that PR before any new session (`resume_at_pr`): a recap session reports the fix, the follow-up the limit cut off (uncommitted in the worktree, if any) goes through recital onto the PR, and the CI rounds go on. Once only (`resumed`): stopped again, or the worktree has commits its PR lacks, or the PR isn't open, it is yours. Before this, PR #3210 sat red on a CodeQL alert whose fix was staged in its worktree. A bug with a landed fix
(`fix_landed` on the record, or a commit naming its key on origin/main since) gets no session until
verify has answered for that commit (`record.unchecked_landed`); one verify finds still live is worked
again. The agent never
holds a credential: `scripts/judge/auto_fix.py` bootstraps its worktree (`fix-<key>` /
`fix-bundle-<key>`), runs it under the verify sandbox (no network, no `~/.config/gh`) with
`acceptEdits` keeping edits in the worktree, then stages the diff, runs recital, resumes the agent
to act on the findings and tag them, and runs recital again while that changed the diff. The first
round's brief makes the advisory same-shape notes (`**plausible**` fanout, `**inferred**` result) part
of the fix (`ADVISORIES_BRIEF`); from round 2 the agent may change the diff only for a bug in its own
lines, and files a wrong result in a file it doesn't change (the script opens the issue and puts its
number in the tag, `file_tags`) or drops a lesser one with the reason (`NARROW_BRIEF`), so the rounds settle. Up to
`RECITAL_ROUNDS`, or once the session's agent has spent `BUNDLE_USD`, then it goes back to you; an agent that reverts its whole fix on a finding leaves
the bug `left` with the finding as the reason, no worktree), and commits, pushes and opens the PR itself, its body flagged
when the fix changes what is drawn on screen (look before you merge). Then it waits for the PR's CI and mergeability: red CI goes back to the same
session with the failed jobs' log excerpts (an unrelated failure is re-run once), a conflict with main
as a merge the agent resolves; after `CI_ROUNDS` (2) still red, the bundle goes back to you. The macOS
jobs don't gate a fix PR (`NON_GATING_RE`): it neither waits for nor counts them, because GitHub's macOS
arm64 pool often takes no job at all (11 of the 20 fix PRs of 2026-12-16..17 were red from macOS
alone). `main` and `verify-macos` still run them on every merge, and the PR shows their state. `main`'s
ruleset still requires them to merge, so every night-scheduler tick (and each `--auto` run, at its start and
its end) re-runs the cancelled jobs and the red macOS ones of every open fix PR (a tick: of any PR set to auto-merge) none of whose gating checks
failed (`rerun_held`, up to `RERUN_ATTEMPTS`, 4 runs, counted by GitHub). A job no
runner took (cancelled, no runner: `never_ran`) or whose
log is GitHub's `BlobNotFound` storage error never ran its tests: no agent and no round, its jobs are
re-run (`INFRA_RERUNS`, 2); still lost, the PR is left open at stage `ci-infra`, and each later run looks
again (`recheck_infra`): green, its bugs are fixed; lost again, re-run (`INFRA_RECHECKS`, 3 runs);
red for a real reason, conflicting or closed, it is yours. A `gh pr create` that GitHub fails (`HTTP 5xx`,
GraphQL's *Something went wrong*) is tried again, after checking the branch's PR wasn't opened anyway. A bug
counts as fixed only once its PR is green and mergeable. Then it sets the PR to merge on its own
(`arm_merge`: `gh pr merge --auto --squash`, so GitHub merges once `main`'s required checks pass, macOS's
too), unless the fix changes what is drawn (`visual`) or a bug of it has impact `result` or none
(`merges_itself`): those wait for you, their PR body says why. A `ci-infra` PR that turns green later
(`recheck_infra`) is set the same way. Every tick sets any green, mergeable fix PR whose bugs are all
`fixed` with `merges` on their `auto_fix.jsonl` rows and isn't set yet (`arm_green`): one that went
green after its session, or whose `gh pr merge` failed. Never one whose auto-merge was ever turned off
(`gh pr merge --disable-auto`): that stays off. Deps and gaps PRs never merge on their own. After the agent, nothing of the worktree's
runs outside the sandbox: recital and the commit-msg hook run from your checkout, and git with the
hooks path pointed there. The script stops, worktree left, if the agent changed the worktree's
`.git` pointer, `.githooks`, `.claude` or `.mcp.json` (ignored files included), if the diff touches
`.github/`, the hooks, `pixi.toml`/`.lock`, any `CLAUDE.md` or the fence itself (`PROTECTED`), or
if it holds a credential. A fixed bug gets the same answer `[f]` gives, noting the PR. One the
agent called not real, or left, stays in your queue with its reason on the card
(`~/.cecelia-effectiveness/auto_fix.jsonl`) and isn't tried again; a failed session is removed and
tried once more. A guard, recital, commit or push that stops puts the bundle back in your queue, `left`; its card
names the worktree, and `[f]` opens a session on that work instead of a fresh worktree (not when
the agent changed what runs outside its sandbox: then `[f]` starts fresh). Sessions run with
`PYTHONDONTWRITEBYTECODE=1` (`agent_sandbox.agent_env`): their own commit hook imports
`.claude/hooks/*.py`, and the `__pycache__` that left once stopped every fix of a run at the first guard.
**`--resume-stopped`** takes such worktrees up again: one whose surface holds nothing but bytecode caches
(`resume_problem`: this repo's worktree, no commits, anything else refused) gets the caches deleted, a
recap session that reports the fix the stopped session never did (it changes no file), then recital, commit
and PR as usual. It starts no fix session; smallest change first, so `--limit 1` is the trial; each bundle
is tried once (`resumed` on its rows). The agent can't run recital itself (its
reviewers are `claude -p` runs, which need the network), so this was deferred until the record
routinely carried 5+ `fix` bugs (14 on 2026-10-09). The `[f]` sessions it was measured against had
you in them; read the first few auto PRs for sibling call sites the agent missed.

**Run by hand, and where it is.** A run outlives the terminal it was started from: it ignores the
hangup, and when the terminal goes its output moves to `cron/auto-<ts>-terminal-lost.log` (a closed
tab once ended a run after two sessions). `--detach` starts it in the background straight away,
logging to `cron/auto-<ts>.log`. One run at a time (`auto_run.lock`): a second one, the nightly
window's included, starts nothing while one is going (the night scheduler waits for a hand run instead
of starting the window beside it). Each run writes where it is to
`~/.cecelia-effectiveness/auto_run.json` (`effectiveness/auto_run.py`), and `pixi run recital-console`
and `pixi run agents` show it as one line under the header: running (sessions done of total, spend,
the bug it is on, the deadline, the log), finished and how (for 12 h), or **died**: the process gone
with no end written, which a kill or a lost machine looks like, with the log to read.

**Red dependency PRs.** Each night, before `--auto`, the window runs `judge-deps` (`scripts/judge/deps_fix.py`)
on every open Dependabot or `update-deps` PR whose CI finished red. A green bot PR is yours to merge; a
red one means a bump broke something, and finding which is the work this takes off you. One session per
PR, through the same pipeline as `--auto` (`auto_fix.run_job`: fence, recital rounds, PR, CI rounds):

- The worktree is made off **the bot's branch**, so the bumped packages are installed: the agent has no
  network to install them itself. It reproduces the failure, names the bump, and fixes our code for it.
- Its PR to main carries the bump **and** the fix, never a push to the bot's branch (`docs/DEV.md` →
  *When CI goes red*). Once green, the bot PR gets a comment pointing at it. Dependabot closes its own PR
  when the versions reach main; close an `update-deps` PR by hand.
- An upstream regression with no fix in our code comes back `left`, with the hold it proposes (a
  Dependabot `ignore` range, or a pixi cap plus its `docs/TODO.md` item). Those files are fenced
  (`auto_fix.PROTECTED`), so you make the hold.
- The brief carries the bot PR's version table and the failed jobs' logs, never its release notes:
  third-party text has no place in an unattended agent's prompt.
- Each PR is tried once per head commit (`~/.cecelia-effectiveness/deps_fix.jsonl`); a rebase or a new
  bump gets a fresh try. A worktree left from an earlier try (`cecelia-deps-<n>`) blocks a retry until
  you remove it.

Logged to `cron/deps-*.log`, under the window's deadline; `Environment=JUDGE_DEPS_FIX=0` skips it.

A bug you started a fix session for isn't offered again. The next pass marks it `gone` once the fix
has merged; if it hasn't, the bug is still open there and back on the list. The bugs are also in
`~/.cecelia-effectiveness/judge-runs/<date>.md` for any session pointed at the record.

The rules-only PR only carries `EFFECTIVENESS.md` to main: merge it whenever, and answer its
proposals in `judge-review`.


**Coherence gaps.** Last, after `--auto`, on the night the weekly pass ends, the window runs `judge-gaps` (`scripts/judge/gaps_fix.py`):
the gaps `docs/architecture/gaps.md` lists — where the code breaks its declared rules (two ends of a
boundary that don't match, a Julia call up the layer order, the viewer engine reaching into an app store,
an import loop). `test_architecture_gaps.py` already stops the list from growing; this makes it shrink.

- The easiest few a week (`WEEKLY` = 3, or `--limit N`): broken ends first, then in `gaps.md` order.
  `route-uncalled` is never taken: deleting a route, or keeping it for a consumer to come, is yours.
- One session and PR per gap, off main, through the same pipeline as `--auto` (`auto_fix.run_job`). The
  agent closes the gap, regenerates the views, lowers the ceiling (`pixi run arch-gaps-baseline`) and
  runs the tests, so the PR shows the gap gone and the baseline one lower.
- A false alarm comes back `not_real` with what the extractor misread; a gap that needs a design choice
  comes back `left` with the choice. Both stay in `gaps.md` for you. Each gap is tried once
  (`~/.cecelia-effectiveness/gaps_fix.jsonl`, keyed by kind + subject).
- `JUDGE_GAPS_FIX=0` in the unit skips it.

**The request ledger.** First, before the pass, `cron_pass.sh` runs `pixi run requests`
(`cecelia.effectiveness.request_ledger`): the asks in the local request store whose PRs have merged
become one `requests/<date>` PR appending to the month files in `docs/requests/`, which you read and cut before
merging. Plain code, no model, so it runs whether or not the pass succeeds, once, not per attempt. While
last week's ledger PR is open it does nothing; after it merges, the next run marks the records you kept
`published` and the ones you cut `withheld`. `JUDGE_REQUESTS=0` in the unit skips it; log
`cron/requests-*.log`. Design: [`../todo/REQUEST_LEDGER_PLAN.md`](../todo/REQUEST_LEDGER_PLAN.md).

**The tidy.** Last, after a pass and after the nightly fix window, `cron_pass.sh` runs
`pixi run park-finish` (stops the parked sessions released at 20:00 whose PR merged, or that are done with none open:
[`../todo/PARK_RELEASE_PLAN.md`](../todo/PARK_RELEASE_PLAN.md)) and then
`pixi run prune-worktrees --remove`, which takes the merged, clean, unused worktrees, the fix agent's
included. Plain code, never fails the run; `JUDGE_TIDY=0` skips it; log `cron/tidy-*.log`.

## The chart

[`AGENT_RECORD.md`](AGENT_RECORD.md) embeds three SVGs from the orphan `judge-assets` branch (the
README links there). `week-by-area.svg`
(`week_chart.py`): one row per area, sorted by its share of prompts. Each merged PR lands in one area by the files it
changed (weighted by lines, its title one more vote; hub files such as `Cecelia.jl` and the test suites don't vote).
Per row: the area's share of each recorded week's prompts (a heatmap of the last 8 weeks, faint under 5
prompts), its share over the last 4 whole weeks (the Dev process row against the maintainer's ceiling in
`effort-ceiling.toml`, marked ▲ when over; it ships unset), the PRs
merged each of the last 26 weeks stacked by who started them (a typed ask in the request store; a
judge-review brief: a `fix-…` branch with a session record or a brief among its prompts; the judge's
auto-fix: a `fix-…` branch with no record, its sessions run headless; else no recorded ask; light grey
before the store began), and real bugs per 10 reviewed PRs over the weeks the judge has had 14 days on.
The counts go to `effort-by-week-area.csv` beside the SVG, one row per week and area, unknowns blank; a rerun replaces
rows by week and area, and an area-rules change (the `rules` column) recomputes them all. `effectiveness.svg`, the weekly
chart, and `findings-flow.svg`, where every finding went (`flow_chart.py`: recital → bug check →
verify agent → real bugs, cumulative since logging began up to the weekly chart's *Data through* day, so both end together, each column to its own scale; under it, the
lines from recital's unfixed notes to the bug check's total, which add up: wrong home, gone before the
judge listed them, logged since the last pass, merged per function, and what else feeds it). What they show
and what they can't is in [`AGENT_RECORD.md`](AGENT_RECORD.md). `chart.py` builds them in three steps:

- **Aggregate.** Per ISO week: changes reviewed, sessions, each reviewer's median wait and, once
  logged, its tokens (from the `_run` rows), PRs merged
  (merge and `(#n)` squash subjects on the pinned SHA's first-parent line), findings by
  their latest outcome (the `_finding` / `_finding_resolved` rows, joined on slug the way the rollup
  does), and how many first-parent commits on the pinned SHA touched the reviewer prompts or
  `CLAUDE.md`, the fix sessions' outcomes (`auto_fix.jsonl`) and the judge's tokens. Per pass record
  (`judge_passes`): the real bugs still open by age since first flagged, the real bugs found gone for
  the first time, the tokens per stage, and the work list (every `open` and `unjudged` bug by
  verdict, how many are old, how many of the last pass's list it found gone). Numbers only.
- **Render.** A hand-written SVG, deterministic: same numbers, same bytes. Six slots, 2 × 3, drawn
  like a paper figure (lettered, y axes with round ticks): a changes reviewed and PRs merged; b share
  fixed before commit, one line per reviewer; c the work list at each pass from `WORK_LIST_FROM`,
  stacked by verdict, with *N old* and *N fixed* over each bar; d fix sessions per week by outcome;
  e median review wait, per reviewer; f tokens per week, the reviewers' and the judge's, once a whole
  week is logged, until then a note. Numbered dotted rules on the week panels mark `EVENTS`. What
  each counts: [`AGENT_RECORD.md`](AGENT_RECORD.md). The week still running isn't drawn (c
  can't show a pass not yet run either; it's in the JSON). Partial and
  low-session weeks are hollow points on dashed segments with a `*` (leading low-session ones aren't
  drawn); a week with no token data gets a `*` at f's baseline. Fixed is sky blue and what waits on
  the maintainer vermillion (as `fixed_pre_commit` and `dropped` are), waiting bugs the figure
  neutrals (`chart.WORK_LIST`, `FIX_OUTCOMES`), the reviewers Okabe-Ito swatches from
  `share/console_palette.json` on the public figures' shared light surface and dark ink
  (`figure_style.py`), so it reads the same on GitHub's light and dark themes; the numbers are in its
  `<desc>` too. The flow chart is drawn the same way, its counts under `flow` in `effectiveness.json`. Every label is fixed text or a
  number, XML-escaped anyway; an outcome the code doesn't know is drawn as *no outcome logged*.
- **Publish.** A blob per file, a tree and a commit with no parent (`git hash-object` / `mktree` /
  `commit-tree`: no checkout is touched), force-pushed to `refs/heads/judge-assets`, so the branch
  is always one commit. The `git` runner (`chart.Git`) allows only those calls, `ls-remote` of that
  ref, and a push of a bare SHA to it: nothing else runs on the owner's credentials. The push is
  skipped when both SVGs are byte-identical to the last ones pushed and the branch still holds that
  commit (`~/.cecelia-effectiveness/chart/pushed.json`); a deleted branch is pushed again. A failed
  push writes nothing, so the next pass tries again.

`raw.githubusercontent.com` serves the SVG as `image/svg+xml` with a 5-minute cache, so a push
shows in `AGENT_RECORD.md` within minutes. If the branch is deleted, the images break until the
next pass (or `pixi run effectiveness-chart -- --push`) recreates it.

## Commands

| | |
|---|---|
| `pixi run judge-weekly` | The pass. `-- --no-pr` writes the record only, `-- --dry-run` prints it, `-- --no-issues` publishes the old record-PR layout |
| `pixi run judge-bugs` | The sweep, printed (`--no-judge` is free) |
| `pixi run judge-verify --date D` | Verify a record's bugs; prints, never writes. `--write` verifies what the newest record's pass left waiting and writes it in (the nightly window) |
| `pixi run judge-rules` | The rule table + proposals, printed |
| `pixi run judge-plans` | The plan post-mortem: cases + `M` proposals, printed (makes judge calls for unjudged plan edits) |
| `pixi run judge-run-reviews` | The run reviews a pass would log and the agent causes per guide, printed; logs nothing |
| `pixi run judge-review` | Decide, work the open bugs (`[f] fix now` opens a briefed session), then the rule proposals (`[e] edit the rule`); `--date D` an older record, flagged superseded on every screen; `--all` also shows the work `--auto` still holds |
| `pixi run judge-review --auto` | Work the `fix` bugs worth a session (impact `result`/`user`/`convention`, worst first) and the `decide` ones you answered, unattended, one PR per session (`--limit N`, `--dry-run`, `--detach` to run in the background, `--resume-stopped` for worktrees a run fixed but stopped before recital) |
| `pixi run judge-deps` | Work the red Dependabot / `update-deps` PRs unattended, one PR each (`--limit N`, `--dry-run`) |
| `pixi run judge-gaps` | Close the easiest few coherence gaps from `docs/architecture/gaps.md` unattended, one PR each (`--limit N`, `--dry-run`) |
| `pixi run judge-record D --mirror` | Re-render a stored record |
| `pixi run effectiveness-chart` | Render the public charts to `~/.cecelia-effectiveness/chart/`; `-- --dry-run` prints the push, `-- --push` publishes to `judge-assets` |
| `pixi run judge-issues` | What the issue mirror would do for the newest record, every body printed; reads only. `-- --apply` does it, for the newest record only. `-- --landed` only the nightly close of issues whose fix is on main (`--apply` to close) |

On the usage limit, `judge-bugs` / `judge-verify` / `judge-rules` print one line with when it lifts
(`judge-bugs: usage limit — lifts 2026-10-07T01:40+11:00: …`) and exit 75, not a traceback.

Timer install, adjust and uninstall steps: [`scripts/judge/systemd/README.md`](../../scripts/judge/systemd/README.md).
