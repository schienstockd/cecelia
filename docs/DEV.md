# Development workflow

How we change this repo: branches, commits, pull requests, releases. For *what* the code
does see the per-area docs linked from [`CLAUDE.md`](../CLAUDE.md); for the dev loop and
testing commands see the **Development** and **Testing** sections of `CLAUDE.md`.

Repository: `git@github.com:schienstockd/cecelia.git` (default branch **`main`**).

## Golden rule — never commit or push to `main`

`main` is protected by convention. **All work lands via a feature branch + pull request**, even
docs and one-line fixes. Never `git commit`/`git push` directly onto `main`. Releases are tagged
off `main` *after* the PR has merged (see below).

Agents (Claude Code): **ask before every commit and before opening/pushing a PR — explicitly,
each time.** Do not commit or push proactively, even mid-task or after a general "go ahead" to do
the work: approval to *make a change* is not approval to *commit* it. First show the file list and
the proposed commit message(s) (and the branch), then wait for confirmation. If the current branch
is `main`, branch first.

## Branches

Branch off the latest `main`, named with a conventional-commit-style prefix matching the change:

```
feat/<short-slug>      # new feature        e.g. feat/leiden-clustering
fix/<short-slug>       # bug fix            e.g. fix/track-id-nan
docs/<short-slug>      # documentation      e.g. docs/ci-badges
chore/<short-slug>     # deps, tooling, infra  e.g. chore/drop-pythoncall
refactor/<short-slug>  # behaviour-preserving cleanup
```

```bash
git switch main && git pull
git switch -c feat/<short-slug>
```

Keep a branch scoped to one logical change. Don't pile an unrelated fix onto a branch that
already has someone else's work in progress — branch again.

## Commits

Conventional-commits style, matching the existing history (`feat(import): …`,
`docs(readme): …`, `chore: …`):

```
<type>(<scope>): <imperative summary>
```

`type` ∈ `feat | fix | docs | chore | refactor | test | perf`. Scope is optional but
encouraged (`import`, `update`, `gating`, …).

When a commit is authored by Claude Code, end the message with the trailer:

```
Co-Authored-By: Claude <model> <noreply@anthropic.com>
```

`<model>` is the model **actually writing that commit** (`Claude Opus 5`, …) — read it off the
running session, don't copy it from here. This line named one version for a long time and kept
naming it after that model was superseded, which made the trailer a record of when the rule was
written rather than of who wrote the commit.

The `commit-msg` hook then adds the exact record, the same one `author_stamp()` keeps for Claude's
project writes. You don't type it:

```
Claude-Model: claude-opus-5-5
Claude-Code: 2.1.312
Claude-Session: <session id>
```

The model and version come from the **committing agent's own transcript**. A subagent's commit
names the subagent's model, because its env is identical to the parent's and only the PreToolUse
event says who is calling. The Bash guard records that just before the `git commit` runs. If no
fresh record from this session exists, `Claude-Model` is left out rather than guessed. With one, the
hook also corrects a Claude `Co-Authored-By` line that names another model (a subagent copies its
parent's). It touches only a message with exactly one Claude co-author line; human co-authors are
never touched. Code:
`.claude/hooks/claude_attribution.py`, formatting in `python/cecelia/effectiveness/attribution.py`.

Ship the test in the same commit as the code (see `CLAUDE.md` → **Testing**), and update the
relevant doc in the same change (see `CLAUDE.md` → the *Keep the docs current* table).

### State reservations before committing (agents)

Every time you're told to commit or push — **including** when the maintainer asks *"what's the PR url?"* (that
request itself is the go-ahead to commit + push, so don't stall on extra `git status` round-trips) —
**first volunteer your honest reservations about the change**, in the same turn, before running the
commit. Not a reassurance; a short, prioritized list that separates:

- **Unverified — "go look"**: what you did *not* actually exercise. The most common one: the change
  was typechecked/tested/built but **never run in a browser / driven end-to-end**; also any shipped
  component you refactored and didn't re-verify (a regression surface).
- **Real limitations**: perf/fetch-volume concerns, edge cases you didn't handle, options that are
  silent no-ops, stale-state paths.

If any reservation is material, pause for the maintainer's call; if there are genuinely none, say "no
reservations" and proceed. This is not the same as re-asking permission every turn — state the risk
once, then act on the go-ahead. The maintainer added this rule after reservations surfaced only when they asked
"any reservations?" *after* a merge — they belong at the decision point instead.

## Pull requests

Open a PR against `main` for review; **the maintainer reviews and merges** (PR #1 merged this way). An agent
**asks first** (see the golden rule) before pushing the branch or opening the PR.

- The `gh` CLI **is installed and authenticated** in the agent environment, so an agent pushes the
  branch and opens the PR itself with `gh pr create`, then relays the PR URL. (This section used to
  say `gh` was absent and that the agent should hand over the `pull/new/<branch>` link for the maintainer to
  open and paste a body into — that stopped being true, and the stale instruction had agents doing
  the manual dance for no reason.)
- **Keep the PR body short: aim for 120 words, at most 150** (the Bash guard refuses more; the footer,
  code blocks and up to 40 words per fixed issue don't count). A PR that fixes issues starts with one line per issue. Then say what else changes for the user, and
  only the lines that apply:

  ```
  - Fixes #N: **fixed** — <what now works, in one sentence>

  Results: <what changes in a value, a saved population or a default>   (required when one does)
  Look at: <what to check in the app, or in the diff>
  Not checked: <what wasn't run or seen>
  Left: #N, or <what> is minor because <why>
  ```

  The guard refuses a bare `Fixes #N`: the reader would have to open the issue. The night's fix PRs use the same line.

  No test counts, function lists or review rounds: the branch's commit messages have them. Nothing that is only true until
  the merge, except the order to merge in: the body stays on main, so "read before merging" or "merges by itself" goes in a comment on the PR.
- **Merge with `--squash`: the title and description become main's commit** (the repository's squash setting). The branch's commit messages, with the
  recital, stay on the PR's Commits tab, so a reservation that should outlive the PR goes in the description.
- **One change per PR.** A fix that changes results gets its own PR. A small extra gets one `Also:` line. Steps of one change
  opened the same day are one PR.
- **The title says what changed**, with no status words or finding ids.
- **If the change differs after the PR is opened, rewrite the body** before the merge:
  `gh api repos/schienstockd/cecelia/pulls/<N> -X PATCH -F body=@<path>`. (`gh pr edit` asks for the PR's classic projects, which
  GitHub retired, and fails.)
- **Stacked PRs merge parent first.** Don't arm auto-merge on a child while its parent is open: it would land the parent's
  change under the child's title.
- **Write the body to a file named after the branch, in its own Bash call; open the PR in the next one, with literal paths**
  (`gh pr create --body-file <path>`). The guard runs before the command, so it refuses a body it can't read as it will be sent: a path
  with a variable, stdin, `--fill`, or a file the same command may still write. Comments and issues are read the same way.
  A session started in the folder above the checkouts runs the guard from the checkout that folder's `.claude/settings.json` names:
  pull that one after the guard changes. Why: [`todo/PR_BODY_PLAN.md`](todo/PR_BODY_PLAN.md).
- End PR bodies (when an agent drafts one) with the footer **naming the model id and Claude Code
  version writing it**:

  ```
  🤖 Generated with [Claude Code](https://claude.com/claude-code) · <model id> · Claude Code <version>
  ```

  The Bash guard blocks `gh pr create|edit` into a cecelia checkout whose `--body-file` / `--body`
  lacks the exact line for the calling agent, and prints that line, so copy it from there. The same
  goes for `gh api …/pulls[/N]` setting `body` (`-f`, `-F body=@file`, `--input`). Comment and review
  endpoints aren't PR bodies: they carry the public-reply line below.

```bash
git push -u origin feat/<short-slug>
gh pr create --base main --title "<what changed>" --body-file <path>
# relay the PR URL it prints
```

### Agent-authored public replies are attributed

Anything an agent posts to a **public surface under the maintainer's account** — an issue comment, a
discussion reply, a review comment on someone else's PR — ends with an attribution line naming the
model:

```markdown
---

*This reply was written by Claude Code (<model>), working in this repo on @schienstockd's behalf
— as was the fix in #<pr>. Cecelia is openly AI-assisted; see
[`CLAUDE.md`](https://github.com/schienstockd/cecelia/blob/main/CLAUDE.md). Anything here that needs
a human decision is theirs.*
```

`<model>` is the model **actually writing that reply** (`Claude Opus 5.5`, …), and the Bash guard
enforces it. A `gh issue comment`, `gh pr comment`, `gh pr review`, `gh issue create|edit` or
`gh api …/comments|reviews|issues` whose body lacks `Claude Code (<model>)` for the calling agent is
blocked, **on any repo**, and the block prints the line with the model filled in
(`attribution.reply_line`; for a user-report issue, the footer in [`USER_REPORTS.md`](USER_REPORTS.md)).
Drop the `— as was the fix` clause when there is none.

Same rule, and the same reason, as the commit trailer above: this doc pinned one model there for
months and kept pinning it after that model was superseded, so what shipped recorded when the rule
was written rather than who wrote the thing.

The objection is not the AI involvement — this project says it is AI-assisted on the front page.
It is the **implied claim of authorship**: the comment carries the maintainer's name and an outside reader
assumes they typed it. Prompted by the reply on #540 (2026-08-13), which went out unmarked and read,
in their words, like AI.

Scope: outward-facing text landing under the maintainer's identity. **Not** commit messages (they carry the
`Claude-Model` trailers), not PR bodies (the footer above names the model), not code comments, not
chat.

### The request ledger

Each `gh pr create` from a Claude Code session records the ask behind it (the prompts you typed,
scrubbed) in a local store, `~/.cecelia-effectiveness/requests/` (beside the effectiveness log; it
outlives worktrees). Nothing there is public. Once a month the nightly fix window (`pixi run requests -- --nightly`) turns
the asks whose PRs have merged into a **draft on this machine**, `~/.cecelia-effectiveness/requests-draft.md`; the
consoles say when one waits. Read it (what to check comes first), cut or rewrite what shouldn't be public, then
`pixi run requests -- --publish` opens the `requests/<date>` PR to `docs/requests/` with what is left. The repo is
public, so opening that PR is publishing. Put names that must not go out in `requests-private-terms.txt` beside
the draft, one a line: entries with one are listed first. `pixi run requests -- --dry-run` prints the draft
and writes nothing; `JUDGE_REQUESTS=0` in the nightly unit skips it (nothing is lost: the
records wait). Once a week the window also replays the last 14 days of transcripts and adds a `recovered` record
for a merged PR whose create the guard missed (a `cd $W && gh pr create`, say); the log names them.
Design: [`todo/REQUEST_LEDGER_PLAN.md`](todo/REQUEST_LEDGER_PLAN.md).

### Park a session for the evening

When a session is cleared to finish on its own, type `! pixi run park` in its window (no model turn),
then close the window, or leave it to close by itself (next section). From 20:00 the night scheduler (`night.timer`, `pixi run night`) resumes the parked
sessions in the background, oldest first and at most 4 at once, with `claude --bg --resume`, telling it to work through the whole arc on its
own, no check-ins: commit, open the PR, merge when green with `gh pr merge --auto --squash`, fix CI and
conflicts, stop when merged or when it needs you.
`! pixi run park "<message>"` tells one session something else; `pixi run release` releases now;
`pixi run parked` lists them, and `pixi run parked -- --drop <name>` takes one out, or closes a
released one you have dealt with.

- **Recital rules:** every release and resume also tells the session to come up to `origin/main`, re-read the
  recital rules and answer every finding (`park.RULES`): they can change while it is parked. A wrong result
  only you can decide on is left uncommitted.
- **Skipped:** a session whose window is still open (a resume would start a copy), until that has sat idle for 3 hours and closes.
- **Usage limit:** a released session the limit stops is resumed with "continue" within 15 min of the
  reset, before any new one starts (at most 3 times a day). Nothing new starts after 06:00: night work
  the limit stopped waits for the next 20:00; work started by day is still resumed by day.
- **The nightly fix** waits until no parked session is left. From Saturday 20:00 to Monday 06:00 it goes first:
  parked sessions, and limit-stopped ones, start only when it has nothing left to do or 12 fix PRs wait to merge, else
  on Monday at 20:00; one already running carries on. Every *20:00* in this section and the next is a weeknight's
  ([`todo/NIGHT_SCHEDULER_PLAN.md`](todo/NIGHT_SCHEDULER_PLAN.md)).
- **Morning:** released sessions are background rows in `pixi run agents`, with their PR and CI;
  a yellow *needs you* line names each one that ended on something for you (its `NEEDS YOU:` line, what it
  is blocked on, or no PR); `claude attach <id>` opens it, and `! pixi run park` parks it again.
- **Tidy:** the nightly fix run ends with `pixi run park-finish` (stops the released sessions whose PR
  merged, or that are done with none of their PRs open) and `pixi run prune-worktrees --remove`, so their worktrees go once they are a day old.
- **Ledger:** what release sends is not recorded as your ask or approval.

Design: [`todo/PARK_RELEASE_PLAN.md`](todo/PARK_RELEASE_PLAN.md).

### Sessions close when you are done with them

Two things say that you are: `! pixi run park`, and "merge when green" (or "auto-merge") typed in the session. The night
scheduler's tick, every 15 minutes by day too, closes such a session, window or background, once it has sat idle for 3 hours
(`effectiveness.close_done`). After "merge when green" also only when a PR of it has reached `main` since you last typed
there, none of the PRs it worked with is open, and it asks nothing. One with a background command running, a timer from the last
week, a usage limit or a hold in the work list stays.

The terminal is back at its shell, and `claude --resume <id>` opens the conversation again; text typed but not sent is lost.
`pixi run close-done` says which would close now, `pixi run close-done -- --now` closes them, and
`journalctl --user -u night.service | grep close-done` lists those that did, each with its resume command.

**To end one yourself, press `d` on its row** in `pixi run recital-console` — its last reply has to show in the pane below,
and a second `d` confirms. None of the rules above hold it back then: a question, a usage limit, a hold, a turn still
running, all end with it. `d` does three things at once (`close_done.end_session`): what runs it stops, its park record
closes so no release or resume starts it again, and its row goes off the list whichever reading of what it left would build
it — `a` (all sessions back) leaves it closed too. The conversation stays: `claude --resume <id>`, and a session you bring
back that way is listed again as soon as it does anything, because it is work again. The whole act is all or nothing:
nothing is undone while something still runs the session, or where that cannot be read at all (no `/proc`), so a stop that
fails leaves everything as it was and keeps the row, rather than hiding a session that can still act.

On a PR's row `d` means something else, and keeps its older meaning: you have read that report, so the row goes until the
PR's state changes. A PR is not yours to end; a session is.

### Reboot without losing the open sessions

`pixi run pause` saves which Claude Code sessions are open and names the ones a reboot would interrupt (working, a
background command, a recital, the night fix); wait for those or not. It stops nothing. The night scheduler's tick saves
the list every 15 minutes as well, so a crash loses at most that.

After the reboot they are rows of `pixi run recital-console`, under *open before the reboot*, each with its open
question or last recap.
`Enter` brings one back in the background, on the model it had, and opens it in the same terminal; `d` takes one off the list.
`a` brings all of them back, after a `y`, but those on hold or parked. The ones the reboot cut off, going by where their
transcript ends and by the last save for a background command, are told to go on where they left off; the others stay idle. Nothing starts before that, and nothing else is sent to a session. One you open leaves the section; the others stay for 14
days. `pixi run pause -- --list` prints them too, with the command that opens each in a window. The conversation comes back; what ran inside it
(a background command, a monitor) does not.

### Hand off a bug without opening a window

`pixi run ask "<what is wrong>"` makes a worktree (`cecelia-ask-<id>`, branch `ask-<id>`; the bootstrap
takes a few minutes) and starts a background session there with the same release line as a parked
session: whole arc, merge when green, no check-ins. `--clip` adds the screenshot on the clipboard,
`--image <file>…` others; `--park` waits for the 20:00 release instead of starting now.

- **Watch:** it is a row named `ask-<id>` in `pixi run agents` and `pixi run recital-console`,
  flagged `asks` when it stops on a question.
- **Answer:** `pixi run ask --answer <id> "<text>"` (or `--file <answers.md>`) sends it now; a busy
  session gets it at 20:00. `claude attach <id>` to talk it through instead.
- **Tidy and ledger:** as for parked sessions. The ledger keeps your ask and your answers, not the
  appended release line.

Design: [`todo/ASK_QUEUE_PLAN.md`](todo/ASK_QUEUE_PLAN.md).

## What to press after you change something

Nothing in the Julia halves is hot-reloaded — Revise is loaded but nothing ever drains its revision
queue, because a server has no REPL prompt to hook (see `docs/RUNNER.md` and the plan's Phase 0). So a
code change means a restart. The question is only *which* restart.

**Settings → System → Restart is the replacement for `Ctrl-C` + `pixi run dev`.** It exits the backend
with a sentinel the supervisor relaunches from, and on the way out it stops napari, the preview worker
and Pluto — so they come back fresh too. The one thing it deliberately leaves alone is the **task
runner**, which is the whole point of it.

| you changed | what to press |
|---|---|
| `frontend/` | nothing — Vite hot-reloads |
| `api/src/*.jl` (routes, sockets, handlers) | **Restart** |
| `app/src/*.jl` (the package) | **Restart** |
| `app/src/tasks/**` or a `*_run.py` — the code that runs on an image | **Restart**, then **Restart** on the Task runner row |
| `preview/preview_worker.py` | **Restart** (it stops the preview worker too) |
| `pluto/` | **Restart**, or just the Notebooks row |

The runner is the exception because it is **built** to survive a restart — otherwise a backend edit
would still cost you a running segmentation. The tax is that it keeps the code it started with: its row
shows **"old code"** with its commit when it is behind, and its Restart refuses while it still has work
(press again to force). If you are iterating on task code and would rather not think about it, turn the
runner off and Restart is enough for everything.

`Ctrl-C` + `pixi run dev` still works and is still the right move when a `struct` change has left the
process wedged — it just costs you whatever the runner was doing, because the supervisor's teardown
takes it too.

A **crash** no longer costs you that. The supervisor relaunches the backend on a fault instead of
exiting, and leaves every child running, so the runner keeps its task and the fresh server adopts it —
you see `[dev] backend crashed — relaunching` and the traceback stays on screen. Three faults inside a
minute and it gives up (a server that cannot boot should say so, not loop). Full rule:
[`docs/RUNNER.md`](RUNNER.md) → *Lifecycle*.

### Stopping the app — why it is not just `kill`

If you have ever pressed Quit or `Ctrl-C` and watched hundreds of lines of Julia backtrace scroll past,
ending in `Allocations: … ; GC: …`, and then found the app still there — that is not a crash in
Cecelia. It is Julia 1.12's signal and exit behaviour, and four separate things had to be handled.

| what | why it broke stopping |
|---|---|
| `exit()` tears down the JIT + thread pool while threads are live | With a worker mid-compile it **segfaults** (3 of 5 runs, measured). `dev.jl` reads a fault as a crash and relaunches — so Quit came straight back up. Every exit path now uses `_exit_now` (POSIX `_exit`): no atexit, no teardown, and the exit code that carries intent is actually delivered. |
| a signal-driven exit needs every thread at a safepoint | A thread inside codegen or a blocking `ccall` never reaches one: the process prints every thread's backtrace and **keeps running**, still holding its port. An idle `-t auto` julia dies on SIGTERM in ~0.4 s; one with every worker busy was still alive after 8 s. So a lone SIGTERM cannot stop the backend — and `pixi run stop` sent exactly one, then printed "stopped". |
| nothing unwound on `Ctrl-C`, so no teardown ran | The supervisor's whole `finally` was dead code. Verified live on a real session: a `Ctrl-C` left the **task runner** alive on :7657 with nothing able to reach it again. |
| the backend shared the terminal's process group | Both processes got `Ctrl-C` at once. The backend died first with Julia's unhandled-`InterruptException` status (**exit 1**), the supervisor's `wait` returned normally, and the crash classifier read exit-1 as a fault and **relaunched the app the user had just stopped**. |

**How it works now.** The backend runs in its own process group (`detach = true`), so `Ctrl-C` reaches
only the supervisor. The supervisor then stops it *by asking* — `POST /api/app/shutdown`, the very
route the Quit button uses — and only escalates if that is ignored:

```
ask (/api/app/shutdown)  →  SIGTERM  →  SIGKILL  →  verify the port is free
```

Each step is a downgrade on the one before, which is why the order matters: the ask is silent and
complete, SIGTERM still runs the backend's `atexit` teardown but prints the backtrace wall, and
SIGKILL orphans the children outright. `api/portkill.jl` is the one implementation of the
port → TERM → KILL → *verify* part, shared by the supervisor and every `pixi run stop*` task; if it
cannot free a port it says `STILL RUNNING` and exits non-zero rather than reporting success over a
live process.

Measured on the real stack (backend + Vite + task runner), from the fix branch:

| action | time to fully stop | left behind |
|---|---|---|
| `Ctrl-C` | 2.8 s | nothing |
| Quit button | 2.8 s | nothing |
| `pixi run stop` | 4.1 s | nothing |
| terminal window closed / supervisor `kill -9` | 3.7 s | nothing |

Restart and crash-relaunch are unchanged and still verified: a Restart brings the backend back and
**keeps the task runner**; a `SIGSEGV` relaunches the backend with its children left running.

**Two traps worth naming, because both look like tidy-ups.**

*Do not set `exit_on_sigint(false)` in the server.* It is what the supervisor needs, so making the two
match is the obvious next edit. In the server it is fatal: under `-t auto` the `InterruptException`
goes to whichever task is at a safepoint — routinely an idle worker inside the scheduler's own
`poptask`/`task_done_hook`, where nothing handles it — and the process dies on the spot with

```
fatal: error thrown and no exception handler available.
InterruptException()
```

skipping the teardown entirely. The server uses an `atexit` hook instead, which `jl_exit` runs on
SIGINT *and* SIGTERM, with workers idle *and* busy (all four verified). `api/test/runtests.jl` asserts
the server contains no `exit_on_sigint`.

*Do not pin the supervisor to `-t 1`.* It only spawns and waits, so one thread reads as obviously
right. At one thread Julia 1.12 does not deliver SIGINT to a process blocked in `wait` at all — it is
simply ignored, and `Ctrl-C` stops working entirely. The suite asserts the pin stays off.

Anything in the teardown path that logs is wrapped in `try`. By the time it runs, stdout/stderr are
often a closed pipe or a dead PTY (the window was closed — the case the watchdog exists for), and an
unguarded `@warn` throws EIO and takes the shutdown down with it. That was measured too: the watchdog
fired, died on its own log line, and left :8080 held.

That dump is worth recognising on sight: **it is not a crash**. It is Julia printing every thread's
stack because a signal arrived, and if the process then keeps running, it is stuck *in exit* — not in
your code. `pixi run stop` will now end it.

Why the runner is dev-only, and how it works: [`docs/RUNNER.md`](RUNNER.md).

## CI

> **Temporary ([#3453](https://github.com/schienstockd/cecelia/issues/3453)): no macOS on PRs or pushes.**
> GitHub's macOS runners often never take a job. `ci.yml` runs its macOS jobs nightly, and on a manual
> run: `gh workflow run ci.yml --ref <branch>`. A green PR says nothing about macOS until then.

Every push/PR runs `.github/workflows/ci.yml` — a smoke test from a fresh checkout, as **four
parallel jobs per OS**, split by what each needs installed:

| job | installs | runs |
|---|---|---|
| `julia` | pixi + Julia + depot cache | **package tests** (the long pole) |
| `harness` | as `julia`, on its depot cache | **downstream harness** (real tasks on planted data) |
| `server` | pixi + Julia + Node | API tests → frontend build → **frontend tests (Vitest)** → server serves `/api/health` + the frontend → **GUI route smoke** (Linux: every page renders, no project and `testpr` open) |
| `python` | pixi only | **Python tests** → MCP tests |
| `gui` | Node only, **Linux only** | **GUI tests** (Chromium, the runner's Chrome) — required, like the others |

Jobs run concurrently, so wall-clock is the longest job, not the sum. It runs as a
**matrix on Linux, Windows and macOS-arm64** (`fail-fast: false`), so a
platform-specific install/build/boot failure is caught in CI rather than by a tester — e.g. a PyPI
dep with no macOS wheel falling back to a source build. The repo is public, so
GitHub-hosted runners are free on all OSes (no minute metering — the multipliers only bill private
repos). All steps run under `bash` (Git Bash on the Windows runner). Keep it green before requesting
a merge. See `docs/SHIPPING.md` for the release pipeline.

**Adding a job is not free — it costs cache budget.** The Pixi env and the Julia depot are both
cached and share GitHub's **10 GB per-repo budget**, which the three pixi caches alone fill to
~6.4 GB. `julia-actions/cache` keys on the job name, so every *Julia-using* job adds one ~100 MB
depot cache per run per OS (today: 2 keys × 3 OSes = 6; `harness` runs the `julia` job's env and names its
cache, so it adds none). Over-splitting evicts the depot caches
before pixi's — pixi's are touched by every job and survive — which silently restores the ~200 s
precompile that #430 removed. Keep suites that need no Julia in the `python` job, and read the
budget note at the top of `ci.yml` before adding a cache or another job.

> **A PR with no checks is not a passing PR.** `pull_request` is intentionally left **unfiltered** so
> a *stacked* PR — one whose base is another feature branch, not `main` — still runs. It used to be
> filtered to `[main]`, and a stacked PR then matched no trigger and showed **zero checks**, which reads
> as green-by-absence: nothing on the page says the suite never ran. That is how #409 — the PR that
> added the package tests to CI — got reviewed with no CI. If you ever see a PR with no checks, that is
> the bug; `gh pr checks <n>` saying *"no checks reported"* is the tell. (`push` stays filtered to
> `main` so a branch push doesn't double-run alongside its own PR.)

> **Frontend typecheck — use `vue-tsc -b`, never `vue-tsc --noEmit`.** The frontend uses TS **project
> references**, and `vue-tsc --noEmit` on the root config **silently skips the `.vue` files** (exits 0
> with real errors). Verify types with **`npm run typecheck`** (`vue-tsc -b`) or `npm run build` —
> which is exactly what CI runs. **Don't merge a red CI**: a merged type error here (an unimported
> `ref`, a store method not in the store's `return`, …) throws a `ReferenceError` in a component's
> `<script setup>`, which Vue surfaces as **`Maximum recursive updates exceeded in component
> <ModuleLayout>`** and **blanks every module page** — it reads like a reactivity loop, but the root is
> a setup exception in the child component. (This cost hours on 2026-07-10; CI *had* caught both errors,
> the PR was merged red.)

### Dependency updates

Two bots open monthly PRs. Both run the full CI matrix, without macOS while
[#3453](https://github.com/schienstockd/cecelia/issues/3453) is open: before merging a lock refresh, run
`gh workflow run ci.yml --ref update-deps` and `gh workflow run verify-cellpose-v3.yml --ref update-deps`,
and wait for their macOS jobs.

| Surface | Bot | PR |
|---|---|---|
| npm (`frontend/`), GitHub Actions | Dependabot (`.github/dependabot.yml`) | one grouped minor+patch PR per ecosystem; majors individual |
| `pixi.lock` + `app`/`api`/`pluto` `Manifest.toml` | `.github/workflows/update-deps.yml` | one `update-deps` PR, body = package diff |

- **`update-deps` PRs need CI approved by hand.** A PR opened with `GITHUB_TOKEN` starts its runs in
  an approval-required state. Click *Approve and run* on the PR banner.
- **The lock refresh only moves versions inside the declared ranges.** Raising a floor or cap in
  `pixi.toml`, the `coastal` commit sha in its archive URL, a Julia `[compat]` bound, or the pixi version pinned in `ci.yml`
  (shared with `update-deps.yml`) is a manual edit.
- To refresh Julia locally: `pixi run update-julia` (prints the markdown diff). For pixi, use
  `pixi update --dry-run --json | pixi exec pixi-diff-to-markdown` to preview.

**Majors come in on purpose.** Most `pixi.toml` specs are bare floors, so a refresh carries major
upgrades too, and we keep it that way so we don't fall behind. The PR body puts the review items at
the top: pixi majors, downgrades and 0.x minor bumps; Julia downgrades, semver-breaking bumps, and
packages the three envs now carry at different versions; and everything still **held back** (pixi
caps and pins, and Julia direct deps `[compat]` blocks).

**Reviewing one.** Green CI proves the code runs. It does not prove the results are unchanged. For a
major in a library that computes on cell data (pandas, anndata, scanpy, numpy, scikit-image, scipy),
read its breaking-changes notes and run a real-data pipeline before merging (see *Real-data visual
validation* in the root `CLAUDE.md`).

**When CI goes red:**

| What failed | What to do |
|---|---|
| The scheduled run itself (unsolvable, Pkg resolve error) | No PR is opened. GitHub emails whoever last edited the cron. Read the run log in the Actions tab. |
| A major breaks the tests and you want to fix it now | **Don't push fixes to `update-deps`.** The next run rebuilds that branch from `main` and force-pushes, which drops them. Branch off it instead (`git switch -c deps/pandas-3 origin/update-deps`), fix, and PR that to `main`. It carries the lock too, so close the bot PR. |
| A major breaks the tests and the fix can wait | Cap it in `pixi.toml` (`pandas = ">=2.3,<3"`) with a comment, **and** add a `docs/TODO.md` item to lift the cap. Re-run the workflow (*Run workflow*) so the rest of the refresh lands. The cap then appears in every month's *held back* list. **A cap without a TODO item is how we get stuck on an old version.** |
| One OS only | Usually a missing wheel on that platform. Cap it under that `[target.<platform>…]` table, not globally. |
| Nobody has looked yet | The nightly fix window runs `pixi run judge-deps` on every red bot PR: an unattended session finds the bump and opens a PR with the bump plus the fix, or reports the hold to make. [`ai-assist/WEEKLY_JUDGE.md`](ai-assist/WEEKLY_JUDGE.md) → *Red dependency PRs*. |

The first CI run after a lock change is slower: every OS starts a fresh pixi cache.

Design: [`docs/todo/DEPS_UPDATES_PLAN.md`](todo/DEPS_UPDATES_PLAN.md).

### The website (`site/`)

`.github/workflows/pages.yml` builds the site (`pixi run doc-site`: `site/index.html` and the Posters page) and
publishes it to <https://schienstockd.github.io/cecelia/> on a push to `main` that touches it, and after
each release. A pull request that touches it builds it without publishing. It is not a required check;
the Posters page's parts are tested in `frontend/src/utils/postersPage.test.ts`. Conventions in
[`site/README.md`](../site/README.md).

## Releases

Cut **off `main`** after the relevant PRs have merged, by pushing a tag:

- `v*` tag → `.github/workflows/release.yml` builds the OS-independent `cecelia.tar.gz` bundle
  and publishes a GitHub Release with the install scripts.
- **Hyphenated tags are prereleases** (`v0.1.0-rc1`); a clean `vX.Y.Z` is the public release that
  makes the `releases/latest` install one-liner resolve.

*When* to cut one and *what the version means* — the cadence (a ~2-week heartbeat + event triggers),
the rc-vs-release distinction, and the pre-1.0 versioning rules — live in
[`docs/RELEASING.md`](RELEASING.md). Rationale and the full packaging/update model live in
[`docs/SHIPPING.md`](SHIPPING.md).

## Tests

Four categories, one per language layer. **All four run in CI** (`.github/workflows/ci.yml`) on every
OS in the matrix, and each has a `pixi run` task that runs the whole suite. **Keep it that way** — the
package suite was missing for a long time, which is how three Windows-only path bugs shipped. They are
spread across four parallel jobs (`julia` / `harness` / `server` / `python`), split by what each needs
installed (`harness` is off `julia` only for its length), so wall-clock is the longest job rather than
the sum; a new suite goes in the job that already has its toolchain.

- **Package (headless Cecelia):** `pixi run test-pkg`. The data model, persistence, task dispatch,
  scheduler + chain logic. Some testsets `@test_skip` when their `test-data/` fixtures are absent.
  **Add testsets to `app/test/suite.jl`**, not `runtests.jl` — the latter is just the preamble plus
  the one aggregating `@testset` that includes the body.
  `pixi run test-ratchets` runs only `app/test/suite/ratchets.jl` (~30 s): the ratchets a change most
  often trips, checked before a push.
  **Not in it: the downstream harness**, `pixi run test-harness` (`app/test/runtests_harness.jl`, ~5 min).
  It runs the real tracking, behaviour, clustering and spatial tasks on planted tracks and cells
  (`app/test/suite/harness_*.jl`). Run it when you change one of those tasks; a new phase file goes in its list.
- **API adapters:** `pixi run test-api` (`api/test/runtests.jl`). Loads `server.jl` with
  `CECELIA_NO_SERVE=1` so the handlers + shared state (`_BOUND_HOST`, `_repl_on`, …) are defined
  without binding a socket, then calls handlers directly (no live server, no ports). Fixture-free.
  Covers diagnostics + the debug-console gating/eval; extend it as more adapters gain logic worth pinning.
- **Frontend:** `pixi run test-frontend` (Vitest, `frontend/` — or `npm test` there directly).
  **Scope is deliberately narrow: pure logic extracted out of `.vue` SFCs into `src/utils/*`**
  (e.g. `startDot.ts` — the chain start-dot save/reload round-trip, which mirrors the Julia
  `_prune_to_start` pruning; a two-sided contract that can silently drift). **No component mounting,
  no jsdom, no DOM/E2E** — those are a separate, heavier decision (`@vue/test-utils`, a DOM shim) not
  taken here. Vitest is zero-config on top of the existing Vite toolchain, so the category stays cheap.
  The convention this enforces: **keep testable logic in plain `.ts` modules, not the component**, so it
  can be unit-tested without mounting Vue.
- **GUI (browser):** `pixi run test-gui` (`npm run test:browser` in `frontend/`). `*.browser.test.ts`
  mount a component in a real Chromium (vitest browser mode, the SYSTEM browser via
  `scripts/lib/chromium.mjs`, `CECELIA_CHROMIUM` picks it) and **measure the DOM**: where a pinned header
  or a frozen column lands after a scroll. For what Node can't see — layout and interaction — in shared
  components; not page layouts (those churn). Mount with `mountInto` from `src/test/browser/mount.ts`
  (the app's own `installAppPlugins`), wait with `frames()`, never a sleep; expected positions come from
  the scenario's geometry, not from the code under test. The setup file **fails any test that reaches
  the network** (`fetch` / `WebSocket` are replaced) or trips a ResizeObserver loop, and the config
  drops the dev `server` block (the proxy to your live :8080, the 5173 port) — guarded by
  `src/test/browser/vitestBrowserConfig.test.ts`. A rendering bug that reached someone's eyes gets a
  browser test in its fix PR, watched failing against the old code. **Route smoke:** `pixi run
  test-gui-app -- --base <url> --config-dir <dir> [--project testpr]` (`scripts/gui_smoke.mjs`) visits
  every route the app's router lists against a RUNNING, isolated instance and fails on a script error,
  a `console.error` or a ResizeObserver loop — CI runs it in the `server` job. Plan:
  `docs/todo/GUI_TESTING_PLAN.md`.
- **Python (analysis env):** `pixi run test-py` — the Pixi-env Python code Julia drives via `run_py`
  (segmentation, measurement, corrections, the zarr/dask I/O layer): anywhere logic can silently produce
  wrong data on disk. stdlib `unittest`, auto-discovered from `python/cecelia/tests/test_*.py`
  (`python -m unittest discover`) and run as one suite — add a `TestCase` whenever you touch `python/cecelia/**`
  data logic worth pinning; the suite grows with it. **Deliberately no `pytest` dependency** (it isn't in
  the analysis env and shouldn't ship to users just for tests). Must run via `pixi run` so the env's
  `python` + `numpy`/`dask`/`zarr` resolve. First member: `test_zarr_store.py` (the `create_multiscales`
  chunk-aligned store round-trip).

**Both Julia suites run at `-O0`, and the package body lives in its own file — both are compile-time
fixes.** The suite spent the large majority of its wall clock inside the Julia compiler, not running
assertions (measured: ~11s of actual test work in a ~200s run). Two causes, both fixed: an 8k-line
`@testset begin … end` is a single top-level expression that Julia lowers and compiles *in full*
before the first assertion runs (~90s), and optimising code that executes exactly once is waste
(~2/3 of the remainder). Package suite 202s → 69s, API 67s → 42s, same assertions. `-O0` does not
de-optimise what's under test — `Cecelia`'s methods come from the `-O2` pkgimage built at install;
only in-session code (the test file) drops to `-O0`. If a timing-sensitive test ever turns flaky in
CI, that flag is the first suspect.

**Trap — `@testset` reseeds the global RNG, so `gen_uid()` is NOT unique across testsets.** Julia's
`Test` seeds each testset deterministically, which means two testsets that both
`create_project! → add_set! → add_image!` are handed the **same uid sequence** and land in the
**same directory on disk**. It stays invisible until a test asserts on a directory's *contents*
(`img_branch_value_names` did, and read the previous testset's files). If a testset writes files it
will then read back, pass an explicit `uid=` to `add_image!` rather than trusting `gen_uid`.

## Creating a new worktree

**One command:**

```bash
pixi run bootstrap-worktree <name> [<branch>] [<ref>]
```

Creates `../cecelia-<name>` (a leading `cecelia-` in `<name>` is dropped, so it is never doubled) off `origin/main` (override with `<ref>`), on a new branch `<branch>`
(defaults to `<name>`). Does `git worktree add` + `.env` copy + a fresh per-worktree `pixi
install`, then runs `pixi run doctor` in the new tree — which auto-repairs `npm ci`, verifies
`.env`/`CECELIA_DEV_DIR`, and installs any `app`/`api` Manifest packages the Julia depot lacks
(`pluto` is reported, not installed). Run `pixi run doctor` again after checking out a branch that
changes a `Manifest.toml` (a lock refresh): otherwise `pixi run dev` stops with "Package X is
required but does not seem to be installed". Do NOT run just `git worktree add` — each
follow-up breaks in a way that reads as a code bug:

- Missing `.env` → `CECELIA_DEV_DIR` resolves to `~/.cecelia` (the installed-app placeholder), so
  the new worktree opens a *different* projects dir than the primary and looks empty.
- Sharing the primary's `.pixi` → an editable-install collision points `import cecelia.*` at
  another checkout's `python/` (see next section). A fresh `pixi install` per worktree avoids it.
- Skipping `npm ci` in `frontend/` → Vite fails to start on a missing dep, or picks up a stale
  lockfile mismatch that looks like a build error.

Bundling into one task is deliberate — three separate memory bullets ("copy .env", "npm ci",
"pixi install per worktree") produced the split-attention pattern where at least one was omitted
every time.

## Removing worktrees

```bash
pixi run prune-worktrees            # report: every worktree in one bucket, with the reason
pixi run prune-worktrees --remove   # remove the SAFE ones, STALE ones once saved as a patch, prune dead entries
```

**SAFE** worktrees are removed: merged (in `origin/main`, or a merged or closed PR that has the local
head — so squash merges and a local copy behind its PR count, commits made after it don't), clean, nothing running from them
(`/proc`, Linux only) and no Claude Code session working in them, no unfinished parked session, no stash, and created more than
24 h ago. A session counts by its current folder — the last `cwd` in its transcript — because
sessions are launched from the workspace root and `cd` into a worktree. **Dead** entries (folder already
gone) are pruned. **STALE** — changes or commits nobody touched for 14 days, and none of the holds above, no
open PR — is removed too: its uncommitted changes go to `~/.cecelia-effectiveness/expired/<name>-old-<date>.patch`
first (its first lines name the commit to apply it to), checked to restore the same files. Its branch stays unless
it is in `origin/main`, and the recital console names those the night removed the next morning. Files git ignores aren't saved. A stopped night fix is left to the night's own clean-up. To keep a worktree longer, lock it:
`git worktree lock --reason "<why>" <path>`. Everything else is listed for a person to decide: the tool never uses
`git branch -D` or `kill`, and prints the command where one would be needed. Each is
re-checked just before it is removed, and its branch is deleted only if it is still at the commit
judged landed and checked out nowhere else (not `git branch -d`, which checks the primary checkout's own
`main` and so kept every branch merged since its last pull). Design: `docs/todo/WORKTREE_CLEANUP_PLAN.md`.

Branches on GitHub are listed below the worktrees (`--local-only` skips them). **GONE** — in
`origin/main`, or a PR merged or closed at exactly this tip (GitHub keeps every PR's commits) — is
deleted by `--remove`, and only if nobody pushed to it since the survey. **STRAY** — no PR after two
weeks, or commits pushed after its PR — is printed with its `git push origin --delete` for a person.
Open PRs, `main` and `judge-assets` never show.

`--remove` then fast-forwards the main checkout's `main` to `origin/main` (`--keep-main` skips it), so
the nightly tidy keeps it current. Only a plain fast-forward, and only when it is on `main` with no
uncommitted change to a file that `origin/main` changes too, no stash on `main`, no commit of its own and no
Claude Code session working in it; edits to other files stay as they are. Otherwise it prints why it was kept, and the
recital console shows that under its title once a commit has been missing for 36 h. A process running from it doesn't stop it — it keeps the code it
loaded until it restarts. The report without `--remove` says how far behind it is.

The `pre-push` hook (`.githooks/pre-push`, on with `pixi run install-git-hooks`) refuses a push to a
branch whose PR already merged or closed: that push re-creates the branch on GitHub with commits no
PR shows. Branch fresh off `origin/main` and open a new PR instead.

The same hook refuses a push carrying a file that may be lab data or is too big — the repo is public
and a push can't be taken back: vendor microscopy files and model weights anywhere, array stores
(`.zarr/`, `.h5ad`, `.npy`, …) outside `test-data/`, an image where the image convention test wouldn't
allow one (`cecelia/effectiveness/repo_images.py`), anything over 2 MB but the lockfiles. It reads every commit the remote lacks, so a file added
and deleted again on the branch still counts. The file types and folders are in `recital.json` (`push`). A person who has looked at the file lets it through with
`CECELIA_PUSH_ALLOW="<path> <dir>/" git push …`; an agent stops and asks. `scripts/pre_push_check.py`.

Last, it runs three convention tests (doc pointers, `__main__` guards, `docs/architecture/`; about 4 s) and refuses a push
that breaks one: they were over half of the red commits in CI's Python job. They read the working tree, so commit or stash
first if the message names something you haven't committed. Pushing unfinished work on purpose: `CECELIA_PUSH_RED=1 git push …`.

`bootstrap-worktree` ends with `prune-worktrees --summary` — one line, `N removable, M dead, K with old
unsaved work (saved as patches) worktrees — …`, or nothing when none can go; agents relay it.

`pixi run recital-console` is one screen. On top the **work list**: one row per piece of work (a PR, or a session with none
yet) with its worktree, context fill and PR, under *waiting for you*, *stuck*, *running*, *parked*, *open before the reboot*, *nobody on it*, *idle*, *on hold*. Below
it a pane about the selected row: its questions in full, session, branch, open findings (`→` all of them with their text).
`f` swaps that pane for every recent finding, `l` for the runs per mechanism and the activity. `Enter` opens a background
session's conversation in the same terminal (`Ctrl+Z` returns to the list), brings a session the reboot closed back first, and names the window of any other; the
*open* column says which it is, `window`, `bg`, `closed`, or `auto` for the `judge-review --auto` agent (nothing to open), and is blank once a background
session has ended (`Enter` still opens it). `/exit` or `←` in the conversation leads to Claude Code's agent view with the
session still running: `Esc` returns from there (`Ctrl+Z` suspends the console, `fg` brings it back); `g` opens the PR
on GitHub, `n` opens a new, empty session here, in the folder that holds the checkouts (the last one again if nothing was sent
in it yet), `h` holds the row (`until #123` in the reason ends the hold when that PR merges), `d` marks merged or idle work
done. *Nobody on it* are the worktrees
`prune-worktrees` keeps for their unsaved or unmerged work, without a session, a parked record or an open PR (looked for every
5 min); `Enter` there starts a background session that finishes the work, after a `y`. One with a `git worktree lock` stands
under *on hold* with the lock's reason. Merged PRs stay in one folded line, *to look over*, for a day or
until `d`, and with them the sessions that ended without a PR before the list was first opened. A session that opened no PR
counts as merged for that day when every PR its final result names is on `main` and its last reply asks nothing.
`d` on one merged PR, or on its idle session, also stops that background session (`claude stop`, the conversation is
kept), unless it works, asks something, is on hold or has other work open; the pane says so, with the end of its last reply, and only
while that is on screen does `d` stop it. On a row that waits for you or is on hold, or whose session is still open or was closed by a reboot, `d` first says what it will do and
acts on a second `d`; any other key cancels. A window closes by itself once you are done with it (*Sessions close when you are done with them*); any other is yours to close. A session waits for you when its last reply holds a question nobody answered. A night run that died, a parked
session that did not start and an unread request ledger stand under the title. Holds and dones are files in
`~/.cecelia-effectiveness/work/`; the rest is read anew every 30 s. `-- --work` prints the list once; without keys
(`-- --no-follow`, Windows) the console draws the older dashboard. Design: `docs/todo/WORK_LIST_PLAN.md`.

`pixi run agents` lists every live Claude Code session with its worktree, branch, PR + CI and
recital state (→: Claude Code's recap of each session, then its findings with their outcomes — open,
fixed, shipped, dropped — and the agent's reason); in `pixi run recital-console` each
recent finding names the live session that raised it (`● 99`).
Each row starts with the session's badge (a `●` in a colour no other live session has); to see the same badge in each window, and
fill the `ctx` column (how full each session's context is), wrap your statusline:
`"command": "python3 <repo>/scripts/statusline_badge.py <your statusline command>"` in
`~/.claude/settings.json`. Design:
`docs/todo/AGENTS_PANE_PLAN.md`.

A session sits where its last top-level `cd` left it, so a read-only `cd ../other-worktree && git log`
moves it into another session's worktree — the pane then shows it there, with that branch and PR. The
guard `scripts/worktree_cd_guard.py` (PreToolUse on Bash, logic in
`cecelia.effectiveness.worktree_cd_guard`) blocks a top-level `cd` into a checkout another live session
is working in and points at `git -C`; a worktree nobody is in (one you just bootstrapped) and a
subshell `( cd … )` pass. Wire it globally in `~/.claude/settings.json` so sessions launched from any
folder get it: `"hooks": {"PreToolUse": [{"matcher": "Bash", "hooks": [{"type": "command", "command":
"f=<repo>/scripts/worktree_cd_guard.py; [ -f \"$f\" ] && exec /usr/bin/python3 \"$f\" || exit 0"}]}]}`.

## Dev worktree switch (Settings → System)

When several git worktrees exist (the branch-preview workflow), **Settings → System → Worktree** lists
them and lets you relaunch dev from another checkout **without the console**. Dev + supervised only
(`pixi run dev`, which sets `CECELIA_SUPERVISED`). Mechanism: `POST /api/app/switch-worktree` records the
target's `api/` dir in a sentinel file and exits with the restart code; the `api/dev.jl` supervisor
relaunches *from that dir* and the page reconnects when `/api/health` is back — same lifecycle as Restart.

**`pixi run dev` supervises BOTH the backend and the frontend (Vite),** so a switch relaunches **both**
from the target worktree — the served frontend follows the branch too, not just the backend. Because of
that, **don't also run `pixi run frontend`** alongside `pixi run dev` (two Vites would clash on :5173);
`pixi run frontend` stays for running Vite standalone (e.g. previewing yet another worktree on a spare
port). A plain Restart bounces only the backend (the frontend keeps its HMR state); only a *switch*
relaunches Vite. Prod (`app.py`) is backend-only and doesn't offer the switch (control hidden when not
dev/supervised).

### A worktree's Python env can point at ANOTHER checkout

`pixi.toml` installs the helper package as an editable path dep (`cecelia = { path = "python" }`), which
setuptools implements as a **meta-path finder holding one absolute path**. The uv cache key derives from
the relative `./python`, so across worktrees the entry collides and **the first checkout to build it
wins** — a fresh `pixi install` in a new worktree can hand you an env whose `import cecelia` resolves
into a *different* worktree. Nothing errors.

That splits the app in half. Anything launched **by path** (napari bridge, preview worker, `run_py` task
runners) runs *this* checkout's files; anything imported **by name** comes from the other one. They agree
until one side gains a helper the other lacks, and then the error names the symptom, not the cause:
`AttributeError: module 'cecelia.utils.correction_utils' has no attribute 'af_derived_values'` — raised
by a worker whose own file had the caller.

**This is prevented structurally, not by remembering it.** `PYTHONPATH` is searched *before* the editable
finder, so pinning it makes the collision harmless. Three layers, covering the two ways Python gets
started here:

| Layer | Covers | Where |
|---|---|---|
| `[activation.env] PYTHONPATH = "$PIXI_PROJECT_ROOT/python"` | every `pixi run` — `test-py`, `python`, `dev`, a REPL | `pixi.toml` |
| launchers set it explicitly | processes the Julia server spawns, which never go through `pixi run` | `run_py`, `preview.jl`, `napari.jl` |
| a test that fails naming both paths | the tripwire, if both of the above are ever bypassed | `python/cecelia/tests/test_env_wiring.py` |

`$PIXI_PROJECT_ROOT` expands per project, so each worktree points at itself with nothing to configure.
Verified by deliberately repointing a worktree's finder at another checkout: the bare interpreter then
imported the wrong one, and `pixi run` still imported the right one.

Repairing an env is therefore optional now (only a bare interpreter outside `pixi run` is affected):

```bash
pixi run python -m pip install -e python --no-deps --no-build-isolation
```

Note that `rm -rf .pixi && pixi install` alone does **not** fix a mis-wired env — the collision is in
the shared uv cache, not in the env — which is exactly why this needed a structural answer rather than a
documented ritual.

### A worktree's `frontend/node_modules` must be its own — no symlinks

Each worktree runs `npm install` inside `frontend/`. **Do not symlink `frontend/node_modules` to
another worktree's** — a symlink hides `package.json` drift (a dep added on one branch is silently
absent on another until `vite` fails a resolve at startup) and lets an install on the target check
mutate the shared tree. If a worktree comes up with `node_modules` as a symlink, delete it and run
`npm install` here.

## Diagnostics & debug console

**Settings → Diagnostics** (always on) shows server threads, Julia version, memory, the bound
host/port, and the projects dir — read from `GET /api/diagnostics`. Use it to confirm the API is
multithreaded (`threads` > 1; the server also logs `threads=N` at startup) and to see the bind.

**Settings → Developer → "Enable debug console"** exposes a Julia REPL that evaluates in the running
server's `Main` (so `Cecelia`, `projects_dir`, scheduler/napari state are all in scope) — e.g.
`Threads.nthreads()`, inspecting a `label_props`, poking a `CciaImage`. It returns the value plus
captured `stdout`/`stderr`.

Because that is arbitrary code execution, it is gated:

- **Hard gate — a loopback bind.** Eval runs only when the server is bound to `127.0.0.1`/`::1`. A
  `0.0.0.0` (network-reachable) server refuses it regardless of the toggle — the OS won't accept a
  remote connection to a loopback socket, so there's no header to spoof. The default bind is loopback
  (`CECELIA_HOST`), so it works out of the box locally; deliberately exposing the server with
  `CECELIA_HOST=0.0.0.0` disables the console.
- **Runtime toggle.** The Settings switch flips a server flag via `POST /api/repl/config` (no
  restart); it seeds from `CECELIA_REPL=1`. Off by default. It is *not* a security boundary — the
  loopback gate is.

Implementation: `api/src/repl_api.jl`. `redirect_stdout` is process-global, so evals are serialised
under a lock and drained by an async pipe reader.

## Data patches (Settings → Data patches)

One-off data migrations the user can run from the GUI — e.g. rewriting every labelProps h5ad to a new
on-disk convention when the format changes. Unlike a `CciaTask` (image-scoped, scheduler-run), a patch
operates on a whole **project** and is confined to the **currently open one**. It streams over the same
task WS rail (`task:log`/`task:progress`/`task:status`), so it shows live output + progress + a working
Stop, and also appears in the Tasks list — like an HPC-task spin-off. The Tasks list's **Cancel** works
on it (`task:cancel` also calls `cancel_maintenance!`, alongside the batch-movie canceller), but
**Rerun is hidden** for `module: 'maintenance'` entries — rerun goes through the scheduler and a patch
has no scheduler fun_name, so relaunch it from Settings → Data patches instead.

**Adding a patch:** add a `MaintenancePatch` entry to `MAINTENANCE_PATCHES` in `app/src/maintenance.jl`
(stable `id`, title, description, and the `_run.py` module path under `python/cecelia/`), and write that
Python runner in the `run_py` style (reads `{root, apply}` from the params JSON — `root` is the project
dir; `apply=false` is a dry run; emit `[PROGRESS] n/total` + log lines). The Settings section lists
patches from `GET /api/maintenance/patches` and launches one via the `maintenance:run` WS message
(cancel via `maintenance:cancel`). Registry + runner: `app/src/maintenance.jl`
(`run_maintenance_patch`/`cancel_maintenance!`); WS handler: `api/src/sockets.jl`
(`handle_maintenance_run`). Example patch: `store-debris` (the leftover-store sweep).

**A patch may reach outside the project — deliberately, and only via what the project records.** The
scope is "one project" in the sense that `root` bounds what it may *consult*, not that every byte it
writes lives under `root`: `ims-softlink` repairs the `.ims` **source files** the project's images name
in `meta.ori_path`, because the defect is in the acquisition file and no amount of rewriting the
project fixes it. A patch that writes to the user's raw data owes more than the usual care — dry-run
must be the default, every file it declines must say why (`ims_relink.inspect` returns a `state` per
file rather than a boolean), and it must verify the result by reading back through the path it just
changed. Do not widen this to "patches can touch anything": `root` is still the only input.

---

## Core-functionality test rule

> Moved here from `CLAUDE.md` (2026-08-20).

**Rule: any change to core package functionality ships with a test in the same change.**
Core = the data model and its persistence, the versioned-variable convention, task dispatch,
and param validation. Specifically:
- **ccid.json round-trip** — every persisted field must survive `save!` → `init_object`. When
  you add a field to `CciaImage`/`CciaSet`/`CciaProject`, assert it round-trips. (`save!`
  silently dropping `status`/`attr`/`imChannelNames` went unnoticed precisely because no test
  covered this.)
- **Versioned fields** — anything stored versioned in `ccid.json` (`filepath`, `imChannelNames`,
  …) must be read/written through the `versioned_*` helpers and land at the agreed location.
  Assert the on-disk shape (`{value_name => …, "_active" => …}`), not just the in-memory value —
  a convention test like this catches a field quietly using the wrong storage location.
- **Task dispatch** — a new `fun_name` resolves to its struct via `_task_from_fun_name`.
- **Param validation** — at least one bad-param case per task asserting `ParamValidationError`.


## Test data fixtures

Tests must **not** depend on the dev projects dir (`projects_dir()`) — it can be deleted, and the
test would then silently skip. When a test needs real data, copy a **small** fixture into the
**committed** fixtures dir in this repo:

```
<repo>/test-data/projects/<proj>/1/<img>/labelProps/<name>.h5ad   # mirror the real layout
```

Resolve it in `runtests.jl` with the generic helpers — `fixture_path("proj","1","img","labelProps","x.h5ad")`
and `have_fixture(path)` (override the root with the `CECELIA_TEST_DATA` env var). Gate the testset
on `have_fixture(...)` and `@test_skip` otherwise; `have_fixture` emits a single strong `@warn` per
missing path. Unrelated tests must still pass. Example: the LabelProps/`pop_df` testsets.

**Two images? Make them differ too.** `distinct_image!(dir; value_name = "B")` copies KDIeEx — KDIeEm's
cells minus a known third, `area` and track speed doubled — into a second image dir or beside B as
another segmentation, so "which image / which segmentation" and "pooled twice" mistakes change counts
and medians. Derive expectations from B with `distinct_keeps_cell` / `distinct_keeps_track`.

**Two segmentations? Make them differ.** A test of "which segmentation did this read" needs a second
table that disagrees with the first, or a mix-up returns the same numbers. Don't copy `B` as `T` —
call `distinct_segmentation!(labelProps_dir)` (`app/test/distinct_segmentations.jl`, loaded by both
the package and API suites): it derives `T` from KDIeEm's `B` through the sanctioned writer and
relabels its clusters (`clustered = false` drops the run instead).

**Keep fixtures small** — e.g. a `labelProps/*.h5ad` (hundreds of KB), not GB-scale raw images or
OME-ZARR pyramids. Document any fixture you add in `test-data/README.md`.

> **The cap is enforced, not advisory.** `.h5ad` is binary, so git stores a whole new copy per update
> and history can't be pruned without a rewrite — and a committed fixtures dir invites someone to drop a
> GB-scale store in. The `fixtures stay small` testset fails if any single file exceeds **1 MB** or the
> tree exceeds **8 MB** (today: largest 332 KB, tree 432 KB). Needing more room is a design conversation,
> not a number to raise.


### Ask for properties, not a path

A path says nothing about what the data can prove. The one real cell table, `KDIeEm`, is a two-photon
movie with **no pixel size**: µm are pixels there, so a test that checks "in µm" or a distance threshold
on it passes whatever the code does. That happened in #2318 (a structure readout for multiplex slides,
tested on that movie) and in the viewer overlay test (`if sizes[3] != 1.0` — never true).

- **`test-data/fixtures.toml`** says what each fixture can prove (`cells`, `movie`/`still`, `3d`/`2d`,
  `calibrated`, `marker-names`, `tracked`, `regions`, `image-store`, …) and its technology. The
  `fixture registry` testsets re-derive every checked property from the files and fail on a claim the
  data doesn't back.
- **A test whose assertions depend on a property asks for it:** `fixture_for(:cells, :calibrated)`
  (Julia, `app/test/fixture_registry.jl`, both suites) / `fixture_for("cells", "calibrated")` (Python,
  `cecelia.tests.fixture_registry`). It returns a fixture that has every property, or nothing — never
  the nearest one. Plumbing that no data property can break (a reader round-trip, a payload shape) may
  keep `fixture_path`, marked `MAINT-EXEMPT: <reason>` on new lines; the maintainability lint flags a new
  path reach otherwise.
- **A derived fixture costs no bytes:** `KDIeEm-cal` is KDIeEm with a pixel size (0.5 × 0.5 × 2 µm,
  30 s) written into a fresh temp copy's `ccid.json`, so every µm claim has real cells to run on. A test
  that builds its own image calibrates it the same way (`img.meta["PhysicalSizeX"] = "0.5"`, z ≠ x).
- **No fixture has it → file a request, don't work around it.** Add an entry to
  `test-data/NEEDS.toml` (properties, why, the waiting tests, a size budget), pass `need = "<id>"`, and
  let the test skip with its warning. If a synthesised fixture with a known answer would do
  (`synthetic = true` — distances, band edges, a unit conversion), build it yourself like `CONTMESH`;
  only real-data behaviour waits for the maintainer — `pixi run judge-fixtures -- --cut` matches the request against
  their projects and stages a cut under the cap outside the repo (`pixi run judge-review` asks about it),
  and `pixi run fixture-accept -- <id>` takes it into `test-data/projects/FX<uid>` once they have looked
  at it. A PR reservation that says "not run on <X> data"
  names the request id. The registry testset fails once a registered fixture meets an open request, so
  the list can't go stale.
- **Guards that skip on the fixture are the same bug.** `if <property> … end` around the assertion that
  matters makes it vacuous on a fixture without the property: ask for the property instead.
- **A task spec can declare its own tests** — a `tests` block naming fixture properties, params and
  assertions on the outputs, run by `app/test/suite/task_spec_tests.jl` through the same `fixture_for`
  (a `need` makes it skip by request id). Schema: [`MODULES.md`](MODULES.md) → *Declared tests*.

---


---

## Windows compatibility

All code must run on Linux, macOS, and Windows. Each of these has already caused a real bug —
use the named helper, don't re-derive the platform branch inline:

- **Python interpreter** — use `python_bin_path()` in `config.jl`; never hardcode an interpreter name
  or venv layout (`bin/python3` vs `Scripts\python.exe`). It resolves to an **absolute** path and tries
  the platform's spellings (Windows conda envs ship `python.exe` and often no `python3` at all). A bare
  name is not good enough for any string that leaves the `pixi run` environment — the observer
  registers this value into the user's own Claude Code config, launched from a plain shell.
- **bioformats2raw binary name** — use `bioformats2raw_bin()` in `config.jl`, don't hardcode
  `.bat` vs no-extension.
- **Leading `~` in a path** — use `expand_user()` in `config.jl`, never `Base.expanduser`, which is
  documented Unix-only and is a **silent no-op on Windows** (a `~` then survives into
  `joinpath`/`open`, e.g. `~/.cecelia\observer-mcp.json`).
- **Writing into the config dir** — use `ensure_config_dir()`, not bare `config_dir()`: the latter is
  a pure path computation and the directory doesn't exist until something creates it.
- **Finding/spawning a CLI on PATH** — use `agent_bin_path()` + `_agent_spawn_cmd()` in
  `ai/agent_runner.jl`. `Sys.which` only tries the bare name plus `.exe`/`.com` on Windows, so it
  never finds an npm-installed `claude.cmd`; and a `.cmd`/`.bat` can't be spawned directly at all —
  `CreateProcess` refuses batch files, they need `cmd /c`. And PATH alone is not enough on any OS:
  a GUI-launched app inherits the desktop session's PATH, which misses a CLI installed after login
  (Ubuntu's `~/.profile` adds `~/.local/bin` only if it existed at login; nvm edits only `~/.bashrc`).
  `agent_bin_path` therefore also searches the installers' own dirs (`_agent_bin_fallback_dirs`), and
  `_agent_spawn_cmd` puts a CLI found there first on the child's PATH (an npm `claude` needs the
  `node` beside it).
- **Process killing** — use `_kill_tree(pid)` in `app/src/jobs.jl` (`grace_sec = n` to SIGTERM first and
  force-kill after `n` s), or `_kill_proc_tree(proc)` when you
  hold a `Base.Process`; never write `kill`/`pgrep`/`taskkill` inline. `Base.Process` has no `.pid`
  field, and the pid must come from **`Libc.getpid(proc)`** — a raw
  `ccall(:uv_process_get_pid, …, proc.handle)` dereferences NULL for a process that has already exited
  (Julia nulls `handle` on reap), which is an **uncatchable SIGSEGV that kills the server**; `Libc.getpid`
  does the same read with the iolock held and throws instead. Never `taskkill /IM julia.exe` — it kills every Julia
  process on the machine, which is why `stop`/`stop-backend`/`stop-napari` kill by **listening
  port** instead of process name. Two homes, by caller: **in-process** → `_kill_listeners_on_port`
  (same file); **outside the package** (`api/dev.jl`, every `pixi run stop*` task) → `free_port` in
  `api/portkill.jl`, which is Base-only so it still works with no env. Both escalate to SIGKILL —
  a SIGTERM does NOT stop a Julia process whose worker threads are mid-compile (it prints every
  thread's backtrace and keeps running). Never write a third one. See `docs/DEV.md` → *Stopping the app*.
- **`proc.exitcode == 0` doesn't mean success on cancel** — libuv sets it to 0 for signal-killed
  processes too. Always check `proc.termsignal == 0` as well (see *Task system* below).
- **Size on disk** — use `_path_bytes(path)` in `app/src/utils.jl` (a store or a plain file), not a
  hardcoded `du`/`walkdir`. It walks directories with `_dir_bytes`, the one platform-safe walker.
- **Path separators** — always `joinpath()`, never string-concatenate paths.
- **`[PROGRESS]` line endings** — `eachline()` already strips `\r\n` on Windows, no special-casing
  needed.
- **Python text I/O — always pass `encoding="utf-8"`.** Python's default is the *locale* encoding:
  UTF-8 here, **cp1252 on Windows**. Everything we read and write is UTF-8 (params JSON from Julia,
  OME-XML carrying `µm`, our own sources), so a bare `open(p)` / `Path.read_text()` is a Windows-only
  crash that passes every local run — it broke CI reading a source file containing `∝` (UTF-8 `0x9D`
  is undefined in cp1252). For durable output use `write_json_atomic`/`write_atomic`
  (`python/cecelia/utils/atomic_io.py`), which default to UTF-8. The `TextIoDeclaresEncodingTest`
  detector in `python/cecelia/tests/test_atomic_io.py` fails on a new bare text open.

Launcher logic for all of the above lives in `pixi.toml` tasks (`dev`/`prod`/`frontend`/`napari`/
`stop`), not shell scripts — add a `[target.<platform>.tasks]` override for OS-specific commands
rather than a separate script. **Exception, when the same task needs all three OS branches:** a
per-OS override means maintaining N copies of one behaviour by hand, and they drift. The `stop*`
tasks carried 18 such one-liners and every escalation fix had to land three times; they now call one
Base-only Julia file (`api/portkill.jl`) that does the platform branch *in code*, where it can be
tested. Prefer that over a fourth copy — but keep the shared file dependency-free, so an emergency
`pixi run stop` never depends on the env being intact.

---


## Development environment & `pixi run dev`

> Moved here from `CLAUDE.md` (2026-08-20).


**Git workflow:** branch + PR for everything; **never commit or push to `main`** (releases are
tagged off `main` after merge). Full conventions — branch naming, commit style, how PRs are
opened, release tagging — are under *Branches* and *Commits* below. **Agents: ask before every commit
and before opening/pushing a PR — explicitly, each time; don't commit or push proactively** (a
"go ahead" to do the work is not approval to commit it).

**Agents: state your reservations BEFORE every commit.** When asked to commit/push (or asked for the
PR url — that request itself calls the commit), first volunteer honest reservations about the change —
what's unverified (e.g. never run in a browser, an untested regression surface), plus real
limitations (perf, edge cases, silent no-ops) — as a short prioritized list. Don't reassure or wait
to be asked "any reservations?". Surface the risk at the decision point, then commit on the go-ahead.
See *Commits* below.

**Dev dir config — single source of truth:** `cecelia-feijoa/.env`
```
CECELIA_DEV_DIR=~/cecelia-feijoa/dev
```
This file is git-ignored (machine-specific). `init_cecelia!` reads it automatically — no env var export needed. The `CECELIA_DEV_DIR` env var still overrides it if set.

**Where `custom.toml` lives — dev vs prod (one resolver).** `config_dir()` in `app/src/config.jl`
resolves the config dir in order: explicit arg → `CECELIA_DEV_DIR` env → `CECELIA_DEV_DIR` in `.env`
→ **`~/.cecelia`** (the installed-app default). The presence of `.env`/`CECELIA_DEV_DIR` *is* the dev
signal; an installed app has neither and falls through to `~/.cecelia/custom.toml`, so a dev run never
touches a real user's config and the path never depends on install scope. Both the reader
(`init_cecelia!`) and the writer (`set_projects_dir!`, used by the first-launch setup wizard) call
this one resolver — don't re-derive the path. See `docs/todo/ONBOARDING_PLAN.md`.

```bash
pixi run dev        # supervises BOTH the Revise backend (:8080) AND the frontend/Vite — ONE command
```
`api/dev.jl` starts and supervises the frontend too (relaunches on Settings→System Restart / worktree
switch), so do NOT run `pixi run frontend` alongside `dev`. The standalone `pixi run frontend` (Vite,
`npm run dev`) is only for previewing a frontend-only branch on a spare port against an already-running
backend. `pixi run prod` runs the server without Revise (production). `pixi run stop` stops all by port.
Revise reloads function bodies on save. Struct/macro changes still need a restart.

**Another user already running Cecelia on this machine?** Nothing to do. `pixi run dev` takes the next
**port slot** (8090/5183/…, then 8100/5193/…), logs `[dev] using port slot N`, and prints the frontend
URL. The slot is sticky per config dir, so `pixi run stop`, `pixi run console` and the standalone
`pixi run runner` / `preview` / `notebooks` find it. Details:
`docs/ARCHITECTURE.md` → *Ports*.

**"Not signed in" in the header?** Every Cecelia port only answers the user who launched it (the API
token). `pixi run dev` prints `[dev] sign in once → http://localhost:…/api/auth?token=…`. Open it once
per browser; the cookie lasts a year. Scripts and tools send `Authorization: Bearer $(cat
<config_dir>/api-token)`. Details: `docs/ARCHITECTURE.md` → *API token*.

**Testing HTTP/2 locally** — dev and installed apps both default to plain HTTP/1.1; HTTPS + HTTP/2
is an opt-in (slower for bricks, `docs/SHIPPING.md`). Vite's proxy is HTTP/1.1-only both ways, so
ALPN downgrades under `pixi run dev` and TLS earns nothing there. Under `pixi run dev` the supervisor decides the scheme once
(`CECELIA_TLS`, default off) and the backend, Vite's proxy and its Quit all follow it, so the Settings
TLS toggle can't leave Vite proxying HTTP to an HTTPS backend; `CECELIA_TLS=1 pixi run dev` runs the
dev stack over TLS. Set `CECELIA_TLS=1` against `pixi run prod` from a dev
tree to exercise the HTTPS codepath — that generates a self-signed cert at
`$CECELIA_DEV_DIR/tls/{cert,key}.pem` via the system `openssl` (rotate by deleting both files).
Verify h2 is actually on the wire:

```bash
pixi run build
CECELIA_TLS=1 pixi run prod &
curl -sI -k --http2 https://127.0.0.1:8080/api/version -o /dev/null -w 'proto=%{http_version}\n'
# → proto=2
```

The `-k` skips validation of the self-signed cert (same click-through the browser does).
Settings → Diagnostics shows the effective protocol as `h2` or `h1.1`. Full
resolution order (env → `[tls].enabled` in `custom.toml` → off) and the fallback logic —
openssl missing on PATH falls back to HTTP/1.1 with a warning rather than refusing to start —
live in `docs/SHIPPING.md` → *Runtime flow* and `app/src/config/tls.jl`.

---

