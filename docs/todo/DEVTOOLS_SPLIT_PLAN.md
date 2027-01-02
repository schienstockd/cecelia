# Keep the dev tooling out of the app, and usable without it

**Status:** P1 merged (#3632, 2027-01-02). P2 approved by the maintainer the same day; P2a
is built, P2b and P2c are not.

## Goal

The recital, judge, console and night tooling lives in `python/cecelia/effectiveness/`, inside the package the app
ships. The release leaves that folder out. The app must run without it (P1), and the
maintainer should be able to start a new project with the same recital, docs and guardrails from the first day (P2).

## The bug

Before P1, two files of the app's MCP servers imported from the folder the release excludes (`.github/workflows/release.yml`,
`--exclude=python/cecelia/effectiveness`):

- `mcp/cecelia_mcp/scratch.py` took `interrupt`, `kill_tree` and `popen_tree` from `proc_tree` (#2786).
  `autonomous_server.py` imports `scratch`.
- `mcp/cecelia_mcp/issue_report.py` took `show_tags` from `public_text` (#3419). `server.py` imports `issue_report`.

Both servers were imported from a copy of `python/` and `mcp/` without the excluded folders:

| | `cecelia_mcp.server` | `cecelia_mcp.autonomous_server` |
|---|---|---|
| v0.2.15 (published) | starts | `No module named 'cecelia.effectiveness'` |
| `main` at 451e8a966 | `No module named 'cecelia.effectiveness'` | `No module named 'cecelia.effectiveness'` |

The published v0.2.15 `cecelia.tar.gz` has no file under `python/cecelia/effectiveness`.

**Why nothing caught it.** `scripts/bundle_required_paths.txt` lists files that must be present, and
`mcp/cecelia_mcp/server.py` is; nothing imported it from the bundle. `pixi run bundle-check` is run by hand, and its
`--launch` boots the API server only. A first try at reproducing it passed too: the environment's editable install
of `cecelia` supplied the missing folder from another checkout. A check has to rule that out.

These two were the only imports of `cecelia.effectiveness` in shipped app code (`mcp/`, `app/`, `api/`, `preview/`,
`pluto/`, `app.py`, the rest of `python/`). The other way round, `effectiveness/` and `scripts/judge/` use little
of the app: `atomic_io`, `loopback`, and, in `scripts/judge/fixture_requests.py` only, `vn_versioning` and
`label_props_utils`. `scripts/agent_eval/` uses more of it (label tables, zarr, tracking), because it scores the app.

## Decisions

1. **The app never imports the dev tooling; the tooling may import the app's helpers.** A helper both need lives in
   `cecelia.utils`, as `atomic_io` already does.
2. **Move the helpers, don't ship the folder.** Dropping the release's exclude would fix the bug in one line, but would
   put about 13,500 lines of our process code in every install to get four functions.
3. **Same repository for now** (Decision 10 says until when). A second one would need two PRs and a version bump for most changes, and has no second user.
   In the 30 days to 2027-01-02, 106 of 634 commits on `main` touched the tooling.
4. **No compatibility module at an old path.** Every importer is in this repository, so each is updated in the move.
5. **P2 waited for the maintainer's go**, given 2027-01-02. P2b also needs a quiet moment: it renames files that parallel
   sessions edit daily.

## P1: the app runs without the folder

Merged in #3632:

- `proc_tree`, and `show_tags` with `CODE_SPAN` (`github_text`), are in `cecelia.utils`.
- `scripts/bundle_import_check.py` imports both MCP servers from a bundle alone, and holds the one Python reader of the tar list.
  `pixi run bundle-check` runs it on the real bundle, `mcp/tests/test_bundle_imports.py` on a copy of what ships, in CI.
- The same test fails on a shipped Python file that imports an excluded module, inside a function too. `scripts/` is not read.
- `chat.py` and `cellMeasureRules.json` were missing from the release list and are in it.

## P2: the recital runs in a repository that isn't Cecelia

Approved 2027-01-02 (Decision 5), built step by step.

**Why.** The maintainer wants the same way of working from the first day of a new project, instead of building it up again
along the way. Moving the folder (the first version of this phase) is not enough for that: the code has to stop assuming
this repository.

### What ties it here (read on `main` at 451e8a966)

| Part | State |
|---|---|
| Log, git helpers, findings parser, Claude CLI calls, `shell_text`, `proc_tree` | General, apart from names: the log folder `~/.cecelia-effectiveness`, `CECELIA_*` variables |
| `recital.py` | General logic. Fixed in code: the four prompt paths, the plan folder, the `frontend/node_modules` link, the `python/` path, and the list of checks, which it imports by name |
| Commit hook, PR guards | General logic. Messages and the checkout test name Cecelia's commands and files |
| Push hook (`scripts/pre_push_check.py`) | General logic. Fixed in code: microscopy file endings, `test-data/`; imports `repo_images` and `licence_check` |
| Fanout and plan prompts | Mostly general questions |
| Convention and result prompts | General method around Cecelia's own rules and file list |
| `inventory_coverage`, `licence_check` | General method, Cecelia's paths in a table |
| `maintainability_lint` | A general linter holding mostly Cecelia's rules |
| `changelog_check`, `methods_audit_check`, `test_value` | Cecelia's: its task specs, its audits, its three test suites |
| Console and agents pane, park | General in aim; not in this phase (Decision 8) |
| Judge, night, request ledger | Cecelia's process; stay |

### Decisions

6. **One engine, one settings file per project.** `recital.json` at the repository root names the reviewers that run and
   their prompt files, the plan folder, the result paths, what a push refuses, the log folder, the command shown in
   messages, and the project's own checks. The result paths move there from the `result-paths` block in `RESULT_REVIEW.md`, and
   `repo_result_paths` reads the new place for all its callers, so there is one list.
   JSON, because the hooks run on the system `python3`, and reading TOML needs 3.11: on an older one every commit would be refused.
   For a push the settings hold the raw and array file types, the folder where arrays are allowed, the lockfiles without a size
   limit, and the tests to run. Images stay with `repo_images`, which CI reads as well: the push hook asks it through
   `push.file_check`, one more `module:function`, which gets a path and says why it is refused. The engine holds no path of any project. A missing reviewer is off and the recital says so in its
   tail line, so a typo can't switch one off unseen; an unknown key is an error. In another
   project's checkout a missing file stops the recital: it never falls back to Cecelia's prompts and log.
7. **Project checks are plug-ins.** The settings name them as `module:function`, and declare beside it the slug prefix, the markers that need an
   answer before the commit, and whether it runs beside the reviewers: there, not in the check's module, so that the log and the
   hook know a check without importing it. The engine hands it the diff, the settings, the commit,
   the branch and the run's own options (`--on-base-timeout`), and logs and blocks by what it declared. The closed lists of event types and slug prefixes in `log.py`, and the
   hook's own map from prefix to event, take the declared ones too.
   `test_value` is the test of this: it needs all of it. Cecelia's checks stay in Cecelia. A new project starts with none.
8. **First the recital, the hook and the log.** The console and park follow when the second project asks for them; the judge
   and the night scheduler don't move.
9. **Each project has its own log.** One shared file would mix two projects' counts. Cecelia's log keeps its place and
   format, so its history and charts are unchanged.
10. **Decouple here, split out later.** The engine moves to its own repository when the second project starts, not before:
    until then there is one user and a second repository only adds a version to keep in step. This revises Decision 3.
11. **The starter holds the process, not Cecelia's rules.** Rules here came from bugs that happened. Copied into another
    project they are noise, and a reviewer with irrelevant rules gives false findings. What carries over is the list of
    areas that needed rules (*The areas* below): the starter asks the questions, the project gives the answers.
12. **An area is answered, or open with a trigger; never filled in to look complete.** An open area names the event that
    makes it due. An invented rule is worse than an open question, because the reviewers enforce it.

### The areas

`GUARDRAILS.md` in the starter, one row per area. An answer goes where a reviewer or a check reads it, so that it is used.

| Area | The question | Due | The answer goes in | In Cecelia |
|---|---|---|---|---|
| Scope | What is this for, and what is it not? | day one | `CLAUDE.md` | object model, not immunology |
| Wrong results | Which output would mislead someone without an error, and which files make it? Which numbers carry a unit? | day one | result paths in `recital.json` | measures, tracking, statistics |
| Boundaries | What are the parts, and which may call which? | day one | `CLAUDE.md`, then an import test | Julia app, Python tasks, frontend |
| Private data | What must never reach a commit, a log or a public page? | day one | the push hook | lab images, project ids, home paths |
| Undo | What can't be undone, and who may start it? | day one | `CLAUDE.md` | user projects, the maintainer's running servers |
| Checking | How do we know that a result is right, apart from tests passing? | first result | testing section | known-answer fixtures, a look at real images |
| One way in | What is read, written or decided in more than one place, settings included? | second place that does it | convention prompt, inventory | images only through `zarr_utils` |
| Stored formats | What will old files need when the format changes? | first saved file | `CLAUDE.md` | versioned fields, zarr v2 and v3 |
| Copies that go stale | What is stored twice (a cache, a summary), and what refreshes the copy? | first cache or derived file | convention prompt | browser cache of image tiles, Blackboard entries |
| Speed and size | How big does real data get, and what must stay responsive? | first data of real size | `CLAUDE.md`, a test at that size | whole-slide images, GPU memory |
| Platforms | Where must it run, and what is tested there? | first user on another system | CI | Windows paths, macOS runners |
| Interface | Which elements and words are reused? | second screen | inventory | shared tables, buttons, short texts |
| Release | What does an installed copy contain, and who starts it once? | first release | a test on the bundle | the MCP servers in v0.2.15 |

**How it is used**

- *Setup.* `recital init` copies the table. A setup prompt has Claude go through the day-one rows with the maintainer, one at
  a time and in the project's terms, and write each answer to its place. Claude proposes only what the code or the
  maintainer's words support; otherwise the row stays open.
- *While building.* The plan reviewer reads the open rows for a plan, the convention reviewer for a code change, and each says
  when an area is now due. Both, because a first saved file often comes in a small commit without a plan. Only then: a list of
  open rows on every commit would be skipped over. The note has its own marker, `area due`, and needs an answer before the commit:
  the row is filled in, or the reason why not yet. *Platforms*, *Speed and size* and *Release* can come due without a diff that
  shows it. Whoever notices says so; at the latest the push hook names those still open when a version tag is pushed.
- *From a bug.* A real bug is sorted into an area first. The rule names the bug and the place that enforces it, a test or
  check where one can, a prompt line otherwise. A bug that fits no area adds a row.

### Steps

- **P2a, settings.** Read the paths and names above from `recital.json`; Cecelia's file reproduces today's behaviour. In two PRs:
  first the recital, the log's place and the commit hook's messages (built: `effectiveness/settings.py`), then the project's checks
  as plug-ins, the push hook, which needs them for images, and the PR guards (`pr_leftovers`, `pr_length`, the checkout marker)
  (built: `checks`, `push` and `pull_requests` in `recital.json`).
  *Done when* these are the same before and after, compared as text:
  - prompts, checks run, log rows and the printed recital for a fixed set of past diffs, one with a changed test and one on a
    result path. The stub replaces the `claude` program, not the function that calls it: a stubbed function also switches off the
    test value check, the staged copy and the repeat rounds;
  - what the commit hook and the push hook accept and refuse, with their messages, for a fixed set of messages and files.

  The first PR: identical on 2027-01-02, 24 files of prompts, log rows, recitals and refusals. Four diffs, two rounds each: dd98bb97b
  (a plan), 3c769485f (tooling with changed Python tests), 5fcbd50e0 (a result path), 464703243 (the viewer); nine commit messages,
  seven commands for the guard, fifteen pushed files. The script that replaces `claude` and `gh` on `PATH` is not in the repository.
  The second PR: the same diffs, and three more PR descriptions and a merged branch. Identical on 2027-01-02 but for two orders: the findings that need a
  tag, as one message lists them, and the test value check's rows in the log (its run now comes before its findings, as a reviewer's does). `test_recital_settings.py` runs a made-up project with a check of its own, up to the commit hook.
- **P2b, a folder of its own.** The move described below, engine and Cecelia's tooling apart:
  `devtools/recital/` (the engine and its hooks) and `devtools/effectiveness/` (the rest). The engine may import three app modules by
  name, `cecelia.utils.atomic_io`, `proc_tree` and `github_text`. They load with the standard library alone, and move along when
  the engine gets its own repository; a copy now would be a second version to keep in step.
  A test reads the engine, the recital command and the hook files, and fails on any other import from `effectiveness` or
  `cecelia`. Known today, each to be cut first:
  - the command takes `quiet_closing` from `public_text`, which also holds the project uid lookup (`loopback`);
  - `pr_length` takes `CLOSES` and `ISSUE_REF` from there too;
  - the commit hook takes `MARKER_HEADER_LINES` from `maintainability_lint`, and its names from the package root, which loads
    `rollup` (any import from the package does, so the push hook's as well);
  - the commit hook loads `claude_attribution`, which captures the request ledger (`request_block`);
  - `agent_sandbox` takes the scenario vault's path from `state`, and lists Cecelia's config folders.

  The same test imports the engine's hooks, and calls `push.file_check`, with `tomllib` missing, so they keep working on a system `python3` before 3.11. Today
  the commit hook and the push hook reach it through the package root and `public_text`, and so does `repo_images`, which the push hook loads only when it
  checks a file: the root has to stop loading `rollup`.

  `check_reuse_on_write` (`maintainability_lint`) is Cecelia's hook and stays out of the engine.
- **P2c, starter and proof.** `devtools/recital/starter/` holds the settings file, the four prompts without Cecelia's rules,
  a short `CLAUDE.md` (branches and PRs, recital before commit, plans before big builds, where a note goes, how a bug becomes
  a rule), an empty inventory, `GUARDRAILS.md` with its setup prompt, and the hook files. `recital init <folder>` copies it and never overwrites a file.
  *How a hook finds the engine:* the checkout's own `devtools/` if it has one, otherwise the path in the clone's local Git setting
  `recital.engine`, which `recital init` writes beside `core.hooksPath`. A path on one machine is never committed. Without either,
  the hook refuses the commit and prints the one command that sets it.

  The hooks read the settings of the repository committed to or pushed from, and refuse without them (`load(strict=True)`), as the recital does.

  *A fresh clone* has neither setting, so Git runs no hook and a commit passes unreviewed. The starter therefore commits a small
  Claude hook that needs only the standard library: before a commit or push it checks both settings, and refuses with that
  command when one is missing. A commit typed outside Claude stays unguarded until `recital init` has run in that clone; the
  starter's `CLAUDE.md` and README say so.

  *The first commit:* a repository without one has no commit to key a review on, so the hook lets that commit through. In a new
  repository `recital init` makes it, from the starter's files alone; everything after it is reviewed.

  *Proof*, in a new Git repository outside this one, without pixi, the engine read from this checkout:
  1. a change that fixes one of two copies of the same bug: the fanout reviewer names the other copy;
  2. the commit is refused until that finding has an answer, and accepted with one;
  3. a harmless change: no finding needs an answer;
  4. nothing is written to Cecelia's log, also when the project's `recital.json` is missing, and in a fresh clone of the repository Claude's commit is refused until `recital init`
     has run;
  5. a plan that adds a first saved file while *Stored formats* is open, and a code change that does it without a plan: both are
     told the area is due. A plan and a change that reach no open area: neither hears about them;
  6. a push with a raw data file in one of its commits is refused, naming the file, by the types in the new project's own `push`; a
     harmless push goes through.

  Left for this step: the push refusal says "lab data" and "this repo is public" in every project.

  Cases 2, 4 and 6 run in CI with the reviewer stubbed. Cases 1, 3 and 5 call Claude, so they are run by hand, three times each,
  and the counts are recorded here.

**Stop if** P2a needs more than the settings file and plug-ins to keep Cecelia's behaviour the same, for example conditions
on the project's name inside the engine. Then the parts are not separable this way, and a new project is better served by
copying the prompts and the hook.

**The areas against history** (2027-01-02). Two random samples of 40 from the roughly 1,000 commits on `main` that say "fix" in their
subject (seeds 20270102 and 20270103, the second without merges or repeats), sorted by one reader, Claude, from their descriptions.
Limit set before the first: at most 8 that fit no area. Four in each sample were no bug.

| | First table | Table above |
|---|---|---|
| Bugs sorted | 36 | 36 |
| Fit no area | **11** | **7** |
| One way in / Interface / Wrong results | 6 / 6 / 6 | 9 / 8 / 3 |
| Stored formats / Platforms / Checking | 2 / 4 / 1 | 4 / 0 / 0 |
| Copies that go stale / Speed and size | (not rows yet) | 1 / 2 |
| Undo / Release | 0 / 0 | 1 / 1 |

The first sample had three stale copies and two speed or memory bugs without a row, so both became rows; *Settings* had none and
went into *One way in*. The second sample passes, by one. What still fits nowhere is mostly the tooling's own bugs and plain
coding errors. *Scope*, *Boundaries* and *Private data* had none in either sample: they are there to prevent a wrong start, and
nothing here shows that they do.

### The move (P2b)

1. `python/cecelia/effectiveness/` → `devtools/recital/` and `devtools/effectiveness/`, imported as `recital` and
   `effectiveness`; `devtools/` joins
   `PYTHONPATH` in `pixi.toml`, set per platform: the separator is `;` on Windows and `:` elsewhere, and one shared
   value would lose the `python/` pin on one of them. Its tests move from `python/cecelia/tests/` with it, and
   `pixi run test-py` and CI run both folders.
2. The engine's commands and hooks move to `devtools/recital/` with it, each leaving a thin caller at its old path: `scripts/recital.py`,
   `scripts/pre_push_check.py`, `.claude/hooks/check_commit_recital.py`, `pr_length.py` and `pr_leftovers.py`.
   `scripts/judge/`, `scripts/agent_eval/` and the other single dev scripts stay where they are: moving them too would touch
   the timers' and hooks' paths for no gain to an install.
3. What a search for the import misses:
   - places that count folders up from the file (`parents[3]` in `agent_sandbox`, `methods_audit_check`, `night`,
     `palette`);
   - path rules written as text: `areas.py`, `maintainability_lint.py`, `test_value.py`, `agent_found.py`, `auto_fix.py`,
     `verify.py`, `scripts/architecture/python_extract.py`;
   - everything that sets its own import path, much of it run by the system `python3` outside pixi: the Claude hooks,
     `scripts/worktree_cd_guard.py`, `scripts/statusline_badge.py`, and `scripts/pre_push_check.py`, without which every
     push fails. Start from a search for `PYTHONPATH` and `sys.path`;
   - code that builds a copy of the repository: the test value check (`test_value.python_on_base`) pins `PYTHONPATH` to
     the copy's `python/`, and takes only `_BASE_TREES` from the base (`python`, `app`, `scripts`, `.claude`, `recital.json`). `devtools/` has to be in both, or
     moved tests read as failing on base, or run against the changed code. The result reviewer's environment
     takes its folders from `python_path` in `recital.json`, and the `run_code` sentence beside it names `python/`;
   - checks that cover the tooling only because it sits under `python/cecelia`, and would drop it without an error. Build
     the list from a search for `python/cecelia` and `"python", "cecelia"` in the tests, `scripts/` and the tooling, and go
     through every hit. Known so far: `test_utf8_encoding_convention.py`, `test_atomic_io.py`,
     `test_dev_dir_leakage_convention.py`, `scripts/mutate_changed.py`, `scripts/judge/coherence.py`,
     `scripts/judge/main_ci.py` and `inventory_coverage.py`;
   - moved tests that count folders up (`parents[3]`);
   - `recital.json` itself: the `run` of each check, `push.file_check`, `push.tests_folder` and `python_path` are text. A stale
     `run` stops every recital, a stale `file_check` every push;
   - the judge's worktree, where the night timer runs `main`: its environment has to pick up the new path before 20:00.
4. The release bundle's list names what it takes, so `devtools/` is left out without an exclude; the old exclude goes.
   `mcp/tests/test_bundle_imports.py` learns what is forbidden from the excludes, so it has to forbid the modules under
   `devtools/` as well, or a shipped file could import `recital` or `effectiveness` unseen.
   Leave out the dev-only scripts that still ship (`recital.py`, `peer_audit/`, the worktree guard) after checking that no
   `pixi` task documented for installs runs them.

**Start when** the maintainer says so, with no parked session or open PR editing the folder. **P2b is done when** these have
run from the new place: a recital whose test value check judged a changed tooling test, a commit and a push through the hooks,
`pixi run agents`, and one real night; and every hit of that search is either shown to still
read the folder or noted as not needing to.

## Not doing

- The judge, night scheduler or request ledger for other projects.
- Support for an agent CLI other than Claude Code.
- A published package, before the second project exists.
