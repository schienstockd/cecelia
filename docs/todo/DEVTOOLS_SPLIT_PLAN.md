# Keep the dev tooling out of the app's package

**Status:** P1 built (2027-01-02); P2 waits for the maintainer (Decision 5).

## Goal

The recital, judge, console and night tooling lives in `python/cecelia/effectiveness/`, inside the package the app
ships. The release leaves that folder out. The app must run without it, and the layout should make that obvious.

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
3. **Same repository.** A second one would need two PRs and a version bump for most changes, and has no second user.
   In the 30 days to 2027-01-02, 106 of 634 commits on `main` touched the tooling.
4. **No compatibility module at an old path.** Every importer is in this repository, so each is updated in the move.
5. **P2 waits for the maintainer's go.** It renames files that parallel sessions edit daily.

## P1: the app runs without the folder

1. Move `proc_tree.py` whole to `python/cecelia/utils/proc_tree.py` (standard library only) and update every importer,
   `docs/inventory/PYTHON.md`, and `AGENT_SCRATCH_PLAN.md`, which put this move off until a second user needed it.
2. Move `show_tags` and the `CODE_SPAN` pattern it uses to `python/cecelia/utils/github_text.py`. `public_text`
   imports both from there, and the callers of `show_tags` take it from its new home. The rest of `public_text` (the
   scrubber, the uid lookups) stays.
3. One check, `scripts/bundle_import_check.py <root>`: in a fresh process, with the editable install's finder removed
   and only `<root>/python` and `<root>/mcp` on the path, import both MCP servers, and fail if an import fails or any
   loaded `cecelia` or `cecelia_mcp` module comes from outside `<root>`. The script also holds the one Python reader of
   the tar list in `release.yml`; `bundle_check.sh` uses it in place of its own `awk`. The Julia test
   (`release bundle ships every runtime path`) keeps its reader: it runs without Python.
4. It runs in two places:
   - a test in `mcp/tests/` (CI: `pixi run test-mcp`) that copies `python/` and `mcp/` to a temporary folder without the
     paths `release.yml` excludes, read from that file, and runs the check on the copy;
   - `scripts/bundle_check.sh`, on the bundle it extracted. It needs the pixi environment (the `mcp` package), so
     `docs/RELEASING.md`, `docs/SHIPPING.md` and the script's own usage text call it as `pixi run bundle-check` rather
     than with plain `bash`.
5. The same test reads every Python file in that copy, plus `app/`, `preview/`, `pluto/` and `app.py`, and fails on an import
   of an excluded module. It covers task scripts the servers never load, and imports inside functions. It uses `imports()` from
   `scripts/architecture/python_extract.py` rather than a second import walker. Join the module and the names it yields
   (`from cecelia import effectiveness` arrives in two parts), and cover a relative import in a package's `__init__.py`,
   which it resolves one level short.
6. A `CHANGELOG.md` line: in an installed release the agent's run and scratch tools didn't start.
7. Found while building: two files were missing from the release list, `chat.py` (`pixi run chat`) and
   `frontend/src/lib/cellMeasureRules.json` (the Methods report, leads). Both are in it now, and in
   `scripts/bundle_required_paths.txt`.

**Done when** the new test fails on `main`'s two imports and passes after the move, `bundle-check` passes, and both servers
import from the extracted bundle. Publishing a release is the maintainer's call.

## P2: a folder of its own

1. `python/cecelia/effectiveness/` → `devtools/effectiveness/`, imported as `effectiveness`; `devtools/` joins
   `PYTHONPATH` in `pixi.toml`, set per platform: the separator is `;` on Windows and `:` elsewhere, and one shared
   value would lose the `python/` pin on one of them. Its tests move from `python/cecelia/tests/` with it, and
   `pixi run test-py` and CI run both folders.
2. `scripts/judge/`, `scripts/agent_eval/` and the single dev scripts stay where they are: moving them too would touch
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
     the copy's `python/`, and takes only `python`, `app` and `scripts` from the base. `devtools/` has to be in both, or
     moved tests read as failing on base, or run against the changed code. The result reviewer's environment
     (`recital.run_result_review`) is pinned the same way;
   - checks that cover the tooling only because it sits under `python/cecelia`, and would drop it without an error. Build
     the list from a search for `python/cecelia` and `"python", "cecelia"` in the tests, `scripts/` and the tooling, and go
     through every hit. Known so far: `test_utf8_encoding_convention.py`, `test_atomic_io.py`,
     `test_dev_dir_leakage_convention.py`, `scripts/mutate_changed.py`, `scripts/judge/coherence.py`,
     `scripts/judge/main_ci.py` and `inventory_coverage.py`;
   - moved tests that count folders up (`parents[3]`);
   - the judge's worktree, where the night timer runs `main`: its environment has to pick up the new path before 20:00.
4. The release bundle's list names what it takes, so `devtools/` is left out without an exclude; the old exclude goes.
   `mcp/tests/test_bundle_imports.py` learns what is forbidden from the excludes, so it has to forbid the modules under
   `devtools/` as well, or a shipped file could import `effectiveness` unseen.
   Leave out the dev-only scripts that still ship (`recital.py`, `peer_audit/`, the worktree guard) after checking that no
   `pixi` task documented for installs runs them.

**Start when** the maintainer says so, with no parked session or open PR editing the folder. **Done when** these have
run from the new place: a recital whose test value check judged a changed tooling test, a commit and a push through the hooks,
`pixi run agents`, and one real night; and every hit of that search is either shown to still
read the folder or noted as not needing to.

## Not doing

- A package others can install, or support for another agent CLI. Look again when a second repository needs the recital.
