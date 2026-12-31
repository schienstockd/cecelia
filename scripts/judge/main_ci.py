#!/usr/bin/env python3
"""Is `main` red? The newest CI run of each kind on `main`, for the recital console and the night's fix.

A test that breaks on `main` turns every open PR red, and each session then looks for the cause in its own change.
So the night scheduler's tick (`auto_fix.py --upkeep`, every 15 min, no usage) asks GitHub for the last finished
push run and the last nightly macOS run, and:

- writes what failed to `main_ci.json` beside the effectiveness log, which `judge_staleness.main_warning` turns into the
  console's line;
- at night, files an issue for each failing test that has a name (`agent_found.file_issue`: one per test, however often
  it fails), so that the judge verifies it and a fix run takes it. Not by day: a session is often fixing it already.
  A nightly run's test only once two of them in a row name it: `main` has usually moved on since the first.

A cancelled run or job says nothing about the code (GitHub had no runner), so an older run answers instead. A failure
without a test's name (a crashed shell) is on the console by its job's name, and never an issue.
"""
from __future__ import annotations

import datetime as _dt
import json
import pathlib
import re
import typing as _t

from cecelia.effectiveness.state import state_dir
from cecelia.utils.atomic_io import write_json_atomic

#: Trigger → what the console calls the run.
RUNS = {"push": "push", "schedule": "nightly macOS run"}
_FAILED = ("failure", "timed_out")
#: Issues filed per run; past it one cause has usually broken many.
MAX_TESTS = 5

_ANSI = re.compile(r"\x1b\[[0-9;]*m")
#: How each suite's log names a failing test: unittest, Vitest, Julia's `Test`.
_NAMED = (re.compile(r"^(?:FAIL|ERROR): (?P<name>test\w+) \((?P<module>\w+)\.", re.M),
          re.compile(r"^\s*FAIL\s+(?:\|\w+\| )?(?P<path>\S+\.test\.ts)", re.M),
          re.compile(r"(?:Test Failed|Error During Test) at (?P<path>\S+?\.jl):\d+", re.M))


def failing_tests(log: str) -> list[str]:
    """The failing tests a job's log (without timestamps) names, each once: `test_x (test_module)`, or the test file's name."""
    text = _ANSI.sub("", log or "")
    found = []
    for pattern in _NAMED:
        for m in pattern.finditer(text):
            g = m.groupdict()
            found.append(f"{g['name']} ({g['module']})" if g.get("name") else re.split(r"[\\/]", g["path"])[-1])
    return list(dict.fromkeys(found))


def _get(path: str, cwd: pathlib.Path, sh: _t.Callable) -> _t.Any:
    """A GET of this repo's API as JSON; None when `gh` couldn't."""
    done = sh(["gh", "api", f"repos/{{owner}}/{{repo}}/{path}"], cwd)
    try:
        return json.loads(done.stdout) if done.returncode == 0 else None
    except ValueError:
        return None


def read_run(event: str, cwd: pathlib.Path, sh: _t.Callable, log: _t.Callable[[dict], str],
             had: _t.Mapping[str, _t.Any] | None = None) -> dict | None:
    """The newest finished run of `event` on `main` that says something: `{id, event, sha, at, url, red, jobs, tests, file}`
    (`file`: the tests that get an issue).     None when `gh` couldn't say. `had`: the last answer, given back while that run is still the newest, so a red
    run's logs are read once."""
    listed = _get(f"actions/workflows/ci.yml/runs?branch=main&event={event}&status=completed&per_page=10", cwd, sh)
    if not isinstance(listed, dict):
        return None
    for run in listed.get("workflow_runs") or []:
        if run.get("conclusion") not in ("success", *_FAILED):
            continue
        key = [run["id"], run.get("run_attempt")]
        if had and had.get("id") == key:
            return dict(had)
        out = {"id": key, "event": event, "sha": run["head_sha"], "at": run["updated_at"], "url": run["html_url"],
               "red": False, "jobs": [], "tests": [], "file": []}
        if run["conclusion"] == "success":
            return out
        jobs = _get(f"actions/runs/{run['id']}/jobs?per_page=100", cwd, sh)
        if not isinstance(jobs, dict):
            return None
        failed = [j for j in jobs.get("jobs") or [] if j.get("conclusion") in _FAILED]
        if not failed:   # its red is only cancelled jobs
            continue
        tests = list(dict.fromkeys(t for j in failed for t in failing_tests(log(j))))
        before = (had or {}).get("tests") or []
        return {**out, "red": True, "jobs": [j["name"] for j in failed], "tests": tests,
                "file": tests if event == "push" else [t for t in tests if t in before]}
    return None


def issue(run: _t.Mapping[str, _t.Any], test: str, root: pathlib.Path) -> dict:
    """What `file_issue` takes for one failing test."""
    name, _, module = test.rstrip(")").partition(" (")
    where, path = None, root / "python" / "cecelia" / "tests" / f"{module}.py"
    if module and path.is_file():
        rows = path.read_text(encoding="utf-8").splitlines()
        line = next((i for i, row in enumerate(rows, 1) if row.lstrip().startswith(f"def {name}(")), None)
        where = f"{path.relative_to(root).as_posix()}:{line}" if line else None
    return {"title": f"CI on main fails: {test}", "where": where,
            "text": f"`{test}` fails on `main`, so open pull requests can fail on it too.\n\n"
                    f"Hit: the {RUNS[run['event']]} of {run['sha'][:9]}, {run['url']}"}


def watch(cwd: pathlib.Path, *, out: _t.TextIO, sh: _t.Callable, log: _t.Callable[[dict], str],
          file: _t.Callable[[dict], tuple[int | None, str]] | None = None,
          path: pathlib.Path | None = None, now: _dt.datetime | None = None) -> list[dict]:
    """Read both runs, write `main_ci.json`, and hand each new failing test to `file` (None: by day).
    `log`: a job, as the jobs API gives it, to its log. Returns the red
    runs. A run `gh` couldn't read keeps its last answer."""
    path = path or state_dir() / "main_ci.json"
    now = now or _dt.datetime.now(_dt.timezone.utc)
    try:
        had = json.loads(path.read_text(encoding="utf-8"))["runs"]
    except (OSError, ValueError, KeyError, TypeError):
        had = {}
    runs = {e: r for e in RUNS if (r := read_run(e, cwd, sh, log, had.get(e)) or had.get(e))}
    red = [r for r in runs.values() if r["red"]]
    for run in red if file else []:
        filed = run.setdefault("filed", {})
        for test in run["file"][:MAX_TESTS]:
            if test in filed:
                continue
            try:
                n, what = file(issue(run, test, cwd))
            except Exception as e:  # noqa: BLE001 — GitHub refusing one mustn't cost the console its line; next tick
                print(f"main CI: {test} not filed: {type(e).__name__}: {str(e)[:200]}", file=out, flush=True)
                continue
            filed[test] = n
            print(f"main CI: {test} · issue #{n} ({what})", file=out, flush=True)
    path.parent.mkdir(parents=True, exist_ok=True)
    write_json_atomic(path, {"checked": now.isoformat(timespec="seconds"), "runs": runs})
    return red
