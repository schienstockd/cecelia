"""Test value check — the mechanical recital step that asks whether the change's tests can fail when
its code is wrong (`docs/todo/TEST_VALUE_PLAN.md` → P4). Three findings, all outcome-tagged:

- **passes on base** (P4(a)): the change edits source code and adds tests, and none of the added tests
  fails on the code before the change (`HEAD`). CLAUDE.md: "A new test is evidence only once you have
  watched it fail." Python: the added test methods run in an export of `HEAD`'s tree with the staged
  test files on top. Julia: the staged suite files with added tests run in one process after the
  changed `app/src` files are put back to their `HEAD` text (`scripts/julia_on_base.jl`). Frontend: the
  added vitest files run in an export of `HEAD`'s `frontend/` and `scripts/` with the staged test files
  on top — Node tests with the default config, `*.browser.test.ts` in Chromium
  (`vitest.browser.config.ts`); never in the worktree, whose files a running dev server would hot-swap.
  An added Julia test that walks a directory (a ratchet over `app/src`) and passes there is *not
  judged*: the swap is in memory, the files on disk are still the change's.
- **untested** (P4(b)): the change touches a result path and mutants on its changed lines survive the
  tests that name the changed function (`scripts/mutate_changed.py --staged`, at most `SAMPLE` mutants a
  file, `BUDGET_S` in all; a line only moved from elsewhere in the diff isn't changed). One finding per
  function, listing up to three survivors.

- **no browser test** (GUI_TESTING_PLAN.md, Decision 7): a `fix/*` branch changes how something
  renders (a `.vue` file's `<template>` or `<style>`, `style.css`, a layout util) and adds no
  `*.browser.test.ts`. A bug that was
  seen on screen gets a browser test that fails without the fix; a fix that isn't a rendering or
  interaction bug says so in its `false_positive` tag.

Both are claims to check, not verdicts: a refactor's tests pass on base by design, and a mutant can be
equivalent (it changes nothing a caller can see). The tag says which; the reason is the record the
two-week review reads (TEST_VALUE_PLAN.md → P4). Nothing looks at either again after
the commit: a test gap is answered there.

`run_test_value_check` is what recital calls (`checks` in `recital.json`); it runs in a thread beside the reviewers. The
subprocess seams (`on_base`, `mutate`) are injectable, so tests never start Julia or mutmut.
"""
from __future__ import annotations

import ast
import functools
import hashlib
import io
import json
import os
import pathlib
import re
import subprocess
import sys
import tarfile
import tempfile
import time
import typing as _t

from .git_context import FileDiff, git_dir, git_output, parse_diff, repo_root
from .log import append_event
from .settings import Settings
from cecelia.utils.atomic_io import write_json_atomic
from cecelia.utils.proc_tree import run_tree

TITLE = "Test value"
PASSES_ON_BASE = "passes on base"
UNTESTED = "untested"
NO_BROWSER_TEST = "no browser test"
#: Mutants per changed result file, drawn with a fixed seed (`mutate_changed.py --sample`).
SAMPLE = 20
#: Seconds after which no further file or Julia mutant starts (`--budget`). It runs beside the
#: reviewers, so most of it is hidden; P4(b)'s five PRs took 27 s – 6 min unsampled.
BUDGET_S = 480.0
#: Seconds a file still running at the budget gets before it is killed (`mutate_changed.py --grace`).
GRACE_S = 120.0
#: The whole step's cap, after which it is killed with every process it started: the budget, the
#: last file's grace, and a minute to start and to report.
CAP_S = BUDGET_S + GRACE_S + 60.0
#: Seconds the whole on-base round (Python, then vitest, then Julia) gets: each run has what is left,
#: past it is killed with every process it started, and a language left with nothing is not run; either
#: way it is `not judged`. Uncached runs logged to 2026-12-02: Python ≤ 69 s, vitest ≤ 30 s, Julia ≤ 162 s
#: alone and 428 s beside a Python run; 900 is ~2× the slowest round. `recital --on-base-timeout` overrides it.
ON_BASE_CAP_S = 900.0
#: Survivors quoted per finding.
QUOTED = 3

_PY_TEST = re.compile(r"^python/cecelia/tests/test_\w+\.py$")
_JL_TEST = re.compile(r"^app/test/suite/[\w-]+\.jl$")
_JL_ADDED_TEST = re.compile(r"^\s*@test(set|_throws|_broken|_skip)?\b")
#: An added Julia test that walks the package source (a `walkdir` among a suite's added lines, and a
#: source root among them, often on the line before): a ratchet reading `app/src` from disk. The
#: on-base run swaps old methods in memory and leaves the files at the change's text, so it can't judge
#: one. A `readdir` of a test's own output is not this.
_JL_WALK = re.compile(r"\bwalkdir\(")
#: A closed list: a `_…src` name (`_app_src`, `_SUITE_APP_SRC`), `src_root`, `task(s)_root`, or a quoted
#: `"src"` path part (`pkgdir(Cecelia), "src"`). `pathof(` alone reaches the repo root, from which a
#: test may walk anywhere, so it doesn't count; a ratchet spelling its root another way still gets the finding.
_JL_SRC_ROOT = re.compile(r"(?i)\b_\w*src\b|\bsrc_root\b|\btasks?_root\b|\"src\"")
_FE_TEST = re.compile(r"^frontend/src/.+\.test\.ts$")
_FE_ADDED_TEST = re.compile(r"^\s*(it|test)(\.\w+)?\(")
_FE_BROWSER = ".browser.test.ts"
#: What decides where things land on screen, beside the components and the stylesheet: the layout utils
#: whose output is a position or a size.
_LAYOUT_UTILS = ("frontend/src/utils/stickyHead.ts", "frontend/src/utils/columnFill.ts",
                 "frontend/src/utils/anchorPosition.ts")


def is_test_path(path: str) -> bool:
    return "/test/" in path or "/tests/" in path or path.endswith(".test.ts")


def _is_source(path: str) -> bool:
    return ((path.startswith(("app/src/", "python/cecelia/")) and path.endswith((".jl", ".py")))
            or (path.startswith("frontend/src/") and path.endswith((".ts", ".vue", ".css"))))


def source_changes(files: _t.Sequence[FileDiff]) -> list[str]:
    """Changed source the suites run (`app/src`, `python/cecelia`, `frontend/src`), tests excluded."""
    return [f.path for f in files if not f.is_deleted and not is_test_path(f.path) and _is_source(f.path)]


def renders(path: str) -> bool:
    """`path` decides how something looks or where it lands: a component, the stylesheet, a layout util."""
    return path.startswith("frontend/src/") and not is_test_path(path) and (
        path.endswith(".vue") or path == "frontend/src/style.css" or path in _LAYOUT_UTILS)


def added_python_tests(f: FileDiff, staged_text: str) -> list[str]:
    """`module.Class.test_x` ids of the test methods whose `def` line the diff adds."""
    added = {ln.lineno for ln in f.added}
    module = f.path[len("python/"):-3].replace("/", ".")
    ids = []
    for node in ast.parse(staged_text).body:
        if isinstance(node, ast.ClassDef):
            ids += [f"{module}.{node.name}.{fn.name}" for fn in node.body
                    if isinstance(fn, (ast.FunctionDef, ast.AsyncFunctionDef))
                    and fn.name.startswith("test") and fn.lineno in added]
    return ids


def adds_julia_tests(f: FileDiff) -> bool:
    return any(_JL_ADDED_TEST.match(ln.text) for ln in f.added)


class Added(_t.NamedTuple):
    python: dict[str, list[str]]   # test file → added test ids
    julia: list[str]               # suite files that add a @test / @testset
    first: tuple[str, int]         # where the first added test sits, for the finding's location
    frontend: tuple[str, ...] = () # vitest files (Node or `*.browser.test.ts`) that add an `it(` / `test(`
    scans_files: bool = False      # an added Julia test walks the package source (`_JL_WALK`)


def added_tests(files: _t.Sequence[FileDiff], staged: _t.Callable[[str], str]) -> Added | None:
    py, jl, fe, first, scans = {}, [], [], None, False
    for f in files:
        if f.is_deleted:
            continue
        if _FE_TEST.match(f.path):
            line = next((ln.lineno for ln in f.added if _FE_ADDED_TEST.match(ln.text)), None)
            if line is not None:
                fe.append(f.path)
                first = first or (f.path, line)
        elif _PY_TEST.match(f.path):
            ids = added_python_tests(f, staged(f.path))
            if ids:
                py[f.path] = ids
                first = first or (f.path, f.added[0].lineno)
        elif _JL_TEST.match(f.path) and adds_julia_tests(f):
            jl.append(f.path)
            scans = scans or (any(_JL_WALK.search(ln.text) for ln in f.added)
                              and any(_JL_SRC_ROOT.search(ln.text) for ln in f.added))
            first = first or (f.path, next(ln.lineno for ln in f.added if _JL_ADDED_TEST.match(ln.text)))
    return Added(py, jl, first, tuple(fe), scans) if first else None


# ---------------------------------------------------------------- running on base

def _staged(root: pathlib.Path) -> _t.Callable[[str], str]:
    return lambda path: git_output("show", f":{path}", cwd=str(root)) or ""


# ---------------------------------------------------------------- the round cache

#: Per worktree, `<git dir>/test-value-cache/`: on-base verdicts and per-file mutation rows, keyed by
#: the content of everything they read, so a recital round over unchanged code reuses the last result
#: in seconds instead of minutes (a Julia file is a package load and its mutants). Approximate by
#: design: a per-file key holds that file, its changed lines and the tests mapped to it, not the
#: rest of the package, so a change elsewhere that alters what those tests see isn't a miss.
CACHE_DIR = "test-value-cache"
#: Entries kept; the oldest go first.
CACHE_KEEP = 200
#: The tools whose code is part of every key: a change to them is a miss.
_TOOLS = ("scripts/mutate_changed.py", "scripts/julia_mutate.jl", "scripts/julia_on_base.jl",
          "python/cecelia/effectiveness/test_value.py")


def cache_dir(root: pathlib.Path) -> pathlib.Path | None:
    g = git_dir(str(root))
    return g / CACHE_DIR if g else None


def content_key(root: pathlib.Path, *parts: str) -> str:
    """A key over `parts` and the tools' own text."""
    h = hashlib.sha256()
    for p in (*parts, *(_read(root / t) for t in _TOOLS)):
        h.update(p.encode("utf-8", "replace") + b"\0")
    return h.hexdigest()[:32]


def _read(path: pathlib.Path) -> str:
    try:
        return path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return ""


def cache_get(d: pathlib.Path | None, key: str) -> dict | None:
    try:
        return json.loads((d / f"{key}.json").read_text(encoding="utf-8")) if d else None
    except (OSError, ValueError):
        return None


def cache_put(d: pathlib.Path | None, key: str, value: dict) -> None:
    """Best effort: a cache that can't be written is a slower next round, never a failed one."""
    if d is None:
        return
    try:
        d.mkdir(parents=True, exist_ok=True)
        write_json_atomic(d / f"{key}.json", value)
        old = sorted(d.glob("*.json"), key=lambda f: f.stat().st_mtime)[:-CACHE_KEEP]
        for f in old:
            f.unlink(missing_ok=True)
    except OSError:
        pass


def _head_text(root: pathlib.Path, path: str) -> str:
    """`path` at HEAD, or "" for a file the change adds."""
    return git_output("show", f"HEAD:{path}", cwd=str(root)) or ""


def _export_head(root: pathlib.Path, trees: _t.Sequence[str], dest: pathlib.Path) -> None:
    """`trees` as they are at HEAD, under `dest` (one the change adds isn't there); every other top-level entry of the checkout linked in
    (fixtures, configs), `.git` and `.pixi` excepted. What both on-base runs stand on."""
    there = (git_output("ls-tree", "--name-only", "HEAD", cwd=str(root)) or "").splitlines()
    tar = subprocess.run(["git", "archive", "--format=tar", "HEAD", *(t for t in trees if t in there)], cwd=root,
                         capture_output=True, check=True).stdout
    with tarfile.open(fileobj=io.BytesIO(tar)) as t:
        t.extractall(dest, filter="data")
    for d in root.iterdir():
        if d.name not in (*trees, ".git", ".pixi") and not (dest / d.name).exists():
            (dest / d.name).symlink_to(d)


#: The trees a Python on-base run takes from HEAD; the rest of the checkout is linked in.
#: The hooks and the settings file too: both match the `python/` they were committed with.
_BASE_TREES = ("python", "app", "scripts", ".claude", "recital.json")


def _run_capped(cmd: _t.Sequence[str], timeout: float, **kw) -> subprocess.CompletedProcess:
    """`cmd` under `run_tree`, its output captured as text; past `timeout` it is killed with everything
    it started and `OnBaseTimeout` raised: a hung runner is no verdict, not a blocked commit."""
    try:
        return run_tree(cmd, timeout=timeout, text=True, encoding="utf-8", errors="replace", **kw)
    except subprocess.TimeoutExpired:
        raise OnBaseTimeout(timeout) from None


def python_on_base(root: pathlib.Path, tests: dict[str, list[str]], staged: _t.Callable[[str], str],
                   timeout: float = ON_BASE_CAP_S) -> bool:
    """True when at least one of `tests` fails (or cannot import) on HEAD's code. HEAD's `python/`,
    `app/`, `scripts/`, `.claude/` and `recital.json` are exported (tests load `scripts/` and hook modules by path, so a linked one would be
    the change's); the staged test files go on top; the rest of the checkout is linked in, since tests
    find fixtures three levels above their file."""
    with tempfile.TemporaryDirectory(prefix="test_value_base_") as tmp:
        dest = pathlib.Path(tmp)
        _export_head(root, _BASE_TREES, dest)
        for path in tests:
            (dest / path).write_text(staged(path), encoding="utf-8")
        env = os.environ | {"PYTHONPATH": str(dest / "python")}
        ids = [i for v in tests.values() for i in v]
        p = _run_capped([sys.executable, "-m", "unittest", *ids], timeout, cwd=dest / "python", env=env)
        return p.returncode != 0


#: The trees a frontend on-base run takes from HEAD (`scripts/` for `lib/chromium.mjs`, which the
#: browser config imports; `app/` and `user-docs/` for the task specs and pages tests import); the rest of the
#: checkout is linked in, `frontend/node_modules` among it.
_FE_BASE_TREES = ("frontend", "scripts", "app", "user-docs")


def _vitest(cwd: pathlib.Path, files: _t.Sequence[str], config: str | None = None,
            timeout: float = ON_BASE_CAP_S) -> bool:
    """True when vitest fails on `files` (paths under `frontend/`). A run that found no test file is no
    verdict — it would read as a failure — so it raises."""
    p = _run_capped(["npx", "vitest", "run", *(["-c", config] if config else []), *files], timeout, cwd=cwd)
    if "No test files found" in (p.stdout + p.stderr):
        raise RuntimeError(f"vitest found none of {', '.join(files)}")
    return p.returncode != 0


def frontend_on_base(root: pathlib.Path, tests: _t.Sequence[str], staged: _t.Callable[[str], str],
                     timeout: float = ON_BASE_CAP_S) -> bool:
    """True when at least one of the vitest files `tests` fails (or cannot import) on HEAD's code. HEAD's
    `_FE_BASE_TREES` are exported and the staged test files go on top; `node_modules` and the
    rest of the checkout are linked in. Browser tests need a browser config at HEAD: a change that adds
    the harness itself `CannotJudge`."""
    with tempfile.TemporaryDirectory(prefix="test_value_base_") as tmp:
        dest = pathlib.Path(tmp)
        _export_head(root, _FE_BASE_TREES, dest)
        (dest / "frontend" / "node_modules").symlink_to(root / "frontend" / "node_modules")
        for path in tests:
            (dest / path).parent.mkdir(parents=True, exist_ok=True)
            (dest / path).write_text(staged(path), encoding="utf-8")
        fe = dest / "frontend"
        rel = [p[len("frontend/"):] for p in tests]
        node = [p for p in rel if not p.endswith(_FE_BROWSER)]
        browser = [p for p in rel if p.endswith(_FE_BROWSER)]
        deadline = time.monotonic() + timeout   # both vitest runs share it: it is what the round has left
        failed = bool(node) and _vitest(fe, node, timeout=timeout)
        if browser and not failed:
            if not (fe / "vitest.browser.config.ts").is_file():
                raise CannotJudge("no browser-test config before this change (it adds the harness)")
            left = deadline - time.monotonic()
            if left <= 0:
                raise OnBaseTimeout(timeout)
            failed = _vitest(fe, browser, "vitest.browser.config.ts", timeout=left)
        return failed


#: The package's root file: `include`s and `export`s, no methods of its own. Its old text can't be
#: loaded into the running package (it includes every file again), so the swap leaves it as it is.
_MODULE_ROOT = "app/src/Cecelia.jl"


class CannotJudge(Exception):
    """The added tests couldn't be run on the code before the change: no verdict either way."""


class OnBaseTimeout(CannotJudge):
    """An on-base run passed what was left of the round's budget (`ON_BASE_CAP_S`) and was killed: no
    verdict, and not cached."""

    def __init__(self, secs: float):
        self.secs = secs
        super().__init__(f"timed out after {secs:.0f} s")


def julia_on_base(root: pathlib.Path, sources: _t.Sequence[str], suites: _t.Sequence[str],
                  timeout: float = ON_BASE_CAP_S) -> bool:
    """True when the staged `suites` fail anywhere with the changed `app/src` files at their HEAD text.
    Raises `CannotJudge` when only the module root changed, or a HEAD text wouldn't load: the
    deleted methods then stay missing, so a failure would say nothing about the change."""
    swapped = [p for p in sources if p.startswith("app/src/") and p.endswith(".jl") and p != _MODULE_ROOT]
    if not swapped:
        raise CannotJudge(f"only `{_MODULE_ROOT}` changed, and its old text can't be loaded")
    with tempfile.TemporaryDirectory(prefix="test_value_base_") as tmp:
        pairs = []
        for i, path in enumerate(swapped):
            base = pathlib.Path(tmp) / f"{i}.jl"
            base.write_text(_head_text(root, path), encoding="utf-8")
            pairs.append(f"{root / path}={base}")
        out = pathlib.Path(tmp) / "out.txt"
        _run_capped(["julia", f"--project={root / 'app'}", str(root / "scripts/julia_on_base.jl"), str(out),
                     *pairs, "--", *(str(root / s) for s in suites)], timeout, cwd=root)
        if not out.is_file():
            raise RuntimeError("julia_on_base.jl wrote nothing")
        lines = out.read_text(encoding="utf-8").splitlines()
    broke = [ln[len("base-error "):] for ln in lines if ln.startswith("base-error ")]
    if broke:
        raise CannotJudge("the code before it wouldn't load: " + broke[0].replace(str(root) + "/", "")[:200])
    return bool(lines)


def default_on_base(root: pathlib.Path, added: Added, sources: _t.Sequence[str],
                    staged: _t.Callable[[str], str], timeout: float = ON_BASE_CAP_S) -> dict:
    """Which languages' added tests fail on base: `{"py": bool, "jl": bool}` for the ones run, and
    `unjudged: {lang: why}` for one that couldn't be (`CannotJudge`). `timeout` is the whole round's
    budget: each run gets what is left of it, past that it is killed, and a language reached with none
    left is not run — both are unjudged. Cached on HEAD plus the staged text of every source and test
    file (`cache_dir`): a round over the same change reuses it — unless the budget ran out, when the
    next round tries again."""
    d = cache_dir(root)
    paths = sorted({*sources, *added.python, *added.julia, *added.frontend})
    key = content_key(root, "on_base", git_output("rev-parse", "HEAD", cwd=str(root)) or "",
                      *(f"{p}\n{staged(p)}" for p in paths))
    hit = cache_get(d, key)
    if hit is not None:
        return {**hit, "cached": True}
    out: dict = {}
    def jl(left: float) -> bool:
        failed = julia_on_base(root, sources, added.julia, left)
        if not failed and added.scans_files:
            raise CannotJudge("an added test walks the source on disk, which still holds this change's files")
        return failed

    timed_out = False
    runs = (("py", bool(added.python) and any(s.endswith(".py") for s in sources),
             lambda left: python_on_base(root, added.python, staged, left)),
            ("fe", bool(added.frontend) and any(s.startswith("frontend/src/") for s in sources),
             lambda left: frontend_on_base(root, added.frontend, staged, left)),
            ("jl", bool(added.julia) and any(s.startswith("app/src/") and s.endswith(".jl") for s in sources),
             jl))
    spent = f"the on-base round's {timeout:.0f} s budget ran out"
    deadline = time.monotonic() + timeout
    for lang, due, run in runs:
        if not due:
            continue
        left = deadline - time.monotonic()
        if left <= 0:
            out.setdefault("unjudged", {})[lang] = f"{spent} before it ran"
            timed_out = True
            continue
        try:
            out[lang] = run(left)
        except OnBaseTimeout as e:
            out.setdefault("unjudged", {})[lang] = f"{e} — {spent}"
            timed_out = True
        except CannotJudge as e:
            out.setdefault("unjudged", {})[lang] = str(e)
    if not timed_out:
        cache_put(d, key, out)
    return out


class MutationTimeout(RuntimeError):
    """The mutation step ran past its cap and was killed (`secs` the cap)."""

    def __init__(self, secs: float):
        self.secs = secs
        super().__init__(f"timed out after {secs:.0f} s")


def run_mutate_changed(root: pathlib.Path, mode: _t.Sequence[str], *, python: _t.Sequence[str] = (sys.executable,),
                       env: dict | None = None, timeout: float | None = None) -> dict:
    """`mutate_changed.py <mode>`'s rows (`{"total_secs", "files"}`), run in checkout `root` by `python`
    (default this interpreter).
    `SAMPLE` mutants a file, `BUDGET_S` in all; past `timeout` (default `CAP_S`) it is killed with
    every process it started and `MutationTimeout` raised."""
    cap = timeout or CAP_S
    with tempfile.TemporaryDirectory(prefix="test_value_mut_") as tmp:
        js = pathlib.Path(tmp) / "rows.json"
        try:
            p = run_tree([*python, str(root / "scripts/mutate_changed.py"), *mode,
                          "--sample", str(SAMPLE), "--budget", str(BUDGET_S), "--grace", str(GRACE_S),
                          "--json", str(js), "--out", tmp],
                         cwd=root, text=True, encoding="utf-8", errors="replace", env=env, timeout=cap)
        except subprocess.TimeoutExpired:
            raise MutationTimeout(cap) from None
        if not js.is_file():
            raise RuntimeError((p.stderr or p.stdout).strip()[-300:] or "mutate_changed.py wrote nothing")
        return json.loads(js.read_text(encoding="utf-8"))


def default_mutate(root: pathlib.Path) -> dict:
    """`mutate_changed.py --staged`'s rows, its per-file results cached across rounds (`cache_dir`)."""
    d = cache_dir(root)
    return run_mutate_changed(root, ["--staged", *(["--cache", str(d)] if d else [])])


def quote_survivors(svs: _t.Sequence[dict], n: int = QUOTED) -> str:
    """The first `n` survivors as ``line N `orig` → `new` `` (`survivor_detail` rows), `(+k more)` after."""
    quoted = "; ".join(f"line {d['line']} `{d['orig']}` → `{d['new']}`" for d in svs[:n])
    return quoted + (f" (+{len(svs) - n} more)" if len(svs) > n else "")


# ---------------------------------------------------------------- the section

def _bullet(file: str, line: int, text: str, marker: str) -> str:
    return f"- **{file}:{line}** — {text} [**{marker}**]"


_LANG_NAMES = {"py": "Python", "jl": "Julia", "fe": "Frontend"}


def unjudged_notes(failed: dict) -> list[str]:
    """One line per language whose added tests couldn't run on base: no verdict, said, not silent."""
    return [f"_{_LANG_NAMES[k]} on base: not judged — {why}_" for k, why in (failed.get("unjudged") or {}).items()]


def base_bullet(added: Added, failed: dict) -> str | None:
    """The `passes on base` bullet when no language's added tests failed on base (`failed`'s
    `_LANG_NAMES` keys; one that couldn't be judged isn't in it)."""
    failed = {k: v for k, v in (failed or {}).items() if k in _LANG_NAMES}
    if not failed or any(failed.values()):
        return None
    names = [i.rsplit(".", 1)[-1] for v in added.python.values() for i in v] if "py" in failed else []
    names += [pathlib.Path(s).name for s in added.julia] if "jl" in failed else []
    names += [pathlib.Path(s).name for s in added.frontend] if "fe" in failed else []
    shown = ", ".join(f"`{n}`" for n in names[:4]) + (f" and {len(names) - 4} more" if len(names) > 4 else "")
    return _bullet(*added.first, f"the tests this change adds ({shown}) all pass on the code before it, "
                   "so none of them shows the change works. Make one fail there (watch it fail); a "
                   "refactor that keeps behaviour is `false_positive: refactor`.", PASSES_ON_BASE)


_SFC_BLOCK = re.compile(r"^<(/?)(template|script|style)\b")


def sfc_blocks(text: str) -> dict[int, str]:
    """A `.vue` file's line → the top-level block it sits in (`template` / `script` / `style`); lines
    between blocks are absent. Only column-0 tags open or close one, so a nested `<template v-if>` doesn't."""
    out, cur = {}, None
    for i, ln in enumerate(text.splitlines(), 1):
        m = _SFC_BLOCK.match(ln)
        if m and not m.group(1):
            cur = m.group(2)
        if cur:
            out[i] = cur
        if m and m.group(1):
            cur = None
    return out


def changes_rendering(f: FileDiff, staged: _t.Callable[[str], str], head: _t.Callable[[str], str]) -> bool:
    """`f` changes what `renders`: for a component, a line added to or removed from its `<template>` or
    `<style>` — a change only to its `<script>` (fetching, event wiring, a payload) draws nothing new."""
    if f.is_deleted or not renders(f.path):
        return False
    if not f.path.endswith(".vue"):
        return True
    drawn = ("template", "style")
    new = sfc_blocks(staged(f.path)) if f.added else {}
    old = sfc_blocks(head(f.path)) if f.removed else {}
    return (any(new.get(ln.lineno) in drawn for ln in f.added)
            or any(old.get(ln.old_lineno) in drawn for ln in f.removed))


def browser_test_bullet(files: _t.Sequence[FileDiff], branch: str | None,
                        staged: _t.Callable[[str], str], head: _t.Callable[[str], str]) -> str | None:
    """The `no browser test` bullet: a `fix/*` branch `changes_rendering` and adds no browser test.
    The branch is the trigger because the recital runs before the commit message exists; fixes already
    live on `fix/` branches (docs/DEV.md → Branches)."""
    if not (branch or "").startswith("fix/"):
        return None
    if any(f.path.endswith(_FE_BROWSER) and not f.is_deleted for f in files):
        return None
    hit = next((f for f in files if changes_rendering(f, staged, head)), None)
    if hit is None:
        return None
    return _bullet(hit.path, hit.added[0].lineno if hit.added else 1,
                   "this fix changes how something renders and adds no browser test. If the bug was seen on "
                   "screen, add a `*.browser.test.ts` that fails without the fix (docs/DEV.md → Tests → GUI); "
                   "a fix that isn't a rendering or interaction bug is `false_positive: <what it fixes>`.",
                   NO_BROWSER_TEST)


def mutation_bullets(rows: _t.Sequence[dict]) -> list[str]:
    """One `untested` bullet per changed function with surviving mutants."""
    out = []
    for r in rows:
        by_fn: dict[str, list[dict]] = {}
        for d in r.get("survivor_detail") or []:
            by_fn.setdefault(d["fn"], []).append(d)
        tried = len(r.get("results") or [])
        for fn, svs in by_fn.items():
            out.append(_bullet(r["file"], svs[0]["def"],
                               f"`{fn}`: {len(svs)} of {tried} mutants on this change's lines survive the tests "
                               f"that name it or a caller in its file: {quote_survivors(svs)}. Add a test whose expected value comes from a "
                               "definition (a spec, a reference, the vendor file), never from this code's own "
                               "output; or `false_positive: <why the mutant changes nothing a caller sees>`.",
                               UNTESTED))
    return out


def unseen_note(rows: _t.Sequence[dict]) -> str | None:
    """The changed result lines no mutant was tried on, so a clean section isn't read as "all caught"."""
    unseen = [r for r in rows if "results" not in r and r.get("note") != "no mutant on a changed line"]
    partly = [r for r in rows if r.get("partial")]
    if not unseen and not partly:
        return None
    return " ".join(x for x in (
        "_Not mutated: " + ", ".join(f"`{r['file']}` ({r.get('note') or 'not looked at'})" for r in unseen) + "._"
        if unseen else "",
        "_Partly mutated: " + ", ".join(f"`{r['file']}` ({r['partial']})" for r in partly) + "._" if partly else "") if x)


def run_test_value_check(
    diff: str,
    *,
    root: pathlib.Path | None = None,
    on_base: _t.Callable[..., dict] | None = None,
    mutate: _t.Callable[[pathlib.Path], dict] | None = None,
    staged: _t.Callable[[str], str] | None = None,
    head: _t.Callable[[str], str] | None = None,
    result_globs: _t.Sequence[str] = (),
    pr: str | None = None,
    commit: str | None = None,
    branch: str | None = None,
    settings: Settings | None = None,
    options: _t.Mapping[str, _t.Any] | None = None,
) -> str:
    """Run the checks on the staged diff, emit `test_value_run`, return the markdown section; the recital logs its
    bullets as findings. `settings` says which files are result paths. `options["on_base_timeout"]`: the
    on-base round's total budget in seconds (default `ON_BASE_CAP_S`).

    The row's payload: `on_base` ({"py"|"jl"|"fe": failed}, `unjudged`), `mutated` (per file: results, survived,
    note), `mutation_timeout`, `no_browser_test`, `findings`, `duration_s`, `errors`."""
    from .recital import is_result_path
    on_base_timeout = (options or {}).get("on_base_timeout")
    result_globs = result_globs or (settings.result_paths if settings else ())
    start = time.monotonic()
    root = root or repo_root()
    files = parse_diff(diff)
    staged = staged or _staged(root)
    sources = source_changes(files)
    payload: dict = {}
    bullets: list[str] = []
    notes: list[str] = []
    errors: list[str] = []

    added = added_tests(files, staged) if sources else None
    if added:
        try:
            failed = (on_base or functools.partial(default_on_base, timeout=on_base_timeout or ON_BASE_CAP_S))(
                root, added, sources, staged)
            payload["on_base"] = failed
            b = base_bullet(added, failed)
            bullets += [b] if b else []
            notes += unjudged_notes(failed)
        except Exception as e:   # a broken check must not cost the commit its recital
            errors.append(f"on base: {type(e).__name__}: {e}")

    browser = browser_test_bullet(files, branch, staged, head or (lambda p: _head_text(root, p)))
    if browser:
        bullets.append(browser)
        payload["no_browser_test"] = True

    # mutate_changed.py mutates Python and Julia only; a frontend result path is the result reviewer's
    if any(is_result_path(p, result_globs) for p in sources if p.endswith((".py", ".jl"))):
        try:
            rows = (mutate or default_mutate)(root).get("files", [])
            payload["mutated"] = [{"file": r["file"], "results": len(r.get("results") or []),
                                   "survived": len(r.get("survivor_detail") or []), "note": r.get("note"),
                                   **({"cached": True} if r.get("cached") else {})}
                                  for r in rows]
            bullets += mutation_bullets(rows)
            note = unseen_note(rows)
            notes += [note] if note else []
        except MutationTimeout as e:   # killed at its cap: said, so a hang is neither silent nor a pass
            payload["mutation_timeout"] = e.secs
            notes.append(f"_Mutation check: timed out after {e.secs:.0f} s_")
        except Exception as e:
            errors.append(f"mutation: {type(e).__name__}: {e}")

    text = "\n".join(bullets)
    payload.update(duration_s=round(time.monotonic() - start, 2), findings=len(bullets),
                   **({"errors": errors} if errors else {}))
    append_event("test_value_run", payload, pr=pr, commit=commit, branch=branch)

    if not added and "mutated" not in payload and "mutation_timeout" not in payload and not errors and not browser:
        return f"_{TITLE}: skipped — no added tests with a source change, no result path_"
    body = "\n\n".join(x for x in (text, *notes,
                                   *(f"> **test value check error** — {e}" for e in errors)) if x)
    tail = "run" + ("" if bullets or "mutation_timeout" in payload else " — nothing flagged")
    return (f"_{TITLE} (evidence):_\n\n{body}\n\n_{TITLE}: {tail}_" if body else f"_{TITLE}: {tail}_")
