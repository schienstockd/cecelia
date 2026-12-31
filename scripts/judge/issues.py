#!/usr/bin/env python3
"""The judge's side of GitHub: the labels, every `gh` call it may make, and what a public text may say.

`backlog.py` reads the one list of open issues and closes, labels and comments on them; `agent_found.py`
files them. Both go through `Gh`, which allows only the issue subcommands they need and GETs on this
repo's issues and pull requests (docs/archive/JUDGE_WORKFLOW_PLAN.md, D14). Texts reach `gh` on stdin
(`--body-file -`), never argv, except a close or reopen comment, which `safe` has checked.
"""
from __future__ import annotations

import importlib.util as _importlib_util
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import time
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import areas as _areas, public_text as _public_text  # noqa: E402
from cecelia.effectiveness.git_context import git_output, origin_slug  # noqa: E402
from cecelia.effectiveness.public_text import leaks  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_run_reviews = _load_sibling("run_reviews")

#: What the weekly judge filed until December 2026, one issue per bug of its record: `backlog.py` works them like the rest.
LEGACY_LABEL = "judge-bug"
AGENT_FOUND_LABEL = "agent-found"
#: Why an agent-found issue was let in (`agent_found.evidence`).
WRONG_RESULT_LABEL, HIT_LABEL = "wrong-result", "hit"
#: The maintainer's question to answer; real, but not worth a session; can't happen today.
DECIDE_LABEL, DECLINED_LABEL, GUARD_LABEL = "decide", "declined", "guard"
#: Closed into an older issue with the same cause, which is the one to read from then on.
DUPLICATE_LABEL = "duplicate"
#: What went wrong, whatever part of the app it is in: a `cause:` label's name → the definition verify sorts by. One fix session takes the
#: bugs of one cause together (`review.bundles`). An issue has at most one, and one that fits none has none.
CAUSES: dict[str, str] = {
    "out of date": "an input was redone, and a view, export or tool still shows the earlier result without saying so.",
    "wrong run named": "code gets wrong what a run wrote or read: its output's name, segmentation or kind, or which image it is on.",
    "left behind": "a result was deleted, renamed, replaced or came out empty, and its columns, QC or records are still there and get used.",
    "skipped image marked done": "a task left an image out, and the run record, chain or report has it as done.",
    "channel mislabelled": "a channel or marker shows by number, under an altered name or under another one's.",
    "wrong earlier settings": "a re-run or an automatic step takes over settings from the wrong earlier run, or ones that no longer fit.",
    "open screen not refreshed": "an open view misses a change made elsewhere: another page, a task or an agent.",
    "mixed camera and scanner": "an image with both camera and scanner channels is treated as if all were one of them.",
    "export differs from screen": "a saved picture, movie or file doesn't look like, or leaves out part of, what the screen shows.",
    "missing counted as data": "an empty border, or an image or cell with no value, goes into a number as if it were measured.",
}


def cause_label(cause: str) -> str:
    return f"cause: {cause}"


CAUSE_LABELS = {cause_label(c): c for c in CAUSES}


def shared_cause(labels: _t.Iterable[str]) -> str | None:
    """The `CAUSES` name an issue's labels give it."""
    return next((CAUSE_LABELS[x] for x in labels if x in CAUSE_LABELS), None)


#: Colours of the labels set here, each created on first use (`gh label create --force` is idempotent).
LABELS = {AGENT_FOUND_LABEL: "f9d0c4", WRONG_RESULT_LABEL: "b60205", HIT_LABEL: "e99695",
          DECIDE_LABEL: "fbca04", DECLINED_LABEL: "cfd3d7", GUARD_LABEL: "c5def5", DUPLICATE_LABEL: "cfd3d7", **dict.fromkeys(_areas.LABELS, "bfdadc"),
          **dict.fromkeys(CAUSE_LABELS, "d4c5f9")}
#: The gap before every write after the first (create, lock, label, comment, close …), as GitHub asks
#: of mutating calls: a create is two or three writes, so spacing only the creates ran ~2 a second.
WRITE_GAP_S = 1.0
_PAGE = 100


# ── gh, allowlisted ────────────────────────────────────────────────────────────────────────────

class GhRefused(RuntimeError):
    """A `gh` call outside the allowlist: the judge's token is the owner's, so this is what bounds it."""


#: GitHub's side failed (`HTTP 502`, `503`, …, or GraphQL's 5xx in words), or the network between did
#: (a TLS handshake or connection that timed out, was reset or refused, a dropped stream, `gh` itself
#: timing out).
_TRANSIENT = re.compile(r"HTTP 5\d\d|Something went wrong while executing your query|TLS handshake timeout"
                        r"|i/o timeout|connection (?:reset|refused)|unexpected EOF|timed out|Client\.Timeout"
                        r"|no such host|network is unreachable", re.I)
#: GitHub's secondary rate limit (HTTP 403 or 429 with this wording): it asks for a minute's wait.
_RATE_LIMITED = re.compile(r"secondary rate limit|HTTP 429", re.I)
RATE_LIMIT_GAP_S = 60.0


def transient(message: str) -> bool:
    """The same call can work a moment later (`_TRANSIENT`). Also what `auto_fix` retries its
    own `gh pr` calls on: a create there looks its result up before trying again."""
    return bool(_TRANSIENT.search(message) or _RATE_LIMITED.search(message))


def retry_gap(message: str) -> float:
    """How long to wait before trying a `transient` failure again: a minute on a rate limit, else
    `RETRY_GAP_S`. Every retry loop of the judge's `gh` calls waits this."""
    return RATE_LIMIT_GAP_S if _RATE_LIMITED.search(message) else RETRY_GAP_S


class GhError(RuntimeError):
    @property
    def transient(self) -> bool:
        return transient(str(self))


def unattended(*, dry: bool = False) -> "Gh":
    """The `Gh` of every step nobody answers for as it runs."""
    return Gh(repo_slug(), dry=dry)


#: Calls safe to repeat after a transient failure: reads, and writes that land the same state twice.
#: `issue create` and `issue comment` are not (a 502 can come back after GitHub did the write).
_IDEMPOTENT = {("issue", "edit"), ("issue", "close"), ("issue", "reopen"), ("issue", "lock"), ("issue", "pin"),
               ("label", "create")}
RETRIES = 2
RETRY_GAP_S = 10.0


_ALLOWED = {("issue", "create"), ("issue", "edit"), ("issue", "close"), ("issue", "reopen"),
            ("issue", "comment"), ("issue", "lock"), ("issue", "pin"), ("label", "create")}


def allowed(args: _t.Sequence[str], repo: str) -> bool:
    """D14: the issue subcommands the judge needs, `label create`, and a GET of `user`, this repo's
    issue list or one of its pull requests. No other `gh` call runs, whatever asks for it."""
    if tuple(args[:2]) in _ALLOWED:
        return True
    if args[:1] == ["api"] and len(args) == 2:   # a bare path is a GET; any flag (-X, -f, --input) is not
        path = args[1]
        return path == "user" or path.split("?")[0] == f"repos/{repo}/issues" \
            or re.fullmatch(rf"repos/{re.escape(repo)}/pulls/\d+", path) is not None
    return False


def _testing() -> bool:
    """Under pytest, or `python -m unittest` (`pixi run test-py`)."""
    ran = getattr(sys.modules.get("__main__"), "__spec__", None)
    return "PYTEST_CURRENT_TEST" in os.environ or bool(ran and ran.name.startswith("unittest"))


def _default_run(args: list[str], input: str | None) -> str:
    if _testing():   # a test that forgot its fake must not write to the real repo
        raise GhError("no real gh from a test")
    gh = shutil.which("gh") or "gh"
    try:
        proc = subprocess.run([gh, *args], cwd=str(_REPO), capture_output=True, text=True, encoding="utf-8",
                              input=input, timeout=120, check=False)
    except (OSError, subprocess.TimeoutExpired) as e:
        raise GhError(f"gh {' '.join(args[:2])} failed: {e}") from e
    if proc.returncode != 0:
        raise GhError(f"gh {' '.join(args[:2])} exited {proc.returncode}: {(proc.stderr or proc.stdout).strip()[-400:]}")
    return proc.stdout


class Gh:
    """Every `gh` call the judge makes about issues. `run(args, input)` does the call (a fake in tests); `dry`
    runs only the reads and collects the writes as `planned`."""

    def __init__(self, repo: str, run: _t.Callable[[list[str], str | None], str] | None = None, *, dry: bool = False,
                 sleep: _t.Callable[[float], None] = time.sleep):
        self.repo, self._run, self.dry, self.sleep = repo, run or _default_run, dry, sleep
        self.planned: list[tuple[list[str], str | None]] = []
        self._wrote = False

    def __call__(self, *args: str, input: str | None = None) -> str:
        args = list(args)
        if not allowed(args, self.repo):
            raise GhRefused(f"gh {' '.join(args[:3])} is not on the judge's allowlist")
        if args[0] != "api":
            args += ["--repo", self.repo]
        if self.dry and args[0] != "api":
            self.planned.append((args, input))
            return ""
        again = args[0] == "api" or tuple(args[:2]) in _IDEMPOTENT
        for attempt in range(RETRIES + 1):
            if args[0] != "api":
                if self._wrote:
                    self.sleep(WRITE_GAP_S)
                self._wrote = True
            try:
                return self._run(args, input)
            except GhError as e:
                if not (again and e.transient and attempt < RETRIES):
                    raise
                self.sleep(retry_gap(str(e)))
        raise AssertionError("unreachable")

    def login(self) -> str:
        return json.loads(self("api", "user"))["login"]

    def issues(self, owner: str, *, label: str | None = None, state: str = "all") -> list[dict]:
        """Every issue and pull request `owner` opened, as GitHub's REST list gives them (not search, which
        lags), each one's author checked again. A pull request has a `pull_request` field."""
        out: list[dict] = []
        page = 1
        while True:
            batch = json.loads(self("api", f"repos/{self.repo}/issues?creator={owner}&state={state}"
                                           + (f"&labels={label}" if label else "")
                                           + f"&per_page={_PAGE}&page={page}") or "[]")
            out += [i for i in batch if (i.get("user") or {}).get("login") == owner]
            if len(batch) < _PAGE:
                return out
            page += 1

    def pull(self, n: int) -> dict:
        return json.loads(self("api", f"repos/{self.repo}/pulls/{n}"))

    def label(self, n: int, *, add: _t.Sequence[str] = (), remove: _t.Sequence[str] = ()) -> None:
        for name in add:
            self("label", "create", name, "--color", LABELS[name], "--force")
        if add or remove:
            self("issue", "edit", str(n), *[a for x in add for a in ("--add-label", x)],
                 *[a for x in remove for a in ("--remove-label", x)])


def repo_slug(repo: pathlib.Path = _REPO) -> str:
    """`owner/name` from the `origin` remote (git, so no `gh` call is spent on it)."""
    slug = origin_slug(str(repo))
    if slug is None:
        raise GhError(f"origin {git_output('remote', 'get-url', 'origin', cwd=str(repo))!r} is not a GitHub repo")
    return slug


# ── what an issue says (D11) ───────────────────────────────────────────────────────────────────

def known_uids(projects: pathlib.Path | None = None) -> set[str]:
    """Project, set and image uids on this machine (`{projects}/{proj}/1/{uid}`): stripped from bodies."""
    return _public_text.known_uids(projects or _run_reviews.projects_dir())


def agent_error(b: dict) -> str:
    """An agent run's error by its form only (D11): the tool, the HTTP status, the repeat template."""
    m = re.match(r"HTTP (\d{3})", b.get("error") or "")
    return (f"`{b.get('tool') or '?'}` failed" + (f" with HTTP {m[1]}" if m else "")
            + (f": {b['template']}" if b.get("template") else "")
            + (f", in {b['runs']} separate runs" if (b.get("runs") or 0) > 1 else ""))


def safe(text: str, fallback: str, uids: _t.Collection[str] = ()) -> str:
    """A comment built partly from prose: `text`, or `fallback` if the backstop finds anything in it."""
    return fallback if leaks(text, uids) else text


def issue_url(repo: str, n: int) -> str:
    return f"https://github.com/{repo}/issues/{n}"
