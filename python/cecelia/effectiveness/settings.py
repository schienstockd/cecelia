"""`recital.json` at a repository's root: what the recital and its hooks need to know about that
project, so their code names none (docs/todo/DEVTOOLS_SPLIT_PLAN.md, Decision 6).

JSON, because the hooks run on the system `python3` and reading TOML needs 3.11. The keys:

- `log`: the effectiveness log (`~` allowed). `CECELIA_EFFECTIVENESS_LOG` wins over it. The night's shell
  scripts (`cron_pass.sh`, `cron_night.sh`) can't read this file and name the same folder.
- `reviewers`: which reviewers run, each with the doc that holds its prompt. One left out is off, and
  the recital says so.
- `plans`: the glob of the parked plans the plan reviewer reads. Needed with `plan`.
- `result_paths`: globs (`*` matches across `/`) of the files that can change a result; a diff touching
  one runs the result review. `never_result_paths`: not a result path, even under a listed folder.
- `run_code`: how the result reviewer runs the project's code in its copy, in one or two sentences for
  its prompt. `{python}` becomes this Python.
- `python_path`: the folders on `PYTHONPATH` for that code.
- `linked_folders`: folders git doesn't hold (installed packages) that the copy links from the checkout.
- `reviewer_env`: environment variables set for a reviewer's turn.
- `commands`: what the messages tell the author to type: `recital`, `install_hooks`, and `file_finding`
  (how a wrong result outside the change is filed) when the project has one.

An unknown key or reviewer is an error, so a typo can't switch something off unseen.
"""
from __future__ import annotations

import functools
import json
import pathlib
import typing as _t

from .git_context import checkout_root, main_checkout

FILE = "recital.json"
REVIEWERS = ("fanout", "convention", "result", "plan")


class SettingsError(RuntimeError):
    """`recital.json` can't be read, or says something the recital doesn't know."""


class Settings(_t.NamedTuple):
    """`recital.json`, checked. The module docstring says what each field is."""
    log: str
    reviewers: dict[str, str]
    commands: dict[str, str]
    plans: str = ""
    result_paths: tuple[str, ...] = ()
    never_result_paths: tuple[str, ...] = ()
    run_code: str = ""
    python_path: tuple[str, ...] = ()
    linked_folders: tuple[str, ...] = ()
    reviewer_env: dict[str, str] = {}


_COMMANDS = {"recital", "install_hooks", "file_finding"}


def load(root: pathlib.Path | None = None, *, strict: bool = False) -> Settings:
    """The settings of the checkout at `root` (default: the one the process is in), else those of the
    checkout this module is in: the log's readers (console, status line) run from any folder.

    In a worktree of this module's own clone it is the module's own file, whatever the worktree holds: the
    Bash guard runs the main checkout's code there, and a branch's newer file has keys that code doesn't know.

    `strict`: another project's checkout without the file is an error, so a project that isn't set up
    never gets this one's prompts and log, and so is a prompt doc that isn't there: a reviewer without
    its instructions would still answer."""
    here = checkout_root((pathlib.Path(root) if root else pathlib.Path.cwd()).resolve())
    # By the file, not `.git`: the test value check and the result review run code in copies without one.
    own = next((d for d in pathlib.Path(__file__).resolve().parents if (d / FILE).is_file()), None)
    if own and (here in (None, own) or _clone(here) == _clone(own)):
        path = own / FILE
    elif here and (here / FILE).is_file():
        path = here / FILE
    elif own and not strict:
        path = own / FILE
    else:
        raise SettingsError(f"no `{FILE}` in {here}" if here else f"no `{FILE}` at the repository's root")
    try:
        said = _read(path, path.stat().st_mtime_ns)
    except OSError as e:
        raise SettingsError(f"{path}: {e}") from e
    at = here or path.parent   # where a reviewer runs, so where it reads its prompt
    if strict and (gone := [d for d in said.reviewers.values() if not (at / d).is_file()]):
        raise SettingsError(f"{path}: no such prompt in {at}: {', '.join(gone)}")
    return said


@functools.lru_cache(maxsize=64)
def _clone(checkout: pathlib.Path) -> pathlib.Path:
    """What every worktree of one clone shares: its main checkout (`checkout` itself outside git)."""
    return main_checkout(str(checkout)) or checkout


@functools.lru_cache(maxsize=8)
def _read(path: pathlib.Path, _mtime: int) -> Settings:
    try:
        raw = json.loads(path.read_text(encoding="utf-8"))
    except ValueError as e:
        raise SettingsError(f"{path} isn't valid JSON: {e}") from e
    return parse(raw, str(path))


def parse(raw: _t.Any, where: str = FILE) -> Settings:
    """`raw` (the file's JSON) as `Settings`, or `SettingsError` saying what is wrong and where."""
    def bad(what: str) -> SettingsError:
        return SettingsError(f"{where}: {what}")

    if not isinstance(raw, dict):
        raise bad("not an object")
    if unknown := sorted(raw.keys() - set(Settings._fields)):
        raise bad(f"unknown key {', '.join(unknown)}; known: {', '.join(Settings._fields)}")
    out: dict[str, _t.Any] = {}
    for key, value in raw.items():
        if key in ("reviewers", "commands", "reviewer_env"):
            if not isinstance(value, dict) or not all(isinstance(v, str) and v for v in value.values()):
                raise bad(f"`{key}` has to map names to text")
            out[key] = value
        elif key in ("result_paths", "never_result_paths", "python_path", "linked_folders"):
            if not isinstance(value, list) or not all(isinstance(v, str) and v for v in value):
                raise bad(f"`{key}` has to be a list of text")
            out[key] = tuple(value)
        elif isinstance(value, str) and value:
            out[key] = value
        else:
            raise bad(f"`{key}` has to be text")
    if missing := [k for k in ("log", "reviewers", "commands") if k not in out]:
        raise bad(f"missing {', '.join(missing)}")
    for key, known in (("reviewers", set(REVIEWERS)), ("commands", _COMMANDS)):
        if unknown := sorted(out[key].keys() - known):
            raise bad(f"unknown name in `{key}`: {', '.join(unknown)}; known: {', '.join(sorted(known))}")
    if missing := sorted({"recital", "install_hooks"} - out["commands"].keys()):
        raise bad(f"missing in `commands`: {', '.join(missing)}")
    for reviewer, key in (("result", "result_paths"), ("plan", "plans")):
        if reviewer in out["reviewers"] and not out.get(key):
            raise bad(f"the `{reviewer}` reviewer needs `{key}`")
    return Settings(**out)


def command(name: str, root: pathlib.Path | None = None) -> str:
    """What the author types, for a message, in backticks; "" when the project has no such command. A
    message must come out even when the file can't be read: it then says that."""
    try:
        said = load(root).commands.get(name)
        return f"`{said}`" if said else ""
    except SettingsError as e:
        return f"the `{name}` command ({e})"
