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
- `commands`: what the messages tell the author to type: `recital`, `install_hooks`, and, when the project
  has them, `file_finding` (how a wrong result outside the change is filed) and `new_worktree`.
- `checks`: the project's own mechanical checks (`Check`), in the order the recital prints them.
- `push`: what a push refuses besides a merged branch and a big file (`Push`).
- `pull_requests`: how long a PR description may be and where a defect left unfixed may point (`PullRequests`).

An unknown key, reviewer or command is an error, so a typo can't switch something off unseen.
"""
from __future__ import annotations

import functools
import importlib
import json
import pathlib
import re
import sys
import typing as _t

from .git_context import checkout_root, main_checkout

FILE = "recital.json"
REVIEWERS = ("fanout", "convention", "result", "plan")


class SettingsError(RuntimeError):
    """`recital.json` can't be read, or says something the recital doesn't know."""


class Check(_t.NamedTuple):
    """One mechanical check of the project, run by the recital.

    `run` is `module:function`. It gets the diff, and by name those of `pr`, `commit`, `branch`, `settings`
    and `options` (the run's own, `recital.run_recital`) that it asks for; it returns its section, and logs
    its own `<name>_run` row when it wants to be counted. A check with `markers` raises findings, one
    `- **file:LINE** — … [**marker**]` bullet each: the recital gives each a slug starting with `slug` and
    logs it as `<name>_finding`, and the commit hook asks for its tag."""
    name: str
    title: str
    run: str
    slug: str = ""
    markers: tuple[str, ...] = ()
    beside_reviewers: bool = False   # slow: started first, in a thread of its own


class Push(_t.NamedTuple):
    """What the `pre-push` hook refuses. A file type is an ending; one that ends in `/` is a folder's."""
    raw_files: tuple[str, ...] = ()      # refused anywhere
    raw_files_are: str = "raw data"      # what the message calls them
    array_files: tuple[str, ...] = ()    # refused outside `array_folder`
    array_folder: str = ""
    no_size_limit: tuple[str, ...] = ()  # globs, such as the lockfiles
    file_check: str = ""                 # `module:function(path) -> why it is refused, or None`
    tests_folder: str = ""
    tests: tuple[str, ...] = ()          # `unittest` modules in `tests_folder`, standard library only


class PullRequests(_t.NamedTuple):
    """What the Bash guard asks of a PR description."""
    aim_words: int = 120
    max_words: int = 150
    rules: str = ""                      # where the project writes them down
    left_in: tuple[str, ...] = ()        # files that may hold work left for later
    left_rules: str = ""                 # what to do about a defect left unfixed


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
    checks: tuple[Check, ...] = ()
    push: Push = Push()
    pull_requests: PullRequests = PullRequests()


_COMMANDS = {"recital", "install_hooks", "file_finding", "new_worktree"}
#: The reviewers' slug prefix → the name their log rows start with. A check's own may not repeat one.
REVIEWER_SLUGS = {"fanout": "fanout_audit", "conv": "convention_check", "result": "result_review", "plan": "plan_review"}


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


#: A field's declared type → whether a JSON value fits, and the words for it.
_KINDS: dict[str, tuple[_t.Callable[[_t.Any], bool], str]] = {
    "str": (lambda v: isinstance(v, str) and bool(v), "be text"),
    "bool": (lambda v: isinstance(v, bool), "be true or false"),
    "int": (lambda v: isinstance(v, int) and not isinstance(v, bool) and v > 0, "be a number above 0"),
    "tuple[str, ...]": (lambda v: isinstance(v, list) and all(isinstance(x, str) and x for x in v), "be a list of text"),
    "dict[str, str]": (lambda v: isinstance(v, dict) and all(isinstance(x, str) and x for x in v.values()),
                       "map names to text"),
}
_T = _t.TypeVar("_T")


def _fill(cls: type[_T], raw: _t.Any, where: str) -> _T:
    """The JSON object `raw` as the named tuple `cls`, its keys and types checked against the fields."""
    if not isinstance(raw, dict):
        raise SettingsError(f"{where}: not an object")
    fields: dict[str, str] = cls.__annotations__
    if unknown := sorted(raw.keys() - fields.keys()):
        raise SettingsError(f"{where}: unknown key {', '.join(unknown)}; known: {', '.join(fields)}")
    out: dict[str, _t.Any] = {}
    for key, value in raw.items():
        kind = getattr(fields[key], "__forward_arg__", fields[key])
        if kind == "tuple[Check, ...]":
            if not isinstance(value, list):
                raise SettingsError(f"{where}: `{key}` has to be a list")
            out[key] = tuple(_fill(Check, v, f"{where}: `{key}` {i}") for i, v in enumerate(value, 1))
        elif kind in ("Push", "PullRequests"):
            out[key] = _fill({"Push": Push, "PullRequests": PullRequests}[kind], value, f"{where}: `{key}`")
        else:
            fits, words = _KINDS[kind]
            if not fits(value):
                raise SettingsError(f"{where}: `{key}` has to {words}")
            out[key] = tuple(value) if isinstance(value, list) else value
    if missing := [k for k in fields if k not in out and k not in cls._field_defaults]:
        raise SettingsError(f"{where}: missing {', '.join(missing)}")
    return cls(**out)


def parse(raw: _t.Any, where: str = FILE) -> Settings:
    """`raw` (the file's JSON) as `Settings`, or `SettingsError` saying what is wrong and where."""
    def bad(what: str) -> SettingsError:
        return SettingsError(f"{where}: {what}")

    said = _fill(Settings, raw, where)
    for key, given, known in (("reviewers", said.reviewers, set(REVIEWERS)), ("commands", said.commands, _COMMANDS)):
        if unknown := sorted(given.keys() - known):
            raise bad(f"unknown name in `{key}`: {', '.join(unknown)}; known: {', '.join(sorted(known))}")
    if missing := sorted({"recital", "install_hooks"} - said.commands.keys()):
        raise bad(f"missing in `commands`: {', '.join(missing)}")
    for reviewer, key in (("result", "result_paths"), ("plan", "plans")):
        if reviewer in said.reviewers and not getattr(said, key):
            raise bad(f"the `{reviewer}` reviewer needs `{key}`")
    names, slugs = set(REVIEWERS) | set(REVIEWER_SLUGS.values()), set(REVIEWER_SLUGS)
    for c in said.checks:
        if not re.fullmatch(r"[a-z][a-z_]*", c.name) or c.name in names:
            raise bad(f"check `{c.name}`: the name has to be lower-case letters and `_`, and its own")
        if bool(c.slug) != bool(c.markers):
            raise bad(f"check `{c.name}`: `slug` and `markers` go together")
        if c.slug and (not re.fullmatch(r"[a-z]+", c.slug) or c.slug in slugs):
            raise bad(f"check `{c.name}`: the slug has to be lower-case letters, and its own")
        names.add(c.name)
        slugs.add(c.slug)
    for what in (*(c.run for c in said.checks), said.push.file_check):
        if what and not re.fullmatch(r"[\w.]+:\w+", what):
            raise bad(f"`{what}` has to be `module:function`")
    if said.push.array_files and not said.push.array_folder:
        raise bad("`push`: `array_files` needs `array_folder`")
    if said.push.tests and not said.push.tests_folder:
        raise bad("`push`: `tests` needs `tests_folder`")
    return said


def declared_checks() -> tuple[Check, ...]:
    """The checks of the checkout the process is in, for what is built at import (the slug grammar, the log's
    event names). None when the file can't be read: whoever needs it then loads it and says why."""
    try:
        return load().checks
    except SettingsError:
        return ()


def function(spec: str, root: pathlib.Path | None = None) -> _t.Callable[..., _t.Any]:
    """`module:function` of the project at `root` (default: the one the process is in), or `SettingsError`."""
    here = checkout_root((pathlib.Path(root) if root else pathlib.Path.cwd()).resolve())
    if here:
        for folder in (here, *(here / p for p in load(here).python_path)):
            if str(folder) not in sys.path:
                sys.path.append(str(folder))   # last: a project's file can't stand in for one of the recital's
    module, _, name = spec.partition(":")
    try:
        return getattr(importlib.import_module(module), name)
    except (ImportError, AttributeError) as e:
        raise SettingsError(f"{FILE}: no `{spec}`: {e}") from e


def command(name: str, root: pathlib.Path | None = None) -> str:
    """What the author types, for a message, in backticks; "" when the project has no such command. A
    message must come out even when the file can't be read: it then says that."""
    try:
        said = load(root).commands.get(name)
        return f"`{said}`" if said else ""
    except SettingsError as e:
        return f"the `{name}` command ({e})"
