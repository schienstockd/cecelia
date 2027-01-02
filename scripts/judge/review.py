#!/usr/bin/env python3
"""The maintainer's queue for the judge's issues, in the terminal: answer the questions, then work the rest.

The list is GitHub's open issues (`backlog.py`). First the ones verify has a question about (`decide`): follow the
agent's recommendation, answer it in your own words (a session follows yours instead), or `wont_fix`, which closes
the issue. Then the rest of the work: `fix now` starts an interactive Claude Code session where the owner starts
sessions (the folder holding the checkouts), briefed on that bug and told to make its own worktree; the queue
resumes when it exits. Bugs in one area come as one bundle (`bundles`): `fix now` briefs one session on all
of them, `one by one` splits it back into single cards. Each answer is written to its issue at once; an undo takes
it back.

Before them, the fixture cuts staged for `test-data/NEEDS.toml` (`fixture_requests.py`):
`accept` moves one into this checkout's `test-data/` (`fixture_accept.py`; you commit it: it is lab
data), `discard` drops it and the next `pixi run judge-fixtures -- --cut` cuts the next candidate.

`--auto` works the bugs verify called `fix` without the owner, one sandboxed session per bundle,
each ending in a PR, which GitHub merges on its own once green unless it is one for the maintainer to read (`auto_fix.merges_itself`).

Usage:
    pixi run judge-review                       # the open issues
    pixi run judge-review --auto --dry-run      # the briefs it would send
    pixi run judge-review --auto [--limit 3]    # work every `fix` bug (or the first 3 sessions)
    pixi run judge-review --auto --until EPOCH  # no new session after EPOCH (the night's deadline)
    pixi run judge-review --auto --detach       # in the background: closing the terminal doesn't stop it
"""
from __future__ import annotations

import argparse
import collections
import datetime as _dt
import importlib.util as _importlib_util
import json
import os
import pathlib
import re
import subprocess
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import auto_run, git_context, read_events  # noqa: E402
from cecelia.effectiveness.claude_cli import RateLimited, limit_exit, resolve_claude_bin  # noqa: E402
# one look with `pixi run recital-console`: its divider, hanging-indent wrap and the shared palette
from cecelia.effectiveness.console import (  # noqa: E402
    _BOLD, _DIM, ENTER_ALT_SCREEN, FRAME_START, LEAVE_ALT_SCREEN, LEFT, RESIZE, RIGHT, _col, _hr, _terminal_size,
    _wrap_desc, overwrite_frame,
    poll_key, scroll_step, scroll_window)
from cecelia.effectiveness.palette import (  # noqa: E402
    BLUE, GREY, ORANGE, REDDISH_PURPLE, SKY_BLUE, VERMILLION, YELLOW)
from cecelia.utils.github_text import show_tags  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_issues = _load_sibling("issues")
_backlog = _load_sibling("backlog")
_verify = _load_sibling("verify")
_fixture_requests = _load_sibling("fixture_requests")

#: queue item kind → {key the owner presses: (what it does, value)}. `decide` items are the questions; `work`
#: items the rest of the open bugs; a `bundle` is work items one session takes together. `answer` acts on the
#: issues (`answer_bugs`), `session` starts a fix session.
#: `s` (one by one) does nothing: it splits the bundle for this session.
ANSWERS: dict[str, dict[str, tuple[str, str] | None]] = {
    "decide": {"w": ("answer", "wont_fix"), "o": ("answer", "open"), "a": ("answer", "open")},
    "work": {"f": ("session", "fix"), "w": ("answer", "wont_fix")},
    "bundle": {"f": ("session", "fix"), "s": None},
    # the bugs an --auto session called `not_real` (`settle`): one won't-fix closes them all
    "agreed": {"w": ("answer", "wont_fix"), "s": None},
    # a staged fixture cut: acts on files (`fixture_accept.py`)
    "cut": {"y": None, "d": None},
}
_CONTROL = {"n": "skip", "z": "undo", "q": "quit"}


def _now() -> str:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")


def _append_jsonl(path: pathlib.Path, row: dict) -> None:
    """One row, flushed to disk: the owner's logs are append-only."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a", encoding="utf-8") as fh:
        fh.write(json.dumps(row, ensure_ascii=False) + "\n")
        fh.flush()
        os.fsync(fh.fileno())


def answer_bugs(gh: "_issues.Gh", bugs: _t.Sequence[dict], value: str, note: str | None = None,
                state: pathlib.Path | None = None) -> _t.Callable[[], None]:
    """The owner's answer, on each issue and in the list this session holds: `wont_fix` closes it as declined;
    `open` takes the question off, with `note` as the answer a session follows. Returns the undo."""
    undo = [dict(b) for b in bugs]
    uids = _issues.known_uids()
    for b in bugs:
        n = b["number"]
        if value == "wont_fix":
            _backlog.close(gh, n, done=False, why="Closed as won't fix by the maintainer.",
                           label=None if b["own"] else _issues.DECLINED_LABEL)
            b["status"] = "closed"
        else:
            said = f"The maintainer's answer: {show_tags(_backlog.defuse(note, uids))}" if note else \
                "The maintainer's answer: go with the recommendation."
            gh("issue", "comment", str(n), "--body-file", "-",
               input=_issues.safe(said, "The maintainer answered; the answer is in the local list.", uids) + "\n")
            gh.label(n, remove=[_issues.DECIDE_LABEL] if _issues.DECIDE_LABEL in b["labels"] else [])
            _backlog.remember(n, state, answered=True, owner_answer=note)
            b.update(asked=False, answered=True, **({"owner_answer": note} if note else {}))

    def back() -> None:
        for b, was in zip(bugs, undo):
            n = b["number"]
            if value == "wont_fix":
                gh("issue", "reopen", str(n))
                gh.label(n, remove=[] if b["own"] else [_issues.DECLINED_LABEL])
            else:
                gh.label(n, add=[_issues.DECIDE_LABEL])
                _backlog.remember(n, state, answered=None, owner_answer=was.get("owner_answer"))
            b.clear()
            b.update(was)
    return back


def _fixture_accept():
    """`scripts/fixture_accept.py`, loaded on first use (it puts `scripts/` on the path)."""
    spec = _importlib_util.spec_from_file_location("_judge_fixture_accept", _REPO / "scripts" / "fixture_accept.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def cut_items(test_data: pathlib.Path | None = None, root: pathlib.Path | None = None) -> list[dict]:
    """One item per open fixture request with a staged cut waiting (`fixture_requests.stage_cuts`). Read
    live, not from the record: the record says only how many, and an accept or discard ends it at once."""
    try:
        requests = _fixture_requests.open_requests(test_data or _REPO / "test-data")
    except OSError:
        return []
    return [{"kind": "cut", "ref": rid} for rid in sorted(requests)
            if _fixture_requests.staged(rid, root) is not None]


def describe_cut(rid: str, *, test_data: pathlib.Path | None = None, root: pathlib.Path | None = None,
                 width: int = 100, use_colour: bool = True) -> list[str]:
    """The card for a staged cut: what the request is for, where the cut came from, what to check."""
    test_data = test_data or _REPO / "test-data"
    r = _fixture_requests.open_requests(test_data).get(rid) or {}
    c = _fixture_requests.staged(rid, root) or {}
    out = [f"  {_col(ORANGE, 'fixture cut', use_colour=use_colour)}  {_col(_BOLD, rid, use_colour=use_colour)}"]
    texts = {"Needed for": r.get("why"),
             "Waiting on it": "; ".join(r.get("waiting", [])) or None,
             "The cut": (f"{c.get('cells')} cells from `{c.get('source_project')}` image `{c.get('uid')}`"
                         + (" (a crop " + " × ".join(f"{hi - lo} {ax}" for ax, (lo, hi) in c["box"].items()) + ")"
                            if c.get("box") else "") + f". Properties: {', '.join(c.get('properties', []))}. "
                         f"Open the source image in Cecelia to look at it; the cut is in `{c.get('dir')}`."),
             "Check by eye": (f"it has {', '.join(c['confirm'])}: no file shows that, so accept confirms it."
                              if c.get("confirm") else None),
             "Accept": (f"copies it into `{test_data}` and marks the request met. Nothing is committed: "
                        "it is lab data and the repo is public, so commit it yourself.")}
    colours = {"Needed for": BLUE, "Waiting on it": GREY, "The cut": BLUE, "Check by eye": YELLOW, "Accept": SKY_BLUE}
    for label, text in texts.items():
        if text:
            out += ["", "  " + _col(colours[label], label, use_colour=use_colour)]
            out += _paragraph(text, width=width, use_colour=use_colour)
    return out


def act_on_cut(rid: str, key: str, *, test_data: pathlib.Path | None = None,
               root: pathlib.Path | None = None) -> str | None:
    """`y` accepts the staged cut, `d` discards it. None when done, else why it wasn't."""
    acc = _fixture_accept()
    if key == "d":
        acc.discard(rid, root=root)
        return None
    c = _fixture_requests.staged(rid, root) or {}
    try:
        acc.accept(rid, confirm=tuple(c.get("confirm", [])), test_data=test_data or _REPO / "test-data", root=root)
    except SystemExit as e:   # its refusals are messages for the owner
        return str(e)
    return None


def items_of(record: dict) -> list[dict]:
    """The whole queue: the questions, then the rest of the open bugs."""
    live = [b for b in record.get("bugs", []) if b["status"] == "open"]
    return ([{"kind": "decide", "ref": b["id"]} for b in live if b["asked"]]
            + [{"kind": "work", "ref": b["id"]} for b in live if not b["asked"]])


def pending(record: dict) -> list[dict]:
    """The queue's items still to do: not a bug someone has in hand (`backlog.load`)."""
    by_id = {b["id"]: b for b in record.get("bugs", [])}
    return [it for it in items_of(record) if not (it["kind"] == "work" and by_id[it["ref"]].get("in_hand"))]


#: Most bugs one fix session takes. Smaller than `verify.GROUP_MAX` (8), which stays the cap for verify
#: agents: those cost $0.20-0.75 and either answer or don't, while a fix session has to carry every bug
#: of its bundle through one recital. Measured over `auto_fix.jsonl` since 1 Dec, the share of fix
#: sessions that strand a worktree instead of opening a PR climbs with the bundle: 16% at 1-3 bugs, 29%
#: at 4-5, 55% at 6-8. Bundles of 4-5 still reach a PR 71% of the time, so the cut is above them.
FIX_GROUP_MAX = 5


def _capped(groups: _t.Iterable[_t.Sequence[dict]], most: int) -> _t.Iterator[list[dict]]:
    """`groups` re-split so none is longer than `most`. `verify.groups` caps at its own `GROUP_MAX`, which is
    larger, so a group of one file's bugs can arrive whole and overrun a fix bundle on its own."""
    for g in groups:
        for i in range(0, len(g), most):
            yield list(g[i:i + most])


def bundles(record: dict, items: _t.Sequence[dict], apart: _t.Collection[str] = ()) -> list[dict]:
    """`items` with work items joined into one `bundle` per fix session: bugs of one cause (`issues.CAUSES`)
    when it has two or more, wherever they are in the app; then those of one area (`areas.issue_area`), at most
    `FIX_GROUP_MAX`, those on one file side by side; in no area, only those that share a file. Bugs whose fix
    waits for the owner (not `backlog.merges_alone`, or in a file `kept_for_owner` names) go in bundles of their own, so their PR holds up no other fix.
    A bundle sits where its first bug was and keeps the work list's order inside; `apart` (bug ids the
    owner split) stay single."""
    by_id = {b["id"]: b for b in record.get("bugs", [])}
    order = [by_id[it["ref"]] for it in items if it["kind"] == "work" and it["ref"] not in apart]
    taken: list[list[dict]] = []
    room: dict[tuple, list[dict]] = {}   # (area, merges alone) → the bundle that still takes more
    waits = {b["id"]: not _backlog.merges_alone(b) or b["file"] not in (None, _backlog._record.NO_FILE)
             and bool(_backlog.kept_for_owner([b["file"]])) for b in order}
    for alone in (True, False):
        rest = [b for b in order if waits[b["id"]] is not alone]
        for cause in _backlog._issues.CAUSES:
            same = [b for b in rest if b.get("shared_cause") == cause]
            if len(same) > 1:
                taken += [same[i:i + FIX_GROUP_MAX] for i in range(0, len(same), FIX_GROUP_MAX)]
                rest = [b for b in rest if b not in same]
        for g in _capped(_verify.groups(rest), FIX_GROUP_MAX):
            area = next((b["area"] for b in g if b["area"] != _backlog._issues._areas.OTHER), None)
            had = room.get((area, alone)) if area else None
            if had is None or len(had) + len(g) > FIX_GROUP_MAX:
                had = []
                taken.append(had)
                if area:
                    room[area, alone] = had
            had += g
    place = {b["id"]: n for n, b in enumerate(order)}
    members = {b["id"]: sorted((x["id"] for x in g), key=place.get) for g in taken for b in g}
    out: list[dict] = []
    for it in items:
        refs = members.get(it["ref"], [it["ref"]]) if it["kind"] == "work" else [it["ref"]]
        if refs[0] != it["ref"]:
            continue   # in a bundle already placed
        out.append({"kind": "bundle", "ref": refs[0], "refs": refs} if len(refs) > 1 else it)
    return out


def area_lines(bugs: _t.Sequence[dict]) -> list[str]:
    """One line per area with open bugs, the fullest first: how many, and how many are wrong results."""
    n = collections.Counter(b["area"] for b in bugs)
    wrong = collections.Counter(b["area"] for b in bugs if _backlog.wrong(b))
    return [f"  {area}: {k}" + (f", {wrong[area]} wrong result{'s' * (wrong[area] > 1)}" if wrong[area] else "")
            for area, k in sorted(n.items(), key=lambda kv: (-kv[1], kv[0]))]


def settle(record: dict, items: _t.Sequence[dict], apart: _t.Collection[str] = ()) -> list[dict]:
    """`items` with every bug an `--auto` session called `not_real` as one `agreed` card where the first one was,
    so one won't-fix answers them all; `apart` (the owner split it) stay single."""
    tried = record.get("tried") or {}
    keys = {b["id"]: b["key"] for b in record.get("bugs", [])}
    agreed = [it["ref"] for it in items if it["kind"] == "work" and it["ref"] not in apart
              and (tried.get(keys[it["ref"]]) or {}).get("outcome") == "not_real"]
    return [{"kind": "agreed", "ref": agreed[0], "refs": agreed} if it["kind"] == "work" and it["ref"] == agreed[0] else it
            for it in items if not (it["kind"] == "work" and it["ref"] in agreed[1:])] if agreed else list(items)


def waits_at_pr(row: dict) -> bool:
    """A `left` row whose open PR a later run goes on from: its CI couldn't run (`ci-infra`), or a follow-up was cut
    off (`limit`, not `resumed` yet)."""
    return row.get("outcome") == "left" and (row.get("stage") == "ci-infra"
                                             or row.get("stage") == "limit" and not row.get("resumed"))


def queued_for_auto(record: dict) -> set[str]:
    """Bug ids the nights still have in hand, so a card would only ask the owner to start what the nightly window
    does anyway: every bug `auto_items` takes, every one that waits for verify, every bug whose PR waits on a CI
    re-check (`auto_fix.recheck_infra`, stage `ci-infra`), and every bug cut off at its PR, which
    the next run goes on from (`auto_fix.resume_at_pr`, stage `limit`, not `resumed` yet). One `--auto` gave up on
    (`left`, `not_real`, out of attempts) isn't here: that is the owner's card."""
    tried = record.get("tried") or {}
    queued = {r for it in auto_items(record) for r in it.get("refs") or [it["ref"]]}
    for b in record.get("bugs", []):
        row = tried.get(b["key"]) or {}
        if waits_at_pr(row):
            queued.add(b["id"])
        elif not b.get("verify") and not b["asked"] and not b["own"] and not b.get("stranded"):
            queued.add(b["id"])
    return queued


def _origin(bug: dict) -> str:
    """Where a bug came from: its issue, and the agent runs that hit it."""
    n = f"issue #{bug['number']}"
    if bug.get("review"):
        return (f"{n}: marked bad (cause {bug.get('cause')}) by the reviewer of agent run {bug.get('run') or '?'}, "
                f"Blackboard entry `{bug.get('entry')}` in project `{bug.get('project')}`")
    if bug.get("log_key"):
        return f"{n}: hit in {bug.get('runs') or 1} agent run(s)"
    return n + (", the maintainer's own" if bug["own"] else "")


def _bug_lines(bug: dict) -> list[str]:
    """What a fix brief says about one bug: where, the issue's text, what verify found, the answer to follow."""
    v = bug.get("verify") or {}
    lines = [f"Where: `{_record.bug_location(bug)}`, {_origin(bug)}.", f"Finding: {bug['desc']}"]
    if cause := bug.get("shared_cause"):
        lines.append(f"Cause: {cause}. {_backlog._issues.CAUSES[cause]}")
    if v:
        lines.append(f"Verified ({v.get('verdict')}): {v.get('effect', '')}")
    if bug.get("owner_only"):
        lines.append("A review reproduced a wrong result here, so only I close it.")
    if bug.get("owner_answer"):
        lines.append(f"My answer, which decides the fix over the agent's recommendation: {bug['owner_answer']}")
    elif v.get("recommendation"):
        lines.append(f"Recommendation: {v['recommendation']}")
    if v.get("evidence"):
        lines.append(f"Evidence: {v['evidence']}")
    if _backlog._agent_found.ALSO.search(bug["desc"]):
        lines.append("It lists more places (`Also:`): `fixed` only when each one is, else `left` with which aren't.")
    return lines


#: What a fix brief says of several bugs in one session.
SHARED = ("They share a cause, a file or an area of the code: look first for a cause they share, and fix that once: with the helper "
          "the correct places already use, when there is one, and a test that fails for a new place that skips it.")

#: How a fix brief names the list.
LIST = "the judge's list of open issues"


def _worktree_line(name: str) -> str:
    main = main_checkout()
    return (f"work in your own worktree: from `{main}`, run `pixi run bootstrap-worktree {name}` and work in "
            f"the worktree it creates, never in `{main}` itself.")


def auto_tree(bug: dict, tried: _t.Mapping[str, dict] | None = None) -> pathlib.Path | None:
    """The worktree an `--auto` session stopped in with its work staged for this bug, while it exists."""
    tree = ((_backlog.read_auto() if tried is None else tried).get(bug["key"]) or {}).get("tree")
    return pathlib.Path(tree) if tree and pathlib.Path(tree).is_dir() else None


#: How far a stopped `--auto` session's work got (`auto_fix.jsonl` `stage`), as the `[f]` brief says it.
_STAGED = {"staged": "was stopped before its commit; its changes are staged there (`git diff --cached`)",
           "committed": "committed its work there but the push failed (`git log origin/main..HEAD`)",
           "pushed": "committed and pushed its branch, but opening the PR failed: the PR is all that is missing",
           "pr": "opened its PR, but was stopped there: CI still red, main still conflicting, or a step of a "
                 "follow-up fix failed",
           "recital": "was stopped in its recital rounds, its changes uncommitted there (`git diff HEAD`); the next "
                      "`--auto` run goes on from them",
           "ci-infra": "opened its PR, whose CI couldn't run (GitHub's storage failed, no test ran); the next "
                       "`--auto` run re-checks it",
           "limit": "opened its PR, then the usage limit, its cap, the limit of recital rounds or a failed call cut off a follow-up (a CI fix or a recital round); "
                    "anything it changed since is uncommitted there (`git status`)"}


def _staged_line(tree: pathlib.Path, bugs: _t.Sequence[dict]) -> str:
    row = _backlog.read_auto().get(bugs[0]["key"]) or {}
    return (f"An unattended `judge-review --auto` session already worked this in `{tree}` and "
            f"{_STAGED.get(row.get('stage'), _STAGED['staged'])}."
            + (f" Its PR: {row['pr_url']} (`gh pr checks` shows its checks)." if row.get("pr_url") else "")
            + f" What it said: {row.get('reason', '')} Work in "
            "that worktree, not a new one: read its work first, keep what is right, and finish or correct the rest.")


def fix_brief(record: dict, bug: dict) -> str:
    """The opening prompt of a fix session: the bug, what verify found, and how to work it."""
    lines = [f"Work bug {bug['id']} from {LIST}.", "", *_bug_lines(bug), "",
             "This brief is the whole task: don't read the issue. Start the PR's description with "
             f"`- Fixes #{bug['number']}: **fixed** — <what now works, in one sentence>`: merging it closes the issue."]
    tree = auto_tree(bug)
    where = _staged_line(tree, [bug]) if tree else _worktree_line("fix-" + bug["key"])
    lines += ["", "Confirm it on origin/main first. If it isn't real, say so and stop; I'll answer it won't-fix. "
              f"Otherwise {where} Fix it there, including every sibling call site "
              "with the same shape, add a test that fails without the fix, "
              "run the matching tests, `pixi run test-ratchets` and recital. Ask before committing, as usual."]
    return "\n".join(lines)


def bundle_brief(record: dict, bugs: _t.Sequence[dict]) -> str:
    """The opening prompt of one fix session for a bundle: every bug's brief, then how to work them
    together."""
    lines = [f"Work these {len(bugs)} bugs from {LIST} in one session. {SHARED}"]
    for b in bugs:
        lines += ["", f"## {b['id']}", *_bug_lines(b)]
    tree = next(filter(None, map(auto_tree, bugs)), None)
    where = _staged_line(tree, bugs) if tree else _worktree_line("fix-bundle-" + bugs[0]["key"])
    lines += ["", "Confirm each on origin/main first. One that isn't real: say so and leave it; I'll answer it "
              f"won't-fix. Then {where} Fix the real ones there, "
              "including every sibling call site with the same shape, add a test per fix that fails without it, "
              "run the matching tests, `pixi run test-ratchets` and recital. This brief is the whole task: don't read the "
              "issues. Start the PR's description with one line for each bug it fixes, `- Fixes #N: **fixed** — <what now works, in one "
              "sentence>`, and none for the others: "
              "merging it closes those issues. "
              "End by listing which you fixed and which you left, and why. Ask before committing, as usual."]
    return "\n".join(lines)


#: Sessions `--auto` spends on a bug before leaving it to the owner.
AUTO_ATTEMPTS = 2
#: Times a later run goes on in the worktree of a fix stopped in its recital rounds (`stopped`), then it is the
#: owner's.
MAX_RESUMES = 2


def append_auto(row: dict, path: pathlib.Path | None = None) -> None:
    _append_jsonl(path or _backlog.auto_path(), {"ts": _now(), **row})


def given_up(row: dict) -> bool:
    """An `--auto` outcome no further unattended session follows: `not_real`, `left`, `fixed` in a PR that was
    closed unmerged (`backlog.load` drops a merged one), or failed `AUTO_ATTEMPTS` times."""
    return (row.get("outcome") in ("not_real", "left", "fixed")
            or row.get("outcome") == "failed" and row.get("attempt", 1) >= AUTO_ATTEMPTS)


def stopped(record: dict) -> list[dict]:
    """The bundles whose fix is done but was cut off in its recital rounds by its cap, their limit, the usage limit or a failed call, or after
    them by its tags (stage `recital`), as items with their worktree (`tree`), which `auto_fix.resume_one` goes on in. Not after
    `MAX_RESUMES`, without the worktree, or with one of its bugs in someone's hand."""
    tried, open_ = record.get("tried") or {}, {b["key"]: b for b in record.get("bugs", []) if b["status"] == "open"}
    by_tree: dict[str, list[dict]] = {}
    for key, b in open_.items():   # in their order, the most important first
        if tried.get(key, {}).get("outcome") == "left" and (tree := auto_tree(b, tried)):
            by_tree.setdefault(str(tree), []).append({**tried[key], "key": key})
    return [{"kind": "bundle" if len(rows) > 1 else "work", "ref": open_[rows[0]["key"]]["id"], "tree": tree,
             **({"refs": [open_[r["key"]]["id"] for r in rows]} if len(rows) > 1 else {})}
            for tree, rows in by_tree.items()
            if any(r.get("stage") == "recital" for r in rows)
            and all(r.get("resumes", 0) < MAX_RESUMES for r in rows)
            and not any(open_[r["key"]].get("in_hand") or open_[r["key"]].get("pr") for r in rows)]


def auto_items(record: dict) -> list[dict]:
    """The work `--auto` may take: first the fixes to finish (`stopped`), then bundled, the most important first
    (`backlog.rank`): every bug verify called `fix`,
    and every `decide` the owner answered (its brief carries the answer, else the recommendation), that nobody has
    in hand and no earlier unattended session gave up on (`given_up`: its card says why)."""
    tried = record.get("tried") or {}
    work = [{"kind": "work", "ref": b["id"]} for b in record.get("bugs", [])
            if b["status"] == "open" and b.get("verify") and not b["asked"] and not b.get("in_hand") and not b.get("pr")
            and (b["verify"]["verdict"] == "fix" or b["answered"]) and not given_up(tried.get(b["key"]) or {})]
    return stopped(record) + bundles(record, work)


def queue_size(record: dict | None = None) -> int:
    """How many sessions `--auto` would find on the list now: what the night's summary reports beside the
    sessions it ran (`night.summarise`), and what verify waits behind."""
    return len(auto_items(_backlog.load() if record is None else record))


def main_checkout(repo: pathlib.Path = _REPO) -> pathlib.Path:
    return git_context.main_checkout(str(repo)) or repo


def workspace(repo: pathlib.Path = _REPO) -> pathlib.Path:
    """Where the owner starts sessions: the folder holding the main checkout and its sibling
    worktrees (`~/cc-workspace/cecelia`). A fix session starts here and makes its own worktree."""
    return main_checkout(repo).parent


def default_launch(prompt: str, cwd: pathlib.Path) -> str | None:
    """An interactive `claude` in `cwd` opening on `prompt`; returns once the owner exits it.
    None when it ran, else why it couldn't start."""
    claude = resolve_claude_bin()
    if not claude:
        return "claude CLI not on PATH"
    try:
        subprocess.run([claude, prompt], cwd=str(cwd), check=False)
    except OSError as e:
        return f"claude failed to start: {e}"
    return None


# ── the terminal queue ─────────────────────────────────────────────────────────────────────────

#: How each answer reads on the prompt and after it, and its colour. Following the recommendation
#: is sky blue against won't-fix's vermillion, not green (lost to red-green colour blindness).
_LABELS = {"w": ("won't fix", VERMILLION), "o": ("follow recommendation", SKY_BLUE), "a": ("answer", REDDISH_PURPLE),
           "f": ("fix now", BLUE), "s": ("one by one", GREY),
           "y": ("accept", SKY_BLUE), "d": ("discard", VERMILLION)}
_VERDICT_COLOUR = {"decide": ORANGE, "fix": VERMILLION, "guard": YELLOW, "fixed": SKY_BLUE, "dismiss": GREY}
#: Section label → colour, in the order they are shown; a card shows the ones it has text for.
_SECTIONS = (("Question", BLUE), ("Bug", BLUE), ("Verified", ORANGE), ("Auto-fix", BLUE),
             ("Your answer", REDDISH_PURPLE), ("Recommendation", SKY_BLUE), ("Live once", YELLOW),
             ("Evidence", GREY))
_MAX_WIDTH = 100   # the recital console's wrap target
#: `file.ext:12`, `file.ext:12-16,40`, and a bare `:368` that continues the previous file.
_REF = re.compile(r"(?<![\w/])(?:[\w./-]+\.\w+)?:\d+(?:[-,:]\s?:?\d+)*")
_CODE = re.compile(r"`[^`\n]+`")
#: A sentence ends at `. ` (evidence sentences often open on a path, `app.py:26 …`). `app.py:26`
#: itself has no space, so it stays whole; `e.g.` / `i.e.` and a `;` inside a reference list are not ends.
_SENTENCE = re.compile(r"(?<!\be\.g\.)(?<!\bi\.e\.)(?<=\.)\s+(?=[\w`(<])")


def _highlight(line: str, *, use_colour: bool) -> str:
    """Code spans in yellow, `file:line` references in sky blue: the two things a reader hunts for."""
    if not use_colour:
        return line
    line = _CODE.sub(lambda m: _col(YELLOW, m.group(), use_colour=True), line)
    return _REF.sub(lambda m: _col(SKY_BLUE, m.group(), use_colour=True), line)


def _paragraph(text: str, *, width: int, use_colour: bool, bullets: bool = False) -> list[str]:
    """Wrapped with a hanging indent; `bullets` puts each sentence on its own `•` line (evidence is a
    list of facts, not prose)."""
    parts = [p.strip() for p in _SENTENCE.split(" ".join(text.split()))] if bullets else [text]
    out = []
    for part in filter(None, parts):
        # wrap and highlight plain text, then colour the bullet: highlighting after an escape code
        # is in the line would read its `0m` as the start of a file name
        first, indent = ("    • ", "      ") if bullets else ("    ", "    ")
        wrapped = [_highlight(ln, use_colour=use_colour) for ln in
                   _wrap_desc(part, width=width, indent=indent, first_prefix=first).splitlines()]
        if bullets and wrapped:
            wrapped[0] = "    " + _col(_DIM, "•", use_colour=use_colour) + wrapped[0][5:]
        out += wrapped
    return out


def describe(record: dict, item: dict, *, width: int = _MAX_WIDTH, use_colour: bool = True,
             evidence: bool = True) -> list[str]:
    """The card for one bug: where it is, then the agent's question (a decide item) or the bug and what
    verify found (a work item), the answer or recommendation, and the evidence. A bundle's is every bug's card without its evidence (the session gets it)."""
    if item["kind"] == "bundle":
        out = ["  " + _col(_BOLD, f"{len(item['refs'])} bugs on one branch or file", use_colour=use_colour)
               + _col(_DIM, ": one session fixes them together; the brief carries each one's evidence",
                      use_colour=use_colour)]
        for ref in item["refs"]:
            out += ["", *describe(record, {"kind": "work", "ref": ref}, width=width, use_colour=use_colour,
                                  evidence=False)]
        return out
    if item["kind"] == "agreed":
        out = ["  " + _col(_BOLD, f"{len(item['refs'])} bug(s) the auto-fix agent found nothing to fix in",
                           use_colour=use_colour)
               + _col(_DIM, ": already fixed on main, or intended. [w] closes them all as won't fix; "
                            "[s] shows them one by one", use_colour=use_colour)]
        for ref in item["refs"]:
            out += ["", *describe(record, {"kind": "work", "ref": ref}, width=width, use_colour=use_colour,
                                  evidence=False)]
        return out
    b = next(b for b in record.get("bugs", []) if b["id"] == item["ref"])
    v = b.get("verify") or {}
    where = _record.bug_location(b)
    verdict = v.get("verdict") or b.get("status", "?")
    head = (f"  {_col(_VERDICT_COLOUR.get(verdict, YELLOW), verdict, use_colour=use_colour)}  "
            f"{_col(_BOLD, where, use_colour=use_colour)}  "
            + _col(_DIM, "your own" if b["own"] else f"{b['runs']} agent run(s)" if b.get("log_key") and not b.get("review")
                   else f"filed {b['first_seen']}", use_colour=use_colour))
    out = [head]
    if b.get("number"):
        out.append("  " + _col(_DIM, _issues.issue_url(_issues.repo_slug(), b["number"]) + f" · {b['title']}", use_colour=use_colour))
    decide = item["kind"] == "decide"
    auto = (record.get("tried") or {}).get(b["key"]) or {}
    staged = auto_tree(b, record.get("tried") or {})
    said = (auto.get("reason") or "—").rstrip()
    texts = {"Auto-fix": f"{auto['outcome'].replace('_', ' ')}: {said}"
                         + (("" if said.endswith((".", "!", "?")) else ".")
                            + f" Its work is in `{staged.name}`: [f] picks it up there." if staged else "")
             if auto else None,
             "Question": (v.get("question") or b["desc"]) if decide else None,
             "Bug": None if decide else b["desc"], "Verified": None if decide else v.get("effect"),
             "Your answer": b.get("owner_answer"),
             "Recommendation": None if b.get("owner_answer") else v.get("recommendation"),
             "Live once": v.get("trigger"), "Evidence": v.get("evidence") if evidence else None}
    for label, colour in _SECTIONS:
        if not texts[label]:
            continue
        out += ["", "  " + _col(colour, label, use_colour=use_colour)]
        out += _paragraph(texts[label], width=width, use_colour=use_colour, bullets=label == "Evidence")
    return out


def _prompt(keys: dict[str, str], *, use_colour: bool) -> str:
    answers = "  ".join(f"{_col(_LABELS[k][1], f'[{k}]', use_colour=use_colour)} {_LABELS[k][0]}"
                        for k in keys)
    control = _col(_DIM, "  ".join(f"[{k}] {v}" for k, v in _CONTROL.items()), use_colour=use_colour)
    return f"  {answers}   {control}  {_col(_BOLD, '›', use_colour=use_colour)} "


#: Full screen: the terminal's alternate screen, as a pager does, so quitting puts the shell back.
#: A card overwrites the last one (`overwrite_frame`) rather than clearing first, so a wheel scroll
#: doesn't flash a blank screen; `_CLEAR` is where each paint starts.
_ENTER, _LEAVE, _CLEAR = ENTER_ALT_SCREEN, LEAVE_ALT_SCREEN, FRAME_START


def read_key(prompt: str) -> str:
    """One keypress from the terminal, no Enter: the answer keys act at once (`z` undoes a slip).
    PgUp/PgDn and ↑/↓ (the wheel) come back by name and a terminal resize as `RESIZE`, so the card repaints;
    any other escape sequence (an arrow) reads as nothing."""
    import signal
    import termios
    import tty
    sys.stdout.write(prompt)
    sys.stdout.flush()
    fd = sys.stdin.fileno()
    saved = termios.tcgetattr(fd)
    resized = [False]
    try:
        prev_winch = signal.signal(signal.SIGWINCH, lambda *_: resized.__setitem__(0, True))
    except ValueError:   # not the main thread: no resize repaint
        prev_winch = None
    try:
        tty.setcbreak(fd)   # Ctrl-C still works; typeahead is dropped, so a double press skips no card
        key = None
        while key is None and not resized[0]:
            key = poll_key(fd, 0.1)
    finally:
        termios.tcsetattr(fd, termios.TCSADRAIN, saved)
        if prev_winch is not None:
            signal.signal(signal.SIGWINCH, prev_winch)
    if key is None:
        return RESIZE
    if key in (LEFT, RIGHT):   # the recital console's expand keys; nothing here
        key = ""
    if not scroll_step(key, 1):
        sys.stdout.write(key.strip() + "\n")
    return key


def run_queue(record: dict, *, read: _t.Callable[[str], str] = input,
              press: _t.Callable[[str], str] | None = None, out: _t.TextIO = sys.stdout,
              use_colour: bool = True, width: int | None = None,
              fullscreen: bool = False, launch: _t.Callable[[str, pathlib.Path], str | None] = default_launch,
              cwd: pathlib.Path | None = None, test_data: pathlib.Path | None = None,
              cuts: pathlib.Path | None = None, gh: "_issues.Gh | None" = None,
              state_file: pathlib.Path | None = None, show_all: bool = False) -> int:
    """Walk the queue of `record` (`backlog.load`); returns how many answers were given this session (net of undos).

    The queue is worked out again after every answer, so a question answered `open` joins the work list at once,
    and a bundle (`bundles`) once its area has another open bug. A bundle's `fix now` starts one session on all its
    bugs, and one undo takes them all back.
    `fullscreen` (a terminal) repaints one card per screen, like `pixi run recital-console`; off, the
    cards scroll, which is what a pipe or a test reads. `launch` starts a fix session (`default_launch`)
    in `cwd`, by default the `workspace()` the owner starts sessions in. `press` reads the answer key
    (`read_key` on a terminal, no Enter); `read` reads a line: the typed answer, and the key when
    `press` is None. Full screen, PgUp/PgDn and ↑/↓ (the wheel) scroll a card taller than the terminal, and every paint
    re-measures it, so a resize (`RESIZE` from `press`) re-wraps the card.
    The staged fixture cuts (`cut_items`, read from `cuts`, accepted into `test_data`) come first: each
    is a quick look, and it unblocks the tests waiting on it. `state_file`: the list's local state.
    The bugs `--auto` called `not_real` come as one `agreed` card (`settle`). Work the nights still have in hand
    (`queued_for_auto`) isn't offered, unless `show_all`: the title counts it.
    """
    press = press or read
    fixed_width = width

    def size() -> tuple[int, int]:
        cols, rows = _terminal_size((_MAX_WIDTH, 40))
        return fixed_width or min(cols, _MAX_WIDTH), rows
    rec = record

    def state() -> tuple[list[dict], int]:
        left = [it for it in pending(rec) if (it["kind"], it["ref"]) not in skipped]
        if not show_all:
            held = queued_for_auto(rec)
            queued[:] = [it["ref"] for it in left if it["kind"] == "work" and it["ref"] in held]
            left = [it for it in left if not (it["kind"] == "work" and it["ref"] in held)]
        left = settle(rec, left, apart)
        staged = [it for it in cut_items(test_data, cuts) if ("cut", it["ref"]) not in skipped]
        return staged + bundles(rec, left, apart), len(items_of(rec))

    skipped: set[tuple[str, str]] = set()
    apart: set[str] = set()   # bundled or agreed bugs the owner asked to see one by one
    queued: list[str] = []   # pending work the nights still have in hand: not offered (`queued_for_auto`)
    items, total = state()
    counts = {k: sum(it["kind"] == k for it in items) for k in ANSWERS}
    work = counts["work"] + sum(len(it["refs"]) for it in items if it["kind"] in ("bundle", "agreed"))
    sessions = f" in {counts['work'] + counts['bundle']} session(s)" if counts["bundle"] else ""
    title = (_col(_BOLD, "Judge review", use_colour=use_colour) + "  "
             + _col(_DIM, f"{record['date']} · {counts['decide']} to decide · {work} to work{sessions}"
                    + (f" · {counts['cut']} fixture cut(s)" if counts["cut"] else ""), use_colour=use_colour))
    if queued:
        title += "\n" + _col(_DIM, f"  {len(queued)} not shown: waiting for the nights to verify or fix "
                                   "(`--all` shows them)", use_colour=use_colour)
    if not items:
        print(title, file=out)
        print(_col(SKY_BLUE, "  nothing to review: every question and fixture cut is answered",
                   use_colour=use_colour), file=out)
        return 0
    done: list[tuple[_t.Callable[[], None], int, str, str]] = []   # (undo, how many it answers, key, card ref)
    acted: list[str] = []   # fixture cuts accepted or discarded this session
    status = ""   # the last answer, shown under the title of the next card
    if fullscreen:
        out.write(_ENTER)

    def answer(event: str, value: str, bugs: list[dict], note: str | None) -> _t.Callable[[], None]:
        """Do what the key says; returns its undo."""
        if event == "answer":
            return answer_bugs(gh or _issues.Gh(_issues.repo_slug()), bugs, value, note, state_file)
        for b in bugs:
            b.update(in_hand=True, fix_session=_now())
            _backlog.remember(b["number"], state_file, fix_session=b["fix_session"])

        def back() -> None:
            for b in bugs:
                b.update(in_hand=False, fix_session=None)
                _backlog.remember(b["number"], state_file, fix_session=None)
        return back

    def show(card: _t.Callable[[int], list[str]], offset: int) -> tuple[int, int]:
        """Paint `card(width)` from `offset` rows in; returns the clamped offset and the page step."""
        w, rows = size()
        if fullscreen:
            # title, status, card, then a blank and the prompt row at the bottom
            lines, offset, page = scroll_window(card(w), rows - 4 - len(title.splitlines()), offset,
                                                use_colour=use_colour)
            out.write(overwrite_frame("\n".join([title, status, *lines, ""]) + "\n"))
            out.flush()
            return offset, page
        for ln in [*([status] if status else []), *card(w), ""]:
            print(ln, file=out)
        return 0, 1

    if not fullscreen:
        print(title, file=out)
    try:
        while items:
            item = items[0]
            keys = ANSWERS[item["kind"]]
            kind = item["kind"]

            refs = item.get("refs") or [item["ref"]]
            label_ref = " + ".join(refs)

            def card(w: int) -> list[str]:
                body = (describe_cut(item["ref"], test_data=test_data, root=cuts, width=w, use_colour=use_colour)
                        if kind == "cut" else describe(rec, item, width=w, use_colour=use_colour))
                return [_hr(f"{label_ref} · {kind} · {len(items)} left", w, use_colour=use_colour), *body]
            offset = 0
            while True:   # scroll and resize repaint this card; any other key answers it
                offset, page = show(card, offset)
                try:
                    pressed = press(_prompt(keys, use_colour=use_colour))
                except EOFError:
                    pressed = "q"
                if scroll_step(pressed, page):
                    offset += scroll_step(pressed, page)
                elif pressed != RESIZE:
                    break
            status = ""
            key = pressed.strip().lower()[:1]
            if key == "q":
                break
            if key == "n":
                skipped.update(("work" if kind in ("bundle", "agreed") else kind, r) for r in refs)
            elif key == "z":
                if not done:
                    status = _col(YELLOW, "  nothing to undo in this session", use_colour=use_colour)
                else:
                    undo, _, prev_key, prev_ref = done[-1]
                    try:
                        undo()
                        done.pop()
                        status = _col(REDDISH_PURPLE, f"  ↺ undid {prev_ref} = {_LABELS[prev_key][0]}",
                                      use_colour=use_colour)
                    except _issues.GhError as e:
                        status = _col(YELLOW, f"  GitHub failed, not undone: {str(e)[:200]}", use_colour=use_colour)
            elif key == "s" and kind in ("bundle", "agreed"):
                apart.update(refs)
                status = _col(GREY, f"  {label_ref} → one by one", use_colour=use_colour)
            elif key not in keys:
                status = _col(YELLOW, f"  press one of: {', '.join([*keys, *_CONTROL])}", use_colour=use_colour)
            elif kind == "cut":   # files, not the log: no undo, so `z` stays with the last bug answer
                failed = act_on_cut(item["ref"], key, test_data=test_data, root=cuts)
                if failed:
                    skipped.add(("cut", item["ref"]))   # it would come straight back; the next run asks again
                    status = _col(YELLOW, f"  {item['ref']}: {_record.one_line(failed)}", use_colour=use_colour)
                else:
                    label, colour = _LABELS[key]
                    acted.append(item["ref"])
                    status = _col(colour, f"  ✓ {item['ref']} → {label}"
                                  + (" (commit test-data yourself)" if key == "y" else ""), use_colour=use_colour)
            else:
                event, value = keys[key]
                note = None
                if key == "a":
                    note = read("  " + _col(REDDISH_PURPLE, "your answer", use_colour=use_colour)
                                + _col(_DIM, " (a session follows it instead of the recommendation)",
                                       use_colour=use_colour)
                                + f" {_col(_BOLD, '›', use_colour=use_colour)} ").strip()
                bugs = [b for b in rec["bugs"] if b["id"] in refs]
                failed = None
                if key == "a" and not note:
                    status = _col(YELLOW, "  empty answer: nothing recorded", use_colour=use_colour)
                    continue
                if key == "f":
                    brief = bundle_brief(rec, bugs) if kind == "bundle" else fix_brief(rec, bugs[0])
                    if fullscreen:   # the session gets the real screen; the queue comes back after
                        out.write(_LEAVE)
                        out.flush()
                    failed = launch(brief, cwd or workspace())
                    if fullscreen:
                        out.write(_ENTER)
                if not failed:
                    try:
                        undo = answer(event, value, bugs, note)
                    except _issues.GhError as e:
                        failed = f"GitHub failed, still to answer: {str(e)[:200]}"
                if failed:
                    status = _col(YELLOW, f"  {failed}", use_colour=use_colour)
                else:
                    done.append((undo, len(refs), key, label_ref))
                    label, colour = _LABELS[key]
                    status = _col(colour, f"  ✓ {label_ref} → " + ("fix session ended" if key == "f" else label), use_colour=use_colour)
            items, total = state()
    finally:
        if fullscreen:
            out.write(_LEAVE)
            out.flush()
    left_n = len(pending(rec)) + len(cut_items(test_data, cuts))
    answered = sum(n for _, n, _, _ in done) + len(acted)   # per bug: a bundle's fix now answers each
    if fullscreen:   # the alternate screen is gone; leave the outcome in the shell
        print("\n".join([title, *area_lines([b for b in rec["bugs"] if not b.get("in_hand")])]), file=out)
    elif status:
        print(status, file=out)
    print(_hr(f"{answered} answered this session · " + (f"{left_n} left" if left_n else "nothing left"), size()[0],
              use_colour=use_colour), file=out)
    return answered


def _running() -> str:
    """The run holding the lock, as `auto_run` saw it last."""
    line = auto_run.status_line()
    return line[1] if line else "see pixi run recital-console"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--auto", action="store_true", help="work the `fix` bugs unattended, one PR per session")
    ap.add_argument("--limit", type=int, default=None, help="--auto: at most this many sessions (default: all)")
    ap.add_argument("--dry-run", action="store_true", help="--auto: print the briefs, run nothing")
    ap.add_argument("--until", type=float, default=None,
                    help="--auto: start no session after this time (epoch seconds); the running one finishes")
    ap.add_argument("--detach", action="store_true",
                    help="--auto: run in the background, free of this terminal; log in the cron folder, "
                         "progress on `pixi run recital-console`")
    ap.add_argument("--all", action="store_true",
                    help="also show the work the nights still have in hand (to verify, to fix, or a PR waiting on CI)")
    ap.add_argument("--resume-stopped", action="store_true",
                    help="--auto: take up the worktrees an earlier run fixed but stopped before recital "
                         "(no new fix sessions)")
    ap.add_argument("--areas", action="store_true", help="print how many issues are open per area, and stop")
    args = ap.parse_args(argv)
    if args.resume_stopped and not args.auto:
        print("judge-review: --resume-stopped goes with --auto", file=sys.stderr)
        return 2
    if args.detach and (not args.auto or args.dry_run):
        print("judge-review: --detach is for a real --auto run (not --dry-run)", file=sys.stderr)
        return 2
    try:
        record = _backlog.load()
    except _issues.GhError as e:
        print(f"judge-review: {str(e)[:300]}", file=sys.stderr)
        return 1
    if args.areas:
        print("\n".join(area_lines(record["bugs"])) or "no open issues")
        return 0
    if args.auto:
        auto_fix = _load_sibling("auto_fix")
        work = auto_fix.resume_run if args.resume_stopped else auto_fix.run
        if args.dry_run:
            work(record, limit=args.limit, dry_run=True, until=args.until)
            return 0
        lock = auto_run.run_lock()   # two runs would work the same bugs
        if lock is None:
            print(f"judge-review --auto: another run is going ({_running()}); this one starts nothing",
                  file=sys.stderr)
            return 1
        if args.detach:
            lock.close()   # the child takes it; the moment between is a terminal's, not a timer's
            auto_fix.detach(sys.argv[1:] if argv is None else argv, pathlib.Path(__file__).resolve())
            return 0
        with lock:
            tracker = auto_run.Tracker()
            auto_fix.unattended(tracker)
            try:
                work(record, limit=args.limit, until=args.until, tracker=tracker, out=sys.stdout,
                     gh=_issues.unattended())
            except RateLimited as e:
                tracker.finish(auto_run.USAGE_LIMIT)
                return limit_exit("judge-review --auto", e)
            except KeyboardInterrupt:
                tracker.finish("stopped with Ctrl-C")
                raise
            except BaseException as e:   # the console says how it ended, not just that the pid is gone
                tracker.finish(f"crashed: {type(e).__name__}: {e}"[:200])
                raise
        return 0
    tty = sys.stdout.isatty()
    run_queue(record, press=read_key if tty and sys.stdin.isatty() else None, use_colour=tty, fullscreen=tty,
              show_all=args.all)
    return 0


if __name__ == "__main__":
    sys.exit(main())
