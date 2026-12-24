#!/usr/bin/env python3
"""Weekly judge — the owner's queue, in the terminal: decide the bugs, then work them.

First the bugs a verify agent sent to the owner (`decide`): follow the agent's recommendation (the bug
stays open), answer it in your own words (a session follows yours instead), or
`wont_fix` to stop carrying it. Then the rest of the open work list: `fix now` starts an
interactive Claude Code session where the owner starts sessions (the folder holding the checkouts),
briefed on that bug and told to make its own worktree; the queue resumes when it exits. Work bugs that
share a reviewed branch or a file come as one bundle (verify's grouping): `fix now` briefs one session
on all of them, `one by one` splits it back into single cards. Every answer is an append-only event in `~/.cecelia-effectiveness/review.jsonl`; an undo is a
correcting event, never an edit. The weekly pass applies the events at the start of the next pass.

Before them, the fixture cuts the pass staged for `test-data/NEEDS.toml` (`fixture_requests.py`):
`accept` moves one into this checkout's `test-data/` (`fixture_accept.py`; you commit it: it is lab
data), `discard` drops it and the next pass cuts the next candidate. These act on files, not the log.

Last, the record's rule proposals: `edit the rule` starts a session briefed on the CLAUDE.md section
and the findings that broke it; `reject` drops it. Either way the next pass counts only the findings
made after the answer, so a rule is proposed again only if sessions keep breaking it.

`--auto` works the bugs verify called `fix` without the owner, one sandboxed session per bundle,
each ending in a PR; never a merge (`auto_fix.py`).

Usage:
    pixi run judge-review                # the newest record
    pixi run judge-review --date 2026-10-06   # an older record: the queue warns it's superseded
    pixi run judge-review --auto --dry-run      # the briefs it would send
    pixi run judge-review --auto [--limit 3]    # work every `fix` bug (or the first 3 sessions)
    pixi run judge-review --auto --until EPOCH  # no new session after EPOCH (the weekly pass's deadline)
    pixi run judge-review --auto --detach       # in the background: closing the terminal doesn't stop it
"""
from __future__ import annotations

import argparse
import datetime as _dt
import functools
import importlib.util as _importlib_util
import json
import os
import pathlib
import re
import subprocess
import sys
import typing as _t
import uuid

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


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_issues = _load_sibling("issues")
_rules = _load_sibling("rules")
_verify = _load_sibling("verify")
_fixture_requests = _load_sibling("fixture_requests")

REVIEW_SCHEMA_VERSION = 1

#: queue item kind → {key the owner presses: (event, value)}. `decide` items are the record's queue;
#: `work` items are the rest of its open bugs; a `bundle` is work items one session takes together.
#: `s` (one by one) records nothing: it splits the bundle for this session.
ANSWERS: dict[str, dict[str, tuple[str, str] | None]] = {
    "decide": {"w": ("bug_status", "wont_fix"), "o": ("bug_status", "open"), "a": ("bug_status", "open")},
    "work": {"f": ("bug_work", "fix_session"), "w": ("bug_status", "wont_fix")},
    "bundle": {"f": ("bug_work", "fix_session"), "s": None},
    # the bugs an --auto session called `not_real` (`settle`): one won't-fix closes them all
    "agreed": {"w": ("bug_status", "wont_fix"), "s": None},
    "rule": {"e": ("rule_status", "accepted"), "r": ("rule_status", "rejected")},
    # a staged fixture cut: acts on files (`fixture_accept.py`), records nothing in the log
    "cut": {"y": None, "d": None},
}
REVIEW_EVENTS = ("bug_status", "bug_work", "rule_status")
_CONTROL = {"n": "skip", "z": "undo", "q": "quit"}


def review_path() -> pathlib.Path:
    """`review.jsonl` beside the record store and the effectiveness log."""
    return _record.store_root().parent / "review.jsonl"


def append_review(event: str, record_date: str, ref: str, value: str | None, *,
                  note: str | None = None, corrects: str | None = None,
                  path: pathlib.Path | None = None) -> dict:
    """Append one owner event. `value=None` with `corrects` is an undo."""
    if event not in REVIEW_EVENTS:
        raise ValueError(f"unknown review event {event!r}")
    row = {"schema_version": REVIEW_SCHEMA_VERSION, "id": uuid.uuid4().hex[:12],
           "ts": _now(), "event": event, "record": record_date, "ref": ref, "value": value}
    if note:
        row["note"] = note
    if corrects:
        row["corrects"] = corrects
    _append_jsonl(path or review_path(), row)
    return row


def _now() -> str:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")


def _append_jsonl(path: pathlib.Path, row: dict) -> None:
    """One row, flushed to disk: the owner's logs are append-only."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a", encoding="utf-8") as fh:
        fh.write(json.dumps(row, ensure_ascii=False) + "\n")
        fh.flush()
        os.fsync(fh.fileno())


def read_reviews(path: pathlib.Path | None = None) -> list[dict]:
    """Every owner event, oldest first. Torn lines are skipped by `read_events`; rows of another
    schema or event are skipped here."""
    return [row for row in read_events(path or review_path())
            if row.get("schema_version") == REVIEW_SCHEMA_VERSION and row.get("event") in REVIEW_EVENTS]


def applied_pass_records(before: str | None = None) -> list[dict]:
    """`record.pass_records` with the owner's answers folded in: the view every reader of the
    history wants, late answers to an older record included (as the weekly pass applies them)."""
    reviews = read_reviews()
    records = _record.pass_records(before=before)
    return [apply_reviews(r, reviews, older=records[:i]) for i, r in enumerate(records)]


def current(reviews: _t.Iterable[dict]) -> dict[tuple[str, str, str], dict]:
    """The latest event per (record, event, ref): later events, undos included, win."""
    out: dict[tuple[str, str, str], dict] = {}
    for r in reviews:
        out[(r["record"], r["event"], r["ref"])] = r
    return out


def bug_keys(b: dict) -> list[str]:
    """Every key a bug stands for: a merged bug (`bugs._merge`) carries its members' in `sources`."""
    return list(b.get("sources") or ([b["key"]] if b.get("key") else []))


def late_answers(record: dict, now: dict[tuple[str, str, str], dict],
                 older: _t.Sequence[dict]) -> dict[tuple[str, str], dict]:
    """(event, bug key) → the latest answer given to an `older` record after `record`'s pass started.
    An answer to a merged bug counts for every key it stands for (`bug_keys`)."""
    start = (record.get("run") or {}).get("ts") or ""
    late: dict[tuple[str, str], dict] = {}
    for r in older:
        keys = {b["id"]: bug_keys(b) for b in r.get("bugs", [])}
        for (date, event, ref), row in now.items():
            if date == r["date"] and ref in keys and row.get("ts", "") > start and row.get("value") is not None:
                for key in keys[ref]:
                    if row["ts"] > late.get((event, key), {}).get("ts", ""):
                        late[(event, key)] = row
    return late


def late_answer(late: dict[tuple[str, str], dict], event: str, b: dict | None) -> dict | None:
    """The latest of `late_answers` for any key `b` stands for: an answer on the older record to a
    bug this record's pass folded into another lead reaches that lead."""
    rows = [late[(event, k)] for k in bug_keys(b or {}) if (event, k) in late]
    return max(rows, key=lambda r: r.get("ts") or "") if rows else None


def apply_reviews(record: dict, reviews: _t.Iterable[dict], older: _t.Sequence[dict] = ()) -> dict:
    """`record` with the owner's bug answers folded in. What the weekly pass does to the previous
    record before it carries its bugs: a status answer sets `status` / `owner_decision` /
    `owner_answer`, a fix session sets `fix_session` (its time; the issue mirror labels it).

    `older`: earlier records whose answers came after `record`'s pass started. The owner was still
    working the older record then, so those answers apply here too, matched by bug key (a merged bug's
    `sources` included, either side); the latest answer per bug wins."""
    now = current(reviews)
    record = json.loads(json.dumps(record))   # deep copy; the caller's record is left alone
    late = late_answers(record, now, older)

    def answer(event: str, b: dict) -> dict | None:
        rows = [r for r in (now.get((record["date"], event, b["id"])), late_answer(late, event, b))
                if r and r.get("value") is not None]
        return max(rows, key=lambda r: r.get("ts") or "") if rows else None

    for b in record.get("bugs", []):
        row = answer("bug_status", b)
        if row and row.get("value") in _record.BUG_STATUSES:
            b["status"] = row["value"]
            b["owner_decision"] = row["value"]   # a `decide` bug kept open joins the work list
            if row.get("note"):
                b["owner_answer"] = row["note"]
        work = answer("bug_work", b)
        if work and work.get("value") == "fix_session":
            b["fix_session"] = work["ts"]
    return record


_REPO_SLUG: list = []


def repo_slug() -> str | None:
    """This repo's `owner/name` for issue links, once; None when origin isn't GitHub."""
    if not _REPO_SLUG:
        try:
            _REPO_SLUG.append(_issues.repo_slug())
        except _issues.GhError:
            _REPO_SLUG.append(None)
    return _REPO_SLUG[0]


#: Work-list order: what is known live first, then what the owner already decided, then the rest.
_WORK_ORDER = {"fix": 0, "decide": 1}
#: What an untested bug's fix is (TEST_VALUE_PLAN.md → the definition rule), in both fix briefs.
UNTESTED_FIX = ("This is a test gap, not a defect: the code may well be right. The fix is a test that kills the "
                "surviving mutants, its expected value taken from a definition (a paper, a spec, a hand-worked "
                "case), never from this code's own output. Check it with `pixi run python scripts/mutate_changed.py "
                "--at <file>:<lo>-<hi>` over the function's lines. Change the code only if that test shows it is wrong.")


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


def work_items(record: dict) -> list[dict]:
    """Every open bug, live ones first, except a decide item the owner hasn't answered yet."""
    queued = {item["ref"] for item in record.get("queue", [])}
    bugs = [b for b in record.get("bugs", []) if b["status"] == "open"
            and (b["id"] not in queued or b.get("owner_decision") == "open")]
    bugs.sort(key=lambda b: _WORK_ORDER.get((b.get("verify") or {}).get("verdict"), 3))
    return [{"kind": "work", "ref": b["id"]} for b in bugs]


def items_of(record: dict) -> list[dict]:
    """The whole queue: the record's decide items, the work list, then its rule proposals."""
    return ([{"kind": "decide", "ref": item["ref"]} for item in record.get("queue", [])] + work_items(record)
            + [{"kind": "rule", "ref": p["id"]} for p in record.get("proposals", [])])


def pending(record: dict, reviews: _t.Iterable[dict], older: _t.Sequence[dict] = ()) -> list[dict]:
    """The queue's items with no live answer yet, in queue order. An answer given to an `older`
    record after this one's pass started counts too (`apply_reviews`)."""
    reviews = list(reviews)
    now = current(reviews)
    late = late_answers(record, now, older)
    bugs = {b["id"]: b for b in record.get("bugs", [])}
    start = (record.get("run") or {}).get("ts") or ""
    # a rule answered on an older record after this pass proposed it again: the answer covers this one too
    late_rules = {rule for rule, ts in rule_answers(older, reviews).items() if start and _rules._utc(ts) > _rules._utc(start)}
    rule_of = {p["id"]: p["rule"] for p in record.get("proposals", [])}

    def live(event: str, ref: str) -> str | None:
        row = now.get((record["date"], event, ref))
        if row and row.get("value") is not None:
            return row["value"]
        return (late_answer(late, event, bugs.get(ref)) or {}).get("value")

    def found_wanting(ref: str) -> bool:
        """Verify answered for a landed fix after the fix session started and found the bug still live."""
        b = bugs.get(ref) or {}
        v = b.get("verify") or {}
        row = now.get((record["date"], "bug_work", ref))
        if not (row and row.get("value") is not None):   # an undo: the answer `live` reads is the late one
            row = late_answer(late, "bug_work", b) or {}
        if not (row.get("ts") and b.get("status") == "open" and v.get("landed") and not _record.awaiting_recheck(b)):
            return False
        # a nightly verdict is dated by the local day, a weekly one by the pass's UTC day (earlier, so
        # it reads as older: the bug waits for the next nightly answer rather than being offered twice)
        return (v.get("date") or "") > _record.local_day(row["ts"])

    def answered(item: dict) -> bool:
        if item["kind"] == "rule":
            return ((now.get((record["date"], "rule_status", item["ref"])) or {}).get("value") is not None
                    or rule_of.get(item["ref"]) in late_rules)
        if item["kind"] == "decide":
            return live("bug_status", item["ref"]) is not None
        # a work item is done once a fix session was started (until verify finds its landed fix wanting)
        # or it was answered won't-fix; a decide answer of `open` is what put it on the work list, so it
        # doesn't count here
        return ((live("bug_work", item["ref"]) is not None and not found_wanting(item["ref"]))
                or live("bug_status", item["ref"]) == "wont_fix")
    return [item for item in items_of(record) if not answered(item)]


def bundles(record: dict, items: _t.Sequence[dict], apart: _t.Collection[str] = ()) -> list[dict]:
    """`items` with work items joined into one `bundle` per fix session: bugs that share a reviewed
    branch or a file (`verify.groups`, at most its GROUP_MAX), whose fixes likely touch the same code.
    A bundle sits where its first bug was and keeps the work list's order inside; `apart` (bug ids the
    owner split) stay single."""
    by_id = {b["id"]: b for b in record.get("bugs", [])}
    order = [it["ref"] for it in items if it["kind"] == "work" and it["ref"] not in apart]
    group_of = {b["id"]: n for n, g in enumerate(_verify.groups([by_id[r] for r in order])) for b in g}
    members: dict[int, list[str]] = {}
    for r in order:
        members.setdefault(group_of[r], []).append(r)
    out: list[dict] = []
    for it in items:
        grouped = it["kind"] == "work" and it["ref"] in group_of
        refs = members.pop(group_of[it["ref"]], None) if grouped else [it["ref"]]
        if refs is None:
            continue   # in a bundle already placed
        out.append({"kind": "bundle", "ref": refs[0], "refs": refs} if len(refs) > 1 else it)
    return out


def settle(record: dict, items: _t.Sequence[dict], tried: _t.Mapping[str, dict],
           landed: _t.Mapping[str, _t.Sequence[dict]] | _t.Collection[str] = (), apart: _t.Collection[str] = ()) -> tuple[list[dict], list[str]]:
    """`items` without the work that needs no session. A bug a commit on main names (the record's
    `fix_landed`, or `landed`: named since the pass) is dropped while verify hasn't answered for the
    commit (`record.awaiting_recheck`, `record.unchecked_landed`): verify re-checks it, and `[f]` would
    only hear the agent say it's done. `landed` maps keys to commits; a bare set of keys drops any it names. Every bug an `--auto` session called `not_real`
    (`tried`) comes as one `agreed` card where the first one was, so one won't-fix answers them all;
    `apart` (the owner split it) stay single. Returns the items and the dropped bug ids."""
    by_id = {b["id"]: b for b in record.get("bugs", [])}

    def work(it: dict) -> dict | None:
        return by_id.get(it["ref"]) if it["kind"] == "work" else None
    def named(b: dict) -> bool:   # since the pass, by a commit verify hasn't answered for (keys alone: any)
        if isinstance(landed, _t.Mapping):
            return bool(_record.unchecked_landed({**b, "fix_landed": []}, landed.get(b["key"], ())))
        return b["key"] in landed
    gone = [it["ref"] for it in items if (b := work(it)) and (_record.awaiting_recheck(b) or named(b))]
    agreed = [it["ref"] for it in items if (b := work(it)) and it["ref"] not in gone and it["ref"] not in apart
              and auto_row(b, tried).get("outcome") == "not_real"]
    out: list[dict] = []
    for it in items:
        if it["kind"] == "work" and it["ref"] in gone:
            continue
        if it["kind"] == "work" and it["ref"] in agreed:
            if it["ref"] == agreed[0]:
                out.append({"kind": "agreed", "ref": agreed[0], "refs": agreed})
            continue
        out.append(it)
    return out, gone


def queued_for_auto(record: dict, reviews: _t.Iterable[dict], older: _t.Sequence[dict] = (),
                    tried: _t.Mapping[str, dict] = {}, newest: str | None = None) -> set[str]:
    """Bug ids `--auto` still has in hand, so a card would only ask the owner to start what the nightly
    window starts anyway: every bug `auto_items` takes, every bug whose PR waits on a CI re-check
    (`auto_fix.recheck_infra`, stage `ci-infra`, any record's), and every bug the usage limit stopped at
    its PR, which the next run goes on from (`auto_fix.resume_at_pr`, stage `limit`, not `resumed` yet):
    only while `record` is the newest (`newest`: its date, when it isn't this one) and the stop is
    this record's, since `--auto` runs on the newest record only; any other stays the owner's. One `--auto`
    gave up on (`left`, `not_real`, out of attempts) or never may take (unverified, digest-only) isn't
    here: that is the owner's card."""
    reviews = list(reviews)
    queued = {r for it in auto_items(record, reviews, older, tried) for r in it.get("refs") or [it["ref"]]}
    waiting = {b["id"] for b in record.get("bugs", [])
               if (row := auto_row(b, tried)).get("outcome") == "left"
               and (row.get("stage") == "ci-infra"
                    or (row.get("stage") == "limit" and not row.get("resumed")
                        and row.get("record") == record["date"] == (newest or record["date"])))}
    return queued | waiting


def landed_since_pass(record: dict, keys: _t.Collection[str],
                      main: pathlib.Path | None = None) -> dict[str, list[dict]]:
    """Keys a commit on origin/main names since the record's pass, with those commits: fixed by hand
    after the pass, or by a PR that merged after its `--auto` run stopped. A merged bug is found by any
    key it stands for, under its own (`bugs.landed_by_lead`). Reads origin/main as `main` (the main
    checkout) last fetched it; a caller that needs it current fetches first."""
    if not keys:
        return {}
    bugs = _load_sibling("bugs")
    by_key = {b["key"]: b for b in record.get("bugs", []) if b.get("key") in keys}
    return bugs.landed_by_lead({k: by_key.get(k, {}) for k in keys}, (record.get("run") or {}).get("sha"),
                               "origin/main", main or main_checkout())


def _origin(bug: dict) -> str:
    """Where a bug came from: the reviewed branch, or the agent runs that hit it."""
    if bug.get("review"):
        return (f"marked bad (cause {bug.get('cause')}) by the reviewer of agent run {bug.get('run') or '?'}, "
                f"Blackboard entry `{bug.get('entry')}` in project `{bug.get('project')}`")
    if bug.get("log_key") and not bug.get("review"):
        return f"hit in {bug.get('runs') or 1} agent run(s), filed as issue #{(bug.get('issue') or {}).get('number')}"
    if bug.get("kind") == "agent_found":
        return f"filed as issue #{(bug.get('issue') or {}).get('number')} by an agent that saw it and didn't fix it"
    if bug.get("kind") == "agent_run":
        return f"hit in {bug.get('runs') or 1} agent run(s), first at commit `{(bug.get('commit') or '?')[:8]}`"
    return f"raised on branch `{bug.get('branch') or '?'}`"


def _bug_lines(bug: dict) -> list[str]:
    """What a fix brief says about one bug: where, the finding, what verify found, the answer to follow."""
    v = bug.get("verify") or {}
    lines = [f"Where: {_record._bug_where(bug)}, {_origin(bug)}.", f"Finding: {bug['desc']}"]
    lines += [f"Also raised: {a['desc']}" for a in bug.get("also", [])]
    if v:
        lines.append(f"Verified ({v.get('verdict')}): {v.get('effect', '')}")
    if _record.shipped_reproduced(bug):   # verify's `fix` keeps no override question to carry this
        note = _record.shipped_note(bug)
        lines.append(note[0].upper() + note[1:] + ". A shipped reason is a claim, not evidence.")
    if bug.get("owner_answer"):
        lines.append(f"My answer, which decides the fix over the agent's recommendation: {bug['owner_answer']}")
    elif v.get("recommendation"):
        lines.append(f"Recommendation: {v['recommendation']}")
    if v.get("trigger"):
        lines.append(f"Live once: {v['trigger']}")
    if v.get("evidence"):
        lines.append(f"Evidence: {v['evidence']}")
    if bug.get("kind") == "duplicate":
        lines += ["", "This is a duplicate, not a defect: the fix is to call the existing helper the finding "
                  "names and delete the copy, at every call site of the copy."]
    if bug.get("kind") == "untested":
        if bug.get("rerun"):
            lines.append(f"Mutated again at {bug['rerun']['sha'][:8]}: {bug['rerun']['why']}: {bug['rerun']['survivors']}")
        lines += ["", UNTESTED_FIX]
    if bug.get("kind") == "stranded" and bug.get("local"):
        lines += ["", "These commits were made on the local branch after its PR merged and never pushed: "
                  + ", ".join(bug.get("commits", [])) + ". Push them in a new PR if they are still wanted; "
                  "if they were abandoned, say so and I delete the branch (never one a worktree has checked out)."]
    elif bug.get("kind") == "stranded":
        lines += ["", "These commits were pushed to the PR's branch after it merged: "
                  + ", ".join(bug.get("commits", [])) + ". Land them in a new PR if they are still wanted."]
    lines += [f"Waiting on them: {w['key']} at {_record.bug_location(w)}: {w.get('desc') or ''}"
              for w in bug.get("waiting", [])]
    return lines


def _issue_of(bug: dict) -> int | None:
    return (bug.get("issue") or {}).get("number")


def _record_line(record: dict) -> str:
    return f"the weekly judge record of {record['date']} (`{_record.store_root() / (record['date'] + '.json')}`)"


def _worktree_line(name: str) -> str:
    main = main_checkout()
    return (f"work in your own worktree: from `{main}`, run `pixi run bootstrap-worktree {name}` and work in "
            f"the worktree it creates, never in `{main}` itself.")


def auto_tree(bug: dict, tried: _t.Mapping[str, dict] | None = None) -> pathlib.Path | None:
    """The worktree an `--auto` session stopped in with its work staged for this bug, while it exists."""
    tree = auto_row(bug, tried).get("tree")
    return pathlib.Path(tree) if tree and pathlib.Path(tree).is_dir() else None


#: How far a stopped `--auto` session's work got (`auto_fix.jsonl` `stage`), as the `[f]` brief says it.
_STAGED = {"staged": "was stopped before its commit; its changes are staged there (`git diff --cached`)",
           "committed": "committed its work there but the push failed (`git log origin/main..HEAD`)",
           "pushed": "committed and pushed its branch, but opening the PR failed: the PR is all that is missing",
           "pr": "opened its PR, but was stopped there: CI still red, main still conflicting, or a step of a "
                 "follow-up fix failed",
           "ci-infra": "opened its PR, whose CI couldn't run (GitHub's storage failed, no test ran); the next "
                       "`--auto` run re-checks it",
           "limit": "opened its PR, then the usage limit stopped a follow-up (a CI fix or a recital round); "
                    "anything it changed since is uncommitted there (`git status`)"}


def _staged_line(tree: pathlib.Path, bugs: _t.Sequence[dict]) -> str:
    row = next((r for b in bugs if (r := auto_row(b)).get("tree") == str(tree)), None) or auto_row(bugs[0])
    return (f"An unattended `judge-review --auto` session already worked this in `{tree}` and "
            f"{_STAGED.get(row.get('stage'), _STAGED['staged'])}."
            + (f" Its PR: {row['pr_url']} (`gh pr view` shows its checks)." if row.get("pr_url") else "")
            + f" What it said: {row.get('reason', '')} Work in "
            "that worktree, not a new one: read its work first, keep what is right, and finish or correct the rest.")


def fix_brief(record: dict, bug: dict) -> str:
    """The opening prompt of a fix session: the bug, what verify found, and how to work it."""
    lines = [f"Work bug {bug['id']} (`{bug['key']}`) from {_record_line(record)}.", "", *_bug_lines(bug)]
    issue = _issue_of(bug)
    if issue:
        lines.append(f"Tracked as issue #{issue}. Don't read it: this brief is the whole task, and the issue "
                     f"is a mirror of the record. Say `Refs #{issue}` in the commit message, never `fixes` or "
                     "`closes`: the judge closes it once a commit naming the key is on main.")
    tree = auto_tree(bug)
    where = _staged_line(tree, [bug]) if tree else _worktree_line("fix-" + bug["key"])
    lines += ["", "Confirm it on origin/main first. If it isn't real, say so and stop; I'll answer it won't-fix. "
              f"Otherwise {where} Fix it there, including every sibling call site "
              "with the same shape, "
              + ("make sure the helper's tests cover what the copy did, " if bug.get("kind") == "duplicate" else
                 "add the test, " if bug.get("kind") == "untested" else
                 "add a test that fails without the fix, ")
              + "run the matching tests, `pixi run test-ratchets` and recital, "
              f"and name `{bug['key']}` in the commit message. Ask before committing, as usual."]
    return "\n".join(lines)


def bundle_brief(record: dict, bugs: _t.Sequence[dict]) -> str:
    """The opening prompt of one fix session for a bundle: every bug's brief, then how to work them
    together. Each key still goes in the commit that fixes it: landed-fix detection is per bug."""
    lines = [f"Work these {len(bugs)} bugs from {_record_line(record)} in one session. They share a reviewed "
             "branch or a file, so their fixes likely touch the same code."]
    for b in bugs:
        lines += ["", f"## {b['id']} (`{b['key']}`)", *_bug_lines(b)]
        if _issue_of(b):
            lines.append(f"Tracked as issue #{_issue_of(b)}.")
    issues = [f"#{_issue_of(b)}" for b in bugs if _issue_of(b)]
    keys = ", ".join(f"`{b['key']}`" for b in bugs)
    tree = next(filter(None, map(auto_tree, bugs)), None)
    where = _staged_line(tree, bugs) if tree else _worktree_line("fix-bundle-" + bugs[0]["key"])
    lines += ["", "Confirm each on origin/main first. One that isn't real: say so and leave it; I'll answer it "
              f"won't-fix. Then {where} Fix the real ones there, "
              "including every sibling call site with the same shape, add a test per fix that fails without it, "
              f"run the matching tests, `pixi run test-ratchets` and recital, and name each fixed bug's key ({keys}) in the commit that "
              "fixes it."
              + (f" The issues ({', '.join(issues)}) mirror the record: don't read them. Say `Refs #N` for each "
                 "one you fix, never `fixes` or `closes`: the judge closes it once a commit naming the key is on main."
                 if issues else "")
              + " End by listing which keys you fixed and which you left, and why. Ask before committing, as usual."]
    return "\n".join(lines)


#: Sessions `--auto` spends on a bug before leaving it to the owner.
AUTO_ATTEMPTS = 2


def auto_path() -> pathlib.Path:
    """`auto_fix.jsonl` beside `review.jsonl`: what each `--auto` session said about each bug."""
    return review_path().parent / "auto_fix.jsonl"


def read_auto(path: pathlib.Path | None = None) -> dict[str, dict]:
    """Bug key → the latest `--auto` outcome for it, over every record."""
    return {row["key"]: row for row in read_events(path or auto_path()) if row.get("key")}


def auto_row(b: dict, tried: _t.Mapping[str, dict] | None = None) -> dict:
    """The latest `--auto` row (`read_auto`, or `tried`) for any key `b` stands for (`bug_keys`), else
    `{}`: a session's outcome, staged worktree and reason on a bug a later pass folded into another lead
    still reach that lead, as `late_answer` does for the owner's answers."""
    tried = read_auto() if tried is None else tried
    rows = [tried[k] for k in bug_keys(b) if tried.get(k)]
    return max(rows, key=lambda r: r.get("ts") or "") if rows else {}


def append_auto(row: dict, path: pathlib.Path | None = None) -> None:
    _append_jsonl(path or auto_path(), {"ts": _now(), **row})


def auto_items(record: dict, reviews: _t.Iterable[dict], older: _t.Sequence[dict] = (),
               tried: _t.Mapping[str, dict] = {}) -> list[dict]:
    """The pending work `--auto` may take, bundled: every bug verify called `fix`, and every `decide` the
    owner answered `open` (its brief carries his answer, else the recommendation), with no landed fix
    verify hasn't answered for (`record.awaiting_recheck`), except one an auto session already called
    `not_real` or `left`, or failed on `AUTO_ATTEMPTS` times (its card says why; the owner takes it from
    there). One found `landed` is skipped by that run's landed check, until verify answers for the commit.
    Only bugs whose verified impact earns a session (`record.worth_fixing`: a wrong result, a user-facing
    defect, a convention break), worst first; `perf` and `hygiene` go to the report's digest."""
    reviews = list(reviews)
    record = apply_reviews(record, reviews, older)   # an answer given since the pass counts
    by_id = {b["id"]: b for b in record.get("bugs", [])}

    def answered_work(b: dict) -> bool:
        v = (b.get("verify") or {}).get("verdict")
        return v == "fix" or (v == "decide" and b.get("owner_decision") == "open")

    # `landed` isn't final: a fix verify then found wanting is worked again (the landed check skips it till then)
    def eligible(ref: str, done: tuple[str, ...] = ("not_real", "left")) -> bool:
        b = by_id[ref]
        last = auto_row(b, tried)
        return (not _record.awaiting_recheck(b)   # a commit naming it landed: verify re-checks it first
                and last.get("outcome") not in done
                and not (last.get("outcome") == "failed" and last.get("attempt", 1) >= AUTO_ATTEMPTS))
    work = [it for it in pending(record, reviews, older)
            if it["kind"] == "work" and answered_work(by_id[it["ref"]]) and eligible(it["ref"])
            and (_record.worth_fixing(by_id[it["ref"]]) or by_id[it["ref"]].get("owner_decision") == "open")]
    work.sort(key=lambda it: _record.impact_rank(by_id[it["ref"]]))   # stable: queue order within a tier
    return bundles(record, work)


def queue_size() -> int:
    """How many sessions `--auto` would find on the newest record: what the night's summary reports beside
    the sessions it ran (`night.summarise`). Without the run's own check for fixes on main, so it can count high."""
    records = applied_pass_records()
    return len(auto_items(records[-1], read_reviews(), records[:-1], read_auto())) if records else 0


def rule_answers(records: _t.Iterable[dict], reviews: _t.Iterable[dict]) -> dict[str, str]:
    """rule → when the owner last accepted or rejected a proposal for it, over every record. The
    rules step counts only the findings after it, as after an edit of the section (`rules.since_edit`)."""
    now = current(reviews)
    out: dict[str, str] = {}
    for r in records:
        rules = {p["id"]: p["rule"] for p in r.get("proposals", [])}
        for (date, event, ref), row in now.items():
            if event == "rule_status" and date == r.get("date") and ref in rules and row.get("value") is not None:
                out = _rules.latest(out, {rules[ref]: row.get("ts", "")})
    return out


_RULE_HOW = {"tighten": "Agents keep breaking it in code they wrote. Reword the rule so the next agent can't "
                        "miss it, or turn it into a mechanical check (a test, a lint, a recital step).",
             "ratchet": "Older code keeps the shape alive, and new code copies it. Add a test that bans the "
                        "shape, with the existing sites as an allow-list that may only shrink.",
             # the plan post-mortem's (`plan_postmortem.py`): a doc to edit, briefed on the cases
             "plan_miss": "Later edits corrected errors of this kind that the plan review had seen and not "
                          "flagged. Add the check that would have caught them to the reviewer prompt: a step, "
                          "a grep, a question, not more general advice.",
             "plan_noise": "Authors keep calling findings of this kind false positives, and no later edit has "
                           "shown them wrong. Read the reasons: narrow what the prompt counts as this marker, "
                           "or demote it to advisory.",
             "plan_dismissed": "Authors tagged plan findings through that later edits fixed after all. Make the "
                               "author side harder to skip: a convention, or a line in PLAN_REVIEW.md on "
                               "answering a finding."}


def _case_line(c: dict) -> str:
    """One plan post-mortem case, as a card or a brief lists it."""
    return (f"{c['kind']} · {c['plan']} · {c.get('marker')} · {c.get('sha', '')[:12] or c.get('slug', '')}: "
            f"{c.get('what', '')}" + (f" Lesson: {c['lesson']}" if c.get("lesson") else ""))


def source_findings(slugs: _t.Iterable[str], events: _t.Iterable[dict] | None = None) -> list[dict]:
    """The finding rows a proposal cites, from the effectiveness log, in `slugs` order."""
    want = list(slugs)
    found: dict[str, dict] = {}
    for e in (read_events() if events is None else events):
        slug = (e.get("payload") or {}).get("slug")
        if slug in want and e.get("event") in _rules._FINDING_EVENTS:
            found[slug] = e["payload"]
    return [found[s] for s in want if s in found]


def rule_brief(record: dict, p: dict, findings: _t.Sequence[dict]) -> str:
    """The opening prompt of a rule session: the section, why the judge proposes it, and its sources."""
    worktree = f"rule-{p['id'].lower()}-{record['date']}"
    file, _, heading = p["rule"].partition(" → ")
    lines = [f"Work rule proposal {p['id']} from the weekly judge record of {record['date']} "
             f"(`{_record.store_root() / (record['date'] + '.md')}`, section *Rules*).", "",
             f"Rule: `{file}` → section {heading}. Proposal ({p['kind']}): {_why(p)}.",
             _RULE_HOW[p["kind"]], ""]
    if p.get("cases"):   # a plan post-mortem proposal carries its cases; there's no finding row to look up
        lines += [f"The cases behind it ({len(p['cases'])}):", *(f"- {_case_line(c)}"[:700] for c in p["cases"])]
    else:
        lines += [f"The findings that broke it ({len(p['sources'])}):"]
        lines += [f"- `{f.get('slug')}` {f.get('file') or ''}: {f.get('desc', '')[:400]}" for f in findings]
        lines += [f"- `{s}` (not in the log any more)" for s in p["sources"][len(findings):]
                  if s not in {f.get("slug") for f in findings}]
    lines += ["", "Read the section and the findings, then say in two or three sentences what the findings have "
              "in common and why the rule didn't stop them. If they don't share a cause the rule can fix, say so "
              f"and stop. Otherwise {_worktree_line(worktree)} Keep the rule as short as it is now or shorter; "
              "a mechanical check beats more words. Run recital and ask before committing, as usual."]
    return "\n".join(lines)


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
           "f": ("fix now", BLUE), "s": ("one by one", GREY), "e": ("edit the rule", BLUE),
           "r": ("reject", VERMILLION), "y": ("accept", SKY_BLUE), "d": ("discard", VERMILLION)}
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


_FINDINGS: dict[tuple, list[dict]] = {}
_CARD_FINDINGS = 8   # a card shows the first few; the brief carries every one


def _why(p: dict) -> str:
    """The proposal's summary without the rule it starts with: "Agents broke it in 4 sessions (5 findings)"."""
    why = p["summary"].removeprefix(p["rule"] + ": ")
    return why[:1].upper() + why[1:]


def describe_rule(record: dict, p: dict, findings: _t.Sequence[dict], *, width: int = _MAX_WIDTH,
                  use_colour: bool = True) -> list[str]:
    """The card for one rule proposal: the section, what to do about it, and the findings behind it."""
    file, _, heading = p["rule"].partition(" → ")
    out = [f"  {_col(ORANGE, p['kind'], use_colour=use_colour)}  {_col(_BOLD, file + ' → ' + heading, use_colour=use_colour)}",
           "", "  " + _col(BLUE, "Proposal", use_colour=use_colour)]
    out += _paragraph(f"{_why(p)}. {_RULE_HOW[p['kind']]}", width=width, use_colour=use_colour)
    cases = p.get("cases") or []
    out += ["", "  " + _col(GREY, f"Cases ({len(cases)})" if cases else f"Findings ({len(p['sources'])})",
                            use_colour=use_colour)]
    texts = ([' '.join(_case_line(c).split())[:300] for c in cases] if cases else
             [f"{f.get('file') or f.get('slug')}: {' '.join(str(f.get('desc', '')).split())[:300]}" for f in findings])
    for text in texts[:_CARD_FINDINGS]:
        wrapped = [_highlight(ln, use_colour=use_colour) for ln in _wrap_desc(
            text, width=width, indent="      ", first_prefix="    • ").splitlines()]
        if wrapped:
            wrapped[0] = "    " + _col(_DIM, "•", use_colour=use_colour) + wrapped[0][5:]
        out += wrapped
    if len(texts) > _CARD_FINDINGS:
        out.append("    " + _col(_DIM, f"… {len(texts) - _CARD_FINDINGS} more; the session gets them all",
                                 use_colour=use_colour))
    return out


def describe(record: dict, item: dict, *, width: int = _MAX_WIDTH, use_colour: bool = True,
             evidence: bool = True) -> list[str]:
    """The card for one bug: where it is, then the agent's question (a decide item) or the bug and what
    verify found (a work item), the answer or recommendation, and the evidence. A rule item's card is
    `describe_rule`'s; a bundle's is every bug's card without its evidence (the session gets it)."""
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
    if item["kind"] == "rule":
        p = next(p for p in record.get("proposals", []) if p["id"] == item["ref"])
        key = tuple(p["sources"])
        if key not in _FINDINGS:   # a repaint (scroll, resize) doesn't re-read the log
            _FINDINGS[key] = source_findings(p["sources"])
        return describe_rule(record, p, _FINDINGS[key], width=width, use_colour=use_colour)
    b = next(b for b in record.get("bugs", []) if b["id"] == item["ref"])
    v = b.get("verify") or {}
    where = _record.bug_location(b)
    verdict = v.get("verdict") or b.get("status", "?")
    head = (f"  {_col(_VERDICT_COLOUR.get(verdict, YELLOW), verdict, use_colour=use_colour)}  "
            f"{_col(_BOLD, where, use_colour=use_colour)}  "
            + _col(_DIM, f"{b.get('branch') or ('run ' + str(b.get('run') or '?') if b.get('review') else str(b.get('runs') or 1) + ' agent run(s)' if b.get('kind') == 'agent_run' or b.get('log_key') else '?')}"
                         f" · {b['key']}", use_colour=use_colour))
    out = [head]
    note = _issues.issue_note(record, b, repo_slug())
    if note:
        out.append("  " + _col(_DIM, note, use_colour=use_colour))
    decide = item["kind"] == "decide"
    auto = auto_row(b)
    staged = auto_tree(b)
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
              path: pathlib.Path | None = None, use_colour: bool = True, width: int | None = None,
              fullscreen: bool = False, launch: _t.Callable[[str, pathlib.Path], str | None] = default_launch,
              cwd: pathlib.Path | None = None, older: _t.Sequence[dict] = (),
              newest: str | None = None, test_data: pathlib.Path | None = None,
              cuts: pathlib.Path | None = None,
              landed: _t.Callable[[dict, _t.Collection[str]], _t.Collection[str]] = landed_since_pass,
              show_all: bool = False) -> int:
    """Walk the queue; returns how many answers were recorded this session (net of undos). `older`:
    the records before this one, whose late answers count as answers here (`apply_reviews`).
    `newest`: the newest pass record's date when it isn't this one; every screen then says this record
    is superseded, since answers given on the newer one don't show here.

    The queue is re-read after every answer, so a decide bug kept open joins the work list at once,
    and a bundle (`bundles`) once its file or branch has another open bug. A bundle's `fix now` records
    a fix session on each of its bugs, and one undo takes them all back.
    `fullscreen` (a terminal) repaints one card per screen, like `pixi run recital-console`; off, the
    cards scroll, which is what a pipe or a test reads. `launch` starts a fix session (`default_launch`)
    in `cwd`, by default the `workspace()` the owner starts sessions in. `press` reads the answer key
    (`read_key` on a terminal, no Enter); `read` reads a line: the typed answer, and the key when
    `press` is None. Full screen, PgUp/PgDn and ↑/↓ (the wheel) scroll a card taller than the terminal, and every paint
    re-measures it, so a resize (`RESIZE` from `press`) re-wraps the card.
    The staged fixture cuts (`cut_items`, read from `cuts`, accepted into `test_data`) come first: each
    is a quick look, and it unblocks the tests waiting on it.
    Work that needs no session (`settle`) isn't offered: a bug a commit on main names (`landed` looks
    once, at the start), and the `--auto` `not_real` ones come as one `agreed` card. Nor is work `--auto`
    still has in hand (`queued_for_auto`), unless `show_all`: the title counts it.
    """
    press = press or read
    fixed_width = width

    def size() -> tuple[int, int]:
        cols, rows = _terminal_size((_MAX_WIDTH, 40))
        return fixed_width or min(cols, _MAX_WIDTH), rows
    base = record

    tried = read_auto()
    on_main = landed(record, {b["key"] for b in record.get("bugs", []) if b["status"] == "open"})

    def state() -> tuple[dict, list[dict], int]:
        rec = apply_reviews(base, read_reviews(path), older)
        left = [it for it in pending(rec, read_reviews(path), older) if (it["kind"], it["ref"]) not in skipped]
        left, gone[:] = settle(rec, left, tried, on_main, apart)
        if not show_all:
            held = queued_for_auto(base, read_reviews(path), older, tried, newest)
            queued[:] = [it["ref"] for it in left if it["kind"] == "work" and it["ref"] in held]
            left = [it for it in left if not (it["kind"] == "work" and it["ref"] in held)]
        staged = [it for it in cut_items(test_data, cuts) if ("cut", it["ref"]) not in skipped]
        return rec, staged + bundles(rec, left, apart), len(items_of(rec))

    skipped: set[tuple[str, str]] = set()
    apart: set[str] = set()   # bundled or agreed bugs the owner asked to see one by one
    gone: list[str] = []   # pending work a commit on main names: not offered (`settle`)
    queued: list[str] = []   # pending work `--auto` still has in hand: not offered (`queued_for_auto`)
    rec, items, total = state()
    counts = {k: sum(it["kind"] == k for it in items) for k in ANSWERS}
    work = counts["work"] + sum(len(it["refs"]) for it in items if it["kind"] in ("bundle", "agreed"))
    sessions = f" in {counts['work'] + counts['bundle']} session(s)" if counts["bundle"] else ""
    title = (_col(_BOLD, "Weekly judge review", use_colour=use_colour) + "  "
             + _col(_DIM, f"{record['date']} · {counts['decide']} to decide · {work} to work{sessions}"
                    + (f" · {counts['rule']} rule proposal(s)" if counts["rule"] else "")
                    + (f" · {counts['cut']} fixture cut(s)" if counts["cut"] else ""), use_colour=use_colour))
    if gone:
        title += "\n" + _col(_DIM, f"  {len(gone)} not shown: a commit on main names them ({', '.join(gone)}); "
                                   "verify re-checks them", use_colour=use_colour)
    if queued:
        title += "\n" + _col(_DIM, f"  {len(queued)} not shown: queued for the nightly --auto fix, or its PR waits on "
                                   "a CI re-check (`--all` shows them)", use_colour=use_colour)
    if newest and newest != record["date"]:
        title += "\n" + _col(YELLOW, f"  superseded by {newest}: answers given there don't show here",
                             use_colour=use_colour)
    # an empty step reads like a quiet week here: the record's `run.failed` says which didn't run
    for step, why in ((record.get("run") or {}).get("failed") or {}).items():
        title += "\n" + _col(YELLOW, f"  {step} failed this pass ({_record.one_line(why)})"
                             + (": no rule proposals" if step == "rules" else ""), use_colour=use_colour)
    if not items:
        print(title, file=out)
        print(_col(SKY_BLUE, "  nothing to review: every open bug, rule proposal and fixture cut is answered",
                   use_colour=use_colour), file=out)
        return 0
    done: list[tuple[list[dict], str, str]] = []   # (event rows, key, card ref) per answer this session, for undo
    acted: list[str] = []   # fixture cuts accepted or discarded this session
    status = ""   # the last answer, shown under the title of the next card
    if fullscreen:
        out.write(_ENTER)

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
                    rows, prev_key, prev_ref = done.pop()
                    for prev in rows:
                        append_review(prev["event"], prev["record"], prev["ref"], None, corrects=prev["id"], path=path)
                    status = _col(REDDISH_PURPLE, f"  ↺ undid {prev_ref} = {_LABELS[prev_key][0]}",
                                  use_colour=use_colour)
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
                if key == "a" and not note:
                    status = _col(YELLOW, "  empty answer: nothing recorded", use_colour=use_colour)
                elif key in ("f", "e"):
                    if key == "f":
                        bugs = [next(b for b in rec["bugs"] if b["id"] == r) for r in refs]
                        brief = bundle_brief(rec, bugs) if kind == "bundle" else fix_brief(rec, bugs[0])
                    else:
                        p = next(p for p in rec["proposals"] if p["id"] == item["ref"])
                        brief = rule_brief(rec, p, source_findings(p["sources"]))
                    if fullscreen:   # the session gets the real screen; the queue comes back after
                        out.write(_LEAVE)
                        out.flush()
                    failed = launch(brief, cwd or workspace())
                    if fullscreen:
                        out.write(_ENTER)
                    if failed:
                        status = _col(YELLOW, f"  {failed}", use_colour=use_colour)
                    else:
                        done.append(([append_review(event, record["date"], r, value, path=path) for r in refs],
                                     key, label_ref))
                        status = _col(BLUE, f"  ✓ {label_ref} → {'fix' if key == 'f' else 'rule'} session ended",
                                      use_colour=use_colour)
                else:   # an `agreed` card answers each of its bugs; one undo takes them all back
                    done.append(([append_review(event, record["date"], r, value, note=note, path=path)
                                  for r in refs], key, label_ref))
                    label, colour = _LABELS[key]
                    status = _col(colour, f"  ✓ {label_ref} → {label}", use_colour=use_colour)
            rec, items, total = state()
    finally:
        if fullscreen:
            out.write(_LEAVE)
            out.flush()
    left_n = (len(pending(apply_reviews(base, read_reviews(path), older), read_reviews(path), older)) - len(gone)
              + len(cut_items(test_data, cuts)))
    answered = sum(len(rows) for rows, _, _ in done) + len(acted)   # per bug: a bundle's fix now answers each
    if fullscreen:   # the alternate screen is gone; leave the outcome in the shell
        print(title, file=out)
    elif status:
        print(status, file=out)
    print(_hr(f"{answered} answered this session · " + (f"{left_n} left" if left_n else "nothing left"), size()[0],
              use_colour=use_colour), file=out)
    print(_col(_DIM, "  the next weekly pass applies these", use_colour=use_colour), file=out)
    return answered


def _running() -> str:
    """The run holding the lock, as `auto_run` saw it last."""
    line = auto_run.status_line()
    return line[1] if line else "see pixi run recital-console"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--date", help="record to review (default: the newest pass record)")
    ap.add_argument("--auto", action="store_true", help="work the `fix` bugs unattended, one PR per session")
    ap.add_argument("--limit", type=int, default=None, help="--auto: at most this many sessions (default: all)")
    ap.add_argument("--dry-run", action="store_true", help="--auto: print the briefs, run nothing")
    ap.add_argument("--until", type=float, default=None,
                    help="--auto: start no session after this time (epoch seconds); the running one finishes")
    ap.add_argument("--detach", action="store_true",
                    help="--auto: run in the background, free of this terminal; log in the cron folder, "
                         "progress on `pixi run recital-console`")
    ap.add_argument("--all", action="store_true",
                    help="also show the work `--auto` still has in hand (queued for the nightly window, or a PR "
                         "waiting on a CI re-check)")
    ap.add_argument("--resume-stopped", action="store_true",
                    help="--auto: take up the worktrees an earlier run fixed but stopped before recital "
                         "(no new fix sessions)")
    args = ap.parse_args(argv)
    if args.resume_stopped and not args.auto:
        print("judge-review: --resume-stopped goes with --auto", file=sys.stderr)
        return 2
    if args.detach and (not args.auto or args.dry_run):
        print("judge-review: --detach is for a real --auto run (not --dry-run)", file=sys.stderr)
        return 2
    try:
        if args.date:
            older = _record.pass_records(before=args.date)
            record = apply_reviews(_record.load(_record.store_root() / f"{args.date}.json"), read_reviews(), older)
        else:
            records = applied_pass_records()
            if not records:
                print(f"judge-review: no run records in {_record.store_root()}", file=sys.stderr)
                return 1
            record, older = records[-1], records[:-1]
    except _record.RecordError as e:
        print(f"judge-review: {e}", file=sys.stderr)
        return 1
    if record.get("kind") == "failure":
        print(f"judge-review: {record['date']} is a failure record; nothing to review", file=sys.stderr)
        return 1
    newest = (_record.pass_records() or [{}])[-1].get("date")
    if args.auto:
        if record["date"] != newest:
            # a newer record carries these bugs with the answers given since: an older one would redo them
            print(f"judge-review --auto: {record['date']} isn't the newest record ({newest}); --auto works "
                  "only the newest", file=sys.stderr)
            return 1
        auto_fix = _load_sibling("auto_fix")
        work = auto_fix.resume_run if args.resume_stopped else functools.partial(auto_fix.run, older=older)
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
                work(record, limit=args.limit, until=args.until, tracker=tracker, out=sys.stdout)
            except RateLimited as e:
                tracker.finish("usage limit")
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
              older=older, newest=newest, show_all=args.all)
    return 0


if __name__ == "__main__":
    sys.exit(main())
