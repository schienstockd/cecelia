#!/usr/bin/env python3
"""The judge's one list: the open issues on GitHub, as the bugs verify, the fixer and `judge-review` work.

GitHub is the truth for what is open, its text and its labels. Beside it, `backlog.json` (next to the
effectiveness log) keeps what stays off GitHub or saves a call, per issue: verify's whole answer, the
maintainer's answer, when a fix session started. Losing the file costs verifying again, and the maintainer
answering again.

On the list: every open issue the maintainer's account wrote with the label `agent-found` (`agent_found.py`)
or `judge-bug` (the weekly judge's, until December 2026), and one of the maintainer's own once it has the label
`bug`. Not a `test-gap`: those are answered at the commit (docs/todo/JUDGE_BACKLOG_PLAN.md, D3).

An issue's way through (D4, D5, D7):

- Verified once, before a fix is tried (`settle_verdict`). Not a defect, already fixed, can't happen today
  (`guard`), or neither a wrong result nor something anyone hit (`declined`): closed with the reason. A question
  for the maintainer: labelled `decide`.
- Fixed by a PR that says `Fixes #N`, so merging it closes the issue. An open PR that says so keeps it out of
  the queue. An issue open again after its PR merged is verified and worked afresh.
- A failed attempt is a comment on it (`note_attempt`); after `review.AUTO_ATTEMPTS` it is the maintainer's.
- Over `OTHERS_CAP` issues that aren't wrong results, the least important are closed `declined` (`enforce_cap`).

The maintainer's own issues are never closed here: a verdict that would close one asks instead.
"""
from __future__ import annotations

import datetime as _dt
import importlib.util as _importlib_util
import json
import pathlib
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.git_context import git_output, is_changed_file  # noqa: E402
from cecelia.effectiveness.log import append_event, read_events  # noqa: E402
from cecelia.effectiveness.public_text import closes, defuse, show_tags  # noqa: E402
from cecelia.effectiveness.recital import is_result_path, repo_result_paths  # noqa: E402
from cecelia.effectiveness.state import state_dir  # noqa: E402
from cecelia.utils.atomic_io import write_json_atomic  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_issues = _load_sibling("issues")
_agent_found = _load_sibling("agent_found")
_bugs = _load_sibling("bugs")
_run_reviews = _load_sibling("run_reviews")

STATE_SCHEMA = 1
#: Who filed it, and the maintainer's own way in.
AGENT_LABELS = (_issues.AGENT_FOUND_LABEL, _issues.LEGACY_LABEL)
OWN_LABEL = "bug"
SKIP_LABEL = "test-gap"
#: A user reported it (docs/USER_REPORTS.md): the cap never closes one.
USER_LABEL = "user-report"
#: The most open issues that aren't wrong results (D5: 25); None: no cap. Off until the maintainer
#: decides on it (docs/todo/ISSUE_FILING_PLAN.md I4).
OTHERS_CAP: int | None = None
#: A fix session started by hand keeps its bug off the queue this long without an open PR.
SESSION_DAYS = 7
#: What a bug's `desc` keeps of a long body, and again of its evidence: verify gets the rest by reading the code.
DESC_MAX = 4000
#: How far back the stranded-commit check looks for merged PRs.
STRANDED_DAYS = 14

_LEGACY_TITLE = re.compile(r"^\[([\w-]+)\] \w+: ")
#: The weekly judge's key of an issue that got a plain title, in its footer: earlier `--auto` attempts are kept under it.
_JUDGE_KEY = re.compile(r"^Judge key: `([\w-]+)`$", re.M)
_LEGACY_FINDING = re.compile(r"^\*\*Finding\*\* \(reviewer output, quoted\):\n+((?:^>.*\n?)+)", re.M)
PR_NUMBER = re.compile(r"/pull/(\d+)")


# ── what stays on this machine ─────────────────────────────────────────────────────────────────

def state_path() -> pathlib.Path:
    return state_dir() / "backlog.json"


def auto_path() -> pathlib.Path:
    """`auto_fix.jsonl`: what each `--auto` session said about each bug."""
    return state_dir() / "auto_fix.jsonl"


def read_auto(path: pathlib.Path | None = None) -> dict[str, dict]:
    """Bug key → the latest `--auto` outcome for it."""
    return {row["key"]: row for row in read_events(path or auto_path()) if row.get("key")}


def stopped_trees(auto: dict[str, dict]) -> dict[str, list[dict]]:
    """Worktree → the rows (`read_auto`) of the fixes that stopped in it before their commit: the ones
    `auto_fix.expire_stranded` ends, and `prune_worktrees` therefore leaves to it."""
    by_tree: dict[str, list[dict]] = {}
    for row in auto.values():
        if row.get("tree") and row.get("outcome") == "left" and row.get("stage", "staged") in ("staged", "recital"):
            by_tree.setdefault(row["tree"], []).append(row)
    return by_tree


def read_state(path: pathlib.Path | None = None) -> dict:
    path = path or state_path()
    try:
        state = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return _first_state()
    return state if state.get("schema") == STATE_SCHEMA else _first_state()


def _last_swept() -> dict:
    """The newest pass record that lists bugs: the weekly judge's last one before the issues took over."""
    return next((r for r in reversed(_record.pass_records()) if r.get("bugs")), {})


def _first_state() -> dict:
    """The state of a machine with none: what the weekly judge's last record says of the issues it filed (verify's
    answers, the maintainer's), and the answers `review.jsonl` holds that no pass applied."""
    record = _last_swept()
    said: dict[tuple[str, str], dict] = {}
    for r in read_events(state_dir() / "review.jsonl"):
        if r.get("record") == record.get("date"):
            said[r["event"], r["ref"]] = r
    issues = {}
    for b in record.get("bugs", []):
        n = (b.get("issue") or {}).get("number")
        if not n or b.get("status") != "open":
            continue
        answer, work = said.get(("bug_status", b["id"])) or {}, said.get(("bug_work", b["id"])) or {}
        issues[str(n)] = {k: v for k, v in {
            "verify": b.get("verify") if not b.get("reverify") else None,
            "answered": b.get("owner_decision") == "open" or answer.get("value") == "open",
            "owner_answer": answer.get("note") or b.get("owner_answer"),
            "wont_fix": answer.get("value") == "wont_fix",
            "fix_session": work.get("ts") if work.get("value") else b.get("fix_session")}.items() if v}
    return {"schema": STATE_SCHEMA, "issues": issues, "stranded": {}}


def write_state(state: dict, path: pathlib.Path | None = None) -> None:
    write_json_atomic(path or state_path(), state, indent=1, sort_keys=True)


def remember(n: int, path: pathlib.Path | None = None, **fields: _t.Any) -> None:
    """Set `fields` of issue `n`; None drops one. Read again first: a night and a terminal may both write."""
    state = read_state(path)
    had = {**state["issues"].get(str(n), {}), **fields}
    state["issues"][str(n)] = {k: v for k, v in had.items() if v is not None}
    write_state(state, path)


def forget_closed(bugs: _t.Iterable[dict], path: pathlib.Path | None = None, now: _dt.datetime | None = None) -> None:
    """Drop what is kept of each issue no longer on the list (`bugs`), but for `closed`, when that was first seen.
    One reopened after it starts afresh (D7): no old answer, and no attempt from before counts (`load`)."""
    state, on = read_state(path), {str(b["number"]) for b in bugs}
    for n, kept in state["issues"].items():
        if n not in on and set(kept) != {"closed"}:
            state["issues"][n] = {"closed": stamp(now)}
    write_state(state, path)


# ── the list ───────────────────────────────────────────────────────────────────────────────────

def _origin(row: dict) -> dict:
    """What the local log adds to an issue filed from it: verify judges a repeated error and a run review by
    rules of their own, and a raw error stays off GitHub."""
    p = row["payload"]
    kind = p.get("kind")
    return {"log_key": p["key"], "runs": int(p.get("runs") or 1), "commit": row.get("commit"),
            "marker": {"repeat": "repeated agent error", "review": "run review"}.get(kind, "agent run"),
            **({kind: True} if kind in ("repeat", "review") else {}),
            **{f: p[f] for f in ("tool", "error", "template", "cause", "note", "guide", "project", "entry",
                                 "section", "run") if p.get(f)}}


def bug_of(issue: dict, kept: dict, logged: _t.Mapping[str, dict] = {}, reproduced: _t.Collection[int] = (),
           found: _t.Sequence[str] = ()) -> dict:
    """One open issue (GitHub's row) as a bug. `kept`: its entry in the state; `logged`: the newest local log
    row by key; `reproduced`: issues a reproduced result finding was filed as; `found`: the evidence the log has."""
    n, title, body = issue["number"], issue["title"], (issue.get("body") or "").replace("\r\n", "\n")
    labels = _agent_found.label_names(issue)
    legacy = _LEGACY_TITLE.match(title)
    where = _agent_found.WHERE.search(body)
    keyed = legacy or _JUDGE_KEY.search(body)
    quoted = _LEGACY_FINDING.search(body)
    text = _agent_found.WHERE.sub("", body.split("\n---\n")[0], count=1).strip()
    if quoted and legacy:   # the rest of such a body is verify's answer, kept in the state
        also = [m[0] for m in _agent_found.ALSO.finditer(text)]
        text = "\n".join([*(ln.removeprefix(">").strip() for ln in quoted[1].strip().splitlines()), *also])
    named = _agent_found.LOG_KEY.search(text)
    row = logged.get(named[1] if named else legacy[1] if legacy else "")
    own_error = _origin(row) if row and row["event"] == _run_reviews.EVENT else {}
    if own_error:
        text += f"\n\nThe log says: {row['payload'].get('desc')}"
    desc = text if legacy else f"{title}\n\n{text}".strip()
    desc = desc[:DESC_MAX] + (" …" if len(desc) > DESC_MAX else "")
    if found:   # each its share, so a place added later isn't cut off by a long first one
        desc += "\n\nThe evidence, from the local log:\n" + "\n\n".join(f[:DESC_MAX // len(found)] for f in found)
    verify = kept.get("verify")
    if (verify or {}).get("verdict") not in ("fix", "decide"):   # closed on that answer, so someone reopened it
        verify = None
    decide = (verify or {}).get("verdict") == "decide"
    # taking the label off on GitHub answers it too: go with the recommendation (`labelled`: it was put on)
    asked = not kept.get("answered") and (_issues.DECIDE_LABEL in labels or decide and not kept.get("labelled"))
    return {"id": f"#{n}", "key": keyed[1] if keyed else f"issue-{n}", "number": n, "title": title,
            "kind": "agent_found", "marker": "agent found", "status": "open", "labels": labels,
            "file": where[1] if where else None if own_error or n in reproduced else _record.NO_FILE,
            "line": int(where[2]) if where else 0, "desc": desc,
            "where_at": _agent_found.linked_commit(where[0]) if where else None,
            "first_seen": issue["created_at"][:10], "logged": issue["created_at"],
            "area": next((_issues._areas.LABELS[x] for x in labels if x in _issues._areas.LABELS),
                         _issues._areas.issue_area(where[1] if where else None, title)),
            "wrong_result": _issues.WRONG_RESULT_LABEL in labels, "hit": _issues.HIT_LABEL in labels,
            "own": not set(labels) & set(AGENT_LABELS), "asked": asked,
            "answered": bool(kept.get("answered") or decide and not asked),
            **({"verify": verify} if verify else {}),
            **{k: kept[k] for k in ("owner_answer", "fix_session") if kept.get(k)},
            **({"owner_only": True} if n in reproduced or (named and named[1].startswith("result-")) else {}),
            **own_error}


def is_test_gap(title: str, labels: _t.Collection[str]) -> bool:
    """A missing test: the commit's own check, never work for the nights (D3). Its issue is left as it is."""
    return SKIP_LABEL in labels or title.startswith("[tv-")


def wrong(b: dict) -> bool:
    """A wrong result: labelled so, or verify's impact says it is one."""
    return bool(b.get("wrong_result")) or _record.impact(b) == "result"


def merges_alone(b: dict) -> bool:
    """Its fix may merge with no one looking, unless the files it changes say otherwise (`kept_for_owner`): it changes no result, by
    its label or its impact, and its impact is known."""
    return _record.impact(b) in _record.AUTO_MERGE_IMPACTS and not wrong(b)


UNREAD = "its changed files can't be read"


def kept_for_owner(files: _t.Iterable[str]) -> str:
    """Why a fix that changes `files` isn't merged unread, whatever its bugs are labelled; "" when it may be. A file can change
    a result (`is_result_path`, the result review's own list), or is the judge's, recital's or the night's (`agent_found.OWN_TOOLS`).
    With no file, or no list, nothing shows that it is harmless."""
    files = sorted(set(filter(None, files)))
    if not files:
        return UNREAD
    if not (globs := repo_result_paths(_REPO)):
        return "the list of result paths can't be read"
    for what, held in (("can change results", [f for f in files if is_result_path(f, globs)]),
                       ("the judge's own tooling", [f for f in files if _agent_found.OWN_TOOLS.match(f)])):
        if held:
            return f"it touches {held[0]}" + (f" and {len(held) - 1} more" if len(held) > 1 else "") + f" ({what})"
    return ""


def rank(b: dict) -> tuple:
    """Where a bug stands on the list, the most important first: wrong results, then by impact, then by age."""
    return (not wrong(b), _record.impact_rank(b), b.get("first_seen") or "", b.get("number") or 0)


def _recent(ts: str | None, now: _dt.datetime) -> bool:
    return bool(ts) and now - _dt.datetime.fromisoformat(ts.replace("Z", "+00:00")) < _dt.timedelta(days=SESSION_DAYS)


def _now() -> _dt.datetime:
    return _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0)


def stamp(now: _dt.datetime | None = None) -> str:
    return (now or _now()).isoformat().replace("+00:00", "Z")


def load(gh: "_issues.Gh | None" = None, *, events: _t.Iterable[dict] | None = None,
         path: pathlib.Path | None = None, auto_log: pathlib.Path | None = None,
         now: _dt.datetime | None = None) -> dict:
    """The list now: `{date, bugs, tried}`, `bugs` in the order they are worked. `tried`: each key's last `--auto`
    outcome that still counts.
    A bug's `pr`: an open PR that will close it; `in_hand`: that, or a fix session started lately, so nobody
    else should start one. A PR `--auto` stopped at (`left`) is not in hand: it waits for the maintainer."""
    gh = gh or _issues.Gh(_issues.repo_slug())
    now = now or _now()
    state = read_state(path)
    logged, reproduced, found = {}, set(), {}
    events = list(read_events() if events is None else events)
    for r in events:
        if r.get("event") in (_run_reviews.EVENT, _agent_found.TEST_EDITED_EVENT):
            logged[r["payload"].get("key") or r["payload"].get("slug")] = r
        elif r.get("event") == _agent_found.EVIDENCE_EVENT:
            found.setdefault(r["payload"]["number"], []).append(r["payload"]["text"])
    reproduced = _bugs.reproduced_issues(events)
    rows = gh.issues(gh.login(), state="open")
    prs = [i for i in rows if "pull_request" in i]
    stranded = {had["number"] for had in state["stranded"].values()}
    tried = read_auto(auto_log)
    bugs = []
    for i in rows:
        labels = set(_agent_found.label_names(i))
        if "pull_request" in i or not labels & {*AGENT_LABELS, OWN_LABEL} or is_test_gap(i["title"], labels):
            continue
        b = bug_of(i, state["issues"].get(str(i["number"]), {}), logged, reproduced,
                   found.get(i["number"], ()))
        last = tried.get(b["key"]) or {}
        # a PR that only mentions the number or the key says nothing: reviews quote both
        its = PR_NUMBER.search(last.get("pr_url") or "")   # one from before they said `Fixes`
        b["pr"] = next((p["number"] for p in prs if b["number"] in closes(p.get("body") or "")
                        or its and int(its[1]) == p["number"]), None)
        if last.get("ts", "") < state["issues"].get(str(b["number"]), {}).get("closed", ""):   # `forget_closed`
            tried.pop(b["key"], None)
            last = {}
        if b["number"] in stranded:
            b["stranded"] = True
        if last.get("outcome") == "fixed" and not b["pr"] and its:
            merged = gh.pull(int(its[1])).get("merged_at")
            if merged:   # seen again after its fix (D7): the old attempts and the old answer don't count
                tried.pop(b["key"])
                if (b.get("verify") or {}).get("date", "") <= merged[:10]:
                    b.pop("verify", None)
        b["in_hand"] = ((bool(b["pr"]) and last.get("outcome") != "left")
                        or _recent(b.get("fix_session"), now) and last.get("outcome") not in ("left", "failed"))
        bugs.append(b)
    return {"date": now.date().isoformat(), "bugs": sorted(bugs, key=rank), "tried": tried}


# ── what the judge says on an issue ────────────────────────────────────────────────────────────

def close(gh: "_issues.Gh", n: int, *, done: bool, why: str, label: str | _t.Sequence[str] | None = None) -> None:
    if label:
        gh.label(n, add=[label] if isinstance(label, str) else label)
    gh("issue", "close", str(n), "--reason", "completed" if done else "not planned", "--comment", why)


def _say(b: dict, lead: str, text: str, uids: _t.Collection[str]) -> str:
    return _issues.safe(f"{lead} {show_tags(defuse(text, uids))}".strip(), lead, uids)


#: Places in verify's evidence: `path:12`, `path:12-20`, `path:12,31-40`.
_CITED = re.compile(r"([\w./-]+\.\w+):(\d+(?:-\d+)?(?:,\d+(?:-\d+)?)*)")


def verified_commit(v: dict, file: str, line: int) -> str | None:
    """The commit verify read, when its evidence names exactly this line. A range round it is no proof: a finding's line
    comes from the change it reviewed, and may be another one there."""
    named = any(is_changed_file(m[1], {file}) and str(line) in m[2].split(",") for m in _CITED.finditer(v.get("evidence") or ""))
    return v.get("sha") if named else None


def merge_repeat(gh: "_issues.Gh", b: dict, uids: _t.Collection[str] = (), path: pathlib.Path | None = None,
                 log_path: pathlib.Path | None = None) -> bool:
    """Close `b` into the older issue verify says has its cause (`same_as`), its places added there; False when that
    one can't take them: closed since, being fixed, or the maintainer's."""
    n, older = b["number"], b["verify"]["same_as"]
    if b["own"] or b.get("owner_only") or b["file"] in (None, _record.NO_FILE):
        return False
    short = _agent_found.clip
    sites = [(f"{b['file']}:{b['line']}", short(b["title"], _agent_found.SITE_WORDS)),
             *((f"{m[1]}:{m[2]}", short(m[3], _agent_found.SITE_WORDS)) for m in _agent_found.ALSO.finditer(b["desc"]))]
    had = [(b["file"], b["line"], b.get("where_at")),   # each keeps the link it had
           *((m[1], int(m[2]), _agent_found.linked_commit(m[0])) for m in _agent_found.ALSO.finditer(b["desc"]))]
    at = {f"{file}:{line}": commit or verified_commit(b["verify"], file, line) for file, line, commit in had}
    try:
        _agent_found.add_sites(gh, older, sites, commit_of=at.get, found=b["desc"], uids=uids, path=path, log_path=log_path,
                               labels=[label for label, on in ((_issues.WRONG_RESULT_LABEL, b["verify"].get("wrong_result")),
                                                               (_issues.HIT_LABEL, b["hit"])) if on])
    except _agent_found.AgentFoundError as e:
        print(f"judge: {b['id']} has the cause of issue {older}, but stays: {e}", file=sys.stderr)
        return False
    close(gh, n, done=False, why=f"The same cause as issue {older}, which lists this place now.", label=_issues.DUPLICATE_LABEL)
    if b.get("log_key"):   # the next time a run hits it, the older issue is the one to look at
        append_event(_agent_found.FILED_EVENT, {"key": b["log_key"], "row_ts": "", "number": older, "runs": b["runs"]},
                     session="judge", commit=None, branch=None, log_path=log_path)
    remember(n, path, verify=b["verify"])
    return True


#: The most words of verify's comment, without its first line; `judge-review` shows the whole answer.
COMMENT_WORDS = 60


def _answer_text(v: dict, ask: bool) -> str:
    """Verify's answer for the issue, `COMMENT_WORDS` at most. Its evidence stays in the state."""
    fields = (("Question", "question"), ("Recommendation", "recommendation"), ("Effect", "effect")) if ask else (
        ("Effect", "effect"), ("Who hits it", "who_hits"), ("Recommendation", "recommendation"))
    out, left = [], COMMENT_WORDS
    for label, key in fields:
        if v.get(key) and left > 0:
            out.append(f"**{label}:** {_agent_found.clip(v[key], left)}")
            left -= len(v[key].split())
    return "\n\n".join(out)


def settle_verdict(gh: "_issues.Gh", b: dict, uids: _t.Collection[str] = (), path: pathlib.Path | None = None,
                   log_path: pathlib.Path | None = None) -> str:
    """Put verify's answer on `b`'s issue: `closed` with the reason, `merged` into an older issue with its cause,
    `asked` (the maintainer's `decide`), or `kept`, to be fixed. The state is written last, so one GitHub refused is
    verified again."""
    n, v = b["number"], b["verify"]
    verdict, seen = v["verdict"], f"Checked against `{(v.get('sha') or '')[:8]}`:"
    if v.get("same_as") and verdict in ("fix", "decide") and merge_repeat(gh, b, uids, path, log_path):
        return "merged"
    evidenced = b["wrong_result"] or b["hit"]
    shut: tuple | None = None   # (done, lead, text, label)
    if verdict == "fixed":
        shut = True, f"{seen} fixed already.", v.get("effect", ""), None
    elif verdict == "dismiss":
        shut = False, f"{seen} not a defect.", v.get("effect", ""), None
    elif verdict == "guard":
        shut = (False, f"{seen} it can't happen today.", f"It could once {v['trigger']}" if v.get("trigger") else "",
                _issues.GUARD_LABEL)
    elif v.get("ordinary") is False and not b["hit"]:
        shut = False, f"{seen} real, but ordinary use doesn't hit it.", v.get("who_hits", ""), \
            (_issues.DECLINED_LABEL, _issues.GUARD_LABEL)
    elif evidenced and not v.get("wrong_result") and not b["hit"]:
        shut = (False, f"{seen} real, but neither a wrong result nor something anyone hit.", v.get("effect", ""),
                _issues.DECLINED_LABEL)
    if shut and not b["own"] and (shut[0] or not b.get("owner_only")):
        done, lead, text, label = shut
        close(gh, n, done=done, why=_say(b, lead, text, uids), label=label)
        remember(n, path, verify=v)
        return "closed"
    if shut:
        v = {**v, "verdict": "decide", "question": f"{shut[1]} {shut[2]} Close it?".replace("  ", " ")}
    result = _issues.WRONG_RESULT_LABEL
    gh.label(n, add=[result] if v.get("wrong_result") and not b["wrong_result"] else [],
             remove=[result] if b["wrong_result"] and not v.get("wrong_result") else [])
    ask = v["verdict"] == "decide"
    text = show_tags(defuse(_answer_text(v, ask), uids)) + (f"\n\nSame cause as issue {v['same_as']}." if v.get("same_as") else "")
    lead = f"{seen} real." + (" It needs the maintainer's answer (`pixi run judge-review`)." if ask else "")
    gh("issue", "comment", str(n), "--body-file", "-", input=_issues.safe(f"{lead}\n\n{text}", lead, uids) + "\n")
    if ask:
        gh.label(n, add=[_issues.DECIDE_LABEL])
    remember(n, path, verify=v, answered=None, labelled=ask or None)
    return "asked" if ask else "kept"


def live_wrong(f: dict) -> bool:
    """Verify calls the finding a live wrong result."""
    v = f.get("verify") or {}
    return v.get("verdict") in ("fix", "decide") and bool(v.get("wrong_result"))


def finding_title(f: dict) -> str:
    """A reviewer's finding as an issue title: its first sentence."""
    first = re.split(r"(?<=[.!?])\s", " ".join(f["desc"].replace("`", "").replace("**", "").split()), maxsplit=1)[0]
    return (first if len(first) <= 100 else first[:97].rsplit(" ", 1)[0] + " …").rstrip(".")


def file_finding(gh: "_issues.Gh", f: dict, uids: _t.Collection[str], *, why: str, reproduced: str | None = None,
                 path: pathlib.Path | None = None, log_path: pathlib.Path | None = None) -> int | None:
    """The issue of a reviewer's finding (`file`, `line`, `desc`) that is live after all, `why` in the local log; verify's
    answer, when it has one, goes on it, so it isn't asked twice. `reproduced`: the slug of one a reviewer reproduced, which only the maintainer closes
    (D4); its own earlier issue is found by the slug: an open one is left, one that was fixed reopens, one the maintainer
    declined stays closed. None in a dry run."""
    v = f.get("verify") or {}
    text = (f"{_agent_found.WRONG_RESULT}: {_agent_found.clip(v.get('effect') or f['desc'], 25)}"
            + (f"\n{_agent_found.WHO}: {_agent_found.clip(v['who_hits'], 20)}" if v.get("who_hits") else "")
            + (f"\n\nLog key: `{reproduced}`" if reproduced else ""))
    where = f"{f['file']}:{f['line']}" if f.get("file") and f.get("line") else None
    had = max((i for i in gh.issues(gh.login(), label=_agent_found.LABEL)
               if (m := _agent_found.LOG_KEY.search(i.get("body") or "")) and m[1] == reproduced),
              key=lambda i: (i["state"] == "open", i["number"]), default=None) if reproduced else None
    if had:
        n, what = had["number"], "open"
        if had["state"] != "open" and had.get("state_reason") != "not_planned":
            gh("issue", "reopen", str(n), "--comment", "Seen again: the wrong result is back.")
            _agent_found.keep_evidence(n, f"{f['desc']}\n\n{why}", log_path)
            what = "reopened"
    else:
        n, what = _agent_found.file_issue(gh, title=finding_title(f), text=text, where=where, uids=uids, new=bool(reproduced),
                                          found=f"{f['desc']}\n\n{why}", log_path=log_path,
                                          commit_of=lambda _: verified_commit(v, f["file"], f["line"]))
    if v and n is not None and what in ("filed", "reopened"):
        settle_verdict(gh, {"number": n, "id": f"#{n}", "verify": v, "wrong_result": True, "hit": False, "own": False,
                            "owner_only": bool(reproduced)}, uids, path, log_path)
    return n


def note_attempt(gh: "_issues.Gh", b: dict, *, outcome: str, reason: str, theirs: bool,
                 uids: _t.Collection[str] = ()) -> None:
    """A failed attempt, on the issue (D7). `theirs`: no further unattended one follows."""
    lead = f"An unattended fix session tried this: {outcome.replace('_', ' ')}."
    text = _say(b, lead, reason, uids) + ("\n\nIt is the maintainer's now (`pixi run judge-review`)." if theirs else "")
    gh("issue", "comment", str(b["number"]), "--body-file", "-", input=text + "\n")


def enforce_cap(gh: "_issues.Gh", bugs: _t.Sequence[dict], cap: int | None = None) -> list[int]:
    """Close the least important of the issues that aren't wrong results until `cap` are open (D5); the numbers
    closed. Never a wrong result, one of the maintainer's own, a user's report, or one being worked."""
    cap = OTHERS_CAP if cap is None else cap
    others = [b for b in bugs if not wrong(b) and not b["own"] and USER_LABEL not in b["labels"]]
    if cap is None or len(others) <= cap:
        return []
    out = []
    for b in sorted((b for b in others if not b.get("in_hand") and not b.get("pr")), key=rank, reverse=True)[:len(others) - cap]:
        close(gh, b["number"], done=False, label=_issues.DECLINED_LABEL,
              why=f"Declined: more than {cap} open issues aren't wrong results, and this is the least important of "
                  "them. It comes back if it turns out to give a wrong result, or if the maintainer reopens it.")
        out.append(b["number"])
    return out


# ── commits a merge never took ─────────────────────────────────────────────────────────────────

def file_stranded(gh: "_issues.Gh", *, sha: str, merged_prs: _t.Callable[[str], list[dict]] | None = None,
                  repo: pathlib.Path = _REPO, now: _dt.datetime | None = None, uids: _t.Collection[str] = (),
                  path: pathlib.Path | None = None) -> list[int]:
    """An issue for the maintainer (`decide`) per branch with commits made after its PR merged, pushed or only
    local, that `sha` lacks; one already filed whose commits landed, or whose branch was deleted, is closed.
    The numbers filed."""
    now = now or _now()
    state, out = read_state(path), []
    for key, had in list(state["stranded"].items()):
        if not _bugs.stranded_commits(had["head"], had["head_oid"], sha, repo, local=had["local"]):
            if had["number"]:
                close(gh, had["number"], done=True, why="The commits are on main, or the branch was deleted.")
            del state["stranded"][key]
            write_state(state, path)
    since = (now.date() - _dt.timedelta(days=STRANDED_DAYS)).isoformat()
    for pr in (merged_prs or (lambda d: _bugs.default_merged_prs(d, repo)))(since):
        merge = (pr.get("mergeCommit") or {}).get("oid")
        if merge and not _bugs._is_ancestor(merge, sha, repo):
            continue   # merged after `sha`: none of its commits are in it
        for local in (False, True):
            n, head, oid = pr.get("number"), pr.get("headRefName"), pr.get("headRefOid")
            key = f"{'local' if local else 'pr'}-{n}"
            commits = [] if key in state["stranded"] else _bugs.stranded_commits(head, oid, sha, repo, local=local)
            if not commits:
                continue
            said = "; ".join(f"`{c[:8]}` {git_output('log', '-1', '--format=%s (%as)', c, cwd=str(repo)) or ''}".rstrip()
                             for c in commits)
            text = (f"{_agent_found.HIT}: {len(commits)} commit(s) {'made on the local branch' if local else 'pushed to'} "
                    f"`{head}` after PR {n} merged never reached main{' and were never pushed' if local else ''}.\n\n"
                    + (f"Push them on a new branch and open a PR, or delete the branch (`git branch -D {head}`)."
                       if local else "Land them in a new PR from that branch, or close this if they were dropped on purpose."))
            try:
                number, _ = _agent_found.file_issue(gh, title=f"Commits left behind on {head} after PR {n} merged", text=text,
                                                    uids=uids, labels=[_issues.DECIDE_LABEL], found=f"The commits: {said}.")
            except (_agent_found.AgentFoundError, _issues.GhError) as e:
                print(f"judge: stranded commits of {head} not filed: {e}", file=sys.stderr)
                continue
            state["stranded"][key] = {"number": number, "head": head, "head_oid": oid, "local": local}
            write_state(state, path)
            out.append(number)
    return [n for n in out if n]


def intake(gh: "_issues.Gh", *, sha: str, events: _t.Sequence[dict], log_path: pathlib.Path | None = None,
           projects: pathlib.Path | None = None, path: pathlib.Path | None = None,
           merged_prs: _t.Callable[[str], list[dict]] | None = None, repo: pathlib.Path = _REPO) -> list[dict]:
    """What only this machine knows, filed before the list is read: the reviews of agent runs people gave since
    (logged first), what the log holds (`agent_found.file_logged`), stranded commits, and the maintainer's last
    won't-fix answers to the weekly judge. Returns the log's rows with the new ones."""
    uids = _issues.known_uids(projects)
    events = list(events)
    if not (path or state_path()).is_file():
        write_state(read_state(path), path)
    events += _run_reviews.log_new(_run_reviews.scan(projects), events, pass_ts=stamp(), log_path=log_path)
    events += _agent_found.settle_swept(gh, events, _last_swept().get("bugs", []), uids=uids, log_path=log_path)
    events += _agent_found.file_logged(gh, events, uids=uids, log_path=log_path)
    file_stranded(gh, sha=sha, merged_prs=merged_prs, repo=repo, uids=uids, path=path)
    refused = [int(n) for n, kept in read_state(path)["issues"].items() if kept.get("wont_fix")]
    # not one the maintainer reopened since, whose old answer is only back because the state file was lost
    still = {i["number"] for i in gh.issues(gh.login(), state="open") if i.get("state_reason") != "reopened"} if refused else set()
    for n in refused:
        if n in still:
            close(gh, n, done=False, why="Closed as won't fix by the maintainer.")
        remember(n, path, wont_fix=None)
    return events
