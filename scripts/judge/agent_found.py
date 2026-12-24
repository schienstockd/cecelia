#!/usr/bin/env python3
"""Agent-found issues: a wrong result or a defect someone hit, left unfixed, gets an issue the judge works.

One admission rule (docs/todo/JUDGE_BACKLOG_PLAN.md D3): the text says which of the two it is, on a line of
its own, or it isn't filed.

- `Wrong result: <what comes out, what is right>`: a wrong value, plot, exported text or run record that
  someone would use, whether or not anyone has met it yet.
- `Hit: <the run, log, screenshot or report>`: any other defect, met while using or running something. A
  case built to check the code is not a hit.

An agent that finds such a defect outside its change files it with `pixi run agent-found` instead of
leaving it in a PR description. What only the local log knows is filed the same way (`file_logged`): an
error agent runs hit, a person's review of a run, an edited repro test. The issue is authored by the
owner's `gh`, labelled `agent-found`, signed and locked. Each weekly pass takes the open ones in (`intake`), and so does each night's fix
window between passes (`take_in`, from `judge-verify --write`, into the newest record), so one filed on
a Wednesday is verified and fixable that night, not six days later. Each becomes a bug keyed
`issue-<n>` that goes straight to verify, then to a fix session or the owner's `decide` list like any
other bug. The mirror (`issues.py`) closes the issue when the bug ends. Closed on GitHub by someone
else: not planned ends the bug, completed sends it back to verify (`settle`). A fix names the
bug's key and says `Refs #n`, like any judge bug: the nightly window closes the issue once the commit
is on main, and verify's re-check reopens it if the bug is still live (`issues.close_landed`).

Trust (docs/todo/JUDGE_WORKFLOW_PLAN.md → D7, D8, D14): this is the one place the judge reads an
issue body. Only an issue the owner authored, labelled `agent-found`, is read. Every one is locked
when it's filed, so only the owner and collaborators can comment, and comments are never read. The
body can still be edited by a collaborator: collaborators are trusted, as they are for the code.

Usage:
    pixi run agent-found -- --where path/to/file.py:123 --body-file /tmp/x.md   # title = its first line
    pixi run agent-found -- --title "…" --where path/to/file.py:123 --body-file /tmp/x.md
    pixi run agent-found -- --dry-run …                            # print the issue, file nothing
"""
from __future__ import annotations

import argparse
import datetime as _dt
import hashlib
import importlib.util as _importlib_util
import json
import pathlib
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.log import append_event, read_events  # noqa: E402
from cecelia.effectiveness.public_text import defuse, leaks  # noqa: E402


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_issues = _load_sibling("issues")
_record = _load_sibling("record")
_run_reviews = _load_sibling("run_reviews")

LABEL = "agent-found"
#: Logged per issue taken in; `bugs.agent_found_bug` is the bug a row stands for.
EVENT = "agent_found_issue"
#: The last line of every agent-found issue; `finding` cuts the body there.
FOOTER = "🤖 Filed by Claude Code (`agent-found`): the weekly judge verifies it, then a fix run or the maintainer takes it."
#: Where a defect is, as the body states it: one line, so intake reads it back without prose parsing.
_WHERE = re.compile(r"^\*\*Where:\*\* `([^`:\s]+):(\d+)`", re.M)
_WHERE_ARG = re.compile(r"^([^:\s]+):(\d+)$")
#: What makes it worth an issue, as the text states it: one line each, first word fixed.
_EVIDENCE = re.compile(r"^(?:[-*] )?(?:\*\*)?(Wrong result|Hit):(?:\*\*)?[ \t]*\S", re.M | re.I)
WRONG_RESULT, HIT = "Wrong result", "Hit"
#: The label each evidence line gives its issue.
EVIDENCE_LABELS = {WRONG_RESULT.lower(): _issues.WRONG_RESULT_LABEL, HIT.lower(): _issues.HIT_LABEL}
NO_EVIDENCE = (f"not filed: the text has no `{WRONG_RESULT}: …` line (a wrong value, plot, exported text or run record "
               f"that someone would use) and no `{HIT}: …` line (the run, log or report where it was met; a case "
               "built to check the code doesn't count). A defect that is neither isn't filed: fix it, or call it "
               "minor in the PR description")
#: With `run_reviews.EVENT`, the rows of the local log that become issues (`file_logged`).
TEST_EDITED_EVENT = "result_review_test_edited"
#: Logged when one did, or was seen again while its issue is open: `{key, row_ts, number, runs}`, and
#: `reopened` when it reopened a closed issue.
FILED_EVENT = "issue_filed"
#: How such an issue names its row, so intake can add what the log says, which stays off GitHub.
_LOG_KEY = re.compile(r"^Log key: `([\w-]+)`", re.M)
#: A declined repeated error comes back once this many times the runs have hit it.
REOPEN_GROWTH = 2
#: What a bug's `desc` keeps of a long body: verify gets the rest by reading the code.
DESC_MAX = 4000


class AgentFoundError(RuntimeError):
    pass


def body(text: str, where: str | None, uids: _t.Collection[str] = ()) -> str:
    lines = [f"**Where:** `{where}`", ""] if where else []
    return "\n".join([*lines, defuse(text.strip(), uids), "", "---", FOOTER]) + "\n"


def evidence(text: str) -> list[str]:
    """The labels `text`'s evidence lines earn (D3), in `EVIDENCE_LABELS` order; none: not an issue."""
    said = {m.lower() for m in _EVIDENCE.findall(text)}
    return [label for word, label in EVIDENCE_LABELS.items() if word in said]


def open_titles(gh: "_issues.Gh", owner: str) -> dict[str, int]:
    """Open agent-found issues the owner filed, by title: a second filing of the same title is skipped."""
    return {i["title"]: n for n, i in gh.judge_issues(owner, LABEL).items() if i["state"] == "open"}


def file_issue(gh: "_issues.Gh", *, title: str, text: str, where: str | None = None,
               uids: _t.Collection[str] = ()) -> tuple[int | None, bool]:
    """File one agent-found issue, locked; (number, new). An open one with the same title is reused
    (`new` False). None in a dry run. Refuses a text with no evidence line (D3), and a body the public-text
    backstop still flags."""
    if where and not _WHERE_ARG.match(where):
        raise AgentFoundError(f"--where {where!r}: give a repo-relative path:line, e.g. app/src/qc.jl:694")
    title = " ".join(title.split())
    if not title:
        raise AgentFoundError("an issue needs a title")
    why = evidence(text)
    if not why:
        raise AgentFoundError(NO_EVIDENCE)
    text_out = body(text, where, uids)
    hits = leaks(title + "\n" + text_out, uids)
    if hits:
        raise AgentFoundError("not filed, the body still carries: " + "; ".join(hits))
    owner = gh.login()
    have = open_titles(gh, owner).get(title)
    if have:
        return have, False
    labels = [LABEL, *why]
    for name in labels:
        gh("label", "create", name, "--color", _issues.LABELS[name], "--force")
    out = gh("issue", "create", "--title", title, "--body-file", "-",
             *[a for name in labels for a in ("--label", name)], input=text_out)
    if gh.dry:
        return None, True
    n = int(out.strip().rstrip("/").rsplit("/", 1)[-1])
    gh("issue", "lock", str(n))
    return n, True


# ── what only the local log knows ──────────────────────────────────────────────────────────────

def _run_issue(row: dict) -> dict:
    """An `agent_run_finding` row as `file_issue`'s title, text and where. Its raw error and a reviewer's note
    can hold lab names, so the issue gives the form only (as the mirror does) and the log key."""
    p = row["payload"]
    if p.get("kind") == "review":
        means = _run_reviews.CAUSE_MEANS[p["cause"]]
        what = (f"the guide `{p['guide']}`" if p.get("guide") else "a guide") + f", section `{p.get('section')}`"
        title, hit = f"Agent run review: {means}, {what}", f"a person reviewing an agent run marked {what} bad: {means}."
    else:
        form = _issues.agent_error({k: v for k, v in p.items() if k != "runs"})   # the run count grows: not in a title
        title = f"Agent run: {form}"
        hit = f"{form}, in " + (f"{p.get('runs')} separate agent runs." if p.get("kind") == "repeat" else "an agent run.")
    commit = f" The app was on `{row['commit'][:8]}`." if row.get("commit") else ""
    return {"title": f"{title.replace('`', '')} [{p['key']}]",
            "text": f"{HIT}: {hit}{commit}\n\nLog key: `{p['key']}` (the message is in the maintainer's local log).",
            "where": f"{p['file']}:{p['line']}" if p.get("file") and p.get("line") else None}


def _test_edited_issue(row: dict) -> dict:
    p, at = row["payload"], (row.get("commit") or "?")[:8]
    return {"title": f"A reproduced finding's test was changed after {at}: {p.get('file')} [{p['slug']}]",
            "text": f"{HIT}: `{p.get('file')}` holds the repro of `{p['slug']}`, and the commit after `{at}` on "
                    f"`{row.get('branch') or '?'}` changed it. Its reason: {p.get('reason') or 'none given'}\n\n"
                    f"Is the wrong result it showed really gone, or was it never one?\n\nLog key: `{p['slug']}`.",
            "where": f"{p['file']}:1" if p.get("file") else None}


def _answer(p: dict, have: dict | None, issue: dict, bug: dict | None) -> str:
    """What a logged agent-run row asks of GitHub: `file`, `reopen`, `seen` (its issue is open) or `skip`.
    `have`: its key's last `FILED_EVENT` payload, `issue` that issue; `bug`: the newest bug of that issue, or
    with no issue the one the log row became when passes still read the log."""
    grown = lambda before: p.get("kind") == "repeat" and int(p.get("runs") or 1) >= REOPEN_GROWTH * before   # noqa: E731
    if have:
        if issue.get("state") != "closed":
            return "seen" if issue else "skip"   # no such issue any more: its label or author changed
        guarded = ((bug or {}).get("verify") or {}).get("verdict") == "guard"   # "can't happen today", and it did
        if issue.get("reason") == "not_planned" and (p.get("kind") == "repeat" or not guarded):
            return "reopen" if grown(have.get("runs") or 1) else "skip"
        return "reopen" if p["_ts"] > (issue.get("closed") or "") else "skip"   # seen again after its fix
    status = (bug or {}).get("status")
    if status in ("open", "wont_fix"):   # a pass carries it; the owner's answer
        return "skip"
    return "skip" if status == "dismissed" and not grown(bug.get("runs") or 1) else "file"


def file_logged(gh: "_issues.Gh", events: _t.Sequence[dict], records: _t.Sequence[dict], *,
                uids: _t.Collection[str] = (), log_path: pathlib.Path | None = None) -> list[dict]:
    """An issue for each agent-run error, run review and edited repro test the log holds since the last pass
    that swept it (`run.swept` on `records`, oldest first); the `FILED_EVENT` rows written. One key is one
    issue, found by the key, since a repeated error's count grows (`_answer`); each edit of a repro is its own.
    One that can't be filed is printed and tried again the next night."""
    swept = [r for r in records if (r.get("run") or {}).get("swept")]
    if not swept:   # no pass here ever swept: nothing says where the log's old rows end
        return []
    since = swept[-1]["run"]["ts"]
    bugs = {b["key"]: b for r in records for b in r.get("bugs", [])}
    last, done, issues, out = {}, set(), None, []
    for r in events:
        if r.get("event") == FILED_EVENT:
            last[r["payload"]["key"]] = r["payload"]
            done.add((r["payload"]["key"], r["payload"]["row_ts"]))
    for row in events:
        p, edited = row.get("payload") or {}, row.get("event") == TEST_EDITED_EVENT
        k = p.get("slug") if edited else p.get("key") if row.get("event") == _run_reviews.EVENT else None
        if not k or row.get("ts", "") <= since or (k, row["ts"]) in done:
            continue
        if issues is None:
            issues = gh.judge_issues(gh.login(), LABEL, bodies=True)
        have = None if edited else last.get(k)
        issue = issues.get(have["number"], {}) if have else {}
        what = "file" if edited else _answer({**p, "_ts": row["ts"]}, have, issue,
                                                    bugs.get(key(have["number"]) if have else k))
        if what == "skip":
            continue
        try:
            if what == "file":
                n = file_issue(gh, uids=uids, **(_test_edited_issue if edited else _run_issue)(row))[0]
            else:
                n = have["number"]
            if what == "reopen":
                said = "Marked bad again." if p.get("kind") == "review" else f"Hit again: {_issues.agent_error(p)}."
                gh("issue", "reopen", str(n), "--comment", _issues.safe(said, "Hit again.", uids))
        except (AgentFoundError, _issues.GhError, KeyError) as e:
            print(f"agent-found: {k} not filed: {type(e).__name__}: {str(e)[:200]}", file=sys.stderr)
            continue
        if n is None:   # a dry run
            continue
        last[k] = {"key": k, "row_ts": row["ts"], "number": n, "runs": int(p.get("runs") or 1),
                   **({"reopened": True} if what == "reopen" else {})}
        issues[n] = {**issues.get(n, {}), "state": "open"}
        out.append(append_event(FILED_EVENT, last[k], session="weekly-judge", commit=None, branch=None,
                                log_path=log_path))
    return out


# ── what a pass takes in ───────────────────────────────────────────────────────────────────────

#: What of an agent-run row its issue's bug keeps, for verify and the fix brief (`bugs.agent_found_bug`).
_ORIGIN_FIELDS = ("tool", "error", "template", "cause", "note", "guide", "project", "entry", "section", "run")


def _origin(row: dict) -> dict:
    p = row["payload"]
    kind = p.get("kind")
    return {"log_key": p["key"], "runs": int(p.get("runs") or 1), "commit": row.get("commit"), "marker":
            {"repeat": "repeated agent error", "review": "run review"}.get(kind, "agent run"),
            **({kind: True} if kind in ("repeat", "review") else {}), **{f: p[f] for f in _ORIGIN_FIELDS if p.get(f)}}


def finding(n: int, issue: dict, logged: _t.Mapping[str, dict] = {}) -> dict:
    """An issue as an `EVENT` payload: its key, location and text. One `file_logged` filed also gets what the
    log says (`logged`: the newest row by key)."""
    text = issue["body"].split("\n---\n" + FOOTER)[0].strip()
    m = _WHERE.search(text)
    text = _WHERE.sub("", text, count=1).strip() if m else text
    own = logged.get(k[1]) if (k := _LOG_KEY.search(text)) else None
    run = own is not None and own["event"] == _run_reviews.EVENT
    desc = (f"{issue['title']}\n\n{text}" + (f"\n\nThe log says: {own['payload'].get('desc')}" if run else "")).strip()
    return {"key": key(n), "number": n, "title": issue["title"],
            "file": m[1] if m else None, "line": int(m[2]) if m else 0,
            "desc": desc[:DESC_MAX] + (" …" if len(desc) > DESC_MAX else ""),
            **({"origin": _origin(own) if run else {"owner_only": True}} if own else {})}


def key(n: int) -> str:
    return f"issue-{n}"


def intake(gh: "_issues.Gh", events: _t.Iterable[dict], *, pass_ts: str, write: bool = True,
           log_path: pathlib.Path | None = None) -> tuple[list[dict], dict[int, str]]:
    """(new event rows, closed issues → `completed` / `not_planned`). Each open agent-found issue the
    log hasn't taken yet is logged once, stamped a second before the pass; one `file_logged` reopened since
    it was taken is taken again."""
    ts = (_dt.datetime.fromisoformat(pass_ts.replace("Z", "+00:00")) - _dt.timedelta(seconds=1)
          ).isoformat().replace("+00:00", "Z")
    seen, logged = set(), {}
    for r in events:
        p, k = r.get("payload") or {}, r.get("event")
        if k == EVENT:
            seen.add(p.get("number"))
        elif k == FILED_EVENT and p.get("reopened"):
            seen.discard(p["number"])
        elif k in (_run_reviews.EVENT, TEST_EDITED_EVENT):
            logged[p.get("key") or p.get("slug")] = r
    rows, closed = [], {}
    owner = gh.login()
    for n, issue in sorted(gh.judge_issues(owner, LABEL, bodies=True).items()):
        if issue["state"] != "open":
            closed[n] = issue.get("reason") or "completed"
            continue
        if n in seen:
            continue
        payload = finding(n, issue, logged)
        row = {"event": EVENT, "ts": ts, "session": "weekly-judge", "commit": None, "branch": None, "payload": payload}
        if write:
            row = append_event(EVENT, payload, session="weekly-judge", ts=ts, log_path=log_path)
        rows.append(row)
    return rows, closed


def take_in(record: dict, rows: _t.Sequence[dict], closed: dict[int, str], date: str) -> tuple[dict, list[str]]:
    """`record` (the newest pass's) with the issues `intake` just logged added as open, unverified bugs,
    numbered after its last, and the ones closed on GitHub settled; (record, the new bugs' ids). The next
    weekly pass carries them like any bug of this record (same `issue-<n>` key), so none is taken twice. A
    reopened one replaces its bug that had ended."""
    bugs_mod = _load_sibling("bugs")
    again = {r["payload"]["key"] for r in rows}
    old = [b for b in record.get("bugs", []) if b["key"] not in again or b["status"] == "open"]
    known = {b["key"] for b in old}
    ids = [int(b["id"][1:]) for b in record.get("bugs", []) if str(b.get("id", ""))[1:].isdigit()]
    nxt = max(ids, default=0) + 1
    new = []
    for r in rows:
        b = bugs_mod.agent_found_bug(r)
        if b["key"] in known:
            continue
        known.add(b["key"])
        new.append({**b, "first_seen": date, "status": "open", "opened": date, "id": f"B{nxt}",
                    "why": f"agent-found issue #{b['issue']['number']}, taken in by the nightly fix window"})
        nxt += 1
    ended = {b["id"] for b in record.get("bugs", [])} - {b["id"] for b in old}
    queue = {"queue": [q for q in record["queue"] if q.get("ref") not in ended]} if ended and record.get("queue") else {}
    return {**record, **queue, "bugs": settle([*old, *new], closed)}, [b["id"] for b in new]


def collect(gh: "_issues.Gh", events: _t.Iterable[dict], *, pass_ts: str, write: bool = True,
            log_path: pathlib.Path | None = None, projects: pathlib.Path | None = None) -> tuple[list[dict], dict[int, str]]:
    """Everything that reaches the judge, taken in: the reviews of agent runs people gave since (`run_reviews`,
    `projects`: its default dir) are logged, what the log knows is filed (`file_logged`), then `intake`.
    `write=False` (a dry run) logs and files nothing."""
    events = list(events)
    if write:
        events += _run_reviews.log_new(_run_reviews.scan(projects), events, pass_ts=pass_ts, log_path=log_path)
        events += file_logged(gh, events, _record.pass_records(), uids=_issues.known_uids(projects), log_path=log_path)
    return intake(gh, events, pass_ts=pass_ts, write=write, log_path=log_path)


def nightly_intake(record: dict, date: str, *, gh: "_issues.Gh | None" = None, log_path: pathlib.Path | None = None,
                   projects: pathlib.Path | None = None) -> tuple[dict, list[str]]:
    """`collect` with the owner's `gh` and the log, then `take_in` into `record`."""
    gh = gh or _issues.Gh(_issues.repo_slug())
    ts = _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")
    events = list(read_events(log_path) if log_path else read_events())
    rows, closed = collect(gh, events, pass_ts=ts, log_path=log_path, projects=projects)
    record, ids = take_in(record, rows, closed, date)
    bugs_mod = _load_sibling("bugs")
    bugs_mod.recount(record["bugs"], events)
    bugs_mod.mark_reproduced(record["bugs"], events)
    return record, ids


def _verdict_id(b: dict) -> str:
    """Which verify answer a bug carries (none: ""): a new answer, whatever its date, changes it. The
    `impact` tag isn't part of it: `verify.tag_impacts` adds one to bugs verify didn't reach."""
    v = {k: x for k, x in (b.get("verify") or {}).items() if k != "impact"}
    return hashlib.sha1(json.dumps(v, sort_keys=True).encode("utf-8")).hexdigest()[:12] if v else ""


def settle(bugs: list[dict], closed: dict[int, str]) -> list[dict]:
    """A live agent-found bug whose issue someone else closed on GitHub. Closed as not planned: the
    bug is `wont_fix`. Closed as completed (by hand, or a merge keyword): verify checks the fix this
    pass (`reverify`), as D9 has it for every judge bug; it finds it fixed (`gone`), or live and the
    mirror reopens the issue. Until verify gives a new answer (`issue.before`: the answer the bug had
    at the close), `issue.by: github` brings the bug back here each pass; after it, the bug keeps
    whatever verify said (`gone`, live). One the judge closed itself (digest:
    `state: closed` with no `by`) is left alone, so a later verify can reopen it."""
    out = []
    for b in bugs:
        i = b.get("issue") or {}
        n = i.get("number")
        waiting = i.get("by") == "github" and _verdict_id(b) == i.get("before")
        if (b.get("kind") == "agent_found" and n in closed and (i.get("state") != "closed" or waiting)
                and b["status"] == "open"):
            shut = {**b["issue"], "state": "closed", "by": "github", "before": i.get("before") if waiting else _verdict_id(b)}
            b = ({**b, "status": "wont_fix", "why": f"its issue #{n} was closed on GitHub as not planned", "issue": shut}
                 if closed[n] == "not_planned" else
                 {**b, "status": "open", "reverify": True, "issue": shut,
                  "why": f"its issue #{n} was closed on GitHub as completed; verify checks the fix"})
        out.append(b)
    return out


def split_title(text: str) -> tuple[str, str]:
    """A body file's first non-empty line as the title (a leading `# ` dropped), and the rest."""
    lines = text.strip().splitlines()
    return (lines[0].lstrip("#").strip(), "\n".join(lines[1:]).strip()) if lines else ("", "")


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--title", help="one line: what is wrong, where (default: the body file's first line)")
    ap.add_argument("--where", help="repo-relative path:line of the defect")
    src = ap.add_mutually_exclusive_group(required=True)
    src.add_argument("--body", help="the issue text, with a `Wrong result: …` or `Hit: …` line")
    src.add_argument("--body-file", type=pathlib.Path, help="read the issue text from this file")
    ap.add_argument("--dry-run", action="store_true", help="print the issue; file nothing")
    args = ap.parse_args(argv)
    text = args.body if args.body is not None else args.body_file.read_text(encoding="utf-8")
    title = args.title
    if title is None:   # the title in the file: no quoted text on the command line, which pixi's parser breaks on
        if args.body is not None:
            ap.error("--title is needed with --body")
        title, text = split_title(text)
    gh = _issues.Gh(_issues.repo_slug(), dry=args.dry_run)
    try:
        n, new = file_issue(gh, title=title, text=text, where=args.where, uids=_issues.known_uids())
    except (AgentFoundError, _issues.GhError) as e:
        print(f"agent-found: {e}", file=sys.stderr)
        return 1
    if args.dry_run:
        print(f"[{', '.join([LABEL, *evidence(text)])}] {title}\n\n{body(text, args.where)}")
        return 0
    print(f"{'filed' if new else 'already open'}: {_issues.issue_url(gh.repo, n)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
