#!/usr/bin/env python3
"""Agent-found issues: a wrong result or a defect someone hit, left unfixed, gets an issue the judge works.

One admission rule (docs/todo/JUDGE_BACKLOG_PLAN.md D3): the text says which of the two it is, on a line of
its own, or it isn't filed.

- `Wrong result: <what comes out, what is right>`: a wrong value, plot, exported text or run record that
  someone would use, whether or not anyone has met it yet.
- `Hit: <the run, log, screenshot or report>`: any other defect, met while using or running something. A
  case built to check the code is not a hit.

An agent that finds such a defect outside its change files it with `pixi run agent-found` instead of
leaving it in a PR description. The issue is authored by the owner's `gh`, labelled `agent-found`,
signed and locked. Each weekly pass takes the open ones in (`intake`), and so does each night's fix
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
from cecelia.effectiveness.log import append_event  # noqa: E402
from cecelia.effectiveness.public_text import defuse, leaks  # noqa: E402


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_issues = _load_sibling("issues")

LABEL = "agent-found"
#: The event a pass logs per issue it takes in: `bugs.candidates` reads it like a reviewer finding.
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


# ── what a pass takes in ───────────────────────────────────────────────────────────────────────

def finding(n: int, issue: dict) -> dict:
    """An issue as the payload of the event the sweep reads: its key, location and text."""
    text = issue["body"].split("\n---\n" + FOOTER)[0].strip()
    m = _WHERE.search(text)
    text = _WHERE.sub("", text, count=1).strip() if m else text
    desc = f"{issue['title']}\n\n{text}".strip()
    return {"key": key(n), "number": n, "title": issue["title"],
            "file": m[1] if m else None, "line": int(m[2]) if m else 0,
            "desc": desc[:DESC_MAX] + (" …" if len(desc) > DESC_MAX else "")}


def key(n: int) -> str:
    return f"issue-{n}"


def intake(gh: "_issues.Gh", events: _t.Iterable[dict], *, pass_ts: str, write: bool = True,
           log_path: pathlib.Path | None = None) -> tuple[list[dict], dict[int, str]]:
    """(new event rows, closed issues → `completed` / `not_planned`). Each open agent-found issue the
    log hasn't taken yet is logged once, stamped a second before the pass (as `run_reviews.log_new`
    does), so this pass's sweep reads it and the next one doesn't read it again."""
    ts = (_dt.datetime.fromisoformat(pass_ts.replace("Z", "+00:00")) - _dt.timedelta(seconds=1)
          ).isoformat().replace("+00:00", "Z")
    seen = {(r.get("payload") or {}).get("number") for r in events if r.get("event") == EVENT}
    rows, closed = [], {}
    owner = gh.login()
    for n, issue in sorted(gh.judge_issues(owner, LABEL, bodies=True).items()):
        if issue["state"] != "open":
            closed[n] = issue.get("reason") or "completed"
            continue
        if n in seen:
            continue
        payload = finding(n, issue)
        row = {"event": EVENT, "ts": ts, "session": "weekly-judge", "commit": None, "branch": None, "payload": payload}
        if write:
            row = append_event(EVENT, payload, session="weekly-judge", ts=ts, log_path=log_path)
        rows.append(row)
    return rows, closed


def take_in(record: dict, rows: _t.Sequence[dict], closed: dict[int, str], date: str) -> tuple[dict, list[str]]:
    """`record` (the newest pass's) with the issues `intake` just logged added as open, unverified bugs,
    numbered after its last, and the ones closed on GitHub settled; (record, the new bugs' ids). The next
    weekly pass carries them like any bug of this record (same `issue-<n>` key), so none is taken twice."""
    bugs_mod = _load_sibling("bugs")
    known = {b["key"] for b in record.get("bugs", [])}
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
    return {**record, "bugs": settle([*record.get("bugs", []), *new], closed)}, [b["id"] for b in new]


def nightly_intake(record: dict, date: str, *, gh: "_issues.Gh | None" = None,
                   log_path: pathlib.Path | None = None) -> tuple[dict, list[str]]:
    """`intake` with the owner's `gh` and the log, then `take_in` into `record`."""
    from cecelia.effectiveness import read_events
    gh = gh or _issues.Gh(_issues.repo_slug())
    ts = _dt.datetime.now(_dt.timezone.utc).replace(microsecond=0).isoformat().replace("+00:00", "Z")
    events = list(read_events(log_path) if log_path else read_events())
    rows, closed = intake(gh, events, pass_ts=ts, log_path=log_path)
    record, ids = take_in(record, rows, closed, date)
    _load_sibling("bugs").mark_reproduced(record["bugs"], events)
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
    whatever verify said (`gone`, `parked`, live). One the judge closed itself (parked,
    digest: `state: closed` with no `by`) is left alone, so a later verify can reopen it."""
    out = []
    for b in bugs:
        i = b.get("issue") or {}
        n = i.get("number")
        waiting = i.get("by") == "github" and _verdict_id(b) == i.get("before")
        if (b.get("kind") == "agent_found" and n in closed and (i.get("state") != "closed" or waiting)
                and b["status"] in ("open", "unjudged", "parked")):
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
