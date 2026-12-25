#!/usr/bin/env python3
"""Agent-found issues: a wrong result or a defect someone hit, left unfixed, gets an issue the judge works.

One admission rule (docs/todo/JUDGE_BACKLOG_PLAN.md D3): the text says which of the two it is, on a line of
its own, or it isn't filed.

- `Wrong result: <what comes out, what is right>`: a wrong value, plot, exported text or run record that
  someone would use, whether or not anyone has met it yet.
- `Hit: <the run, log, screenshot or report>`: any other defect, met while using or running something. A
  case built to check the code is not a hit.

An agent that finds such a defect outside its change files it with `pixi run agent-found` instead of
leaving it in a PR description. What only the local log knows is filed the same way (`file_logged`, each
night): an error agent runs hit, a person's review of a run, an edited repro test. The issue is authored by
the owner's `gh`, labelled `agent-found` and with its evidence, signed and locked. `backlog.py` reads the open
ones: each is verified once, then fixed, and the fix PR closes it (D7).

A filing that matches an issue already there opens no second one (`file_issue`): it is a note on a declined
one, which stays closed unless the filing shows a wrong result (D5), and it reopens a fixed one (D7).

Trust (docs/todo/JUDGE_WORKFLOW_PLAN.md → D7, D8, D14): only an issue the owner authored is read. Every one is
locked when it's filed, so only the owner and collaborators can comment, and comments are never read. The
body can still be edited by a collaborator: collaborators are trusted, as they are for the code.

Usage:
    pixi run agent-found -- --where path/to/file.py:123 --body-file /tmp/x.md   # title = its first line
    pixi run agent-found -- --title "…" --where path/to/file.py:123 --body-file /tmp/x.md
    pixi run agent-found -- --dry-run …                            # print the issue, file nothing
"""
from __future__ import annotations

import argparse
import importlib.util as _importlib_util
import pathlib
import re
import sys
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness.log import append_event  # noqa: E402
from cecelia.effectiveness.public_text import defuse, leaks, show_tags  # noqa: E402


def _load_sibling(name: str):
    if (mod := sys.modules.get(f"_judge_{name}")) is None:   # one copy, so its exceptions are one class
        spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
        mod = sys.modules[spec.name] = _importlib_util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    return mod


_issues = _load_sibling("issues")
_run_reviews = _load_sibling("run_reviews")

LABEL = _issues.AGENT_FOUND_LABEL
#: The last line of every agent-found issue.
FOOTER = "🤖 Filed by Claude Code (`agent-found`): the nightly judge verifies it, then a fix run or the maintainer takes it."
#: Where a defect is, as the body states it: one line, read back without prose parsing. The weekly judge's
#: issues linked it.
WHERE = re.compile(r"^\*\*Where:\*\* \[?`([^`:\s]+):(\d+)`", re.M)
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
#: Logged when one did, or was seen again while its issue is open: `{key, row_ts, number, runs}`. `number` is
#: None for one the weekly judge had dismissed without an issue (`settle_swept`).
FILED_EVENT = "issue_filed"
#: How such an issue names its row, so the judge can add what the log says, which stays off GitHub.
LOG_KEY = re.compile(r"^Log key: `([\w-]+)`", re.M)
#: A declined repeated error comes back once this many times the runs have hit it.
REOPEN_GROWTH = 2
#: When the last weekly sweep of the log ran: it answered for every row before this.
SWEPT = "2026-12-23T09:05:33Z"
#: Words that say nothing about which defect a title means.
_PLAIN = frozenset("the and with for from that this when its are not has only one two also does into than but".split())


class AgentFoundError(RuntimeError):
    pass


def body(text: str, where: str | None, uids: _t.Collection[str] = ()) -> str:
    lines = [f"**Where:** `{where}`", ""] if where else []
    return "\n".join([*lines, show_tags(defuse(text.strip(), uids)), "", "---", FOOTER]) + "\n"


def evidence(text: str) -> list[str]:
    """The labels `text`'s evidence lines earn (D3), in `EVIDENCE_LABELS` order; none: not an issue."""
    said = {m.lower() for m in _EVIDENCE.findall(text)}
    return [label for word, label in EVIDENCE_LABELS.items() if word in said]


def _words(title: str) -> set[str]:
    return {w for w in re.findall(r"[a-z0-9]{3,}", title.lower())} - _PLAIN


def match(have: _t.Iterable[dict], title: str, where: str | None) -> dict | None:
    """The issue in `have` (GitHub's rows) `title` was filed as already: the one with the same title (an
    open one first), else a closed-as-not-planned one about the same file whose title shares half its words."""
    have = sorted(have, key=lambda i: (i["state"] != "open", -i["number"]))
    same = next((i for i in have if " ".join(i["title"].split()) == title), None)
    file, words = (where or "").rpartition(":")[0], _words(title)
    if same or not file or not words:
        return same
    return next((i for i in have if i["state"] == "closed" and i.get("state_reason") == "not_planned"
                 and (m := WHERE.search(i.get("body") or "")) and m[1] == file
                 and 2 * len(words & _words(i["title"])) >= max(len(words), len(_words(i["title"])))), None)


def file_issue(gh: "_issues.Gh", *, title: str, text: str, where: str | None = None,
               uids: _t.Collection[str] = (), new: bool = False, labels: _t.Sequence[str] = ()) -> tuple[int | None, str]:
    """File one agent-found issue, locked; (number, what was done). `filed` a new one; or, for one that
    `match`es: `open` already; `noted` on a declined one that stays closed; `reopened`, one of the same title
    that was fixed and is seen again, or was declined and now shows a wrong result. `new` files whatever matches; `labels`: more of them.
    None in a dry run. Refuses a text with no evidence line (D3), and a body the public-text backstop flags."""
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
    had = None if new else match(gh.issues(gh.login(), label=LABEL), title, where)
    if had and had["state"] != "open" and gh.held(had["number"]):   # nothing may be written there yet
        text_out = body(f"{text.strip()}\n\nSeen before as issue {had['number']}.", where, uids)
        had = None
    declined = had is not None and had.get("state_reason") == "not_planned"
    if had and had["state"] == "open":
        return had["number"], "open"
    if declined and _issues.WRONG_RESULT_LABEL not in why:
        gh("issue", "comment", str(had["number"]), "--body-file", "-", input="Filed again:\n\n" + text_out)
        return had["number"], "noted"
    if had and " ".join(had["title"].split()) == title:
        n = had["number"]   # the new text replaces the old: the judge reads the body, never a comment
        gh("issue", "edit", str(n), "--body-file", "-", input=text_out)
        gh.label(n, add=why, remove=[_issues.DECLINED_LABEL, _issues.GUARD_LABEL])
        gh("issue", "reopen", str(n), "--comment", "Seen again: the text above is the new report.")
        return n, "reopened"
    labels = [LABEL, *why, *labels]
    for name in labels:
        gh("label", "create", name, "--color", _issues.LABELS[name], "--force")
    out = gh("issue", "create", "--title", title, "--body-file", "-",
             *[a for name in labels for a in ("--label", name)], input=text_out)
    if gh.dry:
        return None, "filed"
    n = int(out.strip().rstrip("/").rsplit("/", 1)[-1])
    gh("issue", "lock", str(n))
    return n, "filed"


# ── what only the local log knows ──────────────────────────────────────────────────────────────

def _run_issue(row: dict) -> dict:
    """An `agent_run_finding` row as `file_issue`'s title, text and where. Its raw error and a reviewer's note
    can hold lab names, so the issue gives the form only and the log key."""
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


def _answer(p: dict, have: dict | None, issue: dict) -> str:
    """What a logged agent-run row asks of GitHub: `file`, `reopen`, `seen` (its issue is open) or `skip`.
    `have`: its key's last `FILED_EVENT` payload, `issue` that issue (GitHub's row)."""
    if not have:
        return "file"
    grown = p.get("kind") == "repeat" and int(p.get("runs") or 1) >= REOPEN_GROWTH * (have.get("runs") or 1)
    if have.get("number") is None:
        return "file" if grown else "skip"
    if issue.get("state") != "closed":
        return "seen" if issue else "skip"   # no such issue any more: its label or author changed
    guarded = _issues.GUARD_LABEL in label_names(issue)   # "can't happen today", and it did
    if issue.get("state_reason") == "not_planned" and (p.get("kind") == "repeat" or not guarded):
        return "reopen" if grown else "skip"
    return "reopen" if p["_ts"] > (issue.get("closed_at") or "") else "skip"   # seen again after its fix


def label_names(issue: dict) -> list[str]:
    return [x["name"] if isinstance(x, dict) else x for x in issue.get("labels") or []]


def _filed(k: str, row: dict, number: int | None, runs: int, log_path: pathlib.Path | None) -> dict:
    return append_event(FILED_EVENT, {"key": k, "row_ts": row["ts"], "number": number, "runs": runs},
                        session="judge", commit=None, branch=None, log_path=log_path)


def settle_swept(gh: "_issues.Gh", events: _t.Sequence[dict], bugs: _t.Iterable[dict], *,
                 uids: _t.Collection[str] = (), log_path: pathlib.Path | None = None) -> list[dict]:
    """Once: a `FILED_EVENT` row for each agent-run key the weekly judge took from the log before `SWEPT` and
    still knew (`bugs`: its last record's), so `file_logged` goes on from what became of it. One it had left
    open with no issue is filed now."""
    done = {r["payload"]["key"] for r in events if r.get("event") == FILED_EVENT}
    rows = {r["payload"].get("key"): r for r in events if r.get("event") == _run_reviews.EVENT}
    out = []
    for b in bugs:
        k = b.get("key")
        if b.get("kind") != "agent_run" or k not in rows or k in done:
            continue
        n = (b.get("issue") or {}).get("number")
        if n is None and b.get("status") == "open":
            try:
                n = file_issue(gh, uids=uids, **_run_issue(rows[k]))[0]
            except (AgentFoundError, _issues.GhError, KeyError) as e:
                print(f"agent-found: {k} not filed: {type(e).__name__}: {str(e)[:200]}", file=sys.stderr)
                continue
        if n is None and b.get("status") == "gone":   # fixed: the next sighting is a new issue
            continue
        out.append(_filed(k, rows[k], n, int(b.get("runs") or 1), log_path))
    return out


def file_logged(gh: "_issues.Gh", events: _t.Sequence[dict], *, uids: _t.Collection[str] = (),
                log_path: pathlib.Path | None = None) -> list[dict]:
    """An issue for each agent-run error, run review and edited repro test logged since `SWEPT`; the
    `FILED_EVENT` rows written. One key is one issue, found by the key, since a repeated error's count grows
    (`_answer`); each edit of a repro is its own. One that can't be filed is printed and tried again the next
    night."""
    last, done, issues, out = {}, set(), None, []
    for r in events:
        if r.get("event") == FILED_EVENT:
            last[r["payload"]["key"]] = r["payload"]
            done.add((r["payload"]["key"], r["payload"]["row_ts"]))
    for row in events:
        p, edited = row.get("payload") or {}, row.get("event") == TEST_EDITED_EVENT
        k = p.get("slug") if edited else p.get("key") if row.get("event") == _run_reviews.EVENT else None
        if not k or row.get("ts", "") <= SWEPT or (k, row["ts"]) in done:
            continue
        if issues is None:
            issues = {i["number"]: i for i in gh.issues(gh.login(), label=LABEL)}
            # the weekly judge's own issues for older keys
            issues |= {i["number"]: i for i in gh.issues(gh.login(), label=_issues.LEGACY_LABEL)}
        have = None if edited else last.get(k)
        issue = issues.get(have["number"], {}) if have else {}
        what = "file" if edited else _answer({**p, "_ts": row["ts"]}, have, issue)
        if what == "skip":
            continue
        try:
            if what == "file":   # `new`: the key decides, so a title close to a declined one's mustn't
                new = (_test_edited_issue if edited else _run_issue)(row)
                # filed on a night that failed before its row was written: the title names the key
                n = next((i for i, x in issues.items() if x["state"] == "open" and x.get("title") == new["title"]), None)
                if n is None:
                    n = file_issue(gh, uids=uids, new=True, **new)[0]
                else:
                    gh("issue", "lock", str(n))
            else:
                n = have["number"]
            if what == "reopen":
                said = "Marked bad again." if p.get("kind") == "review" else f"Hit again: {_issues.agent_error(p)}."
                gh("issue", "reopen", str(n), "--comment", _issues.safe(said, "Hit again.", uids))
                gh.label(n, remove=[x for x in (_issues.DECLINED_LABEL, _issues.GUARD_LABEL) if x in label_names(issue)])
        except (AgentFoundError, _issues.GhError, KeyError) as e:
            print(f"agent-found: {k} not filed: {type(e).__name__}: {str(e)[:200]}", file=sys.stderr)
            continue
        if n is None:   # a dry run
            continue
        out.append(_filed(k, row, n, int(p.get("runs") or 1), log_path))
        last[k] = out[-1]["payload"]
        issues[n] = {**issues.get(n, {}), "state": "open"}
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
    ap.add_argument("--new", action="store_true", help="file it even if it looks like an issue already there")
    ap.add_argument("--dry-run", action="store_true", help="print the issue; file nothing")
    args = ap.parse_args(argv)
    text = args.body if args.body is not None else args.body_file.read_text(encoding="utf-8")
    title = args.title
    if title is None:   # the title in the file: no quoted text on the command line, which pixi's parser breaks on
        if args.body is not None:
            ap.error("--title is needed with --body")
        title, text = split_title(text)
    gh = _issues.unattended(dry=args.dry_run)
    try:
        n, done = file_issue(gh, title=title, text=text, where=args.where, uids=_issues.known_uids(), new=args.new)
    except (AgentFoundError, _issues.GhError) as e:
        print(f"agent-found: {e}", file=sys.stderr)
        return 1
    if args.dry_run:
        print(f"[{', '.join([LABEL, *evidence(text)])}] {title}\n\n{body(text, args.where)}")
        return 0
    said = {"filed": "filed", "open": "already open", "reopened": "seen before, reopened",
            "noted": "declined before: noted there, still closed (`--new` if it is another defect)"}[done]
    print(f"{said}: {_issues.issue_url(gh.repo, n)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
