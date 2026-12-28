#!/usr/bin/env python3
"""Agent-found issues: a wrong result ordinary use hits, or a defect a real run hit, gets an issue the judge works.

The rule (docs/todo/ISSUE_FILING_PLAN.md D1-D4, D6; `refusal`): the text says which of the two it is, on a line
of its own, in at most `MAX_WORDS` words with the title, or it isn't filed.

- `Wrong result: <what comes out, what is right>`: a wrong value, plot, exported text or run record that
  someone would use. A second line says `Who hits it: <the setting, data and steps>`: ordinary ones. A supported
  setting that isn't the default counts when its result is silently wrong; unlikely steps, an input nobody has or
  a documented limit don't.
- `Hit: <the run, log, screenshot or report>`: any other defect, met while using or running something. A
  case built to check the code is not a hit. A defect in our own tools (`OWN_TOOLS`) needs this one.

One issue per cause: the command lists the open issues that look like it (`near`) and files nothing until the
filer adds the place to one of them (`--add-to N`) or says it is a new cause (`--new-cause`). The evidence, below a
line `---` in the body file, goes to the local log under the issue's number (`EVIDENCE_EVENT`), where verify and the
fix session read it. A script that files gives a title, the place, one sentence and the full finding (`found`); what
it can't say, verify answers.

An agent that finds such a defect outside its change files it with `pixi run agent-found` instead of
leaving it in a PR description. What only the local log knows is filed the same way (`file_logged`, each
night): an error agent runs hit, a person's review of a run. The issue is authored by
the owner's `gh`, labelled `agent-found` and with its evidence, signed and locked. `backlog.py` reads the open
ones: each is verified once, then fixed, and the fix PR closes it (D7).

A filing that matches an issue already there opens no second one (`file_issue`): it is a note on a declined
one, which stays closed unless the filing shows a wrong result, or, for one ordinary use doesn't hit, a run that
did (D5), and it reopens a fixed one (D7).

Trust (docs/todo/JUDGE_WORKFLOW_PLAN.md → D7, D8, D14): only an issue the owner authored is read. Every one is
locked when it's filed, so only the owner and collaborators can comment, and comments are never read. The
body can still be edited by a collaborator: collaborators are trusted, as they are for the code.

Usage:
    pixi run agent-found -- --where path/to/file.py:123 --body-file /tmp/x.md   # title = its first line
    pixi run agent-found -- --add-to 3333 --where path/to/other.py:9 --body-file /tmp/x.md   # one more place of its cause
    pixi run agent-found -- --new-cause --where path/to/file.py:123 --body-file /tmp/x.md
    pixi run agent-found -- --dry-run …                            # print the issue, file nothing
"""
from __future__ import annotations

import argparse
import importlib.util as _importlib_util
import os
import pathlib
import re
import sys
import typing as _t
import urllib.parse

_REPO = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import auto_run  # noqa: E402
from cecelia.effectiveness.git_context import git_output, merged_pr_heads  # noqa: E402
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
#: Said of a place with no link: nothing shows that main has that line there.
UNLINKED = "(line may differ on main)"
#: What follows a place's path and line (`place`): the rest of its link, or `UNLINKED`.
_TAIL = rf"(?:\]\([^)\s]*\))?(?: {re.escape(UNLINKED)})?"
#: Where a defect is, as the body states it: one line, read back without prose parsing.
WHERE = re.compile(rf"^\*\*Where:\*\* \[?`([^`:\s]+):(\d+)`{_TAIL}", re.M)
_WHERE_ARG = re.compile(r"^([^:\s]+):(\d+)$")
#: What makes it worth an issue, as the text states it: one line each, first word fixed.
_EVIDENCE = re.compile(r"^(?:[-*] )?(?:\*\*)?(Wrong result|Hit):(?:\*\*)?[ \t]*\S", re.M | re.I)
WRONG_RESULT, HIT = "Wrong result", "Hit"
#: The label each evidence line gives its issue.
EVIDENCE_LABELS = {WRONG_RESULT.lower(): _issues.WRONG_RESULT_LABEL, HIT.lower(): _issues.HIT_LABEL}
WHO = "Who hits it"
_WHO = re.compile(rf"^(?:[-*] )?(?:\*\*)?{WHO}:(?:\*\*)?[ \t]*\S", re.M | re.I)
#: The most words of an issue, title included, and of each place added to it.
MAX_WORDS, SITE_WORDS = 60, 20
#: A place added to an issue: one more site of its cause.
ALSO = re.compile(rf"^- Also: \[?`([^`:\s]+):(\d+)`{_TAIL}: (.+)$", re.M)
_LINKED_AT = re.compile(r"\]\(https://github\.com/[^/\s]+/[^/\s]+/blob/([0-9a-f]{40})/")
#: `path:line` → the full SHA of a commit on main that has the line as it was read, or None when nobody knows one.
CommitOf = _t.Callable[[str], "str | None"]
#: Our own tooling: what goes wrong there is filed only when it broke a real night, commit or score.
OWN_TOOLS = re.compile(r"^(?:scripts|\.claude|\.githooks|\.github|docs/ai-assist|python/cecelia/effectiveness)/")
#: The full finding behind an issue, which stays in the local log: `{number, text}`.
EVIDENCE_EVENT = "issue_evidence"
#: What of one the log keeps.
EVIDENCE_MAX = 8000
NO_EVIDENCE = (f"not filed: the text has no `{WRONG_RESULT}: …` line (a wrong value, plot, exported text or run record "
               f"that someone would use) and no `{HIT}: …` line (the run, log or report where it was met; a case "
               "built to check the code doesn't count). A defect that is neither isn't filed: fix it, or call it "
               "minor in the PR description")
#: A commit changed the test of a reproduced finding (`edited_repros`).
TEST_EDITED_EVENT = "result_review_test_edited"
#: Logged when a `run_reviews.EVENT` row became an issue (`file_logged`) or was seen again while its issue is open, and
#: when an edited repro was answered (`settle_repro`): `{key, row_ts, number, runs}`. `number` is None for one that
#: needed no issue, or that the weekly judge had dismissed (`settle_swept`).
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


def pushed_commit(where: str, root: pathlib.Path = _REPO) -> str | None:
    """The commit of main that checkout `root` is based on, when its file at `where` is as that commit has it, uncommitted
    changes included; else None. On main, so the link outlives the branch."""
    file, _, line = where.rpartition(":")
    base = git_output("merge-base", "HEAD", "origin/main", cwd=str(root))
    text = git_output("show", f"{base}:{file}", cwd=str(root), errors="replace") if base else None
    if text is None or not 1 <= int(line) <= len(text.splitlines()):
        return None
    return base if git_output("diff", "--quiet", base, "--", file, cwd=str(root)) is not None else None


def unknown_commit(where: str) -> None:
    """`CommitOf` a place whose text nobody can compare any more."""
    return None


def linked_commit(said: str) -> str | None:
    """The commit a place's line in an issue links to."""
    return m[1] if (m := _LINKED_AT.search(said)) else None


def place(where: str, repo: str, commit: str | None) -> str:
    """`where` as an issue shows it: a link to the line at `commit`, or plain and marked `UNLINKED`."""
    file, _, line = where.rpartition(":")
    return (f"[`{where}`](https://github.com/{repo}/blob/{commit}/{urllib.parse.quote(file)}#L{line})" if commit
            else f"`{where}` {UNLINKED}")


def body(text: str, where: str | None, uids: _t.Collection[str] = (), *, repo: str, commit_of: CommitOf = pushed_commit) -> str:
    def shown(at: str) -> str:
        return place(at, repo, commit_of(at))
    lines = [f"**Where:** {shown(where)}", ""] if where else []
    said = ALSO.sub(lambda m: f"- Also: {shown(f'{m[1]}:{m[2]}')}: {m[3]}", show_tags(defuse(text.strip(), uids)))
    return "\n".join([*lines, said, "", "---", FOOTER]) + "\n"


def evidence(text: str) -> list[str]:
    """The labels `text`'s evidence lines earn (D3), in `EVIDENCE_LABELS` order; none: not an issue."""
    said = {m.lower() for m in _EVIDENCE.findall(text)}
    return [label for word, label in EVIDENCE_LABELS.items() if word in said]


def clip(text: str, n: int) -> str:
    """`text` on one line, its first `n` words."""
    words = text.split()
    return " ".join(words[:n]) + (" …" if len(words) > n else "")


def refusal(title: str, text: str, where: str | None) -> str | None:
    """Why this isn't an issue (D1, D4, D6), or None."""
    why = evidence(text)
    if not why:
        return NO_EVIDENCE
    if _issues.HIT_LABEL not in why:
        if OWN_TOOLS.match(where or ""):
            return (f"not filed: `{where}` is our own tooling, where only what broke a real night, commit or score is filed: "
                    f"say which on a `{HIT}: …` line, or fix it")
        if not _WHO.search(text):
            return (f"not filed: a `{WRONG_RESULT}` needs a `{WHO}: <the setting, data and steps>` line, ordinary ones. If "
                    "only unlikely steps, an input nobody has or a documented limit gives it, it isn't an issue")
    n = len(title.split()) + len(ALSO.sub("", text).split())
    if n > MAX_WORDS:
        return (f"not filed: {n} words with the title, at most {MAX_WORDS}. Keep what goes wrong, who hits it and the fix; "
                "put the evidence below a line `---`: it goes to the local log")
    return None


def near(issues: _t.Iterable[dict], title: str, where: str | None) -> list[dict]:
    """The open issues that may have the same cause: on the same file, or whose title shares half its words."""
    backlog = _load_sibling("backlog")
    file, words = (where or "").rpartition(":")[0], _words(title)
    out = []
    for i in issues:
        labels = set(label_names(i))
        if i["state"] != "open" or "pull_request" in i or backlog.is_test_gap(i["title"], labels) \
                or not labels & {*backlog.AGENT_LABELS, backlog.OWN_LABEL}:
            continue
        text, other = i.get("body") or "", _words(i["title"])
        if file and file in {m[1] for rx in (WHERE, ALSO) for m in rx.finditer(text)} \
                or _alike(words, other):
            out.append(i)
    return out


def keep_evidence(n: int, found: str, log_path: pathlib.Path | None = None) -> None:
    if found.strip():
        if log_path is None and _issues._testing() and not os.environ.get("CECELIA_EFFECTIVENESS_LOG"):
            raise RuntimeError("a test must name its own log: this would write to the real one")
        append_event(EVIDENCE_EVENT, {"number": n, "text": found.strip()[:EVIDENCE_MAX]}, log_path=log_path)


def _words(title: str) -> set[str]:
    return {w for w in re.findall(r"[a-z0-9]{3,}", title.lower())} - _PLAIN


def _alike(a: set[str], b: set[str]) -> bool:
    """Two titles share half their words."""
    return bool(a) and 2 * len(a & b) >= max(len(a), len(b))


def match(have: _t.Iterable[dict], title: str, where: str | None) -> dict | None:
    """The issue in `have` (GitHub's rows) `title` was filed as already: the one with the same title (an
    open one first), else an open one that lists this place (`ALSO`), else a closed-as-not-planned one about the
    same file, whose title shares half its words. Never one closed into another."""
    have = sorted((i for i in have if i["state"] == "open" or _issues.DUPLICATE_LABEL not in label_names(i)), key=lambda i: (i["state"] != "open", -i["number"]))
    same = next((i for i in have if " ".join(i["title"].split()) == title), None)
    file, words = (where or "").rpartition(":")[0], _words(title)
    if same or not file or not words:
        return same
    if added := next((i for i in have if i["state"] == "open" and any(
            m[1] == file and _alike(words, _words(m[3])) for m in ALSO.finditer(i.get("body") or ""))), None):
        return added
    return next((i for i in have if i["state"] == "closed" and i.get("state_reason") == "not_planned"
                 and (m := WHERE.search(i.get("body") or "")) and m[1] == file
                 and _alike(words, _words(i["title"]))), None)


def file_issue(gh: "_issues.Gh", *, title: str, text: str, where: str | None = None,
               uids: _t.Collection[str] = (), new: bool = False, labels: _t.Sequence[str] = (), found: str = "",
               log_path: pathlib.Path | None = None, commit_of: CommitOf = pushed_commit) -> tuple[int | None, str]:
    """File one agent-found issue, locked; (number, what was done). `filed` a new one; or, for one that
    `match`es: `open` already; `noted` on a declined one that stays closed; `reopened`, one of the same title
    that was fixed and is seen again, or was declined and has a new claim (`_new_claim`). `new` files whatever matches; `labels`: more of them.
    `found`: the full finding, for the local log. `commit_of`: where the places were read, this checkout unless said. None in a dry run. Refuses a text with no evidence line, and a body
    the public-text backstop flags; the rest of the rule is the command's (`refusal`), so a script's isn't lost."""
    n, done = _file(gh, title=title, text=text, where=where, uids=uids, new=new, labels=labels, commit_of=commit_of)
    if n is not None:
        keep_evidence(n, found, log_path)
    return n, done


def _new_claim(had: dict, why: _t.Sequence[str]) -> bool:
    """A declined issue `had` comes back (D5): a filing shows a wrong result, or, when it was declined because
    ordinary use doesn't hit it (`GUARD_LABEL` too), a real run hit it."""
    unusual = {_issues.DECLINED_LABEL, _issues.GUARD_LABEL} <= set(label_names(had))
    return (_issues.HIT_LABEL if unusual else _issues.WRONG_RESULT_LABEL) in why


def _file(gh: "_issues.Gh", *, title: str, text: str, where: str | None, uids: _t.Collection[str], new: bool,
          labels: _t.Sequence[str], commit_of: CommitOf) -> tuple[int | None, str]:
    if where and not _WHERE_ARG.match(where):
        raise AgentFoundError(f"--where {where!r}: give a repo-relative path:line, e.g. app/src/qc.jl:694")
    title = " ".join(title.split())
    if not title:
        raise AgentFoundError("an issue needs a title")
    why = evidence(text)
    if not why:
        raise AgentFoundError(NO_EVIDENCE)
    text_out = body(text, where, uids, repo=gh.repo, commit_of=commit_of)
    hits = leaks(title + "\n" + text_out, uids)
    if hits:
        raise AgentFoundError("not filed, the body still carries: " + "; ".join(hits))
    had = None if new else match(
        # and the weekly judge's own that are still open: a place can have been added to one
        [*gh.issues(gh.login(), label=LABEL), *gh.issues(gh.login(), label=_issues.LEGACY_LABEL, state="open")], title, where)
    declined = had is not None and had.get("state_reason") == "not_planned"
    if had and had["state"] == "open":
        return had["number"], "open"
    if declined and not _new_claim(had, why):
        gh("issue", "comment", str(had["number"]), "--body-file", "-", input="Filed again:\n\n" + text_out)
        return had["number"], "noted"
    if had and " ".join(had["title"].split()) == title:
        n = had["number"]   # the new text replaces the old: the judge reads the body, never a comment
        gh("issue", "edit", str(n), "--body-file", "-", input=text_out)
        gh.label(n, add=why, remove=[_issues.DECLINED_LABEL, _issues.GUARD_LABEL])
        gh("issue", "reopen", str(n), "--comment", "Seen again: the text above is the new report.")
        return n, "reopened"
    labels = [LABEL, *why, _issues._areas.label(_issues._areas.issue_area((where or "").rpartition(":")[0], title)), *labels]
    for name in labels:
        gh("label", "create", name, "--color", _issues.LABELS[name], "--force")
    out = gh("issue", "create", "--title", title, "--body-file", "-",
             *[a for name in labels for a in ("--label", name)], input=text_out)
    if gh.dry:
        return None, "filed"
    n = int(out.strip().rstrip("/").rsplit("/", 1)[-1])
    gh("issue", "lock", str(n))
    return n, "filed"


def _being_fixed(n: int) -> bool:
    """The unattended run is on issue `n` now."""
    run = auto_run.read()
    return bool(run.get("started") and not run.get("finished") and auto_run.alive(run)
                and re.search(rf"#{n}\b", run.get("current") or ""))


def add_sites(gh: "_issues.Gh", n: int, sites: _t.Sequence[tuple[str, str]], *, found: str = "", labels: _t.Sequence[str] = (),
              uids: _t.Collection[str] = (), path: pathlib.Path | None = None, log_path: pathlib.Path | None = None,
              commit_of: CommitOf = pushed_commit) -> None:
    """Add places (`path:line`, what goes wrong there) to open issue `n`'s text, and have it verified again (D3).
    `labels`: what they add to its evidence. Not to one being fixed, whose PR would close it without them, nor to the maintainer's own."""
    backlog = _load_sibling("backlog")
    b = next((b for b in backlog.load(gh, path=path)["bugs"] if b["number"] == n), None)
    if b is None or b["own"]:
        raise AgentFoundError(f"issue {n} is not an open issue an agent filed: `--new-cause` files a new one")
    if b["pr"] or b["in_hand"] or _being_fixed(n):
        raise AgentFoundError(f"issue {n} is being fixed, and its PR would close it without this place: file it with `--new-cause`")
    for where, said in sites:
        if not _WHERE_ARG.match(where):
            raise AgentFoundError(f"--where {where!r}: give a repo-relative path:line, e.g. app/src/qc.jl:694")
        if len(said.split()) > SITE_WORDS:
            raise AgentFoundError(f"an added place gets at most {SITE_WORDS} words, this has {len(said.split())}: {said[:80]}")
    old = next(i for i in gh.issues(gh.login(), state="open") if i["number"] == n)["body"].replace("\r\n", "\n")
    listed = {f"{m[1]}:{m[2]}" for rx in (WHERE, ALSO) for m in rx.finditer(old)}
    more = [f"- Also: {place(where, gh.repo, commit_of(where))}: {show_tags(defuse(' '.join(said.split()), uids))}" for where, said in sites if where not in listed]
    add = [x for x in labels if x not in b["labels"]]
    if more:
        text, rule, foot = old.partition("\n---\n")
        new = "\n".join([text.rstrip(), *([] if ALSO.search(text) else [""]), *more]) + ("\n" + rule + foot if rule else "\n")
        if hits := leaks("\n".join(more), uids):
            raise AgentFoundError("not added, the text still carries: " + "; ".join(hits))
        gh("issue", "edit", str(n), "--body-file", "-", input=new)
    if more or add:
        gh.label(n, add=add, remove=[_issues.DECIDE_LABEL] if _issues.DECIDE_LABEL in b["labels"] else [])
    if gh.dry:
        return
    if more or add:
        backlog.remember(n, path, verify=None, answered=None, labelled=None)
    keep_evidence(n, found, log_path)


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
            "where": f"{p['file']}:{p['line']}" if p.get("file") and p.get("line") else None,
            "commit_of": unknown_commit}   # the app that ran may have had uncommitted changes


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


def _filed(k: str, row: dict, number: int | None, runs: int, log_path: pathlib.Path | None, **more: _t.Any) -> dict:
    return append_event(FILED_EVENT, {"key": k, "row_ts": row["ts"], "number": number, "runs": runs, **more},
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


def edited_repros(events: _t.Sequence[dict], *, heads: _t.Callable = merged_pr_heads) -> list[dict]:
    """The reproduced findings whose test a merged commit changed since, each a bug for verify (`verify.nightly`): is
    its wrong result back? Asked locally (`rows`: the log rows it answers), not on GitHub: only a wrong result that is
    back is an issue. An edit whose branch hasn't merged, or that GitHub can't say it of, waits."""
    done = {(r["payload"]["key"], r["payload"]["row_ts"]) for r in events if r.get("event") == FILED_EVENT}
    findings, edits, merged = {}, {}, {}
    for r in events:
        p = r.get("payload") or {}
        if r.get("event") == "result_review_finding" and p.get("slug"):
            findings[p["slug"]] = p
        elif r.get("event") == TEST_EDITED_EVENT and r["ts"] > SWEPT and (p["slug"], r["ts"]) not in done:
            edits.setdefault(p["slug"], []).append(r)

    def on_main(r: dict) -> bool:
        if r.get("branch") not in merged:
            merged[r["branch"]] = heads(r["branch"], cwd=str(_REPO)) if r.get("branch") else None
        return any((pr.get("mergedAt") or "") >= r["ts"] for pr in merged[r["branch"]] or ())
    out = []
    for slug, rows in edits.items():
        rows, f = [r for r in rows if on_main(r)], findings.get(slug) or {}
        if rows:
            p = rows[-1]["payload"]
            out.append({"id": slug, "key": slug, "kind": "result", "marker": "reproduced finding, its test changed since",
                        "rows": rows, "file": f.get("file") or p.get("file"), "line": f.get("line") or 1,
                        "area": _issues._areas.issue_area(f.get("file") or p.get("file"), ""), "found": f.get("desc") or "",
                        "desc": "Does this code give the wrong result below? Its fix merged, and later a commit changed the "
                                f"test that showed it, `{p.get('file')}`. The reason given: {p.get('reason') or 'none'}. That "
                                "edit is no defect in itself, and neither is a test that checks less now: `fix` or `decide` "
                                "only when the wrong result is there, `fixed` when it is gone, `dismiss` when it never was "
                                f"one.\n\nThe finding: {f.get('desc') or 'not in the log; read the test'}"})
    return out


def settle_repro(b: dict, number: int | None, log_path: pathlib.Path | None = None) -> None:
    """Log verify's answer to an `edited_repros` bug, with the issue when its wrong result is back."""
    for row in b["rows"]:
        _filed(b["key"], row, number, 1, log_path, verify=b["verify"])


def file_logged(gh: "_issues.Gh", events: _t.Sequence[dict], *, uids: _t.Collection[str] = (),
                log_path: pathlib.Path | None = None) -> list[dict]:
    """An issue for each agent-run error and run review logged since `SWEPT`; the `FILED_EVENT` rows written. One key
    is one issue, found by the key, since a repeated error's count grows (`_answer`). One that can't be filed is
    printed and tried again the next night."""
    last, done, issues, out = {}, set(), None, []
    for r in events:
        if r.get("event") == FILED_EVENT:
            last[r["payload"]["key"]] = r["payload"]
            done.add((r["payload"]["key"], r["payload"]["row_ts"]))
    for row in events:
        p = row.get("payload") or {}
        k = p.get("key") if row.get("event") == _run_reviews.EVENT else None
        if not k or row.get("ts", "") <= SWEPT or (k, row["ts"]) in done:
            continue
        if issues is None:
            issues = {i["number"]: i for i in gh.issues(gh.login(), label=LABEL)}
            # the weekly judge's own issues for older keys
            issues |= {i["number"]: i for i in gh.issues(gh.login(), label=_issues.LEGACY_LABEL)}
        have = last.get(k)
        issue = issues.get(have["number"], {}) if have else {}
        what = _answer({**p, "_ts": row["ts"]}, have, issue)
        if what == "skip":
            continue
        try:
            if what == "file":   # `new`: the key decides, so a title close to a declined one's mustn't
                new = _run_issue(row)
                # filed on a night that failed before its row was written: the title names the key
                n = next((i for i, x in issues.items() if x["state"] == "open" and x.get("title") == new["title"]), None)
                if n is None:
                    n = file_issue(gh, uids=uids, new=True, log_path=log_path, **new)[0]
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


def split_evidence(text: str) -> tuple[str, str]:
    """A body file's text, and the evidence below its first line `---`."""
    head, _, found = f"\n{text}".partition("\n---\n")
    return head.strip(), found.strip()


def split_title(text: str) -> tuple[str, str]:
    """A body file's first non-empty line as the title (a leading `# ` dropped), and the rest."""
    lines = text.strip().splitlines()
    return (lines[0].lstrip("#").strip(), "\n".join(lines[1:]).strip()) if lines else ("", "")


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--title", help="one line: what is wrong, where (default: the body file's first line)")
    ap.add_argument("--where", help="repo-relative path:line of the defect")
    src = ap.add_mutually_exclusive_group(required=True)
    src.add_argument("--body", help="the issue text, with a `Wrong result: …` and `Who hits it: …`, or a `Hit: …` line")
    src.add_argument("--body-file", type=pathlib.Path, help="read the issue text from this file; below a line `---`, evidence for the log")
    how = ap.add_mutually_exclusive_group()
    how.add_argument("--add-to", type=int, metavar="N", help="one more place of open issue N's cause: the title says what goes wrong there")
    how.add_argument("--new-cause", action="store_true", help="none of the open issues it looks like has its cause")
    ap.add_argument("--dry-run", action="store_true", help="print the issue; file nothing")
    args = ap.parse_args(argv)
    text = args.body if args.body is not None else args.body_file.read_text(encoding="utf-8")
    title = args.title
    if title is None:   # the title in the file: no quoted text on the command line, which pixi's parser breaks on
        if args.body is not None:
            ap.error("--title is needed with --body")
        title, text = split_title(text)
    title = " ".join(title.split())
    text, found = split_evidence(text)
    gh, uids = _issues.unattended(dry=args.dry_run), _issues.known_uids()
    try:
        if args.add_to:
            add_sites(gh, args.add_to, [(args.where or "", title)], found="\n\n".join(x for x in (text, found) if x),
                      labels=evidence(text), uids=uids)
            print(f"{'would add' if args.dry_run else 'added'}: {_issues.issue_url(gh.repo, args.add_to)}")
            return 0
        if why := refusal(title, text, args.where):
            raise AgentFoundError(why)
        if not args.new_cause:
            like = near(gh.issues(gh.login(), state="open"), title, args.where)
            if like and not any(" ".join(i["title"].split()) == title for i in like):
                print("agent-found: not filed yet. Open already, on this file or with a like title:", file=sys.stderr)
                for i in like:
                    print(f"  #{i['number']}  {i['title']}", file=sys.stderr)
                print("The same cause as one of them: `--add-to N`. None of them: `--new-cause`.", file=sys.stderr)
                return 1
        n, done = file_issue(gh, title=title, text=text, where=args.where, uids=uids, new=bool(args.new_cause),
                             found=found)
    except (AgentFoundError, _issues.GhError) as e:
        print(f"agent-found: {e}", file=sys.stderr)
        return 1
    if args.dry_run:
        print(f"[{', '.join([LABEL, *evidence(text)])}] {title}\n\n{body(text, args.where, uids, repo=gh.repo)}")
        return 0
    said = {"filed": "filed", "open": "already open", "reopened": "seen before, reopened",
            "noted": "declined before: noted there, still closed (`--new-cause` if it is another defect)"}[done]
    print(f"{said}: {_issues.issue_url(gh.repo, n)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
