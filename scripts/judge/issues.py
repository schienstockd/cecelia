#!/usr/bin/env python3
"""Weekly judge — the issue mirror: each actionable bug gets a GitHub issue that opens and closes with it.

Design: docs/todo/JUDGE_WORKFLOW_PLAN.md (D7–D11, D13–D15). The local record is the only source.
Issues are written, never read: the one thing read back is each judge issue's number, title and
open/closed state, from the REST list filtered by label `judge-bug` and creator = the `gh` user, and
a number counts only if the record maps the bug to it. Bodies, comments and labels are never read,
so an outsider's text can't reach an agent, and an edit is overwritten at the bug's next change.
The one exception is `agent_found.py`: an issue an agent filed with the owner's `gh`, labelled
`agent-found`, is read once by the weekly pass's intake (owner-authored and locked, so no outsider
wrote it) and then followed here like a judge issue, except that its title and body stay the agent's.

What gets an issue: an `open` bug verify called `fix` or `decide`, stranded commits, and a repeated
agent error. Not stranded commits that were never pushed (`local`): GitHub has nothing to link, and the
record's card says what to do. A filed issue then follows its bug: closed when it is `gone` or verify found it
`fixed` (completed), when a commit on main names its key and verify hasn't re-checked it since
(`awaiting_recheck`: completed, every night by `--landed`), or `dismissed` / `wont_fix` / `parked` (not
planned), reopened when it is live again (for a landed fix: verify found it still live), labelled
`fix-landed` when a commit names its key, `in-progress` once a fix session
started from `judge-review`, and a comment with the owner's answer to a `decide` bug. Every issue is locked once filed, so only collaborators
can comment on it.

Bodies are built from the record's structured fields (D11); the prose fields are defused (`@name`
and `#N` into code spans), home paths and project/image uids are stripped, and a backstop refuses
to file a body that still carries any of those. Every `gh` call goes through `Gh`, which allows only
the issue subcommands this needs and GETs on two API paths (D14). Bodies reach `gh` on stdin
(`--body-file -`), never argv.

Usage:
    pixi run judge-issues                  # what the newest record would file, close, reopen; nothing written
    pixi run judge-issues -- --apply       # do it, and record the issue numbers in the record
    pixi run judge-issues -- --date D      # an older record, dry run only
    pixi run judge-issues -- --landed --apply   # the nightly close: only issues whose fix is on main
"""
from __future__ import annotations

import argparse
import hashlib
import importlib.util as _importlib_util
import json
import pathlib
import re
import shutil
import subprocess
import sys
import time
import typing as _t

_REPO = pathlib.Path(__file__).resolve().parents[2]

sys.path.insert(0, str(_REPO / "python"))
from cecelia.effectiveness import public_text as _public_text  # noqa: E402
from cecelia.effectiveness.git_context import git_output, origin_slug  # noqa: E402
from cecelia.effectiveness.public_text import defuse, leaks, no_local_paths  # noqa: E402,F401 — the mirror's scrubber + backstop


def _load_sibling(name: str):
    spec = _importlib_util.spec_from_file_location(f"_judge_{name}", pathlib.Path(__file__).parent / f"{name}.py")
    mod = _importlib_util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


_record = _load_sibling("record")
_run_reviews = _load_sibling("run_reviews")

LABEL = "judge-bug"
#: The one pinned issue each pass comments on (D12): found by this label + title + creator.
STATUS_LABEL, STATUS_TITLE = "judge-status", "Judge status"
#: Every label the mirror sets, created on first use (`gh label create --force` is idempotent).
#: A duplicate's extra label: it copies an existing helper, it doesn't misbehave.
DUPLICATE_LABEL = "duplication"
#: An untested bug's extra label: mutants of its function survive the tests; the code may be right.
UNTESTED_LABEL = "test-gap"
#: An agent filed it itself (`agent_found.py`): the issue is the agent's, so the mirror never rewrites
#: its title or body, only its labels, and closes it when the bug ends.
AGENT_FOUND_LABEL = "agent-found"
#: Why an agent-found issue was let in (`agent_found.evidence`).
WRONG_RESULT_LABEL, HIT_LABEL = "wrong-result", "hit"
LABELS = {LABEL: "5319e7", DUPLICATE_LABEL: "a2eeef", UNTESTED_LABEL: "bfdadc", "fix": "d73a4a", "decide": "fbca04", "fix-landed": "0e8a16", "parked": "c5def5",
          "in-progress": "1d76db", STATUS_LABEL: "bfdadc", AGENT_FOUND_LABEL: "f9d0c4",
          WRONG_RESULT_LABEL: "b60205", HIT_LABEL: "e99695"}
#: Issues created per mirror run. More are reported and filed next pass. A guard against a runaway
#: pass, not a pace: at 20 every pass from 2026-11-10 to 12-15 hit it, with up to 87 bugs waiting,
#: and fixes never wait on an issue (`--auto` reads the record).
MAX_CREATES = 100
#: The gap before every write after the first (create, lock, label, comment, close …), as GitHub asks
#: of mutating calls: a create is two or three writes, so spacing only the creates ran ~2 a second.
WRITE_GAP_S = 1.0
#: Verdicts whose open bug gets an issue.
FILED_VERDICTS = ("fix", "decide")
_PAGE = 100
_TITLE_KEY = re.compile(r"^\[([\w-]+)\]")


# ── gh, allowlisted ────────────────────────────────────────────────────────────────────────────

class GhRefused(RuntimeError):
    """A `gh` call outside the allowlist: the pass's token is the owner's, so this is what bounds it."""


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
    """The same call can work a moment later (`_TRANSIENT`). Also what `weekly.publish` and `auto_fix`
    retry their own `gh pr` calls on: each create there looks its result up before trying again."""
    return bool(_TRANSIENT.search(message) or _RATE_LIMITED.search(message))


def retry_gap(message: str) -> float:
    """How long to wait before trying a `transient` failure again: a minute on a rate limit, else
    `RETRY_GAP_S`. Every retry loop of the judge's `gh` calls waits this."""
    return RATE_LIMIT_GAP_S if _RATE_LIMITED.search(message) else RETRY_GAP_S


class GhError(RuntimeError):
    @property
    def transient(self) -> bool:
        return transient(str(self))


#: Calls safe to repeat after a transient failure: reads, and writes that land the same state twice.
#: `issue create` and `issue comment` are not (a 502 can come back after GitHub did the write);
#: `mirror` recovers a create itself, by the key in its title.
_IDEMPOTENT = {("issue", "edit"), ("issue", "close"), ("issue", "reopen"), ("issue", "lock"), ("issue", "pin"),
               ("label", "create")}
RETRIES = 2
RETRY_GAP_S = 10.0


_ALLOWED = {("issue", "create"), ("issue", "edit"), ("issue", "close"), ("issue", "reopen"),
            ("issue", "comment"), ("issue", "lock"), ("issue", "pin"), ("label", "create")}


def allowed(args: _t.Sequence[str], repo: str) -> bool:
    """D14: the issue subcommands the mirror needs, `label create`, and a GET of `user` or this repo's
    issue list. No other `gh` call runs, whatever asks for it."""
    if tuple(args[:2]) in _ALLOWED:
        return True
    if args[:1] == ["api"] and len(args) == 2:   # a bare path is a GET; any flag (-X, -f, --input) is not
        path = args[1]
        return path == "user" or path.split("?")[0] == f"repos/{repo}/issues"
    return False


def _default_run(args: list[str], input: str | None) -> str:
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
    """Every `gh` call the mirror makes. `run(args, input)` does the call (a fake in tests); `dry`
    runs only the reads and collects the writes as `planned`."""

    def __init__(self, repo: str, run: _t.Callable[[list[str], str | None], str] | None = None, *, dry: bool = False,
                 sleep: _t.Callable[[float], None] = time.sleep):
        self.repo, self._run, self.dry, self.sleep = repo, run or _default_run, dry, sleep
        self.planned: list[tuple[list[str], str | None]] = []
        self._wrote = False

    def __call__(self, *args: str, input: str | None = None) -> str:
        args = list(args)
        if not allowed(args, self.repo):
            raise GhRefused(f"gh {' '.join(args[:3])} is not on the mirror's allowlist")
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

    def judge_issues(self, owner: str, label: str = LABEL, *, bodies: bool = False) -> dict[int, dict]:
        """Every issue labelled `label` that `owner` opened, by number: `{state, title}`. The REST
        list, not search (which lags), and each one's author checked again. `bodies` adds `body` and
        `reason` (`state_reason`): only `agent_found.intake` asks, for issues an agent filed."""
        out: dict[int, dict] = {}
        page = 1
        while True:
            batch = json.loads(self("api", f"repos/{self.repo}/issues?labels={label}&creator={owner}"
                                           f"&state=all&per_page={_PAGE}&page={page}") or "[]")
            for i in batch:
                if "pull_request" not in i and (i.get("user") or {}).get("login") == owner:
                    out[i["number"]] = {"state": i["state"], "title": i["title"],
                                        **({"body": i.get("body") or "", "reason": i.get("state_reason")} if bodies else {})}
            if len(batch) < _PAGE:
                return out
            page += 1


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


def _verdict(b: dict) -> str | None:
    if b.get("kind") == "stranded":
        return "fix"
    return _record.verify_verdict((b.get("verify") or {}).get("verdict"), b)


def filed(b: dict) -> bool:
    """D7: an `open` bug that needs a person: verify said fix or decide, stranded commits, a repeated
    agent error. A `fix` whose impact is perf or hygiene isn't (`in_digest`): the report lists it."""
    if b.get("local"):   # stranded commits never pushed: nothing on GitHub to point at
        return False
    return b["status"] == "open" and not in_digest(b) and (
        _verdict(b) in FILED_VERDICTS or b.get("kind") == "stranded" or bool(b.get("repeat")))


in_digest = _record.in_digest


def title(b: dict) -> str:
    """Structured only, no prose: the key (which recovery finds it by), the verdict, where."""
    where = (f"stranded commits, PR {b.get('pr')}" if b.get("kind") == "stranded" else
             f"duplicate at {_record.bug_location(b)}" if b.get("kind") == "duplicate" else
             f"untested at {_record.bug_location(b)}" if b.get("kind") == "untested" else
             _record.bug_location(b) if b.get("file") else
             f"{'repeated ' if b.get('repeat') else ''}agent error in {b.get('tool') or '?'}")
    return f"[{b['key']}] {_verdict(b) or 'open'}: {where}"


def _agent_error(b: dict) -> str:
    """An agent run's error by its form only (D11): the tool, the HTTP status, the repeat template."""
    m = re.match(r"HTTP (\d{3})", b.get("error") or "")
    return (f"`{b.get('tool') or '?'}` failed" + (f" with HTTP {m[1]}" if m else "")
            + (f": {b['template']}" if b.get("template") else "")
            + (f", in {b['runs']} separate runs" if (b.get("runs") or 0) > 1 else ""))


#: The last line of every issue the judge files, like the 🤖 line on Claude Code PRs.
FOOTER = "⚖️ Filed by the weekly judge from its local record."


def body(b: dict, *, repo: str, sha: str, uids: _t.Collection[str] = ()) -> str:
    v = b.get("verify") or {}
    d = lambda s: defuse(s, uids)   # noqa: E731
    what = {"duplicate": "Judge duplicate", "untested": "Judge test gap"}.get(b.get("kind"), "Judge bug")
    lines = [f"**{what}** `{b['key']}` · verdict **{_verdict(b) or 'open'}** · first seen {b.get('first_seen') or '?'}", ""]
    if b.get("kind") == "stranded":
        lines += [f"**Where:** commits pushed to `{b.get('branch')}` after https://github.com/{repo}/pull/{b.get('pr')} "
                  "merged, which never reached main: " + ", ".join(f"`{c[:8]}`" for c in b.get("commits", [])), ""]
    elif b.get("file"):   # the line number is the finding's, so it links at the finding's commit
        found = _record.located_at(b)
        if found is None:
            lines += ["**Where:** the finding named no file:line", ""]
        else:   # verify's line numbers are at the SHA it read
            file, line, from_verify = found
            at = (v.get("sha") if from_verify else b.get("commit")) or sha
            lines += [f"**Where:** [`{file}:{line}`](https://github.com/{repo}/blob/{at}/{file}#L{line})"
                      f" at `{at[:8]}`" + (" (from verify; the finding named none)" if from_verify else ""), ""]
    else:
        lines += [f"**Where:** {_agent_error(b)}", ""]
    lines += [f"**Effect:** {d(v['effect'])}", ""] if v.get("effect") else []
    lines += [f"**Question:** {d(v['question'])}", ""] if v.get("question") else []
    lines += [f"**Recommendation:** {d(v['recommendation'])}", ""] if v.get("recommendation") else []
    lines += [f"**Evidence:** {d(v['evidence'])}", ""] if v.get("evidence") else []
    if b.get("file") and b.get("desc"):   # an agent error's text is its raw message: not quoted (D11)
        lines += ["**Finding** (reviewer output, quoted):", ""] + [f"> {ln}" if ln else ">" for ln in d(b["desc"]).splitlines()] + [""]
    if b.get("fix_landed"):
        lines += ["**Fix landed:** " + ", ".join(f"`{c['commit'][:8]}`" for c in b["fix_landed"])
                  + (", awaiting verify's re-check." if awaiting_recheck(b) else "; verify found the bug still live."), ""]
    lines += ["---", FOOTER]
    return "\n".join(lines) + "\n"


def safe(text: str, fallback: str, uids: _t.Collection[str] = ()) -> str:
    """A comment built partly from prose: `text`, or `fallback` if the backstop finds anything in it."""
    return fallback if leaks(text, uids) else text


def _sha(text: str) -> str:
    return hashlib.sha1(text.encode("utf-8")).hexdigest()[:12]


# ── the mirror ─────────────────────────────────────────────────────────────────────────────────

awaiting_recheck = _record.awaiting_recheck


def _commits(landed: _t.Sequence[dict]) -> str:
    return ", ".join(f"`{c['commit'][:8]}`" + (f" (#{c['pr']})" if c.get("pr") else "") for c in landed)


def _closing(b: dict, uids: _t.Collection[str] = ()) -> tuple[str, str] | None:
    """(reason, comment) for a filed bug whose issue should now be closed, or None."""
    v = b.get("verify") or {}
    if awaiting_recheck(b):
        return "completed", (f"Fix landed: {_commits(_record.unchecked_landed(b))}. Verify re-checks it; "
                             "this reopens if the bug is still live.")
    if b["status"] == "gone":
        return "completed", safe(f"Confirmed gone by the judge: {defuse(b.get('why') or '', uids)}",
                                 "Confirmed gone by the judge.", uids)
    if b["status"] == "dismissed":   # said by whoever dismissed it: the owner, verify, or the sweep's judge
        if b.get("owner_decision") == "dismissed":
            return "not planned", safe("Dismissed by the owner" + (f": {defuse(b['owner_answer'], uids)}"
                                                                   if b.get("owner_answer") else "."),
                                       "Dismissed by the owner.", uids)
        if _record.verified_fixed(b):   # a repeated error, or an older record's dismiss of a landed fix
            return "completed", safe("Fix confirmed by verify" + (f": {defuse(v['effect'], uids)}" if v.get("effect") else "."),
                                     "Fix confirmed by verify.", uids)
        if v.get("verdict") in ("dismiss", "not_a_bug"):
            return "not planned", safe("Dismissed by verify" + (f": {defuse(v['effect'], uids)}" if v.get("effect") else "."),
                                       "Dismissed by verify.", uids)
        return "not planned", safe("Dismissed by the judge" + (f": {defuse(b['why'], uids)}" if b.get("why") else "."),
                                   "Dismissed by the judge.", uids)
    if b["status"] == "wont_fix":
        return "not planned", "Closed as won't fix in `pixi run judge-review`."
    if b["status"] == "parked":
        return "not planned", safe("Parked: verify found it can't happen yet"
                                   + (f"; live once {defuse(v['trigger'], uids)}" if v.get("trigger") else "") + ".",
                                   "Parked: verify found it can't happen yet.", uids)
    if in_digest(b):
        return "not planned", (f"Real, but its impact is {_record.impact(b)}: listed in the weekly judge's digest, "
                               "with no fix session. It reopens if a later verify finds it worse.")
    return None


def _labels(b: dict) -> list[str]:
    out = [LABEL]
    out += [DUPLICATE_LABEL] if b.get("kind") == "duplicate" else []
    out += [UNTESTED_LABEL] if b.get("kind") == "untested" else []
    out += [AGENT_FOUND_LABEL] if b.get("kind") == "agent_found" else []
    out += [_verdict(b)] if _verdict(b) in FILED_VERDICTS else []
    out += ["fix-landed"] if b.get("fix_landed") else []
    out += ["parked"] if b["status"] == "parked" else []
    out += ["in-progress"] if b.get("fix_session") and b["status"] == "open" else []
    return out


def issue_url(repo: str, n: int) -> str:
    return f"https://github.com/{repo}/issues/{n}"


def issue_note(record: dict, b: dict, repo: str | None) -> str | None:
    """A bug's issue in one line, from the record alone (never GitHub): its link, `pending` (a pass
    died filing it), `missing` (the record maps it to a number that isn't an owner-filed judge
    issue), or not filed yet (over the pass's create cap). None when it has none."""
    i, report = b.get("issue") or {}, (record.get("run") or {}).get("issues") or {}
    if b["key"] in report.get("missing", []):
        return f"issue missing: #{i.get('number')} isn't a judge issue you opened; nothing is read from it"
    if i.get("number"):
        return issue_url(repo, i["number"]) if repo else f"issue #{i['number']}"
    if i.get("status") == "pending":
        return "issue pending: the last pass stopped while filing it; the next one adopts or files it"
    if b["key"] in report.get("over_cap", []):
        return "issue not filed yet: over this pass's cap; the next pass files it"
    return None


def mirror(record: dict, *, gh: Gh, previous: dict | None = None, persist: _t.Callable[[dict], None] | None = None,
           uids: _t.Collection[str] = (), max_creates: int = MAX_CREATES) -> dict:
    """Bring the judge's issues in line with `record`; returns what it did (`report`).

    Each bug's issue is `bug["issue"] = {number, state, labels, body, landed}`, carried with the bug.
    Before a create the bug is marked `{"status": "pending"}` and `persist`ed; a pass that dies before
    the number is recorded is recovered by the next one, which finds the issue by the key in its title
    (D10). Closing follows the issues GitHub lists, not `previous`: an open judge issue whose key isn't
    a live bug in `record` (a `wont_fix`, say, or one a pass that skipped the mirror stopped carrying)
    is closed, with the reason `record` gives, else `previous`, else a generic one.
    """
    owner = gh.login()
    listed = gh.judge_issues(owner)
    listed |= gh.judge_issues(owner, AGENT_FOUND_LABEL)   # an agent filed them; intake mapped them to bugs
    by_key = {m[1]: n for n, i in listed.items() if (m := _TITLE_KEY.match(i["title"]))}
    sha = record["run"]["sha"]
    report: dict[str, list] = {k: [] for k in ("filed", "updated", "closed", "reopened", "held", "over_cap", "missing")}
    labels_made: set[str] = set()
    creates = 0

    def save():
        if persist and not gh.dry:
            persist(record)

    def label(names):
        for n in names:
            if n not in labels_made:
                gh("label", "create", n, "--color", LABELS[n], "--force")
                labels_made.add(n)

    def close(n: str, key: str, b: dict | None, reason: str, comment: str) -> None:
        if b and b["status"] == "parked":
            label(["parked"])
            gh("issue", "edit", n, "--add-label", "parked")
        gh("issue", "close", n, "--reason", reason, "--comment", comment)
        if n != "<new>":
            listed[int(n)]["state"] = "closed"
        report["closed"].append(key)

    def answer(n: str, b: dict, issue: dict) -> None:
        if b.get("owner_decision") == "open" and not issue.get("answered"):
            text = (safe(f"Your answer: {defuse(b['owner_answer'], uids)}",
                         "Answered in `pixi run judge-review` (the answer isn't shown here).", uids)
                    if b.get("owner_answer") else
                    "Kept open in `pixi run judge-review`: a fix session follows verify's recommendation.")
            gh("issue", "comment", n, "--body-file", "-", input=text + "\n")
            issue["answered"] = True

    def create(b: dict, head: str, text: str) -> int | str:
        """File `b`'s issue; its number. A transient failure may have filed it anyway, so before each
        retry the list is read again and an issue with `b`'s key in its title is taken instead."""
        for attempt in range(RETRIES + 1):
            try:
                out = gh("issue", "create", "--title", head, "--body-file", "-",
                         *[a for lb in _labels(b) for a in ("--label", lb)], input=text)
                return "<new>" if gh.dry else int(out.strip().rstrip("/").rsplit("/", 1)[-1])
            except GhError as e:
                if not (e.transient and attempt < RETRIES):
                    raise
                gh.sleep(retry_gap(str(e)))
                for num, i in gh.judge_issues(owner).items():
                    listed.setdefault(num, i)
                    if (m := _TITLE_KEY.match(i["title"])) and m[1] == b["key"]:
                        return num
        raise AssertionError("unreachable")

    for b in record["bugs"]:
        issue = dict(b.get("issue") or {})
        n = issue.get("number")
        if not n and (issue.get("status") == "pending" or filed(b)):
            n = by_key.get(b["key"])   # recovery: filed, then the pass died before recording it
            if n:
                issue = {"number": n, "state": listed[n]["state"], "labels": [LABEL], "adopted": True}
        if n and n not in listed:      # deleted, relabelled, or never the owner's: never touched
            report["missing"].append(b["key"])
            continue
        if not n:
            if not filed(b) or awaiting_recheck(b):   # its fix is on main: filed only if verify finds it live
                continue
            text, head = body(b, repo=gh.repo, sha=sha, uids=uids), title(b)
            hits = leaks(head + "\n" + text, uids)
            if hits:
                report["held"].append({"key": b["key"], "why": "; ".join(hits)})
                continue
            if creates >= max_creates:
                report["over_cap"].append(b["key"])
                continue
            creates += 1
            label(_labels(b))
            if not gh.dry:
                b["issue"] = {"status": "pending"}
                save()
            n = create(b, head, text)
            gh("issue", "lock", str(n))
            issue = {"number": n, "state": "open", "labels": _labels(b), "body": _sha(text),
                     "landed": [c["commit"] for c in b.get("fix_landed", [])]}
            report["filed"].append(b["key"])
            answer(str(n), b, issue)   # an answer given before its issue existed goes on it now
            if not gh.dry:
                b["issue"] = issue
                save()
            continue
        state = listed[n]["state"]
        closing = _closing(b, uids)
        if closing and state == "open":
            if b["status"] == "parked":
                issue["labels"] = [*(issue.get("labels") or []), "parked"]
            close(str(n), b["key"], b, *closing)
            issue.update(state="closed")
            if awaiting_recheck(b):   # the close comment named the commits
                issue.update(by="landed", landed=[c["commit"] for c in b["fix_landed"]])
        elif not closing and filed(b) and state == "closed" and (b.get("kind") != "agent_found" or issue.get("state") == "closed"
                                                 and not b.get("reverify")):
            # an agent-found issue is reopened once its bug is live: closed by the judge (parked, digest),
            # or closed as completed on GitHub and verify has since found it live (`agent_found.settle`
            # sets `reverify`; verify drops it when it answers)
            gh("issue", "reopen", str(n), "--comment", safe(f"Reopened by the judge: live again ({defuse(b.get('why') or '', uids)}).",
                                                        "Reopened by the judge: live again.", uids))
            listed[n]["state"] = "open"
            issue.pop("by", None)
            issue.update(state="open")
            report["reopened"].append(b["key"])
        if filed(b):
            text, want = body(b, repo=gh.repo, sha=sha, uids=uids), _labels(b)
            hits = [] if b.get("kind") == "agent_found" else leaks(text, uids)   # its body isn't the judge's
            if hits:
                report["held"].append({"key": b["key"], "why": "; ".join(hits)})
            elif b.get("kind") == "agent_found" and want != issue.get("labels"):   # the agent's text stays
                have = issue.get("labels") or []
                label(want)
                gh("issue", "edit", str(n), *[a for lb in want if lb not in have for a in ("--add-label", lb)],
                   *[a for lb in have if lb not in want for a in ("--remove-label", lb)])
                issue.update(labels=want)
                report["updated"].append(b["key"])
            elif b.get("kind") != "agent_found" and (_sha(text) != issue.get("body") or want != issue.get("labels")):
                have = issue.get("labels") or []
                label(want)
                gh("issue", "edit", str(n), "--title", title(b), "--body-file", "-",
                   *[a for lb in want if lb not in have for a in ("--add-label", lb)],
                   *[a for lb in have if lb not in want for a in ("--remove-label", lb)], input=text)
                issue.update(body=_sha(text), labels=want)
                report["updated"].append(b["key"])
            answer(str(n), b, issue)
            new = [c for c in b.get("fix_landed", []) if c["commit"] not in issue.get("landed", [])]
            if new:
                gh("issue", "comment", str(n), "--body-file", "-", input="A commit naming this bug's key landed: "
                   + ", ".join(f"`{c['commit'][:8]}`" + (f" (https://github.com/{gh.repo}/pull/{c['pr']})"
                                                        if c.get("pr") else "") for c in new)
                   + ".\n")
                issue["landed"] = [*issue.get("landed", []), *(c["commit"] for c in new)]
        if not gh.dry:
            b["issue"] = issue
    # what's still open on GitHub for a key this record no longer has live: whatever pass dropped it,
    # mirrored or not, it closes now
    mine, before = {b["key"]: b for b in record["bugs"]}, {b["key"]: b for b in (previous or {}).get("bugs", [])}
    lead = {k: b["key"] for b in record["bugs"] for k in (b.get("sources") or [b["key"]]) if k != b["key"]}
    # an agent-found issue's title is the agent's: its key comes from the bug that took it in
    taken = {(b.get("issue") or {}).get("number"): b["key"] for b in [*before.values(), *mine.values()]
             if b.get("kind") == "agent_found"}
    for n, i in sorted(listed.items()):
        k = ((m := _TITLE_KEY.match(i["title"])) and m[1]) or taken.get(n)
        if not k or i["state"] != "open" or k in mine and not _closing(mine[k], uids) and k not in lead:
            continue
        b = mine.get(k) or before.get(k)
        closing = (_closing(b, uids) if b else None) or (
            ("not planned", f"Merged into the judge's bug `{lead[k]}`.") if k in lead else
            ("not planned", "No longer tracked by the judge."))
        close(str(n), k, b, *closing)
    save()
    return report


def close_landed(record: dict, landed: _t.Mapping[str, _t.Sequence[dict]], *, gh: Gh) -> dict[str, list[str]]:
    """The nightly settle of landed fixes. Every live bug of `record` a commit on main names (`landed`,
    `review.landed_since_pass`) gets the commits in `fix_landed` and, if verify answered before them, a
    re-check (`reverify`). Its open issue closes as completed while it waits for verify
    (`awaiting_recheck`); one this step closed reopens once verify finds the bug still live. Nothing is
    filed or edited: that stays the weekly mirror's. Returns {"closed": keys, "reopened": keys};
    `record` is changed in place (not in a dry run)."""
    owner = gh.login()
    listed = gh.judge_issues(owner) | gh.judge_issues(owner, AGENT_FOUND_LABEL)
    report: dict[str, list[str]] = {"closed": [], "reopened": []}
    for b in record["bugs"]:
        if b["status"] != "open":
            continue
        have = b.get("fix_landed") or []
        new = [c for c in landed.get(b["key"], []) if c["commit"] not in {h["commit"] for h in have}]
        nb = {**b, "fix_landed": [*have, *new]} if new else dict(b)
        if new and nb.get("verify") and _record.unchecked_landed(nb):
            nb["reverify"] = True
        issue = dict(b.get("issue") or {})
        n, state = issue.get("number"), (listed.get(issue.get("number")) or {}).get("state")
        if state == "open" and awaiting_recheck(nb):
            gh("issue", "close", str(n), "--reason", "completed", "--comment", _closing(nb)[1])
            issue.update(state="closed", by="landed", landed=[c["commit"] for c in nb["fix_landed"]])
            report["closed"].append(b["key"])
        elif state == "closed" and issue.get("by") == "landed" and not awaiting_recheck(nb) and filed(nb):
            gh("issue", "reopen", str(n), "--comment", "Reopened by the judge: verify found the bug still live "
               "after the fix landed.")
            issue.pop("by", None)
            issue.update(state="open")
            report["reopened"].append(b["key"])
        if not gh.dry:
            b.update(nb, **({"issue": issue} if n else {}))
    return report


# ── the status issue (D12) ─────────────────────────────────────────────────────────────────────

_STATUS_BODY = ("The weekly judge comments here once a pass: the bugs it filed, closed and reopened as "
                "issues (label `judge-bug`), the backlog, spend, and a failed pass.\n\n---\n" + FOOTER + "\n")


def status_issue(gh: Gh, owner: str) -> int | None:
    """The pinned Judge status issue's number: the owner's oldest one, else filed, locked and pinned
    now. None in a dry run that would file it."""
    found = sorted(n for n, i in gh.judge_issues(owner, STATUS_LABEL).items() if i["title"] == STATUS_TITLE)
    if found:
        return found[0]
    gh("label", "create", STATUS_LABEL, "--color", LABELS[STATUS_LABEL], "--force")
    out = gh("issue", "create", "--title", STATUS_TITLE, "--body-file", "-", "--label", STATUS_LABEL, input=_STATUS_BODY)
    if gh.dry:
        return None
    n = int(out.strip().rstrip("/").rsplit("/", 1)[-1])
    gh("issue", "lock", str(n))
    gh("issue", "pin", str(n))
    return n


def _keys(record: dict, keys: _t.Sequence[str], repo: str) -> str:
    """Bug keys, each linked to its issue when the record maps one."""
    nums = {b["key"]: (b.get("issue") or {}).get("number") for b in record.get("bugs", [])}
    return ", ".join(f"[`{k}`]({issue_url(repo, nums[k])})" if nums.get(k) else f"`{k}`" for k in keys)


def status_text(record: dict, report: dict | None, *, repo: str, pr: str | None = None,
                warning: str | None = None) -> str:
    """One pass's status comment, from structured fields only: no finding text, no error text (a
    failure points at the record and the cron log, which hold it)."""
    if record.get("kind") == "failure":
        return (f"**Pass {record['date']} failed** at `{record['run']['stage']}`. Nothing changed on the "
                "issues: the last pass's bugs stay the work list. The pass's local record and cron log "
                "have the error.\n")
    bugs = record["bugs"]
    n = {s: sum(b["status"] == s for b in bugs) for s in ("open", "parked")}
    lines = [f"**Pass {record['date']}** at `{record['run']['sha'][:8]}`: {n['open']} open, {n['parked']} parked, "
             f"{_record.backlog_line(record)}.", ""]
    if report is None:
        lines.append("- Issues: not mirrored this pass.")
    elif report.get("superseded_by"):   # `--date <past>`: the newest record owns the issues
        lines.append(f"- Issues: not mirrored, a back-dated pass; superseded by the pass of "
                     f"{report['superseded_by']}, which the issues follow.")
    elif "error" in report:
        lines.append("- Issues: **the mirror failed**; the record's `run.issues` and the cron log say why. "
                     "The next pass catches up.")
    else:
        for k, label in (("filed", "Filed"), ("reopened", "Reopened"), ("closed", "Closed"), ("updated", "Updated")):
            if report.get(k):
                lines.append(f"- {label}: {_keys(record, report[k], repo)}")
        if report.get("held"):
            lines.append(f"- **Held** by the body backstop, not filed: {_keys(record, [h['key'] for h in report['held']], repo)}"
                         " (the record's `run.issues` says what each still carried)")
        if report.get("over_cap"):
            lines.append(f"- Over the {MAX_CREATES}-a-pass cap, filed next pass: {len(report['over_cap'])}")
        if report.get("missing"):
            lines.append(f"- **Issue missing** (mapped, but not an issue the judge opened): {_keys(record, report['missing'], repo)}")
        if not any(report.get(k) for k in report):
            lines.append("- Issues: no change.")
    failed = sorted((record["run"].get("failed") or {}))
    if failed:
        lines.append(f"- **Judge failed** for: {', '.join(failed)}. That step didn't run this pass.")
    if warning:
        lines.append(f"- **{warning}**")
    for label, props in (("Rules", _record.rule_proposals(record)), ("Plan review", _record.plan_proposals(record))):
        if props or label == "Rules":
            lines.append(f"- {label}: {len(props)} proposal(s) in {pr}" if props and pr else
                         f"- {label}: {len(props)} proposal(s); no PR was opened" if props else f"- {label}: no proposals.")
    waiting = _record.verify_waiting(record["run"]["spend"])
    lines += [f"- Verify: {waiting}; the next pass verifies them."] if waiting else []
    lines.append(f"- Spend (list price): {_record.spend_line(record['run']['spend'])}")
    return "\n".join(lines) + "\n"


def post_status(gh: Gh, text: str) -> int | None:
    """Comment `text` on the status issue (filing it first if there is none); its number."""
    n = status_issue(gh, gh.login())
    gh("issue", "comment", str(n) if n else "<new>", "--body-file", "-", input=no_local_paths(text))
    return n


def report_lines(report: dict) -> list[str]:
    out = [f"{k.replace('_', ' ')}: {len(v)}" for k, v in report.items() if v]
    out += [f"  held {h['key']}: {h['why']}" for h in report.get("held", [])]
    return out or ["nothing to do"]


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--date", help="record to mirror (default: the newest pass record)")
    ap.add_argument("--apply", action="store_true", help="file, close and reopen for real; record the numbers")
    ap.add_argument("--landed", action="store_true",
                    help="only close the issues whose fix a commit on origin/main names (the nightly window's)")
    ap.add_argument("--until", help=argparse.SUPPRESS)   # the nightly window passes one to every step
    args = ap.parse_args(argv)
    records = _record.pass_records()
    newest = records[-1]["date"] if records else None
    if args.date:
        records = [r for r in records if r["date"] <= args.date]
    if not records:
        print("judge-issues: no pass record in the store", file=sys.stderr)
        return 1
    if args.apply and records[-1]["date"] != newest:
        # the issues mirror the newest record: an older one would reopen or close them from superseded state
        print(f"judge-issues: {records[-1]['date']} isn't the newest record ({newest}); --apply mirrors "
              "only the newest", file=sys.stderr)
        return 1
    if args.landed:
        return _main_landed(records[-1], apply=args.apply)
    # `previous` with the owner's answers in, as the weekly pass has it: a dropped bug's close says why
    earlier = _load_sibling("review").applied_pass_records(before=records[-1]["date"])
    record, previous = records[-1], (earlier[-1] if earlier else None)
    gh = Gh(repo_slug(), dry=not args.apply)
    report = mirror(record, gh=gh, previous=previous, uids=known_uids(),
                    persist=lambda r: _record.write(r, force=True))
    if gh.dry:
        for cmd, text in gh.planned:
            print("gh " + " ".join(json.dumps(a) if " " in a else a for a in cmd))
            if text:
                print("".join(f"    {ln}\n" for ln in text.splitlines()))
    print(f"{record['date']}: " + "; ".join(report_lines(report)) + ("" if args.apply else " (dry run: nothing written)"))
    return 0


def _main_landed(record: dict, *, apply: bool) -> int:
    review = _load_sibling("review")
    main = review.main_checkout()
    git_output("fetch", "-q", "origin", "main", cwd=str(main))   # best effort: as last fetched if it fails
    live = [b["key"] for b in record["bugs"] if b["status"] == "open"]
    gh = Gh(repo_slug(), dry=not apply)
    report = close_landed(record, review.landed_since_pass(record, live, main), gh=gh)
    if not gh.dry:
        _record.write(record, force=True)
    for cmd, _ in gh.planned if gh.dry else ():
        print("gh " + " ".join(json.dumps(a) if " " in a else a for a in cmd))
    print(f"{record['date']}: " + "; ".join(f"{k} {len(v)}" + (f" ({', '.join(v)})" if v else "")
                                            for k, v in report.items())
          + ("" if apply else " (dry run: nothing written)"))
    return 0


if __name__ == "__main__":
    sys.exit(main())
