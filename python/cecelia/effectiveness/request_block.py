"""The request ledger's capture: what the maintainer typed, copied from the session's transcript by
code, never paraphrased, into a LOCAL store (docs/todo/REQUEST_LEDGER_PLAN.md, decisions 1–5). Nothing
here publishes: `request_ledger` does, once the maintainer has read a local draft.

The window is the human-typed prompts since the session's last `gh pr create` that succeeded (a
non-error tool result holding `github.com/…/pull/<digits>`, in the main transcript or a subagent's),
or from session start. A blocked or failed create doesn't move it. A window with prompts starts an
**ask** (keyed by its first prompt's time); a create with no new prompt belongs to the session's
latest ask. Each prompt:

- dropped when it is only approval boilerplate (`ok`, `go ahead`, `commit pr`, `merge when green`, …);
  a trailing run of such clauses after the ask is cut, the ask kept;
- `[worked a user report]`, whole, when it mentions `user-reports/` or a user report;
- images → `[screenshot]`, `<pasted_content>` blocks → `[pasted]` (as `codrive_record.events`);
- then `public_text.defuse(strict=True)`. A block `public_text.leaks(strict=True)` still flags becomes
  `Request withheld: scrubber`; a session with no human prompt at all → `No human request`.

The store (`store_dir()`: `requests/` under `state_dir()`) holds one JSON record per create,
`<owner>__<repo>/<session>/<ask time>--<capture time>.json`, written by the Bash guard
(`.claude/hooks/claude_attribution.py` → `record_request` → `capture`) with status `pending`. Only
PreToolUse hooks exist, so the guard never sees the PR number: the record keeps the branch, and the
later ledger generator finds the merged PR for it with `gh`.

    pixi run request-block -- --session <id | transcript.jsonl> [--all-prs]   # preview, by ask
"""
from __future__ import annotations

import argparse
import dataclasses
import datetime as _dt
import json
import pathlib
import re
import sys
import time
import typing as _t

from cecelia.effectiveness import park, public_text
from cecelia.effectiveness.claude_sessions import session_transcripts, typed_by_a_person
from cecelia.effectiveness.shell_text import join_continued_lines
from cecelia.effectiveness.state import state_dir
from cecelia.utils.atomic_io import write_json_atomic

HEADING = "## Request"
WITHHELD = "Request withheld: scrubber"
NO_HUMAN = "No human request"
#: A record's status: waiting for a ledger PR, in a merged ledger, or cut by the maintainer.
PENDING, PUBLISHED, CUT = "pending", "published", "withheld"

GH_PR_CREATE = re.compile(r"\bgh\s+(?:(?:-R\s*|--repo[=\s]\s*)\S+\s+)?pr\s+(?:(?:-R\s*|--repo[=\s]\s*)\S+\s+)?create\b")
#: The same in a transcript's JSON, where a line continued with a backslash reads `\\\n`.
_RAW_PR_CREATE = re.compile(r"\bgh(?:\s|\\\\\\n)[^\"]{0,200}?\bpr(?:\s|\\\\\\n)[^\"]{0,200}?\bcreate\b")
PR_URL = re.compile(r"https://github\.com/[\w.-]+/[\w.-]+/pull/(\d+)\b")
_PR_REPO = re.compile(r"https://github\.com/([\w.-]+/[\w.-]+)/pull/\d+\b")
_HEAD_FLAG = re.compile(r"""(?:--head[=\s]|-H\s)\s*['"]?([^\s'";&|)]+)""")
_USER_LINE = re.compile(r'"type":\s*"user"')
#: Housekeeping slash commands (`/compact`, `/mcp`), `!` shell commands (`!pixi run park`) and their
#: output: not a request.
_LOCAL_COMMAND = re.compile(r"<command-name>|<local-command-(?:stdout|stderr|caveat)>|<bash-(?:input|stdout|stderr)>")
#: A bare slash command (`/compact`) an older transcript kept as plain text, without the tags.
_SLASH_ONLY = re.compile(r"\A\s*/[a-z][\w:-]*\s*\Z")
#: A brief code wrote and sent to a session as if typed; it isn't the maintainer's ask: judge-review's bug and
#: rule-proposal briefs (`scripts/judge/review.py`), and what the recital console sends (`stranded.wrap_up_prompt`,
#: `open_sessions.go_on`). `test_judge_review` and `test_work_list` pin that every one matches.
GENERATED_BRIEF = re.compile(r"\A\s*(?:Finish the work left in this worktree \(|The computer was rebooted\. When this session|"
                             r"Work (?:bug [B#]\d+|these \d+ bugs|rule proposal)\b"
                             r"[^\n]{0,200}?\bfrom the (?:weekly judge record of \d{4}-\d{2}-\d{2}|"
                             r"judge's list of open issues)\b)")
#: A pasted image (`[Image #2]`), or a screenshot `pixi run ask` names by path (`[Image: /…/clip.png]`).
_IMAGE_REF = re.compile(r"\[Image(?: #\d+|: [^\]\n]+)\]")
_USER_REPORT = re.compile(r"user[-_ ]?reports?\b", re.I)

# One approval clause; a prompt made only of these (joined by punctuation, `and`, `then`) is dropped.
_APPROVAL = (r"(?:ok(?:ay)?|k|yes|yeah|yep|sure|great|good|nice|perfect|cool|thanks|thank you|please"
             r"|sounds good|agreed|go (?:ahead|on)(?: autonomously)?|proceed|carry on|try again"
             r"|(?:let'?s |lets )?do (?:it|that|this)"
             r"|(?:continue|go|work)(?: to work)?(?: through(?: it| this)?)?(?: autonomously)?"
             r"|(?:commit(?: (?:and|&) push)?(?:,? (?:and |& )?(?:open |make |create )?(?:a |the )?pr)?"
             r"|(?:open |make |create )?(?:a |the )?pr|push)(?: when (?:ready|done))?"
             r"|merge(?: (?:it|them|both|all|the prs?|prs|your prs|all prs))?(?: when (?:green|ci is green|ci passes))?(?: ci)?"
             r"|watch(?: the)? ci(?: and merge conflicts?)?"
             r"|fix (?:if|when|what(?:ever)?) (?:necessary|needed|anything needs fixing|needs fixing|it fails))")
_APPROVAL_ONLY = re.compile(rf"(?:{_APPROVAL})(?:[\s.,;:!]+(?:(?:and|then|&)\s+)?(?:{_APPROVAL}))*[\s.,;:!]*")
#: The same clauses as a run at the END of a longer prompt, after a sentence break: cut, ask kept.
_APPROVAL_WS = _APPROVAL.replace(" ", r"\s+")
_APPROVAL_TAIL = re.compile(rf"(?<=[.!?,;:])\s*(?:(?:and|then|&)\s+)?(?:{_APPROVAL_WS})"
                            rf"(?:[\s.,;:!]+(?:(?:and|then|&)\s+)?(?:{_APPROVAL_WS}))*[\s.,;:!]*\Z", re.I)


@dataclasses.dataclass
class Prompt:
    """A typed prompt: `text`, the ask as the block shows it ("" for a prompt that only approves),
    and `approval`, the approval clauses dropped from it (the whole prompt, or a cut trailing run)."""
    ts: str
    text: str
    approval: str = ""


@dataclasses.dataclass
class Create:
    """One `gh pr create` call: its tool_use id, when it ran, when its result came, and the PR it
    opened (None: blocked, failed, or no result yet — `result_ts` "" then). `branch`: its `--head`,
    else the transcript's `gitBranch` at the call ("" when that is `HEAD`); `repo`: the opened PR's
    `owner/name` (the backfill's, `request_ledger.backfill`)."""
    id: str
    call_ts: str
    result_ts: str = ""
    pr: int | None = None
    branch: str = ""
    repo: str = ""


@dataclasses.dataclass
class Ask:
    """A window that had prompts, and every PR created under it (`key`: its first prompt's time;
    "" for creates in a session with no prompt before them)."""
    key: str
    prompts: list[Prompt]
    prs: list[int] = dataclasses.field(default_factory=list)


@dataclasses.dataclass
class Window:
    """The prompts one `gh pr create` would carry; `pr` is the PR it opened (None: not opened yet);
    `approvals`: every approval in it, as `Prompt`s whose `text` is the approval clauses."""
    prompts: list[Prompt]
    pr: int | None = None
    at: str = ""
    approvals: list[Prompt] = dataclasses.field(default_factory=list)


# ── transcript → prompts and successful creates ─────────────────────────────────────────────────

def _when(ts: str) -> _dt.datetime:
    try:
        t = _dt.datetime.fromisoformat((ts or "").replace("Z", "+00:00"))
    except ValueError:
        return _dt.datetime.min.replace(tzinfo=_dt.timezone.utc)
    return t if t.tzinfo else t.replace(tzinfo=_dt.timezone.utc)


def _entries(path: pathlib.Path, create_ids: _t.Iterable[str]) -> _t.Iterator[dict]:
    """The JSON lines worth parsing: user lines (prompts; tool results only for a known create) and
    lines naming `gh pr create`. A transcript runs to 100 MB; most lines are neither."""
    with open(path, encoding="utf-8", errors="replace") as f:
        for raw in f:
            named = "create" in raw and _RAW_PR_CREATE.search(raw) is not None
            if not named and not _USER_LINE.search(raw):
                continue
            if not named and '"tool_result"' in raw and not any(i in raw for i in create_ids):
                continue
            try:
                e = json.loads(raw)
            except ValueError:
                continue
            if isinstance(e, dict):
                yield e


def _result_text(content) -> str:
    if isinstance(content, str):
        return content
    if isinstance(content, list):
        return "\n".join(c.get("text", "") for c in content if isinstance(c, dict) and c.get("type") == "text")
    return ""


def _scan(path: pathlib.Path, *, sidechain: bool = False,
          released: _t.AbstractSet[str] = frozenset()) -> tuple[list[Prompt], list[Create]]:
    """(prompts typed by a person, every `gh pr create` call with its outcome). `sidechain`: a
    subagent's transcript, read for its creates only. `released`: prompts `pixi run release` sent
    (whitespace-normalised) — stored like typed ones, so they are skipped here."""
    prompts: list[Prompt] = []
    calls: dict[str, Create] = {}
    for e in _entries(path, calls):   # sees the create ids found so far: a result follows its call
        content = (e.get("message") or {}).get("content")
        if e.get("type") == "assistant" and isinstance(content, list):
            for b in content:
                if not (isinstance(b, dict) and b.get("type") == "tool_use" and b.get("name") == "Bash"):
                    continue
                command = join_continued_lines(str((b.get("input") or {}).get("command", "")))
                if GH_PR_CREATE.search(command):
                    head = _HEAD_FLAG.search(command)
                    git_branch = str(e.get("gitBranch") or "")
                    calls[str(b.get("id"))] = Create(
                        str(b.get("id")), str(e.get("timestamp") or ""),
                        branch=head[1].split(":", 1)[-1] if head else "" if git_branch == "HEAD" else git_branch)
            continue
        if e.get("type") != "user":
            continue
        if isinstance(content, list) and any(isinstance(b, dict) and b.get("type") == "tool_result" for b in content):
            for b in content:
                c = calls.get(str(b.get("tool_use_id"))) if isinstance(b, dict) and b.get("type") == "tool_result" else None
                if c is not None:
                    out = "" if b.get("is_error") else _result_text(b.get("content"))
                    m, where = PR_URL.search(out), _PR_REPO.search(out)
                    c.result_ts, c.pr = str(e.get("timestamp") or ""), int(m[1]) if m else None
                    c.repo = where[1] if where else ""
            continue
        if sidechain or e.get("isSidechain") or not _human(e):
            continue
        if released and " ".join(_raw_text(content).split()) in released:
            continue
        text, approval = split_prompt(content, released)
        if text or approval:
            prompts.append(Prompt(str(e.get("timestamp") or ""), text, approval))
    return prompts, list(calls.values())


def _raw_text(content) -> str:
    return content if isinstance(content, str) else " ".join(
        b.get("text", "") for b in content or [] if isinstance(b, dict) and b.get("type") == "text")


def _human(entry: dict) -> bool:
    """`typed_by_a_person`, less a headless run's prompt (`promptSource: sdk`, no `origin`) and the
    housekeeping slash commands (`/compact`), which carry no `origin` either."""
    if not typed_by_a_person(entry) or is_headless(entry):
        return False
    return not _LOCAL_COMMAND.search(_raw_text((entry.get("message") or {}).get("content")))


def is_headless(entry: dict) -> bool:
    """A user line of a headless run (`claude -p`): a script sent it."""
    return entry.get("promptSource") == "sdk" or entry.get("entrypoint") == "sdk-cli"


def prompt_text(content) -> str:
    """A typed prompt as the block shows it, before scrubbing: reminders stripped, a user report
    → `[worked a user report]`, pastes → `[pasted]`, images → `[screenshot]`; "" when it is only
    approval, and a trailing run of approval clauses cut."""
    return split_prompt(content)[0]


def split_prompt(content, released: _t.AbstractSet[str] = frozenset()) -> tuple[str, str]:
    """(`prompt_text`, the approval clauses it dropped: the whole prompt when it only approves, the
    cut trailing run, or ""). `released`: the session's release texts (whitespace-normalised); one
    that ends the prompt is cut off first — `pixi run ask` puts it after the ask."""
    blocks = [{"type": "text", "text": content}] if isinstance(content, str) else content or []
    text = "\n".join(b.get("text", "") for b in blocks if isinstance(b, dict) and b.get("type") == "text")
    images = sum(1 for b in blocks if isinstance(b, dict) and b.get("type") == "image")
    text = public_text.REMINDER.sub("", text)
    if is_generated(text):
        return "", ""
    flat = " ".join(text.split())
    cut = next((r for r in released if flat.endswith(r) and len(flat) > len(r)), None)
    if cut:
        text = flat[:-len(cut)].rstrip()
    if _USER_REPORT.search(text):
        return "[worked a user report]", ""
    text = public_text.hide_pastes(text)
    refs = len(_IMAGE_REF.findall(text))
    text = _IMAGE_REF.sub("[screenshot]", text).strip()
    text = " ".join(["[screenshot]"] * max(0, images - refs) + [text]).strip()
    if not text:
        return "", ""
    if is_approval(text):
        return "", text
    tail = _APPROVAL_TAIL.search(text)
    return (text[:tail.start()].rstrip(), tail[0].strip()) if tail else (text, "")


def is_generated(text: str) -> bool:
    """A brief code wrote (`GENERATED_BRIEF`) or a local command (`_LOCAL_COMMAND`, `_SLASH_ONLY`),
    not a typed ask."""
    return bool(GENERATED_BRIEF.search(text) or _LOCAL_COMMAND.search(text) or _SLASH_ONLY.match(text))


def is_approval(text: str) -> bool:
    """Only approval boilerplate (`ok. go ahead`, `commit pr. watch ci and merge conflicts`)."""
    return bool(_APPROVAL_ONLY.fullmatch(" ".join(text.lower().split())))


def _subagent_transcripts(transcript: pathlib.Path) -> list[pathlib.Path]:
    return sorted((transcript.parent / transcript.stem / "subagents").glob("*.jsonl"))


def scan(transcript: pathlib.Path) -> tuple[list[Prompt], list[Create]]:
    """The main transcript's prompts, and every create in it and its subagents' transcripts (a
    subagent's create has its result only there), by call time."""
    prompts, creates = _scan(transcript, released=park.released_texts(transcript.stem))
    for sub in _subagent_transcripts(transcript):
        try:
            creates += _scan(sub, sidechain=True)[1]
        except OSError:
            continue
    return prompts, sorted(creates, key=lambda c: _when(c.call_ts))


def windows(transcript: pathlib.Path, scanned: tuple[list[Prompt], list[Create]] | None = None) -> list[Window]:
    """One `Window` per create that succeeded, in order, then the open one (prompts since the last)."""
    prompts, creates = scanned or scan(transcript)
    out, since = [], None

    def window(inside: list[Prompt], pr: int | None = None, at: str = "") -> Window:
        return Window([p for p in inside if p.text], pr, at,
                      [Prompt(p.ts, p.approval) for p in inside if p.approval])

    for c in sorted((c for c in creates if c.pr), key=lambda c: _when(c.result_ts)):
        out.append(window([p for p in prompts if (since is None or _when(p.ts) > since)
                           and _when(p.ts) <= _when(c.call_ts)], c.pr, c.call_ts))
        since = _when(c.result_ts)
    out.append(window([p for p in prompts if since is None or _when(p.ts) > since]))
    return out


def asks(ws: list[Window]) -> tuple[list[Ask], Ask]:
    """The asks that got PRs, in order, and the ask a create run now would belong to: the open
    window's when it has prompts, else the session's latest (decision 1)."""
    out: list[Ask] = []
    current: Ask | None = None
    for w in ws[:-1]:
        if w.prompts or current is None:
            current = Ask(w.prompts[0].ts if w.prompts else "", w.prompts)
            out.append(current)
        current.prs.append(w.pr)
    tail = ws[-1]
    return out, (Ask(tail.prompts[0].ts, tail.prompts) if tail.prompts else current or Ask("", []))


# ── prompts → block ─────────────────────────────────────────────────────────────────────────────

def _local(ts: str) -> str:
    t = _when(ts)
    return t.astimezone().strftime("%Y-%m-%d %H:%M") if t.year > 1 else "?"


def pr_ceiling(creates: _t.Iterable[Create]) -> int | None:
    """The highest PR number a bare number may be (`public_text._pr_numbers`): the newest PR this
    session opened, plus room for other sessions' PRs; None when it opened none (no upper bound)."""
    known = [c.pr for c in creates if c.pr]
    return max(known) + 200 if known else None


def block(prompts: list[Prompt], uids: _t.Collection[str] = (), pr_max: int | None = None) -> str:
    """The `## Request` section for these prompts, scrubbed and checked."""
    if not prompts:
        return f"{HEADING}\n\n{NO_HUMAN}\n"
    parts = []
    for p in prompts:
        text = public_text.defuse(p.text, uids, strict=True, pr_max=pr_max)
        text = re.sub(r"\n\s*\n(?:\s*\n)+", "\n\n", text)   # a run of blank lines reads as one
        quoted = "\n".join(f"> {line}".rstrip() for line in text.splitlines())
        parts.append(f"**{_local(p.ts)}**\n\n{quoted}")
    body = "\n\n".join(parts)
    if public_text.leaks(body, uids, strict=True, pr_max=pr_max):
        return f"{HEADING}\n\n{WITHHELD}\n"
    return f"{HEADING}\n\n{body}\n"


def request_block(transcript: pathlib.Path, uids: _t.Collection[str] | None = None) -> str:
    """The block a `gh pr create` run now, in this session, would be recorded with."""
    scanned = scan(transcript)
    return block(asks(windows(transcript, scanned))[1].prompts,
                 public_text.local_uids() if uids is None else uids, pr_ceiling(scanned[1]))


# ── the local store ─────────────────────────────────────────────────────────────────────────────

def store_dir() -> pathlib.Path:
    """`requests/` beside the effectiveness log (`CECELIA_EFFECTIVENESS_LOG` moves both, as in
    `cron_pass.sh`): outlives the worktree, whose git dir `prune-worktrees` removes."""
    return state_dir() / "requests"


def _stamp(ts: str | float) -> str:
    t = _dt.datetime.fromtimestamp(ts, _dt.timezone.utc) if isinstance(ts, float) else _when(ts)
    return t.strftime("%Y%m%dT%H%M%SZ") if t.year > 1 else "no-ask"


def records(store: pathlib.Path | None = None) -> list[dict]:
    """Every record in the store, oldest capture first; unreadable files skipped."""
    out = []
    for f in sorted((store or store_dir()).glob("*/*/*.json")):
        try:
            r = json.loads(f.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(r, dict):
            out.append({**r, "_path": str(f)})
    return out


def capture(transcript: pathlib.Path, *, session: str, repo: str, branch: str = "", cwd: str = "",
            store: pathlib.Path | None = None, uids: _t.Collection[str] | None = None,
            now: float | None = None) -> pathlib.Path:
    """The guard's half: record the create about to run, `pending`, under its ask and branch (what the
    ledger generator matches to the merged PR), with every approval in its window
    (`approvals`: their time and the approval clauses, local data for an approval or auto-merge
    tier, never published). Returns the file."""
    scanned = scan(transcript)
    ws = windows(transcript, scanned)
    ask = asks(ws)[1]
    store = store or store_dir()
    now = time.time() if now is None else now
    rec = {"repo": repo, "branch": branch, "session": session, "ask": ask.key, "captured": _stamp(now),
           "cwd": cwd, "status": PENDING, "approvals": [{"ts": p.ts, "text": p.text} for p in ws[-1].approvals],
           "prompts": [{"ts": p.ts, "text": p.text} for p in ask.prompts],
           "block": block(ask.prompts, public_text.local_uids() if uids is None else uids,
                          pr_ceiling(scanned[1]))}
    path = record_path(store, repo, session, ask.key, _stamp(now))
    path.parent.mkdir(parents=True, exist_ok=True)
    write_json_atomic(path, rec)
    return path


def record_path(store: pathlib.Path, repo: str, session: str, ask: str, captured: str) -> pathlib.Path:
    """`<owner>__<repo>/<session>/<ask time>--<capture time>.json` under `store`."""
    safe = lambda s: re.sub(r"[^\w.-]", "_", s) or "_"   # noqa: E731
    return store / safe(repo.replace("/", "__")) / safe(session) / f"{_stamp(ask)}--{captured}.json"


# ── preview CLI ─────────────────────────────────────────────────────────────────────────────────

def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog="request-block", description="Preview the ## Request block(s) a session "
                                 "would record. Local only: nothing is published.")
    ap.add_argument("--session", required=True, help="session id or transcript .jsonl path")
    ap.add_argument("--all-prs", action="store_true", help="every ask that got a PR, with its PRs under it")
    a = ap.parse_args(argv)
    found = session_transcripts(a.session)
    if not found:
        print(f"request-block: no transcript for {a.session}", file=sys.stderr)
        return 2
    transcript, uids = found[0], public_text.local_uids()
    scanned = scan(transcript)
    pr_max = pr_ceiling(scanned[1])
    done, current = asks(windows(transcript, scanned))
    for ask in (done if a.all_prs else [current]):
        prs = ", ".join(str(n) for n in ask.prs) if ask.prs else "next gh pr create"
        when = _local(ask.key) if ask.key else "no prompt"
        print(f"<!-- {transcript.stem}: ask {when}; PRs: {prs} -->\n{block(ask.prompts, uids, pr_max)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
