#!/usr/bin/env python3
"""Reuse check at write time — Claude Code PreToolUse hook on Edit / MultiEdit / Write.

Runs `maintainability_lint.REUSE_RULES` (the one registry recital's maintainability lint also reads)
on the lines the edit ADDS to a file in a cecelia checkout, and blocks the edit (exit 2) with one line
per hit naming the helper to use. Lines already in the file never fire, so old debt doesn't block an
unrelated edit. A deliberate use carries `MAINT-EXEMPT: <reason>` on the line or the one above.
Every match is logged as a `ratchet_hit` (blocked, or exempted → `shipped_with_finding`), so the
rules' block and exemption counts are in the effectiveness log (plan → *Reuse rules*).

Fails open: unreadable input, a file outside a cecelia checkout, or any error → exit 0.
"""
from __future__ import annotations

import collections
import json
import pathlib
import sys

_REPO_ROOT = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(_REPO_ROOT / "python"))


#: What makes a checkout a cecelia one — the same marker `check_commit_recital.py` uses.
_CECELIA_MARKER = pathlib.Path(".claude") / "hooks" / "check_commit_recital.py"


def _checkout_of(path: pathlib.Path) -> pathlib.Path | None:
    """The cecelia checkout holding `path` (any worktree, not only this hook's), or None."""
    from cecelia.effectiveness.worktree_cd_guard import checkout_root
    root = checkout_root(path.parent)
    return root if root is not None and (root / _CECELIA_MARKER).is_file() else None


def _log(findings, outcome: str | None) -> None:
    """One `ratchet_hit` row per match: a block (no outcome yet), or a `MAINT-EXEMPT` line written
    past the rule (`shipped_with_finding`) — the record the plan's kill criterion counts."""
    from cecelia.effectiveness.log import append_event
    for f in findings:
        payload = {"ratchet_id": f.check, "file": f.path, "line": f.line, "detail": f.detail}
        if outcome:
            payload["outcome"] = outcome
        try:
            append_event("ratchet_hit", payload)
        except Exception:   # the log is evidence, never a reason to block or crash an edit
            pass


def _edits(tool: str, ti: dict, current: str) -> list[tuple[str, str]]:
    """(old, new) text pairs the tool call writes; `current` is the file as it is now."""
    if tool == "Write":
        return [(current, ti.get("content") or "")]
    if tool == "Edit":
        return [(ti.get("old_string") or "", ti.get("new_string") or "")]
    if tool == "MultiEdit":
        return [(e.get("old_string") or "", e.get("new_string") or "") for e in ti.get("edits") or []]
    return []


def added_diff(rel: str, current: str, pairs: list[tuple[str, str]]):
    """A `FileDiff` whose `+` lines are the lines each pair adds (multiset difference against its
    old text), numbered where they land in the file; unchanged lines are context for the exemption
    marker."""
    from cecelia.effectiveness.git_context import DiffLine, FileDiff
    fd = FileDiff(rel)
    for old, new in pairs:
        at = current.find(old) if old and old is not current else -1
        offset = current.count("\n", 0, at) if at > 0 else 0
        before = collections.Counter(old.splitlines())
        hunk = []
        for i, text in enumerate(new.splitlines()):
            if before[text] > 0:
                before[text] -= 1
                hunk.append(DiffLine(" ", text, offset + i + 1))
            else:
                hunk.append(DiffLine("+", text, offset + i + 1))
        fd.hunks.append(hunk)
    return fd


def check(event: dict) -> str | None:
    """The block message for one PreToolUse event, or None to let it through."""
    tool = event.get("tool_name") or ""
    ti = event.get("tool_input") or {}
    if tool not in ("Edit", "MultiEdit", "Write") or not ti.get("file_path"):
        return None
    path = pathlib.Path(ti["file_path"]).resolve()
    if not path.name.endswith((".py", ".jl", ".ts", ".vue")) or (root := _checkout_of(path)) is None:
        return None
    from cecelia.effectiveness.maintainability_lint import reuse_findings, reuse_fix
    current = path.read_text(encoding="utf-8", errors="replace") if path.is_file() else ""
    rel = path.relative_to(root).as_posix()
    exempted: list = []
    findings = reuse_findings(added_diff(rel, current, _edits(tool, ti, current)), exempted)
    _log(exempted, "shipped_with_finding")
    _log(findings, None)
    if not findings:
        return None
    return ("Hand-rolled shape with a canonical helper (maintainability lint → reuse rules):\n"
            + "\n".join(f"- {f.path}:{f.line} {reuse_fix(f)}" for f in findings))


def main() -> int:
    try:
        msg = check(json.load(sys.stdin))
    except Exception:   # a broken hook must never block an edit
        return 0
    if msg:
        print(msg, file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
