#!/usr/bin/env python3
"""The weekly pass's run records, which stopped in December 2026, and what every judge step says about a bug.

The records (one JSON per pass in `~/.cecelia-effectiveness/judge-runs/`, beside `events.jsonl`, so they follow
`CECELIA_EFFECTIVENESS_LOG` in tests) are read only: the public charts draw their history from them, and the last
one that lists bugs is where the issue list took its first answers from (`backlog._first_state`). The open bugs are
GitHub issues (`backlog.py`).
"""
from __future__ import annotations

import json
import pathlib
import sys
import typing as _t

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "python"))
from cecelia.effectiveness.state import state_dir  # noqa: E402

SCHEMA_VERSION = 1
#: What a live bug costs a user, from verify (`impact`), worst first. Judged by what it does,
#: not by who raised it.
IMPACTS = ("result", "user", "convention", "perf", "hygiene")
#: The impacts whose green fix PR merges on its own (`auto_fix.merges_itself`): a `result` one changes
#: what an analysis reports, so the owner reads it first.
AUTO_MERGE_IMPACTS = ("user", "convention")
#: The recital parser's file for a finding that named no location (`recital.py`: `("?", 0)`).
NO_FILE = "?"


def impact(b: dict) -> str | None:
    """The bug's impact from its verdict; None when verify gave none (a verdict from before the tag)."""
    v = (b.get("verify") or {}).get("impact")
    return v if v in IMPACTS else None


def impact_rank(b: dict) -> int:
    """Sort key, worst first; an untagged bug after those a user or the next change would meet."""
    i = impact(b)
    return IMPACTS.index(i) if i else IMPACTS.index("perf")


def store_root() -> pathlib.Path:
    return state_dir() / "judge-runs"


def pass_records() -> list[dict]:
    """Every pass record in the store, oldest first; a failed pass's and an unreadable file are skipped."""
    out = []
    for path in sorted(store_root().glob("*.json")):
        try:
            record = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if isinstance(record, dict) and record.get("kind") == "pass" and record.get("schema_version") == SCHEMA_VERSION:
            out.append(record)
    return out


def one_line(text: _t.Any, limit: int = 200) -> str:
    """An error message as one short line: whitespace collapsed, backticks dropped (it goes in code
    spans), cut at `limit`."""
    flat = " ".join(str(text).replace("`", "'").split())
    return flat if len(flat) <= limit else flat[:limit - 1] + "…"


def bug_location(b: dict) -> str:
    """Where a bug is, as plain text: `file:line`, or the tool an agent run's error came from when there
    was no stacktrace."""
    if b.get("review"):
        return f"run review · {b.get('cause') or '?'} · {b.get('section') or '?'}"
    if not b.get("file"):
        return f"{'repeated agent error' if b.get('repeat') else 'agent run'} · {b.get('tool') or '?'}"
    if b["file"] == NO_FILE:
        return "no file:line named"
    return f"{b['file']}:{b['line']}" if b.get("line") else b["file"]
