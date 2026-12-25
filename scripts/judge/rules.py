#!/usr/bin/env python3
"""Which helpers do agents keep writing again? The convention check's `should reuse` findings, by the helper named.

On demand, no model call: what to read before adding a write-time rule (`maintainability_lint.REUSE_RULES`). It
replaced a weekly tally of every finding against CLAUDE.md's sections (docs/todo/JUDGE_BACKLOG_PLAN.md, S7).

    pixi run judge-rules                 # helpers named in 2+ sessions over the last 90 days
    pixi run judge-rules -- --days 30 --sessions 3
"""
from __future__ import annotations

import argparse
import datetime as _dt
import pathlib
import re
import sys
import typing as _t

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parents[2] / "python"))
from cecelia.effectiveness.log import read_events  # noqa: E402

#: "closest canonical `x`", "the closest existing helper is `x`", "canonical is `x`": the first name after it.
_HELPER = re.compile(r"(?:canonical|closest existing)[^`]{0,40}`([^`]+)`", re.I)


def helpers(events: _t.Iterable[dict], since: str) -> list[tuple[str, dict[str, dict]]]:
    """(helper, session → its newest finding naming it), the most sessions first."""
    found: dict[str, dict[str, dict]] = {}
    for r in events:
        p = r.get("payload") or {}
        if r.get("event") != "convention_check_finding" or p.get("marker") != "should reuse" or r.get("ts", "") < since:
            continue
        if m := _HELPER.search(p.get("desc") or ""):
            name = m[1].split("(")[0].strip()   # `write_atomic(path)` and `write_atomic` are one helper
            found.setdefault(name, {})[r.get("session") or p.get("slug") or ""] = p
    return sorted(found.items(), key=lambda kv: (-len(kv[1]), kv[0]))


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--days", type=int, default=90)
    ap.add_argument("--sessions", type=int, default=2, help="named in at least this many sessions")
    args = ap.parse_args(argv)
    since = (_dt.datetime.now(_dt.timezone.utc) - _dt.timedelta(days=args.days)).isoformat()
    for name, by_session in helpers(read_events(), since):
        if len(by_session) >= args.sessions:
            print(f"{name}: {len(by_session)} sessions")
            for p in by_session.values():
                print(f"  {p.get('slug')}  {p.get('file')}:{p.get('line')}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
