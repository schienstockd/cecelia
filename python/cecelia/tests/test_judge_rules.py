"""Tests for `scripts/judge/rules.py` — the helpers agents keep writing again.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import unittest

from cecelia.tests.test_judge_issues import load_judge


def finding(session: str, desc: str, *, ts: str = "2026-12-01T00:00:00Z", marker: str = "should reuse") -> dict:
    return {"event": "convention_check_finding", "session": session, "ts": ts,
            "payload": {"slug": f"s-{session}", "marker": marker, "desc": desc, "file": "a.py", "line": 3}}


class HelpersTest(unittest.TestCase):
    def test_helpers_by_the_sessions_that_wrote_them_again(self):
        rows = [finding("a", "duplicates the write; canonical is `write_atomic(path)`"),
                finding("a", "the closest canonical `write_atomic` does this"),   # the same session counts once
                finding("b", "closest existing helper is `write_atomic`, in atomic_io"),
                finding("c", "closest canonical: `esc`"),
                finding("d", "canonical is `esc`", ts="2026-01-01T00:00:00Z"),   # before the window
                finding("e", "canonical is `esc`", marker="missing doc"),
                finding("f", "copied code, no helper named")]
        got = [(name, sorted(by)) for name, by in load_judge("rules").helpers(rows, "2026-11-01")]
        self.assertEqual(got, [("write_atomic", ["a", "b"]), ("esc", ["c"])])


if __name__ == "__main__":
    unittest.main()
