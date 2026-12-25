"""Tests for `scripts/judge/record.py` — the old passes' records, and what every judge step says about a bug.

The store follows `CECELIA_EFFECTIVENESS_LOG` into a temp dir, so nothing touches `~/.cecelia-effectiveness`.

Run with `pixi run test-py`.
"""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import tempfile
import unittest
from unittest import mock

_REPO = pathlib.Path(__file__).resolve().parents[3]
_RECORD_PATH = _REPO / "scripts" / "judge" / "record.py"


def _load_record():
    spec = importlib.util.spec_from_file_location("record", _RECORD_PATH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _bug(id_, status="open", **over):
    return {"id": id_, "key": f"fanout-{id_.lower()}", "status": status, "file": "a.py", "line": 3,
            "desc": f"desc {id_}", "why": "still there", "first_seen": "2026-10-05", "marker": "confirmed",
            "branch": "feat/x"} | over


class _Fixture(unittest.TestCase):
    """A temp effectiveness dir: the record store sits beside its `events.jsonl`."""

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.tmp = pathlib.Path(tmp.name)
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        self.rec = _load_record()

    def store(self, date="2026-10-05", bugs=(), **over):
        """A pass's record as the weekly judge wrote it."""
        folder = self.rec.store_root()
        folder.mkdir(exist_ok=True)
        (folder / f"{date}.json").write_text(json.dumps(
            {"schema_version": 1, "kind": "pass", "date": date, "bugs": list(bugs), "rules": [], "proposals": [], "queue": [],
             "run": {"ts": f"{date}T13:59:00Z", "sha": "a" * 40, "spend": {}}} | over), encoding="utf-8")


class RecordTest(_Fixture):
    def test_where_a_bug_is(self):
        loc = self.rec.bug_location
        self.assertEqual(loc(_bug("B1", file="?", line=0)), "no file:line named")
        self.assertEqual(loc(_bug("B1", file="a.py", line=0)), "a.py")
        self.assertEqual(loc(_bug("B1")), "a.py:3")
        self.assertEqual(loc(_bug("B1", file=None, tool="set_gate", repeat=True)), "repeated agent error · set_gate")

    def test_the_worst_impact_comes_first_and_an_untagged_one_after_what_a_user_meets(self):
        order = ["result", "user", "convention", None, "hygiene"]
        bugs = [{"verify": {"impact": i} if i else {}} for i in reversed(order)]
        self.assertEqual([self.rec.impact(b) for b in sorted(bugs, key=self.rec.impact_rank)], order)

    def test_pass_records_skip_failures_junk_and_another_schema(self):
        self.store("2026-10-12")
        self.store("2026-09-28")
        self.store("2026-10-05", kind="failure")
        self.store("2026-10-06", schema_version=2)
        (self.rec.store_root() / "2026-10-01.json").write_text("{not json", encoding="utf-8")
        self.assertEqual([r["date"] for r in self.rec.pass_records()], ["2026-09-28", "2026-10-12"])


if __name__ == "__main__":
    unittest.main()
