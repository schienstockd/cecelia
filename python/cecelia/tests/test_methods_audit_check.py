"""The methods audit check (`methods_audit_check.py`): a staged diff names the audits whose input it
changed, and only those: an audit already stale before it, or re-hashed in it, is not repeated."""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import read_events
from cecelia.effectiveness.methods_audit_check import _staged_entries, run_methods_audit_check

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("methods_audit_stale", _REPO / "scripts" / "methods_audit_stale.py")
mas = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mas)

_ENTRY = "audit.md"
_HEAD = {"lib/m.py": "def audited(x):\n    return x * 2\n\n\ndef other(x):\n    return x + 1\n",
         "spec.json": json.dumps({"methodsText": ["It doubled."], "purpose": "Double"})}
_REFS = ("lib/m.py:audited", "spec.json#methodsText")


def _hash(files: dict[str, str], ref: str) -> str:
    with tempfile.TemporaryDirectory() as tmp:
        for rel, text in files.items():
            p = pathlib.Path(tmp) / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text, encoding="utf-8")
        return mas.input_hash(pathlib.Path(tmp), ref)


def _entry(files: dict[str, str]) -> str:
    rows = "\n".join(f"{_hash(files, r)}  {r}" for r in _REFS)
    return f"# Audit\n\n```methods-audit\ntask: t.task\n{rows}\n```\n"


class MethodsAuditCheckTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.log = pathlib.Path(tmp.name) / "events.jsonl"
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log)})
        env.start()
        self.addCleanup(env.stop)

    def _run(self, staged: dict[str, str], *, head: dict[str, str] = _HEAD, entry: str | None = None) -> str:
        entry = entry or _entry(_HEAD)
        tree = {**{f"HEAD:{p}": t for p, t in head.items()}, **{f":{p}": t for p, t in {**head, **staged}.items()},
                f":{_ENTRY}": entry}
        diff = "".join(f"diff --git a/{p} b/{p}\n--- a/{p}\n+++ b/{p}\n@@ -1,1 +1,1 @@\n-a\n+b\n" for p in staged)
        return run_methods_audit_check(diff, entries=[_ENTRY], show=tree.get)

    def test_a_changed_input_names_the_task_and_the_input(self):
        body = self._run({"lib/m.py": _HEAD["lib/m.py"].replace("x * 2", "x * 3")})
        self.assertIn("audit stale: `t.task`, re-run C1/C2 — changed: `lib/m.py:audited` (", body)
        (row,) = [e["payload"] for e in read_events(self.log) if e["event"] == "methods_audit_check_run"]
        self.assertEqual((row["audits_checked"], row["warnings_emitted"]), (1, 1))
        self.assertEqual(row["findings"], [{"task": "t.task", "path": _ENTRY, "refs": ["lib/m.py:audited"]}])

    def test_an_input_the_diff_removes_counts(self):
        body = self._run({"lib/m.py": _HEAD["lib/m.py"].replace("def audited", "def renamed")})
        self.assertIn("`lib/m.py:audited`", body)

    def test_another_function_in_the_same_file_does_not(self):
        body = self._run({"lib/m.py": _HEAD["lib/m.py"].replace("x + 1", "x + 5")})
        self.assertEqual(body, "_Methods audit check: run — 1 audit(s), none made stale_")

    def test_an_audit_re_hashed_in_the_same_diff_is_not_stale(self):
        new = {"spec.json": json.dumps({"methodsText": ["It tripled."], "purpose": "Double"})}
        self.assertIn("spec.json#methodsText", self._run(new))
        self.assertIn("none made stale", self._run(new, entry=_entry({**_HEAD, **new})))

    def test_an_input_already_stale_before_the_diff_is_not_repeated(self):
        old = {**_HEAD, "lib/m.py": _HEAD["lib/m.py"].replace("x * 2", "x * 9")}
        body = self._run({"lib/m.py": _HEAD["lib/m.py"].replace("x + 1", "x + 5")}, entry=_entry(old))
        self.assertIn("none made stale", body)

    def test_the_repos_own_audits_are_the_ones_checked(self):
        self.assertIn("docs/validation/runs/2026-12-21-methods-audit-af-correct.md", _staged_entries())
        self.assertNotIn("docs/validation/runs/README.md", _staged_entries())

    def test_a_file_that_does_not_parse_is_reported_not_raised(self):
        self.assertIn("`lib/m.py:audited`", self._run({"lib/m.py": "def audited(:\n"}))


if __name__ == "__main__":
    unittest.main()
