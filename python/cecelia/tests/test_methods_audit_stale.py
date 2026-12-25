"""`scripts/methods_audit_stale.py` names the methods audits whose inputs changed since they were written
(`docs/todo/METHODS_CODE_AUDIT_PLAN.md` → Decision 1): a function it read, by span, or a task-spec
field. The property Decision 1 turns on is pinned first — an edit to ANOTHER function in the same file
does not make the audit stale, where a whole-file hash would.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import pathlib
import tempfile
import unittest

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("methods_audit_stale", _REPO / "scripts" / "methods_audit_stale.py")
mas = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mas)

_PY = '''"""module"""
import numpy as np

K = 6.0


def audited(x):
    # weight
    return x * K


def other(x):
    return x + 1
'''

_JL = '''# header
function audited_jl(x)
    x * 2
end

other_jl(x) = x + 1
'''

_SPEC = {"fun_name": "t.task", "methodsText": ["It doubled {a}."], "purpose": "Double",
         "params": [{"key": "a", "label": "A (µm)", "default": 1},
                    {"key": "g", "type": "group", "params": [{"key": "b", "label": "B", "default": True}]}]}

_REFS = ["lib/m.py:audited", "lib/m.py:K", "lib/m.jl:audited_jl", "spec.json#methodsText",
         "spec.json#params.default", "env.toml#deps.engine"]


class StaleAuditTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = pathlib.Path(tmp.name)
        (self.root / "lib").mkdir()
        (self.root / "lib" / "m.py").write_text(_PY, encoding="utf-8")
        (self.root / "lib" / "m.jl").write_text(_JL, encoding="utf-8")
        (self.root / "spec.json").write_text(json.dumps(_SPEC), encoding="utf-8")
        (self.root / "env.toml").write_text('[deps]\nengine = { url = "e/1.tar.gz" }\nother = "1"\n', encoding="utf-8")
        runs = self.root / "docs" / "validation" / "runs"
        runs.mkdir(parents=True)
        lines = "\n".join(f"{mas.input_hash(self.root, r)}  {r}" for r in _REFS)
        self.entry = runs / "2026-12-21-methods-audit-t.md"
        self.entry.write_text(f"# audit\n\n```methods-audit\ntask: t.task\n{lines}\n```\n", encoding="utf-8")

    def edit(self, rel, old, new):
        p = self.root / rel
        text = p.read_text(encoding="utf-8")
        self.assertIn(old, text)
        p.write_text(text.replace(old, new), encoding="utf-8")

    def stale(self):
        return mas.stale_audits(self.root)

    def test_a_fresh_entry_reads_back_and_is_not_stale(self):
        task, rows = mas.read_entry(self.entry)
        self.assertEqual(task, "t.task")
        self.assertEqual([r for _, r in rows], _REFS)
        self.assertEqual(self.stale(), [])

    def test_another_function_in_the_same_file_does_not_make_it_stale(self):
        self.edit("lib/m.py", "return x + 1", "return x + 2")
        self.edit("lib/m.jl", "other_jl(x) = x + 1", "other_jl(x) = x + 2")
        self.assertEqual(self.stale(), [])

    def test_a_comment_or_blank_line_does_not_make_it_stale(self):
        self.edit("lib/m.py", "    # weight\n", "    # the weight, reworded\n\n")
        self.assertEqual(self.stale(), [])

    def test_an_audited_function_constant_or_julia_definition_does(self):
        for rel, old, new, ref in (("lib/m.py", "return x * K", "return x / K", "lib/m.py:audited"),
                                   ("lib/m.py", "K = 6.0", "K = 4.0", "lib/m.py:K"),
                                   ("lib/m.jl", "    x * 2", "    x * 3", "lib/m.jl:audited_jl")):
            with self.subTest(ref=ref):
                before = (self.root / rel).read_text(encoding="utf-8")
                self.edit(rel, old, new)
                (row,) = self.stale()
                self.assertEqual(row["changed"], [ref])
                (self.root / rel).write_text(before, encoding="utf-8")

    def test_a_spec_field_does_including_a_nested_param_default(self):
        spec = json.loads((self.root / "spec.json").read_text(encoding="utf-8"))
        spec["params"][1]["params"][0]["default"] = False
        spec["useWhen"] = ["not hashed, so not stale"]
        (self.root / "spec.json").write_text(json.dumps(spec), encoding="utf-8")
        (row,) = self.stale()
        self.assertEqual(row["changed"], ["spec.json#params.default"])

    def test_a_pinned_dependency_does_and_its_neighbour_does_not(self):
        self.edit("env.toml", 'other = "1"', 'other = "2"')
        self.assertEqual(self.stale(), [])
        self.edit("env.toml", "e/1.tar.gz", "e/2.tar.gz")
        (row,) = self.stale()
        self.assertEqual(row["changed"], ["env.toml#deps.engine"])

    def test_a_removed_function_is_gone_and_an_unhashed_entry_is_named(self):
        self.edit("lib/m.py", "def audited(x):", "def renamed(x):")
        (self.root / "docs" / "validation" / "runs" / "2026-12-22-methods-audit-u.md").write_text(
            "# no block\n", encoding="utf-8")
        rows = {r["entry"].rsplit("/", 1)[1]: r for r in self.stale()}
        self.assertEqual(rows["2026-12-21-methods-audit-t.md"]["gone"], ["lib/m.py:audited"])
        self.assertTrue(rows["2026-12-22-methods-audit-u.md"]["unhashed"])

    def test_it_reports_and_never_fails(self):
        self.edit("lib/m.py", "return x * K", "return x / K")
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = mas.main(["--root", str(self.root)])
        self.assertEqual(code, 0)
        self.assertIn("1 of 1 stale", out.getvalue())
        self.assertIn("changed: lib/m.py:audited", out.getvalue())

    def test_hash_mode_prints_block_lines(self):
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            mas.main(["--root", str(self.root), "--hash", "lib/m.py:audited", "lib/m.py:nope"])
        first, second = out.getvalue().splitlines()
        self.assertRegex(first, r"^[0-9a-f]{12}  lib/m.py:audited$")
        self.assertEqual(second, "# does not resolve: lib/m.py:nope")


if __name__ == "__main__":
    unittest.main()
