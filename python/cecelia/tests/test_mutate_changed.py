"""`scripts/mutate_changed.py` picks the mutants that edit a changed line (TEST_VALUE_PLAN.md → P4).

The mutants file is mutmut 3.8.1's own output for `dim_utils._store_axis_order`: its `__mutmut_orig`
copy and mutant 3 (`!=` → `==`), copied as mutmut wrote them, blank lines before the mutant's `def`
included. In the source the function's `def` is line 24 and the `!=` comparison line 27.
"""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import subprocess
import tempfile
import time
import unittest
from unittest import mock

from cecelia.effectiveness.git_context import parse_diff

_REPO = pathlib.Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location("mutate_changed", _REPO / "scripts" / "mutate_changed.py")
mc = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mc)

_ORIG = '''def x__store_axis_order__mutmut_orig(axes, ndim):
  """Upper-case axis letters from NGFF `axes` when they name each of `ndim` dimensions once, all of
  them T/Z/C/Y/X; else None (the caller falls back to the OME-XML)."""
  if not axes or len(axes) != ndim:
    return None
  order = [str(a).upper() for a in axes]
  if len(set(order)) != ndim or not set(order) <= set("TZCYX"):
    return None
  return order'''
_MUT3 = '''


def x__store_axis_order__mutmut_3(axes, ndim):
  """Upper-case axis letters from NGFF `axes` when they name each of `ndim` dimensions once, all of
  them T/Z/C/Y/X; else None (the caller falls back to the OME-XML)."""
  if not axes or len(axes) == ndim:
    return None
  order = [str(a).upper() for a in axes]
  if len(set(order)) != ndim or not set(order) <= set("TZCYX"):
    return None
  return order'''


class ChangedMutantsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.mutfile = pathlib.Path(tmp.name) / "dim_utils.py"
        orig, mut = _ORIG.split("\n"), _MUT3.split("\n")
        self.mutfile.write_text("\n".join(orig + mut) + "\n", encoding="utf-8")
        spans = {"x__store_axis_order__mutmut_orig": [1, len(orig)],
                 "x__store_axis_order__mutmut_3": [len(orig) + 1, len(orig) + len(mut)]}
        pathlib.Path(str(self.mutfile) + ".spans").write_text(
            json.dumps({"version": 1, "spans": spans}), encoding="utf-8")

    def pick(self, lines):
        return mc.py_changed_mutants(self.mutfile, {"x__store_axis_order": 24}, set(lines))

    def test_a_mutant_on_a_changed_line_is_picked(self):
        self.assertEqual(self.pick({27}), {"x__store_axis_order__mutmut_3": {
            "line": 27, "orig": "if not axes or len(axes) != ndim:", "new": "if not axes or len(axes) == ndim:"}})

    def test_a_mutant_off_the_changed_lines_is_not(self):
        # the lines around it; 25 (the docstring) is where the blank lines mutmut wrote before the
        # mutant's `def` would land if the two copies were lined up from the top
        self.assertEqual(self.pick({21, 22, 23, 25, 26, 28, 30}), {})


class MovedLinesTest(unittest.TestCase):
    """Code moved verbatim is not new code; a lone line that repeats an old one is."""
    _MOVE = ("diff --git a/app/src/old.jl b/app/src/old.jl\ndeleted file mode 100644\n--- a/app/src/old.jl\n+++ /dev/null\n"
             "@@ -1,4 +0,0 @@\n-function f(x)\n-    x < 3\n-end\n-g(x) = 1\n"
             "diff --git a/app/src/new.jl b/app/src/new.jl\n--- a/app/src/new.jl\n+++ b/app/src/new.jl\n"
             "@@ -4,0 +5,6 @@\n+  function f(x)\n+\n+      x < 3\n+  end\n+g(x) = 2\n+x < 3\n")

    def test_a_block_moved_from_a_deleted_file_is_not_changed(self):
        # indentation and a blank line aside it is the removed block; the edited g and the lone
        # second `x < 3` are new
        self.assertEqual(mc.unmoved_lines(parse_diff(self._MOVE)), {"app/src/new.jl": {9, 10}})

    def test_boilerplate_removed_here_and_there_is_no_block(self):
        # `end` and `return nothing` removed in separate hunks don't make a moved block of the new guard
        diff = ("diff --git a/app/src/a.jl b/app/src/a.jl\n--- a/app/src/a.jl\n+++ b/app/src/a.jl\n"
                "@@ -3,1 +2,0 @@\n-end\n@@ -9,1 +7,0 @@\n-    return nothing\n"
                "diff --git a/app/src/b.jl b/app/src/b.jl\n--- a/app/src/b.jl\n+++ b/app/src/b.jl\n"
                "@@ -1,0 +2,3 @@\n+    x < limit || return nothing\n+    return nothing\n+end\n")
        self.assertEqual(mc.unmoved_lines(parse_diff(diff)), {"app/src/a.jl": set(), "app/src/b.jl": {2, 3, 4}})

    def test_lines_removed_from_a_test_file_excuse_nothing(self):
        diff = self._MOVE.replace("app/src/old.jl", "app/test/suite/old.jl")
        self.assertEqual(mc.unmoved_lines(parse_diff(diff)), {"app/src/new.jl": {5, 7, 8, 9, 10}})


class FunctionsAndRangesTest(unittest.TestCase):
    def test_the_function_or_method_holding_a_changed_line(self):
        with tempfile.TemporaryDirectory() as d:
            src = pathlib.Path(d) / "m.py"
            src.write_text("X = 1\n\ndef f():\n    return 1\n\nclass C:\n    @staticmethod\n"
                           "    def g():\n        return 2\n", encoding="utf-8")
            self.assertEqual(mc.py_funcs(src, {4}), {"x_f": 3})
            self.assertEqual(mc.py_funcs(src, {7}), {"xǁCǁg": 8})   # a decorator line counts
            self.assertEqual(mc.py_funcs(src, {1}), {})             # module level: no function

    def test_julia_definition_owning_a_line(self):
        with tempfile.TemporaryDirectory() as d:
            src = pathlib.Path(d) / "m.jl"
            src.write_text("const K = (1, 2)\n\nfunction f!(x)\n    x + 1\nend\n\ng(x) = x * 2\n",
                           encoding="utf-8")
            self.assertEqual(mc.jl_names(src, {4}), {"f!"})
            self.assertEqual(mc.jl_names(src, {1, 7}), {"K", "g"})

    def test_tests_found_by_name_and_the_names_no_test_has(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(mc, "ROOT", pathlib.Path(d)):
            t = pathlib.Path(d, "python/cecelia/tests")
            t.mkdir(parents=True)
            (t / "test_a.py").write_text("from cecelia.utils import czi_meta\nczi_meta.parse_settings(x)\n",
                                         encoding="utf-8")
            (t / "test_b.py").write_text("parse_settings(x)  # another module's\n", encoding="utf-8")
            (t / "test_c.py").write_text("from cecelia.utils import czi_meta\nczi_meta.Reader().read()\n",
                                         encoding="utf-8")
            hits, unnamed = mc.py_tests("cecelia.utils.czi_meta", ["x_parse_settings", "x__band", "xǁReaderǁread"], set())
            self.assertEqual([h.name for h in hits], ["test_a.py", "test_c.py"])
            self.assertEqual(mc.test_paths(hits), ["python/cecelia/tests/test_a.py", "python/cecelia/tests/test_c.py"])
            self.assertEqual(unnamed, ["x__band"])
            # a test file the change itself touched is run whatever it names
            hits, _ = mc.py_tests("cecelia.utils.czi_meta", ["x__band"], {"python/cecelia/tests/test_b.py"})
            self.assertEqual([h.name for h in hits], ["test_b.py"])

    def test_a_private_helper_maps_through_its_callers_in_the_file(self):
        with tempfile.TemporaryDirectory() as d:
            src = pathlib.Path(d) / "m.py"
            src.write_text("def _band(ch):\n    return 1\n\ndef _channels(x):\n    return _band(x)\n\n"
                           "def parse_settings(x):\n    return _channels(x)\n\ndef other():\n    return 2\n",
                           encoding="utf-8")
            self.assertEqual(mc.py_with_callers(src, {"x__band"}), {"x__band", "x__channels", "x_parse_settings"})
            jl = pathlib.Path(d) / "m.jl"
            jl.write_text("_band(ch) = ch + 1\n\nfunction parse(x)\n    _band(x)  # _unused\nend\n\nother() = 2\n",
                          encoding="utf-8")
            self.assertEqual(mc.with_callers({"_band"}, mc.jl_refs(jl)), {"_band", "parse"})

    def test_a_file_whose_text_and_tests_are_unchanged_is_reused_not_mutated(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(mc, "ROOT", pathlib.Path(d)):
            root = pathlib.Path(d)
            (root / "app/src").mkdir(parents=True)
            (root / "app/test/suite").mkdir(parents=True)
            (root / "app/src/a.jl").write_text("function f(x)\n    x + 1\nend\n", encoding="utf-8")
            test = root / "app/test/suite/a.jl"
            test.write_text("@test f(1) == 2\n", encoding="utf-8")
            cache = root / "cache"
            key = mc.file_key("app/src/a.jl", {2}, [test], 20)
            mc.cache_put(cache, key, {"file": "app/src/a.jl", "results": ["killed"]})
            with mock.patch.object(mc, "run_tree", side_effect=AssertionError("mutated")):
                row = mc.run_julia("app/src/a.jl", {2}, set(), root, 120, 20, cache=cache)
            self.assertEqual(row, {"file": "app/src/a.jl", "results": ["killed"], "cached": True})
            test.write_text("@test f(1) == 2\n@test f(2) == 3\n", encoding="utf-8")   # a test added: a miss
            self.assertNotEqual(mc.file_key("app/src/a.jl", {2}, [test], 20), key)
            self.assertNotEqual(mc.file_key("app/src/a.jl", {1, 2}, [test], 20), mc.file_key("app/src/a.jl", {2}, [test], 20))

    def test_a_file_the_budget_cut_short_is_said_partial_and_still_reused(self):
        with tempfile.TemporaryDirectory() as d, mock.patch.object(mc, "ROOT", pathlib.Path(d)):
            root = pathlib.Path(d)
            (root / "app/src").mkdir(parents=True)
            (root / "app/test/suite").mkdir(parents=True)
            (root / "app/src/a.jl").write_text("function f(x)\n    x + 1\nend\n", encoding="utf-8")
            (root / "app/test/suite/a.jl").write_text("@test f(1) == 2\n", encoding="utf-8")
            cache = root / "cache"

            def julia(cmd, **_):   # three mutants on line 2, but the deadline lets one run
                if "--list" in cmd:
                    return mock.Mock(stdout="".join(f"{i}\t2\t+\t+\t-\n" for i in (1, 2, 3)), stderr="")
                pathlib.Path(cmd[4]).write_text("0\t0\t\t\t\tsurvived\n1\t2\tf\t+\t-\tkilled\n", encoding="utf-8")
                return mock.Mock(stdout="", stderr="")
            with mock.patch.object(mc, "run_tree", side_effect=julia):
                row = mc.run_julia("app/src/a.jl", {2}, set(), root, 120, 20, cache=cache)
            self.assertEqual(row["partial"], "1 of 3 mutants run before the time budget")
            with mock.patch.object(mc, "run_tree", side_effect=AssertionError("mutated again")):
                again = mc.run_julia("app/src/a.jl", {2}, set(), root, 120, 20, cache=cache)
            self.assertTrue(again["cached"])
            self.assertEqual(again["partial"], row["partial"])

    def test_line_ranges(self):
        self.assertEqual(mc.ranges({3, 4, 5, 9, 11, 12}), "3-5,9,11-12")

    def test_at_names_lines_without_a_diff(self):
        self.assertEqual(mc.at_lines(["python/cecelia/x.py:3-5,9", "app/src/a.jl:2"]),
                         {"python/cecelia/x.py": {3, 4, 5, 9}, "app/src/a.jl": {2}})
        with self.assertRaises(ValueError):
            mc.at_lines(["python/cecelia/x.py"])


class HardStopTest(unittest.TestCase):
    def test_a_file_killed_past_budget_and_grace_is_a_timed_out_row_and_the_rest_still_runs(self):
        changed = {"app/src/a.jl": {1}, "app/src/b.jl": {2}}   # Julia: mutmut is skipped on Windows
        stops = []

        def jl(rel, *a):
            stops.append(a[-1])
            if rel.endswith("a.jl"):
                raise subprocess.TimeoutExpired(["julia"], 1)
            return {"file": rel, "lines": 1, "results": ["killed"]}
        with tempfile.TemporaryDirectory() as d, \
                mock.patch.object(mc, "changed_lines", return_value=changed), \
                mock.patch.object(mc, "repo_result_paths", return_value=["app/src/*"]), \
                mock.patch.object(mc, "unstaged_files", return_value=set()), \
                mock.patch.object(mc, "exit_on_sigterm"), \
                mock.patch.object(mc, "run_julia", side_effect=jl), \
                mock.patch.dict(os.environ, {"PIXI_PROJECT_ROOT": d}), \
                mock.patch("sys.argv", ["mutate_changed.py", "--staged", "--budget", "100", "--grace", "20",
                                        "--json", f"{d}/rows.json", "--out", d]), \
                mock.patch("builtins.print"):
            t0 = time.time()
            mc.main()
            rows = json.loads(pathlib.Path(d, "rows.json").read_text(encoding="utf-8"))["files"]
        self.assertEqual(rows[0]["note"], f"timed out after {rows[0]['secs']} s")
        self.assertEqual(rows[1]["results"], ["killed"])
        self.assertEqual(len(set(stops)), 1)   # one hard stop for the run: --budget + --grace from its start
        self.assertAlmostEqual(stops[0] - t0, 120, delta=5)


if __name__ == "__main__":
    unittest.main()
