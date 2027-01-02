"""The test value check (`effectiveness/test_value.py`, TEST_VALUE_PLAN.md → P4): which tests a staged
diff adds, the `passes on base` and `untested` findings, their log rows, and recital and the commit
hook knowing the `tv-` slugs. The subprocess seams are faked: no Julia, no mutmut."""
from __future__ import annotations

import importlib.util
import os
import pathlib
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock

from cecelia.effectiveness import read_events, recital, settings
from cecelia.effectiveness import test_value as tv
from cecelia.effectiveness.git_context import parse_diff
from cecelia.effectiveness.recital import run_recital

_REPO = pathlib.Path(__file__).resolve().parents[3]

_SRC = """diff --git a/python/cecelia/utils/czi_meta.py b/python/cecelia/utils/czi_meta.py
--- a/python/cecelia/utils/czi_meta.py
+++ b/python/cecelia/utils/czi_meta.py
@@ -10,1 +10,1 @@
-    return a
+    return b
"""
_PY_TEST = """diff --git a/python/cecelia/tests/test_czi_meta.py b/python/cecelia/tests/test_czi_meta.py
--- a/python/cecelia/tests/test_czi_meta.py
+++ b/python/cecelia/tests/test_czi_meta.py
@@ -3,0 +4,3 @@
+    def test_the_band(self):
+        self.assertEqual(1, 1)
+
"""
_PY_TEST_TEXT = "import unittest\n\nclass Band(unittest.TestCase):\n    def test_the_band(self):\n        self.assertEqual(1, 1)\n\n    def test_old(self):\n        pass\n"
_JL_TEST = """diff --git a/app/test/suite/acq.jl b/app/test/suite/acq.jl
--- a/app/test/suite/acq.jl
+++ b/app/test/suite/acq.jl
@@ -20,0 +21,2 @@
+    # a comment first
+    @test f(1) == 2
"""
_GLOBS = ["python/cecelia/utils/*"]
_VUE = """diff --git a/frontend/src/components/SelectionTable.vue b/frontend/src/components/SelectionTable.vue
--- a/frontend/src/components/SelectionTable.vue
+++ b/frontend/src/components/SelectionTable.vue
@@ -30,1 +30,1 @@
-.a { top: 0 }
+.a { top: auto }
"""
#: A component laid out as lines 1-3 `<template>` (with a nested `<template v-if>`), 4-20 `<script>`,
#: 21-40 `<style>`, before and after the change: `_VUE`'s line 30 is a style rule.
_VUE_TEXT = ("<template>\n  <template v-if=\"a\"><b/></template>\n</template>\n<script setup lang=\"ts\">\n"
             + "const x = 1\n" * 15 + "</script>\n<style scoped>\n" + ".a { top: 0 }\n" * 18 + "</style>\n")
_VUE_SCRIPT = _VUE.replace("@@ -30,1 +30,1 @@\n-.a { top: 0 }\n+.a { top: auto }", "@@ -10,1 +10,1 @@\n-const x = 1\n+const x = 2")
_VUE_TEMPLATE_GONE = _VUE.replace("@@ -30,1 +30,1 @@\n-.a { top: 0 }\n+.a { top: auto }", "@@ -2,1 +1,0 @@\n-  <b/>")
_JL_SCAN_TEST = _JL_TEST.replace("+    # a comment first", "+    for (d, _, fs) in walkdir(_app_src), f in fs")
_FE_TEST = """diff --git a/frontend/src/utils/stickyHead.test.ts b/frontend/src/utils/stickyHead.test.ts
--- a/frontend/src/utils/stickyHead.test.ts
+++ b/frontend/src/utils/stickyHead.test.ts
@@ -9,0 +10,3 @@
+  // the lift
+  it('lifts', () => {
+  })
"""
_BROWSER_TEST = """diff --git a/frontend/src/components/SelectionTable.browser.test.ts b/frontend/src/components/SelectionTable.browser.test.ts
--- a/frontend/src/components/SelectionTable.browser.test.ts
+++ b/frontend/src/components/SelectionTable.browser.test.ts
@@ -0,0 +1,1 @@
+test('pins', () => {})
"""


class AddedTestsTest(unittest.TestCase):
    def test_the_test_methods_and_suite_files_the_diff_adds(self):
        a = tv.added_tests(parse_diff(_PY_TEST + _JL_TEST), lambda p: _PY_TEST_TEXT)
        self.assertEqual(a.python, {"python/cecelia/tests/test_czi_meta.py": ["cecelia.tests.test_czi_meta.Band.test_the_band"]})
        self.assertEqual(a.julia, ["app/test/suite/acq.jl"])
        self.assertEqual(a.first, ("python/cecelia/tests/test_czi_meta.py", 4))

    def test_an_added_julia_test_that_walks_a_directory_is_marked(self):
        self.assertFalse(tv.added_tests(parse_diff(_JL_TEST), lambda p: "").scans_files)
        self.assertTrue(tv.added_tests(parse_diff(_JL_SCAN_TEST), lambda p: "").scans_files)
        ratchet = _JL_TEST.replace("+    # a comment first", "+    roots = (_app_src, _api_src)\n+    for root in roots, (d, _, fs) in walkdir(root), f in fs")
        self.assertTrue(tv.added_tests(parse_diff(ratchet.replace("@@ -20,0 +21,2 @@", "@@ -20,0 +21,3 @@")),
                                       lambda p: "").scans_files)   # the root named on the line before
        local_src = _JL_TEST.replace("+    # a comment first", "+    cp(src, dst)\n+    for (d, _, fs) in walkdir(dst), f in fs")
        self.assertFalse(tv.added_tests(parse_diff(local_src.replace("@@ -20,0 +21,2 @@", "@@ -20,0 +21,3 @@")),
                                        lambda p: "").scans_files)   # a walk of its own output
        fixtures = _JL_TEST.replace("+    # a comment first", "+    root = joinpath(dirname(pathof(Cecelia)), \"..\", \"test-data\")\n+    for (d, _, fs) in walkdir(root), f in fs")
        self.assertFalse(tv.added_tests(parse_diff(fixtures.replace("@@ -20,0 +21,2 @@", "@@ -20,0 +21,3 @@")),
                                        lambda p: "").scans_files)   # pathof( to reach fixtures
        suite_const = _JL_TEST.replace("+    # a comment first", "+    for (d, _, fs) in walkdir(joinpath(_SUITE_APP_SRC, \"tasks\")), f in fs")
        self.assertTrue(tv.added_tests(parse_diff(suite_const), lambda p: "").scans_files)
        own_output = _JL_TEST.replace("+    # a comment first", "+    @test readdir(img._dir) == [\"ccid.json\"]")
        self.assertFalse(tv.added_tests(parse_diff(own_output), lambda p: "").scans_files)

    def test_a_julia_location_is_the_first_added_test_line(self):
        self.assertEqual(tv.added_tests(parse_diff(_JL_TEST), lambda p: "").first, ("app/test/suite/acq.jl", 22))

    def test_source_is_app_src_and_python_cecelia_not_tests(self):
        self.assertEqual(tv.source_changes(parse_diff(_SRC + _PY_TEST + _JL_TEST)), ["python/cecelia/utils/czi_meta.py"])

    def test_frontend_source_counts_and_its_vitest_files_are_tests(self):
        files = parse_diff(_VUE + _FE_TEST + _BROWSER_TEST)
        self.assertEqual(tv.source_changes(files), ["frontend/src/components/SelectionTable.vue"])
        a = tv.added_tests(files, lambda p: "")
        self.assertEqual(a.frontend, ("frontend/src/utils/stickyHead.test.ts",
                                      "frontend/src/components/SelectionTable.browser.test.ts"))
        self.assertEqual(a.first, ("frontend/src/utils/stickyHead.test.ts", 11))   # the `it(`, not the comment

    def test_what_renders(self):
        for p in ("frontend/src/components/X.vue", "frontend/src/style.css", "frontend/src/utils/stickyHead.ts"):
            self.assertTrue(tv.renders(p), p)
        for p in ("frontend/src/utils/imageTable.ts", "frontend/src/components/X.browser.test.ts",
                  "frontend/src/test/browser/mount.ts", "app/src/a.jl"):
            self.assertFalse(tv.renders(p), p)


class BulletsTest(unittest.TestCase):
    added = tv.Added({"python/cecelia/tests/test_czi_meta.py": ["m.C.test_a"]}, ["app/test/suite/acq.jl"], ("x.py", 4))

    def test_passes_on_base_only_when_no_language_failed_there(self):
        self.assertIn("[**passes on base**]", tv.base_bullet(self.added, {"py": False, "jl": False}))
        self.assertIsNone(tv.base_bullet(self.added, {"py": False, "jl": True}))
        self.assertIsNone(tv.base_bullet(self.added, {}))   # nothing ran: no claim either way

    def test_one_untested_finding_per_function_at_its_def(self):
        rows = [{"file": "f.py", "results": ["killed", "survived", "survived", "survived", "survived"],
                 "survivor_detail": [{"fn": "_band", "def": 140, "line": 143 + i, "orig": "a", "new": "b"} for i in range(4)]
                 + [{"fn": "_other", "def": 200, "line": 201, "orig": "x == 1", "new": "x != 1"}]}]
        out = tv.mutation_bullets(rows)
        self.assertEqual(len(out), 2)
        self.assertTrue(out[0].startswith("- **f.py:140** — `_band`: 4 of 5 mutants"))
        self.assertIn("(+1 more)", out[0])
        self.assertIn("never from this code's own output", out[0])   # the definition rule, every time
        self.assertTrue(out[1].endswith("[**untested**]"))

    def test_lines_nothing_mutated_are_named(self):
        rows = [{"file": "api/src/viewer_api.jl", "lines": 5, "note": "not mutated (not in module Cecelia or python/cecelia)"},
                {"file": "a.jl", "lines": 2, "note": "no mutant on a changed line", "results": []},
                {"file": "b.py", "results": ["killed"]}]
        note = tv.unseen_note(rows + [{"file": "c.jl", "results": ["killed"], "partial": "1 of 5 mutants run before the time budget"}])
        self.assertIn("_Partly mutated: `c.jl` (1 of 5 mutants run before the time budget)._", note)
        self.assertIn("`api/src/viewer_api.jl`", note)
        self.assertNotIn("a.jl", note)
        self.assertNotIn("b.py", note)


def _py_checkout(root: pathlib.Path) -> None:
    """A git checkout at `root` with `python/pkg/tests/` and `scripts/m.py` (`X = 1`) committed."""
    git = lambda *a: subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@t", *a], cwd=root,   # noqa: E731
                                    check=True, capture_output=True)
    git("init", "-q")
    (root / "scripts").mkdir()
    (root / "scripts/m.py").write_text("X = 1\n", encoding="utf-8")
    (root / "python/pkg/tests").mkdir(parents=True)
    (root / "app").mkdir()
    for f in ("python/pkg/__init__.py", "python/pkg/tests/__init__.py", "app/x.jl"):
        (root / f).write_text("", encoding="utf-8")
    git("add", ".")
    git("commit", "-q", "-m", "base")


class PythonOnBaseTest(unittest.TestCase):
    def test_a_scripts_module_a_test_loads_by_path_is_heads_not_the_changes(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            _py_checkout(root)
            (root / "scripts/m.py").write_text("X = 2\n", encoding="utf-8")   # the change
            test = ("import pathlib, runpy, unittest\n"
                    "class T(unittest.TestCase):\n"
                    "    def test_x(self):\n"
                    "        m = runpy.run_path(str(pathlib.Path(__file__).resolve().parents[3] / 'scripts/m.py'))\n"
                    "        self.assertEqual(m['X'], 2)\n")
            path = "python/pkg/tests/test_m.py"
            self.assertTrue(tv.python_on_base(root, {path: ["pkg.tests.test_m.T.test_x"]}, lambda p: test))


class JuliaOnBaseTest(unittest.TestCase):
    def run_with(self, out_text, sources=("app/src/a.jl",)):
        def fake(cmd, **kw):
            pathlib.Path(cmd[3]).write_text(out_text, encoding="utf-8")   # julia_on_base.jl's OUT.txt
        with mock.patch.object(tv, "run_tree", fake), mock.patch.object(tv, "_head_text", lambda r, p: ""):
            return tv.julia_on_base(_REPO, list(sources), ["app/test/suite/acq.jl"])

    def test_a_failing_test_is_a_failure_and_none_is_a_pass(self):
        self.assertTrue(self.run_with("fail app/test/suite/acq.jl:22\n"))
        self.assertFalse(self.run_with(""))

    def test_old_code_that_wont_load_is_no_verdict_even_beside_failures(self):
        # its methods were deleted and never put back: a failure would say nothing about the change
        with self.assertRaisesRegex(tv.CannotJudge, "wouldn't load: app/src/a.jl: LoadError"):
            self.run_with(f"base-error {_REPO}/app/src/a.jl: LoadError: x\nfail app/test/suite/acq.jl:22\n")

    def test_the_module_root_is_never_swapped(self):
        with self.assertRaisesRegex(tv.CannotJudge, "only `app/src/Cecelia.jl` changed"):
            self.run_with("", sources=("app/src/Cecelia.jl",))
        seen = []
        with mock.patch.object(tv, "run_tree", lambda cmd, **kw: seen.append(cmd) or
                               pathlib.Path(cmd[3]).write_text("", encoding="utf-8")), \
                mock.patch.object(tv, "_head_text", lambda r, p: ""):
            tv.julia_on_base(_REPO, ["app/src/Cecelia.jl", "app/src/a.jl"], ["app/test/suite/acq.jl"])
        self.assertFalse(any("Cecelia.jl=" in a for a in seen[0]))


class OnBaseTimeoutTest(unittest.TestCase):
    """A hung on-base run is killed at its cap, with what it started, and is no verdict: the old
    runs had no timeout, so a hanging test blocked the commit forever."""

    def test_a_hanging_runner_is_not_judged_within_the_cap(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            _py_checkout(root)
            pid_file = root / "child.pid"
            sleeper = f"import os, time; open({str(pid_file)!r}, 'w').write(str(os.getpid())); time.sleep(60)"
            test = ("import subprocess, sys, time, unittest\n"
                    "class T(unittest.TestCase):\n"
                    "    def test_x(self):\n"
                    f"        subprocess.Popen([sys.executable, '-c', {sleeper!r}], stdout=subprocess.DEVNULL)\n"
                    "        time.sleep(60)\n")
            path = "python/pkg/tests/test_m.py"
            added = tv.Added({path: ["pkg.tests.test_m.T.test_x"]}, [], (path, 1))
            t0 = time.monotonic()
            got = tv.default_on_base(root, added, ["scripts/m.py"], lambda p: test, timeout=3)
            self.assertLess(time.monotonic() - t0, 3 + 15)
            self.assertEqual(got, {"unjudged": {"py": "timed out after 3 s — the on-base round's 3 s budget ran out"}})
            if os.name == "posix":   # Windows: `taskkill /T` walks the tree; the time bound is the check
                pid = int(pid_file.read_text(encoding="utf-8"))
                for _ in range(50):   # reparented to init, which reaps it a moment after the kill
                    try:
                        os.kill(pid, 0)
                    except ProcessLookupError:
                        break
                    time.sleep(0.1)
                else:
                    os.kill(pid, 9)
                    self.fail(f"the test's child {pid} outlived the cap")
            # a timeout isn't cached: the next round runs it again
            with mock.patch.object(tv, "python_on_base", lambda *a: True):
                self.assertEqual(tv.default_on_base(root, added, ["scripts/m.py"], lambda p: test, timeout=3),
                                 {"py": True})

    def test_the_cap_is_the_whole_rounds_budget_not_each_languages(self):
        # each language had the full cap, so a Python + frontend + Julia round could wait ~3× it
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            _py_checkout(root)
            path = "python/pkg/tests/test_m.py"
            added = tv.Added({path: ["pkg.tests.test_m.T.test_x"]}, ["app/test/x.jl"], (path, 1),
                             ("frontend/src/x.test.ts",))
            sources = ["scripts/m.py", "frontend/src/x.ts", "app/src/x.jl"]
            seen = {}

            def py(root, tests, staged, timeout):   # spends most of the round
                seen["py"] = timeout
                time.sleep(0.6)
                return False

            def fe(root, tests, staged, timeout):   # spends the rest
                seen["fe"] = timeout
                time.sleep(timeout + 0.05)   # Windows' sleep can wake ~15 ms early: Julia would get the sliver
                raise tv.OnBaseTimeout(timeout)

            def jl(*a):
                seen["jl"] = a
                return False
            with mock.patch.object(tv, "python_on_base", py), mock.patch.object(tv, "frontend_on_base", fe), \
                    mock.patch.object(tv, "julia_on_base", jl):
                got = tv.default_on_base(root, added, sources, lambda p: "", timeout=1)
            self.assertGreater(seen["py"], 0.9)                   # the first run has (about) all of it
            self.assertLess(seen["fe"], 0.6)                      # the next, only what is left
            self.assertNotIn("jl", seen)                          # the last, none: not run
            self.assertFalse(got["py"])
            self.assertEqual(got["unjudged"]["fe"],
                             f"timed out after {seen['fe']:.0f} s — the on-base round's 1 s budget ran out")
            self.assertEqual(got["unjudged"]["jl"], "the on-base round's 1 s budget ran out before it ran")
            # neither is cached: the next round runs both again
            with mock.patch.object(tv, "python_on_base", lambda *a: False), \
                    mock.patch.object(tv, "frontend_on_base", lambda *a: True), \
                    mock.patch.object(tv, "julia_on_base", lambda *a: True):
                self.assertEqual(tv.default_on_base(root, added, sources, lambda p: "", timeout=1),
                                 {"py": False, "fe": True, "jl": True})

    def test_the_code_before_the_change_gets_the_settings_from_before_it(self):
        # its parser refuses a key the change adds, so every added test that reads them "failed" there
        with tempfile.TemporaryDirectory() as d:
            root, dest = pathlib.Path(d) / "root", pathlib.Path(d) / "dest"
            dest.mkdir()
            for name in ("python", ".claude"):   # `app/` isn't there yet: a tree the change adds
                (root / name).mkdir(parents=True)
                (root / name / "a").write_text("before", encoding="utf-8")
            (root / "recital.json").write_text("before", encoding="utf-8")
            for args in (["init", "-q"], ["add", "-A"], ["commit", "-q", "-m", "x"]):
                subprocess.run(["git", "-c", "user.name=t", "-c", "user.email=t@example.org", *args], cwd=root, check=True,
                               env={**os.environ, "CECELIA_SKIP_RECITAL_CHECK": "1"})
            for name in ("recital.json", ".claude/a"):
                (root / name).write_text("after", encoding="utf-8")
            tv._export_head(root, tv._BASE_TREES, dest)
            for name in ("recital.json", ".claude/a"):
                self.assertEqual((dest / name).read_text(encoding="utf-8"), "before", name)

    def test_the_browser_vitest_run_gets_only_what_the_node_run_left(self):
        # each vitest run had the whole `timeout`, so a node + browser change could take 2× it
        seen = []

        def vitest(cwd, files, config=None, timeout=None):
            seen.append(timeout)
            time.sleep(0.6)
            return False
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            (root / "frontend" / "node_modules").mkdir(parents=True)

            def export(root, trees, dest):
                (dest / "frontend").mkdir(parents=True)
                (dest / "frontend" / "vitest.browser.config.ts").write_text("", encoding="utf-8")
            with mock.patch.object(tv, "_export_head", export), mock.patch.object(tv, "_vitest", vitest):
                self.assertFalse(tv.frontend_on_base(root, ["frontend/src/a.test.ts", "frontend/src/b.browser.test.ts"],
                                                     lambda p: "", timeout=2))
                self.assertEqual(seen[0], 2)
                self.assertLess(seen[1], 1.5)
                seen.clear()   # nothing left for the browser run: not run, and timed out
                with self.assertRaises(tv.OnBaseTimeout):
                    tv.frontend_on_base(root, ["frontend/src/a.test.ts", "frontend/src/b.browser.test.ts"],
                                        lambda p: "", timeout=0.5)
                self.assertEqual(len(seen), 1)

    def test_the_recital_says_it_timed_out_and_passes_its_cap_on(self):
        seen = {}

        def on_base(root, added, sources, staged, timeout):
            seen["timeout"] = timeout
            return {"unjudged": {"jl": str(tv.OnBaseTimeout(timeout))}}
        with mock.patch.object(tv, "default_on_base", on_base), \
                mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": os.devnull}):
            body = tv.run_test_value_check(_SRC + _PY_TEST, root=_REPO, mutate=lambda root: {"files": []},
                                           staged=lambda p: _PY_TEST_TEXT, result_globs=_GLOBS, branch="b",
                                           commit="c", options={"on_base_timeout": 42})
        self.assertEqual(seen["timeout"], 42)
        self.assertIn("_Julia on base: not judged — timed out after 42 s_", body)


class BrowserTestBulletTest(unittest.TestCase):
    @staticmethod
    def bullet(diff, branch="fix/x"):
        return tv.browser_test_bullet(parse_diff(diff), branch, lambda p: _VUE_TEXT, lambda p: _VUE_TEXT)

    def test_a_fix_that_changes_rendering_without_a_browser_test(self):
        b = self.bullet(_VUE, "fix/imagetable-col-header")
        self.assertIn("**frontend/src/components/SelectionTable.vue:30**", b)
        self.assertIn("[**no browser test**]", b)

    def test_not_a_fix_branch_or_a_browser_test_added_or_nothing_renders(self):
        self.assertIsNone(self.bullet(_VUE, "feat/x"))
        self.assertIsNone(self.bullet(_VUE, None))
        self.assertIsNone(self.bullet(_VUE + _BROWSER_TEST))
        self.assertIsNone(self.bullet(_SRC + _FE_TEST))

    def test_a_component_change_only_to_its_script_draws_nothing_new(self):
        # the tagged false positives: a fetch, an event's wiring, a save payload
        self.assertIsNone(self.bullet(_VUE_SCRIPT))

    def test_a_line_removed_from_the_template_is_a_rendering_change(self):
        self.assertIn("[**no browser test**]", self.bullet(_VUE_TEMPLATE_GONE))

    def test_blocks_open_and_close_only_at_column_zero(self):
        blocks = tv.sfc_blocks(_VUE_TEXT)
        self.assertEqual([blocks[i] for i in (1, 2, 3, 4, 10, 20, 21, 40)],
                         ["template"] * 3 + ["script"] * 3 + ["style"] * 2)


@unittest.skipUnless((_REPO / "frontend" / "node_modules" / ".bin" / "vitest").exists(),
                     "needs frontend/node_modules (npm ci in frontend/)")
class FrontendOnBaseTest(unittest.TestCase):
    """The real run: an export of HEAD's frontend with a staged test file on top, through vitest."""
    path = "frontend/src/utils/zzTestValueProbe.test.ts"

    def run_with(self, body: str, path: str | None = None) -> bool:
        return tv.frontend_on_base(_REPO, [path or self.path], lambda p: body)

    def test_a_test_failing_there_is_a_failure_and_a_passing_one_is_not(self):
        imp = "import { expect, it } from 'vitest'\n"
        self.assertTrue(self.run_with(imp + "it('x', () => { expect(1).toBe(2) })\n"))
        self.assertFalse(self.run_with(imp + "it('x', () => { expect(1).toBe(1) })\n"))

    def test_a_test_importing_what_the_change_adds_fails_there(self):
        self.assertTrue(self.run_with("import { x } from './doesNotExistYet'\nimport { it } from 'vitest'\n"
                                      "it('x', () => { void x })\n"))


class OnBaseCacheTest(unittest.TestCase):
    def test_a_round_over_the_same_change_reuses_the_verdict(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            added = tv.Added({}, ["app/test/suite/acq.jl"], ("app/test/suite/acq.jl", 1))
            calls = []
            text = {"app/src/a.jl": "f() = 1", "app/test/suite/acq.jl": "@test f() == 1"}

            def jl(root, sources, suites, timeout):
                calls.append(1)
                raise tv.CannotJudge("wouldn't load")
            with mock.patch.object(tv, "julia_on_base", jl):
                first = tv.default_on_base(root, added, ["app/src/a.jl"], text.get)
                again = tv.default_on_base(root, added, ["app/src/a.jl"], text.get)
                text["app/test/suite/acq.jl"] = "@test f() == 2"   # the test changed: run again
                tv.default_on_base(root, added, ["app/src/a.jl"], text.get)
            self.assertEqual(first, {"unjudged": {"jl": "wouldn't load"}})
            self.assertEqual(again, {**first, "cached": True})
            self.assertEqual(len(calls), 2)


class ScanningTestOnBaseTest(unittest.TestCase):
    """A ratchet reads `app/src` from disk, where the in-memory swap leaves the change's text."""
    def verdict(self, jl_failed):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            subprocess.run(["git", "init", "-q"], cwd=root, check=True)
            added = tv.added_tests(parse_diff(_JL_SCAN_TEST), lambda p: "")
            with mock.patch.object(tv, "julia_on_base", lambda *a: jl_failed):
                return tv.default_on_base(root, added, ["app/src/a.jl"], lambda p: "")

    def test_passing_there_is_no_verdict(self):
        self.assertIn("walks the source on disk", self.verdict(False)["unjudged"]["jl"])

    def test_failing_there_still_counts(self):
        self.assertEqual(self.verdict(True), {"jl": True})


class RunCheckTest(unittest.TestCase):
    def setUp(self):
        d = tempfile.TemporaryDirectory()
        self.addCleanup(d.cleanup)
        self.log = pathlib.Path(d.name) / "events.jsonl"
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.log)})
        env.start()
        self.addCleanup(env.stop)

    def run_check(self, diff, *, on_base=None, mutate=None):
        on_base = on_base or (lambda *a: self.fail("on_base ran"))
        mutate = mutate or (lambda root: self.fail("mutation ran"))
        return tv.run_test_value_check(diff, root=_REPO, on_base=on_base, mutate=mutate,
                                       staged=lambda p: _PY_TEST_TEXT, result_globs=_GLOBS, branch="b", commit="c")

    @staticmethod
    def in_recital(body):
        """The section as the recital prints it: its findings logged, each with its slug."""
        check = next(c for c in settings.load(_REPO).checks if c.name == "test_value")
        return recital._check_section(check, lambda: body, pr=None, commit="c", branch="b")

    def test_tests_only_or_docs_only_skips_both(self):
        self.assertIn("skipped", self.run_check(_PY_TEST))

    def test_a_frontend_test_passing_on_base_is_named(self):
        body = self.run_check(_VUE + _FE_TEST, on_base=lambda *a: {"fe": False})
        self.assertIn("(`stickyHead.test.ts`) all pass on the code before it", body)
        self.assertIn("[**passes on base**]", body)

    def test_a_frontend_result_path_starts_no_mutation_run(self):
        ts = _VUE.replace("components/SelectionTable.vue", "stores/gating.ts")
        body = tv.run_test_value_check(ts, root=_REPO, on_base=lambda *a: self.fail("on_base ran"),
                                       mutate=lambda root: self.fail("mutation ran"), staged=lambda p: "",
                                       result_globs=["frontend/src/stores/gating.ts"], branch="feat/x", commit="c")
        self.assertIn("skipped", body)

    def test_a_fix_branch_rendering_change_is_flagged_without_any_test(self):
        body = tv.run_test_value_check(_VUE, root=_REPO, on_base=lambda *a: self.fail("on_base ran"),
                                       mutate=lambda root: self.fail("mutation ran"), staged=lambda p: _VUE_TEXT,
                                       head=lambda p: _VUE_TEXT,
                                       result_globs=_GLOBS, branch="fix/x", commit="c")
        self.assertIn("[**no browser test**]", body)
        self.in_recital(body)
        rows = [e for e in read_events() if e["event"] == "test_value_finding"]
        self.assertEqual([r["payload"]["marker"] for r in rows], ["no browser test"])

    def test_added_tests_passing_on_base_is_a_tagged_finding(self):
        body = self.run_check(_SRC + _PY_TEST, on_base=lambda *a: {"py": False},
                              mutate=lambda root: {"files": []})
        body = self.in_recital(body)
        self.assertRegex(body, r"- \[tv-[0-9a-f]{8}\] \*\*python/cecelia/tests/test_czi_meta\.py:4\*\*")
        rows = [e for e in read_events() if e["event"] == "test_value_finding"]
        self.assertEqual([r["payload"]["marker"] for r in rows], ["passes on base"])
        self.assertTrue(rows[0]["payload"]["slug"].startswith("tv-"))
        run = [e for e in read_events() if e["event"] == "test_value_run"][0]["payload"]
        self.assertEqual((run["on_base"], run["findings"]), ({"py": False}, 1))

    def test_a_test_that_fails_on_base_and_killed_mutants_flag_nothing(self):
        body = self.run_check(_SRC + _PY_TEST, on_base=lambda *a: {"py": True},
                              mutate=lambda root: {"files": [{"file": "python/cecelia/utils/czi_meta.py",
                                                              "results": ["killed"], "survivor_detail": []}]})
        self.assertEqual(body, "_Test value: run — nothing flagged_")

    def test_a_language_not_judged_on_base_is_said_and_raises_no_finding(self):
        body = self.run_check(_SRC + _PY_TEST, on_base=lambda *a: {"py": False, "unjudged": {"jl": "it broke"}},
                              mutate=lambda root: {"files": []})
        self.assertIn("_Julia on base: not judged — it broke_", body)
        self.assertIn("[**passes on base**]", body)   # Python's verdict still stands
        body = self.run_check(_SRC + _PY_TEST, on_base=lambda *a: {"unjudged": {"jl": "it broke"}},
                              mutate=lambda root: {"files": []})
        self.assertNotIn("passes on base", body)

    def test_a_broken_check_is_an_error_line_not_a_lost_recital(self):
        def boom(*a):
            raise RuntimeError("julia missing")
        body = self.run_check(_SRC + _PY_TEST, on_base=boom, mutate=lambda root: {"files": []})
        self.assertIn("test value check error** — on base: RuntimeError: julia missing", body)


class MutationTimeoutTest(unittest.TestCase):
    """The mutation step is killed at its cap with everything it started. mutmut's workers and the
    test runner it starts outlive a killed parent and hold its output pipe: `subprocess.run(timeout=)`
    killed the parent only, then waited on that pipe until they ended, so the recital hung."""

    def setUp(self):
        d = tempfile.TemporaryDirectory()
        self.addCleanup(d.cleanup)
        self.tmp = pathlib.Path(d.name)
        self.pid = self.tmp / "grandchild.pid"
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.tmp / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)

    def fake(self, nested: bool) -> pathlib.Path:
        """A stand-in for `mutate_changed.py`: starts a grandchild that inherits stdout and sleeps a
        minute (writing its pid), then sleeps itself. `nested`: the grandchild starts in its own session
        through `run_tree`, as mutate_changed.py starts mutmut, so only a forwarded kill reaches it."""
        sleeper = f"import os, time; open({str(self.pid)!r}, 'w').write(str(os.getpid())); time.sleep(60)"
        start = ("from cecelia.utils.proc_tree import exit_on_sigterm, run_tree\n"
                 "exit_on_sigterm()\n"
                 f"run_tree([sys.executable, '-c', {sleeper!r}], timeout=None)\n") if nested else (
                 f"subprocess.Popen([sys.executable, '-c', {sleeper!r}])\ntime.sleep(60)\n")
        f = self.tmp / "fake_mutate.py"
        f.write_text("import subprocess, sys, time\n" + start, encoding="utf-8")
        return f

    def assert_killed_within(self, fake: pathlib.Path, cap: float, *, given: bool):
        """`given`: the cap is passed (the weekly judge); else it is the default (recital's call)."""
        t0, err = time.monotonic(), None
        try:
            with mock.patch.object(tv, "CAP_S", cap, create=True):
                tv.run_mutate_changed(self.tmp, ["--staged"], python=(sys.executable, str(fake)),
                                      **({"timeout": cap} if given else {}))
        except Exception as e:
            err = e
        self.assertLess(time.monotonic() - t0, cap + 15)
        if os.name == "posix":   # Windows: `taskkill /T` walks the tree; the time bound above is the check
            pid = int(self.pid.read_text(encoding="utf-8"))
            for _ in range(50):   # reparented to init, which reaps it a moment after the kill
                try:
                    os.kill(pid, 0)
                except ProcessLookupError:
                    break
                time.sleep(0.1)
            else:
                os.kill(pid, 9)
                self.fail(f"grandchild {pid} outlived the cap")
        self.assertEqual(type(err).__name__, "MutationTimeout")
        self.assertEqual(err.secs, cap)

    def test_recitals_call_is_capped_and_a_grandchild_holding_stdout_dies_with_it(self):
        self.assert_killed_within(self.fake(nested=False), 3.0, given=False)

    def test_a_given_cap_kills_the_grandchild_too(self):
        self.assert_killed_within(self.fake(nested=False), 3.0, given=True)

    @unittest.skipUnless(os.name == "posix", "sessions are POSIX; Windows kills the tree by parent pid")
    def test_a_grandchild_in_its_own_session_is_killed_through_its_parent(self):
        self.assert_killed_within(self.fake(nested=True), 3.0, given=True)

    def test_the_recital_says_the_step_timed_out(self):
        def slow(root):
            raise tv.MutationTimeout(722.0)
        body = tv.run_test_value_check(_SRC, root=_REPO, on_base=lambda *a: self.fail("on_base ran"), mutate=slow,
                                       staged=lambda p: "", result_globs=_GLOBS, branch="b", commit="c")
        self.assertIn("_Mutation check: timed out after 722 s_", body)
        self.assertNotIn("nothing flagged", body)


class RecitalAndHookTest(unittest.TestCase):
    def setUp(self):
        d = tempfile.TemporaryDirectory()
        self.addCleanup(d.cleanup)
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(pathlib.Path(d.name) / "e.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        self.rounds = pathlib.Path(d.name)

    def test_recital_carries_the_section_and_survives_its_crash(self):
        quiet = lambda prompt: "no fanout audit needed"   # noqa: E731
        body = run_recital(_SRC, claude_runner=quiet, rounds_dir=self.rounds,
                           check_runs={"test_value": lambda: "_Test value: run — nothing flagged_"})
        self.assertIn("_Test value: run — nothing flagged_", body)

        def crash():
            raise ValueError("bad rows")
        body = run_recital(_SRC, claude_runner=quiet, rounds_dir=self.rounds, check_runs={"test_value": crash})
        self.assertIn("ValueError: bad rows", body)
        self.assertIn("_Test value: not run — the reviewer errored_", body)

    def test_the_commit_hook_resolves_a_tv_slug(self):
        spec = importlib.util.spec_from_file_location("hook", _REPO / ".claude/hooks/check_commit_recital.py")
        hook = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(hook)
        self.assertEqual(hook._finding_event_for_slug("tv-0123abcd"), "test_value_finding_resolved")
        self.assertEqual(hook._parse_pairs("[tv-0123abcd: false_positive: refactor]"),
                         [("tv-0123abcd", "false_positive", "refactor")])


if __name__ == "__main__":
    unittest.main()
