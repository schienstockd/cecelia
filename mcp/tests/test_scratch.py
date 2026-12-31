"""run_scratch: the kernel this MCP server owns (cecelia_mcp/scratch.py + cecelia.scratch.kernel).

A real kernel process against a fake API that answers with real route replies
(python/cecelia/tests/scratch_fake_api.py) — never the user's running Cecelia.
"""
import asyncio
import importlib
import json
import os
import tempfile
import threading
import time
import unittest
from pathlib import Path
from unittest import mock

from cecelia.tests import scratch_fake_api as fake
from cecelia_mcp import autonomous as au
from cecelia_mcp.scratch import (CALLS_LOG, KEEP_DAYS, SWEPT_LOG, ScratchError, ScratchSupervisor,
                                 sweep_old_sessions)


class _KernelCase(unittest.TestCase):
    """One kernel for the class (it takes a few seconds to import pandas and anndata)."""

    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        cls.root = cls.tmp.name.replace("\\", "/")
        cls.proj = Path(cls.root) / fake.PROJECT_UID
        (cls.proj / "1" / fake.IMAGE_UID).mkdir(parents=True)
        old = cls.proj / "scratch" / "20200101-0000-old1"   # an earlier session, unwritten for years
        old.mkdir(parents=True)
        (old / "t.csv").write_text("a\n", encoding="utf-8")
        long_ago = time.time() - (KEEP_DAYS + 5) * 86400
        for p in (old / "t.csv", old):
            os.utime(p, (long_ago, long_ago))
        cls.ctx = fake.serve(cls.root)
        url, _ = cls.ctx.__enter__()
        cls.env = mock.patch.dict(os.environ, {"CECELIA_API_URL": url, "CECELIA_API_TOKEN": "t"})
        cls.env.start()
        cls.sup = ScratchSupervisor(lambda uid: cls.proj, session="sess01")

    @classmethod
    def tearDownClass(cls):
        cls.sup.stop()
        cls.env.stop()
        cls.ctx.__exit__(None, None, None)
        cls.tmp.cleanup()

    def run_code(self, code, **kw):
        return self.sup.run(fake.PROJECT_UID, code, **kw)


class KernelTest(_KernelCase):
    def test_a_kernel_start_sweeps_old_sessions_and_a_reply_dates_its_files(self):
        r = self.run_code("(SCRATCH / 'n.csv').write_text('1')")
        self.assertFalse((self.proj / "scratch" / "20200101-0000-old1").exists())
        swept = (self.proj / "scratch" / SWEPT_LOG).read_text(encoding="utf-8")
        self.assertIn('"session": "20200101-0000-old1"', swept)
        self.assertIn('"by": "sess01"', swept)
        self.assertRegex(r["scratch_kept_until"], r"^\d{4}-\d{2}-\d{2}: scratch is deleted 30 days")

    def test_a_kernel_with_the_project_preset(self):
        r = self.run_code("x = 41\ncc.image('img-1').channel_names")
        self.assertTrue(r["ok"], r)
        self.assertEqual(r["value"], "['CD4', 'CD8']")
        self.assertEqual(Path(r["scratch"]), self.proj / "scratch" / "sess01")
        r = self.run_code("x + 1")                                    # state persists
        self.assertEqual(r["value"], "42")
        self.assertIn("promote_scratch", r["kept"])                  # a returned number is not kept
        self.assertNotIn("kept", self.run_code("y = 1"))               # nothing returned, nothing to keep
        self.assertIn("kept", self.run_code("_ = (SCRATCH / 'm.csv').write_text('2')"))  # a saved table
        r = self.run_code("import pathlib\npathlib.Path.cwd().resolve() == SCRATCH.resolve()")
        self.assertEqual(r["value"], "True")                          # cwd is the scratch folder

    def test_output_value_and_dataframe(self):
        r = self.run_code("print('hi'); import os; os.write(1, b'from C\\n')\n"
                          "pd.DataFrame({'a': range(30)})")
        self.assertIn("hi", r["output"])
        self.assertIn("from C", r["output"])                          # fd 1 is captured, not the protocol
        self.assertTrue(r["value"].startswith("DataFrame shape=(30, 1)"))
        self.assertNotIn("value", self.run_code("y = 3"))             # no trailing expression, no value

    def test_an_exception_comes_back_as_its_traceback(self):
        r = self.run_code("def f():\n    return 1 / 0\nf()")
        self.assertFalse(r["ok"])
        self.assertIn("ZeroDivisionError", r["error"])
        self.assertIn("return 1 / 0", r["error"])                     # the line, from the call's own code
        self.assertNotIn("kernel.py", r["error"])
        self.assertIn("SyntaxError", self.run_code("def (")["error"])
        self.assertTrue(self.run_code("1")["ok"])                     # the kernel lives on
        r = self.run_code("raise SystemExit(3)")
        self.assertFalse(r["ok"])
        self.assertTrue(self.run_code("2")["ok"])

    def test_output_is_capped_with_a_note(self):
        r = self.run_code("print('x' * 50_000)")
        self.assertLess(len(r["output"]), 21_000)
        self.assertIn("truncated", r["output"])

    def test_reset_clears_the_namespace_but_keeps_the_presets(self):
        self.run_code("gone = 1")
        r = self.run_code("'gone' in dir(), 'cc' in dir()", reset=True)
        self.assertEqual(r["value"], "(False, True)")
        self.assertIn("namespace reset", r["notes"])

    def test_files_in_scratch_are_listed(self):
        r = self.run_code("(SCRATCH / 'tab.csv').write_text('a\\n1\\n', encoding='utf-8')")
        self.assertEqual(r["scratch_files_created"], [str(self.proj / "scratch" / "sess01" / "tab.csv")])
        self.assertIn("add_to_canvas", r["show_it"])          # a table the Workbench can show
        r = self.run_code("(SCRATCH / 'tab.csv').write_text('a\\n2\\n3\\n', encoding='utf-8')")
        self.assertIn("scratch_files_modified", r)
        r = self.run_code("(SCRATCH / 'notes.json').write_text('{}', encoding='utf-8')")
        self.assertNotIn("show_it", r)                           # nothing it could show

    def test_labels_nobody_drew_name_show_layer(self):
        r = self.run_code("from scipy import ndimage\nim = np.zeros((40, 40)); im[5:12, 5:12] = im[20:30, 20:30] = 1\n"
                          "lab, n = ndimage.label(im)\nn")
        self.assertEqual(r["value"], "2")
        self.assertIn("show_layer", r["labels_not_shown"])
        self.assertNotIn("labels_not_shown", self.run_code("n + 1"))      # only the call that made them

    def test_a_write_outside_scratch_is_reported_by_the_hook_and_the_walk(self):
        target = self.proj / "1" / fake.IMAGE_UID / "oops.txt"
        r = self.run_code(f"open({str(target)!r}, 'w', encoding='utf-8').write('x')")
        self.assertTrue(r["ok"], r)
        norm = os.path.normcase(os.path.abspath(target))
        self.assertEqual(r["wrote_outside_scratch"], [norm])
        changed = r["changed_during_this_call_by_anyone"]
        self.assertEqual(changed["paths"], [os.path.join("1", fake.IMAGE_UID, "oops.txt")])
        self.assertIn("walk_ms", r)
        r = self.run_code("1")                                        # the next call starts clean
        self.assertNotIn("wrote_outside_scratch", r)

    def test_each_call_is_logged(self):
        self.run_code("1 + 1")
        rows = [json.loads(line) for line in
                (self.proj / "scratch" / "sess01" / CALLS_LOG).read_text(encoding="utf-8").splitlines()]
        last = rows[-1]
        self.assertEqual(last["session"], "sess01")
        self.assertTrue(last["ok"])
        for k in ("wall_ms", "kernel_ms", "output_chars", "value_chars", "walk_ms", "code_chars"):
            self.assertIn(k, last)
        self.assertEqual(last["code"], "1 + 1")

    def test_a_second_call_while_one_runs_is_refused(self):
        t = threading.Thread(target=self.run_code, args=("import time; time.sleep(3)",))
        t.start()
        time.sleep(0.5)
        try:
            with self.assertRaisesRegex(ScratchError, "busy: .* running since"):
                self.run_code("1")
        finally:
            t.join()
        self.assertTrue(self.run_code("1")["ok"])


@unittest.skipUnless(os.name == "posix", "SIGINT interrupt is POSIX; Windows kills (TimeoutKillTest)")
class TimeoutInterruptTest(_KernelCase):
    def test_a_timeout_interrupts_and_keeps_the_kernel(self):
        self.run_code("kept = 'yes'")
        t0 = time.time()
        r = self.run_code("import time\nwhile True: time.sleep(0.1)", timeout_s=2)
        self.assertLess(time.time() - t0, 10)
        self.assertFalse(r["ok"])
        self.assertIn("KeyboardInterrupt", r["error"])
        self.assertIn("may be partial", r["timeout"])
        self.assertEqual(self.run_code("kept")["value"], "'yes'")


class TimeoutKillTest(_KernelCase):
    def test_code_that_ignores_the_interrupt_is_killed_and_the_next_call_is_fresh(self):
        self.run_code("kept = 1")
        half = self.proj / "1" / fake.IMAGE_UID / "half.txt"
        code = (f"open({str(half)!r}, 'w', encoding='utf-8').write('x')\n"
                "import time\nwhile True:\n    try:\n        time.sleep(0.1)\n"
                "    except KeyboardInterrupt:\n        pass")
        r = self.run_code(code, timeout_s=1)
        self.assertFalse(r["ok"])
        self.assertIn("state is gone", r["error"])
        # the supervisor walks, so a killed call still says what changed in the project
        self.assertEqual(r["changed_during_this_call_by_anyone"]["paths"],
                         [os.path.join("1", fake.IMAGE_UID, "half.txt")])
        r = self.run_code("'kept' in dir()")
        self.assertEqual(r["value"], "False")
        self.assertTrue(any("kernel started" in n for n in r["notes"]))


class SweepTest(unittest.TestCase):
    """`sweep_old_sessions`: a session folder goes once NOTHING in it was written for KEEP_DAYS."""

    def test_only_folders_unwritten_for_keep_days_go(self):
        now = time.time()
        day = 86400
        with tempfile.TemporaryDirectory() as d:
            root = Path(d)

            def session(name, file_age_days, dir_age_days=None):
                f = root / name / "sub" / "x.csv"
                f.parent.mkdir(parents=True)
                f.write_text("1", encoding="utf-8")
                for p, age in ((f, file_age_days), (f.parent, dir_age_days or file_age_days),
                               (root / name, dir_age_days or file_age_days)):
                    os.utime(p, (now - age * day, now - age * day))

            session("stale", KEEP_DAYS + 1)
            session("fresh", KEEP_DAYS - 1)
            session("old-dir-new-file", 1, dir_age_days=KEEP_DAYS + 10)   # a recent write deep inside
            session("mine", KEEP_DAYS + 1)                                # this session: never swept
            self.assertEqual(sweep_old_sessions(root, keep="mine", now=now), ["stale"])
            self.assertEqual(sorted(p.name for p in root.iterdir() if p.is_dir()),
                             ["fresh", "mine", "old-dir-new-file"])
            rows = [json.loads(line) for line in (root / SWEPT_LOG).read_text(encoding="utf-8").splitlines()]
            self.assertEqual([r["session"] for r in rows], ["stale"])
            self.assertEqual(sweep_old_sessions(root / "absent", keep="mine"), [])   # no scratch yet


class Registration(unittest.TestCase):
    """run_scratch exists where a user approves each call — GUI mode and no-GUI chat — never in the eval runner."""

    def _names(self, env):
        from cecelia_mcp import autonomous_server
        with mock.patch.dict(os.environ, env):
            mod = importlib.reload(autonomous_server)
            names = {t.name for t in asyncio.run(mod.mcp.list_tools())}
            text = mod.INSTRUCTIONS
        importlib.reload(autonomous_server)
        return names, text

    def test_modes(self):
        off = {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": ""}
        names, text = self._names(off)
        self.assertNotIn("run_scratch", names)
        self.assertNotIn("run_scratch", text)
        for on in ({"CECELIA_MCP_GUI": "1", "CECELIA_MCP_NO_GUI": ""},
                   {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": "1"}):
            names, text = self._names(on)
            self.assertIn("run_scratch", names)
            self.assertIn("run_scratch", text)

    def test_the_project_folder_route_opens_only_with_scratch(self):
        c = au.AutonomousClient("http://127.0.0.1:1")
        with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": ""}):
            with self.assertRaises(au.DisallowedRoute):
                c._request("GET", "/api/projects")

    def test_the_project_is_the_open_one_in_gui_mode_and_the_lock_without(self):
        c = au.AutonomousClient("http://x")
        projects = {"projects": [{"uid": "open01", "lastOpenedAt": "2026-12-06T10:00:00",
                                  "path": "/p/open01"}], "projectsDir": "/p"}
        with mock.patch.object(c, "_request", return_value=projects):
            with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "1", "CECELIA_MCP_NO_GUI": "",
                                              au.PROJECT_ENV: ""}):
                self.assertEqual(c.scratch_project(), "open01")
                self.assertEqual(c.project_dir("open01"), "/p/open01")
            with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": "1",
                                              au.PROJECT_ENV: "open01"}):
                self.assertEqual(c.scratch_project(), "open01")
            with mock.patch.dict(os.environ, {"CECELIA_MCP_GUI": "", "CECELIA_MCP_NO_GUI": "1",
                                              au.PROJECT_ENV: ""}):
                with self.assertRaisesRegex(au.LockViolation, "no project"):
                    c.scratch_project()



class ShowableExtTest(unittest.TestCase):
    def test_the_show_hint_offers_what_the_server_serves(self):
        # `show_it` names add_to_canvas only for a file the Scratch unit can show: the same list as
        # the Julia fence (`SCRATCH_SHOWN_EXT`, app/src/tasks/kept_analysis.jl)
        import re
        from cecelia_mcp import scratch
        src = (Path(__file__).resolve().parents[2] / "app" / "src" / "tasks" / "kept_analysis.jl").read_text(encoding="utf-8")
        m = re.search(r"const SCRATCH_SHOWN_EXT = \(([^)]*)\)", src)
        self.assertIsNotNone(m)
        self.assertEqual(set(re.findall(r'"([^"]+)"', m.group(1))), set(scratch.SHOWABLE_EXT))

if __name__ == "__main__":
    unittest.main()
