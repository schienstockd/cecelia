"""promote_scratch (promote.py): the module triple it writes, its refusals, and the run it starts."""
import json
import tempfile
import unittest
from pathlib import Path

from cecelia_mcp import promote as pr
from cecelia_mcp.autonomous import AutonomousClient


class ModuleFiles(unittest.TestCase):
    def test_the_triple(self):
        files = pr.module_files("afVsOld", "x = 1\nprint(x)", "AF vs old")
        self.assertEqual(set(files), {"afVsOld.json", "afVsOld.jl", "afVsOld_run.py"})
        spec = json.loads(files["afVsOld.json"])
        self.assertEqual((spec["fun_name"], spec["category"], spec["scope"]), ("analysis.afVsOld", "analysis", "set"))
        self.assertEqual(spec["label"], "AF vs old")
        # the one param names the output in namespace "analysis": what the write check reads
        self.assertEqual([(p["key"], p["namespace"]) for p in spec["params"]], [("run", "analysis")])
        # the .jl carries no code: the same name always gives the same file
        self.assertEqual(files["afVsOld.jl"], pr.module_files("afVsOld", "y = 2")["afVsOld.jl"])
        self.assertIn('register_task!("analysis.afVsOld"', files["afVsOld.jl"])
        run_py = files["afVsOld_run.py"]
        self.assertIn("globals().update(kept_env())", run_py)
        self.assertTrue(run_py.endswith("x = 1\nprint(x)\n"))

    def test_bad_names_and_empty_code_are_refused(self):
        for bad in ("AfVsOld", "af-vs", "1x", "", "a" * 41):
            with self.assertRaises(pr.PromoteError):
                pr.module_files(bad, "x = 1")
        with self.assertRaises(pr.PromoteError):
            pr.module_files("ok", "   \n")


class WriteModule(unittest.TestCase):
    def test_new_then_rewrite_keeps_the_jl(self):
        with tempfile.TemporaryDirectory() as d:
            self.assertTrue(pr.write_module(Path(d), "kept", pr.module_files("kept", "a = 1")))
            jl = Path(d, "analysis", "kept.jl")
            before = jl.stat().st_mtime_ns
            self.assertFalse(pr.write_module(Path(d), "kept", pr.module_files("kept", "a = 2")))
            self.assertEqual(jl.stat().st_mtime_ns, before)
            self.assertTrue(Path(d, "analysis", "kept_run.py").read_text(encoding="utf-8").endswith("a = 2\n"))

    def test_a_name_another_module_holds_is_refused(self):
        with tempfile.TemporaryDirectory() as d:
            Path(d, "analysis").mkdir()
            Path(d, "analysis", "kept.jl").write_text("# someone else's module\n", encoding="utf-8")
            with self.assertRaises(pr.PromoteError):
                pr.write_module(Path(d), "kept", pr.module_files("kept", "a = 1"))
            self.assertFalse(Path(d, "analysis", "kept_run.py").exists())


class ModuleOwner(unittest.TestCase):
    def test_another_projects_kept_analysis_is_never_rewritten(self):
        with tempfile.TemporaryDirectory() as d:
            self.assertTrue(pr.write_module(Path(d), "kept", pr.module_files("kept", "a = 1", "", "PA"), "PA"))
            run_py = Path(d, "analysis", "kept_run.py")
            self.assertEqual(pr.module_owner(run_py.read_text(encoding="utf-8")), "PA")
            with self.assertRaisesRegex(pr.PromoteError, "project PA's kept analysis"):
                pr.write_module(Path(d), "kept", pr.module_files("kept", "b = 2", "", "PB"), "PB")
            self.assertTrue(run_py.read_text(encoding="utf-8").endswith("a = 1\n"))   # PA's code stays
            self.assertFalse(pr.write_module(Path(d), "kept", pr.module_files("kept", "a = 3", "", "PA"), "PA"))


class FakeClient:
    """The AutonomousClient surface promote_analysis uses, with route replies shaped as the backend's."""

    def __init__(self, modules_dir, project_dir, reload_failed=()):
        self.modules_dir, self.project_dir_, self.reload_failed = modules_dir, project_dir, reload_failed
        self.calls = []

    def _request(self, method, path, params=None, body=None):
        self.calls.append((method, path))
        if path == "/api/images":
            return {"sets": [{"uid": "S1", "name": "tissues"}, {"uid": "S2", "name": "other"}],
                    "images": [{"uid": "i1", "setUid": "S1"}, {"uid": "i2", "setUid": "S1", "included": False},
                               {"uid": "i3", "setUid": "S1"}, {"uid": "i4", "setUid": "S2"}]}
        if path == "/api/tasks/custom-modules":
            return {"dir": str(self.modules_dir)}
        if path == "/api/tasks/custom-modules/reload":
            jl = str(Path(self.modules_dir, "analysis", "kept.jl"))
            return {"failed": [{"path": jl, "error": e} for e in self.reload_failed]}
        raise AssertionError(path)

    reload_modules = AutonomousClient.reload_modules

    def forget_definitions(self):
        self.calls.append(("forget",))

    def run_task(self, project_uid, fun, params, image_uids, set_uid):
        self.ran = (fun, params, image_uids, set_uid)
        out = Path(self.project_dir_, "analyses", "kept", params["run"])
        if self.state != "failed":   # run_kept_analysis removes a failed run's folder
            out.mkdir(parents=True)
            (out / "table.csv").write_text("a\n1\n", encoding="utf-8")
        return {"funName": fun, "tasks": [{"taskId": "T1", "status": "submitted"}]}

    state = "done"

    def wait_tasks(self, ids, timeout_s):
        return {"finished": self.state != "running", "states": {i: self.state for i in ids}}

    def project_dir(self, project_uid):
        return str(self.project_dir_)


class PromoteAnalysis(unittest.TestCase):
    def test_writes_loads_runs_on_the_sets_included_images_and_lists_the_files(self):
        with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
            c = FakeClient(Path(m), Path(p))
            out = pr.promote_analysis(c, "P", "kept", "a = 1", "tissues", "run1", "", 60)
            self.assertEqual(c.ran, ("analysis.kept", {"run": "run1"}, ["i1", "i3"], "S1"))
            self.assertIn(("POST", "/api/tasks/custom-modules/reload"), c.calls)
            self.assertIn(("forget",), c.calls)   # the new spec is read before run_task checks it
            self.assertEqual(out["states"], {"T1": "done"})
            self.assertEqual(out["files"], ["table.csv"])
            self.assertEqual(Path(out["outDir"]), Path(p, "analyses", "kept", "run1"))
            # a second promotion under the same name rewrites the code and loads nothing new
            c.calls.clear()
            pr.promote_analysis(c, "P", "kept", "a = 3", "S1", "run2", "", 60)
            self.assertNotIn(("POST", "/api/tasks/custom-modules/reload"), c.calls)
            self.assertIn(("forget",), c.calls)
            self.assertTrue(Path(m, "analysis", "kept_run.py").read_text(encoding="utf-8").endswith("a = 3\n"))

    def test_files_are_listed_only_for_a_finished_run(self):
        for state, note in (("running", "not finished"), ("failed", "folder was removed")):
            with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
                c = FakeClient(Path(m), Path(p))
                c.state = state
                out = pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "run1", "", 60)
                self.assertNotIn("files", out)
                self.assertIn(note, out["note"])

    def test_an_interrupted_run_says_its_folder_is_partial(self):
        with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
            c = FakeClient(Path(m), Path(p))
            c.state = "interrupted"   # FakeClient.run_task leaves the folder, with no _run.json
            out = pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "run1", "", 60)
            self.assertIn("partial tables", out["note"])
            with self.assertRaisesRegex(pr.PromoteError, "never finished"):
                pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "run1", "", 60)

    def test_a_taken_run_is_refused_with_a_free_name_before_anything_is_written(self):
        with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
            c = FakeClient(Path(m), Path(p))
            Path(p, "analyses", "kept", "run1").mkdir(parents=True)
            Path(p, "analyses", "kept", "run1_2").mkdir()
            with self.assertRaisesRegex(pr.PromoteError, "run='run1_3'"):
                pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "run1", "", 60)
            self.assertFalse(hasattr(c, "ran"))
            self.assertFalse(Path(m, "analysis").exists())

    def test_a_module_that_fails_to_load_is_taken_back(self):
        with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
            c = FakeClient(Path(m), Path(p), reload_failed=["UndefVarError: x"])
            with self.assertRaisesRegex(pr.PromoteError, "did not load: UndefVarError"):
                pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "run1", "", 60)
            self.assertEqual(list(Path(m, "analysis").iterdir()), [])

    def test_unknown_set_and_bad_run_are_refused_before_anything_is_written(self):
        with tempfile.TemporaryDirectory() as m, tempfile.TemporaryDirectory() as p:
            c = FakeClient(Path(m), Path(p))
            with self.assertRaisesRegex(pr.PromoteError, "no set"):
                pr.promote_analysis(c, "P", "kept", "a = 1", "nope", "run1", "", 60)
            with self.assertRaisesRegex(pr.PromoteError, "run"):
                pr.promote_analysis(c, "P", "kept", "a = 1", "S1", "../x", "", 60)
            self.assertFalse(Path(m, "analysis").exists())


if __name__ == "__main__":
    unittest.main()
