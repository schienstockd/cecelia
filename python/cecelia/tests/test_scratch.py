"""The scratch kernel's parts (docs/todo/AGENT_SCRATCH_PLAN.md): the project view `scratch_env` presets,
the reply shaping, and the tripwire. The kernel as a process, behind run_scratch, is tested with its
supervisor in mcp/tests/test_scratch.py.
"""
import os
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

from cecelia.cecelia_client import CeceliaClient, ProjectView, scratch_env
from cecelia.scratch import kernel, tripwire
from cecelia.tests import scratch_fake_api as fake


class _ViewCase(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = self.tmp.name.replace("\\", "/")
        ctx = fake.serve(self.root)
        self.url, self.seen = ctx.__enter__()
        self.addCleanup(ctx.__exit__, None, None, None)
        self.view = ProjectView(fake.PROJECT_UID, CeceliaClient(self.url, token=""))


class ProjectViewTest(_ViewCase):

    def test_sets_images_and_the_project_folder(self):
        v = self.view
        self.assertEqual(v.name, "scratch-view")
        self.assertEqual(v.dir, Path(self.root) / fake.PROJECT_UID)
        self.assertEqual(v.sets, {fake.SET_UID: {"name": "set-A", "images": [fake.IMAGE_UID]}})
        im = v.image("img-1")
        self.assertIs(im, v.image(fake.IMAGE_UID))
        self.assertEqual((im.set_uid, im.set_name, im.included), (fake.SET_UID, "set-A", True))
        self.assertEqual([i.uid for i in v.set_images("set-A")], [fake.IMAGE_UID])
        self.assertEqual(v.set_images(fake.SET_UID), v.set_images("set-A"))
        with self.assertRaisesRegex(KeyError, "no image"):
            v.image("nope")
        with self.assertRaisesRegex(KeyError, "no set"):
            v.set_images("nope")

    def test_image_detail_is_fetched_once_with_the_task_dir_flag(self):
        im = self.view.image(fake.IMAGE_UID)
        self.assertNotIn("/api/images/meta", [p for p, _ in self.seen])   # not until asked
        self.assertEqual(im.channel_names, ["CD4", "CD8"])
        self.assertEqual(im.task_dir, Path(self.root) / fake.PROJECT_UID / "1" / fake.IMAGE_UID)
        metas = [q for p, q in self.seen if p == "/api/images/meta"]
        self.assertEqual(metas, [{"projectUid": fake.PROJECT_UID, "imageUid": fake.IMAGE_UID, "taskDir": "1"}])
        self.assertEqual((im.client.project_uid, im.client.image_uid), (fake.PROJECT_UID, fake.IMAGE_UID))

    def test_scratch_env_presets_the_documented_names(self):
        scratch = Path(self.tmp.name) / "s" / "sess"
        with mock.patch.dict(os.environ, {"CECELIA_API_URL": self.url, "CECELIA_API_TOKEN": "t"}):
            env = scratch_env(fake.PROJECT_UID, scratch)
        self.assertEqual(set(env), {"cc", "SCRATCH", "pd", "np", "LabelPropsView", "PopUtils", "save_plot", "show_layer",
                                    "preview_task"})
        self.assertTrue(scratch.is_dir())
        self.assertEqual(env["SCRATCH"], scratch)
        for name in env:   # the docstring is what the agent reads: it names every preset
            self.assertIn(f"``{name}``", scratch_env.__doc__)


class PopDfRefusalsTest(_ViewCase):
    """pop_df refuses what the membership route would answer wrongly, by name, before asking it."""

    def test_track_clusters_and_an_unknown_segmentation_are_refused(self):
        im = self.view.image(fake.IMAGE_UID)
        with self.assertRaisesRegex(ValueError, "track ids"):
            im.pop_df(["/a"], pop_type="trackclust")
        with self.assertRaisesRegex(ValueError, "'defualt' is not a segmentation of img-1 .it has: none"):
            im.pop_df(["/a"], value_name="defualt")
        self.assertNotIn("/api/gating/membership", [p for p, _ in self.seen])


class ReplyShapeTest(unittest.TestCase):
    def test_a_dataframe_shows_shape_and_head(self):
        import pandas as pd
        t = kernel.value_text(pd.DataFrame({"a": range(50), "b": 1.5}))
        self.assertTrue(t.startswith("DataFrame shape=(50, 2)"))
        self.assertIn("\n9 ", t)
        self.assertNotIn("\n10 ", t)

    def test_cap_keeps_head_and_tail_and_says_so(self):
        text = "A" * 30_000 + "Z" * 10
        out = kernel.cap(text, 20_000, "output")
        self.assertLess(len(out), 20_400)
        self.assertTrue(out.startswith("A") and out.endswith("Z" * 10))
        self.assertIn("truncated", out)
        self.assertEqual(kernel.cap("short", 20_000, "output"), "short")


class TripwireTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.proj = Path(self.tmp.name) / "proj"
        self.scratch = self.proj / "scratch" / "sess"
        self.scratch.mkdir(parents=True)
        (self.proj / "1" / "img" / "labelProps").mkdir(parents=True)
        (self.proj / "0" / "img" / "x.ome.zarr" / "0").mkdir(parents=True)
        (self.proj / "1" / "img" / "scratch").mkdir()

    def test_the_walk_lists_changes_outside_top_level_scratch_and_zarr_insides(self):
        old = self.proj / "1" / "img" / "labelProps" / "old.h5ad"
        old.write_bytes(b"x")
        store = self.proj / "0" / "img" / "x.ome.zarr"
        for p in (old, store):   # made before the call
            os.utime(p, (time.time() - 100, time.time() - 100))
        since = time.time() - 1
        (self.proj / "1" / "img" / "labelProps" / "new.h5ad").write_bytes(b"x")
        (self.scratch / "mine.csv").write_bytes(b"x")                          # scratch: not listed
        (self.proj / "1" / "img" / "scratch" / "users.txt").write_bytes(b"x")  # a user's folder: listed
        (self.proj / "0" / "img" / "x.ome.zarr" / "0" / "0.0").write_bytes(b"x")  # chunk: not listed
        staged = self.proj / "0" / "img" / "y.ome.zarr.partial" / "0"            # a staging store: pruned
        staged.mkdir(parents=True)
        os.utime(staged.parent, (time.time() - 100, time.time() - 100))
        (staged / "0.0").write_bytes(b"x")
        os.utime(staged.parent, (time.time() - 100, time.time() - 100))
        hits, n, ms = tripwire.changed_since(self.proj, since)
        rel = lambda *p: os.path.join(*p)
        self.assertEqual(hits, sorted([rel("1", "img", "labelProps", "new.h5ad"),
                                       rel("1", "img", "scratch", "users.txt")]))
        self.assertEqual(n, 2)
        self.assertGreaterEqual(ms, 0)

    def test_the_hook_records_writes_outside_scratch_only(self):
        hook = tripwire.WriteHook(self.scratch, ignored=[])
        outside = self.proj / "1" / "img" / "labelProps" / "w.txt"
        moved = self.proj / "1" / "img" / "moved.txt"
        reader = self.proj / "1" / "img" / "labelProps" / "r.txt"
        reader.write_text("r", encoding="utf-8")
        hook.start()
        try:
            with open(self.scratch / "in.txt", "w", encoding="utf-8") as f:
                f.write("in")
            with open(outside, "w", encoding="utf-8") as f:
                f.write("out")
            with open(reader, encoding="utf-8") as f:
                f.read()
            os.rename(outside, moved)
            os.remove(moved)
        finally:
            seen = hook.stop()
        norm = lambda p: os.path.normcase(os.path.abspath(p))
        self.assertEqual(seen, [norm(outside), norm(moved)])
        with open(self.proj / "after.txt", "w", encoding="utf-8") as f:   # disarmed: not recorded
            f.write("x")
        self.assertEqual(hook.seen, seen)

    def test_snapshot_diff(self):
        (self.scratch / "a").write_bytes(b"1")
        before = tripwire.snapshot(self.scratch)
        (self.scratch / "a").write_bytes(b"12")
        (self.scratch / "b").write_bytes(b"1")
        self.assertEqual(tripwire.diff_snapshots(before, tripwire.snapshot(self.scratch)), (["b"], ["a"]))


class KeepOnlyTest(_ViewCase):
    """`ProjectView.keep_only`: a kept run's `cc` sees only the run's images, so code that loops
    `cc.images` or `cc.set_images(...)` cannot read an excluded image or another set."""

    def test_the_view_is_cut_to_the_run_images(self):
        from cecelia.cecelia_client import ImageView
        v = self.view
        row = {"uid": "other1", "name": "o", "setUid": "S2", "setName": "set-B", "included": True}
        v.images["other1"] = ImageView(v, row)
        v.sets["S2"] = {"name": "set-B", "images": ["other1"]}
        v.images["excl1"] = ImageView(v, {**row, "uid": "excl1", "setUid": fake.SET_UID, "included": False})
        v.sets[fake.SET_UID]["images"].append("excl1")
        v.keep_only([fake.IMAGE_UID])
        self.assertEqual(list(v.images), [fake.IMAGE_UID])
        self.assertEqual([im.uid for im in v.set_images("set-A")], [fake.IMAGE_UID])
        with self.assertRaises(KeyError):          # a set none of the run's images are in is gone
            v.set_images("set-B")
        with self.assertRaises(KeyError):
            v.keep_only(["nope"])


class KeptRunTest(_ViewCase):
    """A kept analysis's `_run.py` (promote_scratch: the `kept_env` header + the agent's code) runs as
    `run_py` launches it — a subprocess with `--params` — with scratch's names and SCRATCH = its folder."""

    def test_the_generated_run_py_runs_scratch_code_into_its_output_folder(self):
        import json
        import subprocess
        import sys
        sys.path.insert(0, str(Path(__file__).resolve().parents[3] / "mcp"))
        self.addCleanup(sys.path.remove, sys.path[0])
        from cecelia_mcp.promote import module_files
        code = ("df = pd.DataFrame({'set': [s['name'] for s in cc.sets.values()], 'n': [len(IMAGE_UIDS)]})\n"
                "df.to_csv(SCRATCH / 'sizes.csv', index=False)\n"
                "open('rel.txt', 'w', encoding='utf-8').write(RUN + ' ' + str(PARAMS['k']))\n")
        script = Path(self.tmp.name) / "kept_run.py"
        script.write_text(module_files("kept", code)["kept_run.py"], encoding="utf-8")
        out = Path(self.tmp.name) / "analyses" / "kept" / "run1"
        out.mkdir(parents=True)
        params = Path(self.tmp.name) / "params.json"
        params.write_text(json.dumps({"projectUid": fake.PROJECT_UID, "imageUids": [fake.IMAGE_UID],
                                      "outDir": str(out), "params": {"k": 3}, "run": "run1"}), encoding="utf-8")
        env = {**os.environ, "CECELIA_API_URL": self.url, "CECELIA_API_TOKEN": "t",
               "PYTHONPATH": str(Path(__file__).resolve().parents[2])}
        r = subprocess.run([sys.executable, str(script), "--params", str(params)], env=env,
                           capture_output=True, text=True, encoding="utf-8", timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual((out / "sizes.csv").read_text(encoding="utf-8").splitlines(), ["set,n", "set-A,1"])
        self.assertEqual((out / "rel.txt").read_text(encoding="utf-8"), "run1 3")   # cwd is the folder


if __name__ == "__main__":
    unittest.main()
