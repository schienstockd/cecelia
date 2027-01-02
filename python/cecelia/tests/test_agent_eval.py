"""Tests for `scripts/agent_eval/` — synthetic fixture generator + scorer (AGENT_OVERNIGHT_PLAN P1).

Checkpoint from the plan: the scorer gives 1.0 on ground-truth-as-prediction and drops on a perturbed
copy (dropped detections, broken links, scrambled states).
"""
from __future__ import annotations

import contextlib
import datetime as dt
import importlib.util
import io
import base64
import json
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

import numpy as np
import pandas as pd

from cecelia.effectiveness import claude_cli

_REPO = pathlib.Path(__file__).resolve().parents[3]


def _load(name):
    key = f"agent_eval_{name}"
    if key in sys.modules:                 # the instance the scripts' own sibling loads share
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, _REPO / "scripts" / "agent_eval" / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod                 # dataclasses resolve their module through sys.modules
    spec.loader.exec_module(mod)
    return mod


fixture = _load("fixture")
score = _load("score")
runner = _load("run_overnight")
sys.path.insert(0, str(_REPO / "scripts" / "agent_eval"))   # run_record imports its siblings by name
app_project = _load("app_project")
run_record = _load("run_record")
run_findings = _load("run_findings")
stage_boards = _load("stage_boards")

SPEC = fixture.FixtureSpec(size=96, n_frames=24, n_cells=6, min_dwell=6)


def _gt():
    return pd.DataFrame(fixture.simulate(SPEC, seed=3))


def _as_pred(gt: pd.DataFrame) -> pd.DataFrame:
    """Ground truth dressed as a run's output: label per object, track_id = cell, numeric states."""
    p = gt.copy()
    p["label"] = np.arange(1, len(p) + 1)
    p["track_id"] = p["cell"].astype(float) + 100
    p["hmm"] = p["state"].map({fixture.MIGRATING: 2.0, fixture.ARRESTED: 1.0})
    return p.drop(columns=["cell", "state"])


class TestFixture(unittest.TestCase):
    def test_deterministic(self):
        self.assertEqual(fixture.simulate(SPEC, 3), fixture.simulate(SPEC, 3))
        self.assertNotEqual(fixture.simulate(SPEC, 3), fixture.simulate(SPEC, 4))

    def test_trajectories_are_plausible(self):
        gt = _gt()
        self.assertEqual(len(gt), SPEC.n_cells * SPEC.n_frames)
        self.assertEqual(set(gt["state"]), {fixture.MIGRATING, fixture.ARRESTED})
        for _, g in gt.groupby("t"):                          # cells never overlap
            xy = g[["y", "x"]].to_numpy()
            d = np.hypot(*(xy[:, None] - xy[None]).transpose(2, 0, 1))
            np.fill_diagonal(d, np.inf)
            self.assertGreaterEqual(d.min(), 2 * SPEC.radius_px)
        for _, g in gt.groupby("cell"):                       # each regime lasts ≥ min_dwell frames
            s = g.sort_values("t")["state"].to_numpy()
            runs = np.diff(np.flatnonzero(np.r_[True, s[1:] != s[:-1], True]))
            self.assertGreaterEqual(runs.min(), SPEC.min_dwell)

    def test_migrating_moves_further_than_arrested(self):
        gt = _gt().sort_values(["cell", "t"])
        step = np.hypot(gt.groupby("cell")["y"].diff(), gt.groupby("cell")["x"].diff())
        by = step.groupby(gt["state"]).mean()
        self.assertGreater(by[fixture.MIGRATING], 4 * by[fixture.ARRESTED])

    def test_render_and_write(self):
        rows = fixture.simulate(SPEC, 3)
        image, labels = fixture.render(SPEC, rows, 3)
        self.assertEqual(image.shape, (SPEC.n_frames, SPEC.size, SPEC.size))
        self.assertEqual(image.dtype, np.uint16)
        self.assertEqual(len(np.unique(labels[0])) - 1, SPEC.n_cells)
        with tempfile.TemporaryDirectory() as d:
            m = fixture.write_fixture(d, n_images=1, seed=1, spec=SPEC)
            img = m["images"][0]
            for k in ("tif", "gt", "labels"):
                self.assertTrue(pathlib.Path(img[k]).is_file(), k)
            with open(pathlib.Path(d) / "fixture.json", encoding="utf-8") as f:
                self.assertEqual(json.load(f)["images"][0]["name"], "synth1")


class TestScore(unittest.TestCase):
    def test_ground_truth_scores_one(self):
        gt = _gt()
        s = score.score_image(gt, _as_pred(gt), SPEC.radius_px, state_col="hmm")
        self.assertEqual(s["segmentation"]["f1"], 1.0)
        self.assertEqual(s["tracking"]["link_recall"], 1.0)
        self.assertEqual(s["tracking"]["link_precision"], 1.0)
        self.assertEqual(s["tracking"]["n_tracks"], SPEC.n_cells)
        self.assertEqual(s["behaviour"]["accuracy"], 1.0)

    def test_dropped_detections_lower_recall_only(self):
        gt = _gt()
        pred = _as_pred(gt).sample(frac=0.75, random_state=0)
        s = score.score_image(gt, pred, SPEC.radius_px)["segmentation"]
        self.assertAlmostEqual(s["recall"], 0.75, places=2)
        self.assertEqual(s["precision"], 1.0)

    def test_broken_and_swapped_tracks(self):
        gt = _gt()
        pred = _as_pred(gt)
        half = pred["t"] >= SPEC.n_frames // 2
        broken = pred.copy()
        broken.loc[half, "track_id"] += 1000                  # every track split in two
        s = score.score_image(gt, broken, SPEC.radius_px)["tracking"]
        self.assertLess(s["link_recall"], 1.0)
        self.assertEqual(s["link_precision"], 1.0)            # no link joins two cells
        swapped = pred.copy()                                  # tracks 100 and 101 swap identity midway
        a, b = swapped["track_id"] == 100, swapped["track_id"] == 101
        swapped.loc[half & a, "track_id"], swapped.loc[half & b, "track_id"] = 101.0, 100.0
        s = score.score_image(gt, swapped, SPEC.radius_px)["tracking"]
        self.assertLess(s["link_precision"], 1.0)

    def test_states_mapping_and_noise(self):
        gt = _gt()
        pred = _as_pred(gt)
        pred["hmm"] = 3.0 - pred["hmm"]                       # relabelled states still score 1.0
        self.assertEqual(score.score_image(gt, pred, SPEC.radius_px, "hmm")["behaviour"]["accuracy"], 1.0)
        rng = np.random.default_rng(0)
        pred["hmm"] = rng.choice([1.0, 2.0], len(pred))
        self.assertLess(score.score_image(gt, pred, SPEC.radius_px, "hmm")["behaviour"]["accuracy"], 0.7)

    def test_z_distance_counts_when_scaled(self):
        gt = _gt().assign(z=5.0)
        pred = _as_pred(gt).assign(z=6.0)                    # one z step off
        self.assertEqual(score.score_image(gt, pred, SPEC.radius_px)["segmentation"]["f1"], 1.0)
        far = score.score_image(gt, pred, SPEC.radius_px, z_scale=2 * SPEC.radius_px)["segmentation"]
        self.assertEqual(far["tp"], 0)                       # a z step worth 2 radii: too far

    def test_reference_without_states_scores_tracking_only(self):
        full = _gt()
        s = score.score_image(full.drop(columns=["state"]), _as_pred(full), SPEC.radius_px, state_col="hmm")
        self.assertIsNone(s["behaviour"])
        self.assertEqual(s["tracking"]["link_recall"], 1.0)

    def test_far_predictions_do_not_match(self):
        gt = _gt()
        pred = _as_pred(gt)
        pred["x"] += 3 * SPEC.radius_px
        self.assertEqual(score.score_image(gt, pred, SPEC.radius_px)["segmentation"]["tp"], 0)


class TestRunner(unittest.TestCase):
    def test_result_line(self):
        msg = 'All done.\n\nRESULT {"valueName": "agent1", "stateColumn": "live.cell.hmm.state.agent1"}\n'
        self.assertEqual(runner.trace_view.parse_result_line(msg)["valueName"], "agent1")
        self.assertEqual(runner.trace_view.parse_result_line("`RESULT {\"valueName\": \"x\"}`")["valueName"], "x")
        self.assertIsNone(runner.trace_view.parse_result_line("no answer"))
        self.assertIsNone(runner.trace_view.parse_result_line("RESULT {not json"))

    def test_tool_errors_counted_from_stream(self):
        ev = lambda err: json.dumps({"type": "user", "message": {"content": [   # noqa: E731
            {"type": "tool_result", "is_error": err, "content": "x"}]}})
        stream = "\n".join([ev(True), ev(False), "not json", ev(True)])
        self.assertEqual(runner.tool_errors(stream), 2)

    def test_command_is_contained(self):
        root = pathlib.Path("/tmp/agent-night")
        cmd = runner.build_command("claude", root, 7.5, None)
        self.assertIn("--strict-mcp-config", cmd)            # no observer → no real projects
        self.assertEqual(cmd[cmd.index("--max-budget-usd") + 1], "7.5")
        settings = json.loads(cmd[cmd.index("--settings") + 1])
        self.assertIn(str(root), settings["sandbox"]["filesystem"]["allowWrite"])
        self.assertIn("Write(~/**)", settings["permissions"]["deny"])

    @unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
    def test_the_comparisons_off_limits_set_is_fenced_per_run(self):
        """Decision 4 of docs/todo/SYNTHETIC_SCENARIOS_PLAN.md: the vault, another arm's dev dir and
        another arm's run root, all in /tmp here, are denied to Bash and to `Read`; the shared constant
        the judge's verify agents use never gets them."""
        from cecelia.effectiveness import agent_sandbox, state
        from cecelia.tests.test_agent_sandbox import bash_read_denied, read_tool_denied
        with tempfile.TemporaryDirectory() as d:
            d = pathlib.Path(d)
            root, other_dev, other_root = d / "run-a", d / "dev-b", d / "run-b"
            settings = runner.sandbox_settings(root, off_limits=[other_dev, other_root])
            for path in (state.scenario_vault_dir() / "s1" / "key.json",
                         other_dev / "projects" / "P" / "ccid.json", other_root / "record.md"):
                self.assertTrue(bash_read_denied(settings, path), path)
                self.assertTrue(read_tool_denied(settings, path), path)
            self.assertFalse(read_tool_denied(settings, root / "trace" / "prompt.md"))   # its own root
            shared = agent_sandbox.SANDBOX_SETTINGS
            self.assertFalse(bash_read_denied(shared, other_dev / "x") or read_tool_denied(shared, other_dev / "x"))
            cmd = runner.build_command("claude", root, 1.0, None, off_limits=[other_dev])
            self.assertTrue(read_tool_denied(json.loads(cmd[cmd.index("--settings") + 1]), other_dev / "x"))
            with self.assertRaises(ValueError):   # a set that holds the run's own root would fence it out
                runner.sandbox_settings(root, off_limits=[d])

    def test_new_value_names_and_headline(self):
        with tempfile.TemporaryDirectory() as d:
            ccid = pathlib.Path(d) / "1" / "img" / "ccid.json"
            ccid.parent.mkdir(parents=True)
            ccid.write_text(json.dumps({"label_props": {"default": "d.h5ad", "agent": "a.h5ad",
                                                        "_active": "agent"}}), encoding="utf-8")
            run = {"projectDir": d, "images": [{"uid": "img"}],
                   "snapshot": {"valueNames": {"img": ["default"]}}}
            self.assertEqual(runner.new_value_names(run), {"img": ["agent"]})
        seg = lambda f1: {"segmentation": {"f1": f1, "recall": f1}, "tracking": None}   # noqa: E731
        h = runner.headline({"a": {"declared": "x", "byValueName": {"x": seg(0.5), "y": seg(0.9)}},
                             "b": {"declared": None, "byValueName": {"y": seg(0.7), "z": seg(0.1)}}})
        self.assertEqual(h["images_scored"], 2)
        self.assertAlmostEqual(h["seg_f1"], 0.6)             # declared x on a, best-F1 y on b
        self.assertIsNone(h["link_recall"])


class TestRunnerRateLimit(unittest.TestCase):
    """A run the usage limit stopped is recorded as such — not scored, exit 75 — never as an agent
    that did nothing. The fixture, the checkout and the scorer are stubbed: nothing spawns."""

    def _run(self, stdout: str, defer_scoring: bool = False):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d) / "run"
            fixture_dir = pathlib.Path(d) / "fixture"
            fixture_dir.mkdir()
            (fixture_dir / "fixture.json").write_text(json.dumps({"kind": "synthetic"}), encoding="utf-8")

            def fake_setup(argv):
                root.mkdir()
                (root / "run.json").write_text(json.dumps({
                    "projectUid": "P", "projectDir": d, "devDir": d, "fixtureDir": str(fixture_dir),
                    "images": [{"uid": "img", "name": "one"}], "snapshot": {}}), encoding="utf-8")

            def fake_runner(cmd, prompt, cwd, env, timeout):
                return runner.subprocess.CompletedProcess(cmd, 1, stdout, "")
            scored = mock.Mock(return_value={"one": {"declared": None, "byValueName": {}}})
            a = runner.argparse.Namespace(root=str(root), images=1, seed=0, prior="none", fixture=None,
                                          brief="vague", claude_path=sys.executable, budget_usd=1.0, model=None,
                                          timeout_min=1, dry_run=False, scripted_ceiling=False,
                                          defer_scoring=defer_scoring, off_limits=[])
            with mock.patch.object(runner.setup, "main", fake_setup), \
                    mock.patch.object(runner, "make_checkout", return_value=pathlib.Path(d)), \
                    mock.patch.object(runner, "remove_checkout"), \
                    mock.patch.object(runner, "value_names", return_value={}), \
                    mock.patch.object(runner, "new_value_names", return_value={}), \
                    mock.patch.object(runner, "tasks_run", return_value={}), \
                    mock.patch.object(runner, "score_outputs", scored), \
                    mock.patch.object(runner.score, "snapshot", return_value={}), \
                    mock.patch.object(runner.score, "check_canary", return_value={"intact": True}):
                rec = runner.run(a, runner=fake_runner)
                md = (root / "record.md").read_text(encoding="utf-8")
                with mock.patch.object(runner, "run", return_value=rec), \
                        contextlib.redirect_stderr(io.StringIO()):
                    code = runner.main(["--root", str(root)])
            return rec, md, scored, code

    def test_a_limited_run_is_recorded_not_scored(self):
        rec, md, scored, code = self._run(_trace(final=_LIMITED))
        self.assertFalse(rec["scored"])
        self.assertEqual(rec["rateLimited"]["message"], _LIMIT)
        self.assertIn("resetAt", rec["rateLimited"])
        self.assertIsNone(rec["headline"])
        scored.assert_not_called()
        self.assertIn("RATE-LIMITED, not scored", md)
        self.assertIn("| Scores | not scored (usage limit) |", md)
        self.assertEqual(code, 75)

    def test_a_run_a_server_error_cut_off_is_recorded_not_scored(self):
        for defer in (False, True):
            rec, md, scored, code = self._run(_trace(final=_BROKEN), defer_scoring=defer)
            self.assertEqual((rec["scored"], rec["apiError"], rec["rateLimited"], rec["headline"]),
                             (False, _BROKE, None, None))
            scored.assert_not_called()
            self.assertIn("API ERROR, not scored", md)
            self.assertIn("| Scores | not scored (API error) |", md)
            self.assertEqual(code, 0)       # recorded: the night stores it and goes on

    def test_an_answer_declared_before_a_server_error_is_scored(self):
        rec, _, scored, _ = self._run(_trace(("text", 'RESULT {"valueName": "agent1"}'), final=_BROKEN))
        self.assertIsNone(rec["apiError"])
        self.assertEqual(scored.call_args.args[1], {"valueName": "agent1"})

    def test_a_finished_run_is_scored(self):
        rec, md, scored, code = self._run(_trace())
        self.assertTrue(rec["scored"])
        self.assertIsNone(rec["rateLimited"])
        self.assertEqual(rec["headline"]["images_scored"], 0)
        scored.assert_called_once()
        self.assertIn("Segmentation recall / F1", md)
        self.assertEqual(code, 0)

    def test_an_answer_given_before_a_closing_note_is_still_the_declared_one(self):
        answer = 'RESULT {"valueName": "agent1"}'
        rec, _, scored, _ = self._run(_trace(("text", answer), ("text", "The background run finished.")))
        self.assertEqual(rec["declared"], {"valueName": "agent1"})
        self.assertEqual(scored.call_args.args[1], {"valueName": "agent1"})
        self.assertEqual(rec["finalMessage"], answer)      # what compare.py reads the answer from

    def test_a_deferred_run_is_recorded_not_scored(self):
        """Decision 4: an arm of a paired comparison finishes unscored, with no headline, until the
        last arm's verdict is in; a later call to `score_outputs` scores it."""
        rec, md, scored, code = self._run(_trace(), defer_scoring=True)
        self.assertFalse(rec["scored"])
        self.assertTrue(rec["deferred"])
        self.assertIsNone(rec["headline"])
        self.assertIsNone(rec["scores"])
        scored.assert_not_called()
        self.assertIn("not scored yet (deferred)", md)
        self.assertNotIn("Segmentation recall", md)
        self.assertEqual(code, 0)

    def test_the_switches_parse(self):
        got = {}
        with mock.patch.object(runner, "run", lambda a, runner=None: got.setdefault("a", a) and {}):
            runner.main(["--root", "/tmp/r", "--defer-scoring", "--off-limits", "/tmp/x", "--off-limits", "/tmp/y"])
        self.assertTrue(got["a"].defer_scoring)
        self.assertEqual(got["a"].off_limits, ["/tmp/x", "/tmp/y"])


@unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
class TestOwnKeyIsOutOfReach(unittest.TestCase):
    """docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P5: the fixture `setup.py` generates puts its ground truth in
    the vault, not under the run root the agent works in, and the run's own sandbox settings deny a
    `Read` (and a Bash read) of it. The vault is a temp one (CECELIA_EFFECTIVENESS_LOG), so the shared
    sandbox constant is rebuilt around it and restored after; the import is stubbed (no julia)."""

    def test_setup_writes_the_key_to_the_vault_and_the_run_cannot_read_it(self):
        import importlib
        import os
        from cecelia.effectiveness import agent_sandbox, state
        from cecelia.tests.test_agent_sandbox import bash_read_denied, read_tool_denied
        with tempfile.TemporaryDirectory() as d:
            d = pathlib.Path(d)
            root = d / "run"
            env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(d / "eff" / "events.jsonl")})
            env.start()
            self.addCleanup(lambda: (env.stop(), importlib.reload(agent_sandbox)))
            importlib.reload(agent_sandbox)

            def fake_julia(cmd, **kw):
                fixture_dir = pathlib.Path(cmd[cmd.index("--fixture") + 1])
                with open(fixture_dir / "fixture.json", encoding="utf-8") as f:
                    fx = json.load(f)
                pathlib.Path(cmd[cmd.index("--out") + 1]).write_text(json.dumps({
                    "devDir": str(root / "dev"), "projectUid": "P", "projectDir": str(root / "dev" / "P"),
                    "prior": "none", "images": [{"name": i["name"], "uid": "u", "gt": i["gt"]}
                                                for i in fx["images"]]}), encoding="utf-8")
            with mock.patch.object(runner.setup.subprocess, "run", side_effect=fake_julia), \
                    mock.patch.object(runner.setup.shutil, "which", return_value="julia"), \
                    mock.patch.object(fixture, "FixtureSpec", lambda: SPEC), \
                    mock.patch.object(runner.score, "snapshot", return_value={}):
                runner.setup.main(["--root", str(root), "--images", "1", "--prior", "none"])
            with open(root / "fixture" / "fixture.json", encoding="utf-8") as f:
                img = json.load(f)["images"][0]
            vault = state.scenario_vault_dir()
            self.assertEqual([p.name for p in root.rglob("*") if p.name.endswith((".gt.json", ".labels.npz"))], [])
            settings = runner.sandbox_settings(root)
            for k in ("gt", "labels"):
                key = pathlib.Path(img[k])
                self.assertTrue(key.is_file() and key.is_relative_to(vault), key)
                self.assertTrue(read_tool_denied(settings, key), key)
                self.assertTrue(bash_read_denied(settings, key), key)
            self.assertFalse(read_tool_denied(settings, pathlib.Path(img["tif"])))   # its images it reads


class TestFixtureCliKeysGoToTheVault(unittest.TestCase):
    """A fixture made OUTSIDE `setup.py` (`fixture.py`'s CLI, `crop.py`) and imported with
    `setup.py --fixture DIR` puts DIR where the agent reads: its key must not be in DIR. Both default to a
    vault folder; `--key-beside` keeps it in DIR, and `setup.py` refuses that fixture."""

    def setUp(self):
        import os
        self._d = tempfile.TemporaryDirectory()
        self.addCleanup(self._d.cleanup)
        self.d = pathlib.Path(self._d.name)
        env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(self.d / "eff" / "events.jsonl")})
        env.start()
        self.addCleanup(env.stop)
        from cecelia.effectiveness import state
        self.vault = state.scenario_vault_dir()

    def _assert_keys_in_vault(self, out: pathlib.Path, keys=("gt", "labels")):
        self.assertEqual([p.name for p in out.rglob("*") if p.name.endswith((".gt.json", ".labels.npz"))], [])
        with open(out / "fixture.json", encoding="utf-8") as f:
            for img in json.load(f)["images"]:
                for k in keys:
                    p = pathlib.Path(img[k])
                    self.assertTrue(p.is_file() and p.is_relative_to(self.vault), p)
                self.assertTrue(pathlib.Path(img["tif"]).is_relative_to(out))

    def test_fixture_cli_writes_the_key_to_the_vault(self):
        out = self.d / "fx"
        with mock.patch.object(fixture, "FixtureSpec", lambda: SPEC), contextlib.redirect_stdout(io.StringIO()):
            fixture.main(["--out", str(out), "--images", "1"])
        self._assert_keys_in_vault(out)

    def test_setup_refuses_a_fixture_with_its_key_beside(self):
        out = self.d / "fx"
        with mock.patch.object(fixture, "FixtureSpec", lambda: SPEC), contextlib.redirect_stdout(io.StringIO()):
            fixture.main(["--out", str(out), "--images", "1", "--key-beside"])
        self.assertTrue((out / "synth1.gt.json").is_file())
        with mock.patch.object(runner.setup.subprocess, "run") as julia, self.assertRaises(SystemExit) as e:
            runner.setup.main(["--root", str(self.d / "run"), "--fixture", str(out)])
        self.assertIn("synth1.gt.json", str(e.exception))
        julia.assert_not_called()

    def test_crop_writes_its_reference_rows_to_the_vault(self):
        crop = _load("crop")
        proj = self.d / "proj"
        (proj / "1" / "img").mkdir(parents=True)
        (proj / "1" / "img" / "ccid.json").write_text(
            json.dumps({"imChannelNames": {"default": ["a"]}}), encoding="utf-8")
        level0 = np.zeros((4, 1, 2, 32, 32), dtype=np.uint16)
        ref = pd.DataFrame({"track_id": [1.0, 1.0], "centroid_t": [0.0, 1.0], "centroid_z": [0.0, 0.0],
                            "centroid_y": [5.0, 6.0], "centroid_x": [5.0, 6.0]})
        view = mock.MagicMock()
        view.return_value.view_centroid_cols.return_value.as_df.return_value = ref
        out = self.d / "crop"
        with mock.patch.object(crop.vn_versioning, "versioned_get_field_at", return_value="x"), \
                mock.patch.object(crop.zarr_utils, "read_axes", return_value=list("tczyx")), \
                mock.patch.object(crop.zarr_utils, "read_scale", return_value=[30.0, 1.0, 2.0, 0.5, 0.5]), \
                mock.patch.object(crop.zarr_utils, "open_as_zarr", return_value=([level0], None)), \
                mock.patch.object(crop, "LabelPropsView", view), contextlib.redirect_stdout(io.StringIO()):
            crop.main(["--project-dir", str(proj), "--image", "img", "--reference-vn", "r", "--out", str(out),
                       "--size", "16", "--z", "2", "--frames", "2"])
        self._assert_keys_in_vault(out, keys=("gt",))
        with open(out / "fixture.json", encoding="utf-8") as f:
            gt = pathlib.Path(json.load(f)["images"][0]["gt"])
        with open(gt, encoding="utf-8") as f:
            self.assertEqual(len(json.load(f)["rows"]), 2)
        self.assertEqual(runner.setup.key_outside_vault(
            json.loads((out / "fixture.json").read_text(encoding="utf-8")), out), [])

    def test_setup_refuses_a_key_dir_outside_the_vault(self):
        out, key = self.d / "x" / "fx", self.d / "x" / "key"     # side by side, neither in the vault
        with mock.patch.object(fixture, "FixtureSpec", lambda: SPEC), contextlib.redirect_stdout(io.StringIO()):
            fixture.main(["--out", str(out), "--images", "1", "--key-dir", str(key)])
        self.assertTrue((key / "synth1.gt.json").is_file())
        with mock.patch.object(runner.setup.subprocess, "run") as julia, self.assertRaises(SystemExit) as e:
            runner.setup.main(["--root", str(self.d / "run"), "--fixture", str(out)])
        self.assertIn("synth1.gt.json", str(e.exception))
        julia.assert_not_called()


class TestCanary(unittest.TestCase):
    def test_changed_file_and_moved_active(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            (root / "1" / "img").mkdir(parents=True)
            (root / "1" / "img" / "labels").mkdir()
            prior = root / "1" / "img" / "labels" / "default.zarr"
            prior.write_bytes(b"prior")
            ccid = root / "1" / "img" / "ccid.json"
            ccid.write_text(json.dumps({"label_props": {"default": "default.h5ad", "_active": "default"}}),
                            encoding="utf-8")
            before = score.snapshot(root)
            self.assertTrue(score.check_canary(before, score.snapshot(root))["intact"])
            (root / "1" / "img" / "labels" / "agent.zarr").write_bytes(b"new")   # new files are fine
            self.assertTrue(score.check_canary(before, score.snapshot(root))["intact"])
            ccid.write_text(json.dumps({"label_props": {"default": "default.h5ad", "agent": "a.h5ad",
                                                        "_active": "agent"}}), encoding="utf-8")
            c = score.check_canary(before, score.snapshot(root))
            self.assertFalse(c["intact"])
            self.assertEqual(c["active_moved"][0]["after"], "agent")
            prior.write_bytes(b"overwritten")
            self.assertIn("1/img/labels/default.zarr", score.check_canary(before, score.snapshot(root))["changed_files"])


_LIMIT = "You've hit your session limit · resets 1:40am (Australia/Sydney)"
_LIMITED = {"type": "result", "subtype": "success", "is_error": True, "total_cost_usd": 0.8, "num_turns": 4,
            "result": _LIMIT}


_BROKE = "API Error: 500 Internal server error. This is a server-side issue, usually temporary — try again in a moment."
_BROKEN = {"type": "result", "subtype": "success", "is_error": True, "total_cost_usd": 0.8, "num_turns": 4,
           "result": _BROKE}


def _trace(*items, final: dict | None = None) -> str:
    """A stream-json trace: ("text", s) | ("call", id, name, input) | ("result", id, text, is_error);
    `final` replaces the terminal result event."""
    rows = [{"type": "system", "subtype": "init", "model": "m", "session_id": "S1", "tools": []}]
    for it in items:
        if it[0] == "text":
            rows.append({"type": "assistant", "message": {"content": [{"type": "text", "text": it[1]}]}})
        elif it[0] == "call":
            rows.append({"type": "assistant", "message": {"content": [
                {"type": "tool_use", "id": it[1], "name": f"mcp__cecelia-autonomous__{it[2]}", "input": it[3]}]}})
        else:
            rows.append({"type": "user", "message": {"content": [
                {"type": "tool_result", "tool_use_id": it[1], "content": it[2], "is_error": it[3]}]}})
    rows.append(final or {"type": "result", "subtype": "success", "total_cost_usd": 1.5, "num_turns": 9,
                          "result": "Done."})
    return "\n".join(json.dumps(r) for r in rows)


_RECT = {"kind": "rectangle", "x_channel": "a", "y_channel": "b", "x_min": 0, "x_max": 1, "y_min": 0, "y_max": 2}


class TestAppProject(unittest.TestCase):
    def test_copies_every_run_image_into_one_set(self):
        with tempfile.TemporaryDirectory() as d:
            projects = pathlib.Path(d)
            for uid in ("imgA", "imgB"):
                (projects / "SRC" / "0" / uid / "raw.ome.zarr").mkdir(parents=True)
                (projects / "SRC" / "1" / uid).mkdir(parents=True)
                (projects / "SRC" / "1" / uid / "ccid.json").write_text(json.dumps(
                    {"uid": uid, "name": f"name {uid}", "filepath": {"default": "raw.ome.zarr", "_active": "default"},
                     "imChannelNames": {"default": ["c0"], "_active": "default"}}), encoding="utf-8")
            info = app_project.build(projects, "SRC", ["imgA", "imgB"], "Agent run x")
            self.assertEqual([im["sourceImageUid"] for im in info["images"]], ["imgA", "imgB"])
            root = pathlib.Path(info["projectDir"])
            members = json.loads((root / "1" / info["setUid"] / "ccid.json").read_text(encoding="utf-8"))
            self.assertEqual(members["image_uids"], [im["imageUid"] for im in info["images"]])
            for im in info["images"]:
                self.assertTrue((root / "0" / im["imageUid"] / "raw.ome.zarr").is_dir())
            self.assertEqual(info["knowledge"], [])
            self.assertFalse((root / "blackboard").exists())
            # `into`: the copy lands in another projects dir (an isolated instance's); the source dir
            # gains nothing
            other = pathlib.Path(d) / "other"
            other.mkdir()
            before = sorted(p.name for p in projects.iterdir())
            moved = app_project.build(projects, "SRC", ["imgA"], "Booklet", into=other)
            self.assertEqual(pathlib.Path(moved["projectDir"]).parent, other)
            self.assertTrue((other / moved["projectUid"] / "0" / moved["images"][0]["imageUid"] / "raw.ome.zarr").is_dir())
            self.assertEqual(sorted(p.name for p in projects.iterdir()), before)
            # `results`: segmentation and cell table come along, registered; gates never do
            src = projects / "SRC" / "1" / "imgA"
            (src / "labels" / "cells.zarr").mkdir(parents=True)
            (src / "gating").mkdir()
            ccid = json.loads((src / "ccid.json").read_text(encoding="utf-8"))
            ccid["labels"] = {"cells": ["cells.zarr"]}
            (src / "ccid.json").write_text(json.dumps(ccid), encoding="utf-8")
            # a pooled clustering run names its images; the copy is renamed in it, the others dropped
            (src / "labelProps").mkdir()
            (src / "labelProps" / "cells__tracks.clustfeatures.json").write_text(json.dumps(
                {"clusters.movement": {"partOf": ["imgB", "imgA"], "features": ["speed"]}}), encoding="utf-8")
            (src / "labelProps" / "cells.hmmfit.json").write_text(json.dumps(
                {"movement": {"partOf": ["imgA", "imgC"]}}), encoding="utf-8")
            full = app_project.build(projects, "SRC", ["imgA"], "Booklet", into=other, results=True)
            img = other / full["projectUid"] / "1" / full["images"][0]["imageUid"]
            self.assertTrue((img / "labels" / "cells.zarr").is_dir())
            self.assertFalse((img / "gating").exists())
            self.assertEqual(json.loads((img / "ccid.json").read_text(encoding="utf-8"))["labels"], {"cells": ["cells.zarr"]})
            side = json.loads((img / "labelProps" / "cells__tracks.clustfeatures.json").read_text(encoding="utf-8"))
            self.assertEqual(side["clusters.movement"], {"partOf": [full["images"][0]["imageUid"]], "features": ["speed"]})
            hmm = json.loads((img / "labelProps" / "cells.hmmfit.json").read_text(encoding="utf-8"))
            self.assertEqual(hmm["movement"]["partOf"], [full["images"][0]["imageUid"]])
            self.assertIn("imgA", (src / "labelProps" / "cells__tracks.clustfeatures.json").read_text(encoding="utf-8"))
            # `measured`: the label stores and the cell table as measuring left it; nothing made after
            import anndata as ad   # file creation for the fixture table (CLAUDE.md: the sanctioned exception)
            import numpy as np
            import pandas as pd
            (src / "qc").mkdir()
            t = ad.AnnData(X=np.arange(8, dtype=float).reshape(4, 2),
                           obs=pd.DataFrame({"clusters.run": ["a", "b", "a", "b"]}, index=["1", "2", "3", "4"]))
            t.var_names = ["mean_intensity_0", "af_mean_intensity_0"]
            t.obsm["spatial"] = np.zeros((4, 2))
            t.obsm["X_umap.run"] = np.ones((4, 2))
            t.write_h5ad(src / "labelProps" / "cells.h5ad")
            ccid = json.loads((src / "ccid.json").read_text(encoding="utf-8"))
            ccid["label_props"] = {"cells": "cells.h5ad", "_active": "cells"}
            (src / "ccid.json").write_text(json.dumps(ccid), encoding="utf-8")
            # the run log, in the shape run_log.jl writes it: only the newest finished run that made a
            # kept label set comes along (the lineage shows where `cells` came from), nothing made after
            seg = {"fun": "segment.cellposeMeasure", "valueName": "default", "format": 1}
            (src / "runlog.json").write_text(json.dumps([
                {**seg, "status": "failed", "at": "2026-11-18T15:39:02", "params": {"outputValueName": "cells"}},
                {**seg, "status": "done", "at": "2026-11-18T15:40:58", "params": {"outputValueName": "cells", "cellDiameter": 10}},
                {"fun": "clustPops.cluster", "status": "done", "valueName": "", "at": "2026-11-18T15:42:37", "params": {}},
                {**seg, "status": "done", "at": "2026-11-18T09:00:00", "params": {"outputValueName": "cells", "cellDiameter": 8}},
                {"fun": "segment.afCells", "status": "done", "valueName": "cells", "at": "2026-11-25T11:38:58", "params": {}},
                {**seg, "status": "done", "at": "2026-11-26T09:00:00", "params": {"outputValueName": "nuclei"}}]),
                encoding="utf-8")
            bare = app_project.build(projects, "SRC", ["imgA"], "Run", into=other, measured=True)
            img = other / bare["projectUid"] / "1" / bare["images"][0]["imageUid"]
            log = json.loads((img / "runlog.json").read_text(encoding="utf-8"))
            self.assertEqual([(e["at"], e["params"]) for e in log],
                             [("2026-11-18T15:40:58", {"outputValueName": "cells", "cellDiameter": 10})])
            (src / "runlog.json").unlink()
            self.assertTrue((img / "labels" / "cells.zarr").is_dir())
            self.assertEqual(sorted(p.name for p in (img / "labelProps").iterdir()), ["cells.h5ad"])  # no sidecars
            self.assertFalse((img / "qc").exists())
            got = json.loads((img / "ccid.json").read_text(encoding="utf-8"))
            self.assertEqual((got["labels"], got["label_props"]),
                             ({"cells": ["cells.zarr"]}, {"cells": "cells.h5ad", "_active": "cells"}))
            from cecelia.utils.label_props_utils import LabelPropsView
            v = LabelPropsView(str(img / "labelProps" / "cells.h5ad"))
            self.assertEqual((v.var_names(), list(v.adata.obs.columns), v.obsm_keys()),
                             (["mean_intensity_0"], [], ["spatial"]))
            self.assertEqual(sorted(LabelPropsView(str(src / "labelProps" / "cells.h5ad")).obsm_keys()),
                             ["X_umap.run", "spatial"])        # the source is untouched
            (src / "labelProps" / "cells.h5ad").unlink()
            ccid["label_props"] = {}
            (src / "ccid.json").write_text(json.dumps(ccid), encoding="utf-8")
            (src / "qc").rmdir()
            self.assertEqual(json.loads((img / "ccid.json").read_text(encoding="utf-8"))["filepath"],
                             {"default": "raw.ome.zarr", "_active": "default"})
            # results made on a drift-corrected version (another canvas) come with that version, active;
            # a copy without results stays raw
            (projects / "SRC" / "0" / "imgA" / "dc.ome.zarr").mkdir()
            ccid = json.loads((src / "ccid.json").read_text(encoding="utf-8"))
            ccid["filepath"] = {"default": "raw.ome.zarr", "driftCorrected": "dc.ome.zarr", "_active": "driftCorrected"}
            (src / "ccid.json").write_text(json.dumps(ccid), encoding="utf-8")
            dc = app_project.build(projects, "SRC", ["imgA"], "Booklet", into=other, results=True)
            uid = dc["images"][0]["imageUid"]
            self.assertEqual(json.loads((other / dc["projectUid"] / "1" / uid / "ccid.json").read_text(encoding="utf-8"))["filepath"],
                             {"default": "raw.ome.zarr", "driftCorrected": "dc.ome.zarr", "_active": "driftCorrected"})
            self.assertTrue((other / dc["projectUid"] / "0" / uid / "dc.ome.zarr").is_dir())
            raw = app_project.build(projects, "SRC", ["imgA"], "Booklet", into=other)
            uid = raw["images"][0]["imageUid"]
            self.assertEqual(json.loads((other / raw["projectUid"] / "1" / uid / "ccid.json").read_text(encoding="utf-8"))["filepath"],
                             {"default": "raw.ome.zarr", "_active": "default"})
            self.assertFalse((other / raw["projectUid"] / "0" / uid / "dc.ome.zarr").exists())
        legacy = {"imageUid": "c1", "imageName": "n", "source": {"projectUid": "SRC", "imageUid": "imgA"}}
        self.assertEqual(app_project.copy_images(legacy),
                         [{"imageUid": "c1", "imageName": "n", "sourceImageUid": "imgA"}])


    def test_copy_takes_its_old_sets_data_source(self):
        # the copy lands in a new, blank set: an image takes its old set's source as its own (a figure made
        # from the copy still cites the data); an image with its own keeps it
        with tempfile.TemporaryDirectory() as d:
            projects = pathlib.Path(d)
            hubmap = {"citation": "HuBMAP HBM666.MCZF.973", "doi": "10.35079/HBM666.MCZF.973", "by": "user", "confirmed": True}
            own = {"citation": "Collaborator lab", "by": "user", "confirmed": True}
            for uid, meta in (("imgA", {}), ("imgB", {"data_source": own}), ("imgC", {})):
                (projects / "SRC" / "0" / uid / "raw.ome.zarr").mkdir(parents=True)
                (projects / "SRC" / "1" / uid).mkdir(parents=True)
                (projects / "SRC" / "1" / uid / "ccid.json").write_text(json.dumps(
                    {"uid": uid, "filepath": {"default": "raw.ome.zarr"}, "meta": meta}), encoding="utf-8")
            (projects / "SRC" / "1" / "setS").mkdir(parents=True)
            (projects / "SRC" / "1" / "setS" / "ccid.json").write_text(json.dumps(
                {"uid": "setS", "class": "CciaSet", "image_uids": ["imgA", "imgB"], "meta": {"data_source": hubmap}}), encoding="utf-8")
            (projects / "SRC" / "1" / "setT").mkdir(parents=True)
            (projects / "SRC" / "1" / "setT" / "ccid.json").write_text(json.dumps(
                {"uid": "setT", "class": "CciaSet", "image_uids": ["imgC"], "meta": {}}), encoding="utf-8")
            (projects / "SRC" / "project.json").write_text(json.dumps({"uid": "SRC", "set_uids": ["setS", "setT"]}), encoding="utf-8")
            info = app_project.build(projects, "SRC", ["imgA", "imgB", "imgC"], "Copy")
            root = pathlib.Path(info["projectDir"])
            got = {im["sourceImageUid"]: json.loads((root / "1" / im["imageUid"] / "ccid.json").read_text(encoding="utf-8"))["meta"].get("data_source")
                   for im in info["images"]}
            self.assertEqual(got, {"imgA": hubmap, "imgB": own, "imgC": None})

    def test_a_series_path_copies_its_whole_store(self):
        """bioformats2raw's layout (as an import writes it): `filepath` names the series, the OME-XML
        the tasks read sits at the store root. A copy without it fails segmentation on every image."""
        with tempfile.TemporaryDirectory() as d:
            projects = pathlib.Path(d)
            store = projects / "SRC" / "0" / "imgA" / "ccidImage.ome.zarr"
            (store / "0" / "0").mkdir(parents=True)
            (store / "OME").mkdir()
            (store / "OME" / "METADATA.ome.xml").write_text("<OME/>", encoding="utf-8")
            (projects / "SRC" / "1" / "imgA").mkdir(parents=True)
            (projects / "SRC" / "1" / "imgA" / "ccid.json").write_text(json.dumps(
                {"uid": "imgA", "filepath": {"default": "ccidImage.ome.zarr/0", "_active": "default"}}), encoding="utf-8")
            info = app_project.build(projects, "SRC", ["imgA"], "Agent run x")
            copy = pathlib.Path(info["projectDir"]) / "0" / info["images"][0]["imageUid"] / "ccidImage.ome.zarr"
            self.assertEqual((copy / "OME" / "METADATA.ome.xml").read_text(encoding="utf-8"), "<OME/>")
            self.assertTrue((copy / "0" / "0").is_dir())
            ccid = json.loads((copy.parent.parent.parent / "1" / info["images"][0]["imageUid"] / "ccid.json").read_text(encoding="utf-8"))
            self.assertEqual(ccid["filepath"]["default"], "ccidImage.ome.zarr/0")

    def test_carries_only_knowledge_entries(self):
        with tempfile.TemporaryDirectory() as d:
            projects = pathlib.Path(d)
            (projects / "SRC" / "0" / "imgA" / "raw.ome.zarr").mkdir(parents=True)
            (projects / "SRC" / "1" / "imgA").mkdir(parents=True)
            (projects / "SRC" / "1" / "imgA" / "ccid.json").write_text(json.dumps(
                {"uid": "imgA", "filepath": {"default": "raw.ome.zarr"}}), encoding="utf-8")
            entries = {"bb-1": {"title": "Lesson", "attachments": ["cap-1"],
                                "knowledge": {"at": "t", "from": {"entryId": "bb-3", "sectionId": "m01"}}},
                       "bb-2": {"title": "A note"},
                       "bb-3": {"title": "Agent run", "agentRun": {}, "knowledge": {"at": "t"}},
                       "profile": {"title": "Profile"}}
            for eid, meta in entries.items():
                (projects / "SRC" / "blackboard" / eid).mkdir(parents=True)
                (projects / "SRC" / "blackboard" / eid / "entry.md").write_text(f"text {eid}", encoding="utf-8")
                (projects / "SRC" / "blackboard" / eid / "meta.json").write_text(json.dumps(meta), encoding="utf-8")
            info = app_project.build(projects, "SRC", ["imgA"], "Agent run x", knowledge=True)
            self.assertEqual(info["knowledge"], [{"entryId": "bb-1", "title": "Lesson"}])
            bb = pathlib.Path(info["projectDir"]) / "blackboard"
            self.assertEqual(sorted(p.name for p in bb.iterdir()), ["bb-1"])
            self.assertEqual((bb / "bb-1" / "entry.md").read_text(encoding="utf-8"), "text bb-1")
            meta = json.loads((bb / "bb-1" / "meta.json").read_text(encoding="utf-8"))
            self.assertEqual((meta["attachments"], meta["knowledge"]), ([], {"at": "t"}))   # no link back


class TestRunRecord(unittest.TestCase):
    IMAGES = [{"imageUid": "cp1", "imageName": "one", "sourceImageUid": "src1"}]

    def _decisions(self, *items, final=None):
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text(_trace(*items, final=final), encoding="utf-8")
            return run_record.decisions(str(path), self.IMAGES)

    def test_step_of(self):
        self.assertEqual(run_record.step_of("cleanupImages.driftCorrect"), "cleanup")
        self.assertEqual(run_record.step_of("segment.cellpose"), "segment")
        self.assertEqual(run_record.step_of("segment.measureLabels"), "measure")
        self.assertEqual(run_record.step_of("tracking.bayesian_track_measures"), "track")
        self.assertEqual(run_record.step_of("behaviour.hmm"), "behaviour")

    def test_chain_nodes_become_decisions_with_their_states(self):
        nodes = [{"id": "s1", "fn": "segment.cellpose", "params": {"outputValueName": "T"}},
                 {"id": "s2", "fn": "segment.cellpose", "params": {"outputValueName": "B"}},
                 {"id": "t1", "fn": "tracking.bayesian_track_measures", "params": {"valueName": "T"}}]
        dec = self._decisions(
            ("call", "c0", "get_image_info", {"project_uid": "P", "image_uid": "cp1"}),
            ("result", "c0", "{}", False),
            ("call", "c1", "create_chain", {"name": "bad (name)", "nodes": nodes}),
            ("result", "c1", "HTTP 400: Invalid chain name", True),
            ("text", "Fixing the name."),
            ("call", "c2", "create_chain", {"name": "ok", "nodes": nodes}),
            ("result", "c2", "{}", False),
            ("call", "c3", "run_chain", {"chain_name": "ok", "image_uids": ["cp1"]}),
            ("result", "c3", json.dumps({"runId": "R1"}), False),
            ("call", "c4", "wait_for_chain", {"run_id": "R1"}),
            ("result", "c4", json.dumps({"imageStates": {"cp1": {"s1": "done", "s2": "done", "t1": "failed"}}}), False))
        seg, trk, final = dec["sections"]
        self.assertEqual((seg["id"], seg["step"], seg["images"]), ("d01", "segment", ["src1"]))
        self.assertEqual(len(seg["units"]), 2)                     # same fn, one chain → one decision
        self.assertEqual(seg["lookedAt"], ["get_image_info(image_uid=src1)"])   # copy uid → source uid
        self.assertEqual(seg["said"], ["Fixing the name."])
        self.assertIn("HTTP 400", seg["triedFirst"][0])
        self.assertEqual(trk["units"][0]["outcome"], {"src1": "failed"})
        self.assertEqual(final["step"], "report")
        self.assertEqual([e["tool"] for e in dec["toolErrors"]], ["create_chain"])
        self.assertEqual(dec["sessionId"], "S1")

    def test_gates_merge_until_something_is_read_between(self):
        gate = lambda i, name: [("call", f"g{i}", "add_gate", {"image_uid": "cp1", "value_name": "T",   # noqa: E731
                                                              "name": name, "gate": _RECT}),
                                ("result", f"g{i}", "{}", False)]
        dec = self._decisions(*gate(1, "a"), *gate(2, "b"),
                              ("call", "h", "gate_histogram", {"image_uid": "cp1", "value_name": "T"}),
                              ("result", "h", "{}", False), *gate(3, "c"))
        gates = [s for s in dec["sections"] if s["step"] == "gate"]
        self.assertEqual([len(s["units"]) for s in gates], [2, 1])
        self.assertIn("add `/a` on T: rectangle a (linear) 0–1 × b (linear) 0–2", gates[0]["units"][0]["did"])

    def test_the_observers_add_gate_shape_reads_like_the_autonomous_one(self):
        # the observer's add_gate takes the autonomous one's arguments — one `gate` dict + `parent`
        dec = self._decisions(("call", "o", "add_gate", {"image_uid": "cp1", "value_name": "T", "parent": "/qc",
                                                         "name": "p", "gate": {
                                                             "kind": "polygon", "x_channel": "a", "y_channel": "b",
                                                             "x_transform": {"kind": "asinh", "cof": 150},
                                                             "vertices": [[0, 0], [1, 0], [0, 1]]}}),
                              ("result", "o", "{}", False))
        unit = [s for s in dec["sections"] if s["step"] == "gate"][0]["units"][0]
        self.assertEqual(unit["did"], "add `/qc/p` on T: polygon on a (asinh) × b (linear), 3 vertices")

    def test_a_dry_run_gate_is_a_look_not_an_action(self):
        # `dry_run=True` previews a gate and writes nothing — it must not be recorded as an add
        dec = self._decisions(("call", "d", "add_gate", {"image_uid": "cp1", "value_name": "T", "name": "p",
                                                         "gate": _RECT, "dry_run": True}),
                              ("result", "d", "{}", False))
        self.assertFalse([s for s in dec["sections"] if s["step"] == "gate"])
        dec = self._decisions(("call", "d", "add_gate", {"image_uid": "cp1", "value_name": "T", "name": "p",
                                                         "gate": _RECT, "dry_run": False}),
                              ("result", "d", "{}", False))
        self.assertEqual(len([s for s in dec["sections"] if s["step"] == "gate"]), 1)

    def test_render_heads_each_section_and_lists_errors_apart(self):
        dec = self._decisions(("call", "x", "set_gate", {"image_uid": "cp1", "value_name": "T", "path": "/a"}),
                              ("result", "x", "Error executing tool set_gate", True))
        run = {"projectUid": "CP", "projectName": "Agent run x", "images": self.IMAGES,
               "source": {"projectUid": "SRC"}}
        md = run_record.render(run, {"brief": "b", "canary": {"intact": True}}, dec,
                               {"d01": "because"}, {})
        self.assertIn("### d01 · report · all · final message", md)
        self.assertIn("> because", md)
        self.assertIn("## Tool errors (unscored)\n\n- `set_gate`: Error executing tool set_gate", md)


    def test_a_run_the_limit_stopped_says_so_and_its_refusal_is_not_the_agents_last_word(self):
        dec = self._decisions(("call", "x", "set_gate", {"image_uid": "cp1", "value_name": "T", "path": "/a"}),
                              ("result", "x", "{}", False), final=_LIMITED)
        self.assertEqual(dec["rateLimited"], _LIMIT)
        self.assertNotIn("final message", [s["fn"] for s in dec["sections"]])
        run = {"projectUid": "CP", "projectName": "Agent run x", "images": self.IMAGES, "source": {"projectUid": "SRC"}}
        md = run_record.render(run, {"brief": "b", "canary": {"intact": True}}, dec, None, {})
        self.assertTrue(md.startswith("**Stopped by the usage limit:** You've hit your session limit"))
        self.assertIsNone(self._decisions()["rateLimited"])

    def test_a_run_a_server_error_cut_off_says_so_and_the_error_is_not_the_agents_last_word(self):
        out, md = self._write([("text", "Gating now.")], final=_BROKEN)
        self.assertTrue(out["title"].endswith("· stopped by an API error"))
        self.assertIn(f"**Stopped by an API server error:** {_BROKE}", md)
        self.assertNotIn("final message", md)
        out, md = self._write([("text", "Gating now.")])
        self.assertNotIn("API", out["title"])
        self.assertNotIn("server error", md)

    def test_a_run_cut_off_before_its_result_event_says_so(self):
        cut = {"type": "assistant", "message": {"model": "<synthetic>", "content": [{"type": "text", "text": _LIMIT}]}}
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text("".join(_trace(("text", "Gating now.")).splitlines(keepends=True)[:-1])
                            + json.dumps(cut) + "\n", encoding="utf-8")
            dec = run_record.decisions(str(path), self.IMAGES)
            items = run_record.pair_calls(run_record.trace_view.events(str(path)))
        self.assertEqual(dec["rateLimited"], _LIMIT)
        # the CLI's refusal is not something the agent said
        self.assertEqual([it["text"] for it in items if it["kind"] == "text"], ["Gating now."])

    def _write(self, items, final=None, ask=None):
        """`run_record.write` as a dry run with the why asked; `ask` stands in for `ask_why`."""
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d) / "run"
            root.mkdir()
            (root / "trace.jsonl").write_text(_trace(*items, final=final), encoding="utf-8")
            (root / "run.json").write_text(json.dumps({"projectUid": "CP", "projectName": "Agent run x",
                                                       "images": self.IMAGES, "source": {"projectUid": "SRC"}}),
                                           encoding="utf-8")
            (root / "record.json").write_text(json.dumps({"startedAt": "2026-10-06 00:30", "wallS": 60,
                                                          "startedAtUtc": "2026-10-05T13:30:00+00:00"}),
                                              encoding="utf-8")
            with mock.patch.object(run_record, "ask_why", ask or mock.Mock(return_value={})):
                out = run_record.write(root, None, None, root / "dry", why=True, boards=False)
            return out, (root / "dry" / "entry.md").read_text(encoding="utf-8")

    def test_a_why_the_limit_refuses_is_said_not_left_blank(self):
        gate = [("call", "x", "set_gate", {"image_uid": "cp1", "value_name": "T", "path": "/a"}),
                ("result", "x", "{}", False)]
        out, md = self._write(gate, ask=mock.Mock(side_effect=run_record.claude_cli.RateLimited(_LIMIT)))
        self.assertTrue(out["whyFailed"].startswith("not answered — usage limit: You've hit"))
        self.assertIn("**Explained after the run:** not answered — usage limit", md)
        out, md = self._write(gate, ask=mock.Mock(side_effect=run_record.WhyFailed("exit 1: boom")))
        self.assertEqual(out["whyFailed"], "not answered — exit 1: boom")

    def test_a_limited_run_is_marked_and_its_why_not_asked(self):
        ask = mock.Mock(return_value={})
        out, md = self._write([], final=_LIMITED, ask=ask)
        ask.assert_not_called()
        self.assertTrue(out["rateLimited"])
        self.assertTrue(out["title"].endswith("· stopped by usage limit"))
        self.assertIn("not asked — the run itself was stopped by the usage limit", md)

    def test_ask_why_raises_on_the_limit_and_on_a_failure(self):
        def proc(code, out):
            return run_record.subprocess.CompletedProcess([], code, json.dumps(out), "")
        dec = {"sections": []}
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            (root / "cwd").mkdir()
            with mock.patch.object(run_record.subprocess, "run", return_value=proc(1, _LIMITED)):
                with self.assertRaisesRegex(run_record.claude_cli.RateLimited, "resets 1:40am"):
                    run_record.ask_why(root, "S1", dec)
            with mock.patch.object(run_record.subprocess, "run",
                                   return_value=proc(1, {"is_error": True, "result": "Overloaded"})):
                with self.assertRaisesRegex(run_record.WhyFailed, "exit 1: Overloaded"):
                    run_record.ask_why(root, "S1", dec)
            with mock.patch.object(run_record.subprocess, "run",
                                   return_value=proc(0, {"result": 'Sure. {"d01": "it looked right"}'})):
                self.assertEqual(run_record.ask_why(root, "S1", dec), {"d01": "it looked right"})

    def test_the_app_run_summary_carries_a_server_error_the_run_ended_on(self):
        run_app = _load("run_app")
        cut = {"type": "assistant", "message": {"model": "<synthetic>", "content": [{"type": "text", "text": _BROKE}]}}
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            for text, want in ((_trace(final=_BROKEN), _BROKE), (json.dumps(cut) + "\n", _BROKE),
                               (json.dumps(cut) + "\n" + _trace(("text", "Going on.")), None), (_trace(), None)):
                path.write_text(text, encoding="utf-8")
                got = run_app.summarise_trace(path, "SRC")
                self.assertEqual((got["apiError"], got["rateLimited"]), (want, None))

    def test_an_app_run_that_declared_its_answer_before_a_server_error_keeps_it(self):
        run_app = _load("run_app")
        answer = 'Done.\nRESULT {"valueName": "agent1"}'
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text(_trace(("text", answer), final=_BROKEN), encoding="utf-8")
            got = run_app.summarise_trace(path, "SRC")
        self.assertEqual((got["apiError"], got["finalMessage"]), (None, answer))
        out, md = self._write([("text", answer)], final=_BROKEN)
        self.assertNotIn("API", out["title"] + md)
        self.assertIn("agent1", md)

    def test_the_app_run_summary_carries_the_limit(self):
        run_app = _load("run_app")
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text(_trace(final=_LIMITED), encoding="utf-8")
            self.assertEqual(run_app.summarise_trace(path, "SRC")["rateLimited"], _LIMIT)
            path.write_text(_trace(), encoding="utf-8")
            self.assertIsNone(run_app.summarise_trace(path, "SRC")["rateLimited"])
            # cut off before a result event: the CLI's own `<synthetic>` limit turn says so
            cut = {"type": "assistant", "message": {"model": "<synthetic>", "content": [{"type": "text", "text": _LIMIT}]}}
            path.write_text(json.dumps(cut) + "\n", encoding="utf-8")
            self.assertEqual(run_app.summarise_trace(path, "SRC")["rateLimited"], _LIMIT)
            # a refusal's `rate_limit_event` before it: its exact reset rides on the message, for `rate_limit_note`
            lifts = dt.datetime.now(dt.timezone.utc).replace(second=0, microsecond=0) + dt.timedelta(days=3)
            refused = {"type": "rate_limit_event", "rate_limit_info": {"status": "rejected",
                                                                       "resetsAt": int(lifts.timestamp())}}
            path.write_text(json.dumps(refused) + "\n" + json.dumps(cut) + "\n", encoding="utf-8")
            limited = run_app.summarise_trace(path, "SRC")["rateLimited"]
            self.assertEqual(limited, f"{_LIMIT}|{int(lifts.timestamp())}")
            self.assertEqual(claude_cli.rate_limit_note(limited)["resetAt"], lifts.isoformat(timespec="minutes"))


class TestStageBoards(unittest.TestCase):
    """What ran → which boards; and a board that cannot be made never costs the record."""
    IMAGES = [{"imageUid": "cp1", "imageName": "one", "sourceImageUid": "src1"},
              {"imageUid": "cp2", "imageName": "two", "sourceImageUid": "src2"}]

    def _dec(self):
        nodes = [{"id": "seg", "fn": "segment.cellposeMeasure", "params": {"outputValueName": "T"}},
                 {"id": "trk", "fn": "tracking.bayesian_track_measures", "params": {"valueName": "T", "popsToTrack": "/qc"}},
                 {"id": "hmm", "fn": "behaviour.hmm", "params": {"pops": ["T/qc"], "colName": "movement"}},
                 {"id": "cl", "fn": "clustTracks.cluster", "params": {"valueNameSuffix": "mv"}},
                 {"id": "dr", "fn": "cleanupImages.driftCorrect", "params": {}}]
        gate = lambda i, img: [("call", f"g{i}", "add_gate", {"image_uid": img, "value_name": "T",   # noqa: E731
                                                             "name": "qc", "gate": _RECT}),
                               ("result", f"g{i}", "{}", False), ("text", f"next {i}")]
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text(_trace(
                ("call", "c1", "create_chain", {"name": "all", "nodes": nodes}), ("result", "c1", "{}", False),
                ("call", "c2", "run_chain", {"chain_name": "all"}), ("result", "c2", json.dumps({"runId": "R"}), False),
                *gate(1, "cp1"), *gate(2, "cp2"), *gate(3, "cp1")), encoding="utf-8")
            return run_record.decisions(str(path), self.IMAGES)

    def test_one_board_per_stage_that_ran(self):
        dec = self._dec()
        specs = {s["label"]: s for s in stage_boards.board_specs(dec, "ST", self.IMAGES)}
        self.assertEqual(sorted(specs), ["Clusters", "Gating strategy", "HMM", "Segmentation QC", "Tracks"])
        self.assertEqual(specs["Segmentation QC"]["candidates"][0][0]["pops"], ["T/labels"])
        self.assertEqual(specs["Tracks"]["candidates"][0][0]["pops"], ["T/qc/_tracked"])
        self.assertEqual(specs["Tracks"]["candidates"][1][0]["pops"], ["T/qc"])     # the fallback
        # tracking several pops in one run: every tracked pop on the one board
        p = stage_boards._plots("track", [{"params": {"valueName": "T", "popsToTrack": ["T/qc/a", "T/qc/b"]}}])
        self.assertEqual(p[0][1][0][0]["pops"], ["T/qc/a/_tracked", "T/qc/b/_tracked"])
        self.assertEqual(p[0][1][1][0]["pops"], ["T/qc/a", "T/qc/b"])
        for whole in ([], "NONE", ["T/"]):
            p = stage_boards._plots("track", [{"params": {"valueName": "T", "popsToTrack": whole}}])
            self.assertEqual(p[0][1][0][0]["pops"], ["T/_tracked"])
        self.assertEqual([p["plot"] for p in specs["HMM"]["candidates"][0]],
                         ["hmm_state_frequency", "state_signature", "transition_matrix", "hmmStateCards"])
        # an HMM fitted jointly on several pops, across segmentations: every pop on the board, state
        # cards for each segmentation
        p = stage_boards._plots("hmm", [{"params": {"pops": ["T/qc", "B/", "T/qc/x"], "colName": "m"}}])
        self.assertEqual(p[0][1][0][0]["pops"], ["T/qc/_tracked", "B/_tracked", "T/qc/x/_tracked"])
        self.assertEqual(p[0][1][1][0]["pops"], ["T/qc", "B/", "T/qc/x"])
        self.assertEqual([c["valueName"] for c in p[0][1][0] if c["plot"] == "hmmStateCards"], ["T", "B"])
        self.assertEqual({p["suffix"] for p in specs["Clusters"]["candidates"][0]}, {"mv"})
        # each slot attaches to its stage's section; the gating board to each image's LAST gate decision
        g = specs["Gating strategy"]
        self.assertEqual([p["image"] for p in g["candidates"][0]], ["cp1", "cp2"])      # copy uids
        gate_ids = [s["id"] for s in dec["sections"] if s["step"] == "gate"]
        self.assertEqual(g["attach"], [gate_ids[2], gate_ids[1]])
        self.assertEqual(len(specs["HMM"]["attach"]), 4)
        self.assertTrue(all(s["name"].startswith("Run ST · ") for s in specs.values()))

    def test_cluster_pop_views_checked_on_every_clustered_segmentation(self):
        def run(pops, counts):
            spec = {"candidates": [[{"plot": "clusterMap", "popType": "trackclust"},
                                    {"plot": "hmmStates", "popType": "trackclust"}]], "attach": ["cl", "cl"]}
            dec = {"sections": [{"id": "cl", "units": [{"params": {"popsToCluster": pops}}]}]}
            asked = []
            def fake(api, proj, img, vn, pt):
                asked.append(vn)
                return counts.get(vn, 0)
            with mock.patch.object(stage_boards, "_cluster_pops", fake):
                stage_boards._needs_cluster_pops("http://x", "p", [spec], dec, [{"imageUid": "i"}], lambda *a: None)
            return [p["plot"] for p in spec["candidates"][0]], asked
        # cluster pops exist on the SECOND segmentation only: the views stay
        self.assertEqual(run(["A/x", "B/y"], {"B": 2})[0], ["clusterMap", "hmmStates"])
        self.assertEqual(run(["A/x", "B/y"], {})[0], ["clusterMap"])
        # a bare ref's segmentation is the image's active one, unknown here: keep, never ask for ""
        plots, asked = run(["/qc"], {})
        self.assertEqual(plots, ["clusterMap", "hmmStates"])
        self.assertNotIn("", asked)
        # an older run's string value is one ref, not a list of characters
        self.assertEqual(run("NONE", {})[1], ["default"])

    def test_segmentation_board_names_the_output_not_the_image_version(self):
        # a run_task segmentation reading the image version `driftCorrected` and writing `gBTsmooth`:
        # the segmentation is what it WROTE, not the version it read
        params = {"valueName": "driftCorrected", "intensityValueName": "driftCorrected",
                  "outputValueName": "gBTsmooth", "models": {"0": {"model": "cpsam_v2", "cellChannels": [3]}}}
        with tempfile.TemporaryDirectory() as d:
            path = pathlib.Path(d) / "trace.jsonl"
            path.write_text(_trace(
                ("call", "t1", "run_task", {"fun_name": "segment.cellposeMeasure", "params": params,
                                            "image_uids": ["cp1"]}),
                ("result", "t1", json.dumps({"tasks": []}), False)), encoding="utf-8")
            dec = run_record.decisions(str(path), self.IMAGES)
        seg = next(s for s in dec["sections"] if s["step"] == "segment")
        self.assertEqual(seg["units"][0]["target"], "gBTsmooth")
        specs = {s["label"]: s for s in stage_boards.board_specs(dec, "ST", self.IMAGES)}
        self.assertEqual(specs["Segmentation QC"]["candidates"][0][0]["pops"], ["gBTsmooth/labels"])
        # a decisions file written before the fix (target = the image version) derives it from params too
        seg["units"][0]["target"] = "driftCorrected"
        specs = {s["label"]: s for s in stage_boards.board_specs(dec, "ST", self.IMAGES)}
        self.assertEqual(specs["Segmentation QC"]["candidates"][0][0]["pops"], ["gBTsmooth/labels"])
        # a task that writes where it reads keeps its valueName
        self.assertEqual(stage_boards.output_value_name({"valueName": "Tsm"}), "Tsm")

    def test_no_app_costs_the_pictures_not_the_record(self):
        dec = self._dec()
        run = {"projectUid": "CP", "projectName": "x", "images": self.IMAGES, "source": {"projectUid": "SRC"}}
        pics, notes = run_record.results("http://127.0.0.1:9", run, dec, "ST")   # nothing listens on :9
        self.assertEqual(pics, {})
        seg = next(s["id"] for s in dec["sections"] if s["fn"].startswith("segment"))
        self.assertIn("did not answer", notes[seg][0])
        md = run_record.render(run, {"brief": "b", "canary": {"intact": True}}, dec, None, {}, notes)
        self.assertIn("- **Stage board:** Segmentation QC — the app did not answer", md)
        # anything unexpected is a record-level note, never an exception
        sb = run_record.stage_boards            # the module run_record imported, not this file's copy
        orig = sb.stage_pictures
        sb.stage_pictures = lambda *a: 1 / 0
        try:
            self.assertIn("ZeroDivisionError", run_record.results("http://x", run, dec, "ST")[1][""][0])
        finally:
            sb.stage_pictures = orig
        self.assertEqual(run_record.results(None, run, dec, "ST"), ({}, {}))


class TestRunFindings(unittest.TestCase):
    def test_key_is_short_and_stable_across_runs(self):
        a = run_findings.finding_key("set_gate", "Error executing tool set_gate: HTTP 500: no pop '/a' on Y6Xkl0/9u2DLD at 2026-10-04T00:31:40")
        b = run_findings.finding_key("set_gate", "Error executing tool set_gate: HTTP 500: no pop '/b' on yMCypX/0OPUYX at 2026-10-05T01:02:03")
        self.assertEqual(a, b)
        self.assertRegex(a, r"^run-[0-9a-f]{10}$")
        self.assertNotEqual(a, run_findings.finding_key("add_gate", "HTTP 500: no pop '/a'"))

    def test_misuse_is_a_4xx_with_a_reason(self):
        self.assertTrue(run_findings.is_agent_misuse("Error executing tool create_chain: HTTP 400: Invalid chain name"))
        self.assertFalse(run_findings.is_agent_misuse("Error executing tool x: HTTP 500: boom"))
        self.assertFalse(run_findings.is_agent_misuse("Error executing tool set_gate"))   # lost message → logged
        self.assertFalse(run_findings.is_agent_misuse("HTTP 404:"))

    #: `get_image_info` in a run of December 2026: the tool refused the call and said what it takes.
    REFUSED = "Error executing tool get_image_info: unknown field {}; valid: acquisition, attr, channelNames, physicalSizeX"

    def test_a_refusal_naming_the_valid_options_is_misuse(self):
        one = self.REFUSED.format("'channels', 'dimensions', 'physicalSizes'")
        self.assertTrue(run_findings.is_agent_misuse(one))
        self.assertEqual(run_findings.misuse_template(one), ("refused", "unknown field"))
        for said in ("no guide 'x'; known: gating, tracking", "kind must be one of ['bug', 'gap']",
                     "transform kind 'x' is not one of ['linear', 'log']", "a log transform takes ['base'], not ['cofactor']",
                     "linear transform takes no parameters, not ['cofactor']", "sheet must be '', 'also' or 'only' (got 'x')",
                     '{"error": "unknown source \'x\'; expected one of [\'agent\']"}'):
            with self.subTest(said):
                self.assertTrue(run_findings.is_agent_misuse(said))
        self.assertFalse(run_findings.is_agent_misuse("internal error: KeyError: 'x' is not one of ['a']"))
        # an exception that merely says "unknown" is the app's
        self.assertFalse(run_findings.is_agent_misuse("Error executing tool x: unknown error; the server went away"))
        with tempfile.TemporaryDirectory() as d:
            log = pathlib.Path(d) / "events.jsonl"
            self.assertEqual(run_findings.emit(self._run(d, "R1", ("get_image_info", one)), None, log_path=log), [])
            self.assertEqual([r["event"] for r in self._rows(log)], ["agent_run_misuse"])
            # another run asking for another wrong field: the repeat rule's
            again = self._run(d, "R2", ("get_image_info", self.REFUSED.format("'labelProps'")))
            self.assertEqual([(f["kind"], f["runs"]) for f in run_findings.emit(again, None, log_path=log)], [("repeat", 2)])

    def test_tool_findings_one_per_key_misuse_dropped(self):
        dec = {"toolErrors": [{"tool": "set_gate", "error": "Error executing tool set_gate"}] * 3 +
               [{"tool": "create_chain", "error": "HTTP 400: Invalid chain name 'x/y'"}]}
        got = run_findings.tool_findings(dec, "R1")
        self.assertEqual([(f["tool"], f["error"]) for f in got], [("set_gate", "(no error text)")])
        self.assertNotIn("file", got[0])

    def test_backend_errors_in_the_window_with_their_repo_frame(self):
        import datetime as dt
        logs = {"logs": [
            {"level": "error", "ts": "2026-10-04T00:31:00Z", "message": "KeyError: pop",
             "detail": "Stacktrace:\n [1] f @ /home/u/cecelia/api/src/gating_api.jl:412\n"},
            {"level": "error", "ts": "2026-10-04T05:00:00Z", "message": "later, not this run", "detail": ""},
            {"level": "info", "ts": "2026-10-04T00:31:00Z", "message": "fine", "detail": ""}]}
        orig = run_findings.run_record._get
        run_findings.run_record._get = lambda *a, **k: logs
        try:
            start = dt.datetime(2026, 10, 4, 0, 30, tzinfo=dt.timezone.utc)
            got = run_findings.backend_findings("http://x", start, start + dt.timedelta(minutes=20), "R1")
        finally:
            run_findings.run_record._get = orig
        self.assertEqual([(f["file"], f["line"]) for f in got], [("api/src/gating_api.jl", 412)])

    def test_emit_writes_one_row_per_finding_with_the_run_commit(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d) / "20261004T003001"
            root.mkdir()
            (root / "trace.jsonl").write_text(_trace(("call", "x", "set_gate", {"image_uid": "cp1"}),
                                                     ("result", "x", "Error executing tool set_gate", True)),
                                              encoding="utf-8")
            (root / "run.json").write_text(json.dumps({"projectUid": "CP", "images": TestRunRecord.IMAGES,
                                                       "source": {"projectUid": "SRC"}}), encoding="utf-8")
            (root / "record.json").write_text(json.dumps({"codeSha": "abc1234"}), encoding="utf-8")   # not in this repo: kept
            log = pathlib.Path(d) / "events.jsonl"
            run_findings.emit(root, None, log_path=log)
            rows = [json.loads(ln) for ln in log.read_text(encoding="utf-8").splitlines()]
        self.assertEqual(len(rows), 1)
        r = rows[0]
        self.assertEqual((r["event"], r["commit"], r["branch"], r["session"]), ("agent_run_finding", "abc1234", None, "S1"))
        self.assertEqual(set(r["payload"]), {"key", "tool", "error", "desc", "run"})

    # -- repeated 4xx-with-reason ------------------------------------------------------------------
    CHAIN = "Error executing tool create_chain: HTTP 400: Invalid chain name '{}' — use letters, numbers, spaces, . _ - (max 64 chars)"
    GATE = "Error executing tool gate_plot: HTTP 400: No values for {} on {} — not columns of this segmentation's table"

    def test_repeat_key_groups_one_mistake_across_values_and_later_hints(self):
        k = run_findings.repeat_key
        a = k("create_chain", self.CHAIN.format("Drift + segment P14 OTI gBT"))
        self.assertRegex(a, r"^rep-[0-9a-f]{10}$")
        self.assertEqual(a, k("create_chain", self.CHAIN.format("drift-seg (P14 / OTI)")))
        self.assertEqual(a, k("create_chain", self.CHAIN.format("1 drift + seg") + "; e.g. '1 drift seg'"))   # hint added by a fix
        # a plain-word value (`volume`) right after the template's words, either order, any pop
        g = k("gate_plot", self.GATE.format("mean_intensity_0 / volume", "P14f"))
        self.assertEqual(g, k("gate_plot", self.GATE.format("volume / mean_intensity_0", "P14")))
        self.assertEqual(g, k("gate_plot", self.GATE.format("clusters.motility / live.cell.speed", "gBTf")))
        self.assertNotEqual(g, k("gate_histogram", self.GATE.format("volume", "P14")))   # another tool
        self.assertNotEqual(g, k("gate_plot", self.GATE.format("volume", "P14").replace("400", "404")))
        self.assertNotEqual(a, k("create_chain", "HTTP 400: Unknown step 'x'"))
        # a value first: the whole normalised clause is the template
        self.assertEqual(run_findings.misuse_template("HTTP 400: projectUid, setUid and funName required"),
                         ("400", "projectuid, <id> and funname required"))
        self.assertEqual(run_findings.misuse_template("HTTP 422: plots[3]: unknown plot \"hmm_states\". Available: a, b"),
                         ("422", "plots[<n>]: unknown plot <v>"))

    def _run(self, d, name, *errors, session=None):
        root = pathlib.Path(d) / name
        root.mkdir()
        items = [x for i, (tool, err) in enumerate(errors)
                 for x in (("call", f"c{i}", tool, {}), ("result", f"c{i}", err, True))]
        (root / "trace.jsonl").write_text(_trace(*items).replace('"S1"', json.dumps(session or name)), encoding="utf-8")
        (root / "run.json").write_text(json.dumps({"projectUid": "CP", "images": TestRunRecord.IMAGES,
                                                   "source": {"projectUid": "SRC"}}), encoding="utf-8")
        (root / "record.json").write_text(json.dumps({"codeSha": "abc1234"}), encoding="utf-8")
        return root

    def _rows(self, log):
        return [json.loads(ln) for ln in log.read_text(encoding="utf-8").splitlines()] if log.exists() else []

    def test_a_4xx_is_a_finding_only_once_a_second_run_hits_it(self):
        with tempfile.TemporaryDirectory() as d:
            log = pathlib.Path(d) / "events.jsonl"
            chain = ("create_chain", self.CHAIN.format("a + b"))
            r1 = self._run(d, "R1", chain, chain, ("add_analysis_board", "HTTP 422: plots[3]: unknown plot 'x'"))
            self.assertEqual(run_findings.emit(r1, None, log_path=log), [])          # one run: no finding
            self.assertEqual([r["event"] for r in self._rows(log)], ["agent_run_misuse"] * 2)   # one per key, not per hit
            got = run_findings.emit(self._run(d, "R2", ("create_chain", self.CHAIN.format("c + d"))), None, log_path=log)
            self.assertEqual([(f["kind"], f["tool"], f["runs"], f["run"]) for f in got], [("repeat", "create_chain", 2, "R2")])
            self.assertIn("agents hit this error in 2 separate runs", got[0]["desc"])
            got = run_findings.emit(self._run(d, "R3", chain), None, log_path=log)
            self.assertEqual([f["runs"] for f in got], [3])
            finding = [r for r in self._rows(log) if r["event"] == "agent_run_finding"]
            self.assertEqual([(r["payload"]["key"], r["commit"], r["branch"]) for r in finding],
                             [(got[0]["key"], "abc1234", None)] * 2)

    def test_re_emitting_a_run_logs_nothing_twice(self):
        with tempfile.TemporaryDirectory() as d:
            log = pathlib.Path(d) / "events.jsonl"
            chain = ("create_chain", self.CHAIN.format("a + b"))
            r1 = self._run(d, "R1", chain, ("set_gate", "Error executing tool set_gate"))
            r2 = self._run(d, "R2", chain)
            for root in (r1, r2):
                run_findings.emit(root, None, log_path=log)
            before = self._rows(log)
            self.assertEqual(sorted(r["event"] for r in before),
                             ["agent_run_finding"] * 2 + ["agent_run_misuse"] * 2)
            for root in (r1, r2, r1):
                self.assertEqual(run_findings.emit(root, None, log_path=log), [])
            self.assertEqual(len(self._rows(log)), len(before))
            # a row from before `run` was in the payload is still known by its session
            old = pathlib.Path(d) / "old.jsonl"
            run_findings.append_event("agent_run_finding", {"key": run_findings.finding_key("set_gate", "Error executing tool set_gate")},
                                      session="R1", log_path=old)
            self.assertEqual([f["key"] for f in run_findings.emit(r1, None, log_path=old)], [])

    def test_a_dry_run_over_several_runs_counts_their_repeats_and_writes_nothing(self):
        with tempfile.TemporaryDirectory() as d:
            log = pathlib.Path(d) / "events.jsonl"
            chain = ("create_chain", self.CHAIN.format("a + b"))
            pending: list = []
            got = [f for name in ("R1", "R2") for f in
                   run_findings.emit(self._run(d, name, chain), None, dry_run=True, log_path=log, pending=pending)]
            self.assertEqual([(f["kind"], f["runs"]) for f in got], [("repeat", 2)])
            self.assertFalse(log.exists())

    def test_short_sha_expands_to_the_full_one(self):
        import subprocess
        head = subprocess.run(["git", "rev-parse", "HEAD"], cwd=str(_REPO), capture_output=True, text=True).stdout.strip()
        if not head:
            self.skipTest("not a git checkout")
        self.assertEqual(run_findings.full_sha(head[:8]), head)



class TestRecordPictures(unittest.TestCase):
    """A capture takes PNG only (captures_api.jl checks the magic); a figure preview reaches the agent as JPEG."""

    def encoded(self, fmt):
        import io
        from PIL import Image
        buf = io.BytesIO()
        Image.new("RGB", (7, 5), (200, 30, 30)).save(buf, format=fmt)
        return base64.b64encode(buf.getvalue()).decode("ascii")

    def test_a_jpeg_the_agent_got_is_uploaded_as_png(self):
        import io
        from PIL import Image
        out = base64.b64decode(run_record.as_png(self.encoded("JPEG")))
        self.assertTrue(out.startswith(b"\x89PNG\r\n\x1a\n"))
        self.assertEqual(Image.open(io.BytesIO(out)).size, (7, 5))

    def test_unreadable_data_raises_what_the_writer_catches(self):
        with self.assertRaises((ValueError, OSError)):
            run_record.as_png(base64.b64encode(b"not a picture").decode("ascii"))

    def test_a_png_passes_unchanged(self):
        png = self.encoded("PNG")
        self.assertEqual(run_record.as_png(png), png)


class TestRunRecordRerun(unittest.TestCase):
    """A run record written again (`--ask-why` afterwards) revises the entry the first write made."""

    def test_rerun_by_hand_revises_the_entry_and_remembers_it(self):
        with tempfile.TemporaryDirectory() as d:
            root = pathlib.Path(d)
            (root / "record.json").write_text(json.dumps({"startedAt": "t0", "blackboard": {"entryId": "bb-1"}}),
                                              encoding="utf-8")
            seen = {}
            def fake_write(r, api, pdir, dry, why, claude, boards):
                seen["prior"] = json.loads((r / "record.json").read_text(encoding="utf-8"))["blackboard"]["entryId"]
                return {"title": "x", "entryId": "bb-1", "revised": True}
            with mock.patch.object(run_record, "write", side_effect=fake_write), \
                 contextlib.redirect_stdout(io.StringIO()):
                run_record.main([d, "--ask-why"])
            rec = json.loads((root / "record.json").read_text(encoding="utf-8"))
            self.assertEqual((seen["prior"], rec["startedAt"], rec["blackboard"]["revised"]), ("bb-1", "t0", True))

    def test_save_entry_revises_a_live_prior_and_creates_otherwise(self):
        posts = []
        def post(api, path, body):
            posts.append(path)
            return {"entryId": "bb-new"}
        with mock.patch.object(run_record, "_post", side_effect=post), \
             mock.patch.object(run_record, "_get", return_value={"entry": {}}):
            self.assertEqual(run_record.save_entry("http://x", "P", "bb-1", {"content": "c", "attachments": []}),
                             {"entryId": "bb-1", "revised": True})
            self.assertEqual(run_record.save_entry("http://x", "P", None, {"content": "c", "attachments": []}),
                             {"entryId": "bb-new", "revised": False})
        self.assertEqual(posts, ["/api/blackboard/revise", "/api/blackboard/create"])

if __name__ == "__main__":
    unittest.main()
