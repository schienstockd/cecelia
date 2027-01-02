"""Tests for the autonomous arm's comparison pieces (docs/todo/SYNTHETIC_SCENARIOS_PLAN.md P5): the set
briefs (`set_brief.py`), the comparison driver (`compare.py`), the synthetic-tier Blackboard poster
(`synth_record.py`) and the app tier's scenario switches (`run_app.py`, `app_project.py`).

Nothing here spawns an agent, generates a set or imports one: the driver's generator, import, scorer and
posters are stubbed, and the fences are read the way Claude Code's rules match
(`test_agent_sandbox.bash_read_denied` / `read_tool_denied`).
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import os
import pathlib
import re
import sys
import tempfile
import unittest
from unittest import mock

_AGENT_EVAL = pathlib.Path(__file__).resolve().parents[3] / "scripts" / "agent_eval"
sys.path.insert(0, str(_AGENT_EVAL))   # the driver imports its siblings by name

import app_project  # noqa: E402
import compare  # noqa: E402
import run_app  # noqa: E402
import set_brief  # noqa: E402
import synth_record  # noqa: E402
from cecelia.effectiveness import state  # noqa: E402
from cecelia.tests.test_agent_sandbox import bash_read_denied, read_tool_denied  # noqa: E402
from cecelia.utils import loopback  # noqa: E402


def _load(name):
    key = f"agent_eval_{name}"
    if key in sys.modules:
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, _AGENT_EVAL / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_overnight")

PRESET = "intravital_ln_2p"
EFFECTS = ["contact_dependent_arrest", "group_speed", "true_double_positives"]
CHANNELS = ["Hoechst", "CD8", "CD11c", "Collagen"]
# the fields score_scenario.py reads from an arm's RESULT line
RESULT_FIELDS = ("valueName", "stateColumn", "segmentations", "populations", "contacts", "conclusions",
                 "effect", "direction", "groups", "statistic", "value", "nUnit", "support")


class TestSetBrief(unittest.TestCase):
    def _all(self):
        for kind in set_brief.KINDS:
            for tier in set_brief.TIERS:
                yield kind, tier, *set_brief.render(kind, tier, EFFECTS, CHANNELS, ["G1", "G2"], 6)

    def test_asks_for_every_field_the_scorer_reads(self):
        for kind, tier, text, qmap in self._all():
            for field in RESULT_FIELDS:
                self.assertIn(f'"{field}"', text, (kind, tier, field))
            for q in qmap:
                self.assertIn(f"**{q}**", text)
            self.assertEqual(len(re.findall(r"^RESULT ", text, re.M)), 1)

    def test_names_nothing_of_the_preset_or_the_null_pattern(self):
        for kind, tier, text, qmap in self._all():
            low = text.lower()
            for word in (*EFFECTS, PRESET, "intravital", "null", "planted", "bleed", "key", "vault", "scenario"):
                self.assertNotIn(word.lower(), low, (kind, tier, word))
            self.assertEqual(sorted(qmap.values()), EFFECTS)
            self.assertTrue(all(re.fullmatch(r"q\d+", q) for q in qmap))

    def test_the_tiers_differ_only_where_they_must(self):
        guided = {t: text for k, t, text, _ in self._all() if k == "guided"}
        self.assertIn("{project_uid}", guided["synthetic"])        # filled by run_overnight once it exists
        self.assertIn("{project_dir}", guided["synthetic"])
        self.assertNotIn("{", guided["app"].split("RESULT", 1)[0])   # nothing left to fill before the RESULT line
        self.assertIn("spatialAnalysis.cellContacts", guided["app"])   # a step per question that needs one
        vague = set_brief.render("vague", "app", EFFECTS, CHANNELS, ["G1", "G2"], 6)[0]
        self.assertNotIn("cellposeMeasure", vague)

    def test_an_effect_without_a_question_is_refused(self):
        with self.assertRaises(KeyError):
            set_brief.questions(["group_speed", "something_new"])

    def test_answers_map_back_to_effects_and_a_chain_arms_names_stay(self):
        qmap = {"q1": "contact_dependent_arrest", "q2": "group_speed"}
        got = set_brief.map_conclusions({"valueName": "t", "conclusions": [
            {"effect": "q2", "direction": "lower"}, {"effect": "true_double_positives", "direction": "absent"}]}, qmap)
        self.assertEqual([c["effect"] for c in got["conclusions"]], ["group_speed", "true_double_positives"])
        self.assertIsNone(set_brief.map_conclusions(None, qmap))

    def test_the_synthetic_runner_fills_the_project_and_keeps_the_braces(self):
        text, _ = set_brief.render("vague", "synthetic", EFFECTS, CHANNELS, ["G1", "G2"], 6)
        with tempfile.TemporaryDirectory() as d:
            p = pathlib.Path(d) / "b.md"
            p.write_text(text, encoding="utf-8")
            out = runner.render_brief("vague", {"projectUid": "Pq1", "projectDir": "/tmp/r/dev/projects/Pq1",
                                                "images": [{}] * 6}, str(p))
        self.assertIn("(uid Pq1)", out)
        self.assertIn("(/tmp/r/dev/projects/Pq1)", out)
        self.assertIn('RESULT {"valueName"', out)
        self.assertNotIn("{project", out)


def _args(d, **kw):
    a = dict(preset=PRESET, dir=str(d), arm=None, first_slot=5, budget_usd=2.5, model=None, dry_run=False)
    return mock.Mock(**{**a, **kw})


@unittest.skipIf(sys.platform == "win32", "agents run on Linux/macOS")
class TestCompareDriver(unittest.TestCase):
    def test_slot_zero_and_home_are_refused(self):
        with self.assertRaises(SystemExit):
            compare.plan(PRESET, pathlib.Path("/tmp/cmp"), ["app:vague"], 0, None, None)
        with self.assertRaises(SystemExit):
            compare.plan(PRESET, pathlib.Path.home() / "cmp", ["synthetic:vague"], 5, None, None)
        with self.assertRaises(SystemExit):
            compare.plan(PRESET, pathlib.Path("/tmp/cmp"), ["synthetic:chatty"], 5, None, None)

    def test_each_arm_is_fenced_from_every_other_and_the_key(self):
        with tempfile.TemporaryDirectory() as d:
            cmp = compare.plan(PRESET, pathlib.Path(d) / "cmp", list(compare.DEFAULT_ARMS), 5, None, None)
            arms = cmp["arms"]
            self.assertEqual(len({a["slot"] for a in arms}), len(arms))
            self.assertNotIn(0, [a["slot"] for a in arms])
            self.assertEqual(len({a["devDir"] for a in arms}), len(arms))
            for a in arms:     # neutral names: the agent sees its own paths
                self.assertNotIn(PRESET, a["dir"])
            for a in [a for a in arms if a["tier"] == "synthetic"]:
                root = pathlib.Path(a["root"])
                s = runner.sandbox_settings(root, [pathlib.Path(p) for p in a["offLimits"]])
                others = [o for o in arms if o is not a]
                denied = [state.scenario_vault_dir() / "s1" / "key.json",
                          pathlib.Path(cmp["dir"]) / "driver" / "comparison.json",
                          *(pathlib.Path(o["devDir"]) / "projects" / "P" / "ccid.json" for o in others),
                          *(pathlib.Path(o["root"]) / "record.json" for o in others),
                          *(pathlib.Path(o["images"]) / "img01.ome.tif" for o in others)]
                for p in denied:
                    self.assertTrue(read_tool_denied(s, p) and bash_read_denied(s, p), (a["name"], p))
                for p in (root / "dev" / "projects" / "P" / "ccid.json", pathlib.Path(a["images"]) / "img01.ome.tif"):
                    self.assertFalse(read_tool_denied(s, p) or bash_read_denied(s, p), (a["name"], p))

    def test_setup_shares_one_pattern_writes_briefs_and_prints_the_runs(self):
        with tempfile.TemporaryDirectory() as d:
            cmp_dir = pathlib.Path(d) / "cmp"
            calls, imported = [], []

            def gen(preset, out, pattern_from):
                calls.append((preset, out, pattern_from))
                return {"set": f"s{len(calls)}"}
            out = io.StringIO()
            with contextlib.redirect_stdout(out), mock.patch.object(compare.subprocess, "run") as spawn:
                cmp = compare.setup(_args(cmp_dir), generate=gen, do_import=imported.append)
            spawn.assert_not_called()                                   # no agent, no import: stubbed
            self.assertEqual([c[2] for c in calls], [None, "s1", "s1", "s1"])   # one null pattern, fresh pixels
            self.assertEqual([a["name"] for a in imported], ["arm3", "arm4"])   # the app arms' projects
            self.assertEqual(compare.load(cmp_dir)["sets"], {"arm1": "s1", "arm2": "s2", "arm3": "s3", "arm4": "s4"})
            self.assertEqual(sorted(cmp["qmap"].values()), EFFECTS)
            for a in cmp["arms"]:
                self.assertTrue(pathlib.Path(a["brief_file"]).is_file())
            text = out.getvalue()
            self.assertIn("at most $10.00 in all", text)
            self.assertEqual(text.count("--defer-scoring"), 2)
            self.assertEqual(text.count("scripts/agent_eval/run_app.py"), 2)
            self.assertIn("CECELIA_PORT_SLOT=7 pixi run prod", text)
            self.assertNotIn("claude -p", text)
            # set ids stay in the driver's file; a whole word, as a random temp dir name can end in "s1"
            self.assertIsNone(re.search(r"\bs1\b", re.sub(r"--pattern-from \S+", "", text)))
            with self.assertRaises(SystemExit):                          # a comparison dir is used once
                compare.setup(_args(cmp_dir), generate=gen, do_import=imported.append)

    def test_a_dry_run_writes_nothing_and_prints_every_step(self):
        with tempfile.TemporaryDirectory() as d:
            cmp_dir = pathlib.Path(d) / "cmp"
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                compare.setup(_args(cmp_dir, dry_run=True), generate=mock.Mock(), do_import=mock.Mock())
            self.assertFalse(cmp_dir.exists())
            text = out.getvalue()
            self.assertEqual(text.count("pixi run scenario-generate"), 4)
            self.assertEqual(text.count("pixi run agent-eval-setup"), 2)
            self.assertIn("pixi run scenario-compare score", text)
            # each app arm opens a viewer per image, so the viewer tools can answer (RECIPE_AGENT_RUNS_PLAN D7)
            runs = [line for line in text.splitlines() if "scripts/agent_eval/run_app.py" in line]
            self.assertTrue(runs)
            self.assertTrue(all("--viewers" in line for line in runs))

    def _set_up(self, d):
        cmp_dir = pathlib.Path(d) / "cmp"
        with contextlib.redirect_stdout(io.StringIO()):
            cmp = compare.setup(_args(cmp_dir, arm=["synthetic:vague", "app:guided"]),
                                generate=lambda p, o, f: {"set": "s1"}, do_import=lambda a: None)
        return cmp_dir, cmp

    def test_scoring_waits_for_the_last_arm_and_scores_the_effects_not_the_question_ids(self):
        with tempfile.TemporaryDirectory() as d:
            cmp_dir, cmp = self._set_up(d)
            syn, app = cmp["arms"]
            q_speed = next(q for q, e in cmp["qmap"].items() if e == "group_speed")
            pathlib.Path(syn["root"]).mkdir(parents=True)
            (pathlib.Path(syn["root"]) / "record.json").write_text(json.dumps({
                "declared": {"conclusions": [{"effect": q_speed, "direction": "lower"}]},
                "navigation": {"costUsd": 1.5}}), encoding="utf-8")
            scored = mock.Mock(return_value={"headline": {"seg_f1": 0.5}, "conclusions": {"by_truth": {}}})
            with self.assertRaises(SystemExit):                          # the app arm has not finished
                compare.score(mock.Mock(dir=str(cmp_dir)), score_root=scored)
            scored.assert_not_called()
            final = f'done\nRESULT {{"valueName": "t", "conclusions": [{{"effect": "{q_speed}", "direction": "none"}}]}}'
            pathlib.Path(app["root"]).mkdir(parents=True)
            (pathlib.Path(app["root"]) / "record.json").write_text(json.dumps({"trace": {"finalMessage": final,
                                                                                          "costUsd": 2.0}}), encoding="utf-8")
            (pathlib.Path(app["root"]) / "run.json").write_text(json.dumps({
                "projectUid": "Cp", "projectDir": "/x/Cp", "images": [{"imageUid": "u1", "imageName": "img01"}]}),
                encoding="utf-8")
            with contextlib.redirect_stdout(io.StringIO()):
                out = compare.score(mock.Mock(dir=str(cmp_dir)), score_root=scored)
            (r1, d1), (r2, d2) = [c.args for c in scored.call_args_list]
            self.assertEqual(r1, pathlib.Path(syn["root"]))
            self.assertEqual(d1["conclusions"][0]["effect"], "group_speed")
            self.assertEqual(d2["conclusions"][0]["effect"], "group_speed")
            shim = json.loads((r2 / "run.json").read_text(encoding="utf-8"))   # the copy, its images by name
            self.assertEqual((shim["projectUid"], shim["images"]), ("Cp", [{"name": "img01", "uid": "u1"}]))
            self.assertEqual(shim["fixtureDir"], app["images"])
            self.assertEqual(out[app["name"]]["costUsd"], 2.0)
            self.assertTrue((cmp_dir / "driver" / "scores.json").is_file())

    def test_an_arm_a_server_error_cut_off_is_left_out(self):
        with tempfile.TemporaryDirectory() as d:
            cmp_dir, cmp = self._set_up(d)
            for arm in cmp["arms"]:
                pathlib.Path(arm["root"]).mkdir(parents=True)
                (pathlib.Path(arm["root"]) / "record.json").write_text(
                    json.dumps({"apiError": "API Error: 500 Internal server error."}), encoding="utf-8")
                (pathlib.Path(arm["root"]) / "run.json").write_text(
                    json.dumps({"projectUid": "Cp", "projectDir": "/x/Cp", "images": []}), encoding="utf-8")
            scored = mock.Mock(return_value={"headline": {}, "conclusions": {"by_truth": {}}})
            with contextlib.redirect_stdout(io.StringIO()):
                out = compare.score(mock.Mock(dir=str(cmp_dir)), score_root=scored)
            scored.assert_not_called()
            self.assertEqual({(r["scored"], r["why"]) for r in out.values()}, {(False, "cut off by an API server error")})

    def test_posting_waits_for_the_scores_and_goes_to_each_arms_own_instance(self):
        with tempfile.TemporaryDirectory() as d:
            cmp_dir, cmp = self._set_up(d)
            seen = []      # the dev dir each poster ran under: its instance's API token is read from it
            synth_post = mock.Mock(side_effect=lambda argv: seen.append(os.environ.get("CECELIA_DEV_DIR")))  # DEV-DIR-OK: the arm's isolated dir
            app_post = mock.Mock(side_effect=lambda argv: seen.append(os.environ.get("CECELIA_DEV_DIR")))  # DEV-DIR-OK: the arm's isolated dir
            with self.assertRaises(SystemExit):
                compare.post(mock.Mock(dir=str(cmp_dir), dry_run=False), synth_post, app_post)
            synth_post.assert_not_called()
            (cmp_dir / "driver" / "scores.json").write_text("{}", encoding="utf-8")
            compare.post(mock.Mock(dir=str(cmp_dir), dry_run=False), synth_post, app_post)
            syn, app = cmp["arms"]
            self.assertEqual(synth_post.call_args.args[0], [syn["root"], "--api-url", syn["apiUrl"]])
            self.assertEqual(app_post.call_args.args[0][:3], [app["root"], "--api-url", app["apiUrl"]])
            self.assertEqual(app["apiUrl"], f"http://127.0.0.1:{loopback.slot_port('backend', app['slot'])}")
            self.assertEqual(seen, [syn["devDir"], app["devDir"]])


class TestSynthRecord(unittest.TestCase):
    def _root(self, d, deferred=True, scored=True):
        root = pathlib.Path(d) / "run"
        root.mkdir()
        (root / "run.json").write_text(json.dumps({"projectUid": "Pq", "images": [{"uid": "i1", "name": "img01"}]}),
                                       encoding="utf-8")
        (root / "record.json").write_text(json.dumps({"brief": "vague", "startedAt": "2026-12-15T01:00:00",
                                                      "deferred": deferred, "sha": "abc"}), encoding="utf-8")
        (root / "record.md").write_text("# Agent run — x — scoring deferred\n\nBrief **vague**\n", encoding="utf-8")
        if scored:
            (root / "scored.json").write_text(json.dumps({
                "headline": {"images_scored": 6, "seg_f1": 0.8},
                "conclusions": {"effects": {"group_speed": {"planted": False, "expected": "none", "stated": "lower",
                                                            "outcome": "wrong", "n": 3, "nUnit": "images"}}}}),
                encoding="utf-8")
        return root

    def test_a_deferred_arm_posts_nothing_before_it_is_scored(self):
        with tempfile.TemporaryDirectory() as d:
            root = self._root(d, scored=False)
            with mock.patch.object(synth_record.run_record, "save_entry") as save, \
                    contextlib.redirect_stderr(io.StringIO()):
                self.assertEqual(synth_record.main([str(root), "--api-url", "http://127.0.0.1:8130"]), 2)
            save.assert_not_called()

    def test_a_scored_arm_posts_its_record_and_scores_to_its_own_project(self):
        with tempfile.TemporaryDirectory() as d:
            root = self._root(d)
            with mock.patch.object(synth_record.run_record, "save_entry",
                                   return_value={"entryId": "bb-1", "revised": False}) as save, \
                    contextlib.redirect_stdout(io.StringIO()):
                synth_record.main([str(root), "--api-url", "http://127.0.0.1:8130"])
            api, uid, prior, body = save.call_args.args
            self.assertEqual((api, uid, prior), ("http://127.0.0.1:8130", "Pq", None))
            self.assertIn("| group_speed | null | none | lower | wrong | 3 images |", body["content"])
            self.assertNotIn("# Agent run", body["content"])                    # the title is the entry's own
            self.assertEqual(body["agentRun"]["copyProjectUid"], "Pq")
            self.assertEqual(body["agentRun"]["images"], [{"sourceImageUid": "i1", "imageUid": "i1"}])
            rec = json.loads((root / "record.json").read_text(encoding="utf-8"))
            self.assertEqual(rec["blackboard"]["entryId"], "bb-1")              # a re-run revises it

    def test_a_deferred_arm_a_server_error_cut_off_posts_unscored(self):
        with tempfile.TemporaryDirectory() as d:
            root = self._root(d, scored=False)
            rec = json.loads((root / "record.json").read_text(encoding="utf-8"))
            (root / "record.json").write_text(json.dumps({**rec, "apiError": "API Error: 500"}), encoding="utf-8")
            out = synth_record.write(root, None, pathlib.Path(d) / "out")
            self.assertFalse(out["scored"])
            self.assertTrue(out["title"].endswith("· stopped by an API error"))

    def test_dry_run_writes_the_entry(self):
        with tempfile.TemporaryDirectory() as d:
            root = self._root(d)
            synth_record.write(root, None, pathlib.Path(d) / "out")
            self.assertIn("## Scores", (pathlib.Path(d) / "out" / "entry.md").read_text(encoding="utf-8"))


class TestAppTierOnASet(unittest.TestCase):
    def test_the_copy_keeps_the_design_attributes_only_when_asked(self):
        with tempfile.TemporaryDirectory() as d:
            projects = pathlib.Path(d)
            (projects / "SRC" / "0" / "imgA" / "raw.ome.zarr").mkdir(parents=True)
            (projects / "SRC" / "1" / "imgA").mkdir(parents=True)
            (projects / "SRC" / "1" / "imgA" / "ccid.json").write_text(json.dumps(
                {"uid": "imgA", "name": "img01", "attr": {"group": "G2", "replicate": "1"},
                 "filepath": {"default": "raw.ome.zarr", "_active": "default"}}), encoding="utf-8")

            def attr(**kw):
                info = app_project.build(projects, "SRC", ["imgA"], "Agent run x", **kw)
                p = pathlib.Path(info["projectDir"]) / "1" / info["images"][0]["imageUid"] / "ccid.json"
                return json.loads(p.read_text(encoding="utf-8"))["attr"]
            self.assertEqual(attr(), {})
            self.assertEqual(attr(attributes=True), {"group": "G2", "replicate": "1"})

    def test_the_mcp_servers_read_the_arms_instance_token(self):
        cfg = run_app.mcp_config("http://127.0.0.1:8150", "P", "", dev_dir="/tmp/cmp/arm3/setup/dev")
        for server in cfg["mcpServers"].values():
            self.assertEqual(server["env"]["CECELIA_DEV_DIR"], "/tmp/cmp/arm3/setup/dev")  # DEV-DIR-OK: an arm's isolated dir, asserted in a config dict
        self.assertNotIn("CECELIA_DEV_DIR", run_app.mcp_config("u", "P", "")["mcpServers"]["cecelia-observer"]["env"])  # DEV-DIR-OK: asserted absent

    def test_slot_port(self):
        self.assertEqual(loopback.slot_port("backend", 3), 8110)


if __name__ == "__main__":
    unittest.main()
