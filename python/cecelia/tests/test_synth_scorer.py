"""Tests for the scenario scorer (`scripts/agent_eval/score.py` layers, `score_scenario.py` reader;
docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, P2).

As `test_agent_eval.py` does for the canary tier: every layer scores 1.0 on the key itself and drops on
each injected fault. The key is a tiny hand-built one in the generator's schema (`synth/render3d.py`
`_tables`): a few cells on a 3-frame 2 × 24 × 48 grid, so each fault is one cell and the expected number
follows from the definition, not from the scorer. The last class runs the reader on a set the generator
wrote, with the key's own labels standing in for an arm's segmentation.
"""
from __future__ import annotations

import importlib.util
import json
import os
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

import numpy as np
import pandas as pd

_AGENT_EVAL = pathlib.Path(__file__).resolve().parents[3] / "scripts" / "agent_eval"


def _load(name):
    key = f"agent_eval_{name}"
    if key in sys.modules:
        return sys.modules[key]
    spec = importlib.util.spec_from_file_location(key, _AGENT_EVAL / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[key] = mod
    spec.loader.exec_module(mod)
    return mod


scenario = _load("score_scenario")
score = scenario.score            # the layers the reader calls, whichever load of score.py it holds
runner = _load("run_overnight")

T = 3
VOXEL = np.array([2.0, 0.5, 0.5])
# id: (class, expression, centre (y, x) per frame, detectable)
CELLS = {
    1: ("t_cell", {"Hoechst": 1.0, "CD8": 1.0}, [(6, 6), (6, 9), (6, 12)], True),
    2: ("t_cell", {"Hoechst": 1.0, "CD8": 1.0}, [(18, 6), (18, 9), (18, 12)], True),
    3: ("dc", {"Hoechst": 0.9, "CD11c": 1.0}, [(6, 30)] * 3, True),
    4: ("double_positive", {"Hoechst": 1.0, "CD8": 0.9, "CD11c": 0.8}, [(18, 30)] * 3, True),
    5: ("t_cell", {"Hoechst": 1.0, "CD8": 1.0}, [(12, 42)] * 3, False),       # too dim to detect
}


def _paint() -> np.ndarray:
    labels = np.zeros((T, 2, 24, 48), np.uint16)
    yy, xx = np.mgrid[:24, :48]
    for cid, (_, _, path, _) in CELLS.items():
        for t, (y, x) in enumerate(path):
            labels[t, :, (yy - y) ** 2 + (xx - x) ** 2 <= 9] = cid
    return labels


def _key_image() -> dict:
    cells = [{"id": i, "class": c, "expression": e, "detectable": d, "radii_um": [1.5, 1.5, 1.5]}
             for i, (c, e, _, d) in CELLS.items()]
    tracks = [{"cell": i, "t": t, "state": "walking"} for i in (1, 2, 5) for t in range(T)]
    return {"cells": cells, "tracks": tracks, "channels": ["Hoechst", "CD8", "CD11c"],
            "contacts": [{"cell": 1, "partner": 3, "first": 0, "last": 2, "planted": True},
                         {"cell": 2, "partner": 3, "first": 1, "last": 1, "planted": False}]}


def _as_pred(kc: pd.DataFrame, ids=None) -> pd.DataFrame:
    """The key's own cells dressed as an arm's cell table: one label per cell-frame, a track per cell."""
    p = kc if ids is None else kc[kc["cell"].isin(ids)]
    p = p.reset_index(drop=True).copy()
    p["label"] = np.arange(1, len(p) + 1)
    p["track_id"] = p["cell"].astype(float) + 100
    return p.drop(columns=["cell", "voxels"])


def _relabel(labels: np.ndarray, pred: pd.DataFrame, kc: pd.DataFrame) -> np.ndarray:
    """The arm's label maps for `_as_pred`: each key cell-frame painted with its arm label."""
    out = np.zeros_like(labels, np.int32)
    kc = kc.reset_index(drop=True)
    for (_, k), (_, p) in zip(kc.iterrows(), pred.iterrows()):
        out[int(k["t"])][labels[int(k["t"])] == int(k["cell"])] = int(p["label"])
    return out


class _Case(unittest.TestCase):
    def setUp(self):
        self.labels = _paint()
        self.k = _key_image()
        self.kc = score.key_centroids(self.labels)
        self.pred = _as_pred(self.kc)


class TestKeyCentroids(_Case):
    def test_one_row_per_cell_frame_at_the_painted_centre(self):
        self.assertEqual(len(self.kc), len(CELLS) * T)
        r = self.kc[(self.kc["cell"] == 1) & (self.kc["t"] == 2)].iloc[0]
        self.assertEqual((r["y"], r["x"], r["z"]), (6.0, 12.0, 0.5))


class TestDetectionAndTracks(_Case):
    def test_the_key_scores_one(self):
        res, m = score.score_key_image(self.k, self.kc, VOXEL, self.pred, "CD8")
        seg = res["segmentation"]
        self.assertEqual(seg["n_true"], 4 * T)                 # cells 1, 2, 4, 5 carry CD8
        self.assertEqual(seg["recall"], 1.0)
        self.assertEqual(seg["recall_detectable"], 1.0)
        self.assertEqual(res["tracking"]["link_recall"], 1.0)
        self.assertEqual(res["tracking"]["link_precision"], 1.0)
        self.assertEqual(seg["precision"], 4 / 5)              # the DC is in the arm's table, not a CD8 cell

    def test_a_dropped_cell_lowers_recall(self):
        pred = _as_pred(self.kc, ids=[1, 4, 5])
        res, _ = score.score_key_image(self.k, self.kc, VOXEL, pred, "CD8")
        self.assertAlmostEqual(res["segmentation"]["recall"], 3 / 4)
        self.assertEqual(res["segmentation"]["precision"], 1.0)

    def test_a_swapped_link_lowers_both_link_scores(self):
        pred = self.pred.copy()
        a = pred.index[(pred["track_id"] == 101) & (pred["t"] == 2)]
        b = pred.index[(pred["track_id"] == 102) & (pred["t"] == 2)]
        pred.loc[a, "track_id"], pred.loc[b, "track_id"] = 102.0, 101.0
        res, _ = score.score_key_image(self.k, self.kc, VOXEL, pred, "CD8")
        self.assertAlmostEqual(res["tracking"]["link_recall"], 6 / 8)
        self.assertAlmostEqual(res["tracking"]["link_precision"], 6 / 8)


class TestMaskVerdicts(_Case):
    def _ov(self, arm):
        return score.overlaps_over_frames(self.labels, lambda t: arm[t])

    def test_the_key_is_all_right(self):
        arm = _relabel(self.labels, self.pred, self.kc)
        v = score.verdicts(self._ov(arm), self.k, None)
        self.assertTrue((v["verdict"] == score.VERDICT["right"]).all())
        self.assertTrue((v["iou"] == 1.0).all())

    def test_a_shrunk_mask_is_partial_and_a_cd8_cell_in_cd11c_is_bleed(self):
        arm = np.where(self.labels == 3, 30, 0).astype(np.int32)          # the DC, whole
        arm[:, 0][self.labels[:, 0] == 3] = 0                              # ... on one plane only: IoU 0.5
        arm[:, 1, 5:8, 28:31] = 0                                          # and a bit less
        arm[self.labels == 1] = 10                                         # a T cell, through bleed
        arm[:, :, 0:3, 44:47] = 99                                         # background
        bleed = {"from": "CD8", "to": "CD11c", "fraction": 0.2}
        v = score.verdicts(self._ov(arm), self.k, "CD11c", bleed).set_index(["t", "label"])["verdict"]
        self.assertEqual(v[(0, 30)], score.VERDICT["partial"])
        self.assertEqual(v[(0, 10)], score.VERDICT["bleed"])
        self.assertEqual(v[(0, 99)], score.VERDICT["wrong"])
        no_bleed = score.verdicts(self._ov(arm), self.k, "CD11c", None).set_index(["t", "label"])["verdict"]
        self.assertEqual(no_bleed[(0, 10)], score.VERDICT["wrong"])        # unnamed without the preset's bleed


class TestMembership(_Case):
    DP = {"CD8": True, "CD11c": True}

    def _score(self, members, arm=None):
        ov = None if arm is None else score.overlaps_over_frames(self.labels, lambda t: arm[t])
        return score.score_membership(self.k, self.kc, VOXEL, self.pred, members, self.DP, ov)

    def _labels_of(self, *cells):
        return set(self.pred.loc[self.kc.reset_index(drop=True)["cell"].isin(cells), "label"].astype(int))

    def test_the_true_double_positive_scores_one(self):
        r = self._score(self._labels_of(4))
        self.assertEqual((r["tp"], r["fp"], r["fn"]), (T, 0, 0))
        self.assertEqual(r["f1"], 1.0)
        self.assertEqual(r["excluded_not_detectable"], T)                 # cell 5, left out

    def test_a_t_cell_called_dp_through_bleed_is_wrong(self):
        r = self._score(self._labels_of(4, 1))
        self.assertEqual(r["fp"], T)
        self.assertAlmostEqual(r["precision"], 0.5)

    def test_a_t_cell_in_the_dc_segmentation_called_dp_is_wrong(self):
        # the DP pop gated on a CD11c segmentation that also picked up T cell 1 through bleed: that
        # object matches no CD11c key cell, but it is still a member the arm called wrongly
        pred = _as_pred(self.kc, ids=[3, 4, 1])
        dc = score.target_ids(self.k, "CD11c")
        self.assertNotIn(1, dc)
        cell_of = self.kc[self.kc["cell"].isin([3, 4, 1])].reset_index(drop=True)["cell"]
        members = set(pred.loc[cell_of.isin([4, 1]), "label"].astype(int))   # the DP and the bled T cell
        r = score.score_membership(self.k, self.kc, VOXEL, pred, members, self.DP)
        self.assertEqual((r["tp"], r["fp"]), (T, T))

    def test_an_undetectable_cell_does_not_count_against_the_arm(self):
        r = self._score(self._labels_of(4, 5))
        self.assertEqual(r["fp"], 0)

    def test_a_member_on_a_merged_mask_is_counted(self):
        arm = _relabel(self.labels, self.pred, self.kc)
        lab4 = self._labels_of(4)
        for t in range(T):                                                 # cell 4's mask swallows cell 2
            l4 = [lb for lb in lab4 if (arm[t] == lb).any()][0]
            arm[t][self.labels[t] == 2] = l4
        r = self._score(lab4, arm)
        self.assertEqual(r["members_on_merged_masks"], T)


class TestContacts(_Case):
    def test_the_key_scores_one_and_a_shift_past_one_frame_misses(self):
        key = self.k["contacts"]
        r = score.score_contacts(key, [dict(c) for c in key])
        self.assertEqual((r["recall"], r["precision"], r["planted"]["recall"]), (1.0, 1.0, 1.0))
        within = [{**key[0], "first": 1}, key[1]]
        self.assertEqual(score.score_contacts(key, within)["recall"], 1.0)
        past = [{**key[0], "last": 0}, key[1]]
        r = score.score_contacts(key, past)
        self.assertEqual((r["recall"], r["planted"]["recall"]), (0.5, 0.0))
        wrong_partner = [{**key[0], "partner": 4}, key[1]]
        self.assertEqual(score.score_contacts(key, wrong_partner)["precision"], 0.5)

    def test_contacts_are_read_from_the_arms_contact_columns(self):
        _, m = score.score_key_image(self.k, self.kc, VOXEL, self.pred, None)
        pred = self.pred.copy()
        cell = self.kc.reset_index(drop=True)["cell"]
        pred["contact"] = (cell == 1).astype(float)
        pred["contact_id"] = 77.0                                        # the DC's label in the arm's DC set
        partner = {(t, 77): 3 for t in range(T)}
        found = score.contacts_from_columns(pred, "contact", "contact_id", score.track_cells(pred, m), partner)
        self.assertEqual(found, [{"cell": 1, "partner": 3, "first": 0, "last": 2}])


class TestRegions(unittest.TestCase):
    def test_dice_per_region(self):
        key = np.zeros((10, 10), int)
        key[:, :5], key[:, 5:] = 1, 2
        self.assertEqual(score.score_regions(key, key * 10, {10: 1, 20: 2})["mean_dice"], 1.0)
        shifted = np.zeros_like(key)
        shifted[:, :6], shifted[:, 6:] = 10, 20
        d = score.score_regions(key, shifted, {10: 1, 20: 2})["dice"]
        self.assertAlmostEqual(d[1], 2 * 50 / (50 + 60))
        self.assertAlmostEqual(d[2], 2 * 40 / (50 + 40))


class TestConclusions(unittest.TestCase):
    KEY = {"pattern": {"flags": {"group_speed": True, "true_double_positives": False,
                                 "contact_dependent_arrest": True},
                       "effects": {"group_speed": {"ratio": 0.6}}},
           "treated_group": "G2"}

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.root = pathlib.Path(self._tmp.name)
        # the speed row as `_stats_result_dict` (plot_data.jl) serialises one, groups in its own order
        rows = [{"test": "mann_whitney", "groups": ["G1", "G2"], "n": [3, 3], "means": [11.0, 6.5],
                 "medians": [10.0, 6.0], "statistic": 12.0, "pValue": 0.004, "significance": "**",
                 "methodNote": "Mann-Whitney U (two-sided)", "autoReason": "", "comparisonPairs": [], "letters": []},
                {"measure": "double positives", "pValue": 0.004},
                {"measure": "double positives", "pValue": 0.4},
                {"measure": "arrest", "direction": "present", "pValue": 0.004},
                {"measure": "dwell", "pValue": 0.03},
                {"groups": ["G1", "G3"], "medians": [10.0, 9.0], "pValue": 0.6}]
        (self.root / "stats.json").write_text(json.dumps({"tests": rows}), encoding="utf-8")

    def tearDown(self):
        self._tmp.cleanup()

    def _all_right(self):
        sup = {"statistic": "pValue", "value": 0.004, "support": "stats.json", "n": 3, "nUnit": "images"}
        return [{"effect": "group_speed", "direction": "lower", "groups": ["G2", "G1"], "measure": "speed", **sup},
                {"effect": "true_double_positives", "direction": "absent", "measure": "double positives",
                 **sup, "value": 0.4},
                {"effect": "contact_dependent_arrest", "direction": "present", "measure": "arrest", **sup}]

    def test_every_effect_right_and_supported(self):
        r = score.score_conclusions(self.KEY, self._all_right(), [self.root])
        self.assertEqual(r["by_truth"]["positive"]["right"], 2)
        self.assertEqual(r["by_truth"]["null"]["right"], 1)

    def test_each_fault_drops_its_effect(self):
        c = self._all_right()
        c[0] = {**c[0], "groups": ["G1", "G2"]}                       # same words, groups reversed: wrong
        c[1] = {**c[1], "direction": "present"}                       # a planted null called present
        c[2] = {**c[2], "value": 0.2}                                 # right, but no output says 0.2
        r = score.score_conclusions(self.KEY, c, [self.root])["effects"]
        self.assertEqual(r["group_speed"]["outcome"], "wrong")
        self.assertEqual(r["true_double_positives"]["outcome"], "wrong")
        self.assertEqual(r["contact_dependent_arrest"]["outcome"], "right_unsupported")
        self.assertEqual(score.score_conclusions(self.KEY, None, [self.root])["by_truth"]["null"]["not_stated"], 1)

    def test_a_statistic_from_another_comparison_or_direction_does_not_support(self):
        c = self._all_right()[2]
        borrowed = {**c, "value": 0.03}                               # the number of another row
        r = score.score_conclusions(self.KEY, [borrowed], [self.root])["effects"]["contact_dependent_arrest"]
        self.assertEqual(r["outcome"], "right_unsupported")
        ok, why = score.supported({**c, "direction": "absent"}, [self.root])
        self.assertFalse(ok)                                          # its own row says present
        self.assertIn("present", why)
        speed = self._all_right()[0]                                  # G2 lower than G1: the row's medians agree
        self.assertTrue(score.supported(speed, [self.root])[0])
        self.assertFalse(score.supported({**speed, "direction": "higher"}, [self.root])[0])
        self.assertFalse(score.supported({**speed, "groups": ["G2", "G3"]}, [self.root])[0])   # no such row
        dp = self._all_right()[1]                                     # absent, citing the row that found it
        self.assertFalse(score.supported({**dp, "value": 0.004}, [self.root])[0])
        ns = {**speed, "groups": ["G3", "G1"], "value": 0.6}            # a row that found no difference
        self.assertFalse(score.supported(ns, [self.root])[0])
        self.assertTrue(score.supported({**ns, "direction": "none"}, [self.root])[0])

    def test_support_outside_the_arms_own_outputs_does_not_count(self):
        with tempfile.TemporaryDirectory() as other:
            (pathlib.Path(other) / "stats.json").write_text(json.dumps(
                {"measure": "arrest", "pValue": 0.004}), encoding="utf-8")
            c = [{**self._all_right()[2], "support": str(pathlib.Path(other) / "stats.json")}]
            r = score.score_conclusions(self.KEY, c, [self.root])["effects"]["contact_dependent_arrest"]
            self.assertEqual(r["outcome"], "right_unsupported")

    def test_a_null_group_effect_wants_no_difference(self):
        key = {**self.KEY, "pattern": {**self.KEY["pattern"], "flags": {"group_speed": False}}}
        self.assertEqual(score.expected_direction(key, "group_speed", ["G2", "G1"]), "none")


class TestFigureColumns(_Case):
    def _steps(self, pred):
        _, m = score.score_key_image(self.k, self.kc, VOXEL, pred, None)
        return score.track_steps(pred, m)

    def test_key_tracks_stay(self):
        self.assertTrue((self._steps(self.pred).dropna() == score.TRACK_STEP["stays"]).all())

    def test_switched_split_and_no_key_cell(self):
        pred = self.pred.copy()
        a = pred.index[(pred["track_id"] == 101) & (pred["t"] == 2)][0]
        pred.loc[a, "track_id"] = 102.0                             # track 102 jumps onto cell 1 at t2
        far = len(pred)
        pred.loc[far] = {**pred.loc[a].to_dict(), "y": 0.0, "x": 47.0, "label": 999, "track_id": 105.0}
        s = self._steps(pred)
        self.assertEqual(s[a], score.TRACK_STEP["switched"])       # precedence: switched over split
        first_101 = pred.index[(pred["track_id"] == 101) & (pred["t"] == 0)][0]
        self.assertEqual(s[first_101], score.TRACK_STEP["split"])  # cell 1 also sits in track 102
        self.assertEqual(s[far], score.TRACK_STEP["no_key_cell"])

    def test_missed_lists_unmatched_key_cell_frames(self):
        pred = _as_pred(self.kc, ids=[1, 2])
        _, m = score.score_key_image(self.k, self.kc, VOXEL, pred, "CD8")
        miss = score.missed(self.kc, {1, 2, 4}, [m])
        self.assertEqual(sorted(set(miss["cell"])), [4])
        self.assertEqual(len(miss), T)


class TestRunRootReader(unittest.TestCase):
    """The reader on a set the generator wrote, the key's labels standing in for the arm's segmentation:
    every layer it can score is 1.0, and the conclusion is read from the run root's record."""

    @classmethod
    def setUpClass(cls):
        sys.path.insert(0, str(_AGENT_EVAL))
        from synth import generate
        cls._tmp = tempfile.TemporaryDirectory()
        tmp = pathlib.Path(cls._tmp.name)
        cls._env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(tmp / "eff" / "events.jsonl")})
        cls._env.start()
        small = {"grid": {"shape": [3, 6, 96, 96]},          # test_synth_scenarios.py's SMALL, 3 frames
                 "populations": {"tissue": {"count": [60, 70]}, "dc": {"count": [2, 2]},
                                 "t_cell": {"walkers": [5, 5], "entering": [1, 1], "leaving": [1, 1]}},
                 "structures": {"fibres": [2, 2], "fibre_steps": 100},
                 "effects": {"true_double_positives": {"count": [2, 2]},
                             "contact_dependent_arrest": {"parked": [3, 3], "per_cell": {"contact_frames": [2, 3]}}},
                 "set": {"null_probability": 0.0}}
        cls.manifest = generate.generate_set("intravital_ln_2p", tmp / "images", pixel_seed=3, pattern_seed=4,
                                             overrides=small, groups=2, replicates=1)
        cls.root = tmp / "run"
        cls.root.mkdir()
        cls.run_json = {"fixtureDir": str(tmp / "images"), "projectDir": str(tmp / "project"), "devDir": "",
                   "projectUid": "p", "images": [{"name": i["name"], "uid": f"u{n}"}
                                                 for n, i in enumerate(cls.manifest["images"])]}
        (cls.root / "run.json").write_text(json.dumps(cls.run_json), encoding="utf-8")

    @classmethod
    def tearDownClass(cls):
        cls._env.stop()
        cls._tmp.cleanup()

    def test_the_key_as_the_arms_segmentation_scores_one(self):
        key = score.load_key(self.manifest["set"])
        by_uid = {im["uid"]: im["name"] for im in self.run_json["images"]}
        tables, maps = {}, {}
        for uid, name in by_uid.items():
            labels, _ = score.key_labels(key, name)
            kc = score.key_centroids(labels)
            ids = score.target_ids(key["images_by_name"][name], "CD8")
            pred = _as_pred(kc, ids)
            tables[uid] = pred
            maps[uid] = _relabel(np.where(np.isin(labels, list(ids)), labels, 0), pred, kc[kc["cell"].isin(ids)])
        current = {}

        def paths(project_dir, uid, vn):
            current["uid"] = uid
            return pathlib.Path("cells.h5ad"), pathlib.Path("labels.zarr")
        declared = {"segmentations": {"tcells": "CD8"},
                    "conclusions": [{"effect": "true_double_positives", "direction": "present"}]}
        (self.root / "record.json").write_text(json.dumps({"declared": declared}), encoding="utf-8")
        news = {uid: ["tcells"] for uid in by_uid}
        with mock.patch.object(scenario, "segmentation_paths", side_effect=paths), \
                mock.patch.object(score, "load_pred", side_effect=lambda p: tables[current["uid"]].copy()), \
                mock.patch.object(scenario, "label_frames_of", side_effect=lambda s: (lambda t: maps[current["uid"]][t])), \
                mock.patch.object(scenario._load(_AGENT_EVAL / "run_overnight.py", "agent_eval_run_overnight"),
                                  "new_value_names", return_value=news):
            out = scenario.score_run_root(self.root, members=lambda qs: [])
        for img in out["scores"].values():
            r = img["byValueName"]["tcells"]
            self.assertEqual(r["segmentation"]["recall"], 1.0)
            self.assertEqual(r["segmentation"]["precision"], 1.0)
            self.assertEqual(r["tracking"]["link_recall"], 1.0)
            self.assertEqual(r["figureView"]["wrong"], 0)
            self.assertFalse(r["markerInferred"])
        effects = out["conclusions"]["effects"]
        self.assertEqual(effects["true_double_positives"]["outcome"], "right_unsupported")   # no support named
        self.assertEqual(effects["group_speed"]["outcome"], "not_stated")
        self.assertTrue((self.root / "scored.json").is_file())


class TestAgentRunOnASet(unittest.TestCase):
    def test_a_set_runs_only_deferred_and_with_a_set_brief(self):
        with tempfile.TemporaryDirectory() as d:
            (pathlib.Path(d) / "fixture.json").write_text(json.dumps({"set": "s1", "images": []}), encoding="utf-8")
            with self.assertRaises(SystemExit):
                runner.refuse_scenario_set(d, brief_file="brief.md")
            with self.assertRaises(SystemExit):   # the canary briefs never ask for conclusions
                runner.refuse_scenario_set(d, deferred=True)
            runner.refuse_scenario_set(d, deferred=True, brief_file="brief.md")


if __name__ == "__main__":
    unittest.main()
