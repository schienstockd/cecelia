"""Acceptance tests for the layered scenario generator (`scripts/agent_eval/synth/`,
docs/todo/SYNTHETIC_SCENARIOS_PLAN.md, Decision 7).

The key is checked against its own pixels on a small generated set: every object one connected component,
no label covering another cell's nucleus, every planted contact touching in every frame it claims, track
coordinates within 0.5 µm of the label centroids. Then the key's schema, the null patterns, blinding (what
an arm can see), the vault, and that a set whose key disagrees with its pixels leaves nothing behind.
Sets are generated into temp dirs (the vault too, through CECELIA_EFFECTIVENESS_LOG); no image is committed.
"""
from __future__ import annotations

import contextlib
import io
import json
import os
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

import numpy as np
from scipy import ndimage as ndi

_AGENT_EVAL = pathlib.Path(__file__).resolve().parents[3] / "scripts" / "agent_eval"
sys.path.insert(0, str(_AGENT_EVAL))

from synth import GENERATOR_VERSION, checks, generate, morphology  # noqa: E402
from synth.preset import draw_pattern, load_preset  # noqa: E402

from cecelia.effectiveness.state import scenario_vault_dir, state_dir  # noqa: E402

# The intravital preset shrunk to a few seconds: same layers, same effects, fewer and smaller everything.
SMALL = {
    "grid": {"shape": [5, 6, 96, 96]},
    "populations": {"tissue": {"count": [60, 70]}, "dc": {"count": [2, 2]},
                    "t_cell": {"walkers": [5, 5], "entering": [1, 1], "leaving": [1, 1]}},
    "structures": {"fibres": [2, 2], "fibre_steps": 100},
    "effects": {"true_double_positives": {"count": [2, 2]},
                "contact_dependent_arrest": {"parked": [3, 3], "per_cell": {"contact_frames": [2, 4]}}},
}


def _small(null_probability: float) -> dict:
    return {**SMALL, "set": {"null_probability": null_probability}}


def _load_key(vault: pathlib.Path, set_id: str):
    with open(vault / set_id / "key.json", encoding="utf-8") as f:
        key = json.load(f)
    images = []
    for im in key["images"]:
        with open(vault / set_id / im["key"], encoding="utf-8") as f:
            k = json.load(f)
        # Read every array now and close the file: an open NpzFile holds a handle, and Windows then
        # cannot delete the temp vault in tearDownClass.
        with np.load(vault / set_id / im["labels"]) as npz:
            arrays = {name: npz[name] for name in npz.files}
        images.append((im, k, arrays))
    return key, images


class _SetCase(unittest.TestCase):
    """One small set per class, generated once into a temp dir whose vault is the default one."""
    null_probability = 0.0
    preset = "intravital_ln_2p"
    overrides = staticmethod(_small)

    @classmethod
    def setUpClass(cls):
        cls._tmp = tempfile.TemporaryDirectory()
        tmp = pathlib.Path(cls._tmp.name)
        cls._env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(tmp / "eff" / "events.jsonl")})
        cls._env.start()
        cls.out = tmp / "images"
        cls.manifest = generate.generate_set(cls.preset, cls.out, pixel_seed=11, pattern_seed=5,
                                             overrides=cls.overrides(cls.null_probability),
                                             groups=2, replicates=1)
        cls.vault = scenario_vault_dir()
        cls.key, cls.images = _load_key(cls.vault, cls.manifest["set"])

    @classmethod
    def tearDownClass(cls):
        cls._env.stop()
        cls._tmp.cleanup()

    def _maps(self, arrays):
        labels = arrays["labels"] if arrays["labels"].ndim == 4 else arrays["labels"][:, None]
        return labels, (arrays["nuclei"] if "nuclei" in arrays else None)


class TestKeyAgainstPixels(_SetCase):
    """Decision 7, on a set where every effect is planted."""

    def test_every_object_is_one_component(self):
        for _, _, arrays in self.images:
            self.assertEqual(checks.split_objects(self._maps(arrays)[0]), [])

    def test_no_label_covers_another_nucleus(self):
        for _, _, arrays in self.images:
            labels, nuclei = self._maps(arrays)
            self.assertEqual(checks.covered_nuclei(labels, nuclei), [])

    def test_planted_contacts_touch_in_every_frame(self):
        n = 0
        for _, k, arrays in self.images:
            labels, _ = self._maps(arrays)
            self.assertEqual(checks.contacts_not_touching(labels, k["planted_contacts"]), [])
            n += len(k["planted_contacts"])
            for p in k["planted_contacts"]:      # the pixel-read contact table carries each planted one
                runs = [c for c in k["contacts"] if (c["cell"], c["partner"]) == (p["cell"], p["partner"])]
                self.assertTrue(any(c["planted"] and c["first"] <= p["first"] and c["last"] >= p["last"]
                                    for c in runs), p)
        self.assertGreater(n, 0, "the set plants no contact: the check above checked nothing")

    def test_tracks_sit_on_label_centroids(self):
        for _, k, arrays in self.images:
            labels, _ = self._maps(arrays)
            self.assertEqual(checks.track_offsets(labels, k["tracks"], k["voxel_size_um"]), [])
            self.assertTrue(any(not r["clipped"] for r in k["tracks"]))


class TestKeySchema(_SetCase):
    def test_set_key(self):
        k = self.key
        self.assertEqual(k["generator_version"], GENERATOR_VERSION)
        self.assertEqual(len(k["preset"]["sha256"]), 64)
        self.assertEqual(k["pixel_seed"], 11)
        effects = set(load_preset(self.preset)["effects"])
        self.assertEqual(set(k["null_pattern"]), effects)        # one named flag per declared effect
        self.assertIn(k["treated_group"], {"G1", "G2"})
        for row in k["drawn"]:
            self.assertEqual(set(row), {"name", "value", "range", "unit", "source"})
            lo, hi = row["range"]
            self.assertTrue(lo <= row["value"] <= hi, row)
        self.assertIn("effects.group_speed.ratio", {r["name"] for r in k["drawn"]})
        self.assertIn("optics.photons", {r["name"] for r in k["drawn"]})
        self.assertEqual({r["unit"] for r in k["drawn"] if r["name"] == "dynamics.walker_speed_um_per_min"},
                         {"µm/min"})

    def test_image_checksums_and_units(self):
        for im, k, arrays in self.images:
            self.assertEqual(generate._sha256(self.out / im["tif"]), im["sha256"])
            self.assertEqual(k["image_sha256"], im["sha256"])
            self.assertIn("units", k)
            self.assertEqual(len(k["voxel_size_um"]), 3)
            np.testing.assert_allclose(arrays["voxel_size_um"], k["voxel_size_um"])   # units in the npz too
            self.assertEqual(float(arrays["frame_interval_s"]), k["frame_interval_s"])
            self.assertEqual(str(arrays["axes"]), "TZYX")

    def test_cells_contacts_tracks(self):
        _, k, _ = self.images[0]
        for c in k["cells"]:
            self.assertIsInstance(c["detectable"], bool)
            self.assertEqual(set(c["detectable_by_channel"]), {ch for ch, e in c["expression"].items() if e > 0})
        for c in k["contacts"]:
            self.assertEqual(set(c), {"cell", "partner", "first", "last", "frames", "duration_s", "planted"})
            self.assertEqual(c["duration_s"], c["frames"] * k["frame_interval_s"])
        self.assertEqual(len(k["drift_um"]), k["shape"][0])
        self.assertTrue(np.any(np.abs(np.asarray(k["drift_um"])) > 0))           # drift
        for ch, f in k["bleach"].items():                                       # bleaching
            self.assertTrue(np.all(np.diff(f) <= 0) and f[-1] < 1, ch)
        movers = [c for _, k2, _ in self.images for c in k2["cells"] if c["motility"] == "walker"]
        self.assertTrue(any(c["enters"] or c["leaves"] for c in movers))        # tracks enter or leave

    def test_planted_effects_are_in_the_pixels(self):
        classes = {c["class"] for _, k, _ in self.images for c in k["cells"]}
        self.assertIn("double_positive", classes)
        scaled = {im["group"]: any(c["group_scaled"] for c in k["cells"]) for im, k, _ in self.images}
        self.assertEqual(scaled, {g: g == self.key["treated_group"] for g in scaled})


class TestPlantedNulls(_SetCase):
    null_probability = 1.0

    def test_every_effect_is_null(self):
        self.assertTrue(all(self.key["null_pattern"].values()))
        for _, k, _ in self.images:
            self.assertNotIn("double_positive", {c["class"] for c in k["cells"]})
            self.assertEqual(k["planted_contacts"], [])
            self.assertFalse(any(c["group_scaled"] for c in k["cells"]))

    def test_parked_cells_park_away_from_dcs(self):
        for _, k, _ in self.images:
            arrested = {(r["cell"], r["t"]) for r in k["tracks"] if r["state"] == "arrested"}
            self.assertTrue(arrested)
            for c in k["contacts"]:
                self.assertFalse(any((c["cell"], t) in arrested for t in range(c["first"], c["last"] + 1)), c)


class TestBlinding(_SetCase):
    """What an arm can see: the images, `set.json`, `fixture.json`. Neutral names, no answers."""

    def test_public_files_carry_no_answer(self):
        names = sorted(p.name for p in self.out.iterdir())
        self.assertEqual(names, ["fixture.json", "img01.ome.tif", "img02.ome.tif", "set.json"])
        text = (self.out / "set.json").read_text(encoding="utf-8") + (self.out / "fixture.json").read_text(encoding="utf-8")
        for secret in ["intravital", "seed", "null", "pattern", "drawn", "treated", "double_positive",
                       "contact_dependent", "group_speed", *self.key["preset"]["sha256"][:12].split()]:
            self.assertNotIn(secret, text)

    def test_cli_prints_no_answer(self):
        buf = io.StringIO()
        sys.path.insert(0, str(_AGENT_EVAL))
        import scenario
        with tempfile.TemporaryDirectory() as d, contextlib.redirect_stdout(buf), \
                mock.patch.object(generate, "load_preset", lambda n, o=None: load_preset(n, _small(0.0))):
            scenario.main(["--preset", "intravital_ln_2p", "--out", d, "--groups", "1", "--replicates", "1"])
        out = json.loads(buf.getvalue())
        self.assertEqual(set(out), {"out", "set", "images"})

    def test_agent_run_refuses_a_scenario_set_unless_deferred(self):
        """An agent run on a set scored at its own end would print and record the planted answer before the
        comparison's other arms are in (Decision 4): refused, before any setup or spend, unless deferred."""
        import importlib.util
        runner = sys.modules.get("agent_eval_run_overnight")   # the instance the scorer's loads share
        if runner is None:
            spec = importlib.util.spec_from_file_location("agent_eval_run_overnight", _AGENT_EVAL / "run_overnight.py")
            runner = importlib.util.module_from_spec(spec)
            sys.modules[spec.name] = runner
            spec.loader.exec_module(runner)
        args = mock.Mock(fixture=str(self.out), root=str(self.out / "never"), defer_scoring=False)
        with mock.patch.object(runner.setup, "main") as setup_main, self.assertRaises(SystemExit):
            runner.run(args)
        setup_main.assert_not_called()

    def test_vault_is_beside_the_state_dir_and_holds_no_tiff_or_zarr(self):
        self.assertEqual(scenario_vault_dir(), state_dir() / "scenarios")
        self.assertTrue((self.vault / self.manifest["set"] / "key.json").is_file())
        # segment.importLabels reads any TIFF or zarr path an agent names
        found = [p.name for p in (self.vault / self.manifest["set"]).iterdir()
                 if p.suffix in (".tif", ".tiff", ".zarr") or p.name.endswith(".ome.tif")]
        self.assertEqual(found, [])


class TestPatternAndDeterminism(unittest.TestCase):
    def test_pattern_is_shared_and_pixels_are_fresh(self):
        with tempfile.TemporaryDirectory() as d:
            vault = pathlib.Path(d) / "vault"
            a = generate.generate_set("intravital_ln_2p", pathlib.Path(d) / "a", pixel_seed=1, vault=vault,
                                      overrides=_small(0.5), groups=1, replicates=1)
            b = generate.generate_set("intravital_ln_2p", pathlib.Path(d) / "b", pixel_seed=2, vault=vault,
                                      overrides=_small(0.5), groups=1, replicates=1, pattern_from=a["set"])
            ka, kb = (_load_key(vault, m["set"])[0] for m in (a, b))
            self.assertEqual(ka["pattern"], kb["pattern"])
            self.assertNotEqual(ka["images"][0]["sha256"], kb["images"][0]["sha256"])

    def test_pattern_from_refuses_another_design(self):
        """Arms of one comparison share the design: with fewer groups the key would name a treated group
        whose images were never scaled, and with fewer replicates an arm would be scored at another n."""
        with tempfile.TemporaryDirectory() as d:
            vault = pathlib.Path(d) / "vault"
            a = generate.generate_set("intravital_ln_2p", pathlib.Path(d) / "a", pixel_seed=1, vault=vault,
                                      overrides=_small(0.0), groups=2, replicates=1)
            for design in ({"groups": 1, "replicates": 1}, {"groups": 2, "replicates": 2}):
                with self.assertRaises(ValueError):
                    generate.generate_set("intravital_ln_2p", pathlib.Path(d) / "b", vault=vault,
                                          overrides=_small(0.0), pattern_from=a["set"], **design)

    def test_same_seeds_same_pixels(self):
        p = load_preset("intravital_ln_2p", _small(0.0))
        pat = draw_pattern(p, 3)
        vals, _ = generate.draw_values(p, np.random.default_rng(4))
        r1, _, _ = generate._image(p, vals, pat, True, 9)
        r2, _, _ = generate._image(p, vals, pat, True, 9)
        r3, _, _ = generate._image(p, vals, pat, True, 10)
        np.testing.assert_array_equal(r1["image"], r2["image"])
        self.assertFalse(np.array_equal(r1["image"], r3["image"]))
        self.assertEqual(draw_pattern(p, 3), pat)

    def test_disagreeing_key_leaves_nothing(self):
        with tempfile.TemporaryDirectory() as d:
            vault, out = pathlib.Path(d) / "vault", pathlib.Path(d) / "out"
            bad = {"split_objects": [{"t": 0, "id": 1, "components": 2}]}
            with mock.patch.object(generate, "violations", lambda res, vox: bad), \
                    self.assertRaises(generate.KeyDisagrees):
                generate.generate_set("intravital_ln_2p", out, pixel_seed=1, vault=vault,
                                      overrides=_small(0.0), groups=1, replicates=1)
            self.assertEqual(list(vault.iterdir()), [])
            self.assertEqual(list(out.glob("*.tif")), [])


class TestMigrationPreset(_SetCase):
    preset = "migration_2d"
    overrides = staticmethod(lambda p: {"grid": {"size_px": 64, "n_frames": 18},
                                        "populations": {"cells": {"count": [4, 4]}},
                                        "dynamics": {"min_dwell_frames": 5}, "set": {"null_probability": p}})

    def test_key_against_pixels(self):
        for _, k, arrays in self.images:
            labels, _ = self._maps(arrays)
            self.assertEqual(str(arrays["axes"]), "TYX")
            np.testing.assert_allclose(arrays["voxel_size_um"], [0.8, 0.8])
            self.assertEqual(checks.split_objects(labels), [])
            rows = [{**r, "z_um": 0.0} for r in k["tracks"]]
            self.assertEqual(checks.track_offsets(labels, rows, [1.0, *k["voxel_size_um"]]), [])
            self.assertEqual({r["state"] for r in k["tracks"]}, {"migrating", "arrested"})


class TestChecksCatchBugs(unittest.TestCase):
    """Each check fails on the bug it exists for (the prototype's review findings)."""

    def test_split_object(self):
        lab = np.zeros((1, 1, 10, 10), np.uint16)
        lab[0, 0, 1:3, 1:3] = lab[0, 0, 6:8, 6:8] = 1
        self.assertEqual(checks.split_objects(lab), [{"t": 0, "id": 1, "components": 2}])

    def test_covered_nucleus(self):
        lab = np.zeros((1, 1, 10, 10), np.uint16)
        nuc = lab.copy()
        nuc[0, 0, 4:6, 4:6] = 1
        lab[0, 0, 3:7, 3:7] = 1
        lab[0, 0, 4, 4:7] = 2                       # a mover painted over cell 1's nucleus
        self.assertEqual(checks.covered_nuclei(lab, nuc)[0]["covered_by"], 2)

    def test_contact_gap(self):
        lab = np.zeros((2, 1, 10, 12), np.uint16)
        lab[:, 0, 2:6, 1:4] = 1
        lab[0, 0, 2:6, 5:8] = 2                     # one voxel between: touching
        lab[1, 0, 2:6, 6:9] = 2                     # two voxels between: not
        bad = checks.contacts_not_touching(lab, [{"cell": 2, "partner": 1, "first": 0, "last": 1, "planted": True}])
        self.assertEqual([b["t"] for b in bad], [1])

    def test_track_offset(self):
        lab = np.zeros((1, 1, 10, 10), np.uint16)
        lab[0, 0, 4:7, 4:7] = 1                     # centroid (0, 5, 5) voxels = (0, 2.5, 2.5) µm
        row = {"cell": 1, "t": 0, "z_um": 0.0, "y_um": 2.5, "x_um": 2.5, "clipped": False}
        self.assertEqual(checks.track_offsets(lab, [row], [1, 0.5, 0.5]), [])
        self.assertEqual(len(checks.track_offsets(lab, [{**row, "x_um": 3.5}], [1, 0.5, 0.5])), 1)

    def test_steep_process_stays_whole_on_a_coarse_z_grid(self):
        """A DC process running steeply in z is one piece BEFORE any clean-up, on a 2 µm z grid."""
        cell = morphology.Cell(id=1, cls="dc", shape="dendritic", radii_um=np.array([3.0, 4.0, 4.0]),
                               nucleus_scale=(0.75, 0.62), expr={}, motility="static",
                               path=np.zeros((1, 3)),
                               processes=[np.array([7.0, 6.0, 9.0]), np.array([-6.0, -9.0, 4.0])])
        _, body, _ = morphology.masks(cell, np.array([14.0, 12.0, 12.0]), [2.0, 0.5, 0.5], (16, 64, 64))
        self.assertEqual(ndi.label(body)[1], 1)

    def test_objects_in_plane_reach_the_neighbouring_planes(self):
        nuc = np.zeros((1, 5, 4, 4), np.uint16)
        nuc[0, 1, 0, 0], nuc[0, 2, 1, 1], nuc[0, 4, 2, 2] = 1, 2, 3
        self.assertEqual(checks.objects_in_plane(nuc, 0, 2), {1, 2})
        self.assertEqual(checks.objects_in_plane(nuc, 0, 2, reach=0), {2})


if __name__ == "__main__":
    unittest.main()
