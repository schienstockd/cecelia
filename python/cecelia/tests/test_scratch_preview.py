"""`preview_task`, `ImageView.gate_df` and the "labels nobody drew" sign, from the scratch kernel.

`/api/preview/run` is answered by the REAL preview worker (loaded by path, as the backend launches it) on the
ridges backend, which needs no model; the reply is trimmed to the keys `api_preview_run` sends.
"""
import json
import os
import tempfile
import unittest
import unittest.mock
import urllib.error
from pathlib import Path

import numpy as np
import ome_types
import pandas as pd

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.cecelia_client import CeceliaClient, ProjectView
from cecelia.scratch import label_watch, preview
from cecelia.tests import scratch_fake_api as fake
from cecelia.tests.test_preview_worker import _WORKER, _load_worker, _ome_xml
from cecelia.utils.dim_utils import DimUtils

FULL = {"T": 2, "C": 2, "Z": 3, "Y": 60, "X": 70}
PARAMS = {"channel": 1, "filter": "sato", "sigmaMin": 1, "sigmaMax": 2, "threshold": 5.0, "minSizePx": 5}
REPLY_KEYS = ("counts", "passes", "region", "fallback2d", "hasSignal", "noSignalWhy", "runSeams", "blockSize", "layers")


def _pixels():
    """Two bright lines in channel 1, one on each side of x = 35, on every plane and frame."""
    a = np.full(tuple(FULL.values()), 10, np.uint16)
    a[:, 1, :, 30, 5:30] = 1000
    a[:, 1, :, 40, 40:65] = 1000
    return a


class _Case(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = tmp.name.replace("\\", "/")
        self.answers = {}
        ctx = fake.serve(self.root, answers=self.answers)
        url, self.seen = ctx.__enter__()
        self.addCleanup(ctx.__exit__, None, None, None)
        self.view = ProjectView(fake.PROJECT_UID, CeceliaClient(url, token=""))
        self.im = self.view.image(fake.IMAGE_UID)
        self.scratch = Path(self.root) / fake.PROJECT_UID / "scratch" / "20261215-0930-ef56"
        self.scratch.mkdir(parents=True)


class _PreviewCase(_Case):
    """The fake API with a 3-plane, 2-frame image `default` and the real worker behind the preview route."""

    def store(self, name, px):
        path = os.path.join(self.root, f"{name}.ome.zarr")
        omexml = ome_types.from_xml(_ome_xml(px.shape[0], px.shape[2], px.shape[1], *px.shape[3:]))
        du = DimUtils(omexml, use_channel_axis=True)
        du.calc_image_dimensions(list(px.shape))
        g, lv0, pchunks = zarr_utils.open_multiscales_for_writing(path, px.shape, np.uint16, du, nscales=1)
        lv0[:] = px
        zarr_utils.write_multiscale_pyramid(g, lv0, du, 1, list(pchunks))
        ome_xml_utils.save_meta_in_zarr(path, omexml=omexml)
        return path

    def setUp(self):
        super().setUp()
        os.makedirs(self.im.task_dir)
        self.im._meta = dict(self.im.meta(), imagePaths={"default": self.store("im", _pixels())})
        worker = _load_worker()
        self.addCleanup(worker._atexit_sweep)

        def run(body):   # what api_preview_run sends the worker (`preview_request`) and answers
            r = worker.preview({"type": "preview", "imPath": body["zarrPath"], "taskDir": body["taskDir"],
                                "outputValueName": body["valueName"], "region": body["region"],
                                "params": body["params"], "funName": body["funName"], "channelNames": ["CD4", "CD8"]})
            return 200, {"notPreviewed": [], **{k: r[k] for k in REPLY_KEYS if k in r}}
        self.answers["/api/preview/run"] = run

    def try_(self, bounds, params=None, **kw):
        return preview.preview_task(self.im, "segment.ridges", {**PARAMS, **(params or {})}, bounds,
                                    project=self.view, scratch_dir=self.scratch, **kw)


@unittest.skipUnless(_WORKER.is_file(), f"worker not present at {_WORKER}")
class PreviewTaskTest(_PreviewCase):

    def test_a_region_over_time_is_segmented_measured_and_shown(self):
        r = self.try_({"T": (0, 2), "Z": 1, "Y": (20, 50), "X": (0, 35)}, name="s1", measure=True)
        self.assertEqual((r["axes"], r["labels"].shape), (["T", "Z", "Y", "X"], (2, 1, 30, 35)))
        self.assertEqual(r["counts"], [1, 1])                     # the other line is outside the region
        t0, t1 = r["labels"][0, 0], r["labels"][1, 0]
        self.assertGreater(t0[30 - 20, 15], 0)                    # on the line, in region coordinates
        self.assertFalse(set(np.unique(t0[t0 > 0])) & set(np.unique(t1[t1 > 0])))   # ids unique across frames
        tab = r["table"]
        self.assertEqual(tab["centroid_t"].tolist(), [0.0, 1.0])
        np.testing.assert_allclose(tab["centroid_y"], 30, atol=0.5)                 # whole-image px
        for i, frame in enumerate((t0, t1)):
            on = frame > 0
            self.assertEqual(tab["plane_area"][i], on.sum())
            self.assertAlmostEqual(tab["mean_intensity_1"][i], _pixels()[i, 1, 1, 20:50, 0:35][on].mean(), places=2)
            self.assertEqual(tab["mean_intensity_0"][i], 10)
        self.assertEqual(tab["cut_by_region"].tolist(), [False, False])
        # shown once, over both frames, on the plane computed; the user's preview name is not used
        shown = [b for p, b in self.seen if p == "/api/viewer/scratch-layer"]
        self.assertEqual([(b["name"], b["t"], b["z"]) for b in shown], [("s1", [0, 2], [1, 2])])
        asked = [b for p, b in self.seen if p == "/api/preview/run"]
        self.assertEqual([(b["valueName"], b["region"]["t"], b["region"]["z"]) for b in asked],
                         [("scratch_s1", 0, 1), ("scratch_s1", 1, 1)])
        self.assertEqual(asked[0]["params"], PARAMS)              # nothing filled in here: the server does

    def test_the_measure_steps_smoothing_is_applied_through_z(self):
        from skimage.filters import gaussian
        px = _pixels()
        px[:, 1, 2] = 10                                          # the line stops a plane above
        self.im._meta["imagePaths"]["default"] = self.store("im2", px)
        smooth = gaussian(px[0, 1].astype(np.float32), sigma=2, preserve_range=True)[1, 20:50, 0:35]
        for params in ({"gaussianFilter": 2}, {"measureOptions": {"gaussianFilter": 2}}):
            r = self.try_({"T": 0, "Z": 1, "Y": (20, 50), "X": (0, 35)}, params, measure=True, show=False)
            self.assertAlmostEqual(r["table"]["mean_intensity_1"][0], smooth[r["labels"][0, 0] > 0].mean(), places=2)

    def test_intensities_from_an_image_the_labels_do_not_fit_are_refused(self):
        self.im._meta["imagePaths"]["drift"] = self.store("drift", _pixels()[..., :50, :])
        with self.assertRaisesRegex(ValueError, "'default'.*does not fit.*'drift'"):
            self.try_({"T": 0, "Z": 1}, {"valueName": "drift"}, measure=True)
        self.assertNotIn("/api/preview/run", [p for p, _ in self.seen])

    def test_an_object_on_the_region_edge_is_marked(self):
        tab = self.try_({"T": 0, "Z": 0, "Y": (20, 50), "X": (0, 20)}, measure=True, show=False)["table"]
        self.assertEqual(tab["cut_by_region"].tolist(), [True])
        self.assertNotIn("/api/viewer/scratch-layer", [p for p, _ in self.seen])

    def test_a_worker_still_starting_is_waited_for(self):
        real, calls = self.answers["/api/preview/run"], []

        def starting(body):
            calls.append(1)
            return (202, {"starting": True, "alive": False, "env": None, "message": "Preview worker is starting."}) \
                if len(calls) == 1 else real(body)
        self.answers["/api/preview/run"] = starting
        with unittest.mock.patch.object(preview, "_POLL_S", 0.01):
            self.assertEqual(self.try_({"T": 0, "Z": 0}, show=False)["counts"], [2])
        self.assertEqual(len(calls), 2)

    def test_the_reason_for_a_refusal_reaches_the_agent(self):
        self.answers["/api/preview/run"] = lambda body: (409, {
            "error": "Downloading cpsam_v2 (~1.2 GB) — the preview runs when it finishes.",
            "code": "weights-downloading", "jobId": "j1"})
        with self.assertRaisesRegex(RuntimeError, r"409: Downloading cpsam_v2 .* \[weights-downloading\]"):
            self.try_({"T": 0, "Z": 0})

    def test_an_app_without_the_route_says_restart(self):
        self.answers["/api/preview/run"] = lambda body: (404, {"error": "Not found: /api/preview/run"})
        with self.assertRaisesRegex(RuntimeError, "restart this Claude session"):
            self.try_({"T": 0, "Z": 0})
        self.answers["/api/preview/run"] = lambda body: (404, {"error": "Image metadata not found: x"})
        with self.assertRaisesRegex(RuntimeError, "not found: x$"):
            self.try_({"T": 0, "Z": 0})

    def test_pop_df_and_show_layer_keep_the_reason_too(self):
        self.im._meta["labelPropsNames"] = ["default"]
        for path, call in (("/api/gating/membership", lambda: self.im.pop_df("/typo")),
                           ("/api/viewer/scratch-layer", lambda: self.try_({"T": 0, "Z": 0}))):
            for error, restart in (("Population not found: /typo", False), (f"Not found: {path}", True)):
                self.answers[path] = lambda _, error=error: (404, {"error": error})
                with self.assertRaises(urllib.error.HTTPError) as cm:
                    call()
                self.assertIn(error, str(cm.exception))
                self.assertEqual("restart this Claude session" in str(cm.exception), restart)

    def test_what_it_cannot_do_is_refused_before_asking(self):
        for bounds, why in (({"T": 0, "Z": (0, 2)}, "one plane"), ({"T": 0}, "name Z"), ({"Z": 0}, "name T"),
                            ({"T": 0, "Z": 0, "X": (0, 71)}, "outside")):
            with self.assertRaisesRegex(ValueError, why):
                self.try_(bounds)
        with self.assertRaisesRegex(ValueError, "segmentation tasks"):
            preview.preview_task(self.im, "tracking.btrack", {}, {"T": 0, "Z": 0}, project=self.view,
                                 scratch_dir=self.scratch)
        self.assertNotIn("/api/preview/run", [p for p, _ in self.seen])


class GateDfTest(_Case):
    """The request `gate_df` sends and the frame it builds; the evaluation itself is Julia's
    (api/test/suite/gating_copy_own.jl)."""

    def setUp(self):
        super().setUp()
        self.im._meta = dict(self.im.meta(), labelPropsNames=["default"])
        self.bodies = []

        def evaluate(body):
            self.bodies.append(body)
            if "columns" not in body:
                return 200, {"pops": ["/qc", "/qc/T"], "needed": ["area", "mean_intensity_1"]}
            return 200, {"pops": ["/qc", "/qc/T"], "rows": 3, "membership": {"/qc": [0, 2], "/qc/T": [2]}}
        self.answers["/api/gating/evaluate-table"] = evaluate

    def test_only_what_the_gates_read_is_sent_and_the_index_is_kept(self):
        df = pd.DataFrame({"area": [5, 6, 7], "cd8": np.array([1.5, np.nan, 3], np.float32), "other": list("abc")},
                          index=[11, 12, 13])
        out = self.im.gate_df(df)
        self.assertEqual(self.bodies[1]["columns"], {"area": [5, 6, 7], "mean_intensity_1": [1.5, None, 3.0]})
        self.assertEqual(out.index.tolist(), [11, 12, 13])
        self.assertEqual({c: out[c].tolist() for c in out},
                         {"/qc": [True, False, True], "/qc/T": [False, False, True]})
        json.dumps(self.bodies, allow_nan=False)

    def test_a_missing_or_ambiguous_column_is_an_error(self):
        with self.assertRaisesRegex(ValueError, "no column 'mean_intensity_1' .channel 'CD8'"):
            self.im.gate_df(pd.DataFrame({"area": [1]}))
        self.im._meta["channelNames"] = ["CD8", "CD8"]
        with self.assertRaisesRegex(ValueError, "two channels"):
            self.im.gate_df(pd.DataFrame({"area": [1], "CD8": [1]}))
        with self.assertRaisesRegex(ValueError, "'defualt' is not a segmentation"):
            self.im.gate_df(pd.DataFrame({"area": [1]}), value_name="defualt")

    def test_the_servers_reason_is_kept(self):
        self.answers["/api/gating/evaluate-table"] = lambda b: (404, {"error": 'No cell gating on "default" of this image'})
        with self.assertRaisesRegex(ValueError, "No cell gating"):
            self.im.gate_df(pd.DataFrame({"area": [1]}))


class LabelWatchTest(unittest.TestCase):
    def unshown(self, code, written=(), ns=None, watch=None):
        w, ns = watch or label_watch.LabelWatch(), ns if ns is not None else {}
        w.before(ns)
        exec(code, ns)
        return w.unshown(ns, code, list(written))

    BLOBS = ("import numpy as np\nlab = np.zeros((40, 40), np.int32)\n"
             "for i in range(1, 5): lab[i * 8:i * 8 + 5, 5:20] = i\n")

    def test_a_label_array_counts_and_an_image_does_not(self):
        self.assertTrue(self.unshown(self.BLOBS))
        self.assertTrue(self.unshown(self.BLOBS + "r = {'labels': lab}\ndel lab"))
        self.assertFalse(self.unshown("import numpy as np\n"
                                      "im = np.random.default_rng(0).integers(0, 4000, (64, 64), dtype=np.uint16)\n"
                                      "mask = (im > 9).astype(np.uint8) * 255\ntab = np.arange(12).reshape(4, 3)"))

    def test_a_layer_drawn_or_an_existing_mask_read_does_not_count(self):
        self.assertFalse(self.unshown(self.BLOBS, [os.path.join("layers", "GD6gTu", "labels", "a.ome.zarr", "zarr.json")]))
        ns = {"im": type("Im", (), {"labels": lambda self, vn: _blobs()})()}
        self.assertFalse(self.unshown("m = im.labels('default')", ns=ns))

    def test_a_trial_that_keeps_only_its_counts_counts(self):
        w = label_watch.LabelWatch()
        ns = {"model": type("M", (), {"eval": lambda self, *a: 3})(), "img": 0}
        self.assertFalse(self.unshown("def trial(d):\n    return model.eval(img, d)", ns=ns, watch=w))   # defined, not run
        self.assertTrue(self.unshown("n = [trial(d) for d in (10, 20)]", ns=ns, watch=w))
        self.assertFalse(self.unshown("best = max(n)", ns=ns, watch=w))


def _blobs():
    ns = {}
    exec(LabelWatchTest.BLOBS, ns)
    return ns["lab"]


if __name__ == "__main__":
    unittest.main()
