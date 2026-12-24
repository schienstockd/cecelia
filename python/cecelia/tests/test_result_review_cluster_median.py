"""RESULT-REVIEW: result-e0852d93

*Normalise to median* on a measure with a negative median flips it, so the top-percentile cap falls on the
other end. The Methods sentence of a run with the setting on must therefore name the step."""
import json
import unittest
from pathlib import Path

import numpy as np

from cecelia.utils.clustering_utils import normalise_per_channel

_SPEC = Path(__file__).resolve().parents[3] / "app" / "src" / "tasks" / "clustPops" / "cluster.json"


class TestNegativeMedian(unittest.TestCase):
    def test_the_measure_is_flipped(self):
        import anndata as ad
        X = -np.arange(1.0, 102.0)[:, None]                       # −1 … −101, median −51
        off, on = ad.AnnData(X.copy()), ad.AnnData(X.copy())
        normalise_per_channel(off, percentile=90)
        normalise_per_channel(on, percentile=90, to_median=True)
        self.assertEqual((off.X[0, 0], off.X[-1, 0]), (1.0, 0.0))
        self.assertEqual((on.X[0, 0], on.X[-1, 0]), (0.0, 1.0))
        self.assertGreater(np.abs(on.X - (1 - off.X)).max(), .05)  # and not only mirrored: the cap moved

    @unittest.skipUnless(_SPEC.is_file(), "the app is not here")
    def test_the_sentence_names_the_step(self):
        parts = json.loads(_SPEC.read_text(encoding="utf-8"))["methodsText"]
        named = [p for p in parts if isinstance(p, dict) and p["showIf"].get("normaliseToMedian") is True]
        self.assertEqual(len(named), 1)
        self.assertIn("divided by its median", named[0]["text"])


if __name__ == "__main__":
    unittest.main()
