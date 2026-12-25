"""RESULT-REVIEW: result-c5986830

The drift Methods sentence said shifts were smoothed across planes on a 2-plane stack, where the
coupling does not run. It needs 3 planes, and the sentence has to say so.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import json
import unittest
from pathlib import Path

import numpy as np

import cecelia.utils.correction_utils as cu
from cecelia.tests.test_drift_estimate import _shear_movie

_SPEC = Path(__file__).resolve().parents[3] / 'app/src/tasks/cleanupImages/drift_correct.json'


def _fragment(key):
    """The Methods fragment shown for `key` above 0."""
    parts = json.loads(_SPEC.read_text(encoding='utf-8'))['methodsText']
    return next(p['text'] for p in parts
                if isinstance(p, dict) and p['showIf'].get(key) == {'above': 0})


class DriftPlaneCouplingTest(unittest.TestCase):
    def test_the_sentence_states_the_stacks_it_applies_to(self):
        for n_z, coupled in ((2, False), (3, True)):
            with self.subTest(n_z=n_z):
                arr, du, _ = _shear_movie(n_t=4, n_z=n_z)
                plain, smoothed = (cu.estimate_drift(arr, 0, du, per_plane=True, z_smoothness=z).positions
                                   for z in (0.0, 1.0))
                self.assertEqual(bool(np.abs(plain - smoothed).max() > 0.5), coupled)
        self.assertIn('stacks of 3 or more', _fragment('driftZSmoothness'))


if __name__ == '__main__':
    unittest.main()
