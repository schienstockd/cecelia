"""RESULT-REVIEW: result-9bcee8a1

The drift Methods sentence stated a 4σ+1 frame window for every run. The window is never under 5 frames,
a movie (or a stretch between two jumps) shorter than the window uses its own length, and one under 5
frames is not smoothed. The sentence has to say so.

Part of the Python (analysis-env) suite — run with `pixi run test-py`.
"""
import json
import unittest
from pathlib import Path

import numpy as np

import cecelia.utils.correction_utils as cu

_SPEC = Path(__file__).resolve().parents[3] / 'app/src/tasks/cleanupImages/drift_correct.json'


def _fragment(key):
    """The Methods fragment shown for `key` above 0."""
    parts = json.loads(_SPEC.read_text(encoding='utf-8'))['methodsText']
    return next(p['text'] for p in parts
                if isinstance(p, dict) and p['showIf'].get(key) == {'above': 0})


def _parabola_at_centre(window):
    half = len(window) // 2
    return np.polyfit(np.arange(-half, half + 1), window, 2)[-1]


class DriftSmoothingWindowTest(unittest.TestCase):
    def test_the_sentence_states_the_window_that_ran(self):
        rng = np.random.default_rng(0)
        text = _fragment('driftSmoothSigma')

        short = rng.normal(0, 0.3, (4, 2))
        np.testing.assert_array_equal(cu._smooth_positions(short, 6), short)
        self.assertIn('under 5 frames were not smoothed', text)

        # 12 frames at sigma 6: the longest odd window that fits, 11, not 25
        movie = rng.normal(0, 0.3, (12, 2))
        np.testing.assert_allclose(cu._smooth_positions(movie, 6)[5], _parabola_at_centre(movie[:11]))
        self.assertIn('used their own length', text)

        # sigma 0.5: 4 * 0.5 + 1 = 3, but 5 frames
        movie = rng.normal(0, 0.3, (20, 2))
        np.testing.assert_allclose(cu._smooth_positions(movie, 0.5)[10], _parabola_at_centre(movie[8:13]))
        self.assertIn('at least 5 frames', text)


if __name__ == '__main__':
    unittest.main()
