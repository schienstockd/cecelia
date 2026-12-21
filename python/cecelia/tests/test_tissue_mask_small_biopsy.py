"""A biopsy covering a fraction of a percent of the scan must be the mask, not the whole slide.

`tissue_mask` clipped each channel at its 99.5th percentile, which on such a slide is a glass value:
the section was flattened into the glass, Otsu's cut fell inside the glass noise and the mask covered
the glass — the import probe read close to 100% tissue and registration measured over the slide.
Expected values come from how the plane is built: glass 50 ± 10, one square section at 1000 of
100 × 100 px (0.25% of a 2000² plane), 60 × 60 px (0.09%) or 40 × 40 px in a 1400² plane (0.08%)."""
import unittest

import numpy as np

from cecelia.utils import tissue_utils


def _plane(n, side):
    rng = np.random.default_rng(0)
    img = rng.normal(50, 10, (n, n)).astype(np.float32)
    m = np.zeros((n, n), bool)
    m[n // 2:n // 2 + side, n // 2:n // 2 + side] = True
    img[m] = 1000.0
    return img, m


class TestSmallBiopsy(unittest.TestCase):

    def test_the_mask_is_the_section_not_the_glass(self):
        for n, side in ((2000, 100), (2000, 60), (1400, 40)):
            plane, m = _plane(n, side)
            mask = tissue_utils.tissue_mask(plane)
            msg = f"{side}² px section in a {n}² plane"
            self.assertGreater((mask & m).sum() / m.sum(), 0.95, msg=msg)
            # the closing may round the outline out by its radius; the glass is not tissue
            self.assertLess(mask.sum(), 1.25 * m.sum(), msg=msg)


class TestLabelMedians(unittest.TestCase):

    def test_each_labels_median(self):
        # label 1: 5, 1, 3 → 3; label 2: 10, 40, 20, 30 → upper middle 30; label 3 absent; 0 ignored
        values = np.array([[5, 10, 99], [1, 40, 99], [3, 20, 30]], np.float32)
        labels = np.array([[1, 2, 0], [1, 2, 0], [1, 2, 2]])
        med, present = tissue_utils._label_medians(values, labels, 3)
        self.assertEqual(med[:2].tolist(), [3.0, 30.0])
        self.assertEqual(present.tolist(), [True, True, False])
        self.assertTrue(np.isnan(med[2]))


if __name__ == "__main__":
    unittest.main()
