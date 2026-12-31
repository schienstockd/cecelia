"""RESULT-REVIEW: result-5b1363f1

`preview_task(measure=True)` on a processed image version measured that version, where the run measures
`intensityValueName` (by default "default") under the same column names.
"""
import unittest

from cecelia.tests.test_preview_worker import _WORKER
from cecelia.tests import test_scratch_preview as base


@unittest.skipUnless(_WORKER.is_file(), f"worker not present at {_WORKER}")
class PreviewTableImageTest(base._PreviewCase):
    def test_intensities_are_from_the_image_the_run_would_measure(self):
        paths = self.im._meta["imagePaths"]
        paths["corrected"] = self.store("corrected", base._pixels() // 2)      # line 500, background 5
        at = {"T": 0, "Z": 1, "Y": (20, 50), "X": (0, 35)}

        def line(**params):
            r = self.try_(at, {"valueName": "corrected", **params}, measure=True, show=False)
            on = r["labels"][0, 0] > 0
            return r, on, r["table"]["mean_intensity_1"][0]
        r, on, got = line()
        raw = base._pixels()[0, 1, 1, 20:50, 0:35][on].mean()
        self.assertAlmostEqual(got, raw, places=2)                 # the run's default: the raw image
        self.assertTrue(any("'default'" in n for n in r["notes"]))
        self.assertAlmostEqual(line(intensityValueName="corrected")[2], raw / 2, places=2)


if __name__ == "__main__":
    unittest.main()
