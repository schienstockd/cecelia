"""RESULT-REVIEW: result-79074f65

`preview_task(measure=True)` on a stack named one plane's pixel count `area`, the run's name for the whole
cell's voxel count, so `gate_df` put cells below an area gate drawn on the run's table.
"""
import unittest

from cecelia.tests.test_preview_worker import _WORKER
from cecelia.tests import test_scratch_preview as base


@unittest.skipUnless(_WORKER.is_file(), f"worker not present at {_WORKER}")
class PreviewTableAreaTest(base._PreviewCase):
    AT = {"T": 0, "Z": 1, "Y": (20, 50), "X": (0, 35)}

    def test_an_area_gate_is_refused_on_one_plane_of_a_stack(self):
        self.im._meta["labelPropsNames"] = ["default"]
        self.answers["/api/gating/evaluate-table"] = lambda body: (200, {"pops": ["/big"], "needed": ["area"]})
        r = self.try_(self.AT, measure=True, show=False)
        self.assertEqual(r["table"]["plane_area"][0], (r["labels"] > 0).sum())
        self.assertTrue(any("plane_area" in n for n in r["notes"]))
        with self.assertRaisesRegex(ValueError, "no column 'area'"):
            self.im.gate_df(r["table"])

    def test_a_one_plane_image_keeps_area(self):
        self.im._meta["imagePaths"]["default"] = self.store("flat", base._pixels()[:, :, :1])
        r = self.try_({**self.AT, "Z": 0}, measure=True, show=False)
        self.assertEqual(r["table"]["area"][0], (r["labels"] > 0).sum())


if __name__ == "__main__":
    unittest.main()
