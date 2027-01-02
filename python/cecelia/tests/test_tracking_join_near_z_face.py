"""RESULT-REVIEW: result-fb18a319

In a 20 µm deep stack, raising *Distance threshold* and *Theta dist* joins two pieces 12 µm apart at mid-depth
but not 5 µm or more away from it: each end counts its distance to the nearest Z face.
"""
import unittest

from cecelia.tests.test_tracking_methods_claims import _tracks


class JoinNearZFaceTest(unittest.TestCase):
    def test_only_pieces_near_mid_depth_join(self):
        # 7 missed frames: linking bridges at most 5, so only a join can connect the pieces
        rows = [(t, 0.0, 0.0) for t in range(10, 20)] + [(t, 0.0, 12.0) for t in range(27, 40)]
        pieces = [len(_tracks(rows, 50, half_depth=10.0, z=z, distThresh=40, thetaDist=20, maxLost=7, timeThresh=8)[0])
                  for z in (0.0, 3.0, 5.0, 9.0)]
        self.assertEqual(pieces, [1, 1, 2, 2])


if __name__ == "__main__":
    unittest.main()
