"""`ims_meta.gap_timing` against the hand-worked table `app/test/golden/steady_interval.json`.

The same table pins the Julia port (`_gap_timing`, `app/test/suite/steady_interval.jl`, the OME
DeltaT reader), so the frame-interval rule for Imaris, Immunemap and OME imports can't drift apart.
"""
import json
import os
import unittest

from cecelia.utils.ims_meta import gap_timing

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), '..', '..', '..'))
GOLDEN = os.path.join(REPO_ROOT, 'app', 'test', 'golden', 'steady_interval.json')


class SteadyIntervalGoldenTest(unittest.TestCase):
    def test_every_case(self):
        with open(GOLDEN, encoding='utf-8') as f:
            cases = json.load(f)['cases']
        self.assertGreater(len(cases), 10)
        for c in cases:
            with self.subTest(c['name']):
                got = gap_timing([float(g) for g in c['gaps']], resolution=c['resolution'])
                want = c['expect']
                if want is None:
                    self.assertIsNone(got)
                    continue
                self.assertEqual(got['uniform'], want['uniform'])
                self.assertAlmostEqual(got['spread'], want['spread'], places=9)
                self.assertEqual('TimeIncrement' in got, 'TimeIncrement' in want)
                if 'TimeIncrement' in want:
                    self.assertAlmostEqual(got['TimeIncrement'], want['TimeIncrement'], places=9)
                for k in ('steadyFrames', 'irregularFrames'):
                    self.assertEqual(got.get(k), want.get(k), k)


if __name__ == '__main__':
    unittest.main()
