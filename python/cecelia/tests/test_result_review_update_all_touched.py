# RESULT-REVIEW: result-ace4d364
"""Every cell of both tables was edited, so none is left to show that they are of the same mask."""

import os
import tempfile
import unittest

import anndata as ad
import numpy as np
import pandas as pd

from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_update_utils import carry_table


class TestCarryNothingToCompare(unittest.TestCase):
    def table(self, name, x, **obs):
        a = ad.AnnData(X=np.full((3, 1), 100, np.float32), var=pd.DataFrame(index=['area']),
                       obs=pd.DataFrame(obs, index=['1', '2', '3']),
                       obsm={'spatial': np.column_stack([np.zeros(3), x]).astype(np.float32),
                             'temporal': np.zeros((3, 1), np.float32)})
        path = os.path.join(self.dir.name, name)
        a.write_h5ad(path)
        return LabelPropsView(path)

    def setUp(self):
        self.dir = tempfile.TemporaryDirectory()
        self.addCleanup(self.dir.cleanup)
        self.old = self.table('old.h5ad', [6.5, 18.5, 30.5], track_id=[1., 2., 3.])

    def test_nothing_to_compare_is_not_the_same_mask(self):
        new = self.table('new.h5ad', [30.5, 6.5, 18.5])
        with self.assertRaisesRegex(ValueError, 'Run Measure labels'):
            carry_table(self.old, new, touched=[1, 2, 3])
        # known from the run log to be that mask (the only cell of an image, redrawn)
        self.assertEqual(carry_table(self.old, new, touched=[1, 2, 3], same_mask=True)['nCarried'], 1)


if __name__ == '__main__':
    unittest.main()
