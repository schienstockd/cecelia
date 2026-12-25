# RESULT-REVIEW: result-dd8d1955
"""A mask segmented again under the same name, never measured: its ids name other cells than the table's.
`carry_table` must not put a track on whichever cell now has the number."""

import os
import tempfile
import unittest

import anndata as ad
import numpy as np
import pandas as pd

from cecelia.utils.label_props_utils import LabelPropsView
from cecelia.utils.label_update_utils import carry_table


class TestCarryOntoAnotherMask(unittest.TestCase):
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

    def test_ids_on_other_cells_carry_nothing(self):
        with self.assertRaisesRegex(ValueError, 'Run Measure labels'):
            carry_table(self.old, self.table('new.h5ad', [23.5, 6.5, 30.5]), touched=[3])

    def test_the_edited_cell_may_move(self):
        self.assertEqual(carry_table(self.old, self.table('new.h5ad', [6.5, 18.5, 33.]), touched=[3])['nCarried'], 1)


if __name__ == '__main__':
    unittest.main()
