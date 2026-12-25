"""RESULT-REVIEW: result-cb329779

A measure that is the same in every cell drops out of a clustering, except with *Per cell (total)*, where it
is part of every cell's sum. `docs/CLUSTERING.md` must say so."""
import unittest
from pathlib import Path

import numpy as np

from cecelia.utils.clustering_utils import normalise_adata

_DOC = Path(__file__).resolve().parents[3] / "docs" / "CLUSTERING.md"


class TestConstantMeasurePerCell(unittest.TestCase):
    def test_it_changes_the_other_measures(self):
        import anndata as ad
        a = ad.AnnData(np.array([[1, 3, 4], [6, 6, 4]], dtype=np.float32))    # the third is always 4
        normalise_adata(a, axis="cells")
        np.testing.assert_allclose(a.X, [[.125, .375, .5], [.375, .375, .25]], atol=1e-6)

    @unittest.skipUnless(_DOC.is_file(), "the docs are not here")
    def test_the_doc_says_so(self):
        para = next(p for p in _DOC.read_text(encoding="utf-8").split("\n- ") if "A constant measure" in p)
        self.assertIn("*Per cell*", para)


if __name__ == "__main__":
    unittest.main()
