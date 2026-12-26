# RESULT-REVIEW: result-1b3e34d7
"""Regions with *Count other cells* off: a share is of the neighbours in the picked populations only,
not of all linked cells. The Methods sentence says the others were ignored."""
import json
import pathlib

import numpy as np
from scipy.sparse import csr_matrix

from cecelia.utils import spatial_utils as su

SPEC = pathlib.Path(__file__).parents[3] / "app/src/tasks/clustRegions/cluster.json"


def _shares(include_other):
    # cell 0 is linked to one cell of each picked population and to eight others
    codes = np.array([0, 0, 1] + [-1] * 8)
    links = np.zeros((11, 11))
    links[0, 1:] = links[1:, 0] = 1
    counts = su.neighbourhood_counts(csr_matrix(links), codes, 2, include_other=include_other)
    return np.asarray(su.normalise_counts(counts))[0]


def test_other_cells_leave_the_denominator_when_not_counted():
    np.testing.assert_allclose(_shares(False), [.5, .5])
    np.testing.assert_allclose(_shares(True), [.1, .1, .8])


def test_the_methods_sentence_says_other_cells_were_ignored():
    off = [f["text"] for f in json.loads(SPEC.read_text(encoding="utf-8"))["methodsText"]
           if isinstance(f, dict) and f["showIf"].get("includeOther") is False]
    assert ", with all other cells ignored," in off
    assert any("without neighbours in these populations" in t for t in off)
