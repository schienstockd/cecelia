# RESULT-REVIEW: result-8b8066ea
"""Regions over whole tracks: a track is described by the frames in which its cell is in a picked
population, and only those cells get its region. The Methods sentence says so."""
import json
import pathlib

import numpy as np
import pytest

ad = pytest.importorskip("anndata")

from cecelia.utils import spatial_utils as su  # noqa: E402

SPEC = pathlib.Path(__file__).parents[3] / "app/src/tasks/clustRegions/cluster.json"


def test_a_track_counts_only_the_frames_its_cell_is_in_the_population(monkeypatch):
    # nodes 0 and 1 are one track. Node 0 (frame 0) is in population 0 and has one population-0 neighbour;
    # node 1 (frame 1) is in no picked population and has three population-1 neighbours.
    codes = np.array([0, -1, 0, 1, 1, 1])
    links = np.zeros((6, 6))
    links[0, 2] = links[2, 0] = 1
    links[1, 3:] = links[3:, 1] = 1
    a = ad.AnnData(np.zeros((6, 1), np.float32))
    a.obs["_t"] = [0, 1, 0, 1, 1, 1]
    a.obs["valueName"] = "A"
    from scipy.sparse import csr_matrix
    a.obsp["spatial_connectivities"] = csr_matrix(links)
    monkeypatch.setattr(su, "node_track_ids", lambda obs, paths: np.array([1., 1., 2., 3., 4., 5.]))

    counts, own, keep, problem = su.image_region_rows(a, a.obs, codes, 2, "track", True, {})

    assert problem is None
    np.testing.assert_array_equal(keep, [True, False, True, True, True, True])     # node 1 gets no region
    np.testing.assert_array_equal(counts[own[0]], [1, 0, 0])                       # node 1's three don't count


def test_the_methods_sentence_says_which_frames_count():
    text = next(f["text"] for f in json.loads(SPEC.read_text(encoding="utf-8"))["methodsText"]
                if isinstance(f, dict) and f["showIf"] == {"pooling": "track"} and "added up" in f["text"])
    assert "added up over the frames in which its track was in these populations" in text
