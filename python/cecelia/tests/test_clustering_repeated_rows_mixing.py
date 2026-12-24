"""A value shared by many cells is a population of its own: it must not take in nearby cells of another.

RESULT-REVIEW: result-fc9235a5

With each distinct row clustered as one unweighted node, the never-contact cells (all exactly 0,0,0) were
a single point whose only neighbours were contacting cells, so Leiden put them in a contacting cluster;
distinct states on a few-valued measure merged for the same reason. Expected values come from how the
cells are built."""
import sys
import unittest

import numpy as np


def _clusters(X, **kw):
    import anndata as ad
    from cecelia.utils import clustering_utils as cu
    a = ad.AnnData(np.asarray(X, dtype=np.float32))
    cu.find_populations(a, create_umap=False, backend="cpu", **kw)
    return a.obs["clusters"].to_numpy()


@unittest.skipIf(sys.platform == "darwin", "scanpy's neighbour graph segfaults on the macOS runner")
class TestRepeatedRowsDoNotMix(unittest.TestCase):
    def test_never_contact_cells_share_no_cluster_with_contacting_cells(self):
        for n_zero in (100, 1000, 5000):
            for seed in range(4):
                for resolution in (.2, 1., 5.):
                    rng = np.random.default_rng(seed)
                    contact = rng.normal([.7, 20, 6], [.1, 4, 1.5], (300, 3))
                    c = _clusters(np.vstack([np.zeros((n_zero, 3)), contact]), resolution=resolution)
                    with self.subTest(n_zero=n_zero, seed=seed, resolution=resolution):
                        self.assertEqual(len(set(c[:n_zero])), 1)
                        self.assertNotIn(c[0], set(c[n_zero:]))

    def test_each_state_is_its_own_cluster(self):
        for states in (4, 5, 6):
            for per in (200, 1000, 2500):
                c = _clusters(np.repeat(np.arange(states), per)[:, None])
                with self.subTest(states=states, per=per):
                    self.assertEqual(len(set(c)), states)

    def test_rare_states_beside_a_common_one_stay_apart(self):
        flags = [[0, 0], [0, 1], [1, 0], [1, 1]]
        cases = {"one column": ([[0], [1], [2], [3]], (10000, 100, 100, 100)),
                 "two flags": (flags, (8000, 300, 300, 100)),
                 "one-hot": (np.eye(4), (10000, 300, 300, 300)),
                 "two common, two rare": (flags, (9000, 9000, 50, 50)),
                 "just enough copies": (flags, (20000, 15, 15, 15))}
        for name, (rows, counts) in cases.items():
            for resolution in (1., 2.):
                for seed in range(3):
                    c = _clusters(np.repeat(rows, counts, axis=0), resolution=resolution, random_state=seed)
                    with self.subTest(name, resolution=resolution, seed=seed):
                        self.assertEqual(len(set(c)), 4)

    def test_every_flag_counts(self):
        """One extra cell of the fourth combination must not merge the other three."""
        rows = np.array([[0, 0], [0, 1], [1, 0], [1, 1]])
        for counts in ((3000, 3000, 3000, 3000), (3000, 3000, 3000, 1), (3000, 3000, 3000, 0)):
            c = _clusters(np.repeat(rows, counts, axis=0))
            with self.subTest(counts=counts):
                self.assertEqual(len({c[0], c[3000], c[6000]}), 3)


if __name__ == "__main__":
    unittest.main()
