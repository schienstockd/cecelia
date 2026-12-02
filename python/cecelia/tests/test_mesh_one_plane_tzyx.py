"""RESULT-REVIEW: result-dac4ae10

A one-plane image whose label store carries a length-1 Z (cellpose writes (T)ZYX on a z-projection) is
2D: the singleton Z is dropped and the cells are meshed as outlines, so cells of 1–7 px — skipped by
the 3D 8-voxel floor before — get a nearest-B distance and an aggregate id. This changes results on
re-run, which the changelog says under *Read this first*."""

import importlib.util
import os
import unittest
from unittest import mock

import numpy as np

_DIR = os.path.normpath(os.path.join(os.path.dirname(__file__), "..", "..", "..",
                                     "app", "src", "tasks", "spatialAnalysis"))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(_DIR, f"{name}.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class _Dims:
    def __init__(self, *a, **k):
        self.im_dim_order = ["T", "C", "Z", "Y", "X"]
        self.im_dim = [1, 2, 1, 20, 30]

    def calc_image_dimensions(self, _shape, axes=None):
        pass

    def is_3D(self):
        return False


class _Props:
    written = []

    def __init__(self, _path):
        pass

    def drop_obs(self, _cols):
        return self

    def add_obs(self, df):
        _Props.written.append(df)
        return self

    def save(self):
        pass


class TestOnePlaneTZYX(unittest.TestCase):
    def test_small_cells_get_a_distance(self):
        mod = _load("cell_contacts_mesh_run")
        a = np.zeros((1, 1, 20, 30), dtype=np.int32)
        b = np.zeros_like(a)
        a[0, 0, 5, 5] = 1                   # a 1-px speck
        b[0, 0, 4:7, 8:11] = 2              # 9-px nucleus, its edge 2 px from the speck's (5.5 → 7.5)
        stores = {"im": np.zeros((1, 2, 1, 20, 30)), "a": a, "b": b}
        _Props.written = []
        with mock.patch.object(mod, "DimUtils", _Dims), \
             mock.patch.object(mod.ome_xml_utils, "parse_meta", lambda _p: None), \
             mock.patch.object(mod.zarr_utils, "open_as_zarr", lambda p, **k: ([stores[p]], None)), \
             mock.patch.object(mod.zarr_utils, "read_axes",
                               lambda p: ["t", "c", "z", "y", "x"] if p == "im" else ["t", "z", "y", "x"]), \
             mock.patch.object(mod, "LabelPropsView", _Props):
            mod.run({"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1],
                     "targets": [{"target": "nuc", "bLabels": [2]}],
                     "physicalSizes": [4.0, 0.5, 0.5], "maxContactDist": 5.0, "propsPath": "props"})
        df = _Props.written[0].set_index("label")
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 2.0)
        self.assertAlmostEqual(df.loc[1, "flow.cell.min_distance#nuc"], 1.0)    # 2 px × 0.5 µm


if __name__ == "__main__":
    unittest.main()
