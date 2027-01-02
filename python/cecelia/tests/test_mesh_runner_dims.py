"""The mesh runners (contactsMeshes / aggregatesMeshes) on 2D and 3D label stores.

A 2D label image is meshed as outlines (mesh_utils.Outline), so both runners run on a still 2D image
and on a Z-projected label set; only an axis layout that is neither 2D nor 3D is refused, before any
label frame is read. A and B with different axes are still refused (B is read with A's axes)."""
import importlib.util
import json
import os
import tempfile
import unittest

import numpy as np
from unittest import mock

from cecelia.utils import mesh_utils

_DIR = os.path.normpath(os.path.join(os.path.dirname(__file__), "..", "..", "..",
                                     "app", "src", "tasks", "spatialAnalysis"))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, os.path.join(_DIR, f"{name}.py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class _NoRead:
    """A label array that fails the test if anything reads it."""
    shape = (40000, 40000)
    ndim = 2

    def __getitem__(self, _):
        raise AssertionError("label store was read")

    def __array__(self, *a, **k):
        raise AssertionError("label store was read")


class _Dims2D:
    def __init__(self, *a, **k):
        self.im_dim_order = ["C", "Y", "X"]
        self.im_dim = [2, 40000, 40000]

    def calc_image_dimensions(self, _shape, axes=None):
        pass

    def is_3D(self):
        d = dict(zip(self.im_dim_order, self.im_dim))
        return d.get("Z", 1) > 1


class _DimsOnePlane(_Dims2D):
    """A one-plane image whose axes still name T and Z (a z-max projection of an OIR stack)."""
    def __init__(self, *a, **k):
        self.im_dim_order = ["T", "C", "Z", "Y", "X"]
        self.im_dim = [1, 2, 1, 40, 60]


class _DimsZStack(_Dims2D):
    def __init__(self, *a, **k):
        self.im_dim_order = ["C", "Z", "Y", "X"]
        self.im_dim = [2, 12, 40000, 40000]


def _patched(mod, dims=_Dims2D, label_axes=None):
    patches = [mock.patch.object(mod, "DimUtils", dims),
               mock.patch.object(mod.ome_xml_utils, "parse_meta", lambda _p: None),
               mock.patch.object(mod.zarr_utils, "open_as_zarr",
                                 lambda _p, **k: ([_NoRead()], None))]
    if label_axes is not None:
        # the axes the label store declares — a ridges Z-MIP of a Z stack is written (T)YX
        patches.append(mock.patch.object(mod.zarr_utils, "read_axes", lambda _p: label_axes))
    return patches


class TestRequireMeshDims(unittest.TestCase):
    def test_2d_and_3d_pass(self):
        mesh_utils.require_mesh_dims(2, "t")
        mesh_utils.require_mesh_dims(3, "t")

    def test_other_raises(self):
        for n in (1, 4):
            with self.assertRaisesRegex(ValueError, "2D .* or 3D"):
                mesh_utils.require_mesh_dims(n, "t")


class _Props:
    """Stands in for LabelPropsView: records what the runner writes."""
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


def _two_d_labels():
    # A speck (label 1) 1 px from a large nucleus' edge (label 5), while a small nucleus (label 6)
    # has the nearer CENTRE: the surface route must pick 5.
    v = np.zeros((40, 60), dtype=np.int32)
    v[0:40, 0:30] = 5
    v[19:22, 37:40] = 6
    a = np.zeros_like(v)
    a[20, 31] = 1
    return a, v


class TestRunners2D(unittest.TestCase):
    def _patches(self, mod, stores, dims=_Dims2D, label_axes=None):
        """`label_axes`: one list for every store, or `{path: axes}` per store."""
        _Props.written = []
        ps = [mock.patch.object(mod, "DimUtils", dims),
              mock.patch.object(mod.ome_xml_utils, "parse_meta", lambda _p: None),
              mock.patch.object(mod.zarr_utils, "open_as_zarr", lambda p, **k: ([stores[p]], None)),
              mock.patch.object(mod, "LabelPropsView", _Props)]
        if label_axes is not None:
            per = label_axes if isinstance(label_axes, dict) else None
            ps.append(mock.patch.object(mod.zarr_utils, "read_axes",
                                        lambda p: per.get(p) if per else label_axes))
        return ps

    def _run(self, name, params, stores, **kw):
        mod = _load(name)
        ps = self._patches(mod, stores, **kw)
        for p in ps:
            p.start()
        try:
            mod.run(params)
        finally:
            for p in ps:
                p.stop()
        self.assertEqual(len(_Props.written), 1)
        return _Props.written[0].set_index("label")

    def _contacts(self, phys, **kw):
        a, b = _two_d_labels()
        return self._run("cell_contacts_mesh_run",
                         {"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1],
                          "targets": [{"target": "nuc", "bLabels": [5, 6]}],
                          "physicalSizes": phys, "maxContactDist": 2.0, "propsPath": "props"},
                         {"im": np.zeros((2, 40, 60)), "a": a, "b": b}, **kw)

    def test_contacts_on_a_2d_image(self):
        df = self._contacts([0.5, 0.5])
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 5.0)
        self.assertAlmostEqual(df.loc[1, "flow.cell.min_distance#nuc"], 0.5)    # 1 px at 0.5 µm/px
        self.assertEqual(df.loc[1, "flow.cell.contact#nuc"], 1.0)

    def test_contacts_lists_every_tracked_target_in_range(self):
        """Both nuclei are in range of the speck: the column names the nearest, the list has both. A target
        without tracks gets no pairs but is reported as meshed; an absent one is neither."""
        a, b = _two_d_labels()
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, "pairs.json")
            df = self._run("cell_contacts_mesh_run",
                           {"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1],
                            "targets": [{"target": "nuc", "bLabels": [5, 6], "partners": True},
                                        {"target": "small", "bLabels": [6]},
                                        {"target": "none", "bLabels": [99], "partners": True}],
                            "physicalSizes": [1.0, 1.0], "maxContactDist": 6.0, "propsPath": "props",
                            "pairsOutPath": out},
                           {"im": np.zeros((2, 40, 60)), "a": a, "b": b})
            with open(out, encoding="utf-8") as f:
                got = json.load(f)
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 5.0)
        self.assertEqual(got, {"pairs": {"nuc": [[1, 5], [1, 6]]}, "meshed": {"nuc": [5, 6], "small": [6]}})

    def test_contacts_speck_inside_a_nucleus(self):
        """Specks and nuclei are two segmentations: a speck inside nucleus 5 near 6's edge is 5's."""
        nuc = np.zeros((20, 40), dtype=np.int32)
        nuc[:, 0:20], nuc[:, 21:40] = 5, 6
        spc = np.zeros_like(nuc)
        spc[10, 19] = 1            # inside 5, on its edge, 1 px from 6's outline
        spc[3, 2] = 2              # deep inside 5, 2.5 px from its edge
        df = self._run("cell_contacts_mesh_run",
                       {"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1, 2],
                        "targets": [{"target": "nuc", "bLabels": [5, 6]}],
                        "physicalSizes": [1.0, 1.0], "maxContactDist": 2.0, "propsPath": "props"},
                       {"im": np.zeros((2, 20, 40)), "a": spc, "b": nuc})
        self.assertEqual(df.loc[2, "flow.cell.contact_id#nuc"], 5.0)
        self.assertEqual(df.loc[2, "flow.cell.min_distance#nuc"], 0.0)
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 5.0)

    def test_contacts_one_segmentation_is_not_self_overlap(self):
        """A and B gated from ONE segmentation: an A cell must find its nearest OTHER cell, not overlap
        with its own label."""
        v = np.zeros((10, 30), dtype=np.int32)
        v[2:6, 0:4], v[2:6, 10:14] = 1, 2      # 6 px apart
        df = self._run("cell_contacts_mesh_run",
                       {"imPath": "im", "aLabelPath": "seg", "bLabelPath": "seg", "aLabels": [1],
                        "targets": [{"target": "two", "bLabels": [2]}],
                        "physicalSizes": [1.0, 1.0], "maxContactDist": 2.0, "propsPath": "props"},
                       {"im": np.zeros((2, 10, 30)), "seg": v})
        self.assertEqual(df.loc[1, "flow.cell.contact_id#two"], 2.0)
        self.assertAlmostEqual(df.loc[1, "flow.cell.min_distance#two"], 6.0)

    def test_contacts_one_plane_image_with_tyx_and_tzyx_stores(self):
        """A one-plane image: ridges writes its labels TYX, cellpose TZYX with a length-1 Z. Both are 2D;
        the runner must not refuse them as differing in axes."""
        a, b = _two_d_labels()
        df = self._run("cell_contacts_mesh_run",
                       {"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1],
                        "targets": [{"target": "nuc", "bLabels": [5, 6]}],
                        "physicalSizes": [0.5, 0.5, 0.5], "maxContactDist": 2.0, "propsPath": "props"},
                       {"im": np.zeros((1, 2, 1, 40, 60)), "a": a[None], "b": b[None, None]},
                       dims=_DimsOnePlane,
                       label_axes={"im": ["t", "c", "z", "y", "x"], "a": ["t", "y", "x"],
                                   "b": ["t", "z", "y", "x"]})
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 5.0)
        self.assertAlmostEqual(df.loc[1, "flow.cell.min_distance#nuc"], 0.5)

    def test_aggregates_one_plane_image_tzyx_store(self):
        v = np.zeros((40, 60), dtype=np.int32)
        v[2:6, 0:4], v[2:6, 4:8], v[2:6, 20:24] = 1, 2, 3
        df = self._run("cell_aggregates_mesh_run",
                       {"imPath": "im", "labelPath": "lab", "labels": [1, 2, 3],
                        "physicalSizes": [1.0, 1.0, 1.0], "maxClusterDist": 1.0, "minCells": 2,
                        "propsPath": "props"},
                       {"im": np.zeros((1, 2, 1, 40, 60)), "lab": v[None, None]},
                       dims=_DimsOnePlane,
                       label_axes={"im": ["t", "c", "z", "y", "x"], "lab": ["t", "z", "y", "x"]})
        col = "flow.cell.aggregate.id"
        self.assertEqual(df.loc[1, col], df.loc[2, col])
        self.assertNotEqual(df.loc[1, col], 0)
        self.assertEqual(df.loc[3, col], 0)

    def test_contacts_on_2d_labels_on_a_z_stack(self):
        """A Z-projected label set on a Z stack: physicalSizes carries z first; the outline uses y, x."""
        df = self._contacts([5.0, 0.5, 0.5], dims=_DimsZStack, label_axes=["y", "x"])
        self.assertEqual(df.loc[1, "flow.cell.contact_id#nuc"], 5.0)
        self.assertAlmostEqual(df.loc[1, "flow.cell.min_distance#nuc"], 0.5)

    def test_aggregates_on_a_2d_image(self):
        v = np.zeros((10, 30), dtype=np.int32)
        v[2:6, 0:4] = 1
        v[2:6, 4:8] = 2            # touches 1
        v[2:6, 20:24] = 3          # alone
        df = self._run("cell_aggregates_mesh_run",
                       {"imPath": "im", "labelPath": "lab", "labels": [1, 2, 3],
                        "physicalSizes": [1.0, 1.0], "maxClusterDist": 1.0, "minCells": 2,
                        "propsPath": "props"},
                       {"im": np.zeros((2, 10, 30)), "lab": v})
        col = "flow.cell.aggregate.id"
        self.assertEqual(df.loc[1, col], df.loc[2, col])
        self.assertNotEqual(df.loc[1, col], 0)
        self.assertEqual(df.loc[3, col], 0)

    def test_contacts_refuses_a_and_b_with_different_axes(self):
        """3D cells (A) against a Z-projected fibre set (B): B would be read with A's axes."""
        mod = _load("cell_contacts_mesh_run")
        patches = _patched(mod, dims=_DimsZStack)
        patches.append(mock.patch.object(
            mod.zarr_utils, "read_axes", lambda p: ["z", "y", "x"] if p == "a" else ["y", "x"]))
        _NoRead3 = type("_NoRead3", (_NoRead,), {"ndim": 3})
        stores = {"im": _NoRead(), "a": _NoRead3(), "b": _NoRead()}
        patches[2] = mock.patch.object(mod.zarr_utils, "open_as_zarr",
                                       lambda p, **k: ([stores[p]], None))
        for p in patches:
            p.start()
        try:
            with self.assertRaisesRegex(ValueError, "differ in axes"):
                mod.run({"imPath": "im", "aLabelPath": "a", "bLabelPath": "b", "aLabels": [1],
                         "targets": [{"target": "x", "bLabels": [2]}],
                         "physicalSizes": [2.0, 1.0, 1.0], "propsPath": "props"})
        finally:
            for p in patches:
                p.stop()


if __name__ == "__main__":
    unittest.main()
