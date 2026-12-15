"""The agent's scratch layers (docs/todo/SCRATCH_VIEWS_PLAN.md → S3): `ImageView.pixels` / `.labels`
read the stores the backend names, and `show_layer` writes a labels layer at the image's geometry under
SCRATCH, then announces it — against the fake API (`scratch_fake_api`), no running app needed."""
import json
import os
import tempfile
import unittest
from pathlib import Path

import numpy as np
import ome_types

import cecelia.utils.ome_xml_utils as ome_xml_utils
import cecelia.utils.zarr_utils as zarr_utils
from cecelia.cecelia_client import CeceliaClient, ImageView, ProjectView
from cecelia.scratch import layers
from cecelia.tests import scratch_fake_api as fake
from cecelia.tests.fixture_registry import fixture_for
from cecelia.utils.dim_utils import DimUtils


def _ome_xml(size_y, size_x):
    return f"""<?xml version="1.0" encoding="UTF-8"?>
<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06">
  <Image ID="Image:0" Name="t">
    <Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16"
            SizeT="1" SizeC="2" SizeZ="1" SizeY="{size_y}" SizeX="{size_x}"
            PhysicalSizeX="0.5" PhysicalSizeY="0.5" PhysicalSizeZ="1.0"
            PhysicalSizeXUnit="µm" PhysicalSizeYUnit="µm" PhysicalSizeZUnit="µm">
      <Channel ID="Channel:0:0" Name="CD4" SamplesPerPixel="1"/>
      <Channel ID="Channel:0:1" Name="CD8" SamplesPerPixel="1"/>
    </Pixels>
  </Image>
</OME>"""


class GeometryTest(unittest.TestCase):
    def test_a_viewer_region_is_one_plane_at_one_timepoint(self):
        region = {"xy": {"X": [3, 18], "Y": [5, 16]}, "z": 0, "t": 2, "ndisplay": 2}
        self.assertEqual(layers.layer_bounds(region), {"X": (3, 18), "Y": (5, 16), "Z": (0, 1), "T": (2, 3)})
        self.assertEqual(layers.layer_bounds({"y": [5, 16], "X": (3, 18)}), {"Y": (5, 16), "X": (3, 18)})
        with self.assertRaisesRegex(ValueError, "not one of"):
            layers.layer_bounds({"C": (0, 1)})

    def test_the_layer_is_the_image_without_c_and_the_block_is_the_bounds(self):
        axes, full, block = layers.layer_geometry(["T", "C", "Z", "Y", "X"], (4, 2, 3, 21, 26),
                                                  {"Y": (5, 16), "X": (3, 18), "T": (1, 2)})
        self.assertEqual((axes, full, block), (["T", "Z", "Y", "X"], [4, 3, 21, 26], (1, 3, 11, 15)))
        with self.assertRaisesRegex(ValueError, "outside"):
            layers.layer_geometry(["T", "Y", "X"], (1, 21, 26), {"X": (20, 27)})
        with self.assertRaisesRegex(ValueError, "no Z axis"):
            layers.layer_geometry(["T", "Y", "X"], (1, 21, 26), {"Z": (0, 1)})

    def test_ids_fit_the_block_or_are_refused(self):
        plane = np.arange(6, dtype=np.int64).reshape(2, 3)
        out = layers.fit_block(plane, (1, 1, 2, 3))            # a YX plane for a one-plane region
        self.assertEqual((out.shape, out.dtype), ((1, 1, 2, 3), np.uint32))
        np.testing.assert_array_equal(out[0, 0], plane)
        self.assertEqual(layers.fit_block(np.ones((2, 3), bool), (2, 3)).dtype, np.uint32)
        with self.assertRaisesRegex(ValueError, "integer ids"):
            layers.fit_block(np.ones((2, 3)), (2, 3))
        with self.assertRaisesRegex(ValueError, "does not fit"):
            layers.fit_block(np.ones((3, 2), int), (2, 3))
        with self.assertRaisesRegex(ValueError, "0..2"):
            layers.fit_block(-np.ones((2, 3), int), (2, 3))


class _FakeImageCase(unittest.TestCase):
    """The fake API, a 2-channel uint16 image store it points at, and a session's SCRATCH."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        root = self.tmp.name.replace("\\", "/")
        ctx = fake.serve(root)
        self.url, self.seen = ctx.__enter__()
        self.addCleanup(ctx.__exit__, None, None, None)
        self.view = ProjectView(fake.PROJECT_UID, CeceliaClient(self.url, token=""))
        # an image store the fake's image points at: (T, C, Z, Y, X) = (1, 2, 1, 21, 26), 3 levels
        omexml = ome_types.from_xml(_ome_xml(21, 26))
        du = DimUtils(omexml, use_channel_axis=True)
        shape = (1, 2, 1, 21, 26)
        du.calc_image_dimensions(list(shape))
        self.im_path = os.path.join(self.tmp.name, "im.ome.zarr")
        g, lv0, pchunks = zarr_utils.open_multiscales_for_writing(self.im_path, shape, np.uint16, du, nscales=3)
        zarr_utils.write_multiscale_pyramid(g, lv0, du, 3, list(pchunks))
        ome_xml_utils.save_meta_in_zarr(self.im_path, omexml=omexml)
        self.im = self.view.image(fake.IMAGE_UID)
        self.im._meta = dict(self.im.meta(), imagePaths={"default": self.im_path})
        self.scratch = Path(self.tmp.name) / fake.PROJECT_UID / "scratch" / "20261215-0930-ef56"
        self.scratch.mkdir(parents=True)

    def show(self, block, bounds, **kw):
        return layers.show_layer(self.im, block, bounds, project=self.view, scratch_dir=self.scratch, **kw)


class ShowLayerTest(_FakeImageCase):
    """`show_layer` end to end against the fake API: the store under SCRATCH at the image's geometry,
    every level the strided full layer, and one POST naming it."""

    def test_the_layer_is_written_at_the_image_geometry_and_announced(self):
        block = np.arange(1, 1 + 11 * 15, dtype=np.uint32).reshape(11, 15)
        region = {"xy": {"X": [3, 18], "Y": [5, 16]}, "z": 0, "t": 0, "ndisplay": 2}
        r = self.show(block, region, name="blobs")
        path = self.scratch / "layers" / fake.IMAGE_UID / "labels" / "blobs.ome.zarr"
        self.assertEqual(Path(r["path"]), path)
        self.assertEqual(r["source"], "default")                # the version it read, said back
        self.assertEqual(zarr_utils.read_axes(str(path)), ["t", "z", "y", "x"])
        full = np.zeros((1, 1, 21, 26), dtype=np.uint32)
        full[0, 0, 5:16, 3:18] = block
        levels, _ = zarr_utils.open_as_zarr(str(path), as_dask=False)
        self.assertEqual(len(levels), 3)                        # as many as the image
        for lv in range(3):
            np.testing.assert_array_equal(np.asarray(levels[lv][:]), full[..., ::2 ** lv, ::2 ** lv],
                                          err_msg=f"level {lv}")
        posts = [b for p, b in self.seen if p == "/api/viewer/scratch-layer"]
        self.assertEqual(posts, [{"projectUid": fake.PROJECT_UID, "imageUid": fake.IMAGE_UID,
                                  "session": self.scratch.name, "kind": "labels", "name": "blobs",
                                  "valueName": "default",   # the version it was written on
                                  "t": [0, 1], "z": [0, 1]}])   # and the frame and plane: drawn only there
        # nothing but the layer was written, and nothing outside SCRATCH
        self.assertEqual(sorted(p.name for p in (path.parent).iterdir()), ["blobs.ome.zarr"])

    def test_a_second_show_under_the_name_replaces_it(self):
        bounds = {"Y": (0, 4), "X": (0, 4), "T": (0, 1), "Z": (0, 1)}
        self.show(np.ones((4, 4), np.uint32), bounds, name="blobs")
        r = self.show(np.full((4, 4), 7, np.uint32), bounds, name="blobs")
        levels, _ = zarr_utils.open_as_zarr(r["path"], as_dask=False)
        self.assertEqual(int(np.asarray(levels[0][:]).max()), 7)
        self.assertEqual(len([p for p, _ in self.seen if p == "/api/viewer/scratch-layer"]), 2)

    def test_refusals_write_nothing(self):
        with self.assertRaisesRegex(ValueError, "name"):
            self.show(np.ones((2, 2), int), {"Y": (0, 2), "X": (0, 2)}, name="../x")
        with self.assertRaisesRegex(ValueError, "kind"):
            self.show(np.ones((2, 2), int), {"Y": (0, 2), "X": (0, 2)}, kind="volume")
        with self.assertRaisesRegex(ValueError, "does not fit"):
            self.show(np.ones((3, 3), int), {"Y": (0, 2), "X": (0, 2)})
        with self.assertRaisesRegex(KeyError, "image version 'denoised'"):
            self.show(np.ones((2, 2), int), {"Y": (0, 2), "X": (0, 2)}, source="denoised")
        self.assertFalse((self.scratch / "layers").exists())
        self.assertEqual([p for p, _ in self.seen if p == "/api/viewer/scratch-layer"], [])


class ShowImageLayerTest(_FakeImageCase):
    """`show_layer(kind="image")` (S4): one channel in place of a source channel — a channel-less store
    at the image's geometry and dtype under `layers/<imageUid>/image/`, as the AF preview's per-channel
    store, and the POST naming the channel it replaces."""

    def test_the_image_layer_is_one_channel_at_the_image_geometry_and_announced(self):
        block = (np.arange(11 * 15, dtype=np.float64).reshape(11, 15) * 3)   # whole values: they fit uint16
        region = {"xy": {"X": [3, 18], "Y": [5, 16]}, "z": 0, "t": 0, "ndisplay": 2}
        r = self.show(block, region, kind="image", name="denoised", channel="CD8")
        path = self.scratch / "layers" / fake.IMAGE_UID / "image" / "denoised.ome.zarr"
        self.assertEqual((Path(r["path"]), r["kind"], r["channel"]), (path, "image", 1))
        # channel-less, like `{vn}__preview_af_ch{N}.ome.zarr`: the slab swaps it in for one channel
        self.assertEqual(zarr_utils.read_axes(str(path)), ["t", "z", "y", "x"])
        full = np.zeros((1, 1, 21, 26), dtype=np.uint16)
        full[0, 0, 5:16, 3:18] = block
        levels, _ = zarr_utils.open_as_zarr(str(path), as_dask=False)
        self.assertEqual(len(levels), 3)
        for lv in range(3):
            got = np.asarray(levels[lv][:])
            self.assertEqual(got.dtype, np.uint16, f"level {lv}: the source image's dtype")
            np.testing.assert_array_equal(got, full[..., ::2 ** lv, ::2 ** lv], err_msg=f"level {lv}")
        posts = [b for p, b in self.seen if p == "/api/viewer/scratch-layer"]
        self.assertEqual(posts, [{"projectUid": fake.PROJECT_UID, "imageUid": fake.IMAGE_UID,
                                  "session": self.scratch.name, "kind": "image", "name": "denoised",
                                  "valueName": "default", "channel": 1, "t": [0, 1], "z": [0, 1]}])

    def test_the_channel_by_index_and_a_labels_layer_of_the_same_name_beside_it(self):
        bounds = {"Y": (0, 4), "X": (0, 4), "T": (0, 1), "Z": (0, 1)}
        r = self.show(np.full((4, 4), 9, np.uint16), bounds, kind="image", name="blobs", channel=0)
        self.assertEqual(r["channel"], 0)
        self.show(np.ones((4, 4), np.uint32), bounds, name="blobs")
        kinds = self.scratch / "layers" / fake.IMAGE_UID
        self.assertEqual(sorted(p.name for p in kinds.iterdir()), ["image", "labels"])
        self.assertEqual([b["kind"] for p, b in self.seen if p == "/api/viewer/scratch-layer"], ["image", "labels"])

    def test_image_refusals_write_nothing(self):
        b = {"Y": (0, 2), "X": (0, 2)}
        with self.assertRaisesRegex(ValueError, "needs channel"):
            self.show(np.ones((2, 2)), b, kind="image")
        with self.assertRaisesRegex(ValueError, "a labels layer has none"):
            self.show(np.ones((2, 2), int), b, channel=0)
        with self.assertRaisesRegex(ValueError, "'CD3' is not one of CD4, CD8"):
            self.show(np.ones((2, 2)), b, kind="image", channel="CD3")
        with self.assertRaisesRegex(ValueError, "outside the image's 0..1"):
            self.show(np.ones((2, 2)), b, kind="image", channel=2)
        with self.assertRaisesRegex(ValueError, "a channel index or name"):
            self.show(np.ones((2, 2)), b, kind="image", channel=1.0)
        # values the uint16 source cannot hold unchanged: refused with how to fit them, never rounded
        for bad in (np.full((2, 2), 0.5), -np.ones((2, 2)), np.full((2, 2), 70000), np.full((2, 2), np.nan)):
            with self.assertRaisesRegex(ValueError, r"uint16 .*np\.clip"):
                self.show(bad, b, kind="image", channel=0)
        with self.assertRaisesRegex(ValueError, "no C axis"):
            self.show(np.ones((2, 2, 2)), b, kind="image", channel=0)
        self.assertFalse((self.scratch / "layers").exists())
        self.assertEqual([p for p, _ in self.seen if p == "/api/viewer/scratch-layer"], [])


class PixelsLabelsFixtureTest(unittest.TestCase):
    """`pixels` / `labels` open the stores the backend's meta names, on a fixture that has both."""

    def test_pixels_and_labels_open_the_named_stores(self):
        fx = fixture_for("image-store", "label-store")
        with open(os.path.join(fx.dir, "ccid.json"), encoding="utf-8") as f:
            ccid = json.load(f)   # the filenames the backend's accessors would resolve
        img = os.path.join(fx.image_dir, ccid["filepath"]["default"])
        lab = os.path.join(fx.dir, "labels", ccid["labels"][fx.value_name][0])
        im = ImageView.__new__(ImageView)   # its meta as the backend serves it; no project needed
        im.name, im._meta = fx.uid, {"activeValueName": "default", "imagePaths": {"default": img},
                                     "labelPaths": {fx.value_name: lab}}
        px = im.pixels()
        self.assertEqual((px.kind, px.value_name, px.path), ("image", "default", img))
        self.assertIn("C", px.axes)
        self.assertEqual(len(px[0].shape), len(px.axes))
        lb = im.labels(fx.value_name)
        self.assertEqual((lb.kind, lb.value_name), ("labels", fx.value_name))
        self.assertGreater(int(np.asarray(lb[0][:]).max()), 0)   # its cells
        with self.assertRaisesRegex(KeyError, "segmentation 'nope'"):
            im.labels("nope")



class WriteRegionLevelsWithoutASourceTest(unittest.TestCase):
    """`zarr_utils.write_region_levels` with no source image (`im_path=None`): the defaults its
    docstring names — one level, zarr v2 with the house chunk separator, the full-image geometry, the
    block at its bounds and 0 elsewhere."""

    def test_defaults(self):
        with tempfile.TemporaryDirectory() as d:
            out = os.path.join(d, "x.ome.zarr")
            block = np.arange(1, 7, dtype=np.uint32).reshape(2, 3)
            zarr_utils.write_region_levels(out, block, ["y", "x"], (5, 6), {"Y": (1, 3), "X": (2, 5)}, None, "labels")
            self.assertTrue(os.path.isfile(os.path.join(out, ".zgroup")))        # zarr v2
            self.assertTrue(os.path.isfile(os.path.join(out, "0", ".zarray")))
            with open(os.path.join(out, "0", ".zarray"), encoding="utf-8") as f:
                self.assertEqual(json.load(f).get("dimension_separator", "."),
                                 zarr_utils.CHUNK_SEPARATORS[zarr_utils.CHUNK_SEPARATOR_DEFAULT])
            levels, _ = zarr_utils.open_as_zarr(out, as_dask=False)
            self.assertEqual(len(levels), 1)
            full = np.zeros((5, 6), dtype=np.uint32)
            full[1:3, 2:5] = block
            np.testing.assert_array_equal(np.asarray(levels[0][:]), full)


class LayerChannelTest(unittest.TestCase):
    """A channel name resolves as the CHANNEL_NAMES_PLAN rule says: any case, and a name on two
    channels is refused, never first-wins."""

    def test_a_name_matches_in_any_case(self):
        self.assertEqual(layers.layer_channel("cd8", ["CD4", "CD8"], 2), 1)

    def test_a_name_on_two_channels_is_refused(self):
        with self.assertRaisesRegex(ValueError, "names channels 0, 2; pass the index"):
            layers.layer_channel("GFP", ["GFP", "CD8", "gfp"], 3)

    def test_an_unknown_name_lists_the_channels(self):
        with self.assertRaisesRegex(ValueError, "'CD3' is not one of CD4, CD8"):
            layers.layer_channel("CD3", ["CD4", "CD8"], 2)


if __name__ == "__main__":
    unittest.main()
