# RESULT-REVIEW: result-b2ef41f5
"""An edit step that drops the valid box makes drift padding count again, and the Methods text must say so.

Tissue fills the camera view on a canvas padded by drift correction. Measured on that image it has no edge; after a
Z-projection or a flip the padding is an edge. Both Methods sentences on padding name every such step.
"""
import importlib.util
import json
import os
import re
import tempfile
import unittest
from pathlib import Path

import numpy as np

_TASKS = Path(__file__).resolve().parents[3] / "app" / "src" / "tasks"

# how the sentence calls each step that writes an image without the box
_CALLED = dict(bin="binned", cropImage="cropped", flip="flipped", zProject="projected", tProject="projected",
               register="registered", resampleZ="resampled in Z", splitTissues="split into tissues")


def _runner(rel):
    path = _TASKS / rel
    spec = importlib.util.spec_from_file_location(path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


@unittest.skipUnless(_TASKS.is_dir(), f"task tree not present at {_TASKS}")
class PaddingDroppedByEditsTest(unittest.TestCase):

    def test_padding_is_an_edge_again_after_a_z_projection_or_a_flip(self):
        import anndata as ad
        import dask.array as da
        import ome_types
        import cecelia.utils.ome_xml_utils as ox
        import cecelia.utils.zarr_utils as zu
        from cecelia.utils.atomic_io import write_h5ad_atomic
        from cecelia.utils.label_props_utils import LabelPropsView
        t, z, n = 2, 2, 600
        xml = ('<OME xmlns="http://www.openmicroscopy.org/Schemas/OME/2016-06"><Image ID="Image:0"><Pixels ID="Pixels:0" '
               f'DimensionOrder="XYZCT" Type="uint8" SizeT="{t}" SizeC="1" SizeZ="{z}" SizeY="{n}" SizeX="{n}" '
               'PhysicalSizeX="1" PhysicalSizeY="1" PhysicalSizeZ="1"><Channel ID="Channel:0:0" Name="a" SamplesPerPixel="1"/>'
               '</Pixels></Image></OME>')
        at = np.arange(65, 536, 10)                              # the view is 60 to 540 on the canvas
        yx = np.stack(np.meshgrid(at, at, indexing="ij"), -1).reshape(-1, 2).astype(float)
        with tempfile.TemporaryDirectory() as td:
            src = os.path.join(td, "drift.ome.zarr")
            zu.create_multiscales(da.zeros((t, 1, z, n, n), dtype=np.uint8), src, axes=list("tczyx"), nscales=1)
            ox.save_meta_in_zarr(src, omexml=ome_types.from_xml(xml))
            zu.write_valid_box(src, ["Y", "X"], dict(Y=(60, 540), X=(60, 540)))
            made = dict(zProject=dict(op="max"), flip=dict(axis="X"))
            for step, params in made.items():
                _runner(f"editImages/{step}_run.py").run(dict(imPath=src, imOutPath=os.path.join(td, step), **params))
            for name, im in [("drift", src)] + [(s, os.path.join(td, s)) for s in made]:
                props = os.path.join(td, f"{name}.h5ad")
                a = ad.AnnData(np.zeros((t * len(yx), 1), np.float32))
                a.obs_names = np.arange(1, a.n_obs + 1).astype(str)
                a.obsm["spatial"] = np.tile(yx, (t, 1))
                a.uns["spatial_cols"] = ["centroid_y", "centroid_x"]
                a.obsm["temporal"] = np.repeat(np.arange(t), len(yx))[:, None].astype(float)
                a.uns["temporal_cols"] = ["centroid_t"]
                write_h5ad_atomic(a, props)
                _runner("spatialAnalysis/region_edge_run.py").run(dict(
                    imPath=im, propsPath=props, physicalSizes=[1.0, 1.0, 1.0], closeRadius=75.0, regionLabels=None,
                    fillHoles=True, distCol="d", edgePath=os.path.join(td, f"{name}.json"), maskPath=None))
                view = LabelPropsView(props)
                d = view.as_df()["d"].to_numpy(float)
                view.close()
                with self.subTest(image=name):
                    self.assertEqual(zu.read_valid_box(im) is None, name != "drift")
                    self.assertEqual(int(np.isfinite(d).sum()), 0 if name == "drift" else len(d))

    def test_the_methods_text_names_every_edit_step_that_drops_the_box(self):
        drops = [p.name[:-len("_run.py")] for p in sorted((_TASKS / "editImages").glob("*_run.py"))
                 if "VALID-BOX-EXEMPT:" in p.read_text(encoding="utf-8")]
        self.assertGreaterEqual(len(drops), 8)
        for task in ("regionEdge", "proximityProfile"):
            spec = json.loads((_TASKS / "spatialAnalysis" / f"{task}.json").read_text(encoding="utf-8"))
            text = " ".join(f if isinstance(f, str) else f["text"] for f in spec["methodsText"])
            said = re.search(r"unless (?:it|the image) was ([^.()]*) afterwards", text).group(1)
            for step in drops:
                with self.subTest(task=task, step=step):
                    self.assertIn(_CALLED[step], said)


if __name__ == "__main__":
    unittest.main()
