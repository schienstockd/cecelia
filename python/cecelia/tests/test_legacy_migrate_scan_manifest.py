"""The legacy-import preview: `read_ome_meta` on a spec-shaped OME-XML, and the per-image manifest
`scan_project` builds from a hand-made legacy project.

Expected values come from definitions, not from the code's output:
  * OME-XML schema (2016-06): `Pixels` carries `Size{C,T,Z,X,Y}` as integers; every
    `PhysicalSize{X,Y,Z}Unit` defaults to "µm" when the attribute is absent (UnitsLength default);
    `TimeIncrementUnit` is a UnitsTime string such as "s".
  * 1 nm = 1e-3 µm.
  * Legacy cecelia `track_id`: 0 or NaN means "not in a track"; every other value is one track.
"""
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import numpy as np
import pandas as pd
import anndata as ad

import cecelia.utils.legacy_migrate as lm

_NS = "http://www.openmicroscopy.org/Schemas/OME/2016-06"


def _pixels_xml(attrs: str) -> str:
    # namespaced the way bioformats2raw writes it: the Pixels tag parses as "{ns}Pixels"
    return (f'<?xml version="1.0" encoding="UTF-8"?><OME xmlns="{_NS}"><Image ID="Image:0" Name="x">'
            f'<Pixels ID="Pixels:0" DimensionOrder="XYZCT" Type="uint16" {attrs}/></Image></OME>')


def _meta(attrs: str) -> dict:
    with tempfile.TemporaryDirectory() as tmp:
        p = Path(tmp) / "METADATA.ome.xml"
        p.write_text(_pixels_xml(attrs), encoding="utf-8")
        return lm.read_ome_meta(p)


class TestReadOmeMetaSpecShaped(unittest.TestCase):
    def test_every_size_attribute_is_read_as_an_integer(self):
        m = _meta('SizeC="3" SizeT="7" SizeZ="11" SizeX="512" SizeY="256"')
        self.assertEqual({k: m[k] for k in ("SizeC", "SizeT", "SizeZ", "SizeX", "SizeY")},
                         {"SizeC": 3, "SizeT": 7, "SizeZ": 11, "SizeX": 512, "SizeY": 256})

    def test_unitless_x_is_micrometres_so_a_nm_z_is_converted_into_um(self):
        # no PhysicalSizeXUnit / PhysicalSizeYUnit: both are µm by the schema default; Z is 2000 nm = 2 µm
        m = _meta('SizeC="1" SizeT="1" SizeZ="4" SizeX="8" SizeY="8" PhysicalSizeX="0.5" '
                  'PhysicalSizeY="0.25" PhysicalSizeZ="2000" PhysicalSizeZUnit="nm"')
        self.assertAlmostEqual(m["PhysicalSizeZ"], 2.0)
        self.assertNotIn("PhysicalSizeZUnit", m)
        self.assertEqual(m["PhysicalSizeX"], 0.5)
        self.assertEqual(m["PhysicalSizeY"], 0.25)
        self.assertNotIn("PhysicalSizeYUnit", m)

    def test_unitless_x_with_explicit_um_y_keeps_y(self):
        m = _meta('PhysicalSizeX="0.5" PhysicalSizeY="0.25" PhysicalSizeYUnit="µm"')
        self.assertEqual(m["PhysicalSizeY"], 0.25)
        self.assertNotIn("PhysicalSizeYUnit", m)

    def test_time_increment_unit_is_kept(self):
        m = _meta('SizeT="5" TimeIncrement="30" TimeIncrementUnit="s"')
        self.assertEqual(m["TimeIncrement"], 30.0)
        self.assertEqual(m["TimeIncrementUnit"], "s")

    def test_y_in_nm_is_converted_into_the_x_unit(self):
        m = _meta('PhysicalSizeX="0.5" PhysicalSizeXUnit="µm" PhysicalSizeY="250" PhysicalSizeYUnit="nm"')
        self.assertAlmostEqual(m["PhysicalSizeY"], 0.25)
        self.assertNotIn("PhysicalSizeYUnit", m)

    def test_a_unit_with_no_size_adds_nothing(self):
        # a Z unit attribute without a PhysicalSizeZ: there is no Z size to convert or tag
        m = _meta('PhysicalSizeX="0.5" PhysicalSizeXUnit="µm" PhysicalSizeZUnit="nm"')
        self.assertNotIn("PhysicalSizeZ", m)
        self.assertNotIn("PhysicalSizeZUnit", m)

    def test_unknown_x_unit_leaves_a_um_z_unconverted_and_named(self):
        # X in a unit with no µm factor: Z (µm) cannot be stated in it, so it keeps its value + unit
        m = _meta('PhysicalSizeX="0.5" PhysicalSizeXUnit="pc" PhysicalSizeZ="2" PhysicalSizeZUnit="µm"')
        self.assertEqual(m["PhysicalSizeUnit"], "pc")
        self.assertEqual(m["PhysicalSizeZ"], 2.0)
        self.assertEqual(m["PhysicalSizeZUnit"], "µm")

    def test_no_pixels_element_is_empty(self):
        self.assertEqual(_meta_raw(f'<OME xmlns="{_NS}"><Image ID="Image:0"/></OME>'), {})


def _meta_raw(xml: str) -> dict:
    with tempfile.TemporaryDirectory() as tmp:
        p = Path(tmp) / "METADATA.ome.xml"
        p.write_text(xml, encoding="utf-8")
        return lm.read_ome_meta(p)


def _project(tmp, uids):
    """A legacy project: ANALYSIS/0/<uid>/ (image data) + ANALYSIS/1/<uid>/ccid.type (metadata)."""
    proj = Path(tmp) / "proj"
    for uid in uids:
        (proj / "ANALYSIS" / "0" / uid).mkdir(parents=True, exist_ok=True)
        d1 = proj / "ANALYSIS" / "1" / uid
        d1.mkdir(parents=True, exist_ok=True)
        (d1 / "ccid.type").write_text("CciaImage", encoding="utf-8")
    return proj


def _store(proj, uid, name, pixels_attrs):
    """An image store under ANALYSIS/0/<uid>/; with an OME-XML sidecar unless `pixels_attrs` is None."""
    store = proj / "ANALYSIS" / "0" / uid / name
    (store / "OME").mkdir(parents=True)
    if pixels_attrs is not None:
        (store / "OME" / "METADATA.ome.xml").write_text(_pixels_xml(pixels_attrs), encoding="utf-8")
    return store


def _rec(**kw):
    r = {"meta": {}, "attr": {}, "active": {}, "filepath": {}, "labels": {}, "labelprops": {},
         "channels": {}}
    r.update(kw)
    return r


class TestScanProjectManifest(unittest.TestCase):
    def test_track_count_excludes_zero_and_nan(self):
        # track_id 1,1,2,0,NaN,3,3 -> tracks {1,2,3}
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            lp = proj / "ANALYSIS" / "1" / "img1" / "labelProps"
            lp.mkdir()
            obs = pd.DataFrame({"track_id": [1.0, 1.0, 2.0, 0.0, np.nan, 3.0, 3.0]},
                               index=[str(i) for i in range(7)])
            ad.AnnData(X=np.zeros((7, 1), dtype=np.float32), obs=obs).write_h5ad(lp / "cells.h5ad")
            rds = {"img1": _rec(labelprops={"cells": "cells.h5ad"})}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["segmentation"], ["cells"])
        self.assertEqual(img["tracking"], {"cells": 3})
        self.assertFalse(img["excluded"]["hmm"])

    def test_untracked_segmentation_has_no_tracking_entry_and_hmm_is_flagged(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            lp = proj / "ANALYSIS" / "1" / "img1" / "labelProps"
            lp.mkdir()
            obs = pd.DataFrame({"live.cell.hmm.state": [1, 2]}, index=["0", "1"])
            ad.AnnData(X=np.zeros((2, 1), dtype=np.float32), obs=obs).write_h5ad(lp / "cells.h5ad")
            rds = {"img1": _rec(labelprops={"cells": "cells.h5ad"})}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["tracking"], {})
        self.assertTrue(img["excluded"]["hmm"])

    def test_clustering_and_gating_files_are_reported_as_excluded(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            d1 = proj / "ANALYSIS" / "1" / "img1"
            (d1 / "labelProps").mkdir()
            (d1 / "labelProps" / "cells.sc.h5ad").write_bytes(b"")
            (d1 / "populations").mkdir()
            (d1 / "populations" / "gates.json").write_text("{}", encoding="utf-8")
            with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["excluded"], {"clustering": True, "gating": True, "hmm": False})
        self.assertFalse(any(w.startswith("could not read") for w in img["warnings"]))

    def test_nothing_excluded_when_no_such_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            d1 = proj / "ANALYSIS" / "1" / "img1"
            (d1 / "labelProps").mkdir()
            (d1 / "labelProps" / "cells.h5ad").write_bytes(b"")
            (d1 / "populations").mkdir()
            (d1 / "populations" / "notes.txt").write_text("", encoding="utf-8")
            with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["excluded"], {"clustering": False, "gating": False, "hmm": False})

    def test_record_without_filepath_key_falls_back_to_the_store_on_disk(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            store = proj / "ANALYSIS" / "0" / "img1" / "ccidImage.ome.zarr"
            (store / "OME").mkdir(parents=True)
            (store / "OME" / "METADATA.ome.xml").write_text(
                _pixels_xml('SizeC="2" SizeT="1" SizeZ="3" SizeX="8" SizeY="6" PhysicalSizeX="1"'),
                encoding="utf-8")
            rec = _rec(meta={"name": "Mouse 1"})
            del rec["filepath"]
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["image_variant"], "ccidImage.ome.zarr")
        self.assertEqual(img["name"], "Mouse 1")
        self.assertEqual(img["kind"], "static")
        self.assertEqual(img["size"], {"SizeC": 2, "SizeT": 1, "SizeZ": 3, "SizeX": 8, "SizeY": 6})
        self.assertEqual(img["warnings"], [])

    def test_live_image_without_frame_interval_is_warned(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            store = proj / "ANALYSIS" / "0" / "img1" / "a.zarr"
            (store / "OME").mkdir(parents=True)
            (store / "OME" / "METADATA.ome.xml").write_text(_pixels_xml('SizeT="4"'), encoding="utf-8")
            rec = _rec(filepath={"default": "a.zarr"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["kind"], "live")
        self.assertEqual(img["image_variant"], "a.zarr")
        self.assertEqual(img["warnings"], ["no frame interval in metadata (set it in the app)"])

    def test_active_filepath_names_the_variant_and_default_store_gives_calibration(self):
        # the active variant (`active.filepath`) is what transfers; the calibration comes from the
        # default (as-imported) store, which carries the OME-XML
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            _store(proj, "img1", "a.zarr", 'SizeT="4" TimeIncrement="10"')
            _store(proj, "img1", "b.zarr", None)
            rec = _rec(active={"filepath": "corrected"},
                       filepath={"default": "a.zarr", "corrected": "b.zarr"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["image_variant"], "b.zarr")
        self.assertEqual(img["kind"], "live")
        self.assertEqual(img["warnings"], [])

    def test_active_key_missing_from_filepath_falls_back_to_default(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            _store(proj, "img1", "a.zarr", 'SizeT="2" TimeIncrement="10"')
            _store(proj, "img1", "ccidImage.ome.zarr", None)
            rec = _rec(active={"filepath": "gone"}, filepath={"default": "a.zarr"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["image_variant"], "a.zarr")
        self.assertEqual(img["kind"], "live")
        self.assertEqual(img["warnings"], [])

    def test_recorded_file_missing_falls_back_to_ccidimage_zarr(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            _store(proj, "img1", "ccidImage.zarr", 'SizeT="1"')
            rec = _rec(filepath={"corrected": "gone.zarr"}, active={"filepath": "corrected"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["image_variant"], "ccidImage.zarr")
        self.assertEqual(img["kind"], "static")
        self.assertEqual(img["warnings"], [])

    def test_recorded_file_missing_with_no_fallback_is_named_and_warned(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            rec = _rec(filepath={"default": "gone.zarr"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["image_variant"], "gone.zarr")
        self.assertEqual(img["warnings"], ["image data not found on disk", "no calibration metadata found"])

    def test_no_size_t_is_static(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            _store(proj, "img1", "a.zarr", 'SizeZ="5"')
            with mock.patch.object(lm, "read_rds",
                                   return_value={"img1": _rec(filepath={"default": "a.zarr"})}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["kind"], "static")

    def test_record_with_only_some_keys_and_uid_missing_from_rds(self):
        # read_ccid_rds.R emits only the tags a record has; a uid R could not read is absent
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1", "img2"])
            rds = {"img1": {"channels": {}}}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                imgs = lm.scan_project(str(proj))["images"]
        for img, uid in zip(imgs, ("img1", "img2")):
            self.assertEqual(img["uid"], uid)
            self.assertEqual(img["name"], uid)
            self.assertEqual(img["segmentation"], [])
            self.assertEqual(img["image_variant"], None)
            self.assertFalse(any(w.startswith("could not read") for w in img["warnings"]))

    def test_missing_labelprops_file_does_not_hide_the_next_segmentation(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            lp = proj / "ANALYSIS" / "1" / "img1" / "labelProps"
            lp.mkdir()
            obs = pd.DataFrame({"track_id": [5, 6]}, index=["0", "1"])
            ad.AnnData(X=np.zeros((2, 1), dtype=np.float32), obs=obs).write_h5ad(lp / "b.h5ad")
            rds = {"img1": _rec(labelprops={"a": "gone.h5ad", "b": "b.h5ad"})}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertEqual(img["segmentation"], ["a", "b"])
        self.assertEqual(img["tracking"], {"b": 2})

    def test_each_clustering_file_name_is_recognised(self):
        for name in ("tracks.clusters.cells.csv", "clusters.cells.csv"):
            with self.subTest(name=name), tempfile.TemporaryDirectory() as tmp:
                proj = _project(tmp, ["img1"])
                lp = proj / "ANALYSIS" / "1" / "img1" / "labelProps"
                lp.mkdir()
                (lp / name).write_bytes(b"")
                with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                    img = lm.scan_project(str(proj))["images"][0]
                self.assertTrue(img["excluded"]["clustering"])

    def test_no_populations_dir_is_not_gating(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertFalse(img["excluded"]["gating"])

    def test_only_cciaimage_dirs_are_scanned(self):
        # skipped: a dir with no ccid.type (sorted first), a non-image record, and macOS "._" /
        # dot-prefixed entries even when they carry a ccid.type
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            ana1 = proj / "ANALYSIS" / "1"
            (ana1 / "000aux").mkdir()
            (ana1 / "set1").mkdir()
            (ana1 / "set1" / "ccid.type").write_text("CciaImageSet", encoding="utf-8")
            for hidden in ("._img1", ".img9"):
                (ana1 / hidden).mkdir()
                (ana1 / hidden / "ccid.type").write_text("CciaImage", encoding="utf-8")
            with mock.patch.object(lm, "read_rds", return_value={}) as rr:
                out = lm.scan_project(str(proj))
        self.assertEqual(list(rr.call_args.args[0]), [ana1 / "img1" / "ccid.rds"])
        self.assertEqual([i["uid"] for i in out["images"]], ["img1"])

    def test_an_unreadable_image_is_listed_with_its_error(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            store = proj / "ANALYSIS" / "0" / "img1" / "a.zarr"
            (store / "OME").mkdir(parents=True)
            (store / "OME" / "METADATA.ome.xml").write_text("<OME><Image>", encoding="utf-8")
            rec = _rec(meta={"name": "Mouse 1"}, filepath={"default": "a.zarr"})
            with mock.patch.object(lm, "read_rds", return_value={"img1": rec}):
                img = lm.scan_project(str(proj))["images"][0]
        warning = img.pop("warnings")
        self.assertEqual(img, {"uid": "img1", "name": "img1", "kind": "static", "size": {},
                               "image_variant": None, "segmentation": [], "tracking": {},
                               "excluded": {"clustering": False, "gating": False, "hmm": False}})
        self.assertEqual(len(warning), 1)
        self.assertTrue(warning[0].startswith("could not read this image: ParseError: "), warning)

    def test_manifest_header_states_what_transfers(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                out = lm.scan_project(str(proj))
        out.pop("images")
        self.assertEqual(out, {"project_uid": "proj", "version": "1", "n_images": 1,
                               "transfers": ["image", "segmentation", "tracking"],
                               "not_transferred": ["clustering", "gating", "HMM"]})

    def test_no_image_selected_explains_how_many_entries_were_scanned(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            ana1 = proj / "ANALYSIS" / "1"
            (ana1 / "other").mkdir()
            (ana1 / ".DS_Store").write_bytes(b"")
            (ana1 / "._img1").write_bytes(b"")
            (ana1 / ".Trashes").mkdir()
            with mock.patch.object(lm, "read_rds", return_value={}):
                out = lm.scan_project(str(proj), uids=["nope"])
        self.assertEqual(out["images"], [])
        self.assertIn(f"No CciaImage found under {ana1} (2 entries scanned).", out["note"])

    def test_images_found_carry_no_note(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1"])
            with mock.patch.object(lm, "read_rds", return_value={"img1": _rec()}):
                out = lm.scan_project(str(proj))
        self.assertNotIn("note", out)

    def test_not_a_legacy_project(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = lm.scan_project(tmp)
            self.assertEqual(set(out), {"error", "images"})
            self.assertEqual(out["images"], [])
            (Path(tmp) / "ANALYSIS" / "1").mkdir(parents=True)
            out = lm.scan_project(tmp)
            self.assertEqual(set(out), {"error", "images"})
            self.assertEqual(out["images"], [])

    def test_rscript_and_selected_uids_reach_read_rds(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = _project(tmp, ["img1", "img2"])
            ana1 = proj / "ANALYSIS" / "1"
            with mock.patch.object(lm, "read_rds", return_value={}) as rr:
                out = lm.scan_project(str(proj), rscript="/opt/R/bin/Rscript", uids=["img2"])
        paths, rscript = rr.call_args.args
        self.assertEqual(rscript, "/opt/R/bin/Rscript")
        self.assertEqual(list(paths), [ana1 / "img2" / "ccid.rds"])
        self.assertEqual([i["uid"] for i in out["images"]], ["img2"])
        self.assertEqual(out["n_images"], 1)


if __name__ == "__main__":
    unittest.main()
