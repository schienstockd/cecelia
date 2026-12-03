"""A legacy store whose OME-XML sits at the store root (pre-0.3 bioformats2raw: `<store>/METADATA.ome.xml`,
no `OME/` dir) still has its calibration read by the migrate — `ome_xml_utils.load_ome_xml` probes the same
two locations in the same order. Reading only `OME/` gave `{}` meta: scale 1.0, no TimeIncrement, and a
time-lapse classed 'static'."""
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import cecelia.utils.legacy_migrate as lm

_XML = ('<OME><Image><Pixels SizeC="2" SizeT="5" SizeZ="3" SizeX="8" SizeY="8" '
        'PhysicalSizeX="0.5" PhysicalSizeXUnit="µm" PhysicalSizeY="0.5" PhysicalSizeYUnit="µm" '
        'PhysicalSizeZ="2" PhysicalSizeZUnit="µm" TimeIncrement="30" TimeIncrementUnit="s"/></Image></OME>')


class TestStoreOmeXml(unittest.TestCase):
    def test_root_level_sidecar_is_found(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp) / "ccidImage.ome.zarr"
            store.mkdir()
            (store / "METADATA.ome.xml").write_text(_XML, encoding="utf-8")
            m = lm.read_ome_meta(lm.store_ome_xml(store))
        self.assertEqual(m["SizeT"], 5)
        self.assertEqual(m["PhysicalSizeZ"], 2.0)
        self.assertEqual(m["TimeIncrement"], 30.0)

    def test_ome_dir_wins_over_root(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp) / "s.ome.zarr"
            (store / "OME").mkdir(parents=True)
            (store / "OME" / "METADATA.ome.xml").write_text(_XML, encoding="utf-8")
            (store / "METADATA.ome.xml").write_text(_XML.replace('SizeT="5"', 'SizeT="1"'),
                                                     encoding="utf-8")
            self.assertEqual(lm.read_ome_meta(lm.store_ome_xml(store))["SizeT"], 5)

    def test_no_sidecar_names_the_canonical_location(self):
        # neither file: the canonical OME/ path (the OME-ZARR layout), which read_ome_meta reads as {}
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp) / "s.ome.zarr"
            store.mkdir()
            self.assertEqual(lm.store_ome_xml(store), store / "OME" / "METADATA.ome.xml")

    def test_scan_with_no_image_file_is_uncalibrated_not_unreadable(self):
        # no filepath recorded and no store on disk: no OME-XML to look for, so the image is listed
        # as missing data + no calibration, not as a scan failure
        with tempfile.TemporaryDirectory() as tmp:
            proj = Path(tmp) / "proj"
            (proj / "ANALYSIS" / "0" / "img1").mkdir(parents=True)
            d1 = proj / "ANALYSIS" / "1" / "img1"
            d1.mkdir(parents=True)
            (d1 / "ccid.type").write_text("CciaImage", encoding="utf-8")
            rds = {"img1": {"meta": {"name": "img1"}, "attr": {}, "active": {}, "filepath": {},
                            "labels": {}, "labelprops": {}, "channels": {}}}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                img = lm.scan_project(str(proj))["images"][0]
        self.assertIn("no calibration metadata found", img["warnings"])
        self.assertFalse(any(w.startswith("could not read") for w in img["warnings"]))

    def test_scan_reads_root_level_calibration(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = Path(tmp) / "proj"
            store = proj / "ANALYSIS" / "0" / "img1" / "ccidImage.ome.zarr"
            store.mkdir(parents=True)
            (store / "METADATA.ome.xml").write_text(_XML, encoding="utf-8")
            d1 = proj / "ANALYSIS" / "1" / "img1"
            d1.mkdir(parents=True)
            (d1 / "ccid.type").write_text("CciaImage", encoding="utf-8")
            rds = {"img1": {"meta": {"name": "img1"}, "attr": {}, "active": {},
                            "filepath": {"default": "ccidImage.ome.zarr"}, "labels": {},
                            "labelprops": {}, "channels": {}}}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                out = lm.scan_project(str(proj))
        img = out["images"][0]
        self.assertEqual(img["kind"], "live")
        self.assertEqual(img["size"]["SizeT"], 5)
        self.assertNotIn("no calibration metadata found", img["warnings"])

    def test_migrate_image_reads_root_level_calibration(self):
        with tempfile.TemporaryDirectory() as tmp:
            proj = Path(tmp) / "proj"
            store = proj / "ANALYSIS" / "0" / "img1" / "ccidImage.ome.zarr"
            store.mkdir(parents=True)
            (store / "METADATA.ome.xml").write_text(_XML, encoding="utf-8")
            d1 = proj / "ANALYSIS" / "1" / "img1"
            d1.mkdir(parents=True)
            (d1 / "ccid.type").write_text("CciaImage", encoding="utf-8")
            rds = {"img1": {"meta": {"name": "img1", "class": "CciaImage"}, "attr": {}, "active": {},
                            "filepath": {"default": "ccidImage.ome.zarr"}, "labels": {},
                            "labelprops": {}, "channels": {}}}
            with mock.patch.object(lm, "read_rds", return_value=rds):
                out = lm.migrate_image(str(proj), "img1", str(Path(tmp) / "new" / "0" / "img1"),
                                       str(Path(tmp) / "new" / "1" / "img1"), mode="symlink")
        self.assertEqual(out["kind"], "live")
        self.assertEqual(out["meta"]["PhysicalSizeZ"], 2.0)
        self.assertEqual(out["meta"]["TimeIncrement"], 30.0)


if __name__ == "__main__":
    unittest.main()
