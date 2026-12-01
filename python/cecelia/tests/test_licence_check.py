"""The licence check: a new dependency must be GPL-3+ compatible (`licence_check.py`).

Lockfile excerpts are copied from the repo's own `pixi.lock`, `frontend/package-lock.json` and
`app/Manifest.toml`; the licence strings in `ClassifyTest` are ones those files really carry."""
from __future__ import annotations

import os
import pathlib
import tempfile
import unittest
from unittest import mock

from cecelia.effectiveness import read_events
from cecelia.effectiveness.licence_check import (Package, classify, flags_for, julia_licence, lockfiles_touched,
                                                 run_licence_check)

_PIXI_HEAD = "version: 7\npackages:\n"
_MKL = """- conda: https://conda.anaconda.org/conda-forge/win-64/mkl-2026.1.0-hac47afa_235.conda
  sha256: bb8abe071f73765446df62924031e6599577e8ac9003264dc4569e78c0fea16d
  md5: ace316c48c178d7faa403dee51e30c7b
  depends:
  - llvm-openmp >=22.1.8
  license: LicenseRef-IntelSimplifiedSoftwareOct2022
  license_family: Proprietary
  purls: []
  run_exports: {}
  size: 114686732
  timestamp: 1787725739779
"""
_OPENJDK = """- conda: https://conda.anaconda.org/conda-forge/win-64/openjdk-25.0.2-h56f2b75_26.conda
  sha256: a13178e1b567fdd349e58742d15e77956c646335930fffcd6e9b231f5bee688f
  md5: d08933b9c28df03fea8001170388cdf4
  depends:
  - ucrt >=10.0.20348.0
  license: GPL-2.0-or-later WITH Classpath-exception-2.0
  license_family: GPL
  purls: []
  run_exports: {}
  size: 199761699
  timestamp: 1787925045727
"""
_TIFFFILE = """- pypi: https://files.pythonhosted.org/packages/3f/9f/74f110b4271ded519c7add4341cbabc824de26817ff1c345b3109df9e99c/tifffile-2026.4.11-py3-none-any.whl
  name: tifffile
  version: 2026.4.11
  sha256: 9b94ffeddb39e97601af646345e8808f885773de01b299e480ed6d3a41509ec9
  requires_dist:
  - numpy>=2.0
"""
_NPM = """{"name": "frontend", "lockfileVersion": 3, "packages": {
  "": {"name": "frontend"},
  %s
}}"""
_DOMPURIFY = """"node_modules/dompurify": {"version": "3.5.0", "license": "(MPL-2.0 OR Apache-2.0)"}"""
_MARKED = """"node_modules/marked": {"version": "18.3.0", "license": "MIT"}"""
_MANIFEST = """julia_version = "1.12.1"
manifest_format = "2.0"

[[deps.Dates]]
deps = ["Printf"]
uuid = "ade2ca70-3891-5945-98fb-dc099432e06a"
version = "1.11.0"
%s"""
_DATAFRAMES = """
[[deps.DataFrames]]
git-tree-sha1 = "5fab31e2e01e70ad66e3e24c968c264d1cf166d6"
uuid = "a93c6f00-e57d-5684-b7b6-d8193f3e46c0"
version = "1.8.2"
"""


def _diff(*paths: str) -> str:
    return "".join(f"diff --git a/{p} b/{p}\n--- a/{p}\n+++ b/{p}\n@@ -1,1 +1,2 @@\n x\n+y\n" for p in paths)


class ClassifyTest(unittest.TestCase):
    def test_strings_the_lockfiles_carry(self):
        for lic in ("MIT", "BSD-3-Clause", "LGPL-2.1-or-later", "GPL-3.0-only WITH GCC-exception-3.1",
                    "GPL-2.0-or-later WITH Classpath-exception-2.0", "IJG AND BSD-3-Clause AND Zlib",
                    "GPL-2.0-only OR FTL", "(MPL-2.0 OR Apache-2.0)", "EPL-2.0 OR GPL-3.0-or-later",
                    "BSD-3-Clause AND 0BSD AND MIT AND Zlib AND CC0-1.0", "Apache-2.0 WITH LLVM-exception"):
            self.assertEqual(classify(lic), "ok", lic)
        self.assertEqual(classify("LicenseRef-IntelSimplifiedSoftwareOct2022"), "unknown")
        self.assertEqual(classify(None), "unknown")

    def test_gpl2_only_and_non_commercial_are_bad(self):
        for lic in ("GPL-2.0-only", "GPL-2.0", "CC-BY-NC-4.0", "MIT AND GPL-2.0-only",
                    "GNU General Public License v2 (GPLv2)"):
            self.assertEqual(classify(lic), "bad", lic)

    def test_free_text_names_from_pypi_metadata(self):
        # `License` / classifier values as installed distributions in the pixi env report them
        for lic in ("BSD", "BSD License", "MIT License", "Apache Software License", "BSD-3-Clause"):
            self.assertEqual(classify(lic), "ok", lic)


class FlagsTest(unittest.TestCase):
    def test_pixi_new_conda_and_pypi_packages(self):
        before = _PIXI_HEAD + _OPENJDK
        after = _PIXI_HEAD + _OPENJDK + _MKL + _TIFFFILE
        seen = []
        n, flags = flags_for("pixi.lock", before, after, lookup=lambda p: seen.append(p.name) or "BSD-3-Clause")
        self.assertEqual(n, 2)                         # openjdk was already there
        self.assertEqual(seen, ["tifffile"])           # pypi entry carries no licence → looked up
        self.assertEqual([(f.pkg.name, f.verdict) for f in flags], [("mkl", "unknown")])

    def test_a_relicensed_package_counts_and_says_what_it_was(self):
        after = _PIXI_HEAD + _OPENJDK.replace("GPL-2.0-or-later WITH", "GPL-2.0-only WITH")
        _, (f,) = flags_for("pixi.lock", _PIXI_HEAD + _OPENJDK, after, lookup=lambda p: None)
        self.assertEqual((f.pkg.name, f.verdict, f.was), ("openjdk", "bad", "GPL-2.0-or-later WITH Classpath-exception-2.0"))

    def test_npm(self):
        n, flags = flags_for("frontend/package-lock.json", _NPM % _MARKED, _NPM % f"{_MARKED},\n  {_DOMPURIFY}")
        self.assertEqual((n, flags), (1, []))

    def test_julia_stdlib_skipped_and_a_new_package_looked_up(self):
        n, (f,) = flags_for("app/Manifest.toml", _MANIFEST % "", _MANIFEST % _DATAFRAMES, lookup=lambda p: None)
        self.assertEqual((n, f.pkg.name, f.pkg.kind, f.verdict), (1, "DataFrames", "julia", "unknown"))

    def test_julia_licence_from_the_depot(self):
        with tempfile.TemporaryDirectory() as d:
            pkg = pathlib.Path(d, "packages", "DataFrames", "0Y1g5")
            pkg.mkdir(parents=True)
            (pkg / "LICENSE.md").write_text(   # the real file's opening lines
                "DataFrames.jl is licensed under the MIT License:\n\n> Copyright (c) 2012-2022: Harlan Harris\n>\n"
                "> Permission is hereby granted, free of charge, to any person obtaining\n", encoding="utf-8")
            self.assertEqual(julia_licence("DataFrames", depot=d), "MIT")
            self.assertIsNone(julia_licence("Missing", depot=d))


class RunTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.env = mock.patch.dict(os.environ, {"CECELIA_EFFECTIVENESS_LOG": str(pathlib.Path(self.tmp.name, "events.jsonl"))})
        self.env.start()

    def tearDown(self):
        self.env.stop()
        self.tmp.cleanup()

    def test_no_lockfile_skips_without_reading_git(self):
        def boom(_):
            raise AssertionError("read a lockfile")
        out = run_licence_check(_diff("app/src/x.jl"), versions=boom)
        self.assertIn("skipped — no lockfile changed", out)

    def test_flags_land_in_the_section_and_the_log(self):
        out = run_licence_check(_diff("pixi.lock", "app/src/x.jl"),
                                versions=lambda p: (_PIXI_HEAD + _OPENJDK, _PIXI_HEAD + _OPENJDK + _MKL),
                                lookup=lambda p: None)
        self.assertIn("`mkl` 2026.1.0 (conda): `LicenseRef-IntelSimplifiedSoftwareOct2022` — look it up", out)
        self.assertTrue(out.endswith("_Licence check: run_"))
        (ev,) = [e["payload"] for e in read_events() if e["event"] == "licence_check_run"]
        self.assertEqual((ev["lockfiles"], ev["packages_checked"], ev["warnings_emitted"]), (["pixi.lock"], 1, 1))

    def test_all_compatible_is_one_line(self):
        out = run_licence_check(_diff("frontend/package-lock.json"),
                                versions=lambda p: (_NPM % _MARKED, _NPM % f"{_MARKED},\n  {_DOMPURIFY}"))
        self.assertEqual(out, "_Licence check: run — 1 new package(s), all GPL-3+ compatible_")

    def test_lockfiles_touched_matches_each_manifest(self):
        self.assertEqual(lockfiles_touched(_diff("api/Manifest.toml", "pixi.toml", "frontend/package-lock.json")),
                         ["api/Manifest.toml", "frontend/package-lock.json"])


if __name__ == "__main__":
    unittest.main()
