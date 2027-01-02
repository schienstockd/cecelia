"""The app runs on what the release ships: no shipped code imports a folder the release leaves out.

Both MCP servers start from a copy of `python/` and `mcp/` made the way `release.yml` packs them, and
no shipped Python file names an excluded module, inside a function included. `scripts/` is not read:
the development scripts in it use the tooling, and the app runs none of them.
"""
import ast
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(REPO / "scripts"), str(REPO / "scripts" / "architecture")]
try:
    import bundle_import_check as bundle
    from python_extract import imports
finally:
    del sys.path[:2]

ARGS = bundle.tar_args()
EXCLUDED = bundle.excluded(ARGS)
#: Excluded folders as import names: `python/` and `mcp/` are on an install's path.
MODULES = [e.split("/", 1)[1].replace("/", ".") for e in EXCLUDED if e.startswith(("python/", "mcp/"))]


def _ships(rel: str) -> bool:
    return not any(rel == e or rel.startswith(e + "/") for e in EXCLUDED)


def _shipped_python():
    for top in (a for a in ARGS if not a.startswith("-") and a != "scripts"):
        p = REPO / top
        for f in sorted(p.rglob("*.py")) if p.is_dir() else [p]:
            rel = f.relative_to(REPO).as_posix()
            if f.suffix == ".py" and f.is_file() and _ships(rel):
                yield rel


def excluded_imports(rel: str, source: str) -> list[str]:
    """The excluded modules the file `rel` imports, at the top or inside a function."""
    # `__init__` stays in the name: `imports` drops one part for the first dot of a relative import,
    # which is the file itself
    this = rel.split("/", 1)[1].removesuffix(".py").replace("/", ".") if rel.startswith(("python/", "mcp/")) else None
    found = set()
    for mod, names in imports(ast.parse(source, filename=rel), this):
        for name in [mod, *(f"{mod}.{n}" for n in names)]:
            found |= {m for m in MODULES if name == m or name.startswith(m + ".")}
    return sorted(found)


class BundleImportsTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def _copy(self):
        def left_out(folder, names):
            at = Path(folder).relative_to(REPO).as_posix()
            return [n for n in names if n == "__pycache__" or not _ships(f"{at}/{n}")]
        for top in ("python", "mcp"):
            shutil.copytree(REPO / top, self.root / top, ignore=left_out)

    def test_servers_start_from_what_ships(self):
        self._copy()
        self.assertFalse((self.root / "python" / "cecelia" / "effectiveness").exists())
        self.assertEqual(bundle.check(self.root), "")

    def test_check_sees_an_import_of_a_folder_left_out(self):
        # the environment's editable install has the folder, and must not supply it
        self._copy()
        with open(self.root / "mcp" / "cecelia_mcp" / "scratch.py", "a", encoding="utf-8") as f:
            f.write("\nimport cecelia.effectiveness\n")
        self.assertIn("No module named 'cecelia.effectiveness'", bundle.check(self.root))

    def test_no_shipped_file_imports_what_is_left_out(self):
        files = list(_shipped_python())
        for rel in ("app.py", "mcp/cecelia_mcp/server.py", "preview/preview_worker.py",
                    "python/cecelia/utils/zarr_utils.py"):
            self.assertIn(rel, files)
        self.assertTrue(any(f.startswith("app/src/tasks/") for f in files))
        bad = {rel: found for rel in files
               if (found := excluded_imports(rel, (REPO / rel).read_text(encoding="utf-8")))}
        self.assertEqual(bad, {}, "move what these need to cecelia.utils: an install doesn't have it")

    def test_every_way_to_write_the_import_is_seen(self):
        tool = ["cecelia.effectiveness"]
        for rel, source in (("app/src/tasks/x/y_run.py", "import cecelia.effectiveness.log"),
                            ("app.py", "from cecelia import effectiveness"),
                            ("app.py", "def f():\n    from cecelia.effectiveness import log"),
                            ("python/cecelia/__init__.py", "from . import effectiveness"),
                            ("python/cecelia/utils/__init__.py", "from ..effectiveness import log"),
                            ("python/cecelia/utils/x.py", "from ..effectiveness.log import read_events")):
            with self.subTest(rel=rel, source=source):
                self.assertEqual(excluded_imports(rel, source), tool)
        self.assertEqual(excluded_imports("app.py", "from cecelia import effectiveness_chart"), [])


if __name__ == "__main__":
    unittest.main()
