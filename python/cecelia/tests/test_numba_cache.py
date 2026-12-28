"""`numba_cache.import_compiled` on a small library written for the test: what it keeps, and that a cache
it can't use never changes or fails a run. Expected values are the functions' own arithmetic."""
import importlib
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import numba

from cecelia.utils import numba_cache

_LIB = "numba_cache_probe_lib"
_SOURCE = """
import numba

@numba.njit("f8(f8)")
def at_import(x):
    return x + {add}

@numba.njit
def on_call(x):
    return x * 2

@numba.njit()
def on_call_other(x):
    return x * 3

@numba.njit(cache=False)
def opted_out(x):
    return x * 5

@numba.njit
def takes_function(f, x):
    return f(x)
"""


class NumbaCacheTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.lib, self.root = Path(tmp.name) / "lib", Path(tmp.name) / "cache"
        self.lib.mkdir()
        self.write_lib(1)
        for patch in (mock.patch.object(sys, "path", [str(self.lib), *sys.path]),
                      mock.patch.object(sys, "dont_write_bytecode", True),
                      mock.patch.object(numba_cache, "cache_root", lambda: str(self.root))):
            patch.start()
            self.addCleanup(patch.stop)
        self.addCleanup(sys.modules.pop, _LIB, None)

    def write_lib(self, add):
        (self.lib / f"{_LIB}.py").write_text(_SOURCE.format(add=add), encoding="utf-8")

    def load(self):
        """The library as a new process would get it."""
        sys.modules.pop(_LIB, None)
        importlib.invalidate_caches()
        return numba_cache.import_compiled(_LIB)

    def use(self):
        lib = self.load()
        self.assertEqual((lib.at_import(1.0), lib.on_call(4), lib.on_call_other(4), lib.opted_out(4)),
                         (2.0, 8, 12, 20))
        return lib

    def entries(self):
        return sorted(self.root.glob("*.bin"))

    @staticmethod
    def hits(fn):
        return sum(fn.stats.cache_hits.values())

    def test_a_second_process_loads_what_the_first_compiled(self):
        first = self.use()
        self.assertEqual([self.hits(f) for f in (first.at_import, first.on_call)], [0, 0])
        self.assertEqual(len(self.entries()), 3)          # opted_out keeps its own cache=False
        second = self.use()
        self.assertEqual([self.hits(f) for f in (second.at_import, second.on_call, second.on_call_other)],
                         [1, 1, 1])

    def test_a_damaged_entry_is_compiled_again_and_replaced(self):
        for damage in (b"", b"x" * 500, None):            # empty, garbage, one byte flipped
            self.use()
            for p in self.entries():
                good = p.read_bytes()
                p.write_bytes(good[:-1] + bytes([good[-1] ^ 1]) if damage is None else damage)
            self.assertEqual(self.hits(self.use().on_call), 0)
            self.assertEqual(self.hits(self.use().on_call), 1)

    def test_an_entry_under_another_functions_name_is_not_used(self):
        self.use()
        blobs = [p.read_bytes() for p in self.entries()]
        for p, blob in zip(self.entries(), blobs[1:] + blobs[:1]):
            p.write_bytes(blob)
        self.use()

    def test_a_changed_source_is_compiled_again(self):
        self.use()
        self.write_lib(10)
        self.assertEqual(self.load().at_import(1.0), 11.0)

    def test_a_function_passed_as_an_argument_is_not_kept(self):
        lib = self.load()
        before = len(self.entries())
        self.assertEqual(lib.takes_function(lib.opted_out, 2), 10)
        self.assertEqual(len(self.entries()), before)

    def test_a_folder_that_cannot_be_made_or_written_only_means_compiling(self):
        self.root.write_text("a file where the folder should be", encoding="utf-8")
        self.use()
        self.root.unlink()
        with mock.patch.object(numba_cache, "write_atomic", side_effect=OSError(28, "No space left on device")):
            self.use()
        self.assertEqual(self.entries(), [])

    def test_numba_is_left_as_it_was(self):
        from numba.core import dispatcher
        def state():
            return numba.jit, numba.njit, dispatcher.FunctionCache, numba.config.CACHE_DIR
        before = state()
        self.use()
        self.assertEqual(state(), before)
        with self.assertRaises(ImportError):
            numba_cache.import_compiled("no_such_module_for_numba_cache")
        self.assertEqual(state(), before)


class CacheRootTest(unittest.TestCase):
    def test_the_folder_changes_with_any_library_version(self):
        roots = {numba_cache.cache_root()}
        real = importlib.metadata.version
        for name in numba_cache._LIBRARIES:
            with mock.patch("importlib.metadata.version", lambda n, name=name: "0.0" if n == name else real(n)):
                roots.add(numba_cache.cache_root())
        self.assertEqual(len(roots), 1 + len(numba_cache._LIBRARIES))

    @unittest.skipUnless(sys.platform.startswith("linux"), "XDG_CACHE_HOME is Linux's")
    def test_it_follows_the_users_cache_folder(self):
        with mock.patch.dict(os.environ, {"XDG_CACHE_HOME": "/somewhere"}):
            self.assertTrue(numba_cache.cache_root().startswith("/somewhere/cecelia/numba/"))


if __name__ == "__main__":
    unittest.main()
