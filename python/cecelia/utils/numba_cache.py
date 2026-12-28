"""
Import a numba library with its compiled functions kept on disk between processes.

umap and stumpy compile their functions with `cache` unset, so every task process compiles them again:
about 80% of a small clustering run. `import_compiled("umap.umap_")` turns the cache on for functions that
leave `cache` unset, during that import only. A library's own `cache=False` stands.

numba's own cache is not used as it is, for three reasons:
- its index and numbered data files are written separately, so two first runs at once can leave an entry
  naming the other's function. Here each compiled function is one file, named by its whole key and checked
  against it when read;
- an unreadable entry or a full disk raises, which would fail every later run. Here any problem with the
  cache means the function is compiled as if there were none;
- an entry notices a change in its own source file, not in a library it calls (umap inlines pynndescent).
  Here the folder is named by the versions of all of them.
"""
import contextlib
import hashlib
import importlib
import importlib.metadata
import os
import pickle
import re
import sys
import warnings

from cecelia.utils.atomic_io import write_atomic

# Libraries whose compiled code can end up in an entry.
_LIBRARIES = ("numba", "llvmlite", "numpy", "scipy", "scikit-learn", "umap-learn", "pynndescent", "stumpy")
_FORMAT = 1                                  # of an entry file
_ADDRESS = re.compile(r" at 0x[0-9a-f]+", re.I)


def cache_root() -> str:
    """The per-user cache folder, for the installed library versions."""
    from numba.misc.appdirs import AppDirs   # numba's own copy; it follows XDG_CACHE_HOME

    def version(name):
        try:
            return importlib.metadata.version(name)
        except importlib.metadata.PackageNotFoundError:
            return "-"

    versions = [f"{name}={version(name)}" for name in _LIBRARIES]
    tag = hashlib.sha256("|".join([str(_FORMAT), sys.version, *versions]).encode()).hexdigest()[:16]
    return os.path.join(AppDirs(appname="cecelia", appauthor=False).user_cache_dir, "numba", tag)


def _entry_cache(root):
    """The cache class numba's dispatcher gets, writing under `root`."""
    from numba.core import sigutils
    from numba.core.caching import FunctionCache

    class EntryCache(FunctionCache):
        def _entry(self, sig, codegen):
            """(path, key) of one compiled function; None when the key would not hold in another process
            (a function passed as an argument is typed by its address)."""
            if _ADDRESS.search(repr(sig)):
                return None
            stamp = self._impl.locator.get_source_stamp()
            source = os.path.abspath(self._py_func.__code__.co_filename)
            _, machine, code = self._index_key(sig, codegen)
            key = repr((source, self._impl.filename_base, stamp, repr(sig), machine, code))
            return os.path.join(root, hashlib.sha256(key.encode()).hexdigest() + ".bin"), key

        def load_overload(self, sig, target_context):
            try:
                target_context.refresh()
                entry = self._entry(sig, target_context.codegen())
                if entry is None or not os.path.exists(entry[0]):
                    return None
                with open(entry[0], "rb") as f:
                    digest, body = f.read(32), f.read()
                if hashlib.sha256(body).digest() != digest:
                    return None
                key, data = pickle.loads(body)
                if key != entry[1]:
                    return None
                result = self._impl.rebuild(target_context, data)
                return result if tuple(result.signature.args) == tuple(sigutils.normalize_signature(sig)[0]) else None
            except Exception:
                return None

        def save_overload(self, sig, data):
            try:
                with warnings.catch_warnings():
                    warnings.simplefilter("ignore")      # "cannot cache …": it compiles each time, as before
                    if not self._impl.check_cachable(data):
                        return
                entry = self._entry(sig, data.codegen)
                if entry is None:
                    return
                body = pickle.dumps((entry[1], self._impl.reduce(data)), protocol=pickle.HIGHEST_PROTOCOL)
                with write_atomic(entry[0], "wb") as f:
                    f.write(hashlib.sha256(body).digest() + body)
            except Exception:
                return

    return EntryCache


@contextlib.contextmanager
def _caching(root):
    import numba
    from numba.core import caching, dispatcher

    entry_cache = _entry_cache(root)

    def make_cache(py_func):
        try:
            return entry_cache(py_func)
        except Exception:                    # e.g. a function with no source file
            return caching.NullCache()

    def cached_by_default(decorator):
        def wrapped(*args, **kwargs):
            kwargs.setdefault("cache", True)
            return decorator(*args, **kwargs)
        return wrapped

    saved = numba.jit, numba.njit, dispatcher.FunctionCache, numba.config.CACHE_DIR
    numba.jit, numba.njit = cached_by_default(numba.jit), cached_by_default(numba.njit)
    dispatcher.FunctionCache, numba.config.CACHE_DIR = make_cache, root
    try:
        yield
    finally:
        numba.jit, numba.njit, dispatcher.FunctionCache, numba.config.CACHE_DIR = saved


def import_compiled(module: str):
    """Import `module` (once per process) with its numba functions cached on disk; returns it. Call it before
    anything else imports `module`: functions compile, or load, as it is imported."""
    if module in sys.modules:
        return sys.modules[module]
    try:
        root = cache_root()
        os.makedirs(root, exist_ok=True)
        caching = _caching(root) if os.access(root, os.W_OK) else contextlib.nullcontext()
    except Exception:                        # no home, a read-only one
        caching = contextlib.nullcontext()
    with caching:
        return importlib.import_module(module)
