"""
Zarr I/O utilities for OME-ZARR and plain zarr stores.

Handles opening, reading, and writing zarr arrays with support for:
  - OME-ZARR multiscale groups (bioformats2raw output)
  - Flat multiscales stores (our own `create_multiscales` output — images and label sets)
  - Dask-backed lazy loading for large images
  - Multiscale pyramid creation with power-of-two downsampling

Zarr stores only. Source formats (TIFF, …) are converted by the import task (bioformats2raw) before
anything here reads a pixel; reading a source file's *metadata* lives in `ome_xml_utils`. The one
exception is an external LABEL image (`open_label_source`), which label import reads directly.

Stores are identified STRUCTURALLY, never by file extension — a bioformats2raw series wrapper is told
from a flat store by its `multiscales` attr (`series_base`), and a store is told from a non-store by
its zarr group metadata (`is_zarr_store`). Extension dispatch breaks on a staged store, whose path
ends in `.partial` while it is being written.
"""

import zarr
import contextlib
import os
import sys
import shutil
import time
import bisect

import numpy as np
from copy import copy

import cecelia.utils.slice_utils as slice_utils


#: Compressors an IMAGE store may be written with, by name. Selectable in Settings → Storage defaults; the one
#: in force reaches this module through the `CECELIA_IMAGE_COMPRESSOR` env var (set by `run_py`), so a
#: task runner never has to thread it through. Every value is measured on the same real 16-bit
#: acquisition — `4kS67f/LUkCpP`, 64x4x13x512x512, 12-bit data in 16-bit words, whole store rewritten:
#:
#:   name            store     smaller-by   write   warm read/plane
#:   zstd-shuffle    0.636 GB   2.74x         5.1s   1.7 ms      <- default
#:   zstd            0.768 GB   2.27x         5.0s   1.7 ms
#:   lz4-shuffle     0.944 GB   1.85x         4.6s   1.35 ms
#:   zstd-max        0.601 GB   2.90x        36.9s   1.6 ms
#:
#: The ratio column is SIZE (store vs raw), not speed — they are easy to misread side by side. On read,
#: the spread across all four is 1.35-1.7 ms per plane, i.e. lz4 is ~1.25x faster than the default
#: while its store is 1.48x larger.
#:
#: `zstd-shuffle` is the default because the win is the SHUFFLE filter, and it is nearly free: shuffle
#: groups each pixel's high bytes together, and in 12-bit data stored in 16-bit words the high byte is
#: near-constant, so it collapses. Plain `zstd` on the same data measured 2.27x — i.e. the filter is
#: the whole difference — for 0.1s of the 5s write.
#:
#: The honest costs of the default, for anyone choosing: warm per-plane reads are ~0.3 ms slower than
#: `lz4-shuffle` (1.7 vs 1.35 ms, consistent over three runs), while cold and sequential reads are
#: inside run-to-run noise because the smaller store offsets the extra CPU. `zstd-max` is level 9: it
#: buys a further 5% for a 7x longer write — exposed for an archival re-write, not for routine use.
IMAGE_COMPRESSOR_CHOICES = {
    'zstd-shuffle': dict(cname='zstd', clevel=3, shuffle='shuffle'),
    'zstd':         dict(cname='zstd', clevel=3, shuffle='noshuffle'),
    'lz4-shuffle':  dict(cname='lz4',  clevel=5, shuffle='shuffle'),
    'zstd-max':     dict(cname='zstd', clevel=9, shuffle='shuffle'),
}

#: The default when nothing is configured. Also what an external consumer of the `cecelia` package
#: (e.g. coastal) gets, since it runs with no env var set.
IMAGE_COMPRESSOR_DEFAULT = 'zstd-shuffle'

#: Env var carrying the configured choice. Read per call rather than at import, so flipping the
#: setting takes effect on the next task without restarting anything.
IMAGE_COMPRESSOR_ENV = 'CECELIA_IMAGE_COMPRESSOR'

#: LABEL stores are NOT selectable — plain zstd, no blosc and no shuffle. The opposite answer to the
#: image default, for a structural reason: label planes are >99% zero, so what compresses them is a
#: long-range match over the whole plane, and blosc's small blocks plus the shuffle interleave both
#: break those runs up. Measured on two real `uint32` label stores (`4kS67f/LUkCpP` T and B, 0.7%
#: non-zero): plain zstd 1273-2019x against blosc/zstd-3+shuffle's 794-1145x.
#:
#: Left out of Settings on purpose. In absolute terms both are tiny (0.14 vs 0.22 MB for that store),
#: so there is nothing to tune — the constant exists so that "one codec for every store" doesn't get
#: applied to labels on the assumption it must be better.
LABEL_COMPRESSOR = dict(cname='zstd', clevel=3, shuffle='noshuffle')


def path_inside(root, path) -> bool:
    """Is `path` (absolute, `..` resolved) strictly inside directory `root`? Lexical, like Julia's
    `path_inside` — a trailing separator, so `/x/store_old` is not inside `/x/store`."""
    r = os.path.abspath(root).rstrip("/\\") + os.sep
    return os.path.abspath(path).startswith(r)


def image_compressor_name():
    """The configured image-compressor choice, falling back to `IMAGE_COMPRESSOR_DEFAULT`.

    An unrecognised value falls back rather than raising: this is read on the write path of a
    long-running task, and failing an hour-long import over a typo in a config file would be worse
    than writing it with the default.
    """
    name = os.environ.get(IMAGE_COMPRESSOR_ENV, '').strip()
    return name if name in IMAGE_COMPRESSOR_CHOICES else IMAGE_COMPRESSOR_DEFAULT


def store_compressor(kind='image'):
    """The codec every store writer must pass to `create_array`/`open_array` — the ONE place the
    compression of anything we write on disk is decided.

    ``kind``: ``'image'`` for intensity data, ``'labels'`` for a label store. Images honour the
    Settings choice (see `IMAGE_COMPRESSOR_CHOICES`); labels are fixed (see `LABEL_COMPRESSOR`).

    Before this existed, every writer simply took whatever the library defaulted to at the time, so
    what was on disk recorded the zarr version that wrote it rather than a decision: bioformats2raw
    stores are `blosc/lz4-5` (jzarr's default), stores written under zarr-python 2 are also
    `blosc/lz4-5` (its default), and everything written since the zarr 3 migration is plain `zstd`
    (its v2 default). Three codecs, no intent behind any of them.

    Returned as a numcodecs codec, which is what `create_array` takes for a `zarr_format=2` store.
    For a v3 store the equivalent is a CODEC PIPELINE, not a single compressor — see `store_codecs`.
    """
    if kind not in ('image', 'labels'):
        raise ValueError(f"unknown store kind {kind!r}; expected 'image' or 'labels'")
    spec = IMAGE_COMPRESSOR_CHOICES[image_compressor_name()] if kind == 'image' else LABEL_COMPRESSOR
    from numcodecs import Blosc, Zstd
    if spec['shuffle'] == 'noshuffle' and spec['cname'] == 'zstd':
        # plain zstd, NOT blosc-wrapped — blosc's blocking is exactly what costs us on labels
        return Zstd(level=spec['clevel'])
    return Blosc(cname=spec['cname'], clevel=spec['clevel'], shuffle=Blosc.SHUFFLE)


def _group_separator(group, default='.'):
    """The chunk-key separator of an open group's own arrays, so a pyramid level is laid out like the
    level-0 array beside it. Same reasoning as `_group_format`: derive rather than thread, and a store
    cannot end up half nested and half flat."""
    try:
        return group['0'].metadata.chunk_key_encoding.separator or default
    except Exception:
        return default


def _group_format(group, default=2):
    """The zarr format of an open group. A sub-array MUST match the group holding it, so a writer that
    already has the group derives the format from it rather than being told — one less thing to thread
    through, and one less way for an array and its group to disagree (which would be unreadable)."""
    try:
        return int(group.metadata.zarr_format)
    except Exception:
        return default


#: Chunk-key separators, by name. "/" nests keys into a directory tree, "." keeps them flat.
#:
#: **We write NESTED, always, in both formats.** `flat` remains here because we
#: still READ stores written before this — the separator is self-describing (v2 `.zarray`
#: `dimension_separator`, v3 `chunk_key_encoding`), so old flat stores keep working untouched and
#: nothing needs re-importing.
#:
#: Why flat was dropped rather than relabelled: **a flat store conforms to no published NGFF version.**
#: Nested storage is what 0.2 introduced (ome-zarr-py `FormatV02`: "Changelog: move to nested
#: storage"), and 0.3/0.4/0.5 inherit it — so flat keys are 0.1 storage, while the metadata we write
#: alongside them (`axes` + `coordinateTransformations`) is 0.4-shaped and 0.1 does not even define it.
#: The two writers each picked a different half of that hybrid and disagreed on disk: bioformats2raw
#: stamped `0.1` for `--no-nested` while our own writers stamped `0.4` for the identical layout.
#:
#: What flat bought, re-measured on a real 3.5 GB movie rather than the 81 MB fixture the original
#: decision used: ~171 MB of directory inodes, **~5%** — not the 14% that justified it — and **no read
#: speedup at all** (189 ms flat vs 188 ms nested). 5% of a movie is not worth a store that no
#: conforming reader can name.
CHUNK_SEPARATORS = {'nested': '/', 'flat': '.'}
CHUNK_SEPARATOR_DEFAULT = 'nested'

#: The OME-NGFF spec version each zarr format declares. Fixed, not configurable: 0.5 is the version
#: that introduced the `ome` attribute a v3 store must carry, and 0.4 is what our v2 multiscales now
#: genuinely are — `axes` + `coordinateTransformations` (both 0.4 additions) AND the nested storage 0.2
#: introduced. This mapping was only ever true of the metadata half; since we stopped writing flat keys
#: it is true of the store.
NGFF_VERSION_BY_FORMAT = {2: '0.4', 3: '0.5'}


def chunk_key_encoding(zarr_format, separator):
    """`create_array`'s `chunk_key_encoding` for a format + separator.

    The encoding NAME differs per format — `'v2'` for zarr v2, `'default'` for v3 — and passing the
    wrong one raises. One helper, so a writer supplies a separator and not a format-specific dict.
    """
    sep = CHUNK_SEPARATORS.get(str(separator), separator if separator in ('/', '.') else '.')
    return {'name': 'v2' if zarr_format < 3 else 'default', 'configuration': {'separator': sep}}


def store_chunk_separator(path):
    """The chunk-key separator an existing store uses: `'/'` or `'.'`, or `None` when unreadable.

    The DEFAULT differs per format when the key is absent — v2 `'.'`, v3 `'/'` — so an absent value is
    resolved per format rather than assumed to be one of them.
    """
    base = series_base(path)
    for lvl in ('0', ''):
        d = os.path.join(base, lvl) if lvl else base
        za, zj = os.path.join(d, '.zarray'), os.path.join(d, 'zarr.json')
        try:
            if os.path.exists(za):
                import json as _json
                with open(za, encoding='utf-8') as fh:
                    return _json.load(fh).get('dimension_separator', '.')
            if os.path.exists(zj):
                import json as _json
                with open(zj, encoding='utf-8') as fh:
                    m = _json.load(fh)
                if m.get('node_type') != 'array':
                    continue
                return (m.get('chunk_key_encoding') or {}).get('configuration', {}).get('separator', '/')
        except Exception:
            return None
    return None


def _codec_kwargs(kind='image', zarr_format=2, shards=None, separator=None, open_array=False):
    """`create_array` kwargs carrying the compression decision, in the shape THIS format takes.

    v2 wants `compressor=<numcodecs codec>` (singular, legacy); v3 wants `compressors=[...]` (plural).
    One place decides, so a writer never has to remember which — passing the wrong one is either an
    error or, worse, silently ignored, which is how a store ends up with a codec nobody chose.

    ``shards``: v3 only. A shard is one file holding many chunks plus an index, so writing one chunk
    rewrites the whole shard — only safe where the write pattern aligns with the shard boundary
    (`docs/todo/ZARR_V3_PLAN.md` D8). Silently dropped for v2, which has no sharding, rather than
    raising: the caller inherits format from its source and should not have to branch on it.
    """
    fmt = zarr_format or 2
    # The separator is INHERITED like the format (D9/D11): a derived store must be laid out the same way
    # as the image it came from, or one project ends up with both conventions. Absent -> flat, which is
    # what our derived stores have always been.
    cke = chunk_key_encoding(fmt, separator or CHUNK_SEPARATORS[CHUNK_SEPARATOR_DEFAULT])
    if fmt >= 3:
        kw = {'compressors': store_codecs(kind), 'chunk_key_encoding': cke}
        if shards:
            kw['shards'] = tuple(shards)
        return kw
    # zarr-python spells the v2 separator DIFFERENTLY depending on the entry point: `Group.create_array`
    # takes `chunk_key_encoding={'name': 'v2', ...}`, while `zarr.open_array` rejects that outright
    # ("chunk_key_encoding cannot be used for arrays with zarr_format 2") and wants
    # `dimension_separator`. One inconsistency, absorbed here, so no writer has to know which API it is
    # on top of.
    sep_kw = ({'dimension_separator': cke['configuration']['separator']} if open_array
              else {'chunk_key_encoding': cke})
    return {'compressor': store_compressor(kind), **sep_kw}


def store_codecs(kind='image'):
    """The same ONE decision as `store_compressor`, expressed as a zarr **v3 codec pipeline**.

    v3 has no `compressor` field: compression is one codec in a list, so the choice has to be handed
    over in a different shape. Deriving both from the same `IMAGE_COMPRESSOR_CHOICES`/`LABEL_COMPRESSOR`
    entry is the point — two independent tables is exactly how three unintended codecs ended up on disk
    before `store_compressor` existed.

    Note the `shuffle` VALUE differs from the v2 spelling: zarr-python's v3 blosc codec takes the name
    (`'shuffle'`/`'noshuffle'`), which is what our tables already store, while the v2 numcodecs path
    takes an enum. (bioformats2raw has the same split — see `bf2raw_shuffle_values` in
    `app/src/config.jl` — and there the documented `byteshuffle` alias is broken upstream.)

    COMPRESSION codecs only. The `bytes` codec that carries endianness is the array's *serializer* in
    zarr-python's model, not a compressor, and its default is already correct (little-endian native) —
    putting it in this list makes `create_array` reject it.
    """
    if kind not in ('image', 'labels'):
        raise ValueError(f"unknown store kind {kind!r}; expected 'image' or 'labels'")
    spec = IMAGE_COMPRESSOR_CHOICES[image_compressor_name()] if kind == 'image' else LABEL_COMPRESSOR
    from zarr.codecs import BloscCodec, ZstdCodec
    if spec['shuffle'] == 'noshuffle' and spec['cname'] == 'zstd':
        # plain zstd, matching the v2 branch: blosc's blocking is what costs us on label planes
        return [ZstdCodec(level=spec['clevel'])]
    return [BloscCodec(cname=spec['cname'], clevel=spec['clevel'], shuffle=spec['shuffle'])]


def store_encoding_of(reference_path):
    """The on-disk ENCODING of an existing store, for a derived store to inherit: `{'zarr_format': 2|3}`.

    Derived stores inherit their format from their source; only the import chooses it
    (`docs/todo/ZARR_V3_PLAN.md` D9). Every writer has to handle v3 — the corrections, crop, copy, the
    label writer, branching, rechunk — but none of them should grow its own format param, because that
    would let a v2 original acquire a v3 drift-corrected variant. That is the same class of
    inconsistency `bf2raw_compression_flags` already exists to prevent ("an imported original and every
    correction derived from it are encoded differently").

    Format only. The CODEC is deliberately not inherited: it is a live Settings choice for images and a
    fixed measured constant for labels (`LABEL_COMPRESSOR`), and a label set derived from a v3 image
    must still get the label codec rather than the image's. Two separate axes; conflating them would
    undo the measured label-codec decision.

    Accepts a PATH **or an already-open** zarr array/group, because callers pass both: the correction
    runners hand over `im_path`, while `cropImage_run` passes `reference_zarr=im_dat[0]`, an open array.
    Treating only paths would make that caller silently fall back to v2 and write a v2 crop of a v3
    image — the exact inconsistency D9 exists to stop, and invisible because nothing errors.

    Falls back to v2 when the reference is missing or unreadable rather than raising — a derived write
    must not fail because a source's metadata could not be parsed, and v2 is what every store was until
    bioformats2raw 0.12.
    """
    fmt, sep = None, None
    try:
        if reference_path is None or reference_path == '':
            fmt = None
        elif isinstance(reference_path, (str, bytes, os.PathLike)):
            p = os.fspath(reference_path)
            fmt = store_format(p)
            sep = store_chunk_separator(p)
        else:
            # an open zarr node carries its own format; prefer that over guessing from a path
            fmt = int(reference_path.metadata.zarr_format)
            try:
                sep = reference_path.metadata.chunk_key_encoding.separator
            except Exception:
                sep = None
    except Exception:
        fmt, sep = None, None
    # FORMAT is inherited (D9, above). The SEPARATOR deliberately is not, any more: we write nested
    # unconditionally, so a derived store of a legacy flat source comes out nested rather than
    # propagating a layout that conforms to no NGFF version (see CHUNK_SEPARATORS). `sep` is still read
    # off the reference because callers use this to describe a source, but it does not decide the write.
    _ = sep
    return {'zarr_format': fmt if fmt in (2, 3) else 2,
            'separator': CHUNK_SEPARATORS[CHUNK_SEPARATOR_DEFAULT]}


def open_as_zarr(im_path, multiscales=None, as_dask=False, mode='r'):
    """Open a zarr store — an image version or a label set — as a list of pyramid levels.

    Stores ONLY. Whether `im_path` is a store is decided STRUCTURALLY (`is_zarr_store`: a directory
    carrying zarr group metadata), never by file extension — extension dispatch was the fifth copy of
    the `splitext(path)[1] == '.zarr'` test that #428 replaced in `ome_xml_utils`, and it failed the
    same way: `staged_store` writes to `<store>.ome.zarr.partial`, whose extension is `.partial`, so a
    staged store fell through to the TIFF branch and raised `IsADirectoryError`. The preview worker and
    the store sweep both have to read a store before it is promoted.

    Every pixel read in the app happens *after* bioformats2raw has converted the source to OME-ZARR,
    so the only paths reaching this function are stores. TIFF *metadata* reading is unaffected and
    lives in `ome_xml_utils` (`read_imagej_metadata`, `parse_meta_from_tiff`) — used on the source
    file at import time.
    """
    # lazy: ome_xml_utils owns the one structural store predicate (same idiom as read_scale below)
    from cecelia.utils import ome_xml_utils
    if not ome_xml_utils.is_zarr_store(im_path):
        raise ValueError(
            f'not a zarr store: {im_path!r}. open_as_zarr reads stores only — convert a source '
            'image with the import task (bioformats2raw) first.')
    return open_zarr(im_path, multiscales=multiscales, as_dask=as_dask, mode=mode)


def open_zarr(zarr_path, mode='r', multiscales=None, as_dask=False):
    zarr_data, zarr_group_info = zarr_data_to_list(zarr_path, multiscales=multiscales, mode=mode)
    if as_dask is True:
        zarr_data = zarr_data_to_dask(zarr_data)
    return zarr_data, zarr_group_info


@contextlib.contextmanager
def open_label_source(path):
    """Open an EXTERNAL label image read-only at full resolution: yields ``(level0, axes)``.

    The one place a source file's pixels are read without bioformats2raw in between — label import
    (`segment.importLabels`) takes a mask made elsewhere, and converting a mask through the image
    import would be the wrong tool. ``level0`` is chunk-addressable and never loaded whole, so a
    caller reads it block by block:

    - a zarr store (OME-Zarr multiscales or a bare array) → its level 0, through `open_zarr`;
    - a TIFF → series 0, level 0 through tifffile's zarr view (`aszarr`). Each TIFF strip or tile is
      one chunk, so a block read decodes only what it covers. A TIFF written as ONE uncompressed
      strip per page still costs a whole page per read — that is the file's layout, not this reader.

    ``axes`` is the upper-case axis letters when the source declares them (NGFF axes for a store),
    else None. TIFF axes are not trusted: tifffile reports `Q`/`S` for anything ImageJ did not tag.
    """
    from cecelia.utils import ome_xml_utils   # lazy: owns the structural store test (as open_as_zarr)
    if ome_xml_utils.is_zarr_store(path):
        levels, _ = open_zarr(path)
        axes = read_axes(path)
        yield levels[0], ([str(a).upper() for a in axes] if axes else None)
        return
    if os.path.isdir(path):
        raise ValueError(f'not a zarr store or a TIFF: {path!r}')
    import tifffile   # lazy: only label import reads a TIFF's pixels
    store = tifffile.imread(path, aszarr=True, series=0, level=0)
    try:
        yield zarr.open(store, mode='r'), None
    finally:
        store.close()


def is_dask(a):
    """Whether ``a`` is a dask array, WITHOUT importing dask. Importing `dask.array` costs ~0.5 s
    (it drags in xarray/pandas/scipy), and if nothing has imported it yet, ``a`` cannot be one.
    No module under `cecelia.utils` may import dask at load time — docs/todo/DASK_NARROW_PLAN.md
    Decision 2, guarded by test_dask_import_isolation."""
    da = sys.modules.get('dask.array')
    return da is not None and isinstance(a, da.Array)


def fortify(im_array):
    if isinstance(im_array, zarr.Array):
        return im_array[:]
    elif is_dask(im_array):
        return im_array.compute()
    return im_array


def native_dtype(dtype):
    """Force NATIVE byte order for a STORED dtype. Big-endian data (e.g. `>u2` from bioformats2raw)
    is not rendered correctly by napari/OpenGL on little-endian systems, so every image store we
    write must be native-endian. Centralised here and applied by the writers (create_multiscales,
    write_multiscale_pyramid, open_multiscales_for_writing, create_zarr_from_ndarray) so callers
    don't each remember `.newbyteorder('=')`. No-op for 1-byte dtypes and already-native data;
    values are preserved (numpy/zarr convert byte order on write)."""
    return np.dtype(dtype).newbyteorder('=')


def cast_to_store(arr, dtype):
    """Computed pixels (interpolated, averaged, summed) as the store's ``dtype``. For an integer store they
    are rounded and clipped: a bare ``astype`` cuts the fraction off, which takes about half a count from
    every pixel (most of a photon-limited channel), and wraps a value past either end of the range."""
    arr = np.asarray(arr)
    dtype = np.dtype(dtype)
    if np.issubdtype(dtype, np.integer):
        info = np.iinfo(dtype)
        if np.issubdtype(arr.dtype, np.floating):
            # float32 cannot hold the ends of a 32-bit range
            arr = np.rint(arr if dtype.itemsize < 4 else arr.astype(np.float64))
        arr = np.clip(arr, info.min, info.max)
    return arr.astype(dtype, copy=False)


def chunks(im_array):
    im_chunks = None
    if isinstance(im_array, zarr.Array):
        im_chunks = im_array.chunks
    elif is_dask(im_array):
        im_chunks = im_array.chunksize
    return [x if isinstance(x, int) else x[0] for x in im_chunks]


# Chunk XY for a write that has NO source store to inherit from. Every derived store inherits its
# source's XY chunk instead (`store_xy_tile`, ZARR_V3_PLAN D9), so the import is where the size is
# really chosen; this only covers a store built from nothing. Pinned equal to the import's auto
# (`BF2RAW_AUTO_TILE` in app/src/config/image_format.jl) by test_zarr_utils.
DEFAULT_XY_TILE = 512


def store_xy_tile(reference):
    """The XY chunk size of an existing store, for a derived store to inherit — or None.

    The chunk-shape half of `store_encoding_of`'s D9 rule (`docs/todo/ZARR_V3_PLAN.md`): derived stores
    take their format AND chunk from the source, so the import's chunk choice is the only one. A writer
    must not pick its own size.

    Accepts a path or an already-open zarr/dask array, like `store_encoding_of`. Returns the larger of
    the level-0 array's last two chunk dims (Y, X in every store we read): bioformats2raw caps a tile
    to the frame per axis, so the larger one is the size that was asked for. None when there is no
    reference or it cannot be read — the writer then falls back to `DEFAULT_XY_TILE` rather than
    failing a derived write over a source's metadata."""
    try:
        if reference is None or reference == '':
            return None
        if isinstance(reference, (str, bytes, os.PathLike)):
            levels, _ = open_zarr(os.fspath(reference))
            reference = levels[0]
        ch = chunks(reference)
        return int(max(ch[-2], ch[-1])) if len(ch) >= 2 else None
    except Exception:
        return None


def plane_chunks(shape, dim_utils=None, xy_tile=None):
    """Per-plane chunking: 1 along the non-spatial axes (T/C/Z) and `xy_tile`-capped along the two
    spatial axes (Y/X). A chunk must NOT span the time/channel axes — `dask`'s `chunks='auto'` packs
    the whole time series into one ~128 MB chunk, which makes a single plane cost a full-timecourse
    read (slow first open, fast once OS-cached). Spatial axes come from `dim_utils` when available,
    else assumed to be the last two (bioformats2raw TCZYX order).

    ``xy_tile``: writers pass `store_xy_tile(source)` so a derived store keeps its source's chunk size;
    None (no source) takes `DEFAULT_XY_TILE`."""
    if xy_tile is None:
        xy_tile = DEFAULT_XY_TILE
    n = len(shape)
    spatial = set()
    order = getattr(dim_utils, "im_dim_order", None) if dim_utils is not None else None
    if order and len(order) == n:
        spatial = {i for i, ax in enumerate(order) if str(ax).upper() in ("X", "Y")}
    if not spatial:
        spatial = {n - 2, n - 1}
    return tuple(min(int(s), xy_tile) if i in spatial else 1 for i, s in enumerate(shape))


# NOTE: labels are opened the SAME way as images — open_as_zarr / open_zarr (a flat multiscales
# store with numeric `datasets`; see segmentation_utils).


def zarr_data_to_dask(zarr_data):
    import dask.array as da
    return [da.from_zarr(arr) for arr in zarr_data]


def zarr_data_to_list(zarr_store, multiscales=None, mode='r'):
    if type(zarr_store) == str:
        # only mutate on a WRITE open — a stray leaf .zarray shadowing a group dir breaks a write.
        # NEVER touch the store on a read (the napari bridge opens images strictly read-only).
        if mode != 'r' and os.path.exists(os.path.join(zarr_store, '.zarray')) \
                and os.path.exists(os.path.join(zarr_store, '.group')):
            os.unlink(os.path.join(zarr_store, '.zarray'))
        # step into the bioformats2raw series wrapper (path/0) when that's where `multiscales`
        # lives — detected by STRUCTURE (the attr), not the `.ome.zarr` suffix. Flat
        # create_multiscales stores keep multiscales at the root; series_base returns them as-is.
        zarr_store = series_base(zarr_store, mode=mode)

    zgroup = zarr.open(zarr_store, mode=mode)

    # Version-agnostic: NGFF 0.5 nests `multiscales` under `ome` (see `ngff_attrs`). Testing
    # `'multiscales' in zgroup.attrs` missed a v3 store entirely and fell through to the bare-array
    # branch below, which reads a zarr-python internal that does not exist for v3 groups — so every
    # v3 store raised `AttributeError: 'GroupInfo' object has no attribute 'obj'`.
    multiscales_meta = None if isinstance(zgroup, zarr.Array) else ngff_multiscales(zgroup)

    if multiscales_meta is not None:
        zarr_group_info = None

        datasets = multiscales_meta[0]['datasets']
        if multiscales is None:
            multiscale_slices = slice(None)
        else:
            multiscales = min(multiscales, len(datasets))
            multiscale_slices = slice(0, multiscales, 1)

        zarr_data = [zgroup[dataset['path']] for dataset in datasets[multiscale_slices]]
    else:
        # `.info.obj.info_items()` is a zarr-python internal whose shape differs across versions and
        # between v2/v3 nodes; it is display-only here, so never let it fail an actual read.
        try:
            zarr_group_info = [dict(zgroup.info.obj.info_items())]
        except Exception:
            zarr_group_info = None
        zarr_data = [zgroup]

    return zarr_data, zarr_group_info


# ── OME-ZARR structure + NGFF geometry (read-only; shared with the napari bridge) ──────────────
# The single home for "where does this store keep its multiscales / axes / scale". The napari
# bridge used to carry its own copies of all of these (napari/napari_bridge.py) — they now live
# here so the bridge, the pipeline and any consumer (e.g. coastal) read OME-ZARR geometry ONE way.
#
# THIS IS ALSO WHERE v2-vs-v3 IS ANSWERED, for the same reason flat-vs-series is answered here: one
# resolver per question, per language (docs/ARCHITECTURE.md → *OME-ZARR dual-format*). Do not add a parallel set
# of v3 readers next to these — route through `ngff_attrs`.

def ngff_attrs(attrs):
    """The NGFF attribute dict out of a zarr group's raw attributes, for **either** NGFF version.

    OME-NGFF 0.5 (zarr v3) nests everything the 0.4 spec kept at the top level under a single ``ome``
    key, so `multiscales`/`omero`/`bioformats2raw.layout` all move one level down. The *content* is
    unchanged — same axes, datasets, coordinateTransformations — which is why unwrapping one key is
    the whole difference on the read side.

    ``zarr-python``'s ``Group.attrs`` already hides the file-level difference (``.zattrs`` vs
    ``zarr.json`` → ``attributes``), so this is the only branch Python needs. The Julia side has to do
    the file-level part itself (`api/src/image_geometry.jl` → `read_ngff_axes`).

    Passing an already-unwrapped dict is harmless (0.4 stores have no ``ome`` key), so callers can use
    this unconditionally.
    """
    inner = attrs.get('ome') if hasattr(attrs, 'get') else None
    return inner if isinstance(inner, dict) else attrs


def write_ngff_attrs(group, updates):
    """Merge `updates` into a group's NGFF attributes, **where THIS store keeps them**.

    The write-side twin of `ngff_attrs`. NGFF 0.5 nests everything under `ome`, so writing
    `group.attrs['multiscales']` on a v3 store puts it at the top level where no reader looks — the
    store would keep whatever multiscales it already had and silently ignore the update. That is the
    failure mode for a calibration RE-stamp (`resync_ome_meta!` / `sync_zarr_calibration!`, and
    `write_calibration` here): the numbers appear to have been written and are not there, which
    `docs/OBJECTMODEL.md` → *Calibration — three copies, one stamp* exists to prevent.

    Detected from the store's own zarr format rather than a flag, so a caller never has to know.
    """
    if _group_format(group) >= 3:
        existing = dict(group.attrs.get('ome') or {})
        existing.setdefault('version', '0.5')
        existing.update(updates)
        group.attrs['ome'] = existing
    else:
        for k, v in updates.items():
            group.attrs[k] = v


def write_multiscales_attrs(group, ms_meta, zarr_format):
    """Stamp a freshly built ``multiscales`` onto a group, **where this format keeps it, versioned**.

    The one place the two shapes are written, because they differ twice over: 0.5 nests under `ome`
    and carries the spec version THERE, while 0.4 keeps `multiscales` at the top level and versions
    each entry. Three writers had the same `if zarr_format >= 3` inline (`create_multiscales`,
    `open_multiscales_for_writing`, `segmentation_utils._write_labels_zarr`) and all three declared
    the version only on the v3 branch — so every v2 store WE wrote had no NGFF version at all, which
    the image-metadata modal renders as a blank because there is genuinely nothing there. A reader is
    then left to assume a version; napari-ome-zarr picks its newest parser.

    Note the version does NOT go on the entry for v3: 0.5 moved it to `ome`, and a per-entry `version`
    is not a valid key there. Same reason this is one helper and not a shared `version=` argument to
    `multiscales_metadata` — the builder does not know the format, and should not have to.
    """
    if int(zarr_format) >= 3:
        group.attrs['ome'] = {'version': NGFF_VERSION_BY_FORMAT[3], 'multiscales': ms_meta}
    else:
        group.attrs['multiscales'] = [
            {'version': NGFF_VERSION_BY_FORMAT[2], **entry} for entry in ms_meta]


def ngff_multiscales(group):
    """The ``multiscales`` list of a zarr group, or ``None`` — version-agnostic (see `ngff_attrs`)."""
    try:
        ms = ngff_attrs(group.attrs).get('multiscales')
    except Exception:
        return None
    return ms if ms else None


def store_format(path):
    """Which zarr format a store on disk is: ``2``, ``3``, or ``None`` when it is not a store.

    DISCOVERED, never assumed or configured. Both formats coexist on disk indefinitely —
    bioformats2raw never rewrites its output, so every store imported before the 0.12 upgrade stays
    v2 (and big-endian). Consumers that must know ask here;
    nothing keys off a setting or a path suffix.
    """
    for base in (series_base(path), path):
        if os.path.exists(os.path.join(base, 'zarr.json')):
            return 3
        if os.path.exists(os.path.join(base, '.zgroup')) or \
                os.path.exists(os.path.join(base, '.zattrs')):
            return 2
    return None


def series_base(path, mode='r'):
    """The store path that holds the `multiscales` metadata: the bioformats2raw series wrapper
    (``path/0``) when that's where multiscales lives, else ``path`` (a flat create_multiscales
    store). STRUCTURE-based (checks the attr, not the ``.ome.zarr`` suffix) and read-only, so it
    tells a nested series group at ``0/`` apart from a flat store's level-0 array also at ``0/``
    (the latter has no ``multiscales`` attr). Works for zarr v2 (.zattrs) and v3 (zarr.json)."""
    series = os.path.join(path, "0")
    if not os.path.isdir(series):
        return path
    try:
        if ngff_multiscales(zarr.open_group(series, mode=mode)):
            return series
    except Exception:
        pass
    return path


def read_multiscales_meta(path):
    """First NGFF ``multiscales`` entry (dict) for a store, checking the series dir then the flat
    root; ``{}`` if there is none."""
    for candidate in (os.path.join(path, "0"), path):
        if not os.path.isdir(candidate):
            continue
        try:
            ms = ngff_multiscales(zarr.open_group(candidate, mode='r'))
            if ms:
                return ms[0] if isinstance(ms, list) else {}
        except Exception:
            continue
    return {}


def read_axes(path):
    """NGFF axis names for a store (e.g. ``['t','c','z','y','x']``), or None."""
    ms = read_multiscales_meta(path)
    axes = ms.get("axes", [])
    return [ax["name"] for ax in axes] if axes else None


def store_axes(path, ndim, fallback):
    """Upper-case axis letters of a store's level array (e.g. ``['T', 'Y', 'X']``).

    The store's own NGFF axes when they name every dimension — they describe the array as written,
    and a label store need not have its image's axes minus C: ridges writes a single plane as (T)YX
    with no length-1 Z. ``fallback`` (e.g. the image's axes minus C) only when the store declares
    no usable axes.
    """
    axes = read_axes(path)
    if axes and len(axes) == ndim:
        return [str(a).upper() for a in axes]
    return list(fallback)


def label_frames(arr, order, drop_z):
    """Read a label store frame by frame (the mesh runners). `order` is the store's axes (`store_axes`);
    `drop_z` drops a singleton Z — the image's real Z extent decides, the rule segmentation and measuring
    apply (`'Z' in image axes and not dim_utils.is_3D()`), so a one-plane image is 2D whether its label
    store was written (T)ZYX or (T)YX. Returns `(axes, frame)`: the axes after dropping (T kept), and
    `frame(t)` → that timepoint's spatial array (t ignored when the store has no T)."""
    axes = [ax for ax in order if not (drop_z and ax == "Z")]

    def frame(t):
        idx = tuple(t if ax == "T" else 0 if (drop_z and ax == "Z") else slice(None) for ax in order)
        return np.asarray(arr[idx])

    return axes, frame


def trim_timepoints(path, size_t):
    """Shrink a store's time axis to its first ``size_t`` timepoints, on every pyramid level, IN PLACE.

    For the import only, on the store bioformats2raw has just written and nothing references yet: it
    drops a timepoint the acquisition never finished (`intensity_utils.partial_last_timepoint`). It
    is not a general editing tool. A registered store is rewritten through `staged_store` instead,
    because an in-place change that is cancelled half-way leaves the levels disagreeing.

    zarr's ``resize`` deletes the chunks outside the new shape but leaves their (now empty) nested key
    directories behind, so those are pruned here. The NGFF metadata carries no shapes, so it needs no
    change; the OME-XML ``SizeT`` is the caller's (Julia ``update_ome_xml_pixels!``).

    Returns the number of levels resized. Raises ValueError when the store has no time axis or
    ``size_t`` is outside ``1 .. current``.
    """
    axes = read_axes(path) or []
    if 't' not in axes:
        raise ValueError(f'no time axis in {path!r} (axes {axes})')
    t_idx = axes.index('t')
    base = series_base(path)
    datasets = read_multiscales_meta(path).get('datasets') or [{'path': '0'}]
    grp = zarr.open_group(base, mode='r+')
    n = 0
    for ds in datasets:
        lvl_path = str(ds.get('path', '0'))
        arr = grp[lvl_path]
        cur = int(arr.shape[t_idx])
        if not 1 <= size_t <= cur:
            raise ValueError(f'cannot trim level {lvl_path} of {path!r} from {cur} to {size_t} timepoints')
        if size_t == cur:
            continue
        shape = list(arr.shape)
        shape[t_idx] = size_t
        arr.resize(tuple(shape))
        n += 1
        for dirpath, _, _ in os.walk(os.path.join(base, lvl_path), topdown=False):
            if not os.listdir(dirpath):          # bottom-up, so a parent sees its children gone
                os.rmdir(dirpath)
    return n


def read_time_increment(path):
    """Seconds per frame for a store: the NGFF time-axis scale first, falling back to the
    OME-XML ``TimeIncrement``. None when neither is available or there is no time axis.

    Mirrors `read_scale`, which prefers NGFF and falls back to OME-XML — one resolver, so a
    caller does not have to know which of the two sources a given store happens to carry.
    `ome_xml_utils.read_time_increment` remains the raw OME-XML reader underneath.

    Only a time axis EXPLICITLY in seconds is taken from NGFF. A unit-less t axis is a placeholder,
    not a reading — every writer defaults that scale to 1.0 when the interval is unknown — so it
    falls through to OME-XML rather than being reported as "1 second per frame"; so does any other
    unit, rather than being silently misinterpreted as seconds. Same gate as the Julia side
    (`omezarr.jl::read_ome_metadata`)."""
    axes = read_axes(path)
    scale = read_scale(path)
    if axes and scale is not None and len(axes) == len(scale):
        low = [a.lower() for a in axes]
        if 't' in low:
            unit = (read_axis_units(path) or {}).get('t')
            if unit in ('second', 's'):
                t_scale = scale[low.index('t')]
                if t_scale and float(t_scale) > 0:
                    return float(t_scale)
    from cecelia.utils import ome_xml_utils     # lazy: see read_scale
    return ome_xml_utils.read_time_increment(path)


def read_scale_um(path):
    """`read_scale` with the spatial axes converted to µm by their unit (`read_axis_units`; OME-XML's
    pixel unit when the NGFF axes carry none). Non-spatial axes are returned as stored. None if no
    scale is available. Use this wherever a scale is treated as µm."""
    scale = read_scale(path)
    axes = read_axes(path)
    if scale is None or not axes or len(scale) != len(axes):
        return scale
    from cecelia.utils.units import length_unit_um
    units = read_axis_units(path) or {}
    out = []
    for ax, v in zip(axes, scale):
        if str(ax).lower() in ("x", "y", "z"):
            unit = units.get(ax)
            if unit is None:
                import cecelia.utils.ome_xml_utils as ome_xml_utils
                unit = ome_xml_utils.read_pixel_unit(path)
            v = float(v) * length_unit_um(unit)
        out.append(v)
    return out


def read_axis_units(path):
    """NGFF ``axes[].unit`` keyed by axis name (e.g. ``{'t': 'second', 'x': 'micrometer'}``), or
    None. Axes without a unit are omitted, so a caller can fall back per axis."""
    ms = read_multiscales_meta(path)
    axes = ms.get("axes", [])
    units = {ax["name"]: ax["unit"] for ax in axes if ax.get("unit")}
    return units or None


# NGFF axis-type by name; unit-abbreviation → NGFF (UDUNITS) name napari/read_ome_metadata expect.
_NGFF_AXIS_TYPE = {'t': 'time', 'c': 'channel', 'z': 'space', 'y': 'space', 'x': 'space'}
_NGFF_UNIT = {'µm': 'micrometer', 'um': 'micrometer', 'nm': 'nanometer', 'mm': 'millimeter',
              's': 'second', 'ms': 'millisecond', 'min': 'minute',
              'micrometer': 'micrometer', 'second': 'second'}


def ngff_axis_entry(name, unit=None):
    """One NGFF ``axes`` entry: ``name`` + ``type`` (+ ``unit``, mapped to its UDUNITS name).

    The single place that decides an axis entry's shape, shared by the writer that creates a store
    (`multiscales_metadata`) and the one that annotates an existing store (`set_ngff_axes`), so a
    migrated store and a freshly written one describe their axes identically."""
    nm = str(name).lower()
    entry = {"name": nm, "type": _NGFF_AXIS_TYPE.get(nm, "space")}
    if unit:
        entry["unit"] = _NGFF_UNIT.get(unit, unit)
    return entry


def set_ngff_axes(path, axis_names, scale=None, units=None, channels=None):
    """Create/overwrite NGFF ``multiscales`` ``axes`` (+ per-level ``coordinateTransformations`` scale,
    axis ``unit``s, and optional ``omero.channels``) on an EXISTING store. Used to upgrade a legacy
    bioformats2raw *v0.2 stub* (which carries no ``axes``) so the new stack — napari, ``dim_utils``,
    ``read_axes``/``read_scale`` — recognises the dimensions (esp. the channel axis).

    ``axis_names`` is the ARRAY order, lowercase (bioformats2raw is ``['t','c','z','y','x']``).
    ``scale``/``units`` are dicts keyed by axis name (units may be abbreviations, mapped to NGFF
    names). Writes to whichever group carries the ``multiscales`` attr (series ``/0`` or flat root),
    matching ``read_multiscales_meta``. Returns ``True`` on success. Sanctioned structural writer —
    the migration analogue of ``create_multiscales`` for an already-materialised store."""
    grp_path = next((c for c in (os.path.join(path, "0"), path)
                     if os.path.isdir(c) and _has_multiscales(c)), None)
    if grp_path is None:
        return False
    g = zarr.open_group(grp_path, mode='r+')
    ms = g.attrs.get("multiscales")
    ms0 = (ms[0] if isinstance(ms, list) else ms) or {}
    # NGFF uses `datasets`; legacy cecelia label stores used a non-standard `labels` key for the
    # pyramid levels — read either, always write `datasets` (and drop the legacy key).
    datasets = ms0.get("datasets") or ms0.get("labels") or [{"path": "0"}]
    ms0.pop("labels", None)

    # sanity: the level-0 array's ndim must match the axis list we're about to annotate
    # `.zattrs` is the file's author's text: a dataset path must stay inside the store (audit F15)
    if not all(path_inside(grp_path, os.path.join(grp_path, str(d.get("path", "0")))) for d in datasets):
        return False
    try:
        arr = zarr.open_array(os.path.join(grp_path, str(datasets[0].get("path", "0"))), mode='r')
        if arr.ndim != len(axis_names):
            return False
    except Exception:
        return False

    axes = [ngff_axis_entry(nm, (units or {}).get(nm)) for nm in axis_names]

    new_datasets = []
    for lvl, d in enumerate(datasets):
        entry = {"path": str(d.get("path", lvl))}
        if scale:
            # x/y halve each pyramid level (bioformats2raw power-of-two downsampling); t/c/z fixed
            entry["coordinateTransformations"] = [{"type": "scale", "scale": [
                float(scale.get(nm, 1.0)) * (2 ** lvl if nm in ("x", "y") else 1)
                for nm in axis_names]}]
        new_datasets.append(entry)

    ms0["axes"] = axes
    ms0["datasets"] = new_datasets
    updates = {"multiscales": [ms0] if isinstance(ms, list) or ms is None else ms0}
    if channels:
        updates["omero"] = {"channels": [{"label": str(c), "active": True} for c in channels]}
    write_ngff_attrs(g, updates)      # v2 top level, v3 under `ome` — see write_ngff_attrs
    return True


def _has_multiscales(candidate):
    try:
        return bool(ngff_multiscales(zarr.open_group(candidate, mode='r')))
    except Exception:
        return False


def read_scale(path):
    """Per-axis physical scale (one value per axis) for a store: NGFF ``coordinateTransformations``
    first, falling back to OME-XML physical sizes when the NGFF metadata carries no scale (e.g.
    processed variants that omit it). None if neither is available."""
    ms = read_multiscales_meta(path)
    for dataset in ms.get("datasets", [])[:1]:
        for t in dataset.get("coordinateTransformations", []):
            if t.get("type") == "scale":
                return t["scale"]
    axes = read_axes(path)
    if axes:
        # lazy import: keeps `import zarr_utils` free of ome-types' pydantic build cost until a
        # store actually needs the OME-XML fallback (no cycle — ome_xml_utils has no cecelia deps).
        import cecelia.utils.ome_xml_utils as ome_xml_utils
        return ome_xml_utils.read_scale_from_ome_xml(path, axes)
    return None


# ── Staged store writing ──────────────────────────────────────────────────────
#
# The store-level counterpart to `write_atomic`/`write_json_atomic` in app/src/utils.jl. Those exist
# because a truncating write-mode open on a STATE FILE leaves a half-written file if the process dies
# mid-write; the same is true of a STORE, only worse, because a store is filled over minutes:
# open-mode-'w'-then-stream destroys the previous contents up front, so a cancelled re-run of an
# already-registered value_name leaves ccid.json advertising a store that is now partial. On a
# multi-level image the next read raises `KeyError: '1'`; on a SINGLE-level one there is no error at
# all — unwritten frames read as zeros and downstream measurement/tracking silently produce numbers
# from a partial segmentation.
#
# So: never write a final store path directly. Write into a staging sibling and rename it into place
# once the store is complete. A cancelled run then leaves the previous store untouched and its own
# staging dir behind as recognisable garbage.

STAGING_SUFFIX = '.partial'      # in progress, safe to delete
SUPERSEDED_SUFFIX = '.superseded'  # the old store, mid-promote; safe to delete
# Julia's maintenance sweep needs these two names too — see `_STORE_TMP_SUFFIXES` in
# app/src/maintenance.jl. Keep them in step; there is no shared constant across the languages.


@contextlib.contextmanager
def staged_store(final_path):
    """Yield a staging path to write a multiscales store into, then rename it onto ``final_path``.

        with zarr_utils.staged_store(out_path) as staging:
            group, level0, chunks = zarr_utils.open_multiscales_for_writing(staging, ...)
            ...stream frames into level0...
            zarr_utils.write_multiscale_pyramid(group, level0, ...)
        # out_path now exists, complete, and was never partial

    Use this for EVERY write of a store the object model can point at (a label store, an image
    version). See the block comment above for why.

    Cancellation is a SIGTERM/SIGKILL from the scheduler (`_kill_tree`), which runs no `finally`
    block — deliberately fine here: the staging dir survives as garbage and the real store is
    untouched, which is the entire point. A Python-level exception (a genuine task failure) does
    unwind, and drops the staging dir on the way out.

    There is deliberately no "write a store to look at and never promote it" mode. The task preview
    briefly had one (`scratch=True`); it was removed when the preview stopped writing to disk at all
    and started returning the mask block instead (`cecelia.utils.block_transfer`). Anything staged here
    is on its way to becoming real data.
    """
    staging = final_path + STAGING_SUFFIX

    # A staging dir here is debris from a previously killed run — the same self-healing the old
    # rmtree-the-target did, just aimed at garbage instead of at the user's data.
    if os.path.exists(staging):
        shutil.rmtree(staging)

    try:
        yield staging
    except BaseException:
        shutil.rmtree(staging, ignore_errors=True)
        raise

    promote_store(staging, final_path)


def promote_store(staging_path, final_path):
    """Rename a completed staging store onto its final path, replacing any previous store.

    Called for you by ``staged_store``. The old store is renamed aside FIRST and only deleted once
    the new one is in place, so the window in which ``final_path`` doesn't exist is two renames
    wide rather than however long an `rmtree` of a multi-GB store takes. If the process dies inside
    that window, the leftover is a `.superseded` sibling and the failure is a missing file — loud,
    not silent zeros."""
    if not os.path.isdir(staging_path):
        raise FileNotFoundError(
            f'nothing to promote — staging store missing: {staging_path}')

    superseded = final_path + SUPERSEDED_SUFFIX
    if os.path.exists(superseded):
        shutil.rmtree(superseded)

    had_previous = os.path.exists(final_path)
    if had_previous:
        _rename_store(final_path, superseded)

    try:
        _rename_store(staging_path, final_path)
    except BaseException:
        # Put the previous store back rather than leaving the object model pointing at nothing.
        if had_previous and not os.path.exists(final_path):
            _rename_store(superseded, final_path)
        raise

    if had_previous:
        shutil.rmtree(superseded, ignore_errors=True)


def _rename_store(src, dest):
    """``os.rename`` for a store directory, retrying briefly on a Windows sharing violation.

    On Windows renaming a directory fails with PermissionError while any handle inside it is open,
    and a store being promoted can legitimately be open elsewhere — the napari live preview reads
    the in-progress label store while the run finishes it. Handles there are per-chunk and
    short-lived, so a moment's wait clears it; without the retry a transient reader would fail a
    whole segmentation run at the last step. No-op on POSIX, which renames regardless."""
    for attempt in range(4):
        try:
            os.rename(src, dest)
            return
        except PermissionError:
            if attempt == 3:
                raise
            time.sleep(0.25)


# Public for a caller that has to move a store-shaped directory ASIDE without promoting a staged one
# (the denoise trainer clearing a perChannel bundle before a pooled write, `land_pooled`).
rename_store = _rename_store


def create_zarr_from_ndarray(im_array, dim_utils, reference_zarr=None, im_chunks=None,
                             store_path=None, ignore_channel=False, ignore_time=False,
                             copy_values=True, remove_previous=False, kind='image', zarr_format=None, separator=None):
    if im_chunks is None:
        im_chunks = chunks(reference_zarr)

    if ignore_channel is True:
        im_chunks = list(im_chunks)
        im_chunks.pop(dim_utils.dim_idx('C'))
        im_chunks = tuple(im_chunks)

    if ignore_time is True:
        im_chunks = list(im_chunks)
        im_chunks.pop(dim_utils.dim_idx('T', ignore_channel=ignore_channel))
        im_chunks = tuple(im_chunks)

    if len(im_array.shape) != len(im_chunks):
        im_chunks = list(im_chunks)
        im_chunks.pop(0)
        im_chunks = tuple(im_chunks)

    if remove_previous is True and os.path.exists(store_path):
        shutil.rmtree(store_path)

    # Format follows the reference store when there is one: this writes the level-0 array of a DERIVED
    # store, so it must match its source (ZARR_V3_PLAN D9). `create_multiscales` calls this for the
    # ndarray branch and has already opened the group in that format, so they cannot disagree.
    _enc = store_encoding_of(reference_zarr)
    fmt = zarr_format if zarr_format is not None else _enc['zarr_format']
    enc_sep = separator if separator is not None else _enc['separator']
    new_zarr = zarr.open_array(
        store_path,
        mode='w',
        shape=im_array.shape,
        chunks=im_chunks,
        dtype=native_dtype(im_array.dtype),
        zarr_format=fmt,
        **_codec_kwargs(kind, fmt, separator=enc_sep, open_array=True),
    )

    if copy_values is True:
        new_zarr[:] = im_array

    return new_zarr, im_chunks


# The axes a pyramid level halves. Shared, because anything expressed in level-0 pixels has to be
# rescaled by the SAME rule to stay meaningful at level n — the NGFF scale (`multiscales_metadata`)
# and the valid box (`read_valid_box`) must not each decide this for themselves.
DOWNSAMPLED_AXES = ('X', 'Y')

# ── Valid box: which part of a store is data, and which is padding ────────────────────────────
# A task may write a canvas bigger than its data — drift correction expands to hold the whole
# trajectory and drops each frame into a ZEROED canvas at its own offset, which on real movies
# leaves 3–56% padding (one goes from 8 z-planes to 18). Nothing in NGFF says where the data is,
# so a consumer either reads the padding as if it were background, or hunts down whichever task
# produced the store and re-derives its geometry.
#
# So it lives on the STORE, namespaced under `cecelia`, next to the pixels it describes: any
# consumer asks `read_valid_box(path)` and gets None — meaning "all of it" — for the stores that
# have no padding. One code path, no knowledge of the producer, and it survives a copy or export
# in a way a QC sidecar under `1/{uid}/qc/` does not.
#
# Coordinates are LEVEL-0 pixels in STORE axis order; `read_valid_box(path, level=n)` rescales.
CECELIA_ATTR = 'cecelia'


def write_valid_box(path, axes, boxes):
    """Record which region of ``path`` holds data. ``axes`` are the axis letters the box is given
    on (a subset — unlisted axes are wholly valid). ``boxes`` is either one ``{axis: (start, stop)}``
    for a static region, or ``{timepoint: {axis: (start, stop)}}`` when it moves per frame.

    Level-0 pixel coordinates. Writing this is the producer's job and it should pass the SAME
    numbers it placed the pixels with — for drift that is `correction_utils.drift_frame_slices`,
    the call the writer itself uses, so the region a consumer skips is the region the writer left
    empty rather than a second opinion about it."""
    axes = [str(a).upper() for a in axes]
    per_t = bool(boxes) and not isinstance(next(iter(boxes.values())), (list, tuple)) \
        and all(isinstance(k, (int, np.integer)) for k in boxes)

    def _one(b):
        return [[int(b[a][0]), int(b[a][1])] for a in axes]

    entry = {'axes': axes, 'perTimepoint': per_t}
    if per_t:
        entry['boxes'] = [_one(boxes[t]) for t in sorted(boxes)]
    else:
        entry['boxes'] = [_one(boxes)]

    g = zarr.open_group(series_base(path), mode='a')
    ns = dict(g.attrs.get(CECELIA_ATTR, {}))
    ns['validBox'] = entry
    g.attrs[CECELIA_ATTR] = ns
    return True


def write_label_passes(path, entries):
    """Record which segmentation PASS produced each label, as label-id ranges. Returns whether it did.

    A stacked run — a second cellpose model that picks up what the first missed, a coastal fragment
    pass after a cell pass — writes ONE label store, and the merged labels alone cannot answer "which
    pass found this object". Object SIZE is not a substitute: the cell pass can return a small object
    and the fragment pass a large one, which is exactly the confusion this exists to remove.

    Stored as RANGES rather than a per-label map or a per-pixel plane, because that is what the
    producer naturally knows: every group's write takes the next block of ids off one monotonic
    counter, so a run of two passes over thirty timepoints is a few dozen ranges rather than tens of
    thousands of entries or a second array the size of the labels.

    ``entries`` is ``[{'group': <group key>, 'from': lo, 'to': hi}, …]``, ids INCLUSIVE, disjoint.
    Ids that no longer exist are fine and expected: seam stitching merges a label into its neighbour
    and the size filters delete labels outright, so a range is an upper bound on what it covers, and
    a lookup only ever asks about ids that are actually present.
    """
    entries = [e for e in (entries or []) if int(e['to']) >= int(e['from'])]
    if not entries:
        return False
    g = zarr.open_group(series_base(path), mode='a')
    ns = dict(g.attrs.get(CECELIA_ATTR, {}))
    ns['labelPasses'] = [{'group': str(e['group']), 'from': int(e['from']), 'to': int(e['to'])}
                         for e in entries]
    g.attrs[CECELIA_ATTR] = ns
    return True


def read_label_passes(path):
    """``write_label_passes``'s entries, or ``[]`` when the store carries none.

    Empty is the honest answer for a single-pass run and for every store written before this existed
    — NOT "all one pass", which would be a claim the store does not make.
    """
    try:
        g = zarr.open_group(series_base(path), mode='r')
    except Exception:
        return []
    entries = (g.attrs.get(CECELIA_ATTR) or {}).get('labelPasses') or []
    return [{'group': str(e['group']), 'from': int(e['from']), 'to': int(e['to'])}
            for e in entries]


def with_new_cells(entries, new_cells):
    """`write_label_passes` entries after hand edits made ``new_cells`` (``[(id, parent id), …]``, oldest first).

    A split-off cell is of its parent's pass; one drawn by hand (parent 0) is of none. Its id is taken out
    of any range first: a range is an upper bound, so the next free id can fall in the last pass's.
    """
    entries = list(entries)
    for cell, parent in new_cells:
        group = label_pass_lookup(entries)(parent)
        cut = []
        for e in entries:
            if e['from'] <= cell <= e['to']:
                cut += [{**e, 'to': cell - 1}, {**e, 'from': cell + 1}]
            else:
                cut.append(e)
        entries = [e for e in cut if e['from'] <= e['to']]
        if group is not None:
            entries.append({'group': group, 'from': cell, 'to': cell})
    return entries


def write_label_edits_mark(path, log_id, seq):
    """Record that the hand edits of edit log ``log_id``, up to number ``seq``, are in this label store.

    Julia reads it (``label_edits_match``, app/src/label_edits.jl) to tell the store its log goes on
    from, from a mask made anew under the same name."""
    g = zarr.open_group(series_base(path), mode='a')
    ns = dict(g.attrs.get(CECELIA_ATTR, {}))
    ns['labelEdits'] = {'log': str(log_id), 'seq': int(seq)}
    g.attrs[CECELIA_ATTR] = ns


def label_pass_lookup(entries):
    """``label_id -> group key`` for `write_label_passes` entries; None for an id no range covers.

    A closure over sorted ranges rather than a dict, so it costs one binary search per query instead
    of materialising an entry per label — the ranges exist precisely because the label count is the
    big number here.
    """
    ranges = sorted(((int(e['from']), int(e['to']), str(e['group'])) for e in entries or []),
                    key=lambda r: r[0])
    starts = [r[0] for r in ranges]

    def lookup(label):
        label = int(label)
        i = bisect.bisect_right(starts, label) - 1
        if i < 0:
            return None
        lo, hi, group = ranges[i]
        return group if lo <= label <= hi else None

    return lookup


def pass_display_name(group):
    """A group key as the pass number a USER has already been shown — one-based.

    The key is a POSITION in the repeatable `models` group and is zero-based on the wire, but every
    surface a user reads numbers those entries from one: the form's entry headings and order chips
    (`ParamRenderer.vue`, `Number(entry.key) + 1`) and the preview's breakdown (`passLabel` in
    `frontend/src/utils/taskPreview.ts`). A gating dropdown offering "0" and "1" for the run whose
    preview said *pass 1 / pass 2* is the same fact under two numberings, and the reader cannot tell
    which end the mismatch is on.

    Non-numeric keys pass through unchanged — the same fallback `passLabel` takes, so a hand-written
    group name survives rather than becoming a misleading number.
    """
    try:
        return str(int(str(group)) + 1)
    except (TypeError, ValueError):
        return str(group)


def carry_valid_box(src, dst):
    """Carry ``src``'s valid box onto a DERIVED store ``dst``, unchanged. Returns whether it did.

    THE call for a task that rewrites an image without moving pixels — smoothing, AF correction,
    cellpose restoration. Those run on a drift-corrected parent whose canvas is mostly padding, and
    the box is the only record of where the data is; a derived store that drops it silently costs
    every downstream consumer the geometry its own parent already knew.

    **Carry, never re-derive, and never summarise.** `read_valid_box(src)` on a per-frame box returns
    the UNION over frames, which for a window that drifts across the canvas is nearly the whole
    canvas — writing that back is technically a valid box and practically worthless. This preserves
    per-frame boxes AS per-frame. (That exact mistake shipped in `smooth_run`, which is why this is a
    helper rather than four lines repeated per runner.)

    **Refuses when the geometry changed.** Carrying is only meaningful if `dst` holds the same pixels
    in the same places, so the BOXED axes are compared by size and a mismatch returns False without
    writing. Only the boxed axes: a label store legitimately drops C, and a box on Z/Y/X still
    describes it exactly. A crop, a resize or a Z-MIP changes one of those sizes and is refused. A
    per-frame box additionally needs T to survive at the same length, or the frame index it is keyed
    by means nothing.

    So a caller does not branch on any of this — `carry_valid_box(im_path, staging)` is correct
    unconditionally, and self-refuses in the modes where carrying would be a precise-looking lie
    (e.g. `segment.branching` keeps Z in 3D and drops it when flattening; the same call is right
    both ways). Absent, a consumer reads None as "all valid": one that skips padding merely does
    more work, one that measures the frame counts the padding as image (`docs/ARCHITECTURE.md`).
    """
    try:
        gs = zarr.open_group(series_base(src), mode='r')
        entry = (gs.attrs.get(CECELIA_ATTR) or {}).get('validBox')
    except Exception:
        return False
    if not entry or not entry.get('boxes'):
        return False

    axes = [str(a).upper() for a in entry['axes']]
    boxes = entry['boxes']

    # Same pixels in the same places on every axis the box speaks about, or it does not describe `dst`.
    try:
        src_ax = [str(a).upper() for a in (read_axes(src) or [])]
        dst_ax = [str(a).upper() for a in (read_axes(dst) or [])]
        src_shape = tuple(zarr.open_group(series_base(src), mode='r')['0'].shape)
        dst_shape = tuple(zarr.open_group(series_base(dst), mode='r')['0'].shape)
    except Exception:
        return False
    if len(src_ax) != len(src_shape) or len(dst_ax) != len(dst_shape):
        return False
    # A per-frame box is keyed by frame index, so T must survive unchanged for the keys to mean anything.
    for ax in (axes + (['T'] if entry.get('perTimepoint') else [])):
        if ax not in src_ax or ax not in dst_ax:
            return False
        if src_shape[src_ax.index(ax)] != dst_shape[dst_ax.index(ax)]:
            return False
    if entry.get('perTimepoint'):
        payload = {t: {ax: tuple(b[i]) for i, ax in enumerate(axes)} for t, b in enumerate(boxes)}
    else:
        payload = {ax: tuple(boxes[0][i]) for i, ax in enumerate(axes)}
    write_valid_box(dst, axes, payload)
    return True


def read_valid_box(path, level=0, timepoint=None):
    """The data region of a store as ``{axis: (start, stop)}``, or **None when the whole store is
    valid** — which is the common case, so a consumer can treat None as "no special handling".

    ``level`` rescales from the stored level-0 coordinates using the same downsampling rule as the
    NGFF scale (`DOWNSAMPLED_AXES`): start floors, stop ceils, so the box never crops real data.
    ``timepoint`` picks one frame of a per-frame box; omitted, a per-frame box returns the UNION
    over all frames — the smallest region containing every frame's data.

    A per-frame box is not a crop. Each frame sits at its own offset *because* the correction
    aligned them in the shared canvas; cropping each to its own box would put them back out of
    register. Crop to a common region or not at all. Note that the intersection across frames can
    be empty when the drift exceeds the stack depth, which is real on this data."""
    try:
        g = zarr.open_group(series_base(path), mode='r')
        entry = (g.attrs.get(CECELIA_ATTR) or {}).get('validBox')
    except Exception:
        return None
    if not entry or not entry.get('boxes'):
        return None

    axes = [str(a).upper() for a in entry['axes']]
    boxes = entry['boxes']
    if entry.get('perTimepoint') and timepoint is not None:
        sel = boxes[int(timepoint)]
    elif entry.get('perTimepoint'):
        sel = [[min(b[i][0] for b in boxes), max(b[i][1] for b in boxes)] for i in range(len(axes))]
    else:
        sel = boxes[0]

    out = {}
    for ax, (lo, hi) in zip(axes, sel):
        if level and ax in DOWNSAMPLED_AXES:
            f = 2 ** int(level)
            lo, hi = lo // f, -(-hi // f)        # floor / ceil — never crop real data
        out[ax] = (int(lo), int(hi))
    return out


# ── Intensity gain: the factor a channel's stored values were multiplied by ───────────────────
# Smoothing scales an integer image up to keep its precision, by a factor estimated from that image.
# Whatever MEASURES intensities divides it out again, or images would differ by their factors.

def write_intensity_gain(path, gains, unknown=()):
    """Record on ``path`` that its channels were multiplied by ``gains`` (``{channel index: factor}``).
    A factor of 1 is recorded too: a store without the record says nothing about how it was scaled.
    ``unknown``: channels that may also hold a factor nobody recorded, so measuring them warns
    (`smooth_gain_findings`, Julia)."""
    g = zarr.open_group(series_base(path), mode='a')
    ns = dict(g.attrs.get(CECELIA_ATTR, {}))
    ns['intensityGain'] = {str(int(c)): float(v) for c, v in gains.items()}
    ns['intensityGainUnknown'] = sorted(int(c) for c in unknown)
    g.attrs[CECELIA_ATTR] = ns


def read_intensity_gain(path):
    """``write_intensity_gain``'s ``{channel index: factor}``; ``{}`` for a store without one. A channel
    not in it was not scaled."""
    g = zarr.open_group(series_base(path), mode='r')
    return {int(c): float(v) for c, v in
            ((g.attrs.get(CECELIA_ATTR) or {}).get('intensityGain') or {}).items()}


def read_unknown_gain(path, unrecorded=()):
    """The channels of ``path`` that may hold a factor nobody recorded. A store without any record can't say:
    ``unrecorded`` is then the answer, from the caller that knows how the image was made."""
    g = zarr.open_group(series_base(path), mode='r')
    ns = g.attrs.get(CECELIA_ATTR) or {}
    return {int(c) for c in ((ns.get('intensityGainUnknown') or []) if 'intensityGain' in ns else unrecorded)}


def carry_intensity_gain(src, dst):
    """Carry ``src``'s intensity gain onto a derived store whose channels are ``src``'s, in its order and
    units. Returns whether there was one. A task that rescales each channel to its own range must not:
    the factor is gone from those values."""
    gains = read_intensity_gain(src)
    if gains:
        write_intensity_gain(dst, gains, read_unknown_gain(src))
    return bool(gains)


def multiscales_metadata(axes, nscales, scale_for_axis=None, keyword='datasets',
                         unit_for_axis=None):
    """Build the NGFF ``multiscales`` attr value (a 1-element list) shared by every multiscale
    writer — the image writer (`create_multiscales`) and the label writer
    (`segmentation_utils._write_labels_zarr`). One place that decides the datasets/axes/scale
    shape, so the layout can't drift between the two.

    ``axes``: ordered axis letters for the stored array (e.g. ``['T','C','Y','X']``, or the
    channel-dropped label axes). Empty → no ``axes`` key and no scale (legacy no-metadata store).
    ``scale_for_axis``: maps an axis letter → base physical scale (missing → 1.0). None → omit
    ``coordinateTransformations``. XY axes are downsampled by ``2**level``; all other axes keep
    the base scale.
    ``unit_for_axis``: maps an axis letter → unit string for the NGFF ``axes`` entry (e.g.
    ``{'T': 's', 'Z': 'um'}``). Missing/None → the axis gets ``type`` but no ``unit``.
    ``keyword``: the datasets key (``'datasets'``)."""
    axes = list(axes or [])
    datasets = []
    for lvl in range(nscales):
        entry = {'path': str(lvl)}
        if axes and scale_for_axis is not None:
            entry['coordinateTransformations'] = [{'type': 'scale', 'scale': [
                float(scale_for_axis.get(ax, 1.0)) * (2 ** lvl if ax in DOWNSAMPLED_AXES else 1.0)
                for ax in axes
            ]}]
        datasets.append(entry)
    ms_entry = {keyword: datasets}
    if axes:
        # `type` (and `unit` where known) per the NGFF axes spec. Without them a reader gets a
        # bare number and cannot tell seconds from micrometres — napari then labels every axis
        # with the spatial unit, so a correct time scale would still render as "10 um".
        ms_entry['axes'] = [ngff_axis_entry(ax, (unit_for_axis or {}).get(ax)) for ax in axes]
    return [ms_entry]


def calibration_for_axes(dim_utils, axes):
    """``(scale_for_axis, unit_for_axis)`` for a store's axes — the ONE derivation of "what physical
    calibration do these axes carry", shared by every NGFF writer (`create_multiscales`,
    `open_multiscales_for_writing`). ``(None, None)`` when there is nothing to say.

    Both were previously derived inline, twice, and the copies had already drifted: the streaming
    writer omitted units entirely, so every drift/AF/cellpose-corrected store shipped a unit-less
    t axis and depended on the OME-XML fallback to render its timestamp at all.

    Scale is mapped by axis NAME off ``dim_utils``' OWN order — never zipped positionally against
    ``axes``, which the caller may have overridden (a label store drops C; branching can drop Z or
    T), or a store that dropped an axis inherits its neighbours' scales.

    The t axis gets a ``unit`` only when the interval is actually KNOWN. Without a ``TimeIncrement``
    the t scale falls back to 1.0, and stamping a unit on that turns a placeholder into a claim of
    "1 second per frame" — `im_time_increment_unit()` returns 's' by default whether or not one was
    found. Readers on both sides (`read_time_increment`, Julia `read_ome_metadata`) gate on the unit
    being present precisely so an unknown interval stays visibly unknown.
    """
    if not axes or dim_utils is None:
        return None, None
    axes = [str(a).upper() for a in axes]
    src = {ax: (float(s) if s is not None else 1.0)
           for ax, s in zip(dim_utils.im_dim_order, dim_utils.im_scale())}
    scale_for_axis = {ax: src.get(ax, 1.0) for ax in axes}
    # Spatial units from the per-axis accessor (not one unit assumed for all); T from OME's
    # TimeIncrementUnit, and only when there is an increment to attach it to.
    unit_for_axis = {ax.upper(): u for ax, u in dim_utils.im_physical_units().items()}
    if dim_utils.is_timeseries() and dim_utils.im_time_increment() is not None:
        unit_for_axis['T'] = dim_utils.im_time_increment_unit()
    return scale_for_axis, unit_for_axis


# NGFF/dim_utils unit vocabulary → the abbreviation OME-XML uses. The Julia side keeps its own copy
# (`omezarr.jl::_OME_XML_UNIT`) because it cannot call in here; the cross-language golden test
# (app/test/runtests.jl → "calibration writers agree across languages") is what keeps them equal.
_OME_XML_UNIT = {'micrometer': 'µm', 'micrometre': 'µm', 'micron': 'µm', 'microns': 'µm', 'um': 'µm',
                 'µm': 'µm', 'nanometer': 'nm', 'nanometre': 'nm', 'nm': 'nm',
                 'millimeter': 'mm', 'millimetre': 'mm', 'mm': 'mm', 'second': 's', 'sec': 's', 's': 's',
                 'millisecond': 'ms', 'ms': 'ms', 'minute': 'min', 'min': 'min', 'hour': 'h', 'h': 'h'}


def _ome_unit_symbol(unit):
    """The OME-XML symbol for a unit name or symbol, or None when it has none — a writer then leaves
    the value out: a unit outside OME's `UnitsLength`/`UnitsTime` makes the document invalid, and a
    bare value is read in OME's default unit. Julia's twin: `calibration.jl::ome_xml_unit_name`."""
    if not unit:
        return None
    # Resolved the way analysis resolves it (`units.length_unit_um`: lowercase + strip), so the XML
    # states the unit the measures compute with; only a unit analysis doesn't convert falls through
    # to an exact OME symbol ('µs', 'd', 'Å').
    u = str(unit).strip()
    if u.lower() in _OME_XML_UNIT:
        return _OME_XML_UNIT[u.lower()]
    from ome_types.model import UnitsLength, UnitsTime    # lazy: see read_scale
    return u if u in {e.value for e in UnitsLength} | {e.value for e in UnitsTime} else None


def write_calibration(path, dim_utils, axes=None):
    """Stamp a store's physical calibration into BOTH of its on-disk copies — the NGFF ``.zattrs``
    (per-level ``scale`` + axis ``unit``s) and the OME-XML ``<Pixels>`` attributes — from ONE
    derivation (`calibration_for_axes`). Returns True if anything was written.

    THE point of this function is that the two copies cannot be written apart. They are read by
    different consumers — napari and coastal read NGFF, every Python task reads OME-XML through
    `DimUtils` — and each was previously written by a different call from a different source: the
    NGFF one from `dim_utils`, the OME-XML one copied verbatim from the source store by
    `save_meta_in_zarr`. Nothing checked that they agreed, and repeatedly they did not: a store
    shipped `TimeIncrement="10.0"` in XML against a `1.0` NGFF t scale, and napari picked the NGFF
    one. Call this after the pixels and the OME-XML sidecar are in place.

    Idempotent, and safe on a store created by any writer: the NGFF axes/levels are read back off
    disk rather than assumed, and everything else in the ``multiscales`` entry (``version``,
    ``name``, …) is preserved. A store with no OME-XML sidecar (a label store) just gets the NGFF
    half.

    ``dim_utils`` is the authority for what the calibration IS — so this writes what the task could
    see. A value only the importer can derive (the per-plane DeltaT interval, an ImageJ Z fix) is
    applied afterwards by the Julia side through `sync_zarr_calibration!`, which is the same stamp
    against the same two copies.
    """
    ms = read_multiscales_meta(path)
    store_axes = [str(a['name']).upper() for a in ms.get('axes', [])]
    if not store_axes and axes:
        store_axes = [str(a).upper() for a in axes]
    if not store_axes or dim_utils is None:
        return False

    scale_for_axis, unit_for_axis = calibration_for_axes(dim_utils, store_axes)

    # NGFF half. Rebuild via the shared builder (so the per-level X/Y downsampling rule lives in one
    # place, not a third copy of it) and merge over the entry already on disk, keeping its extra keys.
    keyword = 'datasets' if 'datasets' in ms else next(
        (k for k, v in ms.items() if isinstance(v, list) and v and isinstance(v[0], dict)
         and 'path' in v[0]), 'datasets')
    nscales = len(ms.get(keyword, [])) or 1
    built = multiscales_metadata(store_axes, nscales, scale_for_axis=scale_for_axis,
                                 keyword=keyword, unit_for_axis=unit_for_axis)[0]
    g = zarr.open_group(series_base(path), mode='a')
    entry = {**ms, **built}
    # A re-stamp is also the repair path for a store written before the version was declared, so fill
    # it in when absent. v2 ONLY: 0.5 moved the version to `ome` (where `write_ngff_attrs` keeps it),
    # and a per-entry `version` is not a valid key there.
    if _group_format(g) < 3:
        entry.setdefault('version', NGFF_VERSION_BY_FORMAT[2])
    write_ngff_attrs(g, {'multiscales': [entry]})   # v3 keeps these under `ome`

    # OME-XML half — only the calibration attrs; the rest of the sidecar (channels, planes) is the
    # source's and stays untouched.
    from cecelia.utils import ome_xml_utils     # lazy: see read_scale
    omexml = ome_xml_utils.load_ome_xml(path)
    if omexml is None:
        return True
    px = omexml.images[0].pixels
    for ax, attr in (('X', 'physical_size_x'), ('Y', 'physical_size_y'), ('Z', 'physical_size_z')):
        if ax not in scale_for_axis:
            continue
        unit = _ome_unit_symbol(unit_for_axis.get(ax))
        if unit_for_axis.get(ax) and unit is None:
            continue                     # no OME symbol: leave the source's value + unit as they are
        setattr(px, attr, float(scale_for_axis[ax]))
        unit and setattr(px, f'{attr}_unit', unit)
    # T only when the interval is known — same gate as the NGFF unit (see calibration_for_axes);
    # writing the 1.0 placeholder here would re-create the divergence from the other direction.
    t_unit = _ome_unit_symbol(unit_for_axis.get('T'))
    if 'T' in scale_for_axis and t_unit:
        px.time_increment = float(scale_for_axis['T'])
        px.time_increment_unit = t_unit
    ome_xml_utils.write_ome_xml(path, omexml)
    return True


def create_multiscales(im_array, filepath, dim_utils=None, im_chunks=None,
                       x_idx=None, y_idx=None, nscales=1, keyword='datasets',
                       ignore_channel=False, reference_zarr=None, mode='w',
                       squeeze=False, idx_adjust=0, axes=None, kind='image',
                       zarr_format=None, shards=None, separator=None):
    """``kind``: ``'image'`` (intensity data, the default) or ``'labels'``. It picks the compressor —
    see `store_compressor`; the two need opposite settings and the caller is the only one that knows
    which it is writing. A label caller that forgets it loses ~40% of the compression, silently.

    ``axes``: explicit axis letters for the array being written, overriding the ones derived
    from ``dim_utils``. Pass this whenever the stored array's rank differs from the source image's
    — e.g. a LABEL store (no channel axis), or one where Z or T has been collapsed.

    Without it the axes and the per-axis ``scale`` are taken from ``dim_utils`` verbatim, which
    silently mislabels such a store: the branch-labels writer produced a 3-axis ``(T, Y, X)`` array
    tagged ``t,c,z,y,x`` with scale ``[1, 1, 3.0, 0.596, 0.596]``, so anything reading the scale
    positionally gave Y the Z step (3.0 µm) — a 5× stretch. See
    docs/todo/SPATIAL_ANISOTROPY_PLAN.md finding A8.

    ``zarr_format``: 2 or 3. **Default `None` means INHERIT from ``reference_zarr``**, falling back to 2
    — derived stores take their format from their source and only the import chooses it
    (`docs/todo/ZARR_V3_PLAN.md` D9). Pass it explicitly only where there is no source to inherit from.

    ``shards``: v3 only, and **only for a store written once, sequentially**. A shard is one file holding
    many chunks, so touching one chunk rewrites the whole shard (D8) — a streamed or tiled writer whose
    write unit is smaller than a shard pays that cost on every write and can race another worker on the
    same shard. Ignored for v2.
    """
    # v2 unless told otherwise, and "told otherwise" normally means the SOURCE store was v3
    # (`store_encoding_of`). A v2 original must not acquire a v3 derived variant.
    # `is not None`, not truthiness: `reference_zarr` may be a dask/zarr Array, whose `__bool__`
    # raises `ValueError: The truth value of a Array is ambiguous`.
    enc = store_encoding_of(reference_zarr) if reference_zarr is not None else None
    if zarr_format is None:
        zarr_format = enc['zarr_format'] if enc else 2
    if separator is None:
        separator = enc['separator'] if enc else None
    multiscales_zarr = zarr.open_group(filepath, mode=mode, zarr_format=zarr_format)

    # Build the multiscales metadata (shared builder — see multiscales_metadata). Axes come from
    # dim_utils unless the caller declared the stored array's own; the calibration those axes carry
    # comes from the shared derivation (see calibration_for_axes).
    if axes is not None:
        axes = [str(a).upper() for a in axes]
    else:
        axes = list(dim_utils.im_dim_order) if (dim_utils is not None and dim_utils.im_dim_order) else []
    scale_for_axis, unit_for_axis = calibration_for_axes(dim_utils, axes)
    ms_meta = multiscales_metadata(
        axes, nscales, scale_for_axis=scale_for_axis, keyword=keyword,
        unit_for_axis=unit_for_axis)
    # Stamped where this format keeps it, versioned — see `write_multiscales_attrs`. `ngff_attrs` is
    # the read-side counterpart; one place per direction.
    write_multiscales_attrs(multiscales_zarr, ms_meta, zarr_format)

    if is_dask(im_array):
        import dask.array as da
        # Write into the group so the sub-array inherits zarr v2 format. Chunk PER PLANE — NOT with the
        # dask array's own chunksize, which for a correction built via `chunks='auto'` spans the whole
        # T/C axes (~128 MB chunks) and makes every napari plane access a full-timecourse read.
        pchunks = plane_chunks(im_array.shape, dim_utils, xy_tile=store_xy_tile(reference_zarr))
        dest = multiscales_zarr.create_array(
            "0", shape=im_array.shape, chunks=pchunks, dtype=native_dtype(im_array.dtype),
            **_codec_kwargs(kind, zarr_format, shards=shards, separator=separator)
        )
        # Rechunk the SOURCE to the destination grid before storing. `da.store(lock=False)` is only safe
        # when each dest chunk has exactly one writer; im_array's own (auto) chunking does NOT align with
        # the per-plane dest grid, so without this two source blocks can race on a shared dest chunk
        # (zarr writes are read-modify-write per chunk file) → scrambled planes, worst on EXPANDED
        # outputs like drift (non-512-aligned canvas). Aligning source→dest keeps it 1-writer-per-chunk,
        # safe AND parallel (same pattern rechunk_zarr.py already uses). See docs/todo — regression from
        # the per-plane-chunking change, which kept lock=False after making dest chunks differ from source.
        da.store(im_array.rechunk(pchunks), dest, lock=False)
        im_chunks = list(pchunks)
    elif isinstance(im_array, zarr.Array):
        dest = multiscales_zarr.create_array("0", shape=im_array.shape, chunks=im_array.chunks,
                                            dtype=native_dtype(im_array.dtype),
                                            **_codec_kwargs(kind, zarr_format, separator=separator))
        dest[:] = im_array[:]
        im_chunks = chunks(im_array)
    else:
        _, im_chunks = create_zarr_from_ndarray(
            im_array, dim_utils,
            reference_zarr=reference_zarr,
            im_chunks=im_chunks,
            store_path=os.path.join(filepath, "0"),
            ignore_channel=ignore_channel, kind=kind,
            zarr_format=zarr_format, separator=separator)   # must match the group opened above

    if nscales > 1:
        write_multiscale_pyramid(
            multiscales_zarr, im_array, dim_utils, nscales, im_chunks,
            x_idx=x_idx, y_idx=y_idx, ignore_channel=ignore_channel,
            squeeze=squeeze, idx_adjust=idx_adjust, kind=kind)


_DERIVE_T = object()   # sentinel: derive the time axis from dim_utils


#: Elements one pyramid write may hold in memory. Past this, a level (one timepoint of it, with a time
#: axis — a slide's label store keeps a T of 1) is written in bands of rows, not as one read — level 1 of a
#: nine-channel 1.5 Gpx scan is 7 GB in one piece.
PYRAMID_BAND_ELEMENTS = 64 * 1024 * 1024


def _pyramid_bands(src_slices, dest_shape, dest_chunks):
    """``[(write, read)]`` index pairs that fill one pyramid level: the whole level in one pair when it
    is at most `PYRAMID_BAND_ELEMENTS`, else bands of rows along its Y axis (the first strided
    axis of ``src_slices``), each a whole number of chunks deep. Pure."""
    whole = [(tuple(slice(None) for _ in dest_shape), tuple(src_slices))]
    n = int(np.prod(dest_shape)) if len(dest_shape) else 0
    if n <= PYRAMID_BAND_ELEMENTS:
        return whole
    y_ax = next((d for d, sl in enumerate(src_slices)
                 if isinstance(sl, slice) and (sl.step or 1) > 1), None)
    if y_ax is None:
        return whole
    rows = dest_shape[y_ax]
    per_row = n // max(1, rows)
    chunk = max(1, int(dest_chunks[y_ax]))
    band = max(chunk, (PYRAMID_BAND_ELEMENTS // max(1, per_row)) // chunk * chunk)
    ysl = src_slices[y_ax]
    start, step = (ysl.start or 0), ysl.step
    out = []
    for r0 in range(0, rows, band):
        r1 = min(rows, r0 + band)
        wr = [slice(None)] * len(dest_shape); wr[y_ax] = slice(r0, r1)
        rd = list(src_slices); rd[y_ax] = slice(start + r0 * step, start + r1 * step, step)
        out.append((tuple(wr), tuple(rd)))
    return out


def write_multiscale_pyramid(multiscales_zarr, level_source, dim_utils, nscales, im_chunks,
                             x_idx=None, y_idx=None, t_idx=_DERIVE_T, ignore_channel=False,
                             squeeze=False, idx_adjust=0, kind='image', on_progress=None):
    """Write downsampled pyramid levels 1..nscales-1 into an already-created multiscales group,
    slicing ``level_source`` (numpy / dask / an on-disk zarr level-0) with power-of-two XY strides.

    Shared by ``create_multiscales``, the streaming correction/cellpose writers, and the label
    writer. When the source is a timeseries, each level is filled ONE TIMEPOINT AT A TIME, so
    building the pyramid from an on-disk level 0 never pulls the whole stack back into RAM. Values
    are identical to slicing the full array in one go (levels downsample level 0, not each other).

    ``t_idx`` defaults to being derived from ``dim_utils`` (the image case). Callers whose axis
    layout differs from the image — e.g. the label store, which has no channel axis — pass an
    explicit ``t_idx`` (an int, or None for no time axis) together with explicit ``x_idx``/``y_idx``
    and ``dim_utils=None``."""
    if nscales <= 1:
        return

    shape0 = tuple(level_source.shape)
    slices = slice_utils.create_slices_multiscales(
        shape0, dim_utils=dim_utils,
        x_idx=x_idx, y_idx=y_idx,
        nscales=nscales - 1, ignore_channel=ignore_channel,
        squeeze=squeeze, idx_adjust=idx_adjust)

    if t_idx is _DERIVE_T:
        t_idx = dim_utils.dim_idx('T') if (dim_utils is not None and dim_utils.is_timeseries()) else None

    def _read(src_slice):
        return fortify(level_source[src_slice]) \
            if is_dask(level_source) else level_source[src_slice]

    for i, x in enumerate(slices):
        # destination shape = length of each (strided) source slice
        dest_shape = tuple(len(range(*x[d].indices(shape0[d]))) for d in range(len(shape0)))
        # clamp chunks to the (downsampled) level so a deep pyramid on a small array never asks for
        # a chunk larger than the axis — only the chunk layout changes, never the pixel values
        dest_chunks = tuple(max(1, min(c, s)) for c, s in zip(im_chunks, dest_shape))
        dest = multiscales_zarr.create_array(
            str(i + 1), shape=dest_shape, chunks=dest_chunks, dtype=native_dtype(level_source.dtype),
            **_codec_kwargs(kind, _group_format(multiscales_zarr),
                            separator=_group_separator(multiscales_zarr)))
        n_t = 1 if t_idx is None else shape0[t_idx]
        total = len(slices) * n_t
        if t_idx is None:
            for wr, rd in _pyramid_bands(x, dest_shape, dest_chunks):
                dest[wr] = _read(rd)
            if on_progress is not None:
                on_progress(i + 1, total)
        else:
            for t in range(n_t):
                rd = list(x);              rd[t_idx] = slice(t, t + 1, 1)
                one_t = list(dest_shape);  one_t[t_idx] = 1
                for wr, band_rd in _pyramid_bands(tuple(rd), tuple(one_t), dest_chunks):
                    wr = list(wr);         wr[t_idx] = slice(t, t + 1, 1)
                    dest[tuple(wr)] = _read(band_rd)
                if on_progress is not None:
                    on_progress(i * n_t + t + 1, total)


def level_region(axes, full_shape, bounds, stride):
    """``(level_shape, region, block_sub)`` for a pyramid level at XY ``stride``: the level's shape,
    where the region lands in it, and which pixels of the region-sized block land there. Picks the
    same source pixels as `write_multiscale_pyramid` (every ``stride``-th from 0), so
    the preview's levels match what the run's label pyramid will show."""
    shape, region, sub = [], [], []
    for ax, n in zip(axes, full_shape):
        if ax not in ('Y', 'X'):
            shape.append(n)
            b = bounds.get(ax) if bounds else None
            region.append(slice(None) if b is None else slice(int(b[0]), int(b[1])))
            sub.append(slice(None))
            continue
        shape.append(-(-n // stride))
        b = bounds.get(ax) if bounds else None
        lo, hi = (0, n) if b is None else (int(b[0]), int(b[1]))
        j0, j1 = -(-lo // stride), -(-hi // stride)       # level pixels whose source is in [lo, hi)
        region.append(slice(j0, j1))
        sub.append(slice(j0 * stride - lo, j1 * stride - lo, stride) if j1 > j0 else slice(0, 0))
    return tuple(shape), tuple(region), tuple(sub)


def write_region_levels(staging, block, axes, full_shape, bounds, im_path, kind):
    """Write a region-sized ``block`` into a FULL-image-sized multiscales group at ``staging``, with
    as many levels as the source image — a zoomed-out viewer reads it at the image's level, exactly
    as it reads the real store. Shared by the task preview (`preview_worker`) and the agent's scratch
    layers (`cecelia_client.show_layer`). Only the chunks the region overlaps are written; the rest
    read back as the fill value 0.

    Zarr format, separator and XY chunk are inherited from the source image (`store_xy_tile`, so the
    preview reads like the store it stands in for); the codec follows ``kind``
    (`'labels'` / `'image'`) — the same rule `_open_label_store` in segmentation_utils follows."""
    enc = store_encoding_of(im_path) if im_path else {'zarr_format': 2, 'separator': None}
    fmt = enc.get('zarr_format', 2)
    separator = enc.get('separator')
    nscales = len(open_as_zarr(im_path, as_dask=False)[0]) if im_path else 1
    xy = store_xy_tile(im_path) or DEFAULT_XY_TILE
    full = tuple(int(x) for x in full_shape)
    axes_up = [str(a).upper() for a in axes]

    g = zarr.open_group(staging, mode='w', zarr_format=fmt)
    write_multiscales_attrs(g, multiscales_metadata(axes_up, nscales), fmt)
    for lv in range(nscales):
        shape, region, sub = level_region(axes_up, full, bounds, 2 ** lv)
        # Per-plane on Y/X so writing the region touches only the chunks that overlap it.
        chunks = tuple(min(shape[i], xy) if ax in ('Y', 'X') else 1 for i, ax in enumerate(axes_up))
        arr = g.create_array(
            str(lv), shape=shape, chunks=chunks, dtype=block.dtype, fill_value=0,
            **_codec_kwargs(kind, fmt, separator=separator))
        arr[region] = np.ascontiguousarray(block[sub])


def write_label_pyramid(multiscales_zarr, level0, axes, nscales, chunks):
    """`write_multiscale_pyramid` for a LABEL store: X/Y/T found by name in the label's own ``axes``
    (no channel axis, possibly no Z/T), downsampled nearest so ids stay ids. Every label writer
    passes the IMAGE's level count as ``nscales`` — a mask shallower than its image has no level for
    a zoomed-out viewer to draw, and reading full-res on a large tilescan instead is not an option."""
    axes = [str(a).upper() for a in axes]
    write_multiscale_pyramid(
        multiscales_zarr, level0, None, nscales, list(chunks),
        x_idx=axes.index('X'), y_idx=axes.index('Y'),
        t_idx=axes.index('T') if 'T' in axes else None, kind='labels')


def backfill_label_pyramid(label_path, target_nscales, axes=None,
                           scale_for_axis=None, unit_for_axis=None, on_progress=None):
    """Bring an existing label store up to ``target_nscales`` levels with usable NGFF metadata.
    Two-part fix; returns ``(levels_added, metadata_rewritten)``.

    A store can be broken in either direction and this helper handles both:

    * **Missing levels.** Segmentation runs before commit 8ec784a3 (2026-07-23) — and any legacy
      import via `legacy_migrate` — produced a single-level label store against a multi-level
      image. The browser's `?labels=` request clamps to the served level; L0 voxels get drawn
      into an L2-sized slot at 4× stride → outlines render 2^L too large
      (api/src/viewer_api.jl:479-491).

    * **Unreadable metadata.** Old-R stores wrote `multiscales[0].labels: [{path:"0"},…]` instead
      of `datasets`, sometimes with the pyramid already on disk. `read_multiscales_meta` returns
      an empty ``datasets``, `store_pyramid_levels` returns 1, same bug.

    ``axes`` / ``scale_for_axis`` / ``unit_for_axis`` are what to stamp into the rewritten
    metadata (typically read from the sibling image via `read_axes` + `calibration_for_axes`).
    None on any means "keep whatever the current metadata carries", which is only correct when
    the metadata is already `datasets`-shaped and has axes.

    Preserves the store's existing chunk shape, dtype, format (v2/v3), codec and separator.
    """
    base = series_base(label_path)
    g = zarr.open_group(base, mode='a')
    fmt = _group_format(g)
    sep = _group_separator(g)

    ms_raw = _raw_label_multiscales(label_path)
    on_disk_lvls = sorted(int(name) for name in g.array_keys() if str(name).isdigit())
    if 0 not in on_disk_lvls:
        raise ValueError(f"{label_path}: no level-0 array — not a label store this helper can extend")

    # Prefer caller-provided axes/scale; otherwise fall back to what the metadata already says
    # (datasets shape only). Axes are always upper-cased so downstream lookups are case-safe.
    ms_axes = [str(a['name']).upper() for a in ms_raw.get('axes', [])]
    axes = [str(a).upper() for a in axes] if axes else ms_axes
    if not axes:
        raise ValueError(f"{label_path}: no axes on disk and none supplied; cannot pick XY for downsampling")
    if scale_for_axis is None:
        scale_for_axis = _existing_scale_map(ms_raw, axes)
    unit_for_axis = dict(unit_for_axis or (read_axis_units(label_path) or {}))
    unit_for_axis = {ax.upper(): u for ax, u in unit_for_axis.items()}

    level0 = g['0']
    chunks = list(level0.chunks)
    x_idx = axes.index('X')
    y_idx = axes.index('Y')
    t_idx = axes.index('T') if 'T' in axes else None

    from cecelia.utils import slice_utils
    shape0 = tuple(level0.shape)
    slices = slice_utils.create_slices_multiscales(
        shape0, dim_utils=None, x_idx=x_idx, y_idx=y_idx,
        nscales=target_nscales - 1)

    n_t = 1 if t_idx is None else shape0[t_idx]
    added = 0
    for i, x in enumerate(slices):
        lvl = i + 1
        if lvl in on_disk_lvls:
            continue  # skip levels that are already on disk (whether or not metadata knew about them)
        dest_shape = tuple(len(range(*x[d].indices(shape0[d]))) for d in range(len(shape0)))
        dest_chunks = tuple(max(1, min(c, s)) for c, s in zip(chunks, dest_shape))
        dest = g.create_array(
            str(lvl), shape=dest_shape, chunks=dest_chunks,
            dtype=native_dtype(level0.dtype),
            **_codec_kwargs('labels', fmt, separator=sep))
        if t_idx is None:
            dest[:] = level0[tuple(x)]
        else:
            for t in range(n_t):
                rd = list(x);              rd[t_idx] = slice(t, t + 1, 1)
                wr = [slice(None)] * len(dest_shape); wr[t_idx] = slice(t, t + 1, 1)
                dest[tuple(wr)] = level0[tuple(rd)]
                if on_progress is not None:
                    on_progress(added * n_t + t + 1,
                                (target_nscales - len(on_disk_lvls)) * n_t)
        added += 1

    final_lvls = sorted(int(name) for name in g.array_keys() if str(name).isdigit())
    nscales = max(target_nscales, len(final_lvls))

    # Rewrite metadata if the on-disk shape is legacy (`labels` key), or the level count changed,
    # or axes weren't stamped. Non-multiscales keys on the original entry are preserved.
    needs_rewrite = (
        'labels' in ms_raw and 'datasets' not in ms_raw
        or len(ms_raw.get('datasets', [])) != nscales
        or not ms_raw.get('axes'))
    if needs_rewrite:
        built = multiscales_metadata(
            axes, nscales, scale_for_axis=scale_for_axis,
            unit_for_axis=unit_for_axis)[0]
        # Drop keys that don't belong in the current shape (the legacy `labels` alias would
        # otherwise coexist with `datasets` and confuse readers that check either).
        preserved = {k: v for k, v in ms_raw.items()
                     if k not in ('datasets', 'axes', 'labels', 'version')}
        write_multiscales_attrs(g, [{**preserved, **built}], fmt)
    return added, needs_rewrite


def _raw_label_multiscales(path):
    """Return the raw first multiscales entry, WITHOUT the empty-datasets fallback in
    `read_multiscales_meta` — needed here because we want to see the legacy `labels` key too.
    ``{}`` if no NGFF attrs at all."""
    for candidate in (os.path.join(path, "0"), path):
        if not os.path.isdir(candidate):
            continue
        try:
            g = zarr.open_group(candidate, mode='r')
            ms = ngff_attrs(g.attrs).get('multiscales')
            if ms:
                return ms[0] if isinstance(ms, list) else {}
        except Exception:
            continue
    return {}


def _existing_scale_map(ms_entry, axes):
    """Read a base per-axis scale from a multiscales entry's first dataset, keyed by axis name.
    None if the entry has no scale (a legacy store — caller must supply one)."""
    for ds in ms_entry.get('datasets', [])[:1]:
        for tr in ds.get('coordinateTransformations', []):
            if tr.get('type') == 'scale' and len(tr['scale']) == len(axes):
                return {ax: float(tr['scale'][i]) for i, ax in enumerate(axes)}
    return None


def open_multiscales_for_writing(filepath, shape, dtype, dim_utils,
                                 nscales=1, keyword='datasets', mode='w', kind='image',
                                 axes=None,
                                 reference_zarr=None, zarr_format=None, shards=None, separator=None):
    """Create a multiscales group + an EMPTY, per-plane-chunked level-0 array on disk, write the
    NGFF ``multiscales`` metadata, and return ``(group, level0, pchunks)``.

    Stream data into ``level0`` (e.g. one timepoint or one channel at a time), then call
    ``write_multiscale_pyramid(group, level0, dim_utils, nscales, pchunks)`` to build the
    downsampled levels from the on-disk level 0. This keeps peak memory at ~one plane instead of
    the whole T×C×Z×Y×X image — the drift / AF / cellpose correction tasks used to allocate the
    entire corrected image in RAM (and OOM on large time-lapses). Metadata and chunking mirror the
    dask branch of ``create_multiscales`` exactly, so the resulting store is byte-for-byte the same
    layout — only the fill is streamed. Both derive their calibration from `calibration_for_axes`,
    which is what makes "exactly" true: this writer used to derive its own, without units, so the
    corrected stores it produces carried a unit-less t axis and leant on the OME-XML fallback.

    ``axes``: explicit axis letters for the array being written, overriding the ones derived from
    ``dim_utils``. Symmetric with `create_multiscales` — pass this whenever the stored array's rank
    differs from the source image's (a LABEL store with no channel axis, or one that collapsed Z/T).
    Without it a label writer streaming through here would inherit the source's ``t,c,z,y,x`` while
    filling a channel-less array and end up with the branch-labels bug (finding A8): a positional
    scale reader gave Y the Z step. Calibration is looked up by axis NAME (`calibration_for_axes`),
    so any subset of the source axes stays correctly calibrated.

    ``reference_zarr``/``zarr_format``: the source store to INHERIT the format from, or an explicit
    format. This is the streaming writer the correction tasks use, so it is the main path by which a
    derived store must end up in the same format as the image it came from — see
    `store_encoding_of` and `docs/todo/ZARR_V3_PLAN.md` D9. Default is v2, as every store was before
    bioformats2raw 0.12.

    ``shards`` defaults to None and should normally STAY that way here. This is the STREAMING writer —
    the caller fills level 0 a plane or a tile at a time — which is exactly the pattern sharding
    punishes: one chunk written means one whole shard rewritten, and two workers on the same shard race
    (D8). Sharding belongs on write-once-sequential output."""
    # `is not None`, not truthiness: `reference_zarr` may be a dask/zarr Array, whose `__bool__`
    # raises `ValueError: The truth value of a Array is ambiguous`.
    enc = store_encoding_of(reference_zarr) if reference_zarr is not None else None
    if zarr_format is None:
        zarr_format = enc['zarr_format'] if enc else 2
    if separator is None:
        separator = enc['separator'] if enc else None
    multiscales_zarr = zarr.open_group(filepath, mode=mode, zarr_format=zarr_format)

    if axes is not None:
        axes = [str(a).upper() for a in axes]
    else:
        axes = list(dim_utils.im_dim_order) if (dim_utils is not None and dim_utils.im_dim_order) else []
    scale_for_axis, unit_for_axis = calibration_for_axes(dim_utils, axes)
    ms_meta = multiscales_metadata(
        axes, nscales, scale_for_axis=scale_for_axis, keyword=keyword,
        unit_for_axis=unit_for_axis)
    # Same stamp as `create_multiscales`, because the two must produce the same layout (see docstring).
    write_multiscales_attrs(multiscales_zarr, ms_meta, zarr_format)

    pchunks = plane_chunks(tuple(shape), dim_utils, xy_tile=store_xy_tile(reference_zarr))
    level0 = multiscales_zarr.create_array("0", shape=tuple(shape), chunks=pchunks,
                                           dtype=native_dtype(dtype),
                                           **_codec_kwargs(kind, zarr_format, shards=shards,
                                                           separator=separator))
    return multiscales_zarr, level0, pchunks


def read_timepoint(level, dim_utils, t, drop_time=True, ignore_channel=False, channels=None):
    """Read a single timepoint of an opened zarr/dask level fully into a numpy array.

    The generic "read one frame, then tile/slice/process it in RAM" primitive. Reading per
    (timepoint, tile) straight from the store re-fetches whole chunks for every tile — dask's auto
    chunks span the whole timecourse, so one tile pulls a ~128 MB block — which is why tasks used to
    load the ENTIRE level into RAM. Reading a single frame once gives the same fast in-RAM slicing
    with memory bounded to one timepoint. Reusable by any per-timepoint task (segmentation, cellpose,
    measure, denoise, …).

    ``drop_time`` squeezes the length-1 time axis so the frame carries the image's non-time axes in
    their original order (what per-tile slicing and model input expect); pass False to keep a
    length-1 T axis and the full image layout. For a non-timeseries level the whole level is returned
    (there is only one frame).

    ``ignore_channel=True`` resolves the time axis against a dim order with C removed — for a LABEL
    level, which has no channel axis while `dim_utils` describes the source image (with one). Every
    caller slicing labels must set it: with a C-before-T layout the default would otherwise pick the
    wrong axis, silently reading one channel's worth of Z instead of a timepoint. (It happens to be
    harmless for the T-first layouts cecelia imports today, which is exactly why it needs saying.)

    ``channels`` reads only those image channel indices, in that order — the channel axis is KEPT, so
    position ``i`` holds image channel ``channels[i]``. A frame is every channel at full resolution:
    on a 25-channel tile scan segmented on one of them, that is 17 GB read for 0.7 GB used. None
    reads them all."""
    sl = [slice(None)] * len(level.shape)
    if channels is not None:
        sl[dim_utils.dim_idx('C')] = list(channels)
    # `is_timeseries(ignore_one=True)` is False for T=1 stacks, but the T axis is still THERE — the
    # caller asked for `drop_time`, and the tile/slice code downstream indexes axes as if T were
    # gone. Route by "does the array have a T axis at all", not by "is there more than one frame".
    has_t = dim_utils is not None and 'T' in dim_utils.im_dim_order
    if not has_t:
        return fortify(level[tuple(sl)] if channels is not None else level)
    t_idx = dim_utils.dim_idx('T', ignore_channel=ignore_channel)
    sl[t_idx] = slice(t, t + 1, 1)
    frame = fortify(level[tuple(sl)])
    return np.squeeze(frame, axis=t_idx) if drop_time else frame


def copy_stream(dest, src, dim_utils=None):
    """Copy ``src`` (zarr / dask / numpy) into an on-disk ``dest`` of the same shape, one timepoint
    at a time so a full copy never materialises in RAM. Used when a task rewrites only some
    channels/planes and must carry the rest through unchanged (e.g. cellpose correct)."""
    is_ts = dim_utils is not None and dim_utils.is_timeseries()
    if not is_ts:
        dest[:] = fortify(src)
        return
    t_idx = dim_utils.dim_idx('T')
    for t in range(src.shape[t_idx]):
        sl = [slice(None)] * len(src.shape)
        sl[t_idx] = slice(t, t + 1, 1)
        sl = tuple(sl)
        dest[sl] = fortify(src[sl])

